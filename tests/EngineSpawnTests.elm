module EngineSpawnTests exposing (suite)

{-| Tests that a node can create a number of workers decided only at run time,
and that a join can wait for all of them. This is the map-reduce shape: one
node maps a list to workers, and one node runs after they have all finished.

A node creates workers with the `Spawn` control action. Each `Spawn` schedules
a new instance of the named node carrying a JSON input, which the instance reads
from `input` in its context. A node that schedules two or more instances opens
a fan-out group of its own, and a join is counted separately in each group.

The graph here has three nodes. `Split` spawns one `Worker` per number in
`items`. Each worker writes ten times its number to the `results` channel. A
`joinAll` over the single source `Worker` schedules `Gather`, which sets `done`.
With a single source the join counts instances, not nodes, so it waits for
every worker registered in the group, however many there are.

The workers are scheduled by the same reaction, so they run together in one
superstep and their writes to `results` arrive in the same commit. A channel
that accepted only one write per commit would reject that commit, so `results`
is an append channel: its combine concatenates every write it is given.

The first test runs four items. It checks that the run completes, that `done`
is set, and that `results` holds exactly `10`, `20`, `30` and `40`. The order of
`results` is not checked, because the list is sorted before comparing. Nor is it
checked that the workers ran in one superstep, that `Gather` ran only after
every worker had finished, or that it did not run again in a later commit;
`Gather` reads nothing the workers write, so none of these would change the
final state. Two runs of `Gather` in the same commit would be caught: `done`
accepts one write per commit, so their two writes would be rejected and the run
would not complete.

The second test runs no items. `Split` then schedules nothing, so no barrier is
created and `Gather` is never scheduled. The test checks only that the run
still completes; it does not check that `Gather` did not run.

Workers that fail are not tested here, and neither are workers that pass
through more than one node before the join.

-}

import Expect
import Superstep
import Superstep.Channel as Channel
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node
import Superstep.Runtime as Runtime exposing (ExecutionStatus(..))
import Superstep.Task as Task
import Json.Decode as D
import Json.Encode as E
import Test exposing (Test, describe, test)


{-| The three nodes of the map-reduce graph: `Split` spawns the workers, each
`Worker` handles one item, and `Gather` runs once the join over the workers
fires.
-}
type MrNode
    = Split
    | Worker
    | Gather


{-| The application state of a run: the `items` to spawn workers for, the
`results` the workers write, and whether `Gather` has run.
-}
type alias MrState =
    { items : List Int, results : List Int, done : Bool }


{-| A write to the state.

`AddResults` appends its numbers to `results`, and is the only update the
`results` channel carries.

`SetDone` sets `done`, on a channel of its own that accepts one write per
commit.

-}
type MrUpdate
    = AddResults (List Int)
    | SetDone


{-| The event type of the graph, which has one value because the graph has no
routes and nothing publishes or receives an event.
-}
type MrEvent
    = MrEvent


{-| The effect type of the graph, which has one value because no node requests
an effect.
-}
type MrEffect
    = MrEffect


{-| Returns the node key of a node, the string the engine indexes it by.
-}
mrKey : MrNode -> String
mrKey n =
    case n of
        Split ->
            "split"

        Worker ->
            "worker"

        Gather ->
            "gather"


{-| The channel registry for `MrState`.

`results` is an append channel: its combine concatenates the numbers from every
write in a commit, so concurrent workers each add to the list and none is lost.
`done` accepts exactly one write per commit, and a second fails the commit.

-}
channels : Channel.Registry MrState MrUpdate
channels =
    Channel.custom
        { channelOf =
            \u ->
                case u of
                    AddResults _ ->
                        "results"

                    SetDone ->
                        "done"
        , combine =
            \channel head tail ->
                case channel of
                    "results" ->
                        (head :: tail)
                            |> List.concatMap
                                (\u ->
                                    case u of
                                        AddResults xs ->
                                            xs

                                        _ ->
                                            []
                                )
                            |> AddResults
                            |> Ok

                    _ ->
                        Channel.requireExactlyOne channel head tail
        , apply =
            \u state ->
                Ok <|
                    case u of
                        AddResults xs ->
                            { state | results = state.results ++ xs }

                        SetDone ->
                            { state | done = True }
        }


{-| The node that spawns one `Worker` for each number in `items`, passing the
number as the worker's input, and completes without writing anything.
-}
splitNode : Node.Node MrNode MrState MrUpdate MrEvent MrEffect
splitNode =
    Task.node Split
        (\ctx ->
            Node.completeWith [] (List.map (\i -> Node.Spawn Worker (E.int i)) ctx.state.items)
        )
        |> Task.build


{-| The node that writes ten times its input number to `results` and completes.
A worker with no input, or an input that is not an integer, completes without
writing.
-}
workerNode : Node.Node MrNode MrState MrUpdate MrEvent MrEffect
workerNode =
    Task.node Worker
        (\ctx ->
            case ctx.input |> Maybe.andThen (D.decodeValue D.int >> Result.toMaybe) of
                Just i ->
                    Node.complete [ AddResults [ i * 10 ] ]

                Nothing ->
                    Node.complete []
        )
        |> Task.build


{-| The join destination, which sets `done` and completes.
-}
gatherNode : Node.Node MrNode MrState MrUpdate MrEvent MrEffect
gatherNode =
    Task.node Gather (\_ -> Node.complete [ SetDone ]) |> Task.build


{-| The map-reduce graph: it starts at `Split`, joins every `Worker` into
`Gather` with `joinAll`, and ends at `Gather`. `Split` has no control edges;
the workers are reached only through `Spawn`.
-}
definition : Superstep.GraphDefinition MrNode MrState MrUpdate MrEvent MrEffect
definition =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels channels
        |> Superstep.addNode Split splitNode
        |> Superstep.addNode Worker workerNode
        |> Superstep.addNode Gather gatherNode
        |> Superstep.startAt Split
        |> Superstep.joinAll [ Worker ] Gather
        |> Superstep.endAt Gather


{-| The two tests: four items spawning four workers, and no items spawning none.
-}
suite : Test
suite =
    describe "Dynamic fan-out (Spawn) + map-reduce join (general engine)"
        [ test "Spawn fans out N workers whose writes merge in one superstep and a join gathers all of them" <|
            \_ ->
                case Superstep.compileOrError mrKey definition of
                    Err findings ->
                        Expect.fail (String.join "; " (List.map .message findings))

                    Ok graph ->
                        case Runtime.start graph (ExecutionId "mr") { items = [ 1, 2, 3, 4 ], results = [], done = False } of
                            Err err ->
                                Expect.fail (Runtime.runtimeErrorToString err)

                            Ok reduction ->
                                let
                                    state =
                                        Runtime.currentState reduction.execution
                                in
                                Expect.all
                                    [ \_ -> Expect.equal Completed (Runtime.status reduction.execution)
                                    , \_ -> Expect.equal True state.done
                                    , \_ -> Expect.equal [ 10, 20, 30, 40 ] (List.sort state.results)
                                    , \_ -> Expect.equal 4 (List.length state.results)
                                    ]
                                    ()
        , test "an empty fan-out still completes (no barrier is ever created for zero workers)" <|
            \_ ->
                case Superstep.compileOrError mrKey definition of
                    Err _ ->
                        Expect.fail "graph did not compile"

                    Ok graph ->
                        case Runtime.start graph (ExecutionId "mr0") { items = [], results = [], done = False } of
                            Err err ->
                                Expect.fail (Runtime.runtimeErrorToString err)

                            Ok reduction ->
                                Expect.equal Completed (Runtime.status reduction.execution)
        ]

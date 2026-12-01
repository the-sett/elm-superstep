module JoinRegionTests exposing (suite)

{-| Tests that a region join waits for every spawned chain to finish before its
destination runs, where an ordinary join over the last node of those chains
does not.

A join's barrier learns of a source instance only when that instance is
scheduled. A reaction that schedules two or more successors opens a fan-out
group, a single successor inherits the group of the reaction that scheduled it,
and a join keeps one barrier per fan-out group. An ordinary join over a single
source node, under `AllCompleted`, fires as soon as every instance it has
learned of has completed, so when a fan-out spawns chains that pass through
several nodes and finish in different supersteps, it can fire after the first
chain, before the later chains' last nodes have been scheduled at all. A region
join names every node the chains pass through, all of which become its sources,
and under `AllCompleted` with `joinRegion`'s default `FailFast` it fires only
when no instance of any region node in its fan-out group is active or scheduled
and every instance it has registered has completed.

The fixture is built to show that difference. `Split` spawns one chain per
entry of the state's `chains` list, and a chain is `A`, then `B`, then `C`.
Chain `i` passes through `A` `i` extra times before moving on, so chains of
different ids take different numbers of supersteps. `A` and `B` each schedule
exactly one successor, which keeps the whole chain in the fan-out group that
`Split` opened, and so in one barrier. `Gather` is the join's destination, and
records how many chains had finished when it ran.

The tests establish that:

  - a region join over `A`, `B` and `C` runs `Gather` once, after all three
    chains of `staggered` have finished, and also when the chains are of equal
    length;
  - an ordinary `joinAll` over `C` alone, given the same chains, runs `Gather`
    once, after only the first chain has finished;
  - a fan-out that spawns no chains completes without running `Gather`;
  - a chain whose `B` is awaiting an effect holds the barrier until the effect's
    result arrives, after which `Gather` runs once over all three chains;
  - `compile` rejects a region join whose region contains its destination, one
    that uses `DetachRemaining`, and one naming a node the graph does not
    declare, and an ordinary join has an empty region;
  - a live region barrier keeps its mode and region through a checkpoint encode
    and decode, and a checkpoint whose barrier has no `region` key decodes with
    an empty region.

The tests leave some cases uncovered. Every region instance is also a
registered source, so in these fixtures an unfinished instance holds the barrier
through its registration as well as through the quiescence check, and no test
separates the two. Nothing tests a region instance suspended on an interrupt, a
region join with `AnyCompleted` or `AtLeast`, a region instance that fails under
any failure policy, or a region node that schedules two or more successors and
so opens a new fan-out group.

-}

import Dict
import Expect
import Json.Decode as D
import Json.Encode as E
import Set
import Superstep
import Superstep.Channel as Channel
import Superstep.Edge as Edge
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node
import Superstep.Persistence as Persistence
import Superstep.Runtime as Runtime exposing (ExecutionStatus(..))
import Superstep.Task as Task
import Test exposing (Test, describe, test)



-- THE FIXTURE


{-| The nodes of the fixture graph. `Split` starts the run and spawns the
chains, `A`, `B` and `C` are the steps of a chain, and `Gather` is the join's
destination and the end of the graph.
-}
type RNode
    = Split
    | A
    | B
    | C
    | Gather


{-| The fixture's application state: which chains to spawn, and what has
happened to them.

`chains` holds one entry per chain, and each entry is both the chain's id and
the number of extra times it passes through `A`. `finished` gains a chain's id
when its `C` completes. `gatheredAt` gains, each time `Gather` runs, the length
of `finished` in the snapshot `Gather` read. Its length is therefore how many
times the barrier fired, and its entries say how many chains had finished by
then, so a barrier that fires after the first chain shows as `[ 1 ]`.

-}
type alias RState =
    { chains : List Int
    , finished : List Int
    , gatheredAt : List Int
    }


{-| A write to the fixture's state.

`Finished` carries the ids of chains whose `C` has completed, and is appended
to `finished`. `GatheredAt` carries the number of finished chains `Gather` saw,
and is appended to `gatheredAt`.

-}
type RUpdate
    = Finished (List Int)
    | GatheredAt Int


{-| The one event of the fixture, delivered as the result of the `Pause` effect.
-}
type REvent
    = Released


{-| The one effect of the fixture, requested by the `B` of `pausingBNode` to
leave that instance awaiting a result.
-}
type REffect
    = Pause


{-| Returns the node key of a fixture node, its name in lower case.
-}
rKey : RNode -> String
rKey n =
    case n of
        Split ->
            "split"

        A ->
            "a"

        B ->
            "b"

        C ->
            "c"

        Gather ->
            "gather"


{-| The fixture's channel registry. `Finished` writes go to the `"finished"`
channel, where every write in a superstep is kept, and `GatheredAt` writes go
to the `"gathered"` channel, which accepts one write per superstep.
-}
channels : Channel.Registry RState RUpdate
channels =
    Channel.custom
        { channelOf =
            \u ->
                case u of
                    Finished _ ->
                        "finished"

                    GatheredAt _ ->
                        "gathered"
        , combine =
            \channel head tail ->
                -- Several chains can finish in one superstep, so "finished"
                -- must append rather than take the last write.
                case channel of
                    "finished" ->
                        (head :: tail)
                            |> List.concatMap
                                (\u ->
                                    case u of
                                        Finished ids ->
                                            ids

                                        _ ->
                                            []
                                )
                            |> Finished
                            |> Ok

                    _ ->
                        Channel.requireExactlyOne channel head tail
        , apply =
            \u state ->
                Ok <|
                    case u of
                        Finished ids ->
                            { state | finished = state.finished ++ ids }

                        GatheredAt n ->
                            { state | gatheredAt = state.gatheredAt ++ [ n ] }
        }


{-| Builds the input a chain passes from step to step: the chain's `id`, and
`hops`, the number of extra passes through `A` it has still to make.
-}
payload : Int -> Int -> E.Value
payload id hops =
    E.object [ ( "id", E.int id ), ( "hops", E.int hops ) ]


{-| Reads the chain's id and remaining hops from the instance's input. An
instance with no input, or an input that does not decode, reads as id `-1` with
no hops.
-}
readPayload : Node.NodeContext RNode RState -> { id : Int, hops : Int }
readPayload ctx =
    ctx.input
        |> Maybe.andThen
            (D.decodeValue (D.map2 (\i h -> { id = i, hops = h }) (D.field "id" D.int) (D.field "hops" D.int))
                >> Result.toMaybe
            )
        |> Maybe.withDefault { id = -1, hops = 0 }


{-| The node that starts the chains. It spawns one `A` for each entry `i` of
`chains`, with id `i` and `i` hops, and completes. Spawning two or more opens a
new fan-out group, which every step of every chain then stays in.
-}
splitNode : Node.Node RNode RState RUpdate REvent REffect
splitNode =
    Task.node Split
        (\ctx ->
            Node.completeWith []
                (List.map (\i -> Node.Spawn A (payload i i)) ctx.state.chains)
        )
        |> Task.build


{-| The first step of a chain. While the chain has hops left it spawns another
`A` with one hop fewer, and then it spawns `B`, so chain `i` passes through `A`
`i + 1` times in all.

Each reaction schedules exactly one successor, and an instance that schedules
one successor passes on its own fan-out group rather than opening a new one.
That is what keeps the whole chain in the group `Split` opened.

-}
aNode : Node.Node RNode RState RUpdate REvent REffect
aNode =
    Task.node A
        (\ctx ->
            let
                { id, hops } =
                    readPayload ctx
            in
            if hops > 0 then
                Node.completeWith [] [ Node.Spawn A (payload id (hops - 1)) ]

            else
                Node.completeWith [] [ Node.Spawn B (payload id 0) ]
        )
        |> Task.build


{-| The second step of a chain, which spawns the chain's `C` and completes.
-}
bNode : Node.Node RNode RState RUpdate REvent REffect
bNode =
    Task.node B
        (\ctx -> Node.completeWith [] [ Node.Spawn C (payload (readPayload ctx).id 0) ])
        |> Task.build


{-| A second step that behaves like `bNode` except in chain 1, where it requests
the `Pause` effect and stays active. When the effect's result arrives it spawns
chain 1's `C` and completes.

Once the run has settled after `start`, with chain 1's `B` awaiting its
effect, nothing in the region is scheduled but one instance is still active, so
the region is not quiescent. That instance has also not completed, so the
barrier is held by its registration too.

-}
pausingBNode : Node.Node RNode RState RUpdate REvent REffect
pausingBNode =
    Task.node B
        (\ctx ->
            let
                { id } =
                    readPayload ctx
            in
            if id == 1 then
                Node.request [] [ Pause ]

            else
                Node.completeWith [] [ Node.Spawn C (payload id 0) ]
        )
        |> Task.withOnResult
            (\_ ctx -> Just (Node.completeWith [] [ Node.Spawn C (payload (readPayload ctx).id 0) ]))
        |> Task.build


{-| The last step of a chain, which records the chain's id in `finished` and
completes.
-}
cNode : Node.Node RNode RState RUpdate REvent REffect
cNode =
    Task.node C (\ctx -> Node.complete [ Finished [ (readPayload ctx).id ] ]) |> Task.build


{-| The join's destination, which records how many chains had finished in the
snapshot it read, and completes.
-}
gatherNode : Node.Node RNode RState RUpdate REvent REffect
gatherNode =
    Task.node Gather (\ctx -> Node.complete [ GatheredAt (List.length ctx.state.finished) ])
        |> Task.build


{-| Builds the fixture graph, starting at `Split` and ending at `Gather`, with
`join` adding the join into `Gather` and `bImpl` as the node for `B`.
-}
graphWith :
    (Superstep.GraphDefinition RNode RState RUpdate REvent REffect
     -> Superstep.GraphDefinition RNode RState RUpdate REvent REffect
    )
    -> Node.Node RNode RState RUpdate REvent REffect
    -> Superstep.GraphDefinition RNode RState RUpdate REvent REffect
graphWith join bImpl =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels channels
        |> Superstep.addNode Split splitNode
        |> Superstep.addNode A aNode
        |> Superstep.addNode B bImpl
        |> Superstep.addNode C cNode
        |> Superstep.addNode Gather gatherNode
        |> Superstep.startAt Split
        |> join
        |> Superstep.endAt Gather


{-| The fixture graph joined into `Gather` by a region join over `A`, `B` and
`C`.
-}
regionDefinition : Superstep.GraphDefinition RNode RState RUpdate REvent REffect
regionDefinition =
    graphWith (Superstep.joinRegion [ A, B, C ] Gather) bNode


{-| The fixture graph joined into `Gather` by an ordinary `joinAll` over `C`
alone, the last step of each chain. It is the contrast to `regionDefinition`:
its barrier fires early when one chain's `C` completes before a later chain's
`C` has been scheduled.
-}
plainDefinition : Superstep.GraphDefinition RNode RState RUpdate REvent REffect
plainDefinition =
    graphWith (Superstep.joinAll [ C ] Gather) bNode


{-| The chains for two of the firing tests, spaced far enough apart that an
ordinary barrier over `C` fires before the later chains' `C` has been scheduled.

`[ 0, 1, 2 ]` would not show this. An instance is registered with a barrier when
it is scheduled, and every instance scheduled in a superstep is registered
before any barrier is evaluated. With chains one superstep apart, each chain's
`C` is scheduled in the same superstep in which the previous chain's `C`
completes, so an ordinary barrier over `C` would have one more instance to
wait for until the last chain is done. With these chains, chain 0's `C`
completes before chain 3's `C` is scheduled, and the barrier over `C` has seen
nothing else.

-}
staggered : List Int
staggered =
    [ 0, 3, 6 ]


{-| Returns the starting state for a run of the given `chains`, with nothing
finished or gathered.
-}
initial : List Int -> RState
initial chains =
    { chains = chains, finished = [], gatheredAt = [] }


{-| Compiles `def`, starts it with `chains`, and applies `assert` to the state
and status the run settles in. A graph that does not compile, or a start that
returns an error, fails the test.
-}
runWith :
    Superstep.GraphDefinition RNode RState RUpdate REvent REffect
    -> List Int
    -> (RState -> ExecutionStatus -> Expect.Expectation)
    -> Expect.Expectation
runWith def chains assert =
    case Superstep.compileOrError rKey def of
        Err findings ->
            Expect.fail (String.join "; " (List.map .message findings))

        Ok graph ->
            case Runtime.start graph (ExecutionId "region") (initial chains) of
                Err err ->
                    Expect.fail (Runtime.runtimeErrorToString err)

                Ok reduction ->
                    assert (Runtime.currentState reduction.execution) (Runtime.status reduction.execution)



-- THE SUITE


{-| The region join tests: firing, the empty fan-out, an instance awaiting an
effect, compile-time validation, and the checkpoint codec.
-}
suite : Test
suite =
    describe "Fan-out region joins"
        [ describe "firing"
            [ test "a pipelined fan-out rejoins exactly once, after every chain has finished" <|
                \_ ->
                    runWith regionDefinition staggered <|
                        \state status ->
                            Expect.all
                                [ \_ -> Expect.equal Completed status

                                -- One value holds the whole property: Gather ran
                                -- once (one entry), after all three chains had
                                -- finished (the 3).
                                , \_ -> Expect.equal [ 3 ] state.gatheredAt
                                , \_ -> Expect.equal staggered (List.sort state.finished)
                                ]
                                ()
            , test "an ordinary joinAll over the same pipelined fan-out fires early — the defect" <|
                \_ ->
                    runWith plainDefinition staggered <|
                        \state _ ->
                            -- Chain 0's C completes before chain 3's C is
                            -- scheduled, so it is the only instance the
                            -- barrier has seen and it satisfies AllCompleted
                            -- alone. A barrier that has fired is never
                            -- created again, so the other two chains' Cs
                            -- register with nothing.
                            Expect.equal [ 1 ] state.gatheredAt
            , test "a region join still fires when every chain is the same length" <|
                \_ ->
                    runWith (graphWith (Superstep.joinRegion [ A, B, C ] Gather) bNode) [ 0, 0, 0 ] <|
                        \state status ->
                            Expect.all
                                [ \_ -> Expect.equal Completed status
                                , \_ -> Expect.equal [ 3 ] state.gatheredAt
                                ]
                                ()
            ]
        , describe "the empty fan-out"
            [ test "spawns nothing, creates no barrier, and completes without the destination" <|
                \_ ->
                    runWith regionDefinition [] <|
                        \state status ->
                            Expect.all
                                [ -- A barrier is created when a source is first
                                  -- scheduled. No chains means no barrier, so
                                  -- Gather is skipped silently rather than the
                                  -- run failing on an unsatisfiable barrier.
                                  \_ -> Expect.equal Completed status
                                , \_ -> Expect.equal [] state.gatheredAt
                                , \_ -> Expect.equal [] state.finished
                                ]
                                ()
            ]
        , describe "in-flight work holds the barrier"
            [ test "an instance awaiting an effect keeps the region non-quiescent" <|
                \_ ->
                    case Superstep.compileOrError rKey (graphWith (Superstep.joinRegion [ A, B, C ] Gather) pausingBNode) of
                        Err findings ->
                            Expect.fail (String.join "; " (List.map .message findings))

                        Ok graph ->
                            case Runtime.start graph (ExecutionId "paused") (initial [ 0, 1, 2 ]) of
                                Err err ->
                                    Expect.fail (Runtime.runtimeErrorToString err)

                                Ok paused ->
                                    let
                                        parked =
                                            Runtime.currentState paused.execution
                                    in
                                    case Runtime.pendingEffectIds paused.execution of
                                        [ effectId ] ->
                                            case Runtime.reduce graph (Runtime.ExternalResult { effectId = effectId, event = Released }) paused.execution of
                                                Err err ->
                                                    Expect.fail (Runtime.runtimeErrorToString err)

                                                Ok released ->
                                                    let
                                                        final =
                                                            Runtime.currentState released.execution
                                                    in
                                                    Expect.all
                                                        [ -- Chains 0 and 2 are done and nothing is
                                                          -- runnable, yet Gather has not run: chain
                                                          -- 1's B, still active and awaiting its
                                                          -- effect, is holding the barrier.
                                                          \_ -> Expect.equal WaitingForEffects (Runtime.status paused.execution)
                                                        , \_ -> Expect.equal [] parked.gatheredAt
                                                        , \_ -> Expect.equal [ 0, 2 ] (List.sort parked.finished)

                                                        -- Once the result arrives, chain 1 finishes
                                                        -- and the barrier fires over all three.
                                                        , \_ -> Expect.equal Completed (Runtime.status released.execution)
                                                        , \_ -> Expect.equal [ 3 ] final.gatheredAt
                                                        , \_ -> Expect.equal [ 0, 1, 2 ] (List.sort final.finished)
                                                        ]
                                                        ()

                                        other ->
                                            Expect.fail ("expected exactly one pending effect, got " ++ String.fromInt (List.length other))
            ]
        , describe "validation"
            [ test "a region join may not list its own destination as a member" <|
                \_ ->
                    expectError "join-region-contains-destination"
                        (graphWith (Superstep.joinRegion [ A, B, C, Gather ] Gather) bNode)
            , test "a region join may not use DetachRemaining" <|
                \_ ->
                    expectError "join-region-detach"
                        (graphWith
                            (Superstep.joinRegionWith
                                { region = [ A, B, C ]
                                , policy = Edge.AllCompleted
                                , failurePolicy = Edge.FailFast
                                , remaining = Edge.DetachRemaining
                                , to = Gather
                                }
                            )
                            bNode
                        )
            , test "an undeclared region member is an unknown-node error" <|
                \_ ->
                    -- A, B and C are never added. Region members are the
                    -- join's sources, so this is the check every join's
                    -- sources get.
                    expectError "unknown-node"
                        (Superstep.empty (GraphVersion 1)
                            |> Superstep.withChannels channels
                            |> Superstep.addNode Split splitNode
                            |> Superstep.addNode Gather gatherNode
                            |> Superstep.startAt Split
                            |> Superstep.joinRegion [ A, B, C ] Gather
                            |> Superstep.endAt Gather
                        )
            , test "an ordinary join is untouched by any of this" <|
                \_ ->
                    case Superstep.compileOrError rKey plainDefinition of
                        Err findings ->
                            Expect.fail (String.join "; " (List.map .message findings))

                        Ok graph ->
                            Superstep.allJoins graph
                                |> List.map Edge.joinRegion
                                |> Expect.equal [ [] ]
            ]
        , describe "the checkpoint codec"
            [ test "a live ByRegion barrier survives a checkpoint round-trip" <|
                \_ ->
                    withPausedExecution
                        (\paused ->
                            Persistence.encodeExecution codecs paused
                                |> D.decodeValue (Persistence.executionDecoder codecs rKey)
                                |> Result.map barrierShape
                                |> Expect.equal (Ok [ ( "byRegion", [ "a", "b", "c" ] ) ])
                        )
            , test "a checkpoint written before regions existed still restores" <|
                \_ ->
                    -- The barrier's `region` key and value are cut out of the
                    -- encoded text. `E.encode 0` emits no whitespace, so the
                    -- text to cut is exact, and if it were not found the
                    -- region would decode as [a, b, c] and the test would fail.
                    withPausedExecution
                        (\paused ->
                            Persistence.encodeExecution codecs paused
                                |> E.encode 0
                                |> String.replace "\"region\":[\"a\",\"b\",\"c\"]," ""
                                |> D.decodeString (Persistence.executionDecoder codecs rKey)
                                |> Result.map barrierShape
                                |> Expect.equal (Ok [ ( "byRegion", [] ) ])
                        )
            ]
        ]


{-| Returns each of the execution's barriers as its mode, named in lower camel
case, paired with the node keys of its region, which is all the codec tests
compare.
-}
barrierShape : Runtime.Execution RNode RState REvent REffect -> List ( String, List String )
barrierShape exec =
    exec.scheduler.barriers
        |> Dict.values
        |> List.map
            (\b ->
                ( case b.mode of
                    Runtime.ByRegion ->
                        "byRegion"

                    Runtime.ByInstance ->
                        "byInstance"

                    Runtime.ByNode ->
                        "byNode"
                , Set.toList b.region
                )
            )


{-| Starts the region graph with `pausingBNode` and chains `[ 0, 1, 2 ]`, and
applies `assert` to the execution it settles in, with chain 1's `B` awaiting its
effect and the region barrier still live. A graph that does not compile, or a
start that returns an error, fails the test.
-}
withPausedExecution : (Runtime.Execution RNode RState REvent REffect -> Expect.Expectation) -> Expect.Expectation
withPausedExecution assert =
    case Superstep.compileOrError rKey (graphWith (Superstep.joinRegion [ A, B, C ] Gather) pausingBNode) of
        Err findings ->
            Expect.fail (String.join "; " (List.map .message findings))

        Ok graph ->
            case Runtime.start graph (ExecutionId "paused") (initial [ 0, 1, 2 ]) of
                Err err ->
                    Expect.fail (Runtime.runtimeErrorToString err)

                Ok paused ->
                    assert paused.execution


{-| Expects `compileOrError` to reject `def` with at least one finding whose
code is `code`. Other findings alongside it are allowed.
-}
expectError : String -> Superstep.GraphDefinition RNode RState RUpdate REvent REffect -> Expect.Expectation
expectError code def =
    case Superstep.compileOrError rKey def of
        Ok _ ->
            Expect.fail ("expected the graph to be rejected with '" ++ code ++ "'")

        Err findings ->
            if List.any (\f -> f.code == code) findings then
                Expect.pass

            else
                Expect.fail
                    ("expected a '"
                        ++ code
                        ++ "' finding, got: "
                        ++ String.join ", " (List.map .code findings)
                    )


{-| The persistence codecs for the fixture, sufficient for the codec tests and
no more. Node ids round-trip through their node keys. State, events and effects
encode as `null` and decode to fixed values, so a decoded execution does not
carry the original state.
-}
codecs : Persistence.Codecs RNode RState REvent REffect
codecs =
    { nodeId =
        { encode = rKey >> E.string
        , decode =
            D.string
                |> D.andThen
                    (\s ->
                        case s of
                            "split" ->
                                D.succeed Split

                            "a" ->
                                D.succeed A

                            "b" ->
                                D.succeed B

                            "c" ->
                                D.succeed C

                            "gather" ->
                                D.succeed Gather

                            other ->
                                D.fail ("unknown node: " ++ other)
                    )
        }
    , state = { encode = \_ -> E.null, decode = D.succeed (initial []) }
    , event = { encode = \_ -> E.null, decode = D.succeed Released }
    , effect = { encode = \_ -> E.null, decode = D.succeed Pause }
    }

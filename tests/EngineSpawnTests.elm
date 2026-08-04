module EngineSpawnTests exposing (suite)

{-| Dynamic `Spawn` fan-out (map-reduce) on the general engine: several node
instances running and writing in ONE superstep, an append channel combining
multiple concurrent writes, and a join that counts all children of a single
fanned-out node. Ported pins from the old engine's `MapReduceTests`.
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


type MrNode
    = Split
    | Worker
    | Gather


type alias MrState =
    { items : List Int, results : List Int, done : Bool }


type MrUpdate
    = AddResults (List Int)
    | SetDone


type MrEvent
    = MrEvent


type MrEffect
    = MrEffect


mrKey : MrNode -> String
mrKey n =
    case n of
        Split ->
            "split"

        Worker ->
            "worker"

        Gather ->
            "gather"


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


splitNode : Node.Node MrNode MrState MrUpdate MrEvent MrEffect
splitNode =
    Task.node Split
        (\ctx ->
            Node.completeWith [] (List.map (\i -> Node.Spawn Worker (E.int i)) ctx.state.items)
        )
        |> Task.build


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


gatherNode : Node.Node MrNode MrState MrUpdate MrEvent MrEffect
gatherNode =
    Task.node Gather (\_ -> Node.complete [ SetDone ]) |> Task.build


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

module EngineJoinTests exposing (suite)

{-| The join / control-flow regression pins from the adversarial review,
re-expressed against the general-graph engine (`Graph.Runtime`): join re-fire,
diamond join keying, terminal-execution guard, `route.ended` suppression, the
no-start deadlock, join failure policies, and the loud unsatisfiable-join
failure. **Every pin from the old engine's `JoinFixTests` must survive here.**

Node ids are plain `String`s (so `nodeKey = identity`) to keep the graphs
terse; one-shot nodes are built with `Graph.Task` — the old model as a
library.
-}

import Expect
import Graph exposing (CompiledGraph, GraphDefinition)
import Graph.Channel as Channel
import Graph.Edge exposing (JoinFailurePolicy(..), JoinPolicy(..), RemainingBranchPolicy(..))
import Graph.Id exposing (ExecutionId(..), GraphVersion(..))
import Graph.Node as Node
import Graph.Runtime as Runtime exposing (Execution, ExecutionStatus(..), RuntimeInput(..))
import Graph.Task as Task
import Json.Encode as E
import Test exposing (Test, describe, test)


type alias GState =
    { hits : List String }


type GUpdate
    = Hit String


type GEvent
    = Ev


type GEffect
    = Ef


gChannels : Channel.Registry GState GUpdate
gChannels =
    Channel.custom
        { channelOf = \_ -> "hits"
        , combine = \channel head tail -> Channel.requireExactlyOne channel head tail
        , apply = \(Hit name) state -> Ok { state | hits = state.hits ++ [ name ] }
        }


pure : String -> List GUpdate -> Node.Node String GState GUpdate GEvent GEffect
pure id ups =
    Task.node id (\_ -> Node.complete ups) |> Task.build


waits : String -> Node.Node String GState GUpdate GEvent GEffect
waits id =
    waitsThen id []


waitsThen : String -> List GUpdate -> Node.Node String GState GUpdate GEvent GEffect
waitsThen id ups =
    Task.node id (\_ -> Task.await [] [ Ef ])
        |> Task.withOnResult (\_ _ -> Just (Node.complete ups))
        |> Task.build


failsNode : String -> Node.Node String GState GUpdate GEvent GEffect
failsNode id =
    Task.node id (\_ -> Node.failWith (Node.failure Node.Permanent (id ++ " boom"))) |> Task.build


compileG : GraphDefinition String GState GUpdate GEvent GEffect -> Result String (CompiledGraph String GState GUpdate GEvent GEffect)
compileG def =
    Graph.compileOrError identity def
        |> Result.mapError (\fs -> String.join "; " (List.map .message fs))


run : CompiledGraph String GState GUpdate GEvent GEffect -> Result String (Execution String GState GEvent GEffect)
run graph =
    Runtime.start graph (ExecutionId "t") { hits = [] }
        |> Result.mapError Runtime.runtimeErrorToString
        |> Result.andThen (\r -> gdrive graph r.execution 200)


gdrive : CompiledGraph String GState GUpdate GEvent GEffect -> Execution String GState GEvent GEffect -> Int -> Result String (Execution String GState GEvent GEffect)
gdrive graph exec fuel =
    if fuel <= 0 then
        Ok exec

    else
        case Runtime.status exec of
            WaitingForEffects ->
                case Runtime.pendingEffects exec of
                    p :: _ ->
                        Runtime.reduce graph (ExternalResult { effectId = p.effectId, event = Ev }) exec
                            |> Result.mapError Runtime.runtimeErrorToString
                            |> Result.andThen (\r -> gdrive graph r.execution (fuel - 1))

                    [] ->
                        Ok exec

            Interrupted ->
                case Runtime.activeInterrupts exec of
                    i :: _ ->
                        Runtime.reduce graph (ResumeInterrupt i.interruptId E.null) exec
                            |> Result.mapError Runtime.runtimeErrorToString
                            |> Result.andThen (\r -> gdrive graph r.execution (fuel - 1))

                    [] ->
                        Ok exec

            _ ->
                Ok exec


countOf : String -> List String -> Int
countOf name =
    List.filter (\n -> n == name) >> List.length


suite : Test
suite =
    describe "Join & control-flow regression pins (general engine)"
        [ test "joinAny fires its destination exactly once when sources complete in different supersteps" <|
            \_ ->
                let
                    def =
                        base
                            |> Graph.addNode "a" (pure "a" [])
                            |> Graph.addNode "b" (waits "b")
                            |> Graph.addNode "c" (waits "c")
                            |> Graph.addNode "d" (pure "d" [ Hit "d" ])
                            |> Graph.startAt "a"
                            |> Graph.fork "a" [ "b", "c" ]
                            |> Graph.joinAny [ "b", "c" ] "d"
                            |> Graph.endAt "d"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal 1 (countOf "d" (Runtime.currentState e).hits)
                            , \e -> Expect.equal Completed (Runtime.status e)
                            ]
                            exec
        , test "a diamond join waits for BOTH branches (no premature fire) and fires once, even async" <|
            \_ ->
                let
                    def =
                        base
                            |> Graph.addNode "plan" (pure "plan" [])
                            |> Graph.addNode "a1" (waits "a1")
                            |> Graph.addNode "a2" (pure "a2" [])
                            |> Graph.addNode "b1" (pure "b1" [])
                            |> Graph.addNode "b2" (pure "b2" [])
                            |> Graph.addNode "c" (pure "c" [ Hit "c" ])
                            |> Graph.startAt "plan"
                            |> Graph.fork "plan" [ "a1", "a2" ]
                            |> Graph.connect "a1" "b1"
                            |> Graph.connect "a2" "b2"
                            |> Graph.joinAll [ "b1", "b2" ] "c"
                            |> Graph.endAt "c"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal 1 (countOf "c" (Runtime.currentState e).hits)
                            , \e -> Expect.equal Completed (Runtime.status e)
                            ]
                            exec
        , test "a firing endWhen ends the branch even when the node also has a direct edge" <|
            \_ ->
                let
                    def =
                        base
                            |> Graph.addNode "s" (pure "s" [])
                            |> Graph.addNode "x" (pure "x" [])
                            |> Graph.addNode "y" (pure "y" [ Hit "y" ])
                            |> Graph.startAt "s"
                            |> Graph.connect "s" "x"
                            |> Graph.connect "x" "y"
                            |> Graph.endWhen "x" (always True)
                            |> Graph.endAt "y"
                in
                expectRun def <|
                    \exec ->
                        -- endWhen fires, so y is never scheduled.
                        Expect.equal 0 (countOf "y" (Runtime.currentState exec).hits)
        , test "a Cancelled execution is not resurrected by a late effect result" <|
            \_ ->
                case compileG (base |> Graph.addNode "a" (waits "a") |> Graph.startAt "a" |> Graph.endAt "a") of
                    Err message ->
                        Expect.fail message

                    Ok graph ->
                        case Runtime.start graph (ExecutionId "cancel") { hits = [] } of
                            Err err ->
                                Expect.fail (Runtime.runtimeErrorToString err)

                            Ok started ->
                                case Runtime.reduce graph CancelExecution started.execution of
                                    Err err ->
                                        Expect.fail (Runtime.runtimeErrorToString err)

                                    Ok cancelled ->
                                        case Runtime.pendingEffects started.execution of
                                            p :: _ ->
                                                case Runtime.reduce graph (ExternalResult { effectId = p.effectId, event = Ev }) cancelled.execution of
                                                    Err err ->
                                                        Expect.fail (Runtime.runtimeErrorToString err)

                                                    Ok afterStale ->
                                                        Expect.all
                                                            [ \e -> Expect.equal Cancelled (Runtime.status e)
                                                            , \e -> Expect.equal [] (Runtime.pendingEffects e)
                                                            ]
                                                            afterStale.execution

                                            [] ->
                                                Expect.fail "expected a pending effect before cancelling"
        , test "RouteFailuresTo routes a failed join source to the handler instead of failing the execution" <|
            \_ ->
                let
                    def =
                        base
                            |> Graph.addNode "plan" (pure "plan" [])
                            |> Graph.addNode "b" (failsNode "b")
                            |> Graph.addNode "c" (pure "c" [])
                            |> Graph.addNode "d" (pure "d" [ Hit "d" ])
                            |> Graph.addNode "h" (pure "h" [ Hit "h" ])
                            |> Graph.startAt "plan"
                            |> Graph.fork "plan" [ "b", "c" ]
                            |> Graph.joinWith
                                { sources = [ "b", "c" ]
                                , policy = AllCompleted
                                , failurePolicy = RouteFailuresTo "h"
                                , remaining = LetBranchesFinish
                                , to = "d"
                                }
                            |> Graph.endAt "d"
                            |> Graph.endAt "h"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal 1 (countOf "h" (Runtime.currentState e).hits)
                            , \e -> Expect.equal 0 (countOf "d" (Runtime.currentState e).hits)
                            , \e -> Expect.equal Completed (Runtime.status e)
                            ]
                            exec
        , test "ContinueWithSuccesses fires the destination with the surviving success" <|
            \_ ->
                let
                    def =
                        base
                            |> Graph.addNode "plan" (pure "plan" [])
                            |> Graph.addNode "b" (failsNode "b")
                            |> Graph.addNode "c" (pure "c" [])
                            |> Graph.addNode "d" (pure "d" [ Hit "d" ])
                            |> Graph.startAt "plan"
                            |> Graph.fork "plan" [ "b", "c" ]
                            |> Graph.joinWith
                                { sources = [ "b", "c" ]
                                , policy = AllCompleted
                                , failurePolicy = ContinueWithSuccesses
                                , remaining = LetBranchesFinish
                                , to = "d"
                                }
                            |> Graph.endAt "d"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal 1 (countOf "d" (Runtime.currentState e).hits)
                            , \e -> Expect.equal Completed (Runtime.status e)
                            ]
                            exec
        , test "a graph whose only start rule doesn't match completes rather than hanging" <|
            \_ ->
                let
                    def =
                        base
                            |> Graph.addNode "a" (pure "a" [ Hit "a" ])
                            |> Graph.startWith [ Graph.startWhen (\_ -> False) "a" ]
                            |> Graph.endAt "a"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal Completed (Runtime.status e)
                            , \e -> Expect.equal 0 (countOf "a" (Runtime.currentState e).hits)
                            ]
                            exec
        , test "an upstream join feeding a downstream join source does not re-fire the destination" <|
            \_ ->
                let
                    def =
                        base
                            |> Graph.addNode "s" (pure "s" [])
                            |> Graph.addNode "a" (waits "a")
                            |> Graph.addNode "b" (waits "b")
                            |> Graph.addNode "c" (pure "c" [])
                            |> Graph.addNode "m" (pure "m" [ Hit "m" ])
                            |> Graph.addNode "f" (pure "f" [ Hit "f" ])
                            |> Graph.startAt "s"
                            |> Graph.fork "s" [ "a", "b", "c" ]
                            |> Graph.joinAll [ "a", "b" ] "m"
                            |> Graph.joinAny [ "m", "c" ] "f"
                            |> Graph.endAt "f"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal 1 (countOf "f" (Runtime.currentState e).hits)
                            , \e -> Expect.equal 1 (countOf "m" (Runtime.currentState e).hits)
                            , \e -> Expect.equal Completed (Runtime.status e)
                            ]
                            exec
        , test "a multi-source join whose named source is Spawn-fanned waits for ALL its instances" <|
            \_ ->
                let
                    split =
                        Task.node "split"
                            (\_ ->
                                Node.completeWith []
                                    (Node.Activate "a" :: List.map (\i -> Node.Spawn "worker" (E.int i)) [ 1, 2, 3 ])
                            )
                            |> Task.build

                    def =
                        base
                            |> Graph.addNode "split" split
                            |> Graph.addNode "a" (pure "a" [])
                            |> Graph.addNode "worker" (waitsThen "worker" [ Hit "w" ])
                            |> Graph.addNode "dest" (pure "dest" [ Hit "dest" ])
                            |> Graph.startAt "split"
                            |> Graph.joinAll [ "a", "worker" ] "dest"
                            |> Graph.endAt "dest"
                in
                expectRun def <|
                    \exec ->
                        -- dest must run only AFTER all three workers.
                        Expect.equal [ "w", "w", "w", "dest" ] (Runtime.currentState exec).hits
        , test "a nested scatter-gather (join sources at mismatched fan-out depths) fails loudly, not silently" <|
            \_ ->
                let
                    def =
                        base
                            |> Graph.addNode "s" (pure "s" [])
                            |> Graph.addNode "a" (pure "a" [])
                            |> Graph.addNode "b" (pure "b" [])
                            |> Graph.addNode "x" (pure "x" [])
                            |> Graph.addNode "y" (pure "y" [])
                            |> Graph.addNode "j" (pure "j" [ Hit "j" ])
                            |> Graph.startAt "s"
                            |> Graph.fork "s" [ "a", "b" ]
                            |> Graph.fork "a" [ "x", "y" ]
                            |> Graph.joinAll [ "b", "x" ] "j"
                            |> Graph.endAt "y"
                            |> Graph.endAt "j"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal True (isFailed (Runtime.status e))
                            , \e -> Expect.equal 0 (countOf "j" (Runtime.currentState e).hits)
                            ]
                            exec
        , test "FailFast lets a policy-satisfying success win over a same-superstep failure" <|
            \_ ->
                let
                    def =
                        base
                            |> Graph.addNode "s" (pure "s" [])
                            |> Graph.addNode "a" (pure "a" [])
                            |> Graph.addNode "bfail" (failsNode "bfail")
                            |> Graph.addNode "d" (pure "d" [ Hit "d" ])
                            |> Graph.startAt "s"
                            |> Graph.fork "s" [ "a", "bfail" ]
                            |> Graph.joinWith
                                { sources = [ "a", "bfail" ]
                                , policy = AnyCompleted
                                , failurePolicy = FailFast
                                , remaining = LetBranchesFinish
                                , to = "d"
                                }
                            |> Graph.endAt "d"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal 1 (countOf "d" (Runtime.currentState e).hits)
                            , \e -> Expect.equal Completed (Runtime.status e)
                            ]
                            exec
        ]


isFailed : ExecutionStatus -> Bool
isFailed s =
    case s of
        Failed _ ->
            True

        _ ->
            False


base : GraphDefinition String GState GUpdate GEvent GEffect
base =
    Graph.empty (GraphVersion 1) |> Graph.withChannels gChannels


expectRun : GraphDefinition String GState GUpdate GEvent GEffect -> (Execution String GState GEvent GEffect -> Expect.Expectation) -> Expect.Expectation
expectRun def check =
    case compileG def |> Result.andThen run of
        Err message ->
            Expect.fail message

        Ok exec ->
            check exec

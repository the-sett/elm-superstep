module EngineJoinTests exposing (suite)

{-| The join / control-flow regression pins from the adversarial review,
re-expressed against the general-graph engine (`Superstep.Runtime`): join re-fire,
diamond join keying, terminal-execution guard, `route.ended` suppression, the
no-start deadlock, join failure policies, and the loud unsatisfiable-join
failure. **Every pin from the old engine's `JoinFixTests` must survive here.**

Node ids are plain `String`s (so `nodeKey = identity`) to keep the graphs
terse; one-shot nodes are built with `Superstep.Task` — the old model as a
library.
-}

import Expect
import Superstep exposing (CompiledGraph, GraphDefinition)
import Superstep.Channel as Channel
import Superstep.Edge exposing (JoinFailurePolicy(..), JoinPolicy(..), RemainingBranchPolicy(..))
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node
import Superstep.Runtime as Runtime exposing (Execution, ExecutionStatus(..), RuntimeInput(..))
import Superstep.Task as Task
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
    Superstep.compileOrError identity def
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
                            |> Superstep.addNode "a" (pure "a" [])
                            |> Superstep.addNode "b" (waits "b")
                            |> Superstep.addNode "c" (waits "c")
                            |> Superstep.addNode "d" (pure "d" [ Hit "d" ])
                            |> Superstep.startAt "a"
                            |> Superstep.fork "a" [ "b", "c" ]
                            |> Superstep.joinAny [ "b", "c" ] "d"
                            |> Superstep.endAt "d"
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
                            |> Superstep.addNode "plan" (pure "plan" [])
                            |> Superstep.addNode "a1" (waits "a1")
                            |> Superstep.addNode "a2" (pure "a2" [])
                            |> Superstep.addNode "b1" (pure "b1" [])
                            |> Superstep.addNode "b2" (pure "b2" [])
                            |> Superstep.addNode "c" (pure "c" [ Hit "c" ])
                            |> Superstep.startAt "plan"
                            |> Superstep.fork "plan" [ "a1", "a2" ]
                            |> Superstep.connect "a1" "b1"
                            |> Superstep.connect "a2" "b2"
                            |> Superstep.joinAll [ "b1", "b2" ] "c"
                            |> Superstep.endAt "c"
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
                            |> Superstep.addNode "s" (pure "s" [])
                            |> Superstep.addNode "x" (pure "x" [])
                            |> Superstep.addNode "y" (pure "y" [ Hit "y" ])
                            |> Superstep.startAt "s"
                            |> Superstep.connect "s" "x"
                            |> Superstep.connect "x" "y"
                            |> Superstep.endWhen "x" (always True)
                            |> Superstep.endAt "y"
                in
                expectRun def <|
                    \exec ->
                        -- endWhen fires, so y is never scheduled.
                        Expect.equal 0 (countOf "y" (Runtime.currentState exec).hits)
        , test "a Cancelled execution is not resurrected by a late effect result" <|
            \_ ->
                case compileG (base |> Superstep.addNode "a" (waits "a") |> Superstep.startAt "a" |> Superstep.endAt "a") of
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
                            |> Superstep.addNode "plan" (pure "plan" [])
                            |> Superstep.addNode "b" (failsNode "b")
                            |> Superstep.addNode "c" (pure "c" [])
                            |> Superstep.addNode "d" (pure "d" [ Hit "d" ])
                            |> Superstep.addNode "h" (pure "h" [ Hit "h" ])
                            |> Superstep.startAt "plan"
                            |> Superstep.fork "plan" [ "b", "c" ]
                            |> Superstep.joinWith
                                { sources = [ "b", "c" ]
                                , policy = AllCompleted
                                , failurePolicy = RouteFailuresTo "h"
                                , remaining = LetBranchesFinish
                                , to = "d"
                                }
                            |> Superstep.endAt "d"
                            |> Superstep.endAt "h"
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
                            |> Superstep.addNode "plan" (pure "plan" [])
                            |> Superstep.addNode "b" (failsNode "b")
                            |> Superstep.addNode "c" (pure "c" [])
                            |> Superstep.addNode "d" (pure "d" [ Hit "d" ])
                            |> Superstep.startAt "plan"
                            |> Superstep.fork "plan" [ "b", "c" ]
                            |> Superstep.joinWith
                                { sources = [ "b", "c" ]
                                , policy = AllCompleted
                                , failurePolicy = ContinueWithSuccesses
                                , remaining = LetBranchesFinish
                                , to = "d"
                                }
                            |> Superstep.endAt "d"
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
                            |> Superstep.addNode "a" (pure "a" [ Hit "a" ])
                            |> Superstep.startWith [ Superstep.startWhen (\_ -> False) "a" ]
                            |> Superstep.endAt "a"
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
                            |> Superstep.addNode "s" (pure "s" [])
                            |> Superstep.addNode "a" (waits "a")
                            |> Superstep.addNode "b" (waits "b")
                            |> Superstep.addNode "c" (pure "c" [])
                            |> Superstep.addNode "m" (pure "m" [ Hit "m" ])
                            |> Superstep.addNode "f" (pure "f" [ Hit "f" ])
                            |> Superstep.startAt "s"
                            |> Superstep.fork "s" [ "a", "b", "c" ]
                            |> Superstep.joinAll [ "a", "b" ] "m"
                            |> Superstep.joinAny [ "m", "c" ] "f"
                            |> Superstep.endAt "f"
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
                            |> Superstep.addNode "split" split
                            |> Superstep.addNode "a" (pure "a" [])
                            |> Superstep.addNode "worker" (waitsThen "worker" [ Hit "w" ])
                            |> Superstep.addNode "dest" (pure "dest" [ Hit "dest" ])
                            |> Superstep.startAt "split"
                            |> Superstep.joinAll [ "a", "worker" ] "dest"
                            |> Superstep.endAt "dest"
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
                            |> Superstep.addNode "s" (pure "s" [])
                            |> Superstep.addNode "a" (pure "a" [])
                            |> Superstep.addNode "b" (pure "b" [])
                            |> Superstep.addNode "x" (pure "x" [])
                            |> Superstep.addNode "y" (pure "y" [])
                            |> Superstep.addNode "j" (pure "j" [ Hit "j" ])
                            |> Superstep.startAt "s"
                            |> Superstep.fork "s" [ "a", "b" ]
                            |> Superstep.fork "a" [ "x", "y" ]
                            |> Superstep.joinAll [ "b", "x" ] "j"
                            |> Superstep.endAt "y"
                            |> Superstep.endAt "j"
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
                            |> Superstep.addNode "s" (pure "s" [])
                            |> Superstep.addNode "a" (pure "a" [])
                            |> Superstep.addNode "bfail" (failsNode "bfail")
                            |> Superstep.addNode "d" (pure "d" [ Hit "d" ])
                            |> Superstep.startAt "s"
                            |> Superstep.fork "s" [ "a", "bfail" ]
                            |> Superstep.joinWith
                                { sources = [ "a", "bfail" ]
                                , policy = AnyCompleted
                                , failurePolicy = FailFast
                                , remaining = LetBranchesFinish
                                , to = "d"
                                }
                            |> Superstep.endAt "d"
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
    Superstep.empty (GraphVersion 1) |> Superstep.withChannels gChannels


expectRun : GraphDefinition String GState GUpdate GEvent GEffect -> (Execution String GState GEvent GEffect -> Expect.Expectation) -> Expect.Expectation
expectRun def check =
    case compileG def |> Result.andThen run of
        Err message ->
            Expect.fail message

        Ok exec ->
            check exec

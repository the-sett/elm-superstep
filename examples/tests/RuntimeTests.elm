module RuntimeTests exposing (suite)

import Example.Research as R exposing (Effect(..), NodeId(..), Phase(..))
import Expect
import Superstep exposing (CompiledGraph)
import Superstep.Id exposing (EffectId(..), ExecutionId(..))
import Superstep.Runtime as Runtime exposing (ExecutionStatus(..), RuntimeInput(..), TraceEvent(..))
import Test exposing (Test, describe, test)


{-| End-to-end execution of the research workflow on the general engine,
plus the semantics that distinguish a Pregel-style engine from an FSM:
parallel branch merge via a join, a human interrupt, and clean termination.
-}
suite : Test
suite =
    describe "Runtime end-to-end (research workflow)"
        [ test "the demo runs to a completed, published state" <|
            \_ ->
                case R.demo of
                    Err message ->
                        Expect.fail message

                    Ok result ->
                        Expect.all
                            [ \r -> Expect.equal Completed r.status
                            , \r -> Expect.equal Done r.finalState.phase
                            , \r -> Expect.equal (Just "https://example.test/publications/1") r.finalState.publication
                            , \r -> Expect.equal (Just 70) r.finalState.review
                            , \r -> Expect.equal (Just True) r.finalState.approved
                            , \r -> Expect.equal 1 r.finalState.drafts
                            ]
                            result
        , test "parallel searches merge both branches' findings through the join" <|
            \_ ->
                case R.demo of
                    Err message ->
                        Expect.fail message

                    Ok result ->
                        Expect.all
                            [ \fs -> Expect.equal 3 (List.length fs)
                            , \fs -> Expect.equal True (List.member "web: finding A" fs)
                            , \fs -> Expect.equal True (List.member "web: finding B" fs)
                            , \fs -> Expect.equal True (List.member "docs: finding C" fs)
                            ]
                            result.finalState.findings
        , test "the trace records a join firing, an interrupt and completion" <|
            \_ ->
                case R.demo of
                    Err message ->
                        Expect.fail message

                    Ok result ->
                        Expect.all
                            [ \evs -> Expect.equal True (List.any isJoinSatisfied evs)
                            , \evs -> Expect.equal True (List.any isInterruptCreated evs)
                            , \evs -> Expect.equal True (List.any isCompleted evs)
                            ]
                            result.trace
        , test "execution pauses at the human-approval interrupt before resuming" <|
            \_ ->
                case R.compiledGraph of
                    Err _ ->
                        Expect.fail "graph did not compile"

                    Ok graph ->
                        case Runtime.start graph (ExecutionId "pause-test") (R.initialState "topic") of
                            Err err ->
                                Expect.fail (Runtime.runtimeErrorToString err)

                            Ok reduction ->
                                -- Drive only up to (not through) the interrupt.
                                case driveUntilInterrupt graph reduction.execution 200 of
                                    Err err ->
                                        Expect.fail (Runtime.runtimeErrorToString err)

                                    Ok exec ->
                                        Expect.all
                                            [ \e -> Expect.equal Interrupted (Runtime.status e)
                                            , \e -> Expect.equal 1 (List.length (Runtime.activeInterrupts e))
                                            , \e -> Expect.equal AwaitingHuman (Runtime.currentState e).phase
                                            ]
                                            exec
        , test "a stale/duplicate effect result never mutates graph state" <|
            \_ ->
                case R.compiledGraph of
                    Err _ ->
                        Expect.fail "graph did not compile"

                    Ok graph ->
                        case Runtime.start graph (ExecutionId "stale-test") (R.initialState "topic") of
                            Err err ->
                                Expect.fail (Runtime.runtimeErrorToString err)

                            Ok reduction ->
                                -- Feed a result for an effect id that isn't pending.
                                case Runtime.reduce graph (ExternalResult { effectId = EffectId "nope", event = R.PlanReturned "x" }) reduction.execution of
                                    Err err ->
                                        Expect.fail (Runtime.runtimeErrorToString err)

                                    Ok r2 ->
                                        Expect.all
                                            [ \red -> Expect.equal (Runtime.currentState reduction.execution) (Runtime.currentState red.execution)
                                            , \red -> Expect.equal True (List.any isStale red.trace)
                                            ]
                                            r2
        , test "an unrouted external event is dropped without touching state" <|
            \_ ->
                case R.compiledGraph of
                    Err _ ->
                        Expect.fail "graph did not compile"

                    Ok graph ->
                        case Runtime.start graph (ExecutionId "unrouted-test") (R.initialState "topic") of
                            Err err ->
                                Expect.fail (Runtime.runtimeErrorToString err)

                            Ok reduction ->
                                -- The research graph declares no routes at all.
                                case Runtime.reduce graph (ExternalEvent (R.PlanReturned "x")) reduction.execution of
                                    Err err ->
                                        Expect.fail (Runtime.runtimeErrorToString err)

                                    Ok r2 ->
                                        Expect.all
                                            [ \red -> Expect.equal (Runtime.currentState reduction.execution) (Runtime.currentState red.execution)
                                            , \red -> Expect.equal True (List.member EventDropped red.trace)
                                            ]
                                            r2
        ]


driveUntilInterrupt :
    CompiledGraph NodeId R.State R.Update R.Event Effect
    -> Runtime.Execution NodeId R.State R.Event Effect
    -> Int
    -> Result Runtime.RuntimeError (Runtime.Execution NodeId R.State R.Event Effect)
driveUntilInterrupt graph exec fuel =
    if fuel <= 0 then
        Ok exec

    else
        case Runtime.status exec of
            WaitingForEffects ->
                case Runtime.pendingEffects exec of
                    pending :: _ ->
                        Runtime.reduce graph
                            (ExternalResult { effectId = pending.effectId, event = R.stubInterpret pending.payload })
                            exec
                            |> Result.andThen (\r -> driveUntilInterrupt graph r.execution (fuel - 1))

                    [] ->
                        Ok exec

            _ ->
                Ok exec


isJoinSatisfied : TraceEvent NodeId -> Bool
isJoinSatisfied event =
    case event of
        JoinSatisfied _ ->
            True

        _ ->
            False


isInterruptCreated : TraceEvent NodeId -> Bool
isInterruptCreated event =
    case event of
        InterruptCreated _ ->
            True

        _ ->
            False


isCompleted : TraceEvent NodeId -> Bool
isCompleted event =
    case event of
        ExecutionCompleted ->
            True

        _ ->
            False


isStale : TraceEvent NodeId -> Bool
isStale event =
    case event of
        StaleResultIgnored _ ->
            True

        _ ->
            False

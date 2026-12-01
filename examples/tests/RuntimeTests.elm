module RuntimeTests exposing (suite)

{-| Tests that `Example.Research` runs from start to finish on the engine,
through its join and its approval interrupt, and that inputs which reach no
node leave its state alone.

The research workflow plans, runs two searches in parallel, joins them into
one step, drafts, reviews, and asks a person to approve a draft whose review
score is middling. A _join_ schedules a node once all of its sources have
completed. An _interrupt_ suspends a node until a value is fed in to resume it.
The run is driven with no host: `Example.Research.stubInterpret` answers each
effect with a fixed success, and its review score of 70 always sends the draft
to approval.

The tests establish six things. `Example.Research.demo`, which also grants the
approval, ends `Completed` with the phase `Done`, the publication address, a
review of 70, the approval recorded and one draft. Its findings are exactly the
two from the web search and the one from the document search. Its trace
includes a join firing, an interrupt being created, and the execution
completing. Answering effects alone, without resuming anything, stops the run
at `Interrupted` with one interrupt and the phase `AwaitingHuman`. A result
for an effect id the engine never issued is traced as stale and leaves the
state as it was. An external event, in a graph that declares no routes, is
traced as dropped and leaves the state as it was.

They do not cover revision, where a review scoring below 60 sends the first
draft back to `Draft` to be written again, nor a declined approval, a failed
effect or a retry, or a second result for an effect id the engine did issue.
The fifth test's description speaks of stale or duplicate results, but only
the never-issued id is tested.

-}

import Example.Research as R exposing (Effect(..), NodeId(..), Phase(..))
import Expect
import Superstep exposing (CompiledGraph)
import Superstep.Id exposing (EffectId(..), ExecutionId(..))
import Superstep.Runtime as Runtime exposing (ExecutionStatus(..), RuntimeInput(..), TraceEvent(..))
import Test exposing (Test, describe, test)


{-| The research workflow's runtime tests: the finished demo run, its findings
and trace, the pause at the approval interrupt, a result for an unknown effect,
and an unrouted event.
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
                                -- "nope" is an id the engine never issued.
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


{-| Runs `exec` forward by answering its effects, and returns the execution it
stops at.

While the execution waits for effects, it is fed
`Example.Research.stubInterpret`'s result for one pending effect. It stops at
any other status, including `Interrupted`, since it never resumes an
interrupt, and when `fuel` inputs have been fed. It returns the first error the
engine reports.

-}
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


{-| Tells whether a trace event records a join firing.
-}
isJoinSatisfied : TraceEvent NodeId -> Bool
isJoinSatisfied event =
    case event of
        JoinSatisfied _ ->
            True

        _ ->
            False


{-| Tells whether a trace event records an interrupt being created.
-}
isInterruptCreated : TraceEvent NodeId -> Bool
isInterruptCreated event =
    case event of
        InterruptCreated _ ->
            True

        _ ->
            False


{-| Tells whether a trace event records the execution completing.
-}
isCompleted : TraceEvent NodeId -> Bool
isCompleted event =
    case event of
        ExecutionCompleted ->
            True

        _ ->
            False


{-| Tells whether a trace event records an effect result being ignored as
stale.
-}
isStale : TraceEvent NodeId -> Bool
isStale event =
    case event of
        StaleResultIgnored _ ->
            True

        _ ->
            False

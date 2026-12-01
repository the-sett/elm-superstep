module PersistenceTests exposing (suite)

{-| Tests that an execution can be written down as JSON and read back, and
that replaying a recorded list of inputs rebuilds the same execution. The
workflow and its codecs are `Example.Research`'s.

An execution holds all the data of a run, the application state and the
engine's scheduling records alike, and no functions, so with codecs for the
application's types it can be encoded as JSON. An _input log_ is a list of the
inputs fed to an execution after its start, recorded by whoever fed them.
_Replay_ runs the start again and then feeds the logged inputs in order. The
engine is a pure function of its inputs, so a replay should arrive at the
execution the original run arrived at.

The tests establish four things. The execution right after the start, in which
`Plan` waits on its one effect, decodes to an execution with the same state,
status and superstep and the same numbers of pending effects and active
instances, and encodes again to the same JSON. An execution started in the same
way is `WaitingForEffects` with one pending effect, which shows that the round
trip is made on an execution with an effect outstanding. Running the workflow with `Example.Research.stubInterpret`
answering every effect and every approval granted, while recording the inputs,
and then replaying the log from the same execution id and initial state gives
an execution whose encoded JSON is identical to the original's. Five of the six
kinds of runtime input survive `encodeInput` followed by `inputDecoder`.

They do not cover the round trip of an execution holding barriers, interrupts,
timers or queued events, the round trip of a `ResumeInterrupt` input, or the
replay of a run in which an effect fails or a node is retried. The replay test
does not check what status the recorded run stopped at.

-}

import Example.Research as R exposing (Effect, NodeId)
import Expect
import Superstep exposing (CompiledGraph)
import Superstep.Id exposing (ExecutionId(..))
import Superstep.Persistence as Persistence
import Superstep.Runtime as Runtime exposing (ExecutionStatus(..), RuntimeInput(..))
import Json.Decode as D
import Json.Encode as E
import Test exposing (Test, describe, test)


{-| The persistence tests: the JSON round trip of an execution, the status of
the execution that round trip is made on, replay of a recorded input log, and
the round trip of individual inputs.

The first test's description calls its subject a checkpointed execution. It is
the one execution reached right after the start.

-}
suite : Test
suite =
    describe "Persistence"
        [ test "a checkpointed execution encodes and decodes losslessly (stable re-encode)" <|
            \_ ->
                case R.compiledGraph of
                    Err _ ->
                        Expect.fail "graph did not compile"

                    Ok graph ->
                        case Runtime.start graph (ExecutionId "persist-test") (R.initialState "topic") of
                            Err err ->
                                Expect.fail (Runtime.runtimeErrorToString err)

                            Ok reduction ->
                                let
                                    exec =
                                        reduction.execution

                                    encoded =
                                        Persistence.encodeExecution R.codecs exec

                                    decoded =
                                        D.decodeValue (Persistence.executionDecoder R.codecs R.nodeKey) encoded
                                in
                                case decoded of
                                    Err err ->
                                        Expect.fail ("decode failed: " ++ D.errorToString err)

                                    Ok exec2 ->
                                        Expect.all
                                            [ \e -> Expect.equal (Runtime.currentState exec) (Runtime.currentState e)
                                            , \e -> Expect.equal (Runtime.status exec) (Runtime.status e)
                                            , \e -> Expect.equal (Runtime.superstepOf exec) (Runtime.superstepOf e)
                                            , \e -> Expect.equal (List.length (Runtime.pendingEffects exec)) (List.length (Runtime.pendingEffects e))
                                            , \e -> Expect.equal (List.length (Runtime.activeInstances exec)) (List.length (Runtime.activeInstances e))
                                            , \e -> Expect.equal (E.encode 0 encoded) (E.encode 0 (Persistence.encodeExecution R.codecs e))
                                            ]
                                            exec2
        , test "the execution was actually waiting for an effect at the checkpoint" <|
            \_ ->
                case R.compiledGraph of
                    Err _ ->
                        Expect.fail "graph did not compile"

                    Ok graph ->
                        case Runtime.start graph (ExecutionId "persist-test-2") (R.initialState "topic") of
                            Err err ->
                                Expect.fail (Runtime.runtimeErrorToString err)

                            Ok reduction ->
                                Expect.all
                                    [ \e -> Expect.equal WaitingForEffects (Runtime.status e)
                                    , \e -> Expect.equal 1 (List.length (Runtime.pendingEffects e))
                                    ]
                                    reduction.execution
        , test "event replay: a recorded input log reconstructs the exact execution" <|
            \_ ->
                case R.compiledGraph of
                    Err _ ->
                        Expect.fail "graph did not compile"

                    Ok graph ->
                        case Runtime.start graph (ExecutionId "replay-test") (R.initialState "topic") of
                            Err err ->
                                Expect.fail (Runtime.runtimeErrorToString err)

                            Ok reduction ->
                                case driveRecording graph reduction.execution [] 200 of
                                    Err message ->
                                        Expect.fail message

                                    Ok ( finalExec, inputLog ) ->
                                        case Persistence.replay graph (ExecutionId "replay-test") (R.initialState "topic") inputLog of
                                            Err err ->
                                                Expect.fail (Runtime.runtimeErrorToString err)

                                            Ok replayed ->
                                                Expect.equal
                                                    (E.encode 0 (Persistence.encodeExecution R.codecs finalExec))
                                                    (E.encode 0 (Persistence.encodeExecution R.codecs replayed))
        , test "the input log itself round-trips through its codec" <|
            \_ ->
                let
                    inputs =
                        [ ExternalResult { effectId = Superstep.Id.EffectId "e1", event = R.PlanReturned "p" }
                        , ExternalEvent (R.DraftReturned "d")
                        , TimerFired "tok"
                        , RetryEffect (Superstep.Id.EffectId "e2")
                        , CancelExecution
                        ]

                    roundTrip input =
                        Persistence.encodeInput R.codecs input
                            |> D.decodeValue (Persistence.inputDecoder R.codecs)
                in
                inputs
                    |> List.map roundTrip
                    |> Expect.equal (List.map Ok inputs)
        ]


{-| Runs `exec` forward and returns the execution it stops at, together with
`log` extended by every input fed to it, in order.

While the execution waits for effects, the input is
`Example.Research.stubInterpret`'s result for one pending effect. While it is
interrupted, the input resumes one interrupt with `true`, which approves it. It
stops at any other status, and when `fuel` inputs have been fed, so an `Ok`
result is not necessarily a finished run. It returns the first rejection by the
engine as a message.

-}
driveRecording :
    CompiledGraph NodeId R.State R.Update R.Event Effect
    -> Runtime.Execution NodeId R.State R.Event Effect
    -> List (RuntimeInput R.Event)
    -> Int
    -> Result String ( Runtime.Execution NodeId R.State R.Event Effect, List (RuntimeInput R.Event) )
driveRecording graph exec log fuel =
    if fuel <= 0 then
        Ok ( exec, log )

    else
        case Runtime.status exec of
            WaitingForEffects ->
                case Runtime.pendingEffects exec of
                    pending :: _ ->
                        let
                            input =
                                ExternalResult { effectId = pending.effectId, event = R.stubInterpret pending.payload }
                        in
                        Runtime.reduce graph input exec
                            |> Result.mapError Runtime.runtimeErrorToString
                            |> Result.andThen (\r -> driveRecording graph r.execution (log ++ [ input ]) (fuel - 1))

                    [] ->
                        Ok ( exec, log )

            Interrupted ->
                case Runtime.activeInterrupts exec of
                    istate :: _ ->
                        let
                            input =
                                ResumeInterrupt istate.interruptId (E.bool True)
                        in
                        Runtime.reduce graph input exec
                            |> Result.mapError Runtime.runtimeErrorToString
                            |> Result.andThen (\r -> driveRecording graph r.execution (log ++ [ input ]) (fuel - 1))

                    [] ->
                        Ok ( exec, log )

            _ ->
                Ok ( exec, log )

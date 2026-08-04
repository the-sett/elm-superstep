module PersistenceTests exposing (suite)

import Example.Research as R exposing (Effect, NodeId)
import Expect
import Superstep exposing (CompiledGraph)
import Superstep.Id exposing (ExecutionId(..))
import Superstep.Persistence as Persistence
import Superstep.Runtime as Runtime exposing (ExecutionStatus(..), RuntimeInput(..))
import Json.Decode as D
import Json.Encode as E
import Test exposing (Test, describe, test)


{-| An execution is pure data — application state AND the full scheduler.
Given application codecs it must round-trip through JSON losslessly, and the
engine's determinism must make a recorded input log reconstruct the exact
execution.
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
                                                -- Byte-for-byte identical persisted form.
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


{-| Drive the demo with the stub interpreter, recording every input fed in.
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

module MonitorTests exposing (suite)

{-| The long-lived example, driven headlessly: a server-shaped execution that
rests at `Listening`, reacts to routed heartbeats, re-arms deadline timers,
publishes internal alerts, and shuts down cleanly.
-}

import Example.Monitor as M exposing (Event(..))
import Expect
import Superstep.Id exposing (ExecutionId(..))
import Superstep.Runtime as Runtime exposing (ExecutionStatus(..), RuntimeInput(..))
import Test exposing (Test, describe, test)


start : Result String (Runtime.Reduction M.NodeId M.State M.Event M.Effect)
start =
    case M.compiledGraph of
        Err findings ->
            Err (String.join "; " (List.map .message findings))

        Ok graph ->
            Runtime.start graph (ExecutionId "monitor") M.initialState
                |> Result.mapError Runtime.runtimeErrorToString


feed : RuntimeInput M.Event -> Result String (Runtime.Reduction M.NodeId M.State M.Event M.Effect) -> Result String (Runtime.Reduction M.NodeId M.State M.Event M.Effect)
feed input acc =
    case ( acc, M.compiledGraph ) of
        ( Ok r, Ok graph ) ->
            Runtime.reduce graph input r.execution
                |> Result.mapError Runtime.runtimeErrorToString

        ( Err e, _ ) ->
            Err e

        ( _, Err _ ) ->
            Err "graph did not compile"


suite : Test
suite =
    describe "Heartbeat monitor (long-lived, server-shaped)"
        [ test "starts Listening with an armed deadline and never completes on its own" <|
            \_ ->
                start
                    |> Result.map
                        (\r ->
                            ( Runtime.status r.execution
                            , List.length r.timers
                            , List.length (Runtime.activeInstances r.execution)
                            )
                        )
                    |> Expect.equal (Ok ( Listening, 1, 2 ))
        , test "heartbeats are recorded and each re-arms the deadline" <|
            \_ ->
                start
                    |> feed (ExternalEvent (Heartbeat "svc-a"))
                    |> feed (ExternalEvent (Heartbeat "svc-b"))
                    |> Result.map
                        (\r ->
                            ( (Runtime.currentState r.execution).beats
                            , List.length (Runtime.pendingTimers r.execution)
                            )
                        )
                    |> Expect.equal (Ok ( [ "svc-a", "svc-b" ], 1 ))
        , test "a missed deadline publishes an internal alert and notifies ops (awaited, then acked)" <|
            \_ ->
                start
                    |> Result.andThen
                        (\r ->
                            case Runtime.pendingTimers r.execution of
                                [ timer ] ->
                                    feed (TimerFired timer.token) (Ok r)

                                _ ->
                                    Err "expected one armed deadline"
                        )
                    |> Result.andThen
                        (\r ->
                            let
                                afterFire =
                                    ( (Runtime.currentState r.execution).alerts
                                    , List.map .payload (Runtime.pendingEffects r.execution)
                                    , Runtime.status r.execution
                                    )
                            in
                            if afterFire /= ( [ "watchdog" ], [ M.NotifyOps "heartbeat deadline missed" ], WaitingForEffects ) then
                                Err "unexpected state after the deadline fired"

                            else
                                case Runtime.pendingEffects r.execution of
                                    [ pending ] ->
                                        feed (ExternalResult { effectId = pending.effectId, event = OpsNotified }) (Ok r)

                                    _ ->
                                        Err "expected the ops notification in flight"
                        )
                    |> Result.map (\r -> ( Runtime.status r.execution, List.length (Runtime.pendingTimers r.execution) ))
                    |> Expect.equal (Ok ( Listening, 1 ))
        , test "shutdown deactivates both nodes and the execution completes" <|
            \_ ->
                start
                    |> feed (ExternalEvent (Heartbeat "svc-a"))
                    |> feed (ExternalEvent Shutdown)
                    |> Result.map
                        (\r ->
                            ( Runtime.status r.execution
                            , (Runtime.currentState r.execution).shutdown
                            , List.length (Runtime.activeInstances r.execution)
                            )
                        )
                    |> Expect.equal (Ok ( Completed, True, 0 ))
        ]

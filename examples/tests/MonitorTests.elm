module MonitorTests exposing (suite)

{-| Tests that an execution which is meant to stay alive, rather than run to an
end, rests, reacts and stops as intended. The execution is `Example.Monitor`, a
watchdog that expects heartbeats and raises an alert when its deadline passes
without one.

Such an execution is correct only if it settles into waiting instead of
completing. It is `Listening` when it has active instances, no effect result
outstanding and no interrupt. The tests run it with no host: each one starts
the execution, feeds it inputs directly, and reads its status, state, pending
timers and effects, and active instances.

They establish four things. After the start the execution is `Listening`, with
one timer requested and both nodes active. Two heartbeats are both recorded and
leave one pending timer, so asking for the deadline again replaces it rather
than adding another. Firing the deadline records one alert from `"watchdog"`
and leaves one `NotifyOps` effect pending with the status `WaitingForEffects`,
and feeding back that effect's result returns the execution to `Listening` with
one pending timer. A heartbeat followed by `Shutdown` leaves the execution
`Completed`, with `shutdown` set and nothing active.

They do not cover the firing of a deadline timer that a heartbeat has replaced,
events that arrive while a notification is outstanding, a second missed
deadline, anything fed after `Shutdown`, or the length of the deadline. That the
execution never completes without `Shutdown` is shown only by its status right
after the start.

-}

import Example.Monitor as M exposing (Event(..))
import Expect
import Superstep.Id exposing (ExecutionId(..))
import Superstep.Runtime as Runtime exposing (ExecutionStatus(..), RuntimeInput(..))
import Test exposing (Test, describe, test)


{-| Returns the reduction of starting the monitor under the execution id
`"monitor"`, or a message saying why the graph did not compile or the start was
rejected.
-}
start : Result String (Runtime.Reduction M.NodeId M.State M.Event M.Effect)
start =
    case M.compiledGraph of
        Err findings ->
            Err (String.join "; " (List.map .message findings))

        Ok graph ->
            Runtime.start graph (ExecutionId "monitor") M.initialState
                |> Result.mapError Runtime.runtimeErrorToString


{-| Returns the reduction of feeding `input` to the execution in `acc`, so that
inputs can be chained in a pipeline after `start`. An error in `acc` is passed
on unchanged, and the engine's rejection of `input` becomes a message.
-}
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


{-| The monitor's tests: its resting state after the start, heartbeats, a
missed deadline and its acknowledgement, and shutdown.

The first test's description says the monitor never completes on its own. What
it checks is the status right after the start.

-}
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

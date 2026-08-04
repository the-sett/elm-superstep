module Superstep.Driver exposing
    ( Config
    , Driver, Msg
    , start, update, resume, retry, notify
    , execution, trace, lastError
    , Dispatch, plan, delayFor
    )

{-| A reusable, effectful host loop for the pure engine — the `graph-host-elm`
layer: Cmd-based effect integration for browser (and Node) Elm.

Every host repeats the same crank: `reduce`, dispatch the returned
`ScheduledEffect`s, realise the returned `ScheduledTimer`s, correlate results
back, reduce again. This module owns that loop as a nested-TEA component; the
application supplies only an **interpreter** turning one effect description
into a `Task`.

    config : Driver.Config NodeId State Update Event Effect Msg
    config =
        { graph = graph
        , interpret = interpret     -- effect -> Task Never event
        , toMsg = GotDriverMsg
        }

The interpreter returns `Task Never event`: transport errors must be folded
into the application's *event* type, so a failure re-enters the engine as a
classified domain event and the node's own pure `RetryPolicy` drives
re-attempts through the checkpointed path.

The driver also realises the engine's **timers** (`Process.sleep`, feeding
`TimerFired` back in) and *times* retry backoff: a re-emitted effect
(attempt ≥ 2) is dispatched after the delay computed from its node's
`Backoff` policy. The decision logic is pure and testable (`plan`,
`delayFor`); only the thin `Cmd` shell sleeps and performs tasks.

Uncorrelated external events (the inputs of a `Listening` execution's routing
edges) enter through `notify`.

This module performs no HTTP itself and knows nothing about any API: all
actual I/O lives in the injected interpreter.

@docs Config
@docs Driver, Msg
@docs start, update, resume, retry, notify
@docs execution, trace, lastError
@docs Dispatch, plan, delayFor

-}

import Superstep exposing (CompiledGraph)
import Superstep.Id exposing (EffectId, ExecutionId, InterruptId)
import Superstep.Node as Node
import Superstep.Runtime as Runtime
    exposing
        ( Execution
        , RuntimeError
        , RuntimeInput(..)
        , ScheduledEffect
        , ScheduledTimer
        , TraceEvent
        )
import Json.Encode
import Process
import Task exposing (Task)
import Time


{-| Everything the driver needs from the application:

  - `graph` — the compiled graph to execute;
  - `interpret` — the effect interpreter (all real I/O lives here);
  - `toMsg` — how to wrap the driver's messages into the application's `Msg`.

-}
type alias Config nodeId state update event effect msg =
    { graph : CompiledGraph nodeId state update event effect
    , interpret : ScheduledEffect nodeId effect -> Task Never event
    , toMsg : Msg event -> msg
    }


{-| The driver's state: the current `Execution` plus the accumulated trace.
Opaque; read it with `execution`, `trace` and `lastError`.
-}
type Driver nodeId state event effect
    = Driver
        { exec : Execution nodeId state event effect
        , traceLog : List (TraceEvent nodeId)
        , err : Maybe RuntimeError
        }


{-| The driver's internal message: a delivered effect result (correlated by
effect id) or a due timer. Constructed only by the driver's own commands.
-}
type Msg event
    = Delivered EffectId event
    | TimerDue String


{-| Begin an execution and dispatch its first effects and timers.
-}
start :
    Config nodeId state update event effect msg
    -> ExecutionId
    -> state
    -> Result RuntimeError ( Driver nodeId state event effect, Cmd msg )
start config executionId initial =
    Runtime.start config.graph executionId initial
        |> Result.map
            (\reduction ->
                ( Driver
                    { exec = reduction.execution
                    , traceLog = reduction.trace
                    , err = Nothing
                    }
                , dispatchAll config reduction
                )
            )


{-| Handle a driver message: feed the delivered result (or due timer) into
the engine and realise whatever new effects and timers it requests.
-}
update :
    Config nodeId state update event effect msg
    -> Msg event
    -> Driver nodeId state event effect
    -> ( Driver nodeId state event effect, Cmd msg )
update config msg driver =
    case msg of
        Delivered effectId event ->
            applyInput config (ExternalResult { effectId = effectId, event = event }) driver

        TimerDue token ->
            applyInput config (TimerFired token) driver


{-| Feed an uncorrelated external event into the execution's routing edges —
how the outside world reaches a `Listening` execution.
-}
notify :
    Config nodeId state update event effect msg
    -> event
    -> Driver nodeId state event effect
    -> ( Driver nodeId state event effect, Cmd msg )
notify config event driver =
    applyInput config (ExternalEvent event) driver


{-| Resume a pending interrupt with a JSON payload (e.g. a human decision).
-}
resume :
    Config nodeId state update event effect msg
    -> InterruptId
    -> Json.Encode.Value
    -> Driver nodeId state event effect
    -> ( Driver nodeId state event effect, Cmd msg )
resume config interruptId value driver =
    applyInput config (ResumeInterrupt interruptId value) driver


{-| Manually re-dispatch a still-pending effect (e.g. one whose response was
lost). The engine re-emits it with a bumped attempt.
-}
retry :
    Config nodeId state update event effect msg
    -> EffectId
    -> Driver nodeId state event effect
    -> ( Driver nodeId state event effect, Cmd msg )
retry config effectId driver =
    applyInput config (RetryEffect effectId) driver


{-| The current execution, for inspection with the `Superstep.Runtime` accessors
(`status`, `currentState`, `pendingEffects`, `activeInterrupts`, …).
-}
execution : Driver nodeId state event effect -> Execution nodeId state event effect
execution (Driver d) =
    d.exec


{-| The accumulated trace, oldest first.
-}
trace : Driver nodeId state event effect -> List (TraceEvent nodeId)
trace (Driver d) =
    d.traceLog


{-| The most recent `RuntimeError`, if the last input was rejected. Cleared
by the next successful input.
-}
lastError : Driver nodeId state event effect -> Maybe RuntimeError
lastError (Driver d) =
    d.err



-- INTERNAL LOOP ---------------------------------------------------------------


applyInput :
    Config nodeId state update event effect msg
    -> RuntimeInput event
    -> Driver nodeId state event effect
    -> ( Driver nodeId state event effect, Cmd msg )
applyInput config input (Driver d) =
    case Runtime.reduce config.graph input d.exec of
        Ok reduction ->
            ( Driver
                { exec = reduction.execution
                , traceLog = d.traceLog ++ reduction.trace
                , err = Nothing
                }
            , dispatchAll config reduction
            )

        Err runtimeError ->
            ( Driver { d | err = Just runtimeError }, Cmd.none )


dispatchAll :
    Config nodeId state update event effect msg
    -> { r | effects : List (ScheduledEffect nodeId effect), timers : List (ScheduledTimer nodeId) }
    -> Cmd msg
dispatchAll config reduction =
    Cmd.batch
        (List.map (dispatchCmd config) (plan config.graph reduction.effects)
            ++ List.map (timerCmd config) reduction.timers
        )



-- DISPATCH PLANNING (pure) ----------------------------------------------------


{-| One planned dispatch: the effect to interpret, after how long, and
whether the delay should be jittered.
-}
type alias Dispatch nodeId effect =
    { scheduled : ScheduledEffect nodeId effect
    , delayMs : Int
    , jittered : Bool
    }


{-| Plan the dispatch of a reduction's effects. Pure — the decision half of
the loop, separated from the `Cmd` shell so it can be unit-tested.
-}
plan :
    CompiledGraph nodeId state update event effect
    -> List (ScheduledEffect nodeId effect)
    -> List (Dispatch nodeId effect)
plan graph effects =
    List.map
        (\scheduled ->
            let
                delay =
                    delayFor graph scheduled
            in
            { scheduled = scheduled, delayMs = delay.delayMs, jittered = delay.jittered }
        )
        effects


{-| The backoff delay before dispatching an effect, computed from its owning
node's declared `Backoff` policy and the effect's attempt number. First
attempts dispatch immediately; attempt `n ≥ 2` of an `Exponential` policy
waits `min maximum (initial * 2 ^ (n - 2))` milliseconds.
-}
delayFor :
    CompiledGraph nodeId state update event effect
    -> ScheduledEffect nodeId effect
    -> { delayMs : Int, jittered : Bool }
delayFor graph scheduled =
    let
        none =
            { delayMs = 0, jittered = False }
    in
    if scheduled.attempt <= 1 then
        none

    else
        case Superstep.lookupNode graph (Superstep.graphNodeKey graph scheduled.owner.nodeId) of
            Nothing ->
                none

            Just node ->
                case node.retry.backoff of
                    Node.Immediate ->
                        none

                    Node.Fixed ms ->
                        { delayMs = ms, jittered = False }

                    Node.Exponential { initial, maximum, jitter } ->
                        { delayMs = min maximum (initial * 2 ^ (scheduled.attempt - 2))
                        , jittered = jitter == Node.FullJitter
                        }



-- DISPATCH SHELL (the only impure part) ---------------------------------------


dispatchCmd :
    Config nodeId state update event effect msg
    -> Dispatch nodeId effect
    -> Cmd msg
dispatchCmd config dispatch =
    delayTask dispatch
        |> Task.andThen (\() -> config.interpret dispatch.scheduled)
        |> Task.perform (Delivered dispatch.scheduled.effectId)
        |> Cmd.map config.toMsg


timerCmd :
    Config nodeId state update event effect msg
    -> ScheduledTimer nodeId
    -> Cmd msg
timerCmd config timer =
    Process.sleep (toFloat timer.delayMs)
        |> Task.perform (\() -> TimerDue timer.token)
        |> Cmd.map config.toMsg


delayTask : Dispatch nodeId effect -> Task Never ()
delayTask dispatch =
    if dispatch.delayMs <= 0 then
        Task.succeed ()

    else if dispatch.jittered then
        -- Full jitter: uniform-ish in [0, delayMs], seeded from the clock
        -- (the engine itself stays clock-free; jitter is a host concern).
        Time.now
            |> Task.andThen
                (\now ->
                    Process.sleep (toFloat (modBy (dispatch.delayMs + 1) (Time.posixToMillis now)))
                )

    else
        Process.sleep (toFloat dispatch.delayMs)

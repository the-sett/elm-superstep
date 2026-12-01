module Superstep.Driver exposing
    ( Config
    , Driver, Msg
    , start, restore, update, resume, retry, cancel, notify
    , execution, trace, lastError
    , Dispatch, plan, delayFor, pendingWork
    )

{-| The engine in `Superstep.Runtime` is a pure function: it returns the effects
and timers a run needs as data and performs none of them. Something has to
perform them and feed the results back in, and this module is that loop for an
Elm program built on The Elm Architecture.

The loop is always the same. Hand the engine one input and get back a
reduction: the next execution, a list of scheduled effects and a list of
scheduled timers. Perform each effect, sleep each timer, and turn whatever comes
back into the next input. The driver does all of this with `Cmd`s, and keeps
the current execution and the trace between inputs. It is a component in the
usual nested style: the application keeps a `Driver` in its model, wraps the
driver's `Msg` in one of its own, and passes that message back to `update`.

The one thing the driver cannot do is perform an effect, because an effect is a
value of the application's own `effect` type. The application supplies an
**interpreter**, a function from a scheduled effect to a `Task Never event`,
and all real I/O happens there. The error type is `Never`, so the interpreter
cannot fail as far as the driver is concerned. A failure has to be expressed as
a value of the application's `event` type. That event is handed to the node
instance that requested the effect, like any other result, and the node's
handler decides what it means. The engine retries the instance only if the
handler fails the activation and the node's retry policy allows another
attempt.

    type Msg
        = DriverMsg (Driver.Msg Event)

    config : Driver.Config NodeId State Update Event Effect Msg
    config =
        { graph = graph
        , interpret = interpret
        , toMsg = DriverMsg
        }

    update : Msg -> Model -> ( Model, Cmd Msg )
    update msg model =
        case msg of
            DriverMsg driverMsg ->
                let
                    ( driver, cmd ) =
                        Driver.update config driverMsg model.driver
                in
                ( { model | driver = driver }, cmd )

The engine reads no clock, so two kinds of waiting are left to the driver. A
timer is slept for its `delayMs` and then fed back in. Backoff is the delay
before a retried attempt. The engine reschedules a failed instance at once, so
the driver applies backoff to effects instead. Every scheduled effect carries
an attempt number, which is 1 on the first attempt, and every effect whose
attempt number is 2 or more waits for the delay its owning node's `Backoff`
policy gives before it is dispatched. That covers every effect a retried
instance requests, and every effect re-emitted by `retry`. A retried node that
requests no effects runs with no delay at all. The delay is decided by the pure
functions `plan` and `delayFor`, so it can be tested. Only the commands that
sleep and run tasks are effectful, and only they read the clock.

An input the engine rejects with a `RuntimeError` leaves the execution as it
was, dispatches nothing, and is reported by `lastError`.

The driver persists nothing. Saving an execution, and bringing one back with
`restore`, is the application's job.

@docs Config


# The driver

@docs Driver, Msg


# Running an execution

`start` and `restore` create a driver. `update` handles the driver's own
messages. The rest feed the engine an input that comes from outside the driver.

@docs start, restore, update, resume, retry, cancel, notify


# Inspecting it

@docs execution, trace, lastError


# Planning dispatch

The decisions the driver makes before issuing commands, exposed so that they
can be tested without running any.

@docs Dispatch, plan, delayFor, pendingWork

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


{-| What the application supplies to run one compiled graph: the graph itself,
the interpreter that performs its effects, and the wrapper that turns the
driver's messages into the application's own.

`interpret` is given the whole scheduled effect, not only the effect value, so
it can read the attempt number and the `idempotencyKey`. The engine derives
that key from the effect id, and it is the same on every dispatch of the same
effect, so a service that deduplicates requests by such a key can recognise a
repeated dispatch.

-}
type alias Config nodeId state update event effect msg =
    { graph : CompiledGraph nodeId state update event effect
    , interpret : ScheduledEffect nodeId effect -> Task Never event
    , toMsg : Msg event -> msg
    }


{-| One running execution, as the driver holds it between inputs, together with
everything the engine has traced since the driver was created and the error
from the last input if the engine rejected it.

A `Driver` is made only by `start` or `restore`, and its execution changes
only by a reduction the engine accepted. Read it with `execution`, `trace` and
`lastError`.

-}
type Driver nodeId state event effect
    = Driver
        { exec : Execution nodeId state event effect
        , traceLog : List (TraceEvent nodeId)
        , err : Maybe RuntimeError
        }


{-| A message from one of the driver's own commands: the result of an effect,
labelled with the effect it answers, or the firing of a timer.

Only the driver's commands can produce one. The application receives it
wrapped by `toMsg` and passes it to `update`.

-}
type Msg event
    = Delivered EffectId event
    | TimerDue String


{-| Starts a new execution of the graph from the `state` given and returns a
driver holding it, with the commands that perform the first effects and sleep
the first timers.

Returns the engine's `Err` if it rejects the first reduction.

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


{-| Returns a driver for an execution the application saved earlier, such as
one read back with `Superstep.Persistence.executionDecoder`, with the commands
that put its outstanding work back in flight.

An execution records which effects are awaiting a result and which timers are
waiting to fire, but nothing that was in flight survives with it. So `restore`
issues the work `pendingWork` describes. Every pending effect still marked as
awaiting a result, `NotDispatched` or `Dispatched`, is interpreted, including
one that was already in flight when the execution was saved, so an effect can
be performed twice. Its `idempotencyKey` is the same both times. Every pending
timer is slept for its full `delayMs`, counted from the restore, because the
execution records no time.

A commit that fails the run records its effects and timers as pending but
issues none of them. So restoring a saved `Failed` execution issues that work
for the first time, and its results come back stale because the execution has
ended.

Returns `Err` when the execution was saved under a graph version different from
the graph in `config`. The trace of the new driver starts empty. No node runs
until the next input, so an activation recorded as runnable waits until then.

-}
restore :
    Config nodeId state update event effect msg
    -> Execution nodeId state event effect
    -> Result RuntimeError ( Driver nodeId state event effect, Cmd msg )
restore config exec =
    Runtime.resume config.graph exec
        |> Result.map
            (\restored ->
                ( Driver { exec = restored, traceLog = [], err = Nothing }
                , dispatchAll config (pendingWork restored)
                )
            )


{-| Returns the effects and timers `restore` would dispatch for `exec`.

The effects are the pending effects whose status is `NotDispatched` or
`Dispatched`, each at the attempt number it was recorded with. One marked
`ResultRecorded` or `CancelRequested` is left out. The engine sets only the
first two, so for an execution it produced this is every pending effect. The
timers are every pending timer, each with its full `delayMs`.

The execution's status is not consulted. A saved `Failed` execution can still
hold pending effects, and they are included; their results come back stale.
Dispatching an effect whose attempt number is 2 or more waits for its backoff,
as `delayFor` gives it.

-}
pendingWork :
    Execution nodeId state event effect
    ->
        { effects : List (ScheduledEffect nodeId effect)
        , timers : List (ScheduledTimer nodeId)
        }
pendingWork exec =
    { effects =
        Runtime.pendingEffects exec
            |> List.filter awaitingResult
            |> List.map rescheduleEffect
    , timers = List.map rearmTimer (Runtime.pendingTimers exec)
    }


{-| Tells whether a pending effect is still awaiting its result. The engine sets
only `NotDispatched` and `Dispatched`, so this is `True` for every pending
effect it produces.
-}
awaitingResult : Runtime.PendingEffect nodeId effect -> Bool
awaitingResult pending =
    case pending.status of
        Runtime.NotDispatched ->
            True

        Runtime.Dispatched ->
            True

        Runtime.ResultRecorded ->
            False

        Runtime.CancelRequested ->
            False


{-| Builds the scheduled effect that dispatches a pending effect again, at the
attempt number and with the idempotency key it was recorded with.
-}
rescheduleEffect : Runtime.PendingEffect nodeId effect -> ScheduledEffect nodeId effect
rescheduleEffect pending =
    { effectId = pending.effectId
    , owner = pending.node
    , attempt = pending.attempt
    , effect = pending.payload
    , idempotencyKey = pending.idempotencyKey
    }


{-| Builds the scheduled timer that sleeps a pending timer again for its full
delay.
-}
rearmTimer : Runtime.PendingTimer nodeId -> ScheduledTimer nodeId
rearmTimer pending =
    { token = pending.token
    , timerId = pending.timerId
    , owner = pending.owner
    , delayMs = pending.delayMs
    }


{-| Feeds the effect result or timer firing a driver message carries to the
engine, and returns the updated driver with the commands for whatever new
effects and timers the engine asks for.

A result for an effect the engine no longer tracks, or a firing of a timer it
no longer tracks, is ignored and traced as stale.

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


{-| Delivers `event`, which answers no effect, to the execution through its
routes, and returns the updated driver with the commands for whatever the
engine asks for next.

A route delivers only to node instances that are already active, so an event
with no active recipient is dropped and traced as `EventDropped`. This is how
anything outside the run reaches an execution that is `Listening`.

-}
notify :
    Config nodeId state update event effect msg
    -> event
    -> Driver nodeId state event effect
    -> ( Driver nodeId state event effect, Cmd msg )
notify config event driver =
    applyInput config (ExternalEvent event) driver


{-| Resumes the suspended node instance recorded under `InterruptId`, handing
it the JSON `Value`, such as a decision a person has made, and returns the
updated driver with the commands for whatever the engine asks for next.

The engine rejects an unknown interrupt, or any resumption of a finished
execution, and `lastError` reports it.

-}
resume :
    Config nodeId state update event effect msg
    -> InterruptId
    -> Json.Encode.Value
    -> Driver nodeId state event effect
    -> ( Driver nodeId state event effect, Cmd msg )
resume config interruptId value driver =
    applyInput config (ResumeInterrupt interruptId value) driver


{-| Dispatches a pending effect again, for instance one whose result has been
lost, and returns the updated driver with the command that performs it.

The node does not run. The engine re-emits the same effect, with the same
effect id and idempotency key and an attempt number one higher, so the
dispatch waits for the owning node's backoff. If the earlier dispatch also
answers, whichever result arrives first is used and the other is ignored as
stale.

The engine rejects an effect id it is not tracking, and `lastError` reports it.
On a finished execution the request is ignored and traced as stale.

-}
retry :
    Config nodeId state update event effect msg
    -> EffectId
    -> Driver nodeId state event effect
    -> ( Driver nodeId state event effect, Cmd msg )
retry config effectId driver =
    applyInput config (RetryEffect effectId) driver


{-| Cancels the execution. The status becomes `Cancelled`, which is final, and
the engine discards the runnable activations, the event queue, the active
instances, the pending effects and timers, the join barriers and the
interrupts.

Commands already issued are not withdrawn. An effect already dispatched is
still performed, and so is one still waiting out its backoff. Their results
come back as `StaleResultIgnored`, and timers still sleeping come back as
`StaleTimerIgnored`. Cancelling an execution that has already finished changes
nothing.

-}
cancel :
    Config nodeId state update event effect msg
    -> Driver nodeId state event effect
    -> ( Driver nodeId state event effect, Cmd msg )
cancel config driver =
    applyInput config CancelExecution driver


{-| Returns the current execution, which the `Superstep.Runtime` accessors such
as `status`, `currentState`, `pendingEffects` and `activeInterrupts` inspect,
and which the application can encode to save it.
-}
execution : Driver nodeId state event effect -> Execution nodeId state event effect
execution (Driver d) =
    d.exec


{-| Returns every trace event the engine has produced since the driver was
created by `start` or `restore`, one reduction after another, oldest first.
Nothing is ever removed from it.
-}
trace : Driver nodeId state event effect -> List (TraceEvent nodeId)
trace (Driver d) =
    d.traceLog


{-| Returns the error with which the engine rejected the most recent input, or
`Nothing` if it accepted it. The next accepted input clears it.
-}
lastError : Driver nodeId state event effect -> Maybe RuntimeError
lastError (Driver d) =
    d.err



-- INTERNAL LOOP ---------------------------------------------------------------


{-| Feeds one input to the engine. If the engine accepts it, returns the driver
holding the new execution, with the reduction's trace appended and the error
cleared, and the commands for the reduction's effects and timers. If it
rejects it, returns the driver unchanged except for the error, and no command.
-}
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


{-| Builds the commands that perform every effect, after its backoff, and sleep
every timer in a reduction or in the output of `pendingWork`.
-}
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


{-| One effect together with how long to wait before handing it to the
interpreter.

`delayMs` is in milliseconds, and 0 means at once. When `jittered` is `True`,
`delayMs` is an upper bound, and the wait is some time between 0 and `delayMs`
chosen when the effect is dispatched.

-}
type alias Dispatch nodeId effect =
    { scheduled : ScheduledEffect nodeId effect
    , delayMs : Int
    , jittered : Bool
    }


{-| Returns one `Dispatch` for each of `effects`, in the same order, with the
delay `delayFor` gives it.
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


{-| Returns how long to wait before dispatching an effect, in milliseconds, and
whether the wait is jittered, from the `Backoff` policy of the node that owns
it and the effect's attempt number.

An effect at attempt 1 waits for nothing. At attempt `n` of 2 or more, an
`Immediate` policy waits for nothing, `Fixed ms` waits `ms` every time without
jitter, and `Exponential` waits `min maximum (initial * 2 ^ (n - 2))`, jittered
when its jitter policy is `FullJitter`. An effect whose owning node is not in
`graph` waits for nothing.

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


{-| Builds the command that waits out a dispatch's delay, runs the interpreter
on its effect, and delivers the result as a driver message labelled with the
effect id.
-}
dispatchCmd :
    Config nodeId state update event effect msg
    -> Dispatch nodeId effect
    -> Cmd msg
dispatchCmd config dispatch =
    delayTask dispatch
        |> Task.andThen (\() -> config.interpret dispatch.scheduled)
        |> Task.perform (Delivered dispatch.scheduled.effectId)
        |> Cmd.map config.toMsg


{-| Builds the command that sleeps for a timer's `delayMs` and then delivers the
timer's token as a driver message.
-}
timerCmd :
    Config nodeId state update event effect msg
    -> ScheduledTimer nodeId
    -> Cmd msg
timerCmd config timer =
    Process.sleep (toFloat timer.delayMs)
        |> Task.perform (\() -> TimerDue timer.token)
        |> Cmd.map config.toMsg


{-| Produces a task that waits for a dispatch's delay, or does not wait at all
when the delay is 0 or less.

A jittered wait is the current time in milliseconds modulo `delayMs + 1`. That
spreads waits across 0 to `delayMs` without a random seed, but it is not
random: dispatches made in the same millisecond wait the same time.

-}
delayTask : Dispatch nodeId effect -> Task Never ()
delayTask dispatch =
    if dispatch.delayMs <= 0 then
        Task.succeed ()

    else if dispatch.jittered then
        Time.now
            |> Task.andThen
                (\now ->
                    Process.sleep (toFloat (modBy (dispatch.delayMs + 1) (Time.posixToMillis now)))
                )

    else
        Process.sleep (toFloat dispatch.delayMs)

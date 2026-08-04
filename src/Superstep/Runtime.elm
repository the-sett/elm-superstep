module Superstep.Runtime exposing
    ( Execution, SchedulerState, ExecutionStatus(..)
    , NodeRuntime, Activation
    , PendingEffect, PendingEffectStatus(..), PendingTimer
    , Barrier, BarrierMode(..), InterruptState
    , ScheduledEffect, ScheduledTimer
    , RuntimeInput(..)
    , TraceEvent(..)
    , RuntimeError(..), runtimeErrorToString
    , Reduction
    , start, reduce
    , resume, fork
    , status, currentState, superstepOf, isTerminal
    , pendingEffects, pendingEffectIds, pendingTimers, activeInstances, activeInterrupts, history
    )

{-| The pure, deterministic interpreter for an explicit event-driven compute
graph (design `graph-general.md` §8).

A reduction proceeds: **enqueue** the input → **select recipients** (by
owning effect id, timer id, interrupt id, or event-routing edges) →
**evaluate** the selected node reducers against one committed state snapshot
→ **combine** their updates per channel and commit → **apply** scheduling
actions (activations, spawns, publishes, timers, joins, suspensions,
failures) → **drain** the queue until quiescent. Determinism rules: the
event queue is FIFO; recipients and runnable activations are evaluated in
canonical order (node key, then activation id); the same ordered inputs
always produce the same execution.

An execution may be **finite or ongoing**: a `RemainActive` node keeps the
execution alive (`Listening`) indefinitely, reacting to routed events and
timers — a server-shaped computation. An execution completes only when the
active set, event queue, awaited effects, timers, interrupts and barriers
are all empty.

The engine performs **no I/O**. `start`/`reduce` return the next
`Execution`, `ScheduledEffect`s and `ScheduledTimer`s for the host to
realise, and a `TraceEvent` stream for observability. External results
re-enter as `RuntimeInput` values. The engine never knows what an effect
*means* (§19): an LLM call, a database query and a parcel instruction are
all opaque values of the `effect` type parameter.

@docs Execution, SchedulerState, ExecutionStatus
@docs NodeRuntime, Activation
@docs PendingEffect, PendingEffectStatus, PendingTimer
@docs Barrier, BarrierMode, InterruptState
@docs ScheduledEffect, ScheduledTimer
@docs RuntimeInput, TraceEvent, RuntimeError, runtimeErrorToString, Reduction
@docs start, reduce, resume, fork
@docs status, currentState, superstepOf, isTerminal
@docs pendingEffects, pendingEffectIds, pendingTimers, activeInstances, activeInterrupts, history

-}

import Dict exposing (Dict)
import Superstep
import Superstep.Channel as Channel exposing (Registry, StateConflict)
import Superstep.Edge as Edge
    exposing
        ( JoinDefinition
        , JoinFailurePolicy(..)
        , JoinPolicy(..)
        )
import Superstep.Id as Id
    exposing
        ( ActivationId(..)
        , BranchId(..)
        , CheckpointId
        , EffectId
        , GroupId
        , InterruptId
        , NodeInstanceId
        , Superstep
        , TimerId
        )
import Superstep.Node as Node
    exposing
        ( Control(..)
        , Disposition(..)
        , Interrupt
        , Node
        , NodeFailure
        , NodeReaction
        , RuntimeEvent(..)
        )
import Json.Decode
import Set exposing (Set)



-- EXECUTION STATE ------------------------------------------------------------


{-| The durable operational state of one running (or finished) computation.
The compiled graph is immutable; everything mutable lives here, split into
what the program knows (`applicationState`) and where/how the computation is
running (`scheduler`) — both must be persisted to resume correctly (§7).
-}
type alias Execution nodeId state event effect =
    { executionId : Id.ExecutionId
    , graphVersion : Id.GraphVersion
    , applicationState : state
    , scheduler : SchedulerState nodeId event effect
    }


{-| Where and how the computation is running. Collections are keyed by
`String` (Elm `Dict`/`Set` need `comparable`): `active` by instance key,
`pendingEffects` by effect id, `pendingTimers` by timer key, `barriers` by
barrier key, `interrupts` by interrupt id.
-}
type alias SchedulerState nodeId event effect =
    { superstep : Superstep
    , status : ExecutionStatus
    , nextActivation : Int
    , runnable : List (Activation nodeId)
    , queue : List event
    , active : Dict String (NodeRuntime nodeId)
    , pendingEffects : Dict String (PendingEffect nodeId effect)
    , pendingTimers : Dict String (PendingTimer nodeId)
    , barriers : Dict String (Barrier nodeId)
    , interrupts : Dict String (InterruptState nodeId)
    , completed : Set String
    , firedJoins : Set String
    , history : List CheckpointId
    }


{-| Where an execution is in its lifecycle:

  - `Ready` — activations are runnable;
  - `RunningSuperstep` — mid-superstep (transient);
  - `WaitingForEffects` — blocked on requested external work;
  - `Listening` — alive and quiescent: long-lived instances (and/or pending
    timers) await routed events or timer firings — the resting state of a
    server-shaped execution;
  - `Interrupted` — suspended on a human-in-the-loop interrupt;
  - `Completed` / `Failed` / `Cancelled` — terminal.

-}
type ExecutionStatus
    = Ready
    | RunningSuperstep
    | WaitingForEffects
    | Listening
    | Interrupted
    | Completed
    | Failed String
    | Cancelled


{-| A scheduled invocation of a node, not yet handed its `Activated` event.
`group` is the fan-out group it belongs to (used to key join barriers);
`input` carries a `Spawn` payload.
-}
type alias Activation nodeId =
    { instanceId : NodeInstanceId nodeId
    , input : Maybe Json.Decode.Value
    , group : GroupId
    , attempt : Int
    }


{-| A live node instance: its identity/lineage, the effect keys it awaits
(empty for a pure listener), and its activation context. Presence in
`scheduler.active` is what makes routed events deliverable to it.
-}
type alias NodeRuntime nodeId =
    { instance : NodeInstanceId nodeId
    , group : GroupId
    , awaiting : List String
    , attempt : Int
    , input : Maybe Json.Decode.Value
    }


{-| An effect the engine has requested and is tracking until its result
arrives, carrying the correlating `effectId`/`idempotencyKey`, the owning
instance and the effect payload for the host to dispatch.
-}
type alias PendingEffect nodeId effect =
    { effectId : EffectId
    , node : NodeInstanceId nodeId
    , requestedAt : Superstep
    , attempt : Int
    , idempotencyKey : String
    , payload : effect
    , status : PendingEffectStatus
    }


{-| The lifecycle of a pending effect: awaiting dispatch, dispatched, its
result recorded, or cancellation requested.
-}
type PendingEffectStatus
    = NotDispatched
    | Dispatched
    | ResultRecorded
    | CancelRequested


{-| A timer the engine has requested and is tracking until it fires: the
node-chosen id, the owning instance, and the requested delay (realised by the
host — the engine never reads a clock).
-}
type alias PendingTimer nodeId =
    { token : String
    , timerId : TimerId
    , owner : NodeInstanceId nodeId
    , delayMs : Int
    , requestedAt : Superstep
    }


{-| A join barrier keyed by (join identity, shared fan-out group). It becomes
runnable when its policy is satisfied over its members.

The `mode` decides what a "member" is:

  - `ByNode` — a join over several distinct source nodes waits for one
    completion of *each named source node* (`expected` is the static set of
    source node keys, known when the barrier is created). This is correct
    even when the branches reach the join through different intermediate
    nodes and progress asynchronously (a diamond), because a fast branch
    cannot satisfy the barrier alone.
  - `ByInstance` — a join over a single source node (dynamic `Spawn`
    map-reduce) waits for *all instances* scheduled into the group;
    `expected` accumulates instance keys as children are scheduled.

-}
type BarrierMode
    = ByNode
    | ByInstance


{-| A barrier tracks, per **slot**, the set of instance keys scheduled into
that slot, plus the instances that have completed or failed. A slot is
*satisfied* only when every instance scheduled into it has completed — so a
source that is itself fanned out (several `Spawn` instances) is not counted
done until *all* its instances finish, and a source whose branch has not yet
reached the join (a slower branch of a diamond) leaves an empty slot that
cannot satisfy the policy early.

  - `ByNode` — one slot per named source (multi-source join).
  - `ByInstance` — a single `"*"` slot holding all dynamic instances
    (single-source `Spawn` map-reduce).

Only activation **completion** credits a barrier; a `RemainActive` node
processing events never trips a join.

-}
type alias Barrier nodeId =
    { barrierKey : String
    , destination : nodeId
    , group : GroupId
    , mode : BarrierMode
    , slots : Dict String (Set String)
    , completed : Set String
    , failed : Set String
    , policy : JoinPolicy
    , failurePolicy : JoinFailurePolicy nodeId
    }


{-| A suspended interrupt awaiting resumption: the owning instance, the
`Interrupt` payload exposed to the caller, and the context needed to resume.
-}
type alias InterruptState nodeId =
    { interruptId : InterruptId
    , instance : NodeInstanceId nodeId
    , group : GroupId
    , interrupt : Interrupt
    , raisedAt : Superstep
    , attempt : Int
    , input : Maybe Json.Decode.Value
    }


{-| An effect request handed to the host, carrying enough metadata for
correlation, retries, stale-result rejection and idempotent delivery.
-}
type alias ScheduledEffect nodeId effect =
    { effectId : EffectId
    , owner : NodeInstanceId nodeId
    , attempt : Int
    , effect : effect
    , idempotencyKey : String
    }


{-| A timer request handed to the host: sleep (at least) `delayMs`, then feed
`TimerFired token` back in.
-}
type alias ScheduledTimer nodeId =
    { token : String
    , timerId : TimerId
    , owner : NodeInstanceId nodeId
    , delayMs : Int
    }


{-| Inputs that drive the engine forward:

  - `ExternalResult` — a correlated effect result;
  - `ExternalEvent` — an uncorrelated event, delivered via routing edges;
  - `TimerFired` — a `ScheduledTimer`'s token, after its delay elapsed;
  - `ResumeInterrupt` — resume a suspended interrupt with a JSON value;
  - `RetryEffect` — re-emit a still-pending effect (bumped attempt);
  - `CancelExecution` — terminal cancellation.

-}
type RuntimeInput event
    = ExternalResult { effectId : EffectId, event : event }
    | ExternalEvent event
    | TimerFired String
    | ResumeInterrupt InterruptId Json.Decode.Value
    | RetryEffect EffectId
    | CancelExecution


{-| Structured trace events for progress UIs, logs and audit.
-}
type TraceEvent nodeId
    = ExecutionStarted Id.ExecutionId
    | SuperstepStarted Superstep
    | NodeScheduled (NodeInstanceId nodeId)
    | NodeStarted (NodeInstanceId nodeId)
    | NodeWaitingForEffect (NodeInstanceId nodeId) EffectId
    | NodeCompletedEvent (NodeInstanceId nodeId)
    | NodeDeactivated (NodeInstanceId nodeId)
    | NodeFailedEvent (NodeInstanceId nodeId) NodeFailure
    | NodePublished (NodeInstanceId nodeId)
    | StateCommitted CheckpointId
    | InterruptCreated InterruptId
    | JoinSatisfied String
    | TimerRequested String Int
    | TimerDelivered String
    | EventDelivered Int
    | EventDropped
    | StaleResultIgnored EffectId
    | StaleTimerIgnored String
    | ExecutionCompleted


{-| A fault the engine can surface while advancing: an unknown node, a
channel conflict, an exceeded runtime limit, an unknown effect/interrupt id,
or an attempt to drive an already-terminal execution.
-}
type RuntimeError
    = UnknownNode String
    | ChannelError StateConflict
    | LimitExceeded String
    | NoSuchEffect EffectId
    | NoSuchInterrupt InterruptId
    | ExecutionAlreadyTerminal


{-| Render a `RuntimeError` as a human-readable message.
-}
runtimeErrorToString : RuntimeError -> String
runtimeErrorToString err =
    case err of
        UnknownNode key ->
            "unknown node '" ++ key ++ "'"

        ChannelError conflict ->
            "channel error: " ++ Channel.conflictToString conflict

        LimitExceeded name ->
            "runtime limit exceeded: " ++ name

        NoSuchEffect effectId ->
            "no such pending effect: " ++ Id.effectIdToString effectId

        NoSuchInterrupt interruptId ->
            "no such interrupt: " ++ Id.interruptIdToString interruptId

        ExecutionAlreadyTerminal ->
            "execution is already terminal"


{-| The result of a pure reduction: the next execution, the effects and
timers for the host to realise after the checkpoint is durable, and the
trace stream.
-}
type alias Reduction nodeId state event effect =
    { execution : Execution nodeId state event effect
    , effects : List (ScheduledEffect nodeId effect)
    , timers : List (ScheduledTimer nodeId)
    , trace : List (TraceEvent nodeId)
    }



-- INTERNAL ACCUMULATORS ------------------------------------------------------


type alias Acc nodeId state event effect =
    { exec : Execution nodeId state event effect
    , effects : List (ScheduledEffect nodeId effect)
    , timers : List (ScheduledTimer nodeId)
    , trace : List (TraceEvent nodeId)
    , evaluations : Int
    }


{-| The mutable scheduling state produced while committing one batch of node
reactions. Lists that need canonical order are kept reversed and flipped at
the end.
-}
type alias Sched nodeId event effect =
    { successors : List (Activation nodeId)
    , active : Dict String (NodeRuntime nodeId)
    , pendingEffects : Dict String (PendingEffect nodeId effect)
    , pendingTimers : Dict String (PendingTimer nodeId)
    , interrupts : Dict String (InterruptState nodeId)
    , barriers : Dict String (Barrier nodeId)
    , firedJoins : Set String
    , completed : Set String
    , nextActivation : Int
    , publishQueue : List event
    , effectsOut : List (ScheduledEffect nodeId effect)
    , timersOut : List (ScheduledTimer nodeId)
    , trace : List (TraceEvent nodeId)
    , fatal : List String
    }


schedFromExec : Execution nodeId state event effect -> Sched nodeId event effect
schedFromExec exec =
    let
        s =
            exec.scheduler
    in
    { successors = []
    , active = s.active
    , pendingEffects = s.pendingEffects
    , pendingTimers = s.pendingTimers
    , interrupts = s.interrupts
    , barriers = s.barriers
    , firedJoins = s.firedJoins
    , completed = s.completed
    , nextActivation = s.nextActivation
    , publishQueue = []
    , effectsOut = []
    , timersOut = []
    , trace = []
    , fatal = []
    }



-- PUBLIC ENTRY POINTS --------------------------------------------------------


{-| Begin an execution from an initial state. Resolves start rules, seeds the
runnable set, and reduces to quiescence.
-}
start :
    Superstep.CompiledGraph nodeId state update event effect
    -> Id.ExecutionId
    -> state
    -> Result RuntimeError (Reduction nodeId state event effect)
start graph execId initial =
    let
        startNodes =
            resolveStarts (Superstep.startRules graph) initial

        exec0 =
            { executionId = execId
            , graphVersion = Superstep.graphVersion graph
            , applicationState = initial
            , scheduler =
                { superstep = Id.superstepZero
                , status =
                    -- If no start rule matched, the execution has nothing to
                    -- run and is vacuously complete rather than silently
                    -- stuck as Ready.
                    if List.isEmpty startNodes then
                        Completed

                    else
                        Ready
                , nextActivation = 0
                , runnable = []
                , queue = []
                , active = Dict.empty
                , pendingEffects = Dict.empty
                , pendingTimers = Dict.empty
                , barriers = Dict.empty
                , interrupts = Dict.empty
                , completed = Set.empty
                , firedJoins = Set.empty
                , history = []
                }
            }

        seeded =
            List.indexedMap Tuple.pair startNodes
                |> List.foldl
                    (\( i, nid ) s ->
                        scheduleNode graph
                            { nodeId = nid, input = Nothing, group = Id.rootGroup, parentBranch = Id.rootBranch, index = i }
                            s
                    )
                    (schedFromExec exec0)

        exec1 =
            mapScheduler
                (\s ->
                    { s
                        | runnable = seeded.successors
                        , nextActivation = seeded.nextActivation
                        , barriers = seeded.barriers
                    }
                )
                exec0

        acc0 =
            { exec = exec1
            , effects = []
            , timers = []
            , trace = ExecutionStarted execId :: List.reverse seeded.trace
            , evaluations = 0
            }
    in
    drain graph acc0
        |> Result.map finish


mapScheduler :
    (SchedulerState nodeId event effect -> SchedulerState nodeId event effect)
    -> Execution nodeId state event effect
    -> Execution nodeId state event effect
mapScheduler f exec =
    { exec | scheduler = f exec.scheduler }


resolveStarts : List (Superstep.StartRule nodeId state) -> state -> List nodeId
resolveStarts rules state =
    let
        always_ =
            List.filterMap
                (\r ->
                    case r of
                        Superstep.StartAlways n ->
                            Just n

                        _ ->
                            Nothing
                )
                rules

        firstCond =
            List.foldl
                (\r acc ->
                    case acc of
                        Just _ ->
                            acc

                        Nothing ->
                            case r of
                                Superstep.StartWhen p n ->
                                    if p state then
                                        Just n

                                    else
                                        Nothing

                                Superstep.StartOtherwise n ->
                                    Just n

                                Superstep.StartAlways _ ->
                                    Nothing
                )
                Nothing
                rules
    in
    always_ ++ (firstCond |> Maybe.map List.singleton |> Maybe.withDefault [])


{-| Drive the engine with one input.
-}
reduce :
    Superstep.CompiledGraph nodeId state update event effect
    -> RuntimeInput event
    -> Execution nodeId state event effect
    -> Result RuntimeError (Reduction nodeId state event effect)
reduce graph input exec =
    if terminalStatus exec.scheduler.status then
        -- A terminal execution must never be resurrected by a late input:
        -- stale results are ignored, resume is rejected.
        case input of
            ExternalResult payload ->
                stale payload.effectId exec

            RetryEffect effectId ->
                stale effectId exec

            ResumeInterrupt _ _ ->
                Err ExecutionAlreadyTerminal

            CancelExecution ->
                Ok { execution = exec, effects = [], timers = [], trace = [] }

            ExternalEvent _ ->
                Ok { execution = exec, effects = [], timers = [], trace = [ EventDropped ] }

            TimerFired token ->
                Ok { execution = exec, effects = [], timers = [], trace = [ StaleTimerIgnored token ] }

    else
        case input of
            ExternalResult payload ->
                reduceEffectResult graph payload.effectId payload.event exec

            ExternalEvent event ->
                deliverEvent graph event (accFor exec)
                    |> Result.andThen (drain graph)
                    |> Result.map finish

            TimerFired token ->
                reduceTimer graph token exec

            ResumeInterrupt interruptId value ->
                reduceResume graph interruptId value exec

            RetryEffect effectId ->
                reduceRetry effectId exec

            CancelExecution ->
                Ok
                    { execution =
                        mapScheduler
                            (\s ->
                                { s
                                    | status = Cancelled
                                    , runnable = []
                                    , queue = []
                                    , active = Dict.empty
                                    , pendingEffects = Dict.empty
                                    , pendingTimers = Dict.empty
                                    , barriers = Dict.empty
                                    , interrupts = Dict.empty
                                }
                            )
                            exec
                    , effects = []
                    , timers = []
                    , trace = []
                    }


accFor : Execution nodeId state event effect -> Acc nodeId state event effect
accFor exec =
    { exec = exec, effects = [], timers = [], trace = [], evaluations = 0 }


stale :
    EffectId
    -> Execution nodeId state event effect
    -> Result RuntimeError (Reduction nodeId state event effect)
stale effectId exec =
    Ok { execution = exec, effects = [], timers = [], trace = [ StaleResultIgnored effectId ] }



-- INPUT DELIVERY -------------------------------------------------------------


reduceEffectResult :
    Superstep.CompiledGraph nodeId state update event effect
    -> EffectId
    -> event
    -> Execution nodeId state event effect
    -> Result RuntimeError (Reduction nodeId state event effect)
reduceEffectResult graph effectId event exec =
    let
        nodeKey =
            Superstep.graphNodeKey graph

        effKey =
            Id.effectIdToString effectId

        scheduler =
            exec.scheduler
    in
    case Dict.get effKey scheduler.pendingEffects of
        Nothing ->
            -- No matching pending effect: stale or duplicate.
            stale effectId exec

        Just pending ->
            let
                instKey =
                    Id.instanceKey nodeKey pending.node
            in
            case Dict.get instKey scheduler.active of
                Nothing ->
                    -- Fire-and-forget, or the owner is gone: consume silently.
                    Ok
                        { execution =
                            mapScheduler (\s -> { s | pendingEffects = Dict.remove effKey s.pendingEffects }) exec
                        , effects = []
                        , timers = []
                        , trace = [ StaleResultIgnored effectId ]
                        }

                Just nr ->
                    let
                        -- Delivery consumes the pending effect and the await.
                        exec2 =
                            mapScheduler
                                (\s ->
                                    { s
                                        | pendingEffects = Dict.remove effKey s.pendingEffects
                                        , active =
                                            Dict.insert instKey
                                                { nr | awaiting = List.filter (\k -> k /= effKey) nr.awaiting }
                                                s.active
                                    }
                                )
                                exec
                    in
                    deliverTo graph (EffectCompleted effectId event) nr (accFor exec2)
                        |> Result.andThen (drain graph)
                        |> Result.map finish


reduceTimer :
    Superstep.CompiledGraph nodeId state update event effect
    -> String
    -> Execution nodeId state event effect
    -> Result RuntimeError (Reduction nodeId state event effect)
reduceTimer graph token exec =
    let
        nodeKey =
            Superstep.graphNodeKey graph

        scheduler =
            exec.scheduler
    in
    case Dict.get token scheduler.pendingTimers of
        Nothing ->
            Ok { execution = exec, effects = [], timers = [], trace = [ StaleTimerIgnored token ] }

        Just timer ->
            let
                instKey =
                    Id.instanceKey nodeKey timer.owner
            in
            case Dict.get instKey scheduler.active of
                Nothing ->
                    Ok
                        { execution =
                            mapScheduler (\s -> { s | pendingTimers = Dict.remove token s.pendingTimers }) exec
                        , effects = []
                        , timers = []
                        , trace = [ StaleTimerIgnored token ]
                        }

                Just nr ->
                    let
                        exec2 =
                            mapScheduler (\s -> { s | pendingTimers = Dict.remove token s.pendingTimers }) exec

                        acc =
                            accFor exec2
                    in
                    deliverTo graph (TimerElapsed timer.timerId) nr { acc | trace = [ TimerDelivered token ] }
                        |> Result.andThen (drain graph)
                        |> Result.map finish


reduceResume :
    Superstep.CompiledGraph nodeId state update event effect
    -> InterruptId
    -> Json.Decode.Value
    -> Execution nodeId state event effect
    -> Result RuntimeError (Reduction nodeId state event effect)
reduceResume graph interruptId value exec =
    let
        iid =
            Id.interruptIdToString interruptId
    in
    case Dict.get iid exec.scheduler.interrupts of
        Nothing ->
            Err (NoSuchInterrupt interruptId)

        Just istate ->
            let
                exec2 =
                    mapScheduler (\s -> { s | interrupts = Dict.remove iid s.interrupts }) exec

                nr =
                    { instance = istate.instance
                    , group = istate.group
                    , awaiting = []
                    , attempt = istate.attempt
                    , input = istate.input
                    }
            in
            deliverTo graph (Resumed value) nr (accFor exec2)
                |> Result.andThen (drain graph)
                |> Result.map finish


reduceRetry :
    EffectId
    -> Execution nodeId state event effect
    -> Result RuntimeError (Reduction nodeId state event effect)
reduceRetry effectId exec =
    let
        effKey =
            Id.effectIdToString effectId
    in
    case Dict.get effKey exec.scheduler.pendingEffects of
        Nothing ->
            Err (NoSuchEffect effectId)

        Just pending ->
            let
                newAttempt =
                    pending.attempt + 1

                updated =
                    { pending | attempt = newAttempt, status = Dispatched }
            in
            Ok
                { execution =
                    mapScheduler
                        (\s -> { s | pendingEffects = Dict.insert effKey updated s.pendingEffects })
                        exec
                , effects =
                    [ { effectId = effectId
                      , owner = pending.node
                      , attempt = newAttempt
                      , effect = pending.payload
                      , idempotencyKey = pending.idempotencyKey
                      }
                    ]
                , timers = []
                , trace = []
                }


{-| Evaluate one node instance's reducer on a delivered event and commit the
resulting one-reaction batch.
-}
deliverTo :
    Superstep.CompiledGraph nodeId state update event effect
    -> RuntimeEvent event
    -> NodeRuntime nodeId
    -> Acc nodeId state event effect
    -> Result RuntimeError (Acc nodeId state event effect)
deliverTo graph runtimeEvent nr acc =
    deliverBatch graph runtimeEvent [ nr ] acc


{-| Evaluate several instances' reducers on the same delivered event, against
the same committed snapshot, and commit them as one superstep batch (§8.3).
-}
deliverBatch :
    Superstep.CompiledGraph nodeId state update event effect
    -> RuntimeEvent event
    -> List (NodeRuntime nodeId)
    -> Acc nodeId state event effect
    -> Result RuntimeError (Acc nodeId state event effect)
deliverBatch graph runtimeEvent recipients acc =
    let
        exec =
            acc.exec

        nodeKey =
            Superstep.graphNodeKey graph

        runOne nr =
            case Superstep.lookupNode graph (nodeKey nr.instance.nodeId) of
                Nothing ->
                    Err (UnknownNode (nodeKey nr.instance.nodeId))

                Just node ->
                    let
                        act =
                            { instanceId = nr.instance
                            , input = nr.input
                            , group = nr.group
                            , attempt = nr.attempt
                            }

                        ctx =
                            { nodeId = nr.instance.nodeId
                            , instanceId = nr.instance
                            , state = exec.applicationState
                            , superstep = exec.scheduler.superstep
                            , attempt = nr.attempt
                            , input = nr.input
                            }
                    in
                    Ok ( act, node, node.receive runtimeEvent ctx )
    in
    case traverseResult runOne recipients of
        Err e ->
            Err e

        Ok batch ->
            commitBatch graph (Id.nextSuperstep exec.scheduler.superstep) batch acc


{-| Deliver an external or published event through the routing edges to the
active instances of matching targets, in canonical order.
-}
deliverEvent :
    Superstep.CompiledGraph nodeId state update event effect
    -> event
    -> Acc nodeId state event effect
    -> Result RuntimeError (Acc nodeId state event effect)
deliverEvent graph event acc =
    let
        nodeKey =
            Superstep.graphNodeKey graph

        targetKeys =
            Superstep.allRoutes graph
                |> List.filter (\r -> r.matches event)
                |> List.map (\r -> nodeKey r.target)

        recipients =
            acc.exec.scheduler.active
                |> Dict.values
                |> List.filter (\nr -> List.member (nodeKey nr.instance.nodeId) targetKeys)
                |> List.sortBy (\nr -> ( nodeKey nr.instance.nodeId, Id.activationIdToInt nr.instance.activation ))
    in
    if List.isEmpty recipients then
        Ok { acc | trace = acc.trace ++ [ EventDropped ] }

    else
        deliverBatch graph
            (External event)
            recipients
            { acc | trace = acc.trace ++ [ EventDelivered (List.length recipients) ] }



-- THE DRAIN LOOP -------------------------------------------------------------


{-| Reduce until quiescent: process runnable activations superstep by
superstep; when none remain, pop the next queued envelope and deliver it;
stop when both are empty (or the execution went terminal).
-}
drain :
    Superstep.CompiledGraph nodeId state update event effect
    -> Acc nodeId state event effect
    -> Result RuntimeError (Acc nodeId state event effect)
drain graph acc =
    let
        scheduler =
            acc.exec.scheduler
    in
    if terminalStatus scheduler.status then
        Ok acc

    else if not (List.isEmpty scheduler.runnable) then
        case checkStepLimits graph acc of
            Err e ->
                Err e

            Ok () ->
                case executeSuperstep graph acc of
                    Err e ->
                        Err e

                    Ok acc2 ->
                        drain graph acc2

    else
        case scheduler.queue of
            [] ->
                Ok acc

            event :: rest ->
                let
                    acc2 =
                        { acc | exec = mapScheduler (\s -> { s | queue = rest }) acc.exec }
                in
                case deliverEvent graph event acc2 of
                    Err e ->
                        Err e

                    Ok acc3 ->
                        drain graph acc3


terminalStatus : ExecutionStatus -> Bool
terminalStatus s =
    case s of
        Completed ->
            True

        Failed _ ->
            True

        Cancelled ->
            True

        _ ->
            False


checkStepLimits :
    Superstep.CompiledGraph nodeId state update event effect
    -> Acc nodeId state event effect
    -> Result RuntimeError ()
checkStepLimits graph acc =
    let
        limits =
            Superstep.graphLimits graph

        supersteps =
            Id.superstepToInt acc.exec.scheduler.superstep
    in
    if acc.evaluations > limits.maxNodeEvaluationsPerReduction then
        Err (LimitExceeded "maxNodeEvaluationsPerReduction")

    else
        case limits.maxSupersteps of
            Just maxS ->
                if supersteps >= maxS then
                    Err (LimitExceeded "maxSupersteps")

                else
                    Ok ()

            Nothing ->
                Ok ()


executeSuperstep :
    Superstep.CompiledGraph nodeId state update event effect
    -> Acc nodeId state event effect
    -> Result RuntimeError (Acc nodeId state event effect)
executeSuperstep graph acc =
    let
        exec =
            acc.exec

        nodeKey =
            Superstep.graphNodeKey graph

        sorted =
            List.sortBy (activationSortKey nodeKey) exec.scheduler.runnable

        cleared =
            { acc | exec = mapScheduler (\s -> { s | runnable = [] }) exec }

        runOne act =
            case Superstep.lookupNode graph (nodeKey act.instanceId.nodeId) of
                Nothing ->
                    Err (UnknownNode (nodeKey act.instanceId.nodeId))

                Just node ->
                    let
                        ctx =
                            { nodeId = act.instanceId.nodeId
                            , instanceId = act.instanceId
                            , state = exec.applicationState
                            , superstep = exec.scheduler.superstep
                            , attempt = act.attempt
                            , input = act.input
                            }
                    in
                    Ok ( act, node, node.receive Activated ctx )
    in
    case traverseResult runOne sorted of
        Err e ->
            Err e

        Ok batch ->
            commitBatch graph (Id.nextSuperstep exec.scheduler.superstep) batch cleared


activationSortKey : (nodeId -> String) -> Activation nodeId -> ( String, Int )
activationSortKey nodeKey act =
    ( nodeKey act.instanceId.nodeId
    , Id.activationIdToInt act.instanceId.activation
    )


traverseResult : (a -> Result e b) -> List a -> Result e (List b)
traverseResult f =
    List.foldr
        (\a acc ->
            Result.map2 (::) (f a) acc
        )
        (Ok [])



-- COMMIT ONE BATCH -----------------------------------------------------------


commitBatch :
    Superstep.CompiledGraph nodeId state update event effect
    -> Superstep
    -> List ( Activation nodeId, Node nodeId state update event effect, NodeReaction nodeId update event effect )
    -> Acc nodeId state event effect
    -> Result RuntimeError (Acc nodeId state event effect)
commitBatch graph ss batch acc =
    let
        exec =
            acc.exec

        nodeKey =
            Superstep.graphNodeKey graph

        limits =
            Superstep.graphLimits graph

        channels =
            Superstep.graphChannels graph

        sortedBatch =
            List.sortBy (\( a, _, _ ) -> activationSortKey nodeKey a) batch

        updates =
            List.concatMap (\( _, _, r ) -> r.updates) sortedBatch

        startedEvents =
            List.map (\( a, _, _ ) -> NodeStarted a.instanceId) sortedBatch
    in
    if List.length sortedBatch > limits.maxActivationsPerSuperstep then
        Err (LimitExceeded "maxActivationsPerSuperstep")

    else
        case reduceWrites channels exec.applicationState updates of
            Err conflict ->
                Err (ChannelError conflict)

            Ok newState ->
                let
                    schedA =
                        List.foldl (applyReaction graph newState ss exec.executionId) (schedFromExec exec) sortedBatch

                    schedB =
                        fireBarriers graph schedA

                    ( newStatus, finalRunnable, completedEvent ) =
                        computeStatus schedB

                    fatal =
                        not (List.isEmpty schedB.fatal)

                    cpId =
                        Id.deriveCheckpointId exec.executionId ss

                    newExec =
                        { exec
                            | applicationState = newState
                            , scheduler =
                                { superstep = ss
                                , status = newStatus
                                , nextActivation = schedB.nextActivation
                                , runnable = finalRunnable
                                , queue = exec.scheduler.queue ++ List.reverse schedB.publishQueue
                                , active = schedB.active
                                , pendingEffects = schedB.pendingEffects
                                , pendingTimers = schedB.pendingTimers
                                , barriers = schedB.barriers
                                , interrupts = schedB.interrupts
                                , completed = schedB.completed
                                , firedJoins = schedB.firedJoins
                                , history = exec.scheduler.history ++ [ cpId ]
                                }
                        }

                    trace =
                        (SuperstepStarted ss :: startedEvents)
                            ++ List.reverse schedB.trace
                            ++ [ StateCommitted cpId ]
                            ++ completedEvent

                    ( emittedEffects, emittedTimers ) =
                        if fatal then
                            ( [], [] )

                        else
                            ( List.reverse schedB.effectsOut, List.reverse schedB.timersOut )
                in
                Ok
                    { acc
                        | exec = newExec
                        , effects = acc.effects ++ emittedEffects
                        , timers = acc.timers ++ emittedTimers
                        , trace = acc.trace ++ trace
                        , evaluations = acc.evaluations + List.length sortedBatch
                    }


{-| Status priority at a commit boundary. The unsatisfiable-barrier failure
fires only when nothing at all can still credit the barrier — a `Listening`
execution with open barriers is legitimate (a routed event may restart the
branches that feed it).
-}
computeStatus :
    Sched nodeId event effect
    -> ( ExecutionStatus, List (Activation nodeId), List (TraceEvent nodeId) )
computeStatus sched =
    let
        anyAwaiting =
            sched.active |> Dict.values |> List.any (\nr -> not (List.isEmpty nr.awaiting))
    in
    if not (List.isEmpty sched.fatal) then
        ( Failed (String.join "; " sched.fatal), [], [] )

    else if not (List.isEmpty sched.successors) then
        ( Ready, sched.successors, [] )

    else if anyAwaiting then
        ( WaitingForEffects, [], [] )

    else if not (Dict.isEmpty sched.interrupts) then
        ( Interrupted, [], [] )

    else if not (Dict.isEmpty sched.active) then
        ( Listening, [], [] )

    else if not (Dict.isEmpty sched.barriers) then
        -- Nothing can run, nothing is alive, yet unfired barriers remain: a
        -- join can never be satisfied (e.g. sources at mismatched fan-out
        -- depths, or a source branch that was never taken). Fail loudly
        -- rather than silently reporting success.
        ( Failed ("unsatisfiable join barrier(s): " ++ String.join ", " (Dict.keys sched.barriers)), [], [] )

    else
        ( Completed, [], [ ExecutionCompleted ] )


{-| Group writes by channel (in canonical order), combine each channel, then
apply combined updates to the previous state in a stable channel order.
-}
reduceWrites :
    Registry state update
    -> state
    -> List update
    -> Result StateConflict state
reduceWrites channels prev updates =
    let
        grouped =
            List.foldl
                (\u acc ->
                    let
                        ch =
                            Channel.channelOf channels u
                    in
                    Dict.update ch (\m -> Just (Maybe.withDefault [] m ++ [ u ])) acc
                )
                Dict.empty
                updates
    in
    Dict.foldl
        (\ch ups accResult ->
            case ( accResult, ups ) of
                ( Err e, _ ) ->
                    Err e

                ( Ok st, [] ) ->
                    Ok st

                ( Ok st, headU :: tailU ) ->
                    case Channel.combineWrites channels ch headU tailU of
                        Err e ->
                            Err e

                        Ok combined ->
                            Channel.applyUpdate channels combined st
        )
        (Ok prev)
        grouped



-- PER-REACTION HANDLING ------------------------------------------------------


applyReaction :
    Superstep.CompiledGraph nodeId state update event effect
    -> state
    -> Superstep
    -> Id.ExecutionId
    -> ( Activation nodeId, Node nodeId state update event effect, NodeReaction nodeId update event effect )
    -> Sched nodeId event effect
    -> Sched nodeId event effect
applyReaction graph newState ss execId ( act, node, r ) sched0 =
    let
        nodeKey =
            Superstep.graphNodeKey graph

        instKey =
            Id.instanceKey nodeKey act.instanceId

        -- 1. Register requested effects (correlated to this instance).
        ( scheduledEffects, pendings ) =
            List.indexedMap Tuple.pair r.effects
                |> List.map
                    (\( i, eff ) ->
                        let
                            effectId =
                                Id.deriveEffectId execId instKey ss i act.attempt

                            effKey =
                                Id.effectIdToString effectId
                        in
                        ( { effectId = effectId
                          , owner = act.instanceId
                          , attempt = act.attempt
                          , effect = eff
                          , idempotencyKey = effKey
                          }
                        , ( effKey
                          , { effectId = effectId
                            , node = act.instanceId
                            , requestedAt = ss
                            , attempt = act.attempt
                            , idempotencyKey = effKey
                            , payload = eff
                            , status = NotDispatched
                            }
                          )
                        )
                    )
                |> List.unzip

        newAwaits =
            List.map Tuple.first pendings

        sched1 =
            { sched0
                | pendingEffects = List.foldl (\( k, p ) d -> Dict.insert k p d) sched0.pendingEffects pendings
                , effectsOut = List.reverse scheduledEffects ++ sched0.effectsOut
                , trace =
                    List.reverse (List.map (\se -> NodeWaitingForEffect act.instanceId se.effectId) scheduledEffects)
                        ++ sched0.trace
            }

        -- 2. Apply scheduling controls (timers, publishes, deactivations).
        sched2 =
            List.foldl (applyControl graph ss act instKey) sched1 r.control

        -- 3. Dynamic activations (Activate/Spawn), gathered for routing/grouping.
        controlSpecs =
            List.filterMap
                (\c ->
                    case c of
                        Activate n ->
                            Just { nodeId = n, input = Nothing }

                        Spawn n payload ->
                            Just { nodeId = n, input = Just payload }

                        _ ->
                            Nothing
                )
                r.control

        endBranch =
            List.member EndBranch r.control
    in
    -- 4. Disposition.
    case r.disposition of
        RemainActive ->
            let
                current =
                    Dict.get instKey sched2.active

                nr =
                    { instance = act.instanceId
                    , group = act.group
                    , awaiting =
                        (current |> Maybe.map .awaiting |> Maybe.withDefault [])
                            ++ newAwaits
                    , attempt = act.attempt
                    , input = act.input
                    }

                sched3 =
                    { sched2 | active = Dict.insert instKey nr sched2.active }
            in
            -- Control-only activations from a still-active node: no edge
            -- routing, no join credit — just the requested activations.
            scheduleSpecs graph act controlSpecs sched3

        BecomeInactive ->
            { sched2 | trace = NodeDeactivated act.instanceId :: sched2.trace }
                |> dropInstance graph instKey
                |> scheduleSpecs graph act controlSpecs

        CompleteActivation ->
            let
                sched3 =
                    { sched2
                        | completed = Set.insert instKey sched2.completed
                        , trace = NodeCompletedEvent act.instanceId :: sched2.trace
                    }
                        |> dropInstance graph instKey

                sched4 =
                    markJoinCompleted graph act sched3
            in
            if endBranch then
                sched4

            else
                routeCompleted graph newState act controlSpecs sched4

        SuspendActivation interrupt ->
            sched2
                |> dropInstance graph instKey
                |> handleInterrupt execId ss act instKey interrupt

        FailActivation nodeFailure ->
            sched2
                |> dropInstance graph instKey
                |> handleFailure graph node act nodeFailure


{-| Remove an instance from the active set, cancelling the pending effects
and timers it owns.
-}
dropInstance :
    Superstep.CompiledGraph nodeId state update event effect
    -> String
    -> Sched nodeId event effect
    -> Sched nodeId event effect
dropInstance graph instKey sched =
    let
        nodeKey =
            Superstep.graphNodeKey graph

        ownedEffect _ p =
            Id.instanceKey nodeKey p.node /= instKey

        ownedTimer _ t =
            Id.instanceKey nodeKey t.owner /= instKey
    in
    { sched
        | active = Dict.remove instKey sched.active
        , pendingEffects = Dict.filter ownedEffect sched.pendingEffects
        , pendingTimers = Dict.filter ownedTimer sched.pendingTimers
    }


applyControl :
    Superstep.CompiledGraph nodeId state update event effect
    -> Superstep
    -> Activation nodeId
    -> String
    -> Control nodeId event
    -> Sched nodeId event effect
    -> Sched nodeId event effect
applyControl graph ss act instKey control sched =
    case control of
        RequestTimer timerId delayMs ->
            let
                token =
                    Id.deriveTimerKey instKey timerId ss

                timer =
                    { token = token
                    , timerId = timerId
                    , owner = act.instanceId
                    , delayMs = delayMs
                    , requestedAt = ss
                    }

                nodeKey =
                    Superstep.graphNodeKey graph

                -- Re-arming REPLACES any pending timer with the same
                -- (instance, timer id); the superseded token still sleeping
                -- at the host will come back stale.
                withoutSuperseded =
                    Dict.filter
                        (\_ t ->
                            not
                                (Id.instanceKey nodeKey t.owner
                                    == instKey
                                    && Id.timerIdToString t.timerId
                                    == Id.timerIdToString timerId
                                )
                        )
                        sched.pendingTimers
            in
            { sched
                | pendingTimers = Dict.insert token timer withoutSuperseded
                , timersOut =
                    { token = token, timerId = timerId, owner = act.instanceId, delayMs = delayMs }
                        :: sched.timersOut
                , trace = TimerRequested token delayMs :: sched.trace
            }

        Publish event ->
            -- Appended (FIFO) to the execution's queue at commit; delivered
            -- through the routing edges once the runnable set is exhausted.
            { sched
                | publishQueue = event :: sched.publishQueue
                , trace = NodePublished act.instanceId :: sched.trace
            }

        Deactivate n ->
            let
                nodeKey =
                    Superstep.graphNodeKey graph

                targetKey =
                    nodeKey n

                victims =
                    sched.active
                        |> Dict.filter (\_ nr -> nodeKey nr.instance.nodeId == targetKey)
                        |> Dict.keys
            in
            List.foldl (\k s -> dropInstance graph k { s | trace = s.trace }) sched victims

        Activate _ ->
            sched

        Spawn _ _ ->
            sched

        EndBranch ->
            sched


{-| Schedule control-derived activations without edge routing (used when the
reacting instance did not complete). Fan-out grouping matches `routeCompleted`.
-}
scheduleSpecs :
    Superstep.CompiledGraph nodeId state update event effect
    -> Activation nodeId
    -> List { nodeId : nodeId, input : Maybe Json.Decode.Value }
    -> Sched nodeId event effect
    -> Sched nodeId event effect
scheduleSpecs graph act specs sched =
    scheduleAll graph act specs sched


routeCompleted :
    Superstep.CompiledGraph nodeId state update event effect
    -> state
    -> Activation nodeId
    -> List { nodeId : nodeId, input : Maybe Json.Decode.Value }
    -> Sched nodeId event effect
    -> Sched nodeId event effect
routeCompleted graph newState act controlSpecs sched =
    let
        nodeKey =
            Superstep.graphNodeKey graph

        key =
            nodeKey act.instanceId.nodeId

        routeResult =
            Edge.routeOutgoing (Superstep.outgoingOf graph key) newState

        edgeSpecs =
            -- A firing terminal/endWhen edge ends the branch: its
            -- edge-derived targets are suppressed (explicit Activate/Spawn
            -- controls still apply).
            if routeResult.ended then
                []

            else
                List.map (\to -> { nodeId = to, input = Nothing }) routeResult.targets
    in
    scheduleAll graph act (edgeSpecs ++ controlSpecs) sched


scheduleAll :
    Superstep.CompiledGraph nodeId state update event effect
    -> Activation nodeId
    -> List { nodeId : nodeId, input : Maybe Json.Decode.Value }
    -> Sched nodeId event effect
    -> Sched nodeId event effect
scheduleAll graph act allSpecs sched =
    let
        nodeKey =
            Superstep.graphNodeKey graph

        key =
            nodeKey act.instanceId.nodeId

        group =
            -- A fan-out (2+ successors) opens a new join group anchored on
            -- this instance; a linear step propagates the incoming group so
            -- that a join whose branches pass through different intermediate
            -- nodes still resolves to one shared barrier.
            if List.length allSpecs > 1 then
                Id.instanceKey nodeKey act.instanceId

            else
                act.group
    in
    if List.isEmpty allSpecs then
        sched

    else if List.length allSpecs > (Superstep.graphLimits graph).maxFanOut then
        { sched | fatal = sched.fatal ++ [ "fan-out from '" ++ key ++ "' exceeds maxFanOut" ] }

    else
        List.indexedMap Tuple.pair allSpecs
            |> List.foldl
                (\( i, spec ) s ->
                    scheduleNode graph
                        { nodeId = spec.nodeId
                        , input = spec.input
                        , group = group
                        , parentBranch = act.instanceId.branch
                        , index = i
                        }
                        s
                )
                sched


handleInterrupt :
    Id.ExecutionId
    -> Superstep
    -> Activation nodeId
    -> String
    -> Interrupt
    -> Sched nodeId event effect
    -> Sched nodeId event effect
handleInterrupt execId ss act instKey interrupt sched =
    let
        interruptId =
            Id.deriveInterruptId execId instKey ss

        iid =
            Id.interruptIdToString interruptId

        istate =
            { interruptId = interruptId
            , instance = act.instanceId
            , group = act.group
            , interrupt = interrupt
            , raisedAt = ss
            , attempt = act.attempt
            , input = act.input
            }
    in
    { sched
        | interrupts = Dict.insert iid istate sched.interrupts
        , trace = InterruptCreated interruptId :: sched.trace
    }


handleFailure :
    Superstep.CompiledGraph nodeId state update event effect
    -> Node nodeId state update event effect
    -> Activation nodeId
    -> NodeFailure
    -> Sched nodeId event effect
    -> Sched nodeId event effect
handleFailure graph node act nodeFailure sched =
    let
        policy =
            node.retry

        canRetry =
            policy.retryWhen (Node.failureClass nodeFailure)
                && (act.attempt < policy.maxAttempts)

        trace =
            NodeFailedEvent act.instanceId nodeFailure :: sched.trace

        joinsHere =
            Superstep.joinsFrom graph (Superstep.graphNodeKey graph act.instanceId.nodeId)
    in
    if canRetry then
        -- Immediate retry: reschedule the same instance with the next attempt.
        { sched
            | successors = sched.successors ++ [ { act | attempt = act.attempt + 1 } ]
            , trace = trace
        }

    else if List.isEmpty joinsHere then
        -- A non-join failure fails the whole execution.
        { sched
            | fatal = sched.fatal ++ [ Node.failureReason nodeFailure ]
            , trace = trace
        }

    else
        -- A join-source failure is recorded into the barrier; its disposition
        -- is decided by the join's failure policy when barriers are evaluated.
        markJoinFailed graph act { sched | trace = trace }



-- JOINS ----------------------------------------------------------------------


{-| Schedule a fresh activation of a node, assigning an activation id,
lineage branch, and registering it into any join barriers it feeds (as an
expected member of its fan-out group).
-}
scheduleNode :
    Superstep.CompiledGraph nodeId state update event effect
    -> { nodeId : nodeId, input : Maybe Json.Decode.Value, group : GroupId, parentBranch : BranchId, index : Int }
    -> Sched nodeId event effect
    -> Sched nodeId event effect
scheduleNode graph spec sched =
    let
        nodeKey =
            Superstep.graphNodeKey graph

        key =
            nodeKey spec.nodeId

        activation =
            ActivationId sched.nextActivation

        branch =
            Id.childBranch spec.parentBranch key spec.index

        inst =
            { nodeId = spec.nodeId, activation = activation, branch = branch }

        instKey =
            Id.instanceKey nodeKey inst

        act =
            { instanceId = inst, input = spec.input, group = spec.group, attempt = 1 }

        joinsHere =
            Superstep.joinsFrom graph key

        newBarriers =
            List.foldl
                (\j jacc ->
                    let
                        bkey =
                            Id.deriveBarrierKey (joinIdentity nodeKey j) spec.group
                    in
                    if Set.member bkey sched.firedJoins then
                        -- The barrier already fired this execution; do not
                        -- resurrect it (join re-fire regression).
                        jacc

                    else
                        Dict.insert bkey (registerExpected nodeKey j spec.group bkey key instKey (Dict.get bkey jacc)) jacc
                )
                sched.barriers
                joinsHere
    in
    { sched
        | successors = sched.successors ++ [ act ]
        , nextActivation = sched.nextActivation + 1
        , barriers = newBarriers
        , trace = NodeScheduled inst :: sched.trace
    }


{-| A stable identity for a join: its destination plus its sorted source
keys. Folding this into the barrier key keeps two distinct joins into the
same destination (under one group) in separate barriers.
-}
joinIdentity : (nodeId -> String) -> JoinDefinition nodeId -> String
joinIdentity nodeKey j =
    nodeKey (Edge.joinDestination j)
        ++ "|"
        ++ String.join "," (List.sort (List.map nodeKey (Edge.joinSources j)))


barrierModeOf : (nodeId -> String) -> JoinDefinition nodeId -> BarrierMode
barrierModeOf nodeKey j =
    if Set.size (Set.fromList (List.map nodeKey (Edge.joinSources j))) > 1 then
        ByNode

    else
        ByInstance


registerExpected :
    (nodeId -> String)
    -> JoinDefinition nodeId
    -> GroupId
    -> String
    -> String
    -> String
    -> Maybe (Barrier nodeId)
    -> Barrier nodeId
registerExpected nodeKey j group bkey nodeKeyStr instKey existing =
    let
        mode =
            barrierModeOf nodeKey j

        slot =
            case mode of
                ByNode ->
                    nodeKeyStr

                ByInstance ->
                    "*"

        addInstance slots =
            Dict.update slot
                (\ms -> Just (Set.insert instKey (Maybe.withDefault Set.empty ms)))
                slots
    in
    case existing of
        Just b ->
            { b | slots = addInstance b.slots }

        Nothing ->
            { barrierKey = bkey
            , destination = Edge.joinDestination j
            , group = group
            , mode = mode
            , slots =
                addInstance
                    (case mode of
                        ByNode ->
                            -- Pre-seed an empty slot per declared source, so
                            -- a source whose branch has not yet arrived
                            -- leaves an unsatisfiable empty slot (no
                            -- premature fire).
                            Edge.joinSources j
                                |> List.map (\src -> ( nodeKey src, Set.empty ))
                                |> Dict.fromList

                        ByInstance ->
                            Dict.empty
                    )
            , completed = Set.empty
            , failed = Set.empty
            , policy = Edge.joinPolicy j
            , failurePolicy = Edge.joinFailurePolicy j
            }


{-| Update the barriers a completing/failing node feeds. Never *creates* a
barrier — barriers are pre-registered at schedule time, so an absent barrier
means it has already fired, and a late completion/failure must be swallowed
(a fired barrier can never fire twice).
-}
updateBarriers :
    (Barrier nodeId -> String -> Barrier nodeId)
    -> Superstep.CompiledGraph nodeId state update event effect
    -> Activation nodeId
    -> Sched nodeId event effect
    -> Sched nodeId event effect
updateBarriers touch graph act sched =
    let
        nodeKey =
            Superstep.graphNodeKey graph

        key =
            nodeKey act.instanceId.nodeId

        instKey =
            Id.instanceKey nodeKey act.instanceId

        joinsHere =
            Superstep.joinsFrom graph key
    in
    List.foldl
        (\j jacc ->
            let
                bkey =
                    Id.deriveBarrierKey (joinIdentity nodeKey j) act.group
            in
            { jacc
                | barriers = Dict.update bkey (Maybe.map (\b -> touch b instKey)) jacc.barriers
            }
        )
        sched
        joinsHere


markJoinCompleted :
    Superstep.CompiledGraph nodeId state update event effect
    -> Activation nodeId
    -> Sched nodeId event effect
    -> Sched nodeId event effect
markJoinCompleted =
    updateBarriers (\b mk -> { b | completed = Set.insert mk b.completed })


markJoinFailed :
    Superstep.CompiledGraph nodeId state update event effect
    -> Activation nodeId
    -> Sched nodeId event effect
    -> Sched nodeId event effect
markJoinFailed =
    updateBarriers (\b mk -> { b | failed = Set.insert mk b.failed })


type BarrierOutcome nodeId
    = BarrierPending
    | BarrierFire
    | BarrierFail String
    | BarrierRoute nodeId


{-| Evaluate a barrier against its join policy and failure policy.

A slot is *satisfied* only when every instance scheduled into it has
completed; this is what makes a fanned-out source count all its children and
a not-yet-arrived source (empty slot) unable to satisfy the policy early.
For `FailFast`/`RouteFailuresTo`, a policy-satisfying success is checked
*before* failures, so a success that already meets the policy is not
overridden by a concurrently-arriving failure.

-}
evaluateBarrier : Barrier nodeId -> BarrierOutcome nodeId
evaluateBarrier b =
    let
        resolvedSet =
            Set.union b.completed b.failed

        slotSatisfied insts =
            not (Set.isEmpty insts) && Set.isEmpty (Set.diff insts b.completed)

        slotResolved insts =
            not (Set.isEmpty insts) && Set.isEmpty (Set.diff insts resolvedSet)

        slotValues =
            Dict.values b.slots

        ( successUnits, totalUnits, allResolved ) =
            case b.mode of
                ByNode ->
                    ( List.length (List.filter slotSatisfied slotValues)
                    , List.length slotValues
                    , not (List.isEmpty slotValues) && List.all slotResolved slotValues
                    )

                ByInstance ->
                    let
                        insts =
                            Dict.get "*" b.slots |> Maybe.withDefault Set.empty
                    in
                    ( Set.size (Set.intersect insts b.completed)
                    , Set.size insts
                    , slotResolved insts
                    )

        anyFailed =
            not (Set.isEmpty b.failed)

        successPolicyMet =
            case b.policy of
                AllCompleted ->
                    totalUnits > 0 && successUnits == totalUnits

                AnyCompleted ->
                    successUnits >= 1

                AtLeast n ->
                    successUnits >= n
    in
    case b.failurePolicy of
        FailFast ->
            if successPolicyMet then
                BarrierFire

            else if anyFailed then
                BarrierFail "a join source failed (FailFast)"

            else
                BarrierPending

        RouteFailuresTo handler ->
            if successPolicyMet then
                BarrierFire

            else if anyFailed then
                BarrierRoute handler

            else
                BarrierPending

        ContinueWithSuccesses ->
            -- Ignore failures; fire on the successes the policy can still
            -- reach.
            case b.policy of
                AnyCompleted ->
                    if successUnits >= 1 then
                        BarrierFire

                    else if allResolved then
                        BarrierFail "no successful join sources (ContinueWithSuccesses)"

                    else
                        BarrierPending

                AtLeast n ->
                    if successUnits >= n then
                        BarrierFire

                    else if allResolved then
                        BarrierFail "AtLeast threshold unreachable (ContinueWithSuccesses)"

                    else
                        BarrierPending

                AllCompleted ->
                    if allResolved then
                        if successUnits >= 1 then
                            BarrierFire

                        else
                            BarrierFail "no successful join sources (ContinueWithSuccesses)"

                    else
                        BarrierPending

        WaitForAllThenFail ->
            if not allResolved then
                BarrierPending

            else if anyFailed then
                BarrierFail "a join source failed (WaitForAllThenFail)"

            else
                BarrierFire


{-| Evaluate every barrier once and act on its outcome, removing each barrier
it resolves so it can never fire twice.
-}
fireBarriers :
    Superstep.CompiledGraph nodeId state update event effect
    -> Sched nodeId event effect
    -> Sched nodeId event effect
fireBarriers graph sched =
    let
        outcomes =
            sched.barriers
                |> Dict.toList
                |> List.map (\( k, b ) -> ( k, b, evaluateBarrier b ))
    in
    List.foldl
        (\( bkey, b, outcome ) acc ->
            case outcome of
                BarrierPending ->
                    acc

                BarrierFire ->
                    scheduleNode graph
                        { nodeId = b.destination, input = Nothing, group = b.group, parentBranch = BranchId b.group, index = 0 }
                        (resolveBarrier bkey acc)

                BarrierRoute handler ->
                    scheduleNode graph
                        { nodeId = handler, input = Nothing, group = b.group, parentBranch = BranchId b.group, index = 0 }
                        (resolveBarrier bkey acc)

                BarrierFail reason ->
                    { acc
                        | barriers = Dict.remove bkey acc.barriers
                        , firedJoins = Set.insert bkey acc.firedJoins
                        , fatal = acc.fatal ++ [ reason ]
                    }
        )
        sched
        outcomes


{-| Mark a barrier resolved: remove it and record its key so it can never be
re-created (and thus never re-fire) later in the same execution.
-}
resolveBarrier : String -> Sched nodeId event effect -> Sched nodeId event effect
resolveBarrier bkey acc =
    { acc
        | barriers = Dict.remove bkey acc.barriers
        , firedJoins = Set.insert bkey acc.firedJoins
        , trace = JoinSatisfied bkey :: acc.trace
    }



-- RESUME / FORK --------------------------------------------------------------


{-| Validate that an execution matches the compiled graph version so it can
be resumed. The execution already carries its full scheduler state.
-}
resume :
    Superstep.CompiledGraph nodeId state update event effect
    -> Execution nodeId state event effect
    -> Result RuntimeError (Execution nodeId state event effect)
resume graph exec =
    if Id.graphVersionToInt exec.graphVersion == Id.graphVersionToInt (Superstep.graphVersion graph) then
        Ok exec

    else
        Err (LimitExceeded "graph version mismatch; explicit migration required")


{-| Create a new execution branched from an existing one, applying extra
updates to its state. The fork gets a fresh execution id and an empty
history head.
-}
fork :
    Superstep.CompiledGraph nodeId state update event effect
    -> Id.ExecutionId
    -> Execution nodeId state event effect
    -> List update
    -> Result RuntimeError (Execution nodeId state event effect)
fork graph newExecId exec updates =
    case reduceWrites (Superstep.graphChannels graph) exec.applicationState updates of
        Err conflict ->
            Err (ChannelError conflict)

        Ok newState ->
            Ok
                ({ exec | executionId = newExecId, applicationState = newState }
                    |> mapScheduler (\s -> { s | history = [] })
                )


finish : Acc nodeId state event effect -> Reduction nodeId state event effect
finish acc =
    { execution = acc.exec, effects = acc.effects, timers = acc.timers, trace = acc.trace }



-- INSPECTION -----------------------------------------------------------------


{-| The current lifecycle status of an execution.
-}
status : Execution nodeId state event effect -> ExecutionStatus
status exec =
    exec.scheduler.status


{-| The latest committed application state.
-}
currentState : Execution nodeId state event effect -> state
currentState exec =
    exec.applicationState


{-| The current superstep.
-}
superstepOf : Execution nodeId state event effect -> Superstep
superstepOf exec =
    exec.scheduler.superstep


{-| Whether the execution has reached a terminal status (completed, failed or
cancelled). A `Listening` execution is *not* terminal.
-}
isTerminal : Execution nodeId state event effect -> Bool
isTerminal exec =
    terminalStatus exec.scheduler.status


{-| The effects the execution is currently waiting on results for.
-}
pendingEffects : Execution nodeId state event effect -> List (PendingEffect nodeId effect)
pendingEffects exec =
    Dict.values exec.scheduler.pendingEffects


{-| The ids of the effects currently awaiting results.
-}
pendingEffectIds : Execution nodeId state event effect -> List EffectId
pendingEffectIds exec =
    Dict.values exec.scheduler.pendingEffects |> List.map .effectId


{-| The timers currently awaiting their host-side delay.
-}
pendingTimers : Execution nodeId state event effect -> List (PendingTimer nodeId)
pendingTimers exec =
    Dict.values exec.scheduler.pendingTimers


{-| The live node instances (awaiting work or simply listening).
-}
activeInstances : Execution nodeId state event effect -> List (NodeRuntime nodeId)
activeInstances exec =
    Dict.values exec.scheduler.active


{-| The interrupts currently awaiting resumption.
-}
activeInterrupts : Execution nodeId state event effect -> List (InterruptState nodeId)
activeInterrupts exec =
    Dict.values exec.scheduler.interrupts


{-| The checkpoint ids committed so far, oldest first.
-}
history : Execution nodeId state event effect -> List CheckpointId
history exec =
    exec.scheduler.history

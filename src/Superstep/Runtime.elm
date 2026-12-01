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

{-| The engine that runs a compiled graph. Given a run's current state and one
input, it returns the run's next state, the work the host must carry out, and a
trace of what happened.

The graph holds the functions, and the execution holds the data. A
`Superstep.CompiledGraph` never changes and holds every function in the
program: node handlers, edge predicates, channel combiners and the node-key
function. An `Execution` holds everything that changes during a run. The engine
puts no functions in it, so it can be encoded, stored, compared and replayed as
long as the application's own `state`, `event`, `effect` and `nodeId` types can.
Every entry point takes both. Keeping them matched is the caller's job. The one
check made up front is `resume`'s comparison of graph versions; otherwise a
mismatch shows up as `UnknownNode` when the engine looks up a node the graph
lacks.

The engine performs no I/O, reads no clock and uses no randomness. It never
performs an effect or waits for a timer. It records what a node asked for and
hands it to the host as a `ScheduledEffect` or a `ScheduledTimer`, and whatever
comes back, such as an effect's result, a timer firing, an event from outside or
an answer to an interrupt, re-enters as a `RuntimeInput`. Every identifier the
engine makes is built from the execution, the graph and the reactions, such as
the execution id, an instance key, the superstep counter, a per-execution
activation counter, a join and its fan-out group, a timer id a node chose, or
an effect's position and attempt, and not from a clock or randomness. So the
same graph, execution id and initial state, fed the same inputs in the same
order, always produce the same execution.

An _instance_ is one invocation of a node, identified by the node, an
activation id and a branch; `Superstep.Id.instanceKey` turns that into the
string the engine keys it by. An instance that reacts with `RemainActive` stays
in the _active set_ between inputs, and only an instance in the active set can
receive routed events, effect results and timer firings.

Everything happens in _supersteps_. A superstep is one commit, and there are two
kinds. An _activation superstep_ hands `Activated` to every runnable activation
at once. A _delivery superstep_ hands one input, or one event a node published,
to its recipients. In either kind every recipient reads the same _snapshot_,
the state committed by the superstep before, so two nodes that run together
never see each other's writes. Their reactions are then taken in _canonical
order_, which is ascending node key and then activation id, whatever order they
were scheduled in. Their updates are combined per channel and applied to state
first, and only after that is each reaction applied: its effects registered,
its control actions carried out and its disposition acted on. Control edges are
therefore evaluated against the newly committed state. Every superstep advances
the superstep counter and appends a checkpoint id to the run's `history`.

Activation and delivery are separate. Activations come only from start rules,
from control edges followed when an instance completes, from `Activate` and
`Spawn`, from a join firing, from the handler a `RouteFailuresTo` join
schedules, and from retries. A routed event, an effect result,
a timer firing or a resumption reaches only an instance that already exists. A
run can therefore be finite or can go on indefinitely: one whose instances stay
active rests in `Listening`, and an event that no active instance takes is
dropped rather than treated as an error.

`start` and `reduce` run to _quiescence_. After delivering its input, `reduce`
runs every runnable activation as one superstep, and repeats until none is
runnable. It then delivers the oldest published event, and runs again, and it
stops when nothing is runnable and no published event waits, or when the run
has ended.

A failure takes one of two forms. A `RuntimeError` rejects the whole reduction,
and the caller keeps the execution it passed in. A `Failed` status is an
outcome the run commits and never leaves. A failed activation whose retry
policy allows another attempt is neither: the same instance is rescheduled at
once, for the next superstep of the same reduction. The engine applies no
backoff.

Joins are counted per fan-out group. A reaction that schedules two or more
successors opens a new _fan-out group_, named by its own instance key. A
reaction that schedules one passes its own group on, and start nodes are in
group `"root"`. Each join is waited for separately in each group by a
`Barrier`, which is what lets the two sides of a diamond meet in one barrier
while two unrelated fan-outs stay apart. Most of the private code in this
module is the commit and this barrier machinery.


# The execution

@docs Execution, SchedulerState, ExecutionStatus
@docs NodeRuntime, Activation
@docs PendingEffect, PendingEffectStatus, PendingTimer
@docs Barrier, BarrierMode, InterruptState


# Talking to the host

@docs ScheduledEffect, ScheduledTimer
@docs RuntimeInput, TraceEvent, RuntimeError, runtimeErrorToString, Reduction


# Running

@docs start, reduce, resume, fork


# Inspecting a run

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


{-| Everything about one run of a compiled graph that changes as it runs.

`applicationState` is the application's own state. `scheduler` is everything
the engine needs to carry the run on from here. The engine puts no function in
either, so the whole record can be stored and later handed back to `reduce` as
long as the application's `state`, `event`, `effect` and `nodeId` types can be.
`graphVersion` is the version of the graph the run was started with, and only
`resume` checks it.

This is a transparent record, so any code can build or change one. The engine
trusts the keys inside it and checks none of them.

-}
type alias Execution nodeId state event effect =
    { executionId : Id.ExecutionId
    , graphVersion : Id.GraphVersion
    , applicationState : state
    , scheduler : SchedulerState nodeId event effect
    }


{-| Everything about a run except the application's state: what is scheduled,
what is alive, what is being waited for, and what has happened so far.

Every collection is keyed by a string, because Elm's `Dict` and `Set` need
comparable keys. `active` is keyed by instance key, `pendingEffects` by effect
id, `pendingTimers` by timer token, `barriers` by barrier key, and `interrupts`
by interrupt id.

`superstep` is the number of the last superstep committed, and is zero before
the first. `nextActivation` is the activation id the next scheduled instance
will get. `runnable` is empty in every execution `start` and `reduce` return.
`queue` holds only events published by nodes, oldest first. `completed` holds
the instance key of every instance that has completed; the engine adds to it
and never reads it. `firedJoins` holds the key of every barrier that has
resolved, so that none is created again. `history` holds one checkpoint id per
superstep, oldest first.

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


{-| Where a run is in its life.

The status is chosen at the end of every commit, by the first of these rules
that holds. A failure found during the commit gives `Failed`. A successor
scheduled by the commit gives `Ready`. An active instance awaiting an effect
result gives `WaitingForEffects`. An interrupt gives `Interrupted`. Any other
active instance gives `Listening`. A barrier still open gives `Failed`.
Otherwise the run is `Completed`. Published events waiting in the queue are not
consulted.

`Ready` means activations are runnable. The engine runs them before it
returns, so no execution returned by `start` or `reduce` is `Ready`.

The runtime never sets `RunningSuperstep`.

`WaitingForEffects` means at least one active instance has an effect result
outstanding. It outranks `Interrupted`, so a run with both reports this one.

`Listening` means the run is alive and at rest: an instance is active, none is
awaiting an effect result, and nothing is interrupted. It moves on only when a
routed event or a timer firing reaches an active instance.

`Interrupted` means an instance is suspended, waiting for `ResumeInterrupt`,
and no active instance is awaiting an effect result.

`Completed`, `Failed` and `Cancelled` are terminal, and `reduce` never changes
a terminal execution. `start` also gives `Completed` when no start rule
matches, without running any superstep.

`Failed` carries the reasons, joined with `"; "`. A run fails when an
activation fails with no retry left and its node is the source of no join, when
a join's failure policy fails its barrier, when a reaction schedules more
successors than `maxFanOut`, and when a barrier is still open with nothing left
that could credit it, which is reported as `"unsatisfiable join barrier(s): "`
followed by the barrier keys. When one of the first three failures is recorded
during a commit, the effects and timers requested in that commit are not handed
to the host. Those whose owner is still in the active set remain registered in
the execution. The unsatisfiable-barrier failure is decided after the commit,
and that commit's effects and timers are handed out.

`Cancelled` is set by `CancelExecution`.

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


{-| An instance that has been scheduled and has not yet been handed
`Activated`.

`input` is the payload of the `Spawn` that scheduled it, and `Nothing` for any
other cause. `group` is the fan-out group it was scheduled into. `attempt`
counts from 1, and a retry reschedules the same instance with the next attempt.

-}
type alias Activation nodeId =
    { instanceId : NodeInstanceId nodeId
    , input : Maybe Json.Decode.Value
    , group : GroupId
    , attempt : Int
    }


{-| An instance in the active set: one that has reacted with `RemainActive`,
and so can still receive routed events, effect results and timer firings.

`awaiting` holds the ids, as strings, of the effects this instance requested
whose results have not arrived. It is empty for an instance that is only
listening. An id here is not always pending: an instance that deactivates its
own node and reacts with `RemainActive` in the same reaction is put back
awaiting the effects it just requested, whose pending entries were dropped.
Their results come back stale, so they do not remove those ids. `group`,
`attempt` and `input` are those of the activation that began the instance, and
every later event it is handed sees the same values.

-}
type alias NodeRuntime nodeId =
    { instance : NodeInstanceId nodeId
    , group : GroupId
    , awaiting : List String
    , attempt : Int
    , input : Maybe Json.Decode.Value
    }


{-| An effect a node requested whose result the engine is still waiting for.

`node` is the instance that requested it. `idempotencyKey` is the effect id as
a string. `requestedAt` is the superstep whose commit registered it. `attempt`
starts as the owning instance's attempt and goes up by one with each
`RetryEffect`.

An entry is removed when its result arrives, and when its owner leaves the
active set. An effect requested in a reaction whose disposition is anything
other than `RemainActive` is therefore never left pending: it is handed to the
host, but its result comes back stale.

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


{-| How far a pending effect is recorded as having got.

A pending effect is registered as `NotDispatched`, and stays so after it has
been handed to the host, because nothing tells the engine that the host has
performed it. `RetryEffect` marks it `Dispatched`.

The engine never sets `ResultRecorded` or `CancelRequested`. A result removes
the entry instead of marking it, and cancellation removes every entry. The
engine never reads this status.

-}
type PendingEffectStatus
    = NotDispatched
    | Dispatched
    | ResultRecorded
    | CancelRequested


{-| A timer a node requested that has not yet fired.

`token` is what the host must send back in `TimerFired`, and it is built from
the owning instance's key, the timer id and the superstep. `timerId` is the id
the node chose, and it is scoped to the owning instance. `delayMs` is a number
of milliseconds that the engine passes to the host and never reads itself.
`requestedAt` is the superstep whose commit registered the timer.

An entry is removed when the timer fires, when its owner leaves the active set,
and when the owner asks again for a timer with the same id, which replaces it.

-}
type alias PendingTimer nodeId =
    { token : String
    , timerId : TimerId
    , owner : NodeInstanceId nodeId
    , delayMs : Int
    , requestedAt : Superstep
    }


{-| How a barrier sorts the instances it waits for into _slots_, and so what it
counts. A slot is a set of instance keys, and it is _satisfied_ when it is not
empty and every instance in it has completed. The mode is chosen from the join
when the barrier is created.

`ByRegion` is used when the join declares a region, whose nodes are all
sources of the join. It has one slot, holding every instance of a region node
scheduled into the group, and counts instances. Wherever the barrier waits for
everything, it also waits for the region to go _quiescent_, which means that
no instance of any region node in the group is active or scheduled. This is
what a branch that passes through several region nodes before it rejoins
needs, because its later instances are registered only when they are
scheduled.

`ByNode` is used when the join has more than one distinct source node. It has
one slot per declared source, each created empty along with the barrier, and
counts satisfied slots. A source whose branch has not arrived, or whose
instances have not all completed, therefore holds back an `AllCompleted` join.

`ByInstance` is used when the join has a single source node. It has one slot,
holding every instance of that source scheduled into the group, and counts
instances. It judges only the instances registered so far, so when instances
of the source reach the group in different supersteps, it can fire before the
later ones are registered.

-}
type BarrierMode
    = ByNode
    | ByInstance
    | ByRegion


{-| One join, waiting within one fan-out group.

A barrier is created when the first instance of one of the join's sources is
scheduled into a group, and `barrierKey` names both the join and the group.
Every instance of a source scheduled into that group is registered in one of
the `slots`, as `BarrierMode` describes. `region` holds the region's node keys,
and is empty unless the mode is `ByRegion`.

`completed` and `failed` hold the instance keys credited so far. Only an
instance that completes is credited to `completed`, and only one that fails
with no retry left is credited to `failed`. An instance that reacts with
`RemainActive` does not resolve its slot, and one that becomes inactive never
will. One removed by `Deactivate` is credited by its own reaction in that
commit if the reaction completes, or fails with no retry left, since crediting
does not consult the active set. One that suspends resolves it only if it is
resumed and then completes or fails.

Every open barrier is evaluated at the end of every commit. It counts in
_units_: for `ByNode` a unit is a slot, which succeeds when it is satisfied,
and otherwise a unit is an instance, which succeeds when it has completed.
`AllCompleted` is met when there is at least one unit and every unit has
succeeded, and for `ByRegion` the region is also quiescent. `AnyCompleted` is
met when one unit has succeeded, and `AtLeast n` when `n` have. The failure
policy then decides:

  - `FailFast` fires when the join policy is met, and otherwise fails the run
    as soon as any instance has failed.
  - `RouteFailuresTo handler` is the same, except that on a failure it
    schedules `handler` in place of the destination instead of failing the
    run.
  - `ContinueWithSuccesses` ignores failures. Under `AnyCompleted` and
    `AtLeast n` it fires when the policy is met. Under `AllCompleted` it fires
    once everything has resolved with at least one unit succeeding. In every
    case it fails the run once everything has resolved without firing.
  - `WaitForAllThenFail` ignores the join policy. It waits until everything
    has resolved, then fires if nothing failed and fails the run otherwise.

Under `FailFast` and `RouteFailuresTo`, a success that meets the policy wins
over a failure credited in the same commit. _Everything has resolved_ means
that every slot is non-empty and each instance in it has completed or failed,
and, for `ByRegion`, that the region is quiescent.

Firing schedules the destination, or the handler, once, in the barrier's own
group. Once a barrier fires, routes its failures or fails, it is deleted and
its key is added to `firedJoins`. It is never created again, and completions or
failures that reach it later are dropped.

-}
type alias Barrier nodeId =
    { barrierKey : String
    , destination : nodeId
    , group : GroupId
    , mode : BarrierMode
    , region : Set String
    , slots : Dict String (Set String)
    , completed : Set String
    , failed : Set String
    , policy : JoinPolicy
    , failurePolicy : JoinFailurePolicy nodeId
    }


{-| An instance suspended by `SuspendActivation`, waiting for
`ResumeInterrupt`.

`interrupt` is what the node supplied when it suspended; the engine never
checks its `resumableBy`. `raisedAt` is the superstep whose commit recorded the
suspension. `group`, `attempt` and `input` are kept so that the resumed
instance carries on with the same ones. While suspended the instance is not in
the active set, so nothing else reaches it, and the effects and timers it had
were dropped when it suspended.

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


{-| An effect handed to the host to perform.

The host sends the result back as an `ExternalResult` quoting `effectId`, which
is how the result finds the instance that asked for it. `attempt` is the
owning instance's attempt, so it is 2 or more for an instance that has been
retried. `idempotencyKey` is the effect id as a string, and it stays the same
when `RetryEffect` hands the same effect out again with `attempt` one higher.

Being handed an effect does not mean the engine is waiting for it. An effect
requested in the same reaction as any disposition other than `RemainActive` is
handed out, but its result comes back stale.

-}
type alias ScheduledEffect nodeId effect =
    { effectId : EffectId
    , owner : NodeInstanceId nodeId
    , attempt : Int
    , effect : effect
    , idempotencyKey : String
    }


{-| A timer handed to the host, which is to wait `delayMs` milliseconds and
then send `TimerFired token`.

The engine reads no clock, so it never checks how long the host waited. The
firing is stale if, by the time it arrives, the owner has left the active set
or has asked again for a timer with the same id.

-}
type alias ScheduledTimer nodeId =
    { token : String
    , timerId : TimerId
    , owner : NodeInstanceId nodeId
    , delayMs : Int
    }


{-| One thing that happens to a run from outside it, to be fed to `reduce`.
None of these is queued: each is delivered as soon as `reduce` is given it.

`ExternalResult` is the result of an effect, as an application event. It is
handed to the instance that requested the effect as `EffectCompleted`. If the
effect is not pending, the result is stale: it is traced as
`StaleResultIgnored` and does nothing else. If the effect is pending but its
owner is no longer in the active set, the result is also stale, and the
pending entry is removed.

`ExternalEvent` is handed, in one delivery superstep, to every active instance
of every node that has a route whose predicate matches the event, each
instance at most once. It never activates anything, and an event with no
active recipient is dropped.

`TimerFired` carries a `ScheduledTimer`'s token. The owning instance is handed
`TimerElapsed` with the timer id it chose. A token that is not pending is
stale.

`ResumeInterrupt` hands `Resumed` with the given value to the instance
suspended on that interrupt.

`RetryEffect` hands a pending effect to the host again, with the same effect id
and the attempt one higher. No node runs and no superstep is committed. It has
nothing to do with a node's retry policy.

`CancelExecution` sets the status to `Cancelled` and empties the runnable list,
the queue, the active set, the pending effects and timers, the barriers and the
interrupts. It commits no superstep and traces nothing.

-}
type RuntimeInput event
    = ExternalResult { effectId : EffectId, event : event }
    | ExternalEvent event
    | TimerFired String
    | ResumeInterrupt InterruptId Json.Decode.Value
    | RetryEffect EffectId
    | CancelExecution


{-| One thing the engine did. A `Reduction`'s trace lists them in the order they
happened.

`ExecutionStarted` opens the trace of `start`. Each superstep's events begin
with `SuperstepStarted`, which carries the number of the superstep being
committed, followed by a `NodeStarted` for every instance in the batch in
canonical order, whether it is being activated or handed an event. Then come
the events of each reaction in canonical order, then those of the barriers the
commit resolved, then `StateCommitted` with the superstep's checkpoint id, and
then `ExecutionCompleted` if the commit completed the run. `EventDelivered`,
which carries the number of recipients, and `TimerDelivered` come just before
the superstep that delivers them.

`NodeScheduled` is traced when an instance is scheduled, but not when it is
rescheduled for a retry. `NodeWaitingForEffect` is traced for every effect
requested, including those whose tracking is dropped at once.
`NodeDeactivated` is traced for `BecomeInactive`, and not for instances removed
by `Deactivate`. `NodeFailedEvent` is traced for every failure, including those
that are retried. `JoinSatisfied` carries a barrier key, and is traced when a
barrier fires or routes its failures, but not when it fails the run.

`NodeCompletedEvent` is traced when an instance reacts with
`CompleteActivation`, and `InterruptCreated`, which carries the new
interrupt's id, when one reacts with `SuspendActivation`. `NodePublished` is
traced for every `Publish` and carries the instance that published.
`TimerRequested` is traced for every `RequestTimer` and carries the timer's
token and its delay in milliseconds.

`EventDropped` means that an event found no active recipient, or reached a run
that had ended. The stale events mean that a result or timer firing did
nothing, as `RuntimeInput` describes.

Nothing is traced for cancellation, and no event marks a run failing.
`ExecutionCompleted` is not traced when `start` completes because no start rule
matched.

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


{-| Why a reduction was rejected. An error changes nothing: the caller still
holds the execution it passed in, and whatever happened before the error in
that reduction is discarded.

`UnknownNode` carries a node key that the compiled graph does not contain. It
arises when a reaction activates or spawns a node that is not in the graph, and
when an execution holds an instance of one.

`ChannelError` means that a channel's combine or apply function returned an
error, in a commit or in `fork`.

`LimitExceeded` names the limit exceeded. `maxNodeEvaluationsPerReduction`
counts the reactions evaluated in one call to `start` or `reduce`, deliveries
included, and is checked before each activation superstep.
`maxActivationsPerSuperstep` counts the reactions in one commit, of either
kind. `maxSupersteps` is compared with the run's superstep counter, which every
superstep advances, and is checked before each activation superstep. `resume`
also reports a graph-version mismatch as `LimitExceeded`. Exceeding
`maxFanOut` is not an error: it fails the run.

`NoSuchEffect` answers a `RetryEffect` for an effect that is not pending, and
`NoSuchInterrupt` a `ResumeInterrupt` for an interrupt that does not exist.

`ExecutionAlreadyTerminal` answers a `ResumeInterrupt` sent to a run that has
ended.

-}
type RuntimeError
    = UnknownNode String
    | ChannelError StateConflict
    | LimitExceeded String
    | NoSuchEffect EffectId
    | NoSuchInterrupt InterruptId
    | ExecutionAlreadyTerminal


{-| Returns a one-line English description of a `RuntimeError`.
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


{-| What `start` and `reduce` return: the run's next state, the work the host
must carry out, and what happened.

`effects` and `timers` hold what was requested in this reduction, in the order
it was requested, except what was requested in a commit during which a failure
of the run was recorded (see `ExecutionStatus`). `trace` holds only this
reduction's events.

-}
type alias Reduction nodeId state event effect =
    { execution : Execution nodeId state event effect
    , effects : List (ScheduledEffect nodeId effect)
    , timers : List (ScheduledTimer nodeId)
    , trace : List (TraceEvent nodeId)
    }



-- INTERNAL ACCUMULATORS ------------------------------------------------------


{-| The result of one call to `start` or `reduce`, as it is built up: the
execution so far, the effects, timers and trace gathered across its
supersteps, and `evaluations`, the number of reactions evaluated, which
`maxNodeEvaluationsPerReduction` limits.
-}
type alias Acc nodeId state event effect =
    { exec : Execution nodeId state event effect
    , effects : List (ScheduledEffect nodeId effect)
    , timers : List (ScheduledTimer nodeId)
    , trace : List (TraceEvent nodeId)
    , evaluations : Int
    }


{-| The scheduler state as one commit changes it while applying its reactions,
together with what the commit produces.

`successors` holds the activations the commit has scheduled, in order.
`publishQueue`, `effectsOut`, `timersOut` and `trace` are built newest first,
and reversed when the commit ends. `fatal` holds the reasons for failing the
run found during the commit.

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


{-| Returns the commit state for `exec`: its scheduler's collections, with
nothing yet scheduled, published, handed out, traced or failed.
-}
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


{-| Starts a run of `graph` from the `initial` state, under the given execution
id, and runs it to quiescence.

The start rules are evaluated once, against the initial state. Every
`StartAlways` node is scheduled, and so is the first `StartWhen` or
`StartOtherwise` rule, in the order the rules were declared, whose condition
holds; a `StartOtherwise` rule always holds. The started nodes are in fan-out
group `"root"`. If no rule matches, the run is `Completed` at once and no
superstep is run.

The execution id is built into every effect, interrupt and checkpoint id the
run derives. The graph's version is recorded in the execution, for `resume` to
check.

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
                    -- With no start node there is nothing to run, so the run is vacuously complete.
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


{-| Returns `exec` with `f` applied to its scheduler state.
-}
mapScheduler :
    (SchedulerState nodeId event effect -> SchedulerState nodeId event effect)
    -> Execution nodeId state event effect
    -> Execution nodeId state event effect
mapScheduler f exec =
    { exec | scheduler = f exec.scheduler }


{-| Returns the nodes the start `rules` select for `state`: every `StartAlways`
node in declaration order, followed by the node of the first `StartWhen` whose
condition holds or the first `StartOtherwise`, whichever comes first.
-}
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


{-| Feeds one input to a run and runs it to quiescence, returning the run's
next state and the work the host must carry out. `RuntimeInput` says what each
input does.

After delivering the input, `reduce` runs every runnable activation as one
superstep, and repeats until none is runnable. It then delivers the oldest
published event and runs again, and it stops when nothing is runnable and no
published event waits, or when the run has ended. A `RetryEffect` runs
nothing.

A run that has ended is never changed. Given one, a result or a `RetryEffect`
is traced as stale, an event as dropped and a timer firing as stale,
`CancelExecution` does nothing, and `ResumeInterrupt` is an error.

-}
reduce :
    Superstep.CompiledGraph nodeId state update event effect
    -> RuntimeInput event
    -> Execution nodeId state event effect
    -> Result RuntimeError (Reduction nodeId state event effect)
reduce graph input exec =
    if terminalStatus exec.scheduler.status then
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


{-| Returns an empty accumulator for a reduction that begins from `exec`.
-}
accFor : Execution nodeId state event effect -> Acc nodeId state event effect
accFor exec =
    { exec = exec, effects = [], timers = [], trace = [], evaluations = 0 }


{-| Returns a reduction that leaves `exec` unchanged and traces the result of
`effectId` as stale.
-}
stale :
    EffectId
    -> Execution nodeId state event effect
    -> Result RuntimeError (Reduction nodeId state event effect)
stale effectId exec =
    Ok { execution = exec, effects = [], timers = [], trace = [ StaleResultIgnored effectId ] }



-- INPUT DELIVERY -------------------------------------------------------------


{-| Delivers the result of effect `effectId` to the instance that requested it,
as `EffectCompleted`, and runs to quiescence. The effect stops being pending,
and stops being awaited by its owner, before the owner reacts.

If the effect is not pending, the result is stale and nothing changes. If it
is pending but its owner is not in the active set, the entry is removed and the
result is stale.

-}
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
            stale effectId exec

        Just pending ->
            let
                instKey =
                    Id.instanceKey nodeKey pending.node
            in
            case Dict.get instKey scheduler.active of
                Nothing ->
                    Ok
                        { execution =
                            mapScheduler (\s -> { s | pendingEffects = Dict.remove effKey s.pendingEffects }) exec
                        , effects = []
                        , timers = []
                        , trace = [ StaleResultIgnored effectId ]
                        }

                Just nr ->
                    let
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


{-| Delivers a timer firing to the instance that requested the timer, as
`TimerElapsed` with the timer's id, and runs to quiescence. The timer stops
being pending. A token that is not pending is stale and changes nothing; one
whose owner is not in the active set is removed and is stale.
-}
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


{-| Hands `Resumed value` to the instance suspended on `interruptId`, and runs
to quiescence. The interrupt is removed, and the instance is rebuilt from it
with nothing awaited; its reaction decides whether it rejoins the active set.
An unknown interrupt is `NoSuchInterrupt`.
-}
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


{-| Hands a pending effect to the host again with its attempt one higher, and
marks it `Dispatched`. The effect id and idempotency key are unchanged, and
nothing runs. An effect that is not pending is `NoSuchEffect`.
-}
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


{-| Hands `runtimeEvent` to one instance and commits its reaction as a
delivery superstep.
-}
deliverTo :
    Superstep.CompiledGraph nodeId state update event effect
    -> RuntimeEvent event
    -> NodeRuntime nodeId
    -> Acc nodeId state event effect
    -> Result RuntimeError (Acc nodeId state event effect)
deliverTo graph runtimeEvent nr acc =
    deliverBatch graph runtimeEvent [ nr ] acc


{-| Hands `runtimeEvent` to every instance in `recipients`, each reading the
same snapshot, and commits their reactions together as one delivery superstep.
A recipient whose node is not in the graph is `UnknownNode`.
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


{-| Delivers `event` to every active instance of every node with a route that
matches it, in one delivery superstep. If there is no such instance, nothing is
committed and the event is traced as dropped.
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


{-| Runs the reduction to quiescence. Each time round, every runnable
activation runs as one activation superstep, or, when none is runnable, the
oldest published event is delivered. It stops when neither is left or the
status is terminal. The limits on evaluations and supersteps are checked before
each activation superstep, and not before a delivery.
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


{-| Returns whether `s` is `Completed`, `Failed` or `Cancelled`.
-}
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


{-| Checks the limits that must hold before another activation superstep runs.
It is an error if more reactions have been evaluated in this reduction than
`maxNodeEvaluationsPerReduction` allows, or if the superstep counter has
reached `maxSupersteps`.
-}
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


{-| Runs every runnable activation as one activation superstep. Each is handed
`Activated`, reading the same snapshot, and their reactions are committed
together. The runnable list is emptied before the commit. An activation whose
node is not in the graph is `UnknownNode`.
-}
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


{-| Returns the key that puts activations in canonical order: node key, then
activation id.
-}
activationSortKey : (nodeId -> String) -> Activation nodeId -> ( String, Int )
activationSortKey nodeKey act =
    ( nodeKey act.instanceId.nodeId
    , Id.activationIdToInt act.instanceId.activation
    )


{-| Applies `f` to every element of a list and returns the results in order,
or the error for the earliest element that fails.
-}
traverseResult : (a -> Result e b) -> List a -> Result e (List b)
traverseResult f =
    List.foldr
        (\a acc ->
            Result.map2 (::) (f a) acc
        )
        (Ok [])



-- COMMIT ONE BATCH -----------------------------------------------------------


{-| Commits one batch of reactions as superstep `ss`.

The batch is put in canonical order. Its updates are combined and applied to
state, and then each reaction is applied against the new state. Then every
open barrier is evaluated and the status chosen. The superstep's checkpoint id
is added to the history, and the events the batch published to the end of the
queue. If a failure of the run was recorded while applying the reactions or
evaluating the barriers, the commit's effects and timers are not added to what
is handed to the host; an unsatisfiable barrier found when choosing the status
does not withhold them. A batch larger than `maxActivationsPerSuperstep`,
or a channel error, rejects the reduction.

The runnable list is replaced by the successors this commit scheduled, not
added to. An activation superstep has just taken that list, and a delivery is
committed only when it is empty in any execution `start` or `reduce` returned,
so nothing is lost. An execution built by hand with runnable activations would
lose them to a delivery.

-}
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


{-| Chooses the status at the end of a commit, by the rules `ExecutionStatus`
sets out, and returns it with the activations to run next and any
`ExecutionCompleted` event.

An open barrier fails the run only when nothing is scheduled, active or
interrupted, because while anything is, it may yet credit the barrier.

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
        -- A barrier left open here can never resolve, for example when its
        -- sources were reached at different fan-out depths, or a source's
        -- branch was never taken.
        ( Failed ("unsatisfiable join barrier(s): " ++ String.join ", " (Dict.keys sched.barriers)), [], [] )

    else
        ( Completed, [], [ ExecutionCompleted ] )


{-| Returns `prev` with `updates` committed. The updates are grouped by
channel, keeping their order within each channel, and each group, even a group
of one, is combined into one update. The combined updates are applied one
channel at a time in channel-id order, each to the state the one before left.
The first error from a combine or an apply is returned.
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


{-| Applies one reaction to the commit state, given `newState`, the state the
commit produced.

The reaction's effects are registered as pending and handed to the host. Its
control actions are applied in list order, and `Activate` and `Spawn` are
collected. Then its disposition decides the rest:

  - `RemainActive` puts the instance in the active set, adding the new effects
    to those it awaits, and schedules the collected activations.
  - `BecomeInactive` removes the instance and schedules the collected
    activations.
  - `CompleteActivation` removes the instance, credits the barriers it feeds,
    and schedules the targets of its control edges followed by the collected
    activations. If the reaction carries `EndBranch`, nothing is scheduled.
  - `SuspendActivation` removes the instance and records an interrupt.
  - `FailActivation` removes the instance and then retries it, fails the run,
    or credits its barriers with a failure.

The `Activate` and `Spawn` of a reaction that suspends or fails are discarded,
and `EndBranch` has an effect only on completion. Removing an instance drops
the tracking of its effects and timers, including those it has just requested.

-}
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

        sched2 =
            List.foldl (applyControl graph ss act instKey) sched1 r.control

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


{-| Removes an instance from the active set and forgets the pending effects and
timers it owns. Nothing is cancelled: whatever has been handed to the host
stays with it, and its result or firing will come back stale.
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


{-| Applies one control action of the reacting instance.

`RequestTimer` registers a timer and hands it to the host, replacing any
pending timer the instance has with the same id. `Publish` adds the event to
those this commit will put on the queue. `Deactivate` removes every active
instance of the node, as `dropInstance` does, and traces nothing. It affects
the active set as it stands at this point in the commit, so an instance of that
node that reacts later in the same commit with `RemainActive` is put back.
`Activate`, `Spawn` and `EndBranch` are handled by `applyReaction`, and do
nothing here.

`Deactivate` of the reacting instance's own node removes the reacting instance
too. Its effects from this reaction are registered by then, so their pending
entries are dropped, and so is any timer it requested earlier in its control
list; a timer requested after the `Deactivate` stays pending. If the reaction
is `RemainActive`, the instance is put back awaiting only the ids of those
effects. Their results come back stale and do not clear them, so the instance
keeps counting as awaiting effects, which holds the run in `WaitingForEffects`
unless a higher-priority status applies.

-}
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


{-| Schedules `specs`, collected from `Activate` and `Spawn`, as successors of
`act` without following any control edge, for a reaction that did not
complete. The group rule is that of `scheduleAll`.
-}
scheduleSpecs :
    Superstep.CompiledGraph nodeId state update event effect
    -> Activation nodeId
    -> List { nodeId : nodeId, input : Maybe Json.Decode.Value }
    -> Sched nodeId event effect
    -> Sched nodeId event effect
scheduleSpecs graph act specs sched =
    scheduleAll graph act specs sched


{-| Schedules the successors of a completed instance: the targets of its
control edges, evaluated against `newState`, followed by `controlSpecs`. If a
terminal edge or an ending select arm matched, the branch ends: the edge
targets are dropped, and `controlSpecs` alone are scheduled.
-}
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
            if routeResult.ended then
                []

            else
                List.map (\to -> { nodeId = to, input = Nothing }) routeResult.targets
    in
    scheduleAll graph act (edgeSpecs ++ controlSpecs) sched


{-| Schedules every spec in `allSpecs`, in order, as a successor of `act`, each
on a child of `act`'s branch.

Two or more successors open a new fan-out group, named by `act`'s instance key.
A single successor inherits `act`'s group, which is what lets a join whose
branches pass through different intermediate nodes still meet in one barrier.
More successors than `maxFanOut` allows schedules none of them and fails the
run.

-}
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


{-| Records an interrupt for the suspending instance, keeping its group,
attempt and input for when it is resumed.
-}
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


{-| Decides what a failed activation leads to.

If the node's retry policy accepts the failure's class and `act.attempt` is
below `maxAttempts`, the same instance is rescheduled with the next attempt,
for the next superstep of this reduction and with no delay. It keeps its
activation id, branch, group and place in any barrier, and is not traced as
scheduled.

Otherwise, if the node is the source of no join, the run fails with the
failure's reason. If it is the source of any join, the failure is credited to
each such join's barrier in the instance's group, whose failure policy then
decides. A barrier that has already resolved no longer exists, and there the
failure is dropped without failing the run.

-}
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
        { sched
            | successors = sched.successors ++ [ { act | attempt = act.attempt + 1 } ]
            , trace = trace
        }

    else if List.isEmpty joinsHere then
        { sched
            | fatal = sched.fatal ++ [ Node.failureReason nodeFailure ]
            , trace = trace
        }

    else
        markJoinFailed graph act { sched | trace = trace }



-- JOINS ----------------------------------------------------------------------


{-| Schedules a new instance of `spec.nodeId` in group `spec.group`, with the
next activation id, attempt 1, and a branch below `spec.parentBranch` that is
labelled with the node's key and `spec.index`.

For every join the node is a source of, the instance is registered in that
join's barrier for the group, which is created if this is its first instance.
A barrier that has already resolved is not created again, and the instance is
not registered in it.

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


{-| Returns the string that identifies a join: its destination's key and its
sorted source keys. It is part of the barrier key, so two joins into the same
destination keep separate barriers within one group.
-}
joinIdentity : (nodeId -> String) -> JoinDefinition nodeId -> String
joinIdentity nodeKey j =
    nodeKey (Edge.joinDestination j)
        ++ "|"
        ++ String.join "," (List.sort (List.map nodeKey (Edge.joinSources j)))


{-| Returns the barrier mode for join `j`: `ByRegion` if it declares a region,
`ByNode` if it has more than one distinct source, and `ByInstance` otherwise.
-}
barrierModeOf : (nodeId -> String) -> JoinDefinition nodeId -> BarrierMode
barrierModeOf nodeKey j =
    if not (List.isEmpty (Edge.joinRegion j)) then
        -- Tested first: a region's nodes are also the join's sources, so the
        -- source count below would otherwise classify a region join.
        ByRegion

    else if Set.size (Set.fromList (List.map nodeKey (Edge.joinSources j))) > 1 then
        ByNode

    else
        ByInstance


{-| Returns `existing` with instance `instKey`, of source node `nodeKeyStr`,
added to its slot. When there is no barrier yet, returns a new barrier `bkey`
for join `j` in `group`, holding just that instance. A new `ByNode` barrier
starts with an empty slot for every declared source.
-}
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

                ByRegion ->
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
            , region = Set.fromList (List.map nodeKey (Edge.joinRegion j))
            , slots =
                addInstance
                    (case mode of
                        ByNode ->
                            -- An empty slot holds the join back until that source's branch arrives.
                            Edge.joinSources j
                                |> List.map (\src -> ( nodeKey src, Set.empty ))
                                |> Dict.fromList

                        ByInstance ->
                            Dict.empty

                        ByRegion ->
                            Dict.empty
                    )
            , completed = Set.empty
            , failed = Set.empty
            , policy = Edge.joinPolicy j
            , failurePolicy = Edge.joinFailurePolicy j
            }


{-| Applies `touch` to each barrier, in the instance's own group, of every join
the instance's node is a source of, passing it the instance key.

A missing barrier is left missing. Every barrier an instance can feed was
created or joined when the instance was scheduled, so a missing one has already
resolved, and a late completion or failure is dropped.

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


{-| Credits a completed instance to the barriers it feeds in its group.
-}
markJoinCompleted :
    Superstep.CompiledGraph nodeId state update event effect
    -> Activation nodeId
    -> Sched nodeId event effect
    -> Sched nodeId event effect
markJoinCompleted =
    updateBarriers (\b mk -> { b | completed = Set.insert mk b.completed })


{-| Credits a failed instance, one with no retry left, to the barriers it feeds
in its group.
-}
markJoinFailed :
    Superstep.CompiledGraph nodeId state update event effect
    -> Activation nodeId
    -> Sched nodeId event effect
    -> Sched nodeId event effect
markJoinFailed =
    updateBarriers (\b mk -> { b | failed = Set.insert mk b.failed })


{-| What evaluating a barrier decides.

`BarrierPending` leaves the barrier open. `BarrierFire` schedules the join's
destination. `BarrierRoute` schedules the failure handler it carries, in place
of the destination. `BarrierFail` fails the run with the reason it carries.

-}
type BarrierOutcome nodeId
    = BarrierPending
    | BarrierFire
    | BarrierFail String
    | BarrierRoute nodeId


{-| Decides barrier `b`'s outcome by the rules the `Barrier` docstring sets
out. `regionQuiescent` says whether its region has gone quiescent, and is
`True` for a barrier that is not `ByRegion`.
-}
evaluateBarrier : Bool -> Barrier nodeId -> BarrierOutcome nodeId
evaluateBarrier regionQuiescent b =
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

                ByRegion ->
                    let
                        insts =
                            Dict.get "*" b.slots |> Maybe.withDefault Set.empty
                    in
                    ( Set.size (Set.intersect insts b.completed)
                    , Set.size insts
                      -- Both are needed: a suspended instance is neither active nor scheduled, yet unresolved.
                    , regionQuiescent && slotResolved insts
                    )

        anyFailed =
            not (Set.isEmpty b.failed)

        successPolicyMet =
            case b.policy of
                AllCompleted ->
                    -- Only "all" waits for quiescence; the others may fire while the region is busy.
                    regionQuiescent && totalUnits > 0 && successUnits == totalUnits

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


{-| Evaluates every open barrier once, against the commit state after all the
batch's reactions, and acts on the outcomes in barrier-key order.

A barrier that fires or routes its failures schedules its destination or
handler, in the barrier's group and on a branch named by the group. One that
fails adds its reason to the commit's failures. Either way the barrier is
resolved and never created again. Every outcome, quiescence included, is
decided before any of them is acted on, and a barrier created by scheduling a
destination is first evaluated at the next commit.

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
                |> List.map (\( k, b ) -> ( k, b, evaluateBarrier (regionIsQuiescent graph sched b) b ))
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


{-| Returns whether barrier `b`'s region has gone quiescent: whether no
instance of any region node in the barrier's group is active or scheduled. It
is `True` for a barrier that is not `ByRegion`.

The answer is exact with respect to the batch's reactions, because of when it
is asked. `fireBarriers` runs after every reaction in the batch has been
applied, and the runnable list is either empty or was taken for this batch. So
every live instance is in `sched.active`, and every instance a reaction
scheduled, retries included, is in `sched.successors`. An effect result, a
timer firing or a published event reaches only an active instance, so none of
them can produce a region instance from outside those two.

It is not exact with respect to other barriers. `fireBarriers` decides every
outcome before acting on any, so when another barrier firing in the same pass
schedules a region node into this barrier's group, this barrier has already
seen the region as quiescent, and can fire in the same commit that schedules
the new region instance.

The one other place a region instance can be is suspended on an interrupt,
where it is neither active nor scheduled, and this returns `True`. Its slot is
still unresolved, though, and `evaluateBarrier` also requires the slot to have
resolved, which holds the barrier until the instance is resumed and finishes.

-}
regionIsQuiescent :
    Superstep.CompiledGraph nodeId state update event effect
    -> Sched nodeId event effect
    -> Barrier nodeId
    -> Bool
regionIsQuiescent graph sched b =
    case b.mode of
        ByRegion ->
            let
                nodeKey =
                    Superstep.graphNodeKey graph

                inRegion group nodeId =
                    group == b.group && Set.member (nodeKey nodeId) b.region

                liveInstance nr =
                    inRegion nr.group nr.instance.nodeId

                scheduledInstance act =
                    inRegion act.group act.instanceId.nodeId
            in
            not (List.any liveInstance (Dict.values sched.active))
                && not (List.any scheduledInstance sched.successors)

        _ ->
            True


{-| Removes a barrier that fired or routed its failures, records its key so it
is never created again, and traces `JoinSatisfied`.
-}
resolveBarrier : String -> Sched nodeId event effect -> Sched nodeId event effect
resolveBarrier bkey acc =
    { acc
        | barriers = Dict.remove bkey acc.barriers
        , firedJoins = Set.insert bkey acc.firedJoins
        , trace = JoinSatisfied bkey :: acc.trace
    }



-- RESUME / FORK --------------------------------------------------------------


{-| Returns `exec` unchanged if it was started with the same graph version as
`graph`.

The two version numbers are compared and nothing else is checked or run. A
mismatch is reported as `LimitExceeded`.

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


{-| Copies `exec` as a separate run with the id `newExecId`, and with `updates`
applied to its state.

The updates are combined and applied as a commit would apply them, and a
channel error is returned as `ChannelError`. The history starts empty, and
everything else is kept as it was: the superstep counter, the status, the
active set, the pending effects and timers, the barriers and the interrupts.
Pending effects keep ids derived from the old execution id. No node runs, no
superstep is committed, and the status is not recomputed, so a fork of a run
that has ended has ended too.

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


{-| Returns the reduction an accumulator has built.
-}
finish : Acc nodeId state event effect -> Reduction nodeId state event effect
finish acc =
    { execution = acc.exec, effects = acc.effects, timers = acc.timers, trace = acc.trace }



-- INSPECTION -----------------------------------------------------------------


{-| Returns the run's status.
-}
status : Execution nodeId state event effect -> ExecutionStatus
status exec =
    exec.scheduler.status


{-| Returns the application's state as last committed.
-}
currentState : Execution nodeId state event effect -> state
currentState exec =
    exec.applicationState


{-| Returns the number of the last superstep committed, which is zero before the
first.
-}
superstepOf : Execution nodeId state event effect -> Superstep
superstepOf exec =
    exec.scheduler.superstep


{-| Returns whether the run has ended, which is when its status is
`Completed`, `Failed` or `Cancelled`. A `Listening` run has not ended.
-}
isTerminal : Execution nodeId state event effect -> Bool
isTerminal exec =
    terminalStatus exec.scheduler.status


{-| Returns the effects whose results the run is waiting for. A failed run can
still hold effects requested in the commit that failed it, which were never
handed to the host.
-}
pendingEffects : Execution nodeId state event effect -> List (PendingEffect nodeId effect)
pendingEffects exec =
    Dict.values exec.scheduler.pendingEffects


{-| Returns the ids of the effects `pendingEffects` returns.
-}
pendingEffectIds : Execution nodeId state event effect -> List EffectId
pendingEffectIds exec =
    Dict.values exec.scheduler.pendingEffects |> List.map .effectId


{-| Returns the timers that have been requested and have not fired.
-}
pendingTimers : Execution nodeId state event effect -> List (PendingTimer nodeId)
pendingTimers exec =
    Dict.values exec.scheduler.pendingTimers


{-| Returns the instances in the active set, whether awaiting effect results or
only listening. A suspended instance is not among them; `activeInterrupts`
returns those.
-}
activeInstances : Execution nodeId state event effect -> List (NodeRuntime nodeId)
activeInstances exec =
    Dict.values exec.scheduler.active


{-| Returns the suspended instances waiting for `ResumeInterrupt`.
-}
activeInterrupts : Execution nodeId state event effect -> List (InterruptState nodeId)
activeInterrupts exec =
    Dict.values exec.scheduler.interrupts


{-| Returns one checkpoint id for each superstep committed, oldest first. A
fork's history starts empty.
-}
history : Execution nodeId state event effect -> List CheckpointId
history exec =
    exec.scheduler.history

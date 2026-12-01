module Superstep.Node exposing
    ( Node, node, withRetry
    , RuntimeEvent(..)
    , NodeContext
    , NodeReaction, Control(..), Disposition(..)
    , reaction, continue, request, complete, completeWith, suspend, failWith, ignore
    , withControl, andRemainActive
    , Interrupt, ResumePolicy(..)
    , NodeFailure, FailureClass(..), failure, failureClass, failureReason
    , RetryPolicy, Backoff(..), JitterPolicy(..), noRetry, retryTransient
    )

{-| The contract between a node and the engine that runs it: what a node is
handed, and what it may hand back. Nothing else passes between the two.

A node is an _event reducer_. It is a pure function that is handed one event at
a time, together with a read-only view of the committed state, and returns a
_reaction_ saying what should happen next. It is not a one-shot task. A node
that does one piece of work and finishes, and a node that goes on reacting
indefinitely to events and timers, are written the same way and differ only in
what their reactions say. `Superstep.Task` builds the one-shot kind from
callbacks.

A node runs as _instances_. An instance is one scheduled invocation of a node.
It is handed `Activated` first. After that, for as long as it is _active_, it
is handed the results of its effects, the firings of its timers, and _routed
events_. A routed event is one that comes from outside the execution or is
published by a node, and it is delivered to the active instances of every node
whose _route_, a predicate the graph attaches to that node, matches it. An
instance that has suspended is not active, and the only event it is handed is
`Resumed`, when its interrupt is resumed. Many instances of one node may exist
at once. Instances run in _supersteps_: every reaction in one superstep reads
the same state, and their updates are combined and committed together, so a
node never sees its own writes, or those of a node running beside it, until a
later event.

A reaction has four parts, and they answer different questions. The _updates_
are partial writes to the application's state, committed at the end of the
superstep. The _effects_ are requests for external work, as values of the
application's own type; the engine hands them to the _host_, the program that
drives the engine and performs that work, and returns each result to the
instance that asked for it. The _control actions_ are scheduling
requests, such as starting another node, publishing an event or setting a
timer. The _disposition_ is how this instance's handling of the event ends, and
there is exactly one per reaction. That is why suspension and failure are
dispositions and not control actions: a reaction may ask for many things, but it
ends in one way.

The parts are acted on in a fixed order: the effects are registered, then the
control actions are applied in list order, then the disposition. Any
disposition other than `RemainActive` takes the instance out of the set of
active instances and stops tracking every effect and timer it owns, including
those requested in the same reaction. Those are still handed to the host, but
their results and firings are ignored when they come back.

The exception is a superstep whose commit fails the run. Then no effect or timer
requested by any reaction in that superstep is handed to the host at all.

This module holds only types and the functions that build and read them. The rules
described here are carried out by `Superstep.Runtime`.

@docs Node, node, withRetry
@docs RuntimeEvent
@docs NodeContext
@docs NodeReaction, Control, Disposition
@docs reaction, continue, request, complete, completeWith, suspend, failWith, ignore
@docs withControl, andRemainActive


# Interrupts

@docs Interrupt, ResumePolicy


# Failures and retries

A node fails an activation by returning `FailActivation` with a `NodeFailure`,
which carries a `FailureClass` and a reason. The node's `RetryPolicy` decides
from the class whether the instance runs again. Retry is part of every node,
because any node that asks for external work can meet a failure that goes away
on a second try.

@docs NodeFailure, FailureClass, failure, failureClass, failureReason
@docs RetryPolicy, Backoff, JitterPolicy, noRetry, retryTransient

-}

import Superstep.Id exposing (EffectId, NodeInstanceId, Superstep, TimerId)
import Json.Decode
import Json.Encode


{-| A node as it is added to a graph: its identifier, its handler `receive`, and
the retry policy consulted when one of its activations fails.

`Superstep.addNode` replaces `id` with the identifier it is given, so the value
set here does not survive into a graph.

-}
type alias Node nodeId state update event effect =
    { id : nodeId
    , receive : RuntimeEvent event -> NodeContext nodeId state -> NodeReaction nodeId update event effect
    , retry : RetryPolicy
    }


{-| Builds a node from its identifier and handler, with `noRetry` as its retry
policy.
-}
node :
    nodeId
    -> (RuntimeEvent event -> NodeContext nodeId state -> NodeReaction nodeId update event effect)
    -> Node nodeId state update event effect
node id receive =
    { id = id
    , receive = receive
    , retry = noRetry
    }


{-| Returns the node with its retry policy replaced by `policy`.
-}
withRetry : RetryPolicy -> Node nodeId state update event effect -> Node nodeId state update event effect
withRetry policy def =
    { def | retry = policy }


{-| Something that happens to one instance of a node, and the only thing its
handler is ever given to react to.

`Activated` is the first event every instance receives, and it receives it once
per attempt. It arrives because the instance was scheduled: by a start rule, by
a control edge when another instance completed, by an `Activate` or `Spawn`
control action, by a join firing, by a join that sends its failures to this
node, or by a retry of this same instance after it failed.

`External` carries an event delivered through a route. The event either came
from outside the execution or was published by a node with `Publish`. It
reaches only instances that are active, and never schedules a new one.

`EffectCompleted` carries the id of an effect this instance requested and its
result, as a value of the application's event type. It arrives only while the
instance is still active; a result for an instance that has since left the
active set is ignored.

`TimerElapsed` carries the id of a timer this instance requested with
`RequestTimer`, once the host reports that its delay has passed.

`Resumed` carries the value supplied when this instance's interrupt is resumed.
It is the one event handed to an instance that is suspended rather than active.

-}
type RuntimeEvent event
    = Activated
    | External event
    | EffectCompleted EffectId event
    | TimerElapsed TimerId
    | Resumed Json.Decode.Value


{-| What a handler knows besides the event: which instance it is running as,
and the state it reads.

`state` is the state committed by the previous superstep, and every reaction in
the same superstep sees the same value. `superstep` is the number of that
committed state, not of the superstep this reaction's updates will be committed
in, which is the next one.

`instanceId` identifies this instance: the node, its activation, and the
branch of the run it belongs to.

`attempt` starts at 1 and rises by one each time the instance is retried after
a failure.

`input` is the payload of the `Spawn` that scheduled this instance, and
`Nothing` for an instance scheduled any other way. It stays the same for the
life of the instance, through retries and resumption.

-}
type alias NodeContext nodeId state =
    { nodeId : nodeId
    , instanceId : NodeInstanceId nodeId
    , state : state
    , superstep : Superstep
    , attempt : Int
    , input : Maybe Json.Decode.Value
    }


{-| What a handler returns for one event: the writes it makes, the external work
it asks for, the scheduling it requests, and how its handling of the event ends.

`updates` are not applied one by one. Every update from every reaction in the
superstep is combined per channel and committed together, and the handler sees
the result no sooner than its next event.

`effects` are values of the application's own type, which the engine does not
interpret. Each is given an id and handed to the host, and its result comes
back to this instance as `EffectCompleted`.

`control` actions are applied in list order.

Effects and timers are tracked only while the instance stays active. Requested
together with any `disposition` other than `RemainActive`, they are still handed
to the host, but their results and firings are ignored when they come back.

The exception is a superstep whose commit fails the run. Its updates are still
committed and the events published in it are still queued, but none of the
effects or timers requested in that superstep, by this reaction or any other,
is handed to the host.

-}
type alias NodeReaction nodeId update event effect =
    { updates : List update
    , effects : List effect
    , control : List (Control nodeId event)
    , disposition : Disposition
    }


{-| A scheduling request made inside a reaction, beyond what the graph's edges
would do on their own.

`Activate` schedules a new instance of the given node, which is handed
`Activated` in a later superstep. `Spawn` does the same and gives the new
instance a JSON payload, which it reads as `input` in its context. Several of
them in one reaction start several instances, which is how a node fans out to a
number of branches chosen at run time. Both are acted on when the disposition is
`RemainActive`, `BecomeInactive` or `CompleteActivation`, and are discarded
when it is `SuspendActivation` or `FailActivation`. Only with
`CompleteActivation` are they scheduled alongside the targets of the node's
control edges.

`EndBranch` has an effect only in a reaction that completes. It stops that
completion from scheduling anything: neither the targets of the node's control
edges nor any `Activate` or `Spawn` in the same reaction are scheduled. The
completion still counts towards any join the node is a source of.

`Deactivate` removes every instance of the given node that is in the active set,
and stops tracking their effects and timers. The removed instances neither
complete nor fail, so they count towards no join. Instances that are suspended,
or scheduled but not yet handed `Activated`, are not touched. An instance of
that node that reacts later in the same superstep with `RemainActive` is active
again afterwards.

`Publish` appends an event to the execution's queue. Queued events are
delivered through routes, in the order they were published, once no activation
remains to run, and they reach instances as `External`.

`RequestTimer` asks for this instance to be handed `TimerElapsed` with the
given timer id after the given number of milliseconds. The engine keeps no
clock; the host does the waiting. A timer id belongs to the instance that uses
it, and asking again with an id that is still pending replaces the earlier
timer, whose firing is then ignored.

`Publish`, `Deactivate` and `RequestTimer` are applied whatever the disposition.

-}
type Control nodeId event
    = Activate nodeId
    | Spawn nodeId Json.Encode.Value
    | EndBranch
    | Deactivate nodeId
    | Publish event
    | RequestTimer TimerId Int


{-| How an instance's handling of one event ends: whether the instance stays
active, and if not, how it stops being active. A suspended instance is not
active, but it can be resumed.

Every disposition but `RemainActive` takes the instance out of the active set
and stops tracking the effects and timers it owns.

The five differ in what they move forward. Only `CompleteActivation` follows
the node's control edges. Joins count both completion and failure, and they
count them per _fan-out group_: a reaction that schedules two or more instances
opens a new group, and each join keeps a separate _barrier_ for each group. For
each join the node is a source of, `CompleteActivation` credits a success, and
a `FailActivation` that is not retried credits a failure, only to that join's
barrier in the instance's own group. A barrier that has already resolved, by
firing, scheduling its failure handler or failing, takes no more credits, and
the success or failure is dropped. Any `Activate` or
`Spawn` in the same reaction is scheduled under `RemainActive`,
`BecomeInactive` and `CompleteActivation`, except that `EndBranch` stops it
under `CompleteActivation`, and is discarded under `SuspendActivation` and
`FailActivation`.

`RemainActive` keeps the instance in the active set, where it can receive
routed events, effect results and timer firings. An instance that stays active
never counts towards a join, however long it lives.

`BecomeInactive` removes the instance without completing it. No control edge is
followed and no join is credited, so a join that is waiting on this instance
will never be satisfied by it.

`CompleteActivation` evaluates the node's control edges against the state this
superstep commits, schedules their targets, and credits a success to each join
the node is a source of, in that join's barrier for the instance's own group,
unless that barrier has already resolved.

`SuspendActivation` records the interrupt it carries. The instance then
receives nothing until the interrupt is resumed, when it is handed `Resumed`
with the same attempt and input it had before.

`FailActivation` hands the failure to the node's retry policy. If the policy
allows a retry, the same instance is handed `Activated` again in the next
superstep, with its attempt one higher. If not, and the node is the source of
no join, the whole execution fails, and the failure's reason is included in the
message its failed status carries. If the node is the source of a join, the
failure is recorded against that join's barrier in the instance's own group,
and the join's failure policy decides what follows: the join may fail the run,
schedule the failure handler the policy names, or still fire its destination.
If that barrier has already resolved, the failure is dropped.

-}
type Disposition
    = RemainActive
    | BecomeInactive
    | CompleteActivation
    | SuspendActivation Interrupt
    | FailActivation NodeFailure



-- REACTION BUILDERS ----------------------------------------------------------


{-| The reaction that asks for nothing and leaves the instance active. Every
other reaction in this module is built from it, and a handler can build its own
from it with record update syntax.
-}
reaction : NodeReaction nodeId update event effect
reaction =
    { updates = [], effects = [], control = [], disposition = RemainActive }


{-| Returns a reaction that writes `updates` and leaves the instance active.
-}
continue : List update -> NodeReaction nodeId update event effect
continue updates =
    { reaction | updates = updates }


{-| Returns a reaction that writes `updates`, asks for `effects`, and leaves the
instance active, so that each effect's result comes back to it as
`EffectCompleted`.
-}
request : List update -> List effect -> NodeReaction nodeId update event effect
request updates effects =
    { reaction | updates = updates, effects = effects }


{-| Returns a reaction that writes `updates` and completes the instance, so that
the node's control edges are followed and a success is credited to each join
the node is a source of, in that join's barrier for the instance's own group,
unless that barrier has already resolved.
-}
complete : List update -> NodeReaction nodeId update event effect
complete updates =
    { reaction | updates = updates, disposition = CompleteActivation }


{-| Returns a reaction that writes `updates`, applies the `control` actions, and
completes the instance.

Any `Activate` or `Spawn` in `control` is scheduled alongside the targets of
the node's control edges, unless `control` also holds `EndBranch`, which
schedules neither.

-}
completeWith : List update -> List (Control nodeId event) -> NodeReaction nodeId update event effect
completeWith updates control =
    { reaction | updates = updates, control = control, disposition = CompleteActivation }


{-| Returns a reaction that writes `updates` and suspends the instance on
`interrupt`. The instance receives nothing more until the interrupt is resumed,
when it is handed `Resumed`.
-}
suspend : List update -> Interrupt -> NodeReaction nodeId update event effect
suspend updates interrupt =
    { reaction | updates = updates, disposition = SuspendActivation interrupt }


{-| Returns a reaction that writes nothing and fails the instance with
`nodeFailure`, which the node's retry policy then judges.
-}
failWith : NodeFailure -> NodeReaction nodeId update event effect
failWith nodeFailure =
    { reaction | disposition = FailActivation nodeFailure }


{-| The reaction for an event a handler has no use for. It is the same value as
`reaction`: it asks for nothing and leaves the instance active. An instance
that ignores `Activated` therefore stays active, waiting for events, rather than
finishing.
-}
ignore : NodeReaction nodeId update event effect
ignore =
    reaction


{-| Returns `r` with the `control` actions appended after those it already has.
Control actions are applied in list order, so these are applied last.
-}
withControl : List (Control nodeId event) -> NodeReaction nodeId update event effect -> NodeReaction nodeId update event effect
withControl control r =
    { r | control = r.control ++ control }


{-| Returns `r` with its disposition replaced by `RemainActive`, whatever it was,
so a reaction built by `complete`, `suspend` or `failWith` leaves the instance
active instead. The updates, effects and control actions are kept.
-}
andRemainActive : NodeReaction nodeId update event effect -> NodeReaction nodeId update event effect
andRemainActive r =
    { r | disposition = RemainActive }



-- INTERRUPTS -----------------------------------------------------------------


{-| A request, made by a suspending instance, for something outside the
execution to supply a value before the instance continues, such as a person
approving a draft.

The engine stores the interrupt with the execution and reads none of its fields.
`kind` and `payload` are there for whoever decides how to resume it, and
`resumableBy` says who may, which the engine does not check.

-}
type alias Interrupt =
    { kind : String
    , payload : Json.Encode.Value
    , resumableBy : ResumePolicy
    }


{-| Who an interrupt says may resume it: anyone, the principal it names, or
anyone holding the role it names.

This is advice for the host and nothing more. The engine never checks it and
accepts a resumption from any caller.

-}
type ResumePolicy
    = AnyCaller
    | Principal String
    | Role String



-- FAILURES -------------------------------------------------------------------


{-| Why an activation failed: a class, which decides whether a retry is allowed,
and a reason for people to read.

A value is made with `failure` and read with `failureClass` and
`failureReason`. When a failure of a node that is the source of no join ends
the execution, its reason is included in the message the execution's failed
status carries.

-}
type NodeFailure
    = NodeFailure FailureClass String


{-| The kind of a node failure, which a retry policy uses to decide whether to
try again.

The engine never chooses a class itself; every class is chosen by the node that
fails. Nothing in the engine gives any class a meaning of its own; the engine
reads the class only to pass it to the node's `retryWhen`. `retryTransient` retries
`Transient`, `Timeout` and `RateLimited`, and not `Permanent` or
`CancelledFailure`. What each class means is therefore a convention between the
node and its retry policy, and the compiler enforces none of it.

`Transient` is a failure that may not happen again if the same work is tried
again, such as a dropped connection.

`Permanent` is a failure that trying again would only repeat, such as input the
work can never accept.

`Timeout` is work that did not finish within the time the node allowed it.

`RateLimited` is work refused because too much was asked of the same service
too quickly, which a later attempt, ideally after a backoff, may get past.

`CancelledFailure` is work that was abandoned rather than work that went wrong.
The engine never produces it: cancelling an execution gives it the status
`Cancelled` and fails no instance with this class, so a node that uses it
decides for itself what counts as a cancellation.

-}
type FailureClass
    = Transient
    | Permanent
    | Timeout
    | RateLimited
    | CancelledFailure


{-| Builds a failure from its class and a reason for people to read.
-}
failure : FailureClass -> String -> NodeFailure
failure =
    NodeFailure


{-| Returns the class a failure was built with.
-}
failureClass : NodeFailure -> FailureClass
failureClass (NodeFailure c _) =
    c


{-| Returns the reason a failure was built with.
-}
failureReason : NodeFailure -> String
failureReason (NodeFailure _ r) =
    r



-- RETRY POLICIES -------------------------------------------------------------


{-| A node's rule for running a failed instance again.

A failed instance is retried when `retryWhen` returns `True` for the failure's
class and the instance's attempt is less than `maxAttempts`. `maxAttempts`
therefore counts every attempt, the first included, and a value of 1 or less
means no retry at all.

A retry is immediate: the same instance is handed `Activated` again in the next
superstep, and the engine never reads `backoff`. The host may use it to delay
the effects the retried instance asks for. `Superstep.Driver` does so: every
effect carries an attempt number, and the driver holds back each effect whose
attempt number is 2 or more by the delay the backoff gives for that attempt. A
retried node that asks for no effects is not delayed at all.

An effect's attempt number is not always its instance's. An effect starts with
the attempt of the instance that requested it, but `Superstep.Driver.retry`
re-emits a pending effect with its attempt number one higher. That effect is
therefore held back by the backoff too, even when its node has never been
retried.

-}
type alias RetryPolicy =
    { maxAttempts : Int
    , backoff : Backoff
    , retryWhen : FailureClass -> Bool
    }


{-| How long a host should hold back the work of a retried attempt, in
milliseconds. The engine itself never waits.

`Immediate` asks for no delay.

`Fixed` asks for the same delay before every retry.

`Exponential` asks for `initial` before the second attempt, doubling with each
attempt after that and never exceeding `maximum`. `jitter` says whether the
host should replace that delay with a random one no longer than it.

-}
type Backoff
    = Immediate
    | Fixed Int
    | Exponential { initial : Int, maximum : Int, jitter : JitterPolicy }


{-| Whether an exponential backoff delay is used as it is or randomised.
`FullJitter` asks for a delay chosen at random between zero and the computed
delay, so that many retries failing together do not all retry together.
-}
type JitterPolicy
    = NoJitter
    | FullJitter


{-| The retry policy that never retries: one attempt, and no failure class
qualifies. It is the policy `node` gives every node.
-}
noRetry : RetryPolicy
noRetry =
    { maxAttempts = 1
    , backoff = Immediate
    , retryWhen = always False
    }


{-| Returns a policy that retries `Transient`, `Timeout` and `RateLimited`
failures, immediately and with no backoff, until the instance has made
`maxAttempts` attempts in total, the first included.
-}
retryTransient : Int -> RetryPolicy
retryTransient maxAttempts =
    { maxAttempts = maxAttempts
    , backoff = Immediate
    , retryWhen =
        \class ->
            case class of
                Transient ->
                    True

                Timeout ->
                    True

                RateLimited ->
                    True

                _ ->
                    False
    }

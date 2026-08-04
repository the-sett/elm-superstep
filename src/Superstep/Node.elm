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

{-| Nodes are **event reducers**, not one-shot tasks.

A node is a pure function from a delivered `RuntimeEvent` and a committed
state snapshot to a `NodeReaction`: partial state updates, requested effects,
scheduling `Control` actions, and a lifecycle `Disposition`. This supports
both transient computation (activate → request work → receive result →
complete) and long-lived computation (a connection manager or watchdog that
remains active indefinitely, reacting to routed events and timers) — neither
is more fundamental than the other, and the graph never knows *why* a node
exists (design `graph-general.md` §5, §19).

The one-shot workflow style of the earlier design is recovered as a library:
see `Superstep.Task`.

Design note: the design document sketches `Suspend`/`Fail` as `Control`
actions *and* a separate disposition. One activation has exactly one
lifecycle outcome per event, so here suspension and failure are dispositions;
`Control` carries only scheduling actions.

@docs Node, node, withRetry
@docs RuntimeEvent
@docs NodeContext
@docs NodeReaction, Control, Disposition
@docs reaction, continue, request, complete, completeWith, suspend, failWith, ignore
@docs withControl, andRemainActive


# Interrupts

@docs Interrupt, ResumePolicy


# Failures and retries

A `NodeFailure` carries a `FailureClass` that drives the node's `RetryPolicy`
— transient failures exist for any external work, so retry stays part of the
core node model, not a domain layer.

@docs NodeFailure, FailureClass, failure, failureClass, failureReason
@docs RetryPolicy, Backoff, JitterPolicy, noRetry, retryTransient

-}

import Superstep.Id exposing (EffectId, NodeInstanceId, Superstep, TimerId)
import Json.Decode
import Json.Encode


{-| A node: an identifier plus a pure event reducer, with an optional retry
policy consulted when an activation fails.
-}
type alias Node nodeId state update event effect =
    { id : nodeId
    , receive : RuntimeEvent event -> NodeContext nodeId state -> NodeReaction nodeId update event effect
    , retry : RetryPolicy
    }


{-| Build a node from its identifier and reducer. Defaults: no retries.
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


{-| Set the node's retry policy.
-}
withRetry : RetryPolicy -> Node nodeId state update event effect -> Node nodeId state update event effect
withRetry policy def =
    { def | retry = policy }


{-| What a node instance can be handed:

  - `Activated` — the instance was just scheduled (a start rule, a control
    edge, a join firing, a `Spawn`, or a retry);
  - `External event` — an external or `Publish`ed event delivered by a
    routing edge;
  - `EffectCompleted effectId event` — the correlated result of an effect
    this instance requested;
  - `TimerElapsed timerId` — a timer this instance requested has fired;
  - `Resumed value` — a human/host resume of this instance's interrupt.

-}
type RuntimeEvent event
    = Activated
    | External event
    | EffectCompleted EffectId event
    | TimerElapsed TimerId
    | Resumed Json.Decode.Value


{-| The read-only context handed to a reducer: the committed state snapshot,
the instance's identity/lineage, the current superstep, the attempt number,
and the `Spawn` input payload if any.
-}
type alias NodeContext nodeId state =
    { nodeId : nodeId
    , instanceId : NodeInstanceId nodeId
    , state : state
    , superstep : Superstep
    , attempt : Int
    , input : Maybe Json.Decode.Value
    }


{-| What a reducer returns: partial state `updates` (combined per channel and
committed atomically with the rest of the superstep), requested `effects`
(opaque values the host interprets), scheduling `control` actions, and the
instance's lifecycle `disposition`.

Effects requested together with `CompleteActivation` are fire-and-forget:
their results arrive as stale events (nobody is waiting).

-}
type alias NodeReaction nodeId update event effect =
    { updates : List update
    , effects : List effect
    , control : List (Control nodeId event)
    , disposition : Disposition
    }


{-| Scheduling actions a reducer may request:

  - `Activate n` — schedule a fresh activation of `n` (dynamic `goto`);
  - `Spawn n payload` — schedule an activation of `n` carrying a JSON input
    (dynamic fan-out / map-reduce);
  - `EndBranch` — on completion, end this branch: suppress edge routing and
    any `Activate`/`Spawn` in the same reaction (the old `Stop`);
  - `Deactivate n` — remove all active instances of `n` (cancelling their
    pending effects and timers);
  - `Publish event` — append an internal event to the execution's queue, to
    be delivered through the routing edges;
  - `RequestTimer id delayMs` — ask the host to fire `TimerElapsed id` at
    this instance after (at least) `delayMs`.

-}
type Control nodeId event
    = Activate nodeId
    | Spawn nodeId Json.Encode.Value
    | EndBranch
    | Deactivate nodeId
    | Publish event
    | RequestTimer TimerId Int


{-| The instance's lifecycle outcome for this event:

  - `RemainActive` — keep the instance active (it may be awaiting effect
    results, timers, or simply listening for routed events);
  - `BecomeInactive` — remove the instance *without* completing: no edge
    routing, no join contribution; pending effects and timers are cancelled;
  - `CompleteActivation` — the activation completed: outgoing control edges
    are evaluated, join barriers are credited, remaining awaited work is
    cancelled;
  - `SuspendActivation i` — suspend on a human-in-the-loop interrupt; the
    instance resumes via `Resumed`;
  - `FailActivation f` — the activation failed; the node's `RetryPolicy` and
    any join failure policies decide what happens next.

A `RemainActive` instance never satisfies a join barrier — only completion
does.

-}
type Disposition
    = RemainActive
    | BecomeInactive
    | CompleteActivation
    | SuspendActivation Interrupt
    | FailActivation NodeFailure



-- REACTION BUILDERS ----------------------------------------------------------


{-| The empty reaction: no updates, no effects, no control, `RemainActive`.
Build richer reactions with record update or the helpers below.
-}
reaction : NodeReaction nodeId update event effect
reaction =
    { updates = [], effects = [], control = [], disposition = RemainActive }


{-| Commit writes and remain active.
-}
continue : List update -> NodeReaction nodeId update event effect
continue updates =
    { reaction | updates = updates }


{-| Commit writes, request effects, and remain active awaiting their results.
-}
request : List update -> List effect -> NodeReaction nodeId update event effect
request updates effects =
    { reaction | updates = updates, effects = effects }


{-| Commit writes and complete the activation (edges route, joins are
credited).
-}
complete : List update -> NodeReaction nodeId update event effect
complete updates =
    { reaction | updates = updates, disposition = CompleteActivation }


{-| Complete with explicit scheduling actions (`Activate`/`Spawn`/…) in
addition to edge routing.
-}
completeWith : List update -> List (Control nodeId event) -> NodeReaction nodeId update event effect
completeWith updates control =
    { reaction | updates = updates, control = control, disposition = CompleteActivation }


{-| Commit writes and suspend on an interrupt.
-}
suspend : List update -> Interrupt -> NodeReaction nodeId update event effect
suspend updates interrupt =
    { reaction | updates = updates, disposition = SuspendActivation interrupt }


{-| Fail the activation.
-}
failWith : NodeFailure -> NodeReaction nodeId update event effect
failWith nodeFailure =
    { reaction | disposition = FailActivation nodeFailure }


{-| Explicitly do nothing (an ignored event): alias of `reaction`.
-}
ignore : NodeReaction nodeId update event effect
ignore =
    reaction


{-| Add control actions to a reaction.
-}
withControl : List (Control nodeId event) -> NodeReaction nodeId update event effect -> NodeReaction nodeId update event effect
withControl control r =
    { r | control = r.control ++ control }


{-| Force the disposition back to `RemainActive` (e.g. a `complete`-shaped
helper reused by a long-lived node).
-}
andRemainActive : NodeReaction nodeId update event effect -> NodeReaction nodeId update event effect
andRemainActive r =
    { r | disposition = RemainActive }



-- INTERRUPTS -----------------------------------------------------------------


{-| An interrupt suspends an activation and exposes a JSON payload to the
caller (e.g. a draft awaiting human approval).
-}
type alias Interrupt =
    { kind : String
    , payload : Json.Encode.Value
    , resumableBy : ResumePolicy
    }


{-| Who is permitted to resume an interrupt: any caller, a named principal,
or a role. (Advisory metadata for the host; the engine does not authenticate.)
-}
type ResumePolicy
    = AnyCaller
    | Principal String
    | Role String



-- FAILURES -------------------------------------------------------------------


{-| A failure raised by an activation. The `class` drives the retry policy.
-}
type NodeFailure
    = NodeFailure FailureClass String


{-| The class of a node failure. This drives whether the retry policy fires.
-}
type FailureClass
    = Transient
    | Permanent
    | Timeout
    | RateLimited
    | CancelledFailure


{-| Construct a `NodeFailure` from its class and human-readable reason.
-}
failure : FailureClass -> String -> NodeFailure
failure =
    NodeFailure


{-| The class of a failure.
-}
failureClass : NodeFailure -> FailureClass
failureClass (NodeFailure c _) =
    c


{-| The human-readable reason of a failure.
-}
failureReason : NodeFailure -> String
failureReason (NodeFailure _ r) =
    r



-- RETRY POLICIES -------------------------------------------------------------


{-| Durations are milliseconds. The runtime never reads a clock; backoff
delays are realised by the host (see `Superstep.Driver`).
-}
type alias RetryPolicy =
    { maxAttempts : Int
    , backoff : Backoff
    , retryWhen : FailureClass -> Bool
    }


{-| How long to wait between retry attempts: immediately, a fixed number of
milliseconds, or exponential growth (with optional jitter) bounded by a
maximum.
-}
type Backoff
    = Immediate
    | Fixed Int
    | Exponential { initial : Int, maximum : Int, jitter : JitterPolicy }


{-| Whether to add randomised jitter to exponential backoff.
-}
type JitterPolicy
    = NoJitter
    | FullJitter


{-| No retries — one attempt only.
-}
noRetry : RetryPolicy
noRetry =
    { maxAttempts = 1
    , backoff = Immediate
    , retryWhen = always False
    }


{-| Retry transient/timeout/rate-limit failures a bounded number of times.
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

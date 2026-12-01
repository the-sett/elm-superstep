module Superstep.Persistence exposing
    ( Codec, Codecs
    , encodeExecution, executionDecoder
    , encodeInput, inputDecoder, replay
    , PersistenceCommand(..), PersistedEffectRequest, CommitError(..)
    )

{-| A run of a graph can be stopped, written to storage and picked up again
later, and this module is the JSON form a run is written in.

The engine keeps a run's functions apart from its data. A compiled graph holds
every function: the node handlers, edge predicates, channel combiners and the
node-key function. An `Execution` holds all of a run's data that changes. The
engine puts no functions in it, so it can be written down in full as long as
the application's own types can. Given a codec for each of the application's
own types, `encodeExecution` and `executionDecoder` turn an execution into JSON
and back without losing anything.

A run advances in _supersteps_. A superstep is one batch of node reactions
committed together, and each one moves the run's superstep counter on by one,
from zero before the first. At the end of each superstep the run reaches a
_checkpoint_: a point from which it can be stored and resumed. The execution
keeps a history of these, adding one checkpoint id, `<execution id>:cp<n>` for
superstep `n`, each time a superstep completes.

The graph itself is never stored. A decoded execution is only meaningful
together with the compiled graph that produced it, and nothing in this module
checks that the two match. `Superstep.Runtime.resume` compares their graph
version numbers, and that is the only check made up front. An instance or
activation of a node that the graph does not contain is caught only when
`Superstep.Runtime.reduce` reaches it, as `UnknownNode`.

The engine is also deterministic. It reads no clock, uses no randomness and
performs no I/O, so the same compiled graph, execution id and initial state, fed
the same inputs in the same order, always produce the same execution. That
gives a second way to keep a run. An _input log_ is the list of runtime inputs a
run was fed, in order: external events, effect results, timer firings,
resumptions, retry requests and cancellation. `encodeInput` and `inputDecoder`
write and read one entry of a log, and `replay` rebuilds the execution from the
whole of one. A node handler usually writes an effect's result into the
application state, but the execution does not keep the result itself once it
has been delivered, so only the input log holds the results in a form that
`replay` can feed back in. Nothing in this package records an input log; an
application that wants one keeps it itself.


# Codecs

@docs Codec, Codecs


# Executions

@docs encodeExecution, executionDecoder


# Input logs

@docs encodeInput, inputDecoder, replay


# Storage protocol

These types describe requests to a storage layer and the ways a commit can
fail. Nothing in this package constructs or interprets them.

@docs PersistenceCommand, PersistedEffectRequest, CommitError

-}

import Dict
import Superstep
import Superstep.Edge exposing (JoinFailurePolicy(..), JoinPolicy(..))
import Superstep.Id as Id
    exposing
        ( ActivationId(..)
        , BranchId(..)
        , CheckpointId(..)
        , EffectId(..)
        , ExecutionId(..)
        , GraphVersion(..)
        , InterruptId(..)
        , Superstep(..)
        , TimerId(..)
        )
import Superstep.Node exposing (Interrupt, ResumePolicy(..))
import Superstep.Runtime as Runtime
    exposing
        ( Activation
        , Barrier
        , BarrierMode(..)
        , Execution
        , ExecutionStatus(..)
        , InterruptState
        , NodeRuntime
        , PendingEffect
        , PendingEffectStatus(..)
        , PendingTimer
        , RuntimeInput(..)
        )
import Json.Decode as D exposing (Decoder)
import Json.Encode as E exposing (Value)
import Set


{-| A way to write values of one application type as JSON and read them back.

`decode` must accept whatever `encode` produces and return an equal value. The
types cannot say so, and a codec that breaks this rule makes any execution or
input log holding a value it mishandles fail to round-trip.

-}
type alias Codec a =
    { encode : a -> Value
    , decode : Decoder a
    }


{-| The codecs for every application type that can appear in an execution or an
input log.

`event` is needed because events sit in the event queue and in the input log.
There is no codec for the graph's `update` type, because updates are applied to
state as soon as they are committed and never appear in an execution.

-}
type alias Codecs nodeId state event effect =
    { nodeId : Codec nodeId
    , state : Codec state
    , event : Codec event
    , effect : Codec effect
    }



-- STORAGE PROTOCOL ------------------------------------------------------------


{-| One effect, in the form a storage layer would keep it in an _outbox_: a
store of effects written together with a checkpoint, so that the record of an
effect and the checkpoint that requested it are saved or lost together.

`payload` is the effect already encoded as JSON. `idempotencyKey` is the key a
dispatcher would use to recognise a second delivery of the same effect. The
engine gives every pending effect an idempotency key equal to its effect id.
Nothing in this package builds one of these or writes an outbox.

-}
type alias PersistedEffectRequest =
    { effectId : String
    , idempotencyKey : String
    , payload : Value
    }


{-| A request to a storage layer: write one checkpoint, or read something back.

`Commit` asks for a checkpoint to be written, together with the effects in
`outbox`. Nothing in the package produces the `checkpoint` value, so the package
does not fix what goes there. It gives `events` no meaning either: nothing
builds or reads a `Commit`, so what that list holds is up to whoever writes and
stores commits. `expectedParent` is the checkpoint the writer believes is the
latest one stored, or `Nothing` if it believes none is, which is what lets a
store refuse a write made on top of a stale read.

`LoadExecution` asks for an execution's latest state, `LoadCheckpoint` for one
particular checkpoint, and `ListHistory` for the checkpoint ids an execution
has.

Nothing in this package constructs a `PersistenceCommand` or carries one out.
What a store does with each request is up to whoever implements it.

-}
type PersistenceCommand
    = Commit
        { expectedParent : Maybe CheckpointId
        , checkpoint : Value
        , events : List Value
        , outbox : List PersistedEffectRequest
        }
    | LoadExecution ExecutionId
    | LoadCheckpoint CheckpointId
    | ListHistory ExecutionId


{-| The reason a `Commit` request failed.

`ParentMismatch` means the latest stored checkpoint, `actual`, was not the one
the writer named as `expected`, which is what happens when something else wrote
in between. `SerializationFailed` carries a description of what could not be
written. `StorageUnavailable` means the store could not be reached.

Nothing in this package produces a `CommitError`.

-}
type CommitError
    = ParentMismatch { expected : Maybe CheckpointId, actual : Maybe CheckpointId }
    | SerializationFailed String
    | StorageUnavailable



-- EVENT REPLAY ----------------------------------------------------------------


{-| Returns the execution reached by starting a fresh run of `graph` with the
given execution id and initial state, and then reducing each of `inputs` in
order.

Given the same graph, execution id and initial state as the original run, and
that run's complete input log, the result is equal to the execution the original
run reached, down to its ids and scheduler state. This holds only for a log of
inputs that `Superstep.Runtime.reduce` accepted. An input it rejected with a
`RuntimeError` left the original run where it was, but makes `replay` return
`Err`. Nothing is performed along the way: the effects and timers each step asks
for are discarded, and effect results come from the `ExternalResult` entries in
the log. The first step that fails stops the replay and its error is returned.

-}
replay :
    Superstep.CompiledGraph nodeId state update event effect
    -> ExecutionId
    -> state
    -> List (RuntimeInput event)
    -> Result Runtime.RuntimeError (Execution nodeId state event effect)
replay graph execId initial inputs =
    Runtime.start graph execId initial
        |> Result.andThen
            (\r0 ->
                List.foldl
                    (\input acc ->
                        acc
                            |> Result.andThen
                                (\exec ->
                                    Runtime.reduce graph input exec
                                        |> Result.map .execution
                                )
                    )
                    (Ok r0.execution)
                    inputs
            )


{-| Encodes one runtime input as an entry of an input log. `inputDecoder` reads
it back.
-}
encodeInput : Codecs nodeId state event effect -> RuntimeInput event -> Value
encodeInput codecs input =
    case input of
        ExternalResult payload ->
            E.object
                [ ( "tag", E.string "effectResult" )
                , ( "effectId", E.string (Id.effectIdToString payload.effectId) )
                , ( "event", codecs.event.encode payload.event )
                ]

        ExternalEvent event ->
            E.object
                [ ( "tag", E.string "event" )
                , ( "event", codecs.event.encode event )
                ]

        TimerFired token ->
            E.object [ ( "tag", E.string "timerFired" ), ( "token", E.string token ) ]

        ResumeInterrupt interruptId value ->
            E.object
                [ ( "tag", E.string "resume" )
                , ( "interruptId", E.string (Id.interruptIdToString interruptId) )
                , ( "value", value )
                ]

        RetryEffect effectId ->
            E.object
                [ ( "tag", E.string "retryEffect" )
                , ( "effectId", E.string (Id.effectIdToString effectId) )
                ]

        CancelExecution ->
            E.object [ ( "tag", E.string "cancel" ) ]


{-| Produces a decoder for one entry of an input log, as `encodeInput` writes it.
An entry of a kind it does not recognise fails to decode.
-}
inputDecoder : Codecs nodeId state event effect -> Decoder (RuntimeInput event)
inputDecoder codecs =
    D.field "tag" D.string
        |> D.andThen
            (\tag ->
                case tag of
                    "effectResult" ->
                        D.map2 (\eid ev -> ExternalResult { effectId = EffectId eid, event = ev })
                            (D.field "effectId" D.string)
                            (D.field "event" codecs.event.decode)

                    "event" ->
                        D.map ExternalEvent (D.field "event" codecs.event.decode)

                    "timerFired" ->
                        D.map TimerFired (D.field "token" D.string)

                    "resume" ->
                        D.map2 (\iid v -> ResumeInterrupt (InterruptId iid) v)
                            (D.field "interruptId" D.string)
                            (D.field "value" D.value)

                    "retryEffect" ->
                        D.map (\eid -> RetryEffect (EffectId eid)) (D.field "effectId" D.string)

                    "cancel" ->
                        D.succeed CancelExecution

                    other ->
                        D.fail ("unknown input tag: " ++ other)
            )



-- ENCODE ----------------------------------------------------------------------


{-| Encodes the whole of an execution, application state and scheduler state, as
JSON that `executionDecoder` can read back.

Every dictionary and set in the scheduler is written in key order, so the
encoding depends only on what an execution contains and not on the order it was
built in. Two executions can therefore be compared by comparing their
encodings.

-}
encodeExecution :
    Codecs nodeId state event effect
    -> Execution nodeId state event effect
    -> Value
encodeExecution codecs exec =
    let
        s =
            exec.scheduler
    in
    E.object
        [ ( "executionId", E.string (Id.executionIdToString exec.executionId) )
        , ( "graphVersion", E.int (Id.graphVersionToInt exec.graphVersion) )
        , ( "applicationState", codecs.state.encode exec.applicationState )
        , ( "scheduler"
          , E.object
                [ ( "superstep", E.int (Id.superstepToInt s.superstep) )
                , ( "status", encodeStatus s.status )
                , ( "nextActivation", E.int s.nextActivation )
                , ( "runnable", E.list (encodeActivation codecs) s.runnable )
                , ( "queue", E.list codecs.event.encode s.queue )
                , ( "active", E.list (encodeNodeRuntime codecs) (Dict.values s.active) )
                , ( "pendingEffects", E.list (encodePending codecs) (Dict.values s.pendingEffects) )
                , ( "pendingTimers", E.list (encodeTimer codecs) (Dict.values s.pendingTimers) )
                , ( "barriers", E.list (encodeBarrier codecs) (Dict.values s.barriers) )
                , ( "interrupts", E.list (encodeInterruptState codecs) (Dict.values s.interrupts) )
                , ( "completed", E.list E.string (Set.toList s.completed) )
                , ( "firedJoins", E.list E.string (Set.toList s.firedJoins) )
                , ( "history", E.list E.string (List.map Id.checkpointIdToString s.history) )
                ]
          )
        ]


{-| Encodes a node instance as its node id, activation number and branch.
-}
encodeInstance : Codecs nodeId state event effect -> Id.NodeInstanceId nodeId -> Value
encodeInstance codecs inst =
    E.object
        [ ( "nodeId", codecs.nodeId.encode inst.nodeId )
        , ( "activation", E.int (Id.activationIdToInt inst.activation) )
        , ( "branch", E.string (Id.branchIdToString inst.branch) )
        ]


{-| Encodes a scheduled activation that has not yet run.
-}
encodeActivation : Codecs nodeId state event effect -> Activation nodeId -> Value
encodeActivation codecs act =
    E.object
        [ ( "instance", encodeInstance codecs act.instanceId )
        , ( "input", encodeMaybeValue act.input )
        , ( "group", E.string act.group )
        , ( "attempt", E.int act.attempt )
        ]


{-| Encodes one entry of the active set: a live instance and the effect ids it
is awaiting.
-}
encodeNodeRuntime : Codecs nodeId state event effect -> NodeRuntime nodeId -> Value
encodeNodeRuntime codecs nr =
    E.object
        [ ( "instance", encodeInstance codecs nr.instance )
        , ( "group", E.string nr.group )
        , ( "awaiting", E.list E.string nr.awaiting )
        , ( "attempt", E.int nr.attempt )
        , ( "input", encodeMaybeValue nr.input )
        ]


{-| Encodes a pending effect, including its payload and dispatch status.
-}
encodePending : Codecs nodeId state event effect -> PendingEffect nodeId effect -> Value
encodePending codecs p =
    E.object
        [ ( "effectId", E.string (Id.effectIdToString p.effectId) )
        , ( "node", encodeInstance codecs p.node )
        , ( "requestedAt", E.int (Id.superstepToInt p.requestedAt) )
        , ( "attempt", E.int p.attempt )
        , ( "idempotencyKey", E.string p.idempotencyKey )
        , ( "payload", codecs.effect.encode p.payload )
        , ( "status", encodePendingStatus p.status )
        ]


{-| Encodes a pending timer, including the token that will identify its firing.
-}
encodeTimer : Codecs nodeId state event effect -> PendingTimer nodeId -> Value
encodeTimer codecs t =
    E.object
        [ ( "token", E.string t.token )
        , ( "timerId", E.string (Id.timerIdToString t.timerId) )
        , ( "owner", encodeInstance codecs t.owner )
        , ( "delayMs", E.int t.delayMs )
        , ( "requestedAt", E.int (Id.superstepToInt t.requestedAt) )
        ]


{-| Encodes a join barrier with its slots and the instances credited as completed
or failed.
-}
encodeBarrier : Codecs nodeId state event effect -> Barrier nodeId -> Value
encodeBarrier codecs b =
    E.object
        [ ( "barrierKey", E.string b.barrierKey )
        , ( "destination", codecs.nodeId.encode b.destination )
        , ( "group", E.string b.group )
        , ( "mode", encodeBarrierMode b.mode )
        , ( "region", E.list E.string (Set.toList b.region) )
        , ( "slots", E.dict identity (\insts -> E.list E.string (Set.toList insts)) b.slots )
        , ( "completed", E.list E.string (Set.toList b.completed) )
        , ( "failed", E.list E.string (Set.toList b.failed) )
        , ( "policy", encodeJoinPolicy b.policy )
        , ( "failurePolicy", encodeFailurePolicy codecs b.failurePolicy )
        ]


{-| Encodes an interrupt that is waiting to be resumed, together with the
suspended instance it belongs to.
-}
encodeInterruptState : Codecs nodeId state event effect -> InterruptState nodeId -> Value
encodeInterruptState codecs istate =
    E.object
        [ ( "interruptId", E.string (Id.interruptIdToString istate.interruptId) )
        , ( "instance", encodeInstance codecs istate.instance )
        , ( "group", E.string istate.group )
        , ( "interrupt", encodeInterrupt istate.interrupt )
        , ( "raisedAt", E.int (Id.superstepToInt istate.raisedAt) )
        , ( "attempt", E.int istate.attempt )
        , ( "input", encodeMaybeValue istate.input )
        ]


{-| Encodes what a suspended instance reported when it asked to be interrupted.
-}
encodeInterrupt : Interrupt -> Value
encodeInterrupt interrupt =
    E.object
        [ ( "kind", E.string interrupt.kind )
        , ( "payload", interrupt.payload )
        , ( "resumableBy", encodeResumePolicy interrupt.resumableBy )
        ]


{-| Encodes who an interrupt says may resume it.
-}
encodeResumePolicy : ResumePolicy -> Value
encodeResumePolicy policy =
    case policy of
        AnyCaller ->
            E.object [ ( "tag", E.string "any" ) ]

        Principal userId ->
            E.object [ ( "tag", E.string "principal" ), ( "user", E.string userId ) ]

        Role role ->
            E.object [ ( "tag", E.string "role" ), ( "role", E.string role ) ]


{-| Encodes an execution status as an object whose `tag` names the status.
-}
encodeStatus : ExecutionStatus -> Value
encodeStatus s =
    case s of
        Ready ->
            tagOnly "ready"

        RunningSuperstep ->
            tagOnly "running"

        WaitingForEffects ->
            tagOnly "waiting"

        Listening ->
            tagOnly "listening"

        Interrupted ->
            tagOnly "interrupted"

        Completed ->
            tagOnly "completed"

        Failed message ->
            E.object [ ( "tag", E.string "failed" ), ( "message", E.string message ) ]

        Cancelled ->
            tagOnly "cancelled"


{-| Encodes a pending effect's dispatch status as a bare string.
-}
encodePendingStatus : PendingEffectStatus -> Value
encodePendingStatus s =
    E.string
        (case s of
            NotDispatched ->
                "notDispatched"

            Dispatched ->
                "dispatched"

            ResultRecorded ->
                "resultRecorded"

            CancelRequested ->
                "cancelRequested"
        )


{-| Encodes a barrier mode as a bare string.
-}
encodeBarrierMode : BarrierMode -> Value
encodeBarrierMode mode =
    E.string
        (case mode of
            ByNode ->
                "byNode"

            ByInstance ->
                "byInstance"

            ByRegion ->
                "byRegion"
        )


{-| Encodes a join policy as an object whose `tag` names the policy.
-}
encodeJoinPolicy : JoinPolicy -> Value
encodeJoinPolicy policy =
    case policy of
        AllCompleted ->
            tagOnly "all"

        AnyCompleted ->
            tagOnly "any"

        AtLeast n ->
            E.object [ ( "tag", E.string "atLeast" ), ( "n", E.int n ) ]


{-| Encodes a join failure policy as an object whose `tag` names the policy.
-}
encodeFailurePolicy : Codecs nodeId state event effect -> JoinFailurePolicy nodeId -> Value
encodeFailurePolicy codecs policy =
    case policy of
        FailFast ->
            tagOnly "failFast"

        WaitForAllThenFail ->
            tagOnly "waitForAllThenFail"

        ContinueWithSuccesses ->
            tagOnly "continueWithSuccesses"

        RouteFailuresTo nodeId ->
            E.object [ ( "tag", E.string "routeFailuresTo" ), ( "to", codecs.nodeId.encode nodeId ) ]


{-| Returns an object whose only field is `tag`, set to `t`.
-}
tagOnly : String -> Value
tagOnly t =
    E.object [ ( "tag", E.string t ) ]


{-| Encodes an optional JSON value as a list of zero or one elements, so that a
`Just` holding JSON `null` stays distinct from `Nothing`.
-}
encodeMaybeValue : Maybe Value -> Value
encodeMaybeValue m =
    E.list identity (m |> Maybe.map List.singleton |> Maybe.withDefault [])



-- DECODE ----------------------------------------------------------------------


{-| Produces a decoder for an execution as `encodeExecution` writes it.

`nodeKey` is the node-key function, which turns a node id into a string, the
node key. The scheduler keys its active set by instance key,
`<node key>#<activation id>@<branch>`, which begins with the node key. It must
be the function the graph was compiled with, because the keys stored elsewhere
in the execution were made by that function and the two must agree. Nothing
checks this.

The decoder does not check the graph version either. Pass the result to
`Superstep.Runtime.resume` to have it compared with a compiled graph's.

A barrier with no `region` field decodes with an empty region. Only a barrier
over a region join reads its region, so this is harmless for the other kinds.
A region-join barrier decoded this way does not wait for live or scheduled
instances in its region, only for the instances registered in it.

-}
executionDecoder :
    Codecs nodeId state event effect
    -> (nodeId -> String)
    -> Decoder (Execution nodeId state event effect)
executionDecoder codecs nodeKey =
    D.map4
        (\execId version appState scheduler ->
            { executionId = ExecutionId execId
            , graphVersion = GraphVersion version
            , applicationState = appState
            , scheduler = scheduler
            }
        )
        (D.field "executionId" D.string)
        (D.field "graphVersion" D.int)
        (D.field "applicationState" codecs.state.decode)
        (D.field "scheduler" (schedulerDecoder codecs nodeKey))


{-| Produces a decoder for the scheduler state.

The encoding stores each keyed collection as a list of its records, and this
rebuilds the keys from the records. The active set is keyed by instance key,
which needs `nodeKey`; every other key is a string already stored in the record.

-}
schedulerDecoder :
    Codecs nodeId state event effect
    -> (nodeId -> String)
    -> Decoder (Runtime.SchedulerState nodeId event effect)
schedulerDecoder codecs nodeKey =
    D.succeed
        (\superstep st nextActivation runnable queue active pending timers barriers interrupts completed firedJoins hist ->
            { superstep = Superstep superstep
            , status = st
            , nextActivation = nextActivation
            , runnable = runnable
            , queue = queue
            , active =
                active
                    |> List.map (\nr -> ( Id.instanceKey nodeKey nr.instance, nr ))
                    |> Dict.fromList
            , pendingEffects =
                pending
                    |> List.map (\p -> ( Id.effectIdToString p.effectId, p ))
                    |> Dict.fromList
            , pendingTimers =
                timers
                    |> List.map (\t -> ( t.token, t ))
                    |> Dict.fromList
            , barriers =
                barriers
                    |> List.map (\b -> ( b.barrierKey, b ))
                    |> Dict.fromList
            , interrupts =
                interrupts
                    |> List.map (\i -> ( Id.interruptIdToString i.interruptId, i ))
                    |> Dict.fromList
            , completed = Set.fromList completed
            , firedJoins = Set.fromList firedJoins
            , history = List.map CheckpointId hist
            }
        )
        |> andMap (D.field "superstep" D.int)
        |> andMap (D.field "status" statusDecoder)
        |> andMap (D.field "nextActivation" D.int)
        |> andMap (D.field "runnable" (D.list (activationDecoder codecs)))
        |> andMap (D.field "queue" (D.list codecs.event.decode))
        |> andMap (D.field "active" (D.list (nodeRuntimeDecoder codecs)))
        |> andMap (D.field "pendingEffects" (D.list (pendingDecoder codecs)))
        |> andMap (D.field "pendingTimers" (D.list (timerDecoder codecs)))
        |> andMap (D.field "barriers" (D.list (barrierDecoder codecs)))
        |> andMap (D.field "interrupts" (D.list (interruptStateDecoder codecs)))
        |> andMap (D.field "completed" (D.list D.string))
        |> andMap (D.field "firedJoins" (D.list D.string))
        |> andMap (D.field "history" (D.list D.string))


{-| Produces a decoder for a node instance, as `encodeInstance` writes it.
-}
instanceDecoder : Codecs nodeId state event effect -> Decoder (Id.NodeInstanceId nodeId)
instanceDecoder codecs =
    D.map3 (\n a b -> { nodeId = n, activation = ActivationId a, branch = BranchId b })
        (D.field "nodeId" codecs.nodeId.decode)
        (D.field "activation" D.int)
        (D.field "branch" D.string)


{-| Produces a decoder for a scheduled activation, as `encodeActivation` writes it.
-}
activationDecoder : Codecs nodeId state event effect -> Decoder (Activation nodeId)
activationDecoder codecs =
    D.map4 (\i input group attempt -> { instanceId = i, input = input, group = group, attempt = attempt })
        (D.field "instance" (instanceDecoder codecs))
        (D.field "input" maybeValueDecoder)
        (D.field "group" D.string)
        (D.field "attempt" D.int)


{-| Produces a decoder for one entry of the active set, as `encodeNodeRuntime`
writes it.
-}
nodeRuntimeDecoder : Codecs nodeId state event effect -> Decoder (NodeRuntime nodeId)
nodeRuntimeDecoder codecs =
    D.map5 (\i group awaiting attempt input -> { instance = i, group = group, awaiting = awaiting, attempt = attempt, input = input })
        (D.field "instance" (instanceDecoder codecs))
        (D.field "group" D.string)
        (D.field "awaiting" (D.list D.string))
        (D.field "attempt" D.int)
        (D.field "input" maybeValueDecoder)


{-| Produces a decoder for a pending effect, as `encodePending` writes it.
-}
pendingDecoder : Codecs nodeId state event effect -> Decoder (PendingEffect nodeId effect)
pendingDecoder codecs =
    D.succeed
        (\effectId node requestedAt attempt idem payload st ->
            { effectId = EffectId effectId
            , node = node
            , requestedAt = Superstep requestedAt
            , attempt = attempt
            , idempotencyKey = idem
            , payload = payload
            , status = st
            }
        )
        |> andMap (D.field "effectId" D.string)
        |> andMap (D.field "node" (instanceDecoder codecs))
        |> andMap (D.field "requestedAt" D.int)
        |> andMap (D.field "attempt" D.int)
        |> andMap (D.field "idempotencyKey" D.string)
        |> andMap (D.field "payload" codecs.effect.decode)
        |> andMap (D.field "status" pendingStatusDecoder)


{-| Produces a decoder for a pending timer, as `encodeTimer` writes it.
-}
timerDecoder : Codecs nodeId state event effect -> Decoder (PendingTimer nodeId)
timerDecoder codecs =
    D.map5
        (\token timerId owner delayMs requestedAt ->
            { token = token
            , timerId = TimerId timerId
            , owner = owner
            , delayMs = delayMs
            , requestedAt = Superstep requestedAt
            }
        )
        (D.field "token" D.string)
        (D.field "timerId" D.string)
        (D.field "owner" (instanceDecoder codecs))
        (D.field "delayMs" D.int)
        (D.field "requestedAt" D.int)


{-| Produces a decoder for a join barrier, as `encodeBarrier` writes it. A missing
`region` field is read as an empty region.
-}
barrierDecoder : Codecs nodeId state event effect -> Decoder (Barrier nodeId)
barrierDecoder codecs =
    D.succeed
        (\bkey dest group mode region slots completed failed policy failurePolicy ->
            { barrierKey = bkey
            , destination = dest
            , group = group
            , mode = mode
            , region = Set.fromList region
            , slots = slots
            , completed = Set.fromList completed
            , failed = Set.fromList failed
            , policy = policy
            , failurePolicy = failurePolicy
            }
        )
        |> andMap (D.field "barrierKey" D.string)
        |> andMap (D.field "destination" codecs.nodeId.decode)
        |> andMap (D.field "group" D.string)
        |> andMap (D.field "mode" barrierModeDecoder)
        -- Only ByRegion barriers ever read it.
        |> andMap (D.oneOf [ D.field "region" (D.list D.string), D.succeed [] ])
        |> andMap (D.field "slots" (D.dict (D.list D.string |> D.map Set.fromList)))
        |> andMap (D.field "completed" (D.list D.string))
        |> andMap (D.field "failed" (D.list D.string))
        |> andMap (D.field "policy" joinPolicyDecoder)
        |> andMap (D.field "failurePolicy" (failurePolicyDecoder codecs))


{-| Produces a decoder for a waiting interrupt, as `encodeInterruptState` writes it.
-}
interruptStateDecoder : Codecs nodeId state event effect -> Decoder (InterruptState nodeId)
interruptStateDecoder codecs =
    D.succeed
        (\iid instance group interrupt raisedAt attempt input ->
            { interruptId = InterruptId iid
            , instance = instance
            , group = group
            , interrupt = interrupt
            , raisedAt = Superstep raisedAt
            , attempt = attempt
            , input = input
            }
        )
        |> andMap (D.field "interruptId" D.string)
        |> andMap (D.field "instance" (instanceDecoder codecs))
        |> andMap (D.field "group" D.string)
        |> andMap (D.field "interrupt" interruptDecoder)
        |> andMap (D.field "raisedAt" D.int)
        |> andMap (D.field "attempt" D.int)
        |> andMap (D.field "input" maybeValueDecoder)


{-| A decoder for what a suspended instance reported, as `encodeInterrupt` writes it.
-}
interruptDecoder : Decoder Interrupt
interruptDecoder =
    D.map3 (\kind payload resumableBy -> { kind = kind, payload = payload, resumableBy = resumableBy })
        (D.field "kind" D.string)
        (D.field "payload" D.value)
        (D.field "resumableBy" resumePolicyDecoder)


{-| A decoder for who may resume an interrupt, as `encodeResumePolicy` writes it.
-}
resumePolicyDecoder : Decoder ResumePolicy
resumePolicyDecoder =
    D.field "tag" D.string
        |> D.andThen
            (\tag ->
                case tag of
                    "any" ->
                        D.succeed AnyCaller

                    "principal" ->
                        D.map Principal (D.field "user" D.string)

                    "role" ->
                        D.map Role (D.field "role" D.string)

                    other ->
                        D.fail ("unknown resume policy: " ++ other)
            )


{-| A decoder for an execution status, as `encodeStatus` writes it.
-}
statusDecoder : Decoder ExecutionStatus
statusDecoder =
    D.field "tag" D.string
        |> D.andThen
            (\tag ->
                case tag of
                    "ready" ->
                        D.succeed Ready

                    "running" ->
                        D.succeed RunningSuperstep

                    "waiting" ->
                        D.succeed WaitingForEffects

                    "listening" ->
                        D.succeed Listening

                    "interrupted" ->
                        D.succeed Interrupted

                    "completed" ->
                        D.succeed Completed

                    "failed" ->
                        D.map Failed (D.field "message" D.string)

                    "cancelled" ->
                        D.succeed Cancelled

                    other ->
                        D.fail ("unknown status: " ++ other)
            )


{-| A decoder for a pending effect's dispatch status, as `encodePendingStatus`
writes it.
-}
pendingStatusDecoder : Decoder PendingEffectStatus
pendingStatusDecoder =
    D.string
        |> D.andThen
            (\s ->
                case s of
                    "notDispatched" ->
                        D.succeed NotDispatched

                    "dispatched" ->
                        D.succeed Dispatched

                    "resultRecorded" ->
                        D.succeed ResultRecorded

                    "cancelRequested" ->
                        D.succeed CancelRequested

                    other ->
                        D.fail ("unknown pending status: " ++ other)
            )


{-| A decoder for a barrier mode, as `encodeBarrierMode` writes it.
-}
barrierModeDecoder : Decoder BarrierMode
barrierModeDecoder =
    D.string
        |> D.andThen
            (\s ->
                case s of
                    "byNode" ->
                        D.succeed ByNode

                    "byInstance" ->
                        D.succeed ByInstance

                    "byRegion" ->
                        D.succeed ByRegion

                    other ->
                        D.fail ("unknown barrier mode: " ++ other)
            )


{-| A decoder for a join policy, as `encodeJoinPolicy` writes it.
-}
joinPolicyDecoder : Decoder JoinPolicy
joinPolicyDecoder =
    D.field "tag" D.string
        |> D.andThen
            (\tag ->
                case tag of
                    "all" ->
                        D.succeed AllCompleted

                    "any" ->
                        D.succeed AnyCompleted

                    "atLeast" ->
                        D.map AtLeast (D.field "n" D.int)

                    other ->
                        D.fail ("unknown join policy: " ++ other)
            )


{-| Produces a decoder for a join failure policy, as `encodeFailurePolicy` writes it.
-}
failurePolicyDecoder : Codecs nodeId state event effect -> Decoder (JoinFailurePolicy nodeId)
failurePolicyDecoder codecs =
    D.field "tag" D.string
        |> D.andThen
            (\tag ->
                case tag of
                    "failFast" ->
                        D.succeed FailFast

                    "waitForAllThenFail" ->
                        D.succeed WaitForAllThenFail

                    "continueWithSuccesses" ->
                        D.succeed ContinueWithSuccesses

                    "routeFailuresTo" ->
                        D.map RouteFailuresTo (D.field "to" codecs.nodeId.decode)

                    other ->
                        D.fail ("unknown failure policy: " ++ other)
            )


{-| A decoder for an optional JSON value, as `encodeMaybeValue` writes it.
-}
maybeValueDecoder : Decoder (Maybe Value)
maybeValueDecoder =
    D.list D.value |> D.map List.head


{-| Applies the function a decoder produces to the value `a` decodes. Chained
after `D.succeed f`, it decodes the arguments of `f` one at a time.
-}
andMap : Decoder a -> Decoder (a -> b) -> Decoder b
andMap =
    D.map2 (\a f -> f a)

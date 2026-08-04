module Superstep.Persistence exposing
    ( Codec, Codecs
    , encodeExecution, executionDecoder
    , encodeInput, inputDecoder, replay
    , PersistenceCommand(..), PersistedEffectRequest, CommitError(..)
    )

{-| Durable execution: serialise an `Execution` independently of the graph's
Elm functions. The compiled graph holds all the functions (reducers,
predicates, channel combiners); an `Execution` is pure data — application
state *and* the full scheduler (active instances, event queue, pending
effects and timers, barriers, interrupts) — and can be fully round-tripped
given application codecs for `nodeId`, `state`, `event` and `effect`.

Persistence here means storing **the complete operational state of an
explicit event-driven program** (design `graph-general.md` §12), which
enables several replay meanings:

  - **state restoration** — decode a checkpoint and continue (`executionDecoder`
    then `Superstep.Runtime.resume`);
  - **forking** — `Superstep.Runtime.fork` from a restored execution;
  - **event replay** — reapply a recorded input log from the start:
    `replay`, with `encodeInput`/`inputDecoder` persisting the log. Because
    the engine is deterministic, the same ordered inputs reconstruct the
    same execution.

Exact replay (reusing recorded effect results without re-performing I/O) and
re-execution branching are recorded follow-ups, not implemented here.

@docs Codec, Codecs
@docs encodeExecution, executionDecoder
@docs encodeInput, inputDecoder, replay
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


{-| A minimal value codec for one application type.
-}
type alias Codec a =
    { encode : a -> Value
    , decode : Decoder a
    }


{-| The application codecs needed to persist an execution: `event` appears in
the queue (and in the input log), so it needs a codec too; `update` never
appears in an `Execution`, so none is required for it.
-}
type alias Codecs nodeId state event effect =
    { nodeId : Codec nodeId
    , state : Codec state
    , event : Codec event
    , effect : Codec effect
    }



-- COMMANDS (externally interpreted storage protocol) --------------------------


{-| An effect to be written to the durable outbox alongside a checkpoint, so
it can be dispatched exactly once (its `idempotencyKey` guarding redelivery).
-}
type alias PersistedEffectRequest =
    { effectId : String
    , idempotencyKey : String
    , payload : Value
    }


{-| A storage command for an external interpreter to execute: atomically
commit a checkpoint (with its trace and outbox), or load an execution, a
checkpoint, or an execution's history.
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


{-| Why a `Commit` failed: the expected parent checkpoint did not match (a
concurrent write), serialization failed, or storage was unavailable.
-}
type CommitError
    = ParentMismatch { expected : Maybe CheckpointId, actual : Maybe CheckpointId }
    | SerializationFailed String
    | StorageUnavailable



-- EVENT REPLAY ----------------------------------------------------------------


{-| Reapply an ordered input log from a fresh start. The engine is
deterministic, so a persisted log reconstructs the exact execution (state,
scheduler position, ids and all).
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


{-| Encode one runtime input for the event log.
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


{-| Decode one runtime input from the event log.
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


{-| Encode a full `Execution` — application state and scheduler — to JSON.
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


encodeInstance : Codecs nodeId state event effect -> Id.NodeInstanceId nodeId -> Value
encodeInstance codecs inst =
    E.object
        [ ( "nodeId", codecs.nodeId.encode inst.nodeId )
        , ( "activation", E.int (Id.activationIdToInt inst.activation) )
        , ( "branch", E.string (Id.branchIdToString inst.branch) )
        ]


encodeActivation : Codecs nodeId state event effect -> Activation nodeId -> Value
encodeActivation codecs act =
    E.object
        [ ( "instance", encodeInstance codecs act.instanceId )
        , ( "input", encodeMaybeValue act.input )
        , ( "group", E.string act.group )
        , ( "attempt", E.int act.attempt )
        ]


encodeNodeRuntime : Codecs nodeId state event effect -> NodeRuntime nodeId -> Value
encodeNodeRuntime codecs nr =
    E.object
        [ ( "instance", encodeInstance codecs nr.instance )
        , ( "group", E.string nr.group )
        , ( "awaiting", E.list E.string nr.awaiting )
        , ( "attempt", E.int nr.attempt )
        , ( "input", encodeMaybeValue nr.input )
        ]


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


encodeTimer : Codecs nodeId state event effect -> PendingTimer nodeId -> Value
encodeTimer codecs t =
    E.object
        [ ( "token", E.string t.token )
        , ( "timerId", E.string (Id.timerIdToString t.timerId) )
        , ( "owner", encodeInstance codecs t.owner )
        , ( "delayMs", E.int t.delayMs )
        , ( "requestedAt", E.int (Id.superstepToInt t.requestedAt) )
        ]


encodeBarrier : Codecs nodeId state event effect -> Barrier nodeId -> Value
encodeBarrier codecs b =
    E.object
        [ ( "barrierKey", E.string b.barrierKey )
        , ( "destination", codecs.nodeId.encode b.destination )
        , ( "group", E.string b.group )
        , ( "mode", encodeBarrierMode b.mode )
        , ( "slots", E.dict identity (\insts -> E.list E.string (Set.toList insts)) b.slots )
        , ( "completed", E.list E.string (Set.toList b.completed) )
        , ( "failed", E.list E.string (Set.toList b.failed) )
        , ( "policy", encodeJoinPolicy b.policy )
        , ( "failurePolicy", encodeFailurePolicy codecs b.failurePolicy )
        ]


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


encodeInterrupt : Interrupt -> Value
encodeInterrupt interrupt =
    E.object
        [ ( "kind", E.string interrupt.kind )
        , ( "payload", interrupt.payload )
        , ( "resumableBy", encodeResumePolicy interrupt.resumableBy )
        ]


encodeResumePolicy : ResumePolicy -> Value
encodeResumePolicy policy =
    case policy of
        AnyCaller ->
            E.object [ ( "tag", E.string "any" ) ]

        Principal userId ->
            E.object [ ( "tag", E.string "principal" ), ( "user", E.string userId ) ]

        Role role ->
            E.object [ ( "tag", E.string "role" ), ( "role", E.string role ) ]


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


encodeBarrierMode : BarrierMode -> Value
encodeBarrierMode mode =
    E.string
        (case mode of
            ByNode ->
                "byNode"

            ByInstance ->
                "byInstance"
        )


encodeJoinPolicy : JoinPolicy -> Value
encodeJoinPolicy policy =
    case policy of
        AllCompleted ->
            tagOnly "all"

        AnyCompleted ->
            tagOnly "any"

        AtLeast n ->
            E.object [ ( "tag", E.string "atLeast" ), ( "n", E.int n ) ]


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


tagOnly : String -> Value
tagOnly t =
    E.object [ ( "tag", E.string t ) ]


encodeMaybeValue : Maybe Value -> Value
encodeMaybeValue m =
    E.list identity (m |> Maybe.map List.singleton |> Maybe.withDefault [])



-- DECODE ----------------------------------------------------------------------


{-| Decode an execution. `nodeKey` re-derives the internal dictionary keys
from the persisted node instances.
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


instanceDecoder : Codecs nodeId state event effect -> Decoder (Id.NodeInstanceId nodeId)
instanceDecoder codecs =
    D.map3 (\n a b -> { nodeId = n, activation = ActivationId a, branch = BranchId b })
        (D.field "nodeId" codecs.nodeId.decode)
        (D.field "activation" D.int)
        (D.field "branch" D.string)


activationDecoder : Codecs nodeId state event effect -> Decoder (Activation nodeId)
activationDecoder codecs =
    D.map4 (\i input group attempt -> { instanceId = i, input = input, group = group, attempt = attempt })
        (D.field "instance" (instanceDecoder codecs))
        (D.field "input" maybeValueDecoder)
        (D.field "group" D.string)
        (D.field "attempt" D.int)


nodeRuntimeDecoder : Codecs nodeId state event effect -> Decoder (NodeRuntime nodeId)
nodeRuntimeDecoder codecs =
    D.map5 (\i group awaiting attempt input -> { instance = i, group = group, awaiting = awaiting, attempt = attempt, input = input })
        (D.field "instance" (instanceDecoder codecs))
        (D.field "group" D.string)
        (D.field "awaiting" (D.list D.string))
        (D.field "attempt" D.int)
        (D.field "input" maybeValueDecoder)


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


barrierDecoder : Codecs nodeId state event effect -> Decoder (Barrier nodeId)
barrierDecoder codecs =
    D.succeed
        (\bkey dest group mode slots completed failed policy failurePolicy ->
            { barrierKey = bkey
            , destination = dest
            , group = group
            , mode = mode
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
        |> andMap (D.field "slots" (D.dict (D.list D.string |> D.map Set.fromList)))
        |> andMap (D.field "completed" (D.list D.string))
        |> andMap (D.field "failed" (D.list D.string))
        |> andMap (D.field "policy" joinPolicyDecoder)
        |> andMap (D.field "failurePolicy" (failurePolicyDecoder codecs))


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


interruptDecoder : Decoder Interrupt
interruptDecoder =
    D.map3 (\kind payload resumableBy -> { kind = kind, payload = payload, resumableBy = resumableBy })
        (D.field "kind" D.string)
        (D.field "payload" D.value)
        (D.field "resumableBy" resumePolicyDecoder)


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

                    other ->
                        D.fail ("unknown barrier mode: " ++ other)
            )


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


maybeValueDecoder : Decoder (Maybe Value)
maybeValueDecoder =
    D.list D.value |> D.map List.head


andMap : Decoder a -> Decoder (a -> b) -> Decoder b
andMap =
    D.map2 (\a f -> f a)

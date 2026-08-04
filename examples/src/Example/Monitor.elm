module Example.Monitor exposing
    ( NodeId(..), State, Update(..), Event(..), Effect(..)
    , nodeKey, initialState, channels, definition, compiledGraph
    )

{-| A **long-lived, server-shaped** execution: a heartbeat watchdog — the
kind of ongoing event-driven program the old workflow engine could not
express (`graph-general.md` §5, §16.4).

Two nodes stay active forever (`Listening` status):

  - `Watchdog` hears routed `Heartbeat` events, records them, and re-arms a
    deadline timer each time; if the timer fires before the next heartbeat,
    it publishes an internal `MissedDeadline` event and requests a `NotifyOps`
    effect.
  - `Alerts` hears the published `MissedDeadline` events and keeps the alert
    ledger.

The execution never completes: it rests at `Listening`, woken by routed
events and timers. `Shutdown` deactivates both nodes, after which the
execution completes.

@docs NodeId, State, Update, Event, Effect
@docs nodeKey, initialState, channels, definition, compiledGraph

-}

import Superstep exposing (CompiledGraph)
import Superstep.Channel as Channel
import Superstep.Id exposing (GraphVersion(..), TimerId(..))
import Superstep.Node as Node exposing (RuntimeEvent(..))


{-| The nodes of the monitor.
-}
type NodeId
    = Watchdog
    | Alerts


{-| The monitor's state: heartbeats seen, alerts raised, whether shut down.
-}
type alias State =
    { beats : List String
    , alerts : List String
    , shutdown : Bool
    }


{-| Partial state updates.
-}
type Update
    = RecordBeat String
    | RecordAlert String
    | RecordShutdown


{-| External events (heartbeats, shutdown, the ops-notification ack) and
the internal `MissedDeadline` published by the watchdog.
-}
type Event
    = Heartbeat String
    | MissedDeadline String
    | OpsNotified
    | Shutdown


{-| External work: notifying the operators.
-}
type Effect
    = NotifyOps String


{-| The stable string key for a node id.
-}
nodeKey : NodeId -> String
nodeKey id =
    case id of
        Watchdog ->
            "watchdog"

        Alerts ->
            "alerts"


{-| A fresh monitor state.
-}
initialState : State
initialState =
    { beats = [], alerts = [], shutdown = False }


{-| Channel registry: all channels are append/singleton with no concurrent
writers, so `lastWins` keeps it simple.
-}
channels : Channel.Registry State Update
channels =
    Channel.custom
        { channelOf =
            \u ->
                case u of
                    RecordBeat _ ->
                        "beats"

                    RecordAlert _ ->
                        "alerts"

                    RecordShutdown ->
                        "shutdown"
        , combine = \_ head tail -> Channel.lastWins head tail
        , apply =
            \u state ->
                Ok <|
                    case u of
                        RecordBeat source ->
                            { state | beats = state.beats ++ [ source ] }

                        RecordAlert source ->
                            { state | alerts = state.alerts ++ [ source ] }

                        RecordShutdown ->
                            { state | shutdown = True }
        }


{-| How long the watchdog waits for the next heartbeat before alerting.
-}
deadlineMs : Int
deadlineMs =
    30000


watchdogNode : Node.Node NodeId State Update Event Effect
watchdogNode =
    Node.node Watchdog
        (\runtimeEvent _ ->
            case runtimeEvent of
                Activated ->
                    -- Arm the first deadline on startup.
                    Node.continue []
                        |> Node.withControl [ Node.RequestTimer (TimerId "deadline") deadlineMs ]

                External (Heartbeat source) ->
                    -- Record and re-arm: a fresh RequestTimer with the same
                    -- TimerId replaces the pending deadline.
                    Node.continue [ RecordBeat source ]
                        |> Node.withControl [ Node.RequestTimer (TimerId "deadline") deadlineMs ]

                External Shutdown ->
                    { updates = [ RecordShutdown ]
                    , effects = []
                    , control = [ Node.Deactivate Alerts ]
                    , disposition = Node.BecomeInactive
                    }

                TimerElapsed _ ->
                    -- Deadline missed: tell the world (internal event) and
                    -- the operators (awaited external effect), then keep
                    -- watching.
                    { updates = []
                    , effects = [ NotifyOps "heartbeat deadline missed" ]
                    , control =
                        [ Node.Publish (MissedDeadline "watchdog")
                        , Node.RequestTimer (TimerId "deadline") deadlineMs
                        ]
                    , disposition = Node.RemainActive
                    }

                EffectCompleted _ _ ->
                    -- The ops notification was delivered; nothing to do.
                    Node.ignore

                _ ->
                    Node.ignore
        )


alertsNode : Node.Node NodeId State Update Event Effect
alertsNode =
    Node.node Alerts
        (\runtimeEvent _ ->
            case runtimeEvent of
                External (MissedDeadline source) ->
                    Node.continue [ RecordAlert source ]

                _ ->
                    Node.ignore
        )


{-| The monitor as an inspectable `GraphDefinition`: two start rules (both
nodes come up listening), routes for heartbeats, shutdowns and the internal
alert events. There are no control edges at all — progression here is
event-driven, not completion-driven.
-}
definition : Superstep.GraphDefinition NodeId State Update Event Effect
definition =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels channels
        |> Superstep.addNode Watchdog watchdogNode
        |> Superstep.addNode Alerts alertsNode
        |> Superstep.startAt Watchdog
        |> Superstep.startAt Alerts
        |> Superstep.route "heartbeat" isHeartbeat Watchdog
        |> Superstep.route "shutdown" (\e -> e == Shutdown) Watchdog
        |> Superstep.route "missed-deadline" isMissedDeadline Alerts


isHeartbeat : Event -> Bool
isHeartbeat e =
    case e of
        Heartbeat _ ->
            True

        _ ->
            False


isMissedDeadline : Event -> Bool
isMissedDeadline e =
    case e of
        MissedDeadline _ ->
            True

        _ ->
            False


{-| The compiled, validated monitor.
-}
compiledGraph : Result (List (Superstep.ValidationFinding NodeId)) (CompiledGraph NodeId State Update Event Effect)
compiledGraph =
    Superstep.compileOrError nodeKey definition

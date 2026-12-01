module Example.Monitor exposing
    ( NodeId(..), State, Update(..), Event(..), Effect(..)
    , nodeKey, initialState, channels, definition, compiledGraph
    )

{-| An example of an execution that does not run to an end but stays alive,
reacting to whatever arrives, as a server does: a watchdog that expects a
steady stream of heartbeats and raises an alert when one is late.

A _heartbeat_ is an event fed to the execution from outside, naming the source
that sent it. The watchdog keeps a _deadline_: if 30 seconds pass with no
heartbeat, it raises an alert and asks for the operators to be told.

The graph has two nodes and no control edges, so nothing is ever scheduled
after the start. Both nodes are started together, and neither ever completes.
Every reaction but the one to `Shutdown` leaves its instance active, and an
active instance is what receives routed events and its own timers. A _routed
event_ is one fed from outside, or published by a node, which the engine hands
to every active instance of each node whose route accepts it. An execution with
active instances, no effect outstanding and no interrupt is `Listening`: it is
alive and waiting, not finished.

`Watchdog` arms a deadline timer when it starts. The engine keeps no clock, so
a timer is a request to the host to wait and then say so. Each heartbeat is
recorded and arms the deadline again, which replaces the pending timer. When a
deadline passes, `Watchdog` publishes a `MissedDeadline` event, asks for a
`NotifyOps` effect, and arms the next deadline, so a silence raises one alert
every 30 seconds for as long as it lasts. While any notification's result is
outstanding the execution is `WaitingForEffects`, not `Listening`. Once every
such result has been fed back it is `Listening` again.

`Alerts` receives each `MissedDeadline` through its route and records it.

`Shutdown` ends the run. `Watchdog` records it, removes `Alerts` from the
execution, and leaves itself. With nothing left active, the execution is
`Completed`. Any notification or deadline still outstanding is dropped with
`Watchdog`, and its result or firing is ignored if it arrives.

-}

import Superstep exposing (CompiledGraph)
import Superstep.Channel as Channel
import Superstep.Id exposing (GraphVersion(..), TimerId(..))
import Superstep.Node as Node exposing (RuntimeEvent(..))


{-| The two nodes of the monitor.

`Watchdog` receives heartbeats and shutdown, keeps the deadline, and raises
alerts.

`Alerts` receives the alerts `Watchdog` raises and records them.

-}
type NodeId
    = Watchdog
    | Alerts


{-| What the monitor has seen: the heartbeats, the alerts, and whether it has
been shut down.

`beats` holds the source named by each heartbeat, oldest first, and `alerts`
the source named by each missed deadline, which is `"watchdog"` for every alert
`Watchdog` raises.

-}
type alias State =
    { beats : List String
    , alerts : List String
    , shutdown : Bool
    }


{-| A write to one field of `State`. Each constructor is a channel of its own.

`RecordBeat` and `RecordAlert` add one entry to the end of their list.
`RecordShutdown` sets `shutdown`.

-}
type Update
    = RecordBeat String
    | RecordAlert String
    | RecordShutdown


{-| Everything that can be fed to the monitor or published inside it.

`Heartbeat` carries the name of the source that sent it, and is routed to
`Watchdog`.

`MissedDeadline` carries the name of the source raising the alert. `Watchdog`
publishes one whenever a deadline passes, and it is routed to `Alerts`. One fed
from outside is routed and recorded in the same way.

`OpsNotified` is the event meant as the result of a `NotifyOps` effect.
`Watchdog` ignores what the result of an effect is, so any event serves. Fed
from outside instead, it matches no route and is dropped.

`Shutdown` is routed to `Watchdog`, and ends the run.

-}
type Event
    = Heartbeat String
    | MissedDeadline String
    | OpsNotified
    | Shutdown


{-| Work outside the graph that `Watchdog` asks the host to do.

`NotifyOps` carries a message for the operators. `Watchdog` waits for its
result but does nothing with it.

-}
type Effect
    = NotifyOps String


{-| Returns the name the engine keys its records of a node by, which is the
node's name in lower case.
-}
nodeKey : NodeId -> String
nodeKey id =
    case id of
        Watchdog ->
            "watchdog"

        Alerts ->
            "alerts"


{-| The state a run starts from: no heartbeats, no alerts, and not shut down.
-}
initialState : State
initialState =
    { beats = [], alerts = [], shutdown = False }


{-| The channel registry, which says how the writes of one superstep are merged
into the state.

Every channel keeps the last of its writes. None ever receives two in one
superstep, so none is ever lost: each channel is written by one node, which
has one instance, and that instance handles one event per superstep.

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


{-| The time, in milliseconds, that `Watchdog` waits for a heartbeat before
raising an alert. The wait starts again at every heartbeat and every alert.
-}
deadlineMs : Int
deadlineMs =
    30000


{-| The `Watchdog` node, which keeps the deadline and raises an alert each time
it passes.

Asking again for the `"deadline"` timer replaces the pending one, so a
heartbeat moves the deadline rather than adding a second. The firing of a timer
that has been replaced is ignored by the engine and never reaches the node.

On `Shutdown` it records the shutdown, removes every instance of `Alerts`, and
leaves the execution, which drops its own outstanding notification and timer.

-}
watchdogNode : Node.Node NodeId State Update Event Effect
watchdogNode =
    Node.node Watchdog
        (\runtimeEvent _ ->
            case runtimeEvent of
                Activated ->
                    Node.continue []
                        |> Node.withControl [ Node.RequestTimer (TimerId "deadline") deadlineMs ]

                External (Heartbeat source) ->
                    Node.continue [ RecordBeat source ]
                        |> Node.withControl [ Node.RequestTimer (TimerId "deadline") deadlineMs ]

                External Shutdown ->
                    { updates = [ RecordShutdown ]
                    , effects = []
                    , control = [ Node.Deactivate Alerts ]
                    , disposition = Node.BecomeInactive
                    }

                TimerElapsed _ ->
                    { updates = []
                    , effects = [ NotifyOps "heartbeat deadline missed" ]
                    , control =
                        [ Node.Publish (MissedDeadline "watchdog")
                        , Node.RequestTimer (TimerId "deadline") deadlineMs
                        ]
                    , disposition = Node.RemainActive
                    }

                EffectCompleted _ _ ->
                    -- The engine has already dropped this effect from the awaited
                    -- list, so ignoring it lets the run leave `WaitingForEffects`
                    -- once nothing else is outstanding.
                    Node.ignore

                _ ->
                    Node.ignore
        )


{-| The `Alerts` node, which records the source of every `MissedDeadline` it
receives.
-}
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


{-| The monitor as a graph definition, before it is compiled.

Both nodes are started unconditionally. Heartbeats and `Shutdown` are routed to
`Watchdog`, and missed deadlines to `Alerts`. There are no control edges, so
everything after the start is events reaching the two instances that already
exist.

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


{-| Returns whether `e` is a heartbeat.
-}
isHeartbeat : Event -> Bool
isHeartbeat e =
    case e of
        Heartbeat _ ->
            True

        _ ->
            False


{-| Returns whether `e` is a missed deadline.
-}
isMissedDeadline : Event -> Bool
isMissedDeadline e =
    case e of
        MissedDeadline _ ->
            True

        _ ->
            False


{-| The monitor compiled and ready to run, or the error findings that stop it
compiling.

Compiling warns that neither node has a path to termination, since no node
ends a branch. Warnings are discarded, so the graph compiles all the same.

-}
compiledGraph : Result (List (Superstep.ValidationFinding NodeId)) (CompiledGraph NodeId State Update Event Effect)
compiledGraph =
    Superstep.compileOrError nodeKey definition

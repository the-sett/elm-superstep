module Superstep.Trace exposing (formatEvent, formatEvents)

{-| Human-readable projection of the runtime trace stream, useful for logs
and debugging. The engine emits `TraceEvent`s; this module renders them given
a stable node-key function.

@docs formatEvent, formatEvents

-}

import Superstep.Id as Id
import Superstep.Node as Node
import Superstep.Runtime exposing (TraceEvent(..))


{-| Render a list of trace events as newline-separated lines.
-}
formatEvents : (nodeId -> String) -> List (TraceEvent nodeId) -> String
formatEvents nodeKey events =
    events
        |> List.map (formatEvent nodeKey)
        |> String.join "\n"


{-| Render a single trace event as a human-readable line, using the given
node-key function for node identifiers.
-}
formatEvent : (nodeId -> String) -> TraceEvent nodeId -> String
formatEvent nodeKey event =
    case event of
        ExecutionStarted execId ->
            "▶ execution started: " ++ Id.executionIdToString execId

        SuperstepStarted step ->
            "— superstep " ++ String.fromInt (Id.superstepToInt step)

        NodeScheduled inst ->
            "  scheduled  " ++ Id.instanceToString nodeKey inst

        NodeStarted inst ->
            "  started    " ++ Id.instanceToString nodeKey inst

        NodeWaitingForEffect inst effectId ->
            "  waiting    " ++ Id.instanceToString nodeKey inst ++ " on " ++ Id.effectIdToString effectId

        NodeCompletedEvent inst ->
            "  completed  " ++ Id.instanceToString nodeKey inst

        NodeDeactivated inst ->
            "  inactive   " ++ Id.instanceToString nodeKey inst

        NodeFailedEvent inst failure ->
            "  failed     " ++ Id.instanceToString nodeKey inst ++ ": " ++ Node.failureReason failure

        NodePublished inst ->
            "  published  " ++ Id.instanceToString nodeKey inst

        StateCommitted checkpointId ->
            "  committed  " ++ Id.checkpointIdToString checkpointId

        InterruptCreated interruptId ->
            "  interrupt  " ++ Id.interruptIdToString interruptId

        JoinSatisfied barrierKey ->
            "  join fired " ++ barrierKey

        TimerRequested token delayMs ->
            "  timer      " ++ token ++ " in " ++ String.fromInt delayMs ++ "ms"

        TimerDelivered token ->
            "  timer fired " ++ token

        EventDelivered count ->
            "  event      delivered to " ++ String.fromInt count ++ " instance(s)"

        EventDropped ->
            "  event      dropped (no active route target)"

        StaleResultIgnored effectId ->
            "  stale      " ++ Id.effectIdToString effectId

        StaleTimerIgnored token ->
            "  stale      timer " ++ token

        ExecutionCompleted ->
            "■ execution completed"

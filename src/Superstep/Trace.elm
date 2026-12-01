module Superstep.Trace exposing (formatEvent, formatEvents)

{-| The engine reports what it did while advancing an execution as a trace: a
list of `Superstep.Runtime.TraceEvent` values in the order they happened. This
module turns a trace into text, one line per event, for logs and debugging.

A trace event names node instances by node id, and a node id is an application
value with no text form of its own. Both functions therefore take a node-key
function, `nodeId -> String`, and write an instance as its node key followed by
`#` and its activation id, the number the engine gave the instance when it was
scheduled. The branch and the attempt are not written, so an instance is written
the same way for every attempt of a retried instance.

Effect ids, timer tokens, barrier keys and interrupt ids are written out as they
are. The ones the engine built embed node keys, some by way of an instance key,
made with the compiled graph's own node-key function. The ids
in `stale` lines are written as the host supplied them. Passing
`Superstep.graphNodeKey graph` as the node-key function keeps the instances
named in a line consistent with the keys embedded in the ids the engine built.
Any other function is accepted, and nothing checks.

`ExecutionStarted` and `ExecutionCompleted` lines are marked `▶` and `■`, a
`SuperstepStarted` line begins with `—`, and every other line is indented by
two spaces and led by a short word saying what happened, such as `scheduled`,
`failed` or `stale`.

@docs formatEvent, formatEvents

-}

import Superstep.Id as Id
import Superstep.Node as Node
import Superstep.Runtime exposing (TraceEvent(..))


{-| Returns the text `formatEvent` gives for each of `events`, in order, joined
by newlines. There is no trailing newline, and an empty list gives the empty
string.
-}
formatEvents : (nodeId -> String) -> List (TraceEvent nodeId) -> String
formatEvents nodeKey events =
    events
        |> List.map (formatEvent nodeKey)
        |> String.join "\n"


{-| Returns a line of text describing `event`, with any node instance in it
written as its node key, from `nodeKey`, followed by `#` and its activation id.

The line carries the event's payload: the execution id, the superstep number,
the checkpoint id, the interrupt id, the effect id an instance waits on, the
barrier key of a join that fired, a timer's token and its delay in
milliseconds, or the number of instances an event was delivered to. A failure
line gives the failure's reason but not its class.

The text holds no newline unless a value it quotes, such as a failure reason,
contains one.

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

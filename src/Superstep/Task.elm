module Superstep.Task exposing
    ( TaskNode, node, withOnResult, withOnResume, withRetry, build
    , await, approval
    , after
    )

{-| Many nodes do one piece of work: when they start they ask for something to
be done, wait for the answer, and then finish. This module lets such a node be
written as three callbacks, one for each thing that can happen to it, instead
of as a handler that matches on every kind of `Superstep.Node.RuntimeEvent`.

A _task node_ is a `TaskNode` record, created with `node` and adjusted with the
`with` functions. `build` turns it into an ordinary `Superstep.Node.Node`,
which is all the engine ever sees.

The three callbacks divide the runtime events between them. `run` is handed
`Activated`, the event every instance receives first. `onResult` is handed the
event carried by `EffectCompleted`, the result of an effect the instance asked
for, and the event carried by `External`, an event delivered by a route. It
cannot tell the two apart. `onResume` is handed the value an interrupt was
resumed with, after the instance suspended. `TimerElapsed` reaches no callback,
so a task node ignores its own timers.

A task node is _one-shot_ in intent: it is meant to finish once. This is a
convention that the types do not enforce. A callback may return any
`Superstep.Node.NodeReaction`, and one that keeps the instance active, such as
`Superstep.Node.request` or `Superstep.Node.ignore`, leaves it waiting for
more. An instance that is never completed does not follow its control edges.

Here is a task node that asks for a source to be read, and completes by
writing the text it is given back:

    Superstep.Task.node Parse
        (\ctx -> Node.request [ SetPhase Parsing ] [ ReadSource ctx.state.path ])
        |> Superstep.Task.withOnResult
            (\event _ ->
                case event of
                    SourceRead text ->
                        Just (Node.complete [ SetSource text ])

                    _ ->
                        Nothing
            )
        |> Superstep.Task.build

The callbacks build their reactions with the `Superstep.Node` builders, such as
`complete`, `request`, `completeWith`, `suspend` and `failWith`.


# Building a task node

@docs TaskNode, node, withOnResult, withOnResume, withRetry, build


# Reactions and ready-made nodes

`await` is `Superstep.Node.request` under another name. `approval` is a
complete node that waits for a decision from outside the execution.

@docs await, approval


# Sequencing

@docs after

-}

import Superstep
import Superstep.Node as Node
    exposing
        ( Node
        , NodeContext
        , NodeReaction
        , RetryPolicy
        , RuntimeEvent(..)
        )
import Json.Decode


{-| A task node under construction: its identifier, its three callbacks, and
the retry policy the built node is given.

`onResult` returns `Nothing` for an event it has no use for. The instance is
then left as it was, active and with nothing written, so it goes on receiving
routed events and the results of any effects still outstanding.

`id` is replaced by the identifier `Superstep.addNode` is given, as it is for
any `Superstep.Node.Node`.

-}
type alias TaskNode nodeId state update event effect =
    { id : nodeId
    , run : NodeContext nodeId state -> NodeReaction nodeId update event effect
    , onResult : event -> NodeContext nodeId state -> Maybe (NodeReaction nodeId update event effect)
    , onResume : Json.Decode.Value -> NodeContext nodeId state -> NodeReaction nodeId update event effect
    , retry : RetryPolicy
    }


{-| Creates a task node from its identifier and its `run` callback.

Until they are replaced, the other parts are an `onResult` that returns
`Nothing` for every event, an `onResume` that fails the instance with a
`Permanent` failure whose reason is "node does not support resume", and
`Superstep.Node.noRetry`.

-}
node :
    nodeId
    -> (NodeContext nodeId state -> NodeReaction nodeId update event effect)
    -> TaskNode nodeId state update event effect
node id run =
    { id = id
    , run = run
    , onResult = \_ _ -> Nothing
    , onResume = \_ _ -> Node.failWith (Node.failure Node.Permanent "node does not support resume")
    , retry = Node.noRetry
    }


{-| Returns the task with its result callback replaced by `onResult`.

`onResult` is handed the event from every effect result and every routed event
that reaches the instance, with no way to tell which it was. Returning
`Nothing` leaves the instance active with nothing written. It does not end the
wait: if no effect is still outstanding, the instance stays active, and from
then on only routed events can reach `onResult`. The instance's timers still
fire and are handed to the node, but `build` ignores them.

-}
withOnResult :
    (event -> NodeContext nodeId state -> Maybe (NodeReaction nodeId update event effect))
    -> TaskNode nodeId state update event effect
    -> TaskNode nodeId state update event effect
withOnResult onResult task =
    { task | onResult = onResult }


{-| Returns the task with its resume callback replaced by `onResume`, which is
handed the value the instance's interrupt is resumed with.

It is called only for an instance that suspended, so it matters only when
`run` or `onResult` can return a suspending reaction.

-}
withOnResume :
    (Json.Decode.Value -> NodeContext nodeId state -> NodeReaction nodeId update event effect)
    -> TaskNode nodeId state update event effect
    -> TaskNode nodeId state update event effect
withOnResume onResume task =
    { task | onResume = onResume }


{-| Returns the task with its retry policy replaced by `policy`.

A retried instance starts again from `Activated`, so `run` is called again,
with `attempt` in its context one higher. This holds whichever callback failed.

-}
withRetry : RetryPolicy -> TaskNode nodeId state update event effect -> TaskNode nodeId state update event effect
withRetry policy task =
    { task | retry = policy }


{-| Builds the ordinary node for a task, with the task's identifier and retry
policy.

Its handler passes `Activated` to `run`, the event carried by `EffectCompleted`
or `External` to `onResult`, and the value carried by `Resumed` to `onResume`.
An event that `onResult` returns `Nothing` for, and every `TimerElapsed`, gets
`Superstep.Node.ignore`, which leaves the instance active and writes nothing.

-}
build : TaskNode nodeId state update event effect -> Node nodeId state update event effect
build task =
    Node.node task.id
        (\runtimeEvent ctx ->
            case runtimeEvent of
                Activated ->
                    task.run ctx

                EffectCompleted _ event ->
                    task.onResult event ctx
                        |> Maybe.withDefault Node.ignore

                External event ->
                    task.onResult event ctx
                        |> Maybe.withDefault Node.ignore

                TimerElapsed _ ->
                    Node.ignore

                Resumed value ->
                    task.onResume value ctx
        )
        |> Node.withRetry task.retry


{-| Returns a reaction that writes the given updates, asks for the given
effects, and leaves the instance active so that their results reach
`onResult`. It is `Superstep.Node.request` under another name.
-}
await : List update -> List effect -> NodeReaction nodeId update event effect
await =
    Node.request


{-| Builds a node that waits for a decision from outside the execution, such as
a person approving a draft.

When activated, it writes what `updates` returns for the context and suspends
with an interrupt made from `kind`, `payload` and `resumableBy`. When that
interrupt is resumed, `onDecision` is handed the value it was resumed with, and
its reaction decides what happens next. If that reaction leaves the instance
active, routed events and effect results that reach it later are ignored. The
node as `approval` builds it has no retry policy (`Superstep.Node.noRetry`).

The engine does not check `resumableBy`. It is there for whoever resumes the
interrupt.

-}
approval :
    nodeId
    ->
        { kind : String
        , payload : NodeContext nodeId state -> Json.Decode.Value
        , resumableBy : Node.ResumePolicy
        , onDecision : Json.Decode.Value -> NodeContext nodeId state -> NodeReaction nodeId update event effect
        , updates : NodeContext nodeId state -> List update
        }
    -> Node nodeId state update event effect
approval id config =
    node id
        (\ctx ->
            Node.suspend (config.updates ctx)
                { kind = config.kind
                , payload = config.payload ctx
                , resumableBy = config.resumableBy
                }
        )
        |> withOnResume config.onDecision
        |> build


{-| Adds, as `after from to`, a control edge that schedules `to` every time an
instance of `from` completes, unless that completion ends its branch. It is
`Superstep.connect` under another name.
-}
after :
    nodeId
    -> nodeId
    -> Superstep.GraphDefinition nodeId state update event effect
    -> Superstep.GraphDefinition nodeId state update event effect
after =
    Superstep.connect

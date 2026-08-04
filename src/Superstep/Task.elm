module Superstep.Task exposing
    ( TaskNode, node, withOnResult, withOnResume, withRetry, build
    , await, approval
    , after
    )

{-| One-shot workflow nodes, rebuilt as a library over the event-reducer
model — the proof that the earlier design's task nodes are a *special case*
of the general compute graph, not its foundation.

A task node runs when activated, typically requests effects and awaits their
results, and completes (or fails, or suspends on an interrupt). `build`
compiles the familiar `run`/`onResult`/`onResume` shape down to an ordinary
`Superstep.Node.Node` whose reducer dispatches on the delivered `RuntimeEvent`:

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

Reactions are built with the `Superstep.Node` helpers (`complete`, `request`,
`completeWith`, `suspend`, `failWith`); `await` is a task-vocabulary alias
for `request`.

@docs TaskNode, node, withOnResult, withOnResume, withRetry, build
@docs await, approval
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


{-| A one-shot node under construction: what to do on activation, how to
interpret delivered events (results), how to resume from an interrupt, and
the retry policy.
-}
type alias TaskNode nodeId state update event effect =
    { id : nodeId
    , run : NodeContext nodeId state -> NodeReaction nodeId update event effect
    , onResult : event -> NodeContext nodeId state -> Maybe (NodeReaction nodeId update event effect)
    , onResume : Json.Decode.Value -> NodeContext nodeId state -> NodeReaction nodeId update event effect
    , retry : RetryPolicy
    }


{-| Begin a task node from its id and activation behaviour. Defaults: ignore
delivered events, fail on resume, no retries.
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


{-| How the node interprets a delivered event (an effect result, or a routed
event). `Nothing` means "not for me": the event is ignored and the node keeps
waiting.
-}
withOnResult :
    (event -> NodeContext nodeId state -> Maybe (NodeReaction nodeId update event effect))
    -> TaskNode nodeId state update event effect
    -> TaskNode nodeId state update event effect
withOnResult onResult task =
    { task | onResult = onResult }


{-| How the node reacts to an interrupt resumption.
-}
withOnResume :
    (Json.Decode.Value -> NodeContext nodeId state -> NodeReaction nodeId update event effect)
    -> TaskNode nodeId state update event effect
    -> TaskNode nodeId state update event effect
withOnResume onResume task =
    { task | onResume = onResume }


{-| Set the retry policy consulted when the task fails.
-}
withRetry : RetryPolicy -> TaskNode nodeId state update event effect -> TaskNode nodeId state update event effect
withRetry policy task =
    { task | retry = policy }


{-| Compile the task down to an ordinary graph node.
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


{-| Request effects and await their results: task-vocabulary alias of
`Superstep.Node.request`.
-}
await : List update -> List effect -> NodeReaction nodeId update event effect
await =
    Node.request


{-| A human-in-the-loop approval node: suspends on activation exposing a
payload, and reacts to the resume decision.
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


{-| Workflow-vocabulary alias of `Superstep.connect`: run `to` after `from`
completes.
-}
after :
    nodeId
    -> nodeId
    -> Superstep.GraphDefinition nodeId state update event effect
    -> Superstep.GraphDefinition nodeId state update event effect
after =
    Superstep.connect

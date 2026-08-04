module Superstep.Llm exposing
    ( ChatConfig, chatNode
    , StructuredConfig, structuredOutputNode
    )

{-| LLM node builders: conveniences that compile down to ordinary graph
nodes and opaque effects.

This module is the top of the dependency stack (design `graph-general.md`
§11): **LLM support consumes the graph API. It does not define the graph
API.** The graph core never imports it, and the builders produce plain
`Superstep.Node.Node` values — the engine cannot tell a chat node from a parser
node.

Because effects and events are the *application's* types, the builders take
injection functions: `toEffect` embeds an `Superstep.Llm.Types.Request` into the
app's effect type, `fromEvent` projects the app's event back to a response,
and `failure` recognises the app's folded transport failures (so the node's
`RetryPolicy` can drive re-attempts). These injections are Elm's substitute
for type classes; everything else is `Superstep.Task` machinery.

    Superstep.Llm.chatNode
        { id = Draft
        , request = \\ctx -> { system = writerPrompt, messages = ..., ... }
        , toEffect = LlmCall
        , fromEvent = \\event -> case event of
            ModelReturned r -> Just r
            _ -> Nothing
        , failure = \\event -> case event of
            EffectFailed class reason -> Just (Node.failure class reason)
            _ -> Nothing
        , onResponse = \\response _ -> Node.complete [ SetDraft response.content ]
        }

@docs ChatConfig, chatNode
@docs StructuredConfig, structuredOutputNode

-}

import Superstep.Llm.Types as Types
import Superstep.Node as Node exposing (Node, NodeContext, NodeReaction)
import Superstep.Task as Task
import Json.Decode as D


{-| What a chat node needs: how to build the request from state, the
effect/event injections, and what to do with the response.
-}
type alias ChatConfig nodeId state update event effect =
    { id : nodeId
    , request : NodeContext nodeId state -> Types.Request
    , toEffect : Types.Request -> effect
    , fromEvent : event -> Maybe Types.Response
    , failure : event -> Maybe Node.NodeFailure
    , onResponse : Types.Response -> NodeContext nodeId state -> NodeReaction nodeId update event effect
    }


{-| A one-shot chat node: on activation it emits the model-call effect and
awaits; the response (or a recognised failure) completes it.
-}
chatNode : ChatConfig nodeId state update event effect -> Node nodeId state update event effect
chatNode config =
    Task.node config.id
        (\ctx -> Task.await [] [ config.toEffect (config.request ctx) ])
        |> Task.withOnResult
            (\event ctx ->
                case config.fromEvent event of
                    Just response ->
                        Just (config.onResponse response ctx)

                    Nothing ->
                        config.failure event
                            |> Maybe.map Node.failWith
            )
        |> Task.build


{-| As `ChatConfig`, plus a JSON decoder applied to the completion text: the
model is asked for structure, and an undecodable answer is a `Permanent`
failure (the model answered, but unusably — not worth retrying).
-}
type alias StructuredConfig nodeId state update event effect a =
    { id : nodeId
    , request : NodeContext nodeId state -> Types.Request
    , toEffect : Types.Request -> effect
    , fromEvent : event -> Maybe Types.Response
    , failure : event -> Maybe Node.NodeFailure
    , decoder : D.Decoder a
    , onSuccess : a -> NodeContext nodeId state -> NodeReaction nodeId update event effect
    }


{-| A chat node whose completion text must decode as JSON into `a`.
-}
structuredOutputNode : StructuredConfig nodeId state update event effect a -> Node nodeId state update event effect
structuredOutputNode config =
    chatNode
        { id = config.id
        , request = config.request
        , toEffect = config.toEffect
        , fromEvent = config.fromEvent
        , failure = config.failure
        , onResponse =
            \response ctx ->
                case D.decodeString config.decoder response.content of
                    Ok value ->
                        config.onSuccess value ctx

                    Err err ->
                        Node.failWith
                            (Node.failure Node.Permanent
                                ("undecodable structured output: " ++ D.errorToString err)
                            )
        }

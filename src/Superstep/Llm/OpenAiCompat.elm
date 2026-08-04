module Superstep.Llm.OpenAiCompat exposing
    ( Profile, Auth(..), chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| The Family A codec engine: the OpenAI Chat Completions wire format,
parameterized by a provider `Profile`.

This is the Elm analogue of langchain's `BaseChatOpenAI` inheritance —
verified against the langchain checkout, `ChatDeepSeek`, `ChatXAI` and
`AzureChatOpenAI` literally subclass it, and a dozen more providers (Groq,
Fireworks, OpenRouter, Together, NVIDIA, …) speak the same format at a
different base URL with different auth. One codec, many profiles: each
Family A provider in `Superstep.Llm.Providers` is a ~10-line profile over
this module.

Wire shapes (request, response, and the `{"error": {...}}` error schema) are
pinned per provider by `tests/ProviderConformanceTests.elm`.

@docs Profile, Auth, chatModel
@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Superstep.Llm.Api as Api exposing (ChatModel)
import Superstep.Llm.Types as Types exposing (Capabilities, Request, Response)
import Superstep.Llm.Wire as Wire


{-| Everything that distinguishes one OpenAI-compatible provider from
another:

  - `provider` — the registry key used as `Identity.provider`;
  - `baseUrl` — e.g. `https://api.groq.com/openai/v1`;
  - `chatPath` — usually `"/chat/completions"`; Azure encodes its deployment
    and api-version here;
  - `auth` — how the credential travels;
  - `extraHeaders` — provider-specific extras (attribution headers, …);
  - `maxTokensField` — `"max_tokens"` for the compat fleet; OpenAI itself now
    requires `"max_completion_tokens"` (current models reject the old name);
  - `capabilities` — coarse provider-level flags.

-}
type alias Profile =
    { provider : String
    , baseUrl : String
    , chatPath : String
    , auth : Auth
    , extraHeaders : List ( String, String )
    , maxTokensField : String
    , capabilities : Capabilities
    }


{-| How the credential travels: an `Authorization: Bearer …` header, a custom
header (Azure's `api-key`), or nothing (a local Ollama, a pre-authenticated
gateway).
-}
type Auth
    = Bearer String
    | Header String String
    | NoAuth


type alias Rep =
    { profile : Profile
    , model : String
    }


{-| Seal a profile and model name as a `ChatModel`.
-}
chatModel : Profile -> String -> ChatModel
chatModel profile model =
    Api.chatModel
        { call =
            \request rep ->
                Wire.send errorMessage
                    (responseDecoder rep.model)
                    (requestSpec rep.profile rep.model request)
        , spec = \request rep -> requestSpec rep.profile rep.model request
        , identity = \rep -> { provider = rep.profile.provider, model = rep.model }
        , capabilities = \rep -> rep.profile.capabilities
        , withModel = \m rep -> { rep | model = m }
        }
        { profile = profile, model = model }


{-| The pure url/headers/body of one Chat Completions call.
-}
requestSpec : Profile -> String -> Request -> Wire.Spec
requestSpec profile model request =
    { url = profile.baseUrl ++ profile.chatPath
    , headers =
        List.filterMap identity
            [ case profile.auth of
                Bearer token ->
                    Just ( "Authorization", "Bearer " ++ token )

                Header name value ->
                    Just ( name, value )

                NoAuth ->
                    Nothing
            , Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey
            ]
            ++ profile.extraHeaders
    , body =
        E.object
            (List.filterMap identity
                [ Just ( "model", E.string model )
                , Just ( "messages", E.list identity (encodeMessages request) )
                , Just ( profile.maxTokensField, E.int request.maxTokens )
                , Maybe.map (\t -> ( "temperature", E.float t )) request.temperature
                , case request.stopSequences of
                    [] ->
                        Nothing

                    stops ->
                        Just ( "stop", E.list E.string stops )
                ]
            )
    }


{-| The system prompt becomes the leading `"system"`-role message.
-}
encodeMessages : Request -> List E.Value
encodeMessages request =
    let
        system =
            if String.isEmpty request.system then
                []

            else
                [ message "system" request.system ]
    in
    system
        ++ List.map
            (\m ->
                message
                    (case m.role of
                        Types.User ->
                            "user"

                        Types.Assistant ->
                            "assistant"
                    )
                    m.content
            )
            request.messages


message : String -> String -> E.Value
message role content =
    E.object [ ( "role", E.string role ), ( "content", E.string content ) ]


{-| Decoder for a Chat Completions response body, tolerant of the small
omissions compat providers make (`usage` fields, `model`). Falls back to the
requested model when the body omits it.
-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.field "choices"
            (D.index 0 (D.at [ "message", "content" ] (D.oneOf [ D.string, D.null "" ])))
        )
        (D.oneOf [ D.field "model" D.string, D.succeed requestedModel ])
        (D.oneOf
            [ D.field "usage"
                (D.map2 Types.Usage
                    (D.oneOf [ D.field "prompt_tokens" D.int, D.succeed 0 ])
                    (D.oneOf [ D.field "completion_tokens" D.int, D.succeed 0 ])
                )
            , D.succeed { inputTokens = 0, outputTokens = 0 }
            ]
        )
        (D.oneOf
            [ D.field "choices" (D.index 0 (D.field "finish_reason" D.string))
                |> D.map finishReason
            , D.succeed Types.Stop
            ]
        )


finishReason : String -> Types.FinishReason
finishReason reason =
    case reason of
        "stop" ->
            Types.Stop

        "length" ->
            Types.Length

        "tool_calls" ->
            Types.ToolUse

        "function_call" ->
            Types.ToolUse

        "content_filter" ->
            Types.Filtered

        other ->
            Types.Other other


{-| Extract the message from an OpenAI-style error body —
`{"error": {"message": …}}`, with fallbacks for compat providers that send
`{"error": "…"}` or plain text.
-}
errorMessage : String -> String
errorMessage body =
    D.decodeString
        (D.field "error"
            (D.oneOf [ D.field "message" D.string, D.string ])
        )
        body
        |> Result.withDefault body

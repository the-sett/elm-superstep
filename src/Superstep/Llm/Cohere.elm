module Superstep.Llm.Cohere exposing
    ( Config, chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| A Family E codec: Cohere's v2 chat wire format (`POST …/v2/chat`),
langchain's `ChatCohere`.

Close to — but not — OpenAI Chat Completions: the response nests text in
`message.content` blocks, the finish reasons are SHOUTED (`"COMPLETE"`,
`"MAX_TOKENS"`), and usage hides under `usage.tokens`.

@docs Config, chatModel
@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Superstep.Llm.Api as Api exposing (ChatModel)
import Superstep.Llm.Types as Types exposing (Request, Response)
import Superstep.Llm.Wire as Wire


{-| Where the Cohere API lives (`https://api.cohere.com` in production, an
emulation endpoint in tests) and the bearer credential.
-}
type alias Config =
    { baseUrl : String
    , apiKey : String
    }


type alias Rep =
    { config : Config
    , model : String
    }


{-| Seal a config and model name as a `ChatModel` (provider `"cohere"`).
-}
chatModel : Config -> String -> ChatModel
chatModel config model =
    Api.chatModel
        { call =
            \request rep ->
                Wire.send errorMessage
                    (responseDecoder rep.model)
                    (requestSpec rep.config rep.model request)
        , spec = \request rep -> requestSpec rep.config rep.model request
        , identity = \rep -> { provider = "cohere", model = rep.model }
        , capabilities =
            \_ ->
                { toolCalling = True
                , vision = False
                , structuredOutput = True
                , systemPrompt = True
                }
        , withModel = \m rep -> { rep | model = m }
        }
        { config = config, model = model }


{-| The pure url/headers/body of one v2 chat call. The system prompt becomes
the leading `"system"`-role message.
-}
requestSpec : Config -> String -> Request -> Wire.Spec
requestSpec config model request =
    { url = config.baseUrl ++ "/v2/chat"
    , headers =
        List.filterMap identity
            [ Just ( "Authorization", "Bearer " ++ config.apiKey )
            , Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey
            ]
    , body =
        E.object
            (List.filterMap identity
                [ Just ( "model", E.string model )
                , Just ( "messages", E.list identity (encodeMessages request) )
                , Just ( "max_tokens", E.int request.maxTokens )
                , Maybe.map (\t -> ( "temperature", E.float t )) request.temperature
                , case request.stopSequences of
                    [] ->
                        Nothing

                    stops ->
                        Just ( "stop_sequences", E.list E.string stops )
                ]
            )
    }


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


{-| Decoder for a v2 chat response body: `message.content` text blocks are
joined, the SHOUTED finish reasons are normalized, and usage prefers
`usage.tokens` over `usage.billed_units`. v2 responses carry no model field,
so the requested model is reported.
-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.at [ "message", "content" ]
            (D.list (D.oneOf [ D.field "text" D.string, D.succeed "" ]))
            |> D.map (String.join "")
        )
        (D.succeed requestedModel)
        (D.oneOf
            [ D.field "usage" (D.field "tokens" usageDecoder)
            , D.field "usage" (D.field "billed_units" usageDecoder)
            , D.succeed { inputTokens = 0, outputTokens = 0 }
            ]
        )
        (D.oneOf
            [ D.field "finish_reason" D.string |> D.map finishReason
            , D.succeed Types.Stop
            ]
        )


usageDecoder : D.Decoder Types.Usage
usageDecoder =
    D.map2 Types.Usage
        (D.oneOf [ D.field "input_tokens" D.int, D.succeed 0 ])
        (D.oneOf [ D.field "output_tokens" D.int, D.succeed 0 ])


finishReason : String -> Types.FinishReason
finishReason reason =
    case reason of
        "COMPLETE" ->
            Types.Stop

        "STOP_SEQUENCE" ->
            Types.Stop

        "MAX_TOKENS" ->
            Types.Length

        "TOOL_CALL" ->
            Types.ToolUse

        other ->
            Types.Other other


{-| Extract the message from a Cohere error body — `{"message": …}` —
falling back to the raw body.
-}
errorMessage : String -> String
errorMessage body =
    D.decodeString (D.field "message" D.string) body
        |> Result.withDefault body

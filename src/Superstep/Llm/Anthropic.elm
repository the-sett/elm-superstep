module Superstep.Llm.Anthropic exposing
    ( Transport(..), chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| The Family B codec: the Anthropic Messages wire format
(`POST …/v1/messages`), with its three transports.

The message *body* is one format; where the model name and the
`anthropic_version` marker travel differs by transport (this mirrors
langchain, where `ChatAnthropic`, `ChatAnthropicBedrock` and
`ChatAnthropicVertex` share a body shape over different endpoints):

  - `Direct` — `api.anthropic.com`-style: model in the body, version as the
    `anthropic-version` header, `x-api-key` auth. The
    `anthropic-dangerous-direct-browser-access` header is sent so browser
    hosts work (Anthropic supports CORS behind this opt-in).
  - `Bedrock` — model in the URL (`/model/{id}/invoke`), version *inside*
    the body (`"bedrock-2023-05-31"`), no auth headers: requests go to a
    SigV4-signing gateway (see the plan's Risks section — AWS secrets do not
    belong in a browser and Bedrock has no CORS).
  - `Vertex` — model in the URL (`…/publishers/anthropic/models/{m}:rawPredict`),
    version inside the body (`"vertex-2023-10-16"`), host-supplied OAuth
    bearer token.

@docs Transport, chatModel
@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Superstep.Llm.Api as Api exposing (ChatModel)
import Superstep.Llm.Types as Types exposing (Request, Response)
import Superstep.Llm.Wire as Wire


{-| How to reach an Anthropic-Messages-speaking endpoint. The `provider`
identity is `"anthropic"`, `"anthropic_bedrock"` or
`"google_anthropic_vertex"` respectively.
-}
type Transport
    = Direct { baseUrl : String, apiKey : String }
    | Bedrock { gatewayUrl : String }
    | Vertex { baseUrl : String, accessToken : String, project : String, location : String }


type alias Rep =
    { transport : Transport
    , model : String
    }


{-| Seal a transport and model name as a `ChatModel`.
-}
chatModel : Transport -> String -> ChatModel
chatModel transport model =
    Api.chatModel
        { call =
            \request rep ->
                Wire.send errorMessage
                    (responseDecoder rep.model)
                    (requestSpec rep.transport rep.model request)
        , spec = \request rep -> requestSpec rep.transport rep.model request
        , identity =
            \rep ->
                { provider =
                    case rep.transport of
                        Direct _ ->
                            "anthropic"

                        Bedrock _ ->
                            "anthropic_bedrock"

                        Vertex _ ->
                            "google_anthropic_vertex"
                , model = rep.model
                }
        , capabilities =
            \_ ->
                { toolCalling = True
                , vision = True
                , structuredOutput = False
                , systemPrompt = True
                }
        , withModel = \m rep -> { rep | model = m }
        }
        { transport = transport, model = model }


{-| The pure url/headers/body of one Messages call.
-}
requestSpec : Transport -> String -> Request -> Wire.Spec
requestSpec transport model request =
    let
        idempotency =
            Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey
    in
    case transport of
        Direct { baseUrl, apiKey } ->
            { url = baseUrl ++ "/v1/messages"
            , headers =
                List.filterMap identity
                    [ Just ( "X-Api-Key", apiKey )
                    , Just ( "Anthropic-Version", "2023-06-01" )
                    , Just ( "Anthropic-Dangerous-Direct-Browser-Access", "true" )
                    , idempotency
                    ]
            , body = encodeBody [ ( "model", E.string model ) ] request
            }

        Bedrock { gatewayUrl } ->
            { url = gatewayUrl ++ "/model/" ++ model ++ "/invoke"
            , headers = List.filterMap identity [ idempotency ]
            , body = encodeBody [ ( "anthropic_version", E.string "bedrock-2023-05-31" ) ] request
            }

        Vertex { baseUrl, accessToken, project, location } ->
            { url =
                baseUrl
                    ++ "/v1/projects/"
                    ++ project
                    ++ "/locations/"
                    ++ location
                    ++ "/publishers/anthropic/models/"
                    ++ model
                    ++ ":rawPredict"
            , headers =
                List.filterMap identity
                    [ Just ( "Authorization", "Bearer " ++ accessToken )
                    , idempotency
                    ]
            , body = encodeBody [ ( "anthropic_version", E.string "vertex-2023-10-16" ) ] request
            }


{-| The shared Messages body; the transport prepends its model/version field.
-}
encodeBody : List ( String, E.Value ) -> Request -> E.Value
encodeBody transportFields request =
    E.object
        (transportFields
            ++ List.filterMap identity
                [ if String.isEmpty request.system then
                    Nothing

                  else
                    Just ( "system", E.string request.system )
                , Just ( "messages", E.list encodeMessage request.messages )
                , Just ( "max_tokens", E.int request.maxTokens )
                , Maybe.map (\t -> ( "temperature", E.float t )) request.temperature
                , case request.stopSequences of
                    [] ->
                        Nothing

                    stops ->
                        Just ( "stop_sequences", E.list E.string stops )
                ]
        )


encodeMessage : Types.Message -> E.Value
encodeMessage message =
    E.object
        [ ( "role"
          , E.string
                (case message.role of
                    Types.User ->
                        "user"

                    Types.Assistant ->
                        "assistant"
                )
          )
        , ( "content", E.string message.content )
        ]


{-| Decoder for a Messages response body: text content blocks are joined,
`stop_reason` is normalized, and the model falls back to the requested one.
-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.field "content" (D.list textBlock) |> D.map (String.join ""))
        (D.oneOf [ D.field "model" D.string, D.succeed requestedModel ])
        (D.oneOf
            [ D.field "usage"
                (D.map2 Types.Usage
                    (D.oneOf [ D.field "input_tokens" D.int, D.succeed 0 ])
                    (D.oneOf [ D.field "output_tokens" D.int, D.succeed 0 ])
                )
            , D.succeed { inputTokens = 0, outputTokens = 0 }
            ]
        )
        (D.oneOf
            [ D.field "stop_reason" D.string |> D.map finishReason
            , D.succeed Types.Stop
            ]
        )


textBlock : D.Decoder String
textBlock =
    D.field "type" D.string
        |> D.andThen
            (\kind ->
                case kind of
                    "text" ->
                        D.field "text" D.string

                    _ ->
                        D.succeed ""
            )


finishReason : String -> Types.FinishReason
finishReason reason =
    case reason of
        "end_turn" ->
            Types.Stop

        "stop_sequence" ->
            Types.Stop

        "max_tokens" ->
            Types.Length

        "tool_use" ->
            Types.ToolUse

        "refusal" ->
            Types.Filtered

        other ->
            Types.Other other


{-| Extract the message from an Anthropic error body —
`{"type": "error", "error": {"type": …, "message": …}}` — falling back to
the raw body (which also covers the AWS-shaped `{"message": …}` a Bedrock
gateway may relay).
-}
errorMessage : String -> String
errorMessage body =
    D.decodeString
        (D.oneOf
            [ D.at [ "error", "message" ] D.string
            , D.field "message" D.string
            ]
        )
        body
        |> Result.withDefault body

module Superstep.Llm.BedrockConverse exposing
    ( Config, chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| The Family D codec: the AWS Bedrock Converse wire format
(`POST …/model/{modelId}/converse`), langchain's `ChatBedrockConverse`.

Bedrock requires SigV4 request signing, has no CORS support, and AWS secret
keys do not belong in a browser — so this codec's transport targets a
**signing gateway**: `gatewayUrl` points at a relay that adds the SigV4
signature (see the plan's Risks section and the reference proxy next to
`mock-llm-server.py`). The body and response schemas here are Bedrock's own.

The langchain registry keys `bedrock` and `bedrock_converse` both map to this
implementation (the legacy invoke-model wire format is not ported); they are
distinguished only in `Identity.provider`.

@docs Config, chatModel
@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Superstep.Llm.Api as Api exposing (ChatModel)
import Superstep.Llm.Types as Types exposing (Request, Response)
import Superstep.Llm.Wire as Wire


{-| Where the signing gateway lives, and which registry key to report as the
provider identity (`"bedrock_converse"` or its `"bedrock"` alias).
-}
type alias Config =
    { gatewayUrl : String
    , providerKey : String
    }


type alias Rep =
    { config : Config
    , model : String
    }


{-| Seal a gateway config and model id as a `ChatModel`.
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
        , identity = \rep -> { provider = rep.config.providerKey, model = rep.model }
        , capabilities =
            \_ ->
                { toolCalling = True
                , vision = True
                , structuredOutput = False
                , systemPrompt = True
                }
        , withModel = \m rep -> { rep | model = m }
        }
        { config = config, model = model }


{-| The pure url/headers/body of one Converse call.
-}
requestSpec : Config -> String -> Request -> Wire.Spec
requestSpec config model request =
    { url = config.gatewayUrl ++ "/model/" ++ model ++ "/converse"
    , headers =
        List.filterMap identity
            [ Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey ]
    , body =
        E.object
            (List.filterMap identity
                [ if String.isEmpty request.system then
                    Nothing

                  else
                    Just ( "system", E.list identity [ textBlock request.system ] )
                , Just ( "messages", E.list encodeMessage request.messages )
                , Just
                    ( "inferenceConfig"
                    , E.object
                        (List.filterMap identity
                            [ Just ( "maxTokens", E.int request.maxTokens )
                            , Maybe.map (\t -> ( "temperature", E.float t )) request.temperature
                            , case request.stopSequences of
                                [] ->
                                    Nothing

                                stops ->
                                    Just ( "stopSequences", E.list E.string stops )
                            ]
                        )
                    )
                ]
            )
    }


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
        , ( "content", E.list identity [ textBlock message.content ] )
        ]


textBlock : String -> E.Value
textBlock text =
    E.object [ ( "text", E.string text ) ]


{-| Decoder for a Converse response body: `output.message.content` text
blocks are joined and `stopReason` is normalized. Converse responses carry no
model field, so the requested model id is reported.
-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.at [ "output", "message", "content" ]
            (D.list (D.oneOf [ D.field "text" D.string, D.succeed "" ]))
            |> D.map (String.join "")
        )
        (D.succeed requestedModel)
        (D.oneOf
            [ D.field "usage"
                (D.map2 Types.Usage
                    (D.oneOf [ D.field "inputTokens" D.int, D.succeed 0 ])
                    (D.oneOf [ D.field "outputTokens" D.int, D.succeed 0 ])
                )
            , D.succeed { inputTokens = 0, outputTokens = 0 }
            ]
        )
        (D.oneOf
            [ D.field "stopReason" D.string |> D.map finishReason
            , D.succeed Types.Stop
            ]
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

        "content_filtered" ->
            Types.Filtered

        "guardrail_intervened" ->
            Types.Filtered

        other ->
            Types.Other other


{-| Extract the message from an AWS-shaped error body — `{"message": …}` —
falling back to the raw body.
-}
errorMessage : String -> String
errorMessage body =
    D.decodeString (D.field "message" D.string) body
        |> Result.withDefault body

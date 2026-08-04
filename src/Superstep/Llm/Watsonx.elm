module Superstep.Llm.Watsonx exposing
    ( Config, chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| A Family E codec: IBM watsonx.ai's text chat wire format
(`POST {region base}/ml/v1/text/chat?version=…`), langchain's `ChatWatsonx`.

OpenAI-flavoured with IBM's own envelope: the model travels as `model_id`, a
`project_id` is mandatory, the API version is a query parameter, auth is an
IAM bearer token (acquisition/refresh is the host's job — the config holds
the current token), and errors arrive as `{"errors": [{"code", "message"}]}`.

@docs Config, chatModel
@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Superstep.Llm.Api as Api exposing (ChatModel)
import Superstep.Llm.Types as Types exposing (Request, Response)
import Superstep.Llm.Wire as Wire


{-| The regional endpoint (e.g. `https://us-south.ml.cloud.ibm.com`), the
current IAM bearer token, the watsonx project, and the API version date.
-}
type alias Config =
    { baseUrl : String
    , accessToken : String
    , projectId : String
    , version : String
    }


type alias Rep =
    { config : Config
    , model : String
    }


{-| Seal a config and model id as a `ChatModel` (provider `"ibm"`).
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
        , identity = \rep -> { provider = "ibm", model = rep.model }
        , capabilities =
            \_ ->
                { toolCalling = True
                , vision = False
                , structuredOutput = False
                , systemPrompt = True
                }
        , withModel = \m rep -> { rep | model = m }
        }
        { config = config, model = model }


{-| The pure url/headers/body of one watsonx chat call. The system prompt
becomes the leading `"system"`-role message.
-}
requestSpec : Config -> String -> Request -> Wire.Spec
requestSpec config model request =
    { url = config.baseUrl ++ "/ml/v1/text/chat?version=" ++ config.version
    , headers =
        List.filterMap identity
            [ Just ( "Authorization", "Bearer " ++ config.accessToken )
            , Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey
            ]
    , body =
        E.object
            (List.filterMap identity
                [ Just ( "model_id", E.string model )
                , Just ( "project_id", E.string config.projectId )
                , Just ( "messages", E.list identity (encodeMessages request) )
                , Just ( "max_tokens", E.int request.maxTokens )
                , Maybe.map (\t -> ( "temperature", E.float t )) request.temperature
                , case request.stopSequences of
                    [] ->
                        Nothing

                    stops ->
                        Just ( "stop", E.list E.string stops )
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


{-| Decoder for a watsonx chat response body (OpenAI-flavoured `choices`,
with `model_id` as the model field).
-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.field "choices"
            (D.index 0 (D.at [ "message", "content" ] (D.oneOf [ D.string, D.null "" ])))
        )
        (D.oneOf
            [ D.field "model_id" D.string
            , D.field "model" D.string
            , D.succeed requestedModel
            ]
        )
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

        other ->
            Types.Other other


{-| Extract the first message from an IBM error body —
`{"errors": [{"code": …, "message": …}], "trace": …}` — falling back to the
raw body.
-}
errorMessage : String -> String
errorMessage body =
    D.decodeString
        (D.field "errors" (D.index 0 (D.field "message" D.string)))
        body
        |> Result.withDefault body

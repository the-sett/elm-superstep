module Superstep.Llm.Gemini exposing
    ( Transport(..), chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| The Family C codec: Google's Gemini `generateContent` wire format, with
its two transports (mirroring langchain's `ChatGoogleGenerativeAI` /
`ChatVertexAI` split):

  - `GenAi` — the Generative Language API
    (`…/v1beta/models/{model}:generateContent`), `x-goog-api-key` auth,
    CORS-friendly;
  - `Vertex` — the Vertex AI endpoint
    (`…/projects/{p}/locations/{l}/publishers/google/models/{m}:generateContent`),
    host-supplied OAuth bearer token.

@docs Transport, chatModel
@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Superstep.Llm.Api as Api exposing (ChatModel)
import Superstep.Llm.Types as Types exposing (Request, Response)
import Superstep.Llm.Wire as Wire


{-| How to reach a Gemini endpoint. The `provider` identity is
`"google_genai"` or `"google_vertexai"` respectively.
-}
type Transport
    = GenAi { baseUrl : String, apiKey : String }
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
                        GenAi _ ->
                            "google_genai"

                        Vertex _ ->
                            "google_vertexai"
                , model = rep.model
                }
        , capabilities =
            \_ ->
                { toolCalling = True
                , vision = True
                , structuredOutput = True
                , systemPrompt = True
                }
        , withModel = \m rep -> { rep | model = m }
        }
        { transport = transport, model = model }


{-| The pure url/headers/body of one `generateContent` call.
-}
requestSpec : Transport -> String -> Request -> Wire.Spec
requestSpec transport model request =
    let
        idempotency =
            Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey
    in
    case transport of
        GenAi { baseUrl, apiKey } ->
            { url = baseUrl ++ "/v1beta/models/" ++ model ++ ":generateContent"
            , headers =
                List.filterMap identity
                    [ Just ( "X-Goog-Api-Key", apiKey ), idempotency ]
            , body = encodeBody request
            }

        Vertex { baseUrl, accessToken, project, location } ->
            { url =
                baseUrl
                    ++ "/v1/projects/"
                    ++ project
                    ++ "/locations/"
                    ++ location
                    ++ "/publishers/google/models/"
                    ++ model
                    ++ ":generateContent"
            , headers =
                List.filterMap identity
                    [ Just ( "Authorization", "Bearer " ++ accessToken ), idempotency ]
            , body = encodeBody request
            }


encodeBody : Request -> E.Value
encodeBody request =
    E.object
        (List.filterMap identity
            [ if String.isEmpty request.system then
                Nothing

              else
                Just
                    ( "system_instruction"
                    , E.object [ ( "parts", E.list identity [ textPart request.system ] ) ]
                    )
            , Just ( "contents", E.list encodeContent request.messages )
            , Just
                ( "generationConfig"
                , E.object
                    (List.filterMap identity
                        [ Just ( "maxOutputTokens", E.int request.maxTokens )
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


encodeContent : Types.Message -> E.Value
encodeContent message =
    E.object
        [ ( "role"
          , E.string
                (case message.role of
                    Types.User ->
                        "user"

                    Types.Assistant ->
                        "model"
                )
          )
        , ( "parts", E.list identity [ textPart message.content ] )
        ]


textPart : String -> E.Value
textPart text =
    E.object [ ( "text", E.string text ) ]


{-| Decoder for a `generateContent` response body: the first candidate's text
parts are joined, `finishReason` is normalized, usage comes from
`usageMetadata`, and the model falls back from `modelVersion` to the
requested one.
-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.field "candidates"
            (D.index 0
                (D.at [ "content", "parts" ]
                    (D.list (D.oneOf [ D.field "text" D.string, D.succeed "" ]))
                )
            )
            |> D.map (String.join "")
        )
        (D.oneOf [ D.field "modelVersion" D.string, D.succeed requestedModel ])
        (D.oneOf
            [ D.field "usageMetadata"
                (D.map2 Types.Usage
                    (D.oneOf [ D.field "promptTokenCount" D.int, D.succeed 0 ])
                    (D.oneOf [ D.field "candidatesTokenCount" D.int, D.succeed 0 ])
                )
            , D.succeed { inputTokens = 0, outputTokens = 0 }
            ]
        )
        (D.oneOf
            [ D.field "candidates" (D.index 0 (D.field "finishReason" D.string))
                |> D.map finishReason
            , D.succeed Types.Stop
            ]
        )


finishReason : String -> Types.FinishReason
finishReason reason =
    case reason of
        "STOP" ->
            Types.Stop

        "MAX_TOKENS" ->
            Types.Length

        "SAFETY" ->
            Types.Filtered

        "RECITATION" ->
            Types.Filtered

        "BLOCKLIST" ->
            Types.Filtered

        "PROHIBITED_CONTENT" ->
            Types.Filtered

        "SPII" ->
            Types.Filtered

        other ->
            Types.Other other


{-| Extract the message from a Google error body —
`{"error": {"code": …, "message": …, "status": …}}` — falling back to the
raw body.
-}
errorMessage : String -> String
errorMessage body =
    D.decodeString (D.at [ "error", "message" ] D.string) body
        |> Result.withDefault body

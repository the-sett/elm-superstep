module Superstep.Llm.Mock exposing
    ( Config, chatModel
    , requestSpec, responseDecoder, errorMessage
    )

{-| The development-time `ChatModel`: the provider-neutral `/v1/chat` wire
format spoken by `mock-llm-server.py`.

This is the first (and simplest) implementation of the sealed interface, and
the one `Example.Host` uses by default. The wire shapes are pinned by
`tests/LlmProtocolTests.elm`.

@docs Config, chatModel
@docs requestSpec, responseDecoder, errorMessage

-}

import Json.Decode as D
import Json.Encode as E
import Superstep.Llm.Api as Api exposing (ChatModel)
import Superstep.Llm.Types as Types exposing (Request, Response)
import Superstep.Llm.Wire as Wire


{-| Where the mock server lives; `apiKey` travels as an `X-Api-Key` header
when present.
-}
type alias Config =
    { baseUrl : String
    , apiKey : Maybe String
    , model : String
    }


{-| Seal a mock-server client as a `ChatModel` (provider `"mock"`).
-}
chatModel : Config -> ChatModel
chatModel config =
    Api.chatModel
        { call = \request rep -> Wire.send errorMessage (responseDecoder rep.model) (requestSpec rep request)
        , spec = \request rep -> requestSpec rep request
        , identity = \rep -> { provider = "mock", model = rep.model }
        , capabilities = \_ -> Types.chatOnly
        , withModel = \model rep -> { rep | model = model }
        }
        config


{-| The pure url/headers/body of one mock-server call.
-}
requestSpec : Config -> Request -> Wire.Spec
requestSpec config request =
    { url = config.baseUrl ++ "/v1/chat"
    , headers =
        List.filterMap identity
            [ Maybe.map (Tuple.pair "X-Api-Key") config.apiKey
            , Maybe.map (Tuple.pair "Idempotency-Key") request.idempotencyKey
            ]
    , body =
        E.object
            (List.filterMap identity
                [ Just ( "model", E.string config.model )
                , Just ( "system", E.string request.system )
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
        , ( "content", E.string message.content )
        ]


{-| Decoder for the mock server's response body. The protocol carries no
finish reason, so it is always `Stop`.
-}
responseDecoder : String -> D.Decoder Response
responseDecoder requestedModel =
    D.map4 Response
        (D.field "content" D.string)
        (D.oneOf [ D.field "model" D.string, D.succeed requestedModel ])
        (D.field "usage"
            (D.map2 Types.Usage
                (D.field "input_tokens" D.int)
                (D.field "output_tokens" D.int)
            )
        )
        (D.succeed Types.Stop)


{-| Extract the message from the mock server's `{"error": "..."}` bodies,
falling back to the raw body.
-}
errorMessage : String -> String
errorMessage body =
    D.decodeString (D.field "error" D.string) body
        |> Result.withDefault body

module LlmProtocolTests exposing (suite)

{-| Pins the `Superstep.Llm.Mock` wire format against `mock-llm-server.py`'s
`/v1/chat` endpoint: full request specs via `Mock.requestSpec`, responses via
`Mock.responseDecoder`. The response samples are verbatim captures from the
mock server, so a drift on either side fails here rather than at runtime.
-}

import Expect
import Json.Decode as D
import Json.Encode as E
import Superstep.Llm.Mock as Mock
import Superstep.Llm.Types as Types
import Test exposing (Test, describe, test)


config : Mock.Config
config =
    { baseUrl = "http://localhost:9000"
    , apiKey = Nothing
    , model = "mock-llm-1"
    }


request : Types.Request
request =
    { system = "You are a reviewer."
    , messages =
        [ { role = Types.User, content = "Draft v1" }
        , { role = Types.Assistant, content = "55" }
        ]
    , maxTokens = 512
    , temperature = Just 0.5
    , stopSequences = []
    , idempotencyKey = Just "exec:s1:node#0@root:e0:a1"
    }


suite : Test
suite =
    describe "Mock <-> mock-llm /v1/chat wire protocol"
        [ describe "request spec"
            [ test "url" <|
                \_ ->
                    (Mock.requestSpec config request).url
                        |> Expect.equal "http://localhost:9000/v1/chat"
            , test "idempotency key travels as a header" <|
                \_ ->
                    (Mock.requestSpec config request).headers
                        |> Expect.equal [ ( "Idempotency-Key", "exec:s1:node#0@root:e0:a1" ) ]
            , test "api key travels as X-Api-Key when present" <|
                \_ ->
                    (Mock.requestSpec { config | apiKey = Just "secret" } request).headers
                        |> Expect.equal
                            [ ( "X-Api-Key", "secret" )
                            , ( "Idempotency-Key", "exec:s1:node#0@root:e0:a1" )
                            ]
            , test "full body" <|
                \_ ->
                    E.encode 0 (Mock.requestSpec config request).body
                        |> Expect.equal
                            ("{\"model\":\"mock-llm-1\",\"system\":\"You are a reviewer.\","
                                ++ "\"messages\":[{\"role\":\"user\",\"content\":\"Draft v1\"},"
                                ++ "{\"role\":\"assistant\",\"content\":\"55\"}],"
                                ++ "\"max_tokens\":512,\"temperature\":0.5}"
                            )
            , test "temperature is omitted when Nothing" <|
                \_ ->
                    E.encode 0
                        (Mock.requestSpec config
                            { request | temperature = Nothing, messages = [], system = "s", idempotencyKey = Nothing }
                        ).body
                        |> Expect.equal
                            "{\"model\":\"mock-llm-1\",\"system\":\"s\",\"messages\":[],\"max_tokens\":512}"
            ]
        , describe "response bodies (verbatim mock-server captures)"
            (List.map responseTest responseSamples)
        , test "a malformed response is rejected" <|
            \_ ->
                D.decodeString (Mock.responseDecoder "mock-llm-1") """{"content": "hi"}"""
                    |> Expect.err
        , test "error bodies unwrap to their message" <|
            \_ ->
                Mock.errorMessage """{"error": "simulated LLM outage"}"""
                    |> Expect.equal "simulated LLM outage"
        ]


responseTest : ( String, String, Types.Response ) -> Test
responseTest ( name, json, expected ) =
    test name <|
        \_ ->
            D.decodeString (Mock.responseDecoder "mock-llm-1") json
                |> Expect.equal (Ok expected)


responseSamples : List ( String, String, Types.Response )
responseSamples =
    [ ( "planner"
      , """{"content": "1. gather sources on 'topic X'  2. draft  3. review", "model": "mock-llm-1", "usage": {"input_tokens": 16, "output_tokens": 10}}"""
      , { content = "1. gather sources on 'topic X'  2. draft  3. review"
        , model = "mock-llm-1"
        , usage = { inputTokens = 16, outputTokens = 10 }
        , finishReason = Types.Stop
        }
      )
    , ( "web search (multi-line content)"
      , """{"content": "web: primary source\\nweb: recent survey", "model": "mock-llm-1", "usage": {"input_tokens": 14, "output_tokens": 6}}"""
      , { content = "web: primary source\nweb: recent survey"
        , model = "mock-llm-1"
        , usage = { inputTokens = 14, outputTokens = 6 }
        , finishReason = Types.Stop
        }
      )
    , ( "reviewer"
      , """{"content": "55", "model": "mock-llm-1", "usage": {"input_tokens": 22, "output_tokens": 1}}"""
      , { content = "55"
        , model = "mock-llm-1"
        , usage = { inputTokens = 22, outputTokens = 1 }
        , finishReason = Types.Stop
        }
      )
    ]

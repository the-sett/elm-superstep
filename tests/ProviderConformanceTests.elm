module ProviderConformanceTests exposing (suite)

{-| The `standard-tests` analogue: every provider constructor must pass the
same conformance checks, all through the **sealed** `ChatModel` interface —
`Api.spec` exposes the pure url/headers/body, so auth schemes, URL
construction and body encodings are pinned per provider without HTTP.

Response and error samples are verbatim captures from `mock-llm-server.py`'s
per-family emulation endpoints (which answer in each provider's real
schemas), so drift on either side fails here rather than in the browser.

Review checklist rule (see the plan): no code branches on `identity` outside
`Superstep.Llm.Registry` — and this suite, which is allowed to, because the
sealed type gives tests no other way to ask what they hold.

-}

import Expect
import Json.Decode as D
import Json.Encode as E
import Superstep.Llm.Anthropic as Anthropic
import Superstep.Llm.Api as Api exposing (ChatModel)
import Superstep.Llm.BedrockConverse as Converse
import Superstep.Llm.Cohere as Cohere
import Superstep.Llm.Gemini as Gemini
import Superstep.Llm.Mock as Mock
import Superstep.Llm.OpenAiCompat as Compat
import Superstep.Llm.Providers as Providers
import Superstep.Llm.Types as Types
import Superstep.Llm.Watsonx as Watsonx
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Provider conformance"
        [ describe "request specs through the sealed interface"
            (List.map goldenTest goldens)
        , describe "response decoding (verbatim emulation captures)"
            (List.map responseTest responseSamples)
        , describe "error schemas unwrap to their message"
            (List.map errorTest errorSamples)
        , describe "finish-reason normalization" finishReasonTests
        , describe "the existential seal" sealTests
        ]



-- THE STANDARD REQUEST ---------------------------------------------------------


ik : String
ik =
    "exec:s1:node#0@root:e0:a1"


standardRequest : Types.Request
standardRequest =
    { system = "You are helpful."
    , messages = [ { role = Types.User, content = "Hello" } ]
    , maxTokens = 256
    , temperature = Just 0.5
    , stopSequences = [ "END" ]
    , idempotencyKey = Just ik
    }



-- SPEC GOLDENS: ALL 27 REGISTRY KEYS + MOCK -------------------------------------


type alias Golden =
    { name : String
    , model : ChatModel
    , url : String
    , headers : List ( String, String )
    , body : String
    }


goldenTest : Golden -> Test
goldenTest golden =
    test golden.name <|
        \_ ->
            let
                s =
                    Api.spec standardRequest golden.model
            in
            Expect.all
                [ \_ -> s.url |> Expect.equal golden.url
                , \_ -> s.headers |> Expect.equal golden.headers
                , \_ -> E.encode 0 s.body |> Expect.equal golden.body
                , \_ -> Api.toString golden.model |> Expect.equal golden.name
                ]
                ()


idh : ( String, String )
idh =
    ( "Idempotency-Key", ik )


bearerHeaders : List ( String, String )
bearerHeaders =
    [ ( "Authorization", "Bearer test-key" ), idh ]


tokenHeaders : List ( String, String )
tokenHeaders =
    [ ( "Authorization", "Bearer test-token" ), idh ]


bc : String -> Providers.BearerConfig
bc model =
    { apiKey = "test-key", model = model, baseUrl = Nothing }


familyABody : String -> String
familyABody =
    familyABodyWith "max_tokens"


{-| OpenAI itself requires `max_completion_tokens`; the rest of the compat
fleet still speaks `max_tokens`.
-}
familyABodyWith : String -> String -> String
familyABodyWith maxTokensField model =
    String.replace "MODEL" model
        ("{\"model\":\"MODEL\",\"messages\":[{\"role\":\"system\",\"content\":\"You are helpful.\"},{\"role\":\"user\",\"content\":\"Hello\"}],\""
            ++ maxTokensField
            ++ "\":256,\"temperature\":0.5,\"stop\":[\"END\"]}"
        )


anthropicBody : String -> String
anthropicBody lead =
    String.replace "LEAD"
        lead
        "{LEAD,\"system\":\"You are helpful.\",\"messages\":[{\"role\":\"user\",\"content\":\"Hello\"}],\"max_tokens\":256,\"temperature\":0.5,\"stop_sequences\":[\"END\"]}"


geminiBody : String
geminiBody =
    "{\"system_instruction\":{\"parts\":[{\"text\":\"You are helpful.\"}]},\"contents\":[{\"role\":\"user\",\"parts\":[{\"text\":\"Hello\"}]}],\"generationConfig\":{\"maxOutputTokens\":256,\"temperature\":0.5,\"stopSequences\":[\"END\"]}}"


converseBody : String
converseBody =
    "{\"system\":[{\"text\":\"You are helpful.\"}],\"messages\":[{\"role\":\"user\",\"content\":[{\"text\":\"Hello\"}]}],\"inferenceConfig\":{\"maxTokens\":256,\"temperature\":0.5,\"stopSequences\":[\"END\"]}}"


cohereBody : String -> String
cohereBody model =
    String.replace "MODEL"
        model
        "{\"model\":\"MODEL\",\"messages\":[{\"role\":\"system\",\"content\":\"You are helpful.\"},{\"role\":\"user\",\"content\":\"Hello\"}],\"max_tokens\":256,\"temperature\":0.5,\"stop_sequences\":[\"END\"]}"


watsonxBody : String
watsonxBody =
    "{\"model_id\":\"granite-test\",\"project_id\":\"test-project\",\"messages\":[{\"role\":\"system\",\"content\":\"You are helpful.\"},{\"role\":\"user\",\"content\":\"Hello\"}],\"max_tokens\":256,\"temperature\":0.5,\"stop\":[\"END\"]}"


mockBody : String
mockBody =
    "{\"model\":\"mock-llm-1\",\"system\":\"You are helpful.\",\"messages\":[{\"role\":\"user\",\"content\":\"Hello\"}],\"max_tokens\":256,\"temperature\":0.5,\"stop_sequences\":[\"END\"]}"


goldens : List Golden
goldens =
    [ -- Family A: the OpenAI-compatible fleet
      { name = "openai:gpt-test"
      , model = Providers.openAi (bc "gpt-test")
      , url = "https://api.openai.com/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABodyWith "max_completion_tokens" "gpt-test"
      }
    , { name = "azure_openai:gpt-test"
      , model =
            Providers.azureOpenAi
                { resource = "res"
                , deployment = "dep"
                , apiVersion = "2024-06-01"
                , apiKey = "test-key"
                , model = "gpt-test"
                , baseUrl = Nothing
                }
      , url = "https://res.openai.azure.com/openai/deployments/dep/chat/completions?api-version=2024-06-01"
      , headers = [ ( "api-key", "test-key" ), idh ]
      , body = familyABody "gpt-test"
      }
    , { name = "azure_ai:model-test"
      , model =
            Providers.azureAi
                { endpoint = "https://res.services.ai.azure.com"
                , apiVersion = "2024-05-01-preview"
                , apiKey = "test-key"
                , model = "model-test"
                }
      , url = "https://res.services.ai.azure.com/models/chat/completions?api-version=2024-05-01-preview"
      , headers = [ ( "api-key", "test-key" ), idh ]
      , body = familyABody "model-test"
      }
    , { name = "groq:llama-test"
      , model = Providers.groq (bc "llama-test")
      , url = "https://api.groq.com/openai/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "llama-test"
      }
    , { name = "fireworks:accounts/fireworks/models/test"
      , model = Providers.fireworks (bc "accounts/fireworks/models/test")
      , url = "https://api.fireworks.ai/inference/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "accounts/fireworks/models/test"
      }
    , { name = "deepseek:deepseek-test"
      , model = Providers.deepSeek (bc "deepseek-test")
      , url = "https://api.deepseek.com/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "deepseek-test"
      }
    , { name = "xai:grok-test"
      , model = Providers.xai (bc "grok-test")
      , url = "https://api.x.ai/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "grok-test"
      }
    , { name = "perplexity:sonar-test"
      , model = Providers.perplexity (bc "sonar-test")
      , url = "https://api.perplexity.ai/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "sonar-test"
      }
    , { name = "openrouter:vendor/model-test"
      , model = Providers.openRouter (bc "vendor/model-test")
      , url = "https://openrouter.ai/api/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "vendor/model-test"
      }
    , { name = "together:vendor/model-test"
      , model = Providers.together (bc "vendor/model-test")
      , url = "https://api.together.xyz/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "vendor/model-test"
      }
    , { name = "baseten:model-test"
      , model = Providers.baseten (bc "model-test")
      , url = "https://inference.baseten.co/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "model-test"
      }
    , { name = "upstage:solar-test"
      , model = Providers.upstage (bc "solar-test")
      , url = "https://api.upstage.ai/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "solar-test"
      }
    , { name = "litellm:model-test"
      , model =
            Providers.liteLlm
                { baseUrl = "http://localhost:4000", apiKey = Just "test-key", model = "model-test" }
      , url = "http://localhost:4000/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "model-test"
      }
    , { name = "nvidia:vendor/model-test"
      , model = Providers.nvidia (bc "vendor/model-test")
      , url = "https://integrate.api.nvidia.com/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "vendor/model-test"
      }
    , { name = "meta:llama-test"
      , model = Providers.meta (bc "llama-test")
      , url = "https://api.llama.com/compat/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "llama-test"
      }
    , { name = "mistralai:mistral-test"
      , model = Providers.mistralAi (bc "mistral-test")
      , url = "https://api.mistral.ai/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "mistral-test"
      }
    , { name = "ollama:local-test"
      , model = Providers.ollama { model = "local-test", baseUrl = Nothing }
      , url = "http://localhost:11434/v1/chat/completions"
      , headers = [ idh ]
      , body = familyABody "local-test"
      }
    , { name = "huggingface:vendor/model-test"
      , model = Providers.huggingFace (bc "vendor/model-test")
      , url = "https://router.huggingface.co/v1/chat/completions"
      , headers = bearerHeaders
      , body = familyABody "vendor/model-test"
      }

    -- Family B: Anthropic Messages
    , { name = "anthropic:claude-test"
      , model = Providers.anthropic (bc "claude-test")
      , url = "https://api.anthropic.com/v1/messages"
      , headers =
            [ ( "X-Api-Key", "test-key" )
            , ( "Anthropic-Version", "2023-06-01" )
            , ( "Anthropic-Dangerous-Direct-Browser-Access", "true" )
            , idh
            ]
      , body = anthropicBody "\"model\":\"claude-test\""
      }
    , { name = "anthropic_bedrock:anthropic.claude-test"
      , model =
            Providers.anthropicBedrock
                { gatewayUrl = "https://gw.example", model = "anthropic.claude-test" }
      , url = "https://gw.example/model/anthropic.claude-test/invoke"
      , headers = [ idh ]
      , body = anthropicBody "\"anthropic_version\":\"bedrock-2023-05-31\""
      }
    , { name = "google_anthropic_vertex:claude-test"
      , model =
            Providers.googleAnthropicVertex
                { accessToken = "test-token"
                , project = "proj"
                , location = "us-central1"
                , model = "claude-test"
                , baseUrl = Nothing
                }
      , url = "https://us-central1-aiplatform.googleapis.com/v1/projects/proj/locations/us-central1/publishers/anthropic/models/claude-test:rawPredict"
      , headers = tokenHeaders
      , body = anthropicBody "\"anthropic_version\":\"vertex-2023-10-16\""
      }

    -- Family C: Gemini generateContent
    , { name = "google_genai:gemini-test"
      , model = Providers.googleGenAi (bc "gemini-test")
      , url = "https://generativelanguage.googleapis.com/v1beta/models/gemini-test:generateContent"
      , headers = [ ( "X-Goog-Api-Key", "test-key" ), idh ]
      , body = geminiBody
      }
    , { name = "google_vertexai:gemini-test"
      , model =
            Providers.googleVertexAi
                { accessToken = "test-token"
                , project = "proj"
                , location = "us-central1"
                , model = "gemini-test"
                , baseUrl = Nothing
                }
      , url = "https://us-central1-aiplatform.googleapis.com/v1/projects/proj/locations/us-central1/publishers/google/models/gemini-test:generateContent"
      , headers = tokenHeaders
      , body = geminiBody
      }

    -- Family D: Bedrock Converse
    , { name = "bedrock_converse:amazon.model-test"
      , model =
            Providers.bedrockConverse
                { gatewayUrl = "https://gw.example", model = "amazon.model-test" }
      , url = "https://gw.example/model/amazon.model-test/converse"
      , headers = [ idh ]
      , body = converseBody
      }
    , { name = "bedrock:amazon.model-test"
      , model =
            Providers.bedrock
                { gatewayUrl = "https://gw.example", model = "amazon.model-test" }
      , url = "https://gw.example/model/amazon.model-test/converse"
      , headers = [ idh ]
      , body = converseBody
      }

    -- Family E: one-offs
    , { name = "cohere:command-test"
      , model = Providers.cohere (bc "command-test")
      , url = "https://api.cohere.com/v2/chat"
      , headers = bearerHeaders
      , body = cohereBody "command-test"
      }
    , { name = "ibm:granite-test"
      , model =
            Providers.ibm
                { baseUrl = "https://us-south.ml.cloud.ibm.com"
                , accessToken = "test-token"
                , projectId = "test-project"
                , model = "granite-test"
                , version = Nothing
                }
      , url = "https://us-south.ml.cloud.ibm.com/ml/v1/text/chat?version=2024-05-31"
      , headers = tokenHeaders
      , body = watsonxBody
      }

    -- and the development mock
    , { name = "mock:mock-llm-1"
      , model =
            Mock.chatModel
                { baseUrl = "http://localhost:9000", apiKey = Nothing, model = "mock-llm-1" }
      , url = "http://localhost:9000/v1/chat"
      , headers = [ idh ]
      , body = mockBody
      }
    ]



-- RESPONSE GOLDENS (verbatim captures from the emulation endpoints) -------------


responseTest : ( String, D.Decoder Types.Response, ( String, Types.Response ) ) -> Test
responseTest ( name, decoder, ( json, expected ) ) =
    test name <|
        \_ ->
            D.decodeString decoder json
                |> Expect.equal (Ok expected)


responseSamples : List ( String, D.Decoder Types.Response, ( String, Types.Response ) )
responseSamples =
    [ ( "openai chat.completion"
      , Compat.responseDecoder "gpt-test"
      , ( """{"id": "chatcmpl-mock", "object": "chat.completion", "model": "gpt-test", "choices": [{"index": 0, "message": {"role": "assistant", "content": "55"}, "finish_reason": "stop"}], "usage": {"prompt_tokens": 22, "completion_tokens": 1, "total_tokens": 23}}"""
        , { content = "55"
          , model = "gpt-test"
          , usage = { inputTokens = 22, outputTokens = 1 }
          , finishReason = Types.Stop
          }
        )
      )
    , ( "anthropic message"
      , Anthropic.responseDecoder "claude-test"
      , ( """{"id": "msg-mock", "type": "message", "role": "assistant", "model": "claude-test", "content": [{"type": "text", "text": "web: primary source\\nweb: recent survey"}], "stop_reason": "end_turn", "usage": {"input_tokens": 14, "output_tokens": 6}}"""
        , { content = "web: primary source\nweb: recent survey"
          , model = "claude-test"
          , usage = { inputTokens = 14, outputTokens = 6 }
          , finishReason = Types.Stop
          }
        )
      )
    , ( "gemini generateContent"
      , Gemini.responseDecoder "gemini-test"
      , ( """{"candidates": [{"content": {"parts": [{"text": "1. gather sources on 'topic X'  2. draft  3. review"}], "role": "model"}, "finishReason": "STOP", "index": 0}], "usageMetadata": {"promptTokenCount": 16, "candidatesTokenCount": 10, "totalTokenCount": 26}, "modelVersion": "gemini-test"}"""
        , { content = "1. gather sources on 'topic X'  2. draft  3. review"
          , model = "gemini-test"
          , usage = { inputTokens = 16, outputTokens = 10 }
          , finishReason = Types.Stop
          }
        )
      )
    , ( "bedrock converse"
      , Converse.responseDecoder "test.converse-model"
      , ( """{"output": {"message": {"role": "assistant", "content": [{"text": "docs: internal design note"}]}}, "stopReason": "end_turn", "usage": {"inputTokens": 14, "outputTokens": 4, "totalTokens": 18}, "metrics": {"latencyMs": 1}}"""
        , { content = "docs: internal design note"
          , model = "test.converse-model"
          , usage = { inputTokens = 14, outputTokens = 4 }
          , finishReason = Types.Stop
          }
        )
      )
    , ( "cohere v2 chat"
      , Cohere.responseDecoder "command-test"
      , ( """{"id": "chat-mock", "message": {"role": "assistant", "content": [{"type": "text", "text": "72"}]}, "finish_reason": "COMPLETE", "usage": {"billed_units": {"input_tokens": 22, "output_tokens": 1}, "tokens": {"input_tokens": 22, "output_tokens": 1}}}"""
        , { content = "72"
          , model = "command-test"
          , usage = { inputTokens = 22, outputTokens = 1 }
          , finishReason = Types.Stop
          }
        )
      )
    , ( "watsonx text chat"
      , Watsonx.responseDecoder "granite-test"
      , ( """{"id": "chat-mock", "model_id": "granite-test", "choices": [{"index": 0, "message": {"role": "assistant", "content": "Draft v1: a synthesis of the findings."}, "finish_reason": "stop"}], "usage": {"prompt_tokens": 14, "completion_tokens": 7, "total_tokens": 21}, "created": 0}"""
        , { content = "Draft v1: a synthesis of the findings."
          , model = "granite-test"
          , usage = { inputTokens = 14, outputTokens = 7 }
          , finishReason = Types.Stop
          }
        )
      )
    ]



-- ERROR SCHEMA GOLDENS (verbatim captures) ---------------------------------------


errorTest : ( String, String -> String, String ) -> Test
errorTest ( name, parse, body ) =
    test name <|
        \_ ->
            parse body |> Expect.equal "simulated LLM outage"


errorSamples : List ( String, String -> String, String )
errorSamples =
    [ ( "openai error envelope"
      , Compat.errorMessage
      , """{"error": {"message": "simulated LLM outage", "type": "server_error", "code": null}}"""
      )
    , ( "anthropic error envelope"
      , Anthropic.errorMessage
      , """{"type": "error", "error": {"type": "api_error", "message": "simulated LLM outage"}}"""
      )
    , ( "gemini error envelope"
      , Gemini.errorMessage
      , """{"error": {"code": 500, "message": "simulated LLM outage", "status": "INTERNAL"}}"""
      )
    , ( "bedrock error envelope"
      , Converse.errorMessage
      , """{"message": "simulated LLM outage"}"""
      )
    , ( "cohere error envelope"
      , Cohere.errorMessage
      , """{"message": "simulated LLM outage"}"""
      )
    , ( "watsonx error envelope"
      , Watsonx.errorMessage
      , """{"errors": [{"code": "server_error", "message": "simulated LLM outage"}], "trace": "mock"}"""
      )
    , ( "mock error envelope"
      , Mock.errorMessage
      , """{"error": "simulated LLM outage"}"""
      )
    ]



-- FINISH-REASON NORMALIZATION -----------------------------------------------------


finishReasonTests : List Test
finishReasonTests =
    let
        expectReason decoder json reason =
            \_ ->
                D.decodeString decoder json
                    |> Result.map .finishReason
                    |> Expect.equal (Ok reason)
    in
    [ test "openai length -> Length" <|
        expectReason (Compat.responseDecoder "m")
            """{"choices": [{"message": {"content": "x"}, "finish_reason": "length"}]}"""
            Types.Length
    , test "openai tool_calls -> ToolUse" <|
        expectReason (Compat.responseDecoder "m")
            """{"choices": [{"message": {"content": null}, "finish_reason": "tool_calls"}]}"""
            Types.ToolUse
    , test "anthropic max_tokens -> Length" <|
        expectReason (Anthropic.responseDecoder "m")
            """{"content": [{"type": "text", "text": "x"}], "stop_reason": "max_tokens"}"""
            Types.Length
    , test "gemini SAFETY -> Filtered" <|
        expectReason (Gemini.responseDecoder "m")
            """{"candidates": [{"content": {"parts": [{"text": "x"}]}, "finishReason": "SAFETY"}]}"""
            Types.Filtered
    , test "bedrock guardrail_intervened -> Filtered" <|
        expectReason (Converse.responseDecoder "m")
            """{"output": {"message": {"content": [{"text": "x"}]}}, "stopReason": "guardrail_intervened"}"""
            Types.Filtered
    , test "cohere MAX_TOKENS -> Length" <|
        expectReason (Cohere.responseDecoder "m")
            """{"message": {"content": [{"type": "text", "text": "x"}]}, "finish_reason": "MAX_TOKENS"}"""
            Types.Length
    , test "unknown reasons survive verbatim" <|
        expectReason (Compat.responseDecoder "m")
            """{"choices": [{"message": {"content": "x"}, "finish_reason": "flagged"}]}"""
            (Types.Other "flagged")
    ]



-- THE EXISTENTIAL SEAL --------------------------------------------------------------


sealTests : List Test
sealTests =
    [ test "withModel re-seals with the new model in the identity" <|
        \_ ->
            Providers.anthropic (bc "claude-test")
                |> Api.withModel "claude-next"
                |> Api.toString
                |> Expect.equal "anthropic:claude-next"
    , test "withModel re-seals URL-embedded models too" <|
        \_ ->
            Providers.googleGenAi (bc "gemini-test")
                |> Api.withModel "gemini-next"
                |> Api.spec standardRequest
                |> .url
                |> Expect.equal
                    "https://generativelanguage.googleapis.com/v1beta/models/gemini-next:generateContent"
    , test "capabilities are the typed alternative to identity dispatch" <|
        \_ ->
            ( Api.capabilities (Providers.openAi (bc "gpt-test")) |> .toolCalling
            , Api.capabilities (Providers.perplexity (bc "sonar-test")) |> .toolCalling
            )
                |> Expect.equal ( True, False )
    ]

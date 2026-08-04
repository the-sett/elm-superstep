module RegistryTests exposing (suite)

{-| Pins `Superstep.Llm.Registry`: every langchain registry key resolves with
full secrets, missing secrets produce errors naming what to set, and the
model-name inference heuristics mirror langchain's
`_attempt_infer_model_provider`.
-}

import Dict
import Expect
import Superstep.Llm.Api as Api
import Superstep.Llm.Registry as Registry
import Test exposing (Test, describe, test)


keyedProviders : List String
keyedProviders =
    [ "openai"
    , "azure_openai"
    , "azure_ai"
    , "groq"
    , "fireworks"
    , "deepseek"
    , "xai"
    , "perplexity"
    , "openrouter"
    , "together"
    , "baseten"
    , "upstage"
    , "litellm"
    , "nvidia"
    , "meta"
    , "mistralai"
    , "huggingface"
    , "anthropic"
    , "google_genai"
    , "cohere"
    ]


allProviders : List String
allProviders =
    keyedProviders
        ++ [ "ollama"
           , "anthropic_bedrock"
           , "google_anthropic_vertex"
           , "google_vertexai"
           , "bedrock_converse"
           , "bedrock"
           , "ibm"
           , "mock"
           ]


fullSecrets : Registry.Secrets
fullSecrets =
    { apiKeys = Dict.fromList (List.map (\p -> ( p, "test-key" )) keyedProviders)
    , baseUrls = Dict.empty
    , azureOpenAi = Just { resource = "res", deployment = "dep", apiVersion = "2024-06-01" }
    , azureAi = Just { endpoint = "https://e.services.ai.azure.com", apiVersion = "v" }
    , vertex = Just { accessToken = "t", project = "proj", location = "us-central1" }
    , watsonx =
        Just { baseUrl = "https://us-south.ml.cloud.ibm.com", projectId = "p", accessToken = "t" }
    , bedrockGatewayUrl = Just "https://gw.example"
    , liteLlmBaseUrl = Just "http://localhost:4000"
    }


suite : Test
suite =
    describe "Registry"
        [ describe "every registry key resolves with full secrets"
            (List.map resolvesTest allProviders)
        , describe "missing secrets are named"
            [ errTest "openai:gpt-test" "missing api key for 'openai': set Secrets.apiKeys"
            , errTest "azure_openai:gpt-test" "missing Azure OpenAI settings: set Secrets.azureOpenAi"
            , errTest "azure_ai:m" "missing Azure AI settings: set Secrets.azureAi"
            , errTest "google_vertexai:gemini-test" "missing Vertex AI settings: set Secrets.vertex"
            , errTest "google_anthropic_vertex:claude-test" "missing Vertex AI settings: set Secrets.vertex"
            , errTest "bedrock_converse:amazon.m"
                "missing Bedrock signing-gateway url for 'bedrock_converse': set Secrets.bedrockGatewayUrl"
            , errTest "litellm:m" "missing LiteLLM proxy url: set Secrets.liteLlmBaseUrl"
            , errTest "ibm:granite-test" "missing watsonx settings: set Secrets.watsonx"
            , errTest "nope:m" "unknown provider 'nope'"
            ]
        , describe "credential-free providers resolve against empty secrets"
            [ test "ollama" <|
                \_ ->
                    Registry.init Registry.empty "ollama:local-test"
                        |> Result.map Api.toString
                        |> Expect.equal (Ok "ollama:local-test")
            , test "mock, at its default endpoint" <|
                \_ ->
                    Registry.init Registry.empty "mock:mock-llm-1"
                        |> Result.map
                            (Api.spec
                                { system = ""
                                , messages = []
                                , maxTokens = 1
                                , temperature = Nothing
                                , stopSequences = []
                                , idempotencyKey = Nothing
                                }
                                >> .url
                            )
                        |> Expect.equal (Ok "http://localhost:9000/v1/chat")
            ]
        , describe "model names containing colons survive parsing"
            [ test "openai:ft:gpt-test:custom" <|
                \_ ->
                    Registry.init fullSecrets "openai:ft:gpt-test:custom"
                        |> Result.map Api.toString
                        |> Expect.equal (Ok "openai:ft:gpt-test:custom")
            ]
        , describe "provider inference (mirrors langchain)"
            (List.map inferTest inferCases
                ++ [ test "bare model resolves through inference" <|
                        \_ ->
                            Registry.init fullSecrets "claude-sonnet-test"
                                |> Result.map Api.toString
                                |> Expect.equal (Ok "anthropic:claude-sonnet-test")
                   , test "uninferrable bare model errors" <|
                        \_ ->
                            Registry.init fullSecrets "mystery-model"
                                |> Expect.err
                   ]
            )
        ]


resolvesTest : String -> Test
resolvesTest provider =
    test provider <|
        \_ ->
            Registry.init fullSecrets (provider ++ ":test-model")
                |> Result.map (Api.identity >> .provider)
                |> Expect.equal (Ok provider)


errTest : String -> String -> Test
errTest spec expected =
    test spec <|
        \_ ->
            Registry.init Registry.empty spec
                |> Expect.equal (Err expected)


inferTest : ( String, Maybe String ) -> Test
inferTest ( model, expected ) =
    test ("infer " ++ model) <|
        \_ ->
            Registry.inferProvider model |> Expect.equal expected


inferCases : List ( String, Maybe String )
inferCases =
    [ ( "gpt-4o", Just "openai" )
    , ( "o1-mini", Just "openai" )
    , ( "o3", Just "openai" )
    , ( "chatgpt-4o-latest", Just "openai" )
    , ( "text-davinci-003", Just "openai" )
    , ( "claude-sonnet-4-5", Just "anthropic" )
    , ( "command-r-plus", Just "cohere" )
    , ( "accounts/fireworks/models/llama", Just "fireworks" )
    , ( "gemini-2.5-pro", Just "google_vertexai" )
    , ( "amazon.titan-text", Just "bedrock" )
    , ( "anthropic.claude-3-sonnet", Just "bedrock" )
    , ( "meta.llama3-70b", Just "bedrock" )
    , ( "mistral-large", Just "mistralai" )
    , ( "mixtral-8x7b", Just "mistralai" )
    , ( "deepseek-chat", Just "deepseek" )
    , ( "grok-4", Just "xai" )
    , ( "sonar-pro", Just "perplexity" )
    , ( "solar-pro", Just "upstage" )
    , ( "mystery-model", Nothing )
    ]

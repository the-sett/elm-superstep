module Superstep.Llm.Providers exposing
    ( BearerConfig
    , openAi, azureOpenAi, azureAi, groq, fireworks, deepSeek, xai, perplexity
    , openRouter, together, baseten, upstage, liteLlm, nvidia, meta, mistralAi
    , ollama, huggingFace
    , anthropic, anthropicBedrock, googleAnthropicVertex
    , googleGenAi, googleVertexAi
    , bedrockConverse, bedrock
    , cohere, ibm
    )

{-| One constructor per provider key in langchain's `init_chat_model`
registry — all 27 of them, each returning the same sealed `ChatModel`.

Constructors are thin: a Family A provider is a profile over
`Superstep.Llm.OpenAiCompat` (the Elm analogue of langchain's
`ChatDeepSeek(BaseChatOpenAI)` subclassing); the distinct protocols delegate
to their family codec with the right transport. Every config takes a base-URL
override (langchain precedent: `XAI_API_BASE` and friends), which is also how
the e2e matrix points real constructors at the emulation endpoints.

Default base URLs are believed correct as of this writing and are pinned by
the conformance tests — but providers move endpoints; verify against the
provider's docs when deploying (the override is the escape hatch).

Capability flags are coarse, provider-level defaults, not a per-model
database.


# The OpenAI-compatible fleet (Family A)

@docs BearerConfig
@docs openAi, azureOpenAi, azureAi, groq, fireworks, deepSeek, xai, perplexity
@docs openRouter, together, baseten, upstage, liteLlm, nvidia, meta, mistralAi
@docs ollama, huggingFace


# Anthropic Messages (Family B)

@docs anthropic, anthropicBedrock, googleAnthropicVertex


# Gemini generateContent (Family C)

@docs googleGenAi, googleVertexAi


# Bedrock Converse (Family D)

@docs bedrockConverse, bedrock


# One-offs (Family E)

@docs cohere, ibm

-}

import Superstep.Llm.Anthropic as Anthropic
import Superstep.Llm.Api exposing (ChatModel)
import Superstep.Llm.BedrockConverse as Converse
import Superstep.Llm.Cohere as CohereCodec
import Superstep.Llm.Gemini as Gemini
import Superstep.Llm.OpenAiCompat as Compat
import Superstep.Llm.Types as Types exposing (Capabilities)
import Superstep.Llm.Watsonx as WatsonxCodec


{-| The config shared by the simple bearer-token providers: the credential,
the model name, and an optional base-URL override.
-}
type alias BearerConfig =
    { apiKey : String
    , model : String
    , baseUrl : Maybe String
    }



-- CAPABILITY PRESETS ---------------------------------------------------------


fullCaps : Capabilities
fullCaps =
    { toolCalling = True, vision = True, structuredOutput = True, systemPrompt = True }


toolCaps : Capabilities
toolCaps =
    let
        base =
            Types.chatOnly
    in
    { base | toolCalling = True }



-- FAMILY A: THE OPENAI-COMPATIBLE FLEET --------------------------------------


bearer : String -> String -> Capabilities -> BearerConfig -> ChatModel
bearer provider defaultBaseUrl capabilities config =
    Compat.chatModel
        { provider = provider
        , baseUrl = Maybe.withDefault defaultBaseUrl config.baseUrl
        , chatPath = "/chat/completions"
        , auth = Compat.Bearer config.apiKey
        , extraHeaders = []
        , maxTokensField = "max_tokens"
        , capabilities = capabilities
        }
        config.model


{-| OpenAI (`api.openai.com`). Sends `max_completion_tokens` — current OpenAI
models reject the older `max_tokens` name the rest of the compat fleet uses.
-}
openAi : BearerConfig -> ChatModel
openAi config =
    Compat.chatModel
        { provider = "openai"
        , baseUrl = Maybe.withDefault "https://api.openai.com/v1" config.baseUrl
        , chatPath = "/chat/completions"
        , auth = Compat.Bearer config.apiKey
        , extraHeaders = []
        , maxTokensField = "max_completion_tokens"
        , capabilities = fullCaps
        }
        config.model


{-| Azure OpenAI: the same wire format at
`https://{resource}.openai.azure.com/openai/deployments/{deployment}/chat/completions?api-version=…`
with `api-key`-header auth. `model` names the deployment's model for identity
purposes; the deployment routes the request.
-}
azureOpenAi :
    { resource : String
    , deployment : String
    , apiVersion : String
    , apiKey : String
    , model : String
    , baseUrl : Maybe String
    }
    -> ChatModel
azureOpenAi config =
    Compat.chatModel
        { provider = "azure_openai"
        , baseUrl =
            Maybe.withDefault
                ("https://" ++ config.resource ++ ".openai.azure.com")
                config.baseUrl
        , chatPath =
            "/openai/deployments/"
                ++ config.deployment
                ++ "/chat/completions?api-version="
                ++ config.apiVersion
        , auth = Compat.Header "api-key" config.apiKey
        , extraHeaders = []
        , maxTokensField = "max_tokens"
        , capabilities = fullCaps
        }
        config.model


{-| Azure AI Foundry's model-inference endpoint
(`https://{resource}.services.ai.azure.com/models/chat/completions?api-version=…`).
-}
azureAi :
    { endpoint : String
    , apiVersion : String
    , apiKey : String
    , model : String
    }
    -> ChatModel
azureAi config =
    Compat.chatModel
        { provider = "azure_ai"
        , baseUrl = config.endpoint
        , chatPath = "/models/chat/completions?api-version=" ++ config.apiVersion
        , auth = Compat.Header "api-key" config.apiKey
        , extraHeaders = []
        , maxTokensField = "max_tokens"
        , capabilities = fullCaps
        }
        config.model


{-| Groq (`api.groq.com/openai/v1`).
-}
groq : BearerConfig -> ChatModel
groq =
    bearer "groq" "https://api.groq.com/openai/v1" toolCaps


{-| Fireworks AI (`api.fireworks.ai/inference/v1`).
-}
fireworks : BearerConfig -> ChatModel
fireworks =
    bearer "fireworks" "https://api.fireworks.ai/inference/v1" toolCaps


{-| DeepSeek (`api.deepseek.com/v1`).
-}
deepSeek : BearerConfig -> ChatModel
deepSeek =
    bearer "deepseek" "https://api.deepseek.com/v1" toolCaps


{-| xAI (`api.x.ai/v1`).
-}
xai : BearerConfig -> ChatModel
xai =
    bearer "xai" "https://api.x.ai/v1" toolCaps


{-| Perplexity (`api.perplexity.ai`). No tool calling.
-}
perplexity : BearerConfig -> ChatModel
perplexity =
    bearer "perplexity" "https://api.perplexity.ai" Types.chatOnly


{-| OpenRouter (`openrouter.ai/api/v1`).
-}
openRouter : BearerConfig -> ChatModel
openRouter =
    bearer "openrouter" "https://openrouter.ai/api/v1" toolCaps


{-| Together AI (`api.together.xyz/v1`).
-}
together : BearerConfig -> ChatModel
together =
    bearer "together" "https://api.together.xyz/v1" toolCaps


{-| Baseten (`inference.baseten.co/v1`).
-}
baseten : BearerConfig -> ChatModel
baseten =
    bearer "baseten" "https://inference.baseten.co/v1" toolCaps


{-| Upstage (`api.upstage.ai/v1`).
-}
upstage : BearerConfig -> ChatModel
upstage =
    bearer "upstage" "https://api.upstage.ai/v1" toolCaps


{-| A LiteLLM proxy: LiteLLM is itself an OpenAI-compatible gateway, so its
"implementation" is a profile pointed at your proxy's base URL.
-}
liteLlm : { baseUrl : String, apiKey : Maybe String, model : String } -> ChatModel
liteLlm config =
    Compat.chatModel
        { provider = "litellm"
        , baseUrl = config.baseUrl
        , chatPath = "/chat/completions"
        , auth =
            case config.apiKey of
                Just key ->
                    Compat.Bearer key

                Nothing ->
                    Compat.NoAuth
        , extraHeaders = []
        , maxTokensField = "max_tokens"
        , capabilities = toolCaps
        }
        config.model


{-| NVIDIA NIM (`integrate.api.nvidia.com/v1`).
-}
nvidia : BearerConfig -> ChatModel
nvidia =
    bearer "nvidia" "https://integrate.api.nvidia.com/v1" toolCaps


{-| Meta's Llama API OpenAI-compat endpoint (`api.llama.com/compat/v1`).
-}
meta : BearerConfig -> ChatModel
meta =
    bearer "meta" "https://api.llama.com/compat/v1" toolCaps


{-| Mistral (`api.mistral.ai/v1`). Chat Completions-shaped with small
provider deltas that do not affect plain chat.
-}
mistralAi : BearerConfig -> ChatModel
mistralAi =
    bearer "mistralai" "https://api.mistral.ai/v1" toolCaps


{-| A local (or remote) Ollama server via its OpenAI-compat endpoint;
defaults to `http://localhost:11434/v1`, no auth.
-}
ollama : { model : String, baseUrl : Maybe String } -> ChatModel
ollama config =
    Compat.chatModel
        { provider = "ollama"
        , baseUrl = Maybe.withDefault "http://localhost:11434/v1" config.baseUrl
        , chatPath = "/chat/completions"
        , auth = Compat.NoAuth
        , extraHeaders = []
        , maxTokensField = "max_tokens"
        , capabilities = toolCaps
        }
        config.model


{-| Hugging Face inference providers via the router's OpenAI-compat endpoint
(`router.huggingface.co/v1`).
-}
huggingFace : BearerConfig -> ChatModel
huggingFace =
    bearer "huggingface" "https://router.huggingface.co/v1" toolCaps



-- FAMILY B: ANTHROPIC MESSAGES ------------------------------------------------


{-| Anthropic (`api.anthropic.com/v1/messages`).
-}
anthropic : BearerConfig -> ChatModel
anthropic config =
    Anthropic.chatModel
        (Anthropic.Direct
            { baseUrl = Maybe.withDefault "https://api.anthropic.com" config.baseUrl
            , apiKey = config.apiKey
            }
        )
        config.model


{-| Claude on AWS Bedrock, through a SigV4-signing gateway (see
`Superstep.Llm.Anthropic` and the plan's Risks section).
-}
anthropicBedrock : { gatewayUrl : String, model : String } -> ChatModel
anthropicBedrock config =
    Anthropic.chatModel (Anthropic.Bedrock { gatewayUrl = config.gatewayUrl }) config.model


{-| Claude on Google Vertex AI (`…/publishers/anthropic/models/{m}:rawPredict`),
with a host-supplied OAuth bearer token.
-}
googleAnthropicVertex :
    { accessToken : String
    , project : String
    , location : String
    , model : String
    , baseUrl : Maybe String
    }
    -> ChatModel
googleAnthropicVertex config =
    Anthropic.chatModel
        (Anthropic.Vertex
            { baseUrl = vertexBaseUrl config.location config.baseUrl
            , accessToken = config.accessToken
            , project = config.project
            , location = config.location
            }
        )
        config.model



-- FAMILY C: GEMINI GENERATECONTENT --------------------------------------------


{-| Gemini via the Generative Language API
(`generativelanguage.googleapis.com`).
-}
googleGenAi : BearerConfig -> ChatModel
googleGenAi config =
    Gemini.chatModel
        (Gemini.GenAi
            { baseUrl = Maybe.withDefault "https://generativelanguage.googleapis.com" config.baseUrl
            , apiKey = config.apiKey
            }
        )
        config.model


{-| Gemini via Vertex AI, with a host-supplied OAuth bearer token.
-}
googleVertexAi :
    { accessToken : String
    , project : String
    , location : String
    , model : String
    , baseUrl : Maybe String
    }
    -> ChatModel
googleVertexAi config =
    Gemini.chatModel
        (Gemini.Vertex
            { baseUrl = vertexBaseUrl config.location config.baseUrl
            , accessToken = config.accessToken
            , project = config.project
            , location = config.location
            }
        )
        config.model


vertexBaseUrl : String -> Maybe String -> String
vertexBaseUrl location override =
    Maybe.withDefault ("https://" ++ location ++ "-aiplatform.googleapis.com") override



-- FAMILY D: BEDROCK CONVERSE ---------------------------------------------------


{-| AWS Bedrock's Converse API, through a SigV4-signing gateway (see
`Superstep.Llm.BedrockConverse`).
-}
bedrockConverse : { gatewayUrl : String, model : String } -> ChatModel
bedrockConverse config =
    Converse.chatModel
        { gatewayUrl = config.gatewayUrl, providerKey = "bedrock_converse" }
        config.model


{-| langchain's `bedrock` registry key: an alias for the Converse
implementation (the legacy invoke-model wire format is not ported), reported
as provider `"bedrock"`.
-}
bedrock : { gatewayUrl : String, model : String } -> ChatModel
bedrock config =
    Converse.chatModel
        { gatewayUrl = config.gatewayUrl, providerKey = "bedrock" }
        config.model



-- FAMILY E: ONE-OFFS -------------------------------------------------------------


{-| Cohere's v2 chat API (`api.cohere.com/v2/chat`).
-}
cohere : BearerConfig -> ChatModel
cohere config =
    CohereCodec.chatModel
        { baseUrl = Maybe.withDefault "https://api.cohere.com" config.baseUrl
        , apiKey = config.apiKey
        }
        config.model


{-| IBM watsonx.ai text chat. The IAM bearer token is host-supplied (and
refreshed by the host); `version` defaults to `"2024-05-31"`.
-}
ibm :
    { baseUrl : String
    , accessToken : String
    , projectId : String
    , model : String
    , version : Maybe String
    }
    -> ChatModel
ibm config =
    WatsonxCodec.chatModel
        { baseUrl = config.baseUrl
        , accessToken = config.accessToken
        , projectId = config.projectId
        , version = Maybe.withDefault "2024-05-31" config.version
        }
        config.model

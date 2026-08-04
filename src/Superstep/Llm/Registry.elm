module Superstep.Llm.Registry exposing
    ( Secrets, empty
    , init, inferProvider
    )

{-| The `init_chat_model` analogue: turn a langchain-style
`"provider:model"` string into a sealed `ChatModel`.

    Registry.init secrets "anthropic:claude-sonnet-4-5"
    Registry.init secrets "gpt-5.2"   -- provider inferred, as in langchain

This module is the **one sanctioned boundary where provider strings become
implementations** — the only place (outside tests) allowed to branch on
provider names. Missing configuration produces an `Err` naming exactly what
to set.

@docs Secrets, empty
@docs init, inferProvider

-}

import Dict exposing (Dict)
import Superstep.Llm.Api exposing (ChatModel)
import Superstep.Llm.Mock as Mock
import Superstep.Llm.Providers as Providers


{-| Everything the registry may need, all optional. `apiKeys` is keyed by
provider name (`"openai"`, `"groq"`, …); `baseUrls` optionally overrides any
provider's endpoint (which is how tests point real providers at emulation
endpoints). The record-valued fields configure the providers whose settings
are more than a key.
-}
type alias Secrets =
    { apiKeys : Dict String String
    , baseUrls : Dict String String
    , azureOpenAi : Maybe { resource : String, deployment : String, apiVersion : String }
    , azureAi : Maybe { endpoint : String, apiVersion : String }
    , vertex : Maybe { accessToken : String, project : String, location : String }
    , watsonx : Maybe { baseUrl : String, projectId : String, accessToken : String }
    , bedrockGatewayUrl : Maybe String
    , liteLlmBaseUrl : Maybe String
    }


{-| No configuration at all. Only `"mock:…"` and `"ollama:…"` (which need no
credential) resolve against it, and only with their default endpoints.
-}
empty : Secrets
empty =
    { apiKeys = Dict.empty
    , baseUrls = Dict.empty
    , azureOpenAi = Nothing
    , azureAi = Nothing
    , vertex = Nothing
    , watsonx = Nothing
    , bedrockGatewayUrl = Nothing
    , liteLlmBaseUrl = Nothing
    }


{-| Resolve `"provider:model"` (or a bare model name, via `inferProvider`)
to a `ChatModel`. Errors name the unknown provider or the missing secret.
-}
init : Secrets -> String -> Result String ChatModel
init secrets spec =
    parse spec
        |> Result.andThen
            (\( provider, model ) -> construct secrets provider model)


parse : String -> Result String ( String, String )
parse spec =
    case String.split ":" spec of
        [ bare ] ->
            case inferProvider bare of
                Just provider ->
                    Ok ( provider, bare )

                Nothing ->
                    Err
                        ("cannot infer a provider from model '"
                            ++ bare
                            ++ "'; use the 'provider:model' form"
                        )

        provider :: rest ->
            Ok ( provider, String.join ":" rest )

        [] ->
            Err "empty model specification"


{-| Guess the provider from a bare model name, mirroring langchain's
`_attempt_infer_model_provider` verbatim: `gpt-*`/`o1*`/`o3*`/`chatgpt*`/
`text-davinci*` → openai, `claude*` → anthropic, `command*` → cohere,
`accounts/fireworks*` → fireworks, `gemini*` → google\_vertexai,
`amazon.*`/`anthropic.*`/`meta.*` → bedrock, `mistral*`/`mixtral*` →
mistralai, `deepseek*` → deepseek, `grok*` → xai, `sonar*` → perplexity,
`solar*` → upstage.
-}
inferProvider : String -> Maybe String
inferProvider model =
    let
        lower =
            String.toLower model

        prefixed prefixes =
            List.any (\p -> String.startsWith p lower) prefixes
    in
    if prefixed [ "gpt-", "o1", "o3", "chatgpt", "text-davinci" ] then
        Just "openai"

    else if prefixed [ "claude" ] then
        Just "anthropic"

    else if prefixed [ "command" ] then
        Just "cohere"

    else if prefixed [ "accounts/fireworks" ] then
        Just "fireworks"

    else if prefixed [ "gemini" ] then
        Just "google_vertexai"

    else if prefixed [ "amazon.", "anthropic.", "meta." ] then
        Just "bedrock"

    else if prefixed [ "mistral", "mixtral" ] then
        Just "mistralai"

    else if prefixed [ "deepseek" ] then
        Just "deepseek"

    else if prefixed [ "grok" ] then
        Just "xai"

    else if prefixed [ "sonar" ] then
        Just "perplexity"

    else if prefixed [ "solar" ] then
        Just "upstage"

    else
        Nothing



-- CONSTRUCTION ----------------------------------------------------------------


construct : Secrets -> String -> String -> Result String ChatModel
construct secrets provider model =
    let
        override =
            Dict.get provider secrets.baseUrls

        withKey make =
            case Dict.get provider secrets.apiKeys of
                Just apiKey ->
                    Ok (make { apiKey = apiKey, model = model, baseUrl = override })

                Nothing ->
                    Err ("missing api key for '" ++ provider ++ "': set Secrets.apiKeys")
    in
    case provider of
        "mock" ->
            Ok
                (Mock.chatModel
                    { baseUrl = Maybe.withDefault "http://localhost:9000" override
                    , apiKey = Dict.get provider secrets.apiKeys
                    , model = model
                    }
                )

        "openai" ->
            withKey Providers.openAi

        "azure_openai" ->
            case ( secrets.azureOpenAi, Dict.get provider secrets.apiKeys ) of
                ( Just azure, Just apiKey ) ->
                    Ok
                        (Providers.azureOpenAi
                            { resource = azure.resource
                            , deployment = azure.deployment
                            , apiVersion = azure.apiVersion
                            , apiKey = apiKey
                            , model = model
                            , baseUrl = override
                            }
                        )

                ( Nothing, _ ) ->
                    Err "missing Azure OpenAI settings: set Secrets.azureOpenAi"

                ( _, Nothing ) ->
                    Err "missing api key for 'azure_openai': set Secrets.apiKeys"

        "azure_ai" ->
            case ( secrets.azureAi, Dict.get provider secrets.apiKeys ) of
                ( Just azure, Just apiKey ) ->
                    Ok
                        (Providers.azureAi
                            { endpoint = azure.endpoint
                            , apiVersion = azure.apiVersion
                            , apiKey = apiKey
                            , model = model
                            }
                        )

                ( Nothing, _ ) ->
                    Err "missing Azure AI settings: set Secrets.azureAi"

                ( _, Nothing ) ->
                    Err "missing api key for 'azure_ai': set Secrets.apiKeys"

        "groq" ->
            withKey Providers.groq

        "fireworks" ->
            withKey Providers.fireworks

        "deepseek" ->
            withKey Providers.deepSeek

        "xai" ->
            withKey Providers.xai

        "perplexity" ->
            withKey Providers.perplexity

        "openrouter" ->
            withKey Providers.openRouter

        "together" ->
            withKey Providers.together

        "baseten" ->
            withKey Providers.baseten

        "upstage" ->
            withKey Providers.upstage

        "litellm" ->
            case secrets.liteLlmBaseUrl of
                Just baseUrl ->
                    Ok
                        (Providers.liteLlm
                            { baseUrl = baseUrl
                            , apiKey = Dict.get provider secrets.apiKeys
                            , model = model
                            }
                        )

                Nothing ->
                    Err "missing LiteLLM proxy url: set Secrets.liteLlmBaseUrl"

        "nvidia" ->
            withKey Providers.nvidia

        "meta" ->
            withKey Providers.meta

        "mistralai" ->
            withKey Providers.mistralAi

        "ollama" ->
            Ok (Providers.ollama { model = model, baseUrl = override })

        "huggingface" ->
            withKey Providers.huggingFace

        "anthropic" ->
            withKey Providers.anthropic

        "anthropic_bedrock" ->
            withGateway secrets "anthropic_bedrock" model Providers.anthropicBedrock

        "google_anthropic_vertex" ->
            withVertex secrets model override Providers.googleAnthropicVertex

        "google_genai" ->
            withKey Providers.googleGenAi

        "google_vertexai" ->
            withVertex secrets model override Providers.googleVertexAi

        "bedrock_converse" ->
            withGateway secrets "bedrock_converse" model Providers.bedrockConverse

        "bedrock" ->
            withGateway secrets "bedrock" model Providers.bedrock

        "cohere" ->
            withKey Providers.cohere

        "ibm" ->
            case secrets.watsonx of
                Just w ->
                    Ok
                        (Providers.ibm
                            { baseUrl = w.baseUrl
                            , accessToken = w.accessToken
                            , projectId = w.projectId
                            , model = model
                            , version = Nothing
                            }
                        )

                Nothing ->
                    Err "missing watsonx settings: set Secrets.watsonx"

        unknown ->
            Err ("unknown provider '" ++ unknown ++ "'")


withGateway :
    Secrets
    -> String
    -> String
    -> ({ gatewayUrl : String, model : String } -> ChatModel)
    -> Result String ChatModel
withGateway secrets provider model make =
    case
        Dict.get provider secrets.baseUrls
            |> maybeOr secrets.bedrockGatewayUrl
    of
        Just gatewayUrl ->
            Ok (make { gatewayUrl = gatewayUrl, model = model })

        Nothing ->
            Err
                ("missing Bedrock signing-gateway url for '"
                    ++ provider
                    ++ "': set Secrets.bedrockGatewayUrl"
                )


withVertex :
    Secrets
    -> String
    -> Maybe String
    ->
        ({ accessToken : String, project : String, location : String, model : String, baseUrl : Maybe String }
         -> ChatModel
        )
    -> Result String ChatModel
withVertex secrets model override make =
    case secrets.vertex of
        Just v ->
            Ok
                (make
                    { accessToken = v.accessToken
                    , project = v.project
                    , location = v.location
                    , model = model
                    , baseUrl = override
                    }
                )

        Nothing ->
            Err "missing Vertex AI settings: set Secrets.vertex"


maybeOr : Maybe a -> Maybe a -> Maybe a
maybeOr fallback preferred =
    case preferred of
        Just _ ->
            preferred

        Nothing ->
            fallback

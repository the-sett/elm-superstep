module Superstep.Llm.Types exposing
    ( Identity, identityToString
    , Request, Message, Role(..)
    , Response, Usage, FinishReason(..)
    , Capabilities, chatOnly
    , Error(..), classify, errorToString
    )

{-| The provider-neutral chat types every `ChatModel` implementation maps its
wire format onto.

These are the normalization contract (the analogue of langchain-core's message
types): codecs translate their provider's request/response/error schemas into
these shapes, so application code — and the engine's failure-classification
path — is identical across all providers.

Tool calling is deliberately absent from v1 (see the plan, Phase 5): keeping
`Message` minimal keeps 27 provider codecs tractable.


# Identity

`Identity` is metadata, **never dispatch**. Its sanctioned consumers are
observability (trace lines, UI), cache/idempotency keys (a cached completion
must not survive a provider/model switch), registry round-tripping and test
assertions. No code outside `Superstep.Llm.Registry` and the test suite may
branch on it — behavioural variance belongs inside an implementation or in
`Capabilities`.

@docs Identity, identityToString


# Requests

@docs Request, Message, Role


# Responses

@docs Response, Usage, FinishReason


# Capabilities

@docs Capabilities, chatOnly


# Errors

@docs Error, classify, errorToString

-}

import Http
import Superstep.Node as Node


{-| Which implementation a sealed `ChatModel` is — e.g.
`{ provider = "anthropic", model = "claude-sonnet-4-5" }`. The `provider`
strings are langchain's registry keys. Metadata only; see the module doc.
-}
type alias Identity =
    { provider : String
    , model : String
    }


{-| Render an identity as a langchain-style `"provider:model"` string — the
inverse of `Superstep.Llm.Registry.init`.
-}
identityToString : Identity -> String
identityToString id =
    id.provider ++ ":" ++ id.model


{-| One chat-completion request. `idempotencyKey` should carry the scheduled
effect's deterministic idempotency key so server-side deduplication works
across retries.
-}
type alias Request =
    { system : String
    , messages : List Message
    , maxTokens : Int
    , temperature : Maybe Float
    , stopSequences : List String
    , idempotencyKey : Maybe String
    }


{-| One turn of the conversation.
-}
type alias Message =
    { role : Role
    , content : String
    }


{-| Who said a message. The system prompt is a separate `Request` field;
codecs place it wherever their wire format wants it (a `system` field, a
first message, a `system_instruction` block…).
-}
type Role
    = User
    | Assistant


{-| A successful completion: the generated text, the model that produced it
(as reported by the provider, falling back to the requested model when the
wire format omits it), token usage, and why generation stopped.
-}
type alias Response =
    { content : String
    , model : String
    , usage : Usage
    , finishReason : FinishReason
    }


{-| Token accounting for one call, normalized across the providers' several
namings (`prompt_tokens`/`completion_tokens`, `input_tokens`/`output_tokens`,
`promptTokenCount`/`candidatesTokenCount`, …).
-}
type alias Usage =
    { inputTokens : Int
    , outputTokens : Int
    }


{-| Why generation stopped, normalized across the providers' vocabularies
(`stop`/`end_turn`/`STOP`/`COMPLETE`…). `Other` carries any verbatim value a
codec does not recognize.
-}
type FinishReason
    = Stop
    | Length
    | ToolUse
    | Filtered
    | Other String


{-| What a provider can do, at provider-level granularity (coarse — not a
per-model database). This is the typed way to ask "can you do X?" instead of
branching on `Identity`.
-}
type alias Capabilities =
    { toolCalling : Bool
    , vision : Bool
    , structuredOutput : Bool
    , systemPrompt : Bool
    }


{-| A conservative baseline: plain chat with a system prompt, nothing else
promised. Providers override the flags they are known to support.
-}
chatOnly : Capabilities
chatOnly =
    { toolCalling = False
    , vision = False
    , structuredOutput = False
    , systemPrompt = True
    }


{-| How a call can fail: at the transport level, or with an API error response
(non-2xx status, with the message extracted from the provider's error schema).
-}
type Error
    = Transport Http.Error
    | ApiError { status : Int, message : String }


{-| Map a call failure onto the engine's `Node.FailureClass`, so the node's
pure `RetryPolicy` decides what happens next: 429 → `RateLimited`,
timeouts → `Timeout`, network errors and 5xx → `Transient`, everything
else → `Permanent`.
-}
classify : Error -> Node.FailureClass
classify error =
    case error of
        Transport Http.Timeout ->
            Node.Timeout

        Transport Http.NetworkError ->
            Node.Transient

        Transport (Http.BadUrl _) ->
            Node.Permanent

        Transport (Http.BadStatus _) ->
            Node.Transient

        Transport (Http.BadBody _) ->
            Node.Permanent

        ApiError { status } ->
            if status == 429 then
                Node.RateLimited

            else if status == 408 then
                Node.Timeout

            else if status >= 500 then
                Node.Transient

            else
                Node.Permanent


{-| Render a call failure as a human-readable message.
-}
errorToString : Error -> String
errorToString error =
    case error of
        Transport Http.Timeout ->
            "request timed out"

        Transport Http.NetworkError ->
            "network error"

        Transport (Http.BadUrl url) ->
            "bad url: " ++ url

        Transport (Http.BadStatus status) ->
            "unexpected status " ++ String.fromInt status

        Transport (Http.BadBody detail) ->
            "unexpected response body: " ++ detail

        ApiError { status, message } ->
            "api error " ++ String.fromInt status ++ ": " ++ message

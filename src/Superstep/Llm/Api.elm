module Superstep.Llm.Api exposing
    ( ChatModel, ChatModelCons, chatModel
    , call, spec, identity, capabilities, withModel, toString
    )

{-| The one interface every LLM provider implements, encoded with existential
types (see `Superstep.Existential`).

`ChatModel` is the Elm analogue of langchain's `BaseChatModel`: one abstract
operation (`call` ≈ `_generate`), an identity label (≈ `_llm_type`), and a
capability record standing in for "which optional hooks does this provider
support?". Each implementation's private configuration — an API key and base
URL here, a resource/deployment/api-version triple there, a gateway URL and
region elsewhere — lives in its own representation type, sealed away: two
`ChatModel`s built from wildly different configs are indistinguishable to the
code that holds them.

The interface deliberately exposes `spec` alongside `call`: `call` returns an
opaque `Task`, but `spec` returns the pure url/headers/body the call would
send — which is what makes every sealed provider golden-testable (and
debuggable) without HTTP.

`identity` is metadata, **never dispatch** — no code outside
`Superstep.Llm.Registry` and the tests may branch on it. See
`Superstep.Llm.Types` for the full stance.


# The sealed interface

@docs ChatModel, ChatModelCons, chatModel


# Using a model

@docs call, spec, identity, capabilities, withModel, toString

-}

import Superstep.Existential as E
import Superstep.Llm.Types as Types exposing (Capabilities, Identity, Request, Response)
import Superstep.Llm.Wire as Wire
import Task exposing (Task)


{-| A chat model with its implementation hidden. Obtain one from
`Superstep.Llm.Providers`, `Superstep.Llm.Registry` or `Superstep.Llm.Mock`.
-}
type ChatModel
    = ChatModel ChatModelIF


type alias ChatModelIF =
    { call : Request -> Task Types.Error Response
    , spec : Request -> Wire.Spec
    , identity : Identity
    , capabilities : Capabilities
    , withModel : String -> ChatModel
    }


{-| What an implementation supplies: the interface methods over its private
representation type `rep`. `rep` appears only here — never in `ChatModel` —
so it is existentially hidden once sealed.
-}
type alias ChatModelCons rep =
    { call : Request -> rep -> Task Types.Error Response
    , spec : Request -> rep -> Wire.Spec
    , identity : rep -> Identity
    , capabilities : rep -> Capabilities
    , withModel : String -> rep -> rep
    }


{-| Seal an implementation: its methods plus an initial representation.
State-updating methods (`withModel`) are re-sealed automatically via the
existential fixpoint.
-}
chatModel : ChatModelCons rep -> rep -> ChatModel
chatModel cons =
    E.impl ChatModelIF
        |> E.add (\rep request -> cons.call request rep)
        |> E.add (\rep request -> cons.spec request rep)
        |> E.add cons.identity
        |> E.add cons.capabilities
        |> E.wrap (\raise rep model -> cons.withModel model rep |> raise)
        |> E.map ChatModel
        |> E.init (\raise rep -> raise rep)


{-| Perform one chat completion.
-}
call : Request -> ChatModel -> Task Types.Error Response
call request (ChatModel model) =
    model.call request


{-| The pure half of `call`: the url, headers and body the request would be
sent with. For tests and debugging.
-}
spec : Request -> ChatModel -> Wire.Spec
spec request (ChatModel model) =
    model.spec request


{-| Which provider and model this is. Metadata, never dispatch.
-}
identity : ChatModel -> Identity
identity (ChatModel model) =
    model.identity


{-| What this provider can do (coarse, provider-level flags).
-}
capabilities : ChatModel -> Capabilities
capabilities (ChatModel model) =
    model.capabilities


{-| The same model handle pointed at a different model name.
-}
withModel : String -> ChatModel -> ChatModel
withModel name (ChatModel model) =
    model.withModel name


{-| The langchain-style `"provider:model"` string — the inverse of
`Superstep.Llm.Registry.init`.
-}
toString : ChatModel -> String
toString model =
    Types.identityToString (identity model)

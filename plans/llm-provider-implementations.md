# Plan: LLM provider implementations behind an existential `ChatModel` interface

Status: **implemented** (Phases 0–4; Phase 5 tool-calling remains the stretch goal)

Outcome notes: all 27 registry keys implemented across the five family codecs;
172 unit tests green including per-provider `Api.spec` goldens and verbatim
response/error captures; the browser e2e matrix runs the §20 workflow through
seven wire protocols (mock + one per family), in normal and FAIL_FIRST-retry
modes. Deviations from the original sketch, recorded below in place: providers
consolidated into one module, `spec` added to the interface, `identity` as one
field with the no-dispatch stance, v1 types without toolCalls fields.
Depends on: `LangGraph.Llm`, `LangGraph.Driver`, `Example.Host`, `mock-llm-server.py` (all landed)
References: `elm-oo-style/` (the existential pattern), `langchain/` checkout (the provider
registry and implementations we are porting the *shape* of)

## Goal

Support every LLM API in langchain's `init_chat_model` provider registry
(`langchain/libs/langchain_v1/langchain/chat_models/base.py`, `_BUILTIN_PROVIDERS` —
27 provider keys) behind **one** Elm interface, using the existential-type OO pattern
demonstrated in `elm-oo-style/src/elm/Scene/Spec.elm`, so that:

- application code (and `Example.Host`'s interpreter) holds a single `ChatModel` value
  and never knows which provider is behind it;
- each provider's private configuration (endpoint, auth scheme, api-version, deployment
  name, region, …) is existentially hidden in its own `rep` type — Azure's
  `{ resource, deployment, apiVersion, apiKey }` and Vertex's
  `{ accessToken, project, location }` never appear in any shared type;
- a `"provider:model"` string registry (the `init_chat_model` analogue) constructs any
  of them.

The pure engine (`LangGraph.Runtime`) and the loop (`LangGraph.Driver`) are untouched.
This plan only grows the interpreter side.

## The pattern (from `elm-oo-style`)

`Scene.Spec` shows the encoding. An interface is a record of functions sealed in an
opaque type; methods that "mutate" return the sealed type again via a `raise : rep -> sealed`
fixpoint; the tiny `Existential` module (`impl`/`add`/`wrap`/`map`/`init`, 31 lines) ties
the knot. The representation type parameter appears only in the constructor spec
(`SceneCons rep`), never in the interface — that is the existential.

Applied here:

```elm
module LangGraph.Llm.Api exposing (ChatModel(..), ChatModelIF, ChatModelCons, chatModel)

type ChatModel
    = ChatModel ChatModelIF

type alias ChatModelIF =
    { call : Request -> Task Error Response   -- the one abstract method (≈ BaseChatModel._generate)
    , spec : Request -> Wire.Spec             -- the pure half of call: url/headers/body (testing, debugging)
    , identity : Identity                     -- { provider, model } — metadata, NEVER dispatch (see below)
    , capabilities : Capabilities             -- tool-calling / vision / … flags
    , withModel : String -> ChatModel         -- functional setters re-seal via raise
    }

type alias ChatModelCons rep =
    { call : Request -> rep -> Task Error Response
    , spec : Request -> rep -> Wire.Spec
    , identity : rep -> Identity
    , capabilities : rep -> Capabilities
    , withModel : String -> rep -> rep
    }

chatModel : ChatModelCons rep -> rep -> ChatModel
chatModel cons =
    E.impl ChatModelIF
        |> E.add (\rep request -> cons.call request rep)
        |> E.add (\rep request -> cons.spec request rep)
        |> E.add cons.identity
        |> E.add cons.capabilities
        |> E.wrap (\raise rep m -> cons.withModel m rep |> raise)
        |> E.map ChatModel
        |> E.init (\raise rep -> raise rep)
```

### Identity is metadata, never dispatch

The existential seal erases the implementation type completely — no downcast, no
reflection. Any introspection must be a deliberately drilled peephole, and
`identity : { provider : String, model : String }` is the minimal one. Its sanctioned
consumers are:

- **observability** — trace lines, `EffectFailed` reasons, the Host UI;
- **cache/idempotency keys** — a cached completion must never be replayed across a
  provider/model switch (langchain's cache keys include `_llm_type` for the same
  reason);
- **registry round-tripping** — `Api.toString = provider ++ ":" ++ model` inverts
  `Registry.init`, for config persistence and checkpoint audit;
- **test assertions** — the conformance suite has no other way to ask what it holds.

**Rule: no code branches on `identity` outside `LangGraph.Llm.Registry` and tests.**
`if identity.provider == "anthropic" then …` in application or library code is
downcasting by string — it defeats the pattern and reintroduces exactly the leak
langgraph's `_should_bind_tools` suffers from. Behavioural variance belongs *inside*
an implementation or in `capabilities` (the typed way to ask "can you do X?" instead
of "who are you?"). The registry is the one boundary where strings are supposed to
become implementations. This rule is part of the conformance review checklist below.

`spec` exists for the same reason the Driver separates `plan` from its `Cmd` shell:
`call` is opaque (a `Task` cannot be inspected in elm-test), so the pure
url/headers/body construction is exposed through the interface, making every sealed
provider golden-testable without HTTP.

Deliberately mirrors langchain's template-method design: langchain's `BaseChatModel`
has exactly two abstract members (`_generate`, `_llm_type`) plus overridable hooks;
ours has `call` + `provider`, with `capabilities` standing in for the hook-availability
question ("does this model support bind_tools?").

`Existential.elm` (31 lines) is vendored from `elm-oo-style` into
`src/LangGraph/Internal/Existential.elm` with attribution.

## What langchain teaches us about the fleet

Verified from the `langchain/` checkout:

- The registry has **27 provider keys**. Only ~11 packages live in the monorepo;
  the rest (AWS, Google, Cohere, Azure AI, IBM, NVIDIA, …) are separate repos —
  but the registry pins every key to a package + class name.
- **Most providers are one wire format.** `ChatDeepSeek`, `ChatXAI`,
  `AzureChatOpenAI` literally subclass `BaseChatOpenAI`; Groq, Fireworks,
  Perplexity, OpenRouter, Together, NVIDIA, Upstage, Baseten, LiteLLM and
  HuggingFace's router all speak OpenAI Chat Completions with a different base
  URL/auth. The Elm analogue of "subclass BaseChatOpenAI" is **one codec module
  parameterized by a provider profile**.
- The genuinely distinct wire protocols are few: Anthropic Messages, Google Gemini
  `generateContent`, AWS Bedrock Converse, Cohere v2 chat, IBM watsonx.
- Provider differences that leak in practice (seen in langgraph's own code): tool
  schema shape (OpenAI nested `function` object vs Anthropic flat `name`/`input_schema`),
  message content-block formats, capability variance. Our normalized `Request`/`Response`
  must absorb exactly these.

## Wire-format families

| Family | Wire format | Provider keys (registry names) |
|---|---|---|
| **A. OpenAI Chat Completions** | `POST …/chat/completions` | `openai`, `azure_openai`, `groq`, `fireworks`, `deepseek`, `xai`, `perplexity`, `openrouter`, `together`, `baseten`, `upstage`, `litellm`, `nvidia`, `meta`, `mistralai`†, `ollama`†, `huggingface`†, `azure_ai`† |
| **B. Anthropic Messages** | `POST …/v1/messages` | `anthropic`, `anthropic_bedrock`‡, `google_anthropic_vertex`‡ |
| **C. Gemini generateContent** | `POST …/models/{m}:generateContent` | `google_genai`, `google_vertexai`‡ |
| **D. Bedrock Converse** | `POST …/model/{m}/converse` | `bedrock_converse`, `bedrock` (alias to Converse; legacy invoke-model is out of scope) |
| **E. One-offs** | provider-specific | `cohere` (v2/chat), `ibm` (watsonx ml/v1) |

† compat-with-deltas: same shape, small documented deviations (Mistral's `tool_choice`
enum and extra params; Ollama exposes both a native `/api/chat` and an OpenAI-compat
`/v1` — we use the compat endpoint first, native later only if a capability demands it;
HuggingFace via `router.huggingface.co`'s OpenAI-compat endpoint; Azure AI Foundry's
inference API is OpenAI-shaped with its own auth/versioning).
‡ same *body* as its family, different *transport/auth* (Bedrock, Vertex) — body codec
is shared, the transport lives in the provider's `rep`.

Coverage arithmetic: A ≈ 18 keys, B = 3, C = 2, D = 2, E = 2 → all 27, with only
**five body codecs** to write and test.

## Module layout

```
src/LangGraph/Existential.elm               vendored combinators from elm-oo-style (~31 lines)
src/LangGraph/Llm/Api.elm                   ChatModel interface + constructor + accessors (above)
src/LangGraph/Llm/Types.elm                 neutral Identity/Request/Message/Response/Usage/
                                            FinishReason/Error/Capabilities + classify
                                            (lifted out of LangGraph.Llm)
src/LangGraph/Llm/Wire.elm                  Spec { url, headers, body } + the one HTTP shell
                                            (Http.task + stringResolver) shared by all codecs
src/LangGraph/Llm/OpenAiCompat.elm          Family A codec engine, parameterized by Profile:
                                              { provider, baseUrl, chatPath, auth, headers, caps }
src/LangGraph/Llm/Anthropic.elm             Family B body codec + transport variants
src/LangGraph/Llm/Gemini.elm                Family C body codec + transport variants
src/LangGraph/Llm/BedrockConverse.elm       Family D body codec (transport: see Risks/SigV4)
src/LangGraph/Llm/Cohere.elm                Family E
src/LangGraph/Llm/Watsonx.elm               Family E
src/LangGraph/Llm/Providers.elm             ONE module, one constructor per registry key
                                            (Family A constructors are ~10 lines each — a
                                            profile + a config record). 27 files of Java-style
                                            ceremony traded for one documented module.
src/LangGraph/Llm/Registry.elm              init : Secrets -> String -> Result String ChatModel
                                            + inferProvider (gpt-*→openai, claude*→anthropic,
                                            command*→cohere, gemini*→google_vertexai,
                                            amazon./anthropic./meta.*→bedrock, mistral/mixtral*→
                                            mistralai, grok*→xai, sonar*→perplexity, solar*→
                                            upstage, …) mirroring langchain's
                                            _attempt_infer_model_provider verbatim
src/LangGraph/Llm/Mock.elm                  the existing mock /v1/chat protocol as the first
                                            ChatModel implementation (refactored from LangGraph.Llm)
```

The old `LangGraph.Llm` module is removed outright (this repo has no external users;
no deprecation alias needed). `Example.Host` switches its interpreter to take a
`ChatModel` value, so swapping provider = one config line or one registry string.
Every real-provider config accepts a `baseUrl`-style override (langchain precedent:
`XAI_API_BASE` etc.), which is also how the e2e matrix points real provider
constructors at the emulation endpoints.

## Normalized types (v1 scope)

- `Identity`: `{ provider : String, model : String }` — one field, one stance (above).
- `Request`: system, messages (User/Assistant), maxTokens, temperature, stopSequences,
  idempotencyKey. **Tool calling is scoped to Phase 5**, including any `toolCalls`
  fields on messages — v1 types stay minimal so 27 codecs stay tractable; Phase 5
  extends `Message`/`Response` and every codec together.
- `Response`: content, model, usage `{ inputTokens, outputTokens }`, finishReason
  (normalized enum: Stop | Length | ToolUse | Filtered | Other String — providers
  disagree here; the codec maps).
- `Error` + `classify : Error -> Node.FailureClass` stay the engine bridge. Each codec
  maps its provider's error *schema* (OpenAI `{"error":{"message","type","code"}}`,
  Anthropic `{"type":"error","error":{…}}`, Gemini `{"error":{"code","status"}}`, …)
  into the shared `Error`, so 429/5xx/timeout classification is uniform.
- `Capabilities`: `{ toolCalling, vision, structuredOutput, systemPrompt : Bool }` —
  static per provider/model family, honest defaults, refined per model later.

## Testing strategy (the `standard-tests` analogue)

elm-test cannot perform HTTP, so the conformance seam is the **codec**, exactly like
the existing `LlmProtocolTests`:

1. **Conformance suite** (`tests/ProviderConformanceTests.elm`): a generic
   `conform : Fixture -> List Test` applied to every provider —
   `Api.spec` goldens (url + headers + body through the *sealed* interface, so auth
   schemes and URL construction are pinned per provider), response-decode goldens,
   error-decode → `classify` goldens, usage normalization, capability sanity. Adding
   a provider without a fixture pack fails review by construction.
   **Review checklist rule: no branching on `identity` outside `Registry` and tests**
   (see "Identity is metadata, never dispatch").
2. **Fixture packs are verbatim captures** from the emulated endpoints (curl → paste),
   never hand-typed, same discipline that caught drift in `HostProtocolTests`.
3. **Mock server grows per-family emulation endpoints** in `mock-llm-server.py`:
   `/openai/v1/chat/completions`, `/anthropic/v1/messages`,
   `/gemini/v1beta/models/{m}:generateContent`, `/bedrock/model/{m}/converse`,
   `/cohere/v2/chat`, `/watsonx/ml/v1/text/chat` — each answering in its provider's
   *real* response schema (including its real error schema for the failure-injection
   modes). `FAIL_FIRST`/`FAIL_RATE` keep working per endpoint.
4. **e2e matrix**: `e2e-host.js` gains a provider parameter; the chromium run executes
   the research workflow once per implemented *family* (mock endpoints, no real keys),
   normal mode + `EXPECT_RETRIES=1` mode. Real-key smoke tests stay out of CI
   (documented manual script instead).
5. Docs: every new exposed module fully doc-commented; `elm-application.json` and
   `check.sh` updated per phase; `elm-doc-preview` must stay clean.

## Phases

**Phase 0 — Interface core** (~2 days)
Vendor `Existential`, write `Llm.Api`, extract `Llm.Types`, refactor the current mock
client into `Llm.Mock` (first `ChatModel`), switch `Example.Host` to hold a `ChatModel`,
conformance harness skeleton, registry skeleton with `mock:` provider.
*Accept:* all existing tests + both e2e modes green with Host running on `ChatModel`.

**Phase 1 — Flagship distinct protocols** (~4 days)
`OpenAiCompat` engine + `Provider.OpenAi`; `Anthropic` codec + `Provider.Anthropic`;
`Gemini` codec + `Provider.GoogleGenAi`. Three emulation endpoints, three fixture packs,
e2e matrix over the three families + mock.
*Accept:* conformance suite green for 4 providers; e2e matrix green; swapping provider
in Host config exercises each wire format end to end.

**Phase 2 — The OpenAI-compatible fleet** (~4 days, ~0.25 day each)
Thin `Provider.*` modules over `OpenAiCompat` profiles: `azure_openai` (URL scheme,
`api-key` header, api-version), `groq`, `fireworks`, `deepseek`, `xai`, `perplexity`,
`openrouter`, `together`, `baseten`, `upstage`, `litellm`, `nvidia`, `meta`,
`mistralai` (delta quirks), `ollama` (compat endpoint), `huggingface` (router),
`azure_ai` (delta quirks). Each: profile + quirks + fixture pack. Base URLs verified
against provider docs at implementation time (they go stale).
*Accept:* conformance green for all Family A keys; at least one non-OpenAI profile
(Azure, for its auth/URL divergence) added to the e2e matrix.

**Phase 3 — Enterprise transports** (~5 days)
`google_vertexai` + `google_anthropic_vertex` (OAuth bearer supplied by host config —
token *refresh* is explicitly the host's job, the rep just holds the current token and
`withAccessToken` re-seals); `bedrock_converse` + `bedrock` (see SigV4 risk — gateway
transport); `cohere`; `ibm` (IAM token, same host-supplied stance as Vertex).
*Accept:* conformance green for all 27 keys; Bedrock/Vertex e2e via emulated endpoints
with static test tokens.

**Phase 4 — Registry + docs** (~1.5 days)
`Registry.init secrets "provider:model"` covering all keys, `inferProvider` heuristics,
error messages naming the missing secret; README provider table; doc-preview clean.
*Accept:* a Host demo switch driven purely by a registry string.

**Phase 5 — Tool-calling normalization** (stretch, ~4 days)
Neutral `ToolSpec`/`ToolCall`/`ToolResult` in `Llm.Types`; per-family encodings (OpenAI
nested function objects with JSON-*string* arguments; Anthropic `tool_use`/`tool_result`
content blocks with JSON *objects*; Gemini `functionDeclarations`/`functionCall`).
This is precisely the difference langgraph's `_should_bind_tools` has to sniff around —
normalizing it is the highest-value cross-provider feature after plain chat.

Total: ~16.5 days sequential; Phases 1–3 parallelize well per-family if split across
contributors.

## Risks and honest constraints

- **AWS SigV4 (Bedrock).** Request signing needs HMAC-SHA256 over a canonical request.
  Pure-Elm signing is possible (~vendored SHA-256/HMAC) but pointless for browser hosts:
  Bedrock has no CORS support and shipping AWS secret keys to a browser is wrong anyway.
  Decision: `BedrockConverse`'s transport targets a **signing gateway** (rep holds
  `{ gatewayUrl, region, modelId }`); a ~40-line reference proxy is added next to
  `mock-llm-server.py`. Direct SigV4 from a non-browser Elm host can be a later add-on.
- **OAuth (Vertex, watsonx).** Token acquisition/refresh is delegated to the host
  (config value or gateway); the provider rep holds a bearer token and re-seals on
  update. No OAuth dance in library code.
- **Browser CORS generally.** Anthropic supports direct browser calls (opt-in header
  `anthropic-dangerous-direct-browser-access`), Google GenAI supports CORS, OpenAI does
  not. This does not block the plan: all CI/e2e traffic goes through the emulation
  endpoints, and production browser apps should use a relay for key hygiene regardless.
  The provider table in the README will carry a "browser-direct?" column.
- **Streaming (SSE) is out of scope.** `elm/http` Tasks cannot consume server-sent
  events incrementally; streaming would need ports. Deferred with rationale, not
  designed around.
- **API drift.** Fixture packs are dated and regenerated by script
  (`capture-fixtures.sh` hitting the emulation endpoints); real-API divergence is
  caught by the manual smoke script, not CI.
- **Registry keys vs reality.** `bedrock` maps to the Converse implementation
  (langchain's legacy invoke-model path is not ported); `litellm` is itself a proxy,
  so its "implementation" is just a Family A profile pointed at the LiteLLM server.

## Non-goals

- Embeddings, image generation, rerankers (langchain's other integration surfaces).
- Reproducing LangChain's callback/tracing machinery — `RuntimeEvent`s already cover
  observability at the engine level.
- Per-model capability database (langchain's `model-profiles`); a coarse per-provider
  `Capabilities` record suffices until something consumes finer data.

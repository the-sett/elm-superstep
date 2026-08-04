# Plan: transform the implementation into a general compute-graph runtime

Status: **implemented**

Outcome notes: all eight phases landed. Every join/lineage pin survived the
engine port (`EngineJoinTests`/`EngineSpawnTests`), the general model gained
its own pins (`EngineLifecycleTests`: routing, publish, timers, `Listening`,
dispositions, re-arm semantics), replay determinism is pinned in
`PersistenceTests`, and both browser e2e matrices (7 providers, normal +
FAIL_FIRST) pass on the new engine. `LangGraph.*` is deleted. Deviations
recorded during implementation: the event queue forces an `event` parameter
onto `Execution` (the design sketch's three-parameter signature cannot hold a
typed queue); suspension/failure are dispositions rather than `Control`
actions; `Reduction` carries `timers` alongside `effects`; re-arming a
`TimerId` replaces the pending timer with a superseded-token-stale rule
(found by writing `Example.Monitor`); effects emitted by a `RemainActive`
node are awaited (acked by the host), not fire-and-forget — fire-and-forget
only happens on completion.
Design source: `graph-general.md` (design direction update)
Predecessors: `langgraph-design.md` (original design), `plans/llm-provider-implementations.md` (implemented)

## The shift, in one paragraph

The codebase currently reads as "LangGraph in Elm, with an LLM layer": the
`LangGraph.*` namespace, one-shot task nodes (`onStart`/`onEvent`/`onResume`),
completion-driven edges, and a workflow-shaped lifecycle. `graph-general.md`
moves the centre of gravity: the runtime is a **general event-driven compute
graph** — the reification of an Elm program's implicit `Msg`/`update`/`Cmd`
graph — and LLM support becomes one optional library *consuming* the graph API.
Nodes become event reducers (transient or long-lived), edges gain event
routing, executions gain a persistent event queue and may run indefinitely,
and every mechanism we already trust (supersteps, channel commit, joins,
lineage, deterministic ids, checkpoints, the outbox) carries over intact
(§17 of the design). The decisive test: **the runtime must be equally credible
with no model call anywhere in the program** — so the flagship example becomes
a document-processing pipeline, and the research workflow becomes "one branch
of the design space".

## Grounding audit (what the code says today)

- `src/LangGraph/Runtime.elm` is 1841 lines — the engine rework is the big
  line item. `LangGraph.Graph` (DSL+compile) is 1078.
- The old node model (`Node.node`/`withOnEvent`/`NodeResult`) is consumed
  outside core by exactly five files: `Example.Research`, `DriverTests`,
  `GraphTests`, `JoinFixTests`, `MapReduceTests`. Contained blast radius.
- `CachePolicy` is declared on nodes but **never consulted by the engine** —
  dead surface; the transformation drops it rather than ports it.
- `RuntimeInput.Tick Int` exists but is a no-op in `reduce` — replaced by the
  real timer model below.
- 172 tests across 10 files; the engine-semantics pins live in
  `JoinFixTests` (426 lines), `MapReduceTests`, `RuntimeTests`, `GraphTests`.
- The `LangGraph.Llm.*` fleet (interface, 5 codecs, 27 providers, registry,
  mock) is already cleanly *above* the engine — it moves namespace unchanged.

## Target architecture

The design's package split (§15) expressed as module namespaces in this
single-application repo, dependency direction strictly upward:

```
Graph                 definition DSL + compile/validate        (graph-core)
Graph.Node            event-reducer node model                 (graph-core)
Graph.Edge            edge taxonomy                            (graph-core)
Graph.Channel         state channels + combining strategies    (graph-core)
Graph.Id              deterministic identifiers                (graph-core)
Graph.Runtime         Execution, scheduler, reduce             (graph-runtime)
Graph.Persistence     checkpoints, event log, replay, fork     (graph-persistence)
Graph.Trace           trace projection                         (graph-runtime)
Graph.Visualise       mermaid/dot with edge-kind styling       (graph-core)
Graph.Task            one-shot workflow conveniences           (workflow layer)
Graph.Driver          Cmd/Task host loop + timers              (graph-host-elm)
Graph.Existential     OO interface combinators (unchanged)
Graph.Llm             LLM node builders (chatNode, …)          (graph-llm)
Graph.Llm.Api/…       ChatModel + codecs + providers + registry (moved verbatim)
```

Naming divergence from the design's sketch, with rationale: the design lists
`Graph.Reducer`, but under the new model *nodes* are reducers too — the state
side is renamed **`Graph.Channel`** to kill the ambiguity. `Graph.Scheduler`
stays internal to `Graph.Runtime` unless size forces a split. The repo
directory keeps its name; the README acknowledges the LangGraph heritage while
stating the general thesis.

## Old → new module map

| Today | Becomes | Nature of change |
| --- | --- | --- |
| `LangGraph.Id` | `Graph.Id` | rename; + `TimerId`; barrier/branch/effect ids unchanged |
| `LangGraph.Reducer` | `Graph.Channel` | rename (see above); mechanics unchanged |
| `LangGraph.Node` | `Graph.Node` | **rewritten**: event-reducer model (below) |
| `LangGraph.Edge` | `Graph.Edge` | **extended**: edge taxonomy incl. routing |
| `LangGraph.Graph` | `Graph` | DSL renamed/extended (`route`, `fork`); compile/validate extended |
| `LangGraph.Runtime` | `Graph.Runtime` | **rewritten around the old core**: queue, recipients, dispositions; supersteps/joins/commit ported |
| `LangGraph.Persistence` | `Graph.Persistence` | extended: scheduler split, event queue, event log |
| `LangGraph.Trace` / `.Visualise` | `Graph.Trace` / `.Visualise` | updated for new events/edge kinds |
| `LangGraph.Driver` | `Graph.Driver` | ported; + timer realization |
| `LangGraph.Existential` | `Graph.Existential` | rename only |
| — | `Graph.Task` | **new**: the old one-shot model rebuilt as a library |
| `LangGraph.Llm.*` (12 modules) | `Graph.Llm.*` | namespace move, wire code untouched |
| — | `Graph.Llm` (builders) | **new**: `chatNode`/`structuredOutputNode` conveniences |
| `Example.Research` | `Example.Research` | rewritten on `Graph.Task` + `Graph.Llm` builders |
| — | `Example.Pipeline` | **new flagship**: document pipeline, zero LLM imports |
| — | `Example.Monitor` | **new**: long-lived node + routing + timers |
| `Example.Host` / `Example.OpenAi` | same | import churn only |

`mock-llm-server.py`, `e2e-host.js`, `host.sh`, `ask-openai.js`: unchanged
except where module names surface (none do — they see HTTP and the built JS).

## The semantic transformations

### 1. Nodes: one-shot tasks → event reducers (§5)

```elm
type alias Node nodeId state update event effect =
    { id : nodeId
    , receive : RuntimeEvent event -> NodeContext nodeId state -> NodeReaction nodeId update effect
    }

type RuntimeEvent event
    = Activated                     -- was: onStart
    | External event                -- routed external/internal events (new)
    | EffectCompleted EffectId event -- was: onEvent, correlated
    | TimerElapsed TimerId          -- new
    | Resumed Json.Decode.Value     -- was: onResume

type alias NodeReaction nodeId update effect =
    { updates : List update
    , effects : List effect
    , control : List (Control nodeId)
    , disposition : NodeDisposition
    }

type Control nodeId
    = Activate nodeId | Deactivate nodeId
    | Spawn nodeId Json.Decode.Value      -- was: Directive.Send
    | Publish event                        -- internal event → routing (new)
    | Suspend Node.Interrupt               -- was: NodeInterrupted
    | Fail NodeFailure                     -- was: NodeFailed
    | RequestTimer TimerId Int             -- new (delay ms; host realizes)

type NodeDisposition
    = RemainActive | BecomeInactive | CompleteActivation
```

What carries over: `NodeFailure`/`FailureClass`, `RetryPolicy`
(**kept in core** as optional per-node config — transient failures are
domain-neutral and the engine's retry machinery is battle-tested; a `Fail`
with a retryable class re-activates the same instance with attempt+1, exactly
today's semantics), `Interrupt`/`ResumePolicy`. Dropped: `CachePolicy`
(audited dead), `EventHandling`/`EventRejection` (subsumed: a reducer that
ignores an event returns an empty reaction), `Directive`/`NodeResult`
(subsumed by `Control`/`NodeReaction`).

### 2. Edges: taxonomy (§6)

```elm
type EdgeDefinition nodeId state event
    = Control …        -- after / when / otherwise / select groups (today's edges)
    | Route (event -> Bool) nodeId String   -- deliver matching events (label for viz)
    | ForkEdge nodeId (List nodeId)         -- explicit fan-out (today: implicit via multi-connect)
    | Terminal …                            -- endAt / endWhen (unchanged)
-- joins stay a separate JoinDefinition, as today
```

`Graph.route` delivers `External`/`Publish`ed events to **active instances**
of the target node (predicates, like today's conditional edges — visualised
by label). Routing-that-activates and data-dependency edges
(`whenAvailable`, §6.3) are **staged, not v1** — the design explicitly
permits this ("a first implementation may support primarily control edges,
forks and joins").

### 3. Execution: application state / scheduler split + event queue (§7)

```elm
type alias Execution nodeId state effect =
    { executionId : ExecutionId
    , graphVersion : GraphVersion
    , applicationState : state
    , scheduler : SchedulerState nodeId effect
    , checkpoint : Maybe CheckpointId
    }

type alias SchedulerState nodeId effect =
    { active : Dict String (NodeRuntime nodeId)   -- incl. long-lived instances
    , eventQueue : List (Envelope …)              -- NEW: persistent, FIFO
    , pendingEffects : Dict String (PendingEffect nodeId effect)
    , pendingTimers : Dict String (PendingTimer nodeId)
    , barriers, interrupts, superstep, status, history …
    }
```

Today's `runnable`/`running`/`waiting` dicts merge into `active` with a
per-instance `NodeRuntime` (activation, lineage, attempt, awaiting-set,
disposition). The queue is the semantic core of the reframing: one
`RuntimeInput` per `reduce` call enqueues; `Publish` appends internally; the
reduction drains FIFO until quiescent (bounded by `RuntimeLimits`).

### 4. Reduction pipeline (§8) — a re-plumbing, not a rewrite

`enqueue → select recipients → evaluate reducers → combine updates → apply
control → advance barriers → drain queue → quiesce`. Recipient selection
sources: owning effect id, interrupt id, timer id, route predicates, spawn
targets. **Ported intact from the old engine**: snapshot isolation and
channel commit, join barriers keyed by lineage with all fire policies and
failure policies, `Spawn` map-reduce grouping, deterministic id derivation,
terminal-execution protection (invariant 17), runtime limits. Determinism
rules pinned by test: FIFO queue order; recipients in canonical order
(definition order, then activation id); same input order ⇒ identical
reduction.

### 5. Lifecycle: finite *or* ongoing (§16.4)

New status distinction: `Listening` — alive and quiescent with long-lived
instances (or open routes) awaiting external events — versus today's
`WaitingForEffects` (pending correlated work) and `Completed`. Precise
termination rule: an execution **completes** only when the active set, event
queue, pending effects, pending timers, interrupts and barriers are all
empty (or an explicit terminal edge ends the last branch). A `RemainActive`
node therefore keeps a server-shaped execution alive indefinitely —
`CancelExecution` and `Deactivate` are the exits.

Join/disposition rule (must be pinned): a branch satisfies a barrier only on
**activation completion** (`CompleteActivation` disposition or a terminal
edge). A `RemainActive` node processing events never trips a join; `Fail`
feeds join failure policies exactly as today.

### 6. Timers, first-class

`Control.RequestTimer` → `Reduction.timers : List (ScheduledTimer nodeId)` →
`Graph.Driver` sleeps → `RuntimeInput` `TimerFired TimerId` → `TimerElapsed`
delivered to the owning instance. `Tick` is deleted. Retry *backoff* keeps
its current Driver-side implementation in v1 (blast-radius control); folding
backoff onto engine timers is a recorded follow-up.

## Settled design decisions

1. **Retry policy stays core** (rationale above); `Graph.Task` re-exposes it
   ergonomically. `CachePolicy` is dropped.
2. **`Graph.Task` recovers the old model as a library** — the strongest proof
   that one-shot workflow nodes are a special case: `Task.node { run :
   ctx -> TaskStep … }` compiles to a `receive` handling
   `Activated`/`EffectCompleted`/`Resumed` with `CompleteActivation`
   dispositions. `Graph.after`/`when`/`otherwise`/`approval` live here.
3. **Routing by predicate** (`event -> Bool`) with a display label — same
   trade-off as today's conditional edges (functions aren't inspectable;
   labels visualise).
4. **`Publish` flows through routes** like external events, within the same
   reduction, bounded by limits (a cycle of publishes hits
   `maxNodeEvaluationsPerReduction`, loudly).
5. **`Graph.Llm` node builders land now** (deferred from the provider plan;
   §11 makes them the point): `chatNode`/`structuredOutputNode` take
   injection functions (`toEffect : Llm.Request -> effect`, `fromEvent :
   event -> Maybe result`) and compile to ordinary nodes — "LLM support
   consumes the graph API. It does not define the graph API."
6. **Replay taxonomy (§12) staged**: v1 ships state restoration, forking, and
   event replay (persist the ordered external-input log alongside
   checkpoints; `replay : CompiledGraph -> Checkpoint -> List RuntimeInput ->
   …` is nearly free given engine determinism). Exact replay (recorded effect
   results) and re-execution branching are recorded follow-ups.
7. **Deleted, not aliased**: `LangGraph.*` disappears entirely at the end;
   this repo has no external users. Old plan documents stay as history.
8. **Out of scope, unchanged from before**: streaming (needs ports),
   `whenAvailable` data-dependency edges, distributed hosts, graph migration.

## Phases

**Phase 0 — Scaffold + pin current behaviour** (~0.5d)
Freeze a green baseline (all 172 tests, both e2e matrices). Create `Graph.*`
skeleton alongside `LangGraph.*` (coexistence keeps every commit green).
*Accept:* baseline recorded; empty new namespace compiles.

**Phase 1 — graph-core** (~2d)
`Graph.Id` (+`TimerId`), `Graph.Channel`, `Graph.Node` (new model),
`Graph.Edge` (taxonomy), `Graph` DSL + compile/validate (adds `route`,
`fork`, keeps `startAt`/`connect`/`branch`/`join*`/`endAt`; validation adds
route-target existence, fork wellformedness), `Graph.Visualise` (edge-kind
styling). *Accept:* `GraphTests` ported and extended; compile/validate green.

**Phase 2 — graph-runtime** (~4–5d, the crux)
New `Execution`/`SchedulerState`, queue, recipient selection, reaction
application, dispositions, timers, `Listening` status, termination rule —
porting the superstep commit, join/lineage, spawn, interrupt, retry and
limits machinery from the 1841-line engine. Port the engine test files
(`RuntimeTests`, `JoinFixTests`, `MapReduceTests`) re-expressed against the
new node model — **every join-regression pin must survive** — plus new pins:
queue FIFO determinism, long-lived node lifecycle, publish routing, timer
delivery, RemainActive-vs-join rule. *Accept:* all old engine invariants +
new-model pins green.

**Phase 3 — Graph.Task workflow layer** (~1.5d)
One-shot node builder over the reducer model, retry ergonomics, approval/
interrupt convenience, `after`/`when`/`otherwise`. *Accept:* a task-built
mini-graph passes the ported one-shot semantics tests.

**Phase 4 — graph-persistence** (~2d)
Codecs for the new execution shape (scheduler split, queue, timers), event
log, `restore`/`fork`/`replay`. *Accept:* `PersistenceTests` ported +
round-trip of a mid-flight execution with queued events and pending timers;
replay determinism test (checkpoint + input log ⇒ identical state).

**Phase 5 — Graph.Driver (graph-host-elm)** (~1d)
Port dispatch/correlate/backoff; add timer realization (`Process.sleep`).
*Accept:* `DriverTests` ported; timer e2e-able via Host.

**Phase 6 — Graph.Llm** (~1.5d)
Mechanical namespace move of the 12 provider modules (wire code and all 100+
conformance/registry/protocol tests untouched but re-imported), plus the new
node builders. *Accept:* conformance suite green under new names; a builder
unit test proving `chatNode` compiles to a plain node emitting the injected
effect.

**Phase 7 — Examples: the decisive design test** (~2.5d)
(a) `Example.Pipeline` — the §14 document graph (receive → parse → fork
[validate ∥ index] → joinAll → store), **zero LLM imports**, becomes the
README's flagship; (b) `Example.Monitor` — a long-lived node with `route` +
`RequestTimer` (heartbeat watchdog: route status events in, escalate on
timer) proving ongoing executions; (c) `Example.Research` rewritten on
`Graph.Task` + `Graph.Llm.chatNode` (same observable behaviour);
(d) `Example.Host`/`Example.OpenAi` migrated. *Accept:* full e2e matrix
(7 providers, normal + FAIL_FIRST) green on the new engine; new examples
exercised by elm-test drivers.

**Phase 8 — Deletion + docs** (~1d)
Delete `LangGraph.*`; README rewritten around the general thesis (§20) with
the pipeline example first and LLM as one branch; `elm-application.json`,
`check.sh`, doc-preview clean (all new modules fully documented);
`graph-general.md` marked implemented; memory/docs updated. *Accept:*
`grep -r LangGraph src tests` returns nothing; docs build; full suite + e2e
green.

Total: ~16 days sequential. Phases 3–6 parallelize once Phase 2 lands.

## Test migration strategy

| File | Fate |
| --- | --- |
| `JoinFixTests` (426 l) | re-expressed on new node model; **every pin preserved** (join re-fire, diamond mis-key, resurrection, endWhen override, failure policies) |
| `RuntimeTests`, `MapReduceTests`, `GraphTests` | re-expressed; extended with queue/lifecycle/routing/timer pins |
| `DriverTests` | ported (backoff maths unchanged) + timer planning tests |
| `PersistenceTests` | ported + queue/timer round-trip + replay determinism |
| `ProviderConformanceTests`, `RegistryTests`, `LlmProtocolTests`, `HostProtocolTests` | import churn only — must not change substantively (they pin wire formats, not engine semantics) |

## Risks

- **The engine rework regresses a subtle join/lineage invariant.** Mitigation:
  the adversarial-review pins in `JoinFixTests` are ported *first* and must
  pass before the old engine is deleted; old and new engines coexist until
  Phase 8.
- **Queue semantics introduce nondeterminism.** Mitigation: FIFO + canonical
  recipient ordering are explicit, documented, and pinned by a replay test.
- **Long-lived nodes interact badly with joins/termination.** Mitigation: the
  disposition/join rule and termination rule are specified above *before*
  implementation and get dedicated tests.
- **Scope creep via the staged features.** `whenAvailable`, exact replay,
  activating routes, engine-side backoff and streaming are named follow-ups,
  not v1.
- **Rename fatigue** (25 modules, 10 test files). Mitigation: coexistence
  strategy means each phase is a normal green-to-green change, never a big
  bang.

## Non-goals

- Publishing as separate Elm packages (the namespace expresses the boundary;
  splitting repos is a later decision).
- Distributed/multi-host execution, lease ownership, graph migration.
- Renaming the repository directory.
- Tool-calling normalization for `Graph.Llm` (still the provider plan's
  Phase 5 stretch).

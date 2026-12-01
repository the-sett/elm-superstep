# elm-superstep

An Elm program is already a graph: messages select transitions, pure functions
update state, and commands ask for work to be done outside. The graph is
implicit, spread through an `update` function, and nothing can inspect,
persist or replay it as a whole. `elm-superstep` makes that graph explicit. A
program is written as a set of pure event handlers joined by edges, and a pure,
deterministic engine runs it one input at a time, handing back the next state
of the run together with the external work and timers the host must carry out.

Because the graph is data and the engine is pure, a run can be stored as JSON,
resumed later, replayed from a log of its inputs, drawn as a diagram and tested
without any I/O. Parsing a document, querying a database and calling a
language model are all handlers that request opaque effects, and waiting for a
person is a handler that suspends until it is resumed. Calling language models
is left to other packages: `elm-superstep-ai` connects the `elm-ai` client
through `Superstep.Service`.

The package depends only on `elm/core`, `elm/json` and `elm/time`.

```elm
Superstep.empty (GraphVersion 1)
    |> Superstep.withChannels channels
    |> Superstep.addNode Receive receiveNode
    |> Superstep.addNode Parse parseNode
    |> Superstep.addNode Validate validateNode
    |> Superstep.addNode Index indexNode
    |> Superstep.addNode Store storeNode
    |> Superstep.startAt Receive
    |> Superstep.connect Receive Parse
    |> Superstep.fork Parse [ Validate, Index ]
    |> Superstep.joinAll [ Validate, Index ] Store
    |> Superstep.endAt Store
```

This is the document pipeline in `examples/src/Example/Pipeline.elm`. A
document is received and parsed, then validated and indexed in parallel, and
stored once both have finished. `Parse` and `Store` request effects that the
host performs. `Validate` and `Index` run in the same step, against the same
state.


## The ideas it is built on

**The graph holds the functions, and the execution holds the data.** A graph
definition is compiled once into a `CompiledGraph`, which holds the program's
functions: node handlers, edge conditions and the rules for combining state.
The state of one run is an `Execution`, and the engine puts no functions in it.
That is why an execution can be encoded, stored, compared and replayed, as long
as the application's own types can be. The two are brought together on every
call into the engine, and keeping them matched is the caller's job. The only
check made up front is that `resume` compares the graph's version number with
the one recorded in the execution. An execution that names a node the graph
does not have fails later, with an error, when the engine reaches that node.
Other differences are not detected.

**The engine is a pure function of its inputs.** It reads no clock, uses no
randomness and performs no I/O. The same compiled graph, execution id and
initial state, fed the same inputs in the same order, always produce the same
execution. Replay depends on this.

**A node is an event handler, and an instance is one run of it.** Each time a
node is scheduled, an _instance_ of it is created, and its handler is given one
event at a time: it has just been activated, an event was routed to it, an
effect it requested has a result, a timer it requested has fired, or it was
resumed after suspending. An instance that is waiting for further events is
_active_; one that has suspended is not active, but can still be resumed. The handler
returns a reaction: updates to state, effects for the host to perform, control
actions such as scheduling another node or publishing an event, and exactly one
disposition, which says whether the instance stays active, becomes inactive,
completes, suspends, or fails. A one-shot task and a long-lived listener are
the same kind of thing.

**Everything happens in supersteps.** A superstep is one commit. Every instance
that reacts in it reads the same state, the state committed by the superstep
before. Their reactions are taken in a fixed _canonical order_, by node key and
then by the order the instances were scheduled in, and their updates are
grouped by channel, a named part of the state. The application's rules for
each channel combine several writes into one: they can merge them, pick one, or
refuse, in which case the whole input is rejected. Because every reaction in
a superstep reads the state committed before it, two instances that react side
by side never see each other's writes. The combined updates are applied before
any edge is followed.

**Activating a node and delivering to an instance are different.** New
instances are created only by start rules, by edges followed when an instance
completes, by an instance's own request to activate or spawn a node, by a join
firing, and by the failure handler a join can name. Routed events, effect
results and timer firings reach only instances that are already active. A
_route_ is a condition on events that sends every matching event to the active
instances of one node. An event that reaches no active instance is dropped,
which is not an error. An execution whose instances are all waiting for events
rests in the `Listening` status instead of completing.

**Control edges are followed only on completion.** An instance that stays
active to handle more events never follows its node's edges. Scheduling through
`Activate` or `Spawn` works from any reaction that does not suspend or fail.

**Joins wait within fan-out groups.** A join waits for some or all of its
source nodes' instances before scheduling its destination. When one reaction
schedules two or more successors, they form a _fan-out group_ named after the
reacting instance, and a successor scheduled on its own stays in its parent's
group. A join counts only within one group, which is what lets the two parallel
branches of the pipeline above meet at `Store`. The join policies are
`AllCompleted`, `AnyCompleted` and `AtLeast n`, and the failure policies,
which decide what a failed source does, are `FailFast`,
`ContinueWithSuccesses`, `WaitForAllThenFail` and `RouteFailuresTo`.


## Running a graph

`Superstep.compile` validates a graph definition and returns the compiled
graph together with any errors and warnings. An invalid graph cannot run.

`Superstep.Runtime.start` begins an execution. `Superstep.Runtime.reduce`
feeds it one input:

- `ExternalResult` is the result of an effect, matched to it by its effect id.
- `ExternalEvent` is an event from outside, delivered through the graph's
  routes.
- `TimerFired` reports that a requested timer has elapsed.
- `ResumeInterrupt` resumes a suspended instance with a value.
- `RetryEffect` asks for a pending effect to be handed out again.
- `CancelExecution` cancels the run.

Each call runs until nothing more can happen without a new input, and returns a
`Reduction`: the next execution, the effects to perform, the timers to start,
and a trace of what happened. Each effect carries an idempotency key, which is
the same every time that effect is handed out. The execution's status says what
it is waiting for: `WaitingForEffects`, `Listening`, `Interrupted`, or one of
the terminal statuses `Completed`, `Failed` and `Cancelled`.

A result or timer firing that no longer matches anything pending is stale. It
is ignored and recorded in the trace, and the application's state is not
touched.

`Superstep.Driver` runs this loop inside an ordinary Elm application. The
application supplies an interpreter that turns one effect into a
`Task Never event`, and the driver dispatches effects, starts timers, feeds
results back in, and accepts outside events through `notify`. A saved
execution continues with `Driver.restore`, which hands out its pending work
again.


## A long-lived execution

`examples/src/Example/Monitor.elm` is a heartbeat watchdog with no edges at
all. Its two nodes start active, and after their first activation everything
they do is in response to routed events and timers:

```elm
Superstep.empty (GraphVersion 1)
    |> Superstep.withChannels channels
    |> Superstep.addNode Watchdog watchdogNode
    |> Superstep.addNode Alerts alertsNode
    |> Superstep.startAt Watchdog
    |> Superstep.startAt Alerts
    |> Superstep.route "heartbeat" isHeartbeat Watchdog
    |> Superstep.route "shutdown" (\e -> e == Shutdown) Watchdog
    |> Superstep.route "missed-deadline" isMissedDeadline Alerts
```

The watchdog re-arms a deadline timer on every heartbeat. Requesting a timer
with the same id replaces the pending one, and the replaced timer's firing
comes back stale. When a deadline passes, the watchdog publishes a
missed-deadline event and requests an effect to notify someone. The routes
deliver the event to the alerts node, which records the alert. Between events
the run is `Listening`, or `WaitingForEffects` while a notification is
outstanding. A shutdown event makes the watchdog remove the alerts node and
become inactive itself, and the run completes.

`examples/src/Example/Research.elm` is a third example: a research-and-writing
workflow with parallel searches, a review step and a human approval, built from
`Superstep.Task` nodes.


## Modules

The foundations:

- `Superstep.Id` defines the identifiers. Those the engine makes, such as
  effect ids and timer tokens, are built from the run's own data.
- `Superstep.Channel` defines channels and how several writes to one channel
  in a superstep are combined.
- `Superstep.Edge` defines edges, routes, joins, and the policies for how a
  join fires and what it does when a source fails.
- `Superstep.Node` defines nodes: the events a handler receives, the reaction
  it returns, dispositions, control actions and retry policies.

The definition language and the engine:

- `Superstep` is the language for defining a graph, and its compiler and
  validator.
- `Superstep.Runtime` is the engine.

Around the engine:

- `Superstep.Driver` runs the engine inside an Elm application.
- `Superstep.Persistence` encodes and decodes executions and input logs as JSON,
  and replays a log.
- `Superstep.Trace` renders a trace as readable text.
- `Superstep.Topology` flattens a compiled graph into plain records, with its
  validation findings, for tools to read.
- `Superstep.Visualise` draws a compiled graph as a Mermaid or DOT diagram.

Libraries for building nodes:

- `Superstep.Task` builds a node from three callbacks: what to do when
  activated, what to do with a result or event, and what to do when resumed.
- `Superstep.Service` describes a request-and-response service by how its
  errors are classified, and builds a node that makes one call to it.


## Failures

A `RuntimeError` rejects an input outright, and the caller keeps the execution
it had before. This happens, for example, when a channel's rules refuse its
writes, when a limit is exceeded, when `RetryEffect` names an effect that is
not pending or `ResumeInterrupt` an interrupt that does not exist, when an
interrupt is resumed on a finished execution, or when the engine reaches a node
the graph does not have. `resume`
reports a graph version mismatch as `LimitExceeded`.

A `Failed` status is a committed outcome of the run. It is reached when an
instance fails, is not retried, and its node is the source of no join; when a
join's failure policy says so; when a reaction schedules more successors than
the limit allows; or when a join is left waiting for sources that can never
complete. A failed source of a join is counted by the join instead, and its
failure policy decides what happens.

An instance that fails is retried when its retry policy accepts the failure
class and it has attempts left. It is rescheduled in the very next superstep,
and the engine does not wait. `Superstep.Driver` applies the backoff by
delaying the dispatch of effects whose attempt number is 2 or more. A retried
node that requests no effects is retried without any delay.


## Persistence and replay

`Superstep.Persistence` encodes an execution as JSON and decodes it again,
given codecs for the application's node ids, state, events and effects. A
decoded execution continues with `Superstep.Runtime.resume`, and
`Superstep.Runtime.fork` copies one under a new execution id with some updates
applied.

Nothing in the package records the inputs a run was fed. An application that
keeps that log itself can rebuild the execution with `replay`, given the same
execution id and initial state. Because the engine is pure, the result is the
same execution, provided every input in the log was one `reduce` accepted.


## Limits worth knowing

- A join's remaining-branch policy is never read by the engine, so at run time
  `CancelRemaining` and `DetachRemaining` behave like `LetBranchesFinish`. The
  compiler does reject `DetachRemaining` on a region join.
- The `RunningSuperstep` status, and the `ResultRecorded` and `CancelRequested`
  effect statuses, are never set. `PersistenceCommand`, `PersistedEffectRequest`
  and `CommitError` are declared but nothing creates or handles them.
- A fan-out that schedules no instances creates no join barrier, so the join's
  destination is skipped without an error.
- Every fan-out made by one instance, across all its reactions, shares one
  group. Once a join has fired in that group, later fan-outs from the same
  instance into the same join are not counted.
- The bounds on evaluations per input and on supersteps are checked only
  before a superstep that runs newly scheduled instances. A loop made only of
  event deliveries, such as an instance that publishes an event routed back to
  itself, is not stopped by them.
- The node-key function given to `compile` must be the same one given to
  `Superstep.Persistence` and `Superstep.Id`. Nothing checks this.
- `Execution` and the records inside it are plain type aliases. Code outside
  the package can build or edit them, and the engine trusts what it is given.


## Develop

The repository is an Elm package, with its library code in `src/` and its test
suites in `tests/`, and an application in `examples/` holding the example
graphs and the suites that use them as fixtures. The tooling is managed with
pnpm, pinned in `package.json`, and the Elm compiler, `elm-test` and
`elm-doc-preview` are installed locally.

```bash
pnpm install
pnpm check      # ./check.sh: build the package with its docs, and the examples
pnpm test       # ./test.sh: run the package suites, then the examples' suites
pnpm preview    # elm-doc-preview: browse the package documentation locally
```

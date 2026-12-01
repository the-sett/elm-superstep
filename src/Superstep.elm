module Superstep exposing
    ( GraphDefinition
    , StartRule(..)
    , RuntimeLimits, defaultLimits
    , empty, withChannels, withLimits
    , addNode
    , startAt, startWith, startWhen, startOtherwise
    , connect, connectWhen, fork, route
    , branchAll, branch, when, otherwise, endOtherwise, finishWhen
    , joinAll, joinAny, joinAtLeast, joinWith
    , joinRegion, joinRegionWith
    , endAt, endWhen
    , CompiledGraph
    , ValidationFinding, ValidationSeverity(..)
    , CompileResult, compile, compileOrError
    , graphNodeKey, graphVersion, graphLimits, graphChannels
    , lookupNode, outgoingOf, joinsFrom, isJoinDestination
    , startRules, nodeOrder, allEdges, allJoins, allRoutes, nodeKeys
    )

{-| A program for the superstep engine is written as a graph, and this module is
where that graph is stated and checked before anything runs it.

A graph is a set of nodes and the connections between them. A node is a pure
handler, described in `Superstep.Node`: it is handed an event and a read-only
view of the state, and it returns the updates, effects and scheduling requests
it wants. Nodes are named by values of the application's `nodeId` type, usually
a custom type. Elm's dictionaries need comparable keys, so `compile` also takes
a node-key function, `nodeId -> String`, and the string it gives for a node id
is that node's **node key**. A compiled graph identifies nodes by their keys
alone, which is why two nodes with the same key are rejected.

The connections are all data rather than code inside a handler, and there are
four kinds of them.

A **start rule** says which nodes are scheduled when an execution starts. The
rules are evaluated once, against the initial state.

An **instance** is one run of a node. It lasts from when it is scheduled until
it leaves the active set, which it does on any reaction whose disposition is
not `RemainActive`. In that time it is handed every event that reaches it, and
a retry reruns the same instance rather than making a new one. A
**control edge** says what is scheduled after an instance of its source node
completes, meaning that the instance's handler returned a reaction whose
disposition is `CompleteActivation`. Edges are evaluated only then, and against
the state that the completion committed. `connect`, `connectWhen`, `fork` and
`branchAll` schedule every target whose condition, if it has one, holds, and
`branch` schedules the first arm that matches. **Ending a branch**, with
`endAt`, `endWhen`, or a `finishWhen` or `endOtherwise` arm that `branch`
chooses, means that none of the successors from any of the node's edges are
scheduled for that completion. The node itself has still run, and any successor
its handler asked for directly, with `Activate` or `Spawn`, is still scheduled.

A **route** delivers an event to the instances of its target node that are
already active. A route never schedules anything.

A **join** holds back a destination node until enough instances of its source
nodes have completed. Joins are counted within a **fan-out group**. When a
reaction, completing or not, schedules two or more successors, counting edge
targets and `Activate`/`Spawn` together, they go into a group named by the
reacting instance, so every fan-out that one instance makes, across all its
reactions, shares one group. A reaction that schedules a single successor
passes on its instance's group, and the start nodes share one root group. A
join keeps one **barrier** in each group, the record of the source instances it
is counting there, and schedules its destination in that group when it fires.
Once that barrier has resolved, whatever the outcome, later fan-outs from the
same instance into the same join are not counted. So the two sides of a diamond
meet at one join, and fan-outs by different instances into the same join do not
mix. Two consequences are easy to miss. Sources reached at different fan-out
depths are in different groups and never meet, and the execution fails when
nothing else is left to run. A fan-out that schedules no source instance leaves
nothing for the join to count, and the destination is not scheduled at all.

The definition also carries a channel registry (see `Superstep.Channel`),
which says how updates from nodes that run together are merged into state, a
set of `RuntimeLimits`, and a `GraphVersion`. The graph gives no meaning to the
effects its nodes request: an effect is a value of the application's `effect`
type, and the graph never looks inside one.

A definition is built by piping an `empty` graph through the functions below.
Those that add nodes, start rules, edges, routes and joins append them in the
order they are called, while `withChannels` and `withLimits` replace what was
set before. The order of addition is the order conditional start rules are
tried in, and the order `nodeOrder`, `startRules`, `allEdges`, `allRoutes`,
`allJoins` and `joinsFrom` report.

`compile` checks the definition and, only if it finds no errors, produces a
`CompiledGraph`. The compiled graph is opaque and `compile`, directly or
through `compileOrError`, is the only way to get one, so every compiled graph
has passed those checks.


# Definitions

@docs GraphDefinition, StartRule, RuntimeLimits, defaultLimits


# Building a graph

@docs empty, withChannels, withLimits, addNode


# Start rules

@docs startAt, startWith, startWhen, startOtherwise


# Control edges and routes

@docs connect, connectWhen, fork, route
@docs branchAll, branch, when, otherwise, endOtherwise, finishWhen


# Joins

@docs joinAll, joinAny, joinAtLeast, joinWith
@docs joinRegion, joinRegionWith


# Ending a branch

@docs endAt, endWhen


# Compiling

@docs CompiledGraph, ValidationFinding, ValidationSeverity, CompileResult, compile, compileOrError


# Reading a compiled graph

Every function taking a `String` expects a node key, as produced by the
node-key function the graph was compiled with.

@docs graphNodeKey, graphVersion, graphLimits, graphChannels
@docs lookupNode, outgoingOf, joinsFrom, isJoinDestination
@docs startRules, nodeOrder, allEdges, allJoins, allRoutes, nodeKeys

-}

import Dict exposing (Dict)
import Superstep.Edge as Edge
    exposing
        ( EdgeDefinition(..)
        , JoinDefinition(..)
        , JoinFailurePolicy(..)
        , JoinPolicy(..)
        , Outgoing
        , RemainingBranchPolicy(..)
        , SelectArm(..)
        )
import Superstep.Id exposing (GraphVersion(..))
import Superstep.Node exposing (Node)
import Superstep.Channel exposing (Registry)
import Set exposing (Set)


{-| A program for the engine as written, before it has been checked.

A value is obtained from `empty` and extended by the functions in this module.
It cannot be run. The only thing that reads it is `compile`, which turns a
definition without errors into a `CompiledGraph`.

-}
type GraphDefinition nodeId state update event effect
    = GraphDefinition
        { starts : List (StartRule nodeId state)
        , nodes : List (Node nodeId state update event effect)
        , edges : List (EdgeDefinition nodeId state)
        , routes : List (Edge.RouteDefinition nodeId event)
        , joins : List (JoinDefinition nodeId)
        , channels : Maybe (Registry state update)
        , limits : RuntimeLimits
        , version : GraphVersion
        }


{-| A rule for scheduling a node when an execution starts, evaluated once
against the initial state.

`StartAlways` schedules its node every time.

`StartWhen` and `StartOtherwise` are conditional. All the conditional rules in
a graph, whichever call added them, form one list in the order they were added,
and only the first rule in that list that matches schedules its node. A
`StartWhen` matches when its predicate holds.

`StartOtherwise` always matches, so any conditional rule after it is never
tried. If no conditional rule matches, only the `StartAlways` nodes are
scheduled.

-}
type StartRule nodeId state
    = StartAlways nodeId
    | StartWhen (state -> Bool) nodeId
    | StartOtherwise nodeId


{-| The bounds on how much work an execution of a graph may do. `compile`
rejects any bound that is zero or negative.

`maxNodeEvaluationsPerReduction` bounds the number of handler calls made by one
call to `Superstep.Runtime.start` or `Superstep.Runtime.reduce`. It is checked
before each superstep that runs newly scheduled nodes, and the call returns an
error once the count has gone over.

`maxActivationsPerSuperstep` bounds how many instances are handed an event in
one superstep, whether they are being started or receiving a delivery.
Exceeding it makes the call return an error.

`maxFanOut` bounds how many successors one reaction may schedule, completing or
not, counting edge targets and `Activate`/`Spawn` together. Exceeding it is not
an error return: the execution ends with a `Failed` status.

`maxSupersteps` bounds the execution's superstep counter, which counts every
superstep since the execution started, not only those in one call. It is
checked before each superstep that runs newly scheduled nodes, and `Nothing`
means no bound.

The limits do not stop every loop. The evaluation and superstep bounds are
checked only before a superstep that runs newly scheduled nodes, never before
one that delivers an event, so a loop made only of deliveries runs for ever.
An instance that reacts with `RemainActive` and publishes an event that a route
delivers back to it is such a loop. `maxActivationsPerSuperstep` bounds each of
those deliveries, but not how many there are.

-}
type alias RuntimeLimits =
    { maxNodeEvaluationsPerReduction : Int
    , maxActivationsPerSuperstep : Int
    , maxFanOut : Int
    , maxSupersteps : Maybe Int
    }


{-| The limits every graph has unless `withLimits` replaces them. The
superstep bound is set, so a loop that keeps scheduling nodes is eventually
stopped. A loop made only of event deliveries is not, as `RuntimeLimits`
explains.
-}
defaultLimits : RuntimeLimits
defaultLimits =
    { maxNodeEvaluationsPerReduction = 10000
    , maxActivationsPerSuperstep = 1000
    , maxFanOut = 1000
    , maxSupersteps = Just 10000
    }



-- CONSTRUCTION -------------------------------------------------------------


{-| Creates a graph with no nodes, no connections, no channel registry and
`defaultLimits`, stamped with `version`. It will not compile until
`withChannels`, a start rule and the nodes it names have been added.
-}
empty : GraphVersion -> GraphDefinition nodeId state update event effect
empty version =
    GraphDefinition
        { starts = []
        , nodes = []
        , edges = []
        , routes = []
        , joins = []
        , channels = Nothing
        , limits = defaultLimits
        , version = version
        }


{-| Sets the channel registry that says how the graph's updates are merged into
state, replacing any set before. A graph without one does not compile.
-}
withChannels :
    Registry state update
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
withChannels channels (GraphDefinition g) =
    GraphDefinition { g | channels = Just channels }


{-| Replaces the graph's `RuntimeLimits` with `limits`, all four bounds at once.
-}
withLimits :
    RuntimeLimits
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
withLimits limits (GraphDefinition g) =
    GraphDefinition { g | limits = limits }


{-| Adds a node to the graph under `id`. The node's own `id` field is replaced
by `id`, so the two cannot disagree.
-}
addNode :
    nodeId
    -> Node nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
addNode id def (GraphDefinition g) =
    GraphDefinition { g | nodes = g.nodes ++ [ { def | id = id } ] }



-- STARTS -------------------------------------------------------------------


{-| Adds a start rule that schedules the node `id` every time an execution
starts, whatever the initial state.
-}
startAt :
    nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
startAt id (GraphDefinition g) =
    GraphDefinition { g | starts = g.starts ++ [ StartAlways id ] }


{-| Adds `rules` to the graph's start rules, after any already added.

The call does not make a group of its own. Every conditional rule in the graph,
from this call and any other, is tried in one list, and only the first that
matches schedules its node, as `StartRule` describes.

-}
startWith :
    List (StartRule nodeId state)
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
startWith rules (GraphDefinition g) =
    GraphDefinition { g | starts = g.starts ++ rules }


{-| Creates a conditional start rule that matches when the predicate holds on
the initial state, for use with `startWith`.
-}
startWhen : (state -> Bool) -> nodeId -> StartRule nodeId state
startWhen =
    StartWhen


{-| Creates a conditional start rule that always matches, for use with
`startWith`. It schedules its node when no conditional rule before it in the
graph has matched.
-}
startOtherwise : nodeId -> StartRule nodeId state
startOtherwise =
    StartOtherwise



-- EDGES --------------------------------------------------------------------


{-| Adds a control edge that schedules `to` every time an instance of `from`
completes, unless that completion ends its branch.
-}
connect :
    nodeId
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
connect from to =
    addEdgeDef (DirectEdge from to)


{-| Adds a control edge that schedules `to` when an instance of `from`
completes and the predicate holds on the state that completion committed.

Each such edge is decided on its own. Where several from the same node hold,
all their targets are scheduled.

-}
connectWhen :
    nodeId
    -> (state -> Bool)
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
connectWhen from pred to =
    addEdgeDef (FanOutWhen from pred to)


{-| Adds one `connect` edge from `from` to each of `targets`, so that every one
of them is scheduled when an instance of `from` completes.

The result is exactly the separate edges. A fan-out group is opened by how many
successors a completion schedules, not by how the edges were written, so joins
behave the same either way.

-}
fork :
    nodeId
    -> List nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
fork from targets def =
    List.foldl (connect from) def targets


{-| Adds a route that delivers each event for which `matches` holds to every
active instance of `target`. The events routed are those fed to the execution
from outside and those a node publishes.

A route never schedules a node. An event that no active instance receives is
dropped. A predicate cannot be displayed, so `label` names it wherever the
route is shown or reported.

-}
route :
    String
    -> (event -> Bool)
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
route label matches target (GraphDefinition g) =
    GraphDefinition
        { g | routes = g.routes ++ [ { matches = matches, target = target, label = label } ] }


{-| Adds one `connectWhen` edge from `from` for each predicate and target in
`arms`, so that every target whose predicate holds is scheduled.
-}
branchAll :
    nodeId
    -> List ( state -> Bool, nodeId )
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
branchAll from arms def =
    List.foldl (\( pred, to ) acc -> addEdgeDef (FanOutWhen from pred to) acc) def arms


{-| Adds a select group from `from`: when an instance of `from` completes, the
arms are tried in order against the committed state and only the first that
matches takes effect. If that arm is one made by `when` or `otherwise`, its
node is scheduled. If it is one made by `finishWhen` or `endOtherwise`, the
branch ends, which also stops the targets of every other edge from `from`. If
no arm matches, the group schedules nothing.
-}
branch :
    nodeId
    -> List (SelectArm nodeId state)
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
branch from arms =
    addEdgeDef (SelectGroup from arms)


{-| Creates a `branch` arm that schedules the given node when the predicate
holds.
-}
when : (state -> Bool) -> nodeId -> SelectArm nodeId state
when =
    ArmTo


{-| Creates a `branch` arm that always matches and schedules the given node.
Placed last, it is the default when no earlier arm matches.
-}
otherwise : nodeId -> SelectArm nodeId state
otherwise =
    ArmTo (always True)


{-| A `branch` arm that always matches and ends the branch. Placed last, it
ends the branch when no earlier arm matches.
-}
endOtherwise : SelectArm nodeId state
endOtherwise =
    ArmEnd (always True)


{-| Creates a `branch` arm that ends the branch when the predicate holds.
-}
finishWhen : (state -> Bool) -> SelectArm nodeId state
finishWhen =
    ArmEnd


{-| Marks the node `id` as an end of its branch: whenever an instance of it
completes, no successor is scheduled from any of its edges.

The node still runs, and successors its handler asks for with `Activate` or
`Spawn` are still scheduled. The node also counts as a point where the graph
terminates, for the `no-path-to-termination` warning that `compile` gives.

-}
endAt :
    nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
endAt id =
    addEdgeDef (Terminal id (always True))


{-| Makes a completion of `from` end its branch when the predicate holds on the
state that completion committed, as `endAt` does unconditionally.

For the `no-path-to-termination` warning the node counts as terminating
whatever the predicate, because `compile` does not evaluate predicates.

-}
endWhen :
    nodeId
    -> (state -> Bool)
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
endWhen from pred =
    addEdgeDef (Terminal from pred)


{-| Appends `edge` to the graph's control edges.
-}
addEdgeDef :
    EdgeDefinition nodeId state
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
addEdgeDef edge (GraphDefinition g) =
    GraphDefinition { g | edges = g.edges ++ [ edge ] }



-- JOINS --------------------------------------------------------------------


{-| Adds a join that schedules `to`, once per fan-out group, when every instance
of every source scheduled into that group has completed. With more than one
source, each source must have had at least one instance in the group.

Only a completion counts. A source instance that fails without being retried
before the join fires fails the execution. One that leaves without completing
or failing keeps the join from firing, and the execution fails once nothing
else is left to run.

The instances counted are those scheduled so far, so a branch that reaches a
source later than the others can miss the join; `joinRegion` is the join for
that case. Once the join has fired in a group, later completions and failures
there are ignored.

-}
joinAll :
    List nodeId
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
joinAll sources to =
    addJoin sources AllCompleted to


{-| Adds a join that schedules `to`, once per fan-out group, as soon as one
source is done in that group. With several sources, a source is done when all
its instances in the group have completed. With a single source, one completed
instance is enough.

A source instance that fails without being retried before then fails the
execution. Once the join has fired in a group, later completions there are
ignored.

-}
joinAny :
    List nodeId
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
joinAny sources to =
    addJoin sources AnyCompleted to


{-| Adds a join that schedules `to`, once per fan-out group, as soon as `n`
units are done in that group. With several sources a unit is a source, done
when all its instances in the group have completed. With a single source a
unit is one completed instance.

`compile` rejects `n` less than 1 or greater than the number of sources
listed. So over a single source, even one with many instances, only `n = 1` is
accepted. A source instance that fails without being retried before the join
fires fails the execution.

-}
joinAtLeast :
    Int
    -> List nodeId
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
joinAtLeast n sources to =
    addJoin sources (AtLeast n) to


{-| Adds a join with every policy given. `policy` says how many sources must be
done, as `joinAll`, `joinAny` and `joinAtLeast` describe for its three values,
and `failurePolicy` says what a source instance that fails without being
retried does to the join.

Two failure policies change what `policy` means. Under `WaitForAllThenFail`
the join waits, whatever `policy` says, until every source instance in the
group has completed or failed, and then fires if none failed and fails the
execution if any did. Under `ContinueWithSuccesses` a failure is counted
instead of being fatal. With `AllCompleted` the join waits until every source
instance has completed or failed, and fires if at least one source is done in
the sense `joinAny` gives. With `AnyCompleted` or `AtLeast n` it fires as soon
as enough are done, and fails the execution only once every source instance
has completed or failed without that.

Under `WaitForAllThenFail`, and under `ContinueWithSuccesses` with
`AllCompleted`, a join over more than one distinct source also needs every
listed source to have had an instance in the group. Otherwise the join never
decides, and the execution fails once nothing else is left to run, reporting an
unsatisfiable join.

`remaining` is recorded with the join, but no value of it changes how the join
runs.

-}
joinWith :
    { sources : List nodeId
    , policy : JoinPolicy
    , failurePolicy : JoinFailurePolicy nodeId
    , remaining : RemainingBranchPolicy
    , to : nodeId
    }
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
joinWith spec (GraphDefinition g) =
    GraphDefinition
        { g
            | joins =
                g.joins
                    ++ [ JoinDefinition
                            { sources = spec.sources
                            , region = []
                            , policy = spec.policy
                            , failurePolicy = spec.failurePolicy
                            , remaining = spec.remaining
                            , to = spec.to
                            }
                       ]
        }


{-| Adds a join over a **fan-out region**, the nodes in `region`. It schedules
`to`, once per fan-out group, when no instance of any region node is active or
scheduled in that group and every one that was has completed.

This is the join to use when each branch of a fan-out passes through more than
one node before rejoining. An ordinary join counts the source instances
scheduled into the group so far, and fires when those have all completed. If
the branches reach the source at different times, the first to arrive can
complete it alone and the join fires without the rest. A join fires at most
once in a group, so the later branches never rejoin. A region join waits
instead until the whole region is quiet in the group, so branches can move
through it at different speeds.

    graph
        |> Superstep.joinRegion [ Fetch, Parse, Store ] Collect

Every node in `region` is also a source of the join. As with `joinAll`, a
region instance that fails without being retried before the join fires fails
the execution. `joinRegionWith` takes the policies explicitly.

-}
joinRegion :
    List nodeId
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
joinRegion region to =
    joinRegionWith
        { region = region
        , policy = AllCompleted
        , failurePolicy = FailFast
        , remaining = LetBranchesFinish
        , to = to
        }


{-| Adds a region join, as `joinRegion` describes, with every policy given.

Under `WaitForAllThenFail` the join waits for the region to be quiet whatever
the policy. Under every other failure policy only `AllCompleted` waits for
that. `AnyCompleted` and `AtLeast n` fire as soon as enough region instances
have completed, each instance counted on its own, although `compile` checks
`n` against the number of nodes in `region`.

`compile` rejects a region join whose `region` contains `to`, and one whose
`remaining` is `DetachRemaining`. Apart from that rejection, `remaining` does
not change how the join runs.

-}
joinRegionWith :
    { region : List nodeId
    , policy : JoinPolicy
    , failurePolicy : JoinFailurePolicy nodeId
    , remaining : RemainingBranchPolicy
    , to : nodeId
    }
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
joinRegionWith spec (GraphDefinition g) =
    GraphDefinition
        { g
            | joins =
                g.joins
                    ++ [ JoinDefinition
                            -- Every region member is also a source, so region
                            -- instances are counted as they are scheduled and
                            -- as they finish.
                            { sources = spec.region
                            , region = spec.region
                            , policy = spec.policy
                            , failurePolicy = spec.failurePolicy
                            , remaining = spec.remaining
                            , to = spec.to
                            }
                       ]
        }


{-| Appends a join from `sources` into `to` under `policy`, failing fast and
letting remaining branches finish.
-}
addJoin :
    List nodeId
    -> JoinPolicy
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
addJoin sources policy to (GraphDefinition g) =
    GraphDefinition
        { g
            | joins =
                g.joins
                    ++ [ JoinDefinition
                            { sources = sources
                            , region = []
                            , policy = policy
                            , failurePolicy = FailFast
                            , remaining = LetBranchesFinish
                            , to = to
                            }
                       ]
        }



-- COMPILED GRAPH -----------------------------------------------------------


{-| A graph definition that `compile` has checked and found no errors in,
ready to be run.

`compile` and `compileOrError` are the only ways to obtain one, so holding a
`CompiledGraph` means the graph has a channel registry and at least one start
rule, its node keys are distinct, everything its edges, routes, joins and start
rules name is one of its nodes, and its joins and limits are well formed. The
one exception is the failure handler a join's `RouteFailuresTo` names, which
`compile` does not check. If it is not one of the graph's nodes, the run
returns `Err (UnknownNode key)` when a failure is routed to it and the handler
is due to run. A compiled graph also holds the node-key function it was
compiled with, which `graphNodeKey` returns.

-}
type CompiledGraph nodeId state update event effect
    = CompiledGraph
        { nodeKey : nodeId -> String
        , nodes : Dict String (Node nodeId state update event effect)
        , order : List nodeId
        , outgoing : Dict String (Outgoing nodeId state)
        , joinsBySource : Dict String (List (JoinDefinition nodeId))
        , joinDestinations : Set String
        , edges : List (EdgeDefinition nodeId state)
        , routes : List (Edge.RouteDefinition nodeId event)
        , joins : List (JoinDefinition nodeId)
        , starts : List (StartRule nodeId state)
        , channels : Registry state update
        , version : GraphVersion
        , limits : RuntimeLimits
        }



-- VALIDATION ---------------------------------------------------------------


{-| How serious a validation finding is. An `Error` stops `compile` from
producing a graph, and a `Warning` does not.
-}
type ValidationSeverity
    = Warning
    | Error


{-| One problem `compile` found in a graph definition.

`code` is a short fixed name for the kind of problem, and `compile` lists them
all. `message` describes this instance of it in words. `node` is `Nothing` for
a problem with the graph as a whole, and for duplicate node keys, where the
key appears only in `message`.

-}
type alias ValidationFinding nodeId =
    { severity : ValidationSeverity
    , code : String
    , message : String
    , node : Maybe nodeId
    }


{-| What `compile` found in a graph definition, and the compiled graph if
there were no errors.

`compiled` is `Nothing` exactly when `errors` is not empty. `warnings` are
reported either way.

-}
type alias CompileResult nodeId state update event effect =
    { compiled : Maybe (CompiledGraph nodeId state update event effect)
    , errors : List (ValidationFinding nodeId)
    , warnings : List (ValidationFinding nodeId)
    }


{-| Checks a graph definition, with `nodeKey` as its node-key function, and
compiles it if no check finds an error.

These are the errors, by `code`:

  - `no-channels`: `withChannels` was never called.
  - `no-start`: the graph has no start rule.
  - `duplicate-node-key`: two nodes give the same node key.
  - `unknown-node`: an edge, route or join names a node the graph does not
    have. A join's `RouteFailuresTo` handler is not checked, as
    `CompiledGraph` explains.
  - `unknown-start-node`: a start rule names a node the graph does not have.
  - `empty-join`: a join has no sources.
  - `unsatisfiable-join`: an `AtLeast n` join has `n` less than 1 or greater
    than the number of sources listed.
  - `join-region-contains-destination`: a region join's region contains its
    destination.
  - `join-region-detach`: a region join uses `DetachRemaining`.
  - `non-positive-limit`: a runtime limit is zero or negative.

These are the warnings:

  - `unreachable-node`: no start rule leads to the node.
  - `no-path-to-termination`: the node is reachable, but it neither ends a
    branch nor leads to a node that does.

The warnings follow control edges and joins with every predicate taken as
true. They do not follow routes, the `Activate` and `Spawn` requests a handler
makes, or a join's `RouteFailuresTo` handler, so a node reached only through
those is reported unreachable.
Only `endAt`, `endWhen`, `finishWhen` and `endOtherwise` mark a node as ending
a branch. A node with no outgoing edges and no such mark is reported as having
no path to termination.

-}
compile :
    (nodeId -> String)
    -> GraphDefinition nodeId state update event effect
    -> CompileResult nodeId state update event effect
compile nodeKey (GraphDefinition g) =
    let
        declaredKeys : List String
        declaredKeys =
            List.map (\n -> nodeKey n.id) g.nodes

        declaredSet : Set String
        declaredSet =
            Set.fromList declaredKeys

        keyExists : nodeId -> Bool
        keyExists id =
            Set.member (nodeKey id) declaredSet

        findings =
            List.concat
                [ checkChannels g.channels
                , checkStarts g.starts
                , checkDuplicateKeys nodeKey g.nodes
                , checkEdgeRefs nodeKey keyExists g.edges
                , checkRouteRefs nodeKey keyExists g.routes
                , checkJoinRefs nodeKey keyExists g.joins
                , checkLimits g.limits
                , checkStartRefs keyExists g.starts
                , reachabilityWarnings nodeKey g
                ]

        errors =
            List.filter (\f -> f.severity == Error) findings

        warnings =
            List.filter (\f -> f.severity == Warning) findings
    in
    case ( errors, g.channels ) of
        ( [], Just channels ) ->
            { compiled = Just (buildCompiled nodeKey channels g)
            , errors = []
            , warnings = warnings
            }

        _ ->
            { compiled = Nothing
            , errors = errors
            , warnings = warnings
            }


{-| Checks and compiles a graph definition as `compile` does, returning the
compiled graph or the error findings. Warnings are discarded.
-}
compileOrError :
    (nodeId -> String)
    -> GraphDefinition nodeId state update event effect
    -> Result (List (ValidationFinding nodeId)) (CompiledGraph nodeId state update event effect)
compileOrError nodeKey def =
    let
        result =
            compile nodeKey def
    in
    case result.compiled of
        Just compiled ->
            Ok compiled

        Nothing ->
            Err result.errors


{-| Builds the compiled graph from a definition that has passed every check.
Nodes are indexed by node key, control edges and joins by the node key of each
source, and join destinations are collected into a set.
-}
buildCompiled :
    (nodeId -> String)
    -> Registry state update
    -> { starts : List (StartRule nodeId state)
       , nodes : List (Node nodeId state update event effect)
       , edges : List (EdgeDefinition nodeId state)
       , routes : List (Edge.RouteDefinition nodeId event)
       , joins : List (JoinDefinition nodeId)
       , channels : Maybe (Registry state update)
       , limits : RuntimeLimits
       , version : GraphVersion
       }
    -> CompiledGraph nodeId state update event effect
buildCompiled nodeKey channels g =
    let
        nodeDict =
            g.nodes
                |> List.map (\n -> ( nodeKey n.id, n ))
                |> Dict.fromList

        outgoing =
            List.foldl
                (\edge acc ->
                    let
                        key =
                            nodeKey (Edge.edgeSource edge)

                        current =
                            Dict.get key acc |> Maybe.withDefault Edge.emptyOutgoing
                    in
                    Dict.insert key (Edge.addEdge edge current) acc
                )
                Dict.empty
                g.edges

        joinsBySource =
            List.foldl
                (\join acc ->
                    List.foldl
                        (\src acc2 ->
                            let
                                key =
                                    nodeKey src

                                current =
                                    Dict.get key acc2 |> Maybe.withDefault []
                            in
                            Dict.insert key (current ++ [ join ]) acc2
                        )
                        acc
                        (Edge.joinSources join)
                )
                Dict.empty
                g.joins

        joinDests =
            g.joins
                |> List.map (\join -> nodeKey (Edge.joinDestination join))
                |> Set.fromList
    in
    CompiledGraph
        { nodeKey = nodeKey
        , nodes = nodeDict
        , order = List.map .id g.nodes
        , outgoing = outgoing
        , joinsBySource = joinsBySource
        , joinDestinations = joinDests
        , edges = g.edges
        , routes = g.routes
        , joins = g.joins
        , starts = g.starts
        , channels = channels
        , version = g.version
        , limits = g.limits
        }


{-| Returns a `no-channels` error when the definition has no channel registry.
-}
checkChannels : Maybe (Registry state update) -> List (ValidationFinding nodeId)
checkChannels channels =
    case channels of
        Just _ ->
            []

        Nothing ->
            [ { severity = Error
              , code = "no-channels"
              , message = "the graph has no channel registry; call Superstep.withChannels"
              , node = Nothing
              }
            ]


{-| Returns a `no-start` error when the definition has no start rule.
-}
checkStarts : List (StartRule nodeId state) -> List (ValidationFinding nodeId)
checkStarts starts =
    if List.isEmpty starts then
        [ { severity = Error
          , code = "no-start"
          , message = "the graph has no start rule; call Superstep.startAt or Superstep.startWith"
          , node = Nothing
          }
        ]

    else
        []


{-| Returns a `duplicate-node-key` error for each node key shared by more than
one node, saying how many share it.
-}
checkDuplicateKeys :
    (nodeId -> String)
    -> List (Node nodeId state update event effect)
    -> List (ValidationFinding nodeId)
checkDuplicateKeys nodeKey nodes =
    let
        counts =
            List.foldl
                (\n acc -> Dict.update (nodeKey n.id) (\c -> Just (Maybe.withDefault 0 c + 1)) acc)
                Dict.empty
                nodes
    in
    counts
        |> Dict.toList
        |> List.filter (\( _, c ) -> c > 1)
        |> List.map
            (\( key, c ) ->
                { severity = Error
                , code = "duplicate-node-key"
                , message =
                    "node key '"
                        ++ key
                        ++ "' is defined "
                        ++ String.fromInt c
                        ++ " times (duplicate node or key collision)"
                , node = Nothing
                }
            )


{-| Returns an `unknown-node` error for each node an edge names that the graph
does not have, whether as source or target.
-}
checkEdgeRefs :
    (nodeId -> String)
    -> (nodeId -> Bool)
    -> List (EdgeDefinition nodeId state)
    -> List (ValidationFinding nodeId)
checkEdgeRefs nodeKey keyExists edges =
    List.concatMap
        (\edge ->
            case edge of
                DirectEdge from to ->
                    missingRefs nodeKey keyExists "edge" [ from, to ]

                FanOutWhen from _ to ->
                    missingRefs nodeKey keyExists "conditional edge" [ from, to ]

                Terminal from _ ->
                    missingRefs nodeKey keyExists "terminal edge" [ from ]

                SelectGroup from arms ->
                    missingRefs nodeKey keyExists "branch" (from :: armTargets arms)
        )
        edges


{-| Returns the nodes the arms of a select group can schedule, in order.
-}
armTargets : List (SelectArm nodeId state) -> List nodeId
armTargets arms =
    List.filterMap
        (\arm ->
            case arm of
                ArmTo _ to ->
                    Just to

                ArmEnd _ ->
                    Nothing
        )
        arms


{-| Returns the errors in each join: sources or a destination that the graph
does not have, no sources, an `AtLeast n` that its sources cannot meet, and,
for a region join, a region containing the destination or a `DetachRemaining`
policy.

The handler a `RouteFailuresTo` policy names is not checked, so an unknown one
compiles.

`DetachRemaining` is rejected on a region join even though no remaining-branch
policy changes how a join runs.

-}
checkJoinRefs :
    (nodeId -> String)
    -> (nodeId -> Bool)
    -> List (JoinDefinition nodeId)
    -> List (ValidationFinding nodeId)
checkJoinRefs nodeKey keyExists joins =
    List.concatMap
        (\join ->
            let
                sources =
                    Edge.joinSources join

                refFindings =
                    missingRefs nodeKey keyExists "join" (Edge.joinDestination join :: sources)

                emptyFindings =
                    if List.isEmpty sources then
                        [ { severity = Error
                          , code = "empty-join"
                          , message = "join into '" ++ nodeKey (Edge.joinDestination join) ++ "' has no sources"
                          , node = Just (Edge.joinDestination join)
                          }
                        ]

                    else
                        []

                policyFindings =
                    case Edge.joinPolicy join of
                        AtLeast n ->
                            if n < 1 || n > List.length sources then
                                [ { severity = Error
                                  , code = "unsatisfiable-join"
                                  , message =
                                        "join into '"
                                            ++ nodeKey (Edge.joinDestination join)
                                            ++ "' requires AtLeast "
                                            ++ String.fromInt n
                                            ++ " of "
                                            ++ String.fromInt (List.length sources)
                                            ++ " sources"
                                  , node = Just (Edge.joinDestination join)
                                  }
                                ]

                            else
                                []

                        _ ->
                            []
                region =
                    Edge.joinRegion join

                destKey =
                    nodeKey (Edge.joinDestination join)

                regionFindings =
                    if List.isEmpty region then
                        []

                    else
                        List.concat
                            [ if List.member (Edge.joinDestination join) region then
                                [ { severity = Error
                                  , code = "join-region-contains-destination"
                                  , message =
                                        "region join into '"
                                            ++ destKey
                                            ++ "' lists its own destination as a region member"
                                  , node = Just (Edge.joinDestination join)
                                  }
                                ]

                              else
                                []
                            , case Edge.joinRemaining join of
                                DetachRemaining ->
                                    [ { severity = Error
                                      , code = "join-region-detach"
                                      , message =
                                            "region join into '"
                                                ++ destKey
                                                ++ "' cannot use DetachRemaining"
                                      , node = Just (Edge.joinDestination join)
                                      }
                                    ]

                                _ ->
                                    []
                            ]
            in
            refFindings ++ emptyFindings ++ policyFindings ++ regionFindings
        )
        joins


{-| Returns an `unknown-node` error for each route whose target the graph does
not have, naming the route by its label.
-}
checkRouteRefs :
    (nodeId -> String)
    -> (nodeId -> Bool)
    -> List (Edge.RouteDefinition nodeId event)
    -> List (ValidationFinding nodeId)
checkRouteRefs nodeKey keyExists routes =
    List.concatMap
        (\r -> missingRefs nodeKey keyExists ("route '" ++ r.label ++ "'") [ r.target ])
        routes


{-| Returns an `unknown-start-node` error for each start rule whose node the
graph does not have.
-}
checkStartRefs :
    (nodeId -> Bool)
    -> List (StartRule nodeId state)
    -> List (ValidationFinding nodeId)
checkStartRefs keyExists starts =
    List.filterMap
        (\rule ->
            let
                id =
                    case rule of
                        StartAlways n ->
                            n

                        StartWhen _ n ->
                            n

                        StartOtherwise n ->
                            n
            in
            if keyExists id then
                Nothing

            else
                Just
                    { severity = Error
                    , code = "unknown-start-node"
                    , message = "start rule references an undefined node"
                    , node = Just id
                    }
        )
        starts


{-| Returns an `unknown-node` error for each of `ids` that the graph does not
have, with `context` saying what referred to it.
-}
missingRefs :
    (nodeId -> String)
    -> (nodeId -> Bool)
    -> String
    -> List nodeId
    -> List (ValidationFinding nodeId)
missingRefs nodeKey keyExists context ids =
    List.filterMap
        (\id ->
            if keyExists id then
                Nothing

            else
                Just
                    { severity = Error
                    , code = "unknown-node"
                    , message = context ++ " references undefined node '" ++ nodeKey id ++ "'"
                    , node = Just id
                    }
        )
        ids


{-| Returns a `non-positive-limit` error for each limit that is zero or
negative. A `maxSupersteps` of `Nothing` is no limit, and is not checked.
-}
checkLimits : RuntimeLimits -> List (ValidationFinding nodeId)
checkLimits limits =
    let
        positive name value =
            if value <= 0 then
                [ { severity = Error
                  , code = "non-positive-limit"
                  , message = "runtime limit " ++ name ++ " must be positive"
                  , node = Nothing
                  }
                ]

            else
                []
    in
    List.concat
        [ positive "maxNodeEvaluationsPerReduction" limits.maxNodeEvaluationsPerReduction
        , positive "maxActivationsPerSuperstep" limits.maxActivationsPerSuperstep
        , positive "maxFanOut" limits.maxFanOut
        , case limits.maxSupersteps of
            Just n ->
                positive "maxSupersteps" n

            Nothing ->
                []
        ]


{-| Returns the `unreachable-node` and `no-path-to-termination` warnings, as
`compile` describes them.

Both are breadth-first searches over the same graph of control edges and join
edges. The first searches forward from every start node. The second searches
backward from every node that ends a branch, and is reported only for nodes
the first reached.

-}
reachabilityWarnings :
    (nodeId -> String)
    -> { g | starts : List (StartRule nodeId state), nodes : List (Node nodeId state update event effect), edges : List (EdgeDefinition nodeId state), joins : List (JoinDefinition nodeId) }
    -> List (ValidationFinding nodeId)
reachabilityWarnings nodeKey g =
    let
        keyOf =
            nodeKey

        allKeys =
            List.map (\n -> keyOf n.id) g.nodes

        -- Every predicate is taken as true, and a join counts as an edge from
        -- each source to the destination.
        forward : Dict String (List String)
        forward =
            List.foldl
                (\edge acc ->
                    case edge of
                        DirectEdge from to ->
                            addAdj (keyOf from) (keyOf to) acc

                        FanOutWhen from _ to ->
                            addAdj (keyOf from) (keyOf to) acc

                        Terminal _ _ ->
                            acc

                        SelectGroup from arms ->
                            List.foldl (\to a -> addAdj (keyOf from) (keyOf to) a) acc (armTargets arms)
                )
                Dict.empty
                g.edges
                |> (\base ->
                        List.foldl
                            (\join acc ->
                                List.foldl
                                    (\src a -> addAdj (keyOf src) (keyOf (Edge.joinDestination join)) a)
                                    acc
                                    (Edge.joinSources join)
                            )
                            base
                            g.joins
                   )

        startKeys =
            List.map
                (\rule ->
                    case rule of
                        StartAlways n ->
                            keyOf n

                        StartWhen _ n ->
                            keyOf n

                        StartOtherwise n ->
                            keyOf n
                )
                g.starts

        reachable =
            bfs forward (Set.fromList startKeys)

        unreachable =
            g.nodes
                |> List.filter (\n -> not (Set.member (keyOf n.id) reachable))
                |> List.map
                    (\n ->
                        { severity = Warning
                        , code = "unreachable-node"
                        , message = "node '" ++ keyOf n.id ++ "' is not reachable from any start"
                        , node = Just n.id
                        }
                    )

        -- Only an explicit end counts. A node with no outgoing edges does not.
        terminalKeys =
            g.edges
                |> List.filterMap
                    (\edge ->
                        case edge of
                            Terminal from _ ->
                                Just (keyOf from)

                            SelectGroup from arms ->
                                if List.any isArmEnd arms then
                                    Just (keyOf from)

                                else
                                    Nothing

                            _ ->
                                Nothing
                    )
                |> Set.fromList

        backward =
            invertAdj allKeys forward

        canTerminate =
            bfs backward terminalKeys

        stuck =
            g.nodes
                |> List.filter (\n -> Set.member (keyOf n.id) reachable)
                |> List.filter (\n -> not (Set.member (keyOf n.id) canTerminate))
                |> List.map
                    (\n ->
                        { severity = Warning
                        , code = "no-path-to-termination"
                        , message = "node '" ++ keyOf n.id ++ "' has no path to termination (possible infinite loop)"
                        , node = Just n.id
                        }
                    )
    in
    unreachable ++ stuck


{-| Tells whether a select arm is one that ends the branch.
-}
isArmEnd : SelectArm nodeId state -> Bool
isArmEnd arm =
    case arm of
        ArmEnd _ ->
            True

        ArmTo _ _ ->
            False


{-| Adds an edge from `from` to `to` in an adjacency map keyed by node key.
-}
addAdj : String -> String -> Dict String (List String) -> Dict String (List String)
addAdj from to dict =
    Dict.update from (\ms -> Just (to :: Maybe.withDefault [] ms)) dict


{-| Returns the adjacency map with every edge reversed. The list of keys is
ignored.
-}
invertAdj : List String -> Dict String (List String) -> Dict String (List String)
invertAdj _ forward =
    Dict.foldl
        (\from tos acc ->
            List.foldl (\to a -> addAdj to from a) acc tos
        )
        Dict.empty
        forward


{-| Returns every node key reachable in `adj` from `seeds`, the seeds
included.
-}
bfs : Dict String (List String) -> Set String -> Set String
bfs adj seeds =
    bfsHelp adj (Set.toList seeds) seeds


{-| Returns `visited` extended by everything reachable from `frontier`. Every
key in `frontier` is already in `visited`.
-}
bfsHelp : Dict String (List String) -> List String -> Set String -> Set String
bfsHelp adj frontier visited =
    case frontier of
        [] ->
            visited

        key :: rest ->
            let
                neighbours =
                    Dict.get key adj |> Maybe.withDefault []

                fresh =
                    List.filter (\n -> not (Set.member n visited)) neighbours
            in
            bfsHelp adj
                (rest ++ fresh)
                (List.foldl Set.insert visited fresh)



-- ACCESSORS ----------------------------------------------------------------


{-| Returns the node-key function the graph was compiled with.
-}
graphNodeKey : CompiledGraph nodeId state update event effect -> (nodeId -> String)
graphNodeKey (CompiledGraph c) =
    c.nodeKey


{-| Returns the version the graph was created with by `empty`.
-}
graphVersion : CompiledGraph nodeId state update event effect -> GraphVersion
graphVersion (CompiledGraph c) =
    c.version


{-| Returns the graph's runtime limits.
-}
graphLimits : CompiledGraph nodeId state update event effect -> RuntimeLimits
graphLimits (CompiledGraph c) =
    c.limits


{-| Returns the graph's channel registry.
-}
graphChannels : CompiledGraph nodeId state update event effect -> Registry state update
graphChannels (CompiledGraph c) =
    c.channels


{-| Returns the node with the given node key, or `Nothing` if the graph has
none.
-}
lookupNode :
    CompiledGraph nodeId state update event effect
    -> String
    -> Maybe (Node nodeId state update event effect)
lookupNode (CompiledGraph c) key =
    Dict.get key c.nodes


{-| Returns the control edges out of the node with the given node key,
indexed for evaluation. A node with no control edges, or a key the graph does
not have, gives `Superstep.Edge.emptyOutgoing`.
-}
outgoingOf : CompiledGraph nodeId state update event effect -> String -> Outgoing nodeId state
outgoingOf (CompiledGraph c) key =
    Dict.get key c.outgoing |> Maybe.withDefault Edge.emptyOutgoing


{-| Returns the joins that have the node with the given node key as a source,
in the order they were added. For a region join, every node in its region is a
source.
-}
joinsFrom : CompiledGraph nodeId state update event effect -> String -> List (JoinDefinition nodeId)
joinsFrom (CompiledGraph c) key =
    Dict.get key c.joinsBySource |> Maybe.withDefault []


{-| Tells whether the node with the given node key is the destination of any
join.
-}
isJoinDestination : CompiledGraph nodeId state update event effect -> String -> Bool
isJoinDestination (CompiledGraph c) key =
    Set.member key c.joinDestinations


{-| Returns the graph's start rules, in the order they were added.
-}
startRules : CompiledGraph nodeId state update event effect -> List (StartRule nodeId state)
startRules (CompiledGraph c) =
    c.starts


{-| Returns the graph's node ids in the order the nodes were added.
-}
nodeOrder : CompiledGraph nodeId state update event effect -> List nodeId
nodeOrder (CompiledGraph c) =
    c.order


{-| Returns the graph's control edges, in the order they were added.
-}
allEdges : CompiledGraph nodeId state update event effect -> List (EdgeDefinition nodeId state)
allEdges (CompiledGraph c) =
    c.edges


{-| Returns the graph's routes, in the order they were added.
-}
allRoutes : CompiledGraph nodeId state update event effect -> List (Edge.RouteDefinition nodeId event)
allRoutes (CompiledGraph c) =
    c.routes


{-| Returns the graph's joins, in the order they were added.
-}
allJoins : CompiledGraph nodeId state update event effect -> List (JoinDefinition nodeId)
allJoins (CompiledGraph c) =
    c.joins


{-| Returns the graph's node keys ordered by `String` comparison, which compares
character codes, so "Zeta" sorts before "alpha". This is not the order the
nodes were added; `nodeOrder` gives that.
-}
nodeKeys : CompiledGraph nodeId state update event effect -> List String
nodeKeys (CompiledGraph c) =
    Dict.keys c.nodes

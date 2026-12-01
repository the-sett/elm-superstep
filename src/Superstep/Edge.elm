module Superstep.Edge exposing
    ( EdgeDefinition(..), SelectArm(..), edgeSource
    , RouteDefinition
    , JoinDefinition(..), JoinPolicy(..), JoinFailurePolicy(..), RemainingBranchPolicy(..)
    , joinSources, joinRegion, joinDestination, joinPolicy, joinFailurePolicy, joinRemaining
    , Outgoing, emptyOutgoing, addEdge, routeOutgoing, RouteResult
    )

{-| This module declares a graph's control flow as data, so that it can be
indexed before a run, evaluated during one, and walked to draw or check the
graph, rather than being hidden inside node functions.

A node is one step of the graph, and an instance is one run of a node. What
happens after an instance is decided by two kinds of declaration, control edges
and joins, which act at different moments. A third kind, routes, delivers
events.

A _control edge_ (`EdgeDefinition`) leads out of a source node and is evaluated
when an instance of that node completes. The engine in `Superstep.Runtime` runs
instances in supersteps: a _superstep_ is one round in which a batch of
instances all run against the same snapshot of the state. The engine evaluates
control edges only after the whole superstep's state updates have been
committed, so a predicate always sees the state that the completion produced.
Where several conditional edges could be taken, a fan-out edge is judged on its
own, so every one whose predicate holds is taken, while a select group takes
only the first of its arms, in order, whose predicate holds.

A _branch_ is the chain of instances that follows from one scheduling: an
instance, the successors it schedules, their successors, and so on. An edge or
an arm can also _end the branch_, which means that none of the destinations of
the control edges out of that completion is scheduled.

A _route_ (`RouteDefinition`) delivers events to nodes. It is not triggered by
an instance finishing. It reaches only instances that are already active, and
never creates one.

A _join_ (`JoinDefinition`) schedules its destination once enough of a set of
source branches have finished, rather than on any one of them. It is kept apart
from the edges because its source is a set of nodes rather than one node, and
because it carries policies saying when it fires and what a failure means.

This module holds the declarations and evaluates control edges against a state.
When that evaluation happens, and what routes and joins do, is decided by the
engine; the meanings given below are the ones it applies.


# Control edges

@docs EdgeDefinition, SelectArm, edgeSource


# Routes

@docs RouteDefinition


# Joins

@docs JoinDefinition, JoinPolicy, JoinFailurePolicy, RemainingBranchPolicy
@docs joinSources, joinRegion, joinDestination, joinPolicy, joinFailurePolicy, joinRemaining


# Evaluating control edges

All the control edges out of one node, gathered into an `Outgoing` and evaluated
together.

@docs Outgoing, emptyOutgoing, addEdge, routeOutgoing, RouteResult

-}


{-| A control edge out of a source node. The source is the first argument of
every constructor.

Control edges are followed only when an instance of the source node completes,
and not when that completion ends its branch, through a `Terminal` edge whose
predicate holds or a matching `ArmEnd` arm, or when the node's reaction carries
`EndBranch` (from `Superstep.Node`).

`DirectEdge` schedules its destination whenever the control edges are followed.

`FanOutWhen` schedules its destination when its predicate holds.

`Terminal` ends the branch when its predicate holds. When a branch ends, the
engine schedules none of the destinations of any control edge out of that
completion, including those whose predicates hold. Successors that the node's
reaction asked for directly are still scheduled, unless the reaction also
carries `EndBranch`, in which case nothing is scheduled.

`SelectGroup` takes the first of its arms, in list order, whose predicate holds,
and does nothing when none does.

-}
type EdgeDefinition nodeId state
    = DirectEdge nodeId nodeId
    | FanOutWhen nodeId (state -> Bool) nodeId
    | Terminal nodeId (state -> Bool)
    | SelectGroup nodeId (List (SelectArm nodeId state))


{-| One arm of a `SelectGroup`: a predicate, and what happens when this is the
first arm in the group whose predicate holds.

`ArmTo` schedules the node it names. `ArmEnd` ends the branch, with the same
effect as a `Terminal` edge whose predicate holds.

An arm whose predicate is `always True` matches whenever it is reached, so
placed last it is the group's fallback. `Superstep.otherwise` and
`Superstep.endOtherwise` are such arms.

-}
type SelectArm nodeId state
    = ArmTo (state -> Bool) nodeId
    | ArmEnd (state -> Bool)


{-| Returns the node that `edge` leads out of.
-}
edgeSource : EdgeDefinition nodeId state -> nodeId
edgeSource edge =
    case edge of
        DirectEdge from _ ->
            from

        FanOutWhen from _ _ ->
            from

        Terminal from _ ->
            from

        SelectGroup from _ ->
            from



-- EVENT ROUTING ------------------------------------------------------------


{-| A route, which sends the events that `matches` accepts to the node `target`.

An event, whether it comes from outside the execution or was published by a
node, goes to every active instance of `target` when `matches` holds for it. A
route never activates a node, so an event that reaches no active instance
through any route is dropped.

`label` names the route wherever it is drawn or reported, since the predicate
itself cannot be shown.

-}
type alias RouteDefinition nodeId event =
    { matches : event -> Bool
    , target : nodeId
    , label : String
    }



-- JOINS --------------------------------------------------------------------


{-| A join: a destination node that is scheduled once enough of a set of source
branches have finished, together with the policies that say when that is and
what a failure does.

The engine applies a join separately within each _fan-out group_. A fan-out
group is the set of branches opened by one instance that scheduled two or more
successors, so a join brings together the branches of one fan-out and never
mixes them with those of another. A successor scheduled on its own stays in the
group of the instance that scheduled it, and start nodes are placed in a group
of their own, the root group. Each instance of a source node scheduled into
the group is registered with the join, and the policies are judged against the
registered instances. Once the join has fired, failed, or routed its failures,
it is finished for that group, and anything that reaches it afterwards is
ignored.

`region` is `[]` for an ordinary join. A non-empty region makes a _region join_.
An ordinary join can only judge the instances registered so far, which is right
when a whole fan-out is scheduled in one superstep, but not when a branch passes
through several nodes before it rejoins, because the later instances of that
branch are registered too late. A region join also waits for the region to be
_quiescent_: no instance of any region node is active or scheduled in the
group. Wherever the join waits for everything, which is under `AllCompleted`
and under the failure policies that wait for every source to resolve, it
requires quiescence in addition to every registered instance having completed,
or under those failure policies resolved. A region instance suspended on an
interrupt is neither active nor scheduled, but it has not resolved, so it still
holds the join. `AnyCompleted` and `AtLeast n` still fire as early as they
otherwise would. Only instances of the nodes in `sources` are registered, so a
region join lists its region nodes among its sources, as `Superstep.joinRegion`
does.

`remaining` is never acted on; see `RemainingBranchPolicy`.

-}
type JoinDefinition nodeId
    = JoinDefinition
        { sources : List nodeId
        , region : List nodeId
        , policy : JoinPolicy
        , failurePolicy : JoinFailurePolicy nodeId
        , remaining : RemainingBranchPolicy
        , to : nodeId
        }


{-| When a join fires, as a count of completed sources.

What counts as one source depends on the join. When it names more than one
distinct source node, each node is one source, and has completed only when every
instance of it registered with the join has completed. When it names a single
node, or is a region join, each registered instance is one source.

`AllCompleted` fires when every source has completed, and never while none is
registered. `AnyCompleted` fires on the first completed source. `AtLeast n`
fires once `n` sources have completed; compiling a graph rejects an `n` that is
less than 1 or greater than the number of entries in the join's sources.

The failure policy can override these rules. Under `WaitForAllThenFail` the
join policy is not consulted, and the join fires only once every source has
resolved and none has failed. Under `ContinueWithSuccesses`, `AllCompleted`
fires once every source has resolved and at least one has completed.

-}
type JoinPolicy
    = AllCompleted
    | AnyCompleted
    | AtLeast Int


{-| What a join does when a source fails. A source has _resolved_ once it has
either completed or failed without being retried, and a join that fails makes
the execution fail.

`FailFast` fails the join as soon as any registered instance has failed without
being retried, unless the completed sources already meet the join policy, in
which case it fires.

`WaitForAllThenFail` waits until every source has resolved, whatever the join
policy, and then fires if none failed and fails otherwise.

`ContinueWithSuccesses` never fails the join early because of a failure; a
failed source only counts towards every source having resolved. Under
`AnyCompleted` or `AtLeast n` it fires as soon as the completed sources meet
the policy. Under `AllCompleted` it waits until every source has resolved and
fires if at least one completed. In each case it fails once every source has
resolved without that happening.

`RouteFailuresTo` decides as `FailFast` does, but where `FailFast` would fail
the join it schedules the named node, once, in place of the destination.

-}
type JoinFailurePolicy nodeId
    = FailFast
    | WaitForAllThenFail
    | ContinueWithSuccesses
    | RouteFailuresTo nodeId


{-| What a join declares should happen to source branches that are still
running when it fires.

The engine never reads this value. Whichever constructor is given, branches
still running carry on as if `LetBranchesFinish` had been given:
`CancelRemaining` cancels nothing, and `DetachRemaining` detaches nothing. The
value appears in the description `Superstep.Topology` gives of a graph, and
compiling a graph rejects `DetachRemaining` on a region join.

-}
type RemainingBranchPolicy
    = LetBranchesFinish
    | CancelRemaining
    | DetachRemaining


{-| Returns the source nodes of a join.
-}
joinSources : JoinDefinition nodeId -> List nodeId
joinSources (JoinDefinition j) =
    j.sources


{-| Returns the region nodes of a region join, or `[]` for an ordinary join. See
`JoinDefinition` for what a region changes.
-}
joinRegion : JoinDefinition nodeId -> List nodeId
joinRegion (JoinDefinition j) =
    j.region


{-| Returns the node a join schedules when it fires.
-}
joinDestination : JoinDefinition nodeId -> nodeId
joinDestination (JoinDefinition j) =
    j.to


{-| Returns the policy that says when a join fires.
-}
joinPolicy : JoinDefinition nodeId -> JoinPolicy
joinPolicy (JoinDefinition j) =
    j.policy


{-| Returns the policy that says what a join does when a source fails.
-}
joinFailurePolicy : JoinDefinition nodeId -> JoinFailurePolicy nodeId
joinFailurePolicy (JoinDefinition j) =
    j.failurePolicy


{-| Returns the policy a join declares for branches still running when it
fires, which the engine never acts on.
-}
joinRemaining : JoinDefinition nodeId -> RemainingBranchPolicy
joinRemaining (JoinDefinition j) =
    j.remaining



-- COMPILED OUTGOING ROUTING ------------------------------------------------


{-| Every control edge out of one node, sorted by kind so that they can be
evaluated together.

Each list keeps the edges of its kind in the order they were added. `selects`
holds one entry per select group, each with its arms in order, and `terminals`
holds the predicates of the `Terminal` edges.

-}
type alias Outgoing nodeId state =
    { direct : List nodeId
    , fanout : List ( state -> Bool, nodeId )
    , selects : List (List (SelectArm nodeId state))
    , terminals : List (state -> Bool)
    }


{-| The control edges of a node with none: it schedules nothing and never ends
the branch.
-}
emptyOutgoing : Outgoing nodeId state
emptyOutgoing =
    { direct = [], fanout = [], selects = [], terminals = [] }


{-| Adds `edge` to `out`, after any edges of the same kind already there.

The source of `edge` is not looked at, so every edge added to one `Outgoing`
should lead out of the same node.

-}
addEdge : EdgeDefinition nodeId state -> Outgoing nodeId state -> Outgoing nodeId state
addEdge edge out =
    case edge of
        DirectEdge _ to ->
            { out | direct = out.direct ++ [ to ] }

        FanOutWhen _ pred to ->
            { out | fanout = out.fanout ++ [ ( pred, to ) ] }

        Terminal _ pred ->
            { out | terminals = out.terminals ++ [ pred ] }

        SelectGroup _ arms ->
            { out | selects = out.selects ++ [ arms ] }


{-| What a node's control edges decide for one state.

`targets` are the nodes to schedule, in order, and can name a node more than
once. `ended` is `True` when a `Terminal` edge's predicate held or a select
group's first matching arm was an `ArmEnd`. `targets` is filled in whether or
not `ended` is set, so a caller that honours the end of a branch must discard
them itself.

-}
type alias RouteResult nodeId =
    { targets : List nodeId
    , ended : Bool
    }


{-| Evaluates every control edge in `out` against `state`, and returns the nodes
to schedule and whether the branch ended.

The targets are every direct destination, then every fan-out destination whose
predicate holds, then the node named by the first matching arm of each select
group, each part in the order its edges were added. A select group whose first
matching arm is an `ArmEnd`, or in which no arm matches, adds no target.

-}
routeOutgoing : Outgoing nodeId state -> state -> RouteResult nodeId
routeOutgoing out state =
    let
        fanoutTargets =
            out.fanout
                |> List.filter (\( pred, _ ) -> pred state)
                |> List.map Tuple.second

        selectOutcomes =
            List.map (firstArm state) out.selects

        selectTargets =
            List.filterMap identity selectOutcomes

        selectEnded =
            -- A matched arm with no target is an ArmEnd.
            List.any (\( matched, target ) -> matched && target == Nothing)
                (List.map (firstArmTagged state) out.selects)

        terminalEnded =
            List.any (\pred -> pred state) out.terminals
    in
    { targets = out.direct ++ fanoutTargets ++ selectTargets
    , ended = selectEnded || terminalEnded
    }


{-| Returns the node named by the first arm in `arms` whose predicate holds for
`state`, or `Nothing` if that arm is an `ArmEnd` or no arm matches.
-}
firstArm : state -> List (SelectArm nodeId state) -> Maybe nodeId
firstArm state arms =
    Tuple.second (firstArmTagged state arms)


{-| Returns the answer `firstArm` gives, paired with whether any arm matched,
which is what tells a matched `ArmEnd` apart from no match at all.
-}
firstArmTagged : state -> List (SelectArm nodeId state) -> ( Bool, Maybe nodeId )
firstArmTagged state arms =
    case arms of
        [] ->
            ( False, Nothing )

        (ArmTo pred to) :: rest ->
            if pred state then
                ( True, Just to )

            else
                firstArmTagged state rest

        (ArmEnd pred) :: rest ->
            if pred state then
                ( True, Nothing )

            else
                firstArmTagged state rest

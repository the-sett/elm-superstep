module Superstep.Edge exposing
    ( EdgeDefinition(..), SelectArm(..), edgeSource
    , RouteDefinition
    , JoinDefinition(..), JoinPolicy(..), JoinFailurePolicy(..), RemainingBranchPolicy(..)
    , joinSources, joinDestination, joinPolicy, joinFailurePolicy, joinRemaining
    , Outgoing, emptyOutgoing, addEdge, routeOutgoing, RouteResult
    )

{-| Edges are explicit, inspectable data. They are evaluated only **after** the
state updates of a superstep have been committed, so routing always observes a
consistent snapshot (design §7).

Two conditional shapes exist, matching the two well-defined semantics for
multiple matching branches (design §7.2):

  - **fan-out** (`FanOutWhen`): schedule every matching destination;
  - **select** (`SelectGroup`): choose the first matching arm by order.

Joins are scheduling barriers and are modelled separately from edges because
their source is a set and they carry policy.

@docs EdgeDefinition, SelectArm, edgeSource
@docs RouteDefinition
@docs JoinDefinition, JoinPolicy, JoinFailurePolicy, RemainingBranchPolicy
@docs joinSources, joinDestination, joinPolicy, joinFailurePolicy, joinRemaining
@docs Outgoing, emptyOutgoing, addEdge, routeOutgoing, RouteResult

-}


{-| A routing edge out of a source node.

  - `DirectEdge from to` — always schedule `to`.
  - `FanOutWhen from pred to` — schedule `to` if `pred` holds (independent).
  - `Terminal from pred` — end the branch if `pred` holds.
  - `SelectGroup from arms` — first matching arm wins (exclusive branch).

-}
type EdgeDefinition nodeId state
    = DirectEdge nodeId nodeId
    | FanOutWhen nodeId (state -> Bool) nodeId
    | Terminal nodeId (state -> Bool)
    | SelectGroup nodeId (List (SelectArm nodeId state))


{-| An arm of a `SelectGroup`. `ArmTo` routes to a node; `ArmEnd` terminates.
`Superstep.otherwise`/`Superstep.endOtherwise` are arms with an always-true predicate.
-}
type SelectArm nodeId state
    = ArmTo (state -> Bool) nodeId
    | ArmEnd (state -> Bool)


{-| The source node an edge routes out of.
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


{-| An event-routing edge: deliver matching external (or `Publish`ed) events
to the **active** instances of `target`. Routing is how long-lived nodes hear
about the world; it never activates an inactive node (activation comes from
start rules and control edges). The predicate cannot be visualised, so
`label` names it in diagrams.
-}
type alias RouteDefinition nodeId event =
    { matches : event -> Bool
    , target : nodeId
    , label : String
    }



-- JOINS --------------------------------------------------------------------


{-| A join barrier: a destination `to` that waits on a set of `sources`,
combined with the policy governing when it fires and how failures and
still-running branches are handled.
-}
type JoinDefinition nodeId
    = JoinDefinition
        { sources : List nodeId
        , policy : JoinPolicy
        , failurePolicy : JoinFailurePolicy nodeId
        , remaining : RemainingBranchPolicy
        , to : nodeId
        }


{-| When a join fires: on all sources completing, on any one, or on at least
`n`.
-}
type JoinPolicy
    = AllCompleted
    | AnyCompleted
    | AtLeast Int


{-| What a join does when a source branch fails: fail immediately, wait for the
rest then fail, continue with the successes, or route the failure elsewhere.
-}
type JoinFailurePolicy nodeId
    = FailFast
    | WaitForAllThenFail
    | ContinueWithSuccesses
    | RouteFailuresTo nodeId


{-| What happens to source branches still running once a join has fired: let
them finish, cancel them, or detach them to run independently.
-}
type RemainingBranchPolicy
    = LetBranchesFinish
    | CancelRemaining
    | DetachRemaining


{-| The source nodes a join waits on.
-}
joinSources : JoinDefinition nodeId -> List nodeId
joinSources (JoinDefinition j) =
    j.sources


{-| The destination node a join routes to once it fires.
-}
joinDestination : JoinDefinition nodeId -> nodeId
joinDestination (JoinDefinition j) =
    j.to


{-| The firing policy of a join.
-}
joinPolicy : JoinDefinition nodeId -> JoinPolicy
joinPolicy (JoinDefinition j) =
    j.policy


{-| The failure-handling policy of a join.
-}
joinFailurePolicy : JoinDefinition nodeId -> JoinFailurePolicy nodeId
joinFailurePolicy (JoinDefinition j) =
    j.failurePolicy


{-| The remaining-branch policy of a join.
-}
joinRemaining : JoinDefinition nodeId -> RemainingBranchPolicy
joinRemaining (JoinDefinition j) =
    j.remaining



-- COMPILED OUTGOING ROUTING ------------------------------------------------


{-| The merged routing for one source node, indexed for fast evaluation.
-}
type alias Outgoing nodeId state =
    { direct : List nodeId
    , fanout : List ( state -> Bool, nodeId )
    , selects : List (List (SelectArm nodeId state))
    , terminals : List (state -> Bool)
    }


{-| The empty outgoing routing, before any edges are folded in.
-}
emptyOutgoing : Outgoing nodeId state
emptyOutgoing =
    { direct = [], fanout = [], selects = [], terminals = [] }


{-| Fold one edge into a node's compiled outgoing routing.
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


{-| The outcome of evaluating a node's outgoing routing against committed state.
`targets` are the node ids to schedule next; `ended` is True when an explicit
terminal arm/edge fired.
-}
type alias RouteResult nodeId =
    { targets : List nodeId
    , ended : Bool
    }


{-| Evaluate a node's compiled outgoing routing against the committed state,
producing the next targets to schedule and whether the branch ended.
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
            -- a select group that matched an ArmEnd (represented as a matched
            -- arm producing Nothing target but consuming the group)
            List.any (\( matched, target ) -> matched && target == Nothing)
                (List.map (firstArmTagged state) out.selects)

        terminalEnded =
            List.any (\pred -> pred state) out.terminals
    in
    { targets = out.direct ++ fanoutTargets ++ selectTargets
    , ended = selectEnded || terminalEnded
    }


{-| First matching arm of a select group → its target node id (Nothing if the
matched arm is an `ArmEnd`, or if no arm matches).
-}
firstArm : state -> List (SelectArm nodeId state) -> Maybe nodeId
firstArm state arms =
    Tuple.second (firstArmTagged state arms)


{-| As `firstArm`, but also reports whether *any* arm matched, so a matched
`ArmEnd` (target Nothing) can be distinguished from "no arm matched".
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

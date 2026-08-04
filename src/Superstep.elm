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
    , endAt, endWhen
    , CompiledGraph
    , ValidationFinding, ValidationSeverity(..)
    , CompileResult, compile, compileOrError
    , graphNodeKey, graphVersion, graphLimits, graphChannels
    , lookupNode, outgoingOf, joinsFrom, isJoinDestination
    , startRules, nodeOrder, allEdges, allJoins, allRoutes, nodeKeys
    )

{-| The compute-graph definition DSL, compiler and validator.

A `GraphDefinition` is an explicit, inspectable event-driven program: nodes
(pure event reducers), control edges, event-routing edges, forks, joins,
start rules and terminal conditions. It is untrusted data built with a
declarative, pipeline-friendly DSL; `compile` validates it and produces an
indexed `CompiledGraph`, and only a compiled graph may execute.

No domain concept appears in this model: LLM calls, HTTP requests, compiler
passes and human approvals are all just node reducers emitting opaque effect
values (design `graph-general.md` §4, §19).

@docs GraphDefinition, StartRule, RuntimeLimits, defaultLimits
@docs empty, withChannels, withLimits, addNode
@docs startAt, startWith, startWhen, startOtherwise
@docs connect, connectWhen, fork, route
@docs branchAll, branch, when, otherwise, endOtherwise, finishWhen
@docs joinAll, joinAny, joinAtLeast, joinWith, endAt, endWhen
@docs CompiledGraph, ValidationFinding, ValidationSeverity, CompileResult, compile, compileOrError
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


{-| A graph definition: nodes, control edges, event routes, join barriers,
start rules, the channel registry, execution limits and a version.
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


{-| How execution enters the graph. `StartAlways` nodes are all scheduled;
`StartWhen`/`StartOtherwise` form a first-match group evaluated against the
initial state.
-}
type StartRule nodeId state
    = StartAlways nodeId
    | StartWhen (state -> Bool) nodeId
    | StartOtherwise nodeId


{-| Bounds that keep pure reduction from running forever (design §11.5).
-}
type alias RuntimeLimits =
    { maxNodeEvaluationsPerReduction : Int
    , maxActivationsPerSuperstep : Int
    , maxFanOut : Int
    , maxSupersteps : Maybe Int
    }


{-| Sensible default `RuntimeLimits`.
-}
defaultLimits : RuntimeLimits
defaultLimits =
    { maxNodeEvaluationsPerReduction = 10000
    , maxActivationsPerSuperstep = 1000
    , maxFanOut = 1000
    , maxSupersteps = Just 10000
    }



-- CONSTRUCTION -------------------------------------------------------------


{-| An empty graph at a given version. Channels must be supplied before
compile.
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


{-| Attach the state-channel registry the graph will use. Required before
compile.
-}
withChannels :
    Registry state update
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
withChannels channels (GraphDefinition g) =
    GraphDefinition { g | channels = Just channels }


{-| Override the graph's `RuntimeLimits`.
-}
withLimits :
    RuntimeLimits
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
withLimits limits (GraphDefinition g) =
    GraphDefinition { g | limits = limits }


{-| Add a node under an identifier. The identifier wins over the definition's
own `id`, so the two can never disagree.
-}
addNode :
    nodeId
    -> Node nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
addNode id def (GraphDefinition g) =
    GraphDefinition { g | nodes = g.nodes ++ [ { def | id = id } ] }



-- STARTS -------------------------------------------------------------------


{-| Always schedule this node when execution starts.
-}
startAt :
    nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
startAt id (GraphDefinition g) =
    GraphDefinition { g | starts = g.starts ++ [ StartAlways id ] }


{-| Add a group of start rules (typically built with `startWhen` /
`startOtherwise`) evaluated against the initial state.
-}
startWith :
    List (StartRule nodeId state)
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
startWith rules (GraphDefinition g) =
    GraphDefinition { g | starts = g.starts ++ rules }


{-| A start rule scheduling a node when the predicate holds on the initial state.
-}
startWhen : (state -> Bool) -> nodeId -> StartRule nodeId state
startWhen =
    StartWhen


{-| A start rule scheduling a node when no earlier `startWhen` in the group matched.
-}
startOtherwise : nodeId -> StartRule nodeId state
startOtherwise =
    StartOtherwise



-- EDGES --------------------------------------------------------------------


{-| A direct edge: always route `from` to `to`.
-}
connect :
    nodeId
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
connect from to =
    addEdgeDef (DirectEdge from to)


{-| A conditional fan-out edge: route `from` to `to` when the predicate holds
(independent of any other conditional edge from the same node).
-}
connectWhen :
    nodeId
    -> (state -> Bool)
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
connectWhen from pred to =
    addEdgeDef (FanOutWhen from pred to)


{-| Explicit fork: schedule every listed successor when `from` completes.
Sugar for one `connect` per target — fan-out grouping (and therefore join
barriers) works identically however the fan-out is written.
-}
fork :
    nodeId
    -> List nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
fork from targets def =
    List.foldl (connect from) def targets


{-| An event-routing edge: deliver matching external (or `Publish`ed) events
to the **active** instances of the target node. Routing never activates an
inactive node. The label names the predicate in diagrams.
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


{-| Fan-out: schedule *every* matching destination.
-}
branchAll :
    nodeId
    -> List ( state -> Bool, nodeId )
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
branchAll from arms def =
    List.foldl (\( pred, to ) acc -> addEdgeDef (FanOutWhen from pred to) acc) def arms


{-| Exclusive branch: schedule the first matching arm.
-}
branch :
    nodeId
    -> List (SelectArm nodeId state)
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
branch from arms =
    addEdgeDef (SelectGroup from arms)


{-| A select arm routing to a node when the predicate holds.
-}
when : (state -> Bool) -> nodeId -> SelectArm nodeId state
when =
    ArmTo


{-| A select arm that always routes to a node (default branch).
-}
otherwise : nodeId -> SelectArm nodeId state
otherwise =
    ArmTo (always True)


{-| A select arm that always ends the branch (default terminal).
-}
endOtherwise : SelectArm nodeId state
endOtherwise =
    ArmEnd (always True)


{-| A select arm that ends the branch when the predicate holds.
-}
finishWhen : (state -> Bool) -> SelectArm nodeId state
finishWhen =
    ArmEnd


{-| Mark a node terminal: reaching it ends its branch.
-}
endAt :
    nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
endAt id =
    addEdgeDef (Terminal id (always True))


{-| End a branch from a node when the predicate holds.
-}
endWhen :
    nodeId
    -> (state -> Bool)
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
endWhen from pred =
    addEdgeDef (Terminal from pred)


addEdgeDef :
    EdgeDefinition nodeId state
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
addEdgeDef edge (GraphDefinition g) =
    GraphDefinition { g | edges = g.edges ++ [ edge ] }



-- JOINS --------------------------------------------------------------------


{-| A join that fires once *all* sources have completed. Fail-fast, letting
remaining branches finish.
-}
joinAll :
    List nodeId
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
joinAll sources to =
    addJoin sources AllCompleted to


{-| A join that fires as soon as *any* one source completes.
-}
joinAny :
    List nodeId
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
joinAny sources to =
    addJoin sources AnyCompleted to


{-| A join that fires once at least `n` of its sources have completed.
-}
joinAtLeast :
    Int
    -> List nodeId
    -> nodeId
    -> GraphDefinition nodeId state update event effect
    -> GraphDefinition nodeId state update event effect
joinAtLeast n sources to =
    addJoin sources (AtLeast n) to


{-| A join with an explicit failure policy and remaining-branch policy.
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
    GraphDefinition { g | joins = g.joins ++ [ JoinDefinition spec ] }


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
                            , policy = policy
                            , failurePolicy = FailFast
                            , remaining = LetBranchesFinish
                            , to = to
                            }
                       ]
        }



-- COMPILED GRAPH -----------------------------------------------------------


{-| The validated, indexed graph the runtime executes.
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


{-| The severity of a validation finding. `Error` blocks compilation; `Warning`
does not.
-}
type ValidationSeverity
    = Warning
    | Error


{-| A single validation finding, with a stable `code`, a human-readable
`message` and the offending node when applicable.
-}
type alias ValidationFinding nodeId =
    { severity : ValidationSeverity
    , code : String
    , message : String
    , node : Maybe nodeId
    }


{-| The outcome of `compile`: the `compiled` graph (present iff there are no
errors) alongside the `errors` and `warnings` found.
-}
type alias CompileResult nodeId state update event effect =
    { compiled : Maybe (CompiledGraph nodeId state update event effect)
    , errors : List (ValidationFinding nodeId)
    , warnings : List (ValidationFinding nodeId)
    }


{-| Compile and validate. `compiled` is present iff there are no `Error`
findings; warnings are always reported.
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


{-| Like `compile` but collapses to a `Result`, discarding warnings.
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
            in
            refFindings ++ emptyFindings ++ policyFindings
        )
        joins


checkRouteRefs :
    (nodeId -> String)
    -> (nodeId -> Bool)
    -> List (Edge.RouteDefinition nodeId event)
    -> List (ValidationFinding nodeId)
checkRouteRefs nodeKey keyExists routes =
    List.concatMap
        (\r -> missingRefs nodeKey keyExists ("route '" ++ r.label ++ "'") [ r.target ])
        routes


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


{-| Reachability: warn about nodes unreachable from a start, and nodes with no
path to termination.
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

        -- forward adjacency ignoring predicates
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

        -- nodes that can terminate directly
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


isArmEnd : SelectArm nodeId state -> Bool
isArmEnd arm =
    case arm of
        ArmEnd _ ->
            True

        ArmTo _ _ ->
            False


addAdj : String -> String -> Dict String (List String) -> Dict String (List String)
addAdj from to dict =
    Dict.update from (\ms -> Just (to :: Maybe.withDefault [] ms)) dict


invertAdj : List String -> Dict String (List String) -> Dict String (List String)
invertAdj _ forward =
    Dict.foldl
        (\from tos acc ->
            List.foldl (\to a -> addAdj to from a) acc tos
        )
        Dict.empty
        forward


bfs : Dict String (List String) -> Set String -> Set String
bfs adj seeds =
    bfsHelp adj (Set.toList seeds) seeds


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


{-| The stable node-key function baked into a compiled graph.
-}
graphNodeKey : CompiledGraph nodeId state update event effect -> (nodeId -> String)
graphNodeKey (CompiledGraph c) =
    c.nodeKey


{-| The version stamped on a compiled graph.
-}
graphVersion : CompiledGraph nodeId state update event effect -> GraphVersion
graphVersion (CompiledGraph c) =
    c.version


{-| The runtime limits of a compiled graph.
-}
graphLimits : CompiledGraph nodeId state update event effect -> RuntimeLimits
graphLimits (CompiledGraph c) =
    c.limits


{-| The channel registry of a compiled graph.
-}
graphChannels : CompiledGraph nodeId state update event effect -> Registry state update
graphChannels (CompiledGraph c) =
    c.channels


{-| Look up a node definition by its stable key.
-}
lookupNode :
    CompiledGraph nodeId state update event effect
    -> String
    -> Maybe (Node nodeId state update event effect)
lookupNode (CompiledGraph c) key =
    Dict.get key c.nodes


{-| The compiled outgoing routing for a node key (empty if the node has none).
-}
outgoingOf : CompiledGraph nodeId state update event effect -> String -> Outgoing nodeId state
outgoingOf (CompiledGraph c) key =
    Dict.get key c.outgoing |> Maybe.withDefault Edge.emptyOutgoing


{-| The joins for which the given node key is a source.
-}
joinsFrom : CompiledGraph nodeId state update event effect -> String -> List (JoinDefinition nodeId)
joinsFrom (CompiledGraph c) key =
    Dict.get key c.joinsBySource |> Maybe.withDefault []


{-| Whether the given node key is the destination of any join.
-}
isJoinDestination : CompiledGraph nodeId state update event effect -> String -> Bool
isJoinDestination (CompiledGraph c) key =
    Set.member key c.joinDestinations


{-| The start rules of a compiled graph.
-}
startRules : CompiledGraph nodeId state update event effect -> List (StartRule nodeId state)
startRules (CompiledGraph c) =
    c.starts


{-| The node ids in definition order.
-}
nodeOrder : CompiledGraph nodeId state update event effect -> List nodeId
nodeOrder (CompiledGraph c) =
    c.order


{-| All edges of a compiled graph.
-}
allEdges : CompiledGraph nodeId state update event effect -> List (EdgeDefinition nodeId state)
allEdges (CompiledGraph c) =
    c.edges


{-| All event routes of a compiled graph, in declaration order.
-}
allRoutes : CompiledGraph nodeId state update event effect -> List (Edge.RouteDefinition nodeId event)
allRoutes (CompiledGraph c) =
    c.routes


{-| All joins of a compiled graph.
-}
allJoins : CompiledGraph nodeId state update event effect -> List (JoinDefinition nodeId)
allJoins (CompiledGraph c) =
    c.joins


{-| All node keys of a compiled graph.
-}
nodeKeys : CompiledGraph nodeId state update event effect -> List String
nodeKeys (CompiledGraph c) =
    Dict.keys c.nodes

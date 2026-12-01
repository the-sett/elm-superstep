module Superstep.Topology exposing
    ( Topology, Node, Edge, Join, Route, Finding, Retry, Backoff(..), Limits
    , schemaVersion, fromGraph, withFindings, analyse, stampExpected
    , encode, decoder
    )

{-| A compiled graph is opaque and made largely of functions, so nothing outside
the Elm program can look at its shape. This module describes that shape as
plain data, a _topology_, which encodes to a versioned JSON document and
decodes back, so that other programs can read it.

A topology lists the graph's nodes, its edges, its joins, its event routes, its
runtime limits and, once they are added, the compiler's validation findings
about it. It is the most complete description of a graph the package produces,
but it is not a complete one. Every predicate is a function and cannot be
encoded, so a conditional edge, a select arm, a conditional start rule and a
route appear with no condition, and a node's retry policy appears without its
`retryWhen`. Node handlers do not appear at all.

An edge in a topology is an arrow between nodes, or between a node and one of
two ends that are not nodes: _START_, where an execution begins, and _END_,
where a branch stops. They are written as a missing `from` and a missing `to`,
so no node key has to stand for them. The edges `fromGraph` draws from the
graph's own definition are _declared_ edges. Nodes can also schedule each
other at run time, through the `Activate` and `Spawn` control actions of
`Superstep.Node`, and the graph has no edge for that. An application that
knows about such a connection can add it to the topology as an _annotated_
edge, marked by its `origin`.

Annotated edges matter because of the compiler's reachability warnings.
`Superstep.compile` warns, with the code `unreachable-node`, about a node no
path of declared edges reaches from START. Of the nodes that are reached, it
warns, with `no-path-to-termination`, about each one from which no path of
declared edges leads to END. An unreachable node therefore draws only the
first warning. A node reached only through `Activate` or `Spawn` draws such a
warning even though it can run. So does a node reached only as the failure
handler of a join whose failure policy is `RouteFailuresTo`: `fromGraph` draws
no edge to it and the compiler's search does not follow one, so it is warned
`unreachable-node`. `analyse` walks a topology's edges, annotated ones
included, and `stampExpected` uses its answer to mark each warning the
annotated edges contradict as _expected_.

`channels`, `effects`, `events` and the two `annotations` fields are left empty
by `fromGraph`. The compiled graph cannot enumerate its channels, and effects
and events are application types, so these are for the application to fill in.

The usual order is `fromGraph`, then `withFindings`, then any annotated edges,
then `stampExpected`, then `encode`.


# The document

@docs Topology, Node, Edge, Join, Route, Finding, Retry, Backoff, Limits
@docs schemaVersion


# Building a topology

@docs fromGraph, withFindings


# Reachability

@docs analyse, stampExpected


# JSON

@docs encode, decoder

-}

import Dict exposing (Dict)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode exposing (Value)
import Set exposing (Set)
import Superstep
    exposing
        ( CompiledGraph
        , StartRule(..)
        , ValidationFinding
        , ValidationSeverity(..)
        )
import Superstep.Edge as SEdge
    exposing
        ( EdgeDefinition(..)
        , JoinDefinition
        , JoinFailurePolicy(..)
        , JoinPolicy(..)
        , RemainingBranchPolicy(..)
        , SelectArm(..)
        )
import Superstep.Id as Id
import Superstep.Node as SNode



-- THE DOCUMENT ---------------------------------------------------------------


{-| A description of one compiled graph's structure, as plain data.

`fromGraph` sets `schema` to `schemaVersion`, and `decoder` rejects a document
whose `schema` is anything else. `graphVersion` is the graph's
`Superstep.Id.GraphVersion` as an `Int`. `channels`, `effects`, `events` and
`annotations` are empty from `fromGraph` and are for the application to fill.
`findings` is empty until `withFindings` fills it.

This is a plain record, so any code can change any field. Nothing checks that
a topology still matches the graph it came from.

-}
type alias Topology =
    { schema : String
    , graphVersion : Int
    , limits : Limits
    , channels : List String
    , effects : List String
    , events : List String
    , annotations : Dict String Value
    , nodes : List Node
    , edges : List Edge
    , joins : List Join
    , routes : List Route
    , findings : List Finding
    }


{-| One node of the graph, named by its node key.

`order` is the node's position, from 0, in the order the nodes were added to
the graph definition, not the alphabetical order of their keys.
`isJoinDestination` is `True` when the node is the destination of at least one
join. `annotations` is empty from `fromGraph` and is for the application to
fill.

-}
type alias Node =
    { key : String
    , order : Int
    , isJoinDestination : Bool
    , retry : Retry
    , annotations : Dict String Value
    }


{-| One arrow in the graph: from one node to another, from START to a node, or
from a node to END.

`from = Nothing` means the edge starts at START, and `to = Nothing` means it
ends at END.

`kind` says what drew the edge. `fromGraph` uses seven kinds, each with a fixed
`label` that stands in for any predicate:

  - `start`, from START to a start node, labelled `always`, `when` or
    `otherwise` after the start rule;
  - `direct`, an unconditional control edge, with no label;
  - `when`, a conditional fan-out edge, labelled `when`;
  - `terminal`, to END, labelled `end`;
  - `branch`, one arm of a select group that goes to a node, labelled `branch`;
  - `branchEnd`, one arm of a select group that ends the branch, to END,
    labelled `branch end`;
  - `join`, from one source of a join to its destination, labelled `join all`,
    `join any` or `join ≥n` after the join policy.

`join` is the `id` of the entry in `joins` that a `join` edge belongs to. On
the edges `fromGraph` draws, it is `Nothing` on every other kind. `arm` is a
select arm's position among its group's arms, from 0. On the edges `fromGraph`
draws, it is `Nothing` on every other kind. The arms are tried in that order
and the first whose predicate holds is taken, so a lower index wins.

`origin` is `"declared"` on every edge `fromGraph` draws. An annotated edge is
marked by any other `origin`, `"annotated"` by convention, and may use any
`kind`. `note` is `Nothing` on every edge `fromGraph` draws.

-}
type alias Edge =
    { id : String
    , kind : String
    , from : Maybe String
    , to : Maybe String
    , label : Maybe String
    , join : Maybe String
    , arm : Maybe Int
    , origin : String
    , note : Maybe String
    }


{-| One join declared in the graph: a destination node that waits for a set of
source nodes, and the policies that govern it. Each source is also drawn as a
`join` edge to `to`, and those edges carry this record's `id`.

`policy` is `"allCompleted"`, `"anyCompleted"` or `"atLeast"`, and `atLeast`
holds the count for `"atLeast"` and is `Nothing` otherwise. `failurePolicy` is
`"failFast"`, `"waitForAllThenFail"`, `"continueWithSuccesses"` or
`"routeFailuresTo"`, and `failuresTo` holds the key of the node failures go to
for `"routeFailuresTo"` and is `Nothing` otherwise. `remaining` is
`"letBranchesFinish"`, `"cancelRemaining"` or `"detachRemaining"`, and records
the remaining-branch policy as declared. The engine does not act on it. These
are the values in a topology from `fromGraph`. `decoder` accepts any string in
each of these fields.

`region` is empty for an ordinary join. A non-empty `region` makes this a
_region join_. Under `"allCompleted"`, a region join waits until no instance of
any region node in its fan-out group is still active or scheduled, rather than
only for the instances registered so far. `Superstep.joinRegion` makes every
region node a source as well, so a region join has a `join` edge from each
region node.

-}
type alias Join =
    { id : String
    , sources : List String
    , region : List String
    , to : String
    , policy : String
    , atLeast : Maybe Int
    , failurePolicy : String
    , failuresTo : Maybe String
    , remaining : String
    }


{-| One event route: a label and the key of the node it delivers events to. Its
predicate over events is not included.

A route delivers an event only to instances of `to` that are already active,
and never schedules one. It therefore cannot make a node reachable, so routes
are kept apart from `Edge`s and `analyse` ignores them.

-}
type alias Route =
    { id : String
    , label : String
    , to : String
    }


{-| One validation finding from the compiler, with the node it concerns named by
its node key.

`severity` is `"warning"` or `"error"` in a finding `withFindings` adds.
`expected` is `True` when the edges of the topology, annotated ones included,
contradict the finding. It is `False` until `stampExpected` sets it.

-}
type alias Finding =
    { severity : String
    , code : String
    , message : String
    , node : Maybe String
    , expected : Bool
    }


{-| A node's retry policy without its `retryWhen` predicate, which is a function
and cannot be encoded. `maxAttempts` counts every attempt, the first included.
-}
type alias Retry =
    { maxAttempts : Int
    , backoff : Backoff
    }


{-| The delay a node declares between retry attempts, as in
`Superstep.Node.Backoff`, in a form that can be encoded. Every duration is in
milliseconds.

`Immediate` declares no delay.

`Fixed` carries the one delay used before every retry.

`Exponential` carries the first delay and the largest delay, and `jitter`,
which is `"none"` or `"full"` in a topology from `fromGraph`. `decoder` accepts
any string there.

-}
type Backoff
    = Immediate
    | Fixed Int
    | Exponential { initialMs : Int, maximumMs : Int, jitter : String }


{-| The runtime limits the graph was built with. The record has the same fields
as `Superstep.RuntimeLimits`, so the two are interchangeable. A `maxSupersteps`
of `Nothing` means the superstep counter is not bounded, and is encoded as
`null`.
-}
type alias Limits =
    { maxNodeEvaluationsPerReduction : Int
    , maxActivationsPerSuperstep : Int
    , maxFanOut : Int
    , maxSupersteps : Maybe Int
    }


{-| The name and version of the document format this module writes and reads.
`fromGraph` puts it in `schema`, and `decoder` rejects a document that carries
any other.
-}
schemaVersion : String
schemaVersion =
    "superstep.topology/1"



-- THE WALK -------------------------------------------------------------------


{-| Describes a compiled graph as a topology, with no findings, no annotations
and no channels, effects or events.

The nodes are in the order they were added to the graph definition. The edges
are the start edges, then the control edges, then the join edges. Each kind of
record is numbered by its own counter, from 0, in the order the graph
definition declared the things it describes:

  - `s0`, `s1`, … for start edges, one per start rule;
  - `e0`, `e1`, … for control edges, where a select group draws one edge per
    arm and each arm takes the next number;
  - `j<n>` for the `n`th join in `joins`, and `j<n>s<m>` for the edge from its
    `m`th source;
  - `r0`, `r1`, … for routes, in `routes`.

The letter says which counter an id came from. No id `fromGraph` makes starts
with any other letter, so an application can number its annotated edges with
another prefix without a clash. The ids follow the order of the calls that
built the graph definition, so they identify a record within one graph but
change when those calls are reordered.

-}
fromGraph : CompiledGraph nodeId state update event effect -> Topology
fromGraph graph =
    let
        nodeKey : nodeId -> String
        nodeKey =
            Superstep.graphNodeKey graph
    in
    { schema = schemaVersion
    , graphVersion = Id.graphVersionToInt (Superstep.graphVersion graph)
    , limits = Superstep.graphLimits graph
    , channels = []
    , effects = []
    , events = []
    , annotations = Dict.empty
    , nodes = topologyNodes graph nodeKey
    , edges =
        startEdges nodeKey (Superstep.startRules graph)
            ++ controlEdges nodeKey (Superstep.allEdges graph)
            ++ joinEdges nodeKey (Superstep.allJoins graph)
    , joins = List.indexedMap (joinRecord nodeKey) (Superstep.allJoins graph)
    , routes = List.indexedMap (routeRecord nodeKey) (Superstep.allRoutes graph)
    , findings = []
    }


{-| Replaces the findings of `topology` with `findings`, each naming its node by
the node-key function compiled into `graph`, with `expected` set to `False`.

Taking the graph rather than a key function means a finding's node key is made
by the same function that made the keys of the nodes in a topology from
`fromGraph`, so it names one of them. That holds only when `graph` is the graph
`topology` was made from, and nothing checks this.

Call `stampExpected` after adding any annotated edges to set `expected`.

-}
withFindings :
    CompiledGraph nodeId state update event effect
    -> List (ValidationFinding nodeId)
    -> Topology
    -> Topology
withFindings graph findings topology =
    { topology
        | findings = List.map (flattenFinding (Superstep.graphNodeKey graph)) findings
    }


{-| Returns a `Node` for every node of `graph`, in the order the nodes were
added to the graph definition.

The fallback retry of one attempt with no backoff is never used, because
`Superstep.lookupNode` finds every node that is in that order.

-}
topologyNodes :
    CompiledGraph nodeId state update event effect
    -> (nodeId -> String)
    -> List Node
topologyNodes graph nodeKey =
    Superstep.nodeOrder graph
        |> List.indexedMap
            (\index id ->
                let
                    key =
                        nodeKey id
                in
                { key = key
                , order = index
                , isJoinDestination = Superstep.isJoinDestination graph key
                , retry =
                    Superstep.lookupNode graph key
                        |> Maybe.map (.retry >> retryPolicy)
                        |> Maybe.withDefault { maxAttempts = 1, backoff = Immediate }
                , annotations = Dict.empty
                }
            )


{-| Returns the encodable part of a node's retry policy, leaving out
`retryWhen`.
-}
retryPolicy : SNode.RetryPolicy -> Retry
retryPolicy policy =
    { maxAttempts = policy.maxAttempts
    , backoff =
        case policy.backoff of
            SNode.Immediate ->
                Immediate

            SNode.Fixed ms ->
                Fixed ms

            SNode.Exponential spec ->
                Exponential
                    { initialMs = spec.initial
                    , maximumMs = spec.maximum
                    , jitter =
                        case spec.jitter of
                            SNode.NoJitter ->
                                "none"

                            SNode.FullJitter ->
                                "full"
                    }
    }


{-| A declared edge with an empty id and kind and every optional field
`Nothing`, which each kind of edge below starts from.
-}
blankEdge : Edge
blankEdge =
    { id = ""
    , kind = ""
    , from = Nothing
    , to = Nothing
    , label = Nothing
    , join = Nothing
    , arm = Nothing
    , origin = "declared"
    , note = Nothing
    }


{-| Returns one edge from START for each of `rules`, numbered `s0`, `s1`, …, to
the rule's node and labelled `always`, `when` or `otherwise` by the kind of
rule.
-}
startEdges : (nodeId -> String) -> List (StartRule nodeId state) -> List Edge
startEdges nodeKey rules =
    rules
        |> List.indexedMap
            (\index rule ->
                let
                    ( target, label ) =
                        case rule of
                            StartAlways id ->
                                ( id, "always" )

                            StartWhen _ id ->
                                ( id, "when" )

                            StartOtherwise id ->
                                ( id, "otherwise" )
                in
                { blankEdge
                    | id = "s" ++ String.fromInt index
                    , kind = "start"
                    , to = Just (nodeKey target)
                    , label = Just label
                }
            )


{-| Returns the edges drawn for `edges`, numbered `e0`, `e1`, … across all of
them in order.
-}
controlEdges : (nodeId -> String) -> List (EdgeDefinition nodeId state) -> List Edge
controlEdges nodeKey edges =
    edges
        |> List.concatMap (expandEdge nodeKey)
        |> List.indexedMap (\index edge -> { edge | id = "e" ++ String.fromInt index })


{-| Returns the edges drawn for one control edge definition, with no id yet: one
edge for a direct, conditional or terminal definition, and one per arm, in arm
order, for a select group. A terminal edge and an arm that ends the branch go
to END.
-}
expandEdge : (nodeId -> String) -> EdgeDefinition nodeId state -> List Edge
expandEdge nodeKey edge =
    case edge of
        DirectEdge from to ->
            [ { blankEdge
                | kind = "direct"
                , from = Just (nodeKey from)
                , to = Just (nodeKey to)
              }
            ]

        FanOutWhen from _ to ->
            [ { blankEdge
                | kind = "when"
                , from = Just (nodeKey from)
                , to = Just (nodeKey to)
                , label = Just "when"
              }
            ]

        Terminal from _ ->
            [ { blankEdge
                | kind = "terminal"
                , from = Just (nodeKey from)
                , label = Just "end"
              }
            ]

        SelectGroup from arms ->
            arms
                |> List.indexedMap
                    (\armIndex arm ->
                        case arm of
                            ArmTo _ to ->
                                { blankEdge
                                    | kind = "branch"
                                    , from = Just (nodeKey from)
                                    , to = Just (nodeKey to)
                                    , label = Just "branch"
                                    , arm = Just armIndex
                                }

                            ArmEnd _ ->
                                { blankEdge
                                    | kind = "branchEnd"
                                    , from = Just (nodeKey from)
                                    , label = Just "branch end"
                                    , arm = Just armIndex
                                }
                    )


{-| Returns one edge from each source of each of `joins` to that join's
destination. The edge from the `m`th source of the `n`th join has the id
`j<n>s<m>` and names the join `j<n>`.
-}
joinEdges : (nodeId -> String) -> List (JoinDefinition nodeId) -> List Edge
joinEdges nodeKey joins =
    joins
        |> List.indexedMap
            (\joinIndex join ->
                let
                    destination =
                        nodeKey (SEdge.joinDestination join)

                    label =
                        "join " ++ policyLabel (SEdge.joinPolicy join)
                in
                SEdge.joinSources join
                    |> List.indexedMap
                        (\sourceIndex source ->
                            { blankEdge
                                | id =
                                    "j"
                                        ++ String.fromInt joinIndex
                                        ++ "s"
                                        ++ String.fromInt sourceIndex
                                , kind = "join"
                                , from = Just (nodeKey source)
                                , to = Just destination
                                , label = Just label
                                , join = Just ("j" ++ String.fromInt joinIndex)
                            }
                        )
            )
        |> List.concat


{-| Returns the `Join` record, with the id `j<index>`, for the join at position
`index`, its policies spelled as the strings `Join` lists.
-}
joinRecord : (nodeId -> String) -> Int -> JoinDefinition nodeId -> Join
joinRecord nodeKey index join =
    let
        ( failurePolicy, failuresTo ) =
            case SEdge.joinFailurePolicy join of
                FailFast ->
                    ( "failFast", Nothing )

                WaitForAllThenFail ->
                    ( "waitForAllThenFail", Nothing )

                ContinueWithSuccesses ->
                    ( "continueWithSuccesses", Nothing )

                RouteFailuresTo target ->
                    ( "routeFailuresTo", Just (nodeKey target) )
    in
    { id = "j" ++ String.fromInt index
    , sources = List.map nodeKey (SEdge.joinSources join)
    , region = List.map nodeKey (SEdge.joinRegion join)
    , to = nodeKey (SEdge.joinDestination join)
    , policy =
        case SEdge.joinPolicy join of
            AllCompleted ->
                "allCompleted"

            AnyCompleted ->
                "anyCompleted"

            AtLeast _ ->
                "atLeast"
    , atLeast =
        case SEdge.joinPolicy join of
            AtLeast n ->
                Just n

            _ ->
                Nothing
    , failurePolicy = failurePolicy
    , failuresTo = failuresTo
    , remaining =
        case SEdge.joinRemaining join of
            LetBranchesFinish ->
                "letBranchesFinish"

            CancelRemaining ->
                "cancelRemaining"

            DetachRemaining ->
                "detachRemaining"
    }


{-| Returns the short name of a join policy used in join edge labels: `all`,
`any`, or `≥` followed by the count.
-}
policyLabel : JoinPolicy -> String
policyLabel policy =
    case policy of
        AllCompleted ->
            "all"

        AnyCompleted ->
            "any"

        AtLeast n ->
            "≥" ++ String.fromInt n


{-| Returns the `Route` record, with the id `r<index>`, for the route at
position `index`.
-}
routeRecord : (nodeId -> String) -> Int -> SEdge.RouteDefinition nodeId event -> Route
routeRecord nodeKey index route =
    { id = "r" ++ String.fromInt index
    , label = route.label
    , to = nodeKey route.target
    }


{-| Returns a compiler finding as a `Finding`, its node named by `nodeKey` and
`expected` set to `False`.
-}
flattenFinding : (nodeId -> String) -> ValidationFinding nodeId -> Finding
flattenFinding nodeKey f =
    { severity =
        case f.severity of
            Warning ->
                "warning"

            Error ->
                "error"
    , code = f.code
    , message = f.message
    , node = Maybe.map nodeKey f.node
    , expected = False
    }



-- REACHABILITY ---------------------------------------------------------------


{-| Returns the keys of the nodes that can be reached from START, and the keys
of the nodes from which END can be reached, following the edges of `topology`.

Every edge counts, whatever its `kind` or `origin`, so annotated edges are
followed as well as declared ones. An edge from START makes its `to` reachable,
an edge to END lets its `from` terminate, and every other edge is followed in
its own direction. `routes`, `joins` and `nodes` are not consulted, so a node
that no edge mentions is in neither set. Over the declared edges alone, the
answers agree with the compiler's `unreachable-node` and
`no-path-to-termination` warnings.

Neither answer is stored in the document. Both follow from the edges, so they
are worked out again from whatever edges a topology has.

-}
analyse : Topology -> { reachable : Set String, terminates : Set String }
analyse topology =
    let
        walked =
            List.foldl collect
                { forward = Dict.empty
                , backward = Dict.empty
                , starts = Set.empty
                , terminals = Set.empty
                }
                topology.edges
    in
    { reachable = bfs walked.forward walked.starts
    , terminates = bfs walked.backward walked.terminals
    }


{-| What `analyse` gathers from an edge list before searching it: the
successors and predecessors of each node key, the keys START points at, and the
keys that point at END.
-}
type alias Walk =
    { forward : Dict String (List String)
    , backward : Dict String (List String)
    , starts : Set String
    , terminals : Set String
    }


{-| Adds one edge to `acc`: an edge from START adds a start, an edge to END adds
a terminal, and an edge between two nodes adds a successor and a predecessor.
An edge with neither end adds nothing.
-}
collect : Edge -> Walk -> Walk
collect edge acc =
    case ( edge.from, edge.to ) of
        ( Nothing, Just to ) ->
            { acc | starts = Set.insert to acc.starts }

        ( Just from, Nothing ) ->
            { acc | terminals = Set.insert from acc.terminals }

        ( Just from, Just to ) ->
            { acc
                | forward = addAdjacency from to acc.forward
                , backward = addAdjacency to from acc.backward
            }

        ( Nothing, Nothing ) ->
            acc


{-| Returns `adjacency` with `to` added to the neighbours of `from`.
-}
addAdjacency : String -> String -> Dict String (List String) -> Dict String (List String)
addAdjacency from to adjacency =
    Dict.update from (\existing -> Just (to :: Maybe.withDefault [] existing)) adjacency


{-| Returns every key that can be reached from `seeds` through `adjacency`, the
seeds included.
-}
bfs : Dict String (List String) -> Set String -> Set String
bfs adjacency seeds =
    bfsHelp adjacency (Set.toList seeds) seeds


{-| Returns `visited` extended by every key that can be reached from the keys
in `worklist`, taking the worklist first in, first out.

A key is added to `visited` when it is put on the worklist, not when it is
taken off, so a key already visited is not queued again. A key listed twice
among one key's neighbours is still queued twice, since the edges may repeat,
but `visited` is a set, so this changes only the work done, not the result.

-}
bfsHelp : Dict String (List String) -> List String -> Set String -> Set String
bfsHelp adjacency worklist visited =
    case worklist of
        [] ->
            visited

        key :: rest ->
            let
                fresh =
                    Dict.get key adjacency
                        |> Maybe.withDefault []
                        |> List.filter (\next -> not (Set.member next visited))
            in
            bfsHelp adjacency (rest ++ fresh) (List.foldl Set.insert visited fresh)


{-| Sets `expected` on every finding of `topology` from what `analyse` finds
over its edges as they are now, annotated ones included.

An `unreachable-node` finding is expected when `analyse` can reach its node
from START, and a `no-path-to-termination` finding is expected when `analyse`
can reach END from its node. Every other finding, and any finding with no
node, has `expected` set to `False`, whatever it was before.

-}
stampExpected : Topology -> Topology
stampExpected topology =
    let
        analysis =
            analyse topology

        contradicted f =
            case ( f.code, f.node ) of
                ( "unreachable-node", Just key ) ->
                    Set.member key analysis.reachable

                ( "no-path-to-termination", Just key ) ->
                    Set.member key analysis.terminates

                _ ->
                    False
    in
    { topology
        | findings = List.map (\f -> { f | expected = contradicted f }) topology.findings
    }



-- WIRE -----------------------------------------------------------------------


{-| Encodes a topology as a JSON document.

Each record becomes an object whose field names are the record's own. A
`Maybe` field that is `Nothing` is written as `null`, never left out. A
`Backoff` becomes an object whose `kind` is `"immediate"`, `"fixed"` with the
delay in `delayMs`, or `"exponential"` with `initialMs`, `maximumMs` and
`jitter`. `decoder` reads back the topology that was encoded, as long as its
`schema` is `schemaVersion`.

-}
encode : Topology -> Value
encode topology =
    Encode.object
        [ ( "schema", Encode.string topology.schema )
        , ( "graphVersion", Encode.int topology.graphVersion )
        , ( "limits", encodeLimits topology.limits )
        , ( "channels", Encode.list Encode.string topology.channels )
        , ( "effects", Encode.list Encode.string topology.effects )
        , ( "events", Encode.list Encode.string topology.events )
        , ( "annotations", Encode.dict identity identity topology.annotations )
        , ( "nodes", Encode.list encodeNode topology.nodes )
        , ( "edges", Encode.list encodeEdge topology.edges )
        , ( "joins", Encode.list encodeJoin topology.joins )
        , ( "routes", Encode.list encodeRoute topology.routes )
        , ( "findings", Encode.list encodeFinding topology.findings )
        ]


{-| Encodes the runtime limits, with a missing `maxSupersteps` as `null`.
-}
encodeLimits : Limits -> Value
encodeLimits limits =
    Encode.object
        [ ( "maxNodeEvaluationsPerReduction", Encode.int limits.maxNodeEvaluationsPerReduction )
        , ( "maxActivationsPerSuperstep", Encode.int limits.maxActivationsPerSuperstep )
        , ( "maxFanOut", Encode.int limits.maxFanOut )
        , ( "maxSupersteps", maybe Encode.int limits.maxSupersteps )
        ]


{-| Encodes one node.
-}
encodeNode : Node -> Value
encodeNode node =
    Encode.object
        [ ( "key", Encode.string node.key )
        , ( "order", Encode.int node.order )
        , ( "isJoinDestination", Encode.bool node.isJoinDestination )
        , ( "retry", encodeRetry node.retry )
        , ( "annotations", Encode.dict identity identity node.annotations )
        ]


{-| Encodes a node's retry policy.
-}
encodeRetry : Retry -> Value
encodeRetry retry =
    Encode.object
        [ ( "maxAttempts", Encode.int retry.maxAttempts )
        , ( "backoff", encodeBackoff retry.backoff )
        ]


{-| Encodes a backoff as an object whose `kind` says which constructor it is.
-}
encodeBackoff : Backoff -> Value
encodeBackoff backoff =
    case backoff of
        Immediate ->
            Encode.object [ ( "kind", Encode.string "immediate" ) ]

        Fixed ms ->
            Encode.object
                [ ( "kind", Encode.string "fixed" )
                , ( "delayMs", Encode.int ms )
                ]

        Exponential spec ->
            Encode.object
                [ ( "kind", Encode.string "exponential" )
                , ( "initialMs", Encode.int spec.initialMs )
                , ( "maximumMs", Encode.int spec.maximumMs )
                , ( "jitter", Encode.string spec.jitter )
                ]


{-| Encodes one edge, with each missing optional field as `null`.
-}
encodeEdge : Edge -> Value
encodeEdge edge =
    Encode.object
        [ ( "id", Encode.string edge.id )
        , ( "kind", Encode.string edge.kind )
        , ( "from", maybe Encode.string edge.from )
        , ( "to", maybe Encode.string edge.to )
        , ( "label", maybe Encode.string edge.label )
        , ( "join", maybe Encode.string edge.join )
        , ( "arm", maybe Encode.int edge.arm )
        , ( "origin", Encode.string edge.origin )
        , ( "note", maybe Encode.string edge.note )
        ]


{-| Encodes one join, with each missing optional field as `null`.
-}
encodeJoin : Join -> Value
encodeJoin join =
    Encode.object
        [ ( "id", Encode.string join.id )
        , ( "sources", Encode.list Encode.string join.sources )
        , ( "region", Encode.list Encode.string join.region )
        , ( "to", Encode.string join.to )
        , ( "policy", Encode.string join.policy )
        , ( "atLeast", maybe Encode.int join.atLeast )
        , ( "failurePolicy", Encode.string join.failurePolicy )
        , ( "failuresTo", maybe Encode.string join.failuresTo )
        , ( "remaining", Encode.string join.remaining )
        ]


{-| Encodes one route.
-}
encodeRoute : Route -> Value
encodeRoute route =
    Encode.object
        [ ( "id", Encode.string route.id )
        , ( "label", Encode.string route.label )
        , ( "to", Encode.string route.to )
        ]


{-| Encodes one finding, with a missing node as `null`.
-}
encodeFinding : Finding -> Value
encodeFinding f =
    Encode.object
        [ ( "severity", Encode.string f.severity )
        , ( "code", Encode.string f.code )
        , ( "message", Encode.string f.message )
        , ( "node", maybe Encode.string f.node )
        , ( "expected", Encode.bool f.expected )
        ]


{-| Encodes `value` with `enc`, or as `null` when it is `Nothing`.
-}
maybe : (a -> Value) -> Maybe a -> Value
maybe enc value =
    case value of
        Just v ->
            enc v

        Nothing ->
            Encode.null


{-| A decoder for a topology document in the form `encode` writes.

The `schema` field is read first, and a document whose `schema` is not
`schemaVersion` fails to decode, with a message naming both. A document in
another version of the format is therefore refused rather than misread.

Every field is required, and an optional one must be present as `null` when it
has no value, with one exception: a join whose `region` is missing, or is not a
list of strings, is read as an ordinary join with an empty `region`. A backoff
whose `kind` is not one `encode` writes fails to decode.

-}
decoder : Decoder Topology
decoder =
    Decode.field "schema" Decode.string
        |> Decode.andThen
            (\tag ->
                if tag == schemaVersion then
                    bodyDecoder

                else
                    Decode.fail
                        ("unsupported topology schema '"
                            ++ tag
                            ++ "'; expected "
                            ++ schemaVersion
                        )
            )


{-| A decoder for every field of a topology document, `schema` included, which
does not check the schema.
-}
bodyDecoder : Decoder Topology
bodyDecoder =
    Decode.succeed Topology
        |> andMap (Decode.field "schema" Decode.string)
        |> andMap (Decode.field "graphVersion" Decode.int)
        |> andMap (Decode.field "limits" limitsDecoder)
        |> andMap (Decode.field "channels" (Decode.list Decode.string))
        |> andMap (Decode.field "effects" (Decode.list Decode.string))
        |> andMap (Decode.field "events" (Decode.list Decode.string))
        |> andMap (Decode.field "annotations" (Decode.dict Decode.value))
        |> andMap (Decode.field "nodes" (Decode.list nodeDecoder))
        |> andMap (Decode.field "edges" (Decode.list edgeDecoder))
        |> andMap (Decode.field "joins" (Decode.list joinDecoder))
        |> andMap (Decode.field "routes" (Decode.list routeDecoder))
        |> andMap (Decode.field "findings" (Decode.list findingDecoder))


{-| A decoder for the runtime limits, reading `null` as no `maxSupersteps`.
-}
limitsDecoder : Decoder Limits
limitsDecoder =
    Decode.map4 Limits
        (Decode.field "maxNodeEvaluationsPerReduction" Decode.int)
        (Decode.field "maxActivationsPerSuperstep" Decode.int)
        (Decode.field "maxFanOut" Decode.int)
        (Decode.field "maxSupersteps" (Decode.nullable Decode.int))


{-| A decoder for one node.
-}
nodeDecoder : Decoder Node
nodeDecoder =
    Decode.map5 Node
        (Decode.field "key" Decode.string)
        (Decode.field "order" Decode.int)
        (Decode.field "isJoinDestination" Decode.bool)
        (Decode.field "retry" retryDecoder)
        (Decode.field "annotations" (Decode.dict Decode.value))


{-| A decoder for a node's retry policy.
-}
retryDecoder : Decoder Retry
retryDecoder =
    Decode.map2 Retry
        (Decode.field "maxAttempts" Decode.int)
        (Decode.field "backoff" backoffDecoder)


{-| A decoder for a backoff, chosen by its `kind`. Any other `kind` fails.
-}
backoffDecoder : Decoder Backoff
backoffDecoder =
    Decode.field "kind" Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "immediate" ->
                        Decode.succeed Immediate

                    "fixed" ->
                        Decode.map Fixed (Decode.field "delayMs" Decode.int)

                    "exponential" ->
                        Decode.map3
                            (\initialMs maximumMs jitter ->
                                Exponential
                                    { initialMs = initialMs
                                    , maximumMs = maximumMs
                                    , jitter = jitter
                                    }
                            )
                            (Decode.field "initialMs" Decode.int)
                            (Decode.field "maximumMs" Decode.int)
                            (Decode.field "jitter" Decode.string)

                    other ->
                        Decode.fail ("unknown backoff kind '" ++ other ++ "'")
            )


{-| A decoder for one edge.
-}
edgeDecoder : Decoder Edge
edgeDecoder =
    Decode.succeed Edge
        |> andMap (Decode.field "id" Decode.string)
        |> andMap (Decode.field "kind" Decode.string)
        |> andMap (Decode.field "from" (Decode.nullable Decode.string))
        |> andMap (Decode.field "to" (Decode.nullable Decode.string))
        |> andMap (Decode.field "label" (Decode.nullable Decode.string))
        |> andMap (Decode.field "join" (Decode.nullable Decode.string))
        |> andMap (Decode.field "arm" (Decode.nullable Decode.int))
        |> andMap (Decode.field "origin" Decode.string)
        |> andMap (Decode.field "note" (Decode.nullable Decode.string))


{-| A decoder for one join, which reads a missing or malformed `region` as
empty.
-}
joinDecoder : Decoder Join
joinDecoder =
    Decode.succeed Join
        |> andMap (Decode.field "id" Decode.string)
        |> andMap (Decode.field "sources" (Decode.list Decode.string))
        |> andMap (Decode.oneOf [ Decode.field "region" (Decode.list Decode.string), Decode.succeed [] ])
        |> andMap (Decode.field "to" Decode.string)
        |> andMap (Decode.field "policy" Decode.string)
        |> andMap (Decode.field "atLeast" (Decode.nullable Decode.int))
        |> andMap (Decode.field "failurePolicy" Decode.string)
        |> andMap (Decode.field "failuresTo" (Decode.nullable Decode.string))
        |> andMap (Decode.field "remaining" Decode.string)


{-| A decoder for one route.
-}
routeDecoder : Decoder Route
routeDecoder =
    Decode.map3 Route
        (Decode.field "id" Decode.string)
        (Decode.field "label" Decode.string)
        (Decode.field "to" Decode.string)


{-| A decoder for one finding.
-}
findingDecoder : Decoder Finding
findingDecoder =
    Decode.map5 Finding
        (Decode.field "severity" Decode.string)
        (Decode.field "code" Decode.string)
        (Decode.field "message" Decode.string)
        (Decode.field "node" (Decode.nullable Decode.string))
        (Decode.field "expected" Decode.bool)


{-| Decodes the next argument of a function being decoded, which lets a record
constructor with more fields than `Decode.map8` takes be decoded one field at a
time.
-}
andMap : Decoder a -> Decoder (a -> b) -> Decoder b
andMap =
    Decode.map2 (|>)

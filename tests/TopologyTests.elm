module TopologyTests exposing (suite)

{-| Tests for `Superstep.Topology`, which describes a compiled graph as plain
data, a _topology_, and encodes it as a versioned JSON document for programs
outside Elm to read. These tests check particular parts of the topology that
`fromGraph` draws for one graph, with findings added by `withFindings` and
stamped by `stampExpected`, as `withTopologyOf` does: the ids of its edges, the
kinds and labels of some of them, its join, route, nodes, retry policies and
findings, a round trip through `encode` and `decoder`, and reachability over
it.

The tests work on the topology of one graph, `fixture`, which is only compiled
and never run, so none of its handlers, predicates or channel functions is ever
called. Its node ids are plain `String`s, so the node-key function it is
compiled with is `identity` and every node key equals its id. The fixture holds
at least one of each of these: all three kinds of start rule, all four kinds of
control edge (direct, conditional, select group and terminal), a select group
with one arm that goes to a node and one that ends the branch, a join with two
sources, an event route, a node with an exponential retry policy, and a node,
`orphan`, that no edge reaches, which the compiler warns about. One test also
compiles the fixture with no superstep limit.

The tests establish these things about the fixture's topology. It carries the
schema tag `superstep.topology/1` and the graph's own version. Its edges are
numbered in three sequences of their own, `s` for start edges, `e` for control
edges and `j<join>s<source>` for join edges, and no two edges share an id.
The start edges have no `from`, the two edges that end a branch have no `to`,
and no edge's `to` is the key `START` or `END`. The three start edges, the
direct edge `e0`, the conditional edge `e1` and the two select arms each have
the expected kind and label; the second direct edge, `e4`, is checked only by
its id. The select arms are numbered 0 and 1 in the order they were declared.
Both join edges have kind `join`, their sources and the `id` of the one join
record, which is also checked, but only `j0s0` has its label checked. The
route is listed among the routes and not among the edges. Nodes are numbered
in the order they were added, and only the join's destination is flagged as
one. The retry policy is written as its attempts and backoff, and `ingest`,
which was given no retry policy, carries one attempt with no backoff.

On the wire, a missing superstep limit is written as `null` and read back as
`Nothing`, and the fixture's limit of 10000 is kept. A topology with
annotations, channel, effect and event names, and annotated edges added
encodes and decodes to the same JSON. `decoder` refuses a document tagged
`superstep.topology/2`, with an error naming that schema.

On reachability, the compiler's only warning about the fixture is an
`unreachable-node` warning for `orphan`, not marked expected. Here END stands
for a branch ending, a terminal edge or an ending select arm. `analyse` over
the declared edges reaches, and finds a way to END from, every node except
`orphan`. With two annotated edges through `orphan` added, `analyse` reaches
it and finds a way to END from it, and `stampExpected` marks its warning
expected.

Among what is not tested: region joins, joins whose policy is not
`AllCompleted` or whose failure policy is not `FailFast`, the remaining-branch
policies `cancelRemaining` and `detachRemaining`, a `Fixed` backoff, a backoff
without jitter, `error`-severity findings, `no-path-to-termination` warnings
and their stamping, a finding with no node, `decoder` given a join with no
`region` or an unknown backoff kind, and any graph whose DSL calls come in a
different order, on which the ids depend.

-}

import Dict
import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Set
import Superstep exposing (GraphDefinition)
import Superstep.Channel as Channel
import Superstep.Id exposing (GraphVersion(..))
import Superstep.Node as Node
import Superstep.Topology as Topology exposing (Topology)
import Test exposing (Test, describe, test)



-- THE FIXTURE ----------------------------------------------------------------


{-| The fixture's application state: the names that `Hit` updates have
recorded. The fixture's conditions all test whether it is empty, but as the
graph is never run, none of them is ever evaluated.
-}
type alias TState =
    { hits : List String }


{-| The fixture's update type. `Hit` records a name, and no node in the
fixture ever writes one.
-}
type TUpdate
    = Hit String


{-| The fixture's event type, which the route `tick` is declared over. No event
is ever delivered.
-}
type TEvent
    = Tick


{-| The fixture's effect type, with one effect that no node requests.
-}
type TEffect
    = Work


{-| The fixture's channel registry. Every update goes to the one channel
`hits`, which refuses a second write in the same commit and appends the name
to `hits`. Compiling a graph needs a registry, but these tests never run the
graph, so none of these functions is called.
-}
channels : Channel.Registry TState TUpdate
channels =
    Channel.custom
        { channelOf = \_ -> "hits"
        , combine = \channel head tail -> Channel.requireExactlyOne channel head tail
        , apply = \(Hit name) state -> Ok { state | hits = state.hits ++ [ name ] }
        }


{-| Creates a node whose handler completes on every event with no updates, and
which has the default retry policy of one attempt.
-}
plain : String -> Node.Node String TState TUpdate TEvent TEffect
plain id =
    Node.node id (\_ _ -> Node.complete [])


{-| Creates a node like `plain` but with a retry policy: three attempts in all,
exponential backoff from 2000 ms up to 30000 ms with full jitter, retrying on
every failure class.
-}
retrying : String -> Node.Node String TState TUpdate TEvent TEffect
retrying id =
    plain id
        |> Node.withRetry
            { maxAttempts = 3
            , backoff = Node.Exponential { initial = 2000, maximum = 30000, jitter = Node.FullJitter }
            , retryWhen = \_ -> True
            }


{-| The graph every test describes: version 7, six nodes, and at least one of
each start rule, control edge, select arm, join and route that the tests need.

`ingest` is always started, and of `alpha` and `beta` the first whose start
rule matches is started too. `ingest` leads to `alpha` directly and to `beta`
by a conditional edge. `alpha`, which has the retry policy, ends in a select
group whose first arm goes to `gather` and whose second ends the branch.
`gather` is the destination of a join over `alpha` and `beta`, and leads
directly to `sink`, which ends the branch. The route `tick` sends every event
to `beta`. `orphan` is added and never connected, so no edge reaches it.

The order of the DSL calls fixes the edge ids the tests expect, so reordering
them changes the ids.

-}
fixture : GraphDefinition String TState TUpdate TEvent TEffect
fixture =
    Superstep.empty (GraphVersion 7)
        |> Superstep.withChannels channels
        |> Superstep.addNode "ingest" (plain "ingest")
        |> Superstep.addNode "alpha" (retrying "alpha")
        |> Superstep.addNode "beta" (plain "beta")
        |> Superstep.addNode "gather" (plain "gather")
        |> Superstep.addNode "sink" (plain "sink")
        |> Superstep.addNode "orphan" (plain "orphan")
        |> Superstep.startAt "ingest"
        |> Superstep.startWith
            [ Superstep.startWhen (\state -> List.isEmpty state.hits) "alpha"
            , Superstep.startOtherwise "beta"
            ]
        |> Superstep.connect "ingest" "alpha"
        |> Superstep.connectWhen "ingest" (\state -> List.isEmpty state.hits) "beta"
        |> Superstep.branch "alpha"
            [ Superstep.when (\state -> List.isEmpty state.hits) "gather"
            , Superstep.endOtherwise
            ]
        |> Superstep.connect "gather" "sink"
        |> Superstep.endAt "sink"
        |> Superstep.joinAll [ "alpha", "beta" ] "gather"
        |> Superstep.route "tick" (\_ -> True) "beta"


{-| Runs `check` on the topology of `fixture`, as `withTopologyOf` builds it.
-}
withTopology : (Topology -> Expect.Expectation) -> Expect.Expectation
withTopology check =
    withTopologyOf fixture check


{-| Compiles `definition` with `identity` as the node-key function and runs
`check` on its topology, with the compiler's warnings as its findings and
`expected` stamped on them from the declared edges. The test fails, naming the
compiler's errors, if `definition` does not compile.
-}
withTopologyOf : GraphDefinition String TState TUpdate TEvent TEffect -> (Topology -> Expect.Expectation) -> Expect.Expectation
withTopologyOf definition check =
    let
        result =
            Superstep.compile identity definition
    in
    case result.compiled of
        Nothing ->
            Expect.fail
                ("fixture failed to compile: "
                    ++ String.join "; " (List.map .message result.errors)
                )

        Just graph ->
            Topology.fromGraph graph
                |> Topology.withFindings graph result.warnings
                |> Topology.stampExpected
                |> check


{-| Two annotated edges that connect `orphan` into the fixture: a `spawn` edge
from `gather` to `orphan` and an `activate` edge from `orphan` to `sink`. They
stand for scheduling by the `Spawn` and `Activate` control actions, which the
graph has no edge for, though no node in the fixture actually does either.
-}
annotatedEdges : List Topology.Edge
annotatedEdges =
    [ { id = "a0"
      , kind = "spawn"
      , from = Just "gather"
      , to = Just "orphan"
      , label = Just "spawn per item"
      , join = Nothing
      , arm = Nothing
      , origin = "annotated"
      , note = Just "reducer-internal"
      }
    , { id = "a1"
      , kind = "activate"
      , from = Just "orphan"
      , to = Just "sink"
      , label = Nothing
      , join = Nothing
      , arm = Nothing
      , origin = "annotated"
      , note = Nothing
      }
    ]


{-| Returns the first edge of `topology` whose id is `id`, if there is one.
-}
edgeById : String -> Topology -> Maybe Topology.Edge
edgeById id topology =
    List.filter (\edge -> edge.id == id) topology.edges |> List.head


{-| Returns the first node of `topology` whose key is `key`, if there is one.
-}
nodeByKey : String -> Topology -> Maybe Topology.Node
nodeByKey key topology =
    List.filter (\node -> node.key == key) topology.nodes |> List.head


{-| Encodes a topology as JSON text with no indentation.
-}
json : Topology -> String
json =
    Topology.encode >> Encode.encode 0



-- THE SUITE ------------------------------------------------------------------


{-| The tests of `Superstep.Topology`, all over topologies built from `fixture`.
-}
suite : Test
suite =
    describe "Superstep.Topology"
        [ test "the schema tag and graph version come from the graph, not from a constant" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.all
                            [ \t -> Expect.equal "superstep.topology/1" t.schema
                            , \t -> Expect.equal 7 t.graphVersion
                            ]
                            topology
        , test "starts, control edges and join edges are numbered in three independent sequences" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.equal
                            [ "s0", "s1", "s2", "e0", "e1", "e2", "e3", "e4", "e5", "j0s0", "j0s1" ]
                            (List.map .id topology.edges)
        , test "every edge id is unique" <|
            \_ ->
                withTopology <|
                    \topology ->
                        let
                            ids =
                                List.map .id topology.edges
                        in
                        Expect.equal (List.length ids) (Set.size (Set.fromList ids))
        , test "all three StartRule forms become start edges with a null source and their Visualise label" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.equal
                            [ ( "start", Nothing, ( Just "ingest", Just "always" ) )
                            , ( "start", Nothing, ( Just "alpha", Just "when" ) )
                            , ( "start", Nothing, ( Just "beta", Just "otherwise" ) )
                            ]
                            (topology.edges
                                |> List.filter (\edge -> edge.kind == "start")
                                |> List.map (\edge -> ( edge.kind, edge.from, ( edge.to, edge.label ) ))
                            )
        , test "END is a null destination, never a synthetic node key" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.all
                            [ \t ->
                                Expect.equal [ ( "e3", "branchEnd" ), ( "e5", "terminal" ) ]
                                    (t.edges
                                        |> List.filter (\edge -> edge.to == Nothing)
                                        |> List.map (\edge -> ( edge.id, edge.kind ))
                                    )
                            , \t ->
                                Expect.equal []
                                    (t.edges
                                        |> List.filterMap (\edge -> edge.to)
                                        |> List.filter (\key -> key == "END" || key == "START")
                                    )
                            ]
                            topology
        , test "a SelectGroup keeps the ArmTo/ArmEnd distinction and the arm order that is its semantics" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.equal
                            [ Just { id = "e2", kind = "branch", from = Just "alpha", to = Just "gather", label = Just "branch", join = Nothing, arm = Just 0, origin = "declared", note = Nothing }
                            , Just { id = "e3", kind = "branchEnd", from = Just "alpha", to = Nothing, label = Just "branch end", join = Nothing, arm = Just 1, origin = "declared", note = Nothing }
                            ]
                            [ edgeById "e2" topology, edgeById "e3" topology ]
        , test "a direct edge carries no arm index and no label" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.equal
                            (Just { id = "e0", kind = "direct", from = Just "ingest", to = Just "alpha", label = Nothing, join = Nothing, arm = Nothing, origin = "declared", note = Nothing })
                            (edgeById "e0" topology)
        , test "a conditional edge is kind when, following Visualise" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.equal
                            (Just ( "when", Just "when", Just "beta" ))
                            (edgeById "e1" topology |> Maybe.map (\edge -> ( edge.kind, edge.label, edge.to )))
        , test "a multi-source join draws one edge per source, all naming the one join record" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.all
                            [ \t ->
                                Expect.equal
                                    [ ( "j0s0", Just "alpha", Just "j0" ), ( "j0s1", Just "beta", Just "j0" ) ]
                                    (t.edges
                                        |> List.filter (\edge -> edge.kind == "join")
                                        |> List.map (\edge -> ( edge.id, edge.from, edge.join ))
                                    )
                            , \t -> Expect.equal (Just "join all") (edgeById "j0s0" t |> Maybe.andThen .label)
                            , \t ->
                                Expect.equal
                                    [ { id = "j0"
                                      , sources = [ "alpha", "beta" ]
                                      , region = []
                                      , to = "gather"
                                      , policy = "allCompleted"
                                      , atLeast = Nothing
                                      , failurePolicy = "failFast"
                                      , failuresTo = Nothing
                                      , remaining = "letBranchesFinish"
                                      }
                                    ]
                                    t.joins
                            ]
                            topology
        , test "a labelled route is a route, not an edge, and takes no part in reachability" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.all
                            [ \t -> Expect.equal [ { id = "r0", label = "tick", to = "beta" } ] t.routes
                            , \t -> Expect.equal [] (List.filter (\edge -> edge.kind == "route") t.edges)
                            ]
                            topology
        , test "nodes are numbered in definition order and the join destination is flagged" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.equal
                            [ ( "ingest", 0, False )
                            , ( "alpha", 1, False )
                            , ( "beta", 2, False )
                            , ( "gather", 3, True )
                            , ( "sink", 4, False )
                            , ( "orphan", 5, False )
                            ]
                            (List.map (\node -> ( node.key, node.order, node.isJoinDestination )) topology.nodes)
        , test "a retry policy travels as attempts and backoff, without its retryWhen predicate" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.all
                            [ \t ->
                                Expect.equal
                                    (Just
                                        { maxAttempts = 3
                                        , backoff = Topology.Exponential { initialMs = 2000, maximumMs = 30000, jitter = "full" }
                                        }
                                    )
                                    (nodeByKey "alpha" t |> Maybe.map .retry)
                            , \t ->
                                Expect.equal
                                    (Just { maxAttempts = 1, backoff = Topology.Immediate })
                                    (nodeByKey "ingest" t |> Maybe.map .retry)
                            ]
                            topology
        , test "maxSupersteps = Nothing encodes as null and decodes back to Nothing" <|
            \_ ->
                let
                    uncapped =
                        let
                            base =
                                Superstep.defaultLimits
                        in
                        Superstep.withLimits { base | maxSupersteps = Nothing } fixture
                in
                withTopologyOf uncapped <|
                    \topology ->
                        Expect.all
                            [ \t -> Expect.equal True (String.contains "\"maxSupersteps\":null" (json t))
                            , \t ->
                                Expect.equal (Ok Nothing)
                                    (Decode.decodeValue Topology.decoder (Topology.encode t)
                                        |> Result.map (.limits >> .maxSupersteps)
                                    )
                            ]
                            topology
        , test "a capped maxSupersteps survives the round trip as a number" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.equal (Just 10000) topology.limits.maxSupersteps
        , test "encode and decoder round-trip exactly, annotations included" <|
            \_ ->
                withTopology <|
                    \topology ->
                        let
                            decorated =
                                { topology
                                    | channels = [ "log", "hits" ]
                                    , effects = [ "work" ]
                                    , events = [ "tick" ]
                                    , annotations =
                                        Dict.fromList
                                            [ ( "topN", Encode.int 12 )
                                            , ( "label", Encode.string "fixture" )
                                            ]
                                    , edges = topology.edges ++ annotatedEdges
                                    , nodes =
                                        List.map
                                            (\node ->
                                                { node
                                                    | annotations =
                                                        Dict.fromList
                                                            [ ( "stage", Encode.string "01" )
                                                            , ( "effects", Encode.list Encode.string [ "work" ] )
                                                            , ( "selfLoops", Encode.list identity [] )
                                                            ]
                                                }
                                            )
                                            topology.nodes
                                }
                        in
                        case Decode.decodeValue Topology.decoder (Topology.encode decorated) of
                            Err error ->
                                Expect.fail (Decode.errorToString error)

                            Ok roundTripped ->
                                Expect.all
                                    [ \t -> Expect.equal (json decorated) (json t)
                                    , \t -> Expect.equal decorated.edges t.edges
                                    , \t -> Expect.equal decorated.joins t.joins
                                    , \t -> Expect.equal decorated.routes t.routes
                                    , \t -> Expect.equal decorated.findings t.findings
                                    , \t -> Expect.equal decorated.limits t.limits
                                    , \t -> Expect.equal (List.map .key decorated.nodes) (List.map .key t.nodes)
                                    , \t -> Expect.equal (List.map .retry decorated.nodes) (List.map .retry t.nodes)
                                    , \t ->
                                        Expect.equal (List.map (.annotations >> Dict.keys) decorated.nodes)
                                            (List.map (.annotations >> Dict.keys) t.nodes)
                                    ]
                                    roundTripped
        , test "a document tagged with a future schema is refused, not mis-rendered" <|
            \_ ->
                withTopology <|
                    \topology ->
                        let
                            future =
                                String.replace "superstep.topology/1"
                                    "superstep.topology/2"
                                    (json topology)
                        in
                        case Decode.decodeString Topology.decoder future of
                            Ok _ ->
                                Expect.fail "decoder accepted a superstep.topology/2 document"

                            Err error ->
                                Expect.equal True
                                    (String.contains
                                        "unsupported topology schema 'superstep.topology/2'"
                                        (Decode.errorToString error)
                                    )
        , test "the compiler's one warning names the orphan and is not expected" <|
            \_ ->
                withTopology <|
                    \topology ->
                        Expect.equal
                            [ { severity = "warning"
                              , code = "unreachable-node"
                              , message = "node 'orphan' is not reachable from any start"
                              , node = Just "orphan"
                              , expected = False
                              }
                            ]
                            topology.findings
        , test "analyse over the declared edges reaches everything except the orphan" <|
            \_ ->
                withTopology <|
                    \topology ->
                        let
                            analysis =
                                Topology.analyse topology
                        in
                        Expect.all
                            [ \a -> Expect.equal (Set.fromList [ "ingest", "alpha", "beta", "gather", "sink" ]) a.reachable
                            , \a -> Expect.equal (Set.fromList [ "ingest", "alpha", "beta", "gather", "sink" ]) a.terminates
                            ]
                            analysis
        , test "annotated edges count: they make the orphan reachable and terminating, and flip its finding to expected" <|
            \_ ->
                withTopology <|
                    \topology ->
                        let
                            annotated =
                                Topology.stampExpected { topology | edges = topology.edges ++ annotatedEdges }

                            analysis =
                                Topology.analyse annotated
                        in
                        Expect.all
                            [ \t -> Expect.equal True (Set.member "orphan" analysis.reachable)
                            , \t -> Expect.equal True (Set.member "orphan" analysis.terminates)
                            , \t -> Expect.equal [ True ] (List.map .expected t.findings)
                            , \t -> Expect.equal [ "unreachable-node" ] (List.map .code t.findings)
                            ]
                            annotated
        ]

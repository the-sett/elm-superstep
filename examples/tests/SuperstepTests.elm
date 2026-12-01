module SuperstepTests exposing (suite)

{-| These tests check that `Superstep.compile` finds mistakes in a graph, and
that a real graph, `Example.Research`, compiles without them.

Compiling a graph checks it before anything can run it. Each problem found is a
_finding_ with a short string code: an _error_ finding stops the graph from
compiling, and a _warning_ is reported but does not. Apart from the first
test, which compiles `Example.Research`'s own graph, each test builds a small
graph with one deliberate mistake in it, from nodes that do nothing but
complete, and looks for that mistake's code among the findings, which may
include others. Most of the graphs borrow `Example.Research`'s node ids,
types, node-key function and channel registry, so that they compile without
unrelated errors; the `no-channels` test leaves out the registry on purpose.

What the tests establish, as error codes:

  - `no-start`, for a graph with no start rule;
  - `no-channels`, for a graph with no channel registry;
  - `unknown-node`, for an edge to a node the graph does not have, and for a
    route to one;
  - `duplicate-node-key`, for two nodes with the same key;
  - `unsatisfiable-join`, for an `AtLeast 3` join over two sources;

and, as a warning, `unreachable-node`, for a node that no start rule or edge
leads to.

Each test checks only that the expected code is present. It does not check
that no other finding is reported, or what a finding's message or node is.

What they do not cover: the error codes `empty-join`, `unknown-start-node` and
`non-positive-limit`, the region join codes, and the `no-path-to-termination`
warning. The check that `Example.Research` compiles looks only for errors,
because `Example.Research.compiledGraph` discards warnings.

-}

import Example.Research as R exposing (Effect, Event, NodeId(..), State, Update)
import Expect
import Superstep exposing (GraphDefinition)
import Superstep.Id exposing (GraphVersion(..))
import Superstep.Node as Node
import Superstep.Task as Task
import Test exposing (Test, describe, test)


{-| Builds a node with the id `id` that completes as soon as it is activated,
writing nothing.
-}
stub : NodeId -> Node.Node NodeId State Update Event Effect
stub id =
    Task.node id (\_ -> Node.complete []) |> Task.build


{-| An empty graph that has `Example.Research`'s channel registry and nothing
else, which most tests add their nodes and their mistake to.
-}
base : GraphDefinition NodeId State Update Event Effect
base =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels R.reducers


{-| Returns whether `result` has an error finding with the code `code`.
-}
hasErrorCode : String -> Superstep.CompileResult NodeId State Update Event Effect -> Bool
hasErrorCode code result =
    List.any (\f -> f.code == code) result.errors


{-| Returns whether `result` has a warning finding with the code `code`.
-}
hasWarningCode : String -> Superstep.CompileResult NodeId State Update Event Effect -> Bool
hasWarningCode code result =
    List.any (\f -> f.code == code) result.warnings


{-| The compilation tests: the research example compiles, and each of the
graphs with a mistake in it gets the expected finding.
-}
suite : Test
suite =
    describe "Graph compilation & validation"
        [ test "the example graph compiles without errors" <|
            \_ ->
                case R.compiledGraph of
                    Ok _ ->
                        Expect.pass

                    Err findings ->
                        Expect.fail (String.join "; " (List.map .message findings))
        , test "a graph with no start node is rejected" <|
            \_ ->
                base
                    |> Superstep.addNode Plan (stub Plan)
                    |> Superstep.compile R.nodeKey
                    |> hasErrorCode "no-start"
                    |> Expect.equal True
        , test "a graph with no channel registry is rejected" <|
            \_ ->
                Superstep.empty (GraphVersion 1)
                    |> Superstep.addNode Plan (stub Plan)
                    |> Superstep.startAt Plan
                    |> Superstep.compile R.nodeKey
                    |> hasErrorCode "no-channels"
                    |> Expect.equal True
        , test "an edge to an undefined node is rejected" <|
            \_ ->
                base
                    |> Superstep.addNode Plan (stub Plan)
                    |> Superstep.startAt Plan
                    |> Superstep.connect Plan Publish
                    |> Superstep.compile R.nodeKey
                    |> hasErrorCode "unknown-node"
                    |> Expect.equal True
        , test "a route to an undefined node is rejected" <|
            \_ ->
                base
                    |> Superstep.addNode Plan (stub Plan)
                    |> Superstep.startAt Plan
                    |> Superstep.route "anything" (\_ -> True) Publish
                    |> Superstep.compile R.nodeKey
                    |> hasErrorCode "unknown-node"
                    |> Expect.equal True
        , test "a duplicated node key is rejected" <|
            \_ ->
                base
                    |> Superstep.addNode Plan (stub Plan)
                    |> Superstep.addNode Plan (stub Plan)
                    |> Superstep.startAt Plan
                    |> Superstep.compile R.nodeKey
                    |> hasErrorCode "duplicate-node-key"
                    |> Expect.equal True
        , test "an unsatisfiable AtLeast join is rejected" <|
            \_ ->
                base
                    |> Superstep.addNode Plan (stub Plan)
                    |> Superstep.addNode SearchWeb (stub SearchWeb)
                    |> Superstep.addNode Combine (stub Combine)
                    |> Superstep.startAt Plan
                    |> Superstep.joinAtLeast 3 [ Plan, SearchWeb ] Combine
                    |> Superstep.compile R.nodeKey
                    |> hasErrorCode "unsatisfiable-join"
                    |> Expect.equal True
        , test "a node unreachable from any start is warned about" <|
            \_ ->
                base
                    |> Superstep.addNode Plan (stub Plan)
                    |> Superstep.addNode Publish (stub Publish)
                    |> Superstep.startAt Plan
                    |> Superstep.endAt Plan
                    |> Superstep.compile R.nodeKey
                    |> hasWarningCode "unreachable-node"
                    |> Expect.equal True
        ]

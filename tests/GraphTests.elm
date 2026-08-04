module GraphTests exposing (suite)

import Example.Research as R exposing (Effect, Event, NodeId(..), State, Update)
import Expect
import Graph exposing (GraphDefinition)
import Graph.Id exposing (GraphVersion(..))
import Graph.Node as Node
import Graph.Task as Task
import Test exposing (Test, describe, test)


stub : NodeId -> Node.Node NodeId State Update Event Effect
stub id =
    Task.node id (\_ -> Node.complete []) |> Task.build


base : GraphDefinition NodeId State Update Event Effect
base =
    Graph.empty (GraphVersion 1)
        |> Graph.withChannels R.reducers


hasErrorCode : String -> Graph.CompileResult NodeId State Update Event Effect -> Bool
hasErrorCode code result =
    List.any (\f -> f.code == code) result.errors


hasWarningCode : String -> Graph.CompileResult NodeId State Update Event Effect -> Bool
hasWarningCode code result =
    List.any (\f -> f.code == code) result.warnings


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
                    |> Graph.addNode Plan (stub Plan)
                    |> Graph.compile R.nodeKey
                    |> hasErrorCode "no-start"
                    |> Expect.equal True
        , test "a graph with no channel registry is rejected" <|
            \_ ->
                Graph.empty (GraphVersion 1)
                    |> Graph.addNode Plan (stub Plan)
                    |> Graph.startAt Plan
                    |> Graph.compile R.nodeKey
                    |> hasErrorCode "no-channels"
                    |> Expect.equal True
        , test "an edge to an undefined node is rejected" <|
            \_ ->
                base
                    |> Graph.addNode Plan (stub Plan)
                    |> Graph.startAt Plan
                    |> Graph.connect Plan Publish
                    |> Graph.compile R.nodeKey
                    |> hasErrorCode "unknown-node"
                    |> Expect.equal True
        , test "a route to an undefined node is rejected" <|
            \_ ->
                base
                    |> Graph.addNode Plan (stub Plan)
                    |> Graph.startAt Plan
                    |> Graph.route "anything" (\_ -> True) Publish
                    |> Graph.compile R.nodeKey
                    |> hasErrorCode "unknown-node"
                    |> Expect.equal True
        , test "a duplicated node key is rejected" <|
            \_ ->
                base
                    |> Graph.addNode Plan (stub Plan)
                    |> Graph.addNode Plan (stub Plan)
                    |> Graph.startAt Plan
                    |> Graph.compile R.nodeKey
                    |> hasErrorCode "duplicate-node-key"
                    |> Expect.equal True
        , test "an unsatisfiable AtLeast join is rejected" <|
            \_ ->
                base
                    |> Graph.addNode Plan (stub Plan)
                    |> Graph.addNode SearchWeb (stub SearchWeb)
                    |> Graph.addNode Combine (stub Combine)
                    |> Graph.startAt Plan
                    |> Graph.joinAtLeast 3 [ Plan, SearchWeb ] Combine
                    |> Graph.compile R.nodeKey
                    |> hasErrorCode "unsatisfiable-join"
                    |> Expect.equal True
        , test "a node unreachable from any start is warned about" <|
            \_ ->
                base
                    |> Graph.addNode Plan (stub Plan)
                    |> Graph.addNode Publish (stub Publish)
                    |> Graph.startAt Plan
                    |> Graph.endAt Plan
                    |> Graph.compile R.nodeKey
                    |> hasWarningCode "unreachable-node"
                    |> Expect.equal True
        ]

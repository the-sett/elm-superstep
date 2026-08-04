module SuperstepTests exposing (suite)

import Example.Research as R exposing (Effect, Event, NodeId(..), State, Update)
import Expect
import Superstep exposing (GraphDefinition)
import Superstep.Id exposing (GraphVersion(..))
import Superstep.Node as Node
import Superstep.Task as Task
import Test exposing (Test, describe, test)


stub : NodeId -> Node.Node NodeId State Update Event Effect
stub id =
    Task.node id (\_ -> Node.complete []) |> Task.build


base : GraphDefinition NodeId State Update Event Effect
base =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels R.reducers


hasErrorCode : String -> Superstep.CompileResult NodeId State Update Event Effect -> Bool
hasErrorCode code result =
    List.any (\f -> f.code == code) result.errors


hasWarningCode : String -> Superstep.CompileResult NodeId State Update Event Effect -> Bool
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

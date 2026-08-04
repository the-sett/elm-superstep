module DriverTests exposing (suite)

{-| Unit tests for `Graph.Driver`'s pure dispatch planning: backoff delays
are computed from the owning node's declared `Backoff` policy and the
effect's attempt number. (The `Cmd` shell — sleeping and performing tasks —
is the only untested sliver; it is exercised by the browser e2e test.)
-}

import Expect
import Graph exposing (CompiledGraph)
import Graph.Channel as Channel
import Graph.Driver as Driver
import Graph.Id as Id exposing (EffectId(..), GraphVersion(..))
import Graph.Node as Node
import Graph.Runtime exposing (ScheduledEffect)
import Graph.Task as Task
import Test exposing (Test, describe, test)


{-| A minimal graph with one node per backoff flavour.
-}
testGraph : Result (List (Graph.ValidationFinding String)) (CompiledGraph String Int Int () ())
testGraph =
    Graph.empty (GraphVersion 1)
        |> Graph.withChannels
            (Channel.custom
                { channelOf = \_ -> "c"
                , combine = \_ head _ -> Ok head
                , apply = \_ state -> Ok state
                }
            )
        |> Graph.addNode "immediate" (plain "immediate")
        |> Graph.addNode "fixed"
            (plainWithRetry "fixed"
                { maxAttempts = 5, backoff = Node.Fixed 250, retryWhen = always True }
            )
        |> Graph.addNode "expo"
            (plainWithRetry "expo"
                { maxAttempts = 8
                , backoff =
                    Node.Exponential
                        { initial = 100, maximum = 1500, jitter = Node.NoJitter }
                , retryWhen = always True
                }
            )
        |> Graph.addNode "jittered"
            (plainWithRetry "jittered"
                { maxAttempts = 8
                , backoff =
                    Node.Exponential
                        { initial = 100, maximum = 1500, jitter = Node.FullJitter }
                , retryWhen = always True
                }
            )
        |> Graph.startAt "immediate"
        |> Graph.connect "immediate" "fixed"
        |> Graph.connect "fixed" "expo"
        |> Graph.connect "expo" "jittered"
        |> Graph.endAt "jittered"
        |> Graph.compileOrError identity


plain : String -> Node.Node String Int Int () ()
plain id =
    Task.node id (\_ -> Node.complete []) |> Task.build


plainWithRetry : String -> Node.RetryPolicy -> Node.Node String Int Int () ()
plainWithRetry id policy =
    Task.node id (\_ -> Node.complete []) |> Task.withRetry policy |> Task.build


effectFor : String -> Int -> ScheduledEffect String ()
effectFor nodeKey attempt =
    { effectId = EffectId "e"
    , owner = { nodeId = nodeKey, activation = Id.rootActivation, branch = Id.rootBranch }
    , attempt = attempt
    , effect = ()
    , idempotencyKey = "k"
    }


suite : Test
suite =
    case testGraph of
        Err findings ->
            test "test graph compiles" <|
                \_ -> Expect.fail ("test graph failed to compile: " ++ String.join "; " (List.map .message findings))

        Ok graph ->
            let
                delay nodeKey attempt =
                    Driver.delayFor graph (effectFor nodeKey attempt)
            in
            describe "Driver dispatch planning"
                [ describe "first attempts always dispatch immediately"
                    (List.map
                        (\nodeKey ->
                            test nodeKey <|
                                \_ -> delay nodeKey 1 |> Expect.equal { delayMs = 0, jittered = False }
                        )
                        [ "immediate", "fixed", "expo", "jittered" ]
                    )
                , describe "retry delays follow the node's backoff policy"
                    [ test "Immediate -> no delay on retry" <|
                        \_ -> delay "immediate" 3 |> Expect.equal { delayMs = 0, jittered = False }
                    , test "Fixed -> constant delay on every retry" <|
                        \_ ->
                            ( delay "fixed" 2, delay "fixed" 4 )
                                |> Expect.equal
                                    ( { delayMs = 250, jittered = False }
                                    , { delayMs = 250, jittered = False }
                                    )
                    , test "Exponential -> doubling from initial" <|
                        \_ ->
                            [ delay "expo" 2, delay "expo" 3, delay "expo" 4 ]
                                |> List.map .delayMs
                                |> Expect.equal [ 100, 200, 400 ]
                    , test "Exponential -> capped at maximum" <|
                        \_ -> delay "expo" 6 |> .delayMs |> Expect.equal 1500
                    , test "FullJitter -> marked for jitter" <|
                        \_ -> delay "jittered" 2 |> Expect.equal { delayMs = 100, jittered = True }
                    , test "unknown node -> no delay" <|
                        \_ -> delay "ghost" 4 |> Expect.equal { delayMs = 0, jittered = False }
                    ]
                , test "plan preserves order and pairs each effect with its delay" <|
                    \_ ->
                        Driver.plan graph [ effectFor "fixed" 2, effectFor "immediate" 1 ]
                            |> List.map (\d -> ( d.scheduled.owner.nodeId, d.delayMs ))
                            |> Expect.equal [ ( "fixed", 250 ), ( "immediate", 0 ) ]
                ]

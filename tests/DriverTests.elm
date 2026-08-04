module DriverTests exposing (suite)

{-| Unit tests for `Superstep.Driver`'s pure dispatch planning: backoff delays
are computed from the owning node's declared `Backoff` policy and the
effect's attempt number. (The `Cmd` shell — sleeping and performing tasks —
is the only untested sliver; it is exercised by the browser e2e test.)
-}

import Expect
import Superstep exposing (CompiledGraph)
import Superstep.Channel as Channel
import Superstep.Driver as Driver
import Superstep.Id as Id exposing (EffectId(..), GraphVersion(..))
import Superstep.Node as Node
import Superstep.Runtime exposing (ScheduledEffect)
import Superstep.Task as Task
import Test exposing (Test, describe, test)


{-| A minimal graph with one node per backoff flavour.
-}
testGraph : Result (List (Superstep.ValidationFinding String)) (CompiledGraph String Int Int () ())
testGraph =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels
            (Channel.custom
                { channelOf = \_ -> "c"
                , combine = \_ head _ -> Ok head
                , apply = \_ state -> Ok state
                }
            )
        |> Superstep.addNode "immediate" (plain "immediate")
        |> Superstep.addNode "fixed"
            (plainWithRetry "fixed"
                { maxAttempts = 5, backoff = Node.Fixed 250, retryWhen = always True }
            )
        |> Superstep.addNode "expo"
            (plainWithRetry "expo"
                { maxAttempts = 8
                , backoff =
                    Node.Exponential
                        { initial = 100, maximum = 1500, jitter = Node.NoJitter }
                , retryWhen = always True
                }
            )
        |> Superstep.addNode "jittered"
            (plainWithRetry "jittered"
                { maxAttempts = 8
                , backoff =
                    Node.Exponential
                        { initial = 100, maximum = 1500, jitter = Node.FullJitter }
                , retryWhen = always True
                }
            )
        |> Superstep.startAt "immediate"
        |> Superstep.connect "immediate" "fixed"
        |> Superstep.connect "fixed" "expo"
        |> Superstep.connect "expo" "jittered"
        |> Superstep.endAt "jittered"
        |> Superstep.compileOrError identity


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

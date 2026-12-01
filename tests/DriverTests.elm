module DriverTests exposing (suite)

{-| The engine retries a failed node at once, so any wait before a retry is
left to `Superstep.Driver`: it delays the dispatch of every effect whose
attempt number is 2 or more by the backoff its owning node's retry policy
declares. That delay is decided by the pure functions `Driver.delayFor` and
`Driver.plan`, and these tests pin their arithmetic.

The fixture graph has one node for each kind of backoff: `"immediate"` with
the default policy, whose backoff is `Immediate`; `"fixed"` with `Fixed 250`;
`"expo"` with `Exponential` from 100 up to 1500 milliseconds without jitter;
and `"jittered"` with the same numbers and `FullJitter`. The graph is only
looked up, never run, and the effects are built by hand.

The tests establish the following.

  - An effect at attempt 1 gets no delay, whatever its node's backoff.
  - `Immediate` gives no delay at attempt 3.
  - `Fixed 250` gives 250 at attempts 2 and 4.
  - `Exponential` gives 100, 200 and 400 at attempts 2, 3 and 4, and at
    attempt 6 gives the maximum of 1500 where doubling would give 1600.
  - `FullJitter` marks the delay as jittered, with 100 as its upper bound at
    attempt 2.
  - An effect whose owning node is not in the graph gets no delay.
  - `plan` keeps the order of the effects it is given and pairs each with its
    delay.

They do not show that the engine emits effects at attempt 2 or more after a
retry, and they do not cover the wait itself. The commands that sleep, choose
the jittered wait from the clock and run the interpreter are beyond what
elm-test can inspect, and nothing here tests them.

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


{-| The fixture graph, with one node for each kind of backoff.

The control edges only chain the nodes together. No test runs the graph, and
`delayFor` reads nothing from a node but its backoff, so the retry policies'
`maxAttempts` and `retryWhen` play no part.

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


{-| Builds a node that completes as soon as it is activated, with the default
retry policy, which never retries and whose backoff is `Immediate`.
-}
plain : String -> Node.Node String Int Int () ()
plain id =
    Task.node id (\_ -> Node.complete []) |> Task.build


{-| Builds the same node as `plain`, with the retry policy `policy`.
-}
plainWithRetry : String -> Node.RetryPolicy -> Node.Node String Int Int () ()
plainWithRetry id policy =
    Task.node id (\_ -> Node.complete []) |> Task.withRetry policy |> Task.build


{-| Builds a scheduled effect at attempt `attempt`, owned by the root instance
of the node whose key is `nodeKey`.

The fixture's node keys are its node ids, so `nodeKey` serves as both. The
effect id and idempotency key are placeholders, because `delayFor` reads only
the owner and the attempt.

-}
effectFor : String -> Int -> ScheduledEffect String ()
effectFor nodeKey attempt =
    { effectId = EffectId "e"
    , owner = { nodeId = nodeKey, activation = Id.rootActivation, branch = Id.rootBranch }
    , attempt = attempt
    , effect = ()
    , idempotencyKey = "k"
    }


{-| The dispatch-planning tests, or one failing test naming the findings if the
fixture graph does not compile.
-}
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

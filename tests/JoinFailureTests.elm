module JoinFailureTests exposing (suite)

{-| Tests that when the spawned workers a `joinAll` waits for fail, the join
does not run its destination and the execution fails, even when the failures
were first retried.

The graph has three nodes. `spawner` spawns three instances of `worker` and
completes. `joinAll [ "worker" ]` schedules `sink` once every worker instance
has completed, and `sink` adds one to `sunk`, so `sunk` stays at 0 unless the
destination runs. Each worker either completes or fails as soon as it is
activated, according to the options the graph is built with. Nothing requests an
effect, so a single call to `start` runs the graph until nothing is left to run.

A join built with `joinAll` has the failure policy `FailFast`: a source instance
that fails, and is not retried, fails the execution. A retry is decided first. A
failure is retried when the node's retry policy accepts its failure class and
the instance has attempts left; only a failure that is not retried reaches the
join.

The tests establish four outcomes. When every worker completes, the run is
`Completed` and `sunk` is 1. When every worker fails with a `Permanent`
failure and no retry, the run is `Failed` and `sunk` is 0. The same holds
for a `Transient` failure with no retry. It holds too for a `Transient` failure
under `retryTransient 3`, which is retried until its three attempts are spent;
this is the case that sends a failure through the retry path before it reaches
the join. The tests check only the final status and `sunk`. They do not observe
that retries took place, and they do not check the failure's reason.

Not tested here are the other failure policies, the `AnyCompleted` and `AtLeast`
join policies, failures that arrive as effect results, and runs in which some
workers succeed and others fail.

-}

import Expect
import Json.Encode as E
import Set
import Superstep exposing (CompiledGraph)
import Superstep.Channel as Channel
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node
import Superstep.Runtime as Runtime exposing (RuntimeInput(..))
import Superstep.Task as WorkflowTask
import Test exposing (Test, describe, test)


{-| The application state: the number of commits in which `sink` wrote to it.
-}
type alias State =
    { sunk : Int }


{-| Compiles the test graph, with every worker behaving as `options` says.

If `failing` is `False`, each worker completes. If it is `True`, each fails on
activation with a failure of class `class`. `retry` is the workers' retry
policy. The number of workers is always three.

The single channel keeps the first write of each commit and adds it to `sunk`.
Only `sink` writes, so `sunk` is the number of commits in which `sink` ran.

-}
graphWith : { failing : Bool, class : Node.FailureClass, retry : Node.RetryPolicy } -> Result (List (Superstep.ValidationFinding String)) (CompiledGraph String State Int () ())
graphWith options =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels
            (Channel.custom
                { channelOf = \_ -> "c"
                , combine = \_ head _ -> Ok head
                , apply = \n state -> Ok { state | sunk = state.sunk + n }
                }
            )
        |> Superstep.addNode "spawner"
            (WorkflowTask.node "spawner"
                (\_ ->
                    Node.completeWith []
                        (List.map (\i -> Node.Spawn "worker" (E.int i)) [ 0, 1, 2 ])
                )
                |> WorkflowTask.build
            )
        |> Superstep.addNode "worker"
            (WorkflowTask.node "worker"
                (\_ ->
                    if options.failing then
                        Node.failWith (Node.failure options.class "worker refused")

                    else
                        Node.complete []
                )
                |> WorkflowTask.withRetry options.retry
                |> WorkflowTask.build
            )
        |> Superstep.addNode "sink"
            (WorkflowTask.node "sink" (\_ -> Node.complete [ 1 ]) |> WorkflowTask.build)
        |> Superstep.startAt "spawner"
        |> Superstep.joinAll [ "worker" ] "sink"
        |> Superstep.endAt "sink"
        |> Superstep.compileOrError identity


{-| Returns the status and the value of `sunk` after the graph built from
`options` has been started, or the reason it could not be compiled or started.

`start` alone is enough, because no node requests an effect and so the run
never waits on the host.

-}
outcome : { failing : Bool, class : Node.FailureClass, retry : Node.RetryPolicy } -> Result String ( Runtime.ExecutionStatus, Int )
outcome options =
    case graphWith options of
        Err findings ->
            Err ("graph did not compile: " ++ String.join "; " (List.map .message findings))

        Ok graph ->
            case Runtime.start graph (ExecutionId "x") { sunk = 0 } of
                Err error ->
                    Err (Runtime.runtimeErrorToString error)

                Ok reduction ->
                    Ok
                        ( Runtime.status reduction.execution
                        , (Runtime.currentState reduction.execution).sunk
                        )


{-| The retry policy that never retries.
-}
noRetries : Node.RetryPolicy
noRetries =
    Node.noRetry


{-| The four tests: one in which every worker succeeds, and three in which
every worker fails, differing in failure class and retry policy.
-}
suite : Test
suite =
    describe "joinAll over a spawned source, when the source fails"
        [ test "all workers succeed → the join fires and the destination runs" <|
            \_ ->
                outcome { failing = False, class = Node.Permanent, retry = noRetries }
                    |> Expect.equal (Ok ( Runtime.Completed, 1 ))
        , test "all workers fail under FailFast → the execution FAILS and the destination does NOT run" <|
            \_ ->
                case outcome { failing = True, class = Node.Permanent, retry = noRetries } of
                    Err reason ->
                        Expect.fail reason

                    Ok ( status, sunk ) ->
                        ( isFailed status, sunk )
                            |> Expect.equal ( True, 0 )
        , test "a TRANSIENT failure exhausting its retries also fails the join" <|
            \_ ->
                -- A `Transient` failure is one `retryTransient` accepts, so this
                -- worker is retried before its failure reaches the join. A
                -- `Permanent` one here would not be retried at all.
                case outcome { failing = True, class = Node.Transient, retry = Node.retryTransient 3 } of
                    Err reason ->
                        Expect.fail reason

                    Ok ( status, sunk ) ->
                        ( isFailed status, sunk )
                            |> Expect.equal ( True, 0 )
        , test "a transient failure with NO retries fails immediately" <|
            \_ ->
                case outcome { failing = True, class = Node.Transient, retry = noRetries } of
                    Err reason ->
                        Expect.fail reason

                    Ok ( status, sunk ) ->
                        ( isFailed status, sunk )
                            |> Expect.equal ( True, 0 )
        ]


{-| Returns whether `status` is `Failed`, whatever its reason.
-}
isFailed : Runtime.ExecutionStatus -> Bool
isFailed status =
    case status of
        Runtime.Failed _ ->
            True

        _ ->
            False

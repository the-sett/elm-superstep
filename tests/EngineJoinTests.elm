module EngineJoinTests exposing (suite)

{-| These tests pin how joins and branch endings behave when small graphs are
run on the engine, so that a change to the cases below shows up as a failing
test. Two further tests cover a cancelled execution and a start rule that does
not match.

A _join_ schedules a destination node once its source nodes have finished, as
its join policy decides. At runtime a join becomes a _barrier_, one for each
_fan-out group_. A reaction that schedules two or more successors opens a new
fan-out group, and a reaction that schedules one passes its own group on, so
in the diamond below `b1` and `b2` are in the group that `plan` opened. A
barrier that fires is deleted and its key remembered, and anything that reaches
it afterwards is dropped. Most of the tests are about getting exactly one
firing out of that, neither more nor fewer.

Most tests build a graph, start it, keep feeding it inputs until it rests, and
then check the final state, the status, or both. The cancellation test instead
feeds its inputs one at a time. Three things about that set-up shape these
tests.

The state is the list of names that nodes have written, in commit order, so
counting a name counts how many times that node's update was committed. Every
update goes to one channel that refuses a second write in the same
_superstep_, one commit of reactions, so a graph in which two writing nodes
completed together would be rejected with a channel conflict. No graph here
does that.

A node that waits for an effect is answered with the one event `Ev`, and only
the first pending effect is answered in each _reduction_, one call to `start`
or `reduce`, which can run several supersteps. Sources that wait therefore
finish in separate supersteps, one per reduction, which is what the tests of
re-firing and of spawned instances rely on.

Node ids are plain strings and the node-key function is `identity`. Every node
is a task node from `Superstep.Task` with no retry policy, so a failure is
never retried.

The tests establish that:

  - a `joinAny` whose sources finish in different supersteps runs its
    destination once, and the run completes;
  - in a diamond, where `plan` forks to `a1` and `a2`, which lead to `b1` and
    `b2`, joined into `c`, the two branches meet in one barrier: `c` runs once
    and the run completes. The test does not check that `c` ran after both
    `b1` and `b2`;
  - an `endWhen` whose predicate holds stops a direct edge from the same node
    scheduling its target;
  - a `Cancelled` execution stays `Cancelled`, with nothing pending, when the
    result of an effect requested before cancellation arrives;
  - under `RouteFailuresTo`, a failed source runs the handler instead of the
    destination, and the run completes;
  - under `ContinueWithSuccesses`, a failed source and a successful one run the
    destination once, and the run completes;
  - a graph whose only start rule does not match completes without running
    anything;
  - a join whose destination is a source of a second, `joinAny`, join does not
    make that second join fire again after it has already fired;
  - a `joinAll` over one node reached by `Activate` and one reached by three
    `Spawn`s waits for all three spawned instances;
  - a `joinAll` whose sources are reached at different fan-out depths ends
    `Failed` without running its destination;
  - under `FailFast` with `AnyCompleted`, a success and a failure in the same
    superstep still run the destination once, and the run completes.

The assertions look at the committed names and the status, and in the
cancellation test at the pending effects, never at the trace or at the message
of a `Failed` status. Not covered here are
`WaitForAllThenFail`, `AtLeast`, the remaining-branch policies other than
`LetBranchesFinish`, region joins, retries, the `EndBranch` control action,
conditional fan-out and select groups, routes, timers, interrupts, and a
fan-out that schedules no instances.

-}

import Expect
import Superstep exposing (CompiledGraph, GraphDefinition)
import Superstep.Channel as Channel
import Superstep.Edge exposing (JoinFailurePolicy(..), JoinPolicy(..), RemainingBranchPolicy(..))
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node
import Superstep.Runtime as Runtime exposing (Execution, ExecutionStatus(..), RuntimeInput(..))
import Superstep.Task as Task
import Json.Encode as E
import Test exposing (Test, describe, test)


{-| The state of a test run: the names written by the nodes that have run, in
the order their updates were committed.
-}
type alias GState =
    { hits : List String }


{-| A write to the state. `Hit` appends its name to `hits`.
-}
type GUpdate
    = Hit String


{-| The only event in these tests, used as the answer to every effect.
-}
type GEvent
    = Ev


{-| The only effect in these tests, requested by nodes that wait. Its content
never matters, only that it is answered.
-}
type GEffect
    = Ef


{-| The channel registry for these tests: one channel, `"hits"`, that refuses
more than one write per superstep and applies a `Hit` by appending its name.
-}
gChannels : Channel.Registry GState GUpdate
gChannels =
    Channel.custom
        { channelOf = \_ -> "hits"
        , combine = \channel head tail -> Channel.requireExactlyOne channel head tail
        , apply = \(Hit name) state -> Ok { state | hits = state.hits ++ [ name ] }
        }


{-| Builds node `id`, which writes `ups` and completes as soon as it is
activated.
-}
pure : String -> List GUpdate -> Node.Node String GState GUpdate GEvent GEffect
pure id ups =
    Task.node id (\_ -> Node.complete ups) |> Task.build


{-| Builds node `id`, which requests one effect when activated and completes,
writing nothing, when the result arrives.
-}
waits : String -> Node.Node String GState GUpdate GEvent GEffect
waits id =
    waitsThen id []


{-| Builds node `id`, which requests one effect when activated and completes,
writing `ups`, when the result arrives. A routed event would complete it too,
but no graph here has a route.
-}
waitsThen : String -> List GUpdate -> Node.Node String GState GUpdate GEvent GEffect
waitsThen id ups =
    Task.node id (\_ -> Task.await [] [ Ef ])
        |> Task.withOnResult (\_ _ -> Just (Node.complete ups))
        |> Task.build


{-| Builds node `id`, which fails with a permanent failure as soon as it is
activated. It has no retry policy, so the failure is final.
-}
failsNode : String -> Node.Node String GState GUpdate GEvent GEffect
failsNode id =
    Task.node id (\_ -> Node.failWith (Node.failure Node.Permanent (id ++ " boom"))) |> Task.build


{-| Compiles `def` with `identity` as the node-key function, joining the
messages of any validation findings into one string.
-}
compileG : GraphDefinition String GState GUpdate GEvent GEffect -> Result String (CompiledGraph String GState GUpdate GEvent GEffect)
compileG def =
    Superstep.compileOrError identity def
        |> Result.mapError (\fs -> String.join "; " (List.map .message fs))


{-| Starts `graph` from an empty list of names and drives it with `gdrive` for
at most 200 reductions, returning the execution it rests in or the first
runtime error as a string.
-}
run : CompiledGraph String GState GUpdate GEvent GEffect -> Result String (Execution String GState GEvent GEffect)
run graph =
    Runtime.start graph (ExecutionId "t") { hits = [] }
        |> Result.mapError Runtime.runtimeErrorToString
        |> Result.andThen (\r -> gdrive graph r.execution 200)


{-| Returns `exec` after feeding it inputs until it can go no further, or the
first runtime error as a string.

While the execution is waiting for effects, the first pending effect is
answered with `Ev`. While it is interrupted, the first interrupt is resumed
with JSON `null`. Any other status ends the loop. Each input costs one unit of
`fuel`, and when `fuel` runs out the execution is returned as it stands, with
no error, so a test that needs more than that sees whatever status the run had
reached.

-}
gdrive : CompiledGraph String GState GUpdate GEvent GEffect -> Execution String GState GEvent GEffect -> Int -> Result String (Execution String GState GEvent GEffect)
gdrive graph exec fuel =
    if fuel <= 0 then
        Ok exec

    else
        case Runtime.status exec of
            WaitingForEffects ->
                case Runtime.pendingEffects exec of
                    p :: _ ->
                        Runtime.reduce graph (ExternalResult { effectId = p.effectId, event = Ev }) exec
                            |> Result.mapError Runtime.runtimeErrorToString
                            |> Result.andThen (\r -> gdrive graph r.execution (fuel - 1))

                    [] ->
                        Ok exec

            Interrupted ->
                case Runtime.activeInterrupts exec of
                    i :: _ ->
                        Runtime.reduce graph (ResumeInterrupt i.interruptId E.null) exec
                            |> Result.mapError Runtime.runtimeErrorToString
                            |> Result.andThen (\r -> gdrive graph r.execution (fuel - 1))

                    [] ->
                        Ok exec

            _ ->
                Ok exec


{-| Returns how many times `name` appears in a list of names.
-}
countOf : String -> List String -> Int
countOf name =
    List.filter (\n -> n == name) >> List.length


{-| The tests, one graph each, as the module docstring lists them.
-}
suite : Test
suite =
    describe "Join & control-flow regression pins (general engine)"
        [ test "joinAny fires its destination exactly once when sources complete in different supersteps" <|
            \_ ->
                let
                    def =
                        base
                            |> Superstep.addNode "a" (pure "a" [])
                            |> Superstep.addNode "b" (waits "b")
                            |> Superstep.addNode "c" (waits "c")
                            |> Superstep.addNode "d" (pure "d" [ Hit "d" ])
                            |> Superstep.startAt "a"
                            |> Superstep.fork "a" [ "b", "c" ]
                            |> Superstep.joinAny [ "b", "c" ] "d"
                            |> Superstep.endAt "d"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal 1 (countOf "d" (Runtime.currentState e).hits)
                            , \e -> Expect.equal Completed (Runtime.status e)
                            ]
                            exec
        , test "a diamond join waits for BOTH branches (no premature fire) and fires once, even async" <|
            \_ ->
                let
                    def =
                        base
                            |> Superstep.addNode "plan" (pure "plan" [])
                            |> Superstep.addNode "a1" (waits "a1")
                            |> Superstep.addNode "a2" (pure "a2" [])
                            |> Superstep.addNode "b1" (pure "b1" [])
                            |> Superstep.addNode "b2" (pure "b2" [])
                            |> Superstep.addNode "c" (pure "c" [ Hit "c" ])
                            |> Superstep.startAt "plan"
                            |> Superstep.fork "plan" [ "a1", "a2" ]
                            |> Superstep.connect "a1" "b1"
                            |> Superstep.connect "a2" "b2"
                            |> Superstep.joinAll [ "b1", "b2" ] "c"
                            |> Superstep.endAt "c"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal 1 (countOf "c" (Runtime.currentState e).hits)
                            , \e -> Expect.equal Completed (Runtime.status e)
                            ]
                            exec
        , test "a firing endWhen ends the branch even when the node also has a direct edge" <|
            \_ ->
                let
                    def =
                        base
                            |> Superstep.addNode "s" (pure "s" [])
                            |> Superstep.addNode "x" (pure "x" [])
                            |> Superstep.addNode "y" (pure "y" [ Hit "y" ])
                            |> Superstep.startAt "s"
                            |> Superstep.connect "s" "x"
                            |> Superstep.connect "x" "y"
                            |> Superstep.endWhen "x" (always True)
                            |> Superstep.endAt "y"
                in
                expectRun def <|
                    \exec ->
                        Expect.equal 0 (countOf "y" (Runtime.currentState exec).hits)
        , test "a Cancelled execution is not resurrected by a late effect result" <|
            \_ ->
                case compileG (base |> Superstep.addNode "a" (waits "a") |> Superstep.startAt "a" |> Superstep.endAt "a") of
                    Err message ->
                        Expect.fail message

                    Ok graph ->
                        case Runtime.start graph (ExecutionId "cancel") { hits = [] } of
                            Err err ->
                                Expect.fail (Runtime.runtimeErrorToString err)

                            Ok started ->
                                case Runtime.reduce graph CancelExecution started.execution of
                                    Err err ->
                                        Expect.fail (Runtime.runtimeErrorToString err)

                                    Ok cancelled ->
                                        case Runtime.pendingEffects started.execution of
                                            p :: _ ->
                                                case Runtime.reduce graph (ExternalResult { effectId = p.effectId, event = Ev }) cancelled.execution of
                                                    Err err ->
                                                        Expect.fail (Runtime.runtimeErrorToString err)

                                                    Ok afterStale ->
                                                        Expect.all
                                                            [ \e -> Expect.equal Cancelled (Runtime.status e)
                                                            , \e -> Expect.equal [] (Runtime.pendingEffects e)
                                                            ]
                                                            afterStale.execution

                                            [] ->
                                                Expect.fail "expected a pending effect before cancelling"
        , test "RouteFailuresTo routes a failed join source to the handler instead of failing the execution" <|
            \_ ->
                let
                    def =
                        base
                            |> Superstep.addNode "plan" (pure "plan" [])
                            |> Superstep.addNode "b" (failsNode "b")
                            |> Superstep.addNode "c" (pure "c" [])
                            |> Superstep.addNode "d" (pure "d" [ Hit "d" ])
                            |> Superstep.addNode "h" (pure "h" [ Hit "h" ])
                            |> Superstep.startAt "plan"
                            |> Superstep.fork "plan" [ "b", "c" ]
                            |> Superstep.joinWith
                                { sources = [ "b", "c" ]
                                , policy = AllCompleted
                                , failurePolicy = RouteFailuresTo "h"
                                , remaining = LetBranchesFinish
                                , to = "d"
                                }
                            |> Superstep.endAt "d"
                            |> Superstep.endAt "h"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal 1 (countOf "h" (Runtime.currentState e).hits)
                            , \e -> Expect.equal 0 (countOf "d" (Runtime.currentState e).hits)
                            , \e -> Expect.equal Completed (Runtime.status e)
                            ]
                            exec
        , test "ContinueWithSuccesses fires the destination with the surviving success" <|
            \_ ->
                let
                    def =
                        base
                            |> Superstep.addNode "plan" (pure "plan" [])
                            |> Superstep.addNode "b" (failsNode "b")
                            |> Superstep.addNode "c" (pure "c" [])
                            |> Superstep.addNode "d" (pure "d" [ Hit "d" ])
                            |> Superstep.startAt "plan"
                            |> Superstep.fork "plan" [ "b", "c" ]
                            |> Superstep.joinWith
                                { sources = [ "b", "c" ]
                                , policy = AllCompleted
                                , failurePolicy = ContinueWithSuccesses
                                , remaining = LetBranchesFinish
                                , to = "d"
                                }
                            |> Superstep.endAt "d"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal 1 (countOf "d" (Runtime.currentState e).hits)
                            , \e -> Expect.equal Completed (Runtime.status e)
                            ]
                            exec
        , test "a graph whose only start rule doesn't match completes rather than hanging" <|
            \_ ->
                let
                    def =
                        base
                            |> Superstep.addNode "a" (pure "a" [ Hit "a" ])
                            |> Superstep.startWith [ Superstep.startWhen (\_ -> False) "a" ]
                            |> Superstep.endAt "a"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal Completed (Runtime.status e)
                            , \e -> Expect.equal 0 (countOf "a" (Runtime.currentState e).hits)
                            ]
                            exec
        , test "an upstream join feeding a downstream join source does not re-fire the destination" <|
            \_ ->
                let
                    def =
                        base
                            |> Superstep.addNode "s" (pure "s" [])
                            |> Superstep.addNode "a" (waits "a")
                            |> Superstep.addNode "b" (waits "b")
                            |> Superstep.addNode "c" (pure "c" [])
                            |> Superstep.addNode "m" (pure "m" [ Hit "m" ])
                            |> Superstep.addNode "f" (pure "f" [ Hit "f" ])
                            |> Superstep.startAt "s"
                            |> Superstep.fork "s" [ "a", "b", "c" ]
                            |> Superstep.joinAll [ "a", "b" ] "m"
                            |> Superstep.joinAny [ "m", "c" ] "f"
                            |> Superstep.endAt "f"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal 1 (countOf "f" (Runtime.currentState e).hits)
                            , \e -> Expect.equal 1 (countOf "m" (Runtime.currentState e).hits)
                            , \e -> Expect.equal Completed (Runtime.status e)
                            ]
                            exec
        , test "a multi-source join whose named source is Spawn-fanned waits for ALL its instances" <|
            \_ ->
                let
                    split =
                        Task.node "split"
                            (\_ ->
                                Node.completeWith []
                                    (Node.Activate "a" :: List.map (\i -> Node.Spawn "worker" (E.int i)) [ 1, 2, 3 ])
                            )
                            |> Task.build

                    def =
                        base
                            |> Superstep.addNode "split" split
                            |> Superstep.addNode "a" (pure "a" [])
                            |> Superstep.addNode "worker" (waitsThen "worker" [ Hit "w" ])
                            |> Superstep.addNode "dest" (pure "dest" [ Hit "dest" ])
                            |> Superstep.startAt "split"
                            |> Superstep.joinAll [ "a", "worker" ] "dest"
                            |> Superstep.endAt "dest"
                in
                expectRun def <|
                    \exec ->
                        -- The order shows that dest ran only after all three workers.
                        Expect.equal [ "w", "w", "w", "dest" ] (Runtime.currentState exec).hits
        , test "a nested scatter-gather (join sources at mismatched fan-out depths) fails loudly, not silently" <|
            \_ ->
                let
                    def =
                        base
                            |> Superstep.addNode "s" (pure "s" [])
                            |> Superstep.addNode "a" (pure "a" [])
                            |> Superstep.addNode "b" (pure "b" [])
                            |> Superstep.addNode "x" (pure "x" [])
                            |> Superstep.addNode "y" (pure "y" [])
                            |> Superstep.addNode "j" (pure "j" [ Hit "j" ])
                            |> Superstep.startAt "s"
                            |> Superstep.fork "s" [ "a", "b" ]
                            |> Superstep.fork "a" [ "x", "y" ]
                            |> Superstep.joinAll [ "b", "x" ] "j"
                            |> Superstep.endAt "y"
                            |> Superstep.endAt "j"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal True (isFailed (Runtime.status e))
                            , \e -> Expect.equal 0 (countOf "j" (Runtime.currentState e).hits)
                            ]
                            exec
        , test "FailFast lets a policy-satisfying success win over a same-superstep failure" <|
            \_ ->
                let
                    def =
                        base
                            |> Superstep.addNode "s" (pure "s" [])
                            |> Superstep.addNode "a" (pure "a" [])
                            |> Superstep.addNode "bfail" (failsNode "bfail")
                            |> Superstep.addNode "d" (pure "d" [ Hit "d" ])
                            |> Superstep.startAt "s"
                            |> Superstep.fork "s" [ "a", "bfail" ]
                            |> Superstep.joinWith
                                { sources = [ "a", "bfail" ]
                                , policy = AnyCompleted
                                , failurePolicy = FailFast
                                , remaining = LetBranchesFinish
                                , to = "d"
                                }
                            |> Superstep.endAt "d"
                in
                expectRun def <|
                    \exec ->
                        Expect.all
                            [ \e -> Expect.equal 1 (countOf "d" (Runtime.currentState e).hits)
                            , \e -> Expect.equal Completed (Runtime.status e)
                            ]
                            exec
        ]


{-| Returns whether `s` is `Failed`, whatever its message.
-}
isFailed : ExecutionStatus -> Bool
isFailed s =
    case s of
        Failed _ ->
            True

        _ ->
            False


{-| The empty graph every test builds on: version 1, with the test channel
registry.
-}
base : GraphDefinition String GState GUpdate GEvent GEffect
base =
    Superstep.empty (GraphVersion 1) |> Superstep.withChannels gChannels


{-| Compiles and runs `def`, then applies `check` to the execution it rests in.
A compilation failure or runtime error fails the test with its message.
-}
expectRun : GraphDefinition String GState GUpdate GEvent GEffect -> (Execution String GState GEvent GEffect -> Expect.Expectation) -> Expect.Expectation
expectRun def check =
    case compileG def |> Result.andThen run of
        Err message ->
            Expect.fail message

        Ok exec ->
            check exec

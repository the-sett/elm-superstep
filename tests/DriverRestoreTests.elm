module DriverRestoreTests exposing (suite)

{-| A saved execution records which effects are awaiting a result, but nothing
that was in flight survives with it, so an execution restored while awaiting an
effect waits forever unless restoring it dispatches that effect again. These
tests pin that `Superstep.Driver.restore` has that work to dispatch, that it
refuses an execution from a different graph version, and what
`Superstep.Driver.cancel` leaves behind.

A checkpoint here is an execution encoded to JSON with `Superstep.Persistence`
and decoded again. The fixture is a graph of one node that requests the effect
`"do-work"` when activated and completes when any result arrives. Starting it
leaves an execution awaiting that one effect, and every test begins from that
execution.

elm-test cannot look inside a `Cmd`, so the tests check `Driver.pendingWork`,
the pure function that says which effects and timers `restore` dispatches,
rather than the commands themselves. They establish the following.

  - The awaiting execution has `"do-work"` to dispatch, and a checkpoint round
    trip leaves that work unchanged, with the same effect id, attempt number
    and idempotency key.
  - Once the effect's result has been fed to the engine, there is nothing to
    dispatch. This holds because the engine removes a pending effect when its
    result arrives. The part of `pendingWork` that skips an effect marked as
    having a result is never reached, because the engine never marks one.
  - `restore` accepts the execution under a graph of the same version, and
    refuses it under a graph of version 2 with the graph-version mismatch
    error, reported as an exceeded runtime limit.
  - Cancelling a restored driver leaves the execution `Cancelled` with no
    pending effects, nothing for `restore` to dispatch, and no error in
    `lastError`. Cancelling twice leaves it `Cancelled`. A result that arrives
    after cancellation is accepted by the engine and leaves it `Cancelled`, and
    the cancelled execution survives a checkpoint round trip.

They do not cover the commands `restore` or `cancel` return, or that `restore`
dispatches exactly what `pendingWork` returns. The fixture requests no timer,
so timers in `pendingWork` are untested. The late result after cancellation is
fed to `Runtime.reduce` directly rather than through `Driver.update`, and the
test of `restore` accepting an execution checks only that it returns `Ok`.

-}

import Expect
import Json.Decode as D
import Json.Encode as E
import Superstep exposing (CompiledGraph)
import Superstep.Channel as Channel
import Superstep.Driver as Driver
import Superstep.Id as Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node
import Superstep.Persistence as Persistence
import Superstep.Runtime as Runtime exposing (Execution, RuntimeInput(..))
import Superstep.Task as WorkflowTask
import Task
import Test exposing (Test, describe, test)


{-| Builds the fixture graph at graph version `version`: one node, `"worker"`,
that requests the effect `"do-work"` when activated and completes when any
result arrives, adding 1 to the state.

It is the smallest graph whose execution can be saved while awaiting an effect.
The node-key function is `identity`, so each node's key is its id.

-}
graphAt : Int -> Result (List (Superstep.ValidationFinding String)) (CompiledGraph String Int Int String String)
graphAt version =
    Superstep.empty (GraphVersion version)
        |> Superstep.withChannels
            (Channel.custom
                { channelOf = \_ -> "c"
                , combine = \_ head _ -> Ok head
                , apply = \n state -> Ok (state + n)
                }
            )
        |> Superstep.addNode "worker"
            (WorkflowTask.node "worker" (\_ -> Node.request [] [ "do-work" ])
                |> WorkflowTask.withOnResult (\_ _ -> Just (Node.complete [ 1 ]))
                |> WorkflowTask.build
            )
        |> Superstep.startAt "worker"
        |> Superstep.endAt "worker"
        |> Superstep.compileOrError identity


{-| The persistence codecs for the fixture's types: node ids, events and effects
as JSON strings, and the state as a JSON integer.
-}
codecs : Persistence.Codecs String Int String String
codecs =
    { nodeId = { encode = E.string, decode = D.string }
    , state = { encode = E.int, decode = D.int }
    , event = { encode = E.string, decode = D.string }
    , effect = { encode = E.string, decode = D.string }
    }


{-| Builds the driver configuration for `graph`. Its interpreter answers every
effect with the event `"done"`, but it never runs, because elm-test does not
perform the commands that would call it.
-}
config : CompiledGraph String Int Int String String -> Driver.Config String Int Int String String (Driver.Msg String)
config graph =
    { graph = graph
    , interpret = \_ -> Task.succeed "done"
    , toMsg = identity
    }


{-| Returns `exec` after encoding it to a JSON string and decoding it again, or
the decoding error.
-}
roundTrip : Execution String Int String String -> Result D.Error (Execution String Int String String)
roundTrip exec =
    Persistence.encodeExecution codecs exec
        |> E.encode 0
        |> D.decodeString (Persistence.executionDecoder codecs identity)


{-| Returns the effect values that `restore` would dispatch for `exec`.
-}
effectsOf : Execution String Int String String -> List String
effectsOf exec =
    Driver.pendingWork exec |> .effects |> List.map .effect


{-| Returns a driver restored from `exec` under `graph`, without its commands,
or `Nothing` if `restore` refuses the execution.

`Driver.cancel` takes a `Driver`, and `restore` is how a driver is made from an
execution that already exists.

-}
driverFor :
    CompiledGraph String Int Int String String
    -> Execution String Int String String
    -> Maybe (Driver.Driver String Int String String)
driverFor graph exec =
    Driver.restore (config graph) exec |> Result.toMaybe |> Maybe.map Tuple.first


{-| Returns the driver `driverFor` gives after one `Driver.cancel`, without the
commands either returns.
-}
cancelledDriver :
    CompiledGraph String Int Int String String
    -> Execution String Int String String
    -> Maybe (Driver.Driver String Int String String)
cancelledDriver graph exec =
    driverFor graph exec |> Maybe.map (Driver.cancel (config graph) >> Tuple.first)


{-| The restore and cancel tests, run against the execution that starting the
version 1 fixture leaves awaiting its effect. If either fixture graph fails to
compile, or the engine rejects the start, the suite is instead one failing
test.
-}
suite : Test
suite =
    case ( graphAt 1, graphAt 2 ) of
        ( Ok graph, Ok laterGraph ) ->
            case Runtime.start graph (ExecutionId "exec-1") 0 of
                Err error ->
                    test "the fixture starts" <|
                        \_ -> Expect.fail (Runtime.runtimeErrorToString error)

                Ok started ->
                    let
                        awaiting =
                            started.execution
                    in
                    describe "Driver (restore, cancel)"
                        [ test "an execution awaiting an effect has work to re-dispatch" <|
                            \_ -> effectsOf awaiting |> Expect.equal [ "do-work" ]
                        , test "a checkpoint round-trip preserves that work exactly" <|
                            \_ ->
                                case roundTrip awaiting of
                                    Ok restored ->
                                        Driver.pendingWork restored
                                            |> Expect.equal (Driver.pendingWork awaiting)

                                    Err error ->
                                        Expect.fail (D.errorToString error)
                        , test "the re-dispatched effect keeps its id, attempt and idempotency key" <|
                            \_ ->
                                case ( roundTrip awaiting, List.head (Driver.pendingWork awaiting).effects ) of
                                    ( Ok restored, Just original ) ->
                                        List.head (Driver.pendingWork restored).effects
                                            |> Maybe.map (\e -> ( e.effectId, e.attempt, e.idempotencyKey ))
                                            |> Expect.equal (Just ( original.effectId, original.attempt, original.idempotencyKey ))

                                    _ ->
                                        Expect.fail "expected one pending effect that survives a round-trip"
                        , test "an effect whose result already arrived is NOT re-dispatched" <|
                            \_ ->
                                case List.head (Driver.pendingWork awaiting).effects of
                                    Nothing ->
                                        Expect.fail "expected a pending effect"

                                    Just pending ->
                                        case Runtime.reduce graph (ExternalResult { effectId = pending.effectId, event = "done" }) awaiting of
                                            Ok settled ->
                                                effectsOf settled.execution |> Expect.equal []

                                            Err error ->
                                                Expect.fail (Runtime.runtimeErrorToString error)
                        , test "restore accepts a checkpoint from its own graph version" <|
                            \_ ->
                                Driver.restore (config graph) awaiting
                                    |> Result.map (\_ -> "ok")
                                    |> Expect.equal (Ok "ok")
                        , test "restore refuses a checkpoint from a different graph version" <|
                            \_ ->
                                Driver.restore (config laterGraph) awaiting
                                    |> Result.map (\_ -> "ok")
                                    |> Result.mapError Runtime.runtimeErrorToString
                                    |> Expect.equal
                                        (Err "runtime limit exceeded: graph version mismatch; explicit migration required")
                        , describe "Driver.cancel"
                            [ test "leaves the execution Cancelled" <|
                                \_ ->
                                    cancelledDriver graph awaiting
                                        |> Maybe.map (Driver.execution >> Runtime.status)
                                        |> Expect.equal (Just Runtime.Cancelled)
                            , test "clears the pending-effect table outright" <|
                                \_ ->
                                    cancelledDriver graph awaiting
                                        |> Maybe.map (Driver.execution >> Runtime.pendingEffects >> List.length)
                                        |> Expect.equal (Just 0)
                            , test "leaves nothing for restore to re-dispatch" <|
                                \_ ->
                                    cancelledDriver graph awaiting
                                        |> Maybe.map (Driver.execution >> effectsOf)
                                        |> Expect.equal (Just [])
                            , test "records no runtime error" <|
                                \_ ->
                                    cancelledDriver graph awaiting
                                        |> Maybe.map (Driver.lastError >> Maybe.map Runtime.runtimeErrorToString)
                                        |> Expect.equal (Just Nothing)
                            , test "is idempotent" <|
                                \_ ->
                                    cancelledDriver graph awaiting
                                        |> Maybe.map
                                            (Driver.cancel (config graph)
                                                >> Tuple.first
                                                >> Driver.execution
                                                >> Runtime.status
                                            )
                                        |> Expect.equal (Just Runtime.Cancelled)
                            , test "a late result for a cancelled execution is ignored, not an error" <|
                                \_ ->
                                    case ( cancelledDriver graph awaiting, List.head (Driver.pendingWork awaiting).effects ) of
                                        ( Just driver, Just pending ) ->
                                            Runtime.reduce graph
                                                (ExternalResult { effectId = pending.effectId, event = "done" })
                                                (Driver.execution driver)
                                                |> Result.map (.execution >> Runtime.status)
                                                |> Expect.equal (Ok Runtime.Cancelled)

                                        _ ->
                                            Expect.fail "expected a cancellable driver with one pending effect"
                            , test "the cancelled execution still round-trips through the checkpoint" <|
                                \_ ->
                                    case cancelledDriver graph awaiting of
                                        Just driver ->
                                            roundTrip (Driver.execution driver)
                                                |> Result.map Runtime.status
                                                |> Result.mapError D.errorToString
                                                |> Expect.equal (Ok Runtime.Cancelled)

                                        Nothing ->
                                            Expect.fail "expected a cancellable driver"
                            ]
                        ]

        _ ->
            test "the fixture graphs compile" <|
                \_ -> Expect.fail "graphAt failed to compile"

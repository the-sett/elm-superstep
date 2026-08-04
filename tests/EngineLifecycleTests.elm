module EngineLifecycleTests exposing (suite)

{-| The general-model semantics that had no equivalent under the old
workflow engine: long-lived (`RemainActive`) nodes, `Listening` status, event
routing, `Publish`, first-class timers, `Deactivate`/`BecomeInactive`, the
RemainActive-vs-join rule, and FIFO queue determinism.
-}

import Expect
import Superstep exposing (CompiledGraph, GraphDefinition)
import Superstep.Channel as Channel
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node exposing (RuntimeEvent(..))
import Superstep.Runtime as Runtime exposing (Execution, ExecutionStatus(..), RuntimeInput(..), TraceEvent(..))
import Superstep.Task as Task
import Test exposing (Test, describe, test)


type alias LState =
    { log : List String }


type LUpdate
    = Log String


type LEvent
    = Ping String
    | Pong String
    | Arm
    | Stop


type LEffect
    = LEffect


channels : Channel.Registry LState LUpdate
channels =
    Channel.custom
        { channelOf = \_ -> "log"
        , combine =
            \_ head tail ->
                -- Append channel: fold all concurrent writes in order.
                Ok (Log (String.join "," (List.map (\(Log s) -> s) (head :: tail))))
        , apply = \(Log s) state -> Ok { state | log = state.log ++ String.split "," s }
        }


base : GraphDefinition String LState LUpdate LEvent LEffect
base =
    Superstep.empty (GraphVersion 1) |> Superstep.withChannels channels


{-| A long-lived listener: reacts to routed `Ping`s, deactivates on `Stop`.
-}
listener : Node.Node String LState LUpdate LEvent LEffect
listener =
    Node.node "listener"
        (\runtimeEvent _ ->
            case runtimeEvent of
                Activated ->
                    Node.continue [ Log "up" ]

                External (Ping tag) ->
                    Node.continue [ Log ("ping:" ++ tag) ]

                External Stop ->
                    { updates = [ Log "down" ]
                    , effects = []
                    , control = []
                    , disposition = Node.BecomeInactive
                    }

                External Arm ->
                    Node.continue []
                        |> Node.withControl [ Node.RequestTimer (Superstep.Id.TimerId "deadline") 5000 ]

                TimerElapsed _ ->
                    Node.continue [ Log "timeout" ]

                _ ->
                    Node.ignore
        )


{-| A second listener that reacts to internal `Pong`s published by a relay.
-}
ponger : Node.Node String LState LUpdate LEvent LEffect
ponger =
    Node.node "ponger"
        (\runtimeEvent _ ->
            case runtimeEvent of
                External (Pong tag) ->
                    Node.continue [ Log ("pong:" ++ tag) ]

                _ ->
                    Node.ignore
        )


{-| A relay: republishes each `Ping` as a `Pong` (internal event).
-}
relay : Node.Node String LState LUpdate LEvent LEffect
relay =
    Node.node "relay"
        (\runtimeEvent _ ->
            case runtimeEvent of
                External (Ping tag) ->
                    Node.continue [] |> Node.withControl [ Node.Publish (Pong tag) ]

                _ ->
                    Node.ignore
        )


isPing : LEvent -> Bool
isPing e =
    case e of
        Ping _ ->
            True

        _ ->
            False


isPong : LEvent -> Bool
isPong e =
    case e of
        Pong _ ->
            True

        _ ->
            False


compileL : GraphDefinition String LState LUpdate LEvent LEffect -> Result String (CompiledGraph String LState LUpdate LEvent LEffect)
compileL def =
    Superstep.compileOrError identity def
        |> Result.mapError (\fs -> String.join "; " (List.map .message fs))


startL : CompiledGraph String LState LUpdate LEvent LEffect -> Result String (Runtime.Reduction String LState LEvent LEffect)
startL graph =
    Runtime.start graph (ExecutionId "life") { log = [] }
        |> Result.mapError Runtime.runtimeErrorToString


feed : CompiledGraph String LState LUpdate LEvent LEffect -> RuntimeInput LEvent -> Runtime.Reduction String LState LEvent LEffect -> Result String (Runtime.Reduction String LState LEvent LEffect)
feed graph input r =
    Runtime.reduce graph input r.execution
        |> Result.mapError Runtime.runtimeErrorToString


listenerGraph : GraphDefinition String LState LUpdate LEvent LEffect
listenerGraph =
    base
        |> Superstep.addNode "listener" listener
        |> Superstep.startAt "listener"
        |> Superstep.route "ping" isPing "listener"
        |> Superstep.route "stop" (\e -> e == Stop) "listener"
        |> Superstep.route "arm" (\e -> e == Arm) "listener"


suite : Test
suite =
    describe "General-model lifecycle semantics"
        [ test "a RemainActive node makes the execution Listening, not Completed" <|
            \_ ->
                withGraph listenerGraph <|
                    \graph ->
                        startL graph
                            |> Result.map
                                (\r ->
                                    ( Runtime.status r.execution
                                    , (Runtime.currentState r.execution).log
                                    )
                                )
                            |> Expect.equal (Ok ( Listening, [ "up" ] ))
        , test "routed events are delivered FIFO to the active listener and it stays Listening" <|
            \_ ->
                withGraph listenerGraph <|
                    \graph ->
                        startL graph
                            |> Result.andThen (feed graph (ExternalEvent (Ping "1")))
                            |> Result.andThen (feed graph (ExternalEvent (Ping "2")))
                            |> Result.map
                                (\r ->
                                    ( Runtime.status r.execution
                                    , (Runtime.currentState r.execution).log
                                    )
                                )
                            |> Expect.equal (Ok ( Listening, [ "up", "ping:1", "ping:2" ] ))
        , test "BecomeInactive removes the listener; the execution then completes" <|
            \_ ->
                withGraph listenerGraph <|
                    \graph ->
                        startL graph
                            |> Result.andThen (feed graph (ExternalEvent Stop))
                            |> Result.map
                                (\r ->
                                    ( Runtime.status r.execution
                                    , (Runtime.currentState r.execution).log
                                    )
                                )
                            |> Expect.equal (Ok ( Completed, [ "up", "down" ] ))
        , test "an event with no active route target is dropped with a trace, state untouched" <|
            \_ ->
                withGraph listenerGraph <|
                    \graph ->
                        startL graph
                            |> Result.andThen (feed graph (ExternalEvent (Pong "x")))
                            |> Result.map
                                (\r ->
                                    ( List.member EventDropped r.trace
                                    , (Runtime.currentState r.execution).log
                                    )
                                )
                            |> Expect.equal (Ok ( True, [ "up" ] ))
        , test "Publish delivers through routes within the same reduction (relay -> ponger)" <|
            \_ ->
                let
                    def =
                        base
                            |> Superstep.addNode "relay" relay
                            |> Superstep.addNode "ponger" ponger
                            |> Superstep.startAt "relay"
                            |> Superstep.startAt "ponger"
                            |> Superstep.route "ping" isPing "relay"
                            |> Superstep.route "pong" isPong "ponger"
                in
                withGraph def <|
                    \graph ->
                        startL graph
                            |> Result.andThen (feed graph (ExternalEvent (Ping "a")))
                            |> Result.map
                                (\r ->
                                    ( Runtime.status r.execution
                                    , (Runtime.currentState r.execution).log
                                    )
                                )
                            |> Expect.equal (Ok ( Listening, [ "pong:a" ] ))
        , test "RequestTimer emits a ScheduledTimer; TimerFired delivers TimerElapsed to the owner" <|
            \_ ->
                withGraph listenerGraph <|
                    \graph ->
                        startL graph
                            |> Result.andThen (feed graph (ExternalEvent Arm))
                            |> Result.andThen
                                (\r ->
                                    case r.timers of
                                        [ timer ] ->
                                            if timer.delayMs == 5000 then
                                                feed graph (TimerFired timer.token) r

                                            else
                                                Err "unexpected timer delay"

                                        _ ->
                                            Err "expected exactly one scheduled timer"
                                )
                            |> Result.map
                                (\r ->
                                    ( Runtime.status r.execution
                                    , (Runtime.currentState r.execution).log
                                    , List.length (Runtime.pendingTimers r.execution)
                                    )
                                )
                            |> Expect.equal (Ok ( Listening, [ "up", "timeout" ], 0 ))
        , test "re-arming a timer replaces the pending deadline; the superseded token is stale" <|
            \_ ->
                withGraph listenerGraph <|
                    \graph ->
                        startL graph
                            |> Result.andThen (feed graph (ExternalEvent Arm))
                            |> Result.andThen
                                (\r1 ->
                                    case r1.timers of
                                        [ first ] ->
                                            feed graph (ExternalEvent Arm) r1
                                                |> Result.map (\r2 -> ( first, r2 ))

                                        _ ->
                                            Err "expected one timer from the first arm"
                                )
                            |> Result.andThen
                                (\( first, r2 ) ->
                                    if List.length (Runtime.pendingTimers r2.execution) /= 1 then
                                        Err "re-arming must replace, not accumulate"

                                    else
                                        feed graph (TimerFired first.token) r2
                                )
                            |> Result.map
                                (\r3 ->
                                    ( List.member (StaleTimerIgnored "x") r3.trace
                                        |> always (List.any isStaleTimer r3.trace)
                                    , (Runtime.currentState r3.execution).log
                                    , List.length (Runtime.pendingTimers r3.execution)
                                    )
                                )
                            |> Expect.equal (Ok ( True, [ "up" ], 1 ))
        , test "an unknown timer token is ignored as stale" <|
            \_ ->
                withGraph listenerGraph <|
                    \graph ->
                        startL graph
                            |> Result.andThen (feed graph (TimerFired "nope"))
                            |> Result.map (\r -> List.member (StaleTimerIgnored "nope") r.trace)
                            |> Expect.equal (Ok True)
        , test "a RemainActive node never credits a join; leaving without completing fails it loudly" <|
            \_ ->
                let
                    def =
                        base
                            |> Superstep.addNode "s" (Task.node "s" (\_ -> Node.complete []) |> Task.build)
                            |> Superstep.addNode "listener" listener
                            |> Superstep.addNode "b" (Task.node "b" (\_ -> Node.complete []) |> Task.build)
                            |> Superstep.addNode "d" (Task.node "d" (\_ -> Node.complete [ Log "d" ]) |> Task.build)
                            |> Superstep.startAt "s"
                            |> Superstep.fork "s" [ "listener", "b" ]
                            |> Superstep.joinAll [ "listener", "b" ] "d"
                            |> Superstep.endAt "d"
                            |> Superstep.route "stop" (\e -> e == Stop) "listener"
                in
                withGraph def <|
                    \graph ->
                        startL graph
                            |> Result.andThen
                                (\r1 ->
                                    -- Alive listener + open barrier: Listening, d not fired.
                                    if Runtime.status r1.execution /= Listening then
                                        Err "expected Listening while the barrier is open"

                                    else if List.member "d" (Runtime.currentState r1.execution).log then
                                        Err "join must not fire off a RemainActive node"

                                    else
                                        feed graph (ExternalEvent Stop) r1
                                )
                            |> Result.map (\r2 -> Runtime.status r2.execution)
                            |> Result.map isUnsatisfiableFailure
                            |> Expect.equal (Ok True)
        , test "Deactivate removes all instances of the target node" <|
            \_ ->
                let
                    killer =
                        Node.node "killer"
                            (\runtimeEvent _ ->
                                case runtimeEvent of
                                    External (Ping _) ->
                                        Node.continue [] |> Node.withControl [ Node.Deactivate "listener" ]

                                    _ ->
                                        Node.ignore
                            )

                    def =
                        base
                            |> Superstep.addNode "listener" listener
                            |> Superstep.addNode "killer" killer
                            |> Superstep.startAt "listener"
                            |> Superstep.startAt "killer"
                            |> Superstep.route "ping" isPing "killer"
                in
                withGraph def <|
                    \graph ->
                        startL graph
                            |> Result.andThen (feed graph (ExternalEvent (Ping "kill")))
                            |> Result.map
                                (\r ->
                                    Runtime.activeInstances r.execution
                                        |> List.map (\nr -> nr.instance.nodeId)
                                )
                            |> Expect.equal (Ok [ "killer" ])
        ]


isStaleTimer : TraceEvent String -> Bool
isStaleTimer ev =
    case ev of
        StaleTimerIgnored _ ->
            True

        _ ->
            False


isUnsatisfiableFailure : ExecutionStatus -> Bool
isUnsatisfiableFailure s =
    case s of
        Failed reason ->
            String.contains "unsatisfiable join barrier" reason

        _ ->
            False


withGraph :
    GraphDefinition String LState LUpdate LEvent LEffect
    -> (CompiledGraph String LState LUpdate LEvent LEffect -> Expect.Expectation)
    -> Expect.Expectation
withGraph def check =
    case compileL def of
        Err message ->
            Expect.fail message

        Ok graph ->
            check graph

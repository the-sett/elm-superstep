module EngineLifecycleTests exposing (suite)

{-| These tests pin down how the engine treats an instance that stays alive
between inputs, which is what a long-running execution is made of.

An instance whose reaction has the `RemainActive` disposition stays in the
execution's active set after it reacts. Only an instance in the active set can
receive an event delivered through a route, the result of an effect, or the
firing of a timer it asked for. A route never creates an instance, so an event
that no route matches, or whose route targets nothing active, is dropped. An
execution that still has an active instance, with nothing awaiting an effect
and nothing interrupted, is `Listening` rather than `Completed`: it is alive
and waiting for input. Staying active is also not completing: only completion
credits a join source as a success, and a failure with no retry left is
credited as a failure.

Every test graph writes to one piece of state, a log of strings, into which the
test nodes write entries. A test runs an execution, may feed it inputs, and
checks some of: the resulting status, the log, the trace, the timers handed to
the host, the timers still pending in the execution (`Runtime.pendingTimers`),
and the instances still active.

The tests establish that:

  - a start node that remains active leaves the execution `Listening`;
  - two external events fed in two separate _reductions_, where a reduction is
    one call to `start` or `reduce`, are both handled, in the order they were
    fed, and the execution stays `Listening`;
  - a `BecomeInactive` reaction from the only active instance lets the
    execution complete;
  - an event that no route matches is traced as `EventDropped` and leaves the
    state unchanged;
  - an event from `Publish` is delivered through routes within the same
    reduction that published it;
  - `RequestTimer` hands the host one timer with the requested delay, and
    firing its _token_, the string that identifies the timer and that the host
    hands back when it fires, delivers `TimerElapsed` to the instance that
    asked and leaves no timer pending;
  - asking again for a timer with the same id leaves one timer pending, and
    firing the superseded token is traced as stale and delivers nothing;
  - a token that was never issued is traced as stale;
  - a join over a listener and a node that completes does not fire while the
    listener stays active, and once the listener leaves with `BecomeInactive`
    the execution fails because the join can no longer fire;
  - `Deactivate` removes the active instance of the node it names.

They do not cover the order in which several events queued within one
reduction are delivered, since no test publishes more than one event in a
reduction, though the label of the second test says "FIFO". Nor do they cover
`Deactivate` against a node with more than one active instance, though its
label says "all instances", or timers requested alongside a disposition other
than `RemainActive`. The re-arm test accepts any stale-timer trace, not only
one naming the superseded token.

-}

import Expect
import Superstep exposing (CompiledGraph, GraphDefinition)
import Superstep.Channel as Channel
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node exposing (RuntimeEvent(..))
import Superstep.Runtime as Runtime exposing (Execution, ExecutionStatus(..), RuntimeInput(..), TraceEvent(..))
import Superstep.Task as Task
import Test exposing (Test, describe, test)


{-| The application state of every test graph: the entries the nodes have
written, oldest first.
-}
type alias LState =
    { log : List String }


{-| A write to the log.

`Log` carries one entry, or, once the channel has combined several writes, all
of their entries joined by commas.

-}
type LUpdate
    = Log String


{-| The events that test graphs route to their nodes.

`Ping` and `Pong` carry a tag. `listener` writes `"ping:"` followed by the tag
of a `Ping` into the log, and `ponger` writes `"pong:"` followed by the tag of
a `Pong`. `relay` turns a `Ping` into a `Pong` with the same tag.

`Arm` asks `listener` to request its timer.

`Stop` asks `listener` to leave the active set.

-}
type LEvent
    = Ping String
    | Pong String
    | Arm
    | Stop


{-| The effect type of the test graphs. No node requests an effect, so its one
constructor is never used.
-}
type LEffect
    = LEffect


{-| The channel registry of the test graphs, which puts every write on one
channel, `"log"`, and appends it to the log.

The writes of one commit are joined with commas in canonical order and split
again when applied, so each becomes one entry, in that order. An entry that
itself contains a comma would become several.

-}
channels : Channel.Registry LState LUpdate
channels =
    Channel.custom
        { channelOf = \_ -> "log"
        , combine =
            \_ head tail ->
                Ok (Log (String.join "," (List.map (\(Log s) -> s) (head :: tail))))
        , apply = \(Log s) state -> Ok { state | log = state.log ++ String.split "," s }
        }


{-| An empty graph definition that has the log registry and nothing else, from
which every test graph is built.
-}
base : GraphDefinition String LState LUpdate LEvent LEffect
base =
    Superstep.empty (GraphVersion 1) |> Superstep.withChannels channels


{-| A node that stays active until told to stop.

It writes `"up"` when activated and `"ping:<tag>"` for each `Ping`. `Arm`
requests a 5000 ms timer with the id `"deadline"`, and the timer's firing
writes `"timeout"`. `Stop` writes `"down"` and leaves the active set with
`BecomeInactive`. Anything else is ignored, and the node stays active.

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


{-| A node that stays active and writes `"pong:<tag>"` for each `Pong` it
receives, and ignores everything else.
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


{-| A node that stays active and publishes a `Pong` with the same tag for each
`Ping` it receives. It writes nothing to the log.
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


{-| Returns whether `e` is a `Ping`.
-}
isPing : LEvent -> Bool
isPing e =
    case e of
        Ping _ ->
            True

        _ ->
            False


{-| Returns whether `e` is a `Pong`.
-}
isPong : LEvent -> Bool
isPong e =
    case e of
        Pong _ ->
            True

        _ ->
            False


{-| Compiles `def`, using each node's `String` id as its node key. A rejected
definition gives the messages of its validation findings, joined into one
string.
-}
compileL : GraphDefinition String LState LUpdate LEvent LEffect -> Result String (CompiledGraph String LState LUpdate LEvent LEffect)
compileL def =
    Superstep.compileOrError identity def
        |> Result.mapError (\fs -> String.join "; " (List.map .message fs))


{-| Starts an execution of `graph` with an empty log, giving the message of any
runtime error.
-}
startL : CompiledGraph String LState LUpdate LEvent LEffect -> Result String (Runtime.Reduction String LState LEvent LEffect)
startL graph =
    Runtime.start graph (ExecutionId "life") { log = [] }
        |> Result.mapError Runtime.runtimeErrorToString


{-| Feeds `input` to the execution in the reduction `r`, giving the next
reduction or the message of any runtime error. The reduction comes last so
that calls can be chained with `Result.andThen`.
-}
feed : CompiledGraph String LState LUpdate LEvent LEffect -> RuntimeInput LEvent -> Runtime.Reduction String LState LEvent LEffect -> Result String (Runtime.Reduction String LState LEvent LEffect)
feed graph input r =
    Runtime.reduce graph input r.execution
        |> Result.mapError Runtime.runtimeErrorToString


{-| A graph whose one node, `listener`, is a start node and is the target of
routes for `Ping`, `Stop` and `Arm`. No route matches `Pong`.
-}
listenerGraph : GraphDefinition String LState LUpdate LEvent LEffect
listenerGraph =
    base
        |> Superstep.addNode "listener" listener
        |> Superstep.startAt "listener"
        |> Superstep.route "ping" isPing "listener"
        |> Superstep.route "stop" (\e -> e == Stop) "listener"
        |> Superstep.route "arm" (\e -> e == Arm) "listener"


{-| The lifecycle tests, as listed in the module docstring.
-}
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


{-| Returns whether a trace event records a timer firing that was ignored as
stale.
-}
isStaleTimer : TraceEvent String -> Bool
isStaleTimer ev =
    case ev of
        StaleTimerIgnored _ ->
            True

        _ ->
            False


{-| Returns whether a status is the failure the engine reports when a join
barrier is left that can no longer fire.
-}
isUnsatisfiableFailure : ExecutionStatus -> Bool
isUnsatisfiableFailure s =
    case s of
        Failed reason ->
            String.contains "unsatisfiable join barrier" reason

        _ ->
            False


{-| Compiles `def` and runs `check` on the compiled graph, or fails the test
with the validation findings' messages if it does not compile.
-}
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

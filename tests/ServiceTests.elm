module ServiceTests exposing (suite)

{-| These tests check that a call node built by `Superstep.Service.callNode`
makes its request and then completes or fails on the answer, and that
`Superstep.Service.failure` classifies an error through the service it is given.

A _call node_ is a node that, when activated, asks the host for one effect, the
request, and then waits for an event carrying the outcome. A _service_ is a pair
of functions that turn one error type into a failure class and a reason for
people to read. Neither needs to know what the service really is, so the tests
use a toy one: a key lookup whose request is a `String`, whose response is a
`String`, and whose errors are `ToyError`.

The graph is a single call node, `"lookup"`, which is both where the run starts
and where its branch ends. Running it means starting an execution, answering
the one effect it asks for, and reading the status and state that result.

What the tests establish:

  - the node asks for exactly one effect, and that effect is `Lookup "k1"`,
    built from the node's `request` and `toEffect`;
  - a successful answer runs `onResponse`, whose update is committed, and the
    execution is `Completed`;
  - a failed answer fails the activation, and since the node has no retry
    policy, the execution is `Failed` with the failure's reason as its message;
  - `failure` gives the class and the reason that the service's `classify` and
    `describe` give.

What they do not cover: an event the node's `fromEvent` rejects, which the node
is meant to ignore (no test sends `SomethingElse`); an event delivered by a
route rather than as an effect result; the failure class of a carried failure,
which the second test does not check; retrying a call node given a retry
policy; and `Superstep.Service.perform`, which runs a `Task` and so cannot be
exercised by a pure test.

-}

import Expect
import Superstep exposing (CompiledGraph)
import Superstep.Channel as Channel
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node
import Superstep.Runtime as Runtime exposing (ExecutionStatus(..), RuntimeInput(..))
import Superstep.Service as Service
import Test exposing (Test, describe, test)


{-| The state of a lookup run: the value found, or `Nothing` until a lookup
succeeds.
-}
type alias State =
    { found : Maybe String }


{-| The one write the graph makes, which records the value a lookup found.
-}
type Update
    = SetFound String


{-| The errors of the toy lookup service. `Busy` is classified as rate limited,
and `NotFound` carries the key that was missing and is classified as permanent.
-}
type ToyError
    = Busy
    | NotFound String


{-| The events the host can feed back.

`Looked` carries the outcome of a lookup, as the call node's `fromEvent`
accepts it. `SomethingElse` is an event that `fromEvent` rejects. No test sends
it.

-}
type Event
    = Looked (Result Node.NodeFailure String)
    | SomethingElse


{-| The one effect a call node here asks for: a lookup of the key it carries.
-}
type Effect
    = Lookup String


{-| The toy lookup service. `Busy` becomes a `RateLimited` failure with the
reason `"busy"`, and `NotFound key` a `Permanent` failure with the reason
`"no such key: "` followed by the key.
-}
toyService : Service.Service ToyError
toyService =
    { classify =
        \error ->
            case error of
                Busy ->
                    Node.RateLimited

                NotFound _ ->
                    Node.Permanent
    , describe =
        \error ->
            case error of
                Busy ->
                    "busy"

                NotFound key ->
                    "no such key: " ++ key
    }


{-| The channel registry. Every update writes the one channel `"found"`, and a
second write to it in one superstep is a conflict.
-}
channels : Channel.Registry State Update
channels =
    Channel.custom
        { channelOf = \_ -> "found"
        , combine = \channel head tail -> Channel.requireExactlyOne channel head tail
        , apply = \(SetFound value) state -> Ok { state | found = Just value }
        }


{-| The compiled graph, one call node `"lookup"` that is started unconditionally
and ends its branch. Its request is always the key `"k1"`, and a successful
response is written to `found`. The `Err` carries the messages of any error
findings, joined with `"; "`.
-}
graph : Result String (CompiledGraph String State Update Event Effect)
graph =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels channels
        |> Superstep.addNode "lookup"
            (Service.callNode
                { id = "lookup"
                , request = \_ -> "k1"
                , toEffect = Lookup
                , fromEvent =
                    \event ->
                        case event of
                            Looked outcome ->
                                Just outcome

                            SomethingElse ->
                                Nothing
                , onResponse = \value _ -> Node.complete [ SetFound value ]
                }
            )
        |> Superstep.startAt "lookup"
        |> Superstep.endAt "lookup"
        |> Superstep.compileOrError identity
        |> Result.mapError (\fs -> String.join "; " (List.map .message fs))


{-| Returns the status and the `found` value that result from starting a run of
`graph` and answering its request with `event`.

The result is an `Err` if the graph does not compile, if the engine returns an
error, or if the run does not ask for exactly one effect equal to `Lookup "k1"`.
So an `Ok` also establishes that the request was emitted as expected.

-}
answer : Event -> Result String ( ExecutionStatus, Maybe String )
answer event =
    graph
        |> Result.andThen
            (\compiled ->
                Runtime.start compiled (ExecutionId "s") { found = Nothing }
                    |> Result.mapError Runtime.runtimeErrorToString
                    |> Result.andThen
                        (\r ->
                            case Runtime.pendingEffects r.execution of
                                [ pending ] ->
                                    if pending.payload == Lookup "k1" then
                                        Runtime.reduce compiled
                                            (ExternalResult { effectId = pending.effectId, event = event })
                                            r.execution
                                            |> Result.mapError Runtime.runtimeErrorToString

                                    else
                                        Err "the request was not emitted verbatim"

                                _ ->
                                    Err "expected exactly one pending effect"
                        )
            )
        |> Result.map (\r -> ( Runtime.status r.execution, (Runtime.currentState r.execution).found ))


{-| The service tests: a successful call, a failed call, and classification
through `failure`.
-}
suite : Test
suite =
    describe "Superstep.Service"
        [ test "callNode emits the effect and completes on a response" <|
            \_ ->
                answer (Looked (Ok "v1"))
                    |> Expect.equal (Ok ( Completed, Just "v1" ))
        , test "a carried failure fails the activation with its reason" <|
            \_ ->
                answer (Looked (Err (Service.failure toyService (NotFound "k1"))))
                    |> Expect.equal (Ok ( Failed "no such key: k1", Nothing ))
        , test "failure classifies through the service" <|
            \_ ->
                Service.failure toyService Busy
                    |> Expect.equal (Node.failure Node.RateLimited "busy")
        ]

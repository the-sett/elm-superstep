module Superstep.Service exposing
    ( Service, failure, perform
    , CallConfig, callNode
    )

{-| Many nodes make one request to an outside service and wait for the answer,
and this module builds such nodes, together with the code that performs the
request in the host.

A request/response call has the same shape whatever the service is: build a
request, hand it to the host as an effect, and get back either a response or an
error. A model call, an HTTP fetch and sending a mail are all calls of this
kind.

The engine cannot read a service's own error type. What it acts on is a
`NodeFailure`, which holds a `FailureClass` and a reason for people to read. A
node's retry policy decides whether to try again by testing the class. A
_service_, in this module, is the pair of functions that turn one service's
errors into a class and a reason. It is all the module knows about the service,
so one `Service` value serves every call made to that service.

A call's life is spent in two places, and the module has one half for each.

  - **Performing** happens in the application's _interpreter_, the function
    that turns a scheduled effect into a `Task Never event` and so carries out
    the real work. `perform` runs the service's `Task` and turns its outcome into
    one of the application's events. An error is converted into a
    `NodeFailure` on the way, so the event carries a class and a reason rather
    than the service's error type.
  - **Awaiting** happens in the graph. `callNode` builds a _call node_, an
    ordinary node that emits the request as an effect when it is activated, and
    then reacts to the event that carries the outcome, failing if the outcome
    is a failure.

A call node has no retry policy, so a failed call is final unless one is added
with `Superstep.Node.withRetry`.

`NodeFailure` is opaque. An application that encodes its events, for example to
log them, encodes a `NodeFailure` through `Superstep.Node.failureClass` and
`Superstep.Node.failureReason`, and rebuilds it with `Superstep.Node.failure`.

@docs Service, failure, perform
@docs CallConfig, callNode

-}

import Superstep.Node as Node exposing (Node, NodeContext, NodeFailure, NodeReaction)
import Superstep.Task as Task
import Task exposing (Task)


{-| The two functions that turn a service's errors, of type `err`, into a
`NodeFailure`.

`classify` chooses the `FailureClass`, which is what a retry policy tests.
`describe` gives the reason, which is for people to read.

-}
type alias Service err =
    { classify : err -> Node.FailureClass
    , describe : err -> String
    }


{-| Returns `error` as a `NodeFailure`, with the class that `classify` gives it
and the reason that `describe` gives it.
-}
failure : Service err -> err -> NodeFailure
failure service error =
    Node.failure (service.classify error) (service.describe error)


{-| Returns a task that runs `task` and succeeds with an event built by
`toEvent`: `toEvent (Ok response)` for a response, and `toEvent (Err f)` for an
error, where `f` is the error converted by `failure`.

The returned task cannot fail, so it has the result type an interpreter must
have. It is not an interpreter itself: the interpreter picks the service call
to make from the scheduled effect, and uses this to perform it.

-}
perform : Service err -> (Result NodeFailure resp -> event) -> Task err resp -> Task Never event
perform service toEvent task =
    task
        |> Task.map (Ok >> toEvent)
        |> Task.onError (failure service >> Err >> toEvent >> Task.succeed)


{-| Everything a call node needs to know about the call it makes.

`request` builds the request from the node's context, and `toEffect` wraps it
in the application's effect type. `onResponse` gives the node's reaction to a
successful response.

`fromEvent` picks the outcome of a call out of the application's events, and
returns `Nothing` for an event that is not one. It should accept the events
that the `toEvent` given to `perform` builds. It is applied to every event the
node receives, routed events as well as effect results, and it cannot tell
which request an event answers. So an event that a route delivers to the node
is taken as the outcome if `fromEvent` accepts it.

-}
type alias CallConfig nodeId state update event effect req resp =
    { id : nodeId
    , request : NodeContext nodeId state -> req
    , toEffect : req -> effect
    , fromEvent : event -> Maybe (Result NodeFailure resp)
    , onResponse : resp -> NodeContext nodeId state -> NodeReaction nodeId update event effect
    }


{-| Builds a node that makes a call and reacts to its outcome.

When activated, the node emits `toEffect (request ctx)` and stays active. Each
event it receives after that is given to `fromEvent`. For a response, the
node's reaction is whatever `onResponse` returns. For a failure, the node fails
the activation with the `NodeFailure` the event carries. An event that
`fromEvent` rejects is ignored, and the node stays active.

The node completes only if `onResponse` returns a completing reaction, such as
one from `Superstep.Node.complete`. It has no retry policy, so
a failure is not retried unless one is added with `Superstep.Node.withRetry`.

-}
callNode : CallConfig nodeId state update event effect req resp -> Node nodeId state update event effect
callNode config =
    Task.node config.id
        (\ctx -> Task.await [] [ config.toEffect (config.request ctx) ])
        |> Task.withOnResult
            (\event ctx ->
                config.fromEvent event
                    |> Maybe.map
                        (\outcome ->
                            case outcome of
                                Ok response ->
                                    config.onResponse response ctx

                                Err nodeFailure ->
                                    Node.failWith nodeFailure
                        )
            )
        |> Task.build

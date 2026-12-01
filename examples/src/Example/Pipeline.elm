module Example.Pipeline exposing
    ( NodeId(..), State, Update(..), Event(..), Effect(..)
    , nodeKey, initialState, channels, definition, compiledGraph
    , stubInterpret, demo, DemoResult
    )

{-| An example of an ordinary workflow, with no AI in it, written as a graph and
run by the engine: a text document is parsed, checked and indexed, and then
stored.

    START → Receive → Parse → { Validate ∥ Index } → (join) Store → END

The graph is five nodes. `Receive` starts the run and does nothing else.
`Parse` asks for the document to be parsed into lines and waits for them.
`Validate` and `Index` both work from those lines, side by side. `Store` asks
for the lines to be stored and waits for the location they were stored at. Once
`Store` has completed nothing is left to run, and the execution is `Completed`.

Work outside the graph, parsing and storing here, is asked for as an _effect_:
a value of `Effect` that the engine hands to the host and that a node waits on.
The host performs it and feeds back the answer as an `Event`, which reaches the
node that asked. The engine knows nothing about documents; everything specific
to them is in the effects, the events and the node handlers.

The engine runs a graph in _supersteps_. In each one, every node scheduled to
run is run against the same _snapshot_, the state the previous superstep
committed, and their writes are combined and committed together afterwards.
`Validate` and `Index` are both scheduled by `Parse` completing, so they run in
one superstep, and neither sees what the other writes. Because one completion
scheduled the two of them, they form a _fan-out group_, and the join in front
of `Store` waits until both instances in that group have completed before it
schedules `Store`.

`Validate`'s verdict does not gate anything. `Store` does not read `valid`, so
a document that fails the check is stored all the same.

A parse can fail. `ParseFailed` fails `Parse` as a transient failure, and the
node is retried at once, asking for the parse again, up to three attempts in
all. If the third attempt fails too, the execution is `Failed`.

`demo` runs the whole pipeline with `stubInterpret` standing in for the host.

-}

import Superstep exposing (CompiledGraph)
import Superstep.Channel as Channel
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node
import Superstep.Runtime as Runtime exposing (Execution, ExecutionStatus(..), RuntimeInput(..), TraceEvent)
import Superstep.Task as Task


{-| The five steps of the pipeline, one node each.

`Receive` does no work of its own; it is where every run starts.

`Parse` and `Store` each ask for one effect and wait for its result.

`Validate` and `Index` compute from the parsed lines alone, and run in the same
superstep.

-}
type NodeId
    = Receive
    | Parse
    | Validate
    | Index
    | Store


{-| A document as it moves through the pipeline, from its raw text to the
location of its stored copy.

`parsed` is `Nothing` until `Parse` has completed, and `storedAt` until `Store`
has. `valid` is `Just True` when no parsed line is empty. `terms` is every word
of every parsed line in lower case, with repeats kept.

-}
type alias State =
    { raw : String
    , parsed : Maybe (List String)
    , valid : Maybe Bool
    , terms : List String
    , storedAt : Maybe String
    }


{-| A write to one field of `State`. Each constructor is a channel of its own,
named after the field it writes.

`AddTerms` adds its words after those already in `terms`. The other three
replace their field's value.

-}
type Update
    = SetParsed (List String)
    | SetValid Bool
    | AddTerms (List String)
    | SetStoredAt String


{-| The answer to one of the pipeline's effects, as the host feeds it back. The
graph has no routes, so an event reaches a node only as the result of an effect
that node asked for.

`ParseReturned` carries the document's lines.

`StoreReturned` carries the location the document was stored at.

`ParseFailed` carries the reason a parse failed. `Parse` treats it as a
transient failure, so the node is retried, up to three attempts in all. If the
third attempt fails too, the execution is `Failed`.

-}
type Event
    = ParseReturned (List String)
    | StoreReturned String
    | ParseFailed String


{-| Work outside the graph that a node asks the host to do.

`ParseDocument` carries the raw text, and `StoreDocument` the parsed lines.

-}
type Effect
    = ParseDocument String
    | StoreDocument (List String)


{-| Returns the name the engine keys its records of a node by, which is the
node's name in lower case.
-}
nodeKey : NodeId -> String
nodeKey id =
    case id of
        Receive ->
            "receive"

        Parse ->
            "parse"

        Validate ->
            "validate"

        Index ->
            "index"

        Store ->
            "store"


{-| Returns the state a run starts from: the document `raw`, and nothing yet
derived from it.
-}
initialState : String -> State
initialState raw =
    { raw = raw, parsed = Nothing, valid = Nothing, terms = [], storedAt = Nothing }


{-| The channel registry, which says how the writes of one superstep are merged
into the state.

The `terms` channel accepts any number of writes in one superstep, and joins
their words into one `AddTerms`, in the order the engine commits them. Every
other channel accepts one write per superstep. A second is a conflict, and the
engine returns an error instead of the next execution, rather than keep one
write and lose the other.

Only `Index` writes `terms`, so in this graph that channel also receives at
most one write per superstep.

-}
channels : Channel.Registry State Update
channels =
    Channel.custom
        { channelOf =
            \u ->
                case u of
                    SetParsed _ ->
                        "parsed"

                    SetValid _ ->
                        "valid"

                    AddTerms _ ->
                        "terms"

                    SetStoredAt _ ->
                        "storedAt"
        , combine =
            \channel head tail ->
                case channel of
                    "terms" ->
                        (head :: tail)
                            |> List.concatMap
                                (\u ->
                                    case u of
                                        AddTerms ts ->
                                            ts

                                        _ ->
                                            []
                                )
                            |> AddTerms
                            |> Ok

                    _ ->
                        Channel.requireExactlyOne channel head tail
        , apply =
            \u state ->
                Ok <|
                    case u of
                        SetParsed lines ->
                            { state | parsed = Just lines }

                        SetValid v ->
                            { state | valid = Just v }

                        AddTerms ts ->
                            { state | terms = state.terms ++ ts }

                        SetStoredAt at ->
                            { state | storedAt = Just at }
        }



-- NODES -----------------------------------------------------------------------


{-| The `Receive` node, which completes as soon as it is activated and writes
nothing. Its completion is what schedules `Parse`.
-}
receiveNode : Node.Node NodeId State Update Event Effect
receiveNode =
    Task.node Receive (\_ -> Node.complete []) |> Task.build


{-| The `Parse` node, which asks for the raw document to be parsed and completes
by writing the lines it is given back.

`ParseFailed` fails the instance as `Transient`. The node is then retried at
once, asking for the parse again, up to three attempts in all. Any other event
is ignored, and the instance goes on waiting.

-}
parseNode : Node.Node NodeId State Update Event Effect
parseNode =
    Task.node Parse
        (\ctx -> Task.await [] [ ParseDocument ctx.state.raw ])
        |> Task.withOnResult
            (\event _ ->
                case event of
                    ParseReturned lines ->
                        Just (Node.complete [ SetParsed lines ])

                    ParseFailed reason ->
                        Just (Node.failWith (Node.failure Node.Transient reason))

                    _ ->
                        Nothing
            )
        |> Task.withRetry (Node.retryTransient 3)
        |> Task.build


{-| The `Validate` node, which completes as soon as it is activated, writing
whether every parsed line has something in it. It writes `False` if `parsed` is
`Nothing`, and `True` for an empty list of lines.
-}
validateNode : Node.Node NodeId State Update Event Effect
validateNode =
    Task.node Validate
        (\ctx ->
            Node.complete
                [ SetValid (ctx.state.parsed |> Maybe.map (List.all (String.isEmpty >> not)) |> Maybe.withDefault False) ]
        )
        |> Task.build


{-| The `Index` node, which completes as soon as it is activated, adding the
words of every parsed line, in lower case, to `terms`.
-}
indexNode : Node.Node NodeId State Update Event Effect
indexNode =
    Task.node Index
        (\ctx ->
            Node.complete
                [ AddTerms
                    (ctx.state.parsed
                        |> Maybe.withDefault []
                        |> List.concatMap String.words
                        |> List.map String.toLower
                    )
                ]
        )
        |> Task.build


{-| The `Store` node, which asks for the parsed lines to be stored and completes
by writing the location it is given back. It stores the lines whatever `valid`
says.

It has the same retry policy as `Parse`, but no event makes it fail, so it is
never retried. Any event other than `StoreReturned` is ignored, and the
instance goes on waiting.

-}
storeNode : Node.Node NodeId State Update Event Effect
storeNode =
    Task.node Store
        (\ctx -> Task.await [] [ StoreDocument (ctx.state.parsed |> Maybe.withDefault []) ])
        |> Task.withOnResult
            (\event _ ->
                case event of
                    StoreReturned at ->
                        Just (Node.complete [ SetStoredAt at ])

                    _ ->
                        Nothing
            )
        |> Task.withRetry (Node.retryTransient 3)
        |> Task.build


{-| The pipeline as a graph definition, before it is compiled.

`Receive` is started unconditionally. The completion of `Parse` schedules both
`Validate` and `Index`, and the join schedules `Store` once both have completed.
`Store` ends its branch, so its completion schedules nothing.

-}
definition : Superstep.GraphDefinition NodeId State Update Event Effect
definition =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels channels
        |> Superstep.addNode Receive receiveNode
        |> Superstep.addNode Parse parseNode
        |> Superstep.addNode Validate validateNode
        |> Superstep.addNode Index indexNode
        |> Superstep.addNode Store storeNode
        |> Superstep.startAt Receive
        |> Superstep.connect Receive Parse
        |> Superstep.fork Parse [ Validate, Index ]
        |> Superstep.joinAll [ Validate, Index ] Store
        |> Superstep.endAt Store


{-| The pipeline compiled and ready to run, or the error findings that stop it
compiling. Warnings are discarded.
-}
compiledGraph : Result (List (Superstep.ValidationFinding NodeId)) (CompiledGraph NodeId State Update Event Effect)
compiledGraph =
    Superstep.compileOrError nodeKey definition


{-| Returns an answer to `effect` without doing any work outside the program, as
a stand-in for a host.

A parse answers with the document's lines, empty ones left out. A store answers
with the location `doc-store://documents/1`, whatever is stored. It never
answers `ParseFailed`, so a run it answers never retries `Parse`, and, with no
empty lines to find, `Validate` always writes `True`.

-}
stubInterpret : Effect -> Event
stubInterpret effect =
    case effect of
        ParseDocument raw ->
            ParseReturned (String.lines raw |> List.filter (String.isEmpty >> not))

        StoreDocument _ ->
            StoreReturned "doc-store://documents/1"


{-| What `demo` reports about a run once it stops waiting for effects: the state
and status it ended with, and everything the engine traced along the way.

`status` is whichever status other than `WaitingForEffects` the run reached,
which need not be a terminal one. `trace` holds the trace from starting the run
followed by the trace of each answer fed to it, in order.

-}
type alias DemoResult =
    { finalState : State
    , status : ExecutionStatus
    , trace : List (TraceEvent NodeId)
    }


{-| Runs the pipeline on the document `raw`, with `stubInterpret` answering each
effect, until the run stops waiting for effects, and returns how it ended.

The execution id is always `pipeline-demo`, so the same `raw` gives the same
result, trace included. The `Err` carries a message when the graph does not
compile, when the engine returns an error, when the run waits with no effect
pending, and once 100 answers have been fed, even if the last of them finished
the run.

-}
demo : String -> Result String DemoResult
demo raw =
    case compiledGraph of
        Err findings ->
            Err ("graph did not compile: " ++ String.join "; " (List.map .message findings))

        Ok graph ->
            case Runtime.start graph (ExecutionId "pipeline-demo") (initialState raw) of
                Err err ->
                    Err (Runtime.runtimeErrorToString err)

                Ok reduction ->
                    drive graph reduction.execution reduction.trace 100


{-| Returns how `exec` ends when its pending effects are answered by
`stubInterpret`, one per step, for as long as it is `WaitingForEffects`.

`traceAcc` is the trace so far, and the result's trace extends it. `fuel` is
how many more answers may be fed. Once it reaches zero the result is an `Err`,
whatever the status. Where several effects are pending, the first in the
engine's list is answered first.

-}
drive :
    CompiledGraph NodeId State Update Event Effect
    -> Execution NodeId State Event Effect
    -> List (TraceEvent NodeId)
    -> Int
    -> Result String DemoResult
drive graph exec traceAcc fuel =
    if fuel <= 0 then
        Err "out of fuel"

    else
        case Runtime.status exec of
            WaitingForEffects ->
                case Runtime.pendingEffects exec of
                    pending :: _ ->
                        case Runtime.reduce graph (ExternalResult { effectId = pending.effectId, event = stubInterpret pending.payload }) exec of
                            Err err ->
                                Err (Runtime.runtimeErrorToString err)

                            Ok r ->
                                drive graph r.execution (traceAcc ++ r.trace) (fuel - 1)

                    [] ->
                        Err "waiting with no pending effects"

            terminalOrOther ->
                Ok
                    { finalState = Runtime.currentState exec
                    , status = terminalOrOther
                    , trace = traceAcc
                    }

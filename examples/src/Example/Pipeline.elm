module Example.Pipeline exposing
    ( NodeId(..), State, Update(..), Event(..), Effect(..)
    , nodeKey, initialState, channels, definition, compiledGraph
    , stubInterpret, demo, DemoResult
    )

{-| The flagship example of the general compute graph: a document-processing
pipeline with **no LLM anywhere** — the decisive design test
(`graph-general.md` §14, §20).

    START → Receive → Parse → { Validate ∥ Index } → (join) Store → END

`Parse` and `Store` request external work (opaque effects an interpreter
performs); `Validate` and `Index` are pure computations running in the same
superstep against the same snapshot; the join gathers both before `Store`.
The graph runtime neither knows nor cares that this is document processing —
swap the effect type and this same topology is a compiler pipeline or an
order-processing service.

@docs NodeId, State, Update, Event, Effect
@docs nodeKey, initialState, channels, definition, compiledGraph
@docs stubInterpret, demo, DemoResult

-}

import Superstep exposing (CompiledGraph)
import Superstep.Channel as Channel
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node
import Superstep.Runtime as Runtime exposing (Execution, ExecutionStatus(..), RuntimeInput(..), TraceEvent)
import Superstep.Task as Task


{-| The nodes of the pipeline.
-}
type NodeId
    = Receive
    | Parse
    | Validate
    | Index
    | Store


{-| The shared, typed state threaded through the pipeline.
-}
type alias State =
    { raw : String
    , parsed : Maybe (List String)
    , valid : Maybe Bool
    , terms : List String
    , storedAt : Maybe String
    }


{-| A partial, typed update a node writes; channels combine them.
-}
type Update
    = SetParsed (List String)
    | SetValid Bool
    | AddTerms (List String)
    | SetStoredAt String


{-| An external result delivered back to a waiting node.
-}
type Event
    = ParseReturned (List String)
    | StoreReturned String
    | ParseFailed String


{-| A description of external work a node requests; the host interprets it.
-}
type Effect
    = ParseDocument String
    | StoreDocument (List String)


{-| The stable string key for a node id.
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


{-| The initial state for a raw input document.
-}
initialState : String -> State
initialState raw =
    { raw = raw, parsed = Nothing, valid = Nothing, terms = [], storedAt = Nothing }


{-| The channel registry: `terms` is an append channel (the parallel branches
may both write); everything else is a singleton.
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


receiveNode : Node.Node NodeId State Update Event Effect
receiveNode =
    -- Pure gatekeeper: nothing to do but hand over to Parse.
    Task.node Receive (\_ -> Node.complete []) |> Task.build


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


validateNode : Node.Node NodeId State Update Event Effect
validateNode =
    -- Pure: runs in the same superstep as Index, on the same snapshot.
    Task.node Validate
        (\ctx ->
            Node.complete
                [ SetValid (ctx.state.parsed |> Maybe.map (List.all (String.isEmpty >> not)) |> Maybe.withDefault False) ]
        )
        |> Task.build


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


{-| The pipeline as an inspectable `GraphDefinition`.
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


{-| The compiled, validated pipeline ready to execute.
-}
compiledGraph : Result (List (Superstep.ValidationFinding NodeId)) (CompiledGraph NodeId State Update Event Effect)
compiledGraph =
    Superstep.compileOrError nodeKey definition


{-| A pure, deterministic stand-in for the external effect interpreter.
-}
stubInterpret : Effect -> Event
stubInterpret effect =
    case effect of
        ParseDocument raw ->
            ParseReturned (String.lines raw |> List.filter (String.isEmpty >> not))

        StoreDocument _ ->
            StoreReturned "doc-store://documents/1"


{-| The outcome of running `demo`: the final state, terminal status and the
trace stream.
-}
type alias DemoResult =
    { finalState : State
    , status : ExecutionStatus
    , trace : List (TraceEvent NodeId)
    }


{-| Run the pipeline end to end with the stub interpreter.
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

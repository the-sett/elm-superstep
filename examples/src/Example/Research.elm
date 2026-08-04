module Example.Research exposing
    ( NodeId(..), Phase(..), State, Update(..), Event(..), Effect(..)
    , nodeKey, nodeIdFromKey, initialState, reducers, definition, compiledGraph
    , stubInterpret, drive, demo, DemoResult
    , codecs
    )

{-| The research-assistant workflow — the LLM application as **one branch of
the design space**, built entirely on the general graph's `Superstep.Task` layer
(`graph-general.md` §20; the workflow itself is the original design's §20
example).

    START → Plan → { SearchWeb ∥ SearchDocuments } → (join) Combine
          → Draft → Review → { revise ↺ Draft | Approval | Publish } → END

It exercises: waiting on effects, snapshot-isolated parallel branches, a
deterministic join barrier, a conditional revision loop, a human-in-the-loop
interrupt, engine-level retries (transport failures fold into `EffectFailed`
events), and durable state. A pure stub interpreter feeds canned results so
the whole thing runs deterministically end to end. The graph engine never
learns that any of these effects are LLM calls.

@docs NodeId, Phase, State, Update, Event, Effect
@docs nodeKey, nodeIdFromKey, initialState, reducers, definition, compiledGraph
@docs stubInterpret, drive, demo, DemoResult
@docs codecs

-}

import Superstep exposing (CompiledGraph)
import Superstep.Channel as Channel
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Node as Node
import Superstep.Persistence as Persistence
import Superstep.Runtime as Runtime exposing (Execution, ExecutionStatus(..), RuntimeInput(..), TraceEvent)
import Superstep.Task as Task
import Json.Decode as D
import Json.Encode as E



-- DOMAIN TYPES ----------------------------------------------------------------


{-| The nodes of the research workflow.
-}
type NodeId
    = Plan
    | SearchWeb
    | SearchDocuments
    | Combine
    | Draft
    | Review
    | Approval
    | Publish


{-| The workflow phase recorded in shared state, for progress reporting.
-}
type Phase
    = New
    | Planning
    | Drafting
    | Reviewing Int
    | AwaitingHuman
    | Publishing
    | Done
    | Rejected


{-| The shared, typed state threaded through the whole workflow.
-}
type alias State =
    { request : String
    , phase : Phase
    , plan : Maybe String
    , findings : List String
    , draft : Maybe String
    , review : Maybe Int
    , publication : Maybe String
    , drafts : Int
    , approved : Maybe Bool
    }


{-| A partial, typed update a node writes; the channel registry groups these.
-}
type Update
    = SetPhase Phase
    | SetPlan String
    | AddFindings (List String)
    | SetDraft String
    | SetReview Int
    | SetPublication String
    | BumpDraft
    | SetApproval Bool


{-| An external result delivered back to a waiting node. `EffectFailed` is
how an interpreter folds a transport failure (an HTTP error, an API outage)
into the event stream: the receiving node converts it into a node failure,
and its retry policy decides what happens next.
-}
type Event
    = PlanReturned String
    | WebSearchReturned (List String)
    | DocSearchReturned (List String)
    | DraftReturned String
    | ReviewReturned Int
    | PublishReturned String
    | EffectFailed Node.FailureClass String


{-| A description of external work a node requests; the host interprets it.
-}
type Effect
    = RequestPlan String
    | SearchWebFor String
    | SearchDocsFor String
    | RequestDraft
    | RequestReview String
    | PublishDraft String


{-| The stable string key for a node id.
-}
nodeKey : NodeId -> String
nodeKey id =
    case id of
        Plan ->
            "plan"

        SearchWeb ->
            "search-web"

        SearchDocuments ->
            "search-documents"

        Combine ->
            "combine"

        Draft ->
            "draft"

        Review ->
            "review"

        Approval ->
            "approval"

        Publish ->
            "publish"


{-| Recover a node id from its stable key (used when decoding persisted
state).
-}
nodeIdFromKey : String -> Maybe NodeId
nodeIdFromKey key =
    case key of
        "plan" ->
            Just Plan

        "search-web" ->
            Just SearchWeb

        "search-documents" ->
            Just SearchDocuments

        "combine" ->
            Just Combine

        "draft" ->
            Just Draft

        "review" ->
            Just Review

        "approval" ->
            Just Approval

        "publish" ->
            Just Publish

        _ ->
            Nothing


{-| The initial state for a given research request.
-}
initialState : String -> State
initialState request =
    { request = request
    , phase = New
    , plan = Nothing
    , findings = []
    , draft = Nothing
    , review = Nothing
    , publication = Nothing
    , drafts = 0
    , approved = Nothing
    }



-- CHANNELS --------------------------------------------------------------------


{-| The channel registry: `findings` is an append channel — parallel searches
union their results; every other channel is a singleton.
-}
reducers : Channel.Registry State Update
reducers =
    Channel.custom
        { channelOf = channelOf
        , combine = combine
        , apply = apply
        }


channelOf : Update -> Channel.ChannelId
channelOf update =
    case update of
        SetPhase _ ->
            "phase"

        SetPlan _ ->
            "plan"

        AddFindings _ ->
            "findings"

        SetDraft _ ->
            "draft"

        SetReview _ ->
            "review"

        SetPublication _ ->
            "publication"

        BumpDraft ->
            "drafts"

        SetApproval _ ->
            "approval"


combine : Channel.ChannelId -> Update -> List Update -> Result Channel.StateConflict Update
combine channel head tail =
    case channel of
        "findings" ->
            (head :: tail)
                |> List.concatMap findingsOf
                |> AddFindings
                |> Ok

        _ ->
            Channel.requireExactlyOne channel head tail


findingsOf : Update -> List String
findingsOf update =
    case update of
        AddFindings fs ->
            fs

        _ ->
            []


apply : Update -> State -> Result Channel.StateConflict State
apply update state =
    Ok <|
        case update of
            SetPhase phase ->
                { state | phase = phase }

            SetPlan plan ->
                { state | plan = Just plan }

            AddFindings fs ->
                { state | findings = state.findings ++ fs }

            SetDraft draft ->
                { state | draft = Just draft }

            SetReview score ->
                { state | review = Just score }

            SetPublication url ->
                { state | publication = Just url }

            BumpDraft ->
                { state | drafts = state.drafts + 1 }

            SetApproval decision ->
                { state | approved = Just decision }



-- NODES -----------------------------------------------------------------------


{-| Fold a transport failure (`EffectFailed`) into a node failure — letting
the node's retry policy drive re-attempts — and dispatch anything else to the
matcher (`Nothing` = ignore).
-}
onResultOr :
    (Event -> Maybe (Node.NodeReaction NodeId Update Event Effect))
    -> Event
    -> Node.NodeContext NodeId State
    -> Maybe (Node.NodeReaction NodeId Update Event Effect)
onResultOr match event _ =
    case event of
        EffectFailed class reason ->
            Just (Node.failWith (Node.failure class reason))

        _ ->
            match event


planNode : Node.Node NodeId State Update Event Effect
planNode =
    Task.node Plan
        (\ctx -> Task.await [ SetPhase Planning ] [ RequestPlan ctx.state.request ])
        |> Task.withOnResult
            (onResultOr
                (\event ->
                    case event of
                        PlanReturned plan ->
                            Just (Node.complete [ SetPlan plan ])

                        _ ->
                            Nothing
                )
            )
        |> Task.withRetry (Node.retryTransient 3)
        |> Task.build


searchWebNode : Node.Node NodeId State Update Event Effect
searchWebNode =
    Task.node SearchWeb
        (\ctx -> Task.await [] [ SearchWebFor (Maybe.withDefault "" ctx.state.plan) ])
        |> Task.withOnResult
            (onResultOr
                (\event ->
                    case event of
                        WebSearchReturned findings ->
                            Just (Node.complete [ AddFindings findings ])

                        _ ->
                            Nothing
                )
            )
        |> Task.withRetry (Node.retryTransient 3)
        |> Task.build


searchDocumentsNode : Node.Node NodeId State Update Event Effect
searchDocumentsNode =
    Task.node SearchDocuments
        (\ctx -> Task.await [] [ SearchDocsFor (Maybe.withDefault "" ctx.state.plan) ])
        |> Task.withOnResult
            (onResultOr
                (\event ->
                    case event of
                        DocSearchReturned findings ->
                            Just (Node.complete [ AddFindings findings ])

                        _ ->
                            Nothing
                )
            )
        |> Task.withRetry (Node.retryTransient 3)
        |> Task.build


combineNode : Node.Node NodeId State Update Event Effect
combineNode =
    -- A pure join point: it completes immediately once both searches have
    -- merged their findings into shared state.
    Task.node Combine (\_ -> Node.complete []) |> Task.build


draftNode : Node.Node NodeId State Update Event Effect
draftNode =
    Task.node Draft
        (\_ -> Task.await [ SetPhase Drafting ] [ RequestDraft ])
        |> Task.withOnResult
            (onResultOr
                (\event ->
                    case event of
                        DraftReturned draft ->
                            Just (Node.complete [ SetDraft draft, BumpDraft ])

                        _ ->
                            Nothing
                )
            )
        |> Task.withRetry (Node.retryTransient 3)
        |> Task.build


reviewNode : Node.Node NodeId State Update Event Effect
reviewNode =
    Task.node Review
        (\ctx -> Task.await [ SetPhase (Reviewing ctx.state.drafts) ] [ RequestReview (Maybe.withDefault "" ctx.state.draft) ])
        |> Task.withOnResult
            (onResultOr
                (\event ->
                    case event of
                        ReviewReturned score ->
                            Just (Node.complete [ SetReview score ])

                        _ ->
                            Nothing
                )
            )
        |> Task.withRetry (Node.retryTransient 3)
        |> Task.build


approvalNode : Node.Node NodeId State Update Event Effect
approvalNode =
    Task.approval Approval
        { kind = "approval"
        , payload = \ctx -> E.string (Maybe.withDefault "" ctx.state.draft)
        , resumableBy = Node.Role "reviewer"
        , updates = \_ -> [ SetPhase AwaitingHuman ]
        , onDecision =
            \value _ ->
                case D.decodeValue D.bool value of
                    Ok decision ->
                        Node.complete [ SetApproval decision ]

                    Err err ->
                        Node.failWith (Node.failure Node.Permanent (D.errorToString err))
        }


publishNode : Node.Node NodeId State Update Event Effect
publishNode =
    Task.node Publish
        (\ctx -> Task.await [ SetPhase Publishing ] [ PublishDraft (Maybe.withDefault "" ctx.state.draft) ])
        |> Task.withOnResult
            (onResultOr
                (\event ->
                    case event of
                        PublishReturned url ->
                            Just (Node.complete [ SetPublication url, SetPhase Done ])

                        _ ->
                            Nothing
                )
            )
        |> Task.withRetry (Node.retryTransient 3)
        |> Task.build



-- PREDICATES ------------------------------------------------------------------


needsRevision : State -> Bool
needsRevision state =
    case state.review of
        Just score ->
            score < 60 && state.drafts < 2

        Nothing ->
            False


needsApproval : State -> Bool
needsApproval state =
    case state.review of
        Just score ->
            score >= 60 && score < 85

        Nothing ->
            False


wasApproved : State -> Bool
wasApproved state =
    state.approved == Just True



-- GRAPH -----------------------------------------------------------------------


{-| The research workflow as an inspectable `GraphDefinition`.
-}
definition : Superstep.GraphDefinition NodeId State Update Event Effect
definition =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels reducers
        |> Superstep.addNode Plan planNode
        |> Superstep.addNode SearchWeb searchWebNode
        |> Superstep.addNode SearchDocuments searchDocumentsNode
        |> Superstep.addNode Combine combineNode
        |> Superstep.addNode Draft draftNode
        |> Superstep.addNode Review reviewNode
        |> Superstep.addNode Approval approvalNode
        |> Superstep.addNode Publish publishNode
        |> Superstep.startAt Plan
        |> Superstep.fork Plan [ SearchWeb, SearchDocuments ]
        |> Superstep.joinAll [ SearchWeb, SearchDocuments ] Combine
        |> Superstep.connect Combine Draft
        |> Superstep.connect Draft Review
        |> Superstep.branch Review
            [ Superstep.when needsRevision Draft
            , Superstep.when needsApproval Approval
            , Superstep.otherwise Publish
            ]
        |> Superstep.branch Approval
            [ Superstep.when wasApproved Publish
            , Superstep.endOtherwise
            ]
        |> Superstep.endAt Publish


{-| The compiled, validated workflow ready to execute.
-}
compiledGraph : Result (List (Superstep.ValidationFinding NodeId)) (CompiledGraph NodeId State Update Event Effect)
compiledGraph =
    Superstep.compileOrError nodeKey definition



-- STUB INTERPRETER + DRIVER ----------------------------------------------------


{-| A pure, deterministic stand-in for the external effect interpreter. A
real host would perform I/O and deliver results asynchronously; here every
effect resolves to a canned successful result.
-}
stubInterpret : Effect -> Event
stubInterpret effect =
    case effect of
        RequestPlan _ ->
            PlanReturned "1. gather sources  2. draft  3. review"

        SearchWebFor _ ->
            WebSearchReturned [ "web: finding A", "web: finding B" ]

        SearchDocsFor _ ->
            DocSearchReturned [ "docs: finding C" ]

        RequestDraft ->
            DraftReturned "A first draft synthesising the findings."

        RequestReview _ ->
            ReviewReturned 70

        PublishDraft _ ->
            PublishReturned "https://example.test/publications/1"


{-| Drive an execution to a terminal state by resolving every requested
effect via `stubInterpret` and approving every interrupt. Returns the final
execution and the accumulated trace stream. `fuel` bounds the loop.
-}
drive :
    CompiledGraph NodeId State Update Event Effect
    -> Execution NodeId State Event Effect
    -> List (TraceEvent NodeId)
    -> Int
    -> Result Runtime.RuntimeError ( Execution NodeId State Event Effect, List (TraceEvent NodeId) )
drive graph exec trace fuel =
    if fuel <= 0 then
        Ok ( exec, trace )

    else
        case Runtime.status exec of
            WaitingForEffects ->
                case Runtime.pendingEffects exec of
                    pending :: _ ->
                        Runtime.reduce graph
                            (ExternalResult { effectId = pending.effectId, event = stubInterpret pending.payload })
                            exec
                            |> Result.andThen (\r -> drive graph r.execution (trace ++ r.trace) (fuel - 1))

                    [] ->
                        Ok ( exec, trace )

            Interrupted ->
                case Runtime.activeInterrupts exec of
                    istate :: _ ->
                        Runtime.reduce graph
                            (ResumeInterrupt istate.interruptId (E.bool True))
                            exec
                            |> Result.andThen (\r -> drive graph r.execution (trace ++ r.trace) (fuel - 1))

                    [] ->
                        Ok ( exec, trace )

            _ ->
                -- Quiescent or terminal: nothing to feed.
                Ok ( exec, trace )


{-| The outcome of running `demo`: the final state, terminal status and the
trace stream.
-}
type alias DemoResult =
    { finalState : State
    , status : ExecutionStatus
    , trace : List (TraceEvent NodeId)
    }


{-| Run the whole workflow end to end from a fresh execution.
-}
demo : Result String DemoResult
demo =
    case compiledGraph of
        Err findings ->
            Err ("graph did not compile: " ++ String.join "; " (List.map .message findings))

        Ok graph ->
            case Runtime.start graph (ExecutionId "research-demo") (initialState "Write a short report on X") of
                Err err ->
                    Err (Runtime.runtimeErrorToString err)

                Ok reduction ->
                    case drive graph reduction.execution reduction.trace 500 of
                        Err err ->
                            Err (Runtime.runtimeErrorToString err)

                        Ok ( exec, trace ) ->
                            Ok
                                { finalState = Runtime.currentState exec
                                , status = Runtime.status exec
                                , trace = trace
                                }



-- CODECS (for durable persistence) ---------------------------------------------


{-| The JSON codecs for this example's node ids, state, events and effects,
used for durable persistence (events appear in the execution's queue and in
persisted input logs).
-}
codecs : Persistence.Codecs NodeId State Event Effect
codecs =
    { nodeId =
        { encode = \id -> E.string (nodeKey id)
        , decode =
            D.string
                |> D.andThen
                    (\s ->
                        case nodeIdFromKey s of
                            Just id ->
                                D.succeed id

                            Nothing ->
                                D.fail ("unknown node key: " ++ s)
                    )
        }
    , state =
        { encode = encodeState
        , decode = stateDecoder
        }
    , event =
        { encode = encodeEvent
        , decode = eventCodecDecoder
        }
    , effect =
        { encode = encodeEffect
        , decode = effectDecoder
        }
    }


encodeState : State -> E.Value
encodeState state =
    E.object
        [ ( "request", E.string state.request )
        , ( "phase", encodePhase state.phase )
        , ( "plan", maybe E.string state.plan )
        , ( "findings", E.list E.string state.findings )
        , ( "draft", maybe E.string state.draft )
        , ( "review", maybe E.int state.review )
        , ( "publication", maybe E.string state.publication )
        , ( "drafts", E.int state.drafts )
        , ( "approved", maybe E.bool state.approved )
        ]


stateDecoder : D.Decoder State
stateDecoder =
    D.map8
        (\request phase plan findings draft review publication drafts approved ->
            { request = request
            , phase = phase
            , plan = plan
            , findings = findings
            , draft = draft
            , review = review
            , publication = publication
            , drafts = drafts
            , approved = approved
            }
        )
        (D.field "request" D.string)
        (D.field "phase" phaseDecoder)
        (D.field "plan" (D.nullable D.string))
        (D.field "findings" (D.list D.string))
        (D.field "draft" (D.nullable D.string))
        (D.field "review" (D.nullable D.int))
        (D.field "publication" (D.nullable D.string))
        (D.field "drafts" D.int)
        |> andMapD (D.field "approved" (D.nullable D.bool))


encodePhase : Phase -> E.Value
encodePhase phase =
    case phase of
        New ->
            E.object [ ( "tag", E.string "new" ) ]

        Planning ->
            E.object [ ( "tag", E.string "planning" ) ]

        Drafting ->
            E.object [ ( "tag", E.string "drafting" ) ]

        Reviewing round ->
            E.object [ ( "tag", E.string "reviewing" ), ( "round", E.int round ) ]

        AwaitingHuman ->
            E.object [ ( "tag", E.string "awaitingHuman" ) ]

        Publishing ->
            E.object [ ( "tag", E.string "publishing" ) ]

        Done ->
            E.object [ ( "tag", E.string "done" ) ]

        Rejected ->
            E.object [ ( "tag", E.string "rejected" ) ]


phaseDecoder : D.Decoder Phase
phaseDecoder =
    D.field "tag" D.string
        |> D.andThen
            (\tag ->
                case tag of
                    "new" ->
                        D.succeed New

                    "planning" ->
                        D.succeed Planning

                    "drafting" ->
                        D.succeed Drafting

                    "reviewing" ->
                        D.map Reviewing (D.field "round" D.int)

                    "awaitingHuman" ->
                        D.succeed AwaitingHuman

                    "publishing" ->
                        D.succeed Publishing

                    "done" ->
                        D.succeed Done

                    "rejected" ->
                        D.succeed Rejected

                    other ->
                        D.fail ("unknown phase: " ++ other)
            )


encodeEvent : Event -> E.Value
encodeEvent event =
    case event of
        PlanReturned plan ->
            E.object [ ( "tag", E.string "planReturned" ), ( "plan", E.string plan ) ]

        WebSearchReturned findings ->
            E.object [ ( "tag", E.string "webSearchReturned" ), ( "findings", E.list E.string findings ) ]

        DocSearchReturned findings ->
            E.object [ ( "tag", E.string "docSearchReturned" ), ( "findings", E.list E.string findings ) ]

        DraftReturned draft ->
            E.object [ ( "tag", E.string "draftReturned" ), ( "draft", E.string draft ) ]

        ReviewReturned score ->
            E.object [ ( "tag", E.string "reviewReturned" ), ( "score", E.int score ) ]

        PublishReturned url ->
            E.object [ ( "tag", E.string "publishReturned" ), ( "url", E.string url ) ]

        EffectFailed class reason ->
            E.object
                [ ( "tag", E.string "effectFailed" )
                , ( "class", E.string (failureClassKey class) )
                , ( "reason", E.string reason )
                ]


eventCodecDecoder : D.Decoder Event
eventCodecDecoder =
    D.field "tag" D.string
        |> D.andThen
            (\tag ->
                case tag of
                    "planReturned" ->
                        D.map PlanReturned (D.field "plan" D.string)

                    "webSearchReturned" ->
                        D.map WebSearchReturned (D.field "findings" (D.list D.string))

                    "docSearchReturned" ->
                        D.map DocSearchReturned (D.field "findings" (D.list D.string))

                    "draftReturned" ->
                        D.map DraftReturned (D.field "draft" D.string)

                    "reviewReturned" ->
                        D.map ReviewReturned (D.field "score" D.int)

                    "publishReturned" ->
                        D.map PublishReturned (D.field "url" D.string)

                    "effectFailed" ->
                        D.map2 EffectFailed
                            (D.field "class" failureClassDecoder)
                            (D.field "reason" D.string)

                    other ->
                        D.fail ("unknown event: " ++ other)
            )


failureClassKey : Node.FailureClass -> String
failureClassKey class =
    case class of
        Node.Transient ->
            "transient"

        Node.Permanent ->
            "permanent"

        Node.Timeout ->
            "timeout"

        Node.RateLimited ->
            "rateLimited"

        Node.CancelledFailure ->
            "cancelled"


failureClassDecoder : D.Decoder Node.FailureClass
failureClassDecoder =
    D.string
        |> D.andThen
            (\s ->
                case s of
                    "transient" ->
                        D.succeed Node.Transient

                    "permanent" ->
                        D.succeed Node.Permanent

                    "timeout" ->
                        D.succeed Node.Timeout

                    "rateLimited" ->
                        D.succeed Node.RateLimited

                    "cancelled" ->
                        D.succeed Node.CancelledFailure

                    other ->
                        D.fail ("unknown failure class: " ++ other)
            )


encodeEffect : Effect -> E.Value
encodeEffect effect =
    case effect of
        RequestPlan request ->
            E.object [ ( "tag", E.string "requestPlan" ), ( "request", E.string request ) ]

        SearchWebFor plan ->
            E.object [ ( "tag", E.string "searchWeb" ), ( "plan", E.string plan ) ]

        SearchDocsFor plan ->
            E.object [ ( "tag", E.string "searchDocs" ), ( "plan", E.string plan ) ]

        RequestDraft ->
            E.object [ ( "tag", E.string "requestDraft" ) ]

        RequestReview draft ->
            E.object [ ( "tag", E.string "requestReview" ), ( "draft", E.string draft ) ]

        PublishDraft draft ->
            E.object [ ( "tag", E.string "publishDraft" ), ( "draft", E.string draft ) ]


effectDecoder : D.Decoder Effect
effectDecoder =
    D.field "tag" D.string
        |> D.andThen
            (\tag ->
                case tag of
                    "requestPlan" ->
                        D.map RequestPlan (D.field "request" D.string)

                    "searchWeb" ->
                        D.map SearchWebFor (D.field "plan" D.string)

                    "searchDocs" ->
                        D.map SearchDocsFor (D.field "plan" D.string)

                    "requestDraft" ->
                        D.succeed RequestDraft

                    "requestReview" ->
                        D.map RequestReview (D.field "draft" D.string)

                    "publishDraft" ->
                        D.map PublishDraft (D.field "draft" D.string)

                    other ->
                        D.fail ("unknown effect: " ++ other)
            )


maybe : (a -> E.Value) -> Maybe a -> E.Value
maybe enc m =
    case m of
        Just x ->
            enc x

        Nothing ->
            E.null


andMapD : D.Decoder a -> D.Decoder (a -> b) -> D.Decoder b
andMapD =
    D.map2 (\a f -> f a)

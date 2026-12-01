module Example.Research exposing
    ( NodeId(..), Phase(..), State, Update(..), Event(..), Effect(..)
    , nodeKey, nodeIdFromKey, initialState, reducers, definition, compiledGraph
    , stubInterpret, drive, demo, DemoResult
    , codecs
    )

{-| A research assistant written as a Superstep graph, complete enough to be
run, persisted and inspected, and small enough to be run deterministically
without any real external service.

The workflow takes a research request, plans it, searches two sources at once,
writes a draft from what it found, and has the draft reviewed. A poor review of
the first draft sends it back for a second, a middling review asks a person to
approve the draft, and anything else publishes it.

    Plan → SearchWeb and SearchDocuments, in parallel
         → Combine, once both searches have completed
         → Draft → Review
    Review → Draft, Approval or Publish
    Approval → Publish, or the end of the run

The engine runs a graph of nodes, and each node here is a handler for the
events one instance of it receives. The graph is built from a few ideas.

An _effect_ is a value describing external work, such as a search, that a node
asks the host to carry out. The engine does not interpret it. The host hands
back an `Event` as the effect's result, and that result is delivered to the
node that asked. Every node here except `Combine` and `Approval` asks for one
effect when it starts and completes when the matching result arrives.

State is held in one `State` record and written only through `Update` values.
Each update belongs to a _channel_, and the updates made to one channel within
one commit are combined before they are applied. The two searches both write
findings, so that channel appends. Every other channel accepts one write per
commit, and a second is reported as a conflict rather than silently lost.

A _join_ schedules a node once all of its sources have completed. `Combine` is
scheduled by a join over the two searches, so drafting starts only once both
sets of findings are in state.

An _interrupt_ suspends a node until someone outside the run resumes it with a
value. `Approval` suspends on one, carrying the draft, and reads the value it
is resumed with as a yes or no.

Where the run goes after `Review` and `Approval` is decided by predicates over
the committed state, not by the nodes themselves. The `Phase` in state records
how far the run has got, and nothing in the graph reads it.

Every node that asks for an effect turns an `EffectFailed` result into a node
failure, and is allowed up to three attempts when that failure is classed as
transient, a timeout or rate limiting. The stand-in host here, `stubInterpret`,
answers every effect successfully, so no run driven by it fails an effect or
retries a node.

The rest of the module is the machinery to run the workflow without a real
host (`stubInterpret`, `drive` and `demo`) and the JSON codecs that
`Superstep.Persistence` needs to save and restore an execution of it
(`codecs`).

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


{-| The steps of the research workflow, one for each node in the graph.

`Combine` asks for no effect. It is the point where the two searches meet, and
it completes as soon as it is activated.

`Approval` asks for no effect either. It waits on a person's decision.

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


{-| How far a run has got, as recorded in its state for anyone watching it.
Nothing in the graph reads it; routing depends on the review score, the number
of drafts and the approval decision instead.

A run is `New` until `Plan` starts. Each of `Planning`, `Drafting`, `Reviewing`,
`AwaitingHuman` and `Publishing` is written when the node of that step starts.

`Reviewing` carries the number of drafts written so far, which is the review
round, counting from 1.

`AwaitingHuman` stays in place if the approver declines, because a declined
draft ends the run without writing any other phase.

`Done` is written when `Publish` completes.

`Rejected` has a codec but is never written by this workflow.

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


{-| Everything one run of the workflow knows, from the request it was given to
the address of the publication it produced.

Each `Maybe` field is `Nothing` until the step that fills it has completed.
`findings` gathers the findings of both searches, in the order they were
committed. After a revision, `draft` and `review` hold only the latest draft and
its score.

-}
type alias State =
    { request : String
    , phase : Phase
    , plan : Maybe String
    , findings : List String
    , draft : Maybe String
    , review : Maybe Int
    , publication : Maybe String -- the address the draft was published at
    , drafts : Int -- how many drafts have been written
    , approved : Maybe Bool
    }


{-| A single write to one part of `State`, which is the only way a node changes
it. Each constructor writes one field and has a channel of its own.

`AddFindings` appends to `findings` rather than replacing them.

`BumpDraft` adds one to the count of drafts written.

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


{-| The result of an effect, as the host hands it back to the node that asked
for it. Each constructor but the last answers one kind of `Effect`.

`ReviewReturned` carries the review's score. A first draft scoring below 60 is
sent back for revision, a draft scoring 60 to 84 goes to a person for approval,
and any other draft is published.

`PublishReturned` carries the address the draft was published at.

`EffectFailed` is how a host reports that an effect could not be carried out,
whichever effect it was. The node that receives it fails with the given class
and reason, and its retry policy decides whether it runs again.

-}
type Event
    = PlanReturned String
    | WebSearchReturned (List String)
    | DocSearchReturned (List String)
    | DraftReturned String
    | ReviewReturned Int
    | PublishReturned String
    | EffectFailed Node.FailureClass String


{-| A piece of external work a node asks the host to carry out.

`RequestPlan` carries the research request. `SearchWebFor` and `SearchDocsFor`
carry the plan, and `RequestReview` and `PublishDraft` carry the draft.

`RequestDraft` carries nothing, so the findings the draft is to be written from
are not part of the request.

-}
type Effect
    = RequestPlan String
    | SearchWebFor String
    | SearchDocsFor String
    | RequestDraft
    | RequestReview String
    | PublishDraft String


{-| Returns the node key for a node id: the string the engine keys its records
by and the persistence codecs write. `nodeIdFromKey` is its inverse.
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


{-| Returns the node id whose `nodeKey` is `key`, or `Nothing` if no node has
that key.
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


{-| Returns the state a run starts from for `request`: phase `New`, no drafts,
and every other field empty.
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


{-| The channel registry for `State`: the rules for how updates are grouped,
combined and applied.

`findings` is the only channel that accepts several writes in one commit. They
are concatenated in the order the engine commits them, and the result is
appended to what is already there, so findings accumulate and duplicates are
kept. Every other channel accepts one write per commit and reports a second as
a conflict, which stops the commit.

-}
reducers : Channel.Registry State Update
reducers =
    Channel.custom
        { channelOf = channelOf
        , combine = combine
        , apply = apply
        }


{-| Returns the channel an update writes to.
-}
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


{-| Combines every update written to `channel` in one commit into a single
update. `findings` updates are concatenated into one `AddFindings`; on any other
channel, more than one update is a conflict.
-}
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


{-| Returns the findings an `AddFindings` update carries, or none for any other
update.
-}
findingsOf : Update -> List String
findingsOf update =
    case update of
        AddFindings fs ->
            fs

        _ ->
            []


{-| Returns `state` with one combined update written into it. It never reports a
conflict.
-}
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


{-| Returns a result callback for a task node that fails the node on
`EffectFailed`, with that event's class and reason, and hands every other event
to `match`.

A failure is judged by the node's retry policy. `match` returns `Nothing` for an
event the node has no use for, which leaves the instance waiting.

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


{-| The `Plan` node. It asks for a plan for the request and completes by writing
the plan it is given.
-}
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


{-| The `SearchWeb` node. It asks for a web search for the plan and completes
by adding the findings it is given.
-}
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


{-| The `SearchDocuments` node. It asks for a document search for the plan and
completes by adding the findings it is given.
-}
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


{-| The `Combine` node, which completes as soon as it is activated and writes
nothing. The join activates it once both searches have completed, so its
completion is the point from which drafting follows.
-}
combineNode : Node.Node NodeId State Update Event Effect
combineNode =
    Task.node Combine (\_ -> Node.complete []) |> Task.build


{-| The `Draft` node. It asks for a draft and completes by writing the draft it
is given and counting it.
-}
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


{-| The `Review` node. It asks for a review of the latest draft and completes by
writing the score it is given.
-}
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


{-| The `Approval` node. It suspends on an interrupt of kind `"approval"` that
carries the draft as a JSON string and is meant for a reviewer, and completes
by recording the decision it is resumed with.

The decision must be a JSON boolean. Any other value fails the node
permanently, and so fails the run, because this node is never retried.

-}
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


{-| The `Publish` node. It asks for the draft to be published and completes by
writing the address it is given and the phase `Done`.
-}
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


{-| Tells whether the latest draft goes back to be written again: its score is
below 60 and fewer than two drafts have been written. A low score on the
second draft does not send it back.
-}
needsRevision : State -> Bool
needsRevision state =
    case state.review of
        Just score ->
            score < 60 && state.drafts < 2

        Nothing ->
            False


{-| Tells whether the latest draft needs a person's approval, which it does when
its score is from 60 to 84.
-}
needsApproval : State -> Bool
needsApproval state =
    case state.review of
        Just score ->
            score >= 60 && score < 85

        Nothing ->
            False


{-| Tells whether the person asked has approved the draft.
-}
wasApproved : State -> Bool
wasApproved state =
    state.approved == Just True



-- GRAPH -----------------------------------------------------------------------


{-| The research workflow as a graph definition, before it is checked and
compiled.

`Plan` starts every run and fans out to the two searches. A join over the
searches schedules `Combine`, which leads to `Draft` and then `Review`.

After `Review`, the first of these that holds decides what comes next. A draft
that needs revision goes back to `Draft`. One that needs approval goes to
`Approval`. Any other goes to `Publish`, so a second draft that scores below 60
is published without approval.

After `Approval`, an approved draft goes to `Publish`, and a declined one ends
the run there. `Publish` is an end of the graph.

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


{-| The workflow compiled with `nodeKey`, ready to run, or the error findings
that stopped it compiling. Warnings are discarded.
-}
compiledGraph : Result (List (Superstep.ValidationFinding NodeId)) (CompiledGraph NodeId State Update Event Effect)
compiledGraph =
    Superstep.compileOrError nodeKey definition



-- STUB INTERPRETER + DRIVER ----------------------------------------------------


{-| Returns a fixed, successful result for an effect, in place of a host that
would carry the work out.

The review score is always 70, so a run driven by these results goes from
`Review` to `Approval` and never revises a draft. No effect ever fails.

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


{-| Runs `exec` forward by answering what it waits on, and returns the execution
it stops at with `trace` extended by every trace event produced along the way.

Each step feeds the execution one input. While it is waiting for effects, the
input is the `stubInterpret` result for one pending effect. While it is
interrupted, the input resumes one interrupt with `true`, which approves it.
At most `fuel` inputs are fed.

It stops, returning `Ok`, at any status other than those two, which includes
`Listening` as well as the terminal ones, and also when `fuel` runs out, so an
`Ok` result is not necessarily finished. It returns the first `RuntimeError`
that `reduce` reports.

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
                Ok ( exec, trace )


{-| The outcome of `demo`: the state and status the run stopped at, and every
trace event it produced from the start.
-}
type alias DemoResult =
    { finalState : State
    , status : ExecutionStatus
    , trace : List (TraceEvent NodeId)
    }


{-| The outcome of running the workflow from its start for a fixed request,
using `drive` with enough fuel for 500 inputs.

It is an `Err` with a message if the graph does not compile, or if
`Runtime.start` or any later input is rejected by the engine. Because every
effect succeeds with a review score of 70 and the approval is granted, the run
goes through `Approval` to `Publish` without revising or retrying anything.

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


{-| The JSON codecs `Superstep.Persistence` needs to encode and decode an
execution of this workflow and the inputs fed to it. A node id is written as its
`nodeKey`, and an unknown key fails to decode.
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


{-| Encodes a state as a JSON object with one field per record field, and
`null` for `Nothing`.
-}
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


{-| A decoder for a state as `encodeState` writes it.
-}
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


{-| Encodes a phase as an object whose `tag` names the constructor, with the
round of `Reviewing` in a `round` field.
-}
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


{-| A decoder for a phase as `encodePhase` writes it. An unknown tag fails.
-}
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


{-| Encodes an event as an object whose `tag` names the constructor, with its
payload in named fields.
-}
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


{-| A decoder for an event as `encodeEvent` writes it. An unknown tag fails.
-}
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


{-| Returns the string a failure class is written as in JSON.
-}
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


{-| A decoder for a failure class as `failureClassKey` writes it. An unknown
string fails.
-}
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


{-| Encodes an effect as an object whose `tag` names the constructor, with its
payload in named fields.
-}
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


{-| A decoder for an effect as `encodeEffect` writes it. An unknown tag fails.
-}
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


{-| Encodes a `Maybe` with `enc`, writing `Nothing` as `null`.
-}
maybe : (a -> E.Value) -> Maybe a -> E.Value
maybe enc m =
    case m of
        Just x ->
            enc x

        Nothing ->
            E.null


{-| Produces a decoder that applies the function decoded by the second decoder
to the value decoded by the first. It adds a ninth field to `D.map8`, which is
as many as `Json.Decode` maps directly.
-}
andMapD : D.Decoder a -> D.Decoder (a -> b) -> D.Decoder b
andMapD =
    D.map2 (\a f -> f a)

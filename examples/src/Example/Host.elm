module Example.Host exposing (main, eventDecoder)

{-| A real-I/O host for the §20 research workflow, built on the library's
effectful layers.

  - `Superstep.Driver` owns the reduce → dispatch → correlate loop and times
    retry backoff; this module supplies only an interpreter and a view.
  - The interpreter holds a sealed `Superstep.Llm.Api.ChatModel` — it has no
    idea which provider is behind it. A dropdown offers one model per
    emulated wire-format family (`mock-llm-server.py` speaks all of them),
    each constructed with the *real* provider constructor from
    `Superstep.Llm.Providers`, pointed at the emulation endpoint via its
    base-URL override. Same workflow, seven wire protocols.
  - Call failures are folded into the domain event stream (`EffectFailed`,
    classified by `Superstep.Llm.Types.classify`) — the engine's own
    `RetryPolicy` machinery drives re-attempts through the checkpointed
    path, with no failure bookkeeping in this module.
  - The bespoke `PublishDraft` effect keeps a hand-written HTTP call (the
    `/interpret` wire format), showing how one interpreter mixes
    library-interpreted and application-interpreted effects.

Run `./host.sh` and browse <http://localhost:8080>. `FAIL_FIRST=1 ./host.sh`
makes the mock endpoint fail the first delivery of every effect, exercising
the automatic retry path end to end.

@docs main, eventDecoder

-}

import Browser
import Example.Research as Research exposing (Effect(..), Event(..), NodeId, Phase(..), State, Update)
import Html exposing (Html, button, div, h1, h2, input, li, option, p, pre, select, strong, text, ul)
import Html.Attributes as Attr
import Html.Events as Events
import Http
import Json.Decode as D
import Json.Encode as E
import Superstep.Driver as Driver
import Superstep exposing (CompiledGraph)
import Superstep.Id as Id exposing (ExecutionId(..), InterruptId)
import Superstep.Llm.Api as Api exposing (ChatModel)
import Superstep.Llm.Mock as Mock
import Superstep.Llm.Providers as Providers
import Superstep.Llm.Types as Types
import Superstep.Node as Node
import Superstep.Runtime as Runtime
    exposing
        ( Execution
        , ExecutionStatus(..)
        , InterruptState
        , ScheduledEffect
        )
import Superstep.Trace as Trace
import Task exposing (Task)


{-| Where the mock server lives. All dropdown providers point at it.
-}
mockServer : String
mockServer =
    "http://localhost:9000"


{-| One selectable model per emulated wire-format family. Every entry uses
the real provider constructor with a base-URL override at the emulation
endpoint and a placeholder credential — the *codec* is the thing under test.
-}
providerChoices : List ( String, ChatModel )
providerChoices =
    [ ( "mock"
      , Mock.chatModel { baseUrl = mockServer, apiKey = Nothing, model = "mock-llm-1" }
      )
    , ( "openai"
      , Providers.openAi
            { apiKey = "test-key", model = "gpt-test", baseUrl = Just (mockServer ++ "/openai/v1") }
      )
    , ( "anthropic"
      , Providers.anthropic
            { apiKey = "test-key", model = "claude-test", baseUrl = Just (mockServer ++ "/anthropic") }
      )
    , ( "google_genai"
      , Providers.googleGenAi
            { apiKey = "test-key", model = "gemini-test", baseUrl = Just (mockServer ++ "/gemini") }
      )
    , ( "bedrock_converse"
      , Providers.bedrockConverse
            { gatewayUrl = mockServer ++ "/bedrock", model = "test.converse-model" }
      )
    , ( "cohere"
      , Providers.cohere
            { apiKey = "test-key", model = "command-test", baseUrl = Just (mockServer ++ "/cohere") }
      )
    , ( "ibm"
      , Providers.ibm
            { baseUrl = mockServer ++ "/watsonx"
            , accessToken = "test-token"
            , projectId = "test-project"
            , model = "granite-test"
            , version = Nothing
            }
      )
    ]


{-| Wire the research workflow to the mock LLM endpoint as a `Browser.element`.
-}
main : Program () Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }



-- MODEL ----------------------------------------------------------------------


type alias Model =
    { request : String
    , providerKey : String
    , driver : Maybe (Driver.Driver NodeId State Event Effect)
    , notice : Maybe String
    }


init : () -> ( Model, Cmd Msg )
init _ =
    ( { request = "Write a short report on pure graph runtimes"
      , providerKey = "mock"
      , driver = Nothing
      , notice = Nothing
      }
    , Cmd.none
    )


{-| The sealed model behind the current dropdown selection.
-}
selectedChatModel : Model -> ChatModel
selectedChatModel model =
    providerChoices
        |> List.filter (\( key, _ ) -> key == model.providerKey)
        |> List.head
        |> Maybe.map Tuple.second
        |> Maybe.withDefault
            (Mock.chatModel { baseUrl = mockServer, apiKey = Nothing, model = "mock-llm-1" })



-- UPDATE ---------------------------------------------------------------------


type Msg
    = RequestEdited String
    | ProviderChosen String
    | StartClicked
    | GotDriverMsg (Driver.Msg Event)
    | ApprovalClicked InterruptId Bool


config : ChatModel -> CompiledGraph NodeId State Update Event Effect -> Driver.Config NodeId State Update Event Effect Msg
config chatModel graph =
    { graph = graph
    , interpret = interpret chatModel
    , toMsg = GotDriverMsg
    }


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        RequestEdited request ->
            ( { model | request = request }, Cmd.none )

        ProviderChosen key ->
            ( { model | providerKey = key }, Cmd.none )

        StartClicked ->
            startRun model

        GotDriverMsg driverMsg ->
            withDriver model (\cfg driver -> Driver.update cfg driverMsg driver)

        ApprovalClicked interruptId decision ->
            withDriver model
                (\cfg driver -> Driver.resume cfg interruptId (E.bool decision) driver)


startRun : Model -> ( Model, Cmd Msg )
startRun model =
    case Research.compiledGraph of
        Err findings ->
            ( { model
                | notice =
                    Just ("graph did not compile: " ++ String.join "; " (List.map .message findings))
              }
            , Cmd.none
            )

        Ok graph ->
            let
                cfg =
                    config (selectedChatModel model) graph

                -- Per-provider execution ids keep runs (and the mock server's
                -- per-execution draft counters) independent across the matrix.
                executionId =
                    ExecutionId ("host-demo-" ++ model.providerKey)
            in
            case Driver.start cfg executionId (Research.initialState model.request) of
                Err err ->
                    ( { model | notice = Just (Runtime.runtimeErrorToString err) }, Cmd.none )

                Ok ( driver, cmd ) ->
                    ( { model | driver = Just driver, notice = Nothing }, cmd )


withDriver :
    Model
    ->
        (Driver.Config NodeId State Update Event Effect Msg
         -> Driver.Driver NodeId State Event Effect
         -> ( Driver.Driver NodeId State Event Effect, Cmd Msg )
        )
    -> ( Model, Cmd Msg )
withDriver model step =
    case ( Research.compiledGraph, model.driver ) of
        ( Ok graph, Just driver ) ->
            step (config (selectedChatModel model) graph) driver
                |> Tuple.mapFirst (\next -> { model | driver = Just next })

        _ ->
            ( model, Cmd.none )



-- THE EFFECT INTERPRETER -----------------------------------------------------


{-| Interpret one scheduled effect as real I/O against whichever provider is
sealed inside the `ChatModel`. All failures are folded into `EffectFailed`,
so they re-enter the engine as classified domain events.
-}
interpret : ChatModel -> ScheduledEffect NodeId Effect -> Task Never Event
interpret chatModel scheduled =
    case scheduled.effect of
        RequestPlan request ->
            chat chatModel scheduled plannerPrompt request (PlanReturned >> Ok)

        SearchWebFor plan ->
            chat chatModel scheduled webSearchPrompt plan (lines >> WebSearchReturned >> Ok)

        SearchDocsFor plan ->
            chat chatModel scheduled docSearchPrompt plan (lines >> DocSearchReturned >> Ok)

        RequestDraft ->
            chat chatModel scheduled writerPrompt "Write the draft now." (DraftReturned >> Ok)

        RequestReview draft ->
            chat chatModel scheduled reviewerPrompt draft parseScore

        PublishDraft _ ->
            publish scheduled


{-| One chat completion through the sealed interface: build the neutral
request (idempotency key included), parse the completion text into a domain
event, fold any failure into `EffectFailed`.
-}
chat :
    ChatModel
    -> ScheduledEffect NodeId Effect
    -> String
    -> String
    -> (String -> Result String Event)
    -> Task Never Event
chat chatModel scheduled system content parse =
    Api.call
        { system = system
        , messages = [ { role = Types.User, content = content } ]
        , maxTokens = 512
        , temperature = Nothing
        , stopSequences = []
        , idempotencyKey = Just scheduled.idempotencyKey
        }
        chatModel
        |> Task.map
            (\response ->
                case parse response.content of
                    Ok event ->
                        event

                    Err reason ->
                        -- The model answered, but unusably: not worth retrying.
                        EffectFailed Node.Permanent reason
            )
        |> Task.onError
            (\error -> Task.succeed (EffectFailed (Types.classify error) (Types.errorToString error)))


{-| The bespoke, non-LLM effect: publish via the old `/interpret` wire format,
reusing the neutral `Error` type and `classify` for its failure handling.
-}
publish : ScheduledEffect NodeId Effect -> Task Never Event
publish scheduled =
    Http.task
        { method = "POST"
        , headers = [ Http.header "Idempotency-Key" scheduled.idempotencyKey ]
        , url = mockServer ++ "/interpret"
        , body = Http.jsonBody (Research.codecs.effect.encode scheduled.effect)
        , resolver = Http.stringResolver resolvePublish
        , timeout = Just 30000
        }
        |> Task.onError
            (\error -> Task.succeed (EffectFailed (Types.classify error) (Types.errorToString error)))


resolvePublish : Http.Response String -> Result Types.Error Event
resolvePublish response =
    case response of
        Http.BadUrl_ url ->
            Err (Types.Transport (Http.BadUrl url))

        Http.Timeout_ ->
            Err (Types.Transport Http.Timeout)

        Http.NetworkError_ ->
            Err (Types.Transport Http.NetworkError)

        Http.BadStatus_ metadata body ->
            Err (Types.ApiError { status = metadata.statusCode, message = body })

        Http.GoodStatus_ _ body ->
            D.decodeString eventDecoder body
                |> Result.mapError (D.errorToString >> Http.BadBody >> Types.Transport)


{-| Decode the mock server's `/interpret` response into a workflow `Event`.
The JSON shapes are pinned by `tests/HostProtocolTests.elm` and must stay in
sync with `mock-llm-server.py`.
-}
eventDecoder : D.Decoder Event
eventDecoder =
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

                    other ->
                        D.fail ("unknown event: " ++ other)
            )


parseScore : String -> Result String Event
parseScore content =
    String.toInt (String.trim content)
        |> Maybe.map ReviewReturned
        |> Result.fromMaybe ("unparseable review score: " ++ content)


lines : String -> List String
lines content =
    String.lines content
        |> List.map String.trim
        |> List.filter (not << String.isEmpty)



-- SYSTEM PROMPTS (mirrored by mock-llm-server.py's routing) ------------------


plannerPrompt : String
plannerPrompt =
    "You are a research planner. Reply with a concise numbered plan for the request."


webSearchPrompt : String
webSearchPrompt =
    "You are a web search engine. Reply with one finding per line."


docSearchPrompt : String
docSearchPrompt =
    "You are a document search engine. Reply with one finding per line."


writerPrompt : String
writerPrompt =
    "You are a writer. Write a draft synthesising the findings."


reviewerPrompt : String
reviewerPrompt =
    "You are a reviewer. Reply with a single integer quality score between 0 and 100."



-- VIEW -----------------------------------------------------------------------


view : Model -> Html Msg
view model =
    div
        [ Attr.style "font-family" "sans-serif"
        , Attr.style "max-width" "48rem"
        , Attr.style "margin" "2rem auto"
        , Attr.style "padding" "0 1rem"
        ]
        [ h1 [] [ text "Compute-graph host — research workflow" ]
        , p []
            [ text
                ("Effects run through a sealed ChatModel against the mock LLM endpoint; "
                    ++ "results feed back into the pure engine. Currently using: "
                    ++ Api.toString (selectedChatModel model)
                    ++ "."
                )
            ]
        , viewNotice model.notice
        , viewControls model
        , case model.driver of
            Nothing ->
                text ""

            Just driver ->
                viewRun driver
        ]


viewNotice : Maybe String -> Html Msg
viewNotice notice =
    case notice of
        Nothing ->
            text ""

        Just message ->
            p [ Attr.style "color" "#b00020" ] [ text message ]


viewControls : Model -> Html Msg
viewControls model =
    div
        [ Attr.style "display" "flex"
        , Attr.style "gap" "0.5rem"
        , Attr.style "margin-bottom" "1rem"
        ]
        [ input
            [ Attr.value model.request
            , Events.onInput RequestEdited
            , Attr.style "flex" "1"
            ]
            []
        , select [ Events.onInput ProviderChosen, Attr.id "provider" ]
            (List.map
                (\( key, _ ) ->
                    option
                        [ Attr.value key, Attr.selected (key == model.providerKey) ]
                        [ text key ]
                )
                providerChoices
            )
        , button [ Events.onClick StartClicked ] [ text "Start" ]
        ]


viewRun : Driver.Driver NodeId State Event Effect -> Html Msg
viewRun driver =
    let
        exec =
            Driver.execution driver
    in
    div []
        [ h2 [] [ text ("Status: " ++ statusToString (Runtime.status exec)) ]
        , viewNotice (Maybe.map Runtime.runtimeErrorToString (Driver.lastError driver))
        , viewState (Runtime.currentState exec)
        , viewPending exec
        , viewInterrupts exec
        , viewLog (List.map (Trace.formatEvent Research.nodeKey) (Driver.trace driver))
        ]


viewState : State -> Html Msg
viewState state =
    ul []
        (List.filterMap identity
            [ Just (field "Phase" (phaseToString state.phase))
            , Maybe.map (field "Plan") state.plan
            , if List.isEmpty state.findings then
                Nothing

              else
                Just (field "Findings" (String.join " · " state.findings))
            , Maybe.map (field "Draft") state.draft
            , Maybe.map (\score -> field "Review score" (String.fromInt score)) state.review
            , if state.drafts == 0 then
                Nothing

              else
                Just (field "Drafts written" (String.fromInt state.drafts))
            , Maybe.map
                (\approved ->
                    field "Approved"
                        (if approved then
                            "yes"

                         else
                            "no"
                        )
                )
                state.approved
            , Maybe.map (field "Published at") state.publication
            ]
        )


field : String -> String -> Html Msg
field label value =
    li [] [ strong [] [ text (label ++ ": ") ], text value ]


viewPending : Execution NodeId State Event Effect -> Html Msg
viewPending exec =
    case Runtime.pendingEffects exec of
        [] ->
            text ""

        pending ->
            div []
                [ h2 [] [ text "In flight" ]
                , ul []
                    (List.map
                        (\p ->
                            li []
                                [ text
                                    (describeEffect p.payload
                                        ++ " (attempt "
                                        ++ String.fromInt p.attempt
                                        ++ ", "
                                        ++ Id.effectIdToString p.effectId
                                        ++ ")"
                                    )
                                ]
                        )
                        pending
                    )
                ]


viewInterrupts : Execution NodeId State Event Effect -> Html Msg
viewInterrupts exec =
    case Runtime.activeInterrupts exec of
        [] ->
            text ""

        interrupts ->
            div [] (List.map viewInterrupt interrupts)


viewInterrupt : InterruptState NodeId -> Html Msg
viewInterrupt istate =
    let
        draft =
            D.decodeValue D.string istate.interrupt.payload
                |> Result.withDefault "(unreadable payload)"
    in
    div
        [ Attr.style "border" "1px solid #ccc"
        , Attr.style "padding" "1rem"
        , Attr.style "margin" "1rem 0"
        ]
        [ h2 [] [ text "Approval required" ]
        , p [] [ text draft ]
        , button [ Events.onClick (ApprovalClicked istate.interruptId True) ] [ text "Approve" ]
        , button
            [ Events.onClick (ApprovalClicked istate.interruptId False)
            , Attr.style "margin-left" "0.5rem"
            ]
            [ text "Reject" ]
        ]


viewLog : List String -> Html Msg
viewLog log =
    div []
        [ h2 [] [ text "Trace" ]
        , pre
            [ Attr.style "background" "#f5f5f5"
            , Attr.style "padding" "1rem"
            , Attr.style "overflow-x" "auto"
            ]
            [ text (String.join "\n" log) ]
        ]



-- FORMATTING HELPERS ---------------------------------------------------------


describeEffect : Effect -> String
describeEffect effect =
    case effect of
        RequestPlan request ->
            "plan '" ++ request ++ "'"

        SearchWebFor _ ->
            "search the web"

        SearchDocsFor _ ->
            "search documents"

        RequestDraft ->
            "write a draft"

        RequestReview _ ->
            "review the draft"

        PublishDraft _ ->
            "publish the draft"


statusToString : ExecutionStatus -> String
statusToString execStatus =
    case execStatus of
        Ready ->
            "ready"

        RunningSuperstep ->
            "running"

        WaitingForEffects ->
            "waiting for effects"

        Listening ->
            "listening"

        Interrupted ->
            "awaiting human input"

        Completed ->
            "completed"

        Failed reason ->
            "failed: " ++ reason

        Cancelled ->
            "cancelled"


phaseToString : Phase -> String
phaseToString phase =
    case phase of
        New ->
            "new"

        Planning ->
            "planning"

        Drafting ->
            "drafting"

        Reviewing round ->
            "reviewing draft " ++ String.fromInt round

        AwaitingHuman ->
            "awaiting approval"

        Publishing ->
            "publishing"

        Done ->
            "done"

        Rejected ->
            "rejected"

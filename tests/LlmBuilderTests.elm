module LlmBuilderTests exposing (suite)

{-| Proves the architectural claim of `Superstep.Llm`: the LLM node builders
compile down to **ordinary graph nodes emitting the injected effect** — the
engine runs them without knowing a model call exists.
-}

import Expect
import Superstep exposing (CompiledGraph)
import Superstep.Channel as Channel
import Superstep.Id exposing (ExecutionId(..), GraphVersion(..))
import Superstep.Llm
import Superstep.Llm.Types as Types
import Superstep.Node as Node
import Superstep.Runtime as Runtime exposing (ExecutionStatus(..), RuntimeInput(..))
import Json.Decode as D
import Test exposing (Test, describe, test)


type alias BState =
    { answer : Maybe String, score : Maybe Int }


type BUpdate
    = SetAnswer String
    | SetScore Int


type BEvent
    = ModelReturned Types.Response
    | CallFailed Node.FailureClass String


type BEffect
    = LlmCall Types.Request


channels : Channel.Registry BState BUpdate
channels =
    Channel.custom
        { channelOf =
            \u ->
                case u of
                    SetAnswer _ ->
                        "answer"

                    SetScore _ ->
                        "score"
        , combine = \channel head tail -> Channel.requireExactlyOne channel head tail
        , apply =
            \u state ->
                Ok <|
                    case u of
                        SetAnswer a ->
                            { state | answer = Just a }

                        SetScore n ->
                            { state | score = Just n }
        }


baseRequest : Types.Request
baseRequest =
    { system = "You are helpful."
    , messages = [ { role = Types.User, content = "hi" } ]
    , maxTokens = 64
    , temperature = Nothing
    , stopSequences = []
    , idempotencyKey = Nothing
    }


response : String -> Types.Response
response content =
    { content = content
    , model = "test-model"
    , usage = { inputTokens = 1, outputTokens = 1 }
    , finishReason = Types.Stop
    }


chatGraph : Result String (CompiledGraph String BState BUpdate BEvent BEffect)
chatGraph =
    Superstep.empty (GraphVersion 1)
        |> Superstep.withChannels channels
        |> Superstep.addNode "ask"
            (Superstep.Llm.chatNode
                { id = "ask"
                , request = \_ -> baseRequest
                , toEffect = LlmCall
                , fromEvent =
                    \event ->
                        case event of
                            ModelReturned r ->
                                Just r

                            _ ->
                                Nothing
                , failure =
                    \event ->
                        case event of
                            CallFailed class reason ->
                                Just (Node.failure class reason)

                            _ ->
                                Nothing
                , onResponse = \r _ -> Node.complete [ SetAnswer r.content ]
                }
            )
        |> Superstep.startAt "ask"
        |> Superstep.endAt "ask"
        |> Superstep.compileOrError identity
        |> Result.mapError (\fs -> String.join "; " (List.map .message fs))


suite : Test
suite =
    describe "Superstep.Llm node builders"
        [ test "chatNode is an ordinary node: it emits the injected effect and completes on the response" <|
            \_ ->
                chatGraph
                    |> Result.andThen
                        (\graph ->
                            Runtime.start graph (ExecutionId "b") { answer = Nothing, score = Nothing }
                                |> Result.mapError Runtime.runtimeErrorToString
                                |> Result.andThen
                                    (\r ->
                                        case List.map .payload (Runtime.pendingEffects r.execution) of
                                            [ LlmCall req ] ->
                                                if req == baseRequest then
                                                    case Runtime.pendingEffects r.execution of
                                                        [ pending ] ->
                                                            Runtime.reduce graph
                                                                (ExternalResult { effectId = pending.effectId, event = ModelReturned (response "42") })
                                                                r.execution
                                                                |> Result.mapError Runtime.runtimeErrorToString

                                                        _ ->
                                                            Err "unreachable"

                                                else
                                                    Err "the injected request was not emitted verbatim"

                                            _ ->
                                                Err "expected exactly the injected LlmCall effect"
                                    )
                        )
                    |> Result.map
                        (\r ->
                            ( Runtime.status r.execution, (Runtime.currentState r.execution).answer )
                        )
                    |> Expect.equal (Ok ( Completed, Just "42" ))
        , test "a recognised failure event fails the activation (feeding the retry machinery)" <|
            \_ ->
                chatGraph
                    |> Result.andThen
                        (\graph ->
                            Runtime.start graph (ExecutionId "b2") { answer = Nothing, score = Nothing }
                                |> Result.mapError Runtime.runtimeErrorToString
                                |> Result.andThen
                                    (\r ->
                                        case Runtime.pendingEffects r.execution of
                                            [ pending ] ->
                                                Runtime.reduce graph
                                                    (ExternalResult { effectId = pending.effectId, event = CallFailed Node.Permanent "outage" })
                                                    r.execution
                                                    |> Result.mapError Runtime.runtimeErrorToString

                                            _ ->
                                                Err "expected one pending effect"
                                    )
                        )
                    |> Result.map (\r -> Runtime.status r.execution)
                    |> Expect.equal (Ok (Failed "outage"))
        , test "structuredOutputNode decodes the completion and rejects garbage as Permanent" <|
            \_ ->
                let
                    graphFor =
                        Superstep.empty (GraphVersion 1)
                            |> Superstep.withChannels channels
                            |> Superstep.addNode "extract"
                                (Superstep.Llm.structuredOutputNode
                                    { id = "extract"
                                    , request = \_ -> baseRequest
                                    , toEffect = LlmCall
                                    , fromEvent =
                                        \event ->
                                            case event of
                                                ModelReturned r ->
                                                    Just r

                                                _ ->
                                                    Nothing
                                    , failure = \_ -> Nothing
                                    , decoder = D.field "score" D.int
                                    , onSuccess = \score _ -> Node.complete [ SetScore score ]
                                    }
                                )
                            |> Superstep.startAt "extract"
                            |> Superstep.endAt "extract"
                            |> Superstep.compileOrError identity
                            |> Result.mapError (\fs -> String.join "; " (List.map .message fs))

                    runWith content =
                        graphFor
                            |> Result.andThen
                                (\graph ->
                                    Runtime.start graph (ExecutionId "b3") { answer = Nothing, score = Nothing }
                                        |> Result.mapError Runtime.runtimeErrorToString
                                        |> Result.andThen
                                            (\r ->
                                                case Runtime.pendingEffects r.execution of
                                                    [ pending ] ->
                                                        Runtime.reduce graph
                                                            (ExternalResult { effectId = pending.effectId, event = ModelReturned (response content) })
                                                            r.execution
                                                            |> Result.mapError Runtime.runtimeErrorToString

                                                    _ ->
                                                        Err "expected one pending effect"
                                            )
                                )
                in
                Expect.all
                    [ \_ ->
                        runWith """{"score": 87}"""
                            |> Result.map (\r -> ( Runtime.status r.execution, (Runtime.currentState r.execution).score ))
                            |> Expect.equal (Ok ( Completed, Just 87 ))
                    , \_ ->
                        runWith "not json at all"
                            |> Result.map (\r -> Runtime.status r.execution)
                            |> Result.map isPermanentFailure
                            |> Expect.equal (Ok True)
                    ]
                    ()
        ]


isPermanentFailure : ExecutionStatus -> Bool
isPermanentFailure s =
    case s of
        Failed reason ->
            String.contains "undecodable structured output" reason

        _ ->
            False

port module Example.OpenAi exposing (main)

{-| The smallest possible real-API example: one prompt, one call to OpenAI,
one line of output — a `Platform.worker` driven by `ask-openai.js` under
Node.

The worker holds a sealed `ChatModel` built by `Superstep.Llm.Providers.openAi`
and calls it through the interface — exactly the same code path a graph
interpreter uses, minus the graph. Point `baseUrl` at an emulation endpoint
(`OPENAI_BASE_URL=http://localhost:9000/openai/v1`) and the identical worker
runs against `mock-llm-server.py` instead of the real API.

Run it:

    cp example.env .env        # then put your real OPENAI_API_KEY in .env
    node ask-openai.js "What is a Pregel superstep? One sentence."

@docs main

-}

import Superstep.Llm.Api as Api exposing (ChatModel)
import Superstep.Llm.Providers as Providers
import Superstep.Llm.Types as Types
import Task


port done : { ok : Bool, output : String } -> Cmd msg


type alias Flags =
    { apiKey : String
    , model : String
    , prompt : String
    , baseUrl : Maybe String
    }


type Msg
    = GotResponse ChatModel (Result Types.Error Types.Response)


{-| Ask OpenAI one question and print the answer (or the classified failure).
-}
main : Program Flags () Msg
main =
    Platform.worker
        { init = init
        , update = update
        , subscriptions = \_ -> Sub.none
        }


init : Flags -> ( (), Cmd Msg )
init flags =
    let
        chatModel =
            Providers.openAi
                { apiKey = flags.apiKey
                , model = flags.model
                , baseUrl = flags.baseUrl
                }
    in
    ( ()
    , Api.call
        { system = "You are a concise assistant."
        , messages = [ { role = Types.User, content = flags.prompt } ]
        , maxTokens = 512
        , temperature = Nothing
        , stopSequences = []
        , idempotencyKey = Nothing
        }
        chatModel
        |> Task.attempt (GotResponse chatModel)
    )


update : Msg -> () -> ( (), Cmd Msg )
update (GotResponse chatModel result) _ =
    ( ()
    , done <|
        case result of
            Ok response ->
                { ok = True
                , output =
                    response.content
                        ++ "\n\n["
                        ++ Api.toString chatModel
                        ++ " · "
                        ++ String.fromInt response.usage.inputTokens
                        ++ " tokens in, "
                        ++ String.fromInt response.usage.outputTokens
                        ++ " tokens out]"
                }

            Err error ->
                { ok = False
                , output =
                    Api.toString chatModel ++ ": " ++ Types.errorToString error
                }
    )

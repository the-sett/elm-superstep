module Superstep.Llm.Wire exposing (Spec, send)

{-| The seam between a provider codec's pure half and the single HTTP shell.

A `Spec` is everything about an outgoing call except the act of sending it:
the full URL, the headers (auth included) and the JSON body. Every provider
codec builds `Spec`s purely, which is what makes all 27 providers
golden-testable through the sealed `ChatModel` interface — a `Task` cannot be
inspected in elm-test, but a `Spec` can. (Same philosophy as
`Superstep.Driver.plan` vs its `Cmd` shell.)

`send` is the one impure function shared by every codec: it POSTs a `Spec`
and resolves the response with the codec's decoder and error-message parser.

@docs Spec, send

-}

import Http
import Json.Decode as D
import Json.Encode as E
import Superstep.Llm.Types exposing (Error(..), Response)
import Task exposing (Task)


{-| The pure half of one chat call: where, with which headers, carrying what.
-}
type alias Spec =
    { url : String
    , headers : List ( String, String )
    , body : E.Value
    }


{-| POST a `Spec` and resolve the outcome:

  - 2xx bodies go through the codec's `Response` decoder (decode failure →
    `Transport (BadBody …)`);
  - non-2xx bodies go through the codec's error-message parser (each provider
    has its own error schema) → `ApiError { status, message }`;
  - transport failures map onto `Transport`.

-}
send : (String -> String) -> D.Decoder Response -> Spec -> Task Error Response
send errorMessage decoder spec =
    Http.task
        { method = "POST"
        , headers = List.map (\( name, value ) -> Http.header name value) spec.headers
        , url = spec.url
        , body = Http.jsonBody spec.body
        , resolver = Http.stringResolver (resolve errorMessage decoder)
        , timeout = Just 60000
        }


resolve :
    (String -> String)
    -> D.Decoder Response
    -> Http.Response String
    -> Result Error Response
resolve errorMessage decoder response =
    case response of
        Http.BadUrl_ url ->
            Err (Transport (Http.BadUrl url))

        Http.Timeout_ ->
            Err (Transport Http.Timeout)

        Http.NetworkError_ ->
            Err (Transport Http.NetworkError)

        Http.BadStatus_ metadata body ->
            Err (ApiError { status = metadata.statusCode, message = errorMessage body })

        Http.GoodStatus_ _ body ->
            D.decodeString decoder body
                |> Result.mapError (D.errorToString >> Http.BadBody >> Transport)

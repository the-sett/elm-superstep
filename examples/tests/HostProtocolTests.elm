module HostProtocolTests exposing (suite)

{-| Pins the wire protocol between `Example.Host` and `mock-llm-server.py`.

Requests are effects encoded with `Example.Research.codecs`; responses are
events decoded with `Example.Host.eventDecoder`. The response samples below
are verbatim captures from the mock server, so a drift on either side of the
protocol fails here rather than at runtime in the browser.

-}

import Example.Host as Host
import Example.Research as Research exposing (Effect(..), Event(..))
import Expect
import Json.Decode as D
import Json.Encode as E
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Host <-> mock-llm wire protocol"
        [ describe "request bodies (encoded effects)"
            (List.map requestTest requestSamples)
        , describe "response bodies (decoded events)"
            (List.map responseTest responseSamples)
        , test "a response with an unknown tag is rejected" <|
            \_ ->
                D.decodeString Host.eventDecoder """{"tag": "surprise"}"""
                    |> Expect.err
        ]


requestTest : ( String, Effect, String ) -> Test
requestTest ( name, effect, expected ) =
    test name <|
        \_ ->
            E.encode 0 (Research.codecs.effect.encode effect)
                |> Expect.equal expected


responseTest : ( String, String, Event ) -> Test
responseTest ( name, json, expected ) =
    test name <|
        \_ ->
            D.decodeString Host.eventDecoder json
                |> Expect.equal (Ok expected)


requestSamples : List ( String, Effect, String )
requestSamples =
    [ ( "requestPlan", RequestPlan "topic X", """{"tag":"requestPlan","request":"topic X"}""" )
    , ( "searchWeb", SearchWebFor "the plan", """{"tag":"searchWeb","plan":"the plan"}""" )
    , ( "searchDocs", SearchDocsFor "the plan", """{"tag":"searchDocs","plan":"the plan"}""" )
    , ( "requestDraft", RequestDraft, """{"tag":"requestDraft"}""" )
    , ( "requestReview", RequestReview "Draft v1", """{"tag":"requestReview","draft":"Draft v1"}""" )
    , ( "publishDraft", PublishDraft "Draft v2", """{"tag":"publishDraft","draft":"Draft v2"}""" )
    ]


{-| Verbatim response bodies captured from `mock-llm-server.py`.
-}
responseSamples : List ( String, String, Event )
responseSamples =
    [ ( "planReturned"
      , """{"tag": "planReturned", "plan": "1. gather sources on 'topic X'  2. draft  3. review"}"""
      , PlanReturned "1. gather sources on 'topic X'  2. draft  3. review"
      )
    , ( "webSearchReturned"
      , """{"tag": "webSearchReturned", "findings": ["web: primary source", "web: recent survey"]}"""
      , WebSearchReturned [ "web: primary source", "web: recent survey" ]
      )
    , ( "docSearchReturned"
      , """{"tag": "docSearchReturned", "findings": ["docs: internal design note"]}"""
      , DocSearchReturned [ "docs: internal design note" ]
      )
    , ( "draftReturned"
      , """{"tag": "draftReturned", "draft": "Draft v1: a synthesis of the findings."}"""
      , DraftReturned "Draft v1: a synthesis of the findings."
      )
    , ( "reviewReturned"
      , """{"tag": "reviewReturned", "score": 55}"""
      , ReviewReturned 55
      )
    , ( "publishReturned"
      , """{"tag": "publishReturned", "url": "http://localhost:9000/publications/1"}"""
      , PublishReturned "http://localhost:9000/publications/1"
      )
    ]

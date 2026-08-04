module PipelineTests exposing (suite)

{-| The decisive design test, executed: the flagship document pipeline runs
end to end with **no LLM anywhere** — fork, parallel pure computation on one
snapshot, join, effectful store.
-}

import Example.Pipeline as P
import Expect
import Superstep.Runtime exposing (ExecutionStatus(..))
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Document pipeline (no LLM anywhere)"
        [ test "parses, validates and indexes in parallel, joins, stores" <|
            \_ ->
                case P.demo "alpha beta\ngamma" of
                    Err message ->
                        Expect.fail message

                    Ok result ->
                        Expect.all
                            [ \r -> Expect.equal Completed r.status
                            , \r -> Expect.equal (Just [ "alpha beta", "gamma" ]) r.finalState.parsed
                            , \r -> Expect.equal (Just True) r.finalState.valid
                            , \r -> Expect.equal [ "alpha", "beta", "gamma" ] (List.sort r.finalState.terms)
                            , \r -> Expect.equal (Just "doc-store://documents/1") r.finalState.storedAt
                            ]
                            result
        , test "the pipeline graph compiles clean" <|
            \_ ->
                case P.compiledGraph of
                    Ok _ ->
                        Expect.pass

                    Err findings ->
                        Expect.fail (String.join "; " (List.map .message findings))
        ]

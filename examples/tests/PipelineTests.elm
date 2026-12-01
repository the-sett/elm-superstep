module PipelineTests exposing (suite)

{-| These tests check that `Example.Pipeline`, a workflow with no AI in it,
compiles and runs from start to finish.

The pipeline receives a text document, parses it through an effect, validates
and indexes the parsed lines side by side, joins the two, and stores the lines
through a second effect. `Example.Pipeline.demo` runs it with a stub standing
in for the host, answering each effect as it is asked for, until the run stops
waiting for effects.

What the tests establish:

  - a run on a two-line document ends `Completed`, and its final state has the
    parsed lines, a `valid` verdict of `True`, every word of the document as a
    term, and the location the stub gives for a stored document. Since `Store`
    runs only after the join, this shows that the fork, the join and both
    effects all happened;
  - the graph compiles with no error findings.

What they do not cover: a failed parse and the retry that follows it, since the
stub never answers with a failure; a document that fails validation; the trace
of a run; and warnings from compiling, which `Example.Pipeline.compiledGraph`
discards, so the second test checks only for errors, whatever its name says.
The order of `terms` is not checked either, because the test sorts them.

-}

import Example.Pipeline as P
import Expect
import Superstep.Runtime exposing (ExecutionStatus(..))
import Test exposing (Test, describe, test)


{-| The pipeline tests: one end-to-end run of the demo, and compilation.
-}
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

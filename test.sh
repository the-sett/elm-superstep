#!/usr/bin/env bash
# No arguments: run the package suite, then the examples' suite (the tests
# that use the Example graphs as fixtures). With arguments: forward them to
# elm-test for the package project only.
set -e
if [ "$#" -eq 0 ]; then
  ./node_modules/.bin/elm-test --compiler ./node_modules/.bin/elm
  cd examples && ../node_modules/.bin/elm-test --compiler ../node_modules/.bin/elm
else
  exec ./node_modules/.bin/elm-test --compiler ./node_modules/.bin/elm "$@"
fi

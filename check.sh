#!/usr/bin/env bash
# Type-check the package (all exposed modules, with docs) and the examples
# application; clean the carriage-return progress noise. Pass file paths to
# check just those library modules instead.
ELM=./node_modules/.bin/elm
clean() { tr '\r' '\n' | grep -avE '^(Compiling|Verifying|Dependencies ready|Starting downloads|  [●○]|$)'; }
status=0
mkdir -p build

if [ "$#" -eq 0 ]; then
  $ELM make --docs=build/docs.json 2>&1 | clean
  [ "${PIPESTATUS[0]}" -eq 0 ] || status=1
  (cd examples && ../node_modules/.bin/elm make src/Example/*.elm --output=/dev/null 2>&1) | clean
  [ "${PIPESTATUS[0]}" -eq 0 ] || status=1
else
  $ELM make "$@" --output=/dev/null 2>&1 | clean
  [ "${PIPESTATUS[0]}" -eq 0 ] || status=1
fi
echo "EXIT=$status"

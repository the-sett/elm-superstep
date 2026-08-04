#!/usr/bin/env bash
# Type-check Elm modules; clean the carriage-return progress noise.
ELM=./node_modules/.bin/elm
if [ "$#" -eq 0 ]; then
  set -- src/Graph/Runtime.elm src/Graph/Visualise.elm src/Graph/Persistence.elm src/Graph/Trace.elm src/Graph/Driver.elm src/Graph/Task.elm src/Graph/Llm.elm src/Graph/Llm/Registry.elm src/Example/Pipeline.elm src/Example/Monitor.elm src/Example/Research.elm src/Example/Host.elm src/Example/OpenAi.elm
fi
$ELM make "$@" --output=/dev/null 2>&1 | tr '\r' '\n' | grep -avE '^(Compiling|Verifying|Dependencies ready|Starting downloads|  [●○]|$)' 
echo "EXIT=${PIPESTATUS[0]}"

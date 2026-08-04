#!/usr/bin/env bash
# Build the host app and serve it next to the mock LLM endpoint.
#
#   ./host.sh            then browse http://localhost:8080
#
# FAIL_FIRST=1 ./host.sh fails every effect's first delivery, to watch the
# engine classify the failures and retry (FAIL_RATE=0.3 for random flakiness).
set -e
cd "$(dirname "$0")"

mkdir -p build/host
(cd examples && ../node_modules/.bin/elm make src/Example/Host.elm --output=../build/host/index.html)

python3 mock-llm-server.py &
MOCK_PID=$!
trap 'kill $MOCK_PID 2>/dev/null' EXIT

echo
echo "Mock LLM endpoint:  http://localhost:9000/interpret"
echo "Host app:           http://localhost:8080"
echo
python3 -m http.server 8080 --directory build/host

#!/usr/bin/env bash
# A smoke test with real Claude Code, which spends model quota: a relay-mode
# Claude sandbox, attached through control by a host that serves one MCP
# tool over ACP (sandbox/test/claude_smoke.ml). Needs CLAUDE_CODE_OAUTH_TOKEN
# or ANTHROPIC_API_KEY in the environment (passed to the sandbox as a
# Podman secret, never printed), the pipeline's image, and a build.
set -euo pipefail

HERE=$(cd "$(dirname "$0")/../.." && pwd)
PORT=${PORT:-8197}
WORK=$(mktemp -d)
BASE=http://127.0.0.1:$PORT

if [ -n "${CLAUDE_CODE_OAUTH_TOKEN:-}" ]; then VAR=CLAUDE_CODE_OAUTH_TOKEN
elif [ -n "${ANTHROPIC_API_KEY:-}" ]; then VAR=ANTHROPIC_API_KEY
else echo "set CLAUDE_CODE_OAUTH_TOKEN or ANTHROPIC_API_KEY" >&2; exit 1; fi

"$HERE/_build/default/sandbox/control/control.exe" --port "$PORT" --state-dir "$WORK/state" > "$WORK/out" 2> "$WORK/log" &
PID=$!
ID=""
cleanup() {
  [ -n "$ID" ] && curl -s -o /dev/null -X DELETE -H "authorization: Bearer $TOKEN" "$BASE/v1/sandboxes/$ID" || true
  kill $PID 2> /dev/null || true
  wait $PID 2> /dev/null || true
  rm -rf "$WORK"
}
trap cleanup EXIT
for _ in $(seq 50); do [ -s "$WORK/state/token" ] && grep -q API "$WORK/out" && break; sleep 0.1; done
TOKEN=$(cat "$WORK/state/token")

SPEC=$(jq -cn --arg var "$VAR" '{agent: "claude", mode: "relay", labels: {"smoke": "1"},
  secrets: {($var): {from: "control"}}, maxLifetime: "PT1H"}')
body=$(curl -s -X PUT -H "authorization: Bearer $TOKEN" -H 'content-type: application/json' \
  --data "$SPEC" "$BASE/v1/sandboxes/smoke%2F$$")
ID=$(jq -r .id <<< "$body")
[ "$(jq -r .state <<< "$body")" = running ] || { echo "create failed: $body" >&2; exit 1; }
echo "sandbox $ID (claude, relay mode)"

status=0
"$HERE/_build/default/sandbox/test/claude_smoke.exe" "$PORT" "$TOKEN" "$ID" || status=$?
if [ $status -ne 0 ]; then
  echo "--- the sandbox's log (agentd, adapter):"
  curl -s -H "authorization: Bearer $TOKEN" "$BASE/v1/sandboxes/$ID/logs?tail=60"
fi
exit $status

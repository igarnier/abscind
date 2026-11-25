#!/usr/bin/env bash
# Live check of agentd + claude_adapter against the real `claude` CLI.
#
# Spends model quota (a handful of short turns; CLAUDE_MODEL defaults to
# haiku here). Not part of `dune runtest`. Build first: `dune build`.
#
# Checks, through agentd's HTTP/SSE API, in one session:
#   1. a plain turn completes;
#   2. a Bash command needing approval shows up as an approval offering
#      allow / always allow / reject; answering "always" lets it run;
#   3. the same command then runs again without a new approval, and nothing
#      is written to the workspace's .claude/;
#   4. cancelling a turn mid-generation ends it as `cancelled`, quickly, with
#      the same Claude process (an interrupt, not a kill);
#   5. a later turn still has the earlier context;
#   6. deleting the session and stopping agentd leave no Claude behind.
#
# Usage: scripts/live_check.sh   (logs are kept in a temporary directory)
set -u

REPO=$(cd "$(dirname "$0")/.." && pwd)
# Dune builds the whole repository (see ../dune-workspace) into its _build.
AGENTD_EXE=$REPO/../_build/default/agent/apps/agentd/agentd.exe
[ -x "$AGENTD_EXE" ] || { echo "build first: dune build"; exit 2; }
command -v claude > /dev/null || { echo "claude CLI not found"; exit 2; }

D=$(mktemp -d -t acp-live-check.XXXXXX)
WS=$D/ws
mkdir -p "$WS"
echo "logs: $D"

FAILED=0
pass() { echo "PASS  $*"; }
fail() { echo "FAIL  $*"; FAILED=1; }

export CLAUDE_MODEL=${CLAUDE_MODEL:-haiku}
(umask 077; head -c 32 /dev/urandom | base64 > "$D/token")
TOKEN=$(cat "$D/token")
"$AGENTD_EXE" --adapter claude --workspace "$WS" --port 0 --token-file "$D/token" \
  > "$D/agentd.out" 2> "$D/agentd.err" &
AGENTD=$!
for _ in $(seq 50); do grep -q AGENTD_READY "$D/agentd.out" && break; sleep 0.1; done
PORT=$(grep -o '"port":[0-9]*' "$D/agentd.out" | cut -d: -f2)
[ -n "$PORT" ] || { echo "agentd did not start; see $D/agentd.err"; kill $AGENTD; exit 1; }
B=http://127.0.0.1:$PORT
# curl with agentd's token and a JSON content type. The token as a header
# file (printf is the shell's own), never on a command line (B5).
(umask 077; printf 'authorization: Bearer %s\n' "$TOKEN" > "$D/auth")
api() { curl -s -H @"$D/auth" -H 'content-type: application/json' "$@"; }

SID=$(api -X POST "$B/v1/sessions" -d "{\"cwd\":\"$WS\"}" \
  | sed -E 's/.*"id":"([^"]+)".*/\1/')
api -N "$B/v1/sessions/$SID/events" > "$D/events" &
SSE=$!

count() { grep -c "\"type\":\"$1\"" "$D/events"; }
wait_for() { # event type, how many, timeout in seconds
  for _ in $(seq $(( $3 * 10 ))); do
    [ "$(count "$1")" -ge "$2" ] && return 0
    sleep 0.1
  done
  return 1
}
last() { grep "\"type\":\"$1\"" "$D/events" | tail -1; }
turn() { api -o /dev/null -X POST "$B/v1/sessions/$SID/turns" -d "$1"; }
# Claude is the adapter's child, and the adapter is agentd's.
claude_pid() {
  local a
  a=$(pgrep -P "$AGENTD" | head -1)
  [ -n "$a" ] && pgrep -P "$a" | head -1
}
stop_reason() { last turn_completed | sed -E 's/.*"stopReason":"([^"]+)".*/\1/'; }

# 1. A plain turn.
turn '{"prompt":"Reply with exactly the word: pong"}'
if wait_for turn_completed 1 120 && [ "$(stop_reason)" = end_turn ]; then
  pass "plain turn"
else
  fail "plain turn"
fi
CLAUDE=$(claude_pid)

# 2. A command needing approval, answered with "always allow".
CMD='python3 -c \"print(6*7)\"'
turn "{\"prompt\":\"Use the Bash tool to run the command: $CMD and tell me its output.\"}"
if wait_for approval_required 1 120; then
  OPTIONS=$(last approval_required | grep -o '"optionId":"[a-z]*"' | tr '\n' ' ')
  case $OPTIONS in
    *allow*always*reject*) pass "approval offered: $OPTIONS" ;;
    *) fail "approval options: $OPTIONS" ;;
  esac
  AID=$(last approval_required | sed -E 's/.*"approvalId":"([^"]+)".*/\1/')
  api -o /dev/null -X POST "$B/v1/approvals/$AID" -d '{"optionId":"always"}'
else
  fail "no approval requested for the command"
fi
if wait_for turn_completed 2 120 \
  && grep '"acpType":"tool_call_update"' "$D/events" | tail -1 | grep -q '"text":"42'; then
  pass "approved command ran"
else
  fail "approved command did not run"
fi

# 3. The same command again: no new approval, nothing written to .claude/.
turn '{"prompt":"Run exactly the same Bash command again and tell me its output."}'
if wait_for turn_completed 3 120 && [ "$(count approval_required)" -eq 1 ]; then
  pass "always allow: no second approval"
else
  fail "always allow: asked again (approvals: $(count approval_required))"
fi
if [ -e "$WS/.claude" ]; then
  fail "always allow wrote $WS/.claude"
else
  pass "always allow: workspace untouched"
fi

# 4. Cancel mid-generation. Claude sends text only once a message is
#    complete, so cancel after a fixed delay rather than on the first chunk.
turn '{"prompt":"Write a 1500-word essay on the history of tea. Do not use any tools."}'
sleep 4
T0=$(date +%s%N)
api -o /dev/null -X POST "$B/v1/sessions/$SID/cancel"
if wait_for turn_completed 4 30; then
  MS=$(( ($(date +%s%N) - T0) / 1000000 ))
  if [ "$(stop_reason)" = cancelled ] && [ "$MS" -lt 3000 ]; then
    pass "cancel: ended as cancelled after ${MS} ms"
  else
    fail "cancel: stopReason $(stop_reason) after ${MS} ms"
  fi
else
  fail "cancel: turn did not end"
fi
if [ -n "$CLAUDE" ] && [ "$(claude_pid)" = "$CLAUDE" ]; then
  pass "cancel: same Claude process"
else
  fail "cancel: Claude process changed ($CLAUDE -> $(claude_pid))"
fi

# 5. Context survives.
turn '{"prompt":"What was the exact output of the Bash command you ran earlier? Reply with just that output."}'
if wait_for turn_completed 5 120 \
  && grep '"acpType":"agent_message_chunk"' "$D/events" | tail -1 | grep -q '42'; then
  pass "context kept"
else
  fail "context lost"
fi

# 6. Teardown.
STATUS=$(api -o /dev/null -w "%{http_code}" -X DELETE "$B/v1/sessions/$SID")
[ "$STATUS" = 204 ] && pass "session deleted" || fail "DELETE returned $STATUS"
kill $SSE 2> /dev/null
kill -TERM $AGENTD
wait $AGENTD
CODE=$?
[ $CODE -eq 0 ] && pass "agentd exited 0" || fail "agentd exited $CODE"
sleep 0.5
if [ -n "$CLAUDE" ] && kill -0 "$CLAUDE" 2> /dev/null; then
  fail "Claude $CLAUDE still running"
else
  pass "no Claude left behind"
fi

[ $FAILED -eq 0 ] && echo "all checks passed" || echo "some checks failed; logs in $D"
exit $FAILED

#!/usr/bin/env bash
# A smoke test with real Claude Code, which spends model quota: a relay-mode
# Claude sandbox, attached through control by a host that serves one MCP
# tool over ACP (sandbox/test/claude_smoke.ml). Needs CLAUDE_CODE_OAUTH_TOKEN
# or ANTHROPIC_API_KEY in the environment (passed to the sandbox as a
# Podman secret, never printed), the pipeline's image, and a build.
# EGRESS_PROBE=1 adds a prompt that searches and fetches (allowed:
# example.com), and prints the egress proxy's decisions. With
# CLAUDE_CODE_OAUTH_TOKEN, the sandbox holds a placeholder and the proxy sets
# the credential (control's default); an API key goes into the sandbox. IMAGE
# picks the image, PROXY_IMAGE the egress proxy's (default: control's).
set -euo pipefail

HERE=$(cd "$(dirname "$0")/../.." && pwd)
PORT=${PORT:-8197}
WORK=$(mktemp -d)
BASE=http://127.0.0.1:$PORT

if [ -n "${CLAUDE_CODE_OAUTH_TOKEN:-}" ]; then VAR=CLAUDE_CODE_OAUTH_TOKEN
elif [ -n "${ANTHROPIC_API_KEY:-}" ]; then VAR=ANTHROPIC_API_KEY
else echo "set CLAUDE_CODE_OAUTH_TOKEN or ANTHROPIC_API_KEY" >&2; exit 1; fi

"$HERE/_build/default/sandbox/control/control.exe" --port "$PORT" --state-dir "$WORK/state" \
  ${IMAGE:+--image "claude=$IMAGE"} ${PROXY_IMAGE:+--proxy-image "$PROXY_IMAGE"} > "$WORK/out" 2> "$WORK/log" &
PID=$!
ID=""
PROXY_ID=""
cleanup() {
  [ -n "$ID" ] && curl -s -o /dev/null -X DELETE -H @"$AUTH" "$BASE/v1/sandboxes/$ID" || true
  kill $PID 2> /dev/null || true
  wait $PID 2> /dev/null || true
  # What the DELETE would have removed, had it failed, then this control's
  # egress proxy and its network out.
  if [ -n "$ID" ] && [ "$ID" != null ]; then
    podman rm -f -t 1 "$ID" > /dev/null 2>&1 || true
    podman network rm "$ID-net" > /dev/null 2>&1 || true
    podman secret ls --noheading --format '{{.Name}}' --filter "name=$ID-" | xargs -r podman secret rm > /dev/null 2>&1 || true
  fi
  if [ -n "$PROXY_ID" ]; then
    podman rm -f -t 1 "abscind-proxy-$PROXY_ID" > /dev/null 2>&1 || true
    podman network rm "abscind-proxy-$PROXY_ID" > /dev/null 2>&1 || true
  fi
  rm -rf "$WORK"
}
trap cleanup EXIT
for _ in $(seq 50); do [ -s "$WORK/state/token" ] && grep -q API "$WORK/out" && break; sleep 0.1; done
# The token as control writes it for curl (-H @FILE): never on a command
# line (B5).
AUTH=$WORK/state/token-header
PROXY_ID=$(printf 'proxy\0%s' "$(realpath "$WORK/state")" | b2sum -l 256 | cut -c1-12)

# With the OAuth token, control keeps it: the sandbox must be allowlist
# (refused otherwise) and hold a placeholder. With an API key, the sandbox
# holds the key itself (hosts).
SPEC=$(jq -cn --arg var "$VAR" '{agent: "claude", mode: "relay", labels: {"smoke": "1"},
  secrets: {($var): {from: "control"}}, maxLifetime: "PT1H", egress: {allow: ["example.com"]}}
  | if $var == "CLAUDE_CODE_OAUTH_TOKEN" then .egress.require = "allowlist" else . end')
body=$(curl -s -X PUT -H @"$AUTH" -H 'content-type: application/json' \
  --data "$SPEC" "$BASE/v1/sandboxes/smoke%2F$$")
ID=$(jq -r .id <<< "$body")
[ "$(jq -r .state <<< "$body")" = running ] || { echo "create failed: $body" >&2; exit 1; }
echo "sandbox $ID (claude, relay mode, egress $(jq -r .egress <<< "$body"))"
if [ "$VAR" = CLAUDE_CODE_OAUTH_TOKEN ]; then
  # Compared, never printed.
  HELD=$(podman exec --user agent "$ID" printenv CLAUDE_CODE_OAUTH_TOKEN)
  [ "$(jq -r .egress <<< "$body")" = allowlist ] && [[ "$HELD" == sk-ant-oat01-* ]] && [ "$HELD" != "$CLAUDE_CODE_OAUTH_TOKEN" ] \
    || { echo "FAIL: the sandbox holds no placeholder, or is not allowlist" >&2; exit 1; }
  unset HELD
  echo "the sandbox holds a placeholder; control's proxy sets the credential"
else
  echo "NOTE: ANTHROPIC_API_KEY: the sandbox holds the real key (egress hosts); this run checks no injection"
fi
podman container exists "abscind-proxy-$PROXY_ID" || echo "WARNING: no proxy abscind-proxy-$PROXY_ID: its log will be missing"

status=0
"$HERE/_build/default/sandbox/test/claude_smoke.exe" "$PORT" "$AUTH" "$ID" ${EGRESS_PROBE:+egress} || status=$?
# busy (pt6w50dr), the turn over and the host gone: the record's value,
# and what agentd counts as foreign (pid, ppid, name). An idle Claude must
# read false with no foreign process; anything listed is a resident
# helper to add to agentd's list (with this output as its evidence) or
# real work left running.
echo "--- busy, idle after the turn:"
curl -s -H @"$AUTH" "$BASE/v1/sandboxes/$ID/busy" | jq -c .
jq -cn --rawfile t "$WORK/state/$ID/token" '{status: {token: ($t | rtrimstr("\n"))}}' \
  | podman exec -i "$ID" timeout -s KILL 5 agentd attach | jq -c '.status | {settled, processes, foreign}'
echo "--- the processes in the sandbox (pid, ppid, user, args):"
podman exec "$ID" ps -eo pid,ppid,user,args 2> /dev/null || podman top "$ID" pid ppid user args
echo "--- the egress proxy's decisions (allowed: $(curl -s -H @"$AUTH" "$BASE/v1/sandboxes/$ID" | jq -c .egressAllow)):"
podman logs "abscind-proxy-$PROXY_ID" 2>&1 | grep -E 'allow|refuse|fail|terminate|: [A-Z]+ /' | sed -e 's/^.*\] *//' -e 's/ from [^ ]*:[0-9]*//' | sort | uniq -c
echo "--- the sandbox's problems (control follows the proxy's log: waiting up to 20 s for any):"
for _ in $(seq 40); do
  problems=$(curl -s -H @"$AUTH" "$BASE/v1/sandboxes/$ID" | jq -c '.problems[] | {key, count, message}')
  [ -n "$problems" ] && break; sleep 0.5
done
echo "${problems:-none}"
echo "--- control's models for claude (from its credential):"
curl -s -H @"$AUTH" "$BASE/v1/info" \
  | jq -c '.agents[] | select(.name == "claude") | {modelsSource, models: [.models[].id]}'
if [ $status -ne 0 ]; then
  echo "--- the sandbox's log (agentd, adapter):"
  curl -s -H @"$AUTH" "$BASE/v1/sandboxes/$ID/logs?tail=60"
fi
exit $status

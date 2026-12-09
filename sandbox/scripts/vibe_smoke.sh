#!/usr/bin/env bash
# A smoke test with a real Mistral Vibe, which spends model quota: a
# relay-mode Vibe sandbox, attached through control by a host that serves
# one MCP tool over ACP (sandbox/test/claude_smoke.ml, agent-agnostic).
# Needs MISTRAL_API_KEY in the environment (passed to control, which keeps
# it out of the sandbox: the proxy sets it on the model API's requests).
# EGRESS_PROBE=1 adds a prompt that searches and fetches (allowed:
# example.com), and prints the egress proxy's decisions. IMAGE picks the
# image, PROXY_IMAGE the egress proxy's (default: control's). MODEL sets the
# spec's model (default: "default"), which the session must then report
# as its model.
set -euo pipefail

HERE=$(cd "$(dirname "$0")/../.." && pwd)
PORT=${PORT:-8197}
WORK=$(mktemp -d)
BASE=http://127.0.0.1:$PORT

if [ -n "${MISTRAL_API_KEY:-}" ]; then VAR=MISTRAL_API_KEY
else echo "set MISTRAL_API_KEY" >&2; exit 1; fi

"$HERE/_build/default/sandbox/control/control.exe" --port "$PORT" --state-dir "$WORK/state" \
  ${IMAGE:+--image "vibe=$IMAGE"} ${PROXY_IMAGE:+--proxy-image "$PROXY_IMAGE"} > "$WORK/out" 2> "$WORK/log" &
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

# f2n0myx4: once control has Vibe's list, a model outside it is refused
# (400, naming those Vibe runs) before anything is made.
for _ in $(seq 100); do
  [ "$(curl -s -H @"$AUTH" "$BASE/v1/info" | jq -r '.agents[] | select(.name == "vibe") | .modelsSource')" = api ] && break
  sleep 0.2
done
if [ "$(curl -s -H @"$AUTH" "$BASE/v1/info" | jq -r '.agents[] | select(.name == "vibe") | .modelsSource')" = api ]; then
  code=$(curl -s -o "$WORK/refused" -w '%{http_code}' -X PUT -H @"$AUTH" -H 'content-type: application/json' \
    --data "$(jq -cn '{agent: "vibe", mode: "relay", model: "not-a-vibe-model", maxLifetime: "PT1H"}')" "$BASE/v1/sandboxes/smoke%2F$$-unlisted")
  if [ "$code" = 400 ] && grep -q 'mistral-large-4-0' "$WORK/refused"; then echo "a model outside Vibe's list: refused"
  else
    echo "a model outside Vibe's list: $code $(head -c 300 "$WORK/refused")" >&2
    # Made after all: removed before leaving (cleanup knows only $ID).
    UNLISTED=$(jq -r '.id // empty' "$WORK/refused" 2> /dev/null)
    [ -n "$UNLISTED" ] && curl -s -o /dev/null -X DELETE -H @"$AUTH" "$BASE/v1/sandboxes/$UNLISTED"
    exit 1
  fi
else
  echo "control has no list for vibe after 20 s: the refusal of an unlisted model is not checked"
fi

# The API key is injectable: control keeps it, so the sandbox must be
# allowlist and hold a placeholder.
SPEC=$(jq -cn --arg var "$VAR" --arg model "${MODEL:-default}" '{agent: "vibe", mode: "relay", model: $model, labels: {"smoke": "1"},
  secrets: {($var): {from: "control"}}, maxLifetime: "PT1H",
  egress: {allow: ["example.com"], require: "allowlist"}}')
body=$(curl -s -X PUT -H @"$AUTH" -H 'content-type: application/json' \
  --data "$SPEC" "$BASE/v1/sandboxes/smoke%2F$$")
ID=$(jq -r .id <<< "$body")
[ "$(jq -r .state <<< "$body")" = running ] || { echo "create failed: $body" >&2; exit 1; }
echo "sandbox $ID (vibe, relay mode, egress $(jq -r .egress <<< "$body"))"
# Compared, never printed.
HELD=$(podman exec --user agent "$ID" printenv MISTRAL_API_KEY)
[ "$(jq -r .egress <<< "$body")" = allowlist ] && [ "${#HELD}" = 32 ] && [ "$HELD" != "$MISTRAL_API_KEY" ] \
  || { echo "FAIL: the sandbox holds no placeholder, or is not allowlist" >&2; exit 1; }
unset HELD
echo "the sandbox holds a placeholder; control's proxy sets the credential"
podman container exists "abscind-proxy-$PROXY_ID" || echo "WARNING: no proxy abscind-proxy-$PROXY_ID: its log will be missing"

status=0
EXPECT_MODEL=$([ "${MODEL:-default}" = default ] || echo "$MODEL") "$HERE/_build/default/sandbox/test/claude_smoke.exe" "$PORT" "$AUTH" "$ID" ${EGRESS_PROBE:+egress} || status=$?
# busy (pt6w50dr), as in claude_smoke.sh: an idle Vibe must read false with
# no foreign process; anything listed is a resident helper to add to
# agentd's list for vibe (with this output as its evidence) or work left
# running.
echo "--- busy, idle after the turn:"
curl -s -H @"$AUTH" "$BASE/v1/sandboxes/$ID/busy" | jq -c .
jq -cn --rawfile t "$WORK/state/$ID/token" '{status: {token: ($t | rtrimstr("\n"))}}' \
  | podman exec -i "$ID" timeout -s KILL 5 agentd attach | jq -c '.status | {settled, processes, foreign}'
echo "--- the processes in the sandbox (pid, ppid, user, args):"
podman exec "$ID" ps -eo pid,ppid,user,args
echo "--- the egress proxy's decisions (allowed: $(curl -s -H @"$AUTH" "$BASE/v1/sandboxes/$ID" | jq -c .egressAllow)):"
podman logs "abscind-proxy-$PROXY_ID" 2>&1 | grep -E 'allow|refuse|fail|terminate|: [A-Z]+ /' | sed -e 's/^.*\] *//' -e 's/ from [^ ]*:[0-9]*//' | sort | uniq -c
echo "--- the sandbox's problems (control follows the proxy's log: waiting up to 20 s for any):"
for _ in $(seq 40); do
  problems=$(curl -s -H @"$AUTH" "$BASE/v1/sandboxes/$ID" | jq -c '.problems[] | {key, count, message}')
  [ -n "$problems" ] && break; sleep 0.5
done
echo "${problems:-none}"
# tpp7p5ax: Vibe's managed-config fetch goes to loopback, not chat.mistral.ai.
if grep -q 'chat\.mistral\.ai' <<< "$problems"; then
  echo "FAIL: Vibe still tries chat.mistral.ai (VIBE_VIBE_BASE_URL)" >&2; exit 1
fi
echo "--- the models in Vibe's catalog (f2n0myx4: VIBE_ACTIVE_MODEL takes these, and Vibe's own):"
podman exec --user agent "$ID" sh -c 'python3 -c "import json, sys
for e in json.load(open(sys.argv[1])).values():
    for m in (e.get(\"payload\") or {}).get(\"models\", []):
        print(json.dumps({k: m.get(k) for k in (\"id\", \"aliases\", \"recommended\")}))" ~/.vibe/model_catalog_cache.json' 2>&1 || true
echo "--- control's models for vibe (from its credential):"
curl -s -H @"$AUTH" "$BASE/v1/info" \
  | jq -c '.agents[] | select(.name == "vibe") | {modelsSource, models: [.models[].id]}'
if [ $status -ne 0 ]; then
  echo "--- the sandbox's log (agentd, adapter):"
  curl -s -H @"$AUTH" "$BASE/v1/sandboxes/$ID/logs?tail=60"
fi
exit $status

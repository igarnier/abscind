#!/usr/bin/env bash
# End-to-end check of the control plane's v1 API against real Podman, with
# mock sandboxes. Needs the images (built by the pipeline) and a built
# control (./opam-exec dune build). Uses its own state directory and port,
# and removes what it creates.
set -euo pipefail

HERE=$(cd "$(dirname "$0")/../.." && pwd)
# The images checked, each control's default unless the variable says
# otherwise: Claude's, which the mock sandboxes run from too, and Vibe's.
IMAGE=${IMAGE:-localhost/abscind-agent-claude:latest}
VIBE_IMAGE=${VIBE_IMAGE:-localhost/abscind-agent-vibe:latest}
# And the egress proxy's, the same way.
PROXY_IMAGE=${PROXY_IMAGE:-localhost/abscind-proxy:latest}
CONTROL=$HERE/_build/default/sandbox/control/control.exe
PORT=${PORT:-8199}
WORK=$(mktemp -d)
SOCK=${XDG_RUNTIME_DIR:-/tmp}/abscind-api-check-$$.sock
BASE=http://127.0.0.1:$PORT
RUN=$$

fail() { echo "FAIL: $*" >&2; exit 1; }
pass() { echo "ok   $*"; }
# Whether the input has a line matching grep's arguments, and that it has none.
# Both read it whole first: "command | grep -q" ends at its first match, the
# command is then cut off (SIGPIPE), and under pipefail the line is false
# though the text is there (wwfc1ycc). "command | lacks X || fail" also fails
# when the command does, and when grep refuses the pattern (its status 2).
has() { local text; text=$(cat); grep -q "$@" <<< "$text"; }
lacks() { local r=0; has "$@" || r=$?; [ "$r" = 1 ]; }
ms() { date +%s%3N; }

# A fake credential in control's environment, for {"from": "control"}.
# A transfer's file a crash left: control removes it at startup (rypn4hjq).
mkdir -m 700 -p "$WORK/state/transfer" && touch "$WORK/state/transfer/export-planted"
# Control's podman: the real one, except for the commands whose arguments
# match a line (an extended regular expression) of one of these files:
# - $WORK/podman-fails: it fails;
# - $WORK/podman-hangs: it does nothing, and does not end;
# - $WORK/podman-after: it does its work, and does not end.
# The checks themselves use the real one.
mkdir "$WORK/bin"
cat > "$WORK/bin/podman" << WRAPPER
#!/usr/bin/env bash
matches() {
  [ -e "$WORK/podman-\$1" ] || return 1
  while IFS= read -r p; do [[ "\${*:2}" =~ \$p ]] && return 0; done < "$WORK/podman-\$1"
  return 1
}
if matches fails "\$@"; then echo "Error: the check makes this fail" >&2; exit 125; fi
if matches hangs "\$@"; then exec sleep 600; fi
if matches after "\$@"; then "$(command -v podman)" "\$@"; exec sleep 600; fi
exec "$(command -v podman)" "\$@"
WRAPPER
chmod +x "$WORK/bin/podman"
# Only what control and podman need of the caller's environment: a real
# credential there (any agent's, those to come included) must not reach
# control, which would use it (k07w93bc). Every control here starts with it.
CLEAN_ENV=(env -i PATH="$WORK/bin:$PATH" HOME="$HOME" USER="$(id -un)")
for v in XDG_RUNTIME_DIR DBUS_SESSION_BUS_ADDRESS TMPDIR; do [ -z "${!v:-}" ] || CLEAN_ENV+=("$v=${!v}"); done
# CONTROL_IMAGE and CONTROL_PROXY_IMAGE: other images, for the checks at the end.
start_control() { # sets PID; its log goes on across restarts
  "${CLEAN_ENV[@]}" ANTHROPIC_API_KEY=fake-api-key \
    "$CONTROL" --port "$PORT" --socket "$SOCK" --state-dir "$WORK/state" --max-import 4096 --max-export 3000000 \
    --transfer-deadline 15 --transfer-idle 3 --podman-deadline "${PODMAN_DEADLINE:-60}" --image "claude=${CONTROL_IMAGE:-$IMAGE}" --image "vibe=$VIBE_IMAGE" --proxy-image "${CONTROL_PROXY_IMAGE:-$PROXY_IMAGE}" > "$WORK/out" 2>> "$WORK/log" &
  PID=$!
}
control_ready() { for _ in $(seq 50); do [ -s "$WORK/state/token" ] && grep -q API "$WORK/out" && break; sleep 0.1; done; }
start_control
cleanup() {
  # Every step, whatever the previous ones did: under set -e a failing
  # one would end the trap and leave the rest behind.
  set +e
  # Podman well again, or the deletions below would meet the last check's.
  rm -f "$WORK/podman-fails" "$WORK/podman-hangs" "$WORK/podman-after"
  # A client a check stopped (SIGSTOP), by the pid it started.
  for p in ${STOPPED:-}; do kill -CONT "$p" 2> /dev/null; kill "$p" 2> /dev/null; done
  for id in ${CREATED:-}; do curl -s -o /dev/null -X DELETE -H @"$AUTH" "$BASE/v1/sandboxes/$id" || true; done
  [ -n "${EVENTS:-}" ] && kill $EVENTS 2> /dev/null || true
  kill $PID 2> /dev/null || true
  wait $PID 2> /dev/null || true
  podman volume rm -f ${KEPT:-} > /dev/null 2>&1 || true
  [ -n "${OLD_IMAGE:-}" ] && podman rmi -f "$OLD_IMAGE" > /dev/null 2>&1 || true
  [ -n "${NEW_IMAGE:-}" ] && podman rmi -f "$NEW_IMAGE" > /dev/null 2>&1 || true
  [ -n "${MUTE_IMAGE:-}" ] && podman rmi -f "$MUTE_IMAGE" > /dev/null 2>&1 || true
  [ -n "${UNSAID_IMAGE:-}" ] && podman rmi -f "$UNSAID_IMAGE" > /dev/null 2>&1 || true
  [ -n "${BIG_IMAGE:-}" ] && podman rmi -f "$BIG_IMAGE" > /dev/null 2>&1 || true
  # Volumes of this run's keys a failed creation kept (control keeps them).
  podman volume ls --format json 2> /dev/null \
    | jq -r --arg run "check/$RUN/" '.[] | select((.Labels["abscind.key"] // "") | startswith($run)) | .Name' \
    | xargs -r podman volume rm -f > /dev/null 2>&1 || true
  # This control's egress proxy, its network out and any sandbox network
  # a failed creation left.
  if [ -n "${PROXY_ID:-}" ]; then
    podman network ls --filter "label=abscind.egress-of=$PROXY_ID" --format '{{.Name}}' \
      | while read -r n; do podman network disconnect -f "$n" "abscind-proxy-$PROXY_ID" > /dev/null 2>&1; podman network rm "$n" > /dev/null 2>&1; done || true
    podman rm -f -t 1 "abscind-proxy-$PROXY_ID" > /dev/null 2>&1 || true
    podman network rm "abscind-proxy-$PROXY_ID" > /dev/null 2>&1 || true
  fi
  rm -rf "$WORK" "$SOCK"
}
trap cleanup EXIT
control_ready
TOKEN=$(cat "$WORK/state/token")
# The token as control writes it for curl (-H @FILE): never on a command
# line, where other local users could read it (B5).
AUTH=$WORK/state/token-header
# The proxy's id, as control derives it from its state directory.
PROXY_ID=$(printf 'proxy\0%s' "$(realpath "$WORK/state")" | b2sum -l 256 | cut -c1-12)
PROXY=abscind-proxy-$PROXY_ID

# One control per state directory.
if "${CLEAN_ENV[@]}" "$CONTROL" --port 0 --state-dir "$WORK/state" > /dev/null 2>&1; then fail "a second control started"; fi
pass "a second control on the same state directory refuses to start"

# Bounds of 0 or less, or not a number: usage errors (124), before anything
# starts. A state directory of its own, so that the lock is not the reason.
for flag in --podman-deadline=0 --podman-deadline=inf --transfer-idle=0 --transfer-idle=-1 --transfer-idle=nan --transfer-deadline=0 --transfer-deadline=inf \
  --max-import=0 --max-export=-1; do
  code=0; "${CLEAN_ENV[@]}" "$CONTROL" --port 0 --state-dir "$WORK/state-flags" "$flag" > /dev/null 2> "$WORK/usage" || code=$?
  [ "$code" = 124 ] && grep -q "^control: option '${flag%%=*}'" "$WORK/usage" || fail "$flag: exit $code, $(cat "$WORK/usage")"
done
# An agent's image: the agent named, once (jkh0k977).
for flags in "--image=localhost/x" "--image=nobody=localhost/x" "--image=claude=" "--image=claude=-x" "--image=claude=localhost/x --image=claude=localhost/y"; do
  code=0; "${CLEAN_ENV[@]}" "$CONTROL" --port 0 --state-dir "$WORK/state-flags" $flags > /dev/null 2> "$WORK/usage" || code=$?
  [ "$code" = 124 ] && grep -q -- '--image' "$WORK/usage" || fail "$flags: exit $code, $(cat "$WORK/usage")"
done
[ ! -e "$WORK/state-flags" ] || fail "a usage error made the state directory"
pass "transfer bounds that are not above 0, and an image without its agent, are refused at start"

# call METHOD PATH [BODY]: sets $status and $body.
call() {
  local args=(-s -o "$WORK/body" -w '%{http_code}' -X "$1" -H @"$AUTH")
  [ $# -ge 3 ] && args+=(-H 'content-type: application/json' --data "$3")
  status=$(curl "${args[@]}" "$BASE$2")
  body=$(cat "$WORK/body")
}
expect() { [ "$status" = "$1" ] || fail "$2: status $status, expected $1: $body"; pass "$2"; }

# Access.
status=$(curl -s -o /dev/null -w '%{http_code}' "$BASE/v1/sandboxes")
[ "$status" = 401 ] || fail "no token: $status"; pass "no token: 401"
status=$(curl -s -o /dev/null -w '%{http_code}' -H "authorization: Bearer nope" "$BASE/v1/sandboxes")
[ "$status" = 401 ] || fail "wrong token: $status"; pass "wrong token: 401"
status=$(curl -s -o /dev/null -w '%{http_code}' -X PUT -H @"$AUTH" \
  -H 'content-type: text/plain' --data '{}' "$BASE/v1/sandboxes/check%2Fx")
[ "$status" = 415 ] || fail "text body: $status"; pass "text body: 415"
status=$(curl -s -o /dev/null -w '%{http_code}' -H @"$AUTH" -H 'host: evil.example' "$BASE/v1/sandboxes")
[ "$status" = 403 ] || fail "foreign Host: $status"; pass "foreign Host: 403"
# The page (S4b): served without a credential, static, the token nowhere
# in it; it takes the token from its URL's fragment and sends it as
# Authorization. No cookie: the token as a cookie is refused, and the
# cookie earlier versions set is cleared.
# The URL through a config file and the token through grep -f: nothing
# with the token on a command line (B5); printf is the shell's own.
printf 'url = "%s/?token=%s"\n' "$BASE" "$TOKEN" > "$WORK/page.curl"
curl -s -D "$WORK/headers" -o "$WORK/page" -K "$WORK/page.curl" > /dev/null
head -1 "$WORK/headers" | has ' 200' || fail "the page: $(head -1 "$WORK/headers")"
grep -qF -f "$WORK/state/token" "$WORK/page" "$WORK/headers" && fail "the token in the page or its headers"
grep -qi '^set-cookie: abscind_control=; Max-Age=0' "$WORK/headers" || fail "the old cookie, not cleared: $(cat "$WORK/headers")"
CSP=$(grep -i '^content-security-policy:' "$WORK/headers" | tr -d '\r')
for d in "default-src 'none'" "connect-src 'self'" "frame-ancestors 'none'" "base-uri 'none'"; do
  grep -qF "$d" <<< "$CSP" || fail "the page's policy has no $d: $CSP"
done
# Its script and style, and nothing else, by hash.
HASHES=$(python3 -I - "$WORK/page" << 'PY'
import sys, hashlib, base64
s = open(sys.argv[1], encoding="utf-8").read()
for tag in ("script", "style"):
    i = s.index("<%s>" % tag) + len(tag) + 2; j = s.index("</%s>" % tag, i)
    print("%s-src 'sha256-%s'" % (tag, base64.b64encode(hashlib.sha256(s[i:j].encode()).digest()).decode()))
PY
)
while read -r d; do grep -qF "$d;" <<< "$CSP" || fail "the page's policy, not its own $d: $CSP"; done <<< "$HASHES"
printf 'cookie: abscind_control=%s\n' "$TOKEN" > "$WORK/cookie"
status=$(curl -s -o /dev/null -w '%{http_code}' -H @"$WORK/cookie" -H 'sec-fetch-site: same-origin' "$BASE/v1/info")
[ "$status" = 401 ] || fail "the token as a cookie: $status"
status=$(curl -s -o /dev/null -w '%{http_code}' -H @"$AUTH" -H 'origin: http://127.0.0.1:7777' "$BASE/v1/info")
[ "$status" = 200 ] || fail "Bearer with an Origin: $status"
pass "the page: no credential to load, no token in it, its own script only, never framed; no cookie"
# 23t17pky: control's output, redirected to a file, says where the token is,
# never the token (it goes in full only to a terminal).
grep -qF -f "$WORK/state/token" "$WORK/out" "$WORK/log" && fail "the token in control's output, redirected to a file"
grep -qF "#token=TOKEN, the token in $WORK/state/token" "$WORK/out" || fail "control's page line: $(grep 'page at' "$WORK/out")"
pass "control's output to a file: where its token is, not the token"

# Info: egress is known before creating anything.
call GET /v1/info; expect 200 "info"
[ "$(jq -r .egress <<< "$body")" = hosts ] || fail "info egress: $body"; pass "info reports egress: hosts"
[ "$(jq -c .credentials <<< "$body")" = '["ANTHROPIC_API_KEY"]' ] || fail "control has a credential of the caller's: $(jq -c .credentials <<< "$body")"
pass "control has the fake credential only, whatever the caller's environment"
# The agents and their models (ja0m2z73). Control's credential here is a
# fake: the model API refuses it, so claude offers its aliases.
[ "$(jq -c '.agents[] | select(.name == "claude") | [.models[0].id, .defaultModel, .injectable, .modelHosts]' <<< "$body")" \
  = '["default","default",["CLAUDE_CODE_OAUTH_TOKEN"],["api.anthropic.com"]]' ] \
  && [ "$(jq -r '.agents[] | select(.name == "claude") | .modelsSource' <<< "$body")" = aliases ] \
  && [ "$(jq -c '.agents[] | select(.name == "vibe") | [.models[0].id, .defaultModel, .injectable, .modelHosts]' <<< "$body")" \
  = '["default","default",["MISTRAL_API_KEY"],["api.mistral.ai"]]' ] \
  && [ "$(jq -r '.agents[] | select(.name == "vibe") | .modelsSource' <<< "$body")" = aliases ] \
  && [ "$(jq -c '.agents[] | select(.name == "mock") | [.models, .modelsSource]' <<< "$body")" = '[null,null]' ] \
  || fail "info agents: $(jq -c .agents <<< "$body")"
pass "info lists the agents, their models (aliases without a working credential)"
# Control and the image speak the same interface (agent/PROTOCOL); an
# image labelled with another, or with none, is refused with a reason.
[ "$(jq -r .protocol <<< "$body")" = "$(tr -d '\n ' < "$HERE/agent/PROTOCOL")" ] \
  && [ "$(jq -r .imageProtocol <<< "$body")" = "$(jq -r .protocol <<< "$body")" ] || fail "info protocol: $body"
# Each agent's own image; the mock's is Claude's, which is also the one at the top.
[ "$(jq -c '[.agents[] | [.name, .image, .imageExists, .imageProtocol == $p]]' --arg p "$(jq -r .protocol <<< "$body")" <<< "$body")" \
  = "$(jq -cn --arg c "$IMAGE" --arg v "$VIBE_IMAGE" '[["claude", $c, true, true], ["vibe", $v, true, true], ["mock", $c, true, true]]')" ] \
  && [ "$(jq -c '[.image, .imageExists]' <<< "$body")" = "$(jq -cn --arg c "$IMAGE" '[$c, true]')" ] || fail "the agents' images: $body"
pass "info gives each agent's image"
# The egress proxy's image too, with its own number (agent/PROXY_PROTOCOL).
[ "$(jq -c .proxy <<< "$body")" = "$(jq -cn --arg i "$PROXY_IMAGE" --arg n "$(tr -d '\n ' < "$HERE/agent/PROXY_PROTOCOL")" \
  '{image: $i, imageExists: true, protocol: $n, imageProtocol: $n}')" ] || fail "info proxy: $(jq -c .proxy <<< "$body")"
# 5x53akcw: in an image, DIR/apt-updated gives one line per suite of
# debian.sources, "host archive suite date" (its Release's Date, UTC), and
# debian.sources names no snapshot (the base's comments, which named a state
# the image is not in). Prints "apt-updated" when so, what is wrong if not.
APT_UPDATED='d=$1
  suites=$(sed -n "s/^Suites: //p" /etc/apt/sources.list.d/debian.sources | wc -w)
  lines=$(grep -v "^#" "$d/apt-updated")
  bad=$(echo "$lines" | grep -Evx "[^ ]+ [^ ]+ [^ ]+ [0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z")
  if [ -n "$bad" ]; then echo "malformed: $bad"
  elif [ "$(echo "$lines" | wc -l)" != "$suites" ]; then echo "$(echo "$lines" | wc -l) lines for $suites suites: $lines"
  elif grep -q snapshot.debian.org /etc/apt/sources.list.d/debian.sources; then echo "debian.sources names a snapshot"
  else echo apt-updated; fi'
# What is in it: the commands control runs there, the proxy, and nothing of
# an agent's; its Debian packages recorded, and true.
PCONTENT=$(podman run --rm --network none --entrypoint sh "$PROXY_IMAGE" -c '
  for c in sh timeout getent git python3 node claude vibe vibe-acp agentd claude_adapter mock_adapter curl; do
    command -v $c > /dev/null && echo "$c"; done
  [ -x /opt/abscind/abscind-proxy ] && echo abscind-proxy
  dpkg-query -W -f "\${Package}=\${Version}\n" | sort | cmp -s - /opt/abscind/apt-versions && echo packages
  sh -c "$0" sh /opt/abscind; true' "$APT_UPDATED" 2>&1) \
  || fail "the proxy's image: $PCONTENT"
[ "$(tr '\n' ' ' <<< "$PCONTENT")" = "sh timeout getent abscind-proxy packages apt-updated " ] || fail "in the proxy's image: $PCONTENT"
pass "the proxy's image: its interface, what control runs in it, nothing of an agent's"
# Not named localhost/abscind-*: control would list it as one of the
# pipeline's images.
OLD_IMAGE="localhost/check-old-interface:$RUN"
for label in 0 ""; do
  printf 'FROM %s\nLABEL abscind.protocol=%s\n' "$IMAGE" "$label" \
    | podman build -q -t "$OLD_IMAGE" -f - > /dev/null || fail "building an image with another interface"
  call PUT "/v1/sandboxes/check%2F$RUN%2Fold" "$(jq -cn --arg img "$OLD_IMAGE" '{agent: "mock", image: $img}')"
  expect 400 "an image speaking interface '$label'"
  [ "$(jq -r .reason <<< "$body")" = image_incompatible ] && jq -r .error <<< "$body" | has "interface $(jq -r .protocol <<< "$(curl -s -H @"$AUTH" "$BASE/v1/info")")" \
    || fail "the refusal: $body"
done
podman rmi -f "$OLD_IMAGE" > /dev/null
pass "an image of another interface is refused, naming both"
# B3: each agent's image says what it was built from (control reads none of
# it), and which agents it has; it has its own agent and nothing of the other's
# (jkh0k977); and its records of packages are true (a package step after the
# line that writes them would make them stale).
lbl() { podman image inspect --format "{{index .Config.Labels \"$2\"}}" "$1"; }
agent_image() { # IMAGE AGENT OTHER, the files of its agent, those of the other's
  local i=$1 own other apt recorded actual
  grep -Eqx '[0-9a-f]{40}|unrecorded' <<< "$(lbl "$i" abscind.commit)" \
    && grep -Eqx '[0-9a-f]{40}|unrecorded' <<< "$(lbl "$i" abscind.opam-repository)" \
    && grep -Eqx '[^@ ]+@sha256:[0-9a-f]{64}|unrecorded' <<< "$(lbl "$i" abscind.opam-base)" \
    && grep -Eqx '[^@ ]+@sha256:[0-9a-f]{64}|unrecorded' <<< "$(lbl "$i" abscind.debian-base)" \
    && grep -Eqx '[0-9]+(\.[0-9]+)+|unrecorded' <<< "$(lbl "$i" "abscind.$2-version")" \
    && [ "$(lbl "$i" abscind.agents)" = "$2,mock" ] && [ -z "$(lbl "$i" "abscind.$3-version")" ] \
    || fail "the labels of $2's image: $(podman image inspect --format '{{json .Config.Labels}}' "$i")"
  own=$(podman run --rm --network none --entrypoint sh "$i" -c 'for f in "$@"; do [ -e "$f" ] || echo "$f"; done' sh /opt/agent/bin/agentd /opt/agent/bin/mock_adapter $4 2>&1) \
    || fail "podman run $i: $own"
  [ -z "$own" ] || fail "$2's image lacks $own"
  other=$(podman run --rm --network none --entrypoint sh "$i" -c 'for f in "$@"; do [ ! -e "$f" ] || echo "$f"; done' sh $5 2>&1) || fail "podman run $i: $other"
  [ -z "$other" ] || fail "$2's image has $3's $other"
  apt=$(podman run --rm --network none --entrypoint sh "$i" -c \
    'cat /opt/agent/apt-versions; echo ----; dpkg-query -W -f "\${Package}=\${Version}\n" | sort; echo ----; wc -l < /opt/agent/apt-versions-build' 2>&1) \
    || fail "the packages of $2's image: $apt"
  recorded=$(awk '/^----$/ {n++; next} n == 0' <<< "$apt"); actual=$(awk '/^----$/ {n++; next} n == 1' <<< "$apt")
  grep -q '^git=' <<< "$recorded" && grep -q '^ca-certificates=' <<< "$recorded" || fail "apt-versions lists no git or ca-certificates: $apt"
  [ "$recorded" = "$actual" ] || fail "apt-versions differs from dpkg-query in $2's image: $(diff <(echo "$recorded") <(echo "$actual") | head -5)"
  [ "$(awk '/^----$/ {n++; next} n == 2' <<< "$apt")" -gt 0 ] || fail "an empty /opt/agent/apt-versions-build"
  updated=$(podman run --rm --network none --entrypoint sh "$i" -c "$APT_UPDATED" sh /opt/agent 2>&1)
  [ "$updated" = apt-updated ] || fail "/opt/agent/apt-updated in $2's image: $updated"
  pass "$2's image: commit $(lbl "$i" abscind.commit | cut -c1-12), $2 $(lbl "$i" "abscind.$2-version"), nothing of $3's, $(wc -l <<< "$recorded") Debian packages recorded and true, each archive's state in apt-updated"
}
CLAUDE_FILES="/opt/agent/bin/claude /opt/agent/bin/claude_adapter"
VIBE_FILES="/opt/agent/bin/vibe-acp /opt/agent/bin/vibe /opt/agent/vibe-venv /opt/agent/python /opt/agent/python-version /opt/agent/vibe-version /opt/agent/vibe-versions /opt/agent/apt-versions-vibe"
agent_image "$IMAGE" claude vibe "$CLAUDE_FILES" "$VIBE_FILES"
agent_image "$VIBE_IMAGE" vibe claude "$VIBE_FILES" "$CLAUDE_FILES"
# Vibe's own records: its version, its CPython, the package closure.
VREC=$(podman run --rm --network none --entrypoint sh "$VIBE_IMAGE" -c 'cat /opt/agent/vibe-version /opt/agent/python-version && head -1 /opt/agent/vibe-versions' 2>&1) || fail "Vibe's records: $VREC"
grep -Eqx '[0-9]+(\.[0-9]+)+' <<< "$(sed -n 1p <<< "$VREC")" && sed -n 2p <<< "$VREC" | has 'cpython-3\.' && [ -n "$(sed -n 3p <<< "$VREC")" ] || fail "Vibe's records: $VREC"
[ "$(lbl "$VIBE_IMAGE" abscind.vibe-version)" = "$(sed -n 1p <<< "$VREC")" ] || [ "$(lbl "$VIBE_IMAGE" abscind.vibe-version)" = unrecorded ] \
  || fail "Vibe's label is not its version: $VREC"
pass "Vibe recorded: $(sed -n 1p <<< "$VREC"), $(sed -n 2p <<< "$VREC")"

# An image without the spec's agent is refused, either way; one that does not
# say which agents it has is taken (interface 2), and so is the mock on Vibe's.
for pair in "vibe $IMAGE" "claude $VIBE_IMAGE"; do
  call PUT "/v1/sandboxes/check%2F$RUN%2Flacks" "$(jq -cn --arg a "${pair%% *}" --arg i "${pair#* }" '{agent: $a, image: $i}')"
  expect 400 "${pair%% *} from the other agent's image"
  [ "$(jq -r .reason <<< "$body")" = image_lacks_agent ] && jq -r .why <<< "$body" | has "the ${pair%% *} agent needs" || fail "the refusal: $body"
done
# A label that Podman cannot read is not an absent one.
for l in abscind.agents abscind.protocol; do
  echo "^image inspect .*$l" > "$WORK/podman-fails"
  call PUT "/v1/sandboxes/check%2F$RUN%2Flacks" "$(jq -cn --arg i "$IMAGE" '{agent: "vibe", image: $i}')"
  rm "$WORK/podman-fails"; expect 500 "$l cannot be read"
  jq -r .error <<< "$body" | has "reading the label $l" || fail "it does not say so: $body"
done
UNSAID_IMAGE="localhost/check-unsaid:$RUN"
printf 'FROM %s\nLABEL abscind.agents=\n' "$VIBE_IMAGE" | podman build -q -t "$UNSAID_IMAGE" -f - > /dev/null || fail "building an image that does not say its agents"
for i in "$UNSAID_IMAGE" "$VIBE_IMAGE"; do
  call PUT "/v1/sandboxes/check%2F$RUN%2Fmock" "$(jq -cn --arg i "$i" '{agent: "mock", image: $i}')"; expect 201 "the mock from $i"
  MOCK=$(jq -r .id <<< "$body"); CREATED="$MOCK"
  call DELETE "/v1/sandboxes/$MOCK"; expect 204 "delete it"; CREATED=""
done
podman rmi -f "$UNSAID_IMAGE" > /dev/null; UNSAID_IMAGE=""
pass "an image that lacks the agent is refused, saying why; one that says nothing is taken"

# Images.
call GET /v1/images; expect 200 "list images"
# The images checked are among them, by their ids, with their agents.
for i in "$IMAGE|claude" "$VIBE_IMAGE|vibe"; do
  jq -e --arg a "${i#*|}" --arg id "$(podman image inspect --format '{{.Id}}' "${i%|*}")" \
    '[.images[] | select(.id == $id) | .agents] | length > 0 and all(. == [$a, "mock"])' <<< "$body" > /dev/null \
    || fail "${i%|*} is not listed, or not with its agents: $body"
done
jq -e --arg id "$(podman image inspect --format '{{.Id}}' "$PROXY_IMAGE")" '[.images[] | select(.id == $id)] == []' <<< "$body" > /dev/null \
  || fail "the egress proxy's image is listed: $body"
pass "the egress proxy's image is not among the sandboxes'"
call PUT "/v1/sandboxes/check%2F$RUN%2Fproxy" "$(jq -cn --arg img "$PROXY_IMAGE" '{agent: "mock", image: $img}')"
expect 400 "a sandbox from the egress proxy's image"
[ "$(jq -r .reason <<< "$body")" = image_incompatible ] || fail "the refusal: $body"
# Relay mode needs an image with agentd relay (RELAY_IMAGE, e.g. a dev build).
RELAY_IMAGE=${RELAY_IMAGE:-$IMAGE}

# Events, from before the first creation: the stream, filtered on this run.
curl -sN -H @"$AUTH" "$BASE/v1/events?label=check.run=$RUN" > "$WORK/events" &
EVENTS=$!
sleep 1

# Create, idempotently.
SPEC=$(jq -cn --arg img "$IMAGE" --arg run "$RUN" '{image: $img, agent: "mock",
  labels: {"check.run": $run, "check.name": "one"},
  env: {GIT_AUTHOR_NAME: "checker"},
  secrets: {MODEL_KEY: {value: "env-secret"}, FILE_KEY: {value: "file-secret", as: "file"},
            ANTHROPIC_API_KEY: {from: "control"}},
  resources: {memory: "1g", pids: 256}, maxLifetime: "PT1H",
  egress: {allow: ["Example.COM", "*.example.org:8443"]}}')
call PUT "/v1/sandboxes/check%2F$RUN%2Fone" "$SPEC"; expect 201 "create"
ID=$(jq -r .id <<< "$body"); CREATED="$ID"
[ "$(jq -r .key <<< "$body")" = "check/$RUN/one" ] || fail "key: $body"
[ "$(jq -r .state <<< "$body")" = running ] || fail "state: $body"
[ "$(jq -r .expiresAt <<< "$body")" != null ] || fail "expiresAt: $body"
[ "$(jq -r '.labels["check.name"]' <<< "$body")" = one ] || fail "labels: $body"
[ "$(jq -r '.labels | keys | map(select(startswith("abscind."))) | length' <<< "$body")" = 0 ] || fail "our labels leak: $body"
[ "$(jq -r .volumesReused <<< "$body")" = false ] || fail "volumesReused: $body"
# Its own egress: allowlist, since it reaches no model API host.
# A mock given a model credential from control holds it: not allowlist (S3).
[ "$(jq -r .egress <<< "$body")" = hosts ] || fail "record egress: $body"
[ "$(jq -c .egressAllow <<< "$body")" = '["*.example.org:8443","example.com"]' ] || fail "record egressAllow: $body"
[ "$(jq -c .problems <<< "$body")" = '[]' ] || fail "record problems: $body"
# abscind's CA (egress stage b): made by control, its key private, and
# given only to sandboxes whose credential control keeps: not to this one.
CA="$WORK/state/egress/ca"
[ -f "$CA/ca.pem" ] && [ "$(stat -c %a "$CA/ca.key")" = 600 ] || fail "the CA: $(ls -l "$CA" 2>&1)"
openssl x509 -in "$CA/ca.pem" -noout -ext nameConstraints 2> /dev/null | has 'DNS:api.anthropic.com' \
  && openssl x509 -in "$CA/ca.pem" -noout -ext nameConstraints 2> /dev/null | has 'DNS:api.mistral.ai' \
  || fail "the CA's name constraint"
podman exec "$ID" sh -c 'echo "${NODE_EXTRA_CA_CERTS:-}"; ls /etc/abscind 2> /dev/null; true' | lacks . || fail "the CA in a sandbox"
pass "abscind's CA: made, its key 0600, name-constrained, in no sandbox yet"
# Resuming gives the snapshot too: what exists now, then synced.
sleep 1
LATEST=$(grep '^id: ' "$WORK/events" | tail -1 | cut -c5-)
timeout 2 curl -sN -H @"$AUTH" -H "last-event-id: $LATEST" \
  "$BASE/v1/events?label=check.run=$RUN" > "$WORK/resumed" || true
[ "$(grep '^data: ' "$WORK/resumed" | head -2 | cut -c7- | jq -r .event | tr '\n' ' ')" = "snapshot synced " ] \
  && [ "$(grep -m1 '^data: ' "$WORK/resumed" | cut -c7- | jq -r .sandbox.state)" = running ] \
  || fail "resumed snapshot: $(cat "$WORK/resumed")"
pass "a resumed stream starts with the snapshot"
call PUT "/v1/sandboxes/check%2F$RUN%2Fone" "$SPEC"; expect 200 "same PUT again"
[ "$(jq -r .id <<< "$body")" = "$ID" ] || fail "another id: $body"
call PUT "/v1/sandboxes/check%2F$RUN%2Fone" "$(jq -c '.labels["check.name"] = "changed"' <<< "$SPEC")"
expect 409 "same key, other spec"
[ "$(jq -r .sandbox.id <<< "$body")" = "$ID" ] || fail "409 without the record: $body"; pass "409 carries the record"

# Inside: env, secrets, limits.
[ "$(podman exec "$ID" printenv GIT_AUTHOR_NAME)" = checker ] || fail "env"; pass "env"
[ "$(podman exec "$ID" printenv MODEL_KEY)" = env-secret ] || fail "env secret"; pass "env secret"
[ "$(podman exec --user agent "$ID" cat /run/secrets/FILE_KEY)" = file-secret ] || fail "file secret"; pass "file secret (for the agent)"
[ "$(podman exec "$ID" printenv ANTHROPIC_API_KEY)" = fake-api-key ] || fail "secret from control"; pass "secret from control"
podman inspect "$ID" | lacks 'env-secret' || fail "a secret value shows in podman inspect"
pass "no secret value in podman inspect"
[ "$(podman inspect --format '{{.HostConfig.Memory}}' "$ID")" = $((1024 * 1024 * 1024)) ] || fail "memory"; pass "memory limit"
[ "$(podman exec "$ID" cat /sys/fs/cgroup/pids.max)" = 256 ] || fail "pids: $(podman exec "$ID" cat /sys/fs/cgroup/pids.max)"
pass "process limit (pids)"
# The sandbox's cgroup is writable by its root (5czy1k4d): the limits must
# hold on the cgroup Podman made around it, outside its view.
# That cgroup must be strictly above the sandbox's own (its namespace's
# root, which agentd may write): else the files read below are those.
CGPATH=$(podman inspect --format '{{.State.CgroupPath}}' "$ID")
INIT_CG=$(sed -n 's/^0:://p' "/proc/$(podman inspect --format '{{.State.Pid}}' "$ID")/cgroup")
case "$INIT_CG" in
  "$CGPATH"/?*) ;;
  *) fail "the sandbox's cgroup ($INIT_CG) is not strictly below Podman's ($CGPATH): its limits would be the sandbox's to write" ;;
esac
SCOPE=/sys/fs/cgroup$CGPATH
[ "$(cat "$SCOPE/pids.max")" = 256 ] && [ "$(cat "$SCOPE/memory.max")" = $((1024 * 1024 * 1024)) ] \
  || fail "the limits on the enclosing cgroup $SCOPE: $(cat "$SCOPE/pids.max" "$SCOPE/memory.max" 2>&1)"
[ "$(podman exec "$ID" cat /proc/self/cgroup)" = "0::/" ] || fail "the sandbox's cgroup namespace: $(podman exec "$ID" cat /proc/self/cgroup)"
pass "the limits, on the enclosing cgroup"
for f in cgroup.procs cgroup.kill cgroup.subtree_control pids.max memory.max; do
  podman exec --user agent "$ID" sh -c "echo 1 > /sys/fs/cgroup/$f" 2> /dev/null && fail "as agent: /sys/fs/cgroup/$f is writable"
done
podman exec --user agent "$ID" mkdir /sys/fs/cgroup/agent-check 2> /dev/null && fail "as agent: a cgroup made at the sandbox's root"
pass "as agent: the sandbox's cgroup is read-only"
# Capabilities: the agent's user none; agentd only SETUID and SETGID (bits
# 6 and 7: 0xc0); no privilege escalation anywhere.
CAPS_AGENT=$(podman exec --user agent "$ID" grep -E '^(CapEff|CapPrm|NoNewPrivs):' /proc/self/status | tr -s '\t ' ' ' | tr '\n' ';')
CAPS_AGENTD=$(podman exec "$ID" sh -c 'grep -E "^(CapEff|NoNewPrivs):" /proc/$(pgrep -o -x agentd)/status' | tr -s '\t ' ' ' | tr '\n' ';')
[ "$CAPS_AGENT" = "CapPrm: 0000000000000000;CapEff: 0000000000000000;NoNewPrivs: 1;" ] \
  && [ "$CAPS_AGENTD" = "CapEff: 00000000000000c0;NoNewPrivs: 1;" ] || fail "capabilities: agent $CAPS_AGENT agentd $CAPS_AGENTD"
pass "capabilities: none for the agent, SETUID and SETGID for agentd; no new privileges"

# Egress (A4, stage a): no route out, no DNS beyond the sandbox's network;
# the proxy, for the listed hosts only, with the sandbox's credential.
# CONNECT TARGET [AUTH]: the proxy's status line for it, from the sandbox,
# as the agent (AUTH: "env", the default, takes HTTPS_PROXY's credential).
EGRESS_PY='
import base64, os, socket, sys, time, urllib.parse
target = sys.argv[1]; auth = sys.argv[2] if len(sys.argv) > 2 else "env"
u = urllib.parse.urlsplit(os.environ["HTTPS_PROXY"])
head = "CONNECT %s HTTP/1.1\r\nHost: %s\r\n" % (target, target)
if auth == "env": auth = u.username + ":" + u.password
elif auth == "stdin": auth = sys.stdin.read()  # a real credential: never an argument (B5)
if auth != "none": head += "Proxy-Authorization: Basic " + base64.b64encode(auth.encode()).decode() + "\r\n"
if target == "hold":
    # Takes N connections to the proxy without a request, then tries one more.
    held = [socket.create_connection((u.hostname, u.port)) for _ in range(int(sys.argv[2]))]
    s = socket.create_connection((u.hostname, u.port)); s.sendall(b"CONNECT example.com:443 HTTP/1.1\r\n\r\n")
    print(s.recv(200).decode().split("\r\n")[0]); sys.stdout.flush(); time.sleep(4); sys.exit()
s = socket.create_connection((u.hostname, u.port), timeout=15); s.sendall((head + "\r\n").encode())
print(s.recv(200).decode().split("\r\n")[0])
'
proxy() { podman exec --user agent "$1" python3 -c "$EGRESS_PY" "${@:2}"; }
podman exec --user agent "$ID" python3 -c '
import socket
try: socket.create_connection(("1.1.1.1", 443), timeout=5); print("connected")
except OSError as e: print(e)' | has 'unreachable' || fail "a direct connection out"
pass "no route out"
podman exec --user agent "$ID" getent hosts example.com > /dev/null && fail "DNS beyond the sandbox's network"
pass "no outside DNS"
[ "$(podman exec --user agent "$ID" sh -c 'echo $HTTPS_PROXY $https_proxy' | grep -o '@egress-proxy:3128' | wc -l)" = 2 ] \
  || fail "HTTPS_PROXY"
podman inspect "$ID" | lacks '@egress-proxy' || fail "the proxy credential shows in podman inspect"
pass "HTTPS_PROXY and https_proxy set, not shown by podman inspect"
[ "$(proxy "$ID" example.com:443)" = "HTTP/1.1 200 Connection established" ] || fail "an allowed host: $(proxy "$ID" example.com:443)"
pass "an allowed host, through the proxy"
# problem_events ID: how many "problems" events the stream has had for it.
problem_events() { grep '^data: ' "$WORK/events" | cut -c7- | jq -r "select(.event == \"problems\" and .sandbox.id == \"$1\") | .event" | wc -l; }
DNS_EVENTS=0
# The proxy's DNS server (esjw7m12): Podman's forwarder, and nothing else,
# on its network out; set again when a sandbox is created (here by a PUT of
# a new key, deleted at once) or by the minute's pass, whichever is first.
if [ "$(podman info --format '{{.Host.Security.Rootless}}')" = true ]; then
  FORWARDERS=$(jq -c '.DnsForwardIps | sort' "$(podman info --format '{{.Store.RunRoot}}')/networks/rootless-netns/info.json")
  dns_servers() { podman network inspect "$PROXY" | jq -c '.[0].network_dns_servers // [] | sort'; }
  [ "$(dns_servers)" = "$FORWARDERS" ] || fail "the proxy's DNS servers: $(dns_servers), not $FORWARDERS"
  # 192.0.2.1: no such server (TEST-NET-1).
  podman network update --dns-add 192.0.2.1 $(jq -r '.[] | "--dns-drop " + .' <<< "$FORWARDERS") "$PROXY" > /dev/null
  [ "$(dns_servers)" = '["192.0.2.1"]' ] || fail "the check's own update: $(dns_servers)"
  call PUT "/v1/sandboxes/check%2F$RUN%2Fdns" '{"agent": "mock", "mode": "relay"}'
  [ "$status" = 201 ] || fail "a sandbox, with another DNS server on the proxy's network: $status: $body"
  DNS_ID=$(jq -r .id <<< "$body"); CREATED="${CREATED:-} $DNS_ID"
  [ "$(dns_servers)" = "$FORWARDERS" ] || fail "another DNS server, not replaced: $(dns_servers)"
  podman network update $(jq -r '.[] | "--dns-drop " + .' <<< "$FORWARDERS") "$PROXY" > /dev/null
  call DELETE "/v1/sandboxes/$DNS_ID"
  call PUT "/v1/sandboxes/check%2F$RUN%2Fdns" '{"agent": "mock", "mode": "relay"}'
  [ "$status" = 201 ] || fail "a sandbox, with no DNS server on the proxy's network: $status: $body"
  DNS_ID=$(jq -r .id <<< "$body"); CREATED="${CREATED:-} $DNS_ID"
  [ "$(dns_servers)" = "$FORWARDERS" ] || fail "no DNS server, not set: $(dns_servers)"
  call DELETE "/v1/sandboxes/$DNS_ID"
  [ "$(proxy "$ID" example.com:443)" = "HTTP/1.1 200 Connection established" ] || fail "an allowed host, after the DNS server's changes"
  pass "the proxy's DNS server: Podman's forwarder, also in place of another or of none"
  # proxy-dns: the proxy's own resolv.conf broken (control would undo a
  # change to the network), then as it was. Two lookups, 10 s apart after
  # the first, at most a minute away.
  dns_problem() { call GET "/v1/sandboxes/$ID"; jq -c '[.problems[] | select(.kind == "proxy-dns") | .detail.host]' <<< "$body"; }
  [ "$(dns_problem)" = '[]' ] || fail "proxy-dns while it resolves: $body"
  RESOLV=$(podman inspect --format '{{.ResolvConfPath}}' "$PROXY"); cp "$RESOLV" "$WORK/resolv.conf"
  echo 'nameserver 192.0.2.1' > "$RESOLV"
  for _ in $(seq 100); do [ "$(dns_problem)" != '[]' ] && break; sleep 1; done
  [ "$(dns_problem)" = '["api.anthropic.com"]' ] || fail "no proxy-dns, the proxy resolving nothing: $body"
  cat "$WORK/resolv.conf" > "$RESOLV"
  for _ in $(seq 80); do [ "$(dns_problem)" = '[]' ] && break; sleep 1; done
  [ "$(dns_problem)" = '[]' ] || fail "proxy-dns, not cleared: $body"
  # An event when it appears and one when it goes, none for its repeats.
  DNS_EVENTS=2
  for _ in $(seq 20); do [ "$(problem_events "$ID")" -ge 2 ] && break; sleep 0.5; done
  [ "$(problem_events "$ID")" = 2 ] || fail "proxy-dns events: $(grep '"problems"' "$WORK/events")"
  pass "proxy-dns while the proxy resolves nothing, cleared after, an event for each"
fi
[ "$(proxy "$ID" example.net:443)" = "HTTP/1.1 403 Forbidden" ] || fail "a host not listed"
[ "$(proxy "$ID" example.com:80)" = "HTTP/1.1 403 Forbidden" ] || fail "another port"
[ "$(proxy "$ID" example.com:443 none)" = "HTTP/1.1 407 Proxy Authentication Required" ] || fail "no credential"
[ "$(proxy "$ID" example.com:443 "$ID:wrong")" = "HTTP/1.1 407 Proxy Authentication Required" ] || fail "a wrong credential"
pass "refused: other hosts and ports, no or wrong credential"
podman logs "$PROXY" 2>&1 | has "refuse $ID example.net:443: not allowed" \
  || fail "the refusal is not logged; the proxy's log, read again: $(podman logs "$PROXY" 2>&1)"
pass "refusals logged by the proxy"
# TLS termination (stage b): the proxy has abscind's CA, and terminates
# nothing for a sandbox whose credential control does not keep.
[ "$(jq -c --arg id "$ID" '.sandboxes[] | select(.name == $id) | .terminate' "$WORK/state/egress/policy.json")" = '[]' ] \
  || fail "terminate in the policy: $(cat "$WORK/state/egress/policy.json")"
podman inspect --format '{{join .Args " "}}' "$PROXY" | has -- '--ca /etc/abscind-egress/ca' || fail "the proxy's --ca"
podman logs "$PROXY" 2>&1 | lacks 'no TLS termination' || fail "the proxy has no TLS termination: $(podman logs "$PROXY" 2>&1 | grep 'no TLS')"
pass "the proxy has abscind's CA; nothing terminated for a sandbox without a kept credential"
# Injection (egress stage b, b1): a Claude sandbox whose spec gives
# CLAUDE_CODE_OAUTH_TOKEN gets a shaped placeholder, never the value; the
# value goes to the proxy's policy only, with the CA and the hosts to
# terminate.
REAL="sk-ant-oat01-REALVALUE$(head -c 30 /dev/urandom | base64 -w0 | tr -dc 'A-Za-z0-9' | cut -c1-30)"
call PUT "/v1/sandboxes/check%2F$RUN%2Finjected" \
  "$(jq -cn --arg v "$REAL" '{agent: "claude", labels: {"check.run": "other"}, secrets: {CLAUDE_CODE_OAUTH_TOKEN: {value: $v}},
     egress: {require: "allowlist"}, model: "haiku"}')"
expect 201 "a Claude sandbox, credential kept, allowlist required"
INJ=$(jq -r .id <<< "$body"); CREATED="$ID $INJ"
[ "$(jq -r .egress <<< "$body")" = allowlist ] || fail "the injected sandbox's egress: $body"
# The spec's model: on the record, and the adapter's starting model.
[ "$(jq -r .model <<< "$body")" = haiku ] && [ "$(podman exec "$INJ" printenv CLAUDE_MODEL)" = haiku ] \
  || fail "the model: $(jq -r .model <<< "$body")"
GOT=$(podman exec --user agent "$INJ" printenv CLAUDE_CODE_OAUTH_TOKEN)
[[ "$GOT" == sk-ant-oat01-* ]] && [ "${#GOT}" = 101 ] && [ "$GOT" != "$REAL" ] || fail "the placeholder: ${GOT:0:20}…"
# Everything the sandbox holds that could carry it: every process's
# environment, the secrets' contents, Podman's view. The placeholder is
# found there, so the dump is not empty of what it looks for.
{ podman exec "$INJ" sh -c 'cat /proc/*/environ 2> /dev/null; env; find /run/secrets -type f -exec cat {} + 2> /dev/null'; podman inspect "$INJ"; } \
  | tr '\0' '\n' > "$WORK/dump"
grep -qF "$GOT" "$WORK/dump" || fail "the placeholder is not in the sandbox's dump: the check is void"
grep -qF "$REAL" "$WORK/dump" && fail "the real credential is in the sandbox"
rm -f "$WORK/dump"
[ "$(stat -c %a "$WORK/state/$INJ/egress-credential")" = 600 ] || fail "the credential file's mode"
[ "$(jq -r --arg id "$INJ" '.sandboxes[] | select(.name == $id) | .credential.header + " " + .credential.value' "$WORK/state/egress/policy.json")" \
  = "authorization Bearer $REAL" ] || fail "the credential in the policy"
[ "$(jq -c --arg id "$INJ" '.sandboxes[] | select(.name == $id) | .terminate' "$WORK/state/egress/policy.json")" = '["api.anthropic.com"]' ] \
  || fail "terminate for the injected sandbox"
# The proxy refuses this machine's own addresses: all of them, not only
# loopback, are in its policy.
[ "$(jq -c '.denyAddresses | sort' "$WORK/state/egress/policy.json")" = "$(ip -j address | jq -c '[.[].addr_info[]?.local] | unique')" ] \
  && jq -e '.denyAddresses | any(. != "127.0.0.1" and . != "::1")' "$WORK/state/egress/policy.json" > /dev/null \
  || fail "denyAddresses: $(jq -c .denyAddresses "$WORK/state/egress/policy.json")"
pass "the proxy's policy denies every address of this machine"
[ "$(podman exec --user agent "$INJ" printenv NODE_EXTRA_CA_CERTS)" = /etc/abscind/ca.pem ] \
  && podman exec --user agent "$INJ" cat /etc/abscind/ca.pem | cmp -s - "$CA/ca.pem" || fail "the CA in the injected sandbox"
podman exec "$INJ" sh -c 'ls /etc/abscind' | lacks -v '^ca.pem$' || fail "more than the CA certificate mounted"
call DELETE "/v1/sandboxes/$INJ"; expect 204 "delete it"; CREATED="$ID"
# A credential to keep goes into a header: no control characters, not empty.
call PUT "/v1/sandboxes/check%2F$RUN%2Fbadcred" \
  "$(jq -cn '{agent: "claude", secrets: {CLAUDE_CODE_OAUTH_TOKEN: {value: "sk-ant-oat01-x\r\nX-Evil: 1"}}}')"
expect 400 "a credential with CR LF"
call PUT "/v1/sandboxes/check%2F$RUN%2Fbadcred" '{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": ""}}}'
expect 400 "an empty credential"
# egress.require: refused, with a reason, when the sandbox would not get
# allowlist: an API key (no verified placeholder), or a spec reaching a
# model API host itself.
call PUT "/v1/sandboxes/check%2F$RUN%2Fapikey" \
  '{"agent": "claude", "secrets": {"ANTHROPIC_API_KEY": {"value": "sk-ant-api03-x"}}, "egress": {"require": "allowlist"}}'
expect 400 "require allowlist with an API key"
[ "$(jq -r .reason <<< "$body")" = egress_not_allowlist ] && jq -r .why <<< "$body" | has ANTHROPIC_API_KEY \
  || fail "the refusal's reason: $body"
call PUT "/v1/sandboxes/check%2F$RUN%2Fwild" '{"agent": "mock", "egress": {"allow": ["*.anthropic.com"], "require": "allowlist"}}'
expect 400 "require allowlist with a model host in egress.allow"
jq -r .why <<< "$body" | has 'api.anthropic.com' || fail "the refusal's reason: $body"
# A real credential in the sandbox besides the kept one (S3), or a model
# host on another port (S7): not allowlist either.
for spec in \
  '{"agent": "mock", "secrets": {"ANTHROPIC_API_KEY": {"from": "control"}}, "egress": {"require": "allowlist"}}' \
  '{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "sk-ant-oat01-x"}, "ANTHROPIC_API_KEY": {"from": "control"}}, "egress": {"require": "allowlist"}}' \
  '{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "sk-ant-oat01-x"}, "ANTHROPIC_API_KEY": {"value": "sk-ant-api03-x"}}, "egress": {"require": "allowlist"}}' \
  '{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "sk-ant-oat01-x"}}, "env": {"ANTHROPIC_API_KEY": "sk-ant-api03-x"}, "egress": {"require": "allowlist"}}' \
  '{"agent": "mock", "env": {"ANTHROPIC_API_KEY": "sk-ant-api03-x"}, "egress": {"require": "allowlist"}}'; do
  call PUT "/v1/sandboxes/check%2F$RUN%2Fheld" "$spec"; expect 400 "require allowlist, a real credential besides: $spec"
  jq -r .why <<< "$body" | has 'real ANTHROPIC_API_KEY' || fail "the refusal's reason: $body"
done
# On another port, a model host is not allowlist: without a kept
# credential it is a plain tunnel; with one, the proxy refuses it
# (terminated-port, below), and the spec is refused all the same, since
# its entry can only be a mistake.
for spec in \
  '{"agent": "mock", "egress": {"allow": ["api.anthropic.com:8443"], "require": "allowlist"}}' \
  '{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "sk-ant-oat01-x"}}, "egress": {"allow": ["api.anthropic.com:8443"], "require": "allowlist"}}' \
  '{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "sk-ant-oat01-x"}}, "egress": {"allow": ["*.anthropic.com:8443"], "require": "allowlist"}}'; do
  call PUT "/v1/sandboxes/check%2F$RUN%2Fport" "$spec"; expect 400 "require allowlist, a model host on another port: $spec"
  jq -r .why <<< "$body" | has -E ':8443 (reaches|names) the model API host api(-staging)?\.anthropic\.com' || fail "the refusal's reason: $body"
done
# Both reasons at once, so that a person fixes them in one go.
call PUT "/v1/sandboxes/check%2F$RUN%2Fport" '{"agent": "mock", "secrets": {"ANTHROPIC_API_KEY": {"from": "control"}}, "egress": {"allow": ["api.anthropic.com"], "require": "allowlist"}}'
expect 400 "require allowlist, a host and a credential"
jq -r .why <<< "$body" | has 'reaches the model API host.*; the sandbox would hold the real ANTHROPIC_API_KEY' || fail "both reasons: $body"
call PUT /v1/sandboxes/check%2Fbad '{"agent": "mock", "egress": {"require": "hosts"}}'; expect 400 "egress.require: allowlist only"
call PUT /v1/sandboxes/check%2Fbad '{"agent": "mock", "model": "haiku"}'; expect 400 "a model for an agent without one"
call PUT /v1/sandboxes/check%2Fbad '{"agent": "claude", "model": "haiku", "env": {"CLAUDE_MODEL": "opus"}}'; expect 400 "the model twice"
call PUT /v1/sandboxes/check%2Fbad '{"agent": "vibe", "model": "mistral-large-4", "env": {"VIBE_ACTIVE_MODEL": "devstral"}}'; expect 400 "the vibe model twice"
call PUT "/v1/sandboxes/check%2F$RUN%2Fnovibe" '{"agent": "vibe", "egress": {"require": "allowlist"}}'; expect 400 "require allowlist, vibe without a credential"
jq -r .why <<< "$body" | has 'MISTRAL_API_KEY' || fail "the vibe refusal's reason: $body"
call PUT /v1/sandboxes/check%2Fbad '{"agent": "claude", "model": "-x"}'; expect 400 "a model that looks like a flag"
for k in apikey held port novibe; do
  call GET "/v1/sandboxes?key=check/$RUN/$k"; [ "$(jq '.sandboxes | length' <<< "$body")" = 0 ] || fail "a refused sandbox exists: $body"
done
pass "egress.require: refused with a reason, nothing created"
[ -e "$WORK/state/$INJ/egress-credential" ] && fail "the credential file outlives its sandbox"
jq -e --arg id "$INJ" '.sandboxes[] | select(.name == $id)' "$WORK/state/egress/policy.json" > /dev/null && fail "the credential outlives its sandbox in the policy"
pass "injection: a shaped placeholder in the sandbox, the credential in the proxy's policy only (0600), the CA, gone with the sandbox"

# Vibe (stage b as well): MISTRAL_API_KEY kept by control, a 32-character
# fake-shaped placeholder in the sandbox, the CA through SSL_CERT_FILE, and
# vibe-acp answering agentd over the proxy. The spec's value below is a
# random fake, like the Claude block's; the check is that it never reaches
# the sandbox.
VFAKE="VFAKE$(head -c 24 /dev/urandom | base64 -w0 | tr -dc 'A-Za-z0-9' | cut -c1-24)"
call PUT "/v1/sandboxes/check%2F$RUN%2Fvibe" \
  "$(jq -cn --arg v "$VFAKE" '{agent: "vibe", labels: {"check.run": "other"}, secrets: {MISTRAL_API_KEY: {value: $v}},
     egress: {require: "allowlist"}, model: "default"}')"
expect 201 "a Vibe sandbox, credential kept, allowlist required"
VID=$(jq -r .id <<< "$body"); CREATED="$ID $VID"
[ "$(jq -r .egress <<< "$body")" = allowlist ] || fail "the vibe sandbox's egress: $body"
[ "$(podman inspect --format '{{.Image}}' "$(jq -r .id <<< "$body")")" = "$(podman image inspect --format '{{.Id}}' "$VIBE_IMAGE")" ] \
  || fail "a vibe sandbox without an image in its spec is not from Vibe's"
[ "$(jq -r .model <<< "$body")" = default ] || fail "the vibe record's model: $body"
VGOT=$(podman exec --user agent "$VID" printenv MISTRAL_API_KEY)
[ "${#VGOT}" = 32 ] && [ "$VGOT" != "$VFAKE" ] || fail "the vibe placeholder: ${VGOT:0:10}…"
{ podman exec "$VID" sh -c 'cat /proc/*/environ 2> /dev/null; env; find /run/secrets -type f -exec cat {} + 2> /dev/null'; podman inspect "$VID"; } \
  | tr '\0' '\n' > "$WORK/dump"
grep -qF "$VGOT" "$WORK/dump" || fail "the vibe placeholder is not in the sandbox's dump: the check is void"
grep -qF "$VFAKE" "$WORK/dump" && fail "the fake credential's value is in the sandbox"
rm -f "$WORK/dump"
[ "$(stat -c %a "$WORK/state/$VID/egress-credential")" = 600 ] || fail "the vibe credential file's mode"
[ "$(jq -r --arg id "$VID" '.sandboxes[] | select(.name == $id) | .credential.header + " " + .credential.value' "$WORK/state/egress/policy.json")" \
  = "authorization Bearer $VFAKE" ] || fail "the vibe credential in the policy"
[ "$(jq -c --arg id "$VID" '.sandboxes[] | select(.name == $id) | .terminate' "$WORK/state/egress/policy.json")" = '["api.mistral.ai"]' ] \
  || fail "terminate for the vibe sandbox"
[ "$(podman exec --user agent "$VID" printenv SSL_CERT_FILE)" = /etc/abscind/ca.pem ] \
  && podman exec --user agent "$VID" cat /etc/abscind/ca.pem | cmp -s - "$CA/ca.pem" || fail "the CA in the vibe sandbox"
[ "$(podman exec --user agent "$VID" printenv VIBE_HOME)" = /home/agent/.vibe ] \
  && [ "$(podman exec --user agent "$VID" printenv VIBE_ENABLE_TELEMETRY)" = 0 ] \
  && [ "$(podman exec --user agent "$VID" printenv VIBE_VIBE_BASE_URL)" = http://127.0.0.1:9 ] \
  || fail "the vibe agent's environment"
# tpp7p5ax: Vibe's managed-config fetch goes to http://127.0.0.1:9; the agent
# cannot listen there to answer it (a privileged port, and no capability).
bind=$(podman exec --user agent "$VID" python3 -c 'import socket; socket.socket().bind(("127.0.0.1", 9))' 2>&1) \
  && fail "the agent bound 127.0.0.1:9 in the vibe sandbox"
grep -q 'PermissionError' <<< "$bind" || fail "binding 127.0.0.1:9 as the agent: $bind"
pass "the vibe sandbox: Vibe's base URL is loopback, port 9, where the agent cannot listen"
# The adapter is vibe-acp, and agentd reaches it: a session over the proxy.
call POST "/v1/sandboxes/$VID/agentd/v1/sessions" '{"title":"check"}'
expect 201 "agentd proxies to vibe-acp: a session"
VSID=$(jq -r .id <<< "$body")
call DELETE "/v1/sandboxes/$VID/agentd/v1/sessions/$VSID"; expect 204 "the session closed"
call DELETE "/v1/sandboxes/$VID"; expect 204 "delete the vibe sandbox"; CREATED="$ID"
pass "vibe: placeholder in the sandbox, credential in the policy only, CA via SSL_CERT_FILE, vibe-acp answers over agentd"
# The refusals as problems on the record: one per host and port, with an
# event when each appears (two events; each carries the record as it is
# when sent, so both may show both); a repeat only counts.
problems_of() { call GET "/v1/sandboxes/$1"; jq -c "$2" <<< "$body"; }
for _ in $(seq 20); do [ "$(problems_of "$ID" '.problems | length')" = 2 ] && break; sleep 0.5; done
call GET "/v1/sandboxes/$ID"
[ "$(jq -c '[.problems[].key] | sort' <<< "$body")" = '["egress-refused:example.com:80","egress-refused:example.net:443"]' ] \
  && [ "$(jq -c '.problems[] | select(.key == "egress-refused:example.net:443") | [.kind, .detail.host, .detail.port, .count]' <<< "$body")" \
       = '["egress-refused","example.net",443,1]' ] \
  && jq -r '.problems[0].message' <<< "$body" | has 'egress.allow' || fail "problems: $body"
proxy "$ID" example.net:443 > /dev/null
for _ in $(seq 20); do
  [ "$(problems_of "$ID" '.problems[] | select(.key == "egress-refused:example.net:443") | .count')" = 2 ] && break; sleep 0.5
done
call GET "/v1/sandboxes/$ID"
[ "$(jq -r '.problems | length' <<< "$body")" = 2 ] \
  && [ "$(jq -r '.problems[] | select(.key == "egress-refused:example.net:443") | .count' <<< "$body")" = 2 ] || fail "a repeat: $body"
[ "$(problem_events "$ID")" = $((DNS_EVENTS + 2)) ] \
  || fail "problems events: $(grep '"problems"' "$WORK/events")"
pass "refused hosts as problems on the record, an event per new one, a repeat counted"
# A host the proxy terminates, on another port (S7b): refused, not a
# tunnel, and the problem says to remove the entry, not to add it.
call PUT "/v1/sandboxes/check%2F$RUN%2Ftport" \
  "$(jq -cn '{agent: "claude", labels: {"check.run": "other"}, secrets: {CLAUDE_CODE_OAUTH_TOKEN: {value: "sk-ant-oat01-x"}},
     egress: {allow: ["api.anthropic.com:8443"]}}')"
expect 201 "a Claude sandbox, credential kept, a model host on another port allowed"
TPORT=$(jq -r .id <<< "$body"); CREATED="$ID $TPORT"
[ "$(jq -r .egress <<< "$body")" = hosts ] || fail "its egress: $body"
[ "$(proxy "$TPORT" api.anthropic.com:8443)" = "HTTP/1.1 403 Forbidden" ] || fail "a terminated host on another port: not refused"
for _ in $(seq 20); do
  [ -n "$(problems_of "$TPORT" '.problems[] | select(.key == "egress-refused:api.anthropic.com:8443") | .key')" ] && break; sleep 0.5
done
call GET "/v1/sandboxes/$TPORT"
P='.problems[] | select(.key == "egress-refused:api.anthropic.com:8443")'
[ "$(jq -c "$P | [.kind, .detail.reason]" <<< "$body")" = '["egress-refused","terminated-port"]' ] \
  && jq -r "$P | .message" <<< "$body" | has 'port 443 only.*Remove the spec' || fail "the terminated-port problem: $body"
call DELETE "/v1/sandboxes/$TPORT"; expect 204 "delete it"; CREATED="$ID"
pass "a terminated host on another port: refused, reported with its reason"
# Limits are per sandbox: one at its limit, another still gets through.
call PUT "/v1/sandboxes/check%2F$RUN%2Fpeer" '{"agent": "mock", "egress": {"allow": ["example.com"]}}'; expect 201 "another sandbox"
PEER=$(jq -r .id <<< "$body"); CREATED="$ID $PEER"
proxy "$ID" hold 64 > "$WORK/held" &
HOLD=$!
for _ in $(seq 50); do [ -s "$WORK/held" ] && break; sleep 0.1; done
[ "$(cat "$WORK/held")" = "HTTP/1.1 429 Too Many Requests" ] || fail "the 65th connection: $(cat "$WORK/held")"
[ "$(proxy "$PEER" example.com:443)" = "HTTP/1.1 200 Connection established" ] || fail "the other sandbox, meanwhile"
wait $HOLD
pass "connection limit per sandbox"
ID_TOKEN=$(podman exec "$ID" sh -c 'echo $HTTPS_PROXY' | sed 's|.*:\(.*\)@.*|\1|')
[ "$(printf '%s:%s' "$PEER" "$ID_TOKEN" | podman exec -i --user agent "$PEER" python3 -c "$EGRESS_PY" example.com:443 stdin)" \
  = "HTTP/1.1 407 Proxy Authentication Required" ] \
  || fail "a sandbox's token under another's name"
pass "a token is good for its own sandbox only"
# Q3: a sandbox whose files do not make a valid policy entry is left out,
# with a problem; the others stay in. (A DELETE of a name that is no
# sandbox makes control write the policy again.)
REWRITE=abscind-$(printf '%016x' $((RUN + 1)))
cp "$WORK/state/$PEER/egress-allow" "$WORK/peer-allow"
printf 'not a host\n' >> "$WORK/state/$PEER/egress-allow"
call DELETE "/v1/sandboxes/$REWRITE"; expect 204 "a policy write"
jq -e --arg p "$PEER" --arg i "$ID" '([.sandboxes[].name] | index($p) == null and index($i) != null) and .version == 1' \
  "$WORK/state/egress/policy.json" > /dev/null || fail "the bad entry left out, the others in: $(jq -c '[.sandboxes[].name]' "$WORK/state/egress/policy.json")"
call GET "/v1/sandboxes/$PEER"; expect 200 "the sandbox left out"
jq -e '.problems | map(select(.kind == "egress-policy-invalid")) | length == 1' <<< "$body" > /dev/null \
  || fail "no egress-policy-invalid problem: $(jq -c .problems <<< "$body")"
pass "a sandbox with a bad entry: left out of the policy, with a problem; the others in"
cp "$WORK/peer-allow" "$WORK/state/$PEER/egress-allow"
call DELETE "/v1/sandboxes/$REWRITE"; expect 204 "a policy write"
jq -e --arg p "$PEER" '[.sandboxes[].name] | index($p) != null' "$WORK/state/egress/policy.json" > /dev/null || fail "not back"
call GET "/v1/sandboxes/$PEER"
jq -e '.problems | map(select(.kind == "egress-policy-invalid")) | length == 0' <<< "$body" > /dev/null || fail "the problem stayed"
pass "its files fixed: back in, the problem gone"
# Sandboxes cannot reach each other: agentd listens on 8787 in each, and
# the sandbox itself reaches its own (so the refusal means something).
CONN_PY='
import socket, sys
try: socket.create_connection((sys.argv[1], int(sys.argv[2])), timeout=3); print("connected")
except OSError as e: print(type(e).__name__)'
ID_IP=$(podman inspect "$ID" --format '{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}')
PEER_IP=$(podman inspect "$PEER" --format '{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}')
[ -n "$ID_IP" ] && [ -n "$PEER_IP" ] || fail "the sandboxes' addresses: $ID_IP $PEER_IP"
for pair in "$ID $ID_IP" "$PEER $PEER_IP"; do
  read -r FROM TO <<< "$pair"
  [ "$(podman exec --user agent "$FROM" python3 -c "$CONN_PY" "$TO" 8787)" = connected ] \
    || fail "$FROM cannot reach its own agentd by address: the check is void"
done
# A refusal looks like one (an OSError's class), not like a probe that
# did not run.
for pair in "$PEER $ID_IP" "$ID $PEER_IP"; do
  read -r FROM TO <<< "$pair"
  GOT_CONN=$(podman exec --user agent "$FROM" python3 -c "$CONN_PY" "$TO" 8787)
  [[ "$GOT_CONN" =~ ^[A-Za-z]+Error$ ]] || fail "$FROM to $TO:8787: ${GOT_CONN:-no answer}"
done
pass "sandboxes cannot reach each other"
# The refused hosts listed on a record are capped (64); the others are
# counted in one more entry.
podman exec --user agent "$PEER" python3 -c '
import base64, os, socket, urllib.parse
u = urllib.parse.urlsplit(os.environ["HTTPS_PROXY"])
auth = base64.b64encode((u.username + ":" + u.password).encode()).decode()
for i in range(66):
    s = socket.create_connection((u.hostname, u.port), timeout=15)
    s.sendall(("CONNECT h%d.example.org:443 HTTP/1.1\r\nHost: h%d.example.org:443\r\nProxy-Authorization: Basic %s\r\n\r\n" % (i, i, auth)).encode())
    assert s.recv(200).startswith(b"HTTP/1.1 403"); s.close()'
for _ in $(seq 40); do
  [ "$(problems_of "$PEER" '[.problems[] | select(.kind == "egress-refused-more") | .count] | add')" = 2 ] && break; sleep 0.5
done
call GET "/v1/sandboxes/$PEER"
[ "$(jq -c '[([.problems[] | select(.kind == "egress-refused")] | length), (.problems[] | select(.key == "egress-refused-more") | .count)]' <<< "$body")" = '[64,2]' ] \
  || fail "the cap on refused hosts: $(jq -c '[.problems[] | {key, count}]' <<< "$body")"
pass "refused hosts on a record: 64 listed, the others counted"
call DELETE "/v1/sandboxes/$PEER"; expect 204 "delete it"
CREATED="$ID"
podman network exists "$PEER-net" && fail "its network is left"
pass "its network removed"

# Listing.
call GET "/v1/sandboxes?label=check.run=$RUN"; expect 200 "list by label"
[ "$(jq '.sandboxes | length' <<< "$body")" = 1 ] || fail "filter: $body"
call GET "/v1/sandboxes?label=check.run=$RUN&label=check.name=other"; expect 200 "list, two labels"
[ "$(jq '.sandboxes | length' <<< "$body")" = 0 ] || fail "filters are not all required: $body"
call GET "/v1/sandboxes?key=check/$RUN/one"; expect 200 "list by key"
[ "$(jq -r '.sandboxes[0].id' <<< "$body")" = "$ID" ] && [ "$(jq '.sandboxes | length' <<< "$body")" = 1 ] || fail "key filter: $body"
call GET "/v1/sandboxes/$ID"; expect 200 "get one"
call GET "/v1/sandboxes/abscind-0000000000000000"; expect 404 "get a missing one"

# Logs: agentd's output, which ends; 404 for a missing sandbox.
call GET "/v1/sandboxes/$ID/logs?tail=5"; expect 200 "logs"
grep -q AGENTD_READY <<< "$body" || fail "logs: $body"
call GET "/v1/sandboxes/abscind-0000000000000000/logs"; expect 404 "logs of a missing sandbox"
call GET "/v1/sandboxes/$ID/logs?since=a%20b"; expect 400 "logs, invalid since"
call GET "/v1/sandboxes/$ID/logs?since=--follow"; expect 400 "logs, since cannot be an option"

# agentd, through the control plane.
call GET "/v1/sandboxes/$ID/agentd/v1/sessions"; expect 200 "agentd through the proxy"
# agentd's event stream through control (C3), on a sandbox of its own (it
# is stopped): agentd's status passes on (the 404 stands for any; a 401
# cannot be provoked, control holds agentd's token); the stream is
# chunked, its events come as they happen, and when agentd's stream ends
# (the sandbox stopped) it ends for the client, on a connection it reuses.
call PUT "/v1/sandboxes/check%2F$RUN%2Fsse" '{"agent": "mock"}'; expect 201 "a sandbox for agentd's events"
SSE=$(jq -r .id <<< "$body"); CREATED="$ID $SSE"
call GET "/v1/sandboxes/$SSE/agentd/v1/sessions/nope/events"; expect 404 "agentd's events of an unknown session: its 404"
[ "$(jq -r .error.code <<< "$body")" = not_found ] || fail "agentd's 404 body: $body"
call POST "/v1/sandboxes/$SSE/agentd/v1/sessions" '{}'; expect 201 "a session through the proxy"
SID=$(jq -r .id <<< "$body")
call POST "/v1/sandboxes/$SSE/agentd/v1/sessions/$SID/turns" '{"prompt": "hello"}'; expect 202 "a turn through the proxy"
# One curl, two transfers: the stream, then the session list on the same
# connection once the stream has ended.
curl -s -N --max-time 30 -H @"$AUTH" -D "$WORK/sse.headers" \
  -w '%{num_connects} %{http_code} %{exitcode}\n' \
  -o "$WORK/sse.out" "$BASE/v1/sandboxes/$SSE/agentd/v1/sessions/$SID/events" \
  -o /dev/null "$BASE/v1/sandboxes" > "$WORK/sse.transfers" &
SSE_CURL=$!
for _ in $(seq 100); do grep -q '^id: ' "$WORK/sse.out" 2> /dev/null && break; sleep 0.1; done
grep -q '^id: ' "$WORK/sse.out" || fail "no event before the stop: $(cat "$WORK/sse.out" 2> /dev/null)"
pass "agentd's events through control, as they come"
call POST "/v1/sandboxes/$SSE/suspend" '{}'; expect 200 "stop it: agentd's stream ends"
wait "$SSE_CURL" || true
[ "$(cat "$WORK/sse.transfers")" = "$(printf '1 200 0\n0 200 0')" ] \
  || fail "the stream's end, and the connection reused: $(cat "$WORK/sse.transfers")"
grep -qi '^transfer-encoding: chunked' "$WORK/sse.headers" || fail "the stream is not chunked: $(cat "$WORK/sse.headers")"
pass "agentd's stream ended: ended for the client (chunked), its connection reused"
call DELETE "/v1/sandboxes/$SSE"; expect 204 "delete it"; CREATED="$ID"

# gsjee8gp: agentd, root without CAP_KILL, signals the agent's processes
# through `agentd signal`, run as the agent. A terminal it kills ends by
# SIGKILL; a closed session's adapter is reaped (no zombie under agentd)
# and its close logs no failure.
AGENTD_PID=$(podman exec "$ID" pgrep -o -x agentd)
agentd_failures() { podman logs "$ID" 2>&1 | grep -c -E 'session failed|the helper|could not be killed|has not exited' || true; }
FAILURES=$(agentd_failures)
call POST "/v1/sandboxes/$ID/agentd/v1/sessions" '{}'; expect 201 "a session whose adapter is closed"
KSID=$(jq -r .id <<< "$body")
APID=$(podman exec "$ID" pgrep -n -P "$AGENTD_PID")
[ -n "$APID" ] || fail "no adapter under agentd"
curl -s -N --max-time 20 -H @"$AUTH" "$BASE/v1/sandboxes/$ID/agentd/v1/sessions/$KSID/events" > "$WORK/kill.sse" &
KILL_CURL=$!
call POST "/v1/sandboxes/$ID/agentd/v1/sessions/$KSID/turns" '{"prompt": "kill"}'; expect 202 "a turn that kills a terminal"
for _ in $(seq 100); do grep -q 'Killed terminal' "$WORK/kill.sse" 2> /dev/null && break; sleep 0.1; done
kill "$KILL_CURL" 2> /dev/null || true; wait "$KILL_CURL" 2> /dev/null || true
grep -o 'Killed terminal: signal [A-Za-z]*' "$WORK/kill.sse" | has -x 'Killed terminal: signal SIGKILL' \
  || fail "the terminal's kill: $(grep -o 'Killed terminal[^"]*\|failed[^"]*' "$WORK/kill.sse" | head -3)"
pass "a terminal agentd kills, running as the agent, ends by SIGKILL"
call DELETE "/v1/sandboxes/$ID/agentd/v1/sessions/$KSID"; expect 204 "close it"
for _ in $(seq 80); do [ -z "$(podman exec "$ID" ps -o stat= -p "$APID")" ] && break; sleep 0.1; done
[ -z "$(podman exec "$ID" ps -o stat= -p "$APID")" ] || fail "the adapter, $APID: $(podman exec "$ID" ps -o pid,stat,args -p "$APID")"
# (ps fails when agentd has no child at all, the best case.)
{ podman exec "$ID" ps -o stat= --ppid "$AGENTD_PID" || true; } | lacks Z || fail "zombies under agentd: $(podman exec "$ID" ps -o pid,stat,args --ppid "$AGENTD_PID")"
[ "$(agentd_failures)" = "$FAILURES" ] || fail "agentd's log: $(podman logs "$ID" 2>&1 | grep -E 'session failed|the helper|could not be killed|has not exited' | tail -3)"
pass "the closed session's adapter is reaped: no zombie, no failure logged"

# 5czy1k4d: each adapter in a cgroup of its own, agent/adapter-N (agent/
# root's, not the agent's), which the agent can neither leave nor use to
# reach another adapter's, and which goes when its session is closed. Two
# sessions, two adapters; a root shell enters the first's cgroup, then
# becomes the agent there and tries its ways out.
CGSIDS=()
for n in 1 2; do
  call POST "/v1/sandboxes/$ID/agentd/v1/sessions" '{}'; expect 201 "a session for the cgroup checks ($n)"
  CGSIDS+=("$(jq -r .id <<< "$body")")
done
mapfile -t CGS < <(podman exec "$ID" sh -c 'for p in $(pgrep -P $(pgrep -o -x agentd)); do sed -n "s/^0:://p" /proc/$p/cgroup; done' | sort -V | tail -2)
[ "${#CGS[@]}" = 2 ] && [[ "${CGS[0]}" =~ ^/agent/adapter-[0-9]+$ ]] && [[ "${CGS[1]}" =~ ^/agent/adapter-[0-9]+$ ]] \
  || fail "the adapters' cgroups: ${CGS[*]}"
[ "$(podman exec "$ID" stat -c '%U:%G %a' /sys/fs/cgroup/agent "/sys/fs/cgroup${CGS[0]}" "/sys/fs/cgroup${CGS[0]}/cgroup.procs" | tr '\n' ';')" \
  = "root:root 755;root:agent 775;root:agent 664;" ] \
  || fail "the cgroups' owners: $(podman exec "$ID" stat -c '%n %U:%G %a' /sys/fs/cgroup/agent "/sys/fs/cgroup${CGS[0]}" "/sys/fs/cgroup${CGS[0]}/cgroup.procs")"
pass "the adapter in its cgroup: ${CGS[*]}, agent/ root's"
podman exec -i "$ID" sh -c 'cat > /tmp/cg-agent.sh' <<'SCRIPT'
# As agent, in $1's cgroup: each line "possible:" is a way out.
C=/sys/fs/cgroup A1=$1 A2=$2
no() { if (eval "$1") 2> /dev/null; then echo "possible: $2"; fi; }
yes() { (eval "$1") 2> /dev/null || echo "refused: $2"; }
[ "$(sed -n 's/^0:://p' /proc/self/cgroup)" = "$A1" ] || echo "refused: not in $A1"
no "echo 0 > $C$A2/cgroup.procs" "into the other adapter's cgroup"
no "echo 0 > $C/agent/cgroup.procs" "into agent/"
no "echo 0 > $C/cgroup.procs" "into the sandbox's root"
no "echo 1000 > $C$A1/cgroup.max.descendants" "raising its bounds"
no "mkdir $C/agent/x" "a cgroup in agent/"
yes "mkdir $C$A1/s && mkdir $C$A1/s/x" "cgroups of its own, depth 2"
no "mkdir $C$A1/s/x/y" "depth 3"
yes "echo 0 > $C$A1/s/cgroup.procs" "into its own"
SCRIPT
CG_OUT=$(podman exec "$ID" sh -c 'echo $$ > /sys/fs/cgroup$1/cgroup.procs && exec setpriv --reuid agent --regid agent --clear-groups sh /tmp/cg-agent.sh "$1" "$2"' sh "${CGS[0]}" "${CGS[1]}" 2>&1) \
  || fail "the agent's cgroup check: $CG_OUT"
[ -z "$CG_OUT" ] || fail "as agent, in an adapter's cgroup: $CG_OUT"
pass "as agent: no way out of the adapter's cgroup, nor into another's; its own below it, bounded"
for i in 1 0; do
  call DELETE "/v1/sandboxes/$ID/agentd/v1/sessions/${CGSIDS[$i]}"; expect 204 "close the session ($((i + 1)))"
  for _ in $(seq 50); do podman exec "$ID" test -e "/sys/fs/cgroup${CGS[$i]}" || break; sleep 0.1; done
  podman exec "$ID" test -e "/sys/fs/cgroup${CGS[$i]}" && fail "${CGS[$i]} left after its session: $(podman exec "$ID" find "/sys/fs/cgroup${CGS[$i]}" -maxdepth 2 -type d)"
done
pass "the adapter's cgroup gone with it, those it made below included"

# 5czy1k4d D: the Claude adapter starts each session's Claude in a cgroup
# of its own below the adapter's, session-M, which takes in what Claude
# starts, a tool that left its process group included. A model switch
# keeps it and what runs there; a cancel past the grace and a crash empty
# it; the session's close removes it, with all in it. The adapter as agentd starts
# it (agentd's wrapper, in agent/adapter-900), a stand-in Claude that
# starts a detached tool at each prompt (and never ends a "hang" turn, nor
# heeds an interrupt, and exits at a "crash" one), driven over ACP from a
# root python.
podman exec -i "$ID" sh -c 'mkdir -m 777 /tmp/dcheck && cat > /tmp/dcheck/claude.sh && chmod 755 /tmp/dcheck/claude.sh && test -s /tmp/dcheck/claude.sh' <<'SCRIPT'
#!/bin/sh
echo $$ >> /tmp/dcheck/claudes
while IFS= read -r line; do
  case "$line" in *'"interrupt"'*) continue ;; esac
  setsid sleep 300 < /dev/null > /dev/null 2>&1 &
  echo $! >> /tmp/dcheck/tools
  case "$line" in
    *hang*) ;;
    *crash*) exit 3 ;;
    *) echo '{"type":"result","subtype":"success","is_error":false,"result":"ok","session_id":"x"}' ;;
  esac
done
SCRIPT
[ $? = 0 ] || fail "the stand-in Claude not written"
D_PY='
import json, os, signal, subprocess, sys, time
signal.alarm(60)
CG = "/sys/fs/cgroup/agent/adapter-900"
S = "0::/agent/adapter-900/session-1"
LOG = "/tmp/dcheck/adapter.log"
p = subprocess.Popen(["/opt/agent/bin/agentd", "enter-cgroup", "--agent-user", "agent", CG, "--",
                      "/opt/agent/bin/claude_adapter", "--claude-bin", "/tmp/dcheck/claude.sh", "--interrupt-grace", "0.5"],
                     stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=open(LOG, "w"),
                     env={"PATH": "/usr/local/bin:/usr/bin:/bin", "HOME": "/home/agent", "ABSCIND_CGROUP": CG}, cwd="/")
n = 0
def send(method, params, notify=False):
    global n
    msg = {"jsonrpc": "2.0", "method": method, "params": params}
    if not notify:
        n += 1
        msg["id"] = n
    p.stdin.write((json.dumps(msg) + "\n").encode())
    p.stdin.flush()
    return n
def wait(i, method, error=False):
    while True:
        line = p.stdout.readline()
        if not line: sys.exit("the adapter gone at " + method + ": " + open(LOG).read()[-400:])
        m = json.loads(line)
        if m.get("id") == i and "method" not in m:
            if error: return m
            if "error" in m: sys.exit(method + ": " + json.dumps(m["error"]) + "; the adapter: " + open(LOG).read()[-400:])
            return m["result"]
def rpc(method, params): return wait(send(method, params), method)
def cg(pid):
    try: return open("/proc/%d/cgroup" % pid).read().strip()
    except OSError: return "gone"
def pids(f):
    try: return [int(l) for l in open("/tmp/dcheck/" + f).read().split()]
    except OSError: return []
def until(cond):
    for _ in range(50):
        if cond(): return True
        time.sleep(0.1)
    return False
out = []
def expect(ok, what):
    if not ok: out.append(what)
def where(qs): return " ".join("%d %s" % (q, cg(q)) for q in qs)
def prompt(sid, text): return rpc("session/prompt", {"sessionId": sid, "prompt": [{"type": "text", "text": text}]})
rpc("initialize", {"protocolVersion": 1, "clientCapabilities": {}})
sid = rpc("session/new", {"cwd": "/workspace", "mcpServers": []})["sessionId"]
expect(cg(p.pid) == "0::/agent/adapter-900", "the adapter in " + cg(p.pid))
# A turn: Claude and its detached tool in session-1.
prompt(sid, "one")
c1, t1 = pids("claudes")[0], pids("tools")[0]
expect(cg(c1) == S and cg(t1) == S, "first turn: " + where([c1, t1]))
# Its pid is written as it is forked, before its setsid: waited for.
expect(until(lambda: os.getpgid(t1) != os.getpgid(c1)), "the tool in Claude'"'"'s process group")
# As agent: root here has neither CAP_SYS_PTRACE nor CAP_DAC_READ_SEARCH.
env = subprocess.run(["setpriv", "--reuid", "agent", "--regid", "agent", "--clear-groups", "cat", "/proc/%d/environ" % c1],
                     stdout=subprocess.PIPE, stderr=subprocess.STDOUT).stdout
expect(b"PATH=" in env, "Claude'"'"'s environment not read: " + env.decode(errors="replace"))
expect(b"ABSCIND_CGROUP=" not in env, "ABSCIND_CGROUP in Claude'"'"'s environment")
# A model switch: a new Claude, in the same cgroup, and the first tool goes on.
rpc("session/set_config_option", {"sessionId": sid, "configId": "model", "value": "opus"})
prompt(sid, "two")
c2, t2 = pids("claudes")[-1], pids("tools")[-1]
expect(c2 != c1 and until(lambda: cg(c1) == "gone"), "the switch: the first Claude " + where([c1]) + ", the second " + str(c2))
expect(all(cg(q) == S for q in (c2, t1, t2)), "after the switch: " + where([c2, t1, t2]))
# A cancel past the grace: Claude killed, and all in the cgroup with it; the cgroup kept.
i = send("session/prompt", {"sessionId": sid, "prompt": [{"type": "text", "text": "hang"}]})
expect(until(lambda: len(pids("tools")) == 3), "the hanging turn'"'"'s tool")
send("session/cancel", {"sessionId": sid}, notify=True)
r = wait(i, "the cancelled prompt")
expect(r.get("stopReason") == "cancelled", "the cancelled turn: " + json.dumps(r))
t3 = pids("tools")[-1]
expect(until(lambda: all(cg(q) == "gone" for q in (c2, t1, t2, t3))), "left after a cancel past the grace: " + where([c2, t1, t2, t3]))
expect(os.path.isdir(CG + "/session-1"), "session-1 gone after a cancel")
# Then a turn in it again, and the close: all gone, the cgroup too.
prompt(sid, "four")
c3, t4 = pids("claudes")[-1], pids("tools")[-1]
expect(cg(c3) == S and cg(t4) == S, "after the cancel: " + where([c3, t4]))
# A crash: the turn fails, and all in the cgroup goes with Claude; the cgroup kept.
r = wait(send("session/prompt", {"sessionId": sid, "prompt": [{"type": "text", "text": "crash"}]}), "the crash", error=True)
expect("error" in r, "the crashed turn: " + json.dumps(r))
t5 = pids("tools")[-1]
expect(t5 != t4 and until(lambda: all(cg(q) == "gone" for q in (c3, t4, t5))), "left after a crash: " + where([c3, t4, t5]))
expect(os.path.isdir(CG + "/session-1"), "session-1 gone after a crash")
prompt(sid, "six")
c4, t6 = pids("claudes")[-1], pids("tools")[-1]
expect(c4 != c3 and cg(c4) == S and cg(t6) == S, "after the crash: " + where([c4, t6]))
rpc("session/close", {"sessionId": sid})
expect(until(lambda: all(cg(q) == "gone" for q in (c4, t6))), "left after the close: " + where([c4, t6]))
expect(until(lambda: not os.path.exists(CG + "/session-1")), "session-1 left after the close")
p.stdin.close()
p.wait()
def removed():
    try: os.rmdir(CG)
    except OSError: pass
    return not os.path.exists(CG)
expect(until(removed), CG + " not removable")
print("\n".join(out))
'
D_OUT=$(podman exec "$ID" python3 -I -c "$D_PY" 2>&1) || fail "the session cgroup check: $D_OUT"
[ -z "$D_OUT" ] || fail "the session cgroups: $D_OUT"
podman exec "$ID" grep -q 'session cgroups: on, below /sys/fs/cgroup/agent/adapter-900' /tmp/dcheck/adapter.log \
  || fail "the adapter's log: $(podman exec "$ID" cat /tmp/dcheck/adapter.log)"
pass "each Claude session in a cgroup of its own, with what it started: kept across a model switch, emptied by a cancel past the grace and by a crash, gone at the close"
podman exec "$ID" rm -r /tmp/dcheck

# ynjf6zhy: a terminal starts through agentd's wrapper, as root, into its
# adapter's cgroup, then runs as the agent: its uid and gid, and no other
# group. A sleeper it leaves (setsid: out of its group and session) is in
# that cgroup, and goes with it when the session is closed.
call POST "/v1/sandboxes/$ID/agentd/v1/sessions" '{}'; expect 201 "a session for a terminal's cgroup"
TSID=$(jq -r .id <<< "$body")
TAPID=$(podman exec "$ID" pgrep -n -P "$AGENTD_PID")
TCG=$(podman exec "$ID" sed -n 's/^0:://p' "/proc/$TAPID/cgroup")
[[ "$TCG" =~ ^/agent/adapter-[0-9]+$ ]] || fail "the adapter's cgroup: $TCG"
curl -s -N --max-time 20 -H @"$AUTH" "$BASE/v1/sandboxes/$ID/agentd/v1/sessions/$TSID/events" > "$WORK/escape.sse" &
ESC_CURL=$!
call POST "/v1/sandboxes/$ID/agentd/v1/sessions/$TSID/turns" '{"prompt": "escape"}'; expect 202 "a turn whose terminal leaves a sleeper"
for _ in $(seq 100); do grep -q 'sleeper [0-9]' "$WORK/escape.sse" 2> /dev/null && break; sleep 0.1; done
kill "$ESC_CURL" 2> /dev/null || true; wait "$ESC_CURL" 2> /dev/null || true
WHO=$(grep -o 'uid [0-9]* gid [0-9]* groups [0-9][0-9 ]*' "$WORK/escape.sse" | head -1 | sed 's/ *$//')
AUID=$(podman exec "$ID" id -u agent) AGID=$(podman exec "$ID" id -g agent)
[ "$WHO" = "uid $AUID gid $AGID groups $AGID" ] \
  || fail "the terminal's user: '$WHO', not uid $AUID gid $AGID: $(grep -o 'Escape terminal[^"]*\|failed[^"]*' "$WORK/escape.sse" | head -3)"
SLEEPER=$(grep -o 'sleeper [0-9]*' "$WORK/escape.sse" | head -1 | cut -d' ' -f2)
[ -n "$SLEEPER" ] || fail "no sleeper: $(grep -o 'Escape terminal[^"]*\|failed[^"]*' "$WORK/escape.sse" | head -3)"
SCG=$(podman exec "$ID" sed -n 's/^0:://p' "/proc/$SLEEPER/cgroup")
[ "$SCG" = "$TCG" ] || fail "the terminal's sleeper in $SCG, not its adapter's $TCG"
pass "a terminal runs as the agent (uid $AUID, gid $AGID, no other group), in its adapter's cgroup $TCG"
call DELETE "/v1/sandboxes/$ID/agentd/v1/sessions/$TSID"; expect 204 "close it"
for _ in $(seq 50); do [ -z "$(podman exec "$ID" ps -o stat= -p "$SLEEPER")" ] && break; sleep 0.1; done
[ -z "$(podman exec "$ID" ps -o stat= -p "$SLEEPER")" ] || fail "the terminal's sleeper after its session: $(podman exec "$ID" ps -o pid,stat,args -p "$SLEEPER")"
for _ in $(seq 50); do podman exec "$ID" test -e "/sys/fs/cgroup$TCG" || break; sleep 0.1; done
podman exec "$ID" test -e "/sys/fs/cgroup$TCG" && fail "$TCG left after its session"
pass "what a terminal left (setsid) goes with its adapter's cgroup at the session's close"

# The Unix socket.
s=$(curl -s -o /dev/null -w '%{http_code}' --unix-socket "$SOCK" -H @"$AUTH" http://localhost/v1/sandboxes)
[ "$s" = 200 ] || fail "unix socket: $s"; pass "unix socket"
s=$(curl -s -o /dev/null -w '%{http_code}' --unix-socket "$SOCK" http://localhost/v1/sandboxes)
[ "$s" = 401 ] || fail "unix socket without token: $s"; pass "unix socket needs the token too"
[ "$(stat -c %a "$SOCK")" = 600 ] || fail "socket mode"; pass "socket mode 0600"

# Invalid specs.
call PUT /v1/sandboxes/check%2Fbad '{"agent": "gpt"}'; expect 400 "invalid spec"
# Keys and labels are UTF-8 text (C7): they come back in JSON.
call PUT /v1/sandboxes/check%2F%FF '{"agent": "mock"}'; expect 400 "a key that is not UTF-8"
[ "$(jq -r .error <<< "$body")" = "invalid key" ] || fail "its error: $body"
call PUT /v1/sandboxes/check%2Fbad "$(printf '{"agent": "mock", "labels": {"a": "caf\xe9"}}')"; expect 400 "a label that is not UTF-8"
call PUT /v1/sandboxes/check%2Fbad '{"image": "localhost/nope:none"}'; expect 400 "missing image"
call PUT /v1/sandboxes/check%2Fbad '{"secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"from": "control"}}}'; expect 400 "credential missing from control"
call PUT /v1/sandboxes/check%2Fbad '{"secrets": {"HOME": {"from": "control"}}}'; expect 400 "only credentials come from control"
call PUT /v1/sandboxes/check%2Fbad '{"agent": "mock", "egress": {"allow": ["93.184.216.34"]}}'; expect 400 "egress: no IP addresses"
call PUT /v1/sandboxes/check%2Fbad '{"agent": "mock", "egress": {"allow": ["0x7f.1"]}}'; expect 400 "egress: no numeric names"
call PUT /v1/sandboxes/check%2Fbad '{"agent": "mock", "egress": {"deny": []}}'; expect 400 "egress: unknown field"
call PUT /v1/sandboxes/check%2Fbad '{"agent": "mock", "env": {"HTTPS_PROXY": "http://elsewhere"}}'; expect 400 "HTTPS_PROXY is set by control"

# A container that never started (e.g. control stopped halfway).
STALE=abscind-$(printf '%016x' $RUN)
podman create --name "$STALE" --label "abscind.sandbox=$STALE" "$IMAGE" > /dev/null
CREATED="$ID $STALE"
call GET "/v1/sandboxes/$STALE"; expect 200 "a never-started container"
[ "$(jq -r .state <<< "$body")" = exited ] && [ "$(jq -r .detail <<< "$body")" = "never started" ] || fail "stale state: $body"
call DELETE "/v1/sandboxes/$STALE"; expect 204 "delete it"
CREATED="$ID"

# S6: every container's log is a k8s-file of at most 16 MB, whatever the
# host's default driver; GET /v1/info says so.
for c in "$ID" "$PROXY"; do
  LOGCONF=$(podman inspect --format '{{.HostConfig.LogConfig.Type}} {{.HostConfig.LogConfig.Size}}' "$c")
  [ "$LOGCONF" = "k8s-file 16MB" ] || fail "$c's log: $LOGCONF"
done
pass "the sandbox's and the proxy's logs: k8s-file, 16MB (host default: $(podman info --format '{{.Host.LogDriver}}'))"
call GET /v1/info; expect 200 "info"
[ "$(jq -c .logs <<< "$body")" = '{"driver":"k8s-file","maxSize":"16mb"}' ] || fail "info's logs: $(jq -c .logs <<< "$body")"
pass "info says the log driver and size"

# S10: only names control gives out are sandboxes', on DELETE too: neither
# the proxy nor a live sandbox's secrets can be named.
call DELETE "/v1/sandboxes/$PROXY"; expect 404 "DELETE of the proxy's name"
[ "$(podman inspect --format '{{.State.Running}}' "$PROXY")" = true ] || fail "the proxy was removed"
pass "the proxy still runs"
SECRETS=$(podman secret ls --format '{{.Name}}' | grep -c "^$ID-secret-")
[ "$SECRETS" -gt 0 ] || fail "the sandbox has no secrets to check with"
call DELETE "/v1/sandboxes/$ID-secret"; expect 404 "DELETE of a prefix of a sandbox's secrets"
[ "$(podman secret ls --format '{{.Name}}' | grep -c "^$ID-secret-")" = "$SECRETS" ] || fail "its secrets were removed"
pass "its secrets are all there"
call GET "/v1/sandboxes/$ID/agentd/v1/sessions"; expect 200 "the sandbox still works"

# Deletion: idempotent, volumes optionally kept.
call DELETE "/v1/sandboxes/$ID"; expect 204 "delete"
call DELETE "/v1/sandboxes/$ID"; expect 204 "delete again"
call GET "/v1/sandboxes/$ID"; expect 404 "gone"
podman volume exists "$ID-workspace" && fail "volume left behind"
podman secret ls --format '{{.Name}}' | lacks "^$ID-" || fail "secret left behind"
pass "nothing left behind"
CREATED=""

# The events of that sandbox: its states, in order, ending deleted.
sleep 2
kill $EVENTS; EVENTS=""
events() { grep '^data: ' "$1" | cut -c7- | jq -c "select(.sandbox.id == \"$ID\")"; }
[ "$(grep -m1 '^data: ' "$WORK/events" | cut -c7- | jq -r .event)" = synced ] || fail "no synced first: $(head -3 "$WORK/events")"
pass "an empty snapshot, then synced"
STATES=$(events "$WORK/events" | jq -r .sandbox.state | uniq | tr '\n' ' ')
case "$STATES" in
  "creating running exited deleted " | "running exited deleted " | "creating running deleted " | "running deleted ") ;;
  *) fail "event states: $STATES" ;;
esac
pass "events: $STATES"
[ "$(events "$WORK/events" | jq -r '.sandbox.labels["check.name"]' | sort -u)" = one ] || fail "events carry the labels"
[ "$(grep '^data: ' "$WORK/events" | grep -vc '"synced"')" = "$(events "$WORK/events" | wc -l)" ] || fail "the label filter let others through"
pass "events filtered by label"
# Resume after the first event: what follows it, and nothing before.
FIRST=$(grep -m1 '^id: ' "$WORK/events" | cut -c5-)
timeout 3 curl -sN -H @"$AUTH" -H "last-event-id: $FIRST" \
  "$BASE/v1/events?label=check.run=$RUN" > "$WORK/resumed" || true
[ "$(events "$WORK/resumed" | tail -1 | jq -r .sandbox.state)" = deleted ] || fail "resume: $(cat "$WORK/resumed")"
grep '^id: ' "$WORK/resumed" | cut -c5- | while read -r id; do
  # The snapshot and synced carry the resume point itself.
  [ "$id" = "$FIRST" ] || [ "${#id}" -gt "${#FIRST}" ] || [[ "$id" > "$FIRST" ]] || fail "resume replays $id, before $FIRST"
done
pass "events resume after Last-Event-ID"
status=$(curl -s -o /dev/null -w '%{http_code}' -H @"$AUTH" -H 'last-event-id: 12x' "$BASE/v1/events")
[ "$status" = 400 ] || fail "bad Last-Event-ID: $status"; pass "bad Last-Event-ID: 400"

call PUT "/v1/sandboxes/check%2F$RUN%2Ftwo" '{"agent": "mock"}'; expect 201 "create another"
ID2=$(jq -r .id <<< "$body"); CREATED="$ID2"
call DELETE "/v1/sandboxes/$ID2?keepVolume=1"; expect 204 "delete, keeping volumes"
KEPT="$ID2-workspace $ID2-claude"
podman volume exists "$ID2-workspace" || fail "volume not kept"; pass "volume kept"
CREATED=""
call GET "/v1/volumes?key=check/$RUN/two"; expect 200 "list kept volumes"
[ "$(jq -r '.volumes[0].id' <<< "$body")" = "$ID2" ] && [ "$(jq -r '.volumes[0].inUse' <<< "$body")" = false ] \
  && [ "$(jq '.volumes[0].volumes | length' <<< "$body")" = 2 ] || fail "kept volumes: $body"
call PUT "/v1/sandboxes/check%2F$RUN%2Ftwo" '{"agent": "mock"}'; expect 201 "recreate on kept volumes"
[ "$(jq -r .volumesReused <<< "$body")" = true ] || fail "volumesReused: $body"; pass "volumesReused"
CREATED="$ID2"
call GET "/v1/volumes?key=check/$RUN/two"; expect 200 "volumes in use"
[ "$(jq -r '.volumes[0].inUse' <<< "$body")" = true ] || fail "inUse: $body"
call DELETE "/v1/sandboxes/$ID2?keepVolume=1"; expect 204 "delete again, keeping volumes"
CREATED=""
call DELETE "/v1/sandboxes/$ID2"; expect 204 "delete what is gone, without keepVolume"
podman volume exists "$ID2-workspace" && fail "kept volumes not removed"
pass "kept volumes removed"
KEPT=""

# Relay mode: no port; the host attaches through us.
RSPEC=$(jq -cn --arg img "$RELAY_IMAGE" --arg run "$RUN" '{image: $img, agent: "mock", mode: "relay", labels: {"check.run": $run}}')
call PUT "/v1/sandboxes/check%2F$RUN%2Frelay" "$RSPEC"; expect 201 "create in relay mode"
RID=$(jq -r .id <<< "$body"); CREATED="$RID"
[ "$(jq -r .mode <<< "$body")" = relay ] || fail "mode: $body"; pass "the record says relay"
[ -z "$(podman port "$RID")" ] || fail "a port is published: $(podman port "$RID")"; pass "no port published"
call GET "/v1/sandboxes/$RID/agentd/v1/sessions"; expect 502 "no agentd HTTP API in relay mode"
call GET "/v1/sandboxes/$RID/attach?epoch=1"; expect 426 "attach without a WebSocket"
call GET "/v1/sandboxes/$RID/attach"; expect 400 "attach without an epoch"
# A WebSocket from another origin, whatever its credential (S4a).
WS=(-H 'connection: Upgrade' -H 'upgrade: websocket' -H 'sec-websocket-version: 13' -H 'sec-websocket-key: dGhlIHNhbXBsZSBub25jZQ==')
status=$(curl -s -o /dev/null -w '%{http_code}' --max-time 5 "${WS[@]}" -H @"$AUTH" \
  -H 'origin: http://127.0.0.1:7777' "$BASE/v1/sandboxes/$RID/attach?epoch=1")
[ "$status" = 403 ] || fail "a WebSocket from another origin, with Bearer: $status"
status=$(curl -s -o /dev/null -w '%{http_code}' --max-time 5 "${WS[@]}" -H @"$AUTH" \
  -H 'sec-fetch-site: same-site' "$BASE/v1/sandboxes/$RID/attach?epoch=1")
[ "$status" = 403 ] || fail "a WebSocket from the same site, with Bearer: $status"
pass "a WebSocket from another origin or site: refused, whatever its credential"
podman exec --user agent "$RID" sh -c "echo \"written by the sandbox's user\" > /workspace/README.md && chmod 600 /workspace/README.md"
"$HERE/_build/default/sandbox/test/attach_check.exe" "$PORT" "$AUTH" "$RID" || fail "attach"
podman exec --user agent "$RID" rm /workspace/README.md

# Suspend and resume (A5). Pause: the processes kept, frozen; resume goes
# on with them. Stop: the container stopped; resume starts it again.
# Both idempotent; an attach while suspended is refused with a reason.
pid() { podman inspect --format '{{.State.Pid}}' "$RID"; }
PID0=$(pid)
call POST "/v1/sandboxes/$RID/suspend?mode=pause" '{}'; expect 200 "pause"
[ "$(jq -c '[.state, .suspended]' <<< "$body")" = '["paused","pause"]' ] || fail "paused: $body"
call POST "/v1/sandboxes/$RID/suspend?mode=pause" '{}'; expect 200 "pause again: the same answer"
call GET "/v1/sandboxes/$RID/attach?epoch=9"; expect 409 "attach while paused"
[ "$(jq -r .reason <<< "$body")" = suspended ] || fail "the refusal's reason: $body"
call POST "/v1/sandboxes/$RID/resume" '{}'; expect 200 "resume after pause"
[ "$(jq -c '[.state, .suspended]' <<< "$body")" = '["running",null]' ] && [ "$(pid)" = "$PID0" ] \
  || fail "after pause: $body, pid $(pid) (was $PID0)"
call POST "/v1/sandboxes/$RID/resume" '{}'; expect 200 "resume again: nothing to do"
pass "pause: frozen, attach refused, resumed with the same processes"
call POST "/v1/sandboxes/$RID/suspend" '{}'; expect 200 "stop (the default)"
[ "$(jq -c '[.state, .suspended]' <<< "$body")" = '["exited","stop"]' ] \
  && [ "$(podman inspect --format '{{.State.Running}}' "$RID")" = false ] || fail "stopped: $body"
call POST "/v1/sandboxes/$RID/suspend?mode=stop" '{}'; expect 200 "stop again: the same answer"
call POST "/v1/sandboxes/$RID/suspend?mode=pause" '{}'; expect 409 "pausing a stopped sandbox"
call POST "/v1/sandboxes/$RID/suspend?mode=nap" '{}'; expect 400 "an unknown mode"
call POST "/v1/sandboxes/$RID/resume" '{}'; expect 200 "resume after stop"
[ "$(jq -c '[.state, .suspended]' <<< "$body")" = '["running",null]' ] && [ "$(pid)" != "$PID0" ] \
  && podman exec "$RID" pgrep -x agentd > /dev/null || fail "after stop: $body"
podman exec --user agent "$RID" sh -c "echo \"written by the sandbox's user\" > /workspace/README.md && chmod 600 /workspace/README.md"
"$HERE/_build/default/sandbox/test/attach_check.exe" "$PORT" "$AUTH" "$RID" > /dev/null || fail "attach after resume"
podman exec --user agent "$RID" rm /workspace/README.md
pass "stop: stopped, resumed in the same container, agentd attachable again"
# A resume whose agentd never becomes ready (a script that sleeps in its
# place): an error each time, never a 200 for a container left running, and
# the sandbox as it was. Its log has the readiness line of its first run,
# which must not count: hence the second between that run and the resume.
call PUT "/v1/sandboxes/check%2F$RUN%2Funready" '{"agent": "mock"}'; expect 201 "a sandbox whose agentd will not start"
NRID=$(jq -r .id <<< "$body"); OTHERS=$CREATED; CREATED="$CREATED $NRID"
AGENTD=/opt/agent/bin/agentd
unready() { # SUSPENDED WHAT: a resume fails on readiness, and leaves the record exited, with that suspended
  call POST "/v1/sandboxes/$NRID/resume" '{}'; expect 500 "$2"
  grep -q 'did not become ready' <<< "$body" || fail "$2: $body"
  call GET "/v1/sandboxes/$NRID"
  [ "$(jq -c '[.state, .suspended]' <<< "$body")" = "[\"exited\",$1]" ] || fail "the record after it ($2): $body"
}
sleep 1.1
call POST "/v1/sandboxes/$NRID/suspend" '{}'; expect 200 "stop it"
podman cp "$NRID:$AGENTD" "$WORK/agentd.real"
printf '#!/bin/sh\nexec sleep 1000\n' > "$WORK/agentd.sleeps"; chmod 755 "$WORK/agentd.sleeps" "$WORK/agentd.real"
podman cp "$WORK/agentd.sleeps" "$NRID:$AGENTD"
unready '"stop"' "resume, agentd not ready"
unready '"stop"' "resume again, agentd not ready"
podman cp "$WORK/agentd.real" "$NRID:$AGENTD"
call POST "/v1/sandboxes/$NRID/resume" '{}'; expect 200 "resume, agentd there again"
[ "$(jq -c '[.state, .suspended]' <<< "$body")" = '["running",null]' ] || fail "resumed: $body"
# The same for one that stopped by itself: not set aside, before or after.
sleep 1.1
podman stop --time 5 "$NRID" > /dev/null
podman cp "$WORK/agentd.sleeps" "$NRID:$AGENTD"
unready null "resume of one that exited, agentd not ready"
unready null "resume of it again, agentd not ready"
call DELETE "/v1/sandboxes/$NRID"; expect 204 "delete it"; CREATED=$OTHERS
rm -f "$WORK/agentd.real" "$WORK/agentd.sleeps"
pass "resume, agentd never ready: an error each time, stopped again, suspended as it was; then resumed"

# The agent as a separate user (1n637zdc): agentd is root, the agent's
# processes are agent's, and as agent nothing of agentd's can be reached.
[ "$(podman exec "$RID" ps -o user= -C agentd | sort -u)" = root ] || fail "agentd's user"
[ "$(podman exec "$RID" ps -o user= -C mock_adapter | sort -u)" = agent ] || fail "the adapter's user"
pass "agentd runs as root, the agent as agent"
# Measured on the adapter agentd started (not a podman exec): no
# supplementary groups (root's group was one: S2), no capabilities.
ADAPTER_PID=$(podman exec "$RID" pgrep -o -x mock_adapter)
ADAPTER=$(podman exec "$RID" grep -E '^(Uid|Gid|Groups|CapInh|CapPrm|CapEff|CapAmb|NoNewPrivs):' "/proc/$ADAPTER_PID/status" \
  | tr -s '\t ' ' ' | sed 's/ $//' | tr '\n' ';')
[ "$ADAPTER" = "Uid: 1000 1000 1000 1000;Gid: 1000 1000 1000 1000;Groups:;CapInh: 0000000000000000;CapPrm: 0000000000000000;CapEff: 0000000000000000;CapAmb: 0000000000000000;NoNewPrivs: 1;" ] \
  || fail "the adapter's credentials: $ADAPTER"
# Every process of the agent's, not only the adapter: none has a group
# beyond its own (and there is at least one).
AGENT_PROCS=$(podman exec "$RID" sh -c 'for f in /proc/[0-9]*/status; do
  grep -q "^Uid:[[:space:]]*1000[[:space:]]" "$f" 2> /dev/null && grep "^Groups:" "$f"; done' | tr -s '\t ' ' ' | sed 's/ $//' | sort | uniq -c)
[ -n "$AGENT_PROCS" ] && ! grep -qv ' Groups:$' <<< "$AGENT_PROCS" || fail "the agent's processes' groups: $AGENT_PROCS"
pass "the adapter: the agent's uid and gid, no supplementary groups, no capabilities; no groups for any of the agent's processes"
AGENTD_PID=$(podman exec "$RID" pgrep -o -x agentd)
# Root can (so that the agent's failures below mean something).
podman exec "$RID" cat /run/secrets/agentd-token > /dev/null 2>&1 || fail "root cannot read the token: the check is void"
podman exec "$RID" cat "/proc/$AGENTD_PID/environ" > /dev/null 2>&1 || fail "root cannot read agentd's environ: the check is void"
echo '{"status":{"token":"x"}}' | podman exec -i "$RID" agentd attach 2>&1 | has '"error"' \
  || fail "root cannot reach agentd's socket: the check is void"
podman exec --user agent "$RID" cat /run/secrets/agentd-token > /dev/null 2>&1 && fail "the agent can read the token"
podman exec --user agent "$RID" cat "/proc/$AGENTD_PID/environ" > /dev/null 2>&1 && fail "the agent can read agentd's environment"
# Memory: at an address agentd has mapped (byte 0 fails for anyone); the
# agent reads its own, so the method works.
MEM_PY='
import sys
pid = sys.argv[1]
addr = int(sys.argv[2] if len(sys.argv) > 2 else open("/proc/self/maps").readline().split("-")[0], 16)
try:
    with open("/proc/%s/mem" % pid, "rb", buffering=0) as f: f.seek(addr); print(len(f.read(1)))
except OSError as e: print(type(e).__name__)'
AGENTD_ADDR=$(podman exec "$RID" head -1 "/proc/$AGENTD_PID/maps" | cut -d- -f1)
[ -n "$AGENTD_ADDR" ] || fail "root cannot read agentd's maps: the check is void"
[ "$(podman exec --user agent "$RID" python3 -c "$MEM_PY" self)" = 1 ] || fail "the agent cannot read its own memory: the check is void"
[ "$(podman exec --user agent "$RID" python3 -c "$MEM_PY" "$AGENTD_PID" "$AGENTD_ADDR")" = PermissionError ] \
  || fail "the agent can read agentd's memory: $(podman exec --user agent "$RID" python3 -c "$MEM_PY" "$AGENTD_PID" "$AGENTD_ADDR")"
echo '{"status":{"token":"x"}}' | podman exec -i --user agent "$RID" agentd attach > "$WORK/out2" 2>&1  || true
grep -q 'cannot connect' "$WORK/out2" || fail "the agent can reach agentd's socket: $(cat "$WORK/out2")"
pass "as agent: no token, no /proc/agentd (environ, mem), no socket"

# Import and export (A3): code in as bundles from the client's own
# repository, at any time; the task branch out as bundles.
in_sandbox() { podman exec --user agent --workdir /workspace "$RID" "$@"; }
import() { # BUNDLE QUERY: sets $status, $body
  status=$(curl -s -o "$WORK/body" -w '%{http_code}' -X PUT -H @"$AUTH" \
    -H 'content-type: application/x-git-bundle' --data-binary "@$1" "$BASE/v1/sandboxes/$RID/import?$2")
  body=$(cat "$WORK/body")
}
git init -q -b main "$WORK/origin" && git -C "$WORK/origin" config user.name host && git -C "$WORK/origin" config user.email h@x
echo base > "$WORK/origin/file" && git -C "$WORK/origin" add file && git -C "$WORK/origin" commit -q -m base
BASE1=$(git -C "$WORK/origin" rev-parse main)
git -C "$WORK/origin" bundle create -q "$WORK/in1.bundle" main
import "$WORK/in1.bundle" "branch=main&start=task"; expect 200 "first import"
[ "$(jq -r .created <<< "$body")" = true ] && [ "$(jq -r .head <<< "$body")" = task ] \
  && [ "$(jq -r .upstream.main <<< "$body")" = "$BASE1" ] || fail "first import: $body"
[ "$(in_sandbox cat file)" = base ] || fail "the working tree after the first import"
import "$WORK/in1.bundle" "branch=main&start=task"; expect 200 "the same import again"
[ "$(jq -r .created <<< "$body")" = false ] || fail "idempotence: $body"
# The agent works (uncommitted); main moves on and comes in: upstream only.
in_sandbox git config user.name checker && in_sandbox git config user.email c@x
in_sandbox sh -c 'echo changed > file'
echo more > "$WORK/origin/other" && git -C "$WORK/origin" add other && git -C "$WORK/origin" commit -q -m more
git -C "$WORK/origin" bundle create -q "$WORK/in2.bundle" main
import "$WORK/in2.bundle" "branch=main"; expect 200 "a later import"
[ "$(jq -r .upstream.main <<< "$body")" = "$(git -C "$WORK/origin" rev-parse main)" ] || fail "upstream/main: $body"
[ "$(in_sandbox git rev-parse task)" = "$BASE1" ] && [ "$(in_sandbox cat file)" = changed ] \
  || fail "a later import touched the agent's work"
pass "import: upstream refs only; the agent's branch and working tree untouched"
# Untracked files (one with a space, one with a newline) and an ignored one.
in_sandbox sh -c 'echo s > "scratch notes.txt"; echo n > "line
break"; echo i > ignored.log; echo ignored.log >> .git/info/exclude'
call GET "/v1/sandboxes/$RID/git"; expect 200 "git status"
[ "$(jq -r .head <<< "$body")" = task ] && [ "$(jq -r .dirty <<< "$body")" = true ] \
  && [ "$(jq -r .modified <<< "$body")" = 1 ] && [ "$(jq -r .untrackedTruncated <<< "$body")" = false ] \
  && [ "$(jq -c '.untracked | sort' <<< "$body")" = '["line\nbreak","scratch notes.txt"]' ] \
  && [ "$(jq -r .branches.task <<< "$body")" = "$BASE1" ] \
  && [ "$(jq -r .upstream.main <<< "$body")" = "$(git -C "$WORK/origin" rev-parse main)" ] || fail "git status: $body"
status=$(curl -s -o /dev/null -w '%{http_code}' -X PUT -H @"$AUTH" -H 'content-type: application/json' \
  --data '{}' "$BASE/v1/sandboxes/$RID/import?branch=main"); [ "$status" = 415 ] || fail "import as JSON: $status"
import "$WORK/in1.bundle" "branch=nope"; expect 200 "a branch the bundle lacks, on an existing repository: just a fetch"
# Export the task branch against the base the host gave it.
curl -s -o "$WORK/task.bundle" -w '%{http_code}' -H @"$AUTH" \
  "$BASE/v1/sandboxes/$RID/export?ref=task&base=$BASE1&commitDirty=tracked&message=from%20the%20check%0A%0ATrailer:%20x" > "$WORK/code"
[ "$(cat "$WORK/code")" = 200 ] || fail "export task: $(cat "$WORK/task.bundle")"
git clone -q "$WORK/in1.bundle" "$WORK/repo" -b main
git -C "$WORK/repo" bundle verify -q "$WORK/task.bundle" > /dev/null 2>&1 || fail "the incremental bundle does not apply"
git -C "$WORK/repo" fetch -q "$WORK/task.bundle" task:task
[ "$(git -C "$WORK/repo" show task:file)" = changed ] && [ "$(git -C "$WORK/repo" log -1 --format=%s task)" = "from the check" ] \
  && [ "$(git -C "$WORK/repo" log -1 --format='%(trailers:key=Trailer,valueonly)' task | head -1)" = x ] \
  || fail "the exported branch"
[ -z "$(git -C "$WORK/repo" ls-tree --name-only task -- 'scratch notes.txt' ignored.log)" ] \
  || fail "commitDirty=tracked committed untracked or ignored files"
call GET "/v1/sandboxes/$RID/git"
[ "$(jq -r .modified <<< "$body")" = 0 ] && [ "$(jq -r '.untracked | length' <<< "$body")" = 2 ] || fail "after tracked: $body"
pass "export (commitDirty=tracked): the tracked changes committed, untracked files left and listed, base..task as a bundle that applies"
TIP1=$(git -C "$WORK/repo" rev-parse task)
curl -s -o "$WORK/all.bundle" -w '%{http_code}' -H @"$AUTH" \
  "$BASE/v1/sandboxes/$RID/export?ref=task&base=$TIP1&commitDirty=all" > "$WORK/code"
[ "$(cat "$WORK/code")" = 200 ] || fail "export all: $(cat "$WORK/all.bundle")"
git -C "$WORK/repo" fetch -q "$WORK/all.bundle" task:task
[ "$(git -C "$WORK/repo" show 'task:scratch notes.txt')" = s ] \
  && [ -z "$(git -C "$WORK/repo" ls-tree --name-only task -- ignored.log)" ] || fail "commitDirty=all"
in_sandbox sh -c 'mkdir many && for i in $(seq 201); do : > many/$i; done'
call GET "/v1/sandboxes/$RID/git"
[ "$(jq -r '.untracked | length' <<< "$body")" = 200 ] && [ "$(jq -r .untrackedTruncated <<< "$body")" = true ] \
  || fail "the untracked cap: $(jq -c '{n: (.untracked | length), untrackedTruncated}' <<< "$body")"
in_sandbox rm -r many
call GET "/v1/sandboxes/$RID/export?ref=task&commitDirty=yes"; expect 400 "an invalid commitDirty"
pass "export (commitDirty=all): untracked files committed, ignored ones not; at most 200 untracked paths listed"
call GET "/v1/sandboxes/$RID/export?ref=upstream/main&commitDirty=1"; expect 409 "commitDirty when HEAD is not on ref"
[ "$(jq -r .reason <<< "$body")" = not_on_ref ] || fail "reason: $body"
call GET "/v1/sandboxes/$RID/export?ref=--upload-pack=x"; expect 400 "an invalid ref"
call GET "/v1/sandboxes/$RID/export?ref=task&base=task"; expect 409 "nothing to export"
[ "$(jq -r .reason <<< "$body")" = nothing_to_export ] || fail "reason: $body"
# busy (pt6w50dr), GET /v1/sandboxes/ID/busy, opt-in: false when idle (which
# also shows /proc readable on this image), true with a foreign process
# (a background sleep, reparented to PID 1), false again once it is gone;
# null when paused or in http mode, or when agentd does not answer (the
# 5 s bound), false when exited. attach_check checks it attached, idle,
# and during a turn.
# busy_of ID WHAT: the record's [busy, activity], status 200 required.
busy_of() { call GET "/v1/sandboxes/$1/busy"; [ "$status" = 200 ] || fail "$2: status $status: $body"; jq -c '[.busy, .activity]' <<< "$body"; }
B=$(busy_of "$RID" "the record, idle")
# The channel and the last seq by type only: attach_check, which used this
# sandbox before, checks their values.
[ "$(jq -c '[.[0], (.[1] | del(.channel, .lastSeq)), (.[1].channel | type), (.[1].lastSeq | type)]' <<< "$B")" \
  = '[false,{"turnInProgress":false,"prompts":[],"terminals":0,"processes":0},"string","number"]' ] \
  || fail "busy, idle: $B; control: $(grep 'busy:' "$WORK/log" | tail -3)"
call GET /v1/sandboxes; [ "$(jq '[.sandboxes[] | has("busy") or has("activity")] | any' <<< "$body")" = false ] \
  || fail "busy in the listing"
call GET "/v1/sandboxes/$RID"; [ "$(jq 'has("busy") or has("activity")' <<< "$body")" = false ] || fail "busy in the record"
call GET "/v1/sandboxes/abscind-0000000000000000/busy"; expect 404 "busy of no sandbox"
podman exec --user agent "$RID" sh -c 'sleep 60 > /dev/null 2>&1 &'
B=$(busy_of "$RID" "the record, a background sleep")
[ "$(jq -c '.[0]' <<< "$B")" = true ] && [ "$(jq '.[1].processes' <<< "$B")" -ge 1 ] || fail "busy with a background sleep: $B"
podman exec --user agent "$RID" pkill -x sleep
for _ in $(seq 20); do B=$(busy_of "$RID" "the record, the sleep killed"); [ "$(jq -c '.[0]' <<< "$B")" = false ] && break; sleep 0.2; done
[ "$(jq -c '.[0]' <<< "$B")" = false ] || fail "busy after the sleep is killed: $B"
call POST "/v1/sandboxes/$RID/suspend?mode=pause" '{}'; expect 200 "pause"
B=$(busy_of "$RID" "the record, paused"); [ "$B" = '[null,null]' ] || fail "busy, paused: $B"
call POST "/v1/sandboxes/$RID/resume" '{}'; expect 200 "resume"
call POST "/v1/sandboxes/$RID/suspend" '{}'; expect 200 "stop"
B=$(busy_of "$RID" "the record, stopped"); [ "$B" = '[false,null]' ] || fail "busy, stopped: $B"
call POST "/v1/sandboxes/$RID/resume" '{}'; expect 200 "resume"
podman exec "$RID" pkill -STOP -x agentd
T0=$(ms); B=$(busy_of "$RID" "the record, agentd stopped"); T=$(( $(ms) - T0 ))
# Suspend asks agentd too, with the lock held: an error within its bound,
# the sandbox as it was, and the lock free for the next one.
T1=$(ms); call POST "/v1/sandboxes/$RID/suspend" '{}'; expect 502 "suspend, agentd stopped"; T1=$(( $(ms) - T1 ))
grep -q 'no answer within 5 s' <<< "$body" && [ "$T1" -lt 8000 ] || fail "suspend with agentd stopped: $body after $T1 ms"
call GET "/v1/sandboxes/$RID"; [ "$(jq -c '[.state, .suspended]' <<< "$body")" = '["running",null]' ] || fail "after it: $body"
T2=$(ms); call POST "/v1/sandboxes/$RID/suspend?mode=pause&force=1" '{}'; expect 200 "pause by force, agentd stopped"
[ $(( $(ms) - T2 )) -lt 4000 ] || fail "the forced pause took $(( $(ms) - T2 )) ms"
call POST "/v1/sandboxes/$RID/resume" '{}'; expect 200 "resume"
podman exec "$RID" pkill -CONT -x agentd
[ "$B" = '[null,null]' ] && [ "$T" -lt 8000 ] || fail "busy with agentd stopped: $B after $T ms"
grep -q "$RID: busy: cannot tell (no answer within 5 s)" "$WORK/log" || fail "control did not log the unanswered read"
call PUT "/v1/sandboxes/check%2F$RUN%2Fbusyhttp" '{"agent": "mock"}'; expect 201 "an http-mode sandbox"
HID=$(jq -r .id <<< "$body"); CREATED="$CREATED $HID"
B=$(busy_of "$HID" "the record, http mode"); [ "$B" = '[null,null]' ] || fail "busy, http mode: $B"
call DELETE "/v1/sandboxes/$HID"; expect 204 "delete it"; CREATED="$RID"
pass "busy: idle false, a background process true, paused null, stopped false, agentd stopped null ($T ms), http mode null, not in the record nor the listing"
pass "suspend with agentd stopped: 502 ($T1 ms), still running, the lock free; with force=1, paused"
# Export during a turn that does not end (C5): attach_check holds a turn
# open, export is refused, then forced with commitDirty=all; the bundle
# holds a file written before the export and never committed. A stop and
# a resume first: a fresh agentd, as attach_check requires (it fails on a
# channel already used, whose frames it would number as repeats).
call POST "/v1/sandboxes/$RID/suspend" '{}'; expect 200 "stop, for a fresh agentd"
call POST "/v1/sandboxes/$RID/resume" '{}'; expect 200 "resume, for a fresh agentd"
podman exec "$RID" pgrep -x agentd > /dev/null || fail "agentd after resume"
podman exec --user agent "$RID" sh -c "echo \"written by the sandbox's user\" > /workspace/README.md && chmod 600 /workspace/README.md"
[ "$(in_sandbox git status --porcelain -- README.md)" = "?? README.md" ] || fail "README.md not untracked: $(in_sandbox git status --porcelain)"
"$HERE/_build/default/sandbox/test/attach_check.exe" "$PORT" "$AUTH" "$RID" "$WORK/forced.bundle" | grep -E 'export|pause' \
  || fail "attach, export during a turn"
git -C "$WORK/repo" fetch -q "$WORK/forced.bundle" task:forced || fail "the forced bundle does not apply"
[ "$(git -C "$WORK/repo" show forced:README.md)" = "written by the sandbox's user" ] \
  && [ -z "$(git -C "$WORK/repo" ls-tree --name-only task -- README.md)" ] || fail "the forced export's README.md"
pass "export during a turn: 409 turn_in_progress; force=1 and commitDirty=all bundle what was never committed"
[ -z "$(podman exec "$RID" sh -c 'ls /tmp/abscind-export-* 2> /dev/null')" ] || fail "temporary bundles left"
pass "409 reasons; no temporary bundle left"
call DELETE "/v1/sandboxes/$RID/upstream?branch=main"; expect 204 "prune an upstream ref"
call GET "/v1/sandboxes/$RID/git"
[ "$(jq -r '.upstream.main // "gone"' <<< "$body")" = gone ] || fail "pruned: $body"
# gsjee8gp, in relay mode: an agent that does not read is killed, with
# what it started, by a second agentd relay in this sandbox, as root with
# the container's capabilities (as the first) and the agent as `agent`.
# Its agent starts a child and never reads; a frame over 256 KiB is
# acknowledged, then the write stalls for --agent-write-timeout.
podman exec "$RID" sh -c 'mkdir -m 755 /tmp/stall && printf "%s\n" stall-check-token-0123456789 > /tmp/stall/token && chmod 600 /tmp/stall/token
printf "#!/bin/sh\nsleep 300 &\necho \$! > /tmp/stall-child\nexec sleep 300\n" > /tmp/stall/agent.sh && chmod 755 /tmp/stall/agent.sh'
podman exec -d "$RID" agentd relay --adapter-cmd /tmp/stall/agent.sh --agent-user agent --workspace /tmp/stall/ws \
  --token-file /tmp/stall/token --socket /tmp/stall/run/attach.sock --mcp-socket /tmp/stall/mcp/mcp.sock \
  --agent-write-timeout 2 --linger 5
STALL_PY='
import json, socket, sys, time
deadline = time.time() + 10
while not __import__("os").path.exists("/tmp/stall/run/attach.sock"):
    if time.time() > deadline: sys.exit("no socket")
    time.sleep(0.1)
s = socket.socket(socket.AF_UNIX); s.connect("/tmp/stall/run/attach.sock"); s.settimeout(15)
hello = {"attach": {"token": "stall-check-token-0123456789", "epoch": 1}}
frame = {"seq": 1, "msg": {"jsonrpc": "2.0", "id": "1:1", "method": "initialize", "params": {"padding": "x" * (1 << 20)}}}
s.sendall((json.dumps(hello) + "\n" + json.dumps(frame) + "\n").encode())
buf = b""
while True:
    try: data = s.recv(65536)
    except socket.timeout: break
    if not data: break
    buf += data
    for line in buf.split(b"\n"):
        if line.startswith(b"{") and "exit" in json.loads(line):
            print(json.dumps(json.loads(line)["exit"])); sys.exit(0)
sys.exit("no exit frame: " + buf.decode()[-300:])
'
STALL_EXIT=$(podman exec "$RID" python3 -I -c "$STALL_PY") || fail "the stalled agent: $STALL_EXIT"
[ "$STALL_EXIT" = '{"status": {"signal": "SIGKILL"}}' ] || fail "the stalled agent's exit: $STALL_EXIT"
STALL_CHILD=$(podman exec "$RID" cat /tmp/stall-child)
for _ in $(seq 30); do [ -z "$(podman exec "$RID" ps -o stat= -p "$STALL_CHILD")" ] && break; sleep 0.1; done
[ -z "$(podman exec "$RID" ps -o stat= -p "$STALL_CHILD")" ] || fail "the stalled agent's child: $(podman exec "$RID" ps -o pid,stat,args -p "$STALL_CHILD")"
pass "relay mode: an agent that does not read is killed (SIGKILL), its child with it"
call DELETE "/v1/sandboxes/$RID"; expect 204 "delete the relay sandbox"
CREATED=""

# Import into a fresh workspace: refused if it has files; a failed first
# import can be retried.
call PUT "/v1/sandboxes/check%2F$RUN%2Fthree" '{"agent": "mock"}'; expect 201 "a sandbox for imports"
RID=$(jq -r .id <<< "$body"); CREATED="$RID"
head -c 10000 /dev/urandom > "$WORK/origin/big" && git -C "$WORK/origin" add big && git -C "$WORK/origin" commit -q -m big
git -C "$WORK/origin" bundle create -q "$WORK/big.bundle" main
import "$WORK/big.bundle" "branch=main"; expect 413 "a bundle over --max-import"
[ "$(jq -r .reason <<< "$body")" = too_large ] || fail "reason: $body"
in_sandbox touch stray
import "$WORK/in1.bundle" "branch=main"; expect 409 "files but no checkout"
[ "$(jq -r .reason <<< "$body")" = workspace_not_empty ] || fail "reason: $body"
in_sandbox rm stray
import "$WORK/in1.bundle" "branch=nope"; expect 400 "a first import of a branch the bundle lacks"
import "$WORK/in1.bundle" "branch=main"; expect 200 "the first import, retried"
[ "$(jq -r .created <<< "$body")" = true ] && [ "$(in_sandbox cat file)" = base ] || fail "retried import: $body"
call DELETE "/v1/sandboxes/$RID"; expect 204 "delete it"
CREATED=""

# Transfers (rypn4hjq): what the client paces is on control's side, what
# runs in the sandbox is under its lock and by --transfer-deadline (15 s
# here). Each part on a sandbox of its own, deleted by the part.
[ -z "$(ls -A "$WORK/state/transfer")" ] || fail "a transfer's file left from before startup: $(ls "$WORK/state/transfer")"
pass "transfer/: emptied at startup"
transfers_empty() { # WHAT: transfer/ empty within 5 s
  for _ in $(seq 50); do [ -z "$(ls -A "$WORK/state/transfer")" ] && return 0; sleep 0.1; done
  fail "$1: transfer/ holds $(ls "$WORK/state/transfer")"
}
xfer_sandbox() { # NAME: a mock sandbox with a repository, its id in $XS
  call PUT "/v1/sandboxes/check%2F$RUN%2F$1" '{"agent": "mock"}'; expect 201 "a sandbox for transfers ($1)"
  XS=$(jq -r .id <<< "$body"); CREATED="$XS"
  RID=$XS import "$WORK/in1.bundle" "branch=main"; expect 200 "its first import"
  podman exec --user agent --workdir /workspace "$XS" sh -c 'git config user.name c && git config user.email c@x'
}
xs() { podman exec --user agent --workdir /workspace "$XS" "$@"; }
# (a) A delete during a slow download goes ahead, and the download, from
# control's copy, completes. Meanwhile another export is refused. Over
# the Unix socket, whose buffers are small: over TCP's loopback the
# kernel would take the whole bundle at once, and the stream would end
# on control's side long before the client has read it.
xfer_sandbox xa
xs sh -c 'head -c 2500000 /dev/urandom > big && git add big && git commit -qm big'
curl -s --unix-socket "$SOCK" --limit-rate 200k -o "$WORK/slow.bundle" -w '%{http_code} %{exitcode}' -H @"$AUTH" \
  "http://localhost/v1/sandboxes/$XS/export?ref=main" > "$WORK/slow.code" &
SLOW=$!
for _ in $(seq 100); do [ -s "$WORK/slow.bundle" ] && break; sleep 0.1; done
[ -s "$WORK/slow.bundle" ] || fail "the slow download did not start"
call GET "/v1/sandboxes/$XS/export?ref=main"; expect 409 "an export during another"
[ "$(jq -r .reason <<< "$body")" = transfer_in_progress ] || fail "its reason: $body"
T0=$(ms); call DELETE "/v1/sandboxes/$XS"; expect 204 "a delete during a slow download"; CREATED=""
[ $(( $(ms) - T0 )) -lt 10000 ] || fail "the delete waited $(( $(ms) - T0 )) ms for the download"
wait "$SLOW" || true
[ "$(cat "$WORK/slow.code")" = "200 0" ] || fail "the download, after its sandbox's delete: $(cat "$WORK/slow.code")"
git init -q "$WORK/verify" && git -C "$WORK/verify" bundle verify -q "$WORK/slow.bundle" > /dev/null 2>&1 \
  || fail "the downloaded bundle does not verify"
transfers_empty "after the slow download"
pass "a delete during a slow download: not held off (204), the download completes from control's copy"
# Over --max-export: 413 too_large, counted on control's side.
xfer_sandbox xb
xs sh -c 'head -c 3500000 /dev/urandom > big && git add big && git commit -qm big'
call GET "/v1/sandboxes/$XS/export?ref=main"; expect 413 "an export over --max-export"
[ "$(jq -r .reason <<< "$body")" = too_large ] || fail "its reason: $body"
transfers_empty "after the export over the bound"
# GET …/git beside the agent: the index is not refreshed (index.lock is not
# taken), where a plain git status would write it.
index() { xs sha256sum .git/index; }
xs touch -d '1 hour ago' file
IDX=$(index); call GET "/v1/sandboxes/$XS/git"; expect 200 "git state, the index to refresh"
[ "$(index)" = "$IDX" ] || fail "GET …/git wrote the index"
xs git status > /dev/null; [ "$(index)" != "$IDX" ] || fail "git status did not write the index either: the check shows nothing"
# A repository whose git never returns (a clean filter that sleeps): GET
# …/git answers 504 sandbox_timeout at the deadline.
xs sh -c 'printf "* filter=slow\n" > .gitattributes && git config filter.slow.clean "sleep 1000" && touch -d "2 hours ago" file'
T0=$(ms); call GET "/v1/sandboxes/$XS/git"; expect 504 "git state, git hanging"
[ "$(jq -r .reason <<< "$body")" = sandbox_timeout ] || fail "its reason: $body"
[ $(( $(ms) - T0 )) -lt 25000 ] || fail "GET …/git took $(( $(ms) - T0 )) ms (deadline 15 s)"
pass "GET …/git: the index not written; git that never returns: 504 sandbox_timeout"
# An export of the same repository answers 504 sandbox_timeout at the
# deadline too, and a delete waiting on the lock goes ahead then.
xs sh -c 'echo more >> file'
curl -s -o "$WORK/hang.body" -w '%{http_code}' -H @"$AUTH" "$BASE/v1/sandboxes/$XS/export?ref=main&commitDirty=all" \
  > "$WORK/hang.code" &
HANG=$!
sleep 1
T0=$(ms); call DELETE "/v1/sandboxes/$XS"; expect 204 "a delete while the export's git hangs"; CREATED=""
[ $(( $(ms) - T0 )) -lt 25000 ] || fail "the delete waited $(( $(ms) - T0 )) ms (deadline 15 s)"
wait "$HANG" || true
[ "$(cat "$WORK/hang.code")" = 504 ] && [ "$(jq -r .reason "$WORK/hang.body")" = sandbox_timeout ] \
  || fail "the hanging export: $(cat "$WORK/hang.code") $(cat "$WORK/hang.body")"
transfers_empty "after the hanging export"
pass "over --max-export: 413 too_large; git that never returns: 504 sandbox_timeout, the lock released at the deadline"
# (b) A delete during a slow upload goes ahead; the sandbox is made again
# at once for the same key (the same name): the import still answers 404,
# the one it was meant for being gone, and the new one gets nothing.
git init -q -b main "$WORK/small" && git -C "$WORK/small" config user.name host && git -C "$WORK/small" config user.email h@x
head -c 1500 /dev/urandom | base64 > "$WORK/small/f" && git -C "$WORK/small" add f && git -C "$WORK/small" commit -qm small
git -C "$WORK/small" bundle create -q "$WORK/small.bundle" main
[ "$(stat -c %s "$WORK/small.bundle")" -lt 4096 ] || fail "the small bundle is over --max-import: $(stat -c %s "$WORK/small.bundle")"
xfer_sandbox xc
slow_upload() { curl -s --limit-rate 300 -o "$WORK/up.body" -w '%{http_code}' -X PUT -H @"$AUTH" \
  -H 'content-type: application/x-git-bundle' -T "$WORK/small.bundle" "$BASE/v1/sandboxes/$XS/import?branch=main" > "$WORK/up.code"; }
slow_upload &
UP=$!
sleep 2
T0=$(ms); call DELETE "/v1/sandboxes/$XS"; expect 204 "a delete during a slow upload"; CREATED=""
[ $(( $(ms) - T0 )) -lt 10000 ] || fail "the delete waited $(( $(ms) - T0 )) ms for the upload"
call PUT "/v1/sandboxes/check%2F$RUN%2Fxc" '{"agent": "mock"}'; expect 201 "made again for the same key, during the upload"
[ "$(jq -r .id <<< "$body")" = "$XS" ] || fail "made again: another name: $body"; CREATED="$XS"
wait "$UP" || true
[ "$(cat "$WORK/up.code")" = 404 ] || fail "the upload, after its sandbox's delete: $(cat "$WORK/up.code") $(cat "$WORK/up.body")"
xs git rev-parse --git-dir > /dev/null 2>&1 && fail "the import landed in the sandbox made again"
transfers_empty "after the slow upload"
call DELETE "/v1/sandboxes/$XS"; expect 204 "delete it"; CREATED=""
pass "a delete during a slow upload: not held off (204); the import then 404, even with the sandbox made again"
# Clients that go away mid-download and mid-upload leave nothing.
xfer_sandbox xd
xs sh -c 'head -c 2500000 /dev/urandom > big && git add big && git commit -qm big'
curl -s --unix-socket "$SOCK" --limit-rate 50k -o "$WORK/gone.bundle" -H @"$AUTH" "http://localhost/v1/sandboxes/$XS/export?ref=main" &
GONE=$!
for _ in $(seq 100); do [ -s "$WORK/gone.bundle" ] && break; sleep 0.1; done
kill "$GONE"; wait "$GONE" 2> /dev/null || true
transfers_empty "after a client gone mid-download"
slow_upload &
UP=$!
sleep 2
kill "$UP"; pkill -f -- "-T $WORK/small.bundle" || true; wait "$UP" 2> /dev/null || true
transfers_empty "after a client gone mid-upload"
RID=$XS import "$WORK/in1.bundle" "branch=main"; expect 200 "an import after both: the sandbox's slot free"
call DELETE "/v1/sandboxes/$XS"; expect 204 "delete it"; CREATED=""
pass "clients gone mid-download and mid-upload: transfer/ emptied, the slot released"
# Clients that stall (SIGSTOP) mid-download and mid-upload: dropped after
# --transfer-idle (3 s here), leaving nothing: the slot free, transfer/
# empty, no bundle in the sandbox. Each stopped curl is ended by the
# check, or by cleanup if the check fails.
stalled_freed() { # WHAT: busy now, then free within 15 s, nothing left
  RID=$XS import "$WORK/in1.bundle" "branch=main"; expect 409 "$1: an import while it is stopped"
  [ "$(jq -r .reason <<< "$body")" = transfer_in_progress ] || fail "$1: its reason: $body"
  local t0; t0=$(ms)
  for _ in $(seq 150); do
    RID=$XS import "$WORK/in1.bundle" "branch=main"; [ "$status" = 409 ] || break; sleep 0.1
  done
  expect 200 "$1: an import once the client is dropped, after $(( $(ms) - t0 )) ms"
  transfers_empty "$1"
  [ -z "$(xs sh -c 'ls /tmp/abscind-*.bundle 2> /dev/null || true')" ] || fail "$1: a bundle left in the sandbox"
}
end_stopped() { kill -CONT "$1" 2> /dev/null || true; kill "$1" 2> /dev/null || true; wait "$1" 2> /dev/null || true; STOPPED=""; }
xfer_sandbox xe
xs sh -c 'head -c 2500000 /dev/urandom > big && git add big && git commit -qm big'
curl -s --unix-socket "$SOCK" --limit-rate 200k -o "$WORK/stalled.bundle" -H @"$AUTH" \
  "http://localhost/v1/sandboxes/$XS/export?ref=main" &
STALLED=$!; STOPPED=$STALLED
for _ in $(seq 100); do [ -s "$WORK/stalled.bundle" ] && break; sleep 0.1; done
[ -s "$WORK/stalled.bundle" ] || fail "the download to stop did not start"
kill -STOP "$STALLED"
stalled_freed "a download stopped mid-way"
end_stopped "$STALLED"
grep -q "an export's client took no chunk for 3 s: dropped" "$WORK/log" || fail "control did not log the stalled download"
curl -s --limit-rate 300 -o /dev/null -X PUT -H @"$AUTH" -H 'content-type: application/x-git-bundle' \
  -T "$WORK/small.bundle" "$BASE/v1/sandboxes/$XS/import?branch=main" &
STALLED=$!; STOPPED=$STALLED
sleep 1
kill -STOP "$STALLED"
stalled_freed "an upload stopped mid-way"
end_stopped "$STALLED"
grep -q "an import's client sent nothing for 3 s: dropped" "$WORK/log" || fail "control did not log the stalled upload"
call DELETE "/v1/sandboxes/$XS"; expect 204 "delete it"; CREATED=""
pass "clients stopped mid-download and mid-upload: dropped after --transfer-idle, nothing left, the slot free"

# abscind's CA replaced (46c9xkd0): here rotated as the README says, with
# control stopped and both files deleted. A running sandbox that uses it
# does not trust the new one: "ca-replaced" on its record and its name in
# the log, until a stop and a resume; a pause does not help.
call PUT "/v1/sandboxes/check%2F$RUN%2Fca" \
  '{"agent": "claude", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"value": "sk-ant-oat01-x"}}}'
expect 201 "a sandbox that uses the CA"; CAS=$(jq -r .id <<< "$body"); CREATED="$CAS"
call PUT "/v1/sandboxes/check%2F$RUN%2Fnoca" '{"agent": "mock"}'
expect 201 "one that does not"; NOCA=$(jq -r .id <<< "$body"); CREATED="$CAS $NOCA"
[ "$(stat -c %a "$WORK/state/$CAS/ca.pem")" = 644 ] && cmp -s "$WORK/state/$CAS/ca.pem" "$CA/ca.pem" \
  && [ ! -e "$WORK/state/$NOCA/ca.pem" ] || fail "the sandboxes' copies of the CA"
ca_problem() { call GET "/v1/sandboxes/$1"; jq -c '[.problems[] | select(.kind == "ca-replaced")] | length' <<< "$body"; }
ca_wait() { for _ in $(seq 40); do [ "$(ca_problem "$CAS")" = "$1" ] && return; sleep 0.5; done; fail "$2: $body"; }
ca_in() { podman exec --user agent "$CAS" cat /etc/abscind/ca.pem | cmp -s - "$CA/ca.pem"; }
# The TLS handshake with the model host, through the proxy, trusting the CA
# in the sandbox alone: what the agent's calls need.
ca_tls() { podman exec --user agent "$CAS" python3 -c '
import os, socket, ssl, base64, urllib.parse
u = urllib.parse.urlsplit(os.environ["HTTPS_PROXY"]); h = "api.anthropic.com"
s = socket.create_connection((u.hostname, u.port), timeout=15)
a = base64.b64encode((u.username + ":" + u.password).encode()).decode()
s.sendall(("CONNECT %s:443 HTTP/1.1\r\nHost: %s:443\r\nProxy-Authorization: Basic %s\r\n\r\n" % (h, h, a)).encode())
assert b" 200 " in s.recv(200)
try: ssl.create_default_context(cafile="/etc/abscind/ca.pem").wrap_socket(s, server_hostname=h); print("trusted")
except ssl.SSLCertVerificationError: print("not trusted")'; }
[ "$(ca_problem "$CAS")" = 0 ] && ca_in && [ "$(ca_tls)" = trusted ] || fail "the CA, before: $body, $(ca_tls)"
kill $PID; wait $PID 2> /dev/null || true
rm "$CA/ca.pem" "$CA/ca.key"
start_control; control_ready
ca_wait 1 "no ca-replaced once the CA was replaced"
[ "$(ca_problem "$NOCA")" = 0 ] || fail "ca-replaced on a sandbox without the CA: $body"
ca_in && fail "the running sandbox has the new CA"
[ "$(ca_tls)" = "not trusted" ] || fail "the model host, with the old CA: $(ca_tls)"
grep "abscind's CA was replaced, and 1 sandbox" "$WORK/log" | has "resumed: $CAS\$" \
  || fail "the warning: $(grep "abscind's CA" "$WORK/log")"
pass "the CA replaced: ca-replaced on the sandbox that uses it, which no longer trusts the model host; its name in the log"
call POST "/v1/sandboxes/$CAS/suspend?mode=pause" '{}'; expect 200 "pause it"
call POST "/v1/sandboxes/$CAS/resume" '{}'; expect 200 "resume it"
[ "$(jq -c '[.problems[].kind]' <<< "$body")" = '["ca-replaced"]' ] || fail "after a pause: $body"
kill $PID; wait $PID 2> /dev/null || true
start_control; control_ready
ca_wait 1 "no ca-replaced after another restart of control"
pass "still there after a pause and a resume, and after a restart of control"
curl -sN -H @"$AUTH" "$BASE/v1/events" > "$WORK/ca-events" &
EVENTS=$!; sleep 0.5
call POST "/v1/sandboxes/$CAS/suspend?mode=stop" '{}'; expect 200 "stop it"
call POST "/v1/sandboxes/$CAS/resume" '{}'; expect 200 "resume it"
[ "$(jq -c '[.problems[] | select(.kind == "ca-replaced")]' <<< "$body")" = '[]' ] || fail "in the resume's answer: $body"
# Already in the start's event, for a client that acts on the problem.
ca_started() { grep '^data: ' "$WORK/ca-events" | cut -c7- | jq -c "select(.event == \"start\" and .sandbox.id == \"$CAS\") | [.sandbox.problems[].kind]"; }
for _ in $(seq 20); do [ -n "$(ca_started)" ] && break; sleep 0.5; done
kill $EVENTS; EVENTS=""
[ "$(ca_started)" = '[]' ] || fail "the start's event: $(ca_started)"
ca_in && [ "$(ca_tls)" = trusted ] || fail "the CA after a stop and a resume: $(ca_tls)"
call DELETE "/v1/sandboxes/$CAS"; expect 204 "delete it"
call DELETE "/v1/sandboxes/$NOCA"; expect 204 "delete the other"; CREATED=""
pass "a stop and a resume: the new CA, the model host trusted, the problem gone in the start's event and the resume's answer"

# The proxy and the images (yp755r7g). Another agent image (control's
# default, with another id) leaves the proxy's container as it is; so does a
# proxy image that control refuses, or that is missing: the sandboxes keep
# the proxy that runs, without a proxy-down, and a creation says why not.
call PUT "/v1/sandboxes/check%2F$RUN%2Fkept" '{"agent": "mock"}'
expect 201 "a sandbox"; KEPTP=$(jq -r .id <<< "$body"); CREATED="$KEPTP"
proxy_container() { podman inspect --format '{{.Id}} {{.State.StartedAt}} {{.Image}}' "$PROXY"; }
PC=$(proxy_container)
restart_control() { kill $PID; wait $PID 2> /dev/null || true; LOGGED=$(wc -l < "$WORK/log"); start_control; control_ready; }
logged() { for _ in $(seq 100); do tail -n +$((LOGGED + 1)) "$WORK/log" | has "$1" && return; sleep 0.5; done; return 1; }
NEW_IMAGE="localhost/check-new-agent:$RUN"
printf 'FROM %s\nLABEL check.run=%s\n' "$IMAGE" "$RUN" | podman build -q -t "$NEW_IMAGE" -f - > /dev/null || fail "building another agent image"
CONTROL_IMAGE=$NEW_IMAGE; restart_control
# A creation, which ends with the proxy ensured, from the new image.
call PUT "/v1/sandboxes/check%2F$RUN%2Fnew" '{"agent": "mock"}'
expect 201 "a sandbox from a new agent image"; NEWS=$(jq -r .id <<< "$body"); CREATED="$KEPTP $NEWS"
[ "$(podman inspect --format '{{.Image}}' "$NEWS")" = "$(podman image inspect --format '{{.Id}}' "$NEW_IMAGE")" ] || fail "not from the new image"
[ "$(proxy_container)" = "$PC" ] || fail "the proxy was started again for a new agent image: $PC, then $(proxy_container)"
pass "a new agent image: new sandboxes use it, the proxy's container stays"
for refused in "$IMAGE|is not an egress proxy's image" "localhost/check-none:$RUN|not found"; do
  CONTROL_PROXY_IMAGE=${refused%%|*}; restart_control
  logged "the one that runs is kept.*${refused#*|}" || fail "the log, with $CONTROL_PROXY_IMAGE as the proxy's: $(tail -5 "$WORK/log")"
  [ "$(proxy_container)" = "$PC" ] || fail "the running proxy was replaced or stopped: $PC, then $(proxy_container)"
  call GET "/v1/sandboxes/$KEPTP"
  [ "$(jq -c '[.problems[].kind]' <<< "$body")" = '[]' ] || fail "a problem, though the proxy runs: $body"
  call PUT "/v1/sandboxes/check%2F$RUN%2Fnoproxy" '{"agent": "mock"}'
  [ "$status" = 500 ] && jq -r .error <<< "$body" | has "${refused#*|}" || fail "a creation: $status $body"
done
pass "a proxy image refused or missing: the running proxy stays, no proxy-down, and a creation says why"
# An image control takes, but whose proxy never says it is ready: the old one
# is gone by then, so proxy-down, and the new container is removed, for the
# next pass to start again. Then the right image: the proxy, with the
# sandbox's network.
MUTE_IMAGE="localhost/check-mute-proxy:$RUN"
printf 'FROM %s\nENTRYPOINT ["sh", "-c", "sleep 300"]\n' "$PROXY_IMAGE" | podman build -q -t "$MUTE_IMAGE" -f - > /dev/null || fail "building a proxy that says nothing"
CONTROL_PROXY_IMAGE=$MUTE_IMAGE; restart_control
logged "the egress proxy did not start" || fail "the log, with a proxy that says nothing: $(tail -5 "$WORK/log")"
kinds() { call GET "/v1/sandboxes/$KEPTP"; jq -c '[.problems[].kind]' <<< "$body"; }
for _ in $(seq 20); do [ "$(kinds)" = '["proxy-down"]' ] && break; sleep 0.5; done
[ "$(kinds)" = '["proxy-down"]' ] || fail "no proxy-down, though no proxy runs: $(kinds)"
tail -n +$((LOGGED + 1)) "$WORK/log" | lacks 'is kept' || fail "a proxy said to be kept: $(tail -5 "$WORK/log")"
! podman container exists "$PROXY" || fail "the proxy that did not start is still there: $(proxy_container)"
CONTROL_IMAGE="" CONTROL_PROXY_IMAGE=""; restart_control
logged "egress proxy $PROXY started" || fail "the proxy did not come back: $(tail -5 "$WORK/log")"
for _ in $(seq 20); do [ "$(kinds)" = '[]' ] && break; sleep 0.5; done
[ "$(kinds)" = '[]' ] || fail "problems, though the proxy is back: $(kinds)"
proxy "$KEPTP" example.net:443 | has ' 403 ' || fail "the sandbox does not reach the proxy that came back"
call DELETE "/v1/sandboxes/$KEPTP"; expect 204 "delete it"
call DELETE "/v1/sandboxes/$NEWS"; expect 204 "delete the other"; CREATED=""
pass "a proxy that does not start: proxy-down, its container removed; with the right image, back, the sandbox's network with it"

# A deletion that fails before the volumes says so, touches none of them, and
# can be sent again. First the container, with control's directory still
# there; then the directory; then a container that podman rm fails on because
# there is none.
volumes_of() { podman volume ls --format '{{.Name}}' | grep -c "^$1-" || true; }
call PUT "/v1/sandboxes/check%2F$RUN%2Fstays" '{"agent": "mock"}'
expect 201 "a sandbox to delete"; DEL=$(jq -r .id <<< "$body"); CREATED="$DEL"
[ "$(volumes_of "$DEL")" = 2 ] || fail "its volumes: $(volumes_of "$DEL")"
echo "^rm .*$DEL" > "$WORK/podman-fails"
call DELETE "/v1/sandboxes/$DEL"; expect 500 "delete, podman rm failing"
jq -r .error <<< "$body" | has "removing the container: Error: the check makes this fail" || fail "its error: $body"
call GET "/v1/sandboxes/$DEL"; [ "$(jq -r .state <<< "$body")" = running ] || fail "after it: $body"
[ -s "$WORK/state/$DEL/token" ] && [ "$(volumes_of "$DEL")" = 2 ] || fail "its directory or volumes are gone, the container is not"
rm "$WORK/podman-fails"
mkdir "$WORK/state/$DEL/held" && touch "$WORK/state/$DEL/held/file" && chmod 500 "$WORK/state/$DEL/held"
call DELETE "/v1/sandboxes/$DEL"; chmod 700 "$WORK/state/$DEL/held"; expect 500 "delete, the directory failing"
jq -r .error <<< "$body" | has "removing the sandbox's directory" || fail "its error: $body"
! podman container exists "$DEL" && [ "$(volumes_of "$DEL")" = 2 ] || fail "the container is there, or the volumes are not"
echo "^rm .*$DEL" > "$WORK/podman-fails"
call DELETE "/v1/sandboxes/$DEL"; rm "$WORK/podman-fails"
expect 204 "delete again, podman rm failing with no container there"; CREATED=""
[ ! -e "$WORK/state/$DEL" ] && [ "$(volumes_of "$DEL")" = 0 ] || fail "something of it is left"
pass "a deletion that fails: 500, its volumes untouched, and the next one goes on"
# One of the volumes stays: not a 204, nor a 500, until it is gone too.
call PUT "/v1/sandboxes/check%2F$RUN%2Fvolume" '{"agent": "mock"}'
expect 201 "another to delete"; DEL=$(jq -r .id <<< "$body"); CREATED="$DEL"
echo "^volume rm $DEL-workspace" > "$WORK/podman-fails"
call DELETE "/v1/sandboxes/$DEL"; expect 503 "delete, podman volume rm failing for one of them"
[ "$(jq -r .reason <<< "$body")" = volumes_left ] || fail "its reason: $body"
! podman container exists "$DEL" && [ ! -e "$WORK/state/$DEL" ] && [ "$(volumes_of "$DEL")" = 1 ] || fail "what is left: $(volumes_of "$DEL") volumes"
call DELETE "/v1/sandboxes/$DEL"; expect 503 "delete again, the volume still there"
call DELETE "/v1/sandboxes/$DEL?keepVolume=1"; expect 204 "delete with keepVolume, which leaves it on purpose"
rm "$WORK/podman-fails"
call DELETE "/v1/sandboxes/$DEL"; expect 204 "delete, podman volume rm working again"; CREATED=""
[ "$(volumes_of "$DEL")" = 0 ] || fail "a volume is left"
pass "a deletion that leaves a volume: 503 volumes_left, until it is gone"

# An agentd that answers too much (aa8grcsb), and a client that stops reading a
# log (7rejy80j): a stand-in for agentd, which does both on request.
BIG_IMAGE="localhost/check-big-agentd:$RUN"; mkdir "$WORK/big"
cat > "$WORK/big/agentd.py" << 'PY'
import http.server
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self, *a): pass
    def do_GET(self):
        n = int(self.path.rsplit("/", 1)[1])
        if "/flood/" in self.path:
            for _ in range(n): print("x" * 1000)
            print("flood done", flush=True); n = 2
        self.send_response(200); self.send_header("content-length", str(n)); self.end_headers()
        self.wfile.write(b" " * n)
print("AGENTD_READY", flush=True)
http.server.ThreadingHTTPServer(("0.0.0.0", 8787), H).serve_forever()
PY
printf 'FROM %s\nCOPY agentd.py /agentd.py\nENTRYPOINT ["python3", "/agentd.py"]\n' "$IMAGE" > "$WORK/big/Containerfile"
podman build -q -t "$BIG_IMAGE" "$WORK/big" > /dev/null || fail "building the stand-in for agentd"
call PUT "/v1/sandboxes/check%2F$RUN%2Fbig" "$(jq -cn --arg i "$BIG_IMAGE" '{agent: "mock", mode: "http", image: $i}')"
expect 201 "a sandbox with a stand-in for agentd"; BIG=$(jq -r .id <<< "$body"); CREATED="$BIG"
[ "$(curl -s -o /dev/null -w '%{http_code} %{size_download}' -H @"$AUTH" "$BASE/v1/sandboxes/$BIG/agentd/big/16000000")" = "200 16000000" ] || fail "an answer below 16 MiB"
call GET "/v1/sandboxes/$BIG/agentd/big/17000000"; expect 502 "an answer of agentd's over 16 MiB"
has 'over 16 MiB' <<< "$body" || fail "it does not say why: $body"
# Its podman logs, by its command line: control's, not the check's.
following() { pgrep -f "podman logs --follow -- $BIG" > /dev/null; }
curl -s -N --unix-socket "$SOCK" -o "$WORK/stalled.log" -H @"$AUTH" "http://localhost/v1/sandboxes/$BIG/logs?follow=1" &
STALLED=$!; STOPPED=$STALLED
for _ in $(seq 100); do [ -s "$WORK/stalled.log" ] && break; sleep 0.1; done
[ -s "$WORK/stalled.log" ] && following || fail "the log to stop reading did not start"
kill -STOP "$STALLED"; T0=$(ms)
call GET "/v1/sandboxes/$BIG/agentd/flood/5000"; expect 200 "5 MB in the log"
for _ in $(seq 90); do following || break; sleep 0.5; done
T=$(( $(ms) - T0 )); ! following || fail "podman logs still runs after $T ms, its client stopped"
[ $T -ge 25000 ] || fail "dropped after $T ms: not the 30 s of a stalled client"
end_stopped "$STALLED"
call GET "/v1/sandboxes/$BIG/logs?tail=1"; expect 200 "the log, for a client that reads"
has 'flood done' <<< "$body" || fail "its last line: $body"
call DELETE "/v1/sandboxes/$BIG"; expect 204 "delete it"; CREATED=""
pass "an answer of agentd's over 16 MiB is a 502; a client that stops reading a log is dropped, its podman logs with it"

# A podman that hangs (6b3yvykd), with a limit of 4 s: each operation answers
# 504, what it left is what the record says, and the same request goes on once
# Podman is well.
PODMAN_DEADLINE=4; restart_control
hangs() { printf '%s\n' "$@" > "$WORK/podman-hangs"; }
after() { printf '%s\n' "$@" > "$WORK/podman-after"; }
well() { rm -f "$WORK/podman-hangs" "$WORK/podman-after"; }
hung() { # WHAT: the last answer is the hang's
  expect 504 "$1"; [ "$(jq -r .reason <<< "$body")" = podman_timeout ] || fail "$1, its reason: $body"
}
record() { # ID STATE SUSPENDED WHAT: its record has both
  call GET "/v1/sandboxes/$1"; [ "$(jq -c '[.state, .suspended]' <<< "$body")" = "[\"$2\",$3]" ] || fail "$4: $body"
}
runs() { podman inspect --format '{{.State.Running}}' "$1"; }
container() { podman inspect --format '{{.Id}}' "$1"; }

# Delete: on the container, everything stays; after it, the credential is gone
# whatever hangs next.
call PUT "/v1/sandboxes/check%2F$RUN%2Fhung" "$(jq -cn '{agent: "claude", secrets: {CLAUDE_CODE_OAUTH_TOKEN: {value: "sk-ant-oat01-fake"}}}')"
expect 201 "a sandbox with a credential"; HUNG=$(jq -r .id <<< "$body"); CREATED="$HUNG"
hangs "^rm .*$HUNG"; T0=$(ms)
call DELETE "/v1/sandboxes/$HUNG"; hung "delete, podman rm hanging"
# 4 s, and the 5 s that rm waits by itself.
T=$(( $(ms) - T0 )); [ $T -ge 8000 ] && [ $T -lt 16000 ] || fail "it took $T ms"
record "$HUNG" running null "after it"; [ -s "$WORK/state/$HUNG/egress-credential" ] || fail "its credential is gone, the container is not"
hangs "^network rm $HUNG"
call DELETE "/v1/sandboxes/$HUNG"; hung "delete, podman network rm hanging"
! podman container exists "$HUNG" && [ ! -e "$WORK/state/$HUNG" ] && [ "$(volumes_of "$HUNG")" = 2 ] \
  || fail "after it: the container or the credential is there, or a volume is not"
for c in "^volume rm" "^volume (ls|exists)"; do
  # The second only after a removal that failed: what is left is looked at.
  if [ "$c" != "^volume rm" ]; then echo "^volume rm" > "$WORK/podman-fails"; fi
  hangs "$c"; call DELETE "/v1/sandboxes/$HUNG"; hung "delete, podman ${c#^} hanging"
  [ "$(volumes_of "$HUNG")" = 2 ] || fail "a volume is gone"
done
rm "$WORK/podman-fails"; well
call DELETE "/v1/sandboxes/$HUNG"; expect 204 "delete, Podman well again"; CREATED=""
! podman network exists "$HUNG-net" && [ "$(volumes_of "$HUNG")" = 0 ] || fail "something of it is left"
pass "delete, Podman hanging: 504, the container first, the credential with it, the rest at the next one"

# Create: cleaned up; and if the cleanup hangs too, half made, never running,
# until the next PUT.
HKEY="check/$RUN/half"
half() { call PUT "/v1/sandboxes/check%2F$RUN%2Fhalf" "$1"; }
listed() { # JQ WANT WHAT
  call GET "/v1/sandboxes?key=check%2F$RUN%2Fhalf"; [ "$(jq -c "$1" <<< "$body")" = "$2" ] || fail "$3: $body"
}
hangs "^run .*abscind.key=$HKEY"
half '{"agent": "mock", "mode": "relay"}'; hung "create, podman run hanging"
listed '.sandboxes' '[]' "a sandbox is there"
[ -z "$(find "$WORK/state" -maxdepth 1 -name 'abscind-*')" ] || fail "its directory is there"
after "^run .*abscind.key=$HKEY"; hangs "^rm "
half '{"agent": "mock", "mode": "relay"}'; hung "create, podman run and the cleanup hanging"
listed '[.sandboxes[] | [.state, .detail, .suspended, .exitStatus]]' '[["exited","its start did not finish",null,null]]' "half made"
HALF=$(jq -r '.sandboxes[0].id' <<< "$body"); CREATED="$HALF"; HALF1=$(container "$HALF")
[ "$(runs "$HALF")" = true ] || fail "its container does not run: the check is void"
call GET "/v1/sandboxes/$HALF/attach?epoch=1"; expect 409 "attach to it"
for op in suspend resume; do
  call POST "/v1/sandboxes/$HALF/$op" '{}'; expect 409 "$op it"
  [ "$(jq -r .reason <<< "$body")" = creation_unfinished ] || fail "its reason: $body"
done
call GET "/v1/sandboxes/$HALF/busy"; [ "$(jq -c .busy <<< "$body")" = null ] || fail "busy: $body"
half '{"agent": "mock", "mode": "relay"}'; hung "create again, podman rm still hanging"
restart_control
record "$HALF" exited null "after a restart of control"
well
# With another spec: no conflict with what was never there.
half '{"agent": "mock", "mode": "relay", "labels": {"check.run": "half"}}'; expect 201 "create, Podman well again"
[ "$(jq -c '[.state, .suspended, .volumesReused]' <<< "$body")" = '["running",null,true]' ] || fail "made again: $body"
[ "$(container "$HALF")" != "$HALF1" ] && [ ! -e "$WORK/state/$HALF/starting" ] || fail "the half-made container, or its file, is still there"
# A creation that fails by itself, and whose cleanup hangs: its own error is the
# answer, and what it left is half made all the same.
call DELETE "/v1/sandboxes/$HALF"; expect 204 "delete it"
echo "^logs .*$HALF" > "$WORK/podman-fails"; hangs "^rm "
half '{"agent": "mock", "mode": "relay"}'; expect 500 "create, agentd not seen ready, the cleanup hanging"
has 'did not become ready' <<< "$body" || fail "not the creation's own error: $body"
rm "$WORK/podman-fails"; well
record "$HALF" exited null "after it"
[ -s "$WORK/state/$HALF/starting" ] && [ "$(runs "$HALF")" = true ] || fail "the file of the start is gone, or the container does not run"
half '{"agent": "mock", "mode": "relay", "labels": {"check.run": "half"}}'; expect 201 "create, Podman well again"
pass "create, Podman hanging: cleaned up; with the cleanup hanging, half made, not attachable, made again by the next PUT"

# Another control's container under the name: ours is only what has our
# creation's value. First with the file of a creation of ours that did not
# finish; then met by podman run, with an error control does not know.
HALF2=$(container "$HALF")
printf 'create %s' 0123456789abcdef > "$WORK/state/$HALF/starting"
record "$HALF" running null "another's, read as ours"
half '{"agent": "mock", "mode": "relay", "labels": {"check.run": "half"}}'; expect 200 "create, another's container there"
[ "$(container "$HALF")" = "$HALF2" ] && [ "$(runs "$HALF")" = true ] && podman network exists "$HALF-net" \
  && podman secret ls --format '{{.Name}}' | has "^$HALF-token$" || fail "the other's container, network or secret is gone"
[ ! -e "$WORK/state/$HALF" ] || fail "our own directory is still there"
call DELETE "/v1/sandboxes/$HALF"; expect 204 "delete it"
# Containers control did not make. While one has the name, the secrets of our
# failed creation stay too (they could be the other's): a deletion, once the
# container is gone, removes them. CREATED still has the name, for the cleanup.
gone() { # the other's container, then what our creation left
  podman rm -f -t 0 "$HALF" > /dev/null
  call DELETE "/v1/sandboxes/$HALF"; expect 204 "delete, the container already gone"
  ! podman secret ls --format '{{.Name}}' | has "^$HALF-" || fail "a secret is left"
}
podman network create --internal "$HALF-net" > /dev/null
podman run -d --name "$HALF" --network "$HALF-net" --entrypoint sleep "$IMAGE" 600 > /dev/null
OTHER=$(container "$HALF")
half '{"agent": "mock", "mode": "relay"}'; expect 500 "create, the name and the network taken"
[ "$(container "$HALF")" = "$OTHER" ] && [ "$(runs "$HALF")" = true ] && podman network exists "$HALF-net" \
  || fail "the other's container or network is gone"
gone
podman create --name "$HALF" --network none --entrypoint sleep "$IMAGE" 600 > /dev/null; OTHER=$(container "$HALF")
half '{"agent": "mock", "mode": "relay"}'; expect 409 "create, the name taken"
[ "$(container "$HALF")" = "$OTHER" ] || fail "the other's container was removed (409)"
gone
podman create --name "$HALF" --network none --entrypoint sleep "$IMAGE" 600 > /dev/null; OTHER=$(container "$HALF")
echo "^run .*abscind.key=$HKEY" > "$WORK/podman-fails"
half '{"agent": "mock", "mode": "relay"}'; rm "$WORK/podman-fails"; expect 500 "create, the name taken, the error unknown"
has 'the check makes this fail' <<< "$body" || fail "it did not reach podman run: $body"
[ "$(container "$HALF")" = "$OTHER" ] || fail "the other's container was removed (500)"
gone; CREATED=""
pass "a creation that meets another's container leaves it, and what is named after it"

# Suspend and resume.
call PUT "/v1/sandboxes/check%2F$RUN%2Frest" '{"agent": "mock", "mode": "relay"}'
expect 201 "a sandbox to set aside"; REST=$(jq -r .id <<< "$body"); CREATED="$REST"
suspend() { call POST "/v1/sandboxes/$REST/suspend?mode=$1" '{}'; }
resume() { call POST "/v1/sandboxes/$REST/resume" '{}'; }
hangs "^stop .*$REST"
suspend stop; hung "suspend, podman stop hanging"
record "$REST" running null "after it"
well; suspend stop; expect 200 "suspend again, Podman well again"
record "$REST" exited '"stop"' "after it"
# A resume as it should be: never exited without its suspended, meanwhile.
(while [ ! -e "$WORK/rest-resumed" ]; do curl -s -H @"$AUTH" "$BASE/v1/sandboxes/$REST" | jq -c '[.state, .suspended]'; done > "$WORK/rest-seen") & SEEN=$!
resume; touch "$WORK/rest-resumed"; wait $SEEN; expect 200 "resume"
[ -z "$(sort -u "$WORK/rest-seen" | grep -vxF -e '["exited","stop"]' -e '["running",null]')" ] && grep -qF exited "$WORK/rest-seen" \
  || fail "seen during a resume: $(sort "$WORK/rest-seen" | uniq -c)"
suspend pause; expect 200 "pause"; P0=$(podman inspect --format '{{.State.Pid}}' "$REST")
hangs "^unpause .*$REST"
resume; hung "resume, podman unpause hanging"
record "$REST" paused '"pause"' "after it"
well; resume; expect 200 "resume again, Podman well again"
record "$REST" running null "after it"; [ "$(podman inspect --format '{{.State.Pid}}' "$REST")" = "$P0" ] || fail "not the same processes"
suspend stop; expect 200 "stop it"
half_started() { # started for real, and neither the start nor the stop after it ends
  after "^start .*$REST"; hangs "^stop .*$REST"
  resume; hung "resume, podman start and the stop after it hanging"
  record "$REST" exited '"stop"' "half started"; [ "$(runs "$REST")" = true ] || fail "its container does not run: the check is void"
  call GET "/v1/sandboxes/$REST/attach?epoch=2"; expect 409 "attach to it"
  well
}
half_started
resume; expect 200 "resume again, Podman well again"
record "$REST" running null "after it"
[ ! -e "$WORK/state/$REST/starting" ] && podman exec "$REST" pgrep -x agentd > /dev/null || fail "agentd does not run, or the file of the start is there"
suspend stop; expect 200 "stop it"
half_started
suspend stop; expect 200 "suspend it, half started"
record "$REST" exited '"stop"' "after it"; [ "$(runs "$REST")" = false ] || fail "said to be stopped, and it runs"
resume; expect 200 "resume it"
pass "suspend and resume, Podman hanging: the record says what runs, a pause keeps its processes, half started is not running"

# The proxy: left alone when the question hangs; proxy-down when its start
# does; started again when a start did not finish.
KEPTP=$REST; PC=$(proxy_container)
hangs "^inspect .*$PROXY"; restart_control
logged "podman inspect did not end within 4 s" || fail "the log, podman inspect hanging: $(tail -5 "$WORK/log")"
[ "$(proxy_container)" = "$PC" ] && [ "$(kinds)" = '[]' ] || fail "the proxy was touched, or a problem raised: $(kinds)"
well; podman rm -f -t 1 "$PROXY" > /dev/null
hangs "^run .*--name $PROXY"; restart_control
logged "podman run did not end within 4 s" || fail "the log, podman run hanging: $(tail -5 "$WORK/log")"
for _ in $(seq 20); do [ "$(kinds)" = '["proxy-down"]' ] && break; sleep 0.5; done
[ "$(kinds)" = '["proxy-down"]' ] && [ -e "$WORK/state/proxy-starting" ] || fail "no proxy-down, though control's start of it hung: $(kinds)"
call GET /v1/sandboxes; expect 200 "control still serves"
well; restart_control
logged "egress proxy $PROXY started" || fail "the proxy did not come back: $(tail -5 "$WORK/log")"
[ ! -e "$WORK/state/proxy-starting" ] || fail "the file of its start is still there"
proxy "$REST" example.net:443 | has ' 403 ' || fail "the sandbox does not reach the proxy that came back"
# A network the proxy is not on, as after a start that could not attach it.
podman network disconnect "$REST-net" "$PROXY" || fail "detaching the network"
OUT=$(proxy "$REST" example.net:443 2>&1 || true); lacks ' 403 ' <<< "$OUT" || fail "it still reaches the proxy: the check is void"
restart_control
logged "$REST: attached to the egress proxy again" || fail "the network was not attached again: $(tail -5 "$WORK/log")"
proxy "$REST" example.net:443 | has ' 403 ' || fail "the sandbox does not reach the proxy it was attached to again"
pass "a sandbox's network that the proxy is not on is attached again"
PC=$(proxy_container); touch "$WORK/state/proxy-starting"; restart_control
logged "egress proxy $PROXY started" || fail "a proxy whose start did not finish was kept: $(tail -5 "$WORK/log")"
[ "$(proxy_container)" != "$PC" ] || fail "the same proxy"
call DELETE "/v1/sandboxes/$REST"; expect 204 "delete it"; CREATED=""
PODMAN_DEADLINE=""
pass "the proxy, Podman hanging: left alone, or proxy-down and started again; control goes on"

# The unit tests' stand-in for podman, beside the real one.
OUT=$(IMAGE=$IMAGE bash "$HERE/sandbox/scripts/standin_check.sh" 2>&1) || fail "the tests' stand-in for podman: $OUT"
pass "$OUT"

echo "all checks passed"

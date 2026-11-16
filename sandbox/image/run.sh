#!/usr/bin/env bash
# Prototype control plane for one sandbox: agentd + an adapter in a rootless
# Podman container. Run from anywhere; state lives in sandbox/image/state/.
#
#   run.sh build                 build the image (from agent/)
#   run.sh start NAME [mock]     start sandbox NAME (claude adapter by default)
#   run.sh info NAME             URL, and how to call it
#   run.sh demo NAME             create a session and send one prompt
#   run.sh stop NAME             remove the container, its secret and volumes
#
# Claude's credentials, from the environment when starting, each passed to
# the container as a Podman secret (an environment variable of the same name
# inside):
#   CLAUDE_CODE_OAUTH_TOKEN  a subscription token from `claude setup-token`
#   ANTHROPIC_API_KEY        a Console API key
# Without either, Claude turns fail; the mock adapter needs none.
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
AGENT=$(cd "$HERE/../../agent" && pwd)
IMAGE=localhost/acp-agent:latest
STATE=$HERE/state

CREDENTIAL_VARS="CLAUDE_CODE_OAUTH_TOKEN ANTHROPIC_API_KEY"

die() { echo "$*" >&2; exit 1; }

# sbx-NAME-claude-code-oauth-token, sbx-NAME-anthropic-api-key
credential_secret() { echo "sbx-$1-$(echo "$2" | tr 'A-Z_' 'a-z-')"; }

cmd_build() {
  podman build -f "$HERE/Containerfile" --ignorefile "$HERE/containerignore" \
    -t "$IMAGE" "$AGENT"
}

cmd_start() {
  local name=$1 adapter=${2:-claude}
  local dir=$STATE/$name
  mkdir -p "$dir"
  chmod 700 "$dir"

  # 1. A per-sandbox token: in a 0600 file for us, and as a Podman secret
  #    (through stdin, never on a command line) for the container.
  (umask 077; head -c 32 /dev/urandom | base64 > "$dir/token")
  podman secret rm "sbx-$name-token" > /dev/null 2>&1 || true
  podman secret create "sbx-$name-token" - < "$dir/token" > /dev/null

  local args=()
  local var secret
  for var in $CREDENTIAL_VARS; do
    [ -n "${!var:-}" ] || continue
    secret=$(credential_secret "$name" "$var")
    podman secret rm "$secret" > /dev/null 2>&1 || true
    # printf, not echo or printenv: no trailing newline in the secret.
    printf '%s' "${!var}" | podman secret create "$secret" - > /dev/null
    args+=(--secret "$secret,type=env,target=$var")
    echo "passing $var to the sandbox"
  done
  if [ "$adapter" = mock ]; then
    set -- --adapter-cmd /opt/agent/bin/mock_adapter
  else
    set --
  fi

  # 2. The container. Volumes: the workspace, and Claude's state (kept for a
  #    later resume). Port: container 8787 on a free port of the host's
  #    loopback only.
  podman run -d --name "sbx-$name" --label acp-sandbox="$name" \
    --init \
    --cap-drop=all --security-opt no-new-privileges \
    --memory 4g --pids-limit 1024 \
    -p 127.0.0.1::8787 \
    --secret "sbx-$name-token,type=mount,target=agentd-token,mode=0400,uid=1000" \
    -v "sbx-$name-workspace:/workspace" \
    -v "sbx-$name-claude:/home/agent/.claude" \
    "${args[@]}" \
    "$IMAGE" "$@" > /dev/null

  # 3. Wait for agentd's readiness line.
  for _ in $(seq 100); do
    podman logs "sbx-$name" 2>/dev/null | grep -q AGENTD_READY && break
    if [ "$(podman inspect -f '{{.State.Running}}' "sbx-$name")" != true ]; then
      podman logs "sbx-$name"
      die "the container stopped"
    fi
    sleep 0.1
  done
  podman logs "sbx-$name" 2>/dev/null | grep -q AGENTD_READY \
    || die "agentd not ready; see: podman logs sbx-$name"
  cmd_info "$name"
}

url() { echo "http://$(podman port "sbx-$1" 8787/tcp)"; }

cmd_info() {
  local name=$1
  echo "sandbox $name: $(url "$name")"
  echo "token:  $STATE/$name/token"
  echo "try:    curl -H \"authorization: Bearer \$(cat $STATE/$name/token)\" $(url "$name")/v1/health"
}

cmd_demo() {
  local name=$1 base token sid
  base=$(url "$name")
  token=$(cat "$STATE/$name/token")
  api() { curl -sS -H "authorization: Bearer $token" -H 'content-type: application/json' "$@"; }
  sid=$(api -X POST "$base/v1/sessions" -d '{"title":"demo"}' \
    | sed -E 's/.*"id":"([^"]+)".*/\1/')
  echo "session $sid"
  api -X POST "$base/v1/sessions/$sid/turns" \
    -d '{"prompt":"Reply with exactly: hello from the container"}' > /dev/null
  # Follow the events until the turn ends (or 120 seconds pass), allowing
  # whatever needs approval.
  timeout 120 curl -sN -H "authorization: Bearer $token" "$base/v1/sessions/$sid/events" 2> /dev/null \
    | while read -r line; do
        case $line in
          data:*)
            echo "${line#data: }" | cut -c1-160
            case $line in
              *'"acpType":"agent_message_chunk"'*)
                echo "${line#data: }" | python3 -c \
                  'import json,sys; print("   text:", json.load(sys.stdin)["update"]["content"].get("text"))' ;;
              *'"type":"turn_completed"'*)
                echo "   stopReason: $(echo "$line" | sed -E 's/.*"stopReason":"([^"]+)".*/\1/')"
                break ;;
              *'"type":"approval_required"'*)
                local aid
                aid=$(echo "$line" | sed -E 's/.*"approvalId":"([^"]+)".*/\1/')
                echo "   -> allowing $aid"
                api -o /dev/null -X POST "$base/v1/approvals/$aid" -d '{"decision":"allow"}' ;;
              *'"type":"turn_completed"'*|*'"type":"turn_failed"'*) break ;;
            esac ;;
        esac
      done || true
}

cmd_stop() {
  local name=$1
  podman rm -f "sbx-$name" > /dev/null 2>&1 || true
  local secret var
  for secret in "sbx-$name-token" $(for var in $CREDENTIAL_VARS; do credential_secret "$name" "$var"; done); do
    podman secret rm "$secret" > /dev/null 2>&1 || true
  done
  podman volume rm "sbx-$name-workspace" "sbx-$name-claude" > /dev/null 2>&1 || true
  rm -rf "${STATE:?}/$name"
  echo "sandbox $name removed"
}

case ${1:-} in
  build) cmd_build ;;
  start) [ $# -ge 2 ] || die "usage: $0 start NAME [mock]"; cmd_start "$2" "${3:-claude}" ;;
  info)  [ $# -ge 2 ] || die "usage: $0 info NAME"; cmd_info "$2" ;;
  demo)  [ $# -ge 2 ] || die "usage: $0 demo NAME"; cmd_demo "$2" ;;
  stop)  [ $# -ge 2 ] || die "usage: $0 stop NAME"; cmd_stop "$2" ;;
  *) sed -n '2,17p' "$0" | sed 's/^# \{0,1\}//'; exit 1 ;;
esac

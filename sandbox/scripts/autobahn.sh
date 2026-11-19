#!/usr/bin/env bash
# Runs Autobahn's WebSocket test suite (the fuzzing client, in a container)
# against an echo server on control's WebSocket module, and lists the
# cases that did not pass. Needs Podman and the image (pulled on first
# use); build first (./opam-exec dune build). Sections 12 and 13 test
# compression (permessage-deflate), which we do not negotiate.
set -euo pipefail

HERE=$(cd "$(dirname "$0")/../.." && pwd)
IMAGE=docker.io/crossbario/autobahn-testsuite:25.10.1
PORT=${PORT:-9001}
WORK=$(mktemp -d)
mkdir -p "$WORK/config" "$WORK/reports"

"$HERE/_build/default/sandbox/test/ws_echo.exe" "$PORT" > "$WORK/echo.log" 2>&1 &
ECHO=$!
trap 'kill $ECHO 2> /dev/null || true; [ -n "${KEEP:-}" ] || rm -rf "$WORK"' EXIT

cat > "$WORK/config/fuzzingclient.json" <<JSON
{ "outdir": "/reports",
  "servers": [{ "agent": "abscind", "url": "ws://127.0.0.1:$PORT" }],
  "cases": ["*"],
  "exclude-cases": ["12.*", "13.*"],
  "exclude-agent-cases": {} }
JSON

podman run --rm --network=host -v "$WORK/config:/config:Z" -v "$WORK/reports:/reports:Z" \
  "$IMAGE" wstest -m fuzzingclient -s /config/fuzzingclient.json > "$WORK/wstest.log" 2>&1 \
  || { tail -20 "$WORK/wstest.log"; exit 1; }

# Each case's verdict: OK, NON-STRICT and INFORMATIONAL pass.
jq -r '.abscind | to_entries[] | "\(.key) \(.value.behavior) \(.value.behaviorClose)"' \
  "$WORK/reports/index.json" | sort -V > "$WORK/verdicts"
total=$(wc -l < "$WORK/verdicts")
bad=$(awk '$2 !~ /^(OK|NON-STRICT|INFORMATIONAL)$/ || $3 !~ /^(OK|INFORMATIONAL)$/' "$WORK/verdicts")
awk '{print $2}' "$WORK/verdicts" | sort | uniq -c
if [ -n "$bad" ]; then
  echo "failed:"; echo "$bad"
  echo "(KEEP=1 keeps the reports in $WORK)"
  exit 1
fi
echo "all $total cases pass"

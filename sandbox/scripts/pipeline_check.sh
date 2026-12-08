#!/usr/bin/env bash
# The pipeline's restored state and --once (B1), against real Podman and a
# real OCurrent database: a scratch git repository with a minimal tree the
# pipeline accepts (a Containerfile whose RUN fails or not), built with
# --once under a scratch tag, from a scratch directory (so its var/ is
# not ours). Never touches localhost/abscind-agent:latest (checked).
#
# Removes: its tag, the images it built (by id), its scratch directory.
# May leave: untagged layers of its failed builds in Podman's storage
# (`podman image prune` removes those, and anything else dangling).
#
# Not in it: remote connections, and two machines at once (one failing
# while another builds): --once's wait on each component is shown by
# construction and by (a)'s bases line, not by a two-machine run.
# Case (f) needs the registry (docker.io); unreachable, it is skipped, and
# says so.
#
# Run it after any bump of current (OCurrent): it is the only test of the
# start-up repair's SQL on OCurrent's table.
#
# Usage: sandbox/scripts/pipeline_check.sh (from the repository; builds
# nothing of the repository's own).
set -euo pipefail
HERE=$(cd "$(dirname "$0")/../.." && pwd)
PIPELINE=$HERE/_build/default/sandbox/bin/pipeline.exe
[ -x "$PIPELINE" ] || { echo "FAIL: build first (./opam-exec dune build)" >&2; exit 1; }

fail() { echo "FAIL: $*" >&2; exit 1; }
pass() { echo "ok   $*"; }
# Whether the input has a line matching grep's arguments. It is read whole
# first: "command | grep -q" ends at its first match, the command is then cut
# off (SIGPIPE), and under pipefail the line is false though the text is there
# (wwfc1ycc).
has() { local text; text=$(cat); grep -q "$@" <<< "$text"; }

# The base: a single amd64 image already in local storage, so that no
# build needs the network; the check of its tag, a registry that cannot
# exist, so that "not checked" is the answer every time.
BASE=docker.io/library/debian@sha256:c67e92c8099ba22853ab4cfda7cfb494d253d6012ca82dee98ba8976772af018
podman image exists "$BASE" || fail "$BASE is not in local storage (pull it once)"
NOWHERE=localhost:1/nowhere:tag
TAG=localhost/check-pipeline:$$
LATEST=$(podman image inspect --format '{{.Id}}' localhost/abscind-agent:latest 2> /dev/null || echo none)

WORK=$(mktemp -d)
[ -n "$WORK" ] && [ -d "$WORK" ] || fail "mktemp"
BUILT=""
cleanup() {
  set +e
  podman rmi -f "$TAG" > /dev/null 2>&1
  for id in $BUILT; do podman rmi -f "$id" > /dev/null 2>&1; done
  if [ -n "${KEEP:-}" ]; then echo "kept $WORK" >&2; return; fi
  case "$WORK" in /tmp/tmp.*) rm -rf -- "$WORK" ;; *) echo "not removing $WORK" >&2 ;; esac
}
trap cleanup EXIT

REPO=$WORK/repo RUN=$WORK/run
mkdir -p "$REPO/agent/deps" "$REPO/sandbox" "$RUN"
git -C "$REPO" init -q
git -C "$REPO" -c user.name=check -c user.email=check@invalid commit -q --allow-empty -m root
printf '1\n' > "$REPO/agent/PROTOCOL"
printf 'ce06de0a9f87a983e75a4056150b96050b4abf3f\n' > "$REPO/agent/deps/opam-repository"
: > "$REPO/sandbox/containerignore"
printf 'context\n' > "$REPO/agent/file"
containerfile() {
  printf 'ARG DEBIAN_BASE=%s\nFROM ${DEBIAN_BASE}\nRUN %s\nARG ABSCIND_PROTOCOL\nLABEL abscind.protocol=${ABSCIND_PROTOCOL}\n' "$BASE" "$1" \
    > "$REPO/sandbox/Containerfile"
  git -C "$REPO" add -A
  git -C "$REPO" -c user.name=check -c user.email=check@invalid commit -q -m "RUN $1"
}
run() {
  local log=$1 base=${2:-$NOWHERE}
  (cd "$RUN" && "$PIPELINE" --once --repo "$REPO" --tag "$TAG" --base DEBIAN_BASE="$base" > "$log.out" 2> "$log.err") && echo 0 || echo $?
}
builds() { grep -c 'Exec: podman build' "$1.err" || true; }

# (a) A failing build: exit 1, the error said; the base not checked.
containerfile false
[ "$(run "$WORK/a")" = 1 ] || fail "(a) exit: $(cat "$WORK/a.out")"
grep -q '^pipeline: FAILED (local):' "$WORK/a.out" || fail "(a) no failure line: $(cat "$WORK/a.out")"
grep -q "^pipeline: bases (local): could not check $NOWHERE" "$WORK/a.out" || fail "(a) bases: $(cat "$WORK/a.out")"
[ "$(builds "$WORK/a")" -ge 1 ] || fail "(a) no build ran"
pass "(a) a failing build: exit 1, the failure said, the base not checked"

# (b) Again, no new commit: built again, not the failure restored.
[ "$(run "$WORK/b")" = 1 ] || fail "(b) exit: $(cat "$WORK/b.out")"
[ "$(builds "$WORK/b")" -ge 1 ] || fail "(b) the failure was restored, not retried: $(grep -i 'restored' "$WORK/b.err")"
pass "(b) run again: the build is retried, not its failure restored"

# (c) A commit that fixes it: exit 0, the summary from Podman's word.
containerfile true
HEAD=$(git -C "$REPO" rev-parse HEAD)
[ "$(run "$WORK/c")" = 0 ] || fail "(c) exit: $(cat "$WORK/c.out")"
ID=$(podman image inspect --format '{{.Id}}' "$TAG")
BUILT="$ID"
grep -qx "pipeline: $TAG = $ID from $HEAD (local)" "$WORK/c.out" || fail "(c) summary: $(cat "$WORK/c.out")"
pass "(c) fixed: exit 0, $TAG = ${ID:0:12} from ${HEAD:0:12}"

# (d) The tag removed by hand: tagged again, not restored as done.
podman untag "$ID" "$TAG"
[ "$(run "$WORK/d")" = 0 ] || fail "(d) exit: $(cat "$WORK/d.out")"
[ "$(podman image inspect --format '{{.Id}}' "$TAG")" = "$ID" ] || fail "(d) $TAG not retagged"
[ "$(builds "$WORK/d")" = 0 ] || fail "(d) rebuilt, though the image was there"
pass "(d) the tag removed: tagged again, nothing rebuilt"

# (e) The image removed: built again, not restored as built.
podman rmi -f "$ID" > /dev/null
[ "$(run "$WORK/e")" = 0 ] || fail "(e) exit: $(cat "$WORK/e.out")"
[ "$(builds "$WORK/e")" -ge 1 ] || fail "(e) not rebuilt: $(cat "$WORK/e.out")"
ID2=$(podman image inspect --format '{{.Id}}' "$TAG")
BUILT="$BUILT $ID2"
grep -q "image(s) gone to rebuild ($ID" "$WORK/e.err" || grep -q "1 image(s) gone to rebuild" "$WORK/e.err" || fail "(e) the gone image not said"
pass "(e) the image removed: built again (${ID2:0:12}), and said"

# (f) A base resolved in one --once run is resolved again in the next,
# never stated from the first's answer (a restored success could be days
# old). Needs docker.io: the real tag, already pulled.
REAL=docker.io/library/debian:bookworm-slim
[ "$(run "$WORK/f1" "$REAL")" = 0 ] || fail "(f) first run: $(cat "$WORK/f1.out")"
if grep -q "^pipeline: bases (local): could not check" "$WORK/f1.out"; then
  echo "skip (f): $REAL could not be resolved (no registry): $(grep bases "$WORK/f1.out")"
else
  [ "$(run "$WORK/f2" "$REAL")" = 0 ] || fail "(f) second run: $(cat "$WORK/f2.out")"
  # The command is logged on two lines: "Exec: podman pull", then the tag.
  grep -A1 "Exec: podman pull" "$WORK/f2.err" | has -F "$REAL" || fail "(f) the second run did not resolve $REAL again"
  grep -q "[1-9][0-9]* resolution(s) to redo" "$WORK/f2.err" || fail "(f) no resolution marked to redo: $(grep 'restored state' "$WORK/f2.err")"
  pass "(f) a base resolved again at each --once run: $(grep -o 'is current\|now resolves to' "$WORK/f2.out" | head -1)"
fi

NOW=$(podman image inspect --format '{{.Id}}' localhost/abscind-agent:latest 2> /dev/null || echo none)
[ "$NOW" = "$LATEST" ] || fail "localhost/abscind-agent:latest changed: $LATEST -> $NOW"
pass "localhost/abscind-agent:latest unchanged"
echo "all checks passed"

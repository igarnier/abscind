#!/usr/bin/env bash
# The pipeline's restored state and --once (B1), against real Podman and a
# real OCurrent database: a scratch git repository with a minimal tree the
# pipeline accepts (a Containerfile whose RUN fails or not), built with
# --once under a scratch tag, from a scratch directory (so its var/ is
# not ours). Then, from this repository's own Containerfile, the proxy's image
# (yp755r7g): its id, which control restarts the proxy on, changes with its own
# inputs and with nothing else; and Claude's (jkh0k977): a change of Vibe's
# leaves its layers. Never touches a :latest of the pipeline's images, nor
# localhost/abscind-agent:latest, which it no longer builds (checked).
#
# Removes: its tags, the images it built (by id), its scratch directory.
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
# Usage: sandbox/scripts/pipeline_check.sh (from the repository). Cases (g)
# and (h) build the proxy's image and Claude's from HEAD: quick once their
# dependencies are in Podman's cache, several minutes otherwise.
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
CHECK=check-pipeline-$$
TAG=localhost/abscind-agent-claude:$CHECK VIBE_TAG=localhost/abscind-agent-vibe:$CHECK PROXY_TAG=localhost/abscind-proxy:$CHECK
latest() { for i in agent agent-claude agent-vibe proxy; do podman image inspect --format '{{.Id}}' "localhost/abscind-$i:latest" 2> /dev/null || echo none; done; }
LATEST=$(latest)

WORK=$(mktemp -d)
[ -n "$WORK" ] && [ -d "$WORK" ] || fail "mktemp"
BUILT=""
cleanup() {
  set +e
  podman untag "$TAG" "$TAG" > /dev/null 2>&1
  podman untag "$VIBE_TAG" "$VIBE_TAG" > /dev/null 2>&1
  podman untag "$PROXY_TAG" "$PROXY_TAG" > /dev/null 2>&1
  # By id, and only those without a name: one of them could be an image
  # someone else tagged, which rmi would take the name from.
  for id in $BUILT; do
    [ "$(podman image inspect --format '{{len .RepoTags}}' "$id" 2> /dev/null)" = 0 ] && podman rmi "$id" > /dev/null 2>&1
  done
  if [ -n "${KEEP:-}" ]; then echo "kept $WORK" >&2; return; fi
  case "$WORK" in /tmp/tmp.*) rm -rf -- "$WORK" ;; *) echo "not removing $WORK" >&2 ;; esac
}
trap cleanup EXIT

REPO=$WORK/repo RUN=$WORK/run
mkdir -p "$REPO/agent/deps" "$REPO/sandbox" "$RUN"
git -C "$REPO" init -q
git -C "$REPO" -c user.name=check -c user.email=check@invalid commit -q --allow-empty -m root
printf '1\n' > "$REPO/agent/PROTOCOL"
printf '7\n' > "$REPO/agent/PROXY_PROTOCOL"
printf 'ce06de0a9f87a983e75a4056150b96050b4abf3f\n' > "$REPO/agent/deps/opam-repository"
: > "$REPO/sandbox/containerignore"
printf 'context\n' > "$REPO/agent/file"
OPAM=docker.io/ocaml/opam@sha256:$(printf '%064d' 1) VIBE_VERSION=4.5.6
containerfile() { # RUN of Claude's image [RUN of Vibe's]
  cat > "$REPO/sandbox/Containerfile" << CONTAINERFILE
ARG DEBIAN_BASE=$BASE
ARG OPAM_BASE=$OPAM
ARG CLAUDE_VERSION=1.2.3
ARG VIBE_VERSION=$VIBE_VERSION
FROM \${DEBIAN_BASE} AS proxy
RUN echo proxy > /proxy
FROM \${DEBIAN_BASE} AS agent-vibe
RUN ${2:-echo vibe > /vibe}
LABEL abscind.agents=vibe,mock abscind.vibe-version=unrecorded abscind.commit=unrecorded
FROM \${DEBIAN_BASE} AS agent-claude
RUN $1
LABEL abscind.agents=claude,mock abscind.claude-version=unrecorded abscind.commit=unrecorded
CONTAINERFILE
  git -C "$REPO" add -A
  git -C "$REPO" -c user.name=check -c user.email=check@invalid commit -q -m "RUN $1"
}
run() {
  local log=$1 base=${2:-$NOWHERE}
  (cd "$RUN" && "$PIPELINE" --once --repo "$REPO" --tag "$CHECK" --base DEBIAN_BASE="$base" > "$log.out" 2> "$log.err") && echo 0 || echo $?
}
builds() { grep -c 'Exec: podman build' "$1.err" || true; }

# An image's name is no tag: with it, the other image would be deployed.
code=0; (cd "$RUN" && "$PIPELINE" --once --repo "$REPO" --tag "$TAG") > /dev/null 2>&1 || code=$?
[ "$code" = 124 ] || fail "--tag $TAG: exit $code"
pass "--tag takes a tag, not an image's name"

# (a) A failing build: exit 1, the error said; the base not checked; the
# other images built but not tagged (a deployment of half a commit).
containerfile false
[ "$(run "$WORK/a")" = 1 ] || fail "(a) exit: $(cat "$WORK/a.out")"
grep -q "^pipeline: FAILED (local): $TAG: " "$WORK/a.out" || fail "(a) no failure line: $(cat "$WORK/a.out")"
for t in "$VIBE_TAG" "$PROXY_TAG"; do
  grep -q "^pipeline: FAILED (local): $t: built, but not tagged" "$WORK/a.out" || fail "(a) the line of $t: $(cat "$WORK/a.out")"
  ! podman image exists "$t" || fail "(a) $t is tagged, though Claude's image failed"
done
grep -q "^pipeline: bases (local): could not check $NOWHERE" "$WORK/a.out" || fail "(a) bases: $(cat "$WORK/a.out")"
[ "$(builds "$WORK/a")" -ge 1 ] || fail "(a) no build ran"
pass "(a) a failing build: exit 1, the failure said, no image tagged, the base not checked"

# (b) Again, no new commit: built again, not the failure restored.
[ "$(run "$WORK/b")" = 1 ] || fail "(b) exit: $(cat "$WORK/b.out")"
[ "$(builds "$WORK/b")" -ge 1 ] || fail "(b) the failure was restored, not retried: $(grep -i 'restored' "$WORK/b.err")"
pass "(b) run again: the build is retried, not its failure restored"

# (c) A commit that fixes it: exit 0, the summary from Podman's word.
containerfile true
HEAD=$(git -C "$REPO" rev-parse HEAD)
[ "$(run "$WORK/c")" = 0 ] || fail "(c) exit: $(cat "$WORK/c.out")"
ID=$(podman image inspect --format '{{.Id}}' "$TAG")
BUILT="$BUILT $ID"
grep -qx "pipeline: $TAG = $ID from $HEAD (local)" "$WORK/c.out" || fail "(c) summary: $(cat "$WORK/c.out")"
PROXY_ID=$(podman image inspect --format '{{.Id}}' "$PROXY_TAG")
BUILT="$BUILT $PROXY_ID"
grep -qx "pipeline: $PROXY_TAG = $PROXY_ID from $HEAD (local)" "$WORK/c.out" || fail "(c) the proxy's summary: $(cat "$WORK/c.out")"
[ "$(podman image inspect --format '{{index .Config.Labels "abscind.proxy-protocol"}} {{index .Config.Labels "abscind.opam-repository"}}' "$PROXY_TAG")" \
  = "7 ce06de0a9f87a983e75a4056150b96050b4abf3f" ] || fail "(c) the proxy's labels"
VIBE_ID=$(podman image inspect --format '{{.Id}}' "$VIBE_TAG")
BUILT="$BUILT $VIBE_ID"
grep -qx "pipeline: $VIBE_TAG = $VIBE_ID from $HEAD (local)" "$WORK/c.out" || fail "(c) Vibe's summary: $(cat "$WORK/c.out")"
! podman image exists "localhost/abscind-agent:$CHECK" || fail "(c) an image of the old name was made"
pass "(c) fixed: exit 0, $TAG = ${ID:0:12} from ${HEAD:0:12}; Vibe's and the proxy's too"

# (c1) A later commit where one agent's image fails, Claude's or Vibe's: every
# tag stays where it was.
for runs in "false # again|" "true|false # vibe"; do
  containerfile "${runs%%|*}" "${runs#*|}"
  [ "$(run "$WORK/c1")" = 1 ] || fail "(c1) exit: $(cat "$WORK/c1.out")"
  [ "$(podman image inspect --format '{{.Id}}' "$TAG" "$VIBE_TAG" "$PROXY_TAG" | tr '\n' ' ')" = "$ID $VIBE_ID $PROXY_ID " ] || fail "(c1) a tag moved"
done
# Repaired, by another commit: the proxy's image keeps its id.
containerfile true
HEAD=$(git -C "$REPO" rev-parse HEAD)
[ "$(run "$WORK/c1b")" = 0 ] || fail "(c1) repaired, exit: $(cat "$WORK/c1b.out")"
ID=$(podman image inspect --format '{{.Id}}' "$TAG"); BUILT="$BUILT $ID $(podman image inspect --format '{{.Id}}' "$VIBE_TAG")"
[ "$(podman image inspect --format '{{.Id}}' "$PROXY_TAG")" = "$PROXY_ID" ] || fail "(c1) the proxy's id changed with the commit"
pass "(c1) a later failure moves no tag; repaired, the proxy's image keeps its id"

# (c2) A commit that changes every value the labels are read from and nothing
# in the images: each label follows (a LABEL from an ARG would come from the
# cache, with the old value), and each image has its own agent's alone.
labels() { podman image inspect "$1" | jq -c '.[0].Config.Labels | with_entries(select(.key | startswith("abscind.")))'; }
labelled() { # WHAT PROTOCOL OPAM_REPOSITORY CLAUDE VIBE
  local common
  common=$(jq -cn --arg p "$2" --arg c "$HEAD" --arg r "$3" --arg o "$OPAM" --arg d "$BASE" \
    '{"abscind.protocol": $p, "abscind.commit": $c, "abscind.opam-repository": $r, "abscind.opam-base": $o, "abscind.debian-base": $d}')
  jq -e --argjson l "$(labels "$TAG")" --arg v "$4" '. + {"abscind.agents": "claude,mock", "abscind.claude-version": $v} == $l' <<< "$common" > /dev/null \
    || fail "(c2) $1, Claude's labels: $(labels "$TAG")"
  jq -e --argjson l "$(labels "$VIBE_TAG")" --arg v "$5" '. + {"abscind.agents": "vibe,mock", "abscind.vibe-version": $v} == $l' <<< "$common" > /dev/null \
    || fail "(c2) $1, Vibe's labels: $(labels "$VIBE_TAG")"
}
labelled "at first" 1 ce06de0a9f87a983e75a4056150b96050b4abf3f 1.2.3 4.5.6
printf '%040d\n' 7 > "$REPO/agent/deps/opam-repository"; printf '2\n' > "$REPO/agent/PROTOCOL"
OPAM=docker.io/ocaml/opam@sha256:$(printf '%064d' 2) VIBE_VERSION=4.5.7
containerfile true
HEAD=$(git -C "$REPO" rev-parse HEAD)
[ "$(run "$WORK/c2")" = 0 ] || fail "(c2) exit: $(cat "$WORK/c2.out")"
labelled "after another commit" 2 "$(printf '%040d' 7)" 1.2.3 4.5.7
ID=$(podman image inspect --format '{{.Id}}' "$TAG")
BUILT="$BUILT $ID $(podman image inspect --format '{{.Id}}' "$VIBE_TAG") $(podman image inspect --format '{{.Id}}' "$PROXY_TAG")"
pass "(c2) another commit, the same layers: every label names what it was built from"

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

# (g) The proxy's image from the repository's own Containerfile at HEAD: the
# same id from a fresh checkout and when anything else changes, another when
# one of its inputs does. Built as the pipeline does (--target, --label),
# without it: what is checked is the Containerfile and Podman's cache. The
# changes are comments, so every tree builds; of this run alone, or a second
# run would find its own in the cache.
NONCE=$$-$(date +%s)
TREE=$WORK/tree
tree() { rm -rf "$TREE"; mkdir "$TREE"; git -C "$HERE" archive HEAD agent sandbox | tar -x -C "$TREE"; }
proxy_id() { # sets ID3
  podman build --target proxy -f "$TREE/sandbox/Containerfile" --ignorefile "$TREE/sandbox/containerignore" \
    --label abscind.proxy-protocol="$(cat "$TREE/agent/PROXY_PROTOCOL")" --iidfile "$WORK/iid" "$TREE/agent" > "$WORK/g.log" 2>&1 \
    || fail "(g) $1: $(tail -20 "$WORK/g.log")"
  ID3=$(cat "$WORK/iid"); BUILT="$BUILT $ID3"
}
tree; proxy_id "HEAD"; FIRST=$ID3
tree; proxy_id "a fresh checkout"; [ "$ID3" = "$FIRST" ] || fail "(g) a fresh checkout gives another id"
for f in apps/agentd/agentd.ml libs/relay/dune deps/vibe-requirements PROTOCOL README.md; do
  [ -f "$TREE/agent/$f" ] || fail "(g) no agent/$f"; echo >> "$TREE/agent/$f"
done
proxy_id "other files changed"; [ "$ID3" = "$FIRST" ] || fail "(g) the id changed with files that are not the proxy's"
pass "(g) the proxy's image: the same id from a fresh checkout, and with agentd, another library, vibe and PROTOCOL changed"
for f in apps/egress_proxy/abscind_proxy.ml libs/egress_proxy/egress_proxy.ml libs/egress_policy/egress_policy.ml \
  libs/log_text/log_text.ml dune-project PROXY_PROTOCOL; do
  tree
  case $f in
    *.ml) echo "(* changed $NONCE *)" >> "$TREE/agent/$f" ;;
    dune-project) echo "; changed $NONCE" >> "$TREE/agent/$f" ;;
    PROXY_PROTOCOL) echo 99 > "$TREE/agent/$f" ;;
  esac
  proxy_id "$f changed"
  # A comment may leave the program as it was: then the id may stay, the
  # image being the same. The step must have run again, or the id be new.
  if [ "$ID3" = "$FIRST" ] \
    && grep -A1 'RUN opam exec -- dune build --release apps/egress_proxy' "$WORK/g.log" | has 'Using cache'; then
    fail "(g) $f changed, and nothing was built again"
  fi
done
[ "$(podman image inspect --format '{{index .Config.Labels "abscind.proxy-protocol"}}' "$ID3")" = 99 ] || fail "(g) the number's label"
pass "(g) and built again when one of its own inputs changes; its number's label follows"

# (h) Claude's image from the same Containerfile: a change of Vibe's leaves its
# layers as they are. (Its id also has the commit's label, in the pipeline.)
claude_layers() { # sets LAYERS
  podman build --target agent-claude -f "$TREE/sandbox/Containerfile" --ignorefile "$TREE/sandbox/containerignore" \
    --iidfile "$WORK/iid" "$TREE/agent" > "$WORK/h.log" 2>&1 || fail "(h) $1: $(tail -20 "$WORK/h.log")"
  BUILT="$BUILT $(cat "$WORK/iid")"
  LAYERS=$(podman image inspect --format '{{json .RootFS.Layers}}' "$(cat "$WORK/iid")")
}
tree; claude_layers "HEAD"; FIRST=$LAYERS
echo "# changed $NONCE" >> "$TREE/agent/deps/vibe-requirements"
sed -i 's/^ARG VIBE_VERSION=.*/ARG VIBE_VERSION=0.0.1/' "$TREE/sandbox/Containerfile"
claude_layers "Vibe changed"; [ "$LAYERS" = "$FIRST" ] || fail "(h) a change of Vibe's changed the layers of Claude's image"
pass "(h) Claude's image: its layers stay when Vibe's version and requirements change"

[ "$(latest)" = "$LATEST" ] || fail "a :latest changed: $LATEST -> $(latest)"
pass "every :latest unchanged, that of the old localhost/abscind-agent too"
echo "all checks passed"

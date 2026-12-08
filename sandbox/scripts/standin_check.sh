#!/usr/bin/env bash
# Whether the stand-in for podman in control's tests (sandbox/test/
# podman_standin.ml) still answers as Podman does: gives both the same commands,
# on objects of its own, and compares the exit statuses, the errors' words and
# what control reads of the output. Run by api_check.sh; needs a build and the
# image $IMAGE, of which it runs "sleep" alone.
set -uo pipefail

HERE=$(cd "$(dirname "$0")/../.." && pwd)
IMAGE=${IMAGE:-localhost/abscind-agent-claude:latest}
WORK=$(mktemp -d)
export STANDIN=$WORK/standin
mkdir "$STANDIN"
standin() { "$HERE/_build/default/sandbox/test/podman_standin.exe" "$@"; }
N=standin-check-$$
bad=0
count=0

cleanup() {
  podman rm --force --time 1 "$N" "$N-half" > /dev/null 2>&1
  podman network rm "$N-a" "$N-b" > /dev/null 2>&1
  podman volume rm "$N" > /dev/null 2>&1
  podman secret rm "$N" > /dev/null 2>&1
  rm -rf "$WORK"
}
trap cleanup EXIT

# Ids differ, and a secret's is shorter.
ids() { sed -E 's/[0-9a-f]{64}/ID/g; s/^[0-9a-f]{25}$/ID/'; }

# both FILTER ARGUMENT...: FILTER is a jq program for what control reads of the
# output, "text" for all of it, or "-" for nothing.
both() {
  local filter=$1 p s
  shift
  podman "$@" < <(printf value) > "$WORK/p.out" 2> "$WORK/p.err"; p=$?
  standin "$@" < <(printf value) > "$WORK/s.out" 2> "$WORK/s.err"; s=$?
  for w in p s; do
    ids < "$WORK/$w.err" > "$WORK/$w"
    case $filter in
      -) ;;
      text) ids < "$WORK/$w.out" >> "$WORK/$w" ;;
      *) jq -S "$filter" < "$WORK/$w.out" >> "$WORK/$w" 2>&1 ;;
    esac
  done
  echo "exit $p" >> "$WORK/p"; echo "exit $s" >> "$WORK/s"
  count=$((count + 1))
  if ! diff "$WORK/p" "$WORK/s" > "$WORK/diff"; then
    bad=$((bad + 1))
    echo "podman (<) and the stand-in (>) differ: podman $*" >&2
    cat "$WORK/diff" >&2
  fi
}

ID=$(podman image inspect --format '{{.Id}}' "$IMAGE") || exit 1
mapfile -t names < <(podman image inspect "$IMAGE" | jq -r '.[0].RepoTags[]')
standin standin image "$ID" "$(podman image inspect "$IMAGE" | jq -c '.[0].Config.Labels')" "${names[@]}" || exit 1

# What control reads of each listing: by value where the two must agree, by type
# where they can't.
PS='map({Id: (.Id | type), Names, State, Status: (.Status | type), Image, ExitCode: (.ExitCode | type),
  Created: (.Created | type), Labels, Ports: ((.Ports // []) | map({container_port, host_port: (.host_port | type)}))})'
VOLUMES='map({Name, Labels})'
IMAGES="map(select((.Names // []) | index(\"$IMAGE\"))) | map({Id, Names: (.Names | map(type) | unique), Labels, Digest: (.Digest | type), Created: (.Created | type)})"
NETWORK='map({name, network_dns_servers})'

# Nothing is there yet.
both text rm --force --time 5 "$N"
both text inspect --format '{{.State.Running}}' "$N"
for c in logs start pause unpause; do both text "$c" "$N"; done
both text stop --time 10 "$N"
both text image exists "$N"
both text image inspect --format '{{.Id}}' "$N"
both text volume exists "$N"
both text volume rm "$N"
both text secret rm "$N"
both text network exists "$N-a"
both text network rm "$N-a"
both text network disconnect --force "$N-a" "$N"
both text network connect --alias a "$N-a" "$N"
both - network inspect "$N-a"
both text ps --all --no-trunc --filter "name=^$N\$" --format '{{.ID}}'
both "$PS" ps --all --filter "label=x=$N" --format json
both "$VOLUMES" volume ls --filter "label=x=$N" --format json

# Made, and made twice.
both text image exists "$IMAGE"
both text image inspect --format '{{.Id}}' "$IMAGE"
both text image inspect --format '{{index .Config.Labels "abscind.protocol"}}' "$IMAGE"
both text image inspect --format '{{index .Config.Labels "no-such-label"}}' "$IMAGE"
both "$IMAGES" images --format json
for _ in 1 2; do
  both text volume create --label "x=$N" "$N"
  both text secret create "$N" -
  both text network create --internal --label "x=$N" "$N-a"
done
both text network create --internal "$N-b"
both text network exists "$N-a"
both text volume exists "$N"
both "$VOLUMES" volume ls --filter "label=x=$N" --format json
both text network ls --filter "label=x=$N" --format '{{.Name}}'
both "$NETWORK" network inspect "$N-a"
both - network update --dns-add 169.254.1.1 "$N-a"
both "$NETWORK" network inspect "$N-a"
both - network update --dns-drop 169.254.1.1 "$N-a"
both "$NETWORK" network inspect "$N-a"

# A container, through its states. Its name taken, its network and volume in use.
run=(run --detach --name "$N" --init --label "x=$N" --log-driver k8s-file --network "$N-a" --publish 127.0.0.1::8787
  --volume "$N:/v" --secret "$N,type=env,target=S" --entrypoint sleep "$IMAGE" 300)
both text "${run[@]}"
both text "${run[@]}"
both "$PS" ps --all --filter "label=x=$N" --format json
both text ps --all --no-trunc --filter "name=^$N\$" --format '{{.ID}}'
both text ps --all --no-trunc --filter "name=^${N%?}\$" --format '{{.ID}}'
both text inspect --format '{{.State.Running}} {{.Image}} {{.HostConfig.LogConfig.Type}}' "$N"
both text network connect --alias a "$N-a" "$N"
both text network connect --alias a "$N-b" "$N"
both text inspect --format '{{range $n, $v := .NetworkSettings.Networks}}{{println $n}}{{end}}' "$N"
both text network disconnect --force "$N-b" "$N"
both text network disconnect --force "$N-b" "$N"
both text network connect --alias a "$N-missing" "$N"
both text network rm "$N-a"
both text volume rm "$N"
both text unpause "$N"
both text start "$N"
both text pause "$N"
both text pause "$N"
both text inspect --format '{{.State.Running}}' "$N"
both "$PS" ps --all --filter "label=x=$N" --format json
both text stop --time 2 "$N"
both text unpause "$N"
both text stop --time 2 "$N"
both text stop --time 2 "$N"
both "$PS" ps --all --filter "label=x=$N" --format json
both text inspect --format '{{.State.Running}}' "$N"
both text start "$N"
both text rm --force --time 1 "$N"

# One whose program cannot be started: an error, and the container is there.
standin standin half "/no/such/program"
half=(run --detach --name "$N-half" --label "x=$N-half" --entrypoint /no/such/program "$IMAGE")
podman "${half[@]}" > /dev/null 2>&1 && { echo "podman run of a missing program succeeded" >&2; bad=$((bad + 1)); }
standin "${half[@]}" > /dev/null 2>&1 && { echo "the stand-in's did" >&2; bad=$((bad + 1)); }
both "$PS" ps --all --filter "label=x=$N-half" --format json
both text stop --time 2 "$N-half"
both text pause "$N-half"
both text rm --force --time 1 "$N-half"

both text network rm "$N-a"
both text network rm "$N-b"
both text volume rm "$N"
both text secret rm "$N"

# Control takes the root from the second word.
for w in podman standin; do
  [[ $($w info --format '{{.Host.Security.Rootless}} {{.Store.RunRoot}}') =~ ^(true|false)\ / ]] || { echo "$w info" >&2; bad=$((bad + 1)); }
done

[ "$count" -ge 70 ] || { echo "only $count commands were compared" >&2; exit 1; }
[ "$bad" = 0 ] || { echo "$bad differences in $count commands" >&2; exit 1; }
echo "$count commands: the stand-in answers as podman does"

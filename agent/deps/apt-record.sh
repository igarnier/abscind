#!/bin/sh
# Records what apt read, for an image built on this one (5x53akcw).
# Usage: apt-record.sh DIR CLOCK
# The Containerfile's runtime and proxy stages run it in the step that
# updates apt: after the install, before the lists are removed. CLOCK is the
# time taken before `apt-get update`, a hint only.
#
# It writes DIR/apt-updated: a comment with CLOCK, then one line per archive
# `apt-get update` read, "host archive suite date". The date is that
# archive's Release Date, in UTC, as snapshot.debian.org dates its states.
# It also replaces the base's comments in debian.sources that named a
# snapshot: the image is in no such state. Any archive without a readable
# Date fails the build.
set -eu
dir=$1 clock=$2
sources=/etc/apt/sources.list.d/debian.sources
mkdir -p "$dir"
echo "# The archives apt-get update read: host archive suite, and its Release's Date (UTC). Clock: $clock (a hint only)." > "$dir/apt-updated"
for f in /var/lib/apt/lists/*_InRelease; do
  [ -e "$f" ] || { echo "apt-record: no InRelease in /var/lib/apt/lists" >&2; exit 1; }
  # deb.debian.org_debian-security_dists_bookworm-security_InRelease
  b=$(basename "$f" _InRelease)
  d=$(sed -n 's/^Date: //p' "$f")
  [ -n "$d" ] || { echo "apt-record: no Date in $f" >&2; exit 1; }
  u=$(date -u -d "$d" +%Y-%m-%dT%H:%M:%SZ)
  echo "${b%%_*} $(echo "${b#*_}" | sed 's/_dists_/ /; s|_|/|g') $u" >> "$dir/apt-updated"
done
sed -i "s|^# http://snapshot\.debian\.org/.*|# The live archive (B3): its state in $dir/apt-updated, what was installed in $dir/apt-versions|" "$sources"

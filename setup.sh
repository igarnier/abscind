#!/usr/bin/env bash
# Sets up the repository's OCaml environment, entirely inside ./_env:
#   _env/opam       a pinned opam release, checksum-verified
#   _env/root/      its own opam root (~/.opam is never touched)
#   _env/_opam/     the switch, with the packages of agent/deps/packages
#                   and sandbox/deps/packages
# The package universe is opam-repository at the commit in
# agent/deps/opam-repository, which sandbox/Containerfile uses too, so the
# image and this environment agree on every version. Rerunning is safe: it
# only does what is missing, and follows changes to the pins.
#
# The switch lives in _env/ rather than ./_opam because opam treats any
# _opam directory in the current directory as a local switch, even for an
# unrelated opam setup.
#
# Afterwards, run commands in the environment with ./opam-exec (e.g.
# ./opam-exec dune build).
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)

OPAM_VERSION=2.6.1
OPAM_REPO_URL=https://github.com/ocaml/opam-repository.git
COMPILER=ocaml-base-compiler.5.3.0

ENV=$HERE/_env
OPAM=$ENV/opam
export OPAMROOT=$ENV/root
export OPAMYES=1

say() { printf '\n== %s\n' "$*"; }
# The non-comment, non-blank lines of a file.
entries() { sed -e 's/#.*//' -e 's/[[:space:]]*$//' -e '/^$/d' "$1"; }

OPAM_REPO_COMMIT=$(entries "$HERE/agent/deps/opam-repository")
# Read line by line: macOS ships bash 3, without mapfile.
PACKAGES=()
while IFS= read -r p; do PACKAGES+=("$p"); done \
  < <(entries "$HERE/agent/deps/packages"; entries "$HERE/sandbox/deps/packages")

# 1. opam itself.
case "$(uname -s)-$(uname -m)" in
  Linux-x86_64)              PLATFORM=x86_64-linux SHA256=b533d393a6967150d6ef41cb3d71e147e93ecbabeb59e921aa412c0ae79ebe3d ;;
  Linux-aarch64|Linux-arm64) PLATFORM=arm64-linux  SHA256=8b24ef2f3f44a31763f54878454fb52afa1f2db7e00abed58b8d4e7ee7e290a6 ;;
  Darwin-x86_64)             PLATFORM=x86_64-macos SHA256=c5bb19c813ae9a4317b5ff2845ba52a51c96648c08faa0ecc14900fb61b198c7 ;;
  Darwin-arm64)              PLATFORM=arm64-macos  SHA256=3e7f67bda3ba0bf72f597917b17dc337ed5a1bd48224df8b747bb35ce05c569e ;;
  *) echo "unsupported platform: $(uname -s)-$(uname -m)" >&2; exit 1 ;;
esac
sha256() { if command -v sha256sum > /dev/null; then sha256sum "$1"; else shasum -a 256 "$1"; fi | cut -d' ' -f1; }

if [ ! -x "$OPAM" ] || [ "$("$OPAM" --version)" != "$OPAM_VERSION" ]; then
  say "downloading opam $OPAM_VERSION ($PLATFORM)"
  mkdir -p "$ENV"
  curl -fL --proto '=https' -o "$OPAM.part" \
    "https://github.com/ocaml/opam/releases/download/$OPAM_VERSION/opam-$OPAM_VERSION-$PLATFORM"
  [ "$(sha256 "$OPAM.part")" = "$SHA256" ] \
    || { rm -f "$OPAM.part"; echo "opam checksum mismatch" >&2; exit 1; }
  chmod +x "$OPAM.part"
  mv "$OPAM.part" "$OPAM"
fi

# 2. The opam root, with opam-repository at the pinned commit.
REPO="git+$OPAM_REPO_URL#$OPAM_REPO_COMMIT"
if [ ! -f "$OPAMROOT/config" ]; then
  say "initialising the opam root at opam-repository $OPAM_REPO_COMMIT"
  "$OPAM" init --bare --no-setup default "$REPO"
else
  say "opam-repository at $OPAM_REPO_COMMIT"
  "$OPAM" repository set-url default "$REPO"
  "$OPAM" update default
fi

# 3. The switch and the packages.
if [ ! -d "$ENV/_opam" ]; then
  say "creating the switch ($COMPILER)"
  "$OPAM" switch create "$ENV" "$COMPILER" --no-install
fi
say "installing ${#PACKAGES[@]} packages"
"$OPAM" install --switch "$ENV" "${PACKAGES[@]}"

say "done; build with: $HERE/opam-exec dune build"

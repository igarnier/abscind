#!/usr/bin/env bash
# Sets up the pipeline's OCaml environment, entirely inside this directory:
#   _opam-tools/opam   a pinned opam release, checksum-verified
#   _opam-root/        its own opam root (~/.opam is never touched)
#   _opam/             a local switch with the packages below
# The package universe is opam-repository at a fixed commit, so the same
# request resolves to the same versions. Rerunning is safe: it only does
# what is missing, and follows changes to the pins below.
#
# Afterwards, run commands in the switch with ./opam-exec (e.g.
# ./opam-exec dune build).
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)

OPAM_VERSION=2.6.1
OPAM_REPO_URL=https://github.com/ocaml/opam-repository.git
OPAM_REPO_COMMIT=ce06de0a9f87a983e75a4056150b96050b4abf3f
COMPILER=ocaml-base-compiler.5.3.0
PACKAGES=(
  dune.3.24.2
  current.0.8.0
  current_git.0.8.0
  current_web.0.8.0
  prometheus-app.2.0
  lwt.6.1.2
  cmdliner.1.3.0
  fmt.0.11.0
  logs.0.10.0
  fpath.0.7.3
  yojson.3.0.0
  duration.0.3.1
)

TOOLS=$HERE/_opam-tools
OPAM=$TOOLS/opam
export OPAMROOT=$HERE/_opam-root
export OPAMYES=1

say() { printf '\n== %s\n' "$*"; }

# 1. opam itself.
case "$(uname -s)-$(uname -m)" in
  Linux-x86_64)          PLATFORM=x86_64-linux SHA256=b533d393a6967150d6ef41cb3d71e147e93ecbabeb59e921aa412c0ae79ebe3d ;;
  Linux-aarch64|Linux-arm64) PLATFORM=arm64-linux SHA256=8b24ef2f3f44a31763f54878454fb52afa1f2db7e00abed58b8d4e7ee7e290a6 ;;
  Darwin-x86_64)         PLATFORM=x86_64-macos SHA256=c5bb19c813ae9a4317b5ff2845ba52a51c96648c08faa0ecc14900fb61b198c7 ;;
  Darwin-arm64)          PLATFORM=arm64-macos SHA256=3e7f67bda3ba0bf72f597917b17dc337ed5a1bd48224df8b747bb35ce05c569e ;;
  *) echo "unsupported platform: $(uname -s)-$(uname -m)" >&2; exit 1 ;;
esac
sha256() { if command -v sha256sum > /dev/null; then sha256sum "$1"; else shasum -a 256 "$1"; fi | cut -d' ' -f1; }

if [ ! -x "$OPAM" ] || [ "$("$OPAM" --version)" != "$OPAM_VERSION" ]; then
  say "downloading opam $OPAM_VERSION ($PLATFORM)"
  mkdir -p "$TOOLS"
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

# 3. The local switch and the packages.
if [ ! -d "$HERE/_opam" ]; then
  say "creating the switch ($COMPILER)"
  "$OPAM" switch create "$HERE" "$COMPILER" --no-install
fi
say "installing ${#PACKAGES[@]} packages"
"$OPAM" install --switch "$HERE" "${PACKAGES[@]}"

say "done; build with: $HERE/opam-exec dune build"

#!/usr/bin/env bash
# Installs abscind's control plane as a systemd user service, from this
# checkout's build: the binary into ~/.local/lib/abscind/, the unit into
# ~/.config/systemd/user/, and an empty credentials directory. It neither
# writes a credential nor starts anything; it prints the next steps.
# Run it again after a rebuild to install the new binary.
set -euo pipefail
HERE=$(cd "$(dirname "$0")/../.." && pwd)
BIN="$HERE/_build/default/sandbox/control/control.exe"
[ -x "$BIN" ] || { echo "build first: ./opam-exec dune build" >&2; exit 1; }

# Made 755 when missing; an existing directory keeps its mode (install -d
# would set it, loosening a 0700 ~/.config/systemd/user).
for d in "$HOME/.local/lib/abscind" "$HOME/.config/systemd/user"; do
  [ -d "$d" ] || install -d -m 755 "$d"
done
install -m 755 "$BIN" "$HOME/.local/lib/abscind/control"
install -m 644 "$HERE/sandbox/deploy/abscind-control.service" "$HOME/.config/systemd/user/abscind-control.service"
install -d -m 700 "$HOME/.config/abscind" "$HOME/.config/abscind/credentials"
systemctl --user daemon-reload

CRED="$HOME/.config/abscind/credentials"
cat <<NEXT
Installed: ~/.local/lib/abscind/control, ~/.config/systemd/user/abscind-control.service.

Next:
  1. The model credential, if not there yet (one of them; 0600, never echoed):
       install -m 600 /dev/stdin "$CRED/CLAUDE_CODE_OAUTH_TOKEN" < YOUR_TOKEN_FILE
       install -m 600 /dev/stdin "$CRED/MISTRAL_API_KEY" < YOUR_API_KEY_FILE
     (Claude takes CLAUDE_CODE_OAUTH_TOKEN or ANTHROPIC_API_KEY, Vibe
     MISTRAL_API_KEY.)
     It is read at start: after changing it, systemctl --user restart abscind-control.
  2. Start it now and at every login:
       systemctl --user enable --now abscind-control
  3. Keep it running without a login, and start it at boot:
       loginctl enable-linger "\$USER"
  4. Its page: http://127.0.0.1:8100/#token=\$(cat ~/.local/state/abscind/control/token)
     (the journal never shows the token: journalctl --user -u abscind-control)
After a rebuild: run this again, then systemctl --user restart abscind-control
(running sandboxes keep running; clients reattach).
NEXT

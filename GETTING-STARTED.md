# Getting started

From a fresh checkout to control running as a service and a first agent
answering, on one Linux machine. What abscind guarantees, and doesn't:
[GUARANTEES.md](GUARANTEES.md). The reference for everything below:
[sandbox/README.md](sandbox/README.md).

## 1. Prerequisites

- **Linux** (x86-64 or arm64) with **systemd**: a user session, and
  `loginctl enable-linger` allowed.
- **Rootless Podman** with cgroups v2. Check that `podman info --format
  '{{.Host.CgroupsVersion}}'` says `v2`, and that `podman run --rm
  docker.io/library/debian:bookworm-slim true` works as your user.
- **Build tools** for OCaml and opam: `git`, `curl`, `gcc`, `make`,
  `patch`, `unzip`, `bzip2`, `bubblewrap` (opam's build sandbox), GMP's
  headers (`libgmp-dev` or `gmp`), and `pkg-config`.
- **For the scripts:** `jq`, `b2sum` (coreutils), and `openssl`
  (api_check reads the CA's constraints with it).
- **A model credential** for the agents: a Claude Code OAuth token
  (`claude setup-token`) or an Anthropic API key for Claude agents, a
  Mistral API key (`MISTRAL_API_KEY`) for Vibe agents. With a Claude OAuth
  token or a Mistral API key the sandbox never holds it (GUARANTEES.md);
  an Anthropic API key goes into the sandbox.

## 2. Build

```sh
git clone <this repository> abscind && cd abscind
./setup.sh                  # once: its own OCaml and opam in _env/ (about 800 MB; ~/.opam untouched)
./opam-exec dune build      # control, the pipeline, agentd and the adapters
./opam-exec dune test       # optional: the unit tests
```

## 3. The images

The pipeline builds three images with Podman, from the repository's last
commit (not uncommitted changes): one per agent, tagged
`localhost/abscind-agent-claude:latest` and
`localhost/abscind-agent-vibe:latest`, and the egress proxy's, a small one,
tagged `localhost/abscind-proxy:latest`. The first build takes a while (opam
packages, then Claude Code and Vibe); later ones only redo what changed.

```sh
./_build/default/sandbox/bin/pipeline.exe --once   # builds, tags, prints a summary, exits
podman image inspect --format '{{.Id}} {{index .Config.Labels "abscind.protocol"}} {{index .Config.Labels "abscind.agents"}}' \
  localhost/abscind-agent-claude:latest localhost/abscind-agent-vibe:latest
podman image inspect --format '{{.Id}} {{index .Config.Labels "abscind.proxy-protocol"}}' localhost/abscind-proxy:latest
```

With `--once` it exits when the images are built and tagged, with a line
`pipeline: IMAGE = ID from COMMIT (local)` for each and
status 0, or `pipeline: FAILED …` and status 1 (its log on stderr says
why). Run it again to retry: a failure is not kept from one run to the
next. Without `--once` it keeps running, and rebuilds on every commit.

The labels must equal `cat agent/PROTOCOL` and `cat agent/PROXY_PROTOCOL`:
control refuses an image built from another interface.

## 4. Control as a service

```sh
sandbox/deploy/install.sh
```

It installs control (`~/.local/lib/abscind/control`) and its systemd user
unit (`abscind-control`, port 8100), and creates
`~/.config/abscind/credentials/`. Then:

```sh
# The model credential, as a 0600 file named like its variable (never echoed):
install -m 600 /dev/stdin ~/.config/abscind/credentials/CLAUDE_CODE_OAUTH_TOKEN < YOUR_TOKEN_FILE
# For Vibe agents, the Mistral API key the same way, as MISTRAL_API_KEY:
install -m 600 /dev/stdin ~/.config/abscind/credentials/MISTRAL_API_KEY < YOUR_API_KEY_FILE
systemctl --user enable --now abscind-control
loginctl enable-linger "$USER"      # keep it running without a login, and start it at boot
systemctl --user status abscind-control
```

Control's token, which every client needs, is in
`~/.local/state/abscind/control/token`. The web page is
`http://127.0.0.1:8100/#token=` followed by the token, typed or pasted
into the browser's address bar (`cat` that file to see it); not given to a
command such as `xdg-open`, whose arguments other users of this machine
can read. The token stays in the browser: the page keeps it for that tab
only, and asks for it in a new one.
Control listens on 127.0.0.1 only: other machines cannot reach it, but
other users of this one can try, which is what the token is for. Its log:
`journalctl --user -u abscind-control` (never the token).

To stop and uninstall it: `systemctl --user disable --now abscind-control`,
then remove `~/.config/systemd/user/abscind-control.service`,
`~/.local/lib/abscind/` and `~/.config/abscind/` (the credential). Its
state, sandboxes' records and the egress CA, is in
`~/.local/state/abscind/control/`; delete sandboxes first (step 5), then
that directory.

## 5. A first sandbox

The API, with curl (the web page does the same from **New sandbox**):

Control writes its token as a curl header, private, beside the token:
`~/.local/state/abscind/control/token-header`. Pass that file with
`curl -H @FILE`, never the token itself: a command line is readable by the
other users of this machine. The examples are bash; in fish, define the
same `api` with `function api; curl -s -H @$HOME/.local/state/abscind/control/token-header -H 'content-type: application/json' $argv; end`.

```sh
api() { curl -s -H @"$HOME/.local/state/abscind/control/token-header" -H 'content-type: application/json' "$@"; }

api http://127.0.0.1:8100/v1/info | jq '{egress, protocol, imageProtocol, models: .agents[0].models[0:4]}'
RECORD=$(api -X PUT http://127.0.0.1:8100/v1/sandboxes/first \
  --data '{"agent": "claude", "mode": "relay", "secrets": {"CLAUDE_CODE_OAUTH_TOKEN": {"from": "control"}},
           "egress": {"require": "allowlist", "allow": ["pypi.org", "files.pythonhosted.org"]}}')
jq '{id, state, egress, egressAllow}' <<< "$RECORD"
ID=$(jq -r .id <<< "$RECORD")      # every later call takes the id, not the key
```

The record should say `"state": "running"` and `"egress": "allowlist"`.
The same spec with `"agent": "vibe"` and `"secrets": {"MISTRAL_API_KEY":
{"from": "control"}}` runs a Vibe agent instead (its own ACP server,
`vibe-acp`, ships in its image; no adapter of ours is involved).
`first` is the key, your name for the sandbox; its `id` (`abscind-…`)
is what every other call takes. A PUT is safe to repeat: the same spec
for the same key gives the same sandbox back (200), and another spec for
that key is refused (409, with the existing record).

`egress.allow` lists what the agent may reach besides the model API (here
Python's package index). Whatever it tries beyond its list shows on the
record, `problems` with `kind: "egress-refused"` and the host: that is how
to find what to add (then recreate the sandbox with the longer list).

To talk to the agent, open the web page and the sandbox's tab, or attach a
client over ACP: `GET /v1/sandboxes/ID/attach`, a WebSocket (sandbox/README.md,
"Attach"). What every client must know before reading that:

- the server sends a `hello` first (with a `channel`), then messages
  numbered `seq`; the client numbers its own, and acknowledges what it
  processed;
- after a disconnection, reattaching with `after` (the last `seq`
  processed) and the hello's `channel` resumes with nothing lost;
- one client at a time: each attach gives an `epoch`, and a lower epoch
  than one that attached is refused, so the newest client wins.

`sandbox/scripts/claude_smoke.sh` is a complete client that prompts a real
Claude. Then:

```sh
api -X POST "http://127.0.0.1:8100/v1/sandboxes/$ID/suspend" --data '{}'   # set it aside (stop)
api -X POST "http://127.0.0.1:8100/v1/sandboxes/$ID/resume" --data '{}'
api -X DELETE "http://127.0.0.1:8100/v1/sandboxes/$ID"                     # gone, with its volumes
```

## 6. Updating

```sh
git pull
./opam-exec dune build
./_build/default/sandbox/bin/pipeline.exe --once   # new images (status 0 when tagged)
sandbox/deploy/install.sh                          # the new control
systemctl --user restart abscind-control           # running sandboxes keep running
```

A new `:latest` takes effect at once: new sandboxes start from their
agent's new image, and if the proxy's image changed (only when the proxy itself
did), control restarts its egress proxy on it within a minute, and every
sandbox's open connections drop. To check the images before that, build them
under another tag first (`--once --tag check`) and run
`sandbox/scripts/api_check.sh` with `IMAGE=localhost/abscind-agent-claude:check`,
`VIBE_IMAGE=localhost/abscind-agent-vibe:check` and
`PROXY_IMAGE=localhost/abscind-proxy:check`.

If the installed control dates from before the proxy's own image, or from
before there was one image per agent, do these steps in this order: the new
control starts its proxy from `localhost/abscind-proxy:latest` and its
sandboxes from the two agents' images, which must exist by then. Its option
`--image` now takes `AGENT=IMAGE`.

If `agent/PROTOCOL` changed, the new control refuses images from before
it: rebuild the images (and any image derived from them) before creating
sandboxes. Existing sandboxes keep running on their old image. Control
can still list, suspend, resume and delete them (those are Podman's), but
attaching and exporting go through their own agentd, of the old
interface, and may fail: export what you need, then delete and recreate
them on the new image.

## 7. Checking it all

`sandbox/scripts/api_check.sh` starts its own control, on another port and
a temporary state directory, so it never touches the service on 8100 and
can run alongside it. It creates throwaway sandboxes, and checks the API, egress, credentials, suspend and resume
against real Podman, in a few minutes (no model quota). With a model
credential in its environment, `sandbox/scripts/claude_smoke.sh` does the
same with a real Claude, and with `MISTRAL_API_KEY` set,
`sandbox/scripts/vibe_smoke.sh` the same with a real Vibe (a little quota).

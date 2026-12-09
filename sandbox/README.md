# sandbox

An [OCurrent](https://github.com/ocurrent/ocurrent) pipeline that builds
an image for each agent and the egress proxy's (`Containerfile`, in this
directory) with Podman, incrementally:
each step is cached on its inputs and reruns only when they change. A
prototype of SANDBOX.md's decision 1.

Run it from the repository: `./opam-exec dune exec -- sandbox/bin/pipeline.exe`
(`--connection NAME` to build on another Podman, repeatable). It builds
from the repository's HEAD commit (only committed files go into the
images) and tags `localhost/abscind-agent-claude:latest`,
`localhost/abscind-agent-vibe:latest` and `localhost/abscind-proxy:latest`.
Those tags are what control runs, so tagging them is a deployment: `--tag
check` builds all three under another tag (`…:check`), to check them before
they become `latest`. `localhost/abscind-agent`, the image that had both
agents, is no longer built; one that is there stays as it is.

- **`--once`** builds once and exits when every machine's build, tag and
  base check have settled: one summary line each on stdout (`pipeline:
  IMAGE = ID from COMMIT (MACHINE)`, read from Podman, not from the cache;
  `pipeline: bases (MACHINE): …`, each base current, moved or not
  checked), exit status 0 if every image is built and its tag names it,
  1 otherwise. A machine's images are tagged only once all of them are
  built: if one fails, no tag moves there, and a fix in another waits for it.
  Ctrl-C ends it at once: a build cut off is not tagged.
- Without it, the pipeline keeps watching HEAD (every 10 s) and rebuilds
  on each commit.
- **Its state** is `var/` under the directory it runs from (OCurrent's
  database and each job's log, `var/job/DATE/`). One pipeline at a time
  per `var/`: a second is refused, naming the first's pid. At each start,
  what OCurrent would restore as settled is checked instead: a failure
  is retried, a tag redone, a build whose image is gone (`podman image
  exists` says absent) rebuilt; an image it cannot ask about (the
  connection down) is left, and said. `sandbox/scripts/pipeline_check.sh`
  shows each, on a scratch repository and tag, that the proxy's image
  keeps its id until one of its own inputs changes, and that Claude's keeps
  its layers when Vibe's changes.
- It has no web page: what it does is in its log on stderr (each command,
  `Exec: …`, and its `Result`).

## The images

`Containerfile` makes all three, with `agent/` as context (`containerignore`
sends only `dune-project`, `deps/`, `libs/` and `apps/`). Their programs
compile on the stage `deps`: the `ocaml/opam` image with the OCaml dependencies,
pinned.

**The egress proxy's image** (target `proxy`): Debian slim, libgmp, the CA
certificates and the program `abscind-proxy` (`agent/apps/egress_proxy`),
a small part of an agent's image. The proxy holds every sandbox's model
credential, so nothing of an agent's is in its image. Control starts it
again when the image's id changes, and every sandbox's connections drop
then. So the stage `build-proxy` copies only the proxy's own sources, and
nothing in the image names the commit: while those sources, its
dependencies, the bases and `DEBIAN_UPDATES` are the same, each build gives
the same id, from Podman's cache. (Once the cache is emptied, as by `podman
system prune`, the next build can give a new id, and one restart.)
`/opt/abscind/apt-versions` lists its packages, and
`/opt/abscind/apt-updated` the archives they came from (see below).

**The agents' images** (targets `agent-claude` and `agent-vibe`), one per
agent, so that a sandbox has nothing of the other's, and a bump of one leaves
the other's layers as they are:

1. `build`: compiles agentd and both adapters;
2. `claude`: downloads the `claude` binary of a pinned version and checks
   it against the sha256 committed for it (no installer runs);
3. `vibe`: installs Mistral Vibe's own ACP server, `vibe-acp`, into a venv
   under `/opt/agent/`: a pinned `uv` (its PyPI wheel, hash-pinned in
   `agent/deps/uv-requirements`) brings a pinned CPython (mistral-vibe
   needs >= 3.12; bookworm's 3.11 is too old), then the package closure of
   the pinned version with every artifact's sha256 committed
   (`agent/deps/vibe-requirements`, `--require-hashes`);
4. `runtime`, what both share: Debian slim, git, ripgrep, python3, agentd and
   the mock adapter in `/opt/agent/bin`, an `agent` user (uid 1000),
   `/workspace`. It starts agentd on `0.0.0.0:8787`, with its bearer token
   read from `/run/secrets/agentd-token`;
5. `agent-claude` adds `claude` and its adapter, `agent-vibe` the venv, its
   CPython and the links `vibe-acp` and `vibe`; the default command is its own
   agent's.

**Which agents an image has** is its label `abscind.agents`, `claude,mock` or
`vibe,mock`. Control refuses a spec whose agent its image lacks (400, `reason:
"image_lacks_agent"`). An image built on one of them inherits the label: one
that adds an agent must set it. An image without the label, from before it, is
taken while the interface (`agent/PROTOCOL`) is 2, and refused from the next
number on.

**What an image was built from** is in its labels (`podman image inspect
--format '{{json .Config.Labels}}' IMAGE`): `abscind.commit` (the commit
the pipeline checked out and built),
`abscind.opam-base` and `abscind.debian-base` (the bases, by the digests
committed in the Containerfile), `abscind.opam-repository` (the
opam-repository commit the OCaml dependencies resolve against),
and `abscind.claude-version` or `abscind.vibe-version`. The pipeline gives
them all (a `LABEL` that takes its value from an `ARG` can keep an earlier one
from Podman's cache), so in a build by hand each is `unrecorded`. Control reads
none of them; `abscind.agents` and `abscind.protocol`, below, it does.

**The bases are committed by digest** (the Containerfile's `OPAM_BASE` and
`DEBIAN_BASE`, with the tag each came from, when, and how to bump it): a
rebuild never changes them, so their security fixes come only with a bump,
a commit, which goes through the steps of a rebuild of `latest`. The
pipeline resolves the two tags weekly and logs whether each base is
current, has moved (`bases: TAG now resolves to …; the Containerfile has
…`), or could not be checked; it never rebuilds for it.

**apt is not pinned, but dated**: bookworm's fixes come into all the images
when `DEBIAN_UPDATES`, a date in the Containerfile, is bumped, with a
commit. Until then the steps that take them come from Podman's cache, and a
rebuild brings none. Bump it whenever a fix matters. To see what is pending
for an image: `podman run --rm --user 0 --entrypoint sh IMAGE -c 'apt-get
update > /dev/null && apt-get -s upgrade | grep ^Inst'`. What
came in is recorded: `/opt/agent/apt-versions`, every Debian package of
the image with its version, `/opt/agent/apt-versions-build`, the build
stage's (opam's system dependencies among them; headers and tools only,
the binaries link the final stage's libraries), and, in Vibe's image,
`/opt/agent/apt-versions-vibe`, `/opt/agent/python-version`,
`/opt/agent/vibe-version` and `/opt/agent/vibe-versions` (the installed
distributions; their wheels' sha256 are committed in
`agent/deps/vibe-requirements`). Read them with `podman run
--rm --entrypoint cat IMAGE /opt/agent/apt-versions`. api_check checks the
first against `dpkg-query` in the image.

**What apt read** (5x53akcw, written by `agent/deps/apt-record.sh`): `/opt/agent/apt-updated` (and
`/opt/abscind/apt-updated` in the proxy's image) gives, for each suite of
`debian.sources`, the state of the archive `apt-get update` read: `host
archive suite date`, the date being its `Release`'s `Date:` in UTC, e.g.
`deb.debian.org debian-security bookworm-security 2026-12-08T18:41:02Z`. A
first line, a comment, gives the build's clock, a hint only: the mirror
can lag. `debian.sources` names the live archive; the snapshot the Debian
base wrote there as a comment is replaced by a pointer to these files,
since the image is not in that state. So:
- `apt-versions` is the record of what is installed, not `debian.sources`.
- A derived image that wants apt pinned to the same state pins each suite
  to the snapshot.debian.org snapshot whose `dists/SUITE/InRelease` has that
  same `Date:`. To find it, start from the first snapshot at or after the
  date (`archive/ARCHIVE/YYYYMMDDTHHMMSSZ`): it can already hold a later
  publish, as debian-security publishes often. Then check the result against
  `apt-versions` (`dpkg-query -W`, or an `apt-get install --dry-run` that
  upgrades or downgrades nothing installed): a mirror's state and a
  snapshot's can still differ by a publish.
- `apt-updated` covers the image's installed packages (runtime's step, or
  the proxy's), not the builder stages': their apt state, like
  `apt-versions-build` and `apt-versions-vibe`, is a record of what they
  built.
- `DEBIAN_UPDATES` empties Podman's cache, it does not pin: two builds of
  one commit from cold caches, on different days, can differ in security
  updates (B3's trade-off). Each image's own files say which.

**Control and the images must match.** `agent/PROTOCOL` holds the number of
the interface between control and the image's agentd: the flags, files and
variables control gives it. The image carries it as the label
`abscind.protocol` (the pipeline passes it; by hand, `--label
abscind.protocol=$(cat agent/PROTOCOL)`), and control is built with it.
Control refuses an image with another number, or none: no sandbox from it
(400, `reason: "image_incompatible"`, naming both).
Increase the number in a commit that changes that interface
incompatibly, then rebuild both. Images
derived from ours keep the label; rebuild them on the new base.

The egress proxy has a number of its own, `agent/PROXY_PROTOCOL`, the label
`abscind.proxy-protocol` (by hand, `--label
abscind.proxy-protocol=$(cat agent/PROXY_PROTOCOL)`): its options, the files
control gives it, its readiness line and its facts. Control refuses a proxy
image (`--proxy-image`) with another number, or none, or that is missing,
before it touches the proxy that runs: that one stays, control's log says
why each minute, and no sandbox can be created until the image is right. If
no proxy runs, sandboxes have `proxy-down`.

Deploying a commit that changes either number, in this order and in one go,
since creations fail from the first step to the last:
1. the images, tagged `latest` (the running control refuses them);
2. the images derived from an agent's, rebuilt on it;
3. control, installed and restarted: it starts the proxy from the new image.

Running it (see SANDBOX.md for the intended flow), as the control plane
does: agentd as the container's root with two capabilities, the agent as
`agent` (`--user 0 --cap-drop=all --cap-add=SETUID,SETGID --security-opt
no-new-privileges`, `--security-opt unmask=/sys/fs/cgroup` so that agentd
may give the agent cgroups of its own, and `--agent-user agent` after the image, with
`--adapter-cmd`); mount a Podman secret as `agentd-token`
(`--secret NAME,type=mount,target=agentd-token,mode=0400,uid=0`); pass
Claude's credential as `CLAUDE_CODE_OAUTH_TOKEN` (from `claude
setup-token`) or `ANTHROPIC_API_KEY` (secrets with `type=env`); publish
the port on loopback only (`-p 127.0.0.1::8787`); and use `--init`. The
agent then cannot read the token, agentd's `/proc` entries or reach its
socket.

## The control plane

`control/` is a local program with a web page: start sandboxes from the
image, follow their state, delete them, and talk to each one's agent in a
terminal-like tab.

```sh
export CLAUDE_CODE_OAUTH_TOKEN=…     # or ANTHROPIC_API_KEY; not needed for mock sandboxes
../opam-exec dune exec -- sandbox/control/control.exe
# control: open http://127.0.0.1:8100/#token=…
```

As a systemd user service, from a build: `sandbox/deploy/install.sh`
installs the binary (`~/.local/lib/abscind/control`) and the unit
(`abscind-control.service`, port 8100), and prints the next steps: the
model credential as a file named like its variable in
`~/.config/abscind/credentials/` (0600), `systemctl --user enable --now
abscind-control`, and `loginctl enable-linger` to keep it running without
a login. Control takes the credential through systemd's `LoadCredential`
(`$CREDENTIALS_DIRECTORY`) and keeps it in memory: it is in no unit file,
command line or process environment, and is read at start (a change takes
a restart). It prints its page's address with the token only to a
terminal; elsewhere, as under systemd (the journal is readable by others)
or into a file, it prints where the token is, never the token (23t17pky). Control also still reads the
credential from its environment, as above.

A restart (`systemctl --user restart abscind-control`, after a rebuild)
leaves running sandboxes and the egress proxy alone (`KillMode=process`:
Podman keeps their conmon in control's cgroup); the new control finds them,
and clients reattach.

Control's token, for clients, is in `STATE/token` (by default
`~/.local/state/abscind/control/token`, mode 0600; `--token-file` sets
another): a stable path and mode, part of the interface.

The page:

- **New sandbox** (Claude, Vibe, or the mock adapter, which needs no model)
  starts a container from the agent's image (build them with the pipeline
  first), the same way as described above: a fresh agentd token
  as a Podman secret, Claude's credential from control's environment as
  an env secret, `--init`, no capabilities, limits, a free port on
  127.0.0.1, its own workspace and Claude volumes. The list refreshes every
  few seconds; **Delete** removes the container, its secrets, volumes and
  token.
- **Open** (or double-click a row) opens the sandbox in a tab of the panel
  at the bottom, which folds down to its tab bar (▾). The tab shows the
  session's events as they come, history included: the agent's text, tool
  calls and their output (folded), turn ends. Permission requests appear
  with one button per option. Type a prompt and press Enter; Esc cancels
  the running turn; ↑/↓ recall earlier prompts. Open tabs come back after
  a reload.

How it works:

- control listens on 127.0.0.1 (`--port`, default 8100), and optionally
  on a Unix socket (`--socket PATH`, mode 0600).
- Every request needs control's token as `Authorization: Bearer TOKEN`,
  API clients and the page alike. The page itself (`/`) is served without
  it: static, with no secret in it. It takes the token from its URL's
  fragment (`/#token=…`, which the browser never sends to a server),
  removes it from the address bar, keeps it for that tab only
  (`sessionStorage`), and asks for it when it has none (a new tab, or a
  wrong token). The URL as opened may still stay in the browser's history,
  and in the shell's if typed there: the user's own profile, as with any
  URL holding a token. There is no cookie, which the browser would also send to
  every other service on 127.0.0.1. The page runs only its own script
  (`Content-Security-Policy`, by hash), talks only to control, and cannot
  be framed. A WebSocket upgrade from another origin (`Origin` other than
  control's own, or `Sec-Fetch-Site` other than `same-origin`) is refused
  whatever its credential. Requests must also name an allowed `Host`, and
  bodies must be
  `application/json`. The token is kept in the state directory (`token`,
  0600) and survives restarts; `--token-file` reads it from elsewhere.
- It proxies requests to each sandbox's agentd
  (`/v1/sandboxes/ID/agentd/...`), adding that sandbox's bearer token,
  including the event stream (with `Last-Event-ID`). Clients never see
  agentd tokens. agentd's status passes on (a 404 for an unknown session,
  with agentd's body); 502 when agentd cannot be reached. The event
  stream is chunked, each event a chunk as it comes: when agentd's
  stream ends (agentd stopped), the response ends and the connection
  can be reused; reconnect with `Last-Event-ID`. A client that takes
  nothing for 30 s, or an event over 16 MiB, drops the connection.
- Sandboxes outlive control: they are containers labelled
  `abscind.sandbox`, and their tokens are kept in
  `~/.local/state/abscind/control/` (`--state-dir`; 0700, tokens 0600).
  Restarting control finds them again.

### API v1

The interface agreed with coalesce's agent host (its page: "Coalesce on
Abscind"). Errors are `{"error": "…"}`.

| Request | Answer |
|---|---|
| `PUT /v1/sandboxes/KEY` with a spec | 201 and the record; 200 if KEY's sandbox exists with the same spec; 409 with `{"error", "sandbox": record}` if with another; 400 for an invalid spec |
| `GET /v1/sandboxes?label=K=V&key=KEY&…` | `{"sandboxes": [record…]}`, from Podman; every filter must match (`label=K` alone: the label exists) |
| `GET /v1/sandboxes/ID` | the record, or 404 |
| `DELETE /v1/sandboxes/ID[?keepVolume=1]` | 204, also when already gone; 500 when its container, or control's directory for it, could not be removed: this request touched no volume (an earlier one that got a 503, a 504 or no answer may have), and it can be sent again; 503 with the reason `volumes_left` when everything else is gone but a volume may still be there (Podman did not remove it: in use by another container, say), which the next sandbox of the key would reuse: send it again; 404 for an ID control never gives out (not `abscind-` and 16 lowercase hex digits), which names no sandbox; `keepVolume` keeps the workspace and agent-state volumes, which a sandbox recreated for the same key reuses. Without it, volumes kept earlier are removed too, even when the sandbox is gone |
| `GET /v1/volumes?label=K=V&key=KEY` | `{"volumes": [{id, key, labels, volumes, inUse}…]}`: sandboxes' volumes, kept or in use, for garbage collection |
| `GET /v1/images` | `{"images": [{ref, names, id, agents, createdAt}…]}`: the pipeline's agent images and those derived from them under a name `localhost/abscind-…`, `ref` by digest; `agents`, the agents it has (`null`: its label does not say) |
| `GET /v1/events?label=K=V&key=KEY` | an SSE stream of the sandboxes' changes, each with the record; resumes with `Last-Event-ID`: see below |
| `GET /v1/sandboxes/ID/logs?follow=1&since=…&tail=N` | `podman logs`, stdout and stderr together, as text; `since` as Podman takes it (`2026-11-19T10:00:00Z`, `10m`); 404 if no such sandbox; a client that takes nothing for 30 s is dropped |
| `PUT /v1/sandboxes/ID/import?branch=B&start=S` | a git bundle in (`application/x-git-bundle`), at any time: upstream refs only; see below |
| `DELETE /v1/sandboxes/ID/upstream?branch=X` | forget upstream refs (repeatable), e.g. merged branches; 204 |
| `GET /v1/sandboxes/ID/git` | the repository's state: `head`, `dirty`, `modified` (tracked files changed, staged or not; a rename or a conflicted file counts once), `untracked` (paths neither tracked nor ignored, at most 200; `untrackedTruncated` beyond), `branches` and `upstream` with their tips |
| `POST /v1/sandboxes/ID/suspend?mode=stop\|pause[&force=1]` | the record: the sandbox set aside; see below |
| `POST /v1/sandboxes/ID/resume` | the record: running again; see below |
| `GET /v1/sandboxes/ID/export?ref=R&base=B&commitDirty=tracked&message=M[&force=1]` | a git bundle of `B..R` (all of `R` without `base`), made in the sandbox: see below |
| `GET /v1/info` | what holds for every sandbox of this control: see below |
| `/v1/sandboxes/ID/agentd/…` | agentd's own API, proxied (HTTP mode); 502 if it cannot be reached, or for an answer over 16 MiB |
| `GET /v1/sandboxes/ID/attach?epoch=N&after=SEQ&channel=C` | relay mode: a WebSocket to the agent, one A2 frame per text message; see below |

The KEY is the client's name for the sandbox (e.g. `project/task`,
URL-encoded); the sandbox's ID derives from it (`abscind-` and 16 hex
digits of its hash), which makes creation idempotent. Keys and label
values are the client's text, given back as they came: valid UTF-8, without
C0 controls or DEL, but possibly with C1 controls or marks that change the
direction of text (Bidi), which can make one read as another. Whoever shows
them to a person escapes those. Control's web page shows neither, and its
log escapes them. A spec, every field optional:

```json
{
  "image": "localhost/abscind-agent-claude@sha256:…",
  "agent": "claude",
  "mode": "relay",
  "placement": "local",
  "labels": { "coalesce.task": "7w52zsb7" },
  "env": { "GIT_AUTHOR_NAME": "…" },
  "secrets": { "CLAUDE_CODE_OAUTH_TOKEN": { "from": "control" },
               "SOME_KEY": { "value": "…", "as": "file" } },
  "resources": { "memory": "4g", "cpus": 2, "pids": 1024 },
  "maxLifetime": "PT24H",
  "egress": { "allow": ["registry.npmjs.org", "*.githubusercontent.com"] }
}
```

- `agent`: `claude` (default), `vibe` or `mock`. `image`: by
  default the agent's own (`--image AGENT=IMAGE`; the mock's is Claude's). One
  without the agent is refused: 400, `reason: "image_lacks_agent"`, with a
  `why` for a person.
  Vibe runs through its own ACP server (`vibe-acp`, in its image), not an
  adapter of ours; agentd spawns it like any other `--adapter-cmd`.
- `model`: the model the agent's sessions start on, one of `/v1/info`'s
  `agents[].models` or any name the agent resolves (claude: an alias or a
  model id; `default` is Claude Code's own; vibe: only a model of its
  list, which `agents[].models` is, or another name the catalog gives one
  of them, since Vibe runs any other as its default without a word). For
  vibe, when control has the list (`modelsSource: "api"`), a model outside
  it is refused with a 400 naming the models it runs, after control asks
  for the list again (at most once a minute, so the refusal can follow a
  change in the catalog by that much); without a list it is taken, nothing
  being known. A sandbox that exists is not checked again. Not starting with `-`, no
  spaces; refused for an agent without models (mock), or with the agent's
  own variable in `env` too (claude: `CLAUDE_MODEL`). A client may still
  change it in a session (`session/set_config_option`, the `model`
  config option). Counts in the fingerprint when set.
- `mode`: `http` (default), agentd's HTTP API on a port published on the
  host's loopback, which the web page uses; or `relay`, where the client
  is the ACP host itself, attached through `/attach`, and no port is
  published. `http` counts in the fingerprint as if absent, so sandboxes
  made before `mode` existed keep theirs.
- Secrets become Podman secrets (given on stdin, never on a command line
  or in a label): `"as": "env"` (default) sets the variable, `"as":
  "file"` mounts `/run/secrets/NAME`. A secret has a `value`, or
  `"from": "control"`: the value of that variable in control's
  environment, for the Claude credentials (`CLAUDE_CODE_OAUTH_TOKEN`,
  `ANTHROPIC_API_KEY`) only, so that clients need not hold them; 400 if
  control lacks it. A sandbox whose spec names no credential gets none.
- Unknown fields are rejected, and so are fields not supported yet
  (`volume`, any `placement` but `local`), rather than ignored.
- Two PUTs are "the same" when the specs as sent match, secret values
  aside: an absent `image` stays absent, whatever control's default is
  (the record shows the image in use). A changed secret value is
  therefore not applied to an existing sandbox: delete and recreate it.
- A PUT never restarts anything: for an existing sandbox that has exited,
  it answers 200 with the record as it is.
- `maxLifetime` sets `expiresAt`; nothing enforces it yet.
- `egress.allow`: hosts the sandbox may reach besides its agent's own
  (`claude`: `api.anthropic.com`, `vibe`: `api.mistral.ai`), as `host`, `host:port` or `*.domain`
  (its subdomains), port 443 unless given; names only, no IP addresses.
  The client answers for what it adds. An entry that reaches a model API
  host control sets no credential for makes the sandbox `hosts`, not
  `allowlist`: `*.mistral.ai` does, through Mistral's regional and Codestral
  hosts, and `*.anthropic.com` through Anthropic's staging API. Counts in the fingerprint only when not empty. `HTTPS_PROXY` and `https_proxy` are control's: a spec
  setting them is refused. A vibe sandbox's starting model goes to
  `VIBE_ACTIVE_MODEL` (the spec's `model`); `"default"` sets nothing.
- `egress.require: "allowlist"` (the only value): create the sandbox only
  if its record would say `"egress": "allowlist"`; otherwise a 400 with
  `{"error", "reason": "egress_not_allowlist", "why"}`, `why` saying what
  to change (e.g. "the spec gives no credential control can keep out of
  the sandbox (only CLAUDE_CODE_OAUTH_TOKEN, as an environment variable;
  it gives ANTHROPIC_API_KEY)"), and nothing created. Counts in the
  fingerprint when set.

Egress (`"egress": "hosts"`): each sandbox is alone on an internal
Podman network (no route out, no DNS beyond it) with control's egress
proxy (`abscind-proxy`, from its own image, in a container of its own,
one per control), which it reaches through `HTTPS_PROXY`
(`http://ID:TOKEN@egress-proxy:3128`, its own credential, as a secret).
The proxy accepts `CONNECT` to the hosts of the sandbox's list only,
resolves them itself, and refuses non-public addresses and this
machine's own; it logs every decision (`podman logs abscind-proxy-…`).

Its names: control makes Podman's DNS forwarder the one DNS server of the
proxy's network out (`abscind-proxy-…`), at the proxy's start, at each
sandbox's creation and every minute, and replaces any other server set
there. Otherwise Podman's DNS stops resolving once the host's
`/etc/resolv.conf` is replaced after Podman started its DNS, as
NetworkManager does at boot: not at once, but at the next sandbox's
creation. The forwarder's address comes from Podman's own record of it
(`DnsForwardIps` in `RUNROOT/networks/rootless-netns/info.json`), which is
not an interface of Podman's: if it cannot be read, control logs a warning
and changes nothing. With rootful Podman there is none, and control sets
nothing. The forwarder itself still asks the host's resolver, by default
the first nameserver of the host's `/etc/resolv.conf`, probably as it was
when Podman's network started. With a local one (systemd-resolved's
127.0.0.53) that stays right; without, a change of network can leave it
asking the old network's. Control looks a model host up in the proxy every
minute, and says so when that fails (`proxy-dns`, below).

Claude sandboxes get `CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1` unless
their spec sets it. What agents will meet:

- git over HTTPS and most package managers (npm, pip, opam through curl)
  honour `https_proxy`; plain `http://` fails (no `HTTP_PROXY`: the proxy
  is `CONNECT` only), and so does git over SSH, or anything that ignores
  the proxy variables;
- the proxy is checked every minute and started again if it stopped or
  its image changed (not the agents'); its tunnels drop then, and a sandbox started in
  that moment may see its first connections fail until the new proxy is
  up (its network is attached again then).
- abscind's CA (what the next point needs): control makes it at start in
  `STATE/egress/ca/`, `ca.key` (P-256, 0600, read by the proxy only) and
  `ca.pem`, name-constrained to the model API hosts of the agents it can
  set credentials for (`api.anthropic.com`, `api.mistral.ai`), so no
  certificate it signs
  for another name is valid. Remade when those hosts change or it is
  within 90 days of expiring (10 years); delete both files to rotate it.
  Each sandbox that uses it mounts a copy of its own (`STATE/ID/ca.pem`),
  written when its container starts. So **once the CA is remade, as when an
  agent with a new model host is added, the model API calls of the sandboxes
  that run fail**: each has a `ca-replaced` problem, and control's log names
  them. Suspend each with `mode=stop` and resume it; new sandboxes, and
  stopped ones when they resume, get the new CA.
- The model credential stays with control (stage b; `--no-egress-injection`
  turns it off): for an agent that allows it (claude with
  `CLAUDE_CODE_OAUTH_TOKEN`, vibe with `MISTRAL_API_KEY`, given as an
  environment variable), the sandbox
  gets a fresh placeholder of the same shape, the real value staying in
  control's state (`STATE/ID/egress-credential`, 0600) and the proxy's
  policy; the sandbox gets abscind's CA (`/etc/abscind/ca.pem`, in the
  agent's CA variable: `NODE_EXTRA_CA_CERTS` for Claude, `SSL_CERT_FILE` for
  Vibe); the proxy terminates TLS for its model API host
  and sets the credential on each request, the sandbox's own credential
  headers dropped. Its record says `"egress": "allowlist"`.

`GET /v1/info`:

```json
{ "egress": "hosts", "image": "localhost/abscind-agent-claude:latest",
  "imageExists": true, "credentials": ["CLAUDE_CODE_OAUTH_TOKEN"],
  "agents": [
    { "name": "claude", "credentials": ["CLAUDE_CODE_OAUTH_TOKEN", "ANTHROPIC_API_KEY"],
      "injectable": ["CLAUDE_CODE_OAUTH_TOKEN"], "modelHosts": ["api.anthropic.com"],
      "models": [{ "id": "default", "name": "Default" }, { "id": "opus", "name": "Opus" }, …,
                 { "id": "claude-opus-5-5", "name": "Claude Opus 5.5" }, …],
      "defaultModel": "default", "modelsSource": "api",
      "image": "localhost/abscind-agent-claude:latest", "imageExists": true, "imageProtocol": "2" },
    { "name": "vibe", "credentials": ["MISTRAL_API_KEY"],
      "injectable": ["MISTRAL_API_KEY"], "modelHosts": ["api.mistral.ai"],
      "models": [{ "id": "default", "name": "Default" }, …],
      "defaultModel": "default", "modelsSource": "api",
      "image": "localhost/abscind-agent-vibe:latest", "imageExists": true, "imageProtocol": "2" },
    { "name": "mock", "credentials": [], "injectable": [], "modelHosts": [],
      "models": null, "defaultModel": null, "modelsSource": null,
      "image": "localhost/abscind-agent-claude:latest", "imageExists": true, "imageProtocol": "2" } ] }
```

| Field | | |
|---|---|---|
| `egress` | REQUIRED | the network policy every sandbox this control creates has at least: `hosts`. Each record says its sandbox's own, which may be better, and a spec can require `allowlist` (`egress.require`). `hosts`: the sandbox reaches only the hosts listed in its record (`egressAllow`), through control's proxy; a model API host may take any account's credential through it, so clients treat `hosts` like `open` for data leaving. `allowlist`: as `hosts`, and every model API host it can reach (control counts `api.anthropic.com`, `api.mistral.ai`, and Mistral's `api.eu.mistral.ai`, `api.us.mistral.ai` and `codestral.mistral.ai`), on any port, only with control's credential, set by the proxy, which it does only for the host of the sandbox's own agent, when control keeps its credential; and the sandbox holds no real model credential (none from control, and no agent's credential variable in its secrets or its env, besides the kept one); a model API host on a port other than 443 in `egress.allow` makes the sandbox `hosts`: a plain tunnel when control keeps no credential for it, refused by the proxy when it does (`terminated-port`); a sandbox whose agent has no model host and whose `egress.allow` reaches none is `allowlist` too. `open`: no restriction (sandboxes made before the proxy). A record's value is settled when its sandbox is created: a control restarted with `--no-egress-injection` changes new sandboxes only (existing ones keep their kept credential, and their `allowlist`, until recreated). An open set, like `state`: treat a value you do not know as `open` |
| `image` | | Claude's default image; each agent's own is in its entry of `agents` |
| `protocol`, `imageProtocol` | | the interface control speaks, and that image's (`null`: none); they must be equal |
| `imageExists` | | whether that image is built (`null`: Podman could not say) |
| `proxy` | | the egress proxy's image: `{image, imageExists, protocol, imageProtocol}`, as the fields above, with its own interface number |
| `credentials` | | the Claude credentials in control's environment, by name, which a spec may take `"from": "control"` |
| `logs` | | `{driver, maxSize}`: the log driver and size control runs every container with, `k8s-file` and `16mb` (see GUARANTEES, Logs) |
| `agents` | | the agents a spec may name: the credentials each takes, those control keeps out of the sandbox (`injectable`: with one of them, the sandbox's egress is `allowlist`), the model API hosts it uses (not its provider's others), its models with the default, and the image its sandboxes start from when their spec names none (`image`, `imageExists`, `imageProtocol`) |

Only `egress` and `agents` are part of the interface clients rely on; the
other fields are for the page and may change.

An agent's `models` (`null`: not known) are the names it resolves itself
(claude: Claude Code's aliases, `default`, `opus`, `sonnet`, `haiku`,
each family's current model; vibe: `default` and Vibe's two built-in
models), then what its API lists, asked by control
with the credential in its environment (never from a sandbox), refreshed
hourly. For vibe that is the catalog Vibe itself fetches at start
(`/v1/model-catalog`), not `/v1/models`, less what Vibe would not run
(no tool calls, another provider) and the models behind a plan, which a
sandbox cannot get. `modelsSource` says which: `"api"`, or `"aliases"` when control
has no credential the API takes or the call failed (the list is then
partial). A client may still pass a model outside the list: claude
resolves it; for vibe it is refused while control has the list (see the
spec's `model`).

A record:

```json
{ "id": "abscind-3f9a…", "key": "proj/7w52zsb7", "agent": "claude", "mode": "relay",
  "image": "…", "labels": { … }, "placement": "local",
  "state": "creating | running | paused | exited | deleting",
  "detail": "Up 5 minutes", "exitStatus": null,
  "egress": "allowlist", "egressAllow": ["api.anthropic.com", "registry.npmjs.org"],
  "createdAt": "2026-11-19T10:00:00Z", "expiresAt": null,
  "volumesReused": false, "model": null, "problems": [] }
```

- `state` is an open set: treat any value you do not know as not running.
  A container that was created but never started (control stopped
  halfway) reads `exited`, with detail `never started`. One that was
  started but whose agentd was not seen ready reads `exited` too, with
  detail `its start did not finish` and no `exitStatus`, though its
  container may run: see "When Podman hangs" below.
- `suspended`: `"stop"` or `"pause"` when the sandbox was set aside on
  purpose (suspend), `null` otherwise, and always `null` with `running`: an
  `exited` sandbox with `null` has stopped by itself, or its creation did
  not finish.
- `model`: the spec's model, what its sessions start on (`null`: the
  agent's default). Not the live value: after a session switches
  (`session/set_config_option`), the session's `model` config option
  says what it runs on.
- `volumesReused`: the sandbox was created on volumes a deleted sandbox of
  the same key kept, so its agent's earlier sessions are there.
- **Busy** (pt6w50dr): `GET /v1/sandboxes/ID/busy` answers
  `{"busy": …, "activity": …}`, whether anything of the agent's runs, read
  live at each call, never kept; 404 for no such sandbox. Apart from the
  record (and the listing and the events), which stay as cheap as before:
  each call is a `podman exec`, up to 5 s on a hung container, so only a
  client that needs it pays. Part of the interface.
  - `busy: true`: a turn is in progress, or an ACP terminal of the agent's
    runs, or a **foreign process** runs in the container (below).
    `false`: none of them; an `exited` sandbox reads `false` (stopping
    killed everything in it), with `activity: null`. **`null`: cannot
    tell, never "no turn"**: paused (a frozen container cannot be asked),
    creating, deleting, a start that did not finish, **http mode always**
    (a client that needs `busy` must use relay mode), or a read that failed,
    did not settle, or took over 5 s (a hung container). No lock is taken.
  - `activity`, `null` when `busy` is, and for an `exited` sandbox. `busy`
    is the value to act on for whether anything runs; `prompts`, `channel`
    and `lastSeq` are, for whether a prompt arrived (below); the rest is
    for logs:
    `turnInProgress` (agentd's relay forwarded a `session/prompt` it has
    not seen answered: the 409 `turn_in_progress`'s value; a host losing
    its channel does not clear it, the agent's exit does), `terminals`
    (ACP terminals agentd runs for the agent that have not exited; Claude
    does not use them, its Bash tool runs commands itself), `processes`
    (the foreign ones); and, of one moment (wsc4z3wx): `prompts` (the
    JSON-RPC ids, as sent, of the `session/prompt` requests not answered,
    in no particular order; `turnInProgress` is whether there is one),
    `channel` (the relay's, as in the hello) and `lastSeq` (the last seq
    it gave a frame for the host, 0 for none). These three are `null` with
    an image from before them.
  - **Whether a prompt arrived**, for a host that lost its channel after
    sending one, with an id never used before on that channel:
    1. Attach with the new epoch, and receive the hello. Before that, a
       prompt still on its way on the old connection could arrive after
       the read.
    2. Read `GET …/busy`. If `activity` is `null` with `busy: null`, it
       says nothing of prompts either: read again.
    3. The `channel` is not the one the prompt was sent on: another run of
       agentd, whose `prompts` say nothing of it.
    4. The id is in `prompts`: the prompt arrived, and is not answered.
       Wait.
    5. It is not: once the host has processed the channel's frames up to
       `lastSeq` without its answer, it never arrived, and may be sent
       again. Processed by any run of the host: a frame it acknowledged is
       not replayed, so acknowledge only what is recorded, or a prompt
       that was done is sent again.
    6. The channel ended (its exit frame, which has no seq), or the read
       gives `busy: false` with `activity: null`, an `exited` sandbox: the
       agent is gone, and that is the answer to everything on the channel.
       Send nothing again on it.

    While waiting, reading every 15 s is fine; not much faster, since each
    read is a `podman exec`.

    An unanswered prompt has no time limit and does not mean progress: it
    may wait for a person's permission for days. `session/cancel` alone
    does not clear it; the agent's answer does, or its exit.
  - A process is **foreign** unless it is: PID 1; agentd or its
    ancestors; a client connected to agentd's socket or its ancestors
    (this read, a host's attach, and what `podman exec` put above them;
    safe because the agent cannot connect to that socket, whose directory
    is agentd's, 0700: a process that could would exclude itself);
    a zombie (not running: it cannot write); or the agent's own: the
    adapter agentd started, or, under it with only such processes between,
    one whose name (argv[0], else comm) is on the agent's helper list
    (claude: `claude` and `agentd`, the MCP bridges; vibe:
    `vibe-background`, the worker it keeps for its own upkeep, and
    `agentd`; mock: `agentd`). So a background shell, a test run, a `claude -p` left
    running after its shell exited (reparented to PID 1) and control's own
    `podman exec` of git all count. Identity is by name, read from
    `/proc/PID/stat` and `cmdline`: agentd cannot read the agent's `exe`.
    A process that renames itself to a helper's name under the agent's
    chain is missed: that takes the agent's doing, and the agent controls
    its container anyway.
  - /proc is listed twice and scanned again, up to three times, while new
    pids appear; a pid gone or unreadable when read counts. A scan that
    never settles reads `null`.
  - **The order for a client** comparing the sandbox's work with its own
    (e.g. before collecting a kept volume): call `GET …/busy`, and only
    when `busy` is `false` read the git state (`GET …/git` or an export),
    then compare. Read the other way round, a process could commit after
    the git read and exit before the `busy` read. One read is enough:
    after `false`, the work changes only through a new prompt (which the
    client sends itself) or a process started by one already running,
    which would have counted. One exception: Vibe's worker may, after
    `false`, remove a git worktree that Vibe itself made for a session
    since deleted or archived, and the branch Vibe created for it; Vibe
    makes such worktrees by itself only with its `auto_worktree` setting,
    off by default.
- `problems`: what went wrong for the sandbox, for a client to tell a
  person; always present, `[]` when none:
  ```json
  { "key": "egress-refused:www.iana.org:443", "kind": "egress-refused",
    "since": "…", "last": "…", "count": 3,
    "detail": { "host": "www.iana.org", "port": 443 },
    "message": "The agent tried to reach www.iana.org:443, which is not in this sandbox's egress.allow. …" }
  ```
  `key` is the kind and its subject: unique in the list, stable while the
  problem lasts (a repeat updates `last` and `count`), so its appearance
  and disappearance pair up. `message` is for a person, says what to do
  when there is something to do, and never holds a credential. `detail`
  is structured, for kinds with a subject. Kinds, an open set (show one
  you do not know by its `message`):
  - `egress-refused`: the proxy refused a host not in `egress.allow`
    (`detail`: `host`, `port`), or a model API host whose credential
    control keeps, on a port other than 443 (`detail.reason`:
    `terminated-port`; the entry should leave `egress.allow`). Forgotten an hour after its last refusal;
    at most 64 hosts listed per sandbox.
  - `egress-refused-more`: refusals of hosts beyond those 64, counted in
    one entry, so that a full list shows it is full.
  - `proxy-down`: control cannot start the egress proxy, so the sandbox
    reaches no host; cleared when it is back (checked every minute).
  - `proxy-dns` (`detail.host`, the name looked up): the egress proxy runs
    but cannot resolve names, so the sandbox can probably reach no host:
    this machine is offline, or Podman's DNS does not work. From the second
    failed lookup in a row; cleared by the first that succeeds (looked up
    every minute), and replaced by `proxy-down` if the proxy stops.
    `count` says how long it has lasted: 1 at that second failure, about 10 s
    after the first, and one more at each failed lookup since, so about one a
    minute. A lookup that could not be made adds nothing. It starts again at
    1 when the problem comes back after it was cleared, or after a restart of
    control, and on a sandbox created meanwhile.
  - `proxy-detached`: the egress proxy runs, but is not attached to this
    sandbox's network, so the sandbox reaches no host. Control tries again
    every minute, for its own sandboxes only (those whose network has its
    proxy's label: another control on the same Podman has its own);
    cleared once it is attached, and replaced by `proxy-down` if the proxy
    stops.
  - `egress-policy-invalid` (`detail.reason`): control's files for the
    sandbox do not make a valid entry of the proxy's policy, so it is left
    out and denied everything. Recreate the sandbox (`DELETE
    …?keepVolume=1`, then `PUT`).
  - `egress-policy-unread` (`detail.reason`): the proxy could not read the
    sandbox's entry and denies it everything; usually a proxy older than
    control: rebuild its image, with the pipeline. Cleared when control
    restarts the proxy.
  - `egress-policy-stale` (`detail.reason`): control could not write the
    policy at all, so the proxy applies the previous one: a sandbox
    created since is denied everything, one deleted since still admitted.
    On every sandbox; retried each minute, cleared by the next write.
  - `log-unbounded` (`detail.driver`): the sandbox was created before
    control ran containers with the `k8s-file` log driver and a size, so
    its log is unbounded (with `journald`, in the user's journal, shared
    with control's log). Raised when control starts; recreate the sandbox
    (`DELETE …?keepVolume=1`, then `PUT`) to bound it.
  - `proxy-token-lost`: control's copy of the sandbox's proxy token is
    empty (a crash emptied the file), so the sandbox is left out of the
    egress policy and reaches no host. Gone with the sandbox: recreate it
    (`DELETE …?keepVolume=1`, then `PUT`, keeps its workspace).
  - `ca-replaced`: abscind's CA was replaced since the sandbox last started
    (running or paused), so its agent does not trust the proxy for the model
    API and its calls there fail. Suspend it with `mode=stop` (`force=1` if a
    turn is in progress, which failing calls may leave), then resume it: the
    resume's answer no longer has the problem. A pause and a resume do not
    help; recreating it does.
  - `model-credential-rejected` (`detail`: `status`, 401): the model
    API refused the credential control keeps for the sandbox, on its own
    calls (paths under `/v1/`); the agent cannot work until it is renewed
    and the sandbox recreated. Cleared by the next request that succeeds.
  - `model-quota` (`detail`: `retryAfter`, if the API gave one): the
    model API refused the sandbox's requests with a 429. Cleared by the
    next request that succeeds.

  Problems live in control's memory: a restart of control drops them until
  they recur.
- One control runs per state directory (a lock file in it); a second one
  exits.

When Podman hangs: control waits for a podman command at most
`--podman-deadline` seconds (120 by default, plus what a stop or a removal
waits by itself), then ends it (SIGTERM, SIGKILL 5 s later), and the answer
is **504 with the reason `podman_timeout`**, on any route that runs one
(transfers have their own deadline and reason). What the command did is not
known, and the same request can be sent again. One request can take the
limit more than once (the command, then its cleanup), and waits for earlier
ones on the same sandbox; control goes on with it if the client leaves.

- `PUT`: what was made is cleaned up, its volumes kept. If that fails or
  hangs too, the sandbox may be left half made: `exited`, with detail `its
  start did not finish` and `suspended` `null`. The next `PUT` of its key,
  with any spec, removes it and creates it. Suspend and resume answer 409
  with the reason `creation_unfinished`. The same if control is killed
  during a creation.
- `DELETE`: it stops where it hung. The container may be gone and a volume
  still there, or one volume gone of the two (`GET /v1/volumes?key=KEY`
  says).
- Suspend: the record says what the container is, `running` without
  `suspended` if it still runs.
- Resume: after a pause, the record says what the container is. After a
  stop, a container that was started is stopped again; if that hangs too,
  the record still reads `exited` with its `suspended`, attach is refused,
  `busy` is `null`, and the next resume stops the container first, then
  starts it. A suspend stops it.
- The egress proxy: if it hung while control started it again, every
  sandbox has `proxy-down` until the next try, a minute later; otherwise
  the proxy that runs is left alone.
- The events' stream is dropped; reconnecting repairs it.
- Not covered: a podman that waits in the kernel (state D) cannot be
  killed, and holds up its sandbox until it ends. One that ignores SIGTERM
  and is killed during `podman run` can leave a `conmon` and a `crun`
  process that Podman does not know of, the container's command not started.

Events (`GET /v1/events`), one per change of a sandbox:

```
id: 1795095314513070877
data: {"event": "start", "time": "2026-11-19T13:35:14Z", "sandbox": record}
```

- Every stream starts with a `snapshot` event for each sandbox there is,
  then a `synced` event (`{"event": "synced", "time": …}`, no sandbox):
  the snapshot is complete, and a client may drop the sandboxes it knew
  of that were not in it. Then it follows: one request gives the whole
  state and every change after it.
- `sandbox` is the record as it is when the event is sent, not when it
  happened, so a client applies the last record it got for each sandbox
  and never goes back to an older state. A sandbox that is gone has
  `"state": "deleted"` and only `id`, `key`, `agent` and `labels`.
- `event` says what happened: Podman's `create`, `start`, `died`,
  `pause`, `unpause`, `remove`; `snapshot`; `update`, a change Podman
  has no event for (a creation or a resume that ended: `creating`, or
  `exited` with its `suspended`, lasts until agentd is ready); or `problems`, a problem's key appeared in or disappeared
  from the record's `problems` (a repeat is no event). An open set; treat
  one you do not know like `update`.
- An id is Podman's time for the event in nanoseconds (`update`,
  `snapshot` and `synced` repeat the latest). On reconnecting with
  `Last-Event-ID`, the stream sends the snapshot, then replays Podman's
  events after that id from Podman's journal, so a deletion is not
  missed, across restarts of control too, as long as Podman keeps them.
- A stream ends (cleanly) if the client falls more than 1024 changes
  behind; reconnecting repairs it.
- Events arrive a moment after the fact; a quick transition may show
  only its end (e.g. `running` then `deleted`).
- A comment line every 15 seconds keeps the connection alive.

The attach route's WebSocket (`control/websocket.ml`, RFC 6455, text and
binary messages, no extensions) enforces every rule an endpoint must
check, and closes with the matching code (1002, 1007, 1009) on a
violation; invalid UTF-8 is refused as soon as its bytes arrive.
`sandbox/scripts/autobahn.sh` runs Autobahn's test suite against it (all
301 cases pass, none of them non-strictly; compression is not tested,
since none is negotiated).

Attach (relay mode), `GET /v1/sandboxes/ID/attach`, a WebSocket, by
the sandbox's id (from its record), not its key:

- Query: `epoch` (required), and, on a reattach, `after` (the last seq the
  host processed) with `channel` (from the last hello): `after` counts
  only with a matching channel and within its end, otherwise the host
  gets the whole channel.
- Each text message is one frame, without a newline: from us,
  `{"hello": {"channel", "lastHostSeq"}}` first, then `{"seq", "msg"}`,
  `{"ack": n}` (the host's frames up to n are taken, so it may forget them:
  sent when 64 frames or 256 KiB are unacknowledged, or 1 s after the last
  of them), and `{"exit": {"status": …}}` when the agent exits; from the
  host, `{"seq", "msg"}` (and `{"ack": n}`). A host ignores a frame it does
  not know: later versions may add some. The rest (replay, epochs, pending
  requests, files and terminals served inside) is agentd's: see
  agent/README.md.
- Host request ids must be unique across epochs (prefix them with the
  epoch, `"7:42"`). After `exit`, requests are dropped: the exit frame
  answers them. A signal, by its name in the exit frame (`"SIGKILL"`), shows
  as `exitStatus` 128 + its number in the record (137).
- Before the upgrade: 409 with the record if the sandbox is not in relay
  mode or not running, or for an epoch lower than one that attached; 426
  for a plain HTTP request.
- We reach agentd with `podman exec -i ID agentd attach`, a process in the
  container that connects to agentd's socket there and copies it to its
  stdin and stdout. The socket never leaves the container (no mount, no
  listener, no port), and this works the same with podman machine, whose
  containers run in a VM. agent/apps/agentd/agentd.ml says why this rather
  than a mounted socket or agentd's own stdio.

Code moves in and out as git bundles (A3, decided on 2sb6jz4m): the
client makes them from, and checks them against, its own repository,
with its own credential, so no forge credential reaches abscind or the
sandbox. A sandbox is meant to live as long as a workstream (several
tasks), and code moves at any time, not only at creation.

Import, `PUT /v1/sandboxes/ID/import?branch=B[&start=S]`, the body a
bundle (streamed):

- It fetches the bundle's branches into `refs/remotes/upstream/*` only:
  never the working tree, nor the agent's branches. So it is idempotent,
  safe at any time (during a turn too), and on volumes kept over a
  suspension: the work stays.
- The first import (nothing checked out yet) creates the repository in
  `/workspace` and checks out `S` (default `B`) from `upstream/B`. It needs
  a workspace without files (409, reason `workspace_not_empty`) and a
  complete bundle; one that failed halfway can be retried.
- The answer: `{"created", "head", "upstream": {branch: sha}}`. 400 for
  a bundle git refuses (`bad_bundle`), or a first import of a branch the
  bundle lacks (`no_such_branch`); 409 `not_running`; 413 (`too_large`)
  beyond `--max-import` (2 GiB by default); 408 after an hour, or when
  the upload sends nothing for `--transfer-idle` (see "Transfers" below),
  the connection then closed.
- 409 `transfer_in_progress`: an export or import of this sandbox is
  under way (see "Transfers" below); 504 `sandbox_timeout`: its commands
  in the sandbox did not finish within `--transfer-deadline`.
- Imports never delete an upstream ref (a bundle may hold one branch):
  `DELETE /v1/sandboxes/ID/upstream?branch=X` forgets those of merged or
  closed branches.
- Rebasing onto a new upstream, or starting a branch from it, is the
  agent's (when the client tells it), or the client's for what was
  already exported.

Export (A3), `GET /v1/sandboxes/ID/export`: the work leaves the sandbox
as a git bundle, which the client checks (`git bundle verify` against its
own copy) and pushes with its own credential: no git credential ever
enters the sandbox.

- `ref` (required): the branch to export; `base` (optional): a commit or
  ref the client has, for an incremental bundle `base..ref`. Both are git
  names from a conservative set (no option, no `..`).
- `commitDirty=tracked`: first `git add -u` (the tracked files' changes,
  deletions included; untracked files are left out: `GET …/git` lists
  them, for the client to report) and, if anything is staged, a commit
  with `message` (default "Work in progress"), as the sandbox's user, with
  its identity (`GIT_AUTHOR_*`, `GIT_COMMITTER_*` from the spec's `env`)
  and hooks disabled. Without it, what is not committed is left out, and
  HEAD may be anywhere: in a continuous session, the agent may already be
  on its next task's branch when the previous one is exported.
  `commitDirty=all` (or `1`, as before) uses `git add -A` instead,
  untracked files included: a stray scratch file would be committed. Any
  other value is a 400.
- `message` may hold several lines (git reads it on stdin); no NUL, at
  most 16 KiB. Signing is turned off for that commit.
- The repository is `/workspace`. The answer streams the bundle
  (`application/x-git-bundle`); it is made first, so errors are statuses.
  A 409 carries a `reason`: `turn_in_progress` (relay mode: agentd's
  status; retry later, or `force=1` below), `not_on_ref` (with `commitDirty`, HEAD is not on
  `ref`), `nothing_to_export`, `not_running`, or `transfer_in_progress`
  (see "Transfers" below). 413 `too_large` beyond `--max-export` (2 GiB
  by default); 504 `sandbox_timeout` (see below). 400 for invalid names
  or a git error.
- The turn check is not a lock: a client must not prompt the agent while
  an export runs, or the commit may catch a turn's work half done.
- `force=1` skips the turn check, for a turn that never ends: agentd is
  not asked, so neither `turn_in_progress` nor a 502 for a status it
  cannot read stops the export. Without `commitDirty`, that is safe: only
  what is committed is bundled. With it, `git add` and `git commit` run
  beside an agent that may be writing files or running git itself: the
  commit may hold files half written, and either side may find
  `.git/index.lock` held, so the export's commit (a 500 with git's error) or
  the agent's own git command can fail. Retrying the export is harmless.

Transfers (rypn4hjq), export's and import's:

- What the client paces happens on control's side, with a file in
  `STATE/transfer` (0600; what a crash leaves is removed at startup): an
  import's upload is received there first, an export's bundle copied
  there and streamed from it. The part in the sandbox (git, the copies in
  and out) runs under the sandbox's lock, so a delete, suspend or resume
  waits for it, never for the client: a delete during a slow download
  goes ahead, and the download completes from control's copy; one during
  an upload goes ahead, and the import then answers 404.
- That part has one deadline, `--transfer-deadline` (120 s by default),
  kept by control: past it, the answer is 504 `sandbox_timeout` and the
  lock is released. In the container each command is also killed then;
  so is what it started (a clean filter's command, say), unless that left
  the process group. A timed-out export may leave an `index.lock`, or a
  commit half made, which the client's next export can meet.
- One transfer per sandbox at a time: another gets 409
  `transfer_in_progress`. So a slow upload holds off that sandbox's
  exports (and imports) for as long as it lasts. Control's disk holds at
  most one bundle per sandbox, bounded by `--max-import` or `--max-export`
  (export's counted as it leaves the sandbox).
- A client that stalls does not keep the slot: it is dropped after
  `--transfer-idle` seconds (30 by default), and the slot and control's
  file are freed. The two sides differ. An upload's bound is a true idle
  bound: any bytes received restart it; past it, a 408 (written with the
  same bound) and the connection closed. A download is sent in chunks of
  16 KiB, each to be taken by the connection within the bound: in effect
  a minimum rate, one chunk per `--transfer-idle` seconds (about 550
  bytes/s at 30 s), since the kernel may take a chunk only once it has
  room for most of it. Past it, the connection is closed with no final
  chunk, so the client sees an incomplete response, not a bundle.
- `DELETE …/upstream` runs under the lock and the deadline too.
- `GET …/git` runs without the lock, beside the agent, and takes none of
  git's own (`--no-optional-locks`). Its commands together have the same
  deadline: 504 `sandbox_timeout` past it.

Suspend and resume (`POST …/suspend`, `POST …/resume`, with
`Content-Type: application/json` like any POST, the body empty or `{}`):

- `mode=stop` (the default), for a long break: the container is stopped,
  its volumes and settings kept; memory and processes are freed, and it
  survives restarts of the host and of Podman's VM. Resume starts the
  same container (its image as it was): agentd starts afresh, so the
  host attaches anew (a new channel) and reloads its session
  (`session/load`); background terminals are gone.
- `mode=pause`, for a short hold: `podman pause` freezes it, memory and
  processes kept; resume unfreezes it, nothing reloaded, terminals and
  the attach channel as they were. Open connections may have timed out
  meanwhile. Not across a restart of the host or the VM: it is then
  `exited`, and resume starts it as after a stop.
- Refused with 409 `turn_in_progress` during a turn (relay mode), and with
  502 when agentd cannot say whether there is one, or not within 5 s;
  `force=1` doesn't ask. Pause of a sandbox not running is a 409. Both are
  idempotent: suspending again in the same mode, or resuming a running
  sandbox, answers the record. An attach while suspended is a 409 with
  `reason: "suspended"`. Podman's events `pause` and `died` carry the
  record with `suspended` already set. A resume after a stop leaves the
  record as it was (`exited`, with its `suspended`) until agentd is ready, at
  most 30 s; the `update` event then has it `running`. One that fails stops
  the container again, so it can be retried.
  Stopping a paused sandbox thaws it first.
- No reaper enforces `maxLifetime` yet (`expiresAt` is only recorded);
  whether time spent suspended will count is to be decided with it
  (task `epc0fa69`).

`sandbox/scripts/api_check.sh` checks all of this against real Podman,
with mock sandboxes, relay mode included (`RELAY_IMAGE` names an image
with `agentd relay`, until the pipeline's has it).

`dune test` checks part of it without Podman (who may ask, names, the creation's
command, secrets, the policy, the record, and each podman command of a creation,
deletion, suspension or resumption failing or hanging): the API over HTTP, on a stand-in for
the `podman` program (`sandbox/test/podman_standin.ml`) that keeps names and
states only. It never starts the real one. api_check.sh also compares the two
(`sandbox/scripts/standin_check.sh`, which can be run alone).

## Not yet

- control: local Podman only (no `--connection`).
- The web page: its sandboxes start with empty workspaces, and it has no
  import or export (the API does); it shows one session per sandbox, the
  first one.

- The service's `KillMode=process`, which recent systemd warns may be
  removed: the way out is for each container's conmon to leave control's
  cgroup (`--cgroups=split`, or each container as its own transient unit).

- Finer-grained steps (toolchain, runtime bundle, assembly as separate
  cached builds) and early cutoff (reproducible builds with fixed
  timestamps, so that an identical rebuild stops propagating).
- Resolving the `claude` version (fixed in the Containerfile for now).
- A multi-arch manifest and a registry, if images should move between
  machines.

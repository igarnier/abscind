# agent

The inside-the-sandbox half of abscind (see the top-level README): a
from-scratch OCaml implementation of an ACP coding-agent service. Commands
in this file run from this directory.

- **`agentd`** — an ACP **client**, HTTP/SSE server, event log, approval broker,
  and adapter supervisor.
- **`mock_adapter`** — a deterministic ACP **agent** used for development and
  tests. It exercises permissions, file access, terminals, streaming, and
  cancellation.
- **`claude_adapter`** — an ACP agent that wraps a long-lived `claude`
  process per session, maps its stream-json events to `session/update`, and keeps the
  Claude session alive across turns.
- **Vibe** — not an adapter of ours: Mistral Vibe ships its own ACP server,
  `vibe-acp`, which the image installs (see `sandbox/Containerfile`, stage
  `vibe`); agentd runs it as the adapter (`--adapter vibe
  --adapter-cmd /opt/agent/bin/vibe-acp`) for `"agent": "vibe"` sandboxes.

No ACP package is used. The JSON-RPC 2.0 peer, NDJSON framing, ACP codec, SSE
framing, event log, workspace path checks, terminal manager, and HTTP routing are all
implemented in this repository.

## Status

| Milestone | State |
|---|---|
| 1. JSON-RPC 2.0 + NDJSON peer | done |
| 2. ACP v1 types/codec | done (agreed subset) |
| 3. ACP client + agent roles | done |
| 4. SSE, event log, workspace, HTTP helpers | done |
| 5. Mock adapter + `agentd` end-to-end | done |
| 6. Claude stream-json parser + long-lived adapter | done (tested with a fake `claude`) |
| 7. Live Claude end-to-end, packaging, docs | done: the live check (see "Claude adapter"), the image (`../sandbox`) |

The mock path and the Claude adapter path are both runnable. `dune runtest`
covers the mock end-to-end and the Claude adapter with a fake `claude`, so it
never spends model quota. The Claude path was also checked once against the
real CLI (see "Claude adapter").

## Layout

```text
dune-project
libs/
  jsonrpc/         bidirectional JSON-RPC 2.0 peer over NDJSON
  acp/             ACP v1 types, codec, constructors, capabilities
  acp_client/      ACP client role used by agentd
  acp_agent/       ACP agent role used by the mock and Claude adapters
  sse/             Server-Sent Events framing
  eventlog/        per-session append-only log, seq, replay, subscribers
  workspace/       path checks, fs read/write, terminal execution
  claude_stream/   Claude stream-json parser and mapper
  http_util/       small cohttp-eio router/JSON helpers
apps/
  agentd/          HTTP/SSE supervisor
  mock_adapter/    deterministic ACP agent
  claude_adapter/  ACP agent wrapping a long-lived Claude process
  fake_claude/     deterministic stream-json fixture used by tests
  claude_probe/    approved two-turn stream-json probe (quota-spending)
scripts/
  live_check.sh    live checks against the real claude CLI (quota-spending)
test/
  test_jsonrpc.ml
  test_acp.ml
  test_agentd.ml          end-to-end with the mock adapter
  test_claude_adapter.ml  end-to-end with the fake Claude
```

## Build

Requires OCaml 5.x, Dune, and the libraries in `deps/packages`, at the
versions given there (opam-repository at the commit in
`deps/opam-repository`); the image (`sandbox/Containerfile`) uses the same
files. The simplest way to get them is the repository's own environment:

```sh
../setup.sh                 # once: opam, a switch, the packages, in ../_env
../opam-exec dune build
../opam-exec dune test
```

Any switch with those packages works too (`dune build`, `dune test`). Dune
builds into the repository's `_build` (see `../dune-workspace`), so the
programs are in `../_build/default/agent/apps/`.

## Run the mock end-to-end

```sh
mkdir -p workspace
cp examples/workspace/README.md workspace/README.md
(umask 077; head -c 32 /dev/urandom | base64 > token)
../_build/default/agent/apps/agentd/agentd.exe \
  --adapter-cmd "$PWD/../_build/default/agent/apps/mock_adapter/mock_adapter.exe" \
  --workspace "$PWD/workspace" \
  --token-file token \
  --port 8787
```

The process prints a readiness line:

```text
AGENTD_READY {"port":8787}
```

Every request needs the token (see "Authentication"). For the examples below:

```sh
(umask 077; printf 'authorization: Bearer %s\n' "$(cat token)" > auth-header)
```

`curl -H @auth-header` then sends it, so that the token is on no command
line, which other users of the machine can read (`printf` is the shell's
own: it starts no process).

Create a session:

```sh
curl -sS -X POST http://127.0.0.1:8787/v1/sessions \
  -H @auth-header \
  -H 'content-type: application/json' \
  -d '{"title":"demo"}'
```

Open the event stream in another terminal:

```sh
curl -N -H @auth-header \
  http://127.0.0.1:8787/v1/sessions/<SESSION_ID>/events
```

Send a prompt that exercises file access, a terminal, a tool call, and an
approval:

```sh
curl -sS -X POST http://127.0.0.1:8787/v1/sessions/<SESSION_ID>/turns \
  -H @auth-header \
  -H 'content-type: application/json' \
  -d '{"prompt":"read the README and run the terminal check"}'
```

The SSE stream will contain a `tool_call`, then an `approval_required` event.
Approve it:

```sh
curl -sS -X POST http://127.0.0.1:8787/v1/approvals/<APPROVAL_ID> \
  -H @auth-header \
  -H 'content-type: application/json' \
  -d '{"decision":"allow","optionId":"allow"}'
```

The turn then completes with `turn_completed` and `stopReason: "end_turn"`.
Send `{"prompt":"slow"}` and `POST /v1/sessions/<ID>/cancel` to exercise
cancellation.

## HTTP surface

| Method | Path | Purpose |
|---|---|---|
| `GET` | `/v1/health` | adapter, session and approval counts |
| `POST` | `/v1/sessions` | create a session: `{cwd?, title?}` |
| `GET` | `/v1/sessions` | list sessions |
| `GET` | `/v1/sessions/:id` | session summary |
| `POST` | `/v1/sessions/:id/turns` | `{prompt: string \| ContentBlock[]}` → `202 {turnId, seq}` |
| `GET` | `/v1/sessions/:id/events` | SSE; `?after=seq` or `Last-Event-ID` |
| `POST` | `/v1/sessions/:id/cancel` | send ACP `session/cancel` |
| `DELETE` | `/v1/sessions/:id` | `session/close`, kill adapter |
| `GET` | `/v1/approvals?sessionId=` | pending approvals |
| `POST` | `/v1/approvals/:id` | `{decision:"allow"\|"deny", optionId?}` (see below) |

Events are JSON objects with `seq`, `ts`, `sessionId`, and `type`. ACP updates
use `type: "session_update"` plus `acpType` and the raw `update` object. Agentd
lifecycle events are `session_created`, `turn_started`, `turn_completed`,
`turn_failed`, `cancel_requested`, `approval_required`, `approval_resolved`,
`adapter_exited` (the adapter died; carries `exitStatus`, and is followed by
`session_closed`), and `session_closed`. A `session_closed` with `reason:
"adapter_lost"` means agentd lost its connection to a live adapter (it
stopped reading for 30 s, or closed its output) and stopped it.

Every route requires the bearer token; see "Authentication".

An approval is answered with an `optionId` from the request's options, or
with just a `decision`: `"allow"` picks the request's `allow_once` option (or
`allow_always` if it is the only one), `"deny"` (the default) its
`reject_once` or `reject_always` option. An unknown `optionId` or decision is
a 400, and leaves the approval pending.

## ACP coverage

Implemented on the client side (`agentd`):

- `initialize`, `session/new`, `session/prompt`, `session/cancel`,
  `session/close`
- `session/update` notifications
- `session/request_permission`
- `fs/read_text_file`, `fs/write_text_file`; a read answers at most
  8 MiB less 64 KiB of content as JSON encodes it, so that its line fits
  the 8 MiB our adapters read: more is an invalid-params error (`data`:
  `path`, `limit`) asking for it in parts, with `line` and `limit`
- `terminal/create`, `terminal/output`, `terminal/wait_for_exit`,
  `terminal/kill`, `terminal/release`

Implemented on the agent side (`mock_adapter` and `claude_adapter`):

- `initialize`, `session/new`, `session/prompt`, `session/cancel`,
  `session/close`, `session/delete`, `session/list`
- `session/update` (text, thinking, tool calls, usage)
- `session/request_permission` (Claude's own permission prompts are forwarded
  as such)

Only in `claude_adapter`: `session/load`, `session/resume` (see "Relay
mode"), and one config option, the session's model
(`session/set_config_option`). agentd as a client uses none of them; a host
in relay mode may.

Not implemented: session modes, elicitation, `$/cancel_request` (but for the
MCP bridge's own requests), and the ACP v2 draft.

As a server, `agentd` spawns **one adapter process per ACP session**; it
supports multiple sessions, each with its own adapter process, switch, and
event log. In relay mode there is one adapter, and the host may open several
sessions on it.

## Relay mode

`agentd relay` makes a host outside the sandbox the ACP client (the
interface agreed with coalesce: amendments A1, A2 and A6 of "Coalesce on
Abscind"). agentd starts the adapter (the Claude adapter with
`--no-restart`) and relays (`libs/relay`):

- **A1.** The host's `initialize` is rewritten to declare files and
  terminals, which agentd serves from the workspace; the agent's `fs/*`
  and `terminal/*` requests never reach the host. Everything else passes
  unchanged.
- **A2.** Each message is a frame `{"seq", "msg"}`, numbered per direction:
  agentd's from 1 per channel (one channel per agent process), the host's
  from 1 per epoch. agentd keeps every frame it sends (until an
  `{"ack": n}`) and replays after the host's `after`, which counts only
  with the host's `channel` and within the channel's end. An attach starts
  with `{"hello": {"channel", "lastHostSeq"}}`. agentd acknowledges the
  host's frames the same way, `{"ack": n}` once it has those up to n: when
  64 frames or 256 KiB are unacknowledged, or 1 s after the last of them;
  the host may forget them then. A lower epoch is refused, a
  higher one takes over and restarts the host's numbering, the same one
  reconnects. The agent's requests the host has not answered come again on
  every attach; the host's requests fail only when the agent exits. On a
  connection, after the hello, frames come in strictly ascending seq, each
  once: the replay (those requests merged with what follows `after`), then
  live frames; acks (no seq) among them; the exit frame (no seq) last. A
  host ignores a frame it does not know: later versions may add some.
- **A6.** No listener: agentd listens on a Unix socket inside the
  container (`--socket`, default `/run/agentd/attach.sock`, mode 0600),
  which `agentd attach` connects to stdin and stdout, for the control
  plane's `podman exec`. The first line is
  `{"attach": {"token", "epoch", "after"?, "channel"?}}`; refusals are
  `{"error": {"status", "message"}}`. agentd.ml explains why a socket in
  the container, rather than a mounted one or agentd's own stdio.
- **Session ids** in relayed messages are the agent's own, unchecked:
  in relay mode agentd binds no session (it does in server mode, where an
  adapter may name only the session it opened, `libs/acp_client`). A host
  validates them itself, and must not let one session's agent speak for
  another.
- **Host ids** must be unique across epochs (coalesce prefixes them with
  the epoch, `"7:42"`): an answer to an earlier epoch's request is
  forwarded, and replays hold earlier epochs' answers.
- **The agent's exit** fails what the host waits for and ends the channel
  with `{"exit": {"status": …}}`: `{"exitCode": n}`, or `{"signal": NAME}`
  with the signal's name as a string (`"SIGKILL"`; its number, as a string,
  only for a signal without a name). It answers everything else:
  requests sent after it are dropped.
  agentd keeps the channel up to `--linger` seconds (60) for a host to
  learn it, less once a host connection has taken the exit frame (handed
  on, not necessarily received), then exits with the agent's status: its
  exit code, or 128 + n for a signal, as shells report it, which is what
  the sandbox record's `exitStatus` then shows. Nothing restarts the
  agent.
- **An agent that does not read.** The agent runs in a process group of
  its own. If it takes nothing from its input for `--agent-write-timeout`
  seconds (30) while agentd has a message for it, agentd kills that group
  (the agent and what it started) with SIGKILL, and the channel ends with
  that exit, `{"exit": {"status": {"signal": "SIGKILL"}}}`. A slow reader
  is not cut off: the time counts from its last progress.

- **MCP over ACP** (the RFD "MCP over ACP"; decided on tk4fhsgj). Toward
  the host, agentd speaks exactly the RFD: it advertises
  `mcpCapabilities.acp`, and each MCP message is an `mcp/message` request
  `{serverId, requestId, method, params}` carrying MCP 2026-07-28 (with
  the required `_meta`), answered in the `{result: {result | error}}`
  carrier. For an agent that does not support `acp` servers (Claude Code;
  `vibe-acp` does advertise `mcpCapabilities.acp`, and gets them unchanged),
  each one declared in `session/new`, `session/load` or `session/resume` is
  replaced by a stdio server, `agentd mcp-relay --server ID`, the bridge.
  It speaks the agent's MCP of today and translates: `initialize` is
  answered from `server/discover`, `notifications/initialized` is dropped
  and `ping` answered locally, and each request gets a fresh `requestId`
  and `_meta` (the agent's capabilities and client info from its
  `initialize`). It reaches agentd through a second socket in the container
  (`--mcp-socket`, default `/run/agentd-mcp/mcp.sock`), which accepts only
  serverIds the host declared; agentd sends each message to the host as a
  request of its own (ids `agentd/N`), through the channel like the
  agent's, so it outlives a detach. An agent that supports `acp` gets the
  servers unchanged. Not yet: a server asking for input mid-request
  (`input_required`, refused with an error), and notifications from the
  host's server (progress, list changes).

The Claude adapter reopens sessions with `session/load` and
`session/resume` (decided on 6r3p6np0), both advertised. A session's ACP id
is its Claude session id, so the id alone finds Claude's transcript in
Claude's store (`$CLAUDE_CONFIG_DIR`, or `~/.claude`: the sandbox's
agent-state volume), and nothing else needs keeping. Both register the
session so that the next prompt runs `claude --resume ID`: Claude keeps its
own context, and nothing starts from scratch. `session/load` first replays
the conversation from the transcript as `session/update`s (the user's
messages, the agent's text and thinking, tool calls and their results;
subagents' entries left out), which costs no model tokens;
`session/resume` does not. Reopening a session that is still live (a new
host, the same adapter) keeps its Claude; loading one in the middle of a
turn is refused until the turn ends (the replay would interleave with it).
The cwd must be the session's original one (in a sandbox, always
`/workspace`), since Claude finds sessions by directory: another is
refused with `invalid_params`, its data naming the right one.

The Claude adapter gives Claude exactly the session's MCP servers (stdio,
http, sse) as an `--mcp-config` file (0600, removed with the session) with
`--strict-mcp-config`: none from the workspace's `.mcp.json` or the user's
configuration. Values (env, headers) go to that file only, never to a log
or the command line.

`test/test_relay.ml` covers the relay's rules, `test/test_relay_mode.ml`
agentd relay with the mock adapter (a detach in the middle of a turn, the
agent's exit, an MCP tool called through the bridge),
`test/test_claude_adapter.ml` the adapter's `--mcp-config`, and `sandbox/scripts/api_check.sh` the same through the
control plane and a container.

## Design notes

- **Append before fanout.** `eventlog.append` assigns the per-session `seq`
  before pushing to SSE subscribers, so a reconnecting client can replay with
  `?after=` or `Last-Event-ID`.
- **One active prompt per session.** A second `POST /turns` returns `409`.
- **Approvals cross the boundary.** The adapter's
  `session/request_permission` becomes an `approval_required` event and an HTTP
  record. It waits for an answer however long it takes, unless
  `--approval-timeout SECONDS` is given, in which case an unanswered approval
  is denied (`outcome: "timeout"`). Cancelling a turn cancels its pending
  approvals.
- **One container per session is the security boundary.** agentd and its
  adapter are meant to run in a container dedicated to one session. `fs/*`
  paths and terminal working directories are checked against the workspace
  root (lexically, then by Eio's directory sandbox when the file is opened),
  but that only catches agent mistakes: terminal commands can access anything
  the container allows, and agents such as Claude do their own I/O without
  going through ACP at all.
- **Signals.** On SIGTERM/SIGINT, `agentd` stops its HTTP server, closes its
  sessions (each adapter gets SIGTERM, then SIGKILL after 2s), kills
  terminals, and exits. If `agentd` is killed outright, its adapters notice
  their closed stdin and exit too, killing their Claude processes.

## Authentication

agentd checks every request, before routing:

1. **`Host`** must be one of the `--allowed-host` names (default `127.0.0.1`,
   `localhost`, `::1`; any port, since port mappings and SSH tunnels change
   it). Otherwise 403. This defeats DNS rebinding, where a web page's own
   domain is made to resolve to agentd's address.
2. **`Authorization: Bearer <token>`**, compared in constant time, on every
   route including the event stream. Otherwise 401. The token is the first
   line of `--token-file` (or `$AGENTD_TOKEN_FILE`), at least 16
   characters; agentd warns if other users can read the file. It is never
   logged.
3. **Request bodies must be `application/json`**. Otherwise 415. Browsers
   send `text/plain` and form bodies to other origins without asking first.
4. **No CORS headers**, so browsers neither let other origins read
   responses nor send them preflighted requests (any request with a token
   or a JSON body).

`--host` sets the listen address (default `127.0.0.1`). In a container it
must be `0.0.0.0`; restrict exposure from outside: publish the port on the
host's loopback only (`-p 127.0.0.1:PORT:PORT`), and on a remote machine
reach it through an SSH tunnel rather than publishing it.

At most `--max-connections` connections are open at once (default 32,
event streams included); further ones wait. cohttp-eio's per-connection
logs are silenced.

Access is checked before routing and before any body is read, so a request
without the token costs little. cohttp-eio's server itself, before agentd
sees a request, has no limit on the size of the request line and headers
and no timeouts: a client can make it buffer an endless header, or hold a
connection by trickling bytes. This is harmless while the port is reachable
only through the host's loopback or an SSH tunnel. If agentd is ever exposed
more widely, put a reverse proxy (Caddy, nginx) in front for TLS, header
limits, timeouts and rate limiting.

The token is meant to be generated per sandbox by whatever creates it, and
given to the IDE. It keeps out the agent itself only with
`--agent-user USER` (decided on 1n637zdc): the adapter, the agent,
terminals and MCP bridges then run as `USER`, with its HOME, and cannot
read agentd's token, its `/proc` entries (environment, memory) or reach
its socket. agentd then needs CAP_SETUID and CAP_SETGID to start them.
It never touches the agent's files with its own rights: `fs/*` go
through `agentd fs`, run as `USER` (one process per call), so that a
path in the agent's tree cannot be swapped under it. In a sandbox,
agentd runs as the container's root with only those two capabilities,
and the agent as `agent`, with none. The MCP bridges' socket is in its
own directory (`/run/agentd-mcp`, root's, 0755; the socket 0666): the
agent may connect but not replace it. The attach socket's directory,
`/run/agentd`, is agentd's (0700). Both sockets are there before the agent
starts, and agentd refuses to start if either directory exists and is not
its own user's. Outside a container, `--socket` and `--mcp-socket` name
places agentd's user can write.

With those two capabilities and no CAP_KILL, agentd cannot signal the
agent's processes either (gsjee8gp): its SIGTERMs and SIGKILLs to them
(an adapter at a session's end, an agent that does not read, a terminal
killed or released) go through `agentd signal`, run as `USER` too, and
agentd waits for an adapter's exit before it lets it go. That helper has
two limits. It needs a fork: at the sandbox's pids limit (a fork bomb,
when a kill matters most) it cannot start and nothing is killed, which
agentd logs. And it runs as the agent, whose processes can kill or stop
it: it is a kill for robustness, not a boundary.

**The agent's cgroups** (5czy1k4d). With `--agent-user`, when agentd is
at the root of its cgroup namespace and that cgroup is writable (control
runs sandboxes with `--security-opt unmask=/sys/fs/cgroup`), agentd makes
`/sys/fs/cgroup/agent` at start (root's; never the agent's) and starts
each adapter through `agentd enter-cgroup`. That wrapper, as root, makes
`agent/adapter-N`, bounds what may be made below it (64 cgroups, depth
2), gives the agent's group its directory and `cgroup.procs` only, enters
it, then becomes the agent's user and executes the adapter: every process
the adapter starts is inside from its first instruction, and none can
leave its adapter's cgroup. The adapter gets `ABSCIND_CGROUP` (that
directory), where it may make cgroups of its own (the Claude adapter: one
per session). When the adapter's group is killed, its cgroup is too, which
ends what left the group; once the adapter has ended, agentd kills what is
left and removes the cgroup: those the agent made below it through
`agentd cgroup-clean`, run as the agent (they are its own, and agentd has
no CAP_DAC_OVERRIDE), then the adapter's itself. A cleanup, not a
boundary: what the agent keeps from it (at most 64 empty cgroups per
adapter) is logged and stays until the container goes. Once on, an adapter that cannot enter its
cgroup does not start (`enter-cgroup` exits 125, saying why). Off, logged,
outside a sandbox, with a read-only cgroup, or when `agent/` exists at
start (no earlier run can have left it: a container started again gets a
new cgroup). An adapter's terminals start in its cgroup too, through
`agentd enter-cgroup --existing`: as root, which a move out of agentd's
own cgroup needs, then as the agent. Workspace builds that command with
the agent's user, never a caller. Two consequences: a terminal killed in
the wrapper's few root instructions is refused (EPERM) and killed again,
every 50 ms for up to 1 s; and a failure in the wrapper (the cgroup gone
with its session, say) is a terminal that exits 125, its output a line
starting `agentd enter-cgroup: `, not a failed `terminal/create`. Outside
`agent/`: agentd's own helpers run as the agent (`agentd fs`, `agentd
signal`, `agentd cgroup-clean`).

## Claude adapter

`claude_adapter` spawns one long-lived process per ACP session:

```text
claude -p \
  --input-format stream-json \
  --output-format stream-json \
  --verbose \
  --session-id <uuid> \
  --permission-mode acceptEdits \
  --permission-prompt-tool stdio
```

It writes user messages as JSON lines to stdin and maps `assistant`/`user`/
`result` events from stdout to `session/update` notifications. The child is
kept alive between turns. Cancelling a turn sends Claude an `interrupt`
control request; Claude is killed only if the turn has not ended after a
grace period. If it dies, the next prompt respawns it with `--resume <uuid>`.

With agentd's cgroups on (`ABSCIND_CGROUP`, the adapter's cgroup, which it
is in and may write), each session's Claude runs in a cgroup of its own,
`session-M` below the adapter's, made at its first Claude and kept across
Claude's restarts and model switches. Claude is started through
`claude_adapter enter-cgroup DIR -- claude …`, which moves itself into it
and executes Claude (exit 125 and nothing executed if it cannot), so
everything Claude starts is inside, a tool that left its process group
too. The cgroup is emptied, Claude and all it started, when we kill
Claude (a cancel past the grace, a stalled input) and when Claude crashes
(before the turn's error goes out); closing the session empties it and
removes it, with what was made below it. Not a model switch: the old Claude
is asked to end and, past 5 s, killed alone, and what it started goes on
with the session (a server from an earlier turn, say). A cleanup, not a
boundary: a tool can move itself to another cgroup of the adapter's, and
lives until the adapter's own is killed. Without `ABSCIND_CGROUP`, or if it
is not usable (logged), Claude runs in the adapter's cgroup.

When a tool needs approval under the permission mode, Claude sends a
`can_use_tool` control request (because of `--permission-prompt-tool stdio`,
an undocumented option the Agent SDK uses; without it, Claude refuses such
tools on its own). The adapter forwards it as
`session/request_permission`, so it reaches agentd's approvals and the HTTP
client; the answer goes back to Claude as a `control_response`. The options
are allow once, reject, and, when Claude suggests rules to remember (and does
not forbid it with `suppress_always_allow_rule`), always allow. Choosing it
sends the suggested rules back for the current Claude session only, rather
than into the workspace's `.claude/settings.local.json` as Claude usually
suggests; after Claude restarts, it asks again.

Configuration is through the environment when `agentd` spawns the adapter:

```text
CLAUDE_BIN             default: claude
CLAUDE_PERMISSION_MODE default: acceptEdits
CLAUDE_MODEL           optional
CLAUDE_CONTEXT_WINDOW  default: 200000
CLAUDE_INTERRUPT_GRACE default: 5 (seconds before an interrupted turn is
                       ended by killing Claude)
```

The control messages (`interrupt`, `can_use_tool`) were taken from the
`claude` CLI (2.1.325). Tests exercise them against `fake_claude`; they were
also checked against the real CLI (with `haiku`), with
`scripts/live_check.sh`: a plain turn, a Bash command approved through
agentd, "always allow" (the same command then ran without asking, and
nothing was written to the workspace), a turn cancelled mid-generation
(ended as `cancelled` in about 0.1s, same Claude process), a later turn that
still had the earlier context, and a clean shutdown. Rerun it after changing
the adapter or upgrading the CLI; it spends a little quota.

### Probe result

The approved two-turn probe ran successfully:

```text
TURN1_RESULT ACP-TURN-1-OK
TURN2_RESULT ACP-TURN-2-OK
SESSION_STABLE true
PROCESS_EXIT exited:0
```

So one Claude process does survive between turns and keeps the same session.
The probe driver's stderr reader was switched to `Eio.Fiber.fork_daemon` to
avoid a teardown wait; that is a harness detail, not a Claude failure.

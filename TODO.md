# TODO

Open points, roughly by priority. Decisions taken are marked **Decided**.
The container layer above agentd has its own file, `SANDBOX.md`.

## agentd

### Authentication and listen address

Steps 3 to 6 below are done in agentd (`--token-file`, `--allowed-host`,
`--host`; see `agent/README.md`, "Authentication"). Originally there was no
authentication, every response carried `access-control-allow-origin: *`, and
any web page could drive agentd.

What remains: the agent itself can reach the API. Claude and the terminals run in
the same container, as the same user, so a command such as
`curl -X POST 127.0.0.1:PORT/v1/approvals/ID -d '{"optionId":"always"}'`
lets the agent approve its own permission requests.

Sandboxes run on machines the user controls (their own, or cloud VMs), and
are created by a control plane outside this repository.

**Plan:**

1. **A per-sandbox secret.** The control plane generates a random secret
   (32 bytes) when it creates the sandbox, writes it into the container,
   and gives it to the IDE. It is valid for the sandbox's lifetime;
   deleting the sandbox revokes it. Not single-use: every request and every
   event-stream reconnection presents it. A one-time code exchanged for the
   secret is needed only if the secret must travel through a channel that
   may leak (a URL, logs).
2. **The agent runs as another user.** Otherwise it can read the secret
   whatever the file permissions (the file itself, or agentd's memory and
   environment through `/proc`).
   - Two users in the image: `agentd`, and `agent` for everything the agent
     runs.
   - agentd starts the adapter (hence Claude) and the terminals as `agent`,
     with Eio's `setuid`/`setgid` fork actions. agentd needs the right to
     do so: started as root, or with `CAP_SETUID`/`CAP_SETGID` only.
   - The workspace and Claude's `~/.claude` belong to `agent`. agentd's own
     workspace access (`fs/*` on the agent's behalf) goes through a shared
     group, or through its privileges. To be worked out.
   - Also check what else the `agent` user must not reach: agentd's
     `/proc/PID/*`, its log files, the secret's directory.
3. **The secret is a file**, mode `0400`, owned by `agentd`, given with
   `--token-file PATH`. Not an environment variable or a command-line
   argument (visible to other processes, inherited by children). agentd
   may delete it after reading it.
4. **agentd checks it on every route**: `Authorization: Bearer <secret>`,
   compared in constant time, including the event stream; 401 otherwise.
   The secret never appears in logs or events.
5. **Browser defences**, in case a browser can reach the port: drop
   `access-control-allow-origin: *` (no CORS headers at all); require
   `Content-Type: application/json` on bodies; check `Host` against an
   allowlist (`--allowed-host`, default `127.0.0.1:PORT` and
   `localhost:PORT`) against DNS rebinding.
6. **Listen address**: a `--host` option. Inside a container it must be
   `0.0.0.0` for port mapping to work, so the exposure is controlled
   outside:
   - on the user's machine, publish the port on the host's `127.0.0.1`
     only (`-p 127.0.0.1:PORT:PORT`);
   - on a cloud VM, publish nothing publicly, and reach the port through an
     SSH tunnel. SSH provides encryption and server authentication, so
     agentd needs no TLS.

Step 2 remains, and until it lands the secret does not protect against the
agent. Its agentd side: a `--agent-user` option; drop agentd's supplementary
groups at startup (`setgroups`, since Eio's fork actions have `setuid` and
`setgid` but nothing for supplementary groups, which children would
otherwise inherit, e.g. root's group 0); spawn the adapter and terminals
with `setgid`/`setuid` and the agent's `HOME`; tests need root or a user
namespace. The rest (users, ownership, capabilities) belongs to the sandbox
construction, not yet specified. Step 1 is the control plane's.

Open question: is the IDE client native (editor extension, CLI) or does it
run in a browser? A native client sends the header on the event stream as
well. A browser's `EventSource` cannot send headers, so it would need
short-lived single-use stream tickets (`POST /v1/stream-tickets`, then
`GET .../events?ticket=...`), and agentd would then need deliberate CORS for
the IDE's origin.

### Unauthenticated load

The access checks run before routing and before any body is read, so a
request without the token costs agentd little. Connections are limited
(`--max-connections`, default 32) and cohttp-eio's per-connection logs are
silenced. What remains comes from cohttp-eio's server, before agentd sees
the request:

- no limit on the size of the request line and headers (its connection
  buffer has `max_size:max_int`): a client can make agentd buffer an endless
  header;
- no timeouts: a client sending a byte now and then holds its connection,
  and with the limit, a few such clients block everyone else.

None of this matters while the port is reachable only through the host's
loopback or an SSH tunnel, which the sandbox construction must guarantee.
If agentd is ever exposed more widely, put a reverse proxy (Caddy, nginx)
in front for TLS, header limits, timeouts and rate limiting, rather than
writing our own accept loop with size-capped buffers and read deadlines.

### One session per agentd

**Decided**: agentd serves a single session, created with
`POST /v1/sessions`; a second POST gets 409. This removes the half-done
multi-session support: global terminal IDs shared between sessions,
terminals not released when their session closes, `on_update` trusting the
`sessionId` the adapter sends, adapter-chosen IDs used as table keys.

Open question: what agentd does once its session has ended for good (exit,
so that the container ends, or stay up until stopped). Depends on the next
item.

### Session recovery and resume

Currently:

- Within one adapter process, the Claude adapter restarts a dead or
  cancelled Claude with `--resume <uuid>`, so the conversation goes on.
- If the adapter itself dies, agentd closes the session (`adapter_exited`,
  then `session_closed`). Claude's transcript is still on disk, but the
  mapping from the ACP session ID to Claude's session UUID lived only in the
  dead adapter's memory.
- If agentd (or the container) restarts, the event log is lost: it is in
  memory only.
- ACP's `session/load` (replays history as `session/update`) and
  `session/resume` (restores without replay; `sessionCapabilities.resume`)
  are implemented nowhere: not in `Acp_agent`, `Acp_client`, or the
  adapters.

**Decided**: recovery uses ACP's `session/resume`, not `session/load`.
agentd's event log already holds the history for its clients, so the
agent's replay is not needed.

Proposal, in steps:

1. Claude adapter: use the ACP session ID as Claude's session UUID (both are
   UUIDs), so the ID alone finds the transcript. Implement `session/resume`
   (the first prompt then starts Claude with `--resume`) and advertise
   `sessionCapabilities.resume`.
2. `Acp_agent` and `Acp_client`: `session/resume` support.
3. agentd: when the adapter dies, start a new one and resume the same
   session instead of closing it, with an `adapter_restarted` event and a
   limit on retries.
4. Surviving an agentd or container restart: persist the event log and the
   session's metadata (and keep Claude's `~/.claude` on a volume), and
   accept a session ID to resume in `POST /v1/sessions`. A larger piece of
   work.

### Event log and SSE

The log keeps every event of every session in memory, forever, including
whole tool results (file contents, command output). Each subscription copies
the whole list, and each subscriber has an unbounded queue. Event streams
never end, even after `session_closed`. With one session per container,
the simplest fix is to end streams after `session_closed` and add a size
limit (in bytes) only if memory becomes a concern; clients reconnecting from
beyond the limit would then need a `reset` event and a way to reload state.

### Terminals' own child processes

Killing a terminal sends SIGKILL to its process only. Processes it started
(a dev server's workers, say) survive, and may keep its output pipe open.
Shutdown copes with the pipe (leftover readers are cancelled), but the
processes stay. Fix: start terminals in their own process group and signal
the group.

## MCP servers

How the agent gets its MCP servers is undecided, and nothing is wired:

- The ACP libraries carry them: `Acp_client.new_session ?mcp_servers`,
  `mcp_servers` passed to the agent's `on_new_session`, and
  `Acp.agent_capabilities ?mcp_http ?mcp_sse` to advertise HTTP/SSE support.
- But `POST /v1/sessions` accepts none, so agentd never sends any; both
  adapters ignore what they receive; and the Claude adapter never passes
  `--mcp-config` to `claude`.

Two layers to settle:

1. **Sandbox creation** (outside this repository). Copying the definitions
   over is not enough on its own: a configuration from the user's machine
   names local commands, paths and secrets. Stdio servers run inside the
   container, so their programs and runtimes must be in the image; HTTP
   servers need network access from the container; credentials need a
   secrets mechanism. The definitions likely need translating rather than
   copying as they are.
2. **Delivery to the agent.** Through ACP rather than around it: the list
   reaches `session/new` (and later `session/resume`, which takes it again),
   and the adapter turns it into Claude's configuration. Two sources, not
   exclusive:
   - a file written at sandbox creation and given to agentd at startup
     (e.g. `--mcp-config FILE`): fits "copied at creation time", and keeps
     secrets out of HTTP requests;
   - `mcpServers` in the `POST /v1/sessions` body, for per-session choices
     made by the IDE.

Claude adapter details:

- Translate ACP's format (a list of `{name, command, args, env: [{name,
  value}]}` for stdio, `{type: "http" | "sse", name, url, headers: [{name,
  value}]}` otherwise) into Claude's (`{"mcpServers": {name: {command,
  args, env: {...}}}}`, or `{type, url, headers: {...}}`).
- Pass it with `--mcp-config <file>` (a 0600 temporary file, not a JSON
  string: command lines are visible to every process) and
  `--strict-mcp-config`, so that only these servers are loaded.
- Advertise `mcpCapabilities.http` / `.sse` only for what is supported.
- Never log or record `env` and `headers` values (the ACP spec asks agents
  not to), including in agentd's event log.

Open questions: where the definitions come from (a file provided at
sandbox creation, the IDE per session, or both), and how their secrets
reach the sandbox.

## Testing

- `test_agentd` "SIGTERM" failed once in a full `dune test` run: agentd had
  not stopped after 5s, and had not logged "shutting down". Not reproduced
  since (36 parallel runs of the test, 5 full suites). agentd now logs "stop
  requested" as soon as the signal is seen, so a recurrence will tell
  whether the signal or the server's cancellation was late.

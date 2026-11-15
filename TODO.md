# TODO

Open points, roughly by priority. Decisions taken are marked **Decided**.

## agentd

### Authentication and listen address

There is no authentication, and every response carries
`access-control-allow-origin: *`. JavaScript on any web page the user visits
can create sessions, send prompts, answer approvals and read the event
stream. Dropping CORS is not enough: `read_json` ignores `Content-Type`, so
a `text/plain` POST (no preflight) works too, and there is no `Host` check,
so DNS rebinding works as well.

agentd also listens on `127.0.0.1` only, which a container's port mapping
cannot reach, so a listen-address option is needed, and with it
authentication.

Proposal: a random bearer token, passed in or generated and printed with
`AGENTD_READY`, required on every route; no wildcard CORS; a `--host`
option. Open questions: how the token reaches the IDE, and which address to
listen on.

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

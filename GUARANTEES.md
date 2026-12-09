# What abscind guarantees

abscind runs coding agents you don't trust, in sandboxes, for one tenant.
This page says what a sandboxed agent cannot do, how each claim is checked,
and what is **not** guaranteed. Reference: `sandbox/README.md`.

## Who is trusted

- **Trusted:**
  - the host and its operator;
  - Podman and the kernel;
  - control (the control plane), and anyone holding control's token: the
    tenant's clients (coalesce, scripts, the web page).
  - One token gives full control of every sandbox; per-client tokens are
    future work. It is kept in control's state directory (`token`), and
    there too as a curl header (`token-header`, rewritten at each start),
    both readable by the user control runs as only. `token-header` holds
    the token: what is said of `token` (who may read it, rotating it)
    applies to both, and a rotation rewrites both (the header at control's
    next start, from the token in use). Clients pass the header
    file (`curl -H @FILE`), so that the token is on no command line, which
    other local users can read; abscind's scripts and guide do.
  - The images and what they are built from: the base images, agentd, the egress proxy, the
    adapters, Claude Code and its packages. A compromised build input is
    beyond what abscind can guarantee: the agent's adapter runs in the
    sandbox, and agentd holds the boundary inside it.
- **Not trusted:** the agent, everything it runs in its sandbox, and
  whatever steers it (a prompt injection in a file or a web page it reads).

The guarantees below hold for sandboxes created by the current control
with its defaults (egress injection on), from an image whose interface
matches control's (`abscind.protocol`), with the egress proxy from an image
whose own does (`abscind.proxy-protocol`). Each names its check:
`api_check` is `sandbox/scripts/api_check.sh` (against real Podman),
`proxy tests` are `agent/test/test_egress_proxy.ml`, and `smoke` is
`sandbox/scripts/claude_smoke.sh` (a real Claude).

## What an agent cannot do

**Reach the network, except its sandbox's listed hosts.**

- The sandbox is alone on an internal network: no route out, and no DNS.
  Its only way out is control's egress proxy, which allows only the hosts
  in the sandbox's record (`egressAllow`: its agent's model hosts and its
  spec's `egress.allow`), by name and port.
  - *api_check:* "no route out", "no outside DNS", "an allowed host,
    through the proxy", "refused: other hosts and ports, no or wrong
    credential".
- A name not on the list is refused before it is resolved: it never
  reaches the host's DNS, so lookups can't carry data out.
  - *proxy tests:* "refusals" (a name the test's resolver doesn't know is
    refused with 403, "not allowed", not 502, "no address").
- An allowed name that resolves to a private, loopback or link-local
  address, or to the host's own addresses, is refused: a listed name is no
  way into the host's network.
  - *proxy tests:* "addresses", "address refused"; *api_check:* "the
    proxy's policy denies every address of this machine".
- Each sandbox has its own credential for the proxy, usable for its own
  sandbox only. Each sandbox is also on a network of its own, so sandboxes
  cannot reach each other, and the proxy caps connections per sandbox.
  - *api_check:* "a token is good for its own sandbox only", "sandboxes
    cannot reach each other", "connection limit per sandbox".
- Refusals are reported on the sandbox's record as problems
  (`egress-refused`, one per host and port, capped at 64 hosts with the
  rest counted together), a few seconds after they happen.
  - *api_check:* "refused hosts as problems on the record…", "refused
    hosts on a record: 64 listed, the others counted".

**Hold, or take out, the model credential** (records with `"egress":
"allowlist"`).

- The sandbox holds a placeholder of the credential's shape (Claude:
  `CLAUDE_CODE_OAUTH_TOKEN`; Vibe: `MISTRAL_API_KEY`); the real
  one stays with control (a 0600 file) and its egress proxy, which sets it
  on the model API's requests. The agent cannot read it, take it out of
  the sandbox, or keep it past its sandbox.
  - *api_check:* "injection: a shaped placeholder in the sandbox, the
    credential in the proxy's policy only (0600), the CA, gone with the
    sandbox" (Claude), "vibe: placeholder in the sandbox, credential in
    the policy only, CA via SSL_CERT_FILE, vibe-acp answers over agentd"
    (Vibe); *smoke* with a real Claude and the OAuth token, and with a real
    Vibe and an API key (each requires `allowlist` and checks the
    placeholder).
- The egress proxy, which holds every sandbox's kept credential, runs from
  an image of its own, with nothing of an agent's in it: no git, Python,
  Claude Code, Vibe or agentd.
  - *api_check:* "the proxy's image: its interface, what control runs in
    it, nothing of an agent's".
- The model API sees control's credential only: the sandbox's own
  credential headers and any trailers are dropped, and requests that could
  smuggle another one in (malformed header lines, folded headers, bare CRs,
  control characters) are refused.
  - *proxy tests:* "terminate".
- The credential goes to the host the sandbox connected to, and nowhere
  else: the proxy refuses a request whose target isn't a path, or whose
  `Host` isn't that host, so the model host's front end can't be asked to
  route it, with the credential, to another site.
  - *proxy tests:* "terminate" (a foreign Host, two, none, Connection
    naming Host; absolute, authority and `//` targets).
- The proxy decrypts only the model API hosts, with abscind's own CA. The
  CA is name-constrained to those hosts, and only the sandbox trusts it.
  Other hosts are plain tunnels, never decrypted; a host the proxy
  decrypts for a sandbox is refused on any port but 443, never a tunnel.
  - *api_check:* "abscind's CA: made, its key 0600, name-constrained…";
    `sandbox/test/test_ca.ml`; *proxy tests:* "terminate".
- An `allowlist` record also means the sandbox holds no other real model
  credential (none from control, and no agent's credential variable in
  its secrets or its env, besides the kept one), and that no model API
  host is reachable, on any port, except on 443 through the proxy with
  control's credential.
  - *api_check:* "egress.require: refused with a reason, nothing created"
    (a credential besides the kept one, in secrets or env; a model host on
    another port).
- A client can require this: a spec with `egress: {"require":
  "allowlist"}` is refused (400, with the reason) when the sandbox would
  not get it, before anything is created.
  - *api_check:* "egress.require: refused with a reason, nothing created".

**Hold git credentials.** Code comes in and goes out as git bundles,
through control; the client pushes, with its own credentials.

- *api_check:* "import: upstream refs only…", "export
  (commitDirty=tracked)…".

**Reach agentd's controls.** agentd, which runs the agent's sessions,
runs as root in the sandbox with two capabilities (SETUID and SETGID).
The agent runs as its own user, `agent`, and cannot read agentd's token
or memory, or reach its socket.

- *api_check:* "agentd runs as root, the agent as agent", "as agent: no
  token, no /proc/agentd (environ, mem), no socket".

**Exceed its memory and process limits, or gain privileges.** Memory,
process and (when given) CPU limits come from the spec. The agent's user
has no capabilities, agentd only SETUID and SETGID, and nothing in the
sandbox can gain more (`no-new-privileges`).

The sandbox's own cgroup is writable from inside
(`--security-opt unmask=/sys/fs/cgroup`): its files are root's, and agentd
writes them; the agent's user cannot. Even so, what is written there cannot
lift the limits: Podman sets them on the cgroup that encloses the
sandbox's too, which is outside the sandbox's view.

- *api_check:* "memory limit", "process limit (pids)", "the limits, on the
  enclosing cgroup", "capabilities: none for the agent, SETUID and SETGID
  for agentd; no new privileges", "as agent: the sandbox's cgroup is
  read-only". The CPU limit is passed to Podman but not checked.

**Keep processes running past their adapter.** agentd starts each adapter
in a cgroup of its own, `agent/adapter-N` under the sandbox's, and every
process the adapter starts is inside it from the start. So is every
terminal the adapter asks agentd for: agentd starts it in that cgroup,
before it becomes the agent. Every process the agent runs, through an
adapter or a terminal, is under `agent/`. The agent may make
cgroups below its adapter's (the Claude adapter makes one per session, to
end a killed session's tools), bounded in number and depth, but cannot
leave its adapter's cgroup, reach another adapter's, or change those
bounds. When the adapter ends, everything in its cgroup is killed. A
session's cgroup is a cleanup, not a boundary: a tool can move itself out
of it into another cgroup of its adapter's, and then lives until the
adapter ends. The exceptions are agentd's own helpers, which run as the
agent (for its rights, never agentd's) outside `agent/`: `agentd fs` (a
file read or write), `agentd signal` and `agentd cgroup-clean`. Each is
short-lived, bounded in time, and runs agentd's code, not the agent's.

- *api_check:* "the adapter in its cgroup", "as agent: no way out of the
  adapter's cgroup", "the adapter's cgroup gone with it", "each Claude
  session in a cgroup of its own", "a terminal runs as the agent", "what
  a terminal left (setsid) goes with its adapter's cgroup".

## What is not guaranteed

- **That the agent asks before acting.** Permission requests come from
  the agent's own software (its adapter, in the sandbox, as the agent's
  user): a steered agent can avoid them. For instance, a command it is
  allowed to run can edit `~/.claude/settings.json` to allow everything.
  Permission prompts are a cooperative layer for the client's convenience,
  not containment: whatever the agent runs stays inside the boundaries
  above, and that is the guarantee. Which requests a client approves is
  its policy (`SANDBOX.md`, decision 5).
- **A clean start, unless the volumes go.** The agent's volume (its
  sessions, `~/.claude`) and the workspace survive suspend, recreation,
  and deletion with `keepVolume`. Anything a steered agent plants there
  (settings, hooks, notes) is in place for every later session of that
  sandbox's key. Deleting the sandbox with its volumes (the default) is
  the only reset.
- **That what comes out is safe to display or run.** ACP messages, tool
  output, files, exported commits and their messages, and the host names
  in problems (checked to be host names, but chosen by the agent) all come
  from the untrusted side. Nothing is sanitized for display: a client must
  treat them as untrusted input.
- **Data leaving through allowed hosts.** Anything the agent reads may be
  sent to any host its sandbox may reach, the model API included: the
  model provider sees what the agent sends it, and keeps it under its own
  terms. Keep `egress.allow` short.
- **Spending the model account's quota.** While its sandbox lives, the
  agent can make any request the model API accepts with control's
  credential. Deleting the sandbox stops it at once.
  - Quota and rejected-credential problems are reported on the record
    (`model-quota`, `model-credential-rejected`).
- **The real credential, for `"egress": "hosts"` sandboxes.** Today that
  means a Claude sandbox given only an `ANTHROPIC_API_KEY`, whose
  placeholder is not checked yet, or any sandbox given a model credential
  besides the one control keeps (for Vibe: any `MISTRAL_API_KEY` given as
  a file secret or in `env`). Such a sandbox holds that credential: use
  `egress.require` to refuse it.
- **What the agent writes.** It may change anything in its workspace, its
  commits included. An export is what the client then reviews and pushes:
  review it.
- **Containment beyond Podman.** A kernel or container-runtime escape is
  out of scope. Sandboxes' root file systems are not read-only yet
  (`epc0fa69`).
- **Lifetimes.** `maxLifetime` is recorded (`expiresAt`) but not enforced
  yet (`epc0fa69`). A sandbox lives until deleted.
- **Disk.** The workspace and agent volumes have no size limit and live on
  the host's disk: an agent can fill them, and the host's disk with them.
- **Logs.** A sandbox's log (its adapter's stderr, which the agent writes)
  and the egress proxy's (whose refusal lines the agent provokes) are each
  a file of at most 16 MiB: control runs every container with Podman's
  `k8s-file` log driver and `max-size=16mb`, whatever the host's default.
  Past the size, the oldest lines are lost; a flooding agent loses its own
  sandbox's older lines, not control's log nor other sandboxes'. These
  logs are not in the user's journal: read them with `podman logs`, or
  `GET /v1/sandboxes/ID/logs`. control's own log stays in the journal
  (`journalctl --user -u abscind-control`). A container created before
  this keeps the driver it was created with, unbounded: control names
  each in a warning when it starts, and gives it a `log-unbounded`
  problem until it is recreated (the proxy is replaced when control
  starts). `GET /v1/info` says which driver and size (`logs`).
- **Availability.** An agent can make its own sandbox unresponsive. The
  proxy caps connections per sandbox, and agentd's buffers count against
  the sandbox's memory, but control relays each attach without a
  per-sandbox bound: a flooding agent can load control and, through it,
  slow the other sandboxes. This is not checked.
- **Several tenants.** One token controls everything (see "Who is
  trusted").

# sandbox/image

A prototype of a sandbox: agentd and an adapter in a rootless Podman
container, driven from the host by `run.sh`. `sandbox/pipeline/` builds the
same image incrementally.

Files:

- `Containerfile`: a three-stage build.
  1. `build`: the `ocaml/opam` image; installs the pinned dependencies (one
     layer, reused until the list changes), then compiles agentd and both
     adapters from the repository's sources.
  2. `claude`: runs the official installer for a pinned `claude` version,
     keeping only the binary.
  3. the runtime image: Debian slim, git, ripgrep, python3, the binaries in
     `/opt/agent/bin`, an `agent` user (uid 1000), `/workspace`. The
     entrypoint is agentd listening on `0.0.0.0:8787` with the token from
     `/run/secrets/agentd-token`; the default command picks the Claude
     adapter.
- `containerignore`: the build context is `agent/`, of which only
  `dune-project`, `libs/` and `apps/` are sent.
- `run.sh`: a stand-in for the control plane.
- `state/NAME/token`: each sandbox's token (0600, created by `run.sh`).

## Use

```sh
sandbox/image/run.sh build              # a few minutes the first time
sandbox/image/run.sh start s1 mock      # sandbox "s1" with the mock adapter
sandbox/image/run.sh demo s1            # a session and one prompt; prints events
sandbox/image/run.sh stop s1            # container, secret, volumes, token
```

With Claude (the default adapter), Claude needs credentials, taken from
the environment when starting:

```sh
claude setup-token                     # on the host, once: prints a long-lived
                                       # token for your subscription
CLAUDE_CODE_OAUTH_TOKEN=… sandbox/image/run.sh start s2
sandbox/image/run.sh demo s2
```

or `ANTHROPIC_API_KEY=sk-ant-api…` for a Console API key. Each goes to the
container as a Podman secret, exposed inside as the variable of the same
name. Don't use the tokens in `~/.claude/.credentials.json`: the access
token expires within hours, and sharing the refresh token with containers
can log out the host. A dedicated token can be revoked on its own. Without
credentials, Claude turns fail.

`start` does what the control plane would:

1. generates a 32-byte token, stores it in `state/NAME/token` and as the
   Podman secret `sbx-NAME-token` (through stdin);
2. runs the container `sbx-NAME`:
   - `--init` (a real PID 1 that forwards signals and reaps orphans);
   - `--cap-drop=all`, `--security-opt no-new-privileges`, memory and
     process limits;
   - `-p 127.0.0.1::8787`: a free port on the host's loopback;
   - the token secret mounted at `/run/secrets/agentd-token`, mode 0400,
     owned by uid 1000;
   - volumes `sbx-NAME-workspace` (`/workspace`) and `sbx-NAME-claude`
     (`/home/agent/.claude`);
3. waits for `AGENTD_READY` in the container's logs, then prints the URL
   (`podman port`).

Inspect a running sandbox:

```sh
podman ps --filter label=acp-sandbox
podman logs -f sbx-s1
podman exec -it sbx-s1 bash
podman top sbx-s1 user huser pid args
```

Put code in the workspace (the code-in/branch-out flow of SANDBOX.md is not
there yet):

```sh
podman cp ./some-repo/. sbx-s1:/workspace/
```

## Simplifications

- agentd, the adapter, Claude and terminals all run as `agent`: agentd
  cannot yet start the agent as another user, so the agent can read the
  token.
- Claude's credentials are readable by the agent (it is the agent's own
  credential) and could be sent out by it: give sandboxes dedicated tokens
  you can revoke.
- One architecture: the build's. On the Apple Silicon laptop, the same
  `run.sh build` inside Podman's VM yields an arm64 image.
- No incremental pipeline: plain `podman build` and its layer cache.
- Full network access.

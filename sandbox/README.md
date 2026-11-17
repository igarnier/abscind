# sandbox

An [OCurrent](https://github.com/ocurrent/ocurrent) pipeline that builds
the agent image (`Containerfile`, in this directory) with Podman, incrementally:
each step is cached on its inputs and reruns only when they change. A
prototype of SANDBOX.md's decision 1.

## The image

`Containerfile` has three stages, built with `agent/` as context
(`containerignore` sends only `dune-project`, `libs/` and `apps/`):

1. `build`: the `ocaml/opam` image; installs agentd's dependencies, pinned,
   in their own layer, then compiles agentd and both adapters;
2. `claude`: runs the official installer for a pinned `claude` version and
   keeps only the binary;
3. the runtime image: Debian slim, git, ripgrep, python3, the binaries in
   `/opt/agent/bin`, an `agent` user (uid 1000), `/workspace`. It starts
   agentd on `0.0.0.0:8787`, with its bearer token read from
   `/run/secrets/agentd-token`; the default command picks the Claude
   adapter.

Running it (see SANDBOX.md for the intended flow): mount a Podman secret as
`agentd-token` (`--secret NAME,type=mount,target=agentd-token,mode=0400,uid=1000`),
pass Claude's credential as `CLAUDE_CODE_OAUTH_TOKEN` (from
`claude setup-token`) or `ANTHROPIC_API_KEY` (secrets with `type=env`),
publish the port on loopback only (`-p 127.0.0.1::8787`), and use `--init`.

## The control plane

`control/` is a local program with a web page: start sandboxes from the
image, follow their state, delete them, and talk to each one's agent in a
terminal-like tab.

```sh
export CLAUDE_CODE_OAUTH_TOKEN=…     # or ANTHROPIC_API_KEY; not needed for mock sandboxes
../opam-exec dune exec -- sandbox/control/control.exe
# control: open http://127.0.0.1:8100/?token=…
```

The page:

- **New sandbox** (Claude, or the mock adapter, which needs no model)
  starts a container from `localhost/abscind-agent:latest` (build it with the
  pipeline first), the same way as described above: a fresh agentd token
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

- control listens on 127.0.0.1 only (`--port`, default 8100). The URL it
  prints carries a random token, traded for an `HttpOnly`,
  `SameSite=Strict` cookie that every other request needs, so other web
  pages cannot drive it; requests must also name an allowed `Host`.
- It proxies the page's requests to each sandbox's agentd
  (`/api/sandboxes/NAME/agentd/...`), adding that sandbox's bearer token,
  including the event stream (with `Last-Event-ID`). The browser never sees
  agentd tokens.
- Sandboxes outlive control: they are containers labelled
  `abscind.sandbox`, and their tokens are kept in
  `~/.local/state/abscind/control/` (`--state-dir`; 0700, tokens 0600).
  Restarting control finds them again.

## Setup

The pipeline builds in the repository's OCaml environment, shared with
`agent/` (see `../setup.sh`): opam, its own opam root and a switch, all in
`../_env`, with fixed versions from a fixed opam-repository commit. The
pipeline's own packages are listed in `deps/packages`. OCurrent's web UI
depends on packages that conflict with other common ones (installing it
into an existing switch can remove `dream`, for instance), which is why it
is kept apart from your usual switches.

```sh
../setup.sh                 # once; compiles OCaml, about 800 MB
../opam-exec dune build
```

## Run

```sh
../opam-exec dune exec -- sandbox/bin/pipeline.exe --port 8090
```

then open http://127.0.0.1:8090/ for the pipeline's graph, job logs, and
buttons to rebuild or cancel. OCurrent keeps its state (an SQLite database
and job logs) in `./var`. Options:

- `--repo DIR`: the repository to build (default: the current directory's);
- `--connection NAME` (repeatable): build on these Podman connections
  (`podman system connection list`); `local` is the local Podman, the
  default. With `--connection local --connection server`, the image is
  built on both machines, each for its own architecture.
- `--confirm LEVEL`: ask in the web UI before running jobs at or above
  this level, rather than running everything automatically.

## The graph

```text
repository HEAD ───────────────────────────────┐
  (including agent/deps: opam-repository       │
   commit and package versions)                ├─► podman build ─► podman tag
ocaml/opam tag ── resolve (per machine) ──┐    │    (per machine)   localhost/abscind-agent:latest
debian tag ────── resolve (per machine) ──┴────┘
```

- The repository's HEAD is watched: a new commit rebuilds. Only committed
  work is built.
- The OCaml dependencies are pinned in the repository (`agent/deps/`): the
  opam-repository commit and every package version, shared with the local
  environment. Bumping them is a deliberate commit, which the pipeline sees
  as a new input.
- The base images are moving tags, resolved to `name@sha256:...` digests
  on each machine (each gets its own architecture's variant), re-resolved
  weekly; the build depends on the digests only, so it reruns only if one
  changed. The Containerfile takes them as build arguments (`OPAM_BASE`,
  `DEBIAN_BASE`), with the tags as defaults for building by hand.
- The image ID is the build's result; tagging is a separate output step.

## The plugin

`current_podman/` is a small OCurrent plugin modelled on `current_docker`,
which cannot be used as is: it calls `docker` with `--context`, which
Podman does not have (it has `--connection`), and publishes multi-arch
images with `docker buildx imagetools`, which Podman lacks. It provides
`resolve_image`, `resolve_ref` (a git ref to a commit; unused by the
pipeline since the opam-repository pin moved into the repository),
`build` and `tag`; see `current_podman.mli`.

## Not yet

- control: local Podman only (no `--connection`); empty workspaces (no
  repository copied in, no branch fetched out); one session per sandbox,
  the first one, is what the page shows.

- Finer-grained steps (toolchain, runtime bundle, assembly as separate
  cached builds) and early cutoff (reproducible builds with fixed
  timestamps, so that an identical rebuild stops propagating).
- Resolving the `claude` version (fixed in the Containerfile for now).
- A multi-arch manifest and a registry, if images should move between
  machines.

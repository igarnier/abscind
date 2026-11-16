# sandbox/pipeline

An [OCurrent](https://github.com/ocurrent/ocurrent) pipeline that builds
the agent image (`sandbox/image/Containerfile`) with Podman, incrementally:
each step is cached on its inputs and reruns only when they change. A
prototype of SANDBOX.md's decision 1.

## Setup

OCurrent's web UI depends on packages that conflict with other common ones
(installing it into an existing switch can remove `dream`, for instance),
so it gets its own environment, entirely inside this directory:

```sh
sandbox/pipeline/setup.sh
```

- `_opam-tools/opam`: opam 2.6.1, downloaded and checked against its
  SHA-256 (Linux and macOS, x86-64 and arm64);
- `_opam-root/`: a separate opam root, so `~/.opam` is never touched;
- `_opam/`: a local switch, OCaml 5.3.0 and the packages listed in
  `setup.sh`, all with fixed versions, from opam-repository at a fixed
  commit (`OPAM_REPO_COMMIT`).

The first run takes a while (it compiles OCaml) and about 800 MB. Reruns
only do what is missing; changing a pin in `setup.sh` and rerunning applies
it. Run commands in the switch with `./opam-exec`:

```sh
cd sandbox/pipeline
./opam-exec dune build
```

## Run

```sh
cd sandbox/pipeline
./opam-exec dune exec -- bin/pipeline.exe --port 8090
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
                                               │
ocaml/opam tag ── resolve (per machine) ──┐    ├─► podman build ─► podman tag
debian tag ────── resolve (per machine) ──┼────┘    (per machine)   localhost/acp-agent:latest
opam-repository master ── git ls-remote ──┘
```

- The repository's HEAD is watched: a new commit rebuilds. Only committed
  work is built.
- Moving inputs are resolved to pinned values, and the build depends on the
  pinned values only:
  - the base image tags become `name@sha256:...` digests, resolved on each
    machine (each gets its own architecture's variant);
  - opam-repository's `master` becomes a commit hash.

  They are re-resolved weekly; the build reruns only if a resolution
  changed. The Containerfile takes them as build arguments (`OPAM_BASE`,
  `DEBIAN_BASE`, `OPAM_REPO_COMMIT`), with moving defaults for building by
  hand.
- The image ID is the build's result; tagging is a separate output step.

## The plugin

`current_podman/` is a small OCurrent plugin modelled on `current_docker`,
which cannot be used as is: it calls `docker` with `--context`, which
Podman does not have (it has `--connection`), and publishes multi-arch
images with `docker buildx imagetools`, which Podman lacks. It provides
`resolve_image`, `resolve_ref`, `build` and `tag`; see
`current_podman.mli`.

## Not yet

- Finer-grained steps (toolchain, runtime bundle, assembly as separate
  cached builds) and early cutoff (reproducible builds with fixed
  timestamps, so that an identical rebuild stops propagating).
- Resolving the `claude` version (fixed in the Containerfile for now).
- A multi-arch manifest and a registry, if images should move between
  machines.

# abscind

A runner service for coding agents you don't trust, built from scratch in
OCaml: each agent runs in a Podman sandbox on a machine you control, with
no route out but its listed hosts, no git credentials, and (for Claude and
Vibe) no model credential of its own; clients drive it over ACP through a
control plane's HTTP API. Single-tenant for now. What it guarantees, and what
it doesn't: [GUARANTEES.md](GUARANTEES.md).

```text
agent/              the inside of a sandbox: agentd (HTTP/SSE supervisor and
                    ACP client), the Claude and mock adapters (ACP agents),
                    their libraries and tests. See agent/README.md.
sandbox/            the container image (Containerfile); an OCurrent pipeline
                    that builds it incrementally with Podman, on one or
                    several machines; and control, a local web page to start
                    sandboxes and talk to their agents. See sandbox/README.md.
setup.sh, opam-exec the OCaml environment for both (see below)
TODO.md             where open work is tracked (a task board)
SANDBOX.md          the container layer: user story, settled and open decisions
GUARANTEES.md       what a sandboxed agent cannot do, each claim with its check
```

Each part is its own dune project; `dune-workspace` builds both together.
Their dependencies, with fixed versions from a fixed opam-repository
commit, are in `agent/deps/` and `sandbox/deps/`. `setup.sh` installs them
in a self-contained environment, `_env/` (its own opam binary, opam root
and switch; `~/.opam` is never touched), and `opam-exec` runs commands in
it:

```sh
./setup.sh                  # once; compiles OCaml, about 800 MB
./opam-exec dune build
./opam-exec dune test
```

The image built by `sandbox/` installs the agent's dependencies from the
same `agent/deps/` files, so it and the local environment agree.

## License

abscind is licensed under the Apache License 2.0: see [LICENSE](LICENSE) and
[NOTICE](NOTICE). The images it builds also contain software under its own
licenses, which this repository doesn't include: Claude Code (Anthropic's
terms), Mistral Vibe, and Debian's packages.

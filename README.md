# abscind

An ACP coding-agent service, built from scratch in OCaml: agents run in
containers on machines you control, and an IDE drives them over HTTP.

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

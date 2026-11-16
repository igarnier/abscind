# acp-toy

An ACP coding-agent service, built from scratch in OCaml: agents run in
containers on machines you control, and an IDE drives them over HTTP.

```text
agent/              the inside of a sandbox: agentd (HTTP/SSE supervisor and
                    ACP client), the Claude and mock adapters (ACP agents),
                    their libraries and tests. See agent/README.md.
sandbox/            the container image (Containerfile) and an OCurrent
                    pipeline that builds it incrementally with Podman, on one
                    or several machines. See sandbox/README.md.
TODO.md             open points, mostly agentd's
SANDBOX.md          the container layer: user story, settled and open decisions
```

Each part has its own dune project and its own dependencies: `agent/`
builds with the libraries listed in its README; `sandbox/`
installs OCurrent in a self-contained opam setup (`setup.sh`), kept apart
because its dependencies conflict with other common packages.

# TODO

## Adapters outlive a lost connection

When the adapter's stdin closes (e.g. `agentd` crashed), the JSON-RPC peer
closes, but `main` in `apps/claude_adapter/claude_adapter.ml` only waits for
SIGTERM/SIGINT. The adapter, and any Claude process it started, keep running
as orphans. `mock_adapter` has the same problem: its `main` sleeps forever.

With one container per session this is mostly harmless, since the container
goes away with `agentd`.

Fix: add a way to wait for closure to `Jsonrpc.Peer` (e.g.
`await_closed : t -> unit`, backed by a promise resolved in `close`), expose
it through `Acp_agent`, and have the adapters' `main` stop on whichever comes
first, a signal or the closed connection. Test: close the adapter's stdin and
check that it exits and its Claude is killed.

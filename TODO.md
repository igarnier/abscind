# TODO

Open work is tracked as tasks on the coalesce board, not in this file:
project `abscind` on the local coalesce server (`http://127.0.0.1:7777`).
Run `coalesce task ls --tree --open -p abscind` to see what is left, or open
the server's web page. Settled design is in `SANDBOX.md` and the READMEs;
decisions taken along the way are logged on the tasks.

Agents act on the board as principal `claude-abscind`, with
`COALESCE_CONFIG=.coalesce/agent.toml` (gitignored: it holds the token).

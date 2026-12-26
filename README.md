# supervisor-protocol

MIT. The process supervisor core of the cl-stack coding-agent harness (H8a): one in-image
registry for every child the harness owns (shell jobs, rpc/MCP and language servers, spawned
Lisp images, subagent threads), with owner scopes, caps and LRU eviction, restart policies,
graceful-then-forced tree stops, a replayable state-change event stream, and durable unit
files swept for orphans after a crash. H8b (0.2.0): every unit's stdout / stderr goes to
rotated, size-capped segment files (one record per line, time- and stream-stamped, CRC-checked,
crash-safe) with a per-segment offset index and a per-supervisor total cap, read by line range,
tail and follow across rotations, also after a crash. H8c (0.3.0): `supervisor-protocol/search`, an
incremental BM25 index over those logs (a tokenizer for code and log text, structured hits for
errors, warnings, stack traces, test failures and exits, per-segment index files that go with
their segments), plus `restart-unit` and `close-unit-input`. 0.3.1: a pump read that fills its buffer
mid-line no longer splits the line into two records, so line numbers (and refs) depend on the
bytes a program printed, not on read timing. 0.5.0: channel units for protocol peers (stdio
JSON-RPC, MCP, LSP servers): `(start-unit sup :mcp-server :command argv :stdio :channel)`, then
`(unit-channel-streams unit)` → `(values input output)`, the child's stdout and stdin as UTF-8
character streams for the caller's client (e.g. `rpc-backend-stdio:make-stdio-rpc-transport
:input input :output output`). Only stderr goes to the unit log; the supervisor still owns stop,
tree kill, reap, state, exit codes, the unit file and the sweep. Channel units run once (`:restart
:never`); `send-unit-input`, `close-unit-input` and `restart-unit` on one signal
`channel-unit-error`.

0.6.0:
- `os-process-rss` (bytes) and `os-process-cpu-time` (seconds): both inspectors fill them in their one call (`ps … -o rss= -o time=`, CIM `WorkingSetSize`, `KernelModeTime + UserModeTime`).
- `(unit-resources sup)` → an EQUAL table unit id → `(:cpu-time 2.02d0 :rss 42975232)`, summed over each live process unit's group (Unix) or tree (Windows). Threads and finished units are left out.
- A refused launch (missing program, executor error) closes the unit's sink and deletes its log directory (#8).

0.6.2: process output is decoded with encoding-protocol 0.8.0's incremental UTF-8 decoder (#10). Each maximal subpart of bad bytes becomes one U+FFFD (WHATWG, Python `errors="replace"`), and closing a sink turns a character cut by the last write into one U+FFFD.

0.6.4: `stop-unit`, `stop-units` and `close-scope` return after the logs of the units they stopped are written and closed, `end` record included (#25). `wait-unit` returns at the final state; the log may be closed a moment later.

Brief:
[cl-stack/docs/capabilities/supervisor.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/supervisor.md).

## License

MIT

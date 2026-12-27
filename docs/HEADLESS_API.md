# Headless Session API and Live Queries

`game::headless::HeadlessSession` owns a `Game`, input map, deterministic clock,
and frame counter for headless use. The terminal game can expose the same query
handler over a Unix socket with `--debug-socket`.

## Modes

```bash
# Deterministic JSON-lines session over stdin/stdout
cargo run -p game --features game/debug-tools --bin game -- \
  --headless --map pillars

# JSON-lines session over a Unix socket
cargo run -p game --features game/debug-tools --bin game -- \
  --headless --map pillars --socket /tmp/game.sock

# Normal terminal game with live read/query/input hook
./play-game --map pillars --debug-socket /tmp/live.sock

# Serve a snapshot directory (stdio, or --socket <path>)
./snapshot-tool serve issues/0033/snapshot

# Send one request to a Unix socket server and print its JSON response
./snapshot-tool query /tmp/live.sock '{"id":1,"cmd":"explain_cell","x":27,"y":12}'
```

## Protocol

Newline-delimited JSON requests and responses. Every response echoes `id` and
has `ok: true, result: ...` or `ok: false, error: ...`.

```json
{"id": 1, "cmd": "state"}
{"id": 2, "cmd": "render"}
{"id": 3, "cmd": "step", "ms": 21}
{"id": 4, "cmd": "input_key", "key": "h"}
{"id": 5, "cmd": "rotate", "turns": 1}
{"id": 6, "cmd": "explain_cell", "x": 27, "y": 12}
{"id": 7, "cmd": "screen_explain", "region": [20, 24, 30, 34], "only_visible": true}
{"id": 8, "cmd": "fov_trace"}
{"id": 9, "cmd": "invariants"}
{"id": 10, "cmd": "set_render_toggles", "terrain_forward_pass": true, "tint_portals": false}
{"id": 11, "cmd": "resize", "width": 100, "height": 30}
```

`HeadlessSession` also supports `load_map`, `load_snapshot`, `move_player`,
`set_paused`, and `quit`. `input_key` runs through `InputMap`, the same path as
terminal keyboard events. Rust callers can use the methods directly
(`render_text`, `step_ms`, `explain_value`, `screen_explain_text`,
`fov_trace_report`, etc.).

The live terminal hook (`handle_live_request`) shares the query/explain/trace
and input commands against the terminal-owned game state; it answers at frame
boundaries from the main loop and does not expose mutation/loading commands.

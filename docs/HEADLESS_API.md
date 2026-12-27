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
{"id": 6, "cmd": "explain_cell", "x": 27, "y": 12, "layers": true}
{"id": 7, "cmd": "screen_explain", "region": [20, 24, 30, 34], "only_visible": true}
{"id": 8, "cmd": "fov_trace"}
{"id": 9, "cmd": "invariants"}
{"id": 10, "cmd": "fov_diagnostics"}
{"id": 11, "cmd": "set_render_toggles", "terrain_forward_pass": true, "terrain_tops": false, "tint_portals": false}
{"id": 12, "cmd": "resize", "width": 100, "height": 30}
```

`HeadlessSession` also supports `load_map`, `load_snapshot`, `move_player`,
`set_paused`, and `quit`. `input_key` runs through `InputMap`, the same path as
terminal keyboard events. Rust callers can use the methods directly
(`render_text`, `step_ms`, `explain_value`, `screen_explain_text`,
`fov_trace_report`, etc.).

Debug pass toggles (`terrain_tops`, `terrain_walls`, `supplemental_walls`,
`portal_void_background`, `starfield`, plus the existing terrain/tint/LOS
switches) are intentionally debug-only and may produce incomplete frames when
disabled. `fov_diagnostics` reports each view frame's altitude offset and
blocker columns.

`explain_cell` with `"layers": true` (or `trace_cell`) returns the ordered
terrain/flat render trace for that cell: layer kind/action, source column and
relative square, view frame, z, target mask, drop reason, and glyphs
before/after. Normal rendering does not record trace events. `capture-map` can
create a normal snapshot from a named map:

```bash
./snapshot-tool capture-map pillars --player 5 6 --out /tmp/pillars
./snapshot-tool explain /tmp/pillars 27 12 --layers
```

The live terminal hook (`--debug-socket`) shares the query/explain/trace and
input commands against the terminal-owned game state; it answers at frame
boundaries from the main loop. In addition to the headless commands it accepts
`pause` / `resume` / `set_paused { "paused": true }` and `step { "ms": N }`:

- pausing freezes logical time (wall-clock time is rebased on resume);
- `step { "ms": N }` injects a deterministic realtime delta, ticks realtime
  effects, and renders a frame without advancing gameplay turns;
- `input_key` still routes through the terminal `InputMap` and advances the
  gameplay turn logic.

Lifecycle/loading/toggle commands remain on `--headless` sessions (the live
terminal owns its terminal, map, and clock).

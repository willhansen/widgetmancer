# Headless Session API and Live Queries

`game::headless::HeadlessSession` owns a `Game`, input map, deterministic clock,
and frame counter for headless debugging. Debugging is deliberately separate
from live terminal play: capture a snapshot during play, then inspect/replay it
in a headless process. The terminal game has no live debug control socket.

## Discoverability

```bash
./snapshot-tool --help        # command list + JSON protocol command names
./snapshot-review --help         # interactive issue/golden review help
```

The protocol below is implemented by `game::headless::HeadlessSession` and
exercised through `./snapshot-tool serve` / `query`.

## Modes

```bash
# Deterministic JSON-lines session over stdin/stdout
cargo run -p game --features game/debug-tools --bin game -- \
  --headless --map pillars

# JSON-lines session over a Unix socket
cargo run -p game --features game/debug-tools --bin game -- \
  --headless --map pillars --socket /tmp/game.sock

# Serve a snapshot directory (stdio, or --socket <path>)
./snapshot-tool serve snapshots/0033/snapshot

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

`HeadlessSession` also supports `load_map`, `load_snapshot`,
`load_snapshot_replay`, `capture { dir }`, `replay { events|keys }`,
`move_player`, `set_paused`, `expect_cell`, `script { ops: [...] }`, and `quit`.
`input_key` runs through `InputMap`, the same path as terminal keyboard events.

`load_snapshot_replay` starts the map fresh and replays the snapshot's
`input_history.json` (advancing realtime between event timestamps) to reproduce
a live capture headlessly. `script` runs a list of protocol operations and
stops at the first failure; `expect_cell { x, y, character, fg, bg }` provides
cell assertions for scripts. `capture` writes a normal snapshot directory with
the session's current state and input history. `trace_frame { region }` returns
all `FrameTrace` events for a region (including overlay events: starfield,
floating entities, player arrow, and UI). `fov_probe_cell { x, y }` explains
missing visibility per view frame (radius, blocker on ray, target blocker, or
arc/occlusion).

Debug pass toggles (`terrain_tops`, `terrain_walls`, `supplemental_walls`,
`portal_void_background`, `starfield`, `top_down_view`, `fov_shadows`, plus
the existing terrain/tint/LOS switches) are intentionally debug-only and may
produce incomplete frames when disabled. `top_down_view` flattens the raised
terrain presentation (no altitude shifts or column sides); `fov_shadows=false`
ignores solid-column sight blockers when computing the FOV. In the live game,
`v` toggles top-down view and `o` toggles sight shadows. `fov_diagnostics`
reports each view frame's altitude offset and blocker columns.

`explain_cell` with `"layers": true` (or `trace_cell`) returns the ordered
terrain/flat render trace for that cell: layer kind/action, source column and
relative square, view frame, z, target mask, drop reason, and glyphs
before/after. Normal rendering does not record trace events. `capture-map` can
create a normal snapshot from a named map:

```bash
./snapshot-tool capture-map pillars --player 5 6 --out /tmp/pillars
./snapshot-tool explain /tmp/pillars 27 12 --layers
```

The live terminal game does not expose a debug control socket. Start a headless
session from a map or snapshot instead; use `capture-map` or the in-game capture
(Ctrl-P) to get a snapshot from live play, then load/replay it here.

## Cross-revision comparisons

`scripts/render-at-rev.sh` builds/caches a worktree for a git revision and runs
`snapshot_tool` there:

```bash
scripts/render-at-rev.sh <rev> render snapshots/0033/snapshot
```

`scripts/diff-revs.sh` renders the same snapshot at two revisions and reports a
structured JSON cell diff. Pass `--layers` to additionally diff `explain
--layers` for each changed cell:

```bash
scripts/diff-revs.sh <revA> <revB> snapshots/0033/snapshot
scripts/diff-revs.sh --layers <revA> <revB> snapshots/0033/snapshot
```

For a single revision, `snapshot_tool render-diff-json <dir> [ref]` and
`snapshot_tool diff-files-json <a> <b>` provide the same structured diff
(`changed_count`, char/fg/bg counts, changed cells with screen-square coords).

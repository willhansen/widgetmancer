# Widgetmancer

A roguelike in rust featuring portals.

Run with `./play-game` (or `cargo run --release` inside `nix develop`)

Run tests with `./run-tests` (or `cargo nextest run` inside `nix develop`)

The Nix dev shell (`flake.nix`) pins Rust `nightly-2026-09-22`, matching
`rust-toolchain.toml` for rustup users, and `Cargo.lock` is committed. The repo
wrappers re-enter `nix develop` automatically when invoked outside it and keep
Cargo's registry under `target/cargo-home` so different shells/HOME directories
share one toolchain and Cargo fingerprint cache.

## Gameplay

https://github.com/willhansen/rust_roguelike/assets/2918280/4b05359b-7560-4e56-97ae-ad4b993ee7ce

https://github.com/willhansen/rust_roguelike/assets/2918280/8e103e14-6331-4321-ba14-a2c3e64b4405

View toggles: `v` switches between the oblique view and a flat top-down view
with no column sides; `o` toggles FOV shadows (whether solid columns block
sight).

## Debug snapshots

Press `^p` while playing to file a bug from a live session. The game pauses,
writes the current game state, rendered screen, and input history into a new
sequentially numbered issue directory (`snapshots/0001/snapshot/`, `0002/`, ...),
opens `$VISUAL`/`$EDITOR` (falling back to `vi`) on that issue's `notes.md` for
a description, and resumes when the editor exits. This is meant for capturing
transient rendering bugs from a live session. `notes.md` holds only the plain
human description; map/capture metadata stays in the snapshot files and flagged
regions live in `snapshot/review.json` (legacy `flags.json` is read-only).

Load a snapshot back and keep playing with
`cargo run --release -- --load snapshots/0001/snapshot` (or `--load <dir>`). The
persistent world state (player, pieces, blocks, portals, floating entities,
turn/world clock) is restored, so the session continues where it left off.
Transient visuals that are not serialized (in-flight animations, selectors)
reset. Snapshots can be combined with `--map` only when not loading.

The repo-root `snapshot/` directory is a gitignored local scratch dump for
`snapshot_tool` and manual dumps; it is not a tracked golden reference.
`^p` files captures under `snapshots/NNNN/`; all snapshots live in that flat
numbered directory, with human-approved copies archived under
`snapshots/NNNN/snapshot/approved/`.

### `snapshot-tool` (headless debug)

Always run it through the repo-root wrapper, which rebuilds from source so the
binary can't be stale:

    ./snapshot-tool --help
    ./snapshot-tool <render|diff|bless|approve|approvals|review-golden|cells|heights|fov-trace|fov-trace-json|explain|screen-explain|explain-diff|invariants|visibility-pairs|render-at|render-diff-json|diff-files-json|trace-frame|simulate|verify-issues|serve|query|capture-map|minimize> <dir> [args]

Run `./snapshot-tool --help` for the current command and headless-protocol list.
Notable modes: `diff` reports a char/fg/bg category split (fg/bg-only is usually
time-dependent starfield); `explain X Y [--char-col]` says how a cell was
resolved; `screen-explain [--region x0 y0 x1 y1] [--only-visible]` prints the
same resolution for every screen square, one TSV line each, so an artifact can
be correlated with the model in a single pass; `explain-diff <dir> <ref>`
explains each changed cell in the current render; `render [--no-terrain-pass]
[--no-portal-tint] [--no-portal-los]` renders with an individual pass disabled,
so a suspected pass can be isolated; `render-at <dir> [--player X Y] [--rotate N]`
renders a capture with the player moved (e.g. one step from where it was filed);
`simulate <dir> --keys <chars> [--render-each]` steps a capture forward; and
`verify-issues` checks that every snapshot with a `screen.pre-fix.txt` matches
its human-approved `screen.txt` and still differs from `screen.pre-fix.txt` (a
fixture that matches both proves nothing). The regular workspace test suite runs this check
automatically via `crates/game/tests/solved_goldens.rs`; run the CLI command
directly when you want the per-fixture report.

For **headless game state control and inspection**, use `serve`/`query` or the
`--headless` binary: the JSON-line protocol covers `state`, `render`, `step`,
`input_key`, `move_player`, `explain_cell`/`trace_cell`, `screen_explain`,
`fov_probe_cell`, `fov_diagnostics`, `invariants`, `set_render_toggles`,
`expect_cell`, `script`, `capture`, replay, and more. See
[`docs/HEADLESS_API.md`](docs/HEADLESS_API.md), including copy-pasteable
examples and cross-revision diff scripts. Example:

    printf '%s\n' '{"id":1,"cmd":"state"}' \
      '{"id":2,"cmd":"explain_cell","x":31,"y":27,"layers":true}' |
      ./snapshot-tool serve snapshots/0060/snapshot

### `snapshot_review` (review captures, notes, and goldens)

    ./snapshot-review --all
    ./snapshot-review goldens
    ./snapshot-review 59 64

Shows the saved capture or approved golden reference beside a fresh render of
the current working tree (one shared crop), with a classified diff pane when
they visibly differ. Identical current/reference views collapse into one pane;
a committed candidate `screen.txt` pane appears only when it differs from both.
On a wide terminal a resizable sidebar holds the directly editable human
description (`notes.md`/`issue.md`) plus separate peer panes for numbered
regions, the queue, and LLM analysis (`analysis.md`, muted and marked not
human-approved). Drag the sidebar's left frame to adjust its width (the image
keeps at least 40 columns); the focused sidebar pane expands to fill more of the
sidebar and the other three split the remainder, with human notes expanded
first. The tool starts in the notes pane with the cursor at the end of the
description; clicking past the end shows a visual-only new line that becomes a
real newline on the first keystroke (or reuses an existing trailing newline).
Standard basic text-editing chords work in the notes pane too (Ctrl+Backspace/
Ctrl+Delete word deletion, Ctrl+Left/Right word movement, Ctrl+Home/End).
`Tab` cycles notes -> image -> regions -> queue -> llm notes. Focus is reinforced
by pane borders/cursor and dimming of inactive sidebar panes while the image
stays full color. A compact focus-aware hint strip is derived from the keymap
table, and `?` opens the complete grouped key/mouse help list (global, notes
editor, image/regions, regions/queue/LLM panes, mouse, help panel, prompts)
from non-notes panes (in notes focus `?` types literally). Mouse
wheel scrolling works in the scrollable panes, queue pane, and help list; the
diff pane label shows `(+N off-view)` when changed cells are outside the shared
crop.

With no target (or `--all`) it sweeps every snapshot in number order; numeric/path
targets are reviewed in order. `./snapshot-review goldens` is an alias for the
full snapshot queue. `--filter all|review-needed|dirty|approved` limits the
loaded queue; `--fresh` ignores saved state.

Keys and gestures (notation: leading `^` = Ctrl):

- `^s` — save annotations/candidate render and advance (stays on the last
  fixture). Writes notes, `review.json`, and the candidate `screen.txt`. If no
  approval exists yet, or the candidate matches the current approval, it also
  updates archive approval; a changed candidate leaves the previous approved
  reference untouched.
- `^a` — explicitly approve the current candidate render as the official
  snapshot reference after confirming with `y` (`n`/`Esc`/`^c` cancels); commits
  a new archive approval entry while the prior approved copy stays in history.
- `^n` / `^p` — next / previous snapshot globally. Switching away from a
  snapshot with unsaved notes or regions requires choosing `s` save & leave,
  `d` abandon & leave, or `Esc` to stay.
- `Tab` / click — cycle/focus notes, image, regions, queue, and read-only
  LLM-notes panes; drag the sidebar frame to resize. `PageUp`/`PageDown` scroll
  the focused pane/help list; `?` opens the plain help panel outside notes
  editing (in notes focus `?` types text). `Esc` cancels a drag/pan or closes
  help; it does not quit.
- Queue pane focus: `j`/`k`, arrows (including Left/Right), and the mouse wheel
  browse previous/next snapshot directly; clicking a row opens it. Queue rows
  use headed columns (`ID STATUS CHARS REG DIRTY`) with color-coded full status
  words (`approved`/`changed`/`pending`/`invalid`), the number of differing
  character cells in the diff (`?` until hydrated), region count, and dirty
  marker; the current row is highlighted. The regions pane uses headed columns
  (`# X0 Y0 X1 Y1`).
- Image/regions panes: left-click empty space creates a 1×1 numbered region
  (`#N` labels), left-drag creates larger/moves/resizes regions,
  `x`/Delete/Backspace or middle-click removes, `m` toggles overlays, right-drag
  pans; selected regions are tinted/labelled without a frame border; regions
  and LLM panes use `j`/`k`/arrows (`PgUp`/`PgDn` page/scroll). `^z` undoes the current snapshot's last note/region edit, save,
  or approval (typing bursts within about one second coalesce; saves/approvals
  on existing snapshots restore the prior files and draft state; histories are
  per-snapshot, in-memory only, and creating a new snapshot is not undoable).
- `^d` reverts the current snapshot's unsaved note and region edits; `^c` quits
  (dirty quit prompt: `s` save all & quit, `d` discard all & quit, `Esc` stay).
  `^k` creates an in-memory snapshot from the current render, copying the
  current notes and regions for editing; `^t` creates a reviewer self snapshot.
  `^r` toggles the alternate candidate reference when it differs from the
  approved reference.
- `snapshot_review ui-states list|show|verify|bless` manages the named,
  human-reviewed UI state snapshots under `crates/game/tests/ui_states/`.

Region semantics: the default plane is golden/gated. Regions are known-bad
tolerated areas with one stable number sequence (persisted in `review.json`
`max_region_number`); differences inside count as known-bad. Regions are never
auto-deleted or renumbered. Region text notes/links from older metadata are
ignored in the UI (read-compatible).
The sidebar notes pane edits the human description directly; regions, queue, and
LLM analysis are separate panes, and mouse drag motion is coalesced. Input uses
a custom SGR decoder so right-drag motion, wheel events, and modifier bits work
(Termion 2 drops those events).

See [`docs/SNAPSHOT_REVIEW.md`](docs/SNAPSHOT_REVIEW.md) for the CLI,
module layout, screen anatomy, complete key map, and verification, and
[`docs/SNAPSHOT_REVIEW_UI.md`](docs/SNAPSHOT_REVIEW_UI.md) for the UI design
rationale.

The wrapper rebuilds from source (like `./snapshot-tool`); it runs the release
build by default for fast snapshot loading/rendering
(`cargo run --release -p game --features debug-tools --bin snapshot_review --`).
Set `SNAPSHOT_REVIEW_DEBUG=1` to use the faster-to-compile dev profile while
editing the tool itself.

Snapshots are loaded as lightweight metadata first, filtered, and then only the
selected snapshot is rendered before the first frame; remaining views are
hydrated lazily or by background prefetch ordered nearest-first around the
selected snapshot. A zero-sized terminal report falls back to 120×40 until a
valid resize arrives.

## Font debugging

Many glyphs the game draws are not in the configured terminal font, so the
terminal renders them from a fallback. `scripts/glyph-fonts.sh` reports which
font the local stack actually picks for each glyph the game can draw. On Linux
it queries fontconfig *with the configured family*
(`fc-match '<family>:charset=<U+XXXX>'`), so results that differ from that
family are the true fallbacks:

    scripts/glyph-fonts.sh          # all glyphs, grouped by rendering font
    scripts/glyph-fonts.sh ❶ ◾     # just these
    scripts/glyph-fonts.sh --files  # add the font file path
    scripts/glyph-fonts.sh --all U+1F880   # ranked candidates per glyph

The family defaults to `CaskaydiaMono Nerd Font` (the author's terminal);
override with `--family NAME`. Without `fc-match` it falls back to listing a
font that contains each glyph.

See also the `floating_square_debug` tool's `pixels` (true glyph pixels from a
font file) and `which-font` (fonts containing a glyph) modes.

`scripts/collect-fonts.sh` bundles the fonts the game actually needs into the
gitignored `local-fonts/`: it resolves the terminal's ordered fallback chain,
truncates it at the last font that renders a glyph in the vocabulary, copies
those files (order-preserving `NNN-` names, `MANIFEST.tsv`), then runs the
`cover` mode over the copy to flag any glyph with no renderer:

    scripts/collect-fonts.sh                 # game vocabulary -> local-fonts/
    scripts/collect-fonts.sh ► ▲ U+1F880    # also check symbols you may add
    scripts/collect-fonts.sh --chain=full    # whole fc-match -s chain
    scripts/collect-fonts.sh --dry-run


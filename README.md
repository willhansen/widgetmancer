# Widgetmancer

A roguelike in rust featuring portals.

Run with `cargo run --release`

run tests with `cargo nextest run`

## Gameplay

https://github.com/willhansen/rust_roguelike/assets/2918280/4b05359b-7560-4e56-97ae-ad4b993ee7ce

https://github.com/willhansen/rust_roguelike/assets/2918280/8e103e14-6331-4321-ba14-a2c3e64b4405

View toggles: `v` switches between the oblique view and a flat top-down view
with no column sides; `o` toggles FOV shadows (whether solid columns block
sight).

## Debug snapshots

Press `Ctrl-P` while playing to file a bug from a live session. The game pauses,
writes the current game state, rendered screen, and input history into a new
sequentially numbered issue directory (`snapshots/0001/snapshot/`, `0002/`, ...),
opens `$VISUAL`/`$EDITOR` (falling back to `vi`) on that issue's `notes.md` for
a description, and resumes when the editor exits. This is meant for capturing
transient rendering bugs from a live session.

Load a snapshot back and keep playing with
`cargo run --release -- --load snapshots/0001/snapshot` (or `--load <dir>`). The
persistent world state (player, pieces, blocks, portals, floating entities,
turn/world clock) is restored, so the session continues where it left off.
Transient visuals that are not serialized (in-flight animations, selectors)
reset. Snapshots can be combined with `--map` only when not loading.

The repo-root `snapshot/` directory is a gitignored local scratch dump for
`snapshot_tool` and manual dumps; it is not a tracked golden reference.
`Ctrl-P` files captures under `snapshots/` instead, and solved golden fixtures
live under `snapshots/solved/*/snapshot/`.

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
`verify-issues` checks that every `snapshots/solved/*` render matches its blessed
`screen.txt` and still differs from `screen.pre-fix.txt` (a fixture that matches
both proves nothing).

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
On a wide terminal the split human notes (`notes.md`), draft golden-region
annotations (status, bounds, note, link), and LLM analysis (`analysis.md`) are
shown in a scrollable column.

With no target (or `--all`) it sweeps every open issue; numeric/path targets are
reviewed in order, resolving open then solved. `./snapshot-review goldens` opens
solved goldens. The queue overlay (`Ctrl+O`) supports filters, issue jumps, and
resuming the last position; `--fresh` ignores saved state.

Keys:

- `Ctrl+S` — save the note to `notes.md` under a dated header and stay (empty
  notes/no `notes.md` write nothing).
- `Ctrl+N` / `Ctrl+B` — next / previous fixture; unsaved note or region edits
  prompt before being discarded.
- `Ctrl+G` — open golden approval confirmation (solved only). It shows the
  active reference, gated/known-bad/ignored diff breakdown, region counts, and
  optional approval note. `Ctrl+G` confirms approve & next (staying on the last
  fixture); `s` approves & stays; `n` edits the approval note; `Esc` cancels.
  The approval note is preloaded from the latest approval. Approval is transactional
  (archived copy → approval manifest → `screen.txt`) and refreshes the view.
- `Ctrl+R` — toggle the alternate reference (`candidate`/`last-approved`) when
  it differs.
- `Tab` / click — switch focus between image/regions and the note editor.
- Image focus (golden): drag to create a `bad` region; `g`/`b`/`i` mark the
  selected region good/bad/ignore; `x`/Backspace/Delete or right-click removes;
  `[`/`]` cycle selection; `e` edits region note/link; `m` toggles committed
  overlays (live drag previews stay visible).
- `PageUp`/`PageDown` — scroll the issue document.
- `Ctrl+P` / `Ctrl+C` / `Esc` — cancel a modal or quit (guarding unsaved edits).

Region semantics: `good` regions are affirmative annotations whose diffs still
fail verification; `bad` regions are known tolerated defects (differences are
reported as known-bad and do not fail; linked issue optional); `ignore` regions
exclude differences entirely. Overlaps resolve `ignore` > `bad` > `good`. The
title shows reference/approval state, diff breakdown, candidate delta, focus,
region counts, overlay state, and `DIRTY(note/regions)`.

See [`docs/SNAPSHOT_REVIEW.md`](docs/SNAPSHOT_REVIEW.md) for the CLI,
screen anatomy, complete key map, user stories, and sync invariants.

The wrapper rebuilds from source (like `./snapshot-tool`); the underlying
command is `cargo run -p game --features debug-tools --bin snapshot_review --`.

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


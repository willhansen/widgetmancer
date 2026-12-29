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
sequentially numbered issue directory (`issues/0001/snapshot/`, `0002/`, ...),
opens `$VISUAL`/`$EDITOR` (falling back to `vi`) on that issue's `issue.md` for
a description, and resumes when the editor exits. This is meant for capturing
transient rendering bugs from a live session.

Load a snapshot back and keep playing with
`cargo run --release -- --load issues/0001/snapshot` (or `--load <dir>`). The
persistent world state (player, pieces, blocks, portals, floating entities,
turn/world clock) is restored, so the session continues where it left off.
Transient visuals that are not serialized (in-flight animations, selectors)
reset. Snapshots can be combined with `--map` only when not loading.

The repo-root `snapshot/` directory is a gitignored local scratch dump for
`snapshot_tool` and manual dumps; it is not a tracked golden reference.
`Ctrl-P` files captures under `issues/` instead, and solved golden fixtures
live under `issues/solved/*/snapshot/`.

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
`verify-issues` checks that every `issues/solved/*` render matches its blessed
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
      ./snapshot-tool serve issues/0060/snapshot

### `issue_review` (see a capture, leave a note)

    ./issue-review --all

Shows a saved capture's before / before-marked / after pictures (one shared crop
that shows as much of the frame as the pane fits) with a note editor; `after` is
a fresh render of the current working tree, and only `before-marked` carries the
magenta region overlay. On a wide terminal the issue's `issue.md` is shown
word-wrapped in a scrollable column on the right. With no issue (or `--all`) it
sweeps every open issue in turn; multiple numeric/path targets are accepted and
numbers may omit leading zeros, resolving open then solved captures. `Ctrl+S`
appends the note to `issue.md` under a dated `## Appended note` header (an empty
note is skipped) and moves on; `Ctrl+G` re-blesses a solved golden's current
render (press twice to confirm); `Ctrl+R` toggles its last-approved reference
pane; `Ctrl+P` cancels; `PageUp`/`PageDown` scroll the document.
`./issue-review goldens` opens solved goldens interactively against the
approved reference: identical current/reference views collapse into one pane,
differing renders add a `diff vs approved` pane, and a committed candidate is
shown only when it differs from both. The image pane supports drag-to-create
regions (`Tab` focuses it), `g`/`b`/`i` mark the selected region
good/bad/ignore, `x` removes it, `m` toggles region overlays, and `Ctrl+G`
approves the current render (with the current regions) as the new archived
golden after confirmation. The title carries reference/diff/candidate/region/
dirty status. Issue text is split into human-authored `issue.md` and
LLM-generated `analysis.md`; both are shown labeled in the document pane.

The wrapper rebuilds from source (like `./snapshot-tool`); the underlying
command is `cargo run -p game --features debug-tools --bin issue_review --`.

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


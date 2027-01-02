# AGENTS.md

## Commit messages are ephemeral — record them in `CHANGELOG.md`

Work in this sandbox is committed to a scratch git repo that dies with the
container and has no remotes. Commit messages therefore never reach the real
repository.

To preserve the narrative, **add a newest-first entry to
[`CHANGELOG.md`](CHANGELOG.md) for every commit you make**, at the top under a
dated heading, using the same subject and body as the commit. Put it in the
same commit as the change so the changelog and the work stay in sync.

## Debugging discipline

Snapshots and `snapshot_tool` exist to answer "why did this happen?". Work in
this order, and don't skip to reading gameplay code:

1. **Data before code.** Start from the failure's own data and check each
   value against its bound. For an `snapshots/` capture, parse `game_state.json`
   (board size, player position, `floor_cells`, terrain, nearby entities) and
   inspect it with `./snapshot-tool cells <dir>`,
   `./snapshot-tool heights <dir>`, or `./snapshot-tool explain <dir> X Y`.
   Don't visually inspect `screen.txt` directly — it is dense ANSI; decode it
   through `snapshot_tool` instead.
2. **Reconnoiter.** `git diff` and `CHANGELOG.md` show what changed
   recently (the tree is often mid-refactor); find which blessed fixtures a
   fix will touch (`snapshot/`, via `./snapshot-tool diff snapshot/`) before
   proposing the fix.
3. **One falsifiable invariant.** Most bugs are a broken promise between
   model and render (e.g. the terrain slab matching the board size). State
   the invariant and the smallest case that violates it; a fix must
   reproduce the failure and make it disappear, or it is a workaround.
4. **Group the reports.** Numbered captures sharing a structure usually share
   one root cause; "can't do X, unclear why" often means model and render
   disagree.

## Tooling: always run `snapshot_tool` through the wrapper

Run it via the repo-root `./snapshot-tool ...` wrapper (which does
`cargo run -p game --features debug-tools --bin snapshot_tool --`). **Don't
invoke `target/**/snapshot_tool` directly**: a binary whose mtime predates a
source edit can silently report wrong diffs (this has happened). The wrapper
rebuilds from source. Only call the binary directly if you have a specific
reason, and first assert it is newer than `crates/game/src`
(`ls -la --time-style=full-iso`).

Use `./snapshot-tool --help` for the command and headless-protocol list. For
headless game-state control/inspection, see **`docs/HEADLESS_API.md`**:
`./snapshot-tool serve <dir>` speaks JSON-lines (`state`, `render`, `step`,
`input_key`, `move_player`, `explain_cell`/`trace_cell`, `screen_explain`,
`fov_probe_cell`, `set_render_toggles`, `script`, `capture`, replay, etc.), and
`./snapshot-tool query <socket> <json>` sends one request to a Unix socket.

## Verify changes

Run the workspace tests before committing:

- `cargo test --workspace --features game/debug-tools`

The workspace tests include `crates/game/tests/solved_goldens.rs`, which runs
the solved-golden fixture check, so `./run-tests` fails on solved render
regressions. For a per-fixture report, run `./snapshot-tool verify-issues`
directly.

### Golden snapshot approvals

Human-reviewed golden views are tracked per fixture. After a human reviews
`<dir>/screen.txt`, record it with:

- `./snapshot-tool approve <dir> --reviewer <name> --note "<what was checked>"`

This archives the approved bytes under `<dir>/approved/screen-<hash>.txt` and
appends an entry to `<dir>/approval.json`. Re-blessing a fixture whose screen
no longer matches its latest approval prints a `CHANGED` warning while keeping
the old approved copy for comparison; run `./snapshot-tool approvals` to see
approved/stale fixtures. `./snapshot-review goldens` pages every snapshot,
showing its saved `screen.txt`, whether the current render matches it, plus its
last human-approved copy when different.
`./snapshot-review --all`/targets is the interactive front end: Ctrl+S
saves/submits a snapshot and archives approval for the current render,
Ctrl+R toggles the alternate reference pane, and the title/document report
approval status. New issue fixtures do not need approval to be blessed;
approval is occasional review, not a gate on every fix. The gitignored root
`snapshot/` directory is a local scratch dump, not a golden reference.

## UI changes (`snapshot_review`)

Before adding or changing visible `snapshot_review` UI (columns, labels,
commands, panes, hints, modes, prompts, or status states), apply the UI change
checklist in
[`docs/SNAPSHOT_REVIEW_UI.md`](docs/SNAPSHOT_REVIEW_UI.md). Also run the periodic
simplification audit there before substantial UI work or when feedback suggests
accumulated clutter, and record design decisions/outcomes in its decision log.
Keep stable design intent there; exact behavior, key bindings, and layout
thresholds belong in [`docs/SNAPSHOT_REVIEW.md`](docs/SNAPSHOT_REVIEW.md), the
keymap table, and tests.

## Regression tests: match the rule to the change

The goal is meaningful evidence at the layer where the bug lives, not a
universal "must fail pre-fix" gate.

- **Bug fixes with an existing contract:** add a regression test that fails on
  the pre-fix code for the bug's own assertion, and passes with the fix. Record
  the failing command/evidence in the commit body. Do not count a compile
  error, missing helper, setup panic, or unrelated assertion as proof of
  coverage. Stash only the fix hunk while keeping the test/harness runnable if
  practical, and restore it afterwards.
- **Refactors:** behavior tests should be green-to-green (pass before and after
  the change). Add component tests for the extracted pieces and use
  characterization tests to pin behavior before restructuring.
- **New features or intentional behavior/UX changes:** add acceptance,
  invariant, PTY, or semantic screen-state tests expressing the new contract.
  Pre-fix failure is not required; where practical, prove the test can fail by
  temporarily disabling the relevant implementation or mutating the branch.
- **Performance changes:** prefer deterministic structural assertions (redraw
  counts, event coalescing, cache reuse) over wall-clock thresholds in routine
  CI.

Test the user-visible contract when the risk is in the loop or render path:
call through the same event -> effect -> draw path the user runs (or a focused
PTY test for terminal-protocol/resize behavior), not just an intermediate
handler return value. For bugs captured under `snapshots/`, still prefer the
two-sided fixture check (`./snapshot-tool verify-issues`): the render must
match the blessed `screen.txt` and differ from `screen.pre-fix.txt`.

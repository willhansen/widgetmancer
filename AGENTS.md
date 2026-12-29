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

Run the workspace tests and solved-golden fixture check before committing:

- `cargo test --workspace --features game/debug-tools`
- `./snapshot-tool verify-issues`

### Golden snapshot approvals

Human-reviewed golden views are tracked per fixture. After a human reviews
`<dir>/screen.txt`, record it with:

- `./snapshot-tool approve <dir> --reviewer <name> --note "<what was checked>"`

This archives the approved bytes under `<dir>/approved/screen-<hash>.txt` and
appends an entry to `<dir>/approval.json`. Re-blessing a fixture whose screen
no longer matches its latest approval prints a `CHANGED` warning while keeping
the old approved copy for comparison; run `./snapshot-tool approvals` to see
approved/stale fixtures. `./snapshot-review goldens` pages every solved golden
(numbered and descriptively named), showing its saved `screen.txt` (cropped to
its visible bounds), whether the current render matches it (and the current
render when it differs), plus its last human-approved copy when different.
`./snapshot-review --all`/targets is the interactive front end: Ctrl+G re-blesses
a solved golden's current render (double-press confirmation), Ctrl+R toggles
the last-approved reference pane, and the title/document report open/solved
and approval status. New issue fixtures do not need approval to be blessed;
approval is occasional review, not a gate on every fix. The gitignored root
`snapshot/` directory is a local scratch dump, not a golden reference.

## Regression tests must fail on the pre-fix revision

A test that passes before the fix proves nothing. For every regression test,
verify it **fails against the parent revision**: stash the tracked fix files
while keeping the test in place
(`git stash push -- <fix files>`, run the test, see it fail, then
`git stash pop`). If the fix and test share a file, or the fix adds untracked
files (e.g. a new map), temporarily revert only the fix hunk or move the new
files aside, then restore them. Say in the commit body that the test was shown
to fail pre-fix. For a bug captured under `snapshots/`, prefer the two-sided
fixture check (`./snapshot-tool verify-issues`): the render must match the
blessed `screen.txt` and differ from `screen.pre-fix.txt`.


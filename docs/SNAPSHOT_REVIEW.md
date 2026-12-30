# `snapshot_review` — workflow, state model, UI, and behavior

`snapshot_review` (`crates/game/src/bin/snapshot_review/`, wrapper
`./snapshot-review`) is the terminal reviewer for snapshot captures and solved
goldens. It renders the current working tree beside the saved reference, shows
a classified diff, edits snapshot notes and regions, and submits/approves
fixtures.

This document describes current behavior. Narrative history of individual
changes lives in `CHANGELOG.md`.

## 1. CLI and queues

```
snapshot_review [<NNNN|path>...] [--all] [--fresh] [--snapshots-dir DIR]
snapshot_review goldens [--fresh] [--snapshots-dir DIR]
snapshot_review --help
```

- No target / `--all`: every open capture under `snapshots/` in sorted order.
- Explicit numeric/path targets: reviewed in order. Numbers zero-pad to four
  digits and resolve open first, then `snapshots/solved/`.
- `goldens`: every solved golden under `snapshots/solved/`.
- `--fresh`: ignore saved queue position and reviewed markers.
- `--snapshots-dir DIR` (legacy alias `--issues-dir`): alternate fixture root.
- A snapshot id present in **both** `snapshots/<id>` and
  `snapshots/solved/<id>` is a hard error listing both paths. Discovery,
  numeric resolution, and `goldens` refuse to load either until fixed manually.

`goldens` starts in image focus; open mode starts in the snapshot-note editor
unless the first target is a solved fixture (then image focus). A solved fixture
opened through a numeric target still has region/approval capabilities.

## 2. Fixtures, references, and approval

Each fixture is a directory containing `snapshot/`:

| Path | Role |
|---|---|
| `snapshot/game_state.json` | Required marker for game captures |
| `snapshot/input_history.json` | Optional replay history copied by new snapshots |
| `snapshot/screen.txt` | Open capture, solved candidate, or approved render |
| `snapshot/review.json` | Unified snapshot metadata: `kind`, `approved`, `max_region_number`, `regions` |
| `snapshot/approval.json` | Archive approval manifest history |
| `snapshot/approved/screen-<hash>.txt` | Archived approved copy |
| `notes.md` (or legacy `issue.md`) | Freeform snapshot notes |
| `analysis.md` | Read-only LLM text, clearly marked not human-approved |
| `flags.json` | Legacy in-game capture flags, read-only and migrated to bad regions |

A self-snapshot has `review.json.kind == "self_snapshot"` and needs only
`screen.txt`; it has no reconstructed `after` comparison.

### 2.1 References

- **Primary reference**
  - open: saved capture (`capture`)
  - solved with valid archive: `approved`
  - solved without valid archive: `unapproved candidate`
- **Alternate reference** (`Ctrl+R`, only toggles when it differs)
  - open with prior archive: `last-approved`
  - solved with archive: `candidate` when it differs from approved

Comparison is visible-glyph equality: character + fg/bg. `bg_transparent` is
ignored because parsed screen text cannot carry it.

### 2.2 Approval state and archive integrity

`approval.json` latest entry yields one of:

| State | Meaning |
|---|---|
| `unapproved` | no approval entry |
| `approved by <reviewer>` | candidate hash equals manifest hash and archive validates |
| `CHANGED since <reviewer>` | candidate hash differs from manifest |
| `INVALID archive (<reviewer>)` | archive missing, unreadable, wrong dimensions, wrong hash/filename, or `saved_copy` escapes the snapshot directory |

Archive load validates the archived text hash against `screen_hash` and checks
`saved_copy` stays inside the snapshot directory and matches
`approved/screen-<hash>.txt`. Invalid archives never masquerade as approved.

### 2.3 Regions

The default plane is golden/gated. Regions are inclusive screen-square bounds
`[x0, y0, x1, y1]`:

- **bad** (`status: "bad"`, stable positive `number`): known-bad/tolerated
  area. Differences inside are counted as known-bad instead of gated. Optional
  freeform `note` and `linked_snapshot` metadata are editable with `e`.
- **good overlay** (`status: "good"`, unnumbered): a mask/cutout layered above
  bad regions. Effective bad = union(bad) − union(good). Right-drag creates a
  cutout over bad area; fully masked bad regions and redundant cutouts are
  removed by normalization.
- Legacy `ignore` entries normalize to `bad` on load. New approvals accept only
  `bad`/`good`, require positive numbers for bad regions, ordered non-negative
  bounds (`x0 <= x1`, `y0 <= y1`, `x0,y0 >= 0`).
- Region numbers never renumber or get reused within a fixture; the highest
  number ever used is persisted in `review.json` (`max_region_number`) as well
  as approval history, so deleting a region and restarting still reserves its
  number.

`review.json` stores `{ "kind": "game"|"self_snapshot", "approved": bool,
"max_region_number": u32, "regions": [...] }`. On load, approval regions take
precedence over `review.json` regions, which take precedence over legacy
`flags.json`.

### 2.4 Approved flag vs archive approval

Both concepts still exist as derived state, but there is **one action**:
`Ctrl+S` save/submit. `Ctrl+G` is not used.

- **Approved flag** (`a` in image focus; `flag:true/false` in title;
  `Approved flag:` in document): lifecycle/submission flag. New/in-memory
  snapshots default to false and auto-approve when empty (no regions, no note);
  loaded snapshots inherit explicit `review.json.approved` if present, otherwise
  auto-approve empty open snapshots (solved snapshots default true).
- **Archive approval** (`archive=` in title; `Archive approval:` in document):
  writes the archival approved copy and `approval.json` entry for the displayed
  current render + regions. `Ctrl+S` commits archive approval whenever an
  approved game snapshot is saved (in-memory or existing); self-snapshots have
  no archive. Legacy manifest `note` metadata remains load-compatible/read-only.
  `Ctrl+S` writes/moves approved snapshots to `snapshots/solved/` and
  non-approved snapshots under `snapshots/`.

### 2.5 On-disk write safety

- Fixture writes are owned by `store.rs`: temp + sync + rename for files,
  parent-directory sync, and atomic directory staging/moves where supported.
- `Ctrl+S` holds `snapshots/.snapshot_review.lock` (PID + Linux process start
  token; dead/recycled PIDs and aged corrupt locks are stale; live holders
  block). This is the only write lock.
- In-memory snapshots are staged in `.tmp-*`, approved inside the staging dir,
  then committed with one rename.
- Existing-snapshot saves preflight move destinations and roll back note,
  `review.json`, and directory move if approval fails.
- Notes append under `## Appended note (YYYY-MM-DD)`; empty/missing notes are
  skipped without clearing the editor.
- Queue position/reviewed marks live under `$XDG_STATE_HOME` (or
  `~/.local/state`) at `snapshot_review/<hash>.json`, written atomically.
  Save-state failures are reported as warnings during navigation; the final
  exit advance is best-effort.

## 3. Navigation, drafts, undo, and quitting

- Queue order and drafts are in memory. `Ctrl+N`/`Ctrl+B` preserve each
  snapshot's note draft, selected region, document scroll, overlay state, and
  alternate-reference state.
- Regions and notes remain **dirty** until saved (`Ctrl+S`), approved, or
  discarded (`Ctrl+D` clears current draft). Title and queue show
  `DIRTY(note,regions)`.
- Undo (`u`, image focus) covers region geometry (create/delete/move/resize) and
  metadata edits. Selection clicks and zero-movement drags do not create undo
  entries. Undo stacks clear on save, approval, and discard; they are capped at
  32 entries.
- `Ctrl+N` on the last fixture exits when clean. If there are dirty visible or
  hidden sessions, it opens the quit prompt instead of exiting.
- Quit (`Ctrl+P`, `Ctrl+C`, `Esc`) with any dirty session opens a prompt:
  - `s`: save **all** dirty snapshots, then quit (outcomes appear in the exit
    summary)
  - `d`: discard all drafts and quit
  - `Esc` / quit keys: stay
- `Ctrl+D` clears only the current snapshot's in-memory draft.

## 4. Screen anatomy

```
row 0   Snapshot NNNN (pos/total) [status, dirty, focus, flag, ref, delta,
                                  diff counts, archive, regions, overlay]
row 1   pane labels (ellipsized when narrow)
row 2.. image panes (reference / candidate / current / diff)  | context pane
...     ----------------------------------------------------------+ (wide terminals)
        snapshot note editor (focus border + real cursor)
row -2  notification / selected-region detail / warnings / legend
row -1  context-sensitive controls (fits terminal width)
```

- Panes share one crop sized to the pane, centered on regions and clamped to
  the frame; layout picks side-by-side vs stacked by visible frame area.
- Identical reference/current collapse to one `<ref> = current` pane (plus a
  candidate pane when the committed candidate also differs). Otherwise show
  reference, optional candidate, current, and a diff pane. The candidate pane
  appears only when the active reference is `approved` for a solved fixture
  whose candidate differs from both approved and current.
- Overlay tints are precomputed once per crop/frame and shared by panes.
  Bad regions are red, good cutouts green, selected yellow with outline, drag
  preview cyan. Labels are `N:B` for bad regions and `N:B` for drag previews.
- The right-hand context pane is titled `snapshot context` and shows status,
  approved flag, archive approval, reference, warnings, notes, regions (bad +
  good overlays), and LLM analysis. It wraps and scrolls with `PgUp`/`PgDn`.
- Title segments are prioritized and omitted to fit the terminal width, so
  dirty/focus/flag/reference/delta remain visible on narrow terminals rather
  than being cut off at the right.
- The controls row is context-sensitive (image vs note focus, solved vs open)
  and fits the terminal width; it does not advertise image-only keys in editor
  focus.

## 5. Interaction model

### 5.1 Global keys

| Key | Action |
|---|---|
| `Ctrl+S` | single save/submit action (`review.json`, note, move, archive approval) |
| `Ctrl+N` / `Ctrl+B` | next / previous snapshot (last dirty prompts) |
| `Ctrl+O` | queue overlay (filter, jump) |
| `Ctrl+P` / `Ctrl+C` / `Esc` | quit (dirty prompt) |
| `Ctrl+D` | clear current draft |
| `Tab` | toggle image / note-editor focus |
| `PgUp` / `PgDn` | scroll context pane |
| `Ctrl+K` / `Ctrl+T` | create in-memory game snapshot / self-snapshot (global) |
| `Ctrl+R` | toggle alternate reference when available |

### 5.2 Image focus

| Key / gesture | Action |
|---|---|
| left-drag empty area | create numbered bad region |
| left-drag region interior | move selected region (1×1 cells move too) |
| left-drag region border | resize selected region |
| right-drag | create good overlay mask over bad area |
| middle-click | remove region/cutout under pointer |
| `x` / `Backspace` / `Delete` | remove selected region/cutout |
| `[` / `]` | cycle regions (labels good overlays separately) |
| `e` | edit bad-region note/link (`Tab` switches field, `Ctrl+S` applies) |
| `u` | undo region geometry/metadata |
| `a` | toggle approved flag |
| `m` | toggle overlays |

Dragged bounds clamp to the frame. Region metadata edits and geometry edits are
undoable; selection clicks are not.

### 5.3 Note editor focus

Printable keys edit the snapshot note; arrows/Home/End move through soft-wrapped
visual rows (clicking the editor positions the cursor). Typing `a` edits text,
not the approved flag.

### 5.4 Modals

- Region edit modal (`e`): header shows region number/status/bounds/reason;
  note and linked-issue fields wrap, scroll four visible rows at a time to the
  cursor, and show a real cursor. `Tab` switches field, `Ctrl+S` applies to
  draft, `Esc`/`Ctrl+P`/`Ctrl+C` cancel.
- Queue overlay (`Ctrl+O`): cached entry lines; `f` cycles
  `all → review-needed → dirty → approved`; `/` enters numeric jump search
  (`Enter` jumps, `Esc` exits search and keeps the overlay); `j/k` or arrows
  select; `Enter` opens; `Esc` closes.
- Modals are sized to the terminal and fields wrap. If content exceeds the
  terminal height, form modals keep the header prefix and footer help, dropping
  middle field rows; very small terminals still clip within bounds.

### 5.5 Notifications

- Info/success messages clear on the next non-hold input when no modal/quit
  prompt is active.
- Warnings/errors persist across ordinary keys and mouse holds until replaced,
  navigation, or another notification; drag feedback is not cleared by `Hold`.
- The notification row shows message, else selected-region detail, else
  persistent region warnings, else the legend (when overlays are on). Selection
  detail therefore temporarily hides warnings and the legend.

## 6. Performance model

- Startup loads and headlessly renders views in parallel across available
  cores (up to 8 workers), preserving queue order and reporting the first error
  in queue order.
- Pane painting, overlay tints, and diff-pane classifications are bounded by
  the visible crop and computed once per screen square, not per cell per pane.
- `SnapshotMetrics` (diff breakdown, candidate delta/diff-vs-current, region
  counts) is computed once per frame and shared by title, panes, and modals;
  full-frame comparison still scans the whole frame because counts are global.
  The document wrap is cached by view/width/text; region warnings and
  persisted-note state are cached on the view instead of hitting the filesystem
  every frame.
- Queue entry lines are computed when the overlay opens and reused across
  selection/filter redraws.
- Output is emitted row-major with coalesced SGR changes and cursor moves only
  when the next changed cell is not adjacent.
- The event loop blocks on input; terminal resize is delivered by SIGWINCH over
  a self-pipe instead of polling on a timeout.

## 7. Failure and empty states

- Load errors (missing/unparsable screen, missing state, dimension mismatch,
  bad flags JSON, duplicate ids) abort startup before entering the alternate
  screen with `error: ...`.
- No open snapshots / no solved goldens: error exit.
- Save/approval failures keep drafts/editor intact; existing-snapshot saves roll
  back partial writes/moves. Approval modal stays open on failure.
- Existing snapshots: empty note / missing note file skips note and leaves
  typed text untouched (unless quitting with save-all, which clears whitespace
  drafts after saving). In-memory snapshots write `notes.md` (possibly empty)
  and clear the editor on save.
- Invalid regions are rejected before writing approval data.
- Tiny terminals clip panes/modals within bounds; form modal footers stay
  visible where possible.

## 8. Module layout

- `main.rs`: CLI parsing/unified queue entry, TUI event loop, input/action
  handling, and painting.
- `model.rs`: fixture/reference/approval/session state, region operations,
  document build, cached warnings/note state, and `SnapshotMetrics`.
- `store.rs`: discovery/duplicate checks, fixture loading, archive validation,
  locking, atomic writes, review-state persistence, and the single save/approval
  transaction.
- `render.rs`: pure crop/layout, pane/overlay/diff-pane, and wrapping helpers.
- `ui.rs`: title/queue text, modal geometry/form rendering.
- `keymap.rs`: single key-hint table driving both the contextual controls row
  and `--help` usage text.

## 9. Verification

- Unit tests (`snapshot_review/*`, `review_ui.rs`, `snapshot.rs`): state and
  archive loading, hash/path validation, title/document/controls formatting,
  region masking/normalization/clamping/undo, dirty guards, save-all quit,
  rollback, duplicate detection, lock stale/recycled handling, modal wrapping,
  parallel load ordering, and persisted region-number history.
- PTY tests (`crates/game/tests/snapshot_review_tui.rs`): note typing/save,
  region drag persistence, region metadata/approve-stay, approve & next last
  note preservation, previous navigation.
- Commands:

```
cargo test --workspace --features game/debug-tools
./snapshot-tool verify-issues
```

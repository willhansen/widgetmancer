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
snapshot_review ui-states list|show|verify|bless ...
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

All modes start with focus in the human-notes pane of the sidebar, with the
notes pane expanded first (typing edits the description immediately; `Tab`
cycles notes -> image -> regions -> queue -> llm notes). A solved fixture opened
through a numeric target still has region/approval capabilities.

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
- **Alternate reference** (`^r`, only toggles when it differs)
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
  area. Differences inside are counted as known-bad instead of gated.
- **good** (`status: "good"`, same stable numbering sequence): marks an
  acceptable area. Good regions may be drawn anywhere; they tint green and are
  numbered/visible like bad regions, and mask overlapping bad areas back to
  gated for diff classification. They never delete bad regions or each other.
- Legacy region `note`/`linked_snapshot` metadata remains read-compatible on
  disk but is not shown or editable in the UI; snapshot-note text references
  region numbers instead.
- Legacy `ignore` entries normalize to `bad` on load. New approvals accept only
  `bad`/`good`, require positive numbers for every region, and ordered
  non-negative bounds (`x0 <= x1`, `y0 <= y1`, `x0,y0 >= 0`).
- Region numbers never renumber or get reused within a fixture; the highest
  number ever used is persisted in `review.json` (`max_region_number`) as well
  as approval history, so deleting a region and restarting still reserves its
  number. Good and bad creation share the same next-number counter.

`review.json` stores `{ "kind": "game"|"self_snapshot", "approved": bool,
"max_region_number": u32, "regions": [...] }`. On load, approval regions take
precedence over `review.json` regions, which take precedence over legacy
`flags.json`. Missing numbers are assigned from a single counter, with duplicate
numbers treated as missing.

### 2.4 Approved flag vs archive approval

Both concepts still exist as derived state, but there is **one primary action**:
`^s` saves/submits **and advances** to the next fixture (staying on the
last). `^g` is not used.

- **Approved flag** (`a` in image focus; `flag:true/false` in title):
  lifecycle/submission flag. New/in-memory
  snapshots default to false and auto-approve when empty (no regions, no note);
  loaded snapshots inherit explicit `review.json.approved` if present, otherwise
  auto-approve empty open snapshots (solved snapshots default true).
- **Archive approval** (`archive=...` on queue rows): writes the archival
  approved copy and `approval.json` entry for the displayed current render +
  regions. `^s` commits archive approval whenever an approved game snapshot
  is saved (in-memory or existing); self-snapshots have no archive. Legacy
  manifest `note` metadata remains load-compatible/read-only. `^s`
  writes/moves approved snapshots to `snapshots/solved/` and non-approved
  snapshots under `snapshots/`.
- The save confirmation is rendered immediately and the latest result persists
  in the status row (`last: saved #NNNN: ... -> open/solved/`). The loop draws
  after every input event that changes state.

### 2.5 On-disk write safety

- Fixture writes are owned by `store.rs`: temp + sync + rename for files,
  parent-directory sync, and atomic directory staging/moves where supported.
- `^s` holds `snapshots/.snapshot_review.lock` (PID + Linux process start
  token; dead/recycled PIDs and aged corrupt locks are stale; live holders
  block). This is the only write lock.
- In-memory snapshots are staged in `.tmp-*`, approved inside the staging dir,
  then committed with one rename.
- Existing-snapshot saves preflight move destinations and roll back note,
  `review.json`, and directory move if approval fails.
- The human-written description (`notes.md`, or legacy `issue.md`) is loaded
  directly into the notes pane at startup (trailing newline preserved) with the
  cursor at the end. `^s` rewrites the file with the editor's `trim_end` text
  plus one newline when the editor differs from its loaded baseline; unchanged
  or empty notes are skipped without modifying the file. `^e` opens a
  confirmation prompt to replace the persisted note when the editor has unsaved
  edits, or delete it when the editor is empty or still matches its loaded
  baseline. Replacement/deletion uses the same lock and atomic-write rules; `^d`
  reverts unsaved note and region edits in memory.
- `^x` deletes the current snapshot only after a `y` confirmation (dirty drafts
  are called out and discarded). In-memory snapshots are removed from the queue
  without disk access; on-disk fixtures are renamed to a staging path and
  recursively removed under the save lock, with rollback to the original path
  if removal fails. Paths outside the configured snapshot root are refused.
  Removing the last snapshot exits the review loop.
- Queue position/reviewed marks live under `$XDG_STATE_HOME` (or
  `~/.local/state`) at `snapshot_review/<hash>.json`, written atomically.
  Save-state failures are reported as warnings during navigation; the final
  exit advance is best-effort.

## 3. Navigation, drafts, undo, and quitting

- Queue order and edits are in memory. `^n`/`^p` preserve each snapshot's
  notes buffer, baseline, and virtual-tail cursor flag, selected region, per-pane
  sidebar scroll offsets, overlay state, alternate-reference state, and view
  pan; navigating to a different snapshot starts from its own session state, and
  approval resets the current pan.
- Regions and human notes remain **dirty** until saved (`^s`), approved, or
  reverted (`^d` restores the saved baseline and clears region undo). Title and
  queue show `DIRTY(note,regions)`.
- Undo (`u`, image or regions focus) covers region create/delete/move/resize.
  Selection clicks and zero-movement drags do not create undo entries;
  cancelling a drag with `Esc` restores the original geometry and removes its
  undo entry. Undo stacks clear on save, approval, and discard; they are capped
  at 32 entries.
- `^n` on the last fixture exits when clean. If there are dirty visible or
  hidden sessions, it opens the quit prompt instead of exiting.
- Quit (`^c`, `Esc`) with any dirty session opens a prompt:
  - `s`: save **all** dirty snapshots, then quit (outcomes appear in the exit
    summary)
  - `d`: discard all drafts and quit
  - `Esc` / quit keys: stay
- `^d` reverts the current snapshot's unsaved note and region edits to their
  loaded baseline (in-memory snapshots revert to empty) and never touches
  persisted files. `^e` acts on the persisted `notes.md`/`issue.md` (replace
  with the edited buffer, or delete when the buffer is empty or unchanged) and
  always confirms first. `^x` deletes the current snapshot after confirmation;
  deleting the last fixture exits.

## 4. Screen anatomy

```
row 0   Snapshot NNNN (pos/total) [status, dirty, flag, ref, summary]
row 1   pane labels (ellipsized when narrow)                    | sidebar:
row 2.. image panes (reference / candidate / current / diff)     | human notes (editable, direct editing)
...     --------------------------------------------------------+ regions (numbered list, selectable)
        no bottom editor; sidebar and evidence share the height   | queue (entries, click to open)
row -k  status row (one row; warnings/errors wrap to two rows)    | llm notes (collapsed count / expandable)
row -m.. contextual hints for the focused pane (fixed height, includes ?:help)
```

- Panes share one crop sized to the pane, centered on the union of regions and
  clamped to the frame; layout picks side-by-side vs stacked by visible frame
  area. Right-dragging pans the shared crop, clamped to the frame; `Esc` resets
  the pan. `Esc` during a drag cancels it without quitting: move/resize
  restores original region geometry and removes the undo entry, creation just
  cancels the preview, and a pan drag resets pan.
  During an active region move/resize the crop stays anchored to the drag-start
  geometry so the pointer keeps mapping to the same screen squares.
- Identical reference/current collapse to one `<ref> = current` pane (plus a
  candidate pane when the committed candidate also differs). Otherwise show
  reference, optional candidate, current, and a diff pane. The candidate pane
  appears only when the active reference is `approved` for a solved fixture
  whose candidate differs from both approved and current. The diff pane label
  appends `(+N off-view)` when changed cells exist outside the shared crop.
- Overlay tints are precomputed once per crop/frame and shared by panes.
  Bad regions are red, good regions green, selected yellow with outline, drag
  preview cyan. Labels are `N:B` for bad regions, `N:G` for good regions, and
  `N:B`/`N:G` for active creation previews using the shared next number.
- The right-hand sidebar is always present when the terminal can keep at least
  40 columns for image evidence and enough height for the panes (never
  user-collapsible). Dragging its left frame adjusts its width live within
  20..(terminal width - 40) columns. It contains four peer panes whose focused
  pane expands to take about two thirds of the extra height while the other
  three split the remainder roughly evenly; `human notes` is expanded first by
  default. Panes are `human notes` (directly editable `notes.md`/`issue.md`,
  cursor at the end on load, focus border/cursor), `regions` (numbered list with
  selection styling), `queue` (compact entries; clicking a row jumps), and `llm
  notes` (`analysis.md`, muted, marked not human-approved, content visible by
  default and collapsible/expandable with `^a`). Each pane scrolls with
  `PgUp`/`PgDn` when focused and
  with the mouse wheel while hovered (the notes pane wheel moves the editor
  cursor by rows, clearing any virtual tail).
- Focus starts in the human-notes pane in every mode (expanded). `Tab` cycles
  notes -> image -> regions -> queue -> llm notes -> notes; clicking a pane
  focuses and expands it; clicking regions selects a region and clicking a queue
  row opens that snapshot. Focus is shown in the contextual hint heading, the
  pane border and cursor, expanded heights, and strong dimming of inactive
  sidebar panes. Image panes stay full color regardless of which sidebar pane
  has focus.
- When there is no visual difference, no regions, no persisted note or LLM
  analysis, and no unsaved note draft, the status row shows next-step guidance
  (`no visual difference — type notes, drag regions, ^s save, ? help`) in place
  of the region legend.
- Title segments are prioritized and omitted to fit the terminal width
  (`OPEN`/`SOLVED`, `clean`/`DIRTY(...)`, `flag:true/false`, `ref=...`,
  `matches` or `N changed`).
- Contextual hints at the bottom show focus-aware primary tokens (focus label,
  active creation kind in image focus, `?:help`) and never truncate. The complete keyboard/mouse list lives in the plain help panel
  opened by `?` (grouped lines, scrollable with `PgUp`/`PgDn`/wheel, closed by
  `Esc`/`^c`/`?`), generated from the same keymap registry as dispatch and
  `--help`. There is no `F1` help mode.

## 5. Interaction model

### 5.1 Global keys

| Key | Action |
|---|---|
| `^s` | save/submit and advance (`review.json`, changed note, move, archive approval; stays on last) |
| `^n` / `^p` | next / previous snapshot (last dirty prompts) |
| `^o` | queue overlay (filter, jump) |
| `^c` / `Esc` | quit (dirty prompt) |
| `^d` | revert current in-memory note and region edits to baseline |
| `^e` | replace or delete the persisted note (confirmation prompt) |
| `^x` | delete the current snapshot (confirmation prompt) |
| `?` | open/close the help panel list |
| `Tab` | cycle focus: notes / image / regions / queue / llm |
| `^a` | expand / collapse LLM analysis in the llm-notes pane |
| `PgUp` / `PgDn` | scroll the focused pane or open modal/help list |
| `^k` / `^t` | create in-memory game snapshot / self-snapshot (secondary) |
| `^r` | toggle alternate reference when available (secondary) |

`^p` is previous (readline-style) and `^b` is intentionally unbound so
tmux's default prefix does not collide; quit uses only `^c` and contextual
`Esc` (no redundant quit chord). The sidebar is resized by dragging its frame
rather than a keybinding.

Key notation: a leading `^` means Ctrl (`^s` is Ctrl+s) and letter case
respects Shift (`^S` is Ctrl+Shift+s). This is keybinding notation, not standard caret
notation for ASCII control bytes.

### 5.2 Image focus

| Key / gesture | Action |
|---|---|
| left-drag empty area | create numbered region of selected kind (`bad`/`good`) |
| `g` | toggle new-region kind between `bad` and `good` (hints show `new:bad`/`new:good`) |
| left-drag region interior | move selected region |
| left-drag region label (`N:B`/`N:G`) | move selected region (works for thin/1×1/no-interior regions too; labels over a different region yield to that region's click target) |
| left-drag region corner | resize both axes |
| left-drag region edge | resize that axis (including 1-wide/1-high edges; when both edges coincide, drag expands toward the pointer) |
| right-drag | pan the shared crop (clamped); `Esc` resets |
| middle-click | remove effective region under pointer |
| `x` / `Backspace` / `Delete` | remove selected region |
| `[` / `]` | cycle regions (bad and good) |
| `u` | undo region geometry |
| `a` | toggle approved flag |
| `m` | toggle overlays |

Left-drag gesture behavior is chosen at mousedown and starts only after the
pointer leaves the starting cell (a plain left click does not create/edit
geometry; middle-click deletion is immediate). Thin regions resize from any
edge; a 1×1 region expands toward the drag. Dragging a region's drawn label
moves it when the label is the hit target, so thin/no-interior regions (1×1,
1×N, N×1, 2-wide/2-high) remain easy to move without mouse modifiers. A label
overlapping a different region yields to that region's click target, while a
label drawn over its own top row still moves the region. Pointer capture maps
motion outside the pane to the nearest in-pane square; release commits the
clamped rectangle shown by the preview. `Esc` cancels an active
creation/move/resize/pan gesture without quitting: creation cancels the
preview, move/resize restore the original region geometry and remove the undo
entry, and a pan gesture resets pan to the origin. Selection clicks and
zero-movement drags do not create undo entries.

### 5.3 Human-notes pane focus

The notes pane directly edits the human-written description (`notes.md` or
legacy `issue.md`). On load the buffer contains the persisted text (including a
trailing newline when present) with the cursor at the end; navigating restores
that snapshot's buffer/cursor. Printable keys edit the note; arrows/Home/End
move through soft-wrapped visual rows (clicking the pane positions the cursor).
Clicking past the end of the last non-empty line places a visual-only cursor on
a new line at column 0; the buffer stays clean until typing starts, at which
point the newline is inserted for real and the typed character applies. If a
trailing newline already exists, clicking past the end reuses that empty final
line instead of adding another newline. Typing `a` edits text, not the approved
flag. Standard basic text-editing chords also work without being advertised:
Ctrl+Backspace (or Ctrl+W / Alt+Backspace / CSI-u Ctrl+Backspace), Ctrl+Delete,
and `0x08` delete the previous/next word; Ctrl+Left/Right move by word;
Ctrl+Home/End move to buffer start/end. `^s` writes the edited text directly when
it differs from the baseline.

### 5.4 Sidebar panes, modals, and help

- Regions pane focus: expands the pane; `Up`/`Down` or `j`/`k` select/cycle
  regions, `x`/Delete/Backspace delete the selected region, `u` undo, `[`/`]`
  cycle; click selects a row; wheel or `PgUp`/`PgDn` scroll the list.
- Queue pane focus: expands the pane; `Up`/`Down` or `j`/`k` and
  `PgUp`/`PgDn`/wheel scroll; click a row opens that snapshot; `^o` still opens
  the full filter/jump modal.
- LLM-notes pane focus: expands the pane; its analysis content is visible by
  default; `PgUp`/`PgDn`, arrows, and wheel scroll; `^a` toggles collapsed/
  expanded analysis (collapsed shows the hidden-line count).
- Confirmation prompts: `^x` opens a delete-snapshot prompt (dirty warning when
  needed; `y` confirms, `Esc`/`^c` stay); `^e` opens a replace-saved-note prompt
  when the notes buffer has edits, or delete-saved-note when the buffer is empty
  or unchanged from baseline. Other keys are ignored until confirmed/cancelled.
- Help panel (`?`): plain grouped key/mouse list (including sidebar frame
  drag), scrollable with `PgUp`/`PgDn`, arrows, Home/End, or wheel; `Esc`/`^c`/
  `?` close it. It leaves the title, status row, and contextual hints visible.
- Queue overlay (`^o`): cached entry lines; `f` cycles
  `all → review-needed → dirty → approved`; `/` enters numeric jump search
  (`Enter` jumps, `Esc` exits search and keeps the overlay); `j/k` or arrows
  select; wheel moves selection; `Enter` opens; `Esc`/`^c` close.
- Quit prompt: appears when quitting with dirty visible/hidden sessions; `s`
  saves all dirty snapshots and quits, `d` discards all and quits, `Esc`/quit
  keys stay.
- Modals are sized to the terminal and clip within bounds. `--help` prints the
  grouped key/gesture table from the same registry as the help panel and
  contextual hints.

### 5.5 Notifications

- Info/success messages clear on the next non-hold input when no modal/quit
  prompt is active; save confirmations are success-level and persist as the
  last result.
- Warnings/errors persist across ordinary keys and mouse holds until replaced,
  navigation, or another notification; they wrap to up to two status rows on
  narrow terminals; drag feedback is not cleared by `Hold`.
- The notification row shows the current message, else the selected-region
  detail, else the persistent last save result, else no-diff/no-rationale
  next-step guidance, else the legend (when overlays are on).

## 6. Performance model

- Startup loads and headlessly renders views in parallel across available
  cores (up to 8 workers), preserving queue order and reporting the first error
  in queue order.
- Pane painting, overlay tints, and diff-pane classifications are bounded by
  the visible crop and computed once per screen square, not per cell per pane.
  The off-crop diff count scans outside the visible crop only when a diff pane
  is rebuilt.
- `SnapshotMetrics` (diff breakdown, candidate delta/diff-vs-current, region
  counts) is cached by `(view, alternate, state_revision)` and shared by title,
  panes, and modals; preview-only drags reuse the cache while region geometry
  changes invalidate it. Full-frame comparison still scans the whole frame
  because counts are global. Persisted-note state is cached on the view instead
  of hitting the filesystem every frame; the human-notes buffer lives in
  per-snapshot session state.
- Sidebar panes draw directly from the working model: human notes from the
  session editor, regions from working regions, queue from cached review state,
  and LLM notes from cached `analysis.md` text (wrapped when expanded, with
  content shown by default).
  Queue entry lines are computed when the overlay opens and reused across
  selection/filter redraws.
- Output is emitted row-major with coalesced SGR changes and cursor moves only
  when the next changed cell is not adjacent.
- Input is read through one `process_event` path shared by the TUI loop and the
  in-process test harness, with a draw after every event that changes state.
  Consecutive mouse `Hold` events are coalesced to the latest position before
  application. Raw stdin bytes are decoded by `game::input_decode` (custom SGR
  mouse parser preserving right-button motion and modifier bits) on a reader
  thread; terminal resize is delivered by SIGWINCH over a self-pipe instead of
  polling on a timeout.

## 7. Failure and empty states

- Load errors (missing/unparsable screen, missing state, dimension mismatch,
  bad flags JSON, duplicate ids) abort startup before entering the alternate
  screen with `error: ...`.
- No open snapshots / no solved goldens: error exit.
- Save/approval failures keep drafts/editor intact and show an error
  notification; existing-snapshot saves roll back partial writes/moves.
  Note replace/delete and snapshot deletion failures also leave the fixture and
  editor intact, report an error, and are refused while another save lock is
  live; deletion of paths outside the snapshot root is refused.
- Existing snapshots: unchanged or empty notes are skipped without modifying
  the file or clearing the editor. In-memory snapshots write `notes.md`
  (possibly empty) on save. `^d` restores the loaded baseline; `^e` explicitly
  replaces/deletes the persisted file after confirmation.
- Invalid regions (unknown status, non-positive number, negative/unordered
  bounds) are rejected before writing approval data.
- Tiny terminals clip panes/modals within bounds, wrap contextual hints, keep
  the help/queue modals inside the terminal, and hide the sidebar when it cannot
  preserve a usable image width. Clicking past a non-empty final notes line
  uses a visual-only virtual newline that materializes only on typing; an
  existing trailing newline is reused rather than duplicated.

## 8. Module layout

- `main.rs`: CLI parsing/unified queue entry, TUI event loop, input/action
  handling, sidebar panes and focus cycle, gesture state machine,
  pan/focus/dimming, and painting.
- `model.rs`: fixture/reference/approval/session state (notes buffer, sidebar
  scrolls), region normalization and numbering, persisted-note text, and
  `SnapshotMetrics`.
- `store.rs`: discovery/duplicate checks, fixture loading, archive validation,
  locking, atomic writes (including direct note replacement), review-state
  persistence, and the single save/approval transaction.
- `render.rs`: pure crop/pan/layout, pane/overlay/diff-pane, off-crop diff
  counting, and wrapping helpers.
- `ui.rs`: title/queue text and modal geometry/rendering (including positioned
  help panels).
- `keymap.rs`: single command/contextual-hint/help-list registry driving
  dispatch, the focus-aware hints strip, the `?` help panel list, and `--help`
  usage text.
- `ui_states.rs`: named, deterministic review UI state snapshots and the
  `ui-states list|show|verify|bless` CLI.
- `harness.rs` (`cfg(test)`): in-process `TestSession` driving `process_event`
  + `draw` and exposing semantic screen/message assertions.
- `crates/game/src/input_decode.rs`: raw stdin byte decoder preserving Termion
  key vocabulary while parsing SGR mouse right-button motion and modifiers.

## 9. Verification

The layered testing strategy (in-process event-loop harness, keymap contract,
gesture matrix, focused PTY integration, and borrowed game-test patterns) is
documented in [`SNAPSHOT_REVIEW_TESTING.md`](SNAPSHOT_REVIEW_TESTING.md).

- Unit tests (`snapshot_review/*`, `input_decode.rs`, `review_ui.rs`,
  `snapshot.rs`): state and archive loading, hash/path validation, direct note
  editing/title/contextual-hint/help formatting, keymap/dispatch contract, in-process
  event-loop save redraw and focus behavior, region masking/normalization/
  clamping/undo and live drag previews, shared good/bad numbering, corner/edge/
  interior/1×1/thin-resize/label-drag-move hit rules, pointer-capture clamping,
  Esc cancel restoring geometry/pan, sidebar selected-pane expansion and
  frame-drag width clamp, image staying full color out of focus, sidebar pane
  scroll/click behavior, mouse wheel scrolling, notes cursor-at-end/virtual-tail
  direct editing and word-editing shortcuts, warning status wrapping, off-crop
  diff counting, help panel/contextual hints,
  metrics-cache reuse, mouse coalescing, raw SGR decoding (right-button motion,
  modifiers, keys), dirty guards, save-all quit, rollback, duplicate detection,
  lock stale/recycled handling, modal wrapping, parallel load ordering, persisted
  region-number history, delete/note-replace transactions and lock/path guards,
  no-diff guidance, tier prominence cell styles, and UI state snapshot
  rendering/verify/approval flow.
- PTY tests (`crates/game/tests/snapshot_review_tui.rs`): direct note
  typing/save, immediate ^s redraw/confirmation, focus-dependent hotkeys, raw
  SGR left/right-button mouse gestures and `g`-toggle good creation (region
  persistence and pan reset), contextual hints and `?` help panel, sidebar
  frame drag, ^a analysis, last-golden save, previous navigation, queue overlay,
  confirmed note/snapshot deletion, clean resize/exit; the shared PTY harness
  parses output into a semantic screen grid.
- Named UI state snapshots (`crates/game/tests/snapshot_review_ui_states.rs`
  and `crates/game/tests/ui_states/`, 18 states including `help-panel` and the
  expanded `regions-bad-good-selected` sidebar state): verify checked-in screens via
  `snapshot_review ui-states verify`; approve reviewed states with
  `snapshot_review ui-states bless <name> --reviewer <name> --note <what>`.
  `snapshot_review ui-states show <name>` renders truecolor for human review
  (`--plain` for text); `show --all` (or multiple names) prints states with
  headers one after another in list order for sequential review. Because the contextual-hint strip appears in every state, a
  hint-copy change touches all fixtures: inspect the per-state diff (or
  bless only affected states) rather than treating `ui-states bless --all` as a
  blind refresh.
- Commands:

```
cargo test --workspace --features game/debug-tools
cargo test --workspace --features game/debug-tools --test snapshot_review_ui_states
./snapshot-review ui-states verify
./snapshot-tool verify-issues
```

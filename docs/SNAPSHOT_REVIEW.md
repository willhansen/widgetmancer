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

- **Approved flag** (`a` in image focus; `flag:true/false` in title;
  `Approved flag:` in document): lifecycle/submission flag. New/in-memory
  snapshots default to false and auto-approve when empty (no regions, no note);
  loaded snapshots inherit explicit `review.json.approved` if present, otherwise
  auto-approve empty open snapshots (solved snapshots default true).
- **Archive approval** (`Archive approval:` in document): writes the archival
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
- Notes append under `## Appended note (YYYY-MM-DD)`; empty/missing notes are
  skipped without clearing the editor. `^e` replaces the persisted note with a
  non-empty draft or deletes it when the draft is empty, after a confirmation
  prompt. Replacement/deletion uses the same lock and atomic-write rules; `^d`
  still clears only the in-memory draft.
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

- Queue order and drafts are in memory. `^n`/`^p` preserve each
  snapshot's note draft, selected region, document scroll, overlay state,
  alternate-reference state, and view pan; navigating to a different snapshot
  starts from its own session state (default unpanned), and approval resets the
  current pan.
- Regions and notes remain **dirty** until saved (`^s`), approved, or
  discarded (`^d` clears current draft). Title and queue show
  `DIRTY(note,regions)`.
- Undo (`u`, image focus) covers region create/delete/move/resize. Selection
  clicks and zero-movement drags do not create undo entries; cancelling a drag
  with `Esc` restores the original geometry and removes its undo entry. Undo
  stacks clear on save, approval, and discard; they are capped at 32 entries.
- `^n` on the last fixture exits when clean. If there are dirty visible or
  hidden sessions, it opens the quit prompt instead of exiting.
- Quit (`^c`, `Esc`) with any dirty session opens a prompt:
  - `s`: save **all** dirty snapshots, then quit (outcomes appear in the exit
    summary)
  - `d`: discard all drafts and quit
  - `Esc` / quit keys: stay
- `^d` clears only the current snapshot's in-memory draft. `^e` acts on the
  persisted `notes.md`/`issue.md` (replace with the current draft or delete it
  when the draft is empty) and always confirms first. `^x` deletes the current
  snapshot after confirmation; deleting the last fixture exits.

## 4. Screen anatomy

```
row 0   Snapshot NNNN (pos/total) [status, dirty, focus, flag, ref, delta,
                                  diff counts] (colored title background)
row 1   pane labels (ellipsized when narrow)
row 2.. image panes (reference / candidate / current / diff)  | context pane
...     ----------------------------------------------------------+ (wide terminals)
        snapshot note editor (focus border + real cursor)
row -k  notification / selected-region detail / last result / legend
row -m..-1 compact controls block (every control, wrapped to terminal width)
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
  whose candidate differs from both approved and current.
- Overlay tints are precomputed once per crop/frame and shared by panes.
  Bad regions are red, good regions green, selected yellow with outline, drag
  preview cyan. Labels are `N:B` for bad regions, `N:G` for good regions, and
  `N:B`/`N:G` for active creation previews using the shared next number.
- The right-hand context pane is titled `snapshot context` and renders a
  structured, styled document: STATUS / SNAPSHOT NOTES / REGIONS / LLM ANALYSIS
  sections, highlighted markdown headings, preserved leading indentation,
  coloured bad/good region lines, and LLM analysis collapsed by default (`^a`
  expands/collapses it). It wraps and scrolls with `PgUp`/`PgDn`. The context
  column appears when the terminal is at least 80 columns wide, the context
  rectangle has at least 3 rows, and the image keeps at least 40 columns;
  otherwise it is omitted so the image keeps usable space. `^v` toggles a
  scrollable context overlay that keeps the title, status row, and controls
  visible while showing the full context pane above them; `PgUp`/`PgDn` scroll
  it and `Esc`/`^c`/`^v` close it without quitting.
- The editor height is bounded to `4..12` rows and reserves the always-visible
  status row and controls block, so chrome never covers editable content.
- When there is no visual difference, no regions, no persisted note or LLM
  analysis, and no unsaved note draft, the status row shows next-step guidance
  (`^v context`, `Tab add note`, `^s save`, `^x delete`) in place of the
  region legend.
- Focus is shown in the title (`focus:image`/`focus:note`), the first
  controls line (`IMAGE FOCUS`/`NOTE EDITOR FOCUS`), the editor label/cursor,
  and strong dimming of the inactive pane (image panes dim in note editor
  focus; the editor dims in image focus).
- Title segments are prioritized and omitted to fit the terminal width
  (status, dirty state, focus, approved flag, reference, candidate delta, diff
  counts), so the essentials stay visible on narrow terminals.
- The compact controls block always lists every control, wrapped between
  tokens to fit the terminal width, derived from the same keymap registry as
  dispatch and `--help`. Its first line starts with the focus label and, in
  image focus, the active creation kind (`new:bad`/`new:good`). There is no `F1`
  help overlay and no hidden/truncated controls counter.

## 5. Interaction model

### 5.1 Global keys

| Key | Action |
|---|---|
| `^s` | save/submit and advance (`review.json`, note, move, archive approval; stays on last) |
| `^n` / `^p` | next / previous snapshot (last dirty prompts) |
| `^o` | queue overlay (filter, jump) |
| `^c` / `Esc` | quit (dirty prompt) |
| `^d` | clear current draft (not the persisted note) |
| `^e` | replace or delete the persisted note (confirmation prompt) |
| `^v` | toggle the scrollable context overlay |
| `^x` | delete the current snapshot (confirmation prompt) |
| `Tab` | toggle image / note-editor focus |
| `^a` | expand / collapse LLM analysis |
| `PgUp` / `PgDn` | scroll context pane or overlay |
| `^k` / `^t` | create in-memory game snapshot / self-snapshot (secondary) |
| `^r` | toggle alternate reference when available (secondary) |

`^p` is previous (readline-style) and `^b` is intentionally unbound so
tmux's default prefix does not collide; quit uses only `^c` and contextual
`Esc` (no redundant quit chord).

Key notation: a leading `^` means Ctrl (`^s` is Ctrl+s) and letter case
respects Shift (`^S` is Ctrl+Shift+s). This is keybinding notation, not standard caret
notation for ASCII control bytes.

### 5.2 Image focus

| Key / gesture | Action |
|---|---|
| left-drag empty area | create numbered region of selected kind (`bad`/`good`) |
| `g` | toggle new-region kind between `bad` and `good` (controls show `new:bad`/`new:good`) |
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

### 5.3 Note editor focus

Printable keys edit the snapshot note; arrows/Home/End move through soft-wrapped
visual rows (clicking the editor positions the cursor). Typing `a` edits text,
not the approved flag.

### 5.4 Modals

- Confirmation prompts: `^x` opens a delete-snapshot prompt (dirty warning when
  needed; `y` confirms, `Esc`/`^c` stay); `^e` opens a replace-saved-note prompt
  when the draft is non-empty or delete-saved-note when empty. They ignore other
  keys until confirmed or cancelled.
- Context overlay (`^v`): full context pane in a centered box between the title
  and status/controls rows; `PgUp`/`PgDn` scroll; `Esc`/`^c`/`^v` close.
- Queue overlay (`^o`): cached entry lines; `f` cycles
  `all → review-needed → dirty → approved`; `/` enters numeric jump search
  (`Enter` jumps, `Esc` exits search and keeps the overlay); `j/k` or arrows
  select; `Enter` opens; `Esc` closes.
- Quit prompt: appears when quitting with dirty visible/hidden sessions; `s`
  saves all dirty snapshots and quits, `d` discards all and quits, `Esc`/quit
  keys stay.
- Modals are sized to the terminal and clip within bounds. `--help` prints the
  grouped key/gesture table from the same registry as the controls block.

### 5.5 Notifications

- Info/success messages clear on the next non-hold input when no modal/quit
  prompt is active; save confirmations are success-level and persist as the
  last result.
- Warnings/errors persist across ordinary keys and mouse holds until replaced,
  navigation, or another notification; drag feedback is not cleared by `Hold`.
- The notification row shows the current message, else the selected-region
  detail, else the persistent last save result, else no-diff/no-rationale
  next-step guidance, else the legend (when overlays are on).

## 6. Performance model

- Startup loads and headlessly renders views in parallel across available
  cores (up to 8 workers), preserving queue order and reporting the first error
  in queue order.
- Pane painting, overlay tints, and diff-pane classifications are bounded by
  the visible crop and computed once per screen square, not per cell per pane.
- `SnapshotMetrics` (diff breakdown, candidate delta/diff-vs-current, region
  counts) is cached by `(view, alternate, state_revision)` and shared by title,
  panes, and modals; preview-only drags reuse the cache while region geometry
  changes invalidate it. Full-frame comparison still scans the whole frame
  because counts are global. The structured document wrap is cached by
  view/width/text; persisted-note state is cached on the view instead of
  hitting the filesystem every frame.
- Queue entry lines are computed when the overlay opens and reused across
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
- Existing snapshots: empty note / missing note file skips note and leaves
  typed text untouched (unless quitting with save-all, which clears whitespace
  drafts after saving). In-memory snapshots write `notes.md` (possibly empty)
  and clear the editor on save.
- Invalid regions (unknown status, non-positive number, negative/unordered
  bounds) are rejected before writing approval data.
- Tiny terminals clip panes/modals within bounds, keep the controls block
  wrapped, and clip modal contents without escaping the terminal.

## 8. Module layout

- `main.rs`: CLI parsing/unified queue entry, TUI event loop, input/action
  handling, gesture state machine, pan/focus/dimming, and painting.
- `model.rs`: fixture/reference/approval/session state, region normalization and
  numbering, document build, and `SnapshotMetrics`.
- `store.rs`: discovery/duplicate checks, fixture loading, archive validation,
  locking, atomic writes, review-state persistence, and the single save/approval
  transaction.
- `render.rs`: pure crop/pan/layout, pane/overlay/diff-pane, and wrapping
  helpers.
- `ui.rs`: title/queue text and modal geometry/rendering.
- `keymap.rs`: single command/key-hint registry driving dispatch, the compact
  always-visible controls block, and `--help` usage text.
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
  `snapshot.rs`): state and archive loading, hash/path validation, structured
  document/title/controls formatting, keymap/dispatch contract, in-process
  event-loop save redraw and focus behavior, region masking/normalization/
  clamping/undo and live drag previews, shared good/bad numbering, corner/edge/
  interior/1×1/thin-resize/label-drag-move hit rules, pointer-capture clamping, Esc cancel
  restoring geometry/pan, focus dimming, metrics-cache reuse, mouse coalescing,
  raw SGR decoding (right-button motion, modifiers, keys), dirty guards,
  save-all quit, rollback, duplicate detection, lock stale/recycled handling,
  modal wrapping, parallel load ordering, persisted region-number history,
  delete/note-replace transactions and lock/path guards, no-diff guidance,
  context-overlay scrolling, tier prominence cell styles, and UI state
  snapshot rendering/verify/approval flow.
- PTY tests (`crates/game/tests/snapshot_review_tui.rs`): note typing/save,
  immediate ^s redraw/confirmation, focus-dependent hotkeys, raw SGR
  left/right-button mouse gestures and `g`-toggle good creation (region persistence and pan reset),
  compact always-visible controls block and ^a analysis, last-golden save, previous
  navigation, queue overlay, confirmed note/snapshot deletion, clean
  resize/exit; the shared PTY harness parses output into a semantic screen grid.
- Named UI state snapshots (`crates/game/tests/snapshot_review_ui_states.rs`
  and `crates/game/tests/ui_states/`): verify checked-in screens via
  `snapshot_review ui-states verify`; approve reviewed states with
  `snapshot_review ui-states bless <name> --reviewer <name> --note <what>`.
  `snapshot_review ui-states show <name>` renders truecolor for human review
  (`--plain` for text); `show --all` (or multiple names) prints states with
  headers one after another in list order for sequential review. Because the controls block appears in every state, a
  control-copy change touches all fixtures: inspect the per-state diff (or
  bless only affected states) rather than treating `ui-states bless --all` as a
  blind refresh.
- Commands:

```
cargo test --workspace --features game/debug-tools
cargo test --workspace --features game/debug-tools --test snapshot_review_ui_states
./snapshot-review ui-states verify
./snapshot-tool verify-issues
```

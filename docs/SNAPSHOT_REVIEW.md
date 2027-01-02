# `snapshot_review` — workflow, state model, UI, and behavior

`snapshot_review` (`crates/game/src/bin/snapshot_review/`, wrapper
`./snapshot-review`) is the terminal reviewer for snapshots. It renders the
current working tree beside the saved reference, shows a classified diff, edits
snapshot notes and regions, and archives human approval.

Module layout: `main.rs` owns CLI startup, app state, session/navigation, and
the TUI loop; `model.rs` holds domain types/metrics/region helpers,
`store.rs` persistence and loading, `render.rs` pure pane/crop/overlay
builders, `ui.rs` shared box/text primitives, `draw.rs` frame/sidebar drawing,
`input.rs` event/gesture dispatch, `keymap.rs` the command table, and
`tests.rs` the in-process test suite.

## 1. CLI and queues

```
snapshot_review [<NNNN|path>...] [--all] [--fresh] [--filter FILTER] [--snapshots-dir DIR]
snapshot_review goldens [--fresh] [--filter FILTER] [--snapshots-dir DIR]
snapshot_review ui-states list|show|verify|bless ...
snapshot_review --help
```

- No target / `--all`: every snapshot under `snapshots/` in sorted numeric
  order. All snapshots live flat under `snapshots/NNNN/`; there is no `solved/`
  subdirectory and no open/solved lifecycle.
- Explicit numeric/path targets: reviewed in order. Numbers zero-pad to four
  digits.
- `goldens`: alias for the full snapshot queue.
- `--fresh`: ignore the saved queue position.
- `--filter FILTER`: limit the loaded queue to `all`, `review-needed`
  (anything not currently `approved`), `dirty`, or `approved`. `dirty` is
  normally empty at startup because unsaved drafts are in-memory only.
- `--snapshots-dir DIR` (legacy alias `--issues-dir`): alternate fixture root.
- Startup loads lightweight metadata for queue/filtering, hydrates/renders only
  the selected queue entry before the first frame, and prefetches the remaining
  views in the background nearest-first (next before previous on ties) so
  adjacent snapshots are ready when switching; navigating to an unhydrated entry
  hydrates it on demand and marks it dirty if it is the active view.
  `--filter` is applied before any view is rendered.
- `./snapshot-review` uses the release build by default; set
  `SNAPSHOT_REVIEW_DEBUG=1` for the dev profile.

All modes start with focus in the human-notes pane of the sidebar, with the
notes pane expanded first (typing edits the description immediately; `Tab`
cycles notes -> image -> regions -> queue -> llm notes).

## 2. Fixtures, references, and approval

Each snapshot is a directory containing `snapshot/`:

| Path | Role |
|---|---|
| `snapshot/game_state.json` | Required marker for game captures |
| `snapshot/input_history.json` | Optional replay history |
| `snapshot/screen.txt` | Candidate/current saved render |
| `snapshot/review.json` | Unified metadata: `kind`, `max_region_number`, `regions` |
| `snapshot/approval.json` | Human approval manifest history |
| `snapshot/approved/screen-<hash>.txt` | Archived approved reference |
| `notes.md` (or legacy `issue.md`) | Human-written description (plain text; no generated metadata/region wrapper) |
| `analysis.md` | Read-only LLM text, explicitly not human-approved |
| `flags.json` | Legacy capture flags, read-only and migrated to bad regions |

### References

- **Primary reference:** the last archived human-approved copy (`approved`) when
  one exists; otherwise the candidate `screen.txt` (`unapproved candidate`).
- **Alternate reference (`^r`):** when an archived approval exists, the candidate
  `screen.txt` if it differs from the approved copy; otherwise `^r` is a no-op
  with a notice. In the image panes this lets you compare:
  - primary `approved` vs `current` (the default), and
  - candidate `screen.txt` vs `current` after `^r`.

Comparison is visible-glyph equality: character + fg/bg (`bg_transparent` is
ignored because parsed screen text cannot carry it).

### Approval state

`approval.json` latest entry yields:

| Queue `STATUS` | Meaning |
|---|---|
| `pending` | no approval entry (previously "unapproved") |
| `approved` | candidate hash equals manifest hash and archive validates (`approved by <reviewer>`) |
| `changed` | candidate hash differs from manifest (`CHANGED since <reviewer>`) |
| `invalid` | archive missing/corrupt/mismatched (`INVALID archive (<reviewer>)`); the status row surfaces the archive error reason |

Agent work may re-bless `screen.txt` but must not record human approval. Human
review compares `CHANGED` fixtures against the prior human-approved archive and
records approval with `snapshot-tool approve` or the interactive `^s` action.

### Regions

Regions are inclusive screen-square bounds `[x0, y0, x1, y1]`:

- **bad** (`status: "bad"`): known-bad/tolerated area. Differences inside
  are counted as known-bad instead of gated. Legacy `good` regions were removed;
  the reviewer normalizes to this single kind.
- Region numbers are stable and never reused (`max_region_number` persisted).
- `review.json` stores `{ "kind", "max_region_number", "regions" }`. Live
  `review.json` regions take precedence over `approval.json` manifest regions,
  which take precedence over legacy `flags.json`. Both the in-game report
  overlay and `snapshot_review` write new snapshots through the shared
  `game::snapshot::debug` writer (`write_new_snapshot` / `write_review_json`),
  so files, metadata schema, and initial game approval stay identical; new
  captures no longer write legacy `flags.json`.

### Save and approval

- `^s` saves annotations and advances (staying on the last): notes,
  `review.json`, and candidate `screen.txt`. A brand-new snapshot with no prior
  approval is automatically approved with its initial render/copied regions; a
  candidate matching the current approval updates that approval's regions.
- If the candidate differs from an existing approval, `^s` preserves the old
  approved reference and archives the new annotated render as candidate only
  (`CHANGED` state).
- `^a` explicitly approves the current render as the official snapshot
  reference, recording a new archive entry while retaining prior approved copies
  in history.
- Self snapshots have no archive approval; there is no separate approved
  lifecycle flag and no open/solved directory move.
- Fixture writes use temp + sync + rename and a save lock
  (`snapshots/.snapshot_review.lock`). Existing-snapshot saves roll back notes,
  review metadata, and approval on failure.
- `^d` reverts unsaved note and region drafts to baseline.
- Queue position lives under `$XDG_STATE_HOME` or
  `~/.local/state/snapshot_review/<hash>.json`.

## 3. Navigation, drafts, undo, and quitting

- Queue order and edits are in memory. `^n`/`^p` move globally; queue-pane focus
  uses `j`/`k`, arrows (including Left/Right), and the mouse wheel to browse
  directly, with `PgUp`/`PgDn` paging and click-to-open. All switching paths
  share one activation routine: hydrate the target, persist the departing
  session, restore the target session, reset transient UI, keep the current
  queue row visible, and save queue state. Leaving a
  snapshot with unsaved note or region changes requires `s` to save and leave,
  `d` to abandon the draft and leave, or `Esc` to stay; switching navigation,
  queue jumps/clicks, and `^k`/`^t` all enforce this guard, and save-and-leave
  records the normal save confirmation/last result. Each snapshot preserves
  non-draft session state (pan, scroll, alternate reference).
- `^z` undoes the current snapshot's most recent action LIFO from its
  per-snapshot 32-entry in-memory history: note edits (bursts of typing within
  ~1 second coalesce into one undo step), region create/move/resize/delete
  actions, and successful `^s` saves / `^a` approvals on existing snapshots.
  Undoing a save or approval restores the previous notes/review/screen/approval
  files and the pre-save in-memory draft/session. Switching snapshots preserves
  each snapshot's own history, but undo never reaches into another snapshot;
  history is in-memory only and is lost on exit. Creating a new snapshot
  (`^s` on an in-memory `^k`/`^t` snapshot) is final and not undoable, and
  clears that snapshot's draft history. Region delete via `x`/Delete or
  middle-click is undoable.
- `Esc` cancels an active drag/pan, prompt, or help; it does not quit. `^c`
  quits; with unsaved edits anywhere it prompts: `s` saves all dirty snapshots
  and quits, `d` discards all and quits, `Esc`/`^c` stay. `^a` opens an approval
  confirmation prompt (`y` approves, `n`/`Esc`/`^c` cancels).
- `Tab` cycles notes -> image -> regions -> queue -> llm notes. Sidebar panes
  scroll with `PgUp`/`PgDn` and the mouse wheel; the notes pane wheel moves the
  editor cursor. Sidebar width is draggable (image keeps at least 40 columns).
- LLM analysis is a read-only pane, always visible when present (no collapse
  toggle).

## 4. Screen anatomy

```
row 0   Snapshot NNNN [(pos/total)] [clean/DIRTY, ref=..., matches/N changed]
row 1   pane labels                                             | sidebar:
row 2.. image panes (reference/candidate/current/diff)           | human notes (editable)
...     --------------------------------------------------------+ regions (numbered list)
        no bottom editor; sidebar and evidence share the height  | queue (browse/click)
row -k  status row (one row; warnings/errors wrap to two)        | llm notes (read-only)
row -m.. contextual hints for the focused pane                   +--------------------------
```

- Identical reference/current collapse to one pane; otherwise reference,
  optional candidate, current, and diff panes appear. The diff label reports
  `diff: gated N, known-bad K` (plus `ignored I` when present) and appends
  `(+N off-view)` when changed cells are outside the shared crop.
- Fully blank margins at the snapshot edges are trimmed from the frame bounds
  used for layout, cropping, and panning; right-drag panning clamps to the
  trimmed content and cannot scroll into blank edge regions.
- List auto-scroll (queue browsing and region selection) uses a near-edge margin
  so the selector only scrolls when it comes close to the viewport edge, instead
  of pinning to the same row on every selection.
- Regions tint red, selected yellow (no frame border, so the evidence stays
  visible); `m` hides overlays. Click an empty area for a 1×1 region, drag for a
  larger one; interior/label moves, edges resize; labels use `#N`. A click that
  only moves focus into the image focuses without creating a region; dragging
  from another pane still creates. Middle-click removes. Right-drag pans; `Esc`
  resets.
- Queue rows use fixed columns with a header (`ID`, `STATUS`, `CHARS`, `REG`,
  `DIRTY`): color-coded full status words (`approved`/`changed`/`pending`/
  `invalid` in green/amber/blue/red), the number of differing character cells
  between the primary reference and current render (`?` until the row's view is
  hydrated; matches the title and diff label), region count, and
  `D(note,reg)` dirty markers. The current row is highlighted by style (which
  overrides the status color); the text label keeps status readable without
  color. The default sidebar width leaves room for the queue header at 80
  columns. Region rows use headed columns (`# X0 Y0 X1 Y1`).

## 5. Interaction model

### Global keys

| Key | Action |
|---|---|
| `^s` | save annotations/candidate and advance; auto/update approval when appropriate |
| `^a` | request approval of current render (confirm with `y`; `n`/`Esc`/`^c` cancels) |
| `^n` / `^p` | next / previous snapshot globally |
| `^z` | undo last note/region edit, save, or approval in the current snapshot (typing bursts ~1s; per-snapshot, in-memory) |
| `^d` | revert current in-memory note and region edits to baseline |
| `^r` | toggle alternate candidate reference when it differs |
| `^c` | quit in panes (dirty prompt); cancels prompts/help |
| `?` | open/close the complete grouped help panel outside notes editing (types `?` in notes focus) |
| `Tab` | cycle focus: notes / image / regions / queue / llm |
| `PgUp` / `PgDn` | scroll/page the focused pane or list, or scroll help |
| `^k` / `^t` | create in-memory game snapshot / reviewer self-snapshot |
| `Esc` | cancel drag/pan/prompt or close help (never quits) |

### Focus keys

- **Notes:** type directly, including `?`; standard editor keys (Enter,
  Backspace/Delete, arrows, Home/End, Ctrl+Backspace/Delete word deletion,
  Ctrl+Left/Right word movement, Ctrl+Home/End buffer start/end). To open help
  from notes, `Tab` to another pane and press `?`.
- **Image:** left-click empty area creates a 1×1 region (a focus-only click
  from another pane does not); left-drag create/move/resize; right-drag pan;
  `x`/Delete/Backspace remove selected region; `m` overlays; `^z` undo; `a` is
  plain text only in notes (removed as approval shortcut).
- **Regions:** `j`/`k`/arrows select; `x`/Delete/Backspace remove; `^z` undo.
- **Queue:** `j`/`k` and arrows (including Left/Right) browse snapshots; wheel
  browses; `PgUp`/`PgDn` page; click opens row.
- **LLM notes:** read-only; `j`/`k`/arrows and `PgUp`/`PgDn` scroll.
- **Help:** opened from non-notes panes with `?`; `Esc`/`^c`/`?` close;
  `j`/`k`/arrows, PgUp/PgDn, Home/End, wheel scroll.
- **Prompts:** dirty leave/quit prompts use `s` save, `d` abandon/discard,
  `Esc`/`^c` cancel; the approval confirmation uses `y` to confirm,
  `n`/`Esc`/`^c` to cancel.

## 6. Verification

- `./snapshot-review ui-states verify` checks deterministic UI state snapshots
  under `crates/game/tests/ui_states/`.
- `./snapshot-tool verify-issues` checks every snapshot with
  `screen.pre-fix.txt`: current render must match the saved/approved reference
  and differ from `screen.pre-fix.txt`. The regular workspace test suite runs
  the same check automatically via `crates/game/tests/solved_goldens.rs`.
- Pending human approvals make fixtures report `CHANGED` / fail the golden gate
  until a human reviews and approves them.

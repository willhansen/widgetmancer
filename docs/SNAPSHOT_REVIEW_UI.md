# `snapshot_review` UI design

This document records the stable design intent, judgment criteria, audit
practice, and decision log for the review TUI. Exact layout thresholds, key
bindings, screen anatomy, schemas, state machines, and verification commands
live in [`SNAPSHOT_REVIEW.md`](SNAPSHOT_REVIEW.md), the keymap table, and the
tests. Do not turn this file back into an exhaustive mirror of the current
implementation; stale inventories make the design doc untrustworthy.

## Goals and non-goals

Goals:

- Answer the reviewer's core questions quickly: where am I, does it match, what
  is the context, what is wrong, and how do I finish safely?
- Keep the image evidence dominant and the editable human description and
  supporting panes close, legible at 80 columns, and unambiguous under focus.
- Make editing safe: explicit dirty leave/quit flow, one save/approve path,
  undoable region/note drafts, and rollback on failure.
- Keep one geometric and visual truth: shared crop, overlays/diffs/pointer
  mapping derived from the same model, preview equal to commit.
- Prefer fewer, clearer UI elements over inherited columns, modes, or
  shortcuts that do not earn their space.

Non-goals:

- Not a general markdown/image editor, remote client, or approval-history
  browser; exact persistence rules live in `SNAPSHOT_REVIEW.md` and `store.rs`.
- No hidden modes, mouse-modifier chords, color-only meaning, or automatic
  region deletion/renumbering.
- No direct fixture writes from drawing code; persistence goes through the
  store transaction.
- Not a behavior reference or generated UI inventory.

## Reviewer questions and hierarchy

The reviewer asks, in order:

1. **Where am I?** Snapshot identity, queue position, clean/dirty state,
   reference, change summary, and queue status.
2. **Does it match?** Reference/current comparison, diff classification, and
   off-crop diff warnings.
3. **What is the context?** Editable human notes, numbered regions, queue
   status, and clearly separated LLM analysis.
4. **What is wrong?** Known-bad regions on the shared screen-square grid.
5. **How do I finish safely?** Direct note editing, save/approve, dirty
   leave/quit prompts, undo/revert, and recoverable failures.

The screen hierarchy follows that order:

| Tier | Surface | Purpose |
|---|---|---|
| 1 | Title bar (row 0) | Identity, position, dirty/reference/change summary |
| 2 | Image evidence + resizable sidebar | Comparison panes and editable context/regions/queue/LLM notes |
| 3 | Status row | Highest-priority feedback or next-step guidance |
| 4 | Contextual hints | Focus-aware primary actions; `?` lists everything else |
| 5 | Overlays/prompts | Help, dirty leave/quit prompts, explicit cancel paths |

Information needed continuously and immediately earns a permanent, high-emphasis
surface; occasional information stays compact, scrollable, or modal. Do not let
secondary information displace image evidence below its usable minimum.

## Layout and interaction principles

- **Evidence stays full color.** Inactive sidebar panes dim; the image never
  does. Focus is repeated by hint heading/color, borders/cursor, and dimming.
- **Keyboard-first, mouse for geometry/scrolling.** Plain drags only; no
  modifier chords. Hints show context; `?` help lists every command.
- **Notes focus types text.** Letters and `?` edit the human description in
  notes focus; help opens with `?` from other panes. Avoid stealing ordinary
  text characters from the editor.
- **One save/approval truth.** `^s` saves annotations/candidate and advances
  with normal save feedback; `^a` explicitly approves the current render.
  Dirty switching and quitting go through explicit save/abandon/stay prompts.
- **Tables explain themselves.** User-visible columns need a fixed header and
  full words where space permits; avoid unexplained abbreviations (`ok`,
  `CHG`, `unap`, `INV`) and duplicate cues (a highlighted current row needs no
  extra current-marker column).
- **One region kind.** Regions are numbered known-bad/tolerated areas; do not
  reintroduce a second kind/cutout mode without demonstrated fixture usage and
  a simpler alternative analysis.
- **Geometry is model-derived.** Crop, overlays, labels, diff panes, pointer
  mapping, and drag previews derive from the same snapshot/region model. Selection
  and hit-testing follow draw order; overlap changes classification, not
  numbering or existence.

## Visual prominence

Colors and surfaces separate chrome/status from content and never carry meaning
alone:

| Tier | Surface | Contract |
|---|---|---|
| 1 | Title | Distinct background, high-contrast text, priority-ordered segments |
| 2 | Evidence/sidebar | Image full brightness; sidebar panes dark, active pane bright/expanded, inactive panes strongly dimmed |
| 3 | Status | One row normally (warnings/errors wrap to two); level color plus wording; save result persists |
| 4 | Hints | Low-weight chrome with focus-colored first row; wraps tokens, never truncates |
| 5 | Modals/prompts | Opaque centered/inset box, explicit choices and close/escape path |

## UI change checklist

Apply this before adding or changing any visible element (column, label,
command, pane, hint, mode, prompt, or status state):

1. **Motivating workflow:** Which reviewer question or concrete pain does this
   fix? Link the scenario, screenshot, note, or feedback that prompted it.
2. **Necessity:** What breaks if this element is removed? What is the simplest
   alternative? Does another highlight, title segment, or status already answer
   the same question?
3. **Evidence:** For new columns/kinds/modes/states, check actual fixture data
   (`snapshots/` metadata, notes, approvals). Do not keep symmetric features
   with zero real usage.
4. **Terminology:** Can a cold reader understand every label without a legend?
   Prefer full words (`approved`, `changed`, `pending`, `invalid`) and aligned
   headers. No inherited abbreviations without re-justifying them.
5. **Discoverability:** Is the action visible in the relevant hint/status/prompt
   and listed in `?`/`--help`? Does it stay reachable from notes focus?
6. **Safety and focus:** What happens to dirty drafts, focus, errors, and
   rollback? Does it remain legible at 80 columns and 120 columns?
7. **Single source:** Update the keymap table/constants/behavior reference and
   add focused acceptance or UI-state coverage; do not duplicate behavior
   inventories in this design doc.

## Periodic simplification audit

Run a lightweight audit before a substantial UI redesign, after repeated
usability feedback, and periodically otherwise (for example monthly or per
release):

1. **Usage evidence:** Search fixture metadata for region kinds, statuses,
   review flags, and other optional states; list anything with zero or
   negligible use.
2. **Cold walkthrough:** Read one real screen at 80 and 120 columns without
   relying on memory; ask what each header, abbreviation, marker, and hint
   means.
3. **Deletion pass:** Propose at least one column, control, mode, or status to
   remove and check what would actually break. Treat “it exists and has a
   traceability row” as insufficient justification.
4. **Drift check:** Compare the keymap table, pane headers, `?` help, README,
   and behavior reference for stale names or removed commands.
5. **Record the outcome:** Add a short entry to the decision log below (or the
   changelog when an audit finds nothing to change) with evidence and any
   follow-up.

## Decision log

Newest first. Record design intent changes and simplification outcomes, not a
full inventory of current layout.

- **2027-01-02 — Lighter region marks and click-to-create:** removed the
  selected-region frame border because the yellow tint and label already mark
  selection while the border covered image evidence. Empty-area click in
  image focus now creates a 1×1 region (11 of 109 tracked regions are 1×1);
  dragging still creates larger regions, and a click that only moves focus from
  another pane does not create so mere navigation cannot modify the fixture.
- **2027-01-02 — Shared snapshot writer, separate UI:** the in-game report
  overlay and `snapshot_review` now share the fixture-writing/model layer
  (`SnapshotKind`, `write_review_json`, `write_new_snapshot`) and both stop
  writing the extra legacy `flags.json`/`approved` metadata; the overlay keeps
  its own layout/input/HUD and reuses only `review_ui` widgets, since their
  interaction contexts differ.
- **2027-01-02 — Keymap table owns all key routing:** pane-local list keys,
  help-panel navigation, and prompt keys moved into the command table with
  explicit focus/context gates; contextual hints and `?`/`--help` are derived
  from the same table, including complete grouped notes-editor, pane, mouse,
  help, and prompt sections. Key labels are tested against bound keys, the
  unused Shift-case notation was removed, and `^a` now requires an explicit
  `y` confirmation (with cancel via `n`/`Esc`/`^c`).
- **2027-01-02 — Per-snapshot undo for saves and approvals:** `^z` undoes
  successful `^s` saves and `^a` approvals on existing snapshots as well as
  note/region edits, restoring the previous snapshot files and pre-save
  draft/session. Histories are per-snapshot and preserved across switching, but
  never reach into another snapshot; they are in-memory only and lost on exit.
  Creating a new snapshot (`^s` on an in-memory `^k`/`^t` snapshot) is final,
  is not undoable, and clears that snapshot's draft history. `^d` still reverts
  only unsaved draft edits (and preserves saved-action undo).
- **2027-01-02 — Human notes stay freeform:** report filing and new-snapshot
  setup had generated title/map/capture-date/`Description`/`Flagged regions`
  wrappers inside `notes.md`. Removed those generators so `notes.md` contains
  only human text; snapshot metadata stays in the snapshot files and regions in
  `flags.json`/`review.json`. Migrated 64 legacy notes to plain descriptions
  (preserving existing appended reviewer notes); 3 already-plain notes were
  untouched.
- **2027-01-02 — Queue status colors and diff counts:** Queue statuses keep
  their full text labels but gain distinct foreground colors (green approved,
  amber changed, blue pending, red invalid); the current-row highlight still
  wins, so selection remains unambiguous. Added `CHARS` showing differing
  character cells between the primary reference and current render (matching
  the title/diff pane, `?` until background hydration). The default sidebar
  minimum width now fits the queue header at 80 columns.
- **2027-01-02 — Simplification audit:** Tracked fixtures showed 106 regions
  across 37 snapshots, all `bad`; zero use of legacy `linked_snapshot`/`note`/
  `reason`; 66 notes, 58 LLM analyses, 46 approvals, and 42 legacy `flags.json`
  files confirm the sidebar panes and approval state earn their space. Cold
  walkthrough fixes: `diff g0 k60` became `diff: gated N, known-bad K` (with
  `ignored I` when present); queue header `DRTY` became `DIRTY`; the drag help
  no longer says "create selected kind"; the color legend now appears only when
  regions exist; selection status is consistently `selected #N (pos/total)
  [x0,y0,x1,y1]` without the redundant `bad` kind. Deletion pass checked `REG`,
  `DIRTY`, and the LLM pane and kept them because each has real use. Updated
  stale open/solved/appended-note wording in `snapshots/README.md` and docs;
  follow-up: legacy `flags.json` files and unused region metadata fields still
  exist in fixtures.
- **2027-01-02 — Slim the design doc:** keep stable principles, checklist,
  audit practice, and decisions here; exact behavior/key/layout inventories
  belong in `SNAPSHOT_REVIEW.md`, the keymap table, and tests.
- **2027-01-02 — Collapse to one region kind:** `good` cutout regions had zero
  fixture usage and existed only to subtract rectangles from `bad` regions;
  removed the `g` toggle, masks, two-kind counts, and green labels. Regions use
  `#N` labels and one stable numbering sequence.
- **2027-01-02 — Remove current/reviewed marker columns:** the current row is
  already highlighted and the title shows position; “reviewed” only meant
  visited and did not reflect approval. Queue shows `ID STATUS REG DRTY`
  instead, and saved state stores only queue position.
- **2027-01-02 — Full status words:** `ok`/`CHG`/`unap`/`INV` were cryptic;
  `STATUS` now renders `approved`, `changed`, `pending`, or `invalid`.
- **2027-01-02 — `?` types in notes:** `?` opens help only outside notes
  focus; notes keep ordinary text entry and can reach help via `Tab`.
- **2027-01-02 — Table headers:** region and queue rows use aligned columns
  with fixed headers; headers stay pinned above scrollable rows.

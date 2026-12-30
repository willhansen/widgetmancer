# `snapshot_review` — workflow, state model, UI, and user stories

This is the behavioral/design reference for the snapshot review TUI. It is
currently implemented under the legacy name `snapshot_review`
(`crates/game/src/bin/snapshot_review.rs`); the target rename is
`snapshot_review` / `./snapshot-review` (see 4.1). It documents current
behavior: the CLI, state model, source-of-truth rules that keep regions and
notes in sync, screen anatomy and interaction model, user stories the tool
must support, and the places where the UI is still easy to get wrong. It
describes current behavior, not a roadmap; proposed changes are called out
explicitly in
[Design rationale, strengths, and improvement opportunities](#10-design-rationale-strengths-and-improvement-opportunities).

## Contents

- [1. Purpose and scope](#1-purpose-and-scope)
- [2. Architecture, data flow, and component boundaries](#2-architecture-data-flow-and-component-boundaries)
- [3. CLI](#3-cli)
- [4. Core vocabulary and state model](#4-core-vocabulary-and-state-model)
- [5. Screen anatomy and layout](#5-screen-anatomy-and-layout)
- [6. Interaction model](#6-interaction-model)
- [7. Approval confirmation and transaction](#7-approval-confirmation-and-transaction)
- [8. Workflows and user stories](#8-workflows-and-user-stories)
- [9. Sync invariants (must hold after any UI change)](#9-sync-invariants-must-hold-after-any-ui-change)
- [10. Design rationale, strengths, and improvement opportunities](#10-design-rationale-strengths-and-improvement-opportunities)
- [11. Verification](#11-verification)

---

## 1. Purpose and scope

`snapshot_review` is a terminal-only reviewer for two snapshot queues:

- **Open snapshots** (legacy `snapshots/`): review a filed capture (`screen.txt`)
  beside a fresh headless render of the working tree, write a freeform snapshot
  note (currently `notes.md`), and inspect capture flags.
- **Solved goldens**: review the approved reference against the current render,
  mark/annotate regions, and approve the current render with its committed
  regions (no required approval-note step).

Non-goals:

- It never runs the game loop or interactive game controls.
- It never moves snapshots between open and solved storage (currently
  `snapshots/` and `snapshots/solved/`).
- It never edits `flags.json`; capture flags are read-only evidence.
- It never edits `analysis.md`; LLM text is displayed but not human-approved.

The tool's hard promise is: **nothing the reviewer typed or marked is silently
lost, and every visible status/diff/count is derived from the same state that
approval will persist.**

### Queue modes: open snapshots vs solved goldens

The two queues are separate **entry points/queues over one fixture-review UI**,
not two separate tools:

| Queue | Motivation / intent | Corpus | Default focus | Commit capability |
|---|---|---|---|---|
| Open issues (default / `--all` / numeric target) | Triage/understand filed captures, compare against the current render, and record human snapshot notes/context | `snapshots/<number>/` | editor (snapshot note) | Snapshot note appends to `notes.md`; capture flags are read-only |
| Solved goldens (`goldens`) | Audit a solved fixture against its approved reference/candidate and maintain the golden baseline | `snapshots/solved/*` | image (regions/overlays) | Regions + approval approve the current render (archive + `approval.json` + `screen.txt`) |

They are separated because the **artifact of record and lifecycle** differ
(filed issue report vs approved golden snapshot), because solved fixtures gain
region/approval capabilities, and because default focus, queue discovery, and
persisted queue-state partitions differ by mode. The underlying review view is
shared: a solved fixture opened through a numeric target is still
golden-capable (region/approval controls are keyed by the fixture, not solely
by the entry mode).

#### Future simplification (proposed): one snapshot queue, snapshot-derived capabilities

The same model suggests collapsing the two modes into **one snapshot queue**
with launch presets and filters rather than separate queue implementations:

- **One queue over the snapshot store** containing both open/unsolved and
  solved/approved snapshots; each snapshot carries derived kind/capability
  (`open` vs `solved`/golden) and linked problems are shown alongside it.
- **Presets instead of modes**: default/`--open` for open issues,
  `goldens`/`--goldens` for solved goldens, `--all` or mixed targets for both;
  presets seed the queue filter but all use the same navigation/state logic.
- **Fixture-derived UI**: loading any fixture selects default focus (`solved` →
  image/regions, `open` → issue editor) and its available actions; title,
  queue row, and controls row derive from fixture capability. Region marking
  is useful for both kinds (see mixed-lifecycle notes below), while approval
  remains solved-only.
- **One reviewer state partition** keyed by issues root + fixture identity
  (`solved/0004`, `open/0022`) rather than a mode-specific state file; queue
  resume can then prefer fixture-owned review/approval flags (see 10.4 P1)
  with the state file as convenience only.
- **Queue overlay** gains a kind filter (`all`/`open`/`goldens`) alongside
  status filters (`review-needed`/`dirty`/`approved`) and text/name search;
  current/next/previous can cross the open/solved boundary.
- **Compatibility/risks**: keep `goldens` as a preset alias; ensure approval
  capabilities stay obvious from title/controls and cannot be triggered on
  open fixtures; update state-file migration (`open`/`golden` keys → one
  queue) and tests. The consolidation removes duplicate discovery/mode
  branches but makes queue filters/resume semantics more important.

#### Mixed-lifecycle fixtures in a unified queue

A unified queue must handle open issues that reveal work *during* review and
fixtures whose lifecycle changes over time, while keeping issue identity and
region semantics unambiguous:

- **One region model, usable at any time.** A region is always
  `bounds + status (good|bad|ignore) + optional note + optional linked_snapshot`.
  Drag creates a `bad` region by default, and notes/links can be added to any
  region at any time. There is no separate "note region" or "issue annotation"
  region type: "note" is optional metadata attached to a region, not a kind of
  region. On an open issue, regions are fixture-owned review-draft regions
  saved when leaving; on a solved fixture, approval commits the same region
  model into `approval.json` and makes it verification-effective. "Draft until
  approved" means not yet part of the approval manifest/verify gating—not
  unsaved or unusable. (Today regions are only creatable on solved fixtures and
  unapproved edits live in memory until approval/discard; the target design
  saves fixture drafts on leave and allows review regions on open fixtures.)
- **Status semantics stay consistent.** `bad` is the normal default for a
  marked problem; `good` is an affirmative checked-good annotation whose
  differences still fail; `ignore` excludes an area (see 4.3). There is no
  "note-only region" status.
- **Resolution outcome is structured, not a note or golden approval.** A note
  is documentation; writing a note does not mark an open issue fixed. If the
  tool tracks resolution, use an explicit outcome action/flag
  (`still reproduces` / `fixed-by-unrelated-change` / `other`). Derive factual
  hints only: current render equals capture (`diff == 0`) means `matches
  capture / still reproduces`; `diff > 0` means `changed since capture` (could
  be a fix, regression, or unrelated output—never auto-label `fixed`).
  Approving a golden reference is a different action: it approves the whole
  current render of a **solved** fixture (all visible differences and committed
  regions), which is not equivalent to saying one open issue was incidentally
  fixed while other visible issues may remain. Keep “resolve/solve open
  issue” distinct from “approve golden reference”; moving issues remains a
  current non-goal, so a resolution outcome/flag is advisory/handoff to the
  solve workflow.
- **Strong identity safety: no duplicate problems or snapshot copies.** A
  problem record must have one lifecycle state (never simultaneously open and
  solved), and a snapshot artifact must be stored once (multiple problems can
  reference the same snapshot without copying it). In the current co-located
  layout, the bundle id stands for both, so the same id must never exist in
  both `snapshots/<id>/` and `snapshots/solved/<id>/`. Startup discovery, loading,
  resolving numeric targets, and reload must check both locations and treat
  duplicates as a hard error listing both paths—refuse to load/edit/approve
  either until manually resolved; never auto-merge or silently choose one. If
  a solve/move action is added later, it must be an atomic rename with
  destination-absent preflight and locking, never a copy. Saved drafts travel
  with the snapshot/bundle or a uniqueness-checked stable identity; there is
  no supported duplicate-copy merge path.
- **Mutable fixture kind / reload.** Do not freeze kind/capabilities when
  constructing the queue. Re-evaluate kind/state on entering/leaving a fixture
  (or on refresh), handle moved/deleted fixtures gracefully by re-resolving
  identity (following an atomic move) or reporting missing fixtures, and never
  keep two live copies of one issue.
- **Saving outcome on leave.** Review regions, outcome flags, and notes are
  part of that fixture sub-session's atomic save when moving on; an open
  fixture whose render changed is not silently dropped or auto-solved.

### Information needs → presentation → actions

This needs-first analysis is the design check for the UI: every information
need the reviewer has should have a visible presentation and an achievable
action. Screen anatomy and the key map below are its implementation.

> **What to avoid:** do not treat this list as a feature inventory or assume
> existing controls are the requirements. Start from the user's questions and
> decisions, then judge whether the current presentation/action actually
> answers them; keep hierarchy, feedback, failure behavior, discoverability,
> and input constraints explicit so gaps and overloaded controls show up.

*Each need lists context/mode, presentation and hierarchy, action/input,
state/feedback, failure/guard behavior, and discoverability/constraints.*

**N1. Where am I in the queue, and what is left?** *(both modes)*
- **Presentation / hierarchy:** always-visible title position/status; modal
  queue rows with current/reviewed markers and filters.
- **Action / input:** `Ctrl+N`/`Ctrl+B` move; `Ctrl+O` queue; `f` cycles
  filters; `/` jumps; `j`/`k`/arrows select; `Enter` opens.
- **State / feedback:** advancing marks reviewed and saves queue state; current
  row highlighted; filter changes reset selection.
- **Failure / guard:** discovery/load errors abort before TUI; hidden dirty
  sessions are flagged and warn on quit; queues are partitioned by mode today.
- **Discoverability / constraints:** controls row shows `Ctrl+O`; modal line
  lists filter/jump keys; jump search is numeric-only.

**N2. What fixture/state is this?** *(both)*
- **Presentation / hierarchy:** always-visible title (`OPEN`/`SOLVED`, `ref=`,
  `approval=`); document header; queue summary line.
- **Action / input:** read title/header; `Ctrl+O` overview; `PgUp`/`PgDn`
  document.
- **State / feedback:** approval/edits refresh title, document, and queue from
  derived state.
- **Failure / guard:** `CHANGED`/`INVALID archive` labeled explicitly; missing
  archive never fakes approval.
- **Discoverability / constraints:** title always visible; document hidden
  below 80 columns/space limits; queue lines may truncate.

**N3. What changed, and against what?** *(both; golden emphasis)*
- **Presentation / hierarchy:** always-visible pane labels; reference/current/
  diff/candidate panes; shared crop; diff counts and candidate `Δ` in title.
- **Action / input:** compare visually; `Ctrl+R` toggles alternate when it
  exists; `m` toggles overlays; scroll document.
- **State / feedback:** `Ctrl+R` swaps active reference and updates labels/
  counts; overlays do not alter diff data.
- **Failure / guard:** `Ctrl+R` warns when no alternate differs; matching
  panes collapse.
- **Discoverability / constraints:** controls row shows keys; mouse gestures
  target current-render pane; tiny panes/terminals crop content.

**N4. What is the issue context/evidence?** *(both)*
- **Presentation / hierarchy:** contextual document pane on wide terminals:
  status/warnings, `notes.md`, golden region list, `analysis.md`; warning
  summary in notification row.
- **Action / input:** read; `PgUp`/`PgDn` scroll.
- **State / feedback:** document rebuilds after save/region/discard/approval;
  scroll clamps to content.
- **Failure / guard:** missing files render empty/absent; narrow terminals
  hide the document pane.
- **Discoverability / constraints:** `PgUp/Dn:doc` in controls; warnings can
  be hidden by a transient message or selected-region detail.

**N5. Which region is selected, and what does it mean?** *(solved today;
open annotations proposed for unified queue)*
- **Presentation / hierarchy:** overlay tint/labels/outline plus footer
  selected detail (contextual); region list in document; regions use the same
  status markers (`G`/`B`/`I`) on open and solved fixtures.
- **Action / input:** mouse click/drag create; `[`/`]` cycle; `g`/`b`/`i`
  status; `e` note/link; `x`/right-click delete.
- **State / feedback:** draft edits update title counts/`DIRTY(regions)` and
  document immediately; target fixture-owned drafts save on leave for open and
  unapproved solved fixtures.
- **Failure / guard:** no selection warns; invalid status/bounds rejected at
  approval; overlapping selection can hide a lower-precedence region;
  approval/verification effects unavailable until fixture is solved and
  approved.
- **Discoverability / constraints:** mouse-only creation by design; legend
  and controls row; drag preview visible when overlays are off; note/link are
  metadata on any region, not a separate region type.

**N6. What am I typing, and is it dirty?** *(both)*
- **Presentation / hierarchy:** editor border/cursor (contextual focus); title
  `DIRTY(note,regions)`; queue `DIRTY`; notification messages.
- **Action / input:** `Tab`/click editor; type; `Ctrl+S` appends snapshot note;
  region modal + `Ctrl+S` applies draft metadata.
- **State / feedback:** successful save clears note dirty and scrolls document
  to appended text; skipped save keeps text and notifies.
- **Failure / guard:** empty note/missing `notes.md` skips fail-soft; dirty
  navigation/quit warns two-press (currently discards on confirm); canceling a
  modal discards only its uncommitted field edits.
- **Discoverability / constraints:** current labels still split note fields
  (snapshot/region/legacy approval comment); target simplifies to freeform
  snapshot note + region metadata; `Ctrl+S` meaning depends on context;
  controls row reflects focus.

**N7. What will approval commit?** *(solved)*
- **Presentation / hierarchy:** on-demand modal: active reference,
  gated/known-bad/ignored counts, region counts, unsaved-snapshot-note
  warning; current implementation also shows a legacy optional approval-entry
  comment.
- **Action / input:** `Ctrl+G` open; `Ctrl+G` approve & next; `s` approve &
  stay; current legacy comment field uses `n` to edit; `Esc`/`Ctrl+P`/`Ctrl+C`
  cancel as appropriate. Target approval just confirms snapshot + regions.
- **State / feedback:** approval commits archive + manifest + `screen.txt`;
  refreshes state/diff/region baseline; clears region dirty and advances/stays.
- **Failure / guard:** failure keeps prompt open (with legacy comment);
  validation, rollback, and no-op re-approval guards; last fixture stays instead
  of advancing.
- **Discoverability / constraints:** only solved fixtures open prompt; current
  controls line changes only in legacy comment-edit submode; approval acts on
  snapshot, not a note.

**N8. How do I leave without losing work?** *(both)*
- **Presentation / hierarchy:** title/queue `DIRTY` markers; two-press
  warnings (current); target design saves each fixture sub-session on leave.
- **Action / input:** `Ctrl+N`/`Ctrl+B`; queue jump; `Ctrl+P`/`Ctrl+C`/`Esc`
  quit.
- **State / feedback:** current confirm discards current edits; target design
  finalizes/saves fixture work before switching; save/approval report success.
- **Failure / guard:** dirty guards cover visible/hidden sessions; current
  leave discards by default after warning.
- **Discoverability / constraints:** dirty text/warnings carry alternatives;
  current behavior conflicts with per-fixture save goal (P1 in 10.4).

**N9. How do I understand/recover stale, invalid, or failed data?** *(both)*
- **Presentation / hierarchy:** explicit `INVALID archive`/`CHANGED` labels;
  open-issue hint `matches capture / still reproduces` (diff == 0) vs `changed
  since capture` (diff > 0; not automatically "fixed"); error/warning
  notifications; persistent modal on approval failure.
- **Action / input:** read title/document/notification; retry approval; record
  explicit fixed/still-reproduces outcome action/flag + optional note; fix
  fixture/archive outside tool; cancel modal.
- **State / feedback:** state refresh after retry/success; outcome/annotation
  saved on leave; failed transaction preserves prior data.
- **Failure / guard:** missing/corrupt archive falls back without fake
  approval; invalid regions rejected before write; open issue not auto-solved;
  tiny terminals clip modal lines.
- **Discoverability / constraints:** labels visible in title/document/queue;
  notifications clear on next input; modal controls may clip.

### Audience and user roles

- **Human reviewer/author**: runs the tool to inspect open captures and solved
  goldens, writes human notes, marks/annotates regions, and approves goldens.
- **Maintainer/contributor**: relies on the tool's invariants and shared
  `snapshot::debug` classification so `snapshot_review` and `verify-issues` agree.
- **LLM/automation**: may produce `analysis.md` and fixture metadata, but never
  approves or overwrites human notes/regions through this tool.

### Success criteria

- A reviewer can tell, without opening files, what the active reference is,
  whether the current render differs, what is dirty, and what approval will
  write.
- Every visible status/count/pane is derived from the same state used by
  approval and `verify-issues`.
- Saving notes, editing regions, navigating, approving, and quitting never
  silently lose drafts or write partial approval data.
- Region marking is mouse-first by design; keyboard-only region creation is not
  required. Keyboard remains the primary path for notes, navigation, modals,
  and approval.
- **Each fixture-editing sub-session stands on its own.** Leaving any fixture
  (advance, previous, queue jump, or exit) must fully save that fixture's work
  before another fixture starts. A sweep may span many fixtures and be long,
  but there is no cross-fixture session artifact or end-of-sweep bulk save.
- One fixture within a sweep is short, so a crash/interruption may require
  redoing only the currently active fixture; every fixture already left is
  independently saved.

### Non-functional requirements

- **Safety/idempotence**: approval is transactional and re-approval of
  identical content is a no-op.
- **Terminal-only**: no GUI or game loop; works over SSH/pty with alternate
  screen and SGR mouse reporting where available.
- **Per-fixture atomic save on leave, not continuous autosave or a bulk
  end-of-session save**: each fixture-editing sub-session stands on its own.
  Moving off a fixture must fully persist its work durably for that fixture
  before moving on; a long sweep is just a sequence of independently saved
  fixture sub-sessions. Crash recovery of the fixture currently being edited
  is not a requirement because one fixture is short, and already-left fixtures
  are already saved.
- **Performance**: load/render each fixture once at startup; pane/diff work is
  bounded by the frame size and visible crop; rendering avoids redrawing when
  nothing changed.
- **Determinism**: visible-glyph comparison and region precedence are shared
  with verification, so fixture checks and the TUI cannot disagree.

---

## 2. Architecture, data flow, and component boundaries

### 2.1 Modules

| Component | Responsibility |
|---|---|
| `crates/game/src/bin/snapshot_review.rs` | CLI parsing, fixture discovery/loading, review state/session model, layout/rendering, input/modal handling, TUI event loop |
| `crates/game/src/review_ui.rs` | Shared terminal widgets: `TextBuffer`, soft-wrapped editor drawing/click mapping, glyph tinting, `Rect`, capture `Region`, and shared region styles/constants |
| `game::game::snapshot::debug` | Shared golden-region model/validation/classification, approval manifest read/write transaction, screen parsing/headless rendering, `verify-issues` |
| `terminal_rendering` | Glyph/screen-buffer types and colors used by capture/render buffers |

`snapshot_review` does not duplicate approval classification or verification
rules: both the TUI and `snapshot_tool verify-issues` call
`debug::classify_screen_square` with `GoldenRegion` values, and both approval
paths use the same transaction helper.

### 2.2 Data flow

1. **Load**: resolve open/golden queue → read `flags.json`, `notes.md`,
   `analysis.md`, `screen.txt` → render the current tree headlessly → load
   latest approval/archive/regions → build initial `IssueView`.
2. **View**: derive active reference, visible-glyph diff breakdown, pane
   composition/crop, overlays, title/document/notification/controls from the
   view plus per-session UI state.
3. **Edit**: mutate session/editor state or the fixture's draft
   `golden_regions`; refresh derived document/crop/diff/title as needed; dirty
   state is baseline comparison.
4. **Persist**:
   - snapshot note → append to `notes.md` immediately;
   - reviewed/queue state → JSON under user state dir;
   - regions (plus legacy approval-comment metadata) → only via approval
     transaction into `approval.json` (+ archive, and `screen.txt` for
     approve-current).
5. **Refresh**: approval reloads candidate/approval/regions/document and resets
   stale selection; failure leaves drafts and prompt intact.

## 3. CLI

```
snapshot_review [<NNNN|path>...] [--all] [--snapshots-dir DIR] [--fresh] [--help]
snapshot_review goldens [--snapshots-dir DIR] [--fresh]
```

- No target or `--all`: every open issue under `snapshots/` in numeric order.
- Explicit numeric/path targets: reviewed in order; numbers resolve open first,
  then `snapshots/solved/`, and may omit leading zeros.
- `goldens`: every solved golden snapshot for interactive approval review.
- `--fresh`: ignore saved queue position and reviewed markers. Otherwise state
  is stored under the user state directory keyed by canonical issues dir/mode.
- `--snapshots-dir DIR`: alternate base directory (also used by tests).


### CLI output and errors

- Loading errors (missing screen/game state, unparsable screen/flags, capture
  vs render dimension mismatch) abort startup with `error: ...` and failure
  exit code; fixtures are loaded before entering the alternate screen.
- Interactive save outcomes are printed on exit as `issue NNNN: appended ...`
  or `issue NNNN: no note` (open mode); `goldens` prints only appended notes.
  Open mode with no outcomes prints `cancelled; no notes`.
- Approval errors are shown in the TUI notification row; the approval prompt
  and approval prompt remain open for retry.

---

## 4. Core vocabulary and state model

### 4.1 Domain entities: snapshots, problems, regions, approval, notes

The current directory layout and CLI use "issue" for a bundle containing a
snapshot plus notes. That word conflates several things: **one snapshot may
exhibit multiple problems, and one problem may be represented by multiple
snapshots.** Keep the entities distinct:

| Entity | Definition | Identity / relationships |
|---|---|---|
| Snapshot / capture bundle | Recorded game state plus its rendered screen(s), input history, and snapshot-scoped review/approval data | Primary reviewed artifact; unique snapshot id/artifact; approved as a whole. One snapshot may show zero, one, or many problems |
| Problem (informal) | A defect/question the developer is tracking; problem notes can live informally anywhere (outside the tool too) | Not required to be a tool-owned record; may refer to 0..N snapshots; one snapshot may mention multiple problems |
| Region / annotation | Spatial mark on one snapshot's screen (`bounds`, `good`/`bad`/`ignore`, optional freeform note/link) | Owned by one snapshot; may mention problems or not; status/verification semantics belong to that snapshot's approval |
| Golden approval | Approval of one snapshot's current render as its golden reference (archive/manifest/regions) | Per snapshot, not per problem; approving a snapshot does **not** mean all problems visible in it are solved |
| Note (freeform) | Freeform text on a snapshot (currently bottom editor/`notes.md`) or optional metadata on a region; may mention problems or not | Not an entity/lifecycle and not a required approval step; no enforced problem-note vs snapshot-note taxonomy |

Current implementation conflates snapshot and issue-directory identity by
storing one `notes.md`/`analysis.md` beside one `snapshot/` directory and
using the directory name as both issue and snapshot id. Consequences:

- One snapshot with several problems cannot be represented cleanly without
  duplicating snapshot files; one problem with several snapshots cannot share
  one problem record—but problem tracking is informal, so the tool should not
  force a rigid problem-record system.
- Open/solved is problem lifecycle; approval/regions are snapshot-scoped. A
  golden snapshot may still be evidence for an open problem, and solving one
  problem in a multi-problem snapshot does not imply approving that snapshot.
- A snapshot should be stored once and reviewed/approved once even if notes
  mention several problems; regions link/mention problems optionally (current
  singular `linked_snapshot` is just an optional metadata field, not an enforced
  problem-record relation).
- Target direction: make snapshots the primary stored/reviewed artifact,
  keep approval/regions snapshot-owned, and keep notes freeform (snapshot note
  + optional region metadata). Problems remain informal concepts; any
  structured problem tracking can live elsewhere. Until migrated, the current
  directory bundle id must remain unique (see 9).

#### Snapshot naming migration (completed)

The tool and primary storage now use snapshot terminology:

- Binary/command/wrapper/test/doc renamed from `issue_review`/`issue-review`
  to `snapshot_review`/`snapshot-review`; CLI uses `--snapshots-dir` (legacy
  `--issues-dir` remains accepted as an alias); reviewer state lives under
  `snapshot_review/<hash>.json`.
- Directories renamed from `issues/` to `snapshots/` (`snapshots/<id>/`,
  `snapshots/solved/<id>/`). Snapshot note files are `notes.md` (loader/save
  still accept a legacy `issue.md` when that is the only file present). Existing
  fixture markdown content is historical and was not rewritten.
- Problem tracking remains informal elsewhere; snapshot notes are freeform and
  may mention any problems or none. No required problem-record schema is
  imposed.
- Future solve/move operations must still use checked moves/renames (never
  copying snapshot artifacts to create duplicates).

### 4.2 Fixtures and references

| Term | Meaning | Source of truth |
|---|---|---|
| Fixture / snapshot bundle | Current directory bundle under `snapshots/` or `snapshots/solved/` (currently named like an issue; may later be separated from problem reports) | directory containing `snapshot/game_state.json` |
| Open capture | Filed screen for an open issue | `snapshot/screen.txt` |
| Candidate | Committed `screen.txt` for a solved fixture | `snapshot/screen.txt` |
| Current | Fresh headless render of the working tree | rendered at load/approval time |
| Approved archive | Human-approved copy of a prior render | latest `approval.json` entry's `saved_copy` file under `approved/` |
| Primary reference | The default comparison side | open: `capture`; solved with valid archive: `approved`; solved without valid archive: `unapproved candidate` |
| Alternate reference | Optional second reference when it visibly differs | open: `last-approved`; solved: `candidate` |

Only **primary** and **alternate** references exist. There is no arbitrary
reference slot; `Ctrl+R` toggles primary vs alternate when an alternate exists.
All pane labels, title counts, diff breakdowns, and approval confirmation text
derive from the active reference object. `candidate Δ` is always candidate vs
the approved archive.

Comparison is a visible-glyph comparison: character plus fg/bg color.
`bg_transparent` is ignored because parsed `screen.txt` glyphs cannot carry it.

### 4.3 Approval state

Each solved fixture has one of four states derived from the latest manifest
entry and the committed candidate:

| State | Meaning |
|---|---|
| `unapproved` | no approval entry |
| `approved by <reviewer>` | candidate hash equals latest approval hash and archive validates |
| `CHANGED since <reviewer>` | candidate hash differs from latest approval |
| `INVALID archive (<reviewer>)` | approval exists but `saved_copy` is missing/corrupt/wrong-sized; never silently treated as approved |

Approval is a transaction (archive copy → manifest → optional `screen.txt`)
shared by CLI/TUI; invalid regions are rejected before any write. Approving
from the TUI always renders the current tree once, archives that render, and
updates `screen.txt`. Re-confirming identical content (same reviewer, note,
regions, screen) is a manifest no-op, even on a later date.

### 4.4 Regions

Golden regions are inclusive screen-square rectangles `[x0, y0, x1, y1]` with a
status and optional metadata.

| Region / area | Meaning | Verification behavior |
|---|---|---|
| none (outside regions) | No explicit annotation | Gated: differences fail verification |
| `good` | Affirmative annotation; checked good | Gated: differences still fail verification (same outcome as none, but explicit positive annotation) |
| `bad` | Known tolerated defect; link optional | Known-bad: differences do not fail and are counted as known-bad |
| `ignore` | Excluded/irrelevant area | Ignored: differences do not fail and are counted separately as ignored |

`ignore` is not the same as no region: no region gates differences and fails;
`ignore` suppresses the failure and marks the area as intentionally excluded.
`bad` also suppresses failure but records a known defect to track; overlap
precedence is `ignore` > `bad` > `good`. There is no "note-only region" type:
`note` and `linked_snapshot` are optional metadata on any region and can be
edited at any time; a note documents rationale, it does not change region
status. Regions carry a stable explicit 1-based `number`: the in-game
annotator assigns monotonic numbers (stored in `flags.json` and the note's
region list), and `snapshot_review` persists `number` in approval regions and
uses it for pane labels, warnings, document lists, and selected-region detail.
Deleting a region never renumbers existing regions; newly drawn regions take
the next number above the max current/historical number (deleted numbers are
not reused). Legacy flags/manifests without `number` fall back to positional
order on load.

Regions must have ordered inclusive bounds (`x0 <= x1`, `y0 <= y1`) and a valid
status; approval rejects invalid regions before writing. `linked_snapshot` is
optional and resolved against the issues root: numeric links are zero-padded to
four digits and checked as open first, then under `solved/`. Persistent
warnings flag unlinked `bad` regions, links to already-solved issues, and
missing links. `linked_snapshot` is currently a single optional problem link; the
domain model in 4.1 allows a region to relate to multiple problems/snapshots
over time, so many-to-many problem links are a schema direction. Region `note`
and `linked_snapshot` are editable in the review modal (`e`); `reason` is kept as
a read-only legacy field. The document pane
lists all draft regions with status, bounds, note, and link so per-region notes
stay visible instead of only appearing while a region is selected.

On solved fixtures, regions are review drafts until approval commits them to
`approval.json`; the target per-fixture save model persists drafts when leaving
and allows fixture-local review draft regions on open fixtures, without making
them verification-effective until the fixture is solved and approved. When
overlays are on, labels include a status marker (`1:G`, `2:B`, `3:I`) and
status-specific colors; the selected region has a bright outline; `ignore` is
visibly gray; capture flags remain magenta. Live drag previews are cyan and
stay visible even when overlays are off. Overlay tinting and diff
classification both follow `ignore` > `bad` > `good`, and the crop focuses on
golden regions as well as capture flags. Overlays toggle with `m`; a legend
appears in the notification row when no message/selection/warning is active.

### 4.5 Notes are freeform; approval is just approving a snapshot

There is no required note taxonomy and **no separate “approval note” concept**.
A note is freeform text attached to a snapshot or region; it may mention any
problems or none, and problem-tracking notes can live informally elsewhere.

What the current implementation happens to have (legacy/implementation
details, not design rules):

| Surface | Current behavior | Design treatment |
|---|---|---|
| Snapshot note | Bottom editor appends to `notes.md` under `## Appended note (<date>)` (`Ctrl+S`); currently labeled “issue note” | Rename to snapshot note/freeform text; mentions problems or not; no problem/snapshot taxonomy enforced |
| Region metadata | Region edit modal (`e`) edits optional freeform `note` + optional `linked_snapshot`; committed with region on approval | Just optional metadata on a region; no “note region” type; not a status/outcome |
| Legacy approval `note` field | `approval.json` entries may carry a `note` string from earlier CLI/TUI versions; current `Ctrl+G` prompt (`n`) preloads/edits it | Approval means approving the snapshot (current render + chosen regions); the legacy field is optional metadata kept for compatibility, not a required workflow step. Target UI can drop the distinct approval-note editing step |
| `analysis.md` | Read-only LLM-generated text shown in document pane | Not human-authored/approved; no lifecycle coupling |

“Draft until approval” for regions/region metadata means the edits are visible
and editable during review but become verification-effective only when
approval commits them to `approval.json` (the target per-fixture save model
also persists pending drafts on leave). Notes are commentary; they never mark
an open problem fixed, change region status, or replace approval.

### 4.6 Comparison breakdown and persisted reviewer state

- **Comparison breakdown** — gated / known-bad / ignored diffs, computed by the
  shared classifier in `snapshot::debug` and used identically by `verify-issues`
  and the TUI.

Queue position and reviewed markers live under the user state directory
(`$XDG_STATE_HOME` or `~/.local/state`, falling back to temp) at
`snapshot_review/<hash>.json`, keyed by a hash of canonical issues directory +
mode (`open`/`golden`). Keys use stable fixture identity (`solved/0004`,
`open/0022`), not queue index, so inserting fixtures does not shift reviewed
state. `--fresh` ignores loaded state. This state is only queue position and
reviewed marks; it never stores notes or regions. This is the current
implementation; the target per-fixture model (sections 10.2 and 10.4) treats
each fixture sub-session as self-contained and derives resume progress from
fixture-owned saved state rather than a session-level cursor.


### 4.7 On-disk data model

The current layout co-locates one problem report (`notes.md`, `analysis.md`)
with one snapshot bundle (`snapshot/...`); this is the conflation described in
4.1. Paths below use `<issue>` for the current directory bundle.

| Path (relative to fixture or state root) | Read/write | Notes |
|---|---|---|
| `<issue>/snapshot/game_state.json` | read | Required marker for discovery/resolution |
| `<issue>/snapshot/screen.txt` | read + approval writes (solved) | Open capture or solved candidate; ANSI screen text parsed to glyphs |
| `<issue>/snapshot/screen.pre-fix.txt` | not read by TUI | Used by `verify-issues` for two-sided regression checks |
| `<issue>/snapshot/approval.json` | read + approval writes | `{ "approvals": [ ... ] }`; latest entry is authoritative |
| `<issue>/snapshot/approved/screen-<hash>.txt` | read + approval writes | Archived copy of approved render; hash is 16-hex FNV-1a of screen text |
| `<issue>/notes.md` | read + snapshot-note append | Freeform snapshot notes; appended under dated heading (legacy filename/label) |
| `<issue>/analysis.md` | read only | LLM analysis, shown separately and not human-approved |
| `<issue>/flags.json` | read only | Optional capture flags; accepts `world`/`screen` and legacy `region`/`screen_region` pairs |
| `<state_dir>/snapshot_review/<hash>.json` | read/write on navigation/advance | Queue position (`current`) and `reviewed` map keyed by fixture identity |

Approval manifest entry shape:

```json
{
  "screen_hash": "0123456789abcdef",
  "reviewer": "user",
  "approved_at": "YYYY-MM-DD",
  "note": "legacy optional comment (not a required approval-note concept)",
  "saved_copy": "approved/screen-0123456789abcdef.txt",
  "regions": [
    {
      "bounds": [x0, y0, x1, y1],
      "number": 1,
      "status": "good | bad | ignore",
      "note": "optional",
      "linked_snapshot": "optional snapshot/problem link (legacy linked_issue read)",
      "reason": "legacy read-only field"
    }
  ]
}
```

Reviewer state shape is `{ "current": "solved/0004", "reviewed": {
"solved/0004": true, ... } }`; loading also accepts older `index` +
`reviewed`-array files. State I/O failures are silently ignored (best effort).

---

## 5. Screen anatomy and layout

```
row 0   Issue NNNN (pos/total) [SOLVED|OPEN | ref= | approval= | diff g/k/i |
                              candidate Δ | focus | regions g/b(u)/i |
                              overlay | DIRTY(...)]
row 1   pane labels
row 2.. image pane(s)                          | document pane (right, wide terminals)
        reference / candidate / current / diff | notes.md, warnings, golden regions,
                                                | analysis.md (scrollable)
...     ----------------------------------------
...     snapshot note editor (focus border + cursor)
row -2  notification / selected-region detail / region warnings or legend
row -1  context-sensitive controls row
```

### 5.1 Pane composition

- **Collapsed match**: if active reference and current are visibly identical,
  render one pane labeled `<ref> = current`.
- **Diff view**: otherwise render active reference, then current, then a diff
  pane highlighting changed cells by class. Diff pane title includes
  `gated/known-bad/ignored` counts.
- **Candidate pane**: shown only for solved fixtures whose active reference is
  `approved`, when the committed candidate differs from both the approved
  archive and the current render. Label includes `Δ<diff cells> vs approved`.
- **Shared crop**: all panes share one crop sized to the pane box (even width,
  left edge square-aligned), centered on the union of capture flags and golden
  regions, clamped to the frame. Layout chooses side-by-side vs stacked by
  whichever shows more frame area.
- **Mouse mapping**: pointer gestures map through the **current-render pane's**
  geometry/crop to screen squares, so region drag/click targets the working-tree
  view even when reference/current/diff panes are all visible.

### 5.2 Overlays

`m` toggles committed overlays in image focus. Capture flags are magenta.
Golden regions tint by status (`good` green, `bad` red, `ignore` gray), with
the selected region highlighted and outlined; live drag preview is cyan and
visible even when overlays are off. Labels are `N:G`, `N:B`, `N:I`; drag
preview uses `N+1:B`. Region labels are drawn above regions; stacked pane labels
must not be overwritten by separators. Legend appears in the notification row
when no warning/message/selection is active.

### 5.3 Document pane

Shown on terminals at least 80 columns wide when there is room for the image
panes and document column. Contents, top to bottom:

1. Status (open/solved), match/diff against primary reference, approval state,
   approval detail.
2. Region warnings (if any).
3. `=== HUMAN NOTES (notes.md) ===` with raw `notes.md`.
4. `=== GOLDEN REGIONS (draft until approval) ===` listing each region's
   status, bounds, note, and link.
5. `=== LLM ANALYSIS (analysis.md — not human-approved) ===` if present.

The document is cached per fixture and rebuilt after note save, region
create/delete/status/metadata change, discard, and approval. Scroll offset is
clamped whenever content changes. `PageUp`/`PageDown` scroll it (half terminal
height per page).

### 5.4 Notification and controls rows

- Row `height-2`: transient message (info/success/warning/error colors), else
  selected-region detail (`region # status [bounds] issue=... note=...`), else
  persistent region warnings or (solved + overlays on) the legend. A transient
  message or selection detail can temporarily hide persistent warnings; the
  document pane still shows them.
- Row `height-1`: always-visible context controls for mode + focus.

Modals draw on top and clip to the terminal; their controls line states the
active submode. Only one modal is active at a time; `Esc`'s meaning can depend
on whether the approval prompt is in note-editing mode.


### 5.5 Layout thresholds and title fields

- **Rows**: title at row 0, pane labels at row 1, panes from row 2. Snapshot-note
  editor height is `clamp(term_height / 3, 4..=12)` capped at
  `term_height - 2`; notification and controls occupy the last two rows.
- **Document pane**: requires `term_width >= 80`, non-empty document, height
  >= 3, and at least 40 columns left for images. Width is
  `clamp(term_width / 3, 24..=60)`; otherwise images get the full width.
- **Panes**: side-by-side vs stacked is chosen by larger visible frame area;
  pane width is even for two-column square alignment. Crop width/height never
  exceed the frame; left crop edge is even-aligned.
- **Scrolling**: `PageUp`/`PageDown` move by half the terminal height, clamped
  to wrapped document length.
- **Title fields**: issue number and queue position; `OPEN`/`SOLVED`; active
  reference label; approval state label; gated/known-bad/ignored counts;
  candidate delta (`ΔN` or `Δ-`); focus (`image`/`note`); region counts
  `g{good} b{bad}(u{unlinked}) i{ignore}`; overlay `on/off`; and
  `clean`/`DIRTY(note,regions)`.

---

## 6. Interaction model

### 6.1 Modes and focus

- **Mode**: `open` (default sweep or explicit targets) vs `golden` (`goldens`
  subcommand, all solved). A solved fixture opened through a numeric target is
  still golden-capable.
- **Focus**: `image` (regions/overlays/panes) vs `editor` (snapshot note).
  Golden review starts on `image`; open review starts on `editor`. `Tab` or
  clicking a pane sets focus; the editor border/cursor shows editor focus.
- **Modals block normal keys**: approval prompt → region edit modal → queue
  overlay, checked in that order.

### 6.2 Key map

**Global (no modal)**

| Key | Action |
|---|---|
| `Ctrl+S` | append snapshot note to `notes.md` and stay; empty/missing file skips without clearing editor |
| `Ctrl+N` | next fixture (guards dirty note/region edits; exits after last) |
| `Ctrl+B` | previous fixture (guards dirty edits; restores session incl. selected region) |
| `Ctrl+G` | open approval confirmation (solved only) |
| `Ctrl+R` | toggle alternate reference when it differs |
| `Ctrl+O` | open queue overlay |
| `Ctrl+P` / `Ctrl+C` / `Esc` | quit, or two-press discard-and-quit when dirty |
| `Tab` | toggle image/editor focus |
| `PageUp` / `PageDown` | scroll document |

**Image focus**

| Key | Scope | Action |
|---|---|---|
| click region / drag | solved | select existing region / drag-create a `bad` region |
| `g` / `b` / `i` | solved | mark selected region good/bad/ignore |
| `x` / `Backspace` / `Delete` | solved | remove selected region |
| right-click | solved | remove the effective region under pointer |
| `[` / `]` | solved | cycle selected region |
| `e` | solved | open region note/link modal |
| `m` | open + solved | toggle overlays |

**Editor focus**: printable keys edit the snapshot note (soft-wrapped; click
positions cursor); arrows/Home/End navigate visual rows.

**Approval prompt**

| Key | Action |
|---|---|
| `Ctrl+G` | approve current render & advance (stays without discarding snapshot note on last fixture); while editing the note, exits editing and approves & next |
| `s` | approve current render & stay |
| `n` | current legacy behavior: edit optional approval-entry comment (printable keys append; `Esc`/`Ctrl+S` finish editing; `Ctrl+G` approves & next); target approval just confirms snapshot |
| `Esc` | cancel prompt when not editing the legacy comment; while editing it, finish editing only |
| `Ctrl+P` / `Ctrl+C` | cancel prompt in either mode |

**Region edit modal**

| Key | Action |
|---|---|
| printable | edit active field (region note or linked issue) |
| `Tab` | switch note/link field |
| `Ctrl+S` | apply both fields to the draft region (committed only on approval) |
| `Esc`/`Ctrl+P`/`Ctrl+C` | cancel modal without applying |

**Queue overlay**

| Key | Action |
|---|---|
| `f` | cycle filter `all` → `review-needed` → `dirty` → `approved` |
| `/` | jump search by issue number (`Enter` jump, `Esc` cancel search, `Ctrl+P`/`Ctrl+C` close overlay) |
| `Up`/`k`, `Down`/`j` | move selection |
| `Enter` | open selected fixture |
| `Esc`/`Ctrl+P`/`Ctrl+C` | close overlay |

`review-needed` means approval state is not `Approved` (includes
`ChangedSince`/`InvalidArchive`). `dirty` means draft regions differ from
baseline or any session has an unsaved snapshot note. Queue lines show current
marker, reviewed marker, position, number, open/solved, primary reference,
approval state, primary diff total, region count, and `DIRTY`.

### 6.3 Dirty state and guards

Dirty state is tracked independently for:

- **snapshot note**: editor text differs from its baseline;
- **regions**: draft `golden_regions` differ from persisted baseline.

The title always shows `clean` or `DIRTY(...)`, listing `note`, `regions`, or
`note,regions` as applicable. Semantics:

- Saving an snapshot note clears note dirty (editor emptied) and refreshes/scrolls
  the document to the appended text.
- `Ctrl+S` appends; it does not advance and does not clear a skipped save.
- `Ctrl+N`/`Ctrl+B` guard the current fixture's note/region edits with a
  two-press warning and discard current edits on confirmation; edits kept in
  other queue sessions are preserved across jumps.
- Approval success commits region edits and clears region dirty; an unsaved
  snapshot note stays dirty on approve-&-stay, and is discarded on approve-&-next
  only when advancing (warning shown; last fixture keeps it).
- Quitting guards both visible and hidden session edits; confirming discards
  all drafts and exits.
- Modal cancellation discards only that modal's uncommitted field edits.


### 6.4 Input and terminal constraints

- Keyboard is sufficient for notes, navigation, queue commands, region status/
  deletion/metadata, and approval. **Creating a region is mouse-only by design**
  (drag in the image pane); keyboard bounds entry/resize is intentionally not
  required.
- Mouse clicks/drags use SGR mouse reporting (`MouseTerminal`); drag payloads
  map terminal cells through the current-render pane's crop to screen squares.
- Clicking the editor focuses it and maps the click cursor through soft-wrapped
  visual rows. Clicking the image pane focuses image mode.
- Modals render on top of normal panes and clip at terminal bounds; on very
  small terminals only the top lines of a modal may be visible.

---

## 7. Approval confirmation and transaction

`Ctrl+G` opens a modal to approve the snapshot's current render (with the
current draft regions). There is **no required approval-note concept**:
approving is just approving the snapshot. The modal shows active reference,
gated/known-bad/ignored breakdown, region counts, and unsaved-snapshot-note
warning when applicable. The current implementation also carries a legacy
optional `note` field in `approval.json` (preloaded from the latest entry,
edited with `n` when present); it is kept for compatibility/manifest metadata,
not as a separate workflow object. Re-confirming identical content (same
reviewer, legacy note, regions, screen) is a manifest no-op instead of
appending a duplicate entry, even on a later date. `Ctrl+G` approves & advances
(or stays on the last fixture without discarding the unsaved snapshot note);
`s` approves & stays. In the current legacy comment submode, `Esc`/`Ctrl+S`
finish editing or `Ctrl+P`/`Ctrl+C` cancel; otherwise `Esc`/`Ctrl+P`/`Ctrl+C`
cancel the prompt.

`snapshot::debug` provides one shared transaction used by CLI and TUI:

1. Accept the rendered output (the TUI/CLI approve path renders once; the
   record path uses `screen.txt`), validate/parse it, and validate regions.
2. Write archived copy `approved/screen-<hash>.txt` (verify existing content if
   hash exists) via temp + sync + rename.
3. Append a manifest entry and commit `approval.json` via temp + sync + rename
   (skip the manifest write when the entry is an identical re-confirmation).
4. For TUI approve-current, commit `screen.txt` last via temp + sync + rename.
5. On ordinary error, restore previous manifest/screen and clean temps; on
   crash ordering guarantees no lost approval (candidate may lag and load as
   `ChangedSince`).
6. Refresh derived approval/reference/document/region baseline; failure leaves
   dirty edits intact and does not advance.


### 7.1 Failure and empty states

| Condition | Behavior |
|---|---|
| Fixture load fails (missing/unparsable screen, missing state, dimension mismatch, bad flags JSON) | Abort startup with error; no writes |
| No open issues / no solved goldens | Error exit (`no open issues to review` / `no solved golden snapshots found`) |
| `approval.json` absent | `unapproved` state; no archive; regions empty |
| Archive missing/unreadable/wrong dims | `INVALID archive (<reviewer>)`; archived reference unavailable; falls back to unapproved candidate with explicit callout |
| Approval or region-validation failure | Error notification; approval prompt and draft note stay open; no advance; transaction rolls back ordinary failures |
| Empty snapshot note or missing `notes.md` | Save skipped (`issue NNNN: no note`); typed editor content preserved |
| No capture flags / missing `flags.json` | Treated as zero capture flags (not an error) |
| No selected region for status/edit/delete | Warning notification; no mutation |
| Tiny terminal | Layout collapses/hides panes/document as needed; draw stays within bounds; modal content may clip |
| Duplicate snapshot-bundle/problem id in both open and solved (target safety invariant) | Hard error listing both paths; refuse to load/edit/approve either until manually resolved; never auto-merge or treat as two copies |

**Known robustness gap:** loading an archived copy validates that it parses
and matches dimensions, but does not re-hash the archived text against the
manifest/`saved_copy` hash before treating it as an approved reference.

---

## 8. Workflows and user stories

### US1 — Review an open issue and save a note

As a reviewer sweeping open issues, I want to see the filed capture beside the
current render, type a note, save it, and move on.

Flow: start in editor focus → type note → `Ctrl+S` appends dated section to
`notes.md`, clears editor, keeps me on the fixture and scrolls document to show
the note → `Ctrl+N` advances.

Acceptance:
- Empty note or missing `notes.md` writes nothing and leaves typed text in the
  editor.
- Saved note appears immediately in the document pane without restarting.
- `Ctrl+N` exits after the last fixture; each saved note is reported in the
  exit summary.

### US2 — Compare a golden against its references

As a golden reviewer, I need to know what the current tree changed relative to
the approved reference and committed candidate.

Flow: `./snapshot-review goldens` → see primary reference (`approved` or
`unapproved candidate`), current/diff panes when changed, candidate pane when
it diverges from both → `Ctrl+R` toggles alternate when available → panes are
cropped around capture flags and golden regions.

Acceptance:
- Identical reference/current collapses to one pane.
- Title, document, diff pane, and approval prompt all report the same
  gated/known-bad/ignored breakdown and candidate delta.
- `Ctrl+R` only toggles when an alternate actually differs.

### US3 — Mark and annotate golden regions

As a reviewer, I want to mark tolerated defects or ignored areas with notes
and issue links before approving.

Flow: image focus → drag to create a `bad` region → click or `[`/`]` select →
`g`/`b`/`i` set status → `e` opens region modal → type region note, `Tab` to
linked issue → `Ctrl+S` applies to draft → document pane updates immediately →
`x`/right-click removes selected/clicked region.

Acceptance:
- New regions are draft-only; the title shows `DIRTY(regions)` while the draft
  differs from the approved region baseline.
- Region labels show number + status marker; selected region is outlined;
  overlap precedence `ignore > bad > good` applies to tint, click target, and
  diff classification identically.
- Region notes/links and warnings are visible in the document pane and
  refreshed after every region mutation.
- Invalid region status/bounds cannot be approved.

### US4 — Approve a changed golden snapshot

As a reviewer, I want to approve the current render as the new golden snapshot
(with its regions/optional notes already recorded on the snapshot/regions).

Flow: `Ctrl+G` opens approval confirmation with active reference and current
diff/region counts → `Ctrl+G` approves & next (or `s` approves & stay). The
current implementation also supports editing a legacy optional approval-entry
comment (`n`); the target workflow simply approves the snapshot.

Acceptance:
- Approval writes archived copy, manifest entry, and updated `screen.txt`
  transactionally; view refreshes approval state/diffs/region baseline.
- Identical re-confirmation is a no-op (no duplicate manifest entry, no blanked
  legacy comment), including across dates.
- Failed approval keeps prompt open for retry.
- Unsaved snapshot note warning appears only when advancing will actually discard
  it; last fixture keeps it.

### US5 — Edit metadata then approve

As a reviewer, I want region note/link edits to survive approval and show up in
the stored manifest.

Flow: edit region modal → `Ctrl+S` applies to draft → `Ctrl+G` → approve.
Acceptance: manifest region objects contain the edited note/link; after
refresh the draft/baseline match, dirty clears, and document reflects the
persisted regions.

### US6 — Navigate with `Ctrl+N` / `Ctrl+B`

As a reviewer, I want next/previous to preserve per-fixture work and restore my
place.

Flow: select region/scroll document/type note → move to another fixture →
`Ctrl+B` returns.

Acceptance: selected region, overlay state, alternate reference, document
scroll, and unsaved session note restore; dirty edits prompt before being
discarded; edits hidden in other sessions still guard quit.

### US7 — Use the queue overlay and resume later

As a reviewer, I want to filter fixtures, jump by issue number, and resume
where I left off.

Flow: `Ctrl+O` → `f` filter → `/` type number → `Enter` jump; later restart
without `--fresh` resumes position and reviewed marks.

Acceptance: filters are computed from current draft/approval state; queue lines
show dirty/approval/diff/region summary; state survives fixture insertion;
`--fresh` ignores saved position/marks.

### US8 — Quit safely with unsaved work

As a reviewer, I want a clear confirmation before discarding notes or regions.

Flow: `Ctrl+P`/`Ctrl+C`/`Esc` with dirty current or hidden session edits → first
press warns → second press discards drafts and exits. Clean exit leaves
unrelated modal cancellation unchanged.

Acceptance: no dirty state is silently discarded; save (`Ctrl+S`) or approve
(`Ctrl+G`) are offered as alternatives in the warning.

### US9 — Recover from stale/invalid approval data

As a reviewer, I want broken archives or stale approvals labeled explicitly.

Flow: open fixture with missing/corrupt archive → `INVALID archive` label;
candidate differs from archive → `CHANGED since ...`; open fixture with prior
approval can toggle `last-approved`.

Acceptance: invalid archive never yields a fake approved reference; status,
document, and queue agree on the state.

---

## 9. Sync invariants (must hold after any UI change)

1. **One state = one derivation.** Title, document, queue lines, diff pane,
   overlay tint, approval prompt, and persisted approval all read the same
   `IssueView` fields (`golden_regions` draft, active reference, approval
   state, current render). No ad-hoc duplicate counts or shadow flags.
2. **Region mutations refresh derived views.** Any create/delete/status/meta
   edit/approval/discard rebuilds that fixture's document and clamps scroll;
   discarding all edits rebuilds every fixture, including inactive sessions.
3. **Region selection belongs to the session.** Navigating away/back restores
   selection; deleting/approving clears stale selection; all selected indices
   are validated before use.
4. **Baselines define dirty.** Note dirty compares editor vs note baseline;
   region dirty compares draft vs approval-loaded baseline. Approval reloads
   the region baseline from disk; the snapshot-note baseline clears only on save
   or discard (an unsaved snapshot note stays dirty across approve-&-stay).
5. **Notes are freeform; approval is not a note.** Snapshot notes are
   freeform commentary (currently written only to `notes.md`); they do not
   determine region status, problem state, or approval. Region metadata and any
   legacy approval-entry comment become verification/manifest-effective only
   through approval; target fixture-local draft saves keep pending drafts
   separate from `approval.json`.
6. **Guards cover visible and hidden work.** Moving guards the current
   fixture's drafts and preserves other sessions' drafts; quitting guards both
   visible and hidden drafts; modal cancel only abandons that modal's field
   edits.
7. **Approval is atomic and idempotent.** Validate → archive → manifest →
   `screen.txt`; failure restores prior state; identical re-approval is a no-op.
8. **Reference semantics are derived.** Primary/alternate labels and diff
   breakdowns always come from the active reference object, never stale pane
   state; mouse mapping uses the current-render pane geometry.
9. **No duplicate problem records or snapshot copies (safety).** A problem has
   one lifecycle state; a snapshot artifact exists once and may be linked from
   many problems. In the current co-located layout, the bundle id must exist
   in at most one of open/solved; discovery/load/resolve/reload reject
   duplicates as a hard error and never auto-merge or pick silently. Any
   future solve/move uses atomic rename with destination-absent preflight and
   locking, never a copy; saved drafts travel with the fixture/stable id.

---

## 10. Design rationale, strengths, and improvement opportunities

### 10.1 Current strengths worth preserving

- Contextual controls row reflects mode + focus; notification row is separate.
- Collapsed identical panes avoid visual noise; one shared crop keeps
  reference/current/diff spatially comparable.
- Draft-vs-persisted separation + explicit `DIRTY(...)` makes approval
  consequences visible.
- Region status colors/markers, selected outline, and legend match the in-game
  report overlay.
- Shared `snapshot::debug` classifier and transactional approval keep the TUI
  and verification aligned.

### 10.2 Key design decisions and tradeoffs

| Decision | Rationale | Cost / tradeoff |
|---|---|---|
| Regions are uncommitted review drafts until approval | Prevents partial/unreviewed regions from changing verification; notes/links remain editable metadata on any region at any time; approval is the verification commit point | Pending drafts must be saved fixture-locally on leave (target); current implementation only supports regions on solved fixtures and keeps unapproved edits in memory |
| Freeform notes; no typed note system or approval-note concept | A note on a snapshot/region may mention problems or not; problem notes can remain informal elsewhere; approval is approving the snapshot, not writing a note | Current implementation has over-split note fields (`notes.md`, region note, legacy approval-entry comment) and context-dependent `Ctrl+S`; target unifies/removes redundant approval-note UI |
| Primary/alternate reference model instead of arbitrary comparison slots | Keeps labels/counts/approval semantics unambiguous and derivable | Cannot compare two arbitrary historical archives; only latest approved/current/candidate |
| Approval transaction renders once and updates `screen.txt` last | Crash ordering never loses a recorded approval; candidate lag is detectable as `CHANGED` | Approval always rewrites `screen.txt`; archive hash/content verification should be strict |
| Approval approves snapshot + current regions; idempotent re-approval | Approval needs no separate note concept; repeated confirms must not duplicate manifest entries | Legacy manifest `note` field remains for compatibility and needs read/preload/display handling without treating it as a required workflow step |
| Queue position/reviewed marks persisted outside fixtures (current implementation) | Keeps repo clean and avoids touching issue directories for UI state | Unsaved drafts are process-only; resume depends on state-dir cursor rather than fixture truth |
| Each fixture-editing sub-session is independent and fully saved on leave (target design) | Keeps fixture work self-contained, avoids a cross-fixture session/bulk-save artifact, and bounds crash loss to the active fixture | Requires durable per-fixture finalization and an explicit leave decision for unapproved drafts |
| Resume progress from fixture-owned review state, e.g. skip fixtures already human-approved on the current commit (proposed) | Natural resume after restart or fixture changes; no stale session cursor | Requires commit/revision identity in approval metadata (manifest currently has no commit field) and a policy for dirty working trees |
| Two-press dirty guards discard in place (current implementation) | Simple guard with minimal modal UI; no hidden file writes | Conflicts with the save-on-navigation requirement: moving currently discards current drafts except approval/snapshot-note save; needs revision (see 10.4) |
| Mouse-first region marking | Fast spatial annotation directly on the rendered frame; no need for terminal-keyboard bounds entry | Region creation cannot be completed on terminals without mouse support; accepted tradeoff |
| Strong identity invariant: no duplicate problems or snapshot copies | Prevents ambiguity between an open issue and a solved golden of the same id and removes open/solved merge conflicts | Current co-located bundle layout conflates problem and snapshot ids; requires duplicate checks everywhere, atomic moves if added, and legacy duplicates become hard errors |
| Separate snapshot identity from problem/report identity (target model) | One snapshot can show multiple problems and one problem can span multiple snapshots; keeps approval/regions snapshot-scoped and lifecycle/notes problem-scoped | Larger schema/UX migration: explicit snapshot↔problem links, queue/display joins, region links many-to-many; current CLI/directories are bundle-centric |
| Rename tool and issue bundles to snapshot_review/snapshots; notes stay freeform | Names match the reviewed artifact (snapshot); problems remain informal concepts and notes may mention them or not | Broad path/CLI/doc migration (binary/wrapper/`--snapshots-dir`/`snapshots/`/`notes.md`); must preserve aliases and avoid copying snapshot artifacts |

### 10.3 Current complexity risks (watch in future changes)

1. **Note surfaces are over-split in the current implementation**: `notes.md`
   editor, region metadata, and legacy approval-entry comment all look like
   “notes.” Target model has just freeform snapshot note + optional region
   metadata; approval is approving the snapshot. Avoid introducing a typed
   note taxonomy.
2. **`Ctrl+S` has context-specific meanings**: append snapshot note (normal
   editor), apply region metadata draft (region modal), finish legacy
   approval-comment editing (current approval prompt submode). Keep the active
   controls line explicit; remove legacy submode in target.
3. **Approve & next does not always advance**: on the last fixture it approves
   & stays (there is no next fixture; this also preserves any unsaved issue
   note). Consider making the action label dynamic if this remains confusing.
4. **Leaving a fixture currently discards drafts** on confirmed
   `Ctrl+N`/`Ctrl+B` and on approve & next for an unsaved snapshot note. The
   save-on-navigation requirement in section 10.4 supersedes this: preserve
   drafts when moving on instead of warning then discarding.
5. **Overlapping regions**: precedence decides tint/click/diff, but `[`/`]`
   cycles every region including a lower-precedence region hidden under
   another. Consider cycling only effective regions or marking hidden selected
   regions explicitly.
6. **Modal submodes**: legacy approval-comment editing and queue search have
   nested edit states; keep `Esc` vs cancel vs finish hints consistent and
   avoid adding more nested modes without a visible mode line.
7. **Legacy/duplicated manifests**: the UI always trusts the latest entry;
   prefer fixing write paths (idempotent transactions) and avoid silent
   heuristic repair of old entries in the UI.
8. **Small terminals**: panes collapse/stack and modals clip; any new status
   line must degrade without hiding the active modal's controls.

### 10.4 Proposed tool design improvements (not current behavior)

Prioritized ideas for future iterations; none of these are implemented in the
current tool.

| Priority | Problem | Proposed design |
|---|---|---|
| P1 | Leaving a fixture can discard drafts (`Ctrl+N`/`Ctrl+B` two-press discard; queue jumps keep drafts only in memory; approve & next discards an unsaved snapshot note). This conflicts with "once I've moved on, work is saved" across a potentially long multi-snapshot sweep | Make each snapshot-editing sub-session self-contained: before switching, fully save that snapshot's work (snapshot note finalization and approval/fixture-owned draft for regions) into that snapshot's own storage. Do not rely on a cross-snapshot session draft or bulk end-of-sweep save; require an explicit discard decision if work is not being saved. |
| P1 | Approve & next does not always advance and can discard an unsaved snapshot note | Make leaving save/finalize the pending snapshot note and region draft instead of discarding it; compute the action label dynamically (`Approve & stay` on last fixture). |
| P1 | Resume progress currently relies on saved queue position/reviewed marks, which can drift from fixture truth | Add a review flag/filter that skips fixtures already human-approved on the current commit so a new run naturally resumes where the last saved fixture left off. Record commit/revision identity in approval metadata (or derive it from current render + approval) and define dirty-worktree behavior. |
| P1 | Nothing currently enforces that the same issue id cannot exist in both open and solved (`resolve_issue_dir` picks open first; explicit paths could load both); no move workflow exists | Enforce strong uniqueness invariant across discovery/loading/resolving/reload: detect duplicates in both `snapshots/<id>` and `snapshots/solved/<id>`, abort loading/editing/approval with both paths listed, never auto-merge; add tests. Any future solve/move must be an atomic rename with destination-absent preflight/lock, never copy. |
| Done | Problem and snapshot were conflated as one directory bundle; tool/paths used issue naming | Renamed tool/paths (`snapshot_review`/`snapshot-review`, `snapshots/`, `notes.md`, `--snapshots-dir` with legacy `--issues-dir` alias); snapshots are primary artifacts, regions/approval snapshot-owned, notes freeform, problems informal elsewhere. Snapshot/problem many-to-many modeling remains a design topic, not a required problem-record schema. |
| P2 | Approval prompt summarizes only counts, so accidental region changes are easy to miss | Add a pending-change review block (added/removed/status-changed regions and region note/link changes) before committing; approval itself should just approve the snapshot |
| P2 | No undo for region edits/discards; two-press discard is irreversible | Add per-fixture undo stack for region mutations (create/delete/status/metadata); combine with draft save so leaving/returning is non-destructive |
| P2 | Archive integrity/trust gap | Validate archived copy content hash against manifest `saved_copy`/`screen_hash` and reject mismatches as `INVALID archive`; add test coverage |
| P2 | Overlapping region selection can target lower-precedence hidden region | Default selection/cycling to effective regions (or mark hidden selections explicitly in the list/footer) and add a region-list picker |
| P2 | Open issue may be changed by an unrelated fix during a sweep (capture no longer matches current) or still reproduce, but tool has no resolution outcome/close path | Show factual status: `matches capture / still reproduces` when diff == 0, `changed since capture` when diff > 0 (never auto-claim fixed); allow saving an explicit outcome action/flag (not a note; notes stay commentary) + optional note; define solve/move handoff (or opt-in atomic move if non-goal changes); do not conflate with approving a solved golden |
| P2 | Region marking is tightly coupled to golden approval; an open issue discovered to need a region has nowhere to save it | Allow the same region model (bounds/status/note/link; default `bad`) as fixture-owned review drafts on open issues, saved on leave; approval/verification semantics remain solved-only, and if the issue is solved the draft moves with the fixture (atomic move under the uniqueness invariant) |
| P3 | Approval history is stored but not browsable; legacy duplicates/blank notes obscure prior context | Add an approval-history modal (reviewer/date/note/regions/hash) and surface anomalies/legacy entries read-only |
| P3 | Queue search only jumps numeric issue numbers; only four fixed filters | Add text search over number/descriptive name/status, combined with the per-fixture approval/review flag filters |
| Done | Region labels used positional 1..N indices and renumbered when regions were deleted | Regions now carry persisted stable 1-based `number` fields in flags/manifests; delete/redraw never renumbers existing regions or reuses deleted numbers; legacy data falls back to positional numbering on load. |
| P3 | Small terminals clip modals without indicating hidden content | Add compact modal pagination/scroll or a minimum-size notice; keep essential confirmation controls pinned |
| P3 | Open/golden entry modes duplicate discovery/state partitioning while sharing one review view | Consolidate into one snapshot queue with snapshot-derived capabilities and presets/filters (`open`, `goldens`, `review needed`, `approved`, `still reproduces`, `changed since capture`), re-evaluating mutable fixture kind on entry/leave, as described in the future-simplification subsection above |

Explicitly not planned based on reviewer workflow expectations:

- **Keyboard-only region creation/resize**: mouse drag is the expected region
  marking workflow; no keyboard fallback is required.
- **Crash-safe/continuous autosave of the current fixture**: one issue is
  short, so redoing the single active fixture after an interruption is
  acceptable. A sweep may span many issues and be long, but the save boundary
  is leaving each issue (persisting that fixture's sub-session on its own), not
  saving on every edit.
- **Cross-fixture session draft or end-of-sweep bulk save**: each
  fixture-editing sub-session stands on its own and must be fully saved before
  moving to the next fixture; there is no session-wide work artifact to flush
  at the end.

### 10.5 Design-review status of proposals

The proposals below are reviewed against the current model and reviewer
workflow constraints; “refine” means do not implement as currently worded,
and “reconsider” means it may conflict with the snapshot/problem split.

| Proposal | Verdict | Review notes / required refinement |
|---|---|---|
| Save each snapshot sub-session fully on leave; no cross-snapshot session draft | Keep, refine | Highest priority. Define exactly what is saved and where: snapshot note (`notes.md`/future rename), region drafts, and any outcome metadata. Save should be atomic and a save failure must block navigation (never silently leave with lost work); clarify whether snapshot notes auto-append or are draft files. |
| Approve & next saves rather than discards; dynamic last-snapshot label | Keep, refine | Depends on save-on-leave storage above; approval should commit snapshot + regions, not a note. |
| Resume by skipping snapshots already human-approved on the current commit | Refine | Manifest has no commit field; dirty worktrees, rebases/merges, and reviewed-but-not-approved snapshots need definition. Prefer a fixture-owned review/outcome flag or explicit completion predicate (approval + commit/dirty-tree fingerprint or render hash), not solely “approved”. |
| Hard-error duplicate open/solved ids; atomic rename-only move | Keep, refine | Keep snapshot identity unique and refuse duplicate copies. First settle whether `open`/`solved` describes a problem lifecycle or snapshot approval state (current `snapshots/solved` conflates both); if snapshots are stored once independently of problem lifecycle, moving snapshots may disappear. Add lock/preflight and cross-path duplicate tests. |
| Rename tool/paths to `snapshot_review`/`snapshots`; freeform notes; no approval-note concept | Keep | Good direction, but stage it as a compatibility migration: binary/wrapper/`--snapshots-dir`/`snapshots/`/`notes.md`/state paths/tests/docs and `verify-issues` references. Keep legacy `approval.json.note` read-compatible but remove it from the required approval workflow. |
| Snapshot identity separate from informal problem notes | Keep | Do not introduce a required problem-record schema; problems can live informally elsewhere. Snapshots may mention several problems in freeform notes; approval/regions stay snapshot-owned. |
| Pending-change review block in approval prompt | Keep | Summary should show region add/remove/status changes and metadata changes; keep approval itself a simple snapshot approval. |
| Undo stack for region edits/discards | Keep, lower priority | Most valuable once draft save-on-leave exists; coordinate undo with save boundary; no undo for committed approvals. |
| Validate archived copy content hash | Keep, raise priority | Concrete integrity gap; also validate `saved_copy` stays within the fixture archive directory and matches manifest hash/filename; add corrupt-same-size test. |
| Effective-region selection for overlaps | Keep | Default selection/cycling to visible effective region + region list picker for hidden/lower-precedence edits. |
| Open-snapshot region drafts using same region model | Refine | Semantics are good (default `bad`, optional note/link, no separate annotation type), but requires fixture-owned draft storage and must not make drafts verification-effective; defer until draft save model is defined. |
| Explicit resolution outcome + solve/move handoff for open snapshots | Reconsider/defer | Risks re-conflating snapshot review with problem lifecycle. Keep tool observations factual (`matches capture/still reproduces` vs `changed since capture`); leave “fixed/dismissed” problem tracking informal or to a future problem store. A solve/move action also conflicts with the current never-moves-snapshots non-goal and the open/solved axis ambiguity; decide scope before building. |
| Approval history, text search, small-terminal modal handling | Defer/keep | Useful after core save/identity/rename work; small-terminal modal clipping is a safety issue for approvals. (Stable region numbers are now implemented.) |
| Unified snapshot queue with presets/filters | Keep, sequence later | Valuable simplification, but only after deciding the snapshot-vs-problem lifecycle axis, renaming, and self-contained save model; otherwise it merges uncertain state/capability semantics. |

**Decision blocker to settle first:** define the lifecycle axes explicitly—what
does `open`/`solved` belong to (problem report vs snapshot review/approval), and
whether an approved golden snapshot can still be linked to an open problem?
Everything else (duplicate guard, resume flag, unified queue, solve handoff,
directory naming) depends on that answer.


### 10.6 Confirmed snapshot, region, note, and approval model

Final simplified model:

- **Default plane is golden.** A snapshot's screen is golden everywhere by
  default. Only **bad regions** (previously in-game flags, unified into the
  same snapshot region model) are stored/verdict-bearing; there is no
  `ignore` status and no stored affirmative `good` verdict. Regions are
  numbered stably (deleting/redrawing never renumbers or reuses numbers); notes
  refer to those numbers as evidence.
- **Notes are freeform** snapshot text (appended/edited via the snapshot note
  editor). A snapshot may have notes mentioning any problems/regions or none;
  notes are not approval states and do not encode “fixed”. Problems remain
  informal elsewhere.
- **Good overlay regions sit one level above bad regions**, acting like
  selection/mask regions over the bad region layer. They are unnumbered
  geometry (not note-referenced regions):
  - Effective bad = union(bad regions) − union(good overlay regions).
  - A good overlay partially masks overlapping bad area; if it fully covers a
    bad region, that bad region is deleted (and empty/redundant cutouts are
    cleaned up).
  - Overlays over no bad area are no-ops/unneeded.
  - Classification: effective bad cells are tolerated known-bad differences
    (option A); everything outside is golden/gated and differences there fail
    verification.
- **`approved` boolean flag replaces `non_visible_issue`.** Per-snapshot
  checkbox/side control, default `false`.
  - It automatically flips to `true` when the snapshot has **no regions and no
    note** (all-good default); adding a region or note leaves/keeps it `false`
    until the reviewer explicitly toggles it true.
  - When a snapshot is saved/submitted with `approved == true`, it is written/
    moved into `snapshots/solved/`; with `approved == false`, it stays under
    `snapshots/` (open). Moving uses atomic rename with destination-absent
    preflight and lock under the one-snapshot-one-location invariant.
  - Visual diff/comparison/annotation works regardless of the flag; approved
    is snapshot lifecycle/approval state. Submitting/approving accepts all
    regions outside effective bad as golden and records bad regions as
    known-bad exceptions.
- **No auto-save on leave; drafts are in-memory.** Leaving a snapshot may
  offer a save/discard prompt (discarding is allowed) but does not
  automatically write changes. Unsubmitted (including newly created) snapshots
  are **not written to files** until submitted/saved. Switching away from a
  snapshot within the running interface keeps its regions/text in memory for
  resumption; the user can clear/discard those drafts. On program exit, any
  unsubmitted in-memory work is lost (acceptable). Submitted snapshots/tools
  write their files under `snapshots/` or `snapshots/solved/` according to the
  approved flag.
- **Existing approved-reference/archive mechanics remain** for submitted
  solved snapshots: archived `screen.txt`/approved copy/hash + manifest regions
  define future diffs and `verify-issues` gating. Self-snapshots are
  screenshots and do not reconstruct/diff against game renders.

### 10.7 Snapshot creation and in-memory resume stack

Two snapshot creation kinds are supported from the review interface:

1. **Game-render snapshot:** new open snapshot using the source snapshot's
   copied `game_state.json`/`input_history.json` and the current headless
   render as `snapshot/screen.txt`, plus a fresh snapshot note template. It is
   held in memory as an unsubmitted snapshot until saved/submitted; on submit
   it is written to `snapshots/<next-id>/` (or `snapshots/solved/` if
   `approved == true`).
2. **Snapshot-reviewer self-snapshot:** best-effort simple capture of the
   reviewer's terminal screen for annotation with regions/notes; no
   reconstructive comparison/current-render diff for now. The screenshot
   artifact and kind marker are saved with the snapshot on submit; it is
   single-pane and annotation-only/visual (no game render/verify diff).

Queue behavior for either kind:

- The queue is generated in memory at snapshot-review start in default order.
- Creating a new snapshot `S` from current `C` with next `N` inserts `S` next,
  moves current `C` immediately behind `S` (keeping its in-memory draft/state
  for resumption, without auto-writing files), and advances the cursor to `S`:

  ```
  before:  ... P, C, N ...
  after:   ... P, S, C, N ...
  cursor:                    ^ S
  ```

- Repeated creation nests as a resume stack: `... S2, S, C, N ...`.
- Queue order/resume stack is **not persisted**; a crash/interruption returns
  to default ordering on next open. In-memory unsubmitted snapshots/drafts
  vanish on exit.
- Save/submit current work explicitly if you want it written before program
  exit; optional leave prompt can offer save/discard, never silent autosave.

### 10.8 Implemented interaction notes and remaining details

Implemented:

- **Save/discard UX:** navigation keeps in-memory drafts without autosave;
  quitting with dirty visible/hidden work opens a prompt (`s` save current &
  quit, `d` discard all & quit, `Esc` stay); `Ctrl+D` clears the current
  in-memory draft.
- **Cutout editing:** right-drag adds good overlays; left-drag interior moves
  a selected bad region/cutout, left-drag border resizes it; middle-click on a
  masked area removes that cutout; middle-click/x/Delete removes the selected
  region/cutout; `u` undoes region geometry edits; full-cover normalization
  cleans up bad regions and redundant cutouts.
- **Self-snapshots:** terminal screenshot saved as `screen.txt` with
  `review.json.kind = "self_snapshot"` and no `game_state.json`;
  solved self-snapshots are discoverable in `snapshots/solved/`; region mapping
  remains best-effort using the shared two-column square convention.
- **Save/move robustness:** new snapshot directories are staged in a temp dir
  with atomic file writes/sync before rename; existing file writes use
  temp+sync+rename; moves check destinations; saves hold a PID lock file.
  Stale lock recovery checks whether the recorded PID is still alive (a dead
  PID or aged corrupt/empty lock is removed); a live holder blocks concurrent
  saves.
- **Unified storage/migration:** in-game report filing writes
  `snapshot/review.json` with unified bad regions + approved flag alongside
  legacy `flags.json`; loaders prefer review/approval regions and migrate
  legacy `flags.json`/`ignore` to numbered bad regions.

Remaining polish:

- Old `Ctrl+G` approval-prompt/approval-note legacy modal still exists for
  compatibility alongside the new approved-flag/`Ctrl+S` workflow; remove when
  no callers depend on it.
- Self-snapshot coordinate mapping is best-effort two-column squares rather
  than dedicated terminal-cell geometry; preview/scaling polish remains.
- Cutout geometry editing supports add/move/resize/delete/undo; merging
  overlapping cutouts into one rectangle is not optimized.

## 11. Verification

- **Unit tests** (`snapshot_review.rs`, `snapshot.rs`): state/approval loading,
  reference labels and candidate delta, region precedence/validation/metadata,
  dirty guards, session restore, document refresh/scroll clamp, approval
  idempotency, queue filters.
- **PTY tests** (`crates/game/tests/snapshot_review_tui.rs`): note typing/save
  flow, mouse-drag region creation and persistence through approval, region
  metadata + approve-stay, approve & next last-fixture note preservation, and
  previous-fixture navigation.
- **Approval/transaction tests** (`snapshot.rs`): archive validation, invalid
  region rejection, rollback/ordering behavior, and no-op re-approval.
- **Fixture check**: `./snapshot-tool verify-issues` must pass (shared
  classifier/gating semantics).
- **Workspace check**: `cargo test --workspace --features game/debug-tools`
  must pass.

### 11.1 Story coverage map

| Story | Primary invariants | Representative tests |
|---|---|---|
| US1 open issue + note | 5, 6 | `note_appends_...`, `empty_note_is_skipped...`, `default_sweep_appends_a_note...` |
| US2 golden references/panes | 1, 8 | `title_reference_and_candidate_delta...`, `panels_share_one_crop_size`, `stacked_pane_labels...` |
| US3 regions/annotation | 1, 2, 3 | `golden_mode_drag_creates_and_edits_regions`, `region_edit_modal_edits_note_and_link`, `overlay_tint_follows...`, `golden_review_mouse_drag_creates_a_persisted_region` |
| US4 approval + note | 4, 7 | `reapproving_unchanged_snapshot...`, `golden_review_region_metadata_and_approve_stay`, `approval_failure_keeps_prompt_and_note` |
| US5 metadata then approve | 2, 4, 5 | `region_edit_modal_edits_note_and_link`, `golden_review_region_metadata_and_approve_stay` |
| US6 navigation | 3, 4, 6 | `navigation_restores_selected_region_from_session`, `previous_returns_to_the_previous_golden` |
| US7 queue/resume | 1, 4 | `queue_overlay_opens_and_filters`, `saved_state_tracks_reviewed_fixtures_by_identity`, `queue_entry_reports_primary_diff_and_note_dirty` |
| US8 dirty quit/guards | 6 | `dirty_guard_blocks_next_until_confirmed`, `quit_guards_dirty_edits_in_other_sessions`, `approving_last_golden_keeps_unsaved_note_for_saving` |
| US9 stale/invalid approval | 1, 7 | `approval_fields_report_unapproved_and_changed_approved_copy`, `missing_archived_copy_is_reported_as_invalid_archive`, `issue_link_warnings_resolve...` |

### 11.2 Document maintenance

- Sections 1–9 and the current-behavior tables in 11 are normative for the
  tool as implemented; section 10.4 contains proposals only.
- Update this document in the same change as any behavior, keybinding, on-disk
  schema, layout threshold, or approval-state change.
- For any UI/state change, add a regression test that fails on the parent
  revision and update the story coverage map if a user story's coverage moves.

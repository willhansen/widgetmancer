# `issue_review` — workflow, state model, UI, and user stories

This is the design/planning reference for the standalone `issue_review` TUI
(`crates/game/src/bin/issue_review.rs`). It documents the CLI, the state model,
the source-of-truth rules that keep regions and notes in sync, the screen
anatomy and interaction model, the user stories the tool must support, and the
places where the UI is still easy to get wrong.

---

## 1. Purpose and scope

`issue_review` is a terminal-only reviewer for two queues:

- **Open issues**: review a filed capture (`screen.txt`) beside a fresh headless
  render of the working tree, write a human note into `issue.md`, and inspect
  capture flags.
- **Solved goldens**: review the approved reference against the current render,
  mark/annotate regions, and approve the current render with an optional
  approval note and committed regions.

Non-goals:

- It never runs the game loop or interactive game controls.
- It never moves issues between `issues/` and `issues/solved/`.
- It never edits `flags.json`; capture flags are read-only evidence.
- It never edits `analysis.md`; LLM text is displayed but not human-approved.

The tool's hard promise is: **nothing the reviewer typed or marked is silently
lost, and every visible status/diff/count is derived from the same state that
approval will persist.**

---

## 2. CLI

```
issue_review [<NNNN|path>...] [--all] [--issues-dir DIR] [--fresh] [--help]
issue_review goldens [--issues-dir DIR] [--fresh]
```

- No target or `--all`: every open issue under `issues/` in numeric order.
- Explicit numeric/path targets: reviewed in order; numbers resolve open first,
  then `issues/solved/`, and may omit leading zeros.
- `goldens`: every solved golden snapshot for interactive approval review.
- `--fresh`: ignore saved queue position and reviewed markers. Otherwise state
  is stored under the user state directory keyed by canonical issues dir/mode.
- `--issues-dir DIR`: alternate base directory (also used by tests).

---

## 3. Core vocabulary and state model

### 3.1 Fixtures and references

| Term | Meaning | Source of truth |
|---|---|---|
| Fixture | One issue directory under `issues/` or `issues/solved/` | directory containing `snapshot/game_state.json` |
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

### 3.2 Approval state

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

### 3.3 Regions

Golden regions are inclusive screen-square rectangles `[x0, y0, x1, y1]` with a
status and optional metadata.

| Region | Meaning | Verification behavior |
|---|---|---|
| `good` | Affirmative annotation; checked good | Differences remain gated and fail |
| `bad` | Known tolerated defect; link optional | Reported known-bad, does not fail |
| `ignore` | Excluded/irrelevant area | Ignored and counted separately |

Overlap precedence is `ignore` > `bad` > `good`. Regions have normalized ordered
inclusive bounds and validated status; invalid regions are rejected before
approval. `linked_issue` is optional; persistent warnings flag unlinked `bad`
regions, missing links, and linked issues that are already solved. Region
`note` and `linked_issue` are editable in the review modal (`e`); `reason` is
kept as a read-only legacy field. The document pane lists all draft regions
with status, bounds, note, and link so per-region notes stay visible instead of
only appearing while a region is selected.

Regions are draft-only until approval. Labels include a status marker
(`1:G`, `2:B`, `3:I`) and status-specific colors; the selected region has a
bright outline; `ignore` is visibly gray; capture flags remain magenta and live
drag previews cyan (visible even when overlays are off). Overlay tinting and
diff classification both follow `ignore` > `bad` > `good`, and the crop focuses
on golden regions as well as capture flags. Overlays toggle with `m`; a legend
appears in the notification row when no warning/detail is active.

Linked issues are resolved against the issues root: numeric links are
zero-padded to four digits and checked as open first, then under `solved/`.
Warnings flag unlinked `bad` regions, links to already-solved issues, and
missing links.

### 3.4 Three kinds of note

The word "note" appears in three distinct lives. The UI must label them
explicitly so reviewers do not put text in the wrong one:

| Note | Where edited | Persistence | Lifecycle |
|---|---|---|---|
| **Issue note** | bottom editor pane | appended to `issue.md` under `## Appended note (<date>)` | saved immediately with `Ctrl+S`, stays on fixture |
| **Approval note** | `Ctrl+G` approval prompt (`n` to edit) | `approval.json` entry | draft until approval; preloaded from latest approval |
| **Region note/link** | region edit modal (`e`) | `approval.json` region object | draft until approval; `Ctrl+S` applies to draft |

`analysis.md` is a fourth text block, but read-only and clearly labeled as
LLM output not human-approved.

### 3.5 Comparison breakdown and persisted reviewer state

- **Comparison breakdown** — gated / known-bad / ignored diffs, computed by the
  shared classifier in `snapshot::debug` and used identically by `verify-issues`
  and the TUI.

Queue position and reviewed markers live under the user state directory
(`$XDG_STATE_HOME` or `~/.local/state`, falling back to temp), keyed by a hash
of canonical issues directory + mode (`open`/`golden`). Keys use stable fixture
identity (`solved/0004`, `open/0022`), not queue index, so inserting fixtures
does not shift reviewed state. `--fresh` ignores loaded state. This state is
only queue position/reviewed marks; it never stores notes or regions.

---

## 4. Screen anatomy and layout

```
row 0   Issue NNNN (pos/total) [SOLVED|OPEN | ref= | approval= | diff g/k/i |
                              candidate Δ | focus | regions g/b(u)/i |
                              overlay | DIRTY(...)]
row 1   pane labels
row 2.. image pane(s)                          | document pane (right, wide terminals)
        reference / candidate / current / diff | issue.md, warnings, golden regions,
                                                | analysis.md (scrollable)
...     ----------------------------------------
...     issue note editor (focus border + cursor)
row -2  notification / selected-region detail / region warnings or legend
row -1  context-sensitive controls row
```

### 4.1 Pane composition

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

### 4.2 Overlays

`m` toggles committed overlays in image focus. Capture flags are magenta.
Golden regions tint by status (`good` green, `bad` red, `ignore` gray), with
the selected region highlighted and outlined; live drag preview is cyan and
visible even when overlays are off. Labels are `N:G`, `N:B`, `N:I`; drag
preview uses `N+1:B`. Region labels are drawn above regions; stacked pane labels
must not be overwritten by separators. Legend appears in the notification row
when no warning/message/selection is active.

### 4.3 Document pane

Shown on terminals at least 80 columns wide when there is room for the image
panes and document column. Contents, top to bottom:

1. Status (open/solved), match/diff against primary reference, approval state,
   approval detail.
2. Region warnings (if any).
3. `=== HUMAN NOTES (issue.md) ===` with raw `issue.md`.
4. `=== GOLDEN REGIONS (draft until approval) ===` listing each region's
   status, bounds, note, and link.
5. `=== LLM ANALYSIS (analysis.md — not human-approved) ===` if present.

The document is cached per fixture and rebuilt after note save, region
create/delete/status/metadata change, discard, and approval. Scroll offset is
clamped whenever content changes. `PageUp`/`PageDown` scroll it (half terminal
height per page).

### 4.4 Notification and controls rows

- Row `height-2`: transient message (info/success/warning/error colors), else
  selected-region detail (`region # status [bounds] issue=... note=...`), else
  persistent region warnings or the solved overlay legend.
- Row `height-1`: always-visible context controls for mode + focus.

Modals draw on top and clip to the terminal; their controls line states the
active submode.

---

## 5. Interaction model

### 5.1 Modes and focus

- **Mode**: `open` (default sweep or explicit targets) vs `golden` (`goldens`
  subcommand, all solved). A solved fixture opened through a numeric target is
  still golden-capable.
- **Focus**: `image` (regions/overlays/panes) vs `editor` (issue note).
  Golden review starts on `image`; open review starts on `editor`. `Tab` or
  clicking a pane sets focus; the editor border/cursor shows editor focus.
- **Modals block normal keys**: approval prompt → region edit modal → queue
  overlay, checked in that order.

### 5.2 Key map

**Global (no modal)**

| Key | Action |
|---|---|
| `Ctrl+S` | append issue note to `issue.md` and stay; empty/missing file skips without clearing editor |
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

**Editor focus**: printable keys edit the issue note (soft-wrapped; click
positions cursor); arrows/Home/End navigate visual rows.

**Approval prompt**

| Key | Action |
|---|---|
| `Ctrl+G` | approve current render & advance (stays without discarding issue note on last fixture) |
| `s` | approve current render & stay |
| `n` | enter approval-note editing (printable keys append; `Esc`/`Ctrl+S` finish editing; `Ctrl+G` approves & next; `Ctrl+P`/`Ctrl+C` cancel prompt) |
| `Esc` | cancel prompt when not editing the note |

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
baseline or any session has an unsaved issue note. Queue lines show current
marker, reviewed marker, position, number, open/solved, primary reference,
approval state, primary diff total, region count, and `DIRTY`.

### 5.3 Dirty state and guards

Dirty state is tracked independently for:

- **issue note**: editor text differs from its baseline;
- **regions**: draft `golden_regions` differ from persisted baseline.

The title always shows `clean` or `DIRTY(note,regions)`. Semantics:

- Saving an issue note clears note dirty (editor emptied) and refreshes/scrolls
  the document to the appended text.
- `Ctrl+S` appends; it does not advance and does not clear a skipped save.
- `Ctrl+N`/`Ctrl+B` guard the current fixture's note/region edits with a
  two-press warning and discard current edits on confirmation; edits kept in
  other queue sessions are preserved across jumps.
- Approval success commits region edits and clears region dirty; an unsaved
  issue note stays dirty on approve-&-stay, and is discarded on approve-&-next
  only when advancing (warning shown; last fixture keeps it).
- Quitting guards both visible and hidden session edits; confirming discards
  all drafts and exits.
- Modal cancellation discards only that modal's uncommitted field edits.

---

## 6. Approval confirmation and transaction

First `Ctrl+G` opens a modal showing active reference, gated/known-bad/ignored
breakdown, region counts, optional approval note (`n` to edit), and unsaved-note
warning. The approval note is preloaded from the latest approval entry so
re-confirming preserves it; an identical re-confirmation is a no-op instead of
appending a duplicate manifest entry. `Ctrl+G` approves & advances (or stays on
the last fixture without discarding the unsaved note); `s` approves & stays;
`Esc`/`Ctrl+P`/`Ctrl+C` cancels.

`snapshot::debug` provides one shared transaction used by CLI and TUI:

1. Render once, validate/parse output, validate regions.
2. Write archived copy `approved/screen-<hash>.txt` (verify existing content if
   hash exists) via temp + sync + rename.
3. Append manifest entry and commit `approval.json` via temp + sync + rename.
4. For TUI approve-current, commit `screen.txt` last via temp + sync + rename.
5. On ordinary error, restore previous manifest/screen and clean temps; on
   crash ordering guarantees no lost approval (candidate may lag and load as
   `ChangedSince`).
6. Refresh derived approval/reference/document/region baseline; failure leaves
   dirty edits intact and does not advance.

---

## 7. Workflows and user stories

### US1 — Review an open issue and save a note

As a reviewer sweeping open issues, I want to see the filed capture beside the
current render, type a note, save it, and move on.

Flow: start in editor focus → type note → `Ctrl+S` appends dated section to
`issue.md`, clears editor, keeps me on the fixture and scrolls document to show
the note → `Ctrl+N` advances.

Acceptance:
- Empty note or missing `issue.md` writes nothing and leaves typed text in the
  editor.
- Saved note appears immediately in the document pane without restarting.
- `Ctrl+N` exits after the last fixture; each saved note is reported in the
  exit summary.

### US2 — Compare a golden against its references

As a golden reviewer, I need to know what the current tree changed relative to
the approved reference and committed candidate.

Flow: `./issue-review goldens` → see primary reference (`approved` or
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
- New regions are draft-only; title shows `DIRTY(regions)` until approval.
- Region labels show number + status marker; selected region is outlined;
  overlap precedence `ignore > bad > good` applies to tint, click target, and
  diff classification identically.
- Region notes/links and warnings are visible in the document pane and
  refreshed after every region mutation.
- Invalid region status/bounds cannot be approved.

### US4 — Approve a changed golden with an approval note

As a reviewer, I want to approve the current render as the new golden while
recording why in an approval note.

Flow: `Ctrl+G` opens prompt preloaded with latest approval note and current
diff/region counts → `n` edits approval note → `Ctrl+G` approves & next (or `s`
approves & stay).

Acceptance:
- Approval writes archived copy, manifest entry, and updated `screen.txt`
  transactionally; view refreshes approval state/diffs/region baseline.
- Identical re-confirmation is a no-op (no duplicate manifest entry, no blanked
  note), including across dates.
- Failed approval keeps prompt and draft note open for retry.
- Unsaved issue note warning appears only when advancing will actually discard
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

## 8. Sync invariants (must hold after any UI change)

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
   region dirty compares draft vs approval-loaded baseline; after approval both
   derived baselines are reloaded from disk.
5. **Notes never share a hidden channel.** Issue note writes only `issue.md`;
   approval note and region metadata only reach disk through approval; labels
   and controls state which note/context is active.
6. **Guards cover visible and hidden work.** Moving or quitting must consider
   unsaved note/region drafts across sessions; modal cancel only abandons that
   modal's field edits.
7. **Approval is atomic and idempotent.** Validate → archive → manifest →
   `screen.txt`; failure restores prior state; identical re-approval is a no-op.
8. **Reference semantics are derived.** Primary/alternate labels and diff
   breakdowns always come from the active reference object, never stale pane
   state; mouse mapping uses the current-render pane geometry.

---

## 9. UI design principles and complexity risks

Current UI strengths worth preserving:

- Contextual controls row reflects mode + focus; notification row is separate.
- Collapsed identical panes avoid visual noise; one shared crop keeps
  reference/current/diff spatially comparable.
- Draft-vs-persisted separation + explicit `DIRTY(...)` makes approval
  consequences visible.
- Region status colors/markers, selected outline, and legend match the in-game
  report overlay.

Places that remain easy to make unintuitive (watch these in future changes):

1. **Three note surfaces** use the same word "note". Always say **issue note**,
   **approval note**, or **region note**, and show where each is saved.
2. **`Ctrl+S` has context-specific meanings**: append issue note (normal
   editor), apply region metadata draft (region modal), finish approval-note
   editing (approval prompt submode). Keep the active controls line explicit.
3. **Approve & next does not always advance**: on the last fixture it stays to
   preserve an unsaved issue note; labels/warnings must describe the actual
   outcome. Consider making the action label dynamic if this remains confusing.
4. **Unsaved issue note + approve & next** currently warns and discards on
   advance. If reviewers still lose notes, prefer blocking advance until the
   issue note is saved/discarded rather than adding more warning text.
5. **Overlapping regions**: precedence decides tint/click/diff, but `[`/`]`
   cycles every region including a lower-precedence region hidden under
   another. Consider cycling only effective regions or marking hidden selected
   regions explicitly.
6. **Modal submodes**: approval note and queue search have nested edit states;
   keep `Esc` vs cancel vs finish hints consistent and avoid adding more
   nested modes without a visible mode line.
7. **Legacy/duplicated manifests**: the UI always trusts the latest entry;
   prefer fixing write paths (idempotent transactions) and avoid silent
   heuristic repair of old entries in the UI.
8. **Small terminals**: panes collapse/stack and modals clip; any new status
   line must degrade without hiding the active modal's controls.

---

## 10. Verification

- **Unit tests** (`issue_review.rs`, `snapshot.rs`): state/approval loading,
  reference labels and candidate delta, region precedence/validation/metadata,
  dirty guards, session restore, document refresh/scroll clamp, approval
  idempotency, queue filters.
- **PTY tests** (`crates/game/tests/issue_review_tui.rs`): note typing/save
  flow, mouse-drag region creation/persistence, region metadata + approve-stay,
  approve & next last-fixture note preservation, previous-fixture navigation.
- **Fixture check**: `./snapshot-tool verify-issues` must pass (shared
  classifier/gating semantics).
- **Workspace check**: `cargo test --workspace --features game/debug-tools`
  must pass.

For any UI/state change, add a regression test that fails on the parent
revision and update this document if the interaction model changes.

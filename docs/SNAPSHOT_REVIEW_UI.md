# `snapshot_review` UI design

This document is the design rationale and requirements-to-UI traceability model
for the review TUI: it connects user information/command priorities to the
UI's information architecture (IA), hierarchy, interaction rationale, visual
rules, and design boundaries. [`SNAPSHOT_REVIEW.md`](SNAPSHOT_REVIEW.md) is the
source of truth for exact behavior, key bindings, layout thresholds, and
verification. Update the behavior reference first when behavior changes; change
this file only when the design intent changes.

## Goals and Non-Goals

Goals:

- Answer the reviewer's core questions (location, match, context, regions,
  explanation, finish) with minimal navigation, in a few seconds per snapshot.
- Stay legible and complete on an 80-column terminal: keyboard-first input,
  mouse for geometry, every app-level non-modal command/gesture family
  represented by a visible hint (standard note-editor typing and cursor
  movement follow focused-editor conventions), and wording that reinforces
  focus, status, and region meaning.
- Make editing safe: one save action, drafts survive navigation, destructive
  quit flows prompt, and focus is unambiguous before an input edits anything.
- Keep one geometric and visual truth: panes share a crop, overlays/diffs/pointer
  mapping derive from the same model, and drag preview equals commit.
- Keep the UI reviewable: deterministic named UI states lock layout, copy, and
  focus cues so drift is visible.

Non-goals:

- Not a general markdown/terminal text editor or image editor; the editor
  handles snapshot notes only, and geometry is edited through region gestures.
- Not a remote or multi-user review client, and not an approval-history
  browser; archive history and fixture persistence belong to the store and
  fixture schema.
- Not the behavior reference: exact bindings, thresholds, schemas, commands,
  locking, and rollback rules live in [`SNAPSHOT_REVIEW.md`](SNAPSHOT_REVIEW.md).
- No hidden help/command modes, mouse-modifier chords, color-only meaning, or
  automatic region deletion/renumbering.
- No direct fixture writes from the UI or renderer; save, note replacement,
  deletion, and approval go through the store's validated transaction.

## User needs and jobs

A reviewer opens `snapshot_review` to answer a small set of questions in order,
usually in a few seconds per snapshot:

1. **Where am I?** Which snapshot is open, how many are in the queue, and what
   is its review state (open/solved, clean/dirty, approved flag, reference)?
2. **Does it match?** Is the current render equal to the reference? If not,
   how many cells differ, and which differences are gated vs. known-bad?
3. **What is the context?** The human notes, status and archive-approval
   details, and the LLM analysis (collapsed by default, clearly not
   human-approved).
4. **What is wrong?** Mark bad regions on the shared screen-square grid and
   mark good regions to carve out bad areas that should be gated/golden again.
   Region numbers are the shared vocabulary between the picture and the written
   snapshot notes.
5. **How do I finish?** Type a snapshot note, submit with one save action, and
   move to the next snapshot without losing drafts.
6. **Why is this here, and how do I clean up?** Explain a visually clean
   capture, replace or remove a stale persisted note, and delete an obsolete
   snapshot safely without confusing draft clearing with fixture deletion.

The UI is optimized for a keyboard-first reviewer who also uses the mouse for
geometry. It must be legible on an 80-column terminal, must never hide a
control behind a help mode, and must never let a keystroke edit the wrong thing
because focus is ambiguous.

### Information the reviewer needs

Frequency and immediacy are design inputs, not just descriptions: information
needed immediately and continuously earns a permanent, high-emphasis surface;
information needed occasionally may be secondary, scrollable, collapsed, or
modal.

| ID | Information | Needed to answer | Frequency | Immediacy / visibility expectation |
|---|---|---|---|---|
| I1 | Snapshot identity and queue position (number, pos/total) | Where am I? | Once per snapshot, continuously while navigating | Immediate glance; highest-priority title prefix, ellipsized only if it alone overflows |
| I2 | Review state (open/solved, clean/dirty, focus, approved flag, reference, candidate delta, diff counts) | Where am I? Does it match? | Continuously and after every state change | Immediate glance; narrow width omits title segments that do not fit |
| I3 | Visual comparison evidence (reference/current/candidate/diff panes on one shared crop and pan) | Does it match? What is wrong? | Continuously during review | Immediate and dominant; largest flexible area |
| I4 | Spatial region detail (bad/good overlays, labels, selection, creation preview, diff classification) | What is wrong? | Per geometry task, often repeated | Immediate in the image; toggleable overlays; wording/labels alongside tint |
| I5 | Human context (snapshot notes, status/archive-approval details, numbered region list) | What is the context? | Per snapshot when triaging; scroll as needed | Secondary; column only when it fits, otherwise dropped for image space |
| I6 | LLM analysis (`analysis.md`, explicitly not human-approved) | What is the context? | Occasional per snapshot | Collapsed by default; on-demand expansion; muted |
| I7 | Snapshot-note draft (text, cursor, editing state) | How do I finish? | While composing; a few times per snapshot | Immediate while editing; editor always present |
| I8 | Action feedback (save result, warnings/errors, cancellations, selected-region detail, legend) | Trust action / finish? | After actions or selections; save result persists | Fixed one-row status with priority order; color plus wording |
| I9 | Queue overview (entries, review markers, filter, jump search) | Where am I? Where next? | Between snapshots, occasional | On-demand modal with explicit cancel |
| I10 | Quit confirmation (dirty session count, save-all/discard-all/stay) | How do I finish safely? | Rare destructive moment | Modal immediately when triggered; explicit cancel |
| I11 | Available controls, current focus, active creation kind | How do I operate / finish? | Always available reference; glance on first use or focus change | Always-visible wrapped controls block; first line carries focus emphasis |
| I12 | Capture rationale and clean-state next step (why no difference, what to do next) | Why is this here? What now? | When no difference / triaging | U4 next-step guidance when no notes/analysis/regions/draft exist; rationale stays in U2.3/overlay otherwise |
| I13 | Destructive/cleanup confirmation (target, dirty impact, explicit choices) | How do I clean up safely? | Rare destructive cleanup | Modal immediately on request; explicit confirm and cancel; outcome shown in U4 |

### Commands the reviewer needs

| ID | Command / gesture | Purpose | Frequency | Immediacy / placement expectation |
|---|---|---|---|---|
| C1 | `^s` save/submit and advance | Finish and submit a snapshot | Once per snapshot | Primary/global; always listed |
| C2 | `^n` / `^p` next / previous | Move through the queue | Frequent between snapshots | Global; always listed |
| C3 | `Tab` or click editor/image to focus | Switch note/image target | Multiple times per snapshot | Global/pointer; labeled `Tab/click:focus`; reinforced by focus cues |
| C4 | Left-drag empty/interior/edge/label | Create, move, or resize regions | Repeated per geometry task | Image focus; plain drags, no modifiers |
| C5 | `g` toggle new-region kind | Choose bad/good creation | Occasional per geometry session | Image focus; active kind shown on controls first line (`g` listed in controls) |
| C6 | Middle-click, `x`/`Delete`/`Backspace`, `[`/`]`, `u` | Delete, cycle, select, undo regions | Repeated per geometry task | Image focus; hints visible; selection in status |
| C7 | Type, arrows/Home/End, click in editor | Write the snapshot note | Once or a few times per snapshot | Note focus; editor cursor; letters stay text |
| C8 | Right-drag pan; `Esc` reset | Inspect off-crop detail | As needed while reviewing image | Image focus/pointer; `Esc` resets |
| C9 | `m` toggle overlays | Show/hide region clutter | Occasional | Image focus; always listed |
| C10 | `a` toggle approved flag | Set lifecycle flag | Occasional per snapshot | Image focus; reflected in title |
| C11 | `^r` toggle alternate reference | Compare alternate render when it differs | Occasional | Global; always listed |
| C12 | `PgUp`/`PgDn` scroll context; `^a` toggle LLM analysis; `^v` toggle context overlay | Read context and analysis | As needed / occasional | Global; targets context pane or overlay |
| C13 | `^o` queue; then `f`, `/`, `j/k`, `Enter`, `Esc` | Browse, filter, and jump the queue | Between snapshots, occasional | Global; modal with explicit cancel |
| C14 | `^c`/`Esc` quit; prompt `s`/`d`/`Esc` or `^c` to stay | Finish or abort safely | Once per session / rare abort | Global; modal only when dirty; `Esc` contextual |
| C15 | `^d` clear current draft | Reset current in-memory draft only | Rare | Global immediate (no prompt); does not touch saved notes |
| C16 | `^k` / `^t` create in-memory snapshot | Secondary capture path | Rare | Global; listed under extra/advanced |
| C17 | `^e` replace or delete persisted note | Clean up or replace saved notes | Occasional cleanup | Global; confirmation prompt distinguishes replace vs delete |
| C18 | `^x` delete current snapshot | Retire an obsolete fixture | Occasional cleanup | Global; destructive confirmation with dirty warning and cancel |
| C19 | `^v` toggle context overlay | Read long/missing context on narrow/short terminals | As needed | Global; leaves title/status/controls visible; scroll and close cues in place |

## Information hierarchy

The needs tables define what must dominate the screen. Node IDs (`U*`) refer
to the [hierarchical UI model](#hierarchical-ui-model) below.

| Tier | Needs | UI nodes | Why |
|---|---|---|---|
| 1 | I1, I2 | U1 | Identity and review state must be readable before interacting. |
| 2 | I3, I4, I5, I6, I12 | U2 | The evidence is the reason for the screen; the context document and rationale are aligned to it but secondary. |
| 3 | I7 | U3 | The reviewer's own note is always available for finishing but yields vertical space to evidence. |
| 4 | I8 | U4 | Feedback confirms actions without competing for layout space. |
| 5 | I11 | U5 | Every control remains visible, but as compact chrome rather than content. |
| 6 | I9, I10, I13 | U6 | Rare or blocking decisions temporarily overlay the working layout and offer cancel. |

The title uses a distinct colored background; the controls block uses a
focus-colored first line, and focus is also spelled out in text so it survives
limited palettes. Colored backgrounds on headers are allowed and intentional:
they separate chrome (title, controls, borders) from content.

## Interfaces and Data

The UI is a projection of explicit inputs and model state; it does not own
fixture persistence or invent geometry.

- **Input interface:** keys and SGR mouse events from
  `game::input_decode` (including right-button motion and modifier bits), plus
  terminal resize via `SIGWINCH` over a self-pipe. The TUI loop and in-process
  test harness share one `process_event` path; consecutive mouse `Hold` events
  are coalesced before application, and a frame is drawn after every input that
  changes state.
- **Model interface:** `SnapshotView` supplies fixture identity, references and
  candidate, approval state, working regions and their undo stack, and the
  notes/analysis document, persisted-note state, and review state;
  `SnapshotMetrics` is derived/cached per view, alternate reference, and
  revision. Per-snapshot session state carries draft notes, selection, document
  scroll, overlay/alternate-reference choices, and pan; active gestures, focus,
  notifications, confirmation/queue/context-overlay state are UI state.
- **Region contract:** bad and good regions share one numbered list of
  inclusive screen-square bounds. Overlap affects diff classification only;
  stable numbers survive edits and restarts. Disk schema, normalization, and
  validation rules are in [`SNAPSHOT_REVIEW.md` §2.3](SNAPSHOT_REVIEW.md#23-regions).
- **Render boundary:** title, panes, overlays, diff classifications, context
  wrapping/overlay, selected-region detail, no-diff guidance, controls, and
  confirmation/modal text all derive from that model/keymap data. The renderer
  emits a cell grid with coalesced SGR changes and cursor moves; it never
  writes fixtures directly.
- **Persistence boundary:** discovery, loading, locking, atomic writes, note
  replacement/deletion, snapshot deletion, and approval transactions are owned
  by `store.rs`; exact disk and rollback rules are in
  [`SNAPSHOT_REVIEW.md` §2.5](SNAPSHOT_REVIEW.md#25-on-disk-write-safety).

## Focus and safety

There are two primary focus targets: **image focus** (image/regions) and
**note focus** (the snapshot-note editor). Focus is reinforced redundantly by
the title focus token, the focus label at the start of the controls block, the
editor border/cursor and `[editing]` label, and strong dimming of the inactive
panes/editor. No single cue is load-bearing.

Character hotkeys are scoped to image focus; in note focus, letters belong to
the text buffer. Clicking the editor or an image pane moves focus there before
the click acts, so mouse and keyboard focus cannot diverge. Exact key behavior
lives in [`SNAPSHOT_REVIEW.md` §5.2](SNAPSHOT_REVIEW.md#52-image-focus) and
[§5.3](SNAPSHOT_REVIEW.md#53-note-editor-focus).

Modal keys are explicit. Quit flows prompt when there are dirty drafts (save
all / discard all / stay) instead of silently dropping work. Destructive
cleanup always confirms: `^x` deletes the current snapshot only after `y`, and
`^e` replaces or deletes the persisted note only after `y`; cancel preserves the
fixture/note. `^d` is only the intentional immediate clear of the current
snapshot's draft, not persisted-note deletion.

## Hierarchical UI model

This section is the UI's information architecture (IA): it maps the priority
tiers above into a concrete node hierarchy, relative sizes, emphasis, and
conditional visibility. The needs tables, the node tables, and the
requirements-to-UI traceability check are kept as a pair so a proposed change
can be checked from either side.

Terminology: *image focus* is the image/region target, *note focus* is the
snapshot-note editor, and region overlay labels use `N:B` / `N:G` for bad/good
regions. A merged pane is the collapsed `<ref> = current` pane shown when the
reference and current render agree.

### Structural tree

```text
U0 Screen (terminal W x H)
├─ U1 Title bar (row 0, full width)
├─ U2 Evidence region (middle rows above the editor)
│  ├─ U2.L Left column
│  │  ├─ U2.1 Pane label strip (1 row)
│  │  └─ U2.2 Image panes (reference, candidate, current, diff; collapsed to `<ref> = current` when merged)
│  └─ U2.3 Context document (right column when it fits)
├─ U3 Snapshot-note editor (full width, bounded height)
├─ U4 Status/notification row (full width, 1 row)
├─ U5 Compact controls block (full width, wrapped rows)
└─ U6 Overlay/prompt layer (when active)
   ├─ U6.1 Queue overlay (centered over U1-U5)
   ├─ U6.2 Quit prompt (centered over U1-U5)
   ├─ U6.3 Confirmation prompts (centered over U1-U5)
   └─ U6.4 Context overlay (centered between U1 and U4/U5)
```

All image panes share one crop so the same screen square lines up across
panes; the crop favors flagged regions, clamps to the frame, can be panned, and
stays anchored during a region drag. Exact crop/layout rules:
[`SNAPSHOT_REVIEW.md` §4](SNAPSHOT_REVIEW.md#4-screen-anatomy).

### Size, emphasis, and visibility

| Node | Relative allocation | Emphasis / focus response | Visibility conditions |
|---|---|---|---|
| U1 Title bar | Fixed 1 row, full width | Strong header background and high-contrast text; segments are tried in priority order and included only if they fit | Always; later shorter segments may still fit when a long earlier one is omitted, and the whole title is ellipsized if the prefix alone overflows |
| U2.L Left column | Remaining evidence height; full width minus context column | Image evidence is the primary surface; inactive image panes dim strongly in note focus | Always |
| U2.1 Pane label strip | Fixed 1 row above the image panes | Muted border/label styling; ellipsized when narrow | Always; stacks onto separator rows when panes stack |
| U2.2 Image panes | All remaining U2.L area split among active panes; shared crop | Active panes full brightness; overlays use tint plus labels; selected yellow, creation preview cyan | One `<ref> = current` pane when no diff (plus optional candidate pane); reference/current/diff when diff; candidate pane only when the fixture is solved, the active reference is approved, and the candidate differs from both approved and current |
| U2.3 Context document | Right column with a bounded width, secondary to the image | Secondary dark/muted surface; distinct header, label, bad/good region, and muted analysis styles | Only when the document is non-empty and the terminal has enough width and height for the column without squeezing the image below its minimum; exact thresholds: [`SNAPSHOT_REVIEW.md` §4](SNAPSHOT_REVIEW.md#4-screen-anatomy) |
| U3 Note editor | Full width; bounded height, capped to leave the status row and controls block | Focus border, cursor, and `[editing]` label when active; dimmed strongly in image focus | Always reserved and bounded; cursor only in note focus |
| U4 Status/notification row | Fixed 1 row, full width | Color by info/success/warning/error level; wording carries meaning too | Always; fixed priority: notification, selected-region detail, persistent save result, no-diff/no-rationale next-step guidance, legend if overlays are on, else blank |
| U5 Controls block | Full width at bottom; one or more wrapped rows | Low-weight chrome; first row uses focus color and focus/kind wording | Always; every app-level non-modal command/gesture family represented by at least one token, wrapped between tokens and never truncated; alternate aliases may share a token |
| U6 Overlay/prompt layer | Centered box width-clamped to terminal; overlays only its box area | Opaque modal box drawn above working layout; title/border and explicit choices; context overlay keeps U1/U4/U5 visible | Queue modal on `^o`; quit prompt only when quitting dirty; `^x`/`^e` confirmation prompts; `^v` context overlay on demand; all offer explicit cancel/close and clip within the terminal |

### Modes and transitions

| Situation | Visible / emphasized | Reduced / hidden / conditional |
|---|---|---|
| Open snapshot arrival | Unless the first target is solved, U3 starts in note focus with active border/cursor and `NOTE EDITOR FOCUS` | Image panes U2.2 dim until image focus is entered |
| Golden or solved-target arrival | U2.2 starts in image focus; editor U3 is dimmed; controls show `IMAGE FOCUS` and the active creation kind (`new:bad` or `new:good`) | Note editor remains available but inactive |
| Focus switch (`Tab` or click) | Title focus token, U5 focus line, U3 label/cursor, and inactive-pane dimming update together | Character hotkeys remain image-only; letters edit text only in note focus |
| Overlays on vs off (`m`) | On: red/green region tints, numbered `N:B`/`N:G` labels, selected outline, legend | Off: region tints/labels/legend hidden; active creation preview and status/editor behavior remain |
| Active region gesture | Creation: cyan preview with next-number label; move/resize: live committed geometry with selected styling | Pointer capture clamps to nearest in-pane square; crop stays anchored; `Esc` cancels the active gesture (restoring region geometry for move/resize; a pan gesture resets pan) |
| Alternate reference (`^r`) | Swaps reference content/label/metrics when an alternate differs | Pane set/count and crop may change because the candidate pane is tied to an approved reference; shared geometry and chrome stay aligned to the active reference |
| Expanded LLM analysis (`^a`) | Expands muted analysis lines in U2.3 | Layout does not change; collapsed analysis shows only a hidden-line count |
| Dirty or notification state | Title dirty markers and queue rows update; U4 shows the highest-priority notification or persistent save result | Warnings/errors persist; save confirmation remains as last result; lower status entries wait behind higher priorities |
| No diff with no rationale/regions/draft | U2.2 shows one merged `<ref> = current` pane; U4 shows next-step guidance (`^v context`, `Tab add note`, `^s save`, `^x delete`) | Guidance is replaced by messages, selected detail, or persistent save results; with notes/analysis the rationale stays in U2.3/overlay |
| Context column dropped (`^v`) | Context overlay shows wrapped/styled context between U1 and U4/U5; `PgUp`/`PgDn` scroll, `Esc`/`^c`/`^v` close | Underlying working layout stays intact; closing never quits; other keys wait until overlay closes |
| Confirmation prompt (`^x`/`^e`) | U6 box states target and consequence; dirty deletion warns; `y` confirms | Other keys ignored; `Esc`/`^c` stay and preserve fixture/note; failures report U4 error and leave state intact |

### Requirements-to-UI traceability check

This traceability matrix is the explicit check between the needs tables and
the node hierarchy. A change to either side should update the other; a new
persistent element or command must either fit an existing row or displace a
lower-priority one.

Information traceability:

| Needs | Home nodes | Check against layout |
|---|---|---|
| I1, I2 | U1, U2.2, U2.3 STATUS | Identity, review status, focus, and flag are placed on row 0 in priority order; each segment is included only if it fits, so narrow widths may omit focus/flag and lower metrics (reference detail, candidate delta, diff counts); focus is repeated in U5 and STATUS mirrors approval/reference detail when context fits |
| I3, I4 | U2.2, U2.3 REGIONS, U4, U5 | Image gets the largest flexible area and U2.2 holds the shared crop; overlays/labels provide wording alongside tint; selected-region detail has status priority |
| I5, I6 | U2.3 | Secondary right column with scroll; dropped on narrow/short terminals before the image; LLM is collapsed and marked not human-approved |
| I7 | U3 | Full-width bounded editor always reserved; focus border/cursor and `[editing]` cue; dimming distinguishes inactive state |
| I8 | U4, U1 | Fixed status row with priority order; persistent save result; color plus wording; dirty/save state reflected in title |
| I9, I10, I13 | U6.1-U6.4 | Queue, dirty-quit, and cleanup confirmations are modal/overlay, centered or inset, clipped, and explicitly cancellable; no permanent layout cost |
| I11 | U5, U1, U3, U2.2 | Every non-modal control family is visible in wrapped rows; focus/creation mode is shown in the controls first line and repeated by focus cues |
| I12 | U2.3, U4, U6.4 | Rationale lives in notes/analysis and the full context overlay; when absent in a clean no-diff state, U4 shows testable next-step guidance |

Command traceability:

| Commands | Access / nodes | Check against layout |
|---|---|---|
| C1-C3, C14 | U5 plus global dispatch; focus cues in U1, U3, U5 | Primary flow keys work from either focus and are always listed; focus includes click-to-focus; quit prompts only when dirty and keeps an escape path |
| C4-C6, C8-C10 | U2.2 gestures and U5; image-focus dispatch | Geometry actions use plain drags/keys, creation kind is visible on U5 first line, and image-only keys do not fire in note focus |
| C7 | U3 and U5 type hint | Note focus routes letters to the text buffer; editor cursor/border and `[editing]` make the target unambiguous; standard cursor navigation/click placement stays with the focused editor rather than adding tokens |
| C11, C12, C15, C16, C18 | U5 plus U2.3/U6.4 for context | Global/secondary commands stay listed; `^a`/paging/`^v` operate on context; `^d` clears only draft immediately; `^v` overlay keeps controls visible |
| C13 | U6.1 and U5 | Queue browsing is modal and on demand; filter/search/selection keys live with the modal; `Esc` cancels it |
| C17, C19 | U5, U6.3, U6.4, U2.3, U4 | Replace/delete saved note and delete snapshot require explicit confirmation with cancel and outcome feedback; long context stays readable via overlay |

Design checks for future changes:

- Keep I1-I4 represented on an 80-column terminal without opening a modal;
  lower-priority title segments may be omitted, so critical state must also be
  present in U5 or the evidence/context panes rather than relying on row 0
  alone. A new top-tier item must displace a lower-priority surface, not
  silently reduce the image below its minimum.
- Lower-frequency I5-I6 and I9-I10 may scroll, collapse, drop, or become modal;
  they must not compete with primary evidence for fixed space.
- Every non-modal command stays represented in U5, with focus-gated commands
  visibly scoped; keyboard hints must continue to be validated against dispatch.
- Assign new information/commands an ID, frequency, and immediacy expectation,
  then add or update its traceability row before changing the layout.

## Workflow and state audit

This audit is the completeness check behind the needs/commands tables and the
dead-end test for confusing or destructive states. A modeled workflow is only
complete when its object/action cell is supported or explicitly excluded and has
observable evidence.

### Object × action matrix

| Object | View/read | Create/edit | Remove/clear | Submit/persist | Recovery/escape |
|---|---|---|---|---|---|
| Snapshot | U1/U2 panes, title state, queue entry | `^k`/`^t` in-memory snapshots | `^x` after confirmation; in-memory view removed without disk | `^s` saves, moves open/solved, commits archive approval | Cancel prompt preserves fixture; failed delete keeps fixture; last deletion exits |
| Queue | `^o` entries, filters, jump search | Filter/search selection only | Current snapshot deleted via `^x` (no separate delete key in queue modal) | Queue state persisted best-effort on navigation | `Esc`/`^c` close overlay; dirty quit prompts |
| Persisted note | U2.3 `SNAPSHOT NOTES` / `^v` overlay | `^s` appends a draft note | `^e` replaces with non-empty draft or deletes with empty draft, confirmed | Store lock + atomic write; context refreshed | Cancel/error preserves file and draft |
| Draft note | U3 editor cursor/text | Type/arrows/Home/End/click | `^d` clears draft only | `^s` appends; `^e` replaces/deletes persisted note | Navigation preserves sessions; quit/delete prompts warn on dirty |
| Region | U2.2 overlays/labels; U4 selected detail | Left-drag create/move/resize; `g` kind | Middle-click/`x`/Delete/Backspace; `[`/`]` select; `u` undo | `^s` persists in review/approval | Drag `Esc` restores; undo stack; stable numbers |
| Context/analysis | U2.3 or U6.4 overlay; `^a` analysis | Read/scroll/expand only | Not a user-editable artifact | Derived from files/model | `^v` overlay accessible when column dropped; `Esc`/`^c`/`^v` close without quitting |
| Modal/prompt | U6 box text/choices | Choice keys only (`y`, `s`, `d`, `f`, `/`, etc.) | Cancel/cancel-search | Confirmed action completes through store/state path | Explicit cancel path; unknown keys ignored; errors return to working state |

### State matrix

| State | Expected treatment | Observable evidence |
|---|---|---|
| No diff, no regions, no persisted note/analysis, no draft | Merged `<ref> = current` pane dominant; U4 next-step guidance `^v context`, `Tab add note`, `^s save`, `^x delete` | `no-diff-confused` UI state; guidance test |
| No diff with notes/analysis | Merged pane + rationale in U2.3 or `^v` overlay | `long-notes-no-regions`; document tests |
| Long context on narrow/short terminal | U2.3 dropped first; `^v` overlay shows full wrapped context; `PgUp`/`PgDn` scroll; close returns without quitting | `narrow-long-context`; overlay scroll test |
| Regions 0/1/many; delete and recreate two | Overlays tint+labels; delete is undoable/dirty; new regions use next stable numbers; bad/good share numbering | `regions-bad-good-selected`, `region-delete`, `regions-recreate-two`; gesture tests |
| Persisted note with empty draft vs non-empty draft | `^e` prompts delete vs replace; cancel preserves original; success refreshes document/state | `note-delete-confirm`, `note-replace-confirm`; store/workflow tests |
| Clean vs dirty snapshot deletion | Confirmation names target; dirty prompt warns drafts lost; confirm removes/advances or exits; cancel preserves | `delete-snapshot-confirm`; delete/cancel/last tests |
| Queue after deletion | Removed snapshot gone from views/sessions/reviewed; next current or exit; queue modal shows remaining | `queue-after-delete`; queue/delete tests |
| Invalid/unloadable fixture/archive | Load error aborts before alternate screen; invalid archive renders `INVALID archive (...)` | Existing failure/unit tests |

### Dead-end audit

| Confusing state / intent | Visible affordance or escape | Home |
|---|---|---|
| “Nothing looks wrong—why was this captured?” | `^v` read context, `Tab` add note, `^s` save/approve, `^x` delete | U4 guidance, U2.3/overlay, U6.3 prompt |
| “The old note is wrong and I can't remove it” | `^e` replace/delete persisted note; `^d` only draft | U5 hint, U6.3 prompt, U4 outcome |
| “This fixture is obsolete” | `^x` delete snapshot with explicit `y`/cancel | U5 hint, U6.3 prompt, U4 outcome |
| “Long note is hidden on this narrow terminal” | `^v` overlay with `PgUp`/`PgDn` scrolling, controls still visible | U6.4 overlay, U5 hint |
| “I have unsaved edits when deleting/quitting” | Delete prompt names dirty impact; quit prompt offers save-all/discard-all/stay; `^d` clears draft | U6.3/U6.2 prompts, U1 dirty marker, U4 feedback |

Lifecycle check: arrival → triage → inspect evidence → explain why it exists →
annotate geometry/note → submit/approve → clean up/replace/delete → recover from
save/delete failure → quit. Action safety is classified explicitly: region
geometry and `^d` draft clearing are immediate (regions undoable, draft only);
`^s` append/save is recoverable through rollback; `^e` note replacement/
deletion, `^x` snapshot deletion, dirty quit, and quit save-all are confirmed;
failures preserve drafts/fixtures and report an error.

## Regions and gestures

Regions are inclusive screen-square bounds on the shared grid. Bad regions mark
known-bad/tolerated areas; good regions cut overlapping bad areas back to the
gated/golden plane for diff classification. Both share one stable numbering
sequence and are never auto-deleted, so region numbers remain a durable shared
vocabulary between the picture and notes. Exact region semantics:
[`SNAPSHOT_REVIEW.md` §2.3](SNAPSHOT_REVIEW.md#23-regions).

Interaction follows these design rules (exact bindings and hit rules:
[§5.2](SNAPSHOT_REVIEW.md#52-image-focus)):

- **Separate clicks from edits.** Left-drag geometry is chosen at mousedown and
  begins only after the pointer leaves the starting square; selection clicks
  and zero-movement drags do not mutate geometry or push undo.
- **Avoid mouse modifiers.** Terminal multiplexers such as tmux swallow
  modifier-drag chords. Creation kind is an explicit mode shown in the controls
  block, and all essential actions use plain drags/clicks or keys.
- **Every region stays movable.** Large regions move by their interior, but
  thin/1×1/no-interior regions need a handle too: dragging the drawn numbered
  label moves the region. A label overlapping a different region yields to that
  region's click target rather than stealing it.
- **Every region stays resizable.** Edges and corners resize, including thin
  regions; when both edges of an axis coincide, dragging expands toward the
  pointer instead of hiding a silent validity rule.
- **Preview equals commit.** Live region geometry matches what release commits;
  creation previews use a distinct cyan tint, while move/resize previews show
  the updated committed region with selected styling. Pointer capture clamps
  outside-pane motion to the nearest in-pane square. `Esc` cancels an active
  gesture instead of quitting: region drags restore original geometry and
  remove their undo entry, while a pan gesture (or `Esc` with an existing pan)
  resets pan.
- **Overlap only changes classification.** Good regions may overlap bad regions
  freely; overlap changes diff masking, never numbering or existence.

## Controls block

There is no hidden help mode. Every app-level non-modal command/gesture family
is represented by a visible token in a compact block at the bottom, wrapped
between readable tokens to fit the terminal width; standard note-editor typing
and cursor movement remain with the focused editor. Cleanup commands are
discoverable the same way (`^e:replace/delete note`, `^x:delete snapshot`,
`^v:context`) and destructive ones lead to explicit confirmation choices rather
than acting immediately. Alternate key aliases (such
as `Backspace` alongside `x`/`Delete`) and pointer affordances may share one
token rather than each getting a separate entry. The first line starts with the
current focus and, in image focus, the active creation kind (`new:bad` or
`new:good`), so the same row answers "what can I press?" and "where am I typing
/ what will a drag create?". Key hints use a leading `^` for Ctrl (`^s` = Ctrl+s) and
preserve letter case for Shift; [`SNAPSHOT_REVIEW.md` §5.1](SNAPSHOT_REVIEW.md#51-global-keys)
defines the notation. The block is generated from the single keymap registry
shared with keyboard dispatch and `--help`; contract tests verify every
advertised command key maps to its command (native typing/pointer hints have no
key command, and not every binding alias is separately advertised).
Mouse-gesture hints come from the same registry, while their dispatch lives in
the gesture handler.

## Status, errors, and modality

- The status row surfaces the most actionable feedback in a fixed priority
  order (current notification, selected-region detail, persistent save result,
  no-diff/no-rationale next-step guidance, legend). Save confirmation persists
  so it cannot flash away, while warnings/errors stay visible until replaced;
  exact clearing/priority rules:
  [§5.5](SNAPSHOT_REVIEW.md#55-notifications).
- Feedback uses wording plus color, with distinct success/warning/error
  styling rather than color alone.
- Quit/discard flows use the modal box with explicit choices and an escape
  path. Queue browsing and `^x`/`^e` confirmation prompts reuse the same modal
  box with explicit close/confirm choices. The `^v` context overlay is inset
  between title and status/controls so command/escape cues stay visible. Modals
  are centered, width-clamped, and never draw outside the terminal.

## Visual prominence

The tiers are an explicit style contract, not just a verbal ordering. The named
values below are the exact rendering intent pinned by cell-style tests and
rendered UI-state snapshots.

| Tier | Surface / allocation | Background and contrast | Focus / state response | Discoverability/action salience |
|---|---|---|---|---|
| 1 U1 Title | Row 0 full width; only row that precedes all content | Deep indigo background `(20,20,40)` with high-contrast `(220,220,235)` text; greedy priority segments | Focus token, dirty/clean, flag, reference, diff counts update in place | Always first thing read; identity/state before action |
| 2 U2 Evidence | Largest flexible middle area; left column plus bounded secondary context column | Image panes full brightness; context/editor dark surfaces `(16,18,26)`/`(10,12,22)` with muted secondary styles; overlays add red/green/cyan/yellow tint plus labels | Active panes bright; inactive image/editor dimmed strongly toward dark; context dropped first before image minimum; `^v` recovers full context | Evidence dominates; next-step guidance in U4 when evidence is clean and unexplained |
| 3 U3 Editor | Full width, bounded height, always reserved above status/controls | Dark surface with border `(80,80,120)`; cursor `(150,150,60)` | Focus border/cursor/`[editing]` vs strong dim when inactive | `^e` and typing hints in U5; draft focus unambiguous by border/cursor/text |
| 4 U4 Status | Fixed one row above controls | Dark status background with level colors: info normal, success green, warning yellow, error red; wording always included | Highest-priority item replaces lower entries; save result persists; no-diff guidance fills clean unexplained state | Surfaces confirmation/errors and next-step escape for confusing states |
| 5 U5 Controls | Full width bottom, wrapped rows, never truncated | Low-weight `HELP_BG (40,20,20)` / `HELP_FG (255,220,220)`; first line gets focus-colored background (image `(20,46,70)`, note `(70,44,16)`) | Focus/kind wording and focus color update with focus; destructive tokens remain visible | All commands present; contextual prompts/U4 guidance elevate the relevant next action when a state is confusing or destructive |
| 6 U6 Overlays/prompts | Centered/inset box only while active; no permanent layout cost | Opaque modal background `(24,26,40)`, border `(220,190,90)`, light text `(230,232,242)`; context overlay reuses styled document borders | Explicit choices (`y`/`Esc`, modal keys) and title; context overlay keeps U1/U4/U5 visible and scrollable | Confirmation choices are the most salient content while active; overlay close cue explicit |

Cross-cutting rules: inactive panes are blended strongly toward the dark
surface rather than merely losing a border highlight; focus is repeated in
title text, controls text, editor border/cursor, and dimming so it does not
depend on color alone; labels carry `N:B`/`N:G` and wording carries status
meaning; colored backgrounds are reserved for chrome separation. Discoverability
is therefore two-layered: presence in U5 for every command, plus contextual
salience via U4 guidance and U6 confirmation choices for states that need an
escape.

## Color and glyphs

- Title/header backgrounds: deep indigo title, focus-colored first controls
  line, dark context/editor surfaces, high-contrast text.
- Region overlays: red tint for bad, green tint for good, cyan for an active
  creation drag, yellow for selected; labels use `N:B` for bad and `N:G` for
  good, carrying the region number/kind so meaning does not depend on tint
  alone. The legend states the color meanings.
- Inactive panes are blended strongly toward the dark surface rather than
  merely losing a border highlight, so focus stays obvious even on limited
  palettes.
- Overlay tints, diff classifications, and document wrapping are derived from
  the same model the screen displays; the renderer never invents geometry.

## Edge Cases and Error Handling

- **Empty or unloadable fixtures.** No open snapshots or solved goldens is an
  error exit. Load errors (missing/unparsable screen, missing state, dimension
  mismatch, bad flags JSON, duplicate ids) abort before entering the alternate
  screen. Invalid archives render as `INVALID archive (...)` and never
  masquerade as approved; duplicate/missing region numbers are normalized
  without reuse, legacy `ignore` becomes `bad`, and invalid new regions are
  rejected before approval data is written.
- **Save, approval, note, and deletion failures.** Failed saves/approvals keep
  drafts and the editor intact and show an error; existing-snapshot saves roll
  back partial writes/moves, and a failed save-all keeps the quit prompt open
  with the error. Note replace/delete and snapshot deletion preserve the
  fixture/note on error and are blocked by live save locks; out-of-root deletion
  is refused. Save confirmations persist as the last result; warnings and
  errors stay visible across ordinary input and mouse holds until replaced,
  navigated away, or superseded.
- **Drafts, notes, and deletion.** Navigation preserves every snapshot's draft
  and session state, including hidden sessions; dirty state is shown in the
  title and queue. Quitting (or advancing past the last fixture) with any dirty
  session prompts to save all, discard all, or stay. `^d` clears only the
  current snapshot's draft immediately; `^e` explicitly replaces/deletes the
  persisted note after confirmation; `^x` explicitly deletes the snapshot after
  confirmation, warns about dirty drafts, and exits when removing the last
  snapshot.
- **Missing content and narrow context.** Missing notes show `(no notes)`,
  absent LLM analysis is omitted, collapsed analysis reports its hidden line
  count, and a clean no-diff snapshot with no rationale shows next-step guidance
  in U4. When U2.3 is dropped, `^v` opens a scrollable context overlay rather
  than hiding long saved notes.

## QA artifacts

Named UI state snapshots under `crates/game/tests/ui_states/` are deterministic
synthetic states rendered through the normal draw path. They lock layout, copy,
focus labels, controls block, and modal/overlay content for the states reviewers
care about—including no-diff confusion, long no-region notes, region delete/
recreate, note replace/delete confirmations, snapshot deletion, queue after
deletion, and narrow long context—while remaining human-reviewed artifacts:
`verify` detects drift, and `bless --reviewer/--note` records explicit approval
(without a reviewer the state stays pending human approval). Color, tier
prominence, and focus dimming are pinned by cell-style tests rather than
plain-text snapshots. See [`SNAPSHOT_REVIEW.md` §9](SNAPSHOT_REVIEW.md#9-verification)
for the commands, state coverage, and fixture-update review rules.

## Change checklist

Every future UI behavior/design change answers:

1. **T4.1 Motivating workflow:** which user story or state prompted this?
2. **T4.2 Object × action impact:** what is added, changed, removed, or found
   missing, and is it supported or explicitly excluded?
3. **T4.3 Dead-end/exit path:** what confusing/empty state can occur, and what
   visible affordance or escape resolves it?
4. **T4.4 Discoverability:** how will the user find the relevant action in that
   state, not just somewhere in the controls block?
5. **T4.5 Destructive safety:** immediate, undoable, or confirmed? What happens
   to dirty drafts, failures, and rollback?
6. **T4.6 Prominence and traceability:** which tier/node/home and prominence
   rule apply, and is the traceability row updated?
7. **T4.7 Verification:** which named UI state, behavior test, and store/PTY/
   style test cover it?

Traceability is bidirectional: every command/need has a home, state, and
verification path; every object action is supported or explicitly excluded.
Periodic audits revisit the workflow/state matrices and check for untested
cells rather than only the rows already present.

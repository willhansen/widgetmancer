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
- Start in the human-written notes area so direct typing and note cleanup are
  immediately available, and keep focus unambiguous across the image evidence,
  notes, regions, queue, and LLM-notes panes.
- Stay legible and complete on an 80-column terminal: keyboard-first input,
  mouse for geometry and scrolling, focus-aware contextual hints, and a plain
  `?` help panel listing every command without permanently spending half the
  screen on chrome.
- Keep evidence and context close: the resizable sidebar holds the editable
  human description plus separate regions, queue, and LLM-notes panes; dragging
  its frame adjusts width while keeping at least 40 columns for image evidence,
  and the focused pane expands to claim more of the sidebar's height.
- Make editing safe: `^s` saves/submits and advances, direct note edits and
  region edits revert together with `^d`, destructive persisted changes confirm,
  drafts survive navigation, and failures preserve files and drafts.
- Keep one geometric and visual truth: panes share a crop, overlays/diffs/pointer
  mapping derive from the same model, off-crop differences are called out, and
  drag preview equals commit. The image stays full color while a sidebar pane
  has focus.
- Keep the UI reviewable: deterministic named UI states lock layout, copy, and
  focus cues so drift is visible.

Non-goals:

- Not a general markdown/terminal text editor or image editor; the notes pane
  edits the snapshot's human-written description, and geometry is edited through
  region gestures.
- Not a remote or multi-user review client, and not an approval-history
  browser; archive history and fixture persistence belong to the store and
  fixture schema.
- Not the behavior reference: exact bindings, thresholds, schemas, commands,
  locking, and rollback rules live in [`SNAPSHOT_REVIEW.md`](SNAPSHOT_REVIEW.md).
- No hidden command modes, mouse-modifier chords, color-only meaning, or
  automatic region deletion/renumbering. The `?` help panel is an always-listed
  plain list (not searchable) opened from the visible `?:help` hint.
- No direct fixture writes from the UI or renderer; save, note replacement,
  deletion, and approval go through the store's validated transaction.

## User needs and jobs

A reviewer opens `snapshot_review` to answer a small set of questions in order,
usually in a few seconds per snapshot:

1. **Where am I?** Which snapshot is open, how many are in the queue, and what
   is its review state (open/solved, clean/dirty, approved flag, reference,
   change summary)?
2. **Does it match?** Is the current render equal to the reference? If not,
   how many cells differ, and are some differences hidden outside the current
   crop?
3. **What is the context?** The human-written description (editable directly),
   numbered regions, queue position, archive-approval rows, and the LLM analysis
   (separate, muted, clearly not human-approved).
4. **What is wrong?** Mark bad regions on the shared screen-square grid and
   mark good regions to carve out bad areas that should be gated/golden again.
   Region numbers are the shared vocabulary between the picture and the written
   snapshot notes.
5. **How do I finish?** Type directly in the human description, submit with one
   save action, and move to the next snapshot without losing drafts.
6. **Why is this here, and how do I clean up?** Explain a visually clean
   capture, edit or remove a stale persisted note, and delete an obsolete
   snapshot safely without confusing draft revert with fixture deletion.

The UI is optimized for a keyboard-first reviewer who uses the mouse for
geometry and scrolling. It must be legible on an 80-column terminal, must keep
all commands discoverable, and must never let a keystroke edit the wrong thing
because focus is ambiguous.

### Information the reviewer needs

Frequency and immediacy are design inputs, not just descriptions: information
needed immediately and continuously earns a permanent, high-emphasis surface;
information needed occasionally may be secondary, scrollable, collapsed, or
modal.

| ID | Information | Needed to answer | Frequency | Immediacy / visibility expectation |
|---|---|---|---|---|
| I1 | Snapshot identity and queue position (number, pos/total) | Where am I? | Once per snapshot, continuously while navigating | Immediate glance; highest-priority title prefix, ellipsized only if it alone overflows |
| I2 | Review state (open/solved, clean/dirty, approved flag, reference, change summary) | Where am I? Does it match? | Continuously and after every state change | Immediate glance; narrow width omits title segments that do not fit |
| I3 | Visual comparison evidence (reference/current/candidate/diff panes on one shared crop and pan) | Does it match? What is wrong? | Continuously during review | Immediate and dominant; largest flexible area; off-view diff count on diff label |
| I4 | Spatial region detail (bad/good overlays, labels, selection, creation preview, diff classification) | What is wrong? | Per geometry task, often repeated | Immediate in the image plus the sidebar regions pane; toggleable overlays; wording/labels alongside tint |
| I5 | Human context (editable human description, region list, queue pane, archive-approval rows) | What is the context? | Per snapshot when triaging; scroll as needed | Secondary sidebar, resizable by frame drag; omitted only when terminal cannot keep readable panes; focused pane expands |
| I6 | LLM analysis (`analysis.md`, explicitly not human-approved) | What is the context? | Occasional per snapshot | Separate small sidebar pane; visible content by default (scrollable/expandable by focusing); `^a` can collapse; muted |
| I7 | Human-description editing state (text, cursor, dirty state) | How do I finish? | While composing; a few times per snapshot | Immediate while editing; sidebar notes pane focused/expanded by default, cursor at end on load; clicking past end shows a virtual newline until typing |
| I8 | Action feedback (save result, warnings/errors, cancellations, selected-region detail, legend) | Trust action / finish? | After actions or selections; save result persists | Fixed status row with priority order; warnings/errors wrap to two rows; color plus wording |
| I9 | Queue overview (entries, review markers, filter, jump search) | Where am I? Where next? | Between snapshots, occasional | Always in compact sidebar queue pane; full filter/search modal (`^o`) with explicit cancel |
| I10 | Quit confirmation (dirty session count, save-all/discard-all/stay) | How do I finish safely? | Rare destructive moment | Modal immediately when triggered; explicit cancel |
| I11 | Available controls, current focus, active creation kind | How do I operate / finish? | Always available reference; glance on first use or focus change | Focus-aware contextual hint strip; complete plain list in the `?` help panel |
| I12 | Capture rationale and clean-state next step (why no difference, what to do next) | Why is this here? What now? | When no difference / triaging | U3 next-step guidance when no notes/analysis/regions/draft exist; rationale stays in notes/llm panes otherwise |
| I13 | Destructive/cleanup confirmation (target, dirty impact, explicit choices) | How do I clean up safely? | Rare destructive cleanup | Modal immediately on request; explicit confirm and cancel; outcome shown in U3 |

### Commands the reviewer needs

| ID | Command / gesture | Purpose | Frequency | Immediacy / placement expectation |
|---|---|---|---|---|
| C1 | `^s` save/submit and advance | Finish and submit a snapshot | Once per snapshot | Primary/global; always listed in notes/image hints and help |
| C2 | `^n` / `^p` next / previous | Move through the queue | Frequent between snapshots | Global; always in help; not cluttering notes editing hints |
| C3 | `Tab` or click a pane to focus | Cycle/focus notes, image, regions, queue, LLM panes | Multiple times per snapshot | Global/pointer; heading shows focus; focus colors/borders reinforce; queue focus j/k/wheel browses snapshots directly |
| C4 | Left-drag empty/interior/edge/label | Create, move, or resize regions | Repeated per geometry task | Image focus; plain drags, no modifiers |
| C5 | `g` toggle new-region kind | Choose bad/good creation | Occasional per geometry session | Image focus; active kind shown in image hint heading |
| C6 | Middle-click, `x`/`Delete`/`Backspace`, `[`/`]`, `u` | Delete, cycle, select, undo regions | Repeated per geometry task | Image focus and regions pane; hints visible; selection in status/pane |
| C7 | Type, arrows/Home/End, click in notes pane; standard word-editing chords | Directly edit the human-written description | Once or a few times per snapshot | Default note focus; editor cursor at end on load; letters stay text; Ctrl+Backspace/Ctrl+Delete/Ctrl+arrows/Ctrl+Home/End work without cluttering hints |
| C8 | Right-drag pan; `Esc` reset | Inspect off-crop detail | As needed while reviewing image | Image focus/pointer; `Esc` resets; off-view count warns |
| C9 | `m` toggle overlays | Show/hide region clutter | Occasional | Image focus; always in help |
| C10 | `a` toggle approved flag | Set lifecycle flag | Occasional per snapshot | Image focus; reflected in title |
| C11 | `^r` toggle alternate reference | Compare alternate render when it differs | Occasional | Global; always listed in help |
| C12 | `PgUp`/`PgDn` scroll focused pane; `^a` toggle LLM analysis | Read/focus context and analysis | As needed / occasional | Global; targets focused sidebar pane or overlay; wheel also works |
| C13 | `^o` queue overlay; then `f`, `/`, `j/k`/arrows, `Enter`, `Esc`/`^c` | Filter and jump the queue | Between snapshots, occasional | Global; modal with explicit cancel; sidebar queue pane remains for quick clicks |
| C14 | `^c`/`Esc` quit; prompt `s`/`d`/`Esc` or `^c` to stay | Finish or abort safely | Once per session / rare abort | Global; modal only when dirty; `Esc` contextual |
| C15 | `^d` revert current edits | Restore the saved note baseline and region baseline | Rare | Global immediate (no prompt); never touches persisted files |
| C16 | `^k` / `^t` create in-memory snapshot | Secondary capture path | Rare | Global; listed under extra/advanced in help |
| C17 | `^e` replace or delete persisted note | Clean up or replace saved notes | Occasional cleanup | Global; confirmation distinguishes replace (edited buffer) vs delete (empty/unchanged buffer) |
| C18 | `^x` delete current snapshot | Retire an obsolete fixture | Occasional cleanup | Global; destructive confirmation with dirty warning and cancel |
| C19 | Drag sidebar frame | Adjust sidebar width | As needed | Pointer; frame is the drag target; width clamps so image keeps at least 40 columns |
| C20 | `?` open/close help panel | Look up any command/gesture | First use / occasional | Global; plain grouped list, scrollable; leaves title/status/hints visible |
| C21 | Mouse wheel over a pane/modal/help list | Scroll the hovered pane, selected help/queue position, or notes cursor | Repeated while reading | Direct manipulation; sidebar panes/modal/help scroll; notes wheel moves cursor rows |

## Information hierarchy

The needs tables define what must dominate the screen. Node IDs (`U*`) refer
to the [hierarchical UI model](#hierarchical-ui-model) below.

| Tier | Needs | UI nodes | Why |
|---|---|---|---|
| 1 | I1, I2 | U1 | Identity and review state must be readable before interacting. |
| 2 | I3, I4, I5, I6, I7, I12 | U2 | The evidence and its editable explanation are the reason for the screen; notes are directly editable in the sidebar. |
| 3 | I8 | U3 | Feedback confirms actions without competing for layout space. |
| 4 | I11 | U4 | Commands stay discoverable through compact, focus-aware hints and the `?` list without permanently taxing layout. |
| 5 | I9 (full modal), I10, I13 | U5 | Rare or blocking decisions temporarily overlay the working layout and offer cancel. |

The title uses a distinct colored background; the contextual hint block uses a
focus-colored first line, and focus is also spelled out in text so it survives
limited palettes. Colored backgrounds on chrome and status levels are allowed
and intentional: they separate chrome/status from content. Image panes keep
full brightness regardless of which sidebar pane has focus.

## Interfaces and Data

The UI is a projection of explicit inputs and model state; it does not own
fixture persistence or invent geometry.

- **Input interface:** keys and SGR mouse events from
  `game::input_decode` (including right-button motion, wheel, and modifier
  bits), plus terminal resize via `SIGWINCH` over a self-pipe. The TUI loop and
  in-process test harness share one `process_event` path; consecutive mouse
  `Hold` events are coalesced before application, and a frame is drawn after
  every input that changes state.
- **Model interface:** `SnapshotView` supplies fixture identity, references and
  candidate, approval state, working regions and their undo stack, persisted
  note/analysis state, and review state; `SnapshotMetrics` is derived/cached per
  view, alternate reference, and revision. Per-snapshot session state carries
  the human-notes buffer, baseline, and virtual-tail cursor flag (loaded with
  the cursor at the end), selection, per-pane sidebar scroll offsets,
  overlay/alternate-reference choices, and pan; active gestures, focus,
  notifications, confirmation/queue/help state, expanded sidebar pane, and
  dragged sidebar width are UI state.
- **Region contract:** bad and good regions share one numbered list of
  inclusive screen-square bounds. Overlap affects diff classification only;
  stable numbers survive edits and restarts. Disk schema, normalization, and
  validation rules are in [`SNAPSHOT_REVIEW.md` §2.3](SNAPSHOT_REVIEW.md#23-regions).
- **Notes contract:** the human-written description (`notes.md`, or legacy
  `issue.md`) is loaded into the notes pane with its trailing newline preserved
  and edited in place. Clicking past the last non-empty line places a visual
  cursor on a new line; the newline is inserted for real only when typing starts
  (and is not duplicated when a trailing newline already exists). `^s` writes
  the trimmed text directly when it differs from the baseline; unchanged/empty
  notes are skipped. Analysis is read-only and lives in a separate LLM pane.
  Exact disk/write rules are in
  [`SNAPSHOT_REVIEW.md` §2.5](SNAPSHOT_REVIEW.md#25-on-disk-write-safety).
- **Render boundary:** title, panes, overlays, diff classifications, sidebar
  panes, off-crop diff counts, selected-region detail, no-diff guidance,
  contextual hints, help panel, and modal text all derive from that model/keymap
  data. The renderer emits a cell grid with coalesced SGR changes and cursor
  moves; it never writes fixtures directly.
- **Persistence boundary:** discovery, loading, locking, atomic writes, note
  replacement/deletion, snapshot deletion, and approval transactions are owned
  by `store.rs`; exact disk and rollback rules are in
  [`SNAPSHOT_REVIEW.md` §2.5](SNAPSHOT_REVIEW.md#25-on-disk-write-safety).

## Focus and safety

There are five focus targets: **human notes** (default and initially expanded),
**image** (image and pan drawing), **regions** pane, **queue** pane, and
**LLM-notes** pane. `Tab` cycles them in that order when the sidebar fits;
clicking a pane focuses it before the click acts. Focusing a sidebar pane also
expands it to claim more of the sidebar height; all four panes use the same
expansion rule and the other three split the remainder approximately evenly.
Focus is reinforced redundantly by the contextual hint heading, the
focus-colored hint row, pane borders/editor cursor, and dimming of inactive
sidebar panes. The image itself stays full color. No single cue is load-bearing.

Character hotkeys are scoped to image focus (plus region edit keys in the
regions pane); in notes focus, letters belong to the text buffer. The notes
pane loads the persisted description with the cursor at the end, so typing
immediately appends where expected. Modal keys are explicit. Quit flows prompt
when there are dirty drafts (save all / discard all / stay) instead of silently
dropping work.

Destructive persisted cleanup always confirms: `^x` deletes the current
snapshot only after `y`, and `^e` replaces the persisted note after `y` when the
notes buffer has unsaved edits (or deletes it after `y` when the buffer is empty
or unchanged from baseline); cancel preserves the fixture/note. `^d` is the
intentional immediate revert of the current snapshot's unsaved note and region
edits to their baselines, never a persisted-file deletion.

## Hierarchical UI model

This section is the UI's information architecture (IA): it maps the priority
tiers above into a concrete node hierarchy, relative sizes, emphasis, and
conditional visibility. The needs tables, the node tables, and the
requirements-to-UI traceability check are kept as a pair so a proposed change can
be checked from either side.

Terminology: *image focus* is the image/region target, *notes focus* is the
human-notes pane, *sidebar* is the drag-resizable right column, and region overlay
labels use `N:B` / `N:G` for bad/good regions. A merged pane is the collapsed
`<ref> = current` pane shown when the reference and current render agree.

### Structural tree

```text
U0 Screen (terminal W x H)
├─ U1 Title bar (row 0, full width)
├─ U2 Evidence & sidebar region (middle rows)
│  ├─ U2.L Left column
│  │  ├─ U2.1 Pane label strip (1 row)
│  │  └─ U2.2 Image panes (reference, candidate, current, diff; collapsed to `<ref> = current` when merged)
│  └─ U2.3 Resizable sidebar (right when it fits; drag its frame)
│     ├─ U2.3.1 Human-notes pane (directly editable notes.md/issue.md)
│     ├─ U2.3.2 Regions pane (numbered list, interactive)
│     ├─ U2.3.3 Queue pane (compact entries, clickable)
│     └─ U2.3.4 LLM-notes pane (analysis.md, visible by default; ^a collapses)
├─ U3 Status/notification row (full width, 1 row; warnings/errors wrap to 2)
├─ U4 Contextual hint block (full width, fixed focus-aware height)
└─ U5 Overlay/prompt layer (when active)
   ├─ U5.1 Help panel (plain grouped list, inset above status/hints)
   ├─ U5.2 Queue modal (filters + jump)
   ├─ U5.3 Quit prompt (centered over working layout)
   └─ U5.4 Confirmation prompts (centered over working layout)
```

All image panes share one crop so the same screen square lines up across
panes; the crop favors flagged regions, clamps to the frame, can be panned, and
stays anchored during a region drag. Exact crop/layout rules:
[`SNAPSHOT_REVIEW.md` §4](SNAPSHOT_REVIEW.md#4-screen-anatomy).

### Size, emphasis, and visibility

| Node | Relative allocation | Emphasis / focus response | Visibility conditions |
|---|---|---|---|
| U1 Title bar | Fixed 1 row, full width | Strong header background and high-contrast text; segments tried in priority order and included only if they fit | Always; later shorter segments may still fit when a long earlier one is omitted, and the whole title is ellipsized if the prefix alone overflows |
| U2.L Left column | Remaining evidence width/height | Image evidence is the primary surface and stays full color even when a sidebar pane has focus | Always |
| U2.1 Pane label strip | Fixed 1 row above the image panes | Muted border/label styling; diff label appends off-view count; ellipsized when narrow | Always; stacks onto separator rows when panes stack |
| U2.2 Image panes | All remaining U2.L area split among active panes; shared crop | Active panes full brightness; overlays use tint plus labels; selected yellow, creation preview cyan | One `<ref> = current` pane when no diff (plus optional candidate pane); reference/current/diff when diff; candidate pane only when the fixture is solved, the active reference is approved, and the candidate differs from both approved and current |
| U2.3 Sidebar | Bounded right column; frame drag adjusts width within image minimum | Secondary dark/muted panes; focused pane gets a bright border/cursor and expands, non-focused sidebar panes share the remaining height and dim | Always present when terminal can fit it; visible when at least 40 columns remain for image evidence and height permits; width clamps 20..(W-40) |
| U2.3.1 Human-notes pane | One of four sidebar panes; expanded first by default | Editable text, border/cursor and `[editing]` label when focused; virtual tail cursor on click past end; dimmed when not focused | Always; loads persisted description with cursor at end (trailing newline preserved); direct typing edits it |
| U2.3.2 Regions pane | Same expansion rule when focused | Bad/good line styles; selected row highlighted; focus border | Always; `(no regions)` when empty; wheel/PgUp/Dn scroll; click selects |
| U2.3.3 Queue pane | Same expansion rule when focused | Current row highlighted; reviewed/approval/region/dirty indicators; focus border | Always; compact entries with column headers in `^o` modal; j/k/wheel browse snapshots directly, click opens row; full filter/jump remains `^o` |
| U2.3.4 LLM-notes pane | Same expansion rule when focused | Muted content shown by default (scrollable), title marks not-human-approved; hidden-line count only when collapsed with `^a` | Always; `(no llm notes)` when absent; `^a` toggles collapse/expand; wheel/PgUp/Dn scroll |
| U3 Status/notification row | 1 row normally; warnings/errors wrap to up to 2 rows | Color by info/success/warning/error level; wording carries meaning too | Always; fixed priority: notification, selected-region detail, persistent save result, no-diff/no-rationale guidance, legend if overlays are on, else blank |
| U4 Contextual hints | Fixed focus-aware height (reserves tallest focus strip to avoid layout jumps) | Low-weight chrome; first row uses focus color and focus/kind wording | Always; shows focus label, active creation kind in image focus, `?:help`, and primary per-focus actions; wraps between tokens and never truncates |
| U5 Overlay/prompt layer | Centered/inset box width-clamped to terminal; overlays only its box area | Opaque modal box drawn above working layout; title/border and explicit choices; help panel leaves U1/U3/U4 visible | Help panel on `?`; queue modal on `^o`; quit prompt only when quitting dirty; `^x`/`^e` confirmations; all offer explicit cancel/close and clip within terminal |

### Modes and transitions

| Situation | Visible / emphasized | Reduced / hidden / conditional |
|---|---|---|
| Initial arrival (any mode) | U2.3.1 notes pane focused and expanded first, cursor at end of the persisted description; U4 shows `NOTES FOCUS` and typing/cleanup hints | Image stays full color; solved goldens still start in notes so typing is consistent |
| Focus switch (`Tab` or click) | U4 heading/color, pane border/cursor, expanded-pane heights, and inactive-sidebar-pane dimming update together | Character hotkeys remain image/regions-only; letters edit text only in notes focus; image stays full color |
| Sidebar frame drag | Dragged width moves the divider live; image keeps at least 40 columns; clamped width applies immediately | Sidebar is never collapsible; only auto-hides when terminal cannot fit usable panes |
| Notes click past last line | Cursor renders on a new visual line at column 0; buffer stays clean until typing starts | If the description already ends with a newline, the existing empty final line is reused instead of adding another |
| Selected sidebar pane | Focused sidebar pane expands to take about two thirds of the extra height; other three split the remainder roughly evenly | Same rule for notes/regions/queue/LLM; notes expanded first by default |
| Overlays on vs off (`m`) | On: red/green region tints, numbered `N:B`/`N:G` labels, selected outline, legend | Off: region tints/labels/selected outline/legend hidden; active creation preview and status/editor behavior remain |
| Active region gesture | Creation: cyan preview with next-number label; move/resize: live committed geometry with selected styling | Pointer capture clamps to nearest in-pane square; crop stays anchored; `Esc` cancels the active gesture (restoring region geometry for move/resize; a pan gesture resets pan), or resets an existing pan when no drag is active |
| Alternate reference (`^r`) | Swaps reference content/label/metrics when an alternate differs | Pane set/count and crop may change because the candidate pane is tied to an approved reference; shared geometry and chrome stay aligned to the active reference |
| LLM analysis (`^a`) | Content is visible in U2.3.4 by default and scrollable/expandable; `^a` collapses or expands it | Layout of evidence is unchanged; collapsed analysis shows only a hidden-line count |
| Dirty or notification state | Title dirty markers and queue rows update; U3 shows the highest-priority notification or persistent save result | Warnings/errors persist and wrap to two rows; save confirmation remains as last result; lower status entries wait behind higher priorities |
| No diff with no rationale/regions/draft | U2.2 shows one merged `<ref> = current` pane; U3 shows next-step guidance (`type notes`, `drag regions`, `^s save`, `? help`) | Guidance is replaced by messages, selected detail, or persistent save results; with notes/analysis the rationale stays in the sidebar/panes |
| Help panel (`?`) | U5.1 shows the plain grouped key/mouse list inset above U3/U4; scrollable with PgUp/Dn, arrows, Home/End, wheel | Title/status/hints stay visible; `Esc`/`^c`/`?` close; other keys wait until close |
| Mouse wheel over pane | Hovered sidebar pane scrolls (notes pane moves editor cursor rows, clearing any virtual tail); modal/help selection or list scrolls | Does not change focus/expanded pane; image pan scrolling stays right-drag |
| Confirmation prompt (`^x`/`^e`) | U5 box states target and consequence; dirty deletion warns; `y` confirms | Other keys ignored; `Esc`/`^c` stay and preserve fixture/note; failures report U3 error and leave state intact |

### Requirements-to-UI traceability check

This traceability matrix is the explicit check between the needs tables and
the node hierarchy. A change to either side should update the other; a new
persistent element or command must either fit an existing row or displace a
lower-priority one.

Information traceability:

| Needs | Home nodes | Check against layout |
|---|---|---|
| I1, I2 | U1, U2.2, U2.3.3 | Identity, status, dirty state, flag, reference, and plain change summary are placed on row 0 in priority order; each segment is included only if it fits. Focus is repeated in U4/pane borders; queue pane carries compact review state |
| I3, I4 | U2.2, U2.3.2, U3, U4 | Image gets the largest flexible area and holds the shared crop; off-view diff count warns when cells are outside it; regions pane provides an interactive numbered list alongside overlays; selected-region detail has status priority |
| I5, I6 | U2.3.1-U2.3.4 | Sidebar width is drag-adjustable and its focused pane expands; human description, regions, queue, and LLM notes are separate peer panes rather than one scroll document; LLM content is shown by default, muted, and marked not human-approved (`^a` can collapse) |
| I7 | U2.3.1 | Human description is directly editable in the notes pane with standard word-editing/navigation chords; focus border/cursor and `[editing]` cue; cursor starts at end and can sit on a virtual new line past the end; dimming distinguishes inactive state |
| I8 | U3, U1 | Fixed status row with priority order; persistent save result; color plus wording; warnings/errors wrap to two rows; dirty/save state reflected in title |
| I9 | U2.3.3, U5.2 | Sidebar queue pane gives quick context and click-to-open; full filter/jump modal remains on demand; no permanent modal cost |
| I10, I13 | U5.3, U5.4 | Quit and cleanup confirmations are modal, centered, clipped, and explicitly cancellable |
| I11 | U4, U5.1, U1, U2.3 | Contextual hints show focus/kind and primary actions; `?` opens the complete plain list; focus is repeated by borders/cursor/dimming |
| I12 | U2.3.1, U2.3.4, U3 | Rationale lives in human notes and LLM pane; when absent in a clean no-diff state, U3 shows testable next-step guidance |

Command traceability:

| Commands | Access / nodes | Check against layout |
|---|---|---|
| C1-C3, C14 | U4/U5.1 plus global dispatch; focus cues in U4 and pane borders | Save/next/prev/quit work from any focus and are in help; focus cycles via Tab/click; quit prompts only when dirty |
| C4-C6, C8-C10 | U2.2 gestures, U2.3.2 list, and U4/U5.1 hints; image/regions dispatch | Geometry uses plain drags/keys; creation kind is in image hint heading; image-only keys do not fire in notes focus |
| C7 | U2.3.1 and U4 notes hints | Default notes focus routes letters to the description; cursor/border/`[editing]` make target unambiguous; cursor starts at end |
| C11, C12, C15, C16 | U4/U5.1 plus U2.3.1/U2.3.2/U2.3.4 for context | `^a`/paging operate on sidebar/panes; `^d` reverts note/region drafts immediately; selected pane expands via focus |
| C13, C19, C21 | U2.3, U2.3.3, U5.2, U4/U5.1 | Sidebar frame drag resizes width within image minimum; queue pane clicks open; full modal filters/jumps; mouse wheel scrolls hovered panes and open list/modal |
| C17, C18 | U4/U5.1, U5.4, U2.3.1, U1, U3 | Note and snapshot cleanup require explicit confirmation with cancel and outcome feedback; failed actions preserve fixture/note and report in U3 |
| C20 | U4, U5.1 | `?:help` is always visible in contextual hints; the complete plain grouped list opens without covering title/status/hints |

Design checks for future changes:

- Keep I1-I4 represented on an 80-column terminal without opening a modal;
  lower-priority title segments may be omitted, so critical state must also be
  present in U4 or the evidence/sidebar panes rather than relying on row 0 alone.
  A new top-tier item must displace a lower-priority surface, not silently
  reduce the image below its minimum.
- Lower-frequency I5-I6, I9 (full modal), I10, and I13 may scroll, collapse,
  drop, or become modal; they must not compete with primary evidence for fixed
  space.
- Add new commands to the single keymap/help registry and a contextual hint
  where relevant; keyboard hints must continue to be validated against dispatch.
- Reserve the hint block height across focus targets so focus changes never
  jump sidebar geometry under the mouse; keep the selected-pane expansion rule
  identical across all four sidebar panes, with notes expanded initially.

## Workflow and state audit

This audit is the completeness check behind the needs/commands tables and the
dead-end test for confusing or destructive states. A modeled workflow is only
complete when its object/action cell is supported or explicitly excluded and has
observable evidence.

### Object × action matrix

| Object | View/read | Create/edit | Remove/clear | Submit/persist | Recovery/escape |
|---|---|---|---|---|---|
| Snapshot | U1/U2 panes, title state, U2.3.3 queue pane/modal | `^k`/`^t` in-memory snapshots | `^x` after confirmation; in-memory view removed without disk | `^s` saves, moves open/solved, commits archive approval | Cancel prompt preserves fixture; failed delete keeps fixture; last deletion exits |
| Queue | `^o` modal and U2.3.3 pane | Filter/search selection only | Current snapshot deleted via `^x` (no separate delete key in queue modal) | Queue state persisted best-effort on navigation | `Esc`/`^c` close overlay; click opens row; dirty quit prompts |
| Persisted note | U2.3.1 `human notes` editor | Type directly; `^s` rewrites edited notes; `^e` confirms replace | `^e` confirms delete when buffer empty or unchanged from baseline | Store lock + atomic write; baseline refreshed; trailing newline preserved | Cancel/error preserves file and draft; `^d` restores saved text |
| Draft note/edits | U2.3.1 editor cursor/text, regions baseline | Type/arrows/Home/End/click (click past end = virtual newline); left-drag regions | `^d` reverts unsaved note and region edits to baseline | `^s` writes changed notes; `^e` replace/delete persisted | Navigation preserves sessions; virtual newline materializes only on typing; quit/delete prompts warn on dirty |
| Region | U2.2 overlays/labels; U2.3.2 list; U3 selected detail | Left-drag create/move/resize; `g` kind | Middle-click/`x`/Delete/Backspace; `[`/`]` select; `u` undo | `^s` persists in review/approval | `u` undo; drag `Esc` restores; `^d` reverts unsaved region edits; stable numbers |
| Context/analysis | U2.3.4 pane or U2.3.1 notes; `^a` toggles | Read/scroll; LLM visible by default, collapsible with `^a`; notes pane edits human text only | Not user-editable for LLM analysis | Derived from files/model | Wheel/PgUp/Dn scroll; LLM stays marked not human-approved |
| Modal/prompt | U5 box text/choices | Choice keys only (`y`, `s`, `d`, `f`, `/`, `?`, etc.) | Cancel/cancel-search/close-help | Confirmed action completes through store/state path | Explicit cancel path; unknown keys ignored; errors return to working state |

### State matrix

| State | Expected treatment | Observable evidence |
|---|---|---|
| No diff, no regions, no persisted note/analysis, no draft | Merged `<ref> = current` pane dominant; U3 next-step guidance `type notes`, `drag regions`, `^s save`, `? help` | `no-diff-confused` UI state; guidance test |
| No diff with notes/analysis | Merged pane + rationale in notes/LLM sidebar panes | `long-notes-no-regions`; sidebar tests |
| Long notes on narrow terminal | Notes pane stays editable with cursor at end; sidebar/panes fit at 80 columns; pane scrolls | `narrow-long-context`; sidebar notes test |
| Help panel open | Plain grouped list scrollable with PgUp/Dn/wheel; title/status/hints stay visible; includes sidebar frame drag | `help-panel`; help keymap/PTY tests |
| Sidebar resized | Frame drag adjusts width live; image keeps at least 40 columns; selected pane expands; image stays full color | Unit frame-drag test; `regions-bad-good-selected` expanded-pane state |
| Regions 0/1/many; delete and recreate two | Overlays tint+labels; regions pane lists/selects; delete undoable/dirty; stable shared numbering | `regions-bad-good-selected`, `good-drag-preview`, `region-delete`, `regions-recreate-two`; gesture/list tests |
| Persisted note edited vs empty/unchanged | `^e` prompts replace vs delete; cancel preserves original; success refreshes baseline/pane | `note-replace-confirm`, `note-delete-confirm`; store/workflow tests |
| Clean vs dirty snapshot deletion | Confirmation names target; dirty prompt warns drafts lost; confirm removes/advances or exits; cancel preserves | `delete-snapshot-confirm`; delete/cancel/last tests |
| Queue after deletion | Removed snapshot gone from views/sessions/reviewed; next current or exit; queue pane/modal shows remaining | `queue-after-delete`; queue/delete tests |
| Invalid/unloadable fixture/archive | Load error aborts before alternate screen; invalid archive renders `INVALID archive (...)` | Existing failure/unit tests |

### Dead-end audit

| Confusing state / intent | Visible affordance or escape | Home |
|---|---|---|
| “Nothing looks wrong—why was this captured?” | Type notes, drag regions, `^s` save/approve, `^x` delete, `?` help | U3 guidance, U2.3.1 notes, U5.4 prompt |
| “The old note is wrong and I can't remove it” | Directly edit the notes pane; `^e` replace/delete; `^d` revert | U4/U5.1 hints, U5.4 prompt, U3 outcome |
| “This fixture is obsolete” | `^x` delete snapshot with explicit `y`/cancel | U4/U5.1 hint, U5.4 prompt, U3 outcome |
| “Long note is hidden or hard to read” | Focus notes pane to expand it; notes pane scrolls with cursor/wheel; regions/queue/LLM panes expand when focused and scroll with wheel/PgUp/Dn; drag frame wider | U2.3 panes, U4 hints |
| “I have unsaved edits when deleting/quitting” | Delete prompt names dirty impact; quit prompt offers save-all/discard-all/stay; `^d` reverts edits | U5.3/U5.4 prompts, U1 dirty marker, U3 feedback |
| “I forgot a command/key” | `?:help` always in hints opens the plain grouped list; `Esc`/`?` closes | U4 hints, U5.1 help panel |

Lifecycle check: arrival → triage → inspect evidence → explain why it exists →
annotate geometry/note → submit/approve → clean up/replace/delete → recover from
save/delete failure → quit. Action safety is classified explicitly: region
geometry edits and `^d` in-memory revert are immediate (region edits are
undoable, and `^d` restores note/region baselines without touching persisted
files); `^s` save/note rewrite is recoverable through rollback; `^e` note
replacement/deletion, `^x` snapshot deletion, dirty quit, and quit save-all are
confirmed; failures preserve drafts/fixtures and report an error.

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
  modifier-drag chords. Creation kind is an explicit mode shown in the hint
  heading, and all essential actions use plain drags/clicks or keys.
- **Every region stays movable.** Large regions move by their interior, but
  thin/1×1/no-interior regions need a handle too: dragging the drawn numbered
  label moves the region. A label overlapping a different region yields to that
  region's click target rather than stealing it.
- **Every region stays resizable.** Edges and corners resize, including thin
  regions; when both edges of an axis coincide, dragging expands toward the
  pointer instead of hiding a silent validity rule.
- **Sidebar frame drags adjust width.** The sidebar is not collapsible; dragging
  its frame changes its width live from 20 columns up to terminal width minus 40,
  preserving a usable image column.
- **Preview equals commit.** Live region geometry matches what release commits;
  creation previews use a distinct cyan tint, while move/resize previews show
  the updated committed region with selected styling. Pointer capture clamps
  outside-pane motion to the nearest in-pane square. `Esc` cancels an active
  gesture instead of quitting: region drags restore original geometry and
  remove their undo entry, and a pan gesture resets pan; with no active drag,
  `Esc` resets an existing pan.
- **Overlap only changes classification.** Good regions may overlap bad regions
  freely; overlap changes diff masking, never numbering or existence.

## Contextual hints and help panel

Commands stay visible without permanently wrapping an exhaustive block across
half the shortest terminal. A compact, focus-aware hint strip sits above the
bottom edge; it shows the focus label, active creation kind in image focus, the
`?:help`, and the primary actions for that pane. Sidebar frame dragging is
listed in the help panel's Mouse group. Standard basic text-editing chords in
the notes pane (word delete/movement, buffer start/end) are intentionally not
listed in the hint strip or help panel. The strip reserves the tallest focus
variant so switching panes never shifts sidebar geometry. Tokens wrap between readable entries and are never truncated.
Alternate key aliases (such as `Backspace` alongside `x`/`Delete`) and pointer
affordances may share one token rather than each getting a separate entry.

The complete plain list lives in the `?` help panel: grouped key/gesture rows
derived from the same single keymap registry as dispatch and `--help`. It is not
searchable; it scrolls with `PgUp`/`PgDn`, arrows, Home/End, or the mouse wheel
and closes with `Esc`/`^c`/`?`, leaving the title, status row, and contextual
hints visible. Discoverability is therefore layered: the hint strip names what
matters now, `?:help` is always present, and `^o`/confirmations surface their
own keys in place. Contract tests verify every advertised command maps to its
command and the help list includes every registry entry.

## Status, errors, and modality

- The status row surfaces the most actionable feedback in a fixed priority
  order (current notification, selected-region detail, persistent save result,
  no-diff/no-rationale next-step guidance, legend). Save confirmation persists
  so it cannot flash away, while warnings/errors stay visible until replaced and
  wrap to up to two rows when needed; exact clearing/priority rules:
  [§5.5](SNAPSHOT_REVIEW.md#55-notifications).
- Feedback uses wording plus color, with distinct success/warning/error
  styling rather than color alone.
- Quit/discard flows use the modal box with explicit choices and an escape
  path. Queue browsing and `^x`/`^e` confirmation prompts reuse the same modal
  box with explicit close/confirm choices. The `?` help panel and queue modal
  are inset above the status/contextual hints so command/escape cues stay
  visible. Modals are centered or inset, width-clamped, and never draw outside
  the terminal.

## Visual prominence

The tiers are an explicit style contract, not just a verbal ordering. The named
values below are the exact rendering intent pinned by cell-style tests and
rendered UI-state snapshots.

| Tier | Surface / allocation | Background and contrast | Focus / state response | Discoverability/action salience |
|---|---|---|---|---|
| 1 U1 Title | Row 0 full width; only row that precedes all content | Deep indigo background `(20,20,40)` with high-contrast `(220,220,235)` text; greedy priority segments | Dirty/clean, flag, reference, and change summary update in place | Always first thing read; identity/state before action |
| 2 U2 Evidence & sidebar | Largest flexible middle area; left column plus drag-resizable bounded sidebar | Image panes full brightness; sidebar panes dark `(16,18,26)`/`(10,12,22)` with muted secondary styles; overlays add red/green/cyan/yellow tint plus labels | Active sidebar pane/editor bright and expanded; inactive sidebar panes dim; image panes stay full color in every focus | Evidence dominates; notes/regions/queue/LLM sit beside it; frame drag trades image width for sidebarwidth within minimums |
| 3 U3 Status | Fixed one row (up to two for warnings/errors) above hints | Dark status background with level colors: info normal, success green, warning yellow, error red; wording always included | Highest-priority item replaces lower entries; save result persists; no-diff guidance fills clean unexplained state | Surfaces confirmation/errors and next-step escape for confusing states |
| 4 U4 Contextual hints | Full width bottom, fixed focus-aware height, wrapped tokens, never truncated | Low-weight `HELP_BG (40,20,20)` / `HELP_FG (255,220,220)`; first row gets focus-colored background (image `(20,46,70)`, notes `(70,44,16)`, other panes muted accents) | Focus/kind wording, focus color, and expanded pane update with focus | Primary actions for current focus; `?:help` opens the complete list |
| 5 U5 Overlays/prompts | Centered/inset box only while active; no permanent layout cost | Opaque modal background `(24,26,40)`, border `(220,190,90)`, light text `(230,232,242)`; help list uses the same box inset above status/hints | Explicit choices (`y`/`Esc`, modal keys) and title; help scrolls and keeps title/status/hints visible | Confirmation/help choices are the most salient content while active; overlay close cue explicit |

Cross-cutting rules: inactive panes are blended strongly toward the dark
surface rather than merely losing a border highlight; focus is repeated in
contextual heading text, border/cursor, and dimming so it does not depend on
color alone; labels carry `N:B`/`N:G` and wording carries status meaning.
Colored backgrounds separate chrome (title, hints, modals, and pane surfaces)
and convey semantic levels in U3; they are never the only cue. Discoverability
is three-layered: focus-aware contextual hints, the complete plain `?` list,
and contextual salience via U3 guidance and U5 confirmation choices for states
that need an escape.

## Color and glyphs

- Title/header backgrounds: deep indigo title, focus-colored first hint row,
  dark sidebar/notes surfaces, high-contrast text.
- Region overlays: red tint for bad, green tint for good, cyan for an active
  creation drag, yellow for selected; labels use `N:B` for bad and `N:G` for
  good, carrying the region number/kind so meaning does not depend on tint
  alone. Regions pane uses matching bad/good line colors and selected-row
  highlighting; the legend states the color meanings.
- Inactive panes are blended strongly toward the dark surface rather than
  merely losing a border highlight, so focus stays obvious even on limited
  palettes.
- Overlay tints, diff classifications, off-view counts, and pane wrapping are
  derived from the same model the screen displays; the renderer never invents
  geometry.

## Edge Cases and Error Handling

- **Empty or unloadable fixtures.** No open snapshots or solved goldens is an
  error exit. Load errors (missing/unparsable screen, missing state, dimension
  mismatch, bad flags JSON, duplicate ids) abort before entering the alternate
  screen. Invalid archives render as `INVALID archive (...)` and never
  masquerade as approved; duplicate/missing region numbers are normalized
  without reuse, legacy `ignore` becomes `bad`, and invalid new regions are
  rejected before approval data is written.
- **Save, approval, note, and deletion failures.** Failed saves/approvals keep
  drafts and the notes editor intact and show an error; existing-snapshot saves
  roll back partial writes/moves, and a failed save-all keeps the quit prompt
  open with the error. Note replace/delete and snapshot deletion preserve the
  fixture/note on error and are blocked by live save locks; out-of-root deletion
  is refused. Save confirmations persist as the last result; warnings and
  errors stay visible across ordinary input and mouse holds until replaced,
  navigated away, or superseded.
- **Drafts, notes, and deletion.** Navigation preserves every snapshot's
  notes buffer/cursor (including a virtual tail line), sidebar scroll state, and
  selected/expanded pane behavior, including hidden sessions; dirty state is
  shown in the title and queue. Quitting (or advancing past the last fixture)
  with any dirty session prompts to save all, discard all, or stay. `^d` reverts
  unsaved note and region edits to baseline; `^e` replaces the persisted note
  from an edited buffer after confirmation, or deletes it when the buffer is
  empty or unchanged; `^x` deletes the snapshot after confirmation, warns about
  dirty drafts, and exits when removing the last snapshot.
- **Missing content and narrow context.** Empty human notes show an editable
  empty pane; absent LLM analysis shows `(no llm notes)`; LLM content is shown
  in its pane by default, and collapsing with `^a` reports its hidden line count. A clean no-diff snapshot with no regions,
  notes, analysis, or draft shows next-step guidance in U3. When the terminal
  cannot keep the sidebar above its minimum image width, the sidebar is omitted
  (it is not collapsible by the user); on 80 columns the sidebar is available
  with all four panes, and frame dragging clamps width to preserve 40 columns
  for image evidence. Clicking past the end of the human notes places a
  visual-only cursor on a new line; typing materializes the newline, unless a
  trailing newline already provides that line.

## QA artifacts

Named UI state snapshots under `crates/game/tests/ui_states/` are deterministic
synthetic states rendered through the normal draw path. They lock layout, copy,
focus labels, contextual hints, sidebar panes/expansion, help panel, and modal
content for the states reviewers care about—including image/notes/regions focus
with the regions pane expanded, no-diff confusion, long notes, region
delete/recreate, note replace/delete confirmations, snapshot deletion, queue
after deletion, and narrow layout/help panel—while remaining human-reviewed
artifacts: `verify` detects
drift and stale approvals, and `bless --reviewer/--note` records explicit
approval; blessing without a reviewer leaves the state pending human review and
clears any prior approval. Color, tier prominence, and focus dimming are pinned
by cell-style tests rather than plain-text snapshots. See
[`SNAPSHOT_REVIEW.md` §9](SNAPSHOT_REVIEW.md#9-verification) for the commands,
state coverage, and fixture-update review rules.

## Change checklist

Every future UI behavior/design change answers:

1. **Motivating workflow:** which user story or state prompted this?
2. **Object × action impact:** what is added, changed, removed, or found
   missing, and is it supported or explicitly excluded?
3. **Dead-end/exit path:** what confusing/empty state can occur, and what
   visible affordance or escape resolves it?
4. **Discoverability:** how will the user find the relevant action in that
   state, not just somewhere in the help panel?
5. **Destructive safety:** immediate, undoable, or confirmed? What happens to
   dirty drafts, failures, and rollback?
6. **Prominence and traceability:** which tier/node/home and prominence rule
   apply, and is the traceability row updated?
7. **Verification:** which named UI state, behavior test, and store/PTY/style
   test cover it?

Traceability is bidirectional: every need has a home/state and every command
has a home, with verification paths for both. Periodic audits revisit the
workflow/state matrices and check for untested cells rather than only the rows
already present.

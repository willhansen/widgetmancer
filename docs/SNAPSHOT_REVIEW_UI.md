# `snapshot_review` UI design

This document explains the review TUI's hierarchy, interaction model, and
visual rules. `docs/SNAPSHOT_REVIEW.md` is the complete behavior reference;
this file is the design rationale that keeps the implementation coherent when
adding features.

## User needs and jobs

A reviewer opens `snapshot_review` to answer a small set of questions in order,
usually in a few seconds per snapshot:

1. **Where am I?** Which snapshot is open, how many are in the queue, and what
   is its review state (open/solved, clean/dirty, approved flag, reference)?
2. **Does it match?** Is the current render equal to the reference? If not,
   how many cells differ, and which differences are gated vs. known-bad?
3. **What is the context?** The human notes, status/approval history, and the
   LLM analysis (collapsed by default, clearly not human-approved).
4. **What is wrong?** Mark bad regions on the shared screen-square grid and
   annotate good regions where the image is acceptable. Region numbers are the
   shared vocabulary between the picture and the written snapshot notes.
5. **How do I finish?** Type a snapshot note, save/submit with one action
   (`Ctrl+S`), and move to the next snapshot without losing drafts.

The UI is optimized for a keyboard-first reviewer who also uses the mouse for
geometry. It must be legible on an 80-column terminal, must never hide a
control behind a help mode, and must never let a keystroke edit the wrong thing
because focus is ambiguous.

## Information hierarchy

From highest to lowest priority:

| Level | Element | Why |
|---|---|---|
| 1 | Snapshot title row | Identity, solved/open state, dirty markers, focus, approved flag, reference, delta and diff counts. |
| 2 | Screen panes + context document | The evidence: shared crop of reference/candidate/current/diff, with aligned context notes on the right. |
| 3 | Snapshot note editor | The reviewer's own note; bordered and labelled with its focus state. |
| 4 | Focused status/notification row | Confirmations, save results, selected region bounds, cancellations, errors. |
| 5 | Compact controls block | Every keyboard/mouse control always visible, wrapped to terminal width. |
| 6 | Modals/overlays | Queue and quit prompt temporarily sit above all of the above and must offer an explicit cancel path. |

The title uses a distinct colored background; the controls block uses a
focus-colored first line so focus is readable even in a monochrome screenshot.
Colored backgrounds on headers are allowed and intentional: they separate
chrome (title, controls, borders) from content.

## Focus and safety

There are two primary focus targets: **image/regions** and **snapshot-note
editor**. Focus is shown in four reinforcing places:

- `focus:image` / `focus:snapshot-note` wording in the title;
- `IMAGE FOCUS` / `NOTE EDITOR FOCUS` at the start of the controls block;
- the editor border/cursor treatment and its `[editing]` label;
- **strong dimming of the inactive pane** (both image panes when editing, or
  the editor when working on the image).

Letter hotkeys are scoped to image focus only. In note-editor focus, letters
always go to the text buffer; `a`, `m`, `x`, `u`, `[` and `]` are never
silently interpreted as region commands. Clicking a pane moves focus there
before the click acts, so mouse and keyboard focus cannot diverge. Modal keys
(`Esc`, `Ctrl+C`) are explicit and never destructive without a prompt.

## Layout

```
row 0      title bar (colored background)
row 1      pane labels
row 2..    image panes (reference / candidate / current / diff) | context document
           snapshot note editor (bordered, focus-highlighted)
row -k..-1 compact controls block (all controls, wrapped)
```

- The reference and current panes share one crop, focused on the union of
  regions when present and centered otherwise. The crop is clamped to the
  frame. Right-dragging pans the shared crop (clamped); `Esc` resets the pan.
- Identical current/reference collapse into one `<reference> = current` pane.
  A committed candidate pane appears only when it differs from both. A diff
  pane uses the existing classified gated/known-bad/ignored breakdown.
- The context document column appears on terminals at least 80 columns wide and
  disappears on narrower terminals so the image keeps usable space.
- The editor height is bounded (`4..12` rows) and reserves the always-visible
  controls block plus status row, so the control block never covers content.

## Regions and gestures

Regions are inclusive screen-square bounds `[x0:y0:x1:y1]` on the shared crop.
Bad regions mark known-bad differences; good regions mark acceptable areas and
mask bad regions for diff classification. Both are first-class, numbered from a
single stable counter, and are never auto-deleted.

Mouse behavior is chosen at **mousedown** and starts only when the pointer
leaves the starting square (a click does not create or edit geometry):

- **Corner/edge**: resize the selected region along that edge, including
  thin regions (1-wide/1-high). When both edges of an axis coincide, dragging
  expands toward the pointer (so a 1x1 region expands in the drag direction).
- **Interior**: move.
- **Region label**: dragging the drawn `N:B`/`N:G` label always moves the
  region, giving thin/no-interior and 1x1 regions a reliable drag handle
  without mouse modifiers.
- **Empty space**: plain drag creates a region of the selected kind. `g`
  toggles the kind between bad and good; the controls block shows the active
  `new:bad`/`new:good` state. No modifier-drag gestures are required, avoiding
  tmux capture.
- **Middle-click**: delete the effective region under the pointer.
- **Right-drag**: pan the shared crop; `Esc` resets pan.
- **Pointer capture**: motion outside the pane clamps to the nearest in-pane
  square; release commits at the clamped position. The crop stays anchored
  during a region drag so live geometry changes do not shift the pointer's
  screen-square mapping. `Esc` cancels an active drag and restores the original
  geometry/pan without quitting.

The drag preview uses the same geometry that release commits, with a distinct
cyan tint and no hidden validity rules: good regions may be drawn anywhere and
overlap bad regions freely. Overlap changes diff masking, never numbering or
existence.

## Controls block

`F1` and the help overlay are gone. Every non-modal control is shown in a
compact block at the bottom, grouped into readable tokens and wrapped between
tokens to fit the terminal width. The block starts with the current focus, so
the same row answers both "what can I press?" and "where am I typing?".
The block is generated from the single keymap registry used by dispatch and
`--help`, so advertised controls cannot drift from behavior.

## Status, errors, and modality

- Transient notifications (created/updated/deleted region, cancelled drag,
  focus changed, pan reset) are info-level and clear on the next non-motion
  input. Save confirmations are success-level and persist in the last-result
  slot.
- Errors and quit prompts use a warning/error color and a clear recovery path
  (`Esc` stay, `d` discard & quit, `s` save all & quit).
- The queue overlay uses the same pane/cell rendering and supports filters,
  search, numeric jump, and `Esc` close.
- Modals are centered, width-clamped, and never draw outside the terminal.

## Color and glyphs

- Title/header backgrounds: deep indigo title, focus-colored controls heading,
  dark context/editor surfaces, high-contrast text.
- Region overlays: red tint for bad, green tint for good, cyan for active drag,
  yellow for selected. The legend line states these meanings.
- Inactive panes are blended strongly toward the dark surface (`dim_glyph`)
  rather than merely losing a border highlight, so focus remains obvious even
  when the terminal palette is limited.
- Overlay tints, diff classifications, and document wrapping are computed from
  the same model the screen displays; the renderer never invents geometry.

## QA artifacts

Named UI state snapshots live under `crates/game/tests/ui_states/` and are
managed by `snapshot_review ui-states` (`list`, `show`, `verify`, `bless`).
They lock layout, copy, focus labels, controls block, and modal content for the
states reviewers care about (clean image focus, dirty note editor, numbered
regions, good-drag preview, save confirmation, queue modal, quit prompt,
narrow 80-column layout). A human reviews a state in a terminal with
`ui-states show <name>` (truecolor) or reviews its plain-text diff, then records
approval with `ui-states bless ... --reviewer <name> --note <what was checked>`.

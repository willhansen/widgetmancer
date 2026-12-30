# `snapshot_review` UI design

This document explains the review TUI's hierarchy, interaction rationale, and
visual rules. [`SNAPSHOT_REVIEW.md`](SNAPSHOT_REVIEW.md) is the source of truth
for exact behavior, key bindings, layout thresholds, and verification. Update
the behavior reference first when behavior changes; change this file only when
the design intent changes.

## User needs and jobs

A reviewer opens `snapshot_review` to answer a small set of questions in order,
usually in a few seconds per snapshot:

1. **Where am I?** Which snapshot is open, how many are in the queue, and what
   is its review state (open/solved, clean/dirty, approved flag, reference)?
2. **Does it match?** Is the current render equal to the reference? If not,
   how many cells differ, and which differences are gated vs. known-bad?
3. **What is the context?** The human notes, status/approval history, and the
   LLM analysis (collapsed by default, clearly not human-approved).
4. **What is wrong?** Mark bad regions on the shared screen-square grid and cut
   good regions where a bad area should be gated/golden again. Region numbers
   are the shared vocabulary between the picture and the written snapshot notes.
5. **How do I finish?** Type a snapshot note, submit with one save action, and
   move to the next snapshot without losing drafts.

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
| 4 | Status/notification row | Confirmations, save results, selected region bounds, cancellations, errors. |
| 5 | Compact controls block | Every keyboard/mouse control always visible, wrapped to terminal width. |
| 6 | Modals/overlays | Queue and quit prompt temporarily sit above all of the above and must offer an explicit cancel path. |

The title uses a distinct colored background; the controls block uses a
focus-colored first line, and focus is also spelled out in text so it survives
limited palettes. Colored backgrounds on headers are allowed and intentional:
they separate chrome (title, controls, borders) from content.

## Focus and safety

There are two primary focus targets: **image/regions** and **snapshot-note
editor**. Focus is reinforced redundantly by the title focus token, the focus
label at the start of the controls block, the editor border/cursor and
`[editing]` label, and strong dimming of the inactive pane. No single cue is
load-bearing.

Character hotkeys are scoped to image focus; in note-editor focus, letters
belong to the text buffer. Clicking the editor or an image pane moves focus
there before the click acts, so mouse and keyboard focus cannot diverge. Exact
key behavior lives in [`SNAPSHOT_REVIEW.md` §5.2](SNAPSHOT_REVIEW.md#52-image-focus)
and [§5.3](SNAPSHOT_REVIEW.md#53-note-editor-focus).

Modal keys are explicit, and destructive quit/discard paths prompt when there
are dirty drafts instead of silently dropping work.

## Layout

```
title bar
pane labels
image panes (reference / candidate / current / diff) | context document
snapshot note editor
status/notification row
compact controls block (wrapped)
```

- Reference/current/candidate panes share one crop so the same screen square
  lines up across panes. The crop favors flagged regions, clamps to the frame,
  and can be panned; anchoring it during a region drag keeps pointer-to-square
  mapping stable. Exact crop/layout rules: [`SNAPSHOT_REVIEW.md` §4](SNAPSHOT_REVIEW.md#4-screen-anatomy).
- Identical reference/current panes collapse into one to spend space on
  evidence that differs; candidate and diff panes appear only when meaningful.
- The context document column is secondary to the image: it is dropped when
  the terminal is too narrow or short, so the image keeps usable space.
- The editor height is bounded and always reserves room for the status row and
  controls block, so chrome never covers editable content.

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
  thin/1x1/no-interior regions need a handle too: dragging the drawn numbered
  label moves the region. A label overlapping a different region yields to that
  region's click target rather than stealing it.
- **Every region stays resizable.** Edges and corners resize, including thin
  regions; when both edges of an axis coincide, dragging expands toward the
  pointer instead of hiding a silent validity rule.
- **Preview equals commit.** Drag previews use the committed geometry and a
  distinct cyan tint; pointer capture clamps outside-pane motion to the nearest
  in-pane square, and `Esc` cancels/restores instead of quitting.
- **Overlap only changes classification.** Good regions may overlap bad regions
  freely; overlap changes diff masking, never numbering or existence.

## Controls block

There is no hidden help mode. Every non-modal control is shown in a compact
block at the bottom, wrapped between readable tokens to fit the terminal width.
Its first line starts with the current focus and the active creation kind so
the same row answers "what can I press?" and "where am I typing / what will a
drag create?". It is generated from the single keymap registry shared with
dispatch and `--help`, so advertised controls cannot drift from behavior.

## Status, errors, and modality

- The status row surfaces the most actionable feedback in a fixed priority
  order (current notification, selected-region detail, persistent save result,
  legend). Save confirmation persists so it cannot flash away, while
  warnings/errors stay visible until replaced; exact clearing/priority rules:
  [§5.5](SNAPSHOT_REVIEW.md#55-notifications).
- Feedback uses wording plus color, with distinct success/warning/error
  styling rather than color alone.
- Quit/discard flows use the modal box with explicit choices and an escape
  path. Queue browsing reuses the same modal box with the same explicit close
  behavior. Modals are centered, width-clamped, and never draw outside the
  terminal.

## Color and glyphs

- Title/header backgrounds: deep indigo title, focus-colored first controls
  line, dark context/editor surfaces, high-contrast text.
- Region overlays: red tint for bad, green tint for good, cyan for active drag,
  yellow for selected; labels carry the region number/kind so meaning does not
  depend on tint alone. The legend states these meanings.
- Inactive panes are blended strongly toward the dark surface rather than
  merely losing a border highlight, so focus stays obvious even on limited
  palettes.
- Overlay tints, diff classifications, and document wrapping are derived from
  the same model the screen displays; the renderer never invents geometry.

## QA artifacts

Named UI state snapshots under `crates/game/tests/ui_states/` are deterministic
synthetic states rendered through the normal draw path. They lock layout, copy,
focus labels, controls block, and modal content for the states reviewers care
about, but remain human-approved artifacts: `verify` detects drift, while
approval records explicit review. See
[`SNAPSHOT_REVIEW.md` §9](SNAPSHOT_REVIEW.md#9-verification) for the commands,
state coverage, and fixture-update review rules.

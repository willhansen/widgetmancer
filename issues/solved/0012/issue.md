# Issue 0012

Map: cubes
Captured: 2026-10-09

## Description

Can't see correct cube sides through portal.  also the non-white parts of the conveyor belts seem to be missing.

## Resolution (2026-10-09)

Two causes:

- **Cube sides.** Same root cause as 0011: the forward terrain pass validated
  occlusion only at a column's top cell, but wrote its z-shifted wall into
  cells that may resolve through the portal to a different view frame. The wall
  is now gated by the view frame of its own cell (see 0011).
- **Conveyor belts.** The top-face pass overwrote every top face's background
  with the cube material, which clobbered a conveyor belt's intentional black
  background (its drawable colors are `[WHITE, BLACK]`). The pass now composites
  a `ConveyorBelt` over the material base instead of recoloring it. Regression
  test `conveyor_belt_on_a_raised_column_keeps_its_own_colors`.

`screen.txt` re-blessed; `screen.pre-fix.txt` is the original capture.

## Post-fix re-bless (2026-10-12)

The forward pass's wall-frame gate now also drops a column wall whose cell is
*resolved to a void portal view* while a different view frame actually paints it
(the deepest visibility has no drawable, so the flat composite falls through to a
shallower frame). This is the over-painting bug behind issues 0020/0026: a portal
sub-view of void painted its cube side over a directly-drawn cube. `screen.txt`
re-blessed; `screen.pre-fix.txt` unchanged.

## Post-fix re-bless (2026-12-27)

Partial visibility layers now clip to their owning half-plane with
angled-block edges: portal-void background tint no longer washes whole partial
cells (issue 0042), and projected walls clip to the target cell mask so
complementary direct/portal sides can share a cell without tint leaking across
the portal line (issue 0043). `screen.txt` re-blessed; `screen.pre-fix.txt`
unchanged.

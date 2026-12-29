# LLM-generated analysis (not human-approved)

## Resolution (2026-10-08)

The forward terrain pass projected each raised column at its absolute
world→screen position and gated walls with `can_see_relative_square`, which is
also satisfied by portal *sub-views*. So raised geometry was painted at its true
location even when that screen cell resolves (through the portal recursion) to a
portal view, overwriting the flat composite there:
- the portal view's red depth tint (`0.1 * depth`) was replaced by the untinted
  material blue (`96,104,128`) — "no red tint" / "floor is untinted blue";
- the wall gradient (down to near-black) overwrote the white portal surface on
  the edge diagonal — the white↔black cycling.

Fixed by making the pass portal-aware: each column is drawn at the screen cell
its FOV visibility resolves it to, with the portal rotation and red depth tint
applied to both tops and walls (see 0009 for the shared fix and tests).

`screen.txt` was re-blessed to the fixed render; `screen.pre-fix.txt` is the
original capture.

## Post-fix re-bless (2026-10-09)

The wall-frame gate added for 0010/0011 also removes a few remaining spurious
walls from this capture. `screen.txt` re-blessed; `screen.pre-fix.txt` is
unchanged (the 2026-10-08 original).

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

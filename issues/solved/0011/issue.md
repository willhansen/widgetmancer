# Issue 0011

Map: cubes
Captured: 2026-10-09

## Description

can see cube sides through portal to right. If player takes one step further to the right, large parts of the cube sides (but not all of them) abruptly vanish.

## Resolution (2026-10-09)

The forward terrain column pass checked occlusion only at each column's *top*
relative cell, then wrote the camera-facing wall up to `camera_altitude - z`
rows below it with no FOV check at the wall's own cell. On the raised `cubes`
map the z-shifted wall of a directly visible cube therefore painted into cells
the portal recursion resolves to off-board void — the same artifact class as
0009, which the top-cell check alone missed. Stepping toward the portal flipped
those cells to a direct/void resolution, so the cube side appeared to vanish
abruptly.

`Graphics::load_screen_buffer_from_terrain` now also requires a wall's cell to
resolve to the same view frame as its column (`absolute_fov_center_square`)
before writing it; a cell resolved to a different portal frame leaves the wall
unpainted. Regression test
`terrain_walls_do_not_paint_through_a_portal_view`.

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

# Issue 0057

Map: giant-staircase
Captured: 2026-12-27

## Description

Why is this part black?

## Flagged regions

1. world(61, 12)..(71, 13) — screen(37, 25)..(47, 26)

## Resolution (2026-12-27)

`load_screen_buffer_from_terrain` projects each raised column's top face to
`top_square = apparent_cell - (top_altitude - frame_altitude)`. Through the
bottom-to-top portal at `(49,10)` facing right, `frame_altitude_offset = +6`
so the lower steps' tops shift two or three rows down, leaving the cells above
them (the flagged `world(61,12)..(71,13)` rows) undrawn. Both
`draw_portal_void_background` and `Starfield::draw` still decided board-vs-void
from the FOV-resolved absolute square, which is an occupied column, so they
skipped those empty-sky cells and left them black instead of the portal-tinted
starfield.

When the raised forward pass is active, both background passes now rely on the
foreground pass's `drawn` set instead of the 2D world-occupancy guard. Added
regression test
`raised_portal_view_gaps_above_shifted_tops_get_void_background` (fails
pre-fix), saved the pre-fix render as `screen.pre-fix.txt` and re-blessed
`screen.txt`.

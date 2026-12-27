# Issue 0058

Map: giant-staircase
Captured: 2026-12-27

## Description

There's something weird going on with the portal

## Flagged regions

1. world(47, 12)..(51, 12) — screen(28, 26)..(32, 26)
2. world(50, 7)..(52, 7) — screen(31, 31)..(33, 31)
3. world(49, 2)..(65, 8) — screen(30, 30)..(46, 36)

## Resolution (2026-12-27)

`load_screen_buffer_from_terrain` drew only the resolved (topmost) visibility
layer per relative square, dropping the complementary direct layer in mixed
direct/portal cells. Shifted direct tops in those cells were never painted
(holes in regions 2/3), while a top shifting into a mixed target cell was
rejected unless the topmost target layer matched its frame (region 1).

The top pass now iterates every visibility layer, looks up the matching target
visibility with `matching_target_visibility`, and builds each top from that
layer's own absolute column drawable clipped to the target's owning mask.
Partially painted cells record their painting view frames so the portal-void
background can composite the complementary half over them while the starfield
still leaves painted terrain alone. Added regression test
`raised_mixed_portal_cells_keep_both_terrain_layers` (shown to fail pre-fix),
saved `screen.pre-fix.txt`, re-blessed this fixture and the affected solved
portal-edge fixtures, and kept the 0057 background behavior intact.

Follow-up: degenerate partial target masks (the empty complement of a cell
covered by another frame) are now treated as owning no visible characters, so
they neither paint invisible glyphs nor count as painted terrain for the
background pass. Added `raised_terrain_tops_with_visible_targets_never_fall_through_to_black`,
a projected-top coverage invariant that also fails pre-fix.

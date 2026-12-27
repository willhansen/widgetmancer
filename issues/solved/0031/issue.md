# Issue 0031

Map: giant-staircase
Captured: 2026-12-24

## Description

Why can't I see the bottom square through the portal? (region 1)

Why can I see floor where I should see space? (region 2)

Regions 3&4: can't see stars through portal.

Region 5: Outside of portal, but can't see side of stairs.

## Flagged regions

1. world(3, 8)..(6, 13) — screen(21, 25)..(24, 30)
2. world(18, 12)..(23, 14) — screen(36, 24)..(41, 26)
3. world(-10, 1)..(2, 4) — screen(8, 34)..(20, 37)
4. world(-8, 17)..(3, 20) — screen(10, 18)..(21, 21)
5. world(4, -1)..(7, 5) — screen(22, 33)..(25, 39)

## Resolution (2026-12-27)

Fixed by the raised voxel-face renderer and per-frame portal altitude offsets; the supplemental wall pass restores the stair side in region 5.

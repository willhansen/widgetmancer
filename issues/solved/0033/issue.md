# Issue 0033

Map: giant-staircase
Captured: 2026-12-24

## Description

1: background not tinted red

2: outside of portal, missing voxel sides for side of staircase

3: these block edges are kind of big. maybe a thinner line would look better?

## Flagged regions

1. world(-9, 16)..(6, 25) — screen(9, 13)..(24, 22)
2. world(-2, -2)..(9, 4) — screen(16, 34)..(27, 40)
3. world(11, 12)..(16, 12) — screen(29, 26)..(34, 26)

## Resolution (2026-12-27)

Fixed by portal-void tint (region 1), supplemental terrain walls (region 2), and thin rim glyphs (region 3).

# Issue 0042

Map: giant-staircase
Captured: 2026-12-27

## Description

Why does the portal edge in region 1 not use angled blocks for its edge?

## Flagged regions

1. world(-3, 1)..(-1, 4) — screen(13, 34)..(15, 37)

## Resolution (2026-12-27)

Fixed by clipping partial portal-void backgrounds to the resolved visibility mask with angled-block edges.

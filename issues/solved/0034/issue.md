# Issue 0034

Map: giant-staircase
Captured: 2026-12-24

## Description

Can't see staircase on other side of portal

## Flagged regions

1. world(50, 4)..(67, 14) — screen(26, 24)..(43, 34)

## Resolution (2026-12-27)

Fixed by querying FOV blockers at each view frame's own altitude so the bottom-step portal sees the upper staircase.

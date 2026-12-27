# Issue 0052

Map: giant-staircase
Captured: 2026-12-27

## Description

Inner portal edge is black instead of tinted

## Flagged regions

1. world(8, 0)..(15, 7) — screen(12, 12)..(19, 19)

## Resolution (2026-12-27)

Fixed by preserving partial-layer colors so the inner portal edge keeps its portal tint instead of black.

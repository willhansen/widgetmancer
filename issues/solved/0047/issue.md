# Issue 0047

Map: giant-staircase
Captured: 2026-12-27

## Description

Why am I seeing these ramps at the top of the voxel rather than at the player's level?

## Flagged regions

1. world(10, 7)..(10, 14) — screen(24, 24)..(24, 31)

## Resolution (2026-12-27)

Fixed by projecting ramps at their lower floor altitude from above and below.

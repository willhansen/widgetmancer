# Issue 0032

Map: giant-staircase
Captured: 2026-12-24

## Description

I just stepped onto this ramp from the left, and now the portal view looks weird.

## Flagged regions

1. world(-14, -3)..(6, 19) — screen(1, 20)..(21, 42)

## Resolution (2026-12-27)

Fixed by per-view-frame portal altitude offsets propagated through FOV and terrain projection.

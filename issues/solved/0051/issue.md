# Issue 0051

Map: giant-staircase
Captured: 2026-12-27

## Description

Why is there black here?

## Flagged regions

1. world(49, 6)..(49, 6) — screen(9, 14)..(9, 14)

## Resolution (2026-12-27)

Fixed by preserving the underlying angled-glyph foreground color as the clipped layer background instead of black.

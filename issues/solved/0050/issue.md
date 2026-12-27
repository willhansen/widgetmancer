# Issue 0050

Map: giant-staircase
Captured: 2026-12-27

## Description

Portal view edge distorted. why is it not a smooth line?

## Flagged regions

1. world(42, 16)..(45, 19) — screen(2, 2)..(5, 5)

## Resolution (2026-12-27)

Fixed by skipping partially covered character halves in the starfield so stars do not overwrite angled portal-edge glyphs.

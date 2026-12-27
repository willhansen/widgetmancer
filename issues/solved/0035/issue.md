# Issue 0035

Map: giant-staircase
Captured: 2026-12-24

## Description

view shifted as though player stepped down, but the player icon is still at the center of the upper stair, not the lower one. Also the side of a ramp looks like the side of a regular block. that feels maybe wrong?

## Flagged regions

1. world(34, 4)..(42, 16) — screen(21, 22)..(29, 34)

## Resolution (2026-12-27)

Fixed by drawing the player at the visible center on ramp altitude and rendering sloped ramp side faces.

# Issue 0043

Map: giant-staircase
Captured: 2026-12-27

## Description

Why does region 1 have portal tint outside the line of the portal?

## Flagged regions

1. world(6, 6)..(6, 6) — screen(24, 32)..(24, 32)

## Resolution (2026-12-27)

Fixed by clipping base walls to the target cell's visibility mask and compositing partial base walls in order.

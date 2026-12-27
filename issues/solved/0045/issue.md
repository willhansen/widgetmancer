# Issue 0045

Map: giant-staircase
Captured: 2026-12-27

## Description

Region 1 should be tinted red. Obscured on the other side of a portal is still on the other side of a portal. Everything over there is unambiguously at one depth, so should be marked as such for visual clarity

## Flagged regions

1. world(-8, 8)..(-2, 13) — screen(9, 25)..(15, 30)

## Resolution (2026-12-27)

Fixed by attributing unseen cells to the first portal-frame sight blocker and inheriting its portal-depth tint.

# Issue 0029

Map: cubes
Captured: 2026-10-20 (consolidates 0020, 0022, 0024)

## Description

Direct cube columns are shadowed by portals: where a portal's depth-1 sub-view
resolves a cell, the directly-visible cube (top or side) is lost, or the side
the reporter expects never lands where they read the cube's edge.

This is the umbrella for the three earlier captures that all describe the same
"the cube is right there but I can't see it" complaint:

| issue | capture | flagged cells | class |
|---|---|---|---|
| 0020 | `issues/0020` | screen `(51,34)`, `(51,35)` | **A** compositor |
| 0022 | `issues/0022` | screen `(46..48, 46..49)` | **B** wall dropped |
| 0024 | `issues/0024` | screen `(47..50, 40..44)` | **B** wall dropped |

Those directories stay in `issues/` as evidence. They are *not* moved to
`solved/`: `verify-issues` requires a matching `screen.pre-fix.txt` and a
blessed `screen.txt`, which would freeze their still-buggy renders as "fixed"
fixtures. Fix 0029, then re-bless or archive each capture on its own merits.

Minimized repro: `issues/0029/snapshot` (from 0020 screen `(51,35)`, via
`snapshot_tool minimize`; 50 renders, frame cropped to 17x12). The artifact is
at screen `(4,12)`; the capture renders byte-identically to the current tree.

## Appended note (2026-12-27)

There's definitely cube wall missing below the marked region. Appears unchanged before and after. selected region may be incorrect?

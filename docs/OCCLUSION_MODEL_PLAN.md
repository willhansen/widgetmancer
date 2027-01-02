# Raised-geometry occlusion model plan (0022/0024/0027/0029/0056)

The remaining cube/pillar issues share one missing decision in
`Graphics::load_screen_buffer_from_terrain`: a projected top or wall is gated by
the *destination cell's resolved view frame*, not by whether the projected face
actually owns any visible portion of that screen cell.

## Cases that must be distinguished

| issue | source | target cell FOV | current result | desired |
|---|---|---|---|---|
| 0022/0024 (0029 B) | portal/direct wall | other frame resolves cell to void | rejected by frame mismatch | draw side if its own face is visible |
| 0027 (0029 C) | depth-1 wall | both frames resolve cell to void | painted into void | reject; no visible surface along ray |
| 0056 | same-frame wall from pillar | same-frame floor top partially visible | wall overwrites top via clipped composite | decide whether wall or top owns each character half |
| 0020/0029 A residual | complementary tops | mixed direct/portal | R1 composites top colors | preserve, but missing walls still need this model |

## Proposed decision

For each projected face (top or wall voxel) at a screen cell, compute the set of
character halves it covers and compare against the owning visibility mask(s):

1. A face is a candidate only if its source column/layer is visible in its own
   relative cell (already true).
2. Build the face's screen-cell coverage from its projected height/face mask
   (not from the target cell's visibility mask).  The target visibility mask
   describes what remains visible *after* occlusion; it is not the face's own
   shape.
3. For the target cell, union the owning masks per character half.  A face may
   paint a half only when its own projected coverage includes that half and no
   nearer face already owns it.
4. Keep the existing direct/portal frame priority only as a tie-breaker for
   fully overlapping masks; do not reject a face merely because the topmost
   target layer belongs to another frame when that frame resolves to void and
   the face's own projection covers the visible half.
5. Painter order must include projected face depth (column/apparent row + z),
   not only source column screen cell, so a closer wall is not overwritten by
   an earlier top (0056).

## Regression cases to add first

- 0022/0024: wall from `abs(16,14)` / cube side lands on a direct-void cell and
  must paint only its computed coverage.
- 0027: the depth-1 side into `screen(29,30)/(30,30)` must remain rejected.
- 0056: cell `(19,23)`/`(19,24)` top from floor `abs(5,7)` and wall from pillar
  `abs(5,5)` must resolve by ownership; no wall-colored shadow over the top.
- Verify `solved/0009` cliff sides and `solved/0017/0018/0019` portal fixtures
  remain unchanged; blanket wall suppression is not allowed.

## Constraints

- `visibility-pairs` must stay all-complementary; this is a rendering ownership
  problem, not a FOV half-plane bug.
- Re-run `cargo test --workspace --features game/debug-tools`,
  `./snapshot-tool verify-issues`, and `./snapshot-tool visibility-pairs` on
  the cluster captures after each change.

## Progress

- R1: complementary raised top layers composite per character half.
- Partial: same-frame walls targeting a partially visible top now use the
  complement of that target mask (0056 pillar self-shadow), verified with
  `maps/occlusion-edge-cases.json` and
  `occlusion_edge_cases_map_pillar_wall_does_not_cover_visible_floor_half`.
- R2 (2026-12-31): direct (depth-0) columns in mixed cells now draw exposed
  walls into direct-owned void when all layers of the source cell are painted
  terrain; portal-void competing layers still suppress (0009). Fills the
  missing direct side in 0029 and adds pure wall cells to seven solved
  fixtures.
- Remaining: cross-frame missing side (0022/0024) and wall-over-void (0027)
  still need the full projected-coverage/occlusion decision.

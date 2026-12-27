# Line of Sight and Portal Compositing

Reference for deciding what a screen cell shows when direct terrain, projected
walls, and portal views overlap. For the rendering pipeline see
[RENDERING.md](RENDERING.md); for coordinate frames see
[COORDINATE_FRAMES.md](COORDINATE_FRAMES.md).

## Core model

- The world is a 2D grid of **world squares** (`WorldSquare`) with voxel columns
  giving height. A **terrain column** has a top face and camera-facing side
  walls.
- The **player** occupies one world square at an altitude. Character FOV is a
  2D map-space visibility calculation from that square, traced through portal
  faces. It is **not** first-person eye perspective.
- A **portal** is an opening on a square face (entrance square + direction). A
  sight line entering the opening continues from the destination face in the
  **destination frame**, which can be rotated and at a different altitude.
  `frame_altitude_offset` is the cumulative destination camera altitude relative
  to the root frame; `portal_depth` counts how many openings the ray crossed.
- A **relative (apparent) square** is an offset from the FOV root/player square.
  Its **absolute square** is the world square actually seen there after portal
  transforms. It maps to a **screen-buffer square** (two terminal characters),
  not to a single character cell.
- The **screen camera** is an oblique top-down map view centered on the player.
  Taller tops shift upward one row per altitude; camera-facing walls project
  downward into rows that correspond to other world squares. This projection is
  presentation, not the character's line of sight.
- **Screen-space overlays** (centered player arrow, HUD, FOV border) are painted
  over the world pass and are not governed by world-square line of sight.

## Two visibility domains

### 1. Character FOV: which view owns a relative square?

`Game::player_field_of_view` returns a `FieldOfViewResult`. For each relative
square, `visibilities_of_relative_square` can return multiple
`PositionedSquareVisibilityInFov` entries (different view frames, portal depths,
and partial portions). Each entry records:

- `absolute_square()` — world square actually seen;
- `portal_depth()` — portal crossings on that ray (0 = direct);
- `portal_rotation_from_relative_to_absolute()` — accumulated destination-frame
  rotation (quarter turns counter-clockwise);
- `frame_altitude_offset()` — cumulative destination camera altitude relative to
  the root frame;
- `square_visibility_in_absolute_frame()` — full or partial coverage, stored as
  a `SquareVisibility` half-plane (split per character half when drawn).

A portal is an aperture, not an opaque surface: a ray through the opening
continues in the destination frame; a ray hitting the surrounding wall or frame
sees that solid surface. Character FOV resolves direct versus portal ownership,
the owning frame, and coverage.

`cell_visibility_plan(relative_square)` returns the cell's visibility layers
sorted bottom-to-top (`sorted_by_draw_order`: ascending portal depth, then a
deterministic absolute-square/rotation tie-break; highest depth is last/topmost).
The FOV invariant is that layers sharing a relative square have complementary
half-plane coverage (direct vs portal edge), so ordering only picks which
complementary layer is the topmost/resolved one; it is not a universal rule
that portal depth beats line of sight across cells (see below).
`resolved_visibility(relative_square)` is the plan's topmost layer;
`matching_target_visibility` asks the same plan for the topmost layer in a
given view frame. The terrain pass uses the plan's resolved layer to pick the
column at a relative square; the flat path (`drawable_at_relative_square`)
layers all plan layers bottom-to-top.

### 2. Screen presentation: which face is drawn in a target cell?

The oblique terrain pass projects tops and camera-facing walls of visible columns
into screen-buffer squares. A column visible in character FOV does **not** own
every target cell its projected top or wall overlaps: projection can land on a
cell whose FOV visibility belongs to another view (direct void or a portal
frame). For every projected face, compare the face's source frame with the
**target cell's** owning view (`resolved_visibility` at the target relative
square). Projection alone grants no ownership.

## Priority rules

1. **Line of sight decides priority, not portal depth across cells.**
   `portal_depth() > 0` means the ray crossed portals; it does not by itself
   make a portal view beat a direct surface at a different relative square. The
   nearest visible thing along the ray wins. Do not use `portal_depth` to compare
   faces across cells; keep `sorted_by_draw_order` only as the deterministic
   per-square draw order. Within one relative square the FOV invariant is that
   overlapping direct/portal visibilities are complementary half-planes, so the
   depth-ordered topmost visibility (`resolved_visibility`) owns that cell's
   portal portion without implying cross-cell occlusion.

2. **Inside an aperture, the portal view replaces what is behind the opening.**
   The destination frame is shown instead of the wall/backdrop the portal is
   mounted on. The portal frame and surrounding solid wall keep their cells.

3. **Near opaque geometry occludes the portal.**
   Terrain faces, portal frames, entities, etc. between the viewer and the
   opening win over the portal image. "Near" means nearer along the character's
   line of sight, not nearer on screen: oblique projection can place a farther
   wall lower on screen.

4. **The target cell's owning view gates projected faces.**
   - Portal-owned cells are not overwritten by projected faces from behind or
     around the aperture. A wall projected from the step the character stands on
     is a screen presentation of that step, not something seen through the
     portal; if the target cell looks through the opening, it shows the
     destination view.
   - Direct cells outside the aperture still show exposed faces where the target
     cell is direct-owned, the wall's source frame matches that cell's owning
     frame, and the face is exposed toward the camera.

5. **Partial edge cells split by coverage.**
   Where the aperture covers only part of a cell, the direct face gets its
   visible portion and the portal view gets its portion, using the owning
   visibility half-plane. Do not let one whole cell arbitrarily erase the other.

6. **With multiple portals, the nearest visible aperture wins.**
   Deeper portal views appear only through nearer openings; nearer frames and
   opaque geometry clip them. Portal tint reflects crossing count, not draw
   priority.

7. **Check wall targets using the target cell's view.**
   A wall from a column visible in one view must check the FOV ownership of the
   cell it projects into (`field_of_view.resolved_visibility` at the wall's
   relative square). Direct visibility of the source column does not permit
   painting a cell owned by another view frame.

## Worked example: staircase beside a portal

Map `giant-staircase`: player at `(7,10)`, altitude `7`, facing screen-down
(south). The top step is solid at `x=4..10, y=7..13`, top altitude `7` (solid
`z=0..6`). A portal opening spans `y=9..11` on the west side of `x=7`; its
destination is six levels lower (`frame_altitude_offset = -6`).

- The top step's south wall (`y=7`, `x=4..10`, `z=0..6`) projects onto screen
  columns `sx=22..28`, rows `sy=32..38`. Without a portal this is a solid
  `7×7` wall face.
- Lower-left cells whose rays pass through the portal opening are
  **portal-owned**: the character sees the destination staircase/void there.
  The projected south wall of the player's own step must not overwrite them.
- Cells outside the aperture are **direct-owned**: the exposed wall draws there.
- Cells at the aperture boundary can be mixed direct and portal; they should
  split by coverage.

Rows `sy=34..38` of the projection, classified by FOV visibility (`P` =
portal-owned, `W` = direct-owned wall, `M` = mixed direct/portal edge):

```text
        16 17 18 19 20 21 22 23 24 25 26 27 28
34       P  P  P  P  P  P  P  M  W  W  W  W  W
35       P  P  P  P  P  P  P  M  W  W  W  W  W
36       P  P  P  P  P  P  M  W  W  W  W  W  W
37       P  P  P  P  P  P  M  W  W  W  W  W  W
38       P  P  P  P  P  P  M  W  W  W  W  W  W
```

Rule 4 keeps `P` from being overwritten by the staircase wall; rule 4's direct
case keeps `W` visible outside the aperture; rule 5 splits the `M` edge cells.

## Implementation status

- `load_screen_buffer_from_fov` (flat boards) layers every visibility per
  relative square via `drawable_at_relative_square`; partially visible squares
  are wrapped in `PartialVisibilityDrawable`, which uses angled block characters
  per character half.
- `load_screen_buffer_from_terrain` (raised boards) uses `resolved_visibility`
  for column tops and gates projected tops and walls on the target cell's view
  frame (`same_view_frame`: root square, rotation, and altitude offset),
  dropping cross-frame projections. It draws the whole raised scene after the
  screen is cleared; the flat path is not composited underneath it.
- Partial cells share `composite_visibility_clipped_glyphs` in `graphics.rs`:
  fully covered character halves take the layer fill, while partially covered
  halves draw the angled-block edge in the layer color over the existing cell
  content. When the existing content is itself an angled partial glyph (portal
  void tint or portal wall), its foreground color becomes the background so the
  complementary half shows that tinted layer instead of black (issues
  0051/0052). This is used by portal-void backgrounds, base walls, and the
  queued supplemental-wall layers.
- The starfield skips partially covered character halves of a visibility mask
  so stars never overwrite the angled-block boundary line of a portal edge
  (issue 0050); fully covered halves of split cells can still receive stars.
- Portal-void background tint (`draw_portal_void_background`) clips to the
  resolved visibility mask; partial portal cells no longer tint the whole cell
  (issue 0042).
- Base walls clip to the target cell's owning visibility mask. A partial base
  wall is composited immediately (preserving painter order) and recorded as a
  partial base wall so a supplementary frame (direct vs portal edge) can fill
  the complementary side later (issue 0043).
- A supplementary pass restores direct walls from source columns hidden in the
  root visibility by an altitude-shifted portal view: target cells with a
  matching frame receive the wall, mixed direct/portal void edges split by
  mask, and existing full-cell painted portal views keep priority (issue 0033
  region 2).
- Ramps are floor tiles at their lower altitude (`ramp_z`): player altitude on
  a ramp derives from the tile, ramp tops always project at that floor altitude
  (both from below and above), and their lower solid voxels render normal wall
  faces (issues 0035.2/0044 region 2/0046/0047/0048). Gameplay treats ramps
  like floor: level or down as usual, and while standing on a ramp the player
  may step up one vertical step onto an adjacent block (issue 0049).
- Portal shadow attribution: a completely unseen screen cell is traced in each
  portal view frame to its first sight-blocking column. If that blocker is
  visible at portal depth > 0 in the same frame, the shadow inherits that
  portal-depth tint (issue 0045; trace records `shadowed_by(x,y)`). Direct
  (depth 0) shadows remain untinted until non-portal shadow tinting is added.
- Partially visible shifted top faces keep their angled-block representation
  (issue 0044 region 3): those cells are genuinely partial in FOV because
  adjacent staircase blockers shadow each other from the player's altitude.
- On raised grids the forward pass can shift a column top off its FOV cell,
  leaving empty sky above it. Portal-void tint and the starfield skip their
  2D world-occupancy guard when that pass is active and rely on the foreground
  `drawn` set instead, so those gaps show tinted void/stars rather than black
  (issue 0057).
- The raised top pass iterates all visibility layers per relative cell (not
  only `resolved_visibility`) and matches each layer to the target cell's
  same-frame visibility mask, so mixed direct/portal cells keep both raised
  tops rather than dropping the lower layer or rejecting shifted tops (issue
  0058). Complementary partial tops composite per character half using the
  existing visible color as the angled-block background, preserving both layer
  colors rather than overwriting one with black (0020/0029/0060/0061). Partial
  terrain paints are tracked per view frame so portal-void background can
  composite the complementary half over them.
- The `M` cells above are the target behavior; remaining gaps are height/face
  visibility (hidden faces behind blockers/apertures) rather than mask splitting.

## Code map

- `crates/game/src/game/mod.rs` — `Game::player_field_of_view`,
  `FrameFovBlockers` (per-frame altitude sight blockers),
  `update_screen_from_draw_buffer` (pass order).
- `crates/game/src/fov_stuff.rs` — `FieldOfViewResult`,
  `PositionedSquareVisibilityInFov`, `SquareVisibility`,
  `visibilities_of_relative_square`, `cell_visibility_plan`,
  `sorted_by_draw_order`, `resolved_visibility`, `ViewFrame`,
  `drawable_at_relative_square`
  (visibilities are indexed flat on first query; the draw cache shares one
  `Rc<FieldOfViewResult>`).
- `crates/game/src/graphics.rs` — `load_screen_buffer_from_fov` (flat path),
  `load_screen_buffer_from_terrain` (oblique forward voxel pass),
  `draw_portal_void_background`.
- `crates/game/src/graphics/starfield.rs` — portal-frame-aware starfield/void.
- `crates/game/src/graphics/drawable.rs` — `DrawableEnum`,
  `PartialVisibilityDrawable`.
- `crates/terminal_rendering/src/screen.rs` —
  `world_square_to_screen_buffer_square`,
  `world_square_and_altitude_to_screen_buffer_square`.

## Checklist for renderer changes

1. Which relative square / screen-buffer square is the target, and which FOV
   visibility/frame owns it?
2. Does the projected face come from the same frame as the target cell?
3. Is coverage full or partial? Apply the owning half-plane split; do not let
   one whole cell erase the other.
4. Is a nearer opaque surface already blocking it along the line of sight?
5. Add a regression for frame-mismatched target cells, mixed partial edges, and
   multiple portals; do not use portal depth as a priority shortcut.

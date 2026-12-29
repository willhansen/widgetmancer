# LLM-generated analysis (not human-approved)

## Resolution (2026-10-06)

Fixed by the screen-space `UiLayer`. The border was authored in player-relative
world squares and projected through `Screen`'s camera, so `q`/`e` view rotation
turned it. `crates/game/src/graphics/fov_border.rs` now paints into a
`terminal_rendering::ui_layer::UiLayer` (no camera) positioned by screen offset
from the player's screen square, so it is a static UI element again.
Regression test: `border_is_independent_of_camera_rotation` compares the layer
across all four rotations.

The "interesting rotated frame as reference" wish is recorded in
`docs/vision/ideas.md`; the buggy output itself was not saved.

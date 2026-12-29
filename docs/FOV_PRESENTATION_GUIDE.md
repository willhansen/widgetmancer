# Field of View and Screen Presentation: A Conceptual Guide

What the player character can see and what the screen should show are related
but distinct. This guide describes the intended visibility model in plain
terms. How the screen represents partial visibility (glyph shapes, colors, and
animation) is a separate rendering concern; see [RENDERING.md](RENDERING.md)
for the current pipeline and [OCCLUSION_MODEL_PLAN.md](OCCLUSION_MODEL_PLAN.md)
for active raised-geometry work.

## 1. Two different questions

**Character visibility (field of view).** From the player's world position and
height, which solid columns, floors, and portal views can the character
perceive? This is a map-space calculation, not a first-person eye view. A sight
line that enters a portal opening continues in the destination world, and what
the character sees through the opening replaces the wall or backdrop behind it.

**Screen presentation (the oblique camera).** The screen shows a top-down
oblique view centered on the player. Taller columns shift their tops upward,
and their camera-facing sides project downward, often over screen areas that
represent other world squares: floor, lower steps, or empty space.

A vertical face is therefore not a world square the character has line of
sight *to*. A cube side belongs to a column the character can see; the screen
camera is what presents it below the top. A face is legitimate when its source
column is character-visible and the face is exposed to the screen camera, even
if it appears over places the character does not directly see as surfaces.

## 2. Objects and partial visibility

- **Floor and tops** are horizontal surfaces. A column's top is visible when
  the column is in view and nothing taller blocks it.
- **Columns, pillars, and ledges** are stacks of solid cells. Only the side
  facing the bottom of the screen is exposed to the screen camera; a side is
  exposed where the neighboring column in that direction is lower or empty.
- **Ramps** are non-solid pass-through voxels above a required supporting
  floor, shown as one bottom-face glyph painted on that floor. The supporting
  floor is the only surface; standing on a ramp allows stepping up one block to
  an adjacent surface, while other moves follow normal level/down rules.
- **Void** is empty or off-board space with no surface. It may show background
  but contains no solid object.
- **Portals** are openings in a solid face. Inside the opening the screen shows
  the destination instead of the wall that would otherwise be there; the frame
  and surrounding wall still show normally. Nearer opaque geometry can hide the
  portal view, and a deeper portal is visible only through a nearer opening.
  A view reached without crossing an opening is a **direct view**; one seen
  through an opening is a **portal view** and is marked with tint. Tint belongs
  only to the portion of the screen actually showing that portal view.
- **Partial visibility** means an occluding edge, ledge, or portal aperture
  hides part of an object or area. Show the visible part; do not show the
  hidden part.
- **Overlapping views** can meet in one screen area, each covering a different
  part. Each belongs to only its part; neither may take the whole area, erase
  the other, or spill tint beyond its portion.
- **Projected faces** are tops or sides that land on a screen area away from
  their source column. That area may represent another world square, empty
  space, or another view; landing there does not give the face ownership of it.

## 3. Portal elevation and traversal

Each portal face has an elevation: the height where its opening sits. By
default this is the supporting floor altitude at that square; maps may specify
explicit entrance and exit elevations. A portal is a pose transform: planar
rotation/translation plus the height change from entrance to exit.

Movement stays portal-agnostic. The player has a start square and a relative
end square; local movement rules decide whether that relative step is allowed,
with or without a portal. Passing through a portal changes the absolute pose,
including height, but there is no special portal step-up rule. Local floor is
authoritative for standing: for a traversable portal, the transformed arrival
must land on valid local support. An exit with no floor, or an elevation that
does not land on support, makes the portal view-only rather than creating an
invisible floor.

For presentation, a portal view frame has an effective camera altitude equal to
the viewer altitude shifted by the portal height changes along the chain. The
portal opening projects at its entrance-face elevation relative to the viewer.
The opening’s held screen area and the destination terrain inside it must shift
together. Character FOV visibility masks remain map-space regions; when a face
at a given height is presented, its mask is projected with that face.

The current model does not give an opening a finite vertical extent or model a
separate eye height; elevation positions the opening plane. Deeper portals
compose these transforms.

## 4. Rules for what should be visible

1. **Character visibility selects columns and views.** Only columns the
   character can perceive contribute tops or sides, including columns seen only
   through a portal or only partially.
2. **The screen camera selects faces.** Show the top and exposed camera-facing
   side of each visible column where the oblique presentation puts them. Direct
   character line of sight to the world squares under a projected side is not
   required.
3. **Each visible part has one owner.** A part of the screen can show at most
   one surface or view: a face shows only where its own presented shape covers
   that part and no nearer surface or competing view owns it. Where views share
   an area, each gets its own part; where a face overlaps only part of a
   visible top, clip the face to the remaining part.
4. **Nearness is along the sight line, not screen height or portal depth.**
   Nearer opaque geometry hides farther geometry and the portal behind it. A
   farther wall can appear lower on screen without being nearer. Crossing more
   portals does not by itself beat a direct surface elsewhere. Within one view,
   a nearer surface in the same area beats a farther face.
5. **Projection alone grants no ownership.** A face must not spill over areas
   showing another view or a portal destination. Conversely, an area being
   empty or showing another view is not by itself a reason to drop an exposed
   face that genuinely appears in the free part there.
6. **Background fills only unclaimed space.** Portal tint, portal-void
   background, and starfield show only where they own empty space and no solid
   surface has claimed it.

use std::collections::{HashMap, HashSet};
use std::fmt::Debug;
use std::io::Write;
use std::time::Duration;
use crate::LogicalTime;

use euclid::*;
use rgb::RGB8;

use glyph::glyph_constants::*;

use crate::fov_stuff::{
    portal_tint_strength, FieldOfViewResult, FovBlockerSource,
    PositionedSquareVisibilityInFov, SquareVisibility, ViewFrame,
};
use crate::render_trace::{FrameTrace, LayerAction, LayerKind, TraceEvent, TraceViewFrame};
use crate::game::{
    ConveyorBelt, DeathCube, FloatingEntityId, FloatingEntityTrait, FloatingHunterDrone, VoxelGrid,
    VoxelMaterial, FLOOR_LAYER_Z,
};
use crate::graphics::drawable::{
    ArrowDrawable, BrailleDrawable, ConveyorBeltDrawable, Drawable, DrawableEnum,
    LayeredDrawable, OffsetSquareDrawable, PartialVisibilityDrawable, SolidColorDrawable,
    TextDrawable,
    remap_floating_square_drawables_through_portals,
};
use crate::graphics::screen::{
    CharacterGridInScreenBufferFrame, Screen,
};
pub use crate::num::ToPrimitive;
use crate::piece::{Piece, Upgrade};
use crate::portal_geometry::PortalGeometry;
use crate::{
    DoubleGlyphFunctions, PieceType, RIGHT_I,
};
use terminal_rendering::*;

pub(crate) mod drawable;

pub mod animations;
pub use animations::*;

pub mod starfield;
use starfield::Starfield;

pub mod fov_border;
use fov_border::FovBorder;

pub mod hud;
pub use hud::{
    compute_hud_layout, compute_report_layout, draw_status_toast, gameplay_legend_widget,
    report_legend_widget, HudCanvas, HudLayout, HudWidget, LegendPlacement, ReportLayout,
    ReportPrompt,
};

pub mod game_colors {
    use super::*;

    pub const EXPLOSION_COLOR: RGB8 = BLACK; //RGB8::new(200, 200, 255);
    pub const SELECTOR_COLOR: RGB8 = RGB8::new(255, 64, 0);
    pub const ENEMY_PIECE_COLOR: RGB8 = WHITE;
    pub const DANGER_SQUARE_COLOR: RGB8 = GREY_RED;
    pub const PATH_COLOR: RGB8 = MAGENTA;
    pub const RED_PAWN_COLOR: RGB8 = RED;
    pub const BLINK_EFFECT_COLOR: RGB8 = COBALT_BLUE;
    pub const SPEAR_COLOR: RGB8 = MAROON;
    pub const HUNTER_DRONE_COLOR: RGB8 = BRICK_RED;
    pub const SIGHT_LINE_SEEKING_COLOR: RGB8 = GREEN;
    /// The shrinking outline of a numbered box falling off the board edge.
    pub const FALLING_BOX_COLOR: RGB8 = WHITE;
}
use game_colors::*;

pub type FloorColorFunction = fn(WorldSquare) -> RGB8;

/// Character used for a terrain wall cell.
const TERRAIN_WALL_CHAR: char = '▒';
/// Dark base of the wall gradient (bottom of a stack).
const TERRAIN_WALL_BASE: RGB8 = RGB8::new(24, 24, 36);
/// Checker block size, in world squares — matches the floor pattern's own
/// 3-square pattern.
const CHECKER_BLOCK: i32 = 3;

/// The base color a wall gradient runs toward for a square's material. Kept
/// clearly darker than the top face so a cube's vertical side reads differently
/// from its top and a step reads as a step rather than a walkable surface
/// (issue 0015). For a tint it is a darkened shade of the material; the floor
/// layer keeps a neutral slate.
fn terrain_tint(material: VoxelMaterial) -> RGB8 {
    match material {
        VoxelMaterial::Tint(color) => scale_rgb(color, WALL_TINT_SHADE),
        VoxelMaterial::Floor => RGB8::new(64, 64, 82),
    }
}

/// How dark a tinted square's wall runs relative to its top. Below 1 so the
/// wall never matches the top's light checker color.
const WALL_TINT_SHADE: f32 = 0.5;

/// Fraction up the stack for a wall voxel, 0 at the floor layer and 1 at the top.
fn wall_gradient_t(z: i32, top_voxel: i32) -> f32 {
    if top_voxel <= FLOOR_LAYER_Z {
        return 1.0;
    }
    let span = (top_voxel - FLOOR_LAYER_Z) as f32;
    (((z - FLOOR_LAYER_Z) as f32) / span).clamp(0.0, 1.0)
}

/// 3-square block checker parity; `true` selects the light shade.
fn checker_light(x: i32, y: i32, z: i32) -> bool {
    let block = |v: i32| v.div_euclid(CHECKER_BLOCK);
    (block(x) + block(y) + block(z)).rem_euclid(2) == 0
}

fn scale_rgb(color: RGB8, factor: f32) -> RGB8 {
    let scale = |v: u8| ((v as f32) * factor).round().clamp(0.0, 255.0) as u8;
    RGB8::new(scale(color.r), scale(color.g), scale(color.b))
}

/// A brightened top-face color for the drop-off rim. The rim marks a top
/// face's far (screen-up) edge where the terrain falls away, so a raised cube
/// reads as a cube against the dark void instead of a flat dark patch
/// (issue 0003: "difficult to see the edges of the cube").
fn terrain_rim_color(top_color: RGB8) -> RGB8 {
    lerp_rgb(top_color, RGB8::new(225, 232, 255), 0.5)
}

fn lerp_rgb(a: RGB8, b: RGB8, t: f32) -> RGB8 {
    let t = t.clamp(0.0, 1.0);
    let mix = |x: u8, y: u8| (x as f32 * (1.0 - t) + y as f32 * t).round() as u8;
    RGB8::new(mix(a.r, b.r), mix(a.g, b.g), mix(a.b, b.b))
}

#[derive(Clone)]
pub enum FloorColorEnum {
    Function(FloorColorFunction),
    Solid(RGB8),
}

impl FloorColorEnum {
    pub fn color_at(&self, world_square: WorldSquare) -> RGB8 {
        match self {
            FloorColorEnum::Function(f) => f(world_square),
            FloorColorEnum::Solid(color) => *color,
        }
    }
}

/// Composite a masked face/background over the glyphs already in a cell.
/// Fully covered character halves take `full_glyph`; partially covered
/// halves keep the cell's underlying color and draw the angled-block edge in
/// `visible_color`. This is the shared vocabulary used by
/// every partial visibility layer (void background, walls, supplemental).
fn composite_visibility_clipped_glyphs(
    existing: DoubleGlyph,
    mask: SquareVisibility,
    full_glyph: Glyph,
    visible_color: RGB8,
) -> DoubleGlyph {
    let bias_direction = mask
        .visible_portion()
        .expect("partial visibility has a half-plane")
        .direction_away_from_plane();
    let character_portions = mask.split_into_character_visibilities();
    [0, 1].map(|i| match character_portions[i] {
        None => full_glyph,
        Some(portion) => {
            if portion.at_least_partially_covers_unit_square() {
                let character = half_plane_to_angled_block_character(portion, bias_direction);
                // Existing content may itself be an angled partial glyph
                // whose visible half is drawn in its foreground color over a
                // black/underlying background (e.g. a portal wall or portal
                // void tint). Use that foreground color as the base so the
                // complementary half of this cell shows the other layer
                // instead of black (issues 0051/0052).
                let base_color = existing[i].get_solid_color().unwrap_or_else(|| {
                    if existing[i].has_fg() {
                        existing[i].fg_color
                    } else {
                        existing[i].bg_color
                    }
                });
                Glyph::new(character, visible_color, base_color)
            } else {
                existing[i]
            }
        }
    })
}

/// Visibility mask in screen orientation (the relative frame rotated by the
/// camera rotation).
fn screen_oriented_mask(
    visibility: &PositionedSquareVisibilityInFov,
    screen_rotation_quarter_turns: i32,
) -> SquareVisibility {
    visibility
        .square_visibility_in_relative_frame()
        .rotated(-screen_rotation_quarter_turns)
}

fn terrain_wall_color(
    material: VoxelMaterial,
    z: i32,
    top_voxel: i32,
    tint_strength: f32,
) -> RGB8 {
    tint_color(
        lerp_rgb(
            TERRAIN_WALL_BASE,
            terrain_tint(material),
            wall_gradient_t(z, top_voxel),
        ),
        RED,
        tint_strength,
    )
}

/// Attribute a completely unseen screen cell to the first sight-blocking
/// column on a portal frame's ray. The shadow inherits the blocker's portal
/// depth tint, so an occluded region beyond a portal-owned blocker still reads
/// as being at that portal depth (issue 0045).
/// One projected terrain wall waiting to be composited into a target screen
/// square. `mask` is already in screen orientation.
struct TerrainLayer {
    cell: ScreenBufferSquare,
    face_color: RGB8,
    mask: SquareVisibility,
    source_square: Option<WorldSquare>,
    source_relative: Option<WorldStep>,
    frame: Option<TraceViewFrame>,
    z: Option<i32>,
}

fn trace_frame_of(visibility: &PositionedSquareVisibilityInFov) -> TraceViewFrame {
    let center = visibility.absolute_fov_center_square();
    TraceViewFrame {
        root: center,
        rotation_quarter_turns: visibility
            .portal_rotation_from_relative_to_absolute()
            .quarter_turns(),
        altitude_offset: visibility.frame_altitude_offset(),
    }
}

fn trace_mask(mask: &SquareVisibility) -> String {
    if mask.is_fully_visible() {
        "full".to_string()
    } else {
        format!("partial:{}", mask.as_string())
    }
}

/// A partial half-plane can be the degenerate complement of a cell that is
/// fully covered by another frame (as_string renders it as spaces); it owns no
/// visible character area and must not paint or count as a terrain layer.
fn visibility_has_visible_characters(mask: &SquareVisibility) -> bool {
    mask.is_fully_visible() || !mask.as_string().trim().is_empty()
}

pub struct Graphics {
    pub screen: Screen,
    draw_buffer: HashMap<WorldSquare, DrawableEnum>,
    /// Which view frames painted each screen cell during the raised terrain
    /// forward pass, so partially painted cells can let complementary
    /// background layers composite over the unpainted half.
    terrain_painted_frames: HashMap<ScreenBufferSquare, Vec<ViewFrame>>,
    active_animations: Vec<AnimationEnum>,
    floor_animation: Option<AnimationEnum>,
    selectors: Vec<SelectorAnimation>,
    start_time: LogicalTime,
    /// Logical time of the frame currently being built. Animations spawned by
    /// game logic between frames are stamped with this so their phase is
    /// deterministic and independent of the wall clock (roadmap W.A).
    current_time: LogicalTime,
    floor_color_enum: FloorColorEnum,
    pub tint_portals: bool,
    pub render_portals_with_line_of_sight: bool,
    /// Whether the raised-terrain forward column pass runs. Debug-only toggle
    /// (`snapshot_tool render --no-terrain-pass`): disabling it falls back to
    /// the legacy inverse composite so the forward pass can be isolated.
    pub terrain_forward_pass: bool,
    /// Pure top-down presentation: flatten altitude shifts and draw no
    /// camera-facing column sides. The flat FOV composite supplies the top
    /// surfaces at their world-square screen positions.
    pub top_down_view: bool,
    /// Debug-only pass isolation toggles (all on by default).
    pub terrain_tops: bool,
    pub terrain_walls: bool,
    pub supplemental_walls: bool,
    pub portal_void_background: bool,
    pub starfield_enabled: bool,
    /// Snap-family hysteresis memory for floating squares, keyed by entity
    /// id. Owned here (not on the entities) because family history is a
    /// rendering concern — as far as an entity knows, it is just a square
    /// at a position. Entries for entities not drawn since the last
    /// `display()` are swept, so despawned entities cannot leak.
    floating_entity_family_memory: HashMap<FloatingEntityId, usize>,
    floating_entities_drawn_this_frame: HashSet<FloatingEntityId>,
    /// Floating entities held to render at a non-zero static altitude. They are
    /// kept out of the planar `draw_buffer` and composited by the altitude
    /// overlay pass instead, so they don't also appear at ground level.
    floating_entity_overlay: HashMap<WorldSquare, DrawableEnum>,
    floating_entity_altitudes: HashMap<WorldSquare, i32>,
    /// Debug-only render overlays (roadmap W.G). Off by default; harmless when
    /// off, so no feature gate is needed.
    pub debug_overlay: DebugOverlayFlags,
    /// Off-board background stars. Stateless; see `starfield`.
    starfield: Starfield,
    /// Static border around the player's FOV. Stateless; see `fov_border`.
    fov_border: FovBorder,
    /// Supplemental terrain walls queued for target cells the base pass could
    /// not paint (hidden source columns and mixed direct/portal void edges).
    pending_terrain_layers: Vec<TerrainLayer>,
    /// Opt-in render provenance; `None` during normal gameplay draws.
    frame_trace: Option<FrameTrace>,
    /// Color of the last non-player world layer painted onto the screen
    /// center cell, if any. Used to dim/tint the centered player overlay when
    /// foreground geometry occludes the player (issue 0036).
    center_occluder_color: Option<RGB8>,
    /// Screen-space overlay for UI content. Composited over the world pass and
    /// under the debug overlays; see `terminal_rendering::ui_layer`.
    ui: UiLayer,
}

/// Toggles for the live debug overlay.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct DebugOverlayFlags {
    /// Mark the screen-center square with a magenta cross.
    pub screen_center: bool,
    /// Mark the screen origin (top-left world square) with a magenta corner.
    pub screen_origin: bool,
}

impl Graphics {
    pub fn new(terminal_width: u16, terminal_height: u16, start_time: LogicalTime) -> Graphics {
        let mut g = Graphics {
            screen: Screen::new(terminal_width, terminal_height),
            draw_buffer: HashMap::default(),
            terrain_painted_frames: HashMap::default(),
            active_animations: vec![],
            floor_animation: None,
            selectors: vec![],
            start_time,
            current_time: LogicalTime::ZERO,
            floor_color_enum: FloorColorEnum::Function(Graphics::big_chess_pattern),
            tint_portals: true,
            render_portals_with_line_of_sight: true,
            terrain_forward_pass: true,
            top_down_view: false,
            terrain_tops: true,
            terrain_walls: true,
            supplemental_walls: true,
            portal_void_background: true,
            starfield_enabled: true,
            floating_entity_family_memory: HashMap::new(),
            floating_entities_drawn_this_frame: HashSet::new(),
            floating_entity_overlay: HashMap::new(),
            floating_entity_altitudes: HashMap::new(),
            debug_overlay: DebugOverlayFlags::default(),
            starfield: Starfield::new(),
            fov_border: FovBorder::new(),
            pending_terrain_layers: vec![],
            frame_trace: None,
            center_occluder_color: None,
            ui: UiLayer::new(terminal_width, terminal_height),
        };
        g.screen.fill_screen_buffer(BLACK);
        g
    }

    pub fn begin_frame_trace(
        &mut self,
        frame_id: u64,
        cell_filter: Option<HashSet<ScreenBufferSquare>>,
    ) {
        self.frame_trace = Some(FrameTrace::new(frame_id, cell_filter, 50_000));
    }

    pub fn take_frame_trace(&mut self) -> Option<FrameTrace> {
        self.frame_trace.take()
    }

    fn trace_glyph_snapshot(&self, cell: ScreenBufferSquare) -> Option<DoubleGlyph> {
        self.frame_trace.as_ref()?;
        let squares = self
            .screen
            .screen_buffer_square_to_both_screen_buffer_character_squares(cell);
        let width = self.screen.terminal_width();
        let height = self.screen.terminal_height();
        let mut out = [Glyph::new(' ', WHITE, BLACK); 2];
        for (i, pos) in squares.into_iter().enumerate() {
            if pos.x < 0 || pos.y < 0 || pos.x >= width || pos.y >= height {
                continue;
            }
            out[i] = self.screen.screen_buffer[pos.x as usize][pos.y as usize];
        }
        Some(out)
    }

    fn traced_screen_snapshot(&self) -> Option<Vec<Vec<Glyph>>> {
        self.frame_trace.as_ref()?;
        Some(self.screen.screen_buffer.clone())
    }

    fn record_screen_diff_trace(
        &mut self,
        before: Option<Vec<Vec<Glyph>>>,
        kind: LayerKind,
        detail: &str,
    ) {
        let Some(before) = before else { return };
        let width = self.screen.terminal_width();
        let height = self.screen.terminal_height();
        let mut changes: Vec<(ScreenBufferSquare, DoubleGlyph, DoubleGlyph)> = Vec::new();
        for y in 0..height {
            let mut char_x = 0;
            while char_x < width {
                let x = char_x;
                if x < 0 || y < 0 || x >= self.screen.terminal_width() || y >= self.screen.terminal_height() {
                    char_x += 2;
                    continue;
                }
                let cell = ScreenBufferSquare::new(x / 2, y);
                let before_pair = [
                    before[x as usize][y as usize],
                    before[(x + 1).min(width - 1) as usize][y as usize],
                ];
                let after_pair = [
                    self.screen.screen_buffer[x as usize][y as usize],
                    self.screen.screen_buffer[(x + 1).min(width - 1) as usize][y as usize],
                ];
                let same = (0..2).all(|i| {
                    before_pair[i].character == after_pair[i].character
                        && before_pair[i].fg_color == after_pair[i].fg_color
                        && before_pair[i].bg_color == after_pair[i].bg_color
                });
                if !same {
                    changes.push((cell, before_pair, after_pair));
                }
                char_x += 2;
            }
        }
        for (cell, before_pair, after_pair) in changes {
            let Some(trace) = self.frame_trace.as_mut() else {
                return;
            };
            if !trace.should_record(cell) {
                continue;
            }
            trace.record(TraceEvent {
                order: 0,
                cell,
                kind,
                action: LayerAction::Applied,
                source_square: None,
                source_relative: None,
                frame: None,
                z: None,
                mask: "screen".to_string(),
                detail: detail.to_string(),
                glyph_before: Some(before_pair),
                glyph_after: Some(after_pair),
            });
        }
    }

    fn terrain_wall_glyphs_for_mask(
        &self,
        cell: ScreenBufferSquare,
        color: RGB8,
        mask: SquareVisibility,
    ) -> DoubleGlyph {
        if mask.is_fully_visible() {
            [
                Glyph::new(TERRAIN_WALL_CHAR, color, color),
                Glyph::new(TERRAIN_WALL_CHAR, color, color),
            ]
        } else {
            let existing = self.glyphs_at_screen_square_or_black(cell);
            composite_visibility_clipped_glyphs(
                existing,
                mask,
                Glyph::solid_fg(color),
                color,
            )
        }
    }

    fn glyphs_at_screen_square_or_black(
        &self,
        square: ScreenBufferSquare,
    ) -> DoubleGlyph {
        let buffer_squares = self
            .screen
            .screen_buffer_square_to_both_screen_buffer_character_squares(square);
        let width = self.screen.terminal_width();
        let height = self.screen.terminal_height();
        buffer_squares.map(|pos| {
            if pos.x >= 0 && pos.y >= 0 && pos.x < width && pos.y < height {
                self.screen.screen_buffer[pos.x as usize][pos.y as usize]
            } else {
                Glyph::new(' ', WHITE, BLACK)
            }
        })
    }

    fn note_center_world_writer(
        &mut self,
        cell: ScreenBufferSquare,
        source_square: Option<WorldSquare>,
        color: RGB8,
    ) {
        let center = self.screen.screen_center_as_screen_buffer_square();
        if cell != center {
            return;
        }
        let center_world = self.screen.screen_center_as_world_square();
        if source_square == Some(center_world) {
            self.center_occluder_color = None;
        } else {
            self.center_occluder_color = Some(color);
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn record_trace(
        &mut self,
        cell: ScreenBufferSquare,
        kind: LayerKind,
        action: LayerAction,
        source_square: Option<WorldSquare>,
        source_relative: Option<WorldStep>,
        frame: Option<TraceViewFrame>,
        z: Option<i32>,
        mask: String,
        detail: impl Into<String>,
        glyph_before: Option<DoubleGlyph>,
    ) {
        if self.frame_trace.is_none() {
            return;
        }
        let glyph_after = self.trace_glyph_snapshot(cell);
        let Some(trace) = self.frame_trace.as_mut() else {
            return;
        };
        if !trace.should_record(cell) {
            return;
        }
        trace.record(TraceEvent {
            order: 0,
            cell,
            kind,
            action,
            source_square,
            source_relative,
            frame,
            z,
            mask,
            detail: detail.into(),
            glyph_before,
            glyph_after,
        });
    }

    /// Resize all terminal-sized buffers (world screen and UI overlay).
    pub fn resize_terminal(&mut self, terminal_width: u16, terminal_height: u16) {
        self.screen.resize(terminal_width, terminal_height);
        self.ui.resize(terminal_width, terminal_height);
    }

    pub fn start_time(&self) -> LogicalTime {
        self.start_time
    }

    /// The logical time this frame was drawn at (the clock the starfield and
    /// animations read). Captured so a snapshot can be re-rendered byte-for-byte.
    pub fn current_time(&self) -> LogicalTime {
        self.current_time
    }

    /// Set the logical time animations spawned this frame should be stamped
    /// with. Called by the render path and by the driver before input handling.
    pub fn set_current_time(&mut self, time: LogicalTime) {
        self.current_time = time;
    }

    #[allow(dead_code)]
    fn count_braille_dots_in_square(&self, square: WorldSquare) -> u32 {
        return if self
            .screen
            .world_square_is_at_least_partially_on_screen(square)
        {
            count_braille_dots(
                self.screen
                    .get_screen_buffered_glyph(
                        self.screen
                            .world_square_to_left_screen_buffer_character_square(square),
                    )
                    .character,
            )
        } else {
            0
        };
    }

    pub fn clear_draw_buffer(&mut self) {
        self.draw_buffer.clear();
        self.floating_entity_overlay.clear();
        self.floating_entity_altitudes.clear();
    }

    #[allow(dead_code)]
    fn draw_braille_point(&mut self, pos: WorldPoint, color: RGB8) {
        self.draw_naive_braille_line(pos, pos, color);
    }

    /// Animations draw after the floor and pieces, so what's beneath them in
    /// the draw buffer is final; alpha can be resolved immediately per square.
    fn draw_transparent_glyphs_at_squares(
        &mut self,
        glyph_map: HashMap<WorldSquare, DoubleGlyphWithTransparency>,
    ) {
        for (world_square, above) in glyph_map {
            let below = self
                .draw_buffer
                .get(&world_square)
                .map(|drawable| drawable.to_glyphs())
                .unwrap_or_else(Glyph::transparent_square_glyphs);
            let composited: DoubleGlyph = [
                above[0].over_solid_glyph(below[0]),
                above[1].over_solid_glyph(below[1]),
            ];
            self.draw_buffer
                .insert(world_square, TextDrawable::from_glyphs(composited).to_enum());
        }
    }
    fn draw_drawables_at_squares<T: Drawable>(&mut self, drawable_map: HashMap<WorldSquare, T>) {
        for (world_square, drawable) in drawable_map {
            self.draw_drawable_to_draw_buffer(world_square, &drawable);
        }
    }

    pub fn set_solid_floor_color(&mut self, new_color: RGB8) {
        self.floor_color_enum = FloorColorEnum::Solid(new_color)
    }
    pub fn floor_color_at_square(&self, square: WorldSquare) -> RGB8 {
        self.floor_color_enum.color_at(square)
    }

    fn draw_naive_braille_line(&mut self, start_pos: WorldPoint, end_pos: WorldPoint, color: RGB8) {
        let drawables = BrailleDrawable::line(start_pos, end_pos, color);
        self.draw_drawables_at_squares(drawables);
    }

    pub fn clear_floor_animation(&mut self) {
        self.floor_animation = None
    }

    /// Locally even `x+y` — the light squares of a checkerboard.
    pub fn square_is_light(square: WorldSquare) -> bool {
        (square.x + square.y) % 2 == 0
    }
    pub fn big_chess_pattern(square: WorldSquare) -> RGB8 {
        let y = square.y % 6 < 3;
        let x = square.x % 6 < 3;

        if x ^ y {
            BOARD_BLACK
        } else {
            BOARD_WHITE
        }
    }
    pub fn get_drawable_for_square_from_draw_buffer(
        &self,
        world_square: WorldSquare,
    ) -> Option<&DrawableEnum> {
        self.draw_buffer.get(&world_square)
    }

    pub fn print_draw_buffer(&self, center: WorldSquare, radius: u32) {
        let l = 2 * radius + 1;
        for row in 0..l {
            let y = center.y + radius as i32 - row as i32;
            let row_string = (0..l)
                .into_iter()
                .map(|column| center.x - radius as i32 + column as i32)
                .map(|x| {
                    if let Some(drawable) = self.draw_buffer.get(&point2(x, y)) {
                        drawable.to_glyphs().to_string()
                    } else {
                        TextDrawable::new("**", RED, BLACK, false)
                            .to_glyphs()
                            .to_clean_string()
                    }
                })
                .fold(String::new(), |acc, other| acc + &other)
                + &Glyph::reset_colors();
            println!("{}", row_string);
        }
    }
    pub fn display_headless(&mut self) {
        self.display(&mut None);
    }

    pub fn display(&mut self, optional_writer: &mut Option<Box<dyn Write>>) {
        if optional_writer.is_some() {
            self.screen.update_screen(optional_writer.as_mut().unwrap());
        }
        self.screen.current_screen_state = self.screen.screen_buffer.clone();
        // frame boundary: drop family memory of entities no longer drawn
        let drawn = std::mem::take(&mut self.floating_entities_drawn_this_frame);
        self.floating_entity_family_memory
            .retain(|id, _| drawn.contains(id));
    }

    pub fn maybe_drawable_for_rel_square_of_fov(
        &self,
        fov: &FieldOfViewResult,
        rel_square: WorldStep,
    ) -> Option<DrawableEnum> {
        fov.drawable_at_relative_square(
            rel_square,
            Some(&self.draw_buffer),
            self.tint_portals,
            self.render_portals_with_line_of_sight,
        )
    }

    /// Composite the FOV into the screen buffer and return the set of screen
    /// squares that were filled, so the starfield pass can avoid overwriting
    /// them (a portal view can occupy off-board screen cells).
    pub fn load_screen_buffer_from_fov(
        &mut self,
        field_of_view: &FieldOfViewResult,
    ) -> HashSet<ScreenBufferSquare> {
        self.pending_terrain_layers.clear();
        self.terrain_painted_frames.clear();
        self.center_occluder_color = None;
        let mut drawn: HashSet<ScreenBufferSquare> = HashSet::new();
        for screen_square in self.screen.all_screen_squares() {
            let world_square = self
                .screen
                .screen_buffer_square_to_world_square(screen_square);

            let relative_world_square = world_square - field_of_view.root_square();
            let maybe_unrotated =
                self.maybe_drawable_for_rel_square_of_fov(field_of_view, relative_world_square);

            if let Some(unrotated) = maybe_unrotated {
                let glyph_before = self.trace_glyph_snapshot(screen_square);
                drawn.insert(screen_square);
                let rotated: DrawableEnum =
                    unrotated.rotated(-self.screen.rotation().quarter_turns());
                let flat_glyphs = rotated.to_glyphs();
                let flat_color = if flat_glyphs[0].has_fg() {
                    flat_glyphs[0].fg_color
                } else {
                    flat_glyphs[0].bg_color
                };
                self.screen
                    .draw_glyphs_straight_to_screen_square(flat_glyphs, screen_square);
                self.note_center_world_writer(screen_square, Some(world_square), flat_color);
                self.record_trace(
                    screen_square,
                    LayerKind::Base,
                    LayerAction::Applied,
                    Some(world_square),
                    Some(relative_world_square),
                    None,
                    None,
                    "drawable".to_string(),
                    "flat FOV drawable_at_relative_square",
                    glyph_before,
                );
            }
        }
        drawn
    }

    /// Forward voxel pass: paint top faces, camera-facing walls, and the floor
    /// layer's exposed edge, far-to-near, instead of the flat inverse FOV map.
    ///
    /// Only used when the grid has more than one level (see
    /// `VoxelGrid::max_top_altitude`), so flat grids keep the legacy path
    /// byte-for-byte. Stack geometry is placed at the screen square it is
    /// *seen* at through the portal-recursive FOV (not its absolute
    /// projection), and is red-tinted by portal depth like the flat composite,
    /// so a cube viewed through a portal is raised at the portal's apparent
    /// cell instead of overwriting the portal view at its true location. Writes
    /// outside the FOV frame are dropped, since the camera follows the player's
    /// surface and pushes nearby walls below the frame otherwise.
    ///
    /// Top faces reuse the FOV/draw-buffer lookup, so visibility, partial
    /// shadows, and entity overlays still apply; the square's material recolors
    /// the *background* only, leaving the glyph (`#`, piece, player) visible.
    /// Partially-visible top faces keep their angled-block representation.
    /// The caller fills the screen with black first and does not run the flat
    /// FOV composite underneath; this pass draws the whole raised scene.
    pub fn load_screen_buffer_from_terrain(
        &mut self,
        field_of_view: &FieldOfViewResult,
        terrain: &VoxelGrid,
        sight_radius: u32,
    ) -> HashSet<ScreenBufferSquare> {
        let mut drawn: HashSet<ScreenBufferSquare> = HashSet::new();
        self.terrain_painted_frames.clear();
        // Cells painted by a masked base wall. Supplemental walls from a
        // complementary frame are still allowed to fill the other half.
        let mut partial_base_walls: HashSet<ScreenBufferSquare> = HashSet::new();
        let rotation = self.screen.rotation().quarter_turns();
        let toward_camera = self.screen.screen_step_to_world_step(SCREEN_STEP_DOWN);
        let center = self.screen.screen_center_as_screen_buffer_square();
        // The border sits at `radius + 1`; content is clamped to it so a wall
        // projected down by the camera altitude cannot spill past the frame.
        let frame_extent = sight_radius as i32 + 1;
        let within_frame = |square: ScreenBufferSquare| {
            let offset = square - center;
            offset.x.abs() <= frame_extent && offset.y.abs() <= frame_extent
        };

        // Draw the terrain per (relative cell, visibility layer): a mixed
        // direct/portal cell owns complementary half-planes, so both columns
        // can still be visible in their halves even though only the topmost
        // layer wins the flat drawable lookup. Each layer's top is clipped to
        // the target cell's owning visibility (or the source mask when the
        // target is unseen). Iterating cells (rather than collapsing each
        // absolute column to its single shallowest view) keeps raised terrain
        // in every view it is visible through: a column seen both directly and
        // through a portal is drawn at both cells. Collapsing to the direct
        // (shallowest) view dropped the portal copy whenever the direct cell
        // was off the terminal, leaving the flat checkerboard at the portal
        // cell and making the terrain pop when the player stepped through
        // (issue 0013). Relative cells are sorted so painter-order ties are
        // deterministic (the FOV set is unordered).
        let surface_heights: HashMap<WorldSquare, i32> = terrain.surface_heights().into_iter().collect();
        let mut relative_squares: Vec<WorldStep> = field_of_view
            .at_least_partially_visible_relative_squares_including_subviews()
            .into_iter()
            .collect();
        relative_squares.sort_by_key(|relative| (relative.x, relative.y));
        let mut columns: Vec<(WorldSquare, i32, PositionedSquareVisibilityInFov)> = relative_squares
            .into_iter()
            .flat_map(|relative| {
                let plan = field_of_view.cell_visibility_plan(relative);
                plan.layers()
                    .iter()
                    .filter_map(|visibility| {
                        let square = visibility.absolute_square();
                        let top_voxel = *surface_heights.get(&square)?;
                        Some((square, top_voxel, *visibility))
                    })
                    .collect::<Vec<_>>()
            })
            .collect();
        let frame_column_key = |square: WorldSquare, visibility: &PositionedSquareVisibilityInFov| {
            let center = visibility.absolute_fov_center_square();
            (
                square.x,
                square.y,
                center[0],
                center[1],
                visibility
                    .portal_rotation_from_relative_to_absolute
                    .quarter_turns(),
                visibility.frame_altitude_offset(),
            )
        };
        let is_resolved_layer = |visibility: &PositionedSquareVisibilityInFov| {
            field_of_view
                .cell_visibility_plan(visibility.relative_square())
                .resolved()
                .is_some_and(|resolved| resolved.same_view_frame(visibility))
        };
        let processed_frame_columns: HashSet<_> = columns
            .iter()
            .filter(|(_, _, visibility)| is_resolved_layer(visibility))
            .map(|(square, _, visibility)| frame_column_key(*square, visibility))
            .collect();
        // Painter's order: far (small screen row) first, near (large) last, so a
        // nearer column overwrites the wall it stands in front of.
        columns.sort_by_key(|&(square, _, visibility)| {
            let cell = self
                .screen
                .world_square_to_screen_buffer_square(
                    field_of_view.root_square() + visibility.relative_square(),
                );
            (cell.y, square.x, square.y)
        });

        let camera_altitude = self.screen.camera_altitude();
        for (square, top_voxel, visibility) in columns {
            let apparent_cell = self
                .screen
                .world_square_to_screen_buffer_square(
                    field_of_view.root_square() + visibility.relative_square(),
                );
            let frame_altitude = camera_altitude + visibility.frame_altitude_offset();
            let tint_strength = if self.tint_portals {
                portal_tint_strength(visibility.portal_depth())
            } else {
                0.0
            };
            // The face toward the screen bottom is the camera-facing side in
            // the view frame this column is seen through; map that direction
            // back into the column's absolute frame.
            let toward_camera_abs = visibility
                .portal_rotation_from_relative_to_absolute()
                .rotate_vector(toward_camera);
            let material = terrain.material_at(square);
            // Walls normally follow the resolved layer; the supplemental pass
            // restores direct-frame walls hidden by altitude-shifted portal
            // views. A direct column in a mixed cell whose other layers are
            // all painted terrain still has an exposed side projecting below
            // its top into direct-owned void (issue 0029), even though the
            // portal layer resolves the cell. When a competing layer is void,
            // the cell is a portal aperture onto empty space and the wall must
            // stay hidden instead of showing through it (issue 0009).
            let resolved_layer = is_resolved_layer(&visibility);
            let mixed_cell_layers_all_painted = field_of_view
                .cell_visibility_plan(visibility.relative_square())
                .layers()
                .iter()
                .all(|layer| self.draw_buffer.contains_key(&layer.absolute_square()));
            let draw_this_columns_walls = resolved_layer
                || (visibility.portal_depth() == 0 && mixed_cell_layers_all_painted);

            for z in (FLOOR_LAYER_Z..=top_voxel).rev() {
                if !terrain.is_solid_at(square.x, square.y, z) {
                    continue;
                }
                let neighbor = square + toward_camera_abs;
                if draw_this_columns_walls
                    && !terrain.is_solid_at(neighbor.x, neighbor.y, z)
                {
                    let wall_square = apparent_cell + vec2(0, -(z - frame_altitude));
                    // The wall is written up to `camera_altitude - z` rows below
                    // the column's (occlusion-checked) top cell, so its own cell
                    // may resolve to something else entirely. If that cell is a
                    // different view frame — a portal view of void or another
                    // region — the wall must not paint over it (issue 0009's
                    // artifact, which the top-cell check alone missed because it
                    // only validated `visibility.relative_square()`).
                    let wall_relative =
                        visibility.relative_square() + toward_camera * (frame_altitude - z);
                    // The wall's own cell may resolve through the portal to a
                    // different view frame (issue 0009). Gate as before, but also
                    // drop a wall whose cell is *resolved to a void view* while a
                    // different frame actually paints it: the deepest visibility
                    // there has no drawable, so the flat composite falls through to
                    // the painted frame, and a wall from the void frame would paint
                    // over it. This is the reported bug (0026, `world(16,28)`): a
                    // portal sub-view of void painting its cube side over a
                    // directly-drawn cube. Suppression-only, so it cannot add
                    // walls the frame gate had already dropped.
                    let wall_layers = field_of_view
                        .presented_layers_at(wall_relative, toward_camera);
                    let resolved = wall_layers.last().copied();
                    let base_frame_matches = resolved
                        .map(|topmost| topmost.same_view_frame(&visibility))
                        .unwrap_or(true);
                    let deepest_is_void = resolved
                        .map(|topmost| {
                            !self.draw_buffer.contains_key(&topmost.absolute_square())
                        })
                        .unwrap_or(false);
                    let wall_frame_matches = if base_frame_matches && deepest_is_void {
                        let painted_frame_differs = wall_layers
                            .iter()
                            .rev()
                            .find(|candidate| {
                                self.draw_buffer.contains_key(&candidate.absolute_square())
                            })
                            .map(|painted| !painted.same_view_frame(&visibility))
                            .unwrap_or(false);
                        !painted_frame_differs
                    } else {
                        base_frame_matches
                    };
                    let wall_mask_desc = resolved
                        .map(|v| trace_mask(&v.square_visibility_in_absolute_frame()))
                        .unwrap_or_else(|| "no_target_visibility".to_string());
                    if !self.terrain_walls {
                        // Debug-only isolation: leave the cell untouched.
                    } else if wall_frame_matches && within_frame(wall_square) {
                        let color =
                            terrain_wall_color(material, z, top_voxel, tint_strength);
                        // The wall is clipped to the target cell's owning
                        // visibility mask. A partial target queues a masked
                        // layer instead of painting the whole cell, so a
                        // complementary frame (direct vs portal edge) can
                        // occupy the other side (issue 0043).
                        let mut target_mask = resolved
                            .map(|target| screen_oriented_mask(&target, rotation))
                            .unwrap_or_else(SquareVisibility::new_fully_visible);
                        if base_frame_matches
                            && target_mask.is_partially_visible()
                            && resolved.is_some_and(|target| target.absolute_square() != square)
                        {
                            if let Some(portion) = target_mask.visible_portion() {
                                if let Some(complement) =
                                    SquareVisibility::from_visible_half_plane(portion.complement())
                                {
                                    target_mask = complement;
                                }
                            }
                        }
                        let glyph_before = self.trace_glyph_snapshot(wall_square);
                        let glyphs =
                            self.terrain_wall_glyphs_for_mask(wall_square, color, target_mask);
                        self.screen
                            .draw_glyphs_straight_to_screen_square(glyphs, wall_square);
                        self.note_center_world_writer(wall_square, Some(square), color);
                        self.record_trace(
                            wall_square,
                            LayerKind::Wall,
                            LayerAction::Applied,
                            Some(square),
                            Some(visibility.relative_square()),
                            Some(trace_frame_of(&visibility)),
                            Some(z),
                            wall_mask_desc,
                            format!(
                                "target_rel({},{}) painter_order partial={}",
                                wall_relative.x,
                                wall_relative.y,
                                !target_mask.is_fully_visible()
                            ),
                            glyph_before,
                        );
                        drawn.insert(wall_square);
                        if !target_mask.is_fully_visible() {
                            partial_base_walls.insert(wall_square);
                        }
                        let painted_frames = self
                            .terrain_painted_frames
                            .entry(wall_square)
                            .or_default();
                        let frame = visibility.view_frame();
                        if !painted_frames.contains(&frame) {
                            painted_frames.push(frame);
                        }
                    } else {
                        let reason = if !within_frame(wall_square) {
                            "out_of_frame"
                        } else if !base_frame_matches {
                            "target_frame_mismatch"
                        } else {
                            "issue_0026_void_view_painted_elsewhere"
                        };
                        self.record_trace(
                            wall_square,
                            LayerKind::Wall,
                            LayerAction::Rejected,
                            Some(square),
                            Some(visibility.relative_square()),
                            Some(trace_frame_of(&visibility)),
                            Some(z),
                            wall_mask_desc,
                            reason,
                            None,
                        );
                    }
                }

                if !terrain.is_solid_at(square.x, square.y, z + 1) {
                    // A ramp is a floor tile at its lower altitude; its column's
                    // top voxel index is that floor altitude.
                    let top_altitude = z + 1;
                    let top_square = apparent_cell + vec2(0, -(top_altitude - frame_altitude));
                    let top_target_relative = visibility.relative_square()
                        - toward_camera * (top_altitude - frame_altitude);
                    let top_target_vis = field_of_view
                        .presented_resolved_visibility(top_target_relative, toward_camera);
                    let top_target_visibility = field_of_view
                        .presented_matching_target_visibility(
                            top_target_relative,
                            &visibility,
                            toward_camera,
                        );
                    // The target cell's owning visibility decides which
                    // half-plane is visible there: a partial target clips the
                    // full source face, while a full target replaces a partial
                    // source face (pillar black tops, issues 0037/38/40).
                    let effective_partial_mask = match top_target_visibility {
                        Some(target) => {
                            let mask = target.square_visibility_in_relative_frame();
                            if mask.is_fully_visible() {
                                None
                            } else {
                                Some(mask)
                            }
                        }
                        None => {
                            let mask = visibility.square_visibility_in_relative_frame();
                            if mask.is_fully_visible() {
                                None
                            } else {
                                Some(mask)
                            }
                        }
                    };
                    let top_mask_desc = match effective_partial_mask {
                        Some(mask) => trace_mask(&mask),
                        None => "full".to_string(),
                    };
                    if let (Some(target), Some(mask)) =
                        (top_target_visibility, effective_partial_mask)
                    {
                        if !visibility_has_visible_characters(&mask)
                            || !visibility_has_visible_characters(
                                &target.square_visibility_in_relative_frame(),
                            )
                        {
                            self.record_trace(
                                top_square,
                                LayerKind::Top,
                                LayerAction::Rejected,
                                Some(square),
                                Some(visibility.relative_square()),
                                Some(trace_frame_of(&visibility)),
                                Some(z),
                                top_mask_desc,
                                format!(
                                    "empty_target_mask target_rel({},{})",
                                    top_target_relative.x, top_target_relative.y
                                ),
                                None,
                            );
                            continue;
                        }
                    }
                    if !self.terrain_tops {
                        continue;
                    }
                    if !within_frame(top_square) {
                        self.record_trace(
                            top_square,
                            LayerKind::Top,
                            LayerAction::Rejected,
                            Some(square),
                            Some(visibility.relative_square()),
                            Some(trace_frame_of(&visibility)),
                            Some(z),
                            top_mask_desc,
                            "out_of_frame",
                            None,
                        );
                        continue;
                    }
                    // A raised top shifts up into a row belonging to another
                    // relative square; it may only paint there if that target
                    // cell is owned by the same view frame (issue 0009/0033).
                    if top_target_vis.is_some() && top_target_visibility.is_none() {
                        self.record_trace(
                            top_square,
                            LayerKind::Top,
                            LayerAction::Rejected,
                            Some(square),
                            Some(visibility.relative_square()),
                            Some(trace_frame_of(&visibility)),
                            Some(z),
                            top_mask_desc,
                            format!(
                                "target_frame_mismatch target_rel({},{})",
                                top_target_relative.x, top_target_relative.y
                            ),
                            None,
                        );
                        continue;
                    }
                    // Build this layer's own top drawable from its absolute
                    // column; partial visibility is applied in the relative
                    // frame before the screen rotation below.
                    let maybe_top = self.draw_buffer.get(&square).cloned().map(|raw| {
                        let mut drawable = raw.rotated(
                            -visibility
                                .portal_rotation_from_relative_to_absolute
                                .quarter_turns(),
                        );
                        if let Some(mask) = effective_partial_mask {
                            drawable = DrawableEnum::PartialVisibility(
                                PartialVisibilityDrawable::from_partially_visible_drawable(
                                    &drawable, mask,
                                ),
                            );
                        }
                        if self.tint_portals {
                            let strength = portal_tint_strength(visibility.portal_depth());
                            if strength > 0.0 {
                                drawable = drawable.tinted(RED, strength);
                            }
                        }
                        drawable
                    });
                    if let Some(top) = maybe_top {
                        let is_partial = matches!(top, DrawableEnum::PartialVisibility(_));
                        let rotated: DrawableEnum = top.rotated(-rotation);
                        let mut glyphs = rotated.to_glyphs();
                        if let Some(ramp_z) = terrain.ramp_at(square) {
                            if !is_partial {
                                let triangle = if frame_altitude <= ramp_z {
                                    UP_POINTING_TRIANGLE
                                } else {
                                    DOWN_POINTING_TRIANGLE
                                };
                                for glyph in glyphs.iter_mut() {
                                    if glyph.character == UP_POINTING_TRIANGLE
                                        || glyph.character == DOWN_POINTING_TRIANGLE
                                    {
                                        glyph.character = triangle;
                                    }
                                }
                            }
                        }
                        if !is_partial {
                            // Material recolors the *background* of a plain top
                            // face or of an entity sitting on it. A conveyor
                            // belt is its own pattern (white glyphs on black),
                            // so composite it over a material base rather than
                            // clobbering its background.
                            let color = tint_color(
                                self.terrain_top_color(square, z, material),
                                RED,
                                tint_strength,
                            );
                            if matches!(top, DrawableEnum::ConveyorBelt(_)) {
                                glyphs = glyphs.drawn_over(DoubleGlyph::solid_color(color));
                            } else {
                                glyphs[0].bg_color = color;
                                glyphs[1].bg_color = color;
                                // Rim the top face's far (screen-up) drop-off
                                // edge so the cube silhouette reads. Only plain
                                // tops (no glyph of their own) get the rim.
                                if !glyphs[0].has_fg() && !glyphs[1].has_fg() {
                                    let far_neighbor = square - toward_camera_abs;
                                    let far_is_lower = terrain
                                        .surface_at(far_neighbor)
                                        .map_or(true, |height| height < z + 1);
                                    if far_is_lower {
                                        let rim = terrain_rim_color(color);
                                        for glyph in glyphs.iter_mut() {
                                            glyph.character = UPPER_ONE_EIGHTH_BLOCK;
                                            glyph.fg_color = rim;
                                        }
                                    }
                                }
                            }
                        }
                        let glyph_before = self.trace_glyph_snapshot(top_square);
                        if effective_partial_mask.is_some() {
                            let existing = self.glyphs_at_screen_square_or_black(top_square);
                            for i in 0..2 {
                                if glyphs[i].has_fg() {
                                    let base_color = if existing[i].has_fg() {
                                        existing[i].fg_color
                                    } else {
                                        existing[i].bg_color
                                    };
                                    glyphs[i].bg_color = base_color;
                                } else if existing[i].has_fg()
                                    || existing[i].bg_color != RGB8::new(0, 0, 0)
                                {
                                    glyphs[i] = existing[i];
                                }
                            }
                        }
                        let top_color = if glyphs[0].has_fg() {
                            glyphs[0].fg_color
                        } else {
                            glyphs[0].bg_color
                        };
                        self.screen
                            .draw_glyphs_straight_to_screen_square(glyphs, top_square);
                        self.note_center_world_writer(top_square, Some(square), top_color);
                        self.record_trace(
                            top_square,
                            LayerKind::Top,
                            LayerAction::Applied,
                            Some(square),
                            Some(visibility.relative_square()),
                            Some(trace_frame_of(&visibility)),
                            Some(z),
                            top_mask_desc,
                            format!(
                                "target_rel({},{}) partial={}",
                                top_target_relative.x,
                                top_target_relative.y,
                                is_partial
                            ),
                            glyph_before,
                        );
                        drawn.insert(top_square);
                        let painted_frames = self
                            .terrain_painted_frames
                            .entry(top_square)
                            .or_default();
                        let frame = visibility.view_frame();
                        if !painted_frames.contains(&frame) {
                            painted_frames.push(frame);
                        }
                    } else if maybe_top.is_none() {
                        self.record_trace(
                            top_square,
                            LayerKind::Top,
                            LayerAction::Skipped,
                            Some(square),
                            Some(visibility.relative_square()),
                            Some(trace_frame_of(&visibility)),
                            Some(z),
                            top_mask_desc,
                            "no_drawable",
                            None,
                        );
                    }
                }
            }
        }

        // Supplemental walls for source columns/frames the base pass skipped:
        // a column hidden behind a portal in its apparent cell can still have
        // an exposed side projecting onto a direct-owned cell below the
        // aperture (issue 0033 region 2). Only add cells the base pass did not
        // paint; mixed direct/portal edges are limited to void-on-void cases
        // so painted portal views keep their existing priority (issue 0018).
        let root_frame = field_of_view.root_square();
        for (frame, frame_depth) in field_of_view.view_frame_depths() {
            if !self.supplemental_walls {
                break;
            }
            if frame.root != root_frame
                || frame.rotation.quarter_turns() != 0
                || frame.altitude_offset != 0
            {
                continue;
            }
            for (&square, &top_voxel) in &surface_heights {
                let relative_square = rotated_n_quarter_turns_counter_clockwise(
                    square - frame.root,
                    -frame.rotation.quarter_turns(),
                );
                let mut visibility = PositionedSquareVisibilityInFov::new_in_top_view(
                    SquareVisibility::new_fully_visible(),
                    square,
                    relative_square,
                );
                visibility.portal_depth = frame_depth;
                visibility.portal_rotation_from_relative_to_absolute = frame.rotation;
                visibility.frame_altitude_offset = frame.altitude_offset;
                visibility.frame_screen_offset = frame.screen_offset;
                if processed_frame_columns.contains(&frame_column_key(square, &visibility)) {
                    continue;
                }
                let source_visibilities =
                    field_of_view.visibilities_of_relative_square(relative_square);
                if !source_visibilities
                    .iter()
                    .any(|v| v.frame_altitude_offset() != 0)
                {
                    continue;
                }
                let apparent_cell = self.screen.world_square_to_screen_buffer_square(
                    field_of_view.root_square() + relative_square,
                );
                let frame_altitude = camera_altitude + frame.altitude_offset;
                let toward_camera_abs = frame.rotation.rotate_vector(toward_camera);
                let material = terrain.material_at(square);
                for z in (FLOOR_LAYER_Z..=top_voxel).rev() {
                    if !terrain.is_solid_at(square.x, square.y, z) {
                        continue;
                    }
                    let neighbor = square + toward_camera_abs;
                    if terrain.is_solid_at(neighbor.x, neighbor.y, z) {
                        continue;
                    }
                    let wall_square = apparent_cell + vec2(0, -(z - frame_altitude));
                    let wall_relative =
                        relative_square + toward_camera * (frame_altitude - z);
                    let Some(target_visibility) = field_of_view
                        .presented_matching_target_visibility(
                            wall_relative,
                            &visibility,
                            toward_camera,
                        )
                    else {
                        continue;
                    };
                    let mut rejected_reason: Option<&str> = None;
                    if let Some(resolved) = field_of_view
                        .presented_resolved_visibility(wall_relative, toward_camera)
                    {
                        if !resolved.same_view_frame(&visibility) {
                            let both_void_partial = resolved
                                .square_visibility_in_absolute_frame()
                                .is_partially_visible()
                                && target_visibility
                                    .square_visibility_in_absolute_frame()
                                    .is_partially_visible()
                                && !self
                                    .draw_buffer
                                    .contains_key(&resolved.absolute_square())
                                && !self
                                    .draw_buffer
                                    .contains_key(&target_visibility.absolute_square());
                            if !both_void_partial {
                                rejected_reason = Some("mixed_priority_portal_view_painted");
                            }
                        }
                    }
                    if rejected_reason.is_none() && !within_frame(wall_square) {
                        rejected_reason = Some("out_of_frame");
                    }
                    if rejected_reason.is_none()
                        && drawn.contains(&wall_square)
                        && !partial_base_walls.contains(&wall_square)
                    {
                        rejected_reason = Some("target_already_drawn");
                    }
                    if let Some(reason) = rejected_reason {
                        self.record_trace(
                            wall_square,
                            LayerKind::SupplementalWall,
                            LayerAction::Rejected,
                            Some(square),
                            Some(relative_square),
                            Some(trace_frame_of(&visibility)),
                            Some(z),
                            trace_mask(&target_visibility.square_visibility_in_relative_frame()),
                            reason,
                            None,
                        );
                        continue;
                    }
                    let tint_strength = if self.tint_portals {
                        portal_tint_strength(target_visibility.portal_depth())
                    } else {
                        0.0
                    };
                    let color =
                        terrain_wall_color(material, z, top_voxel, tint_strength);
                    let mask = screen_oriented_mask(&target_visibility, rotation);
                    if mask.is_fully_visible() {
                        drawn.insert(wall_square);
                    }
                    self.pending_terrain_layers.push(TerrainLayer {
                        cell: wall_square,
                        face_color: color,
                        mask,
                        source_square: Some(square),
                        source_relative: Some(relative_square),
                        frame: Some(trace_frame_of(&visibility)),
                        z: Some(z),
                    });
                }
            }
        }
        drawn
    }

    /// Composite queued terrain walls over the already-painted base (portal
    /// void tint/starfield). Full-cell faces overwrite; partial faces split
    /// per character half using the angled-block vocabulary.
    pub fn apply_pending_terrain_layers(&mut self) -> bool {
        let layers = std::mem::take(&mut self.pending_terrain_layers);
        let had_layers = !layers.is_empty();
        for layer in layers {
            let glyph_before = self.trace_glyph_snapshot(layer.cell);
            let glyphs =
                self.terrain_wall_glyphs_for_mask(layer.cell, layer.face_color, layer.mask);
            self.screen
                .draw_glyphs_straight_to_screen_square(glyphs, layer.cell);
            self.note_center_world_writer(layer.cell, layer.source_square, layer.face_color);
            let (action, mask_desc, detail) = if layer.mask.is_fully_visible() {
                (
                    LayerAction::Applied,
                    "full".to_string(),
                    "pending terrain layer applied",
                )
            } else {
                (
                    LayerAction::Clipped,
                    trace_mask(&layer.mask),
                    "pending terrain layer clipped to target mask",
                )
            };
            self.record_trace(
                layer.cell,
                LayerKind::SupplementalWall,
                action,
                layer.source_square,
                layer.source_relative,
                layer.frame,
                layer.z,
                mask_desc,
                detail,
                glyph_before,
            );
        }
        had_layers
    }

    /// The background color of a fully-visible top face: the floor pattern's existing
    /// floor pattern for `Floor`, a 3-square checker for a tint.
    fn terrain_top_color(
        &self,
        square: WorldSquare,
        voxel_z: i32,
        material: VoxelMaterial,
    ) -> RGB8 {
        match material {
            VoxelMaterial::Floor => self.floor_color_enum.color_at(square),
            VoxelMaterial::Tint(color) => {
                if checker_light(square.x, square.y, voxel_z) {
                    color
                } else {
                    scale_rgb(color, 0.72)
                }
            }
        }
    }

    pub fn load_screen_buffer_from_absolute_positions_in_draw_buffer(&mut self) {
        self.terrain_painted_frames.clear();
        // for character squares on screen
        for buffer_x in 0..self.screen.terminal_width() {
            for buffer_y in 0..self.screen.terminal_height() {
                let screen_buffer_character_square: Point2D<i32, CharacterGridInScreenBufferFrame> =
                    point2(buffer_x, buffer_y);
                if !self
                    .screen
                    .screen_buffer_character_square_is_left_glyph_of_screen_square(
                        screen_buffer_character_square,
                    )
                {
                    continue;
                }
                let world_square = self
                    .screen
                    .screen_buffer_character_square_to_world_square(screen_buffer_character_square);
                if let Some(drawable) = self.draw_buffer.get(&world_square) {
                    let screen_buffer_square = self
                        .screen
                        .screen_buffer_character_square_to_screen_buffer_square(
                            screen_buffer_character_square,
                        );
                    self.screen.draw_glyphs_straight_to_screen_square(
                        drawable.to_glyphs(),
                        screen_buffer_square,
                    );
                }
            }
        }

        // if associated world square is in draw buffer, put it on screen
    }

    pub fn draw_player(&mut self, world_pos: WorldSquare, faced_direction: KingWorldStep) {
        let drawable = ArrowDrawable::new(faced_direction.into(), THICK_ARROWS, PLAYER_COLOR);
        self.draw_drawable_to_draw_buffer(world_pos, &drawable);
    }

    /// Draw the player arrow directly at the visible screen center, over
    /// whatever terrain/entity glyph is already there, so standing at a lower
    /// ramp level cannot shift the player glyph onto the upper ramp face.
    pub fn draw_player_at_screen_center(&mut self, faced_direction: KingWorldStep) {
        let center_cell = self.screen.screen_center_as_screen_buffer_square();
        let glyph_before = self.trace_glyph_snapshot(center_cell);
        let rotation = self.screen.rotation().quarter_turns();
        let occluder_color = self.center_occluder_color;
        let player_color = match occluder_color {
            Some(foreground) => lerp_rgb(PLAYER_COLOR, foreground, 0.55),
            None => PLAYER_COLOR,
        };
        let arrow = ArrowDrawable::new(faced_direction.into(), THICK_ARROWS, player_color)
            .rotated(-rotation)
            .to_glyphs();
        let center = self.screen.screen_center_as_screen_buffer_square();
        let below = self.screen.get_glyphs_at_screen_square(center);
        let composited = [0, 1].map(|i| {
            if arrow[i].has_fg() {
                let mut glyph = arrow[i];
                glyph.bg_color = below[i].bg_color;
                glyph.bg_transparent = false;
                glyph
            } else {
                below[i]
            }
        });
        self.screen
            .draw_glyphs_straight_to_screen_square(composited, center);
        self.record_trace(
            center,
            LayerKind::Player,
            LayerAction::Applied,
            None,
            None,
            None,
            None,
            "screen".to_string(),
            format!(
                "centered player arrow facing ({},{}){}",
                faced_direction.step().x,
                faced_direction.step().y,
                occluder_color
                    .map(|c| format!(" occluded_by_fg({},{},{})", c.r, c.g, c.b))
                    .unwrap_or_default()
            ),
            glyph_before,
        );
        let _ = center_cell;
    }

    pub fn draw_above_square<T: Drawable + Debug>(
        &mut self,
        drawable: &T,
        world_square: WorldSquare,
    ) {
        let to_draw = match self.draw_buffer.get(&world_square) {
            // Keep a floor feature (or an existing stack) as its own layer: a
            // view rotation must rotate it with the content on top, not bake
            // its glyph in world orientation (issue 0014 — a conveyor belt
            // under the player).
            Some(below)
                if matches!(
                    below,
                    DrawableEnum::ConveyorBelt(_) | DrawableEnum::Layered(_)
                ) =>
            {
                LayeredDrawable::new(below.clone(), drawable.clone().to_enum()).to_enum()
            }
            Some(below) => drawable.drawn_over(below),
            None => drawable.clone().to_enum(),
        };
        self.draw_buffer.insert(world_square, to_draw);
    }

    pub fn draw_drawable_to_draw_buffer<T: Drawable + Debug>(
        &mut self,
        world_square: WorldSquare,
        drawable: &T,
    ) {
        self.draw_above_square(drawable, world_square);
    }

    pub fn draw_piece_with_color(
        &mut self,
        square: WorldSquare,
        piece_type: PieceType,
        color: RGB8,
    ) {
        let mut piece_glyphs = Piece::glyphs_for_type(piece_type);
        piece_glyphs
            .iter_mut()
            .for_each(|g: &mut Glyph| g.fg_color = color);

        self.draw_drawable_to_draw_buffer(square, &TextDrawable::from_glyphs(piece_glyphs));
    }

    pub fn draw_upgrade(&mut self, square: WorldSquare, upgrade: Upgrade) {
        self.draw_drawable_to_draw_buffer(square, &TextDrawable::from_glyphs(Self::glyphs_for_upgrade(upgrade)));
    }
    fn glyphs_for_upgrade(_upgrade: Upgrade) -> DoubleGlyph {
        [Glyph::fg_only('*', CYAN), Glyph::transparent_glyph()]
    }
    pub fn draw_arrow(&mut self, square: WorldSquare, dir: KingWorldStep) {
        self.draw_drawable_to_draw_buffer(square, &TextDrawable::from_glyphs(Glyph::glyphs_for_flying_arrow(dir)))
    }

    pub fn draw_same_glyphs_at_squares(&mut self, glyphs: DoubleGlyph, square_set: &SquareSet) {
        square_set
            .into_iter()
            .for_each(|&square| self.draw_drawable_to_draw_buffer(square, &TextDrawable::from_glyphs(glyphs)));
    }
    pub fn draw_move_marker_squares(
        &mut self,
        move_squares: SquareSet,
        capture_squares: SquareSet,
        move_squares_ignoring_pieces: SquareSet,
        capture_squares_ignoring_pieces: SquareSet,
    ) {
        let move_and_capture_squares: SquareSet = move_squares
            .intersection(&capture_squares)
            .copied()
            .collect();
        let move_or_capture_squares: SquareSet =
            move_squares.union(&capture_squares).copied().collect();
        let move_only_squares: SquareSet =
            move_squares.difference(&capture_squares).copied().collect();
        let capture_only_squares: SquareSet =
            capture_squares.difference(&move_squares).copied().collect();
        let move_and_capture_squares_ignoring_pieces: SquareSet = move_squares_ignoring_pieces
            .intersection(&capture_squares_ignoring_pieces)
            .copied()
            .collect();
        // TODO: conditional move only and conditional capture only, when it becomes applicable.
        let conditional_move_and_capture_squares: SquareSet =
            move_and_capture_squares_ignoring_pieces
                .difference(&move_or_capture_squares)
                .copied()
                .collect();

        self.draw_same_glyphs_at_squares(danger_square_glyphs(), &move_and_capture_squares);
        self.draw_same_glyphs_at_squares(
            tricky_danger_square_glyphs(),
            &conditional_move_and_capture_squares,
        );
        self.draw_same_glyphs_at_squares(move_only_square_glyphs(), &move_only_squares);
        self.draw_same_glyphs_at_squares(capture_only_square_glyphs(), &capture_only_squares);
    }

    pub fn draw_death_cube(
        &mut self,
        death_cube: &DeathCube,
        portals: &PortalGeometry,
        time: LogicalTime,
    ) {
        let color = self.technicolor_at_time(time);
        self.draw_floating_square(
            death_cube.id,
            death_cube.position(),
            color,
            portals,
            death_cube.altitude(),
        );
    }
    pub fn draw_floating_hunter_drone(
        &mut self,
        drone: &FloatingHunterDrone,
        sight_line_segments: &Vec<WorldLine>,
        portals: &PortalGeometry,
    ) {
        for line in sight_line_segments {
            self.draw_naive_braille_line(line.p1, line.p2, SIGHT_LINE_SEEKING_COLOR);
        }
        self.draw_floating_square(
            drone.id,
            drone.position(),
            HUNTER_DRONE_COLOR,
            portals,
            drone.altitude(),
        );
    }

    fn draw_floating_square(
        &mut self,
        id: FloatingEntityId,
        pos: WorldPoint,
        color: RGB8,
        portals: &PortalGeometry,
        altitude: i32,
    ) {
        let (mut drawables, picked_family) =
            OffsetSquareDrawable::drawables_for_floating_square_at_point_biased(
                pos,
                color,
                self.floating_entity_family_memory.get(&id).copied(),
            );
        remap_floating_square_drawables_through_portals(pos, &mut drawables, portals);
        self.floating_entity_family_memory.insert(id, picked_family);
        self.floating_entities_drawn_this_frame.insert(id);
        if altitude == 0 {
            drawables.iter().for_each(|(&square, drawable)| {
                self.draw_drawable_to_draw_buffer(square, drawable)
            });
        } else {
            // Held for the altitude overlay pass, so it doesn't also render at
            // ground level.
            drawables.into_iter().for_each(|(square, drawable)| {
                self.floating_entity_overlay.insert(square, drawable.to_enum());
                self.floating_entity_altitudes.insert(square, altitude);
            });
        }
    }

    /// Composite floating entities held at a non-zero altitude, shifted up by
    /// their altitude. Only squares the player's FOV can see are drawn, and the
    /// entity is composited over whatever the grid already put at the
    /// destination cell. Returns the screen squares painted (for the starfield).
    pub fn overlay_floating_entities_at_altitude(
        &mut self,
        field_of_view: &FieldOfViewResult,
    ) -> HashSet<ScreenBufferSquare> {
        let mut drawn = HashSet::new();
        let mut squares: Vec<(WorldSquare, i32)> = self
            .floating_entity_altitudes
            .iter()
            .map(|(&square, &z)| (square, z))
            .collect();
        // Far-to-near, matching the terrain painter order.
        squares.sort_by_key(|&(square, _)| {
            let base = self.screen.world_square_to_screen_buffer_square(square);
            (base.y, square.x)
        });
        for (square, altitude) in squares {
            let relative = square - field_of_view.root_square();
            if field_of_view.visibilities_of_relative_square(relative).is_empty() {
                continue;
            }
            let Some(drawable) = self.floating_entity_overlay.get(&square).cloned() else {
                continue;
            };
            let screen_square = self
                .screen
                .world_square_and_altitude_to_screen_buffer_square(square, altitude);
            let glyph_before = self.trace_glyph_snapshot(screen_square);
            let above = drawable.to_glyphs();
            let below = self.screen.get_glyphs_at_screen_square(screen_square);
            let mut composited: DoubleGlyph = above;
            composited[0].bg_color = below[0].bg_color;
            composited[1].bg_color = below[1].bg_color;
            self.screen
                .draw_glyphs_straight_to_screen_square(composited, screen_square);
            self.note_center_world_writer(screen_square, Some(square), composited[0].fg_color);
            self.record_trace(
                screen_square,
                LayerKind::FloatingEntity,
                LayerAction::Applied,
                Some(square),
                Some(relative),
                None,
                Some(altitude),
                "full".to_string(),
                "floating entity altitude overlay",
                glyph_before,
            );
            drawn.insert(screen_square);
        }
        drawn
    }

    pub fn technicolor_at_time(&self, time: LogicalTime) -> RGB8 {
        let duration_from_start = time.duration_since(self.start_time);
        let period = Duration::from_secs_f32(1.0);
        let period_fraction =
            (duration_from_start.as_secs_f32() % period.as_secs_f32()) / period.as_secs_f32();
        hue_to_rgb(period_fraction * 360.0)
    }

    pub fn draw_blocks(&mut self, block_squares: &SquareSet) {
        self.draw_same_glyphs_at_squares(Glyph::block_glyphs(), block_squares);
    }
    pub fn draw_floor_push_arrows(
        &mut self,
        floor_push_arrows: &HashMap<WorldSquare, OrthogonalWorldStep>,
    ) {
        floor_push_arrows.iter().for_each(|(&square, &dir)| {
            self.draw_drawable_to_draw_buffer(
                square,
                &ArrowDrawable::new(dir.into(), "⯬⯮⯭⯯", DARK_GREY),
            )
        })
    }
    pub fn draw_conveyor_belts(
        &mut self,
        conveyor_belts: &HashMap<WorldSquare, ConveyorBelt>,
        world_time_seconds: f32,
    ) {
        conveyor_belts.iter().for_each(|(&square, belt)| {
            // Each belt's phase runs on its own visual period, so faster belts
            // visibly animate faster (issue 0016).
            let phase = world_time_seconds / belt.visual_period().as_secs_f32()
                + if square_is_odd(square) { 0.5 } else { 0.0 };
            self.draw_drawable_to_draw_buffer(
                square,
                &ConveyorBeltDrawable::new(belt.direction, phase),
            )
        });
    }

    /// Push an active animation stamped with the current frame's logical time.
    fn push_animation(&mut self, mut animation: AnimationEnum) {
        animation.set_start_time(self.current_time);
        self.active_animations.push(animation);
    }

    /// Set the floor animation stamped with the current frame's logical time.
    fn set_floor_animation(&mut self, mut animation: AnimationEnum) {
        animation.set_start_time(self.current_time);
        self.floor_animation = Some(animation);
    }

    pub fn add_simple_laser(&mut self, start: WorldPoint, end: WorldPoint) {
        self.push_animation(AnimationEnum::SimpleLaser(SimpleLaserAnimation::new(
            start, end,
        )));
    }
    pub fn add_floaty_laser(&mut self, start: WorldPoint, end: WorldPoint) {
        self.push_animation(AnimationEnum::FloatyLaser(FloatyLaserAnimation::new(
            start, end,
        )));
    }

    pub fn do_smite_animation(&mut self, square: WorldSquare) {
        self.push_animation(AnimationEnum::Smite(SmiteAnimation::new(square)));
    }

    pub fn start_burst_explosion(&mut self, point: WorldPoint) {
        self.push_animation(AnimationEnum::BurstExplosion(BurstExplosionAnimation::new(
            point,
        )));
    }
    pub fn start_circle_attack_animation(&mut self, square: WorldSquare, radius: f32) {
        self.push_animation(AnimationEnum::CircleAttack(CircleAttackAnimation::new(
            square.to_f32(),
            radius,
        )));
        self.set_floor_animation(AnimationEnum::RadialShockwave(RadialShockwave::new(
            square,
            self.floor_color_enum.clone(),
        )));
    }
    pub fn start_spear_attack_animation(
        &mut self,
        start_square: WorldSquare,
        direction: KingWorldStep,
        range: u32,
    ) {
        self.push_animation(AnimationEnum::SpearAttack(SpearAttackAnimation::new(
            start_square,
            direction,
            range,
        )));
    }

    pub fn start_piece_death_animation_at(&mut self, square: WorldSquare) {
        self.push_animation(AnimationEnum::PieceDeath(PieceDeathAnimation::new(square)));
    }

    pub fn start_falling_box_animation(&mut self, square: WorldSquare) {
        self.push_animation(AnimationEnum::FallingBox(FallingBoxAnimation::new(square)));
    }

    pub fn do_blink_animation(&mut self, start_square: WorldSquare, end_square: WorldSquare) {
        self.push_animation(AnimationEnum::Blink(BlinkAnimation::new(
            start_square,
            end_square,
        )));
    }

    pub fn add_selector(&mut self, square: WorldSquare) {
        self.push_animation(AnimationEnum::Selector(SelectorAnimation::new(square)));
    }
    pub fn draw_paths(&mut self, paths: Vec<SquareList>) {
        let mut path_squares = HashSet::<WorldSquare>::new();
        paths.iter().flatten().for_each(|&square| {
            path_squares.insert(square);
        });
        self.draw_same_glyphs_at_squares(path_glyphs(), &path_squares);
    }

    pub fn start_recoil_animation(&mut self, extent: GridExtent, shot_direction: WorldStep) {
        self.set_floor_animation(AnimationEnum::RecoilingFloor(RecoilingFloorAnimation::new(
            extent,
            shot_direction,
            self.floor_color_enum.clone(),
        )));
    }

    /// Overwrite one screen character cell (debug overlay helper).
    fn mark_screen_char(&mut self, pos: ScreenBufferCharacterSquare, character: char) {
        let width = self.screen.terminal_width as i32;
        let height = self.screen.terminal_height as i32;
        if pos.x < 0 || pos.y < 0 || pos.x >= width || pos.y >= height {
            return;
        }
        let existing = self.screen.screen_buffer[pos.x as usize][pos.y as usize];
        self.screen.screen_buffer[pos.x as usize][pos.y as usize] =
            Glyph::new(character, RGB8::new(255, 0, 255), existing.bg_color);
    }

    /// Paint off-board stars where the player's FOV sees empty void. Runs after
    /// the FOV composite; `fov` is `None` for the dead player (whole void), and
    /// `drawn` are the screen squares the FOV filled (e.g. portal-view floor),
    /// which are left alone. Uses the frame's `current_time`.
    pub fn draw_starfield(
        &mut self,
        occupied: &SquareSet,
        fov: Option<&FieldOfViewResult>,
        drawn: &HashSet<ScreenBufferSquare>,
        terrain_forward_pass: bool,
    ) {
        if !self.starfield_enabled {
            return;
        }
        let before = self.traced_screen_snapshot();
        self.starfield.draw(
            &mut self.screen,
            occupied,
            self.current_time,
            fov,
            drawn,
            self.tint_portals,
            terrain_forward_pass,
        );
        self.record_screen_diff_trace(before, LayerKind::Starfield, "starfield draw");
    }

    /// Wash the background of portal-visible void cells with the portal-depth
    /// tint. Runs after terrain/player/entity drawing and before the starfield,
    /// so stars can be drawn over the same tinted void layer.
    pub fn draw_portal_void_background(
        &mut self,
        field_of_view: &FieldOfViewResult,
        terrain: &VoxelGrid,
        drawn: &HashSet<ScreenBufferSquare>,
        sight_radius: u32,
        blocker_source: &dyn FovBlockerSource,
        terrain_forward_pass: bool,
    ) {
        if !self.tint_portals || !self.portal_void_background {
            return;
        }
        let occupied = terrain.occupied_squares();
        let portal_frames = field_of_view.portal_view_frames();
        let toward_camera = self.screen.screen_step_to_world_step(SCREEN_STEP_DOWN);
        for screen_square in self.screen.all_screen_squares() {
            let painted_frames = self.terrain_painted_frames.get(&screen_square);
            let may_composite_over_partial_terrain =
                terrain_forward_pass && painted_frames.is_some();
            if drawn.contains(&screen_square) && !may_composite_over_partial_terrain {
                continue;
            }
            let world_square = self
                .screen
                .screen_buffer_square_to_world_square(screen_square);
            let relative = world_square - field_of_view.root_square();
            let Some(visibility) =
                field_of_view.presented_resolved_visibility(relative, toward_camera)
            else {
                if drawn.contains(&screen_square) {
                    continue;
                }
                let Some((blocker, depth)) = field_of_view.portal_shadow_blocker(
                    relative,
                    sight_radius,
                    &portal_frames,
                    blocker_source,
                ) else {
                    continue;
                };
                let strength = portal_tint_strength(depth);
                let color = tint_color(OUT_OF_SIGHT_COLOR, RED, strength);
                let glyph_before = self.trace_glyph_snapshot(screen_square);
                let fill = Glyph::new(' ', WHITE, color);
                self.screen
                    .draw_glyphs_straight_to_screen_square([fill, fill], screen_square);
                self.record_trace(
                    screen_square,
                    LayerKind::PortalVoidBackground,
                    LayerAction::Applied,
                    Some(blocker),
                    Some(blocker - field_of_view.root_square()),
                    None,
                    None,
                    "shadow".to_string(),
                    format!(
                        "shadowed_by({},{}) portal_depth={}",
                        blocker.x, blocker.y, depth
                    ),
                    glyph_before,
                );
                continue;
            };
            if visibility.portal_depth() == 0 {
                continue;
            }
            // A cell whose resolved frame already painted terrain (even
            // partially) keeps that foreground; another frame's partial
            // terrain leaves the resolved frame's half to this background.
            if painted_frames.is_some_and(|frames| frames.contains(&visibility.view_frame())) {
                continue;
            }
            let resolved_mask = screen_oriented_mask(&visibility, self.screen.rotation().quarter_turns());
            if !visibility_has_visible_characters(&resolved_mask) {
                continue;
            }
            // The flat composite paints a board square at its 2D FOV cell; the
            // raised forward pass can shift its top face to another screen row,
            // leaving this cell empty sky. [0057]
            if !terrain_forward_pass && occupied.contains(&visibility.absolute_square()) {
                continue;
            }
            let strength = portal_tint_strength(visibility.portal_depth());
            let color = tint_color(OUT_OF_SIGHT_COLOR, RED, strength);
            let glyph_before = self.trace_glyph_snapshot(screen_square);
            let mask =
                screen_oriented_mask(&visibility, self.screen.rotation().quarter_turns());
            let fill = Glyph::new(' ', WHITE, color);
            if mask.is_fully_visible() {
                self.screen
                    .draw_glyphs_straight_to_screen_square([fill, fill], screen_square);
            } else {
                // Partial portal-void coverage: tint only the portal side and
                // use an angled-block boundary so tint does not spill past the
                // portal line (issue 0042).
                let existing = self.glyphs_at_screen_square_or_black(screen_square);
                let glyphs =
                    composite_visibility_clipped_glyphs(existing, mask, fill, color);
                self.screen
                    .draw_glyphs_straight_to_screen_square(glyphs, screen_square);
            }
            self.record_trace(
                screen_square,
                LayerKind::PortalVoidBackground,
                LayerAction::Applied,
                Some(visibility.absolute_square()),
                Some(relative),
                None,
                None,
                trace_mask(&visibility.square_visibility_in_relative_frame()),
                format!("portal_depth={}", visibility.portal_depth()),
                glyph_before,
            );
        }
    }

    /// Paint the static FOV border, one square outside the sight radius.
    pub fn draw_fov_border(&mut self, player_square: WorldSquare, radius: u32) {
        self.fov_border
            .draw(&mut self.ui, &self.screen, player_square, radius);
    }

    /// The screen-space UI overlay. Callers draw into it after the world pass;
    /// `composite_ui` must run before `display`.
    pub fn ui_layer(&mut self) -> &mut UiLayer {
        &mut self.ui
    }

    /// Discard the previous frame's UI content.
    pub fn clear_ui(&mut self) {
        self.ui.clear();
    }

    /// Blend the UI layer over the world pass, under the debug overlays.
    pub fn composite_ui(&mut self) {
        let before = self.traced_screen_snapshot();
        self.ui.composite_onto(&mut self.screen);
        self.record_screen_diff_trace(before, LayerKind::Ui, "screen-space UI layer");
    }

    /// Debug-only overlays applied after the FOV composite (roadmap W.G).
    /// No-op unless a flag is set.
    pub fn draw_debug_overlays(&mut self) {
        if self.debug_overlay.screen_center {
            let center = self.screen.screen_center_as_screen_buffer_character_square();
            self.mark_screen_char(center, '✛');
        }
        if self.debug_overlay.screen_origin {
            let origin_square = self.screen.screen_origin_as_world_square();
            let origin = self
                .screen
                .world_square_to_left_screen_buffer_character_square(origin_square);
            self.mark_screen_char(origin, '⌜');
        }
    }

    /// Draw the floor pattern under the given squares. Squares without a
    /// floor voxel are void and get no drawable.
    pub fn draw_floor_pattern(&mut self, floor_squares: &SquareSet) {
        floor_squares.iter().for_each(|&square| {
            let color = self.floor_color_enum.color_at(square);
            let drawable = SolidColorDrawable::new(color);
            self.draw_above_square(&drawable, square)
        })
    }

    /// Draw the base surface under every occupied square, using each square's
    /// own material rather than the flat floor pattern. On a raised map a
    /// built-up square's surface is its material checker, so portal views and
    /// partial-visibility shadows of raised terrain carry the material color
    /// instead of the floor pattern (issues 0017/0018/0019). A flat map has no
    /// surface above the floor layer, so it keeps the floor pattern
    /// byte-for-byte. Squares with no voxel are void and get no drawable.
    pub fn draw_surface_base(&mut self, terrain: &VoxelGrid, viewer_altitude: i32) {
        let raised = terrain.max_top_altitude() > 1;
        terrain
            .surface_heights()
            .into_iter()
            .for_each(|(square, top_voxel)| {
                let ramp_z = terrain.ramp_at(square);
                let color = if raised || ramp_z.is_some() {
                    self.terrain_top_color(square, top_voxel, terrain.material_at(square))
                } else {
                    self.floor_color_enum.color_at(square)
                };
                if let Some(ramp_z) = ramp_z {
                    // The ramp's triangle points toward its higher side from
                    // below and toward its lower side from above. It lives in
                    // the draw buffer so flat-board rendering, portals, and
                    // partial shadows all see it through the usual path.
                    let triangle = if viewer_altitude <= ramp_z {
                        UP_POINTING_TRIANGLE
                    } else {
                        DOWN_POINTING_TRIANGLE
                    };
                    let fg = lerp_rgb(color, WHITE, 0.5);
                    self.draw_above_square(
                        &TextDrawable::from_glyphs([
                            Glyph::new(triangle, fg, color),
                            Glyph::new(SPACE, fg, color),
                        ]),
                        square,
                    );
                } else {
                    self.draw_above_square(&SolidColorDrawable::new(color), square)
                }
            })
    }

    pub fn draw_floor_animation(&mut self, time: LogicalTime) {
        if let Some(floor_animation) = &self.floor_animation {
            self.draw_animation(&floor_animation.clone(), time);
        }
    }

    fn draw_animation(&mut self, animation: &AnimationEnum, time: LogicalTime) {
        let glyph_map = animation.double_glyphs_with_transparency_at_time(time);
        self.draw_transparent_glyphs_at_squares(glyph_map);
    }

    #[allow(dead_code)]
    fn draw_animations(&mut self, animations: AnimationList, time: LogicalTime) {
        animations
            .into_iter()
            .for_each(|animation| self.draw_animation(&animation, time))
    }
    pub fn number_to_color(i: u32) -> RGB8 {
        let in_order = vec![GREY, RED, BLUE, GREEN, YELLOW, CYAN, MAGENTA];
        in_order[i as usize % in_order.len()]
    }

    pub fn draw_non_floor_animations(&mut self, time: LogicalTime) {
        let mut glyphs_to_draw = vec![];
        for animation in &self.active_animations {
            glyphs_to_draw.push(animation.double_glyphs_with_transparency_at_time(time));
        }
        for selector in &self.selectors {
            glyphs_to_draw.push(selector.double_glyphs_with_transparency_at_time(time))
        }

        for glyph_map in glyphs_to_draw {
            self.draw_transparent_glyphs_at_squares(glyph_map);
        }
    }

    pub fn remove_finished_animations(&mut self, time: LogicalTime) {
        if let Some(floor_animation) = &mut self.floor_animation {
            if floor_animation.finished_at_time(time) {
                self.floor_animation = None;
            }
        }
        // extract_if is lazy: elements are only removed as the iterator is
        // consumed, so dropping it would remove nothing
        self.active_animations
            .extract_if(.., |x| x.finished_at_time(time))
            .for_each(drop);
        self.selectors
            .extract_if(.., |x| x.finished_at_time(time))
            .for_each(drop);
    }

    pub fn num_active_animations(&self) -> usize {
        self.active_animations.len()
    }

    pub fn count_buffered_braille_dots_in_rect(&self, rect: WorldSquareRect) -> u32 {
        let mut count: u32 = 0;
        for x in rect.min.x..=rect.max.x {
            for y in rect.min.y..=rect.max.y {
                let square = WorldSquare::new(x, y);
                let maybe_glyphs = self
                    .get_drawable_for_square_from_draw_buffer(square)
                    .map(|d: &DrawableEnum| d.to_glyphs());
                if let Some(glyphs) = maybe_glyphs {
                    for glyph in glyphs {
                        let character = glyph.character;
                        count += count_braille_dots(character);
                    }
                }
            }
        }
        count
    }

    pub fn select_squares(&mut self, squares: Vec<WorldSquare>) {
        let time = self.current_time;
        self.selectors = squares
            .into_iter()
            .map(|square| {
                let mut selector = SelectorAnimation::new(square);
                selector.set_start_time(time);
                selector
            })
            .collect();
    }
}

pub type WorldSquareDrawableMap = HashMap<WorldSquare, DrawableEnum>;

pub fn danger_square_glyphs() -> DoubleGlyph {
    MOVE_AND_CAPTURE_SQUARE_CHARS.map(|c| Glyph::fg_only(c, DANGER_SQUARE_COLOR))
}
pub fn tricky_danger_square_glyphs() -> DoubleGlyph {
    CONDITIONAL_MOVE_AND_CAPTURE_SQUARE_CHARS.map(|c| Glyph::fg_only(c, DANGER_SQUARE_COLOR))
}
pub fn move_only_square_glyphs() -> DoubleGlyph {
    MOVE_ONLY_SQUARE_CHARS.map(|c| Glyph::fg_only(c, DANGER_SQUARE_COLOR))
}
pub fn capture_only_square_glyphs() -> DoubleGlyph {
    CAPTURE_ONLY_SQUARE_CHARS.map(|c| Glyph::fg_only(c, DANGER_SQUARE_COLOR))
}
pub fn path_glyphs() -> DoubleGlyph {
    KING_PATH_GLYPHS.map(|c| Glyph::fg_only(c, PATH_COLOR))
}

#[cfg(test)]
mod tests {
    use pretty_assertions::{assert_eq, assert_ne};

    use crate::fov_stuff::portal_aware_field_of_view_from_square;
    use crate::piece::PieceType::TurningPawn;
    use crate::{LEFT_I, RIGHT_I};
    use utility::*;

    use super::*;

    fn set_up_graphics() -> Graphics {
        Graphics::new(40, 20, LogicalTime::ZERO)
    }

    fn set_up_graphics_with_nxn_world_squares(board_length: u16) -> Graphics {
        Graphics::new(board_length * 2, board_length, LogicalTime::ZERO)
    }

    #[test]
    fn checker_light_advances_every_three_squares() {
        assert_eq!(checker_light(0, 0, 0), checker_light(2, 0, 0));
        assert_ne!(checker_light(0, 0, 0), checker_light(3, 0, 0));
        assert_ne!(checker_light(0, 0, 0), checker_light(0, 3, 0));
        assert_ne!(checker_light(0, 0, 0), checker_light(0, 0, 3));
    }

    #[test]
    fn test_debug_overlay_marks_screen_center() {
        let mut g = set_up_graphics();
        g.debug_overlay.screen_center = true;
        g.draw_debug_overlays();

        let center = g.screen.screen_center_as_screen_buffer_character_square();
        assert_eq!(
            g.screen.screen_buffer[center.x as usize][center.y as usize].character,
            '✛'
        );
    }

    #[test]
    fn test_floating_entity_family_memory_lifecycle() {
        let mut g = set_up_graphics();
        let cube = DeathCube::new(FloatingEntityId(0), WorldPoint::new(5.3, 4.7), WorldMove::zero());

        // drawn -> remembered, and the memory feeds the next frame's pick
        let time = g.start_time();
        g.draw_death_cube(&cube, &PortalGeometry::default(), time);
        assert!(g.floating_entity_family_memory.contains_key(&cube.id));
        g.display_headless();
        assert!(g.floating_entity_family_memory.contains_key(&cube.id));

        // a frame without the entity -> swept at the frame boundary
        g.display_headless();
        assert!(g.floating_entity_family_memory.is_empty());
    }

    #[test]
    fn test_draw_diagonal_braille_line() {
        let mut g = set_up_graphics();
        let line_start = WorldSquare::new(2, 2);
        let line_end = WorldSquare::new(7, 7);

        g.draw_naive_braille_line(line_start.to_f32(), line_end.to_f32(), RED);

        let test_square = WorldSquare::new(4, 4);

        let [glyph_left, glyph_right] = g
            .get_drawable_for_square_from_draw_buffer(test_square)
            .unwrap()
            .to_glyphs();
        //g.print_output_buffer();

        assert_eq!(glyph_left.fg_color, RED);
    }

    #[test]
    fn test_single_braille_point() {
        let mut g = set_up_graphics();
        let test_square = point2(5, 5);
        let diag = vec2(1, 1);
        let test_rectangle = WorldSquareRect::new(test_square - diag, test_square + diag);
        let test_point = test_square.to_f32();

        g.draw_braille_point(test_point, RED);
        assert_eq!(g.count_buffered_braille_dots_in_rect(test_rectangle), 1)
    }

    #[test]
    fn test_laser_has_transparent_background() {
        let mut g = set_up_graphics();
        g.load_screen_buffer_from_absolute_positions_in_draw_buffer();
        let glyph1 = g.screen.get_screen_glyphs_at_world_square(point2(5, 0))[0];
        g.add_simple_laser(point2(0.0, 0.0), point2(10.0, 0.0));
        g.draw_non_floor_animations(LogicalTime::ZERO);
        g.load_screen_buffer_from_absolute_positions_in_draw_buffer();
        //g.print_output_buffer();
        let glyph2 = g.screen.get_screen_glyphs_at_world_square(point2(5, 0))[0];
        assert_eq!(glyph1.bg_color, glyph2.bg_color);
        assert_ne!(glyph1.fg_color, glyph2.fg_color);
        //g.print_output_buffer();
    }

    #[test]
    fn test_draw_on_far_right_square_in_odd_width_terminal() {
        let mut g = Graphics::new(41, 20, LogicalTime::ZERO);
        g.add_simple_laser(point2(0.0, 0.0), point2(50.0, 0.0));
        g.draw_non_floor_animations(LogicalTime::ZERO);
    }

    #[test]
    fn test_overlapped_glyphs_change_background_color() {
        let mut g = set_up_graphics_with_nxn_world_squares(6);
        let test_square = WorldSquare::new(3, 4);
        let maybe_glyphs_at_start = g
            .get_drawable_for_square_from_draw_buffer(test_square)
            .map(|d| d.to_glyphs());
        assert!(maybe_glyphs_at_start.is_none());

        g.draw_piece_with_color(
            test_square,
            PieceType::OmniDirectionalPawn,
            ENEMY_PIECE_COLOR,
        );
        let line_color = GREEN;
        assert_ne!(line_color, ENEMY_PIECE_COLOR);
        g.draw_naive_braille_line(
            test_square.to_f32() + vec2(-1.0, 0.0),
            test_square.to_f32() + vec2(1.0, 0.0),
            line_color,
        );
        let glyphs_at_end = g
            .get_drawable_for_square_from_draw_buffer(test_square)
            .unwrap()
            .to_glyphs();

        assert_eq!(glyphs_at_end[0].bg_color, ENEMY_PIECE_COLOR);
        //assert_eq!(glyphs_at_end[1].bg_color, ENEMY_PIECE_COLOR);

        assert_eq!(glyphs_at_end[0].fg_color, line_color);
        assert_eq!(glyphs_at_end[1].fg_color, line_color);
    }

    #[test]
    fn test_draw_piece_on_board() {
        let mut g = set_up_graphics_with_nxn_world_squares(1);
        let the_square = WorldSquare::new(0, 0);
        g.clear_floor_animation();
        g.draw_floor_pattern(&squares_in_extent(GridExtent::new(1, 1)));
        //g.print_output_buffer();
        g.draw_piece_with_color(the_square, TurningPawn, WHITE);
        //g.print_output_buffer();
        let drawable = g
            .get_drawable_for_square_from_draw_buffer(the_square)
            .unwrap();
        let drawn_glyphs = drawable.to_glyphs();
        let correct_bg = g.floor_color_enum.color_at(the_square);
        g.print_draw_buffer(the_square, 0);
        assert_eq!(drawn_glyphs[0].character, '♟');
        assert_eq!(drawn_glyphs[0].fg_color, ENEMY_PIECE_COLOR);
        assert_eq!(drawn_glyphs[0].bg_color, correct_bg);
        assert_eq!(drawn_glyphs[0].bg_transparent, false);
        assert_eq!(drawn_glyphs[1].character, ' ');
        assert_eq!(drawn_glyphs[1].bg_color, correct_bg);
        assert_eq!(drawn_glyphs[1].bg_transparent, false);
    }

    #[test]
    fn test_draw_buffer_to_screen_through_field_of_view() {
        let mut g = set_up_graphics_with_nxn_world_squares(5);
        let world_square = WorldSquare::new(1, 2);
        let color = CYAN;
        g.draw_drawable_to_draw_buffer(world_square, &TextDrawable::from_glyphs(DoubleGlyph::fg_only("# ", color)));
        g.draw_drawable_to_draw_buffer(point2(0, 0), &TextDrawable::from_glyphs(DoubleGlyph::fg_only("# ", GREEN)));
        let fov = portal_aware_field_of_view_from_square(
            point2(0, 0),
            5,
            &Default::default(),
            &Default::default(),
        );
        g.screen
            .set_screen_center_by_world_square(fov.root_square());
        g.load_screen_buffer_from_fov(&fov);
        let screen_buffer_square = g.screen.world_square_to_screen_buffer_square(world_square);
        // g.print_draw_buffer(point2(0, 0), 3);
        // g.screen.print_screen_buffer();
        assert_eq!(screen_buffer_square, point2(3, 0));
        assert_eq!(
            g.screen.get_glyphs_at_screen_square(screen_buffer_square)[0].fg_color,
            color
        );
    }
}

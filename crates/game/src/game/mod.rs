use std::cell::RefCell;
use std::collections::HashMap;
use std::io::Write;
use std::rc::Rc;
use std::time::Duration;

use euclid::*;
use getset::CopyGetters;
use itertools::Itertools;
use ordered_float::OrderedFloat;
use rand::rngs::StdRng;
use rand::SeedableRng;
use rand_chacha::ChaCha8Rng;
use rgb::RGB8;
use strum::IntoEnumIterator;

use crate::fov_stuff::{FieldOfViewResult, FovTrace};
use crate::graphics::drawable::TextDrawable;
#[cfg(feature = "debug-tools")]
use crate::graphics::drawable::DrawableEnum;
use crate::graphics::*;
use crate::piece::PieceType::*;
use crate::piece::Upgrade::BlinkRange;
use crate::piece::*;
use crate::portal_geometry::{Portal, PortalGeometry, RigidTransform};
use crate::*;
use terminal_rendering::*;
use glyph_constants::named_colors::*;
use crate::graphics::game_colors::*;

mod ai;
mod floor_features;
mod combat;
mod floating_entities;
pub mod map_file;
mod map_diagram;
mod realtime;
pub mod snapshot;
mod spawning;
mod turns;
mod voxel_grid;
pub use spawning::IncubatingPawn;
pub use floating_entities::{DeathCube, FloatingEntityId, FloatingEntityTrait, FloatingHunterDrone, HUNTER_DRONE_SIGHT_RANGE};
pub use floor_features::{conveyor_belt_speed, conveyor_period_just_elapsed, FloorFeatures, ConveyorBelt, FloorFeature, CONVEYOR_BELT_MOVEMENT_PERIOD, CONVEYOR_BELT_VISUAL_PERIOD};
pub use voxel_grid::{VoxelGrid, VoxelMaterial, DEFAULT_VOXEL_TINT, FLOOR_TOP, FLOOR_LAYER_Z};

pub const PLAYER_SIGHT_RADIUS: u32 = 16;

/// The most grid entities a single push may move. A player shoving a row of
/// numbered boxes can move at most three; a fourth in the row makes the step
/// impossible.
pub const MAX_GRID_ENTITIES_IN_A_PUSH_CHAIN: u32 = 3;

use floating_entities::FloatingEntityEnum;

/// Per-view-frame blocker diagnostic for FOV debugging.
#[cfg(feature = "debug-tools")]
#[derive(Debug, Clone)]
pub struct FovFrameDiagnostic {
    pub altitude_offset: i32,
    pub altitude: i32,
    pub blockers: Vec<[i32; 2]>,
}

/// Structured per-cell breakdown for `explain`/`screen-explain` (roadmap W.B).
#[cfg(feature = "debug-tools")]
#[derive(Debug, Clone)]
pub struct ScreenCellExplanation {
    pub square_x: usize,
    pub y: usize,
    pub world_square: WorldSquare,
    pub relative_square: WorldStep,
    pub fov_center: WorldSquare,
    pub character: char,
    pub fg: RGB8,
    pub bg: RGB8,
    pub visibilities: Vec<CellVisibilityExplanation>,
}

#[cfg(feature = "debug-tools")]
#[derive(Debug, Clone)]
pub struct CellVisibilityExplanation {
    pub depth: u32,
    pub absolute_square: WorldSquare,
    pub rotation_quarter_turns: i32,
    pub abs_vis: String,
    pub rel_vis: String,
    pub drawable_kind: String,
    pub drawable_debug: String,
}

/// A short, stable name for a draw-buffer drawable, so `screen-explain` lines
/// stay grep-able (the `Debug` form is several lines per drawable).
#[cfg(feature = "debug-tools")]
pub fn drawable_kind_name(drawable: &DrawableEnum) -> String {
    match drawable {
        DrawableEnum::Text(_) => "text",
        DrawableEnum::PartialVisibility(_) => "partial",
        DrawableEnum::SolidColor(_) => "solid",
        DrawableEnum::Braille(_) => "braille",
        DrawableEnum::Arrow(_) => "arrow",
        DrawableEnum::ConveyorBelt(_) => "conveyor",
        DrawableEnum::OffsetSquare(_) => "offset-square",
        DrawableEnum::Layered(_) => "layered",
    }
    .to_string()
}

#[derive(Clone, Eq, PartialEq, Debug, Copy)]
enum GridEntity {
    Player,
    Widget(Widget),
    Block,
}

pub struct Player {
    pub position: WorldSquare,
    pub faced_direction: KingWorldStep,
    pub blink_range: u32,
}

#[derive(Clone, PartialEq, Debug)]
struct RaycastResult {
    grid_entities: Vec<(WorldStep, GridEntity)>,
    //floating_entities: Vec<FloatingEntity>,
    endpoint: WorldPoint,
    //end_direction: Angle<f32>,
}

#[derive(Clone, Eq, PartialEq, Debug, Copy, CopyGetters)]
#[get_copy = "pub"]
pub struct Widget {
    val: u32,
    character: char,
}

impl Widget {
    pub fn new(val: u32) -> Self {
        // Filled ("negative") circled digits: the numeral is knocked out of a
        // solid disc, so the widget reads as a number in a filled circle
        // rather than the outline of the positive circled digits. 1-10 are the
        // Dingbat set (U+2776..277F), 11-20 the Enclosed Alphanumerics set
        // (U+24EB..24F4); all are Emoji_Presentation=No (see
        // `char_is_emoji_presentation`).
        //
        // These are not in most monospace terminal fonts, so the terminal
        // draws them from a fallback. DejaVu Sans (the common fontconfig
        // fallback) covers 1-10 but not 11-20 or zero, so maps should prefer
        // 1-10; check a machine with `floating_square_debug which-font`.
        let character = char::from_u32(match val {
            0 => 0x24FF,                   // NEGATIVE CIRCLED DIGIT ZERO
            1..=10 => 0x2776 - 1 + val,    // DINGBAT NEGATIVE CIRCLED DIGIT ONE..TEN
            11..=20 => 0x24EB - 11 + val,  // NEGATIVE CIRCLED NUMBER ELEVEN..TWENTY
            _ => panic!("invalid widget value: {}", val),
        })
        .unwrap();
        Widget { val, character }
    }
    pub fn drawable(&self) -> TextDrawable {
        TextDrawable::new(&(self.character.to_string() + " "), BLACK, BLACK, true)
    }
}

pub struct Game {
    // (x,y), left to right, top to bottom
    //step_foes: Vec<StepFoe>,
    running: bool,
    // set false to quit
    player_optional: Option<Player>,
    graphics: Graphics,
    pieces: HashMap<WorldSquare, Piece>,
    terrain: VoxelGrid,
    floor_features: FloorFeatures,
    widgets: HashMap<WorldSquare, Widget>,
    floor_push_arrows: HashMap<WorldSquare, OrthogonalWorldStep>,
    turn_count: u32,
    #[allow(dead_code)]
    selectors: Vec<SelectorAnimation>,
    selected_square: Option<WorldSquare>,
    incubating_pawns: HashMap<WorldSquare, IncubatingPawn>,
    faction_factory: FactionFactory,
    red_pawn_faction: Faction,
    default_enemy_faction: Faction,
    death_cubes: Vec<DeathCube>,
    death_cube_faction: Faction,
    portal_geometry: PortalGeometry,
    floating_hunter_drones: Vec<FloatingHunterDrone>,
    next_floating_entity_id: u64,
    /// Deterministic source for gameplay randomness (turret fire, shotgun
    /// spread, random subordinate spawns). Seeded at construction and
    /// serialized in snapshots so a loaded game resumes the same stream.
    rng: ChaCha8Rng,
    world_start_time: LogicalTime,
    world_time: LogicalTime,
    /// The player's sight radius in squares. Defaults to
    /// [`PLAYER_SIGHT_RADIUS`]; overridable for profiling experiments.
    player_sight_radius: u32,
    /// Whether draws include the controls legend and shrink the world viewport
    /// to make room for it. Off for headless/legacy snapshots; the live game
    /// enables it.
    hud_enabled: bool,
    /// Transient status message (e.g. report filed). Drawn as a bottom toast
    /// for the live game and cleared on the next input event.
    status_message: Option<String>,
    /// Whether solid columns block the player's sight and cast FOV shadows.
    /// Off for the debug view that reveals what lies behind blockers.
    fov_shadows_enabled: bool,
    fov_cache_enabled: bool,
    // The cache key is only the player square, valid because the FOV is a pure
    // function of the player square plus the static map. Grid/portals are
    // immutable after map setup, but the placement methods invalidate the
    // cache so mid-game map mutation can't render a stale view.
    fov_cache: Option<(WorldSquare, Rc<FieldOfViewResult>)>,
}

/// Fixed seed for the gameplay RNG. Bump only with a snapshot-format note;
/// changing it changes replay output.
pub const GAME_RNG_SEED: u64 = 5;

/// Per-frame sight blockers for portal sub-views: each frame blocks columns
/// whose surface rises above that frame's camera altitude, not the player's
/// root altitude.
struct FrameFovBlockers<'a> {
    terrain: &'a VoxelGrid,
    player_altitude: i32,
    shadows_enabled: bool,
    /// One blocker set per distinct view-frame altitude. The recursive FOV
    /// asks for the same offsets many times across portal paths; rebuilding
    /// the terrain scan each time dominated raised-map FOVs.
    cache: RefCell<HashMap<i32, Rc<SquareSet>>>,
}

impl<'a> FrameFovBlockers<'a> {
    fn new(terrain: &'a VoxelGrid, player_altitude: i32, shadows_enabled: bool) -> Self {
        FrameFovBlockers {
            terrain,
            player_altitude,
            shadows_enabled,
            cache: RefCell::new(HashMap::new()),
        }
    }
}

impl crate::fov_stuff::FovBlockerSource for FrameFovBlockers<'_> {
    fn blockers_for_offset(&self, frame_altitude_offset: i32) -> Rc<SquareSet> {
        if !self.shadows_enabled {
            return Rc::new(SquareSet::new());
        }
        if let Some(cached) = self.cache.borrow().get(&frame_altitude_offset) {
            return Rc::clone(cached);
        }
        let altitude = self.player_altitude + frame_altitude_offset;
        let blockers = Rc::new(self.terrain.sight_blockers_above(altitude));
        self.cache
            .borrow_mut()
            .insert(frame_altitude_offset, Rc::clone(&blockers));
        blockers
    }
}

impl Game {
    pub fn new(terminal_width: u16, terminal_height: u16, start_time: LogicalTime) -> Game {
        let extent = GridExtent::new(terminal_width as u32 / 2, terminal_height as u32);
        let mut terrain = VoxelGrid::new();
        terrain.seed_floor(extent);
        let mut game = Game {
            running: true,
            player_optional: None,
            graphics: Graphics::new(terminal_width, terminal_height, start_time),
            pieces: HashMap::new(),
            terrain,
            floor_features: FloorFeatures::new(),
            widgets: HashMap::new(),
            floor_push_arrows: HashMap::new(),
            turn_count: 0,
            selectors: vec![],
            selected_square: None,
            incubating_pawns: Default::default(),
            faction_factory: FactionFactory::new(),
            red_pawn_faction: Faction::RedPawn,
            default_enemy_faction: Faction::default(),
            death_cubes: vec![],
            death_cube_faction: Faction::DeathCube,
            portal_geometry: PortalGeometry::default(),
            floating_hunter_drones: vec![],
            next_floating_entity_id: 0,
            rng: ChaCha8Rng::seed_from_u64(GAME_RNG_SEED),
            world_start_time: start_time,
            world_time: start_time,
            player_sight_radius: PLAYER_SIGHT_RADIUS,
            hud_enabled: false,
            status_message: None,
            fov_shadows_enabled: true,
            fov_cache_enabled: true,
            fov_cache: None,
        };
        game.default_enemy_faction = game.get_new_faction();
        assert_eq!(game.default_enemy_faction, Faction::default());

        game.graphics.clear_floor_animation();
        game
    }

    /// The horizontal bounds of the voxel grid. Replaces the old standalone
    /// board: the grid is the source of truth for what is on the map.
    pub fn grid_extent(&self) -> GridExtent {
        self.terrain.extent()
    }

    /// Set the grid's horizontal bounds and lay the default floor for them.
    /// Built-in maps set a fixed extent independent of the terminal, so they
    /// must call this after construction; otherwise the floor keeps the
    /// terminal-sized rect from `Game::new` and renders as walkable floor (or
    /// void) past the map edge.
    fn seed_floor_for_extent(&mut self, extent: GridExtent) {
        self.terrain.seed_floor(extent);
    }

    pub fn player_is_alive(&self) -> bool {
        self.player_optional.is_some()
    }

    pub fn turn_count(&self) -> u32 {
        self.turn_count
    }

    pub fn place_player(&mut self, square: WorldSquare) {
        self.player_optional = Some(Player {
            position: square,
            faced_direction: LEFT_I.cast_unit().into(),
            blink_range: 5,
        });
    }
    pub fn place_player_with_direction(&mut self, square: WorldSquare, direction: WorldStep) {
        self.player_optional = Some(Player {
            position: square,
            faced_direction: KingWorldStep::new(direction),
            blink_range: 5,
        });
    }

    /// The player's current walking altitude. Ramps are pass-through volumes
    /// above their supporting floor, so the normal surface altitude is the
    /// ramp's floor altitude too.
    fn player_altitude(&self) -> i32 {
        self.player_optional
            .as_ref()
            .and_then(|player| self.surface_at(player.position))
            .unwrap_or(FLOOR_TOP)
    }

    pub fn mid_square(&self) -> WorldSquare {
        point2(
            self.grid_extent().width as i32 / 2,
            self.grid_extent().height as i32 / 2,
        )
    }

    fn square_in_extent(&self, pos: WorldSquare) -> bool {
        pos.x >= 0
            && pos.x < self.grid_extent().width as i32
            && pos.y >= 0
            && pos.y < self.grid_extent().height as i32
    }

    // TODO: test

    #[allow(dead_code)]
    fn point_in_extent(&self, point: WorldPoint) -> bool {
        point.x >= -0.5
            && point.x < self.grid_extent().width as f32 - 0.5
            && point.y >= -0.5
            && point.y < self.grid_extent().height as f32 - 0.5
    }

    pub fn try_slide_player(&mut self, movement: WorldStep) -> Result<(), ()> {
        assert!(is_orthodiagonal(movement));
        let movement_direction = round_to_king_step(movement);
        let movement_length = king_distance(movement);
        self.try_slide_player_by_direction(movement_direction.into(), movement_length)
    }

    pub fn try_slide_player_relative_to_screen(
        &mut self,
        screen_step: ScreenBufferStep,
    ) -> Result<(), ()> {
        let world_step = self.graphics.screen.screen_step_to_world_step(screen_step);
        self.try_slide_player(world_step)
    }

    pub fn try_slide_player_by_direction(
        &mut self,
        direction: KingWorldStep,
        num_squares: u32,
    ) -> Result<(), ()> {
        let start_square = self.player_square();
        let start_altitude = self.player_altitude();
        let (new_pose, altitude_delta, portal_crossings) = self
            .portal_geometry
            .multiple_portal_aware_steps_with_altitude_delta(
                SquareWithKingDir::new(start_square, direction),
                num_squares,
            )?;
        let (new_pos, new_dir) = new_pose.tuple();
        let crossed_portal = portal_crossings > 0
            || new_pos != start_square + direction.step() * num_squares as i32
            || new_dir != direction;
        //self.raw_set_player_faced_direction(round_to_king_step(movement));
        self.raw_set_player_faced_direction(new_dir);
        let new_square_is_threatened = self
            .squares_threatened_by_any_piece(false)
            .contains(&new_pos);
        if new_square_is_threatened {
            return Err(());
        }

        let widget_is_at_destination = self.widgets.contains_key(&new_pos);
        if num_squares == 1 && widget_is_at_destination {
            self.try_push_grid_entity(new_pos, new_dir)?;
        }

        if crossed_portal {
            self.try_set_player_position_through_portal(new_pos, start_altitude + altitude_delta)?;
        } else {
            self.try_set_player_position(new_pos)?;
        }

        let rotation_from_portals = QuarterTurnsAnticlockwise::from_start_and_end_directions(
            direction.into(),
            new_dir.into(),
        );
        self.graphics.screen.rotate(rotation_from_portals);

        Ok(())
    }

    fn get_grid_entity_at_square(&self, square: WorldSquare) -> Option<GridEntity> {
        if self.try_get_player_square() == Some(square) {
            Some(GridEntity::Player)
        } else if self.square_blocks_player(square) {
            Some(GridEntity::Block)
        } else if let Some(&widget) = self.widgets.get(&square) {
            Some(GridEntity::Widget(widget))
        } else {
            None
        }
    }
    fn square_has_grid_entity(&self, square: WorldSquare) -> bool {
        self.get_grid_entity_at_square(square).is_some()
    }

    fn try_push_grid_entity(
        &mut self,
        start_square: WorldSquare,
        push_direction: KingWorldStep,
    ) -> Result<SquareWithKingDir, ()> {
        self.try_push_grid_entity_with_remaining_pushes(
            start_square,
            push_direction,
            MAX_GRID_ENTITIES_IN_A_PUSH_CHAIN,
        )
    }

    /// Push the entity on `start_square` one step, recursively pushing whatever
    /// occupies the destination. `remaining_pushes` is how many entities this
    /// chain may still move; a pushee there with no budget left refuses the
    /// push, which is how a row longer than the cap blocks the step. All moves
    /// happen on the unwind, so a refused push leaves the board untouched.
    fn try_push_grid_entity_with_remaining_pushes(
        &mut self,
        start_square: WorldSquare,
        push_direction: KingWorldStep,
        remaining_pushes: u32,
    ) -> Result<SquareWithKingDir, ()> {
        let pushee = self.get_grid_entity_at_square(start_square);
        if pushee.is_none() || pushee == Some(GridEntity::Block) {
            return Err(());
        }
        if remaining_pushes == 0 {
            return Err(());
        }
        let end_pose =
            self.portal_aware_single_step(SquareWithKingDir::new(start_square, push_direction))?;
        let (end_square, end_dir) = end_pose.tuple();

        if !self.square_in_extent(end_square) {
            // Only widgets may leave the board; anything else (notably the
            // player) refuses to take the step. A widget falls: it vanishes
            // from its edge square and a shrinking-circle animation plays on
            // the off-board square it would have landed on (so the box behind
            // it can slide into the edge square with no overlap), then the rest
            // of the chain shifts forward on the unwind.
            if matches!(pushee, Some(GridEntity::Widget(_))) {
                self.widgets.remove(&start_square);
                self.graphics.start_falling_box_animation(end_square);
                return Ok(end_pose);
            }
            return Err(());
        }

        if self.square_has_grid_entity(end_square) {
            self.try_push_grid_entity_with_remaining_pushes(
                end_square,
                end_dir,
                remaining_pushes - 1,
            )?;
        }

        // do the movement
        match pushee.unwrap() {
            GridEntity::Player => self.try_slide_player(push_direction.step())?,
            GridEntity::Widget(_) => self.move_widget(start_square, end_square),
            GridEntity::Block => panic!("Can't push a block at: {:?}", start_square),
        };
        Ok(end_pose)
    }

    fn move_widget(&mut self, start: WorldSquare, end: WorldSquare) {
        assert!(self.widgets.contains_key(&start));
        assert!(!self.widgets.contains_key(&end));

        let widget = self.widgets.remove(&start).unwrap();
        self.widgets.insert(end, widget);
    }

    fn push_floating_entities_that_are_in_square_in_king_direction(
        &mut self,
        start_square: WorldSquare,
        push_direction: KingWorldStep,
        push_length: f32,
    ) {
        let floating_entities_at_start: Vec<FloatingEntityEnum> =
            self.take_floating_entities_from_square(start_square);
        let moved_drones = floating_entities_at_start
            .iter()
            .map(|e| {
                self.slide_floating_entity_with_portal_awareness(
                    e,
                    push_direction.step().to_f32() * push_length,
                )
                .0
            })
            .collect_vec();
        moved_drones
            .into_iter()
            .for_each(
                |floating_entity: FloatingEntityEnum| match floating_entity {
                    FloatingEntityEnum::DeathCube(e) => self.death_cubes.push(e),
                    FloatingEntityEnum::FloatingHunterDrone(e) => {
                        self.floating_hunter_drones.push(e)
                    }
                },
            );
    }

    fn take_floating_entities_from_square(
        &mut self,
        square: WorldSquare,
    ) -> Vec<FloatingEntityEnum> {
        let hunter_drones_from_square = self
            .floating_hunter_drones
            .extract_if(.., |drone| {
                world_point_to_world_square(drone.position) == square
            })
            .map(|drone| FloatingEntityEnum::FloatingHunterDrone(drone))
            .collect_vec();
        let death_cubes_from_square = self
            .death_cubes
            .extract_if(.., |cube: &mut DeathCube| {
                world_point_to_world_square(cube.position) == square
            })
            .map(|cube| FloatingEntityEnum::DeathCube(cube))
            .collect_vec();

        [hunter_drones_from_square, death_cubes_from_square].concat()
    }

    pub fn move_player_to(&mut self, square: WorldSquare) {
        self.try_set_player_position(square)
            .expect(&("failed move player to ".to_owned() + &point_to_string(square)));
    }

    #[allow(dead_code)]
    fn floor_color_at_square(&self, square: WorldSquare) -> RGB8 {
        self.graphics.floor_color_at_square(square)
    }

    pub fn player_blink_relative_to_screen(&mut self, screen_step: ScreenBufferStep) {
        let world_step = self.graphics.screen.screen_step_to_world_step(screen_step);
        self.player_blink(world_step);
    }

    pub fn player_blink(&mut self, direction: WorldStep) {
        assert!(is_king_step(direction));
        let start_square = self.player_square();
        let blink_range = self.player().blink_range as i32;
        let ideal_end_square = start_square + direction * blink_range;

        let mut candidate_square = start_square;
        for (x, y) in
            line_drawing::Bresenham::new(start_square.to_tuple(), ideal_end_square.to_tuple())
        {
            let next_square = point2(x, y);
            if next_square == start_square {
                continue;
            } else if !self.square_in_extent(next_square) || !self.square_is_empty(next_square) {
                break;
            }
            candidate_square = next_square;
        }
        if candidate_square == start_square {
            return;
        }
        self.move_player_to(candidate_square);
        self.graphics
            .do_blink_animation(start_square, candidate_square);
    }

    pub fn try_get_player_square(&self) -> Option<WorldSquare> {
        if let Some(player) = &self.player_optional {
            Some(player.position)
        } else {
            None
        }
    }
    pub fn player_square(&self) -> WorldSquare {
        if let Some(square) = self.try_get_player_square() {
            square
        } else {
            panic!("player is dead")
        }
    }

    pub fn arrows(&self) -> HashMap<WorldSquare, KingWorldStep> {
        self.pieces
            .iter()
            .filter(|(_, &piece)| piece.piece_type == Arrow)
            .map(|(&square, &piece)| (square, piece.faced_direction()))
            .collect()
    }

    pub fn player(&mut self) -> &mut Player {
        self.player_optional.as_mut().unwrap()
    }

    pub fn try_set_player_position(&mut self, square: WorldSquare) -> Result<(), ()> {
        if self.is_non_player_piece_at(square) {
            self.capture_piece_at(square);
        }

        let from = self.try_get_player_square().unwrap_or(square);
        let altitude = self.player_altitude();
        if !self.square_in_extent(square) {
            return Err(());
        }
        self.step_altitude_onto(from, altitude, square).ok_or(())?;

        if let Some(&upgrade) = self.floor_features.upgrades.get(&square) {
            self.apply_upgrade(upgrade);
            self.floor_features.upgrades.remove(&square);
        }

        self.raw_set_player_position(square);
        return Ok(());
    }

    /// Arrive through a portal carrying the pose transform's vertical delta;
    /// local support must accept the transformed arrival altitude.
    fn try_set_player_position_through_portal(
        &mut self,
        square: WorldSquare,
        arrival_altitude: i32,
    ) -> Result<(), ()> {
        if !self.square_in_extent(square) || self.surface_at(square) != Some(arrival_altitude) {
            return Err(());
        }
        if self.is_non_player_piece_at(square) {
            self.capture_piece_at(square);
        }
        if let Some(&upgrade) = self.floor_features.upgrades.get(&square) {
            self.apply_upgrade(upgrade);
            self.floor_features.upgrades.remove(&square);
        }
        self.raw_set_player_position(square);
        Ok(())
    }

    /// The altitude the player would have after stepping from `from` onto
    /// `to`, or `None` if the step is refused. Terrain follows the altitude
    /// rule (level or down, never up) except that standing on a ramp tile lets
    /// the player step up one vertical step onto an adjacent block.
    fn step_altitude_onto(
        &self,
        from: WorldSquare,
        current_altitude: i32,
        to: WorldSquare,
    ) -> Option<i32> {
        let surface = self.surface_at(to)?;
        if surface <= current_altitude {
            return Some(surface);
        }
        let from_is_ramp = self.terrain.ramp_at(from).is_some();
        (from_is_ramp && surface == current_altitude + 1).then_some(surface)
    }

    /// A voxel-world standability rule: the destination must have ground, and
    /// (with no gravity yet) it must not be higher than where the player
    /// already stands, except that a ramp tile allows stepping up one vertical
    /// step onto an adjacent block. Level moves and stepping *down* are
    /// allowed; a step up elsewhere is a wall, which is what keeps
    /// single-voxel blocks blocking exactly as before on floor maps.
    fn player_can_stand_at(
        &self,
        from: WorldSquare,
        square: WorldSquare,
        current_altitude: i32,
    ) -> bool {
        self.step_altitude_onto(from, current_altitude, square).is_some()
    }

    /// The player-relative form of `is_block_at`: a column blocks the player
    /// when its top rises above the player's current surface (void included).
    /// On a raised board the column underfoot is not a wall, so entity/empty
    /// checks must use this rather than `is_block_at`'s flat `z = FLOOR_TOP`
    /// solidity, which is true for every cube column.
    fn square_blocks_player(&self, square: WorldSquare) -> bool {
        let from = self.try_get_player_square().unwrap_or(square);
        !self.player_can_stand_at(from, square, self.player_altitude())
    }

    fn raw_set_player_position(&mut self, square: WorldSquare) {
        if let Some(player) = &mut self.player_optional {
            player.position = square
        } else {
            panic!("Player is too dead to move")
        }
    }

    pub fn player_faced_direction(&self) -> KingWorldStep {
        if let Some(player) = &self.player_optional {
            player.faced_direction
        } else {
            panic!("player is dead")
        }
    }
    pub fn player_faced_direction_on_screen(&self) -> ScreenBufferStep {
        if let Some(player) = &self.player_optional {
            self.graphics
                .screen
                .world_step_to_screen_step(player.faced_direction.into())
        } else {
            panic!("player is dead")
        }
    }

    pub fn player_pose(&self) -> SquareWithKingDir {
        SquareWithKingDir::new(self.player_square(), self.player_faced_direction())
    }

    pub fn raw_set_player_faced_direction(&mut self, new_dir: KingWorldStep) {
        if let Some(player) = &mut self.player_optional {
            player.faced_direction = new_dir
        } else {
            panic!("Player is too dead to rotate")
        }
    }

    pub fn borrow_graphics_mut(&mut self) -> &mut Graphics {
        return &mut self.graphics;
    }

    /// Rotate the view by quarter turns counter-clockwise (negative = clockwise).
    /// Movement is already screen-relative, and the FOV cache is rotation-
    /// independent (the inverse composite rotates per cell), so no cache reset
    /// is needed.
    pub fn rotate_view(&mut self, quarter_turns: i32) {
        self.graphics
            .screen
            .rotate(QuarterTurnsAnticlockwise::new(quarter_turns));
    }
    pub fn graphics(&self) -> &Graphics {
        return &self.graphics;
    }
    pub fn pieces(&mut self) -> &mut HashMap<WorldSquare, Piece> {
        return &mut self.pieces;
    }

    #[allow(dead_code)]
    fn find_pieces(&self, target_piece: Piece) -> SquareSet {
        self.pieces
            .iter()
            .filter(|(_, &piece)| piece == target_piece)
            .map(|(&square, _)| square)
            .collect()
    }

    pub fn draw_headless_at_duration_from_start(&mut self, delta: Duration) {
        let draw_time = self.graphics.start_time() + delta;
        self.draw(&mut None, draw_time);
    }
    pub fn draw_headless_now(&mut self) {
        let now = self.world_time;
        self.draw(&mut None, now);
    }

    pub fn draw(&mut self, mut writer: &mut Option<Box<dyn Write>>, time: LogicalTime) {
        self.graphics.set_current_time(time);
        self.populate_draw_buffer(time);
        self.update_screen_from_draw_buffer(&mut writer);
    }

    pub fn populate_draw_buffer(&mut self, time: LogicalTime) {
        self.graphics.clear_draw_buffer();
        // The base surface under every occupied column is that square's own
        // material (the floor pattern on a flat map; the material checker for
        // built-up squares on a raised map), so the FOV composite's portal
        // views and partial shadows carry the right surface color. Real void
        // gets nothing, so the FOV composite skips it and the starfield paints
        // it.
        self.graphics.draw_surface_base(&self.terrain, self.player_altitude());
        self.graphics.draw_floor_animation(time);

        // TODO: fix redundant calculation
        // TODO: make redundant calculation actually produce the same path every time
        //if let Some(player_square) = self.try_get_player_square() {
        //let king_squares = self.find_pieces(Piece::king());
        //let king_paths = king_squares .iter() .filter_map(|&king_square| self.find_king_path(king_square, player_square)) .collect();
        //self.graphics.draw_paths(king_paths);
        //}
        self.graphics
            .draw_floor_push_arrows(&self.floor_push_arrows);

        self.graphics.draw_conveyor_belts(
            &self.floor_features.conveyor_belts,
            self.world_time_since_start().as_secs_f32(),
        );

        self.graphics.draw_move_marker_squares(
            self.move_squares_for_all_pieces(false),
            self.squares_threatened_by_any_piece(false),
            self.move_squares_for_all_pieces(true),
            self.squares_threatened_by_any_piece(true),
        );

        // Only real gameplay blocks get the full-block glyph; raised-map
        // terrain columns that happen to be one voxel tall (e.g. a staircase's
        // bottom step) render as material terrain tops instead.
        let block_squares: SquareSet = self
            .terrain
            .single_layer_squares()
            .into_iter()
            .filter(|&square| {
                matches!(
                    self.terrain.material_at(square),
                    VoxelMaterial::Tint(color) if color == glyph_constants::BLOCK_BG
                )
            })
            .collect();
        self.graphics.draw_blocks(&block_squares);
        for (&square, &piece) in &self.pieces {
            if piece.piece_type == Arrow {
                self.graphics.draw_arrow(square, piece.faced_direction());
                continue;
            }
            let color = if piece.faction == self.red_pawn_faction {
                RED_PAWN_COLOR
            } else {
                ENEMY_PIECE_COLOR
            };
            self.graphics
                .draw_piece_with_color(square, piece.piece_type, color)
        }
        self.floor_features
            .upgrades
            .iter()
            .for_each(|(&square, &upgrade)| self.graphics.draw_upgrade(square, upgrade));
        self.death_cubes.iter().for_each(|death_cube| {
            self.graphics
                .draw_death_cube(death_cube, &self.portal_geometry, time)
        });
        self.floating_hunter_drones.iter().for_each(|drone| {
            let sight_line_segments = self.portal_geometry.ray_to_naive_line_segments(
                drone.position,
                drone.sight_direction,
                HUNTER_DRONE_SIGHT_RANGE,
            );
            self.graphics.draw_floating_hunter_drone(
                drone,
                &sight_line_segments,
                &self.portal_geometry,
            );
        });
        self.widgets.iter().for_each(|(&square, pushable)| {
            self.graphics
                .draw_drawable_to_draw_buffer(square, &pushable.drawable())
        });
        self.graphics.remove_finished_animations(time);
        self.graphics.draw_non_floor_animations(time);
        if self.player_is_alive() {
            self.graphics
                .draw_player(self.player_square(), self.player_faced_direction());
        }
    }

    pub fn update_screen_from_draw_buffer_headless(&mut self) {
        self.update_screen_from_draw_buffer(&mut None);
    }

    fn update_screen_from_draw_buffer(&mut self, mut writer: &mut Option<Box<dyn Write>>) {
        self.graphics.screen.fill_screen_buffer(BLACK);
        let layout = self.hud_layout();
        self.graphics.screen.set_viewport(layout.viewport);
        let mut terrain_forward_pass = false;
        let (player_fov, drawn) = if self.player_is_alive() {
            self.graphics
                .screen
                .set_screen_center_by_world_square(self.player_square());
            // Follow the player's surface so its glyph sits at the frame
            // centre even on a raised column (issue 0003: tall cubes drifted
            // out of the top of the frame).
            self.graphics
                .screen
                .set_camera_altitude(self.player_altitude());
            let fov = self.player_fov_for_draw();
            let mut drawn = if self.terrain.max_top_altitude() > 1
                && self.graphics.terrain_forward_pass
                && !self.graphics.top_down_view
            {
                terrain_forward_pass = true;
                // On a raised board the voxel face pass draws the whole scene
                // (including portal views); no flat underlay is painted, so
                // there are no unshifted surface ghosts and portal-visible
                // void falls through to the starfield.
                self.graphics
                    .load_screen_buffer_from_terrain(&fov, &self.terrain, self.player_sight_radius)
            } else {
                self.graphics.load_screen_buffer_from_fov(&fov)
            };
            drawn.extend(self.graphics.overlay_floating_entities_at_altitude(&fov));
            let faced_direction = self.player_faced_direction();
            self.graphics.draw_player_at_screen_center(faced_direction);
            drawn.insert(self.graphics.screen.screen_center_as_screen_buffer_square());
            (Some(fov), drawn)
        } else {
            self.graphics
                .load_screen_buffer_from_absolute_positions_in_draw_buffer();
            (None, std::collections::HashSet::new())
        };

        if let Some(fov) = player_fov.as_deref() {
            let blockers = FrameFovBlockers::new(
                &self.terrain,
                self.player_altitude(),
                self.fov_shadows_enabled,
            );
            self.graphics.draw_portal_void_background(
                fov,
                &self.terrain,
                &drawn,
                self.player_sight_radius,
                &blockers,
                terrain_forward_pass,
            );
        }
        let occupied = self.terrain.occupied_squares();
        self.graphics.draw_starfield(
            &occupied,
            player_fov.as_deref(),
            &drawn,
            terrain_forward_pass,
        );
        if self.graphics.apply_pending_terrain_layers() {
            if let Some(fov) = player_fov.as_deref() {
                self.graphics.overlay_floating_entities_at_altitude(fov);
                let faced_direction = self.player_faced_direction();
                self.graphics.draw_player_at_screen_center(faced_direction);
            }
        }
        self.graphics.clear_ui();
        if self.player_is_alive() {
            // Keep the border inside a viewport that had to shrink; the sight
            // radius itself is never changed by the layout.
            let border_radius = if self.hud_enabled {
                let half =
                    self.graphics.screen.viewport_half_extent_squares().max(1) - 1;
                self.player_sight_radius.min(half as u32)
            } else {
                self.player_sight_radius
            };
            self.graphics
                .draw_fov_border(self.player_square(), border_radius);
        }
        if let Some(legend_rect) = layout.legend {
            gameplay_legend_widget(legend_rect).draw(self.graphics.ui_layer());
        }
        if let Some(message) = &self.status_message {
            let terminal_width = self.graphics.screen.terminal_width;
            let terminal_height = self.graphics.screen.terminal_height;
            draw_status_toast(
                self.graphics.ui_layer(),
                terminal_width,
                terminal_height,
                message,
            );
        }
        self.graphics.composite_ui();
        self.graphics.draw_debug_overlays();
        self.graphics.display(&mut writer);
    }

    /// Toggle the live debug overlays (roadmap W.G).
    pub fn set_debug_overlay(&mut self, flags: DebugOverlayFlags) {
        self.graphics.debug_overlay = flags;
    }

    fn is_player_at(&self, square: WorldSquare) -> bool {
        self.player_is_alive() && self.try_get_player_square() == Some(square)
    }

    fn square_is_empty(&self, square: WorldSquare) -> bool {
        !self.is_player_at(square)
            && !self.is_non_player_piece_at(square)
            && !self.square_blocks_player(square)
            && !self.is_upgrade_at(square)
    }

    fn raycast(&self, start_point: WorldPoint, direction: Angle<f32>, range: f32) -> RaycastResult {
        let naive_line = WorldLine::from_ray(start_point, direction, range);

        let line_segments_after_portal_awareness: Vec<WorldLine> = self
            .portal_geometry
            .ray_to_naive_line_segments(start_point, direction, range);

        let mut result = RaycastResult {
            grid_entities: vec![],
            endpoint: line_segments_after_portal_awareness.last().unwrap().p2,
        };

        let squares_on_ray_path = line_segments_after_portal_awareness
            .iter()
            .flat_map(|line| line.touched_squares())
            .collect_vec();

        let start_square = world_point_to_world_square(start_point);

        let relative_squares_on_naive_line = naive_line
            .touched_squares()
            .into_iter()
            .map(|square| square - start_square)
            .collect_vec();

        assert_eq!(
            squares_on_ray_path.len(),
            relative_squares_on_naive_line.len(),
            "RAYCAST SQUARE MISCOUNT\n\
            real path: {:?}\n\
            naive_path: {:?}",
            squares_on_ray_path
                .iter()
                .cloned()
                .map(point_to_string)
                .collect_vec(),
            relative_squares_on_naive_line
                .iter()
                .cloned()
                .map(vector2_to_string)
                .collect_vec()
        );

        result.grid_entities = squares_on_ray_path
            .iter()
            .zip(relative_squares_on_naive_line.iter())
            .filter_map(|(&square, &rel_square)| {
                self.get_grid_entity_at_square(square)
                    .map(|entity| (rel_square, entity))
            })
            .collect_vec();
        result
    }


    pub fn get_piece_at(&self, square: WorldSquare) -> Option<&Piece> {
        self.pieces.get(&square)
    }
    pub fn get_mut_piece_at(&mut self, square: WorldSquare) -> Option<&mut Piece> {
        self.pieces.get_mut(&square)
    }

    pub fn is_non_player_piece_at(&self, square: WorldSquare) -> bool {
        self.get_piece_at(square).is_some()
    }

    pub fn is_piece_at(&self, square: WorldSquare) -> bool {
        self.get_piece_at(square).is_some()
            || self.try_get_player_square().is_some_and(|s| s == square)
    }

    pub fn is_upgrade_at(&self, square: WorldSquare) -> bool {
        self.floor_features.is_upgrade_at(square)
    }
    pub fn is_arrow_at(&self, square: WorldSquare) -> bool {
        self.pieces
            .get(&square)
            .is_some_and(|piece| piece.piece_type == Arrow)
    }

    pub fn piece_type_count(&self, piece_type: PieceType) -> i32 {
        self.pieces
            .values()
            .filter(|&&piece| piece.piece_type == piece_type)
            .count() as i32
    }

    pub fn select_all_pieces(&mut self) {
        self.graphics
            .select_squares(self.pieces.keys().cloned().collect());
    }
    pub fn select_closest_piece(&mut self) {
        let closest_piece_square: Option<WorldSquare> = self.square_of_closest_piece_to_player();

        self.selected_square = closest_piece_square;
        if let Some(square) = closest_piece_square {
            self.select_square(square);
        } else {
            self.clear_selectors();
        }
    }

    pub fn select_square(&mut self, square: WorldSquare) {
        self.graphics.select_squares(vec![square]);
    }
    pub fn clear_selectors(&mut self) {
        self.graphics.select_squares(vec![]);
    }

    fn square_of_closest_piece_to_player(&self) -> Option<WorldSquare> {
        let slightly_right_of_player_position: WorldPoint =
            self.player_square().to_f32() + WorldMove::new(0.01, 0.0);

        self.pieces
            .keys()
            .min_by_key(|square| {
                OrderedFloat((square.to_f32() - slightly_right_of_player_position).length())
            })
            .cloned()
    }


    pub fn place_arrow(&mut self, square: WorldSquare, direction: KingWorldStep) {
        self.place_piece(Piece::arrow(direction), square);
    }

    fn resolve_portal_elevations(
        &self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
        entrance_elevation: Option<i32>,
        exit_elevation: Option<i32>,
    ) -> (i32, i32) {
        let entrance = entrance_elevation
            .or_else(|| self.terrain.surface_at(entrance_step.square()))
            .unwrap_or(FLOOR_TOP);
        let exit = exit_elevation
            .or_else(|| self.terrain.surface_at(exit_step.square()))
            .unwrap_or(entrance);
        (entrance, exit)
    }

    pub fn place_single_sided_one_way_portal(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
    ) {
        self.place_single_sided_one_way_portal_with_elevations(entrance_step, exit_step, None, None);
    }
    pub fn place_single_sided_one_way_portal_with_elevations(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
        entrance_elevation: Option<i32>,
        exit_elevation: Option<i32>,
    ) {
        let (entrance_elevation, exit_elevation) = self.resolve_portal_elevations(
            entrance_step,
            exit_step,
            entrance_elevation,
            exit_elevation,
        );
        self.portal_geometry.create_portal_with_elevations(
            entrance_step,
            exit_step,
            entrance_elevation,
            exit_elevation,
        );
        self.invalidate_fov_cache();
    }
    pub fn place_double_sided_one_way_portal(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
    ) {
        self.place_double_sided_one_way_portal_with_elevations(entrance_step, exit_step, None, None);
    }
    pub fn place_double_sided_one_way_portal_with_elevations(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
        entrance_elevation: Option<i32>,
        exit_elevation: Option<i32>,
    ) {
        let (entrance_elevation, exit_elevation) = self.resolve_portal_elevations(
            entrance_step,
            exit_step,
            entrance_elevation,
            exit_elevation,
        );
        self.portal_geometry.create_double_sided_one_way_portal_with_elevations(
            entrance_step,
            exit_step,
            entrance_elevation,
            exit_elevation,
        );
        self.invalidate_fov_cache();
    }
    pub fn place_single_sided_two_way_portal(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
    ) {
        self.place_single_sided_two_way_portal_with_elevations(entrance_step, exit_step, None, None);
    }
    pub fn place_single_sided_two_way_portal_with_elevations(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
        entrance_elevation: Option<i32>,
        exit_elevation: Option<i32>,
    ) {
        let (entrance_elevation, exit_elevation) = self.resolve_portal_elevations(
            entrance_step,
            exit_step,
            entrance_elevation,
            exit_elevation,
        );
        self.portal_geometry.create_single_sided_two_way_portal_with_elevations(
            entrance_step,
            exit_step,
            entrance_elevation,
            exit_elevation,
        );
        self.invalidate_fov_cache();
    }
    pub fn place_double_sided_two_way_portal(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
    ) {
        self.place_double_sided_two_way_portal_with_elevations(entrance_step, exit_step, None, None);
    }
    pub fn place_double_sided_two_way_portal_with_elevations(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
        entrance_elevation: Option<i32>,
        exit_elevation: Option<i32>,
    ) {
        let (entrance_elevation, exit_elevation) = self.resolve_portal_elevations(
            entrance_step,
            exit_step,
            entrance_elevation,
            exit_elevation,
        );
        self.portal_geometry.create_double_sided_two_way_portal_with_elevations(
            entrance_step,
            exit_step,
            entrance_elevation,
            exit_elevation,
        );
        self.invalidate_fov_cache();
    }
    pub fn place_dense_horizontal_portals(
        &mut self,
        top_left: WorldSquare,
        portal_rows: u32,
        portal_cols: u32,
    ) {
        (0..portal_rows).for_each(|row| {
            (0..portal_cols).for_each(|col| {
                let entrance_square =
                    top_left + STEP_RIGHT * col as i32 * 2 + STEP_DOWN * row as i32;
                self.place_offset_rightward_double_sided_two_way_portal(
                    entrance_square,
                    STEP_RIGHT,
                );
            });
        });
    }
    fn place_wide_portal(
        &mut self,
        left_entrance: SquareWithOrthogonalDir,
        left_exit: SquareWithOrthogonalDir,
        width: u32,
    ) {
        (0..width as i32).for_each(|i| {
            self.place_double_sided_two_way_portal(
                left_entrance.strafed_right_n(i),
                left_exit.strafed_right_n(i),
            )
        });
    }

    /// An odd, `width`-wide, double-sided, two-way band around the given
    /// portal: the portal itself (the center strip) plus strafed copies
    /// either side. Every strip's exit is derived from the center portal's
    /// own rigid transform, so the whole band is one coherent window for any
    /// turn — straight, 90° corner, or 180° flip. Deriving the two ends
    /// independently is how a band shears when the turn reverses their
    /// lateral direction.
    fn place_wide_portal_from_transform(
        &mut self,
        entrance: SquareWithOrthogonalDir,
        exit: SquareWithOrthogonalDir,
        width: i32,
    ) {
        assert!(width > 0 && width % 2 == 1, "band width must be odd");
        let half_width = width / 2;
        let transform = RigidTransform::from_start_and_end_poses(entrance, exit.stepped_back());
        (-half_width..=half_width).for_each(|i| {
            let strafed_entrance = entrance.strafed_right_n(i);
            let strafed_exit = transform.transform_pose(strafed_entrance).stepped();
            self.place_double_sided_two_way_portal(strafed_entrance, strafed_exit);
        });
    }

    pub fn place_offset_rightward_double_sided_two_way_portal(
        &mut self,
        start_square: WorldSquare,
        offset: WorldStep,
    ) {
        let exit_square = start_square + STEP_RIGHT + offset;
        let entrance =
            SquareWithOrthogonalDir::from_square_and_step(start_square, STEP_RIGHT.into());
        let exit = SquareWithOrthogonalDir::from_square_and_step(exit_square, STEP_RIGHT.into());
        self.place_double_sided_two_way_portal(entrance, exit);
    }

    pub fn place_widget(&mut self, pushable: Widget, square: WorldSquare) {
        self.widgets.insert(square, pushable);
    }
    pub fn place_floor_push_arrow(&mut self, square: WorldSquare, dir: WorldStep) {
        self.floor_push_arrows.insert(square, dir.into());
    }
    pub fn place_conveyor_belt(&mut self, square: WorldSquare, dir: WorldStep) {
        self.floor_features.place_conveyor_belt(square, dir);
    }
    /// Place a conveyor belt at `speed_multiplier` times the default speed.
    pub fn place_conveyor_belt_with_speed(
        &mut self,
        square: WorldSquare,
        dir: WorldStep,
        speed_multiplier: f32,
    ) {
        self.floor_features
            .place_conveyor_belt_with_speed(square, dir, speed_multiplier);
    }
    pub fn conveyor_belt_speed() -> f32 {
        conveyor_belt_speed()
    }

    /// Place a one-voxel-tall solid column: the gameplay "block" and the
    /// trivial case of placed terrain.
    pub fn place_block(&mut self, square: WorldSquare) {
        self.terrain.fill_column(square, 1);
        // Blocks keep their legacy look (the block glyph's own background).
        self.terrain
            .set_material(square, VoxelMaterial::Tint(glyph_constants::BLOCK_BG));
        self.invalidate_fov_cache();
    }
    pub fn place_voxel(&mut self, voxel: WorldVoxel) {
        self.terrain.place_voxel(voxel);
        if voxel.z >= FLOOR_TOP {
            self.invalidate_fov_cache();
        }
    }
    /// Place a ramp tile at `square`'s top voxel `z` (altitude `z` to `z + 1`).
    pub fn place_ramp(&mut self, square: WorldSquare, z: i32) {
        self.terrain.place_ramp(square, z);
        self.invalidate_fov_cache();
    }
    pub fn ramp_at(&self, square: WorldSquare) -> Option<i32> {
        self.terrain.ramp_at(square)
    }
    /// Fill a solid column of `top_height` voxels sitting on the slab.
    pub fn fill_column(&mut self, square: WorldSquare, top_height: u32) {
        self.terrain.fill_column(square, top_height);
        self.invalidate_fov_cache();
    }
    /// Fill a solid column with an explicit material tint.
    pub fn fill_column_with_material(
        &mut self,
        square: WorldSquare,
        top_height: u32,
        material: VoxelMaterial,
    ) {
        self.terrain
            .fill_column_with_material(square, top_height, material);
        self.invalidate_fov_cache();
    }
    pub fn set_voxel_material(&mut self, square: WorldSquare, material: VoxelMaterial) {
        self.terrain.set_material(square, material);
    }
    pub fn voxel_material_at(&self, square: WorldSquare) -> VoxelMaterial {
        self.terrain.material_at(square)
    }
    pub fn is_solid_at(&self, x: i32, y: i32, z: i32) -> bool {
        self.terrain.is_solid_at(x, y, z)
    }
    pub fn surface_at(&self, square: WorldSquare) -> Option<i32> {
        self.terrain.surface_at(square)
    }
    /// Every square solid at the gameplay block altitude (`0`), i.e. the sight
    /// blockers and the flat "block" glyphs. The slab is at `-1`, so bare board
    /// is excluded. Ramps are slopes, not walls, so they are excluded too.
    pub fn block_squares(&self) -> SquareSet {
        let mut blocks = self.terrain.solid_squares_at_altitude(FLOOR_TOP);
        blocks.retain(|square| self.terrain.ramp_at(*square).is_none());
        blocks
    }
    pub fn is_block_at(&self, square: WorldSquare) -> bool {
        self.terrain.ramp_at(square).is_none()
            && self.is_solid_at(square.x, square.y, FLOOR_TOP)
    }
    pub fn set_up_vs_arrows(&mut self) {
        (0..10).for_each(|i| {
            self.place_arrow(point2(0, 1 + i), STEP_RIGHT.into());
            self.place_arrow(point2(1 + i, 0), STEP_UP.into());
        });
    }

    pub fn set_up_vs_red_pawns(&mut self) {
        let distance = 4;
        let width = 9;
        let depth = 5;

        let start_square = self.player_square() + STEP_UP * distance + STEP_LEFT * width / 2;
        for dx in 0..width {
            for dy in 0..depth {
                let vec = vec2(dx, dy);
                self.place_red_pawn(start_square + vec);
            }
        }
    }

    pub fn set_up_vs_mini_factions(&mut self) {
        let distance = 5;
        self.place_new_king_pawn_faction(self.player_square() + STEP_UP_LEFT * distance);
        self.place_new_king_pawn_faction(self.player_square() + STEP_UP * distance);
        self.place_random_3x3_faction(self.player_square() + STEP_UP * distance * 2);
        self.place_new_king_pawn_faction(self.player_square() + STEP_UP_RIGHT * distance);
    }
    pub fn set_up_upgrades_galore(&mut self) {
        for i in 0..8 {
            self.place_upgrade(
                BlinkRange,
                self.player_square() + STEP_UP * 5 + STEP_RIGHT * i,
            );
        }
    }

    pub fn set_up_vs_weak_with_pillars_and_turret_and_upgrades(&mut self) {
        self.set_up_columns();
        for x in 0..8 {
            let piece_type = match x % 4 {
                0 => TurningPawn,
                1 => TurningSoldier,
                2 => OmniDirectionalPawn,
                3 => OmniDirectionalSoldier,
                _ => panic!("bad math"),
            };

            self.place_piece(
                Piece::from_type(piece_type),
                self.player_square() + STEP_UP * 5 + STEP_RIGHT * (x - 3),
            );
            self.place_upgrade(
                BlinkRange,
                self.player_square() + STEP_UP * 7 + STEP_RIGHT * (x - 3),
            )
        }
    }
    pub fn set_up_homogeneous_army(&mut self, piece_type: PieceType) {
        for y in 0..3 {
            for x in 0..8 {
                self.place_piece(
                    Piece::from_type(piece_type),
                    self.player_square() + STEP_UP * (5 + y) + STEP_RIGHT * (x - 3),
                );
            }
        }
    }
    pub fn set_up_n_pillars(&mut self, n: u32) {
        (0..n).for_each(|i| self.place_block(self.player_square() + STEP_RIGHT * (i as i32 + 4)));
    }

    /// A few solid columns of differing heights and tints, to exercise the
    /// terrain and material APIs and the snapshot round-trip.
    pub fn set_up_terrain_demo(&mut self) {
        let base = self.player_square() + STEP_UP * 3;
        let tints = [
            RGB8::new(96, 104, 128),
            RGB8::new(208, 120, 56),
            RGB8::new(72, 128, 120),
            RGB8::new(176, 82, 96),
        ];
        for (i, (height, tint)) in [1u32, 3, 2, 4].into_iter().zip(tints).enumerate() {
            self.fill_column_with_material(
                base + STEP_RIGHT * i as i32,
                height,
                VoxelMaterial::Tint(tint),
            );
        }
    }
    pub fn set_up_simple_portal_map(&mut self) {
        let entrance_square = self.player_square() + STEP_RIGHT * 2;
        let exit_square = entrance_square + STEP_RIGHT * 4;

        self.place_block(entrance_square + STEP_UP_RIGHT);
        self.place_block(entrance_square + STEP_DOWN_RIGHT);
        self.place_block(exit_square + STEP_UP_LEFT);
        self.place_block(exit_square + STEP_DOWN_LEFT);
        let entrance =
            SquareWithOrthogonalDir::from_square_and_step(entrance_square, STEP_RIGHT.into());
        let exit = SquareWithOrthogonalDir::from_square_and_step(exit_square, STEP_RIGHT.into());

        self.place_double_sided_two_way_portal(entrance, exit);
    }
    pub fn set_up_simple_freestanding_portal(&mut self) {
        let entrance_square = self.player_square() + STEP_RIGHT * 8;
        let exit_square = entrance_square + STEP_RIGHT * 3 + STEP_UP * 5;

        let entrance =
            SquareWithOrthogonalDir::from_square_and_step(entrance_square, STEP_RIGHT.into());
        let exit = SquareWithOrthogonalDir::from_square_and_step(exit_square, STEP_RIGHT.into());

        self.place_double_sided_two_way_portal(entrance, exit);
    }
    pub fn set_up_portal_across_wall_map(&mut self, width: u32, height_radius: u32) {
        let entrance_square = self.player_square() + STEP_RIGHT * 2;
        let exit_square = entrance_square + STEP_RIGHT * (width as i32 + 1);

        let n: i32 = (height_radius * 2 + 1) as i32;
        (0..width as i32).for_each(|x| {
            (0..n).for_each(|i| {
                self.place_block(
                    entrance_square + STEP_RIGHT * (x + 1) + STEP_UP * i + STEP_DOWN * n / 2,
                )
            });
        });
        let entrance =
            SquareWithOrthogonalDir::from_square_and_step(entrance_square, STEP_RIGHT.into());
        let exit = SquareWithOrthogonalDir::from_square_and_step(exit_square, STEP_RIGHT.into());

        self.place_double_sided_two_way_portal(entrance, exit);
    }
    pub fn set_up_simple_test_map(&mut self) {
        let width = 2;
        let _spacing = width * 2 + 1;
        let left_entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            self.player_square() + STEP_RIGHT * 5,
            STEP_RIGHT.into(),
        );
        let left_exit = SquareWithOrthogonalDir::from_square_and_worldstep(
            left_entrance.square() + STEP_UP + STEP_RIGHT * 3,
            STEP_UP.into(),
        );
        (0..width).for_each(|i| {
            self.place_double_sided_two_way_portal(
                left_entrance.strafed_right_n(i),
                left_exit.strafed_right_n(i),
            )
        });
    }

    pub fn set_up_test_map(&mut self) {
        // self.set_up_simple_test_map();
        // return;

        let base_square = self.player_square();

        self.place_widget(Widget::new(5), base_square + STEP_UP * 4);
        // Stays in 1..=10: only the single-digit negative circled digits are
        // in DejaVu Sans, the usual fontconfig fallback (see `which-font`).
        self.place_widget(Widget::new(8), base_square + STEP_UP * 5);
        for i in 0..3 {
            self.place_floor_push_arrow(base_square + STEP_UP * 6 + STEP_RIGHT * i, STEP_RIGHT);
            self.place_conveyor_belt(base_square + STEP_UP * 8 + STEP_RIGHT * i, STEP_LEFT);
        }

        for i in 0..4 {
            self.place_floating_hunter_drone(
                (base_square + STEP_DOWN * (5 + i)).to_f32(),
                STEP_RIGHT.to_f32() * i as f32,
                Angle::degrees(0.0),
            );
        }

        let left_entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            base_square + STEP_RIGHT * 3 + STEP_UP * 3,
            STEP_RIGHT.into(),
        );
        let left_exit = SquareWithOrthogonalDir::from_square_and_worldstep(
            left_entrance.square() + STEP_UP * 2 + STEP_RIGHT * 2,
            STEP_UP.into(),
        );
        (0..6).for_each(|i| {
            let entrance = left_entrance.strafed_right_n(i);
            let exit = left_exit.strafed_right_n(i);
            self.place_double_sided_two_way_portal(entrance, exit);
        });

        let block_square = left_entrance.square() + STEP_RIGHT * 2 + STEP_DOWN_RIGHT * 3;
        self.place_block(block_square);

        self.place_dense_horizontal_portals(base_square + STEP_RIGHT * 20, 1, 10);

        let entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            base_square + STEP_LEFT * 7 + STEP_UP * 3,
            STEP_RIGHT.into(),
        );
        let exit = entrance.stepped_n(5).strafed_right();
        self.place_wide_portal(entrance, exit, 5);

        let bars_top_right_root_square = base_square + STEP_LEFT * 20 + STEP_UP * 5;
        self.place_dotted_thin_walls(bars_top_right_root_square);
    }

    /// Verification map for floating entities through portals (ROADMAP
    /// item 11). Three exhibits; the lap and shuttle cubes loop forever,
    /// so their crossings repeat indefinitely and nothing despawns:
    ///
    /// - A four-corner "racetrack" of 3-wide, double-sided, two-way 90°
    ///   portals right of the player: cubes lap it clockwise (up the left
    ///   edge, right along the top, down the right edge, left along the
    ///   bottom), each corner teleporting them onto the next edge with
    ///   velocity rotated 90°. Lap length 28 squares — at turret-cube
    ///   speed (4/s) the three fast cubes put a corner crossing on screen
    ///   every ~1.75s; the slow cube (1.5/s) straddles each face long
    ///   enough to watch the poke-through rendering on both sides. Every
    ///   corner exits two squares past the corner square so its 3-wide exit
    ///   band clears the 3-wide entrance band; every portal is two-way, so
    ///   the reverse twins sit exactly on each corner's emergence plane —
    ///   the anti-bounce guard in `portal_aware_move` is what keeps the
    ///   cubes lapping instead of ping-ponging there forever.
    /// - A vertical "shuttle" left of the player: two 3-wide 180° flip
    ///   portals bounce a cube up and down (1 square up, 2 down), showing
    ///   velocity reversal and the exit tail.
    /// - A long "L" portal far right: a 19-face vertical entrance wall
    ///   (facing right) turning 90° onto a 19-face horizontal exit wall
    ///   above the track, with ten stationary death cubes straddling
    ///   every other entrance face, each a different fraction (k/11,
    ///   9%..91%) of the way through — each cube's far side pokes out of
    ///   the matching exit-wall face.
    ///
    /// The exhibits span ~30x19 squares around the player, so the game
    /// clamps the terminal to at least 96x26 characters for this map.
    pub fn set_up_portal_cube_racetrack_map(&mut self) {
        self.seed_floor_for_extent(GridExtent::new(48, 26));
        self.place_player(point2(24, 13));
        let base = self.player_square();

        let left_edge_x = base.x + 4;
        let right_edge_x = base.x + 14;
        let top_row_y = base.y + 4;
        let bottom_row_y = base.y - 2;

        // Each corner's entrance is the corner square's face along the
        // incoming edge, its exit the first square past the corner on the
        // next edge, facing along it — a cube emerges there moving in the
        // next edge's direction. Widened into 3-square bands.
        // top-left corner: moving up → emerges moving right
        self.place_wide_portal_from_transform(
            (point2(left_edge_x, top_row_y), STEP_UP).into(),
            (point2(left_edge_x + 2, top_row_y), STEP_RIGHT).into(),
            3,
        );
        // top-right corner: moving right → emerges moving down
        self.place_wide_portal_from_transform(
            (point2(right_edge_x, top_row_y), STEP_RIGHT).into(),
            (point2(right_edge_x, top_row_y - 2), STEP_DOWN).into(),
            3,
        );
        // bottom-right corner: moving down → emerges moving left
        self.place_wide_portal_from_transform(
            (point2(right_edge_x, bottom_row_y), STEP_DOWN).into(),
            (point2(right_edge_x - 2, bottom_row_y), STEP_LEFT).into(),
            3,
        );
        // bottom-left corner: moving left → emerges moving up
        self.place_wide_portal_from_transform(
            (point2(left_edge_x, bottom_row_y), STEP_LEFT).into(),
            (point2(left_edge_x, bottom_row_y + 2), STEP_UP).into(),
            3,
        );

        self.place_linear_death_cube(
            point2(left_edge_x as f32, (base.y + 1) as f32),
            STEP_UP.to_f32() * 4.0,
        );
        self.place_linear_death_cube(
            point2((base.x + 9) as f32, top_row_y as f32),
            STEP_RIGHT.to_f32() * 4.0,
        );
        self.place_linear_death_cube(
            point2(right_edge_x as f32, base.y as f32),
            STEP_DOWN.to_f32() * 4.0,
        );
        self.place_linear_death_cube(
            point2((base.x + 8) as f32, bottom_row_y as f32),
            STEP_LEFT.to_f32() * 1.5,
        );

        let shuttle_x = base.x - 5;
        // Two 3-wide 180° flip portals: a cube moving up through the bottom
        // one emerges at the top moving down, and vice versa. Each band's
        // strips come from the center portal's transform, so the flip's
        // reversed lateral direction is handled by construction.
        self.place_wide_portal_from_transform(
            (point2(shuttle_x, bottom_row_y), STEP_UP).into(),
            (point2(shuttle_x, top_row_y - 1), STEP_DOWN).into(),
            3,
        );
        self.place_wide_portal_from_transform(
            (point2(shuttle_x, bottom_row_y + 4), STEP_DOWN).into(),
            (point2(shuttle_x, bottom_row_y), STEP_UP).into(),
            3,
        );
        self.place_linear_death_cube(
            point2(shuttle_x as f32, bottom_row_y as f32 - 0.25),
            STEP_UP.to_f32() * 2.0,
        );

        // The L portal: enter the vertical wall moving right anywhere
        // along it, emerge from the horizontal wall above the track
        // moving up — a 90° turn stretched over 19 squares (the map's
        // corners do the same turn in one). The center strip's transform
        // derives all 19, so the wall is one coherent window.
        let l_entrance_x = base.x + 22;
        let l_entrance_bottom_y = base.y - 9;
        let l_exit_y = base.y + 7;
        let l_half_wall = 9;
        let l_center_entrance: SquareWithOrthogonalDir = (
            point2(l_entrance_x, l_entrance_bottom_y + l_half_wall),
            STEP_RIGHT,
        )
            .into();
        let l_center_exit: SquareWithOrthogonalDir =
            (point2(base.x + 2 + l_half_wall, l_exit_y), STEP_UP).into();
        self.place_wide_portal_from_transform(
            l_center_entrance,
            l_center_exit,
            2 * l_half_wall + 1,
        );

        // Ten stationary cubes straddling every other L-entrance face,
        // spaced 2 squares apart, each a different fraction of the way
        // through: cube k sits k/11 of the way past the face plane, so
        // the poke-through rendering shows every depth at once. (Kills
        // its own square each tick, by design for death cubes.)
        (1..=10).for_each(|k| {
            self.place_linear_death_cube(
                point2(
                    l_entrance_x as f32 + k as f32 / 11.0,
                    (l_entrance_bottom_y + 2 * (k - 1)) as f32,
                ),
                vec2(0.0, 0.0),
            );
        });
    }

    /// Minimal portal placement map: three horizontal hallways stacked
    /// vertically, one per portal type, each an infinite loop for a single
    /// death cube. The point is to isolate placement from rendering — the
    /// `map_diagram` binary dumps exactly where every portal face registers,
    /// so a broken hall visually but coherent diagram points at rendering.
    ///
    /// Each lane has a 3-wide band (rows y-1..=y+1) of right-facing portals:
    /// entering the right square moving right emerges from the left square
    /// moving right, so a cube laps the 5-square hallway forever.
    ///
    /// - top: one-way, single-sided — only the forward face is an entrance,
    ///   so the anti-bounce guard is idle and the cube only ever crosses
    ///   the right face.
    /// - middle: two-way, single-sided — adds the reverse face on the
    ///   emergence plane, which the anti-bounce guard must skip.
    /// - bottom: two-way, double-sided — also registers the backs of both
    ///   windows, giving the guard more faces to skip at each emergence.
    pub fn set_up_portal_pair_hallways_map(&mut self) {
        self.seed_floor_for_extent(GridExtent::new(48, 26));
        self.place_player(point2(24, 13));
        let base = self.player_square();

        let left_x = base.x + 2;
        let right_x = base.x + 6;

        // 6 rows between lane centers leaves 3 empty rows between the
        // 3-tall portal bands.
        let lanes: [(i32, fn(&mut Game, SquareWithOrthogonalDir, SquareWithOrthogonalDir)); 3] = [
            (base.y + 6, Game::place_single_sided_one_way_portal),
            (base.y, Game::place_single_sided_two_way_portal),
            (base.y - 6, Game::place_double_sided_two_way_portal),
        ];

        for (y, place_portal) in lanes {
            (-1..=1).for_each(|d| {
                let entrance =
                    SquareWithOrthogonalDir::from_square_and_worldstep(point2(right_x, y + d), STEP_RIGHT);
                let exit =
                    SquareWithOrthogonalDir::from_square_and_worldstep(point2(left_x, y + d), STEP_RIGHT);
                place_portal(self, entrance, exit);
            });
            self.place_linear_death_cube(
                point2(left_x as f32, y as f32),
                STEP_RIGHT.to_f32() * 4.0,
            );
        }
    }

    /// A 20x20 sandbox for the pushable numbered boxes. The boxes are widgets
    /// (already pushable and rendered as enclosed digits); this map just
    /// scatters a handful of them, including a vertical triple that is exactly
    /// the longest chain the player can shove. Widgets near the edges can be
    /// pushed off the board, where they fall with a shrinking-square animation.
    pub fn set_up_numbered_boxes_map(&mut self) {
        self.seed_floor_for_extent(GridExtent::new(20, 20));
        self.place_player(point2(10, 10));

        let box_positions = [
            // A ready-made chain of three (the maximum) at x = 4.
            (4, 5),
            (4, 6),
            (4, 7),
            // Scattered singles, some within shoving distance of an edge.
            (8, 3),
            (14, 4),
            (15, 14),
            (6, 15),
            (17, 10),
            (11, 17),
            (3, 12),
        ];
        for (i, &(x, y)) in box_positions.iter().enumerate() {
            self.place_widget(Widget::new(i as u32 + 1), point2(x, y));
        }
    }

    fn place_dotted_thin_walls(&mut self, bars_top_left_root_square: WorldSquare) {
        let block_square = bars_top_left_root_square + STEP_DOWN_LEFT * 3;
        self.place_block(block_square);

        self.place_line_of_portals_to_one_exit(
            (bars_top_left_root_square, STEP_UP).into(),
            STEP_RIGHT * 2,
            5,
            (block_square, STEP_DOWN).into(),
        );
        self.place_line_of_portals_to_one_exit(
            (bars_top_left_root_square + STEP_DOWN * 8, STEP_RIGHT).into(),
            STEP_RIGHT,
            10,
            (block_square, STEP_DOWN).into(),
        );
        self.place_line_of_portals_to_one_exit(
            (bars_top_left_root_square + STEP_LEFT * 5, STEP_LEFT).into(),
            STEP_DOWN * 2,
            5,
            (block_square, STEP_DOWN).into(),
        );
        self.place_line_of_portals_to_one_exit(
            (bars_top_left_root_square + STEP_LEFT * 13, STEP_DOWN).into(),
            STEP_DOWN,
            10,
            (block_square, STEP_DOWN).into(),
        );
    }

    fn place_line_of_portals_to_one_exit(
        &mut self,
        first_entrance: SquareWithOrthogonalDir,
        step: WorldStep,
        num_portals: u32,
        common_exit: SquareWithOrthogonalDir,
    ) {
        (0..num_portals).for_each(|i| {
            let entrance = (
                first_entrance.square() + step * i as i32,
                first_entrance.direction(),
            )
                .into();
            self.place_single_sided_one_way_portal(entrance, common_exit);
            self.place_single_sided_one_way_portal(entrance.stepped().turned_back(), common_exit);
        });
    }

    // TODO: fix

    #[allow(dead_code)]
    fn place_rotation_portal_square(&mut self, top_left: WorldSquare, side_length: u32) {
        let mut entrance_step = SquareWithOrthogonalDir::from_square_and_worldstep(
            top_left + STEP_LEFT,
            STEP_RIGHT.into(),
        );
        let mut exit_step = SquareWithOrthogonalDir::from_square_and_worldstep(
            top_left + STEP_DOWN,
            STEP_DOWN.into(),
        );

        (0..4).for_each(|_| {
            (0..side_length).for_each(|_| {
                self.place_single_sided_one_way_portal(entrance_step, exit_step);
                entrance_step = entrance_step.strafed_right();
                exit_step = exit_step.strafed_right();
            });
            entrance_step = exit_step.turned_back();
            exit_step = exit_step
                .turned_left()
                .stepped_n(side_length as i32 + 1)
                .turned_left()
                .stepped_n(side_length as i32)
                .turned_right();
        })
    }

    pub fn set_up_columns(&mut self) {
        let block_square = self.player_square() + STEP_RIGHT * 4;
        self.place_block(block_square);
        self.place_block(block_square + STEP_RIGHT * 3);
        self.place_block(block_square + STEP_UP * 3);
        self.place_block(block_square + STEP_UP_RIGHT * 3);
        self.place_linear_death_cube(
            self.player_square().to_f32() - vec2(5.0, 3.0),
            vec2(0.1, 0.3),
        );
        self.place_double_sided_two_way_portal(
            SquareWithOrthogonalDir::from_square_and_step(
                block_square + STEP_UP_RIGHT,
                STEP_DOWN.into(),
            ),
            SquareWithOrthogonalDir::from_square_and_step(
                block_square + STEP_DOWN_RIGHT * 4,
                STEP_LEFT.into(),
            ),
        );
        //self.place_death_turret(self.player_square() + STEP_LEFT * 14);
        self.set_up_n_pillars(3);
    }

    pub fn set_up_labyrinth(&mut self, rng: &mut StdRng) {
        let board_squares_total = self.grid_extent().width * self.grid_extent().height;
        let num_blocks = board_squares_total / 3;
        for _ in 0..num_blocks {
            self.place_block_randomly(rng);
        }
    }

    pub fn set_up_labyrinth_hunt(&mut self, rng: &mut StdRng) {
        self.set_up_labyrinth(rng);
        for piece_type in PieceType::iter() {
            for _ in 0..2 {
                self.place_piece_randomly(Piece::from_type(piece_type), rng);
            }
        }
    }
    pub fn set_up_labyrinth_kings(&mut self, rng: &mut StdRng) {
        self.set_up_labyrinth(rng);
        for _ in 0..8 {
            self.place_piece_randomly(Piece::king(), rng);
        }
    }
    pub fn square_is_fully_visible_to_player(&self, square: WorldSquare) -> bool {
        let target_square_relative_to_player = square - self.player_square();
        let visibilities = self
            .player_field_of_view()
            .visibilities_of_relative_square(target_square_relative_to_player);
        visibilities.len() == 1
            && visibilities
                .get(0)
                .unwrap()
                .square_visibility_in_absolute_frame()
                .is_fully_visible()
    }
    pub fn square_is_not_visible_to_player(&self, square: WorldSquare) -> bool {
        let target_square_relative_to_player = square - self.player_square();
        self.player_field_of_view()
            .visibilities_of_relative_square(target_square_relative_to_player)
            .is_empty()
    }
    fn portal_altitude_infos(
        &self,
    ) -> HashMap<Portal, crate::fov_stuff::PortalAltitudeInfo> {
        let root_altitude = self.player_altitude();
        self.portal_geometry
            .iter_portals()
            .into_iter()
            .map(|portal| {
                let entrance = portal.entrance_elevation() - root_altitude;
                let exit = portal.exit_elevation() - root_altitude;
                (
                    portal,
                    crate::fov_stuff::PortalAltitudeInfo {
                        altitude_delta: exit - entrance,
                        entrance_altitude_offset: entrance,
                        exit_altitude_offset: exit,
                    },
                )
            })
            .collect()
    }

    fn compute_player_field_of_view(&self, trace: Option<&mut FovTrace>) -> FieldOfViewResult {
        let block_squares = if self.fov_shadows_enabled {
            self.fov_blockers()
        } else {
            SquareSet::new()
        };
        let portal_altitude_infos = self.portal_altitude_infos();
        let blockers = FrameFovBlockers::new(
            &self.terrain,
            self.player_altitude(),
            self.fov_shadows_enabled,
        );
        crate::fov_stuff::portal_aware_field_of_view_from_point_traced_with_altitude(
            self.player_square().to_f32(),
            self.player_sight_radius,
            &block_squares,
            &self.portal_geometry,
            &portal_altitude_infos,
            &blockers,
            trace,
        )
    }

    fn player_field_of_view(&self) -> FieldOfViewResult {
        self.compute_player_field_of_view(None)
    }

    /// Columns that block the player's sight: the gameplay blockers (solid at
    /// the block altitude) whose top surface rises *above* where the player
    /// stands. On the flat board this is every block/pillar (the old behavior);
    /// on a cube top the cube is underfoot, so the player sees across it.
    fn fov_blockers(&self) -> SquareSet {
        self.terrain.sight_blockers_above(self.player_altitude())
    }

    /// Whether solid columns block the player's sight and cast FOV shadows.
    pub fn fov_shadows_enabled(&self) -> bool {
        self.fov_shadows_enabled
    }

    /// Toggle solid-column sight blocking / FOV shadows for inspection.
    pub fn set_fov_shadows_enabled(&mut self, enabled: bool) {
        if self.fov_shadows_enabled != enabled {
            self.fov_shadows_enabled = enabled;
            self.invalidate_fov_cache();
        }
    }

    pub fn toggle_fov_shadows(&mut self) {
        self.set_fov_shadows_enabled(!self.fov_shadows_enabled);
    }

    /// Whether the screen uses the flattened, side-free top-down presentation.
    pub fn top_down_view(&self) -> bool {
        self.graphics.top_down_view
    }

    pub fn set_top_down_view(&mut self, enabled: bool) {
        self.graphics.top_down_view = enabled;
    }

    pub fn toggle_top_down_view(&mut self) {
        self.graphics.top_down_view = !self.graphics.top_down_view;
    }

    /// Enable/disable the per-player-square FOV cache.
    pub fn set_fov_cache_enabled(&mut self, enabled: bool) {
        self.fov_cache_enabled = enabled;
        self.fov_cache = None;
    }

    /// Drop the cached player FOV. Called whenever the map's sight blockers or
    /// portals change, since the cache key is only the player square.
    fn invalidate_fov_cache(&mut self) {
        self.fov_cache = None;
    }

    /// Override the player's sight radius (profiling / tuning). Clears the FOV
    /// cache since results change.
    pub fn set_player_sight_radius(&mut self, radius: u32) {
        self.player_sight_radius = radius;
        self.fov_cache = None;
    }

    pub fn resize_terminal(&mut self, terminal_width: u16, terminal_height: u16) {
        self.graphics.resize_terminal(terminal_width, terminal_height);
    }

    pub fn player_sight_radius(&self) -> u32 {
        self.player_sight_radius
    }

    /// Current HUD layout for this game's terminal/sight radius. Used by the
    /// report overlay so it reuses the exact game viewport and legend slot.
    pub fn hud_layout(&self) -> HudLayout {
        if self.hud_enabled {
            compute_hud_layout(
                self.graphics.screen.terminal_width,
                self.graphics.screen.terminal_height,
                self.player_sight_radius,
            )
        } else {
            HudLayout {
                viewport: ScreenRect {
                    x: 0,
                    y: 0,
                    width: self.graphics.screen.terminal_width as i32,
                    height: self.graphics.screen.terminal_height as i32,
                },
                legend: None,
                placement: None,
            }
        }
    }

    pub fn set_hud_enabled(&mut self, enabled: bool) {
        self.hud_enabled = enabled;
    }

    pub fn hud_enabled(&self) -> bool {
        self.hud_enabled
    }

    pub fn set_status_message(&mut self, message: impl Into<String>) {
        self.status_message = Some(message.into());
    }

    pub fn clear_status_message(&mut self) {
        self.status_message = None;
    }

    pub fn status_message(&self) -> Option<&str> {
        self.status_message.as_deref()
    }

    /// Map a 1-based terminal character cell to the world square it shows.
    /// `None` when the cell is outside the world viewport (e.g. the legend).
    pub fn world_square_at_terminal_cell(&self, term_x: u16, term_y: u16) -> Option<WorldSquare> {
        let pos = point2(term_x as i32 - 1, term_y as i32 - 1);
        if !self.graphics.screen.is_inside_viewport(pos) {
            return None;
        }
        Some(
            self.graphics
                .screen
                .screen_buffer_character_square_to_world_square(pos),
        )
    }

    /// The player FOV for the draw pass, optionally served from the cache. The
    /// FOV is a pure function of the player square plus the static map, so it
    /// only needs recomputing when the player changes square.
    fn player_fov_for_draw(&mut self) -> Rc<FieldOfViewResult> {
        if !self.fov_cache_enabled {
            return Rc::new(self.player_field_of_view());
        }
        let square = self.player_square();
        let stale = self.fov_cache.as_ref().map(|(cached, _)| *cached) != Some(square);
        if stale {
            let fov = self.player_field_of_view();
            self.fov_cache = Some((square, Rc::new(fov)));
        }
        Rc::clone(&self.fov_cache.as_ref().unwrap().1)
    }

    /// The player's FOV plus the flat portal-recursion trace (roadmap W.C).
    #[cfg(feature = "debug-tools")]
    pub fn player_field_of_view_traced(&self) -> (FieldOfViewResult, FovTrace) {
        let mut trace = FovTrace::default();
        let fov = self.compute_player_field_of_view(Some(&mut trace));
        (fov, trace)
    }

    /// Per-view-frame blocker summary for the current player FOV. Each entry
    /// shows the frame's cumulative altitude offset/altitude and the blocker
    /// columns that frame tested against.
    #[cfg(feature = "debug-tools")]
    pub fn fov_frame_diagnostics(&self) -> Vec<FovFrameDiagnostic> {
        let fov = self.player_field_of_view();
        let mut offsets: Vec<i32> = fov
            .view_frame_depths()
            .into_iter()
            .map(|(frame, _)| frame.altitude_offset)
            .collect();
        offsets.sort_unstable();
        offsets.dedup();
        offsets
            .into_iter()
            .map(|offset| {
                let altitude = self.player_altitude() + offset;
                let mut blockers: Vec<[i32; 2]> = self
                    .terrain
                    .sight_blockers_above(altitude)
                    .into_iter()
                    .map(|square| [square.x, square.y])
                    .collect();
                blockers.sort();
                FovFrameDiagnostic {
                    altitude_offset: offset,
                    altitude,
                    blockers,
                }
            })
            .collect()
    }

    /// FOV self-consistency violations for the current player view (roadmap
    /// W.D). Empty means no square is fully visible in one portal depth while
    /// partially visible in another.
    #[cfg(feature = "debug-tools")]
    pub fn fov_invariant_violations(&self) -> Vec<crate::fov_stuff::FovInvariantViolation> {
        let (fov, _trace) = self.player_field_of_view_traced();
        crate::fov_stuff::fov_visibility_consistency_violations(&fov)
    }

    /// Explain how a screen-buffer square got its glyph (roadmap W.B).    ///
    /// `(square_x, y)` uses the same buffer coordinates as the screen's square
    /// addressing (one world square = two character columns): the left glyph
    /// column is `square_x * 2`. Reports the final color, the world square it
    /// maps to, and every FOV visibility (absolute square, portal depth,
    /// rotation, partial mask) that could have contributed, plus the
    /// draw-buffer drawable at each.
    #[cfg(feature = "debug-tools")]
    pub fn explain_screen_cell(&self, square_x: usize, y: usize) -> String {
        let (fov, _trace) = self.player_field_of_view_traced();
        let Some(explained) = self.screen_cell_explanation(&fov, square_x, y) else {
            return format!(
                "cell screen-square ({square_x}, row {y}) is out of bounds (terminal {}x{})",
                self.graphics.screen.terminal_width, self.graphics.screen.terminal_height
            );
        };

        let mut out = String::new();
        out.push_str(&format!(
            "cell screen-square ({}, {}) = char cols {}..{} (row {}); world({},{}) rel({},{}) fov_center({},{}):\n",
            explained.square_x,
            explained.y,
            explained.square_x * 2,
            explained.square_x * 2 + 1,
            explained.y,
            explained.world_square.x,
            explained.world_square.y,
            explained.relative_square.x,
            explained.relative_square.y,
            explained.fov_center.x,
            explained.fov_center.y,
        ));
        out.push_str(&format!(
            "  final: {:?} fg({},{},{}) bg({},{},{})\n",
            explained.character,
            explained.fg.r,
            explained.fg.g,
            explained.fg.b,
            explained.bg.r,
            explained.bg.g,
            explained.bg.b,
        ));
        out.push_str(&format!(
            "  fov visibilities: {}\n",
            explained.visibilities.len()
        ));
        for visibility in &explained.visibilities {
            out.push_str(&format!(
                "    depth {} abs({},{}) rot {} abs_vis {:?} rel_vis {:?}\n",
                visibility.depth,
                visibility.absolute_square.x,
                visibility.absolute_square.y,
                visibility.rotation_quarter_turns,
                visibility.abs_vis,
                visibility.rel_vis,
            ));
            out.push_str(&format!(
                "      draw_buffer: {}\n",
                visibility.drawable_debug
            ));
        }
        if explained.visibilities.is_empty() {
            out.push_str("    (no FOV visibility maps to this cell)\n");
        }
        out
    }

    /// The structured form of [`Self::explain_screen_cell`], shared with the
    /// full-frame `screen-explain` dump. `None` when the screen square is out of
    /// bounds.
    #[cfg(feature = "debug-tools")]
    pub fn screen_cell_explanation(
        &self,
        fov: &FieldOfViewResult,
        square_x: usize,
        y: usize,
    ) -> Option<ScreenCellExplanation> {
        let screen = &self.graphics.screen;
        let x = square_x * 2;
        if x >= screen.terminal_width as usize || y >= screen.terminal_height as usize {
            return None;
        }

        let glyph = screen.screen_buffer[x][y];
        let buffer_square = ScreenBufferCharacterSquare::new(x as i32, y as i32);
        let world_square = screen.screen_buffer_character_square_to_world_square(buffer_square);
        let relative_square = world_square - fov.root_square();

        let visibilities = fov
            .visibilities_of_relative_square(relative_square)
            .into_iter()
            .map(|visibility| {
                let absolute = visibility.absolute_square();
                let drawable = self
                    .graphics
                    .get_drawable_for_square_from_draw_buffer(absolute);
                let drawable_kind = drawable
                    .map(drawable_kind_name)
                    .unwrap_or_else(|| "<none>".to_string());
                let drawable_debug = drawable
                    .map(|drawable| format!("{drawable:?}"))
                    .unwrap_or_else(|| "<none>".to_string());
                CellVisibilityExplanation {
                    depth: visibility.portal_depth(),
                    absolute_square: absolute,
                    rotation_quarter_turns: visibility
                        .portal_rotation_from_relative_to_absolute()
                        .quarter_turns(),
                    abs_vis: visibility.square_visibility_in_absolute_frame().as_string(),
                    rel_vis: visibility.square_visibility_in_relative_frame().as_string(),
                    drawable_kind,
                    drawable_debug,
                }
            })
            .collect();

        Some(ScreenCellExplanation {
            square_x,
            y,
            world_square,
            relative_square,
            fov_center: fov.root_square(),
            character: glyph.character,
            fg: glyph.fg_color,
            bg: glyph.bg_color,
            visibilities,
        })
    }

    pub fn get_color_for_faction(&self, faction: Faction) -> RGB8 {
        if faction == self.red_pawn_faction {
            RED_PAWN_COLOR
        } else {
            WHITE
        }
    }

    pub fn portal_aware_single_step(
        &self,
        start: SquareWithKingDir,
    ) -> Result<SquareWithKingDir, ()> {
        self.portal_geometry.portal_aware_single_step(start)
    }

    pub fn multiple_portal_aware_steps(
        &self,
        start: SquareWithKingDir,
        num_steps: u32,
    ) -> Result<SquareWithKingDir, ()> {
        self.portal_geometry
            .multiple_portal_aware_steps(start, num_steps)
    }
}

#[cfg(test)]
mod tests;

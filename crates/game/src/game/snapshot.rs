//! Runtime debug dumps: the full game state, the rendered screen, and the
//! input history as of a moment during play. Triggered by pressing Ctrl-P so a
//! transient rendering bug can be captured from a live session. Each capture
//! becomes a new numbered snapshot directory with a typed `notes.md` note.

use std::path::{Path, PathBuf};
use std::str::FromStr;
use std::time::Duration;

use crate::LogicalTime;

use euclid::Angle;
use serde::Deserialize;
use termion::event::{Event, Key, MouseButton, MouseEvent};

use crate::game::{ConveyorBelt, DeathCube, FloatingEntityId, FloatingHunterDrone, Game, IncubatingPawn, Player, VoxelMaterial, Widget, CONVEYOR_BELT_MOVEMENT_PERIOD, FLOOR_LAYER_Z};
use crate::piece::{Faction, Piece, PieceType, Upgrade};
use rgb::RGB8;
use terminal_rendering::glyph::Glyph;
use utility::coordinate_frame_conversions::{
    GridExtent, WorldMove, WorldPoint, WorldSquare, WorldStep, WorldVoxel,
};
use utility::{squares_in_extent, KingWorldStep, QuarterTurnsAnticlockwise, SquareWithOrthogonalDir};

pub const SNAPSHOT_KEY: Key = Key::Ctrl('p');

#[derive(Clone)]
pub struct InputRecord {
    pub millis_from_start: u128,
    pub event: Event,
}

/// The repo root's `snapshot/` directory. Anchored to the crate manifest so
/// it does not depend on the working directory the game was launched from.
pub fn snapshot_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../snapshot")
}

/// The repo root's `snapshots/` directory, where live captures are filed.
pub fn snapshots_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../snapshots")
}

/// One past the highest integer issue number among `existing_names`, so numbers
/// are assigned strictly upward and never reused. Names that are not purely
/// numeric (e.g. `README.md`, descriptive issues) are ignored. Callers must pass
/// the archived numbers too (see [`snapshot_number_names`]), or a solved issue's
/// number would be handed out again. Exposed for testing.
pub fn next_snapshot_number(existing_names: impl IntoIterator<Item = String>) -> u32 {
    existing_names
        .into_iter()
        .filter_map(|name| name.parse::<u32>().ok())
        .max()
        .map(|max| max + 1)
        .unwrap_or(1)
}

/// Every candidate snapshot name in the flat `snapshots/` directory. Numbers
/// are never reused because all snapshots live in one directory.
fn snapshot_number_names(issues: &Path) -> Vec<String> {
    std::fs::read_dir(issues)
        .ok()
        .into_iter()
        .flatten()
        .flatten()
        .map(|entry| entry.file_name().to_string_lossy().into_owned())
        .collect()
}

/// Create a fresh, sequentially numbered snapshot directory containing an empty
/// `snapshot/` subdirectory and an empty `notes.md` for the human description.
pub fn create_new_snapshot(_map_name: Option<&str>) -> Result<PathBuf, String> {
    let issues = snapshots_dir();
    let number = next_snapshot_number(snapshot_number_names(&issues));
    let issue_dir = issues.join(format!("{number:04}"));
    std::fs::create_dir_all(issue_dir.join("snapshot"))
        .map_err(|error| format!("Could not create issue dir {}: {error}", issue_dir.display()))?;
    write_file(&issue_dir.join("notes.md"), "");
    Ok(issue_dir)
}

/// Create a fresh, sequentially numbered snapshot directory with an empty
/// `snapshot/` subdirectory but **no** `notes.md` yet. Used by the report
/// overlay (issue 0021), which writes the plain description afterward.
pub fn create_snapshot_dir() -> Result<PathBuf, String> {
    create_snapshot_dir_in(&snapshots_dir())
}

pub(crate) fn create_snapshot_dir_in(base: &Path) -> Result<PathBuf, String> {
    let number = next_snapshot_number(snapshot_number_names(base));
    let issue_dir = base.join(format!("{number:04}"));
    std::fs::create_dir_all(issue_dir.join("snapshot"))
        .map_err(|error| format!("Could not create issue dir {}: {error}", issue_dir.display()))?;
    Ok(issue_dir)
}

pub fn write_snapshot(game: &Game, input_history: &[InputRecord], map_name: Option<&str>) {
    write_snapshot_to(&snapshot_dir(), game, input_history, map_name);
}

/// Write the three snapshot files into `dir`, creating it if needed.
pub fn write_snapshot_to(
    dir: &Path,
    game: &Game,
    input_history: &[InputRecord],
    map_name: Option<&str>,
) {
    if let Err(error) = std::fs::create_dir_all(dir) {
        eprintln!("Could not create snapshot directory {}: {error}", dir.display());
        return;
    }

    write_file(&dir.join("screen.txt"), &screen_text(game));
    write_file(
        &dir.join("game_state.json"),
        &game_state_json(game, map_name),
    );
    write_file(
        &dir.join("input_history.json"),
        &input_history_json(input_history),
    );

    eprintln!("Wrote debug snapshot to {}", dir.display());
}

fn write_file(path: &std::path::Path, contents: &str) {
    if let Err(error) = std::fs::write(path, contents) {
        eprintln!("Could not write {}: {error}", path.display());
    }
}

/// The rendered character grid as ANSI-colored text, one line per terminal
/// row — the same encoding the blessed rendering tests use.
pub(crate) fn screen_text(game: &Game) -> String {
    let screen = &game.graphics.screen;
    let width = screen.terminal_width as usize;
    let height = screen.terminal_height as usize;
    let mut out = String::new();
    for y in 0..height {
        for x in 0..width {
            out.push_str(&screen.screen_buffer[x][y].to_string());
        }
        out.push_str(&Glyph::reset_colors());
        out.push('\n');
    }
    out
}

pub(crate) fn game_state_json(game: &Game, map_name: Option<&str>) -> String {
    let mut fields = vec![
        ("map", opt_string_json(map_name)),
        ("running", game.running.to_string()),
        ("board_width", game.grid_extent().width.to_string()),
        ("board_height", game.grid_extent().height.to_string()),
        ("turn_count", game.turn_count.to_string()),
        (
            "world_time_seconds",
            game.world_time_since_start().as_secs_f32().to_string(),
        ),
        // The clock the captured frame was *drawn* at. The starfield and
        // animations read this, and it differs from `world_time` (which drives
        // gameplay), so re-rendering at `world_time` alone drifts the stars.
        (
            "logical_time_seconds",
            game.graphics
                .current_time()
                .saturating_duration_since(game.graphics.start_time())
                .as_secs_f32()
                .to_string(),
        ),
        ("player", player_json(game)),
        ("sight_radius", game.player_sight_radius.to_string()),
        ("pieces", json_sorted_array(game.pieces.iter().map(|(&square, &piece)| piece_json(square, &piece)))),
        (
            "voxels",
            json_sorted_array(
                game.terrain
                    .placed_voxels()
                    .map(|voxel| voxel_json(voxel)),
            ),
        ),
        (
            "materials",
            json_sorted_array(
                game.terrain
                    .materials()
                    .map(|(square, material)| material_json(square, material)),
            ),
        ),
        (
            "upgrades",
            json_sorted_array(game.floor_features.upgrades.iter().map(|(&square, &upgrade)| {
                json_object([
                    ("square", square_json(square)),
                    ("type", string_json(&upgrade.to_string())),
                ])
            })),
        ),
        (
            "conveyor_belts",
            json_sorted_array(
                game.floor_features
                    .conveyor_belts
                    .iter()
                    .map(|(&square, &belt)| conveyor_belt_json(square, belt)),
            ),
        ),
        (
            "floor_push_arrows",
            json_sorted_array(
                game.floor_push_arrows
                    .iter()
                    .map(|(&square, step)| directed_square_json(square, step.step())),
            ),
        ),
        (
            "widgets",
            json_sorted_array(game.widgets.iter().map(|(&square, widget)| {
                json_object([
                    ("square", square_json(square)),
                    ("val", widget.val().to_string()),
                ])
            })),
        ),
        (
            "incubating_pawns",
            json_sorted_array(game.incubating_pawns.iter().map(|(&square, pawn)| {
                json_object([
                    ("square", square_json(square)),
                    ("age_in_turns", pawn.age_in_turns.to_string()),
                    ("faction", faction_json(pawn.faction)),
                ])
            })),
        ),
        ("death_cubes", death_cubes_json(game)),
        ("floating_hunter_drones", hunter_drones_json(game)),
        ("portals", portals_json(game)),
        ("rng_state", rng_state_json(game)),
        ("screen", screen_state_json(game)),
    ];

    if game.hud_enabled() {
        fields.push(("hud_enabled", "true".to_string()));
    }

    let ramps: Vec<(WorldSquare, i32)> = game.terrain.ramps().collect();
    if !ramps.is_empty() {
        fields.push((
            "ramps",
            json_sorted_array(ramps.into_iter().map(|(square, z)| {
                json_array([
                    square.x.to_string(),
                    square.y.to_string(),
                    z.to_string(),
                ])
            })),
        ));
    }

    // The floor is a full board rect by default; only record it when a map has
    // real voids (or a partial floor), so ordinary snapshots stay compact.
    if let Some(floor_cells) = non_default_floor_cells(game) {
        fields.push((
            "floor_cells",
            json_sorted_array(floor_cells.iter().map(|&[x, y]| square_json(square_from_array([x, y])))),
        ));
    }

    // Stable output makes snapshots diffable across runs.
    fields.sort_by_key(|(name, _)| *name);

    json_object(fields)
}

/// The `z = -1` slab cells, as `[x, y]`, when they differ from the full board
/// rect; `None` means "the default full floor".
fn non_default_floor_cells(game: &Game) -> Option<Vec<[i32; 2]>> {
    let floor: Vec<[i32; 2]> = game
        .terrain
        .floor_voxels()
        .into_iter()
        .map(|voxel| [voxel.x, voxel.y])
        .collect();
    let full = squares_in_extent(game.grid_extent());
    if floor.len() == full.len()
        && floor.iter().all(|&[x, y]| full.contains(&square_from_array([x, y])))
    {
        return None;
    }
    Some(floor)
}

fn player_json(game: &Game) -> String {
    match &game.player_optional {
        None => "null".to_string(),
        Some(player) => {
            let fields = vec![
                ("position", square_json(player.position)),
                ("faced_direction", step_json(player.faced_direction.step())),
                ("blink_range", player.blink_range.to_string()),
            ];
            json_object(fields)
        }
    }
}

fn piece_json(square: WorldSquare, piece: &Piece) -> String {
    let faced_direction = if piece.can_turn() {
        step_json(piece.faced_direction().step())
    } else {
        "null".to_string()
    };
    json_object([
        ("square", square_json(square)),
        ("type", string_json(&piece.piece_type.to_string())),
        ("faction", faction_json(piece.faction)),
        ("faced_direction", faced_direction),
    ])
}

fn death_cubes_json(game: &Game) -> String {
    json_sorted_array(game.death_cubes.iter().map(|cube| {
        json_object([
            ("id", cube.id.0.to_string()),
            ("position", point_json(cube.position)),
            ("velocity", move_json(cube.velocity)),
            ("altitude", cube.altitude().to_string()),
        ])
    }))
}

fn hunter_drones_json(game: &Game) -> String {
    json_sorted_array(game.floating_hunter_drones.iter().map(|drone| {
        json_object([
            ("id", drone.id.0.to_string()),
            ("position", point_json(drone.position)),
            ("velocity", move_json(drone.velocity)),
            (
                "sight_direction_degrees",
                drone.sight_direction.radians.to_degrees().to_string(),
            ),
            ("altitude", drone.altitude().to_string()),
        ])
    }))
}

/// The gameplay RNG state, as an embedded JSON string. Serialized so a loaded
/// snapshot resumes the exact random stream (roadmap W.A).
fn rng_state_json(game: &Game) -> String {
    string_json(&serde_json::to_string(&game.rng).expect("serialize rng state"))
}

fn portals_json(game: &Game) -> String {    let mut portals: Vec<_> = game.portal_geometry.iter_portals().collect();
    portals.sort_by_key(|portal| {
        let entrance = portal.entrance().square();
        let exit = portal.exit().square();
        (entrance.x, entrance.y, exit.x, exit.y)
    });
    json_sorted_array(portals.into_iter().map(|portal| {
        json_object([
            ("entrance", pose_json(portal.entrance())),
            ("exit", pose_json(portal.exit())),
            ("entrance_elevation", portal.entrance_elevation().to_string()),
            ("exit_elevation", portal.exit_elevation().to_string()),
        ])
    }))
}

fn screen_state_json(game: &Game) -> String {
    let screen = &game.graphics.screen;
    json_object([
        ("terminal_width", screen.terminal_width.to_string()),
        ("terminal_height", screen.terminal_height.to_string()),
        (
            "rotation_quarter_turns",
            screen.rotation().quarter_turns().to_string(),
        ),
        ("origin", square_json(screen.screen_origin_as_world_square())),
        ("center", square_json(screen.screen_center_as_world_square())),
    ])
}

pub(crate) fn input_history_json(input_history: &[InputRecord]) -> String {
    json_array(input_history.iter().map(|record| {
        json_object([
            ("t_ms", record.millis_from_start.to_string()),
            ("event", event_json(&record.event)),
        ])
    }))
}

fn event_json(event: &Event) -> String {
    match event {
        Event::Key(key) => json_object([
            ("kind", string_json("key")),
            ("key", key_json(*key)),
        ]),
        Event::Mouse(mouse) => json_object([
            ("kind", string_json("mouse")),
            ("mouse", mouse_json(*mouse)),
        ]),
        Event::Unsupported(bytes) => json_object([
            ("kind", string_json("unsupported")),
            ("byte_count", bytes.len().to_string()),
        ]),
    }
}

fn key_json(key: Key) -> String {
    match key {
        Key::Char(c) => named_value_json("char", &c.to_string()),
        Key::Alt(c) => named_value_json("alt", &c.to_string()),
        Key::Ctrl(c) => named_value_json("ctrl", &c.to_string()),
        Key::F(n) => named_value_json("function", &n.to_string()),
        named => json_object([("type", string_json(&format!("{named:?}").to_lowercase()))]),
    }
}

fn mouse_json(mouse: MouseEvent) -> String {
    match mouse {
        MouseEvent::Press(button, x, y) => json_object([
            ("action", string_json("press")),
            ("button", string_json(&button_name(button))),
            ("x", x.to_string()),
            ("y", y.to_string()),
        ]),
        MouseEvent::Release(x, y) => json_object([
            ("action", string_json("release")),
            ("x", x.to_string()),
            ("y", y.to_string()),
        ]),
        MouseEvent::Hold(x, y) => json_object([
            ("action", string_json("hold")),
            ("x", x.to_string()),
            ("y", y.to_string()),
        ]),
    }
}

fn button_name(button: MouseButton) -> String {
    format!("{button:?}").to_lowercase()
}

fn named_value_json(name: &str, value: &str) -> String {
    json_object([
        ("type", string_json(name)),
        ("value", string_json(value)),
    ])
}

fn faction_json(faction: Faction) -> String {
    match faction {
        Faction::Unaligned => string_json("unaligned"),
        Faction::RedPawn => string_json("red_pawn"),
        Faction::DeathCube => string_json("death_cube"),
        Faction::Enemy(id) => json_object([("enemy", id.to_string())]),
    }
}

fn directed_square_json(square: WorldSquare, step: WorldStep) -> String {
    json_object([
        ("square", square_json(square)),
        ("direction", step_json(step)),
    ])
}

/// A conveyor belt. The movement period is omitted at the default so snapshots
/// of default-speed belts are unchanged; a per-belt period lets a run ramp and
/// separate belts differ (issue 0016).
fn conveyor_belt_json(square: WorldSquare, belt: ConveyorBelt) -> String {
    let mut fields: Vec<(&'static str, String)> = vec![
        ("square", square_json(square)),
        ("direction", step_json(belt.direction.step())),
    ];
    if belt.movement_period != CONVEYOR_BELT_MOVEMENT_PERIOD {
        fields.push((
            "period_millis",
            belt.movement_period.as_millis().to_string(),
        ));
    }
    json_object(fields)
}

fn pose_json(pose: utility::SquareWithOrthogonalDir) -> String {
    json_object([
        ("square", square_json(pose.square())),
        ("direction", step_json(pose.direction().step())),
    ])
}

fn square_json(square: WorldSquare) -> String {
    format!("[{}, {}]", square.x, square.y)
}

fn voxel_json(voxel: WorldVoxel) -> String {
    format!("[{}, {}, {}]", voxel.x, voxel.y, voxel.z)
}

/// Material overrides encode `Floor` as `-1` in the color slots.
fn material_json(square: WorldSquare, material: VoxelMaterial) -> String {
    match material {
        VoxelMaterial::Tint(color) => format!(
            "[{}, {}, {}, {}, {}]",
            square.x, square.y, color.r, color.g, color.b
        ),
        VoxelMaterial::Floor => format!("[{}, {}, -1, -1, -1]", square.x, square.y),
    }
}

fn point_json(point: WorldPoint) -> String {
    format!("[{}, {}]", point.x, point.y)
}

fn step_json(step: WorldStep) -> String {
    format!("[{}, {}]", step.x, step.y)
}

fn move_json(movement: WorldMove) -> String {
    format!("[{}, {}]", movement.x, movement.y)
}

fn opt_string_json(value: Option<&str>) -> String {
    value.map(string_json).unwrap_or_else(|| "null".to_string())
}

fn json_array(items: impl IntoIterator<Item = String>) -> String {
    let items: Vec<String> = items.into_iter().collect();
    format!("[{}]", items.join(", "))
}

/// Like `json_array`, but sorts elements so snapshots of unordered
/// collections (HashMaps, HashSets) are diffable across runs.
fn json_sorted_array(items: impl IntoIterator<Item = String>) -> String {
    let mut items: Vec<String> = items.into_iter().collect();
    items.sort();
    json_array(items)
}

fn json_object(fields: impl IntoIterator<Item = (&'static str, String)>) -> String {
    let fields: Vec<String> = fields
        .into_iter()
        .map(|(name, value)| format!("{}: {}", string_json(name), value))
        .collect();
    format!("{{{}}}", fields.join(", "))
}

fn string_json(value: &str) -> String {
    let mut out = String::with_capacity(value.len() + 2);
    out.push('"');
    for c in value.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if (c as u32) < 0x20 => out.push_str(&format!("\\u{:04x}", c as u32)),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

// --- Loading -----------------------------------------------------------------
//
// The writer above emits a flat, JSON-friendly projection of `Game`. Loading
// mirrors that projection with a DTO whose fields are only plain JSON shapes
// (arrays, numbers, strings); no internal game type derives serde. The DTO is
// then applied through the same `place_*` builders the map set-up code uses.

#[derive(Deserialize)]
struct SnapshotData {
    #[serde(default)]
    running: bool,
    board_width: u32,
    board_height: u32,
    turn_count: u32,
    world_time_seconds: f32,
    /// Logical (draw) time at capture. Absent in older snapshots, which fall
    /// back to `world_time_seconds`.
    #[serde(default)]
    logical_time_seconds: Option<f32>,
    player: Option<PlayerDto>,
    /// Player sight radius at capture. Absent in older snapshots, which fall
    /// back to `PLAYER_SIGHT_RADIUS`. Maps can override it (e.g. `cubes`).
    #[serde(default)]
    sight_radius: Option<u32>,
    /// Whether the capture was drawn with the controls legend/HUD layout.
    #[serde(default)]
    hud_enabled: bool,
    #[serde(default)]
    pieces: Vec<PieceDto>,
    /// Legacy single-height block squares, from snapshots before terrain
    /// voxels existed. Loaded as one-voxel columns.
    #[serde(default)]
    blocks: Vec<[i32; 2]>,
    #[serde(default)]
    voxels: Vec<[i32; 3]>,
    #[serde(default)]
    materials: Vec<[i32; 5]>,
    /// Ramp squares with their lower altitude `z`, `[x, y, z]`. Absent when
    /// the map has no ramps, so older snapshots stay byte-identical.
    #[serde(default)]
    ramps: Vec<[i32; 3]>,
    /// Explicit `z = -1` floor cells, present only when the floor is not the
    /// default full board rect (e.g. a map with real voids). Absent means the
    /// full `board_width x board_height` rect.
    #[serde(default)]
    floor_cells: Option<Vec<[i32; 2]>>,
    #[serde(default)]
    upgrades: Vec<UpgradeDto>,
    #[serde(default)]
    conveyor_belts: Vec<ConveyorBeltDto>,
    #[serde(default)]
    floor_push_arrows: Vec<DirectedDto>,
    #[serde(default)]
    widgets: Vec<WidgetDto>,
    #[serde(default)]
    incubating_pawns: Vec<IncubatingDto>,
    #[serde(default)]
    death_cubes: Vec<CubeDto>,
    #[serde(default)]
    floating_hunter_drones: Vec<DroneDto>,
    #[serde(default)]
    portals: Vec<PortalDto>,
    /// Opaque serde-JSON encoding of the `ChaCha8Rng` state. Absent in older
    /// snapshots, which fall back to the default seed.
    #[serde(default)]
    rng_state: Option<String>,
    screen: ScreenDto,
}

impl SnapshotData {
    /// The draw clock to re-render at: the captured logical time, or
    /// `world_time_seconds` for older snapshots that predate the field.
    fn draw_elapsed(&self) -> Duration {
        let seconds = self
            .logical_time_seconds
            .unwrap_or(self.world_time_seconds)
            .max(0.0);
        Duration::from_secs_f32(seconds)
    }
}

#[derive(Deserialize)]
struct PlayerDto {
    position: [i32; 2],
    faced_direction: [i32; 2],
    blink_range: u32,
}

#[derive(Deserialize)]
struct PieceDto {
    square: [i32; 2],
    #[serde(rename = "type")]
    piece_type: String,
    faction: FactionDto,
    faced_direction: Option<[i32; 2]>,
}

#[derive(Deserialize)]
struct UpgradeDto {
    square: [i32; 2],
    #[serde(rename = "type")]
    upgrade_type: String,
}

#[derive(Deserialize)]
struct DirectedDto {
    square: [i32; 2],
    direction: [i32; 2],
}

#[derive(Deserialize)]
struct ConveyorBeltDto {
    square: [i32; 2],
    direction: [i32; 2],
    /// Absent in older captures and for default-speed belts.
    #[serde(default)]
    period_millis: Option<u64>,
}

#[derive(Deserialize)]
struct WidgetDto {
    square: [i32; 2],
    val: u32,
}

#[derive(Deserialize)]
struct IncubatingDto {
    square: [i32; 2],
    age_in_turns: u32,
    faction: FactionDto,
}

#[derive(Deserialize)]
struct CubeDto {
    id: u64,
    position: [f32; 2],
    velocity: [f32; 2],
    #[serde(default)]
    altitude: i32,
}

#[derive(Deserialize)]
struct DroneDto {
    id: u64,
    position: [f32; 2],
    velocity: [f32; 2],
    sight_direction_degrees: f32,
    #[serde(default)]
    altitude: i32,
}

#[derive(Deserialize)]
struct PortalDto {
    entrance: PoseDto,
    exit: PoseDto,
    #[serde(default)]
    entrance_elevation: Option<i32>,
    #[serde(default)]
    exit_elevation: Option<i32>,
}

#[derive(Deserialize)]
struct PoseDto {
    square: [i32; 2],
    direction: [i32; 2],
}

#[derive(Deserialize)]
struct ScreenDto {
    terminal_width: u16,
    terminal_height: u16,
    rotation_quarter_turns: i32,
}

/// Factions serialize either as a bare name (`"red_pawn"`) or as an enemy
/// object (`{"enemy": 0}`), so serde needs an untagged union here.
#[derive(Deserialize)]
#[serde(untagged)]
enum FactionDto {
    Name(String),
    Enemy { enemy: u32 },
}

impl FactionDto {
    fn to_faction(&self) -> Faction {
        match self {
            FactionDto::Name(name) => match name.as_str() {
                "unaligned" => Faction::Unaligned,
                "red_pawn" => Faction::RedPawn,
                "death_cube" => Faction::DeathCube,
                other => panic!("Unknown faction '{other}' in snapshot"),
            },
            FactionDto::Enemy { enemy } => Faction::Enemy(*enemy),
        }
    }

    fn enemy_id(&self) -> Option<u32> {
        match self {
            FactionDto::Enemy { enemy } => Some(*enemy),
            FactionDto::Name(_) => None,
        }
    }
}

fn square_from_array(value: [i32; 2]) -> WorldSquare {
    WorldSquare::new(value[0], value[1])
}

fn step_from_array(value: [i32; 2]) -> WorldStep {
    WorldStep::new(value[0], value[1])
}

fn point_from_array(value: [f32; 2]) -> WorldPoint {
    WorldPoint::new(value[0], value[1])
}

fn move_from_array(value: [f32; 2]) -> WorldMove {
    WorldMove::new(value[0], value[1])
}

fn pose_from_dto(pose: &PoseDto) -> SquareWithOrthogonalDir {
    SquareWithOrthogonalDir::from_square_and_step(
        square_from_array(pose.square),
        step_from_array(pose.direction),
    )
}

/// Read a snapshot directory's `game_state.json` and rebuild the `Game` it
/// describes. `start_time` anchors the reconstructed world clock, so passing
/// `Instant::now()` resumes realtime effects from the captured elapsed time.
/// Load `input_history.json` from a snapshot directory, if present.
pub fn load_input_history(dir: &Path) -> Result<Vec<InputRecord>, String> {
    let path = dir.join("input_history.json");
    let text = match std::fs::read_to_string(&path) {
        Ok(text) => text,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(Vec::new()),
        Err(error) => return Err(format!("Could not read {}: {error}", path.display())),
    };
    parse_input_history_json(&text)
}

/// Parse the JSON array written by `input_history_json` back into events.
pub fn parse_input_history_json(text: &str) -> Result<Vec<InputRecord>, String> {
    let value: serde_json::Value = serde_json::from_str(text)
        .map_err(|error| format!("Could not parse input history: {error}"))?;
    let records = value
        .as_array()
        .ok_or_else(|| "input history is not a JSON array".to_string())?;
    let mut history = Vec::new();
    for record in records {
        let t_ms = record
            .get("t_ms")
            .and_then(|v| v.as_u64().or_else(|| v.as_str().and_then(|s| s.parse().ok())))
            .ok_or_else(|| "input record missing t_ms".to_string())?;
        let event_value = record
            .get("event")
            .ok_or_else(|| "input record missing event".to_string())?;
        let kind = event_value
            .get("kind")
            .and_then(|v| v.as_str())
            .ok_or_else(|| "input event missing kind".to_string())?;
        let event = match kind {
            "key" => Event::Key(parse_key_json(
                event_value.get("key").ok_or_else(|| "key event missing key".to_string())?,
            )?),
            "mouse" => Event::Mouse(parse_mouse_json(
                event_value
                    .get("mouse")
                    .ok_or_else(|| "mouse event missing mouse".to_string())?,
            )?),
            _ => continue,
        };
        history.push(InputRecord {
            millis_from_start: t_ms as u128,
            event,
        });
    }
    Ok(history)
}

fn parse_key_json(value: &serde_json::Value) -> Result<Key, String> {
    let kind = value
        .get("type")
        .and_then(|v| v.as_str())
        .ok_or_else(|| "key missing type".to_string())?;
    let text = value.get("value").and_then(|v| v.as_str()).unwrap_or("");
    let first = || text.chars().next().ok_or_else(|| format!("key {kind} missing value"));
    Ok(match kind {
        "char" => Key::Char(first()?),
        "alt" => Key::Alt(first()?),
        "ctrl" => Key::Ctrl(first()?),
        "function" => Key::F(text.parse().map_err(|_| "bad function key".to_string())?),
        "backspace" => Key::Backspace,
        "left" => Key::Left,
        "right" => Key::Right,
        "up" => Key::Up,
        "down" => Key::Down,
        "home" => Key::Home,
        "end" => Key::End,
        "pageup" => Key::PageUp,
        "pagedown" => Key::PageDown,
        "backtab" => Key::BackTab,
        "delete" => Key::Delete,
        "insert" => Key::Insert,
        "esc" | "escape" => Key::Esc,
        "null" => Key::Null,
        other => return Err(format!("unknown key type {other:?}")),
    })
}

fn parse_mouse_json(value: &serde_json::Value) -> Result<MouseEvent, String> {
    let action = value
        .get("action")
        .and_then(|v| v.as_str())
        .ok_or_else(|| "mouse missing action".to_string())?;
    let x = value
        .get("x")
        .and_then(|v| v.as_u64())
        .ok_or_else(|| "mouse missing x".to_string())? as u16;
    let y = value
        .get("y")
        .and_then(|v| v.as_u64())
        .ok_or_else(|| "mouse missing y".to_string())? as u16;
    Ok(match action {
        "press" => {
            let button = match value.get("button").and_then(|v| v.as_str()) {
                Some("left") => MouseButton::Left,
                Some("right") => MouseButton::Right,
                Some("middle") => MouseButton::Middle,
                Some("wheelup") => MouseButton::WheelUp,
                Some("wheeldown") => MouseButton::WheelDown,
                other => return Err(format!("unknown mouse button {other:?}")),
            };
            MouseEvent::Press(button, x, y)
        }
        "release" => MouseEvent::Release(x, y),
        "hold" => MouseEvent::Hold(x, y),
        other => return Err(format!("unknown mouse action {other:?}")),
    })
}

pub(crate) fn load_snapshot_game(dir: &Path) -> Result<Game, String> {
    let path = dir.join("game_state.json");
    let contents = std::fs::read_to_string(&path)
        .map_err(|error| format!("Could not read {}: {error}", path.display()))?;
    let data: SnapshotData = serde_json::from_str(&contents)
        .map_err(|error| format!("Could not parse {}: {error}", path.display()))?;
    Ok(Game::from_snapshot(data, LogicalTime::ZERO))
}

impl Game {
    /// Rebuild a game from the DTO emitted by `game_state_json`. Transient
    /// visual state (in-flight animations, selectors, mouse smoothing) is
    /// intentionally not restored; only persistent model state is.
    fn from_snapshot(data: SnapshotData, start_time: LogicalTime) -> Game {
        let mut game =
            Game::new(data.screen.terminal_width, data.screen.terminal_height, start_time);

        // The terminal-derived extent can differ from the captured one
        // (maps like `racetrack` clamp the terminal), so trust the snapshot.
        // The floor layer is derived from the grid extent, so it is re-laid for
        // the captured extent rather than serialized.
        game.seed_floor_for_extent(GridExtent::new(data.board_width, data.board_height));
        if let Some(floor_cells) = &data.floor_cells {
            game.terrain.clear_floor();
            for &[x, y] in floor_cells {
                game.place_voxel(WorldVoxel::new(x, y, FLOOR_LAYER_Z));
            }
        }
        game.running = data.running;
        game.turn_count = data.turn_count;
        // Restore the RNG stream (falls back to the seeded default for older
        // snapshots that predate rng_state).
        if let Some(rng_state) = &data.rng_state {
            match serde_json::from_str(rng_state) {
                Ok(rng) => game.rng = rng,
                Err(error) => panic!("Unknown rng_state in snapshot: {error}"),
            }
        }
        game.world_start_time = start_time;
        game.world_time = start_time + Duration::from_secs_f32(data.world_time_seconds.max(0.0));
        // Restore the draw clock too, so a loaded game's next serialize matches
        // and a re-render at `draw_elapsed()` is byte-identical.
        game.graphics
            .set_current_time(start_time + data.draw_elapsed());
        game.graphics
            .screen
            .set_rotation(QuarterTurnsAnticlockwise::new(data.screen.rotation_quarter_turns));
        if let Some(radius) = data.sight_radius {
            game.set_player_sight_radius(radius);
        }
        game.set_hud_enabled(data.hud_enabled);

        if let Some(player) = data.player {
            game.player_optional = Some(Player {
                position: square_from_array(player.position),
                faced_direction: KingWorldStep::new(step_from_array(player.faced_direction)),
                blink_range: player.blink_range,
            });
        }

        // Non-overlapping by construction, but order matches the emptiness
        // guards on `place_block`/`place_upgrade`/`place_piece`.
        for &square in &data.blocks {
            game.place_block(square_from_array(square));
        }
        for &voxel in &data.voxels {
            game.place_voxel(WorldVoxel::new(voxel[0], voxel[1], voxel[2]));
        }
        for &[x, y, z] in &data.ramps {
            game.place_ramp(square_from_array([x, y]), z);
        }
        for material in &data.materials {
            let square = square_from_array([material[0], material[1]]);
            let value = if material[2] < 0 {
                VoxelMaterial::Floor
            } else {
                VoxelMaterial::Tint(RGB8::new(
                    material[2] as u8,
                    material[3] as u8,
                    material[4] as u8,
                ))
            };
            game.set_voxel_material(square, value);
        }
        for upgrade in &data.upgrades {
            let upgrade_type = Upgrade::from_str(&upgrade.upgrade_type)
                .unwrap_or_else(|_| panic!("Unknown upgrade '{}' in snapshot", upgrade.upgrade_type));
            game.place_upgrade(upgrade_type, square_from_array(upgrade.square));
        }
        for piece in &data.pieces {
            let piece_type = PieceType::from_str(&piece.piece_type)
                .unwrap_or_else(|_| panic!("Unknown piece type '{}' in snapshot", piece.piece_type));
            let mut new_piece = Piece::new(piece_type, piece.faction.to_faction());
            if let Some(direction) = piece.faced_direction {
                new_piece.set_faced_direction(KingWorldStep::new(step_from_array(direction)));
            }
            game.place_piece(new_piece, square_from_array(piece.square));
        }
        for belt in &data.conveyor_belts {
            let square = square_from_array(belt.square);
            let direction = step_from_array(belt.direction);
            let belt = match belt.period_millis {
                Some(period_millis) => {
                    ConveyorBelt::new(direction.into(), Duration::from_millis(period_millis))
                }
                None => ConveyorBelt::with_default_period(direction.into()),
            };
            game.floor_features.conveyor_belts.insert(square, belt);
        }
        for arrow in &data.floor_push_arrows {
            game.place_floor_push_arrow(
                square_from_array(arrow.square),
                step_from_array(arrow.direction),
            );
        }
        for widget in &data.widgets {
            game.place_widget(Widget::new(widget.val), square_from_array(widget.square));
        }
        for pawn in &data.incubating_pawns {
            game.incubating_pawns.insert(
                square_from_array(pawn.square),
                IncubatingPawn {
                    age_in_turns: pawn.age_in_turns,
                    faction: pawn.faction.to_faction(),
                },
            );
        }
        for cube in &data.death_cubes {
            let mut death_cube = DeathCube::new(
                FloatingEntityId(cube.id),
                point_from_array(cube.position),
                move_from_array(cube.velocity),
            );
            death_cube.set_altitude(cube.altitude);
            game.death_cubes.push(death_cube);
        }
        for drone in &data.floating_hunter_drones {
            let mut hunter_drone = FloatingHunterDrone::new(
                FloatingEntityId(drone.id),
                point_from_array(drone.position),
                move_from_array(drone.velocity),
                Angle::degrees(drone.sight_direction_degrees),
            );
            hunter_drone.set_altitude(drone.altitude);
            game.floating_hunter_drones.push(hunter_drone);
        }
        // Every registered portal face is dumped, so replaying each as an
        // entrance reconstructs the exact entrance->exit map.
        for portal in &data.portals {
            let entrance_pose = pose_from_dto(&portal.entrance);
            let exit_pose = pose_from_dto(&portal.exit);
            let entrance_elevation = portal
                .entrance_elevation
                .or_else(|| game.terrain.surface_at(entrance_pose.square()))
                .unwrap_or(crate::game::FLOOR_TOP);
            let exit_elevation = portal
                .exit_elevation
                .or_else(|| game.terrain.surface_at(exit_pose.square()))
                .unwrap_or(entrance_elevation);
            game.portal_geometry.create_portal_with_elevations(
                entrance_pose,
                exit_pose,
                entrance_elevation,
                exit_elevation,
            );
        }

        // Counters aren't serialized; recover them from the highest id in use
        // so future spawns don't collide with loaded entities/factions.
        let next_floating_entity_id = data
            .death_cubes
            .iter()
            .map(|cube| cube.id)
            .chain(data.floating_hunter_drones.iter().map(|drone| drone.id))
            .max();
        game.next_floating_entity_id = next_floating_entity_id.map_or(0, |id| id + 1);

        let next_faction_id = data
            .pieces
            .iter()
            .map(|piece| piece.faction.enemy_id())
            .chain(
                data.incubating_pawns
                    .iter()
                    .map(|pawn| pawn.faction.enemy_id()),
            )
            .flatten()
            .max();
        if let Some(id) = next_faction_id {
            game.faction_factory.ensure_id_at_least(id + 1);
        }

        game
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::utils_for_tests::set_up_game_with_player;
    use euclid::{point2, vec2};
    use utility::{STEP_DOWN, STEP_LEFT, STEP_RIGHT, STEP_UP};

    #[test]
    fn next_snapshot_number_picks_one_past_the_max() {
        let names = ["README.md", "0002", "0001", "black-diagonal-seam", "0010"].map(String::from);
        assert_eq!(next_snapshot_number(names), 11);
        assert_eq!(next_snapshot_number(Vec::<String>::new()), 1);
        assert_eq!(next_snapshot_number(["not-a-number"].map(String::from)), 1);
    }

    #[test]
    fn snapshot_numbers_are_never_reused_in_the_flat_directory() {
        let dir = std::env::temp_dir().join(format!(
            "widgetmancer_issue_numbers_{}",
            std::process::id()
        ));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(dir.join("0002")).unwrap();
        std::fs::create_dir_all(dir.join("0001")).unwrap();
        assert_eq!(next_snapshot_number(snapshot_number_names(&dir)), 3);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn write_snapshot_to_writes_all_three_files() {
        let mut game = set_up_game_with_player();
        game.draw_headless_now();
        let dir = std::env::temp_dir().join(format!(
            "widgetmancer_snapshot_dir_{}_{}",
            std::process::id(),
            next_snapshot_number(Vec::<String>::new())
        ));
        let _ = std::fs::remove_dir_all(&dir);

        write_snapshot_to(&dir, &game, &[], Some("test"));

        assert!(dir.join("screen.txt").is_file());
        assert!(dir.join("game_state.json").is_file());
        assert!(dir.join("input_history.json").is_file());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn game_state_json_includes_world_features() {
        let mut game = set_up_game_with_player();
        game.set_up_simple_portal_map();
        game.place_piece(Piece::pawn(), game.player_square() + STEP_RIGHT);

        let json = game_state_json(&game, Some("test"));

        assert!(json.starts_with('{') && json.ends_with('}'));
        assert!(json.contains("\"map\": \"test\""));
        assert!(json.contains("\"turn_count\": 0"));
        assert!(json.contains("\"player\": {"));
        assert!(json.contains("\"pieces\": ["));
        assert!(json.contains("\"portals\": ["));
        assert!(json.contains("\"type\": \"OmniDirectionalPawn\""));
    }

    #[test]
    fn screen_text_has_one_line_per_terminal_row() {
        let mut game = set_up_game_with_player();
        game.draw_headless_now();

        let text = screen_text(&game);

        assert_eq!(
            text.lines().count(),
            game.graphics.screen.terminal_height as usize
        );
    }

    #[test]
    fn input_history_json_records_keys_and_mouse() {
        let history = vec![
            InputRecord {
                millis_from_start: 5,
                event: Event::Key(Key::Char('q')),
            },
            InputRecord {
                millis_from_start: 9,
                event: Event::Mouse(MouseEvent::Press(MouseButton::Left, 3, 4)),
            },
        ];

        let json = input_history_json(&history);

        assert!(json.contains("\"t_ms\": 5"));
        assert!(json.contains("\"type\": \"char\""));
        assert!(json.contains("\"value\": \"q\""));
        assert!(json.contains("\"action\": \"press\""));
        assert!(json.contains("\"x\": 3"));
    }

    #[test]
    fn snapshot_round_trips_through_serialize_and_load() {
        let mut game = set_up_game_with_player();
        game.set_up_simple_portal_map();
        let base = game.player_square();
        game.place_piece(Piece::pawn(), base + STEP_RIGHT);
        game.place_piece(Piece::arrow(STEP_UP.into()), base + STEP_LEFT);
        game.place_block(base + STEP_DOWN);
        game.fill_column(base + STEP_UP * 2, 3);
        game.fill_column_with_material(
            base + STEP_UP * 3,
            2,
            VoxelMaterial::Tint(RGB8::new(200, 80, 40)),
        );
        game.place_voxel(WorldVoxel::new(base.x + 4, base.y, 5));
        game.place_upgrade(Upgrade::BlinkRange, base + STEP_DOWN * 2);
        game.place_conveyor_belt(base + STEP_DOWN * 3, STEP_RIGHT);
        game.place_conveyor_belt_with_speed(base + STEP_DOWN * 6, STEP_LEFT, 3.0);
        game.place_floor_push_arrow(base + STEP_DOWN * 4, STEP_LEFT);
        game.place_widget(Widget::new(3), base + STEP_DOWN * 5);
        game.place_linear_death_cube(base.to_f32() + vec2(0.5, 0.5), vec2(1.0, 0.0));
        game.death_cubes.last_mut().unwrap().set_altitude(2);
        game.place_floating_hunter_drone(
            base.to_f32() + vec2(1.5, 1.5),
            vec2(0.0, 1.0),
            Angle::radians(0.5),
        );
        game.floating_hunter_drones
            .last_mut()
            .unwrap()
            .set_altitude(3);
        game.incubating_pawns.insert(
            base + STEP_RIGHT * 2,
            IncubatingPawn {
                age_in_turns: 4,
                faction: Faction::RedPawn,
            },
        );
        // Zero the clock so the two snapshots have nothing to drift on.
        game.world_time = game.world_start_time;

        let json = game_state_json(&game, Some("test"));
        let data: SnapshotData = serde_json::from_str(&json).expect("parse snapshot");
        let loaded = Game::from_snapshot(data, game.graphics().start_time());

        assert_eq!(game_state_json(&loaded, Some("test")), json);
    }

    #[test]
    fn snapshot_round_trips_the_draw_clock() {
        // The starfield/animations read the draw clock (`graphics.current_time`
        // - start), which differs from `world_time`. It must round-trip so a
        // re-render is byte-identical.
        let mut game = set_up_game_with_player();
        game.draw_headless_at_duration_from_start(Duration::from_secs_f32(1.5));
        let json = game_state_json(&game, Some("test"));
        let data: SnapshotData = serde_json::from_str(&json).expect("parse snapshot");
        assert_eq!(data.logical_time_seconds, Some(1.5));

        let loaded = Game::from_snapshot(data, game.graphics().start_time());
        assert_eq!(
            loaded.graphics().current_time(),
            game.graphics().current_time(),
            "the draw clock must survive the round-trip"
        );
    }

    #[test]
    fn snapshot_round_trips_hud_enabled() {
        let mut game = set_up_game_with_player();
        game.set_hud_enabled(true);
        game.world_time = game.world_start_time;
        let json = game_state_json(&game, Some("test"));
        assert!(json.contains("\"hud_enabled\": true"));
        let data: SnapshotData = serde_json::from_str(&json).expect("parse snapshot");
        let loaded = Game::from_snapshot(data, game.graphics().start_time());
        assert!(loaded.hud_enabled());
        assert_eq!(game_state_json(&loaded, Some("test")), json);
    }

    #[test]
    fn snapshot_round_trips_sight_radius() {
        // Maps can override the sight radius (e.g. `cubes`: 24). It must
        // survive a snapshot so a headless render matches the capture instead
        // of falling back to `PLAYER_SIGHT_RADIUS`.
        let mut game = set_up_game_with_player();
        game.set_player_sight_radius(24);
        game.world_time = game.world_start_time;

        let json = game_state_json(&game, Some("test"));
        let data: SnapshotData = serde_json::from_str(&json).expect("parse snapshot");
        let loaded = Game::from_snapshot(data, game.graphics().start_time());

        assert_eq!(loaded.player_sight_radius, 24);
        assert_eq!(game_state_json(&loaded, Some("test")), json);
    }

    #[test]
    fn legacy_blocks_only_snapshot_loads_as_one_voxel_stacks() {
        let mut game = set_up_game_with_player();
        let base = game.player_square();
        game.place_block(base + STEP_RIGHT);
        game.fill_column(base + STEP_UP, 3);
        game.world_time = game.world_start_time;

        let json = game_state_json(&game, Some("test"));
        let mut value: serde_json::Value = serde_json::from_str(&json).expect("parse");
        // Rewrite to the pre-voxel format: every solid-at-0 square is a legacy
        // "block"; heights above the block layer are lost.
        let blocks: Vec<serde_json::Value> = game
            .block_squares()
            .into_iter()
            .map(|square| serde_json::json!([square.x, square.y]))
            .collect();
        let object = value.as_object_mut().unwrap();
        object.remove("voxels");
        object.insert("blocks".to_string(), serde_json::Value::Array(blocks));

        let data: SnapshotData = serde_json::from_value(value).expect("parse legacy");
        let loaded = Game::from_snapshot(data, game.graphics().start_time());

        assert!(loaded.is_block_at(base + STEP_RIGHT));
        assert!(loaded.is_block_at(base + STEP_UP));
        assert_eq!(loaded.surface_at(base + STEP_UP), Some(1), "legacy blocks are one tall");
        assert_eq!(loaded.surface_at(base), Some(crate::game::FLOOR_TOP), "floor layer is intact");
    }

    #[test]
    fn snapshot_round_trips_a_void_floor() {
        let mut game = set_up_game_with_player();
        game.terrain.clear_floor();
        game.fill_column(point2(5, 5), 3);
        game.place_player(point2(5, 5));
        game.world_time = game.world_start_time;

        let json = game_state_json(&game, Some("test"));
        assert!(
            json.contains("\"floor_cells\""),
            "a non-default floor must be recorded"
        );
        let data: SnapshotData = serde_json::from_str(&json).expect("parse snapshot");
        let loaded = Game::from_snapshot(data, game.graphics().start_time());

        assert_eq!(game_state_json(&loaded, Some("test")), json);
        assert_eq!(loaded.surface_at(point2(5, 5)), Some(3));
        assert_eq!(loaded.surface_at(point2(0, 1)), None, "void stayed void");
    }

    #[test]
    fn snapshot_round_trips_ramps_and_the_lower_ramp_level() {
        let mut game = Game::new(20, 10, LogicalTime::ZERO);
        game.terrain.clear_floor();
        game.fill_column(point2(5, 5), 2);
        game.place_ramp(point2(5, 5), 1);
        game.fill_column(point2(4, 5), 1);
        game.fill_column(point2(6, 5), 2);
        game.place_player(point2(6, 5));
        game.try_slide_player(STEP_LEFT).expect("step down onto ramp");
        assert_eq!(game.player_square(), point2(5, 5));
        assert_eq!(game.player_altitude(), 1, "ramp floor is its lower level");
        game.world_time = game.world_start_time;

        let json = game_state_json(&game, Some("test"));
        assert!(json.contains("\"ramps\""), "ramp tiles must be recorded");
        assert!(
            !json.contains("\"ramp_altitude\""),
            "ramp altitude is derived from the tile, not player state"
        );
        let data: SnapshotData = serde_json::from_str(&json).expect("parse snapshot");
        let loaded = Game::from_snapshot(data, game.graphics().start_time());

        assert_eq!(game_state_json(&loaded, Some("test")), json);
        assert_eq!(loaded.ramp_at(point2(5, 5)), Some(1));
        assert_eq!(loaded.player_altitude(), 1);
    }

    #[test]
    fn flat_recipe_map_is_the_default_floor() {
        // A recipe that keeps the default full-board floor must leave the slab
        // equal to its board, so a snapshot of a bare map omits the (redundant)
        // `floor_cells` override. Regression for issues 0001/0002, where a wide
        // terminal left a larger slab.
        let mut game = Game::new(400, 120, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, Some("portals-and-death-cubes-demo"));

        let json = game_state_json(&game, Some("portals-and-death-cubes-demo"));
        assert!(
            !json.contains("\"floor_cells\""),
            "a full-board floor is the default and must not be serialized"
        );
    }

    #[test]
    fn loaded_snapshot_reproduces_rendered_screen() {
        let mut game = set_up_game_with_player();
        game.set_up_simple_portal_map();
        game.place_piece(Piece::pawn(), game.player_square() + STEP_RIGHT);
        game.world_time = game.world_start_time;

        let start_time = game.graphics().start_time();
        game.draw_headless_at_duration_from_start(std::time::Duration::ZERO);
        let before = screen_text(&game);
        let json = game_state_json(&game, Some("test"));

        let data: SnapshotData = serde_json::from_str(&json).expect("parse snapshot");
        let mut loaded = Game::from_snapshot(data, start_time);
        loaded.draw_headless_at_duration_from_start(std::time::Duration::ZERO);

        assert_eq!(screen_text(&loaded), before);
    }

    #[test]
    fn stacked_portal_seam_has_no_out_of_sight_partial() {
        // Reproduces snapshots/solved/black-diagonal-portal-seam: standing on a portal in
        // a stacked pair used to render a diagonal of OUT_OF_SIGHT black
        // partials along the 45-degree seam between their openings.
        let mut game = crate::utils_for_tests::set_up_nxm_game(44, 63);
        game.place_player(point2(37, 23));
        for row in [22, 23] {
            game.place_single_sided_one_way_portal(
                SquareWithOrthogonalDir::from_square_and_worldstep(
                    point2(37, row),
                    STEP_RIGHT,
                ),
                SquareWithOrthogonalDir::from_square_and_worldstep(
                    point2(33, row),
                    STEP_RIGHT,
                ),
            );
        }
        game.draw_headless_now();

        let screen = &game.graphics.screen;
        let player = game.player_square();
        for k in 1..=5 {
            let world = player + WorldStep::new(k, -k);
            let cell = screen.world_square_to_left_screen_buffer_character_square(world);
            let bg = screen.screen_buffer[cell.x as usize][cell.y as usize].bg_color;
            assert!(
                !(bg.r > 0 && bg.g == 0 && bg.b == 0),
                "OUT_OF_SIGHT-tinted partial at rel({k},-{k}) buffer ({},{})",
                cell.x,
                cell.y
            );
        }
    }

    #[test]
    fn stars_are_drawn_through_a_portal_over_off_board_void() {
        // Issue 0004: looking north through a portal at the board's north edge,
        // the void beyond should show stars. The starfield used to decide
        // board-vs-void from the portal-unaware `screen -> world` projection, so
        // cells whose *apparent* square is on-board but whose *resolved* square
        // is off-board (reached through the portal) were culled.
        let mut game = crate::utils_for_tests::set_up_nxm_game(24, 40);
        game.seed_floor_for_extent(GridExtent::new(20, 12));
        game.place_player(point2(10, 6));
        game.place_double_sided_two_way_portal(
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(10, 2), STEP_DOWN),
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(9, 4), STEP_DOWN),
        );
        game.draw_headless_now();

        let fov = game.player_field_of_view();
        let root = fov.root_square();
        let extent = game.grid_extent();
        let in_extent = |square: WorldSquare| {
            square.x >= 0
                && square.x < extent.width as i32
                && square.y >= 0
                && square.y < extent.height as i32
        };
        let screen = &game.graphics.screen;

        let mut portal_void_stars = 0;
        for square in screen.all_screen_squares() {
            let naive = screen.screen_buffer_square_to_world_square(square);
            let relative = naive - root;
            if !fov.can_see_relative_square(relative) {
                continue;
            }
            let Some(seen) = fov.resolved_absolute_square(relative) else {
                continue;
            };
            if !in_extent(naive) || in_extent(seen) {
                continue;
            }
            let glyphs = screen.get_glyphs_at_screen_square(square);
            if glyphs
                .iter()
                .any(|glyph| matches!(glyph.character, '·' | '.' | '+' | '*' | '✦'))
            {
                portal_void_stars += 1;
            }
        }

        assert!(
            portal_void_stars > 0,
            "no stars rendered in cells that are off-board only through the portal"
        );
    }
}

/// Headless snapshot tooling, enabled with the `debug-tools` feature (see
/// `crates/game/src/bin/snapshot_tool.rs`). Lives in a descendant module of
/// `snapshot`, so it can reach the private DTO/loader without widening the
/// crate's normal public surface.
#[cfg(feature = "debug-tools")]
pub mod debug {
    use std::io::Write;
    use std::path::{Path, PathBuf};
    use crate::LogicalTime;

    use regex::Regex;
    use rgb::RGB8;
    use terminal_rendering::glyph::Glyph;
    use terminal_rendering::ScreenBufferCharacterSquare;
    use utility::coordinate_frame_conversions::{WorldSquare, WorldStep};

    use crate::fov_stuff::FieldOfViewResult;

    use super::{
        game_state_json, snapshots_dir, load_snapshot_game, screen_text, snapshot_dir, Game,
        SnapshotData,
    };

    /// Render-pass toggles for [`render_snapshot_headless_with`]. All on by
    /// default, so the default render is unchanged.
    #[derive(Debug, Clone, Copy)]
    pub struct RenderToggles {
        pub terrain_forward_pass: bool,
        pub top_down_view: bool,
        pub fov_shadows: bool,
        pub terrain_tops: bool,
        pub terrain_walls: bool,
        pub supplemental_walls: bool,
        pub portal_void_background: bool,
        pub starfield: bool,
        pub tint_portals: bool,
        pub render_portals_with_line_of_sight: bool,
    }

    impl Default for RenderToggles {
        fn default() -> Self {
            Self {
                terrain_forward_pass: true,
                top_down_view: false,
                fov_shadows: true,
                terrain_tops: true,
                terrain_walls: true,
                supplemental_walls: true,
                portal_void_background: true,
                starfield: true,
                tint_portals: true,
                render_portals_with_line_of_sight: true,
            }
        }
    }

    fn apply_render_toggles(game: &mut Game, toggles: &RenderToggles) {
        let graphics = game.borrow_graphics_mut();
        graphics.terrain_forward_pass = toggles.terrain_forward_pass;
        graphics.top_down_view = toggles.top_down_view;
        graphics.terrain_tops = toggles.terrain_tops;
        graphics.terrain_walls = toggles.terrain_walls;
        graphics.supplemental_walls = toggles.supplemental_walls;
        graphics.portal_void_background = toggles.portal_void_background;
        graphics.starfield_enabled = toggles.starfield;
        graphics.tint_portals = toggles.tint_portals;
        graphics.render_portals_with_line_of_sight = toggles.render_portals_with_line_of_sight;
        game.set_fov_shadows_enabled(toggles.fov_shadows);
    }

    /// Bounds and filter for [`screen_explain`]. `region` is inclusive
    /// screen-square bounds `(x0, y0, x1, y1)`; `None` means the full terminal.
    #[derive(Debug, Clone, Copy, Default)]
    pub struct ScreenExplainOptions {
        pub region: Option<(usize, usize, usize, usize)>,
        pub only_visible: bool,
    }

    /// Render `dir/game_state.json` headless at the captured world time and
    /// return the ANSI grid. Rendering at the captured elapsed time is what
    /// makes time-dependent visuals (e.g. death-cube technicolor) reproduce.
    pub fn render_snapshot_headless(dir: &Path) -> Result<String, String> {
        render_snapshot_headless_with(dir, &RenderToggles::default())
    }

    /// Headless render with individual passes toggled off, so a suspected pass
    /// can be isolated (`snapshot_tool render --no-terrain-pass`).
    pub fn render_snapshot_headless_with(
        dir: &Path,
        toggles: &RenderToggles,
    ) -> Result<String, String> {
        let game = render_snapshot_game(dir, toggles)?;
        Ok(screen_text(&game))
    }

    /// The same headless render, but the screen buffer itself (`[x][y]`, one
    /// `Glyph` per character column) instead of the ANSI encoding. The review
    /// TUI draws the `after` pane from this, avoiding a round-trip.
    pub fn render_snapshot_headless_buffer(dir: &Path) -> Result<Vec<Vec<Glyph>>, String> {
        let game = render_snapshot_game(dir, &RenderToggles::default())?;
        Ok(game.graphics().screen.screen_buffer.clone())
    }

    /// Load `dir/game_state.json`, apply pass toggles, and re-render headless at
    /// the captured draw time. Shared by the text and buffer render paths.
    fn render_snapshot_game(dir: &Path, toggles: &RenderToggles) -> Result<Game, String> {
        let path = dir.join("game_state.json");
        let contents = std::fs::read_to_string(&path)
            .map_err(|error| format!("Could not read {}: {error}", path.display()))?;
        let data: SnapshotData = serde_json::from_str(&contents)
            .map_err(|error| format!("Could not parse {}: {error}", path.display()))?;
        let elapsed = data.draw_elapsed();
        let mut game = Game::from_snapshot(data, LogicalTime::ZERO);
        apply_render_toggles(&mut game, toggles);
        game.draw_headless_at_duration_from_start(elapsed);
        Ok(game)
    }

    /// The repo-root `snapshot/` directory.
    pub fn default_snapshot_dir() -> PathBuf {
        snapshot_dir()
    }

    /// Re-serialize a loaded game's persistent state (for round-trip checks).
    pub fn game_state_json_of(game: &Game, map_name: Option<&str>) -> String {
        game_state_json(game, map_name)
    }

    /// Load a snapshot directory into a live `Game` (resumes realtime effects).
    pub fn load_snapshot_dir(dir: &Path) -> Result<Game, String> {
        load_snapshot_game(dir)
    }

    /// A colorless per-column top-altitude view of a loaded snapshot: `.` for
    /// bare board/void and a digit for a built-up column (mod 10), rows printed
    /// north-to-south. Complements the rendered view when asking "did the
    /// terrain load right?".
    pub fn height_view(dir: &Path) -> Result<String, String> {
        let game = load_snapshot_game(dir)?;
        let board = game.grid_extent();
        let mut out = String::from(
            "VoxelGrid top altitude per column: '.' = bare board/void, digit = height\n",
        );
        for y in (0..board.height as i32).rev() {
            for x in 0..board.width as i32 {
                let glyph = match game.surface_at(WorldSquare::new(x, y)) {
                    Some(h) if h > 0 => char::from_digit((h as u32) % 10, 10).unwrap_or('#'),
                    _ => '.',
                };
                out.push(glyph);
                out.push(' ');
            }
            out.push('\n');
        }
        Ok(out)
    }

    /// Portal-recursion trace for the loaded snapshot's player (roadmap W.C).
    pub fn fov_trace_report(dir: &Path) -> Result<String, String> {
        let game = load_snapshot_game(dir)?;
        let (_fov, trace) = game.player_field_of_view_traced();
        Ok(trace.to_tree_string())
    }

    /// The same trace as JSON.
    pub fn fov_trace_json(dir: &Path) -> Result<String, String> {
        let game = load_snapshot_game(dir)?;
        let (_fov, trace) = game.player_field_of_view_traced();
        Ok(trace.to_json())
    }

    /// Explain a screen-buffer cell of a loaded snapshot (roadmap W.B).
    pub fn explain_cell(dir: &Path, x: usize, y: usize) -> Result<String, String> {
        let path = dir.join("game_state.json");
        let contents = std::fs::read_to_string(&path)
            .map_err(|error| format!("Could not read {}: {error}", path.display()))?;
        let data: SnapshotData = serde_json::from_str(&contents)
            .map_err(|error| format!("Could not parse {}: {error}", path.display()))?;
        let elapsed = data.draw_elapsed();
        let mut game = Game::from_snapshot(data, LogicalTime::ZERO);
        game.draw_headless_at_duration_from_start(elapsed);
        Ok(game.explain_screen_cell(x, y))
    }

    /// Dump every screen square's FOV resolution on one line, so a rendered
    /// artifact can be correlated with the model in a single pass instead of
    /// one `explain` call per cell. Columns (tab-separated):
    /// `sx sy world(x,y) rel(x,y) char=.. fg=(..) bg=(..) vis=N then one
    /// `d{depth} abs(x,y) rot=.. abs_vis=.. rel_vis=.. db=..` per visibility.
    pub fn screen_explain(
        dir: &Path,
        options: &ScreenExplainOptions,
    ) -> Result<String, String> {
        let path = dir.join("game_state.json");
        let contents = std::fs::read_to_string(&path)
            .map_err(|error| format!("Could not read {}: {error}", path.display()))?;
        let data: SnapshotData = serde_json::from_str(&contents)
            .map_err(|error| format!("Could not parse {}: {error}", path.display()))?;
        let elapsed = data.draw_elapsed();
        let mut game = Game::from_snapshot(data, LogicalTime::ZERO);
        game.draw_headless_at_duration_from_start(elapsed);

        let (fov, _trace) = game.player_field_of_view_traced();
        let width = game.graphics().screen.terminal_width as usize;
        let height = game.graphics().screen.terminal_height as usize;
        let (x0, y0, x1, y1) = options.region.unwrap_or((
            0,
            0,
            width.saturating_sub(1) / 2,
            height.saturating_sub(1),
        ));

        let mut out = String::from(
            "# sx\tsy\tworld\trel\tchar\tfg\tbg\tvis\tvisibilities\n",
        );
        for square_x in x0..=x1 {
            for y in y0..=y1 {
                let Some(explained) = game.screen_cell_explanation(&fov, square_x, y) else {
                    continue;
                };
                if options.only_visible && explained.visibilities.is_empty() {
                    continue;
                }
                out.push_str(&format!(
                    "{sx}\t{y}\tworld({wx},{wy})\trel({rx},{ry})\tchar={ch:?}\tfg=({fr},{fg},{fb})\tbg=({br},{bg},{bb})\tvis={n}\t{vis}\n",
                    sx = explained.square_x,
                    wx = explained.world_square.x,
                    wy = explained.world_square.y,
                    rx = explained.relative_square.x,
                    ry = explained.relative_square.y,
                    ch = explained.character,
                    fr = explained.fg.r,
                    fg = explained.fg.g,
                    fb = explained.fg.b,
                    br = explained.bg.r,
                    bg = explained.bg.g,
                    bb = explained.bg.b,
                    n = explained.visibilities.len(),
                    vis = explained
                        .visibilities
                        .iter()
                        .map(|v| format!(
                            "d{} abs({},{}) rot={} abs_vis={:?} rel_vis={:?} db={}",
                            v.depth,
                            v.absolute_square.x,
                            v.absolute_square.y,
                            v.rotation_quarter_turns,
                            v.abs_vis,
                            v.rel_vis,
                            v.drawable_kind,
                        ))
                        .collect::<Vec<_>>()
                        .join("; "),
                ));
            }
        }
        Ok(out)
    }

    /// For each relative cell the FOV resolves to more than one visibility,
    /// report whether the topmost (deepest, what the renderer draws) is an exact
    /// complement of the union of the shallower ones. A complementary pair means
    /// the cell is fully covered by the views together (the model is right and
    /// only compositing is wrong); a non-complementary pair means two views both
    /// claim part of the cell (the model over-covers). Used to localize the
    /// `cubes` portal cluster (issues 0020/0022/0024/0025/0026).
    pub fn fov_visibility_pairs_report(dir: &Path) -> Result<String, String> {
        let game = load_snapshot_game(dir)?;
        let (fov, _trace) = game.player_field_of_view_traced();
        let [lower, upper] = fov.relative_limits_lower_left_and_upper_right();
        let mut total = 0usize;
        let mut complementary = 0usize;
        let mut not_complementary = Vec::new();
        for x in lower[0]..=upper[0] {
            for y in lower[1]..=upper[1] {
                let relative_square = WorldStep::new(x, y);
                let visibilities = fov.visibilities_of_relative_square(relative_square);
                if visibilities.len() < 2 {
                    continue;
                }
                total += 1;
                let sorted = FieldOfViewResult::sorted_by_draw_order(visibilities);
                let topmost = sorted.last().unwrap();
                let top_vis = topmost.square_visibility_in_relative_frame();
                let shallower: Vec<_> = sorted[..sorted.len() - 1]
                    .iter()
                    .map(|v| v.square_visibility_in_relative_frame())
                    .collect();
                let is_complementary = shallower
                    .iter()
                    .all(|shallow| top_vis.is_about_complementary_to(*shallow));
                if is_complementary {
                    complementary += 1;
                } else {
                    not_complementary.push(format!(
                        "  rel({x},{y}) depths={:?} rel_vis={:?}",
                        sorted.iter().map(|v| v.portal_depth()).collect::<Vec<_>>(),
                        sorted
                            .iter()
                            .map(|v| v.square_visibility_in_relative_frame().as_string())
                            .collect::<Vec<_>>(),
                    ));
                }
            }
        }
        let mut out = format!(
            "{total} relative cells with >=2 visibilities: {complementary} complementary, {} not\n",
            not_complementary.len()
        );
        for line in &not_complementary {
            out.push_str(line);
            out.push('\n');
        }
        Ok(out)
    }

    /// FOV self-consistency violations for the loaded snapshot's player
    /// (roadmap W.D). Empty output means no violations.
    pub fn fov_invariants_report(dir: &Path) -> Result<String, String> {
        let game = load_snapshot_game(dir)?;
        let violations = game.fov_invariant_violations();
        if violations.is_empty() {
            return Ok("no FOV visibility-consistency violations\n".to_string());
        }
        let mut out = format!("{} FOV visibility-consistency violations:\n", violations.len());
        for violation in &violations {
            out.push_str(&format!("  {violation}\n"));
        }
        Ok(out)
    }

    /// Render `dir/game_state.json`'s value headless at the captured world time.
    fn render_value_at_captured_time(value: &serde_json::Value) -> Result<Game, String> {
        let data: SnapshotData = serde_json::from_value(value.clone())
            .map_err(|error| format!("invalid snapshot value: {error}"))?;
        let elapsed = data.draw_elapsed();
        let mut game = Game::from_snapshot(data, LogicalTime::ZERO);
        game.draw_headless_at_duration_from_start(elapsed);
        Ok(game)
    }

    /// Render `dir` with the player optionally moved and/or the view rotated,
    /// writing nothing. Lets a capture be inspected one step from where it was
    /// filed (e.g. issue 0013, "steps left through this portal") without a live
    /// session. Draws at the captured logical time so the frame is comparable
    /// to `screen.txt`.
    pub fn render_at(
        dir: &Path,
        player: Option<(i32, i32)>,
        rotate: Option<i32>,
    ) -> Result<String, String> {
        let mut game = load_snapshot_game(dir)?;
        if let Some((x, y)) = player {
            game.move_player_to(WorldSquare::new(x, y));
        }
        if let Some(quarter_turns) = rotate {
            game.rotate_view(quarter_turns);
        }
        let elapsed = game
            .graphics()
            .current_time()
            .saturating_duration_since(game.graphics().start_time());
        game.draw_headless_at_duration_from_start(elapsed);
        Ok(screen_text(&game))
    }

    /// For each differing cell between `dir`'s render and `ref` (default
    /// `dir/screen.txt`), print the old/new glyphs and how the *new* render
    /// resolved that cell. Makes reviewing a re-bless mechanical: each changed
    /// cell can be checked against the invariant the fix promises rather than
    /// by eye. (The old render's own resolution is not recoverable, only its
    /// glyphs.)
    pub fn explain_diff(
        dir: &Path,
        ref_path: &Path,
        max_cells: usize,
    ) -> Result<String, String> {
        let path = dir.join("game_state.json");
        let contents = std::fs::read_to_string(&path)
            .map_err(|error| format!("Could not read {}: {error}", path.display()))?;
        let data: SnapshotData = serde_json::from_str(&contents)
            .map_err(|error| format!("Could not parse {}: {error}", path.display()))?;
        let elapsed = data.draw_elapsed();
        let mut game = Game::from_snapshot(data, LogicalTime::ZERO);
        game.draw_headless_at_duration_from_start(elapsed);

        let expected = parse_screen_text_file(ref_path)?;
        let actual = parse_screen_text(&screen_text(&game))?;
        let diffs = diff_cells(&expected, &actual);

        let mut out = format!(
            "{} differing cells in {} (showing {}):\n",
            diffs.len(),
            ref_path.display(),
            diffs.len().min(max_cells)
        );
        for diff in diffs.iter().take(max_cells) {
            out.push_str(&format!(
                "({}, {}) exp: {}\n          got: {}\n",
                diff.row,
                diff.col,
                show_cell(&diff.expected),
                show_cell(&diff.actual),
            ));
            // `explain_screen_cell` doubles X internally.
            out.push_str(&game.explain_screen_cell(diff.col / 2, diff.row));
            out.push('\n');
        }
        Ok(out)
    }

    #[derive(Clone, Debug, PartialEq, Eq)]
    pub struct GoldenRegion {
        /// Stable 1-based display/reference number; deleting one region never
        /// renumbers the others.
        pub number: u32,
        /// Inclusive screen-buffer square bounds `[x0, y0, x1, y1]`.
        pub bounds: [i32; 4],
        /// `"good"` or `"bad"` on disk; legacy `"ignore"` loads as `"bad"`.
        pub status: String,
        /// Legacy metadata retained read-compatible/ignored in the review UI.
        pub note: Option<String>,
        pub linked_snapshot: Option<String>,
        pub reason: Option<String>,
    }

    impl GoldenRegion {
        pub fn json(&self) -> serde_json::Value {
            serde_json::json!({
                "number": self.number,
                "bounds": self.bounds,
                "status": self.status,
                "note": self.note,
                "linked_snapshot": self.linked_snapshot,
                "reason": self.reason,
            })
        }

        pub fn from_json(value: &serde_json::Value) -> Option<Self> {
            let b = value.get("bounds")?.as_array()?;
            if b.len() != 4 {
                return None;
            }
            let bounds = [
                b[0].as_i64()? as i32,
                b[1].as_i64()? as i32,
                b[2].as_i64()? as i32,
                b[3].as_i64()? as i32,
            ];
            let raw_status = value.get("status")?.as_str()?;
            // Legacy `ignore` regions load as bad (tolerated) regions; good and
            // bad share one numbered model.
            let status = if raw_status == "ignore" { "bad" } else { raw_status }.to_string();
            Some(GoldenRegion {
                number: value
                    .get("number")
                    .and_then(|v| v.as_u64())
                    .map(|n| n as u32)
                    .unwrap_or(0),
                bounds,
                status,
                note: value.get("note").and_then(|v| v.as_str()).map(str::to_owned),
                linked_snapshot: value
                    .get("linked_snapshot")
                    .or_else(|| value.get("linked_snapshot"))
                    .and_then(|v| v.as_str())
                    .map(str::to_owned),
                reason: value.get("reason").and_then(|v| v.as_str()).map(str::to_owned),
            })
        }

        fn contains_screen_square(&self, x: i32, y: i32) -> bool {
            x >= self.bounds[0]
                && x <= self.bounds[2]
                && y >= self.bounds[1]
                && y <= self.bounds[3]
        }
    }

    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    pub enum DiffClass {
        Gated,
        KnownBad,
        Ignored,
    }

    #[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
    pub struct DiffBreakdown {
        pub gated: usize,
        pub known_bad: usize,
        pub ignored: usize,
    }

    impl DiffBreakdown {
        pub fn total(&self) -> usize {
            self.gated + self.known_bad + self.ignored
        }
    }

    impl GoldenRegion {
        pub fn contains_screen_square_pub(&self, x: i32, y: i32) -> bool {
            self.contains_screen_square(x, y)
        }
    }

    pub fn validate_golden_regions(regions: &[GoldenRegion]) -> Result<(), String> {
        for (index, region) in regions.iter().enumerate() {
            if !matches!(region.status.as_str(), "bad" | "good") {
                return Err(format!(
                    "region #{} has invalid status {:?} (expected bad or good)",
                    index + 1,
                    region.status
                ));
            }
            if region.number == 0 {
                return Err(format!(
                    "region #{} must have a positive stable number",
                    index + 1
                ));
            }
            let [x0, y0, x1, y1] = region.bounds;
            if x0 < 0 || y0 < 0 {
                return Err(format!(
                    "region #{} has negative bounds [{x0}, {y0}, {x1}, {y1}]",
                    index + 1
                ));
            }
            if x0 > x1 || y0 > y1 {
                return Err(format!(
                    "region #{} has unordered bounds [{x0}, {y0}, {x1}, {y1}]",
                    index + 1
                ));
            }
        }
        Ok(())
    }

    /// How a difference at screen square `(x, y)` is classified by the latest
    /// approved regions. Good masks bad back to gated.
    pub fn classify_screen_square(
        regions: &[GoldenRegion],
        x: i32,
        y: i32,
    ) -> DiffClass {
        // Default plane is golden/gated. Good regions sit above bad regions and
        // mask them back to gated; bad regions (legacy ignore normalised to bad
        // on load) tolerate differences as known-bad.
        let containing: Vec<&GoldenRegion> = regions
            .iter()
            .filter(|region| region.contains_screen_square(x, y))
            .collect();
        if containing.iter().any(|region| region.status == "good") {
            return DiffClass::Gated;
        }
        if containing
            .iter()
            .any(|region| region.status == "bad" || region.status == "ignore")
        {
            return DiffClass::KnownBad;
        }
        DiffClass::Gated
    }

    pub fn diff_breakdown(regions: &[GoldenRegion], diffs: &[CellDiff]) -> DiffBreakdown {
        let mut breakdown = DiffBreakdown::default();
        for diff in diffs {
            match classify_screen_square(regions, (diff.col / 2) as i32, diff.row as i32) {
                DiffClass::Ignored => breakdown.ignored += 1,
                DiffClass::KnownBad => breakdown.known_bad += 1,
                DiffClass::Gated => breakdown.gated += 1,
            }
        }
        breakdown
    }

    pub fn approval_regions(entry: &serde_json::Value) -> Vec<GoldenRegion> {
        entry
            .get("regions")
            .and_then(|v| v.as_array())
            .map(|items| {
                items
                    .iter()
                    .enumerate()
                    .filter_map(|(index, item)| {
                        GoldenRegion::from_json(item).map(|mut region| {
                            if region.number == 0 {
                                // Legacy manifests had no explicit numbering for
                                // some regions: fall back above existing numbers.
                                region.number = (index + 1) as u32;
                            }
                            region
                        })
                    })
                    .collect()
            })
            .unwrap_or_default()
    }

    /// Latest approval entry and the highest region number ever recorded in
    /// the fixture's approval history, read from one manifest parse.
    pub fn approval_history_summary(dir: &Path) -> (Option<serde_json::Value>, u32) {
        let entries = approval_entries(dir);
        let latest = entries.last().cloned();
        let max_number = entries
            .iter()
            .flat_map(|entry| approval_regions(entry).into_iter().map(|r| r.number))
            .max()
            .unwrap_or(0);
        (latest, max_number)
    }

    /// Highest region number ever recorded in the fixture's approval history,
    /// so new regions never reuse an old number after deletion.
    pub fn max_region_number(dir: &Path) -> u32 {
        approval_history_summary(dir).1
    }

    /// The two-sided fixture check: for every solved capture with a
    /// `screen.pre-fix.txt`, the headless render must match the blessed
    /// `screen.txt` **and** differ from `screen.pre-fix.txt`. If a human
    /// approval exists, the approved copy is the reference and `bad`/`ignore`
    /// regions carve out known exceptions. The second half is
    /// what makes a regression test non-vacuous — a fixture that renders the
    /// same before and after proves nothing. With no `dirs`, walks
    /// `snapshots/solved/*/snapshot`.
    pub fn verify_issues(dirs: &[PathBuf]) -> Result<String, String> {
        let targets: Vec<PathBuf> = if dirs.is_empty() {
            default_issue_snapshot_dirs()?
        } else {
            dirs.to_vec()
        };
        let mut out = String::new();
        let mut checked = 0usize;
        let mut failures = 0usize;
        for dir in &targets {
            let pre_fix_path = dir.join("screen.pre-fix.txt");
            if !pre_fix_path.exists() {
                continue;
            }
            let fixed_path = dir.join("screen.txt");
            if !fixed_path.exists() {
                out.push_str(&format!("SKIP {} (no screen.txt)\n", dir.display()));
                continue;
            }
            let rendered = parse_screen_text(&render_snapshot_headless(dir)?)?;
            let latest = latest_approval(dir);
            let (reference_path, regions, approved) = match latest.as_ref() {
                Some(entry) => {
                    let copy = entry.get("saved_copy").and_then(|v| v.as_str()).unwrap_or("");
                    let path = if copy.is_empty() { fixed_path.clone() } else { dir.join(copy) };
                    (path, approval_regions(entry), true)
                }
                None => (fixed_path.clone(), Vec::new(), false),
            };
            let fixed = parse_screen_text_file(&reference_path)?;
            let pre_fix = parse_screen_text_file(&pre_fix_path)?;
            checked += 1;
            let diffs = diff_cells(&fixed, &rendered);
            let mut gated_diffs = Vec::new();
            let mut bad_diffs = 0usize;
            let mut ignored_diffs = 0usize;
            for diff in &diffs {
                match classify_screen_square(&regions, (diff.col / 2) as i32, diff.row as i32) {
                    DiffClass::Ignored => ignored_diffs += 1,
                    DiffClass::KnownBad => bad_diffs += 1,
                    DiffClass::Gated => gated_diffs.push(diff),
                }
            }
            // Legacy fixtures without approval still compare against screen.txt;
            // approved fixtures fail only on cells outside bad/ignore regions.
            let matches_fixed = gated_diffs.is_empty();
            let differs_from_pre_fix = rendered != pre_fix;
            if matches_fixed && differs_from_pre_fix {
                out.push_str(&format!(
                    "OK {} ({} cells differ from pre-fix{}{}{})\n",
                    dir.display(),
                    diff_cells(&pre_fix, &rendered).len(),
                    if approved { "; approved reference" } else { "" },
                    if bad_diffs > 0 { format!("; {bad_diffs} known-bad diff cells") } else { String::new() },
                    if ignored_diffs > 0 { format!("; {ignored_diffs} ignored diff cells") } else { String::new() },
                ));
            } else {
                failures += 1;
                if !matches_fixed {
                    out.push_str(&format!(
                        "FAIL {}: render != {} ({} gated cells differ)\n",
                        dir.display(),
                        reference_path.display(),
                        gated_diffs.len()
                    ));
                }
                if !differs_from_pre_fix {
                    out.push_str(&format!(
                        "FAIL {}: render == screen.pre-fix.txt (fixture is vacuous)\n",
                        dir.display()
                    ));
                }
            }
        }
        if failures > 0 {
            return Err(format!("{out}{failures} of {checked} fixtures failed"));
        }
        Ok(format!("{out}all {checked} fixtures OK\n"))
    }

    fn default_issue_snapshot_dirs() -> Result<Vec<PathBuf>, String> {
        all_snapshot_dirs_in(&snapshots_dir())
    }

    /// Step `dir` forward with `keys` (one input event per character) and return
    /// the render after each step, or just the final frame. Read-only.
    ///
    /// A snapshot is the state *after* the recorded inputs, so replaying the
    /// saved history would double-apply every move; stepping forward from the
    /// captured state is the reproducible way to watch a transition.
    pub fn simulate_keys(
        dir: &Path,
        keys: &[char],
        render_each: bool,
    ) -> Result<String, String> {
        let mut game = load_snapshot_game(dir)?;
        let mut input_map = crate::inputmap::InputMap::new(
            game.graphics().screen.terminal_width,
            game.graphics().screen.terminal_height,
        );
        let mut elapsed = game
            .graphics()
            .current_time()
            .saturating_duration_since(game.graphics().start_time());
        let mut out = String::new();
        for &key in keys {
            elapsed += std::time::Duration::from_millis(100);
            input_map.handle_event(
                &mut game,
                termion::event::Event::Key(termion::event::Key::Char(key)),
            );
            game.tick_game_logic();
            game.draw_headless_at_duration_from_start(elapsed);
            if render_each {
                out.push_str(&format!("--- after {key:?} ---\n"));
                out.push_str(&screen_text(&game));
            }
        }
        if !render_each {
            out.push_str(&screen_text(&game));
        }
        Ok(out)
    }

    /// The artifact to preserve while minimizing, anchored to the player so it
    /// survives a virtual-screen resize (the screen is player-centered). It
    /// records the captured rendered cell (both halves: characters + colors) and,
    /// when applicable, the FOV visibility that drew it.
    #[derive(Clone, Copy, Debug)]
    pub struct ArtifactAnchor {
        pub relative_square: WorldStep,
        pub visibility: Option<ArtifactVisibility>,
        pub expected: [Glyph; 2],
    }

    /// The FOV-path identity of a partially-visible artifact square.
    #[derive(Clone, Copy, Debug)]
    pub struct ArtifactVisibility {
        pub depth: u32,
        pub absolute_square: WorldSquare,
    }

    impl std::fmt::Display for ArtifactAnchor {
        fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            write!(
                f,
                "rel({},{})",
                self.relative_square.x, self.relative_square.y,
            )?;
            match self.visibility {
                Some(v) => write!(
                    f,
                    " depth {} abs({},{})",
                    v.depth, v.absolute_square.x, v.absolute_square.y
                ),
                None => write!(f, " appearance"),
            }
        }
    }

    /// Derive the anchor from a buffer square `(sx, sy)`: its player-relative
    /// offset, the captured rendered cell, and (if any) the partial FOV
    /// visibility that draws it.
    pub fn derive_artifact_anchor(
        game: &Game,
        sx: usize,
        sy: usize,
    ) -> Result<ArtifactAnchor, String> {
        let screen = &game.graphics.screen;
        let x = sx * 2;
        if x >= screen.terminal_width as usize || sy >= screen.terminal_height as usize {
            return Err(format!(
                "cell (square {sx}, row {sy}) is out of bounds (terminal {}x{})",
                screen.terminal_width, screen.terminal_height
            ));
        }
        let buffer_square = ScreenBufferCharacterSquare::new(x as i32, sy as i32);
        let world_square = screen.screen_buffer_character_square_to_world_square(buffer_square);
        let relative_square = world_square - game.player_square();
        anchor_for_relative_square(game, relative_square)
    }

    /// Capture the rendered cell at a player-relative square (must be in the FOV
    /// and on screen), with any partial FOV visibility that draws it.
    pub fn anchor_for_relative_square(
        game: &Game,
        relative_square: WorldStep,
    ) -> Result<ArtifactAnchor, String> {
        let (fov, _trace) = game.player_field_of_view_traced();
        if !fov.can_see_relative_square(relative_square) {
            return Err(format!(
                "relative square ({},{}) is outside the player FOV",
                relative_square.x, relative_square.y
            ));
        }
        let expected = rendered_cell_at_relative(game, relative_square).ok_or_else(|| {
            format!(
                "relative square ({},{}) is off screen",
                relative_square.x, relative_square.y
            )
        })?;
        let visibility = fov
            .visibilities_of_relative_square(relative_square)
            .into_iter()
            .find(|v| v.square_visibility_in_absolute_frame().is_partially_visible())
            .map(|v| ArtifactVisibility {
                depth: v.portal_depth(),
                absolute_square: v.absolute_square(),
            });
        Ok(ArtifactAnchor {
            relative_square,
            visibility,
            expected,
        })
    }

    /// The rendered cell at a player-relative square, if on screen.
    fn rendered_cell_at_relative(game: &Game, relative_square: WorldStep) -> Option<[Glyph; 2]> {
        let screen = &game.graphics.screen;
        let world = game.player_square() + relative_square;
        let cell = screen.world_square_to_left_screen_buffer_character_square(world);
        if cell.x < 0
            || cell.y < 0
            || cell.x + 1 >= screen.terminal_width as i32
            || cell.y >= screen.terminal_height as i32
        {
            return None;
        }
        let screen_square =
            screen.screen_buffer_character_square_to_screen_buffer_square(cell);
        Some(screen.get_glyphs_at_screen_square(screen_square))
    }

    /// `true` if the render still shows the anchored cell exactly as captured
    /// (characters and colors). For OUT_OF_SIGHT-partial anchors, the FOV
    /// visibility identity must also survive.
    fn artifact_present_at(game: &Game, anchor: &ArtifactAnchor) -> bool {
        if rendered_cell_at_relative(game, anchor.relative_square) != Some(anchor.expected) {
            return false;
        }
        match anchor.visibility {
            None => true,
            Some(vis) => {
                let (fov, _trace) = game.player_field_of_view_traced();
                fov.visibilities_of_relative_square(anchor.relative_square)
                    .into_iter()
                    .any(|v| {
                        v.portal_depth() == vis.depth
                            && v.absolute_square() == vis.absolute_square
                            && v.square_visibility_in_absolute_frame().is_partially_visible()
                    })
            }
        }
    }

    /// Short signature of the artifact's rendered cell + FOV identity.
    fn artifact_signature(game: &Game, anchor: &ArtifactAnchor) -> String {
        let (fg, bg) = match rendered_cell_at_relative(game, anchor.relative_square) {
            Some([left, _right]) => (left.fg_color, left.bg_color),
            None => (RGB8::new(0, 0, 0), RGB8::new(0, 0, 0)),
        };
        format!(
            "{} fg({},{},{}) bg({},{},{})",
            anchor, fg.r, fg.g, fg.b, bg.r, bg.g, bg.b
        )
    }

    /// Candidate terminal size for a virtual-screen crop: the `{player,
    /// artifact}` bounding box plus `margin_squares` on every side, never
    /// larger than the current size. The width is even (and rounded down to
    /// even after clamping): one world square is two character columns and the
    /// renderer addresses glyphs by even left columns, so an odd width leaves a
    /// dangling column whose square's right half is off-screen.
    pub fn screen_crop_candidate(
        game: &Game,
        anchor: &ArtifactAnchor,
        margin_squares: u32,
    ) -> (u16, u16) {
        let screen = &game.graphics.screen;
        let player = game.player_square();
        let center = screen.screen_center_as_screen_buffer_character_square();
        let artifact_cell =
            screen.world_square_to_left_screen_buffer_character_square(player + anchor.relative_square);
        let dx = (artifact_cell.x - center.x).unsigned_abs();
        let dy = (artifact_cell.y - center.y).unsigned_abs();
        let margin_chars = 2 * margin_squares; // one world square = two columns
        let width = (2 * (dx + margin_chars) + 2).min(screen.terminal_width as u32) as u16;
        let width = width - (width % 2);
        let height = (2 * (dy + margin_squares) + 1).min(screen.terminal_height as u32) as u16;
        (width, height)
    }

    const MINIMIZE_RENDER_CAP: usize = 4000;

    /// Render a candidate and return it iff the anchored artifact survives.
    fn try_candidate(
        value: &serde_json::Value,
        anchor: &ArtifactAnchor,
        renders: &std::cell::Cell<usize>,
    ) -> Option<Game> {
        renders.set(renders.get() + 1);
        if renders.get() > MINIMIZE_RENDER_CAP {
            return None;
        }
        render_value_at_captured_time(value)
            .ok()
            .filter(|game| artifact_present_at(game, anchor))
    }

    fn strip_ansi(text: &str) -> String {
        Regex::new(r"\x1b\[[0-9;]*m")
            .expect("ansi regex")
            .replace_all(text, "")
            .into_owned()
    }

    fn review_frame(game: &Game, colors: bool) -> String {
        let text = screen_text(game);
        if colors {
            text
        } else {
            strip_ansi(&text)
        }
    }

    fn collection_counts(value: &serde_json::Value) -> String {
        const KEYS: &[&str] = &[
            "pieces",
            "blocks",
            "upgrades",
            "conveyor_belts",
            "floor_push_arrows",
            "widgets",
            "incubating_pawns",
            "death_cubes",
            "floating_hunter_drones",
            "portals",
        ];
        KEYS.iter()
            .filter_map(|key| {
                let len = value
                    .get(*key)
                    .and_then(|v| v.as_array())
                    .map_or(0, Vec::len);
                (len > 0).then(|| format!("{key}={len}"))
            })
            .collect::<Vec<_>>()
            .join(" ")
    }

    /// Format one accepted review step: a change summary, an optional full
    /// explain block, then the frame.
    pub fn format_review_step(
        step: usize,
        change: &str,
        game: &Game,
        anchor: &ArtifactAnchor,
        explain: bool,
        colors: bool,
    ) -> String {
        let mut out = format!(
            "\n--- step {step} — {change}; artifact preserved: {} ---\n",
            artifact_signature(game, anchor)
        );
        if explain {
            let screen = &game.graphics.screen;
            let world = game.player_square() + anchor.relative_square;
            let cell = screen.world_square_to_left_screen_buffer_character_square(world);
            out.push_str(&format!(
                "explain (square {}, row {}):\n{}\n",
                cell.x / 2,
                cell.y,
                game.explain_screen_cell((cell.x / 2) as usize, cell.y as usize)
            ));
        }
        out.push_str(&review_frame(game, colors));
        out
    }

    /// Options for the minimizer.
    #[derive(Clone, Copy, Debug)]
    pub struct MinimizeOptions {
        pub screen_crop: bool,
        pub crop_margin: u32,
        /// Keep all portals (the artifact's cause) rather than minimizing them.
        pub keep_portals: bool,
    }

    impl Default for MinimizeOptions {
        fn default() -> Self {
            MinimizeOptions {
                screen_crop: true,
                crop_margin: 4,
                keep_portals: false,
            }
        }
    }

    /// Where and how to write the human-review transcript.
    #[derive(Clone, Debug)]
    pub struct MinimizeReview {
        pub path: Option<PathBuf>,
        pub explain: bool,
        pub colors: bool,
    }

    impl Default for MinimizeReview {
        fn default() -> Self {
            MinimizeReview {
                path: None,
                explain: false,
                colors: true,
            }
        }
    }

    /// Greedily shrink a snapshot while preserving the anchored artifact
    /// (roadmap W.E). First crops the virtual screen to `{player, artifact}`
    /// plus margin (early, so review frames stay small), then removes entity
    /// entries and (unless `keep_portals`) portal entries one at a time. The
    /// strict anchor predicate keeps the artifact's own portal chain intact.
    /// With `review`, streams a screen-by-screen transcript.
    pub fn minimize_snapshot_review(
        dir: &Path,
        sx: usize,
        sy: usize,
        out_path: &Path,
        options: MinimizeOptions,
        review: Option<MinimizeReview>,
    ) -> Result<String, String> {
        const COLLECTIONS: &[&str] = &[
            "pieces",
            "blocks",
            "upgrades",
            "conveyor_belts",
            "floor_push_arrows",
            "widgets",
            "incubating_pawns",
            "death_cubes",
            "floating_hunter_drones",
        ];

        let path = dir.join("game_state.json");
        let contents = std::fs::read_to_string(&path)
            .map_err(|error| format!("Could not read {}: {error}", path.display()))?;
        let mut value: serde_json::Value = serde_json::from_str(&contents)
            .map_err(|error| format!("Could not parse {}: {error}", path.display()))?;

        let baseline_game = render_value_at_captured_time(&value)?;
        let anchor = derive_artifact_anchor(&baseline_game, sx, sy)?;
        if !artifact_present_at(&baseline_game, &anchor) {
            return Err(format!(
                "anchor {anchor} not present in the original snapshot"
            ));
        }

        let colors = review.as_ref().map_or(true, |r| r.colors);
        let explain = review.as_ref().is_some_and(|r| r.explain);
        let mut writer: Option<Box<dyn Write>> = match &review {
            None => None,
            Some(r) => Some(match &r.path {
                Some(path) => Box::new(
                    std::fs::File::create(path).map_err(|error| {
                        format!("Could not create {}: {error}", path.display())
                    })?,
                ),
                None => Box::new(std::io::stdout()),
            }),
        };

        if let Some(writer) = writer.as_mut() {
            let screen = &baseline_game.graphics.screen;
            writeln!(
                writer,
                "### MINIMIZE REVIEW — target buffer ({sx},{sy}); anchor {anchor}; terminal {}x{}",
                screen.terminal_width, screen.terminal_height
            )
            .map_err(|error| error.to_string())?;
            writeln!(writer, "### baseline: {}", collection_counts(&value))
                .map_err(|error| error.to_string())?;
            writer
                .write_all(review_frame(&baseline_game, colors).as_bytes())
                .map_err(|error| error.to_string())?;
        }

        let renders = std::cell::Cell::new(0usize);
        let mut step = 0usize;

        // Early virtual-screen crop.
        if options.screen_crop {
            let screen = &baseline_game.graphics.screen;
            let (new_width, new_height) =
                screen_crop_candidate(&baseline_game, &anchor, options.crop_margin);
            if (new_width, new_height) != (screen.terminal_width, screen.terminal_height) {
                let mut candidate = value.clone();
                if let Some(screen_value) = candidate.get_mut("screen") {
                    screen_value["terminal_width"] = serde_json::json!(new_width);
                    screen_value["terminal_height"] = serde_json::json!(new_height);
                }
                if let Some(game) = try_candidate(&candidate, &anchor, &renders) {
                    value = candidate;
                    step += 1;
                    let change = format!(
                        "screen crop {}x{} -> {new_width}x{new_height} (margin {} squares)",
                        screen.terminal_width, screen.terminal_height, options.crop_margin
                    );
                    if let Some(writer) = writer.as_mut() {
                        writer
                            .write_all(
                                format_review_step(step, &change, &game, &anchor, explain, colors)
                                    .as_bytes(),
                            )
                            .map_err(|error| error.to_string())?;
                    }
                }
            }
        }

        // Entity removal. Portals are removed too by default (guarded by the
        // strict anchor predicate, so the artifact's own chain survives);
        // `keep_portals` opts out.
        let collections: Vec<&str> = if options.keep_portals {
            COLLECTIONS.to_vec()
        } else {
            COLLECTIONS
                .iter()
                .copied()
                .chain(std::iter::once("portals"))
                .collect()
        };
        for key in collections {
            loop {
                let len = value
                    .get(key)
                    .and_then(|array| array.as_array())
                    .map_or(0, Vec::len);
                let mut removed_any = false;
                for index in (0..len).rev() {
                    if renders.get() > MINIMIZE_RENDER_CAP {
                        break;
                    }
                    let mut candidate = value.clone();
                    if let Some(array) = candidate.get_mut(key).and_then(|v| v.as_array_mut()) {
                        array.remove(index);
                    }
                    if let Some(game) = try_candidate(&candidate, &anchor, &renders) {
                        let current_len = value
                            .get(key)
                            .and_then(|v| v.as_array())
                            .map_or(0, Vec::len);
                        let removed = value
                            .get(key)
                            .and_then(|v| v.as_array())
                            .and_then(|array| array.get(index))
                            .map(|item| item.to_string())
                            .unwrap_or_default();
                        value = candidate;
                        removed_any = true;
                        step += 1;
                        let change = format!(
                            "removed {key}[{index}] = {removed}; {key} {current_len} -> {}",
                            current_len - 1
                        );
                        if let Some(writer) = writer.as_mut() {
                            writer
                                .write_all(
                                    format_review_step(
                                        step, &change, &game, &anchor, explain, colors,
                                    )
                                    .as_bytes(),
                                )
                                .map_err(|error| error.to_string())?;
                        }
                    }
                }
                if !removed_any {
                    break;
                }
            }
        }

        let minimized = serde_json::to_string_pretty(&value)
            .map_err(|error| format!("Could not serialize minimized snapshot: {error}"))?;
        std::fs::write(out_path, &minimized)
            .map_err(|error| format!("Could not write {}: {error}", out_path.display()))?;

        // Also emit a loadable snapshot directory next to a `*.json` output:
        // `<out-dir>/game_state.json` plus `<out-dir>/screen.txt` (the final
        // render at the captured time) for manual visual verification.
        let out_dir = out_path.with_extension("");
        let screen_path = if out_path.extension().is_some() && out_dir != out_path {
            std::fs::create_dir_all(&out_dir)
                .map_err(|error| format!("Could not create {}: {error}", out_dir.display()))?;
            std::fs::write(out_dir.join("game_state.json"), &minimized).map_err(|error| {
                format!(
                    "Could not write {}/game_state.json: {error}",
                    out_dir.display()
                )
            })?;
            let rendered = render_value_at_captured_time(&value)?;
            let path = out_dir.join("screen.txt");
            std::fs::write(&path, screen_text(&rendered))
                .map_err(|error| format!("Could not write {}: {error}", path.display()))?;
            Some(path)
        } else {
            None
        };

        let summary = match &screen_path {
            Some(path) => format!(
                "minimized in {} renders (cap {MINIMIZE_RENDER_CAP}); {step} steps; wrote {} and {}",
                renders.get(),
                out_path.display(),
                path.display()
            ),
            None => format!(
                "minimized in {} renders (cap {MINIMIZE_RENDER_CAP}); {step} steps; wrote {}",
                renders.get(),
                out_path.display()
            ),
        };
        if let Some(writer) = writer.as_mut() {
            writeln!(writer, "\n### done: {summary}").map_err(|error| error.to_string())?;
            writer.flush().map_err(|error| error.to_string())?;
        }
        Ok(summary)
    }

    /// Greedy minimizer with default options and no transcript.
    pub fn minimize_snapshot(
        dir: &Path,
        sx: usize,
        sy: usize,
        out_path: &Path,
    ) -> Result<String, String> {
        minimize_snapshot_review(dir, sx, sy, out_path, MinimizeOptions::default(), None)
    }

    /// One terminal cell as encoded in `screen.txt`: character + fg/bg RGB.
    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    pub struct Cell {
        pub character: char,
        pub fg: RGB8,
        pub bg: RGB8,
    }

    /// Parse the ANSI stream written by `screen_text` back into a row-major
    /// grid. `Glyph::bg_transparent` is not encoded in the text, so it is not
    /// represented here (and is ignored by all comparisons).
    pub fn parse_screen_text(text: &str) -> Result<Vec<Vec<Cell>>, String> {
        let cell_re = Regex::new(
            r"\x1b\[48;2;(\d+);(\d+);(\d+)m\x1b\[38;2;(\d+);(\d+);(\d+)m(.)\x1b\[49m\x1b\[39m",
        )
        .map_err(|error| format!("bad cell regex: {error}"))?;

        let mut grid = Vec::new();
        for (row, line) in text.split('\n').enumerate() {
            if line.is_empty() {
                continue;
            }
            let mut cells = Vec::new();
            for caps in cell_re.captures_iter(line) {
                let num =
                    |i: usize| caps[i].parse::<u8>().map_err(|e| format!("bad color component: {e}"));
                let bg = RGB8::new(num(1)?, num(2)?, num(3)?);
                let fg = RGB8::new(num(4)?, num(5)?, num(6)?);
                let character = caps[7]
                    .chars()
                    .next()
                    .ok_or_else(|| format!("row {row}: empty glyph capture"))?;
                cells.push(Cell {
                    character,
                    fg,
                    bg,
                });
            }
            if cells.is_empty() {
                return Err(format!(
                    "row {row}: no cells parsed (not a screen_text stream?)"
                ));
            }
            grid.push(cells);
        }
        Ok(grid)
    }

    pub fn parse_screen_text_file(path: &Path) -> Result<Vec<Vec<Cell>>, String> {
        let text = std::fs::read_to_string(path)
            .map_err(|error| format!("Could not read {}: {error}", path.display()))?;
        parse_screen_text(&text)
    }

    /// Trim blank margins (invisible `space` cells on black) from an ANSI
    /// screen stream while preserving glyphs and colors. Used for human paging
    /// so captures taken on oversized terminals are readable.
    pub fn cropped_screen_text(text: &str) -> Result<String, String> {
        let grid = parse_screen_text(text)?;
        if grid.is_empty() {
            return Ok(String::new());
        }
        let height = grid.len();
        let width = grid.iter().map(Vec::len).max().unwrap_or(0);
        let black = RGB8::new(0, 0, 0);
        let white = RGB8::new(255, 255, 255);
        let visible = |cell: &Cell| cell.character != ' ' || cell.bg != black;
        let mut min_x = width;
        let mut max_x = 0usize;
        let mut min_y = height;
        let mut max_y = 0usize;
        let mut found = false;
        for (y, row) in grid.iter().enumerate() {
            for (x, cell) in row.iter().enumerate() {
                if !visible(cell) {
                    continue;
                }
                found = true;
                min_x = min_x.min(x);
                max_x = max_x.max(x);
                min_y = min_y.min(y);
                max_y = max_y.max(y);
            }
        }
        if !found {
            return Ok(String::new());
        }
        let blank = Cell {
            character: ' ',
            fg: white,
            bg: black,
        };
        let mut out = String::new();
        for y in min_y..=max_y {
            for x in min_x..=max_x {
                let cell = grid
                    .get(y)
                    .and_then(|row| row.get(x))
                    .copied()
                    .unwrap_or(blank);
                out.push_str(&Glyph::new(cell.character, cell.fg, cell.bg).to_string());
            }
            out.push_str(&Glyph::reset_colors());
            out.push('\n');
        }
        Ok(out)
    }

    #[derive(Clone, Copy, Debug)]
    pub struct CellDiff {
        pub row: usize,
        pub col: usize,
        pub expected: Cell,
        pub actual: Cell,
    }

    /// Cells that differ, in row-major order.
    pub fn diff_cells(expected: &[Vec<Cell>], actual: &[Vec<Cell>]) -> Vec<CellDiff> {
        let mut diffs = Vec::new();
        for (row, (exp_row, act_row)) in expected.iter().zip(actual.iter()).enumerate() {
            for (col, (exp, act)) in exp_row.iter().zip(act_row.iter()).enumerate() {
                if exp != act {
                    diffs.push(CellDiff {
                        row,
                        col,
                        expected: *exp,
                        actual: *act,
                    });
                }
            }
        }
        diffs
    }

    /// Structured JSON diff of two parsed screen grids: counts plus changed
    /// terminal cells (with screen-square coordinates).
    pub fn diff_cells_json(expected: &[Vec<Cell>], actual: &[Vec<Cell>]) -> String {
        let diffs = diff_cells(expected, actual);
        let char_changed = diffs
            .iter()
            .filter(|d| d.expected.character != d.actual.character)
            .count();
        let fg_only = diffs
            .iter()
            .filter(|d| {
                d.expected.character == d.actual.character && d.expected.fg != d.actual.fg
            })
            .count();
        let bg_only = diffs
            .iter()
            .filter(|d| {
                d.expected.character == d.actual.character
                    && d.expected.fg == d.actual.fg
                    && d.expected.bg != d.actual.bg
            })
            .count();
        let cells: Vec<serde_json::Value> = diffs
            .iter()
            .map(|d| {
                let cell_json = |cell: &Cell| {
                    serde_json::json!({
                        "character": cell.character.to_string(),
                        "fg": [cell.fg.r, cell.fg.g, cell.fg.b],
                        "bg": [cell.bg.r, cell.bg.g, cell.bg.b],
                    })
                };
                serde_json::json!({
                    "row": d.row,
                    "col": d.col,
                    "square_x": d.col / 2,
                    "expected": cell_json(&d.expected),
                    "actual": cell_json(&d.actual),
                })
            })
            .collect();
        serde_json::json!({
            "expected_size": [expected.first().map_or(0, Vec::len), expected.len()],
            "actual_size": [actual.first().map_or(0, Vec::len), actual.len()],
            "changed_count": diffs.len(),
            "char_changed": char_changed,
            "fg_only": fg_only,
            "bg_only": bg_only,
            "cells": cells,
        })
        .to_string()
    }

    /// Render a snapshot with the current tree and diff against a reference
    /// `screen.txt` (default `<dir>/screen.txt`), as structured JSON.
    pub fn render_diff_json(dir: &Path, ref_path: &Path) -> Result<String, String> {
        let actual_text = render_snapshot_headless(dir)?;
        let actual = parse_screen_text(&actual_text)?;
        let expected = parse_screen_text_file(ref_path)?;
        Ok(diff_cells_json(&expected, &actual))
    }

    /// Diff two ANSI screen-text files as structured JSON.
    pub fn diff_files_json(a: &Path, b: &Path) -> Result<String, String> {
        let grid_a = parse_screen_text_file(a)?;
        let grid_b = parse_screen_text_file(b)?;
        Ok(diff_cells_json(&grid_a, &grid_b))
    }

    fn show_cell(cell: &Cell) -> String {
        format!(
            "{:?} fg({},{},{}) bg({},{},{})",
            cell.character, cell.fg.r, cell.fg.g, cell.fg.b, cell.bg.r, cell.bg.g, cell.bg.b
        )
    }

    /// Human-readable diff report: per-row character overlay (first `MAX_ROWS`)
    /// plus explicit cell diffs (first `MAX_CELLS`).
    pub fn render_diff_report(expected: &[Vec<Cell>], actual: &[Vec<Cell>]) -> String {
        const MAX_ROWS: usize = 60;
        const MAX_CELLS: usize = 200;

        let mut out = String::new();
        if expected.len() != actual.len() {
            out.push_str(&format!(
                "row count differs: expected {} got {}\n",
                expected.len(),
                actual.len()
            ));
        }
        let width = expected.first().map_or(0, Vec::len);
        if actual.first().map_or(0, Vec::len) != width {
            out.push_str(&format!(
                "col count differs: expected {} got {}\n",
                width,
                actual.first().map_or(0, Vec::len)
            ));
        }

        let diffs = diff_cells(expected, actual);
        // Character changes are structural; fg/bg-only changes are usually
        // time-dependent visuals (the starfield drifts with the draw clock) or
        // a pure color change. Reporting the split stops star churn from
        // drowning a real glyph diff.
        let char_changed = diffs
            .iter()
            .filter(|d| d.expected.character != d.actual.character)
            .count();
        let fg_only = diffs
            .iter()
            .filter(|d| {
                d.expected.character == d.actual.character && d.expected.fg != d.actual.fg
            })
            .count();
        let bg_only = diffs
            .iter()
            .filter(|d| {
                d.expected.character == d.actual.character
                    && d.expected.fg == d.actual.fg
                    && d.expected.bg != d.actual.bg
            })
            .count();
        out.push_str(&format!(
            "{} differing cells ({char_changed} char, {fg_only} fg-only, {bg_only} bg-only; fg/bg-only is often time-dependent starfield/animation)\n",
            diffs.len()
        ));

        let mut rows_with_diffs: Vec<usize> = diffs.iter().map(|d| d.row).collect();
        rows_with_diffs.dedup();
        for row in rows_with_diffs.iter().take(MAX_ROWS) {
            if let (Some(exp), Some(act)) = (expected.get(*row), actual.get(*row)) {
                let chars =
                    |cells: &[Cell]| cells.iter().map(|c| c.character).collect::<String>();
                let markers: String = (0..width)
                    .map(|col| {
                        let same = exp
                            .get(col)
                            .zip(act.get(col))
                            .map_or(true, |(a, b)| a == b);
                        if same {
                            ' '
                        } else {
                            '^'
                        }
                    })
                    .collect();
                out.push_str(&format!("row {row}\n"));
                out.push_str(&format!("  exp {}\n", chars(exp)));
                out.push_str(&format!("  got {}\n", chars(act)));
                out.push_str(&format!("      {markers}\n"));
            }
        }

        for diff in diffs.iter().take(MAX_CELLS) {
            out.push_str(&format!(
                "  ({row}, {col}) exp: {exp}\n           got: {act}\n",
                row = diff.row,
                col = diff.col,
                exp = show_cell(&diff.expected),
                act = show_cell(&diff.actual),
            ));
        }
        if diffs.len() > MAX_CELLS {
            out.push_str(&format!("  ... {} more\n", diffs.len() - MAX_CELLS));
        }
        out
    }

    /// Compare a headless render against `dir/screen.txt`.
    pub fn diff_snapshot(dir: &Path) -> Result<(bool, String), String> {
        let rendered = render_snapshot_headless(dir)?;
        let expected = parse_screen_text_file(&dir.join("screen.txt"))?;
        let actual = parse_screen_text(&rendered)?;
        let matches = expected == actual;
        Ok((matches, render_diff_report(&expected, &actual)))
    }

    /// Overwrite `dir/screen.txt` with a headless render (canonization).
    pub fn bless_snapshot(dir: &Path) -> Result<PathBuf, String> {
        let rendered = render_snapshot_headless(dir)?;
        let path = dir.join("screen.txt");
        std::fs::write(&path, rendered)
            .map_err(|error| format!("Could not write {}: {error}", path.display()))?;
        Ok(path)
    }

    /// Stable short content id for an approved golden screen.
    pub fn golden_screen_hash(contents: &str) -> String {
        // FNV-1a: enough to key archived copies and detect drift, no crypto need.
        let mut hash: u64 = 0xcbf29ce484222325;
        for byte in contents.as_bytes() {
            hash ^= *byte as u64;
            hash = hash.wrapping_mul(0x100000001b3);
        }
        format!("{hash:016x}")
    }

    fn utc_date_from_unix_secs(secs: u64) -> String {
        let days = (secs / 86_400) as i64;
        // Howard Hinnant's civil_from_days.
        let z = days + 719_468;
        let era = if z >= 0 { z } else { z - 146_096 } / 146_097;
        let doe = z - era * 146_097;
        let yoe = (doe - doe / 1_460 + doe / 36_524 - doe / 146_096) / 365;
        let y = yoe + era * 400;
        let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
        let mp = (5 * doy + 2) / 153;
        let d = doy - (153 * mp + 2) / 5 + 1;
        let m = if mp < 10 { mp + 3 } else { mp - 9 };
        let y = if m <= 2 { y + 1 } else { y };
        format!("{y:04}-{m:02}-{d:02}")
    }

    fn approval_entries(dir: &Path) -> Vec<serde_json::Value> {
        let path = dir.join("approval.json");
        let Ok(contents) = std::fs::read_to_string(&path) else {
            return Vec::new();
        };
        serde_json::from_str::<serde_json::Value>(&contents)
            .ok()
            .and_then(|value| value.get("approvals").and_then(|v| v.as_array()).cloned())
            .unwrap_or_default()
    }

    /// Latest human approval entry for `dir`, if any.
    pub fn latest_approval(dir: &Path) -> Option<serde_json::Value> {
        approval_entries(dir).into_iter().last()
    }

    /// Record that a human reviewed `dir/screen.txt`; archives the approved
    /// bytes under `dir/approved/screen-<hash>.txt` so later intentional
    /// changes stay comparable to the approved view.
    pub fn record_snapshot_approval(
        dir: &Path,
        reviewer: &str,
        note: &str,
    ) -> Result<String, String> {
        record_snapshot_approval_with_regions(dir, reviewer, note, &[])
    }

    /// Snapshot metadata kind stored in `snapshot/review.json`.
    #[derive(Clone, Copy, Debug, PartialEq, Eq)]
    pub enum SnapshotKind {
        Game,
        SelfSnapshot,
    }

    impl SnapshotKind {
        pub fn as_str(self) -> &'static str {
            match self {
                SnapshotKind::Game => "game",
                SnapshotKind::SelfSnapshot => "self_snapshot",
            }
        }
    }

    pub fn review_snapshot_kind(review: Option<&serde_json::Value>) -> SnapshotKind {
        if review
            .and_then(|value| value.get("kind"))
            .and_then(|kind| kind.as_str())
            == Some(SnapshotKind::SelfSnapshot.as_str())
        {
            SnapshotKind::SelfSnapshot
        } else {
            SnapshotKind::Game
        }
    }

    fn write_atomic_file(path: &Path, contents: &str) -> Result<(), String> {
        if let Some(parent) = path.parent() {
            std::fs::create_dir_all(parent).map_err(|error| {
                format!("Could not create {}: {error}", parent.display())
            })?;
        }
        let temp = temp_path_near(path);
        if let Err(error) = write_synced(&temp, contents) {
            let _ = std::fs::remove_file(&temp);
            return Err(error);
        }
        if let Err(error) = std::fs::rename(&temp, path) {
            let _ = std::fs::remove_file(&temp);
            return Err(format!("Could not commit {}: {error}", path.display()));
        }
        if let Some(parent) = path.parent() {
            sync_dir(parent)?;
        }
        Ok(())
    }

    /// Write the unified `snapshot/review.json` metadata used by both the
    /// in-game report overlay and `snapshot_review`.
    pub fn write_review_json(
        snapshot_root: &Path,
        kind: SnapshotKind,
        regions: &[GoldenRegion],
        max_region_number: u32,
    ) -> Result<(), String> {
        let dir = snapshot_root.join("snapshot");
        let body = serde_json::json!({
            "kind": kind.as_str(),
            "max_region_number": max_region_number,
            "regions": regions.iter().map(GoldenRegion::json).collect::<Vec<_>>(),
        });
        let text = serde_json::to_string_pretty(&body)
            .map_err(|error| format!("Could not serialize review.json: {error}"))?
            + "\n";
        write_atomic_file(&dir.join("review.json"), &text)
    }

    /// Everything needed to write a brand-new snapshot directory. Both the
    /// in-game report saver and `snapshot_review` go through this path so the
    /// files, metadata schema, and initial approval stay identical.
    pub struct NewSnapshot<'a> {
        pub kind: SnapshotKind,
        pub screen: &'a str,
        pub game_state: Option<&'a str>,
        pub input_history: Option<&'a str>,
        pub notes: &'a str,
        pub regions: &'a [GoldenRegion],
        pub max_region_number: u32,
        pub reviewer: &'a str,
    }

    pub fn write_new_snapshot(root: &Path, snapshot: &NewSnapshot<'_>) -> Result<(), String> {
        let dir = root.join("snapshot");
        write_atomic_file(&dir.join("screen.txt"), snapshot.screen)?;
        if snapshot.kind == SnapshotKind::Game {
            let game_state = snapshot
                .game_state
                .ok_or_else(|| "game snapshot missing game_state.json data".to_string())?;
            write_atomic_file(&dir.join("game_state.json"), game_state)?;
            if let Some(history) = snapshot.input_history {
                write_atomic_file(&dir.join("input_history.json"), history)?;
            }
        }
        write_review_json(root, snapshot.kind, snapshot.regions, snapshot.max_region_number)?;
        write_atomic_file(&root.join("notes.md"), snapshot.notes)?;
        if snapshot.kind == SnapshotKind::Game {
            // A brand-new snapshot has no prior approval, so its initial
            // render is automatically the official one.
            approve_current_screen_with_regions(
                &dir,
                snapshot.reviewer,
                "",
                snapshot.regions,
                snapshot.screen,
            )?;
        }
        Ok(())
    }

    fn temp_path_near(path: &Path) -> PathBuf {
        let stamp = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map(|d| d.as_nanos())
            .unwrap_or(0);
        let name = path
            .file_name()
            .and_then(|n| n.to_str())
            .unwrap_or("file");
        path.with_file_name(format!(".{name}.tmp-{}-{stamp}", std::process::id()))
    }

    fn write_synced(path: &Path, contents: &str) -> Result<(), String> {
        use std::io::Write;
        let mut file = std::fs::File::create(path)
            .map_err(|error| format!("Could not create {}: {error}", path.display()))?;
        file.write_all(contents.as_bytes())
            .map_err(|error| format!("Could not write {}: {error}", path.display()))?;
        file.sync_all()
            .map_err(|error| format!("Could not sync {}: {error}", path.display()))?;
        Ok(())
    }

    fn sync_dir(path: &Path) -> Result<(), String> {
        // Renaming a synced file is only durable once its directory entry is
        // synced too.
        let dir = std::fs::File::open(path)
            .map_err(|error| format!("Could not open {} for sync: {error}", path.display()))?;
        dir.sync_all()
            .map_err(|error| format!("Could not sync directory {}: {error}", path.display()))
    }

    fn parse_approval_entries_strict(dir: &Path) -> Result<Vec<serde_json::Value>, String> {
        let path = dir.join("approval.json");
        let contents = match std::fs::read_to_string(&path) {
            Ok(contents) => contents,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(Vec::new()),
            Err(error) => return Err(format!("Could not read {}: {error}", path.display())),
        };
        let value: serde_json::Value = serde_json::from_str(&contents)
            .map_err(|error| format!("Could not parse {}: {error}", path.display()))?;
        Ok(value
            .get("approvals")
            .and_then(|v| v.as_array())
            .cloned()
            .unwrap_or_default())
    }

    /// Shared transactional approval write used by both the CLI and TUI.
    ///
    /// Ordering is archive copy -> approval manifest -> optional screen.txt
    /// update so a crash never loses a recorded approval. On an ordinary error
    /// the previous manifest and screen are restored where possible.
    fn commit_approval_transaction(
        dir: &Path,
        reviewer: &str,
        note: &str,
        regions: &[GoldenRegion],
        rendered: &str,
        update_screen: bool,
    ) -> Result<String, String> {
        validate_golden_regions(regions)?;
        let hash = golden_screen_hash(rendered);
        let approved_dir = dir.join("approved");
        std::fs::create_dir_all(&approved_dir)
            .map_err(|error| format!("Could not create {}: {error}", approved_dir.display()))?;
        let copy_name = format!("screen-{hash}.txt");
        let copy_path = approved_dir.join(&copy_name);
        let mut created_archive = false;
        if copy_path.exists() {
            let existing = std::fs::read_to_string(&copy_path)
                .map_err(|error| format!("Could not read {}: {error}", copy_path.display()))?;
            if existing != rendered {
                return Err(format!(
                    "{} exists with different contents for hash {hash}",
                    copy_path.display()
                ));
            }
        } else {
            let temp = temp_path_near(&copy_path);
            if let Err(error) = write_synced(&temp, rendered) {
                let _ = std::fs::remove_file(&temp);
                return Err(error);
            }
            if let Err(error) = std::fs::rename(&temp, &copy_path) {
                let _ = std::fs::remove_file(&temp);
                return Err(format!(
                    "Could not commit {}: {error}",
                    copy_path.display()
                ));
            }
            if let Err(error) = sync_dir(&approved_dir) {
                let _ = std::fs::remove_file(&copy_path);
                return Err(error);
            }
            created_archive = true;
        }

        let approval_path = dir.join("approval.json");
        let old_manifest = match std::fs::read_to_string(&approval_path) {
            Ok(contents) => Some(contents),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => None,
            Err(error) => {
                if created_archive {
                    let _ = std::fs::remove_file(&copy_path);
                }
                return Err(format!("Could not read {}: {error}", approval_path.display()));
            }
        };
        let mut entries = match parse_approval_entries_strict(dir) {
            Ok(entries) => entries,
            Err(error) => {
                if created_archive {
                    let _ = std::fs::remove_file(&copy_path);
                }
                return Err(error);
            }
        };
        let approved_at = utc_date_from_unix_secs(
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map(|duration| duration.as_secs())
                .unwrap_or(0),
        );
        let copy_ref = format!("approved/{copy_name}");
        let new_entry = serde_json::json!({
            "screen_hash": hash,
            "reviewer": reviewer,
            "approved_at": approved_at,
            "note": note,
            "saved_copy": copy_ref,
            "regions": regions.iter().map(GoldenRegion::json).collect::<Vec<_>>(),
        });
        // Re-confirming an unchanged fixture must not append a duplicate entry
        // (and must not blank an existing approval note on a second press).
        // Ignore `approved_at`: re-confirming the same content on a later day is
        // still a no-op, not a duplicate manifest entry.
        let duplicate = entries.last().is_some_and(|last| {
            last.get("screen_hash").and_then(|v| v.as_str()) == Some(hash.as_str())
                && last.get("saved_copy").and_then(|v| v.as_str()) == Some(copy_ref.as_str())
                && last.get("reviewer").and_then(|v| v.as_str()).unwrap_or("") == reviewer
                && last.get("note").and_then(|v| v.as_str()).unwrap_or("") == note
                && approval_regions(last).as_slice() == regions
        });
        let mut manifest_changed = false;
        if !duplicate {
            entries.push(new_entry);
            let body = serde_json::to_string_pretty(&serde_json::json!({ "approvals": entries }))
                .map_err(|error| format!("Could not serialize approval: {error}"))?
                + "\n";
            let manifest_temp = temp_path_near(&approval_path);
            if let Err(error) = write_synced(&manifest_temp, &body) {
                let _ = std::fs::remove_file(&manifest_temp);
                if created_archive {
                    let _ = std::fs::remove_file(&copy_path);
                }
                return Err(error);
            }
            if let Err(error) = std::fs::rename(&manifest_temp, &approval_path) {
                let _ = std::fs::remove_file(&manifest_temp);
                if created_archive {
                    let _ = std::fs::remove_file(&copy_path);
                }
                return Err(format!(
                    "Could not commit {}: {error}",
                    approval_path.display()
                ));
            }
            if let Err(error) = sync_dir(dir) {
                if created_archive {
                    let _ = std::fs::remove_file(&copy_path);
                }
                return Err(error);
            }
            manifest_changed = true;
        }

        if update_screen {
            let screen_path = dir.join("screen.txt");
            let screen_temp = temp_path_near(&screen_path);
            let write_result = write_synced(&screen_temp, rendered)
                .and_then(|_| {
                    std::fs::rename(&screen_temp, &screen_path).map_err(|error| {
                        format!("Could not commit {}: {error}", screen_path.display())
                    })
                })
                .and_then(|_| sync_dir(dir));
            if let Err(error) = write_result {
                let _ = std::fs::remove_file(&screen_temp);
                if created_archive {
                    let _ = std::fs::remove_file(&copy_path);
                }
                if !manifest_changed {
                    return Err(error);
                }
                let restore = match old_manifest {
                    Some(old) => {
                        let restore_temp = temp_path_near(&approval_path);
                        write_synced(&restore_temp, &old).and_then(|_| {
                            std::fs::rename(&restore_temp, &approval_path).map_err(|e| {
                                format!("rollback failed: {e}")
                            })
                        })
                    }
                    None => std::fs::remove_file(&approval_path)
                        .map_err(|e| format!("rollback failed: {e}")),
                };
                return match restore {
                    Ok(_) => Err(error),
                    Err(rollback) => Err(format!("{error}; {rollback}")),
                };
            }
        }

        Ok(format!(
            "approved {} ({hash}) -> approved/{copy_name}",
            dir.display()
        ))
    }

    pub fn record_snapshot_approval_with_regions(
        dir: &Path,
        reviewer: &str,
        note: &str,
        regions: &[GoldenRegion],
    ) -> Result<String, String> {
        validate_golden_regions(regions)?;
        let screen_path = dir.join("screen.txt");
        let contents = std::fs::read_to_string(&screen_path)
            .map_err(|error| format!("Could not read {}: {error}", screen_path.display()))?;
        commit_approval_transaction(dir, reviewer, note, regions, &contents, false)
    }

    /// Approve `dir/screen.txt` after checking it matches the current headless
    /// render, so an un-blessed stale fixture cannot be marked approved.
    pub fn approve_snapshot(dir: &Path, reviewer: &str, note: &str) -> Result<String, String> {
        approve_snapshot_with_regions(dir, reviewer, note, &[])
    }

    pub fn approve_snapshot_with_regions(
        dir: &Path,
        reviewer: &str,
        note: &str,
        regions: &[GoldenRegion],
    ) -> Result<String, String> {
        validate_golden_regions(regions)?;
        let rendered = render_snapshot_headless(dir)?;
        let expected = parse_screen_text_file(&dir.join("screen.txt"))?;
        let actual = parse_screen_text(&rendered)?;
        if expected != actual {
            return Err(format!(
                "{} does not match the current render; run bless after reviewing first",
                dir.join("screen.txt").display()
            ));
        }
        commit_approval_transaction(dir, reviewer, note, regions, &rendered, false)
    }

    /// Approve the current headless render, updating `screen.txt` in the same
    /// transaction. Used by the interactive reviewer's save/submit flow.
    pub fn approve_current_snapshot_with_regions(
        dir: &Path,
        reviewer: &str,
        note: &str,
        regions: &[GoldenRegion],
    ) -> Result<String, String> {
        validate_golden_regions(regions)?;
        let rendered = render_snapshot_headless(dir)?;
        let _ = parse_screen_text(&rendered)?;
        commit_approval_transaction(dir, reviewer, note, regions, &rendered, true)
    }

    /// Approve an already-rendered screen buffer (serialized by the review TUI
    /// as `screen.txt`), avoiding a second headless render.
    pub fn approve_current_screen_with_regions(
        dir: &Path,
        reviewer: &str,
        note: &str,
        regions: &[GoldenRegion],
        rendered: &str,
    ) -> Result<String, String> {
        validate_golden_regions(regions)?;
        let _ = parse_screen_text(rendered)?;
        commit_approval_transaction(dir, reviewer, note, regions, rendered, true)
    }

    /// One-line approval status for `dir`: `None` if it was never approved.
    pub fn approval_status(dir: &Path) -> Result<Option<String>, String> {
        let Some(entry) = latest_approval(dir) else {
            return Ok(None);
        };
        let screen_path = dir.join("screen.txt");
        let contents = std::fs::read_to_string(&screen_path)
            .map_err(|error| format!("Could not read {}: {error}", screen_path.display()))?;
        let current_hash = golden_screen_hash(&contents);
        let approved_hash = entry
            .get("screen_hash")
            .and_then(|value| value.as_str())
            .unwrap_or("");
        let reviewer = entry
            .get("reviewer")
            .and_then(|value| value.as_str())
            .unwrap_or("unknown");
        let approved_at = entry
            .get("approved_at")
            .and_then(|value| value.as_str())
            .unwrap_or("?");
        let note = entry
            .get("note")
            .and_then(|value| value.as_str())
            .unwrap_or("");
        let saved = entry
            .get("saved_copy")
            .and_then(|value| value.as_str())
            .unwrap_or("");
        if approved_hash == current_hash {
            let note_suffix = if note.is_empty() {
                String::new()
            } else {
                format!(" note={note}")
            };
            Ok(Some(format!(
                "APPROVED {} hash={} reviewer={reviewer} date={approved_at} copy={saved}{note_suffix}",
                dir.display(),
                current_hash
            )))
        } else {
            Ok(Some(format!(
                "CHANGED  {} approved_hash={approved_hash} current_hash={current_hash} saved_approved={saved}",
                dir.display()
            )))
        }
    }

    /// Every snapshot directory under `base`, sorted by directory name.
    pub fn all_snapshot_dirs_in(base: &Path) -> Result<Vec<PathBuf>, String> {
        let entries = std::fs::read_dir(base)
            .map_err(|error| format!("read {}: {error}", base.display()))?;
        let mut dirs = Vec::new();
        for entry in entries {
            let path = entry.map_err(|error| error.to_string())?.path();
            if !path.is_dir() {
                continue;
            }
            let snapshot = path.join("snapshot");
            if snapshot.join("screen.txt").exists() {
                dirs.push(snapshot);
            }
        }
        dirs.sort();
        Ok(dirs)
    }

    /// Display label for a solved fixture: its issue number or descriptive name.
    fn golden_label(dir: &Path) -> String {
        dir.parent()
            .and_then(|parent| parent.file_name())
            .and_then(|name| name.to_str())
            .unwrap_or("?")
            .to_string()
    }

    fn golden_review_entry(dir: &Path, current_render: &str) -> Result<String, String> {
        let screen_path = dir.join("screen.txt");
        let contents = std::fs::read_to_string(&screen_path)
            .map_err(|error| format!("Could not read {}: {error}", screen_path.display()))?;
        let current = parse_screen_text(current_render)?;
        let saved = parse_screen_text(&contents)?;
        let matches_current = current == saved;
        let issue = golden_label(dir);
        let current_hash = golden_screen_hash(&contents);
        let latest = latest_approval(dir);
        let approval_status = match &latest {
            None => "not yet human-approved".to_string(),
            Some(entry) => {
                let approved_hash = entry
                    .get("screen_hash")
                    .and_then(|value| value.as_str())
                    .unwrap_or("");
                let reviewer = entry
                    .get("reviewer")
                    .and_then(|value| value.as_str())
                    .unwrap_or("unknown");
                let approved_at = entry
                    .get("approved_at")
                    .and_then(|value| value.as_str())
                    .unwrap_or("?");
                if approved_hash == current_hash {
                    format!("human-approved by {reviewer} on {approved_at}")
                } else {
                    format!("saved golden changed since approval by {reviewer} on {approved_at}")
                }
            }
        };
        let render_status = if matches_current {
            "current render matches saved golden"
        } else {
            "current render DIFFERS from saved golden"
        };
        let mut out = format!(
            "===== {issue} =====\nstatus: {render_status}; {approval_status}\n"
        );
        let cropped_saved = cropped_screen_text(&contents)?;
        out.push_str(&cropped_saved);
        if !matches_current {
            out.push_str(&format!(
                "----- {issue} — current render (DIFFERS from saved golden) -----\n"
            ));
            let cropped_current = cropped_screen_text(current_render)?;
            out.push_str(&cropped_current);
        }
        let Some(entry) = latest else {
            return Ok(out);
        };
        let approved_hash = entry
            .get("screen_hash")
            .and_then(|value| value.as_str())
            .unwrap_or("");
        if approved_hash == current_hash {
            return Ok(out);
        }
        let saved_copy = entry
            .get("saved_copy")
            .and_then(|value| value.as_str())
            .unwrap_or("");
        if saved_copy.is_empty() {
            return Ok(out);
        }
        let approved_path = dir.join(saved_copy);
        let approved = std::fs::read_to_string(&approved_path).map_err(|error| {
            format!(
                "Could not read approved snapshot {}: {error}",
                approved_path.display()
            )
        })?;
        let reviewer = entry
            .get("reviewer")
            .and_then(|value| value.as_str())
            .unwrap_or("unknown");
        let approved_at = entry
            .get("approved_at")
            .and_then(|value| value.as_str())
            .unwrap_or("?");
        let note = entry
            .get("note")
            .and_then(|value| value.as_str())
            .unwrap_or("");
        out.push_str(&format!(
            "----- {issue} — last human-approved (hash={approved_hash} reviewer={reviewer} date={approved_at}{}) -----\n",
            if note.is_empty() {
                String::new()
            } else {
                format!(" note={note}")
            }
        ));
        out.push_str(&cropped_screen_text(&approved)?);
        Ok(out)
    }

    /// Pager text for `review-golden`: each solved golden's saved view,
    /// current-code render status (and current view when it differs), plus
    /// its last human-approved copy when different from the saved golden.
    pub fn golden_review_text(dirs: &[PathBuf]) -> Result<String, String> {
        let mut out = String::new();
        for dir in dirs {
            let current_render = render_snapshot_headless(dir)?;
            out.push_str(&golden_review_entry(dir, &current_render)?);
        }
        if out.is_empty() {
            out.push_str("no solved golden snapshots found\n");
        }
        Ok(out)
    }

    /// Pager text for every solved golden fixture under `base`.
    pub fn golden_review_report_in(base: &Path) -> Result<String, String> {
        golden_review_text(&all_snapshot_dirs_in(base)?)
    }

    /// Pager text for every solved golden fixture (numbered and named).
    pub fn review_golden_report() -> Result<String, String> {
        golden_review_report_in(&snapshots_dir())
    }

    /// Send `text` through `less -R` on an interactive terminal, or write it
    /// directly when stdout is piped/non-interactive.
    pub fn page_text(text: &str) -> Result<(), String> {
        use std::io::{IsTerminal, Write};
        use std::process::{Command, Stdio};
        if std::io::stdout().is_terminal() {
            if let Ok(mut child) = Command::new("less")
                .arg("-R")
                .stdin(Stdio::piped())
                .spawn()
            {
                if let Some(mut stdin) = child.stdin.take() {
                    let _ = stdin.write_all(text.as_bytes());
                }
                let _ = child.wait();
                return Ok(());
            }
        }
        let mut stdout = std::io::stdout();
        stdout
            .write_all(text.as_bytes())
            .map_err(|error| error.to_string())?;
        stdout.flush().map_err(|error| error.to_string())
    }

    /// Report every recorded human approval (default: solved issues + root
    /// snapshot), skipping fixtures that were never approved.
    pub fn approvals_report(dirs: &[PathBuf]) -> Result<String, String> {
        let targets: Vec<PathBuf> = if dirs.is_empty() {
            default_issue_snapshot_dirs()?
        } else {
            dirs.to_vec()
        };
        let mut out = String::new();
        for dir in targets {
            if let Some(line) = approval_status(&dir)? {
                out.push_str(&line);
                out.push('\n');
            }
        }
        if out.is_empty() {
            out.push_str("no human-approved golden snapshots recorded\n");
        }
        Ok(out)
    }

    #[cfg(test)]
    mod tests {
        use super::*;
        use std::time::Duration;
        use crate::utils_for_tests::{set_up_10x10_game, set_up_game_with_player};

        #[test]
        fn golden_review_shows_status_changed_approval_and_current_mismatch() {
            let root = std::env::temp_dir().join(format!(
                "golden-review-test-{}-{}",
                std::process::id(),
                std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .unwrap()
                    .as_nanos()
            ));
            let cell = |ch: char| {
                format!("\x1b[48;2;0;0;0m\x1b[38;2;255;255;255m{ch}\x1b[49m\x1b[39m\n")
            };
            let approved_dir = root.join("0001/snapshot");
            let named_dir = root.join("black-diagonal/snapshot");
            for dir in [&approved_dir, &named_dir] {
                std::fs::create_dir_all(dir).unwrap();
                std::fs::write(dir.join("screen.txt"), cell('A')).unwrap();
            }
            record_snapshot_approval(&approved_dir, "tester", "old approval").unwrap();
            std::fs::write(approved_dir.join("screen.txt"), cell('B')).unwrap();

            let text = golden_review_entry(&approved_dir, &cell('B')).unwrap();
            assert!(text.contains("===== 0001 ====="));
            assert!(text.contains("current render matches saved golden"));
            assert!(text.contains("saved golden changed since approval"));
            assert!(text.contains("last human-approved"));
            assert!(text.contains("old approval"));

            let named = golden_review_entry(&named_dir, &cell('C')).unwrap();
            assert!(named.contains("===== black-diagonal ====="));
            assert!(named.contains("current render DIFFERS from saved golden"));
            assert!(named.contains("current render (DIFFERS from saved golden)"));
            assert!(named.contains("not yet human-approved"));
            let _ = std::fs::remove_dir_all(&root);
        }

        #[test]
        fn cropped_screen_text_trims_blank_margins() {
            let cell = |ch: char, bg: RGB8| {
                Glyph::new(ch, RGB8::new(255, 255, 255), bg).to_string()
            };
            let black = RGB8::new(0, 0, 0);
            let red = RGB8::new(50, 0, 0);
            let mut text = String::new();
            for row in [
                [cell(' ', black), cell(' ', black), cell(' ', black), cell(' ', black), cell(' ', black)],
                [cell(' ', black), cell('A', black), cell('B', red), cell(' ', black), cell(' ', black)],
                [cell(' ', black), cell('C', black), cell(' ', black), cell(' ', black), cell(' ', black)],
                [cell(' ', black), cell(' ', black), cell(' ', black), cell(' ', black), cell(' ', black)],
            ] {
                for glyph in row {
                    text.push_str(&glyph);
                }
                text.push_str(&Glyph::reset_colors());
                text.push('\n');
            }
            let cropped = cropped_screen_text(&text).unwrap();
            let grid = parse_screen_text(&cropped).unwrap();
            assert_eq!(grid.len(), 2, "blank top/bottom rows should be trimmed");
            assert!(grid.iter().all(|row| row.len() == 2));
            assert_eq!(grid[0][0].character, 'A');
            assert_eq!(grid[0][1].character, 'B');
            assert_eq!(grid[0][1].bg, red);
            assert_eq!(grid[1][0].character, 'C');
        }

        #[test]
        fn golden_screen_hash_is_stable_and_content_sensitive() {
            assert_eq!(golden_screen_hash("abc"), golden_screen_hash("abc"));
            assert_ne!(golden_screen_hash("abc"), golden_screen_hash("abd"));
            assert_eq!(golden_screen_hash(""), "cbf29ce484222325");
        }

        #[test]
        fn recorded_approval_saves_copy_and_detects_later_changes() {
            let dir = std::env::temp_dir().join(format!(
                "golden-approval-test-{}-{}",
                std::process::id(),
                std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .unwrap()
                    .as_nanos()
            ));
            std::fs::create_dir_all(&dir).unwrap();
            std::fs::write(dir.join("screen.txt"), "first approved view").unwrap();
            record_snapshot_approval(&dir, "tester", "looks right").unwrap();
            let hash = golden_screen_hash("first approved view");
            let copy = dir.join("approved").join(format!("screen-{hash}.txt"));
            assert_eq!(
                std::fs::read_to_string(&copy).unwrap(),
                "first approved view"
            );
            assert!(approval_status(&dir).unwrap().unwrap().starts_with("APPROVED"));

            std::fs::write(dir.join("screen.txt"), "intentional later change").unwrap();
            let changed = approval_status(&dir).unwrap().unwrap();
            assert!(changed.starts_with("CHANGED"));
            assert!(changed.contains(&format!("approved_hash={hash}")));
            // The old approved copy remains available for comparison.
            assert_eq!(
                std::fs::read_to_string(&copy).unwrap(),
                "first approved view"
            );
            let _ = std::fs::remove_dir_all(&dir);
        }

        /// The parser must recover exactly the character/fg/bg trio the screen
        /// buffer held (transparency is not encoded, and is not compared).
        #[test]
        fn screen_text_round_trips_through_parser() {
            let mut game = set_up_game_with_player();
            game.draw_headless_at_duration_from_start(Duration::ZERO);

            let text = screen_text(&game);
            let parsed = parse_screen_text(&text).expect("parse screen_text");

            let screen = &game.graphics().screen;
            let width = screen.terminal_width as usize;
            let height = screen.terminal_height as usize;
            let expected: Vec<Vec<Cell>> = (0..height)
                .map(|y| {
                    (0..width)
                        .map(|x| {
                            let glyph = screen.screen_buffer[x][y];
                            Cell {
                                character: glyph.character,
                                fg: glyph.fg_color,
                                bg: glyph.bg_color,
                            }
                        })
                        .collect()
                })
                .collect();

            assert_eq!(parsed, expected);
        }

        #[test]
        fn diff_report_is_empty_for_identical_grids() {
            let grid = parse_screen_text(
                "\x1b[48;2;0;0;0m\x1b[38;2;255;255;255m \x1b[49m\x1b[39m",
            )
            .expect("parse single cell");
            assert!(diff_cells(&grid, &grid).is_empty());
            assert!(render_diff_report(&grid, &grid).starts_with("0 differing cells"));
        }

        /// A headless render must not depend on wall-clock reads: two loads of
        /// the same state, rendered at the captured time, must be byte-equal.
        /// Guards against re-introducing `Instant::now()` in the render path.
        #[test]
        fn headless_render_is_deterministic_across_loads() {
            use euclid::vec2;
            use utility::coordinate_frame_conversions::WorldPoint;

            let mut game = set_up_game_with_player();
            game.place_linear_death_cube(WorldPoint::new(5.5, 4.5), vec2(1.0, 0.0));
            game.world_time = game.world_start_time;

            let json = game_state_json(&game, Some("test"));
            let dir = std::env::temp_dir().join(format!(
                "widgetmancer_snapshot_determinism_{}",
                std::process::id()
            ));
            std::fs::create_dir_all(&dir).expect("create temp snapshot dir");
            std::fs::write(dir.join("game_state.json"), json).expect("write game_state.json");

            let first = render_snapshot_headless(&dir).expect("first render");
            let second = render_snapshot_headless(&dir).expect("second render");
            std::fs::remove_dir_all(&dir).ok();

            assert_eq!(first, second);
        }

        #[test]
        fn explain_screen_cell_reports_fov_depth_and_final_glyph() {
            let mut game = set_up_game_with_player();
            game.set_up_simple_portal_map();
            game.draw_headless_at_duration_from_start(Duration::ZERO);

            // Explain the player's own buffer square.
            let left_cell = game
                .graphics()
                .screen
                .world_square_to_left_screen_buffer_character_square(game.player_square());
            let report =
                game.explain_screen_cell((left_cell.x / 2) as usize, left_cell.y as usize);

            assert!(report.contains("final:"), "{report}");
            assert!(report.contains("depth 0"), "{report}");
            assert!(report.contains("fov visibilities:"), "{report}");
        }

        fn write_loaded_temp_snapshot(game: &Game, tag: &str) -> PathBuf {
            let json = game_state_json(game, Some("test"));
            let dir = std::env::temp_dir().join(format!(
                "widgetmancer_{tag}_{}",
                std::process::id()
            ));
            std::fs::create_dir_all(&dir).expect("create temp snapshot dir");
            std::fs::write(dir.join("game_state.json"), json).expect("write game_state.json");
            dir
        }

        #[test]
        fn screen_explain_reports_a_cell_and_its_visibilities() {
            let mut game = set_up_game_with_player();
            game.set_up_simple_portal_map();
            game.world_time = game.world_start_time;
            let dir = write_loaded_temp_snapshot(&game, "screen_explain_cell");

            let player = game.player_square();
            let cell = game
                .graphics()
                .screen
                .world_square_to_left_screen_buffer_character_square(player);
            let sx = (cell.x / 2) as usize;
            let options = ScreenExplainOptions {
                region: Some((sx, cell.y as usize, sx, cell.y as usize)),
                only_visible: false,
            };
            let report = screen_explain(&dir, &options).expect("screen explain");
            std::fs::remove_dir_all(&dir).ok();

            let lines: Vec<&str> = report.lines().collect();
            assert!(lines[0].starts_with("# sx"), "{report}");
            assert_eq!(lines.len(), 2, "header plus one cell:\n{report}");
            assert!(lines[1].contains("char="), "{report}");
            assert!(lines[1].contains("d0 abs("), "{report}");
            assert!(lines[1].contains("vis=1"), "{report}");
        }

        #[test]
        fn screen_explain_only_visible_skips_empty_cells() {
            let mut game = set_up_game_with_player();
            game.set_up_simple_portal_map();
            game.world_time = game.world_start_time;
            let dir = write_loaded_temp_snapshot(&game, "screen_explain_filter");

            let region = Some((0, 0, 20, 20));
            let all = screen_explain(
                &dir,
                &ScreenExplainOptions {
                    region,
                    only_visible: false,
                },
            )
            .expect("all cells");
            let visible = screen_explain(
                &dir,
                &ScreenExplainOptions {
                    region,
                    only_visible: true,
                },
            )
            .expect("visible cells");
            std::fs::remove_dir_all(&dir).ok();

            assert!(
                visible.lines().count() < all.lines().count(),
                "only-visible should drop empty cells"
            );
        }

        /// `--no-portal-tint` must remove the red wash entirely; the default
        /// render must still contain it. This is the toggle's reason to exist:
        /// it isolates the portal-depth tint from the rest of the render.
        #[test]
        fn no_portal_tint_removes_reddish_backgrounds() {
            use euclid::point2;

            // A portal whose mouth is visible to the player (as in
            // `test_portals_tint_views`), so a depth-1 view is actually tinted.
            let mut game = set_up_10x10_game();
            game.place_player(point2(3, 3));
            game.place_offset_rightward_double_sided_two_way_portal(
                game.player_square(),
                utility::STEP_UP * 5,
            );            game.world_time = game.world_start_time;
            let dir = write_loaded_temp_snapshot(&game, "no_portal_tint");

            let tinted = parse_screen_text(&render_snapshot_headless(&dir).expect("default render"))
                .expect("parse default");
            let plain = parse_screen_text(
                &render_snapshot_headless_with(
                    &dir,
                    &RenderToggles {
                        tint_portals: false,
                        ..RenderToggles::default()
                    },
                )
                .expect("no-tint render"),
            )
            .expect("parse no-tint");
            std::fs::remove_dir_all(&dir).ok();

            let is_red =
                |cell: &Cell| cell.bg.r > cell.bg.g + 8 && cell.bg.r > cell.bg.b + 8 && cell.bg.r > 8;
            assert!(
                tinted.iter().flatten().any(is_red),
                "expected a red-tinted portal cell by default"
            );
            assert!(
                !plain.iter().flatten().any(is_red),
                "no-portal-tint should leave no reddish background"
            );
        }

        /// Disabling the raised-terrain forward pass must change the render:
        /// it falls back to the legacy inverse composite, which is the whole
        /// point of the toggle.
        #[test]
        fn terrain_forward_pass_toggle_changes_a_raised_render() {
            use euclid::point2;

            let mut game = set_up_game_with_player();
            game.fill_column(point2(1, 1), 3);
            game.world_time = game.world_start_time;
            let dir = write_loaded_temp_snapshot(&game, "terrain_pass_toggle");

            let default = render_snapshot_headless(&dir).expect("default render");
            let no_pass = render_snapshot_headless_with(
                &dir,
                &RenderToggles {
                    terrain_forward_pass: false,
                    ..RenderToggles::default()
                },
            )
            .expect("no-pass render");
            std::fs::remove_dir_all(&dir).ok();

            assert_ne!(
                default, no_pass,
                "no-terrain-pass should fall back to the inverse composite"
            );
        }

        #[test]
        fn top_down_toggle_removes_column_sides() {
            use euclid::point2;

            let mut game = set_up_game_with_player();
            game.fill_column(point2(6, 5), 3);
            game.world_time = game.world_start_time;
            let dir = write_loaded_temp_snapshot(&game, "top_down_toggle");

            let default = parse_screen_text(&render_snapshot_headless(&dir).expect("default render"))
                .expect("parse default");
            let top_down = parse_screen_text(
                &render_snapshot_headless_with(
                    &dir,
                    &RenderToggles {
                        top_down_view: true,
                        ..RenderToggles::default()
                    },
                )
                .expect("top-down render"),
            )
            .expect("parse top-down");
            std::fs::remove_dir_all(&dir).ok();

            assert!(
                default.iter().flatten().any(|cell| cell.character == '▒'),
                "default raised render should contain column side walls"
            );
            assert!(
                !top_down.iter().flatten().any(|cell| cell.character == '▒'),
                "top-down view should not draw column sides"
            );
        }

        #[test]
        fn fov_shadows_toggle_reveals_cells_behind_a_blocker() {
            use euclid::point2;

            let mut game = set_up_10x10_game();
            game.place_player(point2(5, 5));
            game.place_block(point2(5, 4));
            let behind_block = point2(5, 3);
            game.world_time = game.world_start_time;
            let dir = write_loaded_temp_snapshot(&game, "fov_shadows_toggle");

            let blocked = render_snapshot_headless(&dir).expect("default render");
            let revealed = render_snapshot_headless_with(
                &dir,
                &RenderToggles {
                    fov_shadows: false,
                    ..RenderToggles::default()
                },
            )
            .expect("no-shadows render");
            std::fs::remove_dir_all(&dir).ok();

            assert_ne!(blocked, revealed, "shadow toggle should change the render");
            let mut check = set_up_10x10_game();
            check.place_player(point2(5, 5));
            check.place_block(point2(5, 4));
            assert!(!check.square_is_fully_visible_to_player(behind_block));
            check.set_fov_shadows_enabled(false);
            assert!(check.square_is_fully_visible_to_player(behind_block));
        }

        /// Issue 0026: a portal sub-view that resolves to *void* must not paint
        /// its cube side over a directly-visible cube. Root cause: the forward
        /// pass's wall gate compared the deepest visibility's frame, but the flat
        /// composite paints the topmost visibility *with a drawable*, so a
        /// void portal frame still let its column draw where a shallower frame
        /// (here the direct cube) was actually shown.
        #[test]
        fn portal_void_wall_does_not_overpaint_a_direct_cube() {
            let dir = snapshots_dir().join("0026").join("snapshot");
            if !dir.join("game_state.json").exists() {
                return;
            }
            let rendered = render_snapshot_headless(&dir).expect("render issue 0026");
            let grid = parse_screen_text(&rendered).expect("parse render");
            // Flagged region 1 is `world(16,28)` at screen square (44, 21); the
            // portal sub-view of void used to overwrite the direct cube top there
            // with a wall (`▒`).
            let cell = grid[21][2 * 44].character;
            assert_ne!(
                cell, '▒',
                "a portal view of void painted a wall over the direct cube at (44,21)"
            );
        }

        #[test]
        fn portal_view_of_an_on_board_gap_is_tinted() {
            // Issue 0026 region 2: an on-board gap (a missing column) seen
            // through a portal used to render as a black hole in the aperture.
            // The portal-depth tint must wash the whole opening, gap included.
            let dir = snapshots_dir().join("0026").join("snapshot");
            if !dir.join("game_state.json").exists() {
                return;
            }
            let rendered = render_snapshot_headless(&dir).expect("render issue 0026");
            let grid = parse_screen_text(&rendered).expect("parse render");
            // Region 2 is `world(14,36)..(15,44)` at screen (42,5)..(43,13); a
            // sample cell at (42,5) is an on-board void square seen through the
            // portal.
            let cell = &grid[5][2 * 42];
            assert!(
                cell.bg.r > cell.bg.g && cell.bg.r > cell.bg.b && cell.bg.r > 0,
                "on-board portal gap at (42,5) should be red-tinted, got {:?}",
                cell.bg
            );
        }

        #[test]
        fn minimize_errors_on_out_of_bounds_cell() {
            let game = set_up_game_with_player();
            let json = game_state_json(&game, Some("test"));
            let dir = std::env::temp_dir().join(format!(
                "widgetmancer_minimize_none_{}",
                std::process::id()
            ));
            std::fs::create_dir_all(&dir).expect("create temp dir");
            std::fs::write(dir.join("game_state.json"), json).expect("write snapshot");

            let result = minimize_snapshot(&dir, 0, 999, &dir.join("min.json"));
            std::fs::remove_dir_all(&dir).ok();

            assert!(result.is_err(), "expected out-of-bounds error, got {result:?}");
        }

        #[test]
        fn derive_anchor_captures_fully_visible_cell() {
            let mut game = set_up_game_with_player();
            game.draw_headless_at_duration_from_start(Duration::ZERO);
            // Open board, no portals: the player's cell is fully visible, and is
            // still anchorable by its rendered appearance.
            let cell = game
                .graphics()
                .screen
                .world_square_to_left_screen_buffer_character_square(game.player_square());
            let anchor =
                derive_artifact_anchor(&game, (cell.x / 2) as usize, cell.y as usize).expect("anchor");
            assert!(anchor.visibility.is_none());
            assert_eq!(anchor.relative_square, utility::WorldStep::new(0, 0));
        }

        #[test]
        fn minimize_writes_screen_txt_next_to_the_json() {
            use euclid::vec2;

            let mut game = set_up_game_with_player();
            let player = game.player_square();
            // A zero-velocity death cube overlapping the player's own square
            // makes the player's cell appearance an anchorable artifact.
            game.place_linear_death_cube(player.to_f32() + vec2(0.3, 0.0), vec2(0.0, 0.0));
            game.world_time = game.world_start_time;
            let json = game_state_json(&game, Some("test"));

            let dir = std::env::temp_dir().join(format!(
                "widgetmancer_minimize_screen_{}",
                std::process::id()
            ));
            std::fs::create_dir_all(&dir).expect("create temp dir");
            std::fs::write(dir.join("game_state.json"), json).expect("write snapshot");

            let player_cell = game
                .graphics()
                .screen
                .world_square_to_left_screen_buffer_character_square(player);
            let out = dir.join("min.json");
            let result = minimize_snapshot(
                &dir,
                (player_cell.x / 2) as usize,
                player_cell.y as usize,
                &out,
            );

            let screen = dir.join("min").join("screen.txt");
            let game_state = dir.join("min").join("game_state.json");
            let screen_len = std::fs::metadata(&screen).map(|m| m.len()).unwrap_or(0);
            let state_exists = game_state.exists();
            std::fs::remove_dir_all(&dir).ok();

            assert!(result.is_ok(), "minimize failed: {result:?}");
            assert!(state_exists, "expected {}/game_state.json", dir.display());
            assert!(screen_len > 0, "expected a non-empty screen.txt");
        }

        #[test]
        fn screen_crop_candidate_bounds_artifact_with_margin() {
            use utility::coordinate_frame_conversions::WorldStep;

            let mut game = Game::new(200, 100, LogicalTime::ZERO);
            let mid = game.mid_square();
            game.place_player(mid);
            game.draw_headless_at_duration_from_start(Duration::ZERO);

            let anchor =
                anchor_for_relative_square(&game, WorldStep::new(15, 1)).expect("anchor");
            let (width, height) = screen_crop_candidate(&game, &anchor, 4);
            assert!(width < 200 && height < 100, "crop did not shrink: {width}x{height}");
            assert!(width >= 3 && height >= 3, "crop too small: {width}x{height}");
            // The artifact is 15 squares east, 1 row up: a short, wide window.
            assert!(height <= 13, "height should track the 1-row offset: {height}");
            // Widths must be even (one world square = two columns).
            assert_eq!(width % 2, 0, "crop width must be even: {width}");
        }

        #[test]
        fn review_step_formats_change_then_frame() {
            use utility::coordinate_frame_conversions::WorldStep;

            let mut game = set_up_game_with_player();
            game.draw_headless_at_duration_from_start(Duration::ZERO);
            let anchor =
                anchor_for_relative_square(&game, WorldStep::new(0, 0)).expect("anchor");

            let brief = format_review_step(2, "removed pieces[0]", &game, &anchor, false, false);
            assert!(brief.contains("--- step 2 — removed pieces[0]"), "{brief}");
            assert!(brief.contains("artifact preserved"), "{brief}");
            assert!(!brief.contains("explain ("), "{brief}");

            let verbose = format_review_step(2, "removed pieces[0]", &game, &anchor, true, false);
            assert!(verbose.contains("explain ("), "{verbose}");
        }

        #[test]
        fn region_classifier_uses_good_cutout_over_bad_precedence() {
            let make = |number: u32, bounds: [i32; 4], status: &str| GoldenRegion {
                number,
                bounds,
                status: status.to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            };
            let regions = [
                make(1, [0, 0, 4, 4], "bad"),
                make(0, [2, 2, 2, 2], "good"),
            ];
            assert_eq!(classify_screen_square(&regions, 5, 5), DiffClass::Gated);
            assert_eq!(classify_screen_square(&regions, 0, 0), DiffClass::KnownBad);
            assert_eq!(classify_screen_square(&regions, 1, 1), DiffClass::KnownBad);
            assert_eq!(classify_screen_square(&regions, 2, 2), DiffClass::Gated);
            let cell = |ch: char| Cell {
                character: ch,
                fg: RGB8::new(255, 255, 255),
                bg: RGB8::new(0, 0, 0),
            };
            let diffs = vec![
                CellDiff { row: 0, col: 0, expected: cell('a'), actual: cell('b') },
                CellDiff { row: 1, col: 2, expected: cell('a'), actual: cell('b') },
                CellDiff { row: 2, col: 4, expected: cell('a'), actual: cell('b') },
            ];
            let breakdown = diff_breakdown(&regions, &diffs);
            assert_eq!(breakdown.gated, 1);
            assert_eq!(breakdown.known_bad, 2);
            assert_eq!(breakdown.ignored, 0);
            assert_eq!(breakdown.total(), 3);
        }

        #[test]
        fn invalid_regions_are_rejected_without_writing_approval() {
            let dir = std::env::temp_dir().join(format!(
                "golden-invalid-region-{}-{}",
                std::process::id(),
                std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .unwrap()
                    .as_nanos()
            ));
            std::fs::create_dir_all(&dir).unwrap();
            std::fs::write(dir.join("screen.txt"), "screen").unwrap();
            let bad_status = GoldenRegion {
                number: 1,
                bounds: [0, 0, 1, 1],
                status: "maybe".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            };
            assert!(record_snapshot_approval_with_regions(&dir, "t", "", &[bad_status]).is_err());
            assert!(!dir.join("approval.json").exists());
            let unordered = GoldenRegion {
                number: 1,
                bounds: [2, 2, 1, 1],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            };
            assert!(record_snapshot_approval_with_regions(&dir, "t", "", &[unordered]).is_err());
            assert!(!dir.join("approval.json").exists());
            let negative = GoldenRegion {
                number: 1,
                bounds: [-1, 0, 1, 1],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            };
            assert!(record_snapshot_approval_with_regions(&dir, "t", "", &[negative]).is_err());
            assert!(!dir.join("approval.json").exists());
            let _ = std::fs::remove_dir_all(&dir);
        }

        #[test]
        fn golden_region_numbers_round_trip_with_legacy_fallback() {
            let region = GoldenRegion {
                number: 7,
                bounds: [1, 2, 3, 4],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            };
            let json = region.json();
            assert_eq!(json["number"], 7);
            assert_eq!(GoldenRegion::from_json(&json).unwrap(), region);

            let legacy = serde_json::json!({
                "regions": [
                    {"bounds": [0, 0, 1, 1], "status": "bad"},
                    {"bounds": [2, 2, 3, 3], "status": "ignore"}
                ]
            });
            let parsed = approval_regions(&legacy);
            assert_eq!(parsed.iter().map(|r| r.number).collect::<Vec<_>>(), vec![1, 2]);

            let dir = std::env::temp_dir().join(format!(
                "golden-region-numbers-{}-{}",
                std::process::id(),
                std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .unwrap()
                    .as_nanos()
            ));
            std::fs::create_dir_all(&dir).unwrap();
            std::fs::write(dir.join("approval.json"), r#"{"approvals": [
                {"regions": [{"number": 2, "bounds": [0,0,1,1], "status": "bad"}]},
                {"regions": [{"bounds": [0,0,1,1], "status": "bad"}]}
            ]}"#).unwrap();
            assert_eq!(max_region_number(&dir), 2);
            let _ = std::fs::remove_dir_all(&dir);
        }

        #[test]
        fn reapproving_unchanged_snapshot_does_not_append_duplicate_entry() {
            let dir = std::env::temp_dir().join(format!(
                "golden-reapprove-{}-{}",
                std::process::id(),
                std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .unwrap()
                    .as_nanos()
            ));
            std::fs::create_dir_all(&dir).unwrap();
            std::fs::write(dir.join("screen.txt"), "view").unwrap();
            record_snapshot_approval(&dir, "tester", "keep this note").unwrap();
            record_snapshot_approval(&dir, "tester", "keep this note").unwrap();
            let entries = approval_entries(&dir);
            assert_eq!(entries.len(), 1, "identical re-approval must be a no-op");
            assert_eq!(entries[0]["note"], "keep this note");
            // An unchanged re-approval on a later day is still a no-op.
            let mut manifest: serde_json::Value =
                serde_json::from_str(&std::fs::read_to_string(dir.join("approval.json")).unwrap())
                    .unwrap();
            manifest["approvals"][0]["approved_at"] = serde_json::json!("2000-01-01");
            std::fs::write(
                dir.join("approval.json"),
                serde_json::to_string_pretty(&manifest).unwrap() + "\n",
            )
            .unwrap();
            record_snapshot_approval(&dir, "tester", "keep this note").unwrap();
            let entries = approval_entries(&dir);
            assert_eq!(entries.len(), 1, "later-day re-approval must be a no-op");
            // A changed note or region still records a new approval.
            record_snapshot_approval(&dir, "tester", "updated note").unwrap();
            let entries = approval_entries(&dir);
            assert_eq!(entries.len(), 2);
            assert_eq!(entries[1]["note"], "updated note");
            let _ = std::fs::remove_dir_all(&dir);
        }

        #[test]
        fn verified_issue_respects_approved_bad_regions() {
            use euclid::point2;
            use utility::STEP_RIGHT;

            let mut game = set_up_game_with_player();
            game.world_time = game.world_start_time;
            let dir = write_loaded_temp_snapshot(&game, "region_verify");
            bless_snapshot(&dir).expect("bless candidate");

            // A valid, distinct pre-fix render.
            let mut other = set_up_10x10_game();
            other.place_player(point2(3, 3));
            other.world_time = other.world_start_time;
            let other_dir = write_loaded_temp_snapshot(&other, "region_verify_pre");
            let pre = render_snapshot_headless(&other_dir).expect("pre-fix render");
            std::fs::write(dir.join("screen.pre-fix.txt"), pre).unwrap();
            std::fs::remove_dir_all(&other_dir).ok();

            // Changing the state makes the current render differ from the
            // approved copy.
            game.place_block(game.player_square() + STEP_RIGHT);
            game.world_time = game.world_start_time;
            std::fs::write(
                dir.join("game_state.json"),
                game_state_json(&game, Some("test")),
            )
            .unwrap();

            let full = GoldenRegion {
                number: 1,
                bounds: [0, 0, 1000, 1000],
                status: "bad".to_string(),
                note: Some("known".to_string()),
                linked_snapshot: None,
                reason: None,
            };
            record_snapshot_approval_with_regions(&dir, "tester", "", &[full]).unwrap();
            let out = verify_issues(&[dir.clone()]).expect("known-bad diffs are exempt");
            assert!(out.contains("known-bad"), "{out}");

            // A region that does not cover the changed area cannot exempt it.
            let unrelated = GoldenRegion {
                number: 1,
                bounds: [0, 0, 0, 0],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            };
            record_snapshot_approval_with_regions(&dir, "tester", "", &[unrelated]).unwrap();
            assert!(verify_issues(&[dir.clone()]).is_err());
            std::fs::remove_dir_all(&dir).ok();
        }
    }
}

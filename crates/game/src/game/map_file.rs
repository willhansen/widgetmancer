//! JSON map definitions: an ordered list of setup operations applied to a
//! `Game`, plus its board size and player start. Unlike a snapshot (which
//! records exact state), a map file is a *recipe* — maps own their board size
//! and are independent of the terminal.
//!
//! Files live in the repo's `maps/` directory as `<name>.json` and are selected
//! with `--map <name>` (see `set_up_map_by_name`).

use std::path::PathBuf;

use euclid::point2;
use rgb::RGB8;
use serde::Deserialize;

use utility::coordinate_frame_conversions::{GridExtent, WorldSquare, WorldStep, WorldVoxel};
use utility::{SquareWithOrthogonalDir, STEP_DOWN, STEP_LEFT, STEP_RIGHT, STEP_UP};

use super::{Game, VoxelMaterial, Widget, FLOOR_LAYER_Z};

/// Side length of a `space-cubes` cube, in world squares (the demo's constant).
const CUBE_SIZE: i32 = 10;

/// Warm ledge tints, approximating the demo's standoff ramp (amber → orange →
/// crimson → violet). Index 0 is reserved for the innermost ring.
const LEDGE_RAMP: [RGB8; 4] = [
    RGB8::new(240, 176, 64),
    RGB8::new(232, 120, 44),
    RGB8::new(214, 64, 72),
    RGB8::new(176, 64, 156),
];

/// The repo's `maps/` directory, anchored to the crate manifest.
pub fn maps_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../maps")
}

/// Load `maps/<name>.json`, if it exists and parses.
pub fn load_map_file(name: &str) -> Option<MapFile> {
    let path = maps_dir().join(format!("{name}.json"));
    let contents = std::fs::read_to_string(&path).ok()?;
    match serde_json::from_str(&contents) {
        Ok(map) => Some(map),
        Err(error) => panic!("Could not parse map file {}: {error}", path.display()),
    }
}

/// A map recipe.
#[derive(Deserialize, Debug, Clone)]
pub struct MapFile {
    /// The board's [width, height] in squares. Independent of the terminal.
    pub board: Option<[u32; 2]>,
    /// Remove the default full-board floor before running `ops`, for maps with
    /// real void gaps.
    #[serde(default)]
    pub clear_floor: bool,
    #[serde(default)]
    pub ops: Vec<MapOp>,
    /// Optional player sight radius for this map.
    pub sight_radius: Option<u32>,
    /// Player start square; applied after `ops` so it sees the built terrain.
    pub player: Option<[i32; 2]>,
    /// Optional player facing; defaults to the usual left-facing start.
    pub facing: Option<MapDir>,
}

/// One setup operation. `{"op": "cuboid", ...}`.
#[derive(Deserialize, Debug, Clone)]
#[serde(tag = "op", rename_all = "snake_case")]
pub enum MapOp {
    FillFloorRect { x: i32, y: i32, width: i32, height: i32 },
    ClearFloor,
    Cuboid { x: i32, y: i32, z: i32, width: i32, depth: i32, height: i32, tint: Option<[u8; 3]> },
    Column { x: i32, y: i32, height: u32, tint: Option<[u8; 3]> },
    Voxel { x: i32, y: i32, z: i32, tint: Option<[u8; 3]> },
    /// A ramp tile spanning lower altitude `z` to upper altitude `z + 1`.
    /// Like `voxel`, it places the solid voxel at `z`; `width`/`depth` default
    /// to a single square so a run can be declared in one op.
    Ramp {
        x: i32,
        y: i32,
        z: i32,
        #[serde(default = "default_one")]
        width: i32,
        #[serde(default = "default_one")]
        depth: i32,
        tint: Option<[u8; 3]>,
    },
    /// The demo's cube side platforms (south staircase + east/west ledges),
    /// anchored at the cube's lower-left `(x, y)`.
    CubeSidePlatforms { x: i32, y: i32 },
    /// A two-way, double-sided portal: entering `entrance` moving
    /// `entrance_dir` emerges at `exit` moving `exit_dir`, and the reverse
    /// faces exist too (see `Game::place_double_sided_two_way_portal`).
    DoubleSidedTwoWayPortal {
        entrance: [i32; 2],
        entrance_dir: MapDir,
        exit: [i32; 2],
        exit_dir: MapDir,
        #[serde(default)]
        entrance_z: Option<i32>,
        #[serde(default)]
        exit_z: Option<i32>,
    },
    /// A stationary death-cube turret.
    DeathTurret { x: i32, y: i32 },
    /// A pushable numbered widget. Values 1-10 are preferred (see `Widget::new`).
    Widget { x: i32, y: i32, value: u32 },
    /// A conveyor belt that carries whatever is on the square in `dir` each
    /// movement period. `speed` multiplies the default belt speed (1.0 =
    /// default), per square, so a run can ramp and separate belts can differ.
    ConveyorBelt {
        x: i32,
        y: i32,
        dir: MapDir,
        #[serde(default)]
        speed: Option<f32>,
    },
}

fn default_one() -> i32 {
    1
}

/// A world-space orthogonal direction, named as it reads on screen. `up` is
/// `+y` in world squares.
#[derive(Deserialize, Debug, Clone, Copy)]
#[serde(rename_all = "snake_case")]
pub enum MapDir {
    Up,
    Down,
    Left,
    Right,
}

impl MapDir {
    fn to_step(self) -> WorldStep {
        match self {
            MapDir::Up => STEP_UP,
            MapDir::Down => STEP_DOWN,
            MapDir::Left => STEP_LEFT,
            MapDir::Right => STEP_RIGHT,
        }
    }
}

fn tint_of(tint: Option<[u8; 3]>) -> Option<RGB8> {
    tint.map(|[r, g, b]| RGB8::new(r, g, b))
}

impl Game {
    /// Apply a map recipe: set the grid extent, optionally clear the default
    /// floor, run the ops in order, then place the player.
    pub fn apply_map_file(&mut self, map: &MapFile) {
        if let Some([width, height]) = map.board {
            // Recipes own their extent; derive the default floor from it rather
            // than inheriting the terminal-sized floor from `Game::new`.
            self.seed_floor_for_extent(GridExtent::new(width, height));
        }
        if map.clear_floor {
            self.terrain.clear_floor();
        }
        if let Some(radius) = map.sight_radius {
            self.set_player_sight_radius(radius);
        }
        for op in &map.ops {
            self.apply_map_op(op);
        }
        if let Some([x, y]) = map.player {
            match map.facing {
                Some(facing) => {
                    self.place_player_with_direction(point2(x, y), facing.to_step())
                }
                None => self.place_player(point2(x, y)),
            }
        }
    }

    fn apply_map_op(&mut self, op: &MapOp) {
        match *op {
            MapOp::FillFloorRect { x, y, width, height } => {
                for yy in y..y + height {
                    for xx in x..x + width {
                        self.place_voxel(WorldVoxel::new(xx, yy, FLOOR_LAYER_Z));
                    }
                }
            }
            MapOp::ClearFloor => self.terrain.clear_floor(),
            MapOp::Cuboid { x, y, z, width, depth, height, tint } => {
                for zz in z..z + height {
                    for yy in y..y + depth {
                        for xx in x..x + width {
                            self.place_voxel(WorldVoxel::new(xx, yy, zz));
                        }
                    }
                }
                if let Some(tint) = tint_of(tint) {
                    for yy in y..y + depth {
                        for xx in x..x + width {
                            self.set_voxel_material(
                                point2(xx, yy),
                                VoxelMaterial::Tint(tint),
                            );
                        }
                    }
                }
            }
            MapOp::Column { x, y, height, tint } => {
                let square = point2(x, y);
                match tint_of(tint) {
                    Some(tint) => self.fill_column_with_material(
                        square,
                        height,
                        VoxelMaterial::Tint(tint),
                    ),
                    None => self.fill_column(square, height),
                }
            }
            MapOp::Voxel { x, y, z, tint } => {
                self.place_voxel(WorldVoxel::new(x, y, z));
                if let Some(tint) = tint_of(tint) {
                    self.set_voxel_material(point2(x, y), VoxelMaterial::Tint(tint));
                }
            }
            MapOp::Ramp { x, y, z, width, depth, tint } => {
                for yy in y..y + depth {
                    for xx in x..x + width {
                        self.place_ramp(point2(xx, yy), z);
                        if let Some(tint) = tint_of(tint) {
                            self.set_voxel_material(
                                point2(xx, yy),
                                VoxelMaterial::Tint(tint),
                            );
                        }
                    }
                }
            }
            MapOp::CubeSidePlatforms { x, y } => self.place_cube_side_platforms(point2(x, y)),
            MapOp::DoubleSidedTwoWayPortal {
                entrance,
                entrance_dir,
                exit,
                exit_dir,
                entrance_z,
                exit_z,
            } => self.place_double_sided_two_way_portal_with_elevations(
                SquareWithOrthogonalDir::from_square_and_worldstep(
                    point2(entrance[0], entrance[1]),
                    entrance_dir.to_step(),
                ),
                SquareWithOrthogonalDir::from_square_and_worldstep(
                    point2(exit[0], exit[1]),
                    exit_dir.to_step(),
                ),
                entrance_z,
                exit_z,
            ),
            MapOp::DeathTurret { x, y } => self.place_death_turret(point2(x, y)),
            MapOp::Widget { x, y, value } => {
                self.place_widget(Widget::new(value), point2(x, y))
            }
            MapOp::ConveyorBelt { x, y, dir, speed } => {
                let square = point2(x, y);
                let step = dir.to_step();
                match speed {
                    Some(speed) => self.place_conveyor_belt_with_speed(square, step, speed),
                    None => self.place_conveyor_belt(square, step),
                }
            }
        }
    }

    /// The demo's per-cube side platforms: a descending south staircase and
    /// east/west ledges, as thin single-voxel slabs. Warm tints approximate the
    /// demo's standoff ramp.
    fn place_cube_side_platforms(&mut self, origin: WorldSquare) {
        let (cx, cy) = (origin.x, origin.y);
        // South staircase: (dy south of the south edge, x start offset, slab z).
        for (dy, x_start, z) in [(1, 3, 7), (2, 4, 5), (3, 5, 3), (4, 6, 1)] {
            let tint = LEDGE_RAMP[(dy - 1) as usize];
            let y = cy - dy;
            for x in cx + x_start..cx + x_start + 3 {
                self.place_voxel(WorldVoxel::new(x, y, z));
                self.set_voxel_material(point2(x, y), VoxelMaterial::Tint(tint));
            }
        }
        // East and west pairs: (offset from the face, y start, slab z, x length).
        for (offset, y_start, z, length) in [(0, 2, 6, 3), (1, 3, 3, 3)] {
            let tint = LEDGE_RAMP[offset as usize];
            let east_start = cx + CUBE_SIZE + offset;
            let west_start = cx - 1 - offset - (length - 1);
            for step in 0..length {
                for y in cy + y_start..cy + y_start + 5 {
                    for x in [east_start + step, west_start + step] {
                        self.place_voxel(WorldVoxel::new(x, y, z));
                        self.set_voxel_material(point2(x, y), VoxelMaterial::Tint(tint));
                    }
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::game::{ConveyorBelt, CONVEYOR_BELT_MOVEMENT_PERIOD};
    use euclid::point2;

    #[test]
    fn map_file_parses_and_applies_ops() {
        let json = r#"{
            "board": [10, 10],
            "clear_floor": true,
            "ops": [
                { "op": "column", "x": 2, "y": 2, "height": 3 },
                { "op": "voxel", "x": 4, "y": 4, "z": 6 },
                { "op": "widget", "x": 5, "y": 5, "value": 4 },
                { "op": "conveyor_belt", "x": 6, "y": 5, "dir": "right" },
                { "op": "conveyor_belt", "x": 7, "y": 5, "dir": "up", "speed": 2.0 }
            ],
            "player": [2, 2]
        }"#;
        let map: MapFile = serde_json::from_str(json).expect("parse map");
        let mut game = Game::new(20, 10, crate::LogicalTime::ZERO);
        game.apply_map_file(&map);

        assert_eq!(game.grid_extent(), GridExtent::new(10, 10));
        assert_eq!(game.surface_at(point2(2, 2)), Some(3));
        assert_eq!(game.surface_at(point2(4, 4)), Some(7), "floating voxel");
        assert_eq!(game.surface_at(point2(0, 0)), None, "floor cleared");
        assert_eq!(game.player_square(), point2(2, 2));
        assert!(game.widgets.contains_key(&point2(5, 5)), "widget placed");
        assert_eq!(
            game.floor_features.conveyor_belts.get(&point2(6, 5)),
            Some(&ConveyorBelt::with_default_period(STEP_RIGHT.into())),
            "default-speed belt placed"
        );
        assert_eq!(
            game.floor_features.conveyor_belts.get(&point2(7, 5)),
            Some(&ConveyorBelt::new(
                STEP_UP.into(),
                CONVEYOR_BELT_MOVEMENT_PERIOD.div_f32(2.0)
            )),
            "belt speed multiplier shortens its period"
        );
    }

    #[test]
    fn ramp_op_places_ramp_tiles_and_defaults_to_one_square() {
        let json = r#"{
            "board": [10, 10],
            "clear_floor": true,
            "ops": [
                { "op": "column", "x": 1, "y": 1, "height": 2 },
                { "op": "ramp", "x": 1, "y": 1, "z": 1 },
                { "op": "cuboid", "x": 2, "y": 2, "z": 0, "width": 2, "depth": 2, "height": 1 },
                { "op": "ramp", "x": 2, "y": 2, "z": 1, "width": 2, "depth": 2 }
            ],
            "player": [1, 1]
        }"#;
        let map: MapFile = serde_json::from_str(json).expect("parse map");
        let mut game = Game::new(20, 10, crate::LogicalTime::ZERO);
        game.apply_map_file(&map);

        assert_eq!(game.ramp_at(point2(1, 1)), Some(1));
        assert_eq!(game.surface_at(point2(1, 1)), Some(1));
        assert_eq!(game.ramp_at(point2(2, 2)), Some(1));
        assert_eq!(game.ramp_at(point2(3, 3)), Some(1), "rect fills width/depth");
        assert_eq!(game.ramp_at(point2(4, 2)), None, "outside rect");
        assert_eq!(game.ramp_at(point2(2, 4)), None, "outside rect");
        assert_eq!(game.player_square(), point2(1, 1));
    }

    #[test]
    fn space_cubes_file_has_the_demo_layout() {
        // Skip silently if the file is absent (e.g. a packaged build).
        let Some(map) = load_map_file("space-cubes") else {
            return;
        };
        assert_eq!(map.board, Some([42, 38]));
        assert!(map.clear_floor);
        assert_eq!(map.player, Some([9, 9]));
    }
}

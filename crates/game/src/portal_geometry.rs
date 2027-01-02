use std::collections::{HashMap, HashSet};

use derive_more::Constructor;
use euclid::{point2, Angle};
use getset::CopyGetters;
use ntest::assert_false;

use utility::{
    angle_interval::AngleInterval,
    coordinate_frame_conversions::{StepSet, WorldMove, WorldPoint, WorldSquare, WorldStep},
};
use utility::{
    better_angle_from_x_axis, first_inside_square_face_hit_by_ray, naive_ray_endpoint, revolve_square,
    rotated_n_quarter_turns_counter_clockwise, unit_vector_from_angle, Octant,
    QuarterTurnsAnticlockwise, SquareWithKingDir, SquareWithOrthogonalDir, WorldLine, STEP_RIGHT,
};

/// Defense against degenerate portal chains (an exit face lying exactly on
/// another entrance face could produce zero-length crossings forever).
const MAX_PORTAL_CROSSINGS_PER_MOVE: u32 = 16;

/// Nudge past a portal face that would bounce the mover straight back the
/// way it came — the two-way reverse twins registered exactly on a portal's
/// emergence plane. Mirrors the draw-back epsilon rays already use.
const ANTI_BOUNCE_NUDGE: f32 = 0.001;

#[derive(Hash, Clone, Copy, Debug)]
pub struct RigidTransform {
    start_pose: SquareWithOrthogonalDir,
    end_pose: SquareWithOrthogonalDir,
}

impl RigidTransform {
    pub fn from_start_and_end_poses(
        start: SquareWithOrthogonalDir,
        end: SquareWithOrthogonalDir,
    ) -> Self {
        RigidTransform {
            start_pose: start,
            end_pose: end,
        }
    }
    pub fn translation(&self) -> WorldStep {
        (self.end_pose - self.start_pose).stepp()
    }
    pub fn rotation(&self) -> QuarterTurnsAnticlockwise {
        (self.end_pose - self.start_pose).rotation()
    }
    pub fn transform_pose(&self, pose: SquareWithOrthogonalDir) -> SquareWithOrthogonalDir {
        let end_square = revolve_square(pose.square(), self.start_pose.square(), self.rotation())
            + self.translation();

        let end_direction = self.rotation().rotate_vector(pose.direction().step());

        SquareWithOrthogonalDir::from_square_and_step(end_square, end_direction)
    }
    pub fn transform_octant(&self, octant: Octant) -> Octant {
        octant.with_n_quarter_turns_anticlockwise(self.rotation())
    }
    pub fn transform_arc(&self, arc: AngleInterval) -> AngleInterval {
        arc.rotated_quarter_turns(self.rotation())
    }
    pub fn rotate_step(&self, step: WorldStep) -> WorldStep {
        self.rotation().rotate_vector(step)
    }
    pub fn rotate_steps(&self, steps: &StepSet) -> StepSet {
        steps
            .iter()
            .map(|&step: &WorldStep| self.rotation().rotate_vector(step))
            .collect()
    }
    pub fn transform_ray(
        &self,
        ray_start: WorldPoint,
        ray_direction: Angle<f32>,
    ) -> (WorldPoint, Angle<f32>) {
        let ray_start_relative_to_tf_start = ray_start - self.start_pose.square().to_f32();
        let dist_from_tf_start = ray_start_relative_to_tf_start.length();
        let start_tf_angle = better_angle_from_x_axis(self.start_pose.direction().step().to_f32());

        let ray_angle_from_tf_start = start_tf_angle.angle_to(ray_direction);
        let end_tf_angle = better_angle_from_x_axis(self.end_pose.direction().step().to_f32());

        let new_ray_direction = end_tf_angle + ray_angle_from_tf_start;

        let new_ray_start = if dist_from_tf_start == 0.0 {
            self.end_pose.square().to_f32()
        } else {
            let tf_start_point = self.start_pose.direction().step().to_f32();
            let position_angle_from_tf_start =
                tf_start_point.angle_to(ray_start_relative_to_tf_start);

            let position_angle_from_tf_end = end_tf_angle + position_angle_from_tf_start;

            self.end_pose.square().to_f32()
                + unit_vector_from_angle(position_angle_from_tf_end).cast_unit()
                    * dist_from_tf_start
        };

        (new_ray_start, new_ray_direction)
    }
}

impl PartialEq for RigidTransform {
    fn eq(&self, other: &Self) -> bool {
        self.transform_pose(other.start_pose) == other.end_pose
    }
}

impl Eq for RigidTransform {}

impl Default for RigidTransform {
    fn default() -> Self {
        RigidTransform::from_start_and_end_poses(
            SquareWithOrthogonalDir::from_square_and_step(point2(0, 0), STEP_RIGHT),
            SquareWithOrthogonalDir::from_square_and_step(point2(0, 0), STEP_RIGHT),
        )
    }
}

#[derive(Hash, Eq, PartialEq, Clone, Copy, Debug, CopyGetters)]
#[get_copy = "pub"]
pub struct Portal {
    entrance: SquareWithOrthogonalDir,
    exit: SquareWithOrthogonalDir,
    entrance_elevation: i32,
    exit_elevation: i32,
}

impl Portal {
    pub fn new(entrance: SquareWithOrthogonalDir, exit: SquareWithOrthogonalDir) -> Self {
        Self::with_elevations(entrance, exit, 0, 0)
    }

    pub fn with_elevations(
        entrance: SquareWithOrthogonalDir,
        exit: SquareWithOrthogonalDir,
        entrance_elevation: i32,
        exit_elevation: i32,
    ) -> Self {
        //assert!( *entrance.direction() == *exit.direction() || *entrance.direction() == -*exit.direction() );
        assert_ne!(exit, entrance.stepped());
        Portal {
            entrance,
            exit,
            entrance_elevation,
            exit_elevation,
        }
    }

    pub fn vertical_delta(&self) -> i32 {
        self.exit_elevation - self.entrance_elevation
    }
    pub fn get_transform(&self) -> RigidTransform {
        RigidTransform::from_start_and_end_poses(self.entrance, self.exit.stepped_back())
    }
    pub fn is_coherent_with(&self, other: &Portal) -> bool {
        self.get_transform() == other.get_transform()
    }
}

#[derive(Constructor, Default, Debug)]
pub struct PortalGeometry {
    portal_exits_by_entrance: HashMap<SquareWithOrthogonalDir, SquareWithOrthogonalDir>,
    portal_elevations_by_entrance: HashMap<SquareWithOrthogonalDir, (i32, i32)>,
}

impl PortalGeometry {
    pub fn from_entrances_and_reverse_entrances(
        entrances_and_reverse_entrances: HashMap<([i32; 2], i32), ([i32; 2], i32)>,
    ) -> Self {
        let portal_exits_by_entrance: HashMap<_, _> = entrances_and_reverse_entrances
            .into_iter()
            .map(|(entrance, reverse_entrance)| {
                (
                    SquareWithOrthogonalDir::from_square_and_turns(entrance.0.into(), QuarterTurnsAnticlockwise::new(entrance.1)),
                    SquareWithOrthogonalDir::from_square_and_turns(reverse_entrance.0.into(), QuarterTurnsAnticlockwise::new(reverse_entrance.1))
                        .reversed(),
                )
            })
            .collect();
        PortalGeometry {
            portal_elevations_by_entrance: portal_exits_by_entrance
                .keys()
                .map(|&entrance| (entrance, (0, 0)))
                .collect(),
            portal_exits_by_entrance,
        }
    }
    pub fn create_portal(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
    ) {
        self.create_portal_with_elevations(entrance_step, exit_step, 0, 0);
    }
    pub fn create_portal_with_elevations(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
        entrance_elevation: i32,
        exit_elevation: i32,
    ) {
        assert_false!(self.portal_exits_by_entrance.contains_key(&entrance_step));
        self.portal_exits_by_entrance
            .insert(entrance_step, exit_step);
        self.portal_elevations_by_entrance.insert(
            entrance_step,
            (entrance_elevation, exit_elevation),
        );
    }
    pub fn create_double_sided_one_way_portal(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
    ) {
        self.create_double_sided_one_way_portal_with_elevations(entrance_step, exit_step, 0, 0);
    }
    pub fn create_double_sided_one_way_portal_with_elevations(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
        entrance_elevation: i32,
        exit_elevation: i32,
    ) {
        self.create_portal_with_elevations(
            entrance_step,
            exit_step,
            entrance_elevation,
            exit_elevation,
        );
        self.create_portal_with_elevations(
            entrance_step.stepped().turned_back(),
            exit_step.turned_back().stepped(),
            entrance_elevation,
            exit_elevation,
        );
    }
    pub fn create_single_sided_two_way_portal(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
    ) {
        self.create_single_sided_two_way_portal_with_elevations(entrance_step, exit_step, 0, 0);
    }
    pub fn create_single_sided_two_way_portal_with_elevations(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
        entrance_elevation: i32,
        exit_elevation: i32,
    ) {
        self.create_portal_with_elevations(
            entrance_step,
            exit_step,
            entrance_elevation,
            exit_elevation,
        );
        self.create_portal_with_elevations(
            exit_step.reversed(),
            entrance_step.reversed(),
            exit_elevation,
            entrance_elevation,
        );
    }
    pub fn create_double_sided_two_way_portal(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
    ) {
        self.create_double_sided_two_way_portal_with_elevations(entrance_step, exit_step, 0, 0);
    }
    pub fn create_double_sided_two_way_portal_with_elevations(
        &mut self,
        entrance_step: SquareWithOrthogonalDir,
        exit_step: SquareWithOrthogonalDir,
        entrance_elevation: i32,
        exit_elevation: i32,
    ) {
        self.create_single_sided_two_way_portal_with_elevations(
            entrance_step,
            exit_step,
            entrance_elevation,
            exit_elevation,
        );
        self.create_single_sided_two_way_portal_with_elevations(
            entrance_step.stepped().reversed(),
            exit_step.reversed().stepped(),
            entrance_elevation,
            exit_elevation,
        );
    }

    pub fn portal_aware_single_step(
        &self,
        start: SquareWithKingDir,
    ) -> Result<SquareWithKingDir, ()> {
        self.portal_aware_single_step_with_altitude_delta(start)
            .map(|(pose, _, _)| pose)
    }

    /// Returns the destination pose and the total vertical delta from any
    /// portals crossed (plus the number of portal crossings).
    pub fn portal_aware_single_step_with_altitude_delta(
        &self,
        start: SquareWithKingDir,
    ) -> Result<(SquareWithKingDir, i32, u32), ()> {
        let Ok(ortho_start) = SquareWithOrthogonalDir::try_from(start) else {
            return self.diagonal_portal_aware_step_with_altitude_delta(start);
        };
        if let Some(&exit) = self.portal_exits_by_entrance.get(&ortho_start) {
            let portal = self.get_portal_by_entrance(ortho_start).unwrap();
            Ok((exit.into(), portal.vertical_delta(), 1))
        } else {
            Ok((start.stepped(), 0, 0))
        }
    }

    #[allow(dead_code)]
    fn diagonal_portal_aware_step(
        &self,
        start: SquareWithKingDir,
    ) -> Result<SquareWithKingDir, ()> {
        self.diagonal_portal_aware_step_with_altitude_delta(start)
            .map(|(pose, _, _)| pose)
    }

    fn diagonal_portal_aware_step_with_altitude_delta(
        &self,
        start: SquareWithKingDir,
    ) -> Result<(SquareWithKingDir, i32, u32), ()> {
        let diagonal_step = start.direction();
        let x_step = WorldStep::new(diagonal_step.step().x, 0);
        let y_step = WorldStep::new(0, diagonal_step.step().y);
        let start_square = start.square();
        let x_dir_square = start_square + x_step;
        let y_dir_square = start_square + y_step;

        // First-side portals are the faces left from the starting square;
        // second-side portals are the faces left from the adjacent square.
        let first_x = self.get_portal_by_entrance(
            SquareWithOrthogonalDir::from_square_and_step(start_square, x_step),
        );
        let first_y = self.get_portal_by_entrance(
            SquareWithOrthogonalDir::from_square_and_step(start_square, y_step),
        );
        let second_x = self.get_portal_by_entrance(
            SquareWithOrthogonalDir::from_square_and_step(x_dir_square, y_step),
        );
        let second_y = self.get_portal_by_entrance(
            SquareWithOrthogonalDir::from_square_and_step(y_dir_square, x_step),
        );

        // Two directly-adjacent portals: only a coherent convex corner lets
        // the player pass through both at once; otherwise the corner is
        // blocked or a lone portal is walked around.
        if let (Some(first_x_portal), Some(first_y_portal)) = (first_x, first_y) {
            if !first_x_portal.is_coherent_with(&first_y_portal) {
                return Err(());
            }
            // TODO: account for other second portals on the other side of the first ones.
            let dest_square =
                first_x_portal.exit.square() + first_y_portal.exit.direction().step();
            let dest_dir = first_x_portal.exit.direction().step()
                + first_y_portal.exit.direction().step();
            return Ok((
                SquareWithKingDir::from_square_and_step(dest_square, dest_dir),
                first_x_portal.vertical_delta() + first_y_portal.vertical_delta(),
                2,
            ));
        }

        match (second_x, second_y) {
            (Some(second_x_portal), Some(second_y_portal)) => {
                if !second_x_portal.is_coherent_with(&second_y_portal) {
                    return Err(());
                }
                let dest_square = second_x_portal.exit.square();
                let dest_dir = second_x_portal.exit.direction().step()
                    + second_y_portal.exit.direction().step();
                Ok((
                    SquareWithKingDir::from_square_and_step(dest_square, dest_dir),
                    second_x_portal.vertical_delta() + second_y_portal.vertical_delta(),
                    2,
                ))
            }
            (Some(second_x_portal), None) => Ok((
                self.corner_side_step_exit(second_x_portal, y_step, x_step),
                second_x_portal.vertical_delta(),
                1,
            )),
            (None, Some(second_y_portal)) => Ok((
                self.corner_side_step_exit(second_y_portal, x_step, y_step),
                second_y_portal.vertical_delta(),
                1,
            )),
            (None, None) => Ok((start.stepped(), 0, 0)),
        }
    }

    /// Cross a portal on one side of a concave corner, then continue sideways
    /// on the far side: the player steps along `across_step` through the
    /// portal and exits with a diagonal direction combining the exit normal
    /// with the turn perpendicular to the original travel axis.
    fn corner_side_step_exit(
        &self,
        portal: Portal,
        across_step: WorldStep,
        travel_step: WorldStep,
    ) -> SquareWithKingDir {
        let turn_left = rotated_n_quarter_turns_counter_clockwise(across_step, 1)
            == travel_step;
        let turn = if turn_left { 1 } else { -1 };
        let exit = portal.exit();
        let sideways = rotated_n_quarter_turns_counter_clockwise(
            exit.direction().step(),
            turn,
        );
        SquareWithKingDir::from_square_and_step(
            exit.square(),
            exit.direction().step() + sideways,
        )
    }

    pub fn get_portal_by_entrance(&self, entrance: SquareWithOrthogonalDir) -> Option<Portal> {
        self.portal_exits_by_entrance.get(&entrance).map(|&exit| {
            let (entrance_elevation, exit_elevation) = self
                .portal_elevations_by_entrance
                .get(&entrance)
                .copied()
                .unwrap_or((0, 0));
            Portal::with_elevations(entrance, exit, entrance_elevation, exit_elevation)
        })
    }

    /// Every registered portal. Two-way and double-sided portal placements
    /// register their reverse/back faces as entrances too, so callers that
    /// care about "all portal windows" only need to look at entrances.
    pub fn iter_portals(&self) -> impl Iterator<Item = Portal> + '_ {
        let mut portals: Vec<Portal> = self
            .portal_exits_by_entrance
            .keys()
            .map(|&entrance| self.get_portal_by_entrance(entrance).unwrap())
            .collect();
        // Deterministic order: callers (e.g. floating-entity remapping) must
        // not depend on hash-map iteration order.
        portals.sort_by_key(|portal| portal.entrance().sort_key());
        portals.into_iter()
    }

    pub fn multiple_portal_aware_steps(
        &self,
        start: SquareWithKingDir,
        num_steps: u32,
    ) -> Result<SquareWithKingDir, ()> {
        self.multiple_portal_aware_steps_with_altitude_delta(start, num_steps)
            .map(|(pose, _, _)| pose)
    }

    pub fn multiple_portal_aware_steps_with_altitude_delta(
        &self,
        start: SquareWithKingDir,
        num_steps: u32,
    ) -> Result<(SquareWithKingDir, i32, u32), ()> {
        (0..num_steps).try_fold(
            (start, 0, 0),
            |(current_square_and_dir, altitude_delta, crossings), _| {
                let (next_pose, delta, crossed) =
                    self.portal_aware_single_step_with_altitude_delta(current_square_and_dir)?;
                Ok((next_pose, altitude_delta + delta, crossings + crossed))
            },
        )
    }

    pub fn square_has_portal_entrance(&self, square: WorldSquare) -> bool {
        self.portal_exits_by_entrance
            .iter()
            .any(|(entrance, _)| entrance.square() == square)
    }

    pub fn portals_entering_from_square(&self, square: WorldSquare) -> Vec<Portal> {
        let mut portals: Vec<Portal> = self
            .portal_exits_by_entrance
            .iter()
            .filter(
                |(&entrance, _): &(&SquareWithOrthogonalDir, &SquareWithOrthogonalDir)| {
                    entrance.square() == square
                },
            )
            .map(|(&entrance, _): (&SquareWithOrthogonalDir, &SquareWithOrthogonalDir)| {
                self.get_portal_by_entrance(entrance).unwrap()
            })
            .collect();
        // Deterministic order; the FOV builds sub-views by iterating these.
        portals.sort_by_key(|portal| portal.entrance().sort_key());
        portals
    }
    pub fn ray_to_naive_line_segments(
        &self,
        mut start: WorldPoint,
        mut angle: Angle<f32>,
        mut range: f32,
    ) -> Vec<WorldLine> {
        assert!(range > 0.0);
        let mut naive_line_segments = vec![];
        let STEP_BACK_DISTANCE = 0.001;
        while range > 0.0 {
            if let Some((portal_entrance, intersection_point)) =
                self.first_portal_entrance_hit_by_ray(start, angle, range)
            {
                // Step back so the line doesn't end exactly on the border between squares
                let stepped_back_intersection_point =
                    naive_ray_endpoint(intersection_point, angle, -STEP_BACK_DISTANCE);

                let new_line = WorldLine::new(start, stepped_back_intersection_point);
                naive_line_segments.push(new_line);
                range -= new_line.length();

                let portal = self.get_portal_by_entrance(portal_entrance).unwrap();

                start = intersection_point;
                (start, angle) = portal.get_transform().transform_ray(start, angle);
                // Step forward so the line doesn't start exactly on the border between squares
                let stepped_forward_start = naive_ray_endpoint(start, angle, STEP_BACK_DISTANCE);
                start = stepped_forward_start;
            } else {
                naive_line_segments.push(WorldLine::from_ray(start, angle, range));
                range = 0.0;
            }
        }
        naive_line_segments
    }
    fn first_portal_entrance_hit_by_ray(
        &self,
        start: WorldPoint,
        angle: Angle<f32>,
        range: f32,
    ) -> Option<(SquareWithOrthogonalDir, WorldPoint)> {
        let all_entrances: HashSet<SquareWithOrthogonalDir> =
            self.portal_exits_by_entrance.keys().cloned().collect();
        first_inside_square_face_hit_by_ray(start, angle, range, &all_entrances)
    }

    /// Move a point continuously along `movement`, crossing portals exactly
    /// like rays do — but without the draw-back epsilon, because entity
    /// positions persist between ticks and must land exactly on the
    /// transformed crossing point. Returns the end position, the total
    /// quarter-turn rotation applied (callers rotate the mover's velocity),
    /// and the straight sub-paths traveled (callers apply along-path
    /// effects, e.g. death-cube kill lines, to each sub-path).
    ///
    /// Two-way portals place their reverse twins exactly on the mover's
    /// emergence plane; the anti-bounce guard below skips those immediate
    /// return crossings so movers pass on instead of ping-ponging there
    /// forever.
    pub fn portal_aware_move(
        &self,
        start: WorldPoint,
        movement: WorldMove,
    ) -> (WorldPoint, QuarterTurnsAnticlockwise, Vec<WorldLine>) {
        if movement.length() == 0.0 {
            // No path. (Along-path callers treat an empty path specially if
            // they need the mover's own square, e.g. death-cube kill lines —
            // WorldLine can't represent a degenerate segment.)
            return (start, QuarterTurnsAnticlockwise::default(), vec![]);
        }
        let mut position = start;
        let mut remaining = movement.length();
        let mut angle = better_angle_from_x_axis(movement);
        let mut rotation = QuarterTurnsAnticlockwise::default();
        let mut segments = vec![];
        let mut crossings_left = MAX_PORTAL_CROSSINGS_PER_MOVE;
        // Anti-bounce guard: after a crossing, two-way portals register
        // the mover's own emergence plane as entrances (the reverse
        // twins), so the very next hit can be the face leading straight
        // back — an infinite ping-pong that the crossings cap only
        // truncates, never escapes. The computed hit distance on that
        // plane is unusable for detection (the extended-line
        // intersection formula cancels catastrophically at board-scale
        // coordinates — the error grows as the remaining ray length
        // shrinks), so the guard matches the hit by face identity: skip
        // hits on the two emergence-plane faces when crossing them would
        // land the mover back on the entrance plane it just left. A
        // different, forward-chained portal registered on the emergence
        // plane has a different landing and still crosses normally.
        let mut last_crossed_entrance_plane: Option<(
            SquareWithOrthogonalDir,
            SquareWithOrthogonalDir,
        )> = None;
        let mut last_emergence_faces: Option<(
            SquareWithOrthogonalDir,
            SquareWithOrthogonalDir,
        )> = None;
        while remaining > 0.0 && crossings_left > 0 {
            let step_end = position + unit_vector_from_angle(angle).cast_unit() * remaining;
            if step_end == position {
                // Below f32 resolution at this magnitude (the real game
                // loop's first tick runs with a ~nanosecond delta): the
                // step can't cross any face, and the degenerate segment
                // would panic in WorldLine::new's assert. Drop it.
                break;
            }
            if let Some((entrance, intersection_point)) =
                self.first_portal_entrance_hit_by_ray(position, angle, remaining)
            {
                if let Some((emergence_near, emergence_far)) = last_emergence_faces {
                    if entrance == emergence_near || entrance == emergence_far {
                        if let Some((near_face, far_face)) = last_crossed_entrance_plane {
                            let hit_portal = self.get_portal_by_entrance(entrance).unwrap();
                            let landing_pose = hit_portal.exit().stepped_back();
                            if landing_pose == near_face || landing_pose == far_face {
                                // A face that returns us to the plane we
                                // just left: step past it and keep this
                                // leg going.
                                let nudge = ANTI_BOUNCE_NUDGE.min(remaining);
                                position =
                                    position + unit_vector_from_angle(angle).cast_unit() * nudge;
                                remaining = (remaining - nudge).max(0.0);
                                continue;
                            }
                        }
                    }
                }
                crossings_left -= 1;
                if intersection_point != position {
                    // A zero-distance hit (exactly on a chained portal's
                    // face) still transforms below — only the segment push
                    // needs a non-degenerate line.
                    let segment = WorldLine::new(position, intersection_point);
                    remaining = (remaining - segment.length()).max(0.0);
                    segments.push(segment);
                }

                let portal = self.get_portal_by_entrance(entrance).unwrap();
                let transform = portal.get_transform();
                rotation += transform.rotation();
                (position, angle) = transform.transform_ray(intersection_point, angle);
                last_crossed_entrance_plane =
                    Some((entrance, entrance.stepped().turned_back()));
                last_emergence_faces =
                    Some((portal.exit().stepped_back(), portal.exit().reversed()));
            } else {
                segments.push(WorldLine::new(position, step_end));
                position = step_end;
                remaining = 0.0;
            }
        }
        (
            position,
            // Normalize: AddAssign accumulates raw quarter-turns, and
            // callers compare against 0 / pass it to rotation helpers.
            QuarterTurnsAnticlockwise::new(rotation.quarter_turns()),
            segments,
        )
    }
}

#[cfg(test)]
mod tests {
    use euclid::vec2;
    use itertools::Itertools;
    use ntest::assert_about_eq;
    use utility::{assert_about_eq_2d, STEP_DOWN, STEP_LEFT, STEP_RIGHT, STEP_UP, STEP_UP_RIGHT};

    use super::*;

    #[test]
    fn test_slide_rotation_transform() {
        let transform = RigidTransform::from_start_and_end_poses(
            SquareWithOrthogonalDir::from_square_and_step(point2(1, 2), STEP_UP),
            SquareWithOrthogonalDir::from_square_and_step(point2(5, 5), STEP_RIGHT),
        );
        let pose1 = SquareWithOrthogonalDir::from_square_and_step(point2(3, 3), STEP_RIGHT);
        let pose2 = SquareWithOrthogonalDir::from_square_and_step(point2(6, 3), STEP_DOWN);
        assert_eq!(transform.transform_pose(pose1), pose2);
    }
    #[test]
    fn test_ray_through_portal() {
        let mut portal_geometry = PortalGeometry::default();
        portal_geometry.create_portal(
            (WorldSquare::new(3, 3), STEP_UP).into(),
            (WorldSquare::new(6, 5), STEP_RIGHT).into(),
        );
        let ray_segments =
            portal_geometry.ray_to_naive_line_segments(point2(3.0, 2.0), Angle::degrees(90.0), 5.0);
        let correct_points = vec![
            point2(3.0, 2.0),
            point2(3.0, 3.5),
            point2(5.5, 5.0),
            point2(9.0, 5.0),
        ];
        let actual_points = vec![
            ray_segments[0].p1,
            ray_segments[0].p2,
            ray_segments[1].p1,
            ray_segments[1].p2,
        ];
        for i in 0..correct_points.len() {
            // Note that the line segments don't end exactly on the portal, they are stepped back slightly
            assert!(
                (correct_points[i] - actual_points[i]).length() < 0.01,
                "correct: {:?}, actual {:?}",
                correct_points[i],
                actual_points[i]
            );
        }
    }
    #[test]
    fn test_transform_ray_simple_translation() {
        let tf = RigidTransform::from_start_and_end_poses(
            (point2(3, 4), STEP_RIGHT).into(),
            (point2(4, 4), STEP_RIGHT).into(),
        );
        let (new_start, new_direction) = tf.transform_ray(point2(3.0, 4.0), Angle::degrees(90.0));
        assert_about_eq_2d(new_start, point2(4.0, 4.0));
        assert_about_eq!(new_direction.to_degrees(), 90.0);
    }
    #[test]
    fn test_transform_ray_simple_rotation() {
        let tf = RigidTransform::from_start_and_end_poses(
            (point2(3, 4), STEP_RIGHT).into(),
            (point2(3, 4), STEP_DOWN).into(),
        );
        let (new_start, new_direction) = tf.transform_ray(point2(3.0, 4.0), Angle::degrees(45.0));
        assert_about_eq_2d(new_start, point2(3.0, 4.0));
        assert_about_eq!(new_direction.to_degrees(), -45.0);
    }
    #[test]
    fn test_transform_ray_move_and_rotate() {
        let tf = RigidTransform::from_start_and_end_poses(
            (point2(5, 5), STEP_LEFT).into(),
            (point2(-10, 20), STEP_UP).into(),
        );
        let (new_start, new_direction) = tf.transform_ray(point2(5.0, 4.3), Angle::degrees(170.0));
        assert_about_eq_2d(new_start, point2(-10.7, 20.0));
        assert_about_eq!(new_direction.to_degrees(), 80.0, 0.001);
    }
    #[test]
    fn test_ray_to_naive_line_segments_no_counting_behind_portal() {
        let mut portal_geometry = PortalGeometry::default();
        portal_geometry.create_portal(
            (WorldSquare::new(3, 3), STEP_UP).into(),
            (WorldSquare::new(6, 5), STEP_RIGHT).into(),
        );
        let segments =
            portal_geometry.ray_to_naive_line_segments(point2(3.0, 3.0), Angle::degrees(90.0), 1.0);
        let squares = segments
            .iter()
            .flat_map(WorldLine::touched_squares)
            .collect_vec();
        dbg!("asdf", &squares);
        assert_eq!(squares.len(), 2);
    }
    #[test]
    fn test_portal_aware_move_crosses_straight_portal() {
        let mut portal_geometry = PortalGeometry::default();
        portal_geometry.create_portal(
            (WorldSquare::new(2, 2), STEP_UP).into(),
            (WorldSquare::new(7, 2), STEP_DOWN).into(),
        );
        let (end, rotation, segments) =
            portal_geometry.portal_aware_move(point2(2.0, 2.49), vec2(0.0, 0.5));
        assert_about_eq_2d(end, point2(7.0, 2.01));
        assert_eq!(rotation, QuarterTurnsAnticlockwise::new(2));
        assert_eq!(segments.len(), 2);
    }
    #[test]
    fn test_portal_aware_move_without_portal_is_naive() {
        let portal_geometry = PortalGeometry::default();
        let (end, rotation, segments) =
            portal_geometry.portal_aware_move(point2(1.2, 3.4), vec2(0.3, -0.8));
        assert_about_eq_2d(end, point2(1.5, 2.6));
        assert_eq!(rotation, QuarterTurnsAnticlockwise::default());
        assert_eq!(segments.len(), 1);
    }
    #[test]
    fn test_portal_aware_move_zero_movement_stays_put() {
        let mut portal_geometry = PortalGeometry::default();
        portal_geometry.create_portal(
            (WorldSquare::new(2, 2), STEP_UP).into(),
            (WorldSquare::new(7, 2), STEP_DOWN).into(),
        );
        let (end, rotation, segments) =
            portal_geometry.portal_aware_move(point2(2.0, 2.49), vec2(0.0, 0.0));
        assert_about_eq_2d(end, point2(2.0, 2.49));
        assert_eq!(rotation, QuarterTurnsAnticlockwise::default());
        assert!(segments.is_empty());
    }
    #[test]
    fn test_portal_aware_move_racetrack_lap_closes() {
        // Regression test for a float-truncation bug in
        // first_inside_square_face_hit_by_ray: a mover running along a row
        // center (here y=5, moving left with ~1e-7 of drift from
        // sin(pi_f32)) used to have its naive endpoint truncated into the
        // wrong row, silently dropping the bottom-left crossing.
        // Also the anti-bounce regression test: with double-sided two-way
        // corners (as the racetrack map now places), the reverse twins sit
        // exactly on each corner's emergence plane — without the guard the
        // mover ping-pongs at the first corner and never laps.
        let mut pg = PortalGeometry::default();
        pg.create_double_sided_two_way_portal(
            (point2(10, 11), STEP_UP).into(),
            (point2(12, 11), STEP_RIGHT).into(),
        );
        pg.create_double_sided_two_way_portal(
            (point2(20, 11), STEP_RIGHT).into(),
            (point2(20, 9), STEP_DOWN).into(),
        );
        pg.create_double_sided_two_way_portal(
            (point2(20, 5), STEP_DOWN).into(),
            (point2(18, 5), STEP_LEFT).into(),
        );
        pg.create_double_sided_two_way_portal(
            (point2(10, 5), STEP_LEFT).into(),
            (point2(10, 7), STEP_UP).into(),
        );
        let (end, rotation, segments) = pg.portal_aware_move(point2(10.0, 8.0), vec2(0.0, 28.0));
        assert_about_eq_2d(end, point2(10.0, 8.0));
        // Four 90° corners per lap; net rotation is a full turn = identity.
        assert_eq!(rotation, QuarterTurnsAnticlockwise::default());
        assert_eq!(segments.len(), 5);
    }
    #[test]
    fn test_portal_iteration_is_deterministic() {
        // Portal iteration feeds FOV sub-view order; it must not depend on
        // hash-map order. Guards the sort in `iter_portals` /
        // `portals_entering_from_square`.
        let mut pg = PortalGeometry::default();
        pg.create_double_sided_two_way_portal(
            (point2(10, 11), STEP_UP).into(),
            (point2(12, 11), STEP_RIGHT).into(),
        );
        pg.create_double_sided_two_way_portal(
            (point2(20, 11), STEP_RIGHT).into(),
            (point2(20, 9), STEP_DOWN).into(),
        );
        let keys: Vec<_> = pg.iter_portals().map(|p| p.entrance().sort_key()).collect();
        let mut sorted = keys.clone();
        sorted.sort();
        assert_eq!(keys, sorted);

        for square in [point2(10, 11), point2(12, 11), point2(20, 11), point2(20, 9)] {
            let keys: Vec<_> = pg
                .portals_entering_from_square(square)
                .iter()
                .map(|p| p.entrance().sort_key())
                .collect();
            let mut sorted = keys.clone();
            sorted.sort();
            assert_eq!(keys, sorted, "square {square:?} not sorted");
        }
    }

    #[test]
    fn test_portal_aware_move_through_two_way_portal_keeps_going() {
        // Two-way portals register reverse twins exactly on the mover's
        // emergence plane; the anti-bounce guard must skip them so the
        // mover continues its leg instead of ping-ponging between the two
        // faces until the crossings cap truncates the move.
        let mut pg = PortalGeometry::default();
        pg.create_double_sided_two_way_portal(
            (WorldSquare::new(2, 2), STEP_RIGHT).into(),
            (WorldSquare::new(5, 2), STEP_RIGHT).into(),
        );
        let (end, rotation, segments) =
            pg.portal_aware_move(point2(1.0, 2.0), vec2(6.0, 0.0));
        // Straight through, 1.5 squares to the entrance + 4.5 past it.
        assert_about_eq_2d(end, point2(9.0, 2.0));
        assert_eq!(rotation, QuarterTurnsAnticlockwise::default());
        assert_eq!(segments.len(), 2);
    }
    #[test]
    fn test_portal_aware_move_through_two_way_portal_reverse_works() {
        // True two-way: entering the exit face from the far side must
        // transport back to the entrance plane. The guard skips this
        // leg's own emergence-plane twins (exactly as on the forward
        // leg), so the mover ends up past the entrance plane having
        // crossed exactly one portal face.
        let mut pg = PortalGeometry::default();
        pg.create_double_sided_two_way_portal(
            (WorldSquare::new(2, 2), STEP_RIGHT).into(),
            (WorldSquare::new(5, 2), STEP_RIGHT).into(),
        );
        let (end, rotation, segments) =
            pg.portal_aware_move(point2(6.0, 2.0), vec2(-3.0, 0.0));
        // 1.5 squares left to the exit face, then 1.5 more past the
        // entrance face (which the twins of the reverse portal sit on).
        assert_about_eq_2d(end, point2(1.0, 2.0));
        assert_eq!(rotation, QuarterTurnsAnticlockwise::default());
        assert_eq!(segments.len(), 2);
    }
    #[test]
    fn test_portal_aware_move_sub_resolution_movement_is_dropped() {
        // The real game loop's first tick runs with a ~nanosecond delta:
        // movement ~2e-7 is below f32 resolution at these coordinates, and
        // used to panic in WorldLine::new's non-degenerate assert while
        // testing the entrance face of the square the mover sits in.
        let mut portal_geometry = PortalGeometry::default();
        portal_geometry.create_portal(
            (WorldSquare::new(25, 13), STEP_UP).into(),
            (WorldSquare::new(25, 18), STEP_DOWN).into(),
        );
        let start = point2(25.0, 12.75);
        let (end, rotation, segments) =
            portal_geometry.portal_aware_move(start, vec2(0.0, 2e-7));
        assert_eq!(end, start);
        assert_eq!(rotation, QuarterTurnsAnticlockwise::default());
        assert!(segments.is_empty());
    }
}

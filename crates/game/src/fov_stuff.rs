use std::cell::{OnceCell, RefCell};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::rc::Rc;
use std::fmt::{Debug, Formatter};

use derive_more::Constructor;
use euclid::{point2, vec2, Angle};
use itertools::*;

use crate::graphics::drawable::{
    Drawable, DrawableEnum, PartialVisibilityDrawable, SolidColorDrawable, TextDrawable,
};
use crate::portal_geometry::{Portal, PortalGeometry, RigidTransform};
use terminal_rendering::glyph::glyph_constants::*;
use terminal_rendering::glyph::DoubleGlyphFunctions;
use terminal_rendering::*;
use utility::angle_interval::AngleInterval;

type StepVisibilityMap = HashMap<WorldStep, SquareVisibility>;

/// Supplies altitude-dependent sight blockers for portal view frames. The
/// offset is the view frame's camera altitude relative to the root frame.
pub trait FovBlockerSource {
    fn blockers_for_offset(&self, frame_altitude_offset: i32) -> Rc<SquareSet>;
}

struct FixedBlockers(Rc<SquareSet>);

impl FovBlockerSource for FixedBlockers {
    fn blockers_for_offset(&self, _frame_altitude_offset: i32) -> Rc<SquareSet> {
        Rc::clone(&self.0)
    }
}

const NARROWEST_VIEW_CONE_ALLOWED_IN_DEGREES: f32 = 0.001;

/// Tint strength added per portal crossing (saturating at 1.0), shared by
/// drawable tinting, terrain walls/tops, portal void backgrounds, shadows,
/// and the starfield so every portal-depth layer uses the same ramp.
pub fn portal_tint_strength(portal_depth: u32) -> f32 {
    (0.1 * portal_depth as f32).min(1.0)
}

#[derive(Clone, Copy, Constructor)]
pub struct SquareVisibility {
    visible_portion: Option<LocalSquareHalfPlane>,
}

impl SquareVisibility {
    pub fn is_fully_visible(&self) -> bool {
        self.visible_portion.is_none()
    }
    pub fn is_partially_visible(&self) -> bool {
        !self.is_fully_visible()
    }
    pub fn is_only_nearly_fully_visible(&self, tolerance: f32) -> bool {
        self.visible_portion
            .is_some_and(|v: LocalSquareHalfPlane| v.fully_covers_expanded_unit_square(-tolerance))
    }
    pub fn is_nearly_or_fully_visible(&self, tolerance: f32) -> bool {
        self.is_fully_visible() || self.is_only_nearly_fully_visible(tolerance)
    }

    pub fn visible_portion(&self) -> Option<LocalSquareHalfPlane> {
        self.visible_portion
    }

    pub fn new_fully_visible() -> Self {
        SquareVisibility {
            visible_portion: None,
        }
    }

    pub fn new_partially_visible(visible_portion: LocalSquareHalfPlane) -> Self {
        assert!(visible_portion.at_least_partially_covers_unit_square());
        assert!(!visible_portion.fully_covers_unit_square());
        SquareVisibility {
            visible_portion: Some(visible_portion),
        }
    }
    pub fn from_visible_half_plane(visible_portion: LocalSquareHalfPlane) -> Option<Self> {
        if visible_portion.fully_covers_unit_square() {
            Some(Self::new_fully_visible())
        } else if visible_portion.at_least_partially_covers_unit_square() {
            Some(Self::new_partially_visible(visible_portion))
        } else {
            None
        }
    }

    pub fn rotated(&self, quarter_turns_anticlockwise: i32) -> Self {
        let mut cloned = self.clone();
        cloned.visible_portion = cloned
            .visible_portion
            .map(|vis: LocalSquareHalfPlane| vis.rotated(quarter_turns_anticlockwise));
        cloned
    }
    fn half_visible(mut shadow_direction: Angle<f32>) -> Self {
        // todo: may be backwards
        shadow_direction = standardize_angle(shadow_direction);
        Self::new_partially_visible(HalfPlane::from_line_and_point_on_half_plane(
            Line::new(
                point2(0.0, 0.0),
                rotated_n_quarter_turns_counter_clockwise(
                    unit_vector_from_angle(shadow_direction),
                    1,
                )
                .to_point()
                .cast_unit(),
            ),
            unit_vector_from_angle(shadow_direction)
                .to_point()
                .cast_unit(),
        ))
    }
    pub fn top_half_visible() -> Self {
        Self::half_visible(Angle::degrees(270.0))
    }
    pub fn bottom_half_visible() -> Self {
        Self::half_visible(Angle::degrees(90.0))
    }
    pub fn combined_increasing_visibility(&self, other: &Self) -> Self {
        if self.is_fully_visible() || other.is_fully_visible() {
            Self::new_fully_visible()
        } else if self
            .visible_portion
            .unwrap()
            .is_about_complementary_to(other.visible_portion.unwrap(), 1e-6)
        {
            Self::new_fully_visible()
        } else {
            let depth_a = self
                .visible_portion
                .unwrap()
                .depth_of_point_in_half_plane(point2(0.0, 0.0));
            let depth_b = other
                .visible_portion
                .unwrap()
                .depth_of_point_in_half_plane(point2(0.0, 0.0));

            if depth_a > depth_b {
                self.clone()
            } else {
                other.clone()
            }
        }
    }
    pub fn as_string(&self) -> String {
        if self.is_fully_visible() {
            "  ".to_string()
        } else {
            let fg_color = GREY;
            PartialVisibilityDrawable::from_partially_visible_drawable(
                &SolidColorDrawable::new(fg_color),
                *self,
            )
            .to_glyphs()
            .to_clean_string()
        }
    }
    pub fn is_about_complementary_to(&self, other: Self) -> bool {
        match (self.visible_portion, other.visible_portion) {
            (Some(mine), Some(theirs)) => mine.is_about_complementary_to(theirs, 1e-6),
            // A fully visible square's complement is empty, which is not a
            // representable visibility; it is never complementary to anything.
            _ => false,
        }
    }

    pub fn is_visually_complementary_to(&self, other: Self) -> bool {
        self.as_string()
            .chars()
            .zip(other.as_string().chars())
            .all(|(c1, c2)| angle_block_char_complement(c1) == c2)
    }
    pub fn split_into_character_visibilities(&self) -> [Option<CharacterShadow>; 2] {
        [0, 1].map(|i| {
            if let Some(square_visible_portion) = self.visible_portion {
                let character_visible_portion =
                    local_square_half_plane_to_local_character_half_plane(
                        square_visible_portion,
                        i,
                    );
                if character_visible_portion.fully_covers_unit_square() {
                    None
                } else {
                    Some(character_visible_portion)
                }
            } else {
                None
            }
        })
    }
}

impl Debug for SquareVisibility {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{:#?}\n\
             \tchars: {}",
            self.visible_portion,
            self.as_string()
        )
    }
}
/// A viewer frame reached directly or through portals: the world square the
/// view is centred on, its accumulated rotation relative to the root frame,
/// and the cumulative camera-altitude offset. Comparing these three fields is
/// the single definition of "same view frame" used by rendering, diagnostics,
/// and shadow attribution.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ViewFrame {
    pub root: WorldSquare,
    pub rotation: QuarterTurnsAnticlockwise,
    pub altitude_offset: i32,
    pub screen_offset: i32,
}

impl ViewFrame {
    pub fn from_visibility(visibility: &PositionedSquareVisibilityInFov) -> Self {
        let center = visibility.absolute_fov_center_square();
        ViewFrame {
            root: WorldSquare::new(center[0], center[1]),
            rotation: visibility.portal_rotation_from_relative_to_absolute,
            altitude_offset: visibility.frame_altitude_offset,
            screen_offset: visibility.frame_screen_offset,
        }
    }

    pub fn sort_key(self) -> (i32, i32, i32, i32, i32) {
        (
            self.root.x,
            self.root.y,
            self.rotation.quarter_turns(),
            self.altitude_offset,
            self.screen_offset,
        )
    }
}

#[derive(Debug, Clone, Copy)]
pub struct MappedSquare {
    pub relative_square: WorldStep,
    pub absolute_square: WorldSquare,
    pub quarter_turns_ccw_from_relative_to_absolute: QuarterTurnsAnticlockwise,
}
impl MappedSquare {
    pub fn absolute_fov_center_square(&self) -> [i32; 2] {
        let relative_fov_center_to_relative_square = self.relative_square;
        let absolute_fov_center_to_absolute_square = rotated_n_quarter_turns_counter_clockwise(
            relative_fov_center_to_relative_square,
            self.quarter_turns_ccw_from_relative_to_absolute
                .quarter_turns(),
        );
        (self.absolute_square - absolute_fov_center_to_absolute_square).into()
    }
    pub fn quarter_turns_ccw_from_absolute_to_relative(&self) -> QuarterTurnsAnticlockwise {
        -self.quarter_turns_ccw_from_relative_to_absolute
    }
}

#[derive(Debug, Clone, Copy, Default)]
pub struct PortalAltitudeInfo {
    /// exit elevation minus entrance elevation (vertical deltas accumulate).
    pub altitude_delta: i32,
    /// entrance elevation minus the root camera altitude.
    pub entrance_altitude_offset: i32,
    /// exit elevation minus the root camera altitude.
    pub exit_altitude_offset: i32,
}

#[derive(Debug, Clone, Copy)]
pub struct PositionedSquareVisibilityInFov {
    pub square_visibility_in_absolute_frame: SquareVisibility,
    pub relative_square: WorldStep,
    pub absolute_square: WorldSquare,
    //step_in_fov_sequence: u32,
    pub portal_depth: u32,
    pub portal_rotation_from_relative_to_absolute: QuarterTurnsAnticlockwise,
    /// Cumulative vertical offset of the view frame's effective camera
    /// altitude relative to the root camera altitude.
    pub frame_altitude_offset: i32,
    /// Presentation-only screen row shift for this frame's apparent cells.
    pub frame_screen_offset: i32,
}

impl PositionedSquareVisibilityInFov {
    pub fn mapped_square(&self) -> MappedSquare {
        MappedSquare {
            relative_square: self.relative_square,
            absolute_square: self.absolute_square,
            quarter_turns_ccw_from_relative_to_absolute: self
                .portal_rotation_from_relative_to_absolute,
        }
    }
    pub fn absolute_fov_center_square(&self) -> [i32; 2] {
        self.mapped_square().absolute_fov_center_square()
    }
    pub fn one_portal_deeper(
        &self,
        forward_rotation_through_portal: QuarterTurnsAnticlockwise,
    ) -> Self {
        PositionedSquareVisibilityInFov {
            portal_depth: self.portal_depth + 1,
            portal_rotation_from_relative_to_absolute: self
                .portal_rotation_from_relative_to_absolute
                + forward_rotation_through_portal,
            relative_square: rotated_n_quarter_turns_counter_clockwise(
                self.relative_square,
                -forward_rotation_through_portal.quarter_turns(),
            ),
            ..*self
        }
    }
    pub fn square_visibility_in_absolute_frame(&self) -> SquareVisibility {
        self.square_visibility_in_absolute_frame
    }
    pub fn portal_depth(&self) -> u32 {
        self.portal_depth
    }
    pub fn frame_altitude_offset(&self) -> i32 {
        self.frame_altitude_offset
    }
    pub fn frame_screen_offset(&self) -> i32 {
        self.frame_screen_offset
    }
    pub fn portal_rotation_from_relative_to_absolute(&self) -> QuarterTurnsAnticlockwise {
        self.portal_rotation_from_relative_to_absolute
    }
    pub fn portal_rotation_from_absolute_to_relative(&self) -> QuarterTurnsAnticlockwise {
        -self.portal_rotation_from_relative_to_absolute
    }
    pub fn view_frame(&self) -> ViewFrame {
        ViewFrame::from_visibility(self)
    }
    /// Whether two visibilities belong to the same portal-aware view frame:
    /// same FOV root, orientation, and altitude. Comparing only the root square
    /// would conflate a rotated or altitude-shifted portal frame with the
    /// direct frame rooted at the same square.
    pub fn same_view_frame(&self, other: &Self) -> bool {
        self.view_frame() == other.view_frame()
    }
    pub fn absolute_square(&self) -> WorldSquare {
        self.absolute_square
    }
    pub fn relative_square(&self) -> WorldStep {
        self.relative_square
    }
    /// The screen-presented apparent cell for this layer, shifted by the
    /// frame's presentation offset along the screen-down world step.
    pub fn presented_relative_square(&self, toward_camera: WorldStep) -> WorldStep {
        self.relative_square + toward_camera * self.frame_screen_offset
    }
    pub fn new_in_top_view(
        square_visibility: SquareVisibility,
        absolute_square: WorldSquare,
        relative_square: WorldStep,
    ) -> Self {
        PositionedSquareVisibilityInFov {
            square_visibility_in_absolute_frame: square_visibility,
            relative_square,
            absolute_square,
            portal_depth: 0,
            portal_rotation_from_relative_to_absolute: Default::default(),
            frame_altitude_offset: 0,
            frame_screen_offset: 0,
        }
    }
    pub fn square_visibility_in_relative_frame(&self) -> SquareVisibility {
        self.square_visibility_in_absolute_frame.rotated(
            -self
                .portal_rotation_from_relative_to_absolute
                .quarter_turns(),
        )
    }
}

/// The ordered visibility layers for one relative (apparent) square, bottom
/// to top. The FOV invariant is that layers for the same relative square have
/// complementary half-plane coverage (direct vs portal edge); this wrapper is
/// the single query surface used by drawable compositing, terrain passes,
/// resolved ownership, and frame-matched target checks.
#[derive(Clone, Copy, Debug)]
pub struct CellVisibilityPlan<'a> {
    relative_square: WorldStep,
    layers: &'a [PositionedSquareVisibilityInFov],
}

impl<'a> CellVisibilityPlan<'a> {
    pub fn relative_square(&self) -> WorldStep {
        self.relative_square
    }
    pub fn layers(&self) -> &'a [PositionedSquareVisibilityInFov] {
        self.layers
    }
    pub fn is_empty(&self) -> bool {
        self.layers.is_empty()
    }
    /// Topmost layer in draw order, or `None` when the square is unseen.
    pub fn resolved(&self) -> Option<PositionedSquareVisibilityInFov> {
        self.layers.last().copied()
    }
    /// Topmost layer belonging to `frame`.
    pub fn matching_frame(&self, frame: ViewFrame) -> Option<PositionedSquareVisibilityInFov> {
        self.layers
            .iter()
            .rev()
            .find(|visibility| visibility.view_frame() == frame)
            .copied()
    }
}

type CharacterShadow = HalfPlane<f32, CharacterGridInLocalCharacterFrame>;
pub type LocalSquareHalfPlane = HalfPlane<f32, SquareGridInLocalSquareFrame>;

#[derive(Debug)]
pub struct FieldOfViewResult {
    center_square: WorldSquare,
    key_direction: OrthogonalWorldStep,
    center_offset: WorldMove,
    /// The view cones this result was computed over. Usually one interval, but
    /// a result can inherit several when it is built by merging same-root
    /// portal-face slices whose arcs do not all touch (e.g. two stacked portals
    /// whose openings meet at a corner). Carried so those slices can be merged
    /// at the *arc* level rather than by combining their per-square half-planes
    /// (roadmap fix for the portal-depth partial-visibility artifact).
    view_arcs: Vec<AngleInterval>,
    visible_relative_squares_in_main_view_only: StepVisibilityMap,
    transformed_sub_fovs: Vec<FieldOfViewResult>,
    /// Vertical offset of this frame's camera relative to the root frame.
    frame_altitude_offset: i32,
    /// Presentation-only screen row offset for this frame's apparent cells.
    frame_screen_offset: i32,
    /// Flattened query index, built on first use. Walking the whole sub-view
    /// tree per screen cell is quadratic in portal-heavy scenes; this turns
    /// every `resolved_visibility`/`drawable_at_relative_square` lookup into a
    /// single map lookup. Deliberately excluded from `Clone` so cloned results
    /// rebuild only if queried.
    flattened_visibilities_by_relative_square:
        OnceCell<HashMap<WorldStep, Vec<PositionedSquareVisibilityInFov>>>,
    presented_visibilities_by_relative_square:
        RefCell<HashMap<WorldStep, Rc<HashMap<WorldStep, Vec<PositionedSquareVisibilityInFov>>>>>,
}

impl Clone for FieldOfViewResult {
    fn clone(&self) -> Self {
        FieldOfViewResult {
            center_square: self.center_square,
            key_direction: self.key_direction,
            center_offset: self.center_offset,
            view_arcs: self.view_arcs.clone(),
            visible_relative_squares_in_main_view_only: self
                .visible_relative_squares_in_main_view_only
                .clone(),
            transformed_sub_fovs: self.transformed_sub_fovs.clone(),
            frame_altitude_offset: self.frame_altitude_offset,
            frame_screen_offset: self.frame_screen_offset,
            flattened_visibilities_by_relative_square: OnceCell::new(),
            presented_visibilities_by_relative_square: RefCell::new(HashMap::new()),
        }
    }
}

impl FieldOfViewResult {
    pub fn new_empty_fov_with_root(
        center_square: WorldSquare,
        key_direction: OrthogonalWorldStep,
    ) -> Self {
        FieldOfViewResult {
            center_square,
            key_direction,
            center_offset: [0.0; 2].into(),
            view_arcs: vec![],
            visible_relative_squares_in_main_view_only: Default::default(),
            transformed_sub_fovs: vec![],
            frame_altitude_offset: 0,
            frame_screen_offset: 0,
            flattened_visibilities_by_relative_square: OnceCell::new(),
            presented_visibilities_by_relative_square: RefCell::new(HashMap::new()),
        }
    }
    pub fn new_empty_fov_at_square(new_center: WorldSquare) -> Self {
        Self::new_empty_fov_with_root(new_center, STEP_UP.into())
    }
    pub fn root_square(&self) -> WorldSquare {
        self.center_square
    }
    pub fn frame_altitude_offset(&self) -> i32 {
        self.frame_altitude_offset
    }
    pub fn frame_screen_offset(&self) -> i32 {
        self.frame_screen_offset
    }
    pub fn root_square_with_direction(&self) -> SquareWithOrthogonalDir {
        SquareWithOrthogonalDir::from_square_and_step(self.center_square, self.key_direction.into())
    }
    pub fn view_transform_to(&self, other: &FieldOfViewResult) -> RigidTransform {
        let start = self.root_square_with_direction();
        let end = other.root_square_with_direction();
        RigidTransform::from_start_and_end_poses(start, end)
    }
    pub fn sub_fovs(&self) -> &Vec<FieldOfViewResult> {
        &self.transformed_sub_fovs
    }
    pub fn fully_visible_relative_squares_in_main_view_only(&self) -> StepSet {
        self.visible_relative_squares_in_main_view_only
            .iter()
            .filter(|(_, vis): &(&WorldStep, &SquareVisibility)| vis.is_fully_visible())
            .map(|(&square, _): (&WorldStep, &SquareVisibility)| square)
            .collect()
    }
    pub fn fully_visible_relative_squares_including_subviews(&self) -> StepSet {
        let mut all_visible = self.fully_visible_relative_squares_in_main_view_only();

        self.transformed_sub_fovs
            .iter()
            .for_each(|subview: &FieldOfViewResult| {
                let transform_from_subview = subview.view_transform_to(&self);
                let relative_squares_in_sub_frame =
                    subview.fully_visible_relative_squares_in_main_view_only();
                let visible_in_main_frame =
                    transform_from_subview.rotate_steps(&relative_squares_in_sub_frame);
                all_visible = union(&all_visible, &visible_in_main_frame);
            });
        all_visible
    }

    pub fn rounded_towards_full_visibility(&self, tolerance: f32) -> Self {
        let mut the_clone = self.clone();
        the_clone.visible_relative_squares_in_main_view_only = the_clone
            .visible_relative_squares_in_main_view_only
            .into_iter()
            .map(|(rel_square, visibility): (WorldStep, SquareVisibility)| {
                (
                    rel_square,
                    if visibility.is_nearly_or_fully_visible(tolerance) {
                        SquareVisibility::new_fully_visible()
                    } else {
                        visibility
                    },
                )
            })
            .collect();
        the_clone.transformed_sub_fovs = the_clone
            .transformed_sub_fovs
            .into_iter()
            .map(|sub_fov: FieldOfViewResult| sub_fov.rounded_towards_full_visibility(tolerance))
            .collect();
        the_clone
    }

    pub fn at_least_partially_visible_relative_squares_including_subviews(&self) -> StepSet {
        let top_view_visible = self.at_least_partially_visible_relative_squares_in_main_view_only();

        let mut all_visible = top_view_visible;

        for sub_view in &self.transformed_sub_fovs {
            let transform_from_sub_view = sub_view.view_transform_to(&self);
            let relative_squares_in_sub_frame =
                sub_view.at_least_partially_visible_relative_squares_in_main_view_only();
            let visible_in_main_frame =
                transform_from_sub_view.rotate_steps(&relative_squares_in_sub_frame);
            visible_in_main_frame.iter().for_each(|&step| {
                all_visible.insert(step);
            });
        }
        all_visible
    }
    pub fn at_least_partially_visible_relative_squares_in_main_view_only(&self) -> StepSet {
        set_of_keys(&self.visible_relative_squares_in_main_view_only)
    }

    pub fn only_partially_visible_relative_squares_in_main_view_only(&self) -> StepSet {
        self.visible_relative_squares_in_main_view_only
            .iter()
            .filter(|(_, vis)| !vis.is_fully_visible())
            .map(|(&square, _)| square)
            .collect()
    }
    pub fn visibilities_of_partially_visible_squares_in_main_view_only(
        &self,
    ) -> HashMap<WorldStep, SquareVisibility> {
        self.visible_relative_squares_in_main_view_only
            .iter()
            .filter(|(_, vis)| !vis.is_fully_visible())
            .map(|(square, vis)| (square.clone(), vis.clone()))
            .collect()
    }

    fn combined_main_view_only(&self, other: &Self, union_arcs: bool) -> Self {
        assert_eq!(
            self.root_square_with_direction(),
            other.root_square_with_direction()
        );

        // When merging two results that reach the same root through adjacent
        // portal-face slices, merge their view cones and recompute the affected
        // squares under the merged cones. Combining the per-square half-planes
        // instead (the old path) cannot represent the union of two
        // non-complementary partials and leaves a spurious partial (the
        // portal-depth black-block artifact).
        //
        // The cones are carried as a *set*: two stacked portals can contribute
        // disjoint arcs (their openings meet only at a corner), and a third
        // slice can bridge them. A single `union` of the current pair would drop
        // one slice, so a later merge would recompute its squares under an arc
        // that no longer covers them. Touching/overlapping fragments are merged
        // here; genuinely separated arcs (blocker gaps) are not.
        let mut combined_view_arcs: Vec<AngleInterval> = self.view_arcs.clone();
        combined_view_arcs.extend(other.view_arcs.iter().copied());
        let unioned_view_arcs: Option<Vec<AngleInterval>> = if union_arcs {
            Some(merge_contiguous_arc_intervals(combined_view_arcs.clone()))
        } else {
            None
        };
        let widen = |square: WorldStep, fallback: SquareVisibility| -> SquareVisibility {
            match &unioned_view_arcs {
                Some(arcs) => {
                    visibility_of_square_under_arc_intervals(arcs, square, self.center_offset)
                        .unwrap_or(fallback)
                }
                None => fallback,
            }
        };

        let squares_visible_in_only_one_view: StepSet = self
            .at_least_partially_visible_relative_squares_in_main_view_only()
            .symmetric_difference(
                &other.at_least_partially_visible_relative_squares_in_main_view_only(),
            )
            .copied()
            .collect();

        let visibility_of_squares_only_visible_in_self: StepVisibilityMap = self
            .visible_relative_squares_in_main_view_only
            .clone()
            .into_iter()
            .filter(|(square, _)| squares_visible_in_only_one_view.contains(square))
            .map(|(square, visibility)| (square, widen(square, visibility)))
            .collect();

        let visibility_of_squares_only_visible_in_other: StepVisibilityMap = other
            .visible_relative_squares_in_main_view_only
            .clone()
            .into_iter()
            .filter(|(square, _)| squares_visible_in_only_one_view.contains(square))
            .map(|(square, visibility)| (square, widen(square, visibility)))
            .collect();

        let all_visible_squares: StepSet = self
            .at_least_partially_visible_relative_squares_in_main_view_only()
            .union(&other.at_least_partially_visible_relative_squares_in_main_view_only())
            .copied()
            .collect();

        let squares_visible_in_both_views: StepSet = all_visible_squares
            .difference(&squares_visible_in_only_one_view)
            .copied()
            .collect();

        let visibility_of_squares_visible_in_both_views: StepVisibilityMap =
            squares_visible_in_both_views
                .into_iter()
                .map(|square| {
                    let partial_a = self
                        .visible_relative_squares_in_main_view_only
                        .get(&square)
                        .unwrap();
                    let partial_b = other
                        .visible_relative_squares_in_main_view_only
                        .get(&square)
                        .unwrap();
                    let combined = match &unioned_view_arcs {
                        Some(arcs) => {
                            visibility_of_square_under_arc_intervals(
                                arcs,
                                square,
                                self.center_offset,
                            )
                            .unwrap_or_else(|| {
                                partial_a.combined_increasing_visibility(partial_b)
                            })
                        }
                        None => partial_a.combined_increasing_visibility(partial_b),
                    };
                    (square, combined)
                })
                .collect();

        let mut all_visibilities: StepVisibilityMap = visibility_of_squares_only_visible_in_self;
        all_visibilities.extend(visibility_of_squares_only_visible_in_other);
        all_visibilities.extend(visibility_of_squares_visible_in_both_views);

        FieldOfViewResult {
            center_square: self.center_square,
            key_direction: self.key_direction,
            center_offset: self.center_offset,
            view_arcs: unioned_view_arcs.unwrap_or(combined_view_arcs),
            visible_relative_squares_in_main_view_only: all_visibilities,
            transformed_sub_fovs: vec![],
            frame_altitude_offset: self.frame_altitude_offset,
            frame_screen_offset: self.frame_screen_offset,
            flattened_visibilities_by_relative_square: OnceCell::new(),
            presented_visibilities_by_relative_square: RefCell::new(HashMap::new()),
        }
    }

    fn combined_sub_fovs(
        sub_fovs_1: &Vec<FieldOfViewResult>,
        sub_fovs_2: &Vec<FieldOfViewResult>,
    ) -> Vec<FieldOfViewResult> {
        let mut combined_sub_fovs = sub_fovs_1.clone();
        combined_sub_fovs.extend(sub_fovs_2.iter().cloned());

        // Group by transformed root and emit groups in a deterministic order
        // (BTreeMap on the pose sort key), so `transformed_sub_fovs` order does
        // not depend on hash-map iteration.
        let mut grouped_by_root: BTreeMap<(i32, i32, i32, i32, i32, i32), Vec<FieldOfViewResult>> =
            BTreeMap::new();
        for fov in combined_sub_fovs {
            let (x, y, dx, dy) = fov.root_square_with_direction().sort_key();
            grouped_by_root
                .entry((x, y, dx, dy, fov.frame_altitude_offset, fov.frame_screen_offset))
                .or_default()
                .push(fov);
        }

        grouped_by_root
            .into_values()
            .map(|fov_list| {
                fov_list
                    .into_iter()
                    .reduce(|acc: FieldOfViewResult, next_fov: FieldOfViewResult| {
                        acc.combined_with_unioning_arcs(&next_fov)
                    })
                    .unwrap()
            })
            .collect()
    }

    pub fn combined_with(&self, other: &Self) -> Self {
        assert_eq!(
            self.root_square_with_direction(),
            other.root_square_with_direction()
        );

        let mut top_view_combined_fov = self.combined_main_view_only(other, false);

        top_view_combined_fov.transformed_sub_fovs =
            Self::combined_sub_fovs(&self.transformed_sub_fovs, &other.transformed_sub_fovs);

        top_view_combined_fov
    }

    /// Like [`combined_with`], but unions the two view cones when they overlap
    /// or touch. Used only when merging results that reach the same root via
    /// portal faces (see `combined_sub_fovs`); the top-level octant fold and
    /// blocker splits must keep their distinct arcs.
    fn combined_with_unioning_arcs(&self, other: &Self) -> Self {
        assert_eq!(
            self.root_square_with_direction(),
            other.root_square_with_direction()
        );

        let mut top_view_combined_fov = self.combined_main_view_only(other, true);

        top_view_combined_fov.transformed_sub_fovs =
            Self::combined_sub_fovs(&self.transformed_sub_fovs, &other.transformed_sub_fovs);

        top_view_combined_fov
    }

    #[allow(dead_code)]
    fn without_sub_views(&self) -> Self {
        FieldOfViewResult {
            center_square: self.center_square,
            key_direction: self.key_direction,
            center_offset: self.center_offset,
            view_arcs: self.view_arcs.clone(),
            visible_relative_squares_in_main_view_only: self
                .visible_relative_squares_in_main_view_only
                .clone(),
            transformed_sub_fovs: vec![],
            frame_altitude_offset: self.frame_altitude_offset,
            frame_screen_offset: self.frame_screen_offset,
            flattened_visibilities_by_relative_square: OnceCell::new(),
            presented_visibilities_by_relative_square: RefCell::new(HashMap::new()),
        }
    }

    pub fn can_fully_and_seamlessly_see_relative_square(&self, step: WorldStep) -> bool {
        let visibility = self.visibilities_of_relative_square(step);
        return visibility.len() == 1
            && visibility
                .get(0)
                .unwrap()
                .square_visibility_in_absolute_frame()
                .is_fully_visible();
    }

    pub fn can_see_relative_square(&self, step: WorldStep) -> bool {
        !self.visibilities_of_relative_square(step).is_empty()
    }

    /// The topmost visibility at `relative_square`, in the same draw order the
    /// renderer uses (topmost visibility last). Carries the absolute square
    /// *and* the frame it was reached through
    /// (`absolute_fov_center_square` / `portal_rotation_from_relative_to_absolute`),
    /// which callers need to place content consistently across portals.
    ///
    /// Returns `None` when the relative square is not visible at all.
    pub fn resolved_visibility(
        &self,
        relative_square: WorldStep,
    ) -> Option<PositionedSquareVisibilityInFov> {
        self.cell_visibility_plan(relative_square).resolved()
    }

    /// Bottom-to-top visibility layers owning `relative_square`.
    pub fn cell_visibility_plan(&self, relative_square: WorldStep) -> CellVisibilityPlan<'_> {
        let layers = self
            .flattened_visibilities()
            .get(&relative_square)
            .map(Vec::as_slice)
            .unwrap_or(&[]);
        CellVisibilityPlan {
            relative_square,
            layers,
        }
    }

    /// Topmost visibility at `relative_square` whose view frame matches
    /// `source` (root square, rotation, and altitude).
    pub fn matching_target_visibility(
        &self,
        relative_square: WorldStep,
        source: &PositionedSquareVisibilityInFov,
    ) -> Option<PositionedSquareVisibilityInFov> {
        self.cell_visibility_plan(relative_square)
            .matching_frame(source.view_frame())
    }

    /// Visibility layers presented at a screen-space relative cell after each
    /// frame's presentation screen offset is applied. Ordered bottom-to-top by
    /// the same draw-order key as the map-space plan.
    fn presented_visibilities(
        &self,
        toward_camera: WorldStep,
    ) -> Rc<HashMap<WorldStep, Vec<PositionedSquareVisibilityInFov>>> {
        if let Some(cached) = self
            .presented_visibilities_by_relative_square
            .borrow()
            .get(&toward_camera)
        {
            return Rc::clone(cached);
        }
        let mut presented: HashMap<WorldStep, Vec<PositionedSquareVisibilityInFov>> =
            HashMap::new();
        for visibility in self.flattened_visibilities().values().flatten() {
            presented
                .entry(visibility.presented_relative_square(toward_camera))
                .or_default()
                .push(*visibility);
        }
        for layers in presented.values_mut() {
            layers.sort_by_key(Self::draw_order_key);
        }
        let presented = Rc::new(presented);
        self.presented_visibilities_by_relative_square
            .borrow_mut()
            .insert(toward_camera, Rc::clone(&presented));
        presented
    }

    pub fn presented_layers_at(
        &self,
        presented_relative: WorldStep,
        toward_camera: WorldStep,
    ) -> Vec<PositionedSquareVisibilityInFov> {
        self.presented_visibilities(toward_camera)
            .get(&presented_relative)
            .cloned()
            .unwrap_or_default()
    }

    pub fn presented_resolved_visibility(
        &self,
        presented_relative: WorldStep,
        toward_camera: WorldStep,
    ) -> Option<PositionedSquareVisibilityInFov> {
        self.presented_layers_at(presented_relative, toward_camera)
            .last()
            .copied()
    }

    pub fn presented_matching_target_visibility(
        &self,
        presented_relative: WorldStep,
        source: &PositionedSquareVisibilityInFov,
        toward_camera: WorldStep,
    ) -> Option<PositionedSquareVisibilityInFov> {
        self.presented_layers_at(presented_relative, toward_camera)
            .into_iter()
            .rev()
            .find(|visibility| visibility.view_frame() == source.view_frame())
    }

    /// Distinct view frames present in this result, with the deepest portal
    /// depth seen through each frame. Deterministic order.
    pub fn view_frame_depths(&self) -> Vec<(ViewFrame, u32)> {
        let root_frame = ViewFrame {
            root: self.root_square(),
            rotation: QuarterTurnsAnticlockwise::default(),
            altitude_offset: self.frame_altitude_offset,
            screen_offset: self.frame_screen_offset,
        };
        let mut frames: HashMap<ViewFrame, u32> = HashMap::new();
        frames.insert(root_frame, 0);
        for visibility in self.flattened_visibilities().values().flatten() {
            frames
                .entry(visibility.view_frame())
                .and_modify(|depth| *depth = (*depth).max(visibility.portal_depth()))
                .or_insert(visibility.portal_depth());
        }
        let mut frames: Vec<_> = frames.into_iter().collect();
        frames.sort_by_key(|&(frame, depth)| (frame.sort_key(), depth));
        frames
    }

    /// Compatibility view for callers that want the tuple form.
    pub fn view_frames_with_altitude(
        &self,
    ) -> Vec<(WorldSquare, QuarterTurnsAnticlockwise, i32, u32)> {
        self.view_frame_depths()
            .into_iter()
            .map(|(frame, depth)| {
                (
                    frame.root,
                    frame.rotation,
                    frame.altitude_offset,
                    depth,
                )
            })
            .collect()
    }

    /// View frames visible at portal depth > 0, used for shadow attribution.
    pub fn portal_view_frames(&self) -> Vec<ViewFrame> {
        self.view_frame_depths()
            .into_iter()
            .filter(|&(_, depth)| depth > 0)
            .map(|(frame, _)| frame)
            .collect()
    }

    /// Attribute a completely unseen cell to the first sight-blocking column on
    /// a portal view frame's ray. When that blocker is itself visible at portal
    /// depth > 0 in the same frame, the shadow inherits the blocker's portal
    /// depth so occluded void beyond a portal-owned blocker still reads as
    /// being at that portal depth (issue 0045). Uses the same blocker source as
    /// the FOV so shadow and visibility rules cannot drift apart.
    pub fn portal_shadow_blocker(
        &self,
        relative: WorldStep,
        sight_radius: u32,
        portal_frames: &[ViewFrame],
        blocker_source: &dyn FovBlockerSource,
    ) -> Option<(WorldSquare, u32)> {
        for &frame in portal_frames {
            let local_relative = utility::rotated_n_quarter_turns_counter_clockwise(
                relative,
                frame.rotation.quarter_turns(),
            );
            if local_relative.x.abs() > sight_radius as i32
                || local_relative.y.abs() > sight_radius as i32
            {
                continue;
            }
            let target = frame.root + local_relative;
            let blockers = blocker_source.blockers_for_offset(frame.altitude_offset);
            let mut blocker = None;
            for (bx, by) in
                line_drawing::Bresenham::new((frame.root.x, frame.root.y), (target.x, target.y))
            {
                let square = point2(bx, by);
                if square == frame.root {
                    continue;
                }
                if blockers.contains(&square) {
                    blocker = Some(square);
                    break;
                }
            }
            let Some(blocker) = blocker else {
                continue;
            };
            let tint_depth = self
                .visibilities_of_absolute_square(blocker)
                .into_iter()
                .filter(|visibility| visibility.view_frame() == frame)
                .map(|visibility| visibility.portal_depth())
                .filter(|&depth| depth > 0)
                .max();
            if let Some(depth) = tint_depth {
                return Some((blocker, depth));
            }
        }
        None
    }

    /// The absolute square actually seen at `relative_square`, chosen in the
    /// same draw order the renderer uses (topmost visibility last). A portal
    /// can map an apparent on-board square to off-board void and vice versa,
    /// so callers that ask "is this cell board or void?" must use this rather
    /// than the portal-unaware `root + relative_square` projection.
    ///
    /// Returns `None` when the relative square is not visible at all.
    pub fn resolved_absolute_square(&self, relative_square: WorldStep) -> Option<WorldSquare> {
        self.resolved_visibility(relative_square)
            .map(|visibility| visibility.absolute_square())
    }

    /// Every view frame in this result as `(root, rotation)`, derived from the
    /// same flattened visibilities as [`view_frames_with_altitude`]. A
    /// portal-heavy scene can reach the same region through several frames or
    /// depths; deduplicating by root and rotation keeps the starfield's
    /// per-frame pass deterministic. Altitude is deliberately omitted because
    /// the starfield's parallax depends only on camera position and rotation.
    pub fn view_frames(&self) -> Vec<(WorldSquare, QuarterTurnsAnticlockwise)> {
        let mut frames: Vec<_> = self
            .view_frame_depths()
            .into_iter()
            .map(|(frame, _depth)| (frame.root, frame.rotation))
            .collect();
        frames.sort_by_key(|(square, rotation)| (square.x, square.y, rotation.quarter_turns()));
        frames.dedup();
        frames
    }

    pub fn visibilities_of_absolute_square(
        &self,
        world_square: WorldSquare,
    ) -> Vec<PositionedSquareVisibilityInFov> {
        let rel_square: WorldStep = world_square - self.root_square();
        // Due to portals, this may see the same square multiple times
        let mut visibilities = vec![];
        if let Some(visibility_in_untransformed_view) =
            self.visibility_of_relative_square_in_main_view(rel_square)
        {
            let mut visibility = PositionedSquareVisibilityInFov::new_in_top_view(
                visibility_in_untransformed_view,
                world_square,
                rel_square,
            );
            visibility.frame_altitude_offset = self.frame_altitude_offset;
            visibility.frame_screen_offset = self.frame_screen_offset;
            visibilities.push(visibility);
        }

        self.transformed_sub_fovs
            .iter()
            .for_each(|sub_fov: &FieldOfViewResult| {
                let forward_rotation = self.view_transform_to(sub_fov).rotation();
                let mut sub_visibilities = sub_fov
                    .visibilities_of_absolute_square(world_square)
                    .into_iter()
                    .map(|pos_vis: PositionedSquareVisibilityInFov| {
                        pos_vis.one_portal_deeper(forward_rotation)
                    })
                    .collect_vec();
                visibilities.append(&mut sub_visibilities);
            });
        visibilities
    }
    pub fn can_see_absolute_square(&self, world_square: WorldSquare) -> bool {
        !self
            .visibilities_of_absolute_square(world_square)
            .is_empty()
    }

    pub fn relative_to_absolute_from_main_view_only(
        &self,
        rel_square: WorldStep,
    ) -> Option<WorldSquare> {
        if self
            .visible_relative_squares_in_main_view_only
            .keys()
            .contains(&rel_square)
        {
            Some(self.root_square() + rel_square)
        } else {
            None
        }
    }

    fn visibility_of_relative_square_in_main_view(
        &self,
        relative_square: WorldStep,
    ) -> Option<SquareVisibility> {
        self.visible_relative_squares_in_main_view_only
            .get(&relative_square)
            .copied()
    }

    fn collect_flattened_visibilities(
        &self,
        rotation_from_root: QuarterTurnsAnticlockwise,
        portal_depth: u32,
        out: &mut HashMap<WorldStep, Vec<PositionedSquareVisibilityInFov>>,
    ) {
        for (&relative_square, &square_visibility) in
            &self.visible_relative_squares_in_main_view_only
        {
            let root_relative_square = rotated_n_quarter_turns_counter_clockwise(
                relative_square,
                -rotation_from_root.quarter_turns(),
            );
            let visibility = PositionedSquareVisibilityInFov {
                square_visibility_in_absolute_frame: square_visibility,
                relative_square: root_relative_square,
                absolute_square: self.root_square() + relative_square,
                portal_depth,
                portal_rotation_from_relative_to_absolute: rotation_from_root,
                frame_altitude_offset: self.frame_altitude_offset,
                frame_screen_offset: self.frame_screen_offset,
            };
            out.entry(root_relative_square).or_default().push(visibility);
        }
        for sub_view in &self.transformed_sub_fovs {
            let forward_rotation = self.view_transform_to(sub_view).rotation();
            sub_view.collect_flattened_visibilities(
                rotation_from_root + forward_rotation,
                portal_depth + 1,
                out,
            );
        }
    }

    fn flattened_visibilities(
        &self,
    ) -> &HashMap<WorldStep, Vec<PositionedSquareVisibilityInFov>> {
        self.flattened_visibilities_by_relative_square
            .get_or_init(|| {
                let mut flattened = HashMap::new();
                self.collect_flattened_visibilities(
                    QuarterTurnsAnticlockwise::default(),
                    0,
                    &mut flattened,
                );
                for layers in flattened.values_mut() {
                    layers.sort_by_key(Self::draw_order_key);
                }
                flattened
            })
    }

    pub fn visibilities_of_relative_square(
        &self,
        relative_square: WorldStep,
    ) -> Vec<PositionedSquareVisibilityInFov> {
        self.flattened_visibilities()
            .get(&relative_square)
            .cloned()
            .unwrap_or_default()
    }

    pub fn add_visible_square(&mut self, relative_square: WorldStep, visibility: SquareVisibility) {
        self.visible_relative_squares_in_main_view_only
            .insert(relative_square, visibility);
        self.flattened_visibilities_by_relative_square.take();
    }

    pub fn add_fully_visible_square(&mut self, relative_square: WorldStep) {
        self.visible_relative_squares_in_main_view_only
            .insert(relative_square, SquareVisibility::new_fully_visible());
        self.flattened_visibilities_by_relative_square.take();
    }

    /// Ordering within one relative square: layers covering complementary
    /// halves are independent; portal depth picks the portal layer as topmost
    /// for tinting/ownership, then absolute square/rotation break ties
    /// deterministically. This is not a cross-cell occlusion rule.
    fn draw_order_key(pos_vis: &PositionedSquareVisibilityInFov) -> (u32, i32, i32, i32) {
        (
            pos_vis.portal_depth(),
            pos_vis.absolute_square().x,
            pos_vis.absolute_square().y,
            pos_vis
                .portal_rotation_from_relative_to_absolute
                .quarter_turns(),
        )
    }

    pub fn sorted_by_draw_order(
        visibilities: Vec<PositionedSquareVisibilityInFov>,
    ) -> Vec<PositionedSquareVisibilityInFov> {
        // Total order: higher portal depth is drawn later/on top (the deepest
        // view wins `resolved_visibility`), then a deterministic tie-break so
        // equal-depth visibilities do not depend on hash iteration order.
        visibilities
            .into_iter()
            .sorted_by_key(Self::draw_order_key)
            .collect_vec()
    }

    pub fn drawable_at_relative_square(
        &self,
        relative_square: WorldStep,
        maybe_drawable_map: Option<&HashMap<WorldSquare, DrawableEnum>>,
        tint_portals: bool,
        render_portals_with_line_of_sight: bool,
    ) -> Option<DrawableEnum> {
        let legacy_sorted;
        let visibilities: &[PositionedSquareVisibilityInFov] = if render_portals_with_line_of_sight {
            self.cell_visibility_plan(relative_square).layers()
        } else {
            legacy_sorted = Self::sorted_by_draw_order(
                self.visibilities_of_absolute_square(self.root_square() + relative_square),
            );
            &legacy_sorted
        };
        let maybe_drawable: Option<DrawableEnum> = visibilities
            .iter()
            .filter(|&vis: &&PositionedSquareVisibilityInFov| {
                if let Some(drawable_map) = maybe_drawable_map {
                    drawable_map.contains_key(&vis.absolute_square())
                } else {
                    true
                }
            })
            .map(|&positioned_visibility: &PositionedSquareVisibilityInFov| {
                let mut drawable: DrawableEnum = if let Some(drawable_map) = maybe_drawable_map {
                    drawable_map
                        .get(&positioned_visibility.absolute_square())
                        .unwrap()
                        .rotated(
                            -positioned_visibility
                                .portal_rotation_from_relative_to_absolute
                                .quarter_turns(),
                        )
                } else {
                    // SolidColorDrawable::new(GREY).to_enum()
                    // SolidColorDrawable::new(number_to_hue_rotation(
                    //     better_angle_from_x_axis(
                    //         (positioned_visibility.absolute_square - self.root_square()).to_f32(),
                    //     )
                    //     .to_degrees(),
                    //     360.0,
                    // ))
                    // .to_enum()
                    SolidColorDrawable::new(number_to_hue_rotation(
                        king_distance(positioned_visibility.absolute_square - self.root_square())
                            as f32,
                        10.0,
                    ))
                    .to_enum()
                };
                if !positioned_visibility
                    .square_visibility_in_absolute_frame()
                    .is_fully_visible()
                {
                    drawable = DrawableEnum::PartialVisibility(
                        PartialVisibilityDrawable::from_partially_visible_drawable(
                            &drawable,
                            if render_portals_with_line_of_sight {
                                positioned_visibility.square_visibility_in_relative_frame()
                            } else {
                                positioned_visibility.square_visibility_in_absolute_frame()
                            },
                        ),
                    )
                };
                if tint_portals {
                    drawable = drawable.tinted(
                        RED,
                        portal_tint_strength(positioned_visibility.portal_depth()),
                    );
                }
                drawable
            })
            .reduce(|bottom, top| top.drawn_over(&bottom));
        maybe_drawable
    }

    pub fn relative_limits_lower_left_and_upper_right(&self) -> [[i32; 2]; 2] {
        let squares = self.at_least_partially_visible_relative_squares_including_subviews();
        let xmin = squares.iter().map(|p| p.x).min().unwrap();
        let xmax = squares.iter().map(|p| p.x).max().unwrap();
        let ymin = squares.iter().map(|p| p.y).min().unwrap();
        let ymax = squares.iter().map(|p| p.y).max().unwrap();
        [[xmin, ymin], [xmax, ymax]]
    }
}

struct OctantFOVSquareSequenceIter {
    outward_dir: WorldStep,
    across_dir: WorldStep,
    next_step_number: u32,
}

impl OctantFOVSquareSequenceIter {
    // one_before_starting_square is useful for skipping the vec2(0, 0) square.
    pub fn new(octant: Octant, next_step_number: u32) -> Self {
        let (outward_dir, across_dir) = octant.outward_and_across_directions();

        OctantFOVSquareSequenceIter {
            outward_dir,
            across_dir,
            next_step_number,
        }
    }

    fn next_out_and_across_steps(next_step_number: u32) -> (u32, u32) {
        // Each outward ring `dx` yields `dy` in 0..=dx+1 (one square past the octant's
        // diagonal), so that squares whose *angular* extent straddles the octant
        // boundary when viewed from a fractional center offset are still visited by
        // both neighboring octants.  Squares that don't actually overlap the octant's
        // view arc are filtered out later by the arc-overlap check.
        let mut dx: u32 = 0;
        let mut remaining: u32 = next_step_number;
        while remaining > dx + 1 {
            remaining -= dx + 2;
            dx += 1;
        }
        (dx, remaining)
    }
}

impl Iterator for OctantFOVSquareSequenceIter {
    type Item = WorldStep;

    fn next(&mut self) -> Option<Self::Item> {
        let (outward_steps, across_steps) = Self::next_out_and_across_steps(self.next_step_number);
        let relative_square =
            self.outward_dir * outward_steps as i32 + self.across_dir * across_steps as i32;

        self.next_step_number += 1;

        Some(relative_square)
    }
}

/// A square whose visibility disagrees across the portal-recursion views that
/// reach it (roadmap W.D).
#[derive(Debug, Clone)]
pub struct FovInvariantViolation {
    pub relative_square: WorldStep,
    pub absolute_square: WorldSquare,
    pub detail: String,
}

impl std::fmt::Display for FovInvariantViolation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "rel({},{}) abs({},{}): {}",
            self.relative_square.x,
            self.relative_square.y,
            self.absolute_square.x,
            self.absolute_square.y,
            self.detail
        )
    }
}

/// Check FOV self-consistency (roadmap W.D). The invariant that catches the
/// portal-depth partial-visibility artifact: a given absolute square must not
/// be *fully* visible in one portal view (depth) while being only *partially*
/// visible in another — visibility is a property of the square and the
/// viewpoint, not of the path the portal recursion took to reach it.
pub fn fov_visibility_consistency_violations(
    fov: &FieldOfViewResult,
) -> Vec<FovInvariantViolation> {
    let [lower, upper] = fov.relative_limits_lower_left_and_upper_right();
    // Group *across* all relative squares: the bug is that the same absolute
    // square is fully visible via one relative square/depth and partially via
    // another.
    let mut by_absolute: HashMap<WorldSquare, (bool, bool, Vec<WorldStep>)> = HashMap::new();
    for x in lower[0]..=upper[0] {
        for y in lower[1]..=upper[1] {
            let relative_square = WorldStep::new(x, y);
            for visibility in fov.visibilities_of_relative_square(relative_square) {
                let entry = by_absolute
                    .entry(visibility.absolute_square())
                    .or_insert((false, false, Vec::new()));
                if visibility.square_visibility_in_absolute_frame().is_fully_visible() {
                    entry.0 = true;
                } else {
                    entry.1 = true;
                    entry.2.push(relative_square);
                }
            }
        }
    }

    let mut violations = Vec::new();
    for (absolute_square, (has_full, has_partial, partial_relatives)) in by_absolute {
        if has_full && has_partial {
            for relative_square in partial_relatives {
                violations.push(FovInvariantViolation {
                    relative_square,
                    absolute_square,
                    detail: "square is fully visible via one portal depth/relative square but partially visible via another".to_string(),
                });
            }
        }
    }
    violations
}
/// One portal-recursion step recorded by [`FovTrace`]. Captures the values
/// that are otherwise only local to the recursion, so an artifact can be
/// traced across depths (roadmap W.C).
#[derive(Debug, Clone)]
pub struct FovTraceNode {
    pub depth: u32,
    pub relative_square: WorldStep,
    pub absolute_square: WorldSquare,
    pub octant: Octant,
    pub view_arc: AngleInterval,
    pub visible_arc_of_portal: Option<AngleInterval>,
    pub transformed_visible_arc_of_portal: Option<AngleInterval>,
    pub transformed_center_square: Option<WorldSquare>,
    pub transformed_center_direction: Option<OrthogonalWorldStep>,
    pub rotation_quarter_turns: i32,
}

/// Flat, depth-tagged record of a portal-recursive FOV computation. Nodes are
/// pushed as portals are crossed; `depth` lets callers reconstruct the tree.
#[derive(Debug, Clone, Default)]
pub struct FovTrace {
    pub nodes: Vec<FovTraceNode>,
}

impl FovTrace {
    /// Indented, one line per node. Arc widths are shown in degrees.
    pub fn to_tree_string(&self) -> String {
        let mut out = String::new();
        for node in &self.nodes {
            let indent = "  ".repeat(node.depth as usize);
            out.push_str(&format!(
                "{indent}depth {} rel({},{}) abs({},{}) octant {:?} view_arc [{:.3}..{:.3}]deg",
                node.depth,
                node.relative_square.x,
                node.relative_square.y,
                node.absolute_square.x,
                node.absolute_square.y,
                node.octant,
                node.view_arc.clockwise_end().to_degrees(),
                node.view_arc.anticlockwise_end().to_degrees(),
            ));
            if let Some(arc) = node.transformed_visible_arc_of_portal {
                out.push_str(&format!(
                    " via_portal_arc [{:.3}..{:.3}]deg",
                    arc.clockwise_end().to_degrees(),
                    arc.anticlockwise_end().to_degrees(),
                ));
            }
            if let Some(center) = node.transformed_center_square {
                out.push_str(&format!(
                    " center({},{}) rot {}",
                    center.x, center.y, node.rotation_quarter_turns
                ));
            }
            out.push('\n');
        }
        out
    }

    /// Minimal JSON array of nodes, for `snapshot_tool`/external tooling.
    pub fn to_json(&self) -> String {
        let nodes: Vec<String> = self
            .nodes
            .iter()
            .map(|node| {
                let opt_arc = |arc: Option<AngleInterval>| match arc {
                    Some(arc) => format!(
                        "[{}, {}]",
                        arc.clockwise_end().to_degrees(),
                        arc.anticlockwise_end().to_degrees()
                    ),
                    None => "null".to_string(),
                };
                format!(
                    "{{\"depth\": {}, \"relative\": [{}, {}], \"absolute\": [{}, {}], \"octant\": {:?}, \"rotation\": {}, \"view_arc\": [{}, {}], \"visible_arc_of_portal\": {}, \"transformed_visible_arc_of_portal\": {}}}",
                    node.depth,
                    node.relative_square.x,
                    node.relative_square.y,
                    node.absolute_square.x,
                    node.absolute_square.y,
                    node.octant,
                    node.rotation_quarter_turns,
                    node.view_arc.clockwise_end().to_degrees(),
                    node.view_arc.anticlockwise_end().to_degrees(),
                    opt_arc(node.visible_arc_of_portal),
                    opt_arc(node.transformed_visible_arc_of_portal),
                )
            })
            .collect();
        format!("[{}]", nodes.join(", "))
    }
}

pub fn field_of_view_within_arc_in_single_octant(
    sight_blockers: &SquareSet,
    portal_geometry: &PortalGeometry,
    center_square: WorldSquare,
    key_direction: OrthogonalWorldStep,
    center_offset: WorldMove,
    radius: u32,
    octant: Octant,
    view_arc: AngleInterval,
    starting_step_in_fov_sequence: u32,
    depth: u32,
    trace: Option<&mut FovTrace>,
) -> FieldOfViewResult {
    let fixed_blockers = FixedBlockers(Rc::new(sight_blockers.clone()));
    field_of_view_within_arc_in_single_octant_impl(
        sight_blockers,
        portal_geometry,
        center_square,
        key_direction,
        center_offset,
        radius,
        octant,
        view_arc,
        starting_step_in_fov_sequence,
        depth,
        0,
        0,
        &HashMap::new(),
        &fixed_blockers,
        trace,
    )
}

/// One octant of the portal-recursive FOV. `radius` is the sight radius and is
/// re-applied from each sub-view's transformed centre; the recursion is bounded
/// because deeper frames start past the near field and each frame scans only
/// `radius` squares (see `docs/PERFORMANCE.md` "Depth bound").
#[allow(clippy::too_many_arguments)]
fn field_of_view_within_arc_in_single_octant_impl(
    sight_blockers: &SquareSet,
    portal_geometry: &PortalGeometry,
    center_square: WorldSquare,
    key_direction: OrthogonalWorldStep,
    center_offset: WorldMove,
    radius: u32,
    octant: Octant,
    view_arc: AngleInterval,
    starting_step_in_fov_sequence: u32,
    depth: u32,
    frame_altitude_offset: i32,
    frame_screen_offset: i32,
    portal_altitude_infos: &HashMap<Portal, PortalAltitudeInfo>,
    blocker_source: &dyn FovBlockerSource,
    mut trace: Option<&mut FovTrace>,
) -> FieldOfViewResult {
    let mut fov_result = FieldOfViewResult::new_empty_fov_with_root(center_square, key_direction);
    fov_result.center_offset = center_offset;
    fov_result.view_arcs = vec![view_arc];
    fov_result.frame_altitude_offset = frame_altitude_offset;
    fov_result.frame_screen_offset = frame_screen_offset;

    // TODO: Stop being an iterator, just be a function
    let rel_squares_in_fov_sequence =
        OctantFOVSquareSequenceIter::new(octant, starting_step_in_fov_sequence);

    let max_extent = radius as f32;

    let mut next_step_in_fov_sequence = starting_step_in_fov_sequence;
    for relative_square in rel_squares_in_fov_sequence {
        next_step_in_fov_sequence += 1;
        let out_of_range = relative_square.x.abs() as f32 > max_extent
            || relative_square.y.abs() as f32 > max_extent;
        if out_of_range {
            break;
        }

        let absolute_square = center_square + relative_square;

        let view_arc_of_this_square = if relative_square == STEP_ZERO {
            AngleInterval::from_octant(octant)
        } else {
            AngleInterval::from_square_and_center_offset(relative_square, center_offset)
        };

        if !view_arc_of_this_square.overlaps_other_by_at_least_this_much(
            view_arc,
            Angle::degrees(NARROWEST_VIEW_CONE_ALLOWED_IN_DEGREES),
        ) {
            continue;
        }

        let maybe_visibility_of_this_square: Option<SquareVisibility> =
            if relative_square == STEP_ZERO {
                Some(SquareVisibility::new_fully_visible())
            } else {
                visibility_of_offset_square(view_arc, relative_square, center_offset)
            };

        if let Some(visibility_of_this_square) = maybe_visibility_of_this_square {
            fov_result.add_visible_square(relative_square, visibility_of_this_square);
        } else {
            continue;
        }

        let square_blocks_sight = sight_blockers.contains(&absolute_square);
        let square_has_portal = portal_geometry.square_has_portal_entrance(absolute_square);

        let maybe_view_blocking_arc: Option<AngleInterval>;

        // portals are on inside faces of squares, while stepping out of a square, so if a block has a sight blocker and a portal, the sight blocker takes priority
        if square_blocks_sight {
            maybe_view_blocking_arc = Some(view_arc_of_this_square);
        } else if square_has_portal {
            let portals_for_square: Vec<Portal> =
                portal_geometry.portals_entering_from_square(absolute_square);

            // portals are only visible if you see the entrance from the correct side
            let portals_at_square_facing_viewer: Vec<Portal> = portals_for_square
                .into_iter()
                .filter(|portal| {
                    unit_vector_from_angle(view_arc.center_angle())
                        .cast_unit()
                        .dot(portal.entrance().direction().step().to_f32())
                        > 0.0
                })
                .collect();

            // Break the view arc around the (up to 2) portals and recurse.
            // Kept as an order-preserving Vec (`portals_entering_from_square`
            // is sorted by entrance) so sub-view order is deterministic.
            let portal_view_arcs: Vec<(Portal, AngleInterval)> = portals_at_square_facing_viewer
                .iter()
                .map(|&portal: &Portal| {
                    (
                        portal,
                        AngleInterval::from_square_face_and_center_offset(
                            relative_square,
                            portal.entrance().direction(),
                            center_offset,
                        ),
                    )
                })
                .collect();

            let significantly_visible_portals_in_sight: Vec<(Portal, AngleInterval)> =
                portal_view_arcs
                    .iter()
                    .filter(|entry: &&(Portal, AngleInterval)| {
                        entry.1.overlaps_other_by_at_least_this_much(
                            view_arc,
                            Angle::degrees(NARROWEST_VIEW_CONE_ALLOWED_IN_DEGREES),
                        )
                    })
                    .cloned()
                    .collect();

            significantly_visible_portals_in_sight.into_iter().for_each(
                |(portal, portal_view_arc): (Portal, AngleInterval)| {
                    let transform = portal.get_transform();
                    let transformed_center =
                        transform.transform_pose(SquareWithOrthogonalDir::from_square_and_step(
                            center_square,
                            key_direction.into(),
                        ));
                    let visible_arc_of_portal = view_arc.intersection(portal_view_arc);
                    let transformed_visible_arc_of_portal =
                        transform.transform_arc(visible_arc_of_portal);
                    let rotated_center_offset = rotated_n_quarter_turns_counter_clockwise(
                        center_offset,
                        transform.rotation().quarter_turns(),
                    );
                    if let Some(trace) = trace.as_deref_mut() {
                        // One node per portal crossing, describing the sub-view
                        // entered: `depth` is the child level, `view_arc` is the
                        // child's incoming (transformed) arc, and
                        // `visible_arc_of_portal` is the arc in the parent frame.
                        trace.nodes.push(FovTraceNode {
                            depth: depth + 1,
                            relative_square,
                            absolute_square,
                            octant,
                            view_arc: transformed_visible_arc_of_portal,
                            visible_arc_of_portal: Some(visible_arc_of_portal),
                            transformed_visible_arc_of_portal: Some(
                                transformed_visible_arc_of_portal,
                            ),
                            transformed_center_square: Some(transformed_center.square()),
                            transformed_center_direction: Some(transformed_center.direction()),
                            rotation_quarter_turns: transform.rotation().quarter_turns(),
                        });
                    }
                    let portal_info = portal_altitude_infos
                        .get(&portal)
                        .copied()
                        .unwrap_or_default();
                    let child_altitude_offset =
                        frame_altitude_offset + portal_info.altitude_delta;
                    let child_screen_offset =
                        frame_altitude_offset - portal_info.entrance_altitude_offset;
                    let child_blockers = blocker_source.blockers_for_offset(child_altitude_offset);
                    let sub_arc_fov = field_of_view_within_arc_in_single_octant_impl(
                        &child_blockers,
                        portal_geometry,
                        transformed_center.square(),
                        transformed_center.direction(),
                        rotated_center_offset,
                        radius,
                        transform.transform_octant(octant),
                        transformed_visible_arc_of_portal,
                        next_step_in_fov_sequence,
                        depth + 1,
                        child_altitude_offset,
                        child_screen_offset,
                        portal_altitude_infos,
                        blocker_source,
                        trace.as_deref_mut(),
                    );
                    fov_result.transformed_sub_fovs.push(sub_arc_fov);
                },
            );

            // a max of two portals are visible in one square, touching each other at a corner
            if portals_at_square_facing_viewer.len() > 0 {
                // TODO: turn this into a constructor for angleintervals
                let combined_view_arc_of_portals: AngleInterval = if portal_view_arcs.len() == 1 {
                    portal_view_arcs[0].1
                } else if portal_view_arcs.len() == 2 {
                    portal_view_arcs[0].1.union(portal_view_arcs[1].1)
                } else {
                    panic!(
                        "There should be exactly one or two portals here.  found {}: {:?}",
                        portal_view_arcs.len(),
                        portal_view_arcs
                    );
                };
                maybe_view_blocking_arc = Some(combined_view_arc_of_portals);
            } else {
                maybe_view_blocking_arc = None;
            };
        } else {
            maybe_view_blocking_arc = None;
        }

        if let Some(view_blocking_arc) = maybe_view_blocking_arc {
            // split arc and recurse
            let view_arcs_around_blocker: Vec<AngleInterval> = view_arc.subtract(view_blocking_arc);
            view_arcs_around_blocker
                .into_iter()
                .filter(|new_sub_arc| new_sub_arc.width().to_degrees() > 0.01)
                .for_each(|new_sub_arc| {
                    let sub_arc_fov = field_of_view_within_arc_in_single_octant_impl(
                        sight_blockers,
                        portal_geometry,
                        center_square,
                        key_direction,
                        center_offset,
                        radius,
                        octant,
                        new_sub_arc,
                        next_step_in_fov_sequence,
                        depth,
                        frame_altitude_offset,
                        frame_screen_offset,
                        portal_altitude_infos,
                        blocker_source,
                        trace.as_deref_mut(),
                    );
                    fov_result = fov_result.combined_with(&sub_arc_fov);
                });
            break;
        }
    }
    fov_result
}

pub fn single_octant_field_of_view(
    center_square: WorldSquare,
    center_offset: WorldMove,
    radius: u32,
    octant: Octant,
    sight_blockers: &HashSet<WorldSquare>,
    portal_geometry: &PortalGeometry,
) -> FieldOfViewResult {
    single_octant_field_of_view_traced(
        center_square,
        center_offset,
        radius,
        octant,
        sight_blockers,
        portal_geometry,
        None,
    )
}

pub fn single_octant_field_of_view_traced(
    center_square: WorldSquare,
    center_offset: WorldMove,
    radius: u32,
    octant: Octant,
    sight_blockers: &HashSet<WorldSquare>,
    portal_geometry: &PortalGeometry,
    trace: Option<&mut FovTrace>,
) -> FieldOfViewResult {
    let fixed_blockers = FixedBlockers(Rc::new(sight_blockers.clone()));
    single_octant_field_of_view_traced_with_altitude(
        center_square,
        center_offset,
        radius,
        octant,
        sight_blockers,
        portal_geometry,
        &HashMap::new(),
        &fixed_blockers,
        trace,
    )
}

pub fn single_octant_field_of_view_traced_with_altitude(
    center_square: WorldSquare,
    center_offset: WorldMove,
    radius: u32,
    octant: Octant,
    sight_blockers: &HashSet<WorldSquare>,
    portal_geometry: &PortalGeometry,
    portal_altitude_infos: &HashMap<Portal, PortalAltitudeInfo>,
    blocker_source: &dyn FovBlockerSource,
    mut trace: Option<&mut FovTrace>,
) -> FieldOfViewResult {
    assert!(center_offset.x.abs() <= 0.5);
    assert!(center_offset.y.abs() <= 0.5);
    let mut fov_result = field_of_view_within_arc_in_single_octant_impl(
        sight_blockers,
        portal_geometry,
        center_square,
        STEP_UP.into(),
        center_offset,
        radius,
        octant,
        AngleInterval::from_octant(octant),
        0,
        0,
        0,
        0,
        portal_altitude_infos,
        blocker_source,
        trace.as_deref_mut(),
    );
    fov_result.add_fully_visible_square(STEP_ZERO);
    fov_result
}

pub fn portal_aware_field_of_view_from_square(
    center_square: WorldSquare,
    radius: u32,
    sight_blockers: &SquareSet,
    portal_geometry: &PortalGeometry,
) -> FieldOfViewResult {
    let fixed_blockers = FixedBlockers(Rc::new(sight_blockers.clone()));
    portal_aware_field_of_view_from_square_with_altitude(
        center_square,
        radius,
        sight_blockers,
        portal_geometry,
        &HashMap::new(),
        &fixed_blockers,
    )
}

pub fn portal_aware_field_of_view_from_square_with_altitude(
    center_square: WorldSquare,
    radius: u32,
    sight_blockers: &SquareSet,
    portal_geometry: &PortalGeometry,
    portal_altitude_infos: &HashMap<Portal, PortalAltitudeInfo>,
    blocker_source: &dyn FovBlockerSource,
) -> FieldOfViewResult {
    portal_aware_field_of_view_from_point_traced_with_altitude(
        center_square.to_f32(),
        radius,
        sight_blockers,
        portal_geometry,
        portal_altitude_infos,
        blocker_source,
        None,
    )
}

pub fn portal_aware_field_of_view_from_square_traced(
    center_square: WorldSquare,
    radius: u32,
    sight_blockers: &SquareSet,
    portal_geometry: &PortalGeometry,
) -> (FieldOfViewResult, FovTrace) {
    let fixed_blockers = FixedBlockers(Rc::new(sight_blockers.clone()));
    portal_aware_field_of_view_from_square_traced_with_altitude(
        center_square,
        radius,
        sight_blockers,
        portal_geometry,
        &HashMap::new(),
        &fixed_blockers,
    )
}

pub fn portal_aware_field_of_view_from_square_traced_with_altitude(
    center_square: WorldSquare,
    radius: u32,
    sight_blockers: &SquareSet,
    portal_geometry: &PortalGeometry,
    portal_altitude_infos: &HashMap<Portal, PortalAltitudeInfo>,
    blocker_source: &dyn FovBlockerSource,
) -> (FieldOfViewResult, FovTrace) {
    let mut trace = FovTrace::default();
    let fov = portal_aware_field_of_view_from_point_traced_with_altitude(
        center_square.to_f32(),
        radius,
        sight_blockers,
        portal_geometry,
        portal_altitude_infos,
        blocker_source,
        Some(&mut trace),
    );
    (fov, trace)
}

pub fn portal_aware_field_of_view_from_point(
    center_point: WorldPoint,
    radius: u32,
    sight_blockers: &SquareSet,
    portal_geometry: &PortalGeometry,
) -> FieldOfViewResult {
    portal_aware_field_of_view_from_point_traced(
        center_point,
        radius,
        sight_blockers,
        portal_geometry,
        None,
    )
}

pub fn portal_aware_field_of_view_from_point_traced(
    center_point: WorldPoint,
    radius: u32,
    sight_blockers: &SquareSet,
    portal_geometry: &PortalGeometry,
    trace: Option<&mut FovTrace>,
) -> FieldOfViewResult {
    let fixed_blockers = FixedBlockers(Rc::new(sight_blockers.clone()));
    portal_aware_field_of_view_from_point_traced_with_altitude(
        center_point,
        radius,
        sight_blockers,
        portal_geometry,
        &HashMap::new(),
        &fixed_blockers,
        trace,
    )
}

pub fn portal_aware_field_of_view_from_point_traced_with_altitude(
    center_point: WorldPoint,
    radius: u32,
    sight_blockers: &SquareSet,
    portal_geometry: &PortalGeometry,
    portal_altitude_infos: &HashMap<Portal, PortalAltitudeInfo>,
    blocker_source: &dyn FovBlockerSource,
    mut trace: Option<&mut FovTrace>,
) -> FieldOfViewResult {
    // Split into square and offset to avoid rounding issues with all the rotations the center
    // point is going to go through.  Don't want incosistencies if a rotation causes just enough
    // rounding error to cause it to round to a different center square.
    // Note: rounding (not flooring) to the nearest square keeps center_offset within [-0.5, 0.5],
    // which single_octant_field_of_view asserts.  Ties (view point exactly on a square boundary)
    // go to the even square so that the choice is consistent and unbiased.
    let center_square: WorldSquare = center_point.map(|x| x.round_ties_even() as i32);
    let center_offset = center_point - center_square.to_f32();
    (0..8)
        .fold(
            FieldOfViewResult::new_empty_fov_at_square(center_square),
            |fov_result_accumulator: FieldOfViewResult, octant_number: i32| {
                let new_fov_result = single_octant_field_of_view_traced_with_altitude(
                    center_square,
                    center_offset,
                    radius,
                    Octant::new(octant_number),
                    sight_blockers,
                    portal_geometry,
                    portal_altitude_infos,
                    blocker_source,
                    trace.as_deref_mut(),
                );
                fov_result_accumulator.combined_with(&new_fov_result)
            },
        )
        .rounded_towards_full_visibility(1e-3)
}

#[allow(dead_code)]
fn point_in_view_arc(view_arc: AngleInterval) -> WorldMove {
    unit_vector_from_angle(view_arc.center_angle()).cast_unit()
}
#[allow(dead_code)]
fn visibility_of_square(
    view_arc: AngleInterval,
    rel_square: WorldStep,
) -> Option<SquareVisibility> {
    visibility_of_offset_square(view_arc, rel_square, Default::default())
}
// Note that the center_offset is not the offset of the square, but the offset of the view_arc's
// center
fn visibility_of_offset_square(
    view_arc: AngleInterval,
    rel_square: WorldStep,
    center_offset: WorldMove,
) -> Option<SquareVisibility> {
    let square_arc = AngleInterval::from_square_and_center_offset(rel_square, center_offset);
    if view_arc.at_least_fully_overlaps(square_arc) {
        Some(SquareVisibility::new_fully_visible())
    } else if view_arc.overlapping_but_not_exactly_touching(square_arc) {
        square_visibility_from_one_view_arc_with_center_offset(view_arc, rel_square, center_offset)
    } else {
        None
    }
}

/// Visibility of `rel_square` under a set of view-arc fragments: the union of
/// what each fragment sees. Used when same-root portal-face slices are merged.
/// Fragments that touch have already been consolidated (see
/// [`merge_contiguous_arc_intervals`]), so a square straddling their shared
/// edge is recomputed as fully visible instead of as a lone partial.
fn visibility_of_square_under_arc_intervals(
    view_arcs: &[AngleInterval],
    rel_square: WorldStep,
    center_offset: WorldMove,
) -> Option<SquareVisibility> {
    view_arcs
        .iter()
        .filter_map(|&arc| {
            square_visibility_from_one_view_arc_with_center_offset(arc, rel_square, center_offset)
        })
        .reduce(|a, b| a.combined_increasing_visibility(&b))
}

/// Merge view arcs that overlap or touch into maximal intervals, leaving
/// genuinely separated arcs (e.g. the two sides of a sight blocker) distinct.
fn merge_contiguous_arc_intervals(mut intervals: Vec<AngleInterval>) -> Vec<AngleInterval> {
    intervals.retain(|arc| arc.width().radians > 0.0);
    let mut merged_any = true;
    while merged_any {
        merged_any = false;
        'outer: for i in 0..intervals.len() {
            for j in (i + 1)..intervals.len() {
                if intervals[i].overlaps_or_touches(intervals[j]) {
                    intervals[i] = intervals[i].union(intervals[j]);
                    intervals.remove(j);
                    merged_any = true;
                    break 'outer;
                }
            }
        }
    }
    intervals
}

#[allow(dead_code)]
fn square_visibility_from_one_view_arc(
    visibility_arc: AngleInterval,
    square_relative_to_center: WorldStep,
) -> Option<SquareVisibility> {
    square_visibility_from_one_view_arc_with_center_offset(
        visibility_arc,
        square_relative_to_center,
        Default::default(),
    )
}
fn square_visibility_from_one_view_arc_with_center_offset(
    visibility_arc: AngleInterval,
    square_relative_to_center: WorldStep,
    center_offset: WorldMove,
) -> Option<SquareVisibility> {
    let square_arc =
        AngleInterval::from_square_and_center_offset(square_relative_to_center, center_offset);
    if !visibility_arc.touches_or_overlaps(square_arc) {
        return None;
    }

    let shadow_arc = visibility_arc.complement();
    if !shadow_arc.touches_or_overlaps(square_arc) {
        return Some(SquareVisibility::new_fully_visible());
    }

    // TODO: May not need to choose one shadow per block in all cases (limited by rendering with
    // unicode)
    let overlapped_shadow_edge = shadow_arc.most_overlapped_edge_of_self(square_arc);

    let shadow_line_from_center: WorldLine = Line {
        p1: center_offset.to_point(),
        p2: unit_vector_from_angle(overlapped_shadow_edge.angle())
            .to_point()
            .cast_unit()
            + center_offset,
    };
    let point_in_shadow: WorldPoint = unit_vector_from_angle(shadow_arc.center_angle())
        .to_point()
        .cast_unit()
        + center_offset;

    let shadow_half_plane =
        HalfPlane::from_line_and_point_on_half_plane(shadow_line_from_center, point_in_shadow);
    let square_shadow = world_half_plane_to_local_square_half_plane(
        shadow_half_plane,
        square_relative_to_center.to_point(),
    );

    if square_shadow.fully_covers_unit_square() {
        None
    } else if square_shadow.at_least_partially_covers_unit_square() {
        Some(SquareVisibility::new_partially_visible(
            square_shadow.complement(),
        ))
    } else {
        Some(SquareVisibility::new_fully_visible())
    }
}

fn print_fov(fov: &FieldOfViewResult, radius: u32, render_portals_with_line_of_sight: bool) {
    let center_drawable = TextDrawable::new("@@", WHITE, GREY, true);
    let r = radius as i32;
    (-r..=r).for_each(|neg_y| {
        let y = -neg_y;
        (-r..=r).for_each(|x| {
            let rel_square: WorldStep = vec2(x, y);
            let maybe_drawable = fov.drawable_at_relative_square(
                rel_square,
                None,
                true,
                render_portals_with_line_of_sight,
            );
            let to_draw: DrawableEnum = if let Some(drawable) = maybe_drawable {
                drawable
            } else {
                SolidColorDrawable::new(OUT_OF_SIGHT_COLOR).to_enum()
            };

            print!(
                "{}",
                if rel_square == STEP_ZERO {
                    center_drawable.drawn_over(&to_draw).to_enum()
                } else {
                    to_draw
                }
                .to_glyphs()
                .to_string()
            );
        });
        print!("\n");
    });
}

pub fn print_fov_as_relative(fov: &FieldOfViewResult, radius: u32) {
    print_fov(fov, radius, true)
}

pub fn print_fov_as_absolute(fov: &FieldOfViewResult, radius: u32) {
    print_fov(fov, radius, false)
}

#[cfg(test)]
mod tests {
    use euclid::point2;
    use itertools::Itertools;
    use ntest::{assert_about_eq, assert_false};
    use pretty_assertions::assert_eq;
    use rgb::RGB8;

    use terminal_rendering::angled_blocks::{
        angle_block_char_complement, angle_block_chars_are_horizontally_continuous,
        angled_block_char_to_snap_points_map, angled_block_flip_y, SnapGridPoint,
    };
    use terminal_rendering::glyph::glyph_constants::{FULL_BLOCK, GREEN};
    use terminal_rendering::glyph::DoubleGlyphFunctions;
    use terminal_rendering::glyph_constants::UPPER_HALF_BLOCK;
    use std::f32::consts::PI;
    use utility::{
        better_angle_from_x_axis, QuarterTurnsAnticlockwise, SquareWithKingDir,
        SquareWithOrthogonalDir, STEP_DOWN, STEP_LEFT, STEP_UP,
    };

    use super::*;

    const SIGHT_RADIUS: u32 = 16;

    #[test]
    fn test_square_view_angle_horizontal() {
        let view_angle = AngleInterval::from_square(vec2(3, 0));
        let correct_start_angle = better_angle_from_x_axis(WorldMove::new(2.5, 0.5));
        let correct_end_angle = better_angle_from_x_axis(WorldMove::new(2.5, -0.5));

        assert_about_eq!(
            view_angle.anticlockwise_end().radians,
            correct_start_angle.radians
        );
        assert_about_eq!(
            view_angle.clockwise_end().radians,
            correct_end_angle.radians
        );
    }

    #[test]
    fn test_square_view_angle_diagonalish() {
        let view_angle = AngleInterval::from_square(vec2(5, 3));
        let correct_start_angle = better_angle_from_x_axis(WorldMove::new(4.5, 3.5));
        let correct_end_angle = better_angle_from_x_axis(WorldMove::new(5.5, 2.5));

        assert_about_eq!(
            view_angle.anticlockwise_end().radians,
            correct_start_angle.radians
        );
        assert_about_eq!(
            view_angle.clockwise_end().radians,
            correct_end_angle.radians
        );
    }

    #[test]
    fn test_field_of_view_with_no_obstacles() {
        let start_square = point2(5, 5);
        let fov_radius = 10;
        let fov_result = portal_aware_field_of_view_from_square(
            start_square,
            fov_radius,
            &SquareSet::default(),
            &PortalGeometry::default(),
        );
        assert!(fov_result
            .only_partially_visible_relative_squares_in_main_view_only()
            .is_empty());
        assert!(fov_result.can_fully_and_seamlessly_see_relative_square(STEP_ZERO));
        let square_area = (fov_radius * 2 + 1).pow(2);
        assert_eq!(
            fov_result
                .fully_visible_relative_squares_in_main_view_only()
                .len(),
            square_area as usize
        );
    }

    #[test]
    fn test_small_field_of_view_with_no_obstacles() {
        let start_square = point2(5, 5);
        let radius = 2;
        let fov_result = portal_aware_field_of_view_from_square(
            start_square,
            radius,
            &SquareSet::default(),
            &PortalGeometry::default(),
        );

        print_fov_as_relative(&fov_result, 5);
        assert!(fov_result
            .only_partially_visible_relative_squares_in_main_view_only()
            .is_empty());
        assert!(fov_result.can_fully_and_seamlessly_see_relative_square(STEP_ZERO));
        let square_area = (radius * 2 + 1).pow(2);
        assert_eq!(
            fov_result
                .fully_visible_relative_squares_in_main_view_only()
                .len(),
            square_area as usize
        );
    }

    #[test]
    fn test_square_visibility_knows_if_its_fully_visible() {
        let partial = SquareVisibility::from_visible_half_plane(
            HalfPlane::from_line_and_point_on_half_plane(
                Line {
                    p1: point2(-5.0, 2.0),
                    p2: point2(5.0, 2.2928933),
                },
                point2(-12.061038, -1.3054879),
            ),
        )
        .unwrap();
        assert!(partial.is_fully_visible());
    }

    #[test]
    fn test_field_of_view_includes_blocks() {
        let start_square = point2(5, 5);
        let block_step = STEP_UP * 2;
        let block_square = start_square + block_step;
        let blocks = SquareSet::from([block_square]);
        let fov_result = portal_aware_field_of_view_from_square(
            start_square,
            5,
            &blocks,
            &PortalGeometry::default(),
        );
        assert!(fov_result.can_fully_and_seamlessly_see_relative_square(block_step));
        assert!(fov_result.can_fully_and_seamlessly_see_relative_square(block_step + STEP_DOWN));
        assert_false!(fov_result.can_fully_and_seamlessly_see_relative_square(block_step + STEP_UP));
    }

    #[test]
    fn test_partial_squares_look_partial() {
        let start_square = point2(5, 5);
        let block_square = start_square + STEP_DOWN * 2;
        let blocks = SquareSet::from([block_square]);
        let fov_result = portal_aware_field_of_view_from_square(
            start_square,
            SIGHT_RADIUS,
            &blocks,
            &PortalGeometry::default(),
        );
        assert!(!fov_result
            .only_partially_visible_relative_squares_in_main_view_only()
            .is_empty());
    }

    #[test]
    fn test_diagonal_shadow_looks_diagonal() {
        let start_square = point2(5, 5);
        let block_square = start_square + STEP_RIGHT;
        let blocks = SquareSet::from([block_square]);
        let fov_result = portal_aware_field_of_view_from_square(
            start_square,
            SIGHT_RADIUS,
            &blocks,
            &PortalGeometry::default(),
        );
        for i in 1..=5 {
            let step = STEP_UP_RIGHT * i;
            let square_visibility = fov_result
                .visible_relative_squares_in_main_view_only
                .get(&step)
                .unwrap();
            let string = PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), *square_visibility)
                .to_glyphs()
                .to_clean_string();
            assert_eq!(&string, "🭞🭚");
        }
    }

    #[test]
    fn test_single_square_is_shadowed_correctly_on_diagonal() {
        let interval = AngleInterval::from_degrees(0.0, 45.0).complement();
        let square_relative_to_center = vec2(1, 1);
        let visibility = square_visibility_from_one_view_arc(interval, square_relative_to_center);
        let string = PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), visibility.unwrap())
            .to_glyphs()
            .to_clean_string();
        assert_eq!(&string, "🭞🭚");
    }

    #[test]
    fn test_observed_bright_spot_in_shadow() {
        let player_square = point2(3, 3);
        let block_square = player_square + STEP_UP_RIGHT * 2;
        let test_rel_square = (block_square + STEP_UP) - player_square;

        let fov_result = portal_aware_field_of_view_from_square(
            player_square,
            SIGHT_RADIUS,
            &SquareSet::from([block_square]),
            &PortalGeometry::default(),
        );
        let visibility_of_test_square = fov_result
            .visibilities_of_relative_square(test_rel_square)
            .get(0)
            .unwrap()
            .clone();
        assert_eq!(
            PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), 
                visibility_of_test_square.square_visibility_in_absolute_frame()
            )
            .to_glyphs()
            .to_clean_string()
            .chars()
            .nth(1)
            .unwrap(),
            SPACE
        );
    }

    #[test]
    fn complementary_partial_squares_combine_to_full_visibility() {
        let line = Line::new(point2(0.0, 0.0), point2(1.0, 1.0));
        let p1 = point2(0.0, 1.0);
        let p2 = point2(1.0, 0.0);

        let half_plane_1 = HalfPlane::from_line_and_point_on_half_plane(line, p1);
        let half_plane_2 = HalfPlane::from_line_and_point_on_half_plane(line, p2);
        assert!(half_plane_1.is_about_complementary_to(half_plane_2, 1e-6));

        let partial_1 = SquareVisibility::from_visible_half_plane(half_plane_1).unwrap();
        let partial_2 = SquareVisibility::from_visible_half_plane(half_plane_2).unwrap();

        let combined_partial = partial_1.combined_increasing_visibility(&partial_2);
        assert!(combined_partial.is_fully_visible());
    }

    #[test]
    fn fully_visible_square_is_not_complementary_to_anything() {
        let full = SquareVisibility::new_fully_visible();
        let top = SquareVisibility::top_half_visible();
        let bottom = SquareVisibility::bottom_half_visible();
        assert!(!full.is_about_complementary_to(full));
        assert!(!full.is_about_complementary_to(top));
        assert!(!top.is_about_complementary_to(full));
        assert!(top.is_about_complementary_to(bottom));
    }

    #[test]
    fn test_fov_square_sequence_detailed() {
        let mut sequence = OctantFOVSquareSequenceIter::new(Octant::new(1), 0);
        let correct_sequence = vec![
            vec2(0, 0),
            vec2(1, 0),
            vec2(0, 1),
            vec2(1, 1),
            vec2(2, 1),
            vec2(0, 2),
            vec2(1, 2),
            vec2(2, 2),
            vec2(3, 2),
            vec2(0, 3),
        ];
        assert_eq!(sequence.take(10).collect_vec(), correct_sequence);
    }

    #[test]
    fn test_partial_visibility_of_one_square_one_step_up() {
        let arc = AngleInterval::from_degrees(90.0, 135.0);
        let square = WorldStep::new(0, 1);
        let partial = square_visibility_from_one_view_arc(arc, square);
        assert!(!partial.unwrap().is_fully_visible());
        assert_eq!(
            PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), partial.unwrap())
                .to_glyphs()
                .to_clean_string(),
            [FULL_BLOCK, SPACE].into_iter().collect::<String>()
        );
    }
    #[test]
    fn test_partial_visibility_of_offset_square() {
        let first_quadrant = AngleInterval::from_degrees(0.0, 90.0);
        let square_off_to_the_right = WorldStep::new(5, 0);

        let nearly_top = [0.0, 0.49].into();
        // Nudged a smidge up to remove questions of rounding
        let no_offset = [0.0, 0.01].into();
        let nearly_bottom = [0.0, -0.49].into();
        let offsets = [nearly_top, no_offset, nearly_bottom];
        let correct_drawn_chars = [
            [SPACE; 2],
            // [UPPER_HALF_BLOCK; 2],
            [UPPER_ONE_THIRD_BLOCK; 2], // TODO: maybe use eighth blocks rather than just the
            // angled block snap points
            [FULL_BLOCK; 2],
        ];
        let actually_drawn = offsets.map(|center_offset| {
            let partial = square_visibility_from_one_view_arc_with_center_offset(
                first_quadrant,
                square_off_to_the_right,
                center_offset,
            );
            assert!(!partial.unwrap().is_fully_visible());
            PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), partial.unwrap())
                .to_glyphs()
                .chars()
        });
        assert_eq!(actually_drawn, correct_drawn_chars);
    }
    #[test]
    fn test_center_offset_can_make_square_not_visible() {
        let slightly_less_than_first_quadrant = AngleInterval::from_degrees(5.0, 90.0);
        let square_off_to_the_right = WorldStep::new(5, 0);
        let visibility_without_offset = square_visibility_from_one_view_arc(
            slightly_less_than_first_quadrant,
            square_off_to_the_right,
        );
        assert!(visibility_without_offset.is_some_and(|viz| viz.is_partially_visible()));
        let visibility_with_upwards_offset = square_visibility_from_one_view_arc_with_center_offset(
            slightly_less_than_first_quadrant,
            square_off_to_the_right,
            [0.0, 0.49].into(),
        );
        assert!(visibility_with_upwards_offset.is_none());
    }
    #[test]
    fn test_center_offset_can_make_square_fully_visible() {
        let slightly_more_than_first_quadrant = AngleInterval::from_degrees(-5.0, 90.0);
        let square_off_to_the_right = WorldStep::new(5, 0);
        let visibility_without_offset = square_visibility_from_one_view_arc(
            slightly_more_than_first_quadrant,
            square_off_to_the_right,
        );
        assert!(visibility_without_offset.is_some_and(|viz| viz.is_partially_visible()));
        let visibility_with_downward_offset =
            square_visibility_from_one_view_arc_with_center_offset(
                slightly_more_than_first_quadrant,
                square_off_to_the_right,
                [0.0, -0.49].into(),
            );
        assert!(visibility_with_downward_offset.is_some_and(|viz| viz.is_fully_visible()));
    }

    #[test]
    fn test_visibility_near_two_blocks() {
        let mid_square = point2(5, 5);
        let sight_blockers =
            HashSet::from([mid_square + STEP_RIGHT * 4, mid_square + STEP_RIGHT * 5]);
        let fov_result = single_octant_field_of_view(
            mid_square,
            Default::default(),
            10,
            Octant::new(0),
            &sight_blockers,
            &PortalGeometry::default(),
        );
        let visible_rel_square = STEP_RIGHT * 5 + STEP_UP * 2;
        assert!(fov_result
            .can_fully_and_seamlessly_see_relative_square((visible_rel_square + STEP_LEFT)));
        assert!(fov_result.can_fully_and_seamlessly_see_relative_square(visible_rel_square));
    }

    #[test]
    fn test_no_sharp_corners_in_shadows_mid_square() {
        let player_square = point2(5, 5);
        let block_square = player_square + STEP_DOWN_LEFT;
        let sight_blockers = HashSet::from([block_square]);
        let fov_result = portal_aware_field_of_view_from_square(
            player_square,
            20,
            &sight_blockers,
            &PortalGeometry::default(),
        );

        fov_result
            .visible_relative_squares_in_main_view_only
            .iter()
            .filter(|(step, vis)| !vis.is_fully_visible())
            .map(|(step, square_vis): (&WorldStep, &SquareVisibility)| {
                (
                    step,
                    PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), *square_vis)
                        .to_glyphs()
                        .to_clean_string(),
                )
            })
            .for_each(|(step, char_string): (&WorldStep, String)| {
                let chars: Vec<char> = char_string.chars().collect();
                assert_eq!(chars.len(), 2);
                assert!(
                    angle_block_chars_are_horizontally_continuous(chars[0], chars[1]),
                    "square: {:?}, chars: {}",
                    step,
                    char_string
                );
            });
    }

    fn assert_shadow_is_horizontally_continuous(glyphs: DoubleGlyph) {
        let chars = glyphs.to_clean_string().chars().collect::<Vec<char>>();
        assert!(
            angle_block_chars_are_horizontally_continuous(chars[0], chars[1]),
            "chars: {}{}",
            chars[0],
            chars[1]
        );
    }

    fn square_visibility_from_block_and_square(
        block_square: WorldStep,
        shadowed_square: WorldStep,
    ) -> Option<SquareVisibility> {
        square_visibility_from_one_view_arc(
            AngleInterval::from_square(block_square).complement(),
            shadowed_square,
        )
    }

    #[test]
    fn test_partial_visibility_of_one_square_observed_discontinuity_1() {
        assert_shadow_is_horizontally_continuous(
            PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), 
                square_visibility_from_block_and_square(STEP_DOWN_LEFT, vec2(-1, -3)).unwrap(),
            )
            .to_glyphs(),
        );
    }

    #[test]
    fn test_partial_visibility_of_one_square_observed_discontinuity_2() {
        assert_shadow_is_horizontally_continuous(
            PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), 
                square_visibility_from_block_and_square(STEP_DOWN_RIGHT, vec2(9, -3)).unwrap(),
            )
            .to_glyphs(),
        );
    }

    #[test]
    fn test_partial_visibility_of_one_square_observed_discontinuity_3() {
        assert_shadow_is_horizontally_continuous(
            PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), 
                square_visibility_from_block_and_square(STEP_UP_LEFT, vec2(-14, 5)).unwrap(),
            )
            .to_glyphs(),
        );
    }

    #[test]
    fn test_partial_visibility_of_one_square_observed_discontinuity_4() {
        assert_shadow_is_horizontally_continuous(
            PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), 
                square_visibility_from_block_and_square(STEP_RIGHT * 2, vec2(9, 3)).unwrap(),
            )
            .to_glyphs(),
        );
        assert_shadow_is_horizontally_continuous(
            PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), 
                square_visibility_from_block_and_square(STEP_RIGHT * 2, vec2(9, -3)).unwrap(),
            )
            .to_glyphs(),
        );
    }

    #[test]
    fn test_partial_visibility_of_one_square_observed_random_discontinuity() {
        // highest i observed before failure: 9
        for i in 0..30 {
            assert_shadow_is_horizontally_continuous(
                PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), 
                    square_visibility_from_block_and_square(STEP_DOWN_LEFT, vec2(-14, -5)).unwrap(),
                )
                .to_glyphs(),
            );
        }
    }

    #[test]
    fn test_vertical_shadow_symmetry() {
        let block_square = STEP_RIGHT * 3;
        let above_glyphs = PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), 
            square_visibility_from_block_and_square(block_square, block_square + STEP_UP).unwrap(),
        )
        .to_glyphs();
        let below_glyphs = PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), 
            square_visibility_from_block_and_square(block_square, block_square + STEP_DOWN)
                .unwrap(),
        )
        .to_glyphs();
        assert_eq!(
            above_glyphs[0].character,
            angled_block_flip_y(below_glyphs[0].character)
        );
        assert_eq!(
            above_glyphs[1].character,
            angled_block_flip_y(below_glyphs[1].character)
        );
    }

    // "🭈🭄"
    // "🭏🬽"
    // "🭠🭘"
    // "🭣🭕"

    #[test]
    fn test_shadows_have_concave_bias_for_angled_blocks() {
        let block_shadow_string_tuples = vec![
            (STEP_LEFT, STEP_UP_LEFT, "🭏🬽"),
            (STEP_LEFT, STEP_DOWN_LEFT, "🭠🭘"),
            (STEP_RIGHT, STEP_UP_RIGHT, "🭈🭄"),
            (STEP_RIGHT, STEP_DOWN_RIGHT, "🭣🭕"),
            (STEP_DOWN, STEP_DOWN_LEFT, "🭈🭄"),
            (STEP_DOWN, STEP_DOWN_RIGHT, "🭏🬽"),
            (STEP_UP, STEP_UP_LEFT, "🭣🭕"),
            (STEP_UP, STEP_UP_RIGHT, "🭠🭘"),
            (STEP_LEFT * 2, STEP_LEFT * 2 + STEP_UP, "🬽 "),
            (STEP_LEFT * 2, STEP_LEFT * 2 + STEP_DOWN, "🭘 "),
            (STEP_RIGHT * 2, STEP_RIGHT * 2 + STEP_UP, " 🭈"),
            (STEP_RIGHT * 2, STEP_RIGHT * 2 + STEP_DOWN, " 🭣"),
            (STEP_UP * 2, STEP_UP * 2 + STEP_LEFT, " 🭦"),
            (STEP_UP * 2, STEP_UP * 2 + STEP_RIGHT, "🭛 "),
            (STEP_DOWN * 2, STEP_DOWN * 2 + STEP_LEFT, " 🭋"),
            (STEP_DOWN * 2, STEP_DOWN * 2 + STEP_RIGHT, "🭀 "),
        ];
        block_shadow_string_tuples.into_iter().for_each(
            |(block_square, shadow_square, shadow_string)| {
                let complement_string: String = shadow_string
                    .chars()
                    .map(angle_block_char_complement)
                    .collect();
                assert_eq!(
                    PartialVisibilityDrawable::from_partially_visible_drawable(&SolidColorDrawable::new(GREEN), 
                        square_visibility_from_block_and_square(block_square, shadow_square)
                            .unwrap()
                    )
                    .to_glyphs()
                    .to_clean_string(),
                    complement_string,
                    "block_square: {:?}, shadow_square: {:?}, correct_string: {}",
                    block_square,
                    shadow_square,
                    complement_string,
                );
            },
        );
    }

    #[test]
    fn test_get_mapping_from_fov_result() {
        let center: WorldSquare = point2(5, 5);
        let mut fov_result = FieldOfViewResult::new_empty_fov_at_square(center);
        let relative_square = vec2(2, 2);
        fov_result.add_fully_visible_square(relative_square);

        let square_visibility = fov_result.visibilities_of_relative_square(relative_square);
        assert!(square_visibility
            .get(0)
            .unwrap()
            .square_visibility_in_absolute_frame()
            .is_fully_visible());
        assert!(square_visibility
            .get(0)
            .unwrap()
            .square_visibility_in_absolute_frame()
            .visible_portion
            .is_none());
    }

    #[test]
    fn test_really_narrow_fov_through_a_portal() {
        let mut portal_geometry = PortalGeometry::default();
        let center = point2(10, 20);
        let dx_to_portal_square = 3;
        let entrance_square = center + STEP_RIGHT * dx_to_portal_square;
        let exit_square = center + STEP_LEFT * 5;

        portal_geometry.create_portal(
            SquareWithOrthogonalDir::from_square_and_worldstep(entrance_square, STEP_RIGHT.into()),
            SquareWithOrthogonalDir::from_square_and_worldstep(exit_square, STEP_DOWN.into()),
        );

        let clockwise_end_in_degrees = 0.1;
        let view_arc = AngleInterval::from_degrees(
            clockwise_end_in_degrees,
            clockwise_end_in_degrees + NARROWEST_VIEW_CONE_ALLOWED_IN_DEGREES * 2.0,
        );

        let radius = 10;
        let mut fov_result = field_of_view_within_arc_in_single_octant(
            &Default::default(),
            &portal_geometry,
            center,
            STEP_UP.into(),
            [0.0; 2].into(),
            radius,
            Octant::new(0),
            view_arc,
            0,
            0,
            None,
        );

        let should_be_visible_relative_squares: StepSet =
            (1..=10).into_iter().map(|dx| STEP_RIGHT * dx).collect();
        let should_be_visible_before_portal: SquareSet = (1..=dx_to_portal_square)
            .into_iter()
            .map(|dx| center + STEP_RIGHT * dx)
            .collect();
        let squares_after_portal = radius - (dx_to_portal_square.abs() as u32 + 1);
        let should_be_visible_after_portal: SquareSet = (0..squares_after_portal as i32)
            .into_iter()
            .map(|dy| exit_square + STEP_DOWN * dy)
            .collect();

        assert_eq!(
            fov_result
                .fully_visible_relative_squares_in_main_view_only()
                .len(),
            1
        );
        assert_eq!(
            fov_result
                .fully_visible_relative_squares_including_subviews()
                .len(),
            1
        );
        assert_eq!(
            fov_result
                .at_least_partially_visible_relative_squares_including_subviews()
                .len(),
            radius as usize + 1
        );
        should_be_visible_relative_squares.iter().for_each(|step| {
            assert!(fov_result.can_see_relative_square(*step));
        });
        should_be_visible_before_portal.iter().for_each(|square| {
            assert!(
                fov_result.can_see_absolute_square(*square),
                "square: {}",
                point_to_string(*square)
            );
        });
        should_be_visible_after_portal.iter().for_each(|square| {
            assert!(
                fov_result.can_see_absolute_square(*square),
                "square: {}",
                point_to_string(*square)
            );
        });
    }

    #[test]
    fn view_frames_reports_portal_frames_and_resolved_visibility_attributes_them() {
        // The starfield needs, per cell, the frame root and rotation the cell
        // resolves to (issue 0005). `view_frames` lists primary + sub-view
        // frames; `resolved_visibility` carries the winning frame.
        let mut portal_geometry = PortalGeometry::default();
        let center = point2(10, 10);
        portal_geometry.create_portal(
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(10, 4), STEP_DOWN.into()),
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(4, 4), STEP_DOWN.into()),
        );
        let fov =
            portal_aware_field_of_view_from_square(center, 8, &Default::default(), &portal_geometry);

        let frames = fov.view_frames();
        assert!(
            frames.contains(&(center, QuarterTurnsAnticlockwise::default())),
            "primary frame missing: {frames:?}"
        );
        assert!(frames.len() > 1, "portal frame not listed: {frames:?}");

        let [lower, upper] = fov.relative_limits_lower_left_and_upper_right();
        let mut portal_cell = None;
        'scan: for x in lower[0]..=upper[0] {
            for y in lower[1]..=upper[1] {
                let relative = WorldStep::new(x, y);
                let Some(visibility) = fov.resolved_visibility(relative) else {
                    continue;
                };
                let center_of_frame = visibility.absolute_fov_center_square();
                let frame_root = WorldSquare::new(center_of_frame[0], center_of_frame[1]);
                if frame_root != center {
                    portal_cell = Some((relative, visibility, frame_root));
                    break 'scan;
                }
            }
        }
        let (relative, visibility, frame_root) = portal_cell.expect("no portal-resolved square");
        assert!(frames.contains(&(
            frame_root,
            visibility.portal_rotation_from_relative_to_absolute()
        )));
        // The old accessor still returns the same topmost absolute square.
        assert_eq!(
            fov.resolved_absolute_square(relative),
            Some(visibility.absolute_square())
        );
    }

    #[test]
    fn same_view_frame_compares_root_rotation_and_altitude() {
        let base = PositionedSquareVisibilityInFov::new_in_top_view(
            SquareVisibility::new_fully_visible(),
            point2(5, 5),
            WorldStep::new(2, 1),
        );
        assert!(base.same_view_frame(&base));

        let mut rotated = base;
        rotated.portal_rotation_from_relative_to_absolute = QuarterTurnsAnticlockwise::new(1);
        assert!(!base.same_view_frame(&rotated));

        let mut altitude = base;
        altitude.frame_altitude_offset = -2;
        assert!(!base.same_view_frame(&altitude));

        let mut moved = base;
        moved.absolute_square = point2(6, 5);
        assert!(!base.same_view_frame(&moved));
    }

    #[test]
    fn cell_visibility_plan_orders_layers_and_matches_frames() {
        let center = point2(5, 5);
        let mut fov = FieldOfViewResult::new_empty_fov_at_square(center);
        fov.add_visible_square(STEP_RIGHT, SquareVisibility::top_half_visible());

        let portal_root = center + STEP_RIGHT;
        let mut sub_fov = FieldOfViewResult::new_empty_fov_at_square(portal_root);
        sub_fov.add_visible_square(STEP_RIGHT, SquareVisibility::bottom_half_visible());
        fov.transformed_sub_fovs.push(sub_fov);

        let plan = fov.cell_visibility_plan(STEP_RIGHT);
        assert_eq!(plan.layers().len(), 2);
        assert_eq!(plan.layers()[0].portal_depth(), 0);
        assert_eq!(plan.layers()[1].portal_depth(), 1);
        assert_eq!(plan.resolved().unwrap().portal_depth(), 1);

        let root_frame = ViewFrame {
            root: center,
            rotation: QuarterTurnsAnticlockwise::default(),
            altitude_offset: 0,
            screen_offset: 0,
        };
        assert_eq!(
            plan.matching_frame(root_frame).unwrap().portal_depth(),
            0
        );
        assert_eq!(
            fov.matching_target_visibility(STEP_RIGHT, &plan.layers()[0])
                .unwrap()
                .view_frame(),
            root_frame
        );
    }

    #[test]
    fn test_portal_recursion_depth_stays_near_the_sight_radius() {
        // A portal crossing re-centres the sub-view on a new virtual origin, so
        // the sight radius does not *directly* limit the hop count. In practice
        // each frame scans only `radius` squares and deeper frames start past
        // the near field, so along a path the apparent image strictly advances
        // (observed cap: radius + 1, from a portal on the player's own square
        // adding a zeroth hop at apparent distance 0). Branching, not depth, is
        // what makes portal-dense maps expensive.
        let radius = 5u32;
        let max_depth = |portal_geometry: &PortalGeometry| {
            let (_fov, trace) = portal_aware_field_of_view_from_square_traced(
                point2(0, 0),
                radius,
                &Default::default(),
                portal_geometry,
            );
            trace.nodes.iter().map(|n| n.depth).max().unwrap_or(0)
        };

        // Hops happen at apparent distance 0, 1, .., radius: depth = radius + 1.
        let mut on_player_square = PortalGeometry::default();
        on_player_square.create_portal(
            SquareWithOrthogonalDir::from_square_and_step(point2(0, 0), STEP_UP.into()),
            SquareWithOrthogonalDir::from_square_and_step(point2(0, 0), STEP_UP.into()),
        );
        assert_eq!(max_depth(&on_player_square), radius + 1);

        // A portal one square north: hops at apparent distance 1, .., radius.
        let mut to_the_north = PortalGeometry::default();
        to_the_north.create_portal(
            SquareWithOrthogonalDir::from_square_and_step(point2(0, 1), STEP_UP.into()),
            SquareWithOrthogonalDir::from_square_and_step(point2(0, 1), STEP_UP.into()),
        );
        assert_eq!(max_depth(&to_the_north), radius);

        // Several portals immediately north, all leading to one common square:
        // each is crossed once. From the common exit's frame the entrances face
        // away, so there is no second hop, let alone more than the radius.
        let mut funnel = PortalGeometry::default();
        let common_exit =
            SquareWithOrthogonalDir::from_square_and_step(point2(0, 4), STEP_UP.into());
        for x in -1..=1 {
            funnel.create_portal(
                SquareWithOrthogonalDir::from_square_and_step(point2(x, 1), STEP_UP.into()),
                common_exit,
            );
        }
        assert_eq!(max_depth(&funnel), 1);
    }

    #[test]
    fn test_portal_recursion_depth_is_bounded_by_sight_radius() {
        // Strengthens `test_portal_recursion_depth_stays_near_the_sight_radius`:
        // over random portal layouts the recursion never goes deeper than
        // radius + 1. (Empirical, deterministic seeds; see docs/PERFORMANCE.md.)
        use rand::{Rng, SeedableRng};
        use rand_chacha::ChaCha8Rng;

        let steps = [STEP_RIGHT, STEP_LEFT, STEP_UP, STEP_DOWN];
        for radius in 2u32..=6 {
            for seed in 0..20u64 {
                let mut rng = ChaCha8Rng::seed_from_u64(seed);
                let mut portal_geometry = PortalGeometry::default();
                let mut entrances = std::collections::HashSet::new();
                for _ in 0..30 {
                    let entrance = SquareWithOrthogonalDir::from_square_and_step(
                        point2(rng.gen_range(-6..=6), rng.gen_range(-6..=6)),
                        steps[rng.gen_range(0..4)],
                    );
                    if !entrances.insert(entrance) {
                        continue;
                    }
                    let exit = SquareWithOrthogonalDir::from_square_and_step(
                        point2(rng.gen_range(-6..=6), rng.gen_range(-6..=6)),
                        steps[rng.gen_range(0..4)],
                    );
                    if exit == entrance.stepped() {
                        continue;
                    }
                    portal_geometry.create_portal(entrance, exit);
                }

                let (_fov, trace) = portal_aware_field_of_view_from_square_traced(
                    point2(0, 0),
                    radius,
                    &Default::default(),
                    &portal_geometry,
                );
                let max_depth = trace.nodes.iter().map(|n| n.depth).max().unwrap_or(0);
                assert!(
                    max_depth <= radius + 1,
                    "depth {max_depth} exceeded radius+1 for radius {radius}, seed {seed}"
                );
            }
        }
    }

    #[test]
    fn test_sub_view_through_portal_has_correct_transform() {
        let mut portal_geometry = PortalGeometry::default();
        let center = point2(-15, 50);
        let portal_entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            center + STEP_RIGHT,
            STEP_RIGHT.into(),
        );
        let portal_exit = SquareWithOrthogonalDir::from_square_and_worldstep(
            center + STEP_DOWN_LEFT * 15,
            STEP_DOWN.into(),
        );
        portal_geometry.create_portal(portal_entrance, portal_exit);

        let fov_result = single_octant_field_of_view(
            center,
            Default::default(),
            3,
            Octant::new(0),
            &Default::default(),
            &portal_geometry,
        );

        assert_eq!(fov_result.transformed_sub_fovs.len(), 1);
        assert_eq!(
            fov_result.view_transform_to(&fov_result.transformed_sub_fovs[0]),
            RigidTransform::from_start_and_end_poses(portal_entrance, portal_exit.stepped_back())
        );
        assert_eq!(
            fov_result.transformed_sub_fovs[0].center_square,
            portal_exit.square() + STEP_UP * 2
        );
    }

    #[test]
    fn test_fov_trace_records_portal_depth_and_arcs() {        let mut portal_geometry = PortalGeometry::default();
        let center = point2(-15, 50);
        let portal_entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            center + STEP_RIGHT,
            STEP_RIGHT.into(),
        );
        let portal_exit = SquareWithOrthogonalDir::from_square_and_worldstep(
            center + STEP_DOWN_LEFT * 15,
            STEP_DOWN.into(),
        );
        portal_geometry.create_portal(portal_entrance, portal_exit);

        let mut trace = FovTrace::default();
        let _ = single_octant_field_of_view_traced(
            center,
            Default::default(),
            3,
            Octant::new(0),
            &Default::default(),
            &portal_geometry,
            Some(&mut trace),
        );

        assert!(!trace.nodes.is_empty());
        let depth1 = trace
            .nodes
            .iter()
            .find(|node| node.depth == 1)
            .expect("a depth-1 portal crossing");
        // The child arc is a narrowed sub-arc of the 45-degree starting octant.
        assert!(depth1.view_arc.width().radians > 0.0);
        assert!(depth1.view_arc.width().radians <= std::f32::consts::FRAC_PI_4);
        assert!(depth1.transformed_visible_arc_of_portal.is_some());
        assert!(depth1.transformed_center_square.is_some());
        assert!(!trace.to_tree_string().is_empty());
        assert!(trace.to_json().starts_with('['));
    }

    #[test]
    fn test_portal_slice_arcs_union_to_full_visibility() {
        // Two portal faces on one east wall both lead to the same transformed
        // root; the square seen through them must end up fully visible rather
        // than a spurious OUT_OF_SIGHT partial (the black-block artifact).
        let mut portal_geometry = PortalGeometry::default();
        let player = point2(37, 44);
        portal_geometry.create_portal(
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(41, 44), STEP_RIGHT),
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(37, 44), STEP_RIGHT),
        );
        portal_geometry.create_portal(
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(41, 45), STEP_RIGHT),
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(37, 45), STEP_RIGHT),
        );

        let fov =
            portal_aware_field_of_view_from_square(player, 16, &Default::default(), &portal_geometry);
        let visibilities = fov.visibilities_of_relative_square(WorldStep::new(15, 1));
        let artifact = visibilities
            .iter()
            .find(|v| v.absolute_square() == WorldSquare::new(37, 45))
            .expect("depth-3 image of abs(37,45)");
        assert!(
            artifact
                .square_visibility_in_absolute_frame()
                .is_fully_visible(),
            "expected fully visible, got {:?}",
            artifact.square_visibility_in_absolute_frame().as_string()
        );
    }

    #[test]
    fn test_stacked_portal_slices_union_to_full_visibility() {
        // Two east-facing portals stacked on adjacent squares ((37,22) and
        // (37,23)) with the viewer standing on the lower one. Their openings
        // meet at a 45-degree corner, so a square on that seam used to get only
        // one slice's half-plane and render as an OUT_OF_SIGHT black diagonal
        // (issues/solved/black-diagonal-portal-seam). Merging the slices' arcs must
        // make the seam square fully visible.
        let mut portal_geometry = PortalGeometry::default();
        let player = point2(37, 23);
        portal_geometry.create_portal(
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(37, 22), STEP_RIGHT),
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(33, 22), STEP_RIGHT),
        );
        portal_geometry.create_portal(
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(37, 23), STEP_RIGHT),
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(33, 23), STEP_RIGHT),
        );
        let fov = portal_aware_field_of_view_from_square(
            player,
            16,
            &Default::default(),
            &portal_geometry,
        );
        for k in 1..=5 {
            let relative = WorldStep::new(k, -k);
            let visibilities = fov.visibilities_of_relative_square(relative);
            assert!(
                visibilities.iter().all(|v| v
                    .square_visibility_in_absolute_frame()
                    .is_fully_visible()),
                "rel({k},-{k}) should be fully visible through the merged portal slices, got {visibilities:?}"
            );
        }
    }

    #[test]
    fn test_fov_consistency_invariant_holds_without_portals() {
        let fov = portal_aware_field_of_view_from_square(
            point2(0, 0),
            10,
            &Default::default(),
            &PortalGeometry::default(),
        );
        assert!(fov_visibility_consistency_violations(&fov).is_empty());
    }

    #[test]
    fn test_one_octant_with_one_portal() {
        let mut portal_geometry = PortalGeometry::default();
        let center = point2(-15, 50);
        let portal_entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            center + STEP_RIGHT,
            STEP_RIGHT.into(),
        );
        let portal_exit = SquareWithOrthogonalDir::from_square_and_worldstep(
            center + STEP_DOWN_LEFT * 15,
            STEP_DOWN.into(),
        );
        portal_geometry.create_portal(portal_entrance, portal_exit);

        let fov_result = single_octant_field_of_view(
            center,
            Default::default(),
            3,
            Octant::new(0),
            &Default::default(),
            &portal_geometry,
        );

        assert_eq!(fov_result.transformed_sub_fovs.len(), 1);
        // Not fully visible because only one octant
        assert!(fov_result.can_see_relative_square(STEP_RIGHT * 2));
        assert_false!(fov_result.can_see_absolute_square(portal_entrance.square() + STEP_RIGHT));
        assert!(fov_result.can_see_absolute_square(portal_exit.square()));

        assert_false!(fov_result.transformed_sub_fovs[0]
            .can_fully_and_seamlessly_see_relative_square(STEP_ZERO));
    }

    #[test]
    fn test_sub_fov_view_transform() {
        let sub_center =
            SquareWithOrthogonalDir::from_square_and_step(point2(1, 0), STEP_RIGHT.into());
        let mut sub_fov = FieldOfViewResult::new_empty_fov_at_square(sub_center.square());
        sub_fov.center_square = sub_center.square();
        sub_fov.key_direction = sub_center.direction();

        let main_center =
            SquareWithOrthogonalDir::from_square_and_step(point2(50, 0), STEP_UP.into());
        let mut main_fov = FieldOfViewResult::new_empty_fov_at_square(main_center.square());
        main_fov.center_square = main_center.square();
        main_fov.key_direction = main_center.direction();

        let target_square = point2(1, 4);

        sub_fov.add_fully_visible_square(target_square - sub_fov.root_square());

        main_fov.transformed_sub_fovs.push(sub_fov);

        let rel_from_main = STEP_LEFT * 4;

        assert!(main_fov.can_fully_and_seamlessly_see_relative_square(rel_from_main));
        assert!(main_fov.can_see_absolute_square(point2(1, 4)));

        assert_eq!(
            main_fov.at_least_partially_visible_relative_squares_including_subviews(),
            StepSet::from([rel_from_main])
        )
    }

    #[test]
    fn test_square_fully_covered_by_face() {
        let view_arc_of_face = AngleInterval::from_square_face(STEP_RIGHT, STEP_RIGHT.into());
        let square = STEP_RIGHT * 2;

        let visibility = visibility_of_square(view_arc_of_face, square);
        assert!(visibility.unwrap().is_fully_visible());
    }

    #[test]
    fn test_square_fully_not_covered_by_adjacent() {
        let view_arc_of_face = AngleInterval::from_square_face(STEP_UP_RIGHT, STEP_RIGHT.into());
        let square = STEP_RIGHT * 2;

        let visibility = visibility_of_square(view_arc_of_face, square);
        assert!(visibility.is_none());
    }

    #[test]
    fn test_square_fully_inside_view_arc_near_edge() {
        let square = vec2(1, -2);
        let arc = AngleInterval::from_radians(-PI / 2.0, -PI / 4.0);
        assert!(visibility_of_square(arc, square)
            .unwrap()
            .is_fully_visible());
    }

    #[test]
    fn test_octant_step_sequence() {
        let i_x_y = vec![
            (0, 0, 0),
            (1, 0, 1),
            (2, 1, 0),
            (3, 1, 1),
            (4, 1, 2),
            (5, 2, 0),
            (6, 2, 1),
            (7, 2, 2),
            (8, 2, 3),
            (9, 3, 0),
            (10, 3, 1),
            (11, 3, 2),
        ];
        i_x_y.into_iter().for_each(|(i, x, y)| {
            assert_eq!(
                OctantFOVSquareSequenceIter::next_out_and_across_steps(i),
                (x, y)
            )
        });
    }

    #[test]
    fn test_portal_pose_transform() {
        let entrance =
            SquareWithOrthogonalDir::from_square_and_step(point2(3, 4), STEP_RIGHT.into());
        let exit = SquareWithOrthogonalDir::from_square_and_step(point2(50, 70), STEP_DOWN.into());
        let portal = Portal::new(entrance, exit);

        let transform = portal.get_transform();
        assert_eq!(transform.translation(), vec2(47, 67));
        assert_eq!(transform.rotation(), QuarterTurnsAnticlockwise::new(3));

        let entrance_offset_and_direction_exit_offset_and_direction = vec![
            (STEP_LEFT, STEP_UP, STEP_UP * 2, STEP_RIGHT),
            (STEP_LEFT, STEP_RIGHT, STEP_UP * 2, STEP_DOWN),
            (STEP_ZERO, STEP_RIGHT, STEP_UP, STEP_DOWN),
            (
                STEP_UP + STEP_LEFT * 2,
                STEP_DOWN,
                STEP_RIGHT + STEP_UP * 3,
                STEP_LEFT,
            ),
        ];
        for (
            offset_from_entrance,
            direction_near_entrance,
            offset_from_exit,
            direction_near_exit,
        ) in entrance_offset_and_direction_exit_offset_and_direction
        {
            let actual_center = entrance
                .with_offset(offset_from_entrance)
                .with_direction(direction_near_entrance);
            let virtual_center_at_exit = portal.get_transform().transform_pose(actual_center);
            let correct_center_at_exit = exit
                .with_offset(offset_from_exit)
                .with_direction(direction_near_exit);
            assert_eq!(virtual_center_at_exit, correct_center_at_exit);
        }
    }

    #[test]
    fn test_simple_fov_combination() {
        let main_center = point2(5, 5);
        let mut fov_1 = FieldOfViewResult::new_empty_fov_at_square(main_center);
        let mut fov_2 = FieldOfViewResult::new_empty_fov_at_square(main_center);
        fov_1.add_fully_visible_square(STEP_RIGHT);
        fov_2.add_fully_visible_square(STEP_UP);

        let combined = fov_1.combined_with(&fov_2);

        assert_eq!(
            combined
                .fully_visible_relative_squares_including_subviews()
                .len(),
            2
        );
        assert_eq!(
            combined
                .fully_visible_relative_squares_in_main_view_only()
                .len(),
            2
        );
    }

    #[test]
    fn test_combined_fovs_combine_visibility() {
        let main_center = point2(5, 5);
        let mut fov_1 = FieldOfViewResult::new_empty_fov_at_square(main_center);
        let mut fov_2 = FieldOfViewResult::new_empty_fov_at_square(main_center);
        let rel_square = STEP_RIGHT * 3;
        fov_1
            .visible_relative_squares_in_main_view_only
            .insert(rel_square, SquareVisibility::top_half_visible());
        fov_2
            .visible_relative_squares_in_main_view_only
            .insert(rel_square, SquareVisibility::bottom_half_visible());

        let combined = fov_1.combined_with(&fov_2);

        assert_eq!(
            combined
                .fully_visible_relative_squares_including_subviews()
                .len(),
            1
        );
        assert!(combined
            .only_partially_visible_relative_squares_in_main_view_only()
            .is_empty());
    }

    #[test]
    fn test_sub_fovs_in_combining_fovs_might_also_combine() {
        let main_center = point2(5, 5);
        let other_center = point2(15, 5);

        let mut fov_1 = FieldOfViewResult::new_empty_fov_at_square(main_center);
        let mut fov_2 = FieldOfViewResult::new_empty_fov_at_square(main_center);
        let mut sub_fov_1 = FieldOfViewResult::new_empty_fov_at_square(other_center);
        let mut sub_fov_2 = FieldOfViewResult::new_empty_fov_at_square(other_center);

        let rel_square = STEP_RIGHT * 3;
        sub_fov_1
            .visible_relative_squares_in_main_view_only
            .insert(rel_square, SquareVisibility::top_half_visible());
        sub_fov_2
            .visible_relative_squares_in_main_view_only
            .insert(rel_square, SquareVisibility::bottom_half_visible());

        fov_1.transformed_sub_fovs.push(sub_fov_1);
        fov_2.transformed_sub_fovs.push(sub_fov_2);

        let combined_fov = fov_1.combined_with(&fov_2);

        assert_eq!(combined_fov.transformed_sub_fovs.len(), 1);
        assert_eq!(
            combined_fov
                .fully_visible_relative_squares_including_subviews()
                .len(),
            1
        );
        assert_eq!(
            combined_fov
                .at_least_partially_visible_relative_squares_including_subviews()
                .len(),
            1
        );
        assert!(combined_fov.can_fully_and_seamlessly_see_relative_square(rel_square));
    }

    #[test]
    fn test_fov_relative_to_absolute_top_level() {
        let main_center = point2(5, 5);

        let mut fov = FieldOfViewResult::new_empty_fov_at_square(main_center);

        let rel_square = STEP_DOWN_LEFT * 3;
        let correct_abs_square = main_center + rel_square;

        fov.add_fully_visible_square(rel_square);

        let visibility: PositionedSquareVisibilityInFov = *fov
            .visibilities_of_relative_square(rel_square)
            .iter()
            .next()
            .unwrap();
        let abs_square = visibility.absolute_square;
        assert_eq!(abs_square, correct_abs_square);
        assert_eq!(
            fov.at_least_partially_visible_relative_squares_including_subviews()
                .len(),
            1
        );
        assert!(visibility
            .square_visibility_in_absolute_frame()
            .is_fully_visible());
    }

    #[test]
    fn test_fov_relative_to_absolute_sub_view_no_rotation() {
        let main_center = point2(5, 5);
        let sub_center = point2(34, -7);

        let mut fov = FieldOfViewResult::new_empty_fov_at_square(main_center);
        let mut sub_fov = FieldOfViewResult::new_empty_fov_at_square(sub_center);

        let rel_square = STEP_DOWN_LEFT * 3;
        let abs_square = sub_center + rel_square;

        sub_fov.add_fully_visible_square(rel_square);

        fov.transformed_sub_fovs.push(sub_fov);

        assert_eq!(
            fov.visibilities_of_relative_square(rel_square)
                .iter()
                .next()
                .unwrap()
                .absolute_square,
            abs_square
        );
    }

    #[test]
    fn test_fov_relative_to_absolute_sub_view_with_rotation() {
        let main_center = point2(5, 5);
        let sub_center = point2(34, -7);

        let mut fov = FieldOfViewResult::new_empty_fov_at_square(main_center);

        let quarter_turns = 3;

        let sub_fov_direction =
            rotated_n_quarter_turns_counter_clockwise(fov.key_direction.step(), quarter_turns);
        let mut sub_fov =
            FieldOfViewResult::new_empty_fov_with_root(sub_center, sub_fov_direction.into());

        let rel_square = STEP_DOWN_LEFT * 3;
        let rotated_rel_square =
            rotated_n_quarter_turns_counter_clockwise(rel_square, quarter_turns);
        let abs_square = sub_center + rotated_rel_square;

        sub_fov.add_fully_visible_square(rotated_rel_square);
        fov.transformed_sub_fovs.push(sub_fov);

        assert_eq!(
            fov.visibilities_of_relative_square(rel_square)
                .iter()
                .next()
                .unwrap()
                .absolute_square,
            abs_square
        );
    }

    #[test]
    fn test_partial_visibility_in_blindspot_of_nearly_full_arc() {
        let rel_square = vec2(4, 4);
        // These values are from an observed failure.  NOT ARBITRARY
        let arc = AngleInterval::new(Angle::radians(0.7853978), Angle::radians(0.7853982));
        let visibility = square_visibility_from_one_view_arc(arc, rel_square);
    }

    #[test]
    fn test_visibility_of_multiple_squares_in_one_square() {
        let main_center = point2(5, 5);
        let other_center = point2(15, 5);

        let mut fov_1 = FieldOfViewResult::new_empty_fov_at_square(main_center);
        let mut sub_fov_1 = FieldOfViewResult::new_empty_fov_at_square(other_center);

        let rel_square = STEP_RIGHT * 3;
        fov_1
            .visible_relative_squares_in_main_view_only
            .insert(rel_square, SquareVisibility::bottom_half_visible());
        sub_fov_1
            .visible_relative_squares_in_main_view_only
            .insert(rel_square, SquareVisibility::top_half_visible());

        fov_1.transformed_sub_fovs.push(sub_fov_1);

        assert_eq!(fov_1.visibilities_of_relative_square(rel_square).len(), 2);
        assert_eq!(fov_1.visibilities_of_relative_square(rel_square).len(), 2);
    }

    #[test]
    fn test_rounding_towards_full_visibility() {
        let mut fov = FieldOfViewResult::new_empty_fov_at_square(point2(0, 0));
        fov.add_fully_visible_square(STEP_RIGHT);

        fov.add_visible_square(
            STEP_UP,
            SquareVisibility::new_partially_visible(
                LocalSquareHalfPlane::top_half_plane().extended(0.5 - 1e-2),
            ),
        );
        fov.add_visible_square(
            STEP_DOWN,
            SquareVisibility::new_partially_visible(
                LocalSquareHalfPlane::top_half_plane().extended(0.5 - 1e-4),
            ),
        );
        assert_eq!(fov.visible_relative_squares_in_main_view_only.len(), 3);
        assert_eq!(
            fov.fully_visible_relative_squares_in_main_view_only().len(),
            1
        );
        assert_eq!(
            fov.only_partially_visible_relative_squares_in_main_view_only()
                .len(),
            2
        );

        let rounded_fov = fov.rounded_towards_full_visibility(1e-3);
        assert_eq!(
            rounded_fov.visible_relative_squares_in_main_view_only.len(),
            3
        );
        assert_eq!(
            rounded_fov
                .fully_visible_relative_squares_in_main_view_only()
                .len(),
            2
        );
        assert_eq!(
            rounded_fov
                .only_partially_visible_relative_squares_in_main_view_only()
                .len(),
            1
        );
        assert!(rounded_fov
            .fully_visible_relative_squares_in_main_view_only()
            .contains(&STEP_DOWN));
        assert!(rounded_fov
            .only_partially_visible_relative_squares_in_main_view_only()
            .contains(&STEP_UP));
    }

    #[test]
    fn test_center_of_fov_is_visible() {
        let square = point2(4, 5);
        let fov = portal_aware_field_of_view_from_square(
            square,
            0,
            &Default::default(),
            &Default::default(),
        );
        assert_eq!(fov.visible_relative_squares_in_main_view_only.len(), 1);
        assert!(fov
            .visible_relative_squares_in_main_view_only
            .get(&STEP_ZERO)
            .unwrap()
            .is_fully_visible());
    }

    #[ignore = "not a priority for the time being"]
    #[test]
    fn test_adjacent_wall_all_fully_visible() {
        let player_square = point2(5, 5);
        let rel_blocks = (0..10).map(|i| STEP_RIGHT + STEP_UP * i).collect_vec();
        let abs_squares = rel_blocks.iter().map(|v| player_square + *v).collect_vec();
        let blocks = SquareSet::from_iter(abs_squares);
        let fov =
            portal_aware_field_of_view_from_square(player_square, 5, &blocks, &Default::default());

        print_fov_as_relative(&fov, 5);
        rel_blocks.iter().for_each(|rel_block| {
            assert!(
                fov.can_fully_and_seamlessly_see_relative_square(*rel_block),
                "rel_block: {:?}",
                rel_block
            )
        });
    }

    #[test]
    fn test_octant_edge_has_correct_rotation() {
        // let new_fov_result = get_fov_for_first_quadrant_going_through_wide_turning_portal();
        let center = point2(5, 5);
        let new_fov_result = single_octant_field_of_view(
            center,
            Default::default(),
            1,
            Octant::new(0),
            &Default::default(),
            &Default::default(),
        );
        print_fov_as_relative(&new_fov_result, 2);
        let visibilities_of_one_right = new_fov_result.visibilities_of_relative_square(STEP_RIGHT);
        assert_eq!(visibilities_of_one_right.len(), 1);
        let the_positioned_visibility = visibilities_of_one_right[0];
        assert_eq!(the_positioned_visibility.portal_depth, 0);
        assert_eq!(
            the_positioned_visibility.portal_rotation_from_relative_to_absolute,
            QuarterTurnsAnticlockwise::new(0)
        );
        let the_square_visibility = the_positioned_visibility.square_visibility_in_absolute_frame;
        assert_about_eq!(
            the_square_visibility
                .visible_portion
                .unwrap()
                .dividing_line()
                .angle_with_positive_x_axis()
                .to_degrees(),
            0.0
        );
        let the_drawable = PartialVisibilityDrawable::from_partially_visible_drawable(
            &SolidColorDrawable::new(RED),
            the_square_visibility,
        );
        let the_glyphs = the_drawable.to_glyphs();
        let the_clean_string = the_glyphs.to_clean_string();
        assert_eq!(the_clean_string, "🬎🬎");
    }

    #[test]
    fn test_one_square_seen_through_seam_of_wide_portal_is_fully_visible() {
        let center = point2(5, 5);
        let mut portal_geometry = PortalGeometry::default();

        let entrance_left_end =
            SquareWithOrthogonalDir::from_square_and_worldstep(center, STEP_RIGHT.into());
        let portal_step = STEP_RIGHT * 2;
        let exit_left_end = SquareWithOrthogonalDir::from_square_and_worldstep(
            entrance_left_end.square() + STEP_RIGHT + portal_step,
            STEP_RIGHT,
        );

        (0..2).for_each(|i| {
            portal_geometry.create_double_sided_two_way_portal(
                entrance_left_end.strafed_left_n(i),
                exit_left_end.strafed_left_n(i),
            );
        });
        // let new_fov_result = single_octant_field_of_view(
        //     &Default::default(),
        //     &portal_geometry,
        //     center,
        //     4,
        //     Octant::new(0),
        // );
        let new_fov_result = portal_aware_field_of_view_from_square(
            center,
            5,
            &Default::default(),
            &portal_geometry,
        );

        print_fov_as_relative(&new_fov_result, 7);

        assert_eq!(new_fov_result.transformed_sub_fovs.len(), 1);
        let test_square = STEP_UP_RIGHT;
        let visibilities_of_test_square =
            new_fov_result.visibilities_of_relative_square(test_square);
        assert_eq!(visibilities_of_test_square.len(), 1);
        assert!(new_fov_result.can_fully_and_seamlessly_see_relative_square(test_square));
        let the_positioned_visibility = visibilities_of_test_square[0];
        assert_eq!(the_positioned_visibility.portal_depth, 1);
        assert_eq!(
            the_positioned_visibility.portal_rotation_from_relative_to_absolute,
            QuarterTurnsAnticlockwise::new(0)
        );
        let the_square_visibility = the_positioned_visibility.square_visibility_in_relative_frame();
        assert!(the_square_visibility.is_fully_visible());
    }

    #[test]
    fn test_no_seam_for_wide_rotated_portal() {
        let center = point2(5, 5);
        let mut portal_geometry = PortalGeometry::default();

        let entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            center + STEP_RIGHT * 2 + STEP_UP,
            STEP_RIGHT,
        );
        let exit = SquareWithOrthogonalDir::from_square_and_worldstep(
            entrance.square() + STEP_UP_LEFT * 50,
            STEP_UP,
        );

        (0..2).for_each(|i| {
            // TODO: why does this need to be double sided AND two way?
            portal_geometry.create_double_sided_two_way_portal(
                entrance.strafed_right_n(i),
                exit.strafed_right_n(i),
            );
        });
        let new_fov_result = single_octant_field_of_view(
            center,
            Default::default(),
            8,
            Octant::new(0),
            &Default::default(),
            &portal_geometry,
        );
        // let new_fov_result = portal_aware_field_of_view_from_square(
        //     center,
        //     8,
        //     &Default::default(),
        //     &portal_geometry,
        // );

        print_fov_as_relative(&new_fov_result, 10);
        print_fov_as_absolute(&new_fov_result, 10);

        assert_eq!(new_fov_result.transformed_sub_fovs.len(), 1);

        let test_square = STEP_RIGHT * 3;

        let visibilities_of_test_square =
            new_fov_result.visibilities_of_relative_square(test_square);
        assert_eq!(visibilities_of_test_square.len(), 1);
        let the_positioned_visibility = visibilities_of_test_square[0];
        assert_eq!(the_positioned_visibility.portal_depth, 1);
        assert_eq!(
            the_positioned_visibility.portal_rotation_from_relative_to_absolute,
            QuarterTurnsAnticlockwise::new(1)
        );
        let the_square_visibility = the_positioned_visibility.square_visibility_in_relative_frame();
        assert_false!(the_square_visibility.is_fully_visible());
        let the_drawable = PartialVisibilityDrawable::from_partially_visible_drawable(
            &SolidColorDrawable::new(RED),
            the_square_visibility,
        );
        let the_glyphs = the_drawable.to_glyphs();
        let the_clean_string = the_glyphs.to_clean_string();
        assert_eq!(the_clean_string, "🬎🬎");
    }
    #[test]
    fn test_virtual_fov_center() {
        let center = point2(5, 5);
        let mut portal_geometry = PortalGeometry::default();
        portal_geometry.create_portal(
            ([5, 7].into(), STEP_UP).into(),
            ([20, 20].into(), STEP_LEFT).into(),
        );
        let fov_result = portal_aware_field_of_view_from_square(
            center,
            10,
            &Default::default(),
            &portal_geometry,
        );
        let positioned_visibility: PositionedSquareVisibilityInFov = *fov_result
            .visibilities_of_relative_square([0, 4].into())
            .first()
            .unwrap();
        assert_eq!(positioned_visibility.absolute_fov_center_square(), [23, 20]);
        assert_eq!(
            positioned_visibility
                .portal_rotation_from_relative_to_absolute()
                .quarter_turns(),
            1
        );
    }
}

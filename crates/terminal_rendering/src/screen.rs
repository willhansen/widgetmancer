use std::collections::HashMap;
use std::io::Write;

use euclid::{point2, vec2, Point2D, Vector2D};
use rgb::RGB8;
use utility::coordinate_frame_conversions::{local_square_point_to_world_point, LocalSquarePoint, SquareGridInLocalSquareFrame};
use utility::HalfPlane;

use crate::glyph::glyph_constants::{BLACK, WHITE};
use crate::glyph::{DoubleGlyph, Glyph};
use utility::{coordinate_frame_conversions::{
    
     WorldSquare, WorldStep,
}, flip_y, QuarterTurnsAnticlockwise, RIGHT_I, STEP_RIGHT, STEP_UP};

#[derive(Clone, PartialEq, Debug, Copy)]
pub struct CharacterGridInScreenBufferFrame;

#[derive(Clone, PartialEq, Debug, Copy)]
pub struct SquareGridInScreenBufferFrame;

pub type ScreenBufferCharacterSquare = Point2D<i32, CharacterGridInScreenBufferFrame>;
pub type ScreenBufferCharacterStep = Vector2D<i32, CharacterGridInScreenBufferFrame>;

pub type ScreenBufferSquare = Point2D<i32, SquareGridInScreenBufferFrame>;
pub type ScreenBufferStep = Vector2D<i32, SquareGridInScreenBufferFrame>;

pub type ScreenBufferGlyphMap = HashMap<ScreenBufferCharacterSquare, Glyph>;

/// A rectangle in terminal character cells (origin top-left, 0-indexed).
/// Used for the world viewport and HUD panels; never tied to camera rotation.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ScreenRect {
    pub x: i32,
    pub y: i32,
    pub width: i32,
    pub height: i32,
}

impl ScreenRect {
    pub fn contains(&self, pos: ScreenBufferCharacterSquare) -> bool {
        pos.x >= self.x
            && pos.x < self.x + self.width
            && pos.y >= self.y
            && pos.y < self.y + self.height
    }

    pub fn right(&self) -> i32 {
        self.x + self.width
    }

    pub fn bottom(&self) -> i32 {
        self.y + self.height
    }
}

// Flipped y axis from the world step constants
pub const SCREEN_STEP_ZERO: ScreenBufferStep = vec2(0, 0);
pub const SCREEN_STEP_UP: ScreenBufferStep = vec2(0, -1);
pub const SCREEN_STEP_DOWN: ScreenBufferStep = vec2(0, 1);
pub const SCREEN_STEP_RIGHT: ScreenBufferStep = vec2(1, 0);
pub const SCREEN_STEP_LEFT: ScreenBufferStep = vec2(-1, 0);

pub const SCREEN_STEP_UP_RIGHT: ScreenBufferStep = vec2(1, -1);
pub const SCREEN_STEP_UP_LEFT: ScreenBufferStep = vec2(-1, -1);
pub const SCREEN_STEP_DOWN_LEFT: ScreenBufferStep = vec2(-1, 1);
pub const SCREEN_STEP_DOWN_RIGHT: ScreenBufferStep = vec2(1, 1);

pub struct Screen {
    screen_origin: WorldSquare,
    rotation: QuarterTurnsAnticlockwise,
    /// The camera follows the player's surface altitude: terrain/entity
    /// projections subtract `(altitude - camera_altitude)`, so the player's
    /// glyph lands at the frame centre even when standing on a raised column.
    /// Always 0 on flat boards, which keeps the legacy projection byte-for-byte.
    camera_altitude: i32,
    // TODO: replace with Frame
    pub screen_buffer: Vec<Vec<Glyph>>,
    // (x,y), left to right, top to bottom
    pub current_screen_state: Vec<Vec<Glyph>>,
    // Set when the terminal was re-created (e.g. after suspending for an
    // external editor) so `update_screen` repaints every cell instead of
    // diffing against a stale `current_screen_state`.
    force_redraw: bool,
    // (x,y), left to right, top to bottom
    pub terminal_width: u16,
    pub terminal_height: u16,
    /// The part of the terminal buffer that renders the world. Defaults to
    /// the whole terminal; HUD layouts shrink it to make room for panels while
    /// keeping its camera centred in the viewport.
    viewport: ScreenRect,
}

impl Screen {
    pub fn new(terminal_width: u16, terminal_height: u16) -> Self {
        Screen {
            screen_origin: point2(0, terminal_height as i32 - 1),
            rotation: QuarterTurnsAnticlockwise::default(),
            camera_altitude: 0,
            screen_buffer: vec![
                vec![Glyph::from_char(' '); terminal_height as usize];
                terminal_width as usize
            ],
            current_screen_state: vec![
                vec![Glyph::from_char('x'); terminal_height as usize];
                terminal_width as usize
            ],
            force_redraw: false,
            terminal_width,
            terminal_height,
            viewport: ScreenRect {
                x: 0,
                y: 0,
                width: terminal_width as i32,
                height: terminal_height as i32,
            },
        }
    }
    pub fn new_by_square_dimensions(width: u16, height: u16) -> Self {
        Self::new(width * 2, height)
    }
    pub fn terminal_width(&self) -> i32 {
        self.terminal_width as i32
    }

    pub fn terminal_height(&self) -> i32 {
        self.terminal_height as i32
    }

    #[cfg(test)]
    fn set_screen_origin_by_world_square(&mut self, world_square: WorldSquare) {
        self.screen_origin = world_square;
    }

    pub fn set_screen_center_by_world_square(&mut self, world_square: WorldSquare) {
        self.screen_origin = world_square - self.world_step_from_origin_to_center();
    }

    pub fn camera_altitude(&self) -> i32 {
        self.camera_altitude
    }

    /// See [`Screen::camera_altitude`]. Callers should set this to the player's
    /// surface altitude before a draw so the player renders at the centre.
    pub fn set_camera_altitude(&mut self, altitude: i32) {
        self.camera_altitude = altitude;
    }

    #[cfg(test)]
    fn screen_max_as_world_square(&self) -> WorldSquare {
        self.screen_origin_as_world_square() + self.world_step_from_origin_to_max()
    }

    fn world_step_from_origin_to_max(&self) -> WorldStep {
        let unrotated = self
            .screen_step_from_origin_to_max()
            .reflect(STEP_UP.cast_unit())
            .cast_unit();
        self.rotation.rotate_vector(unrotated)
    }

    fn world_step_from_origin_to_center(&self) -> WorldStep {
        self.world_step_from_origin_to_max() / 2
    }
    fn screen_step_from_origin_to_max(&self) -> ScreenBufferStep {
        vec2(
            self.viewport.width / 2 - 1,
            self.viewport.height.saturating_sub(1),
        )
    }

    fn screen_buffer_step_from_origin_to_center(&self) -> ScreenBufferStep {
        vec2(
            self.viewport.x / 2 + (self.viewport.width / 2 - 1) / 2,
            self.viewport.y + (self.viewport.height.saturating_sub(1)) / 2,
        )
    }

    pub fn viewport(&self) -> ScreenRect {
        self.viewport
    }

    /// Set the world viewport (terminal character cells). Clamped to the
    /// terminal; callers keep `x` and `width` even so squares stay aligned.
    pub fn set_viewport(&mut self, viewport: ScreenRect) {
        let x = viewport.x.clamp(0, self.terminal_width() - 1);
        let y = viewport.y.clamp(0, self.terminal_height() - 1);
        let width = viewport.width.clamp(1, self.terminal_width() - x);
        let height = viewport.height.clamp(1, self.terminal_height() - y);
        self.viewport = ScreenRect {
            x,
            y,
            width,
            height,
        };
    }

    /// Resize the terminal-sized buffers, preserving rotation and the world
    /// point at the screen centre. Fills the new screen black and forces the
    /// next `update_screen` to repaint every cell.
    pub fn resize(&mut self, terminal_width: u16, terminal_height: u16) {
        let old_center = self.screen_center_as_world_square();
        let rotation = self.rotation;
        self.terminal_width = terminal_width;
        self.terminal_height = terminal_height;
        self.screen_buffer = vec![
            vec![Glyph::new(' ', WHITE, BLACK); terminal_height as usize];
            terminal_width as usize
        ];
        self.current_screen_state = vec![
            vec![Glyph::from_char('x'); terminal_height as usize];
            terminal_width as usize
        ];
        self.viewport = ScreenRect {
            x: 0,
            y: 0,
            width: terminal_width.max(1) as i32,
            height: terminal_height.max(1) as i32,
        };
        self.force_redraw = true;
        self.rotation = rotation;
        self.set_screen_center_by_world_square(old_center);
    }

    pub fn reset_viewport(&mut self) {
        self.viewport = ScreenRect {
            x: 0,
            y: 0,
            width: self.terminal_width(),
            height: self.terminal_height(),
        };
    }

    pub fn is_inside_viewport(&self, pos: ScreenBufferCharacterSquare) -> bool {
        self.viewport.contains(pos)
    }

    /// Largest square-ring half-extent that still fits in the viewport.
    pub fn viewport_half_extent_squares(&self) -> i32 {
        (self.viewport.height.min(self.viewport.width / 2).saturating_sub(1)) / 2
    }

    pub fn screen_center_as_world_square(&self) -> WorldSquare {
        self.screen_origin_as_world_square() + self.world_step_from_origin_to_center()
    }
    pub fn screen_origin_as_world_square(&self) -> WorldSquare {
        self.screen_origin
    }

    pub fn screen_center_as_screen_buffer_character_square(&self) -> ScreenBufferCharacterSquare {
        point2(
            self.viewport.x + (self.viewport.width - 1) / 2,
            self.viewport.y + (self.viewport.height - 1) / 2,
        )
    }

    pub fn screen_center_as_screen_buffer_square(&self) -> ScreenBufferSquare {
        self.screen_buffer_step_from_origin_to_center().to_point()
    }

    pub fn world_square_is_at_least_partially_on_screen(&self, square: WorldSquare) -> bool {
        self.world_square_to_both_screen_buffer_character_squares(square)
            .into_iter()
            .any(|buffer_square| self.buffer_character_square_is_on_screen(buffer_square))
    }

    /// Repaint every cell on the next `update_screen`, ignoring the diff
    /// against `current_screen_state`. Used after the terminal is re-created.
    pub fn force_redraw(&mut self) {
        self.force_redraw = true;
    }

    pub fn update_screen(&mut self, writer: &mut Box<dyn Write>) {
        // Now update the graphics where applicable
        let force_redraw = std::mem::take(&mut self.force_redraw);
        for buffer_x in 0..self.terminal_width() {
            for buffer_y in 0..self.terminal_height() {
                let buffer_pos: Point2D<i32, CharacterGridInScreenBufferFrame> =
                    point2(buffer_x, buffer_y);
                if force_redraw
                    || self.screen_buffer[buffer_pos.x as usize][buffer_pos.y as usize]
                        != self.current_screen_state[buffer_pos.x as usize][buffer_pos.y as usize]
                {
                    let screen_pos_starting_at_1 = buffer_pos + vec2(1, 1);
                    write!(
                        writer,
                        "{}",
                        termion::cursor::Goto(
                            screen_pos_starting_at_1.x as u16,
                            screen_pos_starting_at_1.y as u16,
                        )
                    )
                    .unwrap();
                    write!(
                        writer,
                        "{}",
                        self.screen_buffer[buffer_pos.x as usize][buffer_pos.y as usize]
                            .to_string()
                    )
                    .unwrap();
                }
            }
        }
        //write!(
        //stdout,
        //"{}{}",
        //termion::cursor::Goto(1, 1),
        //self.fps() as i32
        //)
        //.unwrap();
        writer.flush().unwrap();
    }

    fn buffer_character_square_is_on_screen(
        &self,
        buffer_char_pos: Point2D<i32, CharacterGridInScreenBufferFrame>,
    ) -> bool {
        self.viewport.contains(buffer_char_pos)
    }

    pub fn rotate(&mut self, rotation: QuarterTurnsAnticlockwise) {
        let old_center = self.screen_center_as_world_square();
        self.rotation += rotation;
        self.set_screen_center_by_world_square(old_center);
    }
    pub fn set_rotation(&mut self, rotation: QuarterTurnsAnticlockwise) {
        let old_center = self.screen_center_as_world_square();
        self.rotation = rotation;
        self.set_screen_center_by_world_square(old_center);
    }
    pub fn rotation(&self) -> QuarterTurnsAnticlockwise {
        self.rotation
    }

    ////////////////////////////////////////////////////////////////////////////////
    // CONVERSIONS START
    ////////////////////////////////////////////////////////////////////////////////

    // world point -> world character point -> buffer point -> screen point
    //       ↓                 ↓                    ↓               ↓
    // world square   world_character square   buffer square   screen square

    pub fn world_square_to_left_screen_buffer_character_square(
        &self,
        world_square: WorldSquare,
    ) -> ScreenBufferCharacterSquare {
        let screen_square = self.world_square_to_screen_buffer_square(world_square);
        self.screen_buffer_square_to_left_screen_buffer_character_square(screen_square)
    }

    pub fn world_square_to_both_screen_buffer_character_squares(
        &self,
        world_position: WorldSquare,
    ) -> [ScreenBufferCharacterSquare; 2] {
        let screen_square = self.world_square_to_screen_buffer_square(world_position);
        self.screen_buffer_square_to_both_screen_buffer_character_squares(screen_square)
    }

    pub fn screen_buffer_character_square_to_world_square(
        &self,
        buffer_square: ScreenBufferCharacterSquare,
    ) -> WorldSquare {
        self.screen_buffer_square_to_world_square(
            self.screen_buffer_character_square_to_screen_buffer_square(buffer_square),
        )
    }

    pub fn screen_buffer_character_square_is_left_glyph_of_world_square(
        &self,
        buffer_square: ScreenBufferCharacterSquare,
    ) -> bool {
        self.world_square_to_left_screen_buffer_character_square(
            self.screen_buffer_character_square_to_world_square(buffer_square),
        ) == buffer_square
    }

    pub fn screen_buffer_character_square_is_left_glyph_of_screen_square(
        &self,
        buffer_character_square: ScreenBufferCharacterSquare,
    ) -> bool {
        self.screen_buffer_character_square_is_left_glyph_of_world_square(buffer_character_square)
    }

    pub fn screen_buffer_character_square_to_screen_buffer_square(
        &self,
        screen_character_square: ScreenBufferCharacterSquare,
    ) -> ScreenBufferSquare {
        point2(screen_character_square.x / 2, screen_character_square.y)
    }

    pub fn screen_buffer_square_to_left_screen_buffer_character_square(
        &self,
        screen_buffer_square: ScreenBufferSquare,
    ) -> ScreenBufferCharacterSquare {
        point2(screen_buffer_square.x * 2, screen_buffer_square.y)
    }

    pub fn screen_buffer_square_to_both_screen_buffer_character_squares(
        &self,
        screen_buffer_square: ScreenBufferSquare,
    ) -> [ScreenBufferCharacterSquare; 2] {
        let left_screen_buffer_character_square =
            self.screen_buffer_square_to_left_screen_buffer_character_square(screen_buffer_square);
        [
            left_screen_buffer_character_square,
            left_screen_buffer_character_square + STEP_RIGHT.cast_unit(),
        ]
    }

    pub fn world_step_to_screen_step(&self, world_step: WorldStep) -> ScreenBufferStep {
        let rotated: WorldStep = (-self.rotation()).rotate_vector(world_step);
        let flipped: WorldStep = flip_y(rotated);
        flipped.cast_unit()
    }
    pub fn screen_step_to_world_step(&self, screen_step: ScreenBufferStep) -> WorldStep {
        let flipped: ScreenBufferStep = flip_y(screen_step);
        let rotated: ScreenBufferStep = self.rotation().rotate_vector(flipped);
        rotated.cast_unit()
    }

    pub fn world_square_to_screen_buffer_square(
        &self,
        world_square: WorldSquare,
    ) -> ScreenBufferSquare {
        let world_step_from_screen_center = world_square - self.screen_center_as_world_square();

        // compensate for screen rotation
        let screen_step_from_screen_center =
            self.world_step_to_screen_step(world_step_from_screen_center);

        self.screen_center_as_screen_buffer_square() + screen_step_from_screen_center
    }

    pub fn screen_buffer_square_to_world_square(
        &self,
        screen_square: ScreenBufferSquare,
    ) -> WorldSquare {
        let screen_step_from_center = screen_square - self.screen_center_as_screen_buffer_square();

        let world_step_from_screen_center = self.screen_step_to_world_step(screen_step_from_center);

        self.screen_center_as_world_square() + world_step_from_screen_center
    }

    /// The screen square a world square projects to at `altitude`. Altitude
    /// shifts strictly up the screen (one row per voxel) regardless of view
    /// rotation, matching `cube_iso`'s projection P. The `camera_altitude`
    /// offset makes the player's own surface land at the frame centre.
    pub fn world_square_and_altitude_to_screen_buffer_square(
        &self,
        world_square: WorldSquare,
        altitude: i32,
    ) -> ScreenBufferSquare {
        self.world_square_to_screen_buffer_square(world_square)
            + vec2(0, -(altitude - self.camera_altitude))
    }

    ////////////////////////////////////////////////////////////////////////////////
    // CONVERSIONS END
    ////////////////////////////////////////////////////////////////////////////////

    pub fn get_screen_glyphs_at_world_square(&self, world_pos: WorldSquare) -> DoubleGlyph {
        let buffer_pos = self.world_square_to_left_screen_buffer_character_square(world_pos);
        [
            self.get_screen_buffered_glyph(buffer_pos).clone(),
            self.get_screen_buffered_glyph(buffer_pos + RIGHT_I.cast_unit())
                .clone(),
        ]
    }
    pub fn get_screen_glyphs_at_visual_offset_from_center(
        &self,
        visual_offset: ScreenBufferStep,
    ) -> DoubleGlyph {
        self.get_glyphs_at_screen_square(
            self.screen_center_as_screen_buffer_square() + visual_offset,
        )
    }

    pub fn all_screen_squares(&self) -> Vec<ScreenBufferSquare> {
        let mut the_squares = vec![];
        for buffer_x in self.viewport.x..self.viewport.right() {
            for buffer_y in self.viewport.y..self.viewport.bottom() {
                let screen_buffer_character_square: ScreenBufferCharacterSquare =
                    point2(buffer_x, buffer_y);
                if !self.screen_buffer_character_square_is_left_glyph_of_screen_square(
                    screen_buffer_character_square,
                ) {
                    continue;
                }
                let screen_square = self.screen_buffer_character_square_to_screen_buffer_square(
                    screen_buffer_character_square,
                );
                the_squares.push(screen_square);
            }
        }
        the_squares
    }

    pub fn get_screen_buffered_glyph(&self, pos: ScreenBufferCharacterSquare) -> &Glyph {
        return &self.screen_buffer[pos.x as usize][pos.y as usize];
    }
    pub fn get_glyphs_at_screen_square(&self, square: ScreenBufferSquare) -> DoubleGlyph {
        self.screen_buffer_square_to_both_screen_buffer_character_squares(square)
            .map(|s| *self.get_screen_buffered_glyph(s))
    }

    pub fn print_screen_buffer(&self) {
        Self::print_buffer_of_glyphs(&self.screen_buffer);
    }

    pub fn print_buffer_of_glyphs(buffer: &Vec<Vec<Glyph>>) {
        let buffer_width = buffer.len();
        let buffer_height = buffer[0].len();
        for y in 0..buffer_height as usize {
            let mut row_string = String::new();
            for x in 0..buffer_width as usize {
                row_string += &buffer[x][y].to_string();
            }
            row_string += &Glyph::reset_colors();
            if y % 5 == 0 || y == buffer_height as usize - 1 {
                row_string += &format!("――{}", y);
            }
            println!("{}", row_string);
        }

        let mut x_markings = " ".repeat(buffer_width as usize);
        let mut x_numbers = " ".repeat(buffer_width as usize);

        for x in 0..buffer_width as usize {
            if x % 5 == 0 || x == buffer_width as usize - 1 {
                x_markings.insert_str(x, "|");
                x_numbers.insert_str(x, &(x.to_string()));
            }
        }
        println!("{}", x_markings);
        println!("{}", x_numbers);
    }

    pub fn draw_string_to_screen(&mut self, screen_square: ScreenBufferSquare, the_string: &str) {
        for i in 0..the_string.chars().count() {
            let character: char = the_string.chars().nth(i).unwrap();
            let buffer_pos =
                self.screen_buffer_square_to_left_screen_buffer_character_square(screen_square);
            let x = buffer_pos.x + i as i32;
            let y = buffer_pos.y;
            if self.buffer_character_square_is_on_screen(point2(x, y)) {
                self.screen_buffer[x as usize][y as usize] = Glyph::from_char(character);
            }
        }
    }
    fn draw_glyph_straight_to_screen_buffer(
        &mut self,
        new_glyph: Glyph,
        buffer_square: ScreenBufferCharacterSquare,
    ) {
        // Clip rather than panic. A world square occupies two character
        // columns, so an odd-width screen has a half-visible square in its last
        // column; dropping the off-screen half is the correct visual.
        if !self.buffer_character_square_is_on_screen(buffer_square) {
            return;
        }

        self.screen_buffer[buffer_square.x as usize][buffer_square.y as usize] = new_glyph;
    }

    pub fn draw_glyphs_straight_to_screen_square(
        &mut self,
        glyphs: DoubleGlyph,
        screen_square: ScreenBufferSquare,
    ) {
        let buffer_squares =
            self.screen_buffer_square_to_both_screen_buffer_character_squares(screen_square);
        (0..2)
            .for_each(|i| self.draw_glyph_straight_to_screen_buffer(glyphs[i], buffer_squares[i]));
    }

    pub fn fill_screen_buffer(&mut self, color: RGB8) {
        for x in 0..self.terminal_width as usize {
            for y in 0..self.terminal_height as usize {
                self.screen_buffer[x][y] = Glyph::new(' ', WHITE, color);
            }
        }
    }
}

pub fn local_square_point_to_local_character_point(
    local_square_point: LocalSquarePoint,
    character_index_in_square: usize,
) -> LocalCharacterPoint {
    assert!([0, 1].contains(&character_index_in_square));
    let world_point = local_square_point_to_world_point(local_square_point, point2(0, 0));
    // The reference square is hardcoded to world (0,0), whose left character
    // square is character (0,0), so the deprecated char-grid chain collapses
    // to the char frame's affine transform: x' = 2x+0.5, y' = y.
    LocalCharacterPoint::new(
        world_point.x * 2.0 + 0.5 - character_index_in_square as f32,
        world_point.y,
    )
}
pub fn local_square_half_plane_to_local_character_half_plane(
    square_half_plane: HalfPlane<f32, SquareGridInLocalSquareFrame>,
    character_index_in_square: usize,
) -> HalfPlane<f32, CharacterGridInLocalCharacterFrame> {
    square_half_plane.with_transformed_points(|p| {
        local_square_point_to_local_character_point(p, character_index_in_square)
    })
}



#[derive(Clone, PartialEq, Debug, Copy)]
pub struct CharacterGridInLocalCharacterFrame;

pub type LocalCharacterSquare = Point2D<i32, CharacterGridInLocalCharacterFrame>;
pub type LocalCharacterPoint = Point2D<f32, CharacterGridInLocalCharacterFrame>;



#[cfg(test)]
mod tests {
    use ntest::assert_false;
    use pretty_assertions::{assert_eq, assert_ne};

    use utility::{STEP_LEFT, STEP_RIGHT, STEP_UP};

    use super::*;

    fn set_up_10x10_character_screen() -> Screen {
        let terminal_width = 10;
        let terminal_height = 10;
        Screen::new(terminal_width, terminal_height)
    }

    #[allow(dead_code)]
    fn set_up_nxn_character_screen(n: u16) -> Screen {
        Screen::new(n, n)
    }

    fn set_up_nxn_square_screen(n: u16) -> Screen {
        Screen::new(n * 2, n)
    }

    #[derive(Clone)]
    struct CountingWriter(std::rc::Rc<std::cell::RefCell<usize>>);

    impl Write for CountingWriter {
        fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
            *self.0.borrow_mut() += buf.len();
            Ok(buf.len())
        }
        fn flush(&mut self) -> std::io::Result<()> {
            Ok(())
        }
    }

    #[test]
    fn force_redraw_repaints_when_nothing_changed() {
        let mut screen = set_up_10x10_character_screen();
        let count = std::rc::Rc::new(std::cell::RefCell::new(0));
        let mut writer: Box<dyn Write> = Box::new(CountingWriter(count.clone()));

        // The first paint syncs `current_screen_state` to the buffer (as
        // `Graphics::display` does).
        screen.update_screen(&mut writer);
        screen.current_screen_state = screen.screen_buffer.clone();
        *count.borrow_mut() = 0;
        screen.update_screen(&mut writer);
        assert_eq!(*count.borrow(), 0, "matching state should not repaint");

        screen.force_redraw();
        screen.update_screen(&mut writer);
        assert!(*count.borrow() > 0, "force_redraw should repaint every cell");
    }

    #[test]
    fn test_world_to_screen_buffer() {
        let g = set_up_10x10_character_screen();

        assert_eq!(g.screen_origin_as_world_square(), point2(0, 9));

        assert_eq!(
            g.world_square_to_left_screen_buffer_character_square(point2(0, 0)),
            point2(0, 9)
        );

        assert_eq!(
            g.world_square_to_left_screen_buffer_character_square(point2(
                1,
                g.terminal_height() - 2,
            )),
            point2(2, 1),
        );
    }

    #[test]
    fn test_world_to_screen_should_bias_up_left() {
        let s0 = set_up_nxn_square_screen(5);
        assert_eq!(s0.screen_origin_as_world_square(), point2(0, 4));
        assert_eq!(s0.screen_center_as_world_square(), point2(2, 2));
        assert_eq!(
            s0.world_square_to_screen_buffer_square(point2(0, 0)),
            point2(0, 4)
        );

        let s1 = set_up_nxn_square_screen(19);
        assert_eq!(s1.screen_center_as_world_square(), point2(9, 9));
        assert_eq!(
            s1.world_square_to_screen_buffer_square(point2(0, 0)),
            point2(0, 18)
        );

        let s2 = set_up_nxn_square_screen(20);
        assert_eq!(s2.screen_origin_as_world_square(), point2(0, 19));
        assert_eq!(s2.screen_center_as_world_square(), point2(9, 10));
        assert_eq!(
            s2.world_square_to_screen_buffer_square(point2(0, 0)),
            point2(0, 19)
        );

        let s3 = set_up_nxn_square_screen(21);
        assert_eq!(s3.screen_center_as_world_square(), point2(10, 10));
        assert_eq!(
            s3.world_square_to_screen_buffer_square(point2(0, 0)),
            point2(0, 20)
        );
    }

    #[test]
    fn test_screen_origin_set_get_consistency() {
        let mut s = set_up_nxn_square_screen(23);
        let new_center = point2(24, 89);
        s.set_screen_center_by_world_square(new_center);
        assert_eq!(s.screen_center_as_world_square(), new_center);
    }

    #[test]
    fn test_screen_max_position() {
        let mut s = set_up_nxn_square_screen(5);

        s.set_screen_origin_by_world_square(point2(7, 95));

        assert_eq!(s.screen_max_as_world_square(), point2(11, 91));
    }

    #[test]
    fn test_screen_max_position_with_rotation() {
        let mut s = set_up_nxn_square_screen(5);
        s.set_rotation(QuarterTurnsAnticlockwise::new(3));
        s.set_screen_origin_by_world_square(point2(3, 79));

        assert_eq!(s.screen_max_as_world_square(), point2(-1, 75));
    }

    #[test]
    fn test_world_to_screen_with_screen_motion() {
        let mut g = set_up_10x10_character_screen();

        let world_square: WorldSquare = point2(0, 0);
        let screen_pos_1 = g.world_square_to_left_screen_buffer_character_square(world_square);

        g.set_screen_origin_by_world_square(g.screen_origin_as_world_square() + STEP_RIGHT);

        let screen_pos_2 = g.world_square_to_left_screen_buffer_character_square(world_square);

        assert_ne!(screen_pos_1, screen_pos_2);
        assert_eq!(screen_pos_2, screen_pos_1 + STEP_LEFT.cast_unit() * 2);
    }

    #[test]
    fn test_world_square_is_on_screen() {
        let g = Screen::new(41, 20);
        let xmax = 20;
        let ymax = 19;

        assert!(
            g.world_square_is_at_least_partially_on_screen(point2(0, 0)),
            "bottom_left"
        );
        assert!(
            !g.world_square_is_at_least_partially_on_screen(point2(-1, 0)),
            "one step left of bottom left"
        );
        assert!(
            !g.world_square_is_at_least_partially_on_screen(point2(0, -1)),
            "one step down of bottom left"
        );

        assert!(
            g.world_square_is_at_least_partially_on_screen(point2(xmax, ymax)),
            "top right of visible board squares.  Partially visible"
        );
        assert!(
            !g.world_square_is_at_least_partially_on_screen(point2(xmax, ymax + 1)),
            "one step up of top right of visible board"
        );
        assert!(
            !g.world_square_is_at_least_partially_on_screen(point2(xmax, -1)),
            "one down of bottom right"
        );
        assert!(
            !g.world_square_is_at_least_partially_on_screen(point2(xmax + 1, ymax)),
            "one right of top right"
        );
    }

    #[test]
    fn test_screen_rotation_square_to_square() {
        let mut s = Screen::new(20, 20);
        let center = point2(3, 5);
        s.set_screen_center_by_world_square(center);
        assert_eq!(s.screen_center_as_world_square(), center);

        assert_eq!(s.rotation(), QuarterTurnsAnticlockwise::new(0));
        assert_eq!(
            s.world_square_to_screen_buffer_square(center + STEP_UP * 2),
            point2(4, 7)
        );
        assert_eq!(
            s.screen_buffer_square_to_world_square(point2(0, -2)),
            point2(-1, 16)
        );

        s.rotate(QuarterTurnsAnticlockwise::new(1));

        assert_eq!(s.rotation(), QuarterTurnsAnticlockwise::new(1));
        assert_eq!(s.screen_center_as_world_square(), center);
        assert_eq!(
            s.world_square_to_screen_buffer_square(center + STEP_UP * 2),
            s.screen_center_as_screen_buffer_square() + SCREEN_STEP_RIGHT * 2
        );
        assert_eq!(
            s.screen_buffer_square_to_world_square(
                s.screen_center_as_screen_buffer_square() + SCREEN_STEP_RIGHT * 2
            ),
            center + STEP_UP * 2
        );
        s.rotate(QuarterTurnsAnticlockwise::new(6));

        assert_eq!(s.rotation(), QuarterTurnsAnticlockwise::new(3));
        assert_eq!(s.screen_center_as_world_square(), center);
        assert_eq!(
            s.world_square_to_screen_buffer_square(center + STEP_LEFT),
            s.screen_center_as_screen_buffer_square() + SCREEN_STEP_DOWN
        );
        assert_eq!(
            s.screen_buffer_square_to_world_square(
                s.screen_center_as_screen_buffer_square() + SCREEN_STEP_DOWN
            ),
            point2(2, 5)
        );
    }

    #[test]
    fn test_world_square_is_on_screen_with_screen_rotation() {
        let mut s = Screen::new_by_square_dimensions(100, 5);
        s.set_screen_center_by_world_square(point2(300, 20));
        assert_eq!(s.screen_center_as_world_square(), point2(300, 20));

        assert!(s.world_square_is_at_least_partially_on_screen(point2(340, 22)));
        assert_false!(s.world_square_is_at_least_partially_on_screen(point2(370, 20)));
        assert_false!(s.world_square_is_at_least_partially_on_screen(point2(300, 26)));

        s.set_rotation(QuarterTurnsAnticlockwise::new(1));
        assert_eq!(s.screen_center_as_world_square(), point2(300, 20));

        assert_false!(s.world_square_is_at_least_partially_on_screen(point2(340, 22)));
        assert!(s.world_square_is_at_least_partially_on_screen(point2(302, -20)));
        assert!(s.world_square_is_at_least_partially_on_screen(point2(300, 26)));
    }

    #[test]
    fn altitude_shifts_projection_up_one_row_per_voxel() {
        let s = Screen::new(20, 20);
        let square = point2(3, 4);
        let ground = s.world_square_to_screen_buffer_square(square);
        for altitude in [0, 1, 5] {
            let projected = s.world_square_and_altitude_to_screen_buffer_square(square, altitude);
            assert_eq!(projected.x, ground.x);
            assert_eq!(projected.y, ground.y - altitude);
        }
    }

    #[test]
    fn altitude_shift_is_upright_under_rotation() {
        let mut s = Screen::new_by_square_dimensions(20, 20);
        s.set_screen_center_by_world_square(point2(5, 5));
        s.set_rotation(QuarterTurnsAnticlockwise::new(1));
        let square = point2(6, 5);
        let ground = s.world_square_to_screen_buffer_square(square);
        let raised = s.world_square_and_altitude_to_screen_buffer_square(square, 2);
        assert_eq!(raised.x, ground.x, "altitude does not move sideways");
        assert_eq!(raised.y, ground.y - 2, "altitude always moves up the screen");
    }

    #[test]
    fn test_screen_rotation_pivots_around_center_square() {
        let mut s = Screen::new(20, 20);
        let center = point2(3, 5);
        s.set_screen_center_by_world_square(center);
        let start_origin = s.screen_origin_as_world_square();

        assert_eq!(s.rotation(), QuarterTurnsAnticlockwise::new(0));
        assert_eq!(s.screen_center_as_world_square(), center);
        assert_eq!(s.screen_origin_as_world_square(), start_origin);
        (0..3).for_each(|i| {
            s.rotate(QuarterTurnsAnticlockwise::new(1));

            assert_eq!(s.rotation(), QuarterTurnsAnticlockwise::new(i + 1));
            assert_eq!(s.screen_center_as_world_square(), center);
            assert_ne!(s.screen_origin_as_world_square(), start_origin);
        });
    }
    #[test]
    fn test_local_square_point_to_local_character_point() {
        assert_eq!(
            local_square_point_to_local_character_point(point2(0.0, 0.0), 0),
            point2(0.5, 0.0)
        );
        assert_eq!(
            local_square_point_to_local_character_point(point2(0.0, 0.0), 1),
            point2(-0.5, 0.0)
        );
    }

    #[test]
    fn drawing_an_odd_width_edge_square_clips_instead_of_panicking() {
        // An odd terminal width leaves a half-visible world square in the last
        // column (left char `width - 1`, right char `width`). Drawing it must
        // drop the off-screen half rather than panic.
        let mut screen = Screen::new(33, 13);
        let edge_square = point2(16, 6); // left character column 32, right column 33
        let glyphs: DoubleGlyph = [Glyph::from_char('▌'), Glyph::from_char('▐')];

        screen.draw_glyphs_straight_to_screen_square(glyphs, edge_square);

        // The on-screen left half was written; the off-screen right half was
        // clipped (no panic, no out-of-bounds index).
        assert_eq!(screen.screen_buffer[32][6], Glyph::from_char('▌'));
    }
}

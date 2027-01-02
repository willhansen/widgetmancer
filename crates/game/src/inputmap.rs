use euclid::*;
use termion::event::{Event, Key, MouseButton, MouseEvent};

use crate::game::Game;
use terminal_rendering::screen::{
    ScreenBufferStep, SCREEN_STEP_DOWN, SCREEN_STEP_DOWN_LEFT, SCREEN_STEP_DOWN_RIGHT,
    SCREEN_STEP_LEFT, SCREEN_STEP_RIGHT, SCREEN_STEP_UP, SCREEN_STEP_UP_LEFT, SCREEN_STEP_UP_RIGHT,
};
use utility::coordinate_frame_conversions::*;

pub const ROTATE_CLOCKWISE_KEY: char = 'q';
pub const ROTATE_COUNTERCLOCKWISE_KEY: char = 'e';
pub const RADIAL_ATTACK_KEY: char = ' ';
pub const SMITE_KEY: char = 'f';
pub const SPEAR_KEY: char = 'g';
pub const ARROW_KEY: char = 't';
pub const TOP_DOWN_VIEW_KEY: char = 'v';
pub const FOV_SHADOWS_KEY: char = 'o';

pub struct InputMap {
    prev_mouse_square: WorldSquare,
    terminal_size: (u16, u16), // (width, height)
}

/// Legend rows for the live controls. Hotkey characters come from the same
/// constants the input handler matches, so a key change updates the legend.
pub fn legend_control_hints() -> Vec<(&'static str, String)> {
    vec![
        ("Move", "WASD/hjkl/arrows".to_string()),
        ("Blink", "Shift+move".to_string()),
        (
            "Rotate",
            format!("{ROTATE_CLOCKWISE_KEY}/{ROTATE_COUNTERCLOCKWISE_KEY}"),
        ),
        (
            "View",
            format!("{TOP_DOWN_VIEW_KEY} flat, {FOV_SHADOWS_KEY} shadows"),
        ),
        ("Radial", "Space".to_string()),
        ("Spear", SPEAR_KEY.to_string()),
        ("Arrow", ARROW_KEY.to_string()),
        ("Smite", SMITE_KEY.to_string()),
        ("Report", "Ctrl-P".to_string()),
        ("Quit", "Esc/Ctrl-C".to_string()),
        ("Mouse", "click/drag".to_string()),
    ]
}

impl InputMap {
    pub fn new(width: u16, height: u16) -> InputMap {
        InputMap {
            prev_mouse_square: point2((width / 2) as i32, (height / 2) as i32),
            terminal_size: (width, height),
        }
    }

    pub fn resize(&mut self, width: u16, height: u16) {
        self.terminal_size = (width, height);
    }

    fn char_to_screen_direction(c: char) -> Option<ScreenBufferStep> {
        match c.to_lowercase().next().unwrap() {
            'k' | 'w' => Some(SCREEN_STEP_UP),
            'j' | 's' => Some(SCREEN_STEP_DOWN),
            'h' | 'a' => Some(SCREEN_STEP_LEFT),
            'l' | 'd' => Some(SCREEN_STEP_RIGHT),
            'y' => Some(SCREEN_STEP_UP_LEFT),
            'u' => Some(SCREEN_STEP_UP_RIGHT),
            'b' => Some(SCREEN_STEP_DOWN_LEFT),
            'n' => Some(SCREEN_STEP_DOWN_RIGHT),
            _ => None,
        }
    }

    fn key_to_screen_direction(k: Key) -> Option<ScreenBufferStep> {
        match k {
            Key::Char(c) => Self::char_to_screen_direction(c),
            Key::Up => Some(SCREEN_STEP_UP),
            Key::Down => Some(SCREEN_STEP_DOWN),
            Key::Left => Some(SCREEN_STEP_LEFT),
            Key::Right => Some(SCREEN_STEP_RIGHT),
            _ => None,
        }
    }
    fn is_shifted_key(k: Key) -> bool {
        if let Key::Char(c) = k {
            // TODO: Don't know if this works with the number keys
            c.is_uppercase()
        } else {
            false
        }
    }

    pub fn handle_event(&mut self, game: &mut Game, evt: Event) {
        match evt {
            Event::Key(ke) => match ke {
                Key::Esc | Key::Ctrl('c') => game.quit(),
                Key::Char(ROTATE_CLOCKWISE_KEY) => game.rotate_view(1),
                Key::Char(ROTATE_COUNTERCLOCKWISE_KEY) => game.rotate_view(-1),
                Key::Char(RADIAL_ATTACK_KEY) => game.do_player_radial_attack(),
                Key::Char(SMITE_KEY) => game.smite_selected_square(),
                Key::Char(SPEAR_KEY) => game.do_player_spear_attack(),
                Key::Char(ARROW_KEY) => game.do_player_shoot_arrow(),
                Key::Char(TOP_DOWN_VIEW_KEY) => game.toggle_top_down_view(),
                Key::Char(FOV_SHADOWS_KEY) => game.toggle_fov_shadows(),
                _ => {
                    if let Some(screen_direction) = Self::key_to_screen_direction(ke) {
                        if Self::is_shifted_key(ke) {
                            game.player_blink_relative_to_screen(screen_direction);
                        } else {
                            game.try_slide_player_relative_to_screen(screen_direction)
                                .ok();
                        }
                    }
                }
            },
            Event::Mouse(me) => match me {
                MouseEvent::Press(MouseButton::Left, term_x, term_y) => {
                    if let Some(square) = game.world_square_at_terminal_cell(term_x, term_y) {
                        game.try_set_player_position(square).unwrap_or_default();
                    }
                }
                MouseEvent::Press(MouseButton::Right, term_x, term_y) => {
                    if let Some(square) = game.world_square_at_terminal_cell(term_x, term_y) {
                        self.prev_mouse_square = square;
                    }
                }
                MouseEvent::Hold(term_x, term_y) => {
                    if let Some(square) = game.world_square_at_terminal_cell(term_x, term_y) {
                        //game.place_line_of_blocks(self.prev_mouse_pos, (x, y), game.selected_block);
                        game.try_set_player_position(square).unwrap_or_default();
                        self.prev_mouse_square = square;
                    }
                }
                _ => {}
            },
            _ => {}
        }
    }

    #[allow(dead_code)]
    fn screen_to_world(&self, terminal_position: &(u16, u16)) -> WorldSquare {
        // terminal indexes from 1, and the y axis goes top to bottom
        WorldSquare::new(
            (terminal_position.0 as i32 - 1) / 2,
            self.terminal_size.1 as i32 - terminal_position.1 as i32,
        )
    }
}

#[cfg(test)]
mod tests {
    use pretty_assertions::{assert_eq, assert_ne};

    use super::*;

    #[test]
    fn legend_hints_use_the_input_key_constants() {
        let hints = legend_control_hints();
        let rotate = hints.iter().find(|(key, _)| *key == "Rotate").unwrap();
        assert!(rotate
            .1
            .contains(&format!("{ROTATE_CLOCKWISE_KEY}/{ROTATE_COUNTERCLOCKWISE_KEY}")));
        let view = hints.iter().find(|(key, _)| *key == "View").unwrap();
        assert!(view.1.contains(&format!(
            "{TOP_DOWN_VIEW_KEY} flat, {FOV_SHADOWS_KEY} shadows"
        )));
    }

    #[test]
    fn v_and_o_toggle_top_down_view_and_shadows() {
        let mut game = crate::utils_for_tests::set_up_game_with_player();
        let mut input = InputMap::new(40, 20);
        assert!(!game.top_down_view());
        assert!(game.fov_shadows_enabled());
        input.handle_event(&mut game, Event::Key(Key::Char('v')));
        assert!(game.top_down_view());
        input.handle_event(&mut game, Event::Key(Key::Char('v')));
        assert!(!game.top_down_view());
        input.handle_event(&mut game, Event::Key(Key::Char('o')));
        assert!(!game.fov_shadows_enabled());
        input.handle_event(&mut game, Event::Key(Key::Char('o')));
        assert!(game.fov_shadows_enabled());
    }

    #[test]
    fn test_screen_to_world_lower_left() {
        let input_map = InputMap::new(100, 50);
        let terminal_pos: (u16, u16) = (1, 50);
        let world_pos = input_map.screen_to_world(&terminal_pos);
        let correct_world_pos = WorldSquare::new(0, 0);
        assert_eq!(correct_world_pos, world_pos);
    }

    #[test]
    fn test_screen_to_world_upper_left() {
        // 50 squares x 50 squares
        let input_map = InputMap::new(100, 50);
        let terminal_pos: (u16, u16) = (1, 1);
        let world_pos = input_map.screen_to_world(&terminal_pos);
        let correct_world_pos = WorldSquare::new(0, 49);
        assert_eq!(correct_world_pos, world_pos);
    }

    #[test]
    fn test_screen_to_world_lower_right() {
        let input_map = InputMap::new(100, 50);
        let terminal_pos: (u16, u16) = (100, 50);
        let world_pos = input_map.screen_to_world(&terminal_pos);
        let correct_world_pos = WorldSquare::new(49, 0);
        assert_eq!(correct_world_pos, world_pos);
    }

    #[test]
    fn test_screen_to_world_upper_right() {
        let input_map = InputMap::new(100, 50);
        let terminal_pos: (u16, u16) = (100, 1);
        let world_pos = input_map.screen_to_world(&terminal_pos);
        let correct_world_pos = WorldSquare::new(49, 49);
        assert_eq!(correct_world_pos, world_pos);
    }

    #[test]
    fn test_q_and_e_rotate_the_view_and_esc_quits() {
        let mut game = crate::utils_for_tests::set_up_game_with_player();
        let mut input = InputMap::new(40, 20);
        let start = game.graphics().screen.rotation().quarter_turns();
        input.handle_event(&mut game, Event::Key(Key::Char('q')));
        let after_q = game.graphics().screen.rotation().quarter_turns();
        assert_eq!(after_q.rem_euclid(4), (start + 1).rem_euclid(4));
        input.handle_event(&mut game, Event::Key(Key::Char('e')));
        let after_e = game.graphics().screen.rotation().quarter_turns();
        assert_eq!(after_e.rem_euclid(4), start.rem_euclid(4));
        input.handle_event(&mut game, Event::Key(Key::Esc));
        assert!(!game.running());
    }

    #[test]
    fn test_screen_to_world_two_characters_one_square() {
        let input_map = InputMap::new(100, 50);
        // odd to even, moving right, is same square
        let terminal_pos1: (u16, u16) = (35, 25);
        let terminal_pos2: (u16, u16) = (36, 25);
        let world_pos1 = input_map.screen_to_world(&terminal_pos1);
        let world_pos2 = input_map.screen_to_world(&terminal_pos2);
        assert_eq!(world_pos1, world_pos2);
    }
}

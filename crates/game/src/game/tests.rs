//! Inline tests for the `game` module, extracted from the `game` god module
//! (ROADMAP.md item 1, step 6). Kept as a child module (`#[cfg(test)] mod
//! tests;` in `mod.rs`) rather than integration tests so the tests retain
//! access to `Game` internals (private fields and methods) via `use super::*`.

    use crate::fov_stuff::{
        print_fov_as_absolute, print_fov_as_relative, PositionedSquareVisibilityInFov,
    };
    use ::num::integer::Roots;
    use ntest::{assert_about_eq, assert_false};
    use pretty_assertions::{assert_eq, assert_ne};
    use terminal_rendering::glyph_constants::named_chars;

    use crate::game;
    use crate::graphics::drawable::{ArrowDrawable, Drawable, DrawableEnum};
    use crate::graphics::hud::HUD_GAP;
    use crate::piece::PieceType::Rook;
    use crate::piece::Upgrade;
    use crate::game::spawning::TURNS_TO_SPAWN_PAWN;
    use crate::utils_for_tests::*;
    use terminal_rendering::glyph::glyph_constants::{
        BLACK, BLOCK_FG, BLUE, FULL_BLOCK, GREY, LEFT_HALF_BLOCK, OUT_OF_SIGHT_COLOR, PLAYER_COLOR,
        DOWN_POINTING_TRIANGLE, RED, RIGHT_HALF_BLOCK, THICK_ARROWS,
        UPPER_HALF_BLOCK, UPPER_ONE_EIGHTH_BLOCK, UP_POINTING_TRIANGLE, WHITE,
    };

    use super::*;

    #[test]
    fn test_try_set_player_on_block_is_fail() {
        let mut game = Game::new(20, 10, LogicalTime::ZERO);
        game.place_player(point2(5, 5));
        game.place_block(point2(3, 3));
        assert!(game.try_set_player_position(point2(3, 3)).is_err());
    }

    #[test]
    fn test_blocks_block_view() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(5, 5));
        game.place_block(point2(5, 4));
        let test_square = point2(5, 3);
        assert_false!(game.square_is_fully_visible_to_player(test_square));
    }

    #[test]
    fn test_fov_mask_non_partials() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(5, 5));
        for i in 0..4 {
            game.place_block(game.player_square() + STEP_DOWN + STEP_RIGHT * i);
        }
        let relative_squares_that_should_be_fully_visible = vec![
            STEP_RIGHT,
            STEP_UP_RIGHT,
            STEP_UP,
            STEP_RIGHT * 2,
            STEP_UP_LEFT,
            STEP_LEFT,
        ];
        let relative_squares_that_should_be_fully_blocked = vec![
            STEP_DOWN * 2,
            STEP_DOWN * 2 + STEP_RIGHT,
            STEP_DOWN * 2 + STEP_RIGHT * 2,
            STEP_DOWN * 2 + STEP_RIGHT * 3,
        ];
        for step in relative_squares_that_should_be_fully_visible {
            let square = game.player_square() + step;
            assert!(
                game.square_is_fully_visible_to_player(square),
                "should be fully visible.  square: {}",
                point_to_string(square)
            );
        }
        for step in relative_squares_that_should_be_fully_blocked {
            let square = game.player_square() + step;
            assert!(
                game.square_is_not_visible_to_player(square),
                "should be fully blocked.  square: {}",
                point_to_string(square)
            );
        }
    }

    #[test]
    fn test_faction_moves_closest_piece_to_player() {
        let mut game = set_up_game_with_player();
        let king_square = game.player_square() + STEP_UP_RIGHT * 3;
        game.place_new_king_pawn_faction(king_square);
        let test_square = king_square + STEP_DOWN_LEFT;
        assert_false!(game.square_is_empty(test_square));
        game.move_non_arrow_factions();
        assert!(game.square_is_empty(test_square));
    }

    #[test]
    fn test_pawn_reproduction_in_surrounded_squares() {
        let mut game = set_up_10x10_game();
        let test_square = point2(5, 5);
        let faction = game.get_new_faction();
        for step in ORTHOGONAL_STEPS {
            game.place_piece(Piece::new(OmniDirectionalPawn, faction), test_square + step);
        }
        assert_eq!(game.pieces.len(), 4);
        for _ in 0..=TURNS_TO_SPAWN_PAWN {
            game.tick_pawn_incubation();
        }
        assert!(game.pieces.len() > 4);
    }

    #[test]
    fn test_pawn_reproduction_does_not_apply_to_filled_squares() {
        let mut game = set_up_10x10_game();

        let test_square = point2(5, 5);
        let faction = game.get_new_faction();

        for step in ORTHOGONAL_STEPS {
            game.place_piece(Piece::new(OmniDirectionalPawn, faction), test_square + step);
        }
        game.place_piece(Piece::new(OmniDirectionalPawn, faction), test_square);

        assert_eq!(game.pieces.len(), 5);
        for _ in 0..=TURNS_TO_SPAWN_PAWN {
            game.tick_pawn_incubation();
        }
        assert_eq!(game.pieces.len(), 5);
    }

    #[test]
    fn test_faction_with_only_pawns_becomes_red_pawns() {
        let mut game = set_up_10x10_game();

        let king_square = point2(5, 5);
        let test_square = king_square + STEP_UP_RIGHT;
        game.place_new_king_pawn_faction(king_square);
        let placed_faction = game.get_piece_at(king_square).unwrap().faction;

        assert_eq!(
            game.get_piece_at(test_square).unwrap().faction,
            placed_faction
        );
        assert_ne!(
            game.get_piece_at(test_square).unwrap().faction,
            game.red_pawn_faction
        );

        game.capture_piece_at(king_square);
        game.on_turn_end();

        let the_piece = game.get_piece_at(test_square).unwrap();
        assert_ne!(the_piece.faction, placed_faction);
        assert_eq!(the_piece.faction, game.red_pawn_faction);
    }

    #[test]
    fn test_red_pawn_looks_red() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_red_pawn(square);
        game.draw_headless_now();
        let glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_world_square(square);
        assert_eq!(glyphs.get(0).unwrap().fg_color, RED_PAWN_COLOR);
    }

    #[test]
    fn test_red_pawns_dont_move_if_stable() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(0, 0));
        let center_square = point2(5, 5);
        let pawn_squares: SquareSet = ORTHOGONAL_STEPS
            .iter()
            .map(|&step| center_square + step)
            .collect();
        for &pawn_square in &pawn_squares {
            game.place_red_pawn(pawn_square);
        }
        game.move_non_arrow_factions();
        let found_pawn_squares: SquareSet = game.pieces.keys().cloned().collect();
        assert_eq!(pawn_squares, found_pawn_squares);
    }

    #[test]
    fn test_red_pawn_will_move_into_protection() {
        let mut game = set_up_10x10_game();
        let moving_pawn_square = point2(5, 5);
        let correct_end_square = moving_pawn_square + STEP_LEFT;
        game.place_red_pawn(correct_end_square + STEP_DOWN_LEFT);
        game.place_red_pawn(moving_pawn_square);
        game.move_piece_at_square_and_return_end_position_if_moved(moving_pawn_square);
        assert!(game.pieces.contains_key(&correct_end_square));
    }

    #[test]
    fn test_red_pawns_dont_try_to_capture_each_other() {
        let mut game = set_up_10x10_game();
        let start_square = point2(5, 5);

        for dx in 0..3 {
            for dy in 0..3 {
                let vec = vec2(dx, dy);
                game.place_red_pawn(start_square + vec);
            }
        }
        let num_pieces_at_start = game.pieces.len();
        game.move_piece_at_square_and_return_end_position_if_moved(start_square);
        assert_eq!(num_pieces_at_start, game.pieces.len());
    }

    #[test]
    fn test_red_pawns_try_to_not_pack_tightly() {
        let mut game = set_up_10x10_game();
        let pawn_squares = (4..=6).flat_map(|x| (4..=5).map(move |y| point2(x, y)));
        for square in pawn_squares {
            game.place_red_pawn(square);
        }
        assert_eq!(game.piece_type_count(OmniDirectionalPawn), 6);
        let test_square = point2(5, 5);
        assert_false!(game.square_is_empty(test_square));
        game.move_piece_at_square_and_return_end_position_if_moved(test_square);
        assert!(game.square_is_empty(test_square));
    }

    #[test]
    fn test_red_pawns_slightly_prefer_movement_over_non_movement() {
        let mut game = set_up_10x10_game();
        let pawn_square = point2(5, 5);
        game.place_red_pawn(pawn_square);
        assert_false!(game.square_is_empty(pawn_square));
        game.move_piece_at_square_and_return_end_position_if_moved(pawn_square);
        assert!(game.square_is_empty(pawn_square));
    }

    #[test]
    fn test_death_cube_kills_player() {
        let mut game = set_up_game_with_player();
        let death_cube_start_pos = (game.player_square() + STEP_LEFT).to_f32();
        let death_cube_start_vel = STEP_RIGHT.to_f32() * 20.0;
        game.place_linear_death_cube(death_cube_start_pos, death_cube_start_vel);
        assert!(game.player_is_alive());
        game.tick_death_cubes(Duration::from_secs_f32(1.0));
        assert_false!(game.player_is_alive());
    }

    #[test]
    fn test_death_cube_kills_rook() {
        let mut game = set_up_10x10_game();
        let rook_square = point2(5, 5);
        game.place_piece(Piece::new(Rook, game.default_enemy_faction), rook_square);
        let death_cube_start_pos = (rook_square + STEP_LEFT).to_f32();
        let death_cube_start_vel = STEP_RIGHT.to_f32() * 20.0;
        game.place_linear_death_cube(death_cube_start_pos, death_cube_start_vel);
        assert!(!game.pieces.is_empty());
        game.tick_death_cubes(Duration::from_secs_f32(1.0));
        assert!(game.pieces.is_empty());
    }

    #[test]
    fn test_death_cube_can_be_seen() {
        let mut game = set_up_10x10_game();
        let test_square = point2(5, 5);

        game.draw_headless_now();
        assert!(game
            .graphics
            .screen
            .get_screen_glyphs_at_world_square(test_square)
            .looks_solid());

        let death_cube_start_pos = test_square.to_f32() + vec2(0.3, 0.0);
        game.place_linear_death_cube(death_cube_start_pos, vec2(0.0, 0.0));

        game.draw_headless_now();
        assert!(!game
            .graphics
            .screen
            .get_screen_glyphs_at_world_square(test_square)
            .looks_solid());
    }

    #[test]
    fn test_death_cube_moves() {
        let mut game = set_up_10x10_game();
        game.place_linear_death_cube(point2(3.0, 4.5), vec2(1.0, 0.0));
        game.tick_death_cubes(Duration::from_secs_f32(1.0));
        assert_about_eq!(game.death_cubes[0].position.x, 4.0);
    }

    #[test]
    fn test_death_cube_visually_moves() {
        let mut game = set_up_10x10_game();
        let test_square = point2(5, 5);

        game.draw_headless_now();
        let get_solidness = |game: &Game| -> Vec<bool> {
            (0..4)
                .map(|dx| {
                    game.graphics
                        .screen
                        .get_screen_glyphs_at_world_square(test_square + STEP_RIGHT * dx)
                        .looks_solid()
                })
                .collect()
        };

        let squares_that_look_solid = get_solidness(&game);
        assert_eq!(squares_that_look_solid, vec![true, true, true, true]);

        let death_cube_start_pos = test_square.to_f32() + vec2(0.3, 0.0);
        game.place_linear_death_cube(death_cube_start_pos, vec2(1.0, 0.0));

        game.draw_headless_now();
        let squares_that_look_solid = get_solidness(&game);
        assert_eq!(squares_that_look_solid, vec![false, false, true, true]);

        game.tick_death_cubes(Duration::from_secs_f32(1.0));

        game.draw_headless_now();
        let squares_that_look_solid = get_solidness(&game);
        assert_eq!(squares_that_look_solid, vec![true, false, false, true]);
    }

    #[test]
    fn test_death_cubes_change_color_over_time() {
        let mut game = set_up_10x10_game();
        let test_square = point2(3, 3);
        game.place_linear_death_cube(test_square.to_f32(), vec2(0.0, 0.0));
        game.draw_headless_at_duration_from_start(Duration::from_secs_f32(1.0));
        let cube_color_1 = game
            .graphics
            .screen
            .get_screen_glyphs_at_world_square(test_square)
            .get_solid_color()
            .unwrap();
        game.draw_headless_at_duration_from_start(Duration::from_secs_f32(1.23432));
        let cube_color_2 = game
            .graphics
            .screen
            .get_screen_glyphs_at_world_square(test_square)
            .get_solid_color()
            .unwrap();
        assert_ne!(cube_color_1, cube_color_2);
    }

    #[test]
    fn test_death_cube_turret_shoots_death_cubes() {
        let mut game = set_up_10x10_game();
        let turret_square = point2(5, 5);
        game.place_death_turret(turret_square);
        assert!(game.death_cubes.is_empty());
        game.tick_realtime_effects(Duration::from_secs_f32(5.0));
        assert!(!game.death_cubes.is_empty());

        game.tick_death_cubes(Duration::from_secs_f32(1.0));
        assert!(!game.pieces.is_empty());
    }

    #[test]
    fn test_death_cubes_vanish_when_off_board() {
        let mut game = set_up_nxn_game(5);
        game.place_linear_death_cube(point2(4.9, 4.9), vec2(20.0, 0.0));
        assert!(!game.death_cubes.is_empty());
        game.tick_death_cubes(Duration::from_secs_f32(5.0));
        assert!(game.death_cubes.is_empty());
    }

    #[test]
    fn test_player_blink() {
        let mut game = set_up_game_with_player();
        let start_pos = game.player_square();
        game.player_blink(STEP_RIGHT);
        let square_blink_dist = (game.player_square() - start_pos).square_length();
        assert!(square_blink_dist > 1);
    }

    #[test]
    fn test_blink_is_also_strafe() {
        let mut game = set_up_game_with_player();
        let start_pos = game.player_square();
        game.raw_set_player_faced_direction(STEP_UP.into());
        game.player_blink(STEP_RIGHT);
        assert_eq!(game.player_faced_direction(), STEP_UP.into());
    }

    #[test]
    fn test_player_no_blink_through_block() {
        let mut game = set_up_game_with_player();
        let start_pos = game.player_square();
        let block_pos = game.player_square() + STEP_RIGHT * 3;
        game.place_block(block_pos);
        game.player_blink(STEP_RIGHT);
        assert_eq!(game.player_square(), block_pos + STEP_LEFT);
    }

    #[test]
    fn test_blink_leaves_blue_trail() {
        let mut game = set_up_game_with_player();
        let start_pos = game.player_square();
        game.player_blink(STEP_RIGHT);
        let end_pos = game.player_square();

        // TODO: why is the duration necessary? (might be just a random empty block)
        game.draw_headless_at_duration_from_start(Duration::from_secs_f32(0.1));

        // check all the intermediate squares, but only require at least one of the two characters in each square has a particle
        (start_pos.x + 1..end_pos.x).for_each(|x| {
            let square = point2(x, start_pos.y);
            let glyphs = game
                .graphics
                .screen
                .get_screen_glyphs_at_world_square(square);
            //assert!(!glyphs.looks_solid());
            assert!(
                glyphs[0].fg_color == BLINK_EFFECT_COLOR
                    || glyphs[1].fg_color == BLINK_EFFECT_COLOR
            );
        })
    }

    #[test]
    fn test_overlapping_blink_trails_have_uniform_color() {
        let mut game = set_up_game_with_player();
        let start_pos = game.player_square();
        game.player_blink(STEP_RIGHT);
        let end_pos = game.player_square();
        game.player_blink(STEP_LEFT);

        let blink_step = end_pos - start_pos;

        // only check before the blink trail's fade-out starts (0.75s in);
        // past that the color is a fade intermediate, not BLINK_EFFECT_COLOR
        for i in 0..8 {
            // TODO: why is the duration necessary? (might be just randomness)
            let delta = Duration::from_secs_f32(i as f32 * 0.1);
            game.draw_headless_at_duration_from_start(delta);
            //game.draw_headless_now();
            for dx in 1..blink_step.x {
                let square = start_pos + vec2(dx, 0);
                let glyphs = game
                    .graphics
                    .screen
                    .get_screen_glyphs_at_world_square(square);
                // There might not be particles in every character square.  Don't test the empty ones
                if !glyphs[0].looks_solid() {
                    assert_eq!(glyphs[0].fg_color, BLINK_EFFECT_COLOR);
                }
                if !glyphs[1].looks_solid() {
                    assert_eq!(glyphs[1].fg_color, BLINK_EFFECT_COLOR);
                }
            }
        }
    }

    #[test]
    fn test_blink_animation_is_removed_after_its_duration() {
        let mut game = set_up_game_with_player();
        game.player_blink(STEP_RIGHT);
        assert_eq!(game.graphics.num_active_animations(), 1);

        // BlinkAnimation::duration() is 1.0s; draw well past it.
        // Guards the extract_if-must-be-consumed fix in remove_finished_animations.
        game.draw_headless_at_duration_from_start(Duration::from_secs_f32(2.0));

        assert_eq!(game.graphics.num_active_animations(), 0);
    }

    #[test]
    fn test_blink_trail_fades_toward_background_not_black() {
        let mut game = set_up_game_with_player();
        let start_pos = game.player_square();
        game.player_blink(STEP_RIGHT);
        let end_pos = game.player_square();

        // halfway through the fade (age ≈ 0.875s of 1.0s)
        game.draw_headless_at_duration_from_start(Duration::from_secs_f32(0.875));

        let mut squares_checked = 0;
        for x in start_pos.x + 1..end_pos.x {
            let square = point2(x, start_pos.y);
            let glyphs = game
                .graphics
                .screen
                .get_screen_glyphs_at_world_square(square);
            let Some(dot) = glyphs.iter().find(|g| g.has_fg()) else {
                continue;
            };
            squares_checked += 1;
            let f = game.graphics.floor_color_at_square(square);
            let d = dot.fg_color;
            let c = BLINK_EFFECT_COLOR;
            // mid-fade: strictly between floor and cobalt on every channel
            // where they differ — near neither endpoint, and never near black
            for ((d, f), c) in [d.r, d.g, d.b]
                .into_iter()
                .zip([f.r, f.g, f.b])
                .zip([c.r, c.g, c.b])
            {
                if f != c {
                    let (lo, hi) = (f.min(c), f.max(c));
                    assert!(
                        d > lo + 8 && d < hi - 8,
                        "dot channel {d} not strictly between floor {f} and cobalt {c}"
                    );
                }
            }
        }
        assert!(squares_checked > 0);
    }

    #[test]
    fn test_try_to_blink_but_blocked() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(0, 0));
        game.player_blink(STEP_LEFT);
    }

    #[test]
    fn test_protected_piece_has_fully_colored_background() {
        let mut game = set_up_10x10_game();
        let square1 = point2(5, 5);
        game.place_red_pawn(square1);
        game.place_red_pawn(square1 + STEP_UP_RIGHT);
        game.draw_headless_now();
        let pawn_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_world_square(square1);

        assert_eq!(pawn_glyphs[0].bg_color, DANGER_SQUARE_COLOR);
        assert_eq!(pawn_glyphs[1].bg_color, DANGER_SQUARE_COLOR);
    }

    #[test]
    fn test_blink_range_upgrade() {
        let mut game = set_up_nxn_game(20);
        let start = point2(5, 5);
        game.place_player(start);
        let start_blink_range = 3;
        game.player().blink_range = start_blink_range;
        game.player_blink(STEP_RIGHT);
        assert_eq!(
            (start - game.player_square()).square_length().sqrt(),
            start_blink_range as i32
        );

        let upgrade_square = point2(5, 6);
        game.place_upgrade(BlinkRange, upgrade_square);

        game.move_player_to(upgrade_square);

        game.player_blink(STEP_RIGHT);

        assert_eq!(
            (upgrade_square - game.player_square())
                .square_length()
                .sqrt(),
            start_blink_range as i32 + 1
        );
    }

    #[test]
    fn test_kings_drop_upgrades() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_piece(Piece::new(King, game.default_enemy_faction), square);
        assert!(game.floor_features.upgrades.is_empty());
        game.capture_piece_at(square);
        assert_eq!(game.floor_features.upgrades.get(&square).unwrap(), &BlinkRange);
    }

    #[test]
    fn test_soldier() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        let piece = Piece::from_type(OmniDirectionalSoldier);
        game.place_piece(piece, square);
        assert_false!(piece.can_turn());
        assert!(game
            .on_board_move_squares_for_piece_at(square, false)
            .contains(&(square + STEP_RIGHT)));
        assert!(game
            .guarded_squares_for_piece_at(square)
            .contains(&(square + STEP_RIGHT)))
    }

    #[test]
    fn test_turning_soldier_turns_toward_player() {
        let mut game = set_up_10x10_game();
        let player_square = point2(5, 5);
        game.place_player(player_square);

        let soldier_square = player_square + STEP_LEFT * 3;

        game.place_piece(Piece::from_type(TurningSoldier), soldier_square);
        game.get_mut_piece_at(soldier_square)
            .unwrap()
            .set_faced_direction(STEP_UP.into());

        assert_eq!(
            game.move_options_for_piece_at(soldier_square),
            vec![soldier_square + STEP_UP]
        );
        game.move_all_pieces();
        assert_eq!(
            game.move_options_for_piece_at(soldier_square),
            vec![soldier_square + STEP_RIGHT]
        );
    }

    #[test]
    fn test_turning_pawn_turns_toward_player() {
        let mut game = set_up_10x10_game();
        let player_square = point2(5, 5);
        game.place_player(player_square);

        let square = player_square + STEP_LEFT * 3;
        game.place_piece(Piece::from_type(TurningPawn), square);

        game.get_mut_piece_at(square)
            .unwrap()
            .set_faced_direction(STEP_UP.into());

        assert_eq!(
            game.move_options_for_piece_at(square),
            vec![square + STEP_UP]
        );
        game.move_all_pieces();
        assert_eq!(
            game.move_options_for_piece_at(square),
            vec![square + STEP_RIGHT]
        );
    }

    #[test]
    fn test_player_radial_attack() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_player(square);
        KING_STEPS
            .iter()
            .for_each(|&step: &WorldStep| game.place_piece(Piece::pawn(), square + step));
        game.place_piece(Piece::pawn(), square + STEP_RIGHT * 2);
        assert_eq!(game.pieces.len(), 9);
        game.do_player_radial_attack();
        assert_eq!(game.pieces.len(), 1);
    }

    #[test]
    fn test_player_spear_attack() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_player(square);
        game.player().faced_direction = STEP_RIGHT.into();

        game.place_piece(Piece::pawn(), square + STEP_RIGHT * 2);
        assert_eq!(game.pieces.len(), 1);
        game.do_player_spear_attack();
        assert_eq!(game.pieces.len(), 0);
    }

    #[test]
    fn test_arrow_travels() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_arrow(square, STEP_RIGHT.into());
        assert!(game.is_arrow_at(square));
        assert_eq!(game.arrows().len(), 1);
        game.tick_projectile_arrows();
        assert!(game.is_arrow_at(square + STEP_RIGHT));
        assert_eq!(game.arrows().len(), 1);
    }

    #[test]
    fn test_draw_arrows() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_arrow(square, STEP_RIGHT.into());
        game.draw_headless_now();
        let glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_world_square(square);
        assert_false!(glyphs.looks_solid());
    }

    #[test]
    fn test_player_shoot_arrow() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_player(square);
        game.player().faced_direction = STEP_RIGHT.into();
        assert!(game.arrows().is_empty());
        game.do_player_shoot_arrow();
        assert_false!(game.arrows().is_empty());
    }

    #[test]
    fn test_player_shoot_arrow_diagonal() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_player(square);
        game.player().faced_direction = STEP_UP_RIGHT.into();
        assert!(game.arrows().is_empty());
        game.do_player_shoot_arrow();
        assert_false!(game.arrows().is_empty());
    }

    #[test]
    fn test_player_can_capture_arrow() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_player(square + STEP_UP);
        game.place_arrow(square, STEP_RIGHT.into());
        assert_false!(game.arrows().is_empty());
        game.move_player_to(square);
        assert!(game.arrows().is_empty());
    }

    #[test]
    fn test_player_can_step_through_portal() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(5, 5));
        game.place_single_sided_one_way_portal(
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(5, 5), STEP_RIGHT.into()),
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(5, 7), STEP_LEFT.into()),
        );
        game.try_slide_player(STEP_RIGHT).expect("move player");

        assert_eq!(game.player_square(), point2(5, 7));
        assert_eq!(game.player_faced_direction(), STEP_LEFT.into());
    }

    #[test]
    fn portal_traversal_height_delta_must_land_on_local_floor() {
        let entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            point2(5, 5),
            STEP_RIGHT.into(),
        );
        let exit = SquareWithOrthogonalDir::from_square_and_worldstep(
            point2(5, 7),
            STEP_LEFT.into(),
        );
        let mut mismatched = set_up_10x10_game();
        mismatched.place_player(point2(5, 5));
        mismatched.place_single_sided_one_way_portal_with_elevations(
            entrance,
            exit,
            None,
            Some(1),
        );
        assert!(
            mismatched.try_slide_player(STEP_RIGHT).is_err(),
            "portal height transform must not arrive at an unsupported altitude"
        );
        assert_eq!(mismatched.player_square(), point2(5, 5));

        let mut matched = set_up_10x10_game();
        matched.place_player(point2(5, 5));
        matched.place_single_sided_one_way_portal(entrance, exit);
        matched.try_slide_player(STEP_RIGHT).expect("matching floor traversal");
        assert_eq!(matched.player_square(), point2(5, 7));
    }

    #[test]
    fn portal_view_frame_reports_aperture_screen_offset() {
        let mut game = set_up_giant_staircase_game();
        game.place_player(point2(35, 10));
        let fov = game.player_field_of_view();
        let portal_layers: Vec<_> = fov
            .at_least_partially_visible_relative_squares_including_subviews()
            .into_iter()
            .filter_map(|relative| fov.resolved_visibility(relative))
            .filter(|visibility| visibility.portal_depth() > 0)
            .collect();
        assert!(!portal_layers.is_empty());
        assert!(
            portal_layers.iter().all(|visibility| {
                visibility.frame_altitude_offset() == 6
                    && visibility.frame_screen_offset() == 2
            }),
            "from altitude 3 to destination ground 7 via entrance ground 1, expected altitude offset 6 and screen offset 2, got {:?}",
            portal_layers
                .iter()
                .map(|v| (v.frame_altitude_offset(), v.frame_screen_offset()))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn test_portal_steps() {
        let mut game = set_up_10x10_game();
        let entrance_step =
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(2, 6), STEP_UP.into());
        let exit_step =
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(5, 2), STEP_RIGHT.into());
        game.place_single_sided_one_way_portal(entrance_step, exit_step);
        assert_eq!(
            game.portal_aware_single_step(entrance_step.into()).unwrap(),
            exit_step.into()
        );
    }

    #[test]
    fn test_move_through_multiple_portals() {
        let mut game = set_up_10x10_game();
        let start =
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(2, 6), STEP_RIGHT.into());
        let mid =
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(5, 5), STEP_DOWN.into());
        let end =
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(5, 2), STEP_LEFT.into());
        game.place_single_sided_one_way_portal(start, mid);
        game.place_single_sided_one_way_portal(mid, end);
        assert_eq!(
            game.multiple_portal_aware_steps(start.into(), 2).unwrap(),
            end.into()
        );
    }

    #[test]
    fn test_arrow_through_portal() {
        let mut game = set_up_10x10_game();
        let start =
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(2, 6), STEP_RIGHT.into());
        let end =
            SquareWithOrthogonalDir::from_square_and_worldstep(point2(5, 2), STEP_DOWN.into());
        game.place_single_sided_one_way_portal(start, end);
        game.place_arrow(start.square(), start.direction().into());
        game.tick_projectile_arrows();
        assert_eq!(game.arrows().get(&end.square()), Some(&STEP_DOWN.into()));
    }

    #[test]
    fn test_piece_capture_through_portal() {
        let mut game = set_up_10x10_game();
        let enemy_square = point2(5, 5);
        let player_square = point2(2, 2);
        let entrance =
            SquareWithOrthogonalDir::from_square_and_worldstep(enemy_square, STEP_RIGHT.into());
        let exit =
            SquareWithOrthogonalDir::from_square_and_worldstep(player_square, STEP_DOWN.into());
        game.place_single_sided_one_way_portal(entrance, exit);
        game.place_piece(Piece::from_type(OmniDirectionalSoldier), enemy_square);
        game.place_player(player_square);
        assert!(game.player_is_alive());
        game.move_all_pieces();
        assert_false!(game.player_is_alive());
        assert!(game.is_non_player_piece_at(player_square));
    }

    #[test]
    fn test_spear_stab_through_portal() {
        let mut game = set_up_10x10_game();
        let enemy_square = point2(5, 5);
        let player_square = point2(2, 2);
        let entrance =
            SquareWithOrthogonalDir::from_square_and_worldstep(player_square, STEP_RIGHT.into());
        let exit =
            SquareWithOrthogonalDir::from_square_and_worldstep(enemy_square, STEP_DOWN.into());

        game.place_single_sided_one_way_portal(entrance, exit);

        game.place_piece(Piece::from_type(OmniDirectionalSoldier), enemy_square);

        game.place_player(player_square);
        game.player().faced_direction = entrance.direction().into();

        assert_false!(game.pieces.is_empty());
        game.do_player_spear_attack();
        assert!(game.pieces.is_empty());
    }

    #[test]
    fn test_arrow_does_not_turn_toward_player() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(5, 5));
        let arrow_square = point2(3, 5);
        game.place_arrow(arrow_square, STEP_LEFT.into());
        game.move_all_pieces();
        assert!(game.is_arrow_at(arrow_square + STEP_LEFT));
        assert_eq!(
            game.arrows().get(&(arrow_square + STEP_LEFT)),
            Some(&STEP_LEFT.into())
        );
    }

    #[test]
    fn test_see_through_portal() {
        let mut game = set_up_10x10_game();

        let player_square = point2(2, 2);
        game.place_player(player_square);

        let enemy_square = player_square + STEP_UP * 2;
        game.place_piece(Piece::from_type(OmniDirectionalSoldier), enemy_square);

        let entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            player_square + STEP_RIGHT,
            STEP_RIGHT.into(),
        );
        let exit = SquareWithOrthogonalDir::from_square_and_worldstep(
            enemy_square + STEP_DOWN,
            STEP_UP.into(),
        );
        game.place_single_sided_one_way_portal(entrance, exit);

        game.draw_headless_now();
        let visible_enemy_square = player_square + STEP_RIGHT * 3;


        // game.graphics.print_screen_buffer();

        let fov = game.player_field_of_view();

        assert_eq!(fov.sub_fovs().len(), 1);
        assert_eq!(fov.visibilities_of_absolute_square(enemy_square).len(), 2);
        assert_eq!(
            game.graphics
                .screen
                .get_screen_glyphs_at_world_square(visible_enemy_square)
                .to_clean_string(),
            game.graphics
                .get_drawable_for_square_from_draw_buffer(enemy_square)
                .unwrap()
                .to_glyphs()
                .to_clean_string()
        );
    }

    #[test]
    fn test_observed_crash_from_one_pillar_shadow() {
        let mut game = set_up_nxn_game(20);
        let player_square = point2(0, 0);
        let block_offset = vec2(14, -5);
        game.place_player(player_square);
        game.place_block(player_square + block_offset);
        game.draw_headless_now();
        // shouldn't crash
    }

    #[test]
    fn test_observed_crash_from_seeing_back_of_portal() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(5, 5));
        let block_square = game.player_square() + STEP_RIGHT * 4;
        let entrance_square = block_square + STEP_UP_RIGHT;
        let exit_square = block_square + STEP_DOWN_RIGHT * 4;
        game.place_single_sided_one_way_portal(
            SquareWithOrthogonalDir::from_square_and_step(entrance_square, STEP_DOWN.into()),
            SquareWithOrthogonalDir::from_square_and_step(exit_square, STEP_LEFT.into()),
        );
        game.draw_headless_now();
    }

    #[test]
    fn test_observed_crash_from_being_near_portal() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(5, 5));
        game.place_single_sided_one_way_portal(
            SquareWithOrthogonalDir::from_square_and_step(
                game.player_square() + STEP_DOWN_RIGHT,
                STEP_DOWN.into(),
            ),
            SquareWithOrthogonalDir::from_square_and_step(
                game.player_square() + STEP_DOWN_LEFT * 3,
                STEP_RIGHT.into(),
            ),
        );
        game.draw_headless_now();
    }

    #[test]
    fn test_observed_crash_from_being_near_portal_2() {
        let mut game = set_up_nxn_game(20);
        game.place_player(point2(5, 5));
        game.place_single_sided_one_way_portal(
            SquareWithOrthogonalDir::from_square_and_step(
                game.player_square() + STEP_DOWN_LEFT,
                STEP_DOWN.into(),
            ),
            SquareWithOrthogonalDir::from_square_and_step(
                game.player_square() + STEP_DOWN_LEFT * 3,
                STEP_RIGHT.into(),
            ),
        );
        game.draw_headless_now();
    }

    #[test]
    fn test_see_through_portal_while_next_to_it() {
        let mut game = set_up_10x10_game();

        let player_square = point2(5, 5);
        game.place_player(player_square);

        let enemy_square = player_square + STEP_RIGHT * 2;
        game.place_piece(Piece::from_type(OmniDirectionalSoldier), enemy_square);

        let entrance =
            SquareWithOrthogonalDir::from_square_and_worldstep(player_square, STEP_RIGHT.into());
        let exit =
            SquareWithOrthogonalDir::from_square_and_worldstep(enemy_square, STEP_RIGHT.into());
        game.place_single_sided_one_way_portal(entrance, exit);

        game.draw_headless_now();
        let correct_apparent_enemy_square = player_square + STEP_RIGHT;


        // game.graphics.print_screen_buffer();

        let fov = game.player_field_of_view();

        assert_eq!(fov.sub_fovs().len(), 1);
        assert_eq!(fov.visibilities_of_absolute_square(enemy_square).len(), 1);
        assert_eq!(
            game.graphics
                .screen
                .get_screen_glyphs_at_world_square(correct_apparent_enemy_square)
                .to_clean_string(),
            game.graphics
                .get_drawable_for_square_from_draw_buffer(enemy_square)
                .unwrap()
                .to_glyphs()
                .to_clean_string()
        );
    }

    #[test]
    fn test_portals_causing_shadows_at_certain_angles() {
        let mut game = set_up_nxn_game(20);

        let player_square = point2(10, 10);
        game.place_player(player_square);

        let entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            player_square + STEP_DOWN_RIGHT * 3,
            STEP_RIGHT.into(),
        );
        let exit = entrance.with_offset(STEP_RIGHT * 2);
        game.place_single_sided_one_way_portal(entrance, exit);

        game.draw_headless_now();
        let square_that_should_be_visible = entrance.square() + STEP_DOWN_LEFT;


        // game.graphics.screen.print_screen_buffer();

        let fov = game.player_field_of_view();

        assert_eq!(
            fov.visibilities_of_absolute_square(square_that_should_be_visible)
                .len(),
            1
        );
        assert_ne!(
            game.graphics
                .get_drawable_for_square_from_draw_buffer(square_that_should_be_visible)
                .unwrap()
                .to_glyphs()
                .get_solid_color()
                .unwrap(),
            OUT_OF_SIGHT_COLOR
        );
    }

    #[test]
    fn test_rotate_screen() {
        let mut game = set_up_nxn_game(20);

        let player_square = point2(10, 10);
        game.place_player(player_square);
        game.raw_set_player_faced_direction(STEP_RIGHT.into());

        let step_to_enemy = STEP_RIGHT * 2;

        let enemy_square = player_square + step_to_enemy;
        game.place_piece(Piece::from_type(OmniDirectionalSoldier), enemy_square);

        game.draw_headless_now();
        let enemy_chars = game
            .graphics
            .get_drawable_for_square_from_draw_buffer(enemy_square)
            .unwrap()
            .to_glyphs()
            .to_clean_string();

        let player_square = game.player_square();

        assert_eq!(
            game.graphics
                .screen
                .get_screen_glyphs_at_world_square(enemy_square)
                .to_clean_string(),
            enemy_chars
        );

        let player_screen_char_square = game
            .graphics
            .screen
            .world_square_to_left_screen_buffer_character_square(player_square);

        assert_eq!(
            game.graphics
                .screen
                .get_screen_buffered_glyph(player_screen_char_square + STEP_RIGHT.cast_unit() * 4)
                .character,
            enemy_chars.chars().collect_vec()[0]
        );

        game.graphics
            .screen
            .rotate(QuarterTurnsAnticlockwise::new(3));

        game.draw_headless_now();

        assert_eq!(
            game.graphics
                .screen
                .get_screen_glyphs_at_world_square(enemy_square)
                .to_clean_string(),
            enemy_chars
        );
        let player_screen_char_square = game
            .graphics
            .screen
            .world_square_to_left_screen_buffer_character_square(player_square);

        assert_eq!(
            game.graphics
                .screen
                .get_screen_buffered_glyph(
                    player_screen_char_square + SCREEN_STEP_UP.cast_unit() * 2
                )
                .character,
            enemy_chars.chars().collect_vec()[0]
        );
    }

    #[test]
    fn test_screen_rotates_when_stepping_through_portal() {
        let mut game = set_up_10x10_game();
        let player_square = point2(5, 5);
        game.place_player(player_square);
        let entrance_step =
            SquareWithOrthogonalDir::from_square_and_worldstep(player_square, STEP_RIGHT.into());
        let exit_step = SquareWithOrthogonalDir::from_square_and_worldstep(
            player_square + STEP_DOWN_RIGHT * 3,
            STEP_UP.into(),
        );
        game.place_single_sided_two_way_portal(entrance_step, exit_step);

        game.draw_headless_now();
        assert_eq!(
            game.graphics.screen.rotation(),
            QuarterTurnsAnticlockwise::new(0)
        );

        game.try_slide_player_by_direction(STEP_RIGHT.into(), 1)
            .ok();
        assert_eq!(
            game.portal_aware_single_step(entrance_step.into()).unwrap(),
            exit_step.into()
        );

        game.draw_headless_now();
        assert_eq!(
            game.graphics.screen.rotation(),
            QuarterTurnsAnticlockwise::new(1)
        );
    }

    #[test]
    fn test_move_relative_to_screen() {
        let mut game = set_up_10x10_game();
        let player_square = point2(5, 5);
        game.place_player(player_square);
        game.graphics
            .screen
            .rotate(QuarterTurnsAnticlockwise::new(1));
        game.try_slide_player_relative_to_screen(SCREEN_STEP_UP)
            .expect("slide");
        assert_eq!(game.player_square(), player_square + STEP_LEFT);
    }

    #[test]
    fn test_blink_relative_to_screen() {
        let mut game = set_up_10x10_game();
        let player_square = point2(5, 5);
        game.place_player(player_square);
        game.graphics
            .screen
            .rotate(QuarterTurnsAnticlockwise::new(1));
        game.player_blink_relative_to_screen(SCREEN_STEP_UP);
        assert_eq!(game.player_square().y, player_square.y);
        assert!(game.player_square().x < player_square.x);
    }

    #[test]
    fn test_rotated_shadows() {
        let player_square = point2(5, 5);

        let mut unrotated_game = set_up_10x10_game();
        let mut rotated_game = set_up_10x10_game();
        rotated_game
            .graphics
            .screen
            .rotate(QuarterTurnsAnticlockwise::new(-1));

        let mut games = [unrotated_game, rotated_game];
        let shadow_glyphs: Vec<DoubleGlyph> = games
            .iter_mut()
            .map(|game: &mut Game| {
                game.place_player(player_square);
                let right_of_player = player_square
                    + game
                        .graphics
                        .screen
                        .screen_step_to_world_step(SCREEN_STEP_RIGHT);

                game.place_block(right_of_player);
                game.draw_headless_now();

                let shadow_screen_square = game
                    .graphics
                    .screen
                    .world_square_to_screen_buffer_square(player_square)
                    + SCREEN_STEP_UP_RIGHT;
                game.graphics
                    .screen
                    .get_glyphs_at_screen_square(shadow_screen_square)
            })
            .collect_vec();
        assert_eq!(
            shadow_glyphs[0].to_clean_string(),
            shadow_glyphs[1].to_clean_string()
        );
    }

    #[test]
    fn fov_shadows_toggle_ignores_sight_blockers_and_clears_cache() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(5, 5));
        game.place_block(point2(5, 4));
        let behind_block = point2(5, 3);
        assert!(!game.square_is_fully_visible_to_player(behind_block));
        game.set_fov_cache_enabled(true);
        let _ = game.player_fov_for_draw();
        assert!(game.fov_cache.is_some());
        game.set_fov_shadows_enabled(false);
        assert!(game.fov_cache.is_none(), "shadow toggle must invalidate cached FOV");
        assert!(game.square_is_fully_visible_to_player(behind_block));
        game.set_fov_shadows_enabled(true);
        assert!(!game.square_is_fully_visible_to_player(behind_block));
    }

    #[test]
    fn test_can_fail_to_walk_into_block_without_crashing() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(5, 5));
        game.place_block(game.player_square() + STEP_RIGHT);
        game.try_slide_player_relative_to_screen(SCREEN_STEP_RIGHT)
            .ok();
    }

    #[test]
    fn test_partial_shadows_are_drawn() {
        let player_square = point2(5, 5);
        let mut game = set_up_10x10_game();
        game.place_player(player_square);
        let right_of_player = player_square
            + game
                .graphics
                .screen
                .screen_step_to_world_step(SCREEN_STEP_RIGHT);

        game.place_block(right_of_player);
        game.draw_headless_now();

        let shadow_screen_square = game
            .graphics
            .screen
            .world_square_to_screen_buffer_square(player_square)
            + SCREEN_STEP_UP_RIGHT;
        let glyphs = game
            .graphics
            .screen
            .get_glyphs_at_screen_square(shadow_screen_square);
        assert_eq!("🭞🭚", glyphs.to_clean_string());
        assert_ne!(glyphs[0].fg_color, glyphs[1].bg_color);
    }

    fn set_up_player_just_left_of_portal_through_wall() -> Game {
        let player_square = point2(5, 5);
        let mut game = set_up_10x10_game();
        game.place_player(player_square);

        let entrance_square = player_square;
        let exit_square = entrance_square + STEP_RIGHT * 2;
        let entrance =
            SquareWithOrthogonalDir::from_square_and_step(entrance_square, STEP_RIGHT.into());
        let exit = SquareWithOrthogonalDir::from_square_and_step(exit_square, STEP_RIGHT.into());
        game.place_double_sided_two_way_portal(entrance, exit);

        let r = 2;
        let n = 2 * r + 1;
        (0..n).for_each(|i| {
            game.place_block(entrance_square + STEP_RIGHT + STEP_UP * r + STEP_DOWN * i)
        });
        game
    }

    #[test]
    fn test_do_not_see_block_through_portal() {
        let mut game = set_up_player_just_left_of_portal_through_wall();

        game.draw_headless_now();

        game.graphics.screen.print_screen_buffer();

        let up_right_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_UP_RIGHT);
        assert_false!(up_right_glyphs.looks_solid());
    }

    #[test]
    fn test_freestanding_portals_can_be_seamless() {
        let player_square = point2(5, 5);
        let mut game = set_up_10x10_game();
        game.place_player(player_square);
        game.graphics.tint_portals = false;

        let entrance_square = game.player_square();
        let exit_square = entrance_square + STEP_RIGHT * 3;
        let entrance =
            SquareWithOrthogonalDir::from_square_and_step(entrance_square, STEP_RIGHT.into());
        let exit = SquareWithOrthogonalDir::from_square_and_step(exit_square, STEP_RIGHT.into());
        game.place_double_sided_two_way_portal(entrance, exit);

        game.draw_headless_now();

        game.graphics.screen.print_screen_buffer();

        let glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_UP_RIGHT);

        assert!(glyphs.looks_solid());
    }

    fn assert_screen_is_stable(mut game: &mut Game, n: usize) {
        let consecutive_frames = (0..n)
            .map(|_i| {
                game.draw_headless_now();
                game.graphics.screen.current_screen_state.clone()
            })
            .collect_vec();

        assert_eq!(consecutive_frames.len(), n);

        let mut the_iter = consecutive_frames.iter();
        let first_frame = the_iter.next().unwrap();
        the_iter.for_each(|f| {
            if f != first_frame {
                Screen::print_buffer_of_glyphs(first_frame);
                Screen::print_buffer_of_glyphs(f);
            }
            assert_eq!(f, first_frame)
        });

        assert!(consecutive_frames.iter().all_equal());
    }

    #[test]
    fn test_portal_edges_are_stable_dense_horizontal() {
        let player_square = point2(0, 5);
        let mut game = set_up_nxm_game(10, 30);
        game.place_player(player_square);

        game.place_dense_horizontal_portals(player_square, 3, 6);
        assert_screen_is_stable(&mut game, 5);
    }

    #[test]
    fn test_portal_edges_are_stable_simple_case() {
        let player_square = point2(0, 2);
        let mut game = set_up_nxm_game(5, 5);
        game.place_player(player_square);

        game.place_offset_rightward_double_sided_two_way_portal(player_square, STEP_RIGHT);

        assert_screen_is_stable(&mut game, 5);
    }

    #[test]
    fn test_portal_edges_are_stable_two_deep() {
        let player_square = point2(0, 2);
        let mut game = set_up_nxm_game(5, 10);
        game.place_player(player_square);

        game.place_dense_horizontal_portals(player_square, 1, 2);

        assert_screen_is_stable(&mut game, 10);
    }

    fn place_portal_capping_block_bar(game: &mut Game, square: WorldSquare, length: u32) {
        game.place_offset_rightward_double_sided_two_way_portal(
            square + STEP_LEFT,
            STEP_RIGHT * length as i32,
        );
        (0..length)
            .map(|i| square + STEP_RIGHT * i as i32)
            .for_each(|abs_square| game.place_block(abs_square));
    }

    #[test]
    fn test_portal_drawn_in_correct_order_over_partially_visible_block() {
        let player_square = point2(5, 5);
        let test_square = SCREEN_STEP_DOWN_RIGHT + SCREEN_STEP_RIGHT * 2;

        let mut game = set_up_nxm_game(10, 20);
        game.place_player(player_square);
        place_portal_capping_block_bar(&mut game, player_square + STEP_DOWN_RIGHT + STEP_RIGHT, 5);

        game.draw_headless_now();

        game.graphics.screen.print_screen_buffer();
        let test_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(test_square);

        assert_eq!(test_glyphs.to_clean_string(), "🬹🭑");
        assert_eq!(test_glyphs.map(|g| g.bg_color), [BLOCK_FG; 2]);
    }

    #[ignore = "May or may not want this"]
    #[test]
    fn test_shadow_arc_squashed_by_portal_still_looks_connected() {
        let player_square = point2(5, 5);
        let test_square = SCREEN_STEP_DOWN_RIGHT + SCREEN_STEP_RIGHT * 3;

        let mut game = set_up_nxm_game(10, 10);
        game.place_player(player_square);

        let bar_left_end = player_square + STEP_DOWN_RIGHT + STEP_RIGHT;
        game.place_offset_rightward_double_sided_two_way_portal(
            bar_left_end + STEP_LEFT,
            STEP_RIGHT * 20,
        );
        (0..2)
            .map(|i| bar_left_end + STEP_RIGHT * i)
            .for_each(|abs_square| game.place_block(abs_square));

        game.draw_headless_now();

        game.graphics.screen.print_screen_buffer();
        let test_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(test_square);

        todo!();
        assert_eq!(test_glyphs.to_clean_string(), "🬹🭑");
    }

    #[test]
    fn test_set_floor_color() {
        let mut game = set_up_nxm_game(10, 10);
        game.draw_headless_now();
        let default_floor_color: RGB8 = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_ZERO)
            .get_solid_color()
            .unwrap();
        assert_ne!(default_floor_color, RED);

        game.graphics.set_solid_floor_color(RED);
        game.draw_headless_now();
        let new_floor_color: RGB8 = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_ZERO)
            .get_solid_color()
            .unwrap();
        assert_eq!(new_floor_color, RED);
    }

    #[test]
    fn test_portals_tint_views() {
        let test_square: ScreenBufferStep = SCREEN_STEP_RIGHT * 3;
        let player_square: WorldSquare = point2(3, 3);
        let mut game = set_up_10x10_game();
        game.place_player(player_square);
        game.graphics.set_solid_floor_color(GREY);
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();
        let get_color = |game: &Game| -> RGB8 {
            game.graphics
                .screen
                .get_screen_glyphs_at_visual_offset_from_center(test_square)
                .get_solid_color()
                .unwrap()
        };
        let start_color: RGB8 = get_color(&game);

        assert_eq!(start_color.b, start_color.r);

        game.place_offset_rightward_double_sided_two_way_portal(player_square, STEP_UP * 5);
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();

        let end_color: RGB8 = get_color(&game);

        assert!(end_color.b < end_color.r, "Should tint red");
    }

    #[test]
    fn test_horizontal_wide_portal_has_no_internal_defects() {
        let mut game = set_up_nxm_game(30, 30);
        let player_square: WorldSquare = point2(3, 15);
        game.place_player(player_square);

        let entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            player_square + STEP_RIGHT * 2 + STEP_UP * 2,
            STEP_RIGHT.into(),
        );
        let exit = entrance.stepped_n(5);
        game.place_wide_portal(entrance, exit, 5);

        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();

        let top_left_test_square = SCREEN_STEP_RIGHT * 3;

        (0..4).for_each(|dx| {
            (0..3).for_each(|dy_down| {
                let test_square =
                    top_left_test_square + SCREEN_STEP_RIGHT * dx + SCREEN_STEP_DOWN * dy_down;
                let glyphs = game
                    .graphics
                    .screen
                    .get_screen_glyphs_at_visual_offset_from_center(test_square);
                assert!(glyphs.looks_solid(), "offset: ({},{})", dx, dy_down);
            })
        });
    }

    #[ignore = "TODO"]
    #[test]
    fn test_horizontal_wide_portal_has_smooth_edge() {
        let mut game = set_up_nxm_game(16, 10);
        let player_square: WorldSquare = point2(3, game.grid_extent().height as i32 / 2);
        game.place_player(player_square);

        let entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            player_square + STEP_RIGHT * 0 + STEP_UP * 2,
            STEP_RIGHT.into(),
        );
        let exit = entrance.stepped_n(2);
        game.place_wide_portal(entrance, exit, 5);

        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();
        let test_relative_squares_on_screen_top_to_bottom = vec![
            ScreenBufferStep::new(1, -4),
            ScreenBufferStep::new(1, -3),
            ScreenBufferStep::new(1, 3),
            ScreenBufferStep::new(1, 4),
        ];
        let test_steps_in_world_top_to_bottom = test_relative_squares_on_screen_top_to_bottom
            .iter()
            .map(|&screen_step| game.graphics.screen.screen_step_to_world_step(screen_step))
            .collect_vec();

        let fov = game.player_field_of_view();

        print_fov_as_absolute(&fov, 5);
        dbg!(
            "asdf",
            test_steps_in_world_top_to_bottom
                .iter()
                .map(|&step| fov.visibilities_of_relative_square(step))
                .collect_vec(),
        );

        test_steps_in_world_top_to_bottom
            .iter()
            .map(|&world_step| fov.visibilities_of_relative_square(world_step))
            .for_each(
                |visibilities_of_rel_square: Vec<PositionedSquareVisibilityInFov>| {
                    let vis1 = visibilities_of_rel_square[0].square_visibility_in_absolute_frame();
                    let vis2 = visibilities_of_rel_square[1].square_visibility_in_absolute_frame();
                    assert!(vis1.is_about_complementary_to(vis2));
                    assert!(vis1.is_visually_complementary_to(vis2));
                },
            );

        let correct_strings_top_to_bottom = vec!["🭋█", "🭅█", "🭖█", "🭦█"];

        (0..test_relative_squares_on_screen_top_to_bottom.len()).for_each(|i| {
            assert_eq!(
                game.graphics
                    .screen
                    .get_screen_glyphs_at_visual_offset_from_center(
                        test_relative_squares_on_screen_top_to_bottom[i]
                    )
                    .to_clean_string(),
                correct_strings_top_to_bottom[i]
            )
        });
    }

    #[test]
    fn test_vertical_wide_portals_have_no_internal_defects() {
        let mut game = set_up_nxm_game(30, 30);
        let player_square: WorldSquare = point2(15, 5);
        game.place_player(player_square);

        let entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            player_square + STEP_UP * 2 + STEP_LEFT * 2,
            STEP_UP.into(),
        );
        let exit = entrance.stepped_n(3);
        game.place_wide_portal(entrance, exit, 5);
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();

        let bottom_left_test_square = SCREEN_STEP_UP * 3;

        (0..3).for_each(|dx| {
            (0..4).for_each(|dy| {
                let test_square =
                    bottom_left_test_square + SCREEN_STEP_RIGHT * dx + SCREEN_STEP_UP * dy;
                let glyphs = game
                    .graphics
                    .screen
                    .get_screen_glyphs_at_visual_offset_from_center(test_square);
                assert!(glyphs.looks_solid(), "offset: ({},{})", dx, dy);
            })
        });
    }

    #[ignore = "TODO"]
    #[test]
    fn test_vertical_wide_portals_have_smooth_edges() {
        let mut game = set_up_nxm_game(30, 30);
        let player_square: WorldSquare = point2(15, 5);
        game.place_player(player_square);

        let entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            player_square + STEP_UP * 0 + STEP_LEFT * 2,
            STEP_UP.into(),
        );
        let exit = entrance.stepped_n(3);
        game.place_wide_portal(entrance, exit, 5);
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();

        let test_squares_left_to_right = vec![
            ScreenBufferStep::new(-4, -1),
            ScreenBufferStep::new(-3, -1),
            ScreenBufferStep::new(3, -1),
            ScreenBufferStep::new(4, -1),
        ];
        let correct_strings_left_to_right = vec!["🬎🬎", "🭓█", "█🭞", "🬎🬎"];

        let bottom_left_test_square = SCREEN_STEP_UP * 3;

        (0..test_squares_left_to_right.len()).for_each(|i| {
            assert_eq!(
                game.graphics
                    .screen
                    .get_screen_glyphs_at_visual_offset_from_center(test_squares_left_to_right[i])
                    .to_clean_string(),
                correct_strings_left_to_right[i]
            )
        });
    }

    #[test]
    fn test_rotated_wide_portals_have_no_internal_defects() {
        let mut game = set_up_nxm_game(30, 30);
        let player_square: WorldSquare = point2(5, 5);
        game.place_player(player_square);

        let width = 5;
        let entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
            player_square + STEP_RIGHT * 2 + STEP_UP * 2,
            STEP_RIGHT.into(),
        );
        let exit = SquareWithOrthogonalDir::from_square_and_worldstep(
            entrance.square() + STEP_UP + STEP_RIGHT * 3,
            STEP_UP.into(),
        );
        (0..width).for_each(|i| {
            game.place_double_sided_two_way_portal(
                entrance.strafed_right_n(i),
                exit.strafed_right_n(i),
            );
        });
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();

        let top_left_test_square = SCREEN_STEP_RIGHT * 3;

        (0..4).for_each(|dx| {
            (-2..3).for_each(|dy| {
                let test_square =
                    top_left_test_square + SCREEN_STEP_RIGHT * dx + SCREEN_STEP_UP * dy;
                let glyphs = game
                    .graphics
                    .screen
                    .get_screen_glyphs_at_visual_offset_from_center(test_square);
                assert!(glyphs.looks_solid(), "offset: ({},{})", dx, dy);
            })
        })
    }

    #[test]
    fn test_turning_wide_portal_specific_defect() {
        let mut game = set_up_nxm_game(30, 30);
        let player_square: WorldSquare = point2(5, 15);
        game.place_player(player_square);

        let width = 3;
        (0..width).for_each(|i| {
            let entrance = SquareWithOrthogonalDir::from_square_and_worldstep(
                player_square + STEP_RIGHT * 2 + STEP_UP,
                STEP_RIGHT.into(),
            )
            .strafed_right_n(i);
            let exit = SquareWithOrthogonalDir::from_square_and_worldstep(
                game.player_square() + STEP_UP * 8 + STEP_RIGHT,
                STEP_UP.into(),
            )
            .strafed_right_n(i);
            game.place_double_sided_two_way_portal(entrance, exit);
        });

        game.populate_draw_buffer(LogicalTime::ZERO);

        let rel_square = STEP_RIGHT * 3 + STEP_UP;
        let player_fov = game.player_field_of_view();
        let visibilities_at_rel_square = player_fov.visibilities_of_relative_square(rel_square);
        assert_eq!(visibilities_at_rel_square.len(), 1);
        let maybe_drawable: Option<DrawableEnum> = game
            .graphics
            .maybe_drawable_for_rel_square_of_fov(&player_fov, rel_square);
        let glyphs = maybe_drawable.unwrap().to_glyphs();
        assert!(
            glyphs.looks_solid(),
            "The glyphs: {}, the chars: {}",
            glyphs.to_string(),
            glyphs.to_clean_string()
        );
    }

    #[test]
    fn test_player_rotates_with_portal() {
        let mut game = set_up_10x10_game();
        let player_square = point2(5, 5);
        game.place_player_with_direction(player_square, STEP_RIGHT);
        game.place_single_sided_one_way_portal(
            SquareWithOrthogonalDir::from_square_and_step(player_square, STEP_RIGHT),
            SquareWithOrthogonalDir::from_square_and_step(player_square + STEP_UP_RIGHT, STEP_UP),
        );
        game.draw_headless_now();
        //game.graphics.screen.print_screen_buffer();
        let before_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_ZERO);
        game.try_slide_player(STEP_RIGHT).expect("");
        game.draw_headless_now();
        //game.graphics.screen.print_screen_buffer();
        let after_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_ZERO);

        assert_eq!(
            before_glyphs.to_clean_string(),
            after_glyphs.to_clean_string()
        );
    }

    #[test]
    fn test_move_vertical_looks_correct() {
        let mut game = set_up_10x10_game();
        game.place_player_with_direction(point2(5, 5), STEP_UP);
        game.draw_headless_now();
        let before_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_ZERO);
        game.try_slide_player_relative_to_screen(SCREEN_STEP_UP)
            .expect("");
        let after_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_ZERO);
        assert_eq!(
            before_glyphs.to_clean_string(),
            after_glyphs.to_clean_string()
        );
        assert_eq!(
            before_glyphs.to_clean_string(),
            ArrowDrawable::new(STEP_UP.into(), THICK_ARROWS, PLAYER_COLOR)
                .to_glyphs()
                .to_clean_string()
        );
    }

    #[test]
    fn test_player_seen_through_portal_is_rotated_correctly() {
        let mut game = set_up_10x10_game();
        let player_square = point2(5, 5);
        game.place_player_with_direction(player_square, STEP_RIGHT);
        game.place_single_sided_one_way_portal(
            SquareWithOrthogonalDir::from_square_and_step(player_square, STEP_RIGHT),
            SquareWithOrthogonalDir::from_square_and_step(player_square, STEP_DOWN),
        );
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();
        let player_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_ZERO);
        let seen_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_RIGHT);

        assert_ne!(
            player_glyphs.to_clean_string(),
            seen_glyphs.to_clean_string()
        );
        assert_eq!(seen_glyphs[0].character, '🢁');
    }

    #[test]
    fn test_player_diagonal_step_around_adjacent_portal() {
        for orthodir in ORTHOGONAL_STEPS {
            [-1, 1].into_iter().for_each(|i| {
                let otherdir = rotated_n_quarter_turns_counter_clockwise(orthodir, i);
                let diagdir = orthodir + otherdir;

                let mut game = set_up_nxm_game(10, 25);
                let start_square = point2(5, 5);
                game.place_player(start_square);
                game.place_single_sided_one_way_portal(
                    SquareWithOrthogonalDir::from_square_and_step(game.player_square(), orthodir),
                    SquareWithOrthogonalDir::from_square_and_step(
                        game.player_square() + STEP_RIGHT * 10,
                        STEP_UP,
                    ),
                );
                game.try_slide_player(diagdir).expect("slide");
                assert_eq!(game.player_square(), start_square + diagdir);
            });
        }
    }

    #[test]
    fn test_player_diagonal_step_into_off_adjacent_portal() {
        for orthodir in ORTHOGONAL_STEPS {
            for i in [-1, 1] {
                let strafedir = rotated_n_quarter_turns_counter_clockwise(orthodir, i);
                let diagdir = orthodir + strafedir;

                let mut game = set_up_nxm_game(10, 25);
                let start_square = point2(5, 5);
                game.place_player(start_square);
                let far_square = game.player_square() + STEP_RIGHT * 10;
                game.place_single_sided_one_way_portal(
                    SquareWithOrthogonalDir::from_square_and_step(
                        game.player_square() + strafedir,
                        orthodir,
                    ),
                    SquareWithOrthogonalDir::from_square_and_step(far_square, STEP_UP),
                );
                game.try_slide_player(diagdir).expect("slide");
                assert_eq!(game.player_square(), far_square);
            }
        }
    }

    #[test]
    fn test_player_diagonal_step_into_matching_convex_corner_portal() {
        for left_orthodir in ORTHOGONAL_STEPS {
            let right_orthodir = rotated_n_quarter_turns_counter_clockwise(left_orthodir, -1);
            let diagonaldir = left_orthodir + right_orthodir;
            let mut game = set_up_10x10_game();
            let start_square = point2(5, 5);
            game.place_player(start_square);

            let left_entrance = SquareWithOrthogonalDir::from_square_and_step(
                start_square + left_orthodir,
                right_orthodir,
            );
            let exit_offset = 3;
            let left_exit = left_entrance.stepped().strafed_left_n(exit_offset);
            let right_entrance = SquareWithOrthogonalDir::from_square_and_step(
                start_square + right_orthodir,
                left_orthodir,
            );
            let right_exit = right_entrance.stepped().stepped_n(exit_offset);

            game.place_single_sided_one_way_portal(left_entrance, left_exit);
            game.place_single_sided_one_way_portal(right_entrance, right_exit);

            game.try_slide_player(diagonaldir).expect("should slide");
            assert_eq!(game.player_square(), left_exit.square());
        }
    }

    #[test]
    fn test_player_diagonal_step_into_mismatched_convex_corner_portal() {
        for left_orthodir in ORTHOGONAL_STEPS {
            let right_orthodir = rotated_n_quarter_turns_counter_clockwise(left_orthodir, -1);
            let diagonaldir = left_orthodir + right_orthodir;
            let mut game = set_up_10x10_game();
            let start_square = point2(5, 5);
            game.place_player(start_square);

            let left_entrance = SquareWithOrthogonalDir::from_square_and_step(
                start_square + left_orthodir,
                right_orthodir,
            );
            let exit_offset = 3;
            let left_exit = left_entrance.stepped().strafed_left_n(exit_offset);
            let right_entrance = SquareWithOrthogonalDir::from_square_and_step(
                start_square + right_orthodir,
                left_orthodir,
            );
            let right_exit = right_entrance.stepped().strafed_right_n(exit_offset);

            game.place_single_sided_one_way_portal(left_entrance, left_exit);
            game.place_single_sided_one_way_portal(right_entrance, right_exit);

            game.try_slide_player(diagonaldir)
                .expect_err("should not slide");
            assert_eq!(game.player_square(), start_square);
        }
    }

    #[test]
    fn test_player_diagonal_step_into_matching_concave_corner_portal() {
        for left_orthodir in ORTHOGONAL_STEPS {
            let right_orthodir = rotated_n_quarter_turns_counter_clockwise(left_orthodir, -1);
            let diagonaldir = left_orthodir + right_orthodir;
            let mut game = set_up_10x10_game();
            let start_square = point2(5, 5);
            game.place_player(start_square);

            let left_entrance =
                SquareWithOrthogonalDir::from_square_and_step(start_square, left_orthodir);
            let exit_offset = 3;
            let left_exit = left_entrance.stepped().strafed_right_n(exit_offset);
            let right_entrance =
                SquareWithOrthogonalDir::from_square_and_step(start_square, right_orthodir);
            let right_exit = right_entrance.stepped().stepped_n(exit_offset);

            game.place_single_sided_one_way_portal(left_entrance, left_exit);
            game.place_single_sided_one_way_portal(right_entrance, right_exit);

            game.try_slide_player(diagonaldir).expect("should slide");
            assert_eq!(game.player_square(), left_exit.strafed_right().square());
        }
    }

    #[test]
    fn test_player_diagonal_step_into_mismatched_concave_corner_portal() {
        for left_orthodir in ORTHOGONAL_STEPS {
            let right_orthodir = rotated_n_quarter_turns_counter_clockwise(left_orthodir, -1);
            let diagonaldir = left_orthodir + right_orthodir;
            let mut game = set_up_10x10_game();
            let start_square = point2(5, 5);
            game.place_player(start_square);

            let left_entrance =
                SquareWithOrthogonalDir::from_square_and_step(start_square, left_orthodir);
            let exit_offset = 3;
            let left_exit = left_entrance.stepped().stepped_n(exit_offset);
            let right_entrance =
                SquareWithOrthogonalDir::from_square_and_step(start_square, right_orthodir);
            let right_exit = right_entrance.stepped().stepped_n(exit_offset);

            game.place_single_sided_one_way_portal(left_entrance, left_exit);
            game.place_single_sided_one_way_portal(right_entrance, right_exit);

            game.try_slide_player(diagonaldir)
                .expect_err("should not slide");
            assert_eq!(game.player_square(), start_square);
        }
    }

    #[test]
    fn test_push_widget() {
        let mut game = set_up_10x10_game();
        let start_square = point2(5, 5);
        game.place_player(start_square);
        let widget_val = 4;
        game.place_widget(Widget::new(widget_val), start_square + STEP_RIGHT);
        game.try_slide_player(STEP_RIGHT).expect("should slide");
        assert_eq!(game.player_square(), start_square + STEP_RIGHT);
        let correct_widget_end_square = start_square + STEP_RIGHT * 2;
        assert!(game.widgets.contains_key(&correct_widget_end_square));
        assert_eq!(
            game.widgets.get(&correct_widget_end_square).unwrap().val(),
            widget_val
        );
    }

    #[test]
    fn default_cubes_map_widget_can_be_pushed() {
        // On the raised cubes map a cube-top column is solid at z=0 but is not
        // a wall for the player standing on it, so the widget on the next
        // square must be classified as a Widget (pushable), not a Block.
        let mut game = Game::new(400, 120, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, None);
        game.move_player_to(point2(18, 17));
        game.try_slide_player(STEP_LEFT)
            .expect("widget on a cube top should push");
        assert_eq!(game.player_square(), point2(17, 17));
        assert!(
            game.widgets.contains_key(&point2(16, 17)),
            "widget pushed one square west"
        );
    }

    #[test]
    fn default_cubes_map_player_can_blink_on_a_cube_top() {
        let mut game = Game::new(400, 120, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, None);
        game.player_blink(STEP_LEFT);
        assert_eq!(
            game.player_square(),
            point2(14, 19),
            "blink should travel the full range across the cube top"
        );
    }

    #[test]
    fn default_cubes_map_belt_carries_a_widget_through_a_portal() {
        // The east run (x20..27, right) ends at the P1 entrance (27,18), whose
        // exit is (33,30) facing up onto the continuation run. A rider advances
        // one square per movement period, so at tick 8 it should have crossed.
        let mut game = Game::new(400, 120, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, None);
        assert!(game.widgets.contains_key(&point2(20, 18)), "rider starts here");

        let tick = || CONVEYOR_BELT_MOVEMENT_PERIOD.mul_f32(1.1);
        for _ in 0..7 {
            game.tick_realtime_effects(tick());
        }

        assert!(
            game.widgets.contains_key(&point2(27, 18)),
            "rider reaches the portal entrance after 7 ticks"
        );

        game.tick_realtime_effects(tick());
        assert!(
            game.widgets.contains_key(&point2(33, 30)),
            "8th tick sends the rider through the portal onto the exit square"
        );

        game.tick_realtime_effects(tick());
        assert!(
            game.widgets.contains_key(&point2(33, 31)),
            "the exit-side belt keeps carrying it up"
        );
    }

    #[test]
    fn test_draw_widget() {
        let mut game = set_up_10x10_game();
        let start_square = point2(5, 5);
        game.place_player(start_square);
        let widget_val = 4;
        game.place_widget(Widget::new(widget_val), start_square + STEP_RIGHT);
        game.draw_headless_now();
        let widget_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_RIGHT);
        assert_eq!(widget_glyphs.to_clean_string(), "❹ ")
    }

    #[test]
    fn test_widget_glyphs_are_filled_text_presentation_circles() {
        // The negative/filled circled digits, across both Unicode families
        // (1-10 Dingbats, 11-20 Enclosed Alphanumerics) plus zero.
        let boundaries = [
            (0, '⓿'),
            (1, '❶'),
            (10, '❿'),
            (11, '⓫'),
            (20, '⓴'),
        ];
        for (val, expected) in boundaries {
            let widget = Widget::new(val);
            assert_eq!(widget.character(), expected, "widget {val}");
            assert!(
                !char_is_emoji_presentation(widget.character()),
                "widget {val} glyph must be text presentation"
            );
        }
    }

    #[test]
    fn test_draw_floor_arrows() {
        let mut game = set_up_10x10_game();
        let start_square = point2(5, 5);
        game.place_player(start_square);
        let pushable_square = start_square + STEP_RIGHT;
        game.place_floor_push_arrow(pushable_square, STEP_UP);
        game.draw_headless_now();
        let glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_RIGHT);
        //⯬ ⯭ ⯮ ⯯
        assert_eq!(glyphs.to_clean_string(), "⯭ ")
    }

    #[test]
    fn test_floor_arrows_push_widget() {
        let mut game = set_up_10x10_game();
        let start_square = point2(5, 5);
        //game.place_player(start_square);
        let widget_square = start_square + STEP_RIGHT;
        game.place_widget(Widget::new(4), widget_square);
        game.place_floor_push_arrow(widget_square, STEP_UP);

        assert!(game.widgets.contains_key(&widget_square));
        game.tick_game_logic();
        assert!(game.widgets.contains_key(&(widget_square + STEP_UP)));
    }

    #[test]
    fn test_numbered_boxes_map_is_20x20_with_numbered_widgets() {
        let mut game = set_up_10x10_game();
        game.set_up_numbered_boxes_map();

        assert_eq!(game.grid_extent().width, 20);
        assert_eq!(game.grid_extent().height, 20);
        assert_eq!(game.player_square(), point2(10, 10));
        assert_eq!(game.widgets.len(), 10);
        let mut values: Vec<u32> = game.widgets.values().map(|widget| widget.val()).collect();
        values.sort_unstable();
        assert_eq!(values, (1..=10).collect::<Vec<u32>>());
        // The hand-authored chain of three is on the board.
        for y in 5..=7 {
            assert!(game.widgets.contains_key(&point2(4, y)));
        }
    }

    #[test]
    fn test_push_chain_of_three_widgets() {
        let mut game = set_up_10x10_game();
        let start = point2(2, 5);
        game.place_player(start);
        for i in 0..3 {
            game.place_widget(Widget::new(i + 1), start + STEP_RIGHT * (i as i32 + 1));
        }

        game.try_slide_player(STEP_RIGHT).expect("should push the chain");

        assert_eq!(game.player_square(), start + STEP_RIGHT);
        assert!(!game.widgets.contains_key(&(start + STEP_RIGHT)));
        for i in 2..=4 {
            assert!(game.widgets.contains_key(&(start + STEP_RIGHT * i)));
        }
    }

    #[test]
    fn test_four_widgets_in_a_row_block_the_step() {
        let mut game = set_up_10x10_game();
        let start = point2(2, 5);
        game.place_player(start);
        for i in 0..4 {
            game.place_widget(Widget::new(i + 1), start + STEP_RIGHT * (i as i32 + 1));
        }

        assert!(game.try_slide_player(STEP_RIGHT).is_err());

        // Refused pushes must not move anything.
        assert_eq!(game.player_square(), start);
        for i in 1..=4 {
            assert!(game.widgets.contains_key(&(start + STEP_RIGHT * i)));
        }
    }

    #[test]
    fn test_widget_pushed_off_the_edge_falls_with_animation() {
        let mut game = set_up_10x10_game();
        let start = point2(8, 5);
        game.place_player(start);
        game.place_widget(Widget::new(1), start + STEP_RIGHT);
        let animations_before = game.graphics.num_active_animations();

        game.try_slide_player(STEP_RIGHT)
            .expect("should push the box off the edge");

        assert_eq!(game.player_square(), start + STEP_RIGHT);
        assert!(game.widgets.is_empty());
        assert_eq!(
            game.graphics.num_active_animations(),
            animations_before + 1
        );
    }

    #[test]
    fn test_falling_box_renders_on_the_off_board_square() {
        let mut game = set_up_10x10_game();
        let start = point2(8, 5);
        game.place_player(start);
        game.place_widget(Widget::new(1), start + STEP_RIGHT);
        game.try_slide_player(STEP_RIGHT).expect("push off edge");

        game.draw_headless_now();

        // The player is now on the edge square; the animation is one square
        // further out, over the void.
        let glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_RIGHT);
        assert_eq!(glyphs[0].character, FALLING_BOX_GLYPHS[0]);

        // Past its 600 ms the fall is finished and no circle remains.
        game.draw_headless_at_duration_from_start(std::time::Duration::from_millis(700));
        let glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_RIGHT);
        assert!(!FALLING_BOX_GLYPHS.contains(&glyphs[0].character));
    }

    #[test]
    fn test_tail_of_a_chain_pushed_off_the_edge_falls() {
        let mut game = set_up_10x10_game();
        let start = point2(6, 5);
        game.place_player(start);
        for i in 0..3 {
            game.place_widget(Widget::new(i + 1), start + STEP_RIGHT * (i as i32 + 1));
        }
        let animations_before = game.graphics.num_active_animations();

        game.try_slide_player(STEP_RIGHT)
            .expect("should push the chain, dropping its tail");

        assert_eq!(game.player_square(), start + STEP_RIGHT);
        assert!(!game.widgets.contains_key(&(start + STEP_RIGHT)));
        assert!(game.widgets.contains_key(&(start + STEP_RIGHT * 2)));
        assert!(game.widgets.contains_key(&(start + STEP_RIGHT * 3)));
        assert_eq!(
            game.graphics.num_active_animations(),
            animations_before + 1
        );
    }

    #[test]
    fn test_widget_visible_next_to_turning_portal() {
        let mut game = set_up_10x10_game();
        let start_square = point2(2, 2);
        game.place_player(start_square);
        let widget_square = start_square + STEP_RIGHT * 2 + STEP_UP;
        game.place_widget(Widget::new(4), widget_square);
        for i in 0..2 {
            game.place_single_sided_one_way_portal(
                SquareWithOrthogonalDir::from_square_and_worldstep(
                    widget_square + STEP_DOWN * i,
                    STEP_RIGHT,
                ),
                SquareWithOrthogonalDir::from_square_and_worldstep(
                    widget_square + STEP_RIGHT * (3 + i) + STEP_UP * 3,
                    STEP_UP,
                ),
            );
        }
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();
        let fov = game.player_field_of_view();

        let glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_UP + SCREEN_STEP_RIGHT * 2);
        assert_false!(glyphs.looks_solid());
    }

    #[test]
    fn test_floating_hunter_drone_place_and_draw() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(4, 5));
        game.place_floating_hunter_drone(
            WorldPoint::new(5.0, 5.0),
            STEP_RIGHT.to_f32(),
            Angle::degrees(0.0),
        );
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();

        let drone_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_RIGHT);
        let sight_line_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_RIGHT * 3);

        assert_eq!(drone_glyphs.get_solid_color().unwrap(), HUNTER_DRONE_COLOR);
        assert!(char_is_braille(sight_line_glyphs[0].character));
        assert!(char_is_braille(sight_line_glyphs[1].character));
        assert_eq!(sight_line_glyphs[0].fg_color, SIGHT_LINE_SEEKING_COLOR);
    }

    #[test]
    fn test_floating_hunter_drone_rotate_over_time() {
        let mut game = set_up_10x10_game();
        game.place_floating_hunter_drone(
            WorldPoint::new(5.0, 5.0),
            STEP_RIGHT.to_f32(),
            Angle::degrees(0.0),
        );

        let start_angle = game.floating_hunter_drones[0].sight_direction;

        game.tick_realtime_effects(Duration::from_secs_f32(0.5));

        let end_angle = game.floating_hunter_drones[0].sight_direction;

        assert_ne!(start_angle, end_angle);
    }

    #[test]
    fn test_floating_hunter_drone_move_over_time() {
        let mut game = set_up_10x10_game();
        game.place_floating_hunter_drone(
            WorldPoint::new(5.0, 5.0),
            STEP_RIGHT.to_f32(),
            Angle::degrees(0.0),
        );

        let start_pos = game.floating_hunter_drones[0].position;

        game.tick_realtime_effects(Duration::from_secs_f32(0.5));

        let end_pos = game.floating_hunter_drones[0].position;

        assert_ne!(start_pos, end_pos);
    }

    #[test]
    fn test_floating_hunter_drone_bounce_off_board_edge() {
        let mut game = set_up_10x10_game();
        game.place_floating_hunter_drone(
            WorldPoint::new(9.0, 5.0),
            STEP_RIGHT.to_f32(),
            Angle::degrees(0.0),
        );

        let start_vel = game.floating_hunter_drones[0].velocity;

        assert!(start_vel.x > 0.0);
        game.tick_realtime_effects(Duration::from_secs_f32(5.0));

        let end_vel = game.floating_hunter_drones[0].velocity;

        assert!(end_vel.x < 0.0);
    }

    #[test]
    fn test_reflect_off_board_edges() {
        let game = set_up_nxm_game(10, 20);

        assert_eq!(
            game.reflect_off_board_edges(point2(0.0, 0.0), STEP_RIGHT.to_f32()),
            STEP_RIGHT.to_f32(),
            "at origin"
        );
        assert_eq!(
            game.reflect_off_board_edges(point2(-0.6, 0.0), STEP_LEFT.to_f32()),
            STEP_RIGHT.to_f32(),
            "left edge"
        );
        assert_eq!(
            game.reflect_off_board_edges(point2(5.0, 9.9), STEP_UP_LEFT.to_f32()),
            STEP_DOWN_LEFT.to_f32(),
            "top edge"
        );
        assert_eq!(
            game.reflect_off_board_edges(point2(5.0, -9.9), STEP_DOWN_LEFT.to_f32()),
            STEP_UP_LEFT.to_f32(),
            "bottom edge"
        );
        assert_eq!(
            game.reflect_off_board_edges(point2(5.0, -9.9), STEP_UP_LEFT.to_f32()),
            STEP_UP_LEFT.to_f32(),
            "bottom edge, after reflection"
        );
        assert_eq!(
            game.reflect_off_board_edges(point2(20.0, 5.0), STEP_RIGHT.to_f32()),
            STEP_LEFT.to_f32(),
            "right edge"
        );
        assert_eq!(
            game.reflect_off_board_edges(point2(20.0, 5.0), STEP_RIGHT.to_f32() * 5.0),
            STEP_LEFT.to_f32() * 5.0,
            "right edge, but faster"
        );
        assert_eq!(
            game.reflect_off_board_edges(point2(19.6, 9.7), STEP_UP_RIGHT.to_f32()),
            STEP_DOWN_LEFT.to_f32(),
            "two edges at once"
        );
    }

    #[test]
    fn test_hunter_drone_rotates_with_screen_rotation() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(5, 5));
        game.place_floating_hunter_drone(
            WorldPoint::new(6.5, 5.0),
            STEP_RIGHT.to_f32(),
            Angle::degrees(0.0),
        );
        game.graphics
            .screen
            .set_rotation(QuarterTurnsAnticlockwise::new(1));
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();
        let upper_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_DOWN);
        let middle_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_DOWN * 2);
        let lower_glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_DOWN * 3);
        assert_eq!(upper_glyphs.to_clean_string(), "▄▄");
        assert_eq!(middle_glyphs.to_clean_string(), "▀▀");
        assert_eq!(lower_glyphs.chars(), [named_chars::SPACE, '⡇']); // Might need to flip horizontally at some point
    }
    #[test]
    fn test_conveyor_belt_place_and_draw() {
        let mut game = set_up_10x10_game();
        let player_square = point2(4, 5);
        game.place_player(player_square);
        let belt_square = player_square + STEP_DOWN;
        assert!(square_is_even(belt_square));
        game.place_conveyor_belt(belt_square, STEP_RIGHT);
        let advance_and_get_glyphs = |game: &mut Game, duration: Duration| {
            game.tick_realtime_effects(duration);
            game.draw_headless_now();

            game.graphics
                .screen
                .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_DOWN)
        };

        let glyphs1 = advance_and_get_glyphs(&mut game, Duration::from_secs_f32(0.0));

        assert!(glyphs1.get_solid_color().is_some());

        let glyphs2 = advance_and_get_glyphs(&mut game, CONVEYOR_BELT_VISUAL_PERIOD.div_f32(8.0));

        assert_ne!(glyphs1, glyphs2);
        assert_eq!(glyphs2.chars(), [RIGHT_HALF_BLOCK, FULL_BLOCK]);

        let glyphs2_5 = advance_and_get_glyphs(&mut game, CONVEYOR_BELT_VISUAL_PERIOD.div_f32(2.0));

        assert_eq!(glyphs2_5.chars(), [LEFT_HALF_BLOCK, named_chars::SPACE]);

        let glyphs3 = advance_and_get_glyphs(&mut game, CONVEYOR_BELT_VISUAL_PERIOD.div_f32(2.0));

        assert_eq!(glyphs2, glyphs3);
    }

    #[test]
    fn test_conveyor_belt_push_player() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_player(square);
        let dir = STEP_RIGHT;
        game.place_conveyor_belt(square, dir.into());

        assert_eq!(game.player_square(), square);
        game.tick_realtime_effects(CONVEYOR_BELT_MOVEMENT_PERIOD.mul_f32(1.1));
        assert_eq!(game.player_square(), square + dir);
    }
    #[test]
    fn test_conveyor_belt_push_widget() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_widget(Widget::new(5), square);
        let dir = STEP_RIGHT;
        game.place_conveyor_belt(square, dir.into());

        assert!(game.widgets.contains_key(&square));
        game.tick_realtime_effects(CONVEYOR_BELT_MOVEMENT_PERIOD.mul_f32(1.1));
        assert!(game.widgets.contains_key(&(square + dir)));
    }
    #[test]
    fn faster_conveyor_belt_steps_grid_entities_on_its_own_period() {
        // Issue 0016: a belt four times the default speed has a quarter of the
        // period, so it steps an entity long before a default belt would.
        let dt = Duration::from_secs_f32(0.6);
        let square = point2(5, 5);

        let mut fast = set_up_10x10_game();
        fast.place_player(square);
        fast.place_conveyor_belt_with_speed(square, STEP_RIGHT, 4.0);
        fast.tick_realtime_effects(dt);
        assert_eq!(
            fast.player_square(),
            square + STEP_RIGHT,
            "the fast belt crossed its 0.5s period"
        );

        let mut slow = set_up_10x10_game();
        slow.place_player(square);
        slow.place_conveyor_belt(square, STEP_RIGHT);
        slow.tick_realtime_effects(dt);
        assert_eq!(
            slow.player_square(),
            square,
            "the default belt's 2s period has not elapsed"
        );
    }

    #[test]
    fn faster_conveyor_belt_pushes_floating_entities_farther() {
        // Issue 0016: floating entities move continuously, each at its belt's
        // speed.
        let mut game = set_up_nxn_game(14);
        let slow = point2(3, 3);
        let fast = point2(3, 9);
        game.place_floating_hunter_drone(slow.to_f32(), STEP_ZERO.to_f32(), Angle::degrees(0.0));
        game.place_floating_hunter_drone(fast.to_f32(), STEP_ZERO.to_f32(), Angle::degrees(0.0));
        game.place_conveyor_belt_with_speed(slow, STEP_RIGHT, 1.0);
        game.place_conveyor_belt_with_speed(fast, STEP_RIGHT, 4.0);

        game.tick_realtime_effects(Duration::from_secs_f32(0.5));

        let x_of = |y: f32| {
            game.floating_hunter_drones
                .iter()
                .find(|drone| (drone.position.y - y).abs() < 0.5)
                .unwrap()
                .position
                .x
        };
        let slow_moved = x_of(slow.y as f32) - slow.x as f32;
        let fast_moved = x_of(fast.y as f32) - fast.x as f32;
        assert!(
            fast_moved > slow_moved + 0.1,
            "fast belt moved {fast_moved}, slow belt moved {slow_moved}"
        );
    }

    #[test]
    fn conveyor_belt_visual_phase_follows_its_own_period() {
        // Issue 0016: a faster belt visibly animates faster.
        let mut game = set_up_nxn_game(14);
        let slow = point2(4, 4);
        let fast = point2(6, 4);
        game.place_conveyor_belt_with_speed(slow, STEP_RIGHT, 1.0);
        game.place_conveyor_belt_with_speed(fast, STEP_RIGHT, 3.0);
        game.tick_realtime_effects(Duration::from_secs_f32(1.0));
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let glyph_at = |square| {
            screen.get_glyphs_at_screen_square(screen.world_square_to_screen_buffer_square(square))
        };
        // Same direction and parity, different phase => different glyphs.
        assert_ne!(
            glyph_at(slow)[0].character,
            glyph_at(fast)[0].character,
            "belts at different speeds should show different phases"
        );
    }

    #[test]
    fn test_conveyor_belt_push_hunter_drone() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_floating_hunter_drone(square.to_f32(), STEP_ZERO.to_f32(), Angle::degrees(0.0));

        let dir = STEP_RIGHT;
        game.place_conveyor_belt(square, dir.into());

        let pos = game.floating_hunter_drones.iter().next().unwrap().position;
        assert!((pos - square.to_f32()).length() < 0.001);

        let dt = CONVEYOR_BELT_MOVEMENT_PERIOD.mul_f32(0.4635);
        game.tick_realtime_effects(dt);

        let new_pos = game.floating_hunter_drones.iter().next().unwrap().position;
        let new_correct_pos =
            square.to_f32() + STEP_RIGHT.to_f32() * dt.as_secs_f32() * Game::conveyor_belt_speed();

        assert!((new_pos - new_correct_pos).length() < 0.001);
    }
    #[test]
    fn test_conveyor_belt_pushes_death_cube() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_linear_death_cube(square.to_f32(), vec2(0.0, 0.0));
        let dir = STEP_RIGHT;
        game.place_conveyor_belt(square, dir.into());

        let pos = game.death_cubes.get(0).unwrap().position;
        assert!((pos - square.to_f32()).length() < 0.001);

        let dt = CONVEYOR_BELT_MOVEMENT_PERIOD.mul_f32(0.4635);
        game.tick_realtime_effects(dt);

        let new_pos = game.death_cubes.get(0).unwrap().position;
        let new_correct_pos =
            square.to_f32() + STEP_RIGHT.to_f32() * dt.as_secs_f32() * Game::conveyor_belt_speed();

        assert!((new_pos - new_correct_pos).length() < 0.001);
    }
    #[test]
    fn test_floor_arrows_push_hunter_drone() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        let start_pos = square.to_f32() + vec2(0.123, 0.342);
        game.place_floating_hunter_drone(
            start_pos.to_f32(),
            STEP_ZERO.to_f32(),
            Angle::degrees(0.0),
        );
        let dir = STEP_RIGHT;
        game.place_floor_push_arrow(square, dir.into());

        let pos = game.floating_hunter_drones.iter().next().unwrap().position;
        assert!((pos - start_pos).length() < 0.001);

        game.tick_game_logic();

        let new_pos = game.floating_hunter_drones.iter().next().unwrap().position;
        let new_correct_pos = start_pos + dir.to_f32();

        assert!((new_pos - new_correct_pos).length() < 0.001);
    }
    #[test]
    fn test_floor_arrows_push_player() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_player(square);
        game.place_floor_push_arrow(square, STEP_RIGHT.into());

        assert_eq!(game.player_square(), square);
        game.tick_game_logic();
        assert_eq!(game.player_square(), square + STEP_RIGHT);
    }
    #[test]
    fn test_floor_arrow_does_not_push_too_far() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_widget(Widget::new(5), square);
        game.place_floor_push_arrow(square, STEP_RIGHT.into());
        game.tick_game_logic();
        assert_eq!(*game.widgets.keys().next().unwrap(), square + STEP_RIGHT);
        game.tick_game_logic();
        assert_eq!(*game.widgets.keys().next().unwrap(), square + STEP_RIGHT);
    }
    #[ignore = "TODO"]
    #[test]
    fn test_player_tries_to_walk_against_push_arrows() {
        let mut game = set_up_10x10_game();
        let square = point2(8, 5);
        game.place_player(square);
        for i in 0..5 {
            game.place_floor_push_arrow(square + STEP_LEFT * (i + 1), STEP_RIGHT.into());
        }
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();
        for i in 0..30 {
            game.try_slide_player(STEP_LEFT).ok();
            game.tick_game_logic();
        }
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();
        assert_eq!(game.player_square(), square);
    }
    #[test]
    fn test_hunter_drone_turns_towards_player_upon_detection() {
        let mut game = set_up_10x10_game();
        let square = point2(5, 5);
        game.place_player(square);

        let start_vel = STEP_RIGHT.to_f32();
        game.place_floating_hunter_drone(
            (square + STEP_DOWN * 3).to_f32(),
            start_vel,
            Angle::degrees(90.0),
        );

        game.tick_realtime_effects(Duration::from_secs_f32(0.001));

        let drone: &mut FloatingHunterDrone = game.floating_hunter_drones.get_mut(0).unwrap();

        let end_vel = drone.velocity;

        assert_about_eq!(start_vel.x, end_vel.y);
        assert_about_eq!(start_vel.length(), end_vel.length());
    }
    #[test]
    fn test_raycast_hit_nothing() {
        let game = set_up_10x10_game();
        let result = game.raycast(point2(5.0, 5.0), Angle::degrees(0.0), 3.0);
        assert!(result.grid_entities.is_empty());
    }
    #[test]
    fn test_raycast_hit_block() {
        let mut game = set_up_10x10_game();
        let block_square = point2(9, 5);
        game.place_block(block_square);
        let result = game.raycast(
            (block_square + STEP_LEFT * 4).to_f32(),
            Angle::degrees(0.0),
            5.0,
        );
        assert_eq!(result.grid_entities[0], (STEP_RIGHT * 4, GridEntity::Block));
    }
    #[test]
    fn test_raycast_not_enough_range_to_hit_block() {
        let mut game = set_up_10x10_game();
        let block_square = point2(9, 5);
        game.place_block(block_square);
        let result = game.raycast(
            (block_square + STEP_LEFT * 4).to_f32(),
            Angle::degrees(0.0),
            3.0,
        );
        assert!(result.grid_entities.is_empty());
    }
    #[test]
    fn test_raycast_barely_hit_block() {
        let mut game = set_up_10x10_game();
        let block_square = point2(9, 5);
        game.place_block(block_square);
        let result = game.raycast(
            block_square.to_f32() - vec2(3.51, 0.0),
            Angle::degrees(0.0),
            3.02,
        );
        assert_eq!(result.grid_entities[0], (STEP_RIGHT * 4, GridEntity::Block));
    }
    #[test]
    fn test_raycast_barely_out_of_range() {
        let mut game = set_up_10x10_game();
        let block_square = point2(9, 5);
        game.place_block(block_square);
        let result = game.raycast(
            block_square.to_f32() - vec2(3.51, 0.0),
            Angle::degrees(0.0),
            3.0,
        );
        assert!(result.grid_entities.is_empty());
    }
    #[test]
    fn test_raycast_goes_through_portal() {
        let mut game = set_up_10x10_game();
        let block_square = point2(9, 5);
        game.place_block(block_square);

        let dist_from_exit = 1;
        let portal_entrance_square = block_square + STEP_UP_LEFT * 2;
        let portal_exit_square = block_square + STEP_LEFT * dist_from_exit;

        game.place_single_sided_one_way_portal(
            SquareWithOrthogonalDir::from_square_and_step(portal_entrance_square, STEP_RIGHT),
            SquareWithOrthogonalDir::from_square_and_step(portal_exit_square, STEP_RIGHT),
        );

        let dist_from_entrance = 3;
        let result = game.raycast(
            (portal_entrance_square + STEP_LEFT * dist_from_entrance).to_f32(),
            Angle::degrees(0.0),
            5.0,
        );
        let dist_from_portal_step = 1;
        assert_eq!(
            result.grid_entities[0],
            (
                STEP_RIGHT * (dist_from_exit + dist_from_entrance + dist_from_portal_step),
                GridEntity::Block
            )
        );
    }
    #[test]
    fn test_raycast_goes_through_turned_portal() {
        let mut game = set_up_10x10_game();
        let block_square = point2(5, 5);
        game.place_block(block_square);

        let portal_entrance_square = block_square + STEP_LEFT * 4;
        let portal_exit_square = block_square;

        game.place_single_sided_one_way_portal(
            SquareWithOrthogonalDir::from_square_and_step(portal_entrance_square, STEP_UP),
            SquareWithOrthogonalDir::from_square_and_step(portal_exit_square, STEP_RIGHT),
        );

        let result = game.raycast(portal_entrance_square.to_f32(), Angle::degrees(90.0), 5.0);
        assert_eq!(result.grid_entities[0], (STEP_UP, GridEntity::Block));
    }
    #[test]
    fn test_hunter_drone_raycasts_visually_go_through_portal() {
        let mut game = set_up_10x10_game();
        let drone_square = point2(2, 2);
        game.place_floating_hunter_drone(
            drone_square.to_f32(),
            STEP_ZERO.to_f32(),
            Angle::degrees(90.0),
        );
        let test_square = drone_square + STEP_RIGHT * 5;
        game.place_single_sided_one_way_portal(
            (drone_square, STEP_UP).into(),
            (test_square, STEP_DOWN).into(),
        );
        game.place_player(drone_square + STEP_DOWN);
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();
        let drawable = game
            .graphics
            .get_drawable_for_square_from_draw_buffer(test_square);

        assert!(matches!(drawable, Some(DrawableEnum::Braille(_))));

        let chars = drawable.unwrap().to_glyphs().chars();
        assert!(char_is_braille(chars[0]) || char_is_braille(chars[1]));
    }
    #[test]
    fn test_hunter_drone_moves_through_portal() {
        let mut game = set_up_10x10_game();
        let drone_square = point2(2, 2);
        game.place_floating_hunter_drone(
            drone_square.to_f32() + vec2(0.0, 0.49),
            STEP_UP.to_f32(),
            Angle::degrees(90.0),
        );
        let test_square = drone_square + STEP_RIGHT * 5;
        game.place_single_sided_one_way_portal(
            (drone_square, STEP_UP).into(),
            (test_square, STEP_DOWN).into(),
        );
        game.tick_realtime_effects(Duration::from_secs_f32(0.5));
        let drone = game.floating_hunter_drones[0];
        assert!(drone.position.x > drone_square.x as f32 + 2.0);
    }

    #[test]
    fn test_death_cube_travels_through_portal_and_kills_along_bent_path() {
        let mut game = set_up_10x10_game();
        let entrance_square = point2(2, 2);
        let exit_square = point2(7, 2);
        game.place_single_sided_one_way_portal(
            (entrance_square, STEP_UP).into(),
            (exit_square, STEP_DOWN).into(),
        );
        // On the post-portal path — must be captured.
        let piece_beyond_exit = exit_square + STEP_DOWN;
        game.place_piece(Piece::new(Rook, game.default_enemy_faction), piece_beyond_exit);
        // On the naive straight path — must NOT be captured.
        let piece_on_naive_path = entrance_square + STEP_UP * 2;
        game.place_piece(Piece::new(Rook, game.default_enemy_faction), piece_on_naive_path);

        game.place_linear_death_cube(
            entrance_square.to_f32() + vec2(0.0, 0.49),
            STEP_UP.to_f32() * 4.0,
        );
        game.tick_death_cubes(Duration::from_secs_f32(0.5));

        assert!(!game.pieces.contains_key(&piece_beyond_exit));
        assert!(game.pieces.contains_key(&piece_on_naive_path));
        let cube = game.death_cubes[0];
        assert!((cube.position - point2(7.0, 0.51)).length() < 0.001);
        assert_eq!(cube.velocity, STEP_DOWN.to_f32() * 4.0);
    }

    #[test]
    fn test_hunter_drone_velocity_rotates_through_turning_portal() {
        let mut game = set_up_10x10_game();
        let entrance_square = point2(2, 2);
        let exit_square = point2(7, 2);
        game.place_floating_hunter_drone(
            entrance_square.to_f32() + vec2(0.0, 0.49),
            STEP_UP.to_f32(),
            Angle::degrees(90.0),
        );
        game.place_single_sided_one_way_portal(
            (entrance_square, STEP_UP).into(),
            (exit_square, STEP_RIGHT).into(),
        );
        game.tick_realtime_effects(Duration::from_secs_f32(0.5));
        let drone = game.floating_hunter_drones[0];
        assert_eq!(drone.velocity, STEP_RIGHT.to_f32());
        assert!((drone.position - point2(7.0, 2.0)).length() < 0.25);
    }

    #[test]
    fn test_floor_arrows_push_hunter_drone_through_portal() {
        let mut game = set_up_10x10_game();
        let entrance_square = point2(2, 2);
        let start_pos = entrance_square.to_f32() + vec2(0.0, -0.25);
        game.place_floating_hunter_drone(start_pos, STEP_ZERO.to_f32(), Angle::degrees(0.0));
        let exit_square = entrance_square + STEP_RIGHT * 5;
        game.place_single_sided_one_way_portal(
            (entrance_square, STEP_UP).into(),
            (exit_square, STEP_DOWN).into(),
        );
        game.place_floor_push_arrow(entrance_square, STEP_UP.into());
        game.tick_game_logic();
        // Pushed up by 1.0: crosses the face after 0.75, emerges at the
        // exit moving down with 0.25 left to travel.
        let new_pos = game.floating_hunter_drones[0].position;
        assert!((new_pos - point2(7.0, 2.25)).length() < 0.001);
    }

    fn set_up_racetrack_game() -> Game {
        // Mirrors the real game's 96x26-character minimum for this map
        // (see do_everything): a 48x26-square board with the player at
        // (24, 13). The racetrack needs squares up to player.x + 22 (the
        // L portal's entrance wall) and player.y ± 9.
        let mut game = Game::new(96, 26, LogicalTime::ZERO);
        game.place_player(point2(24, 13));
        game.set_up_portal_cube_racetrack_map();
        game
    }

    #[test]
    fn test_racetrack_map_cubes_loop_back_after_one_lap() {
        let mut game = set_up_racetrack_game();
        let seed = point2(28.0, 14.0); // left-edge fast cube, moving up
        // One lap = 28 squares; the fast cubes move at 4/s.
        game.tick_realtime_effects(Duration::from_secs_f32(7.0));
        let cube = game.death_cubes[0];
        assert!((cube.position - seed).length() < 0.01);
        game.draw_headless_now();
    }

    #[test]
    fn test_racetrack_map_cubes_survive_frame_rate_ticks() {
        let mut game = set_up_racetrack_game();
        let seed = point2(28.0, 14.0);
        let frame = Duration::from_secs_f32(0.021);
        // 333 frames ~= one lap at the real tick cadence (~48 fps).
        for _ in 0..333 {
            game.tick_realtime_effects(frame);
        }
        let cube = game.death_cubes[0];
        assert!((cube.position - seed).length() < 0.1);
        // 5 lap/shuttle cubes + 10 stationary L-portal cubes.
        assert_eq!(game.death_cubes.len(), 15);
        game.draw_headless_now();
    }

    #[test]
    fn test_shuttle_cube_oscillates() {
        let mut game = set_up_racetrack_game();
        let seed = point2(19.0, 10.75); // shuttle cube, moving up
        // Oscillation period: 3 squares at speed 2 = 1.5s.
        game.tick_realtime_effects(Duration::from_secs_f32(1.5));
        let cube = game.death_cubes[4];
        assert!((cube.position - seed).length() < 0.01);
        game.draw_headless_now();
    }

    #[test]
    fn test_racetrack_map_survives_first_tick_nanosecond_delta() {
        // The real game loop's first delta is the ~nanoseconds between the
        // prev-tick LogicalTime::ZERO and the first loop iteration — cube
        // movement underflows below f32 resolution, which used to panic in
        // WorldLine::new while testing the shuttle cube's portal face.
        let mut game = set_up_racetrack_game();
        let positions_before: Vec<WorldPoint> =
            game.death_cubes.iter().map(|cube| cube.position).collect();
        game.tick_realtime_effects(Duration::from_nanos(50));
        assert_eq!(
            game.death_cubes.iter().map(|cube| cube.position).collect_vec(),
            positions_before
        );
        // And the game keeps ticking normally afterwards.
        game.tick_realtime_effects(Duration::from_secs_f32(0.021));
        let cube = game.death_cubes[0];
        assert!(cube.position.y > 14.0);
    }
    #[test]
    fn test_hunter_drone_visually_pokes_through_a_portal_a_little_bit() {
        let mut game = set_up_10x10_game();
        let drone_square = point2(2, 2);
        game.place_floating_hunter_drone(
            drone_square.to_f32() + vec2(0.0, 0.49),
            STEP_ZERO.to_f32(),
            Angle::degrees(180.0),
        );
        let test_square = drone_square + STEP_RIGHT * 5;
        game.place_single_sided_one_way_portal(
            (drone_square, STEP_UP).into(),
            (test_square, STEP_DOWN).into(),
        );
        game.place_player(drone_square + STEP_DOWN);
        game.draw_headless_now();
        game.graphics.screen.print_screen_buffer();
        let glyphs = game
            .graphics
            .screen
            .get_screen_glyphs_at_visual_offset_from_center(SCREEN_STEP_RIGHT * 5 + SCREEN_STEP_UP);

        assert_false!(glyphs.looks_solid());
    }

    #[test]
    fn test_straddling_floating_square_remaps_through_portal_in_draw_buffer() {
        let mut game = set_up_10x10_game();
        let drone_square = point2(2, 2);
        let exit_square = drone_square + STEP_RIGHT * 5;
        game.place_single_sided_one_way_portal(
            (drone_square, STEP_UP).into(),
            (exit_square, STEP_DOWN).into(),
        );
        game.place_floating_hunter_drone(
            drone_square.to_f32() + vec2(0.0, 0.49),
            STEP_ZERO.to_f32(),
            Angle::degrees(90.0),
        );
        game.draw_headless_now();

        // The beyond-face cell's content moved to the exit square…
        assert!(matches!(
            game.graphics
                .get_drawable_for_square_from_draw_buffer(exit_square),
            Some(DrawableEnum::OffsetSquare(_))
        ));
        // …and is no longer drawn at its absolute (entrance-side) square.
        assert!(!matches!(
            game.graphics
                .get_drawable_for_square_from_draw_buffer(drone_square + STEP_UP),
            Some(DrawableEnum::OffsetSquare(_))
        ));
    }

    #[test]
    fn test_straddling_square_through_two_way_portal_keeps_bulk_in_place() {
        let mut game = set_up_10x10_game();
        let drone_square = point2(2, 2);
        let exit_square = drone_square + STEP_RIGHT * 5;
        game.place_double_sided_two_way_portal(
            (drone_square, STEP_UP).into(),
            (exit_square, STEP_DOWN).into(),
        );
        game.place_floating_hunter_drone(
            drone_square.to_f32() + vec2(0.0, 0.49), // barely through the window
            STEP_ZERO.to_f32(),
            Angle::degrees(90.0),
        );
        game.draw_headless_now();

        // The through-part still appears at the exit…
        assert!(matches!(
            game.graphics
                .get_drawable_for_square_from_draw_buffer(exit_square),
            Some(DrawableEnum::OffsetSquare(_))
        ));
        // …and the bulk stays at the entity's actual square: the twin
        // window on the far side of the plane must not teleport it
        // (regression — it used to land at exit_square + STEP_UP,
        // emptying this square).
        assert!(matches!(
            game.graphics
                .get_drawable_for_square_from_draw_buffer(drone_square),
            Some(DrawableEnum::OffsetSquare(_))
        ));
        assert!(!matches!(
            game.graphics
                .get_drawable_for_square_from_draw_buffer(exit_square + STEP_UP),
            Some(DrawableEnum::OffsetSquare(_))
        ));
    }

    #[test]
    fn test_racetrack_stationary_cubes_render_at_l_portal_wall() {
        let mut game = set_up_racetrack_game();
        game.draw_headless_now();

        // West-side cubes (k/11 < 1/2): bulk cell at the entrance wall…
        assert!(matches!(
            game.graphics
                .get_drawable_for_square_from_draw_buffer(point2(46, 4)),
            Some(DrawableEnum::OffsetSquare(_))
        ));
        // …their poking slivers appear at the exit wall, on the end the
        // 90° turn maps the wall's bottom entrance to…
        assert!(matches!(
            game.graphics
                .get_drawable_for_square_from_draw_buffer(point2(44, 20)),
            Some(DrawableEnum::OffsetSquare(_))
        ));
        // …and east-side cubes (k/11 > 1/2) keep their bulk at the wall
        // too.
        assert!(matches!(
            game.graphics
                .get_drawable_for_square_from_draw_buffer(point2(47, 22)),
            Some(DrawableEnum::OffsetSquare(_))
        ));
    }

    /// Order-insensitive signature of a FOV over a fixed grid of relative
    /// squares: `F` fully visible, `p` partially, `.` not visible. Needed
    /// because a FOV's `Debug`/sub-view order depends on HashMap iteration over
    /// visible portals; the visibility set is stable, the order is not.
    fn fov_signature(fov: &FieldOfViewResult) -> String {
        let mut out = String::new();
        for dx in -24..=24 {
            for dy in -12..=12 {
                let rel = vec2(dx, dy);
                let visibilities = fov.visibilities_of_relative_square(rel);
                let any_full = visibilities
                    .iter()
                    .any(|v| v.square_visibility_in_absolute_frame.is_fully_visible());
                out.push(if any_full {
                    'F'
                } else if visibilities.is_empty() {
                    '.'
                } else {
                    'p'
                });
            }
        }
        out
    }

    #[test]
    fn test_fov_cache_matches_fresh_computation() {
        let mut game = set_up_racetrack_game();
        game.set_fov_cache_enabled(true);

        // The FOV computation itself is deterministic.
        assert_eq!(
            fov_signature(&game.player_field_of_view()),
            fov_signature(&game.player_field_of_view())
        );

        for square in [point2(24, 13), point2(25, 13), point2(24, 14), point2(22, 11)] {
            game.place_player(square);
            game.draw_headless_now(); // populates the cache for this square
            assert_eq!(
                fov_signature(&game.player_fov_for_draw()),
                fov_signature(&game.player_field_of_view()),
                "cached FOV differs from fresh at {square:?}"
            );
        }
    }

    #[test]
    fn test_fov_cache_invalidates_when_player_moves() {
        let mut game = set_up_racetrack_game();
        game.set_fov_cache_enabled(true);

        game.draw_headless_now();
        let (square, _) = game.fov_cache.as_ref().expect("cache populated");
        assert_eq!(*square, point2(24, 13));

        game.try_set_player_position(point2(25, 13)).unwrap();
        game.draw_headless_now();
        let (square, _) = game.fov_cache.as_ref().expect("cache repopulated");
        assert_eq!(*square, point2(25, 13));
    }

    #[test]
    fn test_fov_performance_defaults_are_on() {
        let game = Game::new(96, 26, LogicalTime::ZERO);
        assert!(game.fov_cache_enabled, "FOV cache should default on");
        assert_eq!(
            game.player_sight_radius, PLAYER_SIGHT_RADIUS,
            "sight radius should default to PLAYER_SIGHT_RADIUS"
        );
    }

    #[test]
    fn test_fov_cache_invalidates_when_map_changes() {
        let mut game = set_up_10x10_game();
        game.place_player(point2(5, 5));
        game.draw_headless_now();
        assert!(game.fov_cache.is_some(), "cache populated by the draw");

        // A sight blocker changes the FOV for the same player square, so the
        // cache must be dropped or the next draw serves a stale view.
        game.place_block(point2(5, 4));
        assert!(game.fov_cache.is_none(), "place_block must invalidate");

        game.draw_headless_now();
        assert!(game.fov_cache.is_some(), "redrawn after invalidation");
        game.place_single_sided_one_way_portal(
            (point2(3, 3), STEP_UP).into(),
            (point2(7, 7), STEP_DOWN).into(),
        );
        assert!(game.fov_cache.is_none(), "portal placement must invalidate");
    }

    #[test]
    fn test_fov_sight_radius_override_changes_the_view_and_clears_the_cache() {
        let mut game = set_up_racetrack_game();
        let full_sig = fov_signature(&game.player_field_of_view());

        game.set_player_sight_radius(8);
        assert!(game.fov_cache.is_none(), "radius override must clear the cache");
        let small_sig = fov_signature(&game.player_field_of_view());
        assert_ne!(full_sig, small_sig, "a smaller radius shows less");

        game.set_player_sight_radius(PLAYER_SIGHT_RADIUS);
        assert_eq!(full_sig, fov_signature(&game.player_field_of_view()));
    }

    fn set_up_hallways_game() -> Game {
        // Same 96x26-character clamp the real game uses for racetrack; the
        // hallways map is compact but the diagram binary reuses this size.
        let mut game = Game::new(96, 26, LogicalTime::ZERO);
        game.place_player(point2(24, 13));
        game.set_up_portal_pair_hallways_map();
        game
    }

    fn set_up_space_cubes_game() -> Game {
        let mut game = Game::new(84, 38, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, Some("space-cubes"));
        game
    }

    fn set_up_giant_staircase_game() -> Game {
        let mut game = Game::new(96, 26, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, Some("giant-staircase"));
        game
    }

    // Lane centers relative to the player at (24,13): one-way at y=19,
    // two-way single-sided at y=13, two-way double-sided at y=7. Every cube
    // spawns on its lane's left portal square (x=26).
    fn hallways_cube_seeds() -> [WorldPoint; 3] {
        [point2(26.0, 19.0), point2(26.0, 13.0), point2(26.0, 7.0)]
    }

    #[test]
    fn test_hallways_cubes_loop_after_one_lap() {
        // 5-square lap at 4/s = 1.25s. All three portal types must close
        // the same infinite hallway.
        let mut game = set_up_hallways_game();
        game.tick_realtime_effects(Duration::from_secs_f32(1.25));
        for (cube, seed) in game.death_cubes.iter().zip(hallways_cube_seeds()) {
            assert!(
                (cube.position - seed).length() < 0.01,
                "cube ended at {:?}, expected {:?}",
                cube.position,
                seed
            );
        }
        game.draw_headless_now();
    }

    #[test]
    fn test_hallways_cubes_survive_frame_rate_ticks() {
        let mut game = set_up_hallways_game();
        let frame = Duration::from_secs_f32(0.021);
        // 60 frames ~= 1.26s, one lap plus a little drift.
        for _ in 0..60 {
            game.tick_realtime_effects(frame);
        }
        assert_eq!(game.death_cubes.len(), 3);
        for (cube, seed) in game.death_cubes.iter().zip(hallways_cube_seeds()) {
            assert!(
                (cube.position - seed).length() < 0.1,
                "cube ended at {:?}, expected near {:?}",
                cube.position,
                seed
            );
        }
        game.draw_headless_now();
    }

    #[test]
    fn test_hallways_survives_first_tick_nanosecond_delta() {
        let mut game = set_up_hallways_game();
        let positions_before: Vec<WorldPoint> =
            game.death_cubes.iter().map(|cube| cube.position).collect();
        game.tick_realtime_effects(Duration::from_nanos(50));
        assert_eq!(
            game.death_cubes.iter().map(|cube| cube.position).collect_vec(),
            positions_before
        );
    }

    #[test]
    fn test_hallways_ascii_diagram_shows_portal_registration() {
        let game = set_up_hallways_game();
        let diagram = game.ascii_diagram();

        // One-way single-sided: only the forward face registers.
        assert!(diagram.contains(" > right (30, 19) -> (26, 19)"));
        assert!(!diagram.contains("(25, 19)"));
        assert!(!diagram.contains("(31, 19)"));

        // Two-way single-sided: forward and reverse faces, no back faces.
        assert!(diagram.contains(" > right (30, 13) -> (26, 13)"));
        assert!(diagram.contains(" < left (26, 13) -> (30, 13)"));
        assert!(!diagram.contains("(25, 13)"));
        assert!(!diagram.contains("(31, 13)"));

        // Two-way double-sided: back faces on both windows register too.
        assert!(diagram.contains(" > right (25, 7) -> (31, 7)"));
        assert!(diagram.contains(" < left (31, 7) -> (25, 7)"));
    }

    #[test]
    fn test_headless_frames_are_byte_identical() {
        // Regression: the FOV's sub-view order is non-deterministic (visible
        // portals are iterated from a HashMap), and `sorted_by_draw_order` used
        // to break ties only by portal depth. Equal-depth visibilities then
        // picked glyphs in HashMap order, so frames flashed. The draw order
        // must be a total order.
        for map in ["racetrack", "hallways", "space-cubes", "giant-staircase"] {
            let mut game = match map {
                "racetrack" => set_up_racetrack_game(),
                "hallways" => set_up_hallways_game(),
                "space-cubes" => set_up_space_cubes_game(),
                _ => set_up_giant_staircase_game(),
            };
            for tick in 0..4 {
                game.tick_realtime_effects(Duration::from_secs_f32(0.021));
                game.draw_headless_now();
                let frame = game.graphics.screen.screen_buffer.clone();
                game.draw_headless_now();
                assert!(
                    game.graphics.screen.screen_buffer == frame,
                    "{map} frame not reproducible at tick {tick}"
                );
            }
        }
    }

    #[test]
    fn raised_terrain_shifts_the_top_face_and_draws_a_wall() {
        let mut game = set_up_nxn_game(14);
        let column = point2(7, 7);
        game.place_player(point2(5, 7));
        game.fill_column(column, 3);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let top = screen.world_square_and_altitude_to_screen_buffer_square(column, 3);
        let top_glyphs = screen.get_glyphs_at_screen_square(top);
        assert_eq!(
            top_glyphs[0].character, UPPER_ONE_EIGHTH_BLOCK,
            "the top face's far drop-off edge carries the thin rim"
        );
        assert_ne!(top_glyphs[0].bg_color, BLACK, "top should be material-colored");
        assert_eq!(top_glyphs[0].bg_color, top_glyphs[1].bg_color);

        let wall = screen.world_square_and_altitude_to_screen_buffer_square(column, 2);
        let wall_glyphs = screen.get_glyphs_at_screen_square(wall);
        assert_eq!(wall_glyphs[0].character, '▒', "wall character");
        assert_ne!(wall_glyphs[0].bg_color, BLACK, "wall should be tinted");
        assert_eq!(wall_glyphs[0].bg_color, wall_glyphs[1].bg_color);
        assert_ne!(
            wall_glyphs[0].bg_color, top_glyphs[0].bg_color,
            "a voxel's side must differ in color from its top (issue 0015)"
        );
    }

    #[test]
    fn player_renders_at_the_frame_center_on_a_raised_column() {
        // Issue 0003: the camera follows the player's surface altitude, so the
        // player glyph lands at the frame centre instead of `altitude` rows
        // above it (which pushed tall cubes out of the top of the frame).
        let mut game = set_up_nxn_game(14);
        let column = point2(7, 7);
        game.fill_column(column, 3);
        game.place_player(column);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let center = screen.screen_center_as_screen_buffer_square();
        let glyphs = screen.get_glyphs_at_screen_square(center);
        assert!(
            THICK_ARROWS.contains(glyphs[0].character),
            "expected the player arrow at the frame centre, got {:?}",
            glyphs[0].character
        );
        assert_eq!(glyphs[0].fg_color, PLAYER_COLOR);
    }

    #[test]
    fn single_layer_blocks_keep_the_flat_projection() {
        use terminal_rendering::glyph::Glyph;

        // The forward pass is gated to boards taller than one voxel, so a plain
        // block map is byte-identical to the legacy renderer.
        let mut game = set_up_nxn_game(14);
        let column = point2(7, 7);
        game.place_player(point2(5, 7));
        game.place_block(column);
        assert_eq!(game.terrain.max_top_altitude(), 1, "one-voxel block");
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let flat = screen.world_square_to_screen_buffer_square(column);
        assert_eq!(
            screen.get_glyphs_at_screen_square(flat),
            Glyph::block_glyphs(),
            "a single-height block stays at its flat screen square"
        );
        let raised = screen.world_square_and_altitude_to_screen_buffer_square(column, 1);
        assert_ne!(
            screen.get_glyphs_at_screen_square(raised),
            Glyph::block_glyphs(),
            "no elevated copy above a flat block"
        );
    }

    #[test]
    fn terrain_tint_colors_the_top_background() {
        use rgb::RGB8;
        let mut game = set_up_nxn_game(14);
        game.place_player(point2(5, 7));
        let column = point2(7, 7);
        game.fill_column_with_material(
            column,
            3,
            VoxelMaterial::Tint(RGB8::new(200, 40, 40)),
        );
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let top = screen.world_square_and_altitude_to_screen_buffer_square(column, 3);
        let glyphs = screen.get_glyphs_at_screen_square(top);
        let bg = glyphs[0].bg_color;
        assert!(
            bg.r > bg.b + 40,
            "expected a red-tinted top, got {bg:?}"
        );
    }

    #[test]
    fn partial_top_on_a_raised_column_uses_the_material_not_the_floor() {
        // Issues 0017/0018/0019: a partially-visible top face of raised
        // terrain was rendered from the flat floor draw buffer, so its visible
        // half carried the floor pattern instead of the column's material. The
        // surface base is now each square's own material.
        use rgb::RGB8;
        let mut game = set_up_nxn_game(14);
        let player = point2(5, 5);
        game.place_player(player);
        // A block right of the player casts a shadow up-right.
        game.place_block(player + STEP_RIGHT);
        // A raised column sitting in that shadow is only partially visible.
        let column = player + STEP_RIGHT + STEP_UP;
        let material = RGB8::new(200, 40, 40);
        game.fill_column_with_material(column, 3, VoxelMaterial::Tint(material));
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let top = screen.world_square_and_altitude_to_screen_buffer_square(column, 3);
        let glyphs = screen.get_glyphs_at_screen_square(top);
        assert!(
            glyphs.iter().any(|glyph| {
                glyph.fg_color.r > glyph.fg_color.b + 40
                    && glyph.fg_color.g < glyph.fg_color.r
            }),
            "the partial top's visible half must be material-colored, got {:?}",
            glyphs.iter().map(|glyph| glyph.fg_color).collect::<Vec<_>>()
        );
    }

    #[test]
    fn floating_entity_altitude_lifts_its_glyph() {
        use euclid::vec2;
        let mut game = set_up_nxn_game(14);
        game.place_player(point2(5, 7));
        let square = point2(7, 7);
        game.place_floating_hunter_drone(
            square.to_f32(),
            vec2(0.0, 0.0),
            euclid::Angle::radians(0.0),
        );
        game.floating_hunter_drones
            .last_mut()
            .unwrap()
            .set_altitude(2);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let raised = screen.world_square_and_altitude_to_screen_buffer_square(square, 2);
        let glyphs = screen.get_glyphs_at_screen_square(raised);
        assert_eq!(
            glyphs[0].fg_color, HUNTER_DRONE_COLOR,
            "the drone should render at its altitude"
        );
        let ground = screen.world_square_to_screen_buffer_square(square);
        assert_ne!(
            screen.get_glyphs_at_screen_square(ground)[0].fg_color,
            HUNTER_DRONE_COLOR,
            "no ground-level ghost copy"
        );
    }

    #[test]
    fn nearer_column_overwrites_the_farther_columns_wall() {
        // Regression for the demo's painter bug: a far column's camera-facing
        // wall must not erase a nearer column's top. North column (y=9) and
        // south (y=7, height 2) share a screen row one above the south base.
        let mut game = set_up_nxn_game(14);
        game.place_player(point2(5, 7));
        game.fill_column(point2(7, 9), 4);
        game.fill_column(point2(7, 7), 2);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let south_top = screen.world_square_and_altitude_to_screen_buffer_square(point2(7, 7), 2);
        let glyphs = screen.get_glyphs_at_screen_square(south_top);
        assert_ne!(
            glyphs[0].character, '▒',
            "the nearer column top must overwrite the farther wall"
        );
    }

    #[test]
    fn raised_terrain_is_clipped_to_the_fov_frame() {
        // Issue 0007: the camera follows the player's surface, so a nearby wall
        // is projected *down* by `camera_altitude - z` rows and used to spill
        // below the FOV frame. No terrain glyph may land outside the frame.
        let mut game = set_up_nxn_game(14);
        let column = point2(7, 7);
        game.fill_column(column, 40);
        game.place_player(column);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let center = screen.screen_center_as_screen_buffer_square();
        let frame_extent = game.player_sight_radius as i32 + 1;
        for cell in screen.all_screen_squares() {
            let offset = cell - center;
            if offset.x.abs() > frame_extent || offset.y.abs() > frame_extent {
                assert_ne!(
                    screen.get_glyphs_at_screen_square(cell)[0].character,
                    '▒',
                    "terrain wall drawn outside the FOV frame at {cell:?}"
                );
            }
        }
    }

    #[test]
    fn conveyor_belt_on_a_raised_column_keeps_its_own_colors() {
        // Issue 0012: the forward terrain pass recolored every top face's
        // background to the cube material, wiping the black half of a conveyor
        // belt (colors [WHITE, BLACK]) that had been moved onto a raised cube.
        let mut game = set_up_nxn_game(14);
        game.place_player(point2(5, 7));
        let column = point2(7, 7);
        game.fill_column(column, 3);
        game.place_conveyor_belt(column, STEP_RIGHT);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let top = screen.world_square_and_altitude_to_screen_buffer_square(column, 3);
        let glyphs = screen.get_glyphs_at_screen_square(top);
        assert_eq!(glyphs[0].fg_color, WHITE, "belt glyph keeps its foreground");
        assert_eq!(
            glyphs[1].bg_color, BLACK,
            "the belt's black background must not be recolored to the cube material"
        );
    }

    #[test]
    fn belt_under_the_player_rotates_with_the_view() {
        // Issue 0014: on the cubes map the player stands on a raised belt run
        // under a rotated view. The belt half baked into the player's drawable
        // stayed in world orientation, so it read as going the wrong way.
        let mut game = set_up_nxn_game(14);
        let run = [point2(5, 7), point2(5, 9)];
        for &square in &run {
            game.fill_column(square, 3);
            game.place_conveyor_belt(square, STEP_UP);
        }
        game.place_player(run[0]);
        game.rotate_view(2);
        // Advance to a phase where the up and down belt glyphs differ, so the
        // test can tell a rotated belt from a world-oriented one.
        game.tick_realtime_effects(Duration::from_secs_f32(0.5));
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        // (5,7) and (5,9) have the same parity, so the same belt phase.
        let player_top = screen.world_square_and_altitude_to_screen_buffer_square(run[0], 3);
        let neighbor_top = screen.world_square_and_altitude_to_screen_buffer_square(run[1], 3);
        let player_glyphs = screen.get_glyphs_at_screen_square(player_top);
        let neighbor_glyphs = screen.get_glyphs_at_screen_square(neighbor_top);

        assert_eq!(
            player_glyphs[1].character, neighbor_glyphs[0].character,
            "the belt half under the player must rotate with the view like the run"
        );
    }

    #[test]
    fn terrain_walls_do_not_paint_through_a_portal_view() {
        use euclid::vec2;
        // Issue 0011: on the cubes map, the z-shifted wall of a directly visible
        // cube used to be written into cells the FOV resolves through the portal
        // to off-board void, making the cube side appear/disappear as the player
        // stepped. A wall may only be drawn where the cell resolves to the same
        // view frame as the column.
        let mut game = Game::new(225, 35, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, None);
        game.move_player_to(point2(4, 18));
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let center = screen.screen_center_as_screen_buffer_square();
        for offset in [vec2(10, -2), vec2(12, -1), vec2(15, 1)] {
            assert_ne!(
                screen.get_glyphs_at_screen_square(center + offset)[0].character,
                '▒',
                "spurious cube side through the portal at offset {offset:?}"
            );
        }
    }

    #[test]
    fn mixed_cell_direct_column_keeps_its_wall_over_direct_void() {
        // Issue 0029: the direct column at abs(2,8) has a partially visible
        // top in a mixed cell whose resolved layer is the portal view. Its
        // exposed side still projects into direct-owned void below the top;
        // skipping walls for every non-resolved layer left a black hole there.
        let mut game = Game::new(24, 17, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, Some("cubes"));
        game.place_player_with_direction(point2(8, 7), STEP_RIGHT);
        game.rotate_view(3);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let cell = screen.world_square_to_screen_buffer_square(point2(0, 8));
        let glyphs = screen.get_glyphs_at_screen_square(cell);
        assert_eq!(
            glyphs[0].character, '▒',
            "direct cube wall below the mixed top cell should be drawn: {glyphs:?}"
        );
    }

    #[test]
    fn mixed_cell_direct_column_with_void_portal_layer_keeps_wall_hidden() {
        // Issue 0009: when the competing portal layer in the source cell is
        // itself void, the cell is an aperture onto empty space; the direct
        // column's side must not show through it onto the direct void below.
        let mut game = Game::new(120, 50, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, Some("cubes"));
        game.place_player_with_direction(point2(5, 18), STEP_LEFT);
        game.rotate_view(3);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let cell = screen.world_square_to_screen_buffer_square(point2(13, 27));
        let glyphs = screen.get_glyphs_at_screen_square(cell);
        assert_ne!(
            glyphs[0].character, '▒',
            "cube side must not paint through a portal-void aperture: {glyphs:?}"
        );
    }

    #[test]
    fn mixed_portal_edge_cells_composite_direct_wall_over_portal_view() {
        // Issue 0033 region 2: on the giant staircase, the top step's south
        // wall projects down into rows where the portal view overlays some
        // cells. Direct-only cells were missing their voxel sides, while mixed
        // edge cells must keep the direct wall half over the portal half.
        let mut game = set_up_giant_staircase_game();
        game.place_player(point2(7, 10));
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let fov = game.player_field_of_view();
        let cell = |rel: WorldStep| {
            screen.world_square_to_screen_buffer_square(fov.root_square() + rel)
        };

        // Direct-owned wall cells outside the aperture now show the wall.
        for rel in [WorldStep::new(-1, -6), WorldStep::new(-2, -8)] {
            let glyphs = screen.get_glyphs_at_screen_square(cell(rel));
            assert_eq!(
                glyphs[0].character, '▒',
                "direct-owned target {rel:?} should show the staircase wall"
            );
        }

        // Mixed edge cell: direct partial visibility + portal partial
        // visibility. It shows the wall color on the direct portion over the
        // portal background, not a blank/whole-cell portal view.
        let mixed = screen.get_glyphs_at_screen_square(cell(WorldStep::new(-2, -6)));
        assert_ne!(mixed[0].character, ' ');
        assert_ne!(
            mixed[0].fg_color, mixed[0].bg_color,
            "mixed edge cell should keep both wall and portal portions"
        );

        // Portal-only cell stays free of the projected direct wall.
        let portal_only =
            screen.get_glyphs_at_screen_square(cell(WorldStep::new(-3, -7)));
        assert_ne!(portal_only[0].character, '▒');
    }

    #[test]
    fn raised_top_does_not_paint_into_a_portal_owned_target_cell() {
        // A raised column's top shifts upward into a different relative cell.
        // If that target cell belongs to another portal frame, the top face
        // must not overwrite it (line-of-sight doc: projection grants no
        // ownership). Place a portal on the player's north face so the cell
        // the raised top projects into is portal-owned, while the column
        // itself is visible directly to the east.
        let mut game = set_up_nxn_game(20);
        let player = point2(5, 7);
        let column = point2(7, 7);
        game.place_player(player);
        game.fill_column(column, 3);
        let entrance = SquareWithOrthogonalDir::from_square_and_step(player, STEP_UP.into());
        let exit = SquareWithOrthogonalDir::from_square_and_step(point2(10, 10), STEP_UP.into());
        game.place_single_sided_one_way_portal(entrance, exit);
        game.draw_headless_now();

        let fov = game.player_field_of_view();
        let source_relative = column - player;
        let source_visibility = fov
            .resolved_visibility(source_relative)
            .expect("source column visible directly");
        assert_eq!(source_visibility.portal_depth(), 0);

        let toward_camera = game
            .graphics
            .screen
            .screen_step_to_world_step(SCREEN_STEP_DOWN);
        let top_altitude = 3;
        let frame_altitude = game.player_altitude() + source_visibility.frame_altitude_offset();
        let target_relative =
            source_relative - toward_camera * (top_altitude - frame_altitude);
        let target_visibility = fov
            .resolved_visibility(target_relative)
            .expect("projected top target cell visible through portal");
        assert!(
            !source_visibility.same_view_frame(&target_visibility),
            "test setup: target must be owned by a different view frame"
        );

        let top_square = game
            .graphics
            .screen
            .world_square_to_screen_buffer_square(fov.root_square() + source_relative)
            + ScreenBufferStep::new(0, -(top_altitude - frame_altitude));
        assert_ne!(
            game.graphics
                .screen
                .get_glyphs_at_screen_square(top_square)[0]
                .character,
            UPPER_ONE_EIGHTH_BLOCK,
            "a raised top must not draw over a cell owned by another portal frame"
        );
    }

    #[test]
    fn raised_column_seen_only_through_a_portal_is_drawn_at_the_apparent_cell() {
        // Issue 0009: a raised column visible only through a portal must be
        // raised at the portal's apparent cell, not at its absolute projection
        // (which is hidden behind the wall here). Issues 0008/0009 share this
        // root cause: the forward pass projected columns by absolute position.
        let mut game = set_up_nxn_game(20);
        let player = point2(5, 10);
        game.place_player(player);
        let entrance = SquareWithOrthogonalDir::from_square_and_step(player, STEP_RIGHT.into());
        let exit = SquareWithOrthogonalDir::from_square_and_step(point2(9, 10), STEP_RIGHT.into());
        game.place_double_sided_two_way_portal(entrance, exit);
        // A wall blocks the direct view east; the portal exits beyond it.
        for dy in -3..=3 {
            game.place_block(point2(6, 10 + dy));
        }
        let column = point2(10, 10);
        game.fill_column(column, 4);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let fov = game.player_field_of_view();
        let apparent_relative = fov
            .at_least_partially_visible_relative_squares_including_subviews()
            .into_iter()
            .find(|&relative| {
                fov.resolved_visibility(relative).map(|v| v.absolute_square()) == Some(column)
            })
            .expect("the raised column should be visible through the portal");
        let altitude_shift = -(4 - game.player_altitude());
        let apparent_top = screen
            .world_square_to_screen_buffer_square(fov.root_square() + apparent_relative)
            + ScreenBufferStep::new(0, altitude_shift);
        assert_eq!(
            screen.get_glyphs_at_screen_square(apparent_top)[0].character,
            UPPER_ONE_EIGHTH_BLOCK,
            "the raised top should carry its rim at the portal's apparent cell"
        );

        let absolute_top = screen.world_square_and_altitude_to_screen_buffer_square(column, 4);
        assert_ne!(
            absolute_top, apparent_top,
            "the portal shifts the column off its absolute projection"
        );
        assert_ne!(
            screen.get_glyphs_at_screen_square(absolute_top)[0].character,
            UPPER_HALF_BLOCK,
            "the column must not be raised at its (hidden) absolute cell"
        );
    }

    #[test]
    fn raised_column_visible_directly_and_through_a_portal_is_drawn_at_both_cells() {
        // Issue 0013: the player stands just inside a portal that looks into
        // another part of the board. A raised column there is *also* directly
        // visible (its depth-0 view is at a different relative cell). The
        // forward pass used to collapse each absolute column to its single
        // shallowest view — the direct one — so the portal cell kept the flat
        // board checkerboard instead of the raised top; stepping through then
        // swapped in the real terrain ("way too much changes"). The column
        // must be drawn at the portal's apparent cell too.
        let mut game = set_up_nxn_game(20);
        // The player is on the north edge facing up, so the portal's apparent
        // cell (one north, off-board void directly) is only reachable through
        // the portal; the direct view of the column is elsewhere (on-board).
        let player = point2(5, 19);
        game.place_player(player);
        let entrance = SquareWithOrthogonalDir::from_square_and_step(player, STEP_UP.into());
        let exit = SquareWithOrthogonalDir::from_square_and_step(point2(14, 18), STEP_UP.into());
        game.place_double_sided_two_way_portal(entrance, exit);
        let column = point2(14, 19);
        game.fill_column(column, 4);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let fov = game.player_field_of_view();
        let direct_relative = column - player;

        // The column really is directly visible (this is the view the old pass
        // latched onto), at a relative cell distinct from the portal's.
        assert_eq!(
            fov.resolved_visibility(direct_relative)
                .map(|visibility| visibility.absolute_square()),
            Some(column),
            "the column should be directly visible on the open board"
        );

        // It is also visible through the portal, at another cell where the
        // raised top's rim must be drawn.
        let apparent_relative = fov
            .at_least_partially_visible_relative_squares_including_subviews()
            .into_iter()
            .find(|&relative| {
                relative != direct_relative
                    && fov.resolved_visibility(relative)
                        .map(|visibility| visibility.absolute_square())
                        == Some(column)
            })
            .expect("the raised column should be visible through the portal");
        let altitude_shift = -(4 - game.player_altitude());
        let apparent_top = screen
            .world_square_to_screen_buffer_square(fov.root_square() + apparent_relative)
            + ScreenBufferStep::new(0, altitude_shift);
        assert_eq!(
            screen.get_glyphs_at_screen_square(apparent_top)[0].character,
            UPPER_ONE_EIGHTH_BLOCK,
            "the raised top should be drawn at the portal's apparent cell"
        );
    }

    #[test]
    fn player_walks_down_terrain_but_not_up_or_into_void() {
        let mut game = set_up_nxn_game(12);
        game.terrain.clear_floor();
        game.fill_column(point2(5, 5), 3);
        game.fill_column(point2(5, 6), 2);
        game.place_player(point2(5, 5));

        assert!(
            game.try_set_player_position(point2(5, 6)).is_ok(),
            "stepping down onto a lower column is allowed"
        );
        assert_eq!(game.player_square(), point2(5, 6));
        assert!(
            game.try_set_player_position(point2(5, 5)).is_err(),
            "a step up is a wall"
        );
        assert!(
            game.try_set_player_position(point2(6, 5)).is_err(),
            "void has no support and is blocked"
        );
    }

    #[test]
    fn space_cubes_map_matches_the_demo_layout() {
        let mut game = Game::new(84, 38, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, Some("space-cubes"));

        assert_eq!(game.grid_extent(), GridExtent::new(42, 38));
        // Four 10x10x10 cubes at (4,4), (28,4), (4,28), (28,28).
        for (cx, cy) in [(4, 4), (28, 4), (4, 28), (28, 28)] {
            assert_eq!(game.surface_at(point2(cx, cy)), Some(10));
            assert_eq!(game.surface_at(point2(cx + 9, cy + 9)), Some(10));
        }
        assert_eq!(game.surface_at(point2(14, 14)), None, "gap is real void");
        // South staircase first step: thin slab at z=7 (surface 8).
        assert_eq!(game.surface_at(point2(7, 3)), Some(8));
        assert!(game.is_solid_at(7, 3, 7) && !game.is_solid_at(7, 3, 6), "thin");
        // East ledge at z=6 (surface 7).
        assert_eq!(game.surface_at(point2(14, 6)), Some(7));
        // Player starts on the first cube top.
        assert_eq!(game.player_square(), point2(9, 9));
        game.draw_headless_now();
    }

    #[test]
    fn hud_legend_renders_in_the_layout_panel_and_player_stays_centred() {
        let mut game = Game::new(120, 41, LogicalTime::ZERO);
        game.place_player(point2(15, 10));
        game.set_hud_enabled(true);
        game.draw_headless_now();

        let layout = compute_hud_layout(120, 41, game.player_sight_radius);
        assert_eq!(layout.placement, Some(LegendPlacement::Right));
        assert_eq!(game.graphics().screen.viewport(), layout.viewport);
        let legend = layout.legend.expect("legend panel");
        assert_eq!(legend.x, layout.viewport.right() + HUD_GAP);
        assert!(legend.right() <= 120);

        let screen = &game.graphics().screen;
        let title: String = (legend.x..legend.right())
            .map(|x| screen.screen_buffer[x as usize][(legend.y + 1) as usize].character)
            .collect();
        assert!(title.contains("Controls"), "legend title missing: {title:?}");
        let controls_row: String = (legend.x..legend.right())
            .map(|x| screen.screen_buffer[x as usize][(legend.y + 2) as usize].character)
            .collect();
        assert!(controls_row.contains("Move"), "controls missing: {controls_row:?}");

        let center = screen.screen_center_as_screen_buffer_square();
        let viewport_center_x = layout.viewport.x / 2 + (layout.viewport.width / 2 - 1) / 2;
        let viewport_center_y = layout.viewport.y + (layout.viewport.height - 1) / 2;
        assert_eq!(center, point2(viewport_center_x, viewport_center_y));
        let glyphs = screen.get_glyphs_at_screen_square(center);
        assert!(THICK_ARROWS.contains(glyphs[0].character), "player not at viewport centre");
    }

    #[test]
    fn hud_viewport_shrinks_for_small_terminal_without_changing_sight_radius() {
        let mut game = Game::new(80, 30, LogicalTime::ZERO);
        game.place_player(point2(15, 10));
        game.set_player_sight_radius(24);
        game.set_hud_enabled(true);
        game.draw_headless_now();

        let layout = compute_hud_layout(80, 30, 24);
        assert!(layout.viewport.height < 2 * (24 + 1) + 1);
        assert_eq!(game.graphics().screen.viewport(), layout.viewport);
        assert_eq!(game.player_sight_radius, 24, "layout must not reduce sight radius");

        let fov = game.player_field_of_view();
        let half = game.graphics().screen.viewport_half_extent_squares();
        assert!(
            fov.at_least_partially_visible_relative_squares_including_subviews()
                .iter()
                .any(|rel| rel.x.abs() > half || rel.y.abs() > half),
            "sight radius should still extend beyond the clipped viewport"
        );
        assert!(layout.legend.is_some(), "legend should still be drawn");
    }

    #[test]
    fn hud_places_legend_below_on_a_tall_terminal() {
        let mut game = Game::new(80, 50, LogicalTime::ZERO);
        game.place_player(point2(15, 10));
        game.set_hud_enabled(true);
        game.draw_headless_now();

        let layout = compute_hud_layout(80, 50, game.player_sight_radius);
        assert_eq!(layout.placement, Some(LegendPlacement::Below));
        assert_eq!(game.graphics().screen.viewport(), layout.viewport);
        let legend = layout.legend.unwrap();
        assert_eq!(legend.y, layout.viewport.bottom() + HUD_GAP);
        let screen = &game.graphics().screen;
        let title: String = (legend.x..legend.right())
            .map(|x| screen.screen_buffer[x as usize][(legend.y + 1) as usize].character)
            .collect();
        assert!(title.contains("Controls"));
    }

    #[test]
    fn hud_ignores_mouse_clicks_outside_the_viewport() {
        let mut game = Game::new(120, 41, LogicalTime::ZERO);
        game.place_player(point2(15, 10));
        game.set_hud_enabled(true);
        game.draw_headless_now();
        let before = game.player_square();
        assert!(game.world_square_at_terminal_cell(119, 20).is_none());
        assert_eq!(game.player_square(), before);
        assert!(game.world_square_at_terminal_cell(10, 20).is_some());
    }

    #[test]
    fn status_toast_renders_on_the_bottom_row() {
        let mut game = Game::new(80, 24, LogicalTime::ZERO);
        game.place_player(point2(10, 10));
        game.set_hud_enabled(true);
        game.set_status_message("Filed issue 0042");
        game.draw_headless_now();
        let screen = &game.graphics().screen;
        let row = (screen.terminal_height - 1) as usize;
        let text: String = (0..screen.terminal_width as usize)
            .map(|x| screen.screen_buffer[x][row].character)
            .collect();
        assert!(text.contains("Filed issue 0042"), "toast missing: {text:?}");
    }

    #[test]
    fn terminal_resize_preserves_game_state_and_recomputes_hud_layout() {
        let mut game = Game::new(120, 41, LogicalTime::ZERO);
        game.place_player(point2(15, 10));
        game.set_hud_enabled(true);
        game.draw_headless_now();
        let player = game.player_square();

        game.resize_terminal(80, 50);
        assert_eq!(game.graphics().screen.terminal_width, 80);
        assert_eq!(game.graphics().screen.terminal_height, 50);
        game.draw_headless_now();

        assert_eq!(game.player_square(), player, "game state survives resize");
        let layout = compute_hud_layout(80, 50, game.player_sight_radius);
        assert_eq!(game.graphics().screen.viewport(), layout.viewport);
        assert_eq!(layout.placement, Some(LegendPlacement::Below));
        let legend = layout.legend.unwrap();
        let title: String = (legend.x..legend.right())
            .map(|x| {
                game.graphics().screen.screen_buffer[x as usize][(legend.y + 1) as usize].character
            })
            .collect();
        assert!(title.contains("Controls"), "legend redrawn after resize: {title:?}");
    }

    #[test]
    fn giant_staircase_map_matches_requested_layout() {
        let mut game = set_up_giant_staircase_game();

        assert_eq!(game.grid_extent(), GridExtent::new(57, 21));
        for step in 1..=7 {
            let x_start = 4 + (7 - step) * 7;
            for y in 7..14 {
                for x in x_start..x_start + 7 {
                    let ramp_column = step >= 2 && x == x_start + 6;
                    let expected = if ramp_column { step - 1 } else { step };
                    assert_eq!(
                        game.surface_at(point2(x, y)),
                        Some(expected),
                        "step {step} at ({x}, {y})"
                    );
                }
            }
            let (center_x, center_y) = (x_start + 3, 10);
            for z in 0..step {
                assert!(
                    game.is_solid_at(center_x, center_y, z),
                    "step {step} must be solid down to z=0"
                );
            }
            assert!(!game.is_solid_at(center_x, center_y, step));
        }

        // Bottom step is one voxel thick; surrounding space is real void.
        assert!(game.is_solid_at(49, 10, 0));
        assert!(!game.is_solid_at(49, 10, 1));
        assert_eq!(game.surface_at(point2(3, 10)), None);
        assert_eq!(game.surface_at(point2(53, 10)), None);
        assert_eq!(game.surface_at(point2(35, 14)), None);

        // Player starts at the center of the third step, facing screen-down.
        assert_eq!(game.player_square(), point2(35, 10));
        assert_eq!(game.surface_at(point2(35, 10)), Some(3));
        assert_eq!(game.player_faced_direction(), STEP_DOWN.into());
        game.draw_headless_now();
    }

    #[test]
    fn pillars_map_is_a_flat_10x10_board_with_three_pillars() {
        let mut game = Game::new(20, 10, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, Some("pillars"));
        assert_eq!(game.grid_extent(), GridExtent::new(10, 10));
        assert_eq!(game.player_square(), point2(5, 1));
        for square in [point2(2, 5), point2(5, 5), point2(8, 5)] {
            assert!(game.surface_at(square).is_some());
        }
        assert_eq!(game.surface_at(point2(2, 5)), Some(1));
        assert_eq!(game.surface_at(point2(5, 5)), Some(3));
        assert_eq!(game.surface_at(point2(8, 5)), Some(5));
        assert_eq!(game.surface_at(point2(1, 1)), Some(0), "flat floor");
        game.draw_headless_now();
    }

    #[test]
    fn occlusion_edge_cases_map_pillar_wall_does_not_cover_visible_floor_half() {
        let mut game = Game::new(212, 58, LogicalTime::ZERO);
        game.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut game, Some("occlusion-edge-cases"));
        game.draw_headless_now();

        let fov = game.player_field_of_view();
        let screen = &game.graphics().screen;
        let cell = screen.world_square_to_screen_buffer_square(
            fov.root_square() + WorldStep::new(2, 5),
        );
        let glyphs = screen.get_glyphs_at_screen_square(cell);
        assert_ne!(
            glyphs[0].character, '█',
            "pillar wall must not paint over the floor's visible filled half: {glyphs:?}"
        );
        assert_ne!(
            glyphs[1].character, ' ',
            "pillar wall must still appear on the occluded half: {glyphs:?}"
        );
    }

    #[test]
    fn pillars_middle_occludes_tall_pillar_behind_it() {
        // Issue 0039: from (3, 5), the height-3 pillar at (5, 5) fully hides
        // the height-5 pillar at (8, 5) along the same row; no FOV visibility
        // or terrain draw event should reach it.
        let mut game = Game::new(120, 40, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, Some("pillars"));
        game.place_player_with_direction(point2(3, 5), STEP_RIGHT);
        game.draw_headless_now();
        let fov = game.player_field_of_view();
        assert!(
            fov.visibilities_of_relative_square(WorldStep::new(5, 0)).is_empty(),
            "the tall pillar behind the middle pillar should be out of FOV"
        );
        let screen = &game.graphics().screen;
        let tall_cell = screen.world_square_to_screen_buffer_square(point2(8, 5));
        let tall_glyphs = screen.get_glyphs_at_screen_square(tall_cell);
        assert!(
            tall_glyphs[0].bg_color == BLACK && tall_glyphs[1].bg_color == BLACK,
            "the hidden tall pillar must not paint a top face into its screen cell"
        );
    }

    #[test]
    fn shifted_pillar_tops_use_full_target_cell_not_partial_source_glyph() {
        // Issues 0037/0038/0040: a pillar's top projects up into a fully
        // visible target cell, but the source cell's partial visibility glyph
        // used to be painted there (black/angled top bits). The target cell's
        // full visibility must own the shifted top face.
        let mut game = Game::new(120, 40, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, Some("pillars"));
        game.place_player(point2(3, 6));
        game.draw_headless_now();
        let screen = &game.graphics().screen;
        let fov = game.player_field_of_view();
        let tall_top = screen.world_square_to_screen_buffer_square(
            fov.root_square() + WorldStep::new(5, 4),
        );
        let glyphs = screen.get_glyphs_at_screen_square(tall_top);
        assert_eq!(
            glyphs[0].character, UPPER_ONE_EIGHTH_BLOCK,
            "shifted tall pillar top should use the full target-cell top face"
        );
        assert_eq!(glyphs[0].bg_color, glyphs[1].bg_color);
        assert_ne!(glyphs[0].bg_color, BLACK);
    }

    #[test]
    fn player_arrow_dims_and_tints_when_a_pillar_occludes_it() {
        // Issue 0036: the player arrow stays centered for clarity, but when a
        // taller pillar stands between the player and the screen it is blended
        // toward that occluding foreground color instead of staying bright.
        let mut open = Game::new(120, 40, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut open, Some("pillars"));
        open.place_player(point2(5, 1));
        open.draw_headless_now();
        let open_arrow = open
            .graphics()
            .screen
            .get_glyphs_at_screen_square(
                open.graphics().screen.screen_center_as_screen_buffer_square(),
            );
        assert_eq!(open_arrow[0].fg_color, PLAYER_COLOR);

        let mut occluded = Game::new(120, 40, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut occluded, Some("pillars"));
        occluded.place_player(point2(5, 6));
        occluded.draw_headless_now();
        let screen = &occluded.graphics().screen;
        let center = screen.screen_center_as_screen_buffer_square();
        let arrow = screen.get_glyphs_at_screen_square(center);
        assert!(THICK_ARROWS.contains(arrow[0].character));
        assert_ne!(
            arrow[0].fg_color, PLAYER_COLOR,
            "occluded player arrow should be dimmed/tinted toward foreground"
        );
    }

    #[test]
    fn partial_portal_void_background_uses_angled_edge() {
        // Issue 0042: portal-void tint on a partially portal-owned cell must
        // be clipped to the visibility mask with an angled boundary, not fill
        // the whole cell's background.
        let mut game = Game::new(212, 58, LogicalTime::ZERO);
        game.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut game, Some("giant-staircase"));
        game.place_player(point2(9, 10));
        game.draw_headless_now();
        let cell = game
            .graphics()
            .screen
            .world_square_to_screen_buffer_square(point2(-3, 3));
        let glyphs = game
            .graphics()
            .screen
            .get_glyphs_at_screen_square(cell);
        assert_ne!(glyphs[0].character, ' ');
        assert_ne!(
            glyphs[0].fg_color, glyphs[0].bg_color,
            "angled portal-void boundary should separate tinted and direct sides"
        );
    }

    #[test]
    fn partial_wall_is_clipped_to_portal_mask_without_tinting_direct_side() {
        // Issue 0043: a base wall from a portal frame must not paint the whole
        // mixed cell with portal tint. It is clipped to the portal half-plane,
        // and the complementary direct wall fills the direct side untinted.
        let mut game = Game::new(212, 58, LogicalTime::ZERO);
        game.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut game, Some("giant-staircase"));
        game.place_player(point2(7, 10));
        game.draw_headless_now();
        let cell = game
            .graphics()
            .screen
            .world_square_to_screen_buffer_square(point2(6, 6));
        let glyphs = game
            .graphics()
            .screen
            .get_glyphs_at_screen_square(cell);
        assert_ne!(glyphs[0].character, ' ');
        assert!(
            glyphs[0].fg_color.b > glyphs[0].fg_color.r,
            "direct wall side should keep untinted blue-grey color, got {:?}",
            glyphs[0].fg_color
        );
        assert!(
            glyphs[1].fg_color.b > glyphs[1].fg_color.r,
            "complementary full character should also be untinted, got {:?}",
            glyphs[1].fg_color
        );
    }

    #[test]
    fn portal_shadow_inherits_tinted_blocker_depth() {
        // Issues 0041/0045: the clipped-off left region is viewed through the
        // top portal at bottom-step altitude and occluded by step (44, 10).
        // FOV emits no visibility there, but the shadow is attributed to that
        // portal-depth-1 blocker, so it receives the same portal tint.
        let mut game = Game::new(212, 58, LogicalTime::ZERO);
        game.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut game, Some("giant-staircase"));
        game.place_player(point2(9, 10));
        game.draw_headless_now();
        let fov = game.player_field_of_view();
        let relative = WorldStep::new(-20, 0);
        assert!(
            fov.visibilities_of_relative_square(relative).is_empty(),
            "portal sub-view at bottom-step altitude is blocked by the higher step"
        );
        let screen = &game.graphics().screen;
        let cell = screen.world_square_to_screen_buffer_square(point2(-11, 10));
        let glyphs = screen.get_glyphs_at_screen_square(cell);
        assert_eq!(glyphs[0].bg_color, RGB8::new(26, 0, 0));
        assert_eq!(glyphs[1].bg_color, RGB8::new(26, 0, 0));
    }

    #[test]
    fn portal_edge_starfield_does_not_break_partial_boundary_glyphs() {
        // Issue 0050: the diagonal portal-void edge is a run of partially
        // visible cells drawn as angled blocks. Stars must not be painted over
        // either half of those boundary glyphs, which distorted the line.
        let mut game = Game::new(212, 58, LogicalTime::ZERO);
        game.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut game, Some("giant-staircase"));
        game.place_player_with_direction(point2(50, 11), STEP_DOWN);
        game.draw_headless_at_duration_from_start(Duration::from_secs_f32(475.98965));
        let screen = &game.graphics().screen;
        for x in 42..=45 {
            let world_square = point2(x, 61 - x);
            let cell = screen.world_square_to_screen_buffer_square(world_square);
            let glyphs = screen.get_glyphs_at_screen_square(cell);
            for (half, glyph) in glyphs.iter().enumerate() {
                assert_eq!(
                    glyph.fg_color,
                    RGB8::new(26, 0, 0),
                    "cell {world_square:?} half {half} should keep its tinted angled boundary, got {:?}",
                    glyph
                );
                assert!(
                    !matches!(glyph.character, ' ' | '·' | '.' | '+' | '*' | '✦'),
                    "starfield overwrote partial portal edge at {world_square:?} half {half}"
                );
            }
        }
    }

    #[test]
    fn clipped_wall_preserves_underlying_portal_color_in_partial_cell() {
        // Issues 0051/0052: clipping a partial wall over a partial portal
        // layer must fill the other side with that layer's color instead of
        // black. Covers both a portal wall (0051, 0052 inner wall edge) and a
        // portal-void tint (0052 lower inner edge).
        let mut wall_case = Game::new(212, 58, LogicalTime::ZERO);
        wall_case.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut wall_case, Some("giant-staircase"));
        wall_case.place_player_with_direction(point2(50, 10), STEP_UP);
        wall_case.draw_headless_now();
        let wall_cell = wall_case
            .graphics()
            .screen
            .world_square_to_screen_buffer_square(point2(49, 6));
        let wall_glyphs = wall_case
            .graphics()
            .screen
            .get_glyphs_at_screen_square(wall_cell);
        assert_ne!(
            wall_glyphs[0].bg_color, BLACK,
            "clipped direct wall over portal wall left a black half"
        );
        assert!(
            wall_glyphs[0].bg_color.r > wall_glyphs[0].bg_color.b,
            "underlying portal wall background should keep its red portal tint"
        );

        let mut void_case = Game::new(212, 58, LogicalTime::ZERO);
        void_case.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut void_case, Some("giant-staircase"));
        void_case.place_player_with_direction(point2(6, 9), STEP_LEFT);
        void_case.draw_headless_at_duration_from_start(Duration::from_secs_f32(485.59912));
        let void_cell = void_case
            .graphics()
            .screen
            .world_square_to_screen_buffer_square(point2(10, 5));
        let void_glyphs = void_case
            .graphics()
            .screen
            .get_glyphs_at_screen_square(void_cell);
        assert_eq!(
            void_glyphs[0].bg_color,
            RGB8::new(26, 0, 0),
            "clipped direct wall over portal void should show the portal tint, not black"
        );
    }

    #[test]
    fn ramp_staircase_side_renders_ramp_floor_and_lower_walls() {
        // Issue 0044 region 2: the ramp column is a floor tile at the lower
        // altitude, with its solid lower walls completing the staircase side.
        let mut game = Game::new(212, 58, LogicalTime::ZERO);
        game.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut game, Some("giant-staircase"));
        game.place_player(point2(35, 10));
        game.draw_headless_now();
        let screen = &game.graphics().screen;
        let ramp_floor = screen.world_square_to_screen_buffer_square(point2(31, 7));
        let top = screen.get_glyphs_at_screen_square(ramp_floor);
        assert_eq!(
            top[0].character, UP_POINTING_TRIANGLE,
            "ramp floor should render at the player's lower altitude"
        );
        for row in 1..=3 {
            let lower =
                screen.get_glyphs_at_screen_square(ramp_floor + ScreenBufferStep::new(0, row));
            assert_eq!(
                lower[0].character, '▒',
                "solid wall below the ramp should be visible on row offset {row}"
            );
            assert_eq!(
                lower[1].character, '▒',
                "solid wall below the ramp should fill both halves on row offset {row}"
            );
        }
    }

    #[test]
    fn giant_staircase_rotated_downstairs_up_keeps_step_rim() {
        let mut game = Game::new(212, 58, LogicalTime::ZERO);
        game.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut game, Some("giant-staircase"));
        game.place_player(point2(35, 10));
        game.rotate_view(3);
        game.draw_headless_now();
        let screen = &game.graphics().screen;
        let top = screen.world_square_and_altitude_to_screen_buffer_square(point2(37, 10), 3);
        let glyphs = screen.get_glyphs_at_screen_square(top);
        assert_eq!(
            glyphs[0].character, UPPER_ONE_EIGHTH_BLOCK,
            "step edge toward the down-stairs ramp should carry the rim highlight"
        );
    }

    #[test]
    fn giant_staircase_rotated_upstairs_up_renders_step_front_not_black() {
        let mut game = Game::new(212, 58, LogicalTime::ZERO);
        game.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut game, Some("giant-staircase"));
        game.place_player(point2(35, 10));
        game.rotate_view(1);
        game.draw_headless_now();
        let screen = &game.graphics().screen;
        let front = screen.world_square_and_altitude_to_screen_buffer_square(point2(38, 10), 3);
        let glyphs = screen.get_glyphs_at_screen_square(front);
        assert_eq!(
            glyphs[0].character, '▒',
            "the camera-facing front of the step should render, not be left black"
        );
    }

    #[test]
    fn ramp_issues_0046_0047_0048_project_at_floor_level_without_black_holes() {
        // 0046: from above, the ramp's floor-level row is its ramp glyph, not a
        // half wall with a black gap.
        let mut above = Game::new(212, 58, LogicalTime::ZERO);
        above.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut above, Some("giant-staircase"));
        above.place_player(point2(8, 9));
        above.draw_headless_now();
        let above_screen = &above.graphics().screen;
        let above_cell = above_screen.world_square_to_screen_buffer_square(point2(10, 6));
        let above_glyphs = above_screen.get_glyphs_at_screen_square(above_cell);
        assert_eq!(above_glyphs[0].character, DOWN_POINTING_TRIANGLE);
        assert_ne!(above_glyphs[0].bg_color, BLACK);

        // 0047: from the lower step, the ramp band projects at player level and
        // its bottom tile is still a ramp tile, not a wall fragment.
        let mut below = Game::new(212, 58, LogicalTime::ZERO);
        below.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut below, Some("giant-staircase"));
        below.place_player(point2(11, 10));
        below.draw_headless_now();
        let below_screen = &below.graphics().screen;
        let below_cell = below_screen.world_square_to_screen_buffer_square(point2(10, 7));
        assert_eq!(
            below_screen.get_glyphs_at_screen_square(below_cell)[0].character,
            UP_POINTING_TRIANGLE,
            "ramp band should render at the player's level, including its last row"
        );

        // 0048: standing on a ramp keeps every ramp tile contiguous and leaves
        // the centered player arrow bright, with no black hole between rows.
        let mut on_ramp = Game::new(212, 58, LogicalTime::ZERO);
        on_ramp.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut on_ramp, Some("giant-staircase"));
        on_ramp.place_player(point2(10, 10));
        on_ramp.draw_headless_now();
        let on_screen = &on_ramp.graphics().screen;
        let hole_cell = on_screen.world_square_to_screen_buffer_square(point2(10, 11));
        assert_eq!(
            on_screen.get_glyphs_at_screen_square(hole_cell)[0].character,
            UP_POINTING_TRIANGLE,
            "ramp tile above the player should render at the same floor level"
        );
        let center = on_screen.screen_center_as_screen_buffer_square();
        let arrow = on_screen.get_glyphs_at_screen_square(center);
        assert_eq!(
            arrow[0].fg_color, PLAYER_COLOR,
            "no upper-projected ramp tile should occlude the centered player"
        );
    }

    #[test]
    fn stepping_onto_ramp_then_back_up_succeeds() {
        // Issue 0049: stepping from the upper step onto the ramp lowers to its
        // floor; stepping back up onto the adjacent block is allowed because
        // the player is standing on a ramp.
        let mut game = Game::new(212, 58, LogicalTime::ZERO);
        game.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut game, Some("giant-staircase"));
        game.place_player(point2(9, 10));
        assert_eq!(game.player_altitude(), 7);
        game.try_slide_player(STEP_RIGHT)
            .expect("step onto ramp floor");
        assert_eq!(game.player_square(), point2(10, 10));
        assert_eq!(game.player_altitude(), 6);
        game.try_slide_player(STEP_LEFT)
            .expect("ramp floor should allow stepping up one vertical step");
        assert_eq!(game.player_square(), point2(9, 10));
        assert_eq!(game.player_altitude(), 7);
    }

    #[test]
    fn giant_staircase_has_ramps_along_each_step_and_a_three_wide_portal() {
        let game = set_up_giant_staircase_game();

        // Each higher step's leading column is a ramp from the step below.
        for (step, ramp_x) in [(2, 45), (3, 38), (4, 31), (5, 24), (6, 17), (7, 10)] {
            for y in 7..14 {
                assert_eq!(
                    game.ramp_at(point2(ramp_x, y)),
                    Some(step - 1),
                    "step {step} ramp at ({ramp_x}, {y})"
                );
            }
        }

        // A three-square-wide, two-way portal spans the symmetry axis (y=9..=11)
        // between the middle of the top and bottom steps (x=7 and x=49).
        for y in 9..=11 {
            let entrance =
                SquareWithOrthogonalDir::from_square_and_step(point2(7, y), STEP_LEFT);
            let portal = game
                .portal_geometry
                .get_portal_by_entrance(entrance)
                .expect("top portal face");
            assert_eq!(portal.exit().square(), point2(49, y));
            assert_eq!(portal.exit().direction().step(), STEP_LEFT);

            let reverse =
                SquareWithOrthogonalDir::from_square_and_step(point2(49, y), STEP_RIGHT);
            let portal = game
                .portal_geometry
                .get_portal_by_entrance(reverse)
                .expect("bottom return face");
            assert_eq!(portal.exit().square(), point2(7, y));
            assert_eq!(portal.exit().direction().step(), STEP_RIGHT);
        }
        assert!(game.ramp_at(point2(7, 10)).is_none(), "portal square is not a ramp");
    }

    #[test]
    fn ramp_is_lower_floor_tile_and_allows_step_up_onto_upper_landing() {
        let mut game = set_up_nxn_game(12);
        game.terrain.clear_floor();
        // Lower landing (altitude 1), a two-cell ramp band (floor altitude 1),
        // and an upper landing (altitude 2).
        game.fill_column(point2(4, 5), 1);
        for square in [point2(5, 5), point2(5, 6), point2(5, 7)] {
            game.fill_column(square, 2);
            game.place_ramp(square, 1);
        }
        game.fill_column(point2(6, 5), 2);
        game.place_player(point2(4, 5));
        assert_eq!(game.player_altitude(), 1);

        game.try_slide_player(STEP_RIGHT).expect("step onto ramp floor");
        assert_eq!(game.player_square(), point2(5, 5));
        assert_eq!(game.player_altitude(), 1, "ramp is a floor tile at lower level");

        game.try_slide_player(STEP_UP).expect("walk along ramp band");
        assert_eq!(game.player_square(), point2(5, 6));
        assert_eq!(game.player_altitude(), 1, "ramp band stays at floor level");
        game.try_slide_player(STEP_DOWN).expect("walk back along ramp band");
        assert_eq!(game.player_altitude(), 1);

        game.try_slide_player(STEP_RIGHT)
            .expect("standing on a ramp allows stepping up one vertical step");
        assert_eq!(game.player_altitude(), 2);
        game.try_slide_player(STEP_LEFT).expect("step down onto ramp from upper landing");
        assert_eq!(game.player_altitude(), 1);
        game.try_slide_player(STEP_LEFT).expect("leave onto lower landing");
        assert_eq!(game.player_altitude(), 1);
    }

    #[test]
    fn ramp_renders_up_triangle_from_below_and_down_triangle_from_above() {
        let mut game = set_up_nxn_game(12);
        game.terrain.clear_floor();
        game.fill_column(point2(4, 5), 1);
        game.fill_column(point2(5, 5), 2);
        game.place_ramp(point2(5, 5), 1);
        game.fill_column(point2(6, 5), 2);

        game.place_player(point2(4, 5));
        game.draw_headless_now();
        let screen = &game.graphics().screen;
        let ramp_cell = screen.world_square_and_altitude_to_screen_buffer_square(point2(5, 5), 1);
        let glyphs = screen.get_glyphs_at_screen_square(ramp_cell);
        assert_eq!(
            glyphs[0].character, UP_POINTING_TRIANGLE,
            "from below a ramp points up"
        );

        game.place_player(point2(6, 5));
        game.draw_headless_now();
        let screen = &game.graphics().screen;
        let ramp_cell = screen.world_square_and_altitude_to_screen_buffer_square(point2(5, 5), 1);
        let glyphs = screen.get_glyphs_at_screen_square(ramp_cell);
        assert_eq!(
            glyphs[0].character, DOWN_POINTING_TRIANGLE,
            "from above a ramp points down"
        );
    }

    #[test]
    fn raised_terrain_height_one_step_is_not_drawn_as_a_block_glyph() {
        use rgb::RGB8;
        let mut game = Game::new(40, 20, LogicalTime::ZERO);
        game.terrain.clear_floor();
        game.fill_column(point2(5, 5), 3);
        game.fill_column_with_material(
            point2(6, 5),
            1,
            VoxelMaterial::Tint(RGB8::new(200, 40, 40)),
        );
        game.place_player(point2(5, 5));
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let step_cell =
            screen.world_square_and_altitude_to_screen_buffer_square(point2(6, 5), 1);
        let glyphs = screen.get_glyphs_at_screen_square(step_cell);
        assert_ne!(
            glyphs[0].character, FULL_BLOCK,
            "a height-1 terrain step on a raised map must render as terrain, not a block"
        );
        assert!(
            glyphs[0].bg_color.r > glyphs[0].bg_color.b + 20,
            "the step should keep its terrain material tint, got {:?}",
            glyphs[0].bg_color
        );
    }

    #[test]
    fn portal_view_altitude_uses_destination_ground_not_transformed_player_square() {
        let mut game = set_up_giant_staircase_game();
        game.place_player(point2(9, 11));
        assert_eq!(game.player_altitude(), 7);
        let fov = game.player_field_of_view();
        let portal_visibility = fov
            .at_least_partially_visible_relative_squares_including_subviews()
            .into_iter()
            .filter_map(|relative| fov.resolved_visibility(relative))
            .find(|visibility| visibility.portal_depth() > 0)
            .expect("portal view");
        assert_eq!(
            portal_visibility.frame_altitude_offset(),
            -6,
            "top (7) to bottom (1) portal view should use the destination ground altitude"
        );
    }

    #[test]
    fn portal_view_void_tints_both_starfield_and_background_together() {
        let mut game = set_up_giant_staircase_game();
        game.place_player(point2(7, 10));
        game.draw_headless_now();
        let fov = game.player_field_of_view();
        let mut portal_void_cells = vec![];
        let screen = &game.graphics().screen;
        let viewport_squares: std::collections::HashSet<_> =
            screen.all_screen_squares().into_iter().collect();
        for relative in fov
            .at_least_partially_visible_relative_squares_including_subviews()
        {
            let Some(visibility) = fov.resolved_visibility(relative) else {
                continue;
            };
            if visibility.portal_depth() == 0 {
                continue;
            }
            let absolute = visibility.absolute_square();
            if game.terrain.surface_at(absolute).is_some() {
                continue;
            }
            let screen_square =
                screen.world_square_to_screen_buffer_square(fov.root_square() + relative);
            if !viewport_squares.contains(&screen_square) {
                continue;
            }
            let glyphs = screen.get_glyphs_at_screen_square(screen_square);
            let is_star_or_empty = glyphs
                .iter()
                .all(|glyph| matches!(glyph.character, ' ' | '·' | '.' | '+' | '*' | '✦'));
            if !is_star_or_empty {
                continue;
            }
            portal_void_cells.push((
                screen_square,
                visibility.portal_depth(),
                glyphs,
            ));
        }
        assert!(!portal_void_cells.is_empty());
        let star_cell = portal_void_cells
            .iter()
            .find(|(_, _, glyphs)| glyphs[0].character != ' ' && glyphs[0].character != '.')
            .or_else(|| {
                portal_void_cells
                    .iter()
                    .find(|(_, _, glyphs)| glyphs[0].character != ' ')
            })
            .map(|(screen_square, depth, glyphs)| (*screen_square, *depth, *glyphs))
            .expect("portal view should contain at least one star");
        for (screen_square, depth, glyphs) in &portal_void_cells {
            let strength = (0.1 * *depth as f32).min(1.0);
            let expected_bg = utility::tint_color(BLACK, RED, strength);
            assert_eq!(
                glyphs[0].bg_color, expected_bg,
                "portal-depth void background at {screen_square:?} should carry the red wash"
            );
        }
        let (star_screen_square, star_depth, tinted_glyphs) = star_cell;
        let untinted = {
            game.graphics.tint_portals = false;
            game.draw_headless_now();
            game.graphics
                .screen
                .get_glyphs_at_screen_square(star_screen_square)[0]
                .clone()
        };
        let strength = (0.1 * star_depth as f32).min(1.0);
        assert_eq!(
            tinted_glyphs[0].character, untinted.character,
            "stars should still be drawn over portal-tinted void"
        );
        assert_eq!(
            tinted_glyphs[0].fg_color,
            utility::tint_color(untinted.fg_color, RED, strength),
            "the star glyph itself should be tinted along with its background"
        );
    }

    #[test]
    fn bottom_step_portal_view_sees_the_upper_staircase() {
        let mut game = set_up_giant_staircase_game();
        game.place_player_with_direction(point2(49, 10), STEP_LEFT);
        assert_eq!(game.player_altitude(), 1);
        let fov = game.player_field_of_view();
        let sees_upper_stair = fov
            .at_least_partially_visible_relative_squares_including_subviews()
            .into_iter()
            .filter_map(|relative| fov.resolved_visibility(relative))
            .any(|visibility| {
                let square = visibility.absolute_square();
                visibility.portal_depth() > 0
                    && (8..=11).contains(&square.x)
                    && (9..=11).contains(&square.y)
            });
        assert!(
            sees_upper_stair,
            "bottom-step portal view must not treat the upper staircase as a blocker at the player's lower altitude"
        );
    }

    #[test]
    fn mixed_terrain_top_layers_composite_both_colors() {
        let mut game = Game::new(212, 58, LogicalTime::ZERO);
        game.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut game, Some("giant-staircase"));
        game.place_player_with_direction(point2(45, 10), STEP_RIGHT);
        game.draw_headless_now();

        let fov = game.player_field_of_view();
        let screen = &game.graphics().screen;
        let cell = screen.world_square_to_screen_buffer_square(
            fov.root_square() + WorldStep::new(6, 2),
        );
        let glyphs = screen.get_glyphs_at_screen_square(cell);
        let colors: std::collections::HashSet<_> = glyphs
            .iter()
            .flat_map(|glyph| [glyph.fg_color, glyph.bg_color])
            .filter(|color| *color != BLACK)
            .collect();
        assert!(
            colors.len() >= 2,
            "complementary mixed top layers must keep both colors (not overwrite one with black): {glyphs:?}"
        );
    }

    #[test]
    fn raised_mixed_portal_cells_keep_both_terrain_layers() {
        let mut game = Game::new(212, 58, LogicalTime::ZERO);
        game.set_hud_enabled(true);
        crate::set_up_map_by_name(&mut game, Some("giant-staircase"));
        game.place_player_with_direction(point2(44, 10), STEP_LEFT);
        game.draw_headless_now();

        let fov = game.player_field_of_view();
        let screen = &game.graphics().screen;
        let cell = |rel: WorldStep| {
            screen.world_square_to_screen_buffer_square(fov.root_square() + rel)
        };

        // Issue 0058 region 2: the direct tops of abs(50..52, 8) were dropped
        // from mixed cells whose resolved layer was the portal view, leaving
        // black holes a row above the shifted step-top row.
        for rel in [WorldStep::new(6, -3), WorldStep::new(7, -3), WorldStep::new(8, -3)] {
            let glyphs = screen.get_glyphs_at_screen_square(cell(rel));
            assert!(
                glyphs.iter().all(|glyph| glyph.bg_color != BLACK),
                "mixed-source direct top missing at {rel:?}: {glyphs:?}"
            );
        }

        // Issue 0058 region 1: a full direct top shifting into a mixed target
        // cell must be clipped to the direct half instead of rejected, with the
        // portal-void tint composited behind it rather than leaving black.
        let mixed = screen.get_glyphs_at_screen_square(cell(WorldStep::new(6, 2)));
        assert!(
            mixed.iter().all(|glyph| {
                glyph.bg_color != BLACK || (glyph.has_fg() && glyph.fg_color != BLACK)
            }),
            "mixed-target direct top left black: {mixed:?}"
        );
        assert!(
            mixed.iter().any(|glyph| {
                glyph.fg_color == rgb::RGB8::new(96, 104, 128)
                    || glyph.bg_color == rgb::RGB8::new(96, 104, 128)
            }),
            "mixed cell should keep the stair material color: {mixed:?}"
        );
    }

    #[test]
    fn raised_terrain_tops_with_visible_targets_never_fall_through_to_black() {
        // For every visibility layer whose absolute square is raised terrain
        // and whose shifted top face lands on a target cell owned by the same
        // frame with visible area, the target cell must receive the clipped
        // top (or another foreground layer), never pure black. This covers
        // both mixed source cells (dropped layers) and mixed target cells.
        let cases = [
            (point2(44, 10), STEP_LEFT),
            (point2(49, 10), STEP_RIGHT),
            (point2(7, 10), STEP_LEFT),
            (point2(35, 10), STEP_UP),
        ];
        for (player, facing) in cases {
            let mut game = Game::new(212, 58, LogicalTime::ZERO);
            game.set_hud_enabled(true);
            crate::set_up_map_by_name(&mut game, Some("giant-staircase"));
            game.place_player_with_direction(player, facing);
            game.draw_headless_now();

            let fov = game.player_field_of_view();
            let screen = &game.graphics().screen;
            let mut checked = 0usize;
            for relative in fov.at_least_partially_visible_relative_squares_including_subviews() {
                let plan = fov.cell_visibility_plan(relative);
                for &visibility in plan.layers() {
                    let square = visibility.absolute_square();
                    let Some(top_voxel) = game.terrain.top_voxel(square) else {
                        continue;
                    };
                    let top_altitude = if game.terrain.ramp_at(square) == Some(top_voxel) {
                        top_voxel
                    } else {
                        top_voxel + 1
                    };
                    let source_mask = visibility.square_visibility_in_relative_frame();
                    if !source_mask.is_fully_visible()
                        && source_mask.as_string().trim().is_empty()
                    {
                        continue;
                    }
                    let toward_camera = game
                        .graphics()
                        .screen
                        .screen_step_to_world_step(SCREEN_STEP_DOWN);
                    let frame_altitude =
                        game.player_altitude() + visibility.frame_altitude_offset();
                    let top_target_relative = relative
                        - toward_camera * (top_altitude - frame_altitude);
                    let Some(target) = fov.presented_matching_target_visibility(
                        top_target_relative,
                        &visibility,
                        toward_camera,
                    ) else {
                        continue;
                    };
                    let target_mask = target.square_visibility_in_relative_frame();
                    if !target_mask.is_fully_visible()
                        && target_mask.as_string().trim().is_empty()
                    {
                        continue;
                    }
                    let apparent_cell = screen.world_square_to_screen_buffer_square(
                        fov.root_square() + relative,
                    );
                    let cell = apparent_cell
                        + ScreenBufferStep::new(0, -(top_altitude - frame_altitude));
                    let glyphs = screen.get_glyphs_at_screen_square(cell);
                    assert!(
                        !glyphs.iter().all(|glyph| {
                            glyph.bg_color == BLACK && glyph.character == ' '
                        }),
                        "visible terrain top for {square:?} at relative ({},{}) projected to black cell {cell:?} at player {player:?} facing {facing:?}: {glyphs:?}",
                        relative.x, relative.y
                    );
                    checked += 1;
                }
            }
            assert!(
                checked > 0,
                "test setup should find visible terrain tops at player {player:?}"
            );
        }
    }

    #[test]
    fn raised_portal_view_gaps_above_shifted_tops_get_void_background() {
        let mut game = set_up_giant_staircase_game();
        game.place_player_with_direction(point2(49, 10), STEP_RIGHT);
        assert_eq!(game.player_altitude(), 1);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let mut black_cells = vec![];
        for x in 61..=71 {
            for y in 12..=13 {
                let world_square = point2(x, y);
                let cell = screen.world_square_to_screen_buffer_square(world_square);
                let glyphs = screen.get_glyphs_at_screen_square(cell);
                if glyphs[0].bg_color == BLACK && glyphs[1].bg_color == BLACK {
                    black_cells.push((world_square, cell));
                }
            }
        }
        assert!(
            black_cells.is_empty(),
            "cells above shifted portal-view tops must get void tint/stars, got black at {black_cells:?}"
        );
    }

    #[test]
    fn ramp_floor_tile_projects_at_lower_level_from_below() {
        let mut game = set_up_nxn_game(12);
        game.terrain.clear_floor();
        game.fill_column(point2(4, 5), 1);
        game.fill_column(point2(5, 5), 2);
        game.place_ramp(point2(5, 5), 1);
        game.fill_column(point2(6, 5), 2);
        game.place_player(point2(4, 5));
        assert_eq!(game.player_altitude(), 1);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let ramp_floor = screen.world_square_and_altitude_to_screen_buffer_square(point2(5, 5), 1);
        assert_eq!(
            screen.get_glyphs_at_screen_square(ramp_floor)[0].character,
            UP_POINTING_TRIANGLE,
            "ramp floor tile should render at the lower/player level, not one row up"
        );
        let wall_below = ramp_floor + ScreenBufferStep::new(0, 1);
        assert_eq!(
            screen.get_glyphs_at_screen_square(wall_below)[0].character,
            '▒',
            "solid column below the ramp still has a wall face"
        );
    }

    #[test]
    fn player_stays_centered_on_a_ramp_floor_tile() {
        let mut game = set_up_nxn_game(12);
        game.terrain.clear_floor();
        game.fill_column(point2(4, 5), 1);
        game.fill_column(point2(5, 5), 2);
        game.place_ramp(point2(5, 5), 1);
        game.fill_column(point2(6, 5), 2);
        game.place_player(point2(6, 5));
        game.try_slide_player(STEP_LEFT).expect("step onto ramp from above");
        assert_eq!(game.player_square(), point2(5, 5));
        assert_eq!(game.player_altitude(), 1);
        game.draw_headless_now();

        let screen = &game.graphics().screen;
        let center = screen.screen_center_as_screen_buffer_square();
        let center_glyphs = screen.get_glyphs_at_screen_square(center);
        assert!(
            THICK_ARROWS.contains(center_glyphs[0].character)
                || THICK_ARROWS.contains(center_glyphs[1].character),
            "player glyph must stay at screen center on a ramp floor tile, got {:?}",
            center_glyphs
        );
        assert_ne!(
            center_glyphs[0].bg_color, BLACK,
            "the ramp material should be under the centered player, not shifted a row up"
        );
    }

    #[test]
    fn giant_staircase_can_be_climbed_descended_and_looped_through_the_portal() {
        let mut game = set_up_giant_staircase_game();
        assert_eq!(game.player_square(), point2(35, 10));
        assert_eq!(game.player_altitude(), 3);

        for _ in 0..28 {
            game.try_slide_player(STEP_LEFT).expect("climb to the top");
        }
        assert_eq!(game.player_square(), point2(7, 10));
        assert_eq!(game.player_altitude(), 7);

        game.try_slide_player(STEP_LEFT).expect("top-to-bottom portal");
        assert_eq!(game.player_square(), point2(49, 10));
        assert_eq!(game.player_altitude(), 1);

        for _ in 0..42 {
            game.try_slide_player(STEP_LEFT).expect("climb the loop");
        }
        assert_eq!(game.player_square(), point2(7, 10));
        assert_eq!(game.player_altitude(), 7);

        for _ in 0..42 {
            game.try_slide_player(STEP_RIGHT).expect("descend the loop");
        }
        assert_eq!(game.player_square(), point2(49, 10));
        assert_eq!(game.player_altitude(), 1);

        game.try_slide_player(STEP_RIGHT).expect("bottom-to-top portal");
        assert_eq!(game.player_square(), point2(7, 10));
        assert_eq!(game.player_altitude(), 7);
    }

    #[test]
    fn built_in_maps_seed_the_floor_to_their_board() {
        // Built-in maps fix their own board regardless of the terminal, so the
        // floor slab must be re-derived from that board. Regression for issues
        // 0001/0002: a wide terminal left a terminal-sized slab that rendered
        // as walkable floor past the board edge, which movement then refused.
        let cases: [(&str, fn(&mut Game), GridExtent); 3] = [
            (
                "racetrack",
                Game::set_up_portal_cube_racetrack_map,
                GridExtent::new(48, 26),
            ),
            (
                "hallways",
                Game::set_up_portal_pair_hallways_map,
                GridExtent::new(48, 26),
            ),
            (
                "numbered-boxes",
                Game::set_up_numbered_boxes_map,
                GridExtent::new(20, 20),
            ),
        ];
        for (name, set_up, board) in cases {
            // A terminal-derived board that does not match the map's board.
            let mut game = Game::new(400, 120, LogicalTime::ZERO);
            assert_ne!(game.grid_extent(), board, "{name}: terminal board must differ");
            set_up(&mut game);
            assert_eq!(game.grid_extent(), board, "{name}: board");
            let occupied = game.terrain.occupied_squares();
            assert_eq!(
                occupied.len(),
                (board.width * board.height) as usize,
                "{name}: floor covers exactly the board"
            );
            for &square in &occupied {
                assert!(
                    game.square_in_extent(square),
                    "{name}: floor off the board at {square:?}"
                );
            }
        }
    }

    #[test]
    fn demo_recipe_has_no_floor_past_its_edges() {
        let mut game = Game::new(400, 120, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, Some("portals-and-death-cubes-demo"));
        // Issue 0001: floor used to be drawn above the top edge at (19, 24).
        assert_eq!(game.surface_at(point2(19, 24)), None, "void above the top edge");
        // Issue 0002: ...and right of the right edge at (40, 13).
        assert_eq!(game.surface_at(point2(40, 13)), None, "void right of the right edge");
        // The board itself is still bare floor.
        assert_eq!(game.surface_at(point2(19, 23)), Some(FLOOR_TOP));
        assert_eq!(game.surface_at(point2(39, 13)), Some(FLOOR_TOP));
    }

    #[test]
    fn portals_and_death_cubes_demo_recipe_matches_the_golden_layout() {
        // This scene used to be `Game::set_up_demo_map` in Rust; it now lives
        // in `maps/portals-and-death-cubes-demo.json`. The golden below is the
        // exact set of portal entrance `sort_key`s the built-in registered
        // (44 entries: 11 double-sided two-way portals, 4 faces each), plus
        // its death turret.
        let mut game = Game::new(400, 120, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, Some("portals-and-death-cubes-demo"));
        assert_eq!(game.grid_extent(), GridExtent::new(40, 24));
        let mut keys: Vec<_> = game
            .portal_geometry
            .iter_portals()
            .map(|p| p.entrance().sort_key())
            .collect();
        keys.sort();
        assert_eq!(
            keys,
            vec![
                (17, 6, 0, 1),
                (17, 7, 0, -1),
                (18, 3, 0, 1),
                (18, 4, 0, -1),
                (18, 6, 0, 1),
                (18, 7, 0, -1),
                (19, 3, 0, 1),
                (19, 4, 0, -1),
                (19, 6, 0, 1),
                (19, 7, 0, -1),
                (20, 3, 0, 1),
                (20, 4, 0, -1),
                (20, 6, 0, 1),
                (20, 7, 0, -1),
                (21, 3, 0, 1),
                (21, 4, 0, -1),
                (21, 6, 0, 1),
                (21, 7, 0, -1),
                (22, 3, 0, 1),
                (22, 4, 0, -1),
                (23, 10, 1, 0),
                (23, 11, 1, 0),
                (23, 12, 1, 0),
                (23, 13, 1, 0),
                (23, 14, 1, 0),
                (23, 15, 1, 0),
                (24, 10, -1, 0),
                (24, 11, -1, 0),
                (24, 12, -1, 0),
                (24, 13, -1, 0),
                (24, 14, -1, 0),
                (24, 15, -1, 0),
                (25, 16, 0, 1),
                (25, 17, 0, -1),
                (26, 16, 0, 1),
                (26, 17, 0, -1),
                (27, 16, 0, 1),
                (27, 17, 0, -1),
                (28, 16, 0, 1),
                (28, 17, 0, -1),
                (29, 16, 0, 1),
                (29, 17, 0, -1),
                (30, 16, 0, 1),
                (30, 17, 0, -1),
            ]
        );
        assert_eq!(
            game.pieces.keys().cloned().collect::<Vec<_>>(),
            vec![point2(6, 12)]
        );
    }

    #[test]
    fn default_map_is_the_cubes_recipe() {
        let mut game = Game::new(400, 120, LogicalTime::ZERO);
        crate::set_up_map_by_name(&mut game, None);
        assert_eq!(game.grid_extent(), GridExtent::new(38, 38));
        // The player stands on the middle cube's top face (10 voxels tall).
        assert_eq!(game.player_square(), point2(19, 19));
        assert_eq!(game.surface_at(point2(19, 19)), Some(10));
        // 3-wide bridges join the nine tops across the 2-square gaps; the
        // corners between gaps stay void.
        assert_eq!(game.surface_at(point2(12, 18)), Some(10), "x-gap bridge");
        assert_eq!(game.surface_at(point2(6, 12)), Some(10), "y-gap bridge");
        assert_eq!(game.surface_at(point2(12, 12)), None, "gap corner is void");
        assert_eq!(game.terrain.occupied_squares().len(), 9 * 100 + 12 * 6);
        // Pushable widgets and conveyor belts are part of the default scene.
        assert_eq!(game.widgets.len(), 6, "widgets placed");
        // A belt sits on each side of the belt-through portal (P1): the east
        // run's last square is its entrance, and the top-right cube run starts
        // at its exit.
        assert!(
            game.floor_features.conveyor_belts.contains_key(&point2(27, 18)),
            "belt on the portal entrance"
        );
        assert!(
            game.floor_features.conveyor_belts.contains_key(&point2(33, 30)),
            "belt continuing from the portal exit"
        );
        // Issue 0016: belts run at different speeds, and the vertical run ramps
        // slow at the ends to fastest at the middle.
        let speed_at = |square| game.floor_features.conveyor_belts.get(&square).unwrap().speed();
        assert!(speed_at(point2(20, 18)) > speed_at(point2(9, 18)));
        assert!(speed_at(point2(6, 12)) > speed_at(point2(6, 9)), "ramp speeds up");
        assert!(speed_at(point2(6, 12)) > speed_at(point2(6, 16)), "and back down");
    }

    #[test]
    fn stars_seen_through_a_portal_use_the_destination_frames_camera() {
        // Issues 0005/0006: a star in a portal frame (root R, rotation q) is
        // anchored at R and placed at primary relative `rotate_{-q}(frame
        // offset)`. So the star a frame draws also appears in the direct view
        // from R, at the frame offset `rotate_q(primary relative)`. Checked for a
        // translating (q=0) and a rotating (q=1) frame, at screen rotations 0
        // and 1; the rotated-screen case is the 0006 capture, where a
        // rotation-less mapping moved southern stars vertically on horizontal
        // motion.
        let star_chars = ['·', '.', '+', '*', '✦'];

        let set_up = |player: WorldSquare, direct: bool, view_rotation: i32| {
            let mut game = Game::new(400, 120, LogicalTime::ZERO);
            crate::set_up_map_by_name(&mut game, Some("portals-and-death-cubes-demo"));
            if direct {
                // Drop the portals so the view from `player` reaches the world
                // with no frame transform, and widen the sight radius so the FOV
                // border does not overlap the (border-independent) star cells.
                game.portal_geometry = Default::default();
                game.set_player_sight_radius(40);
            }
            game.move_player_to(player);
            game.rotate_view(view_rotation);
            game.draw_headless_now();
            game
        };

        let player = point2(23, 12);
        let mut checked_translating = 0;
        let mut checked_rotating = 0;
        let mut checked_rotated_screen = 0;

        for view_rotation in [0, 1] {
            let entrance = set_up(player, false, view_rotation);
            let entrance_screen = &entrance.graphics().screen;
            let entrance_fov = entrance.player_field_of_view();

            // Every star the entrance view draws, tagged with the frame root and
            // rotation it was drawn for (the topmost visibility of its cell).
            let mut entrance_stars = vec![];
            for x in 0..entrance_screen.terminal_width() {
                for y in 0..entrance_screen.terminal_height() {
                    let glyph = entrance_screen.screen_buffer[x as usize][y as usize];
                    if !star_chars.contains(&glyph.character) {
                        continue;
                    }
                    let cell = ScreenBufferCharacterSquare::new(x, y);
                    let world_square =
                        entrance_screen.screen_buffer_character_square_to_world_square(cell);
                    let relative = world_square - entrance_fov.root_square();
                    let Some(visibility) = entrance_fov.resolved_visibility(relative) else {
                        continue;
                    };
                    let center = visibility.absolute_fov_center_square();
                    entrance_stars.push((
                        cell,
                        WorldSquare::new(center[0], center[1]),
                        visibility
                            .portal_rotation_from_relative_to_absolute()
                            .quarter_turns(),
                        glyph.character,
                        glyph.fg_color,
                        visibility.portal_depth(),
                    ));
                }
            }

            let frames: std::collections::HashSet<(WorldSquare, i32)> = entrance_stars
                .iter()
                .filter(|(_, root, _, _, _, _)| *root != player)
                .map(|(_, root, rotation, _, _, _)| (*root, *rotation))
                .collect();
            assert!(
                !frames.is_empty(),
                "expected stars seen through portal frames"
            );

            for (root, rotation_quarter_turns) in frames {
                let direct = set_up(root, true, view_rotation);
                let direct_screen = &direct.graphics().screen;
                let rotation = QuarterTurnsAnticlockwise::new(rotation_quarter_turns);
                for (cell, frame, frame_rotation, character, color, depth) in &entrance_stars {
                    if *frame != root || *frame_rotation != rotation_quarter_turns {
                        continue;
                    }
                    let tint_strength = (*depth > 0)
                        .then(|| (0.1 * *depth as f32).min(1.0))
                        .unwrap_or(0.0);
                    // Undo the frame rotation to get the star's frame offset,
                    // then look for the same star in the direct view there.
                    let relative = entrance_screen
                        .screen_buffer_character_square_to_world_square(*cell)
                        - player;
                    let frame_offset = rotation.rotate_vector(relative);
                    let direct_world = root + frame_offset;
                    // A star whose content sits on the board/void boundary can
                    // round into a board cell in one view and a void cell in the
                    // other, so the occupancy gate (legitimately) keeps it in
                    // only one. Skip those; the invariance is only claimed over
                    // open void.
                    if (-1..=1).any(|dx| {
                        (-1..=1).any(|dy| {
                            direct
                                .surface_at(direct_world + WorldStep::new(dx, dy))
                                .is_some()
                        })
                    }) {
                        continue;
                    }
                    let direct_left = direct_screen
                        .world_square_to_left_screen_buffer_character_square(direct_world);
                    // The 2:1 character grid means a 90-degree world turn does
                    // not commute with cell rounding, so allow the immediate
                    // cell neighborhood of the expected world square.
                    let mut matched = false;
                    'search: for dx in -2..=3 {
                        for dy in -1..=1 {
                            let cx = direct_left.x + dx;
                            let cy = direct_left.y + dy;
                            if cx < 0
                                || cy < 0
                                || cx >= direct_screen.terminal_width()
                                || cy >= direct_screen.terminal_height()
                            {
                                continue;
                            }
                            let glyph = direct_screen.screen_buffer[cx as usize][cy as usize];
                            let expected_color = if tint_strength > 0.0 {
                                utility::tint_color(glyph.fg_color, RED, tint_strength)
                            } else {
                                glyph.fg_color
                            };
                            if glyph.character == *character && expected_color == *color {
                                matched = true;
                                break 'search;
                            }
                        }
                    }
                    assert!(
                        matched,
                        "star {character:?} at {cell:?} via frame ({root:?}, {rotation_quarter_turns}) not found in the direct view near {direct_world:?} (screen rotation {view_rotation}, expected color {color:?})"
                    );
                    if rotation_quarter_turns == 0 {
                        checked_translating += 1;
                    } else {
                        checked_rotating += 1;
                    }
                    if view_rotation != 0 {
                        checked_rotated_screen += 1;
                    }
                }
            }
        }
        assert!(checked_translating > 0, "no translating-frame stars checked");
        assert!(checked_rotating > 0, "no rotating-frame stars checked");
        assert!(
            checked_rotated_screen > 0,
            "no stars checked under a rotated view"
        );
    }

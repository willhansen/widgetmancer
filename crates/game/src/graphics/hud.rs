//! Screen-space HUD layout: the world viewport plus the controls legend.
//!
//! The world viewport is a square window centred on the player and sized from
//! the sight radius's FOV frame, then shrunk to fit the terminal alongside the
//! legend. Shrinking the viewport only clips the view; the sight radius itself
//! is untouched. The legend sits to the right or below the viewport depending
//! on which orientation leaves more of the view window visible (with remaining
//! panel area as a tie-breaker).

use rgb::RGB8;
use terminal_rendering::{Glyph, ScreenRect, ScreenBufferCharacterSquare, UiLayer};


pub const LEGEND_BG: RGB8 = RGB8::new(16, 18, 26);
pub const LEGEND_FG: RGB8 = RGB8::new(214, 218, 232);
pub const LEGEND_TITLE_FG: RGB8 = RGB8::new(255, 220, 120);
pub const LEGEND_TITLE_BG: RGB8 = RGB8::new(34, 38, 56);

const KEY_COLUMN_WIDTH: usize = 13;

const CONTROLS: &[(&str, &str)] = &[
    ("Move", "WASD / hjkl / arrows"),
    ("Blink", "Shift + move"),
    ("Rotate", "q / e"),
    ("Radial attack", "Space"),
    ("Spear attack", "g"),
    ("Shoot arrow", "t"),
    ("Smite", "f"),
    ("Report", "Ctrl-P"),
    ("Quit", "Esc / Ctrl-C"),
    ("Mouse", "click / drag to move"),
];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LegendPlacement {
    Right,
    Below,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct HudLayout {
    /// World viewport in terminal character cells (x/width even, square in
    /// world squares with an odd side so the player is exactly centred).
    pub viewport: ScreenRect,
    /// Legend panel rectangle, or `None` when the terminal is too small to
    /// fit a view and the legend at all.
    pub legend: Option<ScreenRect>,
    pub placement: Option<LegendPlacement>,
}

pub fn legend_lines() -> Vec<String> {
    CONTROLS
        .iter()
        .map(|(key, action)| format!("{key:<KEY_COLUMN_WIDTH$} {action}"))
        .collect()
}

/// Natural legend panel size in terminal cells: border/padding plus the
/// widest line, and title + control rows + bottom padding.
pub fn legend_natural_size() -> (i32, i32) {
    let width = legend_lines()
        .iter()
        .map(|line| line.chars().count())
        .max()
        .unwrap_or(0)
        .max("Controls".chars().count())
        + 2;
    let height = legend_lines().len() as i32 + 2;
    (width as i32, height)
}

fn odd_side_at_most(n: i32) -> i32 {
    let n = n.max(0);
    if n == 0 {
        0
    } else if n % 2 == 0 {
        n - 1
    } else {
        n
    }
}

pub fn compute_hud_layout(
    terminal_width: u16,
    terminal_height: u16,
    sight_radius: u32,
) -> HudLayout {
    let tw = terminal_width as i32;
    let th = terminal_height as i32;
    let (legend_w, legend_h) = legend_natural_size();
    let natural_side = 2 * (sight_radius as i32 + 1) + 1;

    let right_side = odd_side_at_most(
        natural_side
            .min((tw - legend_w).max(0) / 2)
            .min(th),
    );
    let below_side = odd_side_at_most(
        natural_side
            .min(tw / 2)
            .min((th - legend_h).max(0)),
    );

    let right_view_area = right_side as i64 * right_side as i64;
    let below_view_area = below_side as i64 * below_side as i64;
    let right_room_area = (tw - right_side * 2).max(0) as i64 * th as i64;
    let below_room_area = tw as i64 * (th - below_side).max(0) as i64;

    let choose_right = right_view_area > below_view_area
        || (right_view_area == below_view_area && right_room_area >= below_room_area);

    let (side, placement) = if choose_right {
        (right_side, LegendPlacement::Right)
    } else {
        (below_side, LegendPlacement::Below)
    };

    if side <= 0 {
        return HudLayout {
            viewport: ScreenRect {
                x: 0,
                y: 0,
                width: tw.max(1),
                height: th.max(1),
            },
            legend: None,
            placement: None,
        };
    }

    let view_width = side * 2;
    let view_height = side;
    match placement {
        LegendPlacement::Right => {
            let viewport = ScreenRect {
                x: 0,
                y: (th - view_height) / 2,
                width: view_width,
                height: view_height,
            };
            HudLayout {
                viewport,
                legend: Some(ScreenRect {
                    x: view_width,
                    y: 0,
                    width: tw - view_width,
                    height: th,
                }),
                placement: Some(LegendPlacement::Right),
            }
        }
        LegendPlacement::Below => {
            let x = ((tw - view_width) / 2) & !1;
            let viewport = ScreenRect {
                x,
                y: 0,
                width: view_width,
                height: view_height,
            };
            HudLayout {
                viewport,
                legend: Some(ScreenRect {
                    x: 0,
                    y: view_height,
                    width: tw,
                    height: th - view_height,
                }),
                placement: Some(LegendPlacement::Below),
            }
        }
    }
}

fn draw_clipped_text(
    ui: &mut UiLayer,
    rect: ScreenRect,
    x: i32,
    y: i32,
    text: &str,
    fg: RGB8,
    bg: RGB8,
) {
    if y < rect.y || y >= rect.bottom() {
        return;
    }
    for (i, character) in text.chars().enumerate() {
        let cx = x + i as i32;
        if cx < rect.x || cx >= rect.right() {
            continue;
        }
        ui.draw_glyph(
            ScreenBufferCharacterSquare::new(cx, y),
            Glyph::new(character, fg, bg),
        );
    }
}

pub fn draw_controls_legend(ui: &mut UiLayer, rect: ScreenRect) {
    if rect.width <= 0 || rect.height <= 0 {
        return;
    }
    for y in rect.y..rect.bottom() {
        for x in rect.x..rect.right() {
            let (fg, bg) = if y == rect.y {
                (LEGEND_TITLE_FG, LEGEND_TITLE_BG)
            } else {
                (LEGEND_FG, LEGEND_BG)
            };
            ui.draw_glyph(
                ScreenBufferCharacterSquare::new(x, y),
                Glyph::new(' ', fg, bg),
            );
        }
    }

    draw_clipped_text(
        ui,
        rect,
        rect.x + 1,
        rect.y,
        "Controls",
        LEGEND_TITLE_FG,
        LEGEND_TITLE_BG,
    );
    for (index, line) in legend_lines().into_iter().enumerate() {
        let y = rect.y + 1 + index as i32;
        if y >= rect.bottom() {
            break;
        }
        draw_clipped_text(ui, rect, rect.x + 1, y, &line, LEGEND_FG, LEGEND_BG);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn layout_uses_the_fov_window_when_there_is_room() {
        // radius 16 -> 35-square FOV window (70x35 chars).
        let layout = compute_hud_layout(120, 41, 16);
        assert_eq!(layout.placement, Some(LegendPlacement::Right));
        assert_eq!(layout.viewport.height, 35);
        assert_eq!(layout.viewport.width, 70);
        let legend = layout.legend.unwrap();
        assert_eq!(legend.x, layout.viewport.right());
        assert!(legend.right() <= 120);
        assert!(layout.viewport.x >= 0 && layout.viewport.bottom() <= 41);
    }

    #[test]
    fn tall_narrow_terminal_puts_the_legend_below() {
        let layout = compute_hud_layout(100, 50, 16);
        assert_eq!(layout.placement, Some(LegendPlacement::Below));
        assert_eq!(layout.viewport.width, 70);
        assert_eq!(layout.viewport.height, 35);
        let legend = layout.legend.unwrap();
        assert_eq!(legend.y, layout.viewport.bottom());
        assert!(legend.bottom() <= 50);
    }

    #[test]
    fn viewport_shrinks_to_fit_smaller_terminal_without_resizing_sight() {
        // radius 24 naturally needs a 51-square (102x51 char) window; a
        // 120x41 terminal must shrink it, not reduce the sight radius.
        let natural = 2 * (24 + 1) + 1;
        let layout = compute_hud_layout(120, 41, 24);
        assert!(layout.viewport.height < natural);
        assert!(layout.viewport.height <= 41);
        assert_eq!(layout.viewport.width, layout.viewport.height * 2);
        assert!(layout.viewport.width <= 120);
        let legend = layout.legend.unwrap();
        assert!(legend.width > 0 && legend.height > 0);
        // Layout remains a partition with no overlap.
        assert!(layout.viewport.right() <= legend.x);
    }

    #[test]
    fn orientation_picks_the_layout_with_more_room() {
        // Wide terminal: side panel leaves the full FOV window visible.
        assert_eq!(
            compute_hud_layout(160, 40, 16).placement,
            Some(LegendPlacement::Right)
        );
        // Tall terminal: stacked panel leaves the full FOV window visible.
        assert_eq!(
            compute_hud_layout(80, 80, 16).placement,
            Some(LegendPlacement::Below)
        );
    }

    #[test]
    fn legend_panel_renders_title_and_controls_clipped_to_rect() {
        let mut ui = UiLayer::new(80, 30);
        let rect = ScreenRect {
            x: 40,
            y: 2,
            width: 30,
            height: 8,
        };
        draw_controls_legend(&mut ui, rect);
        let title: String = (rect.x..rect.right())
            .map(|x| ui.glyph_at(ScreenBufferCharacterSquare::new(x, rect.y)).character)
            .collect();
        assert!(title.contains("Controls"));
        let first_row: String = (rect.x..rect.right())
            .map(|x| ui.glyph_at(ScreenBufferCharacterSquare::new(x, rect.y + 1)).character)
            .collect();
        assert!(first_row.contains("Move"));
        // A cell outside the panel stays untouched/transparent.
        assert!(ui
            .glyph_at(ScreenBufferCharacterSquare::new(rect.x - 1, rect.y))
            .is_fully_transparent());
    }

    #[test]
    fn tiny_terminal_falls_back_to_a_full_viewport_without_legend() {
        let layout = compute_hud_layout(10, 5, 16);
        assert_eq!(layout.legend, None);
        assert_eq!(layout.viewport.x, 0);
        assert_eq!(layout.viewport.y, 0);
        assert_eq!(layout.viewport.width, 10);
        assert_eq!(layout.viewport.height, 5);
    }
}

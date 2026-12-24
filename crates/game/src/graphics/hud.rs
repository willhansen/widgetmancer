//! Screen-space HUD layout and widgets.
//!
//! The world viewport is a square window centred on the player and sized from
//! the sight radius's FOV frame, then shrunk to fit the terminal alongside the
//! legend. Shrinking the viewport only clips the view; the sight radius itself
//! is untouched. The legend is a compact bordered [`HudWidget`] placed to the
//! right or below the viewport; the report overlay reuses the same widget API
//! and a free rectangle outside both for its editor.

use std::collections::HashMap;

use rgb::RGB8;
use terminal_rendering::{Glyph, ScreenBufferCharacterSquare, ScreenRect, UiLayer};

pub const LEGEND_BG: RGB8 = RGB8::new(16, 18, 26);
pub const LEGEND_FG: RGB8 = RGB8::new(214, 218, 232);
pub const LEGEND_TITLE_FG: RGB8 = RGB8::new(255, 220, 120);
pub const LEGEND_BORDER: RGB8 = RGB8::new(110, 120, 150);
pub const LEGEND_BUTTON_FG: RGB8 = RGB8::new(235, 245, 255);
pub const LEGEND_BUTTON_BG: RGB8 = RGB8::new(42, 66, 104);

pub const HUD_GAP: i32 = 1;

const KEY_COLUMN_WIDTH: usize = 6;
const EDITOR_MIN_WIDTH: i32 = 20;
const EDITOR_MIN_HEIGHT: i32 = 4;

/// A drawing target for [`HudWidget`]s: the game's composited `UiLayer` or the
/// report overlay's sparse cell map.
pub trait HudCanvas {
    fn put_glyph(&mut self, pos: ScreenBufferCharacterSquare, glyph: Glyph);
}

impl HudCanvas for UiLayer {
    fn put_glyph(&mut self, pos: ScreenBufferCharacterSquare, glyph: Glyph) {
        self.draw_glyph(pos, glyph);
    }
}

impl HudCanvas for HashMap<(u16, u16), Glyph> {
    fn put_glyph(&mut self, pos: ScreenBufferCharacterSquare, glyph: Glyph) {
        if pos.x >= 0 && pos.y >= 0 {
            self.insert((pos.x as u16, pos.y as u16), glyph);
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct HudColors {
    pub fg: RGB8,
    pub bg: RGB8,
    pub title_fg: RGB8,
    pub border_fg: RGB8,
}

pub const LEGEND_COLORS: HudColors = HudColors {
    fg: LEGEND_FG,
    bg: LEGEND_BG,
    title_fg: LEGEND_TITLE_FG,
    border_fg: LEGEND_BORDER,
};

/// A bordered HUD panel. Drawing one always repaints its whole rectangle
/// (background, border, title, and content), so swapping the gameplay legend
/// for the report legend automatically clears the old contents.
#[derive(Clone, Debug)]
pub struct HudWidget {
    pub rect: ScreenRect,
    pub title: String,
    pub lines: Vec<String>,
    pub colors: HudColors,
    /// Optional click action per content line. Action rows are drawn with a
    /// button background and expose hit-testing via `action_at`.
    pub line_actions: Vec<Option<String>>,
}

impl HudWidget {
    pub fn new(rect: ScreenRect, title: String, lines: Vec<String>, colors: HudColors) -> Self {
        let line_actions = vec![None; lines.len()];
        HudWidget {
            rect,
            title,
            lines,
            colors,
            line_actions,
        }
    }

    pub fn with_line_action(mut self, line_index: usize, action: impl Into<String>) -> Self {
        if let Some(slot) = self.line_actions.get_mut(line_index) {
            *slot = Some(action.into());
        }
        self
    }

    /// The clickable action on the widget row containing `pos`, if any.
    pub fn action_at(&self, pos: ScreenBufferCharacterSquare) -> Option<&str> {
        if pos.x <= self.rect.x || pos.x >= self.rect.right() - 1 {
            return None;
        }
        if pos.y < self.rect.y + 2 || pos.y >= self.rect.bottom() - 1 {
            return None;
        }
        let line_index = (pos.y - (self.rect.y + 2)) as usize;
        self.line_actions
            .get(line_index)
            .and_then(|action| action.as_deref())
    }

    /// Natural bordered-panel size for `title` + `lines`: two border columns,
    /// one padding cell each side, and a title row above the lines.
    pub fn natural_size(title: &str, lines: &[String]) -> (i32, i32) {
        let content_width = lines
            .iter()
            .map(|line| line.chars().count())
            .max()
            .unwrap_or(0)
            .max(title.chars().count());
        (content_width as i32 + 4, lines.len() as i32 + 3)
    }

    pub fn draw(&self, canvas: &mut impl HudCanvas) {
        let rect = self.rect;
        if rect.width <= 0 || rect.height <= 0 {
            return;
        }
        // Paint the whole widget rect first: this is the panel's opaque
        // background and also clears whatever was underneath it.
        for y in rect.y..rect.bottom() {
            for x in rect.x..rect.right() {
                canvas.put_glyph(
                    ScreenBufferCharacterSquare::new(x, y),
                    Glyph::new(' ', self.colors.fg, self.colors.bg),
                );
            }
        }

        if rect.width >= 2 && rect.height >= 2 {
            for x in rect.x..rect.right() {
                let top_char = if x == rect.x || x == rect.right() - 1 {
                    '+'
                } else {
                    '-'
                };
                canvas.put_glyph(
                    ScreenBufferCharacterSquare::new(x, rect.y),
                    Glyph::new(top_char, self.colors.border_fg, self.colors.bg),
                );
                let bottom_char = if x == rect.x || x == rect.right() - 1 {
                    '+'
                } else {
                    '-'
                };
                canvas.put_glyph(
                    ScreenBufferCharacterSquare::new(x, rect.bottom() - 1),
                    Glyph::new(bottom_char, self.colors.border_fg, self.colors.bg),
                );
            }
            for y in rect.y + 1..rect.bottom() - 1 {
                for x in [rect.x, rect.right() - 1] {
                    canvas.put_glyph(
                        ScreenBufferCharacterSquare::new(x, y),
                        Glyph::new('|', self.colors.border_fg, self.colors.bg),
                    );
                }
            }
        }

        let text_x = rect.x + 2;
        let text_width = (rect.width - 4).max(0) as usize;
        if rect.height >= 2 {
            self.draw_clipped_line(
                canvas,
                text_x,
                rect.y + 1,
                &self.title,
                text_width,
                self.colors.title_fg,
                self.colors.bg,
            );
        }
        for (index, line) in self.lines.iter().enumerate() {
            let y = rect.y + 2 + index as i32;
            if y >= rect.bottom() - 1 {
                break;
            }
            let is_button = self
                .line_actions
                .get(index)
                .is_some_and(|action| action.is_some());
            let (fg, bg) = if is_button {
                (LEGEND_BUTTON_FG, LEGEND_BUTTON_BG)
            } else {
                (self.colors.fg, self.colors.bg)
            };
            if is_button {
                for x in rect.x + 1..rect.right() - 1 {
                    canvas.put_glyph(
                        ScreenBufferCharacterSquare::new(x, y),
                        Glyph::new(' ', fg, bg),
                    );
                }
            }
            self.draw_clipped_line(canvas, text_x, y, line, text_width, fg, bg);
        }
    }

    fn draw_clipped_line(
        &self,
        canvas: &mut impl HudCanvas,
        x: i32,
        y: i32,
        text: &str,
        max_width: usize,
        fg: RGB8,
        bg: RGB8,
    ) {
        if y < self.rect.y || y >= self.rect.bottom() {
            return;
        }
        for (i, character) in text.chars().take(max_width).enumerate() {
            let cx = x + i as i32;
            if cx >= self.rect.right() - 1 {
                break;
            }
            canvas.put_glyph(
                ScreenBufferCharacterSquare::new(cx, y),
                Glyph::new(character, fg, bg),
            );
        }
    }
}

pub fn control_lines(pairs: &[(&str, &str)]) -> Vec<String> {
    pairs
        .iter()
        .map(|(key, action)| format!("{key:<KEY_COLUMN_WIDTH$} {action}"))
        .collect()
}

pub fn gameplay_legend_lines() -> Vec<String> {
    control_lines(&[
        ("Move", "WASD/hjkl/arrows"),
        ("Blink", "Shift+move"),
        ("Rotate", "q/e"),
        ("Radial", "Space"),
        ("Spear", "g"),
        ("Arrow", "t"),
        ("Smite", "f"),
        ("Report", "Ctrl-P"),
        ("Quit", "Esc/Ctrl-C"),
        ("Mouse", "click/drag"),
    ])
}

pub fn gameplay_legend_widget(rect: ScreenRect) -> HudWidget {
    HudWidget::new(
        rect,
        "Controls".to_string(),
        gameplay_legend_lines(),
        LEGEND_COLORS,
    )
}

pub fn report_legend_lines() -> Vec<String> {
    vec![
        control_line("Edit", "click/arrows"),
        control_line("Mouse", "flag / select"),
        control_line("Drag", "move/resize"),
        control_line("R-clk", "delete region"),
        "[Submit]  Ctrl-S".to_string(),
        "[Del sel] Ctrl-D".to_string(),
        "[Clear flags] Ctrl-F".to_string(),
        "[Clear draft] Ctrl-X".to_string(),
        "[Cancel] Esc/Ctrl-C".to_string(),
    ]
}

pub fn report_confirm_lines(prompt: ReportPrompt) -> Vec<String> {
    let question = match prompt {
        ReportPrompt::ClearDraft => "[Yes]  clear draft",
        ReportPrompt::ClearFlags => "[Yes]  clear flags",
    };
    vec![question.to_string(), "[No]   keep working".to_string()]
}

fn control_line(key: &str, action: &str) -> String {
    format!("{key:<KEY_COLUMN_WIDTH$} {action}")
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReportPrompt {
    ClearDraft,
    ClearFlags,
}

pub fn report_legend_widget(
    rect: ScreenRect,
    regions: usize,
    prompt: Option<ReportPrompt>,
    draft_restored: bool,
) -> HudWidget {
    let (title, mut lines, actions) = match prompt {
        Some(ReportPrompt::ClearDraft) => (
            "Clear draft?".to_string(),
            report_confirm_lines(ReportPrompt::ClearDraft),
            vec!["confirm_yes", "confirm_no"],
        ),
        Some(ReportPrompt::ClearFlags) => (
            "Clear flags?".to_string(),
            report_confirm_lines(ReportPrompt::ClearFlags),
            vec!["confirm_yes", "confirm_no"],
        ),
        None => (
            format!("Report: {regions} flags"),
            report_legend_lines(),
            vec![
                "",
                "",
                "",
                "",
                "submit",
                "delete_selected",
                "clear_flags",
                "clear_draft",
                "cancel",
            ],
        ),
    };
    if draft_restored {
        lines.extend(control_lines(&[("Saved", "draft restored")]));
    }
    let mut widget = HudWidget::new(rect, title, lines, LEGEND_COLORS);
    for (index, action) in actions.iter().enumerate() {
        if !action.is_empty() {
            widget = widget.with_line_action(index, *action);
        }
    }
    widget
}

/// Draw a one-line status toast across the bottom terminal row. Used for
/// transient confirmations such as "Filed issue 0031".
pub fn draw_status_toast(
    canvas: &mut impl HudCanvas,
    terminal_width: u16,
    terminal_height: u16,
    message: &str,
) {
    if terminal_height == 0 || terminal_width == 0 {
        return;
    }
    let y = terminal_height as i32 - 1;
    let width = terminal_width as i32;
    let fg = RGB8::new(235, 255, 235);
    let bg = RGB8::new(30, 70, 40);
    let text: Vec<char> = format!(" {message}").chars().take(width as usize).collect();
    for x in 0..width {
        let character = text.get(x as usize).copied().unwrap_or(' ');
        canvas.put_glyph(
            ScreenBufferCharacterSquare::new(x, y),
            Glyph::new(character, fg, bg),
        );
    }
}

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
    /// Compact bordered legend, or `None` when the terminal is too small to
    /// fit a view and the legend at all.
    pub legend: Option<ScreenRect>,
    pub placement: Option<LegendPlacement>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ReportLayout {
    pub viewport: ScreenRect,
    /// Same compact rect as the gameplay legend, so drawing the report widget
    /// overwrites the frozen gameplay legend completely.
    pub legend: Option<ScreenRect>,
    pub editor: Option<ScreenRect>,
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

fn rect_intersects(a: ScreenRect, b: ScreenRect) -> bool {
    a.x < b.right() && b.x < a.right() && a.y < b.bottom() && b.y < a.bottom()
}

fn largest_free_rect(
    terminal_width: i32,
    terminal_height: i32,
    obstacles: &[ScreenRect],
    min_width: i32,
    min_height: i32,
) -> Option<ScreenRect> {
    let mut xs = vec![0, terminal_width];
    let mut ys = vec![0, terminal_height];
    for rect in obstacles {
        for x in [rect.x, rect.right()] {
            if x > 0 && x < terminal_width {
                xs.push(x);
            }
        }
        for y in [rect.y, rect.bottom()] {
            if y > 0 && y < terminal_height {
                ys.push(y);
            }
        }
    }
    xs.sort_unstable();
    xs.dedup();
    ys.sort_unstable();
    ys.dedup();

    let mut best: Option<(i64, ScreenRect)> = None;
    for xi in 0..xs.len() {
        for yi in 0..ys.len() {
            for xj in xi + 1..xs.len() {
                for yj in yi + 1..ys.len() {
                    let rect = ScreenRect {
                        x: xs[xi],
                        y: ys[yi],
                        width: xs[xj] - xs[xi],
                        height: ys[yj] - ys[yi],
                    };
                    if rect.width < min_width || rect.height < min_height {
                        continue;
                    }
                    if obstacles.iter().any(|&o| rect_intersects(rect, o)) {
                        continue;
                    }
                    let area = rect.width as i64 * rect.height as i64;
                    if best.as_ref().map_or(true, |(best_area, _)| area > *best_area) {
                        best = Some((area, rect));
                    }
                }
            }
        }
    }
    best.map(|(_, rect)| rect)
}

pub fn compute_hud_layout(
    terminal_width: u16,
    terminal_height: u16,
    sight_radius: u32,
) -> HudLayout {
    let tw = terminal_width as i32;
    let th = terminal_height as i32;
    let lines = gameplay_legend_lines();
    let (legend_w, legend_h) = HudWidget::natural_size("Controls", &lines);
    let natural_side = 2 * (sight_radius as i32 + 1) + 1;

    let right_side = odd_side_at_most(
        natural_side
            .min((tw - legend_w - HUD_GAP).max(0) / 2)
            .min(th),
    );
    let below_side = odd_side_at_most(
        natural_side
            .min(tw / 2)
            .min((th - legend_h - HUD_GAP).max(0)),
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
            let legend = ScreenRect {
                x: view_width + HUD_GAP,
                y: viewport.y,
                width: legend_w.min((tw - view_width - HUD_GAP).max(0)),
                height: legend_h.min(th),
            };
            HudLayout {
                viewport,
                legend: (legend.width > 0 && legend.height > 0).then_some(legend),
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
            let legend_x = viewport.x + (view_width - legend_w).max(0) / 2;
            let legend = ScreenRect {
                x: legend_x,
                y: view_height + HUD_GAP,
                width: legend_w,
                height: legend_h.min((th - view_height - HUD_GAP).max(0)),
            };
            HudLayout {
                viewport,
                legend: (legend.width > 0 && legend.height > 0).then_some(legend),
                placement: Some(LegendPlacement::Below),
            }
        }
    }
}

/// Layout for the Ctrl-P overlay: keep the game's viewport/legend geometry and
/// find the largest free rectangle outside them for the description editor.
pub fn compute_report_layout(
    terminal_width: u16,
    terminal_height: u16,
    sight_radius: u32,
    hud_enabled: bool,
) -> ReportLayout {
    let tw = terminal_width as i32;
    let th = terminal_height as i32;
    if !hud_enabled {
        let viewport = ScreenRect {
            x: 0,
            y: 0,
            width: tw.max(1),
            height: th.max(1),
        };
        let editor = largest_free_rect(tw, th, &[viewport], EDITOR_MIN_WIDTH, EDITOR_MIN_HEIGHT)
            .or_else(|| {
                ScreenRect {
                    x: 0,
                    y: (th - 2).max(0),
                    width: tw.max(1),
                    height: 2.min(th).max(1),
                }
                .into()
            });
        return ReportLayout {
            viewport,
            legend: None,
            editor,
        };
    }
    let base = compute_hud_layout(terminal_width, terminal_height, sight_radius);
    let mut obstacles = vec![base.viewport];
    if let Some(legend) = base.legend {
        obstacles.push(legend);
    }
    let editor = largest_free_rect(
        tw,
        th,
        &obstacles,
        EDITOR_MIN_WIDTH,
        EDITOR_MIN_HEIGHT,
    )
    .or_else(|| largest_free_rect(tw, th, &obstacles, 6, 3))
    .or_else(|| largest_free_rect(tw, th, &obstacles, 1, 1));
    ReportLayout {
        viewport: base.viewport,
        legend: base.legend,
        editor,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn legend_is_compact_and_bordered() {
        let lines = gameplay_legend_lines();
        let (w, h) = HudWidget::natural_size("Controls", &lines);
        assert!(w <= 30, "legend width should be compact, got {w}");
        assert!(h <= 14, "legend height should be compact, got {h}");

        let mut ui = UiLayer::new(60, 30);
        let rect = ScreenRect {
            x: 5,
            y: 4,
            width: w,
            height: h,
        };
        gameplay_legend_widget(rect).draw(&mut ui);
        let at = |x: i32, y: i32| ui.glyph_at(ScreenBufferCharacterSquare::new(x, y)).character;
        assert_eq!(at(rect.x, rect.y), '+');
        assert_eq!(at(rect.right() - 1, rect.y), '+');
        assert_eq!(at(rect.x, rect.bottom() - 1), '+');
        assert_eq!(at(rect.x + 1, rect.y), '-');
        assert_eq!(at(rect.x, rect.y + 1), '|');
        assert_eq!(at(rect.x + 2, rect.y + 1), 'C');
        // Outside the rect stays transparent.
        assert!(ui
            .glyph_at(ScreenBufferCharacterSquare::new(rect.x - 1, rect.y))
            .is_fully_transparent());
    }

    #[test]
    fn legend_widget_overwrites_old_content_in_place() {
        let mut cells: HashMap<(u16, u16), Glyph> = HashMap::new();
        for y in 0..20 {
            for x in 0..40 {
                cells.insert((x, y), Glyph::new('x', LEGEND_FG, LEGEND_BG));
            }
        }
        let rect = ScreenRect {
            x: 2,
            y: 2,
            width: 20,
            height: 8,
        };
        report_legend_widget(rect, 2, None, false).draw(&mut cells);
        let inside = cells.get(&(5, 4)).copied().unwrap();
        assert_ne!(inside.character, 'x', "widget content should replace old pixels");
        assert_eq!(cells.get(&(2, 2)).unwrap().character, '+');
        // Old contents outside the widget rect are untouched.
        assert_eq!(cells.get(&(0, 0)).unwrap().character, 'x');
    }

    #[test]
    fn layout_uses_the_fov_window_when_there_is_room() {
        let layout = compute_hud_layout(120, 41, 16);
        assert_eq!(layout.placement, Some(LegendPlacement::Right));
        let legend = layout.legend.unwrap();
        let (lw, lh) = HudWidget::natural_size("Controls", &gameplay_legend_lines());
        assert_eq!((legend.width, legend.height), (lw, lh));
        assert!(legend.x > layout.viewport.right());
        assert!(legend.right() <= 120);
        assert!(layout.viewport.x >= 0 && layout.viewport.bottom() <= 41);
    }

    #[test]
    fn tall_narrow_terminal_puts_the_legend_below() {
        let layout = compute_hud_layout(80, 50, 16);
        assert_eq!(layout.placement, Some(LegendPlacement::Below));
        assert_eq!(layout.viewport.width, 70);
        assert_eq!(layout.viewport.height, 35);
        let legend = layout.legend.unwrap();
        assert_eq!(legend.y, layout.viewport.bottom() + HUD_GAP);
        assert!(legend.bottom() <= 50);
    }

    #[test]
    fn viewport_shrinks_to_fit_smaller_terminal_without_resizing_sight() {
        let natural = 2 * (24 + 1) + 1;
        let layout = compute_hud_layout(120, 41, 24);
        assert!(layout.viewport.height < natural);
        assert!(layout.viewport.height <= 41);
        assert_eq!(layout.viewport.width, layout.viewport.height * 2);
        let legend = layout.legend.unwrap();
        assert!(legend.right() <= 120 && legend.bottom() <= 41);
    }

    #[test]
    fn orientation_picks_the_layout_with_more_room() {
        assert_eq!(
            compute_hud_layout(160, 40, 16).placement,
            Some(LegendPlacement::Right)
        );
        assert_eq!(
            compute_hud_layout(80, 80, 16).placement,
            Some(LegendPlacement::Below)
        );
    }

    #[test]
    fn report_layout_keeps_viewport_and_legend_with_free_editor() {
        let hud = compute_hud_layout(120, 41, 24);
        let report = compute_report_layout(120, 41, 24, true);
        assert_eq!(report.viewport, hud.viewport, "view must not resize or move");
        assert_eq!(report.legend, hud.legend, "legend keeps its slot");
        let editor = report.editor.expect("editor rectangle");
        assert!(!rect_intersects(editor, report.viewport));
        assert!(!rect_intersects(editor, report.legend.unwrap()));
        assert!(editor.width >= EDITOR_MIN_WIDTH && editor.height >= EDITOR_MIN_HEIGHT);
        assert!(editor.right() <= 120 && editor.bottom() <= 41);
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

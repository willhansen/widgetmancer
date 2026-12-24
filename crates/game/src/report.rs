//! In-game issue-report overlay (issue 0021).
//!
//! `Ctrl+P` freezes the game and captures the last drawn frame as a static
//! image. While the overlay is open that image is blitted straight to the
//! terminal, repositioned so the player lands in the middle of the game region
//! (the editor takes the rest), and the reposition is recorded so mouse input
//! still maps back to the real frame cells / world squares. The live game is
//! never re-rendered while the overlay is open, so `snapshot/screen.txt` stays
//! the un-altered render and `verify-issues` is unaffected.
//!
//! The reporter flags one *region* per click/drag (a click is a 1x1 region);
//! each region is tinted magenta, numbered, and filed by its world/screen
//! bounds only. The per-square `explain` detail is cheap to re-derive during
//! investigation, so it is not duplicated into the issue. Drawing diffs the
//! desired overlay against the last one, so typing touches only a few cells —
//! no full-pane rewrite, no flicker.
//!
//! Gated behind the default-on `report` feature (which implies `debug-tools`
//! for `Game::explain_screen_cell`).

use std::collections::HashMap;
use std::io::Write;

use euclid::point2;
use rgb::RGB8;
use termion::cursor::Goto;
use termion::event::{Event, Key, MouseButton, MouseEvent};

use terminal_rendering::glyph::Glyph;
use terminal_rendering::*;

use crate::game::snapshot::{create_issue_dir, write_snapshot_to, InputRecord};
use crate::game::Game;
use crate::graphics::hud::{compute_report_layout, report_legend_widget, ReportLayout};
use crate::review_ui::{self, EditorColors, Rect, TextBuffer};
use crate::LogicalTime;
pub use crate::review_ui::Region;

/// Magenta tint blended into a flagged region, so the glyph shows through.
const FLAG_TINT: RGB8 = RGB8::new(255, 0, 255);
const FLAG_TINT_STRENGTH: f32 = 0.45;
/// Cyan tint for the live drag preview.
const DRAG_TINT: RGB8 = RGB8::new(0, 255, 255);
const DRAG_TINT_STRENGTH: f32 = 0.45;
/// Yellow tint for the keyboard marking cursor.
const CURSOR_TINT: RGB8 = RGB8::new(255, 255, 0);
const CURSOR_TINT_STRENGTH: f32 = 0.5;
/// Colors of the numbered region labels.
const LABEL_FG: RGB8 = RGB8::new(255, 255, 255);
const LABEL_BG: RGB8 = RGB8::new(160, 0, 160);
/// Editor pane colors.
const EDITOR_BG: RGB8 = RGB8::new(10, 12, 22);
const EDITOR_FG: RGB8 = RGB8::new(214, 218, 232);
const EDITOR_BORDER: RGB8 = RGB8::new(80, 80, 120);
const EDITOR_CURSOR_BG: RGB8 = RGB8::new(150, 150, 60);

/// Editor pane colors (shared widget), themed for the overlay.
const EDITOR_COLORS: EditorColors = EditorColors {
    fg: EDITOR_FG,
    bg: EDITOR_BG,
    border: EDITOR_BORDER,
    cursor_bg: EDITOR_CURSOR_BG,
};

/// Which pane owns keyboard/mouse input.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Focus {
    Marking,
    Editor,
}

/// Work in progress that survives closing and reopening the report overlay.
/// Cleared only by explicit confirmed Clear Draft or a successful submit.
#[derive(Clone, Debug)]
pub struct ReportDraft {
    regions: Vec<Region>,
    buffer: TextBuffer,
    focus: Focus,
}

/// What the driver should do after handling an event.
pub enum ReportAction {
    None,
    Cancel,
    File,
}

/// A live report overlay. Owns the flagged regions, the description buffer,
/// the frozen frame, and the terminal-direct drawing state.
pub struct ReportSession {
    regions: Vec<Region>,
    cursor: ScreenBufferSquare,
    focus: Focus,
    /// Mouse drag anchor/current (world square) while the left button is held.
    drag_anchor: Option<WorldSquare>,
    drag_current: Option<WorldSquare>,
    /// The frozen frame captured on open (`screen_buffer` clone, indexed `[x][y]`).
    frame: Vec<Vec<Glyph>>,
    /// Logical time the frozen frame was drawn at, so a resize can re-render
    /// the frozen world at the same instant.
    draw_time: LogicalTime,
    terminal_width: u16,
    terminal_height: u16,
    layout: ReportLayout,
    editor_rect: Rect,
    buffer: TextBuffer,
    /// Overlay cells from the last draw, diffed against the next so an idle
    /// overlay emits nothing and a keystroke touches only a few cells.
    last: HashMap<(u16, u16), Glyph>,
    dirty: bool,
    /// Two-step guard for the dangerous "discard all work" command.
    confirming_clear: bool,
}

impl ReportSession {
    /// Open over `game`'s current (frozen) frame.
    pub fn open(game: &Game) -> Self {
        Self::open_with_draft(game, None)
    }

    /// Open restoring a previously saved in-progress description/regions.
    pub fn open_with_draft(game: &Game, draft: Option<ReportDraft>) -> Self {
        let screen = &game.graphics().screen;
        let terminal_width = screen.terminal_width;
        let terminal_height = screen.terminal_height;
        let layout = compute_report_layout(
            terminal_width,
            terminal_height,
            game.player_sight_radius(),
            game.hud_enabled(),
        );
        let editor_rect = layout
            .editor
            .map(screen_rect_to_review_rect)
            .unwrap_or(Rect {
                x: 0,
                y: 0,
                width: 0,
                height: 0,
            });
        let cursor = screen.world_square_to_screen_buffer_square(game.player_square());
        let (regions, buffer, focus) = match draft {
            Some(draft) => (draft.regions, draft.buffer, draft.focus),
            None => (Vec::new(), TextBuffer::new(), Focus::Marking),
        };
        ReportSession {
            regions,
            cursor,
            focus,
            drag_anchor: None,
            drag_current: None,
            frame: screen.screen_buffer.clone(),
            draw_time: game.graphics().current_time(),
            terminal_width,
            terminal_height,
            layout,
            editor_rect,
            buffer,
            last: HashMap::new(),
            dirty: true,
            confirming_clear: false,
        }
    }

    pub fn into_draft(self) -> ReportDraft {
        ReportDraft {
            regions: self.regions,
            buffer: self.buffer,
            focus: self.focus,
        }
    }

    pub fn draw_time(&self) -> LogicalTime {
        self.draw_time
    }

    pub fn layout(&self) -> ReportLayout {
        self.layout
    }

    pub fn editor_rect(&self) -> Rect {
        self.editor_rect
    }

    /// Recompute the overlay around the resized screen/frame. The caller must
    /// have already resized the game's terminal and re-rendered the frozen
    /// frame; this keeps the same regions (world bounds), refreshes their
    /// screen bounds, and clears the diff cache for a full repaint.
    pub fn relayout_after_resize(&mut self, game: &Game) {
        let screen = &game.graphics().screen;
        self.terminal_width = screen.terminal_width;
        self.terminal_height = screen.terminal_height;
        self.layout = compute_report_layout(
            self.terminal_width,
            self.terminal_height,
            game.player_sight_radius(),
            game.hud_enabled(),
        );
        self.editor_rect = self.layout
            .editor
            .map(screen_rect_to_review_rect)
            .unwrap_or(Rect {
                x: 0,
                y: 0,
                width: 0,
                height: 0,
            });
        self.frame = screen.screen_buffer.clone();
        self.draw_time = game.graphics().current_time();
        self.cursor = screen.world_square_to_screen_buffer_square(game.player_square());
        for region in &mut self.regions {
            let a = screen.world_square_to_screen_buffer_square(region.world_min);
            let b = screen.world_square_to_screen_buffer_square(region.world_max);
            region.screen_min = ScreenBufferSquare::new(a.x.min(b.x), a.y.min(b.y));
            region.screen_max = ScreenBufferSquare::new(a.x.max(b.x), a.y.max(b.y));
        }
        self.last.clear();
        self.dirty = true;
    }

    pub fn regions(&self) -> &[Region] {
        &self.regions
    }

    pub fn focus(&self) -> Focus {
        self.focus
    }

    /// The description the reporter typed.
    pub fn description(&self) -> String {
        self.buffer.text()
    }

    /// Handle one terminal event. `game` is frozen while the session is open,
    /// so it is only read (for summaries and screen mapping).
    pub fn handle_event(&mut self, game: &Game, event: Event) -> ReportAction {
        self.dirty = true;
        // Global cancel keys work from either focus; `Tab` swaps focus.
        if matches!(
            event,
            Event::Key(Key::Ctrl('p'))
                | Event::Key(Key::Ctrl('c'))
                | Event::Key(Key::Esc)
        ) {
            self.confirming_clear = false;
            return ReportAction::Cancel;
        }
        if matches!(event, Event::Key(Key::Ctrl('s'))) {
            self.confirming_clear = false;
            return ReportAction::File;
        }
        if self.confirming_clear {
            self.confirming_clear = false;
            if matches!(event, Event::Key(Key::Char('y'))) {
                self.regions.clear();
                self.buffer = TextBuffer::new();
                self.focus = Focus::Marking;
            }
            return ReportAction::None;
        }
        if matches!(event, Event::Key(Key::Ctrl('x'))) {
            self.confirming_clear = true;
            return ReportAction::None;
        }
        if let Event::Key(Key::Char('\t')) = event {
            self.focus = match self.focus {
                Focus::Marking => Focus::Editor,
                Focus::Editor => Focus::Marking,
            };
            return ReportAction::None;
        }
        match self.focus {
            Focus::Marking => self.handle_marking(game, event),
            Focus::Editor => self.handle_editor(event),
        }
    }

    fn handle_editor(&mut self, event: Event) -> ReportAction {
        review_ui::edit_buffer(&mut self.buffer, &event);
        ReportAction::None
    }

    fn handle_marking(&mut self, game: &Game, event: Event) -> ReportAction {
        match event {
            Event::Key(key) => self.handle_marking_key(game, key),
            Event::Mouse(me) => self.handle_marking_mouse(game, me),
            _ => ReportAction::None,
        }
    }

    fn handle_marking_key(&mut self, game: &Game, key: Key) -> ReportAction {
        match key {
            Key::Up | Key::Char('k') => self.move_cursor(0, -1),
            Key::Down | Key::Char('j') => self.move_cursor(0, 1),
            Key::Left | Key::Char('h') => self.move_cursor(-1, 0),
            Key::Right | Key::Char('l') => self.move_cursor(1, 0),
            Key::Char(' ') => self.toggle_flag_at_cursor(game),
            Key::Char('c') => self.regions.clear(),
            Key::Char('\n') | Key::Char('\r') => return ReportAction::File,
            _ => {}
        }
        ReportAction::None
    }

    fn handle_marking_mouse(&mut self, game: &Game, me: MouseEvent) -> ReportAction {
        match me {
            MouseEvent::Press(MouseButton::Left, term_x, term_y) => {
                let pos = ScreenBufferCharacterSquare::new(term_x.saturating_sub(1) as i32, term_y.saturating_sub(1) as i32);
                if self.editor_rect.contains(pos.x as u16, pos.y as u16) {
                    self.focus = Focus::Editor;
                    return ReportAction::None;
                }
                if !self.term_in_game_region(term_x, term_y) {
                    return ReportAction::None;
                }
                let world = self.term_to_world(game, term_x, term_y);
                self.cursor = self.term_to_screen_square(term_x, term_y);
                self.drag_anchor = Some(world);
                self.drag_current = Some(world);
            }
            MouseEvent::Hold(term_x, term_y) => {
                if self.drag_anchor.is_none() || !self.term_in_game_region(term_x, term_y) {
                    return ReportAction::None;
                }
                self.drag_current = Some(self.term_to_world(game, term_x, term_y));
            }
            MouseEvent::Release(term_x, term_y) => {
                let end = if self.term_in_game_region(term_x, term_y) {
                    self.term_to_world(game, term_x, term_y)
                } else {
                    self.drag_current.unwrap_or_else(|| self.drag_anchor.unwrap_or(game.player_square()))
                };
                if let Some(start) = self.drag_anchor.take() {
                    if start == end {
                        self.toggle_square(game, start);
                    } else {
                        self.add_region(game, start, end);
                    }
                }
                self.drag_current = None;
            }
            _ => {}
        }
        ReportAction::None
    }

    fn move_cursor(&mut self, dx: i32, dy: i32) {
        let vp = self.layout.viewport;
        let min_x = vp.x.div_euclid(2);
        let max_x = (vp.right() - 1).div_euclid(2).max(min_x);
        let min_y = vp.y;
        let max_y = (vp.bottom() - 1).max(min_y);
        self.cursor = ScreenBufferSquare::new(
            (self.cursor.x + dx).clamp(min_x, max_x),
            (self.cursor.y + dy).clamp(min_y, max_y),
        );
    }

    /// A terminal character cell (0-indexed) from a frame screen square.
    fn screen_square_to_term(&self, square: ScreenBufferSquare) -> (i32, i32) {
        (square.x * 2, square.y)
    }

    /// The frame screen square under a terminal cell, clamped to the viewport.
    fn term_to_screen_square(&self, term_x: u16, term_y: u16) -> ScreenBufferSquare {
        let vp = self.layout.viewport;
        let cx = (term_x.saturating_sub(1) as i32).clamp(vp.x, vp.right() - 1);
        let cy = (term_y.saturating_sub(1) as i32).clamp(vp.y, vp.bottom() - 1);
        ScreenBufferSquare::new(cx.div_euclid(2), cy)
    }

    fn term_to_world(&self, game: &Game, term_x: u16, term_y: u16) -> WorldSquare {
        game.graphics()
            .screen
            .screen_buffer_square_to_world_square(self.term_to_screen_square(term_x, term_y))
    }

    fn term_in_game_region(&self, term_x: u16, term_y: u16) -> bool {
        let pos = point2(term_x.saturating_sub(1) as i32, term_y.saturating_sub(1) as i32);
        self.layout.viewport.contains(pos)
    }

    fn toggle_flag_at_cursor(&mut self, game: &Game) {
        let square = game
            .graphics()
            .screen
            .screen_buffer_square_to_world_square(self.cursor);
        self.toggle_square(game, square);
    }

    /// A click toggles the region containing `world_square`: remove it if it is
    /// already marked, otherwise add a 1x1 region.
    fn toggle_square(&mut self, game: &Game, world_square: WorldSquare) {
        if let Some(index) = self.regions.iter().position(|region| region.contains(world_square)) {
            self.regions.remove(index);
            return;
        }
        self.add_region(game, world_square, world_square);
    }

    /// Add one region spanning the inclusive world-square box `a`..`b`. Only
    /// the world/screen bounds are recorded (issue 0021, revised: per-square
    /// `explain` detail is not duplicated into the issue).
    fn add_region(&mut self, game: &Game, a: WorldSquare, b: WorldSquare) {
        let world_min = WorldSquare::new(a.x.min(b.x), a.y.min(b.y));
        let world_max = WorldSquare::new(a.x.max(b.x), a.y.max(b.y));
        let screen = &game.graphics().screen;
        let corner_a = screen.world_square_to_screen_buffer_square(world_min);
        let corner_b = screen.world_square_to_screen_buffer_square(world_max);
        let screen_min = ScreenBufferSquare::new(
            corner_a.x.min(corner_b.x),
            corner_a.y.min(corner_b.y),
        );
        let screen_max = ScreenBufferSquare::new(
            corner_a.x.max(corner_b.x),
            corner_a.y.max(corner_b.y),
        );
        self.regions.push(Region {
            world_min,
            world_max,
            screen_min,
            screen_max,
        });
    }

    /// Draw the overlay straight to the terminal. No-op when nothing changed.
    pub fn draw(&mut self, game: &Game, writer: &mut dyn Write) {
        if !self.dirty {
            return;
        }
        self.dirty = false;

        // The full desired frame (background + overlay). Because it covers every
        // terminal cell, cells the previous draw touched but the new one does
        // not are restored simply by diffing against `last`.
        let desired = self.build_overlay(game);

        for (&(cx, cy), &glyph) in desired.iter() {
            if self.last.get(&(cx, cy)) != Some(&glyph) {
                let _ = write!(writer, "{}{}", Goto(cx + 1, cy + 1), glyph);
            }
        }

        self.last = desired;
        let _ = writer.flush();
    }

    /// Build every terminal cell for the current overlay state.
    fn build_overlay(&self, game: &Game) -> HashMap<(u16, u16), Glyph> {
        let mut cells: HashMap<(u16, u16), Glyph> = HashMap::new();

        // Frozen frame at its original coordinates, so the viewport and
        // snapshot/flag coordinates stay consistent.
        for cy in 0..self.terminal_height {
            for cx in 0..self.terminal_width {
                cells.insert(
                    (cx, cy),
                    self.frame_glyph_at(cx, cy).unwrap_or_else(review_ui::blank_glyph),
                );
            }
        }

        // Committed regions, tinted so the glyph shows through.
        for region in &self.regions {
            for sy in region.screen_min.y..=region.screen_max.y {
                for sx in region.screen_min.x..=region.screen_max.x {
                    self.tint_square(
                        &mut cells,
                        ScreenBufferSquare::new(sx, sy),
                        FLAG_TINT,
                        FLAG_TINT_STRENGTH,
                    );
                }
            }
        }

        // Live drag: tentatively tint the box and label it as the next region.
        if let (Some(anchor), Some(current)) = (self.drag_anchor, self.drag_current) {
            let screen = &game.graphics().screen;
            for screen_square in review_ui::world_box_screen_squares(screen, anchor, current) {
                self.tint_square(
                    &mut cells,
                    screen_square,
                    DRAG_TINT,
                    DRAG_TINT_STRENGTH,
                );
            }
        }

        // Keyboard cursor (marking focus only).
        if self.focus == Focus::Marking {
            self.tint_square(&mut cells, self.cursor, CURSOR_TINT, CURSOR_TINT_STRENGTH);
        }

        // Numbered labels, one per region; the drag preview is numbered next.
        for (index, region) in self.regions.iter().enumerate() {
            self.draw_label(&mut cells, region.screen_min, index + 1);
        }
        if let (Some(anchor), Some(current)) = (self.drag_anchor, self.drag_current) {
            if anchor != current {
                let screen = &game.graphics().screen;
                let a = screen.world_square_to_screen_buffer_square(anchor);
                let b = screen.world_square_to_screen_buffer_square(current);
                let top_left = ScreenBufferSquare::new(a.x.min(b.x), a.y.min(b.y));
                self.draw_label(&mut cells, top_left, self.regions.len() + 1);
            }
        }

        // High-level HUD widget replaces the frozen gameplay legend in place;
        // its opaque background clears the old legend contents.
        if let Some(legend_rect) = self.layout.legend {
            report_legend_widget(
                legend_rect,
                self.focus == Focus::Editor,
                self.regions.len(),
                self.confirming_clear,
            )
            .draw(&mut cells);
        }
        // Editor last, placed in free space outside viewport and legend.
        self.editor_cells(&mut cells);

        cells
    }

    /// The frozen-frame glyph at a terminal cell, if the frame covers it.
    fn frame_glyph_at(&self, cx: u16, cy: u16) -> Option<Glyph> {
        review_ui::glyph_at(&self.frame, cx as i32, cy as i32)
    }

    /// Blend `color` into a square's two character cells, if present.
    fn tint_square(
        &self,
        cells: &mut HashMap<(u16, u16), Glyph>,
        square: ScreenBufferSquare,
        color: RGB8,
        strength: f32,
    ) {
        let (tx, ty) = self.screen_square_to_term(square);
        for cx in [tx, tx + 1] {
            if cx < 0 || ty < 0 {
                continue;
            }
            if let Some(glyph) = cells.get_mut(&(cx as u16, ty as u16)) {
                *glyph = review_ui::tint_glyph(*glyph, color, strength);
            }
        }
    }

    /// Draw a region's 1-based number one row above its top-left corner,
    /// clamped to the top edge and clipped out of the editor.
    fn draw_label(
        &self,
        cells: &mut HashMap<(u16, u16), Glyph>,
        top_left: ScreenBufferSquare,
        index: usize,
    ) {
        let (tx, ty) = self.screen_square_to_term(top_left);
        let vp = self.layout.viewport;
        let row = ty - 1;
        if row < vp.y || row >= vp.bottom() {
            return;
        }
        let mut x = tx;
        for character in index.to_string().chars() {
            let pos = point2(x, row);
            if !vp.contains(pos) {
                break;
            }
            cells.insert((x as u16, row as u16), Glyph::new(character, LABEL_FG, LABEL_BG));
            x += 1;
        }
    }

    fn editor_cells(&self, cells: &mut HashMap<(u16, u16), Glyph>) {
        if self.editor_rect.width < 2 || self.editor_rect.height < 2 {
            return;
        }
        let title = if self.focus == Focus::Editor {
            " description (^S submit) "
        } else {
            " description "
        };
        review_ui::draw_editor_pane(
            cells,
            self.editor_rect,
            &self.buffer,
            title,
            EDITOR_COLORS,
        );
    }
}

fn screen_rect_to_review_rect(rect: ScreenRect) -> Rect {
    Rect {
        x: rect.x.max(0) as u16,
        y: rect.y.max(0) as u16,
        width: rect.width.max(0) as u16,
        height: rect.height.max(0) as u16,
    }
}

/// File the issue: create the numbered dir, write the snapshot (with the
/// un-altered screen), then wrap the typed description and the flagged regions
/// into `issue.md` and `flags.json`.
pub fn finish_issue(
    game: &Game,
    input_history: &[InputRecord],
    map_name: Option<&str>,
    session: &ReportSession,
) -> Result<std::path::PathBuf, String> {
    let dir = create_issue_dir()?;
    write_snapshot_to(&dir.join("snapshot"), game, input_history, map_name);

    let note = render_issue_markdown(
        issue_number_of(&dir),
        map_name.unwrap_or(crate::DEFAULT_MAP_NAME),
        &session.description(),
        session.regions(),
    );
    std::fs::write(dir.join("issue.md"), note)
        .map_err(|error| format!("could not write issue.md: {error}"))?;
    std::fs::write(dir.join("flags.json"), flags_json(session.regions()))
        .map_err(|error| format!("could not write flags.json: {error}"))?;
    eprintln!("Filed issue at {}", dir.display());
    Ok(dir)
}

fn issue_number_of(dir: &std::path::Path) -> u32 {
    dir.file_name()
        .and_then(|name| name.to_str())
        .and_then(|name| name.parse().ok())
        .unwrap_or(0)
}

/// Build the issue markdown: template header, the reporter's description, then
/// a compact list of the flagged regions (bounds only — the per-square detail
/// is re-derivable when the issue is investigated).
pub fn render_issue_markdown(
    number: u32,
    map: &str,
    description: &str,
    regions: &[Region],
) -> String {
    let mut out = format!(
        "# Issue {number:04}\n\nMap: {map}\nCaptured: {}\n\n## Description\n\n",
        crate::game::snapshot::today_utc()
    );
    let trimmed = description.trim_end();
    if trimmed.is_empty() {
        out.push_str("(no description)\n");
    } else {
        out.push_str(trimmed);
        out.push('\n');
    }

    out.push_str("\n## Flagged regions\n\n");
    if regions.is_empty() {
        out.push_str("(none)\n");
    } else {
        for (index, region) in regions.iter().enumerate() {
            out.push_str(&format!(
                "{}. world({}, {})..({}, {}) — screen({}, {})..({}, {})\n",
                index + 1,
                region.world_min.x,
                region.world_min.y,
                region.world_max.x,
                region.world_max.y,
                region.screen_min.x,
                region.screen_min.y,
                region.screen_max.x,
                region.screen_max.y,
            ));
        }
    }
    out
}

fn flags_json(regions: &[Region]) -> String {
    let entries: Vec<String> = regions
        .iter()
        .map(|region| {
            format!(
                "  {{\"world\": [[{}, {}], [{}, {}]], \"screen\": [[{}, {}], [{}, {}]]}}",
                region.world_min.x,
                region.world_min.y,
                region.world_max.x,
                region.world_max.y,
                region.screen_min.x,
                region.screen_min.y,
                region.screen_max.x,
                region.screen_max.y,
            )
        })
        .collect();
    format!("[\n{}\n]\n", entries.join(",\n"))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn region(min: (i32, i32), max: (i32, i32)) -> Region {
        Region {
            world_min: WorldSquare::new(min.0, min.1),
            world_max: WorldSquare::new(max.0, max.1),
            screen_min: ScreenBufferSquare::new(min.0, min.1),
            screen_max: ScreenBufferSquare::new(max.0, max.1),
        }
    }

    #[test]
    fn markdown_lists_regions_without_explain_detail() {
        let note = render_issue_markdown(42, "cubes", "the tint is wrong", &[region((4, 8), (5, 9))]);
        assert!(note.starts_with("# Issue 0042\n\nMap: cubes\n"));
        assert!(note.contains("## Description\n\nthe tint is wrong\n"));
        assert!(note.contains("## Flagged regions"));
        assert!(note.contains("1. world(4, 8)..(5, 9) — screen(4, 8)..(5, 9)"));
        assert!(!note.contains("```"), "per-square explain blocks are not duplicated");
    }

    #[test]
    fn markdown_handles_empty_description_and_no_regions() {
        let note = render_issue_markdown(1, "cubes", "   \n", &[]);
        assert!(note.contains("(no description)"));
        assert!(note.contains("(none)"));
    }

    #[test]
    fn flags_json_records_region_bounds() {
        let json = flags_json(&[region((1, 2), (3, 4))]);
        assert!(json.contains("\"world\": [[1, 2], [3, 4]]"));
        assert!(json.contains("\"screen\": [[1, 2], [3, 4]]"));
        assert!(!json.contains("summary"));
    }

    #[test]
    fn text_buffer_edits() {
        let mut buffer = TextBuffer::new();
        for character in "hello".chars() {
            buffer.insert_char(character);
        }
        assert_eq!(buffer.text(), "hello");
        buffer.insert_newline();
        buffer.insert_char('x');
        assert_eq!(buffer.text(), "hello\nx");
        buffer.backspace();
        assert_eq!(buffer.text(), "hello\n");
        buffer.backspace();
        assert_eq!(buffer.text(), "hello");
        buffer.home();
        buffer.delete();
        assert_eq!(buffer.text(), "ello");
    }

    #[test]
    fn session_flags_and_unflags_the_cursor_square() {
        let game = crate::utils_for_tests::set_up_game_with_player();
        let mut session = ReportSession::open(&game);
        assert_eq!(session.focus(), Focus::Marking);
        assert!(session.regions().is_empty());

        session.handle_event(&game, Event::Key(Key::Char(' ')));
        assert_eq!(session.regions().len(), 1, "space marks the cursor square");
        let marked = &session.regions()[0];
        assert_eq!(
            marked.world_min, marked.world_max,
            "a click is a 1x1 region"
        );

        session.handle_event(&game, Event::Key(Key::Char(' ')));
        assert!(session.regions().is_empty(), "space again unmarks it");
    }

    #[test]
    fn editor_focus_types_into_the_description() {
        let game = crate::utils_for_tests::set_up_game_with_player();
        let mut session = ReportSession::open(&game);
        session.handle_event(&game, Event::Key(Key::Char('\t')));
        assert_eq!(session.focus(), Focus::Editor);
        for character in "tint".chars() {
            session.handle_event(&game, Event::Key(Key::Char(character)));
        }
        assert_eq!(session.description(), "tint");
    }

    #[test]
    fn ctrl_s_submits_from_either_focus_and_legend_mentions_submit() {
        let mut game = Game::new(120, 41, crate::LogicalTime::ZERO);
        game.place_player(euclid::point2(15, 10));
        game.set_hud_enabled(true);
        game.draw_headless_now();
        let mut session = ReportSession::open(&game);
        assert!(matches!(
            session.handle_event(&game, Event::Key(Key::Ctrl('s'))),
            ReportAction::File
        ));
        session.handle_event(&game, Event::Key(Key::Char('\t')));
        assert_eq!(session.focus(), Focus::Editor);
        assert!(matches!(
            session.handle_event(&game, Event::Key(Key::Ctrl('s'))),
            ReportAction::File
        ));
        let rect = session.layout().legend.unwrap();
        let rows: Vec<String> = (rect.y..rect.bottom())
            .map(|y| {
                (rect.x..rect.right())
                    .map(|x| {
                        session
                            .build_overlay(&game)
                            .get(&(x as u16, y as u16))
                            .map(|g| g.character)
                            .unwrap_or(' ')
                    })
                    .collect()
            })
            .collect();
        let all = rows.join("\n");
        assert!(all.contains("Submit"), "submit hint missing: {all}");
        assert!(all.contains("Ctrl-S"));
    }

    #[test]
    fn clear_draft_requires_ctrl_x_then_confirmation() {
        let game = crate::utils_for_tests::set_up_game_with_player();
        let mut session = ReportSession::open(&game);
        session.handle_event(&game, Event::Key(Key::Char(' ')));
        session.handle_event(&game, Event::Key(Key::Char('\t')));
        for c in "keep".chars() {
            session.handle_event(&game, Event::Key(Key::Char(c)));
        }
        assert_eq!(session.regions().len(), 1);
        assert_eq!(session.description(), "keep");

        // First Ctrl-X arms the guard; any non-y key cancels it.
        session.handle_event(&game, Event::Key(Key::Ctrl('x')));
        session.handle_event(&game, Event::Key(Key::Char('n')));
        assert_eq!(session.regions().len(), 1);
        assert_eq!(session.description(), "keep");

        session.handle_event(&game, Event::Key(Key::Ctrl('x')));
        session.handle_event(&game, Event::Key(Key::Char('y')));
        assert!(session.regions().is_empty());
        assert_eq!(session.description(), "");
    }

    #[test]
    fn draft_round_trips_through_close_and_reopen() {
        let mut game = Game::new(120, 41, crate::LogicalTime::ZERO);
        game.place_player(euclid::point2(15, 10));
        game.set_hud_enabled(true);
        game.draw_headless_now();
        let mut session = ReportSession::open(&game);
        session.handle_event(&game, Event::Key(Key::Char(' ')));
        session.handle_event(&game, Event::Key(Key::Char('\t')));
        for c in "still here".chars() {
            session.handle_event(&game, Event::Key(Key::Char(c)));
        }
        let draft = session.into_draft();
        let reopened = ReportSession::open_with_draft(&game, Some(draft));
        assert_eq!(reopened.description(), "still here");
        assert_eq!(reopened.regions().len(), 1);
        assert_eq!(reopened.focus(), Focus::Editor);
    }

    #[test]
    fn tab_swaps_focus_and_ctrl_p_cancels() {
        let game = crate::utils_for_tests::set_up_game_with_player();
        let mut session = ReportSession::open(&game);
        session.handle_event(&game, Event::Key(Key::Char('\t')));
        assert_eq!(session.focus(), Focus::Editor);
        session.handle_event(&game, Event::Key(Key::Char('\t')));
        assert_eq!(session.focus(), Focus::Marking);
        assert!(matches!(
            session.handle_event(&game, Event::Key(Key::Ctrl('p'))),
            ReportAction::Cancel
        ));
    }

    #[test]
    fn session_reports_cancel_and_file_actions() {
        let game = crate::utils_for_tests::set_up_game_with_player();
        let mut session = ReportSession::open(&game);
        assert!(matches!(
            session.handle_event(&game, Event::Key(Key::Ctrl('p'))),
            ReportAction::Cancel
        ));
        assert!(matches!(
            session.handle_event(&game, Event::Key(Key::Char('\n'))),
            ReportAction::File
        ));
    }

    #[test]
    fn escape_and_ctrl_c_cancel_from_either_focus() {
        let game = crate::utils_for_tests::set_up_game_with_player();
        let mut session = ReportSession::open(&game);
        assert!(matches!(
            session.handle_event(&game, Event::Key(Key::Esc)),
            ReportAction::Cancel
        ));

        session.handle_event(&game, Event::Key(Key::Char('\t')));
        assert_eq!(session.focus(), Focus::Editor);
        assert!(matches!(
            session.handle_event(&game, Event::Key(Key::Esc)),
            ReportAction::Cancel
        ));
        assert!(matches!(
            session.handle_event(&game, Event::Key(Key::Ctrl('c'))),
            ReportAction::Cancel
        ));
    }

    #[test]
    fn report_relayouts_after_terminal_resize_and_keeps_regions() {
        let mut game = Game::new(120, 41, crate::LogicalTime::ZERO);
        game.place_player(euclid::point2(15, 10));
        game.set_hud_enabled(true);
        game.draw_headless_now();
        let mut session = ReportSession::open(&game);
        session.handle_event(&game, Event::Key(Key::Char(' ')));
        assert_eq!(session.regions().len(), 1);

        game.resize_terminal(80, 50);
        let draw_time = session.draw_time();
        let mut no_writer: Option<Box<dyn std::io::Write>> = None;
        game.draw(&mut no_writer, draw_time);
        session.relayout_after_resize(&game);

        let layout = session.layout();
        assert_eq!(layout.viewport, game.hud_layout().viewport);
        let editor = session.editor_rect();
        assert!(editor.width >= 2 && editor.height >= 2);
        assert_eq!(session.regions().len(), 1, "world regions survive resize");
        let cells = session.build_overlay(&game);
        assert!(!cells.is_empty());
    }

    #[test]
    fn session_draw_is_dirty_gated() {
        let game = crate::utils_for_tests::set_up_game_with_player();
        let mut session = ReportSession::open(&game);
        let mut first: Vec<u8> = Vec::new();
        session.draw(&game, &mut first);
        assert!(!first.is_empty(), "the opening draw writes glyphs");

        let mut idle: Vec<u8> = Vec::new();
        session.draw(&game, &mut idle);
        assert!(idle.is_empty(), "an idle overlay emits nothing");
    }

    #[test]
    fn report_layout_preserves_the_game_viewport_and_fits_the_editor_outside() {
        let mut game = Game::new(120, 41, crate::LogicalTime::ZERO);
        game.place_player(euclid::point2(15, 10));
        game.set_player_sight_radius(24);
        game.set_hud_enabled(true);
        game.draw_headless_now();
        let before = game.hud_layout();
        let session = ReportSession::open(&game);
        let layout = session.layout();
        assert_eq!(layout.viewport, before.viewport, "viewport must not resize/move");
        assert_eq!(layout.legend, before.legend, "legend keeps its slot");
        let editor = layout.editor.expect("free editor rect");
        let editor_u16 = session.editor_rect();
        assert_eq!(editor_u16.x as i32, editor.x);
        assert_eq!(editor_u16.y as i32, editor.y);
        assert!(editor.width >= 20 && editor.height >= 4);
        // The editor is outside both the viewport and legend.
        assert!(editor.x >= layout.viewport.right() || editor.right() <= layout.viewport.x
            || editor.y >= layout.viewport.bottom() || editor.bottom() <= layout.viewport.y);
        if let Some(legend) = layout.legend {
            assert!(editor.x >= legend.right() || editor.right() <= legend.x
                || editor.y >= legend.bottom() || editor.bottom() <= legend.y);
        }
    }

    #[test]
    fn report_legend_updates_hotkeys_with_focus() {
        let mut game = Game::new(120, 41, crate::LogicalTime::ZERO);
        game.place_player(euclid::point2(15, 10));
        game.set_hud_enabled(true);
        game.draw_headless_now();
        let mut session = ReportSession::open(&game);
        let rect = session.layout().legend.unwrap();
        let text_for = |session: &ReportSession| -> String {
            let cells = session.build_overlay(&game);
            (rect.x..rect.right())
                .map(|x| cells[&(x as u16, (rect.y + 1) as u16)].character)
                .collect()
        };
        let marking = text_for(&session);
        assert!(marking.contains("Report [MARK]"));
        session.handle_event(&game, Event::Key(Key::Char('\t')));
        let editing = text_for(&session);
        assert!(editing.contains("Report [EDIT]"));
    }

    #[test]
    fn tint_keeps_the_character_and_blends_colors() {
        let original = Glyph::new('X', RGB8::new(0, 0, 0), RGB8::new(0, 0, 0));
        let tinted = review_ui::tint_glyph(original, FLAG_TINT, FLAG_TINT_STRENGTH);
        assert_eq!(tinted.character, 'X', "the underlying glyph still shows");
        assert!(tinted.fg_color.r > 0 && tinted.fg_color.b > 0, "blended toward magenta");
        assert!(!tinted.bg_transparent, "the tint is visible");
    }

    #[test]
    fn mouse_maps_back_through_the_frame_offset() {
        let game = crate::utils_for_tests::set_up_game_with_player();
        let session = ReportSession::open(&game);
        let player_square = game.player_square();
        let screen_square = game
            .graphics()
            .screen
            .world_square_to_screen_buffer_square(player_square);
        let (tx, ty) = session.screen_square_to_term(screen_square);
        // Terminal coordinates are 1-indexed.
        let world = session.term_to_world(&game, (tx + 1) as u16, (ty + 1) as u16);
        assert_eq!(world, player_square, "the offset round-trips mouse input");
    }

    #[test]
    fn drag_creates_one_region_with_world_bounds() {
        let game = crate::utils_for_tests::set_up_game_with_player();
        let mut session = ReportSession::open(&game);
        session.add_region(&game, WorldSquare::new(0, 0), WorldSquare::new(2, 1));
        assert_eq!(session.regions().len(), 1, "a drag is a single region");
        let region = &session.regions()[0];
        assert_eq!(region.world_min, WorldSquare::new(0, 0));
        assert_eq!(region.world_max, WorldSquare::new(2, 1));
    }

    #[test]
    fn diff_draw_only_writes_changed_cells() {
        let game = crate::utils_for_tests::set_up_game_with_player();
        let mut session = ReportSession::open(&game);
        let mut opening: Vec<u8> = Vec::new();
        session.draw(&game, &mut opening);

        // Marking the cursor square changes only its two cells; the diff must
        // emit far less than the opening full-screen draw.
        session.handle_event(&game, Event::Key(Key::Char(' ')));
        let mut marked: Vec<u8> = Vec::new();
        session.draw(&game, &mut marked);
        assert!(!marked.is_empty());
        assert!(
            marked.len() < opening.len(),
            "a mark diff ({}) should be smaller than the full draw ({})",
            marked.len(),
            opening.len()
        );
    }

    #[test]
    fn labels_sit_one_row_above_a_region() {
        let game = crate::utils_for_tests::set_up_game_with_player();
        let session = ReportSession::open(&game);
        let mut cells: HashMap<(u16, u16), Glyph> = HashMap::new();
        let top_left = ScreenBufferSquare::new(4, 4);
        session.draw_label(&mut cells, top_left, 3);
        let (tx, ty) = session.screen_square_to_term(top_left);
        let label = cells.get(&(tx as u16, (ty - 1) as u16));
        assert_eq!(label.map(|glyph| glyph.character), Some('3'));
    }
}

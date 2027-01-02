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

use crate::game::snapshot::{create_snapshot_dir, write_snapshot_to, InputRecord};
use crate::game::Game;
use crate::graphics::hud::{
    compute_report_layout, draw_status_toast, report_legend_widget, HudWidget, ReportLayout,
    ReportPrompt,
};
use crate::review_ui::{
    self, EditorColors, Rect, TextBuffer, REGION_DRAG_TINT as DRAG_TINT,
    REGION_DRAG_TINT_STRENGTH as DRAG_TINT_STRENGTH, REGION_FLAG_TINT as FLAG_TINT,
    REGION_FLAG_TINT_STRENGTH as FLAG_TINT_STRENGTH, REGION_LABEL_BG as LABEL_BG,
    REGION_LABEL_FG as LABEL_FG, REGION_SELECTED_LABEL_BG as SELECTED_LABEL_BG,
    REGION_SELECTED_LABEL_FG as SELECTED_LABEL_FG, REGION_SELECTED_TINT as SELECTED_TINT,
    REGION_SELECTED_TINT_STRENGTH as SELECTED_TINT_STRENGTH,
};
use crate::LogicalTime;
pub use crate::review_ui::Region;

// Region tint and label styles live in `review_ui` so the in-game report
// overlay and the standalone issue reviewer render regions the same way.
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

/// Work in progress that survives closing and reopening the report overlay.
/// Cleared only by explicit confirmed Clear Draft or a successful submit.
#[derive(Clone, Debug)]
pub struct ReportDraft {
    regions: Vec<Region>,
    next_region_number: u32,
    buffer: TextBuffer,
}

/// What the driver should do after handling an event.
pub enum ReportAction {
    None,
    Cancel,
    File,
}

#[derive(Clone, Copy, Debug)]
enum RegionDrag {
    Create {
        anchor: WorldSquare,
        current: WorldSquare,
    },
    Move {
        index: usize,
        grab: WorldSquare,
        original_min: WorldSquare,
        original_max: WorldSquare,
    },
    Resize {
        index: usize,
        min_x: bool,
        max_x: bool,
        min_y: bool,
        max_y: bool,
        original_min: WorldSquare,
        original_max: WorldSquare,
    },
}

/// A live report overlay. Owns the flagged regions, the description buffer,
/// the frozen frame, and the terminal-direct drawing state.
pub struct ReportSession {
    regions: Vec<Region>,
    next_region_number: u32,
    selected_region: Option<usize>,
    drag: Option<RegionDrag>,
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
    /// Two-step guard for dangerous clear commands.
    pending_prompt: Option<ReportPrompt>,
    /// Whether this session restored an existing draft on open.
    draft_restored: bool,
    /// In-overlay message (e.g. submit failure) kept visible until next input.
    status_message: Option<String>,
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
        let draft_restored = draft
            .as_ref()
            .is_some_and(|draft| !draft.regions.is_empty() || !draft.buffer.text().is_empty());
        let (regions, next_region_number, buffer) = match draft {
            Some(draft) => (draft.regions, draft.next_region_number, draft.buffer),
            None => (Vec::new(), 1, TextBuffer::new()),
        };
        ReportSession {
            regions,
            next_region_number,
            selected_region: None,
            drag: None,
            frame: screen.screen_buffer.clone(),
            draw_time: game.graphics().current_time(),
            terminal_width,
            terminal_height,
            layout,
            editor_rect,
            buffer,
            last: HashMap::new(),
            dirty: true,
            pending_prompt: None,
            draft_restored,
            status_message: None,
        }
    }

    pub fn set_status_message(&mut self, message: impl Into<String>) {
        self.status_message = Some(message.into());
        self.dirty = true;
    }

    pub fn into_draft(self) -> ReportDraft {
        ReportDraft {
            regions: self.regions,
            next_region_number: self.next_region_number,
            buffer: self.buffer,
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

    pub fn selected_region(&self) -> Option<usize> {
        self.selected_region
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
        self.drag = None;
        for region in &mut self.regions {
            refresh_region_screen_bounds(region, screen);
        }
        self.last.clear();
        self.dirty = true;
    }

    pub fn regions(&self) -> &[Region] {
        &self.regions
    }

    /// The description the reporter typed.
    pub fn description(&self) -> String {
        self.buffer.text()
    }

    fn legend_widget(&self) -> Option<HudWidget> {
        self.layout.legend.map(|rect| {
            report_legend_widget(
                rect,
                self.regions.len(),
                self.pending_prompt,
                self.draft_restored,
            )
        })
    }

    fn legend_action_at(&self, pos: ScreenBufferCharacterSquare) -> Option<String> {
        self.legend_widget()
            .and_then(|widget| widget.action_at(pos).map(str::to_owned))
    }

    /// Handle one terminal event. `game` is frozen while the session is open,
    /// so it is only read (for summaries and screen mapping).
    pub fn handle_event(&mut self, game: &Game, event: Event) -> ReportAction {
        self.dirty = true;
        self.status_message = None;
        if let Some(prompt) = self.pending_prompt {
            match event {
                Event::Key(Key::Char('y')) => {
                    self.perform_prompt(prompt);
                    self.pending_prompt = None;
                }
                Event::Key(Key::Char('n')) | Event::Key(Key::Esc) => {
                    self.pending_prompt = None;
                }
                Event::Key(Key::Ctrl('c')) | Event::Key(Key::Ctrl('p')) => {
                    self.pending_prompt = None;
                    return ReportAction::Cancel;
                }
                Event::Mouse(me) => return self.handle_prompt_mouse(me),
                _ => {}
            }
            return ReportAction::None;
        }
        match event {
            Event::Key(Key::Ctrl('p'))
            | Event::Key(Key::Ctrl('c'))
            | Event::Key(Key::Esc) => return ReportAction::Cancel,
            Event::Key(Key::Ctrl('s')) => return ReportAction::File,
            Event::Key(Key::Ctrl('x')) => {
                self.pending_prompt = Some(ReportPrompt::ClearDraft);
                return ReportAction::None;
            }
            Event::Key(Key::Ctrl('f')) => {
                if !self.regions.is_empty() {
                    self.pending_prompt = Some(ReportPrompt::ClearFlags);
                }
                return ReportAction::None;
            }
            Event::Key(Key::Ctrl('d')) => {
                self.delete_selected_region();
                return ReportAction::None;
            }
            Event::Mouse(me) => return self.handle_mouse(game, me),
            other => {
                self.handle_editor_key(other);
                return ReportAction::None;
            }
        }
    }

    fn handle_prompt_mouse(&mut self, me: MouseEvent) -> ReportAction {
        if let MouseEvent::Press(MouseButton::Left, term_x, term_y) = me {
            let pos = ScreenBufferCharacterSquare::new(
                term_x.saturating_sub(1) as i32,
                term_y.saturating_sub(1) as i32,
            );
            if let Some(action) = self.legend_action_at(pos) {
                return self.handle_legend_action(&action);
            }
        }
        ReportAction::None
    }

    fn handle_legend_action(&mut self, action: &str) -> ReportAction {
        match action {
            "submit" => return ReportAction::File,
            "cancel" => return ReportAction::Cancel,
            "delete_selected" => self.delete_selected_region(),
            "clear_flags" => {
                if !self.regions.is_empty() {
                    self.pending_prompt = Some(ReportPrompt::ClearFlags);
                }
            }
            "clear_draft" => self.pending_prompt = Some(ReportPrompt::ClearDraft),
            "confirm_yes" => {
                if let Some(prompt) = self.pending_prompt.take() {
                    self.perform_prompt(prompt);
                }
            }
            "confirm_no" => self.pending_prompt = None,
            _ => {}
        }
        ReportAction::None
    }

    fn perform_prompt(&mut self, prompt: ReportPrompt) {
        match prompt {
            ReportPrompt::ClearDraft => {
                self.clear_regions();
                self.buffer = TextBuffer::new();
                self.draft_restored = false;
            }
            ReportPrompt::ClearFlags => self.clear_regions(),
        }
    }

    fn clear_regions(&mut self) {
        self.regions.clear();
        self.selected_region = None;
        self.drag = None;
    }

    fn handle_editor_key(&mut self, event: Event) {
        let inner_width = self.editor_rect.width.saturating_sub(2) as usize;
        review_ui::edit_buffer_with_width(&mut self.buffer, &event, Some(inner_width));
    }

    fn handle_editor_click(&mut self, pos: ScreenBufferCharacterSquare) {
        let inner = self.editor_rect.inner();
        if pos.x < inner.x as i32
            || pos.x >= (inner.x + inner.width) as i32
            || pos.y < inner.y as i32
            || pos.y >= (inner.y + inner.height) as i32
        {
            return;
        }
        let col = (pos.x - inner.x as i32) as usize;
        let row = (pos.y - inner.y as i32) as usize;
        review_ui::editor_click_cursor(
            &mut self.buffer,
            inner.width as usize,
            inner.height as usize,
            col,
            row,
        );
    }

    fn handle_mouse(&mut self, game: &Game, me: MouseEvent) -> ReportAction {
        let term_pos = |term_x: u16, term_y: u16| {
            ScreenBufferCharacterSquare::new(
                term_x.saturating_sub(1) as i32,
                term_y.saturating_sub(1) as i32,
            )
        };
        match me {
            MouseEvent::Press(MouseButton::Left, term_x, term_y) => {
                let pos = term_pos(term_x, term_y);
                if self.layout.legend.is_some_and(|rect| rect.contains(pos)) {
                    if let Some(action) = self.legend_action_at(pos) {
                        return self.handle_legend_action(&action);
                    }
                    return ReportAction::None;
                }
                if self.editor_rect.contains(pos.x as u16, pos.y as u16) {
                    self.handle_editor_click(pos);
                    return ReportAction::None;
                }
                if self.layout.viewport.contains(pos) {
                    self.handle_viewport_press(game, pos);
                }
                ReportAction::None
            }
            MouseEvent::Press(MouseButton::Right, term_x, term_y) => {
                let pos = term_pos(term_x, term_y);
                if self.layout.viewport.contains(pos) {
                    let world = world_at_term_pos(game, term_x, term_y, self.layout.viewport);
                    if let Some(world) = world {
                        self.delete_region_at_world(world);
                    }
                }
                ReportAction::None
            }
            MouseEvent::Hold(term_x, term_y) => {
                self.update_drag(game, term_x, term_y);
                ReportAction::None
            }
            MouseEvent::Release(term_x, term_y) => {
                self.finish_drag(game, term_x, term_y);
                ReportAction::None
            }
            _ => ReportAction::None,
        }
    }

    fn handle_viewport_press(&mut self, game: &Game, pos: ScreenBufferCharacterSquare) {
        let Some(world) = world_at_term_pos(
            game,
            (pos.x + 1) as u16,
            (pos.y + 1) as u16,
            self.layout.viewport,
        ) else {
            return;
        };
        if let Some(index) = self
            .regions
            .iter()
            .rposition(|region| region.contains(world))
        {
            self.selected_region = Some(index);
            let (original_min, original_max) = {
                let region = &self.regions[index];
                (region.world_min, region.world_max)
            };
            let width = original_max.x - original_min.x + 1;
            let height = original_max.y - original_min.y + 1;
            let right_char = pos.x.rem_euclid(2) == 1;
            if width == 1 && height == 1 {
                if right_char {
                    self.drag = Some(RegionDrag::Resize {
                        index,
                        min_x: false,
                        max_x: true,
                        min_y: false,
                        max_y: true,
                        original_min,
                        original_max,
                    });
                } else {
                    self.drag = Some(RegionDrag::Move {
                        index,
                        grab: world,
                        original_min,
                        original_max,
                    });
                }
                return;
            }
            let mut min_x = world.x == original_min.x && width >= 2;
            let mut max_x = world.x == original_max.x && width >= 2;
            if width == 1 {
                min_x = !right_char;
                max_x = right_char;
            }
            let mut min_y = world.y == original_min.y && height >= 2;
            let mut max_y = world.y == original_max.y && height >= 2;
            if height == 1 && width >= 2 && (min_x || max_x) {
                // Keep x-edge resizing; vertical edges are indistinguishable in
                // a one-row region, so leave y alone unless it has height.
                min_y = false;
                max_y = false;
            }
            if min_x || max_x || min_y || max_y {
                self.drag = Some(RegionDrag::Resize {
                    index,
                    min_x,
                    max_x,
                    min_y,
                    max_y,
                    original_min,
                    original_max,
                });
            } else {
                self.drag = Some(RegionDrag::Move {
                    index,
                    grab: world,
                    original_min,
                    original_max,
                });
            }
        } else {
            self.selected_region = None;
            self.drag = Some(RegionDrag::Create {
                anchor: world,
                current: world,
            });
        }
    }

    fn update_drag(&mut self, game: &Game, term_x: u16, term_y: u16) {
        let Some(drag) = self.drag else {
            return;
        };
        let pos = ScreenBufferCharacterSquare::new(
            term_x.saturating_sub(1) as i32,
            term_y.saturating_sub(1) as i32,
        );
        if drag_is_create(self.drag)
            && !self.layout.viewport.contains(pos)
        {
            return;
        }
        let Some(world) = world_at_term_pos(game, term_x, term_y, self.layout.viewport) else {
            return;
        };
        let screen = &game.graphics().screen;
        match drag {
            RegionDrag::Create { anchor, .. } => {
                self.drag = Some(RegionDrag::Create {
                    anchor,
                    current: world,
                });
            }
            RegionDrag::Move {
                index,
                grab,
                original_min,
                original_max,
            } => {
                let delta = world - grab;
                let new_min = WorldSquare::new(
                    original_min.x + delta.x,
                    original_min.y + delta.y,
                );
                let new_max = WorldSquare::new(
                    original_max.x + delta.x,
                    original_max.y + delta.y,
                );
                if let Some(region) = self.regions.get_mut(index) {
                    region.world_min = new_min;
                    region.world_max = new_max;
                    refresh_region_screen_bounds(region, screen);
                }
            }
            RegionDrag::Resize {
                index,
                min_x,
                max_x,
                min_y,
                max_y,
                original_min,
                original_max,
            } => {
                let mut new_min = original_min;
                let mut new_max = original_max;
                if min_x {
                    new_min.x = world.x.min(original_max.x);
                }
                if max_x {
                    new_max.x = world.x.max(original_min.x);
                }
                if min_y {
                    new_min.y = world.y.min(original_max.y);
                }
                if max_y {
                    new_max.y = world.y.max(original_min.y);
                }
                if let Some(region) = self.regions.get_mut(index) {
                    region.world_min = new_min;
                    region.world_max = new_max;
                    refresh_region_screen_bounds(region, screen);
                }
            }
        }
    }

    fn finish_drag(&mut self, game: &Game, term_x: u16, term_y: u16) {
        let Some(drag) = self.drag else {
            return;
        };
        if matches!(drag, RegionDrag::Create { .. }) {
            self.update_drag(game, term_x, term_y);
            if let Some(RegionDrag::Create { anchor, current }) = self.drag.take() {
                self.drag = None;
                self.add_region(game, anchor, current);
                self.selected_region = Some(self.regions.len() - 1);
            }
        } else {
            // Apply the release coordinates too (some terminals report the
            // final movement on Release without a preceding Hold).
            self.update_drag(game, term_x, term_y);
            self.drag = None;
        }
    }

    fn delete_selected_region(&mut self) {
        if let Some(index) = self.selected_region.take() {
            if index < self.regions.len() {
                self.regions.remove(index);
            }
        }
        // User explicitly asked the highlighted region not to auto-advance.
        self.selected_region = None;
        self.drag = None;
    }

    fn delete_region_at_world(&mut self, world_square: WorldSquare) {
        let Some(index) = self
            .regions
            .iter()
            .rposition(|region| region.contains(world_square))
        else {
            return;
        };
        match self.selected_region {
            Some(selected) if selected == index => self.selected_region = None,
            Some(selected) if selected > index => self.selected_region = Some(selected - 1),
            _ => {}
        }
        self.regions.remove(index);
        self.drag = None;
    }

    /// A terminal character cell (0-indexed) from a frame screen square.
    fn screen_square_to_term(&self, square: ScreenBufferSquare) -> (i32, i32) {
        (square.x * 2, square.y)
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
        let number = self.next_region_number;
        self.next_region_number = self.next_region_number.saturating_add(1);
        self.regions.push(Region {
            number,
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

        // Committed regions, tinted so the glyph shows through; the selected
        // region gets a distinct highlight and label.
        for (index, region) in self.regions.iter().enumerate() {
            let selected = self.selected_region == Some(index);
            let (color, strength) = if selected {
                (SELECTED_TINT, SELECTED_TINT_STRENGTH)
            } else {
                (FLAG_TINT, FLAG_TINT_STRENGTH)
            };
            self.tint_region(&mut cells, region, color, strength);
            self.draw_label(&mut cells, region.screen_min, region.number, selected);
        }

        // Live creation drag preview.
        if let Some(RegionDrag::Create { anchor, current }) = self.drag {
            let screen = &game.graphics().screen;
            for screen_square in review_ui::world_box_screen_squares(screen, anchor, current) {
                self.tint_square(&mut cells, screen_square, DRAG_TINT, DRAG_TINT_STRENGTH);
            }
            if anchor != current {
                let a = screen.world_square_to_screen_buffer_square(anchor);
                let b = screen.world_square_to_screen_buffer_square(current);
                let top_left = ScreenBufferSquare::new(a.x.min(b.x), a.y.min(b.y));
                self.draw_label(&mut cells, top_left, self.next_region_number, false);
            }
        }

        // High-level HUD widget replaces the frozen gameplay legend in place;
        // its opaque background clears the old legend contents.
        if let Some(widget) = self.legend_widget() {
            widget.draw(&mut cells);
        }
        // Editor last, placed in free space outside viewport and legend.
        self.editor_cells(&mut cells);
        if let Some(message) = &self.status_message {
            draw_status_toast(&mut cells, self.terminal_width, self.terminal_height, message);
        }

        cells
    }

    fn tint_region(
        &self,
        cells: &mut HashMap<(u16, u16), Glyph>,
        region: &Region,
        color: RGB8,
        strength: f32,
    ) {
        for sy in region.screen_min.y..=region.screen_max.y {
            for sx in region.screen_min.x..=region.screen_max.x {
                self.tint_square(cells, ScreenBufferSquare::new(sx, sy), color, strength);
            }
        }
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
    /// clamped to the viewport.
    fn draw_label(
        &self,
        cells: &mut HashMap<(u16, u16), Glyph>,
        top_left: ScreenBufferSquare,
        number: u32,
        selected: bool,
    ) {
        let (tx, ty) = self.screen_square_to_term(top_left);
        let vp = self.layout.viewport;
        let row = ty - 1;
        if row < vp.y || row >= vp.bottom() {
            return;
        }
        let (fg, bg) = if selected {
            (SELECTED_LABEL_FG, SELECTED_LABEL_BG)
        } else {
            (LABEL_FG, LABEL_BG)
        };
        let mut x = tx;
        for character in number.to_string().chars() {
            let pos = point2(x, row);
            if !vp.contains(pos) {
                break;
            }
            cells.insert((x as u16, row as u16), Glyph::new(character, fg, bg));
            x += 1;
        }
    }

    fn editor_cells(&self, cells: &mut HashMap<(u16, u16), Glyph>) {
        if self.editor_rect.width < 2 || self.editor_rect.height < 2 {
            return;
        }
        review_ui::draw_editor_pane_with_focus(
            cells,
            self.editor_rect,
            &self.buffer,
            " description (^S submit) ",
            EDITOR_COLORS,
            true,
        );
    }
}

fn drag_is_create(drag: Option<RegionDrag>) -> bool {
    matches!(drag, Some(RegionDrag::Create { .. }))
}

fn world_at_term_pos(
    game: &Game,
    term_x: u16,
    term_y: u16,
    viewport: ScreenRect,
) -> Option<WorldSquare> {
    let cx = (term_x.saturating_sub(1) as i32).clamp(viewport.x, viewport.right() - 1);
    let cy = (term_y.saturating_sub(1) as i32).clamp(viewport.y, viewport.bottom() - 1);
    let screen_square = ScreenBufferSquare::new(cx.div_euclid(2), cy);
    Some(
        game.graphics()
            .screen
            .screen_buffer_square_to_world_square(screen_square),
    )
}

fn refresh_region_screen_bounds(region: &mut Region, screen: &Screen) {
    let a = screen.world_square_to_screen_buffer_square(region.world_min);
    let b = screen.world_square_to_screen_buffer_square(region.world_max);
    region.screen_min = ScreenBufferSquare::new(a.x.min(b.x), a.y.min(b.y));
    region.screen_max = ScreenBufferSquare::new(a.x.max(b.x), a.y.max(b.y));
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
/// into `notes.md` and `flags.json`.
pub fn finish_snapshot(
    game: &Game,
    input_history: &[InputRecord],
    map_name: Option<&str>,
    session: &ReportSession,
) -> Result<std::path::PathBuf, String> {
    let dir = create_snapshot_dir()?;
    write_snapshot_to(&dir.join("snapshot"), game, input_history, map_name);

    let note = render_snapshot_markdown(
        snapshot_number_of(&dir),
        map_name.unwrap_or(crate::DEFAULT_MAP_NAME),
        &session.description(),
        session.regions(),
    );
    std::fs::write(dir.join("notes.md"), note)
        .map_err(|error| format!("could not write notes.md: {error}"))?;
    std::fs::write(dir.join("flags.json"), flags_json(session.regions()))
        .map_err(|error| format!("could not write flags.json: {error}"))?;
    let approved = session.regions().is_empty() && session.description().trim().is_empty();
    let regions_json: Vec<serde_json::Value> = session
        .regions()
        .iter()
        .map(|region| {
            serde_json::json!({
                "number": region.number,
                "bounds": [region.screen_min.x, region.screen_min.y, region.screen_max.x, region.screen_max.y],
                "status": "bad",
                "note": null,
                "linked_snapshot": null,
                "reason": null,
            })
        })
        .collect();
    let max_region_number = session
        .regions()
        .iter()
        .map(|region| region.number)
        .max()
        .unwrap_or(0);
    let review = serde_json::json!({
        "kind": "game",
        "approved": approved,
        "max_region_number": max_region_number,
        "regions": regions_json,
    });
    std::fs::write(
        dir.join("snapshot/review.json"),
        serde_json::to_string_pretty(&review).unwrap_or_default() + "\n",
    )
    .map_err(|error| format!("could not write review.json: {error}"))?;
    // A newly filed snapshot has no prior approval; its captured render is
    // automatically the official reference (with any flagged regions).
    let reviewer = std::env::var("USER")
        .or_else(|_| std::env::var("USERNAME"))
        .unwrap_or_else(|_| "human".to_string());
    let golden_regions: Vec<crate::game::snapshot::debug::GoldenRegion> = session
        .regions()
        .iter()
        .map(|region| crate::game::snapshot::debug::GoldenRegion {
            number: region.number,
            bounds: [
                region.screen_min.x,
                region.screen_min.y,
                region.screen_max.x,
                region.screen_max.y,
            ],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        })
        .collect();
    crate::game::snapshot::debug::approve_current_snapshot_with_regions(
        &dir.join("snapshot"),
        &reviewer,
        "",
        &golden_regions,
    )?;
    eprintln!("Filed snapshot at {}", dir.display());
    Ok(dir)
}

fn snapshot_number_of(dir: &std::path::Path) -> u32 {
    dir.file_name()
        .and_then(|name| name.to_str())
        .and_then(|name| name.parse().ok())
        .unwrap_or(0)
}

/// Build the issue markdown: template header, the reporter's description, then
/// a compact list of the flagged regions (bounds only — the per-square detail
/// is re-derivable when the issue is investigated).
pub fn render_snapshot_markdown(
    number: u32,
    map: &str,
    description: &str,
    regions: &[Region],
) -> String {
    let mut out = format!(
        "# Snapshot {number:04}\n\nMap: {map}\nCaptured: {}\n\n## Description\n\n",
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
        for region in regions.iter() {
            out.push_str(&format!(
                "{}. world({}, {})..({}, {}) — screen({}, {})..({}, {})\n",
                region.number,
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
                "  {{\"number\": {}, \"world\": [[{}, {}], [{}, {}]], \"screen\": [[{}, {}], [{}, {}]]}}",
                region.number,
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
            number: 1,
            world_min: WorldSquare::new(min.0, min.1),
            world_max: WorldSquare::new(max.0, max.1),
            screen_min: ScreenBufferSquare::new(min.0, min.1),
            screen_max: ScreenBufferSquare::new(max.0, max.1),
        }
    }

    fn report_game() -> Game {
        let mut game = Game::new(120, 41, crate::LogicalTime::ZERO);
        game.place_player(euclid::point2(15, 10));
        game.set_hud_enabled(true);
        game.draw_headless_now();
        game
    }

    fn term_cell_for_world(game: &Game, world: WorldSquare, right_half: bool) -> (u16, u16) {
        let screen = &game.graphics().screen;
        let square = screen.world_square_to_screen_buffer_square(world);
        let x = square.x * 2 + if right_half { 1 } else { 0 };
        let y = square.y;
        ((x + 1) as u16, (y + 1) as u16)
    }

    fn mouse_left_press(world: WorldSquare, right_half: bool, game: &Game) -> Event {
        let (x, y) = term_cell_for_world(game, world, right_half);
        Event::Mouse(MouseEvent::Press(MouseButton::Left, x, y))
    }

    fn mouse_left_hold(world: WorldSquare, right_half: bool, game: &Game) -> Event {
        let (x, y) = term_cell_for_world(game, world, right_half);
        Event::Mouse(MouseEvent::Hold(x, y))
    }

    fn mouse_left_release(world: WorldSquare, right_half: bool, game: &Game) -> Event {
        let (x, y) = term_cell_for_world(game, world, right_half);
        Event::Mouse(MouseEvent::Release(x, y))
    }

    fn mouse_right_press(world: WorldSquare, game: &Game) -> Event {
        let (x, y) = term_cell_for_world(game, world, false);
        Event::Mouse(MouseEvent::Press(MouseButton::Right, x, y))
    }

    fn click_world(session: &mut ReportSession, game: &Game, world: WorldSquare) {
        session.handle_event(game, mouse_left_press(world, false, game));
        session.handle_event(game, mouse_left_release(world, false, game));
    }

    fn drag_world(
        session: &mut ReportSession,
        game: &Game,
        from: WorldSquare,
        to: WorldSquare,
    ) {
        session.handle_event(game, mouse_left_press(from, false, game));
        session.handle_event(game, mouse_left_hold(to, false, game));
        session.handle_event(game, mouse_left_release(to, false, game));
    }

    fn legend_text(session: &ReportSession, game: &Game) -> String {
        let cells = session.build_overlay(game);
        let rect = session.layout().legend.unwrap();
        (rect.y..rect.bottom())
            .flat_map(|y| {
                (rect.x..rect.right())
                    .map(|x| {
                        cells
                            .get(&(x as u16, y as u16))
                            .map(|g| g.character)
                            .unwrap_or(' ')
                    })
                    .collect::<Vec<_>>()
            })
            .collect()
    }

    #[test]
    fn markdown_lists_regions_without_explain_detail() {
        let note = render_snapshot_markdown(42, "cubes", "the tint is wrong", &[region((4, 8), (5, 9))]);
        assert!(note.starts_with("# Snapshot 0042\n\nMap: cubes\n"));
        assert!(note.contains("## Description\n\nthe tint is wrong\n"));
        assert!(note.contains("## Flagged regions"));
        assert!(note.contains("1. world(4, 8)..(5, 9) — screen(4, 8)..(5, 9)"));
        assert!(!note.contains("```"), "per-square explain blocks are not duplicated");
    }

    #[test]
    fn markdown_handles_empty_description_and_no_regions() {
        let note = render_snapshot_markdown(1, "cubes", "   \n", &[]);
        assert!(note.contains("(no description)"));
        assert!(note.contains("(none)"));
    }

    #[test]
    fn region_numbers_stay_stable_across_delete_and_redraw() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        let square = |x| (WorldSquare::new(x, 8), WorldSquare::new(x, 8));
        for x in [10, 11, 12] {
            session.add_region(&game, square(x).0, square(x).1);
        }
        assert_eq!(
            session.regions().iter().map(|r| r.number).collect::<Vec<_>>(),
            vec![1, 2, 3]
        );
        session.selected_region = Some(1);
        session.delete_selected_region();
        assert_eq!(
            session.regions().iter().map(|r| r.number).collect::<Vec<_>>(),
            vec![1, 3]
        );
        session.add_region(&game, square(13).0, square(13).1);
        assert_eq!(
            session.regions().iter().map(|r| r.number).collect::<Vec<_>>(),
            vec![1, 3, 4]
        );
        let json = flags_json(session.regions());
        assert!(json.contains("\"number\": 1"));
        assert!(json.contains("\"number\": 3"));
        assert!(json.contains("\"number\": 4"));
        assert!(!json.contains("\"number\": 2"));
        let markdown = render_snapshot_markdown(1, "cubes", "note", session.regions());
        assert!(markdown.contains("1. world(10, 8)"));
        assert!(markdown.contains("3. world(12, 8)"));
        assert!(markdown.contains("4. world(13, 8)"));
        assert!(!markdown.contains("2. world"));

        let draft = session.into_draft();
        let mut reopened = ReportSession::open_with_draft(&game, Some(draft));
        reopened.add_region(
            &game,
            WorldSquare::new(14, 8),
            WorldSquare::new(14, 8),
        );
        assert_eq!(
            reopened.regions().iter().map(|r| r.number).collect::<Vec<_>>(),
            vec![1, 3, 4, 5],
            "next number survives draft close/reopen and never reuses deleted numbers"
        );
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
    fn typing_is_always_in_the_description_even_for_letter_hotkeys() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        session.handle_event(&game, Event::Key(Key::Char('\t')));
        for c in "hjkl cfd".chars() {
            session.handle_event(&game, Event::Key(Key::Char(c)));
        }
        assert_eq!(session.description(), "hjkl cfd");
        assert!(session.regions().is_empty());
    }

    #[test]
    fn mouse_click_creates_selects_and_moves_and_resizes_regions() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        let player = game.player_square();

        // Single click on empty viewport creates a 1x1 selected region.
        click_world(&mut session, &game, player);
        assert_eq!(session.regions().len(), 1);
        assert_eq!(session.selected_region(), Some(0));
        assert_eq!(session.regions()[0].world_min, player);
        assert_eq!(session.regions()[0].world_max, player);

        // Drag on empty viewport creates a larger rectangle.
        let a = point2(player.x - 3, player.y - 2);
        let b = point2(player.x - 1, player.y);
        session.handle_event(&game, mouse_left_press(a, false, &game));
        session.handle_event(&game, mouse_left_hold(b, false, &game));
        session.handle_event(&game, mouse_left_release(b, false, &game));
        assert_eq!(session.regions().len(), 2);
        assert_eq!(session.selected_region(), Some(1));
        let min = WorldSquare::new(a.x.min(b.x), a.y.min(b.y));
        let max = WorldSquare::new(a.x.max(b.x), a.y.max(b.y));
        assert_eq!(session.regions()[1].world_min, min);
        assert_eq!(session.regions()[1].world_max, max);

        // Clicking inside selects; dragging the interior moves it.
        click_world(&mut session, &game, point2(min.x + 1, min.y + 1));
        assert_eq!(session.selected_region(), Some(1));
        drag_world(
            &mut session,
            &game,
            point2(min.x + 1, min.y + 1),
            point2(min.x + 2, min.y + 2),
        );
        assert_eq!(session.regions()[1].world_min, WorldSquare::new(min.x + 1, min.y + 1));
        assert_eq!(session.regions()[1].world_max, WorldSquare::new(max.x + 1, max.y + 1));

        // Dragging the right edge resizes it.
        let moved_min = session.regions()[1].world_min;
        let moved_max = session.regions()[1].world_max;
        let right_edge = WorldSquare::new(moved_max.x, moved_min.y + 1);
        let target = WorldSquare::new(moved_max.x + 2, moved_min.y + 1);
        drag_world(&mut session, &game, right_edge, target);
        assert_eq!(session.regions()[1].world_max.x, moved_max.x + 2);
        assert_eq!(session.regions()[1].world_min, moved_min);
    }

    #[test]
    fn right_click_deletes_clicked_region_and_selected_does_not_auto_advance() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        let a_min = WorldSquare::new(10, 8);
        let a_max = WorldSquare::new(11, 9);
        let b_min = WorldSquare::new(16, 8);
        let b_max = WorldSquare::new(17, 9);
        session.add_region(&game, a_min, a_max);
        session.add_region(&game, b_min, b_max);

        click_world(&mut session, &game, b_min);
        assert_eq!(session.selected_region(), Some(1));
        session.handle_event(&game, mouse_right_press(b_min, &game));
        assert_eq!(session.regions().len(), 1);
        assert_eq!(session.selected_region(), None, "deleting selected does not highlight another");
        assert_eq!(session.regions()[0].world_min, a_min);

        // Deleting a non-selected region keeps the selected one selected (index shifts).
        session.add_region(&game, b_min, b_max);
        click_world(&mut session, &game, b_min);
        assert_eq!(session.selected_region(), Some(1));
        session.handle_event(&game, mouse_right_press(a_min, &game));
        assert_eq!(session.regions().len(), 1);
        assert_eq!(session.regions()[0].world_min, b_min);
        assert_eq!(session.selected_region(), Some(0));
    }

    #[test]
    fn ctrl_d_deletes_selected_region_without_auto_highlighting_another() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        session.add_region(&game, WorldSquare::new(10, 8), WorldSquare::new(11, 9));
        session.add_region(&game, WorldSquare::new(16, 8), WorldSquare::new(17, 9));
        click_world(&mut session, &game, WorldSquare::new(16, 8));
        assert_eq!(session.selected_region(), Some(1));
        session.handle_event(&game, Event::Key(Key::Ctrl('d')));
        assert_eq!(session.regions().len(), 1);
        assert_eq!(session.selected_region(), None);
    }

    #[test]
    fn ctrl_s_and_legend_submit_button_submit_and_legend_shows_controls() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        assert!(matches!(
            session.handle_event(&game, Event::Key(Key::Ctrl('s'))),
            ReportAction::File
        ));
        let text = legend_text(&session, &game);
        for expected in [
            "[Submit]",
            "Ctrl-S",
            "[Del sel]",
            "Ctrl-D",
            "[Clear flags]",
            "Ctrl-F",
            "[Clear draft]",
            "Ctrl-X",
            "[Cancel]",
            "Esc/Ctrl-C",
        ] {
            assert!(text.contains(expected), "legend missing {expected}: {text}");
        }

        let rect = session.layout().legend.unwrap();
        let submit_term = (
            (rect.x + 2) as u16 + 1,
            (rect.y + 2 + 4) as u16 + 1,
        );
        assert!(matches!(
            session.handle_event(
                &game,
                Event::Mouse(MouseEvent::Press(MouseButton::Left, submit_term.0, submit_term.1))
            ),
            ReportAction::File
        ));
    }

    #[test]
    fn legend_clear_draft_button_opens_prompt_with_clickable_yes_no() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        session.add_region(&game, WorldSquare::new(10, 8), WorldSquare::new(11, 9));
        session.handle_event(&game, Event::Key(Key::Char('x')));
        let rect = session.layout().legend.unwrap();
        let clear_draft_term = (
            (rect.x + 2) as u16 + 1,
            (rect.y + 2 + 7) as u16 + 1,
        );
        session.handle_event(
            &game,
            Event::Mouse(MouseEvent::Press(MouseButton::Left, clear_draft_term.0, clear_draft_term.1)),
        );
        assert!(legend_text(&session, &game).contains("Clear draft?"));
        assert_eq!(session.regions().len(), 1, "prompt does not clear until yes");
        let yes_term = ((rect.x + 2) as u16 + 1, (rect.y + 2) as u16 + 1);
        session.handle_event(
            &game,
            Event::Mouse(MouseEvent::Press(MouseButton::Left, yes_term.0, yes_term.1)),
        );
        assert!(session.regions().is_empty());
        assert_eq!(session.description(), "");
    }

    #[test]
    fn clear_draft_requires_ctrl_x_then_confirmation_and_esc_cancels_prompt_only() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        session.add_region(&game, WorldSquare::new(10, 8), WorldSquare::new(11, 9));
        for c in "keep".chars() {
            session.handle_event(&game, Event::Key(Key::Char(c)));
        }
        assert_eq!(session.regions().len(), 1);
        assert_eq!(session.description(), "keep");

        // Ctrl-X arms prompt; n cancels prompt.
        session.handle_event(&game, Event::Key(Key::Ctrl('x')));
        session.handle_event(&game, Event::Key(Key::Char('n')));
        assert_eq!(session.regions().len(), 1);
        assert_eq!(session.description(), "keep");

        // Esc while prompt is open cancels only the prompt, not the overlay.
        session.handle_event(&game, Event::Key(Key::Ctrl('x')));
        assert!(matches!(
            session.handle_event(&game, Event::Key(Key::Esc)),
            ReportAction::None
        ));
        assert_eq!(session.description(), "keep");

        session.handle_event(&game, Event::Key(Key::Ctrl('x')));
        session.handle_event(&game, Event::Key(Key::Char('y')));
        assert!(session.regions().is_empty());
        assert_eq!(session.description(), "");
    }

    #[test]
    fn clearing_flags_requires_ctrl_f_and_confirmation() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        session.add_region(&game, WorldSquare::new(10, 8), WorldSquare::new(11, 9));
        for c in "note".chars() {
            session.handle_event(&game, Event::Key(Key::Char(c)));
        }
        session.handle_event(&game, Event::Key(Key::Ctrl('f')));
        assert_eq!(session.regions().len(), 1);
        session.handle_event(&game, Event::Key(Key::Char('n')));
        assert_eq!(session.regions().len(), 1);
        session.handle_event(&game, Event::Key(Key::Ctrl('f')));
        session.handle_event(&game, Event::Key(Key::Char('y')));
        assert!(session.regions().is_empty());
        assert_eq!(session.description(), "note", "flags clear keeps text");
    }

    #[test]
    fn clicking_the_editor_places_the_text_cursor() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        for c in "abcdefghijklmnopqrstuvwxyz".chars() {
            session.handle_event(&game, Event::Key(Key::Char(c)));
        }
        let inner = session.editor_rect().inner();
        // Click the first inner cell: cursor moves to the start of the text.
        let term_x = (inner.x + 0) as u16 + 1;
        let term_y = (inner.y + 0) as u16 + 1;
        session.handle_event(
            &game,
            Event::Mouse(MouseEvent::Press(MouseButton::Left, term_x, term_y)),
        );
        assert_eq!(session.buffer.cursor_position(), (0, 0));
    }

    #[test]
    fn draft_restored_indicator_and_error_status_show_in_overlay() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        for c in "draft".chars() {
            session.handle_event(&game, Event::Key(Key::Char(c)));
        }
        let draft = session.into_draft();
        let mut reopened = ReportSession::open_with_draft(&game, Some(draft));
        let legend = legend_text(&reopened, &game);
        assert!(legend.contains("draft restored"), "legend: {legend}");
        reopened.set_status_message("Submit failed: disk full");
        let cells = reopened.build_overlay(&game);
        let row = game.graphics().screen.terminal_height as usize - 1;
        let toast: String = (0..game.graphics().screen.terminal_width as usize)
            .map(|x| cells.get(&(x as u16, row as u16)).map(|g| g.character).unwrap_or(' '))
            .collect();
        assert!(toast.contains("Submit failed: disk full"));
    }

    #[test]
    fn draft_round_trips_through_close_and_reopen() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        session.add_region(&game, WorldSquare::new(10, 8), WorldSquare::new(11, 9));
        for c in "still here".chars() {
            session.handle_event(&game, Event::Key(Key::Char(c)));
        }
        let draft = session.into_draft();
        let reopened = ReportSession::open_with_draft(&game, Some(draft));
        assert_eq!(reopened.description(), "still here");
        assert_eq!(reopened.regions().len(), 1);
    }

    #[test]
    fn escape_ctrl_c_and_ctrl_p_cancel_the_overlay() {
        let game = report_game();
        for event in [
            Event::Key(Key::Esc),
            Event::Key(Key::Ctrl('c')),
            Event::Key(Key::Ctrl('p')),
        ] {
            let mut session = ReportSession::open(&game);
            assert!(matches!(
                session.handle_event(&game, event),
                ReportAction::Cancel
            ));
        }
    }

    #[test]
    fn report_relayouts_after_terminal_resize_and_keeps_regions() {
        let mut game = report_game();
        let mut session = ReportSession::open(&game);
        session.add_region(&game, WorldSquare::new(10, 8), WorldSquare::new(11, 9));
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
        let game = report_game();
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
        let mut game = report_game();
        game.set_player_sight_radius(24);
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
        assert!(editor.x >= layout.viewport.right() || editor.right() <= layout.viewport.x
            || editor.y >= layout.viewport.bottom() || editor.bottom() <= layout.viewport.y);
        if let Some(legend) = layout.legend {
            assert!(editor.x >= legend.right() || editor.right() <= legend.x
                || editor.y >= legend.bottom() || editor.bottom() <= legend.y);
        }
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
    fn mouse_maps_back_to_the_screen_square() {
        let mut game = report_game();
        let session = ReportSession::open(&game);
        let player_square = game.player_square();
        let screen_square = game
            .graphics()
            .screen
            .world_square_to_screen_buffer_square(player_square);
        let (tx, ty) = session.screen_square_to_term(screen_square);
        let world = world_at_term_pos(
            &game,
            (tx + 1) as u16,
            (ty + 1) as u16,
            session.layout().viewport,
        )
        .unwrap();
        assert_eq!(world, player_square);
        let _ = &mut game;
    }

    #[test]
    fn drag_creates_one_region_with_world_bounds() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        session.add_region(&game, WorldSquare::new(0, 0), WorldSquare::new(2, 1));
        assert_eq!(session.regions().len(), 1, "a drag is a single region");
        let region = &session.regions()[0];
        assert_eq!(region.world_min, WorldSquare::new(0, 0));
        assert_eq!(region.world_max, WorldSquare::new(2, 1));
    }

    #[test]
    fn diff_draw_only_writes_changed_cells() {
        let game = report_game();
        let mut session = ReportSession::open(&game);
        let mut opening: Vec<u8> = Vec::new();
        session.draw(&game, &mut opening);

        session.handle_event(&game, Event::Key(Key::Char('a')));
        let mut changed: Vec<u8> = Vec::new();
        session.draw(&game, &mut changed);
        assert!(!changed.is_empty());
        assert!(
            changed.len() < opening.len(),
            "a typing diff ({}) should be smaller than the full draw ({})",
            changed.len(),
            opening.len()
        );
    }

    #[test]
    fn labels_sit_one_row_above_a_region() {
        let game = report_game();
        let session = ReportSession::open(&game);
        let mut cells: HashMap<(u16, u16), Glyph> = HashMap::new();
        let top_left = ScreenBufferSquare::new(4, 4);
        session.draw_label(&mut cells, top_left, 3, false);
        let (tx, ty) = session.screen_square_to_term(top_left);
        let label = cells.get(&(tx as u16, (ty - 1) as u16));
        assert_eq!(label.map(|glyph| glyph.character), Some('3'));
    }
}

//! Shared terminal-UI widgets used by the in-game report overlay (`report.rs`)
//! and the standalone issue review tool (`bin/snapshot_review/main.rs`).
//!
//! These are deliberately free of any `Game`/gameplay coupling so the review
//! tool can reuse them without pulling in the `report` feature or the game
//! loop. The overlay keeps its own layout, tint constants and help line; only
//! the generic pieces live here.

use std::collections::HashMap;

use rgb::RGB8;
use terminal_rendering::glyph::Glyph;
use terminal_rendering::*;
use termion::event::{Event, Key};

/// Tint and label styles for region overlays. Shared so the in-game report
/// overlay and the standalone issue reviewer render regions the same way.
pub const REGION_FLAG_TINT: RGB8 = RGB8::new(255, 0, 255);
pub const REGION_FLAG_TINT_STRENGTH: f32 = 0.45;
pub const REGION_DRAG_TINT: RGB8 = RGB8::new(0, 255, 255);
pub const REGION_DRAG_TINT_STRENGTH: f32 = 0.45;
pub const REGION_SELECTED_TINT: RGB8 = RGB8::new(255, 220, 80);
pub const REGION_SELECTED_TINT_STRENGTH: f32 = 0.35;
pub const REGION_LABEL_FG: RGB8 = RGB8::new(255, 255, 255);
pub const REGION_LABEL_BG: RGB8 = RGB8::new(160, 0, 160);
pub const REGION_SELECTED_LABEL_FG: RGB8 = RGB8::new(0, 0, 0);
pub const REGION_SELECTED_LABEL_BG: RGB8 = RGB8::new(230, 190, 20);

/// One selected region: a click (1x1) or a mouse drag. Only the bounds are
/// kept — the per-square detail is cheap to re-derive when the issue is
/// investigated, so it is not duplicated into the filed issue.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Region {
    /// Stable 1-based display/reference number; deleting one region never
    /// renumbers the others.
    pub number: u32,
    pub world_min: WorldSquare,
    pub world_max: WorldSquare,
    pub screen_min: ScreenBufferSquare,
    pub screen_max: ScreenBufferSquare,
}

impl Region {
    pub fn contains(&self, square: WorldSquare) -> bool {
        square.x >= self.world_min.x
            && square.x <= self.world_max.x
            && square.y >= self.world_min.y
            && square.y <= self.world_max.y
    }
}

/// A rectangle in terminal character cells (origin top-left, 0-indexed).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Rect {
    pub x: u16,
    pub y: u16,
    pub width: u16,
    pub height: u16,
}

impl Rect {
    pub fn inner(&self) -> Rect {
        Rect {
            x: self.x + 1,
            y: self.y + 1,
            width: self.width.saturating_sub(2).max(1),
            height: self.height.saturating_sub(2).max(1),
        }
    }

    pub fn contains(&self, x: u16, y: u16) -> bool {
        x >= self.x && x < self.x + self.width && y >= self.y && y < self.y + self.height
    }
}

/// A small multi-line text buffer (the built-in editor).
#[derive(Clone, Debug)]
pub struct TextBuffer {
    lines: Vec<Vec<char>>,
    row: usize,
    col: usize,
}

impl Default for TextBuffer {
    fn default() -> Self {
        Self::new()
    }
}

impl TextBuffer {
    pub fn new() -> Self {
        TextBuffer {
            lines: vec![Vec::new()],
            row: 0,
            col: 0,
        }
    }

    /// Build a buffer pre-populated with `text`, cursor at the end.
    pub fn from_text(text: &str) -> Self {
        let mut buffer = Self::new();
        for (index, line) in text.split('\n').enumerate() {
            if index > 0 {
                buffer.insert_newline();
            }
            for character in line.chars() {
                buffer.insert_char(character);
            }
        }
        buffer
    }

    pub fn insert_char(&mut self, character: char) {
        self.lines[self.row].insert(self.col, character);
        self.col += 1;
    }

    pub fn insert_newline(&mut self) {
        let rest = self.lines[self.row].split_off(self.col);
        self.lines.insert(self.row + 1, rest);
        self.row += 1;
        self.col = 0;
    }

    pub fn backspace(&mut self) {
        if self.col > 0 {
            self.lines[self.row].remove(self.col - 1);
            self.col -= 1;
        } else if self.row > 0 {
            let current = self.lines.remove(self.row);
            self.row -= 1;
            self.col = self.lines[self.row].len();
            self.lines[self.row].extend(current);
        }
    }

    pub fn delete(&mut self) {
        if self.col < self.lines[self.row].len() {
            self.lines[self.row].remove(self.col);
        } else if self.row + 1 < self.lines.len() {
            let next = self.lines.remove(self.row + 1);
            self.lines[self.row].extend(next);
        }
    }

    pub fn move_left(&mut self) {
        if self.col > 0 {
            self.col -= 1;
        } else if self.row > 0 {
            self.row -= 1;
            self.col = self.lines[self.row].len();
        }
    }

    pub fn move_right(&mut self) {
        if self.col < self.lines[self.row].len() {
            self.col += 1;
        } else if self.row + 1 < self.lines.len() {
            self.row += 1;
            self.col = 0;
        }
    }

    pub fn move_up(&mut self) {
        if self.row > 0 {
            self.row -= 1;
            self.col = self.col.min(self.lines[self.row].len());
        }
    }

    pub fn move_down(&mut self) {
        if self.row + 1 < self.lines.len() {
            self.row += 1;
            self.col = self.col.min(self.lines[self.row].len());
        }
    }

    pub fn home(&mut self) {
        self.col = 0;
    }

    pub fn end(&mut self) {
        self.col = self.lines[self.row].len();
    }

    pub fn buffer_start(&mut self) {
        self.row = 0;
        self.col = 0;
    }

    pub fn buffer_end(&mut self) {
        self.row = self.lines.len().saturating_sub(1);
        self.col = self.lines[self.row].len();
    }

    pub fn move_word_left(&mut self) {
        if self.col == 0 {
            if self.row == 0 {
                return;
            }
            self.row -= 1;
            self.col = self.lines[self.row].len();
        }
        let line = &self.lines[self.row];
        while self.col > 0 && line[self.col - 1].is_whitespace() {
            self.col -= 1;
        }
        while self.col > 0 && !line[self.col - 1].is_whitespace() {
            self.col -= 1;
        }
    }

    pub fn move_word_right(&mut self) {
        let line_len = self.lines[self.row].len();
        if self.col >= line_len {
            if self.row + 1 >= self.lines.len() {
                return;
            }
            self.row += 1;
            self.col = 0;
        }
        let line = &self.lines[self.row];
        while self.col < line.len() && line[self.col].is_whitespace() {
            self.col += 1;
        }
        while self.col < line.len() && !line[self.col].is_whitespace() {
            self.col += 1;
        }
    }

    pub fn delete_word_back(&mut self) {
        // Fold newlines first so Ctrl+Backspace at the start of a trailing
        // empty line removes the previous word rather than just the file's
        // formatting newline.
        while self.col == 0 && self.row > 0 {
            let current = self.lines.remove(self.row);
            self.row -= 1;
            self.col = self.lines[self.row].len();
            self.lines[self.row].extend(current);
        }
        if self.col == 0 {
            return;
        }
        let line = &mut self.lines[self.row];
        while self.col > 0 && line[self.col - 1].is_whitespace() {
            line.remove(self.col - 1);
            self.col -= 1;
        }
        while self.col > 0 && !line[self.col - 1].is_whitespace() {
            line.remove(self.col - 1);
            self.col -= 1;
        }
    }

    pub fn delete_word_forward(&mut self) {
        if self.col >= self.lines[self.row].len() && self.row + 1 < self.lines.len() {
            let next = self.lines.remove(self.row + 1);
            self.lines[self.row].extend(next);
        }
        if self.col >= self.lines[self.row].len() {
            return;
        }
        let line = &mut self.lines[self.row];
        while self.col < line.len() && line[self.col].is_whitespace() {
            line.remove(self.col);
        }
        while self.col < line.len() && !line[self.col].is_whitespace() {
            line.remove(self.col);
        }
    }

    pub fn cursor_position(&self) -> (usize, usize) {
        (self.row, self.col)
    }

    pub fn text(&self) -> String {
        self.lines
            .iter()
            .map(|line| line.iter().collect::<String>())
            .collect::<Vec<_>>()
            .join("\n")
    }
}

/// Apply one standard line-editor key to `buffer`, returning `true` if the
/// event was consumed as an edit. Callers handle their own meta keys (save,
/// cancel, focus) around this, so the editing behaviour is shared between the
/// in-game report overlay and the standalone issue review tool.
pub fn edit_buffer(buffer: &mut TextBuffer, event: &Event) -> bool {
    edit_buffer_with_width(buffer, event, None)
}

/// Like [`edit_buffer`], but when `width` is provided Up/Down/Home/End navigate
/// visual soft-wrapped rows instead of logical lines.
pub fn edit_buffer_with_width(
    buffer: &mut TextBuffer,
    event: &Event,
    width: Option<usize>,
) -> bool {
    match event {
        Event::Key(Key::Char('\n')) | Event::Key(Key::Char('\r')) => buffer.insert_newline(),
        Event::Key(Key::Char(character)) if !character.is_control() => {
            buffer.insert_char(*character)
        }
        Event::Key(Key::Backspace) => buffer.backspace(),
        Event::Key(Key::Delete) => buffer.delete(),
        Event::Key(Key::Left) => buffer.move_left(),
        Event::Key(Key::Right) => buffer.move_right(),
        Event::Key(Key::Up) => match width {
            Some(width) => move_visual_vertical(buffer, width, -1),
            None => buffer.move_up(),
        },
        Event::Key(Key::Down) => match width {
            Some(width) => move_visual_vertical(buffer, width, 1),
            None => buffer.move_down(),
        },
        Event::Key(Key::Home) => match width {
            Some(width) => move_visual_home(buffer, width),
            None => buffer.home(),
        },
        Event::Key(Key::End) => match width {
            Some(width) => move_visual_end(buffer, width),
            None => buffer.end(),
        },
        Event::Key(Key::Ctrl('w')) => buffer.delete_word_back(),
        _ => return false,
    }
    true
}

/// Move the text cursor to the wrapped visual cell clicked inside an editor
/// pane. `click_col`/`click_row` are zero-based offsets inside the pane's inner
/// area; `width`/`height` are that area's dimensions.
pub fn editor_click_cursor(
    buffer: &mut TextBuffer,
    width: usize,
    height: usize,
    click_col: usize,
    click_row: usize,
) {
    let _ = editor_click_cursor_with_tail(buffer, width, height, click_col, click_row, false);
}

/// Like [`editor_click_cursor`] but supports the review notes pane's virtual
/// tail line: clicking below a non-empty final line returns `true`, meaning the
/// cursor should render on a new line without mutating the buffer yet. If the
/// final line is already empty (trailing newline exists), clicking below places
/// the cursor on that existing empty line and returns `false`.
pub fn editor_click_cursor_with_tail(
    buffer: &mut TextBuffer,
    width: usize,
    height: usize,
    click_col: usize,
    click_row: usize,
    tail_cursor: bool,
) -> bool {
    let width = width.max(1);
    let height = height.max(1);
    let (rows, origins, cursor_row, _cursor_col) = wrap_editor_rows(buffer, width);
    let last_line_empty = buffer.lines.last().is_some_and(|line| line.is_empty());
    let virtual_tail = tail_cursor && !last_line_empty;
    let cursor_draw_row = if virtual_tail { rows.len() } else { cursor_row };
    let scroll = if cursor_draw_row < height {
        0
    } else {
        cursor_draw_row + 1 - height
    };
    let clicked_row = scroll + click_row;
    if clicked_row >= rows.len() {
        buffer.row = buffer.lines.len().saturating_sub(1);
        if last_line_empty {
            buffer.col = 0;
            return false;
        }
        buffer.col = buffer.lines[buffer.row].len();
        return true;
    }
    let target_visual_row = clicked_row.min(origins.len().saturating_sub(1));
    let (line_index, chunk_start) = origins[target_visual_row];
    let line_len = buffer.lines[line_index].len();
    buffer.row = line_index;
    buffer.col = (chunk_start + click_col).min(line_len);
    false
}

fn move_visual_vertical(buffer: &mut TextBuffer, width: usize, delta: i32) {
    let width = width.max(1);
    let (_rows, origins, cursor_row, cursor_col) = wrap_editor_rows(buffer, width);
    let target_row = (cursor_row as i32 + delta)
        .clamp(0, origins.len().saturating_sub(1) as i32) as usize;
    let (line_index, chunk_start) = origins[target_row];
    let line_len = buffer.lines[line_index].len();
    buffer.row = line_index;
    buffer.col = (chunk_start + cursor_col).min(line_len);
}

fn move_visual_home(buffer: &mut TextBuffer, width: usize) {
    let width = width.max(1);
    let (_rows, origins, cursor_row, _cursor_col) = wrap_editor_rows(buffer, width);
    let (line_index, chunk_start) = origins[cursor_row];
    let line_len = buffer.lines[line_index].len();
    buffer.row = line_index;
    buffer.col = chunk_start.min(line_len);
}

fn move_visual_end(buffer: &mut TextBuffer, width: usize) {
    let width = width.max(1);
    let (_rows, origins, cursor_row, _cursor_col) = wrap_editor_rows(buffer, width);
    let (line_index, chunk_start) = origins[cursor_row];
    let line_len = buffer.lines[line_index].len();
    buffer.row = line_index;
    let end_col = if chunk_start + width >= line_len {
        line_len
    } else {
        chunk_start + width - 1
    };
    buffer.col = end_col;
}

/// Soft-wrapped visual rows for a buffer plus the cursor's visual position.
/// Used by modal text fields so they wrap and show the real cursor instead of
/// clipping a single logical line.
pub fn wrapped_text_rows(buffer: &TextBuffer, width: usize) -> (Vec<String>, (usize, usize)) {
    let (rows, _origins, cursor_row, cursor_col) = wrap_editor_rows(buffer, width);
    let lines = rows
        .into_iter()
        .map(|row| row.into_iter().map(|(character, _)| character).collect())
        .collect();
    (lines, (cursor_row, cursor_col))
}

/// A blank cell for parts of a region a translated frame does not cover.
pub fn blank_glyph() -> Glyph {
    Glyph::new(' ', Glyph::DEFAULT_FG_COLOR, Glyph::DEFAULT_BG_COLOR)
}

/// Blend `color` into a glyph's foreground and background. The character is
/// untouched, so a mark tints the underlying glyph instead of hiding it.
pub fn tint_glyph(glyph: Glyph, color: RGB8, strength: f32) -> Glyph {
    Glyph {
        character: glyph.character,
        fg_color: tint_color(glyph.fg_color, color, strength),
        bg_color: tint_color(glyph.bg_color, color, strength),
        bg_transparent: false,
    }
}

/// The glyph at a screen character cell, if in bounds (coordinates may be
/// negative, e.g. when a translated frame hangs off an edge).
pub fn glyph_at(buffer: &[Vec<Glyph>], cx: i32, cy: i32) -> Option<Glyph> {
    if cx < 0 || cy < 0 {
        return None;
    }
    buffer
        .get(cx as usize)
        .and_then(|col| col.get(cy as usize))
        .copied()
}

/// Every screen square in the inclusive world-square box `a`..`b`.
pub fn world_box_screen_squares(
    screen: &terminal_rendering::Screen,
    a: WorldSquare,
    b: WorldSquare,
) -> Vec<ScreenBufferSquare> {
    let (x0, x1) = (a.x.min(b.x), a.x.max(b.x));
    let (y0, y1) = (a.y.min(b.y), a.y.max(b.y));
    let mut squares = Vec::new();
    for y in y0..=y1 {
        for x in x0..=x1 {
            squares.push(screen.world_square_to_screen_buffer_square(WorldSquare::new(x, y)));
        }
    }
    squares
}

/// Editor pane colors, so the overlay and the review tool can theme it.
#[derive(Clone, Copy)]
pub struct EditorColors {
    pub fg: RGB8,
    pub bg: RGB8,
    pub border: RGB8,
    pub cursor_bg: RGB8,
}

/// Destination for terminal cell painting. The in-game report keeps its
/// sparse `HashMap` grid, while `snapshot_review` uses a dense indexed grid.
pub trait CellSink {
    fn put(&mut self, x: u16, y: u16, glyph: Glyph);
}

impl CellSink for HashMap<(u16, u16), Glyph> {
    fn put(&mut self, x: u16, y: u16, glyph: Glyph) {
        self.insert((x, y), glyph);
    }
}

/// Draw the built-in text editor into `rect`: border, title, scrolled lines
/// and an inverted cursor cell. `title` is shown on the top border.
pub fn draw_editor_pane<C: CellSink + ?Sized>(
    cells: &mut C,
    rect: Rect,
    buffer: &TextBuffer,
    title: &str,
    colors: EditorColors,
) {
    draw_editor_pane_with_focus(cells, rect, buffer, title, colors, true);
}

/// Draw the editor pane, optionally hiding the cursor when another pane owns
/// input. `focus_border` tints the border when focused.
pub fn draw_editor_pane_with_focus<C: CellSink + ?Sized>(
    cells: &mut C,
    rect: Rect,
    buffer: &TextBuffer,
    title: &str,
    colors: EditorColors,
    focused: bool,
) {
    draw_editor_pane_with_tail(cells, rect, buffer, title, colors, focused, false);
}

/// Like [`draw_editor_pane_with_focus`], with an optional virtual tail cursor
/// row after a non-empty final line. The buffer is not modified until the user
/// actually types.
pub fn draw_editor_pane_with_tail<C: CellSink + ?Sized>(
    cells: &mut C,
    rect: Rect,
    buffer: &TextBuffer,
    title: &str,
    colors: EditorColors,
    focused: bool,
    tail_cursor: bool,
) {
    let border_color = if focused {
        RGB8::new(255, 220, 120)
    } else {
        colors.border
    };
    if rect.width < 4 || rect.height < 3 {
        return;
    }
    let inner = rect.inner();

    for row in 0..rect.height {
        for col in 0..rect.width {
            let (cx, cy) = (rect.x + col, rect.y + row);
            let character = if row == 0 || row == rect.height - 1 {
                if col == 0 || col == rect.width - 1 {
                    '+'
                } else {
                    '-'
                }
            } else if col == 0 || col == rect.width - 1 {
                '|'
            } else {
                ' '
            };
            let fg = if character == ' ' { colors.fg } else { border_color };
            cells.put(cx, cy, Glyph::new(character, fg, colors.bg));
        }
    }

    for (i, character) in title.chars().enumerate() {
        let cx = rect.x + 1 + i as u16;
        if cx >= rect.x + rect.width - 1 {
            break;
        }
        cells.put(cx, rect.y, Glyph::new(character, border_color, colors.bg));
    }

    let inner_width = inner.width as usize;
    let inner_height = inner.height as usize;
    if inner_width == 0 || inner_height == 0 {
        return;
    }
    let (visual_rows, _origins, cursor_visual_row, cursor_visual_col) =
        wrap_editor_rows(buffer, inner_width);
    let last_line_empty = buffer.lines.last().is_some_and(|line| line.is_empty());
    let virtual_tail = tail_cursor && !last_line_empty;
    let cursor_draw_row = if virtual_tail {
        visual_rows.len()
    } else {
        cursor_visual_row
    };
    let scroll = if cursor_draw_row < inner_height {
        0
    } else {
        cursor_draw_row + 1 - inner_height
    };

    let newline_fg = blend_rgb(colors.fg, colors.bg, 0.45);
    for (visual_row, row_cells) in visual_rows
        .iter()
        .enumerate()
        .skip(scroll)
        .take(inner_height)
    {
        let row = inner.y + (visual_row - scroll) as u16;
        for (col, &(character, is_newline)) in row_cells.iter().enumerate() {
            let cx = inner.x + col as u16;
            let fg = if is_newline { newline_fg } else { colors.fg };
            cells.put(cx, row, Glyph::new(character, fg, colors.bg));
        }
    }

    if focused && cursor_draw_row >= scroll && cursor_draw_row < scroll + inner_height {
        let cursor_row = inner.y + (cursor_draw_row - scroll) as u16;
        let cursor_col = inner.x
            + if virtual_tail {
                0
            } else {
                cursor_visual_col.min(inner_width - 1)
            } as u16;
        let character = if virtual_tail {
            ' '
        } else {
            visual_rows
                .get(cursor_visual_row)
                .and_then(|row| row.get(cursor_visual_col))
                .map(|&(character, _)| character)
                .unwrap_or(' ')
        };
        cells.put(
            cursor_col,
            cursor_row,
            Glyph::new(character, colors.bg, colors.cursor_bg),
        );
    }
}

fn blend_rgb(a: RGB8, b: RGB8, t: f32) -> RGB8 {
    let t = t.clamp(0.0, 1.0);
    let mix = |x: u8, y: u8| (x as f32 * (1.0 - t) + y as f32 * t).round() as u8;
    RGB8::new(mix(a.r, b.r), mix(a.g, b.g), mix(a.b, b.b))
}

/// Soft-wrap logical lines into visual rows of `width` cells. A faint newline
/// marker occupies one cell at the end of every non-final logical line.
/// Returns `(rows, cursor_row, cursor_col)`.
fn wrap_editor_rows(
    buffer: &TextBuffer,
    width: usize,
) -> (Vec<Vec<(char, bool)>>, Vec<(usize, usize)>, usize, usize) {
    let width = width.max(1);
    let mut rows: Vec<Vec<(char, bool)>> = Vec::new();
    let mut origins: Vec<(usize, usize)> = Vec::new();
    let mut cursor_visual_row = 0;
    let mut cursor_visual_col = 0;
    for (line_index, line) in buffer.lines.iter().enumerate() {
        let is_last_line = line_index + 1 == buffer.lines.len();
        let mut cells: Vec<(char, bool)> = line.iter().map(|&c| (c, false)).collect();
        if !is_last_line {
            cells.push(('↵', true));
        }
        let line_start_row = rows.len();
        if cells.is_empty() {
            rows.push(Vec::new());
            origins.push((line_index, 0));
        } else {
            for (chunk_index, chunk) in cells.chunks(width).enumerate() {
                rows.push(chunk.to_vec());
                origins.push((line_index, (chunk_index * width).min(line.len())));
            }
            // A cursor at the end of a full final line needs a virtual next row.
            if is_last_line && cells.len() % width == 0 {
                rows.push(Vec::new());
                origins.push((line_index, line.len()));
            }
        }
        if line_index == buffer.row {
            cursor_visual_row = line_start_row + buffer.col / width;
            cursor_visual_col = buffer.col % width;
        }
    }
    if rows.is_empty() {
        rows.push(Vec::new());
        origins.push((buffer.row, 0));
    }
    if cursor_visual_row >= rows.len() {
        cursor_visual_row = rows.len() - 1;
        cursor_visual_col = rows[cursor_visual_row].len();
    }
    (rows, origins, cursor_visual_row, cursor_visual_col)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn text_buffer_from_text_round_trips_multiline_text() {
        let buffer = TextBuffer::from_text("first\n\nthird");
        assert_eq!(buffer.text(), "first\n\nthird");
        assert_eq!(buffer.cursor_position(), (2, 5));
        assert_eq!(TextBuffer::from_text("").text(), "");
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
    fn editor_soft_wraps_long_lines_and_shows_faint_newline_markers() {
        let mut buffer = TextBuffer::new();
        for c in "abcdefghij".chars() {
            buffer.insert_char(c);
        }
        buffer.insert_newline();
        buffer.insert_char('x');
        let mut cells: HashMap<(u16, u16), Glyph> = HashMap::new();
        let colors = EditorColors {
            fg: RGB8::new(220, 220, 220),
            bg: RGB8::new(10, 10, 10),
            border: RGB8::new(100, 100, 100),
            cursor_bg: RGB8::new(80, 80, 20),
        };
        let rect = Rect {
            x: 0,
            y: 0,
            width: 8,
            height: 6,
        };
        draw_editor_pane(&mut cells, rect, &buffer, "edit", colors);
        let row_text = |row: u16| -> String {
            (1..7)
                .map(|x| cells.get(&(x, row)).map(|g| g.character).unwrap_or(' '))
                .collect()
        };
        assert_eq!(row_text(1), "abcdef");
        assert_eq!(row_text(2), "ghij↵ ");
        assert_eq!(row_text(3), "x     ");
        let marker = cells.get(&(5, 2)).copied().unwrap();
        assert_eq!(marker.character, '↵');
        assert_ne!(marker.fg_color, colors.fg, "newline marker is drawn faintly");
    }

    #[test]
    fn text_buffer_word_editing_and_document_navigation_work() {
        let mut buffer = TextBuffer::from_text("alpha beta  gamma\nsecond line");
        buffer.buffer_start();
        buffer.move_word_right();
        buffer.move_word_right();
        buffer.move_word_right();
        buffer.delete_word_back();
        assert_eq!(buffer.text(), "alpha beta  \nsecond line");
        buffer.delete_word_back();
        assert_eq!(buffer.text(), "alpha \nsecond line");
        buffer.move_word_left();
        assert_eq!(buffer.cursor_position(), (0, 0));
        buffer.move_word_right();
        assert_eq!(buffer.cursor_position(), (0, 5));
        buffer.delete_word_forward();
        assert_eq!(buffer.text(), "alpha\nsecond line");
        buffer.buffer_end();
        assert_eq!(buffer.cursor_position(), (1, 11));
        buffer.buffer_start();
        assert_eq!(buffer.cursor_position(), (0, 0));
    }

    #[test]
    fn editor_cursor_moves_to_the_wrapped_visual_row() {
        let mut buffer = TextBuffer::new();
        for c in "abcdefghij".chars() {
            buffer.insert_char(c);
        }
        buffer.col = 8;
        let mut cells: HashMap<(u16, u16), Glyph> = HashMap::new();
        let colors = EditorColors {
            fg: RGB8::new(220, 220, 220),
            bg: RGB8::new(10, 10, 10),
            border: RGB8::new(100, 100, 100),
            cursor_bg: RGB8::new(80, 80, 20),
        };
        let rect = Rect {
            x: 0,
            y: 0,
            width: 8,
            height: 6,
        };
        draw_editor_pane(&mut cells, rect, &buffer, "edit", colors);
        let cursor = cells.get(&(3, 2)).copied().unwrap();
        assert_eq!(cursor.character, 'i');
        assert_eq!(cursor.bg_color, colors.cursor_bg);
    }

    #[test]
    fn wrapped_vertical_navigation_moves_by_visual_row() {
        let mut buffer = TextBuffer::new();
        for c in "abcdefghij".chars() {
            buffer.insert_char(c);
        }
        // Width 6 wraps as "abcdef" / "ghij"; cursor at row 0 col 3.
        buffer.col = 3;
        edit_buffer_with_width(&mut buffer, &Event::Key(Key::Down), Some(6));
        assert_eq!((buffer.row, buffer.col), (0, 9), "down moves to same column next visual row");
        edit_buffer_with_width(&mut buffer, &Event::Key(Key::Up), Some(6));
        assert_eq!((buffer.row, buffer.col), (0, 3));
        edit_buffer_with_width(&mut buffer, &Event::Key(Key::Down), Some(6));
        edit_buffer_with_width(&mut buffer, &Event::Key(Key::End), Some(6));
        assert_eq!(buffer.col, 10);
        edit_buffer_with_width(&mut buffer, &Event::Key(Key::Home), Some(6));
        assert_eq!(buffer.col, 6);
    }

    #[test]
    fn clicking_the_editor_maps_to_a_wrapped_line_and_column() {
        let mut buffer = TextBuffer::new();
        for c in "abcdefghij".chars() {
            buffer.insert_char(c);
        }
        editor_click_cursor(&mut buffer, 6, 4, 2, 1);
        assert_eq!((buffer.row, buffer.col), (0, 8));
        editor_click_cursor(&mut buffer, 6, 4, 4, 0);
        assert_eq!((buffer.row, buffer.col), (0, 4));
        // Clicking beyond the text clamps to the end of the logical line.
        editor_click_cursor(&mut buffer, 6, 4, 5, 1);
        assert_eq!((buffer.row, buffer.col), (0, 10));
    }

    #[test]
    fn unfocused_editor_hides_cursor_but_focused_editor_shows_it() {
        let buffer = TextBuffer::new();
        let colors = EditorColors {
            fg: RGB8::new(220, 220, 220),
            bg: RGB8::new(10, 10, 10),
            border: RGB8::new(100, 100, 100),
            cursor_bg: RGB8::new(80, 80, 20),
        };
        let rect = Rect { x: 0, y: 0, width: 8, height: 5 };
        let mut unfocused: HashMap<(u16, u16), Glyph> = HashMap::new();
        draw_editor_pane_with_focus(&mut unfocused, rect, &buffer, "edit", colors, false);
        assert_ne!(unfocused.get(&(1, 1)).unwrap().bg_color, colors.cursor_bg);
        let mut focused: HashMap<(u16, u16), Glyph> = HashMap::new();
        draw_editor_pane_with_focus(&mut focused, rect, &buffer, "edit", colors, true);
        assert_eq!(focused.get(&(1, 1)).unwrap().bg_color, colors.cursor_bg);
    }

    #[test]
    fn wrapped_text_rows_wrap_and_report_the_visual_cursor() {
        let mut buffer = TextBuffer::new();
        for c in "abcdefghij".chars() {
            buffer.insert_char(c);
        }
        buffer.col = 8;
        let (rows, cursor) = wrapped_text_rows(&buffer, 6);
        assert_eq!(rows, vec!["abcdef", "ghij"]);
        assert_eq!(cursor, (1, 2));
        buffer.insert_newline();
        let (rows, cursor) = wrapped_text_rows(&buffer, 6);
        assert!(rows.iter().any(|row| row.contains('↵')));
        assert!(cursor.0 < rows.len());
    }

    #[test]
    fn rect_inner_and_contains() {
        let rect = Rect {
            x: 2,
            y: 3,
            width: 10,
            height: 5,
        };
        assert_eq!(rect.inner().x, 3);
        assert_eq!(rect.inner().width, 8);
        assert!(rect.contains(2, 3));
        assert!(!rect.contains(12, 3));
        assert!(!rect.contains(2, 8));
    }

    #[test]
    fn region_contains_its_box() {
        let region = Region {
            number: 1,
            world_min: WorldSquare::new(1, 2),
            world_max: WorldSquare::new(3, 4),
            screen_min: ScreenBufferSquare::new(0, 0),
            screen_max: ScreenBufferSquare::new(1, 1),
        };
        assert!(region.contains(WorldSquare::new(2, 3)));
        assert!(!region.contains(WorldSquare::new(4, 3)));
    }
}

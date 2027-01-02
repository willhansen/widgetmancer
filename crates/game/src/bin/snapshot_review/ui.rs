//! Pure text/layout builders for the reviewer UI: title, queue rows, and modal
//! form geometry. Terminal painting stays in `main.rs`.

use rgb::RGB8;
use game::review_ui::Rect;
use terminal_rendering::glyph::Glyph;

use crate::model::{CellGrid, SnapshotMetrics};

pub(crate) struct TitleData<'a> {
    pub(crate) term_width: u16,
    pub(crate) position: Option<(usize, usize)>,
    pub(crate) number: &'a str,
    pub(crate) dirty_note: bool,
    pub(crate) dirty_regions: bool,
    pub(crate) reference_label: &'a str,
    pub(crate) metrics: &'a SnapshotMetrics,
}

pub(crate) fn title_text(data: &TitleData<'_>) -> String {
    let position = data
        .position
        .map(|(index, total)| format!(" ({}/{})", index + 1, total))
        .unwrap_or_default();
    let mut dirty_parts = Vec::new();
    if data.dirty_note {
        dirty_parts.push("note");
    }
    if data.dirty_regions {
        dirty_parts.push("regions");
    }
    let dirty = if dirty_parts.is_empty() {
        "clean".to_string()
    } else {
        format!("DIRTY({})", dirty_parts.join(","))
    };
    let total = data.metrics.breakdown.total();
    let change = if total == 0 {
        "matches".to_string()
    } else {
        format!("{total} changed")
    };
    let segments = [
        dirty,
        format!("ref={}", data.reference_label),
        change,
    ];
    let prefix = format!("Snapshot {}{position} [", data.number);
    let width = data.term_width as usize;
    let mut title = prefix;
    for segment in segments {
        let separator = if title.ends_with('[') { "" } else { " | " };
        if title.chars().count() + separator.chars().count() + segment.chars().count() + 1 <= width {
            title.push_str(separator);
            title.push_str(&segment);
        }
    }
    title.push(']');
    if title.chars().count() > width && width > 0 {
        title = title.chars().take(width.saturating_sub(1)).collect();
        title.push('…');
    }
    title
}

pub(crate) fn modal_width(term_width: u16, desired_width: u16) -> u16 {
    desired_width
        .min(term_width.saturating_sub(2))
        .max(20)
        .min(term_width)
}

pub(crate) fn put_text_at(
    cells: &mut CellGrid,
    term_width: u16,
    term_height: u16,
    x: u16,
    y: u16,
    text: &str,
    fg: RGB8,
    bg: RGB8,
    max_width: u16,
) {
    if y >= term_height {
        return;
    }
    for (offset, ch) in text.chars().enumerate() {
        let cx = x + offset as u16;
        if offset as u16 >= max_width || cx >= term_width {
            break;
        }
        cells.insert(cx, y, Glyph::new(ch, fg, bg));
    }
}

pub(crate) fn fill_rect(
    cells: &mut CellGrid,
    term_width: u16,
    term_height: u16,
    x: u16,
    y: u16,
    width: u16,
    height: u16,
    fg: RGB8,
    bg: RGB8,
) {
    let max_x = x.saturating_add(width).min(term_width);
    let max_y = y.saturating_add(height).min(term_height);
    for cy in y..max_y {
        for cx in x..max_x {
            cells.insert(cx, cy, Glyph::new(' ', fg, bg));
        }
    }
}

pub(crate) fn draw_box(
    cells: &mut CellGrid,
    rect: Rect,
    border: RGB8,
    bg: RGB8,
    interior_fg: RGB8,
) {
    for row in 0..rect.height {
        for col in 0..rect.width {
            let ch = if row == 0 || row == rect.height - 1 {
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
            let fg = if ch == ' ' { interior_fg } else { border };
            cells.insert(rect.x + col, rect.y + row, Glyph::new(ch, fg, bg));
        }
    }
}

pub(crate) fn draw_modal_box(
    cells: &mut CellGrid,
    term_width: u16,
    term_height: u16,
    title: &str,
    lines: &[String],
    desired_width: u16,
) {
    let width = modal_width(term_width, desired_width);
    let height = (lines.len() as u16 + 3)
        .min(term_height.saturating_sub(2))
        .max(4)
        .min(term_height);
    if width == 0 || height == 0 {
        return;
    }
    let x = term_width.saturating_sub(width) / 2;
    let y = term_height.saturating_sub(height) / 2;
    draw_modal_box_at(
        cells,
        term_width,
        term_height,
        Rect { x, y, width, height },
        title,
        lines,
    );
}

pub(crate) fn draw_modal_box_at(
    cells: &mut CellGrid,
    term_width: u16,
    term_height: u16,
    rect: Rect,
    title: &str,
    lines: &[String],
) {
    if rect.width == 0 || rect.height == 0 {
        return;
    }
    let fg = RGB8::new(230, 232, 242);
    let bg = RGB8::new(24, 26, 40);
    let border = RGB8::new(220, 190, 90);
    draw_box(cells, rect, border, bg, border);
    put_text_at(
        cells,
        term_width,
        term_height,
        rect.x + 2,
        rect.y,
        &format!(" {title} "),
        border,
        bg,
        rect.width.saturating_sub(4),
    );
    for (index, line) in lines.iter().enumerate().take(rect.height as usize - 2) {
        let row = rect.y + 1 + index as u16;
        put_text_at(
            cells,
            term_width,
            term_height,
            rect.x + 1,
            row,
            line,
            fg,
            bg,
            rect.width.saturating_sub(2),
        );
    }
}

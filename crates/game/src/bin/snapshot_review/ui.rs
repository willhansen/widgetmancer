//! Pure text/layout builders for the reviewer UI: title, queue rows, and modal
//! form geometry. Terminal painting stays in `main.rs`.

use std::collections::HashMap;

use game::review_ui::{self, TextBuffer};
use rgb::RGB8;
use terminal_rendering::glyph::Glyph;

use crate::model::{SnapshotMetrics, SnapshotView};

pub(crate) struct TitleData<'a> {
    pub(crate) term_width: u16,
    pub(crate) position: Option<(usize, usize)>,
    pub(crate) number: &'a str,
    pub(crate) solved: bool,
    pub(crate) dirty_note: bool,
    pub(crate) dirty_regions: bool,
    pub(crate) focus_image: bool,
    pub(crate) approved_flag: bool,
    pub(crate) overlay_on: bool,
    pub(crate) alternate: bool,
    pub(crate) reference_label: &'a str,
    pub(crate) archive_label: &'a str,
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
    let diff = if data.metrics.breakdown.ignored > 0 {
        format!(
            "diff g{} k{} i{}",
            data.metrics.breakdown.gated,
            data.metrics.breakdown.known_bad,
            data.metrics.breakdown.ignored
        )
    } else {
        format!(
            "diff g{} k{}",
            data.metrics.breakdown.gated, data.metrics.breakdown.known_bad
        )
    };
    let segments = [
        if data.solved { "SOLVED".to_string() } else { "OPEN".to_string() },
        dirty,
        format!("focus:{}", if data.focus_image { "image" } else { "note" }),
        format!("flag:{}", data.approved_flag),
        format!("ref={}", data.reference_label),
        format!(
            "Δ{}",
            data.metrics
                .candidate_delta
                .map_or("-".to_string(), |delta| delta.to_string())
        ),
        diff,
        format!("archive={}", data.archive_label),
        format!(
            "regions b{}(u{}) cut{}",
            data.metrics.bad, data.metrics.unlinked, data.metrics.cutouts
        ),
        format!("overlay:{}", if data.overlay_on { "on" } else { "off" }),
    ];
    let _ = data.alternate;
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

pub(crate) fn queue_entry_line(
    view: &SnapshotView,
    metrics: &SnapshotMetrics,
    position: usize,
    is_current: bool,
    is_reviewed: bool,
    note_dirty: bool,
) -> String {
    let marker = if is_current { ">" } else { " " };
    let reviewed = if is_reviewed { "*" } else { " " };
    let dirty = if view.regions_dirty() || note_dirty {
        " DIRTY"
    } else {
        ""
    };
    let reference = view.primary_reference();
    format!(
        "{marker}{reviewed} {:>4} {} {} ref={} archive={} diff={} regions={}{}",
        position + 1,
        view.number,
        if view.solved { "SOLVED" } else { "OPEN  " },
        reference.label(),
        view.approval.state.short_label(),
        metrics.breakdown.total(),
        metrics.bad,
        dirty
    )
}

pub(crate) struct FormField<'a> {
    pub(crate) label: &'a str,
    pub(crate) buffer: &'a TextBuffer,
    pub(crate) focused: bool,
}

pub(crate) fn modal_width(term_width: u16, desired_width: u16) -> u16 {
    desired_width
        .min(term_width.saturating_sub(2))
        .max(20)
        .min(term_width)
}

pub(crate) fn put_text_at(
    cells: &mut HashMap<(u16, u16), Glyph>,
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
        cells.insert((cx, y), Glyph::new(ch, fg, bg));
    }
}

#[allow(clippy::too_many_arguments)]
pub(crate) fn draw_form_modal_box(
    cells: &mut HashMap<(u16, u16), Glyph>,
    term_width: u16,
    term_height: u16,
    title: &str,
    header: &[String],
    fields: &[FormField],
    footer: &[String],
    desired_width: u16,
) {
    #[derive(Clone)]
    struct Row {
        text: String,
        cursor: Option<usize>,
    }
    let width = modal_width(term_width, desired_width);
    let inner_width = width.saturating_sub(2) as usize;
    if width == 0 || inner_width == 0 || term_height == 0 {
        return;
    }
    let mut rows: Vec<Row> = header
        .iter()
        .map(|line| Row {
            text: line.clone(),
            cursor: None,
        })
        .collect();
    for field in fields {
        let label: String = field
            .label
            .chars()
            .take(inner_width.saturating_sub(3))
            .collect();
        let prefix_width = 2 + label.chars().count();
        let field_width = inner_width.saturating_sub(prefix_width).max(1);
        let (wrapped, (cursor_row, cursor_col)) =
            review_ui::wrapped_text_rows(field.buffer, field_width);
        let max_rows = 4usize;
        let scroll = if cursor_row >= max_rows {
            cursor_row + 1 - max_rows
        } else {
            0
        };
        let end = (scroll + max_rows).min(wrapped.len().max(1));
        for row_index in scroll..end {
            let content = wrapped.get(row_index).map(String::as_str).unwrap_or("");
            let marker = if field.focused { "> " } else { "  " };
            let mut text = String::new();
            text.push_str(marker);
            if row_index == scroll {
                text.push_str(&label);
            } else {
                text.extend(std::iter::repeat(' ').take(label.chars().count()));
            }
            text.push_str(content);
            let cursor = (row_index == cursor_row).then(|| prefix_width + cursor_col);
            rows.push(Row { text, cursor });
        }
    }
    let footer_len = footer.len();
    rows.extend(footer.iter().map(|line| Row {
        text: line.clone(),
        cursor: None,
    }));

    let height = (rows.len() as u16 + 3)
        .min(term_height.saturating_sub(2))
        .max(4)
        .min(term_height);
    let visible_rows = height.saturating_sub(2) as usize;
    if rows.len() > visible_rows {
        let keep_footer = footer_len.min(visible_rows);
        let keep_head = visible_rows.saturating_sub(keep_footer);
        let mut trimmed: Vec<Row> = rows.iter().take(keep_head.min(rows.len())).cloned().collect();
        if keep_footer > 0 {
            trimmed.extend(
                rows[rows.len().saturating_sub(keep_footer)..]
                    .iter()
                    .cloned(),
            );
        }
        rows = trimmed;
    }

    let x = term_width.saturating_sub(width) / 2;
    let y = term_height.saturating_sub(height) / 2;
    let fg = RGB8::new(230, 232, 242);
    let bg = RGB8::new(24, 26, 40);
    let border = RGB8::new(220, 190, 90);
    draw_border(cells, x, y, width, height, border, bg);
    put_text_at(
        cells,
        term_width,
        term_height,
        x + 2,
        y,
        &format!(" {title} "),
        border,
        bg,
        width.saturating_sub(4),
    );
    for (row_index, row) in rows.iter().take(visible_rows).enumerate() {
        let cell_y = y + 1 + row_index as u16;
        for (col, ch) in row.text.chars().take(inner_width).enumerate() {
            cells.insert((x + 1 + col as u16, cell_y), Glyph::new(ch, fg, bg));
        }
        if let Some(cursor_col) = row.cursor {
            if cursor_col < inner_width {
                let ch = row.text.chars().nth(cursor_col).unwrap_or(' ');
                cells.insert(
                    (x + 1 + cursor_col as u16, cell_y),
                    Glyph::new(ch, bg, RGB8::new(150, 150, 60)),
                );
            }
        }
    }
}

fn draw_border(
    cells: &mut HashMap<(u16, u16), Glyph>,
    x: u16,
    y: u16,
    width: u16,
    height: u16,
    border: RGB8,
    bg: RGB8,
) {
    for row in 0..height {
        for col in 0..width {
            let ch = if row == 0 || row == height - 1 {
                if col == 0 || col == width - 1 {
                    '+'
                } else {
                    '-'
                }
            } else if col == 0 || col == width - 1 {
                '|'
            } else {
                ' '
            };
            cells.insert((x + col, y + row), Glyph::new(ch, border, bg));
        }
    }
}

pub(crate) fn draw_modal_box(
    cells: &mut HashMap<(u16, u16), Glyph>,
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
    let fg = RGB8::new(230, 232, 242);
    let bg = RGB8::new(24, 26, 40);
    let border = RGB8::new(220, 190, 90);
    draw_border(cells, x, y, width, height, border, bg);
    put_text_at(
        cells,
        term_width,
        term_height,
        x + 2,
        y,
        &format!(" {title} "),
        border,
        bg,
        width.saturating_sub(4),
    );
    for (index, line) in lines.iter().enumerate().take(height as usize - 2) {
        let row = y + 1 + index as u16;
        put_text_at(
            cells,
            term_width,
            term_height,
            x + 1,
            row,
            line,
            fg,
            bg,
            width.saturating_sub(2),
        );
    }
}

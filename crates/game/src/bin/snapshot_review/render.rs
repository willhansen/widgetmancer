//! Pure layout, crop, overlay, diff-pane, and wrapping helpers for
//! `snapshot_review`. No fixture or filesystem state lives here.

use rgb::RGB8;
use game::game::snapshot::debug;
use game::review_ui::{self, blank_glyph, tint_glyph};
use terminal_rendering::glyph::Glyph;

use crate::model::*;

// --- crop & panes ---

/// An exclusive character-cell rectangle, shared by all three panes.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Crop {
    pub(crate) x0: usize,
    pub(crate) x1: usize,
    pub(crate) y0: usize,
    pub(crate) y1: usize,
}

impl Crop {
    pub(crate) fn width(&self) -> usize {
        self.x1.saturating_sub(self.x0)
    }

    pub(crate) fn height(&self) -> usize {
        self.y1.saturating_sub(self.y0)
    }
}

/// The crop shown in a pane: as much of the frame as the pane fits, centered on
/// `focus` (or the frame center with no focus) and clamped to the frame. The
/// left edge is snapped even so two-column squares stay aligned.
/// True for a cell that renders as nothing: a space on the black background.
/// Such cells define the trim-able blank margins of a captured frame.
fn is_blank_glyph(glyph: &Glyph) -> bool {
    glyph.character == ' ' && glyph.bg_color == RGB8::new(0, 0, 0)
}

/// Bounding box of all non-blank character cells across the displayed buffers.
/// Edges that are entirely blank are trimmed so panning cannot enter them. If
/// every cell is blank, the full frame is kept.
pub(crate) fn visible_frame_bounds(buffers: &[&[Vec<Glyph>]]) -> Crop {
    let width = buffers.iter().map(|b| b.len()).max().unwrap_or(0);
    let height = buffers
        .iter()
        .filter_map(|b| b.first().map(Vec::len))
        .max()
        .unwrap_or(0);
    let mut min_x = width;
    let mut max_x = 0usize;
    let mut min_y = height;
    let mut max_y = 0usize;
    let mut found = false;
    for buffer in buffers {
        for (x, column) in buffer.iter().enumerate() {
            for (y, glyph) in column.iter().enumerate() {
                if is_blank_glyph(glyph) {
                    continue;
                }
                found = true;
                min_x = min_x.min(x);
                max_x = max_x.max(x);
                min_y = min_y.min(y);
                max_y = max_y.max(y);
            }
        }
    }
    if !found {
        return Crop {
            x0: 0,
            x1: width,
            y0: 0,
            y1: height,
        };
    }
    // Snap the horizontal bounds to whole two-character world squares.
    let x0 = min_x & !1;
    let x1 = ((max_x + 2) & !1).min(width);
    Crop {
        x0,
        x1: x1.max(x0 + 1),
        y0: min_y,
        y1: max_y + 1,
    }
}

/// `window_crop` inside an arbitrary frame bounds rectangle (used after blank
/// edge trimming). Returns coordinates in the original frame space.
pub(crate) fn window_crop_in(
    frame: Crop,
    pane_width: usize,
    pane_height: usize,
    focus: Option<(usize, usize, usize, usize)>,
) -> Crop {
    let frame_width = frame.width();
    let frame_height = frame.height();
    let mut width = frame_width.min(pane_width.max(1));
    width -= width & 1;
    let height = frame_height.min(pane_height.max(1));

    let (cx, cy) = match focus {
        Some((fx0, fy0, fx1, fy1)) => ((fx0 + fx1) / 2, (fy0 + fy1) / 2),
        None => (frame.x0 + frame_width / 2, frame.y0 + frame_height / 2),
    };
    let rel_cx = cx.saturating_sub(frame.x0);
    let rel_cy = cy.saturating_sub(frame.y0);

    let max_rel_x0 = frame_width.saturating_sub(width);
    let rel_x0 = rel_cx.saturating_sub(width / 2).min(max_rel_x0) & !1;
    let max_rel_y0 = frame_height.saturating_sub(height);
    let rel_y0 = rel_cy.saturating_sub(height / 2).min(max_rel_y0);

    Crop {
        x0: frame.x0 + rel_x0,
        x1: frame.x0 + rel_x0 + width,
        y0: frame.y0 + rel_y0,
        y1: frame.y0 + rel_y0 + height,
    }
}

pub(crate) fn window_crop(
    frame_width: usize,
    frame_height: usize,
    pane_width: usize,
    pane_height: usize,
    focus: Option<(usize, usize, usize, usize)>,
) -> Crop {
    window_crop_in(
        Crop {
            x0: 0,
            x1: frame_width,
            y0: 0,
            y1: frame_height,
        },
        pane_width,
        pane_height,
        focus,
    )
}

// --- note ---

pub(crate) fn golden_status_marker(status: &str) -> char {
    match status {
        "good" => 'G',
        "bad" => 'B',
        _ => '?',
    }
}

pub(crate) fn golden_label_colors(status: &str, selected: bool) -> (RGB8, RGB8) {
    if selected {
        return (
            review_ui::REGION_SELECTED_LABEL_FG,
            review_ui::REGION_SELECTED_LABEL_BG,
        );
    }
    match status {
        "good" => (RGB8::new(0, 0, 0), RGB8::new(60, 190, 90)),
        _ => (RGB8::new(255, 255, 255), RGB8::new(170, 35, 35)),
    }
}

pub(crate) fn draw_selected_border(
    pane: &mut [Vec<Glyph>],
    crop: &Crop,
    bounds: &[i32; 4],
) {
    let width = crop.width() as i32;
    let height = crop.height() as i32;
    let x0 = 2 * bounds[0] - crop.x0 as i32;
    let x1 = 2 * bounds[2] + 1 - crop.x0 as i32;
    let y0 = bounds[1] - crop.y0 as i32;
    let y1 = bounds[3] - crop.y0 as i32;
    let fg = review_ui::REGION_SELECTED_LABEL_BG;
    let bg = RGB8::new(30, 28, 0);
    let put = |pane: &mut [Vec<Glyph>], x: i32, y: i32, ch: char| {
        if x < 0 || y < 0 || x >= width || y >= height {
            return;
        }
        pane[x as usize][y as usize] = Glyph::new(ch, fg, bg);
    };
    if x1 >= x0 && y1 >= y0 {
        for x in x0..=x1 {
            put(pane, x, y0, '─');
            put(pane, x, y1, '─');
        }
        for y in y0..=y1 {
            put(pane, x0, y, '│');
            put(pane, x1, y, '│');
        }
        put(pane, x0, y0, '┌');
        put(pane, x1, y0, '┐');
        put(pane, x0, y1, '└');
        put(pane, x1, y1, '┘');
    }
}

/// Precomputed per-character-cell overlay tints for one crop, shared by every
/// pane rendered in a frame. Each screen square is classified once instead of
/// rescanning all regions for every character cell of every pane.
type OverlayTints = Vec<Vec<Option<(RGB8, f32)>>>;

pub(crate) fn build_overlay_tints(
    crop: &Crop,
    golden_regions: &[debug::GoldenRegion],
    selected: Option<usize>,
) -> OverlayTints {
    let width = crop.width();
    let height = crop.height();
    let mut tints: OverlayTints = vec![vec![None; height]; width];
    let sx0 = (crop.x0 / 2) as i32;
    let sx1 = if crop.x1 == 0 {
        -1
    } else {
        ((crop.x1 - 1) / 2) as i32
    };
    for sy in crop.y0..crop.y1 {
        let sy_i = sy as i32;
        for sx in sx0..=sx1 {
            let contains = |bounds: &[i32; 4]| {
                sx >= bounds[0] && sx <= bounds[2] && sy_i >= bounds[1] && sy_i <= bounds[3]
            };
            let selected_contains = selected
                .and_then(|index| golden_regions.get(index))
                .is_some_and(|region| contains(&region.bounds));
            let good_index = golden_regions
                .iter()
                .rposition(|region| region.status == "good" && contains(&region.bounds));
            let bad_index = golden_regions
                .iter()
                .rposition(|region| region.status == "bad" && contains(&region.bounds));
            let tint = if selected_contains {
                Some((
                    review_ui::REGION_SELECTED_TINT,
                    review_ui::REGION_SELECTED_TINT_STRENGTH,
                ))
            } else if let Some(index) = good_index {
                Some(golden_region_tint(&golden_regions[index]))
            } else if let Some(index) = bad_index {
                Some(golden_region_tint(&golden_regions[index]))
            } else {
                None
            };
            if tint.is_none() {
                continue;
            }
            for cx_i in [2 * sx, 2 * sx + 1] {
                let cx = cx_i as usize;
                if cx < crop.x0 || cx >= crop.x1 {
                    continue;
                }
                tints[cx - crop.x0][sy - crop.y0] = tint;
            }
        }
    }
    tints
}

pub(crate) fn build_overlay_pane_with_tints(
    source: &[Vec<Glyph>],
    crop: &Crop,
    golden_regions: &[debug::GoldenRegion],
    overlay_on: bool,
    selected: Option<usize>,
    next_region_number: u32,
    drag_good: bool,
    drag_preview: Option<[i32; 4]>,
    drag_tint: (RGB8, f32),
    tints: Option<&OverlayTints>,
) -> Vec<Vec<Glyph>> {
    let width = crop.width();
    let height = crop.height();
    let mut pane = vec![vec![blank_glyph(); height]; width];
    let in_bounds = |bounds: &[i32; 4], cx: usize, cy: usize| {
        let sx = (cx / 2) as i32;
        let sy = cy as i32;
        sx >= bounds[0] && sx <= bounds[2] && sy >= bounds[1] && sy <= bounds[3]
    };
    for cx in crop.x0..crop.x1 {
        for cy in crop.y0..crop.y1 {
            let mut glyph = source[cx][cy];
            if let Some(tints) = tints {
                if let Some(Some((color, strength))) = tints
                    .get(cx - crop.x0)
                    .and_then(|column| column.get(cy - crop.y0))
                {
                    glyph = tint_glyph(glyph, *color, *strength);
                }
            }
            if let Some(bounds) = drag_preview {
                if in_bounds(&bounds, cx, cy) {
                    glyph = tint_glyph(glyph, drag_tint.0, drag_tint.1);
                }
            }
            pane[cx - crop.x0][cy - crop.y0] = glyph;
        }
    }
    if overlay_on {
        if let Some(bounds) = selected.and_then(|index| golden_regions.get(index).map(|r| r.bounds)) {
            draw_selected_border(&mut pane, crop, &bounds);
        }
    }
    let mut draw_label = |bounds: &[i32; 4], label: &str, status: &str, is_selected: bool| {
        let px = 2 * bounds[0] - crop.x0 as i32;
        let mut py = bounds[1] - crop.y0 as i32;
        if px < 0 || py < 0 {
            return;
        }
        if py > 0 {
            py -= 1;
        }
        if py >= height as i32 {
            return;
        }
        let (fg, bg) = golden_label_colors(status, is_selected);
        for (offset, ch) in label.chars().enumerate() {
            let x = px + offset as i32;
            if x >= 0 && (x as usize) < width {
                pane[x as usize][py as usize] = Glyph::new(ch, fg, bg);
            }
        }
    };
    if overlay_on {
        for (index, region) in golden_regions.iter().enumerate() {
            if region.status != "bad" && region.status != "good" {
                continue;
            }
            let label = format!("{}:{}", region.number, golden_status_marker(&region.status));
            draw_label(&region.bounds, &label, &region.status, selected == Some(index));
        }
    }
    if let Some(bounds) = drag_preview {
        let (label, status) = if drag_good {
            (format!("{}:G", next_region_number), "good")
        } else {
            (format!("{}:B", next_region_number), "bad")
        };
        draw_label(&bounds, &label, status, true);
    }
    pane
}

#[cfg(test)]
pub(crate) fn build_overlay_pane(
    source: &[Vec<Glyph>],
    crop: &Crop,
    golden_regions: &[debug::GoldenRegion],
    overlay_on: bool,
    selected: Option<usize>,
    next_region_number: u32,
    drag_good: bool,
    drag_preview: Option<[i32; 4]>,
) -> Vec<Vec<Glyph>> {
    let tints = overlay_on.then(|| build_overlay_tints(crop, golden_regions, selected));
    build_overlay_pane_with_tints(
        source,
        crop,
        golden_regions,
        overlay_on,
        selected,
        next_region_number,
        drag_good,
        drag_preview,
        (
            review_ui::REGION_DRAG_TINT,
            review_ui::REGION_DRAG_TINT_STRENGTH,
        ),
        tints.as_ref(),
    )
}

pub(crate) fn golden_region_tint(region: &debug::GoldenRegion) -> (RGB8, f32) {
    match region.status.as_str() {
        "good" => (RGB8::new(60, 220, 90), 0.20),
        _ => (RGB8::new(255, 80, 60), 0.35),
    }
}

/// Diff pane: current render with changed characters highlighted in
/// red/magenta so the changed area reads at a glance.
pub(crate) fn build_diff_pane(
    before: &[Vec<Glyph>],
    after: &[Vec<Glyph>],
    crop: &Crop,
    regions: &[debug::GoldenRegion],
) -> Vec<Vec<Glyph>> {
    let width = crop.width();
    let height = crop.height();
    let mut pane = vec![vec![blank_glyph(); height]; width];
    let sx0 = (crop.x0 / 2) as i32;
    let sx1 = if crop.x1 == 0 {
        -1
    } else {
        ((crop.x1 - 1) / 2) as i32
    };
    for sy in crop.y0..crop.y1 {
        for sx in sx0..=sx1 {
            let class = debug::classify_screen_square(regions, sx, sy as i32);
            for cx_i in [2 * sx, 2 * sx + 1] {
                let cx = cx_i as usize;
                if cx < crop.x0 || cx >= crop.x1 {
                    continue;
                }
                let glyph = after[cx][sy];
                pane[cx - crop.x0][sy - crop.y0] =
                    if !glyphs_visibly_equal(&before[cx][sy], &glyph) {
                        let (color, strength) = match class {
                            debug::DiffClass::Gated => (RGB8::new(255, 40, 90), 0.55),
                            debug::DiffClass::KnownBad => (RGB8::new(255, 170, 50), 0.45),
                            debug::DiffClass::Ignored => (RGB8::new(120, 120, 120), 0.35),
                        };
                        tint_glyph(glyph, color, strength)
                    } else {
                        glyph
                    };
            }
        }
    }
    pane
}

#[cfg(test)]
pub(crate) fn choose_layout(
    region_cols: usize,
    rows: usize,
    frame_width: usize,
    frame_height: usize,
) -> (bool, usize, usize) {
    choose_layout_n(region_cols, rows, frame_width, frame_height, 3)
}

pub(crate) fn choose_layout_n(
    region_cols: usize,
    rows: usize,
    frame_width: usize,
    frame_height: usize,
    panes: usize,
) -> (bool, usize, usize) {
    let panes = panes.max(1);
    let mut side_w = region_cols.saturating_sub(panes - 1) / panes;
    side_w -= side_w & 1;
    let side_h = rows;

    let stack_w = region_cols - (region_cols & 1);
    let stack_h = rows.saturating_sub(panes - 1) / panes;

    let visible = |w: usize, h: usize| frame_width.min(w) * frame_height.min(h);
    if visible(side_w, side_h) >= visible(stack_w, stack_h) {
        (true, side_w.max(2), side_h.max(1))
    } else {
        (false, stack_w.max(2), stack_h.max(1))
    }
}

/// Greedy word-wrap `text` to `width` characters, preserving blank lines.
/// Words longer than `width` are hard-broken.
pub(crate) fn wrap_text(text: &str, width: usize) -> Vec<String> {
    if width == 0 {
        return Vec::new();
    }
    let mut out = Vec::new();
    for raw in text.lines() {
        if raw.trim().is_empty() {
            out.push(String::new());
            continue;
        }
        let mut line = String::new();
        for word in raw.split_whitespace() {
            let mut word = word.to_string();
            while word.chars().count() > width {
                if !line.is_empty() {
                    out.push(std::mem::take(&mut line));
                }
                let head: String = word.chars().take(width).collect();
                out.push(head);
                word = word.chars().skip(width).collect();
            }
            if line.is_empty() {
                line = word;
            } else if line.chars().count() + 1 + word.chars().count() <= width {
                line.push(' ');
                line.push_str(&word);
            } else {
                out.push(std::mem::take(&mut line));
                line = word;
            }
        }
        out.push(line);
    }
    out
}


/// Apply a pan offset to a focus-centered crop and clamp it to `frame`.
/// Returns the clamped crop and the actually applied pan offset.
pub(crate) fn pan_crop_in(
    mut crop: Crop,
    frame: Crop,
    pan: (i32, i32),
) -> (Crop, (i32, i32)) {
    let width = crop.width();
    let height = crop.height();
    let mut applied_x = 0i32;
    let mut applied_y = 0i32;
    if width < frame.width() {
        let max_x0 = (frame.x1 - width) as i32;
        let desired = (crop.x0 as i32 + pan.0).clamp(frame.x0 as i32, max_x0);
        let rel = (desired - frame.x0 as i32) & !1;
        let x0 = frame.x0 as i32 + rel;
        applied_x = x0 - crop.x0 as i32;
        crop.x0 = x0 as usize;
        crop.x1 = crop.x0 + width;
    }
    if height < frame.height() {
        let max_y0 = (frame.y1 - height) as i32;
        let desired = (crop.y0 as i32 + pan.1).clamp(frame.y0 as i32, max_y0);
        applied_y = desired - crop.y0 as i32;
        crop.y0 = desired as usize;
        crop.y1 = crop.y0 + height;
    }
    (crop, (applied_x, applied_y))
}

pub(crate) fn pan_crop(
    crop: Crop,
    frame_width: usize,
    frame_height: usize,
    pan: (i32, i32),
) -> (Crop, (i32, i32)) {
    pan_crop_in(
        crop,
        Crop {
            x0: 0,
            x1: frame_width,
            y0: 0,
            y1: frame_height,
        },
        pan,
    )
}

/// Compute the new scroll offset for a list so `selection` remains visible,
/// scrolling only when it comes within `margin` rows of the viewport edge.
pub(crate) fn scroll_with_margin(
    selection: usize,
    scroll: usize,
    total: usize,
    visible: usize,
    margin: usize,
) -> usize {
    if total <= visible || visible == 0 {
        return 0;
    }
    let max_scroll = total - visible;
    let margin = margin.min(visible.saturating_sub(1) / 2);
    let mut next = scroll.min(max_scroll);
    if selection < next + margin {
        next = selection.saturating_sub(margin);
    } else if selection >= next + visible - margin {
        next = selection + margin + 1 - visible;
    }
    next.min(max_scroll)
}

/// Number of visibly differing character cells outside the shared crop, so the
/// UI can warn that the current view is hiding some of the diff.
pub(crate) fn off_crop_diff_count_in(
    frame: &Crop,
    before: &[Vec<Glyph>],
    after: &[Vec<Glyph>],
    crop: &Crop,
) -> usize {
    let width = before.len().min(after.len()).min(frame.x1);
    let mut count = 0;
    for x in frame.x0..width {
        let height = before[x].len().min(after[x].len()).min(frame.y1);
        for y in frame.y0..height {
            if x >= crop.x0 && x < crop.x1 && y >= crop.y0 && y < crop.y1 {
                continue;
            }
            if !glyphs_visibly_equal(&before[x][y], &after[x][y]) {
                count += 1;
            }
        }
    }
    count
}

pub(crate) fn off_crop_diff_count(
    before: &[Vec<Glyph>],
    after: &[Vec<Glyph>],
    crop: &Crop,
) -> usize {
    let width = before.len();
    let height = before.first().map_or(0, Vec::len);
    off_crop_diff_count_in(
        &Crop {
            x0: 0,
            x1: width,
            y0: 0,
            y1: height,
        },
        before,
        after,
        crop,
    )
}

use super::*;

pub(crate) struct SidebarLine {
    pub(crate) segments: Vec<(String, RGB8)>,
    pub(crate) selected: bool,
}

impl SidebarLine {
    pub(crate) fn plain(text: String, fg: RGB8, selected: bool) -> Self {
        SidebarLine {
            segments: vec![(text, fg)],
            selected,
        }
    }
}

impl ReviewApp {
    pub(crate) fn draw(&mut self, out: &mut impl Write) -> Result<(), String> {
        if !self.dirty {
            return Ok(());
        }
        self.dirty = false;
        if self.views.is_empty() || self.term_width == 0 || self.term_height == 0 {
            return Ok(());
        }

        let mut cells = CellGrid::new(self.term_width, self.term_height);
        let layout = self.frame_layout();
        let hint_lines = &layout.hint_lines;
        let hints_height = hint_lines.len() as u16;
        let status_height = layout.status_height;
        let main_bottom = layout.main_bottom;
        let sidebar = layout.sidebar;
        let left_width = sidebar.map_or(self.term_width, |rect| rect.x);
        self.clamp_sidebar_scrolls();

        let metrics = self.current_metrics();
        let title = self.title_for(&metrics);
        self.put_line(&mut cells, 0, &title, TITLE_FG, TITLE_BG);

        let drag_preview = match self.gesture {
            Some(Gesture::Create { anchor, current, .. }) => Some([
                anchor.0.min(current.0),
                anchor.1.min(current.1),
                anchor.0.max(current.0),
                anchor.1.max(current.1),
            ]),
            _ => None,
        };
        let drag_focus_override = match self.gesture {
            Some(Gesture::Region(RegionDrag::Move { index, original, .. }))
            | Some(Gesture::Region(RegionDrag::Resize { index, original, .. })) => {
                Some((index, original))
            }
            _ => None,
        };
        let (panes, origins, current_pane_index, crop, pane_width, pane_height, applied_pan) = {
            let view = self.current();
            let reference = view.active_reference(self.active.alternate_reference);
            let reference_name = reference.label();
            let frame_bounds =
                visible_frame_bounds(&[reference.buffer, &view.after, &view.candidate]);
            let frame_width = frame_bounds.width();
            let frame_height = frame_bounds.height();
            let region_cols = left_width as usize;
            let rows = main_bottom.saturating_sub(2) as usize;
            let show_diff = metrics.breakdown.total() > 0;
            let candidate_pane = if reference.kind == ReferenceKind::Approved
                && metrics.candidate_delta.is_some_and(|delta| delta > 0)
                && !metrics.same_as_current
            {
                metrics.candidate_delta.map(|delta| (delta, &view.candidate))
            } else {
                None
            };
            let pane_count = if show_diff {
                2 + usize::from(candidate_pane.is_some()) + 1
            } else if candidate_pane.is_some() {
                2
            } else {
                1
            };
            let (side_by_side, pane_width, pane_height) = choose_layout_n(
                region_cols,
                rows,
                frame_width,
                frame_height,
                pane_count,
            );
            let focus = match drag_focus_override {
                Some((index, original)) => {
                    let mut regions = view.golden_regions.clone();
                    if let Some(region) = regions.get_mut(index) {
                        region.bounds = original;
                    }
                    golden_focus_rect(&regions)
                }
                None => golden_focus_rect(&view.golden_regions),
            };
            let base_crop = window_crop_in(frame_bounds, pane_width, pane_height, focus);
            let (crop, applied_pan) = pan_crop_in(base_crop, frame_bounds, self.active.pan);
            let pane_width = crop.width();
            let pane_height = crop.height();
            let tints = self
                .active
                .overlay_on
                .then(|| build_overlay_tints(&crop, &view.golden_regions, self.active.selected_region));
            let drag_tint = (
                review_ui::REGION_DRAG_TINT,
                review_ui::REGION_DRAG_TINT_STRENGTH,
            );
            let build = |source: &[Vec<Glyph>]| {
                build_overlay_pane_with_tints(
                    source,
                    &crop,
                    &view.golden_regions,
                    self.active.overlay_on,
                    self.active.selected_region,
                    view.next_golden_region_number,
                    drag_preview,
                    drag_tint,
                    tints.as_ref(),
                )
            };
            let mut panes: Vec<(String, Vec<Vec<Glyph>>)> = Vec::new();
            let mut current_pane_index = 0usize;
            if !show_diff {
                panes.push((format!("{reference_name} = current"), build(&view.after)));
                if let Some((delta, candidate)) = candidate_pane {
                    panes.push((format!("candidate Δ{delta}"), build(candidate)));
                }
            } else {
                panes.push((reference_name.to_string(), build(reference.buffer)));
                if let Some((delta, candidate)) = candidate_pane {
                    panes.push((format!("candidate Δ{delta}"), build(candidate)));
                }
                current_pane_index = panes.len();
                panes.push(("current".to_string(), build(&view.after)));
                let off_view = off_crop_diff_count_in(&frame_bounds, reference.buffer, &view.after, &crop);
                let mut diff_label = format!(
                    "diff: gated {}, known-bad {}",
                    metrics.breakdown.gated, metrics.breakdown.known_bad
                );
                if metrics.breakdown.ignored > 0 {
                    diff_label.push_str(&format!(", ignored {}", metrics.breakdown.ignored));
                }
                let diff_label = if off_view > 0 {
                    format!("{diff_label} (+{off_view} off-view)")
                } else {
                    diff_label
                };
                panes.push((
                    diff_label,
                    build_diff_pane(reference.buffer, &view.after, &crop, &view.golden_regions),
                ));
            }
            let origins: Vec<(u16, u16)> = if side_by_side {
                (0..panes.len())
                    .map(|i| (i as u16 * (pane_width as u16 + 1), 2))
                    .collect()
            } else {
                (0..panes.len())
                    .map(|i| (0u16, 2 + i as u16 * (pane_height as u16 + 1)))
                    .collect()
            };
            (
                panes,
                origins,
                current_pane_index,
                crop,
                pane_width,
                pane_height,
                applied_pan,
            )
        };
        self.active.pan = applied_pan;
        self.after_pane = Some(PaneGeometry {
            origin: origins[current_pane_index],
            crop,
            width: pane_width,
            height: pane_height,
        });

        let sep_fg = DOC_BORDER;
        let sep_bg = RGB8::new(8, 8, 16);
        let side_by_side = origins.len() > 1 && origins[1].1 == origins[0].1;
        if origins.len() > 1 {
            if side_by_side {
                for i in 0..origins.len().saturating_sub(1) {
                    let x = origins[i].0 + pane_width as u16;
                    let y0 = 2;
                    let y1 = (origins[i].1 + pane_height as u16).min(main_bottom);
                    for y in y0..y1 {
                        cells.insert(x, y, Glyph::new('│', sep_fg, sep_bg));
                    }
                }
            } else {
                for i in 0..origins.len().saturating_sub(1) {
                    let y = origins[i].1 + pane_height as u16;
                    if y >= main_bottom {
                        continue;
                    }
                    for x in 0..left_width.min(self.term_width) {
                        cells.insert(x, y, Glyph::new('─', sep_fg, sep_bg));
                    }
                }
            }
        }

        for ((label, pane), origin) in panes.iter().zip(origins.iter()) {
            let label_width = if side_by_side {
                pane_width as u16
            } else {
                left_width.saturating_sub(origin.0)
            };
            self.put_pane_label(&mut cells, label, *origin, label_width, left_width, main_bottom);
            self.put_pane(
                &mut cells,
                pane,
                *origin,
                pane_width,
                pane_height,
                left_width,
                main_bottom,
            );
        }

        if let Some(panes) = layout.panes {
            self.draw_sidebar(&mut cells, panes);
        }

        if self.focus == Focus::Image {
            if let Some(rect) = sidebar {
                dim_cells_rect(&mut cells, rect.x, rect.y, rect.width, rect.height);
            }
        } else {
            // The image view stays full color even while a sidebar pane has
            // focus; only inactive sidebar panes dim relative to the active one.
            if let Some(panes) = layout.panes {
                for (pane, rect) in panes.iter() {
                    if pane != self.focus {
                        dim_cells_rect(&mut cells, rect.x, rect.y, rect.width, rect.height);
                    }
                }
            }
        }

        let selected_detail = self.active.selected_region.and_then(|index| {
            self.current().golden_regions.get(index).map(|region| {
                format!(
                    "selected #{} [{},{},{},{}]",
                    region.number,
                    region.bounds[0],
                    region.bounds[1],
                    region.bounds[2],
                    region.bounds[3],
                )
            })
        });
        let default_line = if let Some(result) = &self.last_result {
            format!("last: {result}")
        } else if let ApprovalState::InvalidArchive { reason } = &self.current().approval.state {
            format!("invalid approval archive: {reason}")
        } else if metrics.breakdown.total() == 0
            && self.current().golden_regions.is_empty()
            && !self.current().has_persisted_note
            && self.current().analysis.trim().is_empty()
            && !self.note_dirty()
        {
            "no visual difference — type notes, drag regions, ^s save, ? help".to_string()
        } else if self.active.overlay_on && !self.current().golden_regions.is_empty() {
            "legend: red known-bad region  cyan drag  yellow selected"
                .to_string()
        } else {
            String::new()
        };
        let notification = self
            .message
            .clone()
            .or(selected_detail)
            .unwrap_or(default_line);
        let (note_fg, note_bg) = match self.message_level {
            MessageLevel::Info => (DOC_FG, DOC_BG),
            MessageLevel::Success => (RGB8::new(170, 255, 190), RGB8::new(10, 40, 20)),
            MessageLevel::Warning => (RGB8::new(255, 225, 140), RGB8::new(50, 35, 0)),
            MessageLevel::Error => (RGB8::new(255, 180, 180), RGB8::new(60, 10, 10)),
        };
        let status_lines: Vec<String> = if status_height > 1 {
            wrap_text(&notification, self.term_width.saturating_sub(1).max(1) as usize)
                .into_iter()
                .take(status_height as usize)
                .collect()
        } else {
            vec![notification]
        };
        for (offset, line) in status_lines.iter().enumerate() {
            let row = main_bottom.saturating_add(offset as u16);
            self.put_line(
                &mut cells,
                row,
                &format!(" {line}"),
                if self.message.is_some() { note_fg } else { DOC_FG },
                if self.message.is_some() { note_bg } else { DOC_BG },
            );
        }
        let hints_start = self.term_height.saturating_sub(hints_height);
        let focus_bg = match self.focus {
            Focus::Image => RGB8::new(20, 46, 70),
            Focus::Editor => RGB8::new(70, 44, 16),
            Focus::Regions => RGB8::new(44, 34, 64),
            Focus::Queue => RGB8::new(28, 48, 44),
            Focus::Llm => RGB8::new(50, 36, 36),
        };
        for (row_offset, line) in hint_lines.iter().enumerate() {
            let row = hints_start.saturating_add(row_offset as u16);
            self.put_line(
                &mut cells,
                row,
                &format!(" {line}"),
                HELP_FG,
                if row_offset == 0 { focus_bg } else { HELP_BG },
            );
        }

        if let Some(pending) = self.leave_prompt {
            let view = self.current();
            let action = match pending {
                LeaveTarget::Move(_) => "leave",
                LeaveTarget::NewGame | LeaveTarget::NewSelf => "create a new snapshot",
            };
            let lines = vec![
                format!("Snapshot #{} has unsaved note or region changes.", view.number),
                format!("s: save & {action}   d: abandon & {action}   Esc: stay"),
            ];
            ui::draw_modal_box(
                &mut cells,
                self.term_width,
                self.term_height,
                "Leave with unsaved changes?",
                &lines,
                82,
            );
        } else if self.quit_prompt {
            let lines = vec![
                "Unsubmitted in-memory edits will be lost if discarded.".to_string(),
                "s: save all dirty snapshots & quit   d: discard all & quit   Esc: stay".to_string(),
            ];
            ui::draw_modal_box(&mut cells, self.term_width, self.term_height, "Quit with unsaved edits", &lines, 76);
        } else if self.approve_prompt {
            let view = self.current();
            let lines = vec![
                format!(
                    "Record a new human approval entry for snapshot #{}.",
                    view.number
                ),
                "y: approve   n/Esc/^c: cancel".to_string(),
            ];
            ui::draw_modal_box(
                &mut cells,
                self.term_width,
                self.term_height,
                "Approve current render?",
                &lines,
                76,
            );
        } else if self.help_open {
            self.draw_help_modal(&mut cells, main_bottom);
        }

        // Emit changed cells in row-major order, coalescing cursor moves and
        // SGR color changes so full redraws stay compact over slow terminals.
        let mut previous_style: Option<Glyph> = None;
        let mut last_written: Option<(u16, u16)> = None;
        let mut wrote_any = false;
        for y in 0..self.term_height {
            for x in 0..self.term_width {
                let Some(glyph) = cells.get(x, y).copied() else {
                    continue;
                };
                if self.last.get(x, y) == Some(&glyph) {
                    continue;
                }
                if !wrote_any {
                    let _ = write!(out, "{}", Glyph::reset_colors());
                    wrote_any = true;
                }
                let adjacent = x > 0 && last_written == Some((x - 1, y));
                if !adjacent {
                    let _ = write!(out, "{}", Goto(x + 1, y + 1));
                }
                let text = glyph.to_string_after(previous_style);
                let _ = out.write_all(text.as_bytes());
                previous_style = Some(glyph);
                last_written = Some((x, y));
            }
        }
        self.last = cells;
        out.flush().map_err(|error| error.to_string())
    }

    pub(crate) fn focus_label(&self) -> &'static str {
        match self.focus {
            Focus::Editor => "human notes",
            Focus::Image => "image/regions",
            Focus::Regions => "regions pane",
            Focus::Queue => "queue pane",
            Focus::Llm => "llm notes pane",
        }
    }

    pub(crate) fn draw_sidebar_pane_box(
        &self,
        cells: &mut CellGrid,
        rect: Rect,
        title: &str,
        focused: bool,
    ) {
        if rect.width < 4 || rect.height < 3 {
            return;
        }
        let border = if focused {
            RGB8::new(255, 220, 120)
        } else {
            DOC_BORDER
        };
        ui::draw_box(cells, rect, border, DOC_BG, DOC_FG);
        ui::put_text_at(
            cells,
            self.term_width,
            self.term_height,
            rect.x + 1,
            rect.y,
            &format!(" {title} "),
            border,
            DOC_BG,
            rect.width.saturating_sub(2),
        );
    }

    pub(crate) fn draw_sidebar(&self, cells: &mut CellGrid, panes: SidebarPanes) {
        let notes_title = if self.focus == Focus::Editor {
            "human notes [editing]"
        } else {
            "human notes"
        };
        review_ui::draw_editor_pane_with_tail(
            cells,
            panes.notes,
            &self.active.note,
            notes_title,
            EDITOR_COLORS,
            self.focus == Focus::Editor,
            self.active.note_tail_cursor,
        );

        self.draw_sidebar_pane_box(
            cells,
            panes.regions,
            &format!("regions ({})", self.current().golden_regions.len()),
            self.focus == Focus::Regions,
        );
        self.draw_sidebar_content_lines(
            cells,
            panes.regions,
            self.active.regions_scroll,
            Some(REGIONS_TABLE_HEADER),
            self.current()
                .golden_regions
                .iter()
                .enumerate()
                .map(|(index, region)| {
                    SidebarLine::plain(
                        format!(
                            "{:<2} {:>3} {:>3} {:>3} {:>3}",
                            format!("#{}", region.number),
                            region.bounds[0],
                            region.bounds[1],
                            region.bounds[2],
                            region.bounds[3],
                        ),
                        RGB8::new(255, 180, 160),
                        Some(index) == self.active.selected_region,
                    )
                })
                .collect::<Vec<_>>(),
            "(no regions)",
        );

        let queue_lines: Vec<SidebarLine> = (0..self.views.len())
            .map(|index| {
                let view = &self.views[index];
                let note_dirty = self.note_dirty_for_index(index);
                let mut dirty_parts = Vec::new();
                if note_dirty {
                    dirty_parts.push("note");
                }
                if view.regions_dirty() {
                    dirty_parts.push("reg");
                }
                let dirty = if dirty_parts.is_empty() {
                    String::new()
                } else {
                    format!(" D({})", dirty_parts.join(","))
                };
                let changed = if view.hydrated {
                    let reference = view.primary_reference();
                    diff_pane_count(reference.buffer, &view.after).to_string()
                } else {
                    "?".to_string()
                };
                let mut segments = vec![
                    (format!("{:>4} ", view.number), DOC_FG),
                    (
                        format!("{:<8}", view.approval.state.status_label()),
                        approval_status_fg(&view.approval.state),
                    ),
                    (
                        format!(" {:>5} {:>3}", changed, view.golden_regions.len()),
                        DOC_FG,
                    ),
                ];
                if !dirty.is_empty() {
                    segments.push((dirty, DOC_FG));
                }
                SidebarLine {
                    segments,
                    selected: index == self.index,
                }
            })
            .collect();
        self.draw_sidebar_pane_box(
            cells,
            panes.queue,
            &format!(
                "queue ({}/{})",
                self.index + 1,
                self.views.len().max(1)
            ),
            self.focus == Focus::Queue,
        );
        self.draw_sidebar_content_lines(
            cells,
            panes.queue,
            self.queue_scroll,
            Some(QUEUE_TABLE_HEADER),
            queue_lines,
            "(empty queue)",
        );

        let llm_title = if panes.llm.width >= 36 {
            "llm notes (not human-approved)"
        } else {
            "llm notes (not human)"
        };
        self.draw_sidebar_pane_box(
            cells,
            panes.llm,
            llm_title,
            self.focus == Focus::Llm,
        );
        let inner = panes.llm.inner();
        let llm_lines = self.llm_lines(inner.width as usize);
        let llm_entries: Vec<SidebarLine> = llm_lines
            .into_iter()
            .map(|line| SidebarLine::plain(line, RGB8::new(130, 140, 160), false))
            .collect();
        self.draw_sidebar_content_lines(
            cells,
            panes.llm,
            self.active.llm_scroll,
            None,
            llm_entries,
            "(no llm notes)",
        );
    }

    /// Draw lines clipped/scrolled inside a sidebar pane's inner rectangle,
    /// with an optional fixed header row above the scrollable body.
    pub(crate) fn draw_sidebar_content_lines(
        &self,
        cells: &mut CellGrid,
        rect: Rect,
        scroll: usize,
        header: Option<&str>,
        lines: Vec<SidebarLine>,
        empty_text: &str,
    ) {
        let inner = rect.inner();
        let width = inner.width as usize;
        let height = inner.height as usize;
        if width == 0 || height == 0 {
            return;
        }
        let header_fg = RGB8::new(130, 140, 160);
        let mut body_y = inner.y;
        let mut body_height = height;
        if let Some(header) = header {
            ui::fill_rect(cells, self.term_width, self.term_height, inner.x, inner.y, inner.width, 1, header_fg, DOC_BG);
            ui::put_text_at(
                cells,
                self.term_width,
                self.term_height,
                inner.x,
                inner.y,
                header,
                header_fg,
                DOC_BG,
                inner.width,
            );
            body_y += 1;
            body_height = body_height.saturating_sub(1);
            if body_height == 0 {
                return;
            }
        }
        if lines.is_empty() {
            ui::put_text_at(
                cells,
                self.term_width,
                self.term_height,
                inner.x,
                body_y,
                empty_text,
                RGB8::new(130, 140, 160),
                DOC_BG,
                inner.width,
            );
            return;
        }
        for (row, line) in lines
            .iter()
            .skip(scroll)
            .take(body_height)
            .enumerate()
        {
            let y = body_y + row as u16;
            let (selected_fg, bg) = if line.selected {
                (
                    review_ui::REGION_SELECTED_LABEL_FG,
                    review_ui::REGION_SELECTED_LABEL_BG,
                )
            } else {
                (DOC_FG, DOC_BG)
            };
            ui::fill_rect(cells, self.term_width, self.term_height, inner.x, y, inner.width, 1, selected_fg, bg);
            let mut x = inner.x;
            for (text, fg) in &line.segments {
                let remaining = inner.width.saturating_sub(x.saturating_sub(inner.x));
                if remaining == 0 {
                    break;
                }
                let fg = if line.selected { selected_fg } else { *fg };
                ui::put_text_at(
                    cells,
                    self.term_width,
                    self.term_height,
                    x,
                    y,
                    text,
                    fg,
                    bg,
                    remaining,
                );
                x = x.saturating_add(text.chars().count() as u16);
            }
        }
    }

    pub(crate) fn draw_help_modal(&mut self, cells: &mut CellGrid, main_bottom: u16) {
        let max_visible = main_bottom.saturating_sub(4).max(4) as usize;
        let width = ui::modal_width(self.term_width, 86);
        let inner_width = width.saturating_sub(2).max(1) as usize;
        let mut lines = Vec::new();
        for line in keymap::help_lines() {
            if line.trim().is_empty() {
                lines.push(String::new());
            } else {
                lines.extend(wrap_text(&line, inner_width));
            }
        }
        let total = lines.len();
        let max_scroll = total.saturating_sub(max_visible);
        self.help_scroll = self.help_scroll.min(max_scroll);
        let start = self.help_scroll;
        let title = format!(
            " Help — keys & mouse ({}-{} of {}) — Esc/? closes ",
            start + 1,
            (start + max_visible).min(total),
            total
        );
        let visible: Vec<String> = lines.into_iter().skip(start).take(max_visible).collect();
        let height = (visible.len() as u16 + 3)
            .min(main_bottom.saturating_sub(1))
            .max(4);
        let rect = Rect {
            x: self.term_width.saturating_sub(width) / 2,
            y: 1,
            width,
            height,
        };
        ui::draw_modal_box_at(cells, self.term_width, self.term_height, rect, &title, &visible);
    }

    #[cfg(test)]
    pub(crate) fn title(&self) -> String {
        let metrics = self.current().metrics(self.active.alternate_reference);
        self.title_for(&metrics)
    }

    pub(crate) fn title_for(&self, metrics: &SnapshotMetrics) -> String {
        let view = self.current();
        let reference = view.active_reference(self.active.alternate_reference);
        ui::title_text(&ui::TitleData {
            term_width: self.term_width,
            position: (self.views.len() > 1).then_some((self.index, self.views.len())),
            number: &view.number,
            dirty_note: self.note_dirty(),
            dirty_regions: view.regions_dirty(),
            reference_label: reference.label(),
            metrics,
        })
    }

    pub(crate) fn put_line(&self, cells: &mut CellGrid, row: u16, text: &str, fg: RGB8, bg: RGB8) {
        if row >= self.term_height {
            return;
        }
        for (x, character) in (0..self.term_width).zip(text.chars().chain(std::iter::repeat(' '))) {
            cells.insert(x, row, Glyph::new(character, fg, bg));
        }
    }

    pub(crate) fn put_pane_label(
        &self,
        cells: &mut CellGrid,
        label: &str,
        origin: (u16, u16),
        max_width: u16,
        right: u16,
        bottom: u16,
    ) {
        let row = origin.1.saturating_sub(1);
        if row >= bottom || max_width == 0 {
            return;
        }
        let mut chars: Vec<char> = label.chars().collect();
        if chars.len() > max_width as usize {
            chars.truncate(max_width.saturating_sub(1) as usize);
            if max_width > 1 {
                chars.push('…');
            }
        }
        for (i, character) in chars.into_iter().enumerate() {
            let offset = i as u16;
            let x = origin.0 + offset;
            if x >= right || row >= self.term_height {
                break;
            }
            cells.insert(x, row, Glyph::new(character, TITLE_FG, TITLE_BG));
        }
    }

    pub(crate) fn put_pane(
        &self,
        cells: &mut CellGrid,
        pane: &[Vec<Glyph>],
        origin: (u16, u16),
        pane_width: usize,
        pane_height: usize,
        right: u16,
        bottom: u16,
    ) {
        for x in 0..pane_width {
            for y in 0..pane_height {
                let (cx, cy) = (origin.0 + x as u16, origin.1 + y as u16);
                if cx >= right || cy >= bottom {
                    continue;
                }
                if let Some(glyph) = pane.get(x).and_then(|column| column.get(y)) {
                    cells.insert(cx, cy, *glyph);
                }
            }
        }
    }
}

fn blend_rgb(a: RGB8, b: RGB8, t: f32) -> RGB8 {
    let mix = |x: u8, y: u8| (x as f32 * (1.0 - t) + y as f32 * t).round() as u8;
    RGB8::new(mix(a.r, b.r), mix(a.g, b.g), mix(a.b, b.b))
}

fn dim_glyph(glyph: Glyph) -> Glyph {
    let bg = blend_rgb(glyph.bg_color, RGB8::new(8, 10, 16), 0.65);
    let fg = blend_rgb(glyph.fg_color, RGB8::new(75, 80, 95), 0.60);
    Glyph::new(glyph.character, fg, bg)
}

fn dim_cells_rect(
    cells: &mut CellGrid,
    x: u16,
    y: u16,
    width: u16,
    height: u16,
) {
    for cx in x..x.saturating_add(width) {
        for cy in y..y.saturating_add(height) {
            if let Some(glyph) = cells.get_mut(cx, cy) {
                *glyph = dim_glyph(*glyph);
            }
        }
    }
}

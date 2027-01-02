use super::*;

impl ReviewApp {
    pub(crate) fn pane_cell(&self, term_x: u16, term_y: u16) -> Option<(i32, i32)> {
        let pane = self.after_pane.as_ref()?;
        let local_x = (term_x.saturating_sub(1)).checked_sub(pane.origin.0)? as usize;
        let local_y = (term_y.saturating_sub(1)).checked_sub(pane.origin.1)? as usize;
        if local_x >= pane.width || local_y >= pane.height {
            return None;
        }
        Some((local_x as i32, local_y as i32))
    }

    /// Region whose drawn `N:B`/`N:G` label covers the terminal cell, if any.
    /// Later-drawn labels win, matching render order.
    pub(crate) fn region_label_at(&self, term_x: u16, term_y: u16) -> Option<usize> {
        if !self.active.overlay_on {
            return None;
        }
        let (cell_x, cell_y) = self.pane_cell(term_x, term_y)?;
        let pane = self.after_pane.as_ref()?;
        for (index, region) in self.current().golden_regions.iter().enumerate().rev() {
            if region.status != "bad" && region.status != "good" {
                continue;
            }
            let label = format!("{}:{}", region.number, golden_status_marker(&region.status));
            let px = 2 * region.bounds[0] - pane.crop.x0 as i32;
            let mut py = region.bounds[1] - pane.crop.y0 as i32;
            if px < 0 || py < 0 {
                continue;
            }
            if py > 0 {
                py -= 1;
            }
            if py >= pane.height as i32 {
                continue;
            }
            let len = label.chars().count() as i32;
            if cell_y == py && cell_x >= px && cell_x < px + len && cell_x < pane.width as i32 {
                return Some(index);
            }
        }
        None
    }

    pub(crate) fn pane_screen_square(&self, term_x: u16, term_y: u16) -> Option<(i32, i32)> {
        let pane = self.after_pane.as_ref()?;
        let local_x = (term_x.saturating_sub(1)).checked_sub(pane.origin.0)? as usize;
        let local_y = (term_y.saturating_sub(1)).checked_sub(pane.origin.1)? as usize;
        if local_x >= pane.width || local_y >= pane.height {
            return None;
        }
        let char_x = pane.crop.x0 + local_x;
        let row = pane.crop.y0 + local_y;
        Some(((char_x / 2) as i32, row as i32))
    }

    pub(crate) fn pane_pointer(&self, term_x: u16, term_y: u16) -> Option<(i32, i32)> {
        let pane = self.after_pane.as_ref()?;
        let local_x = (term_x.saturating_sub(1)).checked_sub(pane.origin.0)? as usize;
        let local_y = (term_y.saturating_sub(1)).checked_sub(pane.origin.1)? as usize;
        if local_x >= pane.width || local_y >= pane.height {
            return None;
        }
        let char_x = pane.crop.x0 + local_x;
        let row = pane.crop.y0 + local_y;
        Some(((char_x / 2) as i32, row as i32))
    }

    /// Map any terminal coordinate (including outside the pane) to the nearest
    /// in-pane screen square; used for pointer-captured drags.
    pub(crate) fn pane_screen_square_clamped(&self, term_x: u16, term_y: u16) -> Option<(i32, i32)> {
        let pane = self.after_pane.as_ref()?;
        if pane.width == 0 || pane.height == 0 {
            return None;
        }
        let raw_x = term_x as i32 - 1 - pane.origin.0 as i32;
        let raw_y = term_y as i32 - 1 - pane.origin.1 as i32;
        let local_x = raw_x.clamp(0, pane.width.saturating_sub(1) as i32) as usize;
        let local_y = raw_y.clamp(0, pane.height.saturating_sub(1) as i32) as usize;
        let char_x = pane.crop.x0 + local_x;
        let row = pane.crop.y0 + local_y;
        Some(((char_x / 2) as i32, row as i32))
    }

    pub(crate) fn golden_region_at(&self, sx: i32, sy: i32) -> Option<usize> {
        effective_golden_region_index(&self.current().golden_regions, sx, sy)
    }

    pub(crate) fn region_at_click(&self, sx: i32, sy: i32) -> Option<usize> {
        let regions = &self.current().golden_regions;
        effective_golden_region_index(regions, sx, sy).or_else(|| containing_good_region(regions, sx, sy))
    }

    pub(crate) fn frame_square_bounds(&self) -> (i32, i32) {
        let view = self.current();
        let squares_wide = view.after.len() / 2;
        let height = view.after.first().map_or(0, Vec::len);
        (
            squares_wide.saturating_sub(1) as i32,
            height.saturating_sub(1) as i32,
        )
    }

    pub(crate) fn update_region_drag(&mut self, sx: i32, sy: i32) -> bool {
        let Some(Gesture::Region(mut drag)) = self.gesture else {
            return false;
        };
        let (frame_max_x, frame_max_y) = self.frame_square_bounds();
        // Tests may install a pane geometry larger than their tiny dummy
        // frame; in real draws the crop is always inside the frame.
        let crop_max = self
            .after_pane
            .map(|pane| {
                (
                    (pane.crop.x1.saturating_sub(1) / 2) as i32,
                    pane.crop.y1.saturating_sub(1) as i32,
                )
            })
            .unwrap_or((0, 0));
        let max_x = frame_max_x.max(crop_max.0);
        let max_y = frame_max_y.max(crop_max.1);
        let sx = sx.clamp(0, max_x);
        let sy = sy.clamp(0, max_y);
        let pushed = match drag {
            RegionDrag::Move { pushed, .. } | RegionDrag::Resize { pushed, .. } => pushed,
        };
        let start_square = match drag {
            RegionDrag::Move { start_square, .. } | RegionDrag::Resize { start_square, .. } => {
                start_square
            }
        };
        if !pushed && (sx, sy) == start_square {
            return false;
        }
        let index = match drag {
            RegionDrag::Move { index, .. } | RegionDrag::Resize { index, .. } => index,
        };
        let new_bounds = match drag {
            RegionDrag::Move {
                grab, original, ..
            } => {
                let width = original[2] - original[0];
                let height = original[3] - original[1];
                let x0 = (original[0] + sx - grab.0)
                    .clamp(0, (max_x - width).max(0));
                let y0 = (original[1] + sy - grab.1)
                    .clamp(0, (max_y - height).max(0));
                let dx = x0 - original[0];
                let dy = y0 - original[1];
                [
                    original[0] + dx,
                    original[1] + dy,
                    original[2] + dx,
                    original[3] + dy,
                ]
            }
            RegionDrag::Resize {
                min_x,
                max_x: resize_max_x,
                min_y,
                max_y: resize_max_y,
                original,
                ..
            } => {
                let mut bounds = original;
                if min_x {
                    bounds[0] = sx.min(original[2]);
                }
                if resize_max_x {
                    bounds[2] = sx.max(original[0]);
                }
                if min_y {
                    bounds[1] = sy.min(original[3]);
                }
                if resize_max_y {
                    bounds[3] = sy.max(original[1]);
                }
                bounds
            }
        };
        if self
            .current()
            .golden_regions
            .get(index)
            .is_none_or(|region| region.bounds == new_bounds)
        {
            return false;
        }
        if !pushed {
            self.push_region_undo();
        }
        if let Some(region) = self.current_mut().golden_regions.get_mut(index) {
            region.bounds = new_bounds;
        }
        match &mut drag {
            RegionDrag::Move { pushed, .. } | RegionDrag::Resize { pushed, .. } => {
                *pushed = true
            }
        }
        self.gesture = Some(Gesture::Region(drag));
        self.current_mut().state_revision = self.current().state_revision.wrapping_add(1);
        self.dirty = true;
        true
    }

    pub(crate) fn push_region_undo(&mut self) {
        let snapshot = self.current().golden_regions.clone();
        self.last_note_undo = None;
        let stack = &mut self.current_mut().undo_stack;
        stack.push(UndoAction::Regions(snapshot));
        if stack.len() > 32 {
            stack.remove(0);
        }
    }

    pub(crate) fn push_note_undo(&mut self, before: TextBuffer) {
        let now = Instant::now();
        let coalesce = self
            .last_note_undo
            .is_some_and(|previous| now.duration_since(previous) <= Duration::from_secs(1))
            && matches!(
                self.current().undo_stack.last(),
                Some(UndoAction::Note(_))
            );
        if !coalesce {
            let stack = &mut self.current_mut().undo_stack;
            stack.push(UndoAction::Note(before));
            if stack.len() > 32 {
                stack.remove(0);
            }
        }
        self.last_note_undo = Some(now);
    }

    pub(crate) fn undo_last_action(&mut self) -> Action {
        let Some(previous) = self.current_mut().undo_stack.pop() else {
            self.notify("nothing to undo", MessageLevel::Info);
            return Action::Redraw;
        };
        self.last_note_undo = None;
        match previous {
            UndoAction::Regions(regions) => {
                self.current_mut().golden_regions = regions;
                self.active.selected_region = None;
                self.refresh_current_document();
                self.notify("undid region edit", MessageLevel::Info);
            }
            UndoAction::Note(buffer) => {
                self.active.note = buffer;
                self.active.note_tail_cursor = false;
                if let Some(session) = self.sessions.get_mut(self.index) {
                    session.note = self.active.note.clone();
                }
                self.notify("undid note edit", MessageLevel::Info);
            }
        }
        Action::Redraw
    }

    pub(crate) fn classify_region_drag(&self, index: usize, sx: i32, sy: i32) -> RegionDrag {
        let bounds = self.current().golden_regions[index].bounds;
        let make_move = || RegionDrag::Move {
            index,
            grab: (sx, sy),
            start_square: (sx, sy),
            original: bounds,
            pushed: false,
        };
        let on_left = sx == bounds[0];
        let on_right = sx == bounds[2];
        let on_top = sy == bounds[1];
        let on_bottom = sy == bounds[3];
        // Interior drags move. Any edge drag resizes, including thin regions:
        // when both edges of an axis coincide (width/height == 1) both flags
        // are set, so dragging expands toward the pointer from the 1-cell base.
        if !on_left && !on_right && !on_top && !on_bottom {
            return make_move();
        }
        RegionDrag::Resize {
            index,
            start_square: (sx, sy),
            min_x: on_left,
            max_x: on_right,
            min_y: on_top,
            max_y: on_bottom,
            original: bounds,
            pushed: false,
        }
    }

    pub(crate) fn handle_golden_mouse(&mut self, mouse: MouseInput) -> Action {
        let x = mouse.x;
        let y = mouse.y;
        match mouse.kind {
            MouseKind::Press => match mouse.button {
                Some(MouseButton::Left) => {
                    let Some((sx, sy)) = self.pane_pointer(x, y) else {
                        return Action::None;
                    };
                    let label_index = self.region_label_at(x, y);
                    let region_index = self.region_at_click(sx, sy);
                    // Dragging a label moves its region. A label overlapping a
                    // different region must not steal that region's own click
                    // target, but a label drawn over its own top row still moves.
                    let (by_label, hit_index) = match (label_index, region_index) {
                        (Some(label), Some(region)) if label == region => (true, Some(region)),
                        (Some(_), Some(region)) => (false, Some(region)),
                        (Some(label), None) => (true, Some(label)),
                        (None, Some(region)) => (false, Some(region)),
                        (None, None) => (false, None),
                    };
                    if let Some(index) = hit_index {
                        self.active.selected_region = Some(index);
                        let bounds = self.current().golden_regions[index].bounds;
                        let drag = if by_label {
                            RegionDrag::Move {
                                index,
                                grab: (sx, sy),
                                start_square: (sx, sy),
                                original: bounds,
                                pushed: false,
                            }
                        } else {
                            self.classify_region_drag(index, sx, sy)
                        };
                        self.gesture = Some(Gesture::Region(drag));
                        self.notify(
                            format!(
                                "#{} {} [{},{},{},{}]",
                                self.current().golden_regions[index].number,
                                self.current().golden_regions[index].status,
                                bounds[0], bounds[1], bounds[2], bounds[3]
                            ),
                            MessageLevel::Info,
                        );
                    } else {
                        self.active.selected_region = None;
                        let good = self.create_good;
                        self.gesture = Some(Gesture::Create {
                            anchor: (sx, sy),
                            current: (sx, sy),
                            good,
                        });
                    }
                    Action::Redraw
                }
                Some(MouseButton::Right) => {
                    if self.pane_screen_square(x, y).is_none() {
                        return Action::None;
                    }
                    self.gesture = Some(Gesture::Pan {
                        start_term: (x as i32, y as i32),
                        start_pan: self.active.pan,
                    });
                    Action::Redraw
                }
                Some(MouseButton::Middle) => {
                    if let Some((sx, sy)) = self.pane_screen_square(x, y) {
                        let target = self.golden_region_at(sx, sy).or_else(|| {
                            self.current()
                                .golden_regions
                                .iter()
                                .rposition(|region| region_contains(region, sx, sy))
                        });
                        if let Some(index) = target {
                            let status = self.current().golden_regions[index].status.clone();
                            let number = self.current().golden_regions[index].number;
                            self.push_region_undo();
                            self.current_mut().golden_regions.remove(index);
                            normalize_regions(&mut self.current_mut().golden_regions);
                            self.active.selected_region = None;
                            self.refresh_current_document();
                            self.notify(
                                format!("removed region #{number} ({status})"),
                                MessageLevel::Info,
                            );
                            return Action::Redraw;
                        }
                    }
                    Action::None
                }
                _ => Action::None,
            },
            MouseKind::Hold => match self.gesture {
                Some(Gesture::Region(_)) => {
                    if let Some((sx, sy)) = self.pane_screen_square_clamped(x, y) {
                        return if self.update_region_drag(sx, sy) {
                            Action::Redraw
                        } else {
                            Action::None
                        };
                    }
                    Action::None
                }
                Some(Gesture::Create {
                    anchor,
                    current,
                    good,
                }) => {
                    if let Some((sx, sy)) = self.pane_screen_square_clamped(x, y) {
                        if current != (sx, sy) {
                            self.gesture = Some(Gesture::Create {
                                anchor,
                                current: (sx, sy),
                                good,
                            });
                            return Action::Redraw;
                        }
                    }
                    Action::None
                }
                Some(Gesture::Pan {
                    start_term,
                    start_pan,
                }) => {
                    let new_pan = (
                        start_pan.0 + (start_term.0 - x as i32),
                        start_pan.1 + (start_term.1 - y as i32),
                    );
                    if new_pan != self.active.pan {
                        self.active.pan = new_pan;
                        Action::Redraw
                    } else {
                        Action::None
                    }
                }
                None => Action::None,
            },
            MouseKind::Release => match self.gesture.take() {
                Some(Gesture::Region(drag)) => {
                    let dragged = match drag {
                        RegionDrag::Move { pushed, .. }
                        | RegionDrag::Resize { pushed, .. } => pushed,
                    };
                    let mut changed = false;
                    if let Some((sx, sy)) = self.pane_screen_square_clamped(x, y) {
                        self.gesture = Some(Gesture::Region(drag));
                        changed = self.update_region_drag(sx, sy);
                        self.gesture = None;
                    }
                    if !dragged && !changed {
                        return Action::None;
                    }
                    if let Some(index) = self.active.selected_region {
                        if let Some(region) = self.current().golden_regions.get(index) {
                            let bounds = region.bounds;
                            self.notify(
                                format!(
                                    "updated #{} {} [{},{},{},{}]",
                                    region.number,
                                    region.status,
                                    bounds[0], bounds[1], bounds[2], bounds[3]
                                ),
                                MessageLevel::Info,
                            );
                        }
                    }
                    normalize_regions(&mut self.current_mut().golden_regions);
                    if let Some(index) = self.active.selected_region {
                        if index >= self.current().golden_regions.len() {
                            self.active.selected_region = None;
                        }
                    }
                    self.refresh_current_document();
                    Action::Redraw
                }
                Some(Gesture::Create {
                    anchor,
                    current,
                    good,
                }) => {
                    let current = self
                        .pane_screen_square_clamped(x, y)
                        .unwrap_or(current);
                    if current == anchor {
                        // Click without leaving the starting cell: no region.
                        return Action::Redraw;
                    }
                    let bounds = [
                        anchor.0.min(current.0),
                        anchor.1.min(current.1),
                        anchor.0.max(current.0),
                        anchor.1.max(current.1),
                    ];
                    self.push_region_undo();
                    let view = &mut self.views[self.index];
                    let number = view.next_golden_region_number;
                    view.next_golden_region_number = number.saturating_add(1);
                    view.golden_regions.push(debug::GoldenRegion {
                        number,
                        bounds,
                        status: if good { "good" } else { "bad" }.to_string(),
                        note: None,
                        linked_snapshot: None,
                        reason: None,
                    });
                    normalize_regions(&mut view.golden_regions);
                    let selected = view
                        .golden_regions
                        .iter()
                        .position(|region| region.number == number);
                    self.active.selected_region = selected;
                    self.refresh_current_document();
                    if selected.is_some() {
                        let kind = if good { "good" } else { "bad" };
                        self.notify(
                            format!("created region #{number} ({kind}) {bounds:?}"),
                            MessageLevel::Info,
                        );
                    }
                    Action::Redraw
                }
                Some(Gesture::Pan {
                    start_term,
                    start_pan,
                }) => {
                    let new_pan = (
                        start_pan.0 + (start_term.0 - x as i32),
                        start_pan.1 + (start_term.1 - y as i32),
                    );
                    if new_pan != self.active.pan {
                        self.active.pan = new_pan;
                    }
                    Action::Redraw
                }
                None => Action::None,
            },
            MouseKind::WheelUp | MouseKind::WheelDown => Action::None,
        }
    }

    pub(crate) fn notify(&mut self, text: impl Into<String>, level: MessageLevel) {
        self.message = Some(text.into());
        self.message_level = level;
    }

    pub(crate) fn cycle_region_selection(&mut self, delta: i32) {
        let count = self.current().golden_regions.len();
        if count == 0 {
            self.notify("no regions to select", MessageLevel::Info);
            return;
        }
        let current_pos = self.active.selected_region.filter(|&index| index < count);
        let next_pos = match current_pos {
            Some(pos) => ((pos as i32 + delta).rem_euclid(count as i32)) as usize,
            None if delta >= 0 => 0,
            None => count - 1,
        };
        self.active.selected_region = Some(next_pos);
        self.ensure_selected_region_visible();
        let region = &self.current().golden_regions[next_pos];
        let label = format!(
            "#{} {} ({}/{})",
            region.number,
            region.status,
            next_pos + 1,
            count
        );
        self.notify(
            format!(
                "{} [{},{},{},{}]",
                label,
                region.bounds[0],
                region.bounds[1],
                region.bounds[2],
                region.bounds[3]
            ),
            MessageLevel::Info,
        );
    }

    pub(crate) fn handle_event(&mut self, event: impl Into<InputEvent>) -> Action {
        self.handle_event_inner(event.into())
    }

    pub(crate) fn handle_event_inner(&mut self, event: InputEvent) -> Action {
        if let Some(pending) = self.leave_prompt {
            match event {
                InputEvent::Key(Key::Char('s')) => {
                    return Action::SaveAndLeave(pending);
                }
                InputEvent::Key(Key::Char('d')) => {
                    self.discard_current_edits();
                    self.leave_prompt = None;
                    return self.finish_pending_leave(pending);
                }
                InputEvent::Key(Key::Esc) | InputEvent::Key(Key::Ctrl('c')) => {
                    self.leave_prompt = None;
                    self.notify("leave cancelled", MessageLevel::Info);
                }
                _ => {}
            }
            return Action::Redraw;
        }
        if self.quit_prompt {
            match event {
                InputEvent::Key(Key::Char('s')) => {
                    self.store_session();
                    let indices = self.unsaved_indices();
                    let mut outcomes = Vec::new();
                    let mut failure = None;
                    for index in indices {
                        if index != self.index {
                            self.index = index;
                            self.load_session();
                        }
                        match self.save_current_snapshot() {
                            Ok(outcome) => outcomes.push(outcome),
                            Err(error) => {
                                failure = Some(error);
                                break;
                            }
                        }
                    }
                    if let Some(error) = failure {
                        self.quit_prompt = true;
                        self.notify(format!("save failed: {error}"), MessageLevel::Error);
                        return Action::Redraw;
                    }
                    self.pending_outcomes.extend(outcomes);
                    self.discard_all_edits();
                    self.quit_prompt = false;
                    return Action::Cancel;
                }
                InputEvent::Key(Key::Char('d')) => {
                    self.discard_all_edits();
                    self.quit_prompt = false;
                    return Action::Cancel;
                }
                InputEvent::Key(Key::Esc) | InputEvent::Key(Key::Ctrl('c')) => {
                    self.quit_prompt = false;
                    self.notify("quit cancelled", MessageLevel::Info);
                }
                _ => {}
            }
            return Action::Redraw;
        }
        if self.help_open {
            match event {
                InputEvent::Key(Key::Esc)
                | InputEvent::Key(Key::Ctrl('c'))
                | InputEvent::Key(Key::Char('?')) => {
                    self.help_open = false;
                    self.notify("help closed", MessageLevel::Info);
                    return Action::Redraw;
                }
                InputEvent::Key(Key::PageUp) => {
                    self.help_scroll = self.help_scroll.saturating_sub(8);
                    return Action::Redraw;
                }
                InputEvent::Key(Key::PageDown) => {
                    self.help_scroll = self.help_scroll.saturating_add(8);
                    return Action::Redraw;
                }
                InputEvent::Key(Key::Up) => {
                    self.help_scroll = self.help_scroll.saturating_sub(1);
                    return Action::Redraw;
                }
                InputEvent::Key(Key::Down) => {
                    self.help_scroll = self.help_scroll.saturating_add(1);
                    return Action::Redraw;
                }
                InputEvent::Key(Key::Home) => {
                    self.help_scroll = 0;
                    return Action::Redraw;
                }
                InputEvent::Key(Key::End) => {
                    self.help_scroll = usize::MAX / 2;
                    return Action::Redraw;
                }
                InputEvent::Mouse(mouse)
                    if matches!(mouse.kind, MouseKind::WheelUp | MouseKind::WheelDown) =>
                {
                    let delta = if mouse.kind == MouseKind::WheelUp { -3 } else { 3 };
                    self.help_scroll = (self.help_scroll as i32 + delta).max(0) as usize;
                    return Action::Redraw;
                }
                _ => return Action::None,
            }
        }
        let is_hold = matches!(
            event,
            InputEvent::Mouse(MouseInput {
                kind: MouseKind::Hold,
                ..
            })
        );
        let transient = matches!(self.message_level, MessageLevel::Info | MessageLevel::Success);
        if !is_hold && transient {
            self.message = None;
            self.message_level = MessageLevel::Info;
            self.dirty = true;
        }
        if matches!(event, InputEvent::Key(Key::Esc)) {
            if self.sidebar_resizing {
                self.sidebar_resizing = false;
                self.notify("sidebar resize cancelled", MessageLevel::Info);
                return Action::Redraw;
            }
            if let Some(gesture) = self.gesture.take() {
                match gesture {
                    Gesture::Region(drag) => {
                        let (index, original, pushed) = match drag {
                            RegionDrag::Move {
                                index,
                                original,
                                pushed,
                                ..
                            }
                            | RegionDrag::Resize {
                                index,
                                original,
                                pushed,
                                ..
                            } => (index, original, pushed),
                        };
                        if pushed {
                            self.current_mut().undo_stack.pop();
                        }
                        if let Some(region) = self.current_mut().golden_regions.get_mut(index) {
                            region.bounds = original;
                        }
                        self.current_mut().state_revision =
                            self.current().state_revision.wrapping_add(1);
                        self.refresh_current_document();
                        self.notify("drag cancelled", MessageLevel::Info);
                        return Action::Redraw;
                    }
                    Gesture::Create { .. } => {
                        self.notify("drag cancelled", MessageLevel::Info);
                        return Action::Redraw;
                    }
                    Gesture::Pan { .. } => {
                        self.active.pan = (0, 0);
                        self.notify("view pan reset", MessageLevel::Info);
                        return Action::Redraw;
                    }
                }
            }
            if self.active.pan != (0, 0) {
                self.active.pan = (0, 0);
                self.notify("view pan reset", MessageLevel::Info);
                return Action::Redraw;
            }
        }
        if let InputEvent::Mouse(mouse) = event {
            let pos_x = mouse.x.saturating_sub(1);
            let pos_y = mouse.y.saturating_sub(1);
            if mouse.kind == MouseKind::Press
                && mouse.button == Some(MouseButton::Left)
                && self.on_sidebar_frame(pos_x, pos_y)
            {
                self.sidebar_resizing = true;
                self.resize_sidebar_to(pos_x);
                return Action::Redraw;
            }
            if self.sidebar_resizing {
                match mouse.kind {
                    MouseKind::Hold => {
                        self.resize_sidebar_to(pos_x);
                        return Action::Redraw;
                    }
                    MouseKind::Release => {
                        self.sidebar_resizing = false;
                        return Action::Redraw;
                    }
                    MouseKind::Press => {
                        self.resize_sidebar_to(pos_x);
                        return Action::Redraw;
                    }
                    _ => return Action::None,
                }
            }
            let sidebar_hit = self.sidebar_pane_hit(pos_x, pos_y);
            if matches!(mouse.kind, MouseKind::WheelUp | MouseKind::WheelDown) {
                if let Some((pane, _)) = sidebar_hit {
                    let delta = if mouse.kind == MouseKind::WheelUp { -3 } else { 3 };
                    if pane == Focus::Editor {
                        if self.focus != Focus::Editor {
                            return Action::None;
                        }
                        self.active.note_tail_cursor = false;
                        let width = self
                            .notes_rect()
                            .map(|rect| rect.inner().width as usize)
                            .unwrap_or(self.term_width.max(1) as usize);
                        let key = if mouse.kind == MouseKind::WheelUp {
                            Key::Up
                        } else {
                            Key::Down
                        };
                        for _ in 0..3 {
                            review_ui::edit_buffer_with_width(
                                &mut self.active.note,
                                &termion::event::Event::Key(key),
                                Some(width),
                            );
                        }
                        return Action::Redraw;
                    }
                    if pane == Focus::Queue {
                        return self.browse_queue(if delta < 0 { -1 } else { 1 });
                    }
                    self.scroll_pane(pane, delta);
                    return Action::Redraw;
                }
                return Action::None;
            }
            if mouse.kind == MouseKind::Press && mouse.button == Some(MouseButton::Left) {
                if let Some((pane, rect)) = sidebar_hit {
                    self.focus = pane;
                    if pane.is_sidebar() {
                        self.sidebar_expanded = pane;
                    }
                    match pane {
                        Focus::Editor => {
                            let inner = rect.inner();
                            let click_col = pos_x.saturating_sub(inner.x) as usize;
                            let click_row = pos_y.saturating_sub(inner.y) as usize;
                            self.active.note_tail_cursor = review_ui::editor_click_cursor_with_tail(
                                &mut self.active.note,
                                inner.width as usize,
                                inner.height as usize,
                                click_col,
                                click_row,
                                self.active.note_tail_cursor,
                            );
                        }
                        Focus::Regions => {
                            let inner = rect.inner();
                            let row =
                                pos_y.saturating_sub(inner.y) as usize + self.active.regions_scroll;
                            if row < self.current().golden_regions.len() {
                                self.active.selected_region = Some(row);
                            }
                        }
                        Focus::Queue => {
                            let inner = rect.inner();
                            let row = pos_y.saturating_sub(inner.y) as usize + self.queue_scroll;
                            if row < self.views.len() {
                                let expanded = self.sidebar_expanded;
                                self.jump_to(row);
                                self.sidebar_expanded = expanded;
                            }
                        }
                        Focus::Llm | Focus::Image => {}
                    }
                    return Action::Redraw;
                }
            }
            let inside_image =
                matches!(mouse.kind, MouseKind::Press | MouseKind::Hold | MouseKind::Release)
                    && self.pane_screen_square(mouse.x, mouse.y).is_some();
            if inside_image {
                self.focus = Focus::Image;
            }
            if self.focus == Focus::Image {
                return self.handle_golden_mouse(mouse);
            } else if inside_image {
                return Action::Redraw;
            }
            return Action::None;
        }
        if let Some(command) = keymap::command_for_event(&event, self.focus == Focus::Image) {
            return self.dispatch_command(command);
        }
        if self.focus == Focus::Editor {
            match &event {
                InputEvent::WordLeft => {
                    self.active.note_tail_cursor = false;
                    self.active.note.move_word_left();
                    return Action::Redraw;
                }
                InputEvent::WordRight => {
                    self.active.note_tail_cursor = false;
                    self.active.note.move_word_right();
                    return Action::Redraw;
                }
                InputEvent::DeleteWordBack => {
                    self.active.note_tail_cursor = false;
                    self.active.note.delete_word_back();
                    return Action::Redraw;
                }
                InputEvent::DeleteWordForward => {
                    self.active.note_tail_cursor = false;
                    self.active.note.delete_word_forward();
                    return Action::Redraw;
                }
                InputEvent::BufferStart => {
                    self.active.note_tail_cursor = false;
                    self.active.note.buffer_start();
                    return Action::Redraw;
                }
                InputEvent::BufferEnd => {
                    self.active.note_tail_cursor = false;
                    self.active.note.buffer_end();
                    return Action::Redraw;
                }
                _ => {}
            }
        }
        let InputEvent::Key(key) = event else {
            return Action::None;
        };
        match self.focus {
            Focus::Image => Action::None,
            Focus::Editor => {
                let before = self.active.note.clone();
                let before_text = before.text();
                let mut handled = false;
                if self.active.note_tail_cursor {
                    match key {
                        Key::Char('\n') | Key::Char('\r') => {
                            self.active.note.insert_newline();
                            self.active.note_tail_cursor = false;
                            handled = true;
                        }
                        Key::Char(ch) if !ch.is_control() => {
                            self.active.note.insert_newline();
                            self.active.note_tail_cursor = false;
                            self.active.note.insert_char(ch);
                            handled = true;
                        }
                        Key::Backspace => {
                            self.active.note_tail_cursor = false;
                            return Action::Redraw;
                        }
                        _ => {
                            self.active.note_tail_cursor = false;
                        }
                    }
                }
                if !handled {
                    let width = self
                        .notes_rect()
                        .map(|rect| rect.inner().width as usize)
                        .unwrap_or(self.term_width.max(1) as usize);
                    let key_event = termion::event::Event::Key(key);
                    handled = review_ui::edit_buffer_with_width(
                        &mut self.active.note,
                        &key_event,
                        Some(width),
                    );
                }
                if !handled {
                    return Action::None;
                }
                if self.active.note.text() != before_text {
                    self.push_note_undo(before);
                }
                Action::Redraw
            }
            Focus::Regions => match key {
                Key::Up | Key::Char('k') => {
                    self.cycle_region_selection(-1);
                    Action::Redraw
                }
                Key::Down | Key::Char('j') => {
                    self.cycle_region_selection(1);
                    Action::Redraw
                }
                Key::Char('x') | Key::Delete | Key::Backspace => {
                    self.dispatch_command(keymap::Command::DeleteRegion)
                }
                _ => Action::None,
            },
            Focus::Queue => match key {
                Key::Up | Key::Left | Key::Char('k') => self.browse_queue(-1),
                Key::Down | Key::Right | Key::Char('j') => self.browse_queue(1),
                _ => Action::None,
            },
            Focus::Llm => match key {
                Key::Up | Key::Char('k') => {
                    self.scroll_pane(Focus::Llm, -1);
                    Action::Redraw
                }
                Key::Down | Key::Char('j') => {
                    self.scroll_pane(Focus::Llm, 1);
                    Action::Redraw
                }
                _ => Action::None,
            },
        }
    }

    pub(crate) fn dispatch_command(&mut self, command: keymap::Command) -> Action {
        use keymap::Command;
        match command {
            Command::ToggleHelp => {
                self.help_open = !self.help_open;
                self.help_scroll = 0;
                Action::Redraw
            }
            Command::Quit => {
                if self.has_unsaved_edits() || self.has_hidden_unsaved_edits() {
                    self.quit_prompt = true;
                    let message = self.quit_prompt_message();
                    self.notify(message, MessageLevel::Warning);
                    Action::Redraw
                } else {
                    Action::Cancel
                }
            }
            Command::SaveAndNext => Action::SaveAndNext,
            Command::ApproveCurrent => self.approve_current_render(),
            Command::Next => {
                if self.has_unsaved_edits() {
                    self.leave_prompt = Some(LeaveTarget::Move(SnapshotMove::Next));
                    self.notify(
                        "unsaved snapshot changes: s save & leave, d abandon & leave, Esc stay",
                        MessageLevel::Warning,
                    );
                    Action::Redraw
                } else {
                    Action::Move(SnapshotMove::Next)
                }
            }
            Command::Previous => {
                if self.index == 0 {
                    self.notify("already at first snapshot", MessageLevel::Info);
                    Action::Redraw
                } else if self.has_unsaved_edits() {
                    self.leave_prompt = Some(LeaveTarget::Move(SnapshotMove::Previous));
                    self.notify(
                        "unsaved snapshot changes: s save & leave, d abandon & leave, Esc stay",
                        MessageLevel::Warning,
                    );
                    Action::Redraw
                } else {
                    Action::Move(SnapshotMove::Previous)
                }
            }
            Command::ToggleAlternate => {
                let view = self.current();
                if view.alternate_reference().is_some() {
                    self.active.alternate_reference = !self.active.alternate_reference;
                    let name = self.current().active_reference(self.active.alternate_reference).label();
                    self.notify(format!("reference: {name}"), MessageLevel::Info);
                } else {
                    self.notify(
                        "no alternate reference differs from this reference",
                        MessageLevel::Warning,
                    );
                }
                Action::Redraw
            }
            Command::NewGame => {
                if self.has_unsaved_edits() {
                    self.leave_prompt = Some(LeaveTarget::NewGame);
                    self.notify(
                        "unsaved snapshot changes: s save & fork, d abandon & fork, Esc stay",
                        MessageLevel::Warning,
                    );
                    Action::Redraw
                } else {
                    self.create_game_snapshot()
                }
            }
            Command::NewSelf => {
                if self.has_unsaved_edits() {
                    self.leave_prompt = Some(LeaveTarget::NewSelf);
                    self.notify(
                        "unsaved snapshot changes: s save & snapshot, d abandon & snapshot, Esc stay",
                        MessageLevel::Warning,
                    );
                    Action::Redraw
                } else {
                    self.create_self_snapshot()
                }
            }
            Command::ClearDraft => {
                self.discard_current_edits();
                self.notify("reverted unsaved draft edits", MessageLevel::Info);
                Action::Redraw
            }
            Command::Focus => {
                let sidebar_visible = self.sidebar_rect().is_some();
                self.focus = self.focus.next(sidebar_visible);
                if self.focus.is_sidebar() {
                    self.sidebar_expanded = self.focus;
                }
                self.notify(
                    format!("focus: {}", self.focus_label()),
                    MessageLevel::Info,
                );
                Action::Redraw
            }
            Command::ToggleOverlay => {
                self.active.overlay_on = !self.active.overlay_on;
                self.notify(
                    format!("overlay {}", if self.active.overlay_on { "on" } else { "off" }),
                    MessageLevel::Info,
                );
                Action::Redraw
            }
            Command::ToggleCreateKind => {
                self.create_good = !self.create_good;
                self.notify(
                    format!(
                        "new region kind: {} (drag empty area)",
                        if self.create_good { "good" } else { "bad" }
                    ),
                    MessageLevel::Info,
                );
                Action::Redraw
            }
            Command::DeleteRegion => {
                if let Some(index) = self.active.selected_region.take() {
                    if index < self.current().golden_regions.len() {
                        let status = self.current().golden_regions[index].status.clone();
                        let number = self.current().golden_regions[index].number;
                        self.push_region_undo();
                        self.current_mut().golden_regions.remove(index);
                        normalize_regions(&mut self.current_mut().golden_regions);
                        self.refresh_current_document();
                        self.notify(
                            format!("removed region #{number} ({status})"),
                            MessageLevel::Info,
                        );
                    }
                } else {
                    self.notify("no region selected", MessageLevel::Warning);
                }
                Action::Redraw
            }
            Command::Undo => self.undo_last_action(),
            Command::PageUp => self.scroll_focused_pane(-1, true),
            Command::PageDown => self.scroll_focused_pane(1, true),
        }
    }
}

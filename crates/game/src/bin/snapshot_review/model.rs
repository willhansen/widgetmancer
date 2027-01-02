//! Domain model and pure derivation helpers for `snapshot_review`.
//!
//! Types and functions here are free of terminal/rendering state so the store,
//! renderer, keymap, and TUI all read the same fixture model.

use std::collections::HashSet;
use std::path::PathBuf;

use game::game::snapshot::debug;
use game::review_ui::{self, blank_glyph, TextBuffer};
use terminal_rendering::glyph::Glyph;

use crate::store::snapshot_note_path;


/// Dense indexed terminal cell grid used by `snapshot_review` drawing.
/// `empty()` represents "nothing painted yet" so the next delta draw emits
/// every cell; `new()` allocates a blank frame of the requested size.
#[derive(Clone, Debug)]
pub(crate) struct CellGrid {
    width: u16,
    height: u16,
    cells: Vec<Glyph>,
}

impl CellGrid {
    pub(crate) fn empty() -> Self {
        Self {
            width: 0,
            height: 0,
            cells: Vec::new(),
        }
    }

    pub(crate) fn new(width: u16, height: u16) -> Self {
        let len = width as usize * height as usize;
        Self {
            width,
            height,
            cells: vec![blank_glyph(); len],
        }
    }

    pub(crate) fn clear(&mut self) {
        self.width = 0;
        self.height = 0;
        self.cells.clear();
    }

    #[cfg(test)]
    pub(crate) fn width(&self) -> u16 {
        self.width
    }

    #[cfg(test)]
    pub(crate) fn height(&self) -> u16 {
        self.height
    }

    pub(crate) fn insert(&mut self, x: u16, y: u16, glyph: Glyph) {
        if x >= self.width || y >= self.height {
            return;
        }
        let index = y as usize * self.width as usize + x as usize;
        if let Some(slot) = self.cells.get_mut(index) {
            *slot = glyph;
        }
    }

    pub(crate) fn get(&self, x: u16, y: u16) -> Option<&Glyph> {
        if x >= self.width || y >= self.height {
            return None;
        }
        let index = y as usize * self.width as usize + x as usize;
        self.cells.get(index)
    }

    pub(crate) fn get_mut(&mut self, x: u16, y: u16) -> Option<&mut Glyph> {
        if x >= self.width || y >= self.height {
            return None;
        }
        let index = y as usize * self.width as usize + x as usize;
        self.cells.get_mut(index)
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = (u16, u16, Glyph)> + '_ {
        let width = self.width as usize;
        self.cells
            .iter()
            .enumerate()
            .map(move |(index, glyph)| ((index % width) as u16, (index / width) as u16, *glyph))
    }
}

impl review_ui::CellSink for CellGrid {
    fn put(&mut self, x: u16, y: u16, glyph: Glyph) {
        self.insert(x, y, glyph);
    }
}

/// What happened to one issue's note.
#[derive(Clone, Debug)]
pub(crate) enum NoteOutcome {
    Saved { number: String, path: PathBuf, chars: usize },
    Skipped { number: String },
}

impl std::fmt::Display for NoteOutcome {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            NoteOutcome::Saved { number, path, chars } => {
                write!(f, "snapshot {number}: saved a {chars}-char note to {}", path.display())
            }
            NoteOutcome::Skipped { number } => write!(f, "snapshot {number}: no note"),
        }
    }
}

#[derive(Clone, Debug)]
pub(crate) enum ApprovalState {
    Unapproved,
    Approved,
    ChangedSince,
    InvalidArchive { reason: String },
}

impl ApprovalState {
    pub(crate) fn status_label(&self) -> &'static str {
        match self {
            ApprovalState::Approved => "approved",
            ApprovalState::ChangedSince => "changed",
            ApprovalState::Unapproved => "pending",
            ApprovalState::InvalidArchive { .. } => "invalid",
        }
    }
}

#[derive(Clone, Debug)]
pub(crate) struct ApprovalInfo {
    pub(crate) state: ApprovalState,
    pub(crate) regions: Vec<debug::GoldenRegion>,
    /// Validated archived approved copy, when one could be loaded.
    pub(crate) archived: Option<Vec<Vec<Glyph>>>,
    /// Highest region number in the approval history, computed during the
    /// same manifest parse that loads the latest entry.
    pub(crate) max_region_number: u32,
}

impl Default for ApprovalInfo {
    fn default() -> Self {
        ApprovalInfo {
            state: ApprovalState::Unapproved,
            regions: Vec::new(),
            archived: None,
            max_region_number: 0,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ReferenceKind {
    Approved,
    UnapprovedCandidate,
    Candidate,
}

impl ReferenceKind {
    pub(crate) fn label(self) -> &'static str {
        match self {
            ReferenceKind::Approved => "approved",
            ReferenceKind::UnapprovedCandidate => "unapproved candidate",
            ReferenceKind::Candidate => "candidate",
        }
    }
}

pub(crate) struct ActiveReference<'a> {
    pub(crate) kind: ReferenceKind,
    pub(crate) buffer: &'a [Vec<Glyph>],
}

impl ActiveReference<'_> {
    pub(crate) fn label(&self) -> &'static str {
        self.kind.label()
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SnapshotKind {
    Game,
    SelfSnapshot,
}

impl SnapshotKind {
    pub(crate) fn as_str(self) -> &'static str {
        match self {
            SnapshotKind::Game => "game",
            SnapshotKind::SelfSnapshot => "self_snapshot",
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SavedUndoKind {
    Save,
    Approve,
}

#[derive(Clone, Debug)]
pub(crate) struct ViewUndoState {
    pub(crate) number: String,
    pub(crate) snapshot_root: PathBuf,
    pub(crate) kind: SnapshotKind,
    pub(crate) in_memory: bool,
    pub(crate) game_state_text: Option<String>,
    pub(crate) input_history_text: Option<String>,
    pub(crate) candidate: Vec<Vec<Glyph>>,
    pub(crate) after: Vec<Vec<Glyph>>,
    pub(crate) has_persisted_note: bool,
    pub(crate) golden_regions: Vec<debug::GoldenRegion>,
    pub(crate) golden_regions_baseline: Vec<debug::GoldenRegion>,
    pub(crate) next_golden_region_number: u32,
    pub(crate) approval: ApprovalInfo,
    pub(crate) analysis: String,
    pub(crate) state_revision: u64,
    pub(crate) hydrated: bool,
    pub(crate) hydration_error: Option<String>,
}

#[derive(Clone, Debug)]
pub(crate) struct SavedUndo {
    pub(crate) kind: SavedUndoKind,
    pub(crate) number: String,
    pub(crate) view: ViewUndoState,
    pub(crate) session: SessionState,
    pub(crate) files: crate::store::PersistedFiles,
}

#[derive(Clone, Debug)]
pub(crate) enum UndoAction {
    Regions(Vec<debug::GoldenRegion>),
    Note(TextBuffer),
    Saved(Box<SavedUndo>),
}

/// One snapshot loaded for review.
pub(crate) struct SnapshotView {
    pub(crate) number: String,
    pub(crate) snapshot_root: PathBuf,
    pub(crate) kind: SnapshotKind,
    /// True for snapshots created in this session and not yet written to disk.
    pub(crate) in_memory: bool,
    /// Source game state/input history used to materialise a new game-render
    /// snapshot on save.
    pub(crate) game_state_text: Option<String>,
    pub(crate) input_history_text: Option<String>,
    /// `screen.txt`: the committed candidate for solved snapshots, or the saved
    /// capture for open snapshots.
    pub(crate) candidate: Vec<Vec<Glyph>>,
    /// Fresh render of the current working tree.
    pub(crate) after: Vec<Vec<Glyph>>,
    /// Whether `notes.md`/`issue.md` currently has non-whitespace content;
    /// cached so auto-approved checks do not touch the filesystem every event.
    pub(crate) has_persisted_note: bool,
    /// Working draft of golden approval regions.
    pub(crate) golden_regions: Vec<debug::GoldenRegion>,
    /// Persisted region baseline; drafts differ from this when dirty.
    pub(crate) golden_regions_baseline: Vec<debug::GoldenRegion>,
    /// Next number assigned to a newly drawn region; never decreases, so
    /// deleting a region does not cause its number (or others) to be reused.
    pub(crate) next_golden_region_number: u32,
    /// Per-snapshot in-memory undo stack (note/region edits, saves, approvals).
    pub(crate) undo_stack: Vec<UndoAction>,
    pub(crate) approval: ApprovalInfo,
    /// Raw `analysis.md` text for the read-only LLM-notes sidebar pane.
    pub(crate) analysis: String,
    /// Bumped whenever model state affecting derived metrics changes so frame
    /// caches can be reused during preview-only drags.
    pub(crate) state_revision: u64,
    /// False for metadata-only queue entries whose screen/render has not been
    /// loaded yet; the current view is hydrated before drawing or editing.
    pub(crate) hydrated: bool,
    /// Cached failure from a previous hydration attempt, if any.
    pub(crate) hydration_error: Option<String>,
}

impl SnapshotView {
    pub(crate) fn capture_undo_state(&self) -> ViewUndoState {
        ViewUndoState {
            number: self.number.clone(),
            snapshot_root: self.snapshot_root.clone(),
            kind: self.kind,
            in_memory: self.in_memory,
            game_state_text: self.game_state_text.clone(),
            input_history_text: self.input_history_text.clone(),
            candidate: self.candidate.clone(),
            after: self.after.clone(),
            has_persisted_note: self.has_persisted_note,
            golden_regions: self.golden_regions.clone(),
            golden_regions_baseline: self.golden_regions_baseline.clone(),
            next_golden_region_number: self.next_golden_region_number,
            approval: self.approval.clone(),
            analysis: self.analysis.clone(),
            state_revision: self.state_revision,
            hydrated: self.hydrated,
            hydration_error: self.hydration_error.clone(),
        }
    }

    pub(crate) fn restore_undo_state(&mut self, state: ViewUndoState) {
        self.number = state.number;
        self.snapshot_root = state.snapshot_root;
        self.kind = state.kind;
        self.in_memory = state.in_memory;
        self.game_state_text = state.game_state_text;
        self.input_history_text = state.input_history_text;
        self.candidate = state.candidate;
        self.after = state.after;
        self.has_persisted_note = state.has_persisted_note;
        self.golden_regions = state.golden_regions;
        self.golden_regions_baseline = state.golden_regions_baseline;
        self.next_golden_region_number = state.next_golden_region_number;
        self.approval = state.approval;
        self.analysis = state.analysis;
        self.state_revision = state.state_revision;
        self.hydrated = state.hydrated;
        self.hydration_error = state.hydration_error;
    }

    pub(crate) fn primary_reference(&self) -> ActiveReference<'_> {
        if let Some(buffer) = self.approval.archived.as_ref() {
            ActiveReference {
                kind: ReferenceKind::Approved,
                buffer,
            }
        } else {
            ActiveReference {
                kind: ReferenceKind::UnapprovedCandidate,
                buffer: &self.candidate,
            }
        }
    }

    pub(crate) fn alternate_reference(&self) -> Option<ActiveReference<'_>> {
        let approved = self.approval.archived.as_ref()?;
        if diff_pane_count(approved, &self.candidate) > 0 {
            Some(ActiveReference {
                kind: ReferenceKind::Candidate,
                buffer: &self.candidate,
            })
        } else {
            None
        }
    }

    pub(crate) fn active_reference(&self, alternate: bool) -> ActiveReference<'_> {
        if alternate {
            if let Some(alt) = self.alternate_reference() {
                return alt;
            }
        }
        self.primary_reference()
    }

    pub(crate) fn regions_dirty(&self) -> bool {
        self.golden_regions != self.golden_regions_baseline
    }

    pub(crate) fn candidate_delta_vs_approved(&self) -> Option<usize> {
        self.approval
            .archived
            .as_ref()
            .map(|approved| diff_pane_count(approved, &self.candidate))
    }

    /// Stable identity for persisted queue position, independent of index.
    pub(crate) fn state_key(&self) -> String {
        self.number.clone()
    }
}

/// Derived comparison/region counts shared by title, draw, modals, and queue.
#[derive(Clone, Debug)]
pub(crate) struct SnapshotMetrics {
    pub(crate) breakdown: debug::DiffBreakdown,
    pub(crate) candidate_delta: Option<usize>,
    pub(crate) same_as_current: bool,
}

impl SnapshotView {
    pub(crate) fn metrics(&self, alternate: bool) -> SnapshotMetrics {
        let reference = self.active_reference(alternate);
        let breakdown = diff_breakdown_for(&self.golden_regions, reference.buffer, &self.after);
        let candidate_delta = self.candidate_delta_vs_approved();
        let same_as_current = diff_pane_count(&self.after, &self.candidate) == 0;
        SnapshotMetrics {
            breakdown,
            candidate_delta,
            same_as_current,
        }
    }
}

/// Persisted human-written notes for a fixture, preserving trailing newlines so
/// an existing final line is reused rather than duplicated by the editor.
pub(crate) fn persisted_note_text(view: &SnapshotView) -> String {
    snapshot_note_path(&view.snapshot_root)
        .and_then(|path| std::fs::read_to_string(path).ok())
        .unwrap_or_default()
}

pub(crate) fn refresh_view_document(view: &mut SnapshotView) {
    view.analysis = std::fs::read_to_string(view.snapshot_root.join("analysis.md"))
        .unwrap_or_default();
    view.state_revision = view.state_revision.wrapping_add(1);
}

/// Character-cell bounds for golden regions (inclusive screen-square bounds).
pub(crate) fn golden_focus_rect(regions: &[debug::GoldenRegion]) -> Option<(usize, usize, usize, usize)> {
    let mut bounds: Option<(i32, i32, i32, i32)> = None;
    for region in regions {
        let rect = (
            region.bounds[0],
            region.bounds[1],
            region.bounds[2],
            region.bounds[3],
        );
        bounds = Some(match bounds {
            None => rect,
            Some((x0, y0, x1, y1)) => (
                x0.min(rect.0),
                y0.min(rect.1),
                x1.max(rect.2),
                y1.max(rect.3),
            ),
        });
    }
    bounds.map(|(x0, y0, x1, y1)| {
        (
            (2 * x0).max(0) as usize,
            y0.max(0) as usize,
            (2 * x1 + 1).max(0) as usize,
            y1.max(0) as usize,
        )
    })
}

pub(crate) fn region_bounds_contain(bounds: &[i32; 4], sx: i32, sy: i32) -> bool {
    sx >= bounds[0] && sx <= bounds[2] && sy >= bounds[1] && sy <= bounds[3]
}

pub(crate) fn region_contains(region: &debug::GoldenRegion, sx: i32, sy: i32) -> bool {
    region_bounds_contain(&region.bounds, sx, sy)
}

/// Latest region containing `(sx, sy)`, matching draw-order priority.
pub(crate) fn containing_region(
    regions: &[debug::GoldenRegion],
    sx: i32,
    sy: i32,
) -> Option<usize> {
    regions
        .iter()
        .rposition(|region| region.status == "bad" && region_contains(region, sx, sy))
}

/// Keep only the supported known-bad region kind.
pub(crate) fn normalize_regions(regions: &mut Vec<debug::GoldenRegion>) {
    regions.retain(|region| region.status == "bad");
}

pub(crate) fn assign_missing_region_numbers(
    regions: &mut [debug::GoldenRegion],
    next_number: &mut u32,
) {
    let mut seen = HashSet::new();
    for region in regions.iter_mut() {
        if region.number == 0 || !seen.insert(region.number) {
            region.number = *next_number;
            *next_number = next_number.saturating_add(1);
            seen.insert(region.number);
        }
    }
}

/// Character-cell bounds for golden regions (inclusive screen-square bounds).
/// Visible glyph equality: parsed screen text cannot represent
/// `bg_transparent`, while live screen buffers can carry it even though it is
/// already baked into the displayed fg/bg colors.
pub(crate) fn glyphs_visibly_equal(a: &Glyph, b: &Glyph) -> bool {
    a.character == b.character
        && a.fg_color == b.fg_color
        && a.bg_color == b.bg_color
}

pub(crate) fn record_diff_class(breakdown: &mut debug::DiffBreakdown, class: debug::DiffClass) {
    match class {
        debug::DiffClass::Ignored => breakdown.ignored += 1,
        debug::DiffClass::KnownBad => breakdown.known_bad += 1,
        debug::DiffClass::Gated => breakdown.gated += 1,
    }
}

pub(crate) fn diff_breakdown_for(
    regions: &[debug::GoldenRegion],
    reference: &[Vec<Glyph>],
    current: &[Vec<Glyph>],
) -> debug::DiffBreakdown {
    let mut breakdown = debug::DiffBreakdown::default();
    let width = reference.len().min(current.len());
    let mut cx = 0;
    while cx < width {
        let col_a = &reference[cx];
        let col_b = &current[cx];
        let next_a = reference.get(cx + 1);
        let next_b = current.get(cx + 1);
        let height = col_a.len().min(col_b.len());
        for cy in 0..height {
            let left_differs = !glyphs_visibly_equal(&col_a[cy], &col_b[cy]);
            let right_differs = match (next_a, next_b) {
                (Some(a), Some(b)) => a
                    .get(cy)
                    .zip(b.get(cy))
                    .is_some_and(|(a, b)| !glyphs_visibly_equal(a, b)),
                _ => false,
            };
            if !left_differs && !right_differs {
                continue;
            }
            let class = debug::classify_screen_square(regions, (cx / 2) as i32, cy as i32);
            if left_differs {
                record_diff_class(&mut breakdown, class);
            }
            if right_differs {
                record_diff_class(&mut breakdown, class);
            }
        }
        cx += 2;
    }
    breakdown
}

/// Number of differing character cells between two same-sized glyph buffers.
pub(crate) fn diff_pane_count(before: &[Vec<Glyph>], after: &[Vec<Glyph>]) -> usize {
    before
        .iter()
        .zip(after.iter())
        .map(|(a, b)| {
            a.iter()
                .zip(b.iter())
                .filter(|(x, y)| !glyphs_visibly_equal(x, y))
                .count()
        })
        .sum()
}


#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ReviewMode {
    Open,
    Golden,
}


#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Focus {
    Editor,
    Image,
    Regions,
    Queue,
    Llm,
}

impl Focus {
    /// Tab cycle order: human notes, image evidence, then the sidebar panes.
    pub(crate) fn next(self, sidebar_visible: bool) -> Self {
        if !sidebar_visible {
            return Focus::Image;
        }
        match self {
            Focus::Editor => Focus::Image,
            Focus::Image => Focus::Regions,
            Focus::Regions => Focus::Queue,
            Focus::Queue => Focus::Llm,
            Focus::Llm => Focus::Editor,
        }
    }

    pub(crate) fn is_sidebar(self) -> bool {
        !matches!(self, Focus::Image)
    }
}


#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum QueueFilter {
    All,
    ReviewNeeded,
    Dirty,
    Approved,
}

impl QueueFilter {
    pub(crate) fn label(self) -> &'static str {
        match self {
            QueueFilter::All => "all",
            QueueFilter::ReviewNeeded => "review-needed",
            QueueFilter::Dirty => "dirty",
            QueueFilter::Approved => "approved",
        }
    }

    pub(crate) fn parse(value: &str) -> Option<Self> {
        match value {
            "all" => Some(QueueFilter::All),
            "review-needed" | "review_needed" | "review" => Some(QueueFilter::ReviewNeeded),
            "dirty" => Some(QueueFilter::Dirty),
            "approved" => Some(QueueFilter::Approved),
            _ => None,
        }
    }

    pub(crate) fn matches(self, view: &SnapshotView, note_dirty: bool) -> bool {
        match self {
            QueueFilter::All => true,
            QueueFilter::ReviewNeeded => {
                !matches!(view.approval.state, ApprovalState::Approved)
            }
            QueueFilter::Dirty => view.regions_dirty() || note_dirty,
            QueueFilter::Approved => matches!(view.approval.state, ApprovalState::Approved),
        }
    }
}


#[derive(Clone, Debug)]
pub(crate) struct SessionState {
    pub(crate) note: TextBuffer,
    pub(crate) note_baseline: String,
    pub(crate) note_tail_cursor: bool,
    pub(crate) regions_scroll: usize,
    pub(crate) llm_scroll: usize,
    pub(crate) selected_region: Option<usize>,
    pub(crate) overlay_on: bool,
    pub(crate) alternate_reference: bool,
    pub(crate) pan: (i32, i32),
}

impl Default for SessionState {
    fn default() -> Self {
        SessionState {
            note: TextBuffer::new(),
            note_baseline: String::new(),
            note_tail_cursor: false,
            regions_scroll: 0,
            llm_scroll: 0,
            selected_region: None,
            overlay_on: true,
            alternate_reference: false,
            pan: (0, 0),
        }
    }
}

impl SessionState {
    pub(crate) fn for_view(view: &SnapshotView) -> Self {
        let note_baseline = persisted_note_text(view);
        SessionState {
            note: TextBuffer::from_text(&note_baseline),
            note_baseline,
            ..SessionState::default()
        }
    }
}

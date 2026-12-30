//! Domain model and pure derivation helpers for `snapshot_review`.
//!
//! Types and functions here are free of terminal/rendering state so the store,
//! renderer, keymap, and TUI all read the same fixture model.

use std::collections::HashSet;
use std::path::PathBuf;

use game::game::snapshot::debug;
use game::review_ui::TextBuffer;
use terminal_rendering::glyph::Glyph;

use crate::store::snapshot_note_path;

/// What happened to one issue's note.
#[derive(Clone, Debug)]
pub(crate) enum NoteOutcome {
    Appended { number: String, path: PathBuf, chars: usize },
    Skipped { number: String },
}

impl std::fmt::Display for NoteOutcome {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            NoteOutcome::Appended { number, path, chars } => {
                write!(f, "snapshot {number}: appended a {chars}-char note to {}", path.display())
            }
            NoteOutcome::Skipped { number } => write!(f, "snapshot {number}: no note"),
        }
    }
}

#[derive(Clone, Debug)]
pub(crate) enum ApprovalState {
    Unapproved,
    Approved { reviewer: String },
    ChangedSince { reviewer: String },
    InvalidArchive { reviewer: String },
}

impl ApprovalState {
    pub(crate) fn short_label(&self) -> String {
        match self {
            ApprovalState::Unapproved => "unapproved".to_string(),
            ApprovalState::Approved { reviewer } => format!("approved by {reviewer}"),
            ApprovalState::ChangedSince { reviewer } => format!("CHANGED since {reviewer}"),
            ApprovalState::InvalidArchive { reviewer } => {
                format!("INVALID archive ({reviewer})")
            }
        }
    }
}

#[derive(Clone, Debug)]
pub(crate) struct ApprovalInfo {
    pub(crate) state: ApprovalState,
    pub(crate) detail: String,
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
            detail: "not yet human-approved".to_string(),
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
    Capture,
    LastApproved,
}

impl ReferenceKind {
    pub(crate) fn label(self) -> &'static str {
        match self {
            ReferenceKind::Approved => "approved",
            ReferenceKind::UnapprovedCandidate => "unapproved candidate",
            ReferenceKind::Candidate => "candidate",
            ReferenceKind::Capture => "capture",
            ReferenceKind::LastApproved => "last-approved",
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

/// One snapshot loaded for review.
pub(crate) struct SnapshotView {
    pub(crate) number: String,
    pub(crate) snapshot_root: PathBuf,
    pub(crate) solved: bool,
    pub(crate) kind: SnapshotKind,
    /// True for snapshots created in this session and not yet written to disk.
    pub(crate) in_memory: bool,
    pub(crate) approved: bool,
    pub(crate) approved_auto: bool,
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
    /// Per-snapshot geometry undo stack (bad/good/delete operations).
    pub(crate) undo_stack: Vec<Vec<debug::GoldenRegion>>,
    pub(crate) approval: ApprovalInfo,
    /// Plain-text mirror of `document_lines` for tests/search/export.
    pub(crate) document: String,
    /// Structured, styled document pane lines.
    pub(crate) document_lines: Vec<DocumentLine>,
    /// Whether the LLM analysis section is expanded in the context pane.
    pub(crate) analysis_expanded: bool,
    /// Bumped whenever model state affecting derived metrics changes so frame
    /// caches can be reused during preview-only drags.
    pub(crate) state_revision: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum DocStyle {
    Normal,
    Header,
    Label,
    Bad,
    Good,
    Muted,
    NoteHeading,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct DocumentLine {
    pub(crate) text: String,
    pub(crate) style: DocStyle,
}

impl SnapshotView {
    pub(crate) fn primary_reference(&self) -> ActiveReference<'_> {
        if self.solved {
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
        } else {
            ActiveReference {
                kind: ReferenceKind::Capture,
                buffer: &self.candidate,
            }
        }
    }

    pub(crate) fn alternate_reference(&self) -> Option<ActiveReference<'_>> {
        if self.solved {
            if let Some(approved) = self.approval.archived.as_ref() {
                if diff_pane_count(approved, &self.candidate) > 0 {
                    return Some(ActiveReference {
                        kind: ReferenceKind::Candidate,
                        buffer: &self.candidate,
                    });
                }
            }
        } else if let Some(approved) = self.approval.archived.as_ref() {
            if diff_pane_count(&self.candidate, approved) > 0 {
                return Some(ActiveReference {
                    kind: ReferenceKind::LastApproved,
                    buffer: approved,
                });
            }
        }
        None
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

    /// Stable identity for persisted reviewed state, independent of queue
    /// position when new fixtures are inserted or solved snapshots move.
    pub(crate) fn state_key(&self) -> String {
        format!(
            "{}/{}",
            if self.solved { "solved" } else { "open" },
            self.number
        )
    }
}

/// Derived comparison/region counts shared by title, draw, modals, and queue.
#[derive(Clone, Debug)]
pub(crate) struct SnapshotMetrics {
    pub(crate) breakdown: debug::DiffBreakdown,
    pub(crate) candidate_delta: Option<usize>,
    pub(crate) same_as_current: bool,
    pub(crate) bad: usize,
}

impl SnapshotView {
    pub(crate) fn metrics(&self, alternate: bool) -> SnapshotMetrics {
        let reference = self.active_reference(alternate);
        let breakdown = diff_breakdown_for(&self.golden_regions, reference.buffer, &self.after);
        let candidate_delta = self.candidate_delta_vs_approved();
        let same_as_current = if self.solved && reference.kind == ReferenceKind::Approved {
            self.approval
                .archived
                .as_ref()
                .is_none_or(|_| diff_pane_count(&self.after, &self.candidate) == 0)
        } else {
            false
        };
        let bad = self.golden_regions.iter().filter(|r| r.status == "bad").count();
        SnapshotMetrics {
            breakdown,
            candidate_delta,
            same_as_current,
            bad,
        }
    }
}

pub(crate) fn build_document_lines(view: &SnapshotView) -> Vec<DocumentLine> {
    let mut lines = Vec::new();
    let primary = view.primary_reference();
    let diff = diff_pane_count(primary.buffer, &view.after);
    let raw_human = snapshot_note_path(&view.snapshot_root)
        .and_then(|path| std::fs::read_to_string(path).ok())
        .unwrap_or_default();
    let raw_analysis =
        std::fs::read_to_string(view.snapshot_root.join("analysis.md")).unwrap_or_default();

    let mut push = |text: String, style: DocStyle| {
        lines.push(DocumentLine { text, style });
    };
    push("=== STATUS ===".to_string(), DocStyle::Header);
    push(
        format!(
            "Status: {}; {}",
            if view.solved { "SOLVED" } else { "OPEN" },
            if diff == 0 {
                format!("current render matches {}", primary.label())
            } else {
                format!("current render DIFFERS from {} ({diff} cells)", primary.label())
            }
        ),
        DocStyle::Normal,
    );
    push(format!("Approved flag: {}", view.approved), DocStyle::Label);
    push(
        format!(
            "Archive approval: {} ({})",
            view.approval.state.short_label(),
            view.approval.detail
        ),
        DocStyle::Label,
    );
    push(
        format!("Reference: {}", primary.label()),
        DocStyle::Label,
    );

    push(String::new(), DocStyle::Normal);
    push("=== SNAPSHOT NOTES (notes.md) ===".to_string(), DocStyle::Header);
    let mut wrote_note = false;
    for raw in raw_human.lines() {
        wrote_note = true;
        let style = if raw.trim_start().starts_with('#') {
            DocStyle::NoteHeading
        } else {
            DocStyle::Normal
        };
        push(raw.to_string(), style);
    }
    if !wrote_note {
        push("(no notes)".to_string(), DocStyle::Muted);
    }

    if !view.golden_regions.is_empty() {
        push(String::new(), DocStyle::Normal);
        push("=== REGIONS ===".to_string(), DocStyle::Header);
        for region in view.golden_regions.iter() {
            let style = if region.status == "good" {
                DocStyle::Good
            } else {
                DocStyle::Bad
            };
            push(
                format!(
                    "#{} {} [{}:{}:{}:{}]",
                    region.number,
                    region.status,
                    region.bounds[0],
                    region.bounds[1],
                    region.bounds[2],
                    region.bounds[3],
                ),
                style,
            );
        }
    }

    if !raw_analysis.is_empty() {
        push(String::new(), DocStyle::Normal);
        push(
            "=== LLM ANALYSIS (analysis.md — not human-approved) ===".to_string(),
            DocStyle::Header,
        );
        if view.analysis_expanded {
            for raw in raw_analysis.lines() {
                push(raw.to_string(), DocStyle::Muted);
            }
        } else {
            push(
                format!(
                    "({} lines hidden — press F2 to show)",
                    raw_analysis.lines().count()
                ),
                DocStyle::Muted,
            );
        }
    }
    lines
}

pub(crate) fn refresh_view_document(view: &mut SnapshotView) {
    let lines = build_document_lines(view);
    view.document = lines
        .iter()
        .map(|line| line.text.as_str())
        .collect::<Vec<_>>()
        .join("\n");
    view.document_lines = lines;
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

/// True if `(sx, sy)` is covered by a good region (which masks overlapping bad
/// regions back to the golden/gated default for diff classification).
pub(crate) fn covered_by_good(regions: &[debug::GoldenRegion], sx: i32, sy: i32) -> bool {
    regions.iter().any(|region| {
        region.status == "good"
            && sx >= region.bounds[0]
            && sx <= region.bounds[2]
            && sy >= region.bounds[1]
            && sy <= region.bounds[3]
    })
}

/// Keep only supported region statuses. Good regions mask bad areas for diff
/// classification but never delete bad regions or each other.
pub(crate) fn normalize_regions(regions: &mut Vec<debug::GoldenRegion>) {
    // Keep numbered reference regions intact; good regions mask bad areas for
    // diff classification only, without deleting either annotation.
    regions.retain(|region| matches!(region.status.as_str(), "bad" | "good"));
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

/// The effective bad region controlling `(sx, sy)`: good regions mask bad
/// regions; bad regions union, with latest winning ties for selection.
pub(crate) fn effective_golden_region_index(
    regions: &[debug::GoldenRegion],
    sx: i32,
    sy: i32,
) -> Option<usize> {
    if covered_by_good(regions, sx, sy) {
        return None;
    }
    regions
        .iter()
        .enumerate()
        .filter(|(_, region)| {
            region.status == "bad"
                && sx >= region.bounds[0]
                && sx <= region.bounds[2]
                && sy >= region.bounds[1]
                && sy <= region.bounds[3]
        })
        .map(|(index, _)| index)
        .last()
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

    pub(crate) fn next(self) -> Self {
        match self {
            QueueFilter::All => QueueFilter::ReviewNeeded,
            QueueFilter::ReviewNeeded => QueueFilter::Dirty,
            QueueFilter::Dirty => QueueFilter::Approved,
            QueueFilter::Approved => QueueFilter::All,
        }
    }
}


#[derive(Clone)]
pub(crate) struct SessionState {
    pub(crate) note: TextBuffer,
    pub(crate) note_baseline: String,
    pub(crate) document_scroll: usize,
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
            document_scroll: 0,
            selected_region: None,
            overlay_on: true,
            alternate_reference: false,
            pan: (0, 0),
        }
    }
}

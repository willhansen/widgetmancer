//! Domain model and pure derivation helpers for `snapshot_review`.
//!
//! Types and functions here are free of terminal/rendering state so the store,
//! renderer, keymap, and TUI all read the same fixture model.

use std::path::{Path, PathBuf};

use game::game::snapshot::debug;
use game::review_ui::TextBuffer;
use terminal_rendering::glyph::Glyph;

use crate::store::snapshot_note_path;

/// What happened to one issue's note.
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
    /// Cached region warnings for the current draft, refreshed with the
    /// document whenever regions change.
    pub(crate) warnings: Vec<String>,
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
    /// Human notes (`notes.md`) plus LLM analysis (`analysis.md`).
    pub(crate) document: String,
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
    pub(crate) unlinked: usize,
    pub(crate) cutouts: usize,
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
        let cutouts = self.golden_regions.iter().filter(|r| r.status == "good").count();
        let bad = self.golden_regions.iter().filter(|r| r.status == "bad").count();
        let unlinked = self
            .golden_regions
            .iter()
            .filter(|r| r.status == "bad" && r.linked_snapshot.as_deref().unwrap_or("").trim().is_empty())
            .count();
        SnapshotMetrics {
            breakdown,
            candidate_delta,
            same_as_current,
            bad,
            unlinked,
            cutouts,
        }
    }
}

pub(crate) fn snapshot_link_warnings(snapshot_root: &Path, regions: &[debug::GoldenRegion]) -> Vec<String> {
    // A solved fixture lives at `<snapshots>/solved/<name>`, so its parent is the
    // `solved` directory; linked open snapshots still live under `<snapshots>`.
    let base = match snapshot_root.parent() {
        Some(parent)
            if parent.file_name().and_then(|name| name.to_str()) == Some("solved") =>
        {
            parent.parent().unwrap_or(parent)
        }
        Some(parent) => parent,
        None => snapshot_root,
    };
    let mut warnings = Vec::new();
    for region in regions.iter() {
        if region.status == "bad" && region.linked_snapshot.as_deref().unwrap_or("").trim().is_empty() {
            warnings.push(format!("region #{} bad is unlinked", region.number));
        }
        if let Some(link) = region.linked_snapshot.as_deref().map(str::trim).filter(|s| !s.is_empty()) {
            let normalized = if link.chars().all(|c| c.is_ascii_digit()) {
                format!("{:04}", link.parse::<u32>().unwrap_or(0))
            } else {
                link.to_string()
            };
            let open = base.join(&normalized);
            let solved = base.join("solved").join(&normalized);
            if solved.join("snapshot/game_state.json").exists()
                && !open.join("snapshot/game_state.json").exists()
            {
                warnings.push(format!(
                    "region #{} linked snapshot {normalized} is solved",
                    region.number
                ));
            } else if !open.join("snapshot/game_state.json").exists()
                && !solved.join("snapshot/game_state.json").exists()
                && !Path::new(link).exists()
            {
                warnings.push(format!(
                    "region #{} linked snapshot {link} not found",
                    region.number
                ));
            }
        }
    }
    warnings
}

pub(crate) fn build_document_with_warnings(view: &SnapshotView, warnings: &[String]) -> String {
    let primary = view.primary_reference();
    let diff = diff_pane_count(primary.buffer, &view.after);
    let raw_human = snapshot_note_path(&view.snapshot_root)
        .and_then(|path| std::fs::read_to_string(path).ok())
        .unwrap_or_default();
    let raw_analysis = std::fs::read_to_string(view.snapshot_root.join("analysis.md")).unwrap_or_default();
    let warning_block = if warnings.is_empty() {
        String::new()
    } else {
        format!("\nRegion warnings:\n- {}\n", warnings.join("\n- "))
    };
    // Region annotations are hidden unless the region is selected, so list them
    // alongside the human notes; this is rebuilt whenever regions change.
    let region_block = if view.golden_regions.is_empty() {
        String::new()
    } else {
        let mut block = String::from("\n=== REGIONS ===\n");
        for region in view.golden_regions.iter().filter(|r| r.status == "bad") {
            block.push_str(&format!(
                "#{} bad [{}:{}:{}:{}]",
                region.number,
                region.bounds[0],
                region.bounds[1],
                region.bounds[2],
                region.bounds[3],
            ));
            if let Some(note) = region
                .note
                .as_deref()
                .map(str::trim)
                .filter(|note| !note.is_empty())
            {
                block.push_str(&format!(" note: {}", note.replace('\n', " ")));
            }
            if let Some(link) = region
                .linked_snapshot
                .as_deref()
                .map(str::trim)
                .filter(|link| !link.is_empty())
            {
                block.push_str(&format!(" linked: {link}"));
            }
            block.push('\n');
        }
        for region in view.golden_regions.iter().filter(|r| r.status == "good") {
            block.push_str(&format!(
                "good overlay [{}:{}:{}:{}]\n",
                region.bounds[0],
                region.bounds[1],
                region.bounds[2],
                region.bounds[3],
            ));
        }
        block
    };
    format!(
        "Status: {}; {}\nApproved flag: {}\nArchive approval: {} ({})\nReference: {}{}\n\n=== SNAPSHOT NOTES (notes.md) ===\n{raw_human}{}{}",
        if view.solved { "SOLVED" } else { "OPEN" },
        if diff == 0 {
            format!("current render matches {}", primary.label())
        } else {
            format!("current render DIFFERS from {} ({diff} cells)", primary.label())
        },
        view.approved,
        view.approval.state.short_label(),
        view.approval.detail,
        primary.label(),
        warning_block,
        region_block,
        if raw_analysis.is_empty() {
            String::new()
        } else {
            format!("\n=== LLM ANALYSIS (analysis.md — not human-approved) ===\n{raw_analysis}")
        }
    )
}

pub(crate) fn refresh_view_document(view: &mut SnapshotView) {
    let warnings = snapshot_link_warnings(&view.snapshot_root, &view.golden_regions);
    view.warnings = warnings;
    let document = build_document_with_warnings(view, &view.warnings);
    view.document = document;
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

/// True if `(sx, sy)` is covered by a good overlay cutout (which sits above
/// bad regions and masks them back to the golden default).
pub(crate) fn covered_by_good(regions: &[debug::GoldenRegion], sx: i32, sy: i32) -> bool {
    regions.iter().any(|region| {
        region.status == "good"
            && sx >= region.bounds[0]
            && sx <= region.bounds[2]
            && sy >= region.bounds[1]
            && sy <= region.bounds[3]
    })
}

pub(crate) fn rects_intersect(a: [i32; 4], b: [i32; 4]) -> bool {
    a[0] <= b[2] && a[2] >= b[0] && a[1] <= b[3] && a[3] >= b[1]
}

/// Drop fully-masked bad regions and cutouts that no longer overlap bad area.
/// Good overlays act as a layer above bad regions; fully covering a bad region
/// deletes it.
pub(crate) fn normalize_regions(regions: &mut Vec<debug::GoldenRegion>) {
    let cutouts: Vec<[i32; 4]> = regions
        .iter()
        .filter(|r| r.status == "good")
        .map(|r| r.bounds)
        .collect();
    let fully_covered = |bounds: [i32; 4]| {
        let [x0, y0, x1, y1] = bounds;
        (y0..=y1).all(|y| {
            (x0..=x1).all(|x| {
                cutouts
                    .iter()
                    .any(|c| x >= c[0] && x <= c[2] && y >= c[1] && y <= c[3])
            })
        })
    };
    let mut kept_bad: Vec<debug::GoldenRegion> = regions
        .iter()
        .filter(|r| !(r.status == "bad" && fully_covered(r.bounds)))
        .filter(|r| r.status == "bad")
        .cloned()
        .collect();
    let bad_bounds: Vec<[i32; 4]> = kept_bad.iter().map(|r| r.bounds).collect();
    let kept_good: Vec<debug::GoldenRegion> = regions
        .iter()
        .filter(|r| {
            r.status == "good"
                && bad_bounds.iter().any(|bad| rects_intersect(*bad, r.bounds))
        })
        .cloned()
        .collect();
    kept_bad.extend(kept_good);
    // Keep deterministic order: bad regions first in original order, then good
    // cutouts in original order.
    *regions = kept_bad;
}

/// The effective bad region controlling `(sx, sy)`: good cutouts mask bad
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
        }
    }
}

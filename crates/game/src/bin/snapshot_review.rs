//! Review filed issue captures and solved goldens in the terminal.
//!
//! Standalone and terminal-only: it renders the **current working tree**
//! beside the saved capture/approved reference, shows a classified diff when
//! they differ, and provides a note editor plus golden region review.
//! `Ctrl+S` appends the note to `notes.md` and stays; `Ctrl+N`/`Ctrl+B` move
//! through the queue; `Ctrl+G` prompts to approve a solved golden with its
//! regions and optional approval note. Overlays, regions, notes, and approval
//! state are derived from one reference/approval model. See
//! `docs/SNAPSHOT_REVIEW.md`. (The repo-root `./snapshot-review` wrapper runs
//! this bin through cargo.)

use std::collections::HashMap;
use std::io::{stdout, Write};
use std::path::{Path, PathBuf};
use std::sync::mpsc;
use std::time::Duration;

use rgb::RGB8;
use termion::cursor::Goto;
use termion::event::{Event, Key};
use termion::input::{MouseTerminal, TermRead};
use termion::raw::IntoRawMode;
use termion::screen::{ToAlternateScreen, ToMainScreen};
use termion::{cursor, terminal_size};

use game::game::snapshot::{self, debug};
use game::review_ui::{self, blank_glyph, tint_glyph, EditorColors, Rect, Region, TextBuffer};
use terminal_rendering::glyph::Glyph;
use terminal_rendering::{ScreenBufferSquare, WorldSquare};

/// Magenta tint on flagged regions, matching the in-game overlay.
const FLAG_TINT: RGB8 = review_ui::REGION_FLAG_TINT;
const FLAG_STRENGTH: f32 = review_ui::REGION_FLAG_TINT_STRENGTH;
const TITLE_BG: RGB8 = RGB8::new(20, 20, 40);
const TITLE_FG: RGB8 = RGB8::new(220, 220, 235);
const HELP_BG: RGB8 = RGB8::new(40, 20, 20);
const HELP_FG: RGB8 = RGB8::new(255, 220, 220);
/// Issue-document pane colors.
const DOC_BG: RGB8 = RGB8::new(16, 18, 26);
const DOC_FG: RGB8 = RGB8::new(210, 214, 226);
const DOC_BORDER: RGB8 = RGB8::new(90, 90, 130);
const EDITOR_COLORS: EditorColors = EditorColors {
    fg: RGB8::new(214, 218, 232),
    bg: RGB8::new(10, 12, 22),
    border: RGB8::new(80, 80, 120),
    cursor_bg: RGB8::new(150, 150, 60),
};

fn usage_text() -> &'static str {
    "Usage: snapshot_review [<NNNN|path>...] [--all] [--fresh] [--snapshots-dir DIR]\n\
     \x20     snapshot_review goldens [--fresh] [--snapshots-dir DIR]\n\
     \x20     snapshot_review --help\n\n\
     Shows the saved capture/approved reference beside the current render\n\
     (cropped to show as much as the window allows), a classified diff when\n\
     needed, and a note editor. Numeric targets may omit leading zeros and\n\
     resolve to open snapshots first, then snapshots/solved/. With no target (or\n\
     --all) every open snapshot is reviewed in turn; `goldens` opens solved\n\
     goldens. `--fresh` ignores saved queue position/reviewed state.\n\
     \x20 Ctrl+S  save/submit snapshot changes (approved moves to solved/)\n\
     \x20 Ctrl+N  next snapshot (in-memory drafts are preserved)\n\
     \x20 Ctrl+B  previous snapshot\n\
     \x20 a      toggle approved flag (image focus)\n\
     \x20 Ctrl+K  create game-render snapshot from current render\n\
     \x20 Ctrl+T  create reviewer terminal self-snapshot\n\
     \x20 Ctrl+G  approve current render (solved; prompts; approve & next / stay)\n\
     \x20 Ctrl+R  toggle alternate reference when it differs\n\
     \x20 Ctrl+O  queue list / filters / jump\n\
     \x20 Ctrl+P  cancel/quit\n\n\
     Run via: cargo run -p game --features debug-tools --bin snapshot_review -- <args>"
}

fn usage() -> std::process::ExitCode {
    eprintln!("{}", usage_text());
    std::process::ExitCode::from(2)
}

fn main() -> std::process::ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    if args.first().is_some_and(|arg| arg == "goldens" || arg == "--goldens") {
        let mut base = snapshot::snapshots_dir();
        let mut fresh = false;
        let mut i = 1;
        while i < args.len() {
            match args[i].as_str() {
                "--fresh" => fresh = true,
                "--snapshots-dir" | "--issues-dir" => {
                    i += 1;
                    match args.get(i) {
                        Some(value) => base = PathBuf::from(value),
                        None => return usage(),
                    }
                }
                "--help" | "-h" => {
                    println!("{}", usage_text());
                    return std::process::ExitCode::SUCCESS;
                }
                _ => return usage(),
            }
            i += 1;
        }
        let snapshot_dirs = match debug::all_solved_snapshot_dirs_in(&base) {
            Ok(dirs) => dirs,
            Err(error) => {
                eprintln!("error: {error}");
                return std::process::ExitCode::FAILURE;
            }
        };
        let snapshot_roots: Vec<PathBuf> = snapshot_dirs
            .iter()
            .filter_map(|snapshot| snapshot.parent().map(Path::to_path_buf))
            .collect();
        if snapshot_roots.is_empty() {
            eprintln!("error: no solved golden snapshots found");
            return std::process::ExitCode::FAILURE;
        }
        let mut views = Vec::new();
        for snapshot_root in &snapshot_roots {
            match load_view(snapshot_root) {
                Ok(view) => views.push(view),
                Err(error) => {
                    eprintln!("error: {error}");
                    return std::process::ExitCode::FAILURE;
                }
            }
        }
        let mut app = ReviewApp::new_with_mode(views, ReviewMode::Golden, Some(base.clone()), fresh);
        return match run_tui(&mut app) {
            Ok(outcomes) => {
                for outcome in &outcomes {
                    if !matches!(outcome, NoteOutcome::Skipped { .. }) {
                        println!("{outcome}");
                    }
                }
                std::process::ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("error: {error}");
                std::process::ExitCode::FAILURE
            }
        };
    }
    let mut targets: Vec<String> = Vec::new();
    let mut all = false;
    let mut fresh = false;
    let mut snapshots_dir: Option<PathBuf> = None;

    let mut i = 0;
    while i < args.len() {
        match args[i].as_str() {
            "--help" | "-h" => {
                println!("{}", usage_text());
                return std::process::ExitCode::SUCCESS;
            }
            "--all" => all = true,
            "--fresh" => fresh = true,
            "--snapshots-dir" | "--issues-dir" => {
                i += 1;
                match args.get(i) {
                    Some(value) => snapshots_dir = Some(PathBuf::from(value)),
                    None => return usage(),
                }
            }
            other if other.starts_with("--") => return usage(),
            other => targets.push(other.to_string()),
        }
        i += 1;
    }
    if all && !targets.is_empty() {
        return usage();
    }

    match run(&targets, all, snapshots_dir, fresh) {
        Ok(outcomes) => {
            if outcomes.is_empty() {
                println!("cancelled; no notes");
            } else {
                for outcome in &outcomes {
                    println!("{outcome}");
                }
            }
            std::process::ExitCode::SUCCESS
        }
        Err(error) => {
            eprintln!("error: {error}");
            std::process::ExitCode::FAILURE
        }
    }
}

/// What happened to one issue's note.
enum NoteOutcome {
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
enum ApprovalState {
    Unapproved,
    Approved { reviewer: String },
    ChangedSince { reviewer: String },
    InvalidArchive { reviewer: String },
}

impl ApprovalState {
    fn short_label(&self) -> String {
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
struct ApprovalInfo {
    state: ApprovalState,
    detail: String,
    regions: Vec<debug::GoldenRegion>,
    /// Validated archived approved copy, when one could be loaded.
    archived: Option<Vec<Vec<Glyph>>>,
}

impl Default for ApprovalInfo {
    fn default() -> Self {
        ApprovalInfo {
            state: ApprovalState::Unapproved,
            detail: "not yet human-approved".to_string(),
            regions: Vec::new(),
            archived: None,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ReferenceKind {
    Approved,
    UnapprovedCandidate,
    Candidate,
    Capture,
    LastApproved,
}

impl ReferenceKind {
    fn label(self) -> &'static str {
        match self {
            ReferenceKind::Approved => "approved",
            ReferenceKind::UnapprovedCandidate => "unapproved candidate",
            ReferenceKind::Candidate => "candidate",
            ReferenceKind::Capture => "capture",
            ReferenceKind::LastApproved => "last-approved",
        }
    }
}

struct ActiveReference<'a> {
    kind: ReferenceKind,
    buffer: &'a [Vec<Glyph>],
}

impl ActiveReference<'_> {
    fn label(&self) -> &'static str {
        self.kind.label()
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum SnapshotKind {
    Game,
    SelfSnapshot,
}

impl SnapshotKind {
    fn as_str(self) -> &'static str {
        match self {
            SnapshotKind::Game => "game",
            SnapshotKind::SelfSnapshot => "self_snapshot",
        }
    }
}

/// One snapshot loaded for review.
struct SnapshotView {
    number: String,
    snapshot_root: PathBuf,
    solved: bool,
    kind: SnapshotKind,
    /// True for snapshots created in this session and not yet written to disk.
    in_memory: bool,
    approved: bool,
    approved_auto: bool,
    /// Source game state/input history used to materialise a new game-render
    /// snapshot on save.
    game_state_text: Option<String>,
    input_history_text: Option<String>,
    /// `screen.txt`: the committed candidate for solved snapshots, or the saved
    /// capture for open snapshots.
    candidate: Vec<Vec<Glyph>>,
    /// Fresh render of the current working tree.
    after: Vec<Vec<Glyph>>,
    /// Issue-capture flags (`flags.json`), distinct from golden regions.
    regions: Vec<Region>,
    /// Working draft of golden approval regions.
    golden_regions: Vec<debug::GoldenRegion>,
    /// Persisted region baseline; drafts differ from this when dirty.
    golden_regions_baseline: Vec<debug::GoldenRegion>,
    /// Next number assigned to a newly drawn region; never decreases, so
    /// deleting a region does not cause its number (or others) to be reused.
    next_golden_region_number: u32,
    /// Per-snapshot geometry undo stack (bad/good/delete operations).
    undo_stack: Vec<Vec<debug::GoldenRegion>>,
    approval: ApprovalInfo,
    /// Human notes (`notes.md`) plus LLM analysis (`analysis.md`).
    document: String,
}

impl SnapshotView {
    fn primary_reference(&self) -> ActiveReference<'_> {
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

    fn alternate_reference(&self) -> Option<ActiveReference<'_>> {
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

    fn active_reference(&self, alternate: bool) -> ActiveReference<'_> {
        if alternate {
            if let Some(alt) = self.alternate_reference() {
                return alt;
            }
        }
        self.primary_reference()
    }

    fn regions_dirty(&self) -> bool {
        self.golden_regions != self.golden_regions_baseline
    }

    fn candidate_delta_vs_approved(&self) -> Option<usize> {
        self.approval
            .archived
            .as_ref()
            .map(|approved| diff_pane_count(approved, &self.candidate))
    }

    /// Stable identity for persisted reviewed state, independent of queue
    /// position when new fixtures are inserted or solved snapshots move.
    fn state_key(&self) -> String {
        format!(
            "{}/{}",
            if self.solved { "solved" } else { "open" },
            self.number
        )
    }
}

fn snapshot_link_warnings(snapshot_root: &Path, regions: &[debug::GoldenRegion]) -> Vec<String> {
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

fn build_document(view: &SnapshotView) -> String {
    let primary = view.primary_reference();
    let diff = diff_pane_count(primary.buffer, &view.after);
    let raw_human = snapshot_note_path(&view.snapshot_root)
        .and_then(|path| std::fs::read_to_string(path).ok())
        .unwrap_or_default();
    let raw_analysis = std::fs::read_to_string(view.snapshot_root.join("analysis.md")).unwrap_or_default();
    let warnings = snapshot_link_warnings(&view.snapshot_root, &view.golden_regions);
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
        let mut block = String::from("\n=== BAD REGIONS (draft) ===\n");
        for region in view.golden_regions.iter().filter(|r| r.status == "bad") {
            block.push_str(&format!(
                "#{} {} [{}:{}:{}:{}]",
                region.number,
                region.status,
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
        block
    };
    format!(
        "Status: {}; {}; {}\nApproved flag: {}\nHuman approval: {}\nReference: {}{}\n\n=== SNAPSHOT NOTES (notes.md) ===\n{raw_human}{}{}",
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

fn load_approval_info(
    snapshot_dir: &Path,
    candidate_text: &str,
    expected_dims: Option<(usize, usize)>,
) -> Result<ApprovalInfo, String> {
    let Some(entry) = debug::latest_approval(snapshot_dir) else {
        return Ok(ApprovalInfo::default());
    };
    let saved_hash = debug::golden_screen_hash(candidate_text);
    let approved_hash = entry
        .get("screen_hash")
        .and_then(|value| value.as_str())
        .unwrap_or("");
    let reviewer = entry
        .get("reviewer")
        .and_then(|value| value.as_str())
        .unwrap_or("unknown")
        .to_string();
    let approved_at = entry
        .get("approved_at")
        .and_then(|value| value.as_str())
        .unwrap_or("?");
    let note = entry
        .get("note")
        .and_then(|value| value.as_str())
        .unwrap_or("");
    let note_suffix = if note.is_empty() {
        String::new()
    } else {
        format!(" — {note}")
    };
    let saved_copy = entry
        .get("saved_copy")
        .and_then(|value| value.as_str())
        .unwrap_or("");
    let regions = debug::approval_regions(&entry);

    let archived_result: Result<Vec<Vec<Glyph>>, String> = (|| {
        if saved_copy.is_empty() {
            return Err("approval has no saved archived copy".to_string());
        }
        let path = snapshot_dir.join(saved_copy);
        let rows = debug::parse_screen_text_file(&path)
            .map_err(|error| format!("could not read {saved_copy}: {error}"))?;
        let buffer = cells_to_buffer(&rows);
        let dims = (
            buffer.len(),
            buffer.first().map_or(0, Vec::len),
        );
        if let Some(expected) = expected_dims {
            if dims != expected {
                return Err(format!(
                    "archived copy size {}x{} does not match screen {}x{}",
                    dims.0, dims.1, expected.0, expected.1
                ));
            }
        }
        Ok(buffer)
    })();

    Ok(match archived_result {
        Err(reason) => ApprovalInfo {
            state: ApprovalState::InvalidArchive {
                reviewer: reviewer.clone(),
            },
            detail: format!(
                "approval archive invalid ({reason}); last approved copy: {saved_copy}{note_suffix}"
            ),
            regions,
            archived: None,
        },
        Ok(buffer) => {
            if approved_hash == saved_hash {
                ApprovalInfo {
                    state: ApprovalState::Approved {
                        reviewer: reviewer.clone(),
                    },
                    detail: format!("approved by {reviewer} on {approved_at}{note_suffix}"),
                    regions,
                    archived: Some(buffer),
                }
            } else {
                ApprovalInfo {
                    state: ApprovalState::ChangedSince {
                        reviewer: reviewer.clone(),
                    },
                    detail: format!(
                        "changed since approval by {reviewer} on {approved_at}; last approved copy: {saved_copy}{note_suffix}"
                    ),
                    regions,
                    archived: Some(buffer),
                }
            }
        }
    })
}

#[cfg(test)]
fn approval_fields(
    snapshot_dir: &Path,
    saved_text: &str,
) -> Result<(String, String, Option<Vec<Vec<Glyph>>>), String> {
    let info = load_approval_info(snapshot_dir, saved_text, None)?;
    Ok((info.state.short_label(), info.detail, info.archived))
}

fn run(
    targets: &[String],
    all: bool,
    snapshots_dir: Option<PathBuf>,
    fresh: bool,
) -> Result<Vec<NoteOutcome>, String> {
    let base = snapshots_dir.unwrap_or_else(snapshot::snapshots_dir);
    let snapshot_roots = if all || targets.is_empty() {
        discover_open_snapshots(&base)?
    } else {
        targets
            .iter()
            .map(|target| resolve_snapshot_root(target, &base))
            .collect::<Result<Vec<_>, _>>()?
    };
    if snapshot_roots.is_empty() {
        return Err("no open snapshots to review".to_string());
    }

    let mut views = Vec::new();
    for snapshot_root in &snapshot_roots {
        views.push(load_view(snapshot_root)?);
    }

    let mut app = ReviewApp::new_with_mode(views, ReviewMode::Open, Some(base.clone()), fresh);
    run_tui(&mut app)
}

fn resolve_snapshot_root(target: &str, base: &Path) -> Result<PathBuf, String> {
    let path = if target.chars().all(|c| c.is_ascii_digit()) {
        let number = format!(
            "{:04}",
            target.parse::<u32>().map_err(|e| e.to_string())?
        );
        let open = base.join(&number);
        let solved = base.join("solved").join(&number);
        let exists = |root: &Path| {
            let sd = root.join("snapshot");
            sd.join("game_state.json").exists()
                || (sd.join("screen.txt").exists()
                    && std::fs::read_to_string(sd.join("review.json"))
                        .ok()
                        .and_then(|t| serde_json::from_str::<serde_json::Value>(&t).ok())
                        .and_then(|v| v.get("kind").and_then(|k| k.as_str()).map(str::to_owned))
                        .as_deref()
                        == Some("self_snapshot"))
        };
        if exists(&open) {
            open
        } else if exists(&solved) {
            solved
        } else {
            open
        }
    } else {
        let candidate = PathBuf::from(target);
        if candidate.is_absolute() {
            candidate
        } else {
            base.join(target)
        }
    };
    let path = path
        .canonicalize()
        .map_err(|error| format!("no capture at {}: {error}", path.display()))?;
    let snapshot_dir = path.join("snapshot");
    let is_self = std::fs::read_to_string(snapshot_dir.join("review.json"))
        .ok()
        .and_then(|text| serde_json::from_str::<serde_json::Value>(&text).ok())
        .and_then(|v| v.get("kind").and_then(|k| k.as_str()).map(str::to_owned))
        == Some("self_snapshot".to_string());
    if !snapshot_dir.join("game_state.json").exists()
        && !(is_self && snapshot_dir.join("screen.txt").exists())
    {
        return Err(format!(
            "no capture at {} (expected snapshot/game_state.json or self snapshot)",
            path.display()
        ));
    }
    Ok(path)
}

/// Every open capture under `base`, numerically sorted. `solved/` and
/// non-capture entries are skipped.
fn discover_open_snapshots(base: &Path) -> Result<Vec<PathBuf>, String> {
    let base = base
        .canonicalize()
        .map_err(|error| format!("could not locate {}: {error}", base.display()))?;
    let mut dirs = Vec::new();
    for entry in std::fs::read_dir(&base).map_err(|error| error.to_string())? {
        let path = entry.map_err(|error| error.to_string())?.path();
        if !path.is_dir() {
            continue;
        }
        if path.file_name().and_then(|name| name.to_str()) == Some("solved") {
            continue;
        }
        let snapshot_dir = path.join("snapshot");
        let is_self = std::fs::read_to_string(snapshot_dir.join("review.json"))
            .ok()
            .and_then(|text| serde_json::from_str::<serde_json::Value>(&text).ok())
            .and_then(|v| v.get("kind").and_then(|k| k.as_str()).map(str::to_owned))
            == Some("self_snapshot".to_string());
        if snapshot_dir.join("game_state.json").exists()
            || (is_self && snapshot_dir.join("screen.txt").exists())
        {
            dirs.push(path);
        }
    }
    dirs.sort();
    Ok(dirs)
}

/// Read `flags.json`, accepting both schemas: the newer `world`/`screen` pair
/// and the older `region`/`screen_region` (+ optional per-square `squares`).
/// A missing file (e.g. `snapshots/0020`) means "no flagged regions".
fn load_flags(path: &Path) -> Result<Vec<Region>, String> {
    if !path.exists() {
        return Ok(Vec::new());
    }
    let text = std::fs::read_to_string(path)
        .map_err(|error| format!("could not read {}: {error}", path.display()))?;
    let value: serde_json::Value = serde_json::from_str(&text)
        .map_err(|error| format!("could not parse {}: {error}", path.display()))?;
    let entries = value
        .as_array()
        .ok_or_else(|| format!("{}: expected a JSON array", path.display()))?;

    let mut regions = Vec::new();
    for entry in entries {
        let screen = entry.get("screen").or_else(|| entry.get("screen_region"));
        let world = entry.get("world").or_else(|| entry.get("region"));
        let (Some(screen), Some(world)) = (screen, world) else {
            continue;
        };
        let screen_min = point(screen, 0)?;
        let screen_max = point(screen, 1)?;
        let world_min = point(world, 0)?;
        let world_max = point(world, 1)?;
        let next_number = regions
            .iter()
            .map(|region: &Region| region.number)
            .max()
            .unwrap_or(0)
            + 1;
        let number = entry
            .get("number")
            .and_then(|value| value.as_u64())
            .filter(|number| *number > 0)
            .map(|number| number as u32)
            .unwrap_or(next_number);
        regions.push(Region {
            number,
            world_min: WorldSquare::new(world_min.0, world_min.1),
            world_max: WorldSquare::new(world_max.0, world_max.1),
            screen_min: ScreenBufferSquare::new(screen_min.0, screen_min.1),
            screen_max: ScreenBufferSquare::new(screen_max.0, screen_max.1),
        });
    }
    Ok(regions)
}

fn point(value: &serde_json::Value, index: usize) -> Result<(i32, i32), String> {
    let pair = value
        .get(index)
        .and_then(|v| v.as_array())
        .ok_or_else(|| "flag bounds must be a pair of [x, y]".to_string())?;
    let x = pair.first().and_then(|v| v.as_i64()).ok_or("missing x")? as i32;
    let y = pair.get(1).and_then(|v| v.as_i64()).ok_or("missing y")? as i32;
    Ok((x, y))
}

/// Turn parsed `screen.txt` rows (`[y][x]` characters + colors) into a `[x][y]`
/// glyph buffer, the indexing `Screen::screen_buffer` uses.
fn cells_to_buffer(rows: &[Vec<debug::Cell>]) -> Vec<Vec<Glyph>> {
    let height = rows.len();
    let width = rows.first().map_or(0, Vec::len);
    let mut buffer = vec![vec![blank_glyph(); height]; width];
    for (y, row) in rows.iter().enumerate() {
        for (x, cell) in row.iter().enumerate() {
            buffer[x][y] = Glyph::new(cell.character, cell.fg, cell.bg);
        }
    }
    buffer
}

/// Load one capture: read its flags, parse the saved screen, and render the
/// current tree as "after". Cropping happens at draw time.
fn load_view(snapshot_root: &Path) -> Result<SnapshotView, String> {
    let snapshot_dir = snapshot_root.join("snapshot");
    let number = snapshot_root
        .file_name()
        .and_then(|name| name.to_str())
        .map(str::to_owned)
        .unwrap_or_default();
    let solved = snapshot_root
        .parent()
        .and_then(|parent| parent.file_name())
        .and_then(|name| name.to_str())
        == Some("solved");

    let review_value = std::fs::read_to_string(snapshot_root.join("snapshot/review.json"))
        .ok()
        .and_then(|text| serde_json::from_str::<serde_json::Value>(&text).ok());
    let kind = if review_value
        .as_ref()
        .and_then(|v| v.get("kind"))
        .and_then(|v| v.as_str())
        == Some("self_snapshot")
    {
        SnapshotKind::SelfSnapshot
    } else {
        SnapshotKind::Game
    };
    let flag_regions = load_flags(&snapshot_root.join("flags.json"))?;
    let unified_flags: Vec<debug::GoldenRegion> = flag_regions
        .into_iter()
        .map(|region| debug::GoldenRegion {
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
    let regions = Vec::new();

    let saved_text = std::fs::read_to_string(snapshot_dir.join("screen.txt"))
        .map_err(|error| format!("could not read {}: {error}", snapshot_dir.join("screen.txt").display()))?;
    let before_rows = debug::parse_screen_text(&saved_text)?;
    let candidate = cells_to_buffer(&before_rows);
    let after = if kind == SnapshotKind::SelfSnapshot {
        candidate.clone()
    } else {
        debug::render_snapshot_headless_buffer(&snapshot_dir)?
    };
    let candidate_dims = (candidate.len(), candidate.first().map_or(0, Vec::len));
    let after_dims = (after.len(), after.first().map_or(0, Vec::len));
    if candidate_dims != after_dims || candidate_dims.0 == 0 || candidate_dims.1 == 0 {
        return Err(format!(
            "{}: capture size {}x{} does not match the render {}x{}",
            snapshot_root.display(),
            candidate_dims.0,
            candidate_dims.1,
            after_dims.0,
            after_dims.1,
        ));
    }
    let dims = candidate_dims;
    let approval = if kind == SnapshotKind::SelfSnapshot {
        ApprovalInfo::default()
    } else {
        load_approval_info(&snapshot_dir, &saved_text, Some(dims))?
    };
    let review_regions = review_value
        .as_ref()
        .and_then(|v| v.get("regions"))
        .and_then(|v| v.as_array())
        .map(|items| {
            debug::approval_regions(&serde_json::json!({ "regions": items.clone() }))
        })
        .unwrap_or_default();
    let mut golden_regions = if !approval.regions.is_empty() {
        approval.regions.clone()
    } else if !review_regions.is_empty() {
        review_regions
    } else {
        unified_flags
    };
    normalize_regions(&mut golden_regions);
    let golden_regions_baseline = golden_regions.clone();
    let note_empty = snapshot_note_path(snapshot_root)
        .and_then(|path| std::fs::read_to_string(path).ok())
        .map(|text| text.trim().is_empty())
        .unwrap_or(true);
    let review_approved = review_value
        .as_ref()
        .and_then(|v| v.get("approved"))
        .and_then(|v| v.as_bool());
    let approved = review_approved.unwrap_or_else(|| {
        solved || (note_empty && golden_regions.is_empty())
    });
    let approved_auto = review_approved.is_none() && !solved;
    let game_state_text = std::fs::read_to_string(snapshot_dir.join("game_state.json")).ok();
    let input_history_text = std::fs::read_to_string(snapshot_dir.join("input_history.json")).ok();
    let next_golden_region_number = debug::max_region_number(&snapshot_dir)
        .max(
            golden_regions
                .iter()
                .filter(|region| region.status == "bad")
                .map(|region| region.number)
                .max()
                .unwrap_or(0),
        )
        .saturating_add(1);
    let mut view = SnapshotView {
        number,
        snapshot_root: snapshot_root.to_path_buf(),
        solved,
        kind,
        in_memory: false,
        approved,
        approved_auto,
        game_state_text,
        input_history_text,
        candidate,
        after,
        regions,
        golden_regions,
        golden_regions_baseline,
        next_golden_region_number,
        undo_stack: Vec::new(),
        approval,
        document: String::new(),
    };
    view.document = build_document(&view);
    Ok(view)
}

// --- crop & panes ---

/// An exclusive character-cell rectangle, shared by all three panes.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Crop {
    x0: usize,
    x1: usize,
    y0: usize,
    y1: usize,
}

impl Crop {
    fn width(&self) -> usize {
        self.x1.saturating_sub(self.x0)
    }

    fn height(&self) -> usize {
        self.y1.saturating_sub(self.y0)
    }
}

/// The character-cell bounding box of the flagged regions (inclusive), or
/// `None` when there are none.
fn focus_rect(regions: &[Region]) -> Option<(usize, usize, usize, usize)> {
    let mut bounds: Option<(i32, i32, i32, i32)> = None;
    for region in regions {
        let rect = (
            region.screen_min.x,
            region.screen_min.y,
            region.screen_max.x,
            region.screen_max.y,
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

/// The crop shown in a pane: as much of the frame as the pane fits, centered on
/// `focus` (or the frame center with no focus) and clamped to the frame. The
/// left edge is snapped even so two-column squares stay aligned.
fn window_crop(
    frame_width: usize,
    frame_height: usize,
    pane_width: usize,
    pane_height: usize,
    focus: Option<(usize, usize, usize, usize)>,
) -> Crop {
    let mut width = frame_width.min(pane_width.max(1));
    width -= width & 1;
    let height = frame_height.min(pane_height.max(1));

    // Center on the focus; fall back to the frame center only when there are no
    // flagged regions. A single-cell focus still has a definite center.
    let (cx, cy) = match focus {
        Some((fx0, fy0, fx1, fy1)) => ((fx0 + fx1) / 2, (fy0 + fy1) / 2),
        None => (frame_width / 2, frame_height / 2),
    };

    let max_x0 = frame_width.saturating_sub(width);
    let x0 = cx.saturating_sub(width / 2).min(max_x0) & !1;
    let max_y0 = frame_height.saturating_sub(height);
    let y0 = cy.saturating_sub(height / 2).min(max_y0);

    Crop {
        x0,
        x1: (x0 + width).min(frame_width),
        y0,
        y1: (y0 + height).min(frame_height),
    }
}

/// True if `(sx, sy)` is covered by a good overlay cutout (which sits above
/// bad regions and masks them back to the golden default).
fn covered_by_good(regions: &[debug::GoldenRegion], sx: i32, sy: i32) -> bool {
    regions.iter().any(|region| {
        region.status == "good"
            && sx >= region.bounds[0]
            && sx <= region.bounds[2]
            && sy >= region.bounds[1]
            && sy <= region.bounds[3]
    })
}

fn rects_intersect(a: [i32; 4], b: [i32; 4]) -> bool {
    a[0] <= b[2] && a[2] >= b[0] && a[1] <= b[3] && a[3] >= b[1]
}

/// Drop fully-masked bad regions and cutouts that no longer overlap bad area.
/// Good overlays act as a layer above bad regions; fully covering a bad region
/// deletes it.
fn normalize_regions(regions: &mut Vec<debug::GoldenRegion>) {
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
fn effective_golden_region_index(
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
fn golden_focus_rect(regions: &[debug::GoldenRegion]) -> Option<(usize, usize, usize, usize)> {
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

/// Union of capture flags and golden regions, so loaded/created golden regions
/// stay in the crop even when the fixture has no capture flags.
fn focus_rect_for(
    regions: &[Region],
    golden_regions: &[debug::GoldenRegion],
) -> Option<(usize, usize, usize, usize)> {
    match (focus_rect(regions), golden_focus_rect(golden_regions)) {
        (Some(a), Some(b)) => Some((a.0.min(b.0), a.1.min(b.1), a.2.max(b.2), a.3.max(b.3))),
        (Some(a), None) => Some(a),
        (None, Some(b)) => Some(b),
        (None, None) => None,
    }
}

/// True if the character cell `(cx, cy)` lies in any flagged region.
fn in_region(regions: &[Region], cx: usize, cy: usize) -> bool {
    regions.iter().any(|region| {
        let x0 = (2 * region.screen_min.x).max(0) as usize;
        let x1 = (2 * region.screen_max.x + 1).max(0) as usize;
        let y0 = region.screen_min.y.max(0) as usize;
        let y1 = region.screen_max.y.max(0) as usize;
        cx >= x0 && cx <= x1 && cy >= y0 && cy <= y1
    })
}

/// Test helper: build the legacy three-pane view (clean capture, marked
/// capture, clean current render) for crop/layout assertions.
fn golden_region_tint(region: &debug::GoldenRegion) -> (RGB8, f32) {
    match region.status.as_str() {
        "good" => (RGB8::new(60, 220, 90), 0.20),
        _ => (RGB8::new(255, 80, 60), 0.35),
    }
}

#[cfg(test)]
fn in_golden_region(regions: &[debug::GoldenRegion], cx: usize, cy: usize) -> Option<(RGB8, f32)> {
    let sx = (cx / 2) as i32;
    let sy = cy as i32;
    effective_golden_region_index(regions, sx, sy)
        .map(|index| golden_region_tint(&regions[index]))
}

#[cfg(test)]
fn build_panes(
    before: &[Vec<Glyph>],
    after: &[Vec<Glyph>],
    crop: &Crop,
    regions: &[Region],
    golden_regions: &[debug::GoldenRegion],
) -> ([Vec<Vec<Glyph>>; 3], u16, u16) {
    let width = crop.width();
    let height = crop.height();
    let build = |source: &[Vec<Glyph>], with_regions: bool, only_golden: bool| {
        let mut pane = vec![vec![blank_glyph(); height]; width];
        for cx in crop.x0..crop.x1 {
            for cy in crop.y0..crop.y1 {
                let mut glyph = source[cx][cy];
                if let Some((color, strength)) = in_golden_region(golden_regions, cx, cy) {
                    glyph = tint_glyph(glyph, color, strength);
                } else if with_regions && !only_golden && in_region(regions, cx, cy) {
                    glyph = tint_glyph(glyph, FLAG_TINT, FLAG_STRENGTH);
                }
                pane[cx - crop.x0][cy - crop.y0] = glyph;
            }
        }
        pane
    };
    let panes = [
        build(before, false, false),
        build(before, true, false),
        build(after, false, false),
    ];
    (panes, width as u16, height as u16)
}

// --- note ---

fn golden_status_marker(status: &str) -> char {
    match status {
        "good" => 'G',
        "bad" => 'B',
        _ => '?',
    }
}

fn golden_label_colors(status: &str, selected: bool) -> (RGB8, RGB8) {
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

fn draw_selected_border(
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

fn build_overlay_pane(
    source: &[Vec<Glyph>],
    crop: &Crop,
    flags: &[Region],
    golden_regions: &[debug::GoldenRegion],
    overlay_on: bool,
    selected: Option<usize>,
    next_region_number: u32,
    drag_good: bool,
    drag_preview: Option<[i32; 4]>,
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
            if overlay_on {
                let sx = (cx / 2) as i32;
                let sy = cy as i32;
                let in_bad = golden_regions.iter().any(|region| {
                    region.status == "bad"
                        && sx >= region.bounds[0]
                        && sx <= region.bounds[2]
                        && sy >= region.bounds[1]
                        && sy <= region.bounds[3]
                });
                let in_good = covered_by_good(golden_regions, sx, sy);
                if let Some(index) = effective_golden_region_index(golden_regions, sx, sy) {
                    let region = &golden_regions[index];
                    if selected == Some(index) {
                        glyph = tint_glyph(
                            glyph,
                            review_ui::REGION_SELECTED_TINT,
                            review_ui::REGION_SELECTED_TINT_STRENGTH,
                        );
                    } else {
                        let (color, strength) = golden_region_tint(region);
                        glyph = tint_glyph(glyph, color, strength);
                    }
                } else if in_bad && in_good {
                    // Good overlay cutout visibly masks bad area back to good.
                    glyph = tint_glyph(glyph, RGB8::new(60, 220, 90), 0.20);
                } else if in_region(flags, cx, cy) {
                    glyph = tint_glyph(glyph, FLAG_TINT, FLAG_STRENGTH);
                }
            }
            if let Some(bounds) = drag_preview {
                if in_bounds(&bounds, cx, cy) {
                    glyph = tint_glyph(
                        glyph,
                        review_ui::REGION_DRAG_TINT,
                        review_ui::REGION_DRAG_TINT_STRENGTH,
                    );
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
            if region.status != "bad" {
                continue;
            }
            let label = format!("{}:{}", region.number, golden_status_marker(&region.status));
            draw_label(&region.bounds, &label, &region.status, selected == Some(index));
        }
    }
    if let Some(bounds) = drag_preview {
        if !drag_good {
            let label = format!("{}:B", next_region_number);
            draw_label(&bounds, &label, "bad", true);
        }
    }
    pane
}

/// Visible glyph equality: parsed screen text cannot represent
/// `bg_transparent`, while live screen buffers can carry it even though it is
/// already baked into the displayed fg/bg colors.
fn glyphs_visibly_equal(a: &Glyph, b: &Glyph) -> bool {
    a.character == b.character
        && a.fg_color == b.fg_color
        && a.bg_color == b.bg_color
}

fn diff_breakdown_for(
    regions: &[debug::GoldenRegion],
    reference: &[Vec<Glyph>],
    current: &[Vec<Glyph>],
) -> debug::DiffBreakdown {
    let mut breakdown = debug::DiffBreakdown::default();
    for (cx, (a_col, b_col)) in reference.iter().zip(current.iter()).enumerate() {
        for (cy, (a, b)) in a_col.iter().zip(b_col.iter()).enumerate() {
            if !glyphs_visibly_equal(a, b) {
                match debug::classify_screen_square(regions, (cx / 2) as i32, cy as i32) {
                    debug::DiffClass::Ignored => breakdown.ignored += 1,
                    debug::DiffClass::KnownBad => breakdown.known_bad += 1,
                    debug::DiffClass::Gated => breakdown.gated += 1,
                }
            }
        }
    }
    breakdown
}

/// Diff pane: current render with changed characters highlighted in
/// red/magenta so the changed area reads at a glance.
fn build_diff_pane(
    before: &[Vec<Glyph>],
    after: &[Vec<Glyph>],
    crop: &Crop,
    regions: &[debug::GoldenRegion],
) -> Vec<Vec<Glyph>> {
    let width = crop.width();
    let height = crop.height();
    let mut pane = vec![vec![blank_glyph(); height]; width];
    for cx in crop.x0..crop.x1 {
        for cy in crop.y0..crop.y1 {
            let glyph = after[cx][cy];
            pane[cx - crop.x0][cy - crop.y0] = if !glyphs_visibly_equal(&before[cx][cy], &glyph) {
                let (color, strength) =
                    match debug::classify_screen_square(regions, (cx / 2) as i32, cy as i32) {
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
    pane
}

/// Number of differing character cells between two same-sized glyph buffers.
fn diff_pane_count(before: &[Vec<Glyph>], after: &[Vec<Glyph>]) -> usize {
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

fn atomic_write(path: &Path, contents: &str) -> Result<(), String> {
    use std::io::Write;
    let parent = path.parent().unwrap_or(Path::new("."));
    std::fs::create_dir_all(parent)
        .map_err(|e| format!("could not create {}: {e}", parent.display()))?;
    let name = path.file_name().and_then(|n| n.to_str()).unwrap_or("file");
    let tmp = parent.join(format!(
        ".{name}.tmp-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map(|d| d.as_nanos())
            .unwrap_or(0)
    ));
    let result = (|| {
        let mut file = std::fs::File::create(&tmp)
            .map_err(|e| format!("could not create {}: {e}", tmp.display()))?;
        file.write_all(contents.as_bytes())
            .map_err(|e| format!("could not write {}: {e}", tmp.display()))?;
        file.sync_all()
            .map_err(|e| format!("could not sync {}: {e}", tmp.display()))?;
        std::fs::rename(&tmp, path)
            .map_err(|e| format!("could not commit {}: {e}", path.display()))
    })();
    if result.is_err() {
        let _ = std::fs::remove_file(&tmp);
    }
    result
}

fn process_is_alive(pid: u32) -> bool {
    if pid == 0 {
        return false;
    }
    let result = unsafe { libc::kill(pid as libc::pid_t, 0) };
    if result == 0 {
        return true;
    }
    // EPERM means the process exists but belongs to another user.
    std::io::Error::last_os_error().raw_os_error() == Some(libc::EPERM)
}

struct SnapshotLock {
    path: PathBuf,
    pid: u32,
}

impl SnapshotLock {
    fn acquire(base: &Path) -> Result<Self, String> {
        std::fs::create_dir_all(base)
            .map_err(|e| format!("could not create {}: {e}", base.display()))?;
        let path = base.join(".snapshot_review.lock");
        let pid = std::process::id();
        for attempt in 0..2 {
            match std::fs::OpenOptions::new()
                .write(true)
                .create_new(true)
                .open(&path)
            {
                Ok(mut file) => {
                    use std::io::Write;
                    let _ = write!(file, "{pid}\n");
                    let _ = file.sync_all();
                    return Ok(SnapshotLock { path, pid });
                }
                Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => {
                    let contents = std::fs::read_to_string(&path).unwrap_or_default();
                    let holder = contents.trim().parse::<u32>().ok();
                    let stale = match holder {
                        Some(holder_pid) => !process_is_alive(holder_pid),
                        None => {
                            // Corrupt/empty lock: only treat as stale if old.
                            std::fs::metadata(&path)
                                .and_then(|m| m.modified())
                                .ok()
                                .and_then(|t| t.elapsed().ok())
                                .is_some_and(|age| age > std::time::Duration::from_secs(5))
                        }
                    };
                    if stale && attempt == 0 {
                        let _ = std::fs::remove_file(&path);
                        continue;
                    }
                    return Err(format!(
                        "another snapshot_review save is in progress ({})",
                        path.display()
                    ));
                }
                Err(error) => return Err(format!("could not lock {}: {error}", path.display())),
            }
        }
        Err(format!("could not acquire lock {}", path.display()))
    }
}

impl Drop for SnapshotLock {
    fn drop(&mut self) {
        // Only remove our own lock in case a stale lock was replaced.
        let contents = std::fs::read_to_string(&self.path).unwrap_or_default();
        if contents.trim().parse::<u32>().ok() == Some(self.pid) {
            let _ = std::fs::remove_file(&self.path);
        }
    }
}

/// Serialize a `[x][y]` glyph buffer back into ANSI `screen.txt` text.
fn serialize_screen_buffer(buffer: &[Vec<Glyph>]) -> String {
    let width = buffer.len();
    let height = buffer.first().map_or(0, Vec::len);
    let mut out = String::new();
    for y in 0..height {
        for x in 0..width {
            out.push_str(&buffer[x][y].to_string());
        }
        out.push_str(&Glyph::reset_colors());
        out.push('\n');
    }
    out
}

fn write_review_json(
    snapshot_root: &Path,
    kind: SnapshotKind,
    approved: bool,
    regions: &[debug::GoldenRegion],
) -> Result<(), String> {
    let dir = snapshot_root.join("snapshot");
    std::fs::create_dir_all(&dir)
        .map_err(|e| format!("could not create {}: {e}", dir.display()))?;
    let body = serde_json::json!({
        "kind": kind.as_str(),
        "approved": approved,
        "regions": regions.iter().map(|r| r.json()).collect::<Vec<_>>(),
    });
    let text = serde_json::to_string_pretty(&body).map_err(|e| e.to_string())? + "\n";
    atomic_write(&dir.join("review.json"), &text)
}

/// Snapshot note path: canonical `notes.md`, or legacy `issue.md` if that is
/// the only file present.
fn snapshot_note_path(snapshot_root: &Path) -> Option<PathBuf> {
    let notes = snapshot_root.join("notes.md");
    if notes.exists() {
        return Some(notes);
    }
    let legacy = snapshot_root.join("issue.md");
    legacy.exists().then_some(legacy)
}

/// Append the note to the snapshot note file unless it is empty or absent.
/// Returns the outcome; the file is left untouched when skipped.
fn save_note(snapshot_root: &Path, number: &str, text: &str) -> Result<NoteOutcome, String> {
    let trimmed = text.trim_end();
    let Some(path) = snapshot_note_path(snapshot_root) else {
        return Ok(NoteOutcome::Skipped {
            number: number.to_owned(),
        });
    };
    if trimmed.trim().is_empty() {
        return Ok(NoteOutcome::Skipped {
            number: number.to_owned(),
        });
    }
    let mut contents = std::fs::read_to_string(&path)
        .map_err(|error| format!("could not read {}: {error}", path.display()))?;
    if !contents.ends_with('\n') {
        contents.push('\n');
    }
    contents.push_str(&format!(
        "\n## Appended note ({})\n\n{trimmed}\n",
        snapshot::today_utc()
    ));
    atomic_write(&path, &contents)?;
    Ok(NoteOutcome::Appended {
        number: number.to_owned(),
        path,
        chars: trimmed.chars().count(),
    })
}

// --- TUI ---

/// Choose side-by-side or stacked panes by whichever shows more of the frame.
/// Returns `(side_by_side, pane_width, pane_height)` in character cells/rows;
/// `pane_width` is even so two-column squares stay aligned.
#[cfg(test)]
fn choose_layout(
    region_cols: usize,
    rows: usize,
    frame_width: usize,
    frame_height: usize,
) -> (bool, usize, usize) {
    choose_layout_n(region_cols, rows, frame_width, frame_height, 3)
}

fn choose_layout_n(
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

enum Action {
    None,
    Redraw,
    SaveNote,
    Next,
    Previous,
    Cancel,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ReviewMode {
    Open,
    Golden,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Focus {
    Editor,
    Image,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum MessageLevel {
    Info,
    Success,
    Warning,
    Error,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ArmedAction {
    Quit,
}

#[derive(Clone, Copy, Debug)]
enum RegionDrag {
    Move {
        index: usize,
        grab: (i32, i32),
        original: [i32; 4],
    },
    Resize {
        index: usize,
        min_x: bool,
        max_x: bool,
        min_y: bool,
        max_y: bool,
        original: [i32; 4],
    },
}

#[derive(Clone)]
struct ApprovePrompt {
    approval_note: TextBuffer,
    editing_note: bool,
}

#[derive(Clone)]
struct RegionEditModal {
    index: usize,
    note: TextBuffer,
    link: TextBuffer,
    editing_link: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum QueueFilter {
    All,
    ReviewNeeded,
    Dirty,
    Approved,
}

impl QueueFilter {
    fn label(self) -> &'static str {
        match self {
            QueueFilter::All => "all",
            QueueFilter::ReviewNeeded => "review-needed",
            QueueFilter::Dirty => "dirty",
            QueueFilter::Approved => "approved",
        }
    }

    fn next(self) -> Self {
        match self {
            QueueFilter::All => QueueFilter::ReviewNeeded,
            QueueFilter::ReviewNeeded => QueueFilter::Dirty,
            QueueFilter::Dirty => QueueFilter::Approved,
            QueueFilter::Approved => QueueFilter::All,
        }
    }
}

#[derive(Clone)]
struct QueueModal {
    filter: QueueFilter,
    selected: usize,
    jump: TextBuffer,
    searching: bool,
}

#[derive(Clone)]
struct SessionState {
    note: TextBuffer,
    note_baseline: String,
    document_scroll: usize,
    selected_region: Option<usize>,
    overlay_on: bool,
    alternate_reference: bool,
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

#[derive(Clone, Copy)]
struct PaneGeometry {
    origin: (u16, u16),
    crop: Crop,
    width: usize,
    height: usize,
}

struct ReviewApp {
    views: Vec<SnapshotView>,
    index: usize,
    editor: TextBuffer,
    note_baseline: String,
    /// Scroll offset (lines) of the re-flowed issue document.
    document_scroll: usize,
    alternate_reference: bool,
    sessions: Vec<SessionState>,
    message: Option<String>,
    message_level: MessageLevel,
    term_width: u16,
    term_height: u16,
    last: HashMap<(u16, u16), Glyph>,
    dirty: bool,
    focus: Focus,
    selected_golden_region: Option<usize>,
    drag_anchor: Option<(i32, i32)>,
    drag_current: Option<(i32, i32)>,
    /// True while dragging a good overlay cutout (right mouse button).
    drag_good: bool,
    /// Active move/resize drag of an existing region/cutout.
    region_drag: Option<RegionDrag>,
    after_pane: Option<PaneGeometry>,
    overlay_on: bool,
    armed_action: Option<ArmedAction>,
    quit_prompt: bool,
    approve_prompt: Option<ApprovePrompt>,
    region_edit: Option<RegionEditModal>,
    queue_overlay: Option<QueueModal>,
    reviewed: Vec<bool>,
    state_path: Option<PathBuf>,
    base_dir: Option<PathBuf>,
}

fn review_state_path(base: &Path, mode: ReviewMode) -> Option<PathBuf> {
    let canonical = base.canonicalize().unwrap_or_else(|_| base.to_path_buf());
    let key = debug::golden_screen_hash(&format!("{:?}|{}", mode, canonical.display()));
    let dir = std::env::var_os("XDG_STATE_HOME")
        .map(PathBuf::from)
        .or_else(|| {
            std::env::var_os("HOME").map(|home| PathBuf::from(home).join(".local/state"))
        })
        .unwrap_or_else(std::env::temp_dir);
    Some(dir.join("snapshot_review").join(format!("{key}.json")))
}

impl ReviewApp {
    fn new_with_mode(
        views: Vec<SnapshotView>,
        mode: ReviewMode,
        base: Option<PathBuf>,
        fresh: bool,
    ) -> Self {
        let (term_width, term_height) = terminal_size().unwrap_or((120, 40));
        let session_count = views.len();
        let start_on_solved = views.first().is_some_and(|view| view.solved);
        let state_path = base
            .as_deref()
            .and_then(|base| review_state_path(base, mode));
        let mut app = ReviewApp {
            views,
            index: 0,
            editor: TextBuffer::new(),
            note_baseline: String::new(),
            document_scroll: 0,
            alternate_reference: false,
            sessions: vec![SessionState::default(); session_count],
            message: None,
            message_level: MessageLevel::Info,
            term_width,
            term_height,
            last: HashMap::new(),
            dirty: true,
            focus: if mode == ReviewMode::Golden || start_on_solved {
                Focus::Image
            } else {
                Focus::Editor
            },
            selected_golden_region: None,
            drag_anchor: None,
            drag_current: None,
            drag_good: false,
            region_drag: None,
            after_pane: None,
            overlay_on: true,
            armed_action: None,
            quit_prompt: false,
            approve_prompt: None,
            region_edit: None,
            queue_overlay: None,
            reviewed: vec![false; session_count],
            state_path,
            base_dir: base,
        };
        if !fresh {
            app.load_state();
        }
        app
    }

    #[cfg(test)]
    fn new(views: Vec<SnapshotView>) -> Self {
        Self::new_with_mode(views, ReviewMode::Open, None, true)
    }

    #[cfg(test)]
    fn new_golden(views: Vec<SnapshotView>) -> Self {
        Self::new_with_mode(views, ReviewMode::Golden, None, true)
    }

    fn load_state(&mut self) {
        let Some(path) = self.state_path.as_ref() else {
            return;
        };
        let Ok(text) = std::fs::read_to_string(path) else {
            return;
        };
        let Ok(value) = serde_json::from_str::<serde_json::Value>(&text) else {
            return;
        };
        if let Some(current) = value.get("current").and_then(|v| v.as_str()) {
            if let Some(index) = self.views.iter().position(|view| view.state_key() == current) {
                self.index = index;
            }
        } else if let Some(index) = value.get("index").and_then(|v| v.as_u64()) {
            let index = index as usize;
            if index < self.views.len() {
                self.index = index;
            }
        }
        if let Some(reviewed) = value.get("reviewed").and_then(|v| v.as_object()) {
            for (index, view) in self.views.iter().enumerate() {
                if let Some(flag) = reviewed.get(&view.state_key()).and_then(|v| v.as_bool()) {
                    self.reviewed[index] = flag;
                }
            }
        } else if let Some(flags) = value.get("reviewed").and_then(|v| v.as_array()) {
            for (i, flag) in flags.iter().enumerate().take(self.reviewed.len()) {
                self.reviewed[i] = flag.as_bool().unwrap_or(false);
            }
        }
    }

    fn save_state(&self) {
        let Some(path) = self.state_path.as_ref() else {
            return;
        };
        if let Some(parent) = path.parent() {
            let _ = std::fs::create_dir_all(parent);
        }
        let mut reviewed = serde_json::Map::new();
        for (index, view) in self.views.iter().enumerate() {
            reviewed.insert(
                view.state_key(),
                serde_json::Value::Bool(self.reviewed.get(index).copied().unwrap_or(false)),
            );
        }
        let body = serde_json::json!({
            "current": self.current().state_key(),
            "reviewed": reviewed,
        });
        if let Ok(text) = serde_json::to_string_pretty(&body) {
            let _ = std::fs::write(path, text + "\n");
        }
    }

    fn current(&self) -> &SnapshotView {
        &self.views[self.index]
    }

    fn current_mut(&mut self) -> &mut SnapshotView {
        &mut self.views[self.index]
    }

    fn note_dirty(&self) -> bool {
        self.editor.text() != self.note_baseline
    }

    fn regions_dirty(&self) -> bool {
        self.current().regions_dirty()
    }

    fn has_unsaved_edits(&self) -> bool {
        self.note_dirty() || self.regions_dirty()
    }

    fn has_hidden_unsaved_edits(&self) -> bool {
        self.views.iter().enumerate().any(|(index, view)| {
            if index == self.index {
                return false;
            }
            view.regions_dirty()
                || self
                    .sessions
                    .get(index)
                    .is_some_and(|session| session.note.text() != session.note_baseline)
        })
    }

    fn store_session(&mut self) {
        if self.index >= self.sessions.len() {
            return;
        }
        self.sessions[self.index] = SessionState {
            note: self.editor.clone(),
            note_baseline: self.note_baseline.clone(),
            document_scroll: self.document_scroll,
            selected_region: self.selected_golden_region,
            overlay_on: self.overlay_on,
            alternate_reference: self.alternate_reference,
        };
    }

    fn load_session(&mut self) {
        let session = self
            .sessions
            .get(self.index)
            .cloned()
            .unwrap_or_default();
        self.editor = session.note;
        self.note_baseline = session.note_baseline;
        self.document_scroll = session.document_scroll;
        self.selected_golden_region = session.selected_region;
        self.overlay_on = session.overlay_on;
        self.alternate_reference = session.alternate_reference;
    }

    fn discard_current_edits(&mut self) {
        let view = &mut self.views[self.index];
        view.golden_regions = view.golden_regions_baseline.clone();
        self.editor = TextBuffer::new();
        self.note_baseline.clear();
        self.selected_golden_region = None;
        if let Some(session) = self.sessions.get_mut(self.index) {
            session.note = TextBuffer::new();
            session.note_baseline.clear();
            session.selected_region = None;
        }
        self.refresh_current_document();
    }

    fn discard_all_edits(&mut self) {
        for view in &mut self.views {
            view.golden_regions = view.golden_regions_baseline.clone();
            let document = build_document(view);
            view.document = document;
        }
        for session in &mut self.sessions {
            session.note = TextBuffer::new();
            session.note_baseline.clear();
            session.selected_region = None;
        }
        self.editor = TextBuffer::new();
        self.note_baseline.clear();
        self.selected_golden_region = None;
        let max_scroll = self.document_max_scroll();
        self.document_scroll = self.document_scroll.min(max_scroll);
    }

    fn refresh_current_document(&mut self) {
        let document = build_document(&self.views[self.index]);
        self.views[self.index].document = document;
        let max_scroll = self.document_max_scroll();
        self.document_scroll = self.document_scroll.min(max_scroll);
        if let Some(session) = self.sessions.get_mut(self.index) {
            session.document_scroll = self.document_scroll;
        }
    }

    fn snapshot_base_dir(&self) -> PathBuf {
        if let Some(base) = &self.base_dir {
            return base.clone();
        }
        let root = &self.current().snapshot_root;
        if root.parent().and_then(|p| p.file_name()).and_then(|n| n.to_str()) == Some("solved") {
            root.parent()
                .and_then(|p| p.parent())
                .map(Path::to_path_buf)
                .unwrap_or_else(|| root.parent().map(Path::to_path_buf).unwrap_or_default())
        } else {
            root.parent().map(Path::to_path_buf).unwrap_or_default()
        }
    }

    fn allocate_snapshot_number(&self) -> String {
        let mut max = 0u32;
        let base = self.snapshot_base_dir();
        for dir in [base.clone(), base.join("solved")] {
            if let Ok(entries) = std::fs::read_dir(&dir) {
                for entry in entries.flatten() {
                    if let Some(n) = entry.file_name().to_str().and_then(|s| s.parse::<u32>().ok()) {
                        max = max.max(n);
                    }
                }
            }
        }
        for view in &self.views {
            if let Ok(n) = view.number.parse::<u32>() {
                max = max.max(n);
            }
        }
        format!("{:04}", max + 1)
    }

    fn current_has_note(&self) -> bool {
        if !self.editor.text().trim().is_empty() {
            return true;
        }
        snapshot_note_path(&self.current().snapshot_root)
            .and_then(|path| std::fs::read_to_string(path).ok())
            .is_some_and(|text| !text.trim().is_empty())
    }

    fn current_approved(&self) -> bool {
        let view = self.current();
        if view.approved_auto {
            view.golden_regions.is_empty() && !self.current_has_note()
        } else {
            view.approved
        }
    }

    fn sync_auto_approved(&mut self) {
        let approved = self.current_approved();
        if self.current().approved_auto {
            self.current_mut().approved = approved;
        }
    }

    fn insert_new_snapshot(&mut self, view: SnapshotView) {
        self.store_session();
        let at = self.index;
        self.views.insert(at, view);
        self.sessions.insert(at, SessionState::default());
        self.reviewed.insert(at, false);
        self.editor = TextBuffer::new();
        self.note_baseline.clear();
        self.selected_golden_region = None;
        self.alternate_reference = false;
        self.document_scroll = 0;
        self.focus = Focus::Image;
        self.reset_transient_state();
        self.refresh_current_document();
    }

    fn create_game_snapshot(&mut self) -> Action {
        let some_game = self.current().kind == SnapshotKind::Game
            && self.current().game_state_text.is_some();
        if !some_game {
            self.notify(
                "cannot create a game render from this snapshot (no game state)",
                MessageLevel::Warning,
            );
            return Action::Redraw;
        }
        let base = self.snapshot_base_dir();
        let number = self.allocate_snapshot_number();
        let root = base.join(&number);
        let after = self.current().after.clone();
        let game_state_text = self.current().game_state_text.clone();
        let input_history_text = self.current().input_history_text.clone();
        let mut view = SnapshotView {
            number,
            snapshot_root: root,
            solved: false,
            kind: SnapshotKind::Game,
            in_memory: true,
            approved: false,
            approved_auto: true,
            game_state_text,
            input_history_text,
            candidate: after.clone(),
            after,
            regions: Vec::new(),
            golden_regions: Vec::new(),
            golden_regions_baseline: Vec::new(),
            next_golden_region_number: 1,
            undo_stack: Vec::new(),
            approval: ApprovalInfo::default(),
            document: String::new(),
        };
        view.document = build_document(&view);
        let id = view.number.clone();
        self.insert_new_snapshot(view);
        self.notify(
            format!("created in-memory game snapshot {id}; annotate then Ctrl+S to save"),
            MessageLevel::Info,
        );
        Action::Redraw
    }

    fn create_self_snapshot(&mut self) -> Action {
        let w = self.term_width.max(1) as usize;
        let h = self.term_height.max(1) as usize;
        let mut buffer = vec![vec![blank_glyph(); h]; w];
        for (&(x, y), &glyph) in &self.last {
            if (x as usize) < w && (y as usize) < h {
                buffer[x as usize][y as usize] = glyph;
            }
        }
        let base = self.snapshot_base_dir();
        let number = self.allocate_snapshot_number();
        let root = base.join(&number);
        let mut view = SnapshotView {
            number,
            snapshot_root: root,
            solved: false,
            kind: SnapshotKind::SelfSnapshot,
            in_memory: true,
            approved: false,
            approved_auto: true,
            game_state_text: None,
            input_history_text: None,
            candidate: buffer.clone(),
            after: buffer,
            regions: Vec::new(),
            golden_regions: Vec::new(),
            golden_regions_baseline: Vec::new(),
            next_golden_region_number: 1,
            undo_stack: Vec::new(),
            approval: ApprovalInfo::default(),
            document: String::new(),
        };
        view.document = build_document(&view);
        let id = view.number.clone();
        self.insert_new_snapshot(view);
        self.notify(
            format!("captured reviewer self-snapshot {id}; annotate then Ctrl+S to save"),
            MessageLevel::Info,
        );
        Action::Redraw
    }

    fn toggle_approved(&mut self) -> Action {
        let new = !self.current_approved();
        let view = self.current_mut();
        view.approved = new;
        view.approved_auto = false;
        self.refresh_current_document();
        self.notify(
            format!(
                "approved flag set to {}; Ctrl+S {}",
                new,
                if new { "saves/moves to snapshots/solved/" } else { "saves under snapshots/" }
            ),
            MessageLevel::Info,
        );
        Action::Redraw
    }

    fn save_current_snapshot(&mut self) -> Result<NoteOutcome, String> {
        let idx = self.index;
        let approved = self.current_approved();
        let number = self.current().number.clone();
        let kind = self.current().kind;
        let in_memory = self.current().in_memory;
        let note_text = self.editor.text();
        let trimmed = note_text.trim_end();
        let regions = self.current().golden_regions.clone();
        let base = self.snapshot_base_dir();
        let reviewer = std::env::var("USER")
            .or_else(|_| std::env::var("USERNAME"))
            .unwrap_or_else(|_| "human".to_string());
        let _lock = SnapshotLock::acquire(&base)?;

        if in_memory {
            let target = if approved {
                base.join("solved").join(&number)
            } else {
                base.join(&number)
            };
            if target.exists() {
                return Err(format!("snapshot destination already exists: {}", target.display()));
            }
            let temp = base.join(format!(
                ".tmp-{number}-{}-{}",
                std::process::id(),
                std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .map(|d| d.as_nanos())
                    .unwrap_or(0)
            ));
            let write_result = (|| -> Result<(), String> {
                std::fs::create_dir_all(temp.join("snapshot"))
                    .map_err(|e| format!("could not create staging dir: {e}"))?;
                let screen_text = serialize_screen_buffer(&self.current().after);
                atomic_write(&temp.join("snapshot/screen.txt"), &screen_text)?;
                if kind == SnapshotKind::Game {
                    let game_state = self
                        .current()
                        .game_state_text
                        .clone()
                        .ok_or_else(|| "game snapshot missing game_state.json data".to_string())?;
                    atomic_write(&temp.join("snapshot/game_state.json"), &game_state)?;
                    if let Some(history) = self.current().input_history_text.clone() {
                        atomic_write(&temp.join("snapshot/input_history.json"), &history)?;
                    }
                }
                write_review_json(&temp, kind, approved, &regions)?;
                atomic_write(
                    &temp.join("notes.md"),
                    if trimmed.trim().is_empty() { "" } else { trimmed },
                )?;
                if let Some(parent) = target.parent() {
                    std::fs::create_dir_all(parent)
                        .map_err(|e| format!("could not create {}: {e}", parent.display()))?;
                }
                std::fs::rename(&temp, &target)
                    .map_err(|e| format!("could not commit snapshot dir: {e}"))?;
                Ok(())
            })();
            if let Err(error) = write_result {
                let _ = std::fs::remove_dir_all(&temp);
                return Err(error);
            }
            {
                let view = &mut self.views[idx];
                view.snapshot_root = target.clone();
                view.in_memory = false;
                view.solved = approved;
                view.approved = approved;
                view.approved_auto = false;
                view.golden_regions_baseline = regions.clone();
            }
            if approved {
                if kind == SnapshotKind::Game {
                    debug::approve_current_snapshot_with_regions(
                        &target.join("snapshot"),
                        &reviewer,
                        "",
                        &regions,
                    )?;
                    self.refresh_after_approval()?;
                } else {
                    self.views[idx].approval = ApprovalInfo::default();
                    let view = &self.views[idx];
                    let doc = build_document(view);
                    self.views[idx].document = doc;
                }
            } else {
                self.views[idx].approval = ApprovalInfo::default();
                let view = &self.views[idx];
                let doc = build_document(view);
                self.views[idx].document = doc;
            }
            self.editor = TextBuffer::new();
            self.note_baseline.clear();
            if let Some(s) = self.sessions.get_mut(idx) {
                s.note = TextBuffer::new();
                s.note_baseline.clear();
            }
            self.refresh_current_document();
            let chars = trimmed.chars().count();
            return Ok(if trimmed.trim().is_empty() {
                NoteOutcome::Skipped { number }
            } else {
                NoteOutcome::Appended {
                    number,
                    path: target.join("notes.md"),
                    chars,
                }
            });
        }

        // Existing on-disk snapshot.
        let old_root = self.current().snapshot_root.clone();
        let outcome = if trimmed.trim().is_empty() {
            NoteOutcome::Skipped {
                number: number.clone(),
            }
        } else {
            save_note(&old_root, &number, trimmed)?
        };
        write_review_json(&old_root, kind, approved, &regions)?;
        let was_solved = self.current().solved;
        if approved != was_solved {
            let target = if approved {
                base.join("solved").join(&number)
            } else {
                base.join(&number)
            };
            if target.exists() {
                return Err(format!("snapshot destination already exists: {}", target.display()));
            }
            if let Some(parent) = target.parent() {
                std::fs::create_dir_all(parent)
                    .map_err(|e| format!("could not create {}: {e}", parent.display()))?;
            }
            std::fs::rename(&old_root, &target)
                .map_err(|e| format!("could not move snapshot: {e}"))?;
            {
                let view = &mut self.views[idx];
                view.snapshot_root = target.clone();
                view.solved = approved;
            }
        }
        let final_root = self.views[idx].snapshot_root.clone();
        let _ = final_root;
        let regions_changed = regions != self.views[idx].golden_regions_baseline;
        if approved && kind == SnapshotKind::Game && (!was_solved || regions_changed) {
            debug::approve_current_snapshot_with_regions(
                &self.views[idx].snapshot_root.join("snapshot"),
                &reviewer,
                "",
                &regions,
            )?;
            self.refresh_after_approval()?;
        } else {
            let view = &mut self.views[idx];
            view.approved = approved;
            view.approved_auto = false;
            view.golden_regions_baseline = regions.clone();
            if approved != was_solved {
                view.approval = ApprovalInfo::default();
            }
            let doc = build_document(view);
            view.document = doc;
        }
        if matches!(outcome, NoteOutcome::Appended { .. }) {
            self.editor = TextBuffer::new();
            self.note_baseline.clear();
            if let Some(s) = self.sessions.get_mut(idx) {
                s.note = TextBuffer::new();
                s.note_baseline.clear();
            }
        }
        self.refresh_current_document();
        Ok(outcome)
    }

    fn current_approval_note(&self) -> String {
        let snapshot_dir = self.current().snapshot_root.join("snapshot");
        debug::latest_approval(&snapshot_dir)
            .and_then(|entry| {
                entry
                    .get("note")
                    .and_then(|value| value.as_str())
                    .map(str::to_owned)
            })
            .unwrap_or_default()
    }

    /// Clear the note editor after a successful save, leaving the user on the
    /// current item.
    #[cfg(test)]
    fn mark_note_saved(&mut self) {
        self.editor = TextBuffer::new();
        self.note_baseline.clear();
        if let Some(session) = self.sessions.get_mut(self.index) {
            session.note = TextBuffer::new();
            session.note_baseline.clear();
        }
    }

    /// Rebuild the document pane after a note is appended and scroll it to the
    /// bottom so the newly saved note is visible immediately.
    #[cfg(test)]
    fn refresh_document_after_save(&mut self) {
        let document = build_document(self.current());
        self.current_mut().document = document;
        let editor_rect = self.editor_rect();
        if let Some(rect) = self.document_rect(editor_rect.y) {
            let inner = rect.inner();
            let lines = wrap_text(&self.current().document, inner.width as usize);
            let max_scroll = lines.len().saturating_sub(inner.height as usize);
            self.document_scroll = max_scroll;
        } else {
            self.document_scroll = 0;
        }
        if let Some(session) = self.sessions.get_mut(self.index) {
            session.document_scroll = self.document_scroll;
        }
    }

    fn reset_transient_state(&mut self) {
        self.message = None;
        self.message_level = MessageLevel::Info;
        self.drag_anchor = None;
        self.drag_current = None;
        self.drag_good = false;
        self.region_drag = None;
        self.after_pane = None;
        self.armed_action = None;
        self.quit_prompt = false;
        self.approve_prompt = None;
        self.region_edit = None;
        self.queue_overlay = None;
        self.last.clear();
        self.dirty = true;
    }

    /// Move to the next issue; `false` when the queue is exhausted.
    fn advance(&mut self) -> bool {
        self.store_session();
        if self.index < self.reviewed.len() {
            self.reviewed[self.index] = true;
        }
        self.index += 1;
        if self.index >= self.views.len() {
            self.index = self.views.len() - 1;
            self.save_state();
            return false;
        }
        self.load_session();
        self.reset_transient_state();
        self.save_state();
        true
    }

    /// Move to the previous issue; `false` when already at the start.
    fn retreat(&mut self) -> bool {
        if self.index == 0 {
            return false;
        }
        self.store_session();
        self.index -= 1;
        self.load_session();
        self.reset_transient_state();
        self.save_state();
        true
    }

    fn refresh_after_approval(&mut self) -> Result<(), String> {
        let snapshot_root = self.current().snapshot_root.clone();
        let snapshot_dir = snapshot_root.join("snapshot");
        let saved_text = std::fs::read_to_string(snapshot_dir.join("screen.txt"))
            .map_err(|error| format!("could not read approved screen.txt: {error}"))?;
        let rows = debug::parse_screen_text(&saved_text)?;
        let candidate = cells_to_buffer(&rows);
        let dims = (candidate.len(), candidate.first().map_or(0, Vec::len));
        let info = load_approval_info(&snapshot_dir, &saved_text, Some(dims))?;
        let view = &mut self.views[self.index];
        view.after = candidate.clone();
        view.candidate = candidate;
        view.approval = info;
        view.golden_regions = view.approval.regions.clone();
        view.golden_regions_baseline = view.approval.regions.clone();
        view.next_golden_region_number = debug::max_region_number(&snapshot_dir)
            .max(
                view.golden_regions
                    .iter()
                    .map(|region| region.number)
                    .max()
                    .unwrap_or(0),
            )
            .saturating_add(1);
        view.document = build_document(view);
        let max_scroll = self.document_max_scroll();
        self.document_scroll = self.document_scroll.min(max_scroll);
        self.alternate_reference = false;
        self.selected_golden_region = None;
        if let Some(session) = self.sessions.get_mut(self.index) {
            session.alternate_reference = false;
            session.selected_region = None;
            session.document_scroll = self.document_scroll;
        }
        Ok(())
    }

    fn approve_current(&mut self, approval_note: &str) -> bool {
        if !self.current().solved {
            self.notify(
                "approval is only available for solved goldens",
                MessageLevel::Warning,
            );
            return false;
        }
        let snapshot_root = self.current().snapshot_root.clone();
        let snapshot_dir = snapshot_root.join("snapshot");
        let regions = self.current().golden_regions.clone();
        let reviewer = std::env::var("USER")
            .or_else(|_| std::env::var("USERNAME"))
            .unwrap_or_else(|_| "human".to_string());
        match debug::approve_current_snapshot_with_regions(
            &snapshot_dir,
            &reviewer,
            approval_note,
            &regions,
        ) {
            Ok(_) => match self.refresh_after_approval() {
                Ok(()) => {
                    let state = self.current().approval.state.short_label();
                    let detail = self.current().approval.detail.clone();
                    self.notify(
                        format!("approved current render as golden; approval: {state} ({detail})"),
                        MessageLevel::Success,
                    );
                    true
                }
                Err(error) => {
                    self.notify(
                        format!("approved but refresh failed: {error}"),
                        MessageLevel::Error,
                    );
                    false
                }
            },
            Err(error) => {
                self.notify(format!("approval failed: {error}"), MessageLevel::Error);
                false
            }
        }
    }

    fn diff_breakdown_against(&self, reference: &[Vec<Glyph>], current: &[Vec<Glyph>]) -> debug::DiffBreakdown {
        diff_breakdown_for(&self.current().golden_regions, reference, current)
    }

    fn pane_screen_square(&self, term_x: u16, term_y: u16) -> Option<(i32, i32)> {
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

    fn golden_region_at(&self, sx: i32, sy: i32) -> Option<usize> {
        effective_golden_region_index(&self.current().golden_regions, sx, sy)
    }

    fn region_at_click(&self, sx: i32, sy: i32) -> Option<usize> {
        if let Some(index) = effective_golden_region_index(&self.current().golden_regions, sx, sy) {
            return Some(index);
        }
        self.current()
            .golden_regions
            .iter()
            .enumerate()
            .rev()
            .find(|(_, region)| {
                region.status == "good"
                    && sx >= region.bounds[0]
                    && sx <= region.bounds[2]
                    && sy >= region.bounds[1]
                    && sy <= region.bounds[3]
            })
            .map(|(index, _)| index)
    }

    fn update_region_drag(&mut self, sx: i32, sy: i32) {
        let Some(drag) = self.region_drag else { return; };
        match drag {
            RegionDrag::Move { index, grab, original } => {
                let dx = sx - grab.0;
                let dy = sy - grab.1;
                if let Some(region) = self.current_mut().golden_regions.get_mut(index) {
                    region.bounds = [original[0] + dx, original[1] + dy, original[2] + dx, original[3] + dy];
                }
            }
            RegionDrag::Resize { index, min_x, max_x, min_y, max_y, original } => {
                let mut bounds = original;
                if min_x { bounds[0] = sx.min(original[2]); }
                if max_x { bounds[2] = sx.max(original[0]); }
                if min_y { bounds[1] = sy.min(original[3]); }
                if max_y { bounds[3] = sy.max(original[1]); }
                if let Some(region) = self.current_mut().golden_regions.get_mut(index) {
                    region.bounds = bounds;
                }
            }
        }
        self.dirty = true;
    }

    fn push_region_undo(&mut self) {
        let snapshot = self.current().golden_regions.clone();
        let stack = &mut self.current_mut().undo_stack;
        stack.push(snapshot);
        if stack.len() > 32 {
            stack.remove(0);
        }
    }

    fn undo_region_edit(&mut self) -> Action {
        let Some(previous) = self.current_mut().undo_stack.pop() else {
            self.notify("nothing to undo", MessageLevel::Info);
            return Action::Redraw;
        };
        self.current_mut().golden_regions = previous;
        self.selected_golden_region = None;
        self.refresh_current_document();
        self.notify("undid region edit", MessageLevel::Info);
        Action::Redraw
    }

    fn handle_golden_mouse(&mut self, me: termion::event::MouseEvent) -> Action {
        use termion::event::{MouseButton, MouseEvent};
        match me {
            MouseEvent::Press(MouseButton::Left, x, y) => {
                let Some((sx, sy)) = self.pane_screen_square(x, y) else {
                    return Action::None;
                };
                if let Some(index) = self.region_at_click(sx, sy) {
                    self.selected_golden_region = Some(index);
                    self.drag_anchor = None;
                    self.drag_good = false;
                    self.region_drag = None;
                    let region = &self.current().golden_regions[index];
                    let bounds = region.bounds;
                    let is_good = region.status == "good";
                    let width = bounds[2] - bounds[0] + 1;
                    let height = bounds[3] - bounds[1] + 1;
                    let (min_x, max_x, min_y, max_y) = if width == 1 && height == 1 {
                        (false, true, false, true)
                    } else {
                        (
                            sx == bounds[0] && width >= 2,
                            sx == bounds[2] && width >= 2,
                            sy == bounds[1] && height >= 2,
                            sy == bounds[3] && height >= 2,
                        )
                    };
                    self.push_region_undo();
                    if min_x || max_x || min_y || max_y {
                        self.region_drag = Some(RegionDrag::Resize {
                            index, min_x, max_x, min_y, max_y, original: bounds,
                        });
                        self.notify(
                            format!("resizing {} [{},{},{},{}]", if is_good { "good overlay" } else { "bad region" }, bounds[0], bounds[1], bounds[2], bounds[3]),
                            MessageLevel::Info,
                        );
                    } else {
                        self.region_drag = Some(RegionDrag::Move {
                            index, grab: (sx, sy), original: bounds,
                        });
                        self.notify(
                            format!("moving {} [{},{},{},{}]", if is_good { "good overlay" } else { "bad region" }, bounds[0], bounds[1], bounds[2], bounds[3]),
                            MessageLevel::Info,
                        );
                    }
                } else {
                    self.drag_anchor = Some((sx, sy));
                    self.drag_current = Some((sx, sy));
                    self.drag_good = false;
                    self.region_drag = None;
                    self.selected_golden_region = None;
                }
                Action::Redraw
            }
            MouseEvent::Press(MouseButton::Right, x, y) => {
                let Some((sx, sy)) = self.pane_screen_square(x, y) else {
                    return Action::None;
                };
                self.drag_anchor = Some((sx, sy));
                self.drag_current = Some((sx, sy));
                self.drag_good = true;
                self.selected_golden_region = None;
                Action::Redraw
            }
            MouseEvent::Press(MouseButton::Middle, x, y) => {
                if let Some((sx, sy)) = self.pane_screen_square(x, y) {
                    let target = self.golden_region_at(sx, sy).or_else(|| {
                        self.current().golden_regions.iter().rposition(|r| {
                            r.status == "good"
                                && sx >= r.bounds[0] && sx <= r.bounds[2]
                                && sy >= r.bounds[1] && sy <= r.bounds[3]
                        })
                    });
                    if let Some(index) = target {
                        let was_good = self.current().golden_regions[index].status == "good";
                        let number = self.current().golden_regions[index].number;
                        self.push_region_undo();
                        self.current_mut().golden_regions.remove(index);
                        normalize_regions(&mut self.current_mut().golden_regions);
                        self.selected_golden_region = None;
                        self.refresh_current_document();
                        self.notify(
                            if was_good { "removed good overlay cutout".to_string() } else { format!("removed bad region #{number}") },
                            MessageLevel::Info,
                        );
                        return Action::Redraw;
                    }
                }
                Action::None
            }
            MouseEvent::Hold(x, y) => {
                if self.region_drag.is_some() {
                    if let Some((sx, sy)) = self.pane_screen_square(x, y) {
                        self.update_region_drag(sx, sy);
                        return Action::Redraw;
                    }
                }
                if self.drag_anchor.is_some() {
                    if let Some((sx, sy)) = self.pane_screen_square(x, y) {
                        self.drag_current = Some((sx, sy));
                        return Action::Redraw;
                    }
                }
                Action::None
            }
            MouseEvent::Release(x, y) => {
                if self.region_drag.take().is_some() {
                    if let Some((sx, sy)) = self.pane_screen_square(x, y) {
                        self.update_region_drag(sx, sy);
                    }
                    if let Some(index) = self.selected_golden_region {
                        if let Some(region) = self.current().golden_regions.get(index) {
                            let kind = if region.status == "good" { "good overlay" } else { "bad region" };
                            let bounds = region.bounds;
                            self.notify(
                                format!("updated {kind} [{},{},{},{}]", bounds[0], bounds[1], bounds[2], bounds[3]),
                                MessageLevel::Info,
                            );
                        }
                    }
                    normalize_regions(&mut self.current_mut().golden_regions);
                    if let Some(index) = self.selected_golden_region {
                        if index >= self.current().golden_regions.len() {
                            self.selected_golden_region = None;
                        }
                    }
                    self.refresh_current_document();
                    return Action::Redraw;
                }
                let Some(anchor) = self.drag_anchor.take() else {
                    return Action::None;
                };
                let current = self
                    .pane_screen_square(x, y)
                    .or(self.drag_current)
                    .unwrap_or(anchor);
                self.drag_current = None;
                let drag_good = std::mem::take(&mut self.drag_good);
                let bounds = [
                    anchor.0.min(current.0),
                    anchor.1.min(current.1),
                    anchor.0.max(current.0),
                    anchor.1.max(current.1),
                ];
                if drag_good {
                    // Only useful where it masks existing bad area.
                    let touches_bad = self.current().golden_regions.iter().any(|region| {
                        region.status == "bad" && rects_intersect(region.bounds, bounds)
                    });
                    if !touches_bad {
                        self.notify("good overlay only masks existing bad regions", MessageLevel::Info);
                        return Action::Redraw;
                    }
                    self.push_region_undo();
                    let view = &mut self.views[self.index];
                    view.golden_regions.push(debug::GoldenRegion {
                        number: 0,
                        bounds,
                        status: "good".to_string(),
                        note: None,
                        linked_snapshot: None,
                        reason: None,
                    });
                    normalize_regions(&mut view.golden_regions);
                    self.selected_golden_region = None;
                    self.refresh_current_document();
                    self.notify(
                        format!("masked bad area with good overlay {bounds:?}"),
                        MessageLevel::Info,
                    );
                } else {
                    self.push_region_undo();
                    let view = &mut self.views[self.index];
                    let number = view.next_golden_region_number;
                    view.next_golden_region_number = number.saturating_add(1);
                    view.golden_regions.push(debug::GoldenRegion {
                        number,
                        bounds,
                        status: "bad".to_string(),
                        note: None,
                        linked_snapshot: None,
                        reason: None,
                    });
                    normalize_regions(&mut view.golden_regions);
                    let selected = view
                        .golden_regions
                        .iter()
                        .position(|region| region.status == "bad" && region.number == number);
                    self.selected_golden_region = selected;
                    self.refresh_current_document();
                    if selected.is_some() {
                        self.notify(
                            format!(
                                "new bad region #{number}, bounds {bounds:?}; e=edit x/delete/middle-click=remove; right-drag=good mask"
                            ),
                            MessageLevel::Info,
                        );
                    } else {
                        self.notify("region fully masked by existing good overlays", MessageLevel::Info);
                    }
                }
                Action::Redraw
            }
            _ => Action::None,
        }
    }

    fn notify(&mut self, text: impl Into<String>, level: MessageLevel) {
        self.message = Some(text.into());
        self.message_level = level;
    }

    fn cycle_region_selection(&mut self, delta: i32) {
        let bad_indices: Vec<usize> = (0..self.current().golden_regions.len()).collect();
        let count = bad_indices.len();
        if count == 0 {
            self.notify("no bad regions to select", MessageLevel::Info);
            return;
        }
        let current_pos = self
            .selected_golden_region
            .and_then(|selected| bad_indices.iter().position(|&i| i == selected));
        let next_pos = match current_pos {
            Some(pos) => ((pos as i32 + delta).rem_euclid(count as i32)) as usize,
            None if delta >= 0 => 0,
            None => count - 1,
        };
        let next = bad_indices[next_pos];
        self.selected_golden_region = Some(next);
        let region = &self.current().golden_regions[next];
        self.notify(
            format!(
                "{} #{}/{} [{},{},{},{}]",
                if region.status == "good" { "good overlay" } else { "bad region" },
                region.number,
                count,
                region.bounds[0],
                region.bounds[1],
                region.bounds[2],
                region.bounds[3]
            ),
            MessageLevel::Info,
        );
    }

    fn queue_filtered_indices(&self, filter: QueueFilter) -> Vec<usize> {
        self.views
            .iter()
            .enumerate()
            .filter(|(index, view)| match filter {
                QueueFilter::All => true,
                QueueFilter::ReviewNeeded => {
                    !matches!(view.approval.state, ApprovalState::Approved { .. })
                }
                QueueFilter::Dirty => {
                    view.regions_dirty()
                        || self
                            .sessions
                            .get(*index)
                            .is_some_and(|session| session.note.text() != session.note_baseline)
                        || (*index == self.index && self.note_dirty())
                }
                QueueFilter::Approved => {
                    matches!(view.approval.state, ApprovalState::Approved { .. })
                }
            })
            .map(|(index, _)| index)
            .collect()
    }

    fn jump_to(&mut self, index: usize) {
        if index >= self.views.len() {
            return;
        }
        if index != self.index {
            self.store_session();
            self.index = index;
            self.load_session();
        }
        self.drag_anchor = None;
        self.drag_current = None;
        self.drag_good = false;
        self.region_drag = None;
        self.after_pane = None;
        self.message = None;
        self.message_level = MessageLevel::Info;
        self.armed_action = None;
        self.quit_prompt = false;
        self.approve_prompt = None;
        self.region_edit = None;
        self.queue_overlay = None;
        self.last.clear();
        self.dirty = true;
        self.save_state();
    }

    fn handle_approve_prompt_event(&mut self, event: Event) -> Action {
        let Some(mut prompt) = self.approve_prompt.take() else {
            return Action::None;
        };
        if prompt.editing_note {
            match event {
                Event::Key(Key::Esc) | Event::Key(Key::Ctrl('s')) => {
                    prompt.editing_note = false;
                    self.approve_prompt = Some(prompt);
                    return Action::Redraw;
                }
                Event::Key(Key::Ctrl('p')) | Event::Key(Key::Ctrl('c')) => {
                    self.notify("approval cancelled", MessageLevel::Info);
                    return Action::Redraw;
                }
                Event::Key(Key::Ctrl('g')) => {
                    prompt.editing_note = false;
                }
                other => {
                    let modal_width = 76u16
                        .min(self.term_width.saturating_sub(2))
                        .max(20)
                        .min(self.term_width);
                    let width = modal_width.saturating_sub(2).max(1) as usize;
                    review_ui::edit_buffer_with_width(
                        &mut prompt.approval_note,
                        &other,
                        Some(width),
                    );
                    self.approve_prompt = Some(prompt);
                    return Action::Redraw;
                }
            }
        }
        match event {
            Event::Key(Key::Ctrl('g')) => {
                let note_text = prompt.approval_note.text();
                let had_note = self.note_dirty();
                if self.approve_current(&note_text) {
                    if self.index + 1 < self.views.len() {
                        if had_note {
                            self.discard_current_edits();
                        }
                        self.advance();
                        self.notify(
                            "approved previous fixture as golden",
                            MessageLevel::Success,
                        );
                    } else {
                        self.notify(
                            "approved current fixture as golden (last in queue)",
                            MessageLevel::Success,
                        );
                    }
                } else {
                    prompt.editing_note = false;
                    self.approve_prompt = Some(prompt);
                }
                Action::Redraw
            }
            Event::Key(Key::Char('s')) => {
                let note_text = prompt.approval_note.text();
                if self.approve_current(&note_text) {
                    // Stayed on the current fixture; keep the modal closed.
                } else {
                    prompt.editing_note = false;
                    self.approve_prompt = Some(prompt);
                }
                Action::Redraw
            }
            Event::Key(Key::Char('n')) => {
                prompt.editing_note = true;
                self.approve_prompt = Some(prompt);
                Action::Redraw
            }
            Event::Key(Key::Esc) | Event::Key(Key::Ctrl('p')) | Event::Key(Key::Ctrl('c')) => {
                self.notify("approval cancelled", MessageLevel::Info);
                Action::Redraw
            }
            _ => {
                self.approve_prompt = Some(prompt);
                Action::Redraw
            }
        }
    }

    fn handle_region_edit_event(&mut self, event: Event) -> Action {
        let Some(mut modal) = self.region_edit.take() else {
            return Action::None;
        };
        match event {
            Event::Key(Key::Esc) | Event::Key(Key::Ctrl('p')) | Event::Key(Key::Ctrl('c')) => {
                self.notify("region edit cancelled", MessageLevel::Info);
                Action::Redraw
            }
            Event::Key(Key::Char('\t')) => {
                modal.editing_link = !modal.editing_link;
                self.region_edit = Some(modal);
                Action::Redraw
            }
            Event::Key(Key::Ctrl('s')) => {
                let note = modal.note.text().trim().to_string();
                let link = modal.link.text().trim().replace(['\n', '\r'], " ");
                if let Some(region) = self.current_mut().golden_regions.get_mut(modal.index) {
                    region.note = if note.is_empty() { None } else { Some(note) };
                    region.linked_snapshot = if link.is_empty() { None } else { Some(link) };
                    let number = region.number;
                    let status = region.status.clone();
                    self.refresh_current_document();
                    self.notify(
                        format!("region #{number} updated ({status})"),
                        MessageLevel::Success,
                    );
                }
                Action::Redraw
            }
            other => {
                if modal.editing_link {
                    review_ui::edit_buffer(&mut modal.link, &other);
                } else {
                    review_ui::edit_buffer(&mut modal.note, &other);
                }
                self.region_edit = Some(modal);
                Action::Redraw
            }
        }
    }

    fn handle_queue_event(&mut self, event: Event) -> Action {
        let Some(mut modal) = self.queue_overlay.take() else {
            return Action::None;
        };
        if modal.searching {
            match event {
                Event::Key(Key::Esc) => {
                    modal.searching = false;
                    modal.jump = TextBuffer::new();
                    self.queue_overlay = Some(modal);
                    return Action::Redraw;
                }
                Event::Key(Key::Ctrl('p')) | Event::Key(Key::Ctrl('c')) => {
                    self.queue_overlay = None;
                    return Action::Redraw;
                }
                Event::Key(Key::Char('\n')) | Event::Key(Key::Char('\r')) => {
                    let query = modal.jump.text().trim().to_string();
                    let target = if query.chars().all(|c| c.is_ascii_digit()) && !query.is_empty() {
                        Some(format!("{:04}", query.parse::<u32>().unwrap_or(0)))
                    } else {
                        None
                    };
                    if let Some(target) = target {
                        if let Some(index) = self
                            .views
                            .iter()
                            .position(|view| view.number == target)
                        {
                            self.jump_to(index);
                            return Action::Redraw;
                        }
                    }
                    modal.searching = false;
                    modal.jump = TextBuffer::new();
                    self.queue_overlay = Some(modal);
                    self.notify("no matching issue number", MessageLevel::Warning);
                    return Action::Redraw;
                }
                other => {
                    review_ui::edit_buffer(&mut modal.jump, &other);
                    self.queue_overlay = Some(modal);
                    return Action::Redraw;
                }
            }
        }
        match event {
            Event::Key(Key::Esc) | Event::Key(Key::Ctrl('p')) | Event::Key(Key::Ctrl('c')) => {
                self.queue_overlay = None;
                Action::Redraw
            }
            Event::Key(Key::Char('f')) => {
                modal.filter = modal.filter.next();
                modal.selected = 0;
                self.queue_overlay = Some(modal);
                Action::Redraw
            }
            Event::Key(Key::Char('/')) => {
                modal.searching = true;
                modal.jump = TextBuffer::new();
                self.queue_overlay = Some(modal);
                Action::Redraw
            }
            Event::Key(Key::Down) | Event::Key(Key::Char('j')) => {
                let count = self.queue_filtered_indices(modal.filter).len();
                if count > 0 {
                    modal.selected = (modal.selected + 1).min(count - 1);
                }
                self.queue_overlay = Some(modal);
                Action::Redraw
            }
            Event::Key(Key::Up) | Event::Key(Key::Char('k')) => {
                modal.selected = modal.selected.saturating_sub(1);
                self.queue_overlay = Some(modal);
                Action::Redraw
            }
            Event::Key(Key::Char('\n')) | Event::Key(Key::Char('\r')) => {
                let indices = self.queue_filtered_indices(modal.filter);
                if let Some(index) = indices.get(modal.selected).copied() {
                    self.jump_to(index);
                } else {
                    self.queue_overlay = Some(modal);
                }
                Action::Redraw
            }
            _ => {
                self.queue_overlay = Some(modal);
                Action::Redraw
            }
        }
    }

    fn editor_rect(&self) -> Rect {
        let max_height = self.term_height.saturating_sub(2);
        let height = (self.term_height / 3).clamp(4, 12).min(max_height);
        Rect {
            x: 0,
            y: self.term_height.saturating_sub(2 + height),
            width: self.term_width,
            height,
        }
    }

    /// The issue-document column on the right, or `None` when the terminal is
    /// too narrow (the pictures then get the full width).
    fn document_rect(&self, editor_top: u16) -> Option<Rect> {
        if self.term_width < 80 || self.current().document.is_empty() {
            return None;
        }
        let width = (self.term_width / 3).clamp(24, 60);
        let height = editor_top.saturating_sub(1);
        if height < 3 || self.term_width - width < 40 {
            return None;
        }
        Some(Rect {
            x: self.term_width - width,
            y: 1,
            width,
            height,
        })
    }

    fn resize(&mut self, term_width: u16, term_height: u16) {
        self.term_width = term_width;
        self.term_height = term_height;
        self.last.clear();
        self.dirty = true;
    }

    fn document_max_scroll(&self) -> usize {
        let editor_rect = self.editor_rect();
        let Some(rect) = self.document_rect(editor_rect.y) else {
            return 0;
        };
        let inner = rect.inner();
        if inner.width == 0 || inner.height == 0 {
            return 0;
        }
        let lines = wrap_text(&self.current().document, inner.width as usize);
        lines.len().saturating_sub(inner.height as usize)
    }

    fn scroll_document(&mut self, pages: i32) {
        let page = (self.term_height as i32 / 2).max(1);
        let max_scroll = self.document_max_scroll() as i32;
        let next = (self.document_scroll as i32 + pages * page).clamp(0, max_scroll);
        self.document_scroll = next as usize;
    }

    fn handle_event(&mut self, event: Event) -> Action {
        let action = self.handle_event_inner(event);
        self.sync_auto_approved();
        action
    }

    fn handle_event_inner(&mut self, event: Event) -> Action {
        self.dirty = true;
        if self.quit_prompt {
            match event {
                Event::Key(Key::Char('s')) => match self.save_current_snapshot() {
                    Ok(_) => {
                        self.discard_all_edits();
                        self.quit_prompt = false;
                        return Action::Cancel;
                    }
                    Err(error) => {
                        self.notify(format!("save failed: {error}"), MessageLevel::Error);
                    }
                },
                Event::Key(Key::Char('d')) => {
                    self.discard_all_edits();
                    self.quit_prompt = false;
                    return Action::Cancel;
                }
                Event::Key(Key::Esc)
                | Event::Key(Key::Ctrl('p'))
                | Event::Key(Key::Ctrl('c')) => {
                    self.quit_prompt = false;
                    self.notify("quit cancelled", MessageLevel::Info);
                }
                _ => {}
            }
            return Action::Redraw;
        }
        let previous_armed = self.armed_action.take();
        if self.approve_prompt.is_none()
            && self.region_edit.is_none()
            && self.queue_overlay.is_none()
        {
            self.message = None;
            self.message_level = MessageLevel::Info;
        }
        if self.approve_prompt.is_some() {
            return self.handle_approve_prompt_event(event);
        }
        if self.region_edit.is_some() {
            return self.handle_region_edit_event(event);
        }
        if self.queue_overlay.is_some() {
            return self.handle_queue_event(event);
        }
        if let Event::Mouse(me) = &event {
            if let termion::event::MouseEvent::Press(termion::event::MouseButton::Left, x, y) = me {
                let editor = self.editor_rect();
                let pos_x = x.saturating_sub(1);
                let pos_y = y.saturating_sub(1);
                if editor.contains(pos_x, pos_y) {
                    self.focus = Focus::Editor;
                    let inner = editor.inner();
                    let click_col = pos_x.saturating_sub(inner.x as u16) as usize;
                    let click_row = pos_y.saturating_sub(inner.y as u16) as usize;
                    review_ui::editor_click_cursor(
                        &mut self.editor,
                        inner.width as usize,
                        inner.height as usize,
                        click_col,
                        click_row,
                    );
                    return Action::Redraw;
                }
            }
            let inside_image = match me {
                termion::event::MouseEvent::Press(_, x, y)
                | termion::event::MouseEvent::Hold(x, y)
                | termion::event::MouseEvent::Release(x, y) => {
                    self.pane_screen_square(*x, *y).is_some()
                }
            };
            if inside_image {
                self.focus = Focus::Image;
            }
            if self.focus == Focus::Image {
                return self.handle_golden_mouse(*me);
            } else if inside_image {
                return Action::Redraw;
            }
        }
        match event {
            Event::Key(Key::Ctrl('p'))
            | Event::Key(Key::Ctrl('c'))
            | Event::Key(Key::Esc) => {
                if self.has_unsaved_edits() || self.has_hidden_unsaved_edits() {
                    self.quit_prompt = true;
                    self.notify(
                        "unsaved in-memory edits: s=save current & quit, d=discard & quit, Esc=stay",
                        MessageLevel::Warning,
                    );
                    Action::Redraw
                } else {
                    Action::Cancel
                }
            }
            Event::Key(Key::Ctrl('d')) => {
                self.discard_current_edits();
                self.notify("cleared in-memory draft edits", MessageLevel::Info);
                Action::Redraw
            }
            Event::Key(Key::Ctrl('s')) => Action::SaveNote,
            Event::Key(Key::Ctrl('n')) => Action::Next,
            Event::Key(Key::Ctrl('b')) => {
                if self.index == 0 {
                    self.notify("already at first snapshot", MessageLevel::Info);
                    Action::Redraw
                } else {
                    Action::Previous
                }
            }
            Event::Key(Key::Ctrl('g')) => {
                if !self.current().solved {
                    self.notify(
                        "approval is only available for solved goldens",
                        MessageLevel::Warning,
                    );
                } else {
                    let existing_note = self.current_approval_note();
                    self.approve_prompt = Some(ApprovePrompt {
                        approval_note: TextBuffer::from_text(&existing_note),
                        editing_note: false,
                    });
                }
                Action::Redraw
            }
            Event::Key(Key::Ctrl('r')) => {
                let view = self.current();
                if view.alternate_reference().is_some() {
                    self.alternate_reference = !self.alternate_reference;
                    let name = self.current().active_reference(self.alternate_reference).label();
                    self.notify(format!("reference: {name}"), MessageLevel::Info);
                } else {
                    self.notify(
                        "no alternate reference differs from this reference",
                        MessageLevel::Warning,
                    );
                }
                Action::Redraw
            }
            Event::Key(Key::Ctrl('o')) => {
                let filter = QueueFilter::All;
                let indices = self.queue_filtered_indices(filter);
                let selected = indices
                    .iter()
                    .position(|&index| index == self.index)
                    .unwrap_or(0);
                self.queue_overlay = Some(QueueModal {
                    filter,
                    selected,
                    jump: TextBuffer::new(),
                    searching: false,
                });
                Action::Redraw
            }
            Event::Key(Key::Ctrl('k')) => self.create_game_snapshot(),
            Event::Key(Key::Ctrl('t')) => self.create_self_snapshot(),
            Event::Key(Key::Char('a')) if self.focus == Focus::Image => self.toggle_approved(),
            Event::Key(Key::Char('m')) if self.focus == Focus::Image => {
                self.overlay_on = !self.overlay_on;
                self.notify(
                    format!("overlay {}", if self.overlay_on { "on" } else { "off" }),
                    MessageLevel::Info,
                );
                Action::Redraw
            }
            Event::Key(Key::Char('\t')) => {
                self.focus = if self.focus == Focus::Editor {
                    Focus::Image
                } else {
                    Focus::Editor
                };
                self.notify(
                    match self.focus {
                        Focus::Editor => "focus: human note editor",
                        Focus::Image => "focus: image/regions",
                    },
                    MessageLevel::Info,
                );
                Action::Redraw
            }
            Event::Key(Key::Char('x'))
            | Event::Key(Key::Backspace)
            | Event::Key(Key::Delete)
                if self.focus == Focus::Image =>
            {
                if let Some(index) = self.selected_golden_region.take() {
                    if index < self.current().golden_regions.len() {
                        let was_good = self.current().golden_regions[index].status == "good";
                        let number = self.current().golden_regions[index].number;
                        self.push_region_undo();
                        self.current_mut().golden_regions.remove(index);
                        normalize_regions(&mut self.current_mut().golden_regions);
                        self.refresh_current_document();
                        self.notify(
                            if was_good { "removed good overlay cutout".to_string() } else { format!("removed bad region #{number}") },
                            MessageLevel::Info,
                        );
                    }
                } else {
                    self.notify("no region selected", MessageLevel::Warning);
                }
                Action::Redraw
            }
            Event::Key(Key::Char('['))
                if self.focus == Focus::Image =>
            {
                self.cycle_region_selection(-1);
                Action::Redraw
            }
            Event::Key(Key::Char(']'))
                if self.focus == Focus::Image =>
            {
                self.cycle_region_selection(1);
                Action::Redraw
            }
            Event::Key(Key::Char('e'))
                if self.focus == Focus::Image =>
            {
                let Some(index) = self.selected_golden_region else {
                    self.notify(
                        "no region selected (click or use [ ] first)",
                        MessageLevel::Warning,
                    );
                    return Action::Redraw;
                };
                let Some(region) = self.current().golden_regions.get(index) else {
                    return Action::Redraw;
                };
                if region.status != "bad" {
                    self.notify("good overlays have no note; select a bad region", MessageLevel::Warning);
                    return Action::Redraw;
                }
                let note = TextBuffer::from_text(region.note.as_deref().unwrap_or(""));
                let link = TextBuffer::from_text(region.linked_snapshot.as_deref().unwrap_or(""));
                self.region_edit = Some(RegionEditModal {
                    index,
                    note,
                    link,
                    editing_link: false,
                });
                Action::Redraw
            }
            Event::Key(Key::Char('u')) if self.focus == Focus::Image => {
                self.undo_region_edit()
            }
            Event::Key(Key::PageUp) => {
                self.scroll_document(-1);
                Action::Redraw
            }
            Event::Key(Key::PageDown) => {
                self.scroll_document(1);
                Action::Redraw
            }
            other => {
                if self.focus == Focus::Image {
                    return Action::None;
                }
                let inner_width = self.editor_rect().inner().width as usize;
                if review_ui::edit_buffer_with_width(&mut self.editor, &other, Some(inner_width)) {
                    Action::Redraw
                } else {
                    Action::None
                }
            }
        }
    }

    fn controls_text(&self) -> &'static str {
        if self.current().solved {
            match self.focus {
                Focus::Image => {
                    " drag:bad R-drag:good x/u:del/undo a:ok Ctrl+K/T:new m:overlay Tab:note PgUp/Dn:doc Ctrl+S:save Ctrl+N/B Ctrl+G Ctrl+R Ctrl+O Ctrl+P"
                }
                Focus::Editor => {
                    " type:note Tab:image a:ok Ctrl+K/T:new PgUp/Dn:doc Ctrl+S:save Ctrl+N/B Ctrl+G Ctrl+R Ctrl+O Ctrl+P"
                }
            }
        } else {
            match self.focus {
                Focus::Image => {
                    " drag:bad R-drag:good x/u:del/undo a:ok Ctrl+K/T:new m:overlay Tab:note PgUp/Dn:doc Ctrl+S:save Ctrl+N/B Ctrl+R Ctrl+O Ctrl+P"
                }
                Focus::Editor => {
                    " type:note Tab:image a:ok Ctrl+K/T:new PgUp/Dn:doc Ctrl+S:save Ctrl+N/B Ctrl+R Ctrl+O Ctrl+P"
                }
            }
        }
    }

    fn draw(&mut self, out: &mut impl Write) -> Result<(), String> {
        if !self.dirty {
            return Ok(());
        }
        self.dirty = false;
        if self.term_width == 0 || self.term_height == 0 {
            return Ok(());
        }

        let mut cells: HashMap<(u16, u16), Glyph> = HashMap::new();
        for x in 0..self.term_width {
            for y in 0..self.term_height {
                cells.insert((x, y), blank_glyph());
            }
        }

        self.put_line(&mut cells, 0, &self.title(), TITLE_FG, TITLE_BG);

        let editor_rect = self.editor_rect();
        let document_rect = self.document_rect(editor_rect.y);
        let left_width = document_rect.map_or(self.term_width, |rect| rect.x);

        let drag_preview = match (self.drag_anchor, self.drag_current) {
            (Some(a), Some(b)) => Some([
                a.0.min(b.0),
                a.1.min(b.1),
                a.0.max(b.0),
                a.1.max(b.1),
            ]),
            _ => None,
        };
        let (panes, origins, current_pane_index, crop, pane_width, pane_height) = {
            let view = self.current();
            let reference = view.active_reference(self.alternate_reference);
            let reference_name = reference.label();
            let frame_width = reference.buffer.len();
            let frame_height = reference.buffer.first().map_or(0, Vec::len);
            let region_cols = left_width as usize;
            let rows = editor_rect.y.saturating_sub(2) as usize;
            let breakdown = self.diff_breakdown_against(reference.buffer, &view.after);
            let show_diff = breakdown.total() > 0;
            let candidate_pane = if view.solved
                && reference.kind == ReferenceKind::Approved
            {
                let approved = view
                    .approval
                    .archived
                    .as_ref()
                    .expect("approved reference has archived copy");
                let candidate_diff = diff_pane_count(approved, &view.candidate);
                let same_as_current = diff_pane_count(&view.after, &view.candidate) == 0;
                (candidate_diff > 0 && !same_as_current).then(|| (candidate_diff, &view.candidate))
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
            let crop = window_crop(
                frame_width,
                frame_height,
                pane_width,
                pane_height,
                focus_rect_for(&view.regions, &view.golden_regions),
            );
            let pane_width = crop.width();
            let pane_height = crop.height();
            let mut panes: Vec<(String, Vec<Vec<Glyph>>)> = Vec::new();
            let mut current_pane_index = 0usize;
            if !show_diff {
                panes.push((
                    format!("{reference_name} = current"),
                    build_overlay_pane(
                        &view.after,
                        &crop,
                        &view.regions,
                        &view.golden_regions,
                        self.overlay_on,
                        self.selected_golden_region,
                        view.next_golden_region_number,
                        self.drag_good,
                        drag_preview,
                    ),
                ));
                if let Some((delta, candidate)) = candidate_pane {
                    panes.push((
                        format!("candidate (Δ{delta} vs approved)"),
                        build_overlay_pane(
                            candidate,
                            &crop,
                            &view.regions,
                            &view.golden_regions,
                            self.overlay_on,
                            self.selected_golden_region,
                            view.next_golden_region_number,
                            self.drag_good,
                            drag_preview,
                        ),
                    ));
                }
            } else {
                panes.push((
                    reference_name.to_string(),
                    build_overlay_pane(
                        reference.buffer,
                        &crop,
                        &view.regions,
                        &view.golden_regions,
                        self.overlay_on,
                        self.selected_golden_region,
                        view.next_golden_region_number,
                        self.drag_good,
                        drag_preview,
                    ),
                ));
                if let Some((delta, candidate)) = candidate_pane {
                    panes.push((
                        format!("candidate (Δ{delta} vs approved)"),
                        build_overlay_pane(
                            candidate,
                            &crop,
                            &view.regions,
                            &view.golden_regions,
                            self.overlay_on,
                            self.selected_golden_region,
                            view.next_golden_region_number,
                            self.drag_good,
                            drag_preview,
                        ),
                    ));
                }
                current_pane_index = panes.len();
                panes.push((
                    "current".to_string(),
                    build_overlay_pane(
                        &view.after,
                        &crop,
                        &view.regions,
                        &view.golden_regions,
                        self.overlay_on,
                        self.selected_golden_region,
                        view.next_golden_region_number,
                        self.drag_good,
                        drag_preview,
                    ),
                ));
                panes.push((
                    format!(
                        "diff vs {reference_name} (gated {}, known-bad {}, ignored {})",
                        breakdown.gated, breakdown.known_bad, breakdown.ignored
                    ),
                    build_diff_pane(
                        reference.buffer,
                        &view.after,
                        &crop,
                        &view.golden_regions,
                    ),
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
            (panes, origins, current_pane_index, crop, pane_width, pane_height)
        };
        self.after_pane = Some(PaneGeometry {
            origin: origins[current_pane_index],
            crop,
            width: pane_width,
            height: pane_height,
        });

        // Separator borders between panes. Draw them before labels so stacked
        // pane labels (which sit on the separator row) remain visible.
        let sep_fg = DOC_BORDER;
        let sep_bg = RGB8::new(8, 8, 16);
        let side_by_side = origins.len() > 1 && origins[1].1 == origins[0].1;
        if origins.len() > 1 {
            if side_by_side {
                for i in 0..origins.len().saturating_sub(1) {
                    let x = origins[i].0 + pane_width as u16;
                    let y0 = 2;
                    let y1 = (origins[i].1 + pane_height as u16).min(editor_rect.y);
                    for y in y0..y1 {
                        cells.insert((x, y), Glyph::new('│', sep_fg, sep_bg));
                    }
                }
            } else {
                for i in 0..origins.len().saturating_sub(1) {
                    let y = origins[i].1 + pane_height as u16;
                    if y >= editor_rect.y {
                        continue;
                    }
                    for x in 0..left_width.min(self.term_width) {
                        cells.insert((x, y), Glyph::new('─', sep_fg, sep_bg));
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
            self.put_pane_label(&mut cells, label, *origin, label_width, left_width, editor_rect.y);
            self.put_pane(
                &mut cells,
                pane,
                *origin,
                pane_width,
                pane_height,
                left_width,
                editor_rect.y,
            );
        }

        if let Some(rect) = document_rect {
            self.draw_document(&mut cells, rect);
        }

        let editor_label = if self.focus == Focus::Editor {
            " snapshot note [editing] (Tab image, Ctrl+S append to notes.md) "
        } else {
            " snapshot note (Tab to edit) "
        };
        review_ui::draw_editor_pane_with_focus(
            &mut cells,
            editor_rect,
            &self.editor,
            editor_label,
            EDITOR_COLORS,
            self.focus == Focus::Editor,
        );
        let selected_detail = self.selected_golden_region.and_then(|index| {
            self.current().golden_regions.get(index).map(|region| {
                if region.status == "good" {
                    format!(
                        "good overlay [{}:{}:{}:{}] (drag move, border resize, mid/x delete)",
                        region.bounds[0], region.bounds[1], region.bounds[2], region.bounds[3]
                    )
                } else {
                    format!(
                        "bad region #{} [{}:{}:{}:{}]{} note={}",
                        region.number,
                        region.bounds[0],
                        region.bounds[1],
                        region.bounds[2],
                        region.bounds[3],
                        region
                            .linked_snapshot
                            .as_ref()
                            .map(|issue| format!(" issue={issue}"))
                            .unwrap_or_else(|| " issue=unlinked".to_string()),
                        region.note.as_deref().unwrap_or(""),
                    )
                }
            })
        });
        let warnings = snapshot_link_warnings(&self.current().snapshot_root, &self.current().golden_regions);
        let default_line = if !warnings.is_empty() {
            format!("warnings: {}", warnings.join("; "))
        } else if self.current().solved && self.overlay_on {
            "legend: B bad (known-bad allowed)  green: good overlay mask  cyan: drag".to_string()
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
        let notification_row = self.term_height.saturating_sub(2);
        self.put_line(
            &mut cells,
            notification_row,
            &format!(" {notification}"),
            if self.message.is_some() { note_fg } else { DOC_FG },
            if self.message.is_some() { note_bg } else { DOC_BG },
        );
        let controls = self.controls_text();
        self.put_line(
            &mut cells,
            self.term_height.saturating_sub(1),
            &format!(" {controls}"),
            HELP_FG,
            HELP_BG,
        );

        if self.quit_prompt {
            let lines = vec![
                "Unsaved in-memory edits will be lost on exit.".to_string(),
                "s: save current snapshot & quit   d: discard all & quit   Esc: stay".to_string(),
            ];
            self.draw_modal_box(&mut cells, "Quit with unsaved edits", &lines, 76);
        } else if let Some(prompt) = self.approve_prompt.clone() {
            self.draw_approve_modal(&mut cells, &prompt);
        } else if let Some(modal) = self.region_edit.clone() {
            self.draw_region_edit_modal(&mut cells, &modal);
        } else if let Some(modal) = self.queue_overlay.clone() {
            self.draw_queue_modal(&mut cells, &modal);
        }

        for (&cell, &glyph) in &cells {
            if self.last.get(&cell) != Some(&glyph) {
                let _ = write!(out, "{}{}", Goto(cell.0 + 1, cell.1 + 1), glyph);
            }
        }
        self.last = cells;
        out.flush().map_err(|error| error.to_string())
    }

    fn put_text_at(
        &self,
        cells: &mut HashMap<(u16, u16), Glyph>,
        x: u16,
        y: u16,
        text: &str,
        fg: RGB8,
        bg: RGB8,
        max_width: u16,
    ) {
        if y >= self.term_height {
            return;
        }
        for (offset, ch) in text.chars().enumerate() {
            let cx = x + offset as u16;
            if offset as u16 >= max_width || cx >= self.term_width {
                break;
            }
            cells.insert((cx, y), Glyph::new(ch, fg, bg));
        }
    }

    fn draw_modal_box(
        &self,
        cells: &mut HashMap<(u16, u16), Glyph>,
        title: &str,
        lines: &[String],
        desired_width: u16,
    ) {
        let width = desired_width
            .min(self.term_width.saturating_sub(2))
            .max(20)
            .min(self.term_width);
        let height = (lines.len() as u16 + 3)
            .min(self.term_height.saturating_sub(2))
            .max(4)
            .min(self.term_height);
        if width == 0 || height == 0 {
            return;
        }
        let x = self.term_width.saturating_sub(width) / 2;
        let y = self.term_height.saturating_sub(height) / 2;
        let fg = RGB8::new(230, 232, 242);
        let bg = RGB8::new(24, 26, 40);
        let border = RGB8::new(220, 190, 90);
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
        self.put_text_at(
            cells,
            x + 2,
            y,
            &format!(" {title} "),
            border,
            bg,
            width.saturating_sub(4),
        );
        for (index, line) in lines.iter().enumerate().take(height as usize - 2) {
            let row = y + 1 + index as u16;
            self.put_text_at(cells, x + 1, row, line, fg, bg, width.saturating_sub(2));
        }
    }

    fn draw_approve_modal(&self, cells: &mut HashMap<(u16, u16), Glyph>, prompt: &ApprovePrompt) {
        let view = self.current();
        let reference = view.active_reference(self.alternate_reference);
        let breakdown = self.diff_breakdown_against(reference.buffer, &view.after);
        let cutouts = view.golden_regions.iter().filter(|r| r.status == "good").count();
        let bad = view.golden_regions.iter().filter(|r| r.status == "bad").count();
        let unlinked = view
            .golden_regions
            .iter()
            .filter(|r| r.status == "bad" && r.linked_snapshot.as_deref().unwrap_or("").trim().is_empty())
            .count();
        let mut lines = vec![
            format!(
                "Reference: {} | changed: gated {}, known-bad {}",
                reference.label(),
                breakdown.gated,
                breakdown.known_bad
            ),
            format!(
                "Regions: {bad} bad ({unlinked} unlinked), {cutouts} good cutouts",
            ),
            format!(
                "Approval note: {}{}",
                prompt.approval_note.text().replace('\n', "↵"),
                if prompt.editing_note { "_" } else { "" }
            ),
        ];
        if self.note_dirty() {
            if self.index + 1 < self.views.len() {
                lines.push(
                    "Warning: unsaved snapshot note will be discarded by approve & next".to_string(),
                );
            } else {
                lines.push("Unsaved snapshot note is kept (last fixture; Ctrl+S to save)".to_string());
            }
        }
        if prompt.editing_note {
            lines.push(
                "Ctrl+G: approve & next   Esc/Ctrl+S: finish note   Ctrl+P/Ctrl+C: cancel"
                    .to_string(),
            );
        } else {
            lines.push(
                "Ctrl+G: approve & next   s: approve & stay   n: edit approval note   Esc: cancel"
                    .to_string(),
            );
        }
        self.draw_modal_box(cells, "Approve current render", &lines, 76);
    }

    fn draw_region_edit_modal(&self, cells: &mut HashMap<(u16, u16), Glyph>, modal: &RegionEditModal) {
        let Some(region) = self.current().golden_regions.get(modal.index) else {
            return;
        };
        let lines = vec![
            format!(
                "Region #{} [{}] bounds [{},{},{},{}] (reason: {})",
                region.number,
                region.status,
                region.bounds[0],
                region.bounds[1],
                region.bounds[2],
                region.bounds[3],
                region.reason.as_deref().unwrap_or("-")
            ),
            format!(
                "{}Region note: {}{}",
                if modal.editing_link { "  " } else { "> " },
                modal.note.text().replace('\n', "↵"),
                if !modal.editing_link { "_" } else { "" }
            ),
            format!(
                "{}Linked issue: {}{}",
                if modal.editing_link { "> " } else { "  " },
                modal.link.text(),
                if modal.editing_link { "_" } else { "" }
            ),
            "Tab: switch field   Ctrl+S: apply to draft (committed on approval)   Esc: cancel"
                .to_string(),
        ];
        self.draw_modal_box(cells, "Edit region metadata", &lines, 76);
    }

    fn queue_entry_line(&self, index: usize) -> String {
        let view = &self.views[index];
        let marker = if index == self.index { ">" } else { " " };
        let reviewed = if self.reviewed.get(index).copied().unwrap_or(false) {
            "*"
        } else {
            " "
        };
        let note_dirty = self
            .sessions
            .get(index)
            .is_some_and(|session| session.note.text() != session.note_baseline)
            || (index == self.index && self.note_dirty());
        let dirty = if view.regions_dirty() || note_dirty {
            " DIRTY"
        } else {
            ""
        };
        let reference = view.primary_reference();
        let breakdown =
            diff_breakdown_for(&view.golden_regions, reference.buffer, &view.after);
        format!(
            "{marker}{reviewed} {:>4} {} {} ref={} approval={} diff={} regions={}{}",
            index + 1,
            view.number,
            if view.solved { "SOLVED" } else { "OPEN  " },
            reference.label(),
            view.approval.state.short_label(),
            breakdown.total(),
            view.golden_regions.iter().filter(|r| r.status == "bad").count(),
            dirty
        )
    }

    fn draw_queue_modal(&self, cells: &mut HashMap<(u16, u16), Glyph>, modal: &QueueModal) {
        let indices = self.queue_filtered_indices(modal.filter);
        let visible_rows = self.term_height.saturating_sub(8).max(4) as usize;
        let selected = modal.selected.min(indices.len().saturating_sub(1));
        let start = if indices.len() <= visible_rows {
            0
        } else {
            selected.saturating_sub(visible_rows / 2).min(indices.len() - visible_rows)
        };
        let mut lines = vec![format!(
            "Filter: {} ({} fixtures)  f: cycle filter  /: jump  Enter: open  Esc: close",
            modal.filter.label(),
            indices.len()
        )];
        if modal.searching {
            lines.push(format!("Jump to issue: {}_", modal.jump.text()));
        }
        for (row_offset, &index) in indices.iter().skip(start).take(visible_rows).enumerate() {
            let line = self.queue_entry_line(index);
            let prefix = if start + row_offset == selected { ">" } else { " " };
            lines.push(format!("{prefix} {line}"));
        }
        self.draw_modal_box(cells, "Review queue", &lines, 86);
    }

    fn draw_document(&self, cells: &mut HashMap<(u16, u16), Glyph>, rect: Rect) {
        if rect.width < 4 || rect.height < 3 {
            return;
        }
        let inner = rect.inner();
        // Border.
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
                let fg = if character == ' ' { DOC_FG } else { DOC_BORDER };
                cells.insert((cx, cy), Glyph::new(character, fg, DOC_BG));
            }
        }
        for (i, character) in " notes.md ".chars().enumerate() {
            let cx = rect.x + 1 + i as u16;
            if cx >= rect.x + rect.width - 1 {
                break;
            }
            cells.insert((cx, rect.y), Glyph::new(character, DOC_BORDER, DOC_BG));
        }

        let lines = wrap_text(&self.current().document, inner.width as usize);
        let max_scroll = lines.len().saturating_sub(inner.height as usize);
        let scroll = self.document_scroll.min(max_scroll);
        for (row, line) in lines.iter().skip(scroll).take(inner.height as usize).enumerate() {
            let cy = inner.y + row as u16;
            for (col, character) in line.chars().enumerate().take(inner.width as usize) {
                cells.insert((inner.x + col as u16, cy), Glyph::new(character, DOC_FG, DOC_BG));
            }
        }
    }

    fn title(&self) -> String {
        let position = if self.views.len() > 1 {
            format!(" ({}/{})", self.index + 1, self.views.len())
        } else {
            String::new()
        };
        let view = self.current();
        let reference = view.active_reference(self.alternate_reference);
        let breakdown = self.diff_breakdown_against(reference.buffer, &view.after);
        let candidate_delta = match view.candidate_delta_vs_approved() {
            Some(delta) => format!("Δ{delta}"),
            None => "Δ-".to_string(),
        };
        let cutouts = view.golden_regions.iter().filter(|r| r.status == "good").count();
        let bad = view.golden_regions.iter().filter(|r| r.status == "bad").count();
        let unlinked = view
            .golden_regions
            .iter()
            .filter(|r| r.status == "bad" && r.linked_snapshot.as_deref().unwrap_or("").trim().is_empty())
            .count();
        let mut dirty_parts = Vec::new();
        if self.note_dirty() {
            dirty_parts.push("note");
        }
        if view.regions_dirty() {
            dirty_parts.push("regions");
        }
        let dirty = if dirty_parts.is_empty() {
            "clean".to_string()
        } else {
            format!("DIRTY({})", dirty_parts.join(","))
        };
        let status = format!(
            "{} | approved:{} | ref={} | approval={} | diff gated {} known-bad {} | candidate {} | focus:{} | regions b{}(u{}) cutouts {} | overlay:{} | {}",
            if view.solved { "SOLVED" } else { "OPEN" },
            self.current_approved(),
            reference.label(),
            view.approval.state.short_label(),
            breakdown.gated,
            breakdown.known_bad,
            candidate_delta,
            if self.focus == Focus::Image { "image" } else { "note" },
            bad,
            unlinked,
            cutouts,
            if self.overlay_on { "on" } else { "off" },
            dirty,
        );
        format!("Snapshot {}{position} [{status}]", view.number)
    }

    fn put_line(&self, cells: &mut HashMap<(u16, u16), Glyph>, row: u16, text: &str, fg: RGB8, bg: RGB8) {
        if row >= self.term_height {
            return;
        }
        for (x, character) in (0..self.term_width).zip(text.chars().chain(std::iter::repeat(' '))) {
            cells.insert((x, row), Glyph::new(character, fg, bg));
        }
    }

    fn put_pane_label(
        &self,
        cells: &mut HashMap<(u16, u16), Glyph>,
        label: &str,
        origin: (u16, u16),
        max_width: u16,
        right: u16,
        bottom: u16,
    ) {
        let row = origin.1.saturating_sub(1);
        if row >= bottom {
            return;
        }
        for (i, character) in label.chars().enumerate() {
            let offset = i as u16;
            if offset >= max_width {
                break;
            }
            let x = origin.0 + offset;
            if x >= right || row >= self.term_height {
                break;
            }
            cells.insert((x, row), Glyph::new(character, TITLE_FG, TITLE_BG));
        }
    }

    fn put_pane(
        &self,
        cells: &mut HashMap<(u16, u16), Glyph>,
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
                    cells.insert((cx, cy), *glyph);
                }
            }
        }
    }
}

/// Greedy word-wrap `text` to `width` characters, preserving blank lines.
/// Words longer than `width` are hard-broken.
fn wrap_text(text: &str, width: usize) -> Vec<String> {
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

fn run_tui(app: &mut ReviewApp) -> Result<Vec<NoteOutcome>, String> {
    let mut out = MouseTerminal::from(stdout().into_raw_mode().map_err(|error| error.to_string())?);
    let _ = write!(out, "{}{}", ToAlternateScreen, cursor::Hide);

    app.dirty = true;
    let result = tui_loop(app, &mut out);

    let _ = write!(out, "{}", cursor::Show);
    let _ = write!(out, "{}", ToMainScreen);
    let _ = out.flush();

    result
}

fn tui_loop(app: &mut ReviewApp, out: &mut impl Write) -> Result<Vec<NoteOutcome>, String> {
    let mut outcomes = Vec::new();
    app.draw(out)?;
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        let stdin = std::io::stdin();
        for event in stdin.events() {
            if tx.send(event).is_err() {
                break;
            }
        }
    });
    loop {
        if let Ok((width, height)) = terminal_size() {
            if (width, height) != (app.term_width, app.term_height) {
                app.resize(width, height);
                app.draw(out)?;
            }
        }
        let event = match rx.recv_timeout(Duration::from_millis(100)) {
            Ok(Ok(event)) => event,
            Ok(Err(error)) => return Err(error.to_string()),
            Err(mpsc::RecvTimeoutError::Timeout) => continue,
            Err(mpsc::RecvTimeoutError::Disconnected) => break,
        };
        match app.handle_event(event) {
            Action::None => {}
            Action::Redraw => app.draw(out)?,
            Action::SaveNote => match app.save_current_snapshot() {
                Ok(outcome) => {
                    let message = match &outcome {
                        NoteOutcome::Appended { chars, .. } => {
                            format!("saved snapshot changes ({chars}-char note)")
                        }
                        NoteOutcome::Skipped { .. } => {
                            "saved snapshot changes (no note)".to_string()
                        }
                    };
                    outcomes.push(outcome);
                    app.notify(message, MessageLevel::Success);
                }
                Err(error) => app.notify(format!("save failed: {error}"), MessageLevel::Error),
            },
            Action::Next => {
                if !app.advance() {
                    return Ok(outcomes);
                }
                app.draw(out)?;
            }
            Action::Previous => {
                app.retreat();
                app.draw(out)?;
            }
            Action::Cancel => return Ok(outcomes),
        }
    }
    Ok(outcomes)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn region(screen_min: (i32, i32), screen_max: (i32, i32)) -> Region {
        Region {
            number: 1,
            world_min: WorldSquare::new(screen_min.0, screen_min.1),
            world_max: WorldSquare::new(screen_max.0, screen_max.1),
            screen_min: ScreenBufferSquare::new(screen_min.0, screen_min.1),
            screen_max: ScreenBufferSquare::new(screen_max.0, screen_max.1),
        }
    }

    fn temp_dir(tag: &str) -> PathBuf {
        let dir = std::env::temp_dir().join(format!(
            "ir_{tag}_{}",
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        std::fs::create_dir_all(&dir).unwrap();
        dir
    }

    #[test]
    fn esc_ctrl_c_and_resize_are_handled() {
        let dir = temp_dir("esc_resize");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.resize(100, 30);
        assert_eq!((app.term_width, app.term_height), (100, 30));
        assert!(app.dirty);
        assert!(matches!(
            app.handle_event(Event::Key(Key::Esc)),
            Action::Cancel
        ));
        assert!(matches!(
            app.handle_event(Event::Key(Key::Ctrl('c'))),
            Action::Cancel
        ));
        let _ = std::fs::remove_dir_all(&dir);
    }

    fn dummy_view(dir: &Path, solved: bool) -> SnapshotView {
        let glyphs = vec![vec![blank_glyph(); 2]; 2];
        SnapshotView {
            number: "0001".to_string(),
            snapshot_root: dir.to_path_buf(),
            solved,
            kind: SnapshotKind::Game,
            in_memory: false,
            approved: solved,
            approved_auto: !solved,
            game_state_text: None,
            input_history_text: None,
            candidate: glyphs.clone(),
            after: glyphs,
            regions: Vec::new(),
            golden_regions: Vec::new(),
            golden_regions_baseline: Vec::new(),
            next_golden_region_number: 1,
            undo_stack: Vec::new(),
            approval: ApprovalInfo::default(),
            document: String::new(),
        }
    }

    #[test]
    fn approval_fields_report_unapproved_and_changed_approved_copy() {
        let dir = temp_dir("approval");
        let cell = |ch: char| {
            format!("\x1b[48;2;0;0;0m\x1b[38;2;255;255;255m{ch}\x1b[49m\x1b[39m\n")
        };
        std::fs::write(dir.join("screen.txt"), cell('A')).unwrap();
        let (state, detail, approved) = approval_fields(&dir, &cell('A')).unwrap();
        assert_eq!(state, "unapproved");
        assert!(detail.contains("not yet human-approved"));
        assert!(approved.is_none());

        debug::record_snapshot_approval(&dir, "tester", "ok").unwrap();
        std::fs::write(dir.join("screen.txt"), cell('B')).unwrap();
        let (state, detail, approved) = approval_fields(&dir, &cell('B')).unwrap();
        assert!(state.starts_with("CHANGED since tester"));
        assert!(detail.contains("last approved copy"));
        assert!(approved.is_some());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn put_pane_does_not_panic_when_layout_exceeds_pane_data() {
        let dir = temp_dir("pane_bounds");
        let app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        let mut cells = HashMap::new();
        let pane = vec![vec![blank_glyph(); 1]; 1];
        app.put_pane(&mut cells, &pane, (0, 2), 4, 4, 80, 40);
        assert_eq!(cells.len(), 1);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn golden_editor_typing_and_backspace_edit_the_note() {
        let dir = temp_dir("editor_backspace");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        assert_eq!(app.focus, Focus::Image);
        // Clicking the editor focuses it and places the cursor.
        app.term_width = 80;
        app.term_height = 24;
        let editor = app.editor_rect();
        app.handle_event(Event::Mouse(termion::event::MouseEvent::Press(
            termion::event::MouseButton::Left,
            editor.x + 3,
            editor.y + 2,
        )));
        assert_eq!(app.focus, Focus::Editor);
        app.handle_event(Event::Key(Key::Char('a')));
        app.handle_event(Event::Key(Key::Char('b')));
        app.handle_event(Event::Key(Key::Backspace));
        app.handle_event(Event::Key(Key::Char('c')));
        assert_eq!(app.editor.text(), "ac");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn region_labels_and_drag_preview_are_visible() {
        let width = 8;
        let height = 4;
        let source = vec![vec![blank_glyph(); height]; width];
        let crop = Crop { x0: 0, x1: width, y0: 0, y1: height };
        let region = debug::GoldenRegion {
            number: 1,
            bounds: [1, 1, 2, 2],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        };
        let pane = build_overlay_pane(
            &source,
            &crop,
            &[],
            &[region],
            true,
            None,
            2,
            false,
            None,
        );
        // Label is drawn on the row above the region's top-left (char x=2, y=0)
        // and includes the status marker: `1:B`.
        assert_eq!(pane[2][0].character, '1');
        assert_eq!(pane[3][0].character, ':');
        assert_eq!(pane[4][0].character, 'B');
        assert_eq!(pane[2][0].bg_color, RGB8::new(170, 35, 35));
        // A drag preview is visible even when committed overlays are off.
        let preview = build_overlay_pane(
            &source,
            &crop,
            &[],
            &[],
            false,
            None,
            1,
            false,
            Some([1, 1, 3, 2]),
        );
        assert_ne!(preview[2][1], blank_glyph());
        assert_eq!(preview[2][0].character, '1');
    }

    #[test]
    fn golden_mode_drag_creates_and_edits_regions() {
        use termion::event::{MouseButton, MouseEvent};
        let dir = temp_dir("golden_regions");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.views[0].golden_regions = Vec::new();
        app.after_pane = Some(PaneGeometry {
            origin: (0, 2),
            crop: Crop { x0: 0, x1: 20, y0: 0, y1: 10 },
            width: 20,
            height: 10,
        });
        // Drag from screen square (1,1) to (3,2); terminal coords are 1-based.
        app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, 3, 4)));
        assert!(matches!(
            app.handle_event(Event::Mouse(MouseEvent::Hold(7, 5))),
            Action::Redraw
        ));
        assert_eq!(app.drag_anchor, Some((1, 1)));
        assert_eq!(app.drag_current, Some((3, 2)));
        app.handle_event(Event::Mouse(MouseEvent::Release(7, 5)));
        assert_eq!(app.views[0].golden_regions.len(), 1);
        assert_eq!(app.views[0].golden_regions[0].bounds, [1, 1, 3, 2]);
        assert_eq!(app.views[0].golden_regions[0].status, "bad");
        app.handle_event(Event::Key(Key::Char('x')));
        assert!(app.views[0].golden_regions.is_empty());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn deleting_and_redrawing_region_keeps_other_numbers_and_allocates_next() {
        use termion::event::{MouseButton, MouseEvent};
        let dir = temp_dir("stable_region_numbers");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.term_width = 80;
        app.term_height = 24;
        app.after_pane = Some(PaneGeometry {
            origin: (0, 2),
            crop: Crop {
                x0: 0,
                x1: 20,
                y0: 0,
                y1: 10,
            },
            width: 20,
            height: 10,
        });
        let drag = |app: &mut ReviewApp, sx: u16| {
            let term_x = 2 * sx + 1;
            app.handle_event(Event::Mouse(MouseEvent::Press(
                MouseButton::Left,
                term_x,
                4,
            )));
            app.handle_event(Event::Mouse(MouseEvent::Release(term_x, 4)));
        };
        for sx in [1, 2, 3] {
            drag(&mut app, sx);
        }
        assert_eq!(
            app.views[0]
                .golden_regions
                .iter()
                .map(|r| r.number)
                .collect::<Vec<_>>(),
            vec![1, 2, 3]
        );
        // Click region #2, delete it, then drag a new region at a new square.
        app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, 5, 4)));
        app.handle_event(Event::Mouse(MouseEvent::Release(5, 4)));
        app.handle_event(Event::Key(Key::Char('x')));
        assert_eq!(
            app.views[0]
                .golden_regions
                .iter()
                .map(|r| r.number)
                .collect::<Vec<_>>(),
            vec![1, 3]
        );
        drag(&mut app, 4);
        assert_eq!(
            app.views[0]
                .golden_regions
                .iter()
                .map(|r| r.number)
                .collect::<Vec<_>>(),
            vec![1, 3, 4],
            "existing region numbers must not change and deleted number must not be reused"
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn ctrl_g_opens_approval_prompt_only_for_solved_and_ctrl_r_toggles_reference() {
        let dir = temp_dir("keys");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        assert!(matches!(
            app.handle_event(Event::Key(Key::Ctrl('g'))),
            Action::Redraw
        ));
        assert!(app.approve_prompt.is_none());
        assert!(app.message.as_deref().unwrap_or("").contains("only available"));

        app.views[0].solved = true;
        app.handle_event(Event::Key(Key::Ctrl('g')));
        assert!(app.approve_prompt.is_some());
        app.handle_event(Event::Key(Key::Esc));
        assert!(app.approve_prompt.is_none());

        let glyph_a = Glyph::new('A', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
        let glyph_b = Glyph::new('B', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
        app.views[0].candidate = vec![vec![glyph_b; 2]; 2];
        app.views[0].approval.archived = Some(vec![vec![glyph_a; 2]; 2]);
        app.handle_event(Event::Key(Key::Ctrl('r')));
        assert!(app.alternate_reference);
        app.handle_event(Event::Key(Key::Ctrl('r')));
        assert!(!app.alternate_reference);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn numeric_targets_resolve_open_then_solved_and_strip_leading_zeros() {
        let base = temp_dir("resolve");
        for rel in ["0053/snapshot", "solved/0030/snapshot", "solved/0044/snapshot"] {
            let dir = base.join(rel);
            std::fs::create_dir_all(&dir).unwrap();
            std::fs::write(dir.join("game_state.json"), "{}").unwrap();
        }
        assert_eq!(
            resolve_snapshot_root("53", &base).unwrap(),
            base.join("0053").canonicalize().unwrap()
        );
        assert_eq!(
            resolve_snapshot_root("30", &base).unwrap(),
            base.join("solved/0030").canonicalize().unwrap()
        );
        assert_eq!(
            resolve_snapshot_root("0044", &base).unwrap(),
            base.join("solved/0044").canonicalize().unwrap()
        );
        std::fs::remove_dir_all(&base).ok();
    }

    #[test]
    fn flags_parse_both_schemas() {
        let new = r#"[{"world": [[1,2],[3,4]], "screen": [[5,6],[7,8]]}]"#;
        let old = r#"[{"region": [[1,2],[3,4]], "screen_region": [[5,6],[7,8]],
                        "squares": [{"world":[1,2],"screen":[5,6],"summary":"x"}]}]"#;
        for text in [new, old] {
            let path = temp_dir("flags").join("flags.json");
            std::fs::write(&path, text).unwrap();
            let regions = load_flags(&path).unwrap();
            std::fs::remove_dir_all(path.parent().unwrap()).ok();
            assert_eq!(regions.len(), 1);
            assert_eq!(regions[0].screen_min, ScreenBufferSquare::new(5, 6));
            assert_eq!(regions[0].screen_max, ScreenBufferSquare::new(7, 8));
            assert_eq!(regions[0].world_min, WorldSquare::new(1, 2));
        }
    }

    #[test]
    fn missing_flags_file_is_empty() {
        let missing = std::env::temp_dir().join("ir_does_not_exist_flags.json");
        std::fs::remove_file(&missing).ok();
        assert!(load_flags(&missing).unwrap().is_empty());
    }

    #[test]
    fn window_crop_shows_the_whole_frame_when_the_pane_is_large_enough() {
        let crop = window_crop(40, 20, 60, 30, None);
        assert_eq!(crop, Crop { x0: 0, x1: 40, y0: 0, y1: 20 });
    }

    #[test]
    fn window_crop_windows_a_large_frame_around_the_focus() {
        // A 200x60 frame in a 40x20 pane, focused near (160, 40).
        let focus = Some((160, 40, 162, 40));
        let crop = window_crop(200, 60, 40, 20, focus);
        assert!(crop.width() <= 40 && crop.height() == 20);
        assert!(crop.x0 <= 160 && crop.x1 >= 161, "focus inside: {crop:?}");
        assert_eq!(crop.x0 % 2, 0, "left edge is square-aligned");
    }

    #[test]
    fn window_crop_clamps_at_the_frame_edge() {
        let crop = window_crop(200, 60, 40, 20, Some((0, 0, 1, 0)));
        assert_eq!((crop.x0, crop.y0), (0, 0));
        assert_eq!(crop.x1, 40);
        assert_eq!(crop.y1, 20);
    }

    #[test]
    fn choose_layout_prefers_the_larger_visible_area() {
        // Wide/short frame in a 90x30 region: stacked shows the full width,
        // side-by-side cannot (3 panes of <=29 columns each), so stack wins.
        let (side, w, h) = choose_layout(90, 30, 120, 20);
        assert!(!side, "stacked should win for a wide frame; got {w}x{h}");
        // Tall/narrow frame: side-by-side gives each pane full height.
        let (side, _, _) = choose_layout(90, 30, 30, 30);
        assert!(side, "side-by-side should win for a narrow frame");
    }

    #[test]
    fn panels_share_one_crop_size() {
        let (width, height) = (8, 6);
        let before: Vec<Vec<Glyph>> = vec![vec![blank_glyph(); height]; width];
        let after = before.clone();
        let crop = Crop { x0: 2, x1: 6, y0: 1, y1: 5 };
        let (panes, pw, ph) = build_panes(&before, &after, &crop, &[], &[]);
        assert_eq!((pw as usize, ph as usize), (4, 4));
        assert_eq!(panes[0].len(), panes[1].len());
        assert_eq!(panes[1].len(), panes[2].len());
        assert_eq!(panes[0][0].len(), panes[2][0].len());
    }

    #[test]
    fn transparent_bg_flag_does_not_count_as_a_visible_diff() {
        let a = Glyph::new(' ', RGB8::new(255, 255, 255), RGB8::new(10, 20, 30));
        let b = a.with_transparent_bg(true);
        assert!(glyphs_visibly_equal(&a, &b));
        assert_eq!(diff_pane_count(&vec![vec![a]], &vec![vec![b]]), 0);
    }

    #[test]
    fn only_the_marked_pane_is_tinted() {
        let (width, height) = (6, 6);
        let before = vec![vec![blank_glyph(); height]; width];
        let after = before.clone();
        let crop = Crop { x0: 0, x1: width, y0: 0, y1: height };
        let regions = [region((1, 1), (1, 1))];
        let (panes, _, _) = build_panes(&before, &after, &crop, &regions, &[]);
        assert_eq!(panes[0][2][1], blank_glyph(), "before pane is unmarked");
        assert_ne!(panes[1][2][1], blank_glyph(), "marked pane tints the flag");
        assert_eq!(panes[2][2][1], blank_glyph(), "after pane is unmarked");
    }

    #[test]
    fn note_appends_with_a_dated_header_and_preserves_the_original() {
        let dir = temp_dir("note");
        std::fs::write(dir.join("notes.md"), "# Issue 0042\n\noriginal body\n").unwrap();
        let outcome = save_note(&dir, "0042", "  still wrong on the east side  ").unwrap();
        let text = std::fs::read_to_string(dir.join("notes.md")).unwrap();
        std::fs::remove_dir_all(&dir).ok();
        assert!(text.contains("original body"));
        assert!(text.contains("## Appended note ("));
        assert!(text.contains("still wrong on the east side"));
        assert!(matches!(outcome, NoteOutcome::Appended { .. }));
    }

    #[test]
    fn empty_note_is_skipped_and_leaves_the_file_untouched() {
        let dir = temp_dir("skip");
        let path = dir.join("notes.md");
        std::fs::write(&path, "# Issue 0042\n\noriginal body\n").unwrap();
        let before = std::fs::read_to_string(&path).unwrap();
        let outcome = save_note(&dir, "0042", "   \n  ").unwrap();
        let after = std::fs::read_to_string(&path).unwrap();
        std::fs::remove_dir_all(&dir).ok();
        assert_eq!(before, after);
        assert!(matches!(outcome, NoteOutcome::Skipped { .. }));
    }

    #[test]
    fn note_is_skipped_when_issue_md_is_absent() {
        let dir = temp_dir("absent");
        let outcome = save_note(&dir, "0042", "a real note").unwrap();
        std::fs::remove_dir_all(&dir).ok();
        assert!(matches!(outcome, NoteOutcome::Skipped { .. }));
    }

    #[test]
    fn saving_note_clears_editor_but_refreshes_document_with_saved_text() {
        let dir = temp_dir("save_visible");
        std::fs::write(dir.join("notes.md"), "# Issue 0001\n\noriginal\n").unwrap();
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.term_width = 100;
        app.term_height = 30;
        for ch in "saved note".chars() {
            app.handle_event(Event::Key(Key::Char(ch)));
        }
        let outcome = save_note(&dir, "0001", &app.editor.text()).unwrap();
        assert!(matches!(outcome, NoteOutcome::Appended { .. }));
        app.mark_note_saved();
        app.refresh_document_after_save();
        assert_eq!(app.editor.text(), "");
        assert!(
            app.current().document.contains("saved note"),
            "document pane was not refreshed: {}",
            app.current().document
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn wrap_text_reflows_words_and_hard_breaks_long_ones() {
        assert_eq!(
            wrap_text("the quick brown fox jumps", 10),
            vec!["the quick", "brown fox", "jumps"]
        );
        assert_eq!(
            wrap_text("supercalifragilistic", 6),
            vec!["superc", "alifra", "gilist", "ic"]
        );
        assert_eq!(wrap_text("a\n\nb", 10), vec!["a", "", "b"]);
        assert!(wrap_text("anything", 0).is_empty());
    }

    #[test]
    fn missing_archived_copy_is_reported_as_invalid_archive() {
        let dir = temp_dir("missing_archive");
        let cell = |ch: char| {
            format!("\x1b[48;2;0;0;0m\x1b[38;2;255;255;255m{ch}\x1b[49m\x1b[39m\n")
        };
        std::fs::write(dir.join("screen.txt"), cell('A')).unwrap();
        debug::record_snapshot_approval(&dir, "tester", "ok").unwrap();
        let copy = dir.join("approved");
        std::fs::remove_dir_all(&copy).unwrap();
        let info = load_approval_info(&dir, &cell('A'), Some((1, 1))).unwrap();
        assert!(matches!(info.state, ApprovalState::InvalidArchive { .. }));
        assert!(info.archived.is_none());
        assert!(info.detail.contains("could not read"));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn title_reference_and_candidate_delta_follow_alternate_reference() {
        let dir = temp_dir("reference_title");
        let a = Glyph::new('A', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
        let b = Glyph::new('B', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
        let mut view = dummy_view(&dir, true);
        view.candidate = vec![vec![b; 2]; 2];
        view.after = vec![vec![a; 2]; 2];
        view.approval = ApprovalInfo {
            state: ApprovalState::Approved {
                reviewer: "tester".to_string(),
            },
            detail: "approved by tester".to_string(),
            regions: Vec::new(),
            archived: Some(vec![vec![a; 2]; 2]),
        };
        let mut app = ReviewApp::new_golden(vec![view]);
        let primary = app.title();
        assert!(primary.contains("ref=approved"), "{primary}");
        assert!(primary.contains("candidate Δ4"), "{primary}");
        app.handle_event(Event::Key(Key::Ctrl('r')));
        let alternate = app.title();
        assert!(alternate.contains("ref=candidate"), "{alternate}");
        assert!(alternate.contains("candidate Δ4"), "{alternate}");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn region_edit_modal_edits_note_and_link() {
        let dir = temp_dir("region_edit");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.views[0].golden_regions.push(debug::GoldenRegion {
            number: 1,
            bounds: [1, 1, 2, 2],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
        app.selected_golden_region = Some(0);
        app.handle_event(Event::Key(Key::Char('e')));
        assert!(app.region_edit.is_some());
        for ch in "missing tile".chars() {
            app.handle_event(Event::Key(Key::Char(ch)));
        }
        app.handle_event(Event::Key(Key::Char('\t')));
        for ch in "0042".chars() {
            app.handle_event(Event::Key(Key::Char(ch)));
        }
        app.handle_event(Event::Key(Key::Ctrl('s')));
        assert!(app.region_edit.is_none());
        let region = &app.views[0].golden_regions[0];
        assert_eq!(region.note.as_deref(), Some("missing tile"));
        assert_eq!(region.linked_snapshot.as_deref(), Some("0042"));
        assert!(app.regions_dirty());
        assert!(
            app.current().document.contains("missing tile"),
            "region note was not reflected in the document pane: {}",
            app.current().document
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn navigation_keeps_in_memory_draft_without_discard() {
        let dir = temp_dir("dirty_guard");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false), dummy_view(&dir, false)]);
        app.handle_event(Event::Key(Key::Char('h')));
        app.handle_event(Event::Key(Key::Char('i')));
        assert!(app.note_dirty());
        assert!(matches!(
            app.handle_event(Event::Key(Key::Ctrl('n'))),
            Action::Next
        ));
        app.advance();
        assert_eq!(app.index, 1);
        assert!(matches!(
            app.handle_event(Event::Key(Key::Ctrl('b'))),
            Action::Previous
        ));
        app.retreat();
        assert_eq!(app.editor.text(), "hi");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn ctrl_s_returns_save_note_without_advancing() {
        let dir = temp_dir("save_stay");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false), dummy_view(&dir, false)]);
        app.handle_event(Event::Key(Key::Char('n')));
        assert!(matches!(
            app.handle_event(Event::Key(Key::Ctrl('s'))),
            Action::SaveNote
        ));
        assert_eq!(app.index, 0);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn queue_overlay_opens_and_filters() {
        let dir = temp_dir("queue_overlay");
        let mut first = dummy_view(&dir, true);
        first.number = "0001".to_string();
        let mut second = dummy_view(&dir, true);
        second.number = "0002".to_string();
        second.approval.state = ApprovalState::Approved {
            reviewer: "tester".to_string(),
        };
        let mut app = ReviewApp::new_golden(vec![first, second]);
        app.handle_event(Event::Key(Key::Ctrl('o')));
        assert!(app.queue_overlay.is_some());
        assert_eq!(app.queue_filtered_indices(QueueFilter::Approved), vec![1]);
        assert_eq!(app.queue_filtered_indices(QueueFilter::ReviewNeeded), vec![0]);
        app.handle_event(Event::Key(Key::Esc));
        assert!(app.queue_overlay.is_none());
        let _ = std::fs::remove_dir_all(&dir);
    }


    #[test]
    fn snapshot_link_warnings_resolve_against_issues_root_for_solved() {
        let root = temp_dir("link_base");
        let issues = root.join("issues");
        let solved_issue = issues.join("solved/0005");
        std::fs::create_dir_all(&solved_issue).unwrap();
        std::fs::create_dir_all(issues.join("0042/snapshot")).unwrap();
        std::fs::write(issues.join("0042/snapshot/game_state.json"), "{}").unwrap();
        let region = |link: &str| {
            vec![debug::GoldenRegion {
                number: 1,
                bounds: [0, 0, 1, 1],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: Some(link.to_string()),
                reason: None,
            }]
        };
        assert!(
            snapshot_link_warnings(&solved_issue, &region("0042")).is_empty(),
            "open linked issue should resolve from a solved fixture"
        );
        std::fs::create_dir_all(issues.join("solved/0001/snapshot")).unwrap();
        std::fs::write(issues.join("solved/0001/snapshot/game_state.json"), "{}").unwrap();
        let warnings = snapshot_link_warnings(&solved_issue, &region("0001"));
        assert!(
            warnings.iter().any(|warning| warning.contains("is solved")),
            "{warnings:?}"
        );
        let warnings = snapshot_link_warnings(&solved_issue, &region("0099"));
        assert!(
            warnings.iter().any(|warning| warning.contains("not found")),
            "{warnings:?}"
        );
        let _ = std::fs::remove_dir_all(&root);
    }
    #[test]
    fn approval_prompt_preloads_latest_note() {
        let dir = temp_dir("approve_prefill");
        let snapshot = dir.join("snapshot");
        std::fs::create_dir_all(&snapshot).unwrap();
        std::fs::write(snapshot.join("screen.txt"), "screen").unwrap();
        debug::record_snapshot_approval(&snapshot, "tester", "existing note").unwrap();
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.handle_event(Event::Key(Key::Ctrl('g')));
        let prompt = app.approve_prompt.as_ref().expect("approval prompt");
        assert_eq!(prompt.approval_note.text(), "existing note");
        let _ = std::fs::remove_dir_all(&dir);
    }
    #[test]
    fn approval_failure_keeps_prompt_and_note() {
        let dir = temp_dir("approve_fail");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.handle_event(Event::Key(Key::Ctrl('g')));
        app.handle_event(Event::Key(Key::Char('n')));
        for ch in "draft".chars() {
            app.handle_event(Event::Key(Key::Char(ch)));
        }
        app.handle_event(Event::Key(Key::Ctrl('g')));
        let prompt = app
            .approve_prompt
            .as_ref()
            .expect("prompt must stay open after a failed approval");
        assert_eq!(prompt.approval_note.text(), "draft");
        assert!(
            app.message.as_deref().unwrap_or("").contains("approval failed"),
            "{:?}",
            app.message
        );
        let _ = std::fs::remove_dir_all(&dir);
    }
    #[test]
    fn overlay_tint_follows_ignore_bad_good_precedence() {
        let (width, height) = (8, 4);
        let source = vec![vec![blank_glyph(); height]; width];
        let crop = Crop {
            x0: 0,
            x1: width,
            y0: 0,
            y1: height,
        };
        let region = |bounds: [i32; 4], status: &str| debug::GoldenRegion {
            number: 1,
            bounds,
            status: status.to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        };
        let regions = vec![
            region([0, 0, 1, 3], "good"),
            region([0, 0, 3, 3], "bad"),
        ];
        let pane = build_overlay_pane(&source, &crop, &[], &regions, true, None, 4, false, None);
        let (color, strength) = golden_region_tint(&regions[0]);
        let expected = tint_glyph(blank_glyph(), color, strength);
        assert_eq!(
            pane[2][1], expected,
            "good cutout masks overlapping bad region back to good tint"
        );
    }
    #[test]
    fn stacked_pane_labels_are_not_overwritten_by_separators() {
        let dir = temp_dir("stacked_labels");
        let a = Glyph::new('A', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
        let b = Glyph::new('B', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
        let (width, height) = (120, 10);
        let mut view = dummy_view(&dir, true);
        view.candidate = vec![vec![a; height]; width];
        view.after = vec![vec![b; height]; width];
        let mut app = ReviewApp::new_golden(vec![view]);
        app.term_width = 80;
        app.term_height = 40;
        app.dirty = true;
        let mut out = Vec::new();
        app.draw(&mut out).unwrap();
        let row9: String = (0..80)
            .map(|x| app.last.get(&(x, 9)).map(|glyph| glyph.character).unwrap_or(' '))
            .collect();
        assert!(
            row9.starts_with("current"),
            "stacked pane label was overwritten: {row9:?}"
        );
        let _ = std::fs::remove_dir_all(&dir);
    }
    #[test]
    fn clicking_image_focuses_it_in_open_mode_and_solved_target_supports_regions() {
        use termion::event::{MouseButton, MouseEvent};
        let dir = temp_dir("open_focus");
        let pane = PaneGeometry {
            origin: (0, 2),
            crop: Crop {
                x0: 0,
                x1: 20,
                y0: 0,
                y1: 10,
            },
            width: 20,
            height: 10,
        };
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.term_width = 80;
        app.term_height = 24;
        app.after_pane = Some(PaneGeometry { ..pane });
        assert_eq!(app.focus, Focus::Editor);
        app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, 1, 3)));
        assert_eq!(app.focus, Focus::Image);

        let mut solved = ReviewApp::new(vec![dummy_view(&dir, true)]);
        solved.term_width = 80;
        solved.term_height = 24;
        solved.after_pane = Some(pane);
        solved.views[0].golden_regions.push(debug::GoldenRegion {
            number: 1,
            bounds: [1, 1, 2, 2],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
        solved.selected_golden_region = Some(0);
        solved.focus = Focus::Image;
        solved.handle_event(Event::Key(Key::Char('x')));
        assert!(solved.views[0].golden_regions.is_empty());
        let _ = std::fs::remove_dir_all(&dir);
    }
    #[test]
    fn region_edits_refresh_document_warnings() {
        use termion::event::{MouseButton, MouseEvent};
        let dir = temp_dir("doc_refresh");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.term_width = 80;
        app.term_height = 24;
        app.after_pane = Some(PaneGeometry {
            origin: (0, 2),
            crop: Crop {
                x0: 0,
                x1: 20,
                y0: 0,
                y1: 10,
            },
            width: 20,
            height: 10,
        });
        app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, 3, 4)));
        app.handle_event(Event::Mouse(MouseEvent::Release(3, 4)));
        assert!(
            app.current().document.contains("region #1 bad is unlinked"),
            "document pane was not refreshed: {}",
            app.current().document
        );
        let _ = std::fs::remove_dir_all(&dir);
    }
    #[test]
    fn ctrl_c_cancels_modal_submodes() {
        let dir = temp_dir("modal_cancel");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.handle_event(Event::Key(Key::Ctrl('g')));
        app.handle_event(Event::Key(Key::Char('n')));
        assert!(app.approve_prompt.as_ref().unwrap().editing_note);
        app.handle_event(Event::Key(Key::Ctrl('c')));
        assert!(app.approve_prompt.is_none());

        app.handle_event(Event::Key(Key::Ctrl('o')));
        app.handle_event(Event::Key(Key::Char('/')));
        assert!(app.queue_overlay.as_ref().unwrap().searching);
        app.handle_event(Event::Key(Key::Ctrl('c')));
        assert!(app.queue_overlay.is_none());
        let _ = std::fs::remove_dir_all(&dir);
    }
    #[test]
    fn draw_does_not_emit_out_of_bounds_cells_on_tiny_terminal() {
        let dir = temp_dir("tiny_terminal");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.term_width = 10;
        app.term_height = 3;
        app.queue_overlay = Some(QueueModal {
            filter: QueueFilter::All,
            selected: 0,
            jump: TextBuffer::new(),
            searching: false,
        });
        app.dirty = true;
        let mut out = Vec::new();
        app.draw(&mut out).unwrap();
        assert!(
            app.last
                .keys()
                .all(|&(x, y)| x < app.term_width && y < app.term_height),
            "draw emitted cells outside the terminal"
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn golden_regions_contribute_to_crop_focus() {
        let region = debug::GoldenRegion {
            number: 1,
            bounds: [90, 40, 91, 41],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        };
        assert_eq!(golden_focus_rect(&[region.clone()]), Some((180, 40, 183, 41)));
        let focus = focus_rect_for(&[], &[region]);
        assert_eq!(focus, Some((180, 40, 183, 41)));
        let crop = window_crop(200, 60, 40, 20, focus);
        assert!(
            crop.x0 <= 180 && crop.x1 >= 181 && crop.y0 <= 40 && crop.y1 >= 41,
            "golden region outside the crop: {crop:?}"
        );
    }

    #[test]
    fn queue_entry_reports_primary_diff_and_note_dirty() {
        let dir = temp_dir("queue_line");
        let a = Glyph::new('A', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
        let b = Glyph::new('B', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
        let mut view = dummy_view(&dir, false);
        view.number = "0042".to_string();
        view.candidate = vec![vec![a; 2]; 2];
        view.after = vec![vec![b; 2]; 2];
        let mut app = ReviewApp::new(vec![view]);
        app.editor.insert_char('x');
        let line = app.queue_entry_line(0);
        assert!(line.contains("diff=4"), "{line}");
        assert!(line.contains("DIRTY"), "{line}");

        let mut solved = dummy_view(&dir, true);
        solved.number = "0001".to_string();
        solved.candidate = vec![vec![a; 2]; 2];
        solved.after = vec![vec![b; 2]; 2];
        let app = ReviewApp::new_golden(vec![solved]);
        let line = app.queue_entry_line(0);
        assert!(line.contains("diff=4"), "{line}");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn document_scroll_clamps_to_available_lines() {
        let dir = temp_dir("scroll_clamp");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.term_width = 100;
        app.term_height = 30;
        app.current_mut().document = (0..100)
            .map(|line| format!("line {line}"))
            .collect::<Vec<_>>()
            .join("\n");
        let max = app.document_max_scroll();
        assert!(max > 0);
        for _ in 0..50 {
            app.scroll_document(1);
        }
        assert_eq!(app.document_scroll, max);
        app.scroll_document(-100);
        assert_eq!(app.document_scroll, 0);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn saved_state_tracks_reviewed_fixtures_by_identity() {
        let dir = temp_dir("state_identity");
        let path = dir.join("state.json");
        let mut first = dummy_view(&dir, true);
        first.number = "0002".to_string();
        let mut second = dummy_view(&dir, true);
        second.number = "0003".to_string();
        let mut app = ReviewApp::new_golden(vec![first, second]);
        app.state_path = Some(path.clone());
        app.index = 1;
        app.reviewed[1] = true;
        app.save_state();

        let mut inserted = dummy_view(&dir, true);
        inserted.number = "0001".to_string();
        let mut n2 = dummy_view(&dir, true);
        n2.number = "0002".to_string();
        let mut n3 = dummy_view(&dir, true);
        n3.number = "0003".to_string();
        let mut restored = ReviewApp::new_golden(vec![inserted, n2, n3]);
        restored.state_path = Some(path);
        restored.load_state();
        assert_eq!(restored.index, 2);
        assert_eq!(restored.reviewed, vec![false, false, true]);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn controls_text_uses_golden_controls_for_solved_targets() {
        let dir = temp_dir("controls_text");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, true)]);
        app.focus = Focus::Image;
        let golden = app.controls_text();
        assert!(golden.contains("drag:bad"), "{golden}");
        assert!(golden.contains("R-drag:good"), "{golden}");
        assert!(golden.contains("Ctrl+G"), "{golden}");
        assert!(golden.contains("PgUp/Dn:doc"), "{golden}");
        assert!(
            golden.chars().count() < 140,
            "golden controls overflow: {}",
            golden.chars().count()
        );
        let mut open = ReviewApp::new(vec![dummy_view(&dir, false)]);
        open.focus = Focus::Editor;
        assert!(open.controls_text().contains("Ctrl+R"));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn navigation_restores_selected_region_from_session() {
        let dir = temp_dir("selection_restore");
        let mut first = dummy_view(&dir, true);
        first.number = "0001".to_string();
        first.golden_regions.push(debug::GoldenRegion {
            number: 1,
            bounds: [1, 1, 2, 2],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
        let mut second = dummy_view(&dir, true);
        second.number = "0002".to_string();
        let mut app = ReviewApp::new_golden(vec![first, second]);
        app.selected_golden_region = Some(0);
        app.advance();
        assert_eq!(app.index, 1);
        assert_eq!(app.selected_golden_region, None);
        app.retreat();
        assert_eq!(app.index, 0);
        assert_eq!(
            app.selected_golden_region,
            Some(0),
            "returning to a fixture must restore its selected region"
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn discard_all_edits_refreshes_documents_of_inactive_views() {
        let dir = temp_dir("discard_all_docs");
        let mut first = dummy_view(&dir, true);
        first.number = "0001".to_string();
        let mut second = dummy_view(&dir, true);
        second.number = "0002".to_string();
        second.golden_regions.push(debug::GoldenRegion {
            number: 1,
            bounds: [1, 1, 2, 2],
            status: "bad".to_string(),
            note: Some("stale draft note".to_string()),
            linked_snapshot: None,
            reason: None,
        });
        second.document = "stale document containing stale draft note".to_string();
        let mut app = ReviewApp::new_golden(vec![first, second]);
        app.index = 0;
        app.discard_all_edits();
        assert!(
            !app.views[1].document.contains("stale"),
            "inactive view kept a stale document after discarding edits: {}",
            app.views[1].document
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn refreshing_a_shorter_document_clamps_scroll() {
        let dir = temp_dir("scroll_refresh");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.term_width = 100;
        app.term_height = 30;
        app.current_mut().document = (0..100)
            .map(|line| format!("line {line}"))
            .collect::<Vec<_>>()
            .join("\n");
        app.document_scroll = app.document_max_scroll();
        assert!(app.document_scroll > 0);
        app.current_mut().document = "short".to_string();
        app.refresh_current_document();
        assert_eq!(app.document_scroll, 0);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn good_overlay_masks_bad_and_full_cover_deletes_bad() {
        use termion::event::{MouseButton, MouseEvent};
        let dir = temp_dir("good_overlay");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.term_width = 80;
        app.term_height = 24;
        app.after_pane = Some(PaneGeometry {
            origin: (0, 2),
            crop: Crop {
                x0: 0,
                x1: 20,
                y0: 0,
                y1: 10,
            },
            width: 20,
            height: 10,
        });
        // Left drag creates [1,1]..[3,3] bad region.
        let drag = |app: &mut ReviewApp, button, x0, y0, x1, y1| {
            let tx0 = (2 * x0 + 1) as u16;
            let ty0 = y0 as u16 + 3;
            let tx1 = (2 * x1 + 1) as u16;
            let ty1 = y1 as u16 + 3;
            app.handle_event(Event::Mouse(MouseEvent::Press(button, tx0, ty0)));
            app.handle_event(Event::Mouse(MouseEvent::Hold(tx1, ty1)));
            app.handle_event(Event::Mouse(MouseEvent::Release(tx1, ty1)));
        };
        drag(&mut app, MouseButton::Left, 1, 1, 3, 3);
        assert_eq!(app.views[0].golden_regions.len(), 1);
        // Right-drag a partial good overlay inside the bad region.
        drag(&mut app, MouseButton::Right, 2, 2, 2, 2);
        assert!(app.views[0]
            .golden_regions
            .iter()
            .any(|r| r.status == "good" && r.bounds == [2, 2, 2, 2]));
        assert_eq!(
            app.views[0]
                .golden_regions
                .iter()
                .filter(|r| r.status == "bad")
                .count(),
            1
        );
        // Right-drag covering the whole bad region deletes it (and empty cutouts).
        drag(&mut app, MouseButton::Right, 1, 1, 3, 3);
        assert!(
            app.views[0].golden_regions.is_empty(),
            "fully covered bad region and redundant cutouts should be deleted: {:?}",
            app.views[0].golden_regions
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn new_snapshot_inserts_next_and_moves_current_behind_it() {
        let base = temp_dir("resume_stack");
        let snapshots_dir = base.join("snapshots");
        std::fs::create_dir_all(&snapshots_dir).unwrap();
        let mut current = dummy_view(&snapshots_dir.join("0001"), false);
        current.number = "0001".to_string();
        current.game_state_text = Some("{}".to_string());
        current.input_history_text = Some("[]".to_string());
        let mut next = dummy_view(&snapshots_dir.join("0002"), false);
        next.number = "0002".to_string();
        let mut app = ReviewApp::new(vec![current, next]);
        app.base_dir = Some(snapshots_dir.clone());
        app.term_width = 20;
        app.term_height = 10;
        app.handle_event(Event::Key(Key::Ctrl('k')));
        let numbers: Vec<String> = app.views.iter().map(|v| v.number.clone()).collect();
        assert_eq!(numbers, vec!["0003", "0001", "0002"]);
        assert_eq!(app.index, 0);
        assert!(app.views[0].in_memory);
        assert!(!snapshots_dir.join("0003").exists(), "unsubmitted snapshot must not be written");
        // Creating from the new snapshot nests as a resume stack.
        app.handle_event(Event::Key(Key::Ctrl('k')));
        let numbers: Vec<String> = app.views.iter().map(|v| v.number.clone()).collect();
        assert_eq!(numbers, vec!["0004", "0003", "0001", "0002"]);
        assert_eq!(app.index, 0);
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn self_snapshot_saves_open_or_solved_by_approved_flag() {
        let base = temp_dir("self_snapshot");
        let snapshots_dir = base.join("snapshots");
        std::fs::create_dir_all(&snapshots_dir).unwrap();
        let mut current = dummy_view(&snapshots_dir.join("0001"), false);
        current.number = "0001".to_string();
        let mut app = ReviewApp::new(vec![current]);
        app.base_dir = Some(snapshots_dir.clone());
        app.term_width = 8;
        app.term_height = 4;
        app.handle_event(Event::Key(Key::Ctrl('t')));
        assert_eq!(app.index, 0);
        assert_eq!(app.views.len(), 2);
        assert_eq!(app.views[0].number, "0002");
        assert_eq!(app.views[0].kind, SnapshotKind::SelfSnapshot);
        assert!(app.current_approved(), "empty annotation auto-approves");
        // Add a note -> approved auto flips false.
        app.handle_event(Event::Key(Key::Char('\t')));
        app.handle_event(Event::Key(Key::Char('x')));
        assert!(!app.current_approved(), "note without regions is not approved");
        let target_open = snapshots_dir.join("0002");
        assert!(app.save_current_snapshot().is_ok());
        assert!(target_open.join("notes.md").exists());
        assert!(target_open.join("snapshot/review.json").exists());
        assert!(target_open.join("snapshot/screen.txt").exists());
        assert!(!snapshots_dir.join("solved/0002").exists());
        // Load the saved self snapshot: no game_state required, no diff render.
        let loaded = load_view(&target_open).unwrap();
        assert_eq!(loaded.kind, SnapshotKind::SelfSnapshot);
        assert_eq!(diff_pane_count(&loaded.candidate, &loaded.after), 0);
        assert!(!loaded.approved);
        // Explicitly approve and save -> moves into solved/.
        app.handle_event(Event::Key(Key::Char('\t')));
        app.handle_event(Event::Key(Key::Char('a')));
        assert!(app.current_approved());
        assert!(app.save_current_snapshot().is_ok());
        assert!(!target_open.exists());
        assert!(snapshots_dir.join("solved/0002/snapshot/screen.txt").exists());
        assert!(app.current().solved);
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn empty_self_snapshot_saves_directly_to_solved() {
        let base = temp_dir("self_solved");
        let snapshots_dir = base.join("snapshots");
        std::fs::create_dir_all(&snapshots_dir).unwrap();
        let mut app = ReviewApp::new(vec![dummy_view(&snapshots_dir.join("0001"), false)]);
        app.base_dir = Some(snapshots_dir.clone());
        app.term_width = 8;
        app.term_height = 4;
        app.handle_event(Event::Key(Key::Ctrl('t')));
        assert!(app.current_approved());
        assert!(app.save_current_snapshot().is_ok());
        assert!(snapshots_dir.join("solved/0002/snapshot/screen.txt").exists());
        assert!(!snapshots_dir.join("0002").exists());
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn middle_click_deletes_cutout_and_undo_restores_geometry() {
        use termion::event::{MouseButton, MouseEvent};
        let dir = temp_dir("cutout_undo");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.term_width = 80;
        app.term_height = 24;
        app.after_pane = Some(PaneGeometry {
            origin: (0, 2),
            crop: Crop { x0: 0, x1: 20, y0: 0, y1: 10 },
            width: 20,
            height: 10,
        });
        let drag = |app: &mut ReviewApp, button, x0, y0, x1, y1| {
            let tx0 = (2 * x0 + 1) as u16;
            let ty0 = y0 as u16 + 3;
            let tx1 = (2 * x1 + 1) as u16;
            let ty1 = y1 as u16 + 3;
            app.handle_event(Event::Mouse(MouseEvent::Press(button, tx0, ty0)));
            app.handle_event(Event::Mouse(MouseEvent::Hold(tx1, ty1)));
            app.handle_event(Event::Mouse(MouseEvent::Release(tx1, ty1)));
        };
        drag(&mut app, MouseButton::Left, 1, 1, 3, 3);
        drag(&mut app, MouseButton::Right, 2, 2, 2, 2);
        assert_eq!(app.views[0].golden_regions.len(), 2);
        // Middle click inside the masked area removes the cutout only.
        let tx = 2 * 2 + 1;
        let ty = 2 + 3;
        app.handle_event(Event::Mouse(MouseEvent::Press(
            MouseButton::Middle,
            tx,
            ty,
        )));
        assert_eq!(app.views[0].golden_regions.len(), 1);
        assert_eq!(app.views[0].golden_regions[0].status, "bad");
        // Undo restores the cutout.
        app.handle_event(Event::Key(Key::Char('u')));
        assert_eq!(app.views[0].golden_regions.len(), 2);
        assert!(app.views[0]
            .golden_regions
            .iter()
            .any(|r| r.status == "good"));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn ctrl_d_clears_in_memory_draft_edits() {
        let dir = temp_dir("clear_draft");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.handle_event(Event::Key(Key::Char('n')));
        assert!(app.note_dirty());
        app.handle_event(Event::Key(Key::Ctrl('d')));
        assert_eq!(app.editor.text(), "");
        assert!(!app.note_dirty());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn cutout_can_be_moved_resized_and_deleted() {
        use termion::event::{MouseButton, MouseEvent};
        let dir = temp_dir("cutout_drag");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.views[0].golden_regions = vec![
            debug::GoldenRegion {
                number: 1,
                bounds: [1, 1, 7, 7],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            },
            debug::GoldenRegion {
                number: 0,
                bounds: [2, 2, 4, 4],
                status: "good".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            },
        ];
        app.term_width = 80;
        app.term_height = 24;
        app.after_pane = Some(PaneGeometry {
            origin: (0, 2),
            crop: Crop { x0: 0, x1: 20, y0: 0, y1: 10 },
            width: 20,
            height: 10,
        });
        let term = |sx: i32, sy: i32| ((2 * sx + 1) as u16, (sy + 3) as u16);
        // Click center of cutout (3,3) and drag +1 right -> move to [3,2,5,4].
        let (x, y) = term(3, 3);
        app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, x, y)));
        let (hx, hy) = term(4, 3);
        app.handle_event(Event::Mouse(MouseEvent::Hold(hx, hy)));
        app.handle_event(Event::Mouse(MouseEvent::Release(hx, hy)));
        let cutout = app.views[0]
            .golden_regions
            .iter()
            .find(|r| r.status == "good")
            .unwrap();
        assert_eq!(cutout.bounds, [3, 2, 5, 4], "interior drag moves cutout");
        // Drag right border x=5 at y=3 out to x=6 -> resize to [3,2,6,4].
        let (bx, by) = term(5, 3);
        app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, bx, by)));
        let (rx, ry) = term(6, 3);
        app.handle_event(Event::Mouse(MouseEvent::Hold(rx, ry)));
        app.handle_event(Event::Mouse(MouseEvent::Release(rx, ry)));
        let cutout = app.views[0]
            .golden_regions
            .iter()
            .find(|r| r.status == "good")
            .unwrap();
        assert_eq!(cutout.bounds, [3, 2, 6, 4], "border drag resizes cutout");
        // x deletes the selected cutout.
        app.handle_event(Event::Key(Key::Char('x')));
        assert!(!app.views[0].golden_regions.iter().any(|r| r.status == "good"));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn stale_lock_file_is_recovered_but_live_lock_blocks() {
        let dir = temp_dir("lock");
        // Stale PID far above pid_max.
        std::fs::write(dir.join(".snapshot_review.lock"), "999999999\n").unwrap();
        let lock = SnapshotLock::acquire(&dir).expect("stale lock should be recovered");
        // While held, another acquire must fail.
        assert!(SnapshotLock::acquire(&dir).is_err());
        drop(lock);
        assert!(!dir.join(".snapshot_review.lock").exists());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn quit_guards_dirty_edits_in_other_sessions() {
        let dir = temp_dir("hidden_dirty");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false), dummy_view(&dir, false)]);
        app.editor.insert_char('x');
        app.jump_to(1);
        assert!(app.has_hidden_unsaved_edits());
        assert!(matches!(
            app.handle_event(Event::Key(Key::Esc)),
            Action::Redraw
        ));
        assert!(app.quit_prompt);
        // Esc stays; d discards and quits.
        assert!(matches!(
            app.handle_event(Event::Key(Key::Esc)),
            Action::Redraw
        ));
        assert!(!app.quit_prompt);
        app.handle_event(Event::Key(Key::Esc));
        assert!(app.quit_prompt);
        assert!(matches!(
            app.handle_event(Event::Key(Key::Char('d'))),
            Action::Cancel
        ));
        assert!(app.sessions[0].note.text().is_empty());
        let _ = std::fs::remove_dir_all(&dir);
    }
}

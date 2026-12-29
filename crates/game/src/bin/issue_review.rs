//! Review a filed issue capture and leave a free-form note.
//!
//! Standalone and terminal-only: it never touches the game loop or the in-game
//! report overlay. It loads a capture, renders the **current working tree** as
//! the "after" picture, and shows a before / before-marked / after triple
//! (one shared crop over the flagged regions and the player) beside a note
//! editor. `Ctrl+S` appends the note to the issue's `issue.md` (if non-empty)
//! and moves on; it does not decide, move, or archive anything — later
//! processing reads the note and acts.
//!
//! With no target (or `--all`) every open issue is reviewed in turn:
//!
//!     ./issue-review --all
//!
//! `./issue-review goldens` pages solved golden references with current-render
//! and human-approval status; `Ctrl+G` re-blesses a solved golden's current
//! render (double press) and `Ctrl+R` toggles the last-approved reference pane.
//! (the repo-root wrapper runs this bin through cargo). See
//! `docs/ISSUE_REVIEW_PLAN.md`.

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
const FLAG_TINT: RGB8 = RGB8::new(255, 0, 255);
const FLAG_STRENGTH: f32 = 0.45;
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
    "Usage: issue_review [<NNNN|path>...] [--all] [--issues-dir DIR]\n\
     \x20     issue_review goldens [--issues-dir DIR]\n\
     \x20     issue_review --help\n\n\
     Shows each capture's before / before-marked / after pictures (cropped to\n\
     show as much as the window allows) and appends a note to its issue.md.\n\
     Numeric targets may omit leading zeros and resolve to open issues first,\n\
     then issues/solved/. With no target (or --all) every open issue is\n\
     reviewed in turn. `goldens` pages saved solved goldens with current-render\n\
     and human-approval status.\n\
     \x20 Ctrl+S  save the note (if any) and go to the next issue\n\
     \x20 Ctrl+G  re-bless current render into screen.txt (solved; press twice)\n\
     \x20 Ctrl+R  toggle last human-approved reference pane when different\n\
     \x20 Ctrl+P  cancel\n\n\
     Run via: cargo run -p game --features debug-tools --bin issue_review -- <args>"
}

fn usage() -> std::process::ExitCode {
    eprintln!("{}", usage_text());
    std::process::ExitCode::from(2)
}

fn main() -> std::process::ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    if args.first().is_some_and(|arg| arg == "goldens" || arg == "--goldens") {
        let mut base = snapshot::issues_dir();
        let mut i = 1;
        while i < args.len() {
            match args[i].as_str() {
                "--issues-dir" => {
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
        let issue_dirs: Vec<PathBuf> = snapshot_dirs
            .iter()
            .filter_map(|snapshot| snapshot.parent().map(Path::to_path_buf))
            .collect();
        if issue_dirs.is_empty() {
            eprintln!("error: no solved golden snapshots found");
            return std::process::ExitCode::FAILURE;
        }
        let mut views = Vec::new();
        for issue_dir in &issue_dirs {
            match load_view(issue_dir) {
                Ok(view) => views.push(view),
                Err(error) => {
                    eprintln!("error: {error}");
                    return std::process::ExitCode::FAILURE;
                }
            }
        }
        let mut app = ReviewApp::new_golden(views);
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
    let mut issues_dir: Option<PathBuf> = None;

    let mut i = 0;
    while i < args.len() {
        match args[i].as_str() {
            "--help" | "-h" => {
                println!("{}", usage_text());
                return std::process::ExitCode::SUCCESS;
            }
            "--all" => all = true,
            "--issues-dir" => {
                i += 1;
                match args.get(i) {
                    Some(value) => issues_dir = Some(PathBuf::from(value)),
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

    match run(&targets, all, issues_dir) {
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
                write!(f, "issue {number}: appended a {chars}-char note to {}", path.display())
            }
            NoteOutcome::Skipped { number } => write!(f, "issue {number}: no note"),
        }
    }
}

/// One issue loaded for review. The cropped panes are built at draw time, since
/// the crop depends on the terminal size.
struct IssueView {
    number: String,
    issue_dir: PathBuf,
    solved: bool,
    before: Vec<Vec<Glyph>>,
    after: Vec<Vec<Glyph>>,
    matches_golden: bool,
    approval_state: String,
    approval_detail: String,
    approved: Option<Vec<Vec<Glyph>>>,
    regions: Vec<Region>,
    golden_regions: Vec<debug::GoldenRegion>,
    /// Committed candidate render (`screen.txt`) for solved goldens.
    candidate: Option<Vec<Vec<Glyph>>>,
    /// Whether `before` came from the archived human-approved copy.
    reference_is_approved: bool,
    /// The issue's human notes plus LLM analysis, shown beside the pictures.
    document: String,
}

fn run(
    targets: &[String],
    all: bool,
    issues_dir: Option<PathBuf>,
) -> Result<Vec<NoteOutcome>, String> {
    let base = issues_dir.unwrap_or_else(snapshot::issues_dir);
    let issue_dirs = if all || targets.is_empty() {
        discover_open_issues(&base)?
    } else {
        targets
            .iter()
            .map(|target| resolve_issue_dir(target, &base))
            .collect::<Result<Vec<_>, _>>()?
    };
    if issue_dirs.is_empty() {
        return Err("no open issues to review".to_string());
    }

    let mut views = Vec::new();
    for issue_dir in &issue_dirs {
        views.push(load_view(issue_dir)?);
    }

    let mut app = ReviewApp::new(views);
    run_tui(&mut app)
}

// --- issue / flags ---

fn resolve_issue_dir(target: &str, base: &Path) -> Result<PathBuf, String> {
    let path = if target.chars().all(|c| c.is_ascii_digit()) {
        let number = format!(
            "{:04}",
            target.parse::<u32>().map_err(|e| e.to_string())?
        );
        let open = base.join(&number);
        let solved = base.join("solved").join(&number);
        if open.join("snapshot").join("game_state.json").exists() {
            open
        } else if solved.join("snapshot").join("game_state.json").exists() {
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
    if !path.join("snapshot").join("game_state.json").exists() {
        return Err(format!(
            "no capture at {} (expected snapshot/game_state.json)",
            path.display()
        ));
    }
    Ok(path)
}

/// Every open capture under `base`, numerically sorted. `solved/` and
/// non-capture entries are skipped.
fn discover_open_issues(base: &Path) -> Result<Vec<PathBuf>, String> {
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
        if path.join("snapshot").join("game_state.json").exists() {
            dirs.push(path);
        }
    }
    dirs.sort();
    Ok(dirs)
}

/// Read `flags.json`, accepting both schemas: the newer `world`/`screen` pair
/// and the older `region`/`screen_region` (+ optional per-square `squares`).
/// A missing file (e.g. `issues/0020`) means "no flagged regions".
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
        regions.push(Region {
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

fn approval_fields(
    snapshot_dir: &Path,
    saved_text: &str,
) -> Result<(String, String, Option<Vec<Vec<Glyph>>>), String> {
    let Some(entry) = debug::latest_approval(snapshot_dir) else {
        return Ok((
            "unapproved".to_string(),
            "not yet human-approved".to_string(),
            None,
        ));
    };
    let saved_hash = debug::golden_screen_hash(saved_text);
    let approved_hash = entry
        .get("screen_hash")
        .and_then(|value| value.as_str())
        .unwrap_or("");
    let reviewer = entry
        .get("reviewer")
        .and_then(|value| value.as_str())
        .unwrap_or("unknown");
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
    if approved_hash == saved_hash {
        return Ok((
            format!("approved by {reviewer}"),
            format!("approved by {reviewer} on {approved_at}{note_suffix}"),
            None,
        ));
    }
    let saved_copy = entry
        .get("saved_copy")
        .and_then(|value| value.as_str())
        .unwrap_or("");
    let approved = if saved_copy.is_empty() {
        None
    } else {
        let path = snapshot_dir.join(saved_copy);
        let rows = debug::parse_screen_text_file(&path)?;
        Some(cells_to_buffer(&rows))
    };
    Ok((
        format!("CHANGED since {reviewer}"),
        format!(
            "changed since approval by {reviewer} on {approved_at}; last approved copy: {saved_copy}{note_suffix}"
        ),
        approved,
    ))
}

/// Load one capture: read its flags, parse the saved screen, and render the
/// current tree as "after". Cropping happens at draw time.
fn load_view(issue_dir: &Path) -> Result<IssueView, String> {
    let snapshot_dir = issue_dir.join("snapshot");
    let number = issue_dir
        .file_name()
        .and_then(|name| name.to_str())
        .map(str::to_owned)
        .unwrap_or_default();
    let solved = issue_dir
        .parent()
        .and_then(|parent| parent.file_name())
        .and_then(|name| name.to_str())
        == Some("solved");

    let regions = load_flags(&issue_dir.join("flags.json"))?;

    let saved_text = std::fs::read_to_string(snapshot_dir.join("screen.txt"))
        .map_err(|error| format!("could not read {}: {error}", snapshot_dir.join("screen.txt").display()))?;
    let before_rows = debug::parse_screen_text(&saved_text)?;
    let before = cells_to_buffer(&before_rows);
    let after = debug::render_snapshot_headless_buffer(&snapshot_dir)?;
    if before.len() != after.len() || before[0].len() != after[0].len() {
        return Err(format!(
            "{}: capture size {}x{} does not match the render {}x{}",
            issue_dir.display(),
            before.len(),
            before[0].len(),
            after.len(),
            after[0].len(),
        ));
    }
    let candidate = before;
    let (approval_state, approval_detail, approved) =
        approval_fields(&snapshot_dir, &saved_text)?;
    let approved_copy = debug::latest_approval(&snapshot_dir).and_then(|entry| {
        let saved_copy = entry.get("saved_copy").and_then(|v| v.as_str())?;
        if saved_copy.is_empty() {
            return None;
        }
        let path = snapshot_dir.join(saved_copy);
        let rows = debug::parse_screen_text_file(&path).ok()?;
        Some(cells_to_buffer(&rows))
    });
    let (reference, reference_is_approved) = if solved {
        match approved_copy.clone() {
            Some(copy) => (copy, true),
            None => (candidate.clone(), false),
        }
    } else {
        (candidate.clone(), false)
    };
    let before = reference;
    let matches_golden = before.iter().zip(after.iter()).all(|(a, b)| {
        a.iter()
            .zip(b.iter())
            .all(|(ga, gb)| glyphs_visibly_equal(ga, gb))
    });
    let golden_regions = debug::latest_approval(&snapshot_dir)
        .map(|entry| debug::approval_regions(&entry))
        .unwrap_or_default();
    let raw_human = std::fs::read_to_string(issue_dir.join("issue.md")).unwrap_or_default();
    let raw_analysis = std::fs::read_to_string(issue_dir.join("analysis.md")).unwrap_or_default();
    let document = format!(
        "Status: {}; {}; {}\nHuman approval: {}\n\n=== HUMAN NOTES (issue.md) ===\n{raw_human}{}",
        if solved { "SOLVED" } else { "OPEN" },
        if matches_golden {
            "current render matches saved golden"
        } else {
            "current render DIFFERS from saved golden"
        },
        approval_state,
        approval_detail,
        if raw_analysis.is_empty() {
            String::new()
        } else {
            format!("\n=== LLM ANALYSIS (analysis.md — not human-approved) ===\n{raw_analysis}")
        }
    );
    Ok(IssueView {
        number,
        issue_dir: issue_dir.to_path_buf(),
        solved,
        before,
        after,
        matches_golden,
        approval_state,
        approval_detail,
        approved,
        regions,
        golden_regions,
        candidate: if solved {
            Some(candidate)
        } else {
            None
        },
        reference_is_approved,
        document,
    })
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

/// Build the three cropped panes: `before` (clean capture), `before-marked`
/// (capture with the flagged regions tinted), and `after` (clean current
/// render). Only the marked pane carries the region tint, so `before` and
/// `after` can be compared directly.
fn golden_region_tint(region: &debug::GoldenRegion) -> (RGB8, usize) {
    match region.status.as_str() {
        "good" => (RGB8::new(60, 220, 90), 1),
        "bad" => (RGB8::new(255, 80, 60), 2),
        "ignore" => (RGB8::new(140, 140, 140), 1),
        _ => (FLAG_TINT, 3),
    }
}

fn in_golden_region(regions: &[debug::GoldenRegion], cx: usize, cy: usize) -> Option<(RGB8, usize)> {
    let sx = (cx / 2) as i32;
    let sy = cy as i32;
    regions
        .iter()
        .rev()
        .find(|region| {
            sx >= region.bounds[0]
                && sx <= region.bounds[2]
                && sy >= region.bounds[1]
                && sy <= region.bounds[3]
        })
        .map(golden_region_tint)
}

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
                    if strength > 0 {
                        glyph = tint_glyph(glyph, color, 0.35 * strength as f32);
                    }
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

fn build_overlay_pane(
    source: &[Vec<Glyph>],
    crop: &Crop,
    flags: &[Region],
    golden_regions: &[debug::GoldenRegion],
    overlay_on: bool,
    selected: Option<usize>,
) -> Vec<Vec<Glyph>> {
    let width = crop.width();
    let height = crop.height();
    let mut pane = vec![vec![blank_glyph(); height]; width];
    for cx in crop.x0..crop.x1 {
        for cy in crop.y0..crop.y1 {
            let mut glyph = source[cx][cy];
            if overlay_on {
                if let Some(region) = golden_regions.iter().enumerate().rev().find(|(_, region)| {
                    let sx = (cx / 2) as i32;
                    let sy = cy as i32;
                    sx >= region.bounds[0]
                        && sx <= region.bounds[2]
                        && sy >= region.bounds[1]
                        && sy <= region.bounds[3]
                }) {
                    let (index, region) = region;
                    let (color, strength) = if selected == Some(index) {
                        (RGB8::new(255, 220, 40), 2)
                    } else {
                        golden_region_tint(region)
                    };
                    glyph = tint_glyph(glyph, color, 0.3 * strength as f32);
                } else if in_region(flags, cx, cy) {
                    glyph = tint_glyph(glyph, FLAG_TINT, FLAG_STRENGTH);
                }
            }
            pane[cx - crop.x0][cy - crop.y0] = glyph;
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

/// Diff pane: current render with changed characters highlighted in
/// red/magenta so the changed area reads at a glance.
fn build_diff_pane(
    before: &[Vec<Glyph>],
    after: &[Vec<Glyph>],
    crop: &Crop,
) -> Vec<Vec<Glyph>> {
    let width = crop.width();
    let height = crop.height();
    let mut pane = vec![vec![blank_glyph(); height]; width];
    for cx in crop.x0..crop.x1 {
        for cy in crop.y0..crop.y1 {
            let glyph = after[cx][cy];
            pane[cx - crop.x0][cy - crop.y0] = if !glyphs_visibly_equal(&before[cx][cy], &glyph) {
                tint_glyph(glyph, RGB8::new(255, 40, 90), 0.55)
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

/// Append the note to `issue.md` unless it is empty or the file is absent.
/// Returns the outcome; the file is left untouched when skipped.
fn save_note(issue_dir: &Path, number: &str, text: &str) -> Result<NoteOutcome, String> {
    let path = issue_dir.join("issue.md");
    let trimmed = text.trim_end();
    if trimmed.trim().is_empty() || !path.exists() {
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
    std::fs::write(&path, contents)
        .map_err(|error| format!("could not write {}: {error}", path.display()))?;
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
    Save,
    Cancel,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ReviewMode {
    Open,
    Golden,
}

#[derive(Clone, Copy, PartialEq, Eq)]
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

struct PaneGeometry {
    origin: (u16, u16),
    crop: Crop,
    width: usize,
    height: usize,
}

struct ReviewApp {
    views: Vec<IssueView>,
    index: usize,
    editor: TextBuffer,
    /// Scroll offset (lines) of the re-flowed issue document.
    document_scroll: usize,
    show_approved: bool,
    rebless_armed: bool,
    message: Option<String>,
    message_level: MessageLevel,
    term_width: u16,
    term_height: u16,
    last: HashMap<(u16, u16), Glyph>,
    dirty: bool,
    mode: ReviewMode,
    focus: Focus,
    selected_golden_region: Option<usize>,
    drag_anchor: Option<(i32, i32)>,
    drag_current: Option<(i32, i32)>,
    after_pane: Option<PaneGeometry>,
    overlay_on: bool,
    dirty_regions: bool,
    quit_armed: bool,
    save_armed: bool,
}

impl ReviewApp {
    fn new_with_mode(views: Vec<IssueView>, mode: ReviewMode) -> Self {
        let (term_width, term_height) = terminal_size().unwrap_or((120, 40));
        ReviewApp {
            views,
            index: 0,
            editor: TextBuffer::new(),
            document_scroll: 0,
            show_approved: false,
            rebless_armed: false,
            message: None,
            message_level: MessageLevel::Info,
            term_width,
            term_height,
            last: HashMap::new(),
            dirty: true,
            mode,
            focus: if mode == ReviewMode::Golden { Focus::Image } else { Focus::Editor },
            selected_golden_region: None,
            drag_anchor: None,
            drag_current: None,
            after_pane: None,
            overlay_on: true,
            dirty_regions: false,
            quit_armed: false,
            save_armed: false,
        }
    }

    fn new(views: Vec<IssueView>) -> Self {
        Self::new_with_mode(views, ReviewMode::Open)
    }

    fn new_golden(views: Vec<IssueView>) -> Self {
        Self::new_with_mode(views, ReviewMode::Golden)
    }

    fn current(&self) -> &IssueView {
        &self.views[self.index]
    }

    /// Move to the next issue; `false` when the queue is exhausted.
    fn advance(&mut self) -> bool {
        self.index += 1;
        self.editor = TextBuffer::new();
        self.document_scroll = 0;
        self.show_approved = false;
        self.rebless_armed = false;
        self.message = None;
        self.message_level = MessageLevel::Info;
        self.selected_golden_region = None;
        self.drag_anchor = None;
        self.drag_current = None;
        self.after_pane = None;
        self.overlay_on = true;
        self.dirty_regions = false;
        self.quit_armed = false;
        self.save_armed = false;
        self.last.clear();
        self.dirty = true;
        self.index < self.views.len()
    }

    fn refresh_approval(&mut self) {
        let issue_dir = self.current().issue_dir.clone();
        let snapshot_dir = issue_dir.join("snapshot");
        let Ok(saved_text) = std::fs::read_to_string(snapshot_dir.join("screen.txt")) else {
            return;
        };
        if let Ok((state, detail, approved)) = approval_fields(&snapshot_dir, &saved_text) {
            let view = &mut self.views[self.index];
            view.approval_state = state;
            view.approval_detail = detail;
            view.approved = approved;
            view.golden_regions = debug::latest_approval(&snapshot_dir)
                .map(|entry| debug::approval_regions(&entry))
                .unwrap_or_default();
            if view.approved.is_none() {
                self.show_approved = false;
            }
        }
    }

    fn approve_current(&mut self) -> bool {
        if !self.current().solved {
            self.notify("approval is only available for solved goldens", MessageLevel::Warning);
            return false;
        }
        let issue_dir = self.current().issue_dir.clone();
        let snapshot_dir = issue_dir.join("snapshot");
        let regions = self.current().golden_regions.clone();
        let reviewer = std::env::var("USER")
            .or_else(|_| std::env::var("USERNAME"))
            .unwrap_or_else(|_| "human".to_string());
        let result = debug::bless_snapshot(&snapshot_dir).and_then(|_| {
            debug::approve_snapshot_with_regions(&snapshot_dir, &reviewer, "", &regions)
        });
        match result {
            Ok(_) => {
                let view = &mut self.views[self.index];
                view.before = view.after.clone();
                view.matches_golden = true;
                view.reference_is_approved = true;
                view.candidate = Some(view.after.clone());
                self.dirty_regions = false;
                self.refresh_approval();
                let state = self.current().approval_state.clone();
                self.notify(
                    format!("approved current render as golden; approval: {state}"),
                    MessageLevel::Success,
                );
                true
            }
            Err(error) => {
                self.notify(format!("approval failed: {error}"), MessageLevel::Error);
                false
            }
        }
    }

    fn changed_cell_count(&self) -> usize {
        let view = self.current();
        let reference = if self.show_approved {
            if view.solved {
                view.candidate.as_ref().unwrap_or(&view.before)
            } else {
                view.approved.as_ref().unwrap_or(&view.before)
            }
        } else {
            &view.before
        };
        diff_pane_count(reference, &view.after)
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
        self.current().golden_regions.iter().rposition(|region| {
            sx >= region.bounds[0]
                && sx <= region.bounds[2]
                && sy >= region.bounds[1]
                && sy <= region.bounds[3]
        })
    }

    fn handle_golden_mouse(&mut self, me: termion::event::MouseEvent) -> Action {
        use termion::event::{MouseButton, MouseEvent};
        match me {
            MouseEvent::Press(MouseButton::Left, x, y) => {
                let Some((sx, sy)) = self.pane_screen_square(x, y) else {
                    return Action::None;
                };
                if let Some(index) = self.golden_region_at(sx, sy) {
                    self.selected_golden_region = Some(index);
                    self.drag_anchor = None;
                    let region = &self.current().golden_regions[index];
                    self.message = Some(format!(
                        "selected region #{} {} [{},{},{},{}]",
                        index + 1,
                        region.status,
                        region.bounds[0],
                        region.bounds[1],
                        region.bounds[2],
                        region.bounds[3]
                    ));
                } else {
                    self.drag_anchor = Some((sx, sy));
                    self.drag_current = Some((sx, sy));
                    self.selected_golden_region = None;
                }
                Action::Redraw
            }
            MouseEvent::Hold(x, y) => {
                if self.drag_anchor.is_some() {
                    if let Some((sx, sy)) = self.pane_screen_square(x, y) {
                        self.drag_current = Some((sx, sy));
                        return Action::Redraw;
                    }
                }
                Action::None
            }
            MouseEvent::Release(x, y) => {
                if let Some(anchor) = self.drag_anchor.take() {
                    let current = self
                        .pane_screen_square(x, y)
                        .or(self.drag_current)
                        .unwrap_or(anchor);
                    self.drag_current = None;
                    let bounds = [
                        anchor.0.min(current.0),
                        anchor.1.min(current.1),
                        anchor.0.max(current.0),
                        anchor.1.max(current.1),
                    ];
                    let view = &mut self.views[self.index];
                    view.golden_regions.push(debug::GoldenRegion {
                        bounds,
                        status: "bad".to_string(),
                        note: None,
                        linked_issue: None,
                        reason: None,
                    });
                    self.selected_golden_region = Some(view.golden_regions.len() - 1);
                    self.dirty_regions = true;
                    self.message = Some(format!(
                        "new bad region #{}, bounds {bounds:?}; g=good b=bad i=ignore x=remove",
                        view.golden_regions.len()
                    ));
                    return Action::Redraw;
                }
                Action::None
            }
            MouseEvent::Press(MouseButton::Right, x, y) => {
                if let Some((sx, sy)) = self.pane_screen_square(x, y) {
                    if let Some(index) = self.golden_region_at(sx, sy) {
                        self.current_mut().golden_regions.remove(index);
                        self.selected_golden_region = None;
                        self.dirty_regions = true;
                        self.message = Some("removed region".to_string());
                        return Action::Redraw;
                    }
                }
                Action::None
            }
            _ => Action::None,
        }
    }

    fn notify(&mut self, text: impl Into<String>, level: MessageLevel) {
        self.message = Some(text.into());
        self.message_level = level;
    }

    fn current_mut(&mut self) -> &mut IssueView {
        &mut self.views[self.index]
    }

    fn set_selected_region_status(&mut self, status: &str) -> Action {
        let Some(index) = self.selected_golden_region else {
            self.message = Some("no region selected (drag on the image to create one)".to_string());
            return Action::Redraw;
        };
        if let Some(region) = self.current_mut().golden_regions.get_mut(index) {
            if region.status != status {
                region.status = status.to_string();
                self.dirty_regions = true;
            }
            self.message = Some(format!("region #{} marked {status}", index + 1));
        }
        Action::Redraw
    }

    fn editor_rect(&self) -> Rect {
        let height = (self.term_height / 3).clamp(4, 12);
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

    fn scroll_document(&mut self, pages: i32) {
        let page = (self.term_height as i32 / 2).max(1);
        let next = self.document_scroll as i32 + pages * page;
        self.document_scroll = next.max(0) as usize;
    }

    fn handle_event(&mut self, event: Event) -> Action {
        // Any event may change what is drawn; the caller redraws on `Redraw`,
        // and `advance` sets `dirty` itself.
        self.dirty = true;
        // Transient notifications clear on the next unrelated input; modal
        // confirmation prompts remain until their armed key is pressed again.
        if !matches!(event, Event::Key(Key::Ctrl('g'))) {
            self.rebless_armed = false;
        }
        if !matches!(event, Event::Key(Key::Ctrl('p')) | Event::Key(Key::Ctrl('c')) | Event::Key(Key::Esc)) {
            self.quit_armed = false;
        }
        if !matches!(event, Event::Key(Key::Ctrl('s'))) {
            self.save_armed = false;
        }
        if !matches!(
            event,
            Event::Key(Key::Ctrl('g'))
                | Event::Key(Key::Ctrl('s'))
                | Event::Key(Key::Ctrl('p'))
                | Event::Key(Key::Ctrl('c'))
                | Event::Key(Key::Esc)
        ) {
            self.message = None;
            self.message_level = MessageLevel::Info;
        }
        if self.mode == ReviewMode::Golden {
            if let Event::Mouse(me) = &event {
                let inside_image = match me {
                    termion::event::MouseEvent::Press(_, x, y)
                    | termion::event::MouseEvent::Hold(x, y)
                    | termion::event::MouseEvent::Release(x, y) => {
                        self.pane_screen_square(*x, *y).is_some()
                    }
                    _ => false,
                };
                if inside_image {
                    self.focus = Focus::Image;
                }
                if self.focus == Focus::Image {
                    return self.handle_golden_mouse(*me);
                }
            }
        }
        match event {
            Event::Key(Key::Ctrl('p'))
            | Event::Key(Key::Ctrl('c'))
            | Event::Key(Key::Esc) => {
                if self.mode == ReviewMode::Golden && self.dirty_regions && !self.quit_armed {
                    self.quit_armed = true;
                    self.notify(
                        "unsaved region edits; press again to discard and quit, or Ctrl+G to approve",
                        MessageLevel::Warning,
                    );
                    Action::Redraw
                } else {
                    Action::Cancel
                }
            }
            Event::Key(Key::Ctrl('s')) => {
                if self.mode == ReviewMode::Golden && self.dirty_regions && !self.save_armed {
                    self.save_armed = true;
                    self.notify(
                        "unsaved region edits; press Ctrl+S again to discard regions and advance",
                        MessageLevel::Warning,
                    );
                    Action::Redraw
                } else {
                    Action::Save
                }
            }
            Event::Key(Key::Char('m'))
                if self.focus == Focus::Image || (self.mode == ReviewMode::Golden && self.focus == Focus::Image) =>
            {
                self.overlay_on = !self.overlay_on;
                self.message = Some(format!(
                    "overlay {}",
                    if self.overlay_on { "on" } else { "off" }
                ));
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
                        Focus::Image => "focus: image/regions (drag=create, g/b/i=status, x=remove)",
                    },
                    MessageLevel::Info,
                );
                Action::Redraw
            }
            Event::Key(Key::Char('g')) if self.mode == ReviewMode::Golden && self.focus == Focus::Image => {
                self.set_selected_region_status("good")
            }
            Event::Key(Key::Char('b')) if self.mode == ReviewMode::Golden && self.focus == Focus::Image => {
                self.set_selected_region_status("bad")
            }
            Event::Key(Key::Char('i')) if self.mode == ReviewMode::Golden && self.focus == Focus::Image => {
                self.set_selected_region_status("ignore")
            }
            Event::Key(Key::Char('x')) | Event::Key(Key::Backspace) | Event::Key(Key::Delete)
                if self.mode == ReviewMode::Golden && self.focus == Focus::Image =>
            {
                if let Some(index) = self.selected_golden_region.take() {
                    if index < self.current().golden_regions.len() {
                        self.current_mut().golden_regions.remove(index);
                        self.dirty_regions = true;
                        self.message = Some("removed region".to_string());
                    }
                } else {
                    self.message = Some("no region selected".to_string());
                }
                Action::Redraw
            }
            Event::Key(Key::Ctrl('g')) => {
                if !self.current().solved {
                    self.rebless_armed = false;
                    self.message =
                        Some("approval is only available for solved goldens".to_string());
                } else if self.rebless_armed {
                    self.rebless_armed = false;
                    if self.approve_current()
                        && self.mode == ReviewMode::Golden
                        && self.index + 1 < self.views.len()
                    {
                        self.advance();
                        self.notify(
                            "approved previous fixture as golden",
                            MessageLevel::Success,
                        );
                    }
                } else {
                    self.rebless_armed = true;
                    let view = self.current();
                    let bad = view.golden_regions.iter().filter(|r| r.status == "bad").count();
                    let unlinked = view.golden_regions.iter().filter(|r| r.status == "bad" && r.linked_issue.is_none()).count();
                    let ignore = view.golden_regions.iter().filter(|r| r.status == "ignore").count();
                    let changed = self.changed_cell_count();
                    self.message = Some(format!(
                        "Approve current? {changed} changed cells; {bad} bad ({unlinked} unlinked), {ignore} ignore. Press Ctrl+G again to confirm"
                    ));
                }
                Action::Redraw
            }
            Event::Key(Key::Ctrl('r')) => {
                let view = self.current();
                let can_toggle = if view.solved {
                    view.candidate.as_ref().is_some_and(|candidate| {
                        diff_pane_count(&view.before, candidate) > 0
                    }) || view.approved.is_some()
                } else {
                    view.approved.is_some()
                };
                if can_toggle {
                    self.show_approved = !self.show_approved;
                    self.notify(
                        if self.show_approved {
                            "reference: alternate/candidate"
                        } else {
                            "reference: approved/capture"
                        },
                        MessageLevel::Info,
                    );
                } else {
                    self.notify(
                        "no alternate reference differs from this reference",
                        MessageLevel::Warning,
                    );
                }
                Action::Redraw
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
                let inner_width = self.editor_rect().inner().width as usize;
                if review_ui::edit_buffer_with_width(&mut self.editor, &other, Some(inner_width)) {
                    Action::Redraw
                } else {
                    Action::None
                }
            }
        }
    }

    fn draw(&mut self, out: &mut impl Write) -> Result<(), String> {
        if !self.dirty {
            return Ok(());
        }
        self.dirty = false;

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

        // The crop depends on the terminal size, so the panes are built here.
        let view = self.current();
        let show_approved = self.show_approved
            && if view.solved {
                view.candidate.is_some()
            } else {
                view.approved.is_some()
            };
        let active_reference = if show_approved {
            if view.solved {
                view.candidate.as_ref().expect("candidate checked above")
            } else {
                view.approved.as_ref().expect("approved checked above")
            }
        } else {
            &view.before
        };
        let frame_width = active_reference.len();
        let frame_height = active_reference.first().map_or(0, Vec::len);
        let region_cols = left_width as usize;
        let rows = editor_rect.y.saturating_sub(2) as usize;
        let diff_count = diff_pane_count(active_reference, &view.after);
        let show_diff = diff_count > 0;
        let reference_name = if view.solved {
            if view.reference_is_approved {
                "approved"
            } else {
                "unapproved candidate"
            }
        } else {
            "capture"
        };
        // A candidate pane is only useful when the committed screen.txt differs
        // from both the approved reference and the current render.
        let candidate_pane = if view.solved && view.reference_is_approved {
            view.candidate.as_ref().and_then(|candidate| {
                let candidate_diff = diff_pane_count(active_reference, candidate);
                let same_as_current = diff_pane_count(&view.after, candidate) == 0;
                (candidate_diff > 0 && !same_as_current).then(|| (candidate_diff, candidate))
            })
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
            focus_rect(&view.regions),
        );
        // The crop may be smaller than the requested layout pane when the
        // frame itself is smaller; use the actual cropped dimensions.
        let pane_width = crop.width();
        let pane_height = crop.height();
        let mut panes: Vec<(String, Vec<Vec<Glyph>>)> = Vec::new();
        let mut current_pane_index = 0usize;
        if !show_diff {
            let label = format!("{reference_name} = current");
            panes.push((
                label,
                build_overlay_pane(
                    &view.after,
                    &crop,
                    &view.regions,
                    &view.golden_regions,
                    self.overlay_on,
                    self.selected_golden_region,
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
                    ),
                ));
            }
        } else {
            panes.push((
                reference_name.to_string(),
                build_overlay_pane(
                    active_reference,
                    &crop,
                    &view.regions,
                    &view.golden_regions,
                    self.overlay_on,
                    self.selected_golden_region,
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
                ),
            ));
            panes.push((
                format!("diff vs {reference_name} ({diff_count})"),
                build_diff_pane(active_reference, &view.after, &crop),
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
        self.after_pane = Some(PaneGeometry {
            origin: origins[current_pane_index],
            crop,
            width: pane_width,
            height: pane_height,
        });

        for (index, ((label, pane), origin)) in panes.iter().zip(origins.iter()).enumerate() {
            self.put_pane_label(&mut cells, label, *origin, left_width, editor_rect.y);
            self.put_pane(
                &mut cells,
                pane,
                *origin,
                pane_width,
                pane_height,
                left_width,
                editor_rect.y,
            );
            let _ = index;
        }
        // Separator borders between panes.
        let sep_fg = DOC_BORDER;
        let sep_bg = RGB8::new(8, 8, 16);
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

        if let Some(rect) = document_rect {
            self.draw_document(&mut cells, rect);
        }

        let editor_label = if self.focus == Focus::Editor {
            " note [editing] (Tab image, Ctrl+S save) "
        } else {
            " note (Tab to edit) "
        };
        review_ui::draw_editor_pane(
            &mut cells,
            editor_rect,
            &self.editor,
            editor_label,
            EDITOR_COLORS,
        );
        let selected_detail = self.selected_golden_region.and_then(|index| {
            self.current().golden_regions.get(index).map(|region| {
                format!(
                    "region #{} {} [{},{},{},{}]{} note={}",
                    index + 1,
                    region.status,
                    region.bounds[0],
                    region.bounds[1],
                    region.bounds[2],
                    region.bounds[3],
                    region
                        .linked_issue
                        .as_ref()
                        .map(|issue| format!(" issue={issue}"))
                        .unwrap_or_else(|| " issue=unlinked".to_string()),
                    region.note.as_deref().unwrap_or(""),
                )
            })
        });
        let notification = self.message.clone().or(selected_detail).unwrap_or_default();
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
        let controls = if self.mode == ReviewMode::Golden {
            match self.focus {
                Focus::Image => {
                    " drag:region  g/b/i:status  x:remove  m:overlay  Tab:note  Ctrl+G:approve  Ctrl+R:ref/cand  Ctrl+P:quit"
                }
                Focus::Editor => {
                    " type:note  Tab:image  Ctrl+S:save&next  Ctrl+G:approve  Ctrl+R:ref/cand  Ctrl+P:quit"
                }
            }
        } else {
            match self.focus {
                Focus::Image => {
                    " m:overlay  Tab:note  PgUp/PgDn:doc  Ctrl+S:save&next  Ctrl+P:quit"
                }
                Focus::Editor => {
                    " type:note  Tab:image  Ctrl+S:save&next  PgUp/PgDn:doc  Ctrl+P:quit"
                }
            }
        };
        self.put_line(
            &mut cells,
            self.term_height - 1,
            &format!(" {controls}"),
            HELP_FG,
            HELP_BG,
        );

        for (&cell, &glyph) in &cells {
            if self.last.get(&cell) != Some(&glyph) {
                let _ = write!(out, "{}{}", Goto(cell.0 + 1, cell.1 + 1), glyph);
            }
        }
        self.last = cells;
        out.flush().map_err(|error| error.to_string())
    }

    /// Draw the re-flowed issue document in a bordered, scrollable pane.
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
        for (i, character) in " issue.md ".chars().enumerate() {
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
        let reference = if self.show_approved {
            if view.solved { "candidate" } else { "last-approved" }
        } else if view.solved {
            if view.reference_is_approved {
                "approved"
            } else {
                "unapproved candidate"
            }
        } else {
            "capture"
        };
        let reference_buffer = if self.show_approved {
            if view.solved {
                view.candidate.as_ref().unwrap_or(&view.before)
            } else {
                view.approved.as_ref().unwrap_or(&view.before)
            }
        } else {
            &view.before
        };
        let diff = diff_pane_count(reference_buffer, &view.after);
        let candidate_delta = if view.solved && view.reference_is_approved {
            view.candidate
                .as_ref()
                .map(|candidate| diff_pane_count(reference_buffer, candidate))
                .unwrap_or(0)
        } else {
            0
        };
        let good = view.golden_regions.iter().filter(|r| r.status == "good").count();
        let bad = view.golden_regions.iter().filter(|r| r.status == "bad").count();
        let unlinked = view
            .golden_regions
            .iter()
            .filter(|r| r.status == "bad" && r.linked_issue.is_none())
            .count();
        let ignore = view.golden_regions.iter().filter(|r| r.status == "ignore").count();
        let status = format!(
            "{} | ref={reference} | {} | candidate Δ{candidate_delta} | focus:{} | {} | regions g{good} b{bad} u{unlinked} i{ignore} | overlay:{} | {}",
            if view.solved { "SOLVED" } else { "OPEN" },
            if diff == 0 {
                "current matches reference".to_string()
            } else {
                format!("current differs by {diff}")
            },
            if self.focus == Focus::Image { "image" } else { "note" },
            view.approval_state,
            if self.overlay_on { "on" } else { "off" },
            if self.dirty_regions { "DIRTY" } else { "clean" },
        );
        format!("Issue {}{position} [{status}]", view.number)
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
        right: u16,
        bottom: u16,
    ) {
        let row = origin.1.saturating_sub(1);
        if row >= bottom {
            return;
        }
        for (i, character) in label.chars().enumerate() {
            let x = origin.0 + i as u16;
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
            Action::Save => {
                let issue_dir = app.current().issue_dir.clone();
                let number = app.current().number.clone();
                outcomes.push(save_note(&issue_dir, &number, &app.editor.text())?);
                if !app.advance() {
                    return Ok(outcomes);
                }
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
        let mut app = ReviewApp {
            views: Vec::new(),
            index: 0,
            editor: TextBuffer::new(),
            document_scroll: 0,
            show_approved: false,
            rebless_armed: false,
            message: None,
            message_level: MessageLevel::Info,
            term_width: 80,
            term_height: 24,
            last: HashMap::new(),
            dirty: false,
            mode: ReviewMode::Open,
            focus: Focus::Editor,
            selected_golden_region: None,
            drag_anchor: None,
            drag_current: None,
            after_pane: None,
            overlay_on: true,
            dirty_regions: false,
            quit_armed: false,
            save_armed: false,
        };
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
    }

    fn dummy_view(dir: &Path, solved: bool) -> IssueView {
        let glyphs = vec![vec![blank_glyph(); 2]; 2];
        IssueView {
            number: "0001".to_string(),
            issue_dir: dir.to_path_buf(),
            solved,
            before: glyphs.clone(),
            after: glyphs,
            matches_golden: true,
            approval_state: "unapproved".to_string(),
            approval_detail: "not yet human-approved".to_string(),
            approved: None,
            regions: Vec::new(),
            golden_regions: Vec::new(),
            candidate: None,
            reference_is_approved: false,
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
        app.handle_event(Event::Mouse(MouseEvent::Hold(7, 5)));
        app.handle_event(Event::Mouse(MouseEvent::Release(7, 5)));
        assert_eq!(app.views[0].golden_regions.len(), 1);
        assert_eq!(app.views[0].golden_regions[0].bounds, [1, 1, 3, 2]);
        assert_eq!(app.views[0].golden_regions[0].status, "bad");
        app.handle_event(Event::Key(Key::Char('g')));
        assert_eq!(app.views[0].golden_regions[0].status, "good");
        app.handle_event(Event::Key(Key::Char('x')));
        assert!(app.views[0].golden_regions.is_empty());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn ctrl_g_arms_rebless_only_for_solved_and_ctrl_r_toggles_approved() {
        let dir = temp_dir("keys");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        assert!(matches!(
            app.handle_event(Event::Key(Key::Ctrl('g'))),
            Action::Redraw
        ));
        assert!(!app.rebless_armed);
        assert!(app.message.as_deref().unwrap_or("").contains("only available"));

        app.views[0].solved = true;
        app.handle_event(Event::Key(Key::Ctrl('g')));
        assert!(app.rebless_armed);
        assert!(app.message.as_deref().unwrap_or("").contains("Ctrl+G again"));

        let glyphs = vec![vec![blank_glyph(); 2]; 2];
        app.views[0].approved = Some(glyphs);
        app.handle_event(Event::Key(Key::Ctrl('r')));
        assert!(app.show_approved);
        app.handle_event(Event::Key(Key::Ctrl('r')));
        assert!(!app.show_approved);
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
            resolve_issue_dir("53", &base).unwrap(),
            base.join("0053").canonicalize().unwrap()
        );
        assert_eq!(
            resolve_issue_dir("30", &base).unwrap(),
            base.join("solved/0030").canonicalize().unwrap()
        );
        assert_eq!(
            resolve_issue_dir("0044", &base).unwrap(),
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
        std::fs::write(dir.join("issue.md"), "# Issue 0042\n\noriginal body\n").unwrap();
        let outcome = save_note(&dir, "0042", "  still wrong on the east side  ").unwrap();
        let text = std::fs::read_to_string(dir.join("issue.md")).unwrap();
        std::fs::remove_dir_all(&dir).ok();
        assert!(text.contains("original body"));
        assert!(text.contains("## Appended note ("));
        assert!(text.contains("still wrong on the east side"));
        assert!(matches!(outcome, NoteOutcome::Appended { .. }));
    }

    #[test]
    fn empty_note_is_skipped_and_leaves_the_file_untouched() {
        let dir = temp_dir("skip");
        let path = dir.join("issue.md");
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
}

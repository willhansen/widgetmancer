//! Named, human-reviewable UI state snapshots for `snapshot_review`.
//!
//! Each state is a deterministic synthetic `ReviewApp` rendered through the
//! normal draw path. `verify` compares checked-in plain-text screens to the
//! current render; `bless` writes updated screens and records human approval
//! metadata so reviewers can inspect layout, copy, and focus without needing a
//! real fixture tree.

use std::collections::BTreeMap;
use std::io::Write;
use std::path::{Path, PathBuf};
use std::time::{SystemTime, UNIX_EPOCH};

use game::game::snapshot::debug;
use game::review_ui::{blank_glyph, TextBuffer};
use rgb::RGB8;
use serde::{Deserialize, Serialize};
use terminal_rendering::glyph::Glyph;

use super::*;

pub(crate) const DEFAULT_DIR: &str = "crates/game/tests/ui_states";

pub(crate) struct UiStateDef {
    pub(crate) name: &'static str,
    pub(crate) width: u16,
    pub(crate) height: u16,
    pub(crate) description: &'static str,
}

pub(crate) const UI_STATES: &[UiStateDef] = &[
    UiStateDef {
        name: "image-focus-clean",
        width: 120,
        height: 34,
        description: "approved snapshot in image focus, clean reference equals current",
    },
    UiStateDef {
        name: "note-editor-dirty",
        width: 120,
        height: 34,
        description: "human notes sidebar pane focused/expanded with unsaved typed text; image stays full color",
    },
    UiStateDef {
        name: "regions-selected",
        width: 120,
        height: 34,
        description: "numbered regions with the regions pane focused/expanded and region selected",
    },
    UiStateDef {
        name: "region-drag-preview",
        width: 120,
        height: 34,
        description: "active drag creating a region with live preview",
    },
    UiStateDef {
        name: "save-confirmation",
        width: 120,
        height: 34,
        description: "persistent save confirmation in the status row",
    },
    UiStateDef {
        name: "quit-prompt",
        width: 120,
        height: 34,
        description: "quit confirmation for unsaved in-memory edits",
    },
    UiStateDef {
        name: "approve-prompt",
        width: 120,
        height: 34,
        description: "approval confirmation modal with y/n/Esc choices",
    },
    UiStateDef {
        name: "narrow-80-controls",
        width: 80,
        height: 24,
        description: "80-column layout with contextual hints, sidebar panes, and no permanent full key list",
    },
    UiStateDef {
        name: "no-diff-confused",
        width: 120,
        height: 34,
        description: "snapshot with no visual difference, no notes/analysis, and next-step guidance",
    },
    UiStateDef {
        name: "long-notes-no-regions",
        width: 120,
        height: 34,
        description: "long persisted human description in the editable sidebar notes pane, no regions",
    },
    UiStateDef {
        name: "regions-recreate-two",
        width: 120,
        height: 34,
        description: "two newly recreated regions with dirty state",
    },
    UiStateDef {
        name: "region-delete",
        width: 120,
        height: 34,
        description: "bad region removed with undoable dirty state and feedback",
    },
    UiStateDef {
        name: "narrow-long-context",
        width: 80,
        height: 24,
        description: "narrow terminal with sidebar open and long human notes in the notes pane",
    },
    UiStateDef {
        name: "help-panel",
        width: 100,
        height: 30,
        description: "plain grouped key/mouse help panel opened with ?",
    },
    UiStateDef {
        name: "queue-status-colors",
        width: 120,
        height: 34,
        description: "queue rows with color-coded approval statuses, changed character counts, and an unhydrated ? row",
    },
];

fn state_def(name: &str) -> Option<&'static UiStateDef> {
    UI_STATES.iter().find(|state| state.name == name)
}

fn pattern_frame() -> Vec<Vec<Glyph>> {
    let width = 60usize;
    let height = 18usize;
    let mut frame = vec![vec![blank_glyph(); height]; width];
    for x in 0..width {
        for y in 0..height {
            let edge = x == 0 || y == 0 || x + 1 == width || y + 1 == height;
            let glyph = if edge {
                Glyph::new('#', RGB8::new(150, 170, 220), RGB8::new(18, 22, 38))
            } else if (x + y) % 17 == 0 {
                Glyph::new('+', RGB8::new(245, 205, 110), RGB8::new(24, 30, 48))
            } else if (x * 3 + y * 5) % 11 == 0 {
                Glyph::new('*', RGB8::new(140, 225, 170), RGB8::new(20, 34, 36))
            } else if (x * 7 + y) % 13 == 0 {
                Glyph::new('.', RGB8::new(170, 180, 200), RGB8::new(22, 24, 38))
            } else {
                Glyph::new(' ', RGB8::new(210, 214, 226), RGB8::new(14, 16, 26))
            };
            frame[x][y] = glyph;
        }
    }
    frame
}

fn diff_frame() -> Vec<Vec<Glyph>> {
    let mut frame = pattern_frame();
    for x in 18..30 {
        for y in 4..9 {
            frame[x][y] = Glyph::new('X', RGB8::new(255, 120, 100), RGB8::new(60, 18, 24));
        }
    }
    frame
}

fn diff_frame_with(changed_chars: usize) -> Vec<Vec<Glyph>> {
    let mut frame = pattern_frame();
    let mut changed = 0;
    for x in 18..54 {
        for y in 4..16 {
            if changed >= changed_chars {
                return frame;
            }
            frame[x][y] = Glyph::new('X', RGB8::new(255, 120, 100), RGB8::new(60, 18, 24));
            changed += 1;
        }
    }
    frame
}

fn synthetic_view(number: &str, solved: bool, diff: bool) -> SnapshotView {
    let reference = pattern_frame();
    let after = if diff { diff_frame() } else { reference.clone() };
    let approval = if solved {
        ApprovalInfo {
            state: ApprovalState::Approved,
            regions: Vec::new(),
            archived: Some(reference.clone()),
            max_region_number: 0,
        }
    } else {
        ApprovalInfo::default()
    };
    let mut view = SnapshotView {
        number: number.to_string(),
        snapshot_root: PathBuf::from(format!("/tmp/snapshot_review_ui/{number}")),
        kind: SnapshotKind::Game,
        in_memory: false,
        game_state_text: None,
        input_history_text: None,
        candidate: reference,
        after,
        has_persisted_note: false,
        golden_regions: Vec::new(),
        golden_regions_baseline: Vec::new(),
        next_golden_region_number: 1,
        undo_stack: Vec::new(),
        approval,
        analysis: String::new(),
        state_revision: 0,
        hydrated: true,
        hydration_error: None,
    };
    refresh_view_document(&mut view);
    view
}

fn base_app(width: u16, height: u16, two_views: bool) -> ReviewApp {
    let mut views = vec![synthetic_view("9001", true, false)];
    if two_views {
        let second = synthetic_view("9002", false, false);
        views.push(second);
    }
    let mut app = ReviewApp::new_with_mode(views, ReviewMode::Golden, None, true);
    app.term_width = width;
    app.term_height = height;
    app.focus = Focus::Image;
    app.dirty = true;
    app
}

fn build_app(name: &str) -> Result<ReviewApp, String> {
    let def = state_def(name).ok_or_else(|| {
        format!(
            "unknown UI state '{name}' (valid: {})",
            UI_STATES
                .iter()
                .map(|state| state.name)
                .collect::<Vec<_>>()
                .join(", ")
        )
    })?;
    let mut app = match name {
        "image-focus-clean" => base_app(def.width, def.height, false),
        "note-editor-dirty" => {
            let mut app = base_app(def.width, def.height, false);
            app.focus = Focus::Editor;
            app.active.note = TextBuffer::from_text(
                "Portal edge still shows stale star.\nNext: compare with 0004.",
            );
            app.active.note_baseline.clear();
            app
        }
        "help-panel" => {
            let mut app = base_app(def.width, def.height, false);
            app.help_open = true;
            app
        }
        "regions-selected" => {
            let mut app = base_app(def.width, def.height, false);
            let view = app.current_mut();
            view.after = diff_frame();
            view.golden_regions = vec![
                debug::GoldenRegion {
                    number: 1,
                    bounds: [8, 3, 15, 8],
                    status: "bad".to_string(),
                    note: None,
                    linked_snapshot: None,
                    reason: None,
                },
                debug::GoldenRegion {
                    number: 2,
                    bounds: [11, 5, 13, 6],
                    status: "bad".to_string(),
                    note: None,
                    linked_snapshot: None,
                    reason: None,
                },
            ];
            view.golden_regions_baseline = view.golden_regions.clone();
            view.next_golden_region_number = 3;
            refresh_view_document(view);
            app.focus = Focus::Regions;
            app.sidebar_expanded = Focus::Regions;
            app.active.selected_region = Some(0);
            app
        }
        "region-drag-preview" => {
            let mut app = base_app(def.width, def.height, false);
            app.gesture = Some(Gesture::Create {
                anchor: (18, 7),
                current: (24, 11),
                click_creates: true,
            });
            app
        }
        "save-confirmation" => {
            let mut app = base_app(def.width, def.height, false);
            let message = "saved #9001: 18-char note -> snapshots/9001".to_string();
            app.last_result = Some(message.clone());
            app.notify(message, MessageLevel::Success);
            app
        }
        "quit-prompt" => {
            let mut app = base_app(def.width, def.height, false);
            app.focus = Focus::Editor;
            app.active.note = TextBuffer::from_text("unsaved note draft");
            app.active.note_baseline.clear();
            app.dispatch_command(keymap::Command::Quit);
            app
        }
        "approve-prompt" => {
            let mut app = base_app(def.width, def.height, false);
            app.approve_prompt = true;
            app.notify("approve #9001? y confirm, n/Esc cancel", MessageLevel::Warning);
            app
        }
        "narrow-80-controls" => base_app(def.width, def.height, false),
        "no-diff-confused" => {
            let mut app = base_app(def.width, def.height, false);
            let view = app.current_mut();
            view.approval = ApprovalInfo::default();
            refresh_view_document(view);
            app
        }
        "long-notes-no-regions" => {
            let mut app = base_app(def.width, def.height, false);
            app.focus = Focus::Editor;
            app.current_mut().has_persisted_note = true;
            app.active.note = TextBuffer::from_text(
                &(0..80)
                    .map(|line| format!("Placeholder capture rationale line {}: the image looks fine, but this explains why it was saved.", line + 1))
                    .collect::<Vec<_>>()
                    .join("\n"),
            );
            app.active.note_baseline = app.active.note.text();
            app
        }
        "regions-recreate-two" => {
            let mut app = base_app(def.width, def.height, false);
            let view = app.current_mut();
            view.golden_regions = vec![
                debug::GoldenRegion {
                    number: 1,
                    bounds: [6, 3, 12, 7],
                    status: "bad".to_string(),
                    note: None,
                    linked_snapshot: None,
                    reason: None,
                },
                debug::GoldenRegion {
                    number: 2,
                    bounds: [9, 4, 11, 6],
                    status: "bad".to_string(),
                    note: None,
                    linked_snapshot: None,
                    reason: None,
                },
            ];
            view.golden_regions_baseline = Vec::new();
            view.next_golden_region_number = 3;
            refresh_view_document(view);
            app
        }
        "region-delete" => {
            let mut app = base_app(def.width, def.height, false);
            let view = app.current_mut();
            view.golden_regions_baseline = vec![debug::GoldenRegion {
                number: 1,
                bounds: [8, 3, 15, 8],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            }];
            view.golden_regions = Vec::new();
            view.next_golden_region_number = 2;
            refresh_view_document(view);
            app.notify("removed region #1", MessageLevel::Info);
            app
        }
        "narrow-long-context" => {
            let mut app = base_app(def.width, def.height, false);
            app.current_mut().has_persisted_note = true;
            app.active.note = TextBuffer::from_text(
                &(0..80)
                    .map(|line| format!("Placeholder capture rationale line {}: the image looks fine, but this explains why it was saved.", line + 1))
                    .collect::<Vec<_>>()
                    .join("\n"),
            );
            app.active.note_baseline = app.active.note.text();
            app.focus = Focus::Editor;
            app
        }
        "queue-status-colors" => {
            let approved = synthetic_view("9002", true, false);
            let mut changed = synthetic_view("9003", true, false);
            changed.approval.state = ApprovalState::ChangedSince;
            changed.after = diff_frame_with(12);
            changed.golden_regions = vec![debug::GoldenRegion {
                number: 1,
                bounds: [11, 5, 13, 6],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            }];
            changed.golden_regions_baseline = Vec::new();
            let mut pending = synthetic_view("9004", false, false);
            pending.after = diff_frame_with(30);
            let mut invalid = synthetic_view("9005", true, false);
            invalid.approval.state = ApprovalState::InvalidArchive {
                reason: "archived copy hash mismatch".to_string(),
            };
            invalid.after = diff_frame_with(60);
            let mut unhydrated = synthetic_view("9006", false, false);
            unhydrated.hydrated = false;
            unhydrated.candidate.clear();
            unhydrated.after.clear();
            let views = vec![
                synthetic_view("9001", true, false),
                approved,
                changed,
                pending,
                invalid,
                unhydrated,
            ];
            let mut app = ReviewApp::new_with_mode(views, ReviewMode::Golden, None, true);
            app.term_width = def.width;
            app.term_height = def.height;
            app.focus = Focus::Queue;
            app.sidebar_expanded = Focus::Queue;
            app.dirty = true;
            app
        }
        _ => unreachable!("all UI_STATES names are matched above"),
    };
    app.dirty = true;
    Ok(app)
}

fn draw_state(name: &str) -> Result<ReviewApp, String> {
    let mut app = build_app(name)?;
    let mut sink = Vec::new();
    app.draw(&mut sink)?;
    Ok(app)
}

pub(crate) fn render_plain(name: &str) -> Result<String, String> {
    let app = draw_state(name)?;
    let mut rows = Vec::with_capacity(app.term_height as usize);
    for y in 0..app.term_height {
        let mut row: String = (0..app.term_width)
            .map(|x| {
                app.last
                    .get(x, y)
                    .map(|glyph| glyph.character)
                    .unwrap_or(' ')
            })
            .collect();
        while row.ends_with(' ') {
            row.pop();
        }
        rows.push(row);
    }
    Ok(rows.join("\n") + "\n")
}

pub(crate) fn render_ansi(name: &str) -> Result<String, String> {
    let app = draw_state(name)?;
    let mut out = String::new();
    for y in 0..app.term_height {
        for x in 0..app.term_width {
            let glyph = app.last.get(x, y).copied().unwrap_or_else(blank_glyph);
            out.push_str(&format!(
                "\x1b[48;2;{};{};{}m\x1b[38;2;{};{};{}m{}",
                glyph.bg_color.r,
                glyph.bg_color.g,
                glyph.bg_color.b,
                glyph.fg_color.r,
                glyph.fg_color.g,
                glyph.fg_color.b,
                glyph.character
            ));
        }
        out.push_str("\x1b[0m\n");
    }
    Ok(out)
}

#[derive(Clone, Debug, Serialize, Deserialize)]
struct ApprovalEntry {
    reviewer: String,
    note: String,
    screen_hash: String,
    approved_at: String,
}

#[derive(Clone, Debug, Default, Serialize, Deserialize)]
struct Approvals {
    #[serde(default)]
    states: BTreeMap<String, ApprovalEntry>,
}

fn approvals_path(dir: &Path) -> PathBuf {
    dir.join("approvals.json")
}

fn load_approvals(dir: &Path) -> Result<Approvals, String> {
    let path = approvals_path(dir);
    let Ok(text) = std::fs::read_to_string(&path) else {
        return Ok(Approvals::default());
    };
    serde_json::from_str(&text).map_err(|error| format!("could not parse {}: {error}", path.display()))
}

fn save_approvals(dir: &Path, approvals: &Approvals) -> Result<(), String> {
    let path = approvals_path(dir);
    if approvals.states.is_empty() {
        if path.exists() {
            std::fs::remove_file(&path)
                .map_err(|error| format!("could not remove {}: {error}", path.display()))?;
        }
        return Ok(());
    }
    std::fs::create_dir_all(dir)
        .map_err(|error| format!("could not create {}: {error}", dir.display()))?;
    let text = serde_json::to_string_pretty(approvals)
        .map_err(|error| format!("could not serialize approvals: {error}"))?;
    std::fs::write(&path, text + "\n")
        .map_err(|error| format!("could not write {}: {error}", path.display()))
}

pub(crate) struct VerifyOutcome {
    pub(crate) ok: bool,
    pub(crate) lines: Vec<String>,
}

fn first_diff_line(stored: &str, rendered: &str) -> String {
    let stored_lines: Vec<&str> = stored.lines().collect();
    let rendered_lines: Vec<&str> = rendered.lines().collect();
    let max = stored_lines.len().max(rendered_lines.len());
    for index in 0..max {
        let old = stored_lines.get(index).copied().unwrap_or("<missing>");
        let new = rendered_lines.get(index).copied().unwrap_or("<missing>");
        if old != new {
            return format!("line {}:\n    stored:  {old}\n    current: {new}", index + 1);
        }
    }
    String::new()
}

pub(crate) fn verify_dir(dir: &Path) -> Result<VerifyOutcome, String> {
    let approvals = load_approvals(dir)?;
    let mut ok = true;
    let mut lines = Vec::new();
    for def in UI_STATES {
        let path = dir.join(format!("{}.txt", def.name));
        let rendered = render_plain(def.name)?;
        let stored = match std::fs::read_to_string(&path) {
            Ok(text) => text,
            Err(_) => {
                ok = false;
                lines.push(format!(
                    "MISSING {} (run: snapshot_review ui-states bless {} --dir {})",
                    def.name,
                    def.name,
                    dir.display()
                ));
                continue;
            }
        };
        if stored != rendered {
            ok = false;
            lines.push(format!(
                "CHANGED {}\n  {}",
                def.name,
                first_diff_line(&stored, &rendered)
            ));
            continue;
        }
        let hash = debug::golden_screen_hash(&rendered);
        match approvals.states.get(def.name) {
            Some(entry) if entry.screen_hash == hash => {
                lines.push(format!(
                    "ok {} (approved by {} on {})",
                    def.name, entry.reviewer, entry.approved_at
                ));
            }
            Some(entry) => {
                ok = false;
                lines.push(format!(
                    "STALE APPROVAL {} (changed since {} on {})",
                    def.name, entry.reviewer, entry.approved_at
                ));
            }
            None => lines.push(format!("ok {} (pending human approval)", def.name)),
        }
    }
    Ok(VerifyOutcome { ok, lines })
}

pub(crate) fn bless_dir(
    dir: &Path,
    names: &[String],
    reviewer: Option<&str>,
    note: Option<&str>,
) -> Result<Vec<String>, String> {
    if reviewer.is_some() != note.is_some() {
        return Err("--reviewer and --note must be provided together".to_string());
    }
    if matches!(reviewer, Some(value) if value.trim().is_empty()) {
        return Err("--reviewer must not be empty".to_string());
    }
    if matches!(note, Some(value) if value.trim().is_empty()) {
        return Err("--note must not be empty".to_string());
    }
    let mut approvals = load_approvals(dir)?;
    let mut lines = Vec::new();
    std::fs::create_dir_all(dir)
        .map_err(|error| format!("could not create {}: {error}", dir.display()))?;
    for name in names {
        let def = state_def(name)
            .ok_or_else(|| format!("unknown UI state '{name}'"))?;
        let rendered = render_plain(def.name)?;
        let path = dir.join(format!("{}.txt", def.name));
        std::fs::write(&path, &rendered)
            .map_err(|error| format!("could not write {}: {error}", path.display()))?;
        match (reviewer, note) {
            (Some(reviewer), Some(note)) => {
                let hash = debug::golden_screen_hash(&rendered);
                approvals.states.insert(
                    def.name.to_string(),
                    ApprovalEntry {
                        reviewer: reviewer.to_string(),
                        note: note.to_string(),
                        screen_hash: hash,
                        approved_at: utc_date_from_unix_secs(
                            SystemTime::now()
                                .duration_since(UNIX_EPOCH)
                                .map(|duration| duration.as_secs())
                                .unwrap_or(0),
                        ),
                    },
                );
                lines.push(format!("approved {} by {reviewer}", def.name));
            }
            _ => {
                approvals.states.remove(def.name);
                lines.push(format!(
                    "blessed {} (pending human review; run ui-states show {} then bless --reviewer/--note)",
                    def.name, def.name
                ));
            }
        }
    }
    save_approvals(dir, &approvals)?;
    Ok(lines)
}

pub(crate) fn utc_date_from_unix_secs(secs: u64) -> String {
    // Matches the approval-manifest date format without adding a date crate.
    let days = (secs / 86_400) as i64;
    let z = days + 719_468;
    let era = if z >= 0 { z } else { z - 146_096 } / 146_097;
    let doe = z - era * 146_097;
    let yoe = (doe - doe / 1_460 + doe / 36_524 - doe / 146_096) / 365;
    let y = yoe + era * 400;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100);
    let mp = (5 * doy + 2) / 153;
    let d = doy - (153 * mp + 2) / 5 + 1;
    let m = if mp < 10 { mp + 3 } else { mp - 9 };
    let y = if m <= 2 { y + 1 } else { y };
    format!("{y:04}-{m:02}-{d:02}")
}

pub(crate) enum UiStatesCli {
    List,
    Show { names: Vec<String>, all: bool, plain: bool },
    Verify { dir: PathBuf },
    Bless {
        names: Vec<String>,
        all: bool,
        dir: PathBuf,
        reviewer: Option<String>,
        note: Option<String>,
    },
}

pub(crate) fn parse_cli(args: &[String]) -> Result<UiStatesCli, String> {
    let Some(command) = args.first().map(String::as_str) else {
        return Err(ui_states_usage());
    };
    let mut positional = Vec::new();
    let mut dir = PathBuf::from(DEFAULT_DIR);
    let mut plain = false;
    let mut all = false;
    let mut reviewer = None;
    let mut note = None;
    let mut i = 1;
    while i < args.len() {
        match args[i].as_str() {
            "--dir" => {
                i += 1;
                dir = PathBuf::from(
                    args.get(i)
                        .ok_or_else(|| "--dir requires a directory".to_string())?,
                );
            }
            "--plain" => plain = true,
            "--all" => all = true,
            "--reviewer" => {
                i += 1;
                reviewer = Some(
                    args.get(i)
                        .ok_or_else(|| "--reviewer requires a value".to_string())?
                        .clone(),
                );
            }
            "--note" => {
                i += 1;
                note = Some(
                    args.get(i)
                        .ok_or_else(|| "--note requires a value".to_string())?
                        .clone(),
                );
            }
            other if other.starts_with("--") => {
                return Err(format!("unknown ui-states option '{other}'\n{}", ui_states_usage()));
            }
            other => positional.push(other.to_string()),
        }
        i += 1;
    }
    match command {
        "list" => Ok(UiStatesCli::List),
        "show" => {
            if all && !positional.is_empty() {
                return Err("ui-states show accepts either --all or state names".to_string());
            }
            if !all && positional.is_empty() {
                return Err("ui-states show requires state names or --all".to_string());
            }
            Ok(UiStatesCli::Show {
                names: positional,
                all,
                plain,
            })
        }
        "verify" => Ok(UiStatesCli::Verify { dir }),
        "bless" => {
            if all && !positional.is_empty() {
                return Err("ui-states bless accepts either --all or names".to_string());
            }
            if !all && positional.is_empty() {
                return Err("ui-states bless requires state names or --all".to_string());
            }
            Ok(UiStatesCli::Bless {
                names: positional,
                all,
                dir,
                reviewer,
                note,
            })
        }
        other => Err(format!("unknown ui-states command '{other}'\n{}", ui_states_usage())),
    }
}

fn ui_states_usage() -> String {
    format!(
        "Usage: snapshot_review ui-states list\n\
         \x20      snapshot_review ui-states show (<name>... | --all) [--plain]\n\
         \x20      snapshot_review ui-states verify [--dir DIR]\n\
         \x20      snapshot_review ui-states bless (<name>... | --all) [--dir DIR] [--reviewer NAME --note TEXT]\n\
         Default DIR: {DEFAULT_DIR}"
    )
}

pub(crate) fn run(cli: UiStatesCli) -> std::process::ExitCode {
    match execute(cli) {
        Ok(code) => code,
        Err(error) => {
            eprintln!("{error}");
            std::process::ExitCode::from(2)
        }
    }
}

fn execute(cli: UiStatesCli) -> Result<std::process::ExitCode, String> {
    match cli {
        UiStatesCli::List => {
            for def in UI_STATES {
                println!("{:<24} {}x{}  {}", def.name, def.width, def.height, def.description);
            }
            Ok(std::process::ExitCode::SUCCESS)
        }
        UiStatesCli::Show { names, all, plain } => {
            let selected: Vec<&UiStateDef> = if all {
                UI_STATES.iter().collect()
            } else {
                names
                    .iter()
                    .map(|name| {
                        state_def(name).ok_or_else(|| format!("unknown UI state '{name}'"))
                    })
                    .collect::<Result<Vec<_>, _>>()?
            };
            let multiple = selected.len() > 1 || all;
            let mut out = std::io::stdout();
            for (index, def) in selected.iter().enumerate() {
                if multiple {
                    if index > 0 {
                        out.write_all(b"\n")
                            .map_err(|error| format!("could not write stdout: {error}"))?;
                    }
                    writeln!(
                        out,
                        "=== {} ({}x{}) {} ===",
                        def.name, def.width, def.height, def.description
                    )
                    .map_err(|error| format!("could not write stdout: {error}"))?;
                }
                let text = if plain {
                    render_plain(def.name)?
                } else {
                    render_ansi(def.name)?
                };
                out.write_all(text.as_bytes())
                    .map_err(|error| format!("could not write stdout: {error}"))?;
            }
            Ok(std::process::ExitCode::SUCCESS)
        }
        UiStatesCli::Verify { dir } => {
            let outcome = verify_dir(&dir)?;
            for line in outcome.lines {
                println!("{line}");
            }
            Ok(if outcome.ok {
                std::process::ExitCode::SUCCESS
            } else {
                std::process::ExitCode::from(1)
            })
        }
        UiStatesCli::Bless {
            names,
            all,
            dir,
            reviewer,
            note,
        } => {
            let selected: Vec<String> = if all {
                UI_STATES.iter().map(|state| state.name.to_string()).collect()
            } else {
                names
            };
            for line in bless_dir(&dir, &selected, reviewer.as_deref(), note.as_deref())? {
                println!("{line}");
            }
            Ok(std::process::ExitCode::SUCCESS)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn temp_dir(tag: &str) -> PathBuf {
        let dir = std::env::temp_dir().join(format!(
            "snapshot_review_ui_states_{tag}_{}",
            std::time::SystemTime::now()
                .duration_since(UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        dir
    }

    #[test]
    fn state_names_are_unique_and_render_deterministically() {
        let mut names = std::collections::HashSet::new();
        for def in UI_STATES {
            assert!(names.insert(def.name), "duplicate UI state {}", def.name);
            let first = render_plain(def.name).unwrap();
            let second = render_plain(def.name).unwrap();
            assert_eq!(first, second, "state {} is not deterministic", def.name);
            assert!(first.contains("FOCUS"), "state {} lacks focus heading", def.name);
            assert!(first.contains("^s:save & next"), "state {} lacks contextual save hint", def.name);
            assert!(
                first.contains("?:help") || first.contains("NOTES FOCUS"),
                "state {} lacks help hint or notes focus",
                def.name
            );
            assert!(!first.contains("^b:"), "state {} still advertises tmux ^b", def.name);
            assert!(!first.contains("Ctrl+"), "state {} still uses Ctrl+ key notation", def.name);
            assert!(!first.contains("F1:"), "state {} still advertises F1", def.name);
        }
    }

    #[test]
    fn key_states_show_expected_ui_contracts() {
        let clean = render_plain("image-focus-clean").unwrap();
        assert!(clean.contains("IMAGE FOCUS"));
        assert!(clean.contains("ref=approved"));
        assert!(clean.contains("human notes"));
        assert!(clean.contains("regions (0)"));
        assert!(clean.contains("queue (1/1)"));
        assert!(clean.contains("llm notes (not human-approved)"));

        let note = render_plain("note-editor-dirty").unwrap();
        assert!(note.contains("NOTES FOCUS"));
        assert!(note.contains("DIRTY(note)"));
        assert!(note.contains("human notes [editing]"));
        assert!(note.contains("stale star"));
        assert!(!note.contains("legend:"), "no regions yet legend shown:\n{note}");

        let regions = render_plain("regions-selected").unwrap();
        assert!(regions.contains("#1"), "{regions}");
        assert!(regions.contains("#2"), "{regions}");
        assert!(regions.contains(REGIONS_TABLE_HEADER), "{regions}");
        assert!(regions.contains(QUEUE_TABLE_HEADER), "{regions}");
        assert!(regions.contains("REG DIRTY"), "{regions}");
        assert!(regions.contains("diff: gated 0, known-bad 60"), "{regions}");
        assert!(regions.contains("selected #1 [8,3,15,8]"), "{regions}");
        let first_region = format!(
            "{:<2} {:>3} {:>3} {:>3} {:>3}",
            "#1", 8, 3, 15, 8
        );
        let second_region = format!(
            "{:<2} {:>3} {:>3} {:>3} {:>3}",
            "#2", 11, 5, 13, 6
        );
        assert!(regions.contains(&first_region), "{regions}");
        assert!(regions.contains(&second_region), "{regions}");

        let drag = render_plain("region-drag-preview").unwrap();
        assert!(drag.contains("#1"), "drag preview label missing:\n{drag}");
        assert!(drag.contains("IMAGE FOCUS"), "{drag}");

        let saved = render_plain("save-confirmation").unwrap();
        assert!(saved.contains("saved #9001: 18-char note"));

        let quit = render_plain("quit-prompt").unwrap();
        assert!(quit.contains("Quit with unsaved edits"));
        assert!(quit.contains("discard all & quit"));

        let approve = render_plain("approve-prompt").unwrap();
        assert!(approve.contains("Approve current render?"), "{approve}");
        assert!(approve.contains("y: approve"), "{approve}");
        assert!(approve.contains("n/Esc/^c: cancel"), "{approve}");

        let narrow = render_plain("narrow-80-controls").unwrap();
        assert!(narrow.lines().all(|line| line.chars().count() <= 80));
        assert!(narrow.contains("IMAGE FOCUS"), "{narrow}");
        assert!(!narrow.contains("g:toggle kind"), "{narrow}");
        assert!(narrow.contains("R-drag:pan"), "{narrow}");

        let confused = render_plain("no-diff-confused").unwrap();
        assert!(confused.contains("no visual difference"), "{confused}");

        let long = render_plain("long-notes-no-regions").unwrap();
        assert!(long.contains("human notes"), "{long}");
        assert!(long.contains("Placeholder capture"), "{long}");
        assert!(!long.contains("legend:"), "no regions yet legend shown:\n{long}");

        let recreate = render_plain("regions-recreate-two").unwrap();
        assert!(recreate.contains("legend:"), "{recreate}");

        let narrow_context = render_plain("narrow-long-context").unwrap();
        assert!(narrow_context.contains("human notes"), "{narrow_context}");
        assert!(narrow_context.contains("Placeholder capture"), "{narrow_context}");
        assert!(!narrow_context.contains("legend:"), "{narrow_context}");

        let help = render_plain("help-panel").unwrap();
        assert!(help.contains("Help"), "{help}");
        assert!(help.contains("== Global =="), "{help}");
        assert!(help.contains("Tab"), "{help}");
        assert!(!help.contains("selected kind"), "{help}");

    }

    #[test]
    fn queue_statuses_are_color_coded_and_show_diff_char_counts() {
        let app = draw_state("queue-status-colors").unwrap();
        let screen = render_plain("queue-status-colors").unwrap();
        assert!(screen.contains(QUEUE_TABLE_HEADER), "{screen}");
        assert!(screen.contains("CHARS"), "{screen}");
        let row = |number: &str, status: &str, chars: &str, regions: &str| {
            format!("{:>4} {:<8} {:>5} {:>3}", number, status, chars, regions)
        };
        assert!(screen.contains(&row("9001", "approved", "0", "0")), "{screen}");
        assert!(screen.contains(&row("9002", "approved", "0", "0")), "{screen}");
        assert!(
            screen.contains(&format!("{} D(reg)", row("9003", "changed", "12", "1"))),
            "{screen}"
        );
        assert!(screen.contains(&row("9004", "pending", "30", "0")), "{screen}");
        assert!(screen.contains(&row("9005", "invalid", "60", "0")), "{screen}");
        assert!(screen.contains(&row("9006", "pending", "?", "0")), "{screen}");

        let queue = app.sidebar_pane_rect(Focus::Queue).unwrap().inner();
        let status_cell = |row_offset: u16| {
            app.last
                .get(queue.x + 5, queue.y + 1 + row_offset)
                .unwrap()
                .clone()
        };
        let current = status_cell(0);
        assert_eq!(current.fg_color, review_ui::REGION_SELECTED_LABEL_FG);
        assert_eq!(current.bg_color, review_ui::REGION_SELECTED_LABEL_BG);
        assert_eq!(status_cell(1).fg_color, STATUS_APPROVED_FG);
        assert_eq!(status_cell(2).fg_color, STATUS_CHANGED_FG);
        assert_eq!(status_cell(3).fg_color, STATUS_PENDING_FG);
        assert_eq!(status_cell(4).fg_color, STATUS_INVALID_FG);
        assert_eq!(status_cell(5).fg_color, STATUS_PENDING_FG);
    }

    #[test]
    fn bless_verify_and_human_approval_flow() {
        let dir = temp_dir("flow");
        let outcome = verify_dir(&dir).unwrap();
        assert!(!outcome.ok, "empty dir cannot verify");

        let names: Vec<String> = UI_STATES
            .iter()
            .map(|state| state.name.to_string())
            .collect();
        let lines = bless_dir(&dir, &names, None, None).unwrap();
        assert!(lines.iter().all(|line| line.contains("pending human review")));
        let outcome = verify_dir(&dir).unwrap();
        assert!(outcome.ok, "{:?}", outcome.lines);
        assert!(outcome
            .lines
            .iter()
            .any(|line| line.contains("image-focus-clean (pending human approval)")));
        assert!(!approvals_path(&dir).exists());

        let _ = bless_dir(
            &dir,
            &names,
            Some("reviewer"),
            Some("checked layout and wording"),
        )
        .unwrap();
        let outcome = verify_dir(&dir).unwrap();
        assert!(outcome.ok, "{:?}", outcome.lines);
        assert!(outcome
            .lines
            .iter()
            .any(|line| line.contains("approved by reviewer")));
        assert!(approvals_path(&dir).exists());

        // Editing an approved snapshot without re-approval invalidates it.
        let path = dir.join("image-focus-clean.txt");
        let mut text = std::fs::read_to_string(&path).unwrap();
        text.push_str("tampered\n");
        std::fs::write(&path, text).unwrap();
        let outcome = verify_dir(&dir).unwrap();
        assert!(!outcome.ok);
        assert!(outcome
            .lines
            .iter()
            .any(|line| line.starts_with("CHANGED image-focus-clean")));

        // Re-blessing without reviewer clears the stale approval.
        bless_dir(&dir, &names, None, None).unwrap();
        let outcome = verify_dir(&dir).unwrap();
        assert!(outcome.ok, "{:?}", outcome.lines);
        assert!(outcome
            .lines
            .iter()
            .any(|line| line.contains("pending human approval")));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn cli_parser_handles_subcommands_and_rejects_bad_input() {
        assert!(matches!(parse_cli(&["list".to_string()]), Ok(UiStatesCli::List)));
        let show = parse_cli(&["show".into(), "queue-modal".into(), "--plain".into()]).unwrap();
        assert!(matches!(
            show,
            UiStatesCli::Show { ref names, plain: true, all: false } if names == &vec!["queue-modal".to_string()]
        ));
        let all_show = parse_cli(&["show".into(), "--all".into()]).unwrap();
        assert!(matches!(all_show, UiStatesCli::Show { all: true, .. }));
        assert!(parse_cli(&["show".into(), "--all".into(), "queue-modal".into()]).is_err());
        let verify = parse_cli(&["verify".into(), "--dir".into(), "/tmp/x".into()]).unwrap();
        assert!(matches!(verify, UiStatesCli::Verify { dir } if dir == Path::new("/tmp/x")));
        assert!(parse_cli(&[]).is_err());
        assert!(parse_cli(&["show".into()]).is_err());
        assert!(parse_cli(&["bless".into()]).is_err());
        assert!(parse_cli(&["bless".into(), "--all".into(), "queue-modal".into()]).is_err());
    }
}

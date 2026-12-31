//! Review filed issue captures and solved goldens in the terminal.
//!
//! Standalone and terminal-only: it renders the current working tree beside the
//! saved reference, shows a classified diff, and edits snapshot notes/regions.
//! `^s` is the single save/submit action (approved snapshots move to
//! `snapshots/solved/` and game snapshots commit archive approval); `^n`/
//! `^p` navigate while preserving in-memory drafts. See
//! `docs/SNAPSHOT_REVIEW.md`. (The repo-root `./snapshot-review` wrapper runs
//! this bin through cargo.)

mod keymap;
mod model;
mod render;
mod store;
mod ui;
mod ui_states;
#[cfg(test)]
mod harness;
pub(crate) use model::*;
pub(crate) use render::*;
pub(crate) use store::*;

use std::collections::HashMap;
use std::io::{stdout, Write};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicI32, Ordering};
use std::sync::mpsc;

use rgb::RGB8;
use termion::cursor::Goto;
use termion::event::{Key, MouseButton};
use game::input_decode::{self, InputEvent, MouseInput, MouseKind};
use termion::input::MouseTerminal;
use termion::raw::IntoRawMode;
use termion::screen::{ToAlternateScreen, ToMainScreen};
use termion::{cursor, terminal_size};

use game::game::snapshot::{self, debug};
use game::review_ui::{self, blank_glyph, EditorColors, Rect, TextBuffer};
use terminal_rendering::glyph::Glyph;

// Visual prominence tiers (see docs/SNAPSHOT_REVIEW_UI.md "Visual prominence"):
// U1 title uses TITLE_BG/TITLE_FG; U2 evidence is full-brightness content with
// dimming on inactivity; U3 editor is dark/bordered and dimmed when inactive;
// U4 status is a one-row level-colored surface; U5 controls use HELP_BG with
// a focus-colored first line; U6 modals use opaque box colors in ui.rs.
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


fn usage() -> std::process::ExitCode {
    eprintln!("{}", keymap::usage_text());
    std::process::ExitCode::from(2)
}

struct CliOptions {
    base: PathBuf,
    mode: ReviewMode,
    targets: Vec<String>,
    all: bool,
    fresh: bool,
}

enum ParsedCli {
    Help,
    Review(CliOptions),
}

fn parse_args(args: &[String]) -> Result<ParsedCli, ()> {
    let golden = args.first().is_some_and(|arg| arg == "goldens" || arg == "--goldens");
    let mut options = CliOptions {
        base: snapshot::snapshots_dir(),
        mode: if golden { ReviewMode::Golden } else { ReviewMode::Open },
        targets: Vec::new(),
        all: false,
        fresh: false,
    };
    let mut i = usize::from(golden);
    while i < args.len() {
        match args[i].as_str() {
            "--help" | "-h" => return Ok(ParsedCli::Help),
            "--snapshots-dir" | "--issues-dir" => {
                i += 1;
                let Some(value) = args.get(i) else {
                    return Err(());
                };
                options.base = PathBuf::from(value);
            }
            "--fresh" => options.fresh = true,
            "--all" if !golden => options.all = true,
            "--all" => return Err(()),
            other if other.starts_with("--") => return Err(()),
            _other if golden => return Err(()),
            other => options.targets.push(other.to_string()),
        }
        i += 1;
    }
    if options.all && !options.targets.is_empty() {
        return Err(());
    }
    Ok(ParsedCli::Review(options))
}

fn main() -> std::process::ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    if args.first().is_some_and(|arg| arg == "ui-states") {
        return match ui_states::parse_cli(&args[1..]) {
            Ok(cli) => ui_states::run(cli),
            Err(error) => {
                eprintln!("{error}");
                std::process::ExitCode::from(2)
            }
        };
    }
    let options = match parse_args(&args) {
        Ok(ParsedCli::Help) => {
            println!("{}", keymap::usage_text());
            return std::process::ExitCode::SUCCESS;
        }
        Ok(ParsedCli::Review(options)) => options,
        Err(()) => return usage(),
    };
    let golden_mode = options.mode == ReviewMode::Golden;
    match run_review(options) {
        Ok(outcomes) => {
            if golden_mode {
                for outcome in &outcomes {
                    if !matches!(outcome, NoteOutcome::Skipped { .. }) {
                        println!("{outcome}");
                    }
                }
            } else if outcomes.is_empty() {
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

fn run_review(options: CliOptions) -> Result<Vec<NoteOutcome>, String> {
    duplicate_snapshot_check(&options.base)?;
    let snapshot_roots = match options.mode {
        ReviewMode::Golden => {
            let dirs = debug::all_solved_snapshot_dirs_in(&options.base)?;
            let roots: Vec<PathBuf> = dirs
                .iter()
                .filter_map(|snapshot| snapshot.parent().map(Path::to_path_buf))
                .collect();
            if roots.is_empty() {
                return Err("no solved golden snapshots found".to_string());
            }
            roots
        }
        ReviewMode::Open => {
            let roots = if options.all || options.targets.is_empty() {
                discover_open_snapshots(&options.base)?
            } else {
                options
                    .targets
                    .iter()
                    .map(|target| resolve_snapshot_root(target, &options.base))
                    .collect::<Result<Vec<_>, _>>()?
            };
            if roots.is_empty() {
                return Err("no open snapshots to review".to_string());
            }
            roots
        }
    };
    let views = load_views(&snapshot_roots)?;
    let mut app =
        ReviewApp::new_with_mode(views, options.mode, Some(options.base.clone()), options.fresh);
    run_tui(&mut app)
}

// --- TUI ---

enum Action {
    None,
    Redraw,
    SaveAndNext,
    Next,
    Previous,
    Cancel,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum MessageLevel {
    Info,
    Success,
    Warning,
    Error,
}

#[derive(Clone, Copy, Debug)]
enum RegionDrag {
    Move {
        index: usize,
        grab: (i32, i32),
        start_square: (i32, i32),
        original: [i32; 4],
        pushed: bool,
    },
    Resize {
        index: usize,
        start_square: (i32, i32),
        min_x: bool,
        max_x: bool,
        min_y: bool,
        max_y: bool,
        original: [i32; 4],
        pushed: bool,
    },
}

#[derive(Clone, Copy, Debug)]
enum Gesture {
    Create {
        anchor: (i32, i32),
        current: (i32, i32),
        good: bool,
    },
    Region(RegionDrag),
    Pan {
        start_term: (i32, i32),
        start_pan: (i32, i32),
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ConfirmPrompt {
    DeleteSnapshot,
    ReplaceSavedNote { delete: bool },
}

#[derive(Clone)]
struct QueueModal {
    filter: QueueFilter,
    selected: usize,
    jump: TextBuffer,
    searching: bool,
    /// Queue entry lines computed once when the overlay opens; filters and
    /// selection change no snapshot state.
    lines: Vec<String>,
}

#[derive(Clone, Copy)]
struct PaneGeometry {
    origin: (u16, u16),
    crop: Crop,
    width: usize,
    height: usize,
}

#[derive(Clone, Copy)]
struct SidebarPanes {
    notes: Rect,
    regions: Rect,
    queue: Rect,
    llm: Rect,
}

struct ReviewApp {
    views: Vec<SnapshotView>,
    index: usize,
    editor: TextBuffer,
    note_baseline: String,
    notes_tail_cursor: bool,
    regions_scroll: usize,
    queue_scroll: usize,
    llm_scroll: usize,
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
    /// Active mouse gesture (creation drag or move/resize of a region).
    gesture: Option<Gesture>,
    after_pane: Option<PaneGeometry>,
    overlay_on: bool,
    /// Kind used by the next empty-area creation drag (`g` toggles).
    create_good: bool,
    pan: (i32, i32),
    quit_prompt: bool,
    confirm_prompt: Option<ConfirmPrompt>,
    sidebar_width: Option<u16>,
    sidebar_expanded: Focus,
    sidebar_resizing: bool,
    help_open: bool,
    help_scroll: usize,
    queue_overlay: Option<QueueModal>,
    reviewed: Vec<bool>,
    state_path: Option<PathBuf>,
    base_dir: Option<PathBuf>,
    /// Save outcomes accumulated while resolving a quit prompt, flushed into
    /// the exit summary by the TUI loop.
    pending_outcomes: Vec<NoteOutcome>,
    /// Cached derived metrics: (view index, alternate, state revision, metrics).
    metrics_cache: Option<(usize, bool, u64, SnapshotMetrics)>,
    /// Number of full metric derivations (deterministic cache test hook).
    metrics_computations: u64,
    /// Persistent latest save/submit result shown in the status row.
    last_result: Option<String>,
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
        let sessions: Vec<SessionState> = views
            .iter()
            .enumerate()
            .map(|(index, view)| SessionState::for_view(view, index))
            .collect();
        let state_path = base
            .as_deref()
            .and_then(|base| review_state_path(base, mode));
        let mut app = ReviewApp {
            views,
            index: 0,
            editor: TextBuffer::new(),
            note_baseline: String::new(),
            notes_tail_cursor: false,
            regions_scroll: 0,
            queue_scroll: 0,
            llm_scroll: 0,
            alternate_reference: false,
            sessions,
            message: None,
            message_level: MessageLevel::Info,
            term_width,
            term_height,
            last: HashMap::new(),
            dirty: true,
            focus: Focus::Editor,
            selected_golden_region: None,
            gesture: None,
            after_pane: None,
            overlay_on: true,
            create_good: false,
            pan: (0, 0),
            quit_prompt: false,
            confirm_prompt: None,
            sidebar_width: None,
            sidebar_expanded: Focus::Editor,
            sidebar_resizing: false,
            help_open: false,
            help_scroll: 0,
            queue_overlay: None,
            reviewed: vec![false; session_count],
            state_path,
            base_dir: base,
            pending_outcomes: Vec::new(),
            metrics_cache: None,
            metrics_computations: 0,
            last_result: None,
        };
        if !fresh {
            app.load_state();
        }
        app.load_session();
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

    fn save_state(&self) -> Result<(), String> {
        let Some(path) = self.state_path.as_ref() else {
            return Ok(());
        };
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
        let text = serde_json::to_string_pretty(&body)
            .map_err(|error| format!("could not serialize review state: {error}"))?;
        atomic_write(path, &(text + "\n"))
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
        self.unsaved_indices().iter().any(|&index| index != self.index)
    }

    fn unsaved_indices(&self) -> Vec<usize> {
        self.views
            .iter()
            .enumerate()
            .filter(|(index, view)| {
                view.regions_dirty()
                    || if *index == self.index {
                        self.note_dirty()
                    } else {
                        self.sessions
                            .get(*index)
                            .is_some_and(|session| session.note.text() != session.note_baseline)
                    }
            })
            .map(|(index, _)| index)
            .collect()
    }

    fn quit_prompt_message(&self) -> String {
        let count = self.unsaved_indices().len();
        format!(
            "unsaved edits in {count} snapshot{}: s=save all & quit, d=discard all & quit, Esc=stay",
            if count == 1 { "" } else { "s" }
        )
    }

    fn store_session(&mut self) {
        if self.index >= self.sessions.len() {
            return;
        }
        self.sessions[self.index] = SessionState {
            note: self.editor.clone(),
            note_baseline: self.note_baseline.clone(),
            note_tail_cursor: self.notes_tail_cursor,
            regions_scroll: self.regions_scroll,
            queue_scroll: self.queue_scroll,
            llm_scroll: self.llm_scroll,
            selected_region: self.selected_golden_region,
            overlay_on: self.overlay_on,
            alternate_reference: self.alternate_reference,
            pan: self.pan,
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
        self.notes_tail_cursor = session.note_tail_cursor;
        self.regions_scroll = session.regions_scroll;
        self.queue_scroll = session.queue_scroll;
        self.llm_scroll = session.llm_scroll;
        self.selected_golden_region = session.selected_region;
        self.overlay_on = session.overlay_on;
        self.alternate_reference = session.alternate_reference;
        self.pan = session.pan;
    }

    fn discard_current_edits(&mut self) {
        let view = &mut self.views[self.index];
        view.golden_regions = view.golden_regions_baseline.clone();
        view.undo_stack.clear();
        self.editor = TextBuffer::from_text(&self.note_baseline);
        self.notes_tail_cursor = false;
        self.selected_golden_region = None;
        if let Some(session) = self.sessions.get_mut(self.index) {
            session.note = self.editor.clone();
            session.selected_region = None;
        }
        self.refresh_current_document();
    }

    fn discard_all_edits(&mut self) {
        for view in &mut self.views {
            view.golden_regions = view.golden_regions_baseline.clone();
            view.undo_stack.clear();
            refresh_view_document(view);
        }
        for session in &mut self.sessions {
            session.note = TextBuffer::from_text(&session.note_baseline);
            session.selected_region = None;
        }
        self.editor = TextBuffer::from_text(&self.note_baseline);
        self.notes_tail_cursor = false;
        self.selected_golden_region = None;
    }

    fn refresh_current_document(&mut self) {
        refresh_view_document(&mut self.views[self.index]);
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
        !self.editor.text().trim().is_empty() || self.current().has_persisted_note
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
        if self.views.is_empty() {
            return;
        }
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
        self.notes_tail_cursor = false;
        self.sidebar_expanded = Focus::Editor;
        self.regions_scroll = 0;
        self.queue_scroll = 0;
        self.llm_scroll = 0;
        self.selected_golden_region = None;
        self.alternate_reference = false;
        self.focus = Focus::Editor;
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
            has_persisted_note: false,
            golden_regions: Vec::new(),
            golden_regions_baseline: Vec::new(),
            next_golden_region_number: 1,
            undo_stack: Vec::new(),
            approval: ApprovalInfo::default(),
            analysis: String::new(),
            analysis_expanded: true,
            state_revision: 0,
        };
        refresh_view_document(&mut view);
        let id = view.number.clone();
        self.insert_new_snapshot(view);
        self.notify(
            format!("created in-memory game snapshot {id}; annotate then ^s to save"),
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
            has_persisted_note: false,
            golden_regions: Vec::new(),
            golden_regions_baseline: Vec::new(),
            next_golden_region_number: 1,
            undo_stack: Vec::new(),
            approval: ApprovalInfo::default(),
            analysis: String::new(),
            analysis_expanded: true,
            state_revision: 0,
        };
        refresh_view_document(&mut view);
        let id = view.number.clone();
        self.insert_new_snapshot(view);
        self.notify(
            format!("captured reviewer self-snapshot {id}; annotate then ^s to save"),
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
                "approved flag set to {}; ^s {}",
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
        let notes_changed = in_memory || self.note_dirty();
        let regions = self.current().golden_regions.clone();
        let rendered = serialize_screen_buffer(&self.current().after);
        let base = self.snapshot_base_dir();
        let reviewer = std::env::var("USER")
            .or_else(|_| std::env::var("USERNAME"))
            .unwrap_or_else(|_| "human".to_string());
        let next_region_number = self.current().next_golden_region_number;
        let old_root = self.current().snapshot_root.clone();
        let was_solved = self.current().solved;
        let game_state_text = self.current().game_state_text.clone();
        let input_history_text = self.current().input_history_text.clone();
        let commit = save_snapshot(&SaveRequest {
            base: &base,
            old_root: &old_root,
            number: &number,
            kind,
            in_memory,
            approved,
            was_solved,
            notes_changed,
            trimmed_note: trimmed,
            regions: &regions,
            rendered: &rendered,
            next_region_number,
            game_state_text: game_state_text.as_deref(),
            input_history_text: input_history_text.as_deref(),
            reviewer: &reviewer,
        })?;
        {
            let view = &mut self.views[idx];
            view.snapshot_root = commit.final_root.clone();
            view.in_memory = false;
            view.solved = approved;
            view.approved = approved;
            view.approved_auto = false;
            view.has_persisted_note = if in_memory {
                !trimmed.trim().is_empty()
            } else {
                view.has_persisted_note || !trimmed.trim().is_empty()
            };
            view.golden_regions_baseline = regions.clone();
            view.undo_stack.clear();
            if approved != was_solved && !commit.approval_committed {
                view.approval = ApprovalInfo::default();
            }
        }
        if commit.approval_committed {
            self.refresh_after_approval()?;
        } else {
            refresh_view_document(&mut self.views[idx]);
        }
        if matches!(commit.outcome, NoteOutcome::Saved { .. }) {
            let baseline = format!("{}
", trimmed.trim_end());
            self.editor = TextBuffer::from_text(&baseline);
            self.note_baseline = baseline.clone();
            self.notes_tail_cursor = false;
            if let Some(s) = self.sessions.get_mut(idx) {
                s.note = self.editor.clone();
                s.note_baseline = baseline;
                s.note_tail_cursor = false;
            }
        }
        self.refresh_current_document();
        Ok(commit.outcome)
    }

    fn apply_saved_note(&mut self, delete: bool) -> Action {
        let base = self.snapshot_base_dir();
        let root = self.current().snapshot_root.clone();
        let draft = if delete {
            String::new()
        } else {
            self.editor.text()
        };
        let result = replace_or_delete_saved_note(&base, &root, &draft);
        match result {
            Ok(outcome) => {
                let replaced = matches!(outcome, SavedNoteOutcome::Replaced { .. });
                {
                    let view = self.current_mut();
                    view.has_persisted_note = replaced;
                }
                if replaced {
                    let baseline = format!("{}\n", self.editor.text().trim_end());
                    self.editor = TextBuffer::from_text(&baseline);
                    self.note_baseline = baseline.clone();
                    self.notes_tail_cursor = false;
                    if let Some(session) = self.sessions.get_mut(self.index) {
                        session.note = self.editor.clone();
                        session.note_baseline = baseline;
                        session.note_tail_cursor = false;
                    }
                } else {
                    self.editor = TextBuffer::new();
                    self.note_baseline.clear();
                    self.notes_tail_cursor = false;
                    if let Some(session) = self.sessions.get_mut(self.index) {
                        session.note = TextBuffer::new();
                        session.note_baseline.clear();
                        session.note_tail_cursor = false;
                    }
                }
                self.refresh_current_document();
                self.notify(
                    format!("{} for #{}", outcome, self.current().number),
                    MessageLevel::Success,
                );
                Action::Redraw
            }
            Err(error) => {
                self.notify(format!("note update failed: {error}"), MessageLevel::Error);
                Action::Redraw
            }
        }
    }

    fn delete_current_snapshot_confirmed(&mut self) -> Action {
        let number = self.current().number.clone();
        let in_memory = self.current().in_memory;
        if !in_memory {
            let base = self.snapshot_base_dir();
            let root = self.current().snapshot_root.clone();
            if let Err(error) = delete_snapshot(&base, &root) {
                self.notify(format!("delete failed: {error}"), MessageLevel::Error);
                return Action::Redraw;
            }
        }
        self.views.remove(self.index);
        self.sessions.remove(self.index);
        self.reviewed.remove(self.index);
        if self.views.is_empty() {
            self.last_result = None;
            return Action::Cancel;
        }
        if self.index >= self.views.len() {
            self.index = self.views.len() - 1;
        }
        self.load_session();
        self.reset_transient_state();
        self.last_result = None;
        if let Err(error) = self.save_state() {
            self.notify(
                format!("deleted #{number}; could not save queue state: {error}"),
                MessageLevel::Warning,
            );
        } else {
            self.notify(
                format!("deleted snapshot #{number}; {} remaining", self.views.len()),
                MessageLevel::Info,
            );
        }
        Action::Redraw
    }

    fn reset_transient_state(&mut self) {
        self.message = None;
        self.message_level = MessageLevel::Info;
        self.gesture = None;
        self.after_pane = None;
        self.quit_prompt = false;
        self.confirm_prompt = None;
        self.help_open = false;
        self.help_scroll = 0;
        self.sidebar_resizing = false;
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
            let _ = self.save_state();
            return false;
        }
        self.load_session();
        self.reset_transient_state();
        if let Err(error) = self.save_state() {
            self.notify(format!("could not save queue state: {error}"), MessageLevel::Warning);
        }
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
        if let Err(error) = self.save_state() {
            self.notify(format!("could not save queue state: {error}"), MessageLevel::Warning);
        }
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
        let max_region_number = info.max_region_number;
        let view = &mut self.views[self.index];
        view.after = candidate.clone();
        view.candidate = candidate;
        view.approval = info;
        view.golden_regions = view.approval.regions.clone();
        view.golden_regions_baseline = view.approval.regions.clone();
        view.next_golden_region_number = max_region_number
            .max(
                view.golden_regions
                    .iter()
                    .map(|region| region.number)
                    .max()
                    .unwrap_or(0),
            )
            .saturating_add(1);
        view.undo_stack.clear();
        refresh_view_document(view);
        self.alternate_reference = false;
        self.selected_golden_region = None;
        self.pan = (0, 0);
        if let Some(session) = self.sessions.get_mut(self.index) {
            session.alternate_reference = false;
            session.selected_region = None;
            session.pan = (0, 0);
        }
        Ok(())
    }

    /// Pane-local character cell for a terminal coordinate inside the pane.
    fn pane_cell(&self, term_x: u16, term_y: u16) -> Option<(i32, i32)> {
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
    fn region_label_at(&self, term_x: u16, term_y: u16) -> Option<usize> {
        if !self.overlay_on {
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

    fn pane_pointer(&self, term_x: u16, term_y: u16) -> Option<(i32, i32)> {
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
    fn pane_screen_square_clamped(&self, term_x: u16, term_y: u16) -> Option<(i32, i32)> {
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

    fn frame_square_bounds(&self) -> (i32, i32) {
        let view = self.current();
        let squares_wide = view.after.len() / 2;
        let height = view.after.first().map_or(0, Vec::len);
        (
            squares_wide.saturating_sub(1) as i32,
            height.saturating_sub(1) as i32,
        )
    }

    fn update_region_drag(&mut self, sx: i32, sy: i32) -> bool {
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

    fn classify_region_drag(&self, index: usize, sx: i32, sy: i32) -> RegionDrag {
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

    fn handle_golden_mouse(&mut self, mouse: MouseInput) -> Action {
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
                        self.selected_golden_region = Some(index);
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
                        self.selected_golden_region = None;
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
                        start_pan: self.pan,
                    });
                    Action::Redraw
                }
                Some(MouseButton::Middle) => {
                    if let Some((sx, sy)) = self.pane_screen_square(x, y) {
                        let target = self.golden_region_at(sx, sy).or_else(|| {
                            self.current().golden_regions.iter().rposition(|r| {
                                sx >= r.bounds[0]
                                    && sx <= r.bounds[2]
                                    && sy >= r.bounds[1]
                                    && sy <= r.bounds[3]
                            })
                        });
                        if let Some(index) = target {
                            let status = self.current().golden_regions[index].status.clone();
                            let number = self.current().golden_regions[index].number;
                            self.push_region_undo();
                            self.current_mut().golden_regions.remove(index);
                            normalize_regions(&mut self.current_mut().golden_regions);
                            self.selected_golden_region = None;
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
                    if new_pan != self.pan {
                        self.pan = new_pan;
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
                    if let Some(index) = self.selected_golden_region {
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
                    if let Some(index) = self.selected_golden_region {
                        if index >= self.current().golden_regions.len() {
                            self.selected_golden_region = None;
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
                    self.selected_golden_region = selected;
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
                    if new_pan != self.pan {
                        self.pan = new_pan;
                    }
                    Action::Redraw
                }
                None => Action::None,
            },
            MouseKind::WheelUp | MouseKind::WheelDown => Action::None,
        }
    }

    fn notify(&mut self, text: impl Into<String>, level: MessageLevel) {
        self.message = Some(text.into());
        self.message_level = level;
    }

    fn cycle_region_selection(&mut self, delta: i32) {
        let count = self.current().golden_regions.len();
        if count == 0 {
            self.notify("no regions to select", MessageLevel::Info);
            return;
        }
        let current_pos = self.selected_golden_region.filter(|&index| index < count);
        let next_pos = match current_pos {
            Some(pos) => ((pos as i32 + delta).rem_euclid(count as i32)) as usize,
            None if delta >= 0 => 0,
            None => count - 1,
        };
        self.selected_golden_region = Some(next_pos);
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
        self.gesture = None;
        self.after_pane = None;
        self.message = None;
        self.message_level = MessageLevel::Info;
        self.quit_prompt = false;
        self.confirm_prompt = None;
        self.help_open = false;
        self.help_scroll = 0;
        self.sidebar_resizing = false;
        self.queue_overlay = None;
        self.last.clear();
        self.dirty = true;
        if let Err(error) = self.save_state() {
            self.notify(format!("could not save queue state: {error}"), MessageLevel::Warning);
        }
    }

    fn handle_queue_event(&mut self, event: InputEvent) -> Action {
        let Some(mut modal) = self.queue_overlay.take() else {
            return Action::None;
        };
        if modal.searching {
            match event {
                InputEvent::Key(Key::Esc) => {
                    modal.searching = false;
                    modal.jump = TextBuffer::new();
                    self.queue_overlay = Some(modal);
                    return Action::Redraw;
                }
                InputEvent::Key(Key::Ctrl('c')) => {
                    self.queue_overlay = None;
                    return Action::Redraw;
                }
                InputEvent::Key(Key::Char('\n')) | InputEvent::Key(Key::Char('\r')) => {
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
                InputEvent::Key(key) => {
                    let key_event = termion::event::Event::Key(key);
                    review_ui::edit_buffer(&mut modal.jump, &key_event);
                    self.queue_overlay = Some(modal);
                    return Action::Redraw;
                }
                _ => {
                    self.queue_overlay = Some(modal);
                    return Action::Redraw;
                }
            }
        }
        match event {
            InputEvent::Key(Key::Esc) | InputEvent::Key(Key::Ctrl('c')) => {
                self.queue_overlay = None;
                Action::Redraw
            }
            InputEvent::Key(Key::Char('f')) => {
                modal.filter = modal.filter.next();
                modal.selected = 0;
                self.queue_overlay = Some(modal);
                Action::Redraw
            }
            InputEvent::Key(Key::Char('/')) => {
                modal.searching = true;
                modal.jump = TextBuffer::new();
                self.queue_overlay = Some(modal);
                Action::Redraw
            }
            InputEvent::Key(Key::Down) | InputEvent::Key(Key::Char('j')) => {
                let count = self.queue_filtered_indices(modal.filter).len();
                if count > 0 {
                    modal.selected = (modal.selected + 1).min(count - 1);
                }
                self.queue_overlay = Some(modal);
                Action::Redraw
            }
            InputEvent::Key(Key::Up) | InputEvent::Key(Key::Char('k')) => {
                modal.selected = modal.selected.saturating_sub(1);
                self.queue_overlay = Some(modal);
                Action::Redraw
            }
            InputEvent::Key(Key::Char('\n')) | InputEvent::Key(Key::Char('\r')) => {
                let indices = self.queue_filtered_indices(modal.filter);
                if let Some(index) = indices.get(modal.selected).copied() {
                    self.jump_to(index);
                } else {
                    self.queue_overlay = Some(modal);
                }
                Action::Redraw
            }
            InputEvent::Mouse(mouse)
                if matches!(mouse.kind, MouseKind::WheelUp | MouseKind::WheelDown) =>
            {
                let count = self.queue_filtered_indices(modal.filter).len();
                if count > 0 {
                    let delta = if mouse.kind == MouseKind::WheelUp { -1 } else { 1 };
                    modal.selected =
                        (modal.selected as i32 + delta).clamp(0, count as i32 - 1) as usize;
                }
                self.queue_overlay = Some(modal);
                Action::Redraw
            }
            _ => {
                self.queue_overlay = Some(modal);
                Action::Redraw
            }
        }
    }

    fn hint_lines(&self) -> Vec<String> {
        let mut lines = keymap::contextual_lines(
            self.term_width,
            self.focus,
            self.create_good,
        );
        // Reserve the tallest focus hint strip so switching focus never jumps
        // the sidebar/pane geometry under the mouse.
        let max_lines = [Focus::Editor, Focus::Image, Focus::Regions, Focus::Queue, Focus::Llm]
            .iter()
            .map(|focus| {
                keymap::contextual_lines(self.term_width, *focus, self.create_good).len()
            })
            .max()
            .unwrap_or(1);
        while lines.len() < max_lines {
            lines.push(String::new());
        }
        lines
    }

    fn status_height(&self) -> u16 {
        if self.message.is_some()
            && matches!(self.message_level, MessageLevel::Warning | MessageLevel::Error)
        {
            2
        } else {
            1
        }
    }

    fn main_bottom(&self) -> u16 {
        let hints = self.hint_lines().len() as u16;
        self.term_height.saturating_sub(hints + self.status_height())
    }

    fn sidebar_width(&self) -> Option<u16> {
        if self.term_width < 60 {
            return None;
        }
        let max_width = self.term_width.saturating_sub(40).max(20);
        let default = (self.term_width / 3).clamp(24, 60);
        let width = self.sidebar_width.unwrap_or(default);
        Some(width.clamp(20, max_width))
    }

    /// Always-present right-hand sidebar (dimensions can be adjusted by
    /// dragging its frame). It is still omitted only on terminals too small to
    /// keep any usable image area.
    fn sidebar_rect(&self) -> Option<Rect> {
        let width = self.sidebar_width()?;
        if self.term_width.saturating_sub(width) < 40 {
            return None;
        }
        let main_bottom = self.main_bottom();
        if main_bottom <= 1 {
            return None;
        }
        let height = main_bottom.saturating_sub(1);
        if height < 12 {
            return None;
        }
        Some(Rect {
            x: self.term_width - width,
            y: 1,
            width,
            height,
        })
    }

    fn sidebar_panes(&self) -> Option<SidebarPanes> {
        let rect = self.sidebar_rect()?;
        let min_h = 3u16;
        let total_min = min_h * 4;
        if rect.height < total_min {
            return None;
        }
        let extra = rect.height - total_min;
        // Selected pane gets about two thirds of the extra space; the other
        // three split the remainder evenly so all four frames feel like peers.
        let expanded_extra = (extra as u32 * 2 / 3) as u16;
        let rest_extra = extra - expanded_extra;
        let base_extra = rest_extra / 3;
        let mut remainder = rest_extra % 3;
        let order = [Focus::Editor, Focus::Regions, Focus::Queue, Focus::Llm];
        let mut heights = [min_h; 4];
        for (index, pane) in order.iter().enumerate() {
            let mut bonus = if *pane == self.sidebar_expanded {
                expanded_extra
            } else {
                base_extra
            };
            if *pane != self.sidebar_expanded && remainder > 0 {
                bonus += 1;
                remainder -= 1;
            }
            heights[index] = min_h + bonus;
        }
        let x = rect.x;
        let width = rect.width;
        let y0 = rect.y;
        let notes = Rect { x, y: y0, width, height: heights[0] };
        let regions = Rect { x, y: y0 + heights[0], width, height: heights[1] };
        let queue = Rect {
            x,
            y: y0 + heights[0] + heights[1],
            width,
            height: heights[2],
        };
        let llm = Rect {
            x,
            y: y0 + heights[0] + heights[1] + heights[2],
            width,
            height: heights[3],
        };
        Some(SidebarPanes { notes, regions, queue, llm })
    }

    fn sidebar_pane_rect(&self, pane: Focus) -> Option<Rect> {
        let panes = self.sidebar_panes()?;
        Some(match pane {
            Focus::Editor => panes.notes,
            Focus::Regions => panes.regions,
            Focus::Queue => panes.queue,
            Focus::Llm => panes.llm,
            Focus::Image => return None,
        })
    }

    fn notes_rect(&self) -> Option<Rect> {
        self.sidebar_pane_rect(Focus::Editor)
    }

    fn sidebar_pane_hit(&self, pos_x: u16, pos_y: u16) -> Option<(Focus, Rect)> {
        let panes = self.sidebar_panes()?;
        for (focus, rect) in [
            (Focus::Editor, panes.notes),
            (Focus::Regions, panes.regions),
            (Focus::Queue, panes.queue),
            (Focus::Llm, panes.llm),
        ] {
            if rect.contains(pos_x, pos_y) {
                return Some((focus, rect));
            }
        }
        None
    }

    fn on_sidebar_frame(&self, pos_x: u16, pos_y: u16) -> bool {
        let Some(rect) = self.sidebar_rect() else {
            return false;
        };
        if pos_y < rect.y || pos_y >= rect.y + rect.height {
            return false;
        }
        let left = rect.x;
        pos_x == left || pos_x.saturating_add(1) == left
    }

    fn resize_sidebar_to(&mut self, pos_x: u16) {
        let max_width = self.term_width.saturating_sub(40).max(20);
        let width = self
            .term_width
            .saturating_sub(pos_x)
            .clamp(20, max_width);
        self.sidebar_width = Some(width);
    }

    fn llm_lines(&self, width: usize) -> Vec<String> {
        let analysis = &self.current().analysis;
        if analysis.trim().is_empty() {
            return vec!["(no llm notes)".to_string()];
        }
        if !self.current().analysis_expanded {
            return vec![format!(
                "({} lines hidden — ^a to show)",
                analysis.lines().count()
            )];
        }
        let width = width.max(1);
        let mut lines = Vec::new();
        for raw in analysis.lines() {
            if raw.trim().is_empty() {
                lines.push(String::new());
            } else {
                lines.extend(wrap_text(raw, width));
            }
        }
        if lines.is_empty() {
            lines.push(String::new());
        }
        lines
    }

    fn scroll_pane(&mut self, pane: Focus, delta: i32) {
        let Some(rect) = self.sidebar_pane_rect(pane) else {
            return;
        };
        let inner = rect.inner();
        let inner_h = inner.height.max(1) as usize;
        match pane {
            Focus::Regions => {
                let lines = self.current().golden_regions.len().max(1);
                let max = lines.saturating_sub(inner_h);
                self.regions_scroll =
                    (self.regions_scroll as i32 + delta).clamp(0, max as i32) as usize;
                if let Some(session) = self.sessions.get_mut(self.index) {
                    session.regions_scroll = self.regions_scroll;
                }
            }
            Focus::Queue => {
                let lines = self.views.len().max(1);
                let max = lines.saturating_sub(inner_h);
                self.queue_scroll =
                    (self.queue_scroll as i32 + delta).clamp(0, max as i32) as usize;
                if let Some(session) = self.sessions.get_mut(self.index) {
                    session.queue_scroll = self.queue_scroll;
                }
            }
            Focus::Llm => {
                let lines = self.llm_lines(inner.width as usize).len();
                let max = lines.saturating_sub(inner_h);
                self.llm_scroll =
                    (self.llm_scroll as i32 + delta).clamp(0, max as i32) as usize;
                if let Some(session) = self.sessions.get_mut(self.index) {
                    session.llm_scroll = self.llm_scroll;
                }
            }
            Focus::Editor | Focus::Image => {}
        }
    }

    fn clamp_sidebar_scrolls(&mut self) {
        for pane in [Focus::Regions, Focus::Queue, Focus::Llm] {
            self.scroll_pane(pane, 0);
        }
    }

    fn scroll_focused_pane(&mut self, direction: i32, page: bool) -> Action {
        match self.focus {
            Focus::Image => Action::None,
            Focus::Editor => {
                let Some(rect) = self.notes_rect() else {
                    return Action::None;
                };
                let width = rect.inner().width as usize;
                let steps = if page {
                    rect.inner().height.max(1) as usize
                } else {
                    1
                };
                let key = if direction < 0 { Key::Up } else { Key::Down };
                let mut changed = false;
                for _ in 0..steps {
                    if review_ui::edit_buffer_with_width(
                        &mut self.editor,
                        &termion::event::Event::Key(key),
                        Some(width),
                    ) {
                        changed = true;
                    }
                }
                if changed {
                    Action::Redraw
                } else {
                    Action::None
                }
            }
            pane => {
                let inner_h = self
                    .sidebar_pane_rect(pane)
                    .map(|rect| rect.inner().height.max(1) as i32)
                    .unwrap_or(1);
                let delta = if page {
                    direction * inner_h.saturating_sub(1).max(1)
                } else {
                    direction * 3
                };
                self.scroll_pane(pane, delta);
                Action::Redraw
            }
        }
    }

    fn resize(&mut self, term_width: u16, term_height: u16) {
        self.term_width = term_width;
        self.term_height = term_height;
        self.last.clear();
        self.dirty = true;
    }

    fn handle_event(&mut self, event: impl Into<InputEvent>) -> Action {
        let event = event.into();
        let action = self.handle_event_inner(event);
        self.sync_auto_approved();
        action
    }

    fn handle_event_inner(&mut self, event: InputEvent) -> Action {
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
        if let Some(prompt) = self.confirm_prompt {
            match event {
                InputEvent::Key(Key::Char('y')) => {
                    self.confirm_prompt = None;
                    return match prompt {
                        ConfirmPrompt::DeleteSnapshot => self.delete_current_snapshot_confirmed(),
                        ConfirmPrompt::ReplaceSavedNote { delete } => self.apply_saved_note(delete),
                    };
                }
                InputEvent::Key(Key::Esc) | InputEvent::Key(Key::Ctrl('c')) => {
                    self.confirm_prompt = None;
                    self.notify("cancelled", MessageLevel::Info);
                    return Action::Redraw;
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
        if self.queue_overlay.is_none() {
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
        }
        if self.queue_overlay.is_some() {
            return self.handle_queue_event(event);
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
                        self.pan = (0, 0);
                        self.notify("view pan reset", MessageLevel::Info);
                        return Action::Redraw;
                    }
                }
            }
            if self.pan != (0, 0) {
                self.pan = (0, 0);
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
                        self.notes_tail_cursor = false;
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
                                &mut self.editor,
                                &termion::event::Event::Key(key),
                                Some(width),
                            );
                        }
                        return Action::Redraw;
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
                            self.notes_tail_cursor = review_ui::editor_click_cursor_with_tail(
                                &mut self.editor,
                                inner.width as usize,
                                inner.height as usize,
                                click_col,
                                click_row,
                                self.notes_tail_cursor,
                            );
                        }
                        Focus::Regions => {
                            let inner = rect.inner();
                            let row =
                                pos_y.saturating_sub(inner.y) as usize + self.regions_scroll;
                            if row < self.current().golden_regions.len() {
                                self.selected_golden_region = Some(row);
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
                    self.notes_tail_cursor = false;
                    self.editor.move_word_left();
                    return Action::Redraw;
                }
                InputEvent::WordRight => {
                    self.notes_tail_cursor = false;
                    self.editor.move_word_right();
                    return Action::Redraw;
                }
                InputEvent::DeleteWordBack => {
                    self.notes_tail_cursor = false;
                    self.editor.delete_word_back();
                    return Action::Redraw;
                }
                InputEvent::DeleteWordForward => {
                    self.notes_tail_cursor = false;
                    self.editor.delete_word_forward();
                    return Action::Redraw;
                }
                InputEvent::BufferStart => {
                    self.notes_tail_cursor = false;
                    self.editor.buffer_start();
                    return Action::Redraw;
                }
                InputEvent::BufferEnd => {
                    self.notes_tail_cursor = false;
                    self.editor.buffer_end();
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
                if self.notes_tail_cursor {
                    match key {
                        Key::Char('\n') | Key::Char('\r') => {
                            self.editor.insert_newline();
                            self.notes_tail_cursor = false;
                            return Action::Redraw;
                        }
                        Key::Char(ch) if !ch.is_control() => {
                            self.editor.insert_newline();
                            self.notes_tail_cursor = false;
                            self.editor.insert_char(ch);
                            return Action::Redraw;
                        }
                        Key::Backspace => {
                            self.notes_tail_cursor = false;
                            return Action::Redraw;
                        }
                        _ => {
                            self.notes_tail_cursor = false;
                        }
                    }
                }
                let width = self
                    .notes_rect()
                    .map(|rect| rect.inner().width as usize)
                    .unwrap_or(self.term_width.max(1) as usize);
                let key_event = termion::event::Event::Key(key);
                if review_ui::edit_buffer_with_width(&mut self.editor, &key_event, Some(width)) {
                    Action::Redraw
                } else {
                    Action::None
                }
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
                Key::Char('u') => self.dispatch_command(keymap::Command::Undo),
                Key::Char('[') => self.dispatch_command(keymap::Command::CyclePrev),
                Key::Char(']') => self.dispatch_command(keymap::Command::CycleNext),
                _ => Action::None,
            },
            Focus::Queue => match key {
                Key::Up | Key::Char('k') => {
                    self.scroll_pane(Focus::Queue, -1);
                    Action::Redraw
                }
                Key::Down | Key::Char('j') => {
                    self.scroll_pane(Focus::Queue, 1);
                    Action::Redraw
                }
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

    fn dispatch_command(&mut self, command: keymap::Command) -> Action {
        use keymap::Command;
        match command {
            Command::DeleteSnapshot => {
                self.confirm_prompt = Some(ConfirmPrompt::DeleteSnapshot);
                Action::Redraw
            }
            Command::ReplaceSavedNote => {
                if !self.current().has_persisted_note {
                    self.notify(
                        "no saved note to replace/delete; edit the notes pane and ^s to save",
                        MessageLevel::Warning,
                    );
                    return Action::Redraw;
                }
                let current = self.editor.text();
                let delete = current.trim().is_empty()
                    || current.trim_end() == self.note_baseline.trim_end();
                self.confirm_prompt = Some(ConfirmPrompt::ReplaceSavedNote { delete });
                Action::Redraw
            }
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
            Command::Next => {
                if self.index + 1 >= self.views.len()
                    && (self.has_unsaved_edits() || self.has_hidden_unsaved_edits())
                {
                    self.quit_prompt = true;
                    let message = self.quit_prompt_message();
                    self.notify(message, MessageLevel::Warning);
                    Action::Redraw
                } else {
                    Action::Next
                }
            }
            Command::Previous => {
                if self.index == 0 {
                    self.notify("already at first snapshot", MessageLevel::Info);
                    Action::Redraw
                } else {
                    Action::Previous
                }
            }
            Command::ToggleAlternate => {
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
            Command::Queue => {
                let filter = QueueFilter::All;
                let indices = self.queue_filtered_indices(filter);
                let selected = indices
                    .iter()
                    .position(|&index| index == self.index)
                    .unwrap_or(0);
                let lines = (0..self.views.len())
                    .map(|index| self.queue_entry_line(index))
                    .collect();
                self.queue_overlay = Some(QueueModal {
                    filter,
                    selected,
                    jump: TextBuffer::new(),
                    searching: false,
                    lines,
                });
                Action::Redraw
            }
            Command::NewGame => self.create_game_snapshot(),
            Command::NewSelf => self.create_self_snapshot(),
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
            Command::ToggleApproved => self.toggle_approved(),
            Command::ToggleOverlay => {
                self.overlay_on = !self.overlay_on;
                self.notify(
                    format!("overlay {}", if self.overlay_on { "on" } else { "off" }),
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
                if let Some(index) = self.selected_golden_region.take() {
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
            Command::CyclePrev => {
                self.cycle_region_selection(-1);
                Action::Redraw
            }
            Command::CycleNext => {
                self.cycle_region_selection(1);
                Action::Redraw
            }
            Command::Undo => self.undo_region_edit(),
            Command::PageUp => self.scroll_focused_pane(-1, true),
            Command::PageDown => self.scroll_focused_pane(1, true),
            Command::ToggleAnalysis => {
                let expanded = !self.current().analysis_expanded;
                self.current_mut().analysis_expanded = expanded;
                refresh_view_document(self.current_mut());
                self.notify(
                    if expanded {
                        "LLM analysis expanded"
                    } else {
                        "LLM analysis collapsed"
                    },
                    MessageLevel::Info,
                );
                Action::Redraw
            }
        }
    }

    fn format_save_message(&self, outcome: &NoteOutcome) -> String {
        let view = self.current();
        let note = match outcome {
            NoteOutcome::Saved { chars, .. } => format!("{chars}-char note"),
            NoteOutcome::Skipped { .. } => "no note".to_string(),
        };
        let destination = if view.solved {
            if view.kind == SnapshotKind::Game
                && matches!(view.approval.state, ApprovalState::Approved { .. })
            {
                "solved/ (archive approved)"
            } else {
                "solved/"
            }
        } else {
            "open"
        };
        format!("saved #{}: {} -> {}", view.number, note, destination)
    }

    /// Apply one input event and its loop-level side effects without drawing.
    /// Returns `(outcomes, should_exit)`. The TUI loop and in-process harness
    /// both use this path, so save/message/navigation behavior cannot diverge.
    fn process_event(&mut self, event: impl Into<InputEvent>) -> (Vec<NoteOutcome>, bool) {
        let event = event.into();
        let action = self.handle_event(event);
        if !matches!(action, Action::None) {
            self.dirty = true;
        }
        match action {
            Action::None | Action::Redraw => (Vec::new(), false),
            Action::SaveAndNext => match self.save_current_snapshot() {
                Ok(outcome) => {
                    let message = self.format_save_message(&outcome);
                    self.last_result = Some(message.clone());
                    self.dirty = true;
                    if self.index + 1 < self.views.len() {
                        if self.advance() {
                            self.notify(message, MessageLevel::Success);
                        }
                    } else {
                        self.notify(message, MessageLevel::Success);
                    }
                    (vec![outcome], false)
                }
                Err(error) => {
                    self.notify(format!("save failed: {error}"), MessageLevel::Error);
                    self.dirty = true;
                    (Vec::new(), false)
                }
            },
            Action::Next => {
                if self.advance() {
                    (Vec::new(), false)
                } else {
                    let mut outcomes = Vec::new();
                    outcomes.append(&mut self.pending_outcomes);
                    (outcomes, true)
                }
            }
            Action::Previous => {
                self.retreat();
                (Vec::new(), false)
            }
            Action::Cancel => {
                let mut outcomes = Vec::new();
                outcomes.append(&mut self.pending_outcomes);
                (outcomes, true)
            }
        }
    }

    fn current_metrics(&mut self) -> SnapshotMetrics {
        let index = self.index;
        let alternate = self.alternate_reference;
        let revision = self.current().state_revision;
        if let Some((cached_index, cached_alternate, cached_revision, metrics)) = &self.metrics_cache {
            if *cached_index == index
                && *cached_alternate == alternate
                && *cached_revision == revision
            {
                return metrics.clone();
            }
        }
        let metrics = self.current().metrics(alternate);
        self.metrics_computations += 1;
        self.metrics_cache = Some((index, alternate, revision, metrics.clone()));
        metrics
    }

    fn draw(&mut self, out: &mut impl Write) -> Result<(), String> {
        if !self.dirty {
            return Ok(());
        }
        self.dirty = false;
        if self.views.is_empty() || self.term_width == 0 || self.term_height == 0 {
            return Ok(());
        }

        let mut cells: HashMap<(u16, u16), Glyph> = HashMap::new();
        for x in 0..self.term_width {
            for y in 0..self.term_height {
                cells.insert((x, y), blank_glyph());
            }
        }

        let hint_lines = self.hint_lines();
        let hints_height = hint_lines.len() as u16;
        let main_bottom = self.main_bottom();
        let sidebar = self.sidebar_rect();
        let left_width = sidebar.map_or(self.term_width, |rect| rect.x);
        self.clamp_sidebar_scrolls();

        let metrics = self.current_metrics();
        let title = self.title_for(&metrics);
        self.put_line(&mut cells, 0, &title, TITLE_FG, TITLE_BG);

        let (drag_preview, drag_good) = match self.gesture {
            Some(Gesture::Create {
                anchor,
                current,
                good,
            }) => (
                Some([
                    anchor.0.min(current.0),
                    anchor.1.min(current.1),
                    anchor.0.max(current.0),
                    anchor.1.max(current.1),
                ]),
                good,
            ),
            _ => (None, false),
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
            let reference = view.active_reference(self.alternate_reference);
            let reference_name = reference.label();
            let frame_width = reference.buffer.len();
            let frame_height = reference.buffer.first().map_or(0, Vec::len);
            let region_cols = left_width as usize;
            let rows = main_bottom.saturating_sub(2) as usize;
            let show_diff = metrics.breakdown.total() > 0;
            let candidate_pane = if view.solved
                && reference.kind == ReferenceKind::Approved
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
            let base_crop = window_crop(
                frame_width,
                frame_height,
                pane_width,
                pane_height,
                focus,
            );
            let (crop, applied_pan) = pan_crop(base_crop, frame_width, frame_height, self.pan);
            let pane_width = crop.width();
            let pane_height = crop.height();
            let tints = self
                .overlay_on
                .then(|| build_overlay_tints(&crop, &view.golden_regions, self.selected_golden_region));
            let drag_tint = (
                review_ui::REGION_DRAG_TINT,
                review_ui::REGION_DRAG_TINT_STRENGTH,
            );
            let build = |source: &[Vec<Glyph>]| {
                build_overlay_pane_with_tints(
                    source,
                    &crop,
                    &view.golden_regions,
                    self.overlay_on,
                    self.selected_golden_region,
                    view.next_golden_region_number,
                    drag_good,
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
                let off_view = off_crop_diff_count(reference.buffer, &view.after, &crop);
                let diff_label = if metrics.breakdown.ignored > 0 {
                    format!(
                        "diff g{} k{} i{}",
                        metrics.breakdown.gated, metrics.breakdown.known_bad, metrics.breakdown.ignored
                    )
                } else {
                    format!(
                        "diff g{} k{}",
                        metrics.breakdown.gated, metrics.breakdown.known_bad
                    )
                };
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
        self.pan = applied_pan;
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
                        cells.insert((x, y), Glyph::new('│', sep_fg, sep_bg));
                    }
                }
            } else {
                for i in 0..origins.len().saturating_sub(1) {
                    let y = origins[i].1 + pane_height as u16;
                    if y >= main_bottom {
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

        if sidebar.is_some() {
            self.draw_sidebar(&mut cells);
        }

        if self.focus == Focus::Image {
            if let Some(rect) = sidebar {
                dim_cells_rect(&mut cells, rect.x, rect.y, rect.width, rect.height);
            }
        } else {
            // The image view stays full color even while a sidebar pane has
            // focus; only inactive sidebar panes dim relative to the active one.
            if let Some(panes) = self.sidebar_panes() {
                for (pane, rect) in [
                    (Focus::Editor, panes.notes),
                    (Focus::Regions, panes.regions),
                    (Focus::Queue, panes.queue),
                    (Focus::Llm, panes.llm),
                ] {
                    if pane != self.focus {
                        dim_cells_rect(&mut cells, rect.x, rect.y, rect.width, rect.height);
                    }
                }
            }
        }

        let selected_detail = self.selected_golden_region.and_then(|index| {
            self.current().golden_regions.get(index).map(|region| {
                format!(
                    "#{} {} [{}:{}:{}:{}]",
                    region.number,
                    region.status,
                    region.bounds[0],
                    region.bounds[1],
                    region.bounds[2],
                    region.bounds[3],
                )
            })
        });
        let default_line = if let Some(result) = &self.last_result {
            format!("last: {result}")
        } else if metrics.breakdown.total() == 0
            && self.current().golden_regions.is_empty()
            && !self.current().has_persisted_note
            && self.current().analysis.trim().is_empty()
            && !self.note_dirty()
        {
            "no visual difference — type notes, drag regions, ^s save, ? help".to_string()
        } else if self.overlay_on {
            "legend: red bad region  green good region  cyan drag  yellow selected"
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
        let status_height = self.status_height();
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

        if let Some(prompt) = self.confirm_prompt {
            let view = self.current();
            let (title, lines) = match prompt {
                ConfirmPrompt::DeleteSnapshot => {
                    let dirty = self.has_unsaved_edits() || self.has_hidden_unsaved_edits();
                    let action = if view.in_memory {
                        format!("Remove unsaved in-memory snapshot #{}?", view.number)
                    } else {
                        format!("Delete snapshot #{} from disk?", view.number)
                    };
                    let mut lines = vec![action];
                    if dirty {
                        lines.push("Unsaved draft edits will be discarded.".to_string());
                    }
                    lines.push("y: delete snapshot   Esc: stay".to_string());
                    ("Delete snapshot", lines)
                }
                ConfirmPrompt::ReplaceSavedNote { delete } => {
                    if delete {
                        (
                            "Delete saved note",
                            vec![
                                format!("Delete the saved note for snapshot #{}?", view.number),
                                "The notes editor is empty; ^d reverts unsaved edits.".to_string(),
                                "y: delete saved note   Esc: stay".to_string(),
                            ],
                        )
                    } else {
                        (
                            "Replace saved note",
                            vec![
                                format!("Replace the saved note for snapshot #{} with the notes editor?", view.number),
                                "The original note will be overwritten.".to_string(),
                                "y: replace saved note   Esc: stay".to_string(),
                            ],
                        )
                    }
                }
            };
            ui::draw_modal_box(&mut cells, self.term_width, self.term_height, title, &lines, 82);
        } else if self.quit_prompt {
            let lines = vec![
                "Unsubmitted in-memory edits will be lost if discarded.".to_string(),
                "s: save all dirty snapshots & quit   d: discard all & quit   Esc: stay".to_string(),
            ];
            ui::draw_modal_box(&mut cells, self.term_width, self.term_height, "Quit with unsaved edits", &lines, 76);
        } else if let Some(queue) = self.queue_overlay.clone() {
            self.draw_queue_modal(&mut cells, &queue);
        } else if self.help_open {
            self.draw_help_modal(&mut cells);
        }

        // Emit changed cells in row-major order, coalescing cursor moves and
        // SGR color changes so full redraws stay compact over slow terminals.
        let mut previous_style: Option<Glyph> = None;
        let mut last_written: Option<(u16, u16)> = None;
        let mut wrote_any = false;
        for y in 0..self.term_height {
            for x in 0..self.term_width {
                let Some(glyph) = cells.get(&(x, y)).copied() else {
                    continue;
                };
                if self.last.get(&(x, y)) == Some(&glyph) {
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

    fn focus_label(&self) -> &'static str {
        match self.focus {
            Focus::Editor => "human notes",
            Focus::Image => "image/regions",
            Focus::Regions => "regions pane",
            Focus::Queue => "queue pane",
            Focus::Llm => "llm notes pane",
        }
    }

    fn draw_sidebar_pane_box(
        &self,
        cells: &mut HashMap<(u16, u16), Glyph>,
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
        for row in 0..rect.height {
            for col in 0..rect.width {
                let (cx, cy) = (rect.x + col, rect.y + row);
                let ch = if row == 0 || row == rect.height - 1 {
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
                let fg = if ch == ' ' { DOC_FG } else { border };
                cells.insert((cx, cy), Glyph::new(ch, fg, DOC_BG));
            }
        }
        for (i, ch) in format!(" {title} ").chars().enumerate() {
            let cx = rect.x + 1 + i as u16;
            if cx >= rect.x + rect.width - 1 {
                break;
            }
            cells.insert((cx, rect.y), Glyph::new(ch, border, DOC_BG));
        }
    }

    fn draw_sidebar(&self, cells: &mut HashMap<(u16, u16), Glyph>) {
        let Some(panes) = self.sidebar_panes() else {
            return;
        };
        let notes_title = if self.focus == Focus::Editor {
            "human notes [editing]"
        } else {
            "human notes"
        };
        review_ui::draw_editor_pane_with_tail(
            cells,
            panes.notes,
            &self.editor,
            notes_title,
            EDITOR_COLORS,
            self.focus == Focus::Editor,
            self.notes_tail_cursor,
        );

        self.draw_sidebar_pane_box(
            cells,
            panes.regions,
            &format!("regions ({})", self.current().golden_regions.len()),
            self.focus == Focus::Regions,
        );
        if let Some(inner) = self.draw_sidebar_content_lines(
            cells,
            panes.regions,
            self.regions_scroll,
            self.current()
                .golden_regions
                .iter()
                .enumerate()
                .map(|(index, region)| {
                    (
                        format!(
                            "#{} {} [{}:{}:{}:{}]",
                            region.number,
                            region.status,
                            region.bounds[0],
                            region.bounds[1],
                            region.bounds[2],
                            region.bounds[3],
                        ),
                        if region.status == "good" {
                            RGB8::new(150, 230, 170)
                        } else {
                            RGB8::new(255, 180, 160)
                        },
                        Some(index) == self.selected_golden_region,
                    )
                })
                .collect::<Vec<_>>(),
            "(no regions)",
        ) {
            let _ = inner;
        }

        let queue_lines: Vec<(String, RGB8, bool)> = (0..self.views.len())
            .map(|index| {
                let view = &self.views[index];
                let note_dirty = self
                    .sessions
                    .get(index)
                    .is_some_and(|session| session.note.text() != session.note_baseline)
                    || (index == self.index && self.note_dirty());
                let dirty = if view.regions_dirty() || note_dirty { " *" } else { "" };
                let reviewed = if self.reviewed.get(index).copied().unwrap_or(false) { "*" } else { " " };
                let marker = if index == self.index { ">" } else { " " };
                (
                    format!(
                        "{marker}{reviewed} {:>4} {} {}{}",
                        view.number,
                        if view.solved { "SOLVED" } else { "OPEN" },
                        if self.index == index { "current" } else { "" },
                        dirty
                    )
                    .trim_end()
                    .to_string(),
                    if index == self.index {
                        RGB8::new(220, 230, 255)
                    } else {
                        DOC_FG
                    },
                    index == self.index,
                )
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
        let _ = self.draw_sidebar_content_lines(
            cells,
            panes.queue,
            self.queue_scroll,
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
        let llm_entries: Vec<(String, RGB8, bool)> = llm_lines
            .into_iter()
            .map(|line| (line, RGB8::new(130, 140, 160), false))
            .collect();
        let _ = self.draw_sidebar_content_lines(
            cells,
            panes.llm,
            self.llm_scroll,
            llm_entries,
            "(no llm notes)",
        );
    }

    /// Draw lines clipped/scrolled inside a sidebar pane's inner rectangle.
    fn draw_sidebar_content_lines(
        &self,
        cells: &mut HashMap<(u16, u16), Glyph>,
        rect: Rect,
        scroll: usize,
        lines: Vec<(String, RGB8, bool)>,
        empty_text: &str,
    ) -> Option<Rect> {
        let inner = rect.inner();
        let width = inner.width as usize;
        let height = inner.height as usize;
        if width == 0 || height == 0 {
            return None;
        }
        if lines.is_empty() {
            ui::put_text_at(
                cells,
                self.term_width,
                self.term_height,
                inner.x,
                inner.y,
                empty_text,
                RGB8::new(130, 140, 160),
                DOC_BG,
                inner.width,
            );
            return Some(inner);
        }
        for (row, (text, fg, selected)) in lines
            .iter()
            .skip(scroll)
            .take(height)
            .enumerate()
        {
            let y = inner.y + row as u16;
            let (fg, bg) = if *selected {
                (
                    review_ui::REGION_SELECTED_LABEL_FG,
                    review_ui::REGION_SELECTED_LABEL_BG,
                )
            } else {
                (*fg, DOC_BG)
            };
            for x in 0..width {
                cells.insert((inner.x + x as u16, y), Glyph::new(' ', fg, bg));
            }
            ui::put_text_at(
                cells,
                self.term_width,
                self.term_height,
                inner.x,
                y,
                text,
                fg,
                bg,
                inner.width,
            );
        }
        Some(inner)
    }

    fn draw_help_modal(&mut self, cells: &mut HashMap<(u16, u16), Glyph>) {
        let main_bottom = self.main_bottom();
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

    fn queue_entry_line(&self, index: usize) -> String {
        let view = &self.views[index];
        let note_dirty = self
            .sessions
            .get(index)
            .is_some_and(|session| session.note.text() != session.note_baseline)
            || (index == self.index && self.note_dirty());
        let metrics = view.metrics(false);
        ui::queue_entry_line(
            view,
            &metrics,
            index,
            index == self.index,
            self.reviewed.get(index).copied().unwrap_or(false),
            note_dirty,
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
            let line = modal
                .lines
                .get(index)
                .cloned()
                .unwrap_or_else(|| self.queue_entry_line(index));
            let prefix = if start + row_offset == selected { ">" } else { " " };
            lines.push(format!("{prefix} {line}"));
        }
        ui::draw_modal_box(cells, self.term_width, self.term_height, "Review queue", &lines, 86);
    }

    #[cfg(test)]
    fn title(&self) -> String {
        let metrics = self.current().metrics(self.alternate_reference);
        self.title_for(&metrics)
    }

    fn title_for(&self, metrics: &SnapshotMetrics) -> String {
        let view = self.current();
        let reference = view.active_reference(self.alternate_reference);
        ui::title_text(&ui::TitleData {
            term_width: self.term_width,
            position: (self.views.len() > 1).then_some((self.index, self.views.len())),
            number: &view.number,
            solved: view.solved,
            dirty_note: self.note_dirty(),
            dirty_regions: view.regions_dirty(),
            approved_flag: self.current_approved(),
            reference_label: reference.label(),
            metrics,
        })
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

static WINCH_WRITE_FD: AtomicI32 = AtomicI32::new(-1);

extern "C" fn handle_sigwinch(_: libc::c_int) {
    let fd = WINCH_WRITE_FD.load(Ordering::Relaxed);
    if fd >= 0 {
        let byte = 1u8;
        unsafe {
            libc::write(fd, &byte as *const u8 as *const libc::c_void, 1);
        }
    }
}


fn run_tui(app: &mut ReviewApp) -> Result<Vec<NoteOutcome>, String> {
    let mut out = MouseTerminal::from(stdout().into_raw_mode().map_err(|error| error.to_string())?);
    let _ = write!(out, "{}{}", ToAlternateScreen, cursor::Hide);

    app.dirty = true;
    let result = tui_loop(app, &mut out);

    let _ = write!(out, "{}", Glyph::reset_colors());
    let _ = write!(out, "{}", cursor::Show);
    let _ = write!(out, "{}", ToMainScreen);
    let _ = out.flush();

    result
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
    cells: &mut HashMap<(u16, u16), Glyph>,
    x: u16,
    y: u16,
    width: u16,
    height: u16,
) {
    for cx in x..x.saturating_add(width) {
        for cy in y..y.saturating_add(height) {
            if let Some(glyph) = cells.get_mut(&(cx, cy)) {
                *glyph = dim_glyph(*glyph);
            }
        }
    }
}

enum TuiEvent {
    Input(InputEvent),
    Resize,
    InputClosed,
}

fn coalesce_input_events(events: Vec<InputEvent>) -> Vec<InputEvent> {
    let mut out: Vec<InputEvent> = Vec::new();
    for event in events {
        if matches!(
            event,
            InputEvent::Mouse(MouseInput {
                kind: MouseKind::Hold,
                ..
            })
        ) {
            if let Some(last) = out.last_mut() {
                if matches!(
                    last,
                    InputEvent::Mouse(MouseInput {
                        kind: MouseKind::Hold,
                        ..
                    })
                ) {
                    *last = event;
                    continue;
                }
            }
        }
        out.push(event);
    }
    out
}

fn tui_loop(app: &mut ReviewApp, out: &mut impl Write) -> Result<Vec<NoteOutcome>, String> {
    let mut outcomes = Vec::new();
    app.draw(out)?;
    let (tx, rx) = mpsc::channel::<TuiEvent>();
    let input_tx = tx.clone();
    input_decode::spawn_stdin_reader(0, move |event| match event {
        InputEvent::Closed => input_tx.send(TuiEvent::InputClosed).is_ok(),
        event => input_tx.send(TuiEvent::Input(event)).is_ok(),
    });
    let mut fds = [0i32; 2];
    let mut resize_state = if unsafe { libc::pipe(fds.as_mut_ptr()) } == 0 {
        let read_fd = fds[0];
        let write_fd = fds[1];
        WINCH_WRITE_FD.store(write_fd, Ordering::SeqCst);
        unsafe {
            libc::fcntl(write_fd, libc::F_SETFD, libc::FD_CLOEXEC);
            libc::fcntl(read_fd, libc::F_SETFD, libc::FD_CLOEXEC);
            libc::fcntl(write_fd, libc::F_SETFL, libc::O_NONBLOCK);
            libc::signal(libc::SIGWINCH, handle_sigwinch as *const () as usize);
        }
        let resize_tx = tx.clone();
        let handle = std::thread::spawn(move || {
            let mut byte = [0u8; 1];
            loop {
                let read = unsafe {
                    libc::read(read_fd, byte.as_mut_ptr() as *mut libc::c_void, 1)
                };
                if read < 0 {
                    if std::io::Error::last_os_error().kind()
                        == std::io::ErrorKind::Interrupted
                    {
                        continue;
                    }
                    break;
                }
                if read == 0 {
                    break;
                }
                if resize_tx.send(TuiEvent::Resize).is_err() {
                    break;
                }
            }
            unsafe {
                libc::close(read_fd);
            }
        });
        Some((write_fd, handle))
    } else {
        None
    };
    drop(tx);

    let result = (|| -> Result<Vec<NoteOutcome>, String> {
        loop {
            let first = match rx.recv() {
                Ok(message) => message,
                Err(_) => break,
            };
            let mut batch = vec![first];
            batch.extend(rx.try_iter());
            let mut input = Vec::new();
            let mut closed = false;
            for message in batch {
                match message {
                    TuiEvent::Resize => {}
                    TuiEvent::InputClosed => closed = true,
                    TuiEvent::Input(event) => input.push(event),
                }
            }
            if let Ok((width, height)) = terminal_size() {
                if (width, height) != (app.term_width, app.term_height) {
                    app.resize(width, height);
                }
            }
            if app.dirty {
                app.draw(out)?;
            }
            for event in coalesce_input_events(input) {
                if matches!(event, InputEvent::Unsupported) {
                    continue;
                }
                let (new_outcomes, should_exit) = app.process_event(event);
                outcomes.extend(new_outcomes);
                if should_exit {
                    return Ok(outcomes);
                }
                if app.dirty {
                    app.draw(out)?;
                }
            }
            if closed {
                break;
            }
        }
        Ok(outcomes)
    })();

    WINCH_WRITE_FD.store(-1, Ordering::SeqCst);
    unsafe {
        libc::signal(libc::SIGWINCH, libc::SIG_DFL);
    }
    if let Some((write_fd, handle)) = resize_state.take() {
        unsafe {
            libc::close(write_fd);
        }
        let _ = handle.join();
    }
    result
}

#[cfg(test)]
mod tests {
    use super::*;
    use super::harness::TestSession;
    use termion::event::{Event, MouseButton, MouseEvent};
    use game::review_ui::tint_glyph;
    use terminal_rendering::{ScreenBufferSquare, WorldSquare};

    fn approval_fields(
        snapshot_dir: &Path,
        saved_text: &str,
    ) -> Result<(String, String, Option<Vec<Vec<Glyph>>>), String> {
        let info = load_approval_info(snapshot_dir, saved_text, None)?;
        Ok((info.state.short_label(), info.detail, info.archived))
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
            has_persisted_note: false,
            golden_regions: Vec::new(),
            golden_regions_baseline: Vec::new(),
            next_golden_region_number: 1,
            undo_stack: Vec::new(),
            approval: ApprovalInfo::default(),
            analysis: String::new(),
            analysis_expanded: true,
            state_revision: 0,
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
        assert_eq!(app.focus, Focus::Editor);
        app.term_width = 80;
        app.term_height = 24;
        let editor = app.notes_rect().expect("sidebar notes pane");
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
        use termion::event::{Event, MouseButton, MouseEvent};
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
        match app.gesture {
            Some(Gesture::Create {
                anchor,
                current,
                good: false,
            }) => {
                assert_eq!(anchor, (1, 1));
                assert_eq!(current, (3, 2));
            }
            other => panic!("expected creation gesture, got {other:?}"),
        }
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
        use termion::event::{Event, MouseButton, MouseEvent};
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
        let drag = |app: &mut ReviewApp, x0: i32, y0: i32, x1: i32, y1: i32| {
            let t = |sx: i32, sy: i32| ((2 * sx + 1) as u16, (sy + 3) as u16);
            let (tx0, ty0) = t(x0, y0);
            let (tx1, ty1) = t(x1, y1);
            app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, tx0, ty0)));
            app.handle_event(Event::Mouse(MouseEvent::Hold(tx1, ty1)));
            app.handle_event(Event::Mouse(MouseEvent::Release(tx1, ty1)));
        };
        for y in [1, 2, 3] {
            drag(&mut app, 1, y, 2, y);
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
        let term = |sx: i32, sy: i32| ((2 * sx + 1) as u16, (sy + 3) as u16);
        let (cx, cy) = term(1, 2);
        app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, cx, cy)));
        app.handle_event(Event::Mouse(MouseEvent::Release(cx, cy)));
        app.handle_event(Event::Key(Key::Char('x')));
        assert_eq!(
            app.views[0]
                .golden_regions
                .iter()
                .map(|r| r.number)
                .collect::<Vec<_>>(),
            vec![1, 3]
        );
        drag(&mut app, 3, 4, 4, 4);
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
    fn ctrl_r_toggles_reference_when_alternate_differs() {
        let dir = temp_dir("keys");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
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
        let pane = build_overlay_pane(&before, &crop, &[], true, None, 1, false, None);
        let diff = build_diff_pane(&before, &after, &crop, &[]);
        assert_eq!(pane.len(), crop.width());
        assert_eq!(pane[0].len(), crop.height());
        assert_eq!(diff.len(), pane.len());
        assert_eq!(diff[0].len(), pane[0].len());
    }

    #[test]
    fn transparent_bg_flag_does_not_count_as_a_visible_diff() {
        let a = Glyph::new(' ', RGB8::new(255, 255, 255), RGB8::new(10, 20, 30));
        let b = a.with_transparent_bg(true);
        assert!(glyphs_visibly_equal(&a, &b));
        assert_eq!(diff_pane_count(&vec![vec![a]], &vec![vec![b]]), 0);
    }

    #[test]
    fn overlay_pane_tints_only_bad_region_cells() {
        let (width, height) = (6, 6);
        let source = vec![vec![blank_glyph(); height]; width];
        let crop = Crop { x0: 0, x1: width, y0: 0, y1: height };
        let regions = [debug::GoldenRegion {
            number: 1,
            bounds: [1, 1, 1, 1],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        }];
        let pane = build_overlay_pane(&source, &crop, &regions, true, None, 2, false, None);
        assert_eq!(pane[0][0], blank_glyph(), "unmarked cell is untouched");
        assert_ne!(pane[2][1], blank_glyph(), "marked region cell is tinted");
    }

    #[test]
    fn note_edit_replaces_the_human_description_directly() {
        let dir = temp_dir("note");
        std::fs::write(dir.join("notes.md"), "# Issue 0042\n\noriginal body\n").unwrap();
        let outcome = save_note(&dir, "0042", "  edited body  ").unwrap();
        let text = std::fs::read_to_string(dir.join("notes.md")).unwrap();
        std::fs::remove_dir_all(&dir).ok();
        assert_eq!(text, "  edited body\n");
        assert!(matches!(outcome, NoteOutcome::Saved { .. }));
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
    fn note_save_creates_notes_file_when_absent() {
        let dir = temp_dir("absent");
        let outcome = save_note(&dir, "0042", "a real note").unwrap();
        let text = std::fs::read_to_string(dir.join("notes.md")).unwrap();
        std::fs::remove_dir_all(&dir).ok();
        assert_eq!(text, "a real note\n");
        assert!(matches!(outcome, NoteOutcome::Saved { .. }));
    }

    #[test]
    fn loading_a_snapshot_puts_the_human_description_in_the_editor_at_the_end() {
        let dir = temp_dir("load_note");
        std::fs::write(dir.join("notes.md"), "# Issue 0001\n\noriginal\n").unwrap();
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.term_width = 100;
        app.term_height = 30;
        assert_eq!(app.editor.text(), "# Issue 0001\n\noriginal\n");
        assert!(!app.note_dirty(), "loaded description must start clean");
        app.handle_event(Event::Key(Key::Char('!')));
        assert_eq!(app.editor.text(), "# Issue 0001\n\noriginal\n!");
        let outcome = save_note(&dir, "0001", &app.editor.text()).unwrap();
        assert!(matches!(outcome, NoteOutcome::Saved { .. }));
        assert_eq!(
            std::fs::read_to_string(dir.join("notes.md")).unwrap(),
            "# Issue 0001\n\noriginal\n!\n"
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
            max_region_number: 0,
        };
        let mut app = ReviewApp::new_golden(vec![view]);
        app.term_width = 200;
        let primary = app.title();
        assert!(primary.contains("ref=approved"), "{primary}");
        assert_eq!(app.current_metrics().candidate_delta, Some(4));
        app.handle_event(Event::Key(Key::Ctrl('r')));
        let alternate = app.title();
        assert!(alternate.contains("ref=candidate"), "{alternate}");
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
            app.handle_event(Event::Key(Key::Ctrl('p'))),
            Action::Previous
        ));
        app.retreat();
        assert_eq!(app.editor.text(), "hi");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn ctrl_s_requests_save_and_next() {
        let dir = temp_dir("save_next_key");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false), dummy_view(&dir, false)]);
        app.handle_event(Event::Key(Key::Char('n')));
        assert!(matches!(
            app.handle_event(Event::Key(Key::Ctrl('s'))),
            Action::SaveAndNext
        ));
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
    fn good_overlay_masks_bad_region_tint() {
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
        let pane = build_overlay_pane(&source, &crop, &regions, true, None, 4, false, None);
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
        let label_row = (0..app.term_height)
            .find(|&y| {
                (0..80)
                    .map(|x| app.last.get(&(x, y)).map(|g| g.character).unwrap_or(' '))
                    .collect::<String>()
                    .starts_with("current")
            })
            .unwrap_or_else(|| panic!("stacked pane label was overwritten:\n{}", (0..app.term_height).map(|y| (0..80).map(|x| app.last.get(&(x,y)).map(|g| g.character).unwrap_or(' ')).collect::<String>()).collect::<Vec<_>>().join("\n")));
        let _ = label_row;
        let _ = std::fs::remove_dir_all(&dir);
    }
    #[test]
    fn clicking_image_focuses_it_in_open_mode_and_solved_target_supports_regions() {
        use termion::event::{Event, MouseButton, MouseEvent};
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
    fn ctrl_c_cancels_queue_search_modal() {
        let dir = temp_dir("modal_cancel");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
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
            lines: Vec::new(),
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
        let focus = golden_focus_rect(&[region]);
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
    fn sidebar_scroll_clamps_to_available_lines() {
        let dir = temp_dir("scroll_clamp");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.term_width = 100;
        app.term_height = 30;
        app.current_mut().analysis = (0..100)
            .map(|line| format!("llm line {line}"))
            .collect::<Vec<_>>()
            .join("\n");
        app.current_mut().analysis_expanded = true;
        for _ in 0..50 {
            app.scroll_pane(Focus::Llm, 5);
        }
        assert!(app.llm_scroll > 0);
        let before = app.llm_scroll;
        app.scroll_pane(Focus::Llm, -1000);
        assert_eq!(app.llm_scroll, 0);
        assert!(before > 0);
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
        app.save_state().unwrap();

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
    fn contextual_hints_are_focus_aware_and_help_lists_everything() {
        let dir = temp_dir("controls_text");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, true)]);
        for width in [80u16, 120, 200] {
            app.term_width = width;
            app.focus = Focus::Image;
            let lines = app.hint_lines();
            let joined = lines.join("\n");
            for label in [
                "IMAGE FOCUS  new:bad",
                "L-drag:new/move/resize",
                "g:toggle kind",
                "R-drag:pan",
                "^s:save & next",
                "?:help",
            ] {
                assert!(joined.contains(label), "width {width} omitted {label}:\n{joined}");
            }
            assert!(!joined.contains("F1"));
            assert!(lines.iter().all(|line| line.chars().count() <= width as usize));
        }
        app.term_width = 120;
        app.focus = Focus::Editor;
        let editor = app.hint_lines().join("\n");
        assert!(editor.contains("NOTES FOCUS"));
        assert!(editor.contains("type:edit notes"));
        let help = keymap::help_lines().join("\n");
        assert!(help.contains("drag"));
        assert!(help.contains("sidebar frame"));
        assert!(help.contains("?"));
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
    fn discard_all_edits_reverts_inactive_notes_and_regions() {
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
        let mut app = ReviewApp::new_golden(vec![first, second]);
        app.index = 1;
        app.sessions[1].note_baseline = "saved note".to_string();
        app.editor = TextBuffer::from_text("stale draft");
        app.note_baseline = "saved note".to_string();
        app.index = 0;
        app.discard_all_edits();
        assert_eq!(app.sessions[1].note.text(), "saved note");
        assert!(app.views[1].golden_regions.is_empty());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn shrinking_llm_analysis_clamps_scroll() {
        let dir = temp_dir("scroll_refresh");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.term_width = 100;
        app.term_height = 30;
        app.current_mut().analysis_expanded = true;
        app.current_mut().analysis = (0..100)
            .map(|line| format!("line {line}"))
            .collect::<Vec<_>>()
            .join("\n");
        app.scroll_pane(Focus::Llm, 1000);
        assert!(app.llm_scroll > 0);
        app.current_mut().analysis = "short".to_string();
        app.clamp_sidebar_scrolls();
        assert_eq!(app.llm_scroll, 0);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn good_regions_are_numbered_anywhere_and_do_not_delete_bad_regions() {
        use termion::event::MouseButton;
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
        let drag = |app: &mut ReviewApp, x0: i32, y0: i32, x1: i32, y1: i32| {
            let t = |sx: i32, sy: i32| ((2 * sx + 1) as u16, (sy + 3) as u16);
            let (tx0, ty0) = t(x0, y0);
            let (tx1, ty1) = t(x1, y1);
            app.handle_event(InputEvent::Mouse(MouseInput {
                kind: MouseKind::Press,
                button: Some(MouseButton::Left),
                x: tx0,
                y: ty0,
                modifiers: Default::default(),
            }));
            app.handle_event(InputEvent::Mouse(MouseInput {
                kind: MouseKind::Hold,
                button: Some(MouseButton::Left),
                x: tx1,
                y: ty1,
                modifiers: Default::default(),
            }));
            app.handle_event(InputEvent::Mouse(MouseInput {
                kind: MouseKind::Release,
                button: Some(MouseButton::Left),
                x: tx1,
                y: ty1,
                modifiers: Default::default(),
            }));
        };
        // `g` arms good-region creation; plain drag on empty space creates it.
        app.focus = Focus::Image;
        app.handle_event(InputEvent::Key(Key::Char('g')));
        drag(&mut app, 6, 6, 7, 7);
        assert_eq!(app.views[0].golden_regions.len(), 1);
        assert_eq!(app.views[0].golden_regions[0].number, 1);
        assert_eq!(app.views[0].golden_regions[0].status, "good");
        // `g` toggles back to bad; both share the same counter.
        app.handle_event(InputEvent::Key(Key::Char('g')));
        drag(&mut app, 1, 1, 3, 3);
        assert_eq!(app.views[0].golden_regions[1].number, 2);
        assert_eq!(app.views[0].golden_regions[1].status, "bad");
        // A good region can overlap a bad one; both stay numbered.
        app.handle_event(InputEvent::Key(Key::Char('g')));
        drag(&mut app, 4, 4, 2, 2);
        assert_eq!(app.views[0].golden_regions.len(), 3);
        assert!(app.views[0]
            .golden_regions
            .iter()
            .any(|r| r.status == "bad" && r.number == 2));
        assert!(app.views[0]
            .golden_regions
            .iter()
            .any(|r| r.status == "good" && r.number == 3));
        // Even a fully covered bad region survives normalization.
        normalize_regions(&mut app.views[0].golden_regions);
        assert_eq!(app.views[0].golden_regions.len(), 3);
        assert!(app.views[0]
            .golden_regions
            .iter()
            .any(|r| r.status == "bad" && r.number == 2));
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
        assert_eq!(app.focus, Focus::Editor);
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
        use termion::event::{Event, MouseButton, MouseEvent};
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
        let drag = |app: &mut ReviewApp, x0: i32, y0: i32, x1: i32, y1: i32| {
            let t = |sx: i32, sy: i32| ((2 * sx + 1) as u16, (sy + 3) as u16);
            let (tx0, ty0) = t(x0, y0);
            let (tx1, ty1) = t(x1, y1);
            app.handle_event(InputEvent::Mouse(MouseInput { kind: MouseKind::Press, button: Some(MouseButton::Left), x: tx0, y: ty0, modifiers: Default::default() }));
            app.handle_event(InputEvent::Mouse(MouseInput { kind: MouseKind::Hold, button: Some(MouseButton::Left), x: tx1, y: ty1, modifiers: Default::default() }));
            app.handle_event(InputEvent::Mouse(MouseInput { kind: MouseKind::Release, button: Some(MouseButton::Left), x: tx1, y: ty1, modifiers: Default::default() }));
        };
        drag(&mut app, 1, 1, 3, 3);
        app.handle_event(InputEvent::Key(Key::Char('g')));
        drag(&mut app, 4, 4, 2, 2);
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
        use termion::event::{Event, MouseButton, MouseEvent};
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

    fn cell_text(ch: char) -> String {
        format!("\x1b[48;2;0;0;0m\x1b[38;2;255;255;255m{ch}\x1b[49m\x1b[39m\n")
    }

    #[test]
    fn title_and_regions_pane_distinguish_flag_from_archive_approval_and_list_regions() {
        let dir = temp_dir("document_labels");
        let mut view = dummy_view(&dir, true);
        view.approved = true;
        view.approval = ApprovalInfo {
            state: ApprovalState::Approved {
                reviewer: "tester".to_string(),
            },
            detail: "approved by tester on 2026-01-01".to_string(),
            regions: Vec::new(),
            archived: Some(vec![vec![blank_glyph(); 2]; 2]),
            max_region_number: 1,
        };
        view.golden_regions = vec![
            debug::GoldenRegion {
                number: 1,
                bounds: [1, 1, 2, 2],
                status: "bad".to_string(),
                note: Some("gap".to_string()),
                linked_snapshot: None,
                reason: None,
            },
            debug::GoldenRegion {
                number: 2,
                bounds: [1, 1, 1, 1],
                status: "good".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            },
        ];
        refresh_view_document(&mut view);
        let app = ReviewApp::new_golden(vec![view]);
        let mut session = TestSession::new(app, 120, 34);
        let screen = session.screen_text();
        assert!(screen.contains("flag:true"), "{screen}");
        assert!(screen.contains("#1 bad [1:1:2:2]"), "{screen}");
        assert!(!screen.contains("note: gap"), "legacy metadata is ignored: {screen}");
        assert!(screen.contains("#2 good [1:1:1:1]"), "{screen}");
        session.key(Key::Ctrl('o'));
        assert!(session.screen_contains("archive=approved by tester"), "{}", session.screen_text());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn ctrl_n_on_last_dirty_fixture_guards_instead_of_exiting() {
        let dir = temp_dir("last_next_guard");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.focus = Focus::Editor;
        app.handle_event(Event::Key(Key::Char('x')));
        assert!(matches!(
            app.handle_event(Event::Key(Key::Ctrl('n'))),
            Action::Redraw
        ));
        assert!(app.quit_prompt);
        assert_eq!(app.editor.text(), "x");
        app.handle_event(Event::Key(Key::Esc));
        assert!(!app.quit_prompt);
        assert_eq!(app.editor.text(), "x");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn quit_save_all_saves_visible_and_hidden_dirty_snapshots() {
        let base = temp_dir("quit_save_all");
        let first_root = base.join("0001");
        let second_root = base.join("0002");
        for root in [&first_root, &second_root] {
            std::fs::create_dir_all(root.join("snapshot")).unwrap();
            std::fs::write(root.join("notes.md"), "# old\n").unwrap();
        }
        let mut first = dummy_view(&first_root, true);
        first.number = "0001".to_string();
        let mut second = dummy_view(&second_root, true);
        second.number = "0002".to_string();
        let mut app = ReviewApp::new_golden(vec![first, second]);
        app.base_dir = Some(base.clone());
        app.term_width = 80;
        app.term_height = 24;
        app.focus = Focus::Editor;
        for ch in "first note".chars() {
            app.handle_event(Event::Key(Key::Char(ch)));
        }
        app.jump_to(1);
        for ch in "second note".chars() {
            app.handle_event(Event::Key(Key::Char(ch)));
        }
        assert!(matches!(
            app.handle_event(Event::Key(Key::Esc)),
            Action::Redraw
        ));
        assert!(app.quit_prompt);
        assert!(matches!(
            app.handle_event(Event::Key(Key::Char('s'))),
            Action::Cancel
        ));
        assert_eq!(app.pending_outcomes.len(), 2);
        let first_notes = std::fs::read_to_string(first_root.join("notes.md")).unwrap();
        let second_notes = std::fs::read_to_string(second_root.join("notes.md")).unwrap();
        assert!(first_notes.contains("first note"), "{first_notes}");
        assert!(second_notes.contains("second note"), "{second_notes}");
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn failed_existing_save_rolls_back_note_review_and_move() {
        let base = temp_dir("save_rollback");
        let root = base.join("0001");
        std::fs::create_dir_all(root.join("snapshot")).unwrap();
        std::fs::write(root.join("snapshot/approved"), "blocker").unwrap();
        std::fs::write(root.join("notes.md"), "# old note\n").unwrap();
        let mut view = dummy_view(&root, false);
        view.number = "0001".to_string();
        view.approved = true;
        view.approved_auto = false;
        let mut app = ReviewApp::new(vec![view]);
        app.base_dir = Some(base.clone());
        app.term_width = 80;
        app.term_height = 24;
        app.focus = Focus::Editor;
        for ch in "new note".chars() {
            app.handle_event(Event::Key(Key::Char(ch)));
        }
        assert!(app.save_current_snapshot().is_err());
        assert_eq!(
            app.editor.text(),
            "# old note\nnew note",
            "failed save must keep editor text"
        );
        assert!(root.exists(), "snapshot must move back after approval failure");
        assert!(!base.join("solved/0001").exists());
        assert_eq!(
            std::fs::read_to_string(root.join("notes.md")).unwrap(),
            "# old note\n"
        );
        assert!(!root.join("snapshot/review.json").exists());
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn duplicate_open_and_solved_ids_are_a_hard_error() {
        let base = temp_dir("duplicate_ids");
        for root in [base.join("0001"), base.join("solved/0001")] {
            let snapshot = root.join("snapshot");
            std::fs::create_dir_all(&snapshot).unwrap();
            std::fs::write(snapshot.join("game_state.json"), "{}").unwrap();
        }
        let error = duplicate_snapshot_check(&base).unwrap_err();
        assert!(error.contains("0001"), "{error}");
        assert!(error.contains("solved/0001"), "{error}");
        assert!(discover_open_snapshots(&base).is_err());
        let error = resolve_snapshot_root("0001", &base).unwrap_err();
        assert!(error.contains("duplicate snapshot id 0001"), "{error}");
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn archive_hash_and_path_mismatches_are_invalid() {
        let dir = temp_dir("archive_invalid");
        let snapshot = dir.join("snapshot");
        std::fs::create_dir_all(&snapshot).unwrap();
        let text_a = cell_text('A');
        std::fs::write(snapshot.join("screen.txt"), &text_a).unwrap();
        debug::record_snapshot_approval(&snapshot, "tester", "").unwrap();
        let entry = debug::latest_approval(&snapshot).unwrap();
        let saved_copy = entry
            .get("saved_copy")
            .and_then(|value| value.as_str())
            .unwrap()
            .to_string();
        std::fs::write(snapshot.join(&saved_copy), cell_text('B')).unwrap();
        let info = load_approval_info(&snapshot, &text_a, Some((1, 1))).unwrap();
        assert!(matches!(info.state, ApprovalState::InvalidArchive { .. }));
        assert!(info.archived.is_none());
        assert!(info.detail.contains("hash"), "{}", info.detail);

        std::fs::write(dir.join("outside.txt"), &text_a).unwrap();
        let hash = debug::golden_screen_hash(&text_a);
        let manifest = serde_json::json!({
            "approvals": [{
                "screen_hash": hash,
                "reviewer": "tester",
                "approved_at": "2026-01-01",
                "note": "",
                "saved_copy": "../outside.txt",
                "regions": []
            }]
        });
        std::fs::write(
            snapshot.join("approval.json"),
            serde_json::to_string_pretty(&manifest).unwrap(),
        )
        .unwrap();
        let info = load_approval_info(&snapshot, &text_a, Some((1, 1))).unwrap();
        assert!(matches!(info.state, ApprovalState::InvalidArchive { .. }));
        assert!(info.detail.contains("escapes"), "{}", info.detail);

        std::fs::create_dir_all(snapshot.join("other")).unwrap();
        std::fs::write(snapshot.join("other").join(format!("screen-{hash}.txt")), &text_a).unwrap();
        let manifest = serde_json::json!({
            "approvals": [{
                "screen_hash": hash,
                "reviewer": "tester",
                "approved_at": "2026-01-01",
                "note": "",
                "saved_copy": format!("other/screen-{hash}.txt"),
                "regions": []
            }]
        });
        std::fs::write(
            snapshot.join("approval.json"),
            serde_json::to_string_pretty(&manifest).unwrap(),
        )
        .unwrap();
        let info = load_approval_info(&snapshot, &text_a, Some((1, 1))).unwrap();
        assert!(matches!(info.state, ApprovalState::InvalidArchive { .. }));
        assert!(info.detail.contains("escapes"), "{}", info.detail);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn title_fits_terminal_and_keeps_priority_status_visible() {
        let dir = temp_dir("title_fit");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.term_width = 80;
        app.term_height = 24;
        app.focus = Focus::Image;
        let title = app.title();
        assert!(title.chars().count() <= 80, "{title}");
        assert!(title.contains("SOLVED"), "{title}");
        assert!(title.contains("flag:true"), "{title}");
        assert!(title.contains("matches"), "{title}");
        app.editor.insert_char('x');
        let dirty = app.title();
        assert!(dirty.chars().count() <= 80, "{dirty}");
        assert!(dirty.contains("DIRTY(note)"), "{dirty}");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn region_click_without_drag_does_not_push_undo() {
        use termion::event::{Event, MouseButton, MouseEvent};
        let dir = temp_dir("undo_stack");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.views[0].golden_regions.push(debug::GoldenRegion {
            number: 1,
            bounds: [1, 1, 4, 4],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
        app.term_width = 80;
        app.term_height = 24;
        app.focus = Focus::Image;
        app.after_pane = Some(PaneGeometry {
            origin: (0, 2),
            crop: Crop { x0: 0, x1: 20, y0: 0, y1: 10 },
            width: 20,
            height: 10,
        });
        let term = |sx: i32, sy: i32| ((2 * sx + 1) as u16, (sy + 3) as u16);
        let (x, y) = term(2, 2);
        app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, x, y)));
        app.handle_event(Event::Mouse(MouseEvent::Release(x, y)));
        assert!(app.views[0].undo_stack.is_empty(), "selection click pushed undo");
        let (hx, hy) = term(3, 2);
        app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, x, y)));
        app.handle_event(Event::Mouse(MouseEvent::Hold(hx, hy)));
        app.handle_event(Event::Mouse(MouseEvent::Release(hx, hy)));
        assert_eq!(app.views[0].golden_regions[0].bounds, [2, 1, 5, 4]);
        assert_eq!(app.views[0].undo_stack.len(), 1);
        app.handle_event(Event::Key(Key::Char('u')));
        assert_eq!(app.views[0].golden_regions[0].bounds, [1, 1, 4, 4]);

        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn single_cell_region_resizes_and_label_drag_moves_with_frame_clamp() {
        use termion::event::{Event, MouseButton, MouseEvent};
        let dir = temp_dir("single_cell_move");
        let mut view = dummy_view(&dir, true);
        let frame = vec![vec![blank_glyph(); 10]; 20];
        view.candidate = frame.clone();
        view.after = frame;
        view.golden_regions.push(debug::GoldenRegion {
            number: 1,
            bounds: [1, 1, 1, 1],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
        let mut app = ReviewApp::new_golden(vec![view]);
        app.term_width = 80;
        app.term_height = 24;
        app.focus = Focus::Image;
        app.after_pane = Some(PaneGeometry {
            origin: (0, 2),
            crop: Crop { x0: 0, x1: 20, y0: 0, y1: 10 },
            width: 20,
            height: 10,
        });
        let (x, y) = ((2 * 1 + 1) as u16, (1 + 3) as u16);
        app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, x, y)));
        let (hx, hy) = ((2 * 2 + 1) as u16, (2 + 3) as u16);
        app.handle_event(Event::Mouse(MouseEvent::Hold(hx, hy)));
        app.handle_event(Event::Mouse(MouseEvent::Release(hx, hy)));
        assert_eq!(app.views[0].golden_regions[0].bounds, [1, 1, 2, 2]);
        // Dragging the numbered label force-moves a 1x1/no-interior region.
        let (px, py) = region_label_term(&app, [1, 1, 2, 2]);
        app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, px, py)));
        assert!(matches!(app.gesture, Some(Gesture::Region(RegionDrag::Move { .. }))));
        app.update_region_drag(100, 100);
        let bounds = app.views[0].golden_regions[0].bounds;
        assert!(bounds[0] <= 9 && bounds[2] <= 9, "{bounds:?}");
        assert!(bounds[1] <= 9 && bounds[3] <= 9, "{bounds:?}");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn cycling_region_selection_labels_good_overlays_without_region_zero() {
        let dir = temp_dir("cycle_good");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.views[0].golden_regions.push(debug::GoldenRegion {
            number: 1,
            bounds: [1, 1, 2, 2],
            status: "good".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
        app.focus = Focus::Image;
        app.handle_event(Event::Key(Key::Char(']')));
        let message = app.message.clone().unwrap_or_default();
        assert!(message.contains("#1 good (1/1)"), "{message}");
        assert!(!message.contains("#0"), "{message}");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn notifications_keep_warnings_errors_and_drag_feedback() {
        use termion::event::MouseEvent;
        let dir = temp_dir("notify_persist");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.notify("important warning", MessageLevel::Warning);
        app.handle_event(Event::Key(Key::Ctrl('o')));
        app.handle_event(Event::Key(Key::Esc));
        app.handle_event(Event::Key(Key::Char('z')));
        assert_eq!(app.message.as_deref(), Some("important warning"));
        app.focus = Focus::Image;
        app.notify("dragging", MessageLevel::Info);
        app.handle_event(Event::Mouse(MouseEvent::Hold(1, 1)));
        assert_eq!(app.message.as_deref(), Some("dragging"));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn recycled_pid_start_token_is_treated_as_stale_lock() {
        let dir = temp_dir("lock_recycle");
        let pid = std::process::id();
        if let Some(start) = process_start_time(pid) {
            let wrong = start.wrapping_add(123_456_789);
            std::fs::write(dir.join(".snapshot_review.lock"), format!("{pid} {wrong}\n")).unwrap();
            let lock = SnapshotLock::acquire(&dir).expect("recycled pid token must be stale");
            drop(lock);
            assert!(!dir.join(".snapshot_review.lock").exists());
        }
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn parallel_load_views_keeps_queue_order() {
        let base = temp_dir("parallel_load");
        let mut roots = Vec::new();
        for name in ["0003", "0001", "0002"] {
            let root = base.join(name);
            let snapshot = root.join("snapshot");
            std::fs::create_dir_all(&snapshot).unwrap();
            std::fs::write(snapshot.join("screen.txt"), cell_text('A')).unwrap();
            std::fs::write(snapshot.join("review.json"), r#"{"kind":"self_snapshot"}"#).unwrap();
            roots.push(root);
        }
        let views = load_views(&roots).unwrap();
        let numbers: Vec<&str> = views.iter().map(|view| view.number.as_str()).collect();
        assert_eq!(numbers, vec!["0003", "0001", "0002"]);
        let _ = std::fs::remove_dir_all(&base);
    }


    #[test]
    fn region_number_history_persists_in_review_json() {
        let base = temp_dir("region_history");
        let root = base.join("0001");
        let snapshot = root.join("snapshot");
        std::fs::create_dir_all(&snapshot).unwrap();
        std::fs::write(snapshot.join("screen.txt"), cell_text('A')).unwrap();
        std::fs::write(
            snapshot.join("review.json"),
            r#"{"kind":"self_snapshot","approved":false,"regions":[]}"#,
        )
        .unwrap();
        let loaded = load_view(&root).unwrap();
        assert_eq!(loaded.next_golden_region_number, 1);
        let mut view = loaded;
        view.next_golden_region_number = 8;
        let mut app = ReviewApp::new(vec![view]);
        app.base_dir = Some(base.clone());
        app.term_width = 80;
        app.term_height = 24;
        app.save_current_snapshot().unwrap();
        let saved: serde_json::Value = serde_json::from_str(
            &std::fs::read_to_string(snapshot.join("review.json")).unwrap(),
        )
        .unwrap();
        assert_eq!(saved["max_region_number"], 7);
        let reloaded = load_view(&root).unwrap();
        assert!(
            reloaded.next_golden_region_number >= 8,
            "deleted region numbers must stay reserved after reload: {}",
            reloaded.next_golden_region_number
        );
        let _ = std::fs::remove_dir_all(&base);
    }


    #[test]
    fn cli_parse_uses_one_review_queue_configuration() {
        let golden = match parse_args(&[
            "goldens".to_string(),
            "--fresh".to_string(),
            "--snapshots-dir".to_string(),
            "/tmp/snaps".to_string(),
        ]).unwrap()
        {
            ParsedCli::Review(options) => options,
            ParsedCli::Help => panic!("expected review options"),
        };
        assert_eq!(golden.mode, ReviewMode::Golden);
        assert!(golden.fresh);
        assert!(golden.targets.is_empty());
        assert_eq!(golden.base, PathBuf::from("/tmp/snaps"));

        assert!(parse_args(&["0053".to_string(), "--all".to_string()]).is_err());
        let open = match parse_args(&["0053".to_string(), "0054".to_string()]).unwrap() {
            ParsedCli::Review(options) => options,
            ParsedCli::Help => panic!("expected review options"),
        };
        assert_eq!(open.mode, ReviewMode::Open);
        assert_eq!(open.targets, vec!["0053", "0054"]);
        assert!(matches!(parse_args(&["--help".to_string()]).unwrap(), ParsedCli::Help));
    }


    fn make_note_fixture(base: &Path, number: &str, solved: bool) -> SnapshotView {
        let root = base.join(number);
        std::fs::create_dir_all(root.join("snapshot")).unwrap();
        std::fs::write(root.join("notes.md"), "# old\n").unwrap();
        let mut view = dummy_view(&root, solved);
        view.number = number.to_string();
        view.kind = SnapshotKind::SelfSnapshot;
        view
    }

    fn square_term(app: &ReviewApp, sx: i32, sy: i32) -> (u16, u16) {
        let pane = app.after_pane.as_ref().expect("pane geometry after draw");
        let local_x = (2 * sx) as usize - pane.crop.x0;
        let local_y = sy as usize - pane.crop.y0;
        (
            pane.origin.0 + local_x as u16 + 1,
            pane.origin.1 + local_y as u16 + 1,
        )
    }

    fn region_label_term(app: &ReviewApp, bounds: [i32; 4]) -> (u16, u16) {
        let pane = app.after_pane.as_ref().expect("pane geometry after draw");
        let local_x = 2 * bounds[0] - pane.crop.x0 as i32;
        let mut local_y = bounds[1] - pane.crop.y0 as i32;
        if local_y > 0 {
            local_y -= 1;
        }
        (
            pane.origin.0 + local_x as u16 + 1,
            pane.origin.1 + local_y.max(0) as u16 + 1,
        )
    }

    #[test]
    fn harness_ctrl_s_redraws_confirms_and_advances() {
        let base = temp_dir("harness_save_next");
        let first = make_note_fixture(&base, "0001", false);
        let second = make_note_fixture(&base, "0002", false);
        let mut app = ReviewApp::new(vec![first, second]);
        app.base_dir = Some(base.clone());
        app.focus = Focus::Editor;
        let mut session = TestSession::new(app, 100, 30);
        for ch in "note".chars() {
            session.key_char(ch);
        }
        assert!(session.screen_contains("DIRTY(note)"), "{}", session.screen_text());
        let frames_before = session.frames;
        let (outcomes, exit) = session.key_ctrl('s');
        assert!(!exit);
        assert_eq!(outcomes.len(), 1);
        assert_eq!(session.app.index, 1, "^s should advance to the next snapshot");
        assert!(session.frames > frames_before, "^s must draw immediately");
        let screen = session.screen_text();
        assert!(screen.contains("saved #0001: 10-char note -> open"), "{screen}");
        assert!(screen.contains("Snapshot 0002"), "{screen}");
        assert!(screen.contains("clean"), "{screen}");
        assert_eq!(session.last_result(), Some("saved #0001: 10-char note -> open"));
        let notes = std::fs::read_to_string(base.join("0001/notes.md")).unwrap();
        assert!(notes.contains("# old\nnote"), "{notes}");
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn harness_focus_gating_prevents_letter_hotkeys_from_eating_note_text() {
        let dir = temp_dir("harness_focus");
        let app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        let mut session = TestSession::new(app, 100, 30);
        // Notes focus starts as the default: 'a' edits the human notes.
        assert_eq!(session.app.focus, Focus::Editor);
        session.key_char('a');
        assert_eq!(session.app.editor.text(), "a");
        assert!(session.app.current_approved());
        // Tab moves to image focus; 'a' toggles the approved flag.
        session.key(Key::Char('\t'));
        assert_eq!(session.app.focus, Focus::Image);
        session.key_char('a');
        assert_eq!(session.app.editor.text(), "a");
        assert!(!session.app.current_approved());
        assert!(session.screen_contains("flag:false"), "{}", session.screen_text());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn mouse_hold_events_are_coalesced_consecutively() {
        let events = vec![
            InputEvent::from(Event::Mouse(MouseEvent::Press(MouseButton::Left, 1, 1))),
            InputEvent::from(Event::Mouse(MouseEvent::Hold(2, 2))),
            InputEvent::from(Event::Mouse(MouseEvent::Hold(3, 3))),
            InputEvent::from(Event::Mouse(MouseEvent::Hold(4, 4))),
            InputEvent::Key(Key::Esc),
            InputEvent::from(Event::Mouse(MouseEvent::Hold(5, 5))),
            InputEvent::from(Event::Mouse(MouseEvent::Hold(6, 6))),
        ];
        let coalesced = coalesce_input_events(events);
        assert_eq!(coalesced.len(), 4, "{coalesced:?}");
        assert!(matches!(coalesced[0], InputEvent::Mouse(MouseInput { kind: MouseKind::Press, .. })));
        assert!(matches!(coalesced[1], InputEvent::Mouse(MouseInput { kind: MouseKind::Hold, x: 4, y: 4, .. })));
        assert!(matches!(coalesced[2], InputEvent::Key(Key::Esc)));
        assert!(matches!(coalesced[3], InputEvent::Mouse(MouseInput { kind: MouseKind::Hold, x: 6, y: 6, .. })));
    }

    #[test]
    fn g_toggle_drag_creates_numbered_good_region_and_right_drag_pans() {
        let dir = temp_dir("harness_gesture");
        let mut view = dummy_view(&dir, true);
        let frame = vec![vec![blank_glyph(); 20]; 20];
        view.candidate = frame.clone();
        view.after = frame;
        let app = ReviewApp::new_golden(vec![view]);
        let mut session = TestSession::new(app, 120, 20);
        session.key(Key::Char('\t'));
        session.key_char('g');
        assert!(session.screen_contains("new:good"), "{}", session.screen_text());
        let from = square_term(&session.app, 2, 5);
        let to = square_term(&session.app, 4, 6);
        session.drag(MouseButton::Left, from, to);
        let regions = &session.app.current().golden_regions;
        assert_eq!(regions.len(), 1);
        assert_eq!(regions[0].status, "good");
        assert_eq!(regions[0].number, 1);
        // Toggling `g` back makes the next empty drag a bad region.
        session.key_char('g');
        let from = square_term(&session.app, 6, 5);
        let to = square_term(&session.app, 7, 6);
        session.drag(MouseButton::Left, from, to);
        assert_eq!(session.app.current().golden_regions[1].status, "bad");
        assert_eq!(session.app.current().golden_regions[1].number, 2);

        // Plain click on empty space does not create a region.
        let empty = square_term(&session.app, 8, 9);
        session.click(empty.0, empty.1);
        assert_eq!(session.app.current().golden_regions.len(), 2);

        // Right-drag pans the shared viewport; Esc resets it.
        let crop_before = session.app.after_pane.as_ref().unwrap().crop;
        let p0 = square_term(&session.app, 5, 8);
        let p1 = square_term(&session.app, 5, 5);
        session.mouse(MouseEvent::Press(MouseButton::Right, p0.0, p0.1));
        session.mouse(MouseEvent::Hold(p1.0, p1.1));
        session.mouse(MouseEvent::Release(p1.0, p1.1));
        assert_ne!(session.app.pan, (0, 0));
        let crop_after = session.app.after_pane.as_ref().unwrap().crop;
        assert_ne!(crop_before.y0, crop_after.y0, "pan did not move the crop");
        session.key(Key::Esc);
        assert_eq!(session.app.pan, (0, 0));
        assert!(session.screen_contains("view pan reset"));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn corner_edge_interior_and_label_drag_rules() {
        let dir = temp_dir("harness_hit_rules");
        let mut view = dummy_view(&dir, true);
        let frame = vec![vec![blank_glyph(); 10]; 20];
        view.candidate = frame.clone();
        view.after = frame;
        view.golden_regions.push(debug::GoldenRegion {
            number: 1,
            bounds: [1, 1, 5, 5],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
        let app = ReviewApp::new_golden(vec![view]);
        let mut session = TestSession::new(app, 120, 40);
        // Interior drag moves.
        let interior = square_term(&session.app, 3, 3);
        let moved = square_term(&session.app, 4, 3);
        session.drag(MouseButton::Left, interior, moved);
        assert_eq!(session.app.current().golden_regions[0].bounds, [2, 1, 6, 5]);
        // Corner drag resizes both axes.
        let corner = square_term(&session.app, 2, 1);
        let corner_to = square_term(&session.app, 1, 0);
        session.drag(MouseButton::Left, corner, corner_to);
        assert_eq!(session.app.current().golden_regions[0].bounds, [1, 0, 6, 5]);
        // Edge drag resizes only that axis.
        let edge = square_term(&session.app, 6, 3);
        let edge_to = square_term(&session.app, 7, 3);
        session.drag(MouseButton::Left, edge, edge_to);
        assert_eq!(session.app.current().golden_regions[0].bounds, [1, 0, 7, 5]);
        // Dragging the region label moves instead of resizing, even over a
        // corner or when the region has no interior.
        let label = region_label_term(&session.app, [1, 0, 7, 5]);
        let move_to = (label.0 + 2, label.1 + 1);
        session.drag(MouseButton::Left, label, move_to);
        assert_eq!(session.app.current().golden_regions[0].bounds, [2, 1, 8, 6]);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn preview_only_drags_reuse_metrics_cache_while_region_moves_invalidate_it() {
        let dir = temp_dir("harness_metrics_cache");
        let mut view = dummy_view(&dir, true);
        let frame = vec![vec![blank_glyph(); 10]; 20];
        view.candidate = frame.clone();
        view.after = frame;
        let app = ReviewApp::new_golden(vec![view]);
        let mut session = TestSession::new(app, 120, 40);
        let initial = session.app.metrics_computations;
        let start = square_term(&session.app, 2, 2);
        let end = square_term(&session.app, 4, 4);
        session.mouse(MouseEvent::Press(MouseButton::Left, start.0, start.1));
        session.mouse(MouseEvent::Hold(end.0, end.1));
        assert_eq!(
            session.app.metrics_computations, initial,
            "creation preview must not recompute full-frame metrics"
        );
        session.mouse(MouseEvent::Release(end.0, end.1));
        assert!(session.app.metrics_computations > initial, "commit invalidates metrics");

        let after_create = session.app.metrics_computations;
        let move_from = square_term(&session.app, 2, 2);
        let move_to = square_term(&session.app, 3, 2);
        session.mouse(MouseEvent::Press(MouseButton::Left, move_from.0, move_from.1));
        session.mouse(MouseEvent::Hold(move_to.0, move_to.1));
        assert!(
            session.app.metrics_computations > after_create,
            "region move changes diff classification and invalidates metrics"
        );
        session.mouse(MouseEvent::Release(move_to.0, move_to.1));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn sidebar_separates_editable_human_notes_regions_queue_and_collapsible_llm_notes() {
        let base = temp_dir("harness_document");
        let root = base.join("0001");
        let snapshot = root.join("snapshot");
        std::fs::create_dir_all(&snapshot).unwrap();
        std::fs::write(snapshot.join("screen.txt"), cell_text('A')).unwrap();
        std::fs::write(
            snapshot.join("review.json"),
            r#"{"kind":"self_snapshot","approved":false,"regions":[]}"#,
        )
        .unwrap();
        std::fs::write(
            root.join("notes.md"),
            "# Heading\n  indented note line\n",
        )
        .unwrap();
        std::fs::write(root.join("analysis.md"), "LLM BODY line\nsecond line\n").unwrap();
        let mut view = load_view(&root).unwrap();
        refresh_view_document(&mut view);
        assert!(view.analysis.contains("LLM BODY"));
        let app = ReviewApp::new(vec![view]);
        let mut session = TestSession::new(app, 120, 40);
        let screen = session.screen_text();
        assert!(screen.contains("human notes"), "{screen}");
        assert!(screen.contains("indented note line"), "{screen}");
        assert!(screen.contains("regions (0)"), "{screen}");
        assert!(screen.contains("queue (1/1)"), "{screen}");
        assert!(screen.contains("llm notes (not human-approved)"), "{screen}");
        assert!(screen.contains("LLM-generated analysis") || screen.contains("LLM BODY"), "{screen}");
        session.key(Key::Ctrl('a'));
        assert!(session.app.current().analysis_expanded == false);
        session.key(Key::Ctrl('a'));
        assert!(session.screen_contains("LLM BODY"), "{}", session.screen_text());
        let _ = std::fs::remove_dir_all(&base);
    }


    #[test]
    fn escape_cancels_an_active_region_gesture_without_quitting() {
        let dir = temp_dir("harness_drag_cancel");
        let mut view = dummy_view(&dir, true);
        let frame = vec![vec![blank_glyph(); 10]; 20];
        view.candidate = frame.clone();
        view.after = frame;
        let app = ReviewApp::new_golden(vec![view]);
        let mut session = TestSession::new(app, 120, 40);
        let start = square_term(&session.app, 1, 1);
        let end = square_term(&session.app, 4, 4);
        session.mouse(MouseEvent::Press(MouseButton::Left, start.0, start.1));
        session.mouse(MouseEvent::Hold(end.0, end.1));
        assert!(session.app.gesture.is_some());
        let (_, exit) = session.key(Key::Esc);
        assert!(!exit, "Escape during a drag must not quit");
        assert!(session.app.gesture.is_none());
        assert!(session.app.current().golden_regions.is_empty());
        assert!(session.screen_contains("drag cancelled"), "{}", session.screen_text());
        let _ = std::fs::remove_dir_all(&dir);
    }


    #[test]
    fn escape_cancels_region_drag_restoring_geometry_and_right_drag_pan() {
        let dir = temp_dir("harness_drag_cancel_restore");
        let mut view = dummy_view(&dir, true);
        let frame = vec![vec![blank_glyph(); 40]; 40];
        view.candidate = frame.clone();
        view.after = frame;
        view.golden_regions.push(debug::GoldenRegion {
            number: 1,
            bounds: [2, 4, 6, 7],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
        let app = ReviewApp::new_golden(vec![view]);
        let mut session = TestSession::new(app, 120, 20);
        let from = square_term(&session.app, 4, 5);
        let to = square_term(&session.app, 5, 6);
        session.mouse(MouseEvent::Press(MouseButton::Left, from.0, from.1));
        session.mouse(MouseEvent::Hold(to.0, to.1));
        assert_ne!(session.app.current().golden_regions[0].bounds, [2, 4, 6, 7]);
        let (_, exit) = session.key(Key::Esc);
        assert!(!exit, "Esc while cancelling a drag must not quit");
        assert_eq!(session.app.current().golden_regions[0].bounds, [2, 4, 6, 7]);
        assert!(session.app.current().undo_stack.is_empty(), "cancelled drag must not leave undo");
        assert!(session.screen_contains("drag cancelled"), "{}", session.screen_text());

        // Right-drag in progress: Esc cancels the gesture and resets pan.
        let p0 = square_term(&session.app, 5, 8);
        let p1 = square_term(&session.app, 5, 5);
        session.mouse(MouseEvent::Press(MouseButton::Right, p0.0, p0.1));
        session.mouse(MouseEvent::Hold(p1.0, p1.1));
        assert!(session.app.pan != (0, 0), "right-drag should pan before Esc");
        let (_, exit) = session.key(Key::Esc);
        assert!(!exit);
        assert!(session.app.gesture.is_none());
        assert_eq!(session.app.pan, (0, 0));
        assert!(session.screen_contains("view pan reset"), "{}", session.screen_text());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn thin_and_single_cell_regions_resize_and_label_drag_moves_them() {
        let dir = temp_dir("harness_thin_regions");
        let mut view = dummy_view(&dir, true);
        let frame = vec![vec![blank_glyph(); 10]; 40];
        view.candidate = frame.clone();
        view.after = frame;
        view.golden_regions = vec![
            debug::GoldenRegion {
                number: 1,
                bounds: [2, 1, 2, 5],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            },
            debug::GoldenRegion {
                number: 2,
                bounds: [5, 2, 5, 2],
                status: "good".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            },
            debug::GoldenRegion {
                number: 3,
                bounds: [9, 1, 9, 5],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            },
            debug::GoldenRegion {
                number: 4,
                bounds: [8, 7, 12, 7],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            },
        ];
        let app = ReviewApp::new_golden(vec![view]);
        let mut session = TestSession::new(app, 120, 30);
        // 1-wide vertical region resizes horizontally from its middle edge.
        let edge = square_term(&session.app, 2, 3);
        let edge_to = square_term(&session.app, 4, 3);
        session.drag(MouseButton::Left, edge, edge_to);
        assert_eq!(session.app.current().golden_regions[0].bounds, [2, 1, 4, 5]);
        // 1x1 region expands toward the drag from its only cell.
        let single = square_term(&session.app, 5, 2);
        let single_to = square_term(&session.app, 7, 4);
        session.drag(MouseButton::Left, single, single_to);
        assert_eq!(session.app.current().golden_regions[1].bounds, [5, 2, 7, 4]);
        // 1-high horizontal region resizes vertically from its middle edge.
        let h_edge = square_term(&session.app, 10, 7);
        let h_edge_to = square_term(&session.app, 10, 9);
        session.drag(MouseButton::Left, h_edge, h_edge_to);
        assert_eq!(session.app.current().golden_regions[3].bounds, [8, 7, 12, 9]);
        // Thin regions have no interior, so dragging their label moves them.
        let label = region_label_term(&session.app, [9, 1, 9, 5]);
        let move_to = (label.0 + 2, label.1);
        session.drag(MouseButton::Left, label, move_to);
        assert_eq!(session.app.current().golden_regions[2].bounds, [10, 1, 10, 5]);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn region_drag_keeps_crop_anchored_so_pointer_mapping_does_not_shift() {
        let dir = temp_dir("harness_drag_crop_anchor");
        let mut view = dummy_view(&dir, true);
        let frame = vec![vec![blank_glyph(); 20]; 40];
        view.candidate = frame.clone();
        view.after = frame;
        view.golden_regions.push(debug::GoldenRegion {
            number: 1,
            bounds: [8, 10, 12, 10],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
        let app = ReviewApp::new_golden(vec![view]);
        let mut session = TestSession::new(app, 120, 30);
        let crop_before = session.app.after_pane.as_ref().unwrap().crop;
        let from = square_term(&session.app, 10, 10);
        let to = square_term(&session.app, 10, 12);
        session.mouse(MouseEvent::Press(MouseButton::Left, from.0, from.1));
        session.mouse(MouseEvent::Hold(to.0, to.1));
        assert_eq!(
            session.app.after_pane.as_ref().unwrap().crop, crop_before,
            "active region drag must not re-center the shared crop"
        );
        session.mouse(MouseEvent::Release(to.0, to.1));
        assert_eq!(session.app.current().golden_regions[0].bounds, [8, 10, 12, 12]);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn drag_threshold_and_pointer_capture_clamp_release_commit() {
        let dir = temp_dir("harness_pointer_capture");
        let mut view = dummy_view(&dir, true);
        let frame = vec![vec![blank_glyph(); 20]; 20];
        view.candidate = frame.clone();
        view.after = frame;
        let app = ReviewApp::new_golden(vec![view]);
        let mut session = TestSession::new(app, 120, 30);

        // Press + hold + release on the starting cell creates nothing.
        let start = square_term(&session.app, 2, 5);
        session.mouse(MouseEvent::Press(MouseButton::Left, start.0, start.1));
        session.mouse(MouseEvent::Hold(start.0, start.1));
        session.mouse(MouseEvent::Release(start.0, start.1));
        assert!(session.app.current().golden_regions.is_empty());

        // Drag past the pane edge: pointer capture clamps to the crop edge and
        // release commits the same clamped rectangle as the preview.
        session.mouse(MouseEvent::Press(MouseButton::Left, start.0, start.1));
        session.mouse(MouseEvent::Hold(119, 29));
        let preview = match session.app.gesture {
            Some(Gesture::Create { anchor, current, .. }) => [anchor.0, anchor.1, current.0, current.1],
            other => panic!("expected active create gesture, got {other:?}"),
        };
        session.mouse(MouseEvent::Release(119, 29));
        let regions = &session.app.current().golden_regions;
        assert_eq!(regions.len(), 1);
        assert_eq!(regions[0].bounds, preview);
        let crop = session.app.after_pane.as_ref().unwrap().crop;
        let max_sx = ((crop.x1.saturating_sub(1)) / 2) as i32;
        let max_sy = crop.y1.saturating_sub(1) as i32;
        assert_eq!([regions[0].bounds[2], regions[0].bounds[3]], [max_sx, max_sy]);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn inactive_pane_is_strongly_dimmed_by_focus() {
        let dir = temp_dir("harness_focus_dim");
        let mut view = dummy_view(&dir, true);
        let cell = Glyph::new('X', RGB8::new(220, 220, 220), RGB8::new(60, 70, 120));
        let frame = vec![vec![cell; 20]; 20];
        view.candidate = frame.clone();
        view.after = frame;
        let app = ReviewApp::new_golden(vec![view]);
        let mut session = TestSession::new(app, 120, 30);
        let pane = session.app.after_pane.as_ref().unwrap();
        let image_xy = (pane.origin.0 + 2, pane.origin.1 + 2);
        let notes = session.app.notes_rect().unwrap();
        assert_eq!(session.app.focus, Focus::Editor);
        assert!(session.screen_contains("NOTES FOCUS"), "{}", session.screen_text());
        let image_in_notes_focus = *session.cells().get(&image_xy).unwrap();
        let notes_focused = *session.cells().get(&(notes.x + 3, notes.y + 3)).unwrap();

        session.key(Key::Char('\t'));
        assert_eq!(session.app.focus, Focus::Image);
        assert!(session.screen_contains("IMAGE FOCUS  new:bad"), "{}", session.screen_text());
        let image_focused = *session.cells().get(&image_xy).unwrap();
        let notes_dimmed = *session.cells().get(&(notes.x + 3, notes.y + 3)).unwrap();
        assert_eq!(
            image_in_notes_focus, image_focused,
            "image view must stay full color while sidebar has focus"
        );
        assert_ne!(notes_dimmed, notes_focused, "active notes pane must brighten");
        let luminance = |glyph: &Glyph| {
            glyph.bg_color.r as u32 + glyph.bg_color.g as u32 + glyph.bg_color.b as u32
        };
        assert!(luminance(&notes_focused) > luminance(&notes_dimmed));
        let _ = std::fs::remove_dir_all(&dir);
    }

    fn key_for_command(command: keymap::Command) -> Key {
        use keymap::Command;
        match command {
            Command::Quit => Key::Esc,
            Command::SaveAndNext => Key::Ctrl('s'),
            Command::Next => Key::Ctrl('n'),
            Command::Previous => Key::Ctrl('p'),
            Command::ToggleAlternate => Key::Ctrl('r'),
            Command::Queue => Key::Ctrl('o'),
            Command::NewGame => Key::Ctrl('k'),
            Command::NewSelf => Key::Ctrl('t'),
            Command::ClearDraft => Key::Ctrl('d'),
            Command::Focus => Key::Char('\t'),
            Command::ToggleApproved => Key::Char('a'),
            Command::ToggleOverlay => Key::Char('m'),
            Command::ToggleCreateKind => Key::Char('g'),
            Command::DeleteRegion => Key::Char('x'),
            Command::CyclePrev => Key::Char('['),
            Command::CycleNext => Key::Char(']'),
            Command::Undo => Key::Char('u'),
            Command::PageUp => Key::PageUp,
            Command::PageDown => Key::PageDown,
            Command::ToggleAnalysis => Key::Ctrl('a'),
            Command::DeleteSnapshot => Key::Ctrl('x'),
            Command::ReplaceSavedNote => Key::Ctrl('e'),
            Command::ToggleHelp => Key::Char('?'),
        }
    }

    fn exercise_command(command: keymap::Command) {
        use keymap::Command;
        let dir = temp_dir(&format!("cmd_{command:?}"));
        let key = key_for_command(command);
        match command {
            Command::Quit => {
                let app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
                let mut session = TestSession::new(app, 100, 30);
                let (_, exit) = session.key(key);
                assert!(exit, "Quit command must exit when clean");
            }
            Command::SaveAndNext => {
                let first = make_note_fixture(&dir, "0001", false);
                let second = make_note_fixture(&dir, "0002", false);
                let mut app = ReviewApp::new(vec![first, second]);
                app.base_dir = Some(dir.clone());
                app.focus = Focus::Editor;
                let mut session = TestSession::new(app, 100, 30);
                for ch in "x".chars() {
                    session.key_char(ch);
                }
                let (outcomes, exit) = session.key(key);
                assert!(!exit);
                assert_eq!(outcomes.len(), 1);
                assert_eq!(session.app.index, 1);
                assert!(session.screen_contains("saved #0001"));
            }
            Command::Next | Command::Previous => {
                let mut app = ReviewApp::new_golden(vec![
                    dummy_view(&dir, true),
                    dummy_view(&dir, true),
                ]);
                if command == Command::Previous {
                    app.index = 1;
                }
                let mut session = TestSession::new(app, 100, 30);
                let (_, exit) = session.key(key);
                assert!(!exit);
                let expected = if command == Command::Next { 1 } else { 0 };
                assert_eq!(session.app.index, expected);
            }
            Command::ToggleAlternate => {
                let a = Glyph::new('A', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
                let b = Glyph::new('B', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
                let mut view = dummy_view(&dir, true);
                view.candidate = vec![vec![b; 2]; 2];
                view.after = vec![vec![a; 2]; 2];
                view.approval.archived = Some(vec![vec![a; 2]; 2]);
                let app = ReviewApp::new_golden(vec![view]);
                let mut session = TestSession::new(app, 100, 30);
                assert!(!session.app.alternate_reference);
                session.key(key);
                assert!(session.app.alternate_reference);
            }
            Command::Queue => {
                let app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
                let mut session = TestSession::new(app, 100, 30);
                session.key(key);
                assert!(session.app.queue_overlay.is_some());
                assert!(session.screen_contains("Review queue"));
            }
            Command::NewGame => {
                let mut view = dummy_view(&dir, false);
                view.game_state_text = Some("{}".to_string());
                let mut app = ReviewApp::new(vec![view]);
                app.base_dir = Some(dir.clone());
                let mut session = TestSession::new(app, 100, 30);
                session.key(key);
                assert_eq!(session.app.views.len(), 2);
                assert!(session.app.current().in_memory);
            }
            Command::NewSelf => {
                let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
                app.base_dir = Some(dir.clone());
                let mut session = TestSession::new(app, 100, 30);
                session.key(key);
                assert_eq!(session.app.views.len(), 2);
                assert_eq!(session.app.current().kind, SnapshotKind::SelfSnapshot);
            }
            Command::ClearDraft => {
                let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
                app.base_dir = Some(dir.clone());
                app.focus = Focus::Editor;
                let mut session = TestSession::new(app, 100, 30);
                session.key_char('x');
                assert!(session.app.note_dirty());
                session.key(key);
                assert_eq!(session.app.editor.text(), "");
                assert!(!session.app.note_dirty());
            }
            Command::Focus => {
                let app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
                let mut session = TestSession::new(app, 100, 30);
                assert_eq!(session.app.focus, Focus::Editor);
                session.key(key);
                assert_eq!(session.app.focus, Focus::Image);
            }
            Command::ToggleApproved => {
                let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
                app.focus = Focus::Image;
                let mut session = TestSession::new(app, 100, 30);
                assert!(session.app.current_approved());
                session.key(key);
                assert!(!session.app.current_approved());
            }
            Command::ToggleOverlay => {
                let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
                app.focus = Focus::Image;
                let mut session = TestSession::new(app, 100, 30);
                assert!(session.app.overlay_on);
                session.key(key);
                assert!(!session.app.overlay_on);
            }
            Command::ToggleCreateKind => {
                let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
                app.focus = Focus::Image;
                let mut session = TestSession::new(app, 100, 30);
                assert!(!session.app.create_good);
                session.key(key);
                assert!(session.app.create_good);
                assert!(session.screen_contains("new region kind: good"));
            }
            Command::DeleteRegion => {
                let mut view = dummy_view(&dir, true);
                view.golden_regions.push(debug::GoldenRegion {
                    number: 1,
                    bounds: [1, 1, 2, 2],
                    status: "bad".to_string(),
                    note: None,
                    linked_snapshot: None,
                    reason: None,
                });
                let mut app = ReviewApp::new_golden(vec![view]);
                app.focus = Focus::Image;
                app.selected_golden_region = Some(0);
                let mut session = TestSession::new(app, 100, 30);
                session.key(key);
                assert!(session.app.current().golden_regions.is_empty());
            }
            Command::CyclePrev | Command::CycleNext => {
                let mut view = dummy_view(&dir, true);
                for number in [1, 2] {
                    view.golden_regions.push(debug::GoldenRegion {
                        number,
                        bounds: [number as i32, 1, number as i32 + 1, 2],
                        status: "bad".to_string(),
                        note: None,
                        linked_snapshot: None,
                        reason: None,
                    });
                }
                let mut app = ReviewApp::new_golden(vec![view]);
                app.focus = Focus::Image;
                let mut session = TestSession::new(app, 100, 30);
                session.key(key);
                let expected = if command == Command::CycleNext { 0 } else { 1 };
                assert_eq!(session.app.selected_golden_region, Some(expected));
            }
            Command::Undo => {
                let mut view = dummy_view(&dir, true);
                view.golden_regions.push(debug::GoldenRegion {
                    number: 1,
                    bounds: [2, 2, 5, 5],
                    status: "bad".to_string(),
                    note: None,
                    linked_snapshot: None,
                    reason: None,
                });
                let mut app = ReviewApp::new_golden(vec![view]);
                app.focus = Focus::Image;
                app.push_region_undo();
                app.current_mut().golden_regions[0].bounds = [1, 1, 4, 4];
                let mut session = TestSession::new(app, 100, 30);
                session.key(key);
                assert_eq!(session.app.current().golden_regions[0].bounds, [2, 2, 5, 5]);
            }
            Command::PageUp | Command::PageDown => {
                let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
                app.term_width = 100;
                app.term_height = 30;
                app.focus = Focus::Llm;
                app.current_mut().analysis_expanded = true;
                app.current_mut().analysis = (0..100)
                    .map(|line| format!("line {line}"))
                    .collect::<Vec<_>>()
                    .join("\n");
                app.scroll_pane(Focus::Llm, if command == Command::PageDown { -1000 } else { 1000 });
                let before = app.llm_scroll;
                let mut session = TestSession::new(app, 100, 30);
                session.key(key);
                if command == Command::PageDown {
                    assert!(session.app.llm_scroll > before);
                } else {
                    assert!(session.app.llm_scroll < before);
                }
            }
            Command::ToggleAnalysis => {
                let mut view = dummy_view(&dir, true);
                std::fs::write(dir.join("analysis.md"), "LLM BODY\n").unwrap();
                refresh_view_document(&mut view);
                assert!(view.analysis_expanded);
                let app = ReviewApp::new_golden(vec![view]);
                let mut session = TestSession::new(app, 120, 40);
                assert!(session.screen_contains("LLM BODY"));
                session.key(key);
                assert!(!session.app.current().analysis_expanded);
                assert!(session.screen_contains("1 lines hidden"));
                session.key(key);
                assert!(session.app.current().analysis_expanded);
                assert!(session.screen_contains("LLM BODY"));
            }
            Command::DeleteSnapshot => {
                let mut view = dummy_view(&dir, true);
                view.in_memory = true;
                let app = ReviewApp::new_golden(vec![view]);
                let mut session = TestSession::new(app, 100, 30);
                session.key(key);
                assert_eq!(session.app.confirm_prompt, Some(ConfirmPrompt::DeleteSnapshot));
                assert!(session.screen_contains("Delete snapshot"));
            }
            Command::ReplaceSavedNote => {
                let mut view = dummy_view(&dir, true);
                view.has_persisted_note = true;
                let app = ReviewApp::new_golden(vec![view]);
                let mut session = TestSession::new(app, 100, 30);
                session.key(key);
                assert_eq!(
                    session.app.confirm_prompt,
                    Some(ConfirmPrompt::ReplaceSavedNote { delete: true })
                );
                assert!(session.screen_contains("Delete saved note"));
            }
            Command::ToggleHelp => {
                let app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
                let mut session = TestSession::new(app, 100, 30);
                session.key(key);
                assert!(session.app.help_open);
                assert!(session.screen_contains("Help"), "{}", session.screen_text());
                assert!(session.screen_contains("Tab"), "{}", session.screen_text());
                session.key(Key::Char('?'));
                assert!(!session.app.help_open);
            }
        }
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn every_keymap_command_has_an_observable_dispatch_effect() {
        for command in keymap::ALL_COMMANDS {
            exercise_command(*command);
        }
    }


    #[test]
    fn noop_mouse_holds_do_not_trigger_redraws() {
        let dir = temp_dir("harness_noop_hold");
        let mut view = dummy_view(&dir, true);
        let frame = vec![vec![blank_glyph(); 10]; 20];
        view.candidate = frame.clone();
        view.after = frame;
        let app = ReviewApp::new_golden(vec![view]);
        let mut session = TestSession::new(app, 120, 40);
        let start = square_term(&session.app, 2, 2);
        session.mouse(MouseEvent::Press(MouseButton::Left, start.0, start.1));
        let frames = session.frames;
        // Same-cell Hold is a no-op and must not redraw.
        session.mouse(MouseEvent::Hold(start.0, start.1));
        assert_eq!(session.frames, frames, "no-op hold redrew");
        // Moving to another cell changes the preview and redraws once.
        let moved = square_term(&session.app, 3, 2);
        session.mouse(MouseEvent::Hold(moved.0, moved.1));
        assert_eq!(session.frames, frames + 1, "preview move did not redraw");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn delete_snapshot_confirmation_cancel_then_delete_advances_queue() {
        let base = temp_dir("delete_snapshot");
        let first = make_note_fixture(&base, "0001", false);
        let second = make_note_fixture(&base, "0002", false);
        let mut app = ReviewApp::new(vec![first, second]);
        app.base_dir = Some(base.clone());
        let mut session = TestSession::new(app, 100, 30);
        session.key(Key::Ctrl('x'));
        assert!(session.screen_contains("Delete snapshot"), "{}", session.screen_text());
        assert!(session.screen_contains("Delete snapshot #0001"), "{}", session.screen_text());
        assert!(base.join("0001").exists(), "prompt must not delete before confirmation");
        session.key(Key::Esc);
        assert!(session.app.confirm_prompt.is_none());
        assert!(base.join("0001").exists(), "cancel must keep the fixture");
        assert!(session.screen_contains("cancelled"), "{}", session.screen_text());

        session.key(Key::Ctrl('x'));
        let (_, exit) = session.key_char('y');
        assert!(!exit, "deleting one of two snapshots must keep the session open");
        assert!(!base.join("0001").exists(), "confirmed delete must remove the fixture");
        assert!(base.join("0002").exists(), "next fixture must remain");
        assert_eq!(session.app.views.len(), 1);
        assert_eq!(session.app.current().number, "0002");
        assert!(session.screen_contains("deleted snapshot #0001"), "{}", session.screen_text());
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn deleting_last_snapshot_exits_after_confirmation() {
        let base = temp_dir("delete_last");
        let mut first = make_note_fixture(&base, "0001", false);
        first.in_memory = true;
        let mut app = ReviewApp::new(vec![first]);
        app.base_dir = Some(base.clone());
        let mut session = TestSession::new(app, 100, 30);
        session.key(Key::Ctrl('x'));
        let (_, exit) = session.key_char('y');
        assert!(exit, "deleting the only snapshot should exit the review loop");
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn replace_and_delete_saved_note_are_explicit_confirmed_actions() {
        let base = temp_dir("note_confirm");
        let mut view = make_note_fixture(&base, "0001", false);
        view.snapshot_root = base.join("0001");
        view.has_persisted_note = true;
        refresh_view_document(&mut view);
        let mut app = ReviewApp::new_golden(vec![view]);
        app.base_dir = Some(base.clone());
        app.term_width = 100;
        app.term_height = 30;
        app.editor = TextBuffer::from_text("replacement note");
        app.note_baseline.clear();
        let mut session = TestSession::new(app, 100, 30);
        session.key(Key::Ctrl('e'));
        assert!(session.screen_contains("Replace saved note"), "{}", session.screen_text());
        assert!(session.screen_contains("original note will be overwritten"), "{}", session.screen_text());
        session.key(Key::Esc);
        assert_eq!(
            std::fs::read_to_string(base.join("0001/notes.md")).unwrap(),
            "# old\n",
            "cancel must preserve saved note"
        );
        assert_eq!(session.app.editor.text(), "replacement note");

        session.key(Key::Ctrl('e'));
        session.key_char('y');
        assert_eq!(
            std::fs::read_to_string(base.join("0001/notes.md")).unwrap(),
            "replacement note\n"
        );
        assert!(session.app.current().has_persisted_note);
        assert_eq!(session.app.editor.text(), "replacement note\n");
        assert!(!session.app.note_dirty());
        assert!(session.screen_contains("replaced saved note"), "{}", session.screen_text());

        session.key(Key::Ctrl('d'));
        session.app.editor = TextBuffer::new();
        session.key(Key::Ctrl('e'));
        assert!(session.screen_contains("Delete saved note"), "{}", session.screen_text());
        session.key_char('y');
        assert!(!base.join("0001/notes.md").exists());
        assert!(!session.app.current().has_persisted_note);
        assert_eq!(session.app.editor.text(), "");
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn sidebar_panes_scroll_with_mouse_wheel_and_help_opens_from_notes_focus() {
        let base = temp_dir("sidebar_scroll");
        let root = base.join("0001");
        std::fs::create_dir_all(root.join("snapshot")).unwrap();
        std::fs::write(root.join("snapshot/screen.txt"), cell_text('A')).unwrap();
        std::fs::write(
            root.join("snapshot/review.json"),
            r#"{"kind":"self_snapshot","approved":false,"regions":[]}"#,
        )
        .unwrap();
        let long_note = (0..80)
            .map(|i| format!("long description line {i}: why this capture exists"))
            .collect::<Vec<_>>()
            .join("\n");
        std::fs::write(root.join("notes.md"), long_note).unwrap();
        std::fs::write(
            root.join("analysis.md"),
            (0..80)
                .map(|i| format!("llm line {i}"))
                .collect::<Vec<_>>()
                .join("\n"),
        )
        .unwrap();
        let mut view = load_view(&root).unwrap();
        refresh_view_document(&mut view);
        view.analysis_expanded = true;
        let mut app = ReviewApp::new_golden(vec![view]);
        app.term_width = 100;
        app.term_height = 30;
        let mut session = TestSession::new(app, 100, 30);
        assert_eq!(session.app.focus, Focus::Editor);
        assert!(session.app.notes_rect().is_some());
        let llm = session.app.sidebar_pane_rect(Focus::Llm).unwrap();
        let before = session.app.llm_scroll;
        session.mouse_input(MouseInput {
            kind: MouseKind::WheelDown,
            button: Some(MouseButton::WheelDown),
            x: llm.x + 2,
            y: llm.y + 3,
            modifiers: Default::default(),
        });
        assert!(session.app.llm_scroll > before, "wheel over llm pane must scroll");
        session.key(Key::Char('?'));
        assert!(session.app.help_open);
        assert!(session.screen_contains("Help"), "{}", session.screen_text());
        session.key(Key::Esc);
        assert!(!session.app.help_open);
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn no_diff_guidance_appears_only_without_rationale_or_edits() {
        let base = temp_dir("no_diff_guidance");
        let mut view = make_note_fixture(&base, "0001", false);
        view.solved = false;
        view.candidate = vec![vec![blank_glyph(); 2]; 2];
        view.after = view.candidate.clone();
        refresh_view_document(&mut view);
        let app = ReviewApp::new_golden(vec![view]);
        let mut session = TestSession::new(app, 120, 30);
        assert!(session.screen_contains("no visual difference"), "{}", session.screen_text());
        session.app.current_mut().has_persisted_note = true;
        session.app.dirty = true;
        let mut out = Vec::new();
        session.app.draw(&mut out).unwrap();
        assert!(!session.screen_contains("no visual difference"), "{}", session.screen_text());
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn sidebar_mouse_wheel_scrolls_panes_and_clicks_focus_and_select() {
        let base = temp_dir("sidebar_mouse");
        let mut first = dummy_view(&base.join("0001"), false);
        first.number = "0001".to_string();
        for number in 1..=12 {
            first.golden_regions.push(debug::GoldenRegion {
                number,
                bounds: [1, 1, 2, 2],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            });
        }
        first.analysis_expanded = true;
        first.analysis = (0..50)
            .map(|line| format!("analysis line {line}"))
            .collect::<Vec<_>>()
            .join("\n");
        let mut views = vec![first];
        for index in 2..=6 {
            let mut view = dummy_view(&base.join(format!("{index:04}")), false);
            view.number = format!("{index:04}");
            views.push(view);
        }
        let mut app = ReviewApp::new_golden(views);
        app.term_width = 100;
        app.term_height = 28;
        let mut session = TestSession::new(app, 100, 28);

        let wheel = |session: &mut TestSession, pane: Focus, down: bool| {
            let rect = session.app.sidebar_pane_rect(pane).unwrap();
            session.mouse_input(MouseInput {
                kind: if down { MouseKind::WheelDown } else { MouseKind::WheelUp },
                button: Some(if down { MouseButton::WheelDown } else { MouseButton::WheelUp }),
                x: rect.x + 2,
                y: rect.y + 2,
                modifiers: Default::default(),
            });
        };
        wheel(&mut session, Focus::Regions, true);
        assert!(session.app.regions_scroll > 0, "regions wheel must scroll");
        wheel(&mut session, Focus::Llm, true);
        assert!(session.app.llm_scroll > 0, "llm wheel must scroll");
        wheel(&mut session, Focus::Queue, true);
        assert!(session.app.queue_scroll > 0, "queue wheel must scroll");

        session.app.regions_scroll = 0;
        session.app.dirty = true;
        let mut out = Vec::new();
        session.app.draw(&mut out).unwrap();
        let regions = session.app.sidebar_pane_rect(Focus::Regions).unwrap().inner();
        session.mouse(MouseEvent::Press(
            MouseButton::Left,
            regions.x + 1,
            regions.y + 1,
        ));
        assert_eq!(session.app.focus, Focus::Regions);
        assert_eq!(session.app.selected_golden_region, Some(0));

        // Clicking the second queue row jumps to the second snapshot.
        session.app.queue_scroll = 0;
        session.app.dirty = true;
        let mut out = Vec::new();
        session.app.draw(&mut out).unwrap();
        let queue = session.app.sidebar_pane_rect(Focus::Queue).unwrap().inner();
        session.mouse(MouseEvent::Press(
            MouseButton::Left,
            queue.x + 1,
            queue.y + 2,
        ));
        assert_eq!(session.app.index, 1);
        assert_eq!(session.app.focus, Focus::Queue);
        let _ = std::fs::remove_dir_all(&base);
    }

    #[test]
    fn draft_revert_restores_saved_human_notes_instead_of_clearing_them() {
        let dir = temp_dir("revert_notes");
        std::fs::write(dir.join("notes.md"), "# saved note\n").unwrap();
        let mut view = dummy_view(&dir, false);
        view.golden_regions.push(debug::GoldenRegion {
            number: 1,
            bounds: [1, 1, 2, 2],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
        view.golden_regions_baseline = Vec::new();
        let mut app = ReviewApp::new(vec![view]);
        app.term_width = 100;
        app.term_height = 30;
        assert_eq!(app.editor.text(), "# saved note\n");
        for ch in " edited".chars() {
            app.handle_event(Event::Key(Key::Char(ch)));
        }
        assert!(app.note_dirty());
        assert!(app.regions_dirty());
        app.handle_event(Event::Key(Key::Ctrl('d')));
        assert_eq!(app.editor.text(), "# saved note\n");
        assert!(!app.note_dirty());
        assert!(!app.regions_dirty());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn tab_cycles_every_pane_and_updates_expanded_sidebar_pane() {
        let dir = temp_dir("tab_cycle");
        let app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        let mut session = TestSession::new(app, 100, 30);
        assert_eq!(session.app.focus, Focus::Editor);
        assert_eq!(session.app.sidebar_expanded, Focus::Editor);
        for expected in [Focus::Image, Focus::Regions, Focus::Queue, Focus::Llm, Focus::Editor] {
            session.key(Key::Char('\t'));
            assert_eq!(session.app.focus, expected);
            if expected.is_sidebar() {
                assert_eq!(session.app.sidebar_expanded, expected);
            }
        }
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn selected_sidebar_pane_expands_and_others_split_remainder_evenly() {
        let dir = temp_dir("sidebar_expand");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.term_width = 100;
        app.term_height = 30;
        let panes = app.sidebar_panes().unwrap();
        assert!(panes.notes.height > panes.regions.height);
        assert!((panes.regions.height as i32 - panes.queue.height as i32).abs() <= 1);
        assert!((panes.queue.height as i32 - panes.llm.height as i32).abs() <= 1);
        let total: u16 = panes.notes.height + panes.regions.height + panes.queue.height + panes.llm.height;
        assert_eq!(total, app.sidebar_rect().unwrap().height);

        app.focus = Focus::Queue;
        app.sidebar_expanded = Focus::Queue;
        let panes = app.sidebar_panes().unwrap();
        assert!(panes.queue.height > panes.notes.height);
        assert!((panes.notes.height as i32 - panes.regions.height as i32).abs() <= 1);
        assert!((panes.regions.height as i32 - panes.llm.height as i32).abs() <= 1);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn sidebar_frame_drag_resizes_width_within_image_minimum() {
        let dir = temp_dir("sidebar_resize");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.term_width = 100;
        app.term_height = 30;
        let before = app.sidebar_rect().unwrap();
        // Default sidebar starts at x=66 (width 34 at 100 columns).
        let press_x = before.x + 1; // 1-based terminal column on frame
        app.handle_event(Event::Mouse(termion::event::MouseEvent::Press(
            MouseButton::Left,
            press_x,
            5,
        )));
        assert!(app.sidebar_resizing);
        let drag_x = 50u16; // 0-based border target -> width 50 at 100 cols
        app.handle_event(InputEvent::Mouse(MouseInput {
            kind: MouseKind::Hold,
            button: None,
            x: drag_x + 1,
            y: 5,
            modifiers: Default::default(),
        }));
        let after = app.sidebar_rect().unwrap();
        assert_eq!(after.width, 50);
        assert!(app.term_width - after.width >= 40);
        // Dragging too far clamps to keep 40 columns for the image.
        app.handle_event(InputEvent::Mouse(MouseInput {
            kind: MouseKind::Hold,
            button: None,
            x: 5,
            y: 5,
            modifiers: Default::default(),
        }));
        assert_eq!(app.sidebar_rect().unwrap().width, 60);
        app.handle_event(InputEvent::Mouse(MouseInput {
            kind: MouseKind::Release,
            button: None,
            x: 6,
            y: 5,
            modifiers: Default::default(),
        }));
        assert!(!app.sidebar_resizing);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn off_crop_diff_count_reports_changes_outside_the_shared_crop() {
        let mut before = vec![vec![Glyph::new('A', RGB8::new(1, 1, 1), RGB8::new(0, 0, 0)); 4]; 6];
        let mut after = before.clone();
        after[5][3] = Glyph::new('B', RGB8::new(1, 1, 1), RGB8::new(0, 0, 0));
        before[0][0] = Glyph::new('A', RGB8::new(1, 1, 1), RGB8::new(0, 0, 0));
        let crop = Crop { x0: 0, x1: 4, y0: 0, y1: 4 };
        assert_eq!(off_crop_diff_count(&before, &after, &crop), 1);
        let full = Crop { x0: 0, x1: 6, y0: 0, y1: 4 };
        assert_eq!(off_crop_diff_count(&before, &after, &full), 0);
    }

    #[test]
    fn clicking_past_notes_end_shows_virtual_newline_and_materializes_on_typing() {
        use termion::event::{MouseButton, MouseEvent};
        let dir = temp_dir("notes_tail");
        std::fs::write(dir.join("notes.md"), "# saved").unwrap();
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.term_width = 100;
        app.term_height = 30;
        let mut session = TestSession::new(app, 100, 30);
        let notes = session.app.notes_rect().unwrap().inner();
        let click_x = notes.x + 1;
        let click_y = notes.y + 4; // below the single content line
        session.mouse(MouseEvent::Press(
            MouseButton::Left,
            click_x,
            click_y,
        ));
        assert!(session.app.notes_tail_cursor);
        assert_eq!(session.app.editor.text(), "# saved");
        assert!(!session.app.note_dirty());
        session.app.dirty = true;
        let mut out = Vec::new();
        session.app.draw(&mut out).unwrap();
        let cursor_cell = session
            .cells()
            .get(&(notes.x, notes.y + 1))
            .expect("virtual cursor cell");
        assert_eq!(cursor_cell.bg_color, RGB8::new(150, 150, 60));
        session.key_char('x');
        assert_eq!(session.app.editor.text(), "# saved\nx");
        assert!(!session.app.notes_tail_cursor);
        assert!(session.app.note_dirty());

        // If a trailing newline already exists, clicking past the end reuses
        // the empty final line instead of adding another newline.
        let dir2 = temp_dir("notes_tail_existing");
        std::fs::write(dir2.join("notes.md"), "# saved\n").unwrap();
        let mut app = ReviewApp::new(vec![dummy_view(&dir2, false)]);
        app.term_width = 100;
        app.term_height = 30;
        let mut session = TestSession::new(app, 100, 30);
        let notes = session.app.notes_rect().unwrap().inner();
        session.mouse(MouseEvent::Press(
            MouseButton::Left,
            notes.x + 1,
            notes.y + 5,
        ));
        assert!(!session.app.notes_tail_cursor);
        session.key_char('x');
        assert_eq!(session.app.editor.text(), "# saved\nx");
        let _ = std::fs::remove_dir_all(&dir);
        let _ = std::fs::remove_dir_all(&dir2);
    }

    #[test]
    fn notes_focus_supports_word_editing_and_document_navigation_shortcuts() {
        let dir = temp_dir("word_edit");
        std::fs::write(dir.join("notes.md"), "alpha beta  gamma\nsecond line").unwrap();
        let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
        app.term_width = 100;
        app.term_height = 30;
        let mut session = TestSession::new(app, 100, 30);
        assert_eq!(session.app.focus, Focus::Editor);
        session.send(InputEvent::BufferStart);
        session.send(InputEvent::WordRight);
        session.send(InputEvent::WordRight);
        session.send(InputEvent::WordRight);
        session.send(InputEvent::DeleteWordBack);
        assert_eq!(session.app.editor.text(), "alpha beta  \nsecond line");
        session.send(InputEvent::DeleteWordBack);
        assert_eq!(session.app.editor.text(), "alpha \nsecond line");
        session.send(InputEvent::WordLeft);
        assert_eq!(session.app.editor.cursor_position(), (0, 0));
        session.send(InputEvent::WordRight);
        assert_eq!(session.app.editor.cursor_position(), (0, 5));
        session.send(InputEvent::DeleteWordForward);
        assert_eq!(session.app.editor.text(), "alpha\nsecond line");
        session.send(InputEvent::BufferEnd);
        assert_eq!(session.app.editor.cursor_position(), (1, 11));
        session.send(InputEvent::BufferStart);
        assert_eq!(session.app.editor.cursor_position(), (0, 0));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn warning_status_wraps_to_two_rows_without_pushing_hints_off_screen() {
        let dir = temp_dir("status_wrap");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.term_width = 60;
        app.term_height = 24;
        app.notify(
            "this is a deliberately long warning that cannot fit on a single narrow status row",
            MessageLevel::Warning,
        );
        let session = TestSession::new(app, 60, 24);
        assert_eq!(session.app.status_height(), 2);
        let hints_height = session.app.hint_lines().len() as u16;
        let hints_start = session.height - hints_height;
        let row1 = session.row(hints_start - 2);
        let row2 = session.row(hints_start - 1);
        assert!(row1.contains("deliberately long warning"), "{row1}");
        assert!(row2.contains("single narrow status row"), "{row2}");
        assert!(session.row(hints_start).contains("FOCUS"));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn tier_prominence_uses_distinct_backgrounds_and_focus_surfaces() {
        let dir = temp_dir("tier_prominence");
        let app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        let mut session = TestSession::new(app, 120, 30);
        let title_bg = session.cells().get(&(0, 0)).unwrap().bg_color;
        assert_eq!(title_bg, TITLE_BG);
        let hints_height = session.app.hint_lines().len() as u16;
        let hints_start = session.height - hints_height;
        let status_row = hints_start - 1;
        let note_focus_bg = session.cells().get(&(0, hints_start)).unwrap().bg_color;
        assert_eq!(note_focus_bg, RGB8::new(70, 44, 16));
        let status_bg = session.cells().get(&(0, status_row)).unwrap().bg_color;
        assert_eq!(status_bg, DOC_BG);

        session.key(Key::Char('\t'));
        assert_eq!(session.app.focus, Focus::Image);
        let image_focus_bg = session.cells().get(&(0, hints_start)).unwrap().bg_color;
        assert_eq!(image_focus_bg, RGB8::new(20, 46, 70));
        assert_ne!(image_focus_bg, note_focus_bg);

        session.key(Key::Ctrl('x'));
        let modal_bg = session
            .cells()
            .get(&(session.width / 2, session.height / 2))
            .unwrap()
            .bg_color;
        assert_eq!(modal_bg, RGB8::new(24, 26, 40));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn store_delete_and_note_updates_respect_lock_and_base_boundary() {
        let base = temp_dir("store_delete_lock");
        let _view = make_note_fixture(&base, "0001", false);
        let root = base.join("0001");
        let held = SnapshotLock::acquire(&base).unwrap();
        assert!(delete_snapshot(&base, &root).is_err(), "live lock must block deletion");
        assert!(
            replace_or_delete_saved_note(&base, &root, "new note").is_err(),
            "live lock must block note replacement"
        );
        drop(held);
        assert!(root.exists());
        let outside = temp_dir("store_delete_outside");
        let outside_root = make_note_fixture(&outside, "0002", false).snapshot_root;
        assert!(delete_snapshot(&base, &outside_root).is_err());
        assert!(outside_root.exists(), "outside fixture must not be deleted");
        assert!(delete_snapshot(&base, &root).is_ok());
        assert!(!root.exists());
        let _ = std::fs::remove_dir_all(&base);
        let _ = std::fs::remove_dir_all(&outside);
    }

}

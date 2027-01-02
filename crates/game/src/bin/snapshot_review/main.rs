//! Review filed issue captures and solved goldens in the terminal.
//!
//! Standalone and terminal-only: it renders the current working tree beside the
//! saved reference, shows a classified diff, and edits snapshot notes/regions.
//! `^s` saves annotations/candidate render (auto/updating archive approval when
//! appropriate) and game snapshots can also commit explicit archive approval
//! with `^a`; `^n`/`^p` navigate while preserving in-memory drafts. See
//! `docs/SNAPSHOT_REVIEW.md`. (The repo-root `./snapshot-review` wrapper runs
//! this bin through cargo.)

mod draw;
mod input;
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

use std::io::{stdout, Write};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicI32, Ordering};
use std::sync::mpsc;
use std::time::{Duration, Instant};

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
const STATUS_APPROVED_FG: RGB8 = RGB8::new(150, 230, 160);
const STATUS_CHANGED_FG: RGB8 = RGB8::new(255, 215, 130);
const STATUS_PENDING_FG: RGB8 = RGB8::new(160, 195, 240);
const STATUS_INVALID_FG: RGB8 = RGB8::new(255, 150, 150);
const REGIONS_TABLE_HEADER: &str = "#   X0  Y0  X1  Y1";
const QUEUE_TABLE_HEADER: &str = "  ID STATUS   CHARS REG DIRTY";

pub(crate) fn approval_status_fg(state: &ApprovalState) -> RGB8 {
    match state {
        ApprovalState::Approved => STATUS_APPROVED_FG,
        ApprovalState::ChangedSince => STATUS_CHANGED_FG,
        ApprovalState::Unapproved => STATUS_PENDING_FG,
        ApprovalState::InvalidArchive { .. } => STATUS_INVALID_FG,
    }
}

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

fn terminal_dimensions(reported: Option<(u16, u16)>) -> (u16, u16) {
    reported
        .filter(|&(width, height)| width > 0 && height > 0)
        .unwrap_or((120, 40))
}

fn current_terminal_size() -> (u16, u16) {
    terminal_dimensions(terminal_size().ok())
}

struct CliOptions {
    base: PathBuf,
    mode: ReviewMode,
    targets: Vec<String>,
    all: bool,
    fresh: bool,
    filter: QueueFilter,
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
        filter: QueueFilter::All,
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
            "--filter" => {
                i += 1;
                let Some(value) = args.get(i) else {
                    return Err(());
                };
                let Some(filter) = QueueFilter::parse(value) else {
                    return Err(());
                };
                options.filter = filter;
            }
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
    let snapshot_roots = if options.mode == ReviewMode::Golden
        || options.all
        || options.targets.is_empty()
    {
        let roots = discover_open_snapshots(&options.base)?;
        if roots.is_empty() {
            return Err("no snapshots to review".to_string());
        }
        roots
    } else {
        options
            .targets
            .iter()
            .map(|target| resolve_snapshot_root(target, &options.base))
            .collect::<Result<Vec<_>, _>>()?
    };
    let views = load_views_metadata(&snapshot_roots)?;
    let views: Vec<SnapshotView> = views
        .into_iter()
        .filter(|view| options.filter.matches(view, false))
        .collect();
    if views.is_empty() {
        return Err(format!(
            "no snapshots match filter '{}'",
            options.filter.label()
        ));
    }
    let mut app =
        ReviewApp::new_with_mode(views, options.mode, Some(options.base.clone()), options.fresh);
    app.ensure_current_hydrated()?;
    run_tui(&mut app)
}

// --- TUI ---

enum Action {
    None,
    Redraw,
    SaveAndNext,
    SaveAndLeave(LeaveTarget),
    Move(SnapshotMove),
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
        /// False when this press only moved focus into the image, so a plain
        /// click focuses without creating a region; drags still create.
        click_creates: bool,
    },
    Region(RegionDrag),
    Pan {
        start_term: (i32, i32),
        start_pan: (i32, i32),
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum SnapshotMove {
    Next,
    Previous,
    Jump(usize),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum LeaveTarget {
    Move(SnapshotMove),
    NewGame,
    NewSelf,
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

impl SidebarPanes {
    fn iter(&self) -> [(Focus, Rect); 4] {
        [
            (Focus::Editor, self.notes),
            (Focus::Regions, self.regions),
            (Focus::Queue, self.queue),
            (Focus::Llm, self.llm),
        ]
    }

    fn rect(&self, pane: Focus) -> Option<Rect> {
        self.iter()
            .into_iter()
            .find_map(|(focus, rect)| (focus == pane).then_some(rect))
    }

    fn hit(&self, x: u16, y: u16) -> Option<(Focus, Rect)> {
        self.iter()
            .into_iter()
            .find(|(_, rect)| rect.contains(x, y))
    }
}

struct ReviewApp {
    views: Vec<SnapshotView>,
    index: usize,
    active: SessionState,
    /// App-global queue viewport offset; auto-follows the active snapshot.
    queue_scroll: usize,
    last_note_undo: Option<Instant>,
    sessions: Vec<SessionState>,
    message: Option<String>,
    message_level: MessageLevel,
    term_width: u16,
    term_height: u16,
    last: CellGrid,
    dirty: bool,
    focus: Focus,
    /// Active mouse gesture (creation drag or move/resize of a region).
    gesture: Option<Gesture>,
    after_pane: Option<PaneGeometry>,
    quit_prompt: bool,
    leave_prompt: Option<LeaveTarget>,
    approve_prompt: bool,
    sidebar_width: Option<u16>,
    sidebar_expanded: Focus,
    sidebar_resizing: bool,
    help_open: bool,
    help_scroll: usize,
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

struct FrameLayout {
    hint_lines: Vec<String>,
    status_height: u16,
    main_bottom: u16,
    sidebar: Option<Rect>,
    panes: Option<SidebarPanes>,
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
        let (term_width, term_height) = current_terminal_size();
        let sessions: Vec<SessionState> = views
            .iter()
            .map(SessionState::for_view)
            .collect();
        let state_path = base
            .as_deref()
            .and_then(|base| review_state_path(base, mode));
        let mut app = ReviewApp {
            views,
            index: 0,
            active: SessionState::default(),
            queue_scroll: 0,
            last_note_undo: None,
            sessions,
            message: None,
            message_level: MessageLevel::Info,
            term_width,
            term_height,
            last: CellGrid::empty(),
            dirty: true,
            focus: Focus::Editor,
            gesture: None,
            after_pane: None,
            quit_prompt: false,
            leave_prompt: None,
            approve_prompt: false,
            sidebar_width: None,
            sidebar_expanded: Focus::Editor,
            sidebar_resizing: false,
            help_open: false,
            help_scroll: 0,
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

    fn ensure_current_hydrated(&mut self) -> Result<(), String> {
        let root = self.current().snapshot_root.clone();
        hydrate_view(&mut self.views[self.index])
            .map_err(|error| format!("{}: {error}", root.display()))
    }

    fn apply_hydrated(&mut self, root: PathBuf, result: Result<SnapshotView, String>) {
        let Some(index) = self
            .views
            .iter()
            .position(|view| view.snapshot_root == root && !view.hydrated)
        else {
            return;
        };
        let is_current = index == self.index;
        match result {
            Ok(mut view) => {
                view.state_revision = self.views[index].state_revision.wrapping_add(1);
                self.views[index] = view;
                if is_current {
                    self.metrics_cache = None;
                }
                self.dirty = true;
            }
            Err(error) => {
                self.views[index].hydration_error = Some(error);
                self.dirty = true;
            }
        }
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
    }

    fn save_state(&self) -> Result<(), String> {
        let Some(path) = self.state_path.as_ref() else {
            return Ok(());
        };
        let body = serde_json::json!({
            "current": self.current().state_key(),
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

    fn key_context(&self) -> keymap::KeyContext {
        if self.leave_prompt.is_some() {
            keymap::KeyContext::LeavePrompt
        } else if self.quit_prompt {
            keymap::KeyContext::QuitPrompt
        } else if self.approve_prompt {
            keymap::KeyContext::ApprovePrompt
        } else if self.help_open {
            keymap::KeyContext::Help
        } else {
            keymap::KeyContext::Pane(self.focus)
        }
    }

    fn restore_saved_action(&mut self, saved: &SavedUndo) -> Result<String, String> {
        let base = self.snapshot_base_dir();
        restore_persisted_files(&saved.files, &base)?;
        let idx = self.index;
        self.views[idx].restore_undo_state(saved.view.clone());
        self.sessions[idx] = saved.session.clone();
        self.active = saved.session.clone();
        self.store_session();
        self.metrics_cache = None;
        self.last_note_undo = None;
        self.dirty = true;
        Ok(format!(
            "undid {} of #{}",
            match saved.kind {
                SavedUndoKind::Save => "save",
                SavedUndoKind::Approve => "approval",
            },
            saved.number
        ))
    }

    fn note_dirty(&self) -> bool {
        self.active.note.text() != self.active.note_baseline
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
        self.sessions[self.index] = self.active.clone();
    }

    fn load_session(&mut self) {
        self.active = self.sessions.get(self.index).cloned().unwrap_or_default();
    }

    fn discard_current_edits(&mut self) {
        self.last_note_undo = None;
        let view = &mut self.views[self.index];
        view.golden_regions = view.golden_regions_baseline.clone();
        view.undo_stack
            .retain(|action| matches!(action, UndoAction::Saved(_)));
        self.active.note = TextBuffer::from_text(&self.active.note_baseline);
        self.active.note_tail_cursor = false;
        self.active.selected_region = None;
        self.store_session();
        self.refresh_current_document();
    }

    fn discard_all_edits(&mut self) {
        self.last_note_undo = None;
        for view in &mut self.views {
            view.golden_regions = view.golden_regions_baseline.clone();
            view.undo_stack.clear();
            refresh_view_document(view);
        }
        for session in &mut self.sessions {
            session.note = TextBuffer::from_text(&session.note_baseline);
            session.selected_region = None;
        }
        self.active.note = TextBuffer::from_text(&self.active.note_baseline);
        self.active.note_tail_cursor = false;
        self.active.selected_region = None;
    }

    fn refresh_current_document(&mut self) {
        refresh_view_document(&mut self.views[self.index]);
    }

    fn snapshot_base_dir(&self) -> PathBuf {
        if let Some(base) = &self.base_dir {
            return base.clone();
        }
        self.current()
            .snapshot_root
            .parent()
            .map(Path::to_path_buf)
            .unwrap_or_default()
    }

    fn allocate_snapshot_number(&self) -> String {
        let mut max = 0u32;
        let base = self.snapshot_base_dir();
        if let Ok(entries) = std::fs::read_dir(&base) {
            for entry in entries.flatten() {
                if let Some(n) = entry.file_name().to_str().and_then(|s| s.parse::<u32>().ok()) {
                    max = max.max(n);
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

    fn insert_new_snapshot(&mut self, view: SnapshotView) {
        self.store_session();
        let at = self.index;
        self.views.insert(at, view);
        self.sessions.insert(at, SessionState::default());
        self.load_session();
        self.sidebar_expanded = Focus::Editor;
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
        let copied_note = self.active.note.text();
        let copied_regions = self.current().golden_regions.clone();
        let copied_next = self.current().next_golden_region_number;
        let mut view = SnapshotView {
            number,
            snapshot_root: root,
            kind: SnapshotKind::Game,
            in_memory: true,
            game_state_text,
            input_history_text,
            candidate: after.clone(),
            after,
            has_persisted_note: !copied_note.trim().is_empty(),
            golden_regions: copied_regions.clone(),
            golden_regions_baseline: copied_regions,
            next_golden_region_number: copied_next,
            undo_stack: Vec::new(),
            approval: ApprovalInfo::default(),
            analysis: String::new(),
            state_revision: 0,
            hydrated: true,
            hydration_error: None,
        };
        refresh_view_document(&mut view);
        let id = view.number.clone();
        self.insert_new_snapshot(view);
        self.active.note = TextBuffer::from_text(&copied_note);
        self.active.note_baseline = copied_note;
        self.active.note_tail_cursor = false;
        self.store_session();
        self.notify(
            format!("created in-memory snapshot {id} from current render; annotate then ^s to save"),
            MessageLevel::Info,
        );
        Action::Redraw
    }

    fn create_self_snapshot(&mut self) -> Action {
        let w = self.term_width.max(1) as usize;
        let h = self.term_height.max(1) as usize;
        let mut buffer = vec![vec![blank_glyph(); h]; w];
        for (x, y, glyph) in self.last.iter() {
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
            kind: SnapshotKind::SelfSnapshot,
            in_memory: true,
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
            state_revision: 0,
            hydrated: true,
            hydration_error: None,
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

    fn save_current_snapshot(&mut self) -> Result<NoteOutcome, String> {
        self.save_current_snapshot_inner(false)
    }

    fn approve_current_render(&mut self) -> Action {
        if self.current().kind != SnapshotKind::Game {
            self.notify(
                "self snapshots have no game approval archive to update",
                MessageLevel::Warning,
            );
            return Action::Redraw;
        }
        let number = self.current().number.clone();
        match self.save_current_snapshot_inner(true) {
            Ok(_) => {
                self.notify(
                    format!("approved current render for #{number}"),
                    MessageLevel::Success,
                );
                Action::Redraw
            }
            Err(error) => {
                self.notify(format!("approval failed: {error}"), MessageLevel::Error);
                Action::Redraw
            }
        }
    }

    fn save_current_snapshot_inner(&mut self, force_approve: bool) -> Result<NoteOutcome, String> {
        let idx = self.index;
        let number = self.current().number.clone();
        let kind = self.current().kind;
        let in_memory = self.current().in_memory;
        let note_text = self.active.note.text();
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
        let game_state_text = self.current().game_state_text.clone();
        let input_history_text = self.current().input_history_text.clone();
        let undo_view = self.current().capture_undo_state();
        let undo_session = self.active.clone();
        let undo_files = capture_persisted_files(&old_root, &rendered);
        let commit = save_snapshot(&SaveRequest {
            base: &base,
            old_root: &old_root,
            number: &number,
            kind,
            in_memory,
            force_approve,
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
            view.has_persisted_note = if in_memory {
                !trimmed.trim().is_empty()
            } else {
                view.has_persisted_note || !trimmed.trim().is_empty()
            };
            view.golden_regions_baseline = regions.clone();
        }
        if commit.approval_committed {
            self.refresh_after_approval()?;
        } else {
            self.refresh_after_candidate_save()?;
        }
        if matches!(commit.outcome, NoteOutcome::Saved { .. }) {
            let baseline = format!("{}
", trimmed.trim_end());
            self.active.note = TextBuffer::from_text(&baseline);
            self.active.note_baseline = baseline;
            self.active.note_tail_cursor = false;
            self.store_session();
        }
        self.last_note_undo = None;
        self.refresh_current_document();
        if in_memory {
            // Creating a new snapshot is final: its undo stack starts clean.
            self.current_mut().undo_stack.clear();
        } else {
            let stack = &mut self.current_mut().undo_stack;
            stack.push(UndoAction::Saved(Box::new(SavedUndo {
                kind: if force_approve {
                    SavedUndoKind::Approve
                } else {
                    SavedUndoKind::Save
                },
                number: number.clone(),
                view: undo_view,
                session: undo_session,
                files: undo_files,
            })));
            if stack.len() > 32 {
                stack.remove(0);
            }
        }
        Ok(commit.outcome)
    }

    fn reset_transient_state(&mut self) {
        self.message = None;
        self.message_level = MessageLevel::Info;
        self.gesture = None;
        self.after_pane = None;
        self.quit_prompt = false;
        self.leave_prompt = None;
        self.approve_prompt = false;
        self.help_open = false;
        self.help_scroll = 0;
        self.sidebar_resizing = false;
        self.last.clear();
        self.dirty = true;
    }

    /// Switch to `target`, hydrating it first and persisting session/queue
    /// state. Returns whether the active snapshot changed.
    fn switch_to(&mut self, target: usize) -> bool {
        if target >= self.views.len() || target == self.index {
            return false;
        }
        if let Err(error) = hydrate_view(&mut self.views[target]) {
            let root = self.views[target].snapshot_root.clone();
            self.notify(
                format!("could not load {}: {error}", root.display()),
                MessageLevel::Error,
            );
            return false;
        }
        self.store_session();
        self.index = target;
        self.load_session();
        self.reset_transient_state();
        self.ensure_current_queue_visible();
        if let Err(error) = self.save_state() {
            self.notify(format!("could not save queue state: {error}"), MessageLevel::Warning);
        }
        true
    }

    fn finish_sweep(&mut self) {
        self.store_session();
        let _ = self.save_state();
    }

    /// Move by a signed snapshot offset; `false` when the queue edge is hit.
    /// Advancing past the last snapshot ends the sweep.
    fn move_by(&mut self, delta: i32) -> bool {
        if delta == 0 {
            return false;
        }
        let target = self.index as i32 + delta;
        if target < 0 || target >= self.views.len() as i32 {
            if delta > 0 {
                self.finish_sweep();
            }
            return false;
        }
        self.switch_to(target as usize);
        true
    }

    fn advance(&mut self) -> bool {
        self.move_by(1)
    }

    fn retreat(&mut self) -> bool {
        self.move_by(-1)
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
        self.last_note_undo = None;
        refresh_view_document(view);
        self.active.alternate_reference = false;
        self.active.selected_region = None;
        self.active.pan = (0, 0);
        self.store_session();
        Ok(())
    }

    fn refresh_after_candidate_save(&mut self) -> Result<(), String> {
        let snapshot_dir = self.current().snapshot_root.join("snapshot");
        let saved_text = std::fs::read_to_string(snapshot_dir.join("screen.txt"))
            .map_err(|error| format!("could not read candidate screen.txt: {error}"))?;
        let rows = debug::parse_screen_text(&saved_text)?;
        let candidate = cells_to_buffer(&rows);
        let dims = (candidate.len(), candidate.first().map_or(0, Vec::len));
        let info = load_approval_info(&snapshot_dir, &saved_text, Some(dims))?;
        let view = &mut self.views[self.index];
        view.candidate = candidate;
        view.approval = info;
        self.last_note_undo = None;
        refresh_view_document(view);
        Ok(())
    }

    /// Pane-local character cell for a terminal coordinate inside the pane.
    fn note_dirty_for_index(&self, index: usize) -> bool {
        self.sessions
            .get(index)
            .is_some_and(|session| session.note.text() != session.note_baseline)
            || (index == self.index && self.note_dirty())
    }

    fn jump_to(&mut self, index: usize) {
        if index >= self.views.len() || index == self.index {
            return;
        }
        if self.has_unsaved_edits() {
            self.leave_prompt = Some(LeaveTarget::Move(SnapshotMove::Jump(index)));
            self.notify(
                "unsaved snapshot changes: s save & leave, d abandon & leave, Esc stay",
                MessageLevel::Warning,
            );
            return;
        }
        self.switch_to(index);
    }

    fn list_scroll_margin(visible_rows: usize) -> usize {
        (visible_rows / 4).clamp(1, 3)
    }

    fn sidebar_list_rows(&self, pane: Focus) -> usize {
        let Some(inner) = self.sidebar_pane_rect(pane).map(|rect| rect.inner()) else {
            return 1;
        };
        let header_rows = u16::from(matches!(pane, Focus::Regions | Focus::Queue));
        inner.height.saturating_sub(header_rows).max(1) as usize
    }

    fn ensure_current_queue_visible(&mut self) {
        if self.sidebar_pane_rect(Focus::Queue).is_none() {
            return;
        }
        let visible_rows = self.sidebar_list_rows(Focus::Queue);
        self.queue_scroll = scroll_with_margin(
            self.index,
            self.queue_scroll,
            self.views.len(),
            visible_rows,
            Self::list_scroll_margin(visible_rows),
        );
    }

    fn ensure_selected_region_visible(&mut self) {
        let Some(selected) = self.active.selected_region else {
            return;
        };
        if self.sidebar_pane_rect(Focus::Regions).is_none() {
            return;
        }
        let visible_rows = self.sidebar_list_rows(Focus::Regions);
        self.active.regions_scroll = scroll_with_margin(
            selected,
            self.active.regions_scroll,
            self.current().golden_regions.len(),
            visible_rows,
            Self::list_scroll_margin(visible_rows),
        );
        if let Some(session) = self.sessions.get_mut(self.index) {
            session.regions_scroll = self.active.regions_scroll;
        }
    }

    fn browse_queue(&mut self, delta: i32) -> Action {
        if self.views.is_empty() || delta == 0 {
            return Action::None;
        }
        let target = (self.index as i32 + delta)
            .clamp(0, self.views.len() as i32 - 1) as usize;
        if target == self.index {
            return Action::None;
        }
        self.jump_to(target);
        Action::Redraw
    }

    fn finish_pending_leave(&mut self, target: LeaveTarget) -> Action {
        match target {
            LeaveTarget::Move(SnapshotMove::Jump(index)) => {
                // The caller already resolved the dirty guard (save or discard).
                self.switch_to(index);
                Action::Redraw
            }
            LeaveTarget::Move(movement) => Action::Move(movement),
            LeaveTarget::NewGame => self.create_game_snapshot(),
            LeaveTarget::NewSelf => self.create_self_snapshot(),
        }
    }

    fn compute_hint_lines(&self) -> Vec<String> {
        let mut lines = keymap::contextual_lines(self.term_width, self.focus);
        // Reserve the tallest focus hint strip so switching focus never jumps
        // the sidebar/pane geometry under the mouse.
        let max_lines = [Focus::Editor, Focus::Image, Focus::Regions, Focus::Queue, Focus::Llm]
            .iter()
            .map(|focus| keymap::contextual_lines(self.term_width, *focus).len())
            .max()
            .unwrap_or(1);
        while lines.len() < max_lines {
            lines.push(String::new());
        }
        lines
    }

    #[cfg(test)]
    fn hint_lines(&self) -> Vec<String> {
        self.compute_hint_lines()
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

    fn sidebar_width(&self) -> Option<u16> {
        if self.term_width < 60 {
            return None;
        }
        let max_width = self.term_width.saturating_sub(40).max(20);
        let default = (self.term_width / 3)
            .clamp(24, 60)
            .max(QUEUE_TABLE_HEADER.len() as u16 + 2);
        let width = self.sidebar_width.unwrap_or(default);
        Some(width.clamp(20, max_width))
    }

    /// Compute hint strip, status, sidebar, and pane geometry once for a frame
    /// or hit-test instead of recomputing each derived value independently.
    fn frame_layout(&self) -> FrameLayout {
        let hint_lines = self.compute_hint_lines();
        let status_height = self.status_height();
        let main_bottom = self
            .term_height
            .saturating_sub(hint_lines.len() as u16 + status_height);
        let sidebar = self.sidebar_rect_for(main_bottom);
        let panes = sidebar.and_then(|rect| self.sidebar_panes_for(rect));
        FrameLayout {
            hint_lines,
            status_height,
            main_bottom,
            sidebar,
            panes,
        }
    }

    /// Always-present right-hand sidebar (dimensions can be adjusted by
    /// dragging its frame). It is still omitted only on terminals too small to
    /// keep any usable image area.
    fn sidebar_rect_for(&self, main_bottom: u16) -> Option<Rect> {
        let width = self.sidebar_width()?;
        if self.term_width.saturating_sub(width) < 40 || main_bottom <= 1 {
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

    fn sidebar_panes_for(&self, rect: Rect) -> Option<SidebarPanes> {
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

    fn sidebar_rect(&self) -> Option<Rect> {
        self.frame_layout().sidebar
    }

    fn sidebar_panes(&self) -> Option<SidebarPanes> {
        self.frame_layout().panes
    }

    fn sidebar_pane_rect(&self, pane: Focus) -> Option<Rect> {
        self.sidebar_panes()?.rect(pane)
    }

    fn notes_rect(&self) -> Option<Rect> {
        self.sidebar_pane_rect(Focus::Editor)
    }

    fn sidebar_pane_hit(&self, pos_x: u16, pos_y: u16) -> Option<(Focus, Rect)> {
        self.sidebar_panes()?.hit(pos_x, pos_y)
    }

    fn on_sidebar_frame(&self, pos_x: u16, pos_y: u16) -> bool {
        let Some(rect) = self.frame_layout().sidebar else {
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
        let inner_h = self.sidebar_list_rows(pane);
        match pane {
            Focus::Regions => {
                let lines = self.current().golden_regions.len().max(1);
                let max = lines.saturating_sub(inner_h);
                self.active.regions_scroll =
                    (self.active.regions_scroll as i32 + delta).clamp(0, max as i32) as usize;
                if let Some(session) = self.sessions.get_mut(self.index) {
                    session.regions_scroll = self.active.regions_scroll;
                }
            }
            Focus::Queue => {
                let lines = self.views.len().max(1);
                let max = lines.saturating_sub(inner_h);
                self.queue_scroll =
                    (self.queue_scroll as i32 + delta).clamp(0, max as i32) as usize;
            }
            Focus::Llm => {
                let lines = self.llm_lines(inner.width as usize).len();
                let max = lines.saturating_sub(inner_h);
                self.active.llm_scroll =
                    (self.active.llm_scroll as i32 + delta).clamp(0, max as i32) as usize;
                if let Some(session) = self.sessions.get_mut(self.index) {
                    session.llm_scroll = self.active.llm_scroll;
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
                        &mut self.active.note,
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
            Focus::Queue => {
                let inner_h = self.sidebar_list_rows(Focus::Queue) as i32;
                let delta = if page {
                    direction * inner_h.saturating_sub(1).max(1)
                } else {
                    direction
                };
                self.browse_queue(delta)
            }
            pane => {
                let inner_h = self.sidebar_list_rows(pane) as i32;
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

    fn format_save_message(&self, outcome: &NoteOutcome) -> String {
        let view = self.current();
        let note = match outcome {
            NoteOutcome::Saved { chars, .. } => format!("{chars}-char note"),
            NoteOutcome::Skipped { .. } => "no note".to_string(),
        };
        format!("saved #{}: {} -> snapshots/{}", view.number, note, view.number)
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
            Action::SaveAndLeave(target) => match self.save_current_snapshot() {
                Ok(outcome) => {
                    let message = self.format_save_message(&outcome);
                    self.last_result = Some(message.clone());
                    self.dirty = true;
                    self.leave_prompt = None;
                    let mut outcomes = vec![outcome];
                    match self.finish_pending_leave(target) {
                        Action::Move(SnapshotMove::Next) => {
                            if self.advance() {
                                self.notify(message, MessageLevel::Success);
                                (outcomes, false)
                            } else {
                                outcomes.append(&mut self.pending_outcomes);
                                (outcomes, true)
                            }
                        }
                        Action::Move(SnapshotMove::Previous) => {
                            self.retreat();
                            self.notify(message, MessageLevel::Success);
                            (outcomes, false)
                        }
                        _ => {
                            if self.message.is_none() {
                                self.notify(message, MessageLevel::Success);
                            }
                            (outcomes, false)
                        }
                    }
                }
                Err(error) => {
                    self.notify(format!("save failed: {error}"), MessageLevel::Error);
                    self.dirty = true;
                    (Vec::new(), false)
                }
            },
            Action::Move(SnapshotMove::Next) => {
                if self.advance() {
                    (Vec::new(), false)
                } else {
                    let mut outcomes = Vec::new();
                    outcomes.append(&mut self.pending_outcomes);
                    (outcomes, true)
                }
            }
            Action::Move(SnapshotMove::Previous) => {
                self.retreat();
                (Vec::new(), false)
            }
            Action::Move(SnapshotMove::Jump(index)) => {
                self.switch_to(index);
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
        let alternate = self.active.alternate_reference;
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

fn is_deferrable_text_event(event: &InputEvent) -> bool {
    matches!(event, InputEvent::Key(Key::Char(_)))
}

enum TuiEvent {
    Input(InputEvent),
    Resize,
    InputClosed,
    Hydrated {
        root: PathBuf,
        result: Result<SnapshotView, String>,
    },
}

/// Order unhydrated views by distance from `current` (next before previous on
/// ties) so the snapshots a reviewer is most likely to switch to are ready
/// first.
fn prefetch_order(current: usize, total: usize, eligible: &[bool]) -> Vec<usize> {
    let mut indices: Vec<usize> = (0..total.min(eligible.len()))
        .filter(|&index| eligible[index])
        .collect();
    indices.sort_by_key(|&index| (index.abs_diff(current), usize::from(index < current)));
    indices
}

fn spawn_prefetch(app: &ReviewApp, tx: mpsc::Sender<TuiEvent>) {
    let eligible: Vec<bool> = app
        .views
        .iter()
        .map(|view| !view.hydrated && view.hydration_error.is_none())
        .collect();
    let targets: Vec<PathBuf> = prefetch_order(app.index, app.views.len(), &eligible)
        .into_iter()
        .map(|index| app.views[index].snapshot_root.clone())
        .collect();
    if targets.is_empty() {
        return;
    }
    let workers = std::thread::available_parallelism()
        .map(|count| count.get().saturating_sub(1))
        .unwrap_or(1)
        .clamp(1, 4)
        .min(targets.len());
    let targets = std::sync::Arc::new(targets);
    let next = std::sync::Arc::new(std::sync::atomic::AtomicUsize::new(0));
    for _ in 0..workers {
        let targets = std::sync::Arc::clone(&targets);
        let next = std::sync::Arc::clone(&next);
        let tx = tx.clone();
        std::thread::spawn(move || loop {
            let index = next.fetch_add(1, Ordering::Relaxed);
            if index >= targets.len() {
                break;
            }
            let root = targets[index].clone();
            let result = load_view(&root);
            if tx.send(TuiEvent::Hydrated { root, result }).is_err() {
                break;
            }
        });
    }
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
    spawn_prefetch(app, tx.clone());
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
            let mut hydrated = Vec::new();
            for message in batch {
                match message {
                    TuiEvent::Resize => {}
                    TuiEvent::InputClosed => closed = true,
                    TuiEvent::Input(event) => input.push(event),
                    TuiEvent::Hydrated { root, result } => hydrated.push((root, result)),
                }
            }
            for (root, result) in hydrated {
                app.apply_hydrated(root, result);
            }
            let (width, height) = current_terminal_size();
            if (width, height) != (app.term_width, app.term_height) {
                app.resize(width, height);
            }
            if app.dirty {
                app.draw(out)?;
            }
            for event in coalesce_input_events(input) {
                if matches!(event, InputEvent::Unsupported) {
                    continue;
                }
                // Non-text events (navigation, mouse, chords) can depend on
                // geometry computed by draw(), so flush pending text frames
                // before dispatching them.
                if app.dirty && !is_deferrable_text_event(&event) {
                    app.draw(out)?;
                }
                let (new_outcomes, should_exit) = app.process_event(event);
                outcomes.extend(new_outcomes);
                if should_exit {
                    return Ok(outcomes);
                }
            }
            // Coalesce a burst of text input (e.g. paste) into one frame paint.
            if app.dirty {
                app.draw(out)?;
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
mod tests;

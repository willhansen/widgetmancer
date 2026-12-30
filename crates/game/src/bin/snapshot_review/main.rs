//! Review filed issue captures and solved goldens in the terminal.
//!
//! Standalone and terminal-only: it renders the current working tree beside the
//! saved reference, shows a classified diff, and edits snapshot notes/regions.
//! `Ctrl+S` is the single save/submit action (approved snapshots move to
//! `snapshots/solved/` and game snapshots commit archive approval); `Ctrl+N`/
//! `Ctrl+B` navigate while preserving in-memory drafts. See
//! `docs/SNAPSHOT_REVIEW.md`. (The repo-root `./snapshot-review` wrapper runs
//! this bin through cargo.)

mod keymap;
mod model;
mod render;
mod store;
mod ui;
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
use termion::event::{Event, Key};
use termion::input::{MouseTerminal, TermRead};
use termion::raw::IntoRawMode;
use termion::screen::{ToAlternateScreen, ToMainScreen};
use termion::{cursor, terminal_size};

use game::game::snapshot::{self, debug};
use game::review_ui::{self, blank_glyph, EditorColors, Rect, TextBuffer};
use terminal_rendering::glyph::Glyph;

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
    SaveNote,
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
        original: [i32; 4],
        pushed: bool,
    },
    Resize {
        index: usize,
        min_x: bool,
        max_x: bool,
        min_y: bool,
        max_y: bool,
        original: [i32; 4],
        pushed: bool,
    },
}

#[derive(Clone)]
struct RegionEditModal {
    index: usize,
    note: TextBuffer,
    link: TextBuffer,
    editing_link: bool,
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
    quit_prompt: bool,
    region_edit: Option<RegionEditModal>,
    queue_overlay: Option<QueueModal>,
    reviewed: Vec<bool>,
    state_path: Option<PathBuf>,
    base_dir: Option<PathBuf>,
    /// Save outcomes accumulated while resolving a quit prompt, flushed into
    /// the exit summary by the TUI loop.
    pending_outcomes: Vec<NoteOutcome>,
    /// Cached wrapped document pane lines: (view index, width, document, lines).
    document_cache: Option<(usize, usize, String, Vec<String>)>,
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
            quit_prompt: false,
            region_edit: None,
            queue_overlay: None,
            reviewed: vec![false; session_count],
            state_path,
            base_dir: base,
            pending_outcomes: Vec::new(),
            document_cache: None,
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
        view.undo_stack.clear();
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
            view.undo_stack.clear();
            refresh_view_document(view);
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
        refresh_view_document(&mut self.views[self.index]);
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
            has_persisted_note: false,
            warnings: Vec::new(),
            golden_regions: Vec::new(),
            golden_regions_baseline: Vec::new(),
            next_golden_region_number: 1,
            undo_stack: Vec::new(),
            approval: ApprovalInfo::default(),
            document: String::new(),
        };
        refresh_view_document(&mut view);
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
            has_persisted_note: false,
            warnings: Vec::new(),
            golden_regions: Vec::new(),
            golden_regions_baseline: Vec::new(),
            next_golden_region_number: 1,
            undo_stack: Vec::new(),
            approval: ApprovalInfo::default(),
            document: String::new(),
        };
        refresh_view_document(&mut view);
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
        if matches!(commit.outcome, NoteOutcome::Appended { .. }) {
            self.editor = TextBuffer::new();
            self.note_baseline.clear();
            if let Some(s) = self.sessions.get_mut(idx) {
                s.note = TextBuffer::new();
                s.note_baseline.clear();
            }
        }
        self.refresh_current_document();
        Ok(commit.outcome)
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
        refresh_view_document(self.current_mut());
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
        self.quit_prompt = false;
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

    fn frame_square_bounds(&self) -> (i32, i32) {
        let view = self.current();
        let squares_wide = view.after.len() / 2;
        let height = view.after.first().map_or(0, Vec::len);
        (
            squares_wide.saturating_sub(1) as i32,
            height.saturating_sub(1) as i32,
        )
    }

    fn update_region_drag(&mut self, sx: i32, sy: i32) {
        let Some(drag) = self.region_drag else {
            return;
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
            return;
        }
        if !pushed {
            self.push_region_undo();
        }
        if let Some(region) = self.current_mut().golden_regions.get_mut(index) {
            region.bounds = new_bounds;
        }
        if let Some(active) = &mut self.region_drag {
            match active {
                RegionDrag::Move { pushed, .. } | RegionDrag::Resize { pushed, .. } => {
                    *pushed = true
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
                        (false, false, false, false)
                    } else {
                        (
                            sx == bounds[0] && width >= 2,
                            sx == bounds[2] && width >= 2,
                            sy == bounds[1] && height >= 2,
                            sy == bounds[3] && height >= 2,
                        )
                    };
                    if min_x || max_x || min_y || max_y {
                        self.region_drag = Some(RegionDrag::Resize {
                            index,
                            min_x,
                            max_x,
                            min_y,
                            max_y,
                            original: bounds,
                            pushed: false,
                        });
                        self.notify(
                            format!("resizing {} [{},{},{},{}]", if is_good { "good overlay" } else { "bad region" }, bounds[0], bounds[1], bounds[2], bounds[3]),
                            MessageLevel::Info,
                        );
                    } else {
                        self.region_drag = Some(RegionDrag::Move {
                            index,
                            grab: (sx, sy),
                            original: bounds,
                            pushed: false,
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
        let label = if region.status == "good" {
            format!("good overlay {}/{}", next_pos + 1, count)
        } else {
            format!("bad region #{} {}/{}", region.number, next_pos + 1, count)
        };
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
        self.drag_anchor = None;
        self.drag_current = None;
        self.drag_good = false;
        self.region_drag = None;
        self.after_pane = None;
        self.message = None;
        self.message_level = MessageLevel::Info;
        self.quit_prompt = false;
        self.region_edit = None;
        self.queue_overlay = None;
        self.last.clear();
        self.dirty = true;
        if let Err(error) = self.save_state() {
            self.notify(format!("could not save queue state: {error}"), MessageLevel::Warning);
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
                let new_note = if note.is_empty() { None } else { Some(note) };
                let new_link = if link.is_empty() { None } else { Some(link) };
                let changed = self
                    .current()
                    .golden_regions
                    .get(modal.index)
                    .is_some_and(|region| {
                        region.note != new_note || region.linked_snapshot != new_link
                    });
                if changed {
                    self.push_region_undo();
                    if let Some(region) = self.current_mut().golden_regions.get_mut(modal.index) {
                        region.note = new_note;
                        region.linked_snapshot = new_link;
                        let number = region.number;
                        let status = region.status.clone();
                        self.refresh_current_document();
                        self.notify(
                            format!("region #{number} updated ({status})"),
                            MessageLevel::Success,
                        );
                    }
                } else {
                    self.notify("region metadata unchanged", MessageLevel::Info);
                }
                Action::Redraw
            }
            other => {
                let label = if modal.editing_link {
                    "Linked issue: "
                } else {
                    "Region note: "
                };
                let inner_width = ui::modal_width(self.term_width, 76).saturating_sub(2) as usize;
                let width = inner_width
                    .saturating_sub(2 + label.chars().count())
                    .max(1);
                if modal.editing_link {
                    review_ui::edit_buffer_with_width(&mut modal.link, &other, Some(width));
                } else {
                    review_ui::edit_buffer_with_width(&mut modal.note, &other, Some(width));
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

    fn wrapped_document_lines(&mut self, width: usize) -> Vec<String> {
        let width = width.max(1);
        if let Some((index, cached_width, text, lines)) = &self.document_cache {
            if *index == self.index
                && *cached_width == width
                && *text == self.current().document
            {
                return lines.clone();
            }
        }
        let document = self.current().document.clone();
        let lines = wrap_text(&document, width);
        self.document_cache = Some((self.index, width, document, lines.clone()));
        lines
    }

    fn document_max_scroll(&mut self) -> usize {
        let editor_rect = self.editor_rect();
        let Some(rect) = self.document_rect(editor_rect.y) else {
            return 0;
        };
        let inner = rect.inner();
        if inner.width == 0 || inner.height == 0 {
            return 0;
        }
        let lines = self.wrapped_document_lines(inner.width as usize);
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
                Event::Key(Key::Char('s')) => {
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
        if self.region_edit.is_none() && self.queue_overlay.is_none() {
            let is_hold = matches!(
                event,
                Event::Mouse(termion::event::MouseEvent::Hold(_, _))
            );
            let transient = matches!(self.message_level, MessageLevel::Info | MessageLevel::Success);
            if !is_hold && transient {
                self.message = None;
                self.message_level = MessageLevel::Info;
            }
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
                    let message = self.quit_prompt_message();
                    self.notify(message, MessageLevel::Warning);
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
            Event::Key(Key::Ctrl('n')) => {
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
            Event::Key(Key::Ctrl('b')) => {
                if self.index == 0 {
                    self.notify("already at first snapshot", MessageLevel::Info);
                    Action::Redraw
                } else {
                    Action::Previous
                }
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

    fn controls_text(&self) -> String {
        keymap::controls_text(self.term_width, self.focus == Focus::Image, self.current().solved)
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

        let editor_rect = self.editor_rect();
        let document_rect = self.document_rect(editor_rect.y);
        let left_width = document_rect.map_or(self.term_width, |rect| rect.x);

        let metrics = self.current().metrics(self.alternate_reference);
        let title = self.title_for(&metrics);
        self.put_line(&mut cells, 0, &title, TITLE_FG, TITLE_BG);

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
            let crop = window_crop(
                frame_width,
                frame_height,
                pane_width,
                pane_height,
                golden_focus_rect(&view.golden_regions),
            );
            let pane_width = crop.width();
            let pane_height = crop.height();
            let tints = self
                .overlay_on
                .then(|| build_overlay_tints(&crop, &view.golden_regions, self.selected_golden_region));
            let build = |source: &[Vec<Glyph>]| {
                build_overlay_pane_with_tints(
                    source,
                    &crop,
                    &view.golden_regions,
                    self.overlay_on,
                    self.selected_golden_region,
                    view.next_golden_region_number,
                    self.drag_good,
                    drag_preview,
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
            let lines = self.wrapped_document_lines(rect.inner().width as usize);
            self.draw_document(&mut cells, rect, &lines);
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
        let default_line = if !self.current().warnings.is_empty() {
            format!("warnings: {}", self.current().warnings.join("; "))
        } else if self.overlay_on {
            "legend: red bad region (known-bad allowed)  green good overlay mask  cyan drag  yellow selected"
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
                "Unsubmitted in-memory edits will be lost if discarded.".to_string(),
                "s: save all dirty snapshots & quit   d: discard all & quit   Esc: stay".to_string(),
            ];
            ui::draw_modal_box(&mut cells, self.term_width, self.term_height, "Quit with unsaved edits", &lines, 76);
        } else if let Some(modal) = self.region_edit.clone() {
            self.draw_region_edit_modal(&mut cells, &modal);
        } else if let Some(queue) = self.queue_overlay.clone() {
            self.draw_queue_modal(&mut cells, &queue);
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

    fn draw_region_edit_modal(&self, cells: &mut HashMap<(u16, u16), Glyph>, modal: &RegionEditModal) {
        let Some(region) = self.current().golden_regions.get(modal.index) else {
            return;
        };
        let header = vec![format!(
            "Region #{} [{}] bounds [{},{},{},{}] (reason: {})",
            region.number,
            region.status,
            region.bounds[0],
            region.bounds[1],
            region.bounds[2],
            region.bounds[3],
            region.reason.as_deref().unwrap_or("-")
        )];
        let fields = [
            ui::FormField {
                label: "Region note: ",
                buffer: &modal.note,
                focused: !modal.editing_link,
            },
            ui::FormField {
                label: "Linked issue: ",
                buffer: &modal.link,
                focused: modal.editing_link,
            },
        ];
        let footer = vec![
            "Tab: switch field   Ctrl+S: apply to draft (committed on approval)   Esc: cancel"
                .to_string(),
        ];
        ui::draw_form_modal_box(cells, self.term_width, self.term_height, "Edit region metadata", &header, &fields, &footer, 76);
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

    fn draw_document(
        &self,
        cells: &mut HashMap<(u16, u16), Glyph>,
        rect: Rect,
        lines: &[String],
    ) {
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
        for (i, character) in " snapshot context ".chars().enumerate() {
            let cx = rect.x + 1 + i as u16;
            if cx >= rect.x + rect.width - 1 {
                break;
            }
            cells.insert((cx, rect.y), Glyph::new(character, DOC_BORDER, DOC_BG));
        }

        let max_scroll = lines.len().saturating_sub(inner.height as usize);
        let scroll = self.document_scroll.min(max_scroll);
        for (row, line) in lines.iter().skip(scroll).take(inner.height as usize).enumerate() {
            let cy = inner.y + row as u16;
            for (col, character) in line.chars().enumerate().take(inner.width as usize) {
                cells.insert((inner.x + col as u16, cy), Glyph::new(character, DOC_FG, DOC_BG));
            }
        }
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
            focus_image: self.focus == Focus::Image,
            approved_flag: self.current_approved(),
            overlay_on: self.overlay_on,
            alternate: self.alternate_reference,
            reference_label: reference.label(),
            archive_label: &view.approval.state.short_label(),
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

enum TuiEvent {
    Input(Result<Event, std::io::Error>),
    Resize,
    InputClosed,
}

fn tui_loop(app: &mut ReviewApp, out: &mut impl Write) -> Result<Vec<NoteOutcome>, String> {
    let mut outcomes = Vec::new();
    app.draw(out)?;
    let (tx, rx) = mpsc::channel::<TuiEvent>();
    let input_tx = tx.clone();
    std::thread::spawn(move || {
        let stdin = std::io::stdin();
        for event in stdin.events() {
            if input_tx.send(TuiEvent::Input(event)).is_err() {
                return;
            }
        }
        let _ = input_tx.send(TuiEvent::InputClosed);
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
            let message = match rx.recv() {
                Ok(message) => message,
                Err(_) => break,
            };
            match message {
                TuiEvent::Resize => {
                    if let Ok((width, height)) = terminal_size() {
                        if (width, height) != (app.term_width, app.term_height) {
                            app.resize(width, height);
                            app.draw(out)?;
                        }
                    }
                    continue;
                }
                TuiEvent::InputClosed => break,
                TuiEvent::Input(Err(error)) => return Err(error.to_string()),
                TuiEvent::Input(Ok(event)) => {
                    if let Ok((width, height)) = terminal_size() {
                        if (width, height) != (app.term_width, app.term_height) {
                            app.resize(width, height);
                        }
                    }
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
                            Err(error) => {
                                app.notify(format!("save failed: {error}"), MessageLevel::Error)
                            }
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
                        Action::Cancel => {
                            outcomes.append(&mut app.pending_outcomes);
                            return Ok(outcomes);
                        }
                    }
                }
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
            warnings: Vec::new(),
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
            max_region_number: 0,
        };
        let mut app = ReviewApp::new_golden(vec![view]);
        app.term_width = 200;
        let primary = app.title();
        assert!(primary.contains("ref=approved"), "{primary}");
        assert!(primary.contains("Δ4"), "{primary}");
        app.handle_event(Event::Key(Key::Ctrl('r')));
        let alternate = app.title();
        assert!(alternate.contains("ref=candidate"), "{alternate}");
        assert!(alternate.contains("Δ4"), "{alternate}");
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
    fn controls_text_is_context_sensitive_and_responsive() {
        let dir = temp_dir("controls_text");
        let mut app = ReviewApp::new(vec![dummy_view(&dir, true)]);
        app.term_width = 260;
        app.focus = Focus::Image;
        let golden = app.controls_text();
        assert!(golden.contains("drag:bad"), "{golden}");
        assert!(golden.contains("R-drag:good mask"), "{golden}");
        assert!(golden.contains("Ctrl+S:save"), "{golden}");
        assert!(golden.contains("PgUp/Dn:doc"), "{golden}");
        app.term_width = 80;
        let narrow = app.controls_text();
        assert!(narrow.chars().count() <= 79, "controls overflow: {narrow}");
        assert!(narrow.contains("Ctrl+S:save"), "{narrow}");
        assert!(narrow.contains("Ctrl+N/B"), "{narrow}");
        let mut open = ReviewApp::new(vec![dummy_view(&dir, false)]);
        open.term_width = 260;
        open.focus = Focus::Editor;
        let editor = open.controls_text();
        assert!(editor.contains("type:note"), "{editor}");
        assert!(!editor.contains("a:approved flag"), "editor must not advertise image-only 'a': {editor}");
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

    fn cell_text(ch: char) -> String {
        format!("\x1b[48;2;0;0;0m\x1b[38;2;255;255;255m{ch}\x1b[49m\x1b[39m\n")
    }

    #[test]
    fn document_distinguishes_approved_flag_from_archive_approval_and_lists_regions() {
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
                number: 0,
                bounds: [1, 1, 1, 1],
                status: "good".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            },
        ];
        refresh_view_document(&mut view);
        let doc = &view.document;
        assert!(doc.contains("Approved flag: true"), "{doc}");
        assert!(doc.contains("Archive approval: approved by tester"), "{doc}");
        assert!(!doc.contains("Approved flag: approved by tester"), "{doc}");
        assert!(doc.contains("=== REGIONS ==="), "{doc}");
        assert!(doc.contains("#1 bad [1:1:2:2] note: gap"), "{doc}");
        assert!(doc.contains("good overlay [1:1:1:1]"), "{doc}");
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
        assert_eq!(app.editor.text(), "new note", "failed save must keep editor text");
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
        assert!(title.contains("focus:image"), "{title}");
        assert!(title.contains("flag:true"), "{title}");
        app.editor.insert_char('x');
        let dirty = app.title();
        assert!(dirty.chars().count() <= 80, "{dirty}");
        assert!(dirty.contains("DIRTY(note)"), "{dirty}");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn region_click_without_drag_does_not_push_undo_and_metadata_edits_are_undoable() {
        use termion::event::{MouseButton, MouseEvent};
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

        app.selected_golden_region = Some(0);
        app.handle_event(Event::Key(Key::Char('e')));
        for ch in "note".chars() {
            app.handle_event(Event::Key(Key::Char(ch)));
        }
        app.handle_event(Event::Key(Key::Ctrl('s')));
        assert_eq!(
            app.views[0].golden_regions[0].note.as_deref(),
            Some("note")
        );
        assert_eq!(app.views[0].undo_stack.len(), 1);
        app.handle_event(Event::Key(Key::Char('u')));
        assert_eq!(app.views[0].golden_regions[0].note, None);

        app.selected_golden_region = Some(0);
        app.handle_event(Event::Key(Key::Char('e')));
        for ch in "again".chars() {
            app.handle_event(Event::Key(Key::Char(ch)));
        }
        app.handle_event(Event::Key(Key::Ctrl('s')));
        app.handle_event(Event::Key(Key::Ctrl('d')));
        assert!(app.views[0].undo_stack.is_empty());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn single_cell_region_moves_and_drag_bounds_clamp_to_frame() {
        use termion::event::{MouseButton, MouseEvent};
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
        assert_eq!(app.views[0].golden_regions[0].bounds, [2, 2, 2, 2]);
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
            number: 0,
            bounds: [1, 1, 2, 2],
            status: "good".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
        app.focus = Focus::Image;
        app.handle_event(Event::Key(Key::Char(']')));
        let message = app.message.clone().unwrap_or_default();
        assert!(message.contains("good overlay 1/1"), "{message}");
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
    fn form_modals_wrap_notes_and_draw_a_real_cursor() {
        let dir = temp_dir("modal_form");
        let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
        app.views[0].golden_regions.push(debug::GoldenRegion {
            number: 1,
            bounds: [1, 1, 2, 2],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
        app.term_width = 80;
        app.term_height = 24;
        app.focus = Focus::Image;
        app.selected_golden_region = Some(0);
        app.handle_event(Event::Key(Key::Char('e')));
        for _ in 0..90 {
            app.handle_event(Event::Key(Key::Char('a')));
        }
        app.dirty = true;
        let mut out = Vec::new();
        app.draw(&mut out).unwrap();
        assert!(app
            .last
            .values()
            .any(|glyph| glyph.bg_color == EDITOR_COLORS.cursor_bg));
        let screen: String = (0..app.term_height)
            .map(|y| {
                (0..app.term_width)
                    .map(|x| app.last.get(&(x, y)).map(|g| g.character).unwrap_or(' '))
                    .collect::<String>()
            })
            .collect::<Vec<_>>()
            .join("\n");
        assert!(screen.contains("Tab: switch field"), "{screen}");
        assert!(screen.contains("Region note:"), "{screen}");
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

}

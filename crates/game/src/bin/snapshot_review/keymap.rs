//! Single source of truth for reviewer commands, contextual hints, the help
//! panel list, and `--help`.

use game::input_decode::InputEvent;
use termion::event::Key;

use crate::model::Focus;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum KeyContext {
    Pane(Focus),
    LeavePrompt,
    QuitPrompt,
    ApprovePrompt,
    Help,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Command {
    Cancel,
    Quit,
    SaveAndNext,
    ApproveCurrent,
    ApproveConfirm,
    PromptSave,
    PromptDiscard,
    Next,
    Previous,
    ToggleAlternate,
    NewGame,
    NewSelf,
    ClearDraft,
    Focus,
    ToggleOverlay,
    DeleteRegion,
    Undo,
    ListPrevious,
    ListNext,
    PageUp,
    PageDown,
    ScrollStart,
    ScrollEnd,
    ToggleHelp,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum KeyCode {
    Ctrl(char),
    Char(char),
    Esc,
    PageUp,
    PageDown,
    Delete,
    Backspace,
    Up,
    Down,
    Left,
    Right,
    Home,
    End,
}

impl KeyCode {
    fn matches(self, key: &Key) -> bool {
        match (self, key) {
            (KeyCode::Ctrl(expected), Key::Ctrl(actual)) => expected == *actual,
            (KeyCode::Char(expected), Key::Char(actual)) => expected == *actual,
            (KeyCode::Esc, Key::Esc) => true,
            (KeyCode::PageUp, Key::PageUp) => true,
            (KeyCode::PageDown, Key::PageDown) => true,
            (KeyCode::Delete, Key::Delete) => true,
            (KeyCode::Backspace, Key::Backspace) => true,
            (KeyCode::Up, Key::Up) => true,
            (KeyCode::Down, Key::Down) => true,
            (KeyCode::Left, Key::Left) => true,
            (KeyCode::Right, Key::Right) => true,
            (KeyCode::Home, Key::Home) => true,
            (KeyCode::End, Key::End) => true,
            _ => false,
        }
    }

    #[cfg(test)]
    fn to_key(self) -> Key {
        match self {
            KeyCode::Ctrl(ch) => Key::Ctrl(ch),
            KeyCode::Char(ch) => Key::Char(ch),
            KeyCode::Esc => Key::Esc,
            KeyCode::PageUp => Key::PageUp,
            KeyCode::PageDown => Key::PageDown,
            KeyCode::Delete => Key::Delete,
            KeyCode::Backspace => Key::Backspace,
            KeyCode::Up => Key::Up,
            KeyCode::Down => Key::Down,
            KeyCode::Left => Key::Left,
            KeyCode::Right => Key::Right,
            KeyCode::Home => Key::Home,
            KeyCode::End => Key::End,
        }
    }

    #[cfg(test)]
    fn display_token(self) -> String {
        match self {
            KeyCode::Ctrl(ch) => format!("^{ch}"),
            KeyCode::Char('\t') => "Tab".to_string(),
            KeyCode::Char(ch) => ch.to_string(),
            KeyCode::Esc => "Esc".to_string(),
            KeyCode::PageUp => "PgUp".to_string(),
            KeyCode::PageDown => "Dn".to_string(),
            KeyCode::Delete => "Delete".to_string(),
            KeyCode::Backspace => "Backspace".to_string(),
            KeyCode::Up => "↑".to_string(),
            KeyCode::Down => "↓".to_string(),
            KeyCode::Left => "←".to_string(),
            KeyCode::Right => "→".to_string(),
            KeyCode::Home => "Home".to_string(),
            KeyCode::End => "End".to_string(),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum FocusGate {
    /// Any pane focus (including the notes editor).
    Any,
    Image,
    ImageOrRegions,
    Regions,
    Queue,
    Llm,
    NotEditor,
    Help,
    LeavePrompt,
    QuitPrompt,
    ApprovePrompt,
}

impl FocusGate {
    fn allows(self, context: KeyContext) -> bool {
        match (self, context) {
            (FocusGate::Any, KeyContext::Pane(_)) => true,
            (FocusGate::Image, KeyContext::Pane(Focus::Image)) => true,
            (
                FocusGate::ImageOrRegions,
                KeyContext::Pane(Focus::Image | Focus::Regions),
            ) => true,
            (FocusGate::Regions, KeyContext::Pane(Focus::Regions)) => true,
            (FocusGate::Queue, KeyContext::Pane(Focus::Queue)) => true,
            (FocusGate::Llm, KeyContext::Pane(Focus::Llm)) => true,
            (FocusGate::NotEditor, KeyContext::Pane(focus)) => focus != Focus::Editor,
            (FocusGate::Help, KeyContext::Help) => true,
            (FocusGate::LeavePrompt, KeyContext::LeavePrompt) => true,
            (FocusGate::QuitPrompt, KeyContext::QuitPrompt) => true,
            (FocusGate::ApprovePrompt, KeyContext::ApprovePrompt) => true,
            _ => false,
        }
    }
}

#[derive(Clone, Copy)]
pub(crate) struct Binding {
    command: Command,
    key: KeyCode,
    focus: FocusGate,
}

const fn binding(command: Command, key: KeyCode, focus: FocusGate) -> Binding {
    Binding { command, key, focus }
}

const ALL_PANES: &[Focus] = &[
    Focus::Editor,
    Focus::Image,
    Focus::Regions,
    Focus::Queue,
    Focus::Llm,
];
const EDITOR: &[Focus] = &[Focus::Editor];
const IMAGE: &[Focus] = &[Focus::Image];
const IMAGE_REGIONS: &[Focus] = &[Focus::Image, Focus::Regions];
const EDITING_PANES: &[Focus] = &[Focus::Editor, Focus::Image, Focus::Regions];
const REGIONS: &[Focus] = &[Focus::Regions];
const QUEUE: &[Focus] = &[Focus::Queue];
const LLM: &[Focus] = &[Focus::Llm];
const NON_EDITOR: &[Focus] = &[
    Focus::Image,
    Focus::Regions,
    Focus::Queue,
    Focus::Llm,
];

pub(crate) struct KeyHint {
    pub key: &'static str,
    pub action: &'static str,
    hint: Option<&'static str>,
    hint_focuses: &'static [Focus],
    bindings: &'static [Binding],
    pub group: &'static str,
}

const GROUPS: &[&str] = &[
    "Global",
    "Notes editor",
    "Image & regions",
    "Regions pane",
    "Queue pane",
    "LLM pane",
    "Mouse",
    "Help panel",
    "Prompts",
];

pub(crate) const KEY_HINTS: &[KeyHint] = &[
    KeyHint { key: "type", action: "type directly; ? inserts a literal ? character", hint: Some("type:edit notes"), hint_focuses: EDITOR, bindings: &[], group: "Notes editor" },
    KeyHint { key: "drag", action: "empty area: click creates a 1x1 region, drag creates larger; region interior or label: move; edge/corner: resize", hint: Some("L-click/drag:new/move/resize"), hint_focuses: IMAGE, bindings: &[], group: "Mouse" },
    KeyHint { key: "R-drag", action: "pan the shared viewport (Esc resets pan)", hint: Some("R-drag:pan"), hint_focuses: IMAGE, bindings: &[], group: "Mouse" },
    KeyHint { key: "x/Delete/Backspace", action: "remove selected region", hint: Some("x:delete region"), hint_focuses: IMAGE_REGIONS, bindings: &[binding(Command::DeleteRegion, KeyCode::Char('x'), FocusGate::ImageOrRegions), binding(Command::DeleteRegion, KeyCode::Delete, FocusGate::ImageOrRegions), binding(Command::DeleteRegion, KeyCode::Backspace, FocusGate::ImageOrRegions)], group: "Image & regions" },
    KeyHint { key: "m", action: "toggle region overlays", hint: Some("m:overlay"), hint_focuses: IMAGE, bindings: &[binding(Command::ToggleOverlay, KeyCode::Char('m'), FocusGate::Image)], group: "Image & regions" },
    KeyHint { key: "Tab", action: "cycle focus: notes / image / regions / queue / llm", hint: Some("Tab:next pane"), hint_focuses: ALL_PANES, bindings: &[binding(Command::Focus, KeyCode::Char('\t'), FocusGate::Any)], group: "Global" },
    KeyHint { key: "^s", action: "save annotations/candidate and advance (stays on last)", hint: Some("^s:save & next"), hint_focuses: ALL_PANES, bindings: &[binding(Command::SaveAndNext, KeyCode::Ctrl('s'), FocusGate::Any)], group: "Global" },
    KeyHint { key: "^a", action: "approve current render as the official snapshot reference (asks y to confirm)", hint: Some("^a:approve render"), hint_focuses: ALL_PANES, bindings: &[binding(Command::ApproveCurrent, KeyCode::Ctrl('a'), FocusGate::Any)], group: "Global" },
    KeyHint { key: "^z", action: "undo last edit, save, or approval in this snapshot (typing coalesced to ~1s)", hint: Some("^z:undo"), hint_focuses: ALL_PANES, bindings: &[binding(Command::Undo, KeyCode::Ctrl('z'), FocusGate::Any)], group: "Global" },
    KeyHint { key: "^d", action: "revert current in-memory note and region edits", hint: Some("^d:revert"), hint_focuses: EDITING_PANES, bindings: &[binding(Command::ClearDraft, KeyCode::Ctrl('d'), FocusGate::Any)], group: "Global" },
    KeyHint { key: "j/k/↑/↓", action: "select previous/next region", hint: Some("j/k:select"), hint_focuses: REGIONS, bindings: &[binding(Command::ListPrevious, KeyCode::Char('k'), FocusGate::Regions), binding(Command::ListPrevious, KeyCode::Up, FocusGate::Regions), binding(Command::ListNext, KeyCode::Char('j'), FocusGate::Regions), binding(Command::ListNext, KeyCode::Down, FocusGate::Regions)], group: "Regions pane" },
    KeyHint { key: "PgUp/Dn", action: "scroll focused pane (pages queue, scrolls help)", hint: Some("PgUp/Dn:page/scroll"), hint_focuses: NON_EDITOR, bindings: &[binding(Command::PageUp, KeyCode::PageUp, FocusGate::Any), binding(Command::PageDown, KeyCode::PageDown, FocusGate::Any)], group: "Global" },
    KeyHint { key: "j/k/↑/↓/←/→", action: "browse previous/next snapshot", hint: Some("j/k ←/→:prev/next"), hint_focuses: QUEUE, bindings: &[binding(Command::ListPrevious, KeyCode::Char('k'), FocusGate::Queue), binding(Command::ListPrevious, KeyCode::Up, FocusGate::Queue), binding(Command::ListPrevious, KeyCode::Left, FocusGate::Queue), binding(Command::ListNext, KeyCode::Char('j'), FocusGate::Queue), binding(Command::ListNext, KeyCode::Down, FocusGate::Queue), binding(Command::ListNext, KeyCode::Right, FocusGate::Queue)], group: "Queue pane" },
    KeyHint { key: "wheel", action: "scroll focused pane, browse queue, move notes cursor, or scroll help", hint: Some("wheel:browse"), hint_focuses: QUEUE, bindings: &[], group: "Mouse" },
    KeyHint { key: "click", action: "focus image (without creating a region), focus sidebar pane, open queue row, place notes cursor, or select region", hint: Some("click:open"), hint_focuses: QUEUE, bindings: &[], group: "Mouse" },
    KeyHint { key: "j/k/↑/↓", action: "scroll analysis one line", hint: Some("j/k:scroll"), hint_focuses: LLM, bindings: &[binding(Command::ListPrevious, KeyCode::Char('k'), FocusGate::Llm), binding(Command::ListPrevious, KeyCode::Up, FocusGate::Llm), binding(Command::ListNext, KeyCode::Char('j'), FocusGate::Llm), binding(Command::ListNext, KeyCode::Down, FocusGate::Llm)], group: "LLM pane" },
    KeyHint { key: "?", action: "open/close the full keyboard and mouse help list (types ? in notes)", hint: Some("?:help"), hint_focuses: NON_EDITOR, bindings: &[binding(Command::ToggleHelp, KeyCode::Char('?'), FocusGate::NotEditor)], group: "Global" },
    KeyHint { key: "^n", action: "next snapshot (drafts stay in memory)", hint: None, hint_focuses: &[], bindings: &[binding(Command::Next, KeyCode::Ctrl('n'), FocusGate::Any)], group: "Global" },
    KeyHint { key: "^p", action: "previous snapshot", hint: None, hint_focuses: &[], bindings: &[binding(Command::Previous, KeyCode::Ctrl('p'), FocusGate::Any)], group: "Global" },
    KeyHint { key: "^r", action: "toggle alternate reference when it differs", hint: None, hint_focuses: &[], bindings: &[binding(Command::ToggleAlternate, KeyCode::Ctrl('r'), FocusGate::Any)], group: "Global" },
    KeyHint { key: "^k", action: "create in-memory game snapshot from current render", hint: None, hint_focuses: &[], bindings: &[binding(Command::NewGame, KeyCode::Ctrl('k'), FocusGate::Any)], group: "Global" },
    KeyHint { key: "^t", action: "create reviewer terminal self-snapshot", hint: None, hint_focuses: &[], bindings: &[binding(Command::NewSelf, KeyCode::Ctrl('t'), FocusGate::Any)], group: "Global" },
    KeyHint { key: "^c", action: "quit (dirty snapshots prompt save-all / discard-all)", hint: None, hint_focuses: &[], bindings: &[binding(Command::Quit, KeyCode::Ctrl('c'), FocusGate::Any)], group: "Global" },
    KeyHint { key: "Esc", action: "cancel drag/pan or reset pan", hint: None, hint_focuses: &[], bindings: &[binding(Command::Cancel, KeyCode::Esc, FocusGate::Any)], group: "Global" },
    KeyHint { key: "Enter", action: "insert a newline (notes editor)", hint: None, hint_focuses: &[], bindings: &[], group: "Notes editor" },
    KeyHint { key: "Backspace/Delete", action: "delete character before/after the cursor (notes editor)", hint: None, hint_focuses: &[], bindings: &[], group: "Notes editor" },
    KeyHint { key: "↑/↓/←/→", action: "move cursor; Up/Down follow wrapped rows (notes editor)", hint: None, hint_focuses: &[], bindings: &[], group: "Notes editor" },
    KeyHint { key: "Home/End", action: "start/end of wrapped visual line (notes editor)", hint: None, hint_focuses: &[], bindings: &[], group: "Notes editor" },
    KeyHint { key: "^←/→", action: "move cursor by word (notes editor)", hint: None, hint_focuses: &[], bindings: &[], group: "Notes editor" },
    KeyHint { key: "^Backspace/Delete", action: "delete previous/next word (notes editor)", hint: None, hint_focuses: &[], bindings: &[], group: "Notes editor" },
    KeyHint { key: "^Home/End", action: "jump to buffer start/end (notes editor)", hint: None, hint_focuses: &[], bindings: &[], group: "Notes editor" },
    KeyHint { key: "middle-click", action: "remove region under pointer", hint: None, hint_focuses: &[], bindings: &[], group: "Mouse" },
    KeyHint { key: "frame-drag", action: "drag the sidebar frame to resize its width (image keeps at least 40 columns)", hint: None, hint_focuses: &[], bindings: &[], group: "Mouse" },
    KeyHint { key: "Esc/^c/?", action: "close the help panel", hint: None, hint_focuses: &[], bindings: &[binding(Command::Cancel, KeyCode::Esc, FocusGate::Help), binding(Command::Cancel, KeyCode::Ctrl('c'), FocusGate::Help), binding(Command::ToggleHelp, KeyCode::Char('?'), FocusGate::Help)], group: "Help panel" },
    KeyHint { key: "j/k/↑/↓", action: "scroll help one line", hint: None, hint_focuses: &[], bindings: &[binding(Command::ListPrevious, KeyCode::Char('k'), FocusGate::Help), binding(Command::ListPrevious, KeyCode::Up, FocusGate::Help), binding(Command::ListNext, KeyCode::Char('j'), FocusGate::Help), binding(Command::ListNext, KeyCode::Down, FocusGate::Help)], group: "Help panel" },
    KeyHint { key: "PgUp/Dn", action: "scroll help by page", hint: None, hint_focuses: &[], bindings: &[binding(Command::PageUp, KeyCode::PageUp, FocusGate::Help), binding(Command::PageDown, KeyCode::PageDown, FocusGate::Help)], group: "Help panel" },
    KeyHint { key: "Home/End", action: "jump to start/end of help", hint: None, hint_focuses: &[], bindings: &[binding(Command::ScrollStart, KeyCode::Home, FocusGate::Help), binding(Command::ScrollEnd, KeyCode::End, FocusGate::Help)], group: "Help panel" },
    KeyHint { key: "s", action: "dirty prompt: save & leave / save all & quit", hint: None, hint_focuses: &[], bindings: &[binding(Command::PromptSave, KeyCode::Char('s'), FocusGate::LeavePrompt), binding(Command::PromptSave, KeyCode::Char('s'), FocusGate::QuitPrompt)], group: "Prompts" },
    KeyHint { key: "d", action: "dirty prompt: abandon & leave / discard all & quit", hint: None, hint_focuses: &[], bindings: &[binding(Command::PromptDiscard, KeyCode::Char('d'), FocusGate::LeavePrompt), binding(Command::PromptDiscard, KeyCode::Char('d'), FocusGate::QuitPrompt)], group: "Prompts" },
    KeyHint { key: "y", action: "approve prompt: confirm approving the current render", hint: None, hint_focuses: &[], bindings: &[binding(Command::ApproveConfirm, KeyCode::Char('y'), FocusGate::ApprovePrompt)], group: "Prompts" },
    KeyHint { key: "n", action: "approve prompt: cancel", hint: None, hint_focuses: &[], bindings: &[binding(Command::Cancel, KeyCode::Char('n'), FocusGate::ApprovePrompt)], group: "Prompts" },
    KeyHint { key: "Esc/^c", action: "dirty or approve prompt: cancel", hint: None, hint_focuses: &[], bindings: &[binding(Command::Cancel, KeyCode::Esc, FocusGate::LeavePrompt), binding(Command::Cancel, KeyCode::Esc, FocusGate::QuitPrompt), binding(Command::Cancel, KeyCode::Esc, FocusGate::ApprovePrompt), binding(Command::Cancel, KeyCode::Ctrl('c'), FocusGate::LeavePrompt), binding(Command::Cancel, KeyCode::Ctrl('c'), FocusGate::QuitPrompt), binding(Command::Cancel, KeyCode::Ctrl('c'), FocusGate::ApprovePrompt)], group: "Prompts" },
];

#[cfg(test)]
pub(crate) fn all_commands() -> Vec<Command> {
    let mut commands = Vec::new();
    for hint in KEY_HINTS {
        for binding in hint.bindings {
            if !commands.contains(&binding.command) {
                commands.push(binding.command);
            }
        }
    }
    commands
}

#[cfg(test)]
pub(crate) fn key_for_command(command: Command) -> Option<Key> {
    KEY_HINTS
        .iter()
        .flat_map(|hint| hint.bindings)
        .find(|binding| binding.command == command)
        .map(|binding| binding.key.to_key())
}

pub(crate) fn command_for_event(event: &InputEvent, context: KeyContext) -> Option<Command> {
    let InputEvent::Key(key) = event else {
        return None;
    };
    KEY_HINTS.iter().flat_map(|hint| hint.bindings).find_map(|binding| {
        (binding.focus.allows(context) && binding.key.matches(key)).then_some(binding.command)
    })
}

fn wrap_tokens(width: usize, heading: String, tokens: &[String]) -> Vec<String> {
    let available = width.max(10);
    let mut lines = Vec::new();
    let mut line = heading;
    let mut heading_only = true;
    for token in tokens {
        let sep = if heading_only { "  " } else { "   " };
        if line.chars().count() + sep.chars().count() + token.chars().count() > available
            && !heading_only
        {
            lines.push(line);
            line = token.clone();
        } else {
            line.push_str(sep);
            line.push_str(token);
        }
        heading_only = false;
    }
    lines.push(line);
    lines
}

/// Compact, focus-aware hint strip derived from the keymap table.
pub(crate) fn contextual_lines(term_width: u16, focus: Focus) -> Vec<String> {
    let available = term_width.saturating_sub(1).max(10) as usize;
    let heading = match focus {
        Focus::Editor => "NOTES FOCUS",
        Focus::Image => "IMAGE FOCUS",
        Focus::Regions => "REGIONS FOCUS",
        Focus::Queue => "QUEUE FOCUS",
        Focus::Llm => "LLM FOCUS (read-only)",
    };
    let tokens: Vec<String> = KEY_HINTS
        .iter()
        .filter(|hint| hint.hint.is_some() && hint.hint_focuses.contains(&focus))
        .filter_map(|hint| hint.hint.map(str::to_string))
        .collect();
    wrap_tokens(available, heading.to_string(), &tokens)
}

fn key_column_width(minimum: usize) -> usize {
    KEY_HINTS
        .iter()
        .map(|hint| hint.key.chars().count())
        .max()
        .unwrap_or(minimum)
        .max(minimum)
}

/// Complete help-panel list (grouped key/action lines, plain text).
pub(crate) fn help_lines() -> Vec<String> {
    let mut lines = Vec::new();
    let key_width = key_column_width(12);
    for group in GROUPS {
        let hints: Vec<&KeyHint> = KEY_HINTS.iter().filter(|hint| hint.group == *group).collect();
        if hints.is_empty() {
            continue;
        }
        if !lines.is_empty() {
            lines.push(String::new());
        }
        lines.push(format!("== {group} =="));
        for hint in hints {
            lines.push(format!("  {:<key_width$} {}", hint.key, hint.action));
        }
    }
    lines
}

pub(crate) fn usage_text() -> String {
    let mut out = String::from(
        "Usage: snapshot_review [<NNNN|path>...] [--all] [--fresh] [--filter FILTER] [--snapshots-dir DIR]\n\
         \x20     snapshot_review goldens [--fresh] [--filter FILTER] [--snapshots-dir DIR]\n\
         \x20     snapshot_review ui-states list|show|verify|bless ...\n\
         \x20     snapshot_review --help\n\n\
         Shows the saved capture/approved reference beside the current render\n\
         (cropped to show as much as the window allows), a classified diff when\n\
         needed, a numbered region overlay, and a resizable sidebar with the\n\
         editable human notes, regions, queue, and LLM notes. Numeric targets may\n\
         omit leading zeros and resolve snapshot numbers. With no target (or\n\
         --all) every snapshot is reviewed in turn; `goldens` is an alias for the\n\
         full snapshot queue. `--fresh` ignores saved\n\
         queue position. `--filter` limits the loaded queue to\n\
         all, review-needed, dirty, or approved (dirty is empty at startup).\n\n\
         Notation: ^x = Ctrl+x (caret shorthand).\n\n",
    );
    let key_width = key_column_width(14);
    for group in GROUPS {
        let hints: Vec<&KeyHint> = KEY_HINTS.iter().filter(|hint| hint.group == *group).collect();
        if hints.is_empty() {
            continue;
        }
        out.push_str(&format!("== {group} ==\n"));
        for hint in hints {
            out.push_str(&format!("  {:<key_width$} {}\n", hint.key, hint.action));
        }
        out.push('\n');
    }
    out.push_str("Run via: ./snapshot-review <args> (release by default; SNAPSHOT_REVIEW_DEBUG=1 for the dev build)");
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn command_for(event: InputEvent, focus: Focus) -> Option<Command> {
        command_for_event(&event, KeyContext::Pane(focus))
    }

    fn events_for_hint(hint: &KeyHint) -> Vec<(InputEvent, Command, FocusGate)> {
        hint.bindings
            .iter()
            .map(|binding| {
                (
                    InputEvent::Key(binding.key.to_key()),
                    binding.command,
                    binding.focus,
                )
            })
            .collect()
    }

    #[test]
    fn every_advertised_keyboard_command_dispatches_to_its_declared_command() {
        for hint in KEY_HINTS {
            if hint.bindings.is_empty() {
                continue;
            }
            for (event, expected, gate) in events_for_hint(hint) {
                let matching: Vec<KeyContext> = match gate {
                    FocusGate::Any => ALL_PANES.iter().map(|focus| KeyContext::Pane(*focus)).collect(),
                    FocusGate::Image => vec![KeyContext::Pane(Focus::Image)],
                    FocusGate::ImageOrRegions => {
                        vec![KeyContext::Pane(Focus::Image), KeyContext::Pane(Focus::Regions)]
                    }
                    FocusGate::Regions => vec![KeyContext::Pane(Focus::Regions)],
                    FocusGate::Queue => vec![KeyContext::Pane(Focus::Queue)],
                    FocusGate::Llm => vec![KeyContext::Pane(Focus::Llm)],
                    FocusGate::NotEditor => vec![
                        KeyContext::Pane(Focus::Image),
                        KeyContext::Pane(Focus::Regions),
                        KeyContext::Pane(Focus::Queue),
                        KeyContext::Pane(Focus::Llm),
                    ],
                    FocusGate::Help => vec![KeyContext::Help],
                    FocusGate::LeavePrompt => vec![KeyContext::LeavePrompt],
                    FocusGate::QuitPrompt => vec![KeyContext::QuitPrompt],
                    FocusGate::ApprovePrompt => vec![KeyContext::ApprovePrompt],
                };
                for context in matching {
                    assert_eq!(
                        command_for_event(&event, context),
                        Some(expected),
                        "key {} in context {context:?}",
                        hint.key
                    );
                }
            }
        }
    }

    #[test]
    fn image_letter_commands_are_focus_gated() {
        for ch in ['m'] {
            let event = InputEvent::Key(Key::Char(ch));
            assert!(command_for(event.clone(), Focus::Editor).is_none());
            assert!(command_for(event.clone(), Focus::Image).is_some());
            assert!(command_for(event, Focus::Regions).is_none());
        }
        let delete = InputEvent::Key(Key::Char('x'));
        assert!(command_for(delete.clone(), Focus::Editor).is_none());
        assert_eq!(
            command_for(delete.clone(), Focus::Image),
            Some(Command::DeleteRegion)
        );
        assert_eq!(
            command_for(delete.clone(), Focus::Regions),
            Some(Command::DeleteRegion)
        );
        assert!(command_for(delete, Focus::Queue).is_none());
    }

    #[test]
    fn question_mark_edits_notes_but_opens_help_elsewhere() {
        let question = InputEvent::Key(Key::Char('?'));
        assert_eq!(command_for(question.clone(), Focus::Editor), None);
        for focus in [Focus::Image, Focus::Regions, Focus::Queue, Focus::Llm] {
            assert_eq!(
                command_for(question.clone(), focus),
                Some(Command::ToggleHelp),
                "{focus:?}"
            );
        }
        assert_eq!(
            command_for_event(&question, KeyContext::Help),
            Some(Command::ToggleHelp)
        );
    }

    #[test]
    fn previous_is_ctrl_p_and_ctrl_b_is_unbound_for_tmux() {
        let ctrl_p = InputEvent::Key(Key::Ctrl('p'));
        let ctrl_b = InputEvent::Key(Key::Ctrl('b'));
        let ctrl_c = InputEvent::Key(Key::Ctrl('c'));
        assert_eq!(command_for(ctrl_p, Focus::Image), Some(Command::Previous));
        assert_eq!(command_for(ctrl_b, Focus::Image), None);
        assert_eq!(command_for(ctrl_c.clone(), Focus::Image), Some(Command::Quit));
        for context in [
            KeyContext::Help,
            KeyContext::LeavePrompt,
            KeyContext::QuitPrompt,
            KeyContext::ApprovePrompt,
        ] {
            assert_eq!(
                command_for_event(&ctrl_c, context),
                Some(Command::Cancel),
                "{context:?}"
            );
        }
    }

    #[test]
    fn prompt_contexts_only_accept_their_own_keys() {
        let s = InputEvent::Key(Key::Char('s'));
        let d = InputEvent::Key(Key::Char('d'));
        let y = InputEvent::Key(Key::Char('y'));
        let n = InputEvent::Key(Key::Char('n'));
        assert_eq!(command_for_event(&s, KeyContext::LeavePrompt), Some(Command::PromptSave));
        assert_eq!(command_for_event(&s, KeyContext::QuitPrompt), Some(Command::PromptSave));
        assert_eq!(command_for_event(&s, KeyContext::ApprovePrompt), None);
        assert_eq!(command_for_event(&d, KeyContext::QuitPrompt), Some(Command::PromptDiscard));
        assert_eq!(command_for_event(&y, KeyContext::ApprovePrompt), Some(Command::ApproveConfirm));
        assert_eq!(command_for_event(&n, KeyContext::ApprovePrompt), Some(Command::Cancel));
        assert!(command_for(y, Focus::Image).is_none());
        assert!(command_for(n, Focus::Image).is_none());
    }

    #[test]
    fn help_list_contains_every_control_and_hints_are_focus_aware() {
        let help = help_lines().join("\n");
        for hint in KEY_HINTS {
            assert!(help.contains(hint.key), "help omitted key {}:\n{help}", hint.key);
            assert!(help.contains(hint.action), "help omitted action for {}:\n{help}", hint.key);
            for binding in hint.bindings {
                let token = binding.key.display_token();
                assert!(
                    hint.key.split('/').any(|part| part == token),
                    "key label {:?} omits binding token {token:?}",
                    hint.key
                );
            }
        }
        for expected in [
            "== Global ==",
            "== Notes editor ==",
            "== Regions pane ==",
            "== Queue pane ==",
            "== LLM pane ==",
            "== Mouse ==",
            "== Help panel ==",
            "== Prompts ==",
            "Backspace",
            "wheel",
            "click",
            "j/k",
            "PgUp/Dn",
        ] {
            assert!(help.contains(expected), "help missing {expected}:\n{help}");
        }
        assert!(!help.contains("selected kind"));
        assert!(!help.contains("Shift"));
        assert!(!help.contains("F1"));
        for width in [80u16, 120, 200] {
            for focus in [
                Focus::Editor,
                Focus::Image,
                Focus::Regions,
                Focus::Queue,
                Focus::Llm,
            ] {
                let lines = contextual_lines(width, focus);
                assert!(lines.iter().all(|line| line.chars().count() <= width as usize));
            }
            assert!(contextual_lines(width, Focus::Image).join("\n").contains("IMAGE FOCUS"));
            let image = contextual_lines(width, Focus::Image).join("\n");
            assert!(image.contains("L-click/drag"));
            assert!(image.contains("R-drag"));
            let notes = contextual_lines(width, Focus::Editor).join("\n");
            assert!(notes.contains("NOTES FOCUS"));
            assert!(notes.contains("type:edit notes"));
            let regions = contextual_lines(width, Focus::Regions).join("\n");
            assert!(regions.contains("j/k:select"));
            let queue = contextual_lines(width, Focus::Queue).join("\n");
            assert!(queue.contains("j/k ←/→:prev/next"));
            let llm = contextual_lines(width, Focus::Llm).join("\n");
            assert!(llm.contains("LLM FOCUS (read-only)"));
            assert!(llm.contains("j/k:scroll"));
        }
    }

    #[test]
    fn controls_use_caret_shorthand() {
        let image = contextual_lines(120, Focus::Image).join("\n");
        assert!(image.contains("^s:save & next"));
        assert!(!image.contains("Ctrl+"));
        let help = usage_text();
        assert!(help.contains("Notation: ^x = Ctrl+x (caret shorthand)."));
        assert!(!help.contains("Shift"));
        assert!(help.contains("  ^s "));
        assert!(!help.contains("  Ctrl+"));
    }

    #[test]
    fn every_command_is_advertised_in_the_keymap_table() {
        for command in all_commands() {
            assert!(
                KEY_HINTS.iter().any(|hint| {
                    hint.bindings.iter().any(|binding| binding.command == command)
                })
            );
            assert!(key_for_command(command).is_some());
        }
    }
}

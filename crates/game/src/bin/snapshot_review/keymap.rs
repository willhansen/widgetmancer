//! Single source of truth for reviewer commands, contextual hints, the help
//! panel list, and `--help`.

use game::input_decode::InputEvent;
use termion::event::Key;

use crate::model::Focus;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Command {
    Quit,
    SaveAndNext,
    ApproveCurrent,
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
    PageUp,
    PageDown,
    ToggleHelp,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum KeyCode {
    Ctrl(char),
    Char(char),
    PageUp,
    PageDown,
    Delete,
    Backspace,
}

impl KeyCode {
    fn matches(self, key: &Key) -> bool {
        match (self, key) {
            (KeyCode::Ctrl(expected), Key::Ctrl(actual)) => expected == *actual,
            (KeyCode::Char(expected), Key::Char(actual)) => expected == *actual,
            (KeyCode::PageUp, Key::PageUp) => true,
            (KeyCode::PageDown, Key::PageDown) => true,
            (KeyCode::Delete, Key::Delete) => true,
            (KeyCode::Backspace, Key::Backspace) => true,
            _ => false,
        }
    }

    #[cfg(test)]
    fn to_key(self) -> Key {
        match self {
            KeyCode::Ctrl(ch) => Key::Ctrl(ch),
            KeyCode::Char(ch) => Key::Char(ch),
            KeyCode::PageUp => Key::PageUp,
            KeyCode::PageDown => Key::PageDown,
            KeyCode::Delete => Key::Delete,
            KeyCode::Backspace => Key::Backspace,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum FocusGate {
    Any,
    Image,
    NotEditor,
}

impl FocusGate {
    fn allows(self, focus: Focus) -> bool {
        match self {
            FocusGate::Any => true,
            FocusGate::Image => focus == Focus::Image,
            FocusGate::NotEditor => focus != Focus::Editor,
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

pub(crate) struct KeyHint {
    pub key: &'static str,
    pub action: &'static str,
    bindings: &'static [Binding],
    pub group: &'static str,
}

const GROUPS: &[&str] = &[
    "Navigate & help",
    "Panels & notes",
    "Image & regions",
    "Mouse",
    "Extra / advanced",
];

pub(crate) const KEY_HINTS: &[KeyHint] = &[
    KeyHint { key: "Tab", action: "cycle focus: notes / image / regions / queue / llm", bindings: &[binding(Command::Focus, KeyCode::Char('\t'), FocusGate::Any)], group: "Navigate & help" },
    KeyHint { key: "^s", action: "save annotations/candidate and advance (stays on last)", bindings: &[binding(Command::SaveAndNext, KeyCode::Ctrl('s'), FocusGate::Any)], group: "Navigate & help" },
    KeyHint { key: "^a", action: "approve current render as the official snapshot reference", bindings: &[binding(Command::ApproveCurrent, KeyCode::Ctrl('a'), FocusGate::Any)], group: "Navigate & help" },
    KeyHint { key: "^n", action: "next snapshot (drafts stay in memory)", bindings: &[binding(Command::Next, KeyCode::Ctrl('n'), FocusGate::Any)], group: "Navigate & help" },
    KeyHint { key: "^p", action: "previous snapshot", bindings: &[binding(Command::Previous, KeyCode::Ctrl('p'), FocusGate::Any)], group: "Navigate & help" },
    KeyHint { key: "^c", action: "quit (dirty snapshots prompt save-all / discard-all)", bindings: &[binding(Command::Quit, KeyCode::Ctrl('c'), FocusGate::Any)], group: "Navigate & help" },
    KeyHint { key: "Esc", action: "cancel drag/close help, reset pan", bindings: &[], group: "Navigate & help" },
    KeyHint { key: "?", action: "open/close the full keyboard and mouse help list (outside notes editing)", bindings: &[binding(Command::ToggleHelp, KeyCode::Char('?'), FocusGate::NotEditor)], group: "Navigate & help" },
    KeyHint { key: "PgUp/Dn", action: "scroll the focused pane (or open modal/help list)", bindings: &[binding(Command::PageUp, KeyCode::PageUp, FocusGate::Any), binding(Command::PageDown, KeyCode::PageDown, FocusGate::Any)], group: "Panels & notes" },
    KeyHint { key: "^d", action: "revert current in-memory note and region edits", bindings: &[binding(Command::ClearDraft, KeyCode::Ctrl('d'), FocusGate::Any)], group: "Panels & notes" },
    KeyHint { key: "type", action: "edit the human-written description directly (notes focus only)", bindings: &[], group: "Panels & notes" },
    KeyHint { key: "x/Delete", action: "remove selected region", bindings: &[binding(Command::DeleteRegion, KeyCode::Char('x'), FocusGate::Image), binding(Command::DeleteRegion, KeyCode::Delete, FocusGate::Image), binding(Command::DeleteRegion, KeyCode::Backspace, FocusGate::Image)], group: "Image & regions" },
    KeyHint { key: "^z", action: "undo last edit, save, or approval in this snapshot (typing coalesced to ~1s)", bindings: &[binding(Command::Undo, KeyCode::Ctrl('z'), FocusGate::Any)], group: "Panels & notes" },
    KeyHint { key: "m", action: "toggle region overlays", bindings: &[binding(Command::ToggleOverlay, KeyCode::Char('m'), FocusGate::Image)], group: "Image & regions" },
    KeyHint { key: "drag", action: "empty area: create region; region interior or label: move; edge/corner: resize", bindings: &[], group: "Mouse" },
    KeyHint { key: "R-drag", action: "pan the shared viewport (Esc resets pan)", bindings: &[], group: "Mouse" },
    KeyHint { key: "middle-click", action: "remove region under pointer", bindings: &[], group: "Mouse" },
    KeyHint { key: "frame-drag", action: "drag the sidebar frame to resize its width (image keeps at least 40 columns)", bindings: &[], group: "Mouse" },
    KeyHint { key: "^r", action: "toggle alternate reference when it differs", bindings: &[binding(Command::ToggleAlternate, KeyCode::Ctrl('r'), FocusGate::Any)], group: "Extra / advanced" },
    KeyHint { key: "^k", action: "create in-memory game snapshot from current render", bindings: &[binding(Command::NewGame, KeyCode::Ctrl('k'), FocusGate::Any)], group: "Extra / advanced" },
    KeyHint { key: "^t", action: "create reviewer terminal self-snapshot", bindings: &[binding(Command::NewSelf, KeyCode::Ctrl('t'), FocusGate::Any)], group: "Extra / advanced" },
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

pub(crate) fn command_for_event(event: &InputEvent, focus: Focus) -> Option<Command> {
    let InputEvent::Key(key) = event else {
        return None;
    };
    KEY_HINTS.iter().flat_map(|hint| hint.bindings).find_map(|binding| {
        (binding.focus.allows(focus) && binding.key.matches(key)).then_some(binding.command)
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

/// Compact, focus-aware hint strip. Detailed commands live in `?`/help_lines.
pub(crate) fn contextual_lines(term_width: u16, focus: Focus) -> Vec<String> {
    let available = term_width.saturating_sub(1).max(10) as usize;
    let (heading, tokens): (String, Vec<&str>) = match focus {
        Focus::Editor => (
            "NOTES FOCUS".to_string(),
            vec![
                "type:edit notes",
                "Tab:next pane",
                "^s:save & next",
                "^a:approve render",
                "^z:undo",
                "^d:revert",
            ],
        ),
        Focus::Image => (
            "IMAGE FOCUS".to_string(),
            vec![
                "L-drag:new/move/resize",
                "R-drag:pan",
                "x:delete region",
                "^z:undo",
                "m:overlay",
                "Tab:next pane",
                "^s:save & next",
                "?:help",
            ],
        ),
        Focus::Regions => (
            "REGIONS FOCUS".to_string(),
            vec![
                "j/k:select",
                "x:delete",
                "^z:undo",
                "PgUp/Dn:scroll",
                "Tab:next pane",
                "^s:save & next",
                "?:help",
            ],
        ),
        Focus::Queue => (
            "QUEUE FOCUS".to_string(),
            vec![
                "j/k ←/→:prev/next",
                "wheel:browse",
                "click:open",
                "PgUp/Dn:page",
                "Tab:next pane",
                "^s:save & next",
                "?:help",
            ],
        ),
        Focus::Llm => (
            "LLM FOCUS (read-only)".to_string(),
            vec![
                "j/k:scroll",
                "PgUp/Dn:scroll",
                "Tab:next pane",
                "?:help",
            ],
        ),
    };
    let tokens: Vec<String> = tokens.into_iter().map(str::to_string).collect();
    wrap_tokens(available, heading, &tokens)
}

/// Complete help-panel list (grouped key/action lines, plain text).
pub(crate) fn help_lines() -> Vec<String> {
    let mut lines = Vec::new();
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
            lines.push(format!("  {:<12} {}", hint.key, hint.action));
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
         Notation: ^x = Ctrl+x; letter case respects Shift (^X = Ctrl+Shift+x).\n\n",
    );
    for group in GROUPS {
        let hints: Vec<&KeyHint> = KEY_HINTS.iter().filter(|hint| hint.group == *group).collect();
        if hints.is_empty() {
            continue;
        }
        out.push_str(&format!("== {group} ==\n"));
        for hint in hints {
            out.push_str(&format!("  {:<14} {}\n", hint.key, hint.action));
        }
        out.push('\n');
    }
    out.push_str("Run via: ./snapshot-review <args> (release by default; SNAPSHOT_REVIEW_DEBUG=1 for the dev build)");
    out
}

#[cfg(test)]
mod tests {
    use super::*;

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
                match gate {
                    FocusGate::Any => {
                        assert_eq!(command_for_event(&event, Focus::Image), Some(expected));
                        assert_eq!(command_for_event(&event, Focus::Editor), Some(expected));
                    }
                    FocusGate::Image => {
                        assert_eq!(command_for_event(&event, Focus::Editor), None);
                        assert_eq!(command_for_event(&event, Focus::Image), Some(expected));
                    }
                    FocusGate::NotEditor => {
                        assert_eq!(command_for_event(&event, Focus::Editor), None);
                        assert_eq!(command_for_event(&event, Focus::Image), Some(expected));
                    }
                }
            }
        }
    }

    #[test]
    fn image_only_letter_commands_do_not_fire_in_editor_focus() {
        for ch in ['m', 'x'] {
            let event = InputEvent::Key(Key::Char(ch));
            assert!(command_for_event(&event, Focus::Editor).is_none());
            assert!(command_for_event(&event, Focus::Image).is_some());
        }
        assert!(command_for_event(&InputEvent::Key(Key::Esc), Focus::Image).is_none());
        assert!(command_for_event(&InputEvent::Key(Key::Char('u')), Focus::Image).is_none());
    }

    #[test]
    fn question_mark_edits_notes_but_opens_help_elsewhere() {
        let question = InputEvent::Key(Key::Char('?'));
        assert_eq!(command_for_event(&question, Focus::Editor), None);
        for focus in [Focus::Image, Focus::Regions, Focus::Queue, Focus::Llm] {
            assert_eq!(
                command_for_event(&question, focus),
                Some(Command::ToggleHelp),
                "{focus:?}"
            );
        }
    }

    #[test]
    fn previous_is_ctrl_p_and_ctrl_b_is_unbound_for_tmux() {
        let ctrl_p = InputEvent::Key(Key::Ctrl('p'));
        let ctrl_b = InputEvent::Key(Key::Ctrl('b'));
        let ctrl_c = InputEvent::Key(Key::Ctrl('c'));
        assert_eq!(command_for_event(&ctrl_p, Focus::Image), Some(Command::Previous));
        assert_eq!(command_for_event(&ctrl_b, Focus::Image), None);
        assert_eq!(command_for_event(&ctrl_c, Focus::Image), Some(Command::Quit));
    }

    #[test]
    fn help_list_contains_every_control_and_hints_are_focus_aware() {
        let help = help_lines().join("\n");
        for hint in KEY_HINTS {
            assert!(help.contains(hint.key), "help omitted key {}:\n{help}", hint.key);
            assert!(help.contains(hint.action), "help omitted action for {}:\n{help}", hint.key);
        }
        assert!(!help.contains("selected kind"), "single region kind, not a selection:\n{help}");
        assert!(help.contains("?"));
        assert!(!help.contains("^v"));
        assert!(!help.contains("F1"));
        for width in [80u16, 120, 200] {
            let image = contextual_lines(width, Focus::Image).join("\n");
            assert!(image.contains("IMAGE FOCUS"));
            assert!(image.contains("^s:save & next"));
            assert!(image.contains("?:help"));
            let lines = contextual_lines(width, Focus::Image);
            assert!(lines.iter().all(|line| line.chars().count() <= width as usize));
            let notes = contextual_lines(width, Focus::Editor).join("\n");
            assert!(notes.contains("NOTES FOCUS"));
            assert!(notes.contains("type:edit notes"));
            assert!(!notes.contains("^v"));
        }
        assert!(contextual_lines(120, Focus::Regions).join("\n").contains("REGIONS FOCUS"));
        assert!(contextual_lines(120, Focus::Queue).join("\n").contains("QUEUE FOCUS"));
        assert!(contextual_lines(120, Focus::Llm).join("\n").contains("LLM FOCUS"));
    }

    #[test]
    fn controls_use_caret_shorthand_with_case_for_shift() {
        let image = contextual_lines(120, Focus::Image).join("\n");
        assert!(image.contains("^s:save & next"));
        assert!(image.contains("^n:next") || image.contains("Tab:next pane"));
        assert!(!image.contains("Ctrl+"));
        let help = usage_text();
        assert!(help.contains("Notation: ^x = Ctrl+x; letter case respects Shift (^X = Ctrl+Shift+x)."));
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

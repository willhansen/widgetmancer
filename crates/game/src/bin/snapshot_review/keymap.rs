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
    ToggleCreateKind,
    DeleteRegion,
    Undo,
    PageUp,
    PageDown,
    ToggleHelp,
}

#[cfg_attr(not(test), allow(dead_code))]
pub(crate) const ALL_COMMANDS: &[Command] = &[
    Command::Quit,
    Command::SaveAndNext,
    Command::ApproveCurrent,
    Command::Next,
    Command::Previous,
    Command::ToggleAlternate,
    Command::NewGame,
    Command::NewSelf,
    Command::ClearDraft,
    Command::Focus,
    Command::ToggleOverlay,
    Command::ToggleCreateKind,
    Command::Undo,
    Command::PageUp,
    Command::PageDown,
    Command::ToggleHelp,
];

pub(crate) struct KeyHint {
    pub key: &'static str,
    pub action: &'static str,
    #[cfg_attr(not(test), allow(dead_code))]
    pub commands: &'static [Command],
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
    KeyHint { key: "Tab", action: "cycle focus: notes / image / regions / queue / llm", commands: &[Command::Focus], group: "Navigate & help" },
    KeyHint { key: "^s", action: "save annotations/candidate and advance (stays on last)", commands: &[Command::SaveAndNext], group: "Navigate & help" },
    KeyHint { key: "^a", action: "approve current render as the official snapshot reference", commands: &[Command::ApproveCurrent], group: "Navigate & help" },
    KeyHint { key: "^n", action: "next snapshot (drafts stay in memory)", commands: &[Command::Next], group: "Navigate & help" },
    KeyHint { key: "^p", action: "previous snapshot", commands: &[Command::Previous], group: "Navigate & help" },
    KeyHint { key: "^c", action: "quit (dirty snapshots prompt save-all / discard-all)", commands: &[Command::Quit], group: "Navigate & help" },
    KeyHint { key: "Esc", action: "cancel drag/close help, reset pan", commands: &[], group: "Navigate & help" },
    KeyHint { key: "?", action: "open/close the full keyboard and mouse help list", commands: &[Command::ToggleHelp], group: "Navigate & help" },
    KeyHint { key: "PgUp/Dn", action: "scroll the focused pane (or open modal/help list)", commands: &[Command::PageUp, Command::PageDown], group: "Panels & notes" },
    KeyHint { key: "^d", action: "revert current in-memory note and region edits", commands: &[Command::ClearDraft], group: "Panels & notes" },
    KeyHint { key: "type", action: "edit the human-written description directly (notes focus only)", commands: &[], group: "Panels & notes" },
    KeyHint { key: "x/Delete", action: "remove selected region", commands: &[Command::DeleteRegion], group: "Image & regions" },
    KeyHint { key: "^z", action: "undo note or region edit (typing coalesced to ~1s)", commands: &[Command::Undo], group: "Panels & notes" },
    KeyHint { key: "m", action: "toggle region overlays", commands: &[Command::ToggleOverlay], group: "Image & regions" },
    KeyHint { key: "g", action: "toggle new-region kind for empty-area drag (bad/good)", commands: &[Command::ToggleCreateKind], group: "Image & regions" },
    KeyHint { key: "drag", action: "empty area: create selected kind; region interior or label: move; edge/corner: resize", commands: &[], group: "Mouse" },
    KeyHint { key: "R-drag", action: "pan the shared viewport (Esc resets pan)", commands: &[], group: "Mouse" },
    KeyHint { key: "middle-click", action: "remove region under pointer", commands: &[], group: "Mouse" },
    KeyHint { key: "frame-drag", action: "drag the sidebar frame to resize its width (image keeps at least 40 columns)", commands: &[], group: "Mouse" },
    KeyHint { key: "^r", action: "toggle alternate reference when it differs", commands: &[Command::ToggleAlternate], group: "Extra / advanced" },
    KeyHint { key: "^k", action: "create in-memory game snapshot from current render", commands: &[Command::NewGame], group: "Extra / advanced" },
    KeyHint { key: "^t", action: "create reviewer terminal self-snapshot", commands: &[Command::NewSelf], group: "Extra / advanced" },
];

pub(crate) fn command_for_event(event: &InputEvent, image_focus: bool) -> Option<Command> {
    let InputEvent::Key(key) = event else {
        return None;
    };
    match key {
        Key::Ctrl('c') => Some(Command::Quit),
        Key::Ctrl('s') => Some(Command::SaveAndNext),
        Key::Ctrl('a') => Some(Command::ApproveCurrent),
        Key::Ctrl('n') => Some(Command::Next),
        Key::Ctrl('p') => Some(Command::Previous),
        Key::Ctrl('r') => Some(Command::ToggleAlternate),
        Key::Ctrl('k') => Some(Command::NewGame),
        Key::Ctrl('t') => Some(Command::NewSelf),
        Key::Ctrl('d') => Some(Command::ClearDraft),
        Key::Char('?') => Some(Command::ToggleHelp),
        Key::Char('\t') => Some(Command::Focus),
        Key::PageUp => Some(Command::PageUp),
        Key::PageDown => Some(Command::PageDown),
        Key::Char('x') | Key::Delete | Key::Backspace if image_focus => Some(Command::DeleteRegion),
        Key::Char('m') if image_focus => Some(Command::ToggleOverlay),
        Key::Char('g') if image_focus => Some(Command::ToggleCreateKind),
        Key::Ctrl('z') => Some(Command::Undo),
        _ => None,
    }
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
pub(crate) fn contextual_lines(
    term_width: u16,
    focus: Focus,
    create_good: bool,
) -> Vec<String> {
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
                "?:help",
            ],
        ),
        Focus::Image => (
            format!(
                "IMAGE FOCUS  new:{}",
                if create_good { "good" } else { "bad" }
            ),
            vec![
                "L-drag:new/move/resize",
                "R-drag:pan",
                "g:toggle kind",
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
         queue position/reviewed state. `--filter` limits the loaded queue to\n\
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

    fn events_for_hint(hint: &KeyHint) -> Vec<(InputEvent, Command)> {
        let key = |c| InputEvent::Key(Key::Char(c));
        match hint.key {
            "Tab" => vec![(key('\t'), Command::Focus)],
            "^s" => vec![(InputEvent::Key(Key::Ctrl('s')), Command::SaveAndNext)],
            "^a" => vec![(InputEvent::Key(Key::Ctrl('a')), Command::ApproveCurrent)],
            "^n" => vec![(InputEvent::Key(Key::Ctrl('n')), Command::Next)],
            "^p" => vec![(InputEvent::Key(Key::Ctrl('p')), Command::Previous)],
            "^c" => vec![(InputEvent::Key(Key::Ctrl('c')), Command::Quit)],
            "?" => vec![(key('?'), Command::ToggleHelp)],
            "x/Delete" => vec![
                (key('x'), Command::DeleteRegion),
                (InputEvent::Key(Key::Delete), Command::DeleteRegion),
            ],
            "^z" => vec![(InputEvent::Key(Key::Ctrl('z')), Command::Undo)],
            "m" => vec![(key('m'), Command::ToggleOverlay)],
            "g" => vec![(key('g'), Command::ToggleCreateKind)],
            "PgUp/Dn" => vec![
                (InputEvent::Key(Key::PageUp), Command::PageUp),
                (InputEvent::Key(Key::PageDown), Command::PageDown),
            ],
            "^d" => vec![(InputEvent::Key(Key::Ctrl('d')), Command::ClearDraft)],
            "^r" => vec![(InputEvent::Key(Key::Ctrl('r')), Command::ToggleAlternate)],
            "^k" => vec![(InputEvent::Key(Key::Ctrl('k')), Command::NewGame)],
            "^t" => vec![(InputEvent::Key(Key::Ctrl('t')), Command::NewSelf)],
            _ => Vec::new(),
        }
    }

    #[test]
    fn every_advertised_keyboard_command_dispatches_to_its_declared_command() {
        for hint in KEY_HINTS {
            if hint.commands.is_empty() {
                continue;
            }
            let events = events_for_hint(hint);
            assert!(!events.is_empty(), "hint {:?} has no event samples", hint.key);
            for (event, expected) in &events {
                assert!(hint.commands.contains(expected));
                assert_eq!(command_for_event(event, true), Some(*expected));
            }
            for command in hint.commands {
                assert!(events.iter().any(|(_, expected)| expected == command));
            }
        }
    }

    #[test]
    fn image_only_letter_commands_do_not_fire_in_editor_focus() {
        for ch in ['m', 'g', 'x'] {
            let event = InputEvent::Key(Key::Char(ch));
            assert!(command_for_event(&event, false).is_none());
            assert!(command_for_event(&event, true).is_some());
        }
        assert!(command_for_event(&InputEvent::Key(Key::Esc), true).is_none());
        assert!(command_for_event(&InputEvent::Key(Key::Char('u')), true).is_none());
    }

    #[test]
    fn previous_is_ctrl_p_and_ctrl_b_is_unbound_for_tmux() {
        let ctrl_p = InputEvent::Key(Key::Ctrl('p'));
        let ctrl_b = InputEvent::Key(Key::Ctrl('b'));
        let ctrl_c = InputEvent::Key(Key::Ctrl('c'));
        assert_eq!(command_for_event(&ctrl_p, true), Some(Command::Previous));
        assert_eq!(command_for_event(&ctrl_b, true), None);
        assert_eq!(command_for_event(&ctrl_c, true), Some(Command::Quit));
    }

    #[test]
    fn help_list_contains_every_control_and_hints_are_focus_aware() {
        let help = help_lines().join("\n");
        for hint in KEY_HINTS {
            assert!(help.contains(hint.key), "help omitted key {}:\n{help}", hint.key);
            assert!(help.contains(hint.action), "help omitted action for {}:\n{help}", hint.key);
        }
        assert!(help.contains("?"));
        assert!(!help.contains("^v"));
        assert!(!help.contains("F1"));
        for width in [80u16, 120, 200] {
            let image = contextual_lines(width, Focus::Image, false).join("\n");
            assert!(image.contains("IMAGE FOCUS  new:bad"));
            assert!(image.contains("^s:save & next"));
            assert!(image.contains("?:help"));
            let lines = contextual_lines(width, Focus::Image, false);
            assert!(lines.iter().all(|line| line.chars().count() <= width as usize));
            let notes = contextual_lines(width, Focus::Editor, false).join("\n");
            assert!(notes.contains("NOTES FOCUS"));
            assert!(notes.contains("type:edit notes"));
            assert!(!notes.contains("^v"));
        }
        let good = contextual_lines(120, Focus::Image, true).join("\n");
        assert!(good.contains("IMAGE FOCUS  new:good"));
        assert!(contextual_lines(120, Focus::Regions, false).join("\n").contains("REGIONS FOCUS"));
        assert!(contextual_lines(120, Focus::Queue, false).join("\n").contains("QUEUE FOCUS"));
        assert!(contextual_lines(120, Focus::Llm, false).join("\n").contains("LLM FOCUS"));
    }

    #[test]
    fn controls_use_caret_shorthand_with_case_for_shift() {
        let image = contextual_lines(120, Focus::Image, false).join("\n");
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
        for command in ALL_COMMANDS {
            assert!(KEY_HINTS.iter().any(|hint| hint.commands.contains(command)));
        }
    }
}

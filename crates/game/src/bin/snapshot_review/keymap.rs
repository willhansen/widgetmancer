//! Single source of truth for reviewer commands, key hints, controls block,
//! and `--help`. The controls block is always visible and lists every command.

use game::input_decode::InputEvent;
use termion::event::Key;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Command {
    Quit,
    SaveAndNext,
    Next,
    Previous,
    ToggleAlternate,
    Queue,
    NewGame,
    NewSelf,
    ClearDraft,
    Focus,
    ToggleApproved,
    ToggleOverlay,
    ToggleCreateKind,
    DeleteRegion,
    CyclePrev,
    CycleNext,
    Undo,
    PageUp,
    PageDown,
    ToggleAnalysis,
    DeleteSnapshot,
    ReplaceSavedNote,
    ToggleContext,
}

#[cfg_attr(not(test), allow(dead_code))]
pub(crate) const ALL_COMMANDS: &[Command] = &[
    Command::Quit,
    Command::SaveAndNext,
    Command::Next,
    Command::Previous,
    Command::ToggleAlternate,
    Command::Queue,
    Command::NewGame,
    Command::NewSelf,
    Command::ClearDraft,
    Command::Focus,
    Command::ToggleApproved,
    Command::ToggleOverlay,
    Command::ToggleCreateKind,
    Command::DeleteRegion,
    Command::CyclePrev,
    Command::CycleNext,
    Command::Undo,
    Command::PageUp,
    Command::PageDown,
    Command::ToggleAnalysis,
    Command::DeleteSnapshot,
    Command::ReplaceSavedNote,
    Command::ToggleContext,
];

pub(crate) struct KeyHint {
    pub key: &'static str,
    pub action: &'static str,
    pub label: &'static str,
    #[cfg_attr(not(test), allow(dead_code))]
    pub commands: &'static [Command],
    pub group: &'static str,
}

const GROUPS: &[&str] = &[
    "Navigate & save",
    "Image & regions",
    "Note editor",
    "Mouse",
    "Extra / advanced",
];

pub(crate) const KEY_HINTS: &[KeyHint] = &[
    KeyHint { key: "Tab", action: "toggle image / snapshot-note focus (or click either pane)", label: "Tab/click:focus", commands: &[Command::Focus], group: "Navigate & save" },
    // Leading `^` means Ctrl (`^s` = Ctrl+s); case respects Shift (`^S` = Ctrl+Shift+s).
    KeyHint { key: "^s", action: "save/submit snapshot and advance (stays on last)", label: "^s:save & next", commands: &[Command::SaveAndNext], group: "Navigate & save" },
    KeyHint { key: "^n", action: "next snapshot (drafts stay in memory)", label: "^n:next", commands: &[Command::Next], group: "Navigate & save" },
    KeyHint { key: "^p", action: "previous snapshot", label: "^p:prev", commands: &[Command::Previous], group: "Navigate & save" },
    KeyHint { key: "^o", action: "queue list / filters / jump", label: "^o:queue", commands: &[Command::Queue], group: "Navigate & save" },
    KeyHint { key: "^c", action: "quit (dirty snapshots prompt save-all / discard-all)", label: "^c:quit", commands: &[Command::Quit], group: "Navigate & save" },
    KeyHint { key: "Esc", action: "cancel drag/modal/search, reset pan, or quit", label: "Esc:cancel/reset/quit", commands: &[Command::Quit], group: "Navigate & save" },
    KeyHint { key: "PgUp/Dn", action: "scroll snapshot context pane", label: "PgUp/Dn:scroll", commands: &[Command::PageUp, Command::PageDown], group: "Navigate & save" },
    KeyHint { key: "^d", action: "clear current in-memory draft", label: "^d:clear draft", commands: &[Command::ClearDraft], group: "Navigate & save" },
    KeyHint { key: "^v", action: "open the scrollable snapshot context overlay", label: "^v:context", commands: &[Command::ToggleContext], group: "Navigate & save" },
    KeyHint { key: "^x", action: "delete the current snapshot after confirmation", label: "^x:delete snapshot", commands: &[Command::DeleteSnapshot], group: "Navigate & save" },
    KeyHint { key: "drag", action: "empty area: create selected kind; region interior or label: move; edge/corner: resize", label: "L-drag:new/move/resize", commands: &[], group: "Mouse" },
    KeyHint { key: "R-drag", action: "pan the shared viewport (Esc resets pan)", label: "R-drag:pan", commands: &[], group: "Mouse" },
    KeyHint { key: "middle-click", action: "remove region under pointer", label: "M-click:delete", commands: &[], group: "Mouse" },
    KeyHint { key: "type", action: "edit the snapshot note (note-editor focus only)", label: "type:note (editor)", commands: &[], group: "Note editor" },
    KeyHint { key: "^e", action: "replace or delete the saved note from the current draft (confirmation prompt)", label: "^e:replace/delete note", commands: &[Command::ReplaceSavedNote], group: "Note editor" },
    KeyHint { key: "x/Delete", action: "remove selected region", label: "x/Delete:delete", commands: &[Command::DeleteRegion], group: "Image & regions" },
    KeyHint { key: "u", action: "undo region geometry edit", label: "u:undo", commands: &[Command::Undo], group: "Image & regions" },
    KeyHint { key: "[/]", action: "cycle regions (bad and good)", label: "[/]:select", commands: &[Command::CyclePrev, Command::CycleNext], group: "Image & regions" },
    KeyHint { key: "a", action: "toggle approved lifecycle flag", label: "a:approved flag", commands: &[Command::ToggleApproved], group: "Image & regions" },
    KeyHint { key: "m", action: "toggle region overlays", label: "m:overlay", commands: &[Command::ToggleOverlay], group: "Image & regions" },
    KeyHint { key: "g", action: "toggle new-region kind for empty-area drag (bad/good)", label: "g:new=bad/good", commands: &[Command::ToggleCreateKind], group: "Image & regions" },
    KeyHint { key: "^r", action: "toggle alternate reference when it differs", label: "^r:alt ref", commands: &[Command::ToggleAlternate], group: "Extra / advanced" },
    KeyHint { key: "^k", action: "create in-memory game snapshot from current render", label: "^k:new game", commands: &[Command::NewGame], group: "Extra / advanced" },
    KeyHint { key: "^t", action: "create reviewer terminal self-snapshot", label: "^t:self snapshot", commands: &[Command::NewSelf], group: "Extra / advanced" },
    KeyHint { key: "^a", action: "expand / collapse LLM analysis in the context pane", label: "^a:analysis", commands: &[Command::ToggleAnalysis], group: "Extra / advanced" },
];

pub(crate) fn command_for_event(event: &InputEvent, image_focus: bool) -> Option<Command> {
    let InputEvent::Key(key) = event else {
        return None;
    };
    match key {
        Key::Ctrl('c') | Key::Esc => Some(Command::Quit),
        Key::Ctrl('s') => Some(Command::SaveAndNext),
        Key::Ctrl('n') => Some(Command::Next),
        Key::Ctrl('p') => Some(Command::Previous),
        Key::Ctrl('r') => Some(Command::ToggleAlternate),
        Key::Ctrl('o') => Some(Command::Queue),
        Key::Ctrl('k') => Some(Command::NewGame),
        Key::Ctrl('t') => Some(Command::NewSelf),
        Key::Ctrl('d') => Some(Command::ClearDraft),
        Key::Ctrl('x') => Some(Command::DeleteSnapshot),
        Key::Ctrl('e') => Some(Command::ReplaceSavedNote),
        Key::Ctrl('v') => Some(Command::ToggleContext),
        Key::Ctrl('a') => Some(Command::ToggleAnalysis),
        Key::Char('\t') => Some(Command::Focus),
        Key::PageUp => Some(Command::PageUp),
        Key::PageDown => Some(Command::PageDown),
        Key::Char('a') if image_focus => Some(Command::ToggleApproved),
        Key::Char('m') if image_focus => Some(Command::ToggleOverlay),
        Key::Char('g') if image_focus => Some(Command::ToggleCreateKind),
        Key::Char('x') | Key::Delete | Key::Backspace if image_focus => Some(Command::DeleteRegion),
        Key::Char('[') if image_focus => Some(Command::CyclePrev),
        Key::Char(']') if image_focus => Some(Command::CycleNext),
        Key::Char('u') if image_focus => Some(Command::Undo),
        _ => None,
    }
}

/// Always-visible compact control block: every non-modal control, wrapped to
/// the terminal width. Nothing is hidden behind a help overlay or silently
/// truncated with "more" counters.
pub(crate) fn controls_lines(term_width: u16, image: bool, create_good: bool) -> Vec<String> {
    let available = term_width.saturating_sub(1).max(10) as usize;
    let mut lines = Vec::new();
    let mut line = if image {
        format!("IMAGE FOCUS  new:{}", if create_good { "good" } else { "bad" })
    } else {
        "NOTE EDITOR FOCUS".to_string()
    };
    let mut heading_only = true;
    for hint in KEY_HINTS {
        let token = hint.label;
        let sep = if heading_only { "  " } else { "   " };
        if line.chars().count() + sep.chars().count() + token.chars().count() > available
            && !heading_only
        {
            lines.push(line);
            line = token.to_string();
        } else {
            line.push_str(sep);
            line.push_str(token);
        }
        heading_only = false;
    }
    lines.push(line);
    lines
}

pub(crate) fn usage_text() -> String {
    let mut out = String::from(
        "Usage: snapshot_review [<NNNN|path>...] [--all] [--fresh] [--snapshots-dir DIR]\n\
         \x20     snapshot_review goldens [--fresh] [--snapshots-dir DIR]\n\
         \x20     snapshot_review ui-states list|show|verify|bless ...\n\
         \x20     snapshot_review --help\n\n\
         Shows the saved capture/approved reference beside the current render\n\
         (cropped to show as much as the window allows), a classified diff when\n\
         needed, a numbered region overlay, and a note editor. Numeric targets may\n\
         omit leading zeros and resolve to open snapshots first, then\n\
         snapshots/solved/. With no target (or --all) every open snapshot is\n\
         reviewed in turn; `goldens` opens solved goldens. `--fresh` ignores saved\n\
         queue position/reviewed state.\n\n\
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
    out.push_str("Run via: cargo run -p game --features debug-tools --bin snapshot_review -- <args>");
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
            "^n" => vec![(InputEvent::Key(Key::Ctrl('n')), Command::Next)],
            "^p" => vec![(InputEvent::Key(Key::Ctrl('p')), Command::Previous)],
            "^o" => vec![(InputEvent::Key(Key::Ctrl('o')), Command::Queue)],
            "^c" => vec![(InputEvent::Key(Key::Ctrl('c')), Command::Quit)],
            "^a" => vec![(InputEvent::Key(Key::Ctrl('a')), Command::ToggleAnalysis)],
            "x/Delete" => vec![
                (key('x'), Command::DeleteRegion),
                (InputEvent::Key(Key::Delete), Command::DeleteRegion),
            ],
            "u" => vec![(key('u'), Command::Undo)],
            "[/]" => vec![
                (key('['), Command::CyclePrev),
                (key(']'), Command::CycleNext),
            ],
            "a" => vec![(key('a'), Command::ToggleApproved)],
            "m" => vec![(key('m'), Command::ToggleOverlay)],
            "g" => vec![(key('g'), Command::ToggleCreateKind)],
            "PgUp/Dn" => vec![
                (InputEvent::Key(Key::PageUp), Command::PageUp),
                (InputEvent::Key(Key::PageDown), Command::PageDown),
            ],
            "^d" => vec![(InputEvent::Key(Key::Ctrl('d')), Command::ClearDraft)],
            "^x" => vec![(InputEvent::Key(Key::Ctrl('x')), Command::DeleteSnapshot)],
            "^e" => vec![(InputEvent::Key(Key::Ctrl('e')), Command::ReplaceSavedNote)],
            "^v" => vec![(InputEvent::Key(Key::Ctrl('v')), Command::ToggleContext)],
            "^r" => vec![(InputEvent::Key(Key::Ctrl('r')), Command::ToggleAlternate)],
            "^k" => vec![(InputEvent::Key(Key::Ctrl('k')), Command::NewGame)],
            "^t" => vec![(InputEvent::Key(Key::Ctrl('t')), Command::NewSelf)],
            "Esc" => vec![(InputEvent::Key(Key::Esc), Command::Quit)],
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
        for ch in ['a', 'm', 'g', 'x', 'u', '[', ']'] {
            let event = InputEvent::Key(Key::Char(ch));
            assert!(command_for_event(&event, false).is_none());
            assert!(command_for_event(&event, true).is_some());
        }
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
    fn controls_block_lists_every_control_without_hiding_behind_help() {
        for width in [80u16, 120, 200] {
            let lines = controls_lines(width, true, false);
            let joined = lines.join("\n");
            for hint in KEY_HINTS {
                assert!(
                    joined.contains(hint.label),
                    "controls at width {width} omitted {}:\n{joined}",
                    hint.label
                );
            }
            assert!(joined.contains("IMAGE FOCUS  new:bad"));
            assert!(lines.iter().all(|line| line.chars().count() <= width as usize));
            assert!(!joined.contains("F1"));
        }
        let good = controls_lines(120, true, true).join("\n");
        assert!(good.contains("IMAGE FOCUS  new:good"));
        let editor = controls_lines(120, false, false).join("\n");
        assert!(editor.contains("NOTE EDITOR FOCUS"));
        assert!(editor.contains("g:new=bad/good"));
    }

    #[test]
    fn controls_use_caret_shorthand_with_case_for_shift() {
        let image = controls_lines(120, true, false).join("\n");
        assert!(image.contains("^s:save & next"));
        assert!(image.contains("^n:next"));
        assert!(image.contains("^p:prev"));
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

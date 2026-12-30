//! Single source of truth for reviewer key hints. Both the contextual controls
//! row and `--help` usage text are derived from this table.

pub struct KeyHint {
    pub key: &'static str,
    pub action: &'static str,
    pub short_image: Option<&'static str>,
    pub short_editor: Option<&'static str>,
    pub image: bool,
    pub editor: bool,
    pub solved_only: bool,
    pub controls: bool,
}

pub const KEY_HINTS: &[KeyHint] = &[
    KeyHint { key: "Tab", action: "toggle image / snapshot-note focus", short_image: Some("note"), short_editor: Some("image"), image: true, editor: true, solved_only: false, controls: true },
    KeyHint { key: "drag", action: "mark a bad region (drag region to move/resize)", short_image: Some("bad"), short_editor: None, image: true, editor: false, solved_only: false, controls: true },
    KeyHint { key: "type", action: "edit the snapshot note", short_image: None, short_editor: Some("note"), image: false, editor: true, solved_only: false, controls: true },
    KeyHint { key: "Ctrl+S", action: "save/submit snapshot (approved moves to solved/)", short_image: Some("save"), short_editor: Some("save"), image: true, editor: true, solved_only: false, controls: true },
    KeyHint { key: "Ctrl+N/B", action: "next / previous snapshot (dirty last prompts)", short_image: Some("next/prev"), short_editor: Some("next/prev"), image: true, editor: true, solved_only: false, controls: true },
    KeyHint { key: "Ctrl+O", action: "queue list / filters / jump", short_image: Some("queue"), short_editor: Some("queue"), image: true, editor: true, solved_only: false, controls: true },
    KeyHint { key: "Ctrl+P", action: "quit (dirty snapshots prompt save/discard)", short_image: Some("quit"), short_editor: Some("quit"), image: true, editor: true, solved_only: false, controls: true },
    KeyHint { key: "PgUp/Dn", action: "scroll snapshot context pane", short_image: Some("doc"), short_editor: Some("doc"), image: true, editor: true, solved_only: false, controls: true },
    KeyHint { key: "Ctrl+D", action: "clear current in-memory draft", short_image: Some("clear draft"), short_editor: Some("clear draft"), image: true, editor: true, solved_only: false, controls: true },
    KeyHint { key: "R-drag", action: "create a good overlay mask over bad area", short_image: Some("good mask"), short_editor: None, image: true, editor: false, solved_only: false, controls: true },
    KeyHint { key: "x/Delete", action: "remove selected region/cutout", short_image: Some("delete"), short_editor: None, image: true, editor: false, solved_only: false, controls: true },
    KeyHint { key: "u", action: "undo region geometry/metadata edit", short_image: Some("undo"), short_editor: None, image: true, editor: false, solved_only: false, controls: true },
    KeyHint { key: "e", action: "edit bad-region note/linked snapshot", short_image: Some("edit"), short_editor: None, image: true, editor: false, solved_only: false, controls: true },
    KeyHint { key: "[/]", action: "cycle regions (including good overlays)", short_image: Some("select"), short_editor: None, image: true, editor: false, solved_only: false, controls: true },
    KeyHint { key: "a", action: "toggle approved lifecycle flag", short_image: Some("approved flag"), short_editor: None, image: true, editor: false, solved_only: false, controls: true },
    KeyHint { key: "m", action: "toggle region overlays", short_image: Some("overlay"), short_editor: None, image: true, editor: false, solved_only: false, controls: true },
    KeyHint { key: "Ctrl+R", action: "toggle alternate reference when it differs", short_image: Some("alt ref"), short_editor: Some("alt ref"), image: true, editor: true, solved_only: false, controls: true },
    KeyHint { key: "Ctrl+K", action: "create in-memory game snapshot from current render", short_image: Some("new game"), short_editor: Some("new game"), image: true, editor: true, solved_only: false, controls: true },
    KeyHint { key: "Ctrl+T", action: "create reviewer terminal self-snapshot", short_image: Some("self"), short_editor: Some("self"), image: true, editor: true, solved_only: false, controls: true },
    KeyHint { key: "Esc", action: "quit, cancel a modal/search, or stay at quit prompt", short_image: None, short_editor: None, image: false, editor: false, solved_only: false, controls: false },
    KeyHint { key: "middle-click", action: "remove region/cutout under pointer", short_image: None, short_editor: None, image: false, editor: false, solved_only: false, controls: false },
];

pub fn controls_text(term_width: u16, image: bool, solved: bool) -> String {
    let available = term_width.saturating_sub(1) as usize;
    let mut rendered: Vec<String> = Vec::new();
    for hint in KEY_HINTS {
        if !hint.controls || hint.solved_only && !solved || (image && !hint.image) || (!image && !hint.editor) {
            continue;
        }
        let short = if image {
            hint.short_image.unwrap_or(hint.action)
        } else {
            hint.short_editor.unwrap_or(hint.action)
        };
        rendered.push(format!("{}:{}", hint.key, short));
    }
    let mut out = String::new();
    for segment in &rendered {
        let needed = segment.chars().count() + usize::from(!out.is_empty()) * 2;
        if out.chars().count() + needed > available {
            continue;
        }
        if !out.is_empty() {
            out.push_str("  ");
        }
        out.push_str(segment);
    }
    if out.is_empty() {
        if let Some(first) = rendered.first() {
            out = first.chars().take(available).collect();
        }
    }
    out
}

pub fn usage_text() -> String {
    let mut out = String::from(
        "Usage: snapshot_review [<NNNN|path>...] [--all] [--fresh] [--snapshots-dir DIR]\n\
         \x20     snapshot_review goldens [--fresh] [--snapshots-dir DIR]\n\
         \x20     snapshot_review --help\n\n\
         Shows the saved capture/approved reference beside the current render\n\
         (cropped to show as much as the window allows), a classified diff when\n\
         needed, and a note editor. Numeric targets may omit leading zeros and\n\
         resolve to open snapshots first, then snapshots/solved/. With no target (or\n\
         --all) every open snapshot is reviewed in turn; `goldens` opens solved\n\
         goldens. `--fresh` ignores saved queue position/reviewed state.\n",
    );
    for hint in KEY_HINTS {
        out.push_str(&format!("  {:<14} {}\n", hint.key, hint.action));
    }
    out.push_str("\nRun via: cargo run -p game --features debug-tools --bin snapshot_review -- <args>");
    out
}

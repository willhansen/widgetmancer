//! Checks the checked-in named UI state snapshots with the same tool reviewers
//! use (`snapshot_review ui-states`).

#![cfg(feature = "debug-tools")]

use std::path::Path;
use std::process::Command;

fn ui_states_dir() -> std::path::PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/ui_states")
}

fn run(args: &[&str]) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_snapshot_review"))
        .args(args)
        .output()
        .expect("run snapshot_review")
}

#[test]
fn checked_in_ui_state_snapshots_match_current_renders() {
    let dir = ui_states_dir();
    let dir_arg = dir.to_str().unwrap();
    let verify = run(&["ui-states", "verify", "--dir", dir_arg]);
    let stdout = String::from_utf8_lossy(&verify.stdout);
    assert!(
        verify.status.success(),
        "UI state snapshots drifted; review with `snapshot_review ui-states show <name>` then bless:\n{stdout}{}",
        String::from_utf8_lossy(&verify.stderr)
    );
    for name in [
        "image-focus-clean",
        "note-editor-dirty",
        "regions-bad-good-selected",
        "good-drag-preview",
        "save-confirmation",
        "queue-modal",
        "quit-prompt",
        "narrow-80-controls",
        "no-diff-confused",
        "long-notes-no-regions",
        "regions-recreate-two",
        "region-delete",
        "note-replace-confirm",
        "note-delete-confirm",
        "delete-snapshot-confirm",
        "queue-after-delete",
        "narrow-long-context",
        "help-panel",
        "sidebar-collapsed",
    ] {
        assert!(stdout.contains(&format!("ok {name}")), "verify omitted {name}:\n{stdout}");
    }
}

#[test]
fn ui_states_list_and_show_work_through_the_cli() {
    let list = run(&["ui-states", "list"]);
    assert!(list.status.success());
    let list_text = String::from_utf8_lossy(&list.stdout);
    assert!(list_text.contains("regions-bad-good-selected"));
    assert!(list_text.contains("narrow-80-controls"));

    let show = run(&["ui-states", "show", "note-editor-dirty", "--plain"]);
    assert!(show.status.success());
    let screen = String::from_utf8_lossy(&show.stdout);
    assert!(screen.contains("NOTES FOCUS"));
    assert!(screen.contains("human notes [editing]"));
    assert!(screen.contains("DIRTY(note)"));

    let ansi = run(&["ui-states", "show", "regions-bad-good-selected"]);
    assert!(ansi.status.success());
    let ansi_text = String::from_utf8_lossy(&ansi.stdout);
    assert!(ansi_text.contains("\x1b[48;2;"), "show should emit truecolor by default");

    let all = run(&["ui-states", "show", "--all", "--plain"]);
    assert!(all.status.success());
    let all_text = String::from_utf8_lossy(&all.stdout);
    for name in ["image-focus-clean", "narrow-long-context", "delete-snapshot-confirm"] {
        assert!(
            all_text.contains(&format!("=== {name} (")),
            "show --all omitted {name}"
        );
    }
    let first = all_text.find("=== image-focus-clean (");
    let last = all_text.find("=== narrow-long-context (");
    assert!(first.is_some() && last.is_some() && first < last, "states should print in list order");
}

//! End-to-end tests for `snapshot_review`, driven through a virtual terminal: the
//! binary runs with a pty on its stdin/stdout and the test types at it.

#![cfg(feature = "debug-tools")]

mod support;

use std::path::{Path, PathBuf};
use std::thread;
use std::time::{Duration, Instant};

use support::pty::Pty;

const TIMEOUT: Duration = Duration::from_secs(10);
const ALT_SCREEN_ON: &[u8] = b"\x1b[?1049h";
const ALT_SCREEN_OFF: &str = "\x1b[?1049l";
/// ^s: save the note and stay; ^n: next; ^p: previous; ^c: quit.
const SAVE: &[u8] = b"\x13";
const NEXT: &[u8] = b"\x0e";
const PREVIOUS: &[u8] = b"\x10";
const QUIT: &[u8] = b"\x03";

fn repo_snapshots() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../snapshots")
}

fn temp_dir(tag: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!(
        "snapshot_review_tui_{tag}_{}",
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

fn copy_dir(from: &Path, to: &Path) {
    std::fs::create_dir_all(to).unwrap();
    for entry in std::fs::read_dir(from).unwrap() {
        let entry = entry.unwrap();
        let source = entry.path();
        let destination = to.join(entry.file_name());
        if source.is_dir() {
            copy_dir(&source, &destination);
        } else {
            std::fs::copy(&source, &destination).unwrap();
        }
    }
}

/// A temp `snapshots/` holding copies of the named real snapshots.
fn fixture(tag: &str, numbers: &[&str]) -> PathBuf {
    let base = temp_dir(tag);
    let snapshots = base.join("snapshots");
    for number in numbers {
        copy_dir(&repo_snapshots().join(number), &snapshots.join(number));
    }
    snapshots
}

fn spawn_goldens(snapshots_dir: &Path) -> Pty {
    let args = [
        "goldens",
        "--snapshots-dir",
        snapshots_dir.to_str().unwrap(),
    ];
    Pty::spawn(
        Path::new(env!("CARGO_BIN_EXE_snapshot_review")),
        &args,
        &[],
        &["GIT_DIR", "GIT_WORK_TREE"],
        120,
        40,
    )
    .expect("spawn snapshot_review goldens")
}

fn spawn_review(snapshots_dir: &Path, target: Option<&str>) -> Pty {    let mut args: Vec<String> = Vec::new();
    if let Some(target) = target {
        args.push(target.to_string());
    }
    args.push("--snapshots-dir".to_string());
    args.push(snapshots_dir.to_str().unwrap().to_string());
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    Pty::spawn(
        Path::new(env!("CARGO_BIN_EXE_snapshot_review")),
        &args,
        &[],
        // Never touch the host repo's index even though nothing moves now.
        &["GIT_DIR", "GIT_WORK_TREE"],
        120,
        40,
    )
    .expect("spawn snapshot_review")
}

/// Wait until the output stops growing for `quiet`, so the initial frame has
/// settled before a test measures a redraw.
fn wait_until_quiet(pty: &Pty, quiet: Duration, timeout: Duration) -> bool {
    let start = Instant::now();
    let mut last_len = pty.output().len();
    let mut last_change = Instant::now();
    while start.elapsed() < timeout {
        thread::sleep(Duration::from_millis(10));
        let len = pty.output().len();
        if len != last_len {
            last_len = len;
            last_change = Instant::now();
        } else if last_change.elapsed() >= quiet {
            return true;
        }
    }
    false
}

/// Wait until the output grows past `before` bytes.
fn wait_for_growth(pty: &Pty, before: usize, timeout: Duration) -> bool {
    let start = Instant::now();
    while start.elapsed() < timeout {
        if pty.output().len() > before {
            return true;
        }
        thread::sleep(Duration::from_millis(10));
    }
    false
}

#[test]
fn default_sweep_appends_a_note_to_one_issue_and_skips_the_empty_other() {
    let snapshots = fixture("sweep", &["0022", "0027"]);
    let noted_path = snapshots.join("0022/notes.md");
    let skipped_path = snapshots.join("0027/notes.md");
    let skipped_before = std::fs::read_to_string(&skipped_path).unwrap();

    let mut pty = spawn_review(&snapshots, None);
    assert!(
        pty.wait_for(ALT_SCREEN_ON, TIMEOUT),
        "did not enter the alternate screen"
    );
    assert!(
        wait_until_quiet(&pty, Duration::from_millis(200), TIMEOUT),
        "the initial frame never settled"
    );
    // Typing must redraw the editor. Guard against the regression where edits
    // landed in the buffer but the screen never refreshed.
    let before = pty.output().len();
    pty.send(b"a").unwrap();
    assert!(
        wait_for_growth(&pty, before, TIMEOUT),
        "typing produced no redraw"
    );
    // 0022 is first: finish the note and ^s saves/submits and advances.
    // 0027 is next: ^s saves the empty note and stays on the last fixture;
    // ^c exits with the collected summary.
    pty.send(b" note").unwrap();
    pty.send(SAVE).unwrap();
    assert!(pty.wait_for_screen("Snapshot 0027", TIMEOUT), "save did not advance to 0027");
    pty.send(SAVE).unwrap();
    pty.send(QUIT).unwrap();
    let status = pty.wait(TIMEOUT).unwrap().expect("child exited");
    let out = pty.output_lossy();

    let noted = std::fs::read_to_string(&noted_path).unwrap();
    let skipped_after = std::fs::read_to_string(&skipped_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert!(out.contains(ALT_SCREEN_OFF), "did not leave the alternate screen");
    assert!(
        noted.trim_end().ends_with("a note"),
        "0022 notes.md was not edited directly:\n{noted}"
    );
    assert_eq!(
        skipped_before, skipped_after,
        "0027 notes.md must be untouched for an empty note"
    );
    assert!(out.contains("snapshot 0022: saved a"), "summary:\n{out}");
    assert!(out.contains("snapshot 0027: no note"), "summary:\n{out}");
}

#[test]
fn a_single_target_reviews_just_that_issue() {
    let snapshots = fixture("single", &["0022", "0027"]);
    let noted_path = snapshots.join("0027/notes.md");
    let untouched_path = snapshots.join("0022/notes.md");
    let untouched_before = std::fs::read_to_string(&untouched_path).unwrap();

    let mut pty = spawn_review(&snapshots, Some("0027"));
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT));
    pty.send(b"looks good").unwrap();
    pty.send(SAVE).unwrap();
    pty.send(QUIT).unwrap();
    let status = pty.wait(TIMEOUT).unwrap().expect("child exited");
    let out = pty.output_lossy();

    let noted = std::fs::read_to_string(&noted_path).unwrap();
    let untouched_after = std::fs::read_to_string(&untouched_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert!(noted.contains("looks good"));
    assert_eq!(untouched_before, untouched_after, "0022 must be untouched");
    assert!(out.contains("snapshot 0027: saved a"), "summary:\n{out}");
}

/// Golden review starts in the notes pane with the cursor at the end of the
/// human description, so typing and Backspace edit the note directly.
#[test]
fn golden_review_typing_and_backspace_edit_the_note() {
    let snapshots = fixture("golden_typing", &["solved/0004"]);
    let note_path = snapshots.join("solved/0004/notes.md");
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT), "did not enter alt screen");
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    pty.send(b"xy").unwrap();
    pty.send(b"\x7f").unwrap();
    pty.send(b"z").unwrap();
    pty.send(SAVE).unwrap();
    pty.send(QUIT).unwrap();
    let status = pty.wait(Duration::from_secs(30)).unwrap().expect("child exited");
    let out = pty.output_lossy();
    let noted = std::fs::read_to_string(&note_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert_eq!(noted.lines().last(), Some("xz"), "backspace did not remove the 'y':\n{noted}");
    assert!(!noted.contains("xyz"), "backspace was ignored:\n{noted}");
}

#[test]
fn notes_basic_word_editing_hotkeys_through_pty() {
    let snapshots = fixture("golden_word_edit", &["solved/0004"]);
    let note_path = snapshots.join("solved/0004/notes.md");
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT), "did not enter alt screen");
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    // Ctrl+W (Ctrl+Backspace) deletes the last word even across the file's
    // trailing formatting newline.
    pty.send(b"\x17").unwrap();
    pty.send(SAVE).unwrap();
    pty.send(QUIT).unwrap();
    let status = pty.wait(Duration::from_secs(30)).unwrap().expect("child exited");
    let out = pty.output_lossy();
    let noted = std::fs::read_to_string(&note_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert!(
        noted.contains("through the portal to the") && !noted.contains("north"),
        "Ctrl+W did not delete the last word:\n{noted}"
    );
}

/// Golden review region creation through real mouse escape sequences: press,
/// drag, release creates a numbered region, and ^s persists it.
#[test]
fn golden_review_mouse_drag_creates_a_persisted_region() {
    let snapshots = fixture("golden_drag", &["solved/0004"]);
    let approval_path = snapshots.join("solved/0004/snapshot/approval.json");
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT), "did not enter alt screen");
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    // SGR mouse: left press at (10,8), drag to (20,12), release.
    pty.send(b"\x1b[<0;10;8M").unwrap();
    pty.send(b"\x1b[<32;20;12M").unwrap();
    pty.send(b"\x1b[<0;20;12m").unwrap();
    // Save/submit commits the solved snapshot's regions and archive approval.
    pty.send(SAVE).unwrap();
    pty.send(QUIT).unwrap();
    let status = pty.wait(Duration::from_secs(30)).unwrap().expect("child exited");
    let out = pty.output_lossy();
    let approval = std::fs::read_to_string(&approval_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert!(
        approval.contains("\"regions\"")
            && approval.contains("\"bounds\"")
            && approval.contains("\"number\": 1"),
        "drag did not create a persisted numbered region:\n{approval}"
    );
}

/// Bad and good regions share one stable numbering sequence; both persist in
/// archive approval. Legacy region metadata editing (`e`) is gone.
#[test]
fn golden_review_shared_region_numbers_and_approve_stay() {
    let snapshots = fixture("golden_regions", &["solved/0004"]);
    let approval_path = snapshots.join("solved/0004/snapshot/approval.json");
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT), "did not enter alt screen");
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    // Left-drag on empty space creates bad region #1.
    pty.send(b"\x1b[<0;10;8M").unwrap();
    pty.send(b"\x1b[<32;20;12M").unwrap();
    pty.send(b"\x1b[<0;20;12m").unwrap();
    assert!(pty.wait_for_screen("1:B", TIMEOUT), "bad region label missing:\n{}", pty.screen_text());
    // `g` switches new-region kind to good; plain drag creates #2 in the same counter.
    pty.send(b"g").unwrap();
    pty.send(b"\x1b[<0;55;18M").unwrap();
    pty.send(b"\x1b[<32;70;22M").unwrap();
    pty.send(b"\x1b[<0;70;22m").unwrap();
    assert!(
        pty.wait_for_screen("2:G", TIMEOUT),
        "good region label missing:\n{}",
        pty.screen_text()
    );
    // `e` no longer opens a region editor; image-focus non-hotkeys are ignored.
    pty.send(b"e").unwrap();
    pty.send(b"ignored").unwrap();
    // Mouse interaction focused the image pane; Tab cycles through the sidebar
    // panes back to notes, then again to image.
    for _ in 0..4 {
        pty.send(b"\t").unwrap();
    }
    assert!(
        pty.wait_for_screen("NOTES FOCUS", TIMEOUT),
        "Tab did not cycle back to notes focus:\n{}",
        pty.screen_text()
    );
    pty.send(b"\t").unwrap();
    assert!(pty.wait_for_screen("IMAGE FOCUS", TIMEOUT));
    pty.send(SAVE).unwrap();
    assert!(pty.wait_for_screen("saved #0004", TIMEOUT), "save did not confirm:\n{}", pty.screen_text());
    pty.send(QUIT).unwrap();
    let status = pty.wait(Duration::from_secs(30)).unwrap().expect("child exited");
    let out = pty.output_lossy();
    let approval = std::fs::read_to_string(&approval_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert!(approval.contains("\"number\": 1"), "bad number missing:\n{approval}");
    assert!(approval.contains("\"number\": 2"), "good number missing:\n{approval}");
    assert!(approval.contains("\"status\": \"bad\""), "bad status missing:\n{approval}");
    assert!(approval.contains("\"status\": \"good\""), "good status missing:\n{approval}");
    assert!(!approval.contains("ignored"), "image-focus typing leaked into metadata:\n{approval}");
}

/// Saving the last fixture commits its snapshot note and archive approval
/// without discarding unsaved note text.
#[test]
fn saving_last_golden_persists_unsaved_note() {
    let snapshots = fixture("golden_last_note", &["solved/0004"]);
    let note_path = snapshots.join("solved/0004/notes.md");
    let approval_path = snapshots.join("solved/0004/snapshot/approval.json");
    let before = std::fs::read_to_string(&note_path).unwrap();
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT), "did not enter alt screen");
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    pty.send(b"keep me").unwrap();
    pty.send(SAVE).unwrap();
    pty.send(QUIT).unwrap(); // quit clean
    let status = pty.wait(Duration::from_secs(30)).unwrap().expect("child exited");
    let out = pty.output_lossy();
    let after = std::fs::read_to_string(&note_path).unwrap();
    let approval = std::fs::read_to_string(&approval_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert_ne!(before, after, "note was not saved");
    assert!(after.contains("keep me"), "note missing:\n{after}");
    assert!(approval.contains("\"regions\""), "approval missing regions:\n{approval}");
}

/// ^p returns to the previous fixture in the queue, restoring that
/// fixture so subsequent region/approval work targets it. ^b is unbound
/// so tmux's default prefix does not collide with review navigation.
#[test]
fn previous_returns_to_the_previous_golden() {
    let snapshots = fixture("golden_previous", &["solved/0004", "solved/0005"]);
    let approval_4 = snapshots.join("solved/0004/snapshot/approval.json");
    let approval_5 = snapshots.join("solved/0005/snapshot/approval.json");
    let before_5 = std::fs::read_to_string(&approval_5).unwrap();
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT), "did not enter alt screen");
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    let before_ctrl_b = pty.output().len();
    pty.send(b"\x02").unwrap();
    assert!(pty.wait_until_quiet(Duration::from_millis(100), TIMEOUT));
    assert_eq!(
        pty.output().len(),
        before_ctrl_b,
        "^b must be unbound for tmux compatibility"
    );
    pty.send(PREVIOUS).unwrap();
    assert!(
        pty.wait_for_screen("already at first snapshot", TIMEOUT),
        "^p should mean previous, not quit:\n{}",
        pty.screen_text()
    );
    pty.send(NEXT).unwrap();
    pty.send(PREVIOUS).unwrap();
    pty.send(b"\x1b[<0;10;8M").unwrap();
    pty.send(b"\x1b[<32;20;12M").unwrap();
    pty.send(b"\x1b[<0;20;12m").unwrap();
    pty.send(SAVE).unwrap();
    pty.send(QUIT).unwrap();
    let status = pty.wait(Duration::from_secs(30)).unwrap().expect("child exited");
    let out = pty.output_lossy();
    let after_4 = std::fs::read_to_string(&approval_4).unwrap();
    let after_5 = std::fs::read_to_string(&approval_5).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert!(after_4.contains("\"bounds\""), "0004 not approved:\n{after_4}");
    assert_eq!(before_5, after_5, "0005 must be untouched after returning to 0004");
}


/// ^s must redraw immediately and show a persistent save confirmation (the
/// old loop left the screen stale until the next input and cleared the message).
#[test]
fn ctrl_s_redraws_immediately_with_visible_confirmation() {
    let snapshots = fixture("save_redraw", &["solved/0004"]);
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT), "did not enter alt screen");
    assert!(pty.wait_until_quiet(Duration::from_millis(200), Duration::from_secs(30)));

    pty.send(b"hello").unwrap();
    assert!(pty.wait_for_screen("DIRTY(note)", TIMEOUT), "note dirty state not shown");
    pty.send(SAVE).unwrap();
    assert!(
        pty.wait_for_screen("saved #0004:", TIMEOUT),
        "^s did not immediately render its confirmation:\n{}",
        pty.screen_text()
    );
    let screen = pty.screen_text();
    assert!(screen.contains("clean"), "saved snapshot title should be clean:\n{screen}");
    pty.send(QUIT).unwrap();
    let _ = pty.wait(TIMEOUT).unwrap().expect("child exited");
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();
}

/// Real terminal bytes: notes-focus `a` edits text, while image-focus `a`
/// toggles the flag and must not edit the note.
#[test]
fn focus_determines_whether_a_is_a_hotkey_or_text() {
    let snapshots = fixture("focus_a", &["solved/0004"]);
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT), "did not enter alt screen");
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    pty.send(b"a").unwrap();
    assert!(
        pty.wait_for_screen("DIRTY(note)", TIMEOUT),
        "notes-focus 'a' did not type into note:\n{}",
        pty.screen_text()
    );
    pty.send(b"\t").unwrap(); // image focus
    assert!(pty.wait_for_screen("IMAGE FOCUS", TIMEOUT), "{}", pty.screen_text());
    pty.send(b"a").unwrap();
    assert!(
        pty.wait_for_screen("flag:false", TIMEOUT),
        "image-focus 'a' did not toggle approved flag:\n{}",
        pty.screen_text()
    );
    pty.send(QUIT).unwrap(); // quit prompt (dirty)
    pty.send(b"d").unwrap(); // discard & quit
    let _ = pty.wait(TIMEOUT).unwrap().expect("child exited");
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();
}

#[test]
fn resize_redraws_and_keeps_the_session_usable() {
    let snapshots = fixture("resize", &["solved/0004"]);
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT));
    assert!(pty.wait_until_quiet(Duration::from_millis(200), Duration::from_secs(30)));
    pty.resize(80, 24).unwrap();
    assert!(
        pty.wait_for_screen("Snapshot 0004", TIMEOUT),
        "resized layout did not redraw:\n{}",
        pty.screen_text()
    );
    assert!(
        pty.screen_text().lines().next().unwrap_or("").chars().count() <= 80,
        "title exceeded resized width"
    );
    pty.send(QUIT).unwrap();
    let status = pty.wait(TIMEOUT).unwrap().expect("child exited after resize");
    assert!(status.success());
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();
}


#[test]
fn pty_note_delete_and_snapshot_delete_require_confirmation() {
    let snapshots = fixture("pty_delete_note", &["0022", "0027"]);
    let mut pty = spawn_review(&snapshots, None);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT));
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    let notes = snapshots.join("0022/notes.md");
    assert!(notes.exists());
    pty.send(b"\x05").unwrap(); // Ctrl+e
    assert!(pty.wait_for_screen("Delete saved note", TIMEOUT));
    pty.send(b"\x1b").unwrap(); // Esc cancel
    assert!(pty.wait_until_quiet(Duration::from_millis(100), TIMEOUT));
    assert!(notes.exists(), "cancel must keep saved note");
    pty.send(b"\x05").unwrap();
    assert!(pty.wait_for_screen("Delete saved note", TIMEOUT));
    pty.send(b"y").unwrap();
    assert!(pty.wait_for_screen("deleted saved note", TIMEOUT), "{}", pty.screen_text());
    assert!(!notes.exists());

    let first = snapshots.join("0022");
    pty.send(b"\x18").unwrap(); // Ctrl+x
    assert!(pty.wait_for_screen("Delete snapshot", TIMEOUT));
    pty.send(b"\x1b").unwrap();
    assert!(pty.wait_until_quiet(Duration::from_millis(100), TIMEOUT));
    assert!(first.exists(), "cancel must keep snapshot");
    pty.send(b"\x18").unwrap();
    assert!(pty.wait_for_screen("Delete snapshot", TIMEOUT));
    pty.send(b"y").unwrap();
    assert!(
        pty.wait_for_screen("deleted snapshot #0022", TIMEOUT),
        "{}",
        pty.screen_text()
    );
    assert!(!first.exists());
    assert!(snapshots.join("0027").exists());
    pty.send(QUIT).unwrap();
    let _ = pty.wait(TIMEOUT).unwrap().expect("child exited");
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();
}

#[test]
fn pty_sidebar_frame_drag_and_help_panel_lists_keys() {
    let snapshots = fixture("pty_sidebar_help", &["0022"]);
    let mut pty = spawn_review(&snapshots, None);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT));
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));
    assert!(pty.wait_for_screen("human notes", TIMEOUT), "{}", pty.screen_text());
    assert!(pty.wait_for_screen("regions (", TIMEOUT), "{}", pty.screen_text());
    assert!(pty.wait_for_screen("queue (", TIMEOUT), "{}", pty.screen_text());
    assert!(pty.wait_for_screen("llm notes", TIMEOUT), "{}", pty.screen_text());

    // Drag the sidebar frame left to widen it (default sidebar starts at col 81).
    let before = pty.output().len();
    pty.send(b"\x1b[<0;81;5M").unwrap();
    pty.send(b"\x1b[<32;71;5M").unwrap();
    pty.send(b"\x1b[<0;71;5m").unwrap();
    assert!(wait_for_growth(&pty, before, TIMEOUT), "sidebar frame drag produced no redraw");
    assert!(pty.screen_text().contains("human notes"), "{}", pty.screen_text());

    pty.send(b"?").unwrap();
    assert!(pty.wait_for_screen("Help", TIMEOUT), "{}", pty.screen_text());
    assert!(pty.screen_text().contains("Navigate & help"), "{}", pty.screen_text());
    assert!(pty.screen_text().contains("sidebar frame"), "{}", pty.screen_text());
    let before = pty.output().len();
    pty.send(b"\x1b[6~").unwrap(); // PageDown scrolls the help list
    assert!(wait_for_growth(&pty, before, TIMEOUT), "help did not scroll");
    pty.send(b"\x1b").unwrap(); // Esc closes help without quitting
    assert!(pty.wait_until_quiet(Duration::from_millis(100), TIMEOUT));
    assert!(!pty.screen_text().contains("Help — keys"), "{}", pty.screen_text());
    pty.send(QUIT).unwrap();
    let _ = pty.wait(TIMEOUT).unwrap().expect("child exited");
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();
}

#[test]
fn contextual_hints_help_panel_and_ctrl_a_toggles_analysis() {
    let snapshots = fixture("pty_controls_analysis", &["solved/0004"]);
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT));
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    let screen = pty.screen_text();
    for label in [
        "NOTES FOCUS",
        "type:edit notes",
        "^s:save & next",
        "?:help",
    ] {
        assert!(screen.contains(label), "missing contextual hint {label}:\n{screen}");
    }
    assert!(!screen.contains("^v"), "sidebar should not be collapsible:\n{screen}");
    assert!(!screen.contains("F1"), "F1 help hint should be gone:\n{screen}");

    // F1 no longer opens a help overlay or redraws.
    let before = pty.output().len();
    pty.send(b"\x1bOP").unwrap();
    assert!(pty.wait_until_quiet(Duration::from_millis(100), TIMEOUT));
    assert_eq!(pty.output().len(), before, "F1 should be ignored");

    pty.send(b"?").unwrap();
    assert!(pty.wait_for_screen("Help — keys & mouse", TIMEOUT), "{}", pty.screen_text());
    assert!(pty.screen_text().contains("L-drag") || pty.screen_text().contains("drag"), "{}", pty.screen_text());
    pty.send(b"\x1b").unwrap();
    assert!(pty.wait_until_quiet(Duration::from_millis(100), TIMEOUT));

    assert!(
        pty.wait_for_screen("LLM-generated analysis", TIMEOUT),
        "llm notes content should be visible in its pane by default:\n{}",
        pty.screen_text()
    );
    pty.send(b"\x01").unwrap(); // Ctrl+a collapses
    assert!(
        pty.wait_for_screen("LLM analysis collapsed", TIMEOUT),
        "^a did not collapse analysis:\n{}",
        pty.screen_text()
    );
    pty.send(b"\x01").unwrap(); // Ctrl+a expands again
    assert!(
        pty.wait_for_screen("LLM analysis expanded", TIMEOUT),
        "^a did not expand analysis:\n{}",
        pty.screen_text()
    );

    // Narrower terminal keeps the focus-aware hints readable without wrapping
    // into the old exhaustive controls block.
    pty.resize(80, 24).unwrap();
    assert!(pty.wait_for_screen("Snapshot 0004", TIMEOUT));
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), TIMEOUT));
    let narrow = pty.screen_text();
    for label in ["NOTES FOCUS", "^s:save & next", "?:help"] {
        assert!(narrow.contains(label), "80-col layout dropped hint {label}:\n{narrow}");
    }
    pty.send(QUIT).unwrap();
    let _ = pty.wait(TIMEOUT).unwrap().expect("child exited");
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();
}

#[test]
fn queue_overlay_keys_filter_search_and_close_through_pty() {
    let snapshots = fixture("pty_queue_keys", &["solved/0004", "solved/0005"]);
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT));
    assert!(pty.wait_until_quiet(Duration::from_millis(200), Duration::from_secs(30)));

    pty.send(b"\x0f").unwrap(); // ^o
    assert!(pty.wait_for_screen("Review queue", TIMEOUT));
    pty.send(b"f").unwrap();
    assert!(
        pty.wait_for_screen("Filter: review-needed", TIMEOUT),
        "f did not cycle filter:\n{}",
        pty.screen_text()
    );
    pty.send(b"\x1b").unwrap();
    assert!(pty.wait_for_screen("Snapshot 0004", TIMEOUT));

    pty.send(b"\x0f").unwrap(); // reopen, jump by number
    assert!(pty.wait_for_screen("Review queue", TIMEOUT));
    pty.send(b"/").unwrap();
    pty.send(b"5").unwrap();
    pty.send(b"\r").unwrap();
    assert!(
        pty.wait_for_screen("Snapshot 0005", TIMEOUT),
        "queue numeric jump did not open 0005:\n{}",
        pty.screen_text()
    );
    pty.send(QUIT).unwrap();
    let _ = pty.wait(TIMEOUT).unwrap().expect("child exited");
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();
}

#[test]
fn g_toggle_good_region_and_right_drag_pan_via_sgr_pty() {
    let snapshots = fixture("pty_regions_pan", &["solved/0004"]);
    let approval_path = snapshots.join("solved/0004/snapshot/approval.json");
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT));
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    pty.send(b"\x1b[<0;10;8M").unwrap();
    pty.send(b"\x1b[<32;20;12M").unwrap();
    pty.send(b"\x1b[<0;20;12m").unwrap();
    assert!(pty.wait_for_screen("1:B", TIMEOUT));

    // `g` toggles the new-region kind; plain drag on empty area creates good.
    pty.send(b"g").unwrap();
    pty.send(b"\x1b[<0;55;18M").unwrap();
    pty.send(b"\x1b[<32;70;22M").unwrap();
    pty.send(b"\x1b[<0;70;22m").unwrap();
    assert!(pty.wait_for_screen("2:G", TIMEOUT), "{}", pty.screen_text());

    // Right-drag motion (cb=34) pans the shared crop; Esc resets the pan.
    let before_pan = pty.output().len();
    pty.send(b"\x1b[<2;62;16M").unwrap();
    pty.send(b"\x1b[<34;54;10M").unwrap();
    pty.send(b"\x1b[<2;54;10m").unwrap();
    assert!(
        wait_for_growth(&pty, before_pan, TIMEOUT),
        "right-drag motion produced no redraw"
    );
    pty.send(b"\x1b").unwrap();
    assert!(
        pty.wait_for_screen("view pan reset", TIMEOUT),
        "Esc did not reset the pan:\n{}",
        pty.screen_text()
    );

    pty.send(SAVE).unwrap();
    assert!(pty.wait_for_screen("saved #0004", TIMEOUT), "{}", pty.screen_text());
    pty.send(QUIT).unwrap();
    let _ = pty.wait(TIMEOUT).unwrap().expect("child exited");
    let approval = std::fs::read_to_string(&approval_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();
    assert!(approval.contains("\"status\": \"bad\""), "{approval}");
    assert!(approval.contains("\"status\": \"good\""), "{approval}");
    assert!(approval.contains("\"number\": 1"), "{approval}");
    assert!(approval.contains("\"number\": 2"), "{approval}");
}

#[test]
fn quit_prompt_escape_stays_and_d_discards() {
    let snapshots = fixture("pty_quit_prompt", &["0022"]);
    let note_path = snapshots.join("0022/notes.md");
    let before = std::fs::read_to_string(&note_path).unwrap();
    let mut pty = spawn_review(&snapshots, Some("0022"));
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT));
    assert!(pty.wait_until_quiet(Duration::from_millis(200), Duration::from_secs(30)));

    pty.send(b"unsaved").unwrap();
    pty.send(QUIT).unwrap(); // quit -> prompt
    assert!(
        pty.wait_for_screen("Quit with unsaved edits", TIMEOUT),
        "dirty quit prompt missing:\n{}",
        pty.screen_text()
    );
    pty.send(b"\x1b").unwrap(); // stay
    assert!(
        pty.wait_for_screen("quit cancelled", TIMEOUT),
        "Esc did not stay/cancel quit:\n{}",
        pty.screen_text()
    );
    pty.send(QUIT).unwrap();
    assert!(pty.wait_for_screen("Quit with unsaved edits", TIMEOUT));
    pty.send(b"d").unwrap();
    let status = pty.wait(TIMEOUT).unwrap().expect("child exited");
    assert!(status.success());
    assert_eq!(std::fs::read_to_string(&note_path).unwrap(), before);
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();
}

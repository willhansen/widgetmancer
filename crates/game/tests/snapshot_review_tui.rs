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
/// Ctrl+S: save the note and stay; Ctrl+N: next; Ctrl+B: previous.
const SAVE: &[u8] = b"\x13";
const NEXT: &[u8] = b"\x0e";
const PREVIOUS: &[u8] = b"\x02";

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
    // 0022 is first: finish the note, save, and advance. 0027 is next:
    // save an empty note and advance past the end.
    pty.send(b" note").unwrap();
    pty.send(SAVE).unwrap();
    pty.send(NEXT).unwrap();
    pty.send(SAVE).unwrap();
    pty.send(NEXT).unwrap();
    let status = pty.wait(TIMEOUT).unwrap().expect("child exited");
    let out = pty.output_lossy();

    let noted = std::fs::read_to_string(&noted_path).unwrap();
    let skipped_after = std::fs::read_to_string(&skipped_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert!(out.contains(ALT_SCREEN_OFF), "did not leave the alternate screen");
    assert!(
        noted.contains("## Appended note (") && noted.contains("a note"),
        "0022 notes.md was not appended:\n{noted}"
    );
    assert_eq!(
        skipped_before, skipped_after,
        "0027 notes.md must be untouched for an empty note"
    );
    assert!(out.contains("snapshot 0022: appended"), "summary:\n{out}");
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
    pty.send(b"\x10").unwrap();
    let status = pty.wait(TIMEOUT).unwrap().expect("child exited");
    let out = pty.output_lossy();

    let noted = std::fs::read_to_string(&noted_path).unwrap();
    let untouched_after = std::fs::read_to_string(&untouched_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert!(noted.contains("looks good"));
    assert_eq!(untouched_before, untouched_after, "0022 must be untouched");
    assert!(out.contains("snapshot 0027: appended"), "summary:\n{out}");
}

/// Golden review opens with image focus; clicking the note editor must focus it
/// so typing and Backspace edit the note instead of triggering region delete.
#[test]
fn golden_review_typing_and_backspace_edit_the_note() {
    let snapshots = fixture("golden_typing", &["solved/0004"]);
    let note_path = snapshots.join("solved/0004/notes.md");
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT), "did not enter alt screen");
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    // Clicking the note editor focuses it (the golden view starts on the
    // image); type, backspace, then finish the note.
    pty.send(b"\x1b[<0;5;30M").unwrap();
    pty.send(b"\x1b[<0;5;30m").unwrap();
    pty.send(b"xy").unwrap();
    pty.send(b"\x7f").unwrap();
    pty.send(b"z").unwrap();
    pty.send(SAVE).unwrap();
    pty.send(b"\x10").unwrap();
    let status = pty.wait(Duration::from_secs(30)).unwrap().expect("child exited");
    let out = pty.output_lossy();
    let noted = std::fs::read_to_string(&note_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert!(noted.contains("xz"), "backspace did not remove the 'y':\n{noted}");
    assert!(!noted.contains("xyz"), "backspace was ignored:\n{noted}");
}

/// Golden review region creation through real mouse escape sequences: press,
/// drag, release creates a numbered region, and Ctrl+G persists it.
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
    // Confirm approval twice, then quit (approval clears dirty state).
    pty.send(b"\x07").unwrap();
    pty.send(b"\x07").unwrap();
    pty.send(b"\x10").unwrap();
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

/// Region metadata (note + optional link) is editable in the TUI, and the
/// approval prompt's `s` path approves and stays instead of advancing.
#[test]
fn golden_review_region_metadata_and_approve_stay() {
    let snapshots = fixture("golden_metadata", &["solved/0004"]);
    let approval_path = snapshots.join("solved/0004/snapshot/approval.json");
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT), "did not enter alt screen");
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    pty.send(b"\x1b[<0;10;8M").unwrap();
    pty.send(b"\x1b[<32;20;12M").unwrap();
    pty.send(b"\x1b[<0;20;12m").unwrap();
    pty.send(b"e").unwrap();
    pty.send(b"visible gap").unwrap();
    pty.send(b"\t").unwrap();
    pty.send(b"0042").unwrap();
    pty.send(SAVE).unwrap();
    pty.send(b"\x07").unwrap(); // open approval prompt
    pty.send(b"s").unwrap(); // approve & stay
    pty.send(b"\x10").unwrap(); // quit clean
    let status = pty.wait(Duration::from_secs(30)).unwrap().expect("child exited");
    let out = pty.output_lossy();
    let approval = std::fs::read_to_string(&approval_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert!(approval.contains("visible gap"), "note missing:\n{approval}");
    assert!(approval.contains("\"linked_snapshot\": \"0042\""), "link missing:\n{approval}");
}

/// Approve & next on the last fixture stays put, so an unsaved note is not
/// discarded before the reviewer has a chance to save it.
#[test]
fn approving_last_golden_keeps_unsaved_note_for_saving() {
    let snapshots = fixture("golden_last_note", &["solved/0004"]);
    let note_path = snapshots.join("solved/0004/notes.md");
    let before = std::fs::read_to_string(&note_path).unwrap();
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT), "did not enter alt screen");
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    pty.send(b"\t").unwrap(); // focus the note editor
    pty.send(b"keep me").unwrap();
    pty.send(b"\x07").unwrap(); // open approval prompt
    pty.send(b"\x07").unwrap(); // approve & next (stays on the last fixture)
    pty.send(SAVE).unwrap();
    pty.send(b"\x10").unwrap(); // quit clean
    let status = pty.wait(Duration::from_secs(30)).unwrap().expect("child exited");
    let out = pty.output_lossy();
    let after = std::fs::read_to_string(&note_path).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert_ne!(before, after, "unsaved note was discarded on the last fixture");
    assert!(after.contains("keep me"), "note missing:\n{after}");
}

/// Ctrl+B returns to the previous fixture in the queue, restoring that
/// fixture so subsequent region/approval work targets it.
#[test]
fn previous_returns_to_the_previous_golden() {
    let snapshots = fixture("golden_previous", &["solved/0004", "solved/0005"]);
    let approval_4 = snapshots.join("solved/0004/snapshot/approval.json");
    let approval_5 = snapshots.join("solved/0005/snapshot/approval.json");
    let before_5 = std::fs::read_to_string(&approval_5).unwrap();
    let mut pty = spawn_goldens(&snapshots);
    assert!(pty.wait_for(ALT_SCREEN_ON, TIMEOUT), "did not enter alt screen");
    assert!(wait_until_quiet(&pty, Duration::from_millis(200), Duration::from_secs(30)));

    pty.send(NEXT).unwrap();
    pty.send(PREVIOUS).unwrap();
    pty.send(b"\x1b[<0;10;8M").unwrap();
    pty.send(b"\x1b[<32;20;12M").unwrap();
    pty.send(b"\x1b[<0;20;12m").unwrap();
    pty.send(b"\x07").unwrap();
    pty.send(b"s").unwrap();
    pty.send(b"\x10").unwrap();
    let status = pty.wait(Duration::from_secs(30)).unwrap().expect("child exited");
    let out = pty.output_lossy();
    let after_4 = std::fs::read_to_string(&approval_4).unwrap();
    let after_5 = std::fs::read_to_string(&approval_5).unwrap();
    std::fs::remove_dir_all(snapshots.parent().unwrap()).ok();

    assert!(status.success(), "non-zero exit; output:\n{out}");
    assert!(after_4.contains("\"bounds\""), "0004 not approved:\n{after_4}");
    assert_eq!(before_5, after_5, "0005 must be untouched after returning to 0004");
}

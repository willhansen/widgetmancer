use super::*;
use super::harness::TestSession;
use termion::event::{Event, MouseButton, MouseEvent};
use game::review_ui::tint_glyph;
use terminal_rendering::{ScreenBufferSquare, WorldSquare};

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
        Action::None
    ));
    assert!(matches!(
        app.handle_event(Event::Key(Key::Ctrl('c'))),
        Action::Cancel
    ));
    let _ = std::fs::remove_dir_all(&dir);
}

fn dummy_view(dir: &Path, _solved: bool) -> SnapshotView {
    let glyphs = vec![vec![blank_glyph(); 2]; 2];
    SnapshotView {
        number: "0001".to_string(),
        snapshot_root: dir.to_path_buf(),
        kind: SnapshotKind::Game,
        in_memory: false,
        game_state_text: None,
        input_history_text: None,
        candidate: glyphs.clone(),
        after: glyphs,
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
    }
}

#[test]
fn approval_fields_report_unapproved_and_changed_approved_copy() {
    let dir = temp_dir("approval");
    let cell = |ch: char| {
        format!("\x1b[48;2;0;0;0m\x1b[38;2;255;255;255m{ch}\x1b[49m\x1b[39m\n")
    };
    std::fs::write(dir.join("screen.txt"), cell('A')).unwrap();
    let info = load_approval_info(&dir, &cell('A'), None).unwrap();
    assert!(matches!(info.state, ApprovalState::Unapproved));
    assert!(info.archived.is_none());

    debug::record_snapshot_approval(&dir, "tester", "ok").unwrap();
    std::fs::write(dir.join("screen.txt"), cell('B')).unwrap();
    let info = load_approval_info(&dir, &cell('B'), None).unwrap();
    assert!(matches!(&info.state, ApprovalState::ChangedSince));
    assert!(info.archived.is_some());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn put_pane_does_not_panic_when_layout_exceeds_pane_data() {
    let dir = temp_dir("pane_bounds");
    let app = ReviewApp::new(vec![dummy_view(&dir, false)]);
    let mut cells = CellGrid::new(80, 40);
    let mut pane = vec![vec![blank_glyph(); 1]; 1];
    let marker = Glyph::new('X', RGB8::new(255, 0, 0), RGB8::new(0, 0, 0));
    pane[0][0] = marker;
    app.put_pane(&mut cells, &pane, (0, 2), 4, 4, 80, 40);
    assert_eq!(cells.get(0, 2), Some(&marker));
    assert_ne!(cells.get(1, 2), Some(&marker));
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn golden_editor_typing_and_backspace_edit_the_note() {
    let dir = temp_dir("editor_backspace");
    let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
    assert_eq!(app.focus, Focus::Editor);
    app.term_width = 80;
    app.term_height = 24;
    let editor = app.notes_rect().expect("sidebar notes pane");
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
    assert_eq!(app.active.note.text(), "ac");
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
    let pane = build_overlay_pane(&source, &crop, &[region], true, None, 2, None);
    // Label is drawn on the row above the region's top-left (char x=2, y=0).
    assert_eq!(pane[2][0].character, '#');
    assert_eq!(pane[3][0].character, '1');
    assert_eq!(pane[2][0].bg_color, RGB8::new(170, 35, 35));
    // A drag preview is visible even when committed overlays are off.
    let preview = build_overlay_pane(
        &source,
        &crop,
        &[],
        false,
        None,
        1,
        Some([1, 1, 3, 2]),
    );
    assert_ne!(preview[2][1], blank_glyph());
    assert_eq!(preview[2][0].character, '#');
    assert_eq!(preview[3][0].character, '1');
}

#[test]
fn selected_region_has_no_frame_border() {
    let width = 8;
    let height = 5;
    let source = vec![vec![blank_glyph(); height]; width];
    let crop = Crop { x0: 0, x1: width, y0: 0, y1: height };
    let region = debug::GoldenRegion {
        number: 1,
        bounds: [1, 1, 3, 2],
        status: "bad".to_string(),
        note: None,
        linked_snapshot: None,
        reason: None,
    };
    let pane = build_overlay_pane(&source, &crop, &[region], true, Some(0), 2, None);
    for column in &pane {
        for glyph in column {
            assert!(
                !matches!(glyph.character, '─' | '│' | '┌' | '┐' | '└' | '┘'),
                "selected region must be tinted and labelled without a frame border: {}",
                glyph.character
            );
        }
    }
    assert_eq!(pane[2][0].character, '#');
    assert_eq!(pane[2][0].fg_color, review_ui::REGION_SELECTED_LABEL_FG);
    assert_eq!(pane[2][0].bg_color, review_ui::REGION_SELECTED_LABEL_BG);
}

#[test]
fn single_click_creates_1x1_when_image_is_focused_but_focus_click_does_not() {
    use termion::event::{Event, MouseButton, MouseEvent};
    let dir = temp_dir("single_click_region");
    let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
    app.views[0].golden_regions = Vec::new();
    app.term_width = 80;
    app.term_height = 24;
    app.focus = Focus::Editor;
    app.after_pane = Some(PaneGeometry {
        origin: (0, 2),
        crop: Crop { x0: 0, x1: 20, y0: 0, y1: 10 },
        width: 20,
        height: 10,
    });
    let (x, y) = ((2 * 2 + 1) as u16, (2 + 3) as u16);
    app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, x, y)));
    app.handle_event(Event::Mouse(MouseEvent::Release(x, y)));
    assert_eq!(app.focus, Focus::Image);
    assert!(app.views[0].golden_regions.is_empty(), "focus click must not create");

    app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, x, y)));
    app.handle_event(Event::Mouse(MouseEvent::Release(x, y)));
    assert_eq!(app.views[0].golden_regions.len(), 1);
    assert_eq!(app.views[0].golden_regions[0].bounds, [2, 2, 2, 2]);
    assert_eq!(app.views[0].golden_regions[0].number, 1);
    assert_eq!(app.active.selected_region, Some(0));
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn golden_mode_drag_creates_and_edits_regions() {
    use termion::event::{Event, MouseButton, MouseEvent};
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
    match app.gesture {
        Some(Gesture::Create { anchor, current, .. }) => {
            assert_eq!(anchor, (1, 1));
            assert_eq!(current, (3, 2));
        }
        other => panic!("expected creation gesture, got {other:?}"),
    }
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
    use termion::event::{Event, MouseButton, MouseEvent};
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
    let drag = |app: &mut ReviewApp, x0: i32, y0: i32, x1: i32, y1: i32| {
        let t = |sx: i32, sy: i32| ((2 * sx + 1) as u16, (sy + 3) as u16);
        let (tx0, ty0) = t(x0, y0);
        let (tx1, ty1) = t(x1, y1);
        app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, tx0, ty0)));
        app.handle_event(Event::Mouse(MouseEvent::Hold(tx1, ty1)));
        app.handle_event(Event::Mouse(MouseEvent::Release(tx1, ty1)));
    };
    for y in [1, 2, 3] {
        drag(&mut app, 1, y, 2, y);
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
    let term = |sx: i32, sy: i32| ((2 * sx + 1) as u16, (sy + 3) as u16);
    let (cx, cy) = term(1, 2);
    app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, cx, cy)));
    app.handle_event(Event::Mouse(MouseEvent::Release(cx, cy)));
    app.handle_event(Event::Key(Key::Char('x')));
    assert_eq!(
        app.views[0]
            .golden_regions
            .iter()
            .map(|r| r.number)
            .collect::<Vec<_>>(),
        vec![1, 3]
    );
    drag(&mut app, 3, 4, 4, 4);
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
    assert!(app.active.alternate_reference);
    app.handle_event(Event::Key(Key::Ctrl('r')));
    assert!(!app.active.alternate_reference);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn numeric_targets_strip_leading_zeros_in_flat_directory() {
    let base = temp_dir("resolve");
    for number in ["0053", "0030", "0044"] {
        let dir = base.join(number).join("snapshot");
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("game_state.json"), "{}").unwrap();
    }
    assert_eq!(
        resolve_snapshot_root("53", &base).unwrap(),
        base.join("0053").canonicalize().unwrap()
    );
    assert_eq!(
        resolve_snapshot_root("30", &base).unwrap(),
        base.join("0030").canonicalize().unwrap()
    );
    assert_eq!(
        resolve_snapshot_root("0044", &base).unwrap(),
        base.join("0044").canonicalize().unwrap()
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
fn fully_blank_snapshot_edges_are_trimmed_and_pan_stays_inside() {
    let blank = blank_glyph();
    let visible = Glyph::new('X', RGB8::new(250, 250, 250), RGB8::new(10, 20, 30));
    let mut buffer = vec![vec![blank; 10]; 20];
    for x in 4..8 {
        for y in 2..6 {
            buffer[x][y] = visible;
        }
    }
    let bounds = visible_frame_bounds(&[&buffer]);
    assert_eq!(bounds, Crop { x0: 4, x1: 8, y0: 2, y1: 6 });
    let base = window_crop_in(bounds, 4, 3, None);
    let (panned, _) = pan_crop_in(base, bounds, (1000, 1000));
    assert_eq!(panned.x1, bounds.x1, "pan clamped to trimmed right edge");
    assert_eq!(panned.y1, bounds.y1, "pan clamped to trimmed bottom edge");
    let (panned, _) = pan_crop_in(panned, bounds, (-1000, -1000));
    assert_eq!((panned.x0, panned.y0), (bounds.x0, bounds.y0));
}

#[test]
fn scroll_with_margin_only_scrolls_when_selection_nears_an_edge() {
    assert_eq!(scroll_with_margin(0, 0, 10, 5, 1), 0);
    assert_eq!(scroll_with_margin(3, 0, 10, 5, 1), 0, "middle rows do not scroll");
    assert_eq!(scroll_with_margin(4, 0, 10, 5, 1), 1);
    assert_eq!(scroll_with_margin(3, 1, 10, 5, 1), 1, "stays until near top edge");
    assert_eq!(scroll_with_margin(2, 1, 10, 5, 1), 1);
    assert_eq!(scroll_with_margin(1, 1, 10, 5, 1), 0);
    assert_eq!(scroll_with_margin(4, 0, 4, 5, 1), 0, "short list never scrolls");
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
    let pane = build_overlay_pane(&before, &crop, &[], true, None, 1, None);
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
    let pane = build_overlay_pane(&source, &crop, &regions, true, None, 2, None);
    assert_eq!(pane[0][0], blank_glyph(), "unmarked cell is untouched");
    assert_ne!(pane[2][1], blank_glyph(), "marked region cell is tinted");
}

#[test]
fn note_edit_replaces_the_human_description_directly() {
    let dir = temp_dir("note");
    std::fs::write(dir.join("notes.md"), "# Issue 0042\n\noriginal body\n").unwrap();
    let outcome = save_note(&dir, "0042", "  edited body  ").unwrap();
    let text = std::fs::read_to_string(dir.join("notes.md")).unwrap();
    std::fs::remove_dir_all(&dir).ok();
    assert_eq!(text, "  edited body\n");
    assert!(matches!(outcome, NoteOutcome::Saved { .. }));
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
fn note_save_creates_notes_file_when_absent() {
    let dir = temp_dir("absent");
    let outcome = save_note(&dir, "0042", "a real note").unwrap();
    let text = std::fs::read_to_string(dir.join("notes.md")).unwrap();
    std::fs::remove_dir_all(&dir).ok();
    assert_eq!(text, "a real note\n");
    assert!(matches!(outcome, NoteOutcome::Saved { .. }));
}

#[test]
fn loading_a_snapshot_puts_the_human_description_in_the_editor_at_the_end() {
    let dir = temp_dir("load_note");
    std::fs::write(dir.join("notes.md"), "# Issue 0001\n\noriginal\n").unwrap();
    let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
    app.term_width = 100;
    app.term_height = 30;
    assert_eq!(app.active.note.text(), "# Issue 0001\n\noriginal\n");
    assert!(!app.note_dirty(), "loaded description must start clean");
    app.handle_event(Event::Key(Key::Char('!')));
    assert_eq!(app.active.note.text(), "# Issue 0001\n\noriginal\n!");
    let outcome = save_note(&dir, "0001", &app.active.note.text()).unwrap();
    assert!(matches!(outcome, NoteOutcome::Saved { .. }));
    assert_eq!(
        std::fs::read_to_string(dir.join("notes.md")).unwrap(),
        "# Issue 0001\n\noriginal\n!\n"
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
    assert!(matches!(
        &info.state,
        ApprovalState::InvalidArchive { reason } if reason.contains("could not read")
    ));
    assert!(info.archived.is_none());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn invalid_archive_reason_is_surfaced_in_the_status_row() {
    let dir = temp_dir("invalid_status");
    let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
    app.term_width = 120;
    app.term_height = 30;
    app.current_mut().approval.state = ApprovalState::InvalidArchive {
        reason: "archived copy hash mismatch".to_string(),
    };
    app.dirty = true;
    let mut out = Vec::new();
    app.draw(&mut out).unwrap();
    let session = TestSession::new(app, 120, 30);
    assert!(
        session.screen_contains("invalid approval archive: archived copy hash mismatch"),
        "{}",
        session.screen_text()
    );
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
        state: ApprovalState::Approved,
        regions: Vec::new(),
        archived: Some(vec![vec![a; 2]; 2]),
        max_region_number: 0,
    };
    let mut app = ReviewApp::new_golden(vec![view]);
    app.term_width = 200;
    let primary = app.title();
    assert!(primary.contains("ref=approved"), "{primary}");
    assert_eq!(app.current_metrics().candidate_delta, Some(4));
    app.handle_event(Event::Key(Key::Ctrl('r')));
    let alternate = app.title();
    assert!(alternate.contains("ref=candidate"), "{alternate}");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn leaving_dirty_snapshot_requires_save_or_abandon() {
    let dir = temp_dir("dirty_guard");
    let mut app = ReviewApp::new(vec![dummy_view(&dir, false), dummy_view(&dir, false)]);
    app.handle_event(Event::Key(Key::Char('h')));
    app.handle_event(Event::Key(Key::Char('i')));
    assert!(app.note_dirty());
    assert!(matches!(
        app.handle_event(Event::Key(Key::Ctrl('n'))),
        Action::Redraw
    ));
    assert!(app.leave_prompt.is_some(), "dirty leave must prompt");
    assert_eq!(app.index, 0);
    // Esc stays on the dirty snapshot.
    app.handle_event(Event::Key(Key::Esc));
    assert!(app.leave_prompt.is_none());
    assert_eq!(app.index, 0);
    assert_eq!(app.active.note.text(), "hi");
    // d abandons and leaves.
    app.handle_event(Event::Key(Key::Ctrl('n')));
    assert!(matches!(
        app.handle_event(Event::Key(Key::Char('d'))),
        Action::Move(SnapshotMove::Next)
    ));
    app.advance();
    assert_eq!(app.index, 1);
    // Going back is clean and immediate.
    assert!(matches!(
        app.handle_event(Event::Key(Key::Ctrl('p'))),
        Action::Move(SnapshotMove::Previous)
    ));
    app.retreat();
    assert_eq!(app.active.note.text(), "");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn dirty_jump_click_and_keep_prompt_then_abandon_leaves() {
    let dir = temp_dir("dirty_jump");
    let mut app = ReviewApp::new(vec![dummy_view(&dir, false), dummy_view(&dir, false)]);
    app.handle_event(Event::Key(Key::Char('x')));
    app.jump_to(1);
    assert_eq!(app.index, 0);
    assert_eq!(app.leave_prompt, Some(LeaveTarget::Move(SnapshotMove::Jump(1))));
    app.handle_event(Event::Key(Key::Char('d')));
    assert_eq!(app.index, 1);
    assert!(app.leave_prompt.is_none());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn ctrl_s_requests_save_and_next() {
    let dir = temp_dir("save_next_key");
    let mut app = ReviewApp::new(vec![dummy_view(&dir, false), dummy_view(&dir, false)]);
    app.handle_event(Event::Key(Key::Char('n')));
    assert!(matches!(
        app.handle_event(Event::Key(Key::Ctrl('s'))),
        Action::SaveAndNext
    ));
    let _ = std::fs::remove_dir_all(&dir);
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
    let label_row = (0..app.term_height)
        .find(|&y| {
            (0..80)
                .map(|x| app.last.get(x, y).map(|g| g.character).unwrap_or(' '))
                .collect::<String>()
                .starts_with("current")
        })
        .unwrap_or_else(|| panic!("stacked pane label was overwritten:\n{}", (0..app.term_height).map(|y| (0..80).map(|x| app.last.get(x,y).map(|g| g.character).unwrap_or(' ')).collect::<String>()).collect::<Vec<_>>().join("\n")));
    let _ = label_row;
    let _ = std::fs::remove_dir_all(&dir);
}
#[test]
fn clicking_image_focuses_it_in_open_mode_and_solved_target_supports_regions() {
    use termion::event::{Event, MouseButton, MouseEvent};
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
    solved.active.selected_region = Some(0);
    solved.focus = Focus::Image;
    solved.handle_event(Event::Key(Key::Char('x')));
    assert!(solved.views[0].golden_regions.is_empty());
    let _ = std::fs::remove_dir_all(&dir);
}
#[test]
fn draw_does_not_emit_out_of_bounds_cells_on_tiny_terminal() {
    let dir = temp_dir("tiny_terminal");
    let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
    app.term_width = 10;
    app.term_height = 3;
    app.dirty = true;
    let mut out = Vec::new();
    app.draw(&mut out).unwrap();
    assert_eq!(app.last.width(), app.term_width);
    assert_eq!(app.last.height(), app.term_height);
    assert!(
        app.last
            .iter()
            .all(|(x, y, _)| x < app.term_width && y < app.term_height),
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
fn queue_pane_navigation_browses_snapshots_and_follows_scroll() {
    let dir = temp_dir("queue_browse");
    let views: Vec<SnapshotView> = (0..12)
        .map(|i| {
            let mut view = dummy_view(&dir, false);
            view.number = format!("{:04}", i + 1);
            view
        })
        .collect();
    let mut app = ReviewApp::new(views);
    app.term_width = 120;
    app.term_height = 20;
    app.focus = Focus::Queue;

    app.handle_event(Event::Key(Key::Char('j')));
    assert_eq!(app.index, 1);
    app.handle_event(Event::Key(Key::Down));
    assert_eq!(app.index, 2);
    app.handle_event(Event::Key(Key::Char('k')));
    assert_eq!(app.index, 1);
    app.handle_event(Event::Key(Key::Right));
    assert_eq!(app.index, 2);
    app.handle_event(Event::Key(Key::Left));
    assert_eq!(app.index, 1);

    let rect = app.sidebar_pane_rect(Focus::Queue).expect("queue pane");
    app.handle_event(InputEvent::Mouse(MouseInput {
        kind: MouseKind::WheelDown,
        button: Some(MouseButton::WheelDown),
        x: rect.x + 2,
        y: rect.y + 2,
        modifiers: Default::default(),
    }));
    assert_eq!(app.index, 2);

    for _ in 0..10 {
        app.handle_event(Event::Key(Key::Char('j')));
    }
    assert_eq!(app.index, 11);
    let visible_rows = app
        .sidebar_pane_rect(Focus::Queue)
        .unwrap()
        .inner()
        .height
        .max(1) as usize;
    assert!(app.queue_scroll > 0, "queue should scroll to follow current");
    assert!(app.index >= app.queue_scroll);
    assert!(app.index < app.queue_scroll + visible_rows);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn saving_changed_candidate_preserves_approval_until_explicit_approve() {
    let dir = temp_dir("candidate_approval");
    let snapshot_dir = dir.join("snapshot");
    std::fs::create_dir_all(&snapshot_dir).unwrap();
    let old = Glyph::new('A', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
    let new = Glyph::new('B', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
    let old_text = serialize_screen_buffer(&vec![vec![old; 2]; 2]);
    let new_text = serialize_screen_buffer(&vec![vec![new; 2]; 2]);
    std::fs::write(snapshot_dir.join("screen.txt"), &old_text).unwrap();
    debug::record_snapshot_approval(&snapshot_dir, "will", "good").unwrap();
    let old_hash = debug::golden_screen_hash(&old_text);
    let new_hash = debug::golden_screen_hash(&new_text);

    let mut view = dummy_view(&dir, false);
    view.kind = SnapshotKind::Game;
    view.candidate = vec![vec![old; 2]; 2];
    view.after = vec![vec![new; 2]; 2];
    view.approval = load_approval_info(&snapshot_dir, &old_text, Some((2, 2))).unwrap();
    let bad_region = debug::GoldenRegion {
        number: 1,
        bounds: [0, 0, 1, 1],
        status: "bad".to_string(),
        note: None,
        linked_snapshot: None,
        reason: None,
    };
    view.golden_regions = vec![bad_region.clone()];
    view.golden_regions_baseline = Vec::new();
    view.next_golden_region_number = 2;
    let mut app = ReviewApp::new(vec![view]);
    app.base_dir = Some(dir.clone());

    app.save_current_snapshot().unwrap();
    assert_eq!(
        std::fs::read_to_string(snapshot_dir.join("screen.txt")).unwrap(),
        new_text,
        "candidate render is preserved"
    );
    let manifest = std::fs::read_to_string(snapshot_dir.join("approval.json")).unwrap();
    assert!(manifest.contains(&old_hash), "old approval remains official: {manifest}");
    assert!(!manifest.contains(&new_hash), "save must not approve the changed render");
    assert!(matches!(app.current().approval.state, ApprovalState::ChangedSince));
    let review = std::fs::read_to_string(snapshot_dir.join("review.json")).unwrap();
    assert!(review.contains("\"status\": \"bad\""), "draft regions saved: {review}");

    app.approve_current_render();
    assert!(matches!(app.current().approval.state, ApprovalState::Approved));
    let manifest = std::fs::read_to_string(snapshot_dir.join("approval.json")).unwrap();
    assert!(manifest.contains(&new_hash), "explicit approval promotes new render: {manifest}");
    assert!(manifest.contains(&old_hash), "old approval remains in history: {manifest}");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn new_snapshot_without_approval_is_auto_approved_on_save() {
    let dir = temp_dir("auto_approve_new");
    let snapshot_dir = dir.join("snapshot");
    std::fs::create_dir_all(&snapshot_dir).unwrap();
    let glyph = Glyph::new('A', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
    let text = serialize_screen_buffer(&vec![vec![glyph; 2]; 2]);
    std::fs::write(snapshot_dir.join("screen.txt"), &text).unwrap();
    let mut view = dummy_view(&dir, false);
    view.candidate = vec![vec![glyph; 2]; 2];
    view.after = view.candidate.clone();
    let mut app = ReviewApp::new(vec![view]);
    app.base_dir = Some(dir.clone());
    app.save_current_snapshot().unwrap();
    assert!(matches!(app.current().approval.state, ApprovalState::Approved));
    assert!(snapshot_dir.join("approved").exists());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn ctrl_k_copies_notes_and_regions_into_new_snapshot() {
    let dir = temp_dir("fork_copies_annotations");
    let mut view = dummy_view(&dir, false);
    view.game_state_text = Some("{}".to_string());
    let mut app = ReviewApp::new(vec![view]);
    app.base_dir = Some(dir.clone());
    app.active.note = TextBuffer::from_text("copied note");
    app.active.note_baseline = "copied note".to_string();
    app.views[0].golden_regions.push(debug::GoldenRegion {
        number: 1,
        bounds: [1, 1, 2, 2],
        status: "bad".to_string(),
        note: None,
        linked_snapshot: None,
        reason: None,
    });
    app.views[0].golden_regions_baseline = app.views[0].golden_regions.clone();
    app.views[0].next_golden_region_number = 2;
    app.handle_event(Event::Key(Key::Ctrl('k')));
    assert_eq!(app.views.len(), 2);
    assert!(app.current().in_memory);
    assert_eq!(app.active.note.text(), "copied note");
    assert_eq!(app.current().golden_regions.len(), 1);
    assert_eq!(app.current().next_golden_region_number, 2);
    assert!(!matches!(app.current().approval.state, ApprovalState::Approved));
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn ctrl_z_undoes_bursts_of_typing_and_region_actions() {
    let dir = temp_dir("undo_ctrl_z");
    let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
    app.term_width = 100;
    app.term_height = 30;
    assert_eq!(app.focus, Focus::Editor);
    for ch in "abc".chars() {
        app.handle_event(Event::Key(Key::Char(ch)));
    }
    assert_eq!(app.active.note.text(), "abc");
    app.handle_event(Event::Key(Key::Ctrl('z')));
    assert_eq!(app.active.note.text(), "", "one-second typing burst undoes as one unit");

    for ch in "d".chars() {
        app.handle_event(Event::Key(Key::Char(ch)));
    }
    app.last_note_undo = Some(Instant::now() - Duration::from_secs(2));
    app.handle_event(Event::Key(Key::Char('e')));
    assert_eq!(app.active.note.text(), "de");
    app.handle_event(Event::Key(Key::Ctrl('z')));
    assert_eq!(app.active.note.text(), "d", "a new burst after >1s undoes separately");

    // Interleave a region delete: Ctrl-Z undoes the most recent action LIFO.
    app.views[0].golden_regions.push(debug::GoldenRegion {
        number: 1,
        bounds: [1, 1, 2, 2],
        status: "bad".to_string(),
        note: None,
        linked_snapshot: None,
        reason: None,
    });
    app.focus = Focus::Image;
    app.active.selected_region = Some(0);
    app.handle_event(Event::Key(Key::Char('x')));
    assert!(app.views[0].golden_regions.is_empty());
    app.focus = Focus::Editor;
    app.handle_event(Event::Key(Key::Char('f')));
    app.handle_event(Event::Key(Key::Ctrl('z')));
    assert_eq!(app.active.note.text(), "d");
    app.handle_event(Event::Key(Key::Ctrl('z')));
    assert_eq!(app.views[0].golden_regions.len(), 1, "region delete is undoable");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn ctrl_z_undoes_save_restoring_files_and_pre_save_draft() {
    let base = temp_dir("undo_save");
    let root = base.join("0001");
    let snapshot_dir = root.join("snapshot");
    std::fs::create_dir_all(&snapshot_dir).unwrap();
    std::fs::write(root.join("notes.md"), "# old\n").unwrap();
    let old_glyph = Glyph::new('A', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
    let new_glyph = Glyph::new('B', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
    let old_buf = vec![vec![old_glyph; 2]; 2];
    let new_buf = vec![vec![new_glyph; 2]; 2];
    let old_text = serialize_screen_buffer(&old_buf);
    let new_text = serialize_screen_buffer(&new_buf);
    std::fs::write(snapshot_dir.join("screen.txt"), &old_text).unwrap();
    let old_review = "{\"kind\":\"self_snapshot\",\"max_region_number\":1,\"regions\":[]}\n";
    std::fs::write(snapshot_dir.join("review.json"), old_review).unwrap();
    let region = debug::GoldenRegion {
        number: 1,
        bounds: [0, 0, 1, 1],
        status: "bad".to_string(),
        note: None,
        linked_snapshot: None,
        reason: None,
    };
    let mut view = dummy_view(&root, false);
    view.number = "0001".to_string();
    view.kind = SnapshotKind::SelfSnapshot;
    view.candidate = old_buf;
    view.after = new_buf;
    view.golden_regions = vec![region.clone()];
    view.golden_regions_baseline = Vec::new();
    view.next_golden_region_number = 2;
    let mut app = ReviewApp::new_golden(vec![view]);
    app.base_dir = Some(base.clone());
    let mut session = TestSession::new(app, 100, 30);
    for ch in " added".chars() {
        session.key_char(ch);
    }
    let draft_note = session.app.active.note.text();
    assert!(session.app.note_dirty());
    let (_, exit) = session.key_ctrl('s');
    assert!(!exit);
    assert_eq!(
        std::fs::read_to_string(root.join("notes.md")).unwrap(),
        "# old\n added\n"
    );
    assert_eq!(
        std::fs::read_to_string(snapshot_dir.join("screen.txt")).unwrap(),
        new_text
    );
    assert!(std::fs::read_to_string(snapshot_dir.join("review.json"))
        .unwrap()
        .contains("\"bounds\": ["));

    session.key_ctrl('z');
    assert_eq!(std::fs::read_to_string(root.join("notes.md")).unwrap(), "# old\n");
    assert_eq!(
        std::fs::read_to_string(snapshot_dir.join("screen.txt")).unwrap(),
        old_text
    );
    assert_eq!(
        std::fs::read_to_string(snapshot_dir.join("review.json")).unwrap(),
        old_review
    );
    assert_eq!(session.app.active.note.text(), draft_note);
    assert!(session.app.note_dirty(), "pre-save draft note is restored");
    assert!(session.app.regions_dirty(), "pre-save region draft is restored");
    assert_eq!(session.app.current().golden_regions, vec![region]);
    assert!(session.screen_contains("undid save of #0001"), "{}", session.screen_text());
    let _ = std::fs::remove_dir_all(&base);
}

#[test]
fn approval_prompt_requires_confirmation_and_can_cancel() {
    let dir = temp_dir("approve_prompt");
    let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
    app.term_width = 100;
    app.term_height = 30;
    app.handle_event(Event::Key(Key::Ctrl('a')));
    assert!(app.approve_prompt, "approval must ask for confirmation");
    app.handle_event(Event::Key(Key::Char('n')));
    assert!(!app.approve_prompt);
    assert_eq!(app.message.as_deref(), Some("approval cancelled"));

    app.handle_event(Event::Key(Key::Ctrl('a')));
    assert!(app.approve_prompt);
    app.handle_event(Event::Key(Key::Esc));
    assert!(!app.approve_prompt);

    app.handle_event(Event::Key(Key::Ctrl('a')));
    assert!(app.approve_prompt);
    app.handle_event(Event::Key(Key::Ctrl('c')));
    assert!(!app.approve_prompt, "^c cancels the approval prompt");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn approval_undo_is_per_snapshot_and_survives_switching() {
    let base = temp_dir("undo_approval_switch");
    let root1 = base.join("0001");
    let snapshot1 = root1.join("snapshot");
    std::fs::create_dir_all(&snapshot1).unwrap();
    let old_glyph = Glyph::new('A', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
    let new_glyph = Glyph::new('B', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
    let old_buf = vec![vec![old_glyph; 2]; 2];
    let new_buf = vec![vec![new_glyph; 2]; 2];
    let old_text = serialize_screen_buffer(&old_buf);
    let new_hash = debug::golden_screen_hash(&serialize_screen_buffer(&new_buf));
    std::fs::write(snapshot1.join("screen.txt"), &old_text).unwrap();
    debug::record_snapshot_approval(&snapshot1, "tester", "old").unwrap();
    let old_manifest = std::fs::read_to_string(snapshot1.join("approval.json")).unwrap();
    let new_archive = snapshot1
        .join("approved")
        .join(format!("screen-{new_hash}.txt"));

    let mut view1 = dummy_view(&root1, true);
    view1.number = "0001".to_string();
    view1.kind = SnapshotKind::Game;
    view1.candidate = old_buf.clone();
    view1.after = new_buf.clone();
    view1.approval = load_approval_info(&snapshot1, &old_text, Some((2, 2))).unwrap();
    view1.golden_regions = view1.approval.regions.clone();
    view1.golden_regions_baseline = view1.golden_regions.clone();
    let root2 = base.join("0002");
    std::fs::create_dir_all(root2.join("snapshot")).unwrap();
    let mut view2 = dummy_view(&root2, true);
    view2.number = "0002".to_string();
    let mut app = ReviewApp::new_golden(vec![view1, view2]);
    app.base_dir = Some(base.clone());

    app.handle_event(Event::Key(Key::Ctrl('a')));
    assert!(app.approve_prompt, "approval asks for confirmation");
    app.handle_event(Event::Key(Key::Char('y')));
    assert!(matches!(app.current().approval.state, ApprovalState::Approved));
    assert!(new_archive.exists());
    assert_ne!(
        std::fs::read_to_string(snapshot1.join("approval.json")).unwrap(),
        old_manifest
    );

    let (_, exit) = app.process_event(Event::Key(Key::Ctrl('n')));
    assert!(!exit);
    assert_eq!(app.index, 1);
    app.handle_event(Event::Key(Key::Ctrl('z')));
    assert_eq!(app.index, 1, "undo stays on a snapshot with an empty stack");
    assert_eq!(app.message.as_deref(), Some("nothing to undo"));
    assert_ne!(
        std::fs::read_to_string(snapshot1.join("approval.json")).unwrap(),
        old_manifest,
        "the previous snapshot's approval is not undone from another snapshot"
    );
    assert!(new_archive.exists());

    let (_, exit) = app.process_event(Event::Key(Key::Ctrl('p')));
    assert!(!exit);
    assert_eq!(app.index, 0);
    app.handle_event(Event::Key(Key::Ctrl('z')));

    assert_eq!(
        std::fs::read_to_string(snapshot1.join("approval.json")).unwrap(),
        old_manifest
    );
    assert_eq!(
        std::fs::read_to_string(snapshot1.join("screen.txt")).unwrap(),
        old_text
    );
    assert!(!new_archive.exists(), "new archive copy is removed on undo");
    assert!(matches!(app.current().approval.state, ApprovalState::Approved));
    assert_eq!(app.current().approval.archived.as_ref(), Some(&old_buf));
    assert_eq!(app.message.as_deref(), Some("undid approval of #0001"));
    let _ = std::fs::remove_dir_all(&base);
}

#[test]
fn new_snapshot_save_is_not_undoable() {
    let base = temp_dir("undo_new_snapshot");
    let root = base.join("0009");
    let mut view = dummy_view(&root, false);
    view.number = "0009".to_string();
    view.kind = SnapshotKind::SelfSnapshot;
    view.in_memory = true;
    let glyph = Glyph::new('A', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
    view.candidate = vec![vec![glyph; 2]; 2];
    view.after = view.candidate.clone();
    let mut app = ReviewApp::new(vec![view]);
    app.base_dir = Some(base.clone());
    app.active.note = TextBuffer::from_text("draft");
    app.active.note_baseline.clear();
    app.views[0]
        .undo_stack
        .push(UndoAction::Note(TextBuffer::new()));

    app.save_current_snapshot().unwrap();
    assert!(root.exists());
    assert!(!app.current().in_memory);
    assert!(
        app.current().undo_stack.is_empty(),
        "creating the snapshot clears its draft history"
    );
    app.handle_event(Event::Key(Key::Ctrl('z')));
    assert!(root.exists(), "undo must not remove a created snapshot");
    assert!(!app.current().in_memory);
    assert_eq!(app.message.as_deref(), Some("nothing to undo"));
    let _ = std::fs::remove_dir_all(&base);
}

#[test]
fn cli_filter_parses_and_filters_queue() {
    let golden = match parse_args(&[
        "goldens".to_string(),
        "--filter".to_string(),
        "review-needed".to_string(),
    ])
    .unwrap()
    {
        ParsedCli::Review(options) => options,
        ParsedCli::Help => panic!("expected review options"),
    };
    assert_eq!(golden.filter, QueueFilter::ReviewNeeded);
    assert!(parse_args(&["--filter".to_string(), "bogus".to_string()]).is_err());
    for (label, filter) in [
        ("all", QueueFilter::All),
        ("review-needed", QueueFilter::ReviewNeeded),
        ("dirty", QueueFilter::Dirty),
        ("approved", QueueFilter::Approved),
    ] {
        assert_eq!(QueueFilter::parse(label), Some(filter));
    }
}

#[test]
fn sidebar_scroll_clamps_to_available_lines() {
    let dir = temp_dir("scroll_clamp");
    let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
    app.term_width = 100;
    app.term_height = 30;
    app.current_mut().analysis = (0..100)
        .map(|line| format!("llm line {line}"))
        .collect::<Vec<_>>()
        .join("\n");
    for _ in 0..50 {
        app.scroll_pane(Focus::Llm, 5);
    }
    assert!(app.active.llm_scroll > 0);
    let before = app.active.llm_scroll;
    app.scroll_pane(Focus::Llm, -1000);
    assert_eq!(app.active.llm_scroll, 0);
    assert!(before > 0);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn saved_state_tracks_current_fixture_by_identity() {
    let dir = temp_dir("state_identity");
    let path = dir.join("state.json");
    let mut first = dummy_view(&dir, true);
    first.number = "0002".to_string();
    let mut second = dummy_view(&dir, true);
    second.number = "0003".to_string();
    let mut app = ReviewApp::new_golden(vec![first, second]);
    app.state_path = Some(path.clone());
    app.index = 1;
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
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn contextual_hints_are_focus_aware_and_help_lists_everything() {
    let dir = temp_dir("controls_text");
    let mut app = ReviewApp::new(vec![dummy_view(&dir, true)]);
    for width in [80u16, 120, 200] {
        app.term_width = width;
        app.focus = Focus::Image;
        let lines = app.hint_lines();
        let joined = lines.join("\n");
        for label in [
            "IMAGE FOCUS",
            "L-click/drag:new/move/resize",
            "R-drag:pan",
            "^s:save & next",
            "?:help",
        ] {
            assert!(joined.contains(label), "width {width} omitted {label}:\n{joined}");
        }
        assert!(!joined.contains("F1"));
        assert!(lines.iter().all(|line| line.chars().count() <= width as usize));
    }
    app.term_width = 120;
    app.focus = Focus::Editor;
    let editor = app.hint_lines().join("\n");
    assert!(editor.contains("NOTES FOCUS"));
    assert!(editor.contains("type:edit notes"));
    let help = keymap::help_lines().join("\n");
    assert!(help.contains("drag"));
    assert!(help.contains("sidebar frame"));
    assert!(help.contains("?"));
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
    app.active.selected_region = Some(0);
    app.advance();
    assert_eq!(app.index, 1);
    assert_eq!(app.active.selected_region, None);
    app.retreat();
    assert_eq!(app.index, 0);
    assert_eq!(
        app.active.selected_region,
        Some(0),
        "returning to a fixture must restore its selected region"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn discard_all_edits_reverts_inactive_notes_and_regions() {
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
    let mut app = ReviewApp::new_golden(vec![first, second]);
    app.index = 1;
    app.sessions[1].note_baseline = "saved note".to_string();
    app.active.note = TextBuffer::from_text("stale draft");
    app.active.note_baseline = "saved note".to_string();
    app.index = 0;
    app.discard_all_edits();
    assert_eq!(app.sessions[1].note.text(), "saved note");
    assert!(app.views[1].golden_regions.is_empty());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn shrinking_llm_analysis_clamps_scroll() {
    let dir = temp_dir("scroll_refresh");
    let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
    app.term_width = 100;
    app.term_height = 30;
    app.current_mut().analysis = (0..100)
        .map(|line| format!("line {line}"))
        .collect::<Vec<_>>()
        .join("\n");
    app.scroll_pane(Focus::Llm, 1000);
    assert!(app.active.llm_scroll > 0);
    app.current_mut().analysis = "short".to_string();
    app.clamp_sidebar_scrolls();
    assert_eq!(app.active.llm_scroll, 0);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn regions_are_numbered_in_drag_order_and_survive_normalization() {
    use termion::event::MouseButton;
    let dir = temp_dir("region_numbering");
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
    let drag = |app: &mut ReviewApp, x0: i32, y0: i32, x1: i32, y1: i32| {
        let t = |sx: i32, sy: i32| ((2 * sx + 1) as u16, (sy + 3) as u16);
        let (tx0, ty0) = t(x0, y0);
        let (tx1, ty1) = t(x1, y1);
        app.handle_event(InputEvent::Mouse(MouseInput {
            kind: MouseKind::Press,
            button: Some(MouseButton::Left),
            x: tx0,
            y: ty0,
            modifiers: Default::default(),
        }));
        app.handle_event(InputEvent::Mouse(MouseInput {
            kind: MouseKind::Hold,
            button: Some(MouseButton::Left),
            x: tx1,
            y: ty1,
            modifiers: Default::default(),
        }));
        app.handle_event(InputEvent::Mouse(MouseInput {
            kind: MouseKind::Release,
            button: Some(MouseButton::Left),
            x: tx1,
            y: ty1,
            modifiers: Default::default(),
        }));
    };
    app.focus = Focus::Image;
    drag(&mut app, 6, 6, 7, 7);
    drag(&mut app, 1, 1, 3, 3);
    drag(&mut app, 4, 4, 2, 2);
    assert_eq!(app.views[0].golden_regions.len(), 3);
    assert_eq!(
        app.views[0]
            .golden_regions
            .iter()
            .map(|r| (r.number, r.status.as_str()))
            .collect::<Vec<_>>(),
        vec![(1, "bad"), (2, "bad"), (3, "bad")]
    );
    normalize_regions(&mut app.views[0].golden_regions);
    assert_eq!(app.views[0].golden_regions.len(), 3);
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
fn middle_click_deletes_overlapping_region_and_undo_restores_it() {
    use termion::event::{Event, MouseButton, MouseEvent};
    let dir = temp_dir("region_undo");
    let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
    app.term_width = 80;
    app.term_height = 24;
    app.after_pane = Some(PaneGeometry {
        origin: (0, 2),
        crop: Crop { x0: 0, x1: 20, y0: 0, y1: 10 },
        width: 20,
        height: 10,
    });
    let drag = |app: &mut ReviewApp, x0: i32, y0: i32, x1: i32, y1: i32| {
        let t = |sx: i32, sy: i32| ((2 * sx + 1) as u16, (sy + 3) as u16);
        let (tx0, ty0) = t(x0, y0);
        let (tx1, ty1) = t(x1, y1);
        app.handle_event(InputEvent::Mouse(MouseInput { kind: MouseKind::Press, button: Some(MouseButton::Left), x: tx0, y: ty0, modifiers: Default::default() }));
        app.handle_event(InputEvent::Mouse(MouseInput { kind: MouseKind::Hold, button: Some(MouseButton::Left), x: tx1, y: ty1, modifiers: Default::default() }));
        app.handle_event(InputEvent::Mouse(MouseInput { kind: MouseKind::Release, button: Some(MouseButton::Left), x: tx1, y: ty1, modifiers: Default::default() }));
    };
    drag(&mut app, 1, 1, 3, 3);
    drag(&mut app, 4, 4, 2, 2);
    assert_eq!(app.views[0].golden_regions.len(), 2);
    // Middle click removes the latest region containing the pointer.
    let tx = 2 * 2 + 1;
    let ty = 2 + 3;
    app.handle_event(Event::Mouse(MouseEvent::Press(
        MouseButton::Middle,
        tx,
        ty,
    )));
    assert_eq!(app.views[0].golden_regions.len(), 1);
    assert_eq!(app.views[0].golden_regions[0].number, 1);
    // Undo restores the removed region.
    app.handle_event(Event::Key(Key::Ctrl('z')));
    assert_eq!(app.views[0].golden_regions.len(), 2);
    assert_eq!(app.views[0].golden_regions[1].number, 2);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn ctrl_d_clears_in_memory_draft_edits() {
    let dir = temp_dir("clear_draft");
    let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
    app.handle_event(Event::Key(Key::Char('n')));
    assert!(app.note_dirty());
    app.handle_event(Event::Key(Key::Ctrl('d')));
    assert_eq!(app.active.note.text(), "");
    assert!(!app.note_dirty());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn overlapping_region_can_be_moved_resized_and_deleted() {
    use termion::event::{Event, MouseButton, MouseEvent};
    let dir = temp_dir("region_drag");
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
            number: 2,
            bounds: [2, 2, 4, 4],
            status: "bad".to_string(),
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
    // Click center of inner region (3,3) and drag +1 right -> move to [3,2,5,4].
    let (x, y) = term(3, 3);
    app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, x, y)));
    let (hx, hy) = term(4, 3);
    app.handle_event(Event::Mouse(MouseEvent::Hold(hx, hy)));
    app.handle_event(Event::Mouse(MouseEvent::Release(hx, hy)));
    assert_eq!(app.views[0].golden_regions[1].bounds, [3, 2, 5, 4]);
    // Drag right border x=5 at y=3 out to x=6 -> resize to [3,2,6,4].
    let (bx, by) = term(5, 3);
    app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, bx, by)));
    let (rx, ry) = term(6, 3);
    app.handle_event(Event::Mouse(MouseEvent::Hold(rx, ry)));
    app.handle_event(Event::Mouse(MouseEvent::Release(rx, ry)));
    assert_eq!(app.views[0].golden_regions[1].bounds, [3, 2, 6, 4]);
    // x deletes the selected region, leaving the outer one.
    app.handle_event(Event::Key(Key::Char('x')));
    assert_eq!(app.views[0].golden_regions.len(), 1);
    assert_eq!(app.views[0].golden_regions[0].number, 1);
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
fn quit_guards_current_dirty_edits() {
    let dir = temp_dir("quit_dirty");
    let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
    app.active.note.insert_char('x');
    assert!(matches!(
        app.handle_event(Event::Key(Key::Ctrl('c'))),
        Action::Redraw
    ));
    assert!(app.quit_prompt);
    // Esc stays; d discards and quits.
    assert!(matches!(
        app.handle_event(Event::Key(Key::Esc)),
        Action::Redraw
    ));
    assert!(!app.quit_prompt);
    app.handle_event(Event::Key(Key::Ctrl('c')));
    assert!(app.quit_prompt);
    assert!(matches!(
        app.handle_event(Event::Key(Key::Char('d'))),
        Action::Cancel
    ));
    assert!(app.active.note.text().is_empty());
    let _ = std::fs::remove_dir_all(&dir);
}

fn cell_text(ch: char) -> String {
    format!("\x1b[48;2;0;0;0m\x1b[38;2;255;255;255m{ch}\x1b[49m\x1b[39m\n")
}

#[test]
fn title_and_regions_pane_distinguish_flag_from_archive_approval_and_list_regions() {
    let dir = temp_dir("document_labels");
    let mut view = dummy_view(&dir, true);
    view.approval = ApprovalInfo {
        state: ApprovalState::Approved,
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
            number: 2,
            bounds: [1, 1, 1, 1],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        },
    ];
    refresh_view_document(&mut view);
    let app = ReviewApp::new_golden(vec![view]);
    let session = TestSession::new(app, 120, 34);
    let screen = session.screen_text();
    assert!(screen.contains(REGIONS_TABLE_HEADER), "{screen}");
    let first_row = format!("{:<2} {:>3} {:>3} {:>3} {:>3}", "#1", 1, 1, 2, 2);
    assert!(screen.contains(&first_row), "{screen}");
    assert!(!screen.contains("note: gap"), "legacy metadata is ignored: {screen}");
    let second_row = format!("{:<2} {:>3} {:>3} {:>3} {:>3}", "#2", 1, 1, 1, 1);
    assert!(screen.contains(&second_row), "{screen}");
    assert!(screen.contains(QUEUE_TABLE_HEADER), "{screen}");
    assert!(screen.contains("ref=approved"), "{screen}");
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
    assert_eq!(app.leave_prompt, Some(LeaveTarget::Move(SnapshotMove::Next)));
    assert_eq!(app.active.note.text(), "x");
    app.handle_event(Event::Key(Key::Esc));
    assert!(app.leave_prompt.is_none());
    assert_eq!(app.active.note.text(), "x");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn leave_prompt_save_writes_note_and_continues() {
    let base = temp_dir("leave_save_all");
    let root = base.join("0001");
    std::fs::create_dir_all(root.join("snapshot")).unwrap();
    std::fs::write(root.join("notes.md"), "# old\n").unwrap();
    let mut view = dummy_view(&root, true);
    view.number = "0001".to_string();
    let mut app = ReviewApp::new(vec![view]);
    app.base_dir = Some(base.clone());
    app.term_width = 80;
    app.term_height = 24;
    app.focus = Focus::Editor;
    for ch in "first note".chars() {
        app.handle_event(Event::Key(Key::Char(ch)));
    }
    assert!(matches!(
        app.handle_event(Event::Key(Key::Ctrl('n'))),
        Action::Redraw
    ));
    assert_eq!(app.leave_prompt, Some(LeaveTarget::Move(SnapshotMove::Next)));
    let (outcomes, exit) = app.process_event(Event::Key(Key::Char('s')));
    assert_eq!(outcomes.len(), 1);
    assert!(exit, "leaving the last snapshot after save exits");
    assert!(
        app.last_result
            .as_deref()
            .is_some_and(|result| result.contains("saved #0001")),
        "{:?}",
        app.last_result
    );
    let first_notes = std::fs::read_to_string(root.join("notes.md")).unwrap();
    assert!(first_notes.contains("first note"), "{first_notes}");
    let _ = std::fs::remove_dir_all(&base);
}

#[test]
fn save_and_leave_from_queue_jump_confirms_and_leaves() {
    let base = temp_dir("leave_save_jump");
    let first = make_note_fixture(&base, "0001", false);
    let second = make_note_fixture(&base, "0002", false);
    let mut app = ReviewApp::new(vec![first, second]);
    app.base_dir = Some(base.clone());
    app.focus = Focus::Editor;
    app.handle_event(Event::Key(Key::Char('x')));
    app.jump_to(1);
    assert_eq!(app.leave_prompt, Some(LeaveTarget::Move(SnapshotMove::Jump(1))));
    let (outcomes, exit) = app.process_event(Event::Key(Key::Char('s')));
    assert_eq!(outcomes.len(), 1);
    assert!(!exit);
    assert_eq!(app.index, 1);
    assert!(app.leave_prompt.is_none());
    assert_eq!(
        app.last_result.as_deref(),
        Some("saved #0001: 7-char note -> snapshots/0001")
    );
    assert!(app.message.as_deref().is_some_and(|message| message.contains("saved #0001")));
    let _ = std::fs::remove_dir_all(&base);
}

#[test]
fn switching_snapshots_uses_one_activation_path() {
    let dir = temp_dir("switch_path");
    let mut app = ReviewApp::new_golden(vec![
        dummy_view(&dir, true),
        dummy_view(&dir, true),
        dummy_view(&dir, true),
    ]);
    app.term_width = 120;
    app.term_height = 20;
    app.focus = Focus::Queue;
    app.message = Some("stale".to_string());
    app.handle_event(Event::Key(Key::Char('j')));
    assert_eq!(app.index, 1);
    assert!(app.message.is_none(), "queue browse resets transient UI");
    app.message = Some("stale".to_string());
    app.jump_to(2);
    assert_eq!(app.index, 2);
    assert!(app.message.is_none(), "queue click resets transient UI");
    app.message = Some("stale".to_string());
    assert!(app.retreat());
    assert_eq!(app.index, 1);
    assert!(app.message.is_none(), "global previous resets transient UI");
    let _ = std::fs::remove_dir_all(&dir);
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
    let mut app = ReviewApp::new(vec![view]);
    app.base_dir = Some(base.clone());
    app.term_width = 80;
    app.term_height = 24;
    app.focus = Focus::Editor;
    for ch in "new note".chars() {
        app.handle_event(Event::Key(Key::Char(ch)));
    }
    assert!(app.save_current_snapshot().is_err());
    assert_eq!(
        app.active.note.text(),
        "# old note\nnew note",
        "failed save must keep editor text"
    );
    assert!(root.exists(), "snapshot stays in place after approval failure");
    assert_eq!(
        std::fs::read_to_string(root.join("notes.md")).unwrap(),
        "# old note\n"
    );
    assert!(!root.join("snapshot/review.json").exists());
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
    assert!(matches!(
        &info.state,
        ApprovalState::InvalidArchive { reason } if reason.contains("hash")
    ));
    assert!(info.archived.is_none());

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
    assert!(matches!(
        &info.state,
        ApprovalState::InvalidArchive { reason } if reason.contains("escapes")
    ));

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
    assert!(matches!(
        &info.state,
        ApprovalState::InvalidArchive { reason } if reason.contains("escapes")
    ));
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
    assert!(title.contains("matches"), "{title}");
    app.active.note.insert_char('x');
    let dirty = app.title();
    assert!(dirty.chars().count() <= 80, "{dirty}");
    assert!(dirty.contains("DIRTY(note)"), "{dirty}");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn region_click_without_drag_does_not_push_undo() {
    use termion::event::{Event, MouseButton, MouseEvent};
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
    app.handle_event(Event::Key(Key::Ctrl('z')));
    assert_eq!(app.views[0].golden_regions[0].bounds, [1, 1, 4, 4]);

    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn single_cell_region_resizes_and_label_drag_moves_with_frame_clamp() {
    use termion::event::{Event, MouseButton, MouseEvent};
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
    assert_eq!(app.views[0].golden_regions[0].bounds, [1, 1, 2, 2]);
    // Dragging the numbered label force-moves a 1x1/no-interior region.
    let (px, py) = region_label_term(&app, [1, 1, 2, 2]);
    app.handle_event(Event::Mouse(MouseEvent::Press(MouseButton::Left, px, py)));
    assert!(matches!(app.gesture, Some(Gesture::Region(RegionDrag::Move { .. }))));
    app.update_region_drag(100, 100);
    let bounds = app.views[0].golden_regions[0].bounds;
    assert!(bounds[0] <= 9 && bounds[2] <= 9, "{bounds:?}");
    assert!(bounds[1] <= 9 && bounds[3] <= 9, "{bounds:?}");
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
    let metadata = load_views_metadata(&roots).unwrap();
    let metadata_numbers: Vec<&str> = metadata.iter().map(|view| view.number.as_str()).collect();
    assert_eq!(metadata_numbers, vec!["0003", "0001", "0002"]);
    assert!(metadata.iter().all(|view| !view.hydrated && view.after.is_empty()));
    let _ = std::fs::remove_dir_all(&base);
}

#[test]
fn zero_sized_terminal_reports_fall_back_to_default_dimensions() {
    assert_eq!(terminal_dimensions(Some((0, 0))), (120, 40));
    assert_eq!(terminal_dimensions(Some((0, 40))), (120, 40));
    assert_eq!(terminal_dimensions(Some((120, 0))), (120, 40));
    assert_eq!(terminal_dimensions(None), (120, 40));
    assert_eq!(terminal_dimensions(Some((90, 30))), (90, 30));
}

#[test]
fn metadata_load_defers_screen_and_render_until_hydration() {
    let base = temp_dir("lazy_hydrate");
    let root = base.join("0001");
    let snapshot = root.join("snapshot");
    std::fs::create_dir_all(&snapshot).unwrap();
    std::fs::write(snapshot.join("screen.txt"), cell_text('A')).unwrap();
    std::fs::write(snapshot.join("review.json"), r#"{"kind":"self_snapshot"}"#).unwrap();
    let mut metadata = load_view_metadata(&root).unwrap();
    assert!(!metadata.hydrated);
    assert!(metadata.candidate.is_empty());
    assert!(metadata.after.is_empty());
    hydrate_view(&mut metadata).unwrap();
    assert!(metadata.hydrated);
    assert!(!metadata.candidate.is_empty());
    assert!(!metadata.after.is_empty());
    let full = load_view(&root).unwrap();
    assert_eq!(metadata.candidate, full.candidate);
    assert_eq!(metadata.after, full.after);
    let _ = std::fs::remove_dir_all(&base);

    // Metadata loading must not perform the game render; an invalid game
    // state is reported only when that view is actually hydrated.
    let base = temp_dir("lazy_game_error");
    let root = base.join("0001");
    let snapshot = root.join("snapshot");
    std::fs::create_dir_all(&snapshot).unwrap();
    std::fs::write(snapshot.join("screen.txt"), cell_text('A')).unwrap();
    std::fs::write(snapshot.join("game_state.json"), "not json").unwrap();
    let mut metadata = load_view_metadata(&root).unwrap();
    assert!(!metadata.hydrated);
    assert!(hydrate_view(&mut metadata).is_err());
    assert!(metadata.hydration_error.is_some());
    let _ = std::fs::remove_dir_all(&base);
}

#[test]
fn prefetch_order_targets_snapshots_near_current_first() {
    let all = [true, true, true, true, true];
    assert_eq!(prefetch_order(2, 5, &all), vec![2, 3, 1, 4, 0]);
    let current_hydrated = [true, true, false, true, true];
    assert_eq!(
        prefetch_order(2, 5, &current_hydrated),
        vec![3, 1, 4, 0],
        "next/previous neighbors must hydrate before distant snapshots"
    );
    let sparse = [true, false, false, true, false, true];
    assert_eq!(prefetch_order(2, 6, &sparse), vec![3, 0, 5]);
}

#[test]
fn apply_hydrated_fills_background_view_without_overwriting_hydrated_views() {
    let base = temp_dir("apply_hydrated");
    let root = base.join("0001");
    let snapshot = root.join("snapshot");
    std::fs::create_dir_all(&snapshot).unwrap();
    std::fs::write(snapshot.join("screen.txt"), cell_text('A')).unwrap();
    std::fs::write(snapshot.join("review.json"), r#"{"kind":"self_snapshot"}"#).unwrap();
    let metadata = load_view_metadata(&root).unwrap();
    let full = load_view(&root).unwrap();
    let mut app = ReviewApp::new(vec![metadata]);
    app.dirty = false;
    app.apply_hydrated(root.clone(), Ok(full));
    assert!(app.dirty, "background hydration must refresh queue diff counts");
    assert!(app.views[0].hydrated);
    assert!(!app.views[0].candidate.is_empty());
    let marker = vec![vec![blank_glyph(); 2]; 2];
    let mut replacement = load_view(&root).unwrap();
    replacement.after = marker.clone();
    app.apply_hydrated(root.clone(), Ok(replacement));
    assert_ne!(app.views[0].after, marker, "hydrated views must not be replaced");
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


fn make_note_fixture(base: &Path, number: &str, solved: bool) -> SnapshotView {
    let root = base.join(number);
    std::fs::create_dir_all(root.join("snapshot")).unwrap();
    std::fs::write(root.join("notes.md"), "# old\n").unwrap();
    let mut view = dummy_view(&root, solved);
    view.number = number.to_string();
    view.kind = SnapshotKind::SelfSnapshot;
    view
}

fn square_term(app: &ReviewApp, sx: i32, sy: i32) -> (u16, u16) {
    let pane = app.after_pane.as_ref().expect("pane geometry after draw");
    let local_x = (2 * sx) as usize - pane.crop.x0;
    let local_y = sy as usize - pane.crop.y0;
    (
        pane.origin.0 + local_x as u16 + 1,
        pane.origin.1 + local_y as u16 + 1,
    )
}

fn region_label_term(app: &ReviewApp, bounds: [i32; 4]) -> (u16, u16) {
    let pane = app.after_pane.as_ref().expect("pane geometry after draw");
    let local_x = 2 * bounds[0] - pane.crop.x0 as i32;
    let mut local_y = bounds[1] - pane.crop.y0 as i32;
    if local_y > 0 {
        local_y -= 1;
    }
    (
        pane.origin.0 + local_x as u16 + 1,
        pane.origin.1 + local_y.max(0) as u16 + 1,
    )
}

#[test]
fn harness_ctrl_s_redraws_confirms_and_advances() {
    let base = temp_dir("harness_save_next");
    let first = make_note_fixture(&base, "0001", false);
    let second = make_note_fixture(&base, "0002", false);
    let mut app = ReviewApp::new(vec![first, second]);
    app.base_dir = Some(base.clone());
    app.focus = Focus::Editor;
    let mut session = TestSession::new(app, 100, 30);
    for ch in "note".chars() {
        session.key_char(ch);
    }
    assert!(session.screen_contains("DIRTY(note)"), "{}", session.screen_text());
    let frames_before = session.frames;
    let (outcomes, exit) = session.key_ctrl('s');
    assert!(!exit);
    assert_eq!(outcomes.len(), 1);
    assert_eq!(session.app.index, 1, "^s should advance to the next snapshot");
    assert!(session.frames > frames_before, "^s must draw immediately");
    let screen = session.screen_text();
    assert!(screen.contains("saved #0001: 10-char note -> snapshots/0001"), "{screen}");
    assert!(screen.contains("Snapshot 0002"), "{screen}");
    assert!(screen.contains("clean"), "{screen}");
    assert_eq!(session.last_result(), Some("saved #0001: 10-char note -> snapshots/0001"));
    let notes = std::fs::read_to_string(base.join("0001/notes.md")).unwrap();
    assert!(notes.contains("# old\nnote"), "{notes}");
    let _ = std::fs::remove_dir_all(&base);
}

#[test]
fn harness_focus_gating_prevents_letter_hotkeys_from_eating_note_text() {
    let dir = temp_dir("harness_focus");
    let app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
    let mut session = TestSession::new(app, 100, 30);
    // Notes focus starts as the default: letters edit the human notes.
    assert_eq!(session.app.focus, Focus::Editor);
    session.key_char('a');
    assert_eq!(session.app.active.note.text(), "a");
    session.key_char('m');
    session.key_char('?');
    assert_eq!(session.app.active.note.text(), "am?");
    assert!(!session.app.help_open, "? must edit notes in notes focus");
    // Tab moves to image focus; image-only letters toggle controls instead.
    session.key(Key::Char('\t'));
    assert_eq!(session.app.focus, Focus::Image);
    assert!(session.app.active.overlay_on);
    session.key_char('m');
    assert!(!session.app.active.overlay_on);
    assert_eq!(session.app.active.note.text(), "am?");
    session.key_char('?');
    assert!(session.app.help_open, "? opens help outside notes focus");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn only_plain_text_events_may_defer_a_pending_frame() {
    assert!(is_deferrable_text_event(&InputEvent::Key(Key::Char('a'))));
    assert!(!is_deferrable_text_event(&InputEvent::Key(Key::Ctrl('n'))));
    assert!(!is_deferrable_text_event(&InputEvent::Key(Key::Esc)));
    assert!(!is_deferrable_text_event(&InputEvent::Mouse(MouseInput {
        kind: MouseKind::Press,
        button: Some(MouseButton::Left),
        x: 1,
        y: 1,
        modifiers: Default::default(),
    })));
}

#[test]
fn mouse_hold_events_are_coalesced_consecutively() {
    let events = vec![
        InputEvent::from(Event::Mouse(MouseEvent::Press(MouseButton::Left, 1, 1))),
        InputEvent::from(Event::Mouse(MouseEvent::Hold(2, 2))),
        InputEvent::from(Event::Mouse(MouseEvent::Hold(3, 3))),
        InputEvent::from(Event::Mouse(MouseEvent::Hold(4, 4))),
        InputEvent::Key(Key::Esc),
        InputEvent::from(Event::Mouse(MouseEvent::Hold(5, 5))),
        InputEvent::from(Event::Mouse(MouseEvent::Hold(6, 6))),
    ];
    let coalesced = coalesce_input_events(events);
    assert_eq!(coalesced.len(), 4, "{coalesced:?}");
    assert!(matches!(coalesced[0], InputEvent::Mouse(MouseInput { kind: MouseKind::Press, .. })));
    assert!(matches!(coalesced[1], InputEvent::Mouse(MouseInput { kind: MouseKind::Hold, x: 4, y: 4, .. })));
    assert!(matches!(coalesced[2], InputEvent::Key(Key::Esc)));
    assert!(matches!(coalesced[3], InputEvent::Mouse(MouseInput { kind: MouseKind::Hold, x: 6, y: 6, .. })));
}

#[test]
fn drag_creates_numbered_regions_and_right_drag_pans() {
    let dir = temp_dir("harness_gesture");
    let mut view = dummy_view(&dir, true);
    let frame = vec![vec![blank_glyph(); 20]; 20];
    view.candidate = frame.clone();
    view.after = frame;
    let app = ReviewApp::new_golden(vec![view]);
    let mut session = TestSession::new(app, 120, 20);
    session.key(Key::Char('\t'));
    assert!(session.screen_contains("IMAGE FOCUS"), "{}", session.screen_text());
    let from = square_term(&session.app, 2, 5);
    let to = square_term(&session.app, 4, 6);
    session.drag(MouseButton::Left, from, to);
    let regions = &session.app.current().golden_regions;
    assert_eq!(regions.len(), 1);
    assert_eq!(regions[0].status, "bad");
    assert_eq!(regions[0].number, 1);
    let from = square_term(&session.app, 6, 5);
    let to = square_term(&session.app, 7, 6);
    session.drag(MouseButton::Left, from, to);
    assert_eq!(session.app.current().golden_regions[1].status, "bad");
    assert_eq!(session.app.current().golden_regions[1].number, 2);

    // Plain click on empty space while the image is focused creates a 1x1 region.
    let empty = square_term(&session.app, 8, 9);
    session.click(empty.0, empty.1);
    assert_eq!(session.app.current().golden_regions.len(), 3);
    assert_eq!(session.app.current().golden_regions[2].bounds, [8, 9, 8, 9]);

    // Right-drag pans the shared viewport; Esc resets it.
    let crop_before = session.app.after_pane.as_ref().unwrap().crop;
    let p0 = square_term(&session.app, 5, 8);
    let p1 = square_term(&session.app, 5, 5);
    session.mouse(MouseEvent::Press(MouseButton::Right, p0.0, p0.1));
    session.mouse(MouseEvent::Hold(p1.0, p1.1));
    session.mouse(MouseEvent::Release(p1.0, p1.1));
    assert_ne!(session.app.active.pan, (0, 0));
    let crop_after = session.app.after_pane.as_ref().unwrap().crop;
    assert_ne!(crop_before.y0, crop_after.y0, "pan did not move the crop");
    session.key(Key::Esc);
    assert_eq!(session.app.active.pan, (0, 0));
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn corner_edge_interior_and_label_drag_rules() {
    let dir = temp_dir("harness_hit_rules");
    let mut view = dummy_view(&dir, true);
    let frame = vec![vec![blank_glyph(); 10]; 20];
    view.candidate = frame.clone();
    view.after = frame;
    view.golden_regions.push(debug::GoldenRegion {
        number: 1,
        bounds: [1, 1, 5, 5],
        status: "bad".to_string(),
        note: None,
        linked_snapshot: None,
        reason: None,
    });
    let app = ReviewApp::new_golden(vec![view]);
    let mut session = TestSession::new(app, 120, 40);
    // Interior drag moves.
    let interior = square_term(&session.app, 3, 3);
    let moved = square_term(&session.app, 4, 3);
    session.drag(MouseButton::Left, interior, moved);
    assert_eq!(session.app.current().golden_regions[0].bounds, [2, 1, 6, 5]);
    // Corner drag resizes both axes.
    let corner = square_term(&session.app, 2, 1);
    let corner_to = square_term(&session.app, 1, 0);
    session.drag(MouseButton::Left, corner, corner_to);
    assert_eq!(session.app.current().golden_regions[0].bounds, [1, 0, 6, 5]);
    // Edge drag resizes only that axis.
    let edge = square_term(&session.app, 6, 3);
    let edge_to = square_term(&session.app, 7, 3);
    session.drag(MouseButton::Left, edge, edge_to);
    assert_eq!(session.app.current().golden_regions[0].bounds, [1, 0, 7, 5]);
    // Dragging the region label moves instead of resizing, even over a
    // corner or when the region has no interior.
    let label = region_label_term(&session.app, [1, 0, 7, 5]);
    let move_to = (label.0 + 2, label.1 + 1);
    session.drag(MouseButton::Left, label, move_to);
    assert_eq!(session.app.current().golden_regions[0].bounds, [2, 1, 8, 6]);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn preview_only_drags_reuse_metrics_cache_while_region_moves_invalidate_it() {
    let dir = temp_dir("harness_metrics_cache");
    let mut view = dummy_view(&dir, true);
    let frame = vec![vec![blank_glyph(); 10]; 20];
    view.candidate = frame.clone();
    view.after = frame;
    let app = ReviewApp::new_golden(vec![view]);
    let mut session = TestSession::new(app, 120, 40);
    let initial = session.app.metrics_computations;
    let start = square_term(&session.app, 2, 2);
    let end = square_term(&session.app, 4, 4);
    session.mouse(MouseEvent::Press(MouseButton::Left, start.0, start.1));
    session.mouse(MouseEvent::Hold(end.0, end.1));
    assert_eq!(
        session.app.metrics_computations, initial,
        "creation preview must not recompute full-frame metrics"
    );
    session.mouse(MouseEvent::Release(end.0, end.1));
    assert!(session.app.metrics_computations > initial, "commit invalidates metrics");

    let after_create = session.app.metrics_computations;
    let move_from = square_term(&session.app, 2, 2);
    let move_to = square_term(&session.app, 3, 2);
    session.mouse(MouseEvent::Press(MouseButton::Left, move_from.0, move_from.1));
    session.mouse(MouseEvent::Hold(move_to.0, move_to.1));
    assert!(
        session.app.metrics_computations > after_create,
        "region move changes diff classification and invalidates metrics"
    );
    session.mouse(MouseEvent::Release(move_to.0, move_to.1));
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn sidebar_separates_editable_human_notes_regions_queue_and_collapsible_llm_notes() {
    let base = temp_dir("harness_document");
    let root = base.join("0001");
    let snapshot = root.join("snapshot");
    std::fs::create_dir_all(&snapshot).unwrap();
    std::fs::write(snapshot.join("screen.txt"), cell_text('A')).unwrap();
    std::fs::write(
        snapshot.join("review.json"),
        r#"{"kind":"self_snapshot","approved":false,"regions":[]}"#,
    )
    .unwrap();
    std::fs::write(
        root.join("notes.md"),
        "# Heading\n  indented note line\n",
    )
    .unwrap();
    std::fs::write(root.join("analysis.md"), "LLM BODY line\nsecond line\n").unwrap();
    let mut view = load_view(&root).unwrap();
    refresh_view_document(&mut view);
    assert!(view.analysis.contains("LLM BODY"));
    let app = ReviewApp::new(vec![view]);
    let session = TestSession::new(app, 120, 40);
    let screen = session.screen_text();
    assert!(screen.contains("human notes"), "{screen}");
    assert!(screen.contains("indented note line"), "{screen}");
    assert!(screen.contains("regions (0)"), "{screen}");
    assert!(screen.contains("queue (1/1)"), "{screen}");
    assert!(screen.contains("llm notes (not human-approved)"), "{screen}");
    assert!(screen.contains("LLM-generated analysis") || screen.contains("LLM BODY"), "{screen}");
    assert!(session.screen_contains("LLM BODY"), "{}", session.screen_text());
    let _ = std::fs::remove_dir_all(&base);
}


#[test]
fn escape_cancels_an_active_region_gesture_without_quitting() {
    let dir = temp_dir("harness_drag_cancel");
    let mut view = dummy_view(&dir, true);
    let frame = vec![vec![blank_glyph(); 10]; 20];
    view.candidate = frame.clone();
    view.after = frame;
    let app = ReviewApp::new_golden(vec![view]);
    let mut session = TestSession::new(app, 120, 40);
    let start = square_term(&session.app, 1, 1);
    let end = square_term(&session.app, 4, 4);
    session.mouse(MouseEvent::Press(MouseButton::Left, start.0, start.1));
    session.mouse(MouseEvent::Hold(end.0, end.1));
    assert!(session.app.gesture.is_some());
    let (_, exit) = session.key(Key::Esc);
    assert!(!exit, "Escape during a drag must not quit");
    assert!(session.app.gesture.is_none());
    assert!(session.app.current().golden_regions.is_empty());
    assert!(session.screen_contains("drag cancelled"), "{}", session.screen_text());
    let _ = std::fs::remove_dir_all(&dir);
}


#[test]
fn escape_cancels_region_drag_restoring_geometry_and_right_drag_pan() {
    let dir = temp_dir("harness_drag_cancel_restore");
    let mut view = dummy_view(&dir, true);
    let frame = vec![vec![blank_glyph(); 40]; 40];
    view.candidate = frame.clone();
    view.after = frame;
    view.golden_regions.push(debug::GoldenRegion {
        number: 1,
        bounds: [2, 4, 6, 7],
        status: "bad".to_string(),
        note: None,
        linked_snapshot: None,
        reason: None,
    });
    let app = ReviewApp::new_golden(vec![view]);
    let mut session = TestSession::new(app, 120, 20);
    let from = square_term(&session.app, 4, 5);
    let to = square_term(&session.app, 5, 6);
    session.mouse(MouseEvent::Press(MouseButton::Left, from.0, from.1));
    session.mouse(MouseEvent::Hold(to.0, to.1));
    assert_ne!(session.app.current().golden_regions[0].bounds, [2, 4, 6, 7]);
    let (_, exit) = session.key(Key::Esc);
    assert!(!exit, "Esc while cancelling a drag must not quit");
    assert_eq!(session.app.current().golden_regions[0].bounds, [2, 4, 6, 7]);
    assert!(session.app.current().undo_stack.is_empty(), "cancelled drag must not leave undo");
    assert!(session.screen_contains("drag cancelled"), "{}", session.screen_text());

    // Right-drag in progress: Esc cancels the gesture and resets pan.
    let p0 = square_term(&session.app, 5, 8);
    let p1 = square_term(&session.app, 5, 5);
    session.mouse(MouseEvent::Press(MouseButton::Right, p0.0, p0.1));
    session.mouse(MouseEvent::Hold(p1.0, p1.1));
    assert!(session.app.active.pan != (0, 0), "right-drag should pan before Esc");
    let (_, exit) = session.key(Key::Esc);
    assert!(!exit);
    assert!(session.app.gesture.is_none());
    assert_eq!(session.app.active.pan, (0, 0));
    assert!(session.screen_contains("view pan reset"), "{}", session.screen_text());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn thin_and_single_cell_regions_resize_and_label_drag_moves_them() {
    let dir = temp_dir("harness_thin_regions");
    let mut view = dummy_view(&dir, true);
    let frame = vec![vec![blank_glyph(); 10]; 40];
    view.candidate = frame.clone();
    view.after = frame;
    view.golden_regions = vec![
        debug::GoldenRegion {
            number: 1,
            bounds: [2, 1, 2, 5],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        },
        debug::GoldenRegion {
            number: 2,
            bounds: [5, 2, 5, 2],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        },
        debug::GoldenRegion {
            number: 3,
            bounds: [9, 1, 9, 5],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        },
        debug::GoldenRegion {
            number: 4,
            bounds: [8, 7, 12, 7],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        },
    ];
    let app = ReviewApp::new_golden(vec![view]);
    let mut session = TestSession::new(app, 120, 30);
    // 1-wide vertical region resizes horizontally from its middle edge.
    let edge = square_term(&session.app, 2, 3);
    let edge_to = square_term(&session.app, 4, 3);
    session.drag(MouseButton::Left, edge, edge_to);
    assert_eq!(session.app.current().golden_regions[0].bounds, [2, 1, 4, 5]);
    // 1x1 region expands toward the drag from its only cell.
    let single = square_term(&session.app, 5, 2);
    let single_to = square_term(&session.app, 7, 4);
    session.drag(MouseButton::Left, single, single_to);
    assert_eq!(session.app.current().golden_regions[1].bounds, [5, 2, 7, 4]);
    // 1-high horizontal region resizes vertically from its middle edge.
    let h_edge = square_term(&session.app, 10, 7);
    let h_edge_to = square_term(&session.app, 10, 9);
    session.drag(MouseButton::Left, h_edge, h_edge_to);
    assert_eq!(session.app.current().golden_regions[3].bounds, [8, 7, 12, 9]);
    // Thin regions have no interior, so dragging their label moves them.
    let label = region_label_term(&session.app, [9, 1, 9, 5]);
    let move_to = (label.0 + 2, label.1);
    session.drag(MouseButton::Left, label, move_to);
    assert_eq!(session.app.current().golden_regions[2].bounds, [10, 1, 10, 5]);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn region_drag_keeps_crop_anchored_so_pointer_mapping_does_not_shift() {
    let dir = temp_dir("harness_drag_crop_anchor");
    let mut view = dummy_view(&dir, true);
    let frame = vec![vec![blank_glyph(); 20]; 40];
    view.candidate = frame.clone();
    view.after = frame;
    view.golden_regions.push(debug::GoldenRegion {
        number: 1,
        bounds: [8, 10, 12, 10],
        status: "bad".to_string(),
        note: None,
        linked_snapshot: None,
        reason: None,
    });
    let app = ReviewApp::new_golden(vec![view]);
    let mut session = TestSession::new(app, 120, 30);
    let crop_before = session.app.after_pane.as_ref().unwrap().crop;
    let from = square_term(&session.app, 10, 10);
    let to = square_term(&session.app, 10, 12);
    session.mouse(MouseEvent::Press(MouseButton::Left, from.0, from.1));
    session.mouse(MouseEvent::Hold(to.0, to.1));
    assert_eq!(
        session.app.after_pane.as_ref().unwrap().crop, crop_before,
        "active region drag must not re-center the shared crop"
    );
    session.mouse(MouseEvent::Release(to.0, to.1));
    assert_eq!(session.app.current().golden_regions[0].bounds, [8, 10, 12, 12]);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn drag_threshold_and_pointer_capture_clamp_release_commit() {
    let dir = temp_dir("harness_pointer_capture");
    let mut view = dummy_view(&dir, true);
    let frame = vec![vec![blank_glyph(); 20]; 20];
    view.candidate = frame.clone();
    view.after = frame;
    let app = ReviewApp::new_golden(vec![view]);
    let mut session = TestSession::new(app, 120, 30);

    // Press + hold + release on the starting cell creates nothing.
    let start = square_term(&session.app, 2, 5);
    session.mouse(MouseEvent::Press(MouseButton::Left, start.0, start.1));
    session.mouse(MouseEvent::Hold(start.0, start.1));
    session.mouse(MouseEvent::Release(start.0, start.1));
    assert!(session.app.current().golden_regions.is_empty());

    // Drag past the pane edge: pointer capture clamps to the crop edge and
    // release commits the same clamped rectangle as the preview.
    session.mouse(MouseEvent::Press(MouseButton::Left, start.0, start.1));
    session.mouse(MouseEvent::Hold(119, 29));
    let preview = match session.app.gesture {
        Some(Gesture::Create { anchor, current, .. }) => [anchor.0, anchor.1, current.0, current.1],
        other => panic!("expected active create gesture, got {other:?}"),
    };
    session.mouse(MouseEvent::Release(119, 29));
    let regions = &session.app.current().golden_regions;
    assert_eq!(regions.len(), 1);
    assert_eq!(regions[0].bounds, preview);
    let crop = session.app.after_pane.as_ref().unwrap().crop;
    let max_sx = ((crop.x1.saturating_sub(1)) / 2) as i32;
    let max_sy = crop.y1.saturating_sub(1) as i32;
    assert_eq!([regions[0].bounds[2], regions[0].bounds[3]], [max_sx, max_sy]);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn inactive_pane_is_strongly_dimmed_by_focus() {
    let dir = temp_dir("harness_focus_dim");
    let mut view = dummy_view(&dir, true);
    let cell = Glyph::new('X', RGB8::new(220, 220, 220), RGB8::new(60, 70, 120));
    let frame = vec![vec![cell; 20]; 20];
    view.candidate = frame.clone();
    view.after = frame;
    let app = ReviewApp::new_golden(vec![view]);
    let mut session = TestSession::new(app, 120, 30);
    let pane = session.app.after_pane.as_ref().unwrap();
    let image_xy = (pane.origin.0 + 2, pane.origin.1 + 2);
    let notes = session.app.notes_rect().unwrap();
    assert_eq!(session.app.focus, Focus::Editor);
    assert!(session.screen_contains("NOTES FOCUS"), "{}", session.screen_text());
    let image_in_notes_focus = *session.cells().get(image_xy.0, image_xy.1).unwrap();
    let notes_focused = *session.cells().get(notes.x + 3, notes.y + 3).unwrap();

    session.key(Key::Char('\t'));
    assert_eq!(session.app.focus, Focus::Image);
    assert!(session.screen_contains("IMAGE FOCUS"), "{}", session.screen_text());
    let image_focused = *session.cells().get(image_xy.0, image_xy.1).unwrap();
    let notes_dimmed = *session.cells().get(notes.x + 3, notes.y + 3).unwrap();
    assert_eq!(
        image_in_notes_focus, image_focused,
        "image view must stay full color while sidebar has focus"
    );
    assert_ne!(notes_dimmed, notes_focused, "active notes pane must brighten");
    let luminance = |glyph: &Glyph| {
        glyph.bg_color.r as u32 + glyph.bg_color.g as u32 + glyph.bg_color.b as u32
    };
    assert!(luminance(&notes_focused) > luminance(&notes_dimmed));
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn every_registered_command_dispatches() {
    for command in keymap::all_commands() {
        exercise_command(command);
    }
}

fn key_for_command(command: keymap::Command) -> Key {
    keymap::key_for_command(command).expect("command binding in keymap table")
}

fn exercise_command(command: keymap::Command) {
    use keymap::Command;
    let dir = temp_dir(&format!("cmd_{command:?}"));
    let key = key_for_command(command);
    match command {
        Command::Quit => {
            let app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
            let mut session = TestSession::new(app, 100, 30);
            let (_, exit) = session.key(key);
            assert!(exit, "Quit command must exit when clean");
        }
        Command::SaveAndNext => {
            let first = make_note_fixture(&dir, "0001", false);
            let second = make_note_fixture(&dir, "0002", false);
            let mut app = ReviewApp::new(vec![first, second]);
            app.base_dir = Some(dir.clone());
            app.focus = Focus::Editor;
            let mut session = TestSession::new(app, 100, 30);
            for ch in "x".chars() {
                session.key_char(ch);
            }
            let (outcomes, exit) = session.key(key);
            assert!(!exit);
            assert_eq!(outcomes.len(), 1);
            assert_eq!(session.app.index, 1);
            assert!(session.screen_contains("saved #0001"));
        }
        Command::ApproveCurrent => {
            let mut view = dummy_view(&dir, false);
            view.number = "0001".to_string();
            let mut app = ReviewApp::new(vec![view]);
            app.base_dir = Some(dir.clone());
            app.views[0].snapshot_root = dir.clone();
            let mut session = TestSession::new(app, 100, 30);
            session.key(key);
            assert!(session.app.approve_prompt);
            assert!(
                session.screen_contains("Approve current render?"),
                "{}",
                session.screen_text()
            );
        }
        Command::ApproveConfirm => {
            let mut view = dummy_view(&dir, false);
            view.number = "0001".to_string();
            let mut app = ReviewApp::new(vec![view]);
            app.base_dir = Some(dir.clone());
            app.views[0].snapshot_root = dir.clone();
            app.approve_prompt = true;
            let mut session = TestSession::new(app, 100, 30);
            session.key(key);
            assert!(
                session.screen_contains("approved current render for #0001"),
                "{}",
                session.screen_text()
            );
        }
        Command::PromptSave => {
            let mut app = ReviewApp::new_golden(vec![make_note_fixture(&dir, "0001", false)]);
            app.base_dir = Some(dir.clone());
            app.leave_prompt = Some(LeaveTarget::Move(SnapshotMove::Next));
            let mut session = TestSession::new(app, 100, 30);
            let (outcomes, _) = session.key(key);
            assert_eq!(outcomes.len(), 1);
        }
        Command::PromptDiscard => {
            let mut app = ReviewApp::new_golden(vec![
                make_note_fixture(&dir, "0001", false),
                make_note_fixture(&dir, "0002", false),
            ]);
            app.base_dir = Some(dir.clone());
            app.leave_prompt = Some(LeaveTarget::Move(SnapshotMove::Next));
            let mut session = TestSession::new(app, 100, 30);
            session.key(key);
            assert_eq!(session.app.index, 1);
            assert!(session.app.leave_prompt.is_none());
        }
        Command::Cancel => {
            let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
            app.active.pan = (5, 5);
            let mut session = TestSession::new(app, 100, 30);
            session.key(key);
            assert_eq!(session.app.active.pan, (0, 0));
        }
        Command::Next | Command::Previous => {
            let mut app = ReviewApp::new_golden(vec![
                dummy_view(&dir, true),
                dummy_view(&dir, true),
            ]);
            if command == Command::Previous {
                app.index = 1;
            }
            let mut session = TestSession::new(app, 100, 30);
            let (_, exit) = session.key(key);
            assert!(!exit);
            let expected = if command == Command::Next { 1 } else { 0 };
            assert_eq!(session.app.index, expected);
        }
        Command::ToggleAlternate => {
            let a = Glyph::new('A', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
            let b = Glyph::new('B', RGB8::new(255, 255, 255), RGB8::new(0, 0, 0));
            let mut view = dummy_view(&dir, true);
            view.candidate = vec![vec![b; 2]; 2];
            view.after = vec![vec![a; 2]; 2];
            view.approval.archived = Some(vec![vec![a; 2]; 2]);
            let app = ReviewApp::new_golden(vec![view]);
            let mut session = TestSession::new(app, 100, 30);
            assert!(!session.app.active.alternate_reference);
            session.key(key);
            assert!(session.app.active.alternate_reference);
        }
        Command::NewGame => {
            let mut view = dummy_view(&dir, false);
            view.game_state_text = Some("{}".to_string());
            let mut app = ReviewApp::new(vec![view]);
            app.base_dir = Some(dir.clone());
            let mut session = TestSession::new(app, 100, 30);
            session.key(key);
            assert_eq!(session.app.views.len(), 2);
            assert!(session.app.current().in_memory);
        }
        Command::NewSelf => {
            let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
            app.base_dir = Some(dir.clone());
            let mut session = TestSession::new(app, 100, 30);
            session.key(key);
            assert_eq!(session.app.views.len(), 2);
            assert_eq!(session.app.current().kind, SnapshotKind::SelfSnapshot);
        }
        Command::ClearDraft => {
            let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
            app.base_dir = Some(dir.clone());
            app.focus = Focus::Editor;
            let mut session = TestSession::new(app, 100, 30);
            session.key_char('x');
            assert!(session.app.note_dirty());
            session.key(key);
            assert_eq!(session.app.active.note.text(), "");
            assert!(!session.app.note_dirty());
        }
        Command::Focus => {
            let app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
            let mut session = TestSession::new(app, 100, 30);
            assert_eq!(session.app.focus, Focus::Editor);
            session.key(key);
            assert_eq!(session.app.focus, Focus::Image);
        }
        Command::ToggleOverlay => {
            let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
            app.focus = Focus::Image;
            let mut session = TestSession::new(app, 100, 30);
            assert!(session.app.active.overlay_on);
            session.key(key);
            assert!(!session.app.active.overlay_on);
        }
        Command::DeleteRegion => {
            let mut view = dummy_view(&dir, true);
            view.golden_regions.push(debug::GoldenRegion {
                number: 1,
                bounds: [1, 1, 2, 2],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            });
            let mut app = ReviewApp::new_golden(vec![view]);
            app.focus = Focus::Image;
            app.active.selected_region = Some(0);
            let mut session = TestSession::new(app, 100, 30);
            session.key(key);
            assert!(session.app.current().golden_regions.is_empty());
        }
        Command::Undo => {
            let mut view = dummy_view(&dir, true);
            view.golden_regions.push(debug::GoldenRegion {
                number: 1,
                bounds: [2, 2, 5, 5],
                status: "bad".to_string(),
                note: None,
                linked_snapshot: None,
                reason: None,
            });
            let mut app = ReviewApp::new_golden(vec![view]);
            app.focus = Focus::Image;
            app.push_region_undo();
            app.current_mut().golden_regions[0].bounds = [1, 1, 4, 4];
            let mut session = TestSession::new(app, 100, 30);
            session.key(key);
            assert_eq!(session.app.current().golden_regions[0].bounds, [2, 2, 5, 5]);
        }
        Command::PageUp | Command::PageDown => {
            let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
            app.term_width = 100;
            app.term_height = 30;
            app.focus = Focus::Llm;
                    app.current_mut().analysis = (0..100)
                .map(|line| format!("line {line}"))
                .collect::<Vec<_>>()
                .join("\n");
            app.scroll_pane(Focus::Llm, if command == Command::PageDown { -1000 } else { 1000 });
            let before = app.active.llm_scroll;
            let mut session = TestSession::new(app, 100, 30);
            session.key(key);
            if command == Command::PageDown {
                assert!(session.app.active.llm_scroll > before);
            } else {
                assert!(session.app.active.llm_scroll < before);
            }
        }
        Command::ToggleHelp => {
            let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
            app.focus = Focus::Image;
            let mut session = TestSession::new(app, 100, 30);
            session.key(key);
            assert!(session.app.help_open);
            assert!(session.screen_contains("Help"), "{}", session.screen_text());
            assert!(session.screen_contains("Tab"), "{}", session.screen_text());
            session.key(Key::Char('?'));
            assert!(!session.app.help_open);
        }
        Command::ListPrevious | Command::ListNext => {
            let mut view = dummy_view(&dir, true);
            for number in 1..=2 {
                view.golden_regions.push(debug::GoldenRegion {
                    number,
                    bounds: [number as i32, 1, number as i32, 2],
                    status: "bad".to_string(),
                    note: None,
                    linked_snapshot: None,
                    reason: None,
                });
            }
            let mut app = ReviewApp::new_golden(vec![view]);
            app.focus = Focus::Regions;
            let mut session = TestSession::new(app, 100, 30);
            session.key(key);
            let expected = if command == Command::ListPrevious { 1 } else { 0 };
            assert_eq!(session.app.active.selected_region, Some(expected));
        }
        Command::ScrollStart | Command::ScrollEnd => {
            let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
            app.focus = Focus::Image;
            app.help_open = true;
            app.help_scroll = 10;
            let mut session = TestSession::new(app, 100, 30);
            session.key(key);
            if command == Command::ScrollStart {
                assert_eq!(session.app.help_scroll, 0);
            } else {
                assert!(session.app.help_scroll > 10);
            }
        }
    }
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn noop_mouse_holds_do_not_trigger_redraws() {
    let dir = temp_dir("harness_noop_hold");
    let mut view = dummy_view(&dir, true);
    let frame = vec![vec![blank_glyph(); 10]; 20];
    view.candidate = frame.clone();
    view.after = frame;
    let app = ReviewApp::new_golden(vec![view]);
    let mut session = TestSession::new(app, 120, 40);
    let start = square_term(&session.app, 2, 2);
    session.mouse(MouseEvent::Press(MouseButton::Left, start.0, start.1));
    let frames = session.frames;
    // Same-cell Hold is a no-op and must not redraw.
    session.mouse(MouseEvent::Hold(start.0, start.1));
    assert_eq!(session.frames, frames, "no-op hold redrew");
    // Moving to another cell changes the preview and redraws once.
    let moved = square_term(&session.app, 3, 2);
    session.mouse(MouseEvent::Hold(moved.0, moved.1));
    assert_eq!(session.frames, frames + 1, "preview move did not redraw");
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn sidebar_panes_scroll_and_help_opens_outside_notes_focus() {
    let base = temp_dir("sidebar_scroll");
    let root = base.join("0001");
    std::fs::create_dir_all(root.join("snapshot")).unwrap();
    std::fs::write(root.join("snapshot/screen.txt"), cell_text('A')).unwrap();
    std::fs::write(
        root.join("snapshot/review.json"),
        r#"{"kind":"self_snapshot","approved":false,"regions":[]}"#,
    )
    .unwrap();
    let long_note = (0..80)
        .map(|i| format!("long description line {i}: why this capture exists"))
        .collect::<Vec<_>>()
        .join("\n");
    std::fs::write(root.join("notes.md"), long_note).unwrap();
    std::fs::write(
        root.join("analysis.md"),
        (0..80)
            .map(|i| format!("llm line {i}"))
            .collect::<Vec<_>>()
            .join("\n"),
    )
    .unwrap();
    let mut view = load_view(&root).unwrap();
    refresh_view_document(&mut view);
    let mut app = ReviewApp::new_golden(vec![view]);
    app.term_width = 100;
    app.term_height = 30;
    let mut session = TestSession::new(app, 100, 30);
    assert_eq!(session.app.focus, Focus::Editor);
    assert!(session.app.notes_rect().is_some());
    let llm = session.app.sidebar_pane_rect(Focus::Llm).unwrap();
    let before = session.app.active.llm_scroll;
    session.mouse_input(MouseInput {
        kind: MouseKind::WheelDown,
        button: Some(MouseButton::WheelDown),
        x: llm.x + 2,
        y: llm.y + 3,
        modifiers: Default::default(),
    });
    assert!(session.app.active.llm_scroll > before, "wheel over llm pane must scroll");
    let note_before = session.app.active.note.text();
    session.key(Key::Char('?'));
    assert!(!session.app.help_open, "? must type in notes instead of opening help");
    assert_eq!(session.app.active.note.text(), format!("{note_before}?"));
    session.key(Key::Char('\t'));
    assert_eq!(session.app.focus, Focus::Image);
    session.key(Key::Char('?'));
    assert!(session.app.help_open);
    assert!(session.screen_contains("Help"), "{}", session.screen_text());
    session.key(Key::Esc);
    assert!(!session.app.help_open);
    let _ = std::fs::remove_dir_all(&base);
}

#[test]
fn no_diff_guidance_appears_only_without_rationale_or_edits() {
    let base = temp_dir("no_diff_guidance");
    let mut view = make_note_fixture(&base, "0001", false);
    view.candidate = vec![vec![blank_glyph(); 2]; 2];
    view.after = view.candidate.clone();
    refresh_view_document(&mut view);
    let app = ReviewApp::new_golden(vec![view]);
    let mut session = TestSession::new(app, 120, 30);
    assert!(session.screen_contains("no visual difference"), "{}", session.screen_text());
    session.app.current_mut().has_persisted_note = true;
    session.app.dirty = true;
    let mut out = Vec::new();
    session.app.draw(&mut out).unwrap();
    assert!(!session.screen_contains("no visual difference"), "{}", session.screen_text());
    let _ = std::fs::remove_dir_all(&base);
}

#[test]
fn sidebar_mouse_wheel_scrolls_panes_and_clicks_focus_and_select() {
    let base = temp_dir("sidebar_mouse");
    let mut first = dummy_view(&base.join("0001"), false);
    first.number = "0001".to_string();
    for number in 1..=12 {
        first.golden_regions.push(debug::GoldenRegion {
            number,
            bounds: [1, 1, 2, 2],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        });
    }
    first.golden_regions_baseline = first.golden_regions.clone();
    first.analysis = (0..50)
        .map(|line| format!("analysis line {line}"))
        .collect::<Vec<_>>()
        .join("\n");
    let mut views = vec![first];
    for index in 2..=6 {
        let mut view = dummy_view(&base.join(format!("{index:04}")), false);
        view.number = format!("{index:04}");
        views.push(view);
    }
    let mut app = ReviewApp::new_golden(views);
    app.term_width = 100;
    app.term_height = 28;
    let mut session = TestSession::new(app, 100, 28);

    let wheel = |session: &mut TestSession, pane: Focus, down: bool| {
        let rect = session.app.sidebar_pane_rect(pane).unwrap();
        session.mouse_input(MouseInput {
            kind: if down { MouseKind::WheelDown } else { MouseKind::WheelUp },
            button: Some(if down { MouseButton::WheelDown } else { MouseButton::WheelUp }),
            x: rect.x + 2,
            y: rect.y + 2,
            modifiers: Default::default(),
        });
    };
    wheel(&mut session, Focus::Regions, true);
    assert!(session.app.active.regions_scroll > 0, "regions wheel must scroll");
    wheel(&mut session, Focus::Llm, true);
    assert!(session.app.active.llm_scroll > 0, "llm wheel must scroll");
    wheel(&mut session, Focus::Queue, true);
    assert_eq!(session.app.index, 1, "queue wheel must browse to the next snapshot");
    session.app.jump_to(0);

    session.app.active.regions_scroll = 0;
    session.app.dirty = true;
    let mut out = Vec::new();
    session.app.draw(&mut out).unwrap();
    let regions = session.app.sidebar_pane_rect(Focus::Regions).unwrap().inner();
    session.mouse(MouseEvent::Press(
        MouseButton::Left,
        regions.x + 1,
        regions.y + 2,
    ));
    assert_eq!(session.app.focus, Focus::Regions);
    assert_eq!(session.app.active.selected_region, Some(0));

    // Clicking the second queue row jumps to the second snapshot.
    session.app.index = 0;
    session.app.queue_scroll = 0;
    session.app.dirty = true;
    let mut out = Vec::new();
    session.app.draw(&mut out).unwrap();
    let queue = session.app.sidebar_pane_rect(Focus::Queue).unwrap().inner();
    session.mouse(MouseEvent::Press(
        MouseButton::Left,
        queue.x + 1,
        queue.y + 3,
    ));
    assert_eq!(session.app.index, 1);
    assert_eq!(session.app.focus, Focus::Queue);
    let _ = std::fs::remove_dir_all(&base);
}

#[test]
fn draft_revert_restores_saved_human_notes_instead_of_clearing_them() {
    let dir = temp_dir("revert_notes");
    std::fs::write(dir.join("notes.md"), "# saved note\n").unwrap();
    let mut view = dummy_view(&dir, false);
    view.golden_regions.push(debug::GoldenRegion {
        number: 1,
        bounds: [1, 1, 2, 2],
        status: "bad".to_string(),
        note: None,
        linked_snapshot: None,
        reason: None,
    });
    view.golden_regions_baseline = Vec::new();
    let mut app = ReviewApp::new(vec![view]);
    app.term_width = 100;
    app.term_height = 30;
    assert_eq!(app.active.note.text(), "# saved note\n");
    for ch in " edited".chars() {
        app.handle_event(Event::Key(Key::Char(ch)));
    }
    assert!(app.note_dirty());
    assert!(app.regions_dirty());
    app.handle_event(Event::Key(Key::Ctrl('d')));
    assert_eq!(app.active.note.text(), "# saved note\n");
    assert!(!app.note_dirty());
    assert!(!app.regions_dirty());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn tab_cycles_every_pane_and_updates_expanded_sidebar_pane() {
    let dir = temp_dir("tab_cycle");
    let app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
    let mut session = TestSession::new(app, 100, 30);
    assert_eq!(session.app.focus, Focus::Editor);
    assert_eq!(session.app.sidebar_expanded, Focus::Editor);
    for expected in [Focus::Image, Focus::Regions, Focus::Queue, Focus::Llm, Focus::Editor] {
        session.key(Key::Char('\t'));
        assert_eq!(session.app.focus, expected);
        if expected.is_sidebar() {
            assert_eq!(session.app.sidebar_expanded, expected);
        }
    }
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn selected_sidebar_pane_expands_and_others_split_remainder_evenly() {
    let dir = temp_dir("sidebar_expand");
    let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
    app.term_width = 100;
    app.term_height = 30;
    let panes = app.sidebar_panes().unwrap();
    assert!(panes.notes.height > panes.regions.height);
    assert!((panes.regions.height as i32 - panes.queue.height as i32).abs() <= 1);
    assert!((panes.queue.height as i32 - panes.llm.height as i32).abs() <= 1);
    let total: u16 = panes.notes.height + panes.regions.height + panes.queue.height + panes.llm.height;
    assert_eq!(total, app.sidebar_rect().unwrap().height);

    app.focus = Focus::Queue;
    app.sidebar_expanded = Focus::Queue;
    let panes = app.sidebar_panes().unwrap();
    assert!(panes.queue.height > panes.notes.height);
    assert!((panes.notes.height as i32 - panes.regions.height as i32).abs() <= 1);
    assert!((panes.regions.height as i32 - panes.llm.height as i32).abs() <= 1);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn sidebar_frame_drag_resizes_width_within_image_minimum() {
    let dir = temp_dir("sidebar_resize");
    let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
    app.term_width = 100;
    app.term_height = 30;
    let before = app.sidebar_rect().unwrap();
    // Default sidebar starts at x=66 (width 34 at 100 columns).
    let press_x = before.x + 1; // 1-based terminal column on frame
    app.handle_event(Event::Mouse(termion::event::MouseEvent::Press(
        MouseButton::Left,
        press_x,
        5,
    )));
    assert!(app.sidebar_resizing);
    let drag_x = 50u16; // 0-based border target -> width 50 at 100 cols
    app.handle_event(InputEvent::Mouse(MouseInput {
        kind: MouseKind::Hold,
        button: None,
        x: drag_x + 1,
        y: 5,
        modifiers: Default::default(),
    }));
    let after = app.sidebar_rect().unwrap();
    assert_eq!(after.width, 50);
    assert!(app.term_width - after.width >= 40);
    // Dragging too far clamps to keep 40 columns for the image.
    app.handle_event(InputEvent::Mouse(MouseInput {
        kind: MouseKind::Hold,
        button: None,
        x: 5,
        y: 5,
        modifiers: Default::default(),
    }));
    assert_eq!(app.sidebar_rect().unwrap().width, 60);
    app.handle_event(InputEvent::Mouse(MouseInput {
        kind: MouseKind::Release,
        button: None,
        x: 6,
        y: 5,
        modifiers: Default::default(),
    }));
    assert!(!app.sidebar_resizing);
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn off_crop_diff_count_reports_changes_outside_the_shared_crop() {
    let mut before = vec![vec![Glyph::new('A', RGB8::new(1, 1, 1), RGB8::new(0, 0, 0)); 4]; 6];
    let mut after = before.clone();
    after[5][3] = Glyph::new('B', RGB8::new(1, 1, 1), RGB8::new(0, 0, 0));
    before[0][0] = Glyph::new('A', RGB8::new(1, 1, 1), RGB8::new(0, 0, 0));
    let crop = Crop { x0: 0, x1: 4, y0: 0, y1: 4 };
    assert_eq!(off_crop_diff_count(&before, &after, &crop), 1);
    let full = Crop { x0: 0, x1: 6, y0: 0, y1: 4 };
    assert_eq!(off_crop_diff_count(&before, &after, &full), 0);
}

#[test]
fn clicking_past_notes_end_shows_virtual_newline_and_materializes_on_typing() {
    use termion::event::{MouseButton, MouseEvent};
    let dir = temp_dir("notes_tail");
    std::fs::write(dir.join("notes.md"), "# saved").unwrap();
    let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
    app.term_width = 100;
    app.term_height = 30;
    let mut session = TestSession::new(app, 100, 30);
    let notes = session.app.notes_rect().unwrap().inner();
    let click_x = notes.x + 1;
    let click_y = notes.y + 4; // below the single content line
    session.mouse(MouseEvent::Press(
        MouseButton::Left,
        click_x,
        click_y,
    ));
    assert!(session.app.active.note_tail_cursor);
    assert_eq!(session.app.active.note.text(), "# saved");
    assert!(!session.app.note_dirty());
    session.app.dirty = true;
    let mut out = Vec::new();
    session.app.draw(&mut out).unwrap();
    let cursor_cell = session
        .cells()
        .get(notes.x, notes.y + 1)
        .expect("virtual cursor cell");
    assert_eq!(cursor_cell.bg_color, RGB8::new(150, 150, 60));
    session.key_char('x');
    assert_eq!(session.app.active.note.text(), "# saved\nx");
    assert!(!session.app.active.note_tail_cursor);
    assert!(session.app.note_dirty());

    // If a trailing newline already exists, clicking past the end reuses
    // the empty final line instead of adding another newline.
    let dir2 = temp_dir("notes_tail_existing");
    std::fs::write(dir2.join("notes.md"), "# saved\n").unwrap();
    let mut app = ReviewApp::new(vec![dummy_view(&dir2, false)]);
    app.term_width = 100;
    app.term_height = 30;
    let mut session = TestSession::new(app, 100, 30);
    let notes = session.app.notes_rect().unwrap().inner();
    session.mouse(MouseEvent::Press(
        MouseButton::Left,
        notes.x + 1,
        notes.y + 5,
    ));
    assert!(!session.app.active.note_tail_cursor);
    session.key_char('x');
    assert_eq!(session.app.active.note.text(), "# saved\nx");
    let _ = std::fs::remove_dir_all(&dir);
    let _ = std::fs::remove_dir_all(&dir2);
}

#[test]
fn notes_focus_supports_word_editing_and_document_navigation_shortcuts() {
    let dir = temp_dir("word_edit");
    std::fs::write(dir.join("notes.md"), "alpha beta  gamma\nsecond line").unwrap();
    let mut app = ReviewApp::new(vec![dummy_view(&dir, false)]);
    app.term_width = 100;
    app.term_height = 30;
    let mut session = TestSession::new(app, 100, 30);
    assert_eq!(session.app.focus, Focus::Editor);
    session.send(InputEvent::BufferStart);
    session.send(InputEvent::WordRight);
    session.send(InputEvent::WordRight);
    session.send(InputEvent::WordRight);
    session.send(InputEvent::DeleteWordBack);
    assert_eq!(session.app.active.note.text(), "alpha beta  \nsecond line");
    session.send(InputEvent::DeleteWordBack);
    assert_eq!(session.app.active.note.text(), "alpha \nsecond line");
    session.send(InputEvent::WordLeft);
    assert_eq!(session.app.active.note.cursor_position(), (0, 0));
    session.send(InputEvent::WordRight);
    assert_eq!(session.app.active.note.cursor_position(), (0, 5));
    session.send(InputEvent::DeleteWordForward);
    assert_eq!(session.app.active.note.text(), "alpha\nsecond line");
    session.send(InputEvent::BufferEnd);
    assert_eq!(session.app.active.note.cursor_position(), (1, 11));
    session.send(InputEvent::BufferStart);
    assert_eq!(session.app.active.note.cursor_position(), (0, 0));
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn warning_status_wraps_to_two_rows_without_pushing_hints_off_screen() {
    let dir = temp_dir("status_wrap");
    let mut app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
    app.term_width = 60;
    app.term_height = 24;
    app.notify(
        "this is a deliberately long warning that cannot fit on a single narrow status row",
        MessageLevel::Warning,
    );
    let session = TestSession::new(app, 60, 24);
    assert_eq!(session.app.status_height(), 2);
    let hints_height = session.app.hint_lines().len() as u16;
    let hints_start = session.height - hints_height;
    let row1 = session.row(hints_start - 2);
    let row2 = session.row(hints_start - 1);
    assert!(row1.contains("deliberately long warning"), "{row1}");
    assert!(row2.contains("single narrow status row"), "{row2}");
    assert!(session.row(hints_start).contains("FOCUS"));
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn tier_prominence_uses_distinct_backgrounds_and_focus_surfaces() {
    let dir = temp_dir("tier_prominence");
    let app = ReviewApp::new_golden(vec![dummy_view(&dir, true)]);
    let mut session = TestSession::new(app, 120, 30);
    let title_bg = session.cells().get(0, 0).unwrap().bg_color;
    assert_eq!(title_bg, TITLE_BG);
    let hints_height = session.app.hint_lines().len() as u16;
    let hints_start = session.height - hints_height;
    let status_row = hints_start - 1;
    let note_focus_bg = session.cells().get(0, hints_start).unwrap().bg_color;
    assert_eq!(note_focus_bg, RGB8::new(70, 44, 16));
    let status_bg = session.cells().get(0, status_row).unwrap().bg_color;
    assert_eq!(status_bg, DOC_BG);

    session.key(Key::Char('\t'));
    assert_eq!(session.app.focus, Focus::Image);
    let image_focus_bg = session.cells().get(0, hints_start).unwrap().bg_color;
    assert_eq!(image_focus_bg, RGB8::new(20, 46, 70));
    assert_ne!(image_focus_bg, note_focus_bg);

    session.app.active.note.insert_char('x');
    session.key(Key::Ctrl('c'));
    let modal_bg = session
        .cells()
        .get(session.width / 2, session.height / 2)
        .unwrap()
        .bg_color;
    assert_eq!(modal_bg, RGB8::new(24, 26, 40));
    let _ = std::fs::remove_dir_all(&dir);
}

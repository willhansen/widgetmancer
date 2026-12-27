//#![allow(non_snake_case)]
#![allow(non_snake_case)]

extern crate approx;
extern crate core;
extern crate line_drawing;
extern crate num;
extern crate shrinkwraprs;
extern crate std;
extern crate termion;

use std::io::{stdin, stdout, Read, Write};
use std::os::unix::io::{AsRawFd, RawFd};
use std::path::PathBuf;
use std::sync::mpsc::{channel, Receiver, Sender};
use std::sync::{Arc, Condvar, Mutex};
use std::thread;
use std::time::{Duration, Instant};

use euclid::point2;
use rand::SeedableRng;
use termion::event::{Event, MouseEvent};
use termion::input::{MouseTerminal, TermRead};
use termion::raw::IntoRawMode;
use termion::screen::IntoAlternateScreen;

use terminal_rendering::glyph::*;
use utility::*;

use crate::game::Game;
use crate::game::snapshot::{load_snapshot_game, InputRecord};
#[cfg(feature = "report")]
use crate::game::snapshot::SNAPSHOT_KEY;
use crate::inputmap::InputMap;
use crate::piece::PieceType;

pub mod fov_stuff;
pub mod game;
pub mod graphics;
pub(crate) mod inputmap;
pub mod logical_time;
pub mod piece;
pub mod portal_geometry;
/// In-game issue-report overlay (issue 0021).
#[cfg(feature = "report")]
pub mod report;
/// Shared terminal-UI widgets for the report overlay and the issue review tool.
pub mod review_ui;
pub mod utils_for_tests;

/// The complete glyph vocabulary, for font-fallback tooling (debug-tools only).
#[cfg(feature = "debug-tools")]
pub mod glyph_vocabulary;
/// Headless session host + JSON query/control protocol (debug-tools only).
#[cfg(feature = "debug-tools")]
pub mod headless;
/// Opt-in render provenance for debugging screen-cell composition.
pub mod render_trace;

pub use logical_time::LogicalTime;

fn set_up_panic_hook() {
    std::panic::set_hook(Box::new(move |panic_info| {
        stdout().flush().expect("flush stdout");
        write!(stdout(), "{}", termion::screen::ToMainScreen).expect("switch to main screen");
        write!(stdout(), "{:?}", panic_info).expect("display panic info");
    }));
}

pub fn set_up_input_thread_given_sender(sender: Sender<(Instant, Event)>) {
    thread::spawn(move || {
        for c in stdin().events() {
            let evt = c.unwrap();
            sender.send((Instant::now(), evt)).unwrap();
        }
    });
}

/// Shared on/off switch between the driver loop and the input reader. The
/// reader parks while `paused`, which is how the terminal can be handed to an
/// external editor without the two splitting the user's keystrokes.
#[derive(Default)]
struct PauseInner {
    paused: bool,
    parked: bool,
}

/// Main-thread handle used to park and release the input reader.
pub struct InputPause {
    inner: Arc<(Mutex<PauseInner>, Condvar)>,
}

impl InputPause {
    fn new() -> Self {
        InputPause {
            inner: Arc::new((Mutex::new(PauseInner::default()), Condvar::new())),
        }
    }

    /// Request a pause and block until the reader confirms it is parked, so no
    /// input is consumed until [`InputPause::resume`].
    pub fn pause(&self) {
        let (lock, cv) = &*self.inner;
        let mut inner = lock.lock().unwrap();
        inner.paused = true;
        while !inner.parked {
            inner = cv.wait(inner).unwrap();
        }
    }

    /// Release the reader to consume input again.
    pub fn resume(&self) {
        let (lock, cv) = &*self.inner;
        let mut inner = lock.lock().unwrap();
        inner.paused = false;
        cv.notify_all();
    }
}

/// A `Read` over stdin that parks while paused instead of blocking forever in
/// `read`. The short `poll` timeout bounds how long [`InputPause::pause`] waits
/// for the reader to notice the request.
struct PausableInput {
    inner: Arc<(Mutex<PauseInner>, Condvar)>,
    fd: RawFd,
}

impl Read for PausableInput {
    fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
        let (lock, cv) = &*self.inner;
        loop {
            {
                let mut inner = lock.lock().unwrap();
                if inner.paused {
                    inner.parked = true;
                    cv.notify_all();
                    while inner.paused {
                        inner = cv.wait(inner).unwrap();
                    }
                    inner.parked = false;
                    continue;
                }
            }

            let mut poll_fd = libc::pollfd {
                fd: self.fd,
                events: libc::POLLIN,
                revents: 0,
            };
            let ready = unsafe { libc::poll(&mut poll_fd, 1, 50) };
            if ready < 0 {
                let error = std::io::Error::last_os_error();
                if error.kind() == std::io::ErrorKind::Interrupted {
                    continue;
                }
                return Err(error);
            }
            if ready == 0 {
                continue;
            }

            // Re-check just before consuming: a byte that arrived together with
            // the pause request is left in the tty buffer for the editor.
            if lock.lock().unwrap().paused {
                continue;
            }
            // Read straight from the fd, not through the buffered `stdin()`.
            // `poll` watches the kernel buffer, but `Stdin`'s `BufReader` can
            // hold bytes already drained from it; termion asks for the tail of a
            // multi-byte key on a second read, so a buffered read here would
            // make `poll` report "not ready" while the needed byte sits in the
            // `BufReader`, delaying every escape sequence by a keypress.
            let n = unsafe { libc::read(self.fd, buf.as_mut_ptr().cast(), buf.len()) };
            if n < 0 {
                let error = std::io::Error::last_os_error();
                if error.kind() == std::io::ErrorKind::Interrupted {
                    continue;
                }
                return Err(error);
            }
            return Ok(n as usize);
        }
    }
}

pub fn set_up_input_thread() -> (Receiver<(Instant, Event)>, InputPause) {
    let (tx, rx) = channel();
    let pause = InputPause::new();
    let reader = PausableInput {
        inner: pause.inner.clone(),
        fd: stdin().as_raw_fd(),
    };
    thread::spawn(move || {
        for c in reader.events() {
            let evt = c.unwrap();
            tx.send((Instant::now(), evt)).unwrap();
        }
    });
    (rx, pause)
}

pub const DEFAULT_MAP_NAME: &str = "cubes";

pub fn set_up_map_by_name(game: &mut Game, map_name: Option<&str>) {
    // A `maps/<name>.json` recipe takes precedence; maps own their board size
    // and are independent of the terminal. With no `--map`, the default is a
    // recipe too.
    let name = map_name.unwrap_or(DEFAULT_MAP_NAME);
    if let Some(map) = game::map_file::load_map_file(name) {
        game.apply_map_file(&map);
        return;
    }
    match name {
        "racetrack" => game.set_up_portal_cube_racetrack_map(),
        "hallways" => game.set_up_portal_pair_hallways_map(),
        "numbered-boxes" => game.set_up_numbered_boxes_map(),
        unknown => {
            panic!("Unknown map '{unknown}'. Known maps: cubes, space-cubes, giant-staircase, pillars, racetrack, hallways, numbered-boxes, portals-and-death-cubes-demo.")
        }
    }
}

/// FOV performance toggles (see docs/PERFORMANCE.md). The cache is on by
/// default; `radius` optionally overrides the player's sight radius.
/// The game binary exposes `--no-fov-cache` / `--fov-radius <n>`.
#[derive(Clone, Copy, Debug)]
pub struct FovToggles {
    /// Cache the player FOV per player square.
    pub cache: bool,
    /// Override the player's sight radius in squares.
    pub radius: Option<u32>,
}

impl Default for FovToggles {
    fn default() -> Self {
        FovToggles {
            cache: true,
            radius: None,
        }
    }
}

pub fn do_everything(
    map_name: Option<String>,
    load_path: Option<PathBuf>,
    fov_toggles: FovToggles,
    debug_socket: Option<PathBuf>,
) {
    let (width, height) = termion::terminal_size().unwrap();

    let mut game = match &load_path {
        Some(dir) => match load_snapshot_game(dir) {
            Ok(game) => game,
            Err(error) => {
                eprintln!("Could not load snapshot: {error}");
                return;
            }
        },
        None => {
            let mut game = Game::new(width, height, LogicalTime::ZERO);
            // Maps set their own board size and player start; this provisional
            // placement only matters for map-less use.
            game.place_player(point2(width as i32 / 4, height as i32 / 2));
            set_up_map_by_name(&mut game, map_name.as_deref());
            game
        }
    };
    game.set_fov_cache_enabled(fov_toggles.cache);
    if let Some(radius) = fov_toggles.radius {
        game.set_player_sight_radius(radius);
    }
    game.set_hud_enabled(true);
    let mut terminal_size = (width, height);
    if (game.graphics().screen.terminal_width, game.graphics().screen.terminal_height)
        != terminal_size
    {
        game.resize_terminal(width, height);
    }
    let mut input_map = InputMap::new(width, height);
    //let mut game = init_platformer_test_world(width, height);

    let writable =
        termion::cursor::HideCursor::from(MouseTerminal::from(stdout().into_raw_mode().unwrap()))
            .into_alternate_screen()
            .unwrap();

    set_up_panic_hook();

    // Separate thread for reading input; it can be parked while an external
    // editor owns the terminal.
    let (event_receiver, _input_pause) = set_up_input_thread();

    #[cfg(feature = "debug-tools")]
    let live_requests = match debug_socket.as_ref() {
        Some(path) => match crate::headless::start_unix_live_server(path.clone()) {
            Ok(receiver) => Some(receiver),
            Err(error) => {
                eprintln!("Could not start live debug socket: {error}");
                None
            }
        },
        None => None,
    };

    let mut wrapped_terminal: &mut Option<Box<dyn Write>> = &mut Some(Box::new(writable));

    //let pawn_pos = game.player_position() + LEFT_I.cast_unit() * 3; game.place_piece(Piece::pawn(), pawn_pos) .expect("Failed to place pawn");

    let _rng = rand::rngs::StdRng::seed_from_u64(5);
    //game.set_up_test_map();
    //game.set_up_labyrinth_hunt();
    //game.set_up_labyrinth_kings();
    //game.set_up_labyrinth(&mut rng);
    // game.set_up_columns();
    // game.set_up_simple_portal_map();
    // game.set_up_portal_across_wall_map(2, 0);
    // game.set_up_simple_freestanding_portal();
    // game.place_dense_horizontal_portals(
    //     game.player_square() + STEP_RIGHT * 10 + STEP_DOWN_RIGHT * 5,
    //     3,
    //     6,
    // );
    // game.set_up_vs_mini_factions();
    // game.set_up_vs_red_pawns();
    //game.set_up_upgrades_galore();
    //game.set_up_homogeneous_army(PieceType::OmniDirectionalSoldier);
    // game.set_up_vs_weak_with_pillars_and_turret_and_upgrades();
    //game.set_up_vs_arrows();

    // The one place real time enters the simulation. Everything downstream
    // consumes `LogicalTime` derived from this epoch (roadmap W.A).
    let mut epoch = Instant::now();
    let mut prev_logical_time = LogicalTime::ZERO;
    let mut input_history: Vec<InputRecord> = Vec::new();
    let mut live_frame_id: u64 = 0;
    #[cfg(feature = "debug-tools")]
    let mut live_paused = false;
    #[cfg(feature = "debug-tools")]
    let mut live_pause_started: Option<Instant> = None;
    #[cfg(feature = "debug-tools")]
    let mut live_paused_total = Duration::ZERO;
    #[cfg(feature = "debug-tools")]
    let mut live_pending_step = Duration::ZERO;
    // The issue-report overlay, if open. While it is, gameplay is frozen and
    // events are routed to it instead of the input map.
    #[cfg(feature = "report")]
    let mut report: Option<report::ReportSession> = None;
    #[cfg(feature = "report")]
    let mut report_draft: Option<report::ReportDraft> = None;
    while game.running() {
        // Keep buffers and HUD/report layout in sync with the terminal size.
        if let Ok(new_size) = termion::terminal_size() {
            if new_size != terminal_size {
                terminal_size = new_size;
                game.resize_terminal(new_size.0, new_size.1);
                input_map.resize(new_size.0, new_size.1);
                #[cfg(feature = "report")]
                if let Some(session) = report.as_mut() {
                    let draw_time = session.draw_time();
                    let mut no_writer: Option<Box<dyn Write>> = None;
                    game.draw(&mut no_writer, draw_time);
                    session.relayout_after_resize(&game);
                }
            }
        }
        // Live query/control requests are evaluated at this loop's frame
        // boundary. Pause/resume/step adjust the deterministic clock before the
        // time delta and terminal draw below; other requests answer against the
        // current state.
        #[cfg(feature = "debug-tools")]
        let live_batch: Vec<_> = live_requests
            .as_ref()
            .map(|requests| requests.try_iter().collect())
            .unwrap_or_default();

        #[cfg(feature = "debug-tools")]
        for request in &live_batch {
            let command = request.request.get("cmd").and_then(|v| v.as_str());
            match command {
                Some("set_paused") | Some("pause") | Some("resume") => {
                    let id = request.request.get("id").cloned().unwrap_or(serde_json::Value::Null);
                    let want_paused = match command {
                        Some("pause") => true,
                        Some("resume") => false,
                        _ => request
                            .request
                            .get("paused")
                            .and_then(|v| v.as_bool())
                            .unwrap_or(!live_paused),
                    };
                    if want_paused && !live_paused {
                        live_paused = true;
                        live_pause_started = Some(Instant::now());
                    } else if !want_paused && live_paused {
                        if let Some(started) = live_pause_started.take() {
                            live_paused_total += started.elapsed();
                        }
                        live_paused = false;
                    }
                    let _ = request.reply.send(serde_json::json!({
                        "protocol": crate::headless::PROTOCOL_VERSION,
                        "id": id,
                        "ok": true,
                        "result": {"paused": live_paused},
                    }));
                }
                Some("step") => {
                    let id = request.request.get("id").cloned().unwrap_or(serde_json::Value::Null);
                    let ms = request
                        .request
                        .get("ms")
                        .or_else(|| request.request.get("dt_ms"))
                        .and_then(|v| v.as_u64())
                        .unwrap_or(0);
                    live_pending_step += Duration::from_millis(ms);
                    let _ = request.reply.send(serde_json::json!({
                        "protocol": crate::headless::PROTOCOL_VERSION,
                        "id": id,
                        "ok": true,
                        "result": {"queued_ms": ms, "paused": live_paused},
                    }));
                }
                _ => {}
            }
        }

        #[cfg(feature = "debug-tools")]
        let base_elapsed = if live_paused {
            prev_logical_time.as_duration()
        } else {
            epoch.elapsed().saturating_sub(live_paused_total)
        };
        #[cfg(not(feature = "debug-tools"))]
        let base_elapsed = epoch.elapsed();
        #[cfg(feature = "debug-tools")]
        let logical_now = LogicalTime::from_duration(base_elapsed + live_pending_step);
        #[cfg(not(feature = "debug-tools"))]
        let logical_now = LogicalTime::from_duration(base_elapsed);
        #[cfg(feature = "debug-tools")]
        {
            live_pending_step = Duration::ZERO;
        }
        let delta = logical_now.saturating_duration_since(prev_logical_time);
        prev_logical_time = logical_now;
        // Stamp animations spawned while handling this iteration's input.
        game.borrow_graphics_mut().set_current_time(logical_now);

        #[cfg(feature = "debug-tools")]
        if let Some(live_requests) = live_requests.as_ref() {
            // Answer the remaining requests in this batch after control state
            // and logical time have been updated.
            let _ = live_requests;
            for request in live_batch {
                let command = request.request.get("cmd").and_then(|v| v.as_str());
                if matches!(
                    command,
                    Some("set_paused") | Some("pause") | Some("resume") | Some("step")
                ) {
                    continue;
                }
                let response = crate::headless::handle_live_request(
                    &mut game,
                    &mut input_map,
                    logical_now,
                    live_frame_id,
                    live_paused,
                    map_name.as_deref(),
                    request.request,
                );
                let _ = request.reply.send(response);
            }
        }

        #[cfg(feature = "report")]
        let mut file_requested = false;

        // Drain the queue first, collapsing consecutive mouse-motion events to
        // the latest position. A fast drag otherwise queues a repaint per motion
        // event and the overlay lags behind the cursor. Non-motion events (and
        // key/click ordering) are preserved.
        let mut events: Vec<(Instant, Event)> = Vec::new();
        for (event_time, event) in event_receiver.try_iter() {
            if matches!(event, Event::Mouse(MouseEvent::Hold(..))) {
                if let Some(last) = events.last_mut() {
                    if matches!(last.1, Event::Mouse(MouseEvent::Hold(..))) {
                        *last = (event_time, event);
                        continue;
                    }
                }
            }
            events.push((event_time, event));
        }

        for (event_time, event) in events {
            let had_status = game.status_message().is_some();
            if had_status {
                game.clear_status_message();
            }
            // While the report is open, it owns the input; report events are
            // not gameplay input, so they are not recorded for replay.
            #[cfg(feature = "report")]
            if let Some(session) = report.as_mut() {
                match session.handle_event(&game, event) {
                    report::ReportAction::None => {}
                    report::ReportAction::Cancel => {
                        if let Some(session) = report.take() {
                            report_draft = Some(session.into_draft());
                        }
                        game.borrow_graphics_mut().screen.force_redraw();
                    }
                    report::ReportAction::File => file_requested = true,
                }
                continue;
            }

            #[cfg(feature = "report")]
            if event == Event::Key(SNAPSHOT_KEY) {
                if had_status {
                    let mut no_writer: Option<Box<dyn Write>> = None;
                    game.draw(&mut no_writer, logical_now);
                }
                report = Some(report::ReportSession::open_with_draft(
                    &game,
                    report_draft.take(),
                ));
                continue;
            }

            input_history.push(InputRecord {
                millis_from_start: event_time.duration_since(epoch).as_millis(),
                event: event.clone(),
            });

            input_map.handle_event(&mut game, event);

            game.tick_game_logic();
        }

        // Freeze the world while the report is open: no realtime tick and no
        // re-render, so `screen_buffer` keeps the un-altered frame the snapshot
        // captures.
        #[cfg(feature = "report")]
        let report_open = report.is_some();
        #[cfg(not(feature = "report"))]
        let report_open = false;
        if !report_open {
            game.tick_realtime_effects(delta);
            game.draw(&mut wrapped_terminal, logical_now);
            live_frame_id = live_frame_id.wrapping_add(1);
        }

        // Filing: create the numbered dir + snapshot, then wrap the typed
        // description and flags in.
        #[cfg(feature = "report")]
        if file_requested {
            let result = report
                .as_ref()
                .map(|session| report::finish_issue(&game, &input_history, map_name.as_deref(), session));
            match result {
                Some(Ok(dir)) => {
                    report = None;
                    report_draft = None;
                    let name = dir
                        .file_name()
                        .and_then(|name| name.to_str())
                        .unwrap_or("?");
                    game.set_status_message(format!("Filed issue {name}"));
                    game.borrow_graphics_mut().screen.force_redraw();
                }
                Some(Err(error)) => {
                    if let Some(session) = report.as_mut() {
                        session.set_status_message(format!("Submit failed: {error}"));
                    }
                }
                None => {}
            }
        }

        // Draw the overlay straight to the terminal (not into `screen_buffer`).
        #[cfg(feature = "report")]
        if let Some(session) = report.as_mut() {
            if let Some(terminal) = wrapped_terminal.as_mut() {
                session.draw(&game, terminal.as_mut());
            }
        }

        thread::sleep(Duration::from_millis(21));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use termion::input::TermRead;

    #[test]
    fn escape_sequence_tails_are_delivered_without_a_followup_key() {
        // A pipe stands in for the tty. Termion reads a multi-byte key like Up
        // in two steps (2 bytes, then the trailing byte); all three must come
        // back without another key. Regression for the buffered-`stdin` read
        // that parked the trailing byte in `BufReader` while `poll` watched the
        // (now empty) kernel buffer, delaying every arrow by one keypress.
        let mut fds = [0; 2];
        assert_eq!(unsafe { libc::pipe(fds.as_mut_ptr()) }, 0, "pipe");
        let (read_fd, write_fd) = (fds[0], fds[1]);

        let written = unsafe { libc::write(write_fd, b"\x1b[A".as_ptr().cast(), 3) };
        assert_eq!(written, 3, "write full Up sequence");

        let reader = PausableInput {
            inner: Arc::new((Mutex::new(PauseInner::default()), Condvar::new())),
            fd: read_fd,
        };
        let (tx, rx) = channel();
        thread::spawn(move || {
            let event = reader.events().next().expect("an event");
            let _ = tx.send(format!("{event:?}"));
        });

        let received = rx
            .recv_timeout(Duration::from_secs(2))
            .expect("trailing byte must not wait for a follow-up keypress");
        assert_eq!(received, "Ok(Key(Up))");

        unsafe {
            libc::close(read_fd);
            libc::close(write_fd);
        }
    }
}

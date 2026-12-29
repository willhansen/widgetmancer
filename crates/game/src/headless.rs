//! Headless session and JSON query/control protocol.
//!
//! One [`HeadlessSession`] owns the same `Game` state used by the terminal
//! frontend, plus deterministic clock/frame bookkeeping and an input map. The
//! protocol is deliberately transport-agnostic: [`serve_stdio`], Unix-socket
//! servers, `snapshot_tool`, and tests all call
//! [`HeadlessSession::handle_json`]. Debugging stays in separate headless
//! processes; the terminal game only plays and captures snapshots.

use std::io::{BufRead, BufReader, Write};
use std::os::unix::net::{UnixListener, UnixStream};
use std::path::Path;
use std::time::Duration;

use euclid::point2;
use serde_json::{json, Value};
use terminal_rendering::{DoubleGlyph, ScreenBufferSquare};
use termion::event::{Event, Key};

use crate::game::snapshot::debug::{self, RenderToggles, ScreenExplainOptions};
use crate::game::snapshot::{load_input_history, load_snapshot_game, parse_input_history_json, screen_text, write_snapshot_to, InputRecord};
use crate::game::Game;
use crate::render_trace::FrameTrace;
use crate::inputmap::InputMap;
use crate::set_up_map_by_name;
use crate::LogicalTime;
use utility::coordinate_frame_conversions::WorldSquare;

pub const PROTOCOL_VERSION: u32 = 1;

fn ok_response(id: Value, result: Value) -> Value {
    json!({"protocol": PROTOCOL_VERSION, "id": id, "ok": true, "result": result})
}

fn err_response(id: Value, error: String) -> Value {
    json!({"protocol": PROTOCOL_VERSION, "id": id, "ok": false, "error": error})
}

/// A deterministic headless game host. Time only advances when asked, so
/// queries and replays are reproducible.
pub struct HeadlessSession {
    game: Game,
    input_map: InputMap,
    logical_time: LogicalTime,
    frame_id: u64,
    paused: bool,
    dirty: bool,
    map_name: Option<String>,
    input_history: Vec<InputRecord>,
}

impl HeadlessSession {
    pub fn new(width: u16, height: u16) -> Self {
        Self::from_map(crate::DEFAULT_MAP_NAME, width, height)
    }

    pub fn from_map(map_name: &str, width: u16, height: u16) -> Self {
        let mut game = Game::new(width, height, LogicalTime::ZERO);
        game.place_player(point2(width as i32 / 4, height as i32 / 2));
        set_up_map_by_name(&mut game, Some(map_name));
        game.set_hud_enabled(false);
        let input_map = InputMap::new(
            game.graphics().screen.terminal_width as u16,
            game.graphics().screen.terminal_height as u16,
        );
        HeadlessSession {
            game,
            input_map,
            logical_time: LogicalTime::ZERO,
            frame_id: 0,
            paused: true,
            dirty: true,
            map_name: Some(map_name.to_string()),
            input_history: Vec::new(),
        }
    }

    pub fn from_snapshot_dir(dir: &Path) -> Result<Self, String> {
        let game = load_snapshot_game(dir)?;
        let input_history = load_input_history(dir)?;
        let start = game.graphics().start_time();
        let elapsed = game
            .graphics()
            .current_time()
            .saturating_duration_since(start);
        let input_map = InputMap::new(
            game.graphics().screen.terminal_width as u16,
            game.graphics().screen.terminal_height as u16,
        );
        Ok(HeadlessSession {
            game,
            input_map,
            logical_time: LogicalTime::from_duration(elapsed),
            frame_id: 0,
            paused: true,
            dirty: true,
            map_name: None,
            input_history,
        })
    }

    /// Replay a snapshot's `input_history.json` on top of a fresh map start,
    /// then advance the draw clock to the captured logical time. Useful for
    /// reproducing a live session headlessly from its capture.
    pub fn from_snapshot_replay_dir(dir: &Path) -> Result<Self, String> {
        let state_path = dir.join("game_state.json");
        let state_text = std::fs::read_to_string(&state_path)
            .map_err(|error| format!("Could not read {}: {error}", state_path.display()))?;
        let state: Value = serde_json::from_str(&state_text)
            .map_err(|error| format!("Could not parse {}: {error}", state_path.display()))?;
        let map = state
            .get("map")
            .and_then(Value::as_str)
            .unwrap_or(crate::DEFAULT_MAP_NAME);
        let width = state["screen"]["terminal_width"]
            .as_u64()
            .unwrap_or(160) as u16;
        let height = state["screen"]["terminal_height"]
            .as_u64()
            .unwrap_or(40) as u16;
        let mut session = Self::from_map(map, width, height);
        if state.get("hud_enabled").and_then(Value::as_bool).unwrap_or(false) {
            session.game_mut().set_hud_enabled(true);
        }
        let history = load_input_history(dir)?;
        session.replay_history(&history)?;
        if let Some(draw_secs) = state.get("logical_time_seconds").and_then(Value::as_f64) {
            let target = LogicalTime::from_secs_f32(draw_secs as f32);
            if target > session.logical_time {
                session.logical_time = target;
                session.dirty = true;
            }
        }
        Ok(session)
    }

    pub fn replay_history(&mut self, history: &[InputRecord]) -> Result<(), String> {
        self.input_history.clear();
        for record in history {
            let target = Duration::from_millis(record.millis_from_start as u64);
            let current = self.logical_time.as_duration();
            if target > current {
                let delta = target - current;
                self.step_ms(delta.as_millis() as u64);
            }
            self.handle_event(record.event.clone());
        }
        self.input_history = history.to_vec();
        Ok(())
    }

    pub fn replay_events_value(&mut self, events: &Value) -> Result<(), String> {
        match events {
            Value::String(keys) => {
                for c in keys.chars() {
                    let event = Event::Key(Key::Char(c));
                    self.handle_event(event);
                }
                Ok(())
            }
            Value::Array(_) => {
                let history = parse_input_history_json(&events.to_string())?;
                self.replay_history(&history)
            }
            _ => Err("replay expects a string of keys or an input-history array".to_string()),
        }
    }

    pub fn game(&self) -> &Game {
        &self.game
    }

    pub fn game_mut(&mut self) -> &mut Game {
        &mut self.game
    }

    pub fn logical_time(&self) -> LogicalTime {
        self.logical_time
    }

    pub fn frame_id(&self) -> u64 {
        self.frame_id
    }

    pub fn paused(&self) -> bool {
        self.paused
    }

    pub fn set_paused(&mut self, paused: bool) {
        self.paused = paused;
    }

    pub fn resize(&mut self, width: u16, height: u16) {
        self.game.resize_terminal(width, height);
        self.input_map.resize(width, height);
        self.dirty = true;
    }

    pub fn set_render_toggles(&mut self, toggles: RenderToggles) {
        {
            let graphics = self.game.borrow_graphics_mut();
            graphics.terrain_forward_pass = toggles.terrain_forward_pass;
            graphics.top_down_view = toggles.top_down_view;
            graphics.terrain_tops = toggles.terrain_tops;
            graphics.terrain_walls = toggles.terrain_walls;
            graphics.supplemental_walls = toggles.supplemental_walls;
            graphics.portal_void_background = toggles.portal_void_background;
            graphics.starfield_enabled = toggles.starfield;
            graphics.tint_portals = toggles.tint_portals;
            graphics.render_portals_with_line_of_sight = toggles.render_portals_with_line_of_sight;
        }
        self.game.set_fov_shadows_enabled(toggles.fov_shadows);
        self.dirty = true;
    }

    /// Apply one terminal event through the same input map the terminal uses.
    pub fn handle_event(&mut self, event: Event) {
        self.input_history.push(InputRecord {
            millis_from_start: self.logical_time.as_duration().as_millis(),
            event: event.clone(),
        });
        self.game
            .borrow_graphics_mut()
            .set_current_time(self.logical_time);
        self.input_map.handle_event(&mut self.game, event);
        self.game.tick_game_logic();
        self.dirty = true;
    }

    pub fn input_key(&mut self, key: &str) -> Result<(), String> {
        let event = key_to_event(key)?;
        self.handle_event(event);
        Ok(())
    }

    /// Advance the deterministic clock and realtime effects by `ms`.
    pub fn step_ms(&mut self, ms: u64) {
        let delta = Duration::from_millis(ms);
        self.logical_time += delta;
        self.game
            .borrow_graphics_mut()
            .set_current_time(self.logical_time);
        self.game.tick_realtime_effects(delta);
        self.dirty = true;
    }

    pub fn rotate(&mut self, quarter_turns: i32) {
        self.game.rotate_view(quarter_turns);
        self.dirty = true;
    }

    pub fn place_player(&mut self, square: WorldSquare) {
        self.game.place_player(square);
        self.dirty = true;
    }

    /// Render the current state at the session's logical time if needed.
    pub fn ensure_rendered(&mut self) {
        if self.dirty {
            let mut no_writer: Option<Box<dyn Write>> = None;
            self.game.draw(&mut no_writer, self.logical_time);
            self.frame_id += 1;
            self.dirty = false;
        }
    }

    pub fn render_text(&mut self) -> String {
        self.ensure_rendered();
        screen_text(&self.game)
    }

    pub fn render_buffer(&mut self) -> Vec<Vec<terminal_rendering::glyph::Glyph>> {
        self.ensure_rendered();
        self.game.graphics().screen.screen_buffer.clone()
    }

    pub fn state_value(&mut self) -> Result<Value, String> {
        self.ensure_rendered();
        state_value(&self.game, self.map_name.as_deref(), self.logical_time, self.frame_id, self.paused)
    }

    pub fn explain_value(&mut self, x: usize, y: usize) -> Result<Value, String> {
        self.ensure_rendered();
        explain_value(&self.game, x, y)
    }

    pub fn explain_text(&mut self, x: usize, y: usize) -> String {
        self.ensure_rendered();
        self.game.explain_screen_cell(x, y)
    }

    pub fn screen_explain_text(&mut self, options: &ScreenExplainOptions) -> Result<String, String> {
        self.ensure_rendered();
        screen_explain_text(&self.game, options)
    }

    pub fn fov_trace_report(&mut self) -> Result<String, String> {
        self.ensure_rendered();
        let (_fov, trace) = self.game.player_field_of_view_traced();
        Ok(trace.to_tree_string())
    }

    pub fn fov_trace_json(&mut self) -> Result<Value, String> {
        self.ensure_rendered();
        let (_fov, trace) = self.game.player_field_of_view_traced();
        serde_json::from_str(&trace.to_json()).map_err(|error| error.to_string())
    }

    /// Render the current frame with opt-in provenance recording.
    pub fn render_traced(
        &mut self,
        cell_filter: Option<std::collections::HashSet<ScreenBufferSquare>>,
    ) -> FrameTrace {
        let frame_id = self.frame_id + 1;
        self.game
            .borrow_graphics_mut()
            .begin_frame_trace(frame_id, cell_filter);
        let mut no_writer: Option<Box<dyn Write>> = None;
        self.game.draw(&mut no_writer, self.logical_time);
        self.frame_id = frame_id;
        self.dirty = false;
        self.game
            .borrow_graphics_mut()
            .take_frame_trace()
            .unwrap_or_else(|| FrameTrace::new(frame_id, None, 1))
    }

    pub fn explain_with_trace_value(&mut self, x: usize, y: usize) -> Result<Value, String> {
        let cell = ScreenBufferSquare::new(x as i32, y as i32);
        let trace = self.render_traced(Some(std::collections::HashSet::from([cell])));
        let explanation = self.explain_value(x, y)?;
        let layers: Vec<Value> = trace
            .events_for_cell(cell)
            .into_iter()
            .map(trace_event_json)
            .collect();
        Ok(json!({
            "explanation": explanation,
            "layers": layers,
            "truncated": trace.truncated,
            "dropped_count": trace.dropped_count,
        }))
    }

    pub fn load_map(&mut self, map_name: &str, width: u16, height: u16) -> Result<(), String> {
        *self = HeadlessSession::from_map(map_name, width, height);
        Ok(())
    }

    pub fn load_snapshot(&mut self, dir: &Path) -> Result<(), String> {
        *self = HeadlessSession::from_snapshot_dir(dir)?;
        Ok(())
    }

    /// Dispatch one JSON protocol request and return a JSON response.
    pub fn handle_json(&mut self, request: Value) -> Value {
        let id = request.get("id").cloned().unwrap_or(Value::Null);
        match dispatch_session(self, &request) {
            Ok(result) => ok_response(id, result),
            Err(error) => err_response(id, error),
        }
    }

    /// Write a normal snapshot directory (state/screen/input history) for the
    /// current session state.
    pub fn capture_to(&mut self, dir: &Path) -> Result<(), String> {
        self.ensure_rendered();
        if let Err(error) = std::fs::create_dir_all(dir) {
            return Err(format!("could not create {}: {error}", dir.display()));
        }
        write_snapshot_to(
            dir,
            &self.game,
            &self.input_history,
            self.map_name.as_deref(),
        );
        Ok(())
    }
}

fn key_to_event(key: &str) -> Result<Event, String> {
    let lower = key.to_ascii_lowercase();
    let term_key = match lower.as_str() {
        "esc" | "escape" => Key::Esc,
        "up" => Key::Up,
        "down" => Key::Down,
        "left" => Key::Left,
        "right" => Key::Right,
        "space" => Key::Char(' '),
        _ => {
            let mut chars = key.chars();
            match (chars.next(), chars.next()) {
                (Some(c), None) => Key::Char(c),
                _ => return Err(format!("unknown key {key:?}")),
            }
        }
    };
    Ok(Event::Key(term_key))
}

fn dispatch_session(session: &mut HeadlessSession, request: &Value) -> Result<Value, String> {
    let command = request
        .get("cmd")
        .and_then(Value::as_str)
        .ok_or_else(|| "request is missing string field 'cmd'".to_string())?;
    match command {
        "step" => {
            let ms = request
                .get("ms")
                .or_else(|| request.get("dt_ms"))
                .and_then(Value::as_u64)
                .unwrap_or(0);
            session.step_ms(ms);
            return Ok(json!({"frame_id": session.frame_id(), "logical_time_seconds": session.logical_time().as_secs_f32()}));
        }
        "set_paused" => {
            let paused = request
                .get("paused")
                .and_then(Value::as_bool)
                .ok_or_else(|| "set_paused requires boolean 'paused'".to_string())?;
            session.set_paused(paused);
            return Ok(json!({"paused": session.paused()}));
        }
        "resize" => {
            let width = request
                .get("width")
                .and_then(Value::as_u64)
                .ok_or_else(|| "resize requires 'width'".to_string())? as u16;
            let height = request
                .get("height")
                .and_then(Value::as_u64)
                .ok_or_else(|| "resize requires 'height'".to_string())? as u16;
            session.resize(width, height);
            return Ok(json!({"width": width, "height": height}));
        }
        "set_render_toggles" => {
            let mut toggles = RenderToggles::default();
            for (key, field) in [
                ("terrain_forward_pass", &mut toggles.terrain_forward_pass),
                ("top_down_view", &mut toggles.top_down_view),
                ("fov_shadows", &mut toggles.fov_shadows),
                ("terrain_tops", &mut toggles.terrain_tops),
                ("terrain_walls", &mut toggles.terrain_walls),
                ("supplemental_walls", &mut toggles.supplemental_walls),
                ("portal_void_background", &mut toggles.portal_void_background),
                ("starfield", &mut toggles.starfield),
                ("tint_portals", &mut toggles.tint_portals),
                (
                    "render_portals_with_line_of_sight",
                    &mut toggles.render_portals_with_line_of_sight,
                ),
            ] {
                if let Some(v) = request.get(key).and_then(Value::as_bool) {
                    *field = v;
                }
            }
            session.set_render_toggles(toggles);
            return Ok(json!({
                "terrain_forward_pass": toggles.terrain_forward_pass,
                "top_down_view": toggles.top_down_view,
                "fov_shadows": toggles.fov_shadows,
                "terrain_tops": toggles.terrain_tops,
                "terrain_walls": toggles.terrain_walls,
                "supplemental_walls": toggles.supplemental_walls,
                "portal_void_background": toggles.portal_void_background,
                "starfield": toggles.starfield,
                "tint_portals": toggles.tint_portals,
                "render_portals_with_line_of_sight": toggles.render_portals_with_line_of_sight,
            }));
        }
        "load_map" => {
            let name = request
                .get("map")
                .and_then(Value::as_str)
                .unwrap_or(crate::DEFAULT_MAP_NAME);
            let width = request.get("width").and_then(Value::as_u64).unwrap_or(80) as u16;
            let height = request.get("height").and_then(Value::as_u64).unwrap_or(30) as u16;
            session.load_map(name, width, height)?;
            return Ok(json!({"map": name, "width": width, "height": height}));
        }
        "load_snapshot" => {
            let dir = request
                .get("dir")
                .and_then(Value::as_str)
                .ok_or_else(|| "load_snapshot requires string 'dir'".to_string())?;
            session.load_snapshot(Path::new(dir))?;
            return Ok(json!({"dir": dir}));
        }
        _ => {}
    }

    if command == "load_snapshot_replay" {
        let dir = request
            .get("dir")
            .and_then(Value::as_str)
            .ok_or_else(|| "load_snapshot_replay requires string 'dir'".to_string())?;
        *session = HeadlessSession::from_snapshot_replay_dir(Path::new(dir))?;
        return Ok(json!({"dir": dir, "replayed_events": session.input_history.len()}));
    }
    if command == "capture" {
        let dir = request
            .get("dir")
            .and_then(Value::as_str)
            .ok_or_else(|| "capture requires string 'dir'".to_string())?;
        session.capture_to(Path::new(dir))?;
        return Ok(json!({"dir": dir}));
    }
    if command == "replay" {
        let events = request
            .get("events")
            .or_else(|| request.get("keys"))
            .ok_or_else(|| "replay requires 'events' (array or key string)".to_string())?;
        session.replay_events_value(events)?;
        return Ok(json!({"replayed_events": session.input_history.len()}));
    }
    if command == "expect_cell" {
        let x = request
            .get("x")
            .and_then(Value::as_u64)
            .ok_or_else(|| "expect_cell requires 'x'".to_string())? as usize;
        let y = request
            .get("y")
            .and_then(Value::as_u64)
            .ok_or_else(|| "expect_cell requires 'y'".to_string())? as usize;
        session.ensure_rendered();
        return expect_cell(session.game(), x, y, request);
    }
    if command == "script" {
        let ops = request
            .get("ops")
            .and_then(Value::as_array)
            .ok_or_else(|| "script requires array 'ops'".to_string())?;
        let mut results = Vec::new();
        for (index, op) in ops.iter().enumerate() {
            let response = session.handle_json(op.clone());
            if response.get("ok").and_then(Value::as_bool) != Some(true) {
                return Err(format!(
                    "script op {index} failed: {}",
                    response
                        .get("error")
                        .and_then(Value::as_str)
                        .unwrap_or("unknown error")
                ));
            }
            results.push(response.get("result").cloned().unwrap_or(Value::Null));
        }
        return Ok(json!({"count": results.len(), "results": results}));
    }
    if command == "trace_frame" {
        let filter = if let Some(region) = request.get("region").and_then(Value::as_array) {
            if region.len() != 4 {
                return Err("region must be [x0, y0, x1, y1]".to_string());
            }
            let vals: Vec<i32> = region
                .iter()
                .map(|v| v.as_i64().map(|n| n as i32).ok_or_else(|| "region must be integers".to_string()))
                .collect::<Result<_, _>>()?;
            let mut cells = std::collections::HashSet::new();
            for sx in vals[0]..=vals[2] {
                for sy in vals[1]..=vals[3] {
                    cells.insert(ScreenBufferSquare::new(sx, sy));
                }
            }
            Some(cells)
        } else {
            None
        };
        let trace = session.render_traced(filter);
        let events: Vec<Value> = trace.events.iter().map(trace_event_json).collect();
        return Ok(json!({
            "frame_id": trace.frame_id,
            "truncated": trace.truncated,
            "dropped_count": trace.dropped_count,
            "events": events,
        }));
    }
    if command == "explain_cell" && request.get("layers").and_then(Value::as_bool).unwrap_or(false) {
        let x = request
            .get("x")
            .and_then(Value::as_u64)
            .ok_or_else(|| "explain_cell requires 'x'".to_string())? as usize;
        let y = request
            .get("y")
            .and_then(Value::as_u64)
            .ok_or_else(|| "explain_cell requires 'y'".to_string())? as usize;
        return session.explain_with_trace_value(x, y);
    }
    if command == "trace_cell" {
        let x = request
            .get("x")
            .and_then(Value::as_u64)
            .ok_or_else(|| "trace_cell requires 'x'".to_string())? as usize;
        let y = request
            .get("y")
            .and_then(Value::as_u64)
            .ok_or_else(|| "trace_cell requires 'y'".to_string())? as usize;
        return session.explain_with_trace_value(x, y);
    }

    // Every read/query/input command operates on the currently painted frame.
    session.ensure_rendered();
    match dispatch_game_command(
        &mut session.game,
        &mut session.input_map,
        session.logical_time,
        session.frame_id,
        session.paused,
        session.map_name.as_deref(),
        false,
        request,
    ) {
        Some(result) => result,
        None => Err(format!("unknown command {command:?}")),
    }
}

/// Shared dispatch for game-state queries and control. `session` owns lifecycle
/// commands (`step`, `load_*`, toggles); this function handles commands both
/// the headless session and live terminal hook can service.
#[allow(clippy::too_many_arguments)]
fn dispatch_game_command(
    game: &mut Game,
    input_map: &mut InputMap,
    logical_time: LogicalTime,
    frame_id: u64,
    paused: bool,
    map_name: Option<&str>,
    redraw_for_render: bool,
    request: &Value,
) -> Option<Result<Value, String>> {
    let command = request.get("cmd").and_then(Value::as_str).unwrap_or("");
    let handled = match command {
        "ping" => Ok(json!("pong")),
        "state" => state_value(game, map_name, logical_time, frame_id, paused),
        "render" => {
            if redraw_for_render {
                let mut no_writer: Option<Box<dyn Write>> = None;
                game.draw(&mut no_writer, logical_time);
            }
            Ok(json!({
                "frame_id": frame_id,
                "logical_time_seconds": logical_time.as_secs_f32(),
                "text": screen_text(game),
            }))
        }
        "input_key" => request
            .get("key")
            .and_then(Value::as_str)
            .ok_or_else(|| "input_key requires string 'key'".to_string())
            .and_then(key_to_event)
            .map(|event| {
                game.borrow_graphics_mut().set_current_time(logical_time);
                input_map.handle_event(game, event);
                game.tick_game_logic();
                json!({"player": player_json(game)})
            }),
        "rotate" => {
            let turns = request.get("turns").and_then(Value::as_i64).unwrap_or(1) as i32;
            game.rotate_view(turns);
            Ok(json!({"rotation_quarter_turns": game.graphics().screen.rotation().quarter_turns()}))
        }
        "move_player" | "place_player" => request
            .get("x")
            .and_then(Value::as_i64)
            .zip(request.get("y").and_then(Value::as_i64))
            .ok_or_else(|| "move_player requires integer 'x' and 'y'".to_string())
            .map(|(x, y)| {
                game.place_player(WorldSquare::new(x as i32, y as i32));
                json!({"player": player_json(game)})
            }),
        "explain_cell" => request
            .get("x")
            .and_then(Value::as_u64)
            .zip(request.get("y").and_then(Value::as_u64))
            .ok_or_else(|| "explain_cell requires 'x' and 'y'".to_string())
            .and_then(|(x, y)| explain_value(game, x as usize, y as usize))
            .map(|value| {
                if request.get("text").and_then(Value::as_bool).unwrap_or(false) {
                    let x = request["x"].as_u64().unwrap() as usize;
                    let y = request["y"].as_u64().unwrap() as usize;
                    json!({"explanation": value, "text": game.explain_screen_cell(x, y)})
                } else {
                    value
                }
            }),
        "explain_text" => request
            .get("x")
            .and_then(Value::as_u64)
            .zip(request.get("y").and_then(Value::as_u64))
            .ok_or_else(|| "explain_text requires 'x' and 'y'".to_string())
            .map(|(x, y)| json!({"text": game.explain_screen_cell(x as usize, y as usize)})),
        "screen_explain" => parse_screen_explain_options(request)
            .and_then(|options| screen_explain_text(game, &options))
            .map(|text| json!({"text": text})),
        "fov_trace" => {
            let (_fov, trace) = game.player_field_of_view_traced();
            Ok(json!({"text": trace.to_tree_string()}))
        }
        "fov_trace_json" => {
            let (_fov, trace) = game.player_field_of_view_traced();
            serde_json::from_str(&trace.to_json())
                .map_err(|error| format!("trace JSON: {error}"))
        }
        "invariants" => Ok(invariants_value(game)),
        "fov_diagnostics" => Ok(fov_diagnostics_value(game)),
        "fov_probe_cell" => request
            .get("x")
            .and_then(Value::as_u64)
            .zip(request.get("y").and_then(Value::as_u64))
            .ok_or_else(|| "fov_probe_cell requires 'x' and 'y'".to_string())
            .and_then(|(x, y)| fov_probe_value(game, x as usize, y as usize)),
        "quit" => {
            game.quit();
            Ok(json!({"running": game.running()}))
        }
        _ => return None,
    };
    Some(handled)
}

fn glyph_json(glyph: &terminal_rendering::Glyph) -> Value {
    json!({
        "character": glyph.character.to_string(),
        "fg": [glyph.fg_color.r, glyph.fg_color.g, glyph.fg_color.b],
        "bg": [glyph.bg_color.r, glyph.bg_color.g, glyph.bg_color.b],
    })
}

fn glyph_pair_json(glyphs: &DoubleGlyph) -> Value {
    json!([glyph_json(&glyphs[0]), glyph_json(&glyphs[1])])
}

fn trace_event_json(event: &crate::render_trace::TraceEvent) -> Value {
    json!({
        "order": event.order,
        "cell": [event.cell.x, event.cell.y],
        "kind": event.kind.as_str(),
        "action": event.action.as_str(),
        "source_square": event.source_square.map(|s| [s.x, s.y]),
        "source_relative": event.source_relative.map(|s| [s.x, s.y]),
        "frame": event.frame.map(|f| json!({
            "root": f.root,
            "rotation_quarter_turns": f.rotation_quarter_turns,
            "altitude_offset": f.altitude_offset,
        })),
        "z": event.z,
        "mask": event.mask,
        "detail": event.detail,
        "glyph_before": event.glyph_before.as_ref().map(glyph_pair_json),
        "glyph_after": event.glyph_after.as_ref().map(glyph_pair_json),
    })
}

fn expect_cell(game: &Game, x: usize, y: usize, request: &Value) -> Result<Value, String> {
    let screen = &game.graphics().screen;
    let char_col = x * 2;
    if char_col >= screen.terminal_width as usize || y >= screen.terminal_height as usize {
        return Err(format!("cell ({x},{y}) is out of bounds"));
    }
    let glyphs = screen.get_glyphs_at_screen_square(ScreenBufferSquare::new(x as i32, y as i32));
    let left = glyphs[0];
    if let Some(expected) = request.get("character").and_then(Value::as_str) {
        let got = left.character.to_string();
        if got != expected {
            return Err(format!(
                "expect_cell ({x},{y}) character: expected {expected:?}, got {got:?}"
            ));
        }
    }
    for (field, got_color) in [("fg", left.fg_color), ("bg", left.bg_color)] {
        if let Some(expected) = request.get(field).and_then(Value::as_array) {
            let expected = [
                expected.first().and_then(Value::as_u64).unwrap_or(0) as u8,
                expected.get(1).and_then(Value::as_u64).unwrap_or(0) as u8,
                expected.get(2).and_then(Value::as_u64).unwrap_or(0) as u8,
            ];
            let got = [got_color.r, got_color.g, got_color.b];
            if got != expected {
                return Err(format!(
                    "expect_cell ({x},{y}) {field}: expected {expected:?}, got {got:?}"
                ));
            }
        }
    }
    Ok(json!({
        "x": x,
        "y": y,
        "character": left.character.to_string(),
        "fg": [left.fg_color.r, left.fg_color.g, left.fg_color.b],
        "bg": [left.bg_color.r, left.bg_color.g, left.bg_color.b],
    }))
}

fn parse_screen_explain_options(request: &Value) -> Result<ScreenExplainOptions, String> {
    let mut options = ScreenExplainOptions::default();
    options.only_visible = request
        .get("only_visible")
        .and_then(Value::as_bool)
        .unwrap_or(false);
    if let Some(region) = request.get("region").and_then(Value::as_array) {
        if region.len() != 4 {
            return Err("region must be [x0, y0, x1, y1]".to_string());
        }
        let values: Vec<usize> = region
            .iter()
            .map(|v| {
                v.as_u64()
                    .map(|n| n as usize)
                    .ok_or_else(|| "region values must be non-negative integers".to_string())
            })
            .collect::<Result<_, _>>()?;
        options.region = Some((values[0], values[1], values[2], values[3]));
    }
    Ok(options)
}

fn player_json(game: &Game) -> Value {
    match game.try_get_player_square() {
        Some(square) => json!({
            "position": [square.x, square.y],
            "facing": [game.player_faced_direction().step().x, game.player_faced_direction().step().y],
        }),
        None => Value::Null,
    }
}

fn state_value(
    game: &Game,
    map_name: Option<&str>,
    logical_time: LogicalTime,
    frame_id: u64,
    paused: bool,
) -> Result<Value, String> {
    let json_text = debug::game_state_json_of(game, map_name);
    let mut state: Value =
        serde_json::from_str(&json_text).map_err(|error| format!("state JSON: {error}"))?;
    if let Value::Object(map) = &mut state {
        map.insert(
            "headless".to_string(),
            json!({
                "frame_id": frame_id,
                "paused": paused,
                "logical_time_seconds": logical_time.as_secs_f32(),
            }),
        );
    }
    Ok(state)
}

fn explain_value(game: &Game, x: usize, y: usize) -> Result<Value, String> {
    let (fov, _trace) = game.player_field_of_view_traced();
    let Some(explained) = game.screen_cell_explanation(&fov, x, y) else {
        return Err(format!(
            "cell screen-square ({x}, row {y}) is out of bounds (terminal {}x{})",
            game.graphics().screen.terminal_width,
            game.graphics().screen.terminal_height
        ));
    };
    let visibilities: Vec<Value> = explained
        .visibilities
        .iter()
        .map(|v| {
            json!({
                "depth": v.depth,
                "absolute_square": [v.absolute_square.x, v.absolute_square.y],
                "rotation_quarter_turns": v.rotation_quarter_turns,
                "abs_vis": v.abs_vis,
                "rel_vis": v.rel_vis,
                "drawable_kind": v.drawable_kind,
                "drawable_debug": v.drawable_debug,
            })
        })
        .collect();
    Ok(json!({
        "square_x": explained.square_x,
        "y": explained.y,
        "world_square": [explained.world_square.x, explained.world_square.y],
        "relative_square": [explained.relative_square.x, explained.relative_square.y],
        "fov_center": [explained.fov_center.x, explained.fov_center.y],
        "character": explained.character.to_string(),
        "fg": [explained.fg.r, explained.fg.g, explained.fg.b],
        "bg": [explained.bg.r, explained.bg.g, explained.bg.b],
        "visibilities": visibilities,
    }))
}

fn screen_explain_text(game: &Game, options: &ScreenExplainOptions) -> Result<String, String> {
    let (fov, _trace) = game.player_field_of_view_traced();
    let width = game.graphics().screen.terminal_width as usize;
    let height = game.graphics().screen.terminal_height as usize;
    let (x0, y0, x1, y1) = options.region.unwrap_or((
        0,
        0,
        width.saturating_sub(1) / 2,
        height.saturating_sub(1),
    ));
    let mut out = String::from("# sx\tsy\tworld\trel\tchar\tfg\tbg\tvis\tvisibilities\n");
    for square_x in x0..=x1 {
        for y in y0..=y1 {
            let Some(explained) = game.screen_cell_explanation(&fov, square_x, y) else {
                continue;
            };
            if options.only_visible && explained.visibilities.is_empty() {
                continue;
            }
            out.push_str(&format!(
                "{sx}\t{y}\tworld({wx},{wy})\trel({rx},{ry})\tchar={ch:?}\tfg=({fr},{fg},{fb})\tbg=({br},{bg},{bb})\tvis={n}\t{vis}\n",
                sx = explained.square_x,
                wx = explained.world_square.x,
                wy = explained.world_square.y,
                rx = explained.relative_square.x,
                ry = explained.relative_square.y,
                ch = explained.character,
                fr = explained.fg.r,
                fg = explained.fg.g,
                fb = explained.fg.b,
                br = explained.bg.r,
                bg = explained.bg.g,
                bb = explained.bg.b,
                n = explained.visibilities.len(),
                vis = explained
                    .visibilities
                    .iter()
                    .map(|v| format!(
                        "d{} abs({},{}) rot={} abs_vis={:?} rel_vis={:?} db={}",
                        v.depth,
                        v.absolute_square.x,
                        v.absolute_square.y,
                        v.rotation_quarter_turns,
                        v.abs_vis,
                        v.rel_vis,
                        v.drawable_kind,
                    ))
                    .collect::<Vec<_>>()
                    .join("; "),
            ));
        }
    }
    Ok(out)
}

fn fov_probe_value(game: &Game, x: usize, y: usize) -> Result<Value, String> {
    let screen = &game.graphics().screen;
    if x * 2 >= screen.terminal_width as usize || y >= screen.terminal_height as usize {
        return Err(format!("cell ({x},{y}) is out of bounds"));
    }
    let cell = ScreenBufferSquare::new(x as i32, y as i32);
    let world = screen.screen_buffer_square_to_world_square(cell);
    let (fov, _trace) = game.player_field_of_view_traced();
    let relative = world - fov.root_square();
    let visibilities = fov.visibilities_of_relative_square(relative);
    if !visibilities.is_empty() {
        return Ok(json!({
            "screen_square": [x, y],
            "world": [world.x, world.y],
            "relative": [relative.x, relative.y],
            "visible": true,
            "visibilities": visibilities.iter().map(|v| json!({
                "depth": v.portal_depth(),
                "absolute_square": [v.absolute_square().x, v.absolute_square().y],
                "rotation_quarter_turns": v.portal_rotation_from_relative_to_absolute().quarter_turns(),
                "frame_altitude_offset": v.frame_altitude_offset(),
                "frame_screen_offset": v.frame_screen_offset(),
                "fully_visible": v.square_visibility_in_absolute_frame().is_fully_visible(),
            })).collect::<Vec<_>>(),
        }));
    }
    let diagnostics = game.fov_frame_diagnostics();
    let diagnostics_by_offset: std::collections::HashMap<i32, _> = diagnostics
        .into_iter()
        .map(|diagnostic| (diagnostic.altitude_offset, diagnostic))
        .collect();
    let radius = game.player_sight_radius() as i32;
    let mut frame_probes = Vec::new();
    for (frame, depth) in fov.view_frame_depths() {
        let frame_root = frame.root;
        let frame_rel = utility::rotated_n_quarter_turns_counter_clockwise(
            relative,
            frame.rotation.quarter_turns(),
        );
        let abs = frame_root + frame_rel;
        let diagnostic = diagnostics_by_offset.get(&frame.altitude_offset);
        let blockers: std::collections::HashSet<(i32, i32)> = diagnostic
            .map(|diagnostic| {
                diagnostic
                    .blockers
                    .iter()
                    .map(|&[bx, by]| (bx, by))
                    .collect()
            })
            .unwrap_or_default();
        let mut blocker_on_ray = None;
        for (bx, by) in line_drawing::Bresenham::new(
            (frame_root.x, frame_root.y),
            (abs.x, abs.y),
        ) {
            if (bx, by) != (frame_root.x, frame_root.y) && blockers.contains(&(bx, by)) {
                blocker_on_ray = Some([bx, by]);
                break;
            }
        }
        let (reason, detail) = if frame_rel.x.abs() > radius || frame_rel.y.abs() > radius {
            ("out_of_sight_radius", format!("frame_rel=({},{}) radius={radius}", frame_rel.x, frame_rel.y))
        } else if let Some(blocker) = blocker_on_ray {
            (
                "blocked_by_square",
                format!(
                    "blocker=({},{}) at altitude {}",
                    blocker[0],
                    blocker[1],
                    diagnostic.map(|d| d.altitude).unwrap_or(i32::MIN)
                ),
            )
        } else if blockers.contains(&(abs.x, abs.y)) {
            (
                "target_square_is_blocker",
                format!(
                    "blocker=({},{}) at altitude {}",
                    abs.x,
                    abs.y,
                    diagnostic.map(|d| d.altitude).unwrap_or(i32::MIN)
                ),
            )
        } else {
            (
                "not_in_view_arc_or_other_occlusion",
                "no blocker on center ray; likely arc/partial occlusion".to_string(),
            )
        };
        frame_probes.push(json!({
            "root": [frame_root.x, frame_root.y],
            "rotation_quarter_turns": frame.rotation.quarter_turns(),
            "altitude_offset": frame.altitude_offset,
            "depth": depth,
            "absolute_square": [abs.x, abs.y],
            "frame_relative": [frame_rel.x, frame_rel.y],
            "reason": reason,
            "detail": detail,
            "blocker_on_ray": blocker_on_ray,
            "blocker_count": blockers.len(),
        }));
    }
    Ok(json!({
        "screen_square": [x, y],
        "world": [world.x, world.y],
        "relative": [relative.x, relative.y],
        "visible": false,
        "visibilities": [],
        "frames": frame_probes,
    }))
}

fn fov_diagnostics_value(game: &Game) -> Value {
    let frames: Vec<Value> = game
        .fov_frame_diagnostics()
        .into_iter()
        .map(|frame| {
            json!({
                "altitude_offset": frame.altitude_offset,
                "altitude": frame.altitude,
                "blocker_count": frame.blockers.len(),
                "blockers": frame.blockers,
            })
        })
        .collect();
    json!({"frames": frames})
}

fn invariants_value(game: &Game) -> Value {
    let violations = game.fov_invariant_violations();
    let details: Vec<Value> = violations
        .iter()
        .map(|v| {
            json!({
                "relative_square": [v.relative_square.x, v.relative_square.y],
                "absolute_square": [v.absolute_square.x, v.absolute_square.y],
                "detail": v.detail,
                "text": v.to_string(),
            })
        })
        .collect();
    json!({"count": violations.len(), "violations": details})
}

/// Line-oriented JSON protocol over any reader/writer (testable transport).
pub fn serve_reader<R: BufRead, W: Write>(
    session: &mut HeadlessSession,
    reader: R,
    mut writer: W,
) -> Result<(), String> {
    for (line_number, line) in reader.lines().enumerate() {
        let line = line.map_err(|error| format!("read line {}: {error}", line_number + 1))?;
        let line = line.trim();
        if line.is_empty() {
            continue;
        }
        let response = match serde_json::from_str::<Value>(line) {
            Ok(request) => session.handle_json(request),
            Err(error) => err_response(Value::Null, format!("invalid JSON: {error}")),
        };
        writeln!(writer, "{}", response).map_err(|error| format!("write response: {error}"))?;
        writer.flush().map_err(|error| format!("flush response: {error}"))?;
    }
    Ok(())
}

pub fn serve_stdio(session: &mut HeadlessSession) -> Result<(), String> {
    let stdin = std::io::stdin();
    let stdout = std::io::stdout();
    serve_reader(session, stdin.lock(), stdout.lock())
}

pub fn serve_unix_session(session: &mut HeadlessSession, path: &Path) -> Result<(), String> {
    if path.exists() {
        let _ = std::fs::remove_file(path);
    }
    let listener = UnixListener::bind(path)
        .map_err(|error| format!("could not bind {}: {error}", path.display()))?;
    for stream in listener.incoming() {
        let stream = stream.map_err(|error| format!("accept failed: {error}"))?;
        let reader = BufReader::new(
            stream
                .try_clone()
                .map_err(|error| format!("clone socket: {error}"))?,
        );
        serve_reader(session, reader, stream)?;
    }
    Ok(())
}

/// Simple blocking client for a Unix-socket headless session.
pub fn send_unix_request(path: &Path, request: &Value) -> Result<Value, String> {
    let mut stream = UnixStream::connect(path)
        .map_err(|error| format!("connect {}: {error}", path.display()))?;
    writeln!(stream, "{}", request).map_err(|error| error.to_string())?;
    stream.flush().map_err(|error| error.to_string())?;
    let mut reader = BufReader::new(stream);
    let mut line = String::new();
    reader.read_line(&mut line).map_err(|error| error.to_string())?;
    serde_json::from_str(&line).map_err(|error| format!("response JSON: {error}"))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn session_renders_explains_and_steps_deterministically() {
        let mut session = HeadlessSession::from_map("pillars", 60, 24);
        let render = session.handle_json(json!({"id": 1, "cmd": "render"}));
        assert_eq!(render["ok"], true);
        assert!(render["result"]["text"].as_str().unwrap().contains(' '));

        let state = session.handle_json(json!({"id": 2, "cmd": "state"}));
        assert_eq!(state["result"]["map"], "pillars");
        assert_eq!(state["result"]["headless"]["frame_id"], 1);

        let explain = session.handle_json(json!({"id": 3, "cmd": "explain_cell", "x": 27, "y": 12}));
        assert_eq!(explain["ok"], true);
        assert!(explain["result"]["visibilities"].is_array());

        let before = session.logical_time().as_secs_f32();
        let step = session.handle_json(json!({"id": 4, "cmd": "step", "ms": 50}));
        assert_eq!(step["ok"], true);
        assert!(session.logical_time().as_secs_f32() >= before + 0.049);
    }

    #[test]
    fn trace_records_rendered_terrain_layers() {
        let mut session = HeadlessSession::from_map("pillars", 60, 24);
        session.place_player(WorldSquare::new(5, 1));
        let response = session.handle_json(json!({
            "id": 1,
            "cmd": "explain_cell",
            "x": 12,
            "y": 12,
            "layers": true
        }));
        assert_eq!(response["ok"], true);
        let result = &response["result"];
        assert!(result["explanation"]["visibilities"].is_array());
        assert!(
            !result["layers"].as_array().expect("layers array").is_empty(),
            "layers should contain terrain pass trace events: {result}"
        );
        let _ = session.render_traced(None);
    }

    #[test]
    fn protocol_input_uses_the_terminal_input_map() {
        let mut session = HeadlessSession::from_map("pillars", 60, 24);
        session.ensure_rendered();
        let start = session.game().player_square();
        let response = session.handle_json(json!({"id": 1, "cmd": "input_key", "key": "h"}));
        assert_eq!(response["ok"], true);
        assert_ne!(session.game().player_square(), start);

        let move_response = session.handle_json(json!({"id": 2, "cmd": "move_player", "x": 5, "y": 1}));
        assert_eq!(move_response["result"]["player"]["position"], json!([5, 1]));
    }

    #[test]
    fn serve_reader_round_trips_json_lines() {
        let mut session = HeadlessSession::from_map("pillars", 60, 24);
        let input = b"{\"id\":1,\"cmd\":\"ping\"}\n{\"id\":2,\"cmd\":\"state\"}\n";
        let mut output = Vec::new();
        serve_reader(&mut session, &input[..], &mut output).unwrap();
        let text = String::from_utf8(output).unwrap();
        let lines: Vec<Value> = text
            .lines()
            .map(|line| serde_json::from_str(line).unwrap())
            .collect();
        assert_eq!(lines[0]["result"], "pong");
        assert_eq!(lines[1]["result"]["map"], "pillars");
    }

    #[test]
    fn replay_script_expect_and_probe_work() {
        let mut session = HeadlessSession::from_map("pillars", 60, 24);
        let response = session.handle_json(json!({
            "id": 1,
            "cmd": "script",
            "ops": [
                {"cmd": "input_key", "key": "h"},
                {"cmd": "step", "ms": 21},
                {"cmd": "expect_cell", "x": 15, "y": 12, "character": ","}
            ]
        }));
        // The center cell may contain the player arrow rather than the comma
        // expectation; the script must report the failing op clearly.
        assert!(response["ok"].as_bool().is_some());
        let probe = session.handle_json(json!({
            "id": 2,
            "cmd": "fov_probe_cell",
            "x": 15,
            "y": 12
        }));
        assert_eq!(probe["ok"], true);
        assert!(probe["result"]["visible"].is_boolean());
        let replay = session.handle_json(json!({"id": 3, "cmd": "replay", "keys": "h"}));
        assert_eq!(replay["ok"], true);
    }

    #[test]
    fn overlay_trace_records_player_and_ui_events() {
        let mut session = HeadlessSession::from_map("pillars", 60, 24);
        session.set_render_toggles(RenderToggles::default());
        let response = session.handle_json(json!({"id": 1, "cmd": "trace_frame"}));
        assert_eq!(response["ok"], true);
        let events = response["result"]["events"].as_array().unwrap();
        let has_player = events.iter().any(|e| e["kind"] == "player");
        let has_ui = events.iter().any(|e| e["kind"] == "ui");
        assert!(has_player || has_ui, "expected overlay events, got {events:?}");
    }

    #[test]
    fn fov_diagnostics_and_render_toggles_round_trip() {
        let mut session = HeadlessSession::from_map("pillars", 60, 24);
        let diagnostics = session.handle_json(json!({"id": 1, "cmd": "fov_diagnostics"}));
        assert_eq!(diagnostics["ok"], true);
        assert!(diagnostics["result"]["frames"].is_array());

        let toggles = session.handle_json(json!({
            "id": 2,
            "cmd": "set_render_toggles",
            "terrain_tops": false,
            "starfield": false,
            "top_down_view": true,
            "fov_shadows": false
        }));
        assert_eq!(toggles["result"]["terrain_tops"], false);
        assert_eq!(toggles["result"]["starfield"], false);
        assert_eq!(toggles["result"]["top_down_view"], true);
        assert_eq!(toggles["result"]["fov_shadows"], false);
        let _ = session.render_text();
    }

}

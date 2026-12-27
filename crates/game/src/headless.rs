//! Headless session and JSON query/control protocol.
//!
//! One [`HeadlessSession`] owns the same `Game` state used by the terminal
//! frontend, plus deterministic clock/frame bookkeeping and an input map. The
//! protocol is deliberately transport-agnostic: [`serve_stdio`], Unix-socket
//! servers, `snapshot_tool`, tests, and the live terminal query hook all call
//! [`HeadlessSession::handle_json`] (or [`handle_live_request`] for the
//! terminal-owned game).

use std::io::{BufRead, BufReader, Write};
use std::os::unix::net::{UnixListener, UnixStream};
use std::path::{Path, PathBuf};
use std::sync::mpsc::{self, Receiver, Sender};
use std::thread;
use std::time::Duration;

use euclid::point2;
use serde_json::{json, Value};
use terminal_rendering::{DoubleGlyph, ScreenBufferSquare};
use termion::event::{Event, Key};

use crate::game::snapshot::debug::{self, RenderToggles, ScreenExplainOptions};
use crate::game::snapshot::{load_snapshot_game, screen_text, write_snapshot_to, InputRecord};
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
            input_history: Vec::new(),
        })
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
        let graphics = self.game.borrow_graphics_mut();
        graphics.terrain_forward_pass = toggles.terrain_forward_pass;
        graphics.terrain_tops = toggles.terrain_tops;
        graphics.terrain_walls = toggles.terrain_walls;
        graphics.supplemental_walls = toggles.supplemental_walls;
        graphics.portal_void_background = toggles.portal_void_background;
        graphics.starfield_enabled = toggles.starfield;
        graphics.tint_portals = toggles.tint_portals;
        graphics.render_portals_with_line_of_sight = toggles.render_portals_with_line_of_sight;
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

/// A query/control request sent from a socket worker thread to the owning game
/// loop, with a channel for the JSON response.
pub struct LiveRequest {
    pub request: Value,
    pub reply: Sender<Value>,
}

/// Start a Unix-socket listener that forwards JSON requests to the live game
/// loop via a channel. The game loop must poll the returned receiver.
pub fn start_unix_live_server(path: PathBuf) -> Result<Receiver<LiveRequest>, String> {
    if path.exists() {
        let _ = std::fs::remove_file(&path);
    }
    let listener = UnixListener::bind(&path)
        .map_err(|error| format!("could not bind {}: {error}", path.display()))?;
    let (tx, rx) = mpsc::channel::<LiveRequest>();
    thread::spawn(move || {
        for stream in listener.incoming() {
            let Ok(stream) = stream else { continue };
            let tx = tx.clone();
            thread::spawn(move || handle_live_connection(stream, tx));
        }
    });
    Ok(rx)
}

fn handle_live_connection(stream: UnixStream, tx: Sender<LiveRequest>) {
    let Ok(read_stream) = stream.try_clone() else { return };
    let reader = BufReader::new(read_stream);
    let mut writer = stream;
    for line in reader.lines() {
        let Ok(line) = line else { break };
        let line = line.trim();
        if line.is_empty() {
            continue;
        }
        let response = match serde_json::from_str::<Value>(line) {
            Ok(request) => {
                let (reply_tx, reply_rx) = mpsc::channel();
                if tx.send(LiveRequest { request, reply: reply_tx }).is_err() {
                    break;
                }
                reply_rx.recv().unwrap_or_else(|_| {
                    err_response(Value::Null, "live game loop closed".to_string())
                })
            }
            Err(error) => err_response(Value::Null, format!("invalid JSON: {error}")),
        };
        if writeln!(writer, "{}", response).is_err() || writer.flush().is_err() {
            break;
        }
    }
}

/// Handle one request against the terminal-owned live game. Queries are
/// evaluated at the current frame; gameplay input goes through the same
/// `InputMap` as keyboard events.
pub fn handle_live_request(
    game: &mut Game,
    input_map: &mut InputMap,
    logical_time: LogicalTime,
    frame_id: u64,
    paused: bool,
    map_name: Option<&str>,
    request: Value,
) -> Value {
    let id = request.get("id").cloned().unwrap_or(Value::Null);
    let command = request.get("cmd").and_then(Value::as_str).unwrap_or("");
    match dispatch_game_command(
        game,
        input_map,
        logical_time,
        frame_id,
        paused,
        map_name,
        true,
        &request,
    ) {
        Some(result) => match result {
            Ok(result) => ok_response(id, result),
            Err(error) => err_response(id, error),
        },
        None => {
            let error = match command {
                "step" | "set_paused" | "set_render_toggles" | "resize" | "load_map"
                | "load_snapshot" => format!(
                    "command {command:?} is only available on --headless sessions; the live terminal session owns its clock/lifecycle"
                ),
                _ => format!("unknown command {command:?}"),
            };
            err_response(id, error)
        }
    }
}

/// Simple blocking client for a Unix-socket headless/live server.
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
    fn live_handler_shares_query_and_input_behavior() {
        let mut game = Game::new(60, 24, LogicalTime::ZERO);
        game.place_player(point2(15, 12));
        set_up_map_by_name(&mut game, Some("pillars"));
        let mut input_map = InputMap::new(60, 24);
        let explain = handle_live_request(
            &mut game,
            &mut input_map,
            LogicalTime::ZERO,
            1,
            false,
            Some("pillars"),
            json!({"id": 1, "cmd": "explain_cell", "x": 27, "y": 12}),
        );
        assert_eq!(explain["ok"], true);
        let response = handle_live_request(
            &mut game,
            &mut input_map,
            LogicalTime::ZERO,
            1,
            false,
            Some("pillars"),
            json!({"id": 2, "cmd": "input_key", "key": "h"}),
        );
        assert_eq!(response["ok"], true);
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
            "starfield": false
        }));
        assert_eq!(toggles["result"]["terrain_tops"], false);
        assert_eq!(toggles["result"]["starfield"], false);
        let _ = session.render_text();
    }

    #[test]
    fn unix_live_server_round_trips_through_channel() {
        let path = std::env::temp_dir().join(format!(
            "wm-live-test-{}.sock",
            std::process::id()
        ));
        let _ = std::fs::remove_file(&path);
        let rx = start_unix_live_server(path.clone()).expect("bind live socket");
        let mut game = Game::new(60, 24, LogicalTime::ZERO);
        game.place_player(point2(15, 12));
        set_up_map_by_name(&mut game, Some("pillars"));
        let mut input_map = InputMap::new(60, 24);
        let client_path = path.clone();
        let client = thread::spawn(move || {
            send_unix_request(&client_path, &json!({"id": 7, "cmd": "ping"}))
        });
        let live_request = rx.recv_timeout(Duration::from_secs(2)).expect("live request");
        let response = handle_live_request(
            &mut game,
            &mut input_map,
            LogicalTime::ZERO,
            1,
            false,
            Some("pillars"),
            live_request.request,
        );
        live_request.reply.send(response).unwrap();
        let response = client.join().unwrap().unwrap();
        assert_eq!(response["id"], 7);
        assert_eq!(response["result"], "pong");
        let _ = std::fs::remove_file(&path);
    }
}

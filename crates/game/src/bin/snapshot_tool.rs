//! Headless snapshot rendering and diffing. Requires the `debug-tools`
//! feature:
//!
//!     cargo run -p game --features debug-tools --bin snapshot_tool -- diff snapshot/
//!
//! Subcommands:
//!   render <dir>          print the headless render of <dir>/game_state.json
//!       --no-terrain-pass   skip the raised-terrain forward column pass
//!       --top-down          flat top-down view with no column sides
//!       --no-shadows        ignore sight blockers when computing the FOV
//!       --no-portal-tint    do not tint portal-depth views red
//!       --no-portal-los     composite portal views per absolute square
//!   screen-explain <dir>  per-screen-square FOV resolution, one TSV line each
//!       --region x0 y0 x1 y1  limit to screen-square bounds (inclusive)
//!       --only-visible        skip cells with no FOV visibility
//!   diff   <dir> [ref]    compare render against ref (default <dir>/screen.txt)
//!   bless  <dir>          overwrite <dir>/screen.txt with the render
//!   cells  <dir>          print the parsed reference grid as plain characters
//!   fov-trace <dir>       print the player's portal-recursion FOV trace
//!   fov-trace-json <dir>  the same trace as JSON
//!   explain <dir> X Y     explain how screen cell (X,Y) got its glyph
//!   invariants <dir>      FOV visibility-consistency violations
//!   visibility-pairs <dir>  per-cell multi-visibility complementarity
//!   serve <dir> [--socket <path>]  serve JSON-line headless session (stdio or Unix socket)
//!   query <socket> <json>  send one JSON request to a live/headless Unix socket
//!   capture-map <map> [--player X Y] [--rotate N] [--out dir]
//!       capture a named map as a normal snapshot directory (default snapshot/<map>)
//!   minimize <dir> X Y [out]
//!       Writes minimized JSON to `out` (default <dir>/minimized.json) and,
//!       for a `*.json` out, a loadable `<out-dir>/game_state.json` plus
//!       `<out-dir>/screen.txt` (final render) for manual visual review.
//!       --review[=<path>]   write a screen-by-screen review transcript
//!       --review-explain    include the full explain block per step
//!       --review-plain      strip ANSI colors from the transcript
//!       --crop-margin <n>   virtual-screen crop margin in squares (default 4)
//!       --no-screen-crop    disable the virtual-screen crop step
//!       --keep-portals      keep all portals instead of minimizing them

use std::env;
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use game::game::snapshot::debug;

fn glyph_pair_text(value: &serde_json::Value) -> String {
    if value.is_null() {
        return "-".to_string();
    }
    let Some(pair) = value.as_array() else {
        return value.to_string();
    };
    let chars: String = pair
        .iter()
        .map(|g| {
            g.get("character")
                .and_then(|c| c.as_str())
                .unwrap_or("?")
                .to_string()
        })
        .collect();
    let first = pair.first().and_then(|g| g.get("fg").and_then(|v| v.as_array()));
    let first_bg = pair.first().and_then(|g| g.get("bg").and_then(|v| v.as_array()));
    let color = |c: Option<&Vec<serde_json::Value>>| {
        c.map(|v| {
            format!(
                "({},{},{})",
                v.first().and_then(|x| x.as_u64()).unwrap_or(0),
                v.get(1).and_then(|x| x.as_u64()).unwrap_or(0),
                v.get(2).and_then(|x| x.as_u64()).unwrap_or(0)
            )
        })
        .unwrap_or_else(|| "?".to_string())
    };
    format!("'{}' fg{} bg{}", chars, color(first), color(first_bg))
}

fn usage_text() -> &'static str {
    "Usage: snapshot_tool <render|diff|bless|approve|approvals|review-golden|cells|heights|fov-trace|fov-trace-json|explain|screen-explain|explain-diff|invariants|visibility-pairs|render-at|render-diff-json|diff-files-json|trace-frame|simulate|verify-issues|serve|query|capture-map|minimize> <dir> [args]\n\
     \n\
     Prefer the repo-root wrapper, which rebuilds from source:\n\
     ./snapshot-tool <args>\n\
     ./snapshot-tool --help | -h | help   print this help and exit 0\n\
     \n\
     bless <dir>          overwrite <dir>/screen.txt with the render\n\
     approve <dir> [--reviewer NAME] [--note TEXT] [--regions JSON]\n\
                          record human approval and archive screen bytes\n\
     approvals [<dir>...] list approved / changed-since-approval fixtures\n\
     review-golden        page all solved golden screens plus changed approvals\n\
     explain <dir> X Y [--char-col] [--layers]   X,Y are screen-buffer squares unless --char-col\n\
     screen-explain <dir> [--region x0 y0 x1 y1] [--only-visible]\n\
     render <dir> [--no-terrain-pass] [--top-down] [--no-shadows] [--no-tops] [--no-walls] [--no-supplemental-walls] [--no-void-background] [--no-starfield] [--no-portal-tint] [--no-portal-los]\n\
     render-at <dir> [--player X Y] [--rotate N]\n\
     simulate  <dir> --keys <chars> [--render-each]\n\
     verify-issues [<dir>...]         render must match screen.txt and differ from screen.pre-fix.txt\n\
     serve <dir> [--socket <path>]   JSON-line headless session (stdio or Unix socket)\n\
     query <socket> <json>           send one JSON request to a Unix socket server\n\
     trace-frame <dir> [x0 y0 x1 y1]  JSON trace events for a region\n\
     capture-map <map> [--player X Y] [--rotate N] [--out dir] [--width W] [--height H] [--ms N]\n\
     render-diff-json <dir> [ref]      structured JSON render-vs-reference diff\n\
     diff-files-json <a> <b>           structured JSON diff of two screen-text files\n\
     \n\
     Headless JSON protocol commands accepted by serve/query:\n\
       state, render, step, input_key, rotate, move_player/place_player,\n\
       set_paused, resize, set_render_toggles, explain_cell, explain_text,\n\
       trace_cell, screen_explain, fov_trace, fov_trace_json, fov_probe_cell,\n\
       fov_diagnostics, invariants, trace_frame, expect_cell, script,\n\
       load_map, load_snapshot, load_snapshot_replay, capture, replay, quit\n\
     Example: printf '%s\\n' '{\"id\":1,\"cmd\":\"state\"}' | ./snapshot-tool serve <dir>\n\
     Full protocol and schemas: docs/HEADLESS_API.md\n\
     \n\
     Requires the `debug-tools` feature:\n\
     cargo run -p game --features debug-tools --bin snapshot_tool -- <args>"
}

fn usage() -> ExitCode {
    eprintln!("{}", usage_text());
    ExitCode::from(2)
}

fn main() -> ExitCode {
    let args: Vec<String> = env::args().skip(1).collect();
    if args
        .first()
        .is_some_and(|arg| arg == "--help" || arg == "-h" || arg == "help")
    {
        println!("{}", usage_text());
        return ExitCode::SUCCESS;
    }
    let Some(command) = args.first() else {
        return usage();
    };
    // `verify-issues` takes optional dirs and defaults to all of `snapshots/solved`.
    if command == "review-golden" {
        if args.len() > 1 {
            return usage();
        }
        let report = match debug::review_golden_report() {
            Ok(report) => report,
            Err(error) => {
                eprintln!("error: {error}");
                return ExitCode::FAILURE;
            }
        };
        return match debug::page_text(&report) {
            Ok(()) => ExitCode::SUCCESS,
            Err(error) => {
                eprintln!("error: {error}");
                ExitCode::FAILURE
            }
        };
    }
    if command == "approvals" {
        let dirs: Vec<PathBuf> = args.iter().skip(1).map(PathBuf::from).collect();
        return match debug::approvals_report(&dirs) {
            Ok(report) => {
                print!("{report}");
                ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("error: {error}");
                ExitCode::FAILURE
            }
        };
    }
    if command == "verify-issues" {
        let dirs: Vec<PathBuf> = args.iter().skip(1).map(PathBuf::from).collect();
        return match debug::verify_issues(&dirs) {
            Ok(report) => {
                print!("{report}");
                ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("{error}");
                ExitCode::FAILURE
            }
        };
    }
    if command == "query" {
        let Some(path) = args.get(1) else {
            return usage();
        };
        let json_text = args.get(2).cloned().unwrap_or_else(|| "{\"cmd\":\"state\"}".to_string());
        let request: serde_json::Value = match serde_json::from_str(&json_text) {
            Ok(request) => request,
            Err(error) => {
                eprintln!("invalid JSON: {error}");
                return ExitCode::FAILURE;
            }
        };
        return match game::headless::send_unix_request(Path::new(path), &request) {
            Ok(response) => {
                println!("{}", response);
                ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("error: {error}");
                ExitCode::FAILURE
            }
        };
    }
    if command == "capture-map" {
        let Some(map_name) = args.get(1) else {
            return usage();
        };
        let mut width: u16 = 160;
        let mut height: u16 = 40;
        let mut player: Option<(i32, i32)> = None;
        let mut rotate = 0i32;
        let mut ms = 0u64;
        let out = PathBuf::from(game::game::snapshot::debug::default_snapshot_dir())
            .join(map_name);
        let mut out_dir = out;
        let mut i = 2;
        while i < args.len() {
            match args[i].as_str() {
                "--player" if i + 2 < args.len() => {
                    let Ok(x) = args[i + 1].parse::<i32>() else { return usage() };
                    let Ok(y) = args[i + 2].parse::<i32>() else { return usage() };
                    player = Some((x, y));
                    i += 3;
                }
                "--rotate" if i + 1 < args.len() => {
                    let Ok(n) = args[i + 1].parse::<i32>() else { return usage() };
                    rotate = n;
                    i += 2;
                }
                "--out" if i + 1 < args.len() => {
                    out_dir = PathBuf::from(&args[i + 1]);
                    i += 2;
                }
                "--width" if i + 1 < args.len() => {
                    let Ok(n) = args[i + 1].parse::<u16>() else { return usage() };
                    width = n;
                    i += 2;
                }
                "--height" if i + 1 < args.len() => {
                    let Ok(n) = args[i + 1].parse::<u16>() else { return usage() };
                    height = n;
                    i += 2;
                }
                "--ms" if i + 1 < args.len() => {
                    let Ok(n) = args[i + 1].parse::<u64>() else { return usage() };
                    ms = n;
                    i += 2;
                }
                _ => return usage(),
            }
        }
        let mut session = game::headless::HeadlessSession::from_map(map_name, width, height);
        if let Some((x, y)) = player {
            session.place_player(utility::coordinate_frame_conversions::WorldSquare::new(x, y));
        }
        if rotate != 0 {
            session.rotate(rotate);
        }
        if ms > 0 {
            session.step_ms(ms);
        }
        return match session.capture_to(&out_dir) {
            Ok(()) => {
                println!("{}", out_dir.display());
                ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("error: {error}");
                ExitCode::FAILURE
            }
        };
    }
    let Some(dir) = args.get(1) else {
        return usage();
    };
    let dir = PathBuf::from(dir);

    match command.as_str() {
        "render" => {
            let mut toggles = debug::RenderToggles::default();
            for arg in args.iter().skip(2) {
                match arg.as_str() {
                    "--no-terrain-pass" => toggles.terrain_forward_pass = false,
                    "--top-down" => toggles.top_down_view = true,
                    "--no-shadows" => toggles.fov_shadows = false,
                    "--no-tops" => toggles.terrain_tops = false,
                    "--no-walls" => toggles.terrain_walls = false,
                    "--no-supplemental-walls" => toggles.supplemental_walls = false,
                    "--no-void-background" => toggles.portal_void_background = false,
                    "--no-starfield" => toggles.starfield = false,
                    "--no-portal-tint" => toggles.tint_portals = false,
                    "--no-portal-los" => toggles.render_portals_with_line_of_sight = false,
                    _ => return usage(),
                }
            }
            match debug::render_snapshot_headless_with(&dir, &toggles) {
                Ok(text) => {
                    print!("{text}");
                    ExitCode::SUCCESS
                }
                Err(error) => {
                    eprintln!("error: {error}");
                    ExitCode::FAILURE
                }
            }
        }
        "screen-explain" => {
            let mut options = debug::ScreenExplainOptions::default();
            let mut numbers: Vec<usize> = Vec::new();
            for arg in args.iter().skip(2) {
                match arg.as_str() {
                    "--only-visible" => options.only_visible = true,
                    "--region" => {}
                    other => match other.parse::<usize>() {
                        Ok(n) => numbers.push(n),
                        Err(_) => return usage(),
                    },
                }
            }
            if !numbers.is_empty() {
                if numbers.len() != 4 {
                    return usage();
                }
                options.region = Some((numbers[0], numbers[1], numbers[2], numbers[3]));
            }
            match debug::screen_explain(&dir, &options) {
                Ok(text) => {
                    print!("{text}");
                    ExitCode::SUCCESS
                }
                Err(error) => {
                    eprintln!("error: {error}");
                    ExitCode::FAILURE
                }
            }
        }
        "diff" => {
            let ref_path = args
                .get(2)
                .map(PathBuf::from)
                .unwrap_or_else(|| dir.join("screen.txt"));
            match diff_against(&dir, &ref_path) {
                Ok(code) => code,
                Err(error) => {
                    eprintln!("error: {error}");
                    ExitCode::FAILURE
                }
            }
        }
        "render-diff-json" => {
            let ref_path = args
                .get(2)
                .map(PathBuf::from)
                .unwrap_or_else(|| dir.join("screen.txt"));
            match debug::render_diff_json(&dir, &ref_path) {
                Ok(json) => {
                    println!("{}", json);
                    ExitCode::SUCCESS
                }
                Err(error) => {
                    eprintln!("error: {error}");
                    ExitCode::FAILURE
                }
            }
        }
        "diff-files-json" => {
            // This command takes two files instead of a snapshot dir.
            let (Some(a), Some(b)) = (args.get(1), args.get(2)) else {
                return usage();
            };
            match debug::diff_files_json(&PathBuf::from(a), &PathBuf::from(b)) {
                Ok(json) => {
                    println!("{}", json);
                    ExitCode::SUCCESS
                }
                Err(error) => {
                    eprintln!("error: {error}");
                    ExitCode::FAILURE
                }
            }
        }
        "bless" => match debug::bless_snapshot(&dir) {
            Ok(path) => {
                eprintln!("blessed {}", path.display());
                if let Ok(Some(status)) = debug::approval_status(&dir) {
                    if status.starts_with("CHANGED") {
                        eprintln!(
                            "warning: previously human-approved golden changed; {}",
                            status
                        );
                    }
                }
                ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("error: {error}");
                ExitCode::FAILURE
            }
        },
        "approve" => {
            let mut reviewer = std::env::var("USER")
                .or_else(|_| std::env::var("USERNAME"))
                .unwrap_or_else(|_| "unknown".to_string());
            let mut note = String::new();
            let mut regions_path: Option<PathBuf> = None;
            let mut i = 2;
            while i < args.len() {
                match args[i].as_str() {
                    "--reviewer" if i + 1 < args.len() => {
                        reviewer = args[i + 1].clone();
                        i += 2;
                    }
                    "--note" if i + 1 < args.len() => {
                        note = args[i + 1].clone();
                        i += 2;
                    }
                    "--regions" if i + 1 < args.len() => {
                        regions_path = Some(PathBuf::from(&args[i + 1]));
                        i += 2;
                    }
                    _ => return usage(),
                }
            }
            let regions: Vec<debug::GoldenRegion> = match regions_path {
                Some(path) => match std::fs::read_to_string(&path) {
                    Ok(text) => match serde_json::from_str::<serde_json::Value>(&text) {
                        Ok(value) => {
                            let Some(items) = value.as_array() else {
                                eprintln!("error: regions JSON {} must be an array", path.display());
                                return ExitCode::FAILURE;
                            };
                            let mut parsed = Vec::new();
                            for (index, item) in items.iter().enumerate() {
                                match debug::GoldenRegion::from_json(item) {
                                    Some(mut region) => {
                                        if region.number == 0 {
                                            region.number = (index + 1) as u32;
                                        }
                                        parsed.push(region)
                                    }
                                    None => {
                                        eprintln!(
                                            "error: invalid region #{} in {}",
                                            index + 1,
                                            path.display()
                                        );
                                        return ExitCode::FAILURE;
                                    }
                                }
                            }
                            parsed
                        }
                        Err(error) => {
                            eprintln!("error: bad regions JSON {}: {error}", path.display());
                            return ExitCode::FAILURE;
                        }
                    },
                    Err(error) => {
                        eprintln!("error: could not read {}: {error}", path.display());
                        return ExitCode::FAILURE;
                    }
                },
                None => Vec::new(),
            };
            match debug::approve_snapshot_with_regions(&dir, &reviewer, &note, &regions) {
                Ok(message) => {
                    println!("{message}");
                    ExitCode::SUCCESS
                }
                Err(error) => {
                    eprintln!("error: {error}");
                    ExitCode::FAILURE
                }
            }
        },
        "cells" => match debug::parse_screen_text_file(&dir.join("screen.txt")) {
            Ok(grid) => {
                for row in &grid {
                    println!("{}", row.iter().map(|c| c.character).collect::<String>());
                }
                ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("error: {error}");
                ExitCode::FAILURE
            }
        },
        "heights" => match debug::height_view(&dir) {
            Ok(text) => {
                print!("{text}");
                ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("error: {error}");
                ExitCode::FAILURE
            }
        },
        "fov-trace" => match debug::fov_trace_report(&dir) {
            Ok(report) => {
                print!("{report}");
                ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("error: {error}");
                ExitCode::FAILURE
            }
        },
        "fov-trace-json" => match debug::fov_trace_json(&dir) {
            Ok(json) => {
                println!("{json}");
                ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("error: {error}");
                ExitCode::FAILURE
            }
        },
        "serve" => {
            let mut socket = None;
            let mut i = 2;
            while i < args.len() {
                if args[i] == "--socket" {
                    socket = args.get(i + 1).map(PathBuf::from);
                    i += 2;
                } else if let Some(path) = args[i].strip_prefix("--socket=") {
                    socket = Some(PathBuf::from(path));
                    i += 1;
                } else {
                    return usage();
                }
            }
            let mut session = match game::headless::HeadlessSession::from_snapshot_dir(&dir) {
                Ok(session) => session,
                Err(error) => {
                    eprintln!("error: {error}");
                    return ExitCode::FAILURE;
                }
            };
            let result = match socket {
                Some(path) => game::headless::serve_unix_session(&mut session, &path),
                None => game::headless::serve_stdio(&mut session),
            };
            match result {
                Ok(()) => ExitCode::SUCCESS,
                Err(error) => {
                    eprintln!("error: {error}");
                    ExitCode::FAILURE
                }
            }
        }
        "minimize" => {
            let mut positionals: Vec<&String> = Vec::new();
            let mut options = debug::MinimizeOptions::default();
            let mut review: Option<debug::MinimizeReview> = None;
            let mut i = 2; // args[0] = "minimize", args[1] = dir
            while i < args.len() {
                let arg = &args[i];
                if let Some(path) = arg.strip_prefix("--review=") {
                    review = Some(debug::MinimizeReview {
                        path: Some(PathBuf::from(path)),
                        ..Default::default()
                    });
                } else if arg == "--review" {
                    review = Some(debug::MinimizeReview::default());
                } else if arg == "--review-explain" {
                    review.get_or_insert_with(Default::default).explain = true;
                } else if arg == "--review-plain" {
                    review.get_or_insert_with(Default::default).colors = false;
                } else if arg == "--no-screen-crop" {
                    options.screen_crop = false;
                } else if arg == "--keep-portals" {
                    options.keep_portals = true;
                } else if arg == "--crop-margin" {
                    i += 1;
                    match args.get(i).and_then(|value| value.parse::<u32>().ok()) {
                        Some(margin) => options.crop_margin = margin,
                        None => return usage(),
                    }
                } else if let Some(margin) = arg.strip_prefix("--crop-margin=") {
                    match margin.parse::<u32>() {
                        Ok(margin) => options.crop_margin = margin,
                        Err(_) => return usage(),
                    }
                } else {
                    positionals.push(arg);
                }
                i += 1;
            }

            let (Some(x), Some(y)) = (positionals.first(), positionals.get(1)) else {
                return usage();
            };
            let out_path = positionals
                .get(2)
                .map(PathBuf::from)
                .unwrap_or_else(|| dir.join("minimized.json"));
            match (x.parse::<usize>(), y.parse::<usize>()) {
                (Ok(x), Ok(y)) => {
                    match debug::minimize_snapshot_review(&dir, x, y, &out_path, options, review) {
                        Ok(report) => {
                            println!("{report}");
                            ExitCode::SUCCESS
                        }
                        Err(error) => {
                            eprintln!("error: {error}");
                            ExitCode::FAILURE
                        }
                    }
                }
                _ => usage(),
            }
        }
        "explain-diff" => {
            let ref_path = args
                .get(2)
                .map(PathBuf::from)
                .unwrap_or_else(|| dir.join("screen.txt"));
            let max_cells = args
                .get(3)
                .and_then(|value| value.parse::<usize>().ok())
                .unwrap_or(20);
            match debug::explain_diff(&dir, &ref_path, max_cells) {
                Ok(report) => {
                    print!("{report}");
                    ExitCode::SUCCESS
                }
                Err(error) => {
                    eprintln!("error: {error}");
                    ExitCode::FAILURE
                }
            }
        }
        "invariants" => match debug::fov_invariants_report(&dir) {
            Ok(report) => {
                print!("{report}");
                ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("error: {error}");
                ExitCode::FAILURE
            }
        },
        "visibility-pairs" => match debug::fov_visibility_pairs_report(&dir) {
            Ok(report) => {
                print!("{report}");
                ExitCode::SUCCESS
            }
            Err(error) => {
                eprintln!("error: {error}");
                ExitCode::FAILURE
            }
        },
        "trace-frame" => {
            let numbers: Vec<i64> = args
                .iter()
                .skip(2)
                .filter_map(|arg| arg.parse::<i64>().ok())
                .collect();
            let mut request = serde_json::json!({"id": 1, "cmd": "trace_frame"});
            if numbers.len() == 4 {
                request["region"] = serde_json::json!(numbers);
            } else if !numbers.is_empty() {
                return usage();
            }
            let mut session = match game::headless::HeadlessSession::from_snapshot_dir(&dir) {
                Ok(session) => session,
                Err(error) => {
                    eprintln!("error: {error}");
                    return ExitCode::FAILURE;
                }
            };
            let response = session.handle_json(request);
            println!("{}", response["result"]);
            ExitCode::SUCCESS
        }
        "explain" => {
            let mut char_col = false;
            let mut layers = false;
            let mut positionals: Vec<&String> = Vec::new();
            for arg in args.iter().skip(2) {
                if arg == "--char-col" {
                    char_col = true;
                } else if arg == "--layers" {
                    layers = true;
                } else {
                    positionals.push(arg);
                }
            }
            let (Some(x), Some(y)) = (positionals.first(), positionals.get(1)) else {
                return usage();
            };
            match (x.parse::<usize>(), y.parse::<usize>()) {
                (Ok(x), Ok(y)) => {
                    // `X Y` are screen-buffer squares (2 chars wide); with
                    // `--char-col`, X is a terminal character column instead.
                    let square_x = if char_col { x / 2 } else { x };
                    if layers {
                        let mut session = match game::headless::HeadlessSession::from_snapshot_dir(&dir) {
                            Ok(session) => session,
                            Err(error) => {
                                eprintln!("error: {error}");
                                return ExitCode::FAILURE;
                            }
                        };
                        match session.explain_with_trace_value(square_x, y) {
                            Ok(value) => {
                                print!("{}", session.explain_text(square_x, y));
                                if let Some(events) = value["layers"].as_array() {
                                    for event in events {
                                        println!(
                                            "  layer #{} [{}/{}] cell={} source={} rel={} frame={} z={} mask={} detail={} before={} after={}",
                                            event["order"],
                                            event["kind"].as_str().unwrap_or("?"),
                                            event["action"].as_str().unwrap_or("?"),
                                            event["cell"],
                                            event["source_square"],
                                            event["source_relative"],
                                            event["frame"],
                                            event["z"],
                                            event["mask"].as_str().unwrap_or(""),
                                            event["detail"].as_str().unwrap_or(""),
                                            glyph_pair_text(&event["glyph_before"]),
                                            glyph_pair_text(&event["glyph_after"]),
                                        );
                                    }
                                }
                                ExitCode::SUCCESS
                            }
                            Err(error) => {
                                eprintln!("error: {error}");
                                ExitCode::FAILURE
                            }
                        }
                    } else {
                        match debug::explain_cell(&dir, square_x, y) {
                            Ok(report) => {
                                print!("{report}");
                                ExitCode::SUCCESS
                            }
                            Err(error) => {
                                eprintln!("error: {error}");
                                ExitCode::FAILURE
                            }
                        }
                    }
                }
                _ => usage(),
            }
        }
        "render-at" => {
            let mut player: Option<(i32, i32)> = None;
            let mut rotate: Option<i32> = None;
            let mut i = 2;
            while i < args.len() {
                match args[i].as_str() {
                    "--player" => {
                        let (Some(x), Some(y)) = (args.get(i + 1), args.get(i + 2)) else {
                            return usage();
                        };
                        match (x.parse::<i32>(), y.parse::<i32>()) {
                            (Ok(x), Ok(y)) => player = Some((x, y)),
                            _ => return usage(),
                        }
                        i += 3;
                    }
                    "--rotate" => {
                        let Some(turns) = args.get(i + 1) else {
                            return usage();
                        };
                        match turns.parse::<i32>() {
                            Ok(turns) => rotate = Some(turns),
                            Err(_) => return usage(),
                        }
                        i += 2;
                    }
                    _ => return usage(),
                }
            }
            match debug::render_at(&dir, player, rotate) {
                Ok(text) => {
                    print!("{text}");
                    ExitCode::SUCCESS
                }
                Err(error) => {
                    eprintln!("error: {error}");
                    ExitCode::FAILURE
                }
            }
        }
        "simulate" => {
            let mut keys = String::new();
            let mut render_each = false;
            let mut i = 2;
            while i < args.len() {
                match args[i].as_str() {
                    "--keys" => {
                        keys = args.get(i + 1).cloned().unwrap_or_default();
                        i += 2;
                    }
                    "--render-each" => {
                        render_each = true;
                        i += 1;
                    }
                    _ => return usage(),
                }
            }
            let keys: Vec<char> = keys.chars().collect();
            match debug::simulate_keys(&dir, &keys, render_each) {
                Ok(text) => {
                    print!("{text}");
                    ExitCode::SUCCESS
                }
                Err(error) => {
                    eprintln!("error: {error}");
                    ExitCode::FAILURE
                }
            }
        }
        _ => usage(),
    }
}

fn diff_against(dir: &Path, ref_path: &Path) -> Result<ExitCode, String> {
    let rendered = debug::render_snapshot_headless(dir)?;
    let expected = debug::parse_screen_text_file(ref_path)?;
    let actual = debug::parse_screen_text(&rendered)?;
    if expected == actual {
        println!("OK: {} matches the render", ref_path.display());
        return Ok(ExitCode::SUCCESS);
    }
    let report = debug::render_diff_report(&expected, &actual);
    println!("MISMATCH: {}\n{report}", ref_path.display());
    Ok(ExitCode::FAILURE)
}

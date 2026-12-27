use std::env;
use std::path::PathBuf;

use game::{do_everything, FovToggles};

fn usage() {
    eprintln!(
        "Usage: game [--map <cubes|space-cubes|giant-staircase|pillars|racetrack|hallways|numbered-boxes|portals-and-death-cubes-demo>] [--load <snapshot-dir>]\n\
         \x20      [--no-fov-cache] [--fov-radius <squares>]\n\
         \x20      [--headless [--socket <path>]] [--debug-socket <path>]\n\
         \n\
         FOV performance options (see docs/PERFORMANCE.md):\n\
         \x20 --no-fov-cache         recompute the player FOV every draw\n\
         \x20 --fov-radius <n>       override the player's sight radius (default 16)"
    );
}

fn main() {
    let args: Vec<String> = env::args().skip(1).collect();
    let mut map_name = None;
    let mut load_path = None;
    let mut fov_toggles = FovToggles::default();
    let mut headless = false;
    let mut socket_path: Option<PathBuf> = None;
    let mut debug_socket: Option<PathBuf> = None;

    let mut iter = args.iter();
    while let Some(arg) = iter.next() {
        if let Some(name) = arg.strip_prefix("--map=") {
            map_name = Some(name.to_string());
        } else if arg == "--map" {
            match iter.next() {
                Some(name) => map_name = Some(name.clone()),
                None => {
                    usage();
                    return;
                }
            }
        } else if let Some(path) = arg.strip_prefix("--load=") {
            load_path = Some(PathBuf::from(path));
        } else if arg == "--load" {
            match iter.next() {
                Some(path) => load_path = Some(PathBuf::from(path)),
                None => {
                    usage();
                    return;
                }
            }
        } else if arg == "--fov-cache" {
            fov_toggles.cache = true;
        } else if arg == "--no-fov-cache" {
            fov_toggles.cache = false;
        } else if arg == "--headless" {
            headless = true;
        } else if let Some(path) = arg.strip_prefix("--socket=") {
            socket_path = Some(PathBuf::from(path));
        } else if arg == "--socket" {
            match iter.next() {
                Some(path) => socket_path = Some(PathBuf::from(path)),
                None => {
                    usage();
                    return;
                }
            }
        } else if let Some(path) = arg.strip_prefix("--debug-socket=") {
            debug_socket = Some(PathBuf::from(path));
        } else if arg == "--debug-socket" {
            match iter.next() {
                Some(path) => debug_socket = Some(PathBuf::from(path)),
                None => {
                    usage();
                    return;
                }
            }
        } else if let Some(value) = arg.strip_prefix("--fov-radius=") {
            match value.parse::<u32>() {
                Ok(n) => fov_toggles.radius = Some(n),
                Err(_) => {
                    usage();
                    return;
                }
            }
        } else if arg == "--fov-radius" {
            match iter.next().and_then(|value| value.parse::<u32>().ok()) {
                Some(n) => fov_toggles.radius = Some(n),
                None => {
                    usage();
                    return;
                }
            }
        } else {
            usage();
            return;
        }
    }

    #[cfg(feature = "debug-tools")]
    if headless {
        use game::headless::HeadlessSession;
        let mut session = match &load_path {
            Some(dir) => match HeadlessSession::from_snapshot_dir(dir) {
                Ok(session) => session,
                Err(error) => {
                    eprintln!("Could not load snapshot: {error}");
                    return;
                }
            },
            None => HeadlessSession::from_map(
                map_name.as_deref().unwrap_or(game::DEFAULT_MAP_NAME),
                80,
                30,
            ),
        };
        if let Some(radius) = fov_toggles.radius {
            session.game_mut().set_player_sight_radius(radius);
        }
        session
            .game_mut()
            .set_fov_cache_enabled(fov_toggles.cache);
        let result = match socket_path {
            Some(path) => game::headless::serve_unix_session(&mut session, &path),
            None => game::headless::serve_stdio(&mut session),
        };
        if let Err(error) = result {
            eprintln!("headless server error: {error}");
        }
        return;
    }
    #[cfg(not(feature = "debug-tools"))]
    if headless {
        eprintln!("--headless requires the debug-tools feature");
        return;
    }

    do_everything(map_name, load_path, fov_toggles, debug_socket);
}

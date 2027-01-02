//! Fixture discovery, archive validation, locking, and atomic persistence for
//! `snapshot_review`. This is the only module that writes fixture files.

use std::path::{Component, Path, PathBuf};

use game::game::snapshot::debug;
use game::review_ui::{blank_glyph, Region};
use terminal_rendering::glyph::Glyph;
use terminal_rendering::{ScreenBufferSquare, WorldSquare};

use crate::model::*;

pub(crate) fn safe_archive_path(snapshot_dir: &Path, saved_copy: &str) -> Option<PathBuf> {
    let saved_copy = saved_copy.trim();
    if saved_copy.is_empty() {
        return None;
    }
    let relative = Path::new(saved_copy);
    if relative.is_absolute() {
        return None;
    }
    let mut parts = Vec::new();
    for component in relative.components() {
        match component {
            Component::CurDir => {}
            Component::Normal(part) => parts.push(part.to_string_lossy().into_owned()),
            _ => return None,
        }
    }
    if parts.len() != 2 || parts[0] != "approved" {
        return None;
    }
    Some(snapshot_dir.join(relative))
}

pub(crate) fn load_approval_info(
    snapshot_dir: &Path,
    candidate_text: &str,
    expected_dims: Option<(usize, usize)>,
) -> Result<ApprovalInfo, String> {
    let (entry_opt, max_region_number) = debug::approval_history_summary(snapshot_dir);
    let Some(entry) = entry_opt else {
        return Ok(ApprovalInfo {
            max_region_number,
            ..ApprovalInfo::default()
        });
    };
    let saved_hash = debug::golden_screen_hash(candidate_text);
    let approved_hash = entry
        .get("screen_hash")
        .and_then(|value| value.as_str())
        .unwrap_or("");
    let reviewer = entry
        .get("reviewer")
        .and_then(|value| value.as_str())
        .unwrap_or("unknown")
        .to_string();
    let approved_at = entry
        .get("approved_at")
        .and_then(|value| value.as_str())
        .unwrap_or("?");
    let note = entry
        .get("note")
        .and_then(|value| value.as_str())
        .unwrap_or("");
    let note_suffix = if note.is_empty() {
        String::new()
    } else {
        format!(" — {note}")
    };
    let saved_copy = entry
        .get("saved_copy")
        .and_then(|value| value.as_str())
        .unwrap_or("");
    let regions = debug::approval_regions(&entry);

    let archived_result: Result<Vec<Vec<Glyph>>, String> = (|| {
        if saved_copy.trim().is_empty() {
            return Err("approval has no saved archived copy".to_string());
        }
        let path = safe_archive_path(snapshot_dir, saved_copy).ok_or_else(|| {
            format!("approval archive path {saved_copy:?} escapes the snapshot directory")
        })?;
        let archived_text = std::fs::read_to_string(&path)
            .map_err(|error| format!("could not read {saved_copy}: {error}"))?;
        let archived_hash = debug::golden_screen_hash(&archived_text);
        if !approved_hash.is_empty() && archived_hash != approved_hash {
            return Err(format!(
                "archived copy hash {archived_hash} does not match manifest hash {approved_hash}"
            ));
        }
        let expected_name = format!("screen-{approved_hash}.txt");
        if approved_hash.is_empty()
            || path.file_name().and_then(|name| name.to_str()) != Some(expected_name.as_str())
        {
            return Err(format!(
                "archived copy {saved_copy:?} does not match manifest screen hash {approved_hash:?}"
            ));
        }
        let rows = debug::parse_screen_text(&archived_text)
            .map_err(|error| format!("could not read {saved_copy}: {error}"))?;
        let buffer = cells_to_buffer(&rows);
        let dims = (
            buffer.len(),
            buffer.first().map_or(0, Vec::len),
        );
        if let Some(expected) = expected_dims {
            if dims != expected {
                return Err(format!(
                    "archived copy size {}x{} does not match screen {}x{}",
                    dims.0, dims.1, expected.0, expected.1
                ));
            }
        }
        Ok(buffer)
    })();

    Ok(match archived_result {
        Err(reason) => ApprovalInfo {
            state: ApprovalState::InvalidArchive {
                reviewer: reviewer.clone(),
            },
            detail: format!(
                "approval archive invalid ({reason}); last approved copy: {saved_copy}{note_suffix}"
            ),
            regions,
            archived: None,
            max_region_number,
        },
        Ok(buffer) => {
            if approved_hash == saved_hash {
                ApprovalInfo {
                    state: ApprovalState::Approved {
                        reviewer: reviewer.clone(),
                    },
                    detail: format!("approved by {reviewer} on {approved_at}{note_suffix}"),
                    regions,
                    archived: Some(buffer),
                    max_region_number,
                }
            } else {
                ApprovalInfo {
                    state: ApprovalState::ChangedSince {
                        reviewer: reviewer.clone(),
                    },
                    detail: format!(
                        "changed since approval by {reviewer} on {approved_at}; last approved copy: {saved_copy}{note_suffix}"
                    ),
                    regions,
                    archived: Some(buffer),
                    max_region_number,
                }
            }
        }
    })
}

/// Lightweight approval state for queue metadata: validates manifest/hash and
/// archive name without parsing the archived screen buffer. Full hydration
/// reparses and dimension-checks the archive before display.
pub(crate) fn load_approval_metadata(
    snapshot_dir: &Path,
    candidate_text: &str,
) -> Result<ApprovalInfo, String> {
    let (entry_opt, max_region_number) = debug::approval_history_summary(snapshot_dir);
    let Some(entry) = entry_opt else {
        return Ok(ApprovalInfo {
            max_region_number,
            ..ApprovalInfo::default()
        });
    };
    let saved_hash = debug::golden_screen_hash(candidate_text);
    let approved_hash = entry
        .get("screen_hash")
        .and_then(|value| value.as_str())
        .unwrap_or("");
    let reviewer = entry
        .get("reviewer")
        .and_then(|value| value.as_str())
        .unwrap_or("unknown")
        .to_string();
    let approved_at = entry
        .get("approved_at")
        .and_then(|value| value.as_str())
        .unwrap_or("?");
    let note = entry
        .get("note")
        .and_then(|value| value.as_str())
        .unwrap_or("");
    let note_suffix = if note.is_empty() {
        String::new()
    } else {
        format!(" — {note}")
    };
    let saved_copy = entry
        .get("saved_copy")
        .and_then(|value| value.as_str())
        .unwrap_or("");
    let regions = debug::approval_regions(&entry);
    let archive_check: Result<(), String> = (|| {
        if saved_copy.trim().is_empty() {
            return Err("approval has no saved archived copy".to_string());
        }
        let path = safe_archive_path(snapshot_dir, saved_copy).ok_or_else(|| {
            format!("approval archive path {saved_copy:?} escapes the snapshot directory")
        })?;
        let archived_text = std::fs::read_to_string(&path)
            .map_err(|error| format!("could not read {saved_copy}: {error}"))?;
        let archived_hash = debug::golden_screen_hash(&archived_text);
        if !approved_hash.is_empty() && archived_hash != approved_hash {
            return Err(format!(
                "archived copy hash {archived_hash} does not match manifest hash {approved_hash}"
            ));
        }
        let expected_name = format!("screen-{approved_hash}.txt");
        if approved_hash.is_empty()
            || path.file_name().and_then(|name| name.to_str()) != Some(expected_name.as_str())
        {
            return Err(format!(
                "archived copy {saved_copy:?} does not match manifest screen hash {approved_hash:?}"
            ));
        }
        Ok(())
    })();
    Ok(match archive_check {
        Err(reason) => ApprovalInfo {
            state: ApprovalState::InvalidArchive {
                reviewer: reviewer.clone(),
            },
            detail: format!(
                "approval archive invalid ({reason}); last approved copy: {saved_copy}{note_suffix}"
            ),
            regions,
            archived: None,
            max_region_number,
        },
        Ok(()) => {
            if approved_hash == saved_hash {
                ApprovalInfo {
                    state: ApprovalState::Approved {
                        reviewer: reviewer.clone(),
                    },
                    detail: format!("approved by {reviewer} on {approved_at}{note_suffix}"),
                    regions,
                    archived: None,
                    max_region_number,
                }
            } else {
                ApprovalInfo {
                    state: ApprovalState::ChangedSince {
                        reviewer: reviewer.clone(),
                    },
                    detail: format!(
                        "changed since approval by {reviewer} on {approved_at}; last approved copy: {saved_copy}{note_suffix}"
                    ),
                    regions,
                    archived: None,
                    max_region_number,
                }
            }
        }
    })
}

pub(crate) fn is_self_snapshot(snapshot_dir: &Path) -> bool {
    std::fs::read_to_string(snapshot_dir.join("review.json"))
        .ok()
        .and_then(|text| serde_json::from_str::<serde_json::Value>(&text).ok())
        .and_then(|v| v.get("kind").and_then(|k| k.as_str()).map(str::to_owned))
        == Some("self_snapshot".to_string())
}

pub(crate) fn is_snapshot_root(root: &Path) -> bool {
    let snapshot_dir = root.join("snapshot");
    snapshot_dir.join("game_state.json").exists()
        || (is_self_snapshot(&snapshot_dir) && snapshot_dir.join("screen.txt").exists())
}

pub(crate) fn resolve_snapshot_root(target: &str, base: &Path) -> Result<PathBuf, String> {
    let path = if target.chars().all(|c| c.is_ascii_digit()) {
        let number = format!(
            "{:04}",
            target.parse::<u32>().map_err(|e| e.to_string())?
        );
        base.join(&number)
    } else {
        let candidate = PathBuf::from(target);
        if candidate.is_absolute() {
            candidate
        } else {
            base.join(target)
        }
    };
    let path = path
        .canonicalize()
        .map_err(|error| format!("no capture at {}: {error}", path.display()))?;
    let snapshot_dir = path.join("snapshot");
    if !snapshot_dir.join("game_state.json").exists()
        && !(is_self_snapshot(&snapshot_dir) && snapshot_dir.join("screen.txt").exists())
    {
        return Err(format!(
            "no capture at {} (expected snapshot/game_state.json or self snapshot)",
            path.display()
        ));
    }
    Ok(path)
}

/// Every snapshot under `base`, sorted by directory name.
pub(crate) fn discover_open_snapshots(base: &Path) -> Result<Vec<PathBuf>, String> {
    let base = base
        .canonicalize()
        .map_err(|error| format!("could not locate {}: {error}", base.display()))?;
    let mut dirs = Vec::new();
    for entry in std::fs::read_dir(&base).map_err(|error| error.to_string())? {
        let path = entry.map_err(|error| error.to_string())?.path();
        if path.is_dir() && is_snapshot_root(&path) {
            dirs.push(path);
        }
    }
    dirs.sort();
    Ok(dirs)
}

/// Load and headlessly render views in parallel; results are returned in queue
/// order and the first load error in that order is reported.
#[cfg(test)]
pub(crate) fn load_views(roots: &[PathBuf]) -> Result<Vec<SnapshotView>, String> {
    load_views_with(roots, load_view)
}

/// Load lightweight metadata for the queue without parsing screens or
/// rendering current trees. Full views are hydrated lazily/on demand.
pub(crate) fn load_views_metadata(roots: &[PathBuf]) -> Result<Vec<SnapshotView>, String> {
    load_views_with(roots, load_view_metadata)
}

fn load_views_with(
    roots: &[PathBuf],
    loader: fn(&Path) -> Result<SnapshotView, String>,
) -> Result<Vec<SnapshotView>, String> {
    if roots.len() <= 1 {
        return roots.iter().map(|root| loader(root)).collect();
    }
    let workers = std::thread::available_parallelism()
        .map(|count| count.get())
        .unwrap_or(1)
        .min(roots.len())
        .min(8);
    let next = std::sync::atomic::AtomicUsize::new(0);
    let results: Vec<std::sync::Mutex<Option<Result<SnapshotView, String>>>> = (0..roots.len())
        .map(|_| std::sync::Mutex::new(None))
        .collect();
    std::thread::scope(|scope| {
        for _ in 0..workers {
            let next = &next;
            let results = &results;
            scope.spawn(move || loop {
                let index = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                if index >= roots.len() {
                    break;
                }
                let result = loader(&roots[index]);
                *results[index].lock().unwrap() = Some(result);
            });
        }
    });
    let mut views = Vec::with_capacity(roots.len());
    for (index, cell) in results.into_iter().enumerate() {
        match cell.into_inner().unwrap() {
            Some(result) => views.push(result?),
            None => return Err(format!("failed to load {}", roots[index].display())),
        }
    }
    Ok(views)
}

/// Fill in screen buffers, approval archive, game state, and analysis for a
/// metadata-only view. Already-hydrated views are left untouched.
pub(crate) fn hydrate_view(view: &mut SnapshotView) -> Result<(), String> {
    if view.hydrated {
        return Ok(());
    }
    if let Some(error) = view.hydration_error.as_ref() {
        return Err(error.clone());
    }
    match load_view(&view.snapshot_root) {
        Ok(mut full) => {
            full.state_revision = view.state_revision.wrapping_add(1);
            *view = full;
            Ok(())
        }
        Err(error) => {
            view.hydration_error = Some(error.clone());
            Err(error)
        }
    }
}

/// Read `flags.json`, accepting both schemas: the newer `world`/`screen` pair
/// and the older `region`/`screen_region` (+ optional per-square `squares`).
/// A missing file (e.g. `snapshots/0020`) means "no flagged regions".
pub(crate) fn load_flags(path: &Path) -> Result<Vec<Region>, String> {
    if !path.exists() {
        return Ok(Vec::new());
    }
    let text = std::fs::read_to_string(path)
        .map_err(|error| format!("could not read {}: {error}", path.display()))?;
    let value: serde_json::Value = serde_json::from_str(&text)
        .map_err(|error| format!("could not parse {}: {error}", path.display()))?;
    let entries = value
        .as_array()
        .ok_or_else(|| format!("{}: expected a JSON array", path.display()))?;

    let mut regions = Vec::new();
    for entry in entries {
        let screen = entry.get("screen").or_else(|| entry.get("screen_region"));
        let world = entry.get("world").or_else(|| entry.get("region"));
        let (Some(screen), Some(world)) = (screen, world) else {
            continue;
        };
        let screen_min = point(screen, 0)?;
        let screen_max = point(screen, 1)?;
        let world_min = point(world, 0)?;
        let world_max = point(world, 1)?;
        let next_number = regions
            .iter()
            .map(|region: &Region| region.number)
            .max()
            .unwrap_or(0)
            + 1;
        let number = entry
            .get("number")
            .and_then(|value| value.as_u64())
            .filter(|number| *number > 0)
            .map(|number| number as u32)
            .unwrap_or(next_number);
        regions.push(Region {
            number,
            world_min: WorldSquare::new(world_min.0, world_min.1),
            world_max: WorldSquare::new(world_max.0, world_max.1),
            screen_min: ScreenBufferSquare::new(screen_min.0, screen_min.1),
            screen_max: ScreenBufferSquare::new(screen_max.0, screen_max.1),
        });
    }
    Ok(regions)
}

pub(crate) fn point(value: &serde_json::Value, index: usize) -> Result<(i32, i32), String> {
    let pair = value
        .get(index)
        .and_then(|v| v.as_array())
        .ok_or_else(|| "flag bounds must be a pair of [x, y]".to_string())?;
    let x = pair.first().and_then(|v| v.as_i64()).ok_or("missing x")? as i32;
    let y = pair.get(1).and_then(|v| v.as_i64()).ok_or("missing y")? as i32;
    Ok((x, y))
}

/// Turn parsed `screen.txt` rows (`[y][x]` characters + colors) into a `[x][y]`
/// glyph buffer, the indexing `Screen::screen_buffer` uses.
pub(crate) fn cells_to_buffer(rows: &[Vec<debug::Cell>]) -> Vec<Vec<Glyph>> {
    let height = rows.len();
    let width = rows.first().map_or(0, Vec::len);
    let mut buffer = vec![vec![blank_glyph(); height]; width];
    for (y, row) in rows.iter().enumerate() {
        for (x, cell) in row.iter().enumerate() {
            buffer[x][y] = Glyph::new(cell.character, cell.fg, cell.bg);
        }
    }
    buffer
}

/// Load one capture: read its flags, parse the saved screen, and render the
/// current tree as "after". Cropping happens at draw time.
pub(crate) fn load_view(snapshot_root: &Path) -> Result<SnapshotView, String> {
    load_view_with_mode(snapshot_root, true)
}

/// Metadata-only view for queue/filter setup: skips screen parse, headless
/// render, archive buffer parse, and analysis text.
pub(crate) fn load_view_metadata(snapshot_root: &Path) -> Result<SnapshotView, String> {
    load_view_with_mode(snapshot_root, false)
}

fn load_view_with_mode(snapshot_root: &Path, full: bool) -> Result<SnapshotView, String> {
    let snapshot_dir = snapshot_root.join("snapshot");
    let number = snapshot_root
        .file_name()
        .and_then(|name| name.to_str())
        .map(str::to_owned)
        .unwrap_or_default();

    let review_value = std::fs::read_to_string(snapshot_root.join("snapshot/review.json"))
        .ok()
        .and_then(|text| serde_json::from_str::<serde_json::Value>(&text).ok());
    let kind = if review_value
        .as_ref()
        .and_then(|v| v.get("kind"))
        .and_then(|v| v.as_str())
        == Some("self_snapshot")
    {
        SnapshotKind::SelfSnapshot
    } else {
        SnapshotKind::Game
    };
    let flag_regions = load_flags(&snapshot_root.join("flags.json"))?;
    let unified_flags: Vec<debug::GoldenRegion> = flag_regions
        .into_iter()
        .map(|region| debug::GoldenRegion {
            number: region.number,
            bounds: [
                region.screen_min.x,
                region.screen_min.y,
                region.screen_max.x,
                region.screen_max.y,
            ],
            status: "bad".to_string(),
            note: None,
            linked_snapshot: None,
            reason: None,
        })
        .collect();

    let saved_text = std::fs::read_to_string(snapshot_dir.join("screen.txt"))
        .map_err(|error| format!("could not read {}: {error}", snapshot_dir.join("screen.txt").display()))?;
    let (candidate, after, approval) = if full {
        let before_rows = debug::parse_screen_text(&saved_text)?;
        let candidate = cells_to_buffer(&before_rows);
        let after = if kind == SnapshotKind::SelfSnapshot {
            candidate.clone()
        } else {
            debug::render_snapshot_headless_buffer(&snapshot_dir)?
        };
        let candidate_dims = (candidate.len(), candidate.first().map_or(0, Vec::len));
        let after_dims = (after.len(), after.first().map_or(0, Vec::len));
        if candidate_dims != after_dims || candidate_dims.0 == 0 || candidate_dims.1 == 0 {
            return Err(format!(
                "{}: capture size {}x{} does not match the render {}x{}",
                snapshot_root.display(),
                candidate_dims.0,
                candidate_dims.1,
                after_dims.0,
                after_dims.1,
            ));
        }
        let approval = if kind == SnapshotKind::SelfSnapshot {
            ApprovalInfo::default()
        } else {
            load_approval_info(&snapshot_dir, &saved_text, Some(candidate_dims))?
        };
        (candidate, after, approval)
    } else {
        let approval = if kind == SnapshotKind::SelfSnapshot {
            ApprovalInfo::default()
        } else {
            load_approval_metadata(&snapshot_dir, &saved_text)?
        };
        (Vec::new(), Vec::new(), approval)
    };
    let review_regions_value = review_value
        .as_ref()
        .and_then(|v| v.get("regions"))
        .and_then(|v| v.as_array());
    let review_regions = review_regions_value
        .map(|items| {
            debug::approval_regions(&serde_json::json!({ "regions": items.clone() }))
        })
        .unwrap_or_default();
    let mut golden_regions = if review_regions_value.is_some() {
        // review.json is the live annotation state (draft or updated official
        // regions). approval.json keeps the older approved reference separate.
        review_regions
    } else if !approval.regions.is_empty() {
        approval.regions.clone()
    } else {
        unified_flags
    };
    normalize_regions(&mut golden_regions);
    // (baseline is captured after legacy region numbers are assigned below)
    let note_empty = snapshot_note_path(snapshot_root)
        .and_then(|path| std::fs::read_to_string(path).ok())
        .map(|text| text.trim().is_empty())
        .unwrap_or(true);
    let has_persisted_note = !note_empty;
    let (game_state_text, input_history_text) = if full {
        (
            std::fs::read_to_string(snapshot_dir.join("game_state.json")).ok(),
            std::fs::read_to_string(snapshot_dir.join("input_history.json")).ok(),
        )
    } else {
        (None, None)
    };
    let review_max_region_number = review_value
        .as_ref()
        .and_then(|value| value.get("max_region_number"))
        .and_then(|value| value.as_u64())
        .unwrap_or(0) as u32;
    let mut next_golden_region_number = approval
        .max_region_number
        .max(review_max_region_number)
        .max(
            golden_regions
                .iter()
                .map(|region| region.number)
                .max()
                .unwrap_or(0),
        )
        .saturating_add(1);
    assign_missing_region_numbers(&mut golden_regions, &mut next_golden_region_number);
    let golden_regions_baseline = golden_regions.clone();
    let mut view = SnapshotView {
        number,
        snapshot_root: snapshot_root.to_path_buf(),
        kind,
        in_memory: false,
        game_state_text,
        input_history_text,
        candidate,
        after,
        has_persisted_note,
        golden_regions,
        golden_regions_baseline,
        next_golden_region_number,
        undo_stack: Vec::new(),
        approval,
        analysis: String::new(),
        state_revision: 0,
        hydrated: full,
        hydration_error: None,
    };
    if full {
        refresh_view_document(&mut view);
    }
    Ok(view)
}

pub(crate) fn sync_dir(path: &Path) -> Result<(), String> {
    let dir = std::fs::File::open(path)
        .map_err(|e| format!("could not open {} for sync: {e}", path.display()))?;
    dir.sync_all()
        .map_err(|e| format!("could not sync directory {}: {e}", path.display()))
}

pub(crate) fn atomic_write(path: &Path, contents: &str) -> Result<(), String> {
    use std::io::Write;
    let parent = path.parent().unwrap_or(Path::new("."));
    std::fs::create_dir_all(parent)
        .map_err(|e| format!("could not create {}: {e}", parent.display()))?;
    let name = path.file_name().and_then(|n| n.to_str()).unwrap_or("file");
    let tmp = parent.join(format!(
        ".{name}.tmp-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map(|d| d.as_nanos())
            .unwrap_or(0)
    ));
    let result = (|| {
        let mut file = std::fs::File::create(&tmp)
            .map_err(|e| format!("could not create {}: {e}", tmp.display()))?;
        file.write_all(contents.as_bytes())
            .map_err(|e| format!("could not write {}: {e}", tmp.display()))?;
        file.sync_all()
            .map_err(|e| format!("could not sync {}: {e}", tmp.display()))?;
        std::fs::rename(&tmp, path)
            .map_err(|e| format!("could not commit {}: {e}", path.display()))?;
        sync_dir(parent)
    })();
    if result.is_err() {
        let _ = std::fs::remove_file(&tmp);
    }
    result
}

pub(crate) fn process_is_alive(pid: u32) -> bool {
    if pid == 0 {
        return false;
    }
    let result = unsafe { libc::kill(pid as libc::pid_t, 0) };
    if result == 0 {
        return true;
    }
    // EPERM means the process exists but belongs to another user.
    std::io::Error::last_os_error().raw_os_error() == Some(libc::EPERM)
}

/// Linux `/proc/<pid>/stat` start time (field 22), used to reject a recycled
/// PID when deciding whether an existing lock is stale.
pub(crate) fn process_start_time(pid: u32) -> Option<u64> {
    let stat = std::fs::read_to_string(format!("/proc/{pid}/stat")).ok()?;
    let after_comm = stat.rsplit_once(')')?.1;
    after_comm.split_whitespace().nth(19)?.parse().ok()
}

pub(crate) struct SnapshotLock {
    pub(crate) path: PathBuf,
    pub(crate) pid: u32,
    pub(crate) start_time: Option<u64>,
}

impl SnapshotLock {
    pub(crate) fn acquire(base: &Path) -> Result<Self, String> {
        std::fs::create_dir_all(base)
            .map_err(|e| format!("could not create {}: {e}", base.display()))?;
        let path = base.join(".snapshot_review.lock");
        let pid = std::process::id();
        let start_time = process_start_time(pid);
        let token = match start_time {
            Some(start) => format!("{pid} {start}"),
            None => format!("{pid} 0"),
        };
        for attempt in 0..2 {
            match std::fs::OpenOptions::new()
                .write(true)
                .create_new(true)
                .open(&path)
            {
                Ok(mut file) => {
                    use std::io::Write;
                    let _ = writeln!(file, "{token}");
                    let _ = file.sync_all();
                    return Ok(SnapshotLock {
                        path,
                        pid,
                        start_time,
                    });
                }
                Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => {
                    let contents = std::fs::read_to_string(&path).unwrap_or_default();
                    let mut fields = contents.split_whitespace();
                    let holder_pid = fields.next().and_then(|value| value.parse::<u32>().ok());
                    let holder_start = fields.next().and_then(|value| value.parse::<u64>().ok());
                    let stale = match (holder_pid, holder_start) {
                        (Some(holder_pid), Some(holder_start)) if holder_start != 0 => {
                            if !process_is_alive(holder_pid) {
                                true
                            } else {
                                match process_start_time(holder_pid) {
                                    Some(current_start) => current_start != holder_start,
                                    None => false,
                                }
                            }
                        }
                        (Some(holder_pid), _) => !process_is_alive(holder_pid),
                        (None, _) => {
                            // Corrupt/empty lock: only treat as stale if old.
                            std::fs::metadata(&path)
                                .and_then(|m| m.modified())
                                .ok()
                                .and_then(|t| t.elapsed().ok())
                                .is_some_and(|age| age > std::time::Duration::from_secs(5))
                        }
                    };
                    if stale && attempt == 0 {
                        let _ = std::fs::remove_file(&path);
                        continue;
                    }
                    return Err(format!(
                        "another snapshot_review save is in progress ({})",
                        path.display()
                    ));
                }
                Err(error) => return Err(format!("could not lock {}: {error}", path.display())),
            }
        }
        Err(format!("could not acquire lock {}", path.display()))
    }
}

impl Drop for SnapshotLock {
    fn drop(&mut self) {
        // Only remove our own lock in case a stale lock was replaced.
        let contents = std::fs::read_to_string(&self.path).unwrap_or_default();
        let mut fields = contents.split_whitespace();
        let holder_pid = fields.next().and_then(|value| value.parse::<u32>().ok());
        let holder_start = fields.next().and_then(|value| value.parse::<u64>().ok());
        let own = holder_pid == Some(self.pid)
            && match (self.start_time, holder_start) {
                (Some(start), Some(holder_start)) => holder_start == 0 || holder_start == start,
                (_, _) => true,
            };
        if own {
            let _ = std::fs::remove_file(&self.path);
        }
    }
}

/// Serialize a `[x][y]` glyph buffer back into ANSI `screen.txt` text.
pub(crate) fn serialize_screen_buffer(buffer: &[Vec<Glyph>]) -> String {
    let width = buffer.len();
    let height = buffer.first().map_or(0, Vec::len);
    let mut out = String::new();
    for y in 0..height {
        for x in 0..width {
            out.push_str(&buffer[x][y].to_string());
        }
        out.push_str(&Glyph::reset_colors());
        out.push('\n');
    }
    out
}

pub(crate) fn write_review_json(
    snapshot_root: &Path,
    kind: SnapshotKind,
    regions: &[debug::GoldenRegion],
    max_region_number: u32,
) -> Result<(), String> {
    let dir = snapshot_root.join("snapshot");
    std::fs::create_dir_all(&dir)
        .map_err(|e| format!("could not create {}: {e}", dir.display()))?;
    let body = serde_json::json!({
        "kind": kind.as_str(),
        "max_region_number": max_region_number,
        "regions": regions.iter().map(|r| r.json()).collect::<Vec<_>>(),
    });
    let text = serde_json::to_string_pretty(&body).map_err(|e| e.to_string())? + "\n";
    atomic_write(&dir.join("review.json"), &text)
}

/// Complete snapshot-save request. The store owns all filesystem transaction
/// details; `ReviewApp` only updates its in-memory session state from the result.
pub(crate) struct SaveRequest<'a> {
    pub(crate) base: &'a Path,
    pub(crate) old_root: &'a Path,
    pub(crate) number: &'a str,
    pub(crate) kind: SnapshotKind,
    pub(crate) in_memory: bool,
    /// Explicit human approval action: promote this render even if it differs
    /// from the previously approved reference.
    pub(crate) force_approve: bool,
    pub(crate) notes_changed: bool,
    pub(crate) trimmed_note: &'a str,
    pub(crate) regions: &'a [debug::GoldenRegion],
    pub(crate) rendered: &'a str,
    pub(crate) next_region_number: u32,
    pub(crate) game_state_text: Option<&'a str>,
    pub(crate) input_history_text: Option<&'a str>,
    pub(crate) reviewer: &'a str,
}

pub(crate) struct SaveCommit {
    pub(crate) outcome: NoteOutcome,
    pub(crate) final_root: PathBuf,
    pub(crate) approval_committed: bool,
}

pub(crate) fn save_snapshot(request: &SaveRequest<'_>) -> Result<SaveCommit, String> {
    let _lock = SnapshotLock::acquire(request.base)?;
    let max_region_number = request.next_region_number.saturating_sub(1);
    let regions = request.regions;

    if request.in_memory {
        let target = request.base.join(request.number);
        if target.exists() {
            return Err(format!("snapshot destination already exists: {}", target.display()));
        }
        let temp = request.base.join(format!(
            ".tmp-{}-{}-{}",
            request.number,
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map(|d| d.as_nanos())
                .unwrap_or(0)
        ));
        let write_result = (|| -> Result<(), String> {
            std::fs::create_dir_all(temp.join("snapshot"))
                .map_err(|e| format!("could not create staging dir: {e}"))?;
            atomic_write(&temp.join("snapshot/screen.txt"), request.rendered)?;
            if request.kind == SnapshotKind::Game {
                let game_state = request
                    .game_state_text
                    .ok_or_else(|| "game snapshot missing game_state.json data".to_string())?;
                atomic_write(&temp.join("snapshot/game_state.json"), game_state)?;
                if let Some(history) = request.input_history_text {
                    atomic_write(&temp.join("snapshot/input_history.json"), history)?;
                }
            }
            write_review_json(&temp, request.kind, regions, max_region_number)?;
            atomic_write(
                &temp.join("notes.md"),
                if request.trimmed_note.trim().is_empty() {
                    ""
                } else {
                    request.trimmed_note
                },
            )?;
            if request.kind == SnapshotKind::Game {
                // A brand-new snapshot has no prior approval, so its initial
                // render is automatically the official one.
                debug::approve_current_screen_with_regions(
                    &temp.join("snapshot"),
                    request.reviewer,
                    "",
                    regions,
                    request.rendered,
                )?;
            }
            if let Some(parent) = target.parent() {
                std::fs::create_dir_all(parent)
                    .map_err(|e| format!("could not create {}: {e}", parent.display()))?;
            }
            std::fs::rename(&temp, &target)
                .map_err(|e| format!("could not commit snapshot dir: {e}"))?;
            if let Some(parent) = target.parent() {
                let _ = sync_dir(parent);
            }
            Ok(())
        })();
        if let Err(error) = write_result {
            let _ = std::fs::remove_dir_all(&temp);
            return Err(error);
        }
        let chars = request.trimmed_note.chars().count();
        let outcome = if request.trimmed_note.trim().is_empty() {
            NoteOutcome::Skipped {
                number: request.number.to_owned(),
            }
        } else {
            NoteOutcome::Saved {
                number: request.number.to_owned(),
                path: target.join("notes.md"),
                chars,
            }
        };
        return Ok(SaveCommit {
            outcome,
            final_root: target,
            approval_committed: request.kind == SnapshotKind::Game,
        });
    }

    // Existing on-disk snapshot: roll back note/review writes if the approval
    // step fails.
    let old_root = request.old_root;
    let note_path = snapshot_note_path(old_root).unwrap_or_else(|| old_root.join("notes.md"));
    let old_note = std::fs::read_to_string(&note_path).ok();
    let review_path = old_root.join("snapshot/review.json");
    let old_review = std::fs::read_to_string(&review_path).ok();
    let screen_path = old_root.join("snapshot/screen.txt");
    let old_screen = std::fs::read_to_string(&screen_path).ok();
    let existing_hash = debug::latest_approval(&old_root.join("snapshot"))
        .and_then(|entry| {
            entry
                .get("screen_hash")
                .and_then(|value| value.as_str())
                .map(str::to_owned)
        });
    let rendered_hash = debug::golden_screen_hash(request.rendered);
    let approval_committed = request.kind == SnapshotKind::Game
        && (request.force_approve
            || existing_hash.is_none()
            || existing_hash.as_deref() == Some(rendered_hash.as_str()));

    let outcome = if !request.notes_changed || request.trimmed_note.trim().is_empty() {
        NoteOutcome::Skipped {
            number: request.number.to_owned(),
        }
    } else {
        save_note(old_root, request.number, request.trimmed_note)?
    };
    let commit = (|| -> Result<(), String> {
        write_review_json(old_root, request.kind, regions, max_region_number)?;
        if approval_committed {
            debug::approve_current_screen_with_regions(
                &old_root.join("snapshot"),
                request.reviewer,
                "",
                regions,
                request.rendered,
            )?;
        } else {
            // Saving annotations on a changed candidate still preserves the
            // annotated render as the candidate screen without promoting it.
            atomic_write(&screen_path, request.rendered)?;
        }
        Ok(())
    })();
    if let Err(error) = commit {
        let mut rollback_errors = Vec::new();
        if let Some(contents) = &old_note {
            if let Err(rollback) = atomic_write(&note_path, contents) {
                rollback_errors.push(format!("could not restore notes: {rollback}"));
            }
        } else if note_path.exists() {
            if let Err(rollback) = std::fs::remove_file(&note_path) {
                rollback_errors.push(format!("could not remove new notes file: {rollback}"));
            }
        }
        match &old_review {
            Some(contents) => {
                if let Err(rollback) = atomic_write(&review_path, contents) {
                    rollback_errors.push(format!("could not restore review.json: {rollback}"));
                }
            }
            None => {
                if let Err(rollback) = std::fs::remove_file(&review_path) {
                    if rollback.kind() != std::io::ErrorKind::NotFound {
                        rollback_errors.push(format!("could not remove review.json: {rollback}"));
                    }
                }
            }
        }
        if let Some(contents) = &old_screen {
            let _ = atomic_write(&screen_path, contents);
        }
        if rollback_errors.is_empty() {
            return Err(error);
        }
        return Err(format!("{error}; rollback: {}", rollback_errors.join("; ")));
    }
    let final_root = old_root.to_path_buf();
    let outcome = match outcome {
        NoteOutcome::Saved { number, chars, .. } => NoteOutcome::Saved {
            number,
            path: final_root.join("notes.md"),
            chars,
        },
        skipped => skipped,
    };
    Ok(SaveCommit {
        outcome,
        final_root,
        approval_committed,
    })
}

/// Snapshot note path: canonical `notes.md`, or legacy `issue.md` if that is
/// the only file present.
pub(crate) fn snapshot_note_path(snapshot_root: &Path) -> Option<PathBuf> {
    let notes = snapshot_root.join("notes.md");
    if notes.exists() {
        return Some(notes);
    }
    let legacy = snapshot_root.join("issue.md");
    legacy.exists().then_some(legacy)
}

/// Write the reviewer-edited human description directly to `notes.md` (or the
/// legacy `issue.md` path). Empty text is skipped so a no-note snapshot is not
/// turned into an empty file; use the explicit note-delete prompt to remove a
/// persisted note.
pub(crate) fn save_note(snapshot_root: &Path, number: &str, text: &str) -> Result<NoteOutcome, String> {
    let trimmed = text.trim_end();
    if trimmed.trim().is_empty() {
        return Ok(NoteOutcome::Skipped {
            number: number.to_owned(),
        });
    }
    let path = snapshot_note_path(snapshot_root).unwrap_or_else(|| snapshot_root.join("notes.md"));
    atomic_write(&path, &(trimmed.to_string() + "\n"))?;
    Ok(NoteOutcome::Saved {
        number: number.to_owned(),
        path,
        chars: trimmed.chars().count(),
    })
}


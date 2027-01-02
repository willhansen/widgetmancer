#!/usr/bin/env bash
# Render/inspect using snapshot_tool from a specific git revision.
# Usage: scripts/render-at-rev.sh <rev> <snapshot-tool args...>
# Worktrees and build targets are cached under /tmp/widgetmancer-revs and
# /tmp/widgetmancer-rev-target by default.
set -euo pipefail
if [[ $# -lt 2 ]]; then
  echo "usage: $0 <rev> <snapshot-tool args...>" >&2
  exit 2
fi
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
source "$root/scripts/dev-shell.sh"
ensure_dev_shell "$root" "${BASH_SOURCE[0]}" "$@"
require_tools cargo git
rev="$1"
shift
sha="$(git -C "$root" rev-parse --verify "${rev}^{commit}")"
cache_root="${WIDGETMANCER_REV_CACHE:-/tmp/widgetmancer-revs}"
target_root="${WIDGETMANCER_REV_TARGET:-/tmp/widgetmancer-rev-target}"
worktree="$cache_root/$sha"
target="$target_root/$sha"
if [[ ! -d "$worktree" ]]; then
  mkdir -p "$cache_root"
  git -C "$root" worktree add --detach "$worktree" "$sha" >/dev/null
fi
CARGO_TARGET_DIR="$target" cargo run --quiet \
  --manifest-path "$worktree/Cargo.toml" -p game \
  --features game/debug-tools --bin snapshot_tool -- "$@"

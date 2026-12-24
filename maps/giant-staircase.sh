#!/usr/bin/env bash
# Launch the game on the giant-staircase map. Maps are selected via --map; see
# crates/game/src/main.rs.
set -euo pipefail
exec "$(dirname "${BASH_SOURCE[0]}")/../play-game" --map giant-staircase "$@"

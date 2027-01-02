#!/usr/bin/env bash
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
source "$ROOT/scripts/dev-shell.sh"
ensure_dev_shell "$ROOT" "${BASH_SOURCE[0]}" "$@"
require_tools cargo rg
cd "$ROOT"
cargo test --locked --no-run 2>&1 | rg Executable | sed -E 's/.*\((.*)\)$/\1/'

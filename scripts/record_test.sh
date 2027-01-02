#!/usr/bin/env bash
set -euo pipefail
if [[ $# -lt 1 ]]; then
  echo "usage: $0 <test-filter>" >&2
  exit 2
fi
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
source "$ROOT/scripts/dev-shell.sh"
ensure_dev_shell "$ROOT" "${BASH_SOURCE[0]}" "$@"
require_tools cargo rg uftrace
cd "$ROOT"
uftrace record -a "$("$ROOT/scripts/print_test_binaries.sh" | rg playground)" "$1"

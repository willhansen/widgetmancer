#!/usr/bin/env bash
# Render a snapshot directory at two git revisions and report structured diffs.
# Usage: scripts/diff-revs.sh [--layers] <revA> <revB> <snapshot-dir>
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
source "$ROOT/scripts/dev-shell.sh"
ensure_dev_shell "$ROOT" "${BASH_SOURCE[0]}" "$@"
require_tools cargo git python3
layers=false
if [[ "${1:-}" == "--layers" ]]; then
  layers=true
  shift
fi
if [[ $# -ne 3 ]]; then
  echo "usage: $0 [--layers] <revA> <revB> <snapshot-dir>" >&2
  exit 2
fi
rev_a="$1"
rev_b="$2"
dir="$3"
root="$ROOT"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
"$root/scripts/render-at-rev.sh" "$rev_a" render "$dir" >"$tmp/a.txt"
"$root/scripts/render-at-rev.sh" "$rev_b" render "$dir" >"$tmp/b.txt"
"$root/snapshot-tool" diff-files-json "$tmp/a.txt" "$tmp/b.txt" >"$tmp/diff.json"
cat "$tmp/diff.json"
if [[ "$layers" == true ]]; then
  python3 - "$tmp/diff.json" >"$tmp/cells.txt" <<'PY'
import json, sys
data = json.load(open(sys.argv[1]))
seen = set()
for cell in data.get("cells", []):
    key = (cell["square_x"], cell["row"])
    if key in seen:
        continue
    seen.add(key)
    print(f"{key[0]} {key[1]}")
PY
  while read -r sx sy; do
    echo "=== layer trace at (${sx},${sy}) ==="
    "$root/scripts/render-at-rev.sh" "$rev_a" explain "$dir" "$sx" "$sy" --layers >"$tmp/a.layer"
    "$root/scripts/render-at-rev.sh" "$rev_b" explain "$dir" "$sx" "$sy" --layers >"$tmp/b.layer"
    diff -u "$tmp/a.layer" "$tmp/b.layer" || true
  done <"$tmp/cells.txt"
fi

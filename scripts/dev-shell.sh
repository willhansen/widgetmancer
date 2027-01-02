# Shared wrapper helper: keep all repo commands on the pinned Nix dev shell so
# they share one toolchain and Cargo fingerprint/cache. Source this file, call
# ensure_dev_shell with the flake root, caller script path, and args before
# using cargo, and use require_tools for commands the script cannot run without.
ensure_dev_shell() {
  local root="$1"
  local script="$2"
  shift 2
  if [[ -z "${IN_NIX_SHELL:-}" && -z "${_DEV_SHELL_GUARD:-}" ]] && command -v nix >/dev/null 2>&1; then
    export _DEV_SHELL_GUARD=1
    exec nix develop "$root" --command "$(readlink -f "$script")" "$@"
  fi
  # Keep the Cargo registry path inside the repo so host/container/Nix shells
  # with different HOME directories share the same source-path fingerprints.
  if [[ -n "${IN_NIX_SHELL:-}" ]]; then
    export CARGO_HOME="$root/target/cargo-home"
  fi
}

require_tools() {
  local missing=()
  local tool
  for tool in "$@"; do
    if ! command -v "$tool" >/dev/null 2>&1; then
      missing+=("$tool")
    fi
  done
  if (( ${#missing[@]} > 0 )); then
    printf 'missing required tool(s): %s (run inside `nix develop`)\n' "${missing[*]}" >&2
    exit 127
  fi
}

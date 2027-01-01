#!/usr/bin/env bash

set -euo pipefail

repo_root() {
  local dir
  dir="$(dirname "$(readlink -f "${BASH_SOURCE[0]}")")"
  echo "$dir/.."
}

log() {
  echo "$@"
}

require_dir() {
  local path="$1"
  if [[ ! -d "$path" ]]; then
    echo "missing directory: $path" >&2
    exit 1
  fi
}

pcb_examples_dir() {
  local root
  root="$(repo_root)"
  echo "$root/PetteriAimonen-focus-stack/examples/pcb"
}

mk_tmp() {
  local name="$1"
  local clean="${2:-}"
  local tmpdirInTmp="/tmp/myphoto-integration-tests"
  mkdir -p "$tmpdirInTmp"
  local root
  root="$(repo_root)"
  local tmpdirInRoot="$root/_integration_tests"
  ln -sfn "$tmpdirInTmp" "$tmpdirInRoot"
  local tmp="$root/_integration_tests/${name}"
  if [[ "$clean" == "clean" ]]; then
    rm -rf "$tmp"
  fi
  mkdir -p "$tmp"
  echo "$tmp"
}

prepare_pcb() {
  local tmp="$1"
  local examples
  examples="$(pcb_examples_dir)"
  require_dir "$examples"
  mkdir -p "$tmp/pcb"
  cp -r "$examples/pcb_"*".jpg" "$tmp/pcb"
}

# Run a command with DISPLAY unset, the way a headless host (no X server)
# looks to myphoto. Use this for every case that must work without a display.
without_display() {
  env -u DISPLAY "$@"
}

# Assert that a case ran Zerene only through the headless binary.
#
# Two independent sources, both written by a single process so they are never
# interleaved (the console lines of parallel and chunked runs are):
#
#   1. myphoto's own log ("<basename>.myphoto.log", produced because the case
#      runs with the default log redirection). Before launching Zerene it
#      records "Running Zerene Stacker with mode <mode>". The headless modes
#      are ZereneStackerHeadless, ZereneStackerParallel (always headless) and
#      ZereneStackerChunked _ True; ZereneStackerDefault and
#      ZereneStackerChunked _ False launch the GUI binary.
#   2. the per-invocation Zerene logs ("<prefix>.log" in the Zerene workdir).
#      The GUI binary dies there with "No X11 DISPLAY variable was set"
#      (java.awt.HeadlessException) when no display is available.
#
# Usage: assert_zerene_headless_log <myphoto-log> <zerene-invocation-log>...
assert_zerene_headless_log() {
  local myphoto_log="$1"
  shift
  if [[ ! -f "$myphoto_log" ]]; then
    echo "missing myphoto log: $myphoto_log" >&2
    exit 1
  fi
  local zs_logs=("$@")
  local headless_runs=0
  local gui_runs=0
  local line
  while IFS= read -r line; do
    case "$line" in
      *"mode ZereneStackerHeadless"* | *"mode ZereneStackerParallel"* | *"mode ZereneStackerChunked"*" True"*)
        headless_runs=$((headless_runs + 1))
        ;;
      *"mode ZereneStackerDefault"* | *"mode ZereneStackerChunked"*" False"*)
        gui_runs=$((gui_runs + 1))
        echo "GUI mode requested (expected a headless mode): $line" >&2
        ;;
      *"Running Zerene Stacker with mode"*)
        echo "unknown Zerene mode in log: $line" >&2
        gui_runs=$((gui_runs + 1))
        ;;
    esac
  done < <(grep 'Running Zerene Stacker with mode' "$myphoto_log" || true)
  local log
  for log in "${zs_logs[@]}"; do
    [[ -f "$log" ]] || continue
    if grep -q 'No X11 DISPLAY variable was set' "$log"; then
      echo "java.awt.HeadlessException in $log: the GUI binary ran without a display" >&2
      gui_runs=$((gui_runs + 1))
    fi
  done
  if [[ $headless_runs -eq 0 ]]; then
    echo "no headless Zerene run recorded in $myphoto_log" >&2
    exit 1
  fi
  if [[ $gui_runs -ne 0 ]]; then
    exit 1
  fi
  log "zerene headless check ok: $headless_runs headless run(s), 0 GUI"
}

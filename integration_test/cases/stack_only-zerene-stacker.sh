#!/usr/bin/env bash

set -euo pipefail

case_dir="$(dirname "$(readlink -f "$0")")"
. "$case_dir/../harness.sh"

tmpdir="$(mk_tmp test_stack_only-zerene-stacker)"
exec &> >(tee "$tmpdir.log")
log "tmpdir=$tmpdir"

prepare_pcb "$tmpdir"

cd "$tmpdir"
# Must work without an X display when headless mode is requested.
without_display "$(repo_root)/myphoto-stack.sh" --only-zerene-stacker --zerene-stacker-headless=true "$@" "$tmpdir/pcb/pcb_"*".jpg"
myphoto_log=$(ls "$tmpdir"/pcb/*/*.myphoto.log)
assert_zerene_headless_log "$myphoto_log" "$tmpdir"/pcb/*/*.myphoto/*zerene-stacker.workdir/*_zerene-{PMax,DMap}.log

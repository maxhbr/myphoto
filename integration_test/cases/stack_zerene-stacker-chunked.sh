#!/usr/bin/env bash

set -euo pipefail

case_dir="$(dirname "$(readlink -f "$0")")"
. "$case_dir/../harness.sh"

tmpdir="$(mk_tmp test_stack_zerene-stacker-chunked)"
exec &> >(tee "$tmpdir.log")
log "tmpdir=$tmpdir"

prepare_pcb "$tmpdir"

cd "$tmpdir"
# Both runs request headless mode and must work without an X display: chunked
# mode threads the headless flag into every chunk leaf, so no leaf may launch
# the GUI binary. The first run aligns (focus-stack), so chunking is disabled
# there; the second run stacks the pre-aligned chunk outputs in chunks.
without_display "$(repo_root)/myphoto-stack.sh" --export-to-parent --no-enfuse --zerene-stacker --zerene-stacker-headless=true --zerene-stacker-chunk-tree-height 2 "$@" "$tmpdir/pcb/pcb_"*".jpg"
without_display "$(repo_root)/myphoto-stack.sh" --no-sort --no-remove-outliers --no-breaking --no-unheif --no-align --no-enfuse --no-focus-stack --zerene-stacker-headless=true "$@" "$tmpdir/pcb/"*".myphoto/"*"zerene-stacker.workdir/"*PMax-Chunked_chunk*tif
# First run uses --export-to-parent, so its myphoto log is in pcb/ itself and
# its Zerene workdir is pcb/<basename>.myphoto/; the second run (inplace on
# the exported tiffs) logs next to those, in pcb/<basename>.myphoto/ too.
myphoto_logs=("$tmpdir"/pcb/*.myphoto.log "$tmpdir"/pcb/*/*.myphoto.log)
zs_logs=("$tmpdir"/pcb/*/*.myphoto/*zerene-stacker.workdir/*.log)
for myphoto_log in "${myphoto_logs[@]}"; do
  [[ -f "$myphoto_log" ]] || continue
  assert_zerene_headless_log "$myphoto_log" "${zs_logs[@]}"
done

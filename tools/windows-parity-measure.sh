#!/bin/sh
# tools/windows-parity-measure.sh — one system's half of the windows-parity
# stage: the copy's out/, FASL cache and scratch emptied (a cold run, as the
# gate is), then BLOCK... through windows-parity-run-blocks.sh, then the
# results streams copied to LOGDIR/out. internal record of 2026-12-17's measure.sh
# (~/play/plan-1155-work, uncommitted then), promoted by internal record of 2026-12-17: its
# blocks and copies are arguments and the environment, not constants.
#   tools/windows-parity-measure.sh win|wsl LOGDIR BLOCK...
# The copies are WIN_ROOT / WIN_ROOT_NATIVE / WIN_SBCL_NATIVE and WSL_ROOT, as
# windows-parity-run-blocks.sh reads them; CAP (default 5400) caps each block.
# MEASURE_CONTINUE=1 (the stage's early mode, internal record of 2026-12-19: one block per call)
# keeps what earlier calls left — out/, the FASL cache, LOGDIR's runs.tsv — so
# only the first call of a run starts cold.
set -eu
MODE=$1; LOGS=$2; shift 2
export LOGS
export CAP=${CAP:-5400}
HERE=$(cd "$(dirname "$0")" && pwd)
case $MODE in
  win) R=${WIN_ROOT:?} ;;
  wsl) R=${WSL_ROOT:?} ;;
  *) echo "usage: windows-parity-measure.sh win|wsl LOGDIR BLOCK..." >&2; exit 2 ;;
esac
mkdir -p "$R/out" "$R/tmp" "$LOGS"
if [ "${MEASURE_CONTINUE:-0}" != 1 ]; then
  rm -rf "$R/out" "$R/cache/common-lisp"
  mkdir -p "$R/out"
  find "$R/tmp" -mindepth 1 -maxdepth 1 -exec rm -rf {} + 2>/dev/null || true
fi
sh "$HERE/windows-parity-run-blocks.sh" "$MODE" "$@"
rm -rf "$LOGS/out"; cp -r "$R/out" "$LOGS/out"
echo "MEASURE-$MODE-DONE"

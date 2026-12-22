#!/bin/sh
# tools/windows-parity.sh — THE WINDOWS-PARITY STAGE (internal record of 2026-12-17; internal record of 2026-12-16 R1,
# internal record of 2026-12-17 Q1): the engine on SBCL for Windows against the engine on the the x86-64 Linux machine
# SBCL, the same commit from two copies, judged against the named platform
# difference list (data/windows-platform-differences.sexp). Runs on the the x86-64 Linux machine
# host, the only host with both systems.
#
#   tools/windows-parity.sh REF                 the LANDING stage: the corpus
#                                               blocks (qt3 with QT4, xslt30,
#                                               xslt40) and the nine engine-suite
#                                               labels internal record of 2026-12-17 made neutral
#   tools/windows-parity.sh --nightly REF       every block of the gate's shard
#                                               table (run-gate.lisp's `all')
#   tools/windows-parity.sh seed WIN-FROM WSL-FROM   make this stage's two copies
#                                               from existing ones (internal record of 2026-12-16's
#                                               build-copy.sh makes the first)
#   --early (before --nightly or REF), or WINDOWS_PARITY_EARLY=1: EARLY
#   FAILURE BY MEASUREMENT (decision #82, internal record of 2026-12-19): the halves run block by
#   block, each block judged alone when both halves have run it, and the stage
#   stops at the FIRST block with an UNNAMED difference — a difference beyond
#   the list's named entries, or a block that died or was capped — naming it;
#   its logs stay in the run's state directory. Off by default.
#   tools/windows-parity.sh halves RUN TOOLS LIST BLOCK...   step 3 alone,
#                                               for its cells (internal record of 2026-12-19's
#                                               early.sh): WINDOWS_PARITY_MEASURE
#                                               names the measure script
#
# WHAT IT DOES, for commit X = REF:
#   1. its helpers are taken from X itself (git archive), so the stage that runs
#      is the stage X carries, whatever this checkout is;
#   2. one bundle of X (a private ref refs/windows-parity/X, deleted after),
#      thin against what the copies already hold; each copy's engine/ moved to
#      X by windows-parity-update-copy.sh (dirty=0 required);
#   3. both systems IN PARALLEL, each cold (windows-parity-measure.sh: one
#      SBCL per block, in order, each capped); with --early, block by block,
#      each judged (the verdict's --block) before the next;
#   4. the verdict (windows-parity-verdict.py): RED for any suite or corpus case
#      that differs and is not named, and for any named entry of a covered label
#      that no longer differs; GREEN otherwise. No tolerance beyond the list.
# The last line is `WINDOWS-PARITY GREEN|RED X wall Ns' (tools/land.sh reads it).
#
# THE COPIES (configuration, not code; the environment wins):
#   WINDOWS_PARITY_WIN_ROOT_NATIVE  default %USERPROFILE%/play/windows-parity/copy
#   WINDOWS_PARITY_WIN_SBCL         default %USERPROFILE%\play\sbcl-2.6.9\PFiles\
#                                   Steel Bank Common Lisp\sbcl.exe
#   WINDOWS_PARITY_WSL_ROOT         default ~/play/windows-parity/wsl-copy
#   WINDOWS_PARITY_STATE            default ~/play/windows-parity/state (logs,
#                                   bundles; one directory per run)
#   WINDOWS_PARITY_REPO             the repository X is read from (default this
#                                   tree's)
# Everything Windows-side is written under the Windows copy, which must be under
# the user's play directory (nothing installed, nothing fetched).
#
# REMOTE (tools/land.sh's LAND_WINDOWS_PARITY_HOST, from a host without
# Windows): WINDOWS_PARITY_HOST=HOST[:PORT] pushes X to that host's checkout
# (WINDOWS_PARITY_REMOTE_REPO, default quicklisp/local-projects/cl-xml-vocabularies
# under the remote's home) as refs/windows-parity/X and runs this stage there,
# from X's own copy of this script; its output comes back, its last line the
# verdict.
set -eu
here=$(cd "$(dirname "$0")" && pwd -P)
REPO=${WINDOWS_PARITY_REPO:-$(cd "$here/.." && pwd -P)}
NINE="engine-gap-regressions+streamed-execution+validated-stream-differential+xqueryx-tests+register-render+name-lookups-resolve+gate-results+saxon-differential+records-dev-mode"
LANDING_BLOCKS="qt3 xslt30 xslt40 labels+$NINE"

die() { echo "windows-parity: $*" >&2; echo "WINDOWS-PARITY RED ${XS:-?} ($*)"; exit 1; }

EARLY=${WINDOWS_PARITY_EARLY:-0}
[ "${1:-}" = --early ] && { EARLY=1; shift; }

# Step 3: both halves. RUN the run's directory, TOOLS where the measure script
# and the verdict are, LIST the platform-difference list. Whole halves in
# parallel; or, EARLY, each block on both halves in parallel, then judged
# alone (exit 2 of the verdict: an unnamed difference or a dead block), the
# first such block ending the step: its name and red lines printed, return 3.
halves() {
  h_run=$1; h_tools=$2; h_list=$3; shift 3
  h_measure=${WINDOWS_PARITY_MEASURE:-$h_tools/windows-parity-measure.sh}
  if [ "$EARLY" != 1 ]; then
    ( sh "$h_measure" win "$h_run/win" "$@" > "$h_run/win.out" 2>&1 ) &
    h_pw=$!
    ( sh "$h_measure" wsl "$h_run/wsl" "$@" > "$h_run/wsl.out" 2>&1 ) &
    h_pl=$!
    wait $h_pw || true; wait $h_pl || true
    return 0
  fi
  if [ "${1:-}" = all ]; then
    # the blocks run-gate.lisp's BLOCK-NAMES gives, read as run-blocks.sh reads
    # them: run-gate.lisp loaded from the the x86-64 Linux machine copy's root (it reads
    # ROOT/engine/data/gate-shards.sexp beside itself), under a CLOSED source
    # registry, since it resolves nothing through ASDF
    cp "$INSTRUMENTS/run-gate.lisp" "$WSL_ROOT/run-gate.lisp"
    # shellcheck disable=SC2046
    set -- $(CL_SOURCE_REGISTRY='(:source-registry :ignore-inherited-configuration)' \
             sbcl --noinform --non-interactive --no-userinit --no-sysinit \
               --load "$WSL_ROOT/run-gate.lisp" --eval '(format t "~{~a~%~}" (plan-1126:block-names))' 2>/dev/null \
             | grep -v '^;')
    [ $# -gt 0 ] || { echo "windows-parity: --early: no blocks from $WSL_ROOT/run-gate.lisp's BLOCK-NAMES" >&2; return 1; }
  fi
  h_cont=0
  for h_b in "$@"; do
    ( MEASURE_CONTINUE=$h_cont sh "$h_measure" win "$h_run/win" "$h_b" >> "$h_run/win.out" 2>&1 ) &
    h_pw=$!
    ( MEASURE_CONTINUE=$h_cont sh "$h_measure" wsl "$h_run/wsl" "$h_b" >> "$h_run/wsl.out" 2>&1 ) &
    h_pl=$!
    wait $h_pw || true; wait $h_pl || true
    h_cont=1
    h_v=0
    python3 -I "$h_tools/windows-parity-verdict.py" --block "$h_b" "$h_run/wsl/out" "$h_run/win/out" \
      "$h_list" > "$h_run/early-$h_b.txt" 2>&1 || h_v=$?
    if [ "$h_v" -eq 2 ]; then
      echo "WINDOWS-PARITY EARLY-STOP block $h_b: an unnamed difference or a dead block (its logs: $h_run)"
      grep '^  RED' "$h_run/early-$h_b.txt" || true
      return 3
    fi
    echo "early: block $h_b — $(tail -n 1 "$h_run/early-$h_b.txt")"
  done
  return 0
}

if [ "${1:-}" = halves ]; then
  shift
  h_s=0; halves "$@" || h_s=$?
  exit $h_s
fi

if [ -n "${WINDOWS_PARITY_HOST:-}" ]; then
  # remote: X pushed there, the stage run from X's own copy of this script
  host=${WINDOWS_PARITY_HOST%:*}; port=22
  case $WINDOWS_PARITY_HOST in *:*) port=${WINDOWS_PARITY_HOST##*:};; esac
  [ "${1:-}" = --nightly ] && { flag=--nightly; shift; } || flag=
  [ "$EARLY" = 1 ] && flag="--early $flag"
  X=$(git -C "$REPO" rev-parse --verify "${1:?REF}^{commit}"); XS=$(git -C "$REPO" rev-parse --short=9 "$X")
  rrepo=${WINDOWS_PARITY_REMOTE_REPO:-quicklisp/local-projects/cl-xml-vocabularies}
  git -C "$REPO" push -q -f "ssh://$host:$port/~/$rrepo" "$X:refs/windows-parity/$XS"
  # a non-interactive ssh reads no login profile, so the remote's SBCL (on
  # the x86-64 Linux machine, ~/.local/bin, which Ubuntu's ~/.profile puts on PATH) would not be
  # found: the profile is read first (found at the first remote run, i465)
  exec ssh -p "$port" "$host" "if [ -r \$HOME/.profile ]; then . \$HOME/.profile >/dev/null 2>&1; fi; cd '$rrepo' && t=\$(mktemp) && git show '$X:tools/windows-parity.sh' > \"\$t\" && WINDOWS_PARITY_REPO=\$(pwd -P) sh \"\$t\" $flag '$X'; s=\$?; rm -f \"\$t\"; exit \$s"
fi

win_profile() {
  # from a Windows directory: cmd.exe refuses a the x86-64 Linux machine (UNC) working directory
  (cd /mnt/c && /mnt/c/Windows/System32/cmd.exe /c 'echo %USERPROFILE%' 2>/dev/null) | tr -d '\r' | tr '\\' /
}
PROFILE=${WINDOWS_PARITY_WIN_PROFILE:-$(win_profile)}
[ -n "$PROFILE" ] || die "no Windows profile through WSL interop (cmd.exe): not the WSL host?"
WIN_ROOT_NATIVE=${WINDOWS_PARITY_WIN_ROOT_NATIVE:-$PROFILE/play/windows-parity/copy}
WIN_ROOT=$(wslpath -u "$WIN_ROOT_NATIVE")
WIN_SBCL_NATIVE=${WINDOWS_PARITY_WIN_SBCL:-$(printf '%s' "$PROFILE/play/sbcl-2.6.9/PFiles/Steel Bank Common Lisp/sbcl.exe" | tr / '\\')}
WSL_ROOT=${WINDOWS_PARITY_WSL_ROOT:-$HOME/play/windows-parity/wsl-copy}
STATE=${WINDOWS_PARITY_STATE:-$HOME/play/windows-parity/state}
case "$WIN_ROOT_NATIVE/" in "$PROFILE"/play/*) ;; *) die "the Windows copy $WIN_ROOT_NATIVE is not under $PROFILE/play/";; esac
export WIN_ROOT WIN_ROOT_NATIVE WIN_SBCL_NATIVE WSL_ROOT

if [ "${1:-}" = seed ]; then
  # this stage's own copies, from existing ones: the Windows one copied by
  # Windows itself (robocopy, a part of Windows), the the x86-64 Linux machine one by cp
  from_win=${2:?WIN-FROM (a C:/… copy)}; from_wsl=${3:?WSL-FROM}
  [ -d "$WIN_ROOT/engine" ] || {
    mkdir -p "$WIN_ROOT"
    (cd /mnt/c && /mnt/c/Windows/System32/cmd.exe /c robocopy "$(printf %s "$from_win" | tr / '\\')" \
      "$(printf %s "$WIN_ROOT_NATIVE" | tr / '\\')" /E /NFL /NDL /NJH /NP /MT:16 > /dev/null) || true
  }
  [ -d "$WSL_ROOT/engine" ] || { mkdir -p "$(dirname "$WSL_ROOT")"; cp -a "$from_wsl" "$WSL_ROOT"; }
  rm -rf "$WIN_ROOT/out" "$WSL_ROOT/out" "$WIN_ROOT/cache/common-lisp" "$WSL_ROOT/cache/common-lisp"
  echo "seeded: $WIN_ROOT_NATIVE $(ls "$WIN_ROOT" | tr '\n' ' ')"
  echo "seeded: $WSL_ROOT $(ls "$WSL_ROOT" | tr '\n' ' ')"
  exit 0
fi

blocks=$LANDING_BLOCKS
[ "${1:-}" = --nightly ] && { blocks=all; shift; }
X=$(git -C "$REPO" rev-parse --verify "${1:?REF}^{commit}"); XS=$(git -C "$REPO" rev-parse --short=9 "$X")
for r in "$WIN_ROOT" "$WSL_ROOT"; do
  [ -d "$r/engine" ] && [ -f "$r/registry.txt" ] || die "no copy at $r — make one: plan-1134's build-copy.sh, or tools/windows-parity.sh seed WIN-FROM WSL-FROM"
done
t0=$(date +%s)
RUN=$STATE/run-$XS; rm -rf "$RUN"; mkdir -p "$RUN/x"
# 1. the stage's helpers, from X (WINDOWS_PARITY_HELPERS=DIR, a tree laid out
#    as this one, takes them from DIR instead: for work on the stage itself)
helpers="tools/windows-parity-run-blocks.sh tools/windows-parity-update-copy.sh
  tools/windows-parity-measure.sh tools/windows-parity-verdict.py data/windows-platform-differences.sexp
  docs/investigations/plan-1134/instruments/run-gate.lisp docs/investigations/plan-1134/instruments/ql-setup.lisp"
if [ -n "${WINDOWS_PARITY_HELPERS:-}" ]; then
  # shellcheck disable=SC2086
  (cd "$WINDOWS_PARITY_HELPERS" && tar -c $helpers) | tar -x -C "$RUN/x"
else
  # shellcheck disable=SC2086
  git -C "$REPO" archive "$X" $helpers | tar -x -C "$RUN/x"
fi
export INSTRUMENTS=$RUN/x/docs/investigations/plan-1134/instruments
# 2. one bundle, thin against the copies' commits; both copies moved to X
thin=""
for r in "$WIN_ROOT" "$WSL_ROOT"; do
  b=$(git -C "$r/engine" rev-parse -q --verify HEAD 2>/dev/null || true)
  [ -n "$b" ] && git -C "$REPO" cat-file -e "$b^{commit}" 2>/dev/null && thin="$thin ^$b"
done
git -C "$REPO" update-ref "refs/windows-parity/$XS" "$X"
# shellcheck disable=SC2086
git -C "$REPO" bundle create -q "$RUN/x.bundle" "refs/windows-parity/$XS" $thin 2>/dev/null \
  || git -C "$REPO" bundle create -q "$RUN/x.bundle" "refs/windows-parity/$XS"
git -C "$REPO" update-ref -d "refs/windows-parity/$XS"
sh "$RUN/x/tools/windows-parity-update-copy.sh" "$RUN/x.bundle" "$X" "$WIN_ROOT" "$WSL_ROOT" | tee "$RUN/update.log"
grep -q 'dirty=[1-9]' "$RUN/update.log" && die "a copy is not at X cleanly (see $RUN/update.log)"
# 3. both systems in parallel (whole halves, or with --early block by block)
stopped=0
# shellcheck disable=SC2086
halves "$RUN" "$RUN/x/tools" "$RUN/x/data/windows-platform-differences.sexp" $blocks || stopped=$?
cat "$RUN/win.out" "$RUN/wsl.out" | grep -v '^MEASURE-' || true
[ -d "$RUN/win/out" ] && [ -d "$RUN/wsl/out" ] || die "a half left no results (see $RUN/win.out, $RUN/wsl.out)"
# 4. the verdict
set +e
python3 -I "$RUN/x/tools/windows-parity-verdict.py" "$RUN/wsl/out" "$RUN/win/out" \
  "$RUN/x/data/windows-platform-differences.sexp" > "$RUN/verdict.txt" 2>&1
v=$?
cat "$RUN/verdict.txt"
set -e
wall=$(( $(date +%s) - t0 ))
echo "logs: $RUN"
if [ "$stopped" -eq 3 ]; then echo "WINDOWS-PARITY RED $X wall ${wall}s (early stop: see the EARLY-STOP line)"; exit 1; fi
if [ $v -eq 0 ]; then echo "WINDOWS-PARITY GREEN $X wall ${wall}s"; else echo "WINDOWS-PARITY RED $X wall ${wall}s"; exit 1; fi

#!/bin/sh
# tools/windows-parity-run-blocks.sh — run gate blocks (run-gate.lisp), one
# SBCL per block, one after another, each capped; its log to
# $LOGS/MODE-BLOCK.log and its RUN-1126 line appended to $LOGS/runs.tsv with
# the wall time measured here. internal record of 2026-12-16's
# internal record of 2026-12-16, promoted by
# internal record of 2026-12-17 for the windows-parity stage (tools/windows-parity.sh); one change:
# the runner and the shim it copies into the copy (run-gate.lisp,
# ql-setup.lisp) are read from $INSTRUMENTS (default internal record of 2026-12-16's instruments
# directory beside this tree), not from this script's own directory.
#   windows-parity-run-blocks.sh win BLOCK...   SBCL for Windows through the x86-64 Linux machine
#                     interop, from the copy at WIN_ROOT (as the x86-64 Linux machine sees it),
#                     WIN_ROOT_NATIVE (the same as C:/...), sbcl.exe at
#                     WIN_SBCL_NATIVE
#   windows-parity-run-blocks.sh wsl BLOCK...   the the x86-64 Linux machine SBCL, from WSL_ROOT
#   BLOCK may be `all' (run-gate.lisp's BLOCK-NAMES) or `labels+A+B…'.
# THE ENVIRONMENT each SBCL starts with, so the gate's own child SBCLs inherit
# it: HOME = ROOT/home (its quicklisp/setup.lisp the shim ql-setup.lisp; no
# .sbclrc), TMP/TEMP/TMPDIR = ROOT/tmp, XDG_CACHE_HOME = ROOT/cache,
# XDG_DATA_HOME = ROOT/data, XDG_CONFIG_HOME = ROOT/config (its
# source-registry.conf the copy's libraries, registry.txt), CL_SOURCE_REGISTRY
# the engine then that file; GIT_CEILING_DIRECTORIES ROOT's parent. On Windows
# PATH is System32, Windows and Git for Windows's cmd/ only; the variables
# cross by WSLENV, PATH by a batch file's SET. The opt-in shim switches of
# internal record of 2026-12-15/1134/1135 pass through as before (none is set by the stage).
set -eu
HERE=$(cd "$(dirname "$0")" && pwd)
INSTRUMENTS=${INSTRUMENTS:-$HERE/../docs/investigations/plan-1134/instruments}
LOGS=${LOGS:?set LOGS, the directory for the logs and runs.tsv}
CAP=${CAP:-7200}
mode=$1; shift
mkdir -p "$LOGS"
case $mode in
  win) ROOT=${WIN_ROOT:?}; NATIVE=${WIN_ROOT_NATIVE:?} ;;
  wsl) ROOT=${WSL_ROOT:?}; NATIVE=$ROOT ;;
  *) echo "usage: windows-parity-run-blocks.sh win|wsl BLOCK..." >&2; exit 2 ;;
esac
# the HOME each SBCL is given: a directory of the copy, not a user's home
CHILD_HOME=$ROOT/home
cp "$INSTRUMENTS/run-gate.lisp" "$ROOT/run-gate.lisp"
cp "$INSTRUMENTS/ql-setup.lisp" "$CHILD_HOME/quicklisp/setup.lisp"
# the libraries in ROOT/config/common-lisp/source-registry.conf, as the gate
# host has them in its XDG config, so a child given its own CL_SOURCE_REGISTRY
# (records-dev-mode's, xqueryx's cold children) still finds them; the engine
# first (every directory with a tracked .asd, asd-dirs.txt, as the gate's
# registry), by CL_SOURCE_REGISTRY, inheriting that file
mkdir -p "$ROOT/config/common-lisp"
{ echo "(:source-registry"
  while IFS= read -r d; do echo "  (:directory \"$NATIVE/$d\")"; done < "$ROOT/registry.txt"
  echo "  :ignore-inherited-configuration)"; } > "$ROOT/config/common-lisp/source-registry.conf"
registry="(:source-registry"
while IFS= read -r d; do registry="$registry (:directory \"$NATIVE/$d\")"; done < "$ROOT/asd-dirs.txt"
registry="$registry :inherit-configuration)"
if [ "${1:-}" = all ]; then
  set -- $(sbcl --noinform --non-interactive --no-userinit --no-sysinit \
             --load "$WSL_ROOT/run-gate.lisp" --eval '(format t "~{~a~%~}" (plan-1126:block-names))' 2>/dev/null \
           | grep -v '^;')
fi
for b in "$@"; do
  log="$LOGS/$mode-$b.log"
  start=$(date +%s)
  case $mode in
    win)
      # PATH by a batch file's SET (no quoting of the form through interop);
      # the other variables through WSLENV, verbatim
      printf '@set PATH=C:\\Windows\\System32;C:\\Windows;C:\\Program Files\\Git\\cmd\r\n@"%s" --dynamic-space-size 3072 --noinform --non-interactive --no-userinit --no-sysinit --load %s/run-gate.lisp --eval "(plan-1126:run :%s :cap %s)"\r\n' \
        "$WIN_SBCL_NATIVE" "$NATIVE" "$b" "$CAP" > "$ROOT/tmp-run-$b.cmd"
      (cd "$ROOT" &&
       HOME="$NATIVE/home" TEMP="$NATIVE/tmp" TMP="$NATIVE/tmp" TMPDIR="$NATIVE/tmp" \
       XDG_CACHE_HOME="$NATIVE/cache" XDG_CONFIG_HOME="$NATIVE/config" XDG_DATA_HOME="$NATIVE/data" \
       CL_SOURCE_REGISTRY="$registry" \
       GIT_CEILING_DIRECTORIES="$(dirname "$NATIVE")" \
       WSLENV="HOME:TEMP:TMP:TMPDIR:XDG_CACHE_HOME:XDG_CONFIG_HOME:XDG_DATA_HOME:CL_SOURCE_REGISTRY:GIT_CEILING_DIRECTORIES:PLAN1126_SHIM4:PLAN1126_SHIM5:CL_XML_VOCABULARIES_TZDIR:PLAN1126_CHILD_SHIM1:PLAN1135_SHIM3:PLAN1134_SHIM1:PLAN1134_SHIM6" \
       timeout $((CAP + 300)) /mnt/c/Windows/System32/cmd.exe /c "$(printf %s "$NATIVE" | tr / '\\\\')\\tmp-run-$b.cmd" \
         > "$log" 2>&1) || true
      ;;
    wsl)
      (cd "$ROOT" &&
       HOME="$CHILD_HOME" TMPDIR="$ROOT/tmp" TEMP="$ROOT/tmp" TMP="$ROOT/tmp" \
       XDG_CACHE_HOME="$ROOT/cache" XDG_CONFIG_HOME="$ROOT/config" XDG_DATA_HOME="$ROOT/data" \
       CL_SOURCE_REGISTRY="$registry" \
       GIT_CEILING_DIRECTORIES="$(dirname "$ROOT")" \
       timeout $((CAP + 300)) sbcl --dynamic-space-size 3072 --noinform --non-interactive --no-userinit --no-sysinit \
         --load "$ROOT/run-gate.lisp" --eval "(plan-1126:run :$b :cap $CAP)" \
         > "$log" 2>&1) || true
      ;;
  esac
  wall=$(( $(date +%s) - start ))
  line=$(tr -d '\r' < "$log" | grep -a -E '^RUN-1126(-CAP)? ' | tail -1 || true)
  [ -n "$line" ] || line="DIED (no RUN-1126 line; see $log)"
  printf '%s\t%s\t%s\t%s\n' "$mode" "$b" "$wall" "$line" >> "$LOGS/runs.tsv"
  printf '%s\t%s\t%ss\t%.200s\n' "$mode" "$b" "$wall" "$line"
done

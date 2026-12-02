#!/bin/sh
# tools/dependency-map.sh — regenerate data/dependency-map.sexp and
# docs/dependency-map.md (tools/dependency-map.lisp, DEPENDENCY-MAP:RUN) in a
# CLEAN environment: env -i, HOME / XDG directories and an EMPTY FASL cache
# under WORK, Quicklisp from QL-DIR, and a source registry of exactly the trees
# given (:ignore-inherited-configuration), so nothing on this machine's own
# registry or cache can stand in for a dependency or a compile.
#
#   tools/dependency-map.sh QL-DIR WORK OUT-SEXP OUT-MD REPO=DIR... [+DIR...]
#
#   QL-DIR    a Quicklisp install (its setup.lisp); its dist names the externals
#   WORK      a directory that must not exist yet: home, XDG dirs, the cache, the log
#   REPO=DIR  a repository of the project: its .asd files are mapped
#   +DIR      a tree on the registry that is NOT mapped (a third-party
#             dependency outside Quicklisp, e.g. lwcells)
#
# The seconds are a cold build's (the cache starts empty); the run takes as
# long as compiling everything once (measured: see the map's header).
set -e
QL=$1; WORK=$2; SEXP=$3; MD=$4; shift 4
[ -f "$QL/setup.lisp" ] || { echo "no $QL/setup.lisp"; exit 2; }
[ -e "$WORK" ] && { echo "REFUSING: $WORK exists (the cache must start empty)"; exit 2; }
HERE=$(cd "$(dirname "$0")" && pwd -P)
REG="(:source-registry"; REPOS=""
for a in "$@"; do
  case "$a" in
    +*) REG="$REG (:tree \"${a#+}/\")" ;;
    *=*) n=${a%%=*}; d=${a#*=}; REG="$REG (:tree \"$d/\")"; REPOS="$REPOS (\"$n\" . #p\"$d/\")" ;;
  esac
done
REG="$REG :ignore-inherited-configuration)"
mkdir -p "$WORK/home" "$WORK/config" "$WORK/data" "$WORK/cache"
env -i PATH=/usr/bin:/bin:/opt/homebrew/bin HOME="$WORK/home" \
  XDG_CONFIG_HOME="$WORK/config" XDG_DATA_HOME="$WORK/data" XDG_DATA_DIRS="$WORK/data" \
  XDG_CACHE_HOME="$WORK/cache" CL_SOURCE_REGISTRY="$REG" \
  sbcl --dynamic-space-size 3072 --no-sysinit --no-userinit --non-interactive \
    --load "$QL/setup.lisp" --load "$HERE/dependency-map.lisp" \
    --eval "(let ((m (dependency-map:run :repos '($REPOS) :sexp #p\"$SEXP\" :md #p\"$MD\")))
              (format t \"~&MAP ~d systems, ~d externals, ~d failed~%\"
                      (length (getf m :systems)) (length (getf m :externals)) (length (getf m :failed))))" \
  > "$WORK/run.log" 2>&1
tail -3 "$WORK/run.log"

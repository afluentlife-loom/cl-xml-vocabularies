#!/bin/sh
# tools/upstream-threads/check.sh — re-engage the QT4CG threads the engine's
# draft readings follow, in one command (internal record of 2026-11-06 S2).
#
#   tools/upstream-threads/check.sh
#
# GETs every thread of threads.tsv (gh api when gh is authenticated, else curl
# of the public API with no token, and says which) and prints, per thread,
# UNCHANGED, TOUCHED (only its update time moved: a label, an edited post) or
# CHANGED (state, comment count, a cross-referencing PR, a new commit to the
# tracked source), each CHANGED or TOUCHED line naming the
# docs/xslt-40-draft-errata.md items whose Upstream block says what to do.
# Read-only: no request it makes can write anywhere.
#
# Exit: 0 nothing moved · 1 a thread changed or was touched · 2 a GET failed.
# SBCL: the sbcl to run (default sbcl); in a play worktree, pass the pinned one.
HERE=$(cd "$(dirname "$0")" && pwd -P)
exec ${SBCL:-sbcl} --dynamic-space-size 2048 --non-interactive \
  --eval '(setf *compile-verbose* nil *load-verbose* nil)' \
  --load "$HERE/upstream-threads.lisp" --eval '(upstream-threads:main)'

#!/bin/sh
# STREAM-TYPE-OF against the W3C posture-and-sweep sets, EXACTLY, and
# against the Recommendation's own worked examples — cold, ~1 min
# (the load is most of it; the 66,643 rows score in seconds).
#
#   tools/stream-type-check.sh            the full scorer, verbose
#   tools/stream-type-check.sh --cells    the 39 REC example cells only
#
# The gate runs the same checker as `stream-type-conformance'
# (tools/verify-everything.lisp); this is the loop while editing
# src/eval/stream-type.lisp. Narrative: streamability-typing-2026-09.
set -e
cd "$(dirname "$0")/.."
# Pin the source registry to THIS checkout — ASDF decides which tree is
# read and written, and from a git worktree it finds the system in the
# PRIMARY checkout. See tools/script-pin-check.lisp.
CL_SOURCE_REGISTRY="$(pwd -P)//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY

case "${1:-}" in
  --cells) run='(multiple-value-bind (p f) (cl-xml-vocabularies/test::run-stream-type-spec-cells :verbose t) (format t "~&stream-type cells: ~D pass, ~D fail~%" p f) (uiop:quit (if (zerop f) 0 1)))' ;;
  "")      run='(multiple-value-bind (p f) (cl-xml-vocabularies/test::run-stream-type-conformance :verbose t) (format t "~&stream-type-conformance: pass ~D fail ~D~%" p f) (uiop:quit (if (zerop f) 0 1)))' ;;
  *) echo "unknown option: $1" >&2; exit 2 ;;
esac

exec sbcl --dynamic-space-size 3072 --non-interactive \
    --load ~/quicklisp/setup.lisp \
    --eval '(asdf:load-system :cl-xml-vocabularies/test)' \
    --eval '(asdf:load-system :cl-xml-vocabularies/xpath-stream)' \
    --eval '(load "test/streamability-driver.lisp")' \
    --eval '(load "test/stream-type-driver.lisp")' \
    --eval "$run"

#!/bin/sh
# tools/xlink-examples.sh — regenerate test/xlink-test/examples/ from the
# tracked XLink 1.1 REC through tools/xlink-examples.xsl, applied to the
# document's SEMANTIC form by this engine (the same form spec-queries
# reads). Pinned to this checkout, like spec-convert.sh, because ASDF
# would otherwise resolve to the primary tree from a worktree. Loads
# /impl, not the umbrella: spec-queries needs the ENGINE, and the
# umbrella does not carry it (measured 2026-09-05 — the script as first
# written died on "the engine is not loaded").
set -e
cd "$(dirname "$0")/.."
CL_SOURCE_REGISTRY="$(pwd -P)//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
exec sbcl --non-interactive \
     --eval '(require :asdf)' \
     --eval '(handler-bind ((warning (function muffle-warning))) (asdf:load-system "cl-xml-vocabularies/impl" :verbose nil))' \
     --eval '(load "tools/spec-queries.lisp")' \
     --eval '(load "tools/xlink-conformance.lisp")' \
     --eval '(format t "~&~A~%" (xlink-conformance:regenerate-examples))'

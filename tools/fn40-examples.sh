#!/bin/sh
# tools/fn40-examples.sh — regenerate test/fn40-examples.xml from the
# tracked F&O 4.0 draft through tools/fn40-examples.xsl, run by this
# engine. Pinned to this checkout, like tools/xlink-examples.sh, because
# ASDF would otherwise resolve to the primary tree from a worktree.
# `--check' exits 1 when the tracked file is not what the draft gives.
set -e
cd "$(dirname "$0")/.."
CL_SOURCE_REGISTRY="$(pwd -P)//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
form='(format t "~&~A~%" (fn40-examples:regenerate))'
[ "$1" = "--check" ] && form='(if (fn40-examples:fresh-p) (format t "~&fn40-examples: fresh~%") (progn (format t "~&fn40-examples: STALE~%") (sb-ext:exit :code 1)))'
exec sbcl --dynamic-space-size 3072 --non-interactive \
     --eval '(require :asdf)' \
     --eval '(handler-bind ((warning (function muffle-warning))) (asdf:load-system "cl-xml-vocabularies/impl" :verbose nil))' \
     --eval '(load "tools/fn40-examples.lisp")' \
     --eval "$form"

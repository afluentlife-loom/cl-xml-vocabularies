#!/bin/sh
# tools/stream-usages-40.sh — regenerate src/eval/stream-usages-40-derived.lisp
# from TRACKED sources only.
#
#   specs/xslt-rec30.xml               the W3C source, TRACKED
#     | specs/to-semantic-xhtml.xsl
#     v
#   (intermediate, in memory)
#     | tools/stream-usages.xsl        one row per XSLT 3.0 §19.8.9 entry
#     v
#   src/eval/stream-usages-40-derived.lisp   TRACKED, an ASDF component
#
# The header/footer live in tools/derived-tables.lisp beside the other
# derived tables, so the generator and the freshness check read one
# definition. The stylesheet TERMINATES rather than emit a partial
# table: the list must be found once, every entry must parse, and
# there is a row floor.
set -e
cd "$(dirname "$0")/.."
# Pin the source registry to THIS checkout — ASDF decides which tree is
# read and written, and from a git worktree it finds the system in the
# PRIMARY checkout. See tools/script-pin-check.lisp.
CL_SOURCE_REGISTRY="$(pwd -P)//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
exec sbcl --dynamic-space-size 3072 --non-interactive \
     --eval '(require :asdf)' \
     --eval '(asdf:load-system "cl-xml-vocabularies/impl")' \
     --eval '(load "tools/derived-tables.lisp")' \
     --eval '(derived-tables:emit "src/eval/stream-usages-40-derived.lisp")'

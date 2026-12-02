#!/bin/sh
# tools/fn-options-40.sh — regenerate src/fn/fn40-options-derived.lisp
# from TRACKED sources only.
#
#   specs/functions-and-operators-40.xml   F&O 4.0 Editor's Draft, TRACKED
#     | specs/to-semantic-xhtml.xsl
#     v
#   (intermediate, in memory)
#     | tools/fn-options-40.xsl        one row per function: its option names
#     v
#   src/fn/fn40-options-derived.lisp   TRACKED, an ASDF component
#
# The header/footer live in tools/derived-tables.lisp beside the other
# derived tables, so the generator and the freshness check read one
# definition. The stylesheet TERMINATES rather than emit a partial
# table: every options table must yield a key, and there is a
# function floor.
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
     --eval '(derived-tables:emit "src/fn/fn40-options-derived.lisp")'

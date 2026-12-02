#!/bin/sh
# tools/b2-arith.sh — regenerate src/types/b2-arith-derived.lisp (XPath 3.1
# appendix B.2) and src/types/b2-arith-40-derived.lisp (XPath 4.0 §4.9,
# since 2026-10-22) from TRACKED sources only.
#
#   specs/xpath-rec31.xml              the W3C source, TRACKED
#     | specs/to-semantic-xhtml.xsl
#     v
#   (intermediate, in memory)
#     | tools/b2-arith.xsl             one row per declared operator
#     v
#   src/types/b2-arith-derived.lisp    TRACKED, an ASDF component
#
# The header/footer live in tools/derived-tables.lisp with the three
# tables that already work this way, so the generator and the freshness
# check read one definition. The stylesheet TERMINATES rather than emit
# a partial table: one Binary and one Unary table, fixed column counts,
# and row FLOORS — a lost row here is a refusal not made, which is the
# direction in which a defect is rewarded.
set -e
cd "$(dirname "$0")/.."
# Pin the source registry to THIS checkout. The line above sets a
# working directory; ASDF is what decides which tree is READ and
# WRITTEN, via asdf:system-source-directory, and from a git worktree it
# finds the system in the PRIMARY checkout. See tools/spec-convert.sh
# for the measurement: unpinned, its --check reported a PASS against
# the wrong tree. Trailing empty entry = "then the usual
# configuration", so quicklisp is still found.
CL_SOURCE_REGISTRY="$(pwd -P)//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
exec sbcl --dynamic-space-size 3072 --non-interactive \
     --eval '(require :asdf)' \
     --eval '(asdf:load-system "cl-xml-vocabularies/impl")' \
     --eval '(load "tools/derived-tables.lisp")' \
     --eval '(derived-tables:emit "src/types/b2-arith-derived.lisp")' \
     --eval '(derived-tables:emit "src/types/b2-arith-40-derived.lisp")'

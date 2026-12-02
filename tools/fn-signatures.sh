#!/bin/sh
# tools/fn-signatures.sh — regenerate src/eval/fn-signatures-derived.lisp
# from TRACKED sources only.
#
#   specs/functions-and-operators-rec31.xml   the W3C source, TRACKED
#     | specs/to-semantic-xhtml.xsl           puts the section's id ON the section
#     v
#   (intermediate, in memory)
#     | tools/fn-signatures.xsl               one row per declared signature
#     v
#   src/eval/fn-signatures-derived.lisp       TRACKED, an ASDF component
#
# THE HEADER, THE ENUMERATION AND THE FOOTER LIVE IN tools/derived-tables.lisp,
# beside the two tables that already worked this way — one definition that
# the generator (`emit`) and the freshness check (`render`) both read. See
# that file's header for why a second renderer would have been a second
# source of the drift the check exists to catch.
#
# THE TABLE LANDS IN src/eval/, NOT src/spec-cohesion/, and that is
# deliberate. spec-cohesion is `:depends-on ()` so the citation extractor
# can run with no engine; this table's CONSUMER is the engine's function
# call door, and the same move was made for B.2 in src/types/compare-table
# .lisp — the transcription goes where the dispatch that reads it lives,
# or there are two copies.
#
# The stylesheet TERMINATES rather than emit a table that does not account
# for every proto in the document: outermost + nested must equal all, every
# signature must have a name, and every declared argument must have exactly
# one declared type. Each of those three assertions is a defect that was
# measured while scoping and that leaves the row count plausible.
#
# No --check mode: the gate checks this artefact every run
# (`ontology-freshness`).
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
     --eval '(derived-tables:emit "src/eval/fn-signatures-derived.lisp")'

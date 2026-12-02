#!/bin/sh
# tools/fn-records-40.sh — regenerate src/eval/fn-records-40-derived.lisp
# from TRACKED sources only: F&O 4.0's built-in nominal record types.
#
#   specs/functions-and-operators-40.xml    the QT4 CG draft, TRACKED
#     | specs/to-semantic-xhtml.xsl         puts the section's id ON the section
#     v
#   (intermediate, in memory)
#     | tools/fn-records-40.xsl             one row per record type Appendix C lists
#     v
#   src/eval/fn-records-40-derived.lisp     TRACKED, read by EVAL::BUILTIN-RECORD-TYPES
#
# The header and footer live in tools/derived-tables.lisp, one definition
# that the generator (`emit`) and the freshness check (`render`) both read.
# No --check mode: the gate checks this artefact every run
# (`ontology-freshness`).
set -e
cd "$(dirname "$0")/.."
# Pin the source registry to THIS checkout — see tools/spec-convert.sh
# for the measurement that made this mandatory.
CL_SOURCE_REGISTRY="$(pwd -P)//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
exec sbcl --dynamic-space-size 3072 --non-interactive \
     --eval '(require :asdf)' \
     --eval '(asdf:load-system "cl-xml-vocabularies/impl")' \
     --eval '(load "tools/derived-tables.lisp")' \
     --eval '(derived-tables:emit "src/eval/fn-records-40-derived.lisp")'

#!/bin/sh
# tools/fn-signatures-40.sh — regenerate src/eval/fn-signatures-40-derived.lisp
# from TRACKED sources only. The 4.0 sibling of tools/fn-signatures.sh;
# read that file's header first, then tools/fn-signatures-40.xsl for the
# four markup changes between the generations.
#
#   specs/functions-and-operators-40.xml    the QT4 CG draft, TRACKED
#     | specs/to-semantic-xhtml.xsl         puts the section's id ON the section
#     v
#   (intermediate, in memory)
#     | tools/fn-signatures-40.xsl          one row per declared signature
#     v
#   src/eval/fn-signatures-40-derived.lisp  TRACKED, NOT yet an ASDF component
#
# NOT AN ASDF COMPONENT, deliberately: nothing reads this table yet. It
# landed with the 4.0 corpus as the foundation the later stages read, and
# it joins the build on the day the function-call door consults it.
# Freshness is gated meanwhile (`ontology-freshness`), so it cannot drift
# from the document while it waits.
#
# THE SOURCE IS AN EDITOR'S DRAFT, so unlike the nine frozen RECs this
# artefact WILL move when upstream does. That is what the retrieval
# SHA-256 in specs/functions-and-operators-40.xml's {xml-fix} header is
# for: it says which retrieval these 386 rows were read from.
#
# THE HEADER, THE ENUMERATION AND THE FOOTER LIVE IN tools/derived-tables.lisp,
# beside the four tables that already worked this way — one definition that
# the generator (`emit`) and the freshness check (`render`) both read.
#
# The stylesheet TERMINATES rather than emit a table it cannot vouch for:
# the proto partition must close, every signature must have a name, every
# proto must have exactly one return-type row and every row a type to read,
# defaults must be contiguous from the right, and the two independent
# derivations of a declared type must agree wherever both exist. Each of
# those five was broken on purpose and watched go red before this ran.
#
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
     --eval '(derived-tables:emit "src/eval/fn-signatures-40-derived.lisp")'

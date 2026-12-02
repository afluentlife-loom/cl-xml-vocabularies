#!/bin/sh
# tools/spec-sections.sh — regenerate src/spec-cohesion/sections-derived.lisp
# from TRACKED sources only.
#
#   specs/<spec>.xml                  the W3C source, TRACKED
#     | specs/to-semantic-xhtml.xsl   puts the section's id ON the section
#     v
#   (intermediate, in memory)
#     | tools/spec-sections.xsl       one (number anchor title) per section
#     v
#   src/spec-cohesion/sections-derived.lisp   TRACKED, and an ASDF component
#
# THE HEADER, THE ENUMERATION AND THE FOOTER ARE NOT IN THIS FILE ANY
# MORE. They moved WHOLE into tools/derived-tables.lisp on 2026-08-31,
# because the freshness check added the same day has to RENDER this
# artefact to compare it, and a Lisp copy of a shell-assembled header
# would have been a second definition — the check meant to catch drift
# planting a fresh source of it. Generator and checker now read one
# definition: this script calls `derived-tables:emit`, which writes;
# `ontology-freshness` calls `derived-tables:render`, which does not.
# The enumeration and the note on which specs it omits are the
# *TABLES* docstring there.
#
# THE bin/cl-xslt CAVEAT IS RETIRED WITH THE CODE THAT NEEDED IT. This
# said "bin/cl-xslt IS A BUILD ARTEFACT and can be older than the
# source"; rendering now goes through the LOADED engine, which has no
# binary to be stale. It is slower and it cannot lie about its age.
#
# No --check mode: the gate checks this artefact every run
# (`ontology-freshness`). A --check nobody invokes is the failure this
# whole arc is about.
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
     --eval '(derived-tables:emit "src/spec-cohesion/sections-derived.lisp")'

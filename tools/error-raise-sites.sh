#!/bin/sh
# tools/error-raise-sites.sh — regenerate
# src/spec-cohesion/error-raise-sites-derived.lisp from TRACKED sources only.
#
#   specs/<spec>.xml                    the W3C source, TRACKED
#     | specs/to-semantic-xhtml.xsl     puts the section's id ON the section
#     v
#   (intermediate, in memory)
#     | tools/error-raise-sites.xsl     one row per error code
#     v
#   src/spec-cohesion/error-raise-sites-derived.lisp   TRACKED, an ASDF component
#
# THE HEADER, THE ENUMERATION AND THE FOOTER ARE NOT IN THIS FILE ANY
# MORE. They moved WHOLE into tools/derived-tables.lisp on 2026-08-31 —
# see that file for why, and for the four-of-sixteen enumeration and the
# list of tracked documents it deliberately omits, each with its reason.
#
# The stylesheet still TERMINATES rather than emit a table that does not
# account for every mention, so an extraction that loses rows fails here
# rather than shipping a short table. What is retired is the caveat about
# bin/cl-xslt being a stale build artefact: rendering goes through the
# LOADED engine, which has no binary to be older than the source.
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
     --eval '(derived-tables:emit "src/spec-cohesion/error-raise-sites-derived.lisp")'

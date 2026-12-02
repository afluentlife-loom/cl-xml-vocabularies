#!/bin/sh
# tools/spec-convert.sh KEY [RETRIEVED-FILE] — regenerate specs/KEY.xml
# from its dated source through tools/spec-convert.lisp (cl-html5-parser),
# keeping the curated {xml-fix} header. Without RETRIEVED-FILE the dated
# URL registered in spec-convert:*documents* is fetched with curl.
#
#   tools/spec-convert.sh xpath-rec31                 # fetch and regenerate
#   tools/spec-convert.sh xpath-rec31 /tmp/x.html     # from a local retrieval
#   tools/spec-convert.sh --check xpath-rec31 [FILE]  # the runnable claim:
#                                  is the tracked body byte-identical to
#                                  CONVERT of the source?  exit 1 if not
set -e
cd "$(dirname "$0")/.."

# PIN THE SOURCE REGISTRY TO THIS CHECKOUT. The cd above sets the working
# directory, and that is not enough: every path this script touches is
# resolved by spec-convert's TRACKED-PATH through
# asdf:system-source-directory, so ASDF decides which tree is read and
# written -- and from a git worktree ASDF finds the system in the PRIMARY
# checkout.
#
# Measured 2026-09-02, and the loud failure is the lucky one. Acquiring a
# document that the primary tree does not have yet dies with
# FILE-DOES-NOT-EXIST naming a primary-tree path. But once the file
# exists in both, `--check' READS THE PRIMARY COPY AND REPORTS PASS:
# perturbing only the worktree's specs/xpath-datamodel-rec31.xml and
# running unpinned still printed "body byte-identical", while the same
# command pinned printed "differs at byte 639438". A runnable claim that
# passes against the wrong file is worse than one that crashes.
#
# The idiom is tools/clone-gate.sh's, which pins for the same reason: a
# trailing empty entry means "then the usual configuration", so quicklisp
# and the dists are still found. Any inherited value is kept after ours,
# so an explicit CL_SOURCE_REGISTRY still works and this tree still wins.
CL_SOURCE_REGISTRY="$(pwd -P)//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
mode=regenerate
if [ "$1" = "--check" ]; then mode=check; shift; fi
key="$1"; src="$2"
[ -n "$key" ] || { echo "usage: $0 [--check] KEY [RETRIEVED-FILE]" >&2; exit 2; }
if [ -n "$src" ]; then srcarg=":source \"$src\""; else srcarg=""; fi
exec sbcl --non-interactive \
     --eval '(require :asdf)' \
     --eval '(handler-bind ((warning (function muffle-warning))) (asdf:load-system "cl-xml-vocabularies" :verbose nil))' \
     --eval '(load "tools/spec-convert.lisp")' \
     --eval "(multiple-value-bind (ok msg) (spec-convert:$mode \"$key\" $srcarg) (when msg (format t \"~&~A~%\" msg)) (sb-ext:exit :code (if (or ok (eq '$mode 'regenerate)) 0 1)))"

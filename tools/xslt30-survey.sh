#!/bin/sh
# Full XSLT 3.0 conformance survey.
#
# The heap size is the point of this script. The 1GB SBCL default
# exhausts around set 130 of 234 — forty minutes in, with no partial
# results — so the flag is not optional and is easy to forget. The
# driver also guards it and will refuse in one second with this same
# command, but having the correct invocation IN THE REPO means nobody
# has to be told twice.
#
# 12288 -> 24576 on 2026-08-19, measured, and the REASON matters more
# than the number: the survey's memory is now dominated by the
# STREAMING sets executing rather than skipping. Before
# xsl:source-document existed they skipped wholesale (sx-IntersectExpr
# was 64 run / 0 pass / 64 skip); now they run non-streaming, which
# means every one of them materialises its whole source document at
# ~10x file size (measured: a 10.9 MB input retains 110 MB). The
# survey went 2:11 within 3 GB -> 10:41 within 12 GB, and the §9.4
# as=-sequence fix — which makes yet MORE of those cases get far
# enough to do real work — pushed it over 12 GB at set 219 of 234
# while the same tree without that fix completed.
#
# So this ceiling is not a leak and raising it is not a fix: it is the
# cost of passing streaming tests WITHOUT streaming. Every future
# correctness fix in this area buys passes and pays heap. The real
# remedy is a streamed executor (narrative streaming-remainder-2026-08
# Arc 5 + the executor it feeds), not a bigger number here. Raise
# again only with a measurement, and expect to keep raising until
# that lands.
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
# --audit: the UNSUPPORTED-FEATURE AUDIT instead (tools/unsupported-feature-
# audit.lisp): the survey twice, with *UNSUPPORTED-FEATURES* declared and
# lifted, and the pass delta — is a declared-unsupported feature now
# supported? Two surveys, so the survey's heap and the survey's cadence: not
# a gate suite (internal record of 2026-11-09, review G7, David's decision of 2026-11-09; measured cost in
# data/unsupported-feature-audit-outcome.sexp, where each run's outcome is
# recorded by hand, dated).
if [ "${1:-}" = --audit ]; then
  shift
  exec sbcl --dynamic-space-size 24576 --non-interactive \
      --load ~/quicklisp/setup.lisp \
      --eval '(asdf:load-system :cl-xml-vocabularies/test)' \
      --eval '(load "test/xslt30-driver.lisp")' \
      --eval '(load "tools/unsupported-feature-audit.lisp")' \
      --eval '(format t "~&AUDIT ~s~%" (unsupported-feature-audit:run))' \
      "$@"
fi
exec sbcl --dynamic-space-size 24576 --non-interactive \
    --load ~/quicklisp/setup.lisp \
    --eval '(asdf:load-system :cl-xml-vocabularies/test)' \
    --eval '(load "test/xslt30-driver.lisp")' \
    --eval '(cl-xml-vocabularies/test::run-xslt30-survey)' \
    "$@"

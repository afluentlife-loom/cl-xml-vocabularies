#!/bin/sh
# Run only the conformance sets a change can reach.
#
# The INNER LOOP, not the arbiter: seconds instead of minutes, and a
# green result here is not a green gate. When nothing maps, it says so
# rather than returning an empty pass.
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
exec sbcl --dynamic-space-size 4096 --non-interactive \
    --load ~/quicklisp/setup.lisp \
    --eval '(asdf:load-system :cl-xml-vocabularies/test)' \
    --eval '(load "test/qt3-driver.lisp")' \
    --eval '(load "test/xslt30-driver.lisp")' \
    --eval '(load "tools/select-tests.lisp")' \
    --eval "(select-tests:run-selected :against ${1:+\"$1\"}${1:-nil})"

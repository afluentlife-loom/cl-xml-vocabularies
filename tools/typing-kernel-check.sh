#!/bin/sh
# The typing kernel's law suite, cold, in seconds.
#
#   tools/typing-kernel-check.sh            laws + parity + oracles (~1 min:
#                                           the parity tier loads the evaluator)
#   tools/typing-kernel-check.sh --laws     laws + oracles only, no engine (~2 s)
#   tools/typing-kernel-check.sh --no-oracles
#
# WHY A SEPARATE RUNNER. The kernel has zero dependencies by design so
# that its suite can run without the engine — David's constraint for
# the arc (narrative typing-kernel-2026-09: "we want the testing cycle
# to be efficient"). The 15-minute gate also runs this file's checker
# (tools/verify-everything.lisp), but the loop while editing the
# kernel is this script with --laws.
set -e
cd "$(dirname "$0")/.."
# Pin the source registry to THIS checkout — ASDF decides which tree is
# read and written, and from a git worktree it finds the system in the
# PRIMARY checkout. See tools/script-pin-check.lisp.
CL_SOURCE_REGISTRY="$(pwd -P)//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY

parity=t
oracles=t
for a in "$@"; do
  case "$a" in
    --laws) parity=nil ;;
    --no-oracles) oracles=nil ;;
    *) echo "unknown option: $a" >&2; exit 2 ;;
  esac
done

if [ "$parity" = t ]; then
  engine='(asdf:load-system :cl-xml-vocabularies/xpath-eval)'
else
  engine='(asdf:load-system :cl-xml-vocabularies/atomic-types)'
fi

exec sbcl --dynamic-space-size 3072 --non-interactive \
    --load ~/quicklisp/setup.lisp \
    --eval '(asdf:load-system :cl-xml-vocabularies/typing-kernel)' \
    --eval "$engine" \
    --eval '(load "tools/typing-kernel-check.lisp")' \
    --eval "(typing-kernel-check:main :parity $parity :oracles $oracles)"

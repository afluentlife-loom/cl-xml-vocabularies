#!/bin/sh
# tools/check-context-citations.sh — the one-command pre-edit check.
#
# Every reader citation in src/xquery/context-table.lisp, verified with
# the same judgment test/context-table-guard.lisp makes, in about a
# second and without loading the engine. Run it after any edit to a
# cited file — src/eval/eval.lisp, src/eval/environment.lisp,
# src/dom/navigator.lisp, src/xquery/eval.lisp and
# src/xquery/xqueryx.lisp are the five that keep moving — rather than
# letting the forty-minute gate be what discovers a one-minute repair.
#
#   tools/check-context-citations.sh          check
#   tools/check-context-citations.sh --fix    check, then relocate by content
#   tools/check-context-citations.sh --list   check, showing every row
#
# Exit: 0 clean, 1 findings, 2 the checker refused to judge.
set -eu
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
exec sbcl --noinform --disable-debugger --no-sysinit --no-userinit \
     --eval "(load \"$here/check-context-citations.lisp\")" \
     --eval '(cl-xml-vocabularies/context-citations::main)' \
     --end-toplevel-options "$@"

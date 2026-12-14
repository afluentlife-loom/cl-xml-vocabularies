#!/bin/sh
# tools/decision-trace.sh — the decision trace from a shell (tools/decision-trace.lisp;
# internal record of 2026-12-08). Pinned to THIS checkout: ASDF resolves its systems here
# (CL_SOURCE_REGISTRY), never in the primary. No engine is loaded.
#
#   tools/decision-trace.sh 1745               # what decision of 2026-12-07 changed
#   tools/decision-trace.sh --at FILE LINE     # the decisions behind a line (blame)
#   tools/decision-trace.sh --form FILE FORM   # the decisions behind a form (edit notes)
#   tools/decision-trace.sh --view             # docs/decisions/carried-out.md (private, untracked)
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd -P)
SBCL=${SBCL:-sbcl}
case "${1:-}" in
  --at)   [ $# -eq 3 ] || { echo "usage: $0 --at FILE LINE" >&2; exit 2; }
          form="(let ((ds (decision-trace:decisions-at \"$2\" $3))) (format t \"~{~s~%~}\" ds))" ;;
  --form) [ $# -eq 3 ] || { echo "usage: $0 --form FILE FORM" >&2; exit 2; }
          form="(format t \"~{~s~%~}\" (decision-trace:decisions-for-form \"$2\" \"$3\"))" ;;
  --view) form="(format t \"~a~%\" (decision-trace:write-view))" ;;
  ''|-*)  echo "usage: $0 N | --at FILE LINE | --form FILE FORM | --view" >&2; exit 2 ;;
  *)      form="(decision-trace:report $1)" ;;
esac
CL_SOURCE_REGISTRY="$ROOT//:" "$SBCL" --dynamic-space-size 3072 --noinform --non-interactive \
  --load "$ROOT/tools/decision-trace.lisp" --eval "$form"

#!/bin/bash
# tools/run-tests.sh — Run the full cl-xml-vocabularies test gate.
#
# Usage:
#   ./tools/run-tests.sh              # run, skip QT3 (fast)
#   ./tools/run-tests.sh --qt3        # include QT3 conformance (slow)
#   ./tools/run-tests.sh --graph      # include graph differential (needs Neo4j)
#
# Exit code 0 = GREEN (zero failures), 1 = RED (one or more failures).

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
PROJECT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
# Pin the source registry to THIS checkout. The line above sets a
# working directory; ASDF is what decides which tree is READ and
# WRITTEN, via asdf:system-source-directory, and from a git worktree it
# finds the system in the PRIMARY checkout. See tools/spec-convert.sh
# for the measurement: unpinned, its --check reported a PASS against
# the wrong tree. Trailing empty entry = "then the usual
# configuration", so quicklisp is still found.
CL_SOURCE_REGISTRY="$PROJECT_DIR//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY

# Find sbcl — homebrew on macOS, system package elsewhere.
SBCL="${SBCL:-$(command -v sbcl 2>/dev/null)}"
if [ -z "$SBCL" ]; then
    echo "ERROR: sbcl not found. Set SBCL env var or ensure it is on PATH." >&2
    exit 2
fi

# Find quicklisp — expects it in the user's home directory.
QUICKLISP_SETUP="${HOME}/quicklisp/setup.lisp"
if [ ! -f "$QUICKLISP_SETUP" ]; then
    echo "ERROR: quicklisp setup not found at $QUICKLISP_SETUP" >&2
    exit 2
fi

# Build the --eval for run-all arguments.
RUN_ALL_ARGS=""
if [[ "$*" == *"--qt3"* ]]; then
    RUN_ALL_ARGS=":include-qt3 t"
fi
if [[ "$*" == *"--graph"* ]]; then
    RUN_ALL_ARGS="${RUN_ALL_ARGS} :include-graph-differential t"
fi
if [ -n "$RUN_ALL_ARGS" ]; then
    RUN_ALL="(cl-xml-vocabularies/verify:run-all $RUN_ALL_ARGS)"
else
    RUN_ALL="(cl-xml-vocabularies/verify:run-all)"
fi

cd "$PROJECT_DIR"

echo "========================================"
echo "  run-tests.sh — cl-xml-vocabularies"
echo "  sbcl:  $($SBCL --version 2>&1 | head -1)"
echo "  project: $PROJECT_DIR"
echo "========================================"
echo ""

"$SBCL" --non-interactive \
    --load "$QUICKLISP_SETUP" \
    --eval "(load \"tools/verify-everything.lisp\")" \
    --eval "$RUN_ALL" \
    --quit

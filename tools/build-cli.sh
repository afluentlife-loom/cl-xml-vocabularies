#!/bin/bash
# tools/build-cli.sh — dump tools/xslt-cli.lisp into a standalone binary.
#
# Produces bin/cl-xslt: a self-contained executable with the whole engine
# in it, no SBCL, no quicklisp, no source tree needed at run time. That
# is the point — it is what an oXygen custom engine, a CI step, or any
# non-Lisp harness can actually call.
#
#   :save-runtime-options t  is LOAD-BEARING, not tidiness. Without it
#   the SBCL runtime parses argv first and swallows --help and --version
#   before xslt-cli:main ever sees them, so the binary would answer with
#   SBCL's help text instead of its own. It also freezes the heap size
#   at the value below, which is why that value is set deliberately.
#
#   --dynamic-space-size 2048 covers the largest document in specs/
#   (xslt-rec30.xml, 4.9 MB, transforms in ~0.8 s). The gate's 3072 is
#   for running every suite in one image, which this never does.
#
# Usage:  tools/build-cli.sh [output-path]
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
# Pin the source registry to THIS checkout. The line above sets a
# working directory; ASDF is what decides which tree is READ and
# WRITTEN, via asdf:system-source-directory, and from a git worktree it
# finds the system in the PRIMARY checkout. See tools/spec-convert.sh
# for the measurement: unpinned, its --check reported a PASS against
# the wrong tree. Trailing empty entry = "then the usual
# configuration", so quicklisp is still found.
CL_SOURCE_REGISTRY="$ROOT//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
OUT="${1:-$ROOT/bin/cl-xslt}"
mkdir -p "$(dirname "$OUT")"

echo "building $OUT"
sbcl --dynamic-space-size 2048 --non-interactive --no-userinit \
     --load "$HOME/quicklisp/setup.lisp" \
     --eval "(asdf:load-system :cl-xml-vocabularies/impl)" \
     --load "$ROOT/tools/xslt-cli.lisp" \
     --eval "(sb-ext:save-lisp-and-die \"$OUT\"
                :executable t
                :toplevel #'xslt-cli:toplevel
                :save-runtime-options t)" \
  2>&1 | grep -vE '^; |^WARNING|redefining|^$' || true

if [ ! -x "$OUT" ]; then echo "build FAILED: $OUT not produced" >&2; exit 1; fi
printf 'built %s (%s)\n' "$OUT" "$(du -h "$OUT" | cut -f1)"
"$OUT" --version

#!/bin/sh
# tools/corpus.sh — the external test corpora as a service; see
# tools/corpus-cache.lisp for the design.
#
#   tools/corpus.sh fill            # fill every manifest corpus missing from the cache
#   tools/corpus.sh verify [NAME]   # recompute digests against data/corpora.sexp
#   tools/corpus.sh link DIR        # point DIR/test/<corpus> at the cache
#   tools/corpus.sh path NAME       # print a corpus's cache directory
#
# corpus-cache.lisp references no ASDF; the pin is here so that stays a
# property script-pins can see rather than an exemption it must trust.
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd -P)
args=""; for a in "$@"; do args="$args \"$a\""; done
CL_SOURCE_REGISTRY="$ROOT//:" sbcl --noinform --non-interactive --no-userinit \
  --load "$ROOT/tools/corpus-cache.lisp" \
  --eval "(sb-ext:exit :code (or (corpus-cache:main $args) 0))"

#!/bin/sh
# Regenerate docs/as-attribute-domain.xml from the tracked XSLT 3.0 REC.
# Refuses if the result differs from what is committed, so the artefact
# and the spec cannot drift apart silently.
set -e
root=$(cd "$(dirname "$0")/.." && pwd)
# Pin the source registry to THIS checkout. The line above sets a
# working directory; ASDF is what decides which tree is READ and
# WRITTEN, via asdf:system-source-directory, and from a git worktree it
# finds the system in the PRIMARY checkout. See tools/spec-convert.sh
# for the measurement: unpinned, its --check reported a PASS against
# the wrong tree. Trailing empty entry = "then the usual
# configuration", so quicklisp is still found.
CL_SOURCE_REGISTRY="$root//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
out="$root/docs/as-attribute-domain.xml"
tmp=$(mktemp)
sbcl --dynamic-space-size 3072 --non-interactive \
     --eval '(require :asdf)' \
     --eval "(asdf:load-system \"cl-xml-vocabularies/impl\")" \
     --eval "(load \"$root/tools/xslt-cli.lisp\")" \
     --eval "(xslt-cli:main (list \"-xsl:$root/tools/as-attribute-domain.xsl\" \"-s:$root/specs/xslt-rec30.xml\" \"-o:$tmp\"))" \
     > /dev/null 2>&1
if [ -n "$1" ] && [ "$1" = "--check" ]; then
  if cmp -s "$tmp" "$out"; then echo "as-attribute-domain: byte-identical"; rm -f "$tmp"; exit 0
  else echo "as-attribute-domain: DIFFERS from $out"; diff "$out" "$tmp" | head -20; rm -f "$tmp"; exit 1; fi
fi
mv "$tmp" "$out"; echo "wrote $out"

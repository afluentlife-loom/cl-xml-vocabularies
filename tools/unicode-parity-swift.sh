#!/bin/sh
# tools/unicode-parity-swift.sh — the Swift side of the Unicode parity (U4,
# 2026-10-22): build the Swift port's UnicodeDatabase and UnicodeNormalizer
# standalone from the read-only mirror, and have them answer the CL side's
# comparison file — every field, the four normal forms included — into the
# tracked fixture test/data/unicode-parity/swift-<version>.tsv.
#
#   tools/unicode-parity-swift.sh            both versions the port ships
#
#   CL_DIR=DIR tools/unicode-parity-swift.sh  answer DIR/cl-<version>.tsv instead
#
# Needs swiftc (5.7 on the x86-64 Intel Mac MBP) and the mirror at
# ~/git/swift-xml-vocabularies.git. The CL file the Swift side answers is
# written by tools/unicode-parity.lisp (WRITE-CL-FILE): passed in as CL_DIR,
# or, without CL_DIR, written here first by sbcl into the scratch directory
# (2026-10-23: the script used to require CL_DIR and left the sbcl step to
# the reader). The four Swift files are the port's own,
# with `import XDM', `@testable import XPath' and the function-library glue
# (which need the rest of the package) left out; nothing else is changed.
set -e
cd "$(dirname "$0")/.."
MIRROR="${SWIFT_MIRROR:-$HOME/git/swift-xml-vocabularies.git}"
REV=$(git -C "$MIRROR" rev-parse HEAD)
WORK=$(mktemp -d)
for f in Sources/XPath/UnicodeDatabase.swift Sources/XPath/UnicodeNormalization.swift \
         Sources/XPath/UnicodeTables_15_1_0.generated.swift Tests/XPathTests/UnicodeTables_9_0_0.generated.swift; do
  git -C "$MIRROR" show "HEAD:$f" | grep -v '^import XDM$' | grep -v '^@testable import XPath$' > "$WORK/$(basename "$f")"
done
# fn:normalize-unicode's FunctionLibrary entry needs the XPath package: drop it
awk '/^extension FunctionLibrary/{exit} {print}' "$WORK/UnicodeNormalization.swift" > "$WORK/n.swift"
mv "$WORK/n.swift" "$WORK/UnicodeNormalization.swift"
cp tools/unicode-parity-emit.swift "$WORK/main.swift"
if [ -z "${CL_DIR:-}" ]; then
  # Pin the source registry to THIS checkout: the cd above sets a working
  # directory, but ASDF decides which tree is READ, and from a git worktree
  # it finds the system in the PRIMARY checkout (tools/fn-signatures.sh).
  # Trailing empty entry = "then the usual configuration".
  CL_SOURCE_REGISTRY="$(pwd -P)//:${CL_SOURCE_REGISTRY:-}"
  export CL_SOURCE_REGISTRY
  CL_DIR="$WORK"
  sbcl --dynamic-space-size 3072 --non-interactive \
       --eval '(require :asdf)' \
       --eval '(load "tools/unicode-parity.lisp")' \
       --eval "(dolist (v '(\"15.1.0\" \"9.0.0\")) (unicode-parity:write-cl-file v (format nil \"$WORK/cl-~a.tsv\" v)))"
fi
swiftc -O -o "$WORK/emit" "$WORK"/*.swift
for v in 15.1.0 9.0.0; do
  out="test/data/unicode-parity/swift-$v.tsv"
  { echo "# Swift engine, Unicode $v — every field from UnicodeDatabase and UnicodeNormalizer"
    echo "# at swift-xml-vocabularies $REV, built standalone by tools/unicode-parity-swift.sh"
    "$WORK/emit" "$v" "$CL_DIR/cl-$v.tsv"; } > "$out"
  echo "wrote $out"
done
rm -rf "$WORK"

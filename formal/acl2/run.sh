#!/bin/sh
# formal/acl2/run.sh — the one command: certify the books (certify.sh),
# then the differential test of the engine's XN:RATIONAL-TO-FLOAT against
# the ACL2 model. From the repository root:
#
#   ACL2_DIR=/path/to/acl2 formal/acl2/run.sh [OUT-DIR]
#
# CORPUS_SEED (default 1105) and CORPUS_RANDOM (default 100000) set the
# random part of the corpus. SKIP_CERTIFY=1 reuses existing certificates.
# Exits 1 on a certification failure, 2 on any disagreement.
set -eu
: "${ACL2_DIR:?set ACL2_DIR to the ACL2 directory (saved_acl2 and books/)}"
HERE=$(cd "$(dirname "$0")" && pwd)
ROOT=$(cd "$HERE/../.." && pwd)
OUT=${1:-${TMPDIR:-/tmp}/acl2-rounding-differential}
mkdir -p "$OUT"; OUT=$(cd "$OUT" && pwd)

if [ "${SKIP_CERTIFY:-}" != 1 ]; then "$HERE/certify.sh"; fi

echo "== 3. corpus"
CORPUS_OUT="$OUT/corpus.lsp" sbcl --script "$HERE/differential/gen-corpus.lisp"

echo "== 4. the model's vectors (ACL2, the certified books)"
cat > "$OUT/vectors.lsp" <<LSP
(ld "$HERE/differential/model-vectors.lsp")
(in-package "RTL")
(set-inhibit-output-lst '(prove event summary proof-tree))
(ld "$OUT/corpus.lsp")
(write-vectors *corpus* "$OUT/model.out" state)
LSP
(cd "$HERE/differential" && printf '(ld "%s")\n(good-bye)\n' "$OUT/vectors.lsp" | "$ACL2_DIR/saved_acl2") > "$OUT/acl2.log" 2>&1
if grep -q "ACL2 Error" "$OUT/acl2.log"; then grep -m3 -A3 "ACL2 Error" "$OUT/acl2.log"; echo "FAIL: vectors"; exit 1; fi
echo "   $(wc -l < "$OUT/model.out" | tr -d ' ') lines"

echo "== 5. the engine against them (SBCL)"
set +e
(cd "$ROOT" && CORPUS="$OUT/corpus.lsp" MODEL_OUT="$OUT/model.out" DIFF_OUT="$OUT" \
   CL_SOURCE_REGISTRY="$ROOT//:" sbcl --noinform --non-interactive \
   --load formal/acl2/differential/engine-driver.lisp) > "$OUT/engine.out" 2> "$OUT/engine.err"
code=$?
set -e
sed -n '/^corpus:/,$p' "$OUT/engine.out"
echo "   disagreements, verbatim: $OUT/disagreements.txt"
exit $code

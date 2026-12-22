#!/bin/sh
# formal/acl2/heddle-utf8/differential/run-job.sh SIDE FAMILY K0 K1 OUT-DIR
# One job of run.sh: chunks K0 <= K < K1 of FAMILY, by the model (SIDE
# "model", ACL2 and the certified books) or by heddle (SIDE "heddle", SBCL),
# to OUT-DIR/SIDE.FAMILY.K0.out. The corpus families read OUT-DIR/corpus.lsp.
set -eu
side=$1 family=$2 k0=$3 k1=$4 out=$5
HERE=$(cd "$(dirname "$0")" && pwd)
f="$out/$side.$family.$k0.out"
case $family in edge|rand) corpus="$out/corpus.lsp" ;; *) corpus= ;; esac
if [ "$side" = model ]; then
  up=$(echo "$family" | tr a-z A-Z)
  {
    echo "(ld \"$HERE/model-run.lsp\")"
    if [ -n "$corpus" ]; then
      echo "(ld \"$corpus\")"
      echo "(run-chunks :$family $k0 $k1 *$up-CORPUS* \"$f\" state)"
    else
      echo "(run-chunks :$family $k0 $k1 nil \"$f\" state)"
    fi
  } > "$f.lsp"
  printf '(ld "%s")\n(good-bye)\n' "$f.lsp" | "$ACL2_DIR/saved_acl2" > "$f.log" 2>&1
  if grep -q "ACL2 Error" "$f.log"; then grep -m1 -A5 "ACL2 Error" "$f.log" >&2; exit 1; fi
else
  sbcl --script "$HERE/heddle-driver.lisp" chunks "$family" "$k0" "$k1" "$f" $corpus
fi
test "$(wc -l < "$f")" -eq $((k1 - k0)) || { echo "FAIL: $f short" >&2; exit 1; }

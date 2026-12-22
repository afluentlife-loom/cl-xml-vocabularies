#!/bin/sh
# formal/acl2/heddle-utf8/run.sh — the one command: certify the books
# (certify.sh), then the differential test of heddle's UTF-8 functions
# against the certified ACL2 model. From anywhere:
#
#   ACL2_DIR=/path/to/acl2 formal/acl2/heddle-utf8/run.sh [OUT-DIR]
#
# HEDDLE_DIR (default ~/quicklisp/local-projects/heddle) is the heddle
# source loaded; it is read, never changed. CORPUS_SEED (default 7919) and
# CORPUS_RANDOM (default 100000) set the random corpus. JOBS (default 4)
# is how many ACL2 or SBCL processes run at once. SKIP_CERTIFY=1 reuses
# existing certificates; FAMILIES limits the run (default all:
# "x1 x2 x3 x4 w4 b4 r4 edge rand").
# Exits 1 on a certification or harness failure, 2 on any disagreement.
set -eu
: "${ACL2_DIR:?set ACL2_DIR to the ACL2 directory (saved_acl2 and books/)}"
export ACL2_DIR
HERE=$(cd "$(dirname "$0")" && pwd)
D="$HERE/differential"
OUT=${1:-${TMPDIR:-/tmp}/acl2-heddle-utf8-differential}
mkdir -p "$OUT"; OUT=$(cd "$OUT" && pwd)
JOBS=${JOBS:-4}
FAMILIES=${FAMILIES:-"x1 x2 x3 x4 w4 b4 r4 edge rand"}

if [ "${SKIP_CERTIFY:-}" != 1 ]; then "$HERE/certify.sh"; fi
start=$(date +%s)

echo "== 3. corpus"
rm -f "$OUT"/model.* "$OUT"/heddle.* "$OUT"/plant.*
CORPUS_OUT="$OUT/corpus.lsp" sbcl --script "$D/gen-corpus.lisp"

# the jobs: SIDE FAMILY K0 K1, a family's chunks cut into parts
chunks() {
  case $1 in
    x1) echo 1 ;; x2|x3|r4) echo 256 ;; x4) echo 65536 ;; w4) echo 320 ;; b4) echo 26 ;;
    edge) awk '$1=="EDGE"{print $2}' "$OUT/corpus.lsp.chunks" ;;
    rand) awk '$1=="RAND"{print $2}' "$OUT/corpus.lsp.chunks" ;;
  esac
}
parts() { case $1 in x4) echo 64 ;; x3|r4) echo 8 ;; *) echo 1 ;; esac; }
: > "$OUT/jobs"
for side in model heddle; do
  for f in $FAMILIES; do
    n=$(chunks $f); p=$(parts $f); step=$(( (n + p - 1) / p )); k=0
    while [ $k -lt $n ]; do
      e=$(( k + step )); [ $e -gt $n ] && e=$n
      echo "$side $f $k $e" >> "$OUT/jobs"; k=$e
    done
  done
done

echo "== 4. $(wc -l < "$OUT/jobs" | tr -d ' ') jobs, $JOBS at a time: the model (ACL2) and heddle (SBCL)"
if ! xargs -P "$JOBS" -L 1 sh -c '"$0" "$@" "'"$OUT"'"' "$D/run-job.sh" < "$OUT/jobs" 2> "$OUT/jobs.err"; then
  cat "$OUT/jobs.err"; echo "FAIL: a job failed"; exit 1
fi
for side in model heddle; do
  : > "$OUT/$side.all"
  while read s f k e; do
    [ "$s" = $side ] && cat "$OUT/$side.$f.$k.out" >> "$OUT/$side.all"
  done < "$OUT/jobs"
done

echo "== 5. compare"
total=$(wc -l < "$OUT/model.all" | tr -d ' ')
test "$total" -eq "$(wc -l < "$OUT/heddle.all" | tr -d ' ')" || { echo "FAIL: chunk counts differ"; exit 1; }
paste -d'|' "$OUT/model.all" "$OUT/heddle.all" | awk -F'|' '$1!=$2' > "$OUT/fingerprints.diff"
for f in $FAMILIES; do
  awk -v F=$(echo $f | tr a-z A-Z) '$1==F{c++; v+=$3} END{printf "   %-4s %6d chunks %14d values\n", F, c, v}' "$OUT/model.all"
done
awk '{v+=$3} END{printf "   all  %6d chunks %14d values\n", NR, v}' "$OUT/model.all"

echo "== 6. the comparison must see a planted fault (heddle-driver.lisp, DIFF_PLANT)"
DIFF_PLANT=1 sbcl --script "$D/heddle-driver.lisp" chunks x2 0 256 "$OUT/plant.x2.out"
"$D/run-job.sh" model x2 0 256 "$OUT" >/dev/null 2>&1 || { echo "FAIL: model x2"; exit 1; }
seen=$(paste -d'|' "$OUT/model.x2.0.out" "$OUT/plant.x2.out" | awk -F'|' '$1!=$2' | wc -l | tr -d ' ')
[ "$seen" -gt 0 ] || { echo "FAIL: the planted fault was not seen"; exit 1; }
echo "   seen in $seen of 256 chunks"

bad=$(wc -l < "$OUT/fingerprints.diff" | tr -d ' ')
echo "   differential: $(( $(date +%s) - start )) s"
if [ "$bad" -eq 0 ]; then
  echo "agree: heddle and the model, every value of $total chunks"
  exit 0
fi
echo "== 7. $bad chunks disagree: every buffer of them, both sides"
awk -F'|' '{split($1, a, " "); print a[1], a[2]}' "$OUT/fingerprints.diff" > "$OUT/disagree.chunks"
awk '{printf "(:%s . %s)\n", $1, $2}' "$OUT/disagree.chunks" > "$OUT/disagree.fks"
cat > "$OUT/details.lsp" <<LSP
(ld "$D/model-run.lsp")
(ld "$OUT/corpus.lsp")
(run-details '($(cat "$OUT/disagree.fks"))
             (list (cons :edge *edge-corpus*) (cons :rand *rand-corpus*))
             "$OUT/model.details" state)
LSP
printf '(ld "%s")\n(good-bye)\n' "$OUT/details.lsp" | "$ACL2_DIR/saved_acl2" > "$OUT/details.log" 2>&1
sbcl --script "$D/heddle-driver.lisp" details "$OUT/disagree.chunks" "$OUT/heddle.details" "$OUT/corpus.lsp"
diff "$OUT/model.details" "$OUT/heddle.details" | sed 's/^</model:/; s/^>/heddle:/' > "$OUT/disagreements.txt" || true
echo "   $(grep -c '^model:' "$OUT/disagreements.txt") buffers disagree; verbatim: $OUT/disagreements.txt"
exit 2

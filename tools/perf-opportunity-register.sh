#!/bin/sh
# tools/perf-opportunity-register.sh — the performance opportunity register
# (internal record of 2026-11-29, decision of 2026-11-29): one row an opportunity the benchmarking
# records measured, its cases, engines, share of the gap on internal record of 2026-11-29's
# shared case set, technique, owner and recommended order.
#
#   tools/perf-opportunity-register.sh generate [DIR]   # the register, to stdout
#   tools/perf-opportunity-register.sh check    [DIR]   # regenerate; compare with the committed register.txt
#
# THE DATA. The rows are internal record of 2026-11-29
# (hand-written from the records; its header says the fields). The
# measurements are the records' tables, named with their sha256 in
# internal record of 2026-11-29 and read through
# tools/table-store.sh: re-derived from git when the table's diff is in
# this checkout, else from the table store; a table that does not hash to
# its declaration is refused. internal record of 2026-11-29's s2-fixes.txt and s1-classes.txt
# are committed text, read as they are.
#
# PERF_REGISTER_SOURCES and PERF_REGISTER_ROWS name other copies of those
# two files (the known-bad cells plant faults in copies, never here);
# PERF_REGISTER_AWK another program and PERF_REGISTER_DERIVE_SHA= (empty) a
# derive without its hash — internal record of 2026-11-29's falsification arms, nothing else.
#
# AFTER A PLAN LANDS. DIR is a re-run's directory (internal record of 2026-11-29's
# instruments/rerun-cl.sh NEW, or all.sh's): its cases-merged.tsv replaces
# internal record of 2026-11-29 S1's merged table and its cl.tsv CL's stages, so the shares are
# read against the new column; mark the landed rows' STATUS in
# opportunities.txt, then commit the new register beside the plan's record.
#
# THE RULES are internal record of 2026-11-29's record's (its preamble): the shared set is the
# cases CL, SaxonC-HE, Saxon-HE/J and route A all pass; a row's ceiling
# share is the sum of ln(ratio) over its cases in the set over the set's
# sum; its measured share is internal record of 2026-11-29's, in CL / route A instructions.
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd -P)
D=$ROOT/docs/investigations/plan-0652
TS=$ROOT/tools/table-store.sh
SOURCES=${PERF_REGISTER_SOURCES:-$D/sources.txt}   # a planted copy, for the pins' known-bad cells
ROWS=${PERF_REGISTER_ROWS:-$D/opportunities.txt}
AWK=${PERF_REGISTER_AWK:-$ROOT/tools/perf-opportunity-register.awk}   # a falsification arm's copy
DERIVE_SHA=${PERF_REGISTER_DERIVE_SHA-yes}   # empty: the hash check's falsification arm
die() { echo "perf-opportunity-register: $*" >&2; exit 2; }
sha() { if command -v shasum > /dev/null 2>&1; then shasum -a 256 "$1"; else sha256sum "$1"; fi | cut -c1-64; }

cmd=${1:-}; [ -n "$cmd" ] || { sed -n '7,8p' "$0" | sed 's/^# \{0,1\}//'; exit 2; }; shift
DIR=${1:-}
[ -z "$DIR" ] || [ -f "$DIR/cases-merged.tsv" ] || die "no $DIR/cases-merged.tsv"
tmp=$(mktemp -d "${TMPDIR:-/tmp}/perf-register.XXXXXX")
trap 'rm -rf "$tmp"' EXIT INT TERM

# every declared table into $tmp/NAME.tsv, its source into $tmp/sources.txt
: > "$tmp/sources.txt"
grep -v '^#' "$SOURCES" | while IFS='	' read -r rec name base diff want; do
  [ -n "$rec" ] || continue
  if [ -f "$ROOT/$diff" ]; then
    sh "$TS" derive "$base" "$diff" ${DERIVE_SHA:+"$want"} > "$tmp/$name.tsv" || die "$rec $name: not re-derived from git"
    how="git ($diff)"
  else
    f=$(sh "$TS" get "$rec" "$name" "$want") || die "$rec $name: not in the table store at $want, and its diff $diff is not in this checkout"
    cp "$f" "$tmp/$name.tsv"; how="the table store"
  fi
  printf '%s\t%s\t%s\t%s\n' "$rec" "$name" "$want" "$how" >> "$tmp/sources.txt"
done
[ -s "$tmp/s1-table.tsv" ] && [ -s "$tmp/s1-cases-merged.tsv" ] || die "a declared table is missing"
if [ -n "$DIR" ]; then
  cp "$DIR/cases-merged.tsv" "$tmp/s1-cases-merged.tsv"
  printf 're-run\tcases-merged\t%s\t%s\n' "$(sha "$DIR/cases-merged.tsv")" "$DIR/cases-merged.tsv (replaces plan-0644 s1-cases-merged)" >> "$tmp/sources.txt"
  if [ -f "$DIR/cl.tsv" ]; then
    cp "$DIR/cl.tsv" "$tmp/s1-cl.tsv"
    printf 're-run\tcl\t%s\t%s\n' "$(sha "$DIR/cl.tsv")" "$DIR/cl.tsv (replaces plan-0644 s1-cl)" >> "$tmp/sources.txt"
  fi
fi

register() {
  LC_ALL=C awk -f "$AWK" \
    part=src FS='\t' "$tmp/sources.txt" \
    part=merged FS='\t' "$tmp/s1-cases-merged.tsv" \
    part=cl FS='\t' "$tmp/s1-cl.tsv" \
    part=sj FS='\t' "$tmp/s1-saxonj.tsv" \
    part=t621 FS='\t' "$tmp/s1-table.tsv" \
    part=fixes FS='\t' "$ROOT/docs/investigations/plan-0621/s2-fixes.txt" \
    part=classes FS='\t' "$ROOT/docs/investigations/plan-0621/s1-classes.txt" \
    part=opp FS=' [|] ' "$ROWS"
}

case "$cmd" in
  generate) register;;
  check)
    register > "$tmp/register.txt"
    if cmp -s "$tmp/register.txt" "$D/register.txt"; then
      echo "perf-opportunity-register: register.txt regenerates byte for byte ($(sha "$D/register.txt"))"
    else
      diff -u "$D/register.txt" "$tmp/register.txt" | sed -n '1,40p'
      die "register.txt does not regenerate from the committed data"
    fi;;
  *) die "unknown command $cmd";;
esac

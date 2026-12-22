#!/bin/sh
# tools/land-regate.sh — a TARGETED re-gate: on commit X, only the blocking
# suites a documentation fix's paths are read by (internal record of 2026-12-15).
#
#   tools/land-regate.sh BRANCH X LABELS   # LABELS comma-separated suite labels
#
# The last line is the verdict: `LAND-REGATE GREEN <sha> <labels>' or
# `LAND-REGATE RED <why>'. Exit 0 GREEN, 1 RED, 2 usage. tools/land.sh calls
# it when the gate row it accepts is an earlier commit G's and every path G..X
# changes is in a class of data/gate-readers.sexp (the map from a path class
# to the blocking suites that read it).
#
# THE RUN is the gate's own: tools/play-worktree.sh gate in a play worktree
# `regate-<X>' (pinned, leak-checked, its own ledger row under that name), the
# gate's flags (:include-qt3 t, its 3,072 MB image), with the shard spec
# "targeted.LABELS" (tools/gate-shards.lisp SHARD-LABELS): every system loads
# as in the gate, only LABELS run. GREEN means the run's STATUS is GREEN and
# every label in LABELS reported and passed something (a label no run
# reported, or one that judged nothing alone, is RED, named).
# The logs are kept in $STATE_ROOT/land-regate/regate-<X>/.
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd -P)
CL_SOURCE_REGISTRY="$ROOT//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
[ $# -eq 3 ] || { sed -n '4,6p' "$0" | sed 's/^# \{0,1\}//'; exit 2; }
BRANCH=${1#play/} LABELS=$3
X=$(git -C "$ROOT" rev-parse --verify "$2^{commit}")
XS=$(git -C "$ROOT" rev-parse --short=8 "$X")
case "$LABELS" in (""|*[!a-z0-9,-]*) echo "LAND-REGATE RED labels '$LABELS' are not a comma-separated list of suite labels"; exit 1;; esac
PLAY=${PLAY_WORKTREE:-$ROOT/tools/play-worktree.sh}
STATE_ROOT=${PLAY_ROOT:-$HOME/play/cl-xml-vocabularies}/.state
name="regate-$XS"

red() { echo "LAND-REGATE RED $*"; exit 1; }
status_of() { sed -n 's/^  STATUS: \([A-Z]*\).*/\1/p' "$1" | tail -1; }

if [ -e "${PLAY_ROOT:-$HOME/play/cl-xml-vocabularies}/$name" ]; then
  { "$PLAY" mark "$name" harvested --reason "land-regate: a previous attempt's worktree" &&
    "$PLAY" rm "$name" --drop-branch; } > /dev/null 2>&1 || true
fi
PLAY_PLAN="land-regate $XS ($LABELS)" "$PLAY" new "$name" "$X" --no-worker > /dev/null
S=$STATE_ROOT/$name
KEEP=$STATE_ROOT/land-regate/$name; mkdir -p "$KEEP"
cleanup() { cp "$S/gate.log" "$KEEP/gate.log" 2>/dev/null || true
            cp "$S/gate-results.xml" "$KEEP/gate-results.xml" 2>/dev/null || true
            { "$PLAY" mark "$name" harvested --note "land-regate: logs kept in $KEEP" &&
              "$PLAY" rm "$name"; } > /dev/null 2>&1 || true; echo "logs: $KEEP" >&2; }
trap cleanup EXIT

t0=$(date +%s)
"$PLAY" gate "$name" :include-qt3 t :shard "\"targeted.$LABELS\"" \
  || { rc=$?; red "the targeted run exited $rc (3: it leaked into the primary cache)"; }
t1=$(date +%s)
log=$S/gate.log
st=$(status_of "$log")
[ "$st" = GREEN ] || red "STATUS ${st:-missing} on $XS for $LABELS ($((t1 - t0)) s; $KEEP/gate.log)"
# every asked label reported, and judged something: a suite that needs another
# suite's state in its image (declined-features judges the corpus runs' skips)
# passes nothing alone, and a green with nothing judged is no evidence — RED,
# so the fix takes the full gate
for l in $(echo "$LABELS" | tr ',' ' '); do
  line=$(grep -a -E "^ +$l +pass [0-9]+, fail" "$log" | tail -1)
  [ -n "$line" ] || red "$l reported no result on $XS ($KEEP/gate.log)"
  case "$line" in (*" pass 0, fail 0"*) red "$l judged nothing alone on $XS (it needs other suites' state in its image): a full gate";; esac
done
echo "targeted re-gate: $LABELS GREEN on $XS in $((t1 - t0)) s"
echo "LAND-REGATE GREEN $X $LABELS"

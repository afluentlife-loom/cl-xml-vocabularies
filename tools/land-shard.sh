#!/bin/sh
# tools/land-shard.sh — the LAND-TIME shard: the process-artefact suites, run
# ONCE, at landing, instead of in every blocking gate (internal record of 2026-11-18, decision of 2026-11-18).
#
#   tools/land-shard.sh BRANCH X     # shard land.process on commit X of play/BRANCH
#
# The last line is the verdict: `LAND-SHARD GREEN <sha>' — <sha> is X, or X'
# when a fix was committed on top of X — or `LAND-SHARD RED <why>'. Exit 0
# GREEN, 1 RED, 2 usage. tools/land.sh calls it before it takes the lease.
#
# WHICH SUITES: data/gate-shards.sexp's :LAND-TIME blocks (block "process"),
# which RUN-ALL without :SHARD skips unrun and leaves out of TOTAL. Why each
# one is process, not engine: internal record of 2026-11-18.
#
# WHAT IT FIXES — formatting only, and only when every red suite is one of:
#   layered-view                   tools/layered-view.sh regen --no-memory (CLAUDE.md and
#                                  internal record docs/view/ are generated from internal record docs/rules.md
#                                  and the tools; a stale copy is bytes, not a rule)
#   crap-cc-ratchet,               (land-fix:tighten), tools/land-fix.lisp: the
#   crap-cc-fixpoint               CC ledger re-emitted ONLY when every change is
#                                  a tightening; growth or a function new to the
#                                  band is a judgement and is REFUSED, named
# Before the shard: the LEDGER BASE (decision of 2026-12-08) — a CC-ledger row X books
# from a before-value other than main's is REFUSED, named (land-fix's
# LEDGER-BASE-CHECK; LAND_SHARD_MAIN, default main, is what X lands on).
# Every other red is a judgement (a record, a message, a citation, a note):
# RED, nothing written. A fix is ONE commit on top of X touching only
# $FIX_PATHS, then the shard runs again, cold, and must be GREEN; tools/land.sh
# lands X' only when it is exactly that.
#
# WHERE: a play worktree `land-<X>' here (tools/play-worktree.sh gate, so the
# run is pinned, leak-checked and has its ledger row). With LAND_SHARD_HOST set
# (and LAND_SHARD_PORT), on that remote through tools/remote-gate.sh run/wait
# instead — VERIFY ONLY: a red remote shard is RED here; rerun without it to fix.
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd -P)
# pinned as every tool that starts sbcl must be (script-pins); the images
# below are play-worktree.sh's, which pin themselves to the worktree
CL_SOURCE_REGISTRY="$ROOT//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
[ $# -eq 2 ] || { sed -n '4,9p' "$0" | sed 's/^# \{0,1\}//'; exit 2; }
BRANCH=${1#play/} X=$(git -C "$ROOT" rev-parse --verify "$2^{commit}")
XS=$(git -C "$ROOT" rev-parse --short=8 "$X")
FIXABLE="layered-view crap-cc-ratchet crap-cc-fixpoint"
FIX_PATHS="CLAUDE.md docs/view/ tools/crap-cc-ledger.lisp"
PLAY=${PLAY_WORKTREE:-$ROOT/tools/play-worktree.sh}
STATE_ROOT=${PLAY_ROOT:-$HOME/play/cl-xml-vocabularies}/.state
name="land-$XS"

# A WORKER'S LIFECYCLE (internal record of 2026-12-17 S6): the verdict is BRANCH's shard.green or
# shard.red (tools/worker-events.sh, best effort); the shard's own worktree
# land-<X> is not a worker, so what this script runs is told WORKER_EVENTS=off.
if [ -f "$ROOT/tools/worker-events.sh" ]; then . "$ROOT/tools/worker-events.sh"; else worker_event() { :; }; fi
WE_SELF=${WORKER_EVENTS:-on}; WORKER_EVENTS=off; export WORKER_EVENTS
shard_event() { WORKER_EVENTS=$WE_SELF; worker_event "$BRANCH" "$@"; WORKER_EVENTS=off; }
red() { shard_event shard.red "sha=$XS" "reason=$*"; echo "LAND-SHARD RED $*"; exit 1; }
# the labels of a results stream's suites with fail > 0
failing() {
  tr '<' '\n' < "$1" | awk '
    /^suite name="/ { n = $0; sub(/^suite name="/, "", n); sub(/".*/, "", n) }
    /^result / { f = $0; if (sub(/.* fail="/, "", f)) { sub(/".*/, "", f); if (f + 0 > 0) print n } }'
}
# GREEN, RED or empty from a gate log's STATUS line
status_of() { sed -n 's/^  STATUS: \([A-Z]*\).*/\1/p' "$1" | tail -1; }
# THE PROMISE CHECK (decision of 2026-12-13): the promise-check suite reads every
# promise again at this landing and REPORTS — it never refuses (only a
# decision withdraws a promise, 2451). Its lines are passed on here, each
# `promise-check: ...', before the verdict (which stays the last line):
# every PROMISE (kept, or at risk naming its cause: code or boundary), a
# door whose outside callers CHANGED or that is GONE, a STATUS a decision
# changed, a door in TWO-MAPS or in NO-MAP, and the src/ files it could not
# read. Its RECORD line — the landing's callers by door NAME, whatever map
# the door is in (internal record of 2026-12-13 R1) — is kept outside the tree, one file per
# landed commit, in $STATE_ROOT/perception-landings/.
promise_lines() {
  grep -a -E '^  (PROMISE|STATUS|TWO-MAPS|NO-MAP|UNREAD) |^  DOOR .* (changed:|gone from)' "$1" 2>/dev/null \
    | sed 's/^  /promise-check: /' || true
  rec=$(grep -a '^PROMISE-CHECK RECORD ' "$1" 2>/dev/null | tail -1)
  if [ -n "$rec" ]; then
    mkdir -p "$STATE_ROOT/perception-landings"
    printf '%s\n' "${rec#PROMISE-CHECK RECORD }" > "$STATE_ROOT/perception-landings/$2.sexp" || true
  fi
}

if [ -n "${LAND_SHARD_HOST:-}" ]; then
  GATE_HOST=$LAND_SHARD_HOST GATE_PORT=${LAND_SHARD_PORT:-22} "$ROOT/tools/remote-gate.sh" run "$name" "$X" :shard :land.process
  GATE_HOST=$LAND_SHARD_HOST GATE_PORT=${LAND_SHARD_PORT:-22} "$ROOT/tools/remote-gate.sh" wait "$name" || true
  res=${TMPDIR:-/tmp}/remote-gate/$name-results.xml
  [ -f "$res" ] || red "the remote shard left no results stream ($res)"
  grep -q 'status="GREEN"' "$res" && { shard_event shard.green "sha=$XS"; echo "LAND-SHARD GREEN $X"; exit 0; }
  red "on $LAND_SHARD_HOST: $(failing "$res" | tr '\n' ' ')(remote: verify only — rerun without LAND_SHARD_HOST to fix formatting)"
fi

# A previous attempt's worktree, harvested by definition (its logs are in
# KEEP): marked so, then removed — rm refuses an unmarked one (internal record of 2026-12-08).
if [ -e "${PLAY_ROOT:-$HOME/play/cl-xml-vocabularies}/$name" ]; then
  { "$PLAY" mark "$name" harvested --reason "land-shard: a previous attempt's worktree" &&
    "$PLAY" rm "$name" --drop-branch; } > /dev/null 2>&1 || true
fi
# --no-worker (internal record of 2026-12-18 S3) lists land-<X> as not a worker, so land.sh's
# events for the branches X brings in skip it too: that one call is made
# with the caller's WORKER_EVENTS, which the list follows
WORKER_EVENTS=$WE_SELF PLAY_PLAN="land-shard $XS" "$PLAY" new "$name" "$X" --no-worker > /dev/null
WT=$(cd "${PLAY_ROOT:-$HOME/play/cl-xml-vocabularies}/$name" && pwd -P)
S=$STATE_ROOT/$name
# the evidence outlives the worktree: `rm' removes $S with it, so each run's
# log and results stream are kept here (internal record of 2026-11-18: the first real run's were lost)
KEEP=$STATE_ROOT/land-shard/$name; mkdir -p "$KEEP"
keep() { cp "$S/gate.log" "$KEEP/$1.log" 2>/dev/null || true
         cp "$S/gate-results.xml" "$KEEP/$1-results.xml" 2>/dev/null || true; }
cleanup() { { "$PLAY" mark "$name" harvested --note "land-shard: logs kept in $KEEP" &&
              "$PLAY" rm "$name"; } > /dev/null 2>&1 || true; echo "logs: $KEEP" >&2; }
trap cleanup EXIT

# ---- the ledger base (decision of 2026-12-08, internal record of 2026-12-08) ----
# A CC-ledger row X changes must be booked from main's value: internal record of 2026-12-08 booked
# SL-READ-STRING 25 -> 22 while main had 21, a raise read as a lowering.
# LAND_SHARD_MAIN (tools/land.sh passes EXPECTED-MAIN; default main) is the
# commit X lands on. REFUSED is a judgement, never formatting: nothing written.
MAIN=$(git -C "$ROOT" rev-parse --verify "${LAND_SHARD_MAIN:-main}^{commit}")
"$PLAY" sbcl "$name" --dynamic-space-size 3072 --non-interactive --load tools/land-fix.lisp \
  --eval "(land-fix:ledger-base-check :main \"$MAIN\" :x \"$X\" :root #p\"$WT/\")" > "$KEEP/ledger-base.log" 2>&1 || true
lb=$(grep -a '^LAND-FIX LEDGER-BASE ' "$KEEP/ledger-base.log" | tail -1)
case "$lb" in ("LAND-FIX LEDGER-BASE OK") ;; (*) red "ledger-base: ${lb:-no LAND-FIX LEDGER-BASE line in $KEEP/ledger-base.log}";; esac

"$PLAY" gate "$name" :shard :land.process || { rc=$?; keep run1; red "the shard's run exited $rc (3: it leaked into the primary cache)"; }
keep run1
st=$(status_of "$KEEP/run1.log")
[ "$st" = GREEN ] && { promise_lines "$KEEP/run1.log" "$XS"; shard_event shard.green "sha=$XS"; echo "LAND-SHARD GREEN $X"; exit 0; }
[ "$st" = RED ] || red "the shard did not finish (no STATUS in $KEEP/run1.log)"
bad=$(failing "$KEEP/run1-results.xml")
[ -n "$bad" ] || red "STATUS RED with no failing suite in $KEEP/run1-results.xml"
# generated-pages is NOT fixed here (internal record of 2026-12-16): its pages are read by
# blocking suites, so a re-render must be gated; the red names the writer run
# that fixes it, on the branch, before the gate (tools/regenerate.sh)
for b in $bad; do
  case " $FIXABLE " in (*" $b "*) ;;
    (*) case "$b" in
          (generated-pages) red "$(echo $bad | tr '\n' ' ')— generated-pages: a page is not its writer's render; run tools/regenerate.sh --commit on play/$BRANCH (a refusal names a page with no writer), then gate again";;
          (*) red "$(echo $bad | tr '\n' ' ')— $b is a judgement, not formatting";;
        esac;;
  esac
done

# ---- the fixers ----
case " $(echo $bad) " in (*" layered-view "*)
  # --no-memory (internal record of 2026-12-19 S2): the host's memory-derived pages are not
  # the commit's; the regen neither writes them nor lints the memory here
  (cd "$WT" && tools/layered-view.sh regen --no-memory) || red "tools/layered-view.sh regen --no-memory failed";;
esac
case " $(echo $bad) " in (*" crap-cc-"*)
  "$PLAY" sbcl "$name" --dynamic-space-size 3072 --non-interactive \
    --load tools/land-fix.lisp --eval '(land-fix:tighten)' > "$KEEP/land-fix.log" 2>&1 || true
  verdict=$(grep -a '^LAND-FIX ' "$KEEP/land-fix.log" | tail -1)
  echo "$verdict"
  case "$verdict" in ("LAND-FIX WROTE"*) ;; (*) red "crap-cc: ${verdict:-no LAND-FIX line in $KEEP/land-fix.log}";; esac;;
esac

# ---- one commit, the fixers' paths only ----
changed=$(git -C "$WT" status --porcelain | cut -c4-)
[ -n "$changed" ] || red "$(echo $bad) red and the fixers changed nothing"
for p in $changed; do
  ok=no; for f in $FIX_PATHS; do case "$p" in ("$f"|"$f"*) ok=yes;; esac; done
  [ $ok = yes ] || red "a fixer wrote $p, outside $FIX_PATHS"
done
git -C "$WT" add -A -- $FIX_PATHS
git -C "$WT" commit -q -F - <<EOF
land-time shard: formatting fixed at landing ($(echo $bad | tr ' ' ','))

tools/land-shard.sh on $XS: the only red suites were formatting, fixed
by their generators (plan-0376, decision 625).

Reason: housekeeping land-shard — $(echo $bad | tr ' ' ',') regenerated at landing of play/$BRANCH
EOF
X2=$(git -C "$WT" rev-parse HEAD)

# ---- and the shard again, cold, on the fixed commit ----
"$PLAY" gate "$name" :shard :land.process || { rc=$?; keep run2; red "the rerun exited $rc"; }
keep run2
[ "$(status_of "$KEEP/run2.log")" = GREEN ] \
  || red "still RED after the fix: $(failing "$KEEP/run2-results.xml" | tr '\n' ' ')"
# the worktree goes; its branch play/$name keeps X' for tools/land.sh
promise_lines "$KEEP/run2.log" "$(git -C "$ROOT" rev-parse --short=8 "$X2" 2>/dev/null || echo "$XS")"
shard_event shard.green "sha=$(git -C "$ROOT" rev-parse --short=8 "$X2")" "fixed=$XS"
echo "LAND-SHARD GREEN $X2"

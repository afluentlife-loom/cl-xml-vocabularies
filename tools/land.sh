#!/bin/sh
# tools/land.sh — LAND by compare-and-swap.
#
#   tools/land.sh BRANCH EXPECTED-MAIN SESSION [GATE]
#
#   BRANCH         play/BRANCH, whose tip X is the commit to land (usually the
#                  merge of EXPECTED-MAIN into the branch)
#   EXPECTED-MAIN  the main X was built on — it must be an ancestor of X
#   SESSION        the session id the lease names (tools/lease.sh --session)
#   GATE           the gate's NAME in the ledger, when not BRANCH
#                  (tools/remote-gate.sh run GATE play/BRANCH …)
#
# The gate ran on X in a worktree WITHOUT the lease. Landing is then one
# question asked under the lease: is main still EXPECTED-MAIN? If so, main
# becomes X — exactly the commit that was gated. If not, nothing moves:
# re-merge, re-gate, try again. The lease guards seconds, not a gate.
# Measured 2026-10-03: holding the lease through a merge-commit gate cost
# ~41 min; the first landing this way held it under a second.
#
# REFUSES unless: EXPECTED-MAIN is an ancestor of X; the play gate ledger has a
# row for GATE @ X that is GREEN and says qt3=yes (column 16, which
# tools/play-worktree.sh writes from that run's own log — a gate without
# :include-qt3 t omits the QT3 suites silently, measured 2026-10-03). The ROW
# carries it, not gate.log: that log names no commit and the next gate of
# GATE overwrites it, so reading it could land an X whose QT3 never ran, or
# refuse one whose did (the literate session's review, 2026-10-04). A row
# from before the column has no qt3 field and is refused. And no escape from
# the shipped closure outside LAND_DEPS_ALLOW (columns 15 and 20; DEPS
# ESCAPES below). And the LAND-TIME shard GREEN on X (tools/land-shard.sh;
# internal record of 2026-11-18, decision of 2026-11-18): the process-artefact suites no blocking gate
# runs, run here once, formatting fixed as one commit X' that is what lands
# (THE LAND-TIME SHARD below). The per-suite diff
# against main's own gate stays a judgement made before calling this.
#
# Exit: 0 landed · 2 refused · 3 the lease is held (wait, then retry) ·
# 5 main moved (re-merge, re-gate) · 4 the fast-forward itself failed.
#
# LAND_REF (default refs/heads/main) names the ref to move — a test points
# it at a throwaway ref. When the ref is the branch checked out in the
# primary tree, the working tree moves with it (merge --ff-only after
# re-checking it); otherwise git's own compare-and-swap moves it
# (update-ref REF X EXPECTED). Origin: the literate session's cas-land.sh,
# first used to land typed xml:id (cdaf2f29), 2026-10-03.
set -eu
[ $# -ge 3 ] || { sed -n '4,11p' "$0" | sed 's/^# \{0,1\}//'; exit 2; }
# BRANCH with or without its `play/' — the script prepends it, and
# `play/cites-document' was refused as play/play/cites-document (the literate
# session's report, 2026-10-04). GATE defaults to the bare name, as before.
BRANCH=${1#play/} EXPECT_IN=$2 SESSION=$3; GATE=${4:-$BRANCH}
# The PRIMARY checkout — the repository's common directory's parent, the
# same from any worktree. Not this script's own checkout: tools/lease.sh keeps
# its lease under ITS checkout's .claude/, so a worktree's copy holds a
# DIFFERENT lease — run from a worktree, a first version of this script
# acquired that one and landed while the primary's lease was held (tested,
# 2026-10-04). Both the repository and the lease are the primary's.
PRIMARY=$(dirname "$(git -C "$(dirname "$0")" rev-parse --path-format=absolute --git-common-dir)")
REF=${LAND_REF:-refs/heads/main}
LEDGER=${PLAY_LEDGER:-$HOME/play/gate-ledger.tsv}
g() { git -C "$PRIMARY" "$@"; }

X=$(g rev-parse --verify -q "play/$BRANCH^{commit}") || { echo "REFUSE: no branch play/$BRANCH"; exit 2; }
EXPECT=$(g rev-parse --verify -q "$EXPECT_IN^{commit}") || { echo "REFUSE: $EXPECT_IN is not a commit"; exit 2; }
XS=$(g rev-parse --short=8 "$X"); ES=$(echo "$EXPECT" | cut -c1-8)

# EXPECTED-MAIN an ANCESTOR of X (the original asked for a parent, which fits
# a merge commit but refuses a branch of several commits on main — this
# script's own, for one): what a fast-forward needs, and all the guarantee
# needs — main moves to exactly the X that was gated
g merge-base --is-ancestor "$EXPECT" "$X" \
  || { echo "REFUSE: play/$BRANCH @ $XS is not built on $ES (not an ancestor)"; exit 2; }
# ONE row decides: this gate, this commit (an empty sha field never matches),
# GREEN, and qt3=yes
# (the row's sha is matched against the FULL commit: the gate writes git's
# default abbreviation, nine characters since 2026-12, which an eight-character
# --short=8 never starts with — gate i425e's landing, decision of 2026-12-09)
row=$(awk -F'\t' -v n="$GATE" -v s="$X" '$5==n && $6!="" && index(s,$6)==1' "$LEDGER" 2>/dev/null | tail -1)
[ -n "$row" ] || { echo "REFUSE: no ledger row for gate $GATE @ $XS ($LEDGER)"; exit 2; }
[ "$(printf '%s' "$row" | cut -f14)" = GREEN ] \
  || { echo "REFUSE: gate $GATE @ $XS is $(printf '%s' "$row" | cut -f14), not GREEN"; exit 2; }
[ "$(printf '%s' "$row" | cut -f16)" = yes ] \
  || { echo "REFUSE: gate $GATE @ $XS has no qt3=yes in its row (qt3='$(printf '%s' "$row" | cut -f16)'; a row from before the column, or a gate without :include-qt3 t)"; exit 2; }
# DEPS ESCAPES (review R-F7, decision of 2026-11-09, 2026-11-09): a remote gate whose
# run resolved a system OUTSIDE the shipped closure (column 15, the count;
# column 20, the names) gated code this machine did not choose — the remote's
# own copy of it. REFUSED, not warned: a warning printed during a landing
# goes unread by the session that lands, and the column was written to be
# acted on. Unless EVERY escaped system is on the allowlist, LAND_DEPS_ALLOW
# (space-separated), whose default is EMPTY (decision of 2026-11-10, internal record of 2026-11-09). It held
# the one escape there was, ai-interact-mcp — the MCP server, found by name at
# run time as code-dom-lossless's oracle — until tools/remote-gate.sh shipped
# it pinned into the mirror with the closure (RUNTIME_PINNED): a remote gate
# now resolves it inside the shipped closure, no escape, and the oracle's
# version is this machine's. Verified (internal record of 2026-11-09 S3-S4): a stub gate on a fake
# remote escaped it once before the change and nothing after; every escaping
# row in the Apple M4 Max machine's ledger escaped exactly one system, and the one that names it
# names ai-interact-mcp. A row gated before that deployment still carries the
# escape and is refused: re-sync, re-gate — or LAND_DEPS_ALLOW=ai-interact-mcp
# for that one landing, a choice made on the command line, not by default.
# A row with escapes but no names (from before column 20) is refused: it
# cannot be checked. A local gate's row has none (DEPS not checked).
LAND_DEPS_ALLOW=${LAND_DEPS_ALLOW-}
esc=$(printf '%s' "$row" | cut -f15)
if [ -n "$esc" ] && [ "$esc" != 0 ]; then
  names=$(printf '%s' "$row" | cut -f20)
  [ -n "$names" ] \
    || { echo "REFUSE: gate $GATE @ $XS resolved $esc system(s) outside the shipped closure and its row does not name them (a row from before column 20) — re-gate with the current tools/play-worktree.sh"; exit 2; }
  outside=$(printf '%s\n' "$names" | tr ',' '\n' | while IFS= read -r s; do
              case " $LAND_DEPS_ALLOW " in (*" $s "*) ;; (*) printf '%s ' "$s";; esac
            done)
  [ -z "$outside" ] \
    || { echo "REFUSE: gate $GATE @ $XS resolved ${outside% } outside the shipped closure, not on the allowlist (${LAND_DEPS_ALLOW:-empty}) — add it to the closure (or RUNTIME_PINNED / INSTALLED in tools/remote-gate.sh), re-sync and re-gate"; exit 2; }
  echo "deps: $esc escape(s), all on the allowlist: $names"
fi

# THE LAND-TIME SHARD (internal record of 2026-11-18, decision of 2026-11-18): the process-artefact suites
# no blocking gate runs (data/gate-shards.sexp :LAND-TIME) run here, once, on
# X, before the lease — tools/land-shard.sh, in its own play worktree. RED is
# REFUSED. Formatting it fixes (layered-view's regen, a tightened CC ledger)
# comes back as X' = X plus ONE commit touching only the fixers' paths, and X'
# is what lands: the gate's row is X's, and X' differs from X only in files no
# blocking gate judges. Anything else on top of X is REFUSED. LAND_SHARD names
# another runner (a test's stub); its last line must be `LAND-SHARD GREEN SHA'.
LAND_SHARD=${LAND_SHARD:-"$(cd "$(dirname "$0")" && pwd -P)/land-shard.sh"}
shard_out=$(LAND_SHARD_MAIN=$EXPECT "$LAND_SHARD" "$BRANCH" "$X" 2>&1) || true
shard_last=$(printf '%s\n' "$shard_out" | tail -1)
case "$shard_last" in
  "LAND-SHARD GREEN "*) X2=$(g rev-parse --verify -q "${shard_last#LAND-SHARD GREEN }^{commit}") \
                           || { echo "REFUSE: the land-time shard named $shard_last, not a commit"; exit 2; };;
  *) printf '%s\n' "$shard_out" | tail -5; echo "REFUSE: the land-time shard is not GREEN on $XS"; exit 2;;
esac
if [ "$X2" != "$X" ]; then
  [ "$(g rev-parse "$X2^")" = "$X" ] && [ "$(g rev-list --count "$X..$X2")" = 1 ] \
    || { echo "REFUSE: the land-time shard's $X2 is not one commit on $XS"; exit 2; }
  for p in $(g diff --name-only "$X" "$X2"); do
    case "$p" in (CLAUDE.md|docs/view/*|tools/crap-cc-ledger.lisp) ;;
      (*) echo "REFUSE: the land-time fix touches $p, outside CLAUDE.md, docs/view/, tools/crap-cc-ledger.lisp"; exit 2;; esac
  done
  # play/BRANCH follows the fix (compare-and-swap: only from X)
  g update-ref "refs/heads/play/$BRANCH" "$X2" "$X" \
    || { echo "REFUSE: play/$BRANCH moved while the land-time shard ran"; exit 2; }
  echo "land-time shard: fixed formatting on $XS as $(g rev-parse --short=8 "$X2")"
  X=$X2; XS=$(g rev-parse --short=8 "$X")
fi
echo "land-time shard: GREEN on $XS"
# the promise check's lines (decision of 2026-12-13): reported, never a refusal
printf '%s\n' "$shard_out" | grep '^promise-check: ' || true

t0=$(date +%s)
"$PRIMARY/tools/lease.sh" acquire "land play/$BRANCH @ $XS onto $ES" --session "$SESSION" | grep -q ACQUIRED \
  || { echo "WAIT: the lease is held — $("$PRIMARY/tools/lease.sh" status | tail -1)"; exit 3; }
# held from here: released on ANY exit, so a death between acquire and release
# does not leave it to go stale at 6 h
trap '"$PRIMARY/tools/lease.sh" release --session "$SESSION" >/dev/null 2>&1' EXIT
status=0
if [ "refs/heads/$(g symbolic-ref -q --short HEAD || true)" = "$REF" ]; then
  # the ref is checked out: the working tree must move with it
  if [ "$(g rev-parse "$REF")" = "$EXPECT" ]; then g merge --ff-only -q "$X" || status=4
  else status=5; fi
else
  # not checked out: git's own compare-and-swap on the ref
  g update-ref "$REF" "$X" "$EXPECT" 2>/dev/null || status=5
fi
"$PRIMARY/tools/lease.sh" release --session "$SESSION" >/dev/null
trap - EXIT
t1=$(date +%s)
case $status in
  0) echo "LANDED ${REF#refs/heads/} = $XS (was $ES); lease held $((t1 - t0)) s";;
  5) echo "MOVED: ${REF#refs/heads/} is $(g rev-parse --short=8 "$REF"), not $ES — re-merge and re-gate; lease held $((t1 - t0)) s";;
  *) echo "FAILED (status $status); lease held $((t1 - t0)) s";;
esac
# THE LANDING'S COMPILATION REPORT (internal record of 2026-12-11 question 1): after the lease is
# released (a cold image takes minutes; the lease guards seconds) and only when X
# landed: the primary tree's own stylesheets compiled with the
# report, written to compilation-reports/$sha.xml beside the gate ledger
# (tools/compilation-report.lisp). Only when the checked-out tree moved to X —
# otherwise the primary's files are not X's. It never fails the landing: a
# failure is logged and the landing goes on.
if [ $status = 0 ] && [ "$(g rev-parse HEAD)" = "$(g rev-parse "$X")" ] && [ -f "$PRIMARY/tools/compilation-report.lisp" ]; then
  sha=$(g rev-parse --short=9 "$X")
  if (cd "$PRIMARY" && PLAY_LEDGER="$LEDGER" CL_SOURCE_REGISTRY="$PRIMARY//:${CL_SOURCE_REGISTRY:-}" sbcl --dynamic-space-size 3072 --non-interactive --load tools/compilation-report.lisp --eval "(compilation-report-tool:main :commit \"$sha\")") >/dev/null 2>&1; then
    echo "compilation report: $(dirname "$LEDGER")/compilation-reports/$sha.xml"
  else
    echo "compilation report: FAILED for $sha (the landing is not affected)"
  fi
fi
exit $status

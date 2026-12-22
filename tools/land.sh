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
# row for GATE @ X (or @ G, GATE-INERT below) that is GREEN and says qt3=yes (column 16, which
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
# GATE-INERT (internal record of 2026-12-15): with no row for X, the row of an earlier commit G
# decides instead — the nearest of GATE's rows with EXPECTED-MAIN an ancestor
# of G and G an ancestor of X — when every path the trees of G and X differ in
# (a merge in G..X included) is GATE-INERT: (a) CLAUDE.md, SECURITY.md,
# NOTICE, LICENSE, or a non-Lisp file under formal/ — files only land-time
# suites read, or none; or (b) a .lisp/.asd file changed in place whose read
# forms, code lines and gate-read comment lines are the same
# (tools/gate-inert.lisp: a docstring is a read form; a comment with a section
# sign, `spec:', a link or code-shaped text is one a blocking suite reads).
# The rest of docs/, README.md and CONTRIBUTING.md are NOT inert: blocking
# suites read them (the evidence: internal record of 2026-12-15).
# TARGETED RE-GATE (internal record of 2026-12-15): a path neither (a) nor (b) — a README marker,
# a record, a page under docs/ — is looked up in data/gate-readers.sexp, the
# map from a path class to the blocking suites that read it (checked against
# an instrumented run's evidence: tools/gate-readers.lisp). When every such
# path is in a class, the union of their suites runs on X alone
# (tools/land-regate.sh: the gate's run and flags, only those labels), and
# GREEN at G plus GREEN there is accepted, printing the suites and why. A
# path in no class, a deleted one, or a Lisp file whose read forms changed
# REFUSES, naming the first path and why: a full gate. A blocking suite the
# map's evidence never traced is SAFE, not red (internal record of 2026-12-16): taken to read
# every path, it runs with every mapped path's suites, said on an
# `untraced:' line. On acceptance it
# prints `gate G accepted for X: N gate-inert change(s)[, M by targeted
# re-gate (LABELS GREEN on X)]' and the paths. G's row must pass every check
# X's would; the land-time shard runs on X, always.
# Cells: tools/land-cells.sh (the land-fix suite runs them).
#
# THE MERGE BEFORE THIS (internal record of 2026-12-16): X is usually EXPECTED-MAIN merged into
# the branch, and that merge is where a generated page goes stale or
# conflicts. Its pages are written again by their writers THERE, before the
# gate — tools/githooks/post-merge runs tools/regenerate.sh --commit after a
# clean merge; a merge that stopped is resolved by
#   git merge --no-ff -m "$MSG" main || { tools/regenerate.sh && git commit --no-edit; }
# (a conflict outside the generated pages is refused, for a person). This
# script lands exactly the X that was gated, so it never re-renders; the
# land-time shard's generated-pages label judges the pages and, red, names
# tools/regenerate.sh.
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

# THE LANDING MACHINE (internal record of 2026-12-16; on by default since internal record of 2026-12-17 S9): this script is driven
# by data/landing-machine.scxml, run by the engine (tools/landing-machine.lisp,
# loaded from LAND_MACHINE_ROOT, default the primary). The batch is GATE's
# (i465 for i465-g2: the stream is the batch, the gate a field); its events
# are stream landing/BATCH of the event store LEDGER-DIR/landing-events/
# landings.xent (internal record of 2026-12-18; LAND_EVENTS names another directory), one event
# per transition with its time and evidence (data/landing-events.rnc's,
# checked one event at a time). A batch's log from before internal record of 2026-12-18
# (landing-events/GATE.xml) is imported once:
#   sbcl --load tools/landing-machine.lisp --eval '(landing-machine:main)' \
#        --end-toplevel-options import-log LEDGER-DIR/landing-events GATE.xml Before each step forward the machine is asked
# whether the batch's state allows it — merge (X presented), gate.green,
# shard.green, then land, asked before the lease and recorded after it — and a
# step it does not allow is REFUSED (and recorded as refuse.machine). Every
# REFUSE below is recorded as refuse.WHY with its words, WAIT as lease.held,
# MOVED and FAILED as refuse.main-moved and refuse.ff-failed. No machine call
# is made under the lease. What this script prints is the same either way:
# the machine's answers are read, never printed, except the one REFUSE line
# when it refuses or does not answer. LAND_MACHINE=off is the NAMED DOWNGRADE:
# the script as it was before the machine, no event log (for a landing that
# brings the machine to a main without it — the refusal says so — or a
# machine that cannot answer on this host). Unset means on.
LAND_MACHINE=${LAND_MACHINE:-on}
MACHINE_ROOT=${LAND_MACHINE_ROOT:-$PRIMARY}
EVENTS=${LAND_EVENTS:-$(dirname "$LEDGER")/landing-events}
X=""
# ask|step EVENT [KEY=VALUE ...]: 0 when the machine allows (ask) or took
# (step) EVENT — or is off; else 1, its answer in MACHINE_SAID
machine() {
  [ "$LAND_MACHINE" = on ] || return 0
  # the bootstrap (internal record of 2026-12-17 S0): the landing that BRINGS the machine finds none
  # on main, which is not "no answer" — say so (still refused: fail-closed)
  if [ ! -f "$MACHINE_ROOT/tools/landing-machine.lisp" ]; then
    MACHINE_SAID="landing machine not on main yet (no tools/landing-machine.lisp in $MACHINE_ROOT): land this batch with LAND_MACHINE=off"
    return 1
  fi
  mc=$1 me=$2; shift 2
  said=$(cd "$MACHINE_ROOT" && CL_SOURCE_REGISTRY="$MACHINE_ROOT//:${CL_SOURCE_REGISTRY:-}" \
           sbcl --dynamic-space-size 2048 --non-interactive --load tools/landing-machine.lisp \
             --eval '(landing-machine:main)' --end-toplevel-options "$mc" "$EVENTS" "$GATE" "$me" "$@" \
             < /dev/null 2>&1 | grep -a '^LANDING-MACHINE ' | tail -1)
  case "$said" in ("LANDING-MACHINE TAKEN "*|"LANDING-MACHINE ALLOWED "*) return 0;; esac
  MACHINE_SAID=${said:-no answer from tools/landing-machine.lisp in $MACHINE_ROOT}; return 1
}
# a step forward the machine must allow: REFUSED when it does not
advance() { # ask|step EVENT [KEY=VALUE ...]
  machine "$@" && return 0
  echo "REFUSE: the landing machine does not allow $2 for $GATE: ${MACHINE_SAID#LANDING-MACHINE }"
  machine step refuse.machine ${X:+x=$X} "reason=${MACHINE_SAID#LANDING-MACHINE }" || true
  exit 2
}
# THE WORKERS' LIFECYCLE (internal record of 2026-12-17 S6): the play/ branches this landing
# brings in — BRANCH, and each branch whose tip is the second parent of a
# merge on X's first-parent line since EXPECTED-MAIN — each take merge when X
# is presented, then land or refuse.WHY (tools/worker-events.sh: best effort,
# silent; a branch that is not a worker's, or not where merge is enabled, is
# refused by the machine and nothing is written). WORKER_EVENTS=off: none.
if [ -f "$(dirname "$0")/worker-events.sh" ]; then . "$(dirname "$0")/worker-events.sh"; else worker_event() { :; }; fi
WORKERS=""
workers_event() { for w in $WORKERS; do worker_event "$w" "$@"; done; }
# WHY MESSAGE [KEY=VALUE ...]: `REFUSE: MESSAGE', recorded as refuse.WHY; exit 2
refuse() {
  echo "REFUSE: $2"; rw=$1 rmsg=$2; shift 2
  machine step "refuse.$rw" ${X:+x=$X} "reason=REFUSE: $rmsg" "$@" || true
  workers_event "refuse.$rw" ${XS:+"x=$XS"} "batch=$GATE"
  exit 2
}

X=$(g rev-parse --verify -q "play/$BRANCH^{commit}") || refuse no-branch "no branch play/$BRANCH"
EXPECT=$(g rev-parse --verify -q "$EXPECT_IN^{commit}") || refuse no-main "$EXPECT_IN is not a commit"
XS=$(g rev-parse --short=8 "$X"); ES=$(echo "$EXPECT" | cut -c1-8)
advance step merge "x=$X" "main=$EXPECT" "branch=play/$BRANCH"
if [ "${WORKER_EVENTS:-on}" != off ]; then
  WORKERS=$( { echo "$BRANCH"
               for p in $(g rev-list --first-parent --merges --parents "$EXPECT..$X" 2>/dev/null | cut -d' ' -f3); do
                 g for-each-ref --points-at "$p" --format='%(refname:strip=3)' refs/heads/play/
               done; } | awk 'NF && !seen[$0]++')
  workers_event merge "x=$XS" "batch=$GATE"
fi

# EXPECTED-MAIN an ANCESTOR of X (the original asked for a parent, which fits
# a merge commit but refuses a branch of several commits on main — this
# script's own, for one): what a fast-forward needs, and all the guarantee
# needs — main moves to exactly the X that was gated
g merge-base --is-ancestor "$EXPECT" "$X" \
  || refuse not-ancestor "play/$BRANCH @ $XS is not built on $ES (not an ancestor)"
# ONE row decides: this gate, this commit (an empty sha field never matches),
# GREEN, and qt3=yes
# (the row's sha is matched against the FULL commit: the gate writes git's
# default abbreviation, nine characters since 2026-12, which an eight-character
# --short=8 never starts with — gate i425e's landing, decision of 2026-12-09)
row_for() { awk -F'\t' -v n="$GATE" -v s="$1" '$5==n && $6!="" && index(s,$6)==1' "$LEDGER" 2>/dev/null | tail -1; }
row=$(row_for "$X"); G=$X
if [ -z "$row" ]; then
  # GATE-INERT (internal record of 2026-12-15): no row for X — the row of the NEAREST commit G of
  # GATE's rows with EXPECTED-MAIN an ancestor of G and G an ancestor of X
  # decides instead, when every change in G..X is gate-inert (below)
  best=""; bestn=""
  for s in $(awk -F'\t' -v n="$GATE" '$5==n && $6!="" {print $6}' "$LEDGER" 2>/dev/null | sort -u); do
    c=$(g rev-parse --verify -q "$s^{commit}" 2>/dev/null) || continue
    g merge-base --is-ancestor "$c" "$X" && g merge-base --is-ancestor "$EXPECT" "$c" || continue
    k=$(g rev-list --count "$c..$X")
    if [ -z "$bestn" ] || [ "$k" -lt "$bestn" ]; then best=$c; bestn=$k; fi
  done
  [ -n "$best" ] || refuse no-gate-row "no ledger row for gate $GATE @ $XS, nor for any commit between $ES and it ($LEDGER)"
  G=$best; row=$(row_for "$G")
fi
GS=$(g rev-parse --short=8 "$G")
# the row's evidence, for the machine's events
gate_ev() { echo "gate.name=$GATE" "gate.sha=$G" "gate.result=$(printf '%s' "$row" | cut -f14)" \
                 "gate.qt3=$(printf '%s' "$row" | cut -f16)" "gate.ledger=$LEDGER"; }
[ "$(printf '%s' "$row" | cut -f14)" = GREEN ] \
  || refuse gate-red "gate $GATE @ $GS is $(printf '%s' "$row" | cut -f14), not GREEN" $(gate_ev)
[ "$(printf '%s' "$row" | cut -f16)" = yes ] \
  || refuse no-qt3 "gate $GATE @ $GS has no qt3=yes in its row (qt3='$(printf '%s' "$row" | cut -f16)'; a row from before the column, or a gate without :include-qt3 t)" $(gate_ev)
covers=row; labels=""
if [ "$G" != "$X" ]; then
  covers=inert
  # GATE-INERT: every path the trees of G and X differ in (a merge in G..X
  # included: the trees are compared, not the commits) is
  #   (a) a file no blocking-gate suite reads — GATE_INERT_PATHS, from the
  #       evidence in internal record of 2026-12-15:
  #       non-Lisp files under formal/, and CLAUDE.md, SECURITY.md, NOTICE,
  #       LICENSE, which only land-time suites read. Not docs/ (two blocking
  #       suites walk it), not README.md or CONTRIBUTING.md (release-scorecard);
  #   (b) a .lisp/.asd file changed in place whose read forms, code lines and
  #       gate-read comment lines are the same at G and X (tools/gate-inert.lisp,
  #       through the project's comment-preserving reader; a docstring is a
  #       read form).
  # The land-time shard below still runs on X. LAND_JUDGE_ROOT (default the
  # primary) is the tree the judge and its reader are loaded from.
  JUDGE_ROOT=${LAND_JUDGE_ROOT:-$PRIMARY}
  pairs=$(mktemp "${TMPDIR:-/tmp}/land-inert.XXXXXX"); : > "$pairs"
  mapped=$(mktemp "${TMPDIR:-/tmp}/land-mapped.XXXXXX"); : > "$mapped"
  inert=""; n=0
  raw=$(g -c core.quotePath=false diff --raw --no-renames --abbrev=40 "$G" "$X")
  while IFS="$(printf '\t')" read -r meta p; do
    [ -n "$meta" ] || continue
    set -- ${meta#:}   # OLDMODE NEWMODE OLDBLOB NEWBLOB STATUS
    case "$p" in
      (*.lisp|*.asd)
        [ "$5" = M ] && [ "$1" = "$2" ] \
          || { rm -f "$pairs" "$mapped"; refuse not-inert "gate $GATE @ $GS does not cover $XS: $p is not gate-inert (a Lisp file $( [ "$5" = M ] && echo "whose mode changed" || echo "added or deleted"))"; }
        printf '%s %s %s\n' "$3" "$4" "$p" >> "$pairs";;
      (CLAUDE.md|SECURITY.md|NOTICE|LICENSE|formal/*)
        inert="$inert  $p (no blocking-gate suite reads it)
"; n=$((n + 1));;
      (*) [ "$5" != D ] || { rm -f "$pairs" "$mapped"; refuse not-inert "gate $GATE @ $GS does not cover $XS: $p is not gate-inert (deleted; a full gate judges a removal)"; }
          printf '%s\n' "$p" >> "$mapped";;
    esac
  done <<EOF
$raw
EOF
  if [ -s "$pairs" ]; then
    judged=$(cd "$JUDGE_ROOT" && CL_SOURCE_REGISTRY="$JUDGE_ROOT//:${CL_SOURCE_REGISTRY:-}" sbcl --dynamic-space-size 1024 --non-interactive --no-userinit \
               --eval '(require :asdf)' --load tools/gate-inert.lisp \
               --eval "(gate-inert:main :root \"$JUDGE_ROOT/\" :repo \"$PRIMARY\" :pairs \"$pairs\")" 2>&1 \
             | grep '^GATE-INERT ')
    while IFS= read -r line; do
      p=${line#*" "}; p=${p#*" "}; p=${p%%: *}
      case "$line" in
        ("GATE-INERT SAME "*) inert="$inert  $p (comments only)
"; n=$((n + 1));;
        (*) rm -f "$pairs" "$mapped"; refuse not-inert "gate $GATE @ $GS does not cover $XS: ${line#GATE-INERT DIFFERENT }";;
      esac
    done <<EOF
$judged
EOF
    [ "$(printf '%s\n' "$judged" | grep -c '^GATE-INERT SAME ')" = "$(wc -l < "$pairs" | tr -d ' ')" ] \
      || { rm -f "$pairs" "$mapped"; refuse not-inert "gate $GATE @ $GS does not cover $XS: the gate-inert judge did not answer for every Lisp file"; }
  fi
  rm -f "$pairs"
  # THE TARGETED RE-GATE (internal record of 2026-12-15): the paths left are read by blocking
  # suites. When EVERY one is in a class of data/gate-readers.sexp (the map
  # from a path class to the blocking suites that read it, checked against
  # an instrumented run's evidence by tools/gate-readers.lisp CHECK), the
  # union of their suites runs on X — tools/land-regate.sh, the gate's own
  # run with the gate's flags, only those labels — and GREEN there with GREEN
  # at G is accepted. A path in no class REFUSES: a full gate. The map is
  # read from JUDGE_ROOT (the primary), never from X. LAND_REGATE names
  # another runner (a test's stub); its last line must be
  # `LAND-REGATE GREEN X LABELS'.
  m=0; labels=""; targeted=""
  if [ -s "$mapped" ]; then
    answered=$(cd "$JUDGE_ROOT" && CL_SOURCE_REGISTRY="$JUDGE_ROOT//:${CL_SOURCE_REGISTRY:-}" sbcl --dynamic-space-size 1024 --non-interactive --no-userinit \
                --eval '(require :asdf)' --load tools/gate-readers.lisp \
                --eval "(gate-readers:main :root \"$JUDGE_ROOT/\" :paths \"$mapped\")" 2>&1)
    readers=$(printf '%s\n' "$answered" | grep '^GATE-READERS ')
    # a blocking suite the map never traced (internal record of 2026-12-16): SAFE, not refused —
    # it is in every mapped path's suites already; said here, with why
    printf '%s\n' "$answered" | grep '^GATE-READERS-UNTRACED ' | sed 's/^GATE-READERS-UNTRACED /untraced: /' || true
    [ "$(printf '%s\n' "$readers" | grep -c '^GATE-READERS ')" = "$(wc -l < "$mapped" | tr -d ' ')" ] \
      || { rm -f "$mapped"; refuse not-inert "gate $GATE @ $GS does not cover $XS: the readers map did not answer for every path"; }
    rm -f "$mapped"
    while IFS= read -r line; do
      case "$line" in
        ("GATE-READERS MAPPED "*)
          rest=${line#GATE-READERS MAPPED }; p=${rest% *}; ls=${rest##* }
          targeted="$targeted  $p (read by $(echo "$ls" | sed 's/,/, /g'))
"; m=$((m + 1))
          labels=$(printf '%s\n' $labels $(echo "$ls" | tr ',' ' ') | sort -u | tr '\n' ' ');;
        (*) refuse full-gate "gate $GATE @ $GS does not cover $XS: ${line#GATE-READERS UNMAPPED } — a full gate";;
      esac
    done <<EOF
$readers
EOF
    labels=$(echo $labels | tr ' ' ',')
    echo "targeted re-gate on $XS: $labels — the blocking suites that read the $m changed path(s) no gate-inert rule covers"
    LAND_REGATE=${LAND_REGATE:-"$(cd "$(dirname "$0")" && pwd -P)/land-regate.sh"}
    regate_out=$("$LAND_REGATE" "$BRANCH" "$X" "$labels" 2>&1) || true
    regate_last=$(printf '%s\n' "$regate_out" | grep '^LAND-REGATE ' | tail -1)
    case "$regate_last" in
      ("LAND-REGATE GREEN $X $labels") ;;
      (*) printf '%s\n' "$regate_out" | tail -5; refuse regate-red "the targeted re-gate is not GREEN on $XS for $labels" gate.name=$GATE gate.sha=$G gate.result=RED "gate.ledger=$LEDGER" gate.covers=targeted "gate.labels=$labels";;
    esac
    printf '%s\n' "$regate_out" | grep '^targeted re-gate: ' || true
  else
    rm -f "$mapped"
  fi
  if [ $m -gt 0 ]; then
    covers=targeted
    echo "gate $GS accepted for $XS: $n gate-inert change(s), $m by targeted re-gate ($labels GREEN on $XS)"
  else
    echo "gate $GS accepted for $XS: $n gate-inert change(s)"
  fi
  printf '%s' "$inert$targeted"
fi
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
    || { refuse deps-escape "gate $GATE @ $GS resolved $esc system(s) outside the shipped closure and its row does not name them (a row from before column 20) — re-gate with the current tools/play-worktree.sh" $(gate_ev); }
  outside=$(printf '%s\n' "$names" | tr ',' '\n' | while IFS= read -r s; do
              case " $LAND_DEPS_ALLOW " in (*" $s "*) ;; (*) printf '%s ' "$s";; esac
            done)
  [ -z "$outside" ] \
    || { refuse deps-escape "gate $GATE @ $GS resolved ${outside% } outside the shipped closure, not on the allowlist (${LAND_DEPS_ALLOW:-empty}) — add it to the closure (or RUNTIME_PINNED / INSTALLED in tools/remote-gate.sh), re-sync and re-gate" $(gate_ev); }
  echo "deps: $esc escape(s), all on the allowlist: $names"
fi
# the gate covers X: the machine takes gate.green on the row's evidence
# (internal record of 2026-12-16), or refuses
advance step gate.green "x=$X" $(gate_ev) "gate.covers=$covers" ${labels:+"gate.labels=$labels"}

# THE LAND-TIME SHARD (internal record of 2026-11-18, decision of 2026-11-18): the process-artefact suites
# no blocking gate runs (data/gate-shards.sexp :LAND-TIME) run here, once, on
# X, before the lease — tools/land-shard.sh, in its own play worktree. RED is
# REFUSED. Formatting it fixes (layered-view's regen, a tightened CC ledger)
# comes back as X' = X plus ONE commit touching only the fixers' paths, and X'
# is what lands: the gate's row is X's, and X' differs from X only in files no
# blocking gate judges. Anything else on top of X is REFUSED. LAND_SHARD names
# another runner (a test's stub); its last line must be `LAND-SHARD GREEN SHA'.
LAND_SHARD=${LAND_SHARD:-"$(cd "$(dirname "$0")" && pwd -P)/land-shard.sh"}
X0S=$XS   # the shard's worktree and logs are named for X as gated (land-X0S)
shard_out=$(LAND_SHARD_MAIN=$EXPECT "$LAND_SHARD" "$BRANCH" "$X" 2>&1) || true
shard_last=$(printf '%s\n' "$shard_out" | tail -1)
# the results stream the shard kept (the machine's evidence): the newest of
# this X's local runs (tools/land-shard.sh's KEEP) and its remote copy
SHARD_RESULTS=""; fixed=false
[ "$LAND_MACHINE" != on ] || SHARD_RESULTS=$(ls -t "${PLAY_ROOT:-$HOME/play/cl-xml-vocabularies}/.state/land-shard/land-$X0S/"run*-results.xml \
                                               "${TMPDIR:-/tmp}/remote-gate/land-$X0S-results.xml" 2>/dev/null | head -1)
case "$shard_last" in
  "LAND-SHARD GREEN "*) X2=$(g rev-parse --verify -q "${shard_last#LAND-SHARD GREEN }^{commit}") \
                           || { refuse shard-answer "the land-time shard named $shard_last, not a commit"; };;
  *) printf '%s\n' "$shard_out" | tail -5; refuse shard-red "the land-time shard is not GREEN on $XS" shard.result=RED ${SHARD_RESULTS:+"shard.results=$SHARD_RESULTS"};;
esac
if [ "$X2" != "$X" ]; then
  [ "$(g rev-parse "$X2^")" = "$X" ] && [ "$(g rev-list --count "$X..$X2")" = 1 ] \
    || { refuse shard-fix "the land-time shard's $X2 is not one commit on $XS"; }
  for p in $(g diff --name-only "$X" "$X2"); do
    case "$p" in (CLAUDE.md|docs/view/*|tools/crap-cc-ledger.lisp) ;;
      (*) refuse shard-fix "the land-time fix touches $p, outside CLAUDE.md, docs/view/, tools/crap-cc-ledger.lisp";; esac
  done
  # play/BRANCH follows the fix (compare-and-swap: only from X)
  g update-ref "refs/heads/play/$BRANCH" "$X2" "$X" \
    || { refuse shard-fix "play/$BRANCH moved while the land-time shard ran"; }
  echo "land-time shard: fixed formatting on $XS as $(g rev-parse --short=8 "$X2")"
  X=$X2; XS=$(g rev-parse --short=8 "$X"); fixed=true
fi
advance step shard.green "x=$X" shard.result=GREEN "shard.sha=$X" "shard.fixed=$fixed" ${SHARD_RESULTS:+"shard.results=$SHARD_RESULTS"}
echo "land-time shard: GREEN on $XS"
# the promise check's lines (decision of 2026-12-13): reported, never a refusal
printf '%s\n' "$shard_out" | grep '^promise-check: ' || true

# THE WINDOWS-PARITY STAGE (internal record of 2026-12-17; internal record of 2026-12-16 R1, internal record of 2026-12-17 Q1) — OPT-IN,
# so the Apple M4 Max machine land path's default is unchanged: with LAND_WINDOWS_PARITY_HOST
# set, tools/windows-parity.sh runs on X (the corpus blocks qt3 with QT4,
# xslt30, xslt40 and the nine engine-suite labels, SBCL for Windows and the the x86-64 Linux machine
# SBCL in parallel from copies of X, judged against
# data/windows-platform-differences.sexp) before the lease. `local' runs it
# here (this host is the the x86-64 Linux machine host); HOST[:PORT] runs it on the the x86-64 Linux machine host over
# ssh (the stage's WINDOWS_PARITY_HOST: X pushed there as
# refs/windows-parity/X and run from X's own copy of the script). RED, or a
# last line that is no GREEN verdict for X, is REFUSED. LAND_WINDOWS_PARITY
# names another runner (a test's stub); its last line must be
# `WINDOWS-PARITY GREEN SHA wall Ns'. Cost: the stage's header.
if [ -n "${LAND_WINDOWS_PARITY_HOST:-}" ]; then
  LAND_WINDOWS_PARITY=${LAND_WINDOWS_PARITY:-"$(cd "$(dirname "$0")" && pwd -P)/windows-parity.sh"}
  case $LAND_WINDOWS_PARITY_HOST in
    local) wp_out=$("$LAND_WINDOWS_PARITY" "$X" 2>&1) || true ;;
    *) wp_out=$(WINDOWS_PARITY_HOST=$LAND_WINDOWS_PARITY_HOST "$LAND_WINDOWS_PARITY" "$X" 2>&1) || true ;;
  esac
  wp_last=$(printf '%s\n' "$wp_out" | tail -1)
  case "$wp_last" in
    "WINDOWS-PARITY GREEN $X "*) echo "windows-parity: GREEN on $XS (${wp_last##*GREEN $X })" ;;
    *) printf '%s\n' "$wp_out" | grep '^  RED ' | head -20
       echo "REFUSE: the windows-parity stage is not GREEN on $XS ($wp_last)"; exit 2 ;;
  esac
fi

# the machine is asked for land BEFORE the lease (it records the outcome after
# the release): no machine call is made under the lease
advance ask land

t0=$(date +%s)
"$PRIMARY/tools/lease.sh" acquire "land play/$BRANCH @ $XS onto $ES" --session "$SESSION" | grep -q ACQUIRED \
  || { said="WAIT: the lease is held — $("$PRIMARY/tools/lease.sh" status | tail -1)"; echo "$said"
       machine step lease.held "x=$X" "reason=$said" || true; exit 3; }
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
  0) said="LANDED ${REF#refs/heads/} = $XS (was $ES); lease held $((t1 - t0)) s";;
  5) said="MOVED: ${REF#refs/heads/} is $(g rev-parse --short=8 "$REF"), not $ES — re-merge and re-gate; lease held $((t1 - t0)) s";;
  *) said="FAILED (status $status); lease held $((t1 - t0)) s";;
esac
echo "$said"
# the outcome, recorded after the release (internal record of 2026-12-16): land, or the refusal
# main moving (or the fast-forward failing) is
if [ "$LAND_MACHINE" = on ]; then
  ref_ev="ref.name=$REF ref.expected=$EXPECT ref.now=$(g rev-parse "$REF") ref.lease-seconds=$((t1 - t0))"
  case $status in
    0) machine step land "x=$X" $ref_ev || true;;
    5) machine step refuse.main-moved "x=$X" "reason=$said" $ref_ev || true;;
    *) machine step refuse.ff-failed "x=$X" "reason=$said" $ref_ev || true;;
  esac
fi
case $status in
  0) workers_event land "x=$XS" "batch=$GATE";;
  5) workers_event refuse.main-moved "x=$XS" "batch=$GATE";;
  *) workers_event refuse.ff-failed "x=$XS" "batch=$GATE";;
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
# THE PROCESS MEASURE (internal record of 2026-12-16; internal record of 2026-12-16 R6): when X landed, its
# bookkeeping reds — the land-time shard's first-run reds by class and the
# merges in EXPECTED-MAIN..X that conflicted — one row of gate-measures.tsv
# beside the gate ledger, whose first rows are the planted-bug rate
# (tools/process-measure.lisp). Never fails the landing.
if [ $status = 0 ] && [ -f "$PRIMARY/tools/process-measure.lisp" ]; then
  (cd "$PRIMARY" && CL_SOURCE_REGISTRY="$PRIMARY//:${CL_SOURCE_REGISTRY:-}" sbcl --dynamic-space-size 1024 --non-interactive --no-userinit \
     --eval '(require :asdf)' --load tools/process-measure.lisp \
     --eval "(process-measure:record-landing :root \"$PRIMARY/\" :x \"$X\" :expect \"$EXPECT\" :shard-name \"land-$X0S\" :state-root \"${PLAY_ROOT:-$HOME/play/cl-xml-vocabularies}/.state/\" :out \"$(dirname "$LEDGER")/gate-measures.tsv\")" 2>&1 \
     | grep -a '^PROCESS-MEASURE ') || echo "process measure: not recorded for $XS (the landing is not affected)"
fi
# THE MACHINE'S MEASURE (internal record of 2026-12-16 S4): when X landed with LAND_MACHINE=on, the
# batch's events read through the machine and measured — rounds, time in
# each state, refusals by state and red class, a worker's own reds — one
# `landing-machine' row of gate-measures.tsv. Silent; never fails the landing.
if [ $status = 0 ] && [ "$LAND_MACHINE" = on ]; then
  (cd "$MACHINE_ROOT" && CL_SOURCE_REGISTRY="$MACHINE_ROOT//:${CL_SOURCE_REGISTRY:-}" \
     sbcl --dynamic-space-size 2048 --non-interactive --load tools/landing-machine.lisp \
       --eval '(landing-machine:main)' --end-toplevel-options measure "$EVENTS" "$GATE" "$(dirname "$LEDGER")/gate-measures.tsv" \
       < /dev/null > /dev/null 2>&1) || true
fi
# THE RETIRE (internal record of 2026-12-19, David #69): when X landed, the gate host's checkouts
# this landing consumed go — the gate GATE, when its row is a remote host's
# (column 2 is not this host), and the remote land-time shard land-X0S when
# LAND_SHARD_HOST ran it — through tools/remote-gate.sh retire, which keeps
# the state and refuses (printed, never this script's failure) what is not
# finished, fetched, clean and registered there. `wait' retires both already
# unless one was kept (--keep, GATE_RETIRE=off) for a probe: the landing ends
# the probe. A local gate's worktree is a worker's, not a gate host's: left.
# LAND_RETIRE=off leaves them; LAND_RETIRE names another runner (a test's
# stub), called as RUNNER retire NAME --reason TEXT with GATE_HOST set for the
# shard's host.
if [ $status = 0 ] && [ "${LAND_RETIRE:-on}" != off ]; then
  RETIRE=${LAND_RETIRE:-on}; [ "$RETIRE" != on ] || RETIRE="$(cd "$(dirname "$0")" && pwd -P)/remote-gate.sh"
  if [ ! -x "$RETIRE" ] && [ ! -f "$RETIRE" ]; then
    echo "retire: no $RETIRE — the gate host's checkouts are left"
  else
    rhost=$(printf '%s' "$row" | cut -f2)
    if [ -n "$rhost" ] && [ "$rhost" != "$(hostname -s)" ]; then
      PLAY_LEDGER=$LEDGER sh "$RETIRE" retire "$GATE" --reason "land.sh: $GATE landed as $XS" < /dev/null 2>&1 || true
    else
      echo "retire: gate $GATE ran on this host (${rhost:-no host}): its worktree is a worker's, left"
    fi
    if [ -n "${LAND_SHARD_HOST:-}" ]; then
      GATE_HOST=$LAND_SHARD_HOST GATE_PORT=${LAND_SHARD_PORT:-22} PLAY_LEDGER=$LEDGER \
        sh "$RETIRE" retire "land-$X0S" --reason "land.sh: the land-time shard of $XS" < /dev/null 2>&1 || true
    fi
  fi
fi
exit $status

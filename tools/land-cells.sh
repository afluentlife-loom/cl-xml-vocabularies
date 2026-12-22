#!/bin/sh
# tools/land-cells.sh — tools/land.sh's cells, in a scratch repository.
#
#   tools/land-cells.sh [LAND_SH]
#
# The idiom of internal record of 2026-11-18's instrument (internal record docs/investigations/plan-0376/
# instruments/s2-land.sh), made a check: the tree's land.sh and lease.sh copied
# into a throwaway repository, LAND_REF a throwaway ref, a private ledger,
# LAND_SHARD a stub per case. Nothing outside the scratch directory moves.
# Each cell names the exit and the line it expects; the last line is
# `LAND-CELLS pass N fail M'. Exit 0 when M is 0. The land-fix suite runs it.
#
# THE CELLS. The six landing paths of internal record of 2026-11-18 (a ledger row for X itself:
# the shard GREEN, RED, fixing CLAUDE.md, fixing outside its paths, two
# commits, silent); then the GATE-INERT rule (internal record of 2026-12-15): no row for X, a
# GREEN qt3=yes row for an ancestor G, and G..X changing NOTICE, a note
# under formal/, or a Lisp comment (landed); and since internal record of 2026-12-15 a comment
# with an ordinary parenthetical (landed); README.md and a record by TARGETED
# RE-GATE (landed, the runner a stub, LAND_REGATE), README.md with that run
# RED, README.md deleted, a file in no class, a mapped and an unmapped path
# together (refused); a comment with a section sign, with each shape a
# raw-line scanner matches, or the line above a section sign changed, one
# token, a docstring, a deleted Lisp file (refused); NOTICE but the shard RED; G not an
# ancestor of X, G's row RED, G..X merging a branch with a code change (all
# refused) or with a formal/ note (landed), EXPECTED-MAIN not under G.
# THE LANDING MACHINE (internal record of 2026-12-16, LAND_MACHINE=on): the same landing off and
# on prints the same lines; its log replays to landed (4 events, 1 round) and
# is measured; a landed batch is refused a second landing; a shard RED then a
# new X GREEN is two rounds with the refusal in gated; a RED row is refused in
# merged; a machine absent from main refuses saying so (internal record of 2026-12-17 S0), one
# that does not answer refuses as no answer. The default (internal record of 2026-12-17 S9):
# THE RETIRE (internal record of 2026-12-19, LAND_RETIRE a stub): a landing that landed retires
# its gate by name, one refused does not, a retire refused never fails the
# landing, a gate of this host is left; then tools/retire-cells.sh, relayed.
# LAND_MACHINE unset is on, and refuses a main without the machine naming
# LAND_MACHINE=off, which lands it with no log. CELL_DUMP and CELL_FRESH
# serve internal record of 2026-12-16's H2 instrument (every cell off and on, compared).
# The Lisp cells need SBCL and the tree's reader (LAND_JUDGE_ROOT).
cd "$(dirname "$0")/.." || exit 2
TREE=$(pwd -P)
LAND_SH=${1:-$TREE/tools/land.sh}
SCR=$(mktemp -d "${TMPDIR:-/tmp}/land-cells.XXXXXX"); R=$SCR/repo
trap 'rm -rf "$SCR"' EXIT
git init -q "$R"; mkdir "$R/tools" "$R/.claude" "$R/src"   # lease.sh mkdirs its lease under .claude/
cp "$LAND_SH" "$R/tools/land.sh"; cp "$TREE/tools/lease.sh" "$R/tools/lease.sh"
[ ! -f "$TREE/tools/worker-events.sh" ] || cp "$TREE/tools/worker-events.sh" "$R/tools/worker-events.sh"
echo a > "$R/CLAUDE.md"; echo s > "$R/src.txt"
printf '%s\n' '(in-package #:cl-user)' '' ';; one' '(defun f (x)' '  "Add one."' '  (+ x 1))' > "$R/src/a.lisp"
git -C "$R" add -A; git -C "$R" -c user.name=t -c user.email=t@invalid commit -q -m base
B=$(git -C "$R" rev-parse HEAD)
LEDGER=$SCR/ledger.tsv; : > "$LEDGER"
# a commit on PARENT changing PATH (CONTENT, or deleting it when CONTENT is
# -), made with plumbing (no checkout); extra parents after CONTENT
commit_on() { # PARENT PATH CONTENT [PARENT2]
  idx=$SCR/index.$$; rm -f "$idx"
  GIT_INDEX_FILE=$idx git -C "$R" read-tree "$1"
  if [ "$3" = - ]; then GIT_INDEX_FILE=$idx git -C "$R" update-index --force-remove "$2"
  else
    blob=$(printf '%s\n' "$3" | git -C "$R" hash-object -w --stdin)
    GIT_INDEX_FILE=$idx git -C "$R" update-index --add --cacheinfo "100644,$blob,$2"
  fi
  tree=$(GIT_INDEX_FILE=$idx git -C "$R" write-tree); rm -f "$idx"
  git -C "$R" -c user.name=t -c user.email=t@invalid commit-tree "$tree" -p "$1" ${4:+-p "$4"} -m "on $1: $2"
}
stub() { # NAME BODY — a land-shard stand-in; $2 is X
  printf '#!/bin/sh\nR=%s\n%s\n' "$R" "$2" > "$SCR/$1.sh"; chmod +x "$SCR/$1.sh"
}
# the stubs see commit_on through a sourced copy
sed -n '/^commit_on()/,/^}/p' "$0" > "$SCR/lib.sh"
stub green 'echo "LAND-SHARD GREEN $2"'
stub red 'echo "LAND-SHARD RED investigation-records — a judgement, not formatting"; exit 1'
stub fix-ok  "SCR=$SCR; . $SCR/lib.sh; c=\$(commit_on \"\$2\" CLAUDE.md regenerated); echo \"LAND-SHARD GREEN \$c\""
stub fix-bad "SCR=$SCR; . $SCR/lib.sh; c=\$(commit_on \"\$2\" src.txt changed); echo \"LAND-SHARD GREEN \$c\""
stub fix-two "SCR=$SCR; . $SCR/lib.sh; c=\$(commit_on \"\$2\" docs/view/a.md one); c=\$(commit_on \"\$c\" CLAUDE.md two); echo \"LAND-SHARD GREEN \$c\""
stub silent 'echo "ran, said nothing"'
# THE RETIRE's stand-ins (internal record of 2026-12-19): tools/remote-gate.sh retire, called by a
# landing that landed; $1 is retire, $2 the name. One records, one refuses.
stub retire-rec "echo \"\$*\" >> $SCR/retire.calls; echo \"retired: \$2 (stub)\""
stub retire-refuses "echo \"\$*\" >> $SCR/retire.calls; echo \"retire refused: \$2 on stub: RUNNING — nothing removed\"; exit 2"
: > "$SCR/retire.calls"
# the targeted re-gate's stand-ins (tools/land-regate.sh): $2 is X, $3 the labels
stub regate-green 'echo "targeted re-gate: $3 GREEN on $2 in 1 s"; echo "LAND-REGATE GREEN $2 $3"; echo "logs: /kept" >&2'
stub regate-red 'echo "LAND-REGATE RED STATUS RED on $2 for $3"; exit 1'

pass=0 fail=0 n=0
row() { # NAME SHA STATUS — a ledger row as tools/play-worktree.sh writes it (nine-character sha)
  printf 'd\th\tc\ts\t%s\t%s\t1\t1\t16\t0\t1\t0\t0\t%s\t0\tyes\t\t\t\t\t\n' "$1" "$(git -C "$R" rev-parse --short=9 "$2")" "$3" >> "$LEDGER"
}
# CELL NAME X SHARD EXPECT-EXIT EXPECT-LINE-PREFIX [EXPECTED-MAIN]: land play/NAME
# (tip X) onto landtest = EXPECTED-MAIN (default B), the gate
# CELL_GATE (default NAME)
cell() {
  git -C "$R" update-ref "refs/heads/play/$1" "$2"
  E=${6:-$B}; git -C "$R" update-ref refs/heads/landtest "$E"
  t0=$(date +%s%N)
  # the batch's event log directory; CELL_FRESH (an instrument's): one per cell
  cev=$SCR/landing-events; [ -z "${CELL_FRESH:-}" ] || cev=$SCR/events-$t0
  out=$(cd "$R" && LAND_REF=refs/heads/landtest PLAY_LEDGER=$LEDGER LAND_SHARD=$SCR/$3.sh \
        LAND_MACHINE=${CELL_MACHINE:-off} LAND_MACHINE_ROOT=${CELL_MACHINE_ROOT:-$TREE} \
        WORKER_EVENTS=${CELL_WORKERS:-off} WORKER_EVENTS_DIR=$SCR/worker-events WORKER_MACHINE_ROOT=$TREE \
        LAND_EVENTS=$cev \
        LAND_REGATE=$SCR/${CELL_REGATE:-regate-green}.sh \
        LAND_RETIRE=$SCR/${CELL_RETIRE:-retire-rec}.sh \
        LAND_JUDGE_ROOT=${CELL_JUDGE:-$TREE} env ${CELL_DEFAULT:+-u LAND_MACHINE} sh tools/land.sh "$1" "$E" "land-cells" "${CELL_GATE:-$1}" 2>&1); rc=$?
  # CELL_DUMP (internal record of 2026-12-16's H2 instrument): every cell's whole output, its exit
  # and its milliseconds, appended to that file
  [ -z "${CELL_DUMP:-}" ] \
    || printf '=== %s exit %s ms %s\n%s\n' "$1" "$rc" "$(( ($(date +%s%N) - t0) / 1000000 ))" "$out" >> "$CELL_DUMP"
  now=$(git -C "$R" rev-parse refs/heads/landtest)
  last=$(printf '%s\n' "$out" | grep -E '^(LANDED|REFUSE|MOVED|FAILED|WAIT)' | tail -1)
  moved=no; [ "$now" != "$E" ] && moved=yes
  want=no; [ "$4" = 0 ] && want=yes
  # CELL_SAYS: a line the output must also hold (the targeted re-gate's)
  says=yes; [ -z "${CELL_SAYS:-}" ] || printf '%s\n' "$out" | grep -qF -- "$CELL_SAYS" || says=no
  if [ "$rc" = "$4" ] && [ $moved = $want ] && [ $says = yes ] && case "$last" in ("$5"*) true;; (*) false;; esac; then
    pass=$((pass + 1)); echo "LANDCELL ok $1: exit $rc — $last"
  else
    fail=$((fail + 1)); echo "LANDCELL FAIL $1: exit $rc (expected $4 and \`$5…'), landtest moved: $moved"
    printf '%s\n' "$out" | sed 's/^/    /'
  fi
  # the acceptance line, when there is one, for the reader of the cells
  printf '%s\n' "$out" | grep -E '^(gate .* accepted for |targeted re-gate|  )' | sed 's/^/    /'
}

# ---- the six landing paths of internal record of 2026-11-18: a row for X itself ----
for case in green red fix-ok fix-bad fix-two silent; do
  n=$((n + 1))
  X=$(commit_on "$B" "feat$n.txt" "$case"); row "feat$n" "$X" GREEN
  case $case in
    green|fix-ok) cell "feat$n" "$X" "$case" 0 LANDED;;
    *) cell "feat$n" "$X" "$case" 2 REFUSE;;
  esac
done

# ---- THE RETIRE (internal record of 2026-12-19): a landing that landed retires its gate ----
# (the rows' host column is `h', not this host: a gate host's gate)
calls=$(cat "$SCR/retire.calls")
rcell() { # NAME OK DETAIL
  if [ "$2" = yes ]; then pass=$((pass + 1)); echo "LANDCELL ok $1"
  else fail=$((fail + 1)); echo "LANDCELL FAIL $1: $3"; fi
}
ok=yes
for f in feat1 feat3; do printf '%s\n' "$calls" | grep -q "^retire $f --reason land.sh: $f landed as " || ok=no; done
for f in feat2 feat4 feat5 feat6; do printf '%s\n' "$calls" | grep -q "^retire $f " && ok=no; done
rcell "retire: each landing that landed retires its gate, by name; a refused one does not" $ok "$calls"
n=$((n + 1)); X=$(commit_on "$B" "feat$n.txt" refuses); row "feat$n" "$X" GREEN
CELL_RETIRE=retire-refuses CELL_SAYS="retire refused: feat$n"; cell "feat$n" "$X" green 0 LANDED; CELL_RETIRE= CELL_SAYS=
n=$((n + 1)); X=$(commit_on "$B" "feat$n.txt" here)
printf 'd\t%s\tc\ts\t%s\t%s\t1\t1\t16\t0\t1\t0\t0\tGREEN\t0\tyes\t\t\t\t\t\n' "$(hostname -s)" "feat$n" "$(git -C "$R" rev-parse --short=9 "$X")" >> "$LEDGER"
: > "$SCR/retire.calls"; CELL_SAYS="retire: gate feat$n ran on this host"; cell "feat$n" "$X" green 0 LANDED; CELL_SAYS=
ok=no; [ ! -s "$SCR/retire.calls" ] && ok=yes
rcell "retire: a gate that ran on this host is a worker's worktree, not retired" $ok "$(cat "$SCR/retire.calls")"

# ---- the gate-inert rule: a GREEN qt3=yes row for G, none for X ----
lisp() { printf '%s\n' '(in-package #:cl-user)' '' "$1" '(defun f (x)' "  \"$2\"" "  $3)"; }
sect=$(printf '\302\247')
G=$(commit_on "$B" src/a.lisp "$(lisp ';; one' 'Add one.' '(+ x 1)')"); row inert "$G" GREEN
CELL_GATE=inert
# accepted: a file only land-time suites read; a non-Lisp file under formal/;
# a Lisp comment reworded (no marker a blocking suite reads)
X=$(commit_on "$G" NOTICE 'a notice, corrected')
cell notice "$X" green 0 LANDED
X=$(commit_on "$G" formal/acl2/notes.txt 'a proof note')
cell formal "$X" green 0 LANDED
X=$(commit_on "$G" src/a.lisp "$(lisp ';; one, said again in other words' 'Add one.' '(+ x 1)')")
cell comment-only "$X" green 0 LANDED
# an ordinary parenthetical in a comment (internal record of 2026-12-15: no scanner matches it;
# internal record of 2026-12-15's clause refused it as code-shaped)
X=$(commit_on "$G" src/a.lisp "$(lisp ';; one, see (defun g) and (the caller)' 'Add one.' '(+ x 1)')")
cell comment-paren "$X" green 0 LANDED
# THE TARGETED RE-GATE (internal record of 2026-12-15): README.md and a record are read by
# blocking suites, and are in data/gate-readers.sexp's classes: landed when
# the mapped suites are GREEN on X (the runner a stub here), naming them
CELL_SAYS="1 by targeted re-gate ("
X=$(commit_on "$G" README.md 'a marker')
cell readme "$X" green 0 LANDED
X=$(commit_on "$G" docs/investigations/plan-9999-x.xml '<record/>')
cell record "$X" green 0 LANDED
CELL_SAYS=
# ...refused when a mapped suite is RED on X
# A BLOCKING SUITE THE MAP NEVER TRACED (internal record of 2026-12-16): safe, not refused — the
# judge root a copy of the tree's map, evidence and shard table with a
# planted suite in a blocking block; README.md lands, the planted suite run
# with README.md's own, and an `untraced:' line names it
J=$SCR/judge; mkdir -p "$J/tools" "$J/data"
cp "$TREE/tools/gate-readers.lisp" "$J/tools/"
cp "$TREE/data/gate-readers.sexp" "$TREE/data/gate-readers-evidence.sexp" "$J/data/"
sed 's/^ (("core-test"$/ (("core-test" "planted-untraced"/' "$TREE/data/gate-shards.sexp" > "$J/data/gate-shards.sexp"
CELL_JUDGE=$J
CELL_SAYS="untraced: planted-untraced: blocking suite the readers map never traced"
X=$(commit_on "$G" README.md 'a marker, untraced')
cell readme-untraced-named "$X" green 0 LANDED
CELL_SAYS="targeted re-gate: dependency-pins,planted-untraced,release-scorecard,spec-links GREEN"
X=$(commit_on "$G" README.md 'a marker, untraced, again')
cell readme-untraced-runs "$X" green 0 LANDED
CELL_SAYS=
X=$(commit_on "$G" src.txt 'changed, untraced')
cell not-listed-untraced "$X" green 2 "REFUSE: gate inert @"
CELL_JUDGE=
CELL_REGATE=regate-red
X=$(commit_on "$G" README.md 'a marker, again')
cell readme-red "$X" green 2 "REFUSE: the targeted re-gate is not GREEN"
CELL_REGATE=
# ...and a mapped file deleted, or a file in no class: a full gate
GD=$(commit_on "$G" README.md 'a readme'); row readmebase "$GD" GREEN
X=$(commit_on "$GD" README.md -)
CELL_GATE=readmebase; cell readme-deleted "$X" green 2 "REFUSE: gate readmebase @"; CELL_GATE=inert
X=$(commit_on "$G" src.txt 'changed')
cell not-listed "$X" green 2 "REFUSE: gate inert @"
# ...and an unmapped path beside a mapped one: refused before anything runs
X=$(commit_on "$G" README.md 'a marker, third')
X=$(commit_on "$X" src.txt 'changed too')
CELL_REGATE=regate-red
cell mapped-and-not "$X" green 2 "REFUSE: gate inert @"
CELL_REGATE=
# refused: a comment a blocking suite reads — a section sign; each shape a
# raw-line scanner matches in comment text; the line above a section sign
X=$(commit_on "$G" src/a.lisp "$(lisp ";; one, XPath ${sect}2.1" 'Add one.' '(+ x 1)')")
cell comment-cites "$X" green 2 "REFUSE: gate inert @"
k=0
for shape in '(in-package #:other)' '(error () nil)' '(ignore-errors (f))' 'ql:quickload it' \
             'see (sb-int:encapsulate (quote f))' '(:local-nicknames (#:a #:b))' 'W3C test-1' '@grammar/xpath' \
             'the xfc prefix' 'not html5-parser:parse here' 'was (eval-error "XPTY0004")' '(sb-unicode:uppercase s)'; do
  k=$((k + 1))
  X=$(commit_on "$G" src/a.lisp "$(lisp ";; one, $shape" 'Add one.' '(+ x 1)')")
  cell "comment-shape-$k" "$X" green 2 "REFUSE: gate inert @"
done
X=$(commit_on "$G" src/a.lisp "$(printf '%s\n' '(in-package #:cl-user)' '' ';; per XPath 3.1' ";; ${sect}2.1 one" '(defun f (x)' '  "Add one."' '  (+ x 1))')"); row inert-sect "$X" GREEN
Y=$(commit_on "$X" src/a.lisp "$(printf '%s\n' '(in-package #:cl-user)' '' ';; per XQuery 3.1' ";; ${sect}2.1 one" '(defun f (x)' '  "Add one."' '  (+ x 1))')")
CELL_GATE=inert-sect; cell comment-above-section "$Y" green 2 "REFUSE: gate inert-sect @"; CELL_GATE=inert
# a comment holding a phrase dynamic-evaluation-guard requires in that file's
# text (its docstring echoes), dropped
GP=$(commit_on "$G" src/fn/context.lisp "$(printf '%s\n' '(in-package #:cl-user)' ';; the capabilities and configuration of the processor' '(defun g () 1)')"); row echo "$GP" GREEN
X=$(commit_on "$GP" src/fn/context.lisp "$(printf '%s\n' '(in-package #:cl-user)' ';; what the processor can do' '(defun g () 1)')")
CELL_GATE=echo; cell comment-echo-phrase "$X" green 2 "REFUSE: gate echo @"; CELL_GATE=inert
X=$(commit_on "$G" src/a.lisp "$(lisp ';; one' 'Add one.' '(+ x 2)')")
cell one-token "$X" green 2 "REFUSE: gate inert @"
X=$(commit_on "$G" src/a.lisp "$(lisp ';; one' 'Add one to X.' '(+ x 1)')")
cell docstring "$X" green 2 "REFUSE: gate inert @"
X=$(commit_on "$G" src/a.lisp -)
cell deleted "$X" green 2 "REFUSE: gate inert @"
# the shard runs on X, always: accepted by the rule, refused by the shard
X=$(commit_on "$G" NOTICE 'a notice, again')
cell shard-red "$X" red 2 "REFUSE: the land-time shard"

CELL_GATE=
# G not an ancestor of X: a sibling on B
S=$(commit_on "$B" src/a.lisp "$(lisp ';; sibling' 'Add one.' '(+ x 1)')"); row sibling "$S" GREEN
X=$(commit_on "$B" NOTICE 'a notice')
cell sibling "$X" green 2 "REFUSE: no ledger row"
# G's row RED
GR=$(commit_on "$B" src/a.lisp "$(lisp ';; red' 'Add one.' '(+ x 1)')"); row redrow "$GR" RED
X=$(commit_on "$GR" NOTICE 'a notice')
cell redrow "$X" green 2 "REFUSE: gate redrow @"
# G..X merges a branch whose change is code: NOTICE on G's line, the code on
# a side branch from G, X their merge (both changes in X's tree)
GM=$(commit_on "$B" src/b.lisp '(defun g () 1)'); row merge "$GM" GREEN
D=$(commit_on "$GM" NOTICE 'a notice')
SIDE=$(commit_on "$GM" src/c.lisp '(defun h () 2)')
T=$(commit_on "$D" src/c.lisp '(defun h () 2)')
X=$(git -C "$R" -c user.name=t -c user.email=t@invalid commit-tree "$(git -C "$R" rev-parse "$T^{tree}")" -p "$D" -p "$SIDE" -m merge)
cell merge "$X" green 2 "REFUSE: gate merge @"
# ...and the same merge, the side branch a formal/ note only: landed
SIDE=$(commit_on "$GM" formal/note.txt 'a note')
T=$(commit_on "$D" formal/note.txt 'a note')
X=$(git -C "$R" -c user.name=t -c user.email=t@invalid commit-tree "$(git -C "$R" rev-parse "$T^{tree}")" -p "$D" -p "$SIDE" -m merge)
cell merge "$X" green 0 LANDED
# EXPECTED-MAIN not an ancestor of G: main moved past B, X merges it into G
GE=$(commit_on "$B" src/d.lisp '(defun k () 3)'); row mainmoved "$GE" GREEN
M2=$(commit_on "$B" NOTICE 'main moved')
T=$(commit_on "$GE" NOTICE 'main moved')
X=$(git -C "$R" -c user.name=t -c user.email=t@invalid commit-tree "$(git -C "$R" rev-parse "$T^{tree}")" -p "$GE" -p "$M2" -m "merge main")
cell mainmoved "$X" green 2 "REFUSE: no ledger row" "$M2"

# ---- THE LANDING MACHINE (internal record of 2026-12-16): LAND_MACHINE=on ----
# The batch's events are stream landing/BATCH of the store
# $SCR/landing-events/landings.xent (beside the private ledger; internal record of 2026-12-18);
# the machine is asked about them through itself (MQ), never read as text. The same landing with the machine off and on prints the same lines
# (the lease's seconds aside); a batch that went round twice says so; a
# landed batch is not landed again; a machine that does not answer refuses.
mq() { (cd "$TREE" && CL_SOURCE_REGISTRY="$TREE//:${CL_SOURCE_REGISTRY:-}" sbcl --dynamic-space-size 2048 \
          --non-interactive --load tools/landing-machine.lisp --eval '(landing-machine:main)' \
          --end-toplevel-options "$@" < /dev/null 2>&1 | grep -a '^LANDING-MACHINE ' | tail -1); }
mcell() { # NAME GOT WANT — GOT holds WANT
  case "$2" in (*"$3"*) pass=$((pass + 1)); echo "LANDCELL ok $1: $3";;
    (*) fail=$((fail + 1)); echo "LANDCELL FAIL $1: wanted \`$3', got \`$2'";; esac
}
same_lines() { printf '%s\n' "$1" | sed 's/lease held [0-9]* s/lease held N s/'; }
EV=$SCR/landing-events
X=$(commit_on "$B" mfeat.txt 'machine'); row mgreen "$X" GREEN
CELL_MACHINE=off; CELL_FRESH=
cell mgreen "$X" green 0 LANDED; off_out=$out
CELL_MACHINE=on
cell mgreen "$X" green 0 LANDED
mcell machine-same-output "$( [ "$(same_lines "$off_out")" = "$(same_lines "$out")" ] && echo same || printf 'differs:\n%s\n---\n%s' "$off_out" "$out")" same
mcell machine-green-landed "$(mq state "$EV" mgreen)" "STATE landed (4 events, 1 round)"
mcell machine-green-measured "$(mq measure "$EV" mgreen)" "rounds=1 events=4 landed=yes"
# no landing twice: the batch is landed, merge is not allowed there
cell mgreen "$X" green 2 "REFUSE: the landing machine does not allow merge for mgreen: REFUSED merge in landed"
# a batch that goes round again: the shard RED, then a new X GREEN
X=$(commit_on "$B" mround.txt 'one'); row mround "$X" GREEN
cell mround "$X" red 2 "REFUSE: the land-time shard is not GREEN"
mcell machine-red-refused "$(mq state "$EV" mround)" "STATE refused (3 events, 1 round)"
X=$(commit_on "$X" mround.txt 'two'); row mround "$X" GREEN
cell mround "$X" green 0 LANDED
mcell machine-round-two "$(mq measure "$EV" mround)" "rounds=2 events=7 landed=yes"
mcell machine-round-refusal "$(mq measure "$EV" mround)" "refusals: gated:refuse.shard-red"
# the gate's row RED: refused in merged, its row the evidence
X=$(commit_on "$B" mred.txt 'red'); row mred "$X" RED
cell mred "$X" green 2 "REFUSE: gate mred @"
mcell machine-gate-red "$(mq measure "$EV" mred)" "refusals: merged:refuse.gate-red"
# the batch, not the gate (internal record of 2026-12-18 H6): gate i977-g2 lands batch i977's
# stream, and the gate's name finds it too
X=$(commit_on "$B" mgate.txt 'gate'); row i977-g2 "$X" GREEN
CELL_GATE=i977-g2
cell i977 "$X" green 0 LANDED
CELL_GATE=
mcell machine-batch-not-gate "$(mq state "$EV" i977)" "STATE landed (4 events, 1 round)"
mcell machine-gate-names-batch "$(mq measure "$EV" i977-g2)" "rounds=1 events=4 landed=yes"
# the bootstrap (internal record of 2026-12-17 S0): no tools/landing-machine.lisp on main — refused,
# nothing moves, and said as such, not as "no answer"
CELL_MACHINE_ROOT=$SCR
X=$(commit_on "$B" mnone.txt 'none'); row mnone "$X" GREEN
CELL_SAYS="landing machine not on main yet"
cell mnone "$X" green 2 "REFUSE: the landing machine does not allow merge for mnone"
# a machine that is there but does not answer: refused as no answer
mkdir -p "$SCR/mute/tools"; echo '(sb-ext:exit :code 1)' > "$SCR/mute/tools/landing-machine.lisp"
CELL_MACHINE_ROOT=$SCR/mute
X=$(commit_on "$B" mmute.txt 'mute'); row mmute "$X" GREEN
CELL_SAYS="no answer from tools/landing-machine.lisp"
cell mmute "$X" green 2 "REFUSE: the landing machine does not allow merge for mmute"
CELL_SAYS=; CELL_MACHINE_ROOT=; CELL_MACHINE=
# THE DEFAULT (internal record of 2026-12-17 S9): LAND_MACHINE unset is on (the cell removes it
# from the environment: CELL_DEFAULT); LAND_MACHINE=off is the named
# downgrade, no log; the bootstrap under the default refuses saying so.
X=$(commit_on "$B" mdefault.txt 'default'); row mdefault "$X" GREEN
CELL_DEFAULT=yes
cell mdefault "$X" green 0 LANDED
mcell machine-default-on "$(mq state "$EV" mdefault)" "STATE landed (4 events, 1 round)"
CELL_MACHINE_ROOT=$SCR
X=$(commit_on "$B" mboot.txt 'bootstrap'); row mboot "$X" GREEN
CELL_SAYS="land this batch with LAND_MACHINE=off"
cell mboot "$X" green 2 "REFUSE: the landing machine does not allow merge for mboot"
CELL_SAYS=; CELL_MACHINE_ROOT=; CELL_DEFAULT=
CELL_MACHINE=off
cell mboot "$X" green 0 LANDED
mcell machine-off-downgrade "$(mq state "$EV" mboot)" "STATE building (0 events, 0 rounds)"
CELL_MACHINE=

# ---- THE WORKERS' LIFECYCLE (internal record of 2026-12-17 S6): WORKER_EVENTS on ----
# A worker's branch merged into a batch: landing the batch takes the worker
# merge then land; a batch refused takes it merge then refuse.WHY. The
# worker store is $SCR/worker-events; the machine is asked through itself.
if [ -f "$TREE/tools/worker-machine.lisp" ]; then
  WE=$SCR/worker-events
  wev() { WORKER_MACHINE_ROOT=$TREE WORKER_EVENTS_DIR=$WE WORKER_EVENTS=on sh "$TREE/tools/worker-events.sh" "$@" >/dev/null || true; }
  wq() { (cd "$TREE" && CL_SOURCE_REGISTRY="$TREE//:${CL_SOURCE_REGISTRY:-}" sbcl --dynamic-space-size 1024 \
            --non-interactive --load tools/worker-machine.lisp --eval '(worker-machine:main)' \
            --end-toplevel-options "$@" < /dev/null 2>&1 | grep -a '^WORKER-MACHINE ' | tail -1); }
  reported() { # NAME TIP — a worker launched, gated GREEN and reported at TIP
    git -C "$R" update-ref "refs/heads/play/$1" "$2"
    wev "$1" launch; wev "$1" gate.run "sha=$2"; wev "$1" gate.green "sha=$2" full=yes pinned=yes
    wev "$1" report "repo=$R" "base=$B" "tip=$2"
  }
  W=$(commit_on "$B" wone.txt 'worker one'); reported wone "$W"
  mcell worker-reported "$(wq state "$WE" wone)" "STATE wone reported (4 events)"
  X=$(commit_on "$B" wbatch.txt 'batch' "$W"); row wbatch "$X" GREEN
  CELL_WORKERS=on
  cell wbatch "$X" green 0 LANDED
  mcell worker-landed "$(wq state "$WE" wone)" "STATE wone landed (6 events)"
  mcell worker-batch-not-a-worker "$(wq state "$WE" wbatch)" "STATE wbatch proposed (0 events)"
  W=$(commit_on "$B" wtwo.txt 'worker two'); reported wtwo "$W"
  X=$(commit_on "$B" wbatch2.txt 'batch' "$W"); row wbatch2 "$X" GREEN
  cell wbatch2 "$X" red 2 "REFUSE: the land-time shard is not GREEN"
  mcell worker-refused "$(wq state "$WE" wtwo)" "STATE wtwo refused (6 events)"
  CELL_WORKERS=
  # `report' by a command of its own (internal record of 2026-12-18 S2): play-worktree.sh report
  # NAME sends the WORKTREE's repo, base and tip, wherever it is run from —
  # here from the scratch repository's own checkout, whose diff is empty, so
  # GUARDED for the suite worker can only come from the worktree's diff
  PR=$SCR/play; mkdir -p "$PR/.state"
  pw() { (cd "$R" && PLAY_ROOT=$PR PLAY_PRIMARY=$R WORKER_BASE=$B WORKER_MACHINE_ROOT=$TREE WORKER_EVENTS_DIR=$WE \
            WORKER_EVENTS=on sh "$TREE/tools/play-worktree.sh" "$@" 2>&1 | tail -1); }
  git -C "$R" worktree add -q --detach "$PR/wdocs" "$(commit_on "$B" docs/a.md 'a document')"
  git -C "$R" worktree add -q --detach "$PR/wsuite" "$(commit_on "$B" test/a-tests.lisp '(a suite)')"
  for w in wdocs wsuite; do wev "$w" launch; wev "$w" work; done
  mcell report-command-taken "$(pw report wdocs)" "WORKER-MACHINE TAKEN report working -> reported (worker wdocs"
  mcell report-command-worktree-diff "$(pw report wsuite)" "WORKER-MACHINE GUARDED report in working: the diff"
  mcell report-command-state "$(wq state "$WE" wsuite)" "STATE wsuite working (3 events)"
  # batch worktrees are not workers (internal record of 2026-12-18 S3): `new --no-worker' lists
  # the name beside the store, and nothing is asked or written for it —
  # launch, a gate, mark harvested, rm, a landing after it is gone; a worktree
  # made without the flag is a worker, and so is the name made again without it
  mkdir -p "$R/specs"; echo '<x/>' > "$R/specs/x.xhtml"; echo 'specs/' >> "$R/.git/info/exclude"
  asked() { n=$(grep -c "	$1	" "$WE/worker-events.log" 2>/dev/null) || true; echo "asked ${n:-0}"; }
  pw new wbatch9 "$B" --no-worker >/dev/null
  wev wbatch9 gate.run "sha=$B"
  pw mark wbatch9 harvested >/dev/null
  pw rm wbatch9 --drop-branch >/dev/null
  wev wbatch9 land "x=$B"
  mcell no-worker-nothing-written "$(wq state "$WE" wbatch9)" "STATE wbatch9 proposed (0 events)"
  mcell no-worker-nothing-asked "$(asked wbatch9)" "asked 0"
  pw new wplain "$B" >/dev/null
  mcell worker-without-the-flag "$(wq state "$WE" wplain)" "STATE wplain launched (1 event)"
  pw new wbatch9 "$B" >/dev/null
  mcell no-worker-name-made-again "$(wq state "$WE" wbatch9)" "STATE wbatch9 launched (1 event)"
fi

# THE RETIRE's own cells (internal record of 2026-12-19): the check a gate host runs, here
# against a throwaway root (tools/retire-cells.sh), each a LANDCELL
if [ -f "$TREE/tools/retire-cells.sh" ]; then
  rc_out=$(sh "$TREE/tools/retire-cells.sh" 2>&1); rc_rc=$?
  printf '%s\n' "$rc_out" | sed -n 's/^RETIRECELL ok /LANDCELL ok retire-cells: /p'
  printf '%s\n' "$rc_out" | sed -n 's/^RETIRECELL FAIL /LANDCELL FAIL retire-cells: /p'
  pass=$((pass + $(printf '%s\n' "$rc_out" | grep -c '^RETIRECELL ok ')))
  fail=$((fail + $(printf '%s\n' "$rc_out" | grep -c '^RETIRECELL FAIL ')))
  [ "$rc_rc" = 0 ] || { fail=$((fail + 1)); echo "LANDCELL FAIL retire-cells: exit $rc_rc"; printf '%s\n' "$rc_out" | tail -3 | sed 's/^/    /'; }
fi
echo "LAND-CELLS pass $pass fail $fail"
[ "$fail" = 0 ]

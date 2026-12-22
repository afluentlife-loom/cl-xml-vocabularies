#!/bin/sh
# tools/remote-gate.sh — run the gate on another machine: the AI session stays
# here, the SBCL heap and CPU go there.
#
#   tools/remote-gate.sh sync                     # ship the dependency closure + ignored inputs
#   tools/remote-gate.sh run    NAME [REF] [KEYS...]  # push REF, start the gate there, detached
#   tools/remote-gate.sh status NAME              # summary so far
#   tools/remote-gate.sh wait   NAME [--keep]     # block until done; print summary; fetch the log;
#                                                 #   then RETIRE it (GATE_RETIRE=off or --keep: not)
#   tools/remote-gate.sh retire NAME [--reason T] # finished, fetched, clean: worktree goes, state stays
#   tools/remote-gate.sh prune  [--apply] [--older-than H] [--match GLOB]  # retire the leftovers;
#                                                 #   a dry run unless --apply (THE RETIRE)
#   tools/remote-gate.sh sbcl   NAME [REF] -- ARGS  # pinned cold sbcl there, in the foreground
#   tools/remote-gate.sh rm     NAME [--keep-state] [--force --reason T]  # through the register THERE
#   tools/remote-gate.sh mark   NAME STATUS [--dependents A,B] [--note T]  # the register there
#   tools/remote-gate.sh ls | register [-h]       # the remote's worktrees / its register
#   tools/remote-gate.sh closure                  # the dependency closure, one directory per line
#   tools/remote-gate.sh heads  OUT < DIRS         # each checkout's commit, as sync writes it beside the mirror
#   tools/remote-gate.sh deps-check              # does the mirror there match this machine? (run/sbcl ask first)
#
#   KEYS go to run-all, e.g.  run my-arc HEAD :include-qt3 t
#   The LAND-TIME shard (internal record of 2026-11-18, decision of 2026-11-18) is   run NAME REF :shard :land.process
#   — what tools/land-shard.sh runs here with LAND_SHARD_HOST set (verify only);
#   a blocking gate (no :shard) leaves those suites unrun and out of TOTAL.
#
# THE HOST IS CONFIGURATION, not code: GATE_HOST (required), GATE_PORT
# (default 22), GATE_ROOT (the remote's gate root, default play/remote-gate)
# and GATE_REMOTE_PRIMARY (the remote's checkout, default $GATE_ROOT/primary),
# from the environment or from the uncommitted file $GATE_CONF (default
# ${XDG_CONFIG_HOME:-~/.config}/cl-xml-vocabularies/remote-gate.conf, sourced
# as sh; tools/remote-gate.conf.example). The environment wins. A RELATIVE
# root or primary is relative to the remote's home, and both are resolved to
# truenames there once per command — nothing assumes the remote's user, home
# or path layout equals this machine's.
#
# A LINUX REMOTE (2026-10-07: WSL2 Ubuntu, `GATE_HOST=<its LAN address>
# GATE_PORT=2222'). It first ran under a rule that the remote checkout sat at
# the same absolute path as this one, held by a hand-made symlink there,
# `/Users -> /home'; the rule is gone (2026-10-08). SBCL is the remote's
# ~/.local/bin/sbcl (built
# from the same release as here, --fancy), first on REMOTE_ENV's PATH. There
# is no caffeinate, so the gate runs unwrapped — keeping Windows awake is the
# host's job; no Postgres.app, so pg-collation-oracle skips; SaxonC's
# dylibs are macOS builds, so the Saxon oracle cannot load. A Linux gate is
# a gate of the SAME commit on another platform, not a substitute for this
# one until its per-suite diff against a gate here has been read.
#
# SHIP THE CLOSURE, NOT THE RECIPE. Measured 2026-09-30: the gate's 61
# dependency directories resolve here from FOUR sources — ultralisp, the
# quicklisp dist, seven local-projects repos, and ~35 systems (alexandria,
# cl-ppcre, trivia, cffi …) from the qlot snapshot under local-projects/lem/
# .qlot, which Quicklisp's recursive local-projects scan indexes and which
# beats the dists. Nothing declares that set; reproducing it by updating the
# other machine's dists would reproduce a different accident. So `sync`
# rsyncs exactly the directories ASDF resolves HERE to $RROOT/deps/home/<path
# under this home> (or deps/abs/<path> for one outside it) — never this
# machine's user or home spelled into the remote's layout — and writes a
# source-registry naming them into a PRIVATE
# XDG_CONFIG_HOME, used only by gate runs — the remote's own Lisp setup is
# untouched. After the run, DEPS lists any system that still resolved
# outside that closure (a runtime-loaded system the closure walk missed, or
# a fallback to the remote's own dists). Re-run `sync` after any dependency
# change here; it is an rsync, so a no-op costs seconds.
#
# THE RUN is tools/play-worktree.sh on the remote (shipped by `sync`): a
# worktree outside ~/quicklisp, PIN-asserted, leak-checked, under caffeinate
# so the remote does not sleep mid-gate, and detached so a dropped ssh does
# not kill it.
#
# THE REGISTER THERE (internal record of 2026-12-08, decision of 2026-12-08). The shipped play-worktree.sh
# runs with PLAY_ROOT=$RROOT/wt, so its register is $RROOT/wt/.state/REGISTER
# (play-worktree.sh, THE REGISTER: same format, same refusals). `run' and
# `sbcl' register the worktree they make (owner PLAY_OWNER or this session,
# plan PLAY_PLAN); `rm' is that host's play-worktree.sh rm, so it refuses
# there what the register there protects, and the pushed ref is deleted only
# when the remote rm succeeded; a remote whose shipped script predates the
# register is refused (sync first). `mark', `ls' and `register' reach it.
# THE HOST-LOCAL LAYOUT (Intel, the x86-64 Linux machine; no tool creates the last line):
#   ~/play/remote-gate/primary           the remote primary, pushed to
#   ~/play/remote-gate/wt/NAME           a worktree; wt/.state/NAME its STATE,
#                                        deleted with it by rm
#   ~/play/remote-gate/wt/.state/REGISTER  the register: one row per NAME,
#                                        for the worktree AND for the next line
#   ~/play/remote-gate/state/NAME        HAND-MADE by the orchestrator (BRIEF.md,
#                                        the worker's fasl/, plants); never
#                                        deleted by a tool. Give its NAME a row
#                                        (`mark NAME active'), and remove it by
#                                        hand only when the row says harvested.
set -eu
# The PRIMARY is the checkout that owns the repository (the parent of git's
# common dir), not this script's parent: run from a linked worktree (a Claude
# session's .claude/worktrees/<name>) `dirname $0/..` named THAT worktree, so
# `sync` would ship its ignored inputs (none) and push to a repository at its
# path on the remote (2026-10-05, same defect as play-worktree.sh). REFs still
# resolve in the checkout this was run from (INVOKER): HEAD means yours.
INVOKER=$(cd "$(dirname "$0")/.." && pwd -P)
PRIMARY=$(cd "$(dirname "$(git -C "$INVOKER" rev-parse --path-format=absolute --git-common-dir)")" && pwd -P)
HOME_REAL=$(cd "$HOME" && pwd -P)
# Configuration: the environment, then $GATE_CONF for whatever it left unset.
env_host=${GATE_HOST-} env_port=${GATE_PORT-} env_root=${GATE_ROOT-${GATE_REMOTE_ROOT-}} env_rprimary=${GATE_REMOTE_PRIMARY-}
GATE_CONF=${GATE_CONF:-${XDG_CONFIG_HOME:-$HOME/.config}/cl-xml-vocabularies/remote-gate.conf}
# shellcheck disable=SC1090
[ -f "$GATE_CONF" ] && . "$GATE_CONF"
HOST=${env_host:-${GATE_HOST:-}}
PORT=${env_port:-${GATE_PORT:-22}}
ROOT_SPEC=${env_root:-${GATE_ROOT:-play/remote-gate}}
RPRIMARY_SPEC=${env_rprimary:-${GATE_REMOTE_PRIMARY:-$ROOT_SPEC/primary}}
# Every transport follows PORT: rsync reads RSYNC_RSH, git GIT_SSH_COMMAND.
export RSYNC_RSH="ssh -p $PORT -o BatchMode=yes -o ConnectTimeout=10"
export GIT_SSH_COMMAND="ssh -p $PORT -o BatchMode=yes"
LOCAL=${TMPDIR:-/tmp}/remote-gate; mkdir -p "$LOCAL"
# INSTALLED, not mirrored: projects the gate loads at RUNTIME (so the
# closure walk over declared dependencies cannot see them). Each goes to the
# same place RELATIVE TO THE HOME on the remote. saxon-xslt names its SaxonC
# dylibs by absolute path (its own code, not this repository's), so on a
# remote whose home differs it cannot load them — a skip, as for any host
# without SaxonC. Its Saxon-HE/ is a 1.2 GB documentation tree nothing loads.
INSTALLED="$HOME_REAL/quicklisp/local-projects/saxon-xslt"
INSTALLED_EXCLUDES="--exclude Saxon-HE --exclude .DS_Store --exclude *.fasl"
# PINNED, though loaded at run time (decision of 2026-11-10, internal record of 2026-11-09): ai-interact-mcp,
# the MCP server — a dependency of no system here, found by NAME by
# code-dom-lossless's oracle (CLGREP-PACKAGE loads its clgrep file). Unshipped,
# a remote gate found the HOST's own checkout through its Quicklisp, outside
# the closure: DEPS-ESCAPE ai-interact-mcp on every remote row, and an oracle
# whose version was that host's (internal record of 2026-11-09). It is installed as INSTALLED is,
# from THIS machine's checkout (GATE_AIM_DIR, else the running server's
# AI_INTERACT_MCP_ROOT, else ~/quicklisp/local-projects/ai-interact-mcp) — but
# into the MIRROR beside the closure, $RROOT/deps/<path>, not over the host's
# own checkout at the same home-relative path, which may be the host's own
# running server. So it rides the closure's rsync, its registry entry and its
# digest (deps-check); the source registry is asked before Quicklisp's
# local-projects, so the shipped copy is the one a gate finds.
RUNTIME_PINNED=${GATE_AIM_DIR:-${AI_INTERACT_MCP_ROOT:-$HOME_REAL/quicklisp/local-projects/ai-interact-mcp}}
PG_BIN=${GATE_PG_BIN:-/Applications/Postgres.app/Contents/Versions/18/bin}
PG_DATA=${GATE_PG_DATA:-'$HOME/Library/Application Support/Postgres/var-18'}
# THE GATE HOST'S CLOZURE CL: GATE_CCL, the remote's CCL executable (absolute
# there, or relative to the remote's home), reaches the gate as $CCL. A host
# that names its CCL is a CCL gate host: the ccl-smoke, ccl-qt3 and ccl-qt3-full labels then
# FAIL when that CCL is missing, rather than skip. Unset, the labels look in
# ~/play/ccl/1.14/ccl/ and skip by name when no CCL is there.
GATE_CCL=${GATE_CCL:-}

die() { echo "remote-gate: $*" >&2; exit 2; }
usage() { sed -n '5,31p' "$0" | sed 's/^# \{0,1\}//'; exit 2; }
# Keepalives: a FOREGROUND `sbcl' run holds this connection for its whole
# length, and when the local machine slept (2026-10-06) the connection died
# silently and the ssh waited for 5 h 39 min with the remote process long
# gone. Now a dead connection fails in about two minutes.
# A primary `sync' just CREATED has no commit checked out, so no .gitignore,
# so nothing reads as an ignored input and play-worktree.sh refuses it
# (2026-10-07, the first Linux host). Check out the pushed ref there ONCE —
# the inputs are ignored files and stay put. A primary that already has a
# HEAD is never touched. Called after every push, by `run' and `sbcl'.
ensure_primary_checkout() {
  rsh "git -C '$RPRIMARY' rev-parse -q --verify HEAD >/dev/null || \
       { git -C '$RPRIMARY' reset -q --hard 'refs/remote-gate/$1' && echo 'checked out $1 in the new primary'; }"
}
rsh() { ssh -p "$PORT" -o BatchMode=yes -o ConnectTimeout=10 -o ServerAliveInterval=30 -o ServerAliveCountMax=4 "$HOST" "$@"; }
# The remote's home, gate root and primary, as TRUENAMES read THERE: a
# relative spec is relative to the remote's home, and a symlinked spelling
# resolves before anything is compared or written into a registry.
remote() {
  [ -n "$HOST" ] || die "no GATE_HOST — set it in the environment or in $GATE_CONF (example: tools/remote-gate.conf.example)"
  paths=$(rsh "cd && mkdir -p '$ROOT_SPEC' '$RPRIMARY_SPEC' && pwd -P && (cd '$ROOT_SPEC' && pwd -P) && (cd '$RPRIMARY_SPEC' && pwd -P)") ||
    die "cannot resolve the gate root on $HOST:$PORT"
  RHOME=$(printf '%s\n' "$paths" | sed -n 1p)
  RROOT=$(printf '%s\n' "$paths" | sed -n 2p)
  RPRIMARY=$(printf '%s\n' "$paths" | sed -n 3p)
  [ -n "$RPRIMARY" ] || die "could not read the remote paths from $HOST"
  REMOTE_ENV="export PATH=\$HOME/.local/bin:/opt/homebrew/bin:\$PATH PLAY_PRIMARY='$RPRIMARY' PLAY_ROOT='$RROOT/wt' WORKER_EVENTS=off"
}
# Where a directory of THIS machine lives under the remote's deps mirror:
# home/<path under this home>, else abs/<path>.
mirror_rel() { case "$1" in "$HOME_REAL"/*) echo "home/${1#"$HOME_REAL"/}";; *) echo "abs$1";; esac; }

# A WORKER'S LIFECYCLE (internal record of 2026-12-17 S6): run and wait write the worker's
# gate.run and gate.green|gate.red HERE (tools/worker-events.sh); the remote's
# own play-worktree.sh is told WORKER_EVENTS=off, so one worker has one store.
if [ -f "$(dirname "$0")/worker-events.sh" ]; then . "$(dirname "$0")/worker-events.sh"; else worker_event() { :; }; fi
cmd=${1:-}; [ -n "$cmd" ] || usage; shift

closure() {
  # The dependency closure of every cl-xml-vocabularies/* system, as source
  # directories, from .asd files alone. The pin makes the walk start from
  # THIS checkout; the assert refuses if ASDF picked a nested copy.
  # internal record of 2026-11-19: the systems the dependents table smokes are roots too
  # (they load in the gate's children, where no declared dependency of the
  # engine leads), so a remote gate holds the dependents it smokes. The
  # table is a local, untracked file since decision of 2026-11-21 (internal record of 2026-11-22):
  # absent, no dependent is a root, and this says so.
  # internal record of 2026-12-03 named the contrib systems cl-xml-vocabularies-contrib/X in a
  # file of their own, which nothing above loads: it is asked for by name
  # and its systems are roots too, or lwcells, clack and the rest fall out
  # of the mirror's registry (i401's gate: clos-navigator, cold-compile-guard).
  [ -f "$PRIMARY/data/local/dependents-smoke.sexp" ] ||
    echo "remote-gate: no data/local/dependents-smoke.sexp (a local, untracked file): the dependents are not in the closure" >&2
  DEPENDENTS_TABLE="$PRIMARY/data/local/dependents-smoke.sexp" \
  CL_SOURCE_REGISTRY="$PRIMARY//:" sbcl --noinform --non-interactive \
    --eval "(assert (string= (namestring (truename (asdf:system-source-directory \"cl-xml-vocabularies\"))) \"$PRIMARY/\"))" \
    --eval '(let ((seen (make-hash-table :test (quote equal))) (roots nil) (dirs nil)
              (self (namestring (truename (asdf:system-source-directory "cl-xml-vocabularies")))))
          (asdf:find-system "cl-xml-vocabularies-contrib" nil)
          (asdf:map-systems (lambda (s) (let ((n (asdf:component-name s)))
                                          (when (or (eql 0 (search "cl-xml-vocabularies/" n))
                                                    (eql 0 (search "cl-xml-vocabularies-contrib" n)))
                                            (push n roots)))))
          (let ((f (probe-file (uiop:getenv "DEPENDENTS_TABLE"))))
            (when f
              (with-open-file (in f)
                (let ((*read-eval* nil))
                  (dolist (e (getf (read in) :dependents))
                    (dolist (s (cons (getf e :present) (getf e :systems)))
                      (when s (push s roots))))))))
          (labels ((dep (d) (cond ((stringp d) d) ((symbolp d) (string-downcase d))
                                  ((and (consp d) (eq (car d) :feature)) (dep (third d)))
                                  ((and (consp d) (member (car d) (quote (:version :require)))) (dep (second d)))))
                   (walk (n) (unless (or (null n) (gethash n seen))
                               (setf (gethash n seen) t)
                               (let ((s (ignore-errors (asdf:find-system n nil))))
                                 (when s
                                   (let ((d (asdf:system-source-directory s)))
                                     (when d (pushnew (namestring (truename d)) dirs :test (function string=))))
                                   (dolist (x (append (asdf:system-defsystem-depends-on s) (asdf:system-depends-on s)))
                                     (walk (dep x))))))))
            (mapc (function walk) (cons "cl-xml-vocabularies" roots)))
          (dolist (d (sort dirs (function string<)))
            (unless (or (search self d) (search "/lib/sbcl/contrib" d)) (format t "DEP ~a~%" d))))' \
    2>/dev/null | sed -n 's/^DEP //p'
}

state() { echo "$RROOT/wt/.state/$1"; }

# THE REGISTER THERE (see the header): the owner and plan a remote row gets,
# and a refusal when the shipped play-worktree.sh predates the register.
shq() { printf "'%s'" "$(printf '%s' "$1" | sed "s/'/'\\\\''/g")"; }
quote_args() { for a in "$@"; do printf ' %s' "$(shq "$a")"; done; }
reg_owner() { echo "${PLAY_OWNER:-${CLAUDE_SESSION_ID:-$(id -un)@$(hostname -s)}} via remote-gate"; }
reg_env() { printf 'PLAY_OWNER=%s PLAY_PLAN=%s' "$(shq "$(reg_owner)")" "$(shq "${PLAY_PLAN:-}")"; }
need_remote_register() {
  rsh "$REMOTE_ENV; sh '$RROOT/bin/play-worktree.sh' register >/dev/null 2>&1" ||
    die "the play-worktree.sh shipped to $HOST predates the register (plan-0909), so its rm would refuse nothing: ship it first — tools/remote-gate.sh sync"
}

# THE RETIRE (internal record of 2026-12-19, David #69). On 2026-12-18 the Apple M4 Max machine ran low on disk:
# 114 finished gates still had their worktrees (1.0 GB each, plus a 50 MB
# FASL cache), registered active, because retiring one was two commands
# typed by hand after each fetch. A finished gate's STATE (run.out, gate.log,
# gate-results.xml: median 0.5 MB) is the evidence and stays; its WORKTREE is
# read by nothing after `wait' has fetched the log, the results and the
# ledger row (`sbcl NAME', a probe, is the one command that reads it — the
# opt-out is for that). So `wait' retires the gate it fetched, `retire NAME'
# retires one, `prune' the leftovers, and tools/land.sh the gate it landed.
#
# RETIRED = marked harvested and `rm --keep-state --drop-branch' by the
# play-worktree.sh shipped THERE (its register, its history), and the pushed
# ref deleted. Asked first, in ONE remote shell (RETIRE_SH), and REFUSED with
# the reason, nothing removed, unless every one holds:
#   - NAME has a row in the register there, not infrastructure, with no
#     dependents and listed as no one's dependent (rm's own refusals, asked
#     before the mark so a refusal changes nothing);
#   - its run FINISHED: run.out has its EXIT line (no run.out: a probe
#     worktree `sbcl' made, never a gate);
#   - nothing RUNS in it: no process whose command line names the worktree
#     and none whose working directory is inside it;
#   - it is CLEAN: git status, less the linked inputs (play-worktree.sh's
#     own measure) — dirty means someone probed or edited there;
#   - its results were FETCHED here: the `fetched' file `wait' writes in its
#     state there, or (a gate fetched before this) a row of this machine's
#     ledger for NAME from that host at the worktree's commit.
# The check is the CLIENT's (internal record of 2026-12-19 H5): it uses only the shipped
# script's mark and rm, so a host need not be synced to be retired.
# `prune' is a DRY RUN unless --apply; it retires only what finished more
# than --older-than H hours ago (default 24: a gate kept with --keep is
# kept a day for its probe) and matches --match GLOB (default *), and it
# lists the FASL caches whose worktree is gone (removed with --apply when
# they match) — a worktree removed by hand left its cache (2026-12-19: 38 on
# the Apple M4 Max machine, 1.5 GB). A name refused is listed with why, never retired.
RETIRE_SH='
set -u
BIN=$1; mode=$2; shift 2
R=$PLAY_ROOT; RR=$(cd "$R" 2>/dev/null && pwd -P) || RR=$R
REG=$R/.state/REGISTER
CACHE=${XDG_CACHE_HOME:-$HOME/.cache}/common-lisp
now=$(date +%s)
T=$(printf "\t")
mtime() { stat -c %Y "$1" 2>/dev/null || stat -f %m "$1"; }
row_of() { [ -f "$REG" ] && N=$1 awk -F"\t" "NR > 1 && \$1 == ENVIRON[\"N\"]" "$REG" | tail -1; }
say() { printf "%s\t%s\t%s\n" "$1" "$2" "$3"; }
verdict() {
  n=$1; wt=$R/$n; s=$R/.state/$n
  row=$(row_of "$n")
  [ -n "$row" ] || { say NO "$n" "not in the register $REG (rm treats it as active)"; return; }
  st=$(printf "%s\n" "$row" | cut -f5)
  [ "$st" != infrastructure ] || { say NO "$n" "registered infrastructure: shared, never retired"; return; }
  dp=$(printf "%s\n" "$row" | cut -f6)
  [ -z "$dp" ] || { say NO "$n" "other names depend on it: $dp"; return; }
  by=$(N=$n awk -F"\t" "NR > 1 { k = split(\$6, d, \",\"); for (i = 1; i <= k; i++) if (d[i] == ENVIRON[\"N\"]) print \$1 }" "$REG" | paste -s -d, -)
  [ -z "$by" ] || { say NO "$n" "listed as a dependent by: $by"; return; }
  [ -d "$wt" ] || { say GONE "$n" "no worktree $wt (retired already, or never made)"; return; }
  [ -f "$s/run.out" ] || { say NO "$n" "no gate run here ($s/run.out absent): a probe worktree made by sbcl"; return; }
  grep -q "^EXIT" "$s/run.out" || { say NO "$n" "RUNNING: $s/run.out has no EXIT line yet"; return; }
  wtr=$(cd "$wt" && pwd -P)
  pids=$(ps axo pid=,command= 2>/dev/null | W=$wtr awk "index(\$0, ENVIRON[\"W\"]) { print \$1 }" | paste -s -d, -)
  if command -v lsof >/dev/null 2>&1; then
    cw=$(lsof -nP -d cwd -Fpn 2>/dev/null | W=$wtr awk "/^p/ { p = substr(\$0, 2) } /^n/ { f = substr(\$0, 2); if (f == ENVIRON[\"W\"] || index(f, ENVIRON[\"W\"] \"/\") == 1) print p }" | paste -s -d, -)
    [ -z "$cw" ] || pids=${pids:+$pids,}$cw
  fi
  [ -z "$pids" ] || { say NO "$n" "RUNNING: process(es) $pids in or naming $wtr"; return; }
  lk=/dev/null; [ -f "$s/linked" ] && lk=$s/linked
  por=$(git -C "$wt" status --porcelain 2>/dev/null) || { say NO "$n" "git status failed in $wt"; return; }
  dirty=$(printf "%s\n" "$por" | sed -n "s/^...//p" | LC_ALL=C grep -v -x -F -f "$lk" || true)
  [ -z "$dirty" ] || { say NO "$n" "DIRTY: $(printf "%s\n" "$dirty" | wc -l | tr -d " ") change(s) in $wt ($(printf "%s\n" "$dirty" | head -3 | paste -s -d, -))"; return; }
  marker=no; [ -f "$s/fetched" ] && marker=yes
  say OK "$n" "$((now - $(mtime "$s/run.out")))$T$(git -C "$wt" rev-parse HEAD)$T$marker$T$st"
}
echo "HOST$T$(hostname -s)"
case "$mode" in
  check) verdict "$1";;
  list)
    [ -f "$REG" ] && awk -F"\t" "NR > 1 { print \$1 }" "$REG" | while IFS= read -r n; do [ -d "$R/$n" ] && verdict "$n"; done
    for d in "$R"/*/; do
      [ -d "$d" ] || continue; n=$(basename "$d")
      [ -n "$(row_of "$n")" ] || say NO "$n" "not in the register $REG (rm treats it as active)"
    done
    for c in "$CACHE"/sbcl-*"$RR"/*/; do
      [ -d "$c" ] || continue; c=${c%/}; n=$(basename "$c")
      [ -e "$R/$n" ] || say CACHE "$n" "$(du -sk "$c" | cut -f1)$T$c"
    done;;
  fetched) [ -d "$R/.state/$1" ] && printf "%s\n" "$2" > "$R/.state/$1/fetched" && say FETCHED "$1" "$R/.state/$1/fetched";;
  apply)
    n=$1; why=$2; v=$(verdict "$n")
    case "$v" in
      OK*) o=$(sh "$BIN" mark "$n" harvested --reason "$why" 2>&1 && sh "$BIN" rm "$n" --keep-state --drop-branch --reason "$why" 2>&1) &&
           say RETIRED "$n" "$R/$n" || say NO "$n" "mark or rm --keep-state failed there: $(printf "%s\n" "$o" | tail -3 | paste -s -d" " -)";;
      *) printf "%s\n" "$v";;
    esac;;
  rmcache)
    n=$1; c=$2
    case "$c" in "$CACHE"/sbcl-*"$RR/$n") ;; *) say NO "$n" "not a FASL cache of $RR: $c"; exit 0;; esac
    [ ! -e "$R/$n" ] || { say NO "$n" "its worktree $R/$n exists: not an orphan"; exit 0; }
    rm -rf "$c" && say UNCACHED "$n" "$c";;
esac
'
retire_sh() { # MODE ARGS... : RETIRE_SH there; its lines on stdout
  rsh "$REMOTE_ENV PLAY_OWNER=$(shq "$(reg_owner)"); sh -s -- '$RROOT/bin/play-worktree.sh'$(quote_args "$@")" <<EOF
$RETIRE_SH
EOF
}
# FETCHED HERE: the marker there, or a ledger row for NAME from that host at
# HEAD (a gate fetched before the marker). Prints how; 1 when neither.
LEDGER=${PLAY_LEDGER:-$HOME/play/gate-ledger.tsv}
fetched_how() { # NAME HEAD MARKER REMOTE-HOSTNAME
  if [ "$3" = yes ]; then echo "the fetched marker there"; return 0; fi
  awk -F'\t' -v n="$1" -v h="$4" -v s="$2" '$5 == n && $2 == h && $6 != "" && index(s, $6) == 1 { f = 1 } END { exit !f }' "$LEDGER" 2>/dev/null &&
    { echo "a row of $LEDGER"; return 0; }
  return 1
}
# RETIRE ONE: 0 retired or gone already, 2 refused (nothing removed)
retire_one() { # NAME WHY
  out=$(retire_sh check "$1") || { echo "retire refused: $1: could not ask $HOST — nothing removed"; return 2; }
  rh=$(printf '%s\n' "$out" | awk -F'\t' '$1 == "HOST" { print $2 }')
  v=$(printf '%s\n' "$out" | awk -F'\t' '$1 != "HOST"' | tail -1)
  case "$(printf '%s' "$v" | cut -f1)" in
    GONE) echo "retire: $1 has no worktree on $HOST — retired already (state kept)"; return 0;;
    OK) ;;
    *) echo "retire refused: $1 on $HOST: $(printf '%s' "$v" | cut -f3) — nothing removed"; return 2;;
  esac
  head=$(printf '%s' "$v" | cut -f4)
  how=$(fetched_how "$1" "$head" "$(printf '%s' "$v" | cut -f5)" "$rh") ||
    { echo "retire refused: $1 on $HOST: its results were not fetched here (no fetched marker there, no row for $1 from $rh at $(echo "$head" | cut -c1-9) in $LEDGER): tools/remote-gate.sh wait $1 — nothing removed"; return 2; }
  res=$(retire_sh apply "$1" "$2" | awk -F'\t' '$1 != "HOST"' | tail -1)
  case "$res" in
    RETIRED*) git -C "$PRIMARY" push -q "ssh://$HOST$RPRIMARY" ":refs/remote-gate/$1" 2>/dev/null || true
              echo "retired: $1 on $HOST — worktree and FASL cache removed, state kept ($(state "$1")), marked harvested; fetched: $how";;
    *) echo "retire refused: $1 on $HOST: $(printf '%s' "$res" | cut -f3) — nothing removed"; return 2;;
  esac
}

# THE MIRROR'S COMMITS (internal record of 2026-11-22, decision of 2026-11-22; internal record of 2026-11-22 R2). Sync's rsync
# excludes .git, so a mirrored dependency had no commit for the
# dependency-pins label to read and every remote gate skipped it — this
# host's heddle mirror, older than its pin, among them. So for each
# directory on stdin that is a git checkout's TOP LEVEL here (the label's
# own rule: a copy inside another repository is not that repository's
# commit) `heads' writes OUT/<mirror path>/.dependency-head, the checkout's
# HEAD as one 40-hex line, and names each directory it writes none for.
# `sync' rsyncs them into the mirror AFTER the closure's --delete rsync,
# which removes the head of a directory no longer a checkout here. The head
# names the commit, not the tree: an uncommitted edit here ships (and
# deps-check sees it), but the head is the commit it was made on.
heads() {
  out=$1; rm -rf "$out"; mkdir -p "$out"
  while IFS= read -r d; do
    d=${d%/}
    top=$(git -C "$d" rev-parse --show-toplevel 2>/dev/null) || top=
    sha=$(git -C "$d" rev-parse -q --verify 'HEAD^{commit}' 2>/dev/null) || sha=
    if [ -n "$top" ] && [ "$(cd "$top" && pwd -P)" = "$(cd "$d" && pwd -P)" ] && [ ${#sha} -eq 40 ]; then
      mkdir -p "$out/$(mirror_rel "$d")"
      printf '%s\n' "$sha" > "$out/$(mirror_rel "$d")/.dependency-head"
    else
      echo "heads: none for $d/ — not a git checkout's top level with a commit" >&2
    fi
  done
}

# What `sync' ships into the mirror and `deps-check' digests: the closure,
# then RUNTIME_PINNED's directories that exist here, in the closure's form
# (truename, trailing /). A pinned directory missing here is named, not
# invented: its gates will resolve the host's own copy, and land.sh refuses
# the escape.
#
# THE QUICKLISP PIN (internal record of 2026-11-30, decision of 2026-11-29). README promises the
# third-party libraries from Quicklisp; the closure above is whatever ASDF
# resolves here (Ultralisp builds, a qlot cache, local checkouts). With the
# tracked pin, data/quicklisp-pin.sexp, the closure's third-party directories
# are replaced by the pinned releases of the Quicklisp dist installed here
# (GATE_QUICKLISP_DIST, default ~/quicklisp/dists/quicklisp), each verified
# by its archive's md5, by tools/quicklisp-pin.pl remap — which refuses a
# dist of another version or a release not installed, listing what to fetch,
# and then nothing is shipped. GATE_QUICKLISP_PIN=off ships the closure as
# resolved (the mirror the gate had before the pin); sync then writes no pin
# beside the mirror, so the dependency-pins label reads that mirror as not
# under the pin (a named skip, not a pass).
# DEFAULT ON (decision of 2026-01-01, 2026-11-30): pin376, main 7902bcd8 under the pin,
# matched i376 on the same commit suite for suite and case record for case
# record (only dependency-pins moved, skip to pass). GATE_QUICKLISP_PIN=off
# ships the closure as resolved. The dist defaults to the pin's own copy,
# $PLAY_ROOT/.state/ql-pin/dists/quicklisp, when it exists — the shared
# ~/quicklisp dist lacks releases the pin names, and is left as it is so no
# other image's resolution changes — else ~/quicklisp/dists/quicklisp.
pin_dist() { d="${PLAY_ROOT:-$HOME_REAL/play/cl-xml-vocabularies}/.state/ql-pin/dists/quicklisp"; [ -d "$d" ] && echo "$d" || echo "$HOME_REAL/quicklisp/dists/quicklisp"; }
pin_on() { [ -f "$PRIMARY/data/quicklisp-pin.sexp" ] && [ "${GATE_QUICKLISP_PIN:-on}" != off ]; }
shipped() {
  if pin_on; then
    closure > "$LOCAL/closure-resolved.txt"
    # the tool of the checkout this script is in, so that a branch's change to
    # it is in the mirror that branch is gated over (internal record of 2026-12-04 S4)
    perl "$INVOKER/tools/quicklisp-pin.pl" remap "$PRIMARY/data/quicklisp-pin.sexp" \
         "${GATE_QUICKLISP_DIST:-$(pin_dist)}" < "$LOCAL/closure-resolved.txt" ||
      die "the closure could not be pinned to the Quicklisp dist (above); GATE_QUICKLISP_PIN=off ships it as resolved"
  else
    closure
  fi
  for d in $RUNTIME_PINNED; do
    if [ -d "$d" ]; then printf '%s/\n' "$(cd "$d" && pwd -P)"
    else echo "note: $d is not here — not shipped; a gate will resolve the host's own copy" >&2; fi
  done
}

# THE MIRROR IS CHECKED, NOT TRUSTED (review R-F7, decision of 2026-11-09, 2026-11-09).
# "Re-run sync after any dependency change here" was a rule a person had to
# remember, and a mirror that missed one change gated other code than this
# machine's — GREEN, with DEPS 0, because the stale code resolved INSIDE the
# closure. So before `run' and `sbcl' each directory of the closure is
# digested here and its mirror there, and a mismatch refuses, naming the
# directory. A CONTENT digest, not git HEAD: sync's rsync excludes .git, so
# the mirror has no HEAD to read, and HEAD would not see an uncommitted edit
# here, which sync ships. The files are the ones sync ships (.git and *.fasl
# excluded); each file's hash with its path, sorted bytewise, hashed again.
# .dependency-head is left out too: sync writes it in the mirror only (see
# heads below), so counted it would make every synced directory differ.
# Measured 2026-11-09 on the x86-64 Intel Mac: 39 directories, 50 MB, 3.6 s.
# `deps-check' runs it alone. RUNTIME_PINNED (ai-interact-mcp) is digested
# with the closure (SHIPPED); the INSTALLED projects are not checked: they
# load at run time by name, outside the closure the registry pins.
DIGEST_SH='digest_dirs() {
  if command -v sha1sum >/dev/null 2>&1; then h=sha1sum; else h=shasum; fi
  while IFS= read -r d; do
    if [ -d "$d" ]; then
      s=$(cd "$d" && find . -name .git -prune -o -type f ! -name "*.fasl" ! -name .dependency-head -exec $h {} + | LC_ALL=C sort | $h | cut -c1-16)
    else s=absent; fi
    printf "%s\t%s\n" "$s" "$d"
  done; }'
check_mirror() {
  shipped > "$LOCAL/deps.txt"
  n=$(wc -l < "$LOCAL/deps.txt" | tr -d ' ')
  [ "$n" -gt 0 ] || die "the closure walk found no dependencies — nothing to compare the mirror with"
  while IFS= read -r d; do echo "$RROOT/deps/$(mirror_rel "$d")"; done < "$LOCAL/deps.txt" > "$LOCAL/deps-mirror.txt"
  sh -c "$DIGEST_SH; digest_dirs" < "$LOCAL/deps.txt" > "$LOCAL/digests-here.txt"
  rsh "$DIGEST_SH; digest_dirs" < "$LOCAL/deps-mirror.txt" > "$LOCAL/digests-mirror.txt" ||
    die "could not digest the dependency mirror on $HOST"
  bad=$(paste "$LOCAL/digests-here.txt" "$LOCAL/digests-mirror.txt" |
        awk -F'\t' '$1 != $3 { print "  " $2 "  (here " $1 ", mirror " $3 ")" }')
  [ -z "$bad" ] || die "REFUSING: the dependency mirror on $HOST differs from this machine in $(printf '%s\n' "$bad" | wc -l | tr -d ' ') of $n directories — a gate there would load other code than this machine's:
$bad
  Ship them first: tools/remote-gate.sh sync"
  echo "deps: the mirror on $HOST matches this machine in all $n directories"
}

case "$cmd" in
  deps-check)
    remote
    check_mirror
    ;;
  closure)
    # The same walk `sync' ships — exposed for tools/container/check.sh,
    # which mounts these directories instead of rsyncing them.
    closure
    ;;
  retire-script)
    # RETIRE_SH itself, the shell `retire' and `prune' run there — no host
    # needed: tools/retire-cells.sh runs it here against a throwaway root
    printf '%s\n' "$RETIRE_SH"
    ;;
  heads)
    # What `sync' writes beside the mirror, for the directories on stdin
    # (as `closure' prints them), under OUT — no host needed.
    [ -n "${1:-}" ] || usage
    heads "$1"
    ;;
  sync)
    shipped > "$LOCAL/deps.txt"
    n=$(wc -l < "$LOCAL/deps.txt" | tr -d ' ')
    [ "$n" -gt 0 ] || die "the closure walk found no dependencies — refusing to ship an empty registry"
    echo "closure: $n directories (pinned at run time: $RUNTIME_PINNED)"
    remote
    rsh "mkdir -p '$RROOT/deps/home' '$RROOT/deps/abs' '$RROOT/config/common-lisp' '$RROOT/bin' '$RROOT/wt'"
    # `run' pushes to the repository at RPRIMARY; a fresh remote has none.
    rsh "test -d '$RPRIMARY/.git' || { git init -q '$RPRIMARY' && echo 'created repository $RPRIMARY'; }"
    # The mirror in two halves, each relative to its own base, so neither
    # carries this machine's user or home into the remote's layout.
    awk -v h="$HOME_REAL/" 'index($0, h) == 1 { print substr($0, length(h) + 1) }' "$LOCAL/deps.txt" > "$LOCAL/deps-home.txt"
    awk -v h="$HOME_REAL/" 'index($0, h) != 1' "$LOCAL/deps.txt" > "$LOCAL/deps-abs.txt"
    rsync -a -r -R --delete --exclude .git --exclude '*.fasl' --files-from="$LOCAL/deps-home.txt" "$HOME_REAL/" "$HOST:$RROOT/deps/home/"
    [ -s "$LOCAL/deps-abs.txt" ] &&
      rsync -a -r -R --delete --exclude .git --exclude '*.fasl' --files-from="$LOCAL/deps-abs.txt" / "$HOST:$RROOT/deps/abs/"
    # Each checkout's commit beside its mirror, after the --delete above.
    heads "$LOCAL/heads" < "$LOCAL/deps.txt" 2> "$LOCAL/heads-none.txt"
    rsync -r "$LOCAL/heads/" "$HOST:$RROOT/deps/"
    echo "heads: $(find "$LOCAL/heads" -name .dependency-head | wc -l | tr -d ' ') of $n directories carry their commit (the rest are not checkouts here: $LOCAL/heads-none.txt)"
    # The pin the mirror was made by, beside it (THE QUICKLISP PIN, above):
    # what tells the dependency-pins label the pin is in force there.
    if pin_on; then rsync -a "$PRIMARY/data/quicklisp-pin.sexp" "$HOST:$RROOT/deps/quicklisp-pin.sexp"
                    echo "quicklisp pin: the mirror is the closure at $(sed -n 's/^(:dist "\([^"]*\)" :version "\([^"]*\)".*/\1 \2/p' "$PRIMARY/data/quicklisp-pin.sexp")"
    else rsh "rm -f '$RROOT/deps/quicklisp-pin.sexp'"; echo "quicklisp pin: off — the closure shipped as resolved here"; fi
    { echo "(:source-registry"
      while IFS= read -r d; do echo "  (:directory \"$RROOT/deps/$(mirror_rel "$d")\")"; done < "$LOCAL/deps.txt"
      for d in $INSTALLED; do echo "  (:directory \"$RHOME/${d#"$HOME_REAL"/}/\")"; done
      echo "  :ignore-inherited-configuration)"; } > "$LOCAL/source-registry.conf"
    for d in $INSTALLED; do
      # shellcheck disable=SC2086
      rsync -a $INSTALLED_EXCLUDES "$d/" "$HOST:${d#"$HOME_REAL"/}/"
    done
    echo "installed: $INSTALLED"
    rsync -a "$LOCAL/source-registry.conf" "$HOST:$RROOT/config/common-lisp/source-registry.conf"
    # Ignored inputs, minus the ports (rust/swift/Saxon, ~88 GB) no gate suite
    # reads, and minus the CORPORA: a commit that pins them (data/corpora.sexp)
    # has the remote fill its own read-only cache when its worktree is made
    # (play-worktree.sh new: a local clone, else the pinned tarball), so they
    # are not shipped — the corpus-service's whole point.
    # (Written to a file only when non-empty: with GNU grep an EMPTY pattern
    # line in -f matches every line, and under -v would ship nothing at all;
    # BSD grep matches none — measured — so the guard is for the other host.)
    sed -n 's/^ *:path "\(.*\)"$/\1/p' "$PRIMARY/data/corpora.sexp" 2>/dev/null > "$LOCAL/corpus-paths.txt"
    [ -s "$LOCAL/corpus-paths.txt" ] || echo '/no corpus pins/' > "$LOCAL/corpus-paths.txt"
    git -C "$PRIMARY" status --ignored --porcelain | sed -n 's/^!! //p' |
      grep -v -e '\.fasl$' -e 'DS_Store' -e '^\.claude/' -e '~\$' \
              -e '^rust-xml-vocabularies' -e '^swift-' -e '^Saxon' -e '^SaxonXSLT' |
      sed 's|/$||' | grep -v -x -F -f "$LOCAL/corpus-paths.txt" > "$LOCAL/inputs.txt"
    (cd "$PRIMARY" && rsync -a -r -R --files-from="$LOCAL/inputs.txt" . "$HOST:$RPRIMARY/")
    echo "inputs: $(wc -l < "$LOCAL/inputs.txt" | tr -d ' ') ignored entries"
    rsync -a "$PRIMARY/tools/play-worktree.sh" "$HOST:$RROOT/bin/play-worktree.sh"
    rsh "$REMOTE_ENV; sbcl --version" | sed 's/^/remote: /'
    ;;
  run)
    name=${1:-}; [ -n "$name" ] || usage; shift
    remote
    ref=HEAD
    case "${1:-}" in :*|"") ;; *) ref=$1; shift;; esac
    sha=$(git -C "$INVOKER" rev-parse --verify "$ref^{commit}")
    rsh "test -f '$RROOT/config/common-lisp/source-registry.conf'" || die "no closure on $HOST — run: tools/remote-gate.sh sync"
    check_mirror
    git -C "$PRIMARY" push -q -f "ssh://$HOST$RPRIMARY" "$sha:refs/remote-gate/$name"
    # …and the edit records (git notes, internal record of 2026-10-24 S6a), so the gate's
    # edit-notes suite reads the notes on the commits it gates
    if git -C "$PRIMARY" rev-parse -q --verify refs/notes/edits >/dev/null; then
      git -C "$PRIMARY" push -q -f "ssh://$HOST$RPRIMARY" refs/notes/edits:refs/notes/edits
    fi
    ensure_primary_checkout "$name"
    rsh "$REMOTE_ENV PLAY_CORPORA='${PLAY_CORPORA:-cache}' $(reg_env); sh '$RROOT/bin/play-worktree.sh' new '$name' 'refs/remote-gate/$name'"
    # The PostgreSQL oracles' server (the ICU collation oracle; the outcome
    # graph's SQL and AGE oracles): the remote's own pg.env FIRST
    # (~/.config/cl-xml-vocabularies/pg.env: PG_BIN, PG_DATA, PGHOST, PGPORT,
    # LD_LIBRARY_PATH; tools/pg-env.lisp reads the same file), else the
    # Postgres.app defaults above. Nothing here names a host's layout (the
    # the x86-64 Linux machine host's system PostgreSQL 18 is in its pg.env, not in this script).
    # With PG_DATA, a stopped server is started; without it the server is
    # the host's service (systemd) and is only asked whether it is ready.
    pgenv=$(rsh 'f=$HOME/.config/cl-xml-vocabularies/pg.env
                 if [ -f "$f" ]; then . "$f" >/dev/null 2>&1
                   printf "%s\n%s\n%s\n%s\n%s\n" "${PG_BIN-}" "${PG_DATA-}" "${PGHOST-}" "${PGPORT-}" "${LD_LIBRARY_PATH-}"
                 fi' 2>/dev/null || true)
    env_bin=$(printf '%s\n' "$pgenv" | sed -n 1p)
    if [ -n "$env_bin" ]; then
      env_data=$(printf '%s\n' "$pgenv" | sed -n 2p)
      # libpq's variables as pg.env gives them, and only those it gives
      env_libpq=env; i=3
      for v in PGHOST PGPORT LD_LIBRARY_PATH; do
        val=$(printf '%s\n' "$pgenv" | sed -n "${i}p"); i=$((i + 1))
        [ -n "$val" ] && env_libpq="$env_libpq $v='$val'"
      done
      if [ -n "$env_data" ]; then
        rsh "$env_libpq '$env_bin/pg_ctl' -D '$env_data' status >/dev/null 2>&1 || \
             $env_libpq '$env_bin/pg_ctl' -D '$env_data' -l '$env_data/server.log' -w start >/dev/null" \
          || echo "WARNING: PostgreSQL ($env_bin, from the remote's pg.env) did not start on $HOST — the oracles will skip" >&2
      else
        rsh "$env_libpq '$env_bin/pg_isready' -q" \
          || echo "WARNING: PostgreSQL ($env_bin, from the remote's pg.env) is not ready on $HOST and pg.env names no PG_DATA to start — the oracles will skip" >&2
      fi
    elif rsh "test -x '$PG_BIN/pg_ctl'"; then
      rsh "$PG_BIN/pg_ctl -D \"$PG_DATA\" status >/dev/null 2>&1 || \
           $PG_BIN/pg_ctl -D \"$PG_DATA\" -l \"$PG_DATA/server.log\" -w start >/dev/null" \
        || echo "WARNING: PostgreSQL did not start on $HOST — pg-collation-oracle will skip" >&2
    else
      echo "note: no Postgres.app on $HOST — pg-collation-oracle will skip" >&2
    fi
    # caffeinate is macOS; without it the gate runs unwrapped (see the header).
    keepawake=$(rsh "command -v caffeinate >/dev/null 2>&1 && echo 'caffeinate -i'" || true)
    ccl_env=""
    case "$GATE_CCL" in
      "") ;;
      /*) ccl_env=" CCL='$GATE_CCL'" ;;
      *) ccl_env=" CCL='$RHOME/$GATE_CCL'" ;;
    esac
    rsh "$REMOTE_ENV$ccl_env XDG_CONFIG_HOME='$RROOT/config' PLAY_DEPS_ROOT='$RROOT/deps/$(for d in $INSTALLED; do printf ':%s' "$RHOME/${d#"$HOME_REAL"/}"; done)'; \
         nohup $keepawake sh -c \"sh '$RROOT/bin/play-worktree.sh' gate '$name' $*; echo EXIT \\\$?\" \
         > '$(state "$name")/run.out' 2>&1 < /dev/null &"
    echo "started: $name = $(git -C "$PRIMARY" rev-parse --short "$sha") on $HOST  (tools/remote-gate.sh wait $name)"
    case " $* " in *" :include-qt3 t "*) wfull=yes;; *) wfull=no;; esac
    worker_event "$name" gate.run "sha=$(git -C "$PRIMARY" rev-parse --short "$sha")" "full=$wfull" pinned=yes "host=$HOST"
    ;;
  sbcl)
    # For a measurement that must run THERE (a per-host calibration, a
    # probe): the same worktree, registry and PIN as a gate, but in the
    # foreground and without the gate. The worktree is made on first use.
    name=${1:-}; [ -n "$name" ] || usage; shift
    remote
    ref=HEAD
    case "${1:-}" in --|"") ;; *) ref=$1; shift;; esac
    [ "${1:-}" = -- ] && shift
    sha=$(git -C "$INVOKER" rev-parse --verify "$ref^{commit}")
    check_mirror
    rsh "test -d '$(state "$name")'" 2>/dev/null || {
      git -C "$PRIMARY" push -q -f "ssh://$HOST$RPRIMARY" "$sha:refs/remote-gate/$name"
      ensure_primary_checkout "$name"
      rsh "$REMOTE_ENV $(reg_env); sh '$RROOT/bin/play-worktree.sh' new '$name' 'refs/remote-gate/$name'" >/dev/null; }
    # The worktree is made on FIRST use and reused after — so a later call
    # with another REF would run the OLD commit's code and answer for it
    # (measured 2026-10-01: an amended test file never reached the remote,
    # and a falsification run executed the version before the amend).
    # Refuse rather than answer for the wrong tree.
    at=$(rsh "git -C '$RROOT/wt/$name' rev-parse HEAD" 2>/dev/null)
    [ "$at" = "$sha" ] || die "remote worktree '$name' is at ${at:-?}, not $sha — use a new NAME, or: tools/remote-gate.sh rm $name"
    q=""; for a in "$@"; do q="$q '$(printf '%s' "$a" | sed "s/'/'\\\\''/g")'"; done
    rsh "$REMOTE_ENV XDG_CONFIG_HOME='$RROOT/config'; sh '$RROOT/bin/play-worktree.sh' sbcl '$name' $q"
    ;;
  status)
    name=${1:-}; [ -n "$name" ] || usage
    remote
    rsh "cat '$(state "$name")/run.out' 2>/dev/null; grep -a -E '^PIN|^DEPS|TOTAL: pass|STATUS:|REFUSING' '$(state "$name")/gate.log' 2>/dev/null | tail -6; \
         printf 'log: %s lines\n' \$(wc -l < '$(state "$name")/gate.log' 2>/dev/null || echo 0)"
    ;;
  wait)
    name=${1:-}; [ -n "$name" ] || usage; shift
    keep=no
    case "${1:-}" in --keep) keep=yes;; "") ;; *) die "wait NAME [--keep]: unknown argument $1";; esac
    [ "${GATE_RETIRE:-on}" != off ] || keep=yes
    remote
    until rsh "grep -q '^EXIT' '$(state "$name")/run.out'" 2>/dev/null; do sleep 30; done
    rsync -a "$HOST:$(state "$name")/gate.log" "$LOCAL/$name.log"
    # The XML results stream, when the gated commit writes one (2026-10-07,
    # tools/gate-results.lisp); a commit from before it has none.
    rsync -a "$HOST:$(state "$name")/gate-results.xml" "$LOCAL/$name-results.xml" 2>/dev/null || true
    rsh "cat '$(state "$name")/run.out'"
    echo "log: $LOCAL/$name.log"
    [ -f "$LOCAL/$name-results.xml" ] && echo "results: $LOCAL/$name-results.xml" || true
    # One ledger, both hosts: the remote row joins the local file, so the
    # signals in play-worktree.sh's header read over every gate there is.
    ledger=${PLAY_LEDGER:-$HOME/play/gate-ledger.tsv}; mkdir -p "$(dirname "$ledger")"
    rows=$(rsh "cat ~/play/gate-ledger.tsv 2>/dev/null")
    [ -f "$ledger" ] || printf '%s\n' "$rows" | head -1 > "$ledger"
    row=$(printf '%s\n' "$rows" | awk -F'\t' -v n="$name" '$5==n' | tail -1)
    printf '%s\n' "$row" >> "$ledger"
    echo "ledger: $ledger"
    # the verdict as the remote's row books it: sha column 6, status 14, qt3 16
    wst=$(printf '%s\n' "$row" | cut -f14)
    if [ "$wst" = GREEN ]; then wev=gate.green; else wev=gate.red; fi
    [ -z "$row" ] || worker_event "$name" "$wev" "sha=$(printf '%s\n' "$row" | cut -f6)" "full=$(printf '%s\n' "$row" | cut -f16)" pinned=yes "status=$wst" "host=$HOST"
    # THE RETIRE (internal record of 2026-12-19): fetched — say so there, kept or not, so a
    # later prune knows; then the worktree goes unless kept for a probe.
    # A refusal is printed, never wait's failure: the results are here.
    retire_sh fetched "$name" "$(date '+%Y-%m-%dT%H:%M:%S') $(hostname -s) $LOCAL/$name.log" > /dev/null || true
    if [ "$keep" = yes ]; then
      echo "kept: the worktree of $name on $HOST (--keep or GATE_RETIRE=off) — when done: tools/remote-gate.sh retire $name"
    else
      retire_one "$name" "remote-gate.sh wait: results fetched to $LOCAL" || true
    fi
    ;;
  retire)
    name=${1:-}; [ -n "$name" ] || usage; shift
    why="remote-gate.sh retire"
    case "${1:-}" in --reason) [ $# -ge 2 ] || die "retire: --reason needs a text"; why="$why: $2";; "") ;; *) die "retire NAME [--reason T]: unknown argument $1";; esac
    remote
    need_remote_register
    retire_one "$name" "$why"
    ;;
  prune)
    apply=no; hours=24; match='*'
    while [ $# -gt 0 ]; do
      case "$1" in
        --apply) apply=yes; shift;;
        --older-than) [ $# -ge 2 ] || die "prune: --older-than needs hours"; hours=$2; shift 2;;
        --match) [ $# -ge 2 ] || die "prune: --match needs a glob"; match=$2; shift 2;;
        *) die "prune [--apply] [--older-than H] [--match GLOB]: unknown argument $1";;
      esac
    done
    case "$hours" in ''|*[!0-9]*) die "prune: --older-than takes whole hours";; esac
    remote
    need_remote_register
    listed=$(retire_sh list) || die "could not list the gates on $HOST"
    rh=$(printf '%s\n' "$listed" | awk -F'\t' '$1 == "HOST" { print $2 }')
    echo "prune on $HOST ($rh), $RROOT/wt: finished more than ${hours}h ago, fetched, clean, matching '$match'$([ "$apply" = yes ] && echo '' || echo ' — DRY RUN, nothing removed (--apply)')"
    nr=0; nk=0; nc=0; kc=0
    printf '%s\n' "$listed" | awk -F'\t' '$1 != "HOST"' > "$LOCAL/prune.$$"
    while IFS="$(printf '\t')" read -r verb n a b c d; do
      # shellcheck disable=SC2254
      case "$n" in $match) ;; *) continue;; esac
      case "$verb" in
        OK)
          if [ "$a" -lt $((hours * 3600)) ]; then
            echo "keep    $n: finished $((a / 3600))h ago, under ${hours}h"; nk=$((nk + 1)); continue
          fi
          if ! how=$(fetched_how "$n" "$b" "$c" "$rh"); then
            echo "keep    $n: results not fetched here (no fetched marker there, no ledger row at $(echo "$b" | cut -c1-9))"; nk=$((nk + 1)); continue
          fi
          if [ "$apply" = yes ]; then
            retire_one "$n" "remote-gate.sh prune: finished $((a / 3600))h ago" < /dev/null && nr=$((nr + 1)) || nk=$((nk + 1))
          else
            echo "retire  $n: finished $((a / 3600))h ago, $d, fetched: $how"; nr=$((nr + 1))
          fi;;
        NO) echo "keep    $n: $a"; nk=$((nk + 1));;
        CACHE)
          if [ "$apply" = yes ]; then
            retire_sh rmcache "$n" "$b" < /dev/null | awk -F'\t' '$1 != "HOST" { print ($1 == "UNCACHED" ? "uncached" : "kept   ") "  " $2 ": " $3 }'
          else
            echo "cache   $n: orphan FASL cache, ${a}K ($b)"
          fi
          nc=$((nc + 1)); kc=$((kc + a));;
      esac
    done < "$LOCAL/prune.$$"
    rm -f "$LOCAL/prune.$$"
    echo "prune: $nr $([ "$apply" = yes ] && echo retired || echo 'to retire'), $nk kept, $nc orphan FASL cache(s) ($((kc / 1024)) MB)"
    ;;
  rm)
    # the remote's own rm, through the register there (THE REGISTER THERE);
    # --keep-state, --force and --reason pass through; the branch is the
    # pushed ref's, so it is always dropped
    name=${1:-}; [ -n "$name" ] || usage; shift
    remote
    need_remote_register
    rsh "$REMOTE_ENV PLAY_OWNER=$(shq "$(reg_owner)"); sh '$RROOT/bin/play-worktree.sh' rm '$name' --drop-branch$(quote_args "$@")" ||
      die "the remote rm of $name on $HOST refused or failed (above): nothing more removed, refs/remote-gate/$name kept"
    git -C "$PRIMARY" push -q "ssh://$HOST$RPRIMARY" ":refs/remote-gate/$name"
    ;;
  mark|ls|register)
    remote
    need_remote_register
    rsh "$REMOTE_ENV PLAY_OWNER=$(shq "$(reg_owner)"); sh '$RROOT/bin/play-worktree.sh' $cmd$(quote_args "$@")"
    ;;
  *) usage;;
esac

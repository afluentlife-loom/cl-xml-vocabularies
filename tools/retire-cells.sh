#!/bin/sh
# tools/retire-cells.sh — the cells of THE RETIRE (internal record of 2026-12-19): the check
# tools/remote-gate.sh runs on a gate host (`retire-script', RETIRE_SH), run
# HERE against a throwaway primary and play root made by the real
# tools/play-worktree.sh, so its register, mark and rm are the ones a host has.
#
#   tools/retire-cells.sh            # RETIRECELL ok|FAIL lines; RETIRE-CELLS pass N fail M
#
# Each refusal the plan names — running (no EXIT; a process in the tree; a
# process naming it), dirty, unregistered, infrastructure, a probe with no
# run — leaves the worktree and its register row as they were; a finished,
# clean, registered gate is retired: worktree gone, state kept, row
# harvested; again, it is GONE. And the orphan FASL cache: listed, removed
# only by its own name and path. tools/land-cells.sh runs these and relays
# each line as a LANDCELL (the land-fix suite counts them).
set -u
cd "$(dirname "$0")/.." || exit 2
TREE=$(pwd -P)
SCR=$(mktemp -d "${TMPDIR:-/tmp}/retire-cells.XXXXXX"); SCR=$(cd "$SCR" && pwd -P)
BG=""
trap '{ for p in $BG; do pkill -P "$p"; kill "$p"; wait "$p"; done; rm -rf "$SCR"; } 2>/dev/null' EXIT
R=$SCR/primary; PR=$SCR/play
git init -q "$R"; mkdir -p "$R/specs" "$PR/.state"
echo '<x/>' > "$R/specs/x.xhtml"; echo 'specs/' >> "$R/.git/info/exclude"
echo a > "$R/a.txt"; git -C "$R" add a.txt; git -C "$R" -c user.name=t -c user.email=t@invalid commit -q -m base
B=$(git -C "$R" rev-parse HEAD)
BIN=$TREE/tools/play-worktree.sh
sh "$TREE/tools/remote-gate.sh" retire-script > "$SCR/retire.sh"
export PLAY_ROOT=$PR PLAY_PRIMARY=$R WORKER_EVENTS=off XDG_CACHE_HOME=$SCR/cache PLAY_OWNER=retire-cells PLAY_CORPORA=none
pw() { (cd "$R" && sh "$BIN" "$@") > "$SCR/pw.out" 2>&1; }
rs() { sh -s -- "$BIN" "$@" < "$SCR/retire.sh" 2>&1 | awk -F'\t' '$1 != "HOST"'; }
regst() { awk -F'\t' -v n="$1" 'NR > 1 && $1 == n { print $5 }' "$PR/.state/REGISTER"; }
pass=0 fail=0
cell() { # NAME OK DETAIL
  if [ "$2" = yes ]; then pass=$((pass + 1)); echo "RETIRECELL ok $1"
  else fail=$((fail + 1)); echo "RETIRECELL FAIL $1: $3"; fi
}
# a gate: a registered worktree whose run ended (EXIT in run.out), fetched
gate() { # NAME [running]
  pw new "$1" "$B" --no-worker || { echo "new $1 failed:"; cat "$SCR/pw.out"; }
  if [ "${2:-}" = running ]; then echo "started" > "$PR/.state/$1/run.out"
  else printf 'STATUS: GREEN\nEXIT 0\n' > "$PR/.state/$1/run.out"; fi
  echo "fetched by the cells" > "$PR/.state/$1/fetched"
}
# a refusal: the verdict says WHY, and apply removes nothing
refused() { # CELL NAME WHY
  v=$(rs check "$2"); a=$(rs apply "$2" "cells")
  ok=no
  case "$v" in "NO	$2	"*"$3"*) case "$a" in "NO	$2	"*) [ -d "$PR/$2" ] && ok=yes;; esac;; esac
  cell "$1" $ok "check: $v | apply: $a | worktree: $([ -d "$PR/$2" ] && echo kept || echo GONE)"
}

# ---- the retire ----
gate g-done
v=$(rs check g-done)
case "$v" in "OK	g-done	"*"	$B	yes	active") ok=yes;; *) ok=no;; esac
cell "a finished, clean, registered gate is OK (age, head, fetched, status)" $ok "$v"
ok=no; [ -e "$PR/g-done/specs/x.xhtml" ] && case "$v" in OK*) ok=yes;; esac
cell "the ignored inputs present in the tree are not dirt" $ok "specs: $(ls "$PR/g-done/specs" 2>&1); $v"
a=$(rs apply g-done "cells: finished")
ok=no; case "$a" in "RETIRED	g-done	"*) [ ! -d "$PR/g-done" ] && [ -f "$PR/.state/g-done/run.out" ] && [ "$(regst g-done)" = harvested ] && ok=yes;; esac
cell "apply retires it: worktree gone, state kept, row harvested" $ok "$a; worktree $([ -d "$PR/g-done" ] && echo kept || echo gone); row $(regst g-done)"
ok=no; git -C "$R" rev-parse -q --verify play/g-done >/dev/null || ok=yes
cell "its branch is dropped (the pushed ref's, as remote-gate.sh rm does)" $ok "play/g-done still there"
v=$(rs check g-done); case "$v" in "GONE	g-done	"*) ok=yes;; *) ok=no;; esac
cell "retired again, it is GONE (nothing to do)" $ok "$v"
grep -q "	g-done	rm --keep-state	harvested	harvested	cells: finished" "$PR/.state/REGISTER.history" && ok=yes || ok=no
cell "the register's history names the retire and its reason" $ok "$(tail -2 "$PR/.state/REGISTER.history")"

# ---- the refusals ----
gate g-run running
refused "running: no EXIT in run.out" g-run "RUNNING: "
gate g-cwd
(cd "$PR/g-cwd" && exec sleep 60) > /dev/null 2>&1 & BG="$BG $!"
if command -v lsof >/dev/null 2>&1; then refused "running: a process whose directory is in it" g-cwd "RUNNING: process"
else cell "running: a process whose directory is in it (no lsof: skipped)" yes ""; fi
gate g-arg
sh -c "sleep 60; : $(cd "$PR/g-arg" && pwd -P)/x" > /dev/null 2>&1 & BG="$BG $!"
sleep 1
refused "running: a process naming it" g-arg "RUNNING: process"
gate g-dirty
echo probe > "$PR/g-dirty/probe.lisp"
refused "dirty: an untracked file" g-dirty "DIRTY: 1 change(s)"
gate g-mod
echo b >> "$PR/g-mod/a.txt"
refused "dirty: a tracked file changed" g-mod "DIRTY: 1 change(s)"
ok=no; [ "$(regst g-mod)" = active ] && ok=yes
cell "a refused apply leaves the row as it was (active)" $ok "row $(regst g-mod)"
git -C "$R" worktree add -q --detach "$PR/g-unreg" "$B"; mkdir -p "$PR/.state/g-unreg"; printf 'EXIT 0\n' > "$PR/.state/g-unreg/run.out"
refused "unregistered" g-unreg "not in the register"
gate g-infra; pw mark g-infra infrastructure --note "shared by the cells"
refused "infrastructure" g-infra "registered infrastructure"
gate g-dep; pw mark g-dep active --dependents g-run
refused "it has dependents" g-dep "other names depend on it: g-run"
refused "it is another's dependent" g-run "listed as a dependent by: g-dep"
pw new g-probe "$B" --no-worker
refused "a probe worktree (sbcl), no gate run" g-probe "no gate run here"

# ---- the list (prune's input) ----
l=$(rs list)
ok=yes
for n in g-run g-cwd g-arg g-dirty g-mod g-unreg g-infra g-dep g-probe; do
  printf '%s\n' "$l" | grep -q "^NO	$n	" || ok=no
done
printf '%s\n' "$l" | grep -q "	g-done	" && ok=no
cell "list: every refused name with its reason, the retired one absent" $ok "$l"

# ---- the orphan FASL cache ----
RR=$(cd "$PR" && pwd -P)
mkdir -p "$SCR/cache/common-lisp/sbcl-9.9-cells$RR/g-gone" "$SCR/cache/common-lisp/sbcl-9.9-cells$RR/g-dirty"
echo fasl > "$SCR/cache/common-lisp/sbcl-9.9-cells$RR/g-gone/a.fasl"
l=$(rs list)
ok=no; printf '%s\n' "$l" | grep -q "^CACHE	g-gone	" && ! printf '%s\n' "$l" | grep -q "^CACHE	g-dirty	" && ok=yes
cell "list: a FASL cache with no worktree is an orphan; one with a worktree is not" $ok "$l"
a=$(rs rmcache g-dirty "$SCR/cache/common-lisp/sbcl-9.9-cells$RR/g-dirty")
ok=no; case "$a" in "NO	g-dirty	its worktree"*) [ -d "$SCR/cache/common-lisp/sbcl-9.9-cells$RR/g-dirty" ] && ok=yes;; esac
cell "rmcache refuses a cache whose worktree exists" $ok "$a"
a=$(rs rmcache g-gone "$SCR/primary")
ok=no; case "$a" in "NO	g-gone	not a FASL cache"*) [ -d "$SCR/primary" ] && ok=yes;; esac
cell "rmcache refuses a path that is not that name's cache" $ok "$a"
a=$(rs rmcache g-gone "$SCR/cache/common-lisp/sbcl-9.9-cells$RR/g-gone")
ok=no; case "$a" in "UNCACHED	g-gone	"*) [ ! -d "$SCR/cache/common-lisp/sbcl-9.9-cells$RR/g-gone" ] && ok=yes;; esac
cell "rmcache removes the orphan" $ok "$a"

echo "RETIRE-CELLS pass $pass fail $fail"
[ "$fail" = 0 ]

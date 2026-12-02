#!/bin/sh
# tools/lease.sh — ONE session at a time on the primary tree.
#
#   tools/lease.sh acquire "<purpose>" [--session <id>] [--steal]
#   tools/lease.sh release [--session <id>]
#   tools/lease.sh status
#   tools/lease.sh wait [seconds]        # block until free (default 1800)
#
# WHY. The checked-out branch of the primary tree is SHARED STATE: every
# session's system load reads it, even from a worktree, and a gate
# runs against whatever it holds. Measured 2026-09-03: two sessions each
# switched it to their own branch, one on top of the other, and both
# gated the UNION of their work believing it was theirs alone. A lease
# is the smallest thing that stops that: acquire before switching,
# editing, gating or landing; release after; wait when it is held.
#
# HOW. `mkdir` is atomic on a local filesystem, so the lease is a
# directory. Its `holder` file says who, why and since when. A stale
# lease (older than STALE_HOURS) is reported as such by `status` and may
# be taken with --steal — which prints the previous holder, so a steal is
# never silent. The lease directory is gitignored; it is a fact about
# this machine, not the tree.
set -eu
# ROOT is the PRIMARY checkout — the repository's common directory's parent,
# the same from every worktree — not this script's own checkout. Until
# 2026-10-04 it was the latter, so a worktree's copy of this script kept its
# lease under the WORKTREE's .claude/: a session running it from a worktree
# held a lease no other session could see, and the mutual exclusion failed
# silently (found when tools/land.sh, run from a worktree, landed while the
# primary's lease was held).
ROOT=$(dirname "$(git -C "$(dirname "$0")" rev-parse --path-format=absolute --git-common-dir)")
LEASE="$ROOT/.claude/primary-lease.d"
STALE_HOURS=${LEASE_STALE_HOURS:-6}
cmd=${1:-status}; shift || true
session=${CLAUDE_SESSION_ID:-"$(id -un)@$(hostname -s)"}
steal=no; purpose=""; prev_flag=""
for a in "$@"; do
  case "$prev_flag" in
    session) session=$a; prev_flag=""; continue;;
  esac
  case "$a" in
    --session) prev_flag=session;;
    --steal)   steal=yes;;
    *)         purpose=$a;;
  esac
done
now() { date '+%Y-%m-%d %H:%M:%S'; }
age_hours() {  # of the lease dir, integer hours
  if [ -d "$LEASE" ]; then
    s=$(stat -f '%m' "$LEASE" 2>/dev/null || stat -c '%Y' "$LEASE"); echo $(( ( $(date +%s) - s ) / 3600 ))
  else echo 0; fi
}
show() {
  if [ -d "$LEASE" ]; then
    printf 'HELD  by %s\n' "$(cat "$LEASE/holder" 2>/dev/null | tr '\n' ' ')"
    [ "$(age_hours)" -ge "$STALE_HOURS" ] && echo "      (older than ${STALE_HOURS}h — STALE; acquire --steal names the previous holder)"
    return 1
  else
    echo "FREE"; return 0
  fi
}
case "$cmd" in
  status) show || exit 1;;
  acquire)
    [ -n "$purpose" ] || { echo "acquire needs a purpose" >&2; exit 2; }
    if mkdir "$LEASE" 2>/dev/null; then
      printf 'session=%s\npurpose=%s\nsince=%s\nbranch=%s\n' "$session" "$purpose" "$(now)" "$(git -C "$ROOT" branch --show-current)" > "$LEASE/holder"
      echo "ACQUIRED by $session: $purpose"
    else
      holder=$(cat "$LEASE/holder" 2>/dev/null | tr '\n' ' ')
      if grep -q "session=$session\b" "$LEASE/holder" 2>/dev/null; then
        printf 'purpose=%s\nsince=%s\n' "$purpose" "$(now)" >> "$LEASE/holder"; echo "RENEWED by $session: $purpose"
      elif [ "$steal" = yes ]; then
        echo "STOLEN from: $holder"
        printf 'session=%s\npurpose=%s\nsince=%s\nbranch=%s\nstolen-from=%s\n' "$session" "$purpose" "$(now)" "$(git -C "$ROOT" branch --show-current)" "$holder" > "$LEASE/holder"
        echo "ACQUIRED by $session: $purpose"
      else
        echo "HELD  by $holder"; echo "      wait: tools/lease.sh wait   or, if stale, --steal"; exit 1
      fi
    fi;;
  release)
    if [ ! -d "$LEASE" ]; then echo "already FREE"; exit 0; fi
    if grep -q "session=$session\b" "$LEASE/holder" 2>/dev/null || [ "$steal" = yes ]; then
      rm -rf "$LEASE"; echo "RELEASED by $session"
    else
      echo "NOT YOURS — $(cat "$LEASE/holder" | tr '\n' ' ')"; exit 1
    fi;;
  wait)
    limit=${purpose:-1800}; waited=0
    while [ -d "$LEASE" ] && [ "$waited" -lt "$limit" ]; do sleep 15; waited=$((waited+15)); done
    show;;
  *) echo "usage: tools/lease.sh acquire <purpose>|release|status|wait [s]" >&2; exit 2;;
esac

#!/bin/sh
# tools/worker-events.sh — a worker's lifecycle event, from the shell
# (internal record of 2026-12-17 S6): the step tools/worker-machine.lisp takes on
# data/worker-machine.scxml, written to the worker store.
#
#   tools/worker-events.sh NAME EVENT [KEY=VALUE ...]   # prints the machine's answer
#   . tools/worker-events.sh; worker_event NAME EVENT [KEY=VALUE ...]   # silent
#
# The tools source it and call worker_event at each step they take:
# play-worktree.sh new (launch), mark harvested (harvest), gate (gate.run,
# then gate.green or gate.red with sha= full= pinned=); remote-gate.sh run
# and wait (the same); land-shard.sh (shard.green or shard.red); land.sh
# (merge, then land or refuse.WHY, for each play/ branch a batch's merges
# bring in). A worker says `report' itself, when its REPORT is written; the
# machine's guard may refuse it (internal record of 2026-12-17 S7): a diff from main that
# changes a gate suite needs a pinned full gate GREEN on the tip first
# (repo=, base= and tip= are added from the checkout it is run in).
#
# BEST EFFORT, NEVER IN THE WAY: worker_event always returns 0 and prints
# nothing; the machine's answer is appended to DIR/worker-events.log (and
# kept in WORKER_SAID). A refused step writes nothing to the store.
#   WORKER_EVENTS=off       no event at all (the named downgrade; tests set it)
#   WORKER_EVENTS_DIR       the store, default worker-events/ beside the gate
#                           ledger (${PLAY_LEDGER:-~/play/gate-ledger.tsv})
#   WORKER_MACHINE_ROOT     the tree the machine is loaded from, default the
#                           primary checkout; a tree without
#                           tools/worker-machine.lisp (main before internal record of 2026-12-17)
#                           is skipped silently
#   WORKER_EVENTS_BY        who sends (by=), default the calling tool's name
#
# NOT WORKERS (internal record of 2026-12-18 S3): a worktree made `play-worktree.sh new NAME
# --no-worker' (a batch's, a land shard's, a targeted re-gate's) is listed in
# DIR/not-workers, one name per line, beside the store: worker_event then asks
# nothing for NAME — no image started, nothing written, no log line — for the
# rest of its life and after its worktree is removed (the list outlives the
# worktree's state directory and its register row). `new NAME' without the
# flag takes the name off the list.

worker_events_dir() {
  printf '%s\n' "${WORKER_EVENTS_DIR:-$(dirname "${PLAY_LEDGER:-$HOME/play/gate-ledger.tsv}")/worker-events}"
}

# not_a_worker NAME yes|no: list NAME as not a worker, or take it off the list
not_a_worker() {
  [ "${WORKER_EVENTS:-on}" = off ] && return 0
  nw="$(worker_events_dir)/not-workers"
  if [ "$2" = yes ]; then
    mkdir -p "$(dirname "$nw")" 2>/dev/null && { grep -qxF "$1" "$nw" 2>/dev/null || echo "$1" >> "$nw"; }
  elif [ -f "$nw" ] && grep -qxF "$1" "$nw"; then
    # grep -v of the list's last name outputs nothing and exits 1: under a
    # caller's `set -e' (play-worktree.sh) that would end `new' here
    { grep -vxF "$1" "$nw" || true; } > "$nw.$$"; mv "$nw.$$" "$nw"
  fi
  return 0
}

worker_event() {
  WORKER_SAID=""
  [ "${WORKER_EVENTS:-on}" = off ] && return 0
  [ $# -ge 2 ] || return 0
  grep -qxF "$1" "$(worker_events_dir)/not-workers" 2>/dev/null && return 0
  we_root=${WORKER_MACHINE_ROOT:-$(dirname "$(git -C "$(dirname "$0")" rev-parse --path-format=absolute --git-common-dir 2>/dev/null)" 2>/dev/null)}
  [ -n "$we_root" ] && [ -f "$we_root/tools/worker-machine.lisp" ] || return 0
  we_dir=$(worker_events_dir)
  mkdir -p "$we_dir" 2>/dev/null || return 0
  we_name=$1 we_event=$2; shift 2
  # report is guarded (internal record of 2026-12-17 S7): the guard reads the diff, so the
  # caller's checkout, its base (merge-base with WORKER_BASE, default main)
  # and its tip go with it unless given
  if [ "$we_event" = report ] && ! printf '%s\n' "$@" | grep -q '^tip='; then
    we_repo=$(git rev-parse --show-toplevel 2>/dev/null) && we_tip=$(git rev-parse HEAD 2>/dev/null) &&
      we_base=$(git merge-base HEAD "${WORKER_BASE:-main}" 2>/dev/null) &&
      set -- "$@" "repo=$we_repo" "base=$we_base" "tip=$we_tip"
  fi
  WORKER_SAID=$(cd "$we_root" && CL_SOURCE_REGISTRY="$we_root//:${CL_SOURCE_REGISTRY:-}" \
    sbcl --dynamic-space-size 1024 --non-interactive --load tools/worker-machine.lisp \
      --eval '(worker-machine:main)' --end-toplevel-options step "$we_dir" "$we_name" "$we_event" \
      "by=${WORKER_EVENTS_BY:-$(basename "$0")}" "$@" < /dev/null 2>&1 | grep -a '^WORKER-MACHINE ' | tail -1) || true
  printf '%s\t%s\t%s\t%s\n' "$(date '+%Y-%m-%dT%H:%M:%S')" "$we_name" "$we_event" \
    "${WORKER_SAID:-no answer from $we_root/tools/worker-machine.lisp}" >> "$we_dir/worker-events.log" 2>/dev/null || true
  return 0
}

# run, not sourced: one event, the answer printed
case "$(basename "$0")" in
  worker-events.sh)
    [ $# -ge 2 ] || { sed -n '5,6p' "$0" | sed 's/^# \{0,1\}//'; exit 2; }
    worker_event "$@"
    echo "${WORKER_SAID:-no event (WORKER_EVENTS=off, or no tools/worker-machine.lisp in WORKER_MACHINE_ROOT)}"
    case "$WORKER_SAID" in "WORKER-MACHINE TAKEN "*|"WORKER-MACHINE DUPLICATE "*) exit 0;; *) exit 1;; esac;;
esac

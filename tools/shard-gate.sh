#!/bin/sh
# tools/shard-gate.sh — ONE gate of one commit, its shards on several machines
# (narrative sharded-gate-2026-10).
#
#   tools/shard-gate.sh PLAN [REF] [KEYS...]   # e.g. mac-afl HEAD :include-qt3 t
#
# Each shard of PLAN (data/gate-shards.sexp) runs `run-all :shard :PLAN.SHARD`
# on its host: "local" is a play worktree here (tools/play-worktree.sh gate),
# anything else a remote (tools/remote-gate.sh run/wait, which needs that
# host synced). All shards gate the SAME sha. When every shard has finished,
# their results streams are merged (tools/gate-shards.lisp MERGE-RESULTS):
# one log with run-all's per-suite and TOTAL/STATUS lines, the suite roster
# judged on the UNION. The verdict is that merged STATUS — no shard's own
# GREEN is a verdict.
#
# WHERE EACH SHARD RUNS IS CONFIGURATION, not code: SHARD_HOSTS, from the
# environment or $GATE_CONF (the remote-gate.conf), one PLAN.SHARD=HOST per
# word, e.g.
#   SHARD_HOSTS="mac-afl.mac=local mac-afl.afl=gate-host.local"
# A remote host's GATE_PORT may follow a colon: mac-afl.afl=host:2222.
set -eu

INVOKER=$(cd "$(dirname "$0")/.." && pwd -P)
plan=${1:-}; [ -n "$plan" ] || { sed -n '4,6p' "$0" | sed 's/^# \{0,1\}//'; exit 2; }
shift
ref=HEAD
case "${1:-}" in :*|"") ;; *) ref=$1; shift;; esac
keys="$*"
sha=$(git -C "$INVOKER" rev-parse --verify "$ref^{commit}")
short=$(git -C "$INVOKER" rev-parse --short "$sha")

env_hosts=${SHARD_HOSTS-}
GATE_CONF=${GATE_CONF:-${XDG_CONFIG_HOME:-$HOME/.config}/cl-xml-vocabularies/remote-gate.conf}
# shellcheck disable=SC1090
[ -f "$GATE_CONF" ] && . "$GATE_CONF"
hosts=${env_hosts:-${SHARD_HOSTS:-}}
[ -n "$hosts" ] || { echo "shard-gate: no SHARD_HOSTS (environment or $GATE_CONF)" >&2; exit 2; }

OUT=${TMPDIR:-/tmp}/shard-gate/$plan-$short; mkdir -p "$OUT"
pids=""; remotes=""; results=""
for entry in $hosts; do
  spec=${entry%%=*}; target=${entry#*=}
  case "$spec" in "$plan".*) ;; *) continue;; esac
  shard=${spec#"$plan".}
  name="shard-$plan-$shard-$short"
  if [ "$target" = local ]; then
    PLAY_PLAN=${PLAY_PLAN:-shard-gate $plan} "$INVOKER/tools/play-worktree.sh" new "$name" "$sha" >/dev/null 2>&1 || true
    ( "$INVOKER/tools/play-worktree.sh" gate "$name" $keys :shard ":$spec" > "$OUT/$shard.run" 2>&1 ) &
    pids="$pids $!"
    # play-worktree.sh's own rule: $PLAY_ROOT/.state/NAME (its STATE).
    results="$results ${PLAY_ROOT:-$HOME/play/cl-xml-vocabularies}/.state/$name/gate-results.xml"
  else
    host=${target%%:*}; port=22; case "$target" in *:*) port=${target#*:};; esac
    GATE_HOST=$host GATE_PORT=$port "$INVOKER/tools/remote-gate.sh" run "$name" "$sha" $keys :shard ":$spec" > "$OUT/$shard.start" 2>&1
    remotes="$remotes $host:$port:$name"
  fi
  echo "shard $spec → $target ($name)"
done
[ -n "$pids$remotes" ] || { echo "shard-gate: plan $plan has no shard in SHARD_HOSTS" >&2; exit 2; }

status=0
for p in $pids; do wait "$p" || status=1; done
for r in $remotes; do
  host=${r%%:*}; rest=${r#*:}; port=${rest%%:*}; name=${rest#*:}
  GATE_HOST=$host GATE_PORT=$port "$INVOKER/tools/remote-gate.sh" wait "$name" > "$OUT/$name.wait" 2>&1 || status=1
  results="$results ${TMPDIR:-/tmp}/remote-gate/$name-results.xml"
done
echo "shards finished; merging $(echo $results | wc -w | tr -d ' ') results streams"
echo "$results" > "$OUT/results-files"
qt3=nil; case " $keys " in *" :include-qt3 t "*) qt3=t;; esac
# Pinned to the tree being gated, as every tool that starts sbcl must be
# (script-pins): from a worktree, ASDF would otherwise resolve the PRIMARY.
CL_SOURCE_REGISTRY="$INVOKER//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
# --noinform is a runtime option: it must come before every Lisp option.
sbcl --noinform --non-interactive --eval '(require :asdf)' \
     --load "$INVOKER/tools/gate-shards.lisp" \
     --eval "(let ((files (remove \"\" (uiop:split-string (string-trim '(#\\Space #\\Newline) (uiop:read-file-string \"$OUT/results-files\")) :separator '(#\\Space)) :test #'string=))) (multiple-value-bind (p f s) (cl-xml-vocabularies/gate-shards:merge-results files \"$OUT/merged-results.xml\" #p\"$INVOKER/\" :options (list :include-qt3 $qt3)) (declare (ignore p s)) (sb-ext:exit :code (if (zerop f) 0 1))))" \
     > "$OUT/merged.log" 2>&1 || status=1
grep -a -E "TOTAL: pass|STATUS:|suite-roster" "$OUT/merged.log" | tail -4
echo "merged log: $OUT/merged.log"
exit $status

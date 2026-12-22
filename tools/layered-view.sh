#!/bin/sh
# tools/layered-view.sh — regenerate, refresh or check the layered view
# (tools/layered-view.lisp; internal record of 2026-11-10). Pinned to THIS checkout: ASDF
# resolves its systems here (CL_SOURCE_REGISTRY), never in the primary.
#
#   tools/layered-view.sh regen [--no-memory]  # internal record docs/view/ and CLAUDE.md (the L0); topics.md and topics/ where the memory is
#   tools/layered-view.sh topics [--if-stale]  # topics.md, its group pages and the memory's lint only (the SessionStart hook's)
#   tools/layered-view.sh check                # what the gate's layered-view suite runs
#
# The memory: $LAYERED_VIEW_MEMORY, else the PRIMARY checkout's
# ~/.claude/projects/<its path, / and . as ->/memory/ (a worktree finds its
# primary's through git's common directory) — layered-view:default-memory.
# topics.md (the index) and topics/GROUP.md (its group pages, internal record of 2026-11-11) are
# memory-derived and never committed (.gitignore). --if-stale regenerates them
# when a topic file, the generator or a group page is newer than the index
# (WRITE-TOPICS writes the pages first), or a group page the index names is
# missing; otherwise it is a few finds and no Lisp.
# regen --no-memory finds no memory: it writes no topics.md or topics/ and
# lints none of the memory's kinds — the land shard's auto-fix in a land
# worktree, which judges a commit the memory is not in (internal record of 2026-12-19 S2).
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd -P)
SBCL=${SBCL:-sbcl}

run() {
  CL_SOURCE_REGISTRY="$ROOT//:" "$SBCL" --dynamic-space-size 3072 --noinform --non-interactive \
    --load "$ROOT/tools/layered-view.lisp" --eval "$1"
}

memory_dir() {
  if [ -n "${LAYERED_VIEW_MEMORY:-}" ]; then echo "$LAYERED_VIEW_MEMORY"; return 0; fi
  common=$(git -C "$ROOT" rev-parse --path-format=absolute --git-common-dir 2>/dev/null) || return 0
  primary=$(cd "$common/.." && pwd -P)
  echo "$HOME/.claude/projects/$(printf %s "$primary" | tr '/.' '--')/memory"
}

# every group page the index $1 names is there
pages_present() {
  for p in $(grep -o '](topics/[^)]*\.md)' "$1" | sed 's/^](//; s/)$//'); do
    [ -f "$ROOT/docs/view/$p" ] || return 1
  done
}

MEMORY_KINDS="'(:unreachable :superseded-indexed :superseded-unmarked :reverses-unnamed :superseded-dangling :stub-grown :topic-page-stale)"

case "${1:-}" in
  regen)
    case "${2:-}" in
      (--no-memory) mem=nil;;
      ("") mem="(layered-view:default-memory \"$ROOT/\")";;
      (*) sed -n '5,8p' "$0" >&2; exit 2;;
    esac
    run "(let ((mem $mem))
           (layered-view:generate :root \"$ROOT/\" :out \"$ROOT/docs/view/\" :l0 \"$ROOT/CLAUDE.md\" :memory mem :registries t)
           (layered-view:lint :root \"$ROOT/\" :memory mem :view \"$ROOT/docs/view/\"))" ;;
  topics)
    mem=$(memory_dir)
    [ -n "$mem" ] && [ -d "$mem" ] || exit 0
    t="$ROOT/docs/view/topics.md"
    if [ "${2:-}" = --if-stale ] && [ -f "$t" ] && [ -z "$(find "$mem" -name '*.md' -newer "$t" 2>/dev/null | head -1)" ] \
       && [ ! "$ROOT/tools/layered-view.lisp" -nt "$t" ] && pages_present "$t" \
       && [ -z "$(find "$ROOT/docs/view/topics" -name '*.md' -newer "$t" 2>/dev/null | head -1)" ]; then
      exit 0
    fi
    run "(progn
           (layered-view:write-topics \"$mem/\" \"$t\")
           (dolist (f (let ((*standard-output* (make-broadcast-stream)))
                        (layered-view:lint :root \"$ROOT/\" :memory \"$mem/\" :view \"$ROOT/docs/view/\")))
             (when (member (first f) $MEMORY_KINDS)
               (format t \"layered-view memory lint: ~(~a~) ~a ~a~%\" (first f) (second f) (third f)))))" ;;
  check)
    run "(multiple-value-bind (p f) (layered-view:check) (declare (ignore p)) (uiop:quit (if (zerop f) 0 1)))" ;;
  *)
    sed -n '5,8p' "$0" >&2
    exit 2 ;;
esac

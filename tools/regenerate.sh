#!/bin/sh
# tools/regenerate.sh — WRITERS, NOT CHECKERS (internal record of 2026-12-16): every page
# data/generated-pages.sexp registers written again by its own writer, in
# this checkout's working tree, after a merge.
#
#   tools/regenerate.sh            # mid-merge (`git merge' stopped): resolve the pages, stage them
#   tools/regenerate.sh --commit   # after a merge commit: commit the re-renders, ONE commit
#
# The last line is the verdict (tools/regenerate.lisp): REGENERATE CLEAN,
# STAGED, WRITTEN or COMMITTED (exit 0), or REGENERATE REFUSED, naming the
# page with no writer or the conflicted path that is not a page (exit 1).
# Nothing is written when anything is refused.
#
# WHERE IT RUNS.
#   - tools/githooks/post-merge, after every merge git commits by itself on a
#     branch (not main, not a fast-forward), when the merge changed a page's
#     inputs or writer: `--commit'.
#   - An INTEGRATION MERGE, by hand or by a merge script (the one-liner):
#       git merge --no-ff -m "$MSG" play/B || { tools/regenerate.sh && git commit --no-edit; }
#     A conflict confined to generated pages is resolved by their writers,
#     never by text (.gitattributes marks them -merge: no markers), and the
#     merge concludes with its own message; any other conflict is REFUSED,
#     named, for a person. A merge script without the hooks installed then
#     runs `tools/regenerate.sh --commit' once after the merge commit.
#   - tools/land-shard.sh names it when the generated-pages label is red at
#     landing: the fix is this, on the branch, then a re-gate.
# REGENERATE_SBCL names another sbcl (a test's).
set -eu
ROOT=$(cd "$(dirname "$0")/.." && pwd -P)
# pinned to this checkout (script-pins): the writers resolve their paths
# through ASDF, and an unpinned run from a worktree would render the primary's
CL_SOURCE_REGISTRY="$ROOT//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
commit=nil
case "${1:-}" in
  ("") ;;
  (--commit) commit=t ;;
  (*) sed -n '6,7p' "$0" | sed 's/^# \{0,1\}//'; exit 2 ;;
esac
cd "$ROOT"
log=$(mktemp "${TMPDIR:-/tmp}/regenerate.XXXXXX")
${REGENERATE_SBCL:-sbcl} --dynamic-space-size 3072 --non-interactive \
  --load tools/regenerate.lisp \
  --eval "(regenerate:main :commit $commit :root \"$ROOT/\")" > "$log" 2>&1 || true
grep -a '^REGENERATE ' "$log" || true
last=$(grep -a '^REGENERATE ' "$log" | tail -1)
case "$last" in
  ("REGENERATE CLEAN"*|"REGENERATE STAGED"*|"REGENERATE WRITTEN"*|"REGENERATE COMMITTED"*) rm -f "$log"; exit 0;;
  ("REGENERATE REFUSED"*) rm -f "$log"; exit 1;;
  (*) echo "REGENERATE REFUSED the image gave no verdict (it did not load, or a writer broke it): $log"; exit 1;;
esac

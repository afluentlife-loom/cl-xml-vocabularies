#!/bin/zsh
# tools/clone-gate.sh [log-name] [-- path...] — verify the STAGED
# state, cold, in a local clone.
#
# Why a clone: the primary checkout's "cold" gate reuses warm FASLs, and
# a forward reference hidden by a warm cache shipped once (rung 2 of
# names-as-symbols-2026-08). Why the staged state: what is committed is
# the index, not the working tree (feedback_selective_staging_verification;
# 13 unbuildable commits shipped before that was caught). So: clone HEAD,
# overwrite each staged path with `git show :path`, symlink the ignored
# and untracked corpora, and build from the clone with CL_SOURCE_REGISTRY
# — asserting (PIN) that ASDF actually resolved the clone, not the primary.
# Run from anywhere inside the repo. Log lands in $CLONE_GATE_DIR (default
# $TMPDIR/clone-gate); the last three lines are PIN / TOTAL / STATUS.
#
# PATHSPEC (cut 3, docs/typing-rung-scope.md §12 item 7): this checkout
# is shared between concurrent sessions (git worktrees are forbidden by
# project convention), so `git diff --cached --name-only` reads the
# SHARED index by default — a second session's staged files ride along
# into your clone, unannounced. Verified a mixed index twice in one day
# before this existed. Pass an explicit pathspec after `--` to overlay
# ONLY those paths; anything else currently staged is named in a
# WARNING, not silently swept in or silently dropped. No `--` keeps the
# old whole-index behaviour, for the ordinary single-session case:
#
#   tools/clone-gate.sh                          # whole staged index
#   tools/clone-gate.sh my-run                    # ...named "my-run"
#   tools/clone-gate.sh -- src/a.lisp src/b.lisp   # only these two
#   tools/clone-gate.sh my-run -- src/a.lisp       # named, pathspec'd
set -e
PRIMARY=$(git rev-parse --show-toplevel)
SCR="${CLONE_GATE_DIR:-${TMPDIR:-/tmp}/clone-gate}"; mkdir -p "$SCR"; CLONE="$SCR/clone"

LOG_NAME="gate-clone"
if [[ "$1" != "--" && -n "$1" ]]; then LOG_NAME="$1"; shift; fi
PATHSPEC=()
if [[ "$1" == "--" ]]; then shift; PATHSPEC=("$@"); fi
LOG="$SCR/${LOG_NAME}.log"

cd "$PRIMARY"
STAGED=(${(@f)"$(git diff --cached --name-only)"})
STAGED=("${STAGED[@]:#}")   # drop the empty element an empty index leaves behind

if (( ${#PATHSPEC[@]} == 0 )); then
  OVERLAY=("${STAGED[@]}")
else
  OVERLAY=()
  for p in "${PATHSPEC[@]}"; do
    if (( ${STAGED[(Ie)$p]} )); then
      OVERLAY+=("$p")
    else
      echo "ERROR: $p is in the pathspec but is not staged — nothing to overlay for it" >&2
      exit 1
    fi
  done
  for s in "${STAGED[@]}"; do
    (( ${PATHSPEC[(Ie)$s]} )) || echo "WARNING: staged but NOT in the pathspec, excluded from this clone: $s" >&2
  done
fi

rm -rf "$CLONE"; git -C "$PRIMARY" clone --quiet --local "$PRIMARY" "$CLONE"
# A staged DELETION has no blob: `git show :path` fails, and under `set -e`
# that aborted the whole script -- leaving no log, no gate, and (when the
# caller pipes to `tail`) an exit status of 0. Found 2026-08-30 by the
# first change that deleted tracked files while gating: the run reported
# success and had gated nothing. So each path is classified first, and a
# deletion is APPLIED to the clone rather than fetched from it.
for p in "${OVERLAY[@]}"; do
  if git cat-file -e ":$p" 2>/dev/null; then
    mkdir -p "$CLONE/$(dirname $p)"; git show ":$p" > "$CLONE/$p"; echo "staged blob -> $p"
  else
    rm -f "$CLONE/$p"; echo "staged DELETION -> $p"
  fi
done
# Corpora: IGNORED entries (!!) are brought in whole -- the W3C trees and
# the other clone-separately fixtures. UNTRACKED entries (??) are
# brought in only when they are DIRECTORIES (a corpus not yet in
# .gitignore); an untracked FILE is exactly what this gate must NOT
# see. It verifies the state that will be committed, and an untracked
# src/foo.lisp named by a staged .asd is present in the working tree,
# absent from the commit, and -- before this check -- present in the
# clone too, so the clone built GREEN and the commit did not build
# (review of typing-rung cut 3, 2026-08-23).
#
# HOW each entry arrives is about WRITES (2026-09-30, from
# tools/play-worktree.sh): a symlink is write-through, and some ignored
# entries are GENERATED -- crap-data.sexp, coverage-index.sexp,
# specs/specs.generated.xpr -- so a tool that regenerates one inside the
# clone wrote it into the PRIMARY tree. Only a directory of >= LINK_MIN
# files (the W3C corpora, the ports: too big to copy, read in practice)
# is symlinked; everything else is an APFS clone (cp -c: no bytes
# copied, writes stay in the clone), falling back to a plain copy off
# APFS.
LINK_MIN=${CLONE_GATE_LINK_MIN:-200}
bring() {
  local src="$PRIMARY/${1%/}" t="$CLONE/${1%/}"
  [ -e "$t" ] && return
  mkdir -p "$(dirname "$t")"
  if [[ -d "$src" ]] && (( $(find "$src" -type f | head -$LINK_MIN | wc -l) >= LINK_MIN )); then
    ln -s "$src" "$t"
  else
    cp -cR "$src" "$t" 2>/dev/null || cp -R "$src" "$t"
  fi
}
for e in $(git status --ignored --short | awk '/^!!/{print $2}'); do
  bring "$e"
done
for e in $(git status --short | awk '/^\?\?/{print $2}'); do
  if [[ -d "$PRIMARY/${e%/}" ]]; then
    bring "$e"
  else
    echo "WARNING: untracked file NOT in the clone (it would not be in the commit either): $e" >&2
  fi
done
cd "$CLONE"
# The PIN asserts the clone's OWN path, resolved the way ASDF will see
# it (TMPDIR on macOS is a /var -> /private/var symlink). Cut 3 shipped
# it asserting the literal "scratchpad/clone/", which only holds when
# CLONE_GATE_DIR happens to be so named -- under the default
# $TMPDIR/clone-gate the PIN failed and the gate read RED for a reason
# that had nothing to do with the code.
CLONE_REAL="$(cd "$CLONE" && pwd -P)/"
CL_SOURCE_REGISTRY="$CLONE//:" sbcl --dynamic-space-size 3072 --non-interactive \
  --eval '(load "tools/verify-everything.lisp")' \
  --eval "(let ((d (namestring (truename (asdf:system-source-directory \"cl-xml-vocabularies\"))))) (format t \"~&PIN ~a~%\" d) (assert (string= d \"$CLONE_REAL\") () \"PIN: ASDF resolved ~a, not the clone ~a\" d \"$CLONE_REAL\"))" \
  --eval '(cl-xml-vocabularies/verify:run-all :include-qt3 t)' > "$LOG" 2>&1 || true
grep -E '^PIN|TOTAL: pass|STATUS:' "$LOG" | tail -3

#!/bin/sh
# tools/grep-why.sh — a DELIBERATE search (internal record of 2026-11-15): the fast path for when
# plain search is the right tool, taken on purpose and on the record.
#
#   tools/grep-why.sh KIND "WHY" -- grep|egrep|fgrep|rg|ack|find ARGS...
#   tools/grep-why.sh --gap KIND "WHY" [-- CONTEXT...]   # a gap that is not a search (internal record of 2026-11-15)
#   tools/grep-why.sh --report [--all]     # the uses, for judging the instruments
#   tools/grep-why.sh --kinds
#
# Every question about the Lisp source has a structural instrument (the L0's
# list; internal record docs/view/index.md), and a bare grep over it is the smell the project
# hook names. Some searches are still right: a log, a grammar, a Swift file,
# a sweep where structure does not matter, or a question no instrument
# answers yet. This wrapper runs ONE such search, unchanged (its output and
# exit status are the command's), after it has been given:
#   KIND   why no instrument is used, one of the kinds below;
#   WHY    the reason in a few words: what is searched for, and why this way.
# Each use appends one row to the log in the repository's shared git
# directory (one log for every worktree, never committed): the time, the
# session, the kind, the exit status, the lines printed, the milliseconds,
# the directory, the reason and the command. The project grep hook stays
# quiet for this path; the log is how the quiet is paid for.
#
# THE KINDS. The first two are the instruments' gaps; with lapse, --report lists
# them in full:
#   no-instrument      a Lisp question no instrument answers (searched
#                      internal record docs/view/index.md first): a missing instrument
#   instrument-failed  an instrument exists but failed, was too slow, or was
#                      wrong here: say which, and how
#   non-lisp           the target is not Lisp source (logs, shell, grammars,
#                      XML as text, Swift, Rust): no instrument expected
#   bulk               a mechanical count or sweep over many files, where
#                      the hit lines are the answer and structure is not
#   literal            a literal string in prose (comments, docs, messages)
#   lapse              a plain search or text edit where an instrument would
#                      have answered: logged, so a habit shows as a count
#
# THE GAP LOG (internal record of 2026-11-15). The rules say "log the gap" once a search for an
# instrument has failed; this log is where. A gap that is not a search (an
# editor's refusal, an instrument that would not load) is logged with --gap,
# which runs nothing: its command column reads "gap:" and the CONTEXT given.
#
# Pipe its output as you would the bare command's: the wrapper runs only
# the search, so a pipeline after it is outside the record.
set -eu

script_dir=$(cd "$(dirname "$0")" && pwd -P)
common=$(git -C "$script_dir" rev-parse --path-format=absolute --git-common-dir)
LOG=${GREP_WHY_LOG:-$common/grep-why.tsv}
KINDS="no-instrument instrument-failed non-lisp bulk literal lapse"

die() { echo "grep-why: $*" >&2; exit 2; }
usage() { sed -n '5,8p' "$0" | sed 's/^# \{0,1\}//' >&2; echo "kinds: $KINDS" >&2; exit 2; }
now_ms() { perl -MTime::HiRes=time -e 'printf "%d", time * 1000'; }
flat() { printf '%s' "$1" | tr '\t\n\r' '   '; }

case "${1:-}" in
  --kinds) echo "$KINDS"; exit 0;;
  --report)
    [ -f "$LOG" ] || { echo "no uses logged yet ($LOG)"; exit 0; }
    all=${2:-}
    awk -F'\t' -v all="$all" '
      NR == 1 { next }
      { n++; kind[$3]++; sess[$2]++; if ($4 == "-") gaps++
        if ($3 == "no-instrument" || $3 == "instrument-failed" || $3 == "lapse") gap[++g] = $1 "  " $3 "  " $8 "\n      " $9
        r = tolower($8); reason[r]++
        split($9, w, " "); tool[w[1]]++ }
      END {
        printf "%d rows: %d deliberate searches, %d gaps logged with --gap; %d sessions\n\nby kind:\n", n, n - gaps, gaps, length(sess)
        for (k in kind) printf "  %-18s %d\n", k, kind[k]
        printf "\nby tool:\n"; for (t in tool) printf "  %-18s %d\n", t, tool[t]
        printf "\nthe instruments'\'' gaps and the lapses (%d):\n", g
        from = (all == "--all" || g <= 20) ? 1 : g - 19
        for (i = from; i <= g; i++) printf "  %s\n", gap[i]
        printf "\nreasons given more than once:\n"
        for (r in reason) if (reason[r] > 1) printf "  %3d  %s\n", reason[r], r
      }' "$LOG"
    exit 0;;
  --gap)
    kind=${2:-}; why=${3:-}
    case " $KINDS " in *" $kind "*) ;; *) die "unknown kind '$kind' (one of: $KINDS)";; esac
    [ "$(printf '%s' "$why" | wc -w | tr -d ' ')" -ge 3 ] || die "give the reason in a few words (3 or more)"
    shift 3 2>/dev/null || shift $#
    [ "${1:-}" = -- ] && shift
    [ -f "$LOG" ] || printf 'utc\tsession\tkind\texit\tlines\tms\tcwd\twhy\tcommand\n' > "$LOG"
    printf '%s\t%s\t%s\t-\t-\t-\t%s\t%s\t%s\n' \
      "$(date -u +%Y-%m-%dT%H:%M:%SZ)" "${CLAUDE_CODE_SESSION_ID:--}" "$kind" \
      "$(flat "$PWD")" "$(flat "$why")" "$(flat "gap: $*")" >> "$LOG"
    echo "logged: $kind"
    exit 0;;
  ""|-h|--help) usage;;
esac

kind=$1; why=${2:-}
[ $# -ge 4 ] && [ "$3" = -- ] || usage
shift 3
case " $KINDS " in *" $kind "*) ;; *) die "unknown kind '$kind' (one of: $KINDS)";; esac
[ "$(printf '%s' "$why" | wc -w | tr -d ' ')" -ge 3 ] || die "give the reason in a few words (3 or more): what is searched for, and why this way"
case "$(basename "$1")" in
  grep|egrep|fgrep|rg|ack|find) ;;
  *) die "'$1' is not a search command (grep, egrep, fgrep, rg, ack, find)";;
esac

out=$(mktemp "${TMPDIR:-/tmp}/grep-why.XXXXXX")
trap 'rm -f "$out"' EXIT
t0=$(now_ms)
status=0
"$@" > "$out" || status=$?
ms=$(( $(now_ms) - t0 ))
lines=$(wc -l < "$out" | tr -d ' ')
cat "$out"

[ -f "$LOG" ] || printf 'utc\tsession\tkind\texit\tlines\tms\tcwd\twhy\tcommand\n' > "$LOG"
cmd=""; for a in "$@"; do case "$a" in *[[:space:]]*|"") cmd="$cmd '$a'";; *) cmd="$cmd $a";; esac; done
printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' \
  "$(date -u +%Y-%m-%dT%H:%M:%SZ)" "${CLAUDE_CODE_SESSION_ID:--}" "$kind" "$status" "$lines" "$ms" \
  "$(flat "$PWD")" "$(flat "$why")" "$(flat "${cmd# }")" >> "$LOG"
exit "$status"

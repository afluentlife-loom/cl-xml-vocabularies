#!/bin/sh
# tools/home-url-scan.sh — no hosting service, organisation or account is
# written into more than ONE place per repository.
#
#   tools/home-url-scan.sh DIR [ALLOWLIST]
#
#   DIR        a repository: a checkout (its TRACKED files are scanned) or a
#              plain tree, such as the snapshot builder's (every file)
#   ALLOWLIST  default: tools/home-url-allowlist.txt beside this script
#
# David, 2026-10-22, of the project's public home: "make sure urls are system
# agnostic" (the READMEs had named one organisation; the repositories have
# since moved to another, and may move again). So moving home is ONE edit per
# repository, and the edit is in its DECLARED PLACE: the primary .asd (the
# top-level NAME.asd that defines the system NAME), on its :homepage,
# :source-control, :bug-tracker or :mailto lines. ASDF and Quicklisp read
# those fields already, so a public Common Lisp library declares its home
# there whatever else it does; any other file would be a second place to keep
# in step with it. The prose (README, NOTICE, SECURITY.md, docs) names the
# home in words ("the :homepage of NAME.asd"; the sibling repositories "beside
# this one, under the same home") and links inside the repository relatively.
#
# A HOST URL is a concrete hosting organisation or account: github.com/<org>
# (codeload. and gist. included), raw.githubusercontent.com/<org>, gitlab.*,
# bitbucket.org/<org>, codeberg.org/<org>, git.sr.ht/~<org>, a clickr/ or
# afluentlife-loom path, an SSH remote (git@<host>:<org>, ssh://<host>). A
# template like those, or github.com/~a, names no one and is not a hit.
#
# Every hit outside the declared place must be allowed by the allowlist: a
# third-party source that IS the source (a spec, a test suite's upstream, a
# library the code was compared with), one entry per line, TAB-separated:
#   REPO  PATH-GLOB  URL-REGEX  REASON
# REPO is the primary .asd's name or *; PATH-GLOB a shell glob on the
# repository-relative path; URL-REGEX an extended regex the hit must match
# (case-insensitive). An entry that matched nothing is reported (UNUSED), not
# failed: a published tree drops files the development tree keeps.
#
# Output: one line per violation, FILE:LINE: URL, then the summary
#   home-url-scan REPO: H hits, A allowed, D declared, V violations
# Exit: 0 clean · 1 violations · 2 usage (no primary .asd found) · 3 git grep could not search ·
#       4 skipped, this git has no PCRE (git grep -P), the reason on a SKIP line.
DIR=$1
HERE=$(cd "$(dirname "$0")" && pwd -P)
ALLOW=${2:-$HERE/home-url-allowlist.txt}
[ -d "$DIR" ] || { echo "usage: $0 DIR [ALLOWLIST]"; exit 2; }
DIR=$(cd "$DIR" && pwd -P)

# The declared place: the top-level NAME.asd that defines the system NAME.
# When several do (cl internal record of 2026-12-03 gave cl-xml-vocabularies-contrib.asd a
# primary system of its own, for Quicklisp's release install), the SHORTEST
# name is the repository's: the others extend it, and `-' sorting before
# `.' had made the contrib file the first found.
REPO=""
for f in "$DIR"/*.asd; do
  [ -f "$f" ] || continue
  n=$(basename "$f" .asd)
  if grep -q -i -E "defsystem[[:space:]]+(#?:|\")$n([[:space:]\"]|\$)" "$f"; then
    if [ -z "$REPO" ] || [ ${#n} -lt ${#REPO} ]; then REPO=$n; fi
  fi
done
[ -n "$REPO" ] || { echo "home-url-scan: no primary .asd (NAME.asd defining NAME) in $DIR"; exit 2; }
DECLARED="$REPO.asd"

PATTERN='(?:https?://)?(?:[a-z0-9-]+\.)?github\.com/[A-Za-z0-9_.-]+|raw\.githubusercontent\.com/[A-Za-z0-9_.-]+|gitlab\.[a-z]+(?:/[A-Za-z0-9_.-]+)?|bitbucket\.org/[A-Za-z0-9_.-]+|codeberg\.org/[A-Za-z0-9_.-]+|git\.sr\.ht/~[A-Za-z0-9_.-]+|\bclickr/[A-Za-z0-9_.-]*|afluentlife-loom|git@[A-Za-z0-9.-]+:[A-Za-z0-9_.~-]+|ssh://[A-Za-z0-9][^[:space:]"'"'"'<>)]*'

# The git that searches: HOME_URL_GIT, or git. The gate's suite points it at
# a stub to test the two refusals below without touching this host's git.
GIT=${HOME_URL_GIT:-git}

# Can this git search with -P at all? An Apple git built without PCRE
# refuses: "fatal: cannot use Perl-compatible regexes when not compiled with
# USE_LIBPCRE". That host cannot run the scan, which says nothing about the
# tree: SKIP, its reason, exit 4, no summary (internal record of 2026-11-05 S9, internal record of 2026-11-05 Q6). A
# probe that fails any other way is a failure: exit 3. The probe's pattern
# must NEED PCRE: Apple's git takes a plain literal under -P without one (it
# searches it as a fixed string), so `probe' passed the probe and the scan
# itself then died, exit 128 — the x86-64 Intel Mac's home-url RED (internal record of 2026-11-18 S1). A
# lookahead is PCRE or nothing.
P=$(mktemp -d); echo probe > "$P/probe"
(cd "$P" && "$GIT" grep --no-index -q -P 'pro(?=be)' -- probe) 2> "$P/err"; prc=$?
perr=$(head -n 1 "$P/err"); rm -rf "$P"
if [ "$prc" -gt 1 ]; then
  if printf '%s\n' "$perr" | grep -q -i -E 'perl-compatible|pcre'; then
    echo "home-url-scan: SKIP — this git cannot search with -P (no PCRE): $perr"
    exit 4
  fi
  echo "home-url-scan: git grep -P could not run (exit $prc): $perr" >&2
  exit 3
fi

# git grep exits 1 for "no match" and 2 or more when it could not search.
# That is a refusal, never a clean scan: exit 3 with no summary line, which
# the gate counts as one failure.
if [ "$("$GIT" -C "$DIR" rev-parse --show-toplevel 2>/dev/null)" = "$DIR" ]; then
  HITS=$("$GIT" -C "$DIR" grep -I -n -o -i -P "$PATTERN" -- .); rc=$?
else
  HITS=$(cd "$DIR" && "$GIT" grep --no-index -I -n -o -i -P "$PATTERN" -- .); rc=$?
fi
if [ "$rc" -gt 1 ]; then
  echo "home-url-scan: git grep could not search $DIR (exit $rc)" >&2
  exit 3
fi

T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
grep -v -E '^[[:space:]]*(#|$)' "$ALLOW" 2>/dev/null > "$T/allow"
: > "$T/used"
h=0; a=0; d=0; v=0
# the hits arrive as PATH:LINE:URL; a path holds no colon in these trees
printf '%s\n' "$HITS" | {
  while IFS= read -r hit; do
    [ -n "$hit" ] || continue
    h=$((h+1))
    p=${hit%%:*}; rest=${hit#*:}; ln=${rest%%:*}; url=${rest#*:}
    if [ "$p" = "$DECLARED" ] &&
       sed -n "${ln}p" "$DIR/$p" | grep -q -i -E '^[[:space:]]*:(homepage|source-control|bug-tracker|mailto)[[:space:]]'; then
      d=$((d+1)); continue
    fi
    ok=""; i=0
    while IFS='	' read -r er eg ex reason; do
      i=$((i+1))
      case "$REPO" in $er) ;; *) continue ;; esac
      case "$p" in $eg) ;; *) continue ;; esac
      if printf '%s\n' "$url" | grep -q -i -E -- "$ex"; then ok=$i; break; fi
    done < "$T/allow"
    if [ -n "$ok" ]; then a=$((a+1)); echo "$ok" >> "$T/used"
    else v=$((v+1)); echo "$p:$ln: $url"; fi
  done
  i=0
  while IFS='	' read -r er eg ex reason; do
    i=$((i+1))
    case "$REPO" in $er) ;; *) continue ;; esac
    grep -q -x "$i" "$T/used" || printf 'UNUSED allowlist entry: %s\t%s\t%s\n' "$er" "$eg" "$ex"
  done < "$T/allow"
  echo "home-url-scan $REPO: $h hits, $a allowed, $d declared, $v violations"
  [ "$v" -eq 0 ]
}

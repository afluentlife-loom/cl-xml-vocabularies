#!/bin/sh
# tools/public-snapshot.sh — a fresh single-commit bare repository whose tree
# is a source repository's tip MINUS the paths in NOT_PUBLISHED below.
#
#   tools/public-snapshot.sh NAME SOURCE-DIR PRIVATE [PUB-ROOT]
#
#   NAME        the snapshot's name: PUB-ROOT/NAME.git (PUB-ROOT default ~/play/pub)
#   SOURCE-DIR  a checkout (or worktree) of the repository; its HEAD is the tip
#   PRIVATE     the private pattern list (KIND<TAB>REGEX lines: machine names,
#               client names, the account's addresses), a file OUTSIDE
#               SOURCE-DIR; there is no default, and none is in the tree
#
# Nothing is pushed and no remote is configured. The tip is `git archive`d to a
# temporary directory, the excluded paths are removed there, and the rest is
# indexed INTO THE NEW repository, so the source's .git gains no ref and no
# object. Before the one commit is made, the written tree is checked against
# the tip: `ls-tree -r` of the snapshot must equal `ls-tree -r` of the tip with
# exactly the excluded paths dropped (same paths, modes and blob ids), else
# exit 3. The commit's author and committer are set here, explicitly, not
# taken from the machine's git configuration.
#
# The published tree is then scanned for host URLs (tools/home-url-scan.sh,
# beside this script): a hosting service, organisation or account written
# anywhere but the repository's declared place (its primary .asd's :homepage
# / :source-control) and not on the allowlist refuses the build, before any
# repository is created (David, 2026-10-22: "make sure urls are system
# agnostic").
#
# A SCAN THAT DID NOT RUN IS NOT A CLEAN SCAN, AND NOT A VIOLATION. The scan
# needs a PCRE search (git grep -P); a git without PCRE (Apple's) makes it
# SKIP, its exit 4. Until internal record of 2026-11-22 every non-zero exit here read `HOST URL
# OUTSIDE THE DECLARED PLACE', so on such a host the build refused naming a
# violation nobody had searched for (internal record of 2026-11-21 F1). Now (decision of 2026-11-21) a SKIP
# is searched again with perl, tools/git-grep-perl.sh as the scan's git
# (HOME_URL_GIT), and only a scan that still could not run refuses — under
# its own name and exit, 5. SNAPSHOT_PERL names the perl (default perl); one
# that is not there leaves the SKIP standing.
#
# DATES AND HARDWARE (internal record of 2026-12-08, decision of 2026-12-06). The ids file the rewrite
# reads carries each dropped record's opened date and each register row's
# date (decision-N), read from the tip; tools/snapshot-citations.pl then
# writes a record id or a decision number in prose as its date, and a
# machine name as its hardware (tools/snapshot-hardware.txt).
#
# THE CITATIONS (internal record of 2026-11-30, decision of 2026-11-29). The shipped code and docs cite
# the process record NOT_PUBLISHED drops (record ids, internal record docs/investigations/,
# internal record docs/rules.md, internal record docs/view/ paths). In the published tree each citation in a
# PROSE position — Markdown and text, comments, Lisp strings and XML text
# with whitespace in them — reads "internal record plan-NNNN" (a path into
# the record, "internal record PATH"), written by tools/snapshot-citations.pl
# from the ids of the records dropped; an identifier (a symbol, a string or
# text with no whitespace, an attribute value) is left as it is, since the
# code may read it. The rewrite is then checked: every changed file's code
# skeleton is the tip's, a second rewrite changes nothing, no prose citation
# is left unrewritten — else exit 7. The development tree is never touched.
#
# LINKED DECISION NUMBERS (internal record of 2026-12-08, decision of 2026-12-08). A decision number in
# prose may be a link to its register row as a rev: URI at a development
# commit, which the published repository (one commit, made here) does not
# have. After the citations, tools/snapshot-citations.pl revmap maps each
# such link to a commit of an already published repository whose row has
# the same bytes — the repositories SNAPSHOT_REV_REPOS names (space
# separated), default every PUB-ROOT/*.git — and a link none carries
# refuses the build, exit 8, each named, before any repository is created.
# While the register is held (decision of 2026-12-14; THE REGISTER HELD, below) no
# link is mapped: the rewrite has written each as its row's date.
#
# THE HYGIENE SCAN (internal record of 2026-11-30, decision of 2026-11-29), beside the host-URL scan:
# tools/snapshot-hygiene.lisp over the published tree — home paths, LAN host
# names, credential shapes, and every kind the PRIVATE list names (its host,
# client and person patterns), a private finding counted, never shown. A
# generic hit is allowed only by tools/snapshot-hygiene-allow.txt
# (SNAPSHOT_HYGIENE_ALLOW names another, for the gate's pins); any other
# finding refuses the build, exit 6, before any repository is created.
#
# THE TREE CHECK below holds a rewritten path to the bytes the rewrite wrote
# and every other path to the tip's blob: the files that differ from the tip
# are exactly the ones the rewrite names.
#
# ADDED FILES (decision of 2026-11-30, internal record of 2026-12-01). SNAPSHOT_ADD, lines of PATH=FILE,
# adds FILE's bytes at PATH in the published tree: the five sibling
# libraries without licence text are published with heddle's MIT LICENSE
# until their own repositories carry it. An added PATH the tip already has
# is refused (a snapshot adds, never replaces), as is a FILE that is not a
# readable file. Each added file is scanned with the rest, held by the tree
# check to the bytes given, printed (`added: PATH') and named in the
# commit's message, so the snapshot says what it carries that the source
# does not.
#
# Exit: 0 built · 2 refused (the snapshot exists; usage: no private list, or
#       one inside SOURCE-DIR; SNAPSHOT_REGISTER neither held nor
#       published; an added PATH the tip has or NOT_PUBLISHED names, or a
#       FILE missing) · 3 tree mismatch ·
#       4 host URL outside the declared place · 5 the host-URL scan did not
#       run (skipped: no PCRE search, perl's included; or failed), so the tree
#       was not scanned · 6 a hygiene finding · 7 the citation rewrite's
#       check failed · 8 a decision link no published commit carries (the
#       register held: a link to it the rewrite did not date).
#
# THE TREE CHECK holds the written tree to the tip minus NOT_PUBLISHED both
# ways: equal to the tip's entries less exactly the dropped paths, and no
# written path one NOT_PUBLISHED names (decision of 2026-11-21: the second half is what
# pins the excluded directories, whatever the drop loop did).
#
# NOT_PUBLISHED. The agent files are not shipped (David, 2026-10-22: "I'd talk
# about the CLAUDE.md perhaps rather than ship ours - Anyone who might be
# interested should think about folding in whatever ideas they could take away
# with their own"); docs/how-this-is-built.md describes the ideas instead. They
# stay in the development history; only the published tree leaves them out.
# The list, one shell glob per line, matched against each tracked path:
#   CLAUDE.md, */CLAUDE.md     the agents' operating rules; the nested ones are
#   AGENTS.md, */AGENTS.md     symlinks to the directory's README.md, which ships
#   .claude/*                  harness settings, hooks, skills
#   tools/literate-edit-guard.sh, tools/literate-validate-hook.sh,
#   tools/lisp-edit-guard.sh   hook scripts that only .claude/settings.json runs
#   docs/saxon-ee-answers/*    Saxon-EE's outputs, recorded as an oracle:
#                              Saxonica's terms on publishing them are unread
#                              (decision of 2026-11-21, internal record of 2026-11-21 R3)
#   internal record docs/investigations/*      the process record: hosts, worker directories,
#                              home paths, client names (decision of 2026-11-21, R2)
#   docs/decisions/register.md, docs/decisions/*.xsl, docs/decisions/queue.md,
#   docs/decisions/defaults.md the register's private pages and stylesheets
#                              (decision of 2026-12-08, internal record of 2026-12-08). The register itself
#                              (register.xml), its grammar and its front page
#                              publish (decision of 2026-12-08, internal record of 2026-12-08) once the
#                              register is released (THE REGISTER HELD, below);
#                              the page a decision, docs/decisions/N.md, is
#                              not tracked: it is added by SNAPSHOT_ADD at
#                              publication from tools/register-render.lisp's
#                              BUILD. Until internal record of 2026-12-08 the whole directory was
#                              dropped (decision of 2026-12-06, internal record of 2026-12-06).
#   internal record docs/rules.md, internal record docs/view/*the sources of the agent view the dropped
#                              CLAUDE.md is generated from (decision of 2026-11-21, R2)
#   experiments/*              spikes and labs nothing loads or tests: the
#                              account's home path is in 14 of them (decision
#                              739, internal record of 2026-11-22 R2); src/ and test/ comments that
#                              name a lab file cite what is not shipped
#   docs/*-brief.md            the briefs and review briefs: written to an agent,
#                              not a reader (decision of 2026-12-06, internal record of 2026-12-08; internal record of 2026-12-06
#                              R1). The working documents a reader may still
#                              want are published apart: the dated reports in
#                              docs/history/, the scope and design documents
#                              declared contributor pages (tools/audience-lint-scan.lisp)
#   specs/*                    the converted copies of the specifications
#                              (W3C, QT4 CG, IETF and others): publishing any
#                              copy is David's decision, per its licence
#                              (decision of 2026-11-30, internal record of 2026-12-01; internal record of 2026-11-30 F4 found
#                              them shipped). Nothing shipped needs one to
#                              load; the literate server links the canonical
#                              URLs and reads the digest-pinned cache
#                              (internal record of 2026-11-30)
#   docs/restricted-quotations/* the verbatim words of sources whose terms
#                              forbid publishing them (the Unicode Standard and
#                              its Terms of Use: 3(b)(1)), each keyed to the
#                              published code site that cites, describes and
#                              cautions instead, and verified there against
#                              the tracked copy (decision of 2026-12-10, internal record of 2026-12-10;
#                              docs/contributing/citing-sources.md)
# The shipped tree then holds docs that cite records it does not carry, and
# tools whose inputs it lacks (tools/layered-view.sh reads internal record docs/rules.md;
# tools/saxon-ee-*.lisp read docs/saxon-ee-answers/): a stranger's gate is
# not this one's (internal record of 2026-11-22).
#
# THE REGISTER HELD (decision of 2026-12-14, internal record of 2026-12-14). Decision of 2026-12-08 publishes the
# register after David has reviewed its first published render; until that
# review, the register is HELD: REGISTER below is `held', and REGISTER_HELD
# (the whole of docs/decisions/: register.xml, register.rnc, README.md and
# anything added there) joins NOT_PUBLISHED for this run. NOT_PUBLISHED
# itself keeps decision of 2026-12-08's list, so the lints that read it
# (tools/audience-lint-scan.lisp, tools/spec-licence-check.lisp) still hold the
# register's front page to the published standard. While the register is
# held, a decision number linked to its row ([decision N](rev:...register.xml
# #...) in prose; LINKED DECISION NUMBERS above) is written as its row's
# date, "decision of DATE", by the citation rewrite (its ids carry the line
# `register<TAB>held'), and its three checks hold as for any citation; a
# register link the rewrite does not date (an HTML anchor, whose markup the
# code skeleton keeps) refuses, exit 8, in revmap --held. An added PATH under
# a held directory is refused (exit 2). THE RELEASE OF THE REGISTER is one
# edit: the default of REGISTER below becomes `published'; the builder then
# behaves as before decision of 2026-12-14 (the register ships, REVMAP maps each link
# or refuses it). SNAPSHOT_REGISTER=held|published overrides the default for
# one run (the gate's pins run both); any other value is a usage refusal.
# The 0.2.0 snapshot was built with the register held.
REGISTER=${SNAPSHOT_REGISTER:-held}
REGISTER_HELD='docs/decisions/*'
NOT_PUBLISHED='CLAUDE.md
*/CLAUDE.md
AGENTS.md
*/AGENTS.md
.claude/*
tools/literate-edit-guard.sh
tools/literate-validate-hook.sh
tools/lisp-edit-guard.sh
docs/saxon-ee-answers/*
docs/investigations/*
docs/decisions/register.md
docs/decisions/*.xsl
docs/decisions/queue.md
docs/decisions/defaults.md
docs/rules.md
docs/view/*
experiments/*
docs/*-brief.md
specs/*
docs/restricted-quotations/*'
AUTHOR_NAME='David Hart'
AUTHOR_EMAIL='david@afluentlife.com'

set -e
NAME=${1:-}; SRC=${2:-}; PRIVATE=${3:-}; PUBROOT=${4:-$HOME/play/pub}
[ -n "$NAME" ] && [ -d "$SRC" ] && [ -f "$PRIVATE" ] && [ -r "$PRIVATE" ] ||
  { echo "usage: $0 NAME SOURCE-DIR PRIVATE [PUB-ROOT] (PRIVATE: the private pattern list, outside SOURCE-DIR)"; exit 2; }
PRIVATE=$(cd "$(dirname "$PRIVATE")" && pwd -P)/$(basename "$PRIVATE")
case "$PRIVATE" in "$(cd "$SRC" && pwd -P)"/*)
  echo "REFUSING: the private pattern list $PRIVATE is inside $SRC — it is kept outside every tree"; exit 2 ;; esac
case $REGISTER in
  held) NOT_PUBLISHED="$NOT_PUBLISHED
$REGISTER_HELD"
        echo "public-snapshot: the decisions register is held (decision 2486): $REGISTER_HELD is not published, a linked decision number is written as its date" ;;
  published) ;;
  *) echo "usage: SNAPSHOT_REGISTER is held or published, not $REGISTER"; exit 2 ;;
esac
PUB=$PUBROOT/$NAME.git
[ -e "$PUB" ] && { echo "REFUSING: $PUB exists"; exit 2; }
TIP=$(git -C "$SRC" rev-parse HEAD)

excluded() { # PATH -> 0 when NOT_PUBLISHED names it
  echo "$NOT_PUBLISHED" | while IFS= read -r g; do
    case "$1" in $g) echo y; break ;; esac
  done | grep -q y
}

W=$(mktemp -d); L=$(mktemp -d)
trap 'rm -rf "$W" "$L"' EXIT
git -C "$SRC" archive HEAD | tar -x -C "$W"
git -C "$SRC" ls-tree -r --full-tree HEAD > "$L/tip"
: > "$L/dropped"; : > "$L/expected"
while IFS= read -r line; do
  p=${line#*	}
  if excluded "$p"; then echo "$p" >> "$L/dropped"; rm -f "$W/$p"
  else echo "$line" >> "$L/expected"; fi
done < "$L/tip"
find "$W" -depth -type d -empty -delete
# The added files: refused before anything is scanned or built.
: > "$L/added"
if [ -n "${SNAPSHOT_ADD:-}" ]; then
  echo "$SNAPSHOT_ADD" | while IFS= read -r a; do
    [ -n "$a" ] || continue
    p=${a%%=*}; f=${a#*=}
    if [ -z "$p" ] || [ "$p" = "$a" ] || [ ! -f "$f" ] || [ ! -r "$f" ]; then
      echo "REFUSING: SNAPSHOT_ADD entry $a is not PATH=FILE with FILE a readable file"; exit 2; fi
    if cut -f2- "$L/tip" | grep -qx -F "$p"; then
      echo "REFUSING: SNAPSHOT_ADD would replace $p, which the tip has: a snapshot adds, never replaces"; exit 2; fi
    if excluded "$p"; then
      echo "REFUSING: SNAPSHOT_ADD would add $p, which NOT_PUBLISHED names (the register: $REGISTER)"; exit 2; fi
    mkdir -p "$(dirname "$W/$p")"; cp "$f" "$W/$p"
    printf '100644 blob %s\t%s\n' "$(git hash-object "$W/$p")" "$p" >> "$L/added"
  done || exit 2
  # ls-tree -r's order is the paths' bytes
  cat "$L/added" >> "$L/expected"
  perl -e 'print sort { (split /\t/, $a, 2)[1] cmp (split /\t/, $b, 2)[1] } <>' "$L/expected" > "$L/expected.s" &&
    mv "$L/expected.s" "$L/expected"
fi
HERE=$(cd "$(dirname "$0")" && pwd -P)
rc=0; sh "$HERE/home-url-scan.sh" "$W" || rc=$?
if [ "$rc" -eq 4 ] && command -v "${SNAPSHOT_PERL:-perl}" > /dev/null 2>&1; then
  echo "public-snapshot: the scan's git has no PCRE; searching again with perl (tools/git-grep-perl.sh)"
  rc=0; HOME_URL_GIT="$HERE/git-grep-perl.sh" sh "$HERE/home-url-scan.sh" "$W" || rc=$?
fi
case $rc in
  0) ;;
  1) echo "HOST URL OUTSIDE THE DECLARED PLACE $NAME: not built"; exit 4 ;;
  4) echo "HOST-URL SCAN SKIPPED $NAME: no PCRE search could run (git's or perl's), the tree was not scanned: not built"; exit 5 ;;
  *) echo "HOST-URL SCAN FAILED $NAME (its exit $rc): the tree was not scanned: not built"; exit 5 ;;
esac

# The citations: the records dropped, by id and by file name; the rewrite,
# its originals kept in $L/orig, and its check.
PERL=${SNAPSHOT_PERL:-perl}
{ sed -n -E 's|^docs/investigations/([a-z]+-[0-9]+)([-./].*)?$|\1|p' "$L/dropped" | sort -u |
  while IFS= read -r id; do
    f=$(grep -m1 -E "^docs/investigations/$id-[^/]*\.xml$" "$L/dropped" || true); d=
    [ -n "$f" ] && d=$(git -C "$SRC" show "HEAD:$f" | "${SNAPSHOT_PERL:-perl}" -ne 'if (/\bopened="(\d{4}-\d\d-\d\d)"/) { print $1; exit }')
    if [ -n "$d" ]; then printf '%s\t%s\n' "$id" "$d"; else echo "$id"; fi
  done
  sed -n -E 's|^docs/investigations/([a-z]+-[0-9]+-[^/]*\.xml)$|\1|p' "$L/dropped"
  git -C "$SRC" show HEAD:docs/decisions/register.xml 2>/dev/null |
    "${SNAPSHOT_PERL:-perl}" -ne 'print "decision-$1\t$2\n" if /<row n="(\d+)" date="(\d{4}-\d\d-\d\d)"/' || true
  if [ "$REGISTER" = held ]; then printf 'register\theld\n'; fi; } > "$L/ids"
mkdir "$L/orig"
"$PERL" "$HERE/snapshot-citations.pl" rewrite "$W" "$L/ids" "$L/orig" ||
  { echo "CITATION REWRITE FAILED $NAME: not built"; exit 7; }
"$PERL" "$HERE/snapshot-citations.pl" check "$L/orig" "$W" "$L/ids" ||
  { echo "CITATION REWRITE CHECK FAILED $NAME: not built"; exit 7; }
if [ "$REGISTER" = held ]; then
  "$PERL" "$HERE/snapshot-citations.pl" revmap --held "$W" "$SRC" "$L/orig" ||
    { echo "REV LINK UNMAPPABLE $NAME: the register is held and a link to it is left: not built"; exit 8; }
else
  # shellcheck disable=SC2086 # the repositories are a word list
  "$PERL" "$HERE/snapshot-citations.pl" revmap "$W" "$SRC" "$L/orig" ${SNAPSHOT_REV_REPOS:-$PUBROOT/*.git} ||
    { echo "REV LINK UNMAPPABLE $NAME: not built"; exit 8; }
fi
(cd "$L/orig" && find . -type f | sed 's|^\./||' | LC_ALL=C sort) > "$L/rewritten"
# A rewritten path is expected to carry the bytes the rewrite wrote.
if [ -s "$L/rewritten" ]; then
  (cd "$W" && git hash-object --stdin-paths < "$L/rewritten") | paste "$L/rewritten" - > "$L/rewritten-blobs"
  "$PERL" -e 'my %b; open my $f, "<", shift; while (<$f>) { chomp; my ($p, $h) = split /\t/; $b{$p} = $h }
    while (<STDIN>) { my ($meta, $p) = /^([^\t]*)\t(.*)$/s; chomp(my $q = $p);
      if (exists $b{$q}) { $meta =~ s/[0-9a-f]{40}$/$b{$q}/ } print "$meta\t$p" }' "$L/rewritten-blobs" \
    < "$L/expected" > "$L/expected.rw" && mv "$L/expected.rw" "$L/expected"
fi

# The hygiene scan, over the tree as it will be published: tools/snapshot-hygiene.lisp
# in an SBCL of its own (SNAPSHOT_SBCL names it, default sbcl). A load that fails
# exits 3, never 1: a scan that did not run is not a finding.
rc=0; "${SNAPSHOT_SBCL:-sbcl}" --noinform --non-interactive \
  --eval "(handler-case (load \"$HERE/snapshot-hygiene.lisp\") (error (e) (format *error-output* \"snapshot-hygiene: not loaded: ~a~%\" e) (sb-ext:exit :code 3 :abort t)))" \
  --eval '(snapshot-hygiene:main)' --end-toplevel-options \
  "$W" "$PRIVATE" "${SNAPSHOT_HYGIENE_ALLOW:-$HERE/snapshot-hygiene-allow.txt}" || rc=$?
case $rc in
  0) ;;
  1) echo "HYGIENE FINDING $NAME: not built"; exit 6 ;;
  *) echo "HYGIENE SCAN FAILED $NAME (its exit $rc): the tree was not scanned: not built"; exit 6 ;;
esac

mkdir -p "$PUBROOT"; git init -q --bare -b main "$PUB"
GIT_DIR="$PUB" GIT_WORK_TREE="$W" git add -f -A
TREE=$(GIT_DIR="$PUB" git write-tree)
GIT_DIR="$PUB" git read-tree --empty
git --git-dir="$PUB" ls-tree -r "$TREE" > "$L/written"
if ! cmp -s "$L/expected" "$L/written"; then
  echo "TREE MISMATCH $NAME: the snapshot is not the tip minus NOT_PUBLISHED"
  diff "$L/expected" "$L/written" | head -20; exit 3
fi
while IFS= read -r line; do
  p=${line#*	}
  if excluded "$p"; then echo "$p"; fi
done < "$L/written" > "$L/leaked"
if [ -s "$L/leaked" ]; then
  echo "TREE MISMATCH $NAME: the snapshot holds $(wc -l < "$L/leaked" | tr -d ' ') path(s) NOT_PUBLISHED names"
  head -20 "$L/leaked"; exit 3
fi
# The added files, named in the message (decision of 2026-11-30: the snapshot says so).
set --
if [ -s "$L/added" ]; then
  set -- -m "$(printf 'Added to the source tip: %s.' "$(cut -f2- "$L/added" | paste -s -d, - | sed 's/,/, /g')")"
fi
C=$(GIT_AUTHOR_NAME="$AUTHOR_NAME" GIT_AUTHOR_EMAIL="$AUTHOR_EMAIL" \
    GIT_COMMITTER_NAME="$AUTHOR_NAME" GIT_COMMITTER_EMAIL="$AUTHOR_EMAIL" \
    git --git-dir="$PUB" commit-tree "$TREE" -m "$NAME: initial public tree" "$@")
git --git-dir="$PUB" update-ref refs/heads/main "$C"
git --git-dir="$PUB" gc -q --aggressive --prune=now
printf 'built\t%s\ttip %s\ttree %s\tcommit %s\tfiles %s\tdropped %s\trewritten %s\t%s\n' "$NAME" "$TIP" "$TREE" "$C" \
  "$(wc -l < "$L/written" | tr -d ' ')" "$(wc -l < "$L/dropped" | tr -d ' ')" "$(wc -l < "$L/rewritten" | tr -d ' ')" "$(du -sh "$PUB" | cut -f1)"
sed 's/^/  dropped: /' "$L/dropped"
cut -f2- "$L/added" | sed "s/^/  added: /"

#!/bin/sh
# tools/dynamic-evaluation-rules.sh — regenerate the dynamic-evaluation
# rules artefact from TRACKED sources only.
#
# Two stages, both starting from files that are in the repository:
#
#   specs/xslt-rec30.xml                 the W3C REC, tracked
#     | specs/to-semantic-xhtml.xsl      raises div soup to HTML5 sectioning
#     v                                  — which puts an id on a node that
#   (intermediate, a temp file)            CONTAINS the section it names
#     | tools/dynamic-evaluation-rules.xsl
#     v
#   src/xslt/dynamic-evaluation-30.xml   tracked artefact
#
# specs/*.xhtml is GITIGNORED — those are build outputs of
# tools/spec-corpus.lisp. An extraction pointed at one works on the
# machine that built the corpus and nowhere else, and a tracked output
# artefact masks the breakage because the build still succeeds. Hence
# the temp file: the intermediate is never a checked-in path.
#
# The REC, not the LCWD. specs/xslt-lcwd30.xml (removed 2026-10-09) was
# a Last Call Working Draft and a DIFFERENT DOCUMENT; §10.4.4's rules are quoted here
# against xslt-rec30.xml and nothing else.
#
# bin/cl-xslt is itself gitignored (tools/build-cli.sh builds it, 102 MB
# dumped core) and in a worktree it exists only in the PRIMARY checkout,
# so this script looks there too rather than failing with `not found'.

set -e
cd "$(dirname "$0")/.."

XSLT=./bin/cl-xslt
if [ ! -x "$XSLT" ]; then
    # A git worktree: bin/ is ignored, so it lives in the primary tree.
    PRIMARY="$(git rev-parse --path-format=absolute --git-common-dir 2>/dev/null | sed 's:/\.git$::')"
    if [ -n "$PRIMARY" ] && [ -x "$PRIMARY/bin/cl-xslt" ]; then
        XSLT="$PRIMARY/bin/cl-xslt"
    else
        echo "tools/dynamic-evaluation-rules.sh: bin/cl-xslt not found." >&2
        echo "  Build it with tools/build-cli.sh, or run from the primary" >&2
        echo "  checkout. (bin/ is gitignored — see .gitignore:125.)" >&2
        exit 1
    fi
fi

TMP="$(mktemp -t xslt-rec30-semantic).xhtml"
trap 'rm -f "$TMP"' EXIT

"$XSLT" -xsl:specs/to-semantic-xhtml.xsl          -s:specs/xslt-rec30.xml -o:"$TMP"
"$XSLT" -xsl:tools/dynamic-evaluation-rules.xsl   -s:"$TMP" \
        -o:src/xslt/dynamic-evaluation-30.xml
echo "wrote src/xslt/dynamic-evaluation-30.xml from specs/xslt-rec30.xml (tracked source)"

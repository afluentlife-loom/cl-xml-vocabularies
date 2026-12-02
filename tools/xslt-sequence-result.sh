#!/bin/sh
# tools/xslt-sequence-result.sh — regenerate the artefact behind the
# "when may atomic items be merged into a text node?" judgment.
#
#   specs/xslt-rec30.xml              the W3C REC, TRACKED
#     | specs/to-semantic-xhtml.xsl   raises div soup to HTML5 sectioning
#     v                               — which is what puts an id on a node
#   specs/xslt-rec30.xhtml              that CONTAINS the section it names
#     | tools/xslt-sequence-result.xsl  the four-section extraction
#     v
#   src/xslt/sequence-result-30.xml   TRACKED artefact
#
# Stage one's output is kept beside the source as specs/*.xhtml, so this
# REUSES it when present and rebuilds it from the tracked .xml when it is
# not. The fallback is the point: specs/*.xhtml is gitignored, so an
# extraction that can ONLY read one works on the machine that built the
# corpus and nowhere else — and the tracked artefact masks that, because
# everything downstream still loads.
#
# NOT specs/xslt-lcwd30.xml — a Last Call Working Draft (removed from
# specs/ 2026-10-09), not citable as normative. This is the 8 June 2017 Recommendation.

set -e
cd "$(dirname "$0")/.."

SEMANTIC=specs/xslt-rec30.xhtml
CLEANUP=

if [ ! -f "$SEMANTIC" ]; then
  SEMANTIC="$(mktemp -t xslt-seqresult-semantic).xhtml"
  CLEANUP="$SEMANTIC"
  trap 'rm -f "$CLEANUP"' EXIT
  bin/cl-xslt -xsl:specs/to-semantic-xhtml.xsl -s:specs/xslt-rec30.xml -o:"$SEMANTIC"
  echo "built $SEMANTIC from specs/xslt-rec30.xml"
else
  echo "reusing $SEMANTIC"
fi

bin/cl-xslt -xsl:tools/xslt-sequence-result.xsl -s:"$SEMANTIC" -o:src/xslt/sequence-result-30.xml
echo "wrote src/xslt/sequence-result-30.xml"

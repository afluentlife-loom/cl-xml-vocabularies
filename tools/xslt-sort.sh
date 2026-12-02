#!/bin/sh
# tools/xslt-sort.sh — regenerate the XSLT 3.0 §13 sorting artefact.
#
#   specs/xslt-rec30.xml              the W3C REC, TRACKED
#     | specs/to-semantic-xhtml.xsl   raises div soup to HTML5 sectioning
#     v                               — which is what puts an id on a node
#   specs/xslt-rec30.xhtml              that CONTAINS the section it names
#     | tools/xslt-sort.xsl           the §13 extraction
#     v
#   src/xslt/sort-13.xml              TRACKED artefact
#
# The corpus keeps stage one's output beside the source as
# specs/*.xhtml, so this script REUSES it when present and rebuilds it
# from the tracked .xml when it is not. Both routes were checked to
# give a byte-identical artefact 2026-08-29; they differ only in
# serialization (the committed .xhtml came from Saxon, the rebuild from
# bin/cl-xslt), which this extraction does not read.
#
# The fallback is the point: specs/*.xhtml is gitignored, so an
# extraction that can ONLY read one works on the machine that built the
# corpus and nowhere else — and the tracked artefact masks that,
# because everything downstream still loads.
#
# NOT specs/xslt-lcwd30.xml — a Last Call Working Draft (removed from
# specs/ 2026-10-09), not citable as normative. This is the 8 June 2017 Recommendation.

set -e
cd "$(dirname "$0")/.."

SEMANTIC=specs/xslt-rec30.xhtml
CLEANUP=

if [ ! -f "$SEMANTIC" ]; then
  SEMANTIC="$(mktemp -t xslt-sort-semantic).xhtml"
  CLEANUP="$SEMANTIC"
  trap 'rm -f "$CLEANUP"' EXIT
  bin/cl-xslt -xsl:specs/to-semantic-xhtml.xsl -s:specs/xslt-rec30.xml -o:"$SEMANTIC"
  echo "built $SEMANTIC from specs/xslt-rec30.xml"
else
  echo "reusing $SEMANTIC"
fi

bin/cl-xslt -xsl:tools/xslt-sort.xsl -s:"$SEMANTIC" -o:src/xslt/sort-13.xml
echo "wrote src/xslt/sort-13.xml"

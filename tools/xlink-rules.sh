#!/bin/sh
# tools/xlink-rules.sh — regenerate the XLink 1.1 rules artefact from
# TRACKED sources only. Same two-stage discipline as
# tools/xquery-grammar.sh: specs/*.xhtml is a gitignored build output,
# so this always starts from specs/xlink-rec11.xml.
#
#   specs/xlink-rec11.xml
#     | specs/to-semantic-xhtml.xsl    raises div soup to HTML5 sectioning
#     v
#   (intermediate)
#     | tools/xlink-rules.xsl          the rule extraction
#     v
#   src/xlink/rules.xml                tracked artefact

set -e
cd "$(dirname "$0")/.."
SPEC="${1:-xlink-rec11}"
TMP="$(mktemp -t xlink-rules-semantic).xhtml"
trap 'rm -f "$TMP"' EXIT

mkdir -p src/xlink
bin/cl-xslt -xsl:specs/to-semantic-xhtml.xsl -s:"specs/$SPEC.xml"  -o:"$TMP"
bin/cl-xslt -xsl:tools/xlink-rules.xsl       -s:"$TMP" -o:src/xlink/rules.xml
echo "wrote src/xlink/rules.xml from specs/$SPEC.xml (tracked source)"

#!/bin/sh
# tools/xquery-grammar.sh — regenerate the XQuery grammar artefact from
# TRACKED sources only.
#
# WHY THIS SCRIPT EXISTS. tools/xquery-grammar.xsl was first pointed at
# specs/xquery-rec31.xhtml, which is a BUILD OUTPUT: .gitignore line 112
# ignores specs/*.xhtml, and only the .xml sources and
# specs/to-semantic-xhtml.xsl are tracked. The extraction therefore
# worked perfectly on the machine that had already built the corpus and
# could not run at all on a clean clone — the tracked grammar-31.xml
# masked it, because the reader still built.
#
# So the pipeline is TWO stages and both start from tracked files:
#
#   specs/xquery-rec31.xml            the W3C source, tracked
#     | specs/to-semantic-xhtml.xsl   raises div soup to HTML5 sectioning
#     v                               — which is what puts an id on a node
#   (intermediate)                      that CONTAINS the section it names
#     | tools/xquery-grammar.xsl      the grammar extraction
#     v
#   src/xquery/grammar-31.xml         tracked artefact
#
# The first stage is not incidental. Measured 2026-08-29 on XQuery 3.1:
# in the raw W3C source 1281 of 1522 ids are empty <a id=""/> markers
# that do not contain what they name; the semantic transform raises 235
# of them to <section id="…">, and those are exactly the anchors this
# extraction can address with a plain //*[@id=$a]. The rest still need
# shape-specific selectors.

set -e
cd "$(dirname "$0")/.."
SPEC="${1:-xquery-rec31}"
TMP="$(mktemp -t xquery-grammar-semantic).xhtml"
trap 'rm -f "$TMP"' EXIT

# `tools/xquery-grammar.sh xquery-40` extracts the XQuery 4.0 draft's
# grammar instead (2026-10-11): the same first stage, the draft's own
# extraction stylesheet (its scrap rows are a different shape — see
# tools/xquery-grammar-40.xsl), and src/xquery/grammar-40.xml.
#
# `tools/xquery-grammar.sh xpath-rec31' extracts the XPath 3.1 REC's
# grammar (internal record of 2026-10-28 S2, 2026-10-28): the same two stages and the same
# stylesheet, its production-id prefix, spec label and source passed as
# parameters, into src/xquery/grammar-xpath-31.xml.
#
# `tools/xquery-grammar.sh xpath-40' extracts the XPath 4.0 draft's grammar
# (internal record of 2026-10-28 S5, 2026-10-28): the 4.0 stylesheet, its production-id prefix,
# spec label and source passed as parameters, into
# src/xquery/grammar-xpath-40.xml.
#
# `tools/xquery-grammar.sh xslt-patterns-30' extracts XSLT 3.0 §5.5.2's
# pattern grammar (internal record of 2026-10-29 S1, 2026-10-29) from specs/xslt-rec30.xml, and
# `xslt-patterns-40' the XSLT 4.0 draft's appendix E (Pattern Syntax
# Summary) from specs/xslt-40.xml: the same first stage, one stylesheet for
# both row shapes (tools/xslt-pattern-grammar.xsl), into
# src/xquery/grammar-xslt-patterns-30.xml and -40.xml. The spec argument
# names the grammar there, not the file: SRC is the spec file.
PARAMS=""
SRC="$SPEC"
case "$SPEC" in
  xquery-40)  XSL=tools/xquery-grammar-40.xsl; OUT=src/xquery/grammar-40.xml ;;
  xpath-rec31) XSL=tools/xquery-grammar.xsl;   OUT=src/xquery/grammar-xpath-31.xml
              PARAMS="prefix=prod-xpath31- source=xpath-rec31.xhtml" ;;
  xpath-40)   XSL=tools/xquery-grammar-40.xsl; OUT=src/xquery/grammar-xpath-40.xml
              PARAMS="prefix=prod-xpath40- source=xpath-40.xhtml" ;;
  xslt-patterns-30) XSL=tools/xslt-pattern-grammar.xsl; OUT=src/xquery/grammar-xslt-patterns-30.xml
              SRC=xslt-rec30 ;;
  xslt-patterns-40) XSL=tools/xslt-pattern-grammar.xsl; OUT=src/xquery/grammar-xslt-patterns-40.xml
              SRC=xslt-40
              PARAMS="prefix=prod-xslt40- xpath-prefix=prod-xpath40- source=xslt-40.xhtml" ;;
  *)          XSL=tools/xquery-grammar.xsl;    OUT=src/xquery/grammar-31.xml ;;
esac

# CL_XSLT names the processor (default bin/cl-xslt). bin/cl-xslt is an
# ignored build output and can be older than the tree: one dumped on
# 2026-08-29 sorts the anchor graph's counts as strings, so it does not
# reproduce the tracked grammar-31.xml (measured 2026-10-28, internal record of 2026-10-28
# S2). Point CL_XSLT at a command running this tree's engine
# (tools/xslt-cli.lisp) when the binary is stale.
CL_XSLT="${CL_XSLT:-bin/cl-xslt}"
$CL_XSLT -xsl:specs/to-semantic-xhtml.xsl -s:"specs/$SRC.xml"      -o:"$TMP"
# the spec label has a space in it, so it is passed apart from PARAMS
if [ "$SPEC" = xpath-rec31 ]; then
  $CL_XSLT -xsl:"$XSL" -s:"$TMP" -o:"$OUT" $PARAMS "spec=XPath 3.1"
elif [ "$SPEC" = xpath-40 ]; then
  $CL_XSLT -xsl:"$XSL" -s:"$TMP" -o:"$OUT" $PARAMS "spec=XPath 4.0"
elif [ "$SPEC" = xslt-patterns-40 ]; then
  # 6.3.1 has the lexical rules, 6.3.2 the P-suffix sentence
  $CL_XSLT -xsl:"$XSL" -s:"$TMP" -o:"$OUT" $PARAMS "spec=XSLT 4.0" "sections=pattern-syntax node-patterns"
else
  $CL_XSLT -xsl:"$XSL" -s:"$TMP" -o:"$OUT"
fi
echo "wrote $OUT from specs/$SRC.xml (tracked source)"

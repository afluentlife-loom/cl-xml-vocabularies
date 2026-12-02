#!/bin/sh
# tools/spec-anchor-graph-ttl.sh — regenerate docs/ontology/anchors.ttl
# from TRACKED sources only.
#
#   specs/<spec>.xml                  the W3C source, TRACKED
#     | specs/to-semantic-xhtml.xsl   raises div soup to HTML5 sectioning
#     v                               — which is what puts an id on a node
#   (intermediate, not tracked)         that CONTAINS the section it names
#     | tools/spec-anchor-graph-ttl.xsl
#     v
#   docs/ontology/anchors.ttl         TRACKED artefact
#
# specs/*.xhtml is gitignored, so this deliberately does not read one: an
# extraction that can only read a build output works on the machine that
# built the corpus and nowhere else, and the tracked artefact masks it
# because everything downstream still loads.
#
# `?name=EXPR` not `name=value` for the boolean: cl-xslt supplies a bare
# `name=value` as an xs:STRING, and the stylesheet declares prologue as
# xs:boolean. The help text calls this out — "Parameter typing, which
# bites" — and it would fail loudly rather than silently, but the correct
# form is cheaper than the diagnosis.
#
# bin/cl-xslt IS A BUILD ARTEFACT and can be older than the source. The
# freshness gate regenerates through the LOADED engine, so a stale binary
# here surfaces as a gate failure rather than a silently wrong artefact —
# loud, but rebuild it if this script and the gate disagree.
#
# ONE SPEC TODAY. When a second document with a graph is acquired, add it
# to SPECS below and pass prologue=false for every entry after the first,
# appending instead of overwriting. The stylesheet already takes the
# parameters; this loop is the only thing that has to change.

set -e
cd "$(dirname "$0")/.."
OUT=docs/ontology/anchors.ttl
TMP="$(mktemp -t spec-anchor-semantic).xhtml"
trap 'rm -f "$TMP"' EXIT

# name|camel|url|file
SPECS="sparql-query|SparqlQuery|https://www.w3.org/TR/sparql11-query/|sparql-query-rec11.xml"

first="true()"
: > "$OUT"
for entry in $SPECS; do
  key=$(echo "$entry"  | cut -d'|' -f1)
  camel=$(echo "$entry" | cut -d'|' -f2)
  url=$(echo "$entry"   | cut -d'|' -f3)
  file=$(echo "$entry"  | cut -d'|' -f4)
  bin/cl-xslt -xsl:specs/to-semantic-xhtml.xsl -s:"specs/$file" -o:"$TMP"
  bin/cl-xslt -xsl:tools/spec-anchor-graph-ttl.xsl -s:"$TMP" \
      spec-key="$key" spec-camel="$camel" spec-url="$url" spec-file="$file" \
      "?prologue=$first" >> "$OUT"
  first="false()"
done
echo "wrote $OUT"

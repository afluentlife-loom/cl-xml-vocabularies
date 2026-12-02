#!/bin/sh
# tools/fn40-unicode-tables.sh — regenerate src/fn/fn40-unicode-tables.lisp,
# the data fn:graphemes and fn:char read, from its FOUR upstream files.
#
# THE SOURCES ARE PINNED BY HASH, NOT TRACKED. They are 1.4 MB of
# upstream text of which the engine needs a few thousand ranges, so —
# like src/collation/allkeys_CLDR.txt — the source is fetched and the
# derived table is tracked. Each file is fetched into the user cache
# (beside the corpus cache) once, and REFUSED if its SHA-256 is not the
# one below: a moved upstream is a message, not a silently different
# table.
#
#   Unicode 15.1.0 — the version the QT4 fn/graphemes.xml set was
#   generated from (its description names GraphemeBreakTest-15.1.0).
#   F&O 4.0's bibliography names UAX #29 16.0.0 as current and makes the
#   version implementation-defined; 15.1.0 is chosen so the corpus that
#   judges the function and the table that answers it are one version.
#
#   WHATWG entities.json — HTML's named character references, the name
#   table F&O 4.0 fn:char reads (retrieved 2026-10-11).
#
#   WHATWG multipage/xhtml.html — HTML §14.2 `Parsing XML documents': the
#   public identifiers whose DTD declares those references, which the XML
#   reader resolves undeclared references from (retrieved 2026-10-15). The
#   page is edited in place upstream, so a re-fetch will be refused: the
#   cached copy is the pinned one.
#
#   THE UNICODE CHARACTER DATABASE PER VERSION (U1, 2026-10-22): every row
#   of tools/unicode-pins.tsv — UnicodeData, CompositionExclusions, Blocks,
#   NormalizationTest and CaseFolding (internal record plan-0468) of one version, by the
#   same fetch and the same refusal — generates src/text/ucd/<version>.sexp,
#   the table set the
#   Unicode seam (src/text/unicode-database.lisp) reads lazily.
#   NormalizationTest is fetched and checked here but read only by the
#   occasional tier (tools/unicode-tier2.lisp).
#
# Writes src/text/ucd/<version>.sexp per pinned version, then TWO files:
# src/fn/fn40-unicode-tables.lisp (the Unicode tables) and
# src/dom/html5-character-references.lisp (the references and the
# identifiers, in the DOM layer the reader and fn:char both reach).
#
#   tools/fn40-unicode-tables.sh            all of it
#   tools/fn40-unicode-tables.sh --ucd-only the per-version sets alone — on a
#                                           host whose cache lacks the WHATWG
#                                           page (re-fetching it is refused)
set -e
cd "$(dirname "$0")/.."
CACHE="${XDG_CACHE_HOME:-$HOME/.cache}/cl-xml-vocabularies/sources"
mkdir -p "$CACHE"

fetch() {  # URL FILE SHA256
  if [ ! -f "$CACHE/$2" ]; then curl -sS -m 300 -o "$CACHE/$2" "$1"; fi
  got=$(shasum -a 256 "$CACHE/$2" | cut -d' ' -f1)
  [ "$got" = "$3" ] || { echo "REFUSING: $2 has sha256 $got, expected $3 (upstream moved?)" >&2; exit 2; }
}
# The per-version Unicode Character Database, one row of the pins per version.
UCD_VERSIONS=""
while IFS='	' read -r version directory data exclusions blocks normtest names casefolding; do
  case "$version" in ''|'#'*) continue ;; esac
  if [ "$names" = "-" ]; then
    names="UnicodeData.txt,CompositionExclusions.txt,Blocks.txt,NormalizationTest.txt,CaseFolding.txt"
  fi
  i=0
  for pair in "UnicodeData:$data" "CompositionExclusions:$exclusions" "Blocks:$blocks" "NormalizationTest:$normtest" "CaseFolding:$casefolding"; do
    i=$((i + 1))
    upstream=$(echo "$names" | cut -d, -f$i)
    fetch "https://www.unicode.org/Public/$directory/$upstream" "${pair%%:*}-$version.txt" "${pair#*:}"
  done
  UCD_VERSIONS="$UCD_VERSIONS $version"
done < tools/unicode-pins.tsv
mkdir -p src/text/ucd
CL_SOURCE_REGISTRY="$(pwd -P)//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
UCD_FORMS=""
for v in $UCD_VERSIONS; do
  UCD_FORMS="$UCD_FORMS (fn40-unicode-tables:emit-ucd \"$CACHE/\" \"tools/unicode-pins.tsv\" \"$v\" \"src/text/ucd/$v.sexp\")"
done
sbcl --dynamic-space-size 3072 --non-interactive \
     --eval '(require :asdf)' \
     --load tools/fn40-unicode-tables.lisp \
     --eval "(progn $UCD_FORMS)"
[ "${1:-}" = "--ucd-only" ] && exit 0

U=https://www.unicode.org/Public/15.1.0/ucd
fetch $U/auxiliary/GraphemeBreakProperty.txt GraphemeBreakProperty-15.1.0.txt \
  a7e52eee647e52dc210b8719b4d7037276f4b353810293d69377fc46374cec3f
fetch $U/emoji/emoji-data.txt emoji-data-15.1.0.txt \
  d7aef489c8fe4c14f09ea5695200277c6b93ac82ac60845cdd2161b0d6835cc1
fetch $U/DerivedCoreProperties.txt DerivedCoreProperties-15.1.0.txt \
  f55d0db69123431a7317868725b1fcbf1eab6b265d756d1bd7f0f6d9f9ee108b
fetch https://html.spec.whatwg.org/entities.json whatwg-entities-2026-10-11.json \
  d741d877ac77c4194c4ad526b5b4a19aef8dfe411ab840a466891cdbb9f362e6
fetch https://html.spec.whatwg.org/multipage/xhtml.html whatwg-xhtml-2026-10-15.html \
  e8c7234f4a1a9b7485ca568671883256ad91a39a984bf36394f28640a2baed96

exec sbcl --dynamic-space-size 3072 --non-interactive \
     --eval '(require :asdf)' \
     --load tools/fn40-unicode-tables.lisp \
     --eval "(fn40-unicode-tables:emit \"$CACHE/\" \"src/fn/fn40-unicode-tables.lisp\" \"src/dom/html5-character-references.lisp\")"

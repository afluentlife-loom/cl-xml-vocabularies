#!/bin/sh
# tools/ucd-tables.sh — build an installable Unicode pack (internal record of 2026-12-08 slice 2,
# decisions of 2026-12-08, 2026-12-08).
#
#   tools/ucd-tables.sh pack VERSION [DIR]
#
# VERSION is a row of tools/unicode-pins.tsv (the installable versions; the
# stock 18.0.0 ships in src/unicode/ucd/ and is pinned by its own manifest).
# Each of the row's five UCD files is fetched from unicode.org into a fresh
# EMPTY directory, REFUSED unless its SHA-256 is the pinned one, and only then
# moved into the source cache ($XDG_CACHE_HOME/cl-xml-vocabularies/sources,
# as <Name>-VERSION.txt, the cache tools/fn40-unicode-tables.sh fills); a
# file already cached is verified again. Then tools/ucd-tables.lisp EMIT-PACK
# writes unicode-VERSION.tsv and unicode-VERSION.manifest.tsv into DIR:
# by default the engine's pack directory, $CL_XML_VOCABULARIES_UNICODE_PACKS,
# else $XDG_DATA_HOME/cl-xml-vocabularies/unicode/ (~/.local/share/…). A
# pack carries the version seam's tables only (decision of 2026-12-08).
# Pinned to THIS checkout (as tools/layered-view.sh is): ASDF resolves its
# systems here (CL_SOURCE_REGISTRY), never in the primary (internal record of 2026-12-09).
set -e
cd "$(dirname "$0")/.."
ROOT=$(pwd -P)
[ "${1:-}" = "pack" ] && [ -n "${2:-}" ] || { echo "usage: tools/ucd-tables.sh pack VERSION [DIR]" >&2; exit 64; }
VERSION=$2
DIR=${3:-${CL_XML_VOCABULARIES_UNICODE_PACKS:-${XDG_DATA_HOME:-$HOME/.local/share}/cl-xml-vocabularies/unicode}}
CACHE="${XDG_CACHE_HOME:-$HOME/.cache}/cl-xml-vocabularies/sources"
ROW=$(awk -F '\t' -v v="$VERSION" '$1 == v { print; exit }' tools/unicode-pins.tsv)
[ -n "$ROW" ] || { echo "REFUSING: Unicode $VERSION has no row in tools/unicode-pins.tsv (installable: $(awk -F '\t' '$1 !~ /^#/ && NF { printf "%s ", $1 }' tools/unicode-pins.tsv))" >&2; exit 2; }
mkdir -p "$CACHE" "$DIR"
FRESH=$(mktemp -d)
trap 'rm -rf "$FRESH"' EXIT
echo "$ROW" | {
  IFS='	' read -r version directory data exclusions blocks normtest names casefolding
  [ "$names" = "-" ] && names="UnicodeData.txt,CompositionExclusions.txt,Blocks.txt,NormalizationTest.txt,CaseFolding.txt"
  i=0
  for pair in "UnicodeData:$data" "CompositionExclusions:$exclusions" "Blocks:$blocks" "NormalizationTest:$normtest" "CaseFolding:$casefolding"; do
    i=$((i + 1))
    file="${pair%%:*}-$version.txt"; sha="${pair#*:}"
    if [ ! -f "$CACHE/$file" ]; then
      upstream=$(echo "$names" | cut -d, -f$i)
      curl -sS -m 300 -o "$FRESH/$file" "https://www.unicode.org/Public/$directory/$upstream"
      got=$(shasum -a 256 "$FRESH/$file" | cut -d' ' -f1)
      [ "$got" = "$sha" ] || { echo "REFUSING: $file has sha256 $got, the pin is $sha (upstream moved?)" >&2; exit 2; }
      mv "$FRESH/$file" "$CACHE/$file"
    fi
    got=$(shasum -a 256 "$CACHE/$file" | cut -d' ' -f1)
    [ "$got" = "$sha" ] || { echo "REFUSING: cached $file has sha256 $got, the pin is $sha" >&2; exit 2; }
  done
}
CL_SOURCE_REGISTRY="$ROOT//:" sbcl --dynamic-space-size 3072 --non-interactive \
     --eval '(require :asdf)' \
     --eval '(let ((q (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))) (when (probe-file q) (load q)))' \
     --load tools/ucd-tables.lisp \
     --eval "(format t \"~&PACK ~a~%\" (ucd-tables:emit-pack \"$VERSION\" (uiop:ensure-directory-pathname \"$DIR\")))"

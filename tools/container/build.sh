#!/bin/bash
# tools/container/build.sh — build the clxv/sbcl:2.6.9 image (Dockerfile here).
#
# Fetches sbcl-2.6.9-source.tar.bz2 from the SBCL release on SourceForge into
# ~/.cache/cl-xml-vocabularies/container/ once, and refuses a tarball whose
# SHA-256 is not the one recorded below (the release as first fetched,
# 2026-10-03). The build takes about a minute; nothing else is downloaded —
# the base image clfoundation/sbcl:latest must already be present.
set -eu
HERE=$(cd "$(dirname "$0")" && pwd)
CACHE="$HOME/.cache/cl-xml-vocabularies/container"
TARBALL=sbcl-2.6.9-source.tar.bz2
SHA256=c6fd1d735570eb4ff34caf9609988ca77ed0bd12b55d09a4fed075be890da513
URL="https://downloads.sourceforge.net/project/sbcl/sbcl/2.6.9/$TARBALL"
mkdir -p "$CACHE"
[ -f "$CACHE/$TARBALL" ] || curl -sSL -o "$CACHE/$TARBALL" "$URL"
got=$(shasum -a 256 "$CACHE/$TARBALL" | cut -d' ' -f1)
[ "$got" = "$SHA256" ] || { echo "build.sh: $TARBALL has SHA-256 $got, expected $SHA256 — refusing" >&2; exit 2; }
ctx=$(mktemp -d); trap 'rm -rf "$ctx"' EXIT
cp "$HERE/Dockerfile" "$CACHE/$TARBALL" "$ctx/"
docker build -q -t clxv/sbcl:2.6.9 "$ctx"
docker run --rm clxv/sbcl:2.6.9 sbcl --version

#!/bin/sh
# tools/windows-parity-update-copy.sh — move a copy's engine/ to commit SHA
# with its history, so both systems measure the same commit and the suites
# that read history (citation, xqueryx-tests' git cells) have it. internal record of 2026-12-16's
# internal record of 2026-12-16, promoted by
# internal record of 2026-12-17 for the windows-parity stage (tools/windows-parity.sh); one change:
# the bundle's refs are fetched whatever their namespace (the stage bundles a
# private refs/windows-parity/ ref, not a branch).
#   tools/windows-parity-update-copy.sh BUNDLE SHA ROOT...
# Each ROOT's engine/ becomes a repository (once), fetches the bundle and is
# checked out at SHA by THIS host's git — so its files are the blobs, LF line
# ends kept — with core.autocrlf=false in its own config: Git for Windows'
# system core.autocrlf=true rewrote every file its update touched with CRLF
# in internal record of 2026-12-15's passes 2 and 3, and a Lisp file then read differently. The
# ignored inputs the copy was built with (corpora, specs) are left.
# Prints each copy's HEAD and its tracked changes (want dirty=0).
set -eu
BUNDLE=$1; SHA=$2; shift 2
for ROOT in "$@"; do
  E=$ROOT/engine
  [ -d "$E/.git" ] || git -C "$E" init -q
  git -C "$E" config core.autocrlf false
  git -C "$E" config core.filemode false
  git -C "$E" fetch -q "$BUNDLE" "+refs/*:refs/remotes/bundle/*"
  git -C "$E" checkout -q -f "$SHA"
  git -C "$E" reset -q --hard "$SHA"
  echo "update-copy: $ROOT $(git -C "$E" rev-parse --short HEAD) dirty=$(git -C "$E" status --porcelain --untracked-files=no | wc -l)"
done

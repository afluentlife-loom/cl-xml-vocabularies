#!/bin/sh
# tools/table-store.sh — investigation tables OUTSIDE git (internal record of 2026-11-18,
# decision of 2026-11-18). A record commits a table's DIFF against its base, the
# command that regenerates it and its SHA-256 (a <table> in the record's
# <tables>; internal record docs/investigations/investigation.rnc); the full table lives here.
#
#   tools/table-store.sh put    RECORD NAME FILE     # keep FILE; print its sha256 and where it went
#   tools/table-store.sh diff   BASE FILE OUT        # write the diff a record commits (OUT), print the sha256
#   tools/table-store.sh derive BASE DIFF [SHA256]   # re-derive the table from git alone, to stdout
#   tools/table-store.sh get    RECORD NAME SHA256   # the stored copy's path (exit 1 when not stored here)
#   tools/table-store.sh mirror [DEST]               # rsync the store to DEST ($TABLE_STORE_MIRROR)
#
# BASE is what a <table>'s base attribute says: COMMIT:PATH (the table as git
# holds it at COMMIT), PATH (a file in this checkout), or `empty'. Paths are
# from the repository root, as in the record.
#
# THE STORE: $TABLE_STORE, default ${PLAY_ROOT:-~/play/cl-xml-vocabularies}/.state/tables
# — on the Apple M5 Max machine, beside the play worktrees' state and outside every checkout —
# laid out RECORD/NAME.SHA256.tsv, so a name never overwrites another
# table's bytes. MIRRORED to another host by `mirror' (TABLE_STORE_MIRROR, e.g.
# gate-host.local:play/cl-xml-vocabularies/.state/tables/); rsync, so a no-op is cheap.
#
# HOW A READER RE-DERIVES ONE, in order of what it needs:
#   1. git alone: `tools/table-store.sh derive BASE DIFF SHA256' with the
#      <table>'s base, diff and sha256 — the base from git, the diff applied by
#      patch(1), the hash checked (the investigation-records suite does exactly
#      this for every declared table, so a committed declaration re-derives);
#   2. the store: `tools/table-store.sh get RECORD NAME SHA256', here or on the
#      mirror;
#   3. the command: the <table>'s <command>, run at the record's commit in a
#      pinned play worktree, its output hashed against the sha256.
set -eu
STORE=${TABLE_STORE:-${PLAY_ROOT:-$HOME/play/cl-xml-vocabularies}/.state/tables}
ROOT=$(cd "$(dirname "$0")/.." && pwd -P)
die() { echo "table-store: $*" >&2; exit 2; }
sha() { if command -v shasum > /dev/null 2>&1; then shasum -a 256 "$1"; else sha256sum "$1"; fi | cut -c1-64; }
# BASE to a file; prints its path
base_file() {
  out=$(mktemp "${TMPDIR:-/tmp}/table-base.XXXXXX")
  case "$1" in
    empty) : > "$out";;
    *:*) c=${1%%:*}
         case "$c" in (*[!0-9a-f]*|"") cp "$ROOT/$1" "$out" 2>/dev/null || die "no base $1";;
           (*) git -C "$ROOT" show "$1" > "$out" 2>/dev/null || die "base $1 does not resolve in git";; esac;;
    *) [ -f "$ROOT/$1" ] || die "no base $1"; cp "$ROOT/$1" "$out";;
  esac
  echo "$out"
}
cmd=${1:-}; [ -n "$cmd" ] || { sed -n '6,11p' "$0" | sed 's/^# \{0,1\}//'; exit 2; }; shift
case "$cmd" in
  put)
    [ $# -eq 3 ] || die "put RECORD NAME FILE"
    s=$(sha "$3"); mkdir -p "$STORE/$1"
    cp "$3" "$STORE/$1/$2.$s.tsv"
    echo "$s $STORE/$1/$2.$s.tsv";;
  diff)
    [ $# -eq 3 ] || die "diff BASE FILE OUT"
    b=$(base_file "$1")
    diff -u --label base --label table "$b" "$2" > "$3" || [ $? -eq 1 ] || die "diff failed"
    rm -f "$b"
    echo "$(sha "$2") $3 ($(wc -c < "$3" | tr -d ' ') bytes of diff for $(wc -c < "$2" | tr -d ' ') of table)";;
  derive)
    [ $# -ge 2 ] || die "derive BASE DIFF [SHA256]"
    b=$(base_file "$1"); t=$(mktemp "${TMPDIR:-/tmp}/table-derived.XXXXXX")
    if [ -s "$ROOT/$2" ]; then patch -s -o "$t" "$b" "$ROOT/$2" > /dev/null || die "$2 does not apply to $1"
    else cp "$b" "$t"; fi
    if [ $# -ge 3 ]; then
      got=$(sha "$t"); [ "$got" = "$3" ] || { rm -f "$b" "$t"; die "re-derived table hashes $got, not $3"; }
    fi
    cat "$t"; rm -f "$b" "$t";;
  get)
    [ $# -eq 3 ] || die "get RECORD NAME SHA256"
    f="$STORE/$1/$2.$3.tsv"
    [ -f "$f" ] || { echo "table-store: not stored here ($f); try the mirror, or derive" >&2; exit 1; }
    [ "$(sha "$f")" = "$3" ] || die "$f does not hash to its name"
    echo "$f";;
  mirror)
    dest=${1:-${TABLE_STORE_MIRROR:-}}; [ -n "$dest" ] || die "mirror DEST (or TABLE_STORE_MIRROR)"
    rsync -a "$STORE/" "$dest";;
  *) die "unknown command $cmd";;
esac

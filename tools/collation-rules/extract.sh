#!/bin/sh
# tools/collation-rules/extract.sh LOCALE... — write data/cldr/collation/LOCALE.rules
#
# A locale's collation TAILORING, exactly as ICU holds it (ucol_getRules):
# the LDML rule string (UTS #35 Part 5) ICU compiles from CLDR's
# collation/LOCALE.xml. Read from the INSTALLED ICU (Homebrew icu4c), not
# typed: the rules are data, and src/collation/tailoring.lisp interprets
# them. Line 1 of each file is the provenance (ICU / Unicode version, the
# locale ICU actually resolved); the rest is the rule string verbatim.
# Re-run when ICU moves; a changed file is a changed tailoring.
set -eu
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
ICU=${ICU_PREFIX:-/opt/homebrew/opt/icu4c}
BIN=${TMPDIR:-/tmp}/icu-rules.$$
trap 'rm -f "$BIN"' EXIT
clang -o "$BIN" "$ROOT/tools/collation-rules/icu-rules.c" -I"$ICU/include" -L"$ICU/lib" -licui18n -licuuc -licudata
mkdir -p "$ROOT/data/cldr/collation"
for loc in "$@"; do
  out="$ROOT/data/cldr/collation/$loc.rules"
  prov=$(DYLD_LIBRARY_PATH="$ICU/lib" "$BIN" "$loc" 2>&1 >/dev/null)
  { printf '# %s\n' "$prov"; DYLD_LIBRARY_PATH="$ICU/lib" "$BIN" "$loc" 2>/dev/null; } > "$out"
  echo "$out: $prov"
done

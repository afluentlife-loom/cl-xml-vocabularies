#!/bin/bash
# tools/oxygen-verify-engine.sh — check that oxygen-install-engine.sh still
# writes what oXygen itself writes.
#
# WHY THIS EXISTS. The first version of the installer derived the format by
# reading oxygen.jar and got it wrong in a way that FAILED SILENTLY: oXygen
# accepted the options file, parsed no engine, and the only symptom was a
# scenario reporting "The transformer cl-xslt is not available anymore".
# The format is now taken from oXygen's own output rather than inferred —
# and this checks it has not drifted, which is the failure an oXygen upgrade
# would produce.
#
# It is READ-ONLY with respect to the real preferences: it copies them, strips
# the engine entry from the copy, runs the installer against the copy, and
# compares that entry to the one oXygen wrote. Nothing touches the original.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
PREFS="$HOME/Library/Preferences/com.oxygenxml"
KEY='custom.xslt.engines'

die () { echo "oxygen-verify-engine: $*" >&2; exit 1; }

OPTS=$(ls -t "$PREFS"/oxyOptionsSa*.xml 2>/dev/null | head -1) || true
[ -n "${OPTS:-}" ] && [ -f "$OPTS" ] || die "no oXygen options file under $PREFS"
grep -q "<String>$KEY</String>" "$OPTS" \
  || die "no '$KEY' entry in $OPTS — add the engine through oXygen's
    Preferences > XML > XSLT-XQuery > Custom Engines first, or run
    tools/oxygen-install-engine.sh with oXygen closed."

TMP=$(mktemp -d); trap 'rm -rf "$TMP"' EXIT
cp "$OPTS" "$TMP/authoritative.xml"

python3 - "$TMP" "$KEY" <<'PYEOF'
import re, sys, os
tmp, key = sys.argv[1], sys.argv[2]
s = open(os.path.join(tmp, 'authoritative.xml'), encoding='utf-8').read()
pat = re.compile(r'\n\t*<entry>\s*<String>' + re.escape(key) + r'</String>.*?</entry>', re.S)
stripped = pat.sub('', s, count=1)
assert key not in stripped, 'more than one entry for the key'
open(os.path.join(tmp, 'stripped.xml'), 'w', encoding='utf-8').write(stripped)
PYEOF

CL_XSLT_OXYGEN_OPTS="$TMP/stripped.xml" "$ROOT/tools/oxygen-install-engine.sh" >/dev/null

python3 - "$TMP" "$KEY" <<'PYEOF'
import re, sys, os
tmp, key = sys.argv[1], sys.argv[2]
def entry(name):
    s = open(os.path.join(tmp, name), encoding='utf-8').read()
    m = re.search(r'<entry>\s*<String>' + re.escape(key) + r'</String>.*?</entry>', s, re.S)
    return m.group(0) if m else None
a, b = entry('authoritative.xml'), entry('stripped.xml')
if a == b:
    print(f'PASS  installer reproduces oXygen\'s own {key} entry exactly ({len(a)} chars)')
else:
    import difflib
    print(f'FAIL  installer output differs from oXygen\'s')
    for l in list(difflib.unified_diff((a or '').splitlines(), (b or '').splitlines(),
                                       'oxygen', 'installer', lineterm=''))[:40]:
        print('   ', l)
    sys.exit(1)
PYEOF

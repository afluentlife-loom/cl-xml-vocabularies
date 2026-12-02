#!/bin/bash
# tools/oxygen-install-engine.sh — register bin/cl-xslt as a custom XSLT
# engine in oXygen, so it appears in a transformation scenario's engine
# list beside Saxon-HE/PE/EE.
#
# WHAT IT WRITES. Option key `custom.xslt.engines`, an array whose items
# are serialized as <xsltCustomEngines> inside <xsltCustomEngines-array>.
# Fields: name, cmd, description, workingDirectory, outEncoding,
# outContentType, errEncoding, keyStroke, isBuiltin, showConsole; unset
# ones are <null/>, not omitted.
#
# THIS FORMAT WAS TAKEN FROM OXYGEN, NOT DERIVED. A first attempt read it
# out of oxygen.jar and got it wrong in a way that failed silently: the
# bytecode pairs the string "xsltCustomEngines" with class CmdLineInfo,
# which looked like key -> type but is actually the SERIALIZATION ALIAS
# TABLE — alias -> class. So `xsltCustomEngines` is the ELEMENT name and
# the key is `custom.xslt.engines`. Written the wrong way round, oXygen
# accepted the file, parsed no engine, and left the Custom Engines table
# empty; the only symptom was a scenario reporting "The transformer
# cl-xslt is not available anymore". The format below is what oXygen
# itself wrote after the engine was added through its Preferences dialog,
# and tools/oxygen-verify-engine.sh checks this script still reproduces
# it byte for byte.
#
# THE MACROS are ${xsl} ${xml} ${out}: filesystem paths. The `u`-suffixed
# forms (${xslu} etc.) are the URL variants; cl-xslt accepts either, so a
# scenario author can use whichever without the engine caring. ${out} is
# a path the engine WRITES — oXygen does not read the result from stdout.
#
# WHY IT REFUSES WHILE OXYGEN IS RUNNING. oXygen holds its options in
# memory and rewrites the whole file on exit. Writing underneath a live
# instance is not a race that sometimes loses — it ALWAYS loses, and it
# takes any preference changed in that session with it.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
BIN="${CL_XSLT_BIN:-$ROOT/bin/cl-xslt}"
NAME="${CL_XSLT_ENGINE_NAME:-cl-xslt}"
PREFS="$HOME/Library/Preferences/com.oxygenxml"

die () { echo "oxygen-install-engine: $*" >&2; exit 1; }

[ -x "$BIN" ] || die "no binary at $BIN — run tools/build-cli.sh first"

if [ -z "${CL_XSLT_OXYGEN_OPTS:-}" ] && pgrep -f "Oxygen XML" >/dev/null 2>&1; then
  die "oXygen is RUNNING (pid $(pgrep -f 'Oxygen XML' | tr '\n' ' ')).
    It rewrites its options file on exit, so anything written now is
    discarded — along with any preference changed in this session.
    Quit oXygen, re-run this, then start oXygen again."
fi

# CL_XSLT_OXYGEN_OPTS overrides the target file. Its reason for existing
# is that it lets this script be exercised against a COPY before it is
# ever pointed at the real preferences — the write is the irreversible
# part, so it should be provable somewhere harmless first.
OPTS="${CL_XSLT_OXYGEN_OPTS:-}"
if [ -z "$OPTS" ]; then
  OPTS=$(ls -t "$PREFS"/oxyOptionsSa*.xml 2>/dev/null | head -1) || true
fi
[ -n "$OPTS" ] || die "no oXygen options file under $PREFS"
[ -f "$OPTS" ] || die "no such options file: $OPTS"

STAMP=$(date +%Y%m%d-%H%M%S)
cp "$OPTS" "$OPTS.backup-$STAMP"
echo "backed up  $OPTS.backup-$STAMP"

BIN="$BIN" NAME="$NAME" OPTS="$OPTS" python3 - <<'PYEOF'
import os, re, html
opts, binp, name = os.environ['OPTS'], os.environ['BIN'], os.environ['NAME']
s = open(opts, encoding='utf-8').read()

cmd = f'{binp} -xsl:${{xsl}} -s:${{xml}} -o:${{out}}'
def f(n, inner):
    return f'\t\t\t\t\t<field name="{n}">\n\t\t\t\t\t\t{inner}\n\t\t\t\t\t</field>'
def S(v): return f'<String>{html.escape(v, quote=False)}</String>'

item = '\n'.join([
    '\t\t\t\t<xsltCustomEngines>',
    f('outEncoding', '<null/>'),
    f('outContentType', '<null/>'),
    f('errEncoding', '<null/>'),
    f('cmd', S(cmd)),
    f('description', S('cl-xml-vocabularies XSLT 3.0 engine')),
    f('name', S(name)),
    f('workingDirectory', S(os.path.dirname(os.path.dirname(binp)))),
    f('keyStroke', '<null/>'),
    f('isBuiltin', '<Boolean>false</Boolean>'),
    f('showConsole', '<Boolean>true</Boolean>'),
    '\t\t\t\t</xsltCustomEngines>'])

entry = ('\t\t<entry>\n\t\t\t<String>custom.xslt.engines</String>\n'
         '\t\t\t<xsltCustomEngines-array>\n' + item +
         '\n\t\t\t</xsltCustomEngines-array>\n\t\t</entry>')

pat = re.compile(r'\t*<entry>\s*<String>custom\.xslt\.engines</String>.*?</entry>', re.S)
if pat.search(s):
    s = pat.sub(lambda m: entry, s, count=1); action = 'replaced'
else:
    anchor = '<serializableOrderedMap>'
    i = s.index(anchor) + len(anchor)
    s = s[:i] + '\n' + entry + s[i:]; action = 'added'
open(opts, 'w', encoding='utf-8').write(s)
print(f'{action}    custom.xslt.engines -> {name}')
print(f'cmd        {cmd}')
PYEOF

python3 -c "import xml.dom.minidom,sys; xml.dom.minidom.parse('$OPTS')" \
  || { cp "$OPTS.backup-$STAMP" "$OPTS"; die "result was not well-formed XML — RESTORED from backup"; }
echo "verified   options file still parses"
echo
echo "Next: start oXygen. The engine appears as '$NAME' in"
echo "  Preferences > XML > XSLT-FO-XQuery > XSLT  (Custom engines)"
echo "and in a scenario's Transformer dropdown."

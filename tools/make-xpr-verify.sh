#!/bin/bash
# tools/make-xpr-verify.sh — check that make-xpr.xsl still emits the shape
# oXygen writes.
#
# WHY. The custom-engine arc's lesson: a configuration format inferred from
# an implementation is a guess that VALIDATES — oXygen accepted a wrong
# options file in silence and the only symptom was a scenario failing much
# later. The .xpr format here was COPIED from a project oXygen wrote, and
# this guards that copy against drift, which is what an oXygen upgrade or a
# careless edit to the stylesheet would produce.
#
# Default: compare against the recorded expectation below. With
# `--against FILE`, compare against a real oXygen-written .xpr instead,
# which is how the expectation was derived and how to re-derive it.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
AGAINST=""; KEEP=0
while [ $# -gt 0 ]; do
  case "$1" in
    --against) AGAINST="$2"; shift 2;;
    --keep)    KEEP=1; shift;;
    *) echo "usage: make-xpr-verify.sh [--against OXYGEN.xpr] [--keep]" >&2; exit 2;;
  esac
done

TMP=$(mktemp -d); [ $KEEP -eq 1 ] || trap 'rm -rf "$TMP"' EXIT
mkdir -p "$TMP/src"
cp "$ROOT/specs/to-semantic-xhtml.xsl" "$TMP/src/" 2>/dev/null \
  || { echo "make-xpr-verify: needs specs/to-semantic-xhtml.xsl" >&2; exit 1; }
printf '<r/>' > "$TMP/src/a.xml"; printf '<r/>' > "$TMP/src/b.xml"

"$ROOT/tools/make-xpr.sh" --dir "$TMP/src" --stylesheet to-semantic-xhtml.xsl \
    --engine Saxon-PE --engine cl-xslt --out "$TMP/generated.xpr" --force >/dev/null

AGAINST="$AGAINST" GEN="$TMP/generated.xpr" python3 - <<'PYEOF'
import os, re, sys

# Recorded from a .xpr oXygen 26.1 wrote. Field ORDER is part of the
# expectation because that is how oXygen serialises the bean, and a
# reordering is exactly the kind of drift worth catching early.
EXPECTED = ['advancedOptionsMap','name','baseURL','footerURL','fOPMethod',
    'fOProcessorName','headerURL','inputXSLURL','inputXMLURL','defaultScenario',
    'isFOPPerforming','type','saveAs','openInBrowser','outputResource',
    'openOtherLocationInBrowser','locationToOpenInBrowserURL','openInEditor',
    'showInHTMLPane','showInXMLPane','showInSVGPane','showInResultSetPane',
    'useXSLTInput','xsltParams','cascadingStylesheets','xslTransformer','extensionURLs']
ASSOC_FIELDS = ['url','scenarioIds','scenarioTypes','scenarioStorageLocations']
KEYS = [('scenario.associations','scenarioAssociation-array'), ('scenarios','scenario-array')]

def fields(block):
    return re.findall(r'<field name="([^"]+)">', block)
def first(pat, s):
    m = re.search(pat, s, re.S); return m.group(0) if m else None

gen = open(os.environ['GEN'], encoding='utf-8').read()
ref_path = os.environ.get('AGAINST') or ''
if ref_path:
    ref = open(ref_path, encoding='utf-8').read()
    EXPECTED = fields(first(r'<scenario>.*?</scenario>', ref))
    ASSOC_FIELDS = fields(first(r'<scenarioAssociation>.*?</scenarioAssociation>', ref))
    KEYS = re.findall(r'<entry>\s*<String>([^<]*)</String>\s*<([a-zA-Z-]+)', ref)
    src = f'oXygen file {ref_path}'
else:
    src = 'recorded expectation (oXygen 26.1)'

fails = []
gs = fields(first(r'<scenario>.*?</scenario>', gen))
if gs != EXPECTED:
    fails.append(f'scenario fields differ from {src}\n'
                 f'      expected {len(EXPECTED)}: {EXPECTED}\n'
                 f'      got      {len(gs)}: {gs}')
ga = fields(first(r'<scenarioAssociation>.*?</scenarioAssociation>', gen))
if ga != ASSOC_FIELDS:
    fails.append(f'association fields differ: expected {ASSOC_FIELDS}, got {ga}')
gk = re.findall(r'<entry>\s*<String>([^<]*)</String>\s*<([a-zA-Z-]+)', gen)
if gk != KEYS:
    fails.append(f'option entries differ: expected {KEYS}, got {gk}')
# Structural invariants that do not depend on the reference.
for want in ('<projectTree', '<folder path=', 'xml:space="preserve"'):
    if want not in gen: fails.append(f'missing {want!r}')
n_ids  = len(re.findall(r'<String>', first(r'scenarioIds">\s*<list>.*?</list>', gen)))
n_typ  = len(re.findall(r'<String>', first(r'scenarioTypes">\s*<list>.*?</list>', gen)))
n_byte = len(re.findall(r'<Byte>',   first(r'scenarioStorageLocations">\s*<list>.*?</list>', gen)))
if not (n_ids == n_typ == n_byte):
    fails.append(f'association lists must be parallel: ids={n_ids} types={n_typ} storage={n_byte}')

if fails:
    print('FAIL  make-xpr.xsl has drifted from ' + src)
    for f in fails: print('   ', f)
    sys.exit(1)
print(f'PASS  make-xpr.xsl matches {src} '
      f'({len(EXPECTED)} scenario fields in order, {len(ASSOC_FIELDS)} association fields, '
      f'{len(KEYS)} option entries)')
PYEOF

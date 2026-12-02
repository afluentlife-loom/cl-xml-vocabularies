#!/bin/sh
# The engine's verdict on EVERY XSLT 3.0 suite case, one row per case:
#   docs/xslt30-verdicts.tsv   SET <tab> CASE <tab> VERDICT [<tab> REASON]
#
# VERDICT is OK, FAIL, ERR, SKIP, N/A or OPT. A skip the catalog's own
# dependencies decide is one of two things: N/A, a case written for ANOTHER
# processor (another spec or Unicode version, or one WITHOUT a feature this
# engine has: `satisfied=NIL'); or OPT, a case wanting an OPTIONAL feature
# the driver's *UNSUPPORTED-FEATURES* declines (`satisfied=T': the namespace
# axis, disable-output-escaping, XML 1.1). Neither is a defect in the
# required core; OPT is a capability the engine could claim. A set the
# driver skips WHOLE prints no per-case lines; it is one row with CASE `*'.
#
#   tools/xslt30-verdicts.sh              run the survey, then parse
#   tools/xslt30-verdicts.sh --from-log   parse the last run's log again
#
# tools/xslt30-survey.sh gives per-set totals; this is the same run with
# :verbose t, its per-case lines (printed before each set's summary row)
# attributed to their set. It is the ENGINE's half of the Rust tier's
# destination report (tools/rust-destination.lisp): a case the engine
# passes is one the compiled tier should one day reproduce, and one it
# fails is the engine's gap before it is the Rust tier's.
#
# The heap is the survey's, for the survey's reason (see that script).
# About 14 minutes wall.
set -e
cd "$(dirname "$0")/.."
CL_SOURCE_REGISTRY="$(pwd -P)//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
log="${TMPDIR:-/tmp}/xslt30-verdicts.log"
if [ "${1:-}" != "--from-log" ]; then
    sbcl --dynamic-space-size 24576 --non-interactive \
        --load ~/quicklisp/setup.lisp \
        --eval '(asdf:load-system :cl-xml-vocabularies/test)' \
        --eval '(load "test/xslt30-driver.lisp")' \
        --eval '(cl-xml-vocabularies/test::run-xslt30-survey :verbose t)' > "$log" 2>&1
fi
awk '
    function dep(r) {
        if (r ~ /^\(?feature=.* satisfied=T\)?$/) return "OPT"
        if (r ~ /^\(?(spec|feature|unicode-version|package_version_resolution|year_component_values|default_html_version)=/) return "N/A"
        return ""
    }
    /^  \[skip set / {
        line = $0; sub(/^  \[skip set /, "", line); sub(/\]$/, "", line)
        split(line, f, " "); why = line; sub(/^[^ ]+ — /, "", why)
        printf "%s\t*\t%s\t%s\n", f[1], dep(why), why; next
    }
    /^  (OK|FAIL|SKIP|ERR) +[^ ]/ {
        n++; verdict[n] = $1; name[n] = $2
        r = $0; sub(/^  [A-Z]+ +[^ ]+ */, "", r); reason[n] = r
        if ($1 == "SKIP" && dep(r) != "") verdict[n] = dep(r)
        next
    }
    /^\[ *[0-9]+\/ *[0-9]+\]/ {
        line = $0; sub(/^\[[^]]*\]/, "", line); split(line, f, " ")
        for (i = 1; i <= n; i++)
            if (verdict[i] == "OK") printf "%s\t%s\t%s\n", f[2], name[i], verdict[i]
            else printf "%s\t%s\t%s\t%s\n", f[2], name[i], verdict[i], reason[i]
        n = 0
    }' "$log" |
# A REASON that names a file names it absolutely; the checkout's own
# directory becomes <checkout>, so the tracked table carries no machine's
# path (2026-10-22: ten rows did).
ROOT="$(pwd -P)" perl -pe 's/\Q$ENV{ROOT}\E/<checkout>/g' > docs/xslt30-verdicts.tsv
grep -E "^  TOTAL" "$log" || true
echo "== $(wc -l < docs/xslt30-verdicts.tsv | tr -d ' ') case verdicts in docs/xslt30-verdicts.tsv ($(cut -f3 docs/xslt30-verdicts.tsv | sort | uniq -c | tr '\n' ' '))"

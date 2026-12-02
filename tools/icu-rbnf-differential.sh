#!/bin/sh
# The CLDR rule-based number format interpreter (src/fn/rbnf.lisp)
# against ICU: every public rule set of every locale in data/cldr/rbnf,
# -20..2100 and a spread of numbers up to 10^15 — 1,748,812 cases at
# CLDR 48, about a minute.
#
#   tools/icu-rbnf-differential.sh [LOCALE ...]
#
# Exits 1 on any WORDS or PATTERN mismatch; tools/icu-rbnf-differential.lisp
# says what the buckets are, and why the third (ICU's own int32 overflow)
# is not a failure. The first five per rule set go to
# the report ($RBNF_REPORT, default $TMPDIR/icu-rbnf-differential.txt).
#
# RUN IT when data/cldr/ is upgraded, or when rbnf.lisp changes: the
# gate's test-gap-rbnf-number-words holds 27 claims, this holds all of
# CLDR. ICU is found at $ICU (default: Homebrew's icu4c@78) and must
# carry the SAME CLDR version as data/cldr/ — checked before anything
# runs, since a version skew would read as thousands of interpreter bugs.
# The oracle is built outside the repo ($TMPDIR/icu-rbnf-oracle), from
# tools/icu-rbnf-oracle.c, each run.
set -e
cd "$(dirname "$0")/.."
# Pin the source registry to THIS checkout: from a git worktree ASDF
# otherwise resolves cl-xml-vocabularies in the PRIMARY tree, and the
# differential would test whatever rbnf.lisp is checked out there (the
# script-pins guard; tools/as-attribute-domain.sh has the measurement).
CL_SOURCE_REGISTRY="$(pwd)//:${CL_SOURCE_REGISTRY:-}"
export CL_SOURCE_REGISTRY
ICU="${ICU:-$(brew --prefix icu4c@78 2>/dev/null || echo /opt/homebrew/opt/icu4c@78)}"
TMP="${TMPDIR:-/tmp}"
ORACLE="$TMP/icu-rbnf-oracle"
REPORT="${RBNF_REPORT:-$TMP/icu-rbnf-differential.txt}"
CLDR=48

cc -O2 -I"$ICU/include" -L"$ICU/lib" -licui18n -licuuc -Wl,-rpath,"$ICU/lib" \
   -o "$ORACLE" tools/icu-rbnf-oracle.c
HAVE="$("$ORACLE" --cldr-version)"
case "$HAVE" in
  "$CLDR"|"$CLDR".*) ;;
  *) echo "ICU at $ICU carries CLDR $HAVE; data/cldr/ is CLDR $CLDR. Set ICU= to a matching build." >&2
     exit 2 ;;
esac

LOCALES=""
for l in "$@"; do LOCALES="$LOCALES \"$l\""; done

sbcl --dynamic-space-size 3072 --non-interactive \
     --load ~/quicklisp/setup.lisp \
     --eval '(handler-bind ((warning (function muffle-warning))) (asdf:load-system "cl-xml-vocabularies/impl"))' \
     --load tools/icu-rbnf-differential.lisp \
     --eval "(let ((r (apply (function cl-xml-vocabularies/fn::run-rbnf-differential)
                             :oracle \"$ORACLE\" :report \"$REPORT\"
                             (and '($LOCALES) (list :locales '($LOCALES))))))
              (format t \"~&ICU CLDR $HAVE: ~d cases; words ~d, pattern ~d, icu-int32 ~d~%\"
                      (getf r :cases) (getf r :words) (getf r :pattern) (getf r :icu-int32))
              (dolist (s (getf r :sets)) (format t \"  ~{~a %~a ~d~}~%\" s))
              (when (plusp (+ (getf r :words) (getf r :pattern)))
                (format t \"report: $REPORT~%\")
                (sb-ext:exit :code 1)))"

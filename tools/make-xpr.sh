#!/bin/bash
# tools/make-xpr.sh — generate an oXygen project (.xpr) for a directory,
# wiring its files to one or more transformation scenarios.
#
#   tools/make-xpr.sh --dir specs --stylesheet to-semantic-xhtml.xsl \
#       --engine Saxon-PE --engine cl-xslt --out specs/specs.generated.xpr
#
# Each --engine adds a scenario over the same stylesheet, writing to a
# distinct output so running them all leaves files you can diff. That is
# the point: two engines, one scenario set, one diff.
#
# It runs tools/make-xpr.xsl THROUGH bin/cl-xslt — the generator is a
# workload for the engine it configures oXygen to run.
#
# IT WILL NOT OVERWRITE A PROJECT OXYGEN IS HOLDING. oXygen owns the .xpr
# it has open and rewrites it on exit, so a write underneath it is
# discarded — observed, not assumed: it dropped 182 lines of scenario
# config from specs.xpr mid-session. Use a distinct --out name and treat
# the generated file as write-only; scenario edits made in oXygen's UI do
# not flow back here.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
BIN="${CL_XSLT_BIN:-$ROOT/bin/cl-xslt}"
DIR=""; STYLESHEET=""; OUT=""; ENGINES=(); PATTERN="*.xml"; FORCE=0; LABEL=""

die () { echo "make-xpr: $*" >&2; exit 1; }

while [ $# -gt 0 ]; do
  case "$1" in
    --dir)        DIR="$2"; shift 2;;
    --stylesheet) STYLESHEET="$2"; shift 2;;
    --engine)     ENGINES+=("$2"); shift 2;;
    --pattern)    PATTERN="$2"; shift 2;;
    --out)        OUT="$2"; shift 2;;
    --label)      LABEL="$2"; shift 2;;
    --force)      FORCE=1; shift;;
    -h|--help)    sed -n '2,25p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'; exit 0;;
    *) die "unknown option $1";;
  esac
done

[ -n "$DIR" ]        || die "--dir is required"
[ -n "$STYLESHEET" ] || die "--stylesheet is required"
[ ${#ENGINES[@]} -gt 0 ] || ENGINES=("Saxon-PE")
[ -d "$DIR" ]        || die "no such directory: $DIR"
[ -x "$BIN" ]        || die "no binary at $BIN — run tools/build-cli.sh first"
[ -f "$DIR/$STYLESHEET" ] || die "no stylesheet at $DIR/$STYLESHEET"

NAME="$(basename "${OUT:-$DIR/$(basename "$DIR").generated.xpr}")"; NAME="${NAME%.xpr}"
OUT="${OUT:-$DIR/$NAME.xpr}"
# Scenario label defaults to the stylesheet's basename, which reads far
# better in oXygen's scenario list than the filename with its extension.
LABEL="${LABEL:-$(basename "$STYLESHEET" .xsl)}"

if [ -e "$OUT" ] && [ "$FORCE" -eq 0 ]; then
  die "$OUT already exists — pass --force to replace it.
    If oXygen has it open, close the project first: oXygen rewrites the
    .xpr it holds on exit and would discard whatever is written now."
fi
if pgrep -f "Oxygen XML" >/dev/null 2>&1 && [ "$FORCE" -eq 0 ]; then
  echo "make-xpr: note — oXygen is running. Writing a project it does NOT" >&2
  echo "    have open is safe; if it has this one open, close it first." >&2
fi

DECL="$(mktemp -t xpr-decl).xml"; trap 'rm -f "$DECL"' EXIT
{
  printf '<xpr-project name="%s" folder=".">\n' "$NAME"
  for e in "${ENGINES[@]}"; do
    # One scenario per engine. The FIRST engine keeps the plain output
    # name; the others fold the engine into it, so running them all
    # leaves one file per engine side by side, ready to diff.
    if [ "$e" = "${ENGINES[0]}" ]; then suffix=""; else suffix=".$e"; fi
    printf '  <scenario name="%s via %s" xsl="${pdu}/%s" engine="%s" output="${cfn}%s.xhtml"/>\n' \
           "$LABEL" "$e" "$STYLESHEET" "$e" "$suffix"
  done
  # Associate every matching file EXCEPT the stylesheet itself.
  for f in "$DIR"/$PATTERN; do
    b="$(basename "$f")"
    [ "$b" = "$STYLESHEET" ] && continue
    [ -f "$f" ] || continue
    printf '  <associate url="%s"/>\n' "$b"
  done
  printf '</xpr-project>\n'
} > "$DECL"

"$BIN" -xsl:"$ROOT/tools/make-xpr.xsl" -s:"$DECL" -o:"$OUT"

printf 'wrote %s\n' "$OUT"
printf '  scenarios   %s\n' "$(printf '%s ' "${ENGINES[@]}")"
printf '  associated  %s files\n' "$(grep -c '<associate' "$DECL")"

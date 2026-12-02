# Tests and the gate

How the project decides a change is done, and how to run the same checks.
The numbers the newest gate run measured are in
[release-scorecard.md](release-scorecard.md).

## The gate

The project's definition of done is one script that runs every suite —
the conformance drivers and the drift guards — and must report
`STATUS: GREEN`. From the repository's directory:

```bash
sbcl --dynamic-space-size 3072 --non-interactive \
     --load tools/verify-everything.lisp \
     --eval '(cl-xml-vocabularies/verify:run-all)'
```

Pass `:include-qt3 t` to `run-all` for the full QT3/QT4 sweep (it refuses
below 3 GB of heap, naming the command). The full XSLT 3.0 survey has its
own script, `tools/xslt30-survey.sh`, because it needs a larger heap.

## What the gate holds

The gate does not re-count passes; it holds every known failure by NAME or
under a per-set CEILING, so a new failure turns it red. The bookings are
`test/qt4-gate.sexp`, `test/xslt40-gate.sexp` and the band files beside
them (`test/*-band.sexp`), `*xslt30-ceiling-sets*`
(`test/xslt30-driver.lisp`), the QT3 bands' booked names
(`test/qt3-driver.lisp`), `*manifest-ceilings*`
(`test/sparql-dawg/manifest.lisp`) and
`xforms/data/xforms11-model-gate.sexp`.

The XQuery Update Facility is implemented and runs in the QT4 gate (its
`upd/` sets), with its remaining failures booked there like any other
set's.

`docs/release-scorecard.md` is made from one gate's results stream (the
newest full gate's, named there by its commit and the stream's SHA-256),
and `docs/compatibility-matrix.md` from `docs/declined-features.md` and the
booking files; the gate suite `release-scorecard` holds both pages, and
README's numbers, to the records they are made from.

## Where the test corpora come from

None of the large conformance suites is committed. `data/corpora.sexp`
names each one — QT3 (`w3c/qt3tests`), XSLT 3.0 (`w3c/xslt30-test`), QT4
(`qt4cg/qt4tests`), XSLT 4.0 (`qt4cg/xslt40-test`), rdf-tests
(`w3c/rdf-tests`), XT-Speedo (`Saxonica/XT-Speedo`), XSpec, the W3C XML
Conformance Test Suite and the XForms 1.1 test suite — with an exact
upstream commit (or URL and SHA-256) and the steps that turn it into the
file set the suites read. `cl-xml-vocabularies/corpora` fills a local
read-only cache from that on first use; `tools/corpus.sh` drives it from a
shell. A suite whose corpus is absent reports a skip, not a pass.

Small suites committed with their licences: James Clark's RELAX NG suites
(`test/relaxng/`), the Schematron conformance suite (`test/schematron/`),
W3C's SCXML 1.0 implementation report tests (`scxml/test/w3c/`), and this
project's own XLink 1.1 suite (`test/xlink-test/`).

Two on-demand differentials against SaxonC run over a private
WordprocessingML workload that is not in this repository; they read it
from the directory named by `CL_XML_VOCABULARIES_WORKLOAD` and report
`SKIPPED` when it is unset (`tools/saxon-real-workload.lisp`,
`tools/lexer-bench.lisp`).

# Scorecard: one gate, suite by suite

Every number on this page is read from one gate's results stream (its
grammar is tools/gate-results/gate-results.rnc), none written by hand.
The gate ran commit 0123456789abcdef0123456789abcdef01234567
(SBCL 2.6.9), starting 2026-11-29T00:00:00Z; the stream is green.xml, 889 bytes,
SHA-256 fcc7f4021f05c76fae1140f199a94e39a3cbec9d04d2223b8bc458ac562eb30a.

tools/release-scorecard.lisp reads the stream (READ-STREAM) into
data/release-scorecard.sexp and renders this page from it
(RENDER-SCORECARD); the gate suite release-scorecard holds the page to the
data. A suite's pass, fail, skip and booked are its `<result>`: booked counts
the failures the tree books by name or ceiling, which keep the gate green;
fail, the failures nothing books; skip, what the suite did not run. Each
suite counts its own unit — a corpus driver its cases, a guard its checks.

## The gate

| pass | fail | skip | booked | status |
|---:|---:|---:|---:|---|
| 8 | 0 | 1 | 1 | GREEN |

## The four W3C test corpora, case by case

From the stream's case records, each case once per corpus: pass when a
suite passed it, fail when one failed it and none passed, not run when no
suite of the corpus ran it. Declined is that corpus's total in
docs/declined-features.md's terms: the cases not run that no suite of the
gate ran (a QT4 case a QT3 band ran is not run in QT4 and not declined).

| corpus | cases | pass | fail | not run | declined |
|---|---:|---:|---:|---:|---:|
| qt3 | 3 | 2 | 0 | 1 | 1 |
| qt4 | 2 | 1 | 1 | 0 | 0 |

## The project's conformance catalogue

Beside the W3C corpora: the cases the census plans derived from the
specification text that the W3C suites do not test, in their formats
(data/conformance-catalogue/; docs/conformance-beyond-the-w3c-suites.md has
them by section), run by the suite conformance-catalogue. Its pass counts its
cases and three checks of its own (the catalogue is its regeneration, every
booked case has its reason, the documentation page is its render).

| suite | pass | fail | skip | booked |
|---|---:|---:|---:|---:|
| conformance-catalogue | not in this stream | | | |

## The corpora's suites

The gate labels that run each upstream suite, with their own counts.

| corpus | suite | pass | fail | skip | booked |
|---|---|---:|---:|---:|---:|
| QT3 (XPath and XQuery 3.1) | qt3-implemented (the XPath band) | 2 | 0 | 1 | — |
| QT3 (XPath and XQuery 3.1) | qt3-xquery-band-booked (the XQuery band) | not in this stream | | | |
| QT3 (XPath and XQuery 3.1) | qt3-misc-band | not in this stream | | | |
| QT4 (XPath and XQuery 4.0 drafts) | qt4-gate | 1 | 0 | — | 1 |
| QT4 (XPath and XQuery 4.0 drafts) | qt4-31-band (QT4's 3.1-only cases at 3.1) | not in this stream | | | |
| XSLT 3.0 | xslt30-ceilings | not in this stream | | | |
| XSLT 3.0 | xslt30-conformance | not in this stream | | | |
| XSLT 3.0 | xslt30-10-band | not in this stream | | | |
| XSLT 4.0 (draft) | xslt40-gate | not in this stream | | | |
| XSLT 4.0 (draft) | xslt40-30-band | not in this stream | | | |
| XSLT 4.0 (draft) | xslt40-regex20-band | not in this stream | | | |
| W3C XML Conformance Test Suite | xmlconf-ceilings | not in this stream | | | |
| RDF 1.1 syntaxes | rdfxml-conformance | not in this stream | | | |
| RDF 1.1 syntaxes | turtle-conformance | not in this stream | | | |
| RDF 1.1 syntaxes | ntriples-conformance | not in this stream | | | |
| SPARQL 1.1 | sparql-manifest-ceilings | not in this stream | | | |
| SPARQL 1.1 | sparql-dawg-curated | not in this stream | | | |
| RELAX NG | relaxng-spectest | not in this stream | | | |
| RELAX NG | relaxng-compacttest | not in this stream | | | |
| ISO Schematron | schematron-conformance | not in this stream | | | |
| ISO Schematron | schematron-2025 | not in this stream | | | |
| ISO Schematron | schematron-edition-deltas | not in this stream | | | |
| XLink, XPointer, XInclude | xlink-conformance | not in this stream | | | |
| XLink, XPointer, XInclude | xpointer-conformance | not in this stream | | | |
| XLink, XPointer, XInclude | xinclude-conformance | not in this stream | | | |
| XForms 1.1 | xforms | not in this stream | | | |
| SCXML 1.0 | scxml | not in this stream | | | |

## What the gate declines, per corpus

The cases each corpus skips that no suite of the gate ran, by verdict
(docs/declined-features.md has them cause by cause; principled, a spec
option, version or implementation-defined choice taken on purpose;
harness, a choice about what the gate runs; gap, the engine cannot do it).
Rebuilt from this stream, the table differs from
docs/declined-features.md for at least one corpus the stream ran.

| corpus | declined | principled | harness | gap |
|---|---:|---:|---:|---:|
| qt3 | 1 | 0 | 1 | 0 |

## Every suite

In the stream's order.

| suite | pass | fail | skip | booked |
|---|---:|---:|---:|---:|
| reader-test | 5 | 0 | — | — |
| qt3-implemented | 2 | 0 | 1 | — |
| qt4-gate | 1 | 0 | — | 1 |
| **3 suites** | **8** | **0** | **1** | **1** |

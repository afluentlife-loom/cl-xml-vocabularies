# The W3C SCXML implementation report (IRP) tests

Third-party material: W3C's SCXML 1.0 implementation report tests, under
the W3C Software and Document License
(https://www.w3.org/Consortium/Legal/copyright-software). They are kept as
published, unchanged.

## Provenance

- Published at https://www.w3.org/Voice/2013/scxml-irp/ (the test suite of
  State Chart XML (SCXML) 1.0, W3C Recommendation, 1 September 2015).
- Downloaded on 2026-11-23 by the selvedge-ccms project and committed there.
- Copied here from selvedge-ccms commit fe79a64 (`test/w3c/`), from its git
  objects (`git archive fe79a64 test/w3c`), byte for byte, on 2026-11-26 for
  internal record of 2026-11-26 (decision of 2026-11-25: the suite is taken from that copy, not fetched
  again). selvedge-ccms's own `README.md` and `results.sexp` there are that
  project's, and are not copied.

## What is here

- `manifest.xml`: the 200 tests, each with its conformance level, whether it
  is manual, its start file and its dependencies.
- `confXPath.xsl`: the transform that turns each test's `.txml` into its
  XPath-data-model form.
- `files.txt`: the 211 files the manifest names, as selvedge-ccms fetched
  them; each is in its numbered directory (`144/test144.txml`, …).

`scxml/test/w3c.lisp` runs them (the gate's `scxml` suite); the outcome of
every test is in `scxml/test/w3c-expected.sexp`. The converted tests are
written under the process's temporary directory, never here.

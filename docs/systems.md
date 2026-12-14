# Systems and layout

Reference: the ASDF systems `cl-xml-vocabularies.asd` defines, and where
their source lives. Install as [README.md](../README.md#install) says;
load any system below with `ql:quickload`.

## The main systems

The root system `cl-xml-vocabularies` is only the namespace vocabulary
packages; it does **not** include the engine.

| system | what |
|---|---|
| `cl-xml-vocabularies/impl` | the full engine: XPath + XSLT + XQuery + XPointer + XInclude + XLink + OOXML + RDF/SPARQL + the code DOM |
| `cl-xml-vocabularies/all` | the root's vocabulary packages with the SVG, XHTML5 and MathML ones (`cl-xmlns-*`); not the engine |
| `cl-xml-vocabularies/xpath` | XPath 2.0–4.0 (facade over `/xpath-syntax`, `/xpath-fn`, `/xpath-eval`) |
| `cl-xml-vocabularies/xslt` | the XSLT 3.0/4.0 processor (results are piece documents; `/dom-stp`'s `piece-materialize-stp` copies one out to cxml-stp — the `/xslt-stp` result sink was retired by internal record of 2026-12-06) |
| `cl-xml-vocabularies/xquery` | XQuery 3.1/4.0 and the XQueryX translator |
| `cl-xml-vocabularies/dom` | the navigator protocol and the native trees (slice scaffold, piece table); `/dom-stp`, `/dom-fxml`, `/dom-cxml`, `/dom-html5` are optional backends |
| `cl-xml-vocabularies/xsd` | XML Schema 1.1 type model and built-in types |
| `cl-xml-vocabularies/relaxng`, `/schematron` | RELAX NG validation; ISO Schematron compiled to XSLT |
| `cl-xml-vocabularies/xlink`, `/xpointer`, `/xinclude` | XLink 1.1, XPointer, XInclude 1.0 |
| `cl-xml-vocabularies/rdf`, `/sparql` | RDF 1.1 syntaxes and entailment; SPARQL 1.1 query and update |
| `cl-xml-vocabularies/ooxml` | OOXML / WordprocessingML package and editing layer |
| `cl-xml-vocabularies/code-dom` | Common Lisp source as an XML tree, queryable with XPath |
| `cl-xml-vocabularies/collation`, `/datetime`, `/xnum`, `/regex`, … | the value substrate the above share (UCA collation, date/time, XPath numerics, the regex dialect) |
| `cl-xml-vocabularies/test` | the test suites |
| `cl-xml-vocabularies-xforms` (in `xforms/`) | an XForms compiler's extension functions |
| `cl-xml-vocabularies-contrib/clos-navigator`, `/transforms`, `/form-schema`, `/web` (in `cl-xml-vocabularies-contrib.asd`) | contrib systems; the first two need the GPLv3+ library lwcells ([README.md](../README.md#dependencies)) |

`cl-xml-vocabularies.asd` defines about fifty systems; the rest are layers
of the above, project tooling (citation graphs, revision URIs, the
reltable) and test harnesses — each carries a `:description`.

## Layout

| path | what |
|---|---|
| `src/dom/` | the navigator protocol and its backends; the slice scaffold and piece table |
| `src/eval/`, `src/fn/` | the XPath evaluator and the F&O function library |
| `src/xslt/` | XSLT: compiler, instructions, patterns, builders, serializer |
| `src/xquery/` | the XQuery reader and the XQueryX translator |
| `src/xsd/`, `src/relaxng/`, `src/schematron/` | schema languages |
| `src/rdf/`, `src/sparql/` | RDF and SPARQL |
| `src/docx/`, `src/archive/` | OOXML / docx and archive access |
| `specs/` | the specifications, converted, so tools can query them by section (development tree only: the published tree leaves them out, and publishing a copy is decided per its licence) |
| `test/` | the suites and conformance drivers |
| `tools/` | the gate, differentials, spec tooling, benchmarks, the CLI builder |
| `docs/` | design notes, scope documents and the conformance reports |
| `xforms/` | the XForms compiler system |

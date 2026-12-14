# Extensions

The engine's extensions of the W3C languages, one entry each. Every other
door reads the languages as their specifications write them; the
implementation-defined choices are `src/eval/spec-rules.lisp`'s rules.

## The CL-qualified name test `pkg::sym`

(internal record of 2026-11-18, decision of 2026-11-18.)

*Door:* `code-query` (`cl-xml-vocabularies/code-dom`), XPath over a code
DOM — Common Lisp source projected as elements — and no other: in the
XPath, XQuery and XSLT doors (expressions and patterns, every version)
`pkg::sym` is XPST0003, as XPath 4.0 A.1 writes `::` only after an axis
name (XTSE0340 in a match pattern, XSLT 3.0 §5.5.2).

*Reading:* two NCNames joined by `::` whose first is no axis name, as a
name test.

*Resolution:* `pkg` and each element's recorded `@package` (the qualifier
as written) are each found by `find-package` in the package the element's
file is read in — its package-local nicknames first — and must be the same
package; `pkg` and `sym` are read as the CL reader reads an unescaped token
(upcased), and `sym` must equal the element's `@name`; a `pkg` that names
no package in the file of any element the query tests is the error
`code-query-unknown-package`, naming it — not an empty match.

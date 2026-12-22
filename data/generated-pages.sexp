;;;; data/generated-pages.sexp — the generated pages (internal record of 2026-12-08, decision of 2026-12-08;
;;;; docs/contributing/writing-standard.md rules 8 and 9): one entry a page,
;;;;   (:page PATH :writer TOOL :package NAME :render FORM :inputs (PATH ...))
;;;; PAGE is written by TOOL (loaded when NAME is not yet a package); FORM,
;;;; read in CL-USER and evaluated, returns the page's text; INPUTS are the
;;;; tracked data it is rendered from. tools/generated-pages.lisp (the gate
;;;; label `generated-pages') renders each one and compares: a page edited by
;;;; hand fails by name. Add a generated page here when its writer exists.
;;;; Each page ends with a provenance footer naming its writer; an entry may
;;;; say :FOOTER-MISSING REASON for a page whose writer does not emit one yet
;;;; (a mark that only falls: the label fails once the page has its footer).
;;;; GENERATED from data/gate-model.ttl by tools/gate-model.lisp (internal record of 2026-12-16):
;;;; "Add a generated page here" now means there, then (gate-model:write-views).
(
 (:page "docs/decisions/register.md"
  :writer "tools/decisions-register.lisp" :package "DECISIONS-REGISTER"
  :render "(decisions-register::render-private)"
  :inputs ("docs/decisions/register.xml" "docs/decisions/register-to-md.xsl"))
 (:page "docs/where-the-specifications-leave-a-choice.md"
  :writer "tools/decisions-register.lisp" :package "DECISIONS-REGISTER"
  :render "(decisions-register::render-public)"
  :inputs ("docs/decisions/register.xml" "tools/decisions-register/readings-to-md.xsl"))
 (:page "docs/decisions/README.md"
  :writer "tools/register-render.lisp" :package "REGISTER-RENDER"
  :render "(register-render:render-front)"
  :inputs ("docs/decisions/register.xml" "tools/register-render-pages.lisp"))
 (:page "docs/sbcl-dependence.md"
  :writer "tools/sbcl-dependence.lisp" :package "CL-XML-VOCABULARIES/SBCL-DEPENDENCE"
  :render "(cl-xml-vocabularies/sbcl-dependence::render (cl-xml-vocabularies/sbcl-dependence::read-census))"
  :footer-missing "its provenance is stated at the top; the writer gains the footer when the page is next regenerated"
  :inputs ("data/sbcl-dependence.sexp"))
 (:page "docs/specials-census.md"
  :writer "tools/specials-census.lisp" :package "SPECIALS-CENSUS"
  :render "(specials-census::render-to-string)"
  :footer-missing "its provenance is stated at the top; the writer gains the footer when the page is next regenerated"
  :inputs ("src/"))
 (:page "docs/dynamism-census.md"
  :writer "tools/dynamism-census.lisp" :package "DYNAMISM-CENSUS"
  :render "(dynamism-census::render-to-string)"
  :footer-missing "its provenance is stated at the top; the writer gains the footer when the page is next regenerated"
  :inputs ("src/eval/" "src/xslt/" "src/fn/"))
 (:page "docs/conformance-beyond-the-w3c-suites.md"
  :writer "tools/conformance-catalogue-doc.lisp" :package "CONFORMANCE-CATALOGUE-DOC"
  :render "(conformance-catalogue-doc::render (conformance-catalogue-doc::data))"
  :inputs ("data/conformance-catalogue/" "tools/spec-test-edges.lisp"))
)

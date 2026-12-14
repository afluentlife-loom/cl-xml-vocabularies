;;;; data/followed-drafts.sexp — the QT4 CG drafts bin/cl-xslt names in --version
;;;; and --help (tools/xslt-cli.lisp, FOLLOWED-DRAFTS): a row per draft, its file
;;;; in specs/, that file's SHA-256 as data/spec-cache.sexp records it, and its
;;;; status line as the draft's own w3c-doctype heading states it. The published
;;;; tree carries no specs/ (decision of 2026-11-30) and carries this, so a snapshot's CLI
;;;; names the drafts as the tip's does (internal record of 2026-12-01). Written by
;;;; XSLT-CLI::WRITE-FOLLOWED-DRAFTS from specs/; re-run it when a draft moves
;;;; (xqueryx-tests' X42z cells hold it to data/spec-cache.sexp and specs/).
(
 (:label "XSLT 4.0" :file "xslt-40.xml"
  :sha256 "3400bad273416152a405691e801119c131cf6f005e6b645ce03f42160e91ccb0"
  :status "Editor's Draft 11 November 2026")
 (:label "XPath 4.0" :file "xpath-40.xml"
  :sha256 "5ccc7db2eca685923633d95ed0ca2906a5fa3d453055dd454cf8a8a3b4ddceac"
  :status "Editor's Draft 11 November 2026")
 (:label "F&O 4.0" :file "functions-and-operators-40.xml"
  :sha256 "f9e678460bfd9c1d99e321abaccfe1c37dfe589ddb26ba46cf9109c759ca0bfc"
  :status "Editor's Draft 11 November 2026")
)

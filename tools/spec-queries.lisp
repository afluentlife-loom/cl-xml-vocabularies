;;;; tools/spec-queries.lisp — named XPath queries over the tracked spec
;;;; MARKUP, and the parity guard that keeps them honest.
;;;;
;;;; WHY THIS FILE EXISTS. tools/spec-prose.lisp reads a specification
;;;; by stripping its tags and searching the characters: `error-prose'
;;;; finds a code's definition by "the LAST occurrence is the
;;;; definition", `find-prose' returns 700-character windows around a
;;;; substring. David, 2026-09-04: "stripping tags from a document for
;;;; a LLM to read is an entropy smell. Structured documents are
;;;; valuable because entropy reducing work has been done on them and
;;;; reverting that is throwing out all that work." A tracked spec
;;;; carries its decisions as markup — this span is an error's
;;;; definition, this anchor is cited from these sections, this is a
;;;; [Definition:] — and a query over the markup answers with the
;;;; decision, not with characters near it.
;;;;
;;;; WHAT IT IS. A REGISTRY of named queries (DEFINE-SPEC-QUERY): each
;;;; has a name, parameters, one sentence of intent, an XPath 3.1
;;;; template over the SEMANTIC form of a tracked document (the raw
;;;; XHTML raised through specs/to-semantic-xhtml.xsl, so that every
;;;; section is a `section[@id]' whatever generation of W3C toolchain
;;;; wrote the document), and at least one CELL — a known answer that
;;;; the guard checks. (REGISTRY) prints the whole surface in one
;;;; screen: that compactness is the point for a reader that pays per
;;;; token.
;;;;
;;;; THE PARITY GUARD (CHECK), automated and never adjudicated by
;;;; reading: (1) for every tracked document, the tag-stripped text
;;;; spec-prose produces and the string-value of the parsed document
;;;; agree character for character once whitespace is removed — so the
;;;; parse lost nothing the strip kept, and the strip kept nothing the
;;;; parse has not; (2) every registered cell's answer is a substring
;;;; of that raw text — transform → raw, so a query cannot invent
;;;; prose; (3) every query has a docstring and a cell, the registry is
;;;; non-empty, and a query for a code no document defines answers
;;;; nothing (the known-bad control).
;;;;
;;;; THE TWO SHAPES A CODE'S DEFINITION TAKES, measured 2026-09-04 over
;;;; the eleven documents: the XSLT family (2.0, 3.0) anchors the
;;;; definition IN THE PROSE as `<a id="err-XTSE0265"/>' inside the
;;;; paragraph that states the rule, and the appendix summary LINKS to
;;;; it; the XPath/XQuery/F&O/Serialization family anchors it in the
;;;; APPENDIX as `<dl><dt><a id="ERRXPST0017"/>…</dt><dd>sentence</dd>'
;;;; and the prose links to that. ERROR-DEFINITION asks both shapes in
;;;; one expression. XDM, XSD Part 2, SPARQL, RDF/XML and Turtle define
;;;; no codes.
;;;;
;;;; XPOINTER. David: "xpointer xlink embedded in functions documentation
;;;; is an obvious solution". The `pointer' query resolves an XPointer —
;;;; a shorthand id such as err-XTSE0265, or a full xpointer() scheme —
;;;; against the raw document through the engine's own resolver, so a
;;;; docstring can carry a FRAGMENT reference the guard dereferences,
;;;; the rung above a section number.
;;;;
;;;; Loads cold: every engine entry point is looked up by name at call
;;;; time (the SYM pattern of section-anchor-check.lisp), so this file
;;;; loads when the engine does not and CHECK reports a skip.
;;;;
;;;; Usage, from lisp-eval (the engine loaded):
;;;;   (load "tools/spec-queries.lisp")
;;;;   (spec-queries:registry)
;;;;   (spec-queries:query :error-definition :xslt-30 :code "XTSE0265")
;;;;   (spec-queries:query :error-citations :xslt-30 :code "XTSE0265")
;;;;   (spec-queries:query :find :fn-31 :text "duplicate keys")
;;;;   (spec-queries:query :find "fn-40@2026-09-15" :text "current value")
;;;;     — a HELD REVISION, KEY@DATE (or KEY@SHA16), resolved through the
;;;;     register specs/drafts/register.xml (tools/spec-drafts.lisp,
;;;;     internal record of 2026-10-31); the plain key is the current revision
;;;;   (spec-queries:pointer :xslt-30 "err-XTSE0265")
;;;;   (spec-queries:check :verbose t)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

;; The form above loads SPEC-COPIES (tools/spec-copies.lisp, internal record of 2026-12-01):
;; every document this file opens under specs/ is asked for through
;; SPEC-COPIES:REQUIRE-COPY, so a tree without the copy (the public
;; snapshot) names it to the cell asking.
(defpackage #:spec-queries
  (:use #:cl)
  (:export #:registry #:query #:pointer #:check
           #:define-spec-query #:spec-document #:spec-keys
           #:*spec-files* #:census #:census-verdict))

(in-package #:spec-queries)

;;; ------------------------------------------------------------------
;;; Documents
;;; ------------------------------------------------------------------

(defparameter *spec-files*
  '((:xslt-30      . "xslt-rec30.xml")
    (:xslt-20      . "xslt-rec20.xml")
    (:fn-31        . "functions-and-operators-rec31.xml")
    (:fn-30        . "functions-and-operators-rec30.xml")
    (:fn-20        . "functions-and-operators-rec20.xml")
    (:xpath-31     . "xpath-rec31.xml")
    (:xquery-31    . "xquery-rec31.xml")
    (:ser-31       . "serialization-rec31.xml")
    (:xdm-31       . "xpath-datamodel-rec31.xml")
    (:xsd-11-2     . "xmlschema11-2-rec.xml")
    (:xsd-11-1     . "xmlschema11-1-rec.xml")
    (:sparql-query . "sparql-query-rec11.xml")
    (:rdf-xml      . "rdf-xml-rec11.xml")
    (:turtle       . "turtle-rec11.xml")
    (:xlink-11     . "xlink-rec11.xml")
    ;; RELAX NG (2026-09-30).
    (:relaxng            . "relaxng-spec-20011203.xml")
    (:relaxng-compact    . "relaxng-compact-20021121.xml")
    (:relaxng-dtd-compat . "relaxng-compatibility-20011203.xml")
    (:relaxng-xsd        . "relaxng-xsd-20010907.xml")
    ;; The 4.0 generation, added 2026-09-20. The keys follow the -31/-30
    ;; pattern exactly, so a docstring cites XPath 4.0 the way it cites
    ;; XPath 3.1 and the citation guards need no new spelling.
    ;;
    ;; TWO OF THE REGISTERED QUERIES ANSWER DIFFERENTLY HERE, and the
    ;; difference is in the documents, not in the queries:
    ;;   - ERROR-DEFINITION asks both of the two shapes this file's
    ;;     header describes. The 4.0 drafts keep their family's shape
    ;;     (XSLT anchors in the prose, XPath/F&O in the appendix), so it
    ;;     needs no fourth arm.
    ;;   - a cell registered against :fn-31 is NOT a cell against
    ;;     :fn-40. F&O 4.0 moved the signature markup from a div to a
    ;;     per-argument table and dropped the "If the context item is
    ;;     not a node" sentence entirely (0 occurrences, against 15 in
    ;;     3.1) — see tools/fn-signatures-40.xsl. Register 4.0 cells
    ;;     against 4.0 text.
    (:xpath-40     . "xpath-40.xml")
    (:xquery-40    . "xquery-40.xml")
    (:xslt-40      . "xslt-40.xml")
    (:fn-40        . "functions-and-operators-40.xml")
    (:ser-40       . "serialization-40.xml")
    (:xdm-40       . "xpath-datamodel-40.xml")
    ;; 2026-10-17 (the x86-64 Linux machine X41a): XSLT 4.0's streamability rules
    (:xslt-streaming-40 . "xslt-streaming-40.xml")
    ;; 2026-10-28 (internal record of 2026-10-28 S1): XForms 1.1, tracked since 2026-10-15 and
    ;; in spec-cohesion's catalogue as :xforms-11 but with no section table,
    ;; so a citation of it resolves by anchor (§4.4.12 is evt-activate)
    (:xforms-11    . "xforms-rec11.xml")
    ;; 2026-11-10 (internal record of 2026-11-10): Namespaces in XML 1.0, tracked since
    ;; 2026-08-30 and spec-cohesion's :xml-names, so the raw prefix
    ;; generic's docstring cites the prefixes it binds by definition
    ;; (spec:xml-names#ns-decl; #xmlReserved resolves to the constraint's
    ;; heading alone) and the citation resolves here
    (:xml-names    . "xml-names-rec3e.xml")
    ;; 2026-11-11 (internal record of 2026-11-11, decisions of 2026-11-11 and 2026-11-11): every tracked
    ;; document of spec-cohesion's catalogue that the tree cites and that
    ;; had no key here. Without one, POINTER answered NIL for each of
    ;; XML 1.0's anchors exactly as for an id the document lacks, so
    ;; `spec:xml-10#elementvalid' could not resolve. Left out, each with
    ;; nothing citing it: :xpointer-element and :xforms-20. RFC 3986's
    ;; sections are raised by its own stylesheet (*SEMANTIC-STYLESHEETS*).
    (:xml-10       . "xml-10-rec5e.xml")
    (:xml-11       . "xml-11-rec2e.xml")
    (:xinclude-10  . "xinclude-rec10.xml")
    (:xpointer-framework . "xptr-framework-rec03.xml")
    (:xpointer-xmlns     . "xptr-xmlns-rec03.xml")
    (:xpath-20     . "xpath-rec20-2e.xml")
    (:sparql-update . "sparql-update-rec11.xml")
    (:rfc-3986     . "rfc3986.xml")
    ;; 2026-12-15 (internal record of 2026-12-15): RFC 8089, the "file" URI scheme, which the
    ;; engine's file: authority rule cites; raised like RFC 3986
    (:rfc-8089     . "rfc8089.xml")
    ;; 2026-11-11 (internal record of 2026-11-11, decision of 2026-11-11): Namespaces in XML 1.1, keyed
    ;; with spec-cohesion's :xml-names-11, so spec:xml-names-11#scoping
    ;; (the undeclaration, §6.1) and #nsc-NSDeclared (Prefix Declared, §5)
    ;; resolve
    (:xml-names-11 . "xml-names11-rec2e.xml")
    ;; 2026-11-15 (internal record of 2026-11-15, decisions of 2026-11-15 and 2026-11-10): the XQuery Update
    ;; Facility 3.0 Working Group Note, the Update Facility the engine
    ;; builds, read when qt4tests' upd/ cases are judged
    (:xquf-30      . "xquery-update-30-note20170124.xml")
    ;; 2026-11-26 (internal record of 2026-11-26, decision of 2026-11-25): SCXML 1.0, the specification
    ;; the system under scxml/ answers
    (:scxml-10     . "scxml-rec20150901.xml")
    ;; 2026-12-08 (internal record of 2026-12-08, decision of 2026-12-08): the SPARQL/RDF Recommendations
    ;; the engine and the gate rely on beyond SPARQL Query/Update, Turtle and
    ;; RDF/XML (the plan's census). Four keys are spec-cohesion's already
    ;; (:sparql-results-json, :ntriples, :rdf-concepts, :rdf-schema), cited
    ;; until now against data/spec-cache.sexp fetched copies or nothing
    (:sparql-results-json    . "sparql-results-json-rec11.xml")
    (:sparql-results-xml     . "sparql-results-xml-rec2e.xml")
    (:sparql-results-csv-tsv . "sparql-results-csv-tsv-rec11.xml")
    (:sparql-entailment      . "sparql-entailment-rec11.xml")
    (:sparql-federated-query . "sparql-federated-query-rec11.xml")
    (:ntriples      . "n-triples-rec11.xml")
    (:nquads        . "n-quads-rec11.xml")
    (:trig          . "trig-rec11.xml")
    (:rdf-concepts  . "rdf-concepts-rec11.xml")
    (:rdf-semantics . "rdf-semantics-rec11.xml")
    (:rdf-schema    . "rdf-schema-rec11.xml")
    ;; 2026-12-08 (internal record of 2026-12-08, decision of 2026-12-08): the RDF 1.2 and SPARQL 1.2
    ;; W3C drafts, each the CURRENT revision of specs/drafts/register.xml
    ;; (KEY@DATE names it, as for the 4.0 drafts)
    (:rdf12-concepts        . "rdf12-concepts.xml")
    (:rdf12-n-triples       . "rdf12-n-triples.xml")
    (:rdf12-n-quads         . "rdf12-n-quads.xml")
    (:rdf12-turtle          . "rdf12-turtle.xml")
    (:rdf12-trig            . "rdf12-trig.xml")
    (:sparql12-query        . "sparql12-query.xml")
    (:sparql12-update       . "sparql12-update.xml")
    (:sparql12-results-json . "sparql12-results-json.xml")
    (:sparql12-results-xml  . "sparql12-results-xml.xml")
    ;; 2026-12-08 (internal record of 2026-12-08, decision of 2026-12-08): OWL 2 Profiles (Second
    ;; Edition), the REC whose OWL 2 RL rule tables src/rdf/owl-rl.lisp
    ;; mirrors; spec-cohesion's key, cited until now against a
    ;; data/spec-cache.sexp fetched copy
    (:owl2-profiles . "owl2-profiles-rec2e.xml")
    ;; 2026-12-10 (internal record of 2026-12-10, decision of 2026-12-10): the EXPath Binary and File
    ;; modules at both versions src/expath/ builds (1.0, 4.0 the default),
    ;; whose Appendix B defines every bin: and file: code it raises; and the
    ;; Unicode Standard 18.0.0's chapter 3, the version of the engine's
    ;; tables, whose 3.9 src/text/octets.lisp decodes by
    (:expath-binary-10 . "expath-binary-10.xml")
    (:expath-binary-40 . "expath-binary-40.xml")
    (:expath-file-10   . "expath-file-10.xml")
    (:expath-file-40   . "expath-file-40.xml")
    (:unicode-18-ch03  . "unicode-18-ch03.xml"))
  "Spec key -> tracked document under specs/. The keys are the
   citation guards' keys (tools/citation-target-check.lisp,
   tools/section-anchor-check.lisp), so a query names a document the
   way a docstring cites it. spec-prose's older keys are accepted
   through *KEY-ALIASES*.")

(defparameter *key-aliases*
  '((:xslt30 . :xslt-30) (:xslt20 . :xslt-20) (:fo31 . :fn-31)
    (:fo30 . :fn-30) (:fo20 . :fn-20) (:xpath31 . :xpath-31)
    (:xquery31 . :xquery-31) (:ser31 . :ser-31)
    (:xsd-11 . :xsd-11-2))
  "tools/spec-prose.lisp's keys, so its API can delegate here unchanged;
   and :xsd-11, the citation guards' key for XSD 1.1 Part 2 (spec-cohesion
   and the derived section table name Part 2 so), which this table keys
   :xsd-11-2 — so `spec:xsd-11#cces-blockesc' names the document it means
   (internal record of 2026-11-11).")

(defun canonical-key (key)
  (or (cdr (assoc key *key-aliases*)) key))

(defun spec-dir ()
  (merge-pathnames "specs/" (asdf:system-source-directory :cl-xml-vocabularies)))

(defun spec-keys ()
  "The keys with a tracked document present on this machine."
  (loop for (key . file) in *spec-files*
        when (spec-copies:copy-present-p file)
          collect key))

(defun doc-page (key)
  "The docs/techniques/ page a `doc-PAGE' KEY names (tools/doc-copies.lisp,
   loaded on first use), or NIL for any other key. Such a page is a keyed
   source like a specification (internal record of 2026-12-02; internal record of 2026-12-02 R3, internal record of 2026-12-02's
   design): its document is the page's tracked XHTML form,
   data/doc-copies/PAGE.xhtml, a section per id the page carries — ours,
   always present, already sectioned, so neither SPEC-COPIES' question nor
   the semantic transform applies to it."
  (let ((name (string key)))
    (when (and (> (length name) 4) (string-equal "doc-" name :end2 4) (not (find #\@ name)))
      (unless (find-package "DOC-COPIES")
        (load (merge-pathnames "tools/doc-copies.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
      (funcall (find-symbol "KEY-PAGE" "DOC-COPIES") name))))

(defun document-path (key)
  "KEY's document as (values PATHNAME IDENTITY). KEY is a key of
   *SPEC-FILES* (or an alias), naming the CURRENT revision, or KEY@REV —
   :|FN-40@2026-09-15|, \"fn-40@2026-09-15\", or with REV the retrieval
   SHA-256's leading hex digits, \"fn-40@edfe2336af163f04\" — naming a
   revision by the register of held revisions (specs/drafts/register.xml,
   through tools/spec-drafts.lisp, loaded on first use; internal record of 2026-10-31). A
   revision that is the current one is the tracked file, under the plain
   key, so it is parsed once; any other has the identity KEY@DATE however
   it was named."
  (let* ((name (string key))
         (at (position #\@ name))
         (page (doc-page key)))
    ;; a docs/techniques/ page's key (DOC-PAGE): its tracked XHTML form
    (when page
      (return-from document-path
        (values (funcall (find-symbol "COPY-PATH" "DOC-COPIES") page)
                (intern (string-upcase name) :keyword))))
    (if (null at)
        (let* ((k (canonical-key (if (keywordp key) key (intern (string-upcase name) :keyword))))
               (file (or (cdr (assoc k *spec-files*))
                         (error "spec-queries: no tracked document for ~S (keys: ~{~A~^ ~})"
                                k (mapcar #'car *spec-files*)))))
          ;; asked first (internal record of 2026-12-01): absent, the cell around this names it
          (spec-copies:require-copy file)
          (values (merge-pathnames file (spec-dir)) k))
        (progn
          (unless (find-package "SPEC-DRAFTS")
            (load (merge-pathnames "tools/spec-drafts.lisp"
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
          (multiple-value-bind (relative revision current-p)
              (funcall (find-symbol "RESOLVE" "SPEC-DRAFTS") name)
            (let ((base (canonical-key (intern (string-upcase (subseq name 0 at)) :keyword))))
              (when (and (not current-p) (eql 0 (search "specs/" relative)))
                (spec-copies:require-copy (subseq relative (length "specs/"))))
              (if current-p
                  (document-path base)
                  (values (merge-pathnames relative (asdf:system-source-directory :cl-xml-vocabularies))
                          (intern (format nil "~:@(~A@~A~)" base (getf revision :date)) :keyword)))))))))

(defun sym (name package)
  "The engine symbol NAME in PACKAGE, or NIL when the engine is not
   loaded — every engine call goes through this so the file loads cold."
  (let ((p (find-package package)))
    (and p (find-symbol name p))))

(defun engine-available-p ()
  (and (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM")
       (sym "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT")
       (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
       (sym "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL")
       t))

(defvar *documents* (make-hash-table :test 'equal)
  "(key . form) -> parsed document; form is :raw or :semantic. Memoised
   per image: the XSLT 3.0 REC is 4.8 MB and parses in about a second,
   the semantic transform is a few more.")

(defparameter *semantic-stylesheets*
  '((:rfc-3986 . "to-semantic-rfc.xsl")
    (:rfc-8089 . "to-semantic-rfc.xsl")
    ;; internal record of 2026-12-09 (decision of 2026-12-09): the RELAX NG documents are DocBook-XSL
    ;; output, which to-semantic-xhtml.xsl sections nothing of — their
    ;; census read 0 sections (internal record of 2026-12-08's F1) — and the derived section
    ;; table and section-anchors already read them through this sheet
    (:relaxng            . "to-semantic-docbook.xsl")
    (:relaxng-compact    . "to-semantic-docbook.xsl")
    (:relaxng-dtd-compat . "to-semantic-docbook.xsl")
    (:relaxng-xsd        . "to-semantic-docbook.xsl")
    ;; internal record of 2026-12-10 (decision of 2026-12-10): Unicode 18.0.0's chapter 3, Astro output
    ;; whose headings to-semantic-xhtml.xsl sections none of (0 sections,
    ;; red under decision of 2026-12-08); its own sheet copies the document and
    ;; makes each numbered h2 / h3 a section, its span's id moved to it
    (:unicode-18-ch03    . "to-semantic-unicode.xsl"))
  "Key -> the stylesheet under specs/ that raises its document to the
   semantic form, for a document specs/to-semantic-xhtml.xsl does not
   section. RFC 3986 is xml2rfc output: through the XHTML stylesheet it
   has no section[@id] at all, so :section-text answered empty and
   POINTER's section probe fell through to the raw heading anchor, which
   says only `3.2.2' (measured 2026-11-11, internal record of 2026-11-11). The derived section
   table and section-anchors read it through to-semantic-rfc.xsl; so does
   this. That stylesheet is a heading INDEX by design (the RFC's prose is
   one <pre>, structured by layout, not markup — see its header), so on
   RFC 3986 :section-text and POINTER answer a section's number and title
   (`3.2.2. Host'), enough to check a citation's title, and :find, which
   reads paragraph-level prose, finds nothing. The four RELAX NG documents
   are read through to-semantic-docbook.xsl, a heading index of the same
   kind, since internal record of 2026-12-09.")

(defun semantic-text (key)
  "KEY's semantic form as the text the transform writes — the tracked
   document raised through its stylesheet (*SEMANTIC-STYLESHEETS*, else
   specs/to-semantic-xhtml.xsl) — and, second, that stylesheet's file name.
   The one raising step: SPEC-DOCUMENT parses this text, and the
   byte-identical regression (tools/semantic-forms.lisp, internal record of 2026-12-08) digests
   it, so the form the readers query is the form the gate holds still."
  (multiple-value-bind (path identity) (document-path key)
    (let ((parse (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM"))
          (transform (sym "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT"))
          (sheet (or (cdr (assoc identity *semantic-stylesheets*))
                     "to-semantic-xhtml.xsl")))
      (unless (and parse transform) (error "spec-queries: the engine is not loaded"))
      ;; asked first (internal record of 2026-12-01), the path as before
      (spec-copies:require-copy sheet)
      (values (funcall transform
                       (funcall parse (merge-pathnames sheet (spec-dir)))
                       (funcall parse path))
              sheet))))

(defun spec-document (key &key (form :semantic))
  "The tracked document for KEY as a parsed tree — :RAW as tracked, or
   :SEMANTIC raised through specs/to-semantic-xhtml.xsl or the
   document's own stylesheet (SEMANTIC-TEXT; sections carry
   their ids; every @id and every heading of the raw survives, which the
   transform's own verify.xq asserts). KEY may name a held revision,
   KEY@REV (DOCUMENT-PATH)."
  (multiple-value-bind (path identity) (document-path key)
    (let ((cache-key (cons identity form)))
      (or (gethash cache-key *documents*)
          (setf (gethash cache-key *documents*)
                (let ((parse (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM")))
                  (unless parse (error "spec-queries: the engine is not loaded"))
                  (ecase (if (doc-page key) :raw form) ; a page's form is sectioned already
                    (:raw (funcall parse path))
                    (:semantic (funcall parse (semantic-text key))))))))))

(defun environment-for (doc)
  (funcall (sym "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL") :context-item doc))

(defun document-vocabulary (doc)
  "The namespace of DOC's document element — the ONE vocabulary a spec
   document is written in (XHTML for the semantic form, none for an
   xmlspec source)."
  (let* ((children (funcall (sym "CHILD-NODES" "CL-XML-VOCABULARIES/DOM") doc))
         (root (find-if (lambda (c) (eq (funcall (sym "NODE-TYPE" "CL-XML-VOCABULARIES/DOM") c)
                                        :element))
                        children)))
    (or (and root (let ((u (funcall (sym "NAMESPACE-URI" "CL-XML-VOCABULARIES/DOM") root)))
                    (and u (princ-to-string u))))
        "")))

(defun evaluate (xpath doc)
  "XPath 3.1 over DOC through the engine; the answer as a string. The
   DEFAULT element namespace is the document's own vocabulary
   (DOCUMENT-VOCABULARY), declared here as specs/to-semantic-xhtml.xsl
   declares xpath-default-namespace for the same documents — so `p', `dt'
   name elements of that one namespace. Until 2026-09-28 they matched
   through bare XPath's any-namespace leniency."
  (let ((v (progv (list (sym "*DEFAULT-ELEMENT-NAMESPACE*" "CL-XML-VOCABULARIES/DOM"))
               (list (document-vocabulary doc))
             (funcall (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
                      xpath :environment (environment-for doc)))))
    (cond ((stringp v) v)
          ((null v) "")
          (t (princ-to-string v)))))

(defun collapse-whitespace (s)
  "Runs of whitespace to one space, trimmed."
  (let ((out (make-string-output-stream)) (pending nil) (started nil))
    (loop for c across s
          do (if (member c '(#\Space #\Tab #\Newline #\Return #\Page))
                 (setf pending started)
                 (progn (when pending (write-char #\Space out))
                        (setf pending nil started t)
                        (write-char c out))))
    (get-output-stream-string out)))

(defun squeeze (s)
  "S with every whitespace character removed — the form the parity
   compares in, because a tag boundary is a space to the stripper and
   nothing to the string-value accessor."
  (remove-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page))) s))

(defun split-lines (s)
  (loop with start = 0
        for nl = (position #\Newline s :start start)
        collect (subseq s start (or nl (length s)))
        while nl
        do (setf start (1+ nl))))

(defun split-sequence-on-space (s)
  "The space-separated words of S, as a list of strings."
  (loop with start = 0
        for pos = (position #\Space s :start start)
        for word = (subseq s start pos)
        when (plusp (length word)) collect word
        while pos do (setf start (1+ pos))))

;;; ------------------------------------------------------------------
;;; The registry
;;; ------------------------------------------------------------------

(defstruct (spec-query (:constructor %make-spec-query))
  name params doc xpath cells (form :semantic)
  ;; PROSE: the answer's text is document prose, so the transform→raw
  ;; parity applies. NIL for a query that answers with identifiers
  ;; (outbound), which are markup and not in the raw text.
  (prose t))

(defvar *registry* '()
  "Every DEFINE-SPEC-QUERY, in definition order.")

(defmacro define-spec-query (name (&rest params) doc xpath &key cells (form :semantic) (prose t))
  "Register a query. PARAMS are keyword names that appear in XPATH as
   $name and are bound as string literals at query time. CELLS are
   (key (:param value …) expected) triples: EXPECTED is a substring the
   answer must contain, or :EMPTY for a known-bad control. FORM is the
   document form the query reads, :SEMANTIC unless it needs the raw.
   PROSE NIL exempts an identifier-valued answer from the raw parity."
  `(let ((q (%make-spec-query :name ,name :params ',params :doc ,doc
                              :xpath ,xpath :cells ',cells :form ,form :prose ,prose)))
     (setf *registry* (append (remove ,name *registry* :key #'spec-query-name)
                              (list q)))
     ,name))

(defun find-query (name)
  (or (find name *registry* :key #'spec-query-name)
      (error "spec-queries: no query named ~S (see (spec-queries:registry))" name)))

(defun xpath-literal (value)
  "VALUE as an XPath string literal, quotes doubled."
  (with-output-to-string (s)
    (write-char #\' s)
    (loop for c across (princ-to-string value)
          do (when (char= c #\') (write-char c s))
             (write-char c s))
    (write-char #\' s)))

(defun bind-params (xpath params args)
  "XPATH with every $param replaced by its argument as a literal.
   Parameters are substituted longest-first so $text-id cannot be
   clobbered by $text."
  (let ((result xpath))
    (dolist (p (sort (copy-list params) #'> :key (lambda (p) (length (symbol-name p)))))
      (let* ((var (format nil "$~(~A~)" p))
             (value (getf args p))
             (literal (xpath-literal (or value ""))))
        (unless value
          (error "spec-queries: parameter ~S not supplied" p))
        (loop for at = (search var result)
              while at
              do (setf result (concatenate 'string
                                           (subseq result 0 at)
                                           literal
                                           (subseq result (+ at (length var))))))))
    result))

(defun query (name key &rest args &key &allow-other-keys)
  "Run the registered query NAME over the document for KEY with ARGS
   bound to its parameters. Returns the answer as a string — one
   record per line where the query lists things, empty when the
   document has no answer.

   Unit: one LINE per record, and what a record is belongs to the query —
   an anchor, a citing site, a section — as each registered query's own
   doc says ((spec-queries:registry))."
  (let* ((q (find-query name))
         (doc (spec-document key :form (spec-query-form q))))
    (evaluate (bind-params (spec-query-xpath q) (spec-query-params q) args) doc)))

(defun registry (&optional (stream *standard-output*))
  "The whole surface, one line per query: NAME (params) — intent; then the
   documents it reads — every one *SPEC-FILES* registers, whether or not
   this tree holds its copy (internal record of 2026-12-01: the layered view pages this, and a
   page must not change with the host's specs/; SPEC-KEYS answers which
   copies are here)."
  (dolist (q *registry*)
    (format stream "~&~(~A~) (~{~(~A~)~^ ~}) — ~A~%"
            (spec-query-name q) (spec-query-params q) (spec-query-doc q)))
  (format stream "~&documents: ~{~(~A~)~^ ~}~%" (mapcar #'car *spec-files*))
  (length *registry*))

(defun pointer (key pointer-string)
  "Resolve an XPointer against the RAW tracked document for KEY through
   the engine's resolver — a shorthand id (err-XTSE0265, ERRXPST0017,
   what-is-xslt) or a scheme pointer such as
   xmlns(h=http://www.w3.org/1999/xhtml)xpointer(//h:dl/h:dt[h:a/@id='ERRFOJS0003']/following-sibling::h:dd[1])
   — the xmlns() part binds the XHTML prefix, so each name is exact
   (an unprefixed name in an xpointer() body is in NO namespace).
   Returns the located node's normalised text (a list of texts for a
   multi-node xpointer() result), or NIL when nothing is identified —
   the docstring-embeddable rung above a section number.

   A KEY with no tracked document is an ERROR, never NIL (internal record of 2026-11-11):
   until 2026-11-11 the probe and the resolver below swallowed
   DOCUMENT-PATH's error, so every anchor of XML 1.0 — a tracked document
   with no key here — answered NIL, as an id the document lacks does.

   A shorthand id in these documents usually lands on an `a' that
   carries nothing but the id (or, in the XSLT family, the bracketed
   `[ERR CODE]' label), so for an `a' the text returned is that of the
   nearest paragraph-level ancestor — the sentence the anchor marks."
  (let ((resolve (sym "RESOLVE-POINTER-STRING" "CL-XML-VOCABULARIES/XPOINTER"))
        (string-value (sym "STRING-VALUE" "CL-XML-VOCABULARIES/DOM"))
        (local-name (sym "LOCAL-NAME" "CL-XML-VOCABULARIES/DOM"))
        (parent (sym "PARENT-NODE" "CL-XML-VOCABULARIES/DOM"))
        (node-type (sym "NODE-TYPE" "CL-XML-VOCABULARIES/DOM")))
    (unless (and resolve string-value) (error "spec-queries: the xpointer module is not loaded"))
    (document-path key)                 ; signals for a key with no document
    (labels ((sentence-bearer (node)
               ;; Climb from an `a' to the paragraph-level element around it.
               (if (and local-name parent node-type
                        (string= (funcall local-name node) "a"))
                   (loop for n = (funcall parent node) then (funcall parent n)
                         while (and n (eq (funcall node-type n) :element))
                         when (member (funcall local-name n) '("p" "dt" "dd" "li" "td" "h1" "h2" "h3" "h4" "h5")
                                      :test #'string=)
                           return n
                         finally (return node))
                   node))
             (text (node) (collapse-whitespace (funcall string-value (sentence-bearer node)))))
      ;; A shorthand id that names a SECTION answers with the section's
      ;; text from the semantic form — the raw anchor is an empty `a'
      ;; inside the heading, and the sentence a citation means is in the
      ;; section, not its title (measured 2026-09-04: the is-id sentence
      ;; cited against #stripping-annotations resolved to `4.4.1 Stripping
      ;; Type Annotations from a Source Tree' and nothing else).
      (let ((section (and (every (lambda (c) (or (alphanumericp c) (find c "_.:-"))) pointer-string)
                          (ignore-errors (query :section-text key :id pointer-string)))))
        (when (and (stringp section) (plusp (length section)))
          (return-from pointer section)))
      (let ((found (handler-case (funcall resolve pointer-string (spec-document key :form :raw))
                     (error () nil))))
        (cond ((null found) nil)
              ((listp found) (mapcar #'text found))
              (t (text found)))))))

;;; ------------------------------------------------------------------
;;; The queries — the compressible surface
;;; ------------------------------------------------------------------

(define-spec-query :error-definition (:code)
  "The normative sentence defining error CODE, whichever of the three anchor shapes the document uses (prose-anchored err-CODE, appendix-anchored ERRCODE, or an appendix dt spelling the code itself, as the EXPath modules' bin:… and file:…)."
  "normalize-space((//*[@id = concat('err-', $code)]/ancestor::p[1],
                    //*[@id = concat('ERR', $code)]/ancestor::dt[1]/following-sibling::dd[1],
                    //dt[normalize-space() = $code]/following-sibling::dd[1])[1])"
  ;; THE THIRD SHAPE (internal record of 2026-12-10, decision of 2026-12-10): the EXPath modules' Appendix
  ;; B is a dl whose dt spells the PREFIXED code, `bin:conversion-error',
  ;; its dd the definition. 1.0 anchors the dt with an id unrelated to the
  ;; code (error.encoding, errNF), 4.0 with an a[@name] (ERRBINconversion-error,
  ;; a name, not an id), so neither earlier shape reaches it; the code is
  ;; asked for as the module writes it, prefix and all
  :cells ((:xslt-30 (:code "XTSE0265") "input-type-annotations")
          (:xslt-30 (:code "XTDE1450") "extension instruction")
          (:xslt-20 (:code "XTSE0010") "static error")
          (:fn-31 (:code "FOJS0003") "duplicate")
          (:xpath-31 (:code "XPST0017") "function")
          (:xquery-31 (:code "XPST0017") "function")
          (:ser-31 (:code "SENR0001") "attribute")
          ;; internal record of 2026-12-10: a code of each tracked EXPath module, and one 4.0
          ;; dropped (an octet is xs:unsignedByte there, so XPTY0004)
          (:expath-binary-10 (:code "bin:octet-out-of-range") "Attempting to pack binary value with octet outside range")
          (:expath-binary-40 (:code "bin:conversion-error") "Error in converting to/from a string")
          (:expath-file-10 (:code "file:not-found") "The specified path does not exist")
          (:expath-file-40 (:code "file:cyclic") "located inside the source directory")
          (:expath-binary-40 (:code "bin:octet-out-of-range") :empty)
          (:xslt-30 (:code "XTSE9999") :empty)))

(define-spec-query :error-citations (:code)
  "Every place that cites error CODE — the INBOUND set — as `section-id | heading' lines, deduplicated, in document order."
  "string-join(distinct-values(for $a in //a[@href = concat('#err-', $code) or @href = concat('#ERR', $code)]
                 return (let $s := $a/ancestor::*:section[@id][1]
                         return concat(string($s/@id), ' | ', normalize-space(($s/(*, *:div[tokenize(@class) = 'header-wrapper']/*)[matches(local-name(), '^h[1-6]$')])[1])))), codepoints-to-string(10))"
  :cells ((:xslt-30 (:code "XTSE0265") "error-summary")
          (:xpath-31 (:code "XPST0017") "id-static-analysis")
          (:fn-31 (:code "FOJS0003") "|")
          (:xslt-30 (:code "XTSE9999") :empty)))

(define-spec-query :section-heading (:id)
  "The heading of the section whose id is ID — number and title, as the document prints them."
  "normalize-space((//*:section[@id = $id]/(*, *:div[tokenize(@class) = 'header-wrapper']/*)[matches(local-name(), '^h[1-6]$')])[1])"
  ;; THE HEADING IS A CHILD, OR A CHILD OF ReSpec's div.header-wrapper
  ;; (internal record of 2026-12-08, decision of 2026-12-08): current ReSpec writes
  ;; <section id=…><div class="header-wrapper"><h3 id=…>…</h3><a
  ;; class="self-link"/></div>…, so the 1.2 drafts' headings are
  ;; grandchildren. No document tracked before them has the wrapper
  ;; (measured), so on every other document the answer is the child's, as
  ;; before. :sections-matching, :inbound and :error-citations read the
  ;; heading the same way; :section-titles, :subsections and
  ;; tools/spec-sections.xsl already took the first DESCENDANT heading.
  :cells ((:xslt-30 (:id "what-is-xslt") "What is XSLT")
          (:xpath-31 (:id "id-errors") "Error")
          ;; internal record of 2026-12-07: an id two sections carry (XDM 4.0), the first's heading
          (:xdm-40 (:id "PSVI2NodeTypes") "7.4.3.1.1 Element and Attribute Node Types")
          ;; internal record of 2026-12-09 (decision of 2026-12-09): RELAX NG through to-semantic-docbook.xsl,
          ;; a section per numbered heading, its id the heading's a[@name]
          (:relaxng (:id "IDA0FZR") "4.13. mixed element")
          ;; internal record of 2026-12-08 (decision of 2026-12-08): a section of each SPARQL/RDF
          ;; Recommendation it tracks, each the one the code leans on
          ;; (results.lisp's SRJ `bindings', the RDFS regime and rules, the
          ;; SERVICE extension, the parsers' literal and statement grammars)
          (:sparql-results-json (:id "select-bindings") "\"bindings\"")
          (:sparql-entailment (:id "RDFSEntRegime") "RDFS Entailment Regime")
          (:sparql-federated-query (:id "service") "SPARQL 1.1 Federated Query Extension")
          (:ntriples (:id "sec-literals") "RDF Literals")
          (:nquads (:id "rdf-dataset-construction") "RDF Dataset Construction")
          (:trig (:id "sec-graph-statements") "Graph Statements")
          (:rdf-concepts (:id "section-Graph-Literal") "Literals")
          (:rdf-semantics (:id "rdfs-entailment") "RDFS entailment")
          (:rdf-schema (:id "ch_subclassof") "rdfs:subClassOf")
          ;; internal record of 2026-12-08 (decision of 2026-12-08): the section of each 1.2 draft its
          ;; :section-text cell reads. Current ReSpec puts the heading in a
          ;; div.header-wrapper beside its self-link, not as the section's
          ;; child (internal record of 2026-12-08's F6); these answered empty until the readers
          ;; descended into it
          (:rdf12-concepts (:id "section-triple-terms") "3.6 Triple Terms")
          (:rdf12-n-triples (:id "triple-terms") "2.3 Triple Terms")
          (:rdf12-n-quads (:id "triple-terms") "2.3 Triple Terms")
          (:rdf12-turtle (:id "reifying-triples") "2.11 Reifying Triples")
          (:rdf12-trig (:id "reifiedTriple") "5.3.5 Reified Triples")
          (:sparql12-query (:id "func-langdir") "17.4.2.9 LANGDIR")
          (:sparql12-update (:id "insertData") "3.1.1 INSERT DATA")
          (:sparql12-results-json (:id "select-bindings") "3.2.1 \"bindings\"")
          (:sparql12-results-xml (:id "vb-triple-terms-examples") "3.2 Variable Binding Results Examples with Triple Terms")
          ;; internal record of 2026-12-08 (decision of 2026-12-08): the two result-format RECs
          ;; specs/to-semantic-xhtml.xsl did not section (internal record of 2026-12-08's F5),
          ;; whose :anchor cells read the raw: SRX's flat headings with the
          ;; id on a text-bearing <a>, and CSV/TSV's div.section
          (:sparql-results-xml (:id "vb-results") "2.3.1. Variable Binding Results")
          (:sparql-results-csv-tsv (:id "tsv") "4. TSV - Tab Separated values")
          ;; internal record of 2026-12-08 (decision of 2026-12-08): `head' is the document's own §2.2
          ;; Header, in the REC and the 1.2 draft alike; the masthead took a
          ;; synthetic `head' too, and answered first (internal record of 2026-12-08's F4)
          (:sparql-results-xml (:id "head") "2.2. Header")
          (:sparql12-results-xml (:id "head") "2.2 Header")
          ;; internal record of 2026-12-08 (decision of 2026-12-08): a MediaWiki flat heading, OWL 2 Profiles
          (:owl2-profiles (:id "OWL_2_RL") "4 OWL 2 RL")
          ;; internal record of 2026-12-10 (decision of 2026-12-10): Unicode 18.0.0's 3.9.6, sectioned by
          ;; specs/to-semantic-unicode.xsl, and each EXPath module's Appendix B
          (:unicode-18-ch03 (:id "G66453") "3.9.6 U+FFFD Substitution of Maximal Subparts")
          (:unicode-18-ch03 (:id "G7404") "3.9 Unicode Encoding Forms")
          (:expath-binary-40 (:id "error-summary") "B Error summary")
          (:expath-file-10 (:id "errors") "B Summary of Error Conditions")
          (:xslt-30 (:id "no-such-section") :empty)))

(define-spec-query :section-text (:id)
  "The whole text of section ID, whitespace-normalised — read the section, not a window around a word."
  "normalize-space((//*:section[@id = $id])[1])"
  ;; THE FIRST section with the id, as a fragment identifier names the
  ;; first element carrying it (internal record of 2026-12-07, decision of 2026-12-07): XDM 4.0's draft
  ;; repeats its PSVI-construction sections, five ids twice (under
  ;; const-psvi and again under id-psvi-construction-summary), and
  ;; normalize-space of both raised XPTY0004 there (internal record of 2026-12-07's F4, which
  ;; named :section-heading; that query already took the first heading).
  ;; accepting-components (3.5.3.2, three sections deep) and
  ;; namespace-aliasing (11.1.4, two deep) were reported EMPTY on
  ;; 2026-09-26 while :sections-matching and :find named them; not
  ;; reproduced at 77ed9fd1, warm or cold. Each cell names a phrase
  ;; from the section BODY, so a heading-only answer fails too.
  :cells ((:xslt-30 (:id "what-is-xslt") "transformation")
          (:xslt-30 (:id "accepting-components") "by virtue of an xsl:use-package element")
          (:xslt-30 (:id "namespace-aliasing") "whose output is itself a stylesheet module")
          (:xsd-11-1 (:id "dcl.ctd.ctcc.common") "effective mixed")
          ;; keyed by internal record of 2026-11-11: XInclude 1.0's 4.5.4; and RFC 3986, whose
          ;; semantic form is a heading INDEX (*SEMANTIC-STYLESHEETS*), so
          ;; its section text is the heading and no more
          (:xinclude-10 (:id "namespaces") "property ensures that namespace scope is preserved")
          (:rfc-3986 (:id "section-3.2.2") "3.2.2. Host")
          ;; internal record of 2026-12-07: an id two sections carry, answered by the first
          (:xdm-40 (:id "PSVI2NodeTypes") "7.4.3.1.1 Element and Attribute Node Types The precise definition")
          ;; internal record of 2026-12-08 (decision of 2026-12-08): a section of each 1.2 draft it holds
          ;; (specs/drafts/register.xml), what the sparql12 and rdf12 suites
          ;; exercise: triple terms, reification, LANGDIR, INSERT DATA. Read
          ;; by its BODY, not :section-heading: these ReSpec drafts wrap each
          ;; heading in div.header-wrapper, which no heading reader here
          ;; descends into (the internal record of 2026-12-08 record's finding F6)
          (:rdf12-concepts (:id "section-triple-terms") "is called a triple term")
          (:rdf12-n-triples (:id "triple-terms") "A triple term is represented as a tripleTerm")
          (:rdf12-n-quads (:id "triple-terms") "A triple term is represented as a tripleTerm")
          (:rdf12-turtle (:id "reifying-triples") "Such a triple is called a reifying triple")
          (:rdf12-trig (:id "reifiedTriple") "Finishing the reifiedTriple production")
          (:sparql12-query (:id "func-langdir") "Returns the base direction of ltrl")
          (:sparql12-update (:id "insertData") "The INSERT DATA operation adds some triples")
          (:sparql12-results-json (:id "select-bindings") "one element per query solution")
          (:sparql12-results-xml (:id "vb-triple-terms-examples") "These results contain triple terms")
          ;; internal record of 2026-12-10 (decision of 2026-12-10): the rule src/text/octets.lisp decodes
          ;; ill-formed UTF-8 by, and the Standard's own word on its status —
          ;; since internal record of 2026-12-10 (decision of 2026-12-10) a few words of each, enough to
          ;; find the passage and no more: the Unicode Terms of Use forbid
          ;; publishing the Standard's text, and this file is published
          ;; (docs/contributing/citing-sources.md)
          (:unicode-18-ch03 (:id "G66453") "replaced by a single U+FFFD")
          (:unicode-18-ch03 (:id "G66453") "does not require this practice")
          (:xslt-30 (:id "no-such-section") :empty)))

;; THE THREE QUERIES tools/spec-continuity.lisp reads a section through
;; (internal record of 2026-11-04): its title without its number, its own text block by block,
;; and the subsections that own text leaves out. Each takes the bulk form
;; (a PREFIX, "" for every section) so one evaluation reads a revision.
(define-spec-query :section-titles (:prefix)
  "Every section whose id starts with PREFIX, as `id | title' lines: the title is the heading with its leading number and the separator after it removed, as tools/spec-sections.xsl's ss:title reads it (a lettered appendix's letter too). An exact id is the line whose id is PREFIX."
  "string-join(for $s in //*:section[@id][starts-with(@id, $prefix)]
                 return (let $h := normalize-space(($s/descendant::*[matches(local-name(), '^h[1-6]$')])[1]),
                             $tok := replace(substring-before(concat($h, ' '), ' '), '\\.$', '')
                         return concat(string($s/@id), ' | ',
                                       if (matches($tok, '^([0-9]+(bis|ter)?(\\.[0-9]+)*|[A-Z](\\.[0-9]+)*)$'))
                                       then normalize-space(replace(substring-after($h, $tok), '^[.\\s]+', ''))
                                       else $h)), codepoints-to-string(10))"
  :cells ((:fn-40 (:prefix "id-map-to-element-value") "id-map-to-element-value | Reconstructing an element")
          (:|FN-40@2026-09-15| (:prefix "id-map-to-element-value") "id-map-to-element-value | Interpreting a map value")
          (:fn-40 (:prefix "no-such-section") :empty)
          ;; internal record of 2026-12-08 (decision of 2026-12-08): OWL 2 Profiles §4.3, the section
          ;; src/rdf/owl-rl.lisp cites, a flat MediaWiki heading after an
          ;; empty <a id> (internal record of 2026-12-08's F2: nothing answered until the carrier
          ;; table had the row)
          (:owl2-profiles (:prefix "Reasoning_in_OWL_2_RL_and_RDF_Graphs_using_Rules")
           "Reasoning_in_OWL_2_RL_and_RDF_Graphs_using_Rules | Reasoning in OWL 2 RL and RDF Graphs using Rules")))

(define-spec-query :section-blocks (:prefix)
  "The OWN text of every section whose id starts with PREFIX, its heading and its subsections left out, as `id | text' lines, one per block (paragraph, list, table, note) in document order: what continuity compares between revisions."
  "string-join(for $s in //*:section[@id][starts-with(@id, $prefix)],
                   $c in $s/node()[not(self::*:section)][not(matches(local-name(), '^h[1-6]$'))][not(self::*:div[tokenize(@class) = 'header-wrapper'])][normalize-space(.) != '']
               return concat(string($s/@id), ' | ', normalize-space($c)), codepoints-to-string(10))"
  :cells ((:fn-40 (:prefix "id-map-to-element-value") "A nilled marker is the value #fn:null")
          (:|FN-40@2026-09-15| (:prefix "id-map-to-element-value") "A map value V is interpreted according to its kind")
          (:fn-40 (:prefix "no-such-section") :empty)
          ;; internal record of 2026-12-08 (decision of 2026-12-08): a ReSpec section whose own content is
          ;; its div.header-wrapper alone (its references are subsections):
          ;; the wrapper is the heading, so its own text is empty
          (:rdf12-turtle (:prefix "references") :empty)))

(define-spec-query :subsections (:id)
  "The sections directly inside section ID, as `id | heading' lines in document order: what a section's own text leaves out."
  "string-join(for $s in (//*:section[@id = $id])[1]/*:section[@id]
                 return concat(string($s/@id), ' | ', normalize-space(($s/descendant::*[matches(local-name(), '^h[1-6]$')])[1])), codepoints-to-string(10))"
  :cells ((:fn-40 (:id "id-converting-maps-to-elements") "id-map-to-element-value | ")
          (:fn-40 (:id "func-array-empty") :empty)
          ;; internal record of 2026-12-09 (decision of 2026-12-08): a flat heading's NUMBER sets its level,
          ;; so Results XML's 3.1 (headed h2, as 3 is) nests under 3, and
          ;; 2.3.1 (h3, as 2.3 is) under 2.3
          (:sparql-results-xml (:id "examples") "vb-examples | 3.1.")
          (:sparql-results-xml (:id "results") "vb-results | 2.3.1.")
          ;; internal record of 2026-12-09 (decision of 2026-12-09): OWL 2 Profiles' change-log wrapper
          ;; holds the MediaWiki section its heading starts, which holds 7.1-7.4
          (:owl2-profiles (:id "changelog") "Appendix:_Change_Log_.28Informative.29 | 7 Appendix")
          (:owl2-profiles (:id "Appendix:_Change_Log_.28Informative.29") "Changes_Since_Last_Call | 7.4")))

(define-spec-query :section-pre (:id)
  "The verbatim text of the first <pre> in the section anchored ID — a schema, grammar or listing the spec reproduces whole (F&O 3.1 C.2's schema-for-json.xsd, which tools/emit-builtin-schemas.lisp ships). The string value, so escaped markup comes back as markup."
  "string((//*[@id = $id]/ancestor-or-self::*[self::*:div or self::*:section][1]//*:pre)[1])"
  :cells ((:fn-31 (:id "schema-for-json") "targetNamespace=\"http://www.w3.org/2005/xpath-functions\"")
          (:fn-31 (:id "no-such-anchor") :empty)))

(define-spec-query :sections-matching (:title)
  "Every section whose heading contains TITLE (case-insensitive), as `id | heading' lines — the way to find a section without knowing its number."
  "string-join(for $s in //*:section[@id][contains(lower-case(normalize-space((*, *:div[tokenize(@class) = 'header-wrapper']/*)[matches(local-name(), '^h[1-6]$')][1])), lower-case($title))]
                 return concat(string($s/@id), ' | ', normalize-space(($s/(*, *:div[tokenize(@class) = 'header-wrapper']/*)[matches(local-name(), '^h[1-6]$')])[1])), codepoints-to-string(10))"
  :cells ((:xslt-30 (:title "type annotations") "stripping-annotations | 4.4.1")
          (:fn-31 (:title "no such heading anywhere") :empty)
          ;; internal record of 2026-12-08 (decision of 2026-12-08): a heading in ReSpec's div.header-wrapper
          (:rdf12-turtle (:title "reifying triples") "reifying-triples | 2.11 Reifying Triples")))

(define-spec-query :inbound (:id)
  "Every section that links to anchor ID — the reading list for a rule, as `section-id | heading' lines."
  "string-join(distinct-values(for $a in //a[@href = concat('#', $id)]
                 return (let $s := $a/ancestor::*:section[@id][1]
                         return concat(string($s/@id), ' | ', normalize-space(($s/(*, *:div[tokenize(@class) = 'header-wrapper']/*)[matches(local-name(), '^h[1-6]$')])[1])))), codepoints-to-string(10))"
  :cells ((:xslt-30 (:id "stripping-annotations") "|")
          (:xslt-30 (:id "err-XTSE0265") "error-summary")
          (:xslt-30 (:id "no-such-anchor") :empty)))

(define-spec-query :outbound (:id)
  "Every anchor section ID links to — its cross-references, one id per line."
  "string-join(distinct-values((//*:section[@id = $id])[1]//a/@href[starts-with(., '#')]/substring(., 2)), codepoints-to-string(10))"
  :prose nil
  :cells ((:xslt-30 (:id "error-summary") "err-XTSE0265")
          (:xslt-30 (:id "no-such-section") :empty)))

;; THE UNPLACED CENSUS (internal record of 2026-12-08, decision of 2026-12-08): what a document's semantic
;; form fails to place, read in one evaluation. The document's own table of
;; contents names its sections, so a TOC target that is no section[@id] is an
;; anchor bound to no heading; when its bearer has no text by POINTER's rule
;; (an `a' answers with its nearest p/dt/dd/li/td/h1-h5, else itself), POINTER
;; answers "" for it — internal record of 2026-12-08's silent "" on OWL 2 Profiles' §4.3, which
;; CHECK's census reds, with a document of no sections at all. A target that
;; NOTHING carries is the source's own defect, not the normaliser's (XSLT
;; 4.0's draft lists `E.1', #ebnf-for-patterns, with no title and no such
;; id: measured, internal record of 2026-12-08), so it is reported as dangling and not red.
(define-spec-query :unplaced ()
  "What the semantic form leaves unplaced, one record per line: `sections N' (the section[@id] count), then `unplaced-heading TEXT' (a heading with no id that titles no section), `unbound-anchor ID' (a target of the document's own table of contents that is no section, its bearer bearing text), `empty-anchor ID' (such a target whose bearer bears none), `dangling-anchor ID' (such a target nothing in the document carries — the source's own defect) and `empty-title ID' (a section whose first heading is empty)."
  "let $doc := /,
       $ids := //*:section/@id/string(),
       $toc := distinct-values(//*[self::*:nav or @id = 'toc' or tokenize(@class) = 'toc']//*:a/@href[starts-with(., '#')]/substring(., 2)),
       $unbound := $toc[not(. = $ids)],
       $dangling := $unbound[let $t := . return empty($doc//*[@id = $t])],
       $empty := $unbound[not(. = $dangling)]
                         [let $t := .,
                              $b := ($doc//*[@id = $t])[1],
                              $bearer := if ($b/self::*:a)
                                         then ($b/ancestor::*[local-name() = ('p', 'dt', 'dd', 'li', 'td', 'h1', 'h2', 'h3', 'h4', 'h5')][1], $b)[1]
                                         else $b
                          return normalize-space($bearer) = '']
   return string-join((
     concat('sections ', count($ids)),
     for $h in //*[matches(local-name(), '^h[1-6]$')][not(@id)][not(*:a[@id])]
                  [not(some $s in ancestor::*:section[@id] satisfies . is ($s/descendant::*[matches(local-name(), '^h[1-6]$')])[1])]
       return concat('unplaced-heading ', normalize-space($h)),
     for $t in $unbound[not(. = ($empty, $dangling))] return concat('unbound-anchor ', $t),
     for $t in $empty return concat('empty-anchor ', $t),
     for $t in $dangling return concat('dangling-anchor ', $t),
     for $s in //*:section[@id][normalize-space((descendant::*[matches(local-name(), '^h[1-6]$')])[1]) = '']
       return concat('empty-title ', $s/@id)), codepoints-to-string(10))"
  :prose nil
  :cells ((:xslt-30 () "sections 499")
          (:fn-31 () "sections 443")))

;; THE LEVEL CENSUS (internal record of 2026-12-09, decision of 2026-12-08): where a document establishes
;; a numbering convention, a heading's NUMBER sets its level, and the markup's
;; subordination only confirms it; where they disagree, that is the writer's
;; inconsistency, reported by document and heading. A heading's number is
;; tools/spec-sections.xsl's (its first token, one trailing dot dropped,
;; `bis'/`ter' and lettered appendices included). Two markup signals are set
;; against it: RANK — a numbered heading must outrank its number's parent
;; heading (3.1's h-rank deeper than 3's) — and CONTAINMENT — the nearest
;; numbered section round it must be its number's parent (none for a top
;; number). A number whose parent heads nothing (an orphan) is not judged.
;; A section's heading is its first heading not inside a nested section, as
;; tools/spec-sections.xsl reads it: OWL 2 Profiles' section#changelog holds
;; §7's section and no heading of its own (internal record of 2026-12-09, decision of 2026-12-09).
;; LEVEL-CENSUS-OF reads the records and decides which signals count.
(define-spec-query :levels ()
  "The numbered headings and how their numbers agree with the markup, one record per line: `sections N' (the section[@id] count), `numbered N' (headings whose first token is a section number), `pairs N' (numbered headings whose number's parent number heads another heading: the numbering states subordination), `repeated N' (numbered headings beyond the first with their number), then `rank NUMBER hK under PARENT hJ | TEXT' (a heading that does not outrank its number's parent heading), `containment NUMBER under FOUND | TEXT' (the nearest numbered section round it is not its number's parent; `-' for none) and `orphan NUMBER' (its number's parent heads nothing)."
  "let $hx := '^h[1-6]$',
       $num := function($h) { let $t := replace(substring-before(concat(normalize-space($h), ' '), ' '), '\\.$', '')
                              return if (matches($t, '^([0-9]+(bis|ter)?(\\.[0-9]+)*|[A-Z](\\.[0-9]+)*)$')) then $t else '' },
       $parent := function($n) { if (contains($n, '.')) then replace($n, '\\.[^.]*$', '') else '' },
       $first := function($s) { ($s/descendant::*[matches(local-name(), $hx)][ancestor::*:section[1] is $s])[1] },
       $rank := function($h) { xs:integer(substring(local-name($h), 2)) },
       $numbered := //*[matches(local-name(), $hx)][$num(.) != ''],
       $nums := $numbered ! $num(.),
       $records := for $i in 1 to count($numbered) return
                   let $h := $numbered[$i], $n := $nums[$i], $p := $parent($n),
                       $own := $h/ancestor::*:section[1][$first(.) is $h],
                       $up := ($h/ancestor::*:section[not(. is $own)][$num($first(.)) != ''])[last()],
                       $upn := if ($up) then $num($first($up)) else '',
                       $ph := if ($p = '') then () else $numbered[index-of($nums, $p)[1]]
                   return (
                     if (exists($ph)) then 'pair' else (),
                     if (exists($ph) and $rank($h) le $rank($ph))
                     then concat('rank ', $n, ' ', local-name($h), ' under ', $p, ' ', local-name($ph), ' | ', normalize-space($h)) else (),
                     if ($upn != $p and ($p = '' or exists($ph)))
                     then concat('containment ', $n, ' under ', if ($upn = '') then '-' else $upn, ' | ', normalize-space($h)) else (),
                     if ($p != '' and empty($ph)) then concat('orphan ', $n) else ())
   return string-join((
     concat('sections ', count(//*:section[@id])),
     concat('numbered ', count($numbered)),
     concat('pairs ', count($records[. = 'pair'])),
     concat('repeated ', count($nums) - count(distinct-values($nums))),
     $records[. != 'pair']), codepoints-to-string(10))"
  :prose nil
  :cells ((:xslt-30 () "pairs 455")
          (:sparql-results-xml () "rank 3.1 h2 under 3 h2")
          (:sparql-results-xml () "rank 2.3.1 h3 under 2.3 h3")
          (:xdm-40 () "containment 7.4.3.1 under I.1")))

;; THE TWO BULK READINGS tools/spec-test-edges.lisp places a test case's
;; anchor through (internal record of 2026-12-05): one evaluation per document answers every
;; anchor's section, and every in-document link's citing section, so an
;; error code's two anchor shapes (err-CODE, ERRCODE) and the sections that
;; cite them are looked up rather than searched for, code by code.
(define-spec-query :anchor-sections ()
  "Every id the document carries, with the id of the innermost section holding it (the section's own id for a section), as `id section-id' lines in document order: where an anchor — an error code's err-CODE or ERRCODE, an element's element-NAME, a function's func-NAME — lives."
  "string-join(for $e in //*[@id] return concat(string($e/@id), ' ', string($e/ancestor-or-self::*:section[@id][1]/@id)), codepoints-to-string(10))"
  :prose nil
  :cells ((:xslt-30 () "err-XTSE0265 stripping-annotations")
          (:fn-31 () "ERRFOJS0003 error-summary")
          (:xslt-30 () "element-try try-catch")))

(define-spec-query :link-sections ()
  "Every in-document link, as `target section-id' lines, deduplicated: the anchor it names (its href without the #) and the innermost section holding the link — the INBOUND set of every anchor at once."
  "string-join(distinct-values(for $a in //a[starts-with(@href, '#')] return concat(substring($a/@href, 2), ' ', string($a/ancestor::*:section[@id][1]/@id))), codepoints-to-string(10))"
  :prose nil
  :cells ((:xslt-30 () "err-XTSE0265 error-summary")
          (:xpath-31 () "ERRXPST0017 id-static-analysis")))

(define-spec-query :definition (:term)
  "The [Definition: …] whose text contains TERM, as the whole defining paragraph — the W3C documents mark a definition with a span of class definition or termdef that carries only the label, so the paragraph around it is the definition."
  "string-join(for $p in //*[self::p or self::dd or self::li][*[@class = ('definition', 'termdef')]][contains(lower-case(normalize-space(.)), lower-case($term))]
                 return normalize-space($p), codepoints-to-string(10))"
  :cells ((:xslt-30 (:term "stylesheet module") "Definition")
          (:fn-31 (:term "collation") "Definition")
          (:xslt-30 (:term "no such term anywhere") :empty)))

(define-spec-query :find (:text)
  "Where TEXT occurs (case-insensitive) in a paragraph-level element's text — inline markup notwithstanding — with its section, as `section-id | element | text' lines: the structured replacement for a character window."
  "string-join(for $e in //*[self::p or self::dd or self::li or self::td or self::pre]
                              [contains(lower-case(normalize-space(.)), lower-case($text))]
                              [not(descendant::*[self::p or self::dd or self::li or self::td or self::pre][contains(lower-case(normalize-space(.)), lower-case($text))])]
                 return (let $s := $e/ancestor::*:section[@id][1]
                         return concat(string($s/@id), ' | ', local-name($e), ' | ', normalize-space($e))), codepoints-to-string(10))"
  :cells ((:xslt-30 (:text "is-idrefs properties are not changed") "stripping-annotations")
          (:fn-31 (:text "duplicate keys") "FOJS0003")
          (:xslt-30 (:text "no such phrase anywhere in this document") :empty)
          (:xinclude-10 (:text "property ensures that namespace scope is preserved") "namespaces |")
          ;; internal record of 2026-12-08 (decision of 2026-12-08, "its:dir to confirm once tracked"): the
          ;; base direction's name in both 1.2 result formats, which
          ;; src/sparql/results.lisp reads
          (:sparql12-results-json (:text "its:dir") "its:dir")
          (:sparql12-results-xml (:text "its:dir") "its:dir")
          ;; internal record of 2026-12-10 (decision of 2026-12-10): the substitution's second step, found
          ;; in its section of Unicode 18.0.0's chapter 3, by a few of its
          ;; words (internal record of 2026-12-10: the Standard's text is not published)
          (:unicode-18-ch03 (:text "proceeds at the offset immediately after") "G66453 |")
          ;; A HELD REVISION (internal record of 2026-10-31 S5): the current value, OUR READING
          ;; (internal record of 2026-10-31), has its rule only in the Editor's Drafts of 15
          ;; September 2026 — each sentence FOUND there, by date and by the
          ;; retrieval SHA-256's prefix, and ABSENT from the current draft
          (:|FN-40@2026-09-15| (:text "In XPath and XQuery, the current value is the context value with which evaluation") "func-current")
          (:|FN-40@EDFE2336AF163F04| (:text "In XPath and XQuery, the current value is the context value with which evaluation") "func-current")
          (:fn-40 (:text "In XPath and XQuery, the current value is the context value with which evaluation") :empty)
          (:|XQUERY-40@2026-09-15| (:text "In XQuery, the current value is initialized to the context value of the query prolog") "eval_context")
          (:xquery-40 (:text "In XQuery, the current value is initialized to the context value of the query prolog") :empty)
          (:|XPATH-40@2026-09-15| (:text "In XPath, the current value is initialized to the context value that is supplied") "eval_context")
          (:xpath-40 (:text "In XPath, the current value is initialized to the context value that is supplied") :empty)))

(define-spec-query :anchor (:id)
  "The element carrying id ID in the RAW document — its name and normalised text; the shorthand-XPointer rung."
  "string-join((//*[@id = $id])[1]/(local-name(), normalize-space(ancestor-or-self::*[self::p or self::dt or self::dd or self::div or self::h1 or self::h2 or self::h3 or self::h4][1])), ' | ')"
  :form :raw
  :cells ((:xslt-30 (:id "err-XTSE0265") "input-type-annotations")
          (:fn-31 (:id "ERRFOJS0003") "FOJS0003")
          ;; internal record of 2026-12-08 (decision of 2026-12-08): the two SPARQL result-format RECs
          ;; specs/to-semantic-xhtml.xsl does not section (their headings
          ;; carry the id on an inner <a>, or none, inside a div), so their
          ;; pin is the raw anchor: SRX's variable-binding results, TSV
          (:sparql-results-xml (:id "vb-results") "2.3.1. Variable Binding Results")
          (:sparql-results-csv-tsv (:id "tsv") "4. TSV - Tab Separated values")
          ;; internal record of 2026-12-08 (decision of 2026-12-08): OWL 2 Profiles' rule ids, raw anchors
          ;; inside §4.3's rule tables: a rule of each of Tables 4, 5 and 7.
          ;; (Its sections answer since internal record of 2026-12-08's MediaWiki carrier row:
          ;; :section-titles and :section-heading hold its cells.)
          (:owl2-profiles (:id "eq-sym") "eq-sym")
          (:owl2-profiles (:id "prp-symp") "prp-symp")
          (:owl2-profiles (:id "cax-eqc1") "cax-eqc1")
          ;; internal record of 2026-12-10 (decision of 2026-12-10): Unicode 18.0.0's raw ids in 3.9.6, the
          ;; definition D93b and the substitution's first step, each by a
          ;; few of its words (internal record of 2026-12-10: the Standard's text is not published)
          (:unicode-18-ch03 (:id "G55471") "longest code unit subsequence")
          (:unicode-18-ch03 (:id "G66754") "1. The maximal subpart")
          (:xslt-30 (:id "no-such-id") :empty)))

(define-spec-query :xslt-elements ()
  "Every element the document DEFINES, as its local names in order — the XSLT family anchors one `element-NAME' id per element (appendix D in 3.0, the syntax summary in 2.0); the engine's *XSLT-DEFINED-ELEMENTS* is checked against this answer by CHECK."
  "string-join(sort(distinct-values(//*[@id[starts-with(., 'element-')]]/substring-after(@id, 'element-')[not(. = ('example-element', 'syntax-summary'))])), ' ')"
  :prose nil
  :cells ((:xslt-30 () "merge-action merge-key merge-source")
          (:xslt-20 () "for-each-group")
          (:fn-31 () :empty)))

(define-spec-query :empty-elements ()
  "Every XSLT element whose element-syntax box declares NO content — no `<!-- Content: -->' comment, closing with `/>' — as sorted local names. XTSE0260's `an XSLT element that is required to be empty' is this set; the engine's +XSLT-EMPTY-ELEMENTS+ is checked against it by CHECK. It is the REC's prose, not the W3C schema, which says mixed=\"true\" on copy-of, number and output."
  "string-join(sort(distinct-values(for $p in //*[contains(@class, 'element-syntax')], $s in normalize-space($p) return if (not(contains($s, 'Content:')) and ends-with($s, '/>')) then replace($s, '^.*?<xsl:([a-z-]+).*$', '$1') else ())), ' ')"
  :prose nil
  :cells ((:xslt-30 () "copy-of decimal-format")
          (:xslt-30 () "number output output-character")
          (:fn-31 () :empty)))

(define-spec-query :instruction-elements ()
  "Every XSLT element whose element-syntax box says `Category: instruction', as sorted local names (the example-element placeholder excluded). The engine's +XSLT-INSTRUCTION-ELEMENTS+ is checked against it by CHECK: an XSLT element outside it in a sequence constructor is XTSE0010, one inside it without a compiler clause is not implemented."
  "string-join(sort(distinct-values(for $p in //*[contains(@class, 'element-syntax')], $s in normalize-space($p) return if (contains($s, 'Category: instruction')) then replace($s, '^.*?Category: instruction --> *<xsl:([a-z-]+).*$', '$1') else ())[not(. = 'example-element')]), ' ')"
  :prose nil
  :cells ((:xslt-30 () "iterate map map-entry merge")
          (:xslt-30 () "try value-of variable where-populated")
          (:fn-31 () :empty)))

;;; ------------------------------------------------------------------
;;; The parity guard
;;; ------------------------------------------------------------------

(defun raw-text (key)
  "The tag-stripped text spec-prose produces for KEY's document — the
   RAW side of the parity, computed by the other tool on purpose."
  (let ((stripped (sym "STRIPPED-TEXT" "CL-XML-VOCABULARIES/SPEC-PROSE"))
        (path (document-path key)))
    (unless stripped
      (load (merge-pathnames "tools/spec-prose.lisp"
                             (asdf:system-source-directory :cl-xml-vocabularies)))
      (setf stripped (sym "STRIPPED-TEXT" "CL-XML-VOCABULARIES/SPEC-PROSE")))
    (funcall stripped path)))

(defun first-difference (a b)
  "Index of the first position where A and B differ, or NIL when equal."
  (let ((n (min (length a) (length b))))
    (or (loop for i below n
              unless (char= (char a i) (char b i)) return i)
        (and (/= (length a) (length b)) n))))

(defun census-of (doc)
  "The unplaced census of the parsed semantic form DOC (the :UNPLACED
   query), as a plist: :SECTIONS, a count, and :UNPLACED-HEADINGS,
   :UNBOUND-ANCHORS, :EMPTY-ANCHORS, :DANGLING-ANCHORS and :EMPTY-TITLES, each a list of the
   records' texts in document order."
  (let ((census (list :sections 0 :unplaced-headings '() :unbound-anchors '()
                      :empty-anchors '() :dangling-anchors '() :empty-titles '())))
    (dolist (line (split-lines (evaluate (spec-query-xpath (find-query :unplaced)) doc)))
      (let* ((space (position #\Space line))
             (kind (subseq line 0 (or space (length line))))
             (text (if space (subseq line (1+ space)) "")))
        (if (string= kind "sections")
            (setf (getf census :sections) (parse-integer text))
            (let ((slot (cdr (assoc kind '(("unplaced-heading" . :unplaced-headings)
                                           ("unbound-anchor" . :unbound-anchors)
                                           ("empty-anchor" . :empty-anchors)
                                           ("dangling-anchor" . :dangling-anchors)
                                           ("empty-title" . :empty-titles))
                                    :test #'string=))))
              (when slot (push text (getf census slot)))))))
    (loop for (k v) on census by #'cddr
          collect k collect (if (listp v) (reverse v) v))))

(defun census (key)
  "The unplaced census of tracked document KEY's semantic form (CENSUS-OF)."
  (census-of (spec-document key)))

(defun census-verdict (census)
  "(values RED DETAIL) for CENSUS (CENSUS-OF): RED when the document has no
   section at all, or an anchor its own table of contents names answers
   empty (decision of 2026-12-08: an empty section table or empty anchor is a red
   finding, caught when the document is tracked). Unplaced headings,
   anchors bound to no section, TOC targets nothing carries (the source's
   own defect) and empty titles are reported, not red."
  (let ((empty (getf census :empty-anchors)))
    (values (or (zerop (getf census :sections)) (and empty t))
            (format nil "sections ~D, unplaced headings ~D, unbound anchors ~D, empty anchors ~D~A, dangling anchors ~D, empty titles ~D"
                    (getf census :sections)
                    (length (getf census :unplaced-headings))
                    (length (getf census :unbound-anchors))
                    (length empty)
                    (if empty
                        (format nil " (~{~A~^, ~}~:[~;, …~])"
                                (subseq empty 0 (min 3 (length empty))) (> (length empty) 3))
                        "")
                    (length (getf census :dangling-anchors))
                    (length (getf census :empty-titles))))))

(defparameter *writer-inconsistencies*
  '((:sparql-results-xml "2.3.1" "2.3.2" "3.1" "3.2")
    (:xdm-40 "7.4.3.1"))
  "THE WRITER-INCONSISTENCY FINDINGS (internal record of 2026-12-09, decision of 2026-12-08): key -> the
   numbers of its headings whose number and markup disagree (the :LEVELS
   query), each the source's own, never resolved beyond the number.
   SPARQL Query Results XML heads 2.3.1 and 2.3.2 with h3 as it heads 2.3,
   and 3.1 and 3.2 with h2 as it heads 3 (RANK). The XDM 4.0 draft repeats
   its section PSVI2Types, numbered 7.4.3.1, id included, inside its
   appendix I.1 (CONTAINMENT).
   CHECK's level cell is red on a disagreement not listed here, and on a
   listed one no longer found, so a new document's inconsistency is named
   when it is tracked.")

(defun index-form-p (key)
  "Is KEY's semantic form a heading INDEX — its own *SEMANTIC-STYLESHEETS*
   sheet (RFC 3986's, DocBook's), a flat section per heading by contract —
   so that containment states no subordination there?"
  (and (assoc (nth-value 1 (document-path key)) *semantic-stylesheets*) t))

(defun level-census-of (doc &key index)
  "The level census of the parsed semantic form DOC (the :LEVELS query), as a
   plist: :SECTIONS, :NUMBERED, :PAIRS and :REPEATED, counts; :CONVENTION,
   true when the document ESTABLISHES a numbering convention — a numbered
   heading whose number's parent number heads another heading (:PAIRS > 0:
   the numbers state subordination, not only order); and :RANK,
   :CONTAINMENT and :ORPHANS, the records' texts in document order.
   Containment is judged only in a sectioning form — sections, and not a
   heading INDEX (INDEX true: KEY's own sheet, INDEX-FORM-P) — and the
   disagreements only under a convention."
  (let ((census (list :sections 0 :numbered 0 :pairs 0 :repeated 0
                      :rank '() :containment '() :orphans '())))
    (dolist (line (split-lines (evaluate (spec-query-xpath (find-query :levels)) doc)))
      (let* ((space (position #\Space line))
             (kind (subseq line 0 (or space (length line))))
             (text (if space (subseq line (1+ space)) "")))
        (cond ((member kind '("sections" "numbered" "pairs" "repeated") :test #'string=)
               (setf (getf census (intern (string-upcase kind) :keyword)) (parse-integer text)))
              ((string= kind "rank") (push text (getf census :rank)))
              ((string= kind "containment") (push text (getf census :containment)))
              ((string= kind "orphan") (push text (getf census :orphans))))))
    (let ((convention (plusp (getf census :pairs))))
      (setf (getf census :rank) (and convention (reverse (getf census :rank)))
            (getf census :containment) (and convention (not index) (plusp (getf census :sections))
                                            (reverse (getf census :containment)))
            (getf census :orphans) (reverse (getf census :orphans)))
      (list* :convention convention census))))

(defun level-census (key)
  "The level census of tracked document KEY's semantic form (LEVEL-CENSUS-OF)."
  (level-census-of (spec-document key) :index (index-form-p key)))

(defun level-verdict (census registered)
  "(values RED DETAIL) for CENSUS (LEVEL-CENSUS-OF) against REGISTERED, the
   document's row of *WRITER-INCONSISTENCIES*: RED when a heading disagrees
   that is not registered, or a registered one no longer does. The numbers
   are the disagreeing records' first words, each once."
  (let* ((found (remove-duplicates
                 (mapcar (lambda (record) (subseq record 0 (position #\Space record)))
                         (append (getf census :rank) (getf census :containment)))
                 :test #'string= :from-end t))
         (new (set-difference found registered :test #'string=))
         (gone (set-difference registered found :test #'string=)))
    (values (and (or new gone) t)
            (format nil "numbering convention ~:[no~;yes~] (~D numbered, ~D pairs, ~D repeated), writer inconsistencies ~D~@[ (~{~A~^, ~})~]~@[; NOT REGISTERED: ~{~A~^, ~}~]~@[; registered, NOT FOUND: ~{~A~^, ~}~]"
                    (getf census :convention) (getf census :numbered) (getf census :pairs)
                    (getf census :repeated) (length found) found new gone))))

(defun check (&key verbose)
  "The parity guard. Returns (values PASS FAIL SKIP); skips everything
   when the engine is not loaded, and says so.

   The check parses into a *DOCUMENTS* of its own, released when it
   returns (afl-fd heap follow-up, 2026-10-16). Into the image's memo it
   left 33 parsed specs, 530 MB, for the rest of the gate: the retained
   floor rose 297 -> 803 MB at this suite, and the 3,072 MB gate died in
   qt4-gate, whose working set rides on that floor. The interactive memo
   is untouched — QUERY and POINTER outside CHECK still keep what they
   parse.

   A cell whose spec copy is absent (SPEC-COPIES, internal record of 2026-12-01: the public
   snapshot carries no specs/) is a skip naming the copy, never a pass."
  (unless (engine-available-p)
    (format t "~&  [spec-queries: engine not loaded — skipped]~%")
    (return-from check (values 0 0 1)))
  (let ((*documents* (make-hash-table :test 'equal))
        (pass 0) (fail 0) (skip 0))
    (labels ((note (ok name detail)
               (if ok (incf pass) (incf fail))
               (when (or verbose (not ok))
                 (format t "~&  ~:[FAIL~;pass~]  spec-queries ~A — ~A~%" ok name detail)))
             (section (cells name thunk)
               ;; CELLS cells that read spec copies (internal record of 2026-12-01): when a
               ;; reader in THUNK reaches an absent copy, the cells it has
               ;; not noted yet are skips naming the copy, never a pass
               (let ((before (+ pass fail skip)))
                 (spec-copies:call-skipping-absent
                  thunk
                  (lambda (copy)
                    (let ((left (max 1 (- cells (- (+ pass fail skip) before)))))
                      (incf skip left)
                      (format t "~&  skip  spec-queries ~A — ~A (~D cell~:P)~%"
                              name (spec-copies:absent-reason copy) left)))))))
      ;; 0. the registry has a subject
      (note (plusp (length *registry*)) "registry-non-empty"
            (format nil "~D quer~:@P" (length *registry*)))
      (dolist (q *registry*)
        (note (and (stringp (spec-query-doc q)) (plusp (length (spec-query-doc q))))
              (format nil "~(~A~) documented" (spec-query-name q)) "has an intent sentence")
        (note (plusp (length (spec-query-cells q)))
              (format nil "~(~A~) has cells" (spec-query-name q))
              (format nil "~D cell~:P" (length (spec-query-cells q)))))
      ;; 0a. THE WRONG SKIP (internal record of 2026-12-01): every manifest copy on disk is
      ;;     answered present by the one predicate the cells ask, so no
      ;;     cell of a present copy skips; without specs/, a skip
      (if (probe-file (spec-dir))
          (let ((wrong (loop for row in (spec-copies:manifest)
                             for file = (getf row :file)
                             when (and (probe-file (merge-pathnames file (spec-dir)))
                                       (not (spec-copies:copy-present-p (or (getf row :key) file))))
                               collect file)))
            (note (null wrong) "spec-copies: every copy on disk is answered present"
                  (if wrong
                      (format nil "~D answered absent although on disk: ~{~A~^, ~}" (length wrong) wrong)
                      (format nil "~D manifest rows" (length (spec-copies:manifest))))))
          (progn (incf skip)
                 (format t "~&  skip  spec-queries spec-copies: every copy on disk is answered present — no specs/~%")))
      ;; 0b. the XPointer rung: a shorthand id, a scheme pointer, a known-bad
      (section
       3 "pointer"
       (lambda ()
         (let ((short (ignore-errors (pointer :xslt-30 "err-XTSE0265")))
               (scheme (ignore-errors (pointer :fn-31 "xmlns(h=http://www.w3.org/1999/xhtml)xpointer(//h:dl/h:dt[h:a/@id='ERRFOJS0003']/following-sibling::h:dd[1])")))
               (none (handler-case (pointer :xslt-30 "no-such-id-anywhere")
                       (error () :signalled))))
           (note (and (stringp short) (search "input-type-annotations" short))
                 "pointer shorthand err-XTSE0265" "resolves to the defining paragraph")
           (note (and (stringp scheme) (search "duplicate" scheme))
                 "pointer xpointer() scheme ERRFOJS0003" "resolves to the appendix sentence")
           (note (null none) "pointer known-bad" "an unknown id resolves to nothing"))))
      ;; 0b2. XML 1.0 and XInclude 1.0, keyed since internal record of 2026-11-11: a constraint
      ;;      anchor, a section id, and a key with no document — an error,
      ;;      where it was a NIL no different from an unknown id
      ;;      (a key gone from *SPEC-FILES* now signals in POINTER: each cell
      ;;      catches it, so it fails as a cell and the suite still runs —
      ;;      internal record of 2026-11-11 S3 F1 found the suite aborting without these)
      (section
       3 "pointer xml-10 / xinclude-10"
       (lambda ()
         (let ((vc (ignore-errors (pointer :xml-10 "elementvalid")))
               (sec (ignore-errors (pointer :xinclude-10 "namespaces")))
               (unkeyed (handler-case (progn (pointer :no-such-key "elementvalid") :answered)
                          (error () :signalled))))
           (note (and (stringp vc) (search "Element Valid" vc))
                 "pointer xml-10 elementvalid" "resolves to the validity constraint")
           (note (and (stringp sec) (search "Namespace Fixup" sec))
                 "pointer xinclude-10 namespaces" "resolves to section 4.5.4")
           (note (eq unkeyed :signalled) "pointer unknown key"
                 (format nil "a key with no document ~(~A~)" unkeyed)))))
      ;; 0b3. Namespaces in XML 1.1, keyed since internal record of 2026-11-11: the two places
      ;;      its citations mean — the undeclaration (§6.1) and the
      ;;      constraint on a prefix used after it (§5)
      (section
       2 "pointer xml-names-11"
       (lambda ()
         (let ((scope (ignore-errors (pointer :xml-names-11 "scoping")))
               (nsc (ignore-errors (pointer :xml-names-11 "nsc-NSDeclared"))))
           (note (and (stringp scope) (search "MAY be empty" scope))
                 "pointer xml-names-11 scoping" "resolves to section 6.1, the undeclaration")
           (note (and (stringp nsc) (search "Prefix Declared" nsc))
                 "pointer xml-names-11 nsc-NSDeclared" "resolves to the namespace constraint"))))
      ;; 0c. the engine's declared table of XSLT 3.0 elements is the
      ;;     spec's appendix D set, both directions
      (section
       7 "xslt element tables"
       (lambda ()
         (let* ((table-sym (sym "*XSLT-DEFINED-ELEMENTS*" "CL-XML-VOCABULARIES/XSLT"))
                (table (and table-sym (boundp table-sym) (symbol-value table-sym)))
                (spec (split-sequence-on-space (query :xslt-elements :xslt-30)))
                (extra (set-difference table spec :test #'string=))
                (missing (set-difference spec table :test #'string=)))
           (note (and table (null extra) (null missing)) "xslt-defined-elements ≡ appendix D"
                 (if (and table (null extra) (null missing))
                     (format nil "~D elements, identical" (length spec))
                     (format nil "table has ~D, spec ~D; not in spec: ~A; not in table: ~A"
                             (length table) (length spec) extra missing)))
           ;; 0c2. the validator's XTSE0260 set is the REC's empty elements,
           ;;      both directions (specific-error-codes, 2026-09-26)
           (let* ((esym (sym "+XSLT-EMPTY-ELEMENTS+" "CL-XML-VOCABULARIES/XSLT"))
                  (etable (and esym (boundp esym) (symbol-value esym)))
                  (espec (split-sequence-on-space (query :empty-elements :xslt-30)))
                  (eextra (set-difference etable espec :test #'string=))
                  (emissing (set-difference espec etable :test #'string=)))
             (note (and etable (null eextra) (null emissing)) "xslt-empty-elements ≡ element syntax"
                   (if (and etable (null eextra) (null emissing))
                       (format nil "~D elements, identical" (length espec))
                       (format nil "table has ~D, spec ~D; not in spec: ~A; not in table: ~A"
                               (length etable) (length espec) eextra emissing))))
           ;; 0c3. the compiler's instruction set is the REC's `Category:
           ;;      instruction' boxes, both directions (2026-09-27)
           (let* ((isym (sym "+XSLT-INSTRUCTION-ELEMENTS+" "CL-XML-VOCABULARIES/XSLT"))
                  (itable (and isym (boundp isym) (symbol-value isym)))
                  (ispec (split-sequence-on-space (query :instruction-elements :xslt-30)))
                  (iextra (set-difference itable ispec :test #'string=))
                  (imissing (set-difference ispec itable :test #'string=)))
             (note (and itable (null iextra) (null imissing)) "xslt-instruction-elements ≡ element syntax"
                   (if (and itable (null iextra) (null imissing))
                       (format nil "~D elements, identical" (length ispec))
                       (format nil "table has ~D, spec ~D; not in spec: ~A; not in table: ~A"
                               (length itable) (length ispec) iextra imissing))))
           ;; 0c4. the XSLT 4.0 twins of 0c and 0c3, against the tracked
           ;;      draft (afl-el EL2, 2026-10-16): the dispatch doors read
           ;;      these by version, never the xsl package's symbols
           (loop for (name query) in '(("+XSLT-40-DEFINED-ELEMENTS+" :xslt-elements)
                                       ("+XSLT-40-INSTRUCTION-ELEMENTS+" :instruction-elements))
                 do (let* ((tsym (sym name "CL-XML-VOCABULARIES/XSLT"))
                           (tval (and tsym (boundp tsym) (symbol-value tsym)))
                           (tspec (split-sequence-on-space (query query :xslt-40)))
                           (textra (set-difference tval tspec :test #'string=))
                           (tmissing (set-difference tspec tval :test #'string=)))
                      (note (and tval (null textra) (null tmissing))
                            (format nil "~(~A~) ≡ XSLT 4.0 ~(~A~)" name query)
                            (if (and tval (null textra) (null tmissing))
                                (format nil "~D elements, identical" (length tspec))
                                (format nil "table has ~D, spec ~D; not in spec: ~A; not in table: ~A"
                                        (length tval) (length tspec) textra tmissing)))))
           ;; 0d. the validator's two tables name only elements XSLT defines —
           ;;     three tables, one owner (double-door, 2026-09-04)
           (dolist (name '("+XSLT-DECLARATION-ELEMENTS+" "+XSLT-CONTENT-MODELS+"))
             (let* ((tsym (sym name "CL-XML-VOCABULARIES/XSLT"))
                    (val (and tsym (boundp tsym) (symbol-value tsym)))
                    (names (mapcar (lambda (e) (if (consp e) (car e) e)) val))
                    (stray (set-difference names spec :test #'string=)))
               (note (and val (null stray)) (format nil "~(~A~) ⊂ appendix D" name)
                     (if (and val (null stray))
                         (format nil "~D names, all defined" (length names))
                         (format nil "not in appendix D: ~A" stray))))))))
      ;; 0e. the register of held revisions, which KEY@REV resolves
      ;;     through, against its files (internal record of 2026-10-31; tools/spec-drafts.lisp)
      (section
       1 "spec-drafts register"
       (lambda ()
         (handler-case
             (progn
               (unless (find-package "SPEC-DRAFTS")
                 (load (merge-pathnames "tools/spec-drafts.lisp"
                                        (asdf:system-source-directory :cl-xml-vocabularies))))
               (multiple-value-bind (p f) (funcall (find-symbol "CHECK" "SPEC-DRAFTS") :verbose verbose)
                 (incf pass p) (incf fail f)))
           (error (c) (note nil "spec-drafts register" (format nil "ERROR: ~A" c))))))
      ;; 1. strip ≡ parse, per document: the squeezed texts are identical
      ;;    (a key whose copy is absent is a skip naming it: SPEC-KEYS
      ;;    leaves it out, so it is asked of the manifest here)
      (dolist (key (mapcar #'car *spec-files*))
        (if (not (member key (spec-keys)))
            (progn (incf skip)
                   (format t "~&  skip  spec-queries strip≡parse ~(~A~) — ~A~%" key
                           (spec-copies:absent-reason (cdr (assoc key *spec-files*)))))
            (section
             1 (format nil "strip≡parse ~(~A~)" key)
             (lambda ()
               (let* ((raw (squeeze (raw-text key)))
                      (parsed (squeeze (evaluate "string(/)" (spec-document key :form :raw))))
                      (at (first-difference raw parsed)))
                 (note (null at) (format nil "strip≡parse ~(~A~)" key)
                       (if at
                           (format nil "differs at ~D: strip …~A… parse …~A…"
                                   at (subseq raw (max 0 (- at 20)) (min (length raw) (+ at 40)))
                                   (subseq parsed (max 0 (- at 20)) (min (length parsed) (+ at 40))))
                           (format nil "~D characters, identical" (length raw)))))))))
      ;; 2. every cell: the expected substring is in the answer, and the
      ;;    answer's text is in the raw — transform → raw
      (dolist (q *registry*)
        (dolist (cell (spec-query-cells q))
          (destructuring-bind (key args expected) cell
            (let* ((absent nil)
                   (present (spec-copies:call-skipping-absent
                             (lambda () (ignore-errors (probe-file (document-path key))))
                             (lambda (copy) (setf absent copy) nil))))
              (if (not present)
                  (progn (incf skip)
                         (format t "~&  [spec-queries: ~(~A~) ~(~A~) — ~:[no tracked document~;~:*~A~], skipped]~%"
                                 (spec-query-name q) key
                                 (and absent (spec-copies:absent-reason absent))))
                  (section
                   (if (eq expected :empty) 1 2)
                   (format nil "~(~A~) ~(~A~)" (spec-query-name q) key)
                   (lambda ()
                     (let* ((answer (handler-case (apply #'query (spec-query-name q) key args)
                                      (error (c) (format nil "ERROR: ~A" c))))
                            (label (format nil "~(~A~) ~(~A~) ~{~(~A~)=~A~^ ~}" (spec-query-name q) key args)))
                       (cond
                         ((eq expected :empty)
                          (note (string= answer "") label
                                (if (string= answer "") "empty, as a known-bad must be"
                                    (format nil "expected nothing, got ~A" (subseq answer 0 (min 80 (length answer)))))))
                         (t
                          (note (search expected answer) label
                                (if (search expected answer)
                                    (format nil "contains ~S" expected)
                                    (format nil "expected ~S in ~A" expected
                                            (subseq answer 0 (min 120 (length answer))))))
                          ;; transform → raw: every record's text is in the raw text.
                          ;; A record is `a | b | text'; the text part is what must
                          ;; be found, since ids and element names are markup.
                          (let ((raw (squeeze (raw-text key)))
                                (missing nil))
                            (dolist (line (if (or (not (spec-query-prose q))
                                                  (and (>= (length answer) 6) (string= "ERROR:" answer :end2 6)))
                                              '()
                                              (split-lines answer)))
                              (let* ((bar (search " | " line :from-end t))
                                     (text (squeeze (if bar (subseq line (+ bar 3)) line))))
                                (when (and (plusp (length text)) (not (search text raw)))
                                  (setf missing text))))
                            (note (null missing) (format nil "~A ⊂ raw" label)
                                  (if missing
                                      (format nil "answer text not in the raw document: ~A"
                                              (subseq missing 0 (min 80 (length missing))))
                                      "every record's text is in the raw document")))))))))))))
      ;; 3. THE UNPLACED CENSUS (internal record of 2026-12-08, decision of 2026-12-08): a cell per
      ;;    tracked document, red on no section at all or on an anchor its
      ;;    own table of contents names that answers empty (CENSUS-VERDICT);
      ;;    the counts are the cell's detail. Each document is parsed into a
      ;;    table of its own and released, as CHECK's are (see above).
      ;;    First the known-bad control: a TOC naming an empty <a id> before
      ;;    a flat heading — internal record of 2026-12-08's OWL 2 Profiles in one line — is red.
      (let ((file (merge-pathnames "spec-queries-census-control.xhtml" (uiop:temporary-directory))))
        (with-open-file (o file :direction :output :if-exists :supersede :external-format :utf-8)
          (write-string "<html xmlns=\"http://www.w3.org/1999/xhtml\"><body><nav id=\"toc\"><a href=\"#x\">1 X</a></nav><a id=\"x\"/><h2>1 X</h2></body></html>" o))
        (let ((red (handler-case (census-verdict (census-of (funcall (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM") file)))
                     (error (c) (format nil "ERROR: ~A" c)))))
          (note (eq red t) "census known-bad" (format nil "an empty TOC anchor is red: ~A" red))))
      ;; 4. THE LEVEL CENSUS (internal record of 2026-12-09, decision of 2026-12-08), beside it: a cell per
      ;;    tracked document (below), red on a heading whose number and markup
      ;;    disagree that *WRITER-INCONSISTENCIES* does not list, or a listed
      ;;    one no longer found (LEVEL-VERDICT). Its known-bad: 1.1 headed h2
      ;;    as 1 is, registered nowhere, is red.
      (let ((file (merge-pathnames "spec-queries-levels-control.xhtml" (uiop:temporary-directory))))
        (with-open-file (o file :direction :output :if-exists :supersede :external-format :utf-8)
          (write-string "<html xmlns=\"http://www.w3.org/1999/xhtml\"><body><h2>1 X</h2><h2>1.1 Y</h2></body></html>" o))
        (let ((red (handler-case (level-verdict (level-census-of (funcall (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM") file)) '())
                     (error (c) (format nil "ERROR: ~A" c)))))
          (note (eq red t) "levels known-bad" (format nil "an unregistered rank disagreement is red: ~A" red))))
      (dolist (key (mapcar #'car *spec-files*))
        (if (not (member key (spec-keys)))
            (progn (incf skip)
                   (format t "~&  skip  spec-queries census ~(~A~) — ~A~%" key
                           (spec-copies:absent-reason (cdr (assoc key *spec-files*)))))
            (section
             2 (format nil "census ~(~A~)" key)
             (lambda ()
               (let ((*documents* (make-hash-table :test 'equal)))
                 (handler-case
                     (multiple-value-bind (red detail) (census-verdict (census key))
                       (note (not red) (format nil "census ~(~A~)" key) detail))
                   (error (c) (note nil (format nil "census ~(~A~)" key) (format nil "ERROR: ~A" c))))
                 (handler-case
                     (multiple-value-bind (red detail)
                         (level-verdict (level-census key) (cdr (assoc key *writer-inconsistencies*)))
                       (note (not red) (format nil "levels ~(~A~)" key) detail))
                   (error (c) (note nil (format nil "levels ~(~A~)" key) (format nil "ERROR: ~A" c))))))))))
    (values pass fail skip)))

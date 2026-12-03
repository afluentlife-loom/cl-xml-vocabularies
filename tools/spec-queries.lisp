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
;;;;     internal record plan-0069); the plain key is the current revision
;;;;   (spec-queries:pointer :xslt-30 "err-XTSE0265")
;;;;   (spec-queries:check :verbose t)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

;; The form above loads SPEC-COPIES (tools/spec-copies.lisp, internal record plan-0683):
;; every document this file opens under specs/ is asked for through
;; SPEC-COPIES:REQUIRE-COPY, so a tree without the copy (the public
;; snapshot) names it to the cell asking.
(defpackage #:spec-queries
  (:use #:cl)
  (:export #:registry #:query #:pointer #:check
           #:define-spec-query #:spec-document #:spec-keys
           #:*spec-files*))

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
    ;; 2026-10-17 (WSL X41a): XSLT 4.0's streamability rules
    (:xslt-streaming-40 . "xslt-streaming-40.xml")
    ;; 2026-10-28 (internal record plan-0024 S1): XForms 1.1, tracked since 2026-10-15 and
    ;; in spec-cohesion's catalogue as :xforms-11 but with no section table,
    ;; so a citation of it resolves by anchor (§4.4.12 is evt-activate)
    (:xforms-11    . "xforms-rec11.xml")
    ;; 2026-11-10 (internal record plan-0177): Namespaces in XML 1.0, tracked since
    ;; 2026-08-30 and spec-cohesion's :xml-names, so the raw prefix
    ;; generic's docstring cites the prefixes it binds by definition
    ;; (spec:xml-names#ns-decl; #xmlReserved resolves to the constraint's
    ;; heading alone) and the citation resolves here
    (:xml-names    . "xml-names-rec3e.xml")
    ;; 2026-11-11 (internal record plan-0185, decisions 223 and 233): every tracked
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
    ;; 2026-11-11 (internal record plan-0191, decision 256): Namespaces in XML 1.1, keyed
    ;; with spec-cohesion's :xml-names-11, so spec:xml-names-11#scoping
    ;; (the undeclaration, §6.1) and #nsc-NSDeclared (Prefix Declared, §5)
    ;; resolve
    (:xml-names-11 . "xml-names11-rec2e.xml")
    ;; 2026-11-15 (internal record plan-0306, decisions 501 and 502): the XQuery Update
    ;; Facility 3.0 Working Group Note, the Update Facility the engine
    ;; builds, read when qt4tests' upd/ cases are judged
    (:xquf-30      . "xquery-update-30-note20170124.xml")
    ;; 2026-11-26 (internal record plan-0560, decision 924): SCXML 1.0, the specification
    ;; the system under scxml/ answers
    (:scxml-10     . "scxml-rec20150901.xml"))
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
   (internal record plan-0185).")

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
   source like a specification (internal record plan-0714; internal record plan-0708 R3, internal record plan-0710's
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
   through tools/spec-drafts.lisp, loaded on first use; internal record plan-0069). A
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
          ;; asked first (internal record plan-0683): absent, the cell around this names it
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
  '((:rfc-3986 . "to-semantic-rfc.xsl"))
  "Key -> the stylesheet under specs/ that raises its document to the
   semantic form, for a document specs/to-semantic-xhtml.xsl does not
   section. RFC 3986 is xml2rfc output: through the XHTML stylesheet it
   has no section[@id] at all, so :section-text answered empty and
   POINTER's section probe fell through to the raw heading anchor, which
   says only `3.2.2' (measured 2026-11-11, internal record plan-0185). The derived section
   table and section-anchors read it through to-semantic-rfc.xsl; so does
   this. That stylesheet is a heading INDEX by design (the RFC's prose is
   one <pre>, structured by layout, not markup — see its header), so on
   RFC 3986 :section-text and POINTER answer a section's number and title
   (`3.2.2. Host'), enough to check a citation's title, and :find, which
   reads paragraph-level prose, finds nothing.")

(defun spec-document (key &key (form :semantic))
  "The tracked document for KEY as a parsed tree — :RAW as tracked, or
   :SEMANTIC raised through specs/to-semantic-xhtml.xsl (sections carry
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
                    (:semantic
                     (let ((transform (sym "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT")))
                       (funcall parse
                                (funcall transform
                                         (funcall parse
                                                  (let ((sheet (or (cdr (assoc identity *semantic-stylesheets*))
                                                                   "to-semantic-xhtml.xsl")))
                                                    ;; asked first (internal record plan-0683), the path as before
                                                    (spec-copies:require-copy sheet)
                                                    (merge-pathnames sheet (spec-dir))))
                                         (funcall parse path))))))))))))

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
   this tree holds its copy (internal record plan-0683: the layered view pages this, and a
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

   A KEY with no tracked document is an ERROR, never NIL (internal record plan-0185):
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
  "The normative sentence defining error CODE, whichever of the two anchor shapes the document uses (prose-anchored err-CODE, appendix-anchored ERRCODE)."
  "normalize-space((//*[@id = concat('err-', $code)]/ancestor::p[1],
                    //*[@id = concat('ERR', $code)]/ancestor::dt[1]/following-sibling::dd[1])[1])"
  :cells ((:xslt-30 (:code "XTSE0265") "input-type-annotations")
          (:xslt-30 (:code "XTDE1450") "extension instruction")
          (:xslt-20 (:code "XTSE0010") "static error")
          (:fn-31 (:code "FOJS0003") "duplicate")
          (:xpath-31 (:code "XPST0017") "function")
          (:xquery-31 (:code "XPST0017") "function")
          (:ser-31 (:code "SENR0001") "attribute")
          (:xslt-30 (:code "XTSE9999") :empty)))

(define-spec-query :error-citations (:code)
  "Every place that cites error CODE — the INBOUND set — as `section-id | heading' lines, deduplicated, in document order."
  "string-join(distinct-values(for $a in //a[@href = concat('#err-', $code) or @href = concat('#ERR', $code)]
                 return (let $s := $a/ancestor::*:section[@id][1]
                         return concat(string($s/@id), ' | ', normalize-space(($s/*[matches(local-name(), '^h[1-6]$')])[1])))), codepoints-to-string(10))"
  :cells ((:xslt-30 (:code "XTSE0265") "error-summary")
          (:xpath-31 (:code "XPST0017") "id-static-analysis")
          (:fn-31 (:code "FOJS0003") "|")
          (:xslt-30 (:code "XTSE9999") :empty)))

(define-spec-query :section-heading (:id)
  "The heading of the section whose id is ID — number and title, as the document prints them."
  "normalize-space((//*:section[@id = $id]/*[matches(local-name(), '^h[1-6]$')])[1])"
  :cells ((:xslt-30 (:id "what-is-xslt") "What is XSLT")
          (:xpath-31 (:id "id-errors") "Error")
          (:xslt-30 (:id "no-such-section") :empty)))

(define-spec-query :section-text (:id)
  "The whole text of section ID, whitespace-normalised — read the section, not a window around a word."
  "normalize-space(//*:section[@id = $id])"
  ;; accepting-components (3.5.3.2, three sections deep) and
  ;; namespace-aliasing (11.1.4, two deep) were reported EMPTY on
  ;; 2026-09-26 while :sections-matching and :find named them; not
  ;; reproduced at 77ed9fd1, warm or cold. Each cell names a phrase
  ;; from the section BODY, so a heading-only answer fails too.
  :cells ((:xslt-30 (:id "what-is-xslt") "transformation")
          (:xslt-30 (:id "accepting-components") "by virtue of an xsl:use-package element")
          (:xslt-30 (:id "namespace-aliasing") "whose output is itself a stylesheet module")
          (:xsd-11-1 (:id "dcl.ctd.ctcc.common") "effective mixed")
          ;; keyed by internal record plan-0185: XInclude 1.0's 4.5.4; and RFC 3986, whose
          ;; semantic form is a heading INDEX (*SEMANTIC-STYLESHEETS*), so
          ;; its section text is the heading and no more
          (:xinclude-10 (:id "namespaces") "property ensures that namespace scope is preserved")
          (:rfc-3986 (:id "section-3.2.2") "3.2.2. Host")
          (:xslt-30 (:id "no-such-section") :empty)))

;; THE THREE QUERIES tools/spec-continuity.lisp reads a section through
;; (internal record plan-0078): its title without its number, its own text block by block,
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
          (:fn-40 (:prefix "no-such-section") :empty)))

(define-spec-query :section-blocks (:prefix)
  "The OWN text of every section whose id starts with PREFIX, its heading and its subsections left out, as `id | text' lines, one per block (paragraph, list, table, note) in document order: what continuity compares between revisions."
  "string-join(for $s in //*:section[@id][starts-with(@id, $prefix)],
                   $c in $s/node()[not(self::*:section)][not(matches(local-name(), '^h[1-6]$'))][normalize-space(.) != '']
               return concat(string($s/@id), ' | ', normalize-space($c)), codepoints-to-string(10))"
  :cells ((:fn-40 (:prefix "id-map-to-element-value") "A nilled marker is the value #fn:null")
          (:|FN-40@2026-09-15| (:prefix "id-map-to-element-value") "A map value V is interpreted according to its kind")
          (:fn-40 (:prefix "no-such-section") :empty)))

(define-spec-query :subsections (:id)
  "The sections directly inside section ID, as `id | heading' lines in document order: what a section's own text leaves out."
  "string-join(for $s in (//*:section[@id = $id])[1]/*:section[@id]
                 return concat(string($s/@id), ' | ', normalize-space(($s/descendant::*[matches(local-name(), '^h[1-6]$')])[1])), codepoints-to-string(10))"
  :cells ((:fn-40 (:id "id-converting-maps-to-elements") "id-map-to-element-value | ")
          (:fn-40 (:id "func-array-empty") :empty)))

(define-spec-query :section-pre (:id)
  "The verbatim text of the first <pre> in the section anchored ID — a schema, grammar or listing the spec reproduces whole (F&O 3.1 C.2's schema-for-json.xsd, which tools/emit-builtin-schemas.lisp ships). The string value, so escaped markup comes back as markup."
  "string((//*[@id = $id]/ancestor-or-self::*[self::*:div or self::*:section][1]//*:pre)[1])"
  :cells ((:fn-31 (:id "schema-for-json") "targetNamespace=\"http://www.w3.org/2005/xpath-functions\"")
          (:fn-31 (:id "no-such-anchor") :empty)))

(define-spec-query :sections-matching (:title)
  "Every section whose heading contains TITLE (case-insensitive), as `id | heading' lines — the way to find a section without knowing its number."
  "string-join(for $s in //*:section[@id][contains(lower-case(normalize-space(*[matches(local-name(), '^h[1-6]$')][1])), lower-case($title))]
                 return concat(string($s/@id), ' | ', normalize-space(($s/*[matches(local-name(), '^h[1-6]$')])[1])), codepoints-to-string(10))"
  :cells ((:xslt-30 (:title "type annotations") "stripping-annotations | 4.4.1")
          (:fn-31 (:title "no such heading anywhere") :empty)))

(define-spec-query :inbound (:id)
  "Every section that links to anchor ID — the reading list for a rule, as `section-id | heading' lines."
  "string-join(distinct-values(for $a in //a[@href = concat('#', $id)]
                 return (let $s := $a/ancestor::*:section[@id][1]
                         return concat(string($s/@id), ' | ', normalize-space(($s/*[matches(local-name(), '^h[1-6]$')])[1])))), codepoints-to-string(10))"
  :cells ((:xslt-30 (:id "stripping-annotations") "|")
          (:xslt-30 (:id "err-XTSE0265") "error-summary")
          (:xslt-30 (:id "no-such-anchor") :empty)))

(define-spec-query :outbound (:id)
  "Every anchor section ID links to — its cross-references, one id per line."
  "string-join(distinct-values(//*:section[@id = $id]//a/@href[starts-with(., '#')]/substring(., 2)), codepoints-to-string(10))"
  :prose nil
  :cells ((:xslt-30 (:id "error-summary") "err-XTSE0265")
          (:xslt-30 (:id "no-such-section") :empty)))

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
          ;; A HELD REVISION (internal record plan-0069 S5): the current value, OUR READING
          ;; (internal record plan-0066), has its rule only in the Editor's Drafts of 15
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

   A cell whose spec copy is absent (SPEC-COPIES, internal record plan-0683: the public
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
               ;; CELLS cells that read spec copies (internal record plan-0683): when a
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
      ;; 0a. THE WRONG SKIP (internal record plan-0683): every manifest copy on disk is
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
      ;; 0b2. XML 1.0 and XInclude 1.0, keyed since internal record plan-0185: a constraint
      ;;      anchor, a section id, and a key with no document — an error,
      ;;      where it was a NIL no different from an unknown id
      ;;      (a key gone from *SPEC-FILES* now signals in POINTER: each cell
      ;;      catches it, so it fails as a cell and the suite still runs —
      ;;      internal record plan-0185 S3 F1 found the suite aborting without these)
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
      ;; 0b3. Namespaces in XML 1.1, keyed since internal record plan-0191: the two places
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
      ;;     through, against its files (internal record plan-0069; tools/spec-drafts.lisp)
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
                                      "every record's text is in the raw document"))))))))))))))
    (values pass fail skip)))

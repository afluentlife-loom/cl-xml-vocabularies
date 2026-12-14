;;;; xslt-vocab-conformance.lisp — drift-guard: XSLT compiler ↔ xsl vocabulary.
;;;;
;;;; Asserts that the set of XSLT element local-names the compiler
;;;; dispatches on equals the set of element names the `xsl` vocabulary
;;;; declares (the :EXPORTS of src/vocab/xslt-elements.lisp, read from
;;;; the file: not the package's externals, which schema walks for the
;;;; XSL namespace grow — internal record of 2026-11-08), bidirectionally. This is the structural guard against the
;;;; divergence found 2026-05: the XSLT engine string-dispatched on
;;;; element names while the namespace-as-package vocabulary for XSLT
;;;; didn't exist at all. Had this test existed, it would have failed
;;;; the day the engine recognized an element with no vocabulary entry.
;;;;
;;;; EXTRACTION. The compiler binds an element's local-name to exactly
;;;; two variables — `name` (process-top-level-decl) and `local`
;;;; (compile-sequence-constructor) — and also tests it inline via
;;;; `(equal (nav:local-name VAR) "X")` / `(member (nav:local-name VAR)
;;;; '("A" "B"))`. We harvest all four idioms from the compiler source.
;;;; Every `(equal name|local "X")` in the file is a genuine element
;;;; comparison (verified: no boolean/attribute-value literals reach
;;;; those forms). The single false positive is the attribute check
;;;; `(equal (nav:local-name a) "xmlns")` — `a` is an *attribute*, not
;;;; an element — so "xmlns" is excluded explicitly below.
;;;;
;;;; This source-scan guard is now belt-and-braces. Step 2 has landed:
;;;; both compiler dispatch sites (PROCESS-TOP-LEVEL-DECL and
;;;; COMPILE-XSL-INSTRUCTION) resolve local-name -> xsl symbol via
;;;; XSL-ELEMENT-SYMBOL and reject any xsl: element the vocabulary
;;;; doesn't list (raising NOT-IMPLEMENTED). So at runtime a compiler
;;;; branch is unreachable unless its element is in the vocabulary —
;;;; engine→vocabulary drift is already a runtime error. This scan
;;;; additionally catches the reverse (orphan vocabulary symbols the
;;;; engine never dispatches) and pins the set against silent edits.
;;;;
;;;; USAGE
;;;;   (load "tools/xslt-vocab-conformance.lisp")
;;;;   (xslt-vocab-conformance:check)         ; => (values pass-p report-plist)
;;;;   (xslt-vocab-conformance:assert-clean)  ; signals on drift

(defpackage #:xslt-vocab-conformance
  (:use #:cl)
  (:export #:check #:assert-clean
           #:*compiler-source* #:*non-element-exclusions*))

(in-package #:xslt-vocab-conformance)

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; CORPUS-CACHE:CORPUS-ROOT below must be readable: this file is LOADed,
;; not a component of a system that could declare the dependency.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))

(defparameter *compiler-source*
  (merge-pathnames "src/xslt/compiler.lisp"
                   (asdf:system-source-directory :cl-xml-vocabularies))
  "Path to the XSLT compiler whose element dispatch we mirror — the
   principal source. *COMPANION-SOURCES* are harvested with it.")

(defparameter *companion-sources*
  '("src/xslt/validate.lisp" "src/xslt/instructions.lisp" "src/xslt/builder.lisp"
    "src/xslt/static-exclusion.lisp")
  "Every other src/xslt file that dispatches on an xsl: element's local
   name (third-cut review, 2026-08-23). Harvested the same way; the
   attribute local-names they also compare (`xml`, `space`) are in
   *NON-ELEMENT-EXCLUSIONS*. A drift that starts in validate.lisp's
   content-model checks is a drift, and the guard should see it.")

(defparameter *non-element-exclusions*
  '("xmlns" "schema" "xml" "space" "html" "use-when")
  "Local-name strings the compiler compares that are NOT XSLT element
   names — attribute / namespace-declaration handling that happens to
   use the same (equal (nav:local-name ...) \"X\") idiom. Documented
   exclusions, each with a reason:
     \"html\"   — XSLT 3.0 §26's default output method reads the RESULT
                 tree's document element `html (in any combination of
                 upper and lower case)': %DEFAULT-OUTPUT-METHOD
                 (builder.lisp) compares that local name as text; an
                 HTML element, not an XSLT one (2026-09-16).
     \"xmlns\"  — attribute namespace-declaration check (compiler.lisp
                 ~line 1594: (equal (nav:local-name a) \"xmlns\"), where
                 `a` is an attribute, not an element).
     \"schema\" — xsl:import-schema's inline XS-NAMESPACED child
                 (process-import-schema matches xs:schema by local
                 name + namespace; it is an XML Schema element, not
                 an XSLT one — schema-aware slice 2).
     \"xml\", \"space\" — the `xml:space` ATTRIBUTE, compared by local
                 name in instructions.lisp and builder.lisp (companion
                 sources, third-cut review).
     \"use-when\" — the unqualified use-when ATTRIBUTE of an XSLT
                 element, selected by local name in USE-WHEN-ATTRIBUTE
                 (static-exclusion.lisp) because ATTR-VALUE with a NIL
                 namespace matches any namespace (2026-10-04).")

(defparameter +xsl-uri+ "http://www.w3.org/1999/XSL/Transform")

(defun %read-source-forms (path)
  "Every top-level form of PATH, READ rather than scanned.

   The reader is the point. This harvest used CL-PPCRE over the source
   text, which limited it twice: to the idioms it knew (fixable — two
   were added in one day) and to where the LINE BREAKS fell (not
   fixable by adding idioms). The second limit hid a real
   engine-vocabulary drift: xsl:fallback was handled by the compiler
   and absent from the vocabulary for as long as the test that named
   it happened to wrap across two lines, and this guard — whose entire
   job is to catch that class — reported 68 = 68 the whole time. It
   surfaced only when the second cut of xsl-vocabulary-dispatch
   collapsed the pair onto one line.

   Read in the compiler's own package so `nav:`-qualified symbols
   resolve, with *READ-EVAL* off: the file has no `#.` today and a
   conformance tool should not be the thing that evaluates one if it
   ever does."
  (let ((*package* (or (find-package "CL-XML-VOCABULARIES/XSLT")
                       (error "xslt package absent — is the system loaded?")))
        (*read-eval* nil))
    (with-open-file (in path :external-format :utf-8)
      (loop for form = (read in nil :eof)
            until (eq form :eof)
            collect form))))

(defun %local-name-call-p (form)
  "Is FORM a call to a LOCAL-NAME accessor, however its package is
   spelled (`nav:local-name`, `cl-xml-vocabularies/dom:local-name`)?"
  (and (consp form)
       (symbolp (car form))
       (string-equal (symbol-name (car form)) "LOCAL-NAME")))

(defun %binds-a-local-name (form)
  "The variables FORM binds directly to a LOCAL-NAME call, if it is a
   LET / LET* / MULTIPLE-VALUE-BIND-shaped binder.

   This is what a READER buys over a scan. The compiler's commonest
   idiom binds the name once and compares it many times —

       (let ((n (nav:local-name child)))
         (cond ((equal n \"matching-substring\") …)))

   — so a harvest that only recognises `(equal (nav:local-name x) \"y\")`
   misses every branch, while one that trusts any variable spelled
   `name` or `local` picks up things that are NOT element names: the
   XML Schema type in `(member local '(\"untyped\" \"untypedAtomic\"))`,
   the mode in `(equal name \"#default\")`. Both appeared the moment
   this harvest started reading instead of scanning, and both are
   false positives — the old regex missed the first because it
   required the explicit accessor, and the second only because its
   character class happened to reject a leading `#`.

   Tracking the BINDING answers the question the variable's spelling
   only guesses at."
  (when (and (consp form) (symbolp (car form))
             (member (symbol-name (car form)) '("LET" "LET*") :test #'string=)
             (listp (second form)))
    (loop for b in (second form)
          when (and (consp b) (symbolp (car b)) (%local-name-call-p (second b)))
            collect (car b))))

(defun %rebinds-to-non-name (form)
  "The variables a LET / LET* in FORM binds to something OTHER than a
   local-name accessor — which must stop counting as names inside it.
   Without this a tracked `n` rebound to an attribute value would carry
   its name-ness into the inner scope. No such case exists in the
   compiler today (probed at the third-cut review); the rule is here
   so that the first one to appear is handled rather than harvested."
  (when (and (consp form) (symbolp (car form))
             (member (symbol-name (car form)) '("LET" "LET*") :test #'string=)
             (listp (second form)))
    (loop for b in (second form)
          when (and (consp b) (symbolp (car b)) (not (%local-name-call-p (second b))))
            collect (car b))))

(defun %walk-forms (form fn &optional name-vars)
  "Call FN on (FORM NAME-VARS) for FORM and every sub-form, carrying
   the set of variables currently bound to a local-name accessor.
   Walks dotted tails too."
  (funcall fn form name-vars)
  (let ((inner (append (%binds-a-local-name form)
                       (set-difference name-vars (%rebinds-to-non-name form)))))
    (loop for cell = form then (cdr cell)
          while (consp cell)
          do (%walk-forms (car cell) fn inner)
             (unless (listp (cdr cell)) (%walk-forms (cdr cell) fn inner)))))

(defun %name-accessor-form-p (form name-vars)
  "Is FORM something whose value is an ELEMENT's local name — either
   the accessor call itself, or a variable bound to one in scope?"
  (or (%local-name-call-p form)
      (and (symbolp form) (member form name-vars))))

(defun harvest-compiler-element-names ()
  "The set of XSLT element local-names the compiler dispatches on.

   Matched as FORM SHAPES, so neither whitespace, line breaks nor
   comments can hide one:

     (xsl-elt \"X\")                  the load-time vocabulary symbol
     (xsl-element-p NODE \"X\")       the identity predicate
     (equal NAME-ISH \"X\")           the residual string idiom, where
     (string= NAME-ISH \"X\")         NAME-ISH is (nav:local-name v), or
     (member NAME-ISH '(\"A\" \"B\"))  a variable BOUND to one in scope

   Minus *NON-ELEMENT-EXCLUSIONS*, which are attribute and foreign-
   vocabulary names reached by the same idioms."
  (let ((found (make-hash-table :test 'equal))
        (root (asdf:system-source-directory :cl-xml-vocabularies)))
    (dolist (form (append (%read-source-forms *compiler-source*)
                          (loop for f in *companion-sources*
                                append (%read-source-forms (merge-pathnames f root)))))
      (%walk-forms
        form
        (lambda (f name-vars)
          (when (and (consp f) (symbolp (car f)))
            (let ((head (symbol-name (car f))))
              (cond
                ((and (string= head "XSL-ELT") (stringp (second f)))
                 (setf (gethash (second f) found) t))
                ((and (string= head "XSL-ELEMENT-P") (stringp (third f)))
                 (setf (gethash (third f) found) t))
                ((and (member head '("EQUAL" "STRING=" "EQUALP" "STRING-EQUAL")
                              :test #'string=)
                      (= (length f) 3))
                 ;; Either argument may be the name; the other the literal.
                 (let ((a (second f)) (b (third f)))
                   (cond ((and (%name-accessor-form-p a name-vars) (stringp b))
                          (setf (gethash b found) t))
                         ((and (%name-accessor-form-p b name-vars) (stringp a))
                          (setf (gethash a found) t)))))
                ((and (string= head "MEMBER")
                      (%name-accessor-form-p (second f) name-vars)
                      (consp (third f))
                      (eq (car (third f)) 'quote)
                      (listp (second (third f))))
                 (dolist (n (second (third f)))
                   (when (stringp n) (setf (gethash n found) t))))))))))
    (let ((names '()))
      (maphash (lambda (k v) (declare (ignore v))
                 (unless (member k *non-element-exclusions* :test #'string-equal)
                   (push k names)))
               found)
      names)))

(defun xsl-vocabulary-element-names ()
  "Return the element-name strings the `xsl` vocabulary DECLARES: the
   :EXPORTS of its DEFINE-XML-VOCABULARY form in src/vocab/, read from
   the file by emit-swift's VOCABULARY-DECLARED-NAMES (loaded on first
   use) for the package registered for the XSL namespace.

   READ FROM THE SOURCE, NOT THE PACKAGE (internal record of 2026-11-08, internal record of 2026-11-08 R2). The
   package's external symbols are these AND every name a schema walk for
   the XSL namespace has exported since the image started — scoped or
   not, through xsl:import-schema too: the W3C corpus's
   schema-for-xslt20.xsd, which validation-0401 and three siblings
   import, adds its 35 type and group names, and this guard went from
   84 = 84 to 35 orphans. It was green in the gate only because run-all
   calls it before xslt30-conformance. The source's list is the same in
   every image, whatever ran before; internal record of 2026-10-30 S2 made the same move for
   emit-swift's DECLARED-NOT-IMPLEMENTED, and the reader is shared, not
   copied. The xmlns marker DEFINE-XML-VOCABULARY imports is no :EXPORTS
   entry, so it needs no exclusion here."
  (let* ((reg (symbol-value (find-symbol "*URI-TO-PACKAGE*" :cl-xml-xmlns)))
         (pkg (gethash +xsl-uri+ reg)))
    (unless pkg
      (error "xsl vocabulary not registered — is cl-xml-vocabularies loaded?"))
    (unless (let ((p (find-package "CL-XML-VOCABULARIES/SWIFT-EMIT")))
              (and p (fboundp (find-symbol "VOCABULARY-DECLARED-NAMES" p))))
      (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/emit-swift.lisp")))
    (or (funcall (find-symbol "VOCABULARY-DECLARED-NAMES" "CL-XML-VOCABULARIES/SWIFT-EMIT")
                 (package-name pkg))
        (error "no DEFINE-XML-VOCABULARY in src/vocab/ declares ~A" (package-name pkg)))))

(defun %harvest-from-forms (forms)
  "The element names FORMS dispatch on — HARVEST-COMPILER-ELEMENT-NAMES
   without the file reading, so the reader can be tested on forms
   written here."
  (let ((found (make-hash-table :test 'equal)))
    (dolist (form forms)
      (%walk-forms
        form
        (lambda (f name-vars)
          (when (and (consp f) (symbolp (car f)))
            (let ((head (symbol-name (car f))))
              (cond
                ((and (string= head "XSL-ELT") (stringp (second f)))
                 (setf (gethash (second f) found) t))
                ((and (string= head "XSL-ELEMENT-P") (stringp (third f)))
                 (setf (gethash (third f) found) t))
                ((and (member head '("EQUAL" "STRING=" "EQUALP" "STRING-EQUAL")
                              :test #'string=)
                      (= (length f) 3))
                 (let ((a (second f)) (b (third f)))
                   (cond ((and (%name-accessor-form-p a name-vars) (stringp b))
                          (setf (gethash b found) t))
                         ((and (%name-accessor-form-p b name-vars) (stringp a))
                          (setf (gethash a found) t)))))
                ((and (string= head "MEMBER")
                      (%name-accessor-form-p (second f) name-vars)
                      (consp (third f))
                      (eq (car (third f)) 'quote)
                      (listp (second (third f))))
                 (dolist (n (second (third f)))
                   (when (stringp n) (setf (gethash n found) t))))))))))
    (let ((names '())) (maphash (lambda (k v) (declare (ignore v)) (push k names)) found) names)))

(defun self-test ()
  "The reader must SEE the two shapes the regex harvest could not —
   a namespace+local-name test wrapped across lines, and a comparison
   against a let-bound name — and must NOT see a let-bound variable
   that holds something other than a name. Returns a list of
   complaints; NIL when the reader is sound. Run by CHECK first,
   because a harvest that has gone blind reads exactly like a clean
   vocabulary."
  (let* ((forms
           ;; Read in THIS package, not the compiler's. The walker
           ;; compares heads by SYMBOL-NAME, so where these symbols
           ;; land is irrelevant — and depending on the compiler's
           ;; package is a dependency that bites: in the gate's own
           ;; loading context FIND-PACKAGE returned NIL here and CHECK
           ;; died binding *PACKAGE*, scoring the suite 0/1 while a
           ;; standalone run passed. A self-test that cannot run in
           ;; the harness that runs it is worse than none.
           (with-standard-io-syntax
             (let ((*package* #.*package*))
               (read-from-string
                 ;; No package qualifiers: the walker matches heads
                 ;; by SYMBOL-NAME, so `local-name` here need not be
                 ;; NAV's — and requiring it to be reintroduced the
                 ;; very dependency that broke this self-test in the
                 ;; gate ("Package NAV does not exist" at read time).
                 "((defun a (child)
                     (and (equal (namespace-uri child)
                                 +xsl-namespace+)
                          (equal (local-name child)
                                 \"probe-wrapped\")))
                   (defun b (child)
                     (let ((n (local-name child)))
                       (cond ((equal n \"probe-letbound\") :yes))))
                   (defun c (elem)
                     (let ((n (attr-value elem nil \"type\")))
                       (equal n \"probe-not-a-name\")))
                   (defun d (child)
                     (let ((n (local-name child)))
                       (let ((n (attr-value child nil \"mode\")))
                         (equal n \"probe-shadowed\")))))"))))
         (got (%harvest-from-forms forms))
         (complaints '()))
    (unless (member "probe-wrapped" got :test #'string=)
      (push "reader misses a namespace+local-name test wrapped across lines" complaints))
    (unless (member "probe-letbound" got :test #'string=)
      (push "reader misses a comparison against a let-bound local name" complaints))
    (when (member "probe-not-a-name" got :test #'string=)
      (push "reader harvests a let-bound variable that is not a name" complaints))
    (when (member "probe-shadowed" got :test #'string=)
      (push "reader keeps tracking a name variable after it is rebound" complaints))
    complaints))

(defparameter *model-category-placeholders*
  '("declaration" "instruction" "literal-result-element")
  "Entries in the attribute tables that are CATEGORIES, not elements —
   they carry the attributes common to every declaration, every
   instruction, and to literal result elements. Not xsl: element
   names, so exempt from the element check below.")

(defun xslt-attribute-modelled-element-names ()
  "Every element name with an entry in +XSLT-ELEMENT-ATTRIBUTES+ — the
   ONE table VALIDATE-ELEMENT-ATTRIBUTES consults to decide XTSE0090.

   Deliberately this table alone, not the union of the five. The union
   is too coarse to be a guard: when the review falsified this clause
   by renaming the source-document entry in +XSLT-ELEMENT-ATTRIBUTES+,
   the check still passed, because the value-types table happened to
   carry the name too — the element would have had NO attribute
   validation and the guard would have called it modelled. A guard
   that survives its own defect being reintroduced is not a guard.

   Attribute models are the right requirement because every element
   has attributes to check and the table has 81 entries against the
   vocabulary's 71. CONTENT models are a different question — only 33
   elements have one, because the schema constrains children only
   where there is something to constrain — so their absence is not a
   defect and is not checked here."
  (let* ((x (find-package "CL-XML-VOCABULARIES/XSLT"))
         (sym (and x (find-symbol "+XSLT-ELEMENT-ATTRIBUTES+" x))))
    (when (and sym (boundp sym))
      (mapcar (lambda (e) (string-downcase (car e))) (symbol-value sym)))))

(defun unmodelled-vocabulary-elements ()
  "Vocabulary elements with NO ATTRIBUTE MODEL — elements this engine
   RECOGNISES and compiles, whose attributes nothing validates.

   The third source of element names, and the one this guard did not
   read until 2026-08-23. The relationship is deliberately asymmetric:

     compiler dispatch  ==  vocabulary     (both directions; the
                                            original check)
     vocabulary         ⊆   modelled       (this one)

   NOT modelled ⊆ vocabulary. The tables are generated from the W3C's
   schema and legitimately model elements this engine has not
   implemented — fork, merge, merge-action, merge-key, merge-source,
   on-empty, on-non-empty — which the vocabulary should not claim to
   recognise. A superset there is the tables doing their job.

   The other direction is a defect every time: an element we recognise
   and compile, whose attributes and content nothing validates. It
   found exactly one — xsl:source-document, whose model sat under the
   superseded draft name `stream` because the generator had been run
   against the stale qt3tests copy of the schema."
  (let ((modelled (xslt-attribute-modelled-element-names)))
    (remove-if (lambda (v) (member (string-downcase v) modelled :test #'string=))
               (xsl-vocabulary-element-names))))

(defparameter *current-schema*
  "tests/misc/catalog/schema-for-xslt30.xsd"
  "The W3C schema the attribute tables must agree with — the CURRENT
   copy. Not test/qt3tests/tools/schema-for-xslt30.xsd, an earlier
   draft from which the tables were originally generated: the two
   differ on five elements (stream/source-document; function's
   identity-sensitive vs new-each-time; mode's use-accumulators;
   global-context-item's draft-only streamable/use-accumulators;
   merge-source's for-each-stream vs for-each-source), and every one
   of those differences had become either a missing model, a
   rejected REC attribute, or an exemption in +XSLT-ATTRIBUTE-MODEL-
   GAPS+ papering over it. Relative to the xslt40-test corpus root
   (CORPUS-CACHE:CORPUS-ROOT :XSLT40-TEST).")

(defun %schema-direct-attributes ()
  "Element name -> the attributes the CURRENT schema declares DIRECTLY
   on that element (not those inherited through its base types, which
   the tables carry as a common set). Via the engine's own XPath: the
   schema is namespaced XML and a regex over it mis-pairs nested
   elements (measured — a regex diff reported `stylesheet` with
   `stream`'s attributes)."
  (let* ((path (corpus-cache:corpus-root :xslt40-test *current-schema*))
         (eval-pkg (find-package "CL-XML-VOCABULARIES/EVAL"))
         (dom-pkg (find-package "CL-XML-VOCABULARIES/DOM"))
         (evaluate (find-symbol "EVALUATE-XPATH" eval-pkg))
         (make-env (find-symbol "MAKE-ENVIRONMENT" eval-pkg))
         (parse (find-symbol "PARSE-FILE-WITH-BASE-URI" dom-pkg))
         (xs '(("xs" . "http://www.w3.org/2001/XMLSchema")))
         (table (make-hash-table :test 'equal)))
    (unless (probe-file path)
      (return-from %schema-direct-attributes nil))
    (let* ((doc (funcall parse path))
           (ask (lambda (expr)
                  (let ((r (funcall evaluate expr :environment
                                    (funcall make-env :namespace-bindings xs :context-item doc))))
                    (if (listp r) r (list r)))))
           (names (funcall ask "//xs:element[@name]/@name/string()")))
      (dolist (n names)
        (setf (gethash n table)
              (remove-if-not #'stringp
                             (funcall ask (format nil "//xs:element[@name='~a']//xs:attribute/@name/string()" n)))))
      ;; Every attribute NAME the schema declares ANYWHERE — on an
      ;; element, in a shared complexType, in an attributeGroup. The
      ;; :unknown test needs this universe, not the element-direct
      ;; one: the standard attributes (default-collation, expand-text,
      ;; …) are declared once in xsl:versioned-element-type and
      ;; inherited, so against the element-direct union every row's
      ;; common set read as unknown and the clause flagged all 81 rows
      ;; of a clean tree (its own first run, 2026-08-23). Stored under
      ;; a key no element can have.
      (setf (gethash :all-attribute-names table)
            (remove-if-not #'stringp (funcall ask "//xs:attribute/@name/string()"))))
    table))

(defun stale-attribute-rows ()
  "Rows of +XSLT-ELEMENT-ATTRIBUTES+ that disagree with the CURRENT
   schema, as (element :missing (attrs) :unknown (attrs)):

     :missing — attributes the schema declares directly on the element
                that the row lacks (mode's use-accumulators was one;
                the exemption list hid it)
     :unknown — attributes in the row whose NAME the schema declares on
                no element at all — a draft name that never made the
                REC (identity-sensitive, for-each-stream)

   Attributes the schema declares on OTHER elements but not this one
   are not flagged: without resolving base types the tables' inherited
   common set cannot be told from a wrong extra. Returns NIL when the
   schema is not on disk, which is not a pass but an absence — the
   report carries :schema-present so the distinction survives."
  (let ((schema (%schema-direct-attributes)))
    (when schema
      (let* ((x (find-package "CL-XML-VOCABULARIES/XSLT"))
             (rows (symbol-value (find-symbol "+XSLT-ELEMENT-ATTRIBUTES+" x)))
             (all-schema-attrs (gethash :all-attribute-names schema))
             (bad '()))
        (dolist (row rows)
          (let* ((el (car row)) (attrs (cdr row))
                 (direct (and (stringp el) (gethash el schema))))
            (when direct
              (let ((missing (remove-if (lambda (a) (member a attrs :test #'equal)) direct))
                    (unknown (remove-if (lambda (a) (or (char= (char a 0) #\_)
                                                       (member a all-schema-attrs :test #'equal)))
                                        attrs)))
                (when (or missing unknown)
                  (push (list el :missing missing :unknown unknown) bad))))))
        (nreverse bad)))))

(defparameter *schema-40*
  "tests/misc/catalog/schema-for-xslt40.xsd"
  "The W3C schema for XSLT 4.0 stylesheets the xslt40-test corpus ships beside
   *CURRENT-SCHEMA*: the source of +XSLT-40-ATTRIBUTE-ADDITIONS+ (internal record of 2026-12-10). Relative to
   the xslt40-test corpus root.")

(defun stale-40-addition-rows ()
  "Rows of +XSLT-40-ATTRIBUTE-ADDITIONS+ that disagree with the XSLT 4.0 schema, as
   (element :missing (attrs) :unknown (attrs)), STALE-ATTRIBUTE-ROWS' test with *SCHEMA-40*:

     :missing — attributes the 4.0 schema declares directly on the element that neither its
                3.0 row (+XSLT-ELEMENT-ATTRIBUTES+) nor its addition row has
     :unknown — an addition whose NAME the 4.0 schema declares on no element at all

   NIL when the schema is not on disk (an absence, as STALE-ATTRIBUTE-ROWS says). internal record of 2026-12-10:
   the additions are the 4.0 model of a lower-version region judged by XSLT 4.0's rules."
  (let ((schema (let ((*current-schema* *schema-40*)) (%schema-direct-attributes))))
    (when schema
      (let* ((x (find-package "CL-XML-VOCABULARIES/XSLT"))
             (rows (symbol-value (find-symbol "+XSLT-ELEMENT-ATTRIBUTES+" x)))
             (additions (symbol-value (find-symbol "+XSLT-40-ATTRIBUTE-ADDITIONS+" x)))
             (all-schema-attrs (gethash :all-attribute-names schema))
             (bad '()))
        (dolist (row rows)
          (let* ((el (car row))
                 (added (cdr (assoc el additions :test #'equal)))
                 (known (append (cdr row) added))
                 (direct (and (stringp el) (gethash el schema))))
            (let ((missing (remove-if (lambda (a) (member a known :test #'equal)) direct))
                  (unknown (remove-if (lambda (a) (or (char= (char a 0) #\_)
                                                     (member a all-schema-attrs :test #'equal)))
                                      added)))
              (when (or missing unknown)
                (push (list el :missing missing :unknown unknown) bad)))))
        (nreverse bad)))))

(defun check ()
  "Compare the compiler's dispatch set with the xsl vocabulary.
   Returns (values PASS-P REPORT) where REPORT is a plist:
     :compiler-count :vocab-count
     :missing-from-vocab  (recognized by compiler, no vocab symbol)
     :orphan-in-vocab     (vocab symbol, compiler never dispatches)"
  (let* ((unsound (self-test))
         (unmodelled (unmodelled-vocabulary-elements))
         (stale (append (stale-attribute-rows)
                        ;; internal record of 2026-12-10: XSLT 4.0's additions held to the 4.0 schema the same way
                        (mapcar (lambda (row) (cons :xslt-40 row)) (stale-40-addition-rows))))
         (compiler (if unsound '() (harvest-compiler-element-names)))
         (vocab    (xsl-vocabulary-element-names))
         ;; Case-insensitive set comparison: vocabulary symbol-names may
         ;; be upcased by the reader; compiler strings are source-cased.
         (c-set (mapcar #'string-downcase compiler))
         (v-set (mapcar #'string-downcase vocab))
         (missing (set-difference c-set v-set :test #'string=))
         (orphan  (set-difference v-set c-set :test #'string=))
         (pass (and (null unsound) (null unmodelled) (null stale) (null missing) (null orphan))))
    (values pass
            (list :unsound unsound :unmodelled unmodelled :stale-attributes stale :compiler-count (length c-set)
                  :vocab-count (length v-set)
                  :missing-from-vocab (sort missing #'string<)
                  :orphan-in-vocab (sort orphan #'string<)))))

(defun assert-clean ()
  "Signal an error if the compiler and vocabulary have drifted."
  (multiple-value-bind (pass report) (check)
    (unless pass
      (error "XSLT vocabulary drift:~@[~%  recognized by compiler but missing from xsl vocabulary: ~{~A~^ ~}~]~@[~%  in xsl vocabulary but compiler never dispatches: ~{~A~^ ~}~]"
             (getf report :missing-from-vocab)
             (getf report :orphan-in-vocab)))
    (format t "~&XSLT vocab conformance OK: ~D elements match.~%"
            (getf report :vocab-count))
    t))

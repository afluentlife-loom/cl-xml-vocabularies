;;;; sax-strictness-tests.lisp — phase-3.5 facet validation at the
;;;; SAX boundary.
;;;;
;;;; Phase 3 (commit 6d01bb1) shipped string→native-CL parsing at
;;;; sax:end-element via *xs-builtin-parsers*. Phase 3.5 (this
;;;; suite) extends it with facet validation: when an element's
;;;; declared simple type carries facets (xs:integer + Year's
;;;; minInclusive=-3000 / maxInclusive=3000, etc.), out-of-range
;;;; values raise an XSD validation error at parse time rather than
;;;; passing through silently.
;;;;
;;;; The validator is compiled lazily (per type, on first use) and
;;;; cached on the xsd-vocab-type struct so subsequent elements
;;;; pay only the closure-call cost.

(in-package #:cl-xml-vocabularies/xsd-test)

(defun test-sax-strictness-passes-in-range ()
  (format t "~%=== SAX strictness: in-range value passes ===~%")
  ;; Setup: clear registry, walk schema once.
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-file
    (asdf:system-relative-pathname "cl-xml-vocabularies" "data/test-schemas/library.xsd"))
  ;; Parse a doc whose published value (1985) is well within Year's
  ;; minInclusive=-3000 / maxInclusive=3000 range.
  (let* ((doc-path (namestring (merge-pathnames "sax-strict-good.xml" (uiop:temporary-directory))))
         (_ (with-open-file (s doc-path :direction :output
                                        :if-exists :supersede)
              (write-string "<?xml version='1.0'?>
<library xmlns='http://example.org/library' xmlns:dc='http://purl.org/dc/elements/1.1/'>
  <book isbn='9' status='active' id='b1' recorded='2024-09-15T10:30:00Z'>
    <dc:title>Test</dc:title>
    <published>1985</published>
  </book>
</library>" s)))
         (tree (xsd:parse-to-symbol-tree doc-path))
         (book (find-if (lambda (c) (and (consp c) (symbolp (first c))
                                         (string= (symbol-name (first c)) "book")))
                        (cddr tree)))
         (pub (find-if (lambda (c) (and (consp c) (symbolp (first c))
                                        (string= (symbol-name (first c)) "published")))
                       (cddr book))))
    (declare (ignore _))
    (check "in-range Year value parses to integer" (third pub) 1985)))

(defun test-sax-strictness-rejects-out-of-range ()
  (format t "~%=== SAX strictness: out-of-range value rejected ===~%")
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-file
    (asdf:system-relative-pathname "cl-xml-vocabularies" "data/test-schemas/library.xsd"))
  ;; published=99999 is well above Year's maxInclusive=3000.
  (let ((doc-path (namestring (merge-pathnames "sax-strict-bad.xml" (uiop:temporary-directory)))))
    (with-open-file (s doc-path :direction :output :if-exists :supersede)
      (write-string "<?xml version='1.0'?>
<library xmlns='http://example.org/library' xmlns:dc='http://purl.org/dc/elements/1.1/'>
  <book isbn='9' status='active' id='b1' recorded='2024-09-15T10:30:00Z'>
    <dc:title>Test</dc:title>
    <published>99999</published>
  </book>
</library>" s))
    (let ((raised nil))
      (handler-case (xsd:parse-to-symbol-tree doc-path)
        (xsd:xsd-sax-validation-error () (setf raised t))
        (error (c) (format t "  unexpected: ~A~%" c)))
      (check "out-of-range Year (99999) raises xsd-sax-validation-error"
             raised t))))

(defun test-sax-strictness-rejects-negative-out-of-range ()
  (format t "~%=== SAX strictness: negative out-of-range value rejected ===~%")
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-file
    (asdf:system-relative-pathname "cl-xml-vocabularies" "data/test-schemas/library.xsd"))
  ;; published=-9999 is below Year's minInclusive=-3000.
  (let ((doc-path (namestring (merge-pathnames "sax-strict-bad-neg.xml" (uiop:temporary-directory)))))
    (with-open-file (s doc-path :direction :output :if-exists :supersede)
      (write-string "<?xml version='1.0'?>
<library xmlns='http://example.org/library' xmlns:dc='http://purl.org/dc/elements/1.1/'>
  <book isbn='9' status='active' id='b1' recorded='2024-09-15T10:30:00Z'>
    <dc:title>Test</dc:title>
    <published>-9999</published>
  </book>
</library>" s))
    (let ((raised nil))
      (handler-case (xsd:parse-to-symbol-tree doc-path)
        (xsd:xsd-sax-validation-error () (setf raised t))
        (error (c) (format t "  unexpected: ~A~%" c)))
      (check "out-of-range Year (-9999) raises xsd-sax-validation-error"
             raised t))))

;;; ===================================================================
;;; Step C bite 2 — chain through user-defined intermediate types
;;; ===================================================================
;;;
;;; Schema: data/test-schemas/intermediate-chain.xsd defines
;;;   ModernYear → LooseYear → xs:integer
;;; ModernYear declares min-inclusive=1900, no max-inclusive.
;;; LooseYear declares min-inclusive=-3000, max-inclusive=3000.
;;;
;;; The interesting test value is 5000: passes ModernYear's own
;;; facets (≥1900 ✓), but fails LooseYear's max-inclusive=3000
;;; (inherited via the base chain). Only reachable when validation
;;; chases user-defined intermediates to apply their facets too;
;;; before this bite the validator stopped at xs: builtins, so 5000
;;; would have passed silently.

(defun chain-test-setup-and-parse (year-value)
  "Walk the chain schema, write a doc with <year> set to YEAR-VALUE,
   and return the symbol tree (or signal whatever the parse signals).
   Returns (values tree nil) on success or NIL signal-condition on
   validation error."
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-file
    (asdf:system-relative-pathname "cl-xml-vocabularies" "data/test-schemas/intermediate-chain.xsd"))
  (let ((doc-path (namestring (merge-pathnames "sax-strict-chain.xml" (uiop:temporary-directory)))))
    (with-open-file (s doc-path :direction :output :if-exists :supersede)
      (format s "<?xml version='1.0'?>~%~
                 <year xmlns='http://example.org/chain'>~A</year>~%"
              year-value))
    (xsd:parse-to-symbol-tree doc-path)))

(defun test-sax-chain-passes-in-range-at-all-levels ()
  (format t "~%=== chain: in-range at every level passes ===~%")
  ;; 2025 satisfies ModernYear (≥1900) AND LooseYear (≤3000) AND
  ;; xs:integer (any signed integer).
  (let ((tree (chain-test-setup-and-parse 2025)))
    (check "in-range chain value parses to integer" (third tree) 2025)))

(defun test-sax-chain-rejects-immediate-facet-violation ()
  (format t "~%=== chain: ModernYear's own min-inclusive caught ===~%")
  ;; 1850 fails ModernYear's min-inclusive=1900 (immediate level).
  ;; This is the "single-level" case — would have worked before
  ;; this bite; checks we didn't regress it.
  (let ((raised nil))
    (handler-case (chain-test-setup-and-parse 1850)
      (xsd:xsd-sax-validation-error () (setf raised t))
      (error (c) (format t "  unexpected: ~A~%" c)))
    (check "1850 violates ModernYear's min-inclusive" raised t)))

(defun test-sax-chain-rejects-inherited-facet-violation ()
  (format t "~%=== chain: LooseYear's INHERITED max-inclusive caught ===~%")
  ;; 5000 passes ModernYear's facets (≥1900 only — no max-inclusive
  ;; declared at this level), but fails LooseYear's max-inclusive=3000.
  ;; This is the new capability — pre-bite, validation stopped at
  ;; xs: builtins and 5000 passed silently. Post-bite, the chain walk
  ;; reaches LooseYear's facets and rejects.
  (let ((raised nil))
    (handler-case (chain-test-setup-and-parse 5000)
      (xsd:xsd-sax-validation-error () (setf raised t))
      (error (c) (format t "  unexpected: ~A~%" c)))
    (check "5000 violates LooseYear's INHERITED max-inclusive" raised t)))

(defun test-sax-chain-receiver-type-name-is-element-type ()
  (format t "~%=== chain: receiver sees element-declared type name ===~%")
  ;; When 5000 fails on the LooseYear-inherited facet, the receiver-
  ;; visible type-name is the element-declared type (ModernYear), not
  ;; the type that declared the violated facet. Receivers are oriented
  ;; to "your <year> field of type ModernYear is bad", not "an
  ;; inherited facet on LooseYear was violated" — the latter is
  ;; engine-internal.
  (let ((c (handler-case (chain-test-setup-and-parse 5000)
             (xsd:xsd-sax-validation-error (c) c))))
    (check "type-name is element-declared ModernYear"
           (xsd:sax-validation-error-type-name c) "ModernYear")
    (check "kind is :max-inclusive"
           (xsd:sax-validation-error-kind c) :max-inclusive)
    (check "limit is the inherited bound \"3000\""
           (xsd:sax-validation-error-limit c) "3000")))

;;; ===================================================================
;;; Step C bite 3 (sub-arc 1) — three-path lookup unification
;;; ===================================================================
;;;
;;; A user-defined simpleType, after walking + first build, is
;;; reachable as the SAME canonical xsd-atomic-type instance via
;;; three independent paths:
;;;
;;;   (1) String-key vocab-side: vocab.simple-types[name] →
;;;       ensure-vocab-atomic-type → atomic-type
;;;   (2) QName-key registry-side: find-type on the per-vocab registry
;;;   (3) Symbol-key (compiler-friendly): (get sym 'xsd-type)
;;;
;;; All three return EQ. The ensure call is implicit on path (1)
;;; (it triggers the build), explicit on (2)/(3) (they read the
;;; already-built result). The test triggers (1) first to drive the
;;; build, then asserts the other two paths see the same object.
;;;
;;; Also pins the latent qname-namespace fix: pre-bite, vocab-built
;;; types had QName-namespace = NIL. Now the namespace component is
;;; the vocab's URI, which is what makes registry lookup by QName
;;; meaningful.

(defun test-sax-three-path-lookup-returns-eq ()
  (format t "~%=== three-path lookup: vocab / registry / symbol all EQ ===~%")
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-file
    (asdf:system-relative-pathname "cl-xml-vocabularies" "data/test-schemas/intermediate-chain.xsd"))
  (let* ((vocab (xsd:find-vocabulary "http://example.org/chain"))
         ;; Path (1): drive the build by ensuring the atomic-type
         ;; via the vocab-type's string key.
         (vt (gethash "ModernYear"
                      (xsd:xsd-vocabulary-simple-types vocab)))
         (atom-via-vocab (xsd:ensure-vocab-atomic-type vt vocab))
         ;; Path (2): canonical find-type on the per-vocab registry,
         ;; using the proper namespaced QName.
         (qname (xsd:make-qname "http://example.org/chain" "ModernYear"))
         (atom-via-registry (xsd:find-type
                              (xsd:xsd-vocabulary-registry vocab)
                              qname))
         ;; Path (3): the interned namespace symbol's xsd-type
         ;; property. The symbol is the one process-simple-type
         ;; interned at walk time.
         (sym (xsd:xsd-vocab-type-symbol vt))
         (atom-via-symbol (xsd:find-type-by-symbol sym)))
    (check "vocab path returns an xsd-atomic-type"
           (typep atom-via-vocab 'xsd:xsd-atomic-type) t)
    (check "registry path returns same EQ object"
           (eq atom-via-registry atom-via-vocab) t)
    (check "symbol path returns same EQ object"
           (eq atom-via-symbol atom-via-vocab) t)
    ;; Pin the qname-namespace fix.
    (check "atomic-type's qname-namespace is the vocab URI"
           (xsd:qname-namespace (xsd:xsd-type-qname atom-via-vocab))
           "http://example.org/chain")
    (check "atomic-type's qname-local is the type name"
           (xsd:qname-local (xsd:xsd-type-qname atom-via-vocab))
           "ModernYear")
    ;; Per-vocab registry's parent is *builtin-registry*, so xs:
    ;; types resolve through fall-through. Demonstrates that the
    ;; per-vocab registry composes with the canonical machinery.
    (let ((xs-int (xsd:find-type
                    (xsd:xsd-vocabulary-registry vocab)
                    (xsd:make-qname "http://www.w3.org/2001/XMLSchema"
                                    "integer"))))
      (check "per-vocab registry falls through to *builtin-registry*"
             (and xs-int (typep xs-int 'xsd:xsd-atomic-type)) t))))

;;; ===================================================================
;;; Step C bite 4 (sub-arc 3) — list + union variety canonical types
;;; ===================================================================
;;;
;;; Bite 3 introduced canonical-type building for :simple-atomic
;;; types only; lists and unions fell off the canonical-model path
;;; entirely. Bite 4 generalises: any of the three simple-type
;;; varieties (atomic / list / union) builds its proper xsd-type
;;; subclass (xsd-atomic-type / xsd-list-type / xsd-union-type),
;;; registers into the per-vocab registry, and binds to the
;;; interned namespace symbol.
;;;
;;; Schema: data/test-schemas/list-and-union.xsd defines
;;;   Years      — xs:list of xs:integer
;;;   Identifier — xs:union of xs:positiveInteger + xs:string

(defun listunion-test-walk ()
  "Common setup: clear registry, walk the list-and-union schema,
   return the vocabulary."
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-file
    (asdf:system-relative-pathname "cl-xml-vocabularies" "data/test-schemas/list-and-union.xsd"))
  (xsd:find-vocabulary "http://example.org/listunion"))

(defun test-sax-list-type-is-built-canonical ()
  (format t "~%=== list type: builds canonical xsd-list-type ===~%")
  (let* ((vocab (listunion-test-walk))
         (vt (gethash "Years"
                      (xsd:xsd-vocabulary-simple-types vocab)))
         (canonical (xsd:ensure-vocab-canonical-type vt vocab)))
    (check "Years vocab-type exists" (not (null vt)) t)
    (check "Years variety is :simple-list"
           (xsd:xsd-vocab-type-variety vt) :simple-list)
    (check "canonical type is an xsd-list-type"
           (typep canonical 'xsd:xsd-list-type) t)
    (check "list-type's item-type is xs:integer"
           (xsd:qname-local
             (xsd:xsd-type-qname (xsd:xsd-list-type-item-type canonical)))
           "integer")))

(defun test-sax-union-type-is-built-canonical ()
  (format t "~%=== union type: builds canonical xsd-union-type ===~%")
  (let* ((vocab (listunion-test-walk))
         (vt (gethash "Identifier"
                      (xsd:xsd-vocabulary-simple-types vocab)))
         (canonical (xsd:ensure-vocab-canonical-type vt vocab)))
    (check "Identifier vocab-type exists" (not (null vt)) t)
    (check "Identifier variety is :simple-union"
           (xsd:xsd-vocab-type-variety vt) :simple-union)
    (check "canonical type is an xsd-union-type"
           (typep canonical 'xsd:xsd-union-type) t)
    (check "union has two member types"
           (length (xsd:xsd-union-type-member-types canonical)) 2)
    (check "first member is xs:positiveInteger"
           (xsd:qname-local
             (xsd:xsd-type-qname
               (first (xsd:xsd-union-type-member-types canonical))))
           "positiveInteger")
    (check "second member is xs:string"
           (xsd:qname-local
             (xsd:xsd-type-qname
               (second (xsd:xsd-union-type-member-types canonical))))
           "string")))

(defun test-sax-list-three-path-eq ()
  (format t "~%=== list type: three-path EQ across vocab/registry/symbol ===~%")
  (let* ((vocab (listunion-test-walk))
         (vt (gethash "Years"
                      (xsd:xsd-vocabulary-simple-types vocab)))
         (via-vocab (xsd:ensure-vocab-canonical-type vt vocab))
         (via-registry (xsd:find-type
                         (xsd:xsd-vocabulary-registry vocab)
                         (xsd:make-qname "http://example.org/listunion"
                                         "Years")))
         (via-symbol (xsd:find-type-by-symbol
                       (xsd:xsd-vocab-type-symbol vt))))
    (check "registry path returns same EQ list-type"
           (eq via-registry via-vocab) t)
    (check "symbol path returns same EQ list-type"
           (eq via-symbol via-vocab) t)))

(defun test-sax-union-three-path-eq ()
  (format t "~%=== union type: three-path EQ across vocab/registry/symbol ===~%")
  (let* ((vocab (listunion-test-walk))
         (vt (gethash "Identifier"
                      (xsd:xsd-vocabulary-simple-types vocab)))
         (via-vocab (xsd:ensure-vocab-canonical-type vt vocab))
         (via-registry (xsd:find-type
                         (xsd:xsd-vocabulary-registry vocab)
                         (xsd:make-qname "http://example.org/listunion"
                                         "Identifier")))
         (via-symbol (xsd:find-type-by-symbol
                       (xsd:xsd-vocab-type-symbol vt))))
    (check "registry path returns same EQ union-type"
           (eq via-registry via-vocab) t)
    (check "symbol path returns same EQ union-type"
           (eq via-symbol via-vocab) t)))

;;; ===================================================================
;;; Step C bite 5 (sub-arc 3 cont.) — complex types: shape + attributes
;;; ===================================================================
;;;
;;; Bite 4 generalised the canonical-type machinery to all three
;;; simple-type varieties; bite 5 adds :complex variety building.
;;; Scope of THIS bite: shape detection (content-type keyword),
;;; attribute-use parsing, base-type resolution. Content-model
;;; parsing (xs:sequence / xs:choice / xs:all + element decls +
;;; nested particles) is filed for the next bite — substantial
;;; enough to warrant its own discipline cycle.
;;;
;;; Test fixture: library.xsd's `Author` complex type — top-level,
;;; element-only content, one xs:attribute (`role`).

(defun complex-test-walk ()
  "Common setup: clear registry, walk library.xsd, return the
   library vocabulary."
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-file
    (asdf:system-relative-pathname "cl-xml-vocabularies" "data/test-schemas/library.xsd"))
  (xsd:find-vocabulary "http://example.org/library"))

(defun test-sax-complex-type-builds-canonical ()
  (format t "~%=== complex type: builds canonical xsd-complex-type ===~%")
  (let* ((vocab (complex-test-walk))
         (vt (gethash "Author"
                      (xsd:xsd-vocabulary-complex-types vocab)))
         (canonical (xsd:ensure-vocab-canonical-type vt vocab)))
    (check "Author vocab-type exists" (not (null vt)) t)
    (check "Author variety is :complex"
           (xsd:xsd-vocab-type-variety vt) :complex)
    (check "canonical type is an xsd-complex-type"
           (typep canonical 'xsd:xsd-complex-type) t)
    (check "content-type is :element-only (has xs:sequence)"
           (xsd:xsd-complex-type-content-type canonical) :element-only)
    ;; Bite 6 (sub-arc 3 cont.) populates content-model. The
    ;; pre-bite NIL pin has been replaced by a content-model
    ;; structure check; full content-model tests below.
    (check "content-model is now an xsd-particle (bite 6)"
           (typep (xsd:xsd-complex-type-content-model canonical)
                  'xsd:xsd-particle) t)
    (check "derivation-method defaults to :extension"
           (xsd:xsd-complex-type-derivation-method canonical) :extension)
    (check "base defaults to xs:anyType"
           (xsd:qname-local
             (xsd:xsd-type-qname
               (xsd:xsd-type-base canonical)))
           "anyType")))

(defun test-sax-complex-type-attribute-uses ()
  (format t "~%=== complex type: attribute-uses populated ===~%")
  (let* ((vocab (complex-test-walk))
         (vt (gethash "Author"
                      (xsd:xsd-vocabulary-complex-types vocab)))
         (canonical (xsd:ensure-vocab-canonical-type vt vocab))
         (uses (xsd:xsd-complex-type-attribute-uses canonical)))
    (check "Author has one attribute-use" (length uses) 1)
    (let* ((use (first uses))
           (decl (xsd:attribute-use-decl use)))
      (check "attribute is xsd-attribute-use"
             (typep use 'xsd:xsd-attribute-use) t)
      (check "underlying decl is xsd-attribute-decl"
             (typep decl 'xsd:xsd-attribute-decl) t)
      (check "attribute name is \"role\""
             (xsd:qname-local (xsd:attribute-decl-qname decl))
             "role")
      (check "attribute is not required (no use=\"required\")"
             (xsd:attribute-use-required-p use) nil)
      (check "attribute type resolved to xs:string"
             (xsd:qname-local
               (xsd:xsd-type-qname (xsd:attribute-decl-type decl)))
             "string"))))

(defun test-sax-complex-type-three-path-eq ()
  (format t "~%=== complex type: three-path EQ across vocab/registry/symbol ===~%")
  (let* ((vocab (complex-test-walk))
         (vt (gethash "Author"
                      (xsd:xsd-vocabulary-complex-types vocab)))
         (via-vocab (xsd:ensure-vocab-canonical-type vt vocab))
         (via-registry (xsd:find-type
                         (xsd:xsd-vocabulary-registry vocab)
                         (xsd:make-qname "http://example.org/library"
                                         "Author")))
         (via-symbol (xsd:find-type-by-symbol
                       (xsd:xsd-vocab-type-symbol vt))))
    (check "registry path returns same EQ complex-type"
           (eq via-registry via-vocab) t)
    (check "symbol path returns same EQ complex-type"
           (eq via-symbol via-vocab) t)))

;;; ===================================================================
;;; Step C bite 6 (sub-arc 3 cont.) — content-model parsing
;;; ===================================================================
;;;
;;; Bite 5 left content-model as NIL with full attribute-uses.
;;; Bite 6 closes the content-model gap: xs:sequence / xs:choice /
;;; xs:all become xsd-model-group wrapped in xsd-particle, with
;;; xs:element children becoming xsd-element-decl particles.
;;; Tests against library.xsd's Author (sequence with two element
;;; children, the second carrying minOccurs=0).

(defun test-sax-content-model-particle-shape ()
  (format t "~%=== content-model: top-level particle wraps model-group ===~%")
  (let* ((vocab (complex-test-walk))
         (vt (gethash "Author"
                      (xsd:xsd-vocabulary-complex-types vocab)))
         (canonical (xsd:ensure-vocab-canonical-type vt vocab))
         (particle (xsd:xsd-complex-type-content-model canonical)))
    (check "content-model is xsd-particle"
           (typep particle 'xsd:xsd-particle) t)
    (check "particle wraps an xsd-model-group"
           (typep (xsd:particle-term particle) 'xsd:xsd-model-group) t)
    (check "top-level particle min-occurs defaults to 1"
           (xsd:particle-min-occurs particle) 1)
    (check "top-level particle max-occurs defaults to 1"
           (xsd:particle-max-occurs particle) 1)))

(defun test-sax-content-model-compositor-and-children ()
  (format t "~%=== content-model: sequence compositor, two element particles ===~%")
  (let* ((vocab (complex-test-walk))
         (vt (gethash "Author"
                      (xsd:xsd-vocabulary-complex-types vocab)))
         (canonical (xsd:ensure-vocab-canonical-type vt vocab))
         (particle (xsd:xsd-complex-type-content-model canonical))
         (group (xsd:particle-term particle)))
    (check "compositor is :sequence"
           (xsd:model-group-compositor group) :sequence)
    (check "model-group has two particles"
           (length (xsd:model-group-particles group)) 2)
    (let* ((particles (xsd:model-group-particles group))
           (name-p (first particles))
           (bio-p  (second particles)))
      (check "first particle wraps an xsd-element-decl"
             (typep (xsd:particle-term name-p) 'xsd:xsd-element-decl) t)
      (check "first element's local-name is \"name\""
             (xsd:qname-local
               (xsd:element-decl-qname (xsd:particle-term name-p)))
             "name")
      (check "first element's type is xs:string"
             (xsd:qname-local
               (xsd:xsd-type-qname
                 (xsd:element-decl-type (xsd:particle-term name-p))))
             "string")
      ;; biography has minOccurs="0" — the optional element case.
      (check "second element's local-name is \"biography\""
             (xsd:qname-local
               (xsd:element-decl-qname (xsd:particle-term bio-p)))
             "biography")
      (check "biography's min-occurs is 0 (optional)"
             (xsd:particle-min-occurs bio-p) 0)
      (check "biography's max-occurs defaults to 1"
             (xsd:particle-max-occurs bio-p) 1))))

;;; ===================================================================
;;; Step C bite 7.5 (sub-arc 4 prerequisite) — anonymous types from
;;; top-level <xs:element> with inline <xs:complexType> body
;;; ===================================================================
;;;
;;; Bite 7 demonstrated walker subsumption for the supported subset.
;;; This bite extends symbol-walker to handle one previously-missing
;;; case: anonymous complex types declared inline inside top-level
;;; <xs:element>. library.xsd's `library` element has this shape;
;;; without this bite the inline type drops off the canonical
;;; registry. Synthetic name `__anon-<element-name>` makes the
;;; anonymous type reachable for tooling without giving it a
;;; user-facing symbol.

(defun test-sax-anonymous-type-synthesised-on-walk ()
  (format t "~%=== anonymous-type: top-level element with inline complexType body ===~%")
  ;; library.xsd's <xs:element name="library"> has an inline
  ;; <xs:complexType>. Pre-bite-7.5 this dropped off the canonical
  ;; registry; post-bite a synthetic vocab-type appears under
  ;; "__anon-library" in vocab.complex-types.
  (let* ((vocab (complex-test-walk))
         (vt (gethash "__anon-library"
                      (xsd:xsd-vocabulary-complex-types vocab))))
    (check "synthetic vocab-type registered as __anon-library"
           (not (null vt)) t)
    (check "synthetic vocab-type variety is :complex"
           (xsd:xsd-vocab-type-variety vt) :complex)
    (check "synthetic vocab-type has no symbol (anonymous types are nameless)"
           (xsd:xsd-vocab-type-symbol vt) nil)))

(defun test-sax-anonymous-type-element-points-to-synthetic ()
  (format t "~%=== anonymous-type: element's type-ref slot points to synthetic name ===~%")
  ;; The vocab-element for `library` should have its type-ref set
  ;; to the synthetic anonymous-type name, so downstream code
  ;; resolving the element's type lands on the canonical anonymous
  ;; xsd-complex-type rather than NIL.
  (let* ((vocab (complex-test-walk))
         (elt (gethash "library"
                       (xsd:xsd-vocabulary-elements vocab))))
    (check "library element's type-ref is __anon-library"
           (xsd:xsd-vocab-element-type-ref elt) "__anon-library")
    (check "anonymous-type-body slot still holds the body element"
           (not (null (xsd:xsd-vocab-element-anonymous-type-body elt))) t)))

(defun test-sax-anonymous-type-canonical-reachable ()
  (format t "~%=== anonymous-type: synthetic type reaches canonical registry ===~%")
  ;; eagerly-populate-canonical-types iterates all vocab.complex-
  ;; types entries including the synthetic ones, building canonical
  ;; xsd-complex-type instances that register under their proper
  ;; QName. Verify the anonymous type appears in the per-vocab
  ;; registry under (uri, "__anon-library") and has the expected
  ;; structural shape (xs:sequence content-model with the book
  ;; particle inside it).
  (let* ((vocab (complex-test-walk)))
    ;; Trigger eager canonicalisation (currently only called by
    ;; walk-xsd-form, not walk-xsd-file — match the behaviour
    ;; manually for this test).
    (xsd:eagerly-populate-canonical-types vocab)
    (let* ((registry (xsd:xsd-vocabulary-registry vocab))
           (canonical (xsd:find-type
                        registry
                        (xsd:make-qname "http://example.org/library"
                                        "__anon-library"))))
      (check "anonymous type reachable via per-vocab registry"
             (not (null canonical)) t)
      (check "canonical is xsd-complex-type"
             (typep canonical 'xsd:xsd-complex-type) t)
      (check "anonymous library has element-only content"
             (xsd:xsd-complex-type-content-type canonical)
             :element-only)
      (check "anonymous library has a content-model particle"
             (typep (xsd:xsd-complex-type-content-model canonical)
                    'xsd:xsd-particle) t))))

;;; ===================================================================
;;; Step C bite 7.6 — recursive anonymous types in content models
;;; ===================================================================
;;;
;;; Bite 7.5 handled top-level <xs:element name="X"> with inline
;;; <xs:complexType> body. Bite 7.6 extends to LOCAL elements
;;; inside content models — library.xsd's `book` is anonymous
;;; within library's content-model, requiring recursive
;;; canonical-type construction during the parent's build.
;;;
;;; Element-decl's :type slot is wired to the recursively-built
;;; xsd-complex-type so downstream consumers reach the canonical
;;; type via the element-decl rather than needing to re-resolve
;;; through the synthetic name.

(defun test-sax-recursive-anonymous-synthesised ()
  (format t "~%=== recursive anonymous: book inside library's content model ===~%")
  ;; library.xsd's library has anonymous content; inside it, book
  ;; is an <xs:element name="book"> with inline <xs:complexType>.
  ;; Bite 7.6 synthesises __anon-book in vocab.complex-types as a
  ;; side effect of building library's canonical type.
  (let* ((vocab (complex-test-walk)))
    (xsd:eagerly-populate-canonical-types vocab)
    (let ((vt (gethash "__anon-book"
                       (xsd:xsd-vocabulary-complex-types vocab))))
      (check "synthetic vocab-type registered as __anon-book"
             (not (null vt)) t)
      (check "synthetic vocab-type variety is :complex"
             (and vt (xsd:xsd-vocab-type-variety vt)) :complex))))

(defun test-sax-recursive-anonymous-canonical-reachable ()
  (format t "~%=== recursive anonymous: __anon-book reaches canonical registry ===~%")
  (let* ((vocab (complex-test-walk)))
    (xsd:eagerly-populate-canonical-types vocab)
    (let* ((registry (xsd:xsd-vocabulary-registry vocab))
           (canonical (xsd:find-type
                        registry
                        (xsd:make-qname "http://example.org/library"
                                        "__anon-book"))))
      (check "anonymous book reachable via per-vocab registry"
             (not (null canonical)) t)
      (check "canonical is xsd-complex-type"
             (typep canonical 'xsd:xsd-complex-type) t))))

(defun test-sax-recursive-anonymous-element-decl-wired ()
  (format t "~%=== recursive anonymous: library's content-model points at __anon-book canonical ===~%")
  ;; library's canonical xsd-complex-type's content-model walks
  ;; down to a particle whose term is an xsd-element-decl for
  ;; book. That decl's :type slot must be the EQ-same canonical
  ;; xsd-complex-type as found via per-vocab registry under
  ;; __anon-book — proving the recursive build wired through.
  (let* ((vocab (complex-test-walk)))
    (xsd:eagerly-populate-canonical-types vocab)
    (let* ((registry (xsd:xsd-vocabulary-registry vocab))
           (library-canon (xsd:find-type
                            registry
                            (xsd:make-qname "http://example.org/library"
                                            "__anon-library")))
           (book-canon (xsd:find-type
                         registry
                         (xsd:make-qname "http://example.org/library"
                                         "__anon-book")))
           ;; library's content-model is a particle wrapping a
           ;; sequence model-group. Find the book particle inside
           ;; that sequence by local-name.
           (library-particle (xsd:xsd-complex-type-content-model library-canon))
           (library-group (xsd:particle-term library-particle))
           (book-particle
             (find-if (lambda (p)
                        (let ((term (xsd:particle-term p)))
                          (and (typep term 'xsd:xsd-element-decl)
                               (equal (xsd:qname-local
                                        (xsd:element-decl-qname term))
                                      "book"))))
                      (xsd:model-group-particles library-group))))
      (check "found book particle inside library's content-model"
             (not (null book-particle)) t)
      (check "book element-decl's :type is EQ-same as registry's __anon-book"
             (eq (xsd:element-decl-type (xsd:particle-term book-particle))
                 book-canon)
             t))))

;;; ===================================================================
;;; Step C bite 7.7 — xs:attributeGroup ref splicing
;;; ===================================================================
;;;
;;; library.xsd's book complex type (anonymous, synthesised as
;;; __anon-book per bite 7.6) uses
;;; `<xs:attributeGroup ref="trackingAttrs"/>` to splice in shared
;;; attribute-uses. trackingAttrs (declared in library-common.xsd
;;; included by library.xsd) contributes `id` (xs:ID, required)
;;; and `recorded` (xs:dateTime, optional).
;;;
;;; Pre-bite-7.7: book's attribute-uses had only the direct
;;; xs:attribute children (isbn + status = 2). Post-bite: also
;;; spliced contributions from trackingAttrs (id + recorded = 2),
;;; total 4.

(defun test-sax-attribute-group-splice-count ()
  (format t "~%=== attributeGroup splice: book has 4 attribute-uses (2 direct + 2 spliced) ===~%")
  (let* ((vocab (complex-test-walk)))
    (xsd:eagerly-populate-canonical-types vocab)
    (let* ((registry (xsd:xsd-vocabulary-registry vocab))
           (book (xsd:find-type
                   registry
                   (xsd:make-qname "http://example.org/library"
                                   "__anon-book")))
           (uses (xsd:xsd-complex-type-attribute-uses book)))
      (check "book has 4 attribute-uses" (length uses) 4))))

(defun test-sax-attribute-group-splice-names ()
  (format t "~%=== attributeGroup splice: spliced names appear in attribute-uses ===~%")
  ;; The four uses (in some order) should cover isbn, status, id,
  ;; recorded. Test by collecting local-names and checking
  ;; set-membership rather than order.
  (let* ((vocab (complex-test-walk)))
    (xsd:eagerly-populate-canonical-types vocab)
    (let* ((registry (xsd:xsd-vocabulary-registry vocab))
           (book (xsd:find-type
                   registry
                   (xsd:make-qname "http://example.org/library"
                                   "__anon-book")))
           (names (mapcar (lambda (use)
                            (xsd:qname-local
                              (xsd:attribute-decl-qname
                                (xsd:attribute-use-decl use))))
                          (xsd:xsd-complex-type-attribute-uses book))))
      (check "isbn in attribute-uses (direct)"
             (not (null (member "isbn" names :test #'equal))) t)
      (check "status in attribute-uses (direct)"
             (not (null (member "status" names :test #'equal))) t)
      (check "id in attribute-uses (spliced from trackingAttrs)"
             (not (null (member "id" names :test #'equal))) t)
      (check "recorded in attribute-uses (spliced from trackingAttrs)"
             (not (null (member "recorded" names :test #'equal))) t))))

(defun test-sax-attribute-group-splice-required-flag ()
  (format t "~%=== attributeGroup splice: required flag preserved through splice ===~%")
  ;; trackingAttrs declares id with use="required". After splicing,
  ;; the resulting xsd-attribute-use should preserve that flag.
  (let* ((vocab (complex-test-walk)))
    (xsd:eagerly-populate-canonical-types vocab)
    (let* ((registry (xsd:xsd-vocabulary-registry vocab))
           (book (xsd:find-type
                   registry
                   (xsd:make-qname "http://example.org/library"
                                   "__anon-book")))
           (id-use (find-if (lambda (use)
                              (equal (xsd:qname-local
                                       (xsd:attribute-decl-qname
                                         (xsd:attribute-use-decl use)))
                                     "id"))
                            (xsd:xsd-complex-type-attribute-uses book))))
      (check "id attribute-use found via splice"
             (not (null id-use)) t)
      (check "id is required (preserved through splice)"
             (xsd:attribute-use-required-p id-use) t))))

;;; ===================================================================
;;; Step C bite 7.8 — cross-namespace element refs
;;; ===================================================================
;;;
;;; library.xsd's book complex type uses
;;; `<xs:element ref="dc:title"/>` pointing into the imported
;;; dc namespace. Pre-bite-7.8 build-element-decl ignored the
;;; prefix and returned NIL when looking up "title" in library's
;;; vocab. Post-bite, the prefix resolves to the dc URI via
;;; vocab.prefix-bindings, dc-vocab is found in the global
;;; registry, and "title" resolves there.
;;;
;;; Last remaining bite-8 prerequisite (subject to cxml-stp
;;; exposing xmlns through nav:attributes — if it doesn't, the
;;; cxml-stp path stays unsupported and a follow-up adds
;;; cxml-stp-specific extraction).

(defun test-sax-prefix-bindings-extracted ()
  (format t "~%=== cross-ns: xmlns:dc binding extracted into vocab.prefix-bindings ===~%")
  (let* ((vocab (complex-test-walk))
         (bindings (xsd:xsd-vocabulary-prefix-bindings vocab))
         (dc-binding (assoc "dc" bindings :test #'equal)))
    (check "vocab.prefix-bindings is non-NIL"
           (not (null bindings)) t)
    (check "dc binding is present"
           (not (null dc-binding)) t)
    (check "dc maps to dc namespace URI"
           (cdr dc-binding) "http://purl.org/dc/elements/1.1/")))

(defun test-sax-cross-namespace-vocab-reachable ()
  (format t "~%=== cross-ns: dc-vocab reachable via find-vocabulary ===~%")
  (complex-test-walk)
  (let ((dc-vocab (xsd:find-vocabulary "http://purl.org/dc/elements/1.1/")))
    (check "dc-vocab found in global registry"
           (not (null dc-vocab)) t)
    (let ((title-elt (and dc-vocab
                          (gethash "title"
                                   (xsd:xsd-vocabulary-elements dc-vocab)))))
      (check "dc-vocab has title element"
             (not (null title-elt)) t))))

(defun test-sax-cross-namespace-ref-resolves-in-content-model ()
  (format t "~%=== cross-ns: __anon-book's content-model has dc:title particle ===~%")
  (let* ((vocab (complex-test-walk)))
    (xsd:eagerly-populate-canonical-types vocab)
    (let* ((registry (xsd:xsd-vocabulary-registry vocab))
           (book (xsd:find-type
                   registry
                   (xsd:make-qname "http://example.org/library"
                                   "__anon-book")))
           (book-particle (xsd:xsd-complex-type-content-model book))
           (book-group (xsd:particle-term book-particle))
           (title-particle
             (find-if (lambda (p)
                        (let ((term (xsd:particle-term p)))
                          (and (typep term 'xsd:xsd-element-decl)
                               (equal (xsd:qname-local
                                        (xsd:element-decl-qname term))
                                      "title"))))
                      (xsd:model-group-particles book-group))))
      (check "title particle present in book's content-model"
             (not (null title-particle)) t)
      (when title-particle
        (let ((decl (xsd:particle-term title-particle)))
          (check "title element-decl's qname-namespace is dc URI"
                 (xsd:qname-namespace (xsd:element-decl-qname decl))
                 "http://purl.org/dc/elements/1.1/")
          (check "title's :type resolves to xs:string"
                 (and (xsd:element-decl-type decl)
                      (xsd:qname-local
                        (xsd:xsd-type-qname
                          (xsd:element-decl-type decl))))
                 "string"))))))

;;; ===================================================================
;;; xs:group declarations + particle-position xs:group ref
;;; ===================================================================
;;;
;;; Walker.lisp had this support; bite 9b removed walker.lisp and
;;; the xs:group tests went with it (filed for restoration). This
;;; section restores the capability through the canonicalisation
;;; path: populate-vocab-groups-into-registry builds xsd-group-decl
;;; objects; build-particle-for-element handles xs:group ref in
;;; particle positions via build-group-ref-particle.
;;;
;;; Schema:
;;;   <xs:group name="header">
;;;     <xs:sequence>
;;;       <xs:element name="title" type="xs:string"/>
;;;       <xs:element name="subtitle" type="xs:string" minOccurs="0"/>
;;;     </xs:sequence>
;;;   </xs:group>
;;;   <xs:complexType name="Document">
;;;     <xs:sequence>
;;;       <xs:group ref="header" minOccurs="1" maxOccurs="1"/>
;;;       <xs:element name="body" type="xs:string"/>
;;;     </xs:sequence>
;;;   </xs:complexType>
;;;   <xs:complexType name="MultiDoc">
;;;     <xs:sequence>
;;;       <xs:group ref="header" minOccurs="0" maxOccurs="unbounded"/>
;;;     </xs:sequence>
;;;   </xs:complexType>

(defun build-group-schema-form ()
  `(,(xs "schema")
    ((,(xmlns-sym "xs") . ,+xs-uri+)
     (,(xs "targetNamespace") . "http://example.com/group-demo")
     ;; its unprefixed references name its own components, which only a
     ;; default namespace says (XSD 1.1 Part 1 §3.17.6.2; internal record of 2026-11-24,
     ;; decision of 2026-11-24: without it they are in no namespace)
     (,(xmlns-sym "xmlns") . "http://example.com/group-demo"))
    (,(xs "group")
     ((,(xs "name") . "header"))
     (,(xs "sequence")
      (,(xs "element") ((,(xs "name") . "title")
                                  (,(xs "type") . "xs:string")))
      (,(xs "element") ((,(xs "name") . "subtitle")
                                  (,(xs "type") . "xs:string")
                                  (,(xs "minOccurs") . "0")))))
    (,(xs "complexType")
     ((,(xs "name") . "Document"))
     (,(xs "sequence")
      (,(xs "group") ((,(xs "ref") . "header")))
      (,(xs "element") ((,(xs "name") . "body")
                                  (,(xs "type") . "xs:string")))))
    (,(xs "complexType")
     ((,(xs "name") . "MultiDoc"))
     (,(xs "sequence")
      (,(xs "group") ((,(xs "ref") . "header")
                                (,(xs "minOccurs") . "0")
                                (,(xs "maxOccurs") . "unbounded")))))))

(defun test-sax-group-decl-registered ()
  (format t "~%=== xs:group decl: registered in per-vocab registry ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-group-schema-form)))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (gd (xsd:find-group registry
                             (xsd:make-qname "http://example.com/group-demo"
                                             "header"))))
    (check "header group decl found via find-group"
           (not (null gd)) t)
    (check "decl is xsd-group-decl"
           (typep gd 'xsd:xsd-group-decl) t)))

(defun test-sax-group-decl-particle-shape ()
  (format t "~%=== xs:group decl: particle wraps a sequence model-group ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-group-schema-form)))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (gd (xsd:find-group registry
                             (xsd:make-qname "http://example.com/group-demo"
                                             "header")))
         (particle (xsd:group-decl-particle gd))
         (mg (xsd:particle-term particle)))
    (check "decl-particle is xsd-particle"
           (typep particle 'xsd:xsd-particle) t)
    (check "decl-particle's term is xsd-model-group"
           (typep mg 'xsd:xsd-model-group) t)
    (check "compositor is :sequence"
           (xsd:model-group-compositor mg) :sequence)
    (check "two child particles (title + subtitle)"
           (length (xsd:model-group-particles mg)) 2)
    ;; Decl-site default occurrence is 1/1 — ref-site occurrence
    ;; is what overrides.
    (check "decl-particle min-occurs defaults to 1"
           (xsd:particle-min-occurs particle) 1)
    (check "decl-particle max-occurs defaults to 1"
           (xsd:particle-max-occurs particle) 1)))

(defun test-sax-group-ref-resolves-in-content-model ()
  (format t "~%=== xs:group ref: resolved into Document's content-model ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-group-schema-form)))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (doc (xsd:find-type registry
                             (xsd:make-qname "http://example.com/group-demo"
                                             "Document")))
         (top-particle (xsd:xsd-complex-type-content-model doc))
         (top-mg (xsd:particle-term top-particle))
         (children (xsd:model-group-particles top-mg))
         (group-ref-particle (first children))
         (body-particle (second children)))
    (check "Document's content-model has 2 child particles"
           (length children) 2)
    (check "first particle's term is a model-group (from group ref)"
           (typep (xsd:particle-term group-ref-particle)
                  'xsd:xsd-model-group) t)
    (let ((inner-mg (xsd:particle-term group-ref-particle)))
      (check "inner model-group is a sequence"
             (xsd:model-group-compositor inner-mg) :sequence)
      (check "inner model-group has 2 particles (title + subtitle)"
             (length (xsd:model-group-particles inner-mg)) 2))
    (check "second particle's term is body element-decl"
           (typep (xsd:particle-term body-particle)
                  'xsd:xsd-element-decl) t)))

(defun test-sax-group-ref-occurrence-overrides ()
  (format t "~%=== xs:group ref: ref-site min/max-occurs override decl defaults ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-group-schema-form)))
         (registry (xsd:xsd-vocabulary-registry vocab))
         ;; MultiDoc references header with minOccurs=0 maxOccurs="unbounded".
         (multidoc (xsd:find-type registry
                                  (xsd:make-qname "http://example.com/group-demo"
                                                  "MultiDoc")))
         (top-particle (xsd:xsd-complex-type-content-model multidoc))
         (top-mg (xsd:particle-term top-particle))
         (group-ref-particle (first (xsd:model-group-particles top-mg))))
    (check "ref-site min-occurs is 0 (not the decl-default 1)"
           (xsd:particle-min-occurs group-ref-particle) 0)
    (check "ref-site max-occurs is :unbounded"
           (xsd:particle-max-occurs group-ref-particle) :unbounded)))

;;; ===================================================================
;;; xs:any wildcard support
;;; ===================================================================
;;;
;;; Schema:
;;;   <xs:complexType name="Container">
;;;     <xs:sequence>
;;;       <xs:element name="title" type="xs:string"/>
;;;       <xs:any namespace="##other" processContents="lax"
;;;               minOccurs="0" maxOccurs="unbounded"/>
;;;     </xs:sequence>
;;;   </xs:complexType>
;;;
;;; Container's content-model has two children: the title element
;;; particle, and a wildcard particle whose term is xsd-wildcard.

(defun build-wildcard-schema-form ()
  `(,(xs "schema")
    ((,(xmlns-sym "xs") . ,+xs-uri+)
     (,(xs "targetNamespace") . "http://example.com/wildcard-demo"))
    (,(xs "complexType")
     ((,(xs "name") . "Container"))
     (,(xs "sequence")
      (,(xs "element") ((,(xs "name") . "title")
                         (,(xs "type") . "xs:string")))
      (,(xs "any") ((,(xs "namespace") . "##other")
                     (,(xs "processContents") . "lax")
                     (,(xs "minOccurs") . "0")
                     (,(xs "maxOccurs") . "unbounded")))))))

(defun test-sax-wildcard-particle-built ()
  (format t "~%=== xs:any: particle in content-model has xsd-wildcard term ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-wildcard-schema-form)))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (container (xsd:find-type registry
                                   (xsd:make-qname "http://example.com/wildcard-demo"
                                                   "Container")))
         (top-particle (xsd:xsd-complex-type-content-model container))
         (top-mg (xsd:particle-term top-particle))
         (children (xsd:model-group-particles top-mg)))
    (check "Container's content-model has 2 child particles"
           (length children) 2)
    (let* ((wildcard-particle (second children))
           (wildcard (xsd:particle-term wildcard-particle)))
      (check "second particle's term is xsd-wildcard"
             (typep wildcard 'xsd:xsd-wildcard) t)
      (check "wildcard namespace is ##other"
             (xsd:wildcard-namespace wildcard) "##other")
      (check "wildcard process-contents is :lax"
             (xsd:wildcard-process-contents wildcard) :lax))))

(defun test-sax-wildcard-occurrence-bounds ()
  (format t "~%=== xs:any: ref-site min/max-occurs propagate to particle ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-wildcard-schema-form)))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (container (xsd:find-type registry
                                   (xsd:make-qname "http://example.com/wildcard-demo"
                                                   "Container")))
         (top-particle (xsd:xsd-complex-type-content-model container))
         (top-mg (xsd:particle-term top-particle))
         (wildcard-particle (second (xsd:model-group-particles top-mg))))
    (check "wildcard particle min-occurs is 0"
           (xsd:particle-min-occurs wildcard-particle) 0)
    (check "wildcard particle max-occurs is :unbounded"
           (xsd:particle-max-occurs wildcard-particle) :unbounded)))

(defun test-sax-wildcard-defaults ()
  (format t "~%=== xs:any: spec defaults applied when attributes omitted ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((schema-form
           `(,(xs "schema")
             ((,(xmlns-sym "xs") . ,+xs-uri+)
              (,(xs "targetNamespace") . "http://example.com/wildcard-demo"))
             (,(xs "complexType")
              ((,(xs "name") . "OpenContainer"))
              (,(xs "sequence")
               (,(xs "any") nil)))))
         (vocab (xsd:walk-xsd-form schema-form))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (open-c (xsd:find-type registry
                                (xsd:make-qname "http://example.com/wildcard-demo"
                                                "OpenContainer")))
         (top-particle (xsd:xsd-complex-type-content-model open-c))
         (top-mg (xsd:particle-term top-particle))
         (wildcard-particle (first (xsd:model-group-particles top-mg)))
         (wildcard (xsd:particle-term wildcard-particle)))
    (check "wildcard namespace defaults to ##any"
           (xsd:wildcard-namespace wildcard) "##any")
    (check "wildcard process-contents defaults to :strict"
           (xsd:wildcard-process-contents wildcard) :strict)
    (check "wildcard particle occurrence defaults to 1/1"
           (and (= (xsd:particle-min-occurs wildcard-particle) 1)
                (= (xsd:particle-max-occurs wildcard-particle) 1))
           t)))

(defun test-sax-wildcard-defclass-emit-skips ()
  (format t "~%=== defclass-emit: wildcard particles produce no slot ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-wildcard-schema-form)))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (container (xsd:find-type registry
                                   (xsd:make-qname "http://example.com/wildcard-demo"
                                                   "Container")))
         (target-pkg (or (find-package "DEFCLASS-EMIT-WILDCARD-DEMO")
                         (make-package "DEFCLASS-EMIT-WILDCARD-DEMO" :use '())))
         (form (xsd:defclass-form-for container target-pkg))
         (slot-specs (fourth form)))
    ;; Container has title element (becomes a slot) + wildcard
    ;; (becomes nothing). Only the title slot should appear.
    (check "Container's emitted defclass has exactly one slot"
           (length slot-specs) 1)
    (check "the slot is title (the element, not the wildcard)"
           (eq (first (first slot-specs))
               (find-symbol "title" target-pkg))
           t)))

;;; ===================================================================
;;; Anonymous simpleType in elements / attributes
;;; ===================================================================
;;;
;;; Parallel to bites 7.5/7.6 which handled inline anonymous
;;; xs:complexType. This bite covers inline anonymous xs:simpleType
;;; in element and attribute positions:
;;;
;;;   <xs:element name="age">
;;;     <xs:simpleType>
;;;       <xs:restriction base="xs:integer">
;;;         <xs:minInclusive value="0"/>
;;;         <xs:maxInclusive value="150"/>
;;;       </xs:restriction>
;;;     </xs:simpleType>
;;;   </xs:element>
;;;
;;;   <xs:attribute name="weight">
;;;     <xs:simpleType>
;;;       <xs:restriction base="xs:decimal">
;;;         <xs:minInclusive value="0"/>
;;;       </xs:restriction>
;;;     </xs:simpleType>
;;;   </xs:attribute>
;;;
;;; Both should synthesise __anon-<name> in vocab.simple-types
;;; and wire the canonical xsd-atomic-type to the consumer's
;;; :type slot.

(defparameter +anon-simple-demo-uri+
  "http://example.com/anon-simple-demo")

(defun build-anon-simple-schema-form ()
  `(,(xs "schema")
    ((,(xmlns-sym "xs") . ,+xs-uri+)
     (,(xs "targetNamespace") . ,+anon-simple-demo-uri+))
    ;; Top-level element with inline simpleType
    (,(xs "element")
     ((,(xs "name") . "age"))
     (,(xs "simpleType")
      (,(xs "restriction")
       ((,(xs "base") . "xs:integer"))
       (,(xs "minInclusive") ((,(xs "value") . "0")))
       (,(xs "maxInclusive") ((,(xs "value") . "150"))))))
    ;; Top-level attribute with inline simpleType
    (,(xs "attribute")
     ((,(xs "name") . "weight"))
     (,(xs "simpleType")
      (,(xs "restriction")
       ((,(xs "base") . "xs:decimal"))
       (,(xs "minInclusive") ((,(xs "value") . "0"))))))
    ;; Complex type with inline simpleType in a content-model element
    (,(xs "complexType")
     ((,(xs "name") . "Person"))
     (,(xs "sequence")
      (,(xs "element")
       ((,(xs "name") . "score"))
       (,(xs "simpleType")
        (,(xs "restriction")
         ((,(xs "base") . "xs:integer"))
         (,(xs "minInclusive") ((,(xs "value") . "0")))
         (,(xs "maxInclusive") ((,(xs "value") . "100")))))))
     ;; And a local attribute with inline simpleType
     (,(xs "attribute")
      ((,(xs "name") . "rating"))
      (,(xs "simpleType")
       (,(xs "restriction")
        ((,(xs "base") . "xs:integer"))
        (,(xs "minInclusive") ((,(xs "value") . "1")))
        (,(xs "maxInclusive") ((,(xs "value") . "5")))))))))

(defun test-sax-anon-simple-top-level-element ()
  (format t "~%=== anon simple-type: top-level element synthesises __anon- in simple-types ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-anon-simple-schema-form)))
         (vt (gethash "__anon-age"
                      (xsd:xsd-vocabulary-simple-types vocab))))
    (check "__anon-age vocab-type exists in simple-types"
           (not (null vt)) t)
    (check "variety is :simple-atomic"
           (and vt (xsd:xsd-vocab-type-variety vt)) :simple-atomic)
    (let ((registry (xsd:xsd-vocabulary-registry vocab)))
      (let ((canonical (xsd:find-type
                         registry
                         (xsd:make-qname +anon-simple-demo-uri+ "__anon-age"))))
        (check "canonical reachable via per-vocab registry"
               (typep canonical 'xsd:xsd-atomic-type) t)))))

(defun test-sax-anon-simple-top-level-attribute ()
  (format t "~%=== anon simple-type: top-level attribute synthesises __anon- in simple-types ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-anon-simple-schema-form)))
         (vt (gethash "__anon-weight"
                      (xsd:xsd-vocabulary-simple-types vocab))))
    (check "__anon-weight vocab-type exists in simple-types"
           (not (null vt)) t)
    ;; The attribute's effective type-ref should be the synthetic name.
    (let ((vocab-attr (gethash "weight"
                               (xsd:xsd-vocabulary-attributes vocab))))
      (check "attribute's type-ref points at __anon-weight"
             (xsd:xsd-vocab-attribute-type-ref vocab-attr)
             "__anon-weight"))))

(defun test-sax-anon-simple-in-content-model ()
  (format t "~%=== anon simple-type: inside content-model element, type wires through ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-anon-simple-schema-form)))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (person (xsd:find-type registry
                                (xsd:make-qname +anon-simple-demo-uri+
                                                "Person")))
         (top-particle (xsd:xsd-complex-type-content-model person))
         (top-mg (xsd:particle-term top-particle))
         (score-particle (first (xsd:model-group-particles top-mg)))
         (score-decl (xsd:particle-term score-particle)))
    (check "score is xsd-element-decl"
           (typep score-decl 'xsd:xsd-element-decl) t)
    (check "score's :type is bound to the canonical anon simple type"
           (typep (xsd:element-decl-type score-decl)
                  'xsd:xsd-atomic-type) t)
    ;; The anon vocab-type was synthesised under __anon-score.
    (let ((anon-vt (gethash "__anon-score"
                            (xsd:xsd-vocabulary-simple-types vocab))))
      (check "__anon-score appears in vocab.simple-types"
             (not (null anon-vt)) t))))

(defun test-sax-anon-simple-in-attribute-use ()
  (format t "~%=== anon simple-type: inside attribute-use, type wires through ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-anon-simple-schema-form)))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (person (xsd:find-type registry
                                (xsd:make-qname +anon-simple-demo-uri+
                                                "Person")))
         (uses (xsd:xsd-complex-type-attribute-uses person))
         (rating-use (find "rating" uses
                           :key (lambda (u)
                                  (xsd:qname-local
                                    (xsd:attribute-decl-qname
                                      (xsd:attribute-use-decl u))))
                           :test #'equal)))
    (check "rating attribute-use is present"
           (not (null rating-use)) t)
    (check "rating's decl :type is xsd-atomic-type (from inline simpleType)"
           (typep (xsd:attribute-decl-type
                    (xsd:attribute-use-decl rating-use))
                  'xsd:xsd-atomic-type) t)
    (let ((anon-vt (gethash "__anon-rating"
                            (xsd:xsd-vocabulary-simple-types vocab))))
      (check "__anon-rating appears in vocab.simple-types"
             (not (null anon-vt)) t))))

;;;
;;; Anonymous simpleType members of xs:union
;;; -----------------------------------------
;;; xs:union takes named members via memberTypes="xs:foo xs:bar"
;;; AND/OR inline unnamed <xs:simpleType> children. The named-only
;;; case was already covered (Step C bite 4); these tests pin
;;; the inline-children case and the combined case.
;;;
;;; Schema shape (combined):
;;;   <xs:simpleType name="MaybeNumber">
;;;     <xs:union memberTypes="xs:positiveInteger">
;;;       <xs:simpleType>
;;;         <xs:restriction base="xs:string">
;;;           <xs:enumeration value="none"/>
;;;           <xs:enumeration value="unknown"/>
;;;         </xs:restriction>
;;;       </xs:simpleType>
;;;     </xs:union>
;;;   </xs:simpleType>
;;;
;;; Pin: union has 2 members; inline member synthesises under
;;; __anon-MaybeNumber-member1; both members are xsd-atomic-type.

(defparameter +anon-union-demo-uri+
  "http://example.com/anon-union-demo")

(defun build-anon-union-schema-form ()
  `(,(xs "schema")
    ((,(xmlns-sym "xs") . ,+xs-uri+)
     (,(xs "targetNamespace") . ,+anon-union-demo-uri+))
    (,(xs "simpleType")
     ((,(xs "name") . "MaybeNumber"))
     (,(xs "union")
      ((,(xs "memberTypes") . "xs:positiveInteger"))
      (,(xs "simpleType")
       (,(xs "restriction")
        ((,(xs "base") . "xs:string"))
        (,(xs "enumeration") ((,(xs "value") . "none")))
        (,(xs "enumeration") ((,(xs "value") . "unknown")))))))))

(defun test-sax-anon-union-member-count ()
  (format t "~%=== anon union: combined memberTypes + inline child gives 2 members ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-anon-union-schema-form)))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (canonical (xsd:find-type
                      registry
                      (xsd:make-qname +anon-union-demo-uri+ "MaybeNumber"))))
    (check "MaybeNumber canonical is xsd-union-type"
           (typep canonical 'xsd:xsd-union-type) t)
    (check "union has 2 member types (1 named + 1 inline)"
           (length (xsd:xsd-union-type-member-types canonical)) 2)))

(defun test-sax-anon-union-inline-synthesised ()
  (format t "~%=== anon union: inline child synthesises as __anon-<union>-member1 ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-anon-union-schema-form)))
         (anon-vt (gethash "__anon-MaybeNumber-member1"
                           (xsd:xsd-vocabulary-simple-types vocab))))
    (check "__anon-MaybeNumber-member1 vocab-type exists"
           (not (null anon-vt)) t)
    (check "synthesised member variety is :simple-atomic"
           (and anon-vt (xsd:xsd-vocab-type-variety anon-vt))
           :simple-atomic)))

(defun test-sax-anon-union-members-are-atomic ()
  (format t "~%=== anon union: both member types are xsd-atomic-type ===~%")
  (xsd:clear-vocabulary-registry)
  (let* ((vocab (xsd:walk-xsd-form (build-anon-union-schema-form)))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (canonical (xsd:find-type
                      registry
                      (xsd:make-qname +anon-union-demo-uri+ "MaybeNumber")))
         (members (xsd:xsd-union-type-member-types canonical)))
    (check "first member (named: positiveInteger) is xsd-atomic-type"
           (typep (first members) 'xsd:xsd-atomic-type) t)
    (check "second member (inline anon) is xsd-atomic-type"
           (typep (second members) 'xsd:xsd-atomic-type) t)))

;;;
;;; Cross-namespace xs:attributeGroup ref splicing
;;; -----------------------------------------------
;;; Bite 7.7 added same-namespace attributeGroup ref splicing;
;;; bite 7.8 wired up cross-namespace mechanism via
;;; vocab.prefix-bindings + resolve-ref-target-vocab. The
;;; mechanism has been in place since bite 7.8 but no test pinned
;;; the cross-namespace attributeGroup case specifically. This
;;; section closes that gap.
;;;
;;; Two schemas:
;;;   common (http://example.com/audit-common):
;;;     declares <xs:attributeGroup name="audit"> with two
;;;     attributes: recorded (xs:dateTime, required) and editor
;;;     (xs:string).
;;;   main (http://example.com/main-doc):
;;;     binds prefix `c` to the common URI; defines complexType
;;;     Doc with <xs:attributeGroup ref="c:audit"/>.
;;;
;;; Pin: Doc's attribute-uses contain both common-namespace
;;; attributes; the spliced uses preserve the required flag on
;;; recorded.

(defparameter +xagrp-common-uri+ "http://example.com/audit-common")
(defparameter +xagrp-main-uri+   "http://example.com/main-doc")

(defun build-xagrp-common-schema-form ()
  `(,(xs "schema")
    ((,(xmlns-sym "xs") . ,+xs-uri+)
     (,(xs "targetNamespace") . ,+xagrp-common-uri+))
    (,(xs "attributeGroup")
     ((,(xs "name") . "audit"))
     (,(xs "attribute")
      ((,(xs "name") . "recorded")
       (,(xs "type") . "xs:dateTime")
       (,(xs "use") . "required")))
     (,(xs "attribute")
      ((,(xs "name") . "editor") (,(xs "type") . "xs:string"))))))

(defun build-xagrp-main-schema-form ()
  `(,(xs "schema")
    ((,(xmlns-sym "xs") . ,+xs-uri+)
     (,(xmlns-sym "c") . ,+xagrp-common-uri+)
     (,(xs "targetNamespace") . ,+xagrp-main-uri+))
    (,(xs "complexType")
     ((,(xs "name") . "Doc"))
     (,(xs "sequence"))
     (,(xs "attributeGroup") ((,(xs "ref") . "c:audit"))))))

(defun cross-attrgrp-test-walk ()
  "Clear registry, walk both schemas (common first so the main
   schema's c:audit ref resolves), return the main vocab."
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-form (build-xagrp-common-schema-form))
  (xsd:walk-xsd-form (build-xagrp-main-schema-form))
  (xsd:find-vocabulary +xagrp-main-uri+))

(defun test-sax-cross-ns-attrgroup-splice-count ()
  (format t "~%=== cross-ns attrgroup: Doc gains 2 spliced attribute-uses ===~%")
  (let* ((vocab (cross-attrgrp-test-walk))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (doc (xsd:find-type registry
                             (xsd:make-qname +xagrp-main-uri+ "Doc")))
         (uses (xsd:xsd-complex-type-attribute-uses doc)))
    (check "Doc has exactly 2 attribute-uses (both spliced from common)"
           (length uses) 2)))

(defun test-sax-cross-ns-attrgroup-splice-names ()
  (format t "~%=== cross-ns attrgroup: spliced names are recorded + editor ===~%")
  (let* ((vocab (cross-attrgrp-test-walk))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (doc (xsd:find-type registry
                             (xsd:make-qname +xagrp-main-uri+ "Doc")))
         (names (sort
                 (mapcar (lambda (u)
                           (xsd:qname-local
                             (xsd:attribute-decl-qname
                               (xsd:attribute-use-decl u))))
                         (xsd:xsd-complex-type-attribute-uses doc))
                 #'string<)))
    (check "names are editor + recorded (alpha-sorted)"
           names '("editor" "recorded"))))

(defun test-sax-cross-ns-attrgroup-required-flag ()
  (format t "~%=== cross-ns attrgroup: required flag preserved on recorded ===~%")
  (let* ((vocab (cross-attrgrp-test-walk))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (doc (xsd:find-type registry
                             (xsd:make-qname +xagrp-main-uri+ "Doc")))
         (recorded (find "recorded"
                         (xsd:xsd-complex-type-attribute-uses doc)
                         :key (lambda (u)
                                (xsd:qname-local
                                  (xsd:attribute-decl-qname
                                    (xsd:attribute-use-decl u))))
                         :test #'equal)))
    (check "recorded use is :required"
           (xsd:attribute-use-required-p recorded) t)))

(defun test-sax-cross-ns-attrgroup-decl-namespace ()
  (format t "~%=== cross-ns attrgroup: spliced decl's qname is in common URI ===~%")
  (let* ((vocab (cross-attrgrp-test-walk))
         (registry (xsd:xsd-vocabulary-registry vocab))
         (doc (xsd:find-type registry
                             (xsd:make-qname +xagrp-main-uri+ "Doc")))
         (recorded (find "recorded"
                         (xsd:xsd-complex-type-attribute-uses doc)
                         :key (lambda (u)
                                (xsd:qname-local
                                  (xsd:attribute-decl-qname
                                    (xsd:attribute-use-decl u))))
                         :test #'equal)))
    ;; PIN CORRECTED with the arc-3 form-default fix (2026-08-21).
    ;; This used to pin the audit-common URI — which was never the
    ;; XSD answer, only the walker's old behaviour of qualifying
    ;; every local declaration with the target namespace
    ;; unconditionally. Per XSD, a LOCAL attribute declaration in a
    ;; schema with no attributeFormDefault is UNQUALIFIED — no
    ;; namespace — and being declared inside a top-level
    ;; attributeGroup, or spliced into another namespace's complex
    ;; type by reference, changes nothing about that: form governs
    ;; the NAME; the group's target namespace owns the GROUP. The
    ;; ownership half of the old comment stays true (the splice
    ;; mirrors, it doesn't re-home the decl into Doc's vocab) —
    ;; it just never implied qualification.
    (check "recorded decl's qname-namespace is unqualified (no namespace)"
           (xsd:qname-namespace
             (xsd:attribute-decl-qname
               (xsd:attribute-use-decl recorded)))
           "")))

;;;
;;; Cycle protection for nested xs:attributeGroup refs
;;; ---------------------------------------------------
;;; Cyclic attributeGroups are malformed per XSD, but a
;;; sufficiently sloppy authoring tool could emit them. The
;;; canonicalisation splice walker now threads a SEEN list
;;; through recursive build-uses-from-attribute-group-body /
;;; splice-attribute-group-ref calls; revisiting a group
;;; short-circuits with NIL (silent cycle break) rather than
;;; recursing forever. Two pinned shapes:
;;;   self-cycle  — A refs A (direct re-entry)
;;;   two-cycle   — A refs B, B refs A (indirect)

(defparameter +cycle-demo-uri+ "http://example.com/cycle-demo")

(defun build-self-cycle-attrgrp-schema-form ()
  `(,(xs "schema")
    ((,(xmlns-sym "xs") . ,+xs-uri+)
     (,(xs "targetNamespace") . ,+cycle-demo-uri+)
     ;; unprefixed references name its own (internal record of 2026-11-24, decision of 2026-11-24)
     (,(xmlns-sym "xmlns") . ,+cycle-demo-uri+))
    (,(xs "attributeGroup")
     ((,(xs "name") . "Self"))
     (,(xs "attribute") ((,(xs "name") . "x") (,(xs "type") . "xs:string")))
     ;; Self-reference — must not recurse infinitely.
     (,(xs "attributeGroup") ((,(xs "ref") . "Self"))))
    (,(xs "complexType")
     ((,(xs "name") . "Doc"))
     (,(xs "sequence"))
     (,(xs "attributeGroup") ((,(xs "ref") . "Self"))))))

(defun build-two-cycle-attrgrp-schema-form ()
  `(,(xs "schema")
    ((,(xmlns-sym "xs") . ,+xs-uri+)
     (,(xs "targetNamespace") . ,+cycle-demo-uri+)
     ;; unprefixed references name its own (internal record of 2026-11-24, decision of 2026-11-24)
     (,(xmlns-sym "xmlns") . ,+cycle-demo-uri+))
    (,(xs "attributeGroup")
     ((,(xs "name") . "A"))
     (,(xs "attribute") ((,(xs "name") . "a-attr") (,(xs "type") . "xs:string")))
     (,(xs "attributeGroup") ((,(xs "ref") . "B"))))
    (,(xs "attributeGroup")
     ((,(xs "name") . "B"))
     (,(xs "attribute") ((,(xs "name") . "b-attr") (,(xs "type") . "xs:string")))
     (,(xs "attributeGroup") ((,(xs "ref") . "A"))))
    (,(xs "complexType")
     ((,(xs "name") . "Doc"))
     (,(xs "sequence"))
     (,(xs "attributeGroup") ((,(xs "ref") . "A"))))))

(defun test-sax-attrgroup-self-cycle-terminates ()
  (format t "~%=== attrgroup cycle: self-reference walks without stack-blow ===~%")
  (xsd:clear-vocabulary-registry)
  ;; If cycle protection is missing this stack-overflows. The
  ;; assertion is that walk-xsd-form returns at all.
  (let ((vocab (xsd:walk-xsd-form (build-self-cycle-attrgrp-schema-form))))
    (check "walk completes (returns a vocabulary)"
           (not (null vocab)) t)
    (let* ((registry (xsd:xsd-vocabulary-registry vocab))
           (doc (xsd:find-type registry
                               (xsd:make-qname +cycle-demo-uri+ "Doc")))
           (uses (xsd:xsd-complex-type-attribute-uses doc)))
      (check "Doc has exactly one attribute-use (the one direct attr)"
             (length uses) 1)
      (check "the spliced attribute is `x`"
             (xsd:qname-local
               (xsd:attribute-decl-qname
                 (xsd:attribute-use-decl (first uses))))
             "x"))))

(defun test-sax-attrgroup-two-cycle-terminates ()
  (format t "~%=== attrgroup cycle: A↔B mutual refs walk without stack-blow ===~%")
  (xsd:clear-vocabulary-registry)
  (let ((vocab (xsd:walk-xsd-form (build-two-cycle-attrgrp-schema-form))))
    (check "walk completes (returns a vocabulary)"
           (not (null vocab)) t)
    (let* ((registry (xsd:xsd-vocabulary-registry vocab))
           (doc (xsd:find-type registry
                               (xsd:make-qname +cycle-demo-uri+ "Doc")))
           (uses (xsd:xsd-complex-type-attribute-uses doc))
           (names (sort (mapcar
                          (lambda (u)
                            (xsd:qname-local
                              (xsd:attribute-decl-qname
                                (xsd:attribute-use-decl u))))
                          uses)
                        #'string<)))
      ;; Doc → A → B → (A short-circuits). Final uses: a-attr from
      ;; A's body + b-attr from B's body.
      (check "Doc has 2 attribute-uses (one from each cycle node)"
             (length uses) 2)
      (check "names are a-attr + b-attr"
             names '("a-attr" "b-attr")))))

;;;
;;; Mixed-content semantic enrichment in the SAX builder
;;; -----------------------------------------------------
;;; The walker classifies a complex type's content-type as one of
;;; :empty :simple :element-only :mixed. The SAX builder consults
;;; that classification at end-element to decide whether
;;; whitespace-only text nodes (formatting indents between child
;;; elements) are kept or dropped:
;;;
;;;   :element-only — drop formatting whitespace; the text is
;;;                   structural noise, not data.
;;;   :empty        — drop whitespace too (be lenient about
;;;                   formatting; reject non-empty content as a
;;;                   later validation concern).
;;;   :mixed        — preserve all text; it's data-bearing.
;;;   :simple       — single-string typed-content branch already
;;;                   handles this; never reaches the new clause.
;;;
;;; Limitation: the resolution path uses xsd-vocabulary-elements,
;;; which holds top-level decls only. Locally-scoped nested
;;; element decls aren't reachable yet, so the enrichment fires
;;; only for top-level-typed elements. Tests below construct
;;; top-level decls deliberately.

(defparameter +mixed-content-demo-uri+
  "http://example.com/mixed-content-demo")

(defun build-mixed-content-schema-form ()
  `(,(xs "schema")
    ((,(xmlns-sym "xs") . ,+xs-uri+)
     (,(xs "targetNamespace") . ,+mixed-content-demo-uri+)
     ;; unprefixed references name its own (internal record of 2026-11-24, decision of 2026-11-24)
     (,(xmlns-sym "xmlns") . ,+mixed-content-demo-uri+))
    ;; Element-only: <strict><a/><a/></strict> — sequence of <a> only.
    (,(xs "element")
     ((,(xs "name") . "strict") (,(xs "type") . "StrictType")))
    (,(xs "complexType")
     ((,(xs "name") . "StrictType"))
     (,(xs "sequence")
      (,(xs "element") ((,(xs "name") . "a") (,(xs "type") . "xs:string")
                        (,(xs "minOccurs") . "0")
                        (,(xs "maxOccurs") . "unbounded")))))
    ;; Mixed: text interleaved with <b/>.
    (,(xs "element")
     ((,(xs "name") . "story") (,(xs "type") . "StoryType")))
    (,(xs "complexType")
     ((,(xs "name") . "StoryType") (,(xs "mixed") . "true"))
     (,(xs "sequence")
      (,(xs "element") ((,(xs "name") . "b") (,(xs "type") . "xs:string")
                        (,(xs "minOccurs") . "0")
                        (,(xs "maxOccurs") . "unbounded")))))))

(defun parse-string-with-symbol-builder (xml-string)
  "Convenience: parse an XML literal in the current registry and
   return the s-xml tree."
  (let ((path (namestring (merge-pathnames "mixed-content-test.xml" (uiop:temporary-directory)))))
    (with-open-file (s path :direction :output :if-exists :supersede)
      (write-string xml-string s))
    (let ((builder (xsd:make-symbol-tree-builder)))
      (cxml:parse-file path builder)
      (xsd::stb-root builder))))

(defun test-sax-element-only-strips-whitespace ()
  (format t "~%=== mixed enrich: element-only strips formatting whitespace ===~%")
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-form (build-mixed-content-schema-form))
  (let* ((tree (parse-string-with-symbol-builder
                 "<?xml version='1.0'?>
<strict xmlns='http://example.com/mixed-content-demo'>
  <a>one</a>
  <a>two</a>
</strict>"))
         ;; Tree shape: (NAME ATTRS . CHILDREN)
         (children (cddr tree)))
    (check "all children are non-whitespace nodes"
           (every (lambda (c) (not (xsd::stb-whitespace-only-p c)))
                  children) t)
    (check "exactly two child elements remain"
           (length children) 2)))

(defun test-sax-mixed-preserves-whitespace ()
  (format t "~%=== mixed enrich: mixed content keeps text between children ===~%")
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-form (build-mixed-content-schema-form))
  (let* ((tree (parse-string-with-symbol-builder
                 "<?xml version='1.0'?>
<story xmlns='http://example.com/mixed-content-demo'>Once upon <b>a time</b> there was.</story>"))
         (children (cddr tree)))
    (check "first child is the leading text"
           (and (stringp (first children))
                (not (null (search "Once upon" (first children))))) t)
    (check "trailing text preserved as a string child"
           (and (stringp (car (last children)))
                (not (null (search "there was." (car (last children)))))) t)))

(defun test-sax-mixed-preserves-significant-whitespace ()
  (format t "~%=== mixed enrich: mixed content keeps even pure-whitespace text nodes ===~%")
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-form (build-mixed-content-schema-form))
  ;; Even pure-whitespace text is significant in mixed mode.
  ;; A purely-formatted <story> document still keeps the text node.
  (let* ((tree (parse-string-with-symbol-builder
                 "<?xml version='1.0'?>
<story xmlns='http://example.com/mixed-content-demo'>
  <b>x</b>
</story>"))
         (children (cddr tree))
         (any-whitespace-string
           (some (lambda (c) (xsd::stb-whitespace-only-p c)) children)))
    (check "mixed retains at least one whitespace-only text child"
           (and any-whitespace-string t) t)))

(defun test-sax-strictness-strict-mode-off ()
  (format t "~%=== SAX strictness: strict-types-p NIL skips validation ===~%")
  (xsd:clear-vocabulary-registry)
  (xsd:walk-xsd-file
    (asdf:system-relative-pathname "cl-xml-vocabularies" "data/test-schemas/library.xsd"))
  ;; Same out-of-range value, but with strict-types-p NIL the value
  ;; passes through as a string (no parsing, no validation).
  (let ((doc-path (namestring (merge-pathnames "sax-strict-off.xml" (uiop:temporary-directory)))))
    (with-open-file (s doc-path :direction :output :if-exists :supersede)
      (write-string "<?xml version='1.0'?>
<library xmlns='http://example.org/library' xmlns:dc='http://purl.org/dc/elements/1.1/'>
  <book isbn='9' status='active' id='b1' recorded='2024-09-15T10:30:00Z'>
    <dc:title>Test</dc:title>
    <published>99999</published>
  </book>
</library>" s))
    (let* ((builder (xsd:make-symbol-tree-builder :strict-types-p nil))
           (result-ok nil))
      (handler-case
          (progn (cxml:parse-file doc-path builder) (setf result-ok t))
        (error () nil))
      (check "strict-types-p NIL passes out-of-range through (no validation)"
             result-ok t))))

;;;; instance-validator-reference.lisp — the XSD instance validator as it
;;;; was before streamed-validation step X (Cloud2 SV-X, 2026-10-19).
;;;;
;;;; VERBATIM. This is VALIDATE-INSTANCE of 864dbe7, renamed and nothing
;;;; else: the recursive-descent walk whose content-model matcher keeps its
;;;; state in a closed-over index and the Lisp call stack. Step X replaced
;;;; that walk with per-element frames over a compiled content automaton
;;;; (instance-validator.lisp, content-automaton.lisp); this copy is their
;;;; ORACLE until the step is gated — the differential over the XSD, XSLT
;;;; 3.0 and QT3 validation suites, and the *SAFETY* 3 dual run
;;;; (%VALIDATION-CROSS-CHECK) compare every result against it. It shares
;;;; the top-level helpers (NOTE-*, VALIDATE-VALUE-AGAINST-TYPE …) with the
;;;; frames, so it checks the walk, not them. Delete it, with its
;;;; cc-ratchet booking, once step X is gated
;;;; (docs/backlog/streamed-validation.xhtml section 5).

(in-package #:cl-xml-vocabularies/xsd)

(defun %reference-not-known (element annotate)
  "ELEMENT, which lax descent reached with no declaration, its validity notKnown:
   handed to ANNOTATE as xs:anyType when the caller asks
   (*ANNOTATE-NOT-KNOWN-ELEMENTS*) — %LAX-FRAME's twin in the reference walk
   (internal record of 2026-12-06), out of VALIDATE-INSTANCE-REFERENCE so its branch is its own."
  (when *annotate-not-known-elements*
    (funcall annotate element (anytype-canonical))))

(defun validate-instance-reference (node vocabularies &key (mode :strict) annotate type
                                                  mark-insignificant-whitespace
                                                  partial)
  "Validate NODE (a navigator element or document node) — TWO seams,
   one engine (XSLT 3.0 §19.1/19.3):

   DECLARATION LOOKUP (TYPE absent, the default): validate against
   VOCABULARIES (a list of finalised xsd-vocabulary) by finding NODE's
   own top-level element declaration. MODE is :strict — the
   declaration must exist and NODE must conform to it — or :lax —
   NODE without a declaration is left untyped and skipped (its
   subtrees still validated laxly, since a declared DESCENDANT is
   still bound by its own declaration). This is the xsl:*/@validation
   seam (result-document, and now the construction instructions).

   DIRECT TYPE (TYPE supplied, a canonical xsd-type instance):
   validate NODE against exactly that type, no declaration lookup at
   all — the xsl:*/@type seam. VOCABULARIES and MODE are ignored in
   this mode; a type= attribute always demands full conformance, the
   strict/lax distinction only exists for the by-name lookup.

   ANNOTATE, when supplied, is (node uri local) called for each
   successfully validated element/attribute with its TYPE name.

   MARK-INSIGNIFICANT-WHITESPACE, when supplied, is (node) called for
   each whitespace-only text child PSVI construction strips from
   DM:STRING-VALUE inside an ELEMENT-ONLY content model (XSD 1.0
   §3.4.4's @note-on-typed-value note; XDM §5.14 — schema-aware arc 6d). A SEPARATE
   callback from ANNOTATE, not a reuse of it: this validator stays
   backend-agnostic (never references NAV:PIECE-NODE-P / NAV:SLICE-
   NODE-P directly, the same discipline ANNOTATE already keeps), so a
   caller wires it to NAV:MARK-PIECE-NODE-INSIGNIFICANT /
   NAV:MARK-SLICE-NODE-INSIGNIFICANT exactly as it already wires
   ANNOTATE to NAV:ANNOTATE-PIECE-NODE / NAV:ANNOTATE-SLICE-NODE. The
   node itself is untouched — still a real child, still visible on
   the text() axis, still copied verbatim by xsl:copy-of — only
   DM:STRING-VALUE (and what MARK-INSIGNIFICANT-WHITESPACE's callers
   have wired into it) skip the content.

   PARTIAL (2026-09-06): NODE is a PREFIX of an element — the content
   a nested validation failure interrupted (XSLT's WITH-VALIDATED-
   CONSTRUCTION asks it) — so a particle the children ran out before
   satisfying, an emptiable-or-not choice with no child left, and a
   required attribute not present are NOT violations; a child the
   model does not admit still is (CONTENT-OPEN-ENDED-P,
   CHOICE-MAY-BE-EMPTY-P). The children themselves are whole and
   validated in full.

   Returns (values violations root-declaration-found-p
   xsi-type-unresolved-p). VIOLATIONS
   is a list of strings, NIL meaning valid. ROOT-DECLARATION-FOUND-P
   is only meaningful in declaration-lookup mode on an :element node —
   it is what lets a caller distinguish 'no matching top-level
   declaration' (XTTE1512, strict only — lax's whole point is that
   this is not an error) from 'declaration found, node doesn't
   conform to it' (XTTE1510 strict / XTTE1515 lax) — two codes this
   function used to collapse into one before the construction seams
   needed the distinction (arc 2, 2026-08-20)."
  (let* (;; the schemas' components include what they import
         ;; (VOCABULARY-IMPORT-CLOSURE): a member's own declaration, an
         ;; imported type, may live in a vocabulary nobody listed
         ;; and, handed over, a keyref still pending is judged (internal record of 2026-11-14)
         (vocabularies (judge-handed-over-keyrefs (vocabulary-import-closure vocabularies)))
         (violations '())
        ;; DOCUMENT-level violations (cvc-id duplicates), kept apart from
        ;; element validity: XSLT 3.0 §25.4.2 codes them XTTE1555 at a
        ;; document node where element violations are XTTE1510 — the
        ;; fourth return value (2026-09-06, validation-1602).
        (document-violations '())
        (root-declaration-found-p t)
        ;; T when a violation was an UNRESOLVABLE xsi:type. The suite
        ;; (validation-1701/1702) expects XTTE1510 for that in BOTH
        ;; strict and lax mode — locating the named definition is a
        ;; precondition of assessment, not a lax-skippable validity
        ;; outcome:
        ;; spec:xsd-11-1#sec-cvc-resolve-instance (confirms) “The component resolved to is the entry in the table whose {name} matches the local name of the pair”
        ;; — so the seam needs to tell this failure apart from
        ;; ordinary invalidity. Third return value.
        (xsi-type-unresolved-p nil)
        ;; the unique and key node tables of this validation, which a
        ;; keyref is resolved against (CHECK-IDENTITY-CONSTRAINTS)
        (ic-tables (list nil))
        ;; cvc-id's table, document-level only — ASSESSMENT-ID-TABLE.
        (ids (assessment-id-table node)))
    ;; One entry per namespace URI, newest first: with per-compile
    ;; vocabulary scopes (2026-09-06) each compile walks its own
    ;; object for a namespace, and a pushnew by identity would grow
    ;; this list by one per stylesheet and answer a stale object for
    ;; a URI. The newest validator of a namespace is the one whose
    ;; names an annotation most recently took.
    (dolist (v vocabularies)
      (setf *annotating-vocabularies*
            (cons v (remove (xsd-vocabulary-uri v) *annotating-vocabularies*
                            :key #'xsd-vocabulary-uri :test #'equal))))
    (labels
        ((complain (fmt &rest args)
           (push (apply #'format nil fmt args) violations))
         (complain-document (fmt &rest args)
           (push (apply #'format nil fmt args) document-violations))
         (find-decl (uri local)
           (loop for vocab in vocabularies
                 when (equal (xsd-vocabulary-uri vocab) (or uri ""))
                   do (let ((decl (find-element
                                   (xsd-vocabulary-registry vocab)
                                   (make-qname (or uri "") local))))
                        (when decl (return (values decl vocab))))))
         (name-matches-decl (child-uri child-local decl)
           "Does the child's expanded name satisfy DECL's slot —
            directly, or as a substitution-group member? Returns
            (values match-p effective-type effective-decl): a member
            validates against its OWN declaration, not the head's.

            The transitive membership question itself is answered by
            ELEMENT-IN-SUBSTITUTION-GROUP-P (substitution-groups.lisp)
            — lifted out of this function 2026-09 (schema-aware arc 8)
            so pattern matching and instance-of ask the SAME question
            this validator always has."
           (let ((q (element-decl-qname decl)))
             (cond
               ((and (equal (qname-local q) child-local)
                     (equal (or (qname-namespace q) "") child-uri))
                (values t (element-decl-type decl) decl))
               ;; Only a TOP-LEVEL declaration heads a substitution group
               ;; (XSD 1.1 Part 1 §3.3.2.2 {substitution group
               ;; affiliations}, absent on a local one): a local `A' in
               ;; a choice must not admit the global C that substitutes
               ;; for the global A — matched first, it validated C
               ;; against the GLOBAL C, not the local nillable one after
               ;; it (QT3 substitution-006/024/025, 2026-10-02).
               ((and (eq (element-decl-scope decl) :global)
                     (element-in-substitution-group-p
                      vocabularies child-uri child-local
                      (qname-namespace q) (qname-local q)))
                (let ((member-decl (find-decl child-uri child-local)))
                  (if member-decl
                      (values t (element-decl-type member-decl) member-decl)
                      (values nil nil nil))))
               (t (values nil nil nil)))))
         (find-type-anywhere (uri local)
           (if (equal uri "http://www.w3.org/2001/XMLSchema")
               (find-type *builtin-registry* (xs-qname local))
               (loop for vocab in vocabularies
                     for found = (and (equal (xsd-vocabulary-uri vocab) uri)
                                      (find-type (xsd-vocabulary-registry vocab)
                                                 (make-qname uri local)))
                     when found return found)))
         (anytype-p (ty)
           (let ((q (and ty (xsd-type-qname ty))))
             (and q (equal (qname-namespace q)
                           "http://www.w3.org/2001/XMLSchema")
                  (equal (qname-local q) "anyType"))))
         (xsi-attr (element local)
           (loop for a in (nav:attributes element)
                 when (and (equal (or (nav:namespace-uri a) "") +xsi-uri+)
                           (equal (nav:local-name a) local))
                   return (nav:string-value a)))
         (annotate-with-type (n type)
           ;; every node's governing type, for the identity constraints'
           ;; key values, whether or not the host annotates (2026-10-15)
           (when (and type *ic-node-types*)
             (setf (gethash n *ic-node-types*) type))
           ;; …and for an assertion's data model instance (internal record of 2026-11-24)
           (note-assertion-node-type n type)
           (when (and annotate type)
             (let ((name (xsd-type-qname type)))
               (when name
                 (funcall annotate n (qname-namespace name)
                          (qname-local name))))))
         (element-text (element)
           (validation-element-text element))
         (whitespace-p (s)
           (every (lambda (ch) (member ch '(#\Space #\Tab #\Newline #\Return)))
                  s))
         (element-children (element)
           (coerce (remove-if-not
                    (lambda (c) (eq (nav:node-type c) :element))
                    (nav:child-nodes element))
                   'vector))
         (validate-simple (element text type path)
           (multiple-value-bind (ok kind) (validate-value-against-type text type)
             (cond
               ;; FIRST: the qualified names have no lexical parser (the
               ;; next clause would accept anything), and their value
               ;; needs the prefix bound in scope — QNAME-LITERAL-COMPLAINT
               ((and (type-derived-from-qname-or-notation-p type)
                     (qname-literal-complaint text element type))
                (complain "~a: ~a" path (qname-literal-complaint text element type)))
               ((and (not ok) (eq kind :no-lexical-parser))
                ;; No parser anywhere in the chain: nothing to check
                ;; against, accept — the pre-arc-3 behaviour for such
                ;; types, kept deliberately (refusing here would fail
                ;; content we cannot actually assess).
                (annotate-with-type element type))
               ((not ok)
                (complain "~a: value ~s violates ~a of ~a"
                          path text kind
                          (qname-local (xsd-type-qname type))))
               (t (annotate-with-type element type)))))
         ;; EFFECTIVE-CONTENT-MODEL and EFFECTIVE-ATTRIBUTE-USES are
         ;; top-level functions now (each reads only the type;
         ;; EFFECTIVE-CONTENT-MODEL lifted out 2026-09-04 when the
         ;; QName door pushed this function's cyclomatic count past
         ;; its ceiling, EFFECTIVE-ATTRIBUTE-USES alongside it the
         ;; same day for default-attribute-value materialization's
         ;; sake — a runtime consumer outside any validation call).
         (validate-attributes (element type path)
           (let ((uses (and (typep type 'xsd-complex-type)
                            (effective-attribute-uses type))))
             ;; Every attribute present must be declared (xsi: and
             ;; namespace declarations are the standing exemptions).
             (dolist (attribute (nav:attributes element))
               (let ((a-uri (or (nav:namespace-uri attribute) ""))
                     (a-local (nav:local-name attribute)))
                 (unless (or (equal a-uri +xsi-uri+)
                             (equal a-uri "http://www.w3.org/2000/xmlns/")
                             (equal a-local "xmlns"))
                   (let ((use (find-if
                               (lambda (u)
                                 (let ((q (attribute-decl-qname
                                           (attribute-use-decl u))))
                                   (and (equal (qname-local q) a-local)
                                        (equal (or (qname-namespace q) "")
                                               a-uri))))
                               uses)))
                     (cond
                       ((null use)
                        (if (attribute-admitted-by-wildcard-p
                             type a-uri a-local vocabularies #'wildcard-admits-p)
                            (note-wildcard-attribute-verdict
                             attribute type element path vocabularies
                             #'complain #'annotate-with-type
                             ids #'complain-document)
                            (complain "~a/@~a: attribute is not declared"
                                      path a-local)))
                       (t
                        ;; cvc-au (FIXED) and cvc-id, out of this walk
                        ;; for the complexity ratchet — see
                        ;; ATTRIBUTE-VALUE-CONSTRAINT-COMPLAINTS.
                        (note-attribute-value-constraints
                         attribute use
                         (attribute-decl-type (attribute-use-decl use))
                         path ids #'complain #'complain-document)
                        ;; The value's verdict against the use's type,
                        ;; out of this walk for the complexity ratchet
                        ;; (2026-09-06) — NOTE-ATTRIBUTE-VALUE-VERDICT.
                        (note-attribute-value-verdict
                         attribute (attribute-decl-type (attribute-use-decl use))
                         element path a-local #'complain #'annotate-with-type)))))))
             ;; Required attributes must be present — not asked of a
             ;; PARTIAL element: a nested failure may have struck
             ;; while its attributes were still being constructed.
             (dolist (use uses)
               (when (and (attribute-use-required-p use) (not partial))
                 (let ((q (attribute-decl-qname (attribute-use-decl use))))
                   (unless (find-if
                            (lambda (a)
                              (and (equal (nav:local-name a) (qname-local q))
                                   (equal (or (nav:namespace-uri a) "")
                                          (or (qname-namespace q) ""))))
                            (nav:attributes element))
                     (complain "~a: required attribute @~a is missing"
                               path (qname-local q))))))))
         ;; ============================================================
         ;; The content-model matcher (arc 3) — a deterministic
         ;; first-set-guided interpreter over the particle tree.
         ;; UPA (which every valid schema obeys) means the next
         ;; element decides at most ONE particle at every point, so
         ;; first-set dispatch needs no backtracking; this is the
         ;; design-record's reason a compiled Glushkov DFA can wait
         ;; for a profile that asks for it.
         ;; ============================================================
         (wildcard-admits-p (w child-uri target-ns)
           (let ((constraint (wildcard-namespace w)))
             (cond
               ((equal constraint "##any") t)
               ((equal constraint "##other")
                (and (plusp (length child-uri))
                     (not (equal child-uri target-ns))))
               ((equal constraint "##targetNamespace")
                (equal child-uri target-ns))
               ((equal constraint "##local") (equal child-uri ""))
               (t (loop for token in (split-whitespace constraint)
                        thereis (cond
                                  ((equal token "##targetNamespace")
                                   (equal child-uri target-ns))
                                  ((equal token "##local")
                                   (equal child-uri ""))
                                  (t (equal token child-uri))))))))
         (nullable-particle-p (p)
           (or (zerop (particle-min-occurs p))
               (nullable-term-p (particle-term p))))
         (nullable-term-p (term)
           (typecase term
             (xsd-model-group
              (ecase (model-group-compositor term)
                ((:sequence :all)
                 (every #'nullable-particle-p (model-group-particles term)))
                (:choice
                 (some #'nullable-particle-p (model-group-particles term)))))
             (t nil)))
         (can-start-p (p child-uri child-local target-ns)
           (can-start-term-p (particle-term p) child-uri child-local target-ns))
         (can-start-term-p (term child-uri child-local target-ns)
           (typecase term
             (xsd-element-decl
              (name-matches-decl child-uri child-local term))
             (xsd-model-group
              (ecase (model-group-compositor term)
                (:sequence
                 ;; The child can start a sequence iff it can start
                 ;; some particle reachable by skipping only NULLABLE
                 ;; prefixes.
                 (loop for q in (model-group-particles term)
                       do (when (can-start-p q child-uri child-local
                                             target-ns)
                            (return t))
                          (unless (nullable-particle-p q)
                            (return nil))))
                ((:choice :all)
                 (some (lambda (q)
                         (can-start-p q child-uri child-local target-ns))
                       (model-group-particles term)))))
             (xsd-wildcard
              (wildcard-admits-p term child-uri target-ns))
             (t nil)))
         (describe-term (term)
           (typecase term
             (xsd-element-decl (qname-local (element-decl-qname term)))
             (xsd-model-group (format nil "~(~a~) group"
                                      (model-group-compositor term)))
             (xsd-wildcard "xs:any")
             (t "content")))
         (match-content-model (top-particle children target-ns path)
           ;; CHILDREN is the vector of the parent's element children;
           ;; text was already policed by the mixed/element-only check.
           (let ((i 0)
                 (len (length children)))
             (labels
                 ((next-child () (and (< i len) (aref children i)))
                  (next-name ()
                    (let ((c (next-child)))
                      (when c
                        (values (or (nav:namespace-uri c) "")
                                (nav:local-name c)))))
                  (starts-p (p)
                    (multiple-value-bind (u l) (next-name)
                      (and l (can-start-p p u l target-ns))))
                  (match-particle (p)
                    (loop with count = 0
                          with max = (particle-max-occurs p)
                          while (and (or (eq max :unbounded) (< count max))
                                     (starts-p p))
                          do (let ((before i))
                               (unless (match-term (particle-term p))
                                 (return-from match-particle nil))
                               (incf count)
                               ;; Defensive: an unbounded particle that
                               ;; matched without consuming would loop
                               ;; forever. Cannot happen while
                               ;; can-start-p implies a consuming
                               ;; element/wildcard is reachable, but a
                               ;; guard is cheaper than the hang.
                               (when (= before i) (loop-finish)))
                          finally
                             ;; XSD 1.1 Part 1 §3.9.4.3 case 3: a group
                             ;; particle accepts a partition into n
                             ;; sub-sequences, n >= {min occurs}, each
                             ;; valid for the group — and an EMPTY
                             ;; sub-sequence is valid for a group that
                             ;; is emptiable (XSD 1.1 Part 1 §3.9.6.3: every particle
                             ;; optional, or a choice with an optional
                             ;; arm). NULLABLE-TERM-P is that notion;
                             ;; the lookahead above already used it, the
                             ;; count below did not, so `<r/>' against
                             ;; an all-optional sequence failed with
                             ;; "expected at least 1 occurrence of
                             ;; sequence group, got 0" (XSLT30TS
                             ;; import-schema-041/049/190,
                             ;; accumulator-070; 2026-09-03).
                             (when (and (< count (particle-min-occurs p))
                                        (not (nullable-term-p (particle-term p)))
                                        (not (content-open-ended-p partial i len)))
                               (complain
                                "~a: expected at least ~a occurrence~:p ~
                                 of ~a, got ~a"
                                path (particle-min-occurs p)
                                (describe-term (particle-term p)) count)
                               (return-from match-particle nil)))
                    t)
                  (match-term (term)
                    (typecase term
                      (xsd-element-decl
                       (let ((child (next-child)))
                         (multiple-value-bind (u l) (next-name)
                           (multiple-value-bind (ok eff-type eff-decl)
                               (name-matches-decl u l term)
                             (declare (ignore ok))
                             (incf i)
                             (validate-element-node
                              child eff-type eff-decl
                              (child-path path l))
                             t))))
                      (xsd-model-group
                       (ecase (model-group-compositor term)
                         (:sequence
                          (every #'match-particle
                                 (model-group-particles term)))
                         (:choice
                          (let ((branch
                                  (find-if #'starts-p
                                           (model-group-particles term))))
                            (cond
                              (branch (match-particle branch))
                              ;; No branch can start: legal iff some
                              ;; branch matches empty.
                              ((choice-may-be-empty-p term #'nullable-particle-p
                                                      partial i len)
                               t)
                              (t (multiple-value-bind (u l) (next-name)
                                   (declare (ignore u))
                                   (complain
                                    "~a: element ~a does not match any ~
                                     branch of the choice"
                                    path l))
                                 nil))))
                         (:all
                          ;; xs:all — order-free, each particle's own
                          ;; occurrence bounds respected.
                          (let ((counts (make-hash-table :test 'eq)))
                            (loop
                              (let ((q (find-if
                                        (lambda (q)
                                          (let ((max (particle-max-occurs q)))
                                            (and (or (eq max :unbounded)
                                                     (< (gethash q counts 0)
                                                        max))
                                                 (starts-p q))))
                                        (model-group-particles term))))
                                (unless q (return))
                                (unless (match-term (particle-term q))
                                  (return-from match-term nil))
                                (incf (gethash q counts 0))))
                            (loop for q in (model-group-particles term)
                                  when (and (< (gethash q counts 0)
                                               (particle-min-occurs q))
                                            (not (nullable-particle-p q))
                                            (not (content-open-ended-p partial i len)))
                                    do (complain
                                        "~a: expected at least ~a ~
                                         occurrence~:p of ~a, got ~a"
                                        path (particle-min-occurs q)
                                        (describe-term (particle-term q))
                                        (gethash q counts 0))
                                       (return-from match-term nil))
                            t))))
                      (xsd-wildcard
                       (let ((child (next-child)))
                         (multiple-value-bind (u l) (next-name)
                           (incf i)
                           (ecase (wildcard-process-contents term)
                             (:skip nil)
                             ((:lax :strict)
                              (let ((decl (find-decl u l)))
                                (cond
                                  (decl (validate-element-node
                                         child (element-decl-type decl) decl
                                         (child-path path l)))
                                  ((eq (wildcard-process-contents term)
                                       :strict)
                                   (complain
                                    "~a: no top-level declaration for ~a ~
                                     matched by a strict wildcard"
                                    path l))
                                  ;; :lax with no declaration for the
                                  ;; wildcard-matched element itself (a
                                  ;; literal result element, typically):
                                  ;; unvalidated per element-locally-
                                  ;; valid-wildcard, but a DESCENDANT may
                                  ;; still have a top-level declaration of
                                  ;; its own — an xsl:instruction nested
                                  ;; inside a literal result element, the
                                  ;; ordinary shape of a real stylesheet.
                                  ;; Every OTHER lax/no-decl site in this
                                  ;; function descends via VALIDATE-LAX-
                                  ;; SUBTREE (the root's lax branch,
                                  ;; anyType content); this one silently
                                  ;; stopped at the wildcard instead, so
                                  ;; an xsl:instruction inside a literal
                                  ;; result element was never annotated
                                  ;; (XSLT30TS validation-0501/0601/0701,
                                  ;; 2026-09-04).
                                  (t (%reference-not-known child #'annotate-with-type)
                                     (validate-lax-subtree
                                      child (child-path path l)))))))
                           t)))
                      (t nil))))
               (when (match-particle top-particle)
                 ;; Leftovers after the model is satisfied are the
                 ;; same violation the flat lookup used to report —
                 ;; message kept for continuity.
                 (when (< i len)
                   (complain "~a: element ~a is not permitted by the ~
                              content model"
                             path (nav:local-name (aref children i))))))))
         (validate-lax-subtree (element path)
           ;; Lax wildcard descent: validate the elements that HAVE
           ;; top-level declarations, look inside the ones that do
           ;; not. Shared by lax-mode roots and anyType content.
           (note-lax-attribute-constraints element path vocabularies ids
                                           #'complain #'complain-document)
           (dolist (c (nav:child-nodes element))
             (when (eq (nav:node-type c) :element)
               (let* ((u (or (nav:namespace-uri c) ""))
                      (l (nav:local-name c))
                      (c-path (child-path path l))
                      (decl (find-decl u l)))
                 (cond
                   (decl (validate-element-node c (element-decl-type decl)
                                                decl c-path))
                   ;; no declaration but an xsi:type: assessed against
                   ;; that type, as VALIDATE-ROOT does (attribute-1507's
                   ;; `<e7 xsi:type="xs:IDREFS">' under anyType content)
                   ((xsi-attr c "type") (validate-element-node c nil nil c-path))
                   (t (%reference-not-known c #'annotate-with-type)
                      (validate-lax-subtree c c-path)))))))
         (validate-element-node (element type decl path)
           ;; XSD 1.1 conditional type assignment: the declaration's
           ;; {type table} picks the governing type by the element's
           ;; own attributes before anything else is asked of it (see
           ;; SELECTED-ALTERNATIVE-TYPE; a no-op without alternatives).
           (setf type (selected-alternative-type decl type element))
           ;; The per-element entry point: xsi:nil and xsi:type are
           ;; instance-side overrides that apply BEFORE the declared
           ;; type does (arc 3).
           ;; xsi:nil's own value, via XSI-NIL-EFFECTIVE — a top-level
           ;; function rather than inline, because VALIDATE-INSTANCE is
           ;; the tree's CC monster (207, and the requisite-variety
           ;; ladder names it as the place the declared-table pattern
           ;; does NOT fit) and the ratchet is right to refuse growth
           ;; there.
           (let ((xsi-type-value (xsi-attr element "type")))
             (when xsi-type-value
               (multiple-value-bind (prefix local) (split-qname xsi-type-value)
                 (let* ((bindings (nav:in-scope-namespace-bindings element))
                        ;; the QName the instance contains, by the
                        ;; element's own in-scope namespaces and
                        ;; nothing else (INSTANCE-QNAME-NAMESPACE);
                        ;; an unbound prefix names no type
                        (uri (instance-qname-namespace prefix bindings))
                        (named (and uri (find-type-anywhere uri local))))
                   (cond
                     (named
                      ;; cvc-elt 4: NAMED must override the declared
                      ;; type, every branch of valid substitutability
                      ;; (NOTE-XSI-TYPE-OVERRIDE; simple types 2026-10-08)
                      (note-xsi-type-override named type decl path #'complain)
                      (setf type named))
                     (t
                      (setf xsi-type-unresolved-p t)
                      (complain "~a: xsi:type ~a does not name a known ~
                                 type" path xsi-type-value)
                      (return-from validate-element-node)))))))
           ;; xsi:nil AFTER xsi:type: cvc-elt clause 4 — the
           ;; instance-specified type overrides the selected one — is said
           ;; of every element, a nilled one too, so a nilled element is
           ;; annotated with, and its attributes judged by, the type its
           ;; xsi:type names (2026-10-12; the nil branch used to return
           ;; before xsi:type was read)
           (multiple-value-bind (nil-value nil-complaint)
               (xsi-nil-effective (xsi-attr element "nil"))
             (when nil-complaint (complain "~a/@xsi:nil: ~a" path nil-complaint))
             (when (member nil-value '("true" "1") :test #'equal)
               (cond
                 ((and decl (element-decl-nillable decl))
                  (if (or (nav:node-has-element-child-p element)
                          (not (whitespace-p (element-text element))))
                      (complain "~a: xsi:nil='true' on an element with ~
                                 content" path)
                      (progn
                        (annotate-with-type element type)
                        ;; cvc-complex-type clause 2 is not conditional
                        ;; on `E is not nilled' as clause 1 is: a nilled
                        ;; element's attributes are validated (2026-10-12)
                        (when (typep type 'xsd-complex-type)
                          (validate-attributes element type path))))
                  (return-from validate-element-node))
                 (t
                  (complain "~a: xsi:nil on an element whose declaration ~
                             is not nillable" path)
                  (return-from validate-element-node)))))
           ;; cvc-elt 2 and 5.2.2: abstract, fixed (2026-10-09)
           (note-element-declaration-complaints element decl path #'complain)
           ;; validated by its value constraint when it takes one (cvc-elt
           ;; 5.1.2, *CVC-ELT-NORMALIZED-VALUE*)
           (let ((*cvc-elt-normalized-value*
                   (let ((text (element-value-constraint-text element decl)))
                     (and text (cons element text))))
                 ;; the governing types of the subtree an identity
                 ;; constraint's fields are read in — recorded only there
                 ;; (IC-NODE-TYPES-TABLE, 2026-10-15)
                 (*ic-node-types* (ic-node-types-table decl)))
             (validate-element element type path)
             ;; XSD 1.1 Part 1 §3.11.4, its subtree assessed first: the one
             ;; owner, identity-constraints.lisp (keyref since 2026-10-14)
             (when (and decl (element-decl-identity-constraints decl))
               (check-identity-constraints element decl path #'complain ic-tables))))
         (validate-element (element type path)
           (cond
             ((null type)
              (complain "~a: declaration has no resolvable type" path))
             ((anytype-p type)
              ;; xs:anyType — anything goes, laxly: any attributes,
              ;; any content, declared descendants still validated.
              (annotate-with-type element type)
              (validate-lax-subtree element path))
             ((typep type 'xsd-complex-type)
              (validate-attributes element type path)
              (ecase (xsd-complex-type-content-type type)
                (:empty
                 (note-empty-content-complaints element path #'complain))
                (:simple
                 (when (nav:node-has-element-child-p element)
                   (complain "~a: element content in a simple-content ~
                              type" path))
                 (let ((content-type (simple-content-validation-type type)))
                   (if (element-octets-settle-type-p element content-type)
                       (annotate-with-type element content-type)
                       (progn
                         (validate-simple element (element-text element)
                                          content-type path)
                         ;; cvc-id for simple content too (XSD 1.1 Part 1
                         ;; §3.17.5.2; internal record of 2026-11-23, decision of 2026-11-23)
                         (note-id-constraints element (element-text element) content-type path
                                              (nav:local-name element) ids #'complain-document)))))
                ((:element-only :mixed)
                 (when (eq (xsd-complex-type-content-type type)
                           :element-only)
                   (dolist (c (nav:child-nodes element))
                     (when (eq (nav:node-type c) :text)
                       (if (nav:node-whitespace-only-p c)
                           ;; PSVI construction strips it (XSD 1.0
                           ;; §3.4.4's @note-at-string-value note) — DM:STRING-VALUE only;
                           ;; the node stays a real child. See MARK-
                           ;; INSIGNIFICANT-WHITESPACE's own docstring
                           ;; for why this is a SEPARATE callback from
                           ;; ANNOTATE rather than a reuse of it.
                           (when mark-insignificant-whitespace
                             (funcall mark-insignificant-whitespace c))
                           (complain "~a: text content in an element-only ~
                                      type" path)))))
                 (let ((children (element-children element))
                       (model (effective-content-model type)))
                   (cond
                     (model
                      (match-content-model
                       model children
                       (or (qname-namespace (xsd-type-qname type)) "")
                       path))
                     ((plusp (length children))
                      (complain "~a: element ~a is not permitted by the ~
                                 content model"
                                path (nav:local-name (aref children 0))))))))
              (annotate-with-type element type)
              ;; cvc-complex-type clause 6, after the element's own
              ;; annotation, as the frames ask it (internal record of 2026-11-24)
              (note-type-assertions element type path #'complain))
             (t ; a simple type: element with simple content
              ;; cvc-type 3.1.1 — SIMPLE-TYPE-ATTRIBUTE-COMPLAINTS.
              (note-simple-type-attributes element path #'complain)
              ;; cvc-type 3.1.2: `The element information item must have
              ;; no element information item [children]'. Until
              ;; 2026-09-06 only the text was assessed, so `<z
              ;; xsl:type="xs:untypedAtomic">abcd<a/>wxyz</z>' passed
              ;; where XSLT 3.0 §25.4.1.2 says `Validation fails in the
              ;; case of an element with element children' (XSLT30TS
              ;; validation-0109).
              (when (nav:node-has-element-child-p element)
                (complain "~a: element content in a simple type" path))
              (if (element-octets-settle-type-p element type)
                  ;; valid by its octets where the document keeps them,
                  ;; and no ID to note — OCTETS-SETTLE-TYPE-P
                  (annotate-with-type element type)
                  (progn
                    (validate-simple element (element-text element) type path)
                    ;; cvc-id for an element's content, as for an attribute's
                    (note-id-constraints element (element-text element) type path
                                         (nav:local-name element) ids #'complain-document))))))
         (validate-root (element path &optional top-p)
           ;; TOP-P marks the OUTERMOST call — the only one whose
           ;; missing-declaration outcome the xsl:*/@validation
           ;; construction seam cares about (arc 2). A descendant
           ;; visited during lax's "skip, but look inside" descent is
           ;; not itself what the caller asked to validate.
           (let ((uri (or (nav:namespace-uri element) ""))
                 (local (nav:local-name element)))
             (multiple-value-bind (decl) (find-decl uri local)
               (cond
                 (decl (validate-element-node
                        element (element-decl-type decl) decl path))
                 ;; No declaration, but an xsi:type: the element is
                 ;; assessed against THAT type (XSD 1.1 Part 1 §3.3.4.4,
                 ;; Schema-Validity Assessment (Element) — the type
                 ;; definition comes from xsi:type when no declaration
                 ;; is available). VALIDATE-ELEMENT-NODE resolves it.
                 ;; Until 2026-10-05 strict refused such a root as
                 ;; undeclared (XTTE1512; XSLT30TS attribute-1506/1507,
                 ;; `<doc xsi:type="xs:anyType">').
                 ((xsi-attr element "type")
                  (validate-element-node element nil nil path))
                 (t
                  (when top-p (setf root-declaration-found-p nil))
                  (cond
                    ((eq mode :strict)
                     (complain "~a: no top-level declaration for ~a~@[ in ~a~]"
                               path local (and (plusp (length uri)) uri)))
                    (t (%reference-not-known element #'annotate-with-type)
                       (validate-lax-subtree element path)))))))))
      (cond
        (type
         ;; DIRECT TYPE seam (xsl:*/@type): no declaration lookup at
         ;; all, so ROOT-DECLARATION-FOUND-P stays at its default —
         ;; meaningless here, this mode never raises XTTE1512. A
         ;; document node's element child is what TYPE validates
         ;; (%TYPE-VALIDATION-ROOTS, the frames' owner too; refused until
         ;; 2026-10-29).
         (unless (member (nav:node-type node) '(:element :document))
           (complain "cannot validate a ~a node against a named type"
                     (nav:node-type node)))
         (dolist (e (%type-validation-roots node))
           (validate-element-node
            e type nil (format nil "/~a" (nav:local-name e)))))
        (t
         (case (nav:node-type node)
           (:document
            ;; Each element child IS a root for the found-p question —
            ;; arc 2 forgot to say so here, so a document whose root
            ;; had no declaration reported 1510 where the REC says
            ;; 1512 (found while wiring the 4-way split through
            ;; validate-result-or-fail, arc 3).
            (dolist (c (nav:child-nodes node))
              (when (eq (nav:node-type c) :element)
                (validate-root c (format nil "/~a" (nav:local-name c)) t))))
           (:element (validate-root node (format nil "/~a" (nav:local-name node)) t))
           (t (complain "cannot validate a ~a node" (nav:node-type node)))))))
    (%complain-unresolved-idrefs ids (lambda (fmt &rest args)
                                       (push (apply #'format nil fmt args) document-violations)))
    (values (nreverse violations) root-declaration-found-p
            xsi-type-unresolved-p
            (nreverse document-violations))))

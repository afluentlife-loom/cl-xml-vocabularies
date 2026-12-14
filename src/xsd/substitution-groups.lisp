;;;; substitution-groups.lisp — ONE queryable substitution-group index,
;;;; shared by the validator, XPath instance-of (schema-element()/
;;;; schema-attribute()), and XSLT match patterns.
;;;;
;;;; WHY THIS FILE. The transitive member->heads table already existed
;;;; — but as a closure LOCAL to INSTANCE-VALIDATOR's VALIDATE-INSTANCE
;;;; (SUBST-HEADS/QKEY, this file's own PRIOR HOME), rebuilt from
;;;; scratch on every validation call and invisible to anything outside
;;;; it. Two OTHER doors ask the identical question and, until this
;;;; file, could not ask it at all:
;;;;
;;;;   - EVAL.LISP's SCHEMA-KIND-TEST-MATCHES-P (instance of
;;;;     schema-element(N)) documents the gap in its own docstring:
;;;;     "substitution-group members do not match their head's test" —
;;;;     a named v2 approximation, not an oversight.
;;;;   - DOM/NAVIGATOR.LISP's NODE-TEST-MATCHES-P (XSLT match patterns)
;;;;     never asked the question at all — schema-element(N) patterns
;;;;     matched ONLY nodes literally named N.
;;;;
;;;; schema-aware-2026-08's post-arc-5 scoping named this explicitly:
;;;; "the subst-group table already exists in the validator; this arc
;;;; lifts it to a queryable per-vocabulary form both pattern matching
;;;; and check-item-type can consult." This file is that lift. The
;;;; transitive-closure ALGORITHM is unchanged from the validator's
;;;; original (two-pass, direct links then bounded fixpoint); only its
;;;; SCOPE changed, from "one closure, one call" to "one index, three
;;;; consumers".
;;;;
;;;; WHY A CACHE KEYED BY EQ ON THE VOCABULARY LIST. The natural call
;;;; pattern is many queries (one per pattern match, one per instance-
;;;; of) against the SAME in-scope vocabulary set within one evaluation
;;;; scope — CL-XML-VOCABULARIES/EVAL:*IN-SCOPE-SCHEMA-VOCABULARIES* is
;;;; bound once per scope and read many times. An EQ-keyed, WEAK-keyed
;;;; hash table means: same scope, same list object -> cache hit, no
;;;; rebuild; a NEW scope binds a fresh list -> natural cache miss, no
;;;; explicit invalidation logic needed; and the weak key lets a scope
;;;; that has ended be reclaimed instead of pinning its index forever.
;;;;
;;;; DEPENDENCY DIRECTION. This file lives in src/xsd, which loads
;;;; BEFORE src/eval and src/dom/navigator.lisp's callers wire in --
;;;; it takes the vocabulary LIST as a plain argument, never reads
;;;; CL-XML-VOCABULARIES/EVAL:*IN-SCOPE-SCHEMA-VOCABULARIES* itself.
;;;; NAVIGATOR.LISP (src/dom, loads BEFORE src/xsd) cannot call this
;;;; file's functions directly either — see its own
;;;; *SUBSTITUTION-GROUP-HEADS-FN* hook variable, set by EVAL.LISP once
;;;; all three files are loaded, the same hook-variable idiom already
;;;; used there for *KIND-TEST-ANNOTATION-DERIVES-FROM-P*.

(in-package #:cl-xml-vocabularies/xsd)

(defvar *subst-group-index-cache*
  (host:make-hash-table* :test 'eq :weakness :key)
  "VOCABULARIES list (by EQ identity) -> its built transitive
   member-key -> (head-key ...) hash table. See file header for why
   EQ+weak is the right cache shape here.")

(defun %sg-qkey (uri local)
  "The index's \"uri|local\" key. CONCATENATE, not FORMAT: the key is made for
   every probe of a non-empty index, and FORMAT's string stream was 41.5% of
   iTunes's validation (internal record of 2026-11-30 S1)."
  (concatenate 'string (or uri "") "|" local))

(defvar *vocabulary-closure-cache*
  (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Vocabulary list -> its VOCABULARY-IMPORT-CLOSURE, by the list's EQ
   identity, weak on it like *SUBST-GROUP-INDEX-CACHE*.")

(defun %cached-under-scope (cache vocabularies compute)
  "The value COMPUTE answers for the list VOCABULARIES, from CACHE (weak,
   keyed by the list's identity) when it was computed under the
   vocabulary scope bound NOW, and computed afresh and stored otherwise.

   Both things cached this way — a list's import closure, its
   substitution-group index — resolve an imported namespace through
   FIND-VOCABULARY, so they are functions of the list AND of the scope:
   the same list asked where an imported namespace is not findable
   answers short. Keyed by the list alone until 2026-10-12, the first
   answer was kept for the list's life: a list first validated with its
   scope unbound stayed invalid once the scope was bound (`element m is
   not permitted', its substitution-group head being in the imported
   namespace), and one first asked under its scope stayed valid outside
   it. Measured over the gate's corpus stages no list changes scope
   (0 of 674,156 calls), so no outcome moved; a caller that keeps a list
   across scopes — a test, a probe — was answered by history.

   What this does not see: a vocabulary walked FURTHER after the answer
   was cached (a second document merged into its namespace), and, with
   no scope bound, a change to the image registry."
  (let ((entry (gethash vocabularies cache)))
    (if (and entry (eq (car entry) *vocabulary-scope*))
        (cdr entry)
        (cdr (setf (gethash vocabularies cache)
                   (cons *vocabulary-scope* (funcall compute)))))))

(defun vocabulary-import-closure (vocabularies)
  "VOCABULARIES and every vocabulary they import, transitively
   (XSD-VOCABULARY-IMPORTS, namespace URIs resolved through
   FIND-VOCABULARY): the schema's components include what it imports.
   The schema for XSLT 3.0 imports the schema for schemas, so an inline
   xs:schema's facets (xs:enumeration …, members of the abstract xs:facet)
   and their own declarations live in a vocabulary the caller never
   listed. Until 2026-10-06 VALIDATE-INSTANCE searched the listed ones
   alone, found the member but not its declaration, and rejected every
   facet (XSLT30TS catalog-005b, catalog-009).

   Cached by the input list's identity AND the scope it was asked under
   (%CACHED-UNDER-SCOPE), so the closure is one list object per input
   list and scope, and SUBST-GROUP-INDEX's own cache keeps working."
  (%cached-under-scope
   *vocabulary-closure-cache* vocabularies
   (lambda ()
     (let ((seen '()))
       (labels ((visit (v)
                  (unless (member v seen :test #'eq)
                    (push v seen)
                    (dolist (uri (xsd-vocabulary-imports v))
                      (let ((imported (find-vocabulary uri)))
                        (when imported (visit imported)))))))
         (mapc #'visit vocabularies))
       (nreverse seen)))))

(defun %sg-build-index (vocabularies)
  "The transitive closure, unchanged in algorithm from the validator's
   original SUBST-HEADS: pass 1 links each element with a
   substitutionGroup= ref to its DIRECT head; pass 2 closes the graph,
   bounded by table size so a malformed schema's cycle terminates
   instead of spinning."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (vocab vocabularies)
      (maphash
       (lambda (name velt)
         ;; substitutionGroup is a LIST of QNames in XSD 1.1 — every one
         ;; a direct head. Read as one QName until 2026-10-06, so the
         ;; XSLT 3.0 schema's xsl:variable (`xsl:declaration
         ;; xsl:instruction') was in neither group, and every stylesheet
         ;; with a variable was invalid against it (XSLT30TS catalog-005b:
         ;; 6179 documents; catalog-009).
         (let ((ref (xsd-vocab-element-substitution-group-ref velt)))
           (dolist (token (and ref (split-whitespace ref)))
             (multiple-value-bind (prefix head-local) (split-qname token)
               ;; with the bindings of the declaration's own element (its
               ;; record's, REFERENCE-BINDINGS; internal record of 2026-11-24, decision of 2026-11-24):
               ;; resolved here, at validation, with no document in hand,
               ;; the head read the vocabulary's merged table
               (let ((head-vocab (with-document-bindings (velt)
                                   (resolve-ref-target-vocab prefix vocab))))
                 (when head-vocab
                   (pushnew (%sg-qkey (xsd-vocabulary-uri head-vocab) head-local)
                            (gethash (%sg-qkey (xsd-vocabulary-uri vocab) name) table)
                            :test #'equal)))))))
       (xsd-vocabulary-elements vocab)))
    (loop repeat (max 1 (hash-table-count table))
          for changed = nil
          do (maphash
              (lambda (member heads)
                (dolist (h heads)
                  (dolist (hh (gethash h table))
                    (unless (member hh (gethash member table) :test #'equal)
                      (push hh (gethash member table))
                      (setf changed t)))))
              table)
          while changed)
    table))

(defun subst-group-index (vocabularies)
  "The transitive member-key -> (head-key ...) table for VOCABULARIES,
   built once per list and scope (%CACHED-UNDER-SCOPE: a head in another
   namespace is found through the scope). Callers query it with
   SUBST-GROUP-HEADS-OF, never by reading the table directly — the
   table's shape (string keys, string-list values) is this file's own
   choice and not a contract."
  (%cached-under-scope *subst-group-index-cache* vocabularies
                       (lambda () (%sg-build-index vocabularies))))

(defun subst-group-heads-of (index uri local)
  "All TRANSITIVE substitution-group heads of the element Q{URI}LOCAL
   in INDEX (from SUBST-GROUP-INDEX), as a list of \"uri|local\"
   strings — empty if the element declares no substitutionGroup, or
   declares one this index's vocabularies cannot resolve."
  (gethash (%sg-qkey uri local) index))

(defun element-in-substitution-group-p (vocabularies member-uri member-local
                                        head-uri head-local &optional index)
  "Is Q{MEMBER-URI}MEMBER-LOCAL the HEAD itself, or (transitively) a
   member of its substitution group, given VOCABULARIES? The single
   predicate all three consumers (validator, instance-of, patterns)
   should call — DIRECT-OR-TRANSITIVE identity is folded in here so no
   caller needs its own \"or is it literally the head\" check.
   INDEX, when given, is VOCABULARIES' SUBST-GROUP-INDEX, already asked
   (the validator asks it once per content-model match); an EMPTY index
   answers no without a key made (internal record of 2026-12-01: the probe on every missed
   alternative of a choice, keys through FORMAT and the weak table's lock
   each time, was two-thirds of iTunes's validation, for a schema with no
   substitution group at all)."
  (or (and (equal (or member-uri "") (or head-uri "")) (equal member-local head-local))
      (let ((index (or index (subst-group-index vocabularies))))
        (and (plusp (hash-table-count index))
             (member (%sg-qkey head-uri head-local)
                     (subst-group-heads-of index member-uri member-local)
                     :test #'equal)))))

(defun %global-element-decl (vocabularies uri local)
  "The top-level element declaration Q{URI}LOCAL among VOCABULARIES, or NIL."
  (loop for v in vocabularies
        for registry = (and (equal (xsd-vocabulary-uri v) (or uri "")) (xsd-vocabulary-registry v))
        for decl = (and registry (find-element registry (make-qname (or uri "") local)))
        when decl return decl))

(defun %derivation-methods (type ancestor)
  "The derivation methods (:extension / :restriction) on the way from TYPE
   up its base chain to ANCESTOR, or NIL when TYPE is ANCESTOR or never
   reaches it. A simple type's step is a restriction."
  (loop with methods = '()
        for ty = type then base
        for base = (and ty (xsd-type-base ty))
        while (and ty (not (eq ty ancestor)))
        do (push (if (typep ty 'xsd-complex-type)
                     (xsd-complex-type-derivation-method ty)
                     :restriction)
                 methods)
        when (or (null base) (eq base ty)) return nil
        finally (return methods)))

(defun schema-element-test-admits-p (vocabularies uri local head-uri head-local nilled-p)
  "XPath 3.1 §2.5.5.4's conditions on the DECLARATION that a candidate
   element named Q{URI}LOCAL is judged by, under schema-element(HEAD),
   beyond the name and type tests: that declaration is not abstract; when
   it is not nillable the candidate is not nilled (NILLED-P); and unless it
   IS the head, it is in the head's ACTUAL substitution group — the head's
   {disallowed substitutions} exclude `substitution', and no derivation
   step from the member's type to the head's is blocked by the head's
   {disallowed substitutions} or its type's {prohibited substitutions}
   (XSD 1.1 Part 1 §3.3.6.3). True when either declaration is not in
   scope: those cases are the name test's, unchanged. Membership itself
   stays ELEMENT-IN-SUBSTITUTION-GROUP-P's, which the validator and
   patterns share; this narrows only schema-element() (2026-10-02, QT3
   substitution-003/006/010/011)."
  (let ((decl (%global-element-decl vocabularies uri local)))
    (or (null decl)
        (and (not (element-decl-abstract decl))
             (or (element-decl-nillable decl) (not nilled-p))
             (or (and (equal (or uri "") (or head-uri "")) (equal local head-local))
                 (let ((head (%global-element-decl vocabularies head-uri head-local)))
                   (or (null head)
                       (let* ((head-type (element-decl-type head))
                              (blocked (append (element-decl-block head)
                                               (and (typep head-type 'xsd-complex-type)
                                                    (xsd-complex-type-prohibited-substitutions head-type)))))
                         (and (not (member :substitution (element-decl-block head)))
                              (null (intersection (%derivation-methods (element-decl-type decl) head-type)
                                                  blocked)))))))))))

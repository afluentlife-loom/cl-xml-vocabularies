;;;; define-vocabulary.lisp — The schema-driven vocabulary macro.
;;;;
;;;; define-schema-vocabulary is the headline macro this module
;;;; was built for: read an s-xsd schema at compile time, walk it,
;;;; emit a define-xml-vocabulary call whose :exports are derived
;;;; from every top-level type / element / attribute in the target
;;;; namespace. Also binds the walked registry to a *registry* var
;;;; in the created package, so runtime code can introspect.
;;;;
;;;; This is Stage 1 of the three-stage schema-vocabulary plan from
;;;; design_typed_uris_and_atoms.md §"Implementation plan":
;;;;
;;;;   Stage 1 — schema-derived symbols (this file)
;;;;   Stage 2 — facet validators on the registry entries
;;;;   Stage 3 — typed constructors per element + content-model checks
;;;;
;;;; Stage 1 alone is a useful experiment: it replaces hand-curated
;;;; export lists with schema-derived ones. Everything we currently
;;;; spell out in e.g. cl-xmlns-svg's exports becomes one line:
;;;;
;;;;   (define-schema-vocabulary svg :schema #P"svg.s-xsd" :uri ...)

(in-package #:cl-xml-vocabularies/xsd)

;;; ===================================================================
;;; s-xsd Lisp-tree attribute helpers
;;; ===================================================================
;;;
;;; Two small helpers that walk an s-xsd Lisp tree (the form produced
;;; by reading `#X(xs:schema ...)` source). Used by extract-target-
;;; namespace below to peek at the schema's root attributes before
;;; the full walk runs.
;;;
;;; Step C bite 9 absorbed these from walker.lisp when that file was
;;; deleted. The previous walker.lisp's deep-walk internals were dead
;;; after bite 8's consumer migration; these helpers were the only
;;; load-bearing pieces left.

(defun element-attrs (elt)
  "Return the attribute alist of an s-xsd element ELT, or NIL if
   none. ELT is `(TAG [ATTRS] CHILDREN*)`. Attribute lists are
   identified via cl-xml-xmlns:attribute-list-p — the same
   discrimination logic the s-xml DOM builder uses."
  (let ((rest (cdr elt)))
    (when (cl-xml-xmlns:attribute-list-p (car rest))
      (car rest))))

(defun attr-value (attrs symbol-or-local-name)
  "Look up an attribute value in an s-xsd alist. Accepts either a
   symbol (matched by EQ) or a local-name string (matched by
   symbol-name). The string form lets callers work for both
   `xs:name` and bare `name` attribute keys — different schemas
   prefix differently.

   A string also matches a STRING key, the shape EMIT-SEXP gives an
   unqualified attribute (targetNamespace, name), so
   EXTRACT-TARGET-NAMESPACE reads an EMIT-SEXP schema; it never matches
   a namespace declaration's key (an xmlns-package symbol, named by its
   prefix: a prefix is not an attribute) (internal record of 2026-11-09)."
  (cond
    ((symbolp symbol-or-local-name)
     (cdr (assoc symbol-or-local-name attrs :test #'eq)))
    ((stringp symbol-or-local-name)
     (cdr (assoc symbol-or-local-name attrs
                 :test (lambda (needle cand)
                         (cond ((stringp cand) (string= needle cand))
                               ((s-xml-declaration-key-p cand) nil)
                               ((symbolp cand) (string= needle (symbol-name cand))))))))))

;;; ===================================================================
;;; Reading a schema — pathname or literal form
;;; ===================================================================

(defun read-schema (source)
  "Resolve SOURCE to an s-xsd tree.

     pathname → read file contents under `:xs` namespace context
                (so #X resolves xs: / xsd: prefixes correctly)
     list     → return as-is (literal s-xsd tree, useful for tests)

   Anything else signals an error. Called at macroexpansion time."
  (etypecase source
    (pathname
     (unless (probe-file source)
       (error "define-schema-vocabulary: schema file ~S does not exist"
              source))
     (cl-xml-xmlns:with-namespace-context :xs
       (with-open-file (in source :direction :input)
         (read in))))
    (string
     ;; A raw string — assume it's s-xsd source text
     (cl-xml-xmlns:with-namespace-context :xs
       (read-from-string source)))
    (cons
     source)))

;;; ===================================================================
;;; Collecting exportable names from a walked registry
;;; ===================================================================

(defun hash-keys (ht)
  "Collect a hashtable's keys as a list — convenience used by the
   export-name walker. Not exported; private to this file."
  (loop for k being the hash-keys of ht collect k))

(defun anonymous-synthetic-name-p (name)
  "True iff NAME is an anonymous-type synthetic name produced by
   bites 7.5/7.6 (`__anon-...`). Such names are internal — they
   shouldn't appear in vocabulary export lists."
  (and (stringp name)
       (>= (length name) 7)
       (string= name "__anon-" :end1 7)))

(defun collect-target-namespace-names (vocab target-ns)
  "Return a list of LOCAL-NAME strings for every top-level type /
   element / attribute declared in VOCAB whose target-namespace
   equals TARGET-NS. Attribute groups and groups are excluded —
   they're schema-internal, not instance-author-facing symbols
   (users writing an instance document don't say `html:commonAttrs`,
   they say `html:id`).

   Step C bite 8 (sub-arc 4 consumer migration): rewritten to
   enumerate vocab.simple-types / complex-types / elements /
   attributes hashtables directly, instead of the previous
   xsd-registry-based enumeration. Filters out anonymous synthetic
   names (bite 7.5/7.6 conventions) since those are internal.

   Returns a deduplicated, order-preserving list. Deduplication
   matters because a schema can legally declare an element and a
   type with the same local name; both would want the same symbol
   in the vocabulary package."
  (let ((names '())
        (seen (make-hash-table :test 'equal)))
    (flet ((take (local)
             (when (and local
                        (not (anonymous-synthetic-name-p local))
                        (not (gethash local seen)))
               (setf (gethash local seen) t)
               (push local names))))
      ;; Only enumerate when the vocab's URI matches TARGET-NS.
      ;; (For consumers passing a vocab walked from a single-namespace
      ;; schema, the match is universal; the check guards against
      ;; future cross-namespace consumer paths.)
      (when (equal target-ns (xsd-vocabulary-uri vocab))
        (dolist (k (hash-keys (xsd-vocabulary-simple-types vocab)))
          (take k))
        (dolist (k (hash-keys (xsd-vocabulary-complex-types vocab)))
          (take k))
        (dolist (k (hash-keys (xsd-vocabulary-elements vocab)))
          (take k))
        (dolist (k (hash-keys (xsd-vocabulary-attributes vocab)))
          (take k))))
    (nreverse names)))

(defun extract-target-namespace (tree)
  "Pull the targetNamespace attribute from the root xs:schema, or
   NIL when absent.

   No-targetNamespace schemas (S1000D, DocBook, JATS, DITA in
   some configurations) are valid; the macro layer synthesises
   a per-package URN via synthesise-no-target-ns-uri to keep
   each no-name vocab EQ-distinct from every other and isolate
   their namespace packages from each other."
  (let ((attrs (and (consp tree) (element-attrs tree))))
    (attr-value attrs "targetNamespace")))

(defun synthesise-no-target-ns-uri (full-name)
  "Mint a synthetic URN for a schema that lacks targetNamespace.

   Convention:
     urn:x-cl-xml-vocabularies:no-target-ns:<full-package-name>

   Properties:
   - urn:x- prefix marks the URN as synthetic / private.
   - cl-xml-vocabularies segment names the framework that minted it.
   - no-target-ns segment makes the origin self-evident in debug
     output and stack traces.
   - <full-package-name> is unique per vocabulary by ASDF / CL
     convention, so two no-target-ns vocabs in the same image get
     EQ-distinct URNs and never pollute each other.

   CL-namespace isolation is unaffected: the walker still interns
   schema-derived names only into the vocabulary's own CL package,
   never into cl: / sb-ext: / etc."
  (format nil "urn:x-cl-xml-vocabularies:no-target-ns:~A" full-name))

;;; ===================================================================
;;; The macro
;;; ===================================================================

(defmacro define-schema-vocabulary (short-name
                                    &key full-name schema schema-form uri)
  "Define a vocabulary package whose :exports list is derived from
   an s-xsd schema.

   SHORT-NAME — a symbol (becomes the package nickname).
   FULL-NAME  — the full reverse-domain package name string.
   SCHEMA     — pathname to an s-xsd file; OR
   SCHEMA-FORM — a literal s-xsd tree (useful for inline / tests).
                 Exactly one of SCHEMA / SCHEMA-FORM must be given.
   URI        — the schema's target namespace URI.

   The macro:
     1. Reads the schema (or uses SCHEMA-FORM as-is).
     2. Walks it into a registry at compile time.
     3. Emits a cl-xml-xmlns:define-xml-vocabulary call whose
        :exports are the local names of every top-level type /
        element / attribute in the target namespace.
     4. At load time, re-walks the schema and binds the runtime
        registry to the package's *REGISTRY* variable (exported).

   The double-walk (compile + load) costs one parse; negligible.
   It ensures the exports list is a compile-time literal (required
   by define-xml-vocabulary) AND the registry is a live object at
   runtime (required for introspection).

   No-targetNamespace handling:
     If the schema has no targetNamespace AND the user does not
     supply :URI, the framework synthesises a per-package URN
     (urn:x-cl-xml-vocabularies:no-target-ns:<full-name>). This
     keeps two no-target-ns vocabs in the same image EQ-distinct
     and isolates their namespace packages. Real-world schemas
     that lack targetNamespace by convention (S1000D, DocBook,
     DITA in some configurations) walk through this path.

   Errors at compile time for missing schema files or malformed
   schemas (raised by walk-schema)."
  (assert (or schema schema-form)
          (schema schema-form)
          "define-schema-vocabulary: must supply :SCHEMA or :SCHEMA-FORM")
  (assert (not (and schema schema-form))
          (schema schema-form)
          "define-schema-vocabulary: :SCHEMA and :SCHEMA-FORM are mutually exclusive")
  ;; Both :SCHEMA and :SCHEMA-FORM evaluate at macroexpansion time:
  ;;   :SCHEMA-FORM '(schema …) — the literal s-xsd tree, quoted
  ;;   :SCHEMA #P"path/to/foo.xsd" — pathname literal (self-eval)
  ;;   :SCHEMA "path/to/foo.xsd" — string literal (self-eval)
  ;;   :SCHEMA (schema-pathname "descript") — function call (eval'd)
  ;;   :SCHEMA *my-schema-pathname* — symbol value (eval'd)
  ;; Eval-always lets callers compute the path however they like
  ;; without losing the literal-friendly cases (pathnames and
  ;; strings are self-evaluating).
  (let* ((source (cond (schema (eval schema))
                       (schema-form (eval schema-form))))
         ;; Source-type dispatch:
         ;;   pathname to .xsd / .xml file → cxml-stp parse path
         ;;     (preserves XML semantics, handles 5000-line schemas
         ;;     reliably; no #X-reader requirement on the file)
         ;;   pathname to Lisp s-xsd file → read as Lisp form
         ;;   literal cons → use as-is
         ;;   string → resolve as pathname
         ;; XSD-file path returns a vocabulary directly (parsed +
         ;; walked); Lisp-form path returns an s-xsd tree that the
         ;; macro then walks. Both end with the same post-walk
         ;; pipeline — the dispatch is purely about the front end.
         (xsd-file-p
           (and (pathnamep source)
                (member (pathname-type source) '("xsd" "xml")
                        :test #'string-equal)))
         (tree (cond
                 (xsd-file-p nil)         ; deferred — parsed during walk
                 (t (read-schema
                      (cond ((pathnamep source) source)
                            ((stringp source) (pathname source))
                            (t source))))))
         (derived-target
           (cond
             ;; Lisp-tree path: peek at root attributes via the
             ;; existing s-xsd helper.
             ((not xsd-file-p) (extract-target-namespace tree))
             ;; XSD-file path: parse the file once for compile-time
             ;; URI extraction. The walker re-parses at walk time
             ;; (cheap relative to the cost we're saving by not
             ;; round-tripping the whole tree through s-xml).
             (t (let* ((doc (cl-xml-vocabularies/dom:parse-xml (pathname source)))
                       (root (cl-xml-vocabularies/dom:document-element doc))
                       (attr (find "targetNamespace"
                                   (cl-xml-vocabularies/dom:axis-attribute root)
                                   :key #'cl-xml-vocabularies/dom:local-name
                                   :test #'string=)))
                  (and attr (cl-xml-vocabularies/dom:string-value attr))))))
         ;; URI the user gave should match the schema's
         ;; targetNamespace if both are present — if they
         ;; disagree, loudly refuse rather than letting silent
         ;; drift between package → URI mapping and the schema.
         ;; If derived-target is NIL (no-target-ns schema), :URI
         ;; supplies the override and no mismatch is possible.
         (_ (when (and uri derived-target
                       (not (string= uri derived-target)))
              (error "define-schema-vocabulary: :URI ~S doesn't match ~
                      schema's targetNamespace ~S"
                     uri derived-target)))
         ;; Resolution order:
         ;;   1. user-supplied :URI (explicit override)
         ;;   2. schema's targetNamespace (the common case)
         ;;   3. synthesised URN per the no-target-ns convention
         (target (or uri
                     derived-target
                     (synthesise-no-target-ns-uri full-name)))
         ;; The walker also needs to know the target URI when the
         ;; schema lacks one — it would otherwise create a
         ;; vocabulary keyed at "" (empty string), and a second
         ;; no-target-ns walk in the same image would collide on
         ;; the same empty key. Threading TARGET via the override
         ;; argument keeps each vocab keyed by its synthesised URN.
         (override-for-walker (and (null derived-target) target))
         ;; Step C bite 8 (sub-arc 4 consumer migration): walk via
         ;; walk-xsd-form (symbol-walker through Step A's sxml-
         ;; navigator). Returns a vocab whose per-vocab xsd-registry
         ;; is fully populated by walk-completion (types via
         ;; canonicalisation, elements/attributes via
         ;; populate-vocab-* helpers).
         ;;
         ;; Unregister the vocab keyed at TARGET — repeated
         ;; macroexpansion (test runs, hot-reload) shouldn't see
         ;; stale state on the vocab being defined. We DON'T
         ;; globally clear the registry: that would clobber other
         ;; vocabularies (e.g. sibling S1000D document-type schemas
         ;; loaded earlier in the same image).
         ;;
         ;; The vocabulary's own package is made TARGET's home first,
         ;; as Stage A below makes it (the same pair again there, a
         ;; no-op), so the walk's ENSURE-VOCABULARY finds it. Until
         ;; internal record of 2026-11-06 S3 the walk ran before any package had TARGET,
         ;; registered a fresh XSD-NS-n for it, and Stage A then
         ;; re-pointed TARGET to its own package, leaving XSD-NS-n's
         ;; reverse entry claiming a URI that no longer found it — every
         ;; DEFINE-SCHEMA-VOCABULARY compiled or evaluated (xsd-test 16,
         ;; cl-s1000d-v6 and cl-ooxml 4), the one forward re-point
         ;; CL-XML-XMLNS:REGISTER-NAMESPACE would otherwise refuse.
         (vocab (progn (eval `(cl-xml-xmlns:define-xml-vocabulary ,short-name
                                :full-name ,full-name
                                :uri ,target
                                :exports ()))
                       (unregister-vocabulary target)
                       (cond
                         (xsd-file-p
                          (walk-xsd-pathname
                            source
                            :target-namespace-override override-for-walker))
                         (t
                          (walk-xsd-form
                            tree
                            :target-namespace-override override-for-walker)))))
         (export-names (collect-target-namespace-names vocab target))
         ;; Capture a source-for-rewalk form that can stand as a
         ;; Lisp expression at load time.
         (schema-source-form
           (cond
             ;; Pathname argument: re-read the file at load time
             ((pathnamep source) `',source)
             ;; Literal tree: embed as a quoted literal
             (t `',source))))
    (declare (ignore _))
    `(progn
       ;; Stage A — create the package and its export set. Mirror
       ;; what the hand-written define-xml-vocabulary call does, so
       ;; downstream code using :PRIMARY-PACKAGE etc. Just Works.
       (cl-xml-xmlns:define-xml-vocabulary ,short-name
         :full-name ,full-name
         :uri ,target
         :exports ,export-names)

       ;; Stage B — at load time:
       ;;   1. re-walk the schema via walk-xsd-form (one parse; cheap);
       ;;   2. bind the runtime per-vocab xsd-registry to *REGISTRY*
       ;;      so existing introspection code keeps working;
       ;;   3. install CLOS classes (via MOP) for every complex type;
       ;;   4. install element functions — calling `html:person`
       ;;      becomes a fresh `make-instance` of its type class.
       (eval-when (:load-toplevel :execute)
         (let* ((pkg (find-package ,full-name))
                (registry-sym (intern "*REGISTRY*" pkg))
                ;; Source-type-aware re-walk: XSD files go through
                ;; walk-xsd-pathname (cxml-stp); Lisp s-xsd files
                ;; and inline literal forms go through read-schema
                ;; → walk-xsd-form. The dispatch boolean is folded
                ;; in at macroexpansion time, so this branch is
                ;; statically resolved.
                (runtime-vocab
                  (progn (unregister-vocabulary ,target)
                         ,(if xsd-file-p
                              `(walk-xsd-pathname
                                 ,schema-source-form
                                 :target-namespace-override
                                 ,override-for-walker)
                              `(walk-xsd-form
                                 (read-schema ,schema-source-form)
                                 :target-namespace-override
                                 ,override-for-walker))))
                (runtime-registry (xsd-vocabulary-registry runtime-vocab)))
           (setf (symbol-value registry-sym) runtime-registry)
           (export registry-sym pkg)
           (install-xsd-clos-classes runtime-registry pkg)
           (install-element-functions runtime-registry pkg)))
       ',short-name)))

;;;; dom-to-clos.lisp — Convert s-xml-form trees into schema-derived
;;;;                     CLOS instances.
;;;;
;;;; The bridge from "we parsed the XML and got symbol-tagged trees"
;;;; to "we have CLOS instances of the right CT_* classes with their
;;;; attributes and children populated."
;;;;
;;;; Inputs:
;;;;   s-xml-form: (NAME-SYMBOL ATTRS-ALIST CHILDREN ...)
;;;;     produced by parse-to-symbol-tree
;;;;   target-class: a CLOS class to instantiate (the CT_* class)
;;;;
;;;; Output:
;;;;   A CLOS instance of TARGET-CLASS with:
;;;;   - Attribute slots populated from ATTRS-ALIST
;;;;   - 'content slot populated with recursively-converted children
;;;;     (for :element-only / :mixed content types)
;;;;   - 'simple-content slot populated with text content (for :simple)
;;;;
;;;; Type resolution for child elements:
;;;;   The schema's complex-type content-model is walked to find the
;;;;   matching element-decl by name. The element-decl's type tells
;;;;   us which CT_* class to instantiate for the child.
;;;;
;;;; Limitations (first-cut, addressable as needed):
;;;;   - Substitution groups not yet handled (children matching a
;;;;     substitution-group head are looked up by exact name only;
;;;;     substitution-group resolution is future work).
;;;;   - Wildcards (xs:any) treat unmatched children as raw s-xml.
;;;;   - When parent's content-model has nested choice/sequence/all,
;;;;     we walk the full particle tree to find the element-decl.
;;;;     Doesn't enforce content-model constraints (occurrences,
;;;;     ordering) — just finds the type.

(in-package #:cl-xml-vocabularies/xsd)

;;; ===================================================================
;;; Particle-tree walking — find element-decl by local name
;;; ===================================================================

(defun walk-particle-for-element-decl (particle local-name)
  "Walk PARTICLE's term recursively; return the xsd-element-decl
   whose qname's local-name matches LOCAL-NAME, or NIL if none.
   Inner model-groups are walked transparently — sequence / choice /
   all are all flattened for lookup purposes."
  (let ((term (and particle (particle-term particle))))
    (typecase term
      (xsd-element-decl
       (when (equal (qname-local (element-decl-qname term)) local-name)
         term))
      (xsd-model-group
       (loop for child-particle in (model-group-particles term)
             for found = (walk-particle-for-element-decl
                            child-particle local-name)
             when found return found))
      (t nil))))

(defun walk-particle-for-element-decl-with-base (parent-complex-type local-name)
  "Walk PARENT-COMPLEX-TYPE's content-model — including any inherited
   particles from base types when derivation is :extension. Returns
   the matching xsd-element-decl, or NIL.

   XSD's derivation-by-extension means a derived type's effective
   content-model is its OWN particles PLUS the base type's particles.
   The walker has to ascend the base-chain to find inherited element
   decls (e.g. CT_PPr extends CT_PPrBase; pStyle, keepNext, etc. are
   declared on CT_PPrBase, not CT_PPr).

   Restriction-derived types DON'T inherit — their content-model is
   replaced, not augmented. So the walk stops at the first
   :restriction or non-extension derivation in the chain.

   Walks own → base → base's base → … until the chain ends or a
   non-extension derivation is hit. First match wins."
  (let ((ct parent-complex-type))
    (loop while ct do
          (let* ((cm (and (typep ct 'xsd-complex-type)
                          (xsd-complex-type-content-model ct)))
                 (found (and cm (walk-particle-for-element-decl
                                  cm local-name))))
            (when found (return-from walk-particle-for-element-decl-with-base
                          found))
            (setf ct
                  (and (typep ct 'xsd-complex-type)
                       (eq (xsd-complex-type-derivation-method ct) :extension)
                       (xsd-type-base ct)))))))

(defun find-child-element-class-in-type (parent-complex-type local-name
                                          target-package)
  "Look up the CLOS class for a child element with LOCAL-NAME inside
   PARENT-COMPLEX-TYPE. Walks the content-model's particle tree —
   including base-type particles inherited via :extension — to find
   the matching element-decl, then resolves its type to a class
   symbol in TARGET-PACKAGE.

   Returns (values CLASS COMPLEX-TYPE) — the class object and the
   xsd-complex-type for further recursion. Both NIL when no match.

   For :simple-content children (rare in OOXML body content but
   possible): returns NIL CLASS but the simple-type for typed-value
   parsing — caller decides how to handle."
  (let ((decl (walk-particle-for-element-decl-with-base
                parent-complex-type local-name)))
    (when decl
      (let* ((type (element-decl-type decl))
             (type-local (and type (qname-local (xsd-type-qname type))))
             (class (and type-local
                         (find-class
                           (find-symbol type-local target-package)
                           nil))))
        (values class type)))))

;;; ===================================================================
;;; The s-xml-form predicates
;;; ===================================================================

(defun s-xml-attrs-cell-p (cell)
  "An s-xml-form's 2nd element is the attrs alist when it's a list
   of dotted pairs whose CARs are symbols OR strings OR (URI . LOCAL)
   conses.

   - Symbol key: vocab-resolved attribute (the typical case).
   - String key: empty-URI attribute (no namespace declared).
   - Cons (URI . LOCAL) key: foreign-namespace attribute the SAX
     builder couldn't resolve to a vocab package, but whose URI is
     preserved so the serialiser can recover the right xmlns prefix.

   Empty list (NIL) returns T — represents the empty-attrs case
   from the SAX builder."
  (and (listp cell)
       (every (lambda (entry)
                (and (consp entry)
                     (let ((k (car entry)))
                       (or (symbolp k)
                           (stringp k)
                           ;; (URI . LOCAL) cons — both strings.
                           (and (consp k)
                                (stringp (car k))
                                (stringp (cdr k)))))))
              cell)))

(defun s-xml-element-p (form)
  "True when FORM is an s-xml-form element. The name (CAR) may be:
     - a symbol (vocab-resolved tag, the typical case),
     - a string (no-namespace tag), or
     - a cons (URI . LOCAL-NAME) (foreign-namespace tag whose URI
       didn't resolve to a registered vocabulary at parse time but
       was preserved for round-trip emission)."
  (and (consp form)
       (or (symbolp (car form))
           (stringp (car form))
           (and (consp (car form))
                (stringp (caar form))
                (stringp (cdar form))))))

(defun s-xml-element-local-name (form)
  "Extract the local-name string from an s-xml-form element's CAR,
   regardless of whether it's a symbol, plain string, or
   (URI . LOCAL) cons."
  (let ((c (car form)))
    (cond
      ((symbolp c) (symbol-name c))
      ((stringp c) c)
      ((and (consp c) (stringp (cdr c))) (cdr c))
      (t (princ-to-string c)))))

(defun s-xml-attrs (form)
  "Return ATTRS alist from an s-xml-form element, or NIL."
  (let ((rest (cdr form)))
    (when (and rest (s-xml-attrs-cell-p (car rest)))
      (car rest))))

(defun s-xml-children (form)
  "Return the children (text strings + child s-xml-form elements)
   in document order."
  (let ((rest (cdr form)))
    (cond
      ((and rest (s-xml-attrs-cell-p (car rest))) (cdr rest))
      (t rest))))

;;; ===================================================================
;;; Attribute population
;;; ===================================================================

(defun attr-key-name (key)
  "Coerce an attribute key — symbol / string / (URI . LOCAL) cons
   — to its local-name string for slot-name matching."
  (cond
    ((symbolp key) (symbol-name key))
    ((stringp key) key)
    ((and (consp key) (stringp (cdr key))) (cdr key))
    (t (princ-to-string key))))

(defun populate-attribute-slots (instance attrs target-package)
  "For each (attr-key . value) in ATTRS, find the corresponding
   slot in INSTANCE's class and set its value, OR capture into
   extension-attrs with the original key preserved.

   Slot-matching policy:
     - Symbol-keyed attrs (vocab-resolved): match by symbol's
       local-name; if matched, set the slot.
     - Cons-keyed (URI . LOCAL) attrs (foreign-namespace, e.g.
       r:id, w14:paraId): NEVER slot-matched. Always go to
       extension-attrs, preserving the original (URI . LOCAL)
       cons. Reason: matching by local-name alone loses the URI;
       on emit the slot would re-serialise with the *class's*
       package prefix (e.g. r:id → w:id), producing invalid XML
       that consumers like Word reject.

       The schema may HAVE declared an attribute via
       <xs:attribute ref=\"r:id\"/>, generating a class slot
       named 'id'. That slot is reachable for programmatic
       construction (make-instance + :id), but during round-
       trip parsing we don't fill it from the foreign-namespace
       value because the slot's package-prefix would shadow the
       original namespace at emit time.
     - String-keyed attrs (no namespace): match by local-name as
       for symbol-keyed; otherwise extension-attrs.

   Round-trip fidelity for r:id, w14:paraId, xml:space, etc. is
   maintained by the extension-attrs path."
  (let* ((cls (class-of instance))
         (extension-sym 'extension-attrs)
         (extension-list nil))
    (closer-mop:finalize-inheritance cls)
    ;; the ATTRIBUTE slots: a document attribute named `content' is never
    ;; the engine's content slot (internal record plan-0383; it was, by local name, while
    ;; the engine's slots were named in TARGET-PACKAGE)
    (let ((slots (remove-if (lambda (s)
                              (member (closer-mop:slot-definition-name s)
                                      '(content simple-content extension-attrs)))
                            (closer-mop:class-slots cls))))
      (dolist (cell attrs)
        (let ((key (car cell))
              (value (cdr cell)))
          (cond
            ;; Cons-keyed (URI . LOCAL) → always extension-attrs
            ;; (preserves URI for round-trip emit).
            ((and (consp key) (stringp (car key)))
             (push (cons key value) extension-list))
            ;; Symbol-keyed but FROM A DIFFERENT PACKAGE than the
            ;; target's wml/etc. → treat as foreign-namespace too.
            ;; (Auto-registered import packages — e.g. relationships —
            ;; produce symbols like xsd-ns-48:|id| that match a class
            ;; slot named 'id' by local-name only. Slot-matching loses
            ;; the namespace identity; on emit the slot serialises
            ;; with the class's package prefix (w:id) instead of the
            ;; original (r:id), producing invalid XML.)
            ((and (symbolp key)
                  (not (eq (symbol-package key) target-package)))
             (push (cons key value) extension-list))
            ;; Symbol-from-target-package or string → match by local-name.
            (t
             (let* ((attr-name (attr-key-name key))
                    (slot (find attr-name slots
                                :key (lambda (s)
                                       (symbol-name
                                         (closer-mop:slot-definition-name s)))
                                :test #'equal)))
               (cond
                 (slot
                  (setf (slot-value instance
                                    (closer-mop:slot-definition-name slot))
                        value))
                 (t
                  (push (cons key value) extension-list)))))))))
    (when (and extension-sym extension-list)
      (setf (slot-value instance extension-sym)
            (nreverse extension-list)))))

;;; ===================================================================
;;; Element-name map (parse-time projection)
;;; ===================================================================
;;;
;;; XSD allows multiple element-decls in a parent's content-model to
;;; share the same complex type. CT_PPrBase declares 33 children whose
;;; types collapse into about a dozen distinct classes: keepNext,
;;; widowControl, suppressLineNumbers, pageBreakBefore are all
;;; CT_OnOff; pStyle, divId, kinsoku are all CT_String; etc.
;;;
;;; At DOM→CLOS time we know exactly which element-decl produced each
;;; instance (we just walked it). At CLOS→DOM time, given only an
;;; instance, we can't recover that information from the instance's
;;; class alone — multiple element-decls share the class.
;;;
;;; Per the topic-map invariant (memory/design_actors_in_multi_
;;; networks.md): the "what element-name this instance was parsed
;;; under" is parse-context, not intrinsic identity. It belongs in
;;; a separate map keyed by instance identity, populated at parse
;;; time, consulted at emit time.
;;;
;;; Implementation: a global weak hash-table mapping CLOS instance
;;; → element-name string. Populated by S-XML-ELEMENT-TO-CLOS as
;;; instances are constructed; consulted by CHILD-ELEMENT-NAME as
;;; children are emitted; falls back to the content-model walker
;;; when an instance was constructed by user code rather than parsed.

#+(or sbcl ccl)
(defvar *parsed-element-names*
  #+sbcl (make-hash-table :test 'eq :weakness :key)
  #+ccl  (make-hash-table :test 'eq :weak :key)
  "Maps parsed CLOS instance → its element local-name string.
   Weak-keyed so entries auto-clean as instances are GC'd.")

#-(or sbcl ccl)
(defvar *parsed-element-names* (make-hash-table :test 'eq)
  "Maps parsed CLOS instance → its element local-name string.
   On implementations without weak hash tables, this leaks; clear
   explicitly via CLEAR-PARSED-ELEMENT-NAMES after each parse cycle
   if memory matters.")

(defun record-parsed-element-name (instance local-name)
  "Record that INSTANCE was parsed as element <LOCAL-NAME>. Stored
   in the global parsed-element-name map so the serialiser can
   recover the disambiguated name on round-trip."
  (when (and instance local-name)
    (setf (gethash instance *parsed-element-names*) local-name))
  instance)

(defun lookup-parsed-element-name (instance)
  "Return the local-name string under which INSTANCE was parsed,
   or NIL if not recorded (e.g. user-constructed via make-instance)."
  (gethash instance *parsed-element-names*))

(defun clear-parsed-element-names ()
  "Reset the parsed-element-name map. Useful between parse cycles
   when not relying on weak-hash-table cleanup."
  (clrhash *parsed-element-names*))

;;; ===================================================================
;;; Top-level conversion
;;; ===================================================================

(defun s-xml-element-to-clos (s-xml-form parent-complex-type target-package)
  "Convert an s-xml-form element into a CLOS instance of the
   appropriate CT_* class.

   PARENT-COMPLEX-TYPE is the xsd-complex-type whose content-model
   declares this element. Used to resolve the element name to its
   class.

   TARGET-PACKAGE is the CL package where the schema's classes
   were installed.

   Returns the CLOS instance, or the raw s-xml-form when no class
   can be resolved (preserves the data — caller can decide what
   to do)."
  (let* ((name-sym (car s-xml-form))
         (local-name (s-xml-element-local-name s-xml-form))
         (attrs (s-xml-attrs s-xml-form))
         (children (s-xml-children s-xml-form))
         ;; A cons-headed form (URI . LOCAL) is a foreign-namespace
         ;; element whose URI didn't resolve to a registered vocab.
         ;; Such elements have no class in TARGET-PACKAGE; pass them
         ;; through verbatim and skip the class-lookup work.
         (foreign-element-p (consp name-sym)))
    (multiple-value-bind (class complex-type)
        (if foreign-element-p
            (values nil nil)
            (find-child-element-class-in-type
              parent-complex-type local-name target-package))
      (cond
        ((null class)
         ;; Unknown child — return s-xml as-is; caller can fall back.
         s-xml-form)
        (t
         (let ((instance (make-instance class)))
           ;; Record the parsed element-name so the serialiser can
           ;; disambiguate when multiple element-decls share this
           ;; class (e.g. keepNext / widowControl / suppressLineNumbers
           ;; all type CT_OnOff). Topic-map-invariant: the name is
           ;; parse-context, not intrinsic to the instance.
           (record-parsed-element-name instance local-name)
           (populate-attribute-slots instance attrs target-package)
           ;; Recursively convert children for element-only / mixed
           ;; content. For simple content, keep text in simple-content.
           (let ((ct (xsd-complex-type-content-type complex-type))
                 (content-sym 'content))
             (cond
               ((and (member ct '(:element-only :mixed))
                     content-sym
                     (find content-sym
                           (closer-mop:class-slots (class-of instance))
                           :key #'closer-mop:slot-definition-name))
                (setf (slot-value instance content-sym)
                      (loop for child in children
                            collect
                              (cond
                                ((stringp child) child)
                                ((s-xml-element-p child)
                                 (s-xml-element-to-clos
                                   child complex-type target-package))
                                (t child)))))
               ((eq ct :simple)
                (let ((sc-sym 'simple-content))
                  (when sc-sym
                    (setf (slot-value instance sc-sym)
                          (with-output-to-string (s)
                            (dolist (child children)
                              (when (stringp child)
                                (write-string child s))))))))))
           instance))))))

(defun s-xml-tree-to-clos (s-xml-tree vocabulary target-package
                           &key (skip-validation t))
  "Convert a top-level s-xml-form tree (the output of parse-to-
   symbol-tree) into a CLOS instance hierarchy.

   The root element's name is looked up in VOCABULARY's top-level
   element registry to find its type; subsequent descent is via
   parent-content-model lookup (s-xml-element-to-clos).

   Returns the root CLOS instance, or the raw tree if the root
   can't be resolved.

   SKIP-VALIDATION (default T): bypass the compiled-facet validators
   during slot population. Real-world documents (especially OOXML
   docx files written by Microsoft Word) may use representation
   conventions our validators don't model exactly (hexBinary in
   character-count, schema-extension attributes, etc.); the source
   has already been validated by its origin tool. To enforce
   validation pass NIL.

   Typical usage:
     (let ((tree (parse-to-symbol-tree #P\"document.xml\"
                  :namespace-rewrites cl-ooxml:*ooxml-strict-rewrites*)))
       (s-xml-tree-to-clos tree
         (find-vocabulary \"http://purl.oclc.org/ooxml/wordprocessingml/main\")
         (find-package \"com.afluentlife.ooxml.wml\")))"
  (let* ((root-name (symbol-name (car s-xml-tree)))
         (root-decl (gethash root-name (xsd-vocabulary-elements vocabulary)))
         (root-type-ref (and root-decl
                             (xsd-vocab-element-type-ref root-decl)))
         (root-type (and root-type-ref
                         (resolve-base-to-canonical-type
                           root-type-ref vocabulary)))
         (root-class (and root-type
                          (find-class
                            (find-symbol
                              (qname-local (xsd-type-qname root-type))
                              target-package)
                            nil))))
    (cond
      ((null root-class)
       (warn "s-xml-tree-to-clos: root element ~S has no resolvable class"
             root-name)
       s-xml-tree)
      (t
       (let ((*skip-slot-validation* skip-validation))
         ;; Build a synthetic parent-type from root-type so attribute
         ;; population + content recursion work uniformly.
       (let ((instance (make-instance root-class)))
         (populate-attribute-slots
           instance (s-xml-attrs s-xml-tree) target-package)
         (let ((ct (xsd-complex-type-content-type root-type))
               (content-sym 'content))
           (when (and (member ct '(:element-only :mixed))
                      content-sym
                      (find content-sym
                            (closer-mop:class-slots (class-of instance))
                            :key #'closer-mop:slot-definition-name))
             (setf (slot-value instance content-sym)
                   (loop for child in (s-xml-children s-xml-tree)
                         collect
                           (cond
                             ((stringp child) child)
                             ((s-xml-element-p child)
                              (s-xml-element-to-clos
                                child root-type target-package))
                             (t child))))))
         instance))))))

;;; ===================================================================
;;; Whole-document validation — harvest ALL violations, not the first
;;; ===================================================================
;;;
;;; The enforcing (setf slot-value-using-class) fails fast: it raises
;;; xsd-slot-validation-error on the first bad slot, so building an
;;; instance tree aborts at the first violation in the first element,
;;; masking every other. COLLECT-DOCUMENT-VIOLATIONS is the report-all
;;; sibling — the document-level analogue of COLLECT-TYPE-VIOLATIONS.
;;; It builds the tree with validation SKIPPED (so construction can't
;;; fail fast), then walks it, running each slot's SAME compiled
;;; validator and harvesting every failure via the issue collector.

(defun %instance-slot-violations (instance path issue)
  "Harvest every facet violation on INSTANCE's own slots — the same
   per-slot compiled-validator check the enforcing setf uses, collected
   rather than raised. PATH labels the element for messages."
  (let ((class (class-of instance)))
    (dolist (slot (closer-mop:class-slots class))
      (when (and (typep slot 'xsd-effective-slot-definition)
                 (slot-compiled-validator slot)
                 (closer-mop:slot-boundp-using-class class instance slot))
        (let ((value (closer-mop:slot-value-using-class class instance slot)))
          (multiple-value-bind (ok kind limit)
              (funcall (slot-compiled-validator slot) value)
            (declare (ignore ok))
            (when kind
              (funcall issue "~A/~A = ~S: facet ~(~A~) violated~@[ (limit ~A)~]"
                       path
                       (or (slot-xsd-name slot)
                           (closer-mop:slot-definition-name slot))
                       value kind limit))))))))

(defun %walk-document-violations (instance path target-package issue)
  "Harvest INSTANCE's slot violations, then recurse into its element
   children (the `content` slot list)."
  (%instance-slot-violations instance path issue)
  (let ((content-sym 'content))
    (when (and content-sym
               (slot-exists-p instance content-sym)
               (slot-boundp instance content-sym))
      (dolist (child (slot-value instance content-sym))
        (when (typep child 'standard-object)
          (%walk-document-violations
            child
            (format nil "~A/~A" path (class-name (class-of child)))
            target-package issue))))))

(defun collect-document-violations (s-xml-tree vocabulary target-package)
  "Validate a whole document and report EVERY facet violation across
   all elements and attributes, not just the first. Builds the instance
   hierarchy with slot validation skipped (so construction can't fail
   fast on the first bad slot), then walks it harvesting each slot's
   violation via the same compiled validators the enforcing setf uses.
   Returns a list of issue strings, empty when the document is valid —
   the document-level analogue of COLLECT-TYPE-VIOLATIONS (report-all,
   not fail-fast)."
  ;; call-with-issue-collector (the FUNCTION primitive), not the macro:
  ;; the reporter is threaded through the recursive walk helpers, so it
  ;; must be a value, not a local function binding. (The macro suits an
  ;; inline single body; this is the multi-function case.)
  (ic:call-with-issue-collector
    (lambda (issue)
      (let ((root (s-xml-tree-to-clos s-xml-tree vocabulary target-package
                                      :skip-validation t)))
        (if (typep root 'standard-object)
            (%walk-document-violations
              root (string (class-name (class-of root))) target-package issue)
            (funcall issue "document root ~S has no resolvable schema class"
                     (and (consp s-xml-tree) (car s-xml-tree))))))))

;;; ===================================================================
;;; CLOS → s-xml serialisation (the inverse direction)
;;; ===================================================================

(defun walk-particle-for-element-name (particle child-class)
  "Walk PARTICLE's term recursively; return the local-name string
   from the first xsd-element-decl whose type's resolved class
   matches CHILD-CLASS. Used to determine what XML element name to
   emit when serialising CHILD-CLASS instances inside the parent's
   content."
  (let ((term (and particle (particle-term particle))))
    (typecase term
      (xsd-element-decl
       (let* ((type (element-decl-type term))
              (type-class
                (and type
                     (find-class
                       (find-symbol
                         (qname-local (xsd-type-qname type))
                         (symbol-package (class-name child-class)))
                       nil))))
         (when (eq type-class child-class)
           (qname-local (element-decl-qname term)))))
      (xsd-model-group
       (loop for child-particle in (model-group-particles term)
             for found = (walk-particle-for-element-name
                            child-particle child-class)
             when found return found))
      (t nil))))

(defun walk-particle-for-element-name-with-base
    (parent-complex-type child-class)
  "Like walk-particle-for-element-name but ascends through the base-
   type chain when derivation is :extension. Same rationale as
   walk-particle-for-element-decl-with-base — derivation by extension
   means the inherited element-decls participate in the effective
   content-model. First match wins; walks own → base → … until match
   or non-extension derivation breaks the chain."
  (let ((ct parent-complex-type))
    (loop while ct do
          (let* ((cm (and (typep ct 'xsd-complex-type)
                          (xsd-complex-type-content-model ct)))
                 (found (and cm (walk-particle-for-element-name
                                  cm child-class))))
            (when found (return-from walk-particle-for-element-name-with-base
                          found))
            (setf ct
                  (and (typep ct 'xsd-complex-type)
                       (eq (xsd-complex-type-derivation-method ct) :extension)
                       (xsd-type-base ct)))))))

(defun child-element-name (parent-complex-type child-instance)
  "Determine the XML element name to use when serialising CHILD-
   INSTANCE inside PARENT-COMPLEX-TYPE's content.

   Resolution order:
     1. Parsed-element-name map — when CHILD-INSTANCE was parsed
        from XML, its original element-name is recorded. This is
        the only reliable answer when multiple element-decls in
        the parent's content-model share the same class
        (e.g. keepNext / widowControl / suppressLineNumbers all
        share class CT_OnOff in OOXML's CT_PPrBase).
     2. Content-model walking — when CHILD-INSTANCE was constructed
        in code (no parse-time map entry), walk parent's content-
        model and return the first element-decl whose type matches
        the class. Ambiguous when multiple decls share the class;
        the caller must accept the first match or pre-record the
        intended name via record-parsed-element-name.

   Returns NIL when no match (caller falls back to class-name
   convention)."
  (when (and (typep child-instance 'standard-object)
             (typep (class-of child-instance) 'xsd-complex-class))
    (or (lookup-parsed-element-name child-instance)
        (and parent-complex-type
             (walk-particle-for-element-name-with-base
               parent-complex-type
               (class-of child-instance))))))

(defun collect-attrs-from-instance (instance)
  "Walk INSTANCE's attribute slots; return an alist of
   (slot-symbol . value) for each bound, non-NIL attribute slot,
   followed by any (key . value) pairs from the 'extension-attrs
   slot for foreign-namespace attributes captured at DOM→CLOS
   time. Excludes 'content / 'simple-content / 'extension-attrs
   themselves (those are management slots, not attributes)."
  (let* ((cls (class-of instance))
         (slots (closer-mop:class-slots cls))
         (content-sym   'content)
         (simple-sym    'simple-content)
         (extension-sym 'extension-attrs)
         (result nil))
    (dolist (slot slots)
      (let ((name (closer-mop:slot-definition-name slot)))
        (unless (member name (list content-sym simple-sym extension-sym))
          (when (and (slot-boundp instance name)
                     (slot-value instance name))
            (push (cons name (slot-value instance name)) result)))))
    (let ((result (nreverse result)))
      (when (and extension-sym
                 (slot-boundp instance extension-sym)
                 (slot-value instance extension-sym))
        (setf result (append result (slot-value instance extension-sym))))
      result)))

(defun clos-to-s-xml (instance &key element-name parent-complex-type)
  "Serialise a CT_* INSTANCE to s-xml-form: (NAME-SYMBOL ATTRS-ALIST
   CHILD1 CHILD2 ...).

   ELEMENT-NAME (string, optional): the XML name to use for this
   element. Required for the root call (where there's no parent
   context); for nested calls derived from parent content-model.

   PARENT-COMPLEX-TYPE (optional): the parent's xsd-complex-type,
   used to resolve nested children's element names by walking the
   content-model. Set automatically during recursion.

   When ELEMENT-NAME isn't supplied and parent context can't
   resolve a name, falls back to the class's local name (after
   stripping any leading 'CT_' convention prefix and lowercasing
   the first letter — works for OOXML-style schemas where every
   class has a canonical element).

   Output is symmetric with parse-to-symbol-tree's input: re-feeding
   the result through s-xml-tree-to-clos reproduces the instance
   tree (modulo any unconvertible foreign-namespace content)."
  (cond
    ((stringp instance) instance) ; mixed-content text
    ((not (and (typep instance 'standard-object)
               (typep (class-of instance) 'xsd-complex-class)))
     ;; Pass-through for foreign objects (raw s-xml fragments etc.)
     instance)
    (t
     (let* ((cls (class-of instance))
            (target-pkg (symbol-package (class-name cls)))
            (resolved-name
              (or element-name
                  (and parent-complex-type
                       (child-element-name parent-complex-type instance))
                  (default-element-name-from-class-name
                    (class-name cls))))
            (name-sym (intern resolved-name target-pkg))
            (attrs (collect-attrs-from-instance instance))
            (this-type (class-xsd-type cls))
            (content-sym 'content)
            (simple-sym  'simple-content)
            (slot-names (mapcar #'closer-mop:slot-definition-name
                                (closer-mop:class-slots cls)))
            (has-content-slot (and content-sym
                                   (member content-sym slot-names)))
            (has-simple-slot  (and simple-sym
                                   (member simple-sym slot-names)))
            (children
              (cond
                ;; element-only / mixed: walk content slot recursively.
                ;; Filter NIL — the recursive convert can return NIL
                ;; for child shapes that don't map cleanly (NIL itself,
                ;; bookkeeping artefacts), and emitting them as
                ;; <!--unconvertible:NIL--> comments pollutes the
                ;; output without diagnostic value.
                ((and has-content-slot
                      (slot-boundp instance content-sym))
                 (loop for child in (slot-value instance content-sym)
                       for converted = (clos-to-s-xml
                                          child
                                          :parent-complex-type this-type)
                       when converted
                       collect converted))
                ;; simple content: emit the typed value as a text child
                ((and has-simple-slot
                      (slot-boundp instance simple-sym)
                      (slot-value instance simple-sym))
                 (list (princ-to-string
                         (slot-value instance simple-sym))))
                (t nil))))
       `(,name-sym ,attrs ,@children)))))

(defun default-element-name-from-class-name (class-symbol)
  "Strip a leading 'CT_' prefix from CLASS-SYMBOL's name and
   lowercase the first letter. Convention used by OOXML and most
   XML-derived schemas (CT_P → 'p', CT_PPr → 'pPr', CT_TblGrid
   → 'tblGrid'). Returns the resulting string. Ambiguous when
   multiple element names share a type, but adequate for fallback
   when no parent context is available."
  (let ((name (symbol-name class-symbol)))
    (when (and (>= (length name) 4)
               (string= name "CT_" :end1 3))
      (setf name (subseq name 3)))
    (when (plusp (length name))
      (setf name (concatenate 'string
                              (string (char-downcase (char name 0)))
                              (subseq name 1))))
    name))

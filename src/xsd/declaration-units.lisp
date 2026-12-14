;;;; declaration-units.lisp — what each XSD element declaration obliges a
;;;; streamed validator to hold (streamed validation step U)
;;;;
;;;; The XSD half of docs/backlog/streamed-validation.xhtml's step U; the
;;;; record and the DTD half are src/dom/declaration-units.lisp. A pure
;;;; function of a compiled schema: no document is read, and nothing is
;;;; validated.
;;;;
;;;; The facts settled at the start-element (START):
;;;;   - type alternatives: XSD 1.1 Part 1 §3.12.4 builds the instance a
;;;;     test sees from "E's [attributes] (but not its [children])" and
;;;;     E's inherited attributes, all known at E's start-element;
;;;;   - xsi:type: the declaration's {disallowed substitutions} "determine
;;;;     whether an element declaration appearing in a content model will
;;;;     be prevented from additionally validating elements (a) with an
;;;;     xsi:type … that identifies an extension or restriction of
;;;;     the type of the declared element" (XSD 1.1 Part 1 §3.3.1);
;;;;   - nillable, which an xsi:nil on the start tag decides.

(in-package #:cl-xml-vocabularies/xsd)

(defun %du-any-type-p (type)
  (let ((q (and type (xsd-type-qname type))))
    (and q (equal (qname-namespace q) "http://www.w3.org/2001/XMLSchema")
         (equal (qname-local q) "anyType"))))

(defun %du-content (type)
  "(KIND AUTOMATON-P) for an element of TYPE: a simple type :SIMPLE; a
   complex type its {content type} variety (:EMPTY :SIMPLE :ELEMENT-ONLY
   :MIXED), with an automaton when element-only or mixed content has a
   model to step through; xs:anyType :ANY."
  (cond ((%du-any-type-p type) (list :any nil))
        ((typep type 'xsd-complex-type)
         (let ((kind (xsd-complex-type-content-type type)))
           (list kind (and (member kind '(:element-only :mixed))
                           (xsd-complex-type-content-model type)
                           t))))
        (t (list :simple nil))))

(defun %du-reach (selectors)
  "Which descendants feed an identity constraint whose selector has the
   |-alternatives SELECTORS (step lists, PARSE-IC-STEPS): :DESCENDANTS when
   any begins `.//'; :CHILDREN when each is one child step; else (:BOUNDED
   N), N the longest alternative's steps (0 for `.', the element itself)."
  (cond ((some (lambda (steps) (equal (first steps) '(:descendant))) selectors) :descendants)
        ((every (lambda (steps) (= (length steps) 1)) selectors) :children)
        (t (list :bounded (reduce #'max selectors :key #'length :initial-value 0)))))

(defun %du-scope (decl)
  (loop for (kind name selectors fields refer) in (ic-checked-constraints decl)
        collect (append (list kind name :selector selectors :fields fields :reach (%du-reach selectors))
                        (and (eq kind :keyref) (list :refer refer)))))

(defun %du-id-kind (type)
  ":ID, :IDREF, :IDREFS, :BY-VALUE or NIL for a simple TYPE. Whether a value
   of TYPE can put anything in the ID/IDREF table at all is the validator's
   one type-level answer, ID-TABLE-TYPE-P (XSD 1.1 Part 1 §3.17.5.2, through
   a list's items and a union's members; internal record of 2026-11-23, decision of 2026-11-23). What
   this function keeps of its own is the KIND: :ID, :IDREF or :IDREFS when
   TYPE's base chain names it (XS-ID-TYPE-P, XS-IDREF-KIND), the types every
   value of which is one ID, the type-level image of XDM 3.1 §6.2.4's
   singleton rule for is-id; else :BY-VALUE, a list or union whose values
   decide (ID-TABLE-VALUES), the word EVAL::%ID-KIND-OF-ANNOTATION uses for
   the same case. Until internal record of 2026-11-23 such a type named no obligation."
  (cond ((not (id-table-type-p type)) nil)
        ((xs-id-type-p type) :id)
        ((xs-idref-kind type))
        (t :by-value)))

(defun %du-document (type)
  "TYPE's :document obligations: (KIND ATTRIBUTE-NAME) per attribute use
   of an ID, IDREF or IDREFS type, or of a list or union that can hold one
   (:BY-VALUE), and (KIND :ELEMENT) when the element's own simple content
   is so typed (%DU-ID-KIND)."
  (append
   (and (typep type 'xsd-complex-type)
        (loop for use in (xsd-complex-type-attribute-uses type)
              for adecl = (attribute-use-decl use)
              for kind = (and adecl (not (attribute-use-prohibited-p use))
                              (%du-id-kind (attribute-decl-type adecl)))
              when kind collect (list kind (qname-local (attribute-decl-qname adecl)))))
   ;; simple content read as the validator reads it
   ;; (SIMPLE-CONTENT-VALIDATION-TYPE): an extension has no content type of
   ;; its own (internal record of 2026-11-23)
   (let ((simple (cond ((typep type 'xsd-complex-type)
                        (and (eq (xsd-complex-type-content-type type) :simple)
                             (simple-content-validation-type type)))
                       ((typep type 'xsd-simple-type) type))))
     (let ((kind (%du-id-kind simple)))
       (and kind (list (list kind :element)))))))

(defun declaration-unit (decl)
  "The DOM:DECLARATION-UNIT of the XSD element declaration DECL: its
   content, the identity constraints it declares (each with its selector
   and fields as the walker parsed them, and their reach), the ID, IDREF
   and IDREFS its type admits, and what is settled at its start-element."
  (let* ((type (element-decl-type decl))
         (q (element-decl-qname decl))
         (disallowed (intersection '(:extension :restriction) (element-decl-block decl))))
    (cl-xml-vocabularies/dom:make-declaration-unit
     :name (cons (or (qname-namespace q) "") (qname-local q))
     :content (%du-content type)
     :scope (%du-scope decl)
     :document (%du-document type)
     :start (list :alternatives (length (element-decl-type-alternatives decl))
                  :xsi-type (cons (< (length disallowed) 2) disallowed)
                  :nillable (and (element-decl-nillable decl) t)))))

(defun %du-local-declarations (type seen)
  "The element declarations TYPE's content model holds, depth first,
   SEEN an EQ table of the types already walked."
  (when (and (typep type 'xsd-complex-type) (not (gethash type seen)))
    (setf (gethash type seen) t)
    (let ((out '()))
      (labels ((walk (term)
                 (typecase term
                   (xsd-particle (walk (particle-term term)))
                   (xsd-model-group (mapc #'walk (model-group-particles term)))
                   (xsd-element-decl
                    (push term out)
                    (setf out (append (reverse (%du-local-declarations (element-decl-type term) seen)) out))))))
        (walk (xsd-complex-type-content-model type)))
      (nreverse out))))

(defun schema-declaration-units (vocabularies)
  "One DOM:DECLARATION-UNIT per element declaration of VOCABULARIES
   (XSD-VOCABULARY objects): the global ones, then the local ones their
   types' content models hold — each declaration once. VOCABULARIES must be
   finalised (REQUIRE-FINALISED-VOCABULARIES)."
  (require-finalised-vocabularies vocabularies 'schema-declaration-units)
  (let ((seen-types (make-hash-table :test 'eq))
        (seen (make-hash-table :test 'eq))
        (decls '()))
    (dolist (v vocabularies)
      (loop for decl being the hash-values of (registry-elements (xsd-vocabulary-registry v))
            do (unless (gethash decl seen)
                 (setf (gethash decl seen) t)
                 (push decl decls))
               (dolist (local (%du-local-declarations (element-decl-type decl) seen-types))
                 (unless (gethash local seen)
                   (setf (gethash local seen) t)
                   (push local decls)))))
    (mapcar #'declaration-unit (nreverse decls))))

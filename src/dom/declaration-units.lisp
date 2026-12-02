;;;; declaration-units.lisp — what each element declaration obliges a
;;;; streamed validator to hold (streamed validation step U)
;;;;
;;;; docs/backlog/streamed-validation.xhtml, Layer V, "Step U": one pure
;;;; function, of a schema and not of an instance, says for each element
;;;; declaration what a streamed validator must hold for it and when each
;;;; obligation closes. This file holds the record both schema languages
;;;; answer with (DECLARATION-UNIT) and the DTD's answer
;;;; (DTD-DECLARATION-UNIT); XSD's is src/xsd/declaration-units.lisp.
;;;;
;;;; The obligation kinds and their closing events are the note's §1:
;;;;   :content   the content model, closed at the element's end-element;
;;;;   :scope     an identity constraint, closed at the end of the element
;;;;              that declares it (XSD only);
;;;;   :document  ID, IDREF and IDREFS, closed at end-document — XML 1.0
;;;;              §3.3.1 VC: IDREF, "each Name MUST match the value of an
;;;;              ID attribute on some element in the XML document".

(in-package #:cl-xml-vocabularies/dom)

(defstruct (declaration-unit (:conc-name du-))
  "One element declaration's streamed-validation obligations (step U).
   NAME (URI . LOCAL), URI \"\" for a DTD name. UNIT :ELEMENT: the
   element's subtree, open from its start-element to its end-element.
   CONTENT (KIND AUTOMATON-P): KIND :EMPTY, :SIMPLE, :ELEMENT-ONLY, :MIXED
   or :ANY; AUTOMATON-P true when a content model's state must be held
   per open element. SCOPE: one (KIND NAME :selector PATHS :fields FIELDS
   :reach R [:refer REFER]) per identity constraint declared. DOCUMENT:
   (KIND ATTRIBUTE-NAME) per ID, IDREF or IDREFS attribute, and (KIND
   :ELEMENT) for ID-typed simple content. START: the facts settled at the
   start-element, a plist (:alternatives N :xsi-type (PERMITTED-P .
   DISALLOWED) :nillable B), NIL for a DTD declaration."
  name (unit :element) content (scope '()) (document '()) (start '()))

(defun %dtd-content-kind (content)
  "A DTD-ELEMENT-DECL's CONTENT as (KIND AUTOMATON-P). XML 1.0 §3.2:
   EMPTY and ANY are themselves; Mixed — `(#PCDATA)' too, which holds text
   and no typed value, so it is :MIXED, never :SIMPLE — needs only
   membership of its names, no state; element content (children) is a
   regular expression, whose automaton state an open element holds
   (CA-STEP)."
  (cond ((eq content :empty) (list :empty nil))
        ((eq content :any) (list :any nil))
        ((and (consp content) (eq (first content) :mixed)) (list :mixed nil))
        (t (list :element-only t))))

(defun dtd-declaration-unit (model name)
  "The DECLARATION-UNIT of element type NAME in MODEL (a finished
   DTD-MODEL), or NIL when MODEL declares no element type NAME. Its
   :document obligations are the attributes MODEL's binding definitions
   (the first of each, XML 1.0 §3.3) type ID, IDREF or IDREFS: XML 1.0
   §3.3.1. A DTD has no identity constraints, no type alternatives and no
   xsi:type, so SCOPE and START are empty."
  (multiple-value-bind (declared) (%dtd-declared-elements model '())
    (let ((entry (gethash name declared)))
      (when entry
        (multiple-value-bind (attributes) (%dtd-declared-attributes model declared '())
          (make-declaration-unit
           :name (cons "" name)
           :content (%dtd-content-kind (car entry))
           :document (loop for def in (gethash name attributes)
                           when (member (dad-type def) '(:id :idref :idrefs))
                             collect (list (dad-type def) (dad-name def)))))))))

(defun dtd-declaration-units (model)
  "One DECLARATION-UNIT per element type MODEL declares, in declaration
   order (the first declaration of each, as XML 1.0 §3.2 reads one)."
  (loop for name in (remove-duplicates (mapcar #'ded-name (dm-elements model))
                                       :test #'string= :from-end t)
        collect (dtd-declaration-unit model name)))

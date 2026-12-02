;;;; id-source.lisp — host-language ID recognition for shorthand pointers.
;;;;
;;;; The XPointer Framework defers "what counts as an ID" to the host
;;;; language. For DTD-typed XML, the attribute declared `xs:ID` is the
;;;; ID; for XML 1.1 documents, `xml:id` is always an ID. For XHTML
;;;; (served as application/xml or text/html), the host-language type
;;;; declaration makes `id` the ID-typed attribute.
;;;;
;;;; Strict spec-compliant implementations (Oxygen, Saxon-HE shorthand
;;;; mode) honour only `xml:id` because they don't carry DTD/schema
;;;; awareness — losing XHTML's natural `id` convention along the way.
;;;;
;;;; This module implements the host-language rule for the namespaces
;;;; we explicitly opt-in to. Default: XHTML.

(in-package #:cl-xml-vocabularies/xpointer)

(defparameter +xml-namespace-uri+ "http://www.w3.org/XML/1998/namespace")

(defparameter *host-language-id-rule*
  '(("http://www.w3.org/1999/xhtml" . "id")
    ;; Add other host languages here as needed:
    ;; ("http://docbook.org/ns/docbook" . "id")
    ;; ("http://www.tei-c.org/ns/1.0" . "id")
    )
  "Alist of (namespace-URI . local-attribute-name). When walking for
   a shorthand pointer's matching ID, an element in NAMESPACE-URI
   contributes its LOCAL-ATTRIBUTE-NAME's value as an ID candidate.

   xml:id is ALWAYS honoured (per the XML 1.1 ID Rec), independent
   of this alist.")

(defun host-language-id-attribute-for (element)
  "Return the local-name of the host-language ID attribute for
   ELEMENT, or NIL if the element's namespace doesn't have a
   registered host-language ID rule."
  (let ((ns (dom:namespace-uri element)))
    (cdr (assoc ns *host-language-id-rule* :test #'equal))))

(defun element-ids (element)
  "Return the list of all ID strings this ELEMENT contributes:

     - xml:id (always, when present)
     - the host-language ID attribute (when ELEMENT's namespace has
       a registered rule)

   Multiple IDs are unusual but legal — xml:id and `id` may both be
   set, and shorthand pointer resolution should match either."
  (let ((ids nil))
    (dolist (attr (dom:attributes element))
      (let ((local (dom:local-name attr))
            (ns    (or (dom:namespace-uri attr) "")))
        ;; xml:id — always
        (when (and (equal local "id") (equal ns +xml-namespace-uri+))
          (push (dom:string-value attr) ids))
        ;; host-language @id — when the rule applies for this element's
        ;; namespace AND the attribute is in the same namespace (or no
        ;; namespace, the conventional XHTML case).
        (let ((rule (host-language-id-attribute-for element)))
          (when (and rule (equal local rule)
                     (or (equal ns "")
                         (equal ns (dom:namespace-uri element))))
            (push (dom:string-value attr) ids)))))
    (nreverse ids)))

(defun find-element-by-id (root id)
  "Walk ROOT in document order; return the first descendant element
   (including ROOT) whose contributed IDs include ID. NIL if none.

   The walk is depth-first pre-order, matching XPath document-order
   semantics."
  (let ((result nil))
    (labels ((walk (n)
               (when (and (not result)
                          n (eq (dom:node-type n) :element))
                 (when (member id (element-ids n) :test #'equal)
                   (setf result n)
                   (return-from walk))
                 (dolist (c (dom:child-nodes n))
                   (when result (return))
                   (walk c)))))
      (walk root))
    result))

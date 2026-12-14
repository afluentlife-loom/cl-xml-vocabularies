;;;; fxml-navigator.lisp — the navigator over fxml's DOM (fxml.dom).
;;;;
;;;; A BACKEND, and an OPTIONAL one. Every method here specialises a
;;;; navigator generic on an fxml.dom class. Until 2026-08-19 these were
;;;; written INLINE in navigator.lisp as `:method` options on the
;;;; defgenerics — which meant the protocol file itself could not be
;;;; read without fxml loaded, and so cl-xml-vocabularies/dom depended
;;;; on fxml for every consumer, whether or not it ever saw an fxml
;;;; tree. Thirty-five methods and one helper lifted out mechanically;
;;;; the generics they specialise are unchanged.
;;;;
;;;; Loaded by the cl-xml-vocabularies/dom-fxml system, which depends on
;;;; the dependency-free core AND on fxml. A caller who reads fxml trees
;;;; loads it; a caller who does not, does not. That is the whole point:
;;;; "loadable but not automatically included" (David, 2026-08-18).
;;;;
;;;; The package-local nickname `dom` → `fxml.dom` lives on THIS file's
;;;; package, cl-xml-vocabularies/dom-fxml, not on the core package —
;;;; a nickname is a read-time dependency on the package it names.

(defpackage #:cl-xml-vocabularies/dom-fxml
  (:use #:cl #:cl-xml-vocabularies/dom)
  (:local-nicknames
    (#:dom       #:fxml.dom)
    (#:rune-dom  #:fxml.rune-dom)
    (#:sax       #:fxml.sax)
    (#:host      #:cl-xml-vocabularies/host)))

(in-package #:cl-xml-vocabularies/dom-fxml)

;;; The one helper the fxml methods share.

(defvar *fxml-tree-creation-orders*
  (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "fxml document → its creation order, a value from
   *DOCUMENT-CREATION-COUNTER* taken the first time TREE-CREATION-ORDER
   is asked for one of its nodes, and kept for as long as the document
   lives (a weak key: the table never holds a tree alive). An fxml tree
   is built by fxml, which knows nothing of the counter, so the order is
   assigned on first ask rather than at construction — stable from then
   on, which is what XDM 3.1 §2.4 requires of the order between trees.
   Added 2026-10-08.")

(defun dom-children-list (node)
  "Return child nodes of NODE as a CL list."
  (let ((children (dom:child-nodes node))
        (result '()))
    (dom:do-node-list (child children)
      (push child result))
    (nreverse result)))


;;; The thirty-five methods, in the order they appeared in navigator.lisp.

(defmethod node-p ((x dom:node)) t)

(defmethod node-type ((n dom:document)) :document)

(defmethod node-type ((n dom:element)) :element)

(defmethod node-type ((n dom:attr)) :attribute)

(defmethod node-type ((n dom:text)) :text)

(defmethod node-type ((n dom:comment)) :comment)

(defmethod node-type ((n dom:processing-instruction)) :processing-instruction)

(defmethod node-type ((n dom:node)) :unknown)

(defmethod local-name ((n dom:node))
    (or (dom:local-name n) (dom:node-name n) ""))

(defmethod local-name ((n dom:document)) nil)

(defmethod local-name ((n dom:text)) nil)

(defmethod local-name ((n dom:comment)) nil)

(defmethod namespace-uri ((n dom:node)) (or (dom:namespace-uri n) ""))

(defmethod namespace-uri ((n dom:document)) "")

(defmethod namespace-uri ((n dom:text)) "")

(defmethod namespace-uri ((n dom:comment)) "")

(defmethod in-scope-namespace-bindings ((n dom:element))
    (let ((bindings '())
          (seen (make-hash-table :test 'equal)))
      (flet ((note (prefix uri)
               (when (and prefix uri (not (gethash prefix seen)))
                 (setf (gethash prefix seen) t)
                 (when (plusp (length uri))
                   (push (cons prefix uri) bindings)))))
        (loop for e = n then (dom:parent-node e)
              while (and e (dom:element-p e))
              do (let ((attrs (dom:attributes e)))
                   (when attrs
                     (dom:do-node-map (a attrs)
                       (let ((ans (or (dom:namespace-uri a) ""))
                             (ln (or (dom:local-name a) (dom:node-name a) "")))
                         (cond
                           ((equal ans "http://www.w3.org/2000/xmlns/")
                            (note (if (equal ln "xmlns") "" ln) (dom:value a)))
                           ((equal (dom:node-name a) "xmlns")
                            (note "" (dom:value a))))))))
                 (note (or (dom:prefix e) "") (or (dom:namespace-uri e) ""))))
      (nreverse bindings)))

(defmethod qualified-name ((n dom:node)) (or (dom:node-name n) ""))

(defmethod qualified-name ((n dom:document))
  "F&O 3.1 §13.1 fn:name: `If the node identified by $arg has no name
   (that is, if it is a document node, a comment, a text node, or a
   namespace node having no name), the function returns the zero-length
   string.' NIL here, as LOCAL-NAME has answered for the same three all
   along; the DOM's nodeName (\"#document\", \"#text\", \"#comment\") is
   the host's spelling, not a name. Until 2026-10-08 it leaked through the
   DOM:NODE method above, so `name(.)' over an FXML source document was
   \"#document\" (QT3 fn-name-4, -6, -30, -31; fn-local-name-80, -81)."
  nil)

(defmethod qualified-name ((n dom:text)) nil)

(defmethod qualified-name ((n dom:comment)) nil)

(defmethod tree-creation-order ((n dom:node))
  "The creation order of N's fxml document, from
   *FXML-TREE-CREATION-ORDERS* — assigned from *DOCUMENT-CREATION-COUNTER*
   on first ask (under the table's lock, so two threads asking at once
   agree), so two fxml trees, or an fxml tree and one of the engine's own,
   compare as wholes (QT3 nodeexpression31, -47; see the generic)."
  (let ((doc (if (typep n 'dom:document) n (dom:owner-document n))))
    (when doc
      (or (gethash doc *fxml-tree-creation-orders*)
          (host:with-locked-hash-table (*fxml-tree-creation-orders*)
            (or (gethash doc *fxml-tree-creation-orders*)
                (setf (gethash doc *fxml-tree-creation-orders*)
                      (incf *document-creation-counter*))))))))

(defmethod parent-node ((n dom:node)) (dom:parent-node n))

(defmethod parent-node ((n dom:attr)) (dom:owner-element n))

(defmethod document-element ((d dom:document)) (dom:document-element d))

(defmethod child-nodes ((n dom:element)) (dom-children-list n))

(defmethod child-nodes ((n dom:document))
    (remove-if (lambda (c) (typep c 'dom:document-type))
               (dom-children-list n)))

(defmethod child-nodes ((n dom:node)) nil)

(defmethod attributes ((n dom:element))
    (let ((attrs (dom:attributes n))
          (result '()))
      (when attrs
        (dom:do-node-map (attr attrs)
          ;; Exclude xmlns declarations
          (unless (equal (dom:namespace-uri attr)
                         "http://www.w3.org/2000/xmlns/")
            (push attr result))))
      (nreverse result)))

(defmethod attributes ((n dom:node)) nil)

(defmethod string-value ((n dom:element))
    (with-output-to-string (s)
      (labels ((collect (node)
                 (dom:do-node-list (child (dom:child-nodes node))
                   (cond ((or (dom:text-node-p child)
                              (dom:cdata-section-p child))
                          (write-string (dom:data child) s))
                         ((dom:element-p child)
                          (collect child))))))
        (collect n))))

(defmethod string-value ((n dom:attr))     (dom:value n))

(defmethod node-id-kind ((n dom:attr))
  "dm:is-id / dm:is-idrefs for an FXML attribute, from the DTD FXML keeps on
   its document: an attribute the internal or external subset declares ID is
   :ID, IDREF or IDREFS :IDREF (XDM 3.1 §6.3.2). The scaffold and piece
   backends mark this at parse time; FXML DOM — the QT3 driver's backend for
   every schema-less environment — had no method, so the default answered
   NIL and fn:id / fn:idref found nothing in a DTD-typed document (QT3
   fn-id-dtd-*, fn-idref-dtd-*, 26 cases, 2026-10-03)."
  (let* ((owner (dom:owner-element n))
         (doc (and owner (dom:owner-document owner)))
         (dtd (and doc (ignore-errors (slot-value doc 'fxml.rune-dom::dtd))))
         (elmdef (and dtd (fxml::find-element (dom:tag-name owner) dtd)))
         (attdef (and elmdef (find (dom:name n) (fxml::elmdef-attributes elmdef)
                                   :key #'fxml::attdef-name :test #'equal))))
    (case (and attdef (fxml::attdef-type attdef))
      (:id :id)
      ((:idref :idrefs) :idref))))

(defmethod string-value ((n dom:text))     (dom:data n))

(defmethod string-value ((n dom:comment))  (dom:data n))

(defmethod string-value ((n dom:processing-instruction)) (dom:data n))

(defmethod string-value ((n dom:document))
    (let ((root (dom:document-element n)))
      (if root (string-value root) "")))

(defmethod namespace-uri-for-prefix ((node dom:node) prefix)
  "Resolve PREFIX by walking ancestors for its declaration, with the
   generic's RAW semantics, as the STP method answers (cxml-stp's
   FIND-NAMESPACE) and the s-xml method does: the nearest declaration's
   value — an `xmlns:p' attribute for the prefix p, the unprefixed
   `xmlns' attribute for the default prefix \"\", whose value is \"\" for
   an undeclaration — else \"\" for the default prefix where none is
   declared, the XML namespace for xml, the xmlns namespace for xmlns,
   else NIL — the walk's end is RAW-PREFIX-DEFAULT, the scaffold's, piece's,
   stream's and s-xml's too (internal record of 2026-11-10; until then xmlns answered NIL).

   DOM keeps no namespace-lookup API of its own — the bindings are
   only ever present as ordinary attributes — so unlike STP this has
   to reconstruct the scope chain by hand. Nearest declaration wins,
   which is what scoping means. Until internal record of 2026-11-10 (decision of 2026-11-10,
   2026-11-10) the walk read `xmlns:p' only and answered NIL for \"\" and
   xml, so a direct caller — the XSD lexical QName check, RELAX NG's
   QName datatype, XQUF's XUDY0023 — saw no default namespace on an FXML
   element (internal record of 2026-11-09's cells, internal record of 2026-11-10's caller cells)."
  (let* ((prefix (or prefix ""))
         (default-p (string= prefix "")))
    (loop for n = node then (dom:parent-node n)
          while n
          when (dom:element-p n)
            do (let ((attrs (dom:attributes n)))
                 (when attrs
                   (dom:do-node-list (a attrs)
                     (let ((name (dom:node-name a)))
                       (when (and name
                                  (if default-p
                                      (string= "xmlns" name)
                                      (and (> (length name) 6)
                                           (string= "xmlns:" name :end2 6)
                                           (string= prefix name :start2 6))))
                         (return-from namespace-uri-for-prefix
                           (dom:node-value a))))))))
    (cl-xml-vocabularies/dom::raw-prefix-default prefix)))

(defmethod namespace-uri-for-prefix ((node dom:attr) prefix)
  ;; An attribute is not its owner's child in DOM's parent chain, so
  ;; the generic ancestor walk starts nowhere. Its in-scope bindings
  ;; are the owning element's.
  (let ((owner (dom:owner-element node)))
    (when owner (namespace-uri-for-prefix owner prefix))))

(defmethod namespace-uri-for-prefix ((node dom:document) prefix)
  (let ((de (dom:document-element node)))
    (when de (namespace-uri-for-prefix de prefix))))
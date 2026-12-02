;;;; object-xml/src/navigator.lisp — an object's XML view as nodes of the
;;;; DOM's navigator protocol, so the engine's XPath (and what is built on
;;;; it: XSLT, Schematron) runs over live objects as over a parsed document.
;;;;
;;;; A node wraps one object of the view, with its parent: the objects
;;;; themselves need not know where they are. Each node's children and
;;;; attributes are made on the first ask and kept, so every route to a node
;;;; reaches the same node, which XPath's identity and document order need
;;;; (as the JNode backend does, src/dom/jnode.lisp). Document order is a
;;;; preorder numbering of the whole tree, made on the first ask.
;;;;
;;;; A view is a tree. An object graph with a cycle (an object among its own
;;;; descendants) is refused when the cycle is reached, with
;;;; OBJECT-GRAPH-CYCLE, never walked forever; an object reached by two
;;;; routes is two nodes.

(in-package #:cl-xml-vocabularies/object-xml)

(define-condition object-graph-cycle (error)
  ((object :initarg :object :reader cycle-object))
  (:report (lambda (condition stream)
             (format stream "~s is among its own descendants: an object graph with a cycle has no XML view."
                     (cycle-object condition)))))

(defstruct (onode (:constructor %make-onode (kind object parent spec document))
                  (:print-function print-onode))
  "A node of an object's XML view: its KIND, the OBJECT it shows (for an
attribute, its owner's), its PARENT node, an attribute's SPEC (LOCAL URI
VALUE PREFIX), and the DOCUMENT node it belongs to."
  kind object parent spec document
  (children :unset) (attributes :unset)
  (order nil)
  (tree nil))

(defun print-onode (node stream depth)
  (declare (ignore depth))
  (format stream "#<object-xml ~(~a~) ~a>" (onode-kind node)
          (case (onode-kind node)
            (:attribute (first (onode-spec node)))
            (:element (xml-name (onode-object node)))
            (t ""))))

(defun object-document (object)
  "The document node of OBJECT's XML view: OBJECT itself when it is a
document (its XML-KIND :DOCUMENT), else a document holding it as its
element."
  (let ((document (%make-onode :document object nil nil nil)))
    (setf (onode-document document) document
          (onode-tree document) (incf nav:*document-creation-counter*))
    document))

(defun node-object (node)
  "The object NODE shows (an attribute's owner, for an attribute)."
  (onode-object node))

(defun object-node (document object)
  "The node of DOCUMENT's view that shows OBJECT, or NIL."
  (labels ((walk (node)
             (when (and (not (eq (onode-kind node) :document)) (eq (onode-object node) object))
               (return-from object-node node))
             (mapc #'walk (nav:child-nodes node))))
    (walk document)
    nil))

(defun view-children (node)
  (if (and (eq (onode-kind node) :document)
           (not (eq (xml-kind (onode-object node)) :document)))
      (list (onode-object node))
      (xml-children (onode-object node))))

;;; ── The protocol ────────────────────────────────────────────────────

(defmethod nav:node-p ((node onode)) t)

(defmethod nav:node-type ((node onode)) (onode-kind node))

(defmethod nav:parent-node ((node onode)) (onode-parent node))

(defmethod nav:child-nodes ((node onode))
  (let ((children (onode-children node)))
    (if (eq children :unset)
        (setf (onode-children node)
              (if (member (onode-kind node) '(:document :element))
                  (loop for child in (view-children node)
                        for kind = (xml-kind child)
                        do (when (and (eq kind :element)
                                      (loop for n = node then (onode-parent n)
                                            ;; the document node may hold the
                                            ;; root's object too: elements only
                                            while n thereis (and (eq (onode-kind n) :element)
                                                                 (eq (onode-object n) child))))
                             (error 'object-graph-cycle :object child))
                        collect (%make-onode kind child node nil (onode-document node)))
                  '()))
        children)))

(defmethod nav:attributes ((node onode))
  (let ((attributes (onode-attributes node)))
    (if (eq attributes :unset)
        (setf (onode-attributes node)
              (and (eq (onode-kind node) :element)
                   (loop for spec in (xml-attributes (onode-object node))
                         collect (%make-onode :attribute (onode-object node) node spec
                                              (onode-document node)))))
        attributes)))

(defmethod nav:document-element ((node onode))
  (find :element (nav:child-nodes (onode-document node)) :key #'onode-kind))

(defmethod nav:local-name ((node onode))
  (case (onode-kind node)
    ((:element :processing-instruction) (values (xml-name (onode-object node))))
    (:attribute (first (onode-spec node)))
    (t "")))

(defmethod nav:namespace-uri ((node onode))
  (case (onode-kind node)
    (:element (nth-value 1 (xml-name (onode-object node))))
    (:attribute (second (onode-spec node)))
    (t "")))

(defun binding-prefix (node uri &key attribute)
  "A prefix bound to URI where NODE is, nearest declaration first; for an
ATTRIBUTE never the default namespace's."
  (loop for (prefix . bound) in (nav:in-scope-namespace-bindings node)
        when (and (string= bound uri) (not (and attribute (string= prefix ""))))
          return prefix))

(defmethod nav:qualified-name ((node onode))
  (flet ((qualify (local uri prefix attribute)
           (let ((prefix (or prefix
                             (and (plusp (length uri))
                                  (binding-prefix (if attribute (onode-parent node) node) uri
                                                  :attribute attribute)))))
             (if (and prefix (plusp (length prefix)))
                 (format nil "~a:~a" prefix local)
                 local))))
    (case (onode-kind node)
      (:element (multiple-value-bind (local uri prefix) (xml-name (onode-object node))
                  (qualify local uri prefix nil)))
      (:attribute (destructuring-bind (local uri value &optional prefix) (onode-spec node)
                    (declare (ignore value))
                    (qualify local uri prefix t)))
      (:processing-instruction (values (xml-name (onode-object node))))
      (t ""))))

(defmethod nav:in-scope-namespace-bindings ((node onode))
  (let ((bindings '()))
    (loop for n = (if (eq (onode-kind node) :element) node (onode-parent node)) then (onode-parent n)
          while (and n (eq (onode-kind n) :element))
          do (loop for (prefix . uri) in (xml-namespace-declarations (onode-object n))
                   unless (assoc prefix bindings :test #'string=)
                     do (push (cons prefix uri) bindings)))
    (nreverse bindings)))

(defmethod nav:string-value ((node onode))
  (case (onode-kind node)
    (:attribute (third (onode-spec node)))
    ((:text :comment :processing-instruction) (xml-text (onode-object node)))
    (t (with-output-to-string (out)
         (labels ((walk (n)
                    (dolist (child (nav:child-nodes n))
                      (case (onode-kind child)
                        (:text (write-string (xml-text (onode-object child)) out))
                        (:element (walk child))))))
           (walk node))))))

(defun number-document (document)
  "Number every node of DOCUMENT in document order: each element before its
attributes, its attributes before its children."
  (let ((order 0))
    (labels ((walk (node)
               (setf (onode-order node) (incf order))
               (dolist (attribute (nav:attributes node))
                 (setf (onode-order attribute) (incf order)))
               (mapc #'walk (nav:child-nodes node))))
      (walk document))))

(defmethod nav:node-order-key ((node onode))
  (unless (onode-order node)
    (number-document (onode-document node)))
  (values (onode-document node) (onode-order node)))

(defmethod nav:tree-creation-order ((node onode))
  (onode-tree (onode-document node)))

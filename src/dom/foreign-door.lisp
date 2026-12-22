;;;; foreign-door.lisp — a foreign tree converted where it enters the engine
;;;; (internal record of 2026-11-19, decision of 2026-11-19).
;;;;
;;;; A FOREIGN node is one of a tree the engine does not own: cxml-stp's,
;;;; FXML's, cxml's DOM, cl-html5-parser's (the optional backends,
;;;; +OPTIONAL-NAVIGATOR-BACKENDS+). The navigator protocol reads them, but
;;;; it reads their names as STRINGS: NAV:NAME interns on every call
;;;; (internal record of 2026-11-18 H1, 29 cells), because a foreign node has no slot to keep
;;;; the symbol in, and no lazy design measured beat the per-call intern
;;;; (internal record of 2026-11-18 R2). So a foreign tree is not read in place: ADMIT-NODE
;;;; copies its document ONCE, through the piece builder (SINK-COPY, what
;;;; fn:copy-of does), and answers the copy's node standing for the one
;;;; handed in. Every node the evaluator then holds is engine-owned and its
;;;; NAME a stored symbol (internal record of 2026-11-19 S1: NAV:NAME over LARGE's 600,001
;;;; named nodes 3.5 ms on the copy against 27.9 ms interned on FXML's; the
;;;; copy itself 0.37-0.45 s, once a document).
;;;;
;;;; IDENTITY. The copy is a new tree: XDM 3.1 §2.2 gives every node an
;;;; identity, and the copy's are not the caller's. FOREIGN-ORIGIN maps a
;;;; copy's node back to the caller's node it stands for, so a door whose
;;;; API hands nodes back (EVALUATE-XPATH's, and XPointer's through it)
;;;; still hands back the caller's. The
;;;; same foreign document is admitted to the same copy for as long as it
;;;; lives (*ADMITTED-DOCUMENTS*, weak): fn:doc's `the same document node'
;;;; (F&O 3.1 §14.6.1) holds across the door.
;;;;
;;;; WHERE IT IS CALLED (internal record of 2026-11-19 S2, internal record of 2026-11-19 S2): the API's context item
;;;; and variable values (EVALUATE-XPATH, EVAL-S-XQUERY), XSLT's source node,
;;;; initial match selection, parameters and stylesheet (TRANSFORM,
;;;; TRANSFORM-PREPARED, COMPILE-STYLESHEET); the runtime's
;;;; :DOCUMENT-RESOLVER (RESOLVE-AND-PARSE-DOCUMENT), a URI scheme handler's
;;;; HANDLE-DOC and HANDLE-COLLECTION (DISPATCH-URI-DOC,
;;;; DISPATCH-URI-COLLECTION); an extension function's result
;;;; (BUILTIN-RESULT-DOOR).
;;;;
;;;; AND THE WAY BACK (internal record of 2026-11-19, decision of 2026-11-19): where a caller receives
;;;; nodes it receives its OWN — ORIGIN-VALUE at EVALUATE-XPATH's,
;;;; EVAL-S-XQUERY's and TRANSFORM's results and at an extension function's
;;;; :NODE arguments (CONVERT-FN-ARGS) — so cl-archive-xpath's EVAL-XPATH
;;;; still answers `an STP node, or a list of STP nodes' and
;;;; cl-archive-xpath-wml's functions are still handed the stp:element doc()
;;;; answered, while the evaluator between holds only the copy.

(in-package #:cl-xml-vocabularies/dom)

(defvar *foreign-class-memo* (host:make-hash-table* :test 'eq :synchronized t)
  "CLASS → T or :NO, whether a node of that class is FOREIGN (FOREIGN-NODE-P):
   asked of the class precedence list once a class, since ADMIT-VALUE asks
   it of every item of a value handed in.")

(defun foreign-node-p (object)
  "True when OBJECT is a node of a tree the engine does not own: an instance
   of a class one of the optional backends' libraries defines
   (MISSING-NAVIGATOR-BACKEND-FOR names a system for it) — cxml-stp, FXML,
   cxml, cl-html5-parser. The engine's own nodes are structures, and its
   CLOS nodes are homed in its own packages; neither is foreign."
  (and (typep object 'standard-object)
       (let ((class (class-of object)))
         (eq t (or (gethash class *foreign-class-memo*)
                   (setf (gethash class *foreign-class-memo*)
                         (if (missing-navigator-backend-for object) t :no)))))))

(defvar *admitted-documents* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "A foreign tree's root (its document node, or a parentless element) → the
   root of its piece copy, made once by ADMIT-NODE: the same foreign
   document is admitted to the same copy while it lives.")

(defvar *foreign-origins* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "The root of a piece copy ADMIT-NODE made → the foreign root it copies:
   FOREIGN-ORIGIN's way back.")

(defun %copy-foreign-root (root)
  "The piece copy of the foreign tree ROOT heads: a document's copy is a
   piece document (its unparsed entities carried by the builder's
   SINK-COPY, its base URI set from ROOT's); a parentless node's copy is the
   node under a detached top, as fn:copy-of's (%COPY-OF-NODE). Recorded both
   ways (*ADMITTED-DOCUMENTS*, *FOREIGN-ORIGINS*). The copy recurses on
   depth and is reached from the doors before their engine scope (an HTML
   document passed as a context item), so a stack it runs out of is
   XPDY0130 here (CALL-CONVERTING-STACK-EXHAUSTION, internal record of 2026-12-15)."
  (let ((builder (make-piece-builder)))
    (call-converting-stack-exhaustion
     (lambda ()
       (let ((*sink* builder))
         (sink-copy root :copy-namespaces t))))
    (let* ((document (piece-builder-root builder))
           (copy (if (eq (node-type root) :document)
                     document
                     (progn (setf (pd-detached-top-p (pb-document builder)) t)
                            (first (child-nodes document)))))
           (base (and (eq copy document) (ignore-errors (base-uri root)))))
      (when base
        (setf (base-uri document) base))
      (setf (gethash copy *foreign-origins*) root
            (gethash root *admitted-documents*) copy))))

(defun %child-step (node)
  "NODE's position among its parent's children, counting a run of adjacent
   text nodes as ONE: a foreign DOM may keep a CDATA section or an entity's
   text as a node of its own, where the copy holds one text node (XDM 3.1
   §6.7.1: adjacent text nodes are merged), so the run is what the two
   trees agree on."
  (let ((index -1) (previous-text nil))
    (dolist (child (child-nodes (parent-node node)))
      (let ((text (eq (node-type child) :text)))
        (unless (and text previous-text) (incf index))
        (setf previous-text text)
        (when (eq child node) (return index))))))

(defun %node-path (node)
  "NODE's address from its tree's root, a list of steps the other tree of a
   copy can follow: (:CHILD I) by %CHILD-STEP, (:ATTRIBUTE NAME) and
   (:NAMESPACE NAME) by NAME, the symbol both trees answer for one expanded
   name (decision of 2026-11-19's invariant; XPath 3.1 §3.3.2.2 compares expanded
   QNames)."
  (let ((path '()))
    (loop for parent = (parent-node node)
          while parent
          do (push (case (node-type node)
                     ((:attribute :namespace) (list (node-type node) (name node)))
                     (t (list :child (%child-step node))))
                   path)
             (setf node parent))
    path))

(defun %follow-step (node step)
  "The node STEP (a %NODE-PATH step) names from NODE, or NIL. A (:CHILD I)
   step lands on the FIRST node of the I-th run of NODE's children."
  (ecase (first step)
    (:child (let ((index -1) (previous-text nil))
              (dolist (child (child-nodes node))
                (let ((text (eq (node-type child) :text)))
                  (unless (and text previous-text) (incf index))
                  (setf previous-text text)
                  (when (= index (second step)) (return child))))))
    (:attribute (find (second step) (attributes node) :key #'name))
    (:namespace (find (second step) (axis-namespace node) :key #'name))))

(defun %follow-node-path (root path)
  "The node PATH (%NODE-PATH's) names in the tree ROOT heads, or NIL."
  (dolist (step path root)
    (setf root (and root (%follow-step root step)))))

(defgeneric admit-node (item)
  (:documentation "ITEM as the engine holds it: a FOREIGN node
   (FOREIGN-NODE-P) becomes the node standing for it in the piece copy of
   its tree, the copy made once a tree (*ADMITTED-DOCUMENTS*); anything
   else — an engine-owned node, an atomic value, a map — is ITEM itself.
   A module whose node delegates to a foreign tree (the archive package's)
   adds a method answering that tree's admission.")
  (:method (item)
    (if (foreign-node-p item)
        (let* ((root (root item))
               (copy (or (gethash root *admitted-documents*)
                         (%copy-foreign-root root))))
          (if (eq root item)
              copy
              (%follow-node-path copy (%node-path item))))
        item)))

(defun admit-value (value)
  "VALUE, a single item or a sequence (a list), with every item ADMIT-NODE'd;
   VALUE itself, not a copy of the list, when no item changed."
  (if (consp value)
      (let ((admitted (mapcar #'admit-node value)))
        (if (every #'eq admitted value) value admitted))
      (admit-node value)))

(defun admit-bindings (bindings)
  "BINDINGS, an alist of (NAME . VALUE) — a variable's, a stylesheet
   parameter's — with every VALUE ADMIT-VALUE'd; BINDINGS itself when no
   value changed. An entry that is not a cons is kept as it is."
  (let ((admitted (mapcar (lambda (b)
                            (if (consp b)
                                (let ((value (admit-value (cdr b))))
                                  (if (eq value (cdr b)) b (cons (car b) value)))
                                b))
                          bindings)))
    (if (every #'eq admitted bindings) bindings admitted)))

(defun foreign-origin (node)
  "The caller's node a node of an ADMIT-NODE copy stands for, or NIL when
   NODE is of no such copy: the way back across the door for an API that
   hands the caller's own nodes back (ORIGIN-VALUE, at EVALUATE-XPATH's
   result and the other exits; XPointer's, which mapped its own until
   internal record of 2026-11-19, receives them through EVALUATE-XPATH). A namespace node answers
   the namespace node of the caller's element with that prefix."
  (let ((origin (and (node-p node)
                     (gethash (root node) *foreign-origins*))))
    (and origin
         (%follow-node-path origin (%node-path node)))))

(defun origin-value (value)
  "VALUE as a caller receives it: a single item or a sequence (a list) with
   every node of an ADMIT-NODE copy replaced by the caller's node it stands
   for (FOREIGN-ORIGIN), and every other item — a node the engine made, an
   atomic value, a map — as itself (internal record of 2026-11-19, decision of 2026-11-19). VALUE itself,
   not a copy of the list, when nothing maps; nothing walked while no copy
   lives."
  (if (zerop (hash-table-count *foreign-origins*))
      value
      (flet ((origin (item) (or (foreign-origin item) item)))
        (if (consp value)
            (let ((mapped (mapcar #'origin value)))
              (if (every #'eq mapped value) value mapped))
            (origin value)))))

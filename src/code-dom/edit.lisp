;;;; edit.lisp — Structural editing primitives for CL Code DOM.
;;;;
;;;; Operations that mutate the DOM tree in place. After editing,
;;;; use serialize-file to write changes back to disk.

(in-package #:cl-xml-vocabularies/code-dom)

(defvar *cl-qualified-packages* nil
  "Inside CODE-QUERY, each CL-qualified name test's PKG (as the reader
   cases it) to (FOUND . READINGS): whether FIND-PACKAGE answered it in
   the reading package of any element the query tested, and the reading
   packages where it did not. A PKG found in none is
   CODE-QUERY-UNKNOWN-PACKAGE once the query is evaluated (internal record of 2026-11-18): a
   file's own IN-PACKAGE form is read in the package before it, which
   need not know the file's nicknames, so one element cannot decide.")

;;; ===================================================================
;;; Query — XPath on code DOM
;;; ===================================================================

(defun code-query (dom xpath-expr)
  "Evaluate an XPath expression against a code DOM tree.
   Returns the result (typically a list of matching nodes).

   Unit: one entry per matching NODE of the code DOM (a form, a call, a
   clause, a keyword ...), as the XPath selects them; one concept can land
   under several node shapes, so a count from one XPath can under-count.

   THE DOOR OF THE CL-QUALIFIED NAME (internal record of 2026-11-18, decision of 2026-11-18). Here, and
   in no other XPath door, `pkg::sym' whose first name is no axis is a
   name test (PARSER:*CL-QUALIFIED-NAMES*): the elements whose symbol,
   read as the element's file reads it, IS PKG::SYM — qualified or not
   (CL-QUALIFIED-NAME-MATCHES-P below; internal record of 2026-11-19, decision of 2026-11-18); a PKG
   that names no package in the file of any element the query tested is
   CODE-QUERY-UNKNOWN-PACKAGE. Every other door refuses the text
   XPST0003, as XPath 4.0 A.1 says."
  (let ((cl-xml-vocabularies/parser:*cl-qualified-names* t)
        (*cl-qualified-packages* (make-hash-table :test 'equal)))
    (multiple-value-prog1
        (xeval:evaluate-xpath xpath-expr
          :environment (xeval:make-environment :context-item dom))
      (maphash (lambda (name entry)
                 (unless (car entry)
                   (error 'code-query-unknown-package :name name :reading (reverse (cdr entry)))))
               *cl-qualified-packages*))))

(define-condition code-query-unknown-package (error)
  ((name :initarg :name :reader code-query-unknown-package-name)
   (reading :initarg :reading :reader code-query-unknown-package-reading))
  (:report (lambda (c stream)
             (format stream "code-query: no package ~A in ~{~A~^, ~}, where the queried file reads it (~A::)"
                     (code-query-unknown-package-name c)
                     (code-query-unknown-package-reading c)
                     (code-query-unknown-package-name c))))
  (:documentation
   "A CL-qualified name test's PKG that FIND-PACKAGE answers in none of
    the packages the queried file's elements are read in (READING, their
    names): an error naming it, never an empty match (internal record of 2026-11-18, decision
    605)."))

(defun reading-package (node)
  "The package NODE's form is read in, as READ-ORIGIN reads it: the one the
   IN-PACKAGE before its top-level form named; with none, or one the image
   lacks, the DEFAULT (CALL-IN-DEFAULT-PACKAGE) — COMMON-LISP-USER, whose
   names its FIND-PACKAGE sees — and a second value T. Until internal record of 2026-11-19
   (decision of 2026-11-18) that was the caller's *PACKAGE*, so the caller's
   package-local nicknames decided the query. A node the builder makes
   with no origin of its own (a body, a parameter list) is read where its
   nearest ancestor with one is; only a tree built from live forms, which
   has none, is read in the image's *PACKAGE*."
  (let ((top (loop for n = node then (node-parent n)
                   while n
                   thereis (cdr (node-origin n)))))
    (cond ((null top) (values *package* nil))
          ((and (lex-top-package top) (find-package (lex-top-package top))))
          (t (values (find-package "COMMON-LISP-USER") t)))))

(defun symbol-token (node)
  "The token parse node naming NODE's symbol: a symbol atom's own, a
   call's head; NIL for any other node."
  (let ((pn (car (node-origin node))))
    (when pn
      (case (sp:node-kind pn)
        (:token pn)
        (:list (and (string= (node-tag node) "call")
                    (let ((head (first (significant-children pn))))
                      (and head (eq (sp:node-kind head) :token) head))))))))

(defun default-symbol (name)
  "The symbol an unqualified NAME is in the DEFAULT package: an external
   symbol of a package it uses (DEFAULT-PACKAGE-USES), or NIL."
  (loop for u in (default-package-uses)
        thereis (multiple-value-bind (s status) (find-symbol name u)
                  (and (eq status :external) s))))

(defun token-symbol (token reading default-p)
  "NODE-SYMBOL's answer for TOKEN, a token parse node, read in READING
   (DEFAULT-P: the DEFAULT package)."
  (let ((p (sp:node-package token)) (name (sp:node-name token)))
    (flet ((in (home) (values (and home (find-symbol name home)) home name)))
      (cond ((eq p :keyword) (in (find-package "KEYWORD")))
            ((eq p :uninterned) (values nil nil name))
            ((stringp p) (in (let ((*package* reading)) (find-package p))))
            (default-p (values (default-symbol name) nil name))
            (t (in reading))))))

(defun live-node-symbol (node)
  "NODE-SYMBOL's answer for a NODE built from a live form: its own symbol,
   a call's head, or NIL NIL NIL."
  (let* ((form (slot-value node 'source))
         (s (cond ((and (consp form) (string= (node-tag node) "call")) (car form))
                  ((typep node 'code-atom) form))))
    (if (and s (symbolp s))
        (values s (symbol-package s) (symbol-name s))
        (values nil nil nil))))

(defun node-symbol (node reading default-p)
  "The symbol NODE names — a symbol atom's, a call's head — as READ makes
   it in READING (DEFAULT-P: in the DEFAULT package, READING-PACKAGE),
   interning nothing (internal record of 2026-11-19, decision of 2026-11-18): (values SYMBOL HOME NAME).
   SYMBOL is the symbol that exists, or NIL with HOME the package READ
   would intern NAME in — NIL where that is no live package (#:x, a
   qualifier naming no package, the DEFAULT package). An unqualified token
   is looked up in READING, so a FORMAT read in a package using CL is
   CL:FORMAT and a shadowed one is not. A node built from a live form
   answers its own symbol; a node no token names, NIL NIL NIL."
  (let ((token (symbol-token node)))
    (cond (token (token-symbol token reading default-p))
          ((node-origin node) (values nil nil nil))
          (t (live-node-symbol node)))))

(defmethod nav:cl-qualified-name-matches-p ((node code-node) package-name symbol-name)
  "The CL-qualified name test `PKG::SYM' as the queried file's reader
   resolves it (internal record of 2026-11-18, decision of 2026-11-18). PKG and SYM are read as the CL
   reader reads an unescaped token under the standard readtable — upcased,
   readtable case :upcase (CLHS 23.1.2) — so `xeval::evaluate-xpath',
   `xeval::EVALUATE-XPATH' and `XEVAL::Evaluate-Xpath' are one name, and
   none of them is a symbol written |evaluate-xpath|. PKG is found by
   FIND-PACKAGE in the package NODE's file is read in (READING-PACKAGE:
   its package-local nicknames first). A form or atom matches when the
   symbol it names, read in that package (NODE-SYMBOL), IS PKG::SYM —
   identity (internal record of 2026-11-19, decision of 2026-11-18): an unqualified FORMAT read in a
   package using CL is cl::format, a shadowed FORMAT is not, and a
   qualifier written by a nickname or the full name is the same package.
   Where neither symbol exists, the two match when READ would intern them
   in the same package under the same name; nothing is interned. The
   written qualifier stays @package, which this test no longer compares
   (until internal record of 2026-11-19 an unqualified symbol was never a match). Where PKG
   names no package in NODE's reading package NODE is no match, and
   CODE-QUERY is told (*CL-QUALIFIED-PACKAGES*): a PKG found in no
   element's reading package is CODE-QUERY-UNKNOWN-PACKAGE, outside
   CODE-QUERY at once. Until internal record of 2026-11-18 NODE-TEST-MATCHES-P matched @name
   by STRING-EQUAL and @package by case-insensitive substring, with no
   package looked up."
  (typecase node
    ((or code-form code-atom)
     (multiple-value-bind (reading default-p) (reading-package node)
       (let* ((*package* reading)
              (pkg (string-upcase package-name))
              (sym (string-upcase symbol-name))
              (wanted (find-package pkg)))
         (cond (*cl-qualified-packages*
                (let ((entry (or (gethash pkg *cl-qualified-packages*)
                                 (setf (gethash pkg *cl-qualified-packages*) (list nil)))))
                  (if wanted
                      (setf (car entry) t)
                      (pushnew (package-name *package*) (cdr entry) :test #'string=))))
               ((null wanted)
                (error 'code-query-unknown-package :name pkg :reading (list (package-name *package*)))))
         (when wanted
           (multiple-value-bind (found home name) (node-symbol node reading default-p)
             (and name
                  (string= name sym)
                  (let ((target (find-symbol sym wanted)))
                    (if target
                        (eq found target)
                        (and (null found) home (eq home wanted))))))))))
    (t nil)))

;;; ===================================================================
;;; Editing primitives
;;; ===================================================================

(defun code-replace (node new-form)
  "Replace NODE in its parent with a new DOM subtree built from NEW-FORM.
   Returns the new node."
  (let ((parent (node-parent node)))
    (unless parent
      (error "Cannot replace a root node"))
    (let ((new-node (make-instance 'code-form :tag "temp")))
      ;; Build DOM from new form into a temporary parent
      (form-to-dom new-form new-node)
      (let ((replacement (first (node-children new-node))))
        ;; the file's text: only NODE's span changes (splice.lisp)
        (record-splice :replace node replacement)
        ;; Splice into parent's child list
        (setf (node-children parent)
              (substitute replacement node (node-children parent) :test #'eq))
        (setf (node-parent replacement) parent)
        (setf (node-parent node) nil)
        ;; Clear source form on parent to trigger reconstruction
        (invalidate-ancestors parent)
        replacement))))

(defun code-insert-before (node new-form)
  "Insert a new form before NODE in its parent's child list.
   Returns the new node."
  (let ((parent (node-parent node)))
    (unless parent
      (error "Cannot insert before a root node"))
    (let ((new-node (make-instance 'code-form :tag "temp")))
      (form-to-dom new-form new-node)
      (let ((insertion (first (node-children new-node))))
        (record-splice :insert-before node insertion) ; splice.lisp
        (setf (node-parent insertion) parent)
        (let ((pos (position node (node-children parent) :test #'eq)))
          (setf (node-children parent)
                (append (subseq (node-children parent) 0 pos)
                        (list insertion)
                        (subseq (node-children parent) pos))))
        (invalidate-ancestors parent)
        insertion))))

(defun code-insert-after (node new-form)
  "Insert a new form after NODE in its parent's child list.
   Returns the new node."
  (let ((parent (node-parent node)))
    (unless parent
      (error "Cannot insert after a root node"))
    (let ((new-node (make-instance 'code-form :tag "temp")))
      (form-to-dom new-form new-node)
      (let ((insertion (first (node-children new-node))))
        (record-splice :insert-after node insertion) ; splice.lisp
        (setf (node-parent insertion) parent)
        (let ((pos (1+ (position node (node-children parent) :test #'eq))))
          (setf (node-children parent)
                (append (subseq (node-children parent) 0 pos)
                        (list insertion)
                        (subseq (node-children parent) pos))))
        (invalidate-ancestors parent)
        insertion))))

(defun code-delete (node)
  "Remove NODE from its parent's child list."
  (let ((parent (node-parent node)))
    (unless parent
      (error "Cannot delete a root node"))
    (record-splice :delete node)        ; splice.lisp
    (setf (node-children parent)
          (remove node (node-children parent) :test #'eq))
    (setf (node-parent node) nil)
    (invalidate-ancestors parent)
    node))

(defun code-wrap (node wrapper-template)
  "Wrap NODE inside a new form built from WRAPPER-TEMPLATE.
   WRAPPER-TEMPLATE is a form where the symbol PLACEHOLDER marks where
   the wrapped node should go.
   Example: (code-wrap node '(handler-case PLACEHOLDER (error (e) nil)))"
  (let* ((parent (node-parent node))
         (wrapper-parent (make-instance 'code-form :tag "temp")))
    (unless parent
      (error "Cannot wrap a root node"))
    ;; Build wrapper DOM
    (form-to-dom wrapper-template wrapper-parent)
    (let ((wrapper (first (node-children wrapper-parent))))
      ;; the file's text: the wrapper printed round NODE's own text, comments
      ;; and all (splice.lisp) — recorded while NODE is still in the file
      (record-splice :replace node wrapper node)
      ;; Find the placeholder and replace with the original node
      (labels ((find-and-replace (n)
                 (setf (node-children n)
                       (loop for child in (node-children n)
                             if (and (typep child 'code-atom)
                                     (string= (cdr (assoc "name"
                                                    (node-attributes-alist child)
                                                    :test #'string=))
                                              "PLACEHOLDER"))
                             collect (progn (setf (node-parent node) n) node)
                             else collect (progn (find-and-replace child) child)))))
        (find-and-replace wrapper))
      ;; the wrapper's own source form is still the template, PLACEHOLDER
      ;; and all: it printed so until 2026-10-09 (serialize-form uses an
      ;; unmodified node's source form), so it is invalidated too
      (invalidate-ancestors (node-parent node))
      ;; Splice wrapper into parent
      (setf (node-children parent)
            (substitute wrapper node (node-children parent) :test #'eq))
      (setf (node-parent wrapper) parent)
      (invalidate-ancestors parent)
      wrapper)))

(defun code-edit-file (file-node &optional path)
  "Write a modified code-file DOM node back to disk.
   Uses the original file path unless PATH is given. The text written is
   the file's own with only the edited spans replaced (FILE-SPLICED-TEXT,
   splice.lisp): until 2026-10-09 every top-level form an edit touched was
   reprinted through PPRINT, its comments, layout and reader conditionals
   lost. A tree with no projection, or one an edit left to be reprinted
   whole, still goes through SERIALIZE-FILE."
  (let ((target (or path (file-path file-node))))
    (unless target
      (error "No file path available"))
    (let ((spliced (file-spliced-text file-node)))
      (if spliced
          (with-open-file (f target :direction :output :if-exists :supersede
                                    :if-does-not-exist :create :external-format :utf-8)
            (write-string spliced f))
          (serialize-file file-node :path target)))))

;;; ===================================================================
;;; Structural editing: Composition (1→1 pipe)
;;; ===================================================================

(defun code-compose (node operator &rest extra-args)
  "Wrap NODE inside a new form (OPERATOR <node> EXTRA-ARGS...).
   Composition: the outer function consumes the inner.

   (code-compose node 'abs) transforms (1+ x) → (abs (1+ x))

   Returns the new wrapper node."
  (let ((parent (node-parent node)))
    (unless parent
      (error "Cannot compose around a root node"))
    (let* ((form (serialize-form node))
           (wrapper-form (append (list operator form) extra-args)))
      (code-replace node wrapper-form))))

(defun code-decompose (node &key (child-index 0))
  "Remove NODE's outer form, promoting the selected child to its position.
   Inverse of code-compose.

   (code-decompose node) transforms (abs (1+ x)) → (1+ x)

   Returns the promoted child node."
  (let ((parent (node-parent node)))
    (unless parent
      (error "Cannot decompose a root node"))
    (unless (typep node 'code-form)
      (error "Cannot decompose an atom"))
    (let* ((children (node-children node))
           ;; For forms with structural children (body, params etc.),
           ;; get the content children — skip structural wrappers
           (content-children
             (or (let ((body (find "body" children :key #'node-tag :test #'string=)))
                   (when body (node-children body)))
                 ;; For call/generic forms, children are the arguments
                 children))
           (child (nth child-index content-children)))
      (unless child
        (error "No child at index ~D to promote" child-index))
      (let ((child-form (serialize-form child)))
        (code-replace node child-form)))))

;;; ===================================================================
;;; Structural editing: Positional combination (n→1 gather)
;;; ===================================================================

(defun code-gather (nodes operator)
  "Gather consecutive sibling NODES under a new (OPERATOR ...) form.
   Positional combination: multiple inner forms feed one outer.

   (code-gather (list a b c) 'list) transforms a b c → (list a b c)

   NODES must be consecutive children of the same parent.
   Returns the new gathering node."
  (unless nodes
    (error "No nodes to gather"))
  (let* ((parent (node-parent (first nodes)))
         (parent-children (node-children parent)))
    ;; Verify all nodes share the same parent
    (dolist (n nodes)
      (unless (eq (node-parent n) parent)
        (error "All nodes must be siblings (same parent)")))
    ;; Verify nodes are consecutive in parent's child list
    (let* ((first-pos (position (first nodes) parent-children :test #'eq))
           (last-pos (position (car (last nodes)) parent-children :test #'eq)))
      (unless (and first-pos last-pos
                   (= (- last-pos first-pos) (1- (length nodes))))
        (error "Nodes must be consecutive siblings"))
      ;; Build the new form
      (let* ((child-forms (mapcar #'serialize-form nodes))
             (new-form (cons operator child-forms))
             ;; Build DOM for the new form
             (temp-parent (make-instance 'code-form :tag "temp"))
             (_ (form-to-dom new-form temp-parent))
             (new-node (first (node-children temp-parent))))
        (declare (ignore _))
        ;; Splice: replace the span of nodes with the single new node
        (setf (node-children parent)
              (append (subseq parent-children 0 first-pos)
                      (list new-node)
                      (subseq parent-children (1+ last-pos))))
        (setf (node-parent new-node) parent)
        ;; Detach old nodes
        (dolist (n nodes)
          (setf (node-parent n) nil))
        (invalidate-ancestors parent)
        new-node))))

(defun code-scatter (node)
  "Dissolve NODE, splicing its children into the parent's child list.
   Inverse of code-gather.

   (code-scatter node) transforms (list a b c) → a b c

   Returns the list of promoted children."
  (let ((parent (node-parent node)))
    (unless parent
      (error "Cannot scatter a root node"))
    (unless (typep node 'code-form)
      (error "Cannot scatter an atom"))
    (let* ((children (node-children node))
           ;; Serialize and rebuild each child as a fresh node
           (child-forms (mapcar #'serialize-form children))
           (new-nodes
             (loop for form in child-forms
                   collect (let ((temp (make-instance 'code-form :tag "temp")))
                             (form-to-dom form temp)
                             (first (node-children temp)))))
           (pos (position node (node-children parent) :test #'eq)))
      ;; Splice children into parent's child list
      (setf (node-children parent)
            (append (subseq (node-children parent) 0 pos)
                    new-nodes
                    (subseq (node-children parent) (1+ pos))))
      ;; Set parent pointers
      (dolist (n new-nodes)
        (setf (node-parent n) parent))
      (setf (node-parent node) nil)
      (invalidate-ancestors parent)
      new-nodes)))

;;; ===================================================================
;;; Structural editing: Binding combination (extract/inline)
;;; ===================================================================

(defun find-enclosing-body (node)
  "Walk up from NODE to find the nearest ancestor with a \"body\" child.
   Returns (values body-bearer body-node) or NIL."
  (let ((current (node-parent node)))
    (loop while current do
      (let ((body (find "body" (node-children current) :key #'node-tag :test #'string=)))
        (when body
          (return-from find-enclosing-body (values current body))))
      (setf current (node-parent current)))
    nil))

(defun code-extract (node name &key (operator 'let))
  "Extract NODE into a binding in a new or existing let/let* form.
   Binding combination: names the value and substitutes a reference.

   OPERATOR is LET (pure combination) or LET* (composition-then-combination).

   (code-extract node 'temp) in body of (defun foo (x) (bar (+ x 1)))
   → (defun foo (x) (let ((temp (+ x 1))) (bar temp)))

   Returns the let/let* node."
  (let ((name-string (if (stringp name) name (symbol-name name)))
        (name-symbol (if (symbolp name) name (intern name))))
    (multiple-value-bind (bearer body-node) (find-enclosing-body node)
      (unless bearer
        (error "No enclosing body-bearing form found"))
      ;; Get the form to extract before modifying anything
      (let ((extracted-form (serialize-form node))
            (body-forms (mapcar #'serialize-form (live-children body-node))))
        ;; Substitute all occurrences of the extracted form with the name
        (let ((new-body (subst name-symbol extracted-form body-forms :test #'equal)))
          ;; Check if bearer is already a let/let* of the same type
          (if (and (member (node-tag bearer) '("let" "let-star") :test #'string=)
                   (string-equal (cdr (assoc "operator" (node-attributes-alist bearer) :test #'string=))
                                 (symbol-name operator)))
              ;; Add binding to existing let/let*
              (let* ((bindings-node (find "bindings" (node-children bearer)
                                          :key #'node-tag :test #'string=))
                     (existing-bindings
                       (when bindings-node
                         (loop for b in (node-children bindings-node)
                               collect (let ((bname (cdr (assoc "name" (node-attributes-alist b)
                                                                :test #'string=))))
                                         (if (node-children b)
                                             (list (intern bname) (serialize-form (first (node-children b))))
                                             (intern bname))))))
                     (new-bindings (append existing-bindings
                                          (list (list name-symbol extracted-form))))
                     (new-form (cons operator (cons new-bindings new-body))))
                (code-replace bearer new-form))
              ;; Wrap body in a new let/let*
              (let* ((new-let `(,operator ((,name-symbol ,extracted-form)) ,@new-body))
                     ;; Replace body contents with the let form
                     (new-bearer-form (serialize-form bearer)))
                ;; Rebuild bearer: replace its body with the let-wrapped version
                ;; Find and replace the body portion in the serialized bearer
                (let* ((body-pos (position body-node (node-children bearer) :test #'eq))
                       (temp (make-instance 'code-form :tag "temp")))
                  ;; Clear old body children and replace with let
                  (setf (node-children body-node) nil)
                  (form-to-dom new-let temp)
                  (let ((let-node (first (node-children temp))))
                    (setf (node-parent let-node) body-node)
                    (setf (node-children body-node) (list let-node))
                    (invalidate-ancestors body-node)
                    let-node)))))))))

(defun code-inline (let-node binding-name)
  "Inline a binding from a let/let* form, substituting its value everywhere.
   Inverse of code-extract.

   BINDING-NAME is a string naming the binding to inline.

   For LET: substitutes value for references in body.
   For LET*: substitutes in body AND in later bindings.

   If the last binding is removed, the let/let* is dissolved (decompose).
   Returns the modified node."
  (unless (member (node-tag let-node) '("let" "let-star") :test #'string=)
    (error "code-inline requires a let or let* node, got ~A" (node-tag let-node)))
  (let* ((is-let* (string= (node-tag let-node) "let-star"))
         (source (or (node-source-form let-node) (serialize-form let-node)))
         (op (car source))
         (bindings (second source))
         (body (cddr source))
         ;; Find the target binding
         (target-pos (position binding-name bindings
                               :key (lambda (b) (symbol-name (if (consp b) (car b) b)))
                               :test #'string-equal))
         (target-binding (when target-pos (nth target-pos bindings)))
         (value (if (consp target-binding) (second target-binding) nil))
         (name-sym (if (consp target-binding) (car target-binding) target-binding)))
    (unless target-binding
      (error "No binding named ~S found in ~A" binding-name (node-tag let-node)))
    ;; Remove binding from list
    (let ((remaining-bindings (remove target-binding bindings :test #'eq)))
      ;; Substitute value for name in body
      (let ((new-body (subst value name-sym body :test #'equal)))
        ;; For let*, also substitute in later bindings
        (when is-let*
          (setf remaining-bindings
                (loop for b in remaining-bindings
                      for i from 0
                      collect (if (and (consp b)
                                       (> (position b bindings :test #'eq) target-pos))
                                  (list (car b) (subst value name-sym (second b) :test #'equal))
                                  b))))
        (if remaining-bindings
            ;; Still has bindings — rebuild let/let*
            (code-replace let-node `(,op ,remaining-bindings ,@new-body))
            ;; No bindings left — dissolve the let, promote body
            (if (= (length new-body) 1)
                (code-replace let-node (first new-body))
                ;; Multiple body forms: wrap in progn
                (code-replace let-node `(progn ,@new-body))))))))

;;; ===================================================================
;;; Structural editing: Function-level binding (extract/inline function)
;;; ===================================================================

(defun find-enclosing-defun (node)
  "Walk up from NODE to find the nearest enclosing defun/defmethod/defmacro.
   Returns the definition node or NIL."
  (let ((current (node-parent node)))
    (loop while current do
      (when (member (node-tag current) '("defun" "defmacro" "defmethod")
                    :test #'string=)
        (return-from find-enclosing-defun current))
      (setf current (node-parent current)))
    nil))

(defun collect-free-variables (form params)
  "Collect symbols in FORM that appear in PARAMS (the enclosing function's
   parameter list). These become the extracted function's parameters.
   Returns a list of symbols in the order they appear in PARAMS."
  (let ((found nil))
    (labels ((walk (f)
               (cond
                 ((and (symbolp f) (member f params :test #'eq))
                  (pushnew f found :test #'eq))
                 ((consp f)
                  (walk (car f))
                  (walk (cdr f))))))
      (walk form))
    ;; Return in parameter order
    (remove-if-not (lambda (p) (member p found :test #'eq)) params)))

(defun extract-defun-params (defun-node)
  "Extract the flat list of parameter names from a defun node's params child.
   Strips &optional, &key, &rest markers and destructuring."
  (let ((params-node (find "params" (node-children defun-node)
                            :key #'node-tag :test #'string=)))
    (when params-node
      (let ((params-form (or (node-source-form params-node)
                             (serialize-form params-node))))
        (when (listp params-form)
          (loop for p in params-form
                when (and (symbolp p)
                          (not (member p '(&optional &key &rest &body &allow-other-keys
                                          &aux &whole &environment)
                                       :test #'eq)))
                collect p
                when (and (consp p) (symbolp (car p)))
                collect (car p)))))))

(defun code-extract-function (node name &key params (scope :toplevel) (local-operator 'flet))
  "Extract NODE into a new function, replacing it with a call.
   Function-level binding combination: names a computation and makes it reusable.

   NODE is the subexpression to extract.
   NAME is the new function name (symbol or string).
   PARAMS, if given, is the parameter list for the new function.
   SCOPE controls where the function is placed:
     :TOPLEVEL (default) — new defun as sibling before enclosing definition.
       Free variables become parameters; call passes them as arguments.
     :LOCAL — flet/labels inside enclosing body.
       Free variables are captured from lexical scope; no parameters needed.
   LOCAL-OPERATOR is FLET (default) or LABELS (for recursive helpers).
     Only used when SCOPE is :LOCAL.

   Examples:
     ;; :toplevel — free var x becomes a parameter
     (defun foo (x) (bar (+ x 1) (* x 2)))
     → (defun compute-offset (x) (+ x 1))
       (defun foo (x) (bar (compute-offset x) (* x 2)))

     ;; :local — x captured from enclosing scope, zero params
     (defun foo (x) (bar (+ x 1) (* x 2)))
     → (defun foo (x)
         (flet ((compute-offset () (+ x 1)))
           (bar (compute-offset) (* x 2))))

   Returns (values definition-node call-node)."
  (let* ((name-symbol (if (symbolp name) name (intern (string-upcase name))))
         (enclosing (find-enclosing-defun node))
         (extracted-form (serialize-form node)))
    (unless enclosing
      (error "No enclosing defun/defmethod/defmacro found"))
    (ecase scope
      (:toplevel
       ;; Determine parameters — infer from free variables
       (let* ((inferred-params (when (null params)
                                 (let ((enclosing-params (extract-defun-params enclosing)))
                                   (collect-free-variables extracted-form enclosing-params))))
              (fn-params (or params inferred-params))
              (new-defun `(defun ,name-symbol ,fn-params ,extracted-form))
              (call-form (cons name-symbol fn-params)))
         (let ((defun-node (code-insert-before enclosing new-defun)))
           (let ((call-node (code-replace node call-form)))
             (values defun-node call-node)))))
      (:local
       ;; Local: flet/labels — free vars are captured, params are explicit only
       (let* ((fn-params (or params nil))
              (call-form (cons name-symbol fn-params)))
         (multiple-value-bind (bearer body-node) (find-enclosing-body node)
           (unless bearer
             (error "No enclosing body-bearing form found"))
           ;; Serialize body forms, substituting extracted expr with call
           (let* ((body-forms (mapcar #'serialize-form (live-children body-node)))
                  (new-body (subst call-form extracted-form body-forms :test #'equal))
                  ;; Build the flet/labels wrapping the body
                  (flet-form `(,local-operator ((,name-symbol ,fn-params ,extracted-form))
                                ,@new-body)))
             ;; Replace body contents with flet/labels
             (setf (node-children body-node) nil)
             (let ((temp (make-instance 'code-form :tag "temp")))
               (form-to-dom flet-form temp)
               (let ((flet-node (first (node-children temp))))
                 (setf (node-parent flet-node) body-node)
                 (setf (node-children body-node) (list flet-node))
                 (invalidate-ancestors body-node)
                 ;; Find the call node inside the new flet for return value
                 (values flet-node flet-node))))))))))

(defun find-enclosing-flet (call-node call-name)
  "Walk up from CALL-NODE to find an enclosing flet/labels that defines CALL-NAME.
   Returns (values flet-node binding-source) or NIL."
  (let ((current (node-parent call-node)))
    (loop while current do
      (when (member (node-tag current) '("flet" "labels") :test #'string=)
        (let ((source (or (node-source-form current) (serialize-form current))))
          (when source
            (let ((binding (find call-name (second source)
                                 :key (lambda (b) (symbol-name (car b)))
                                 :test #'string-equal)))
              (when binding
                (return-from find-enclosing-flet (values current binding)))))))
      (setf current (node-parent current)))
    nil))

(defun code-inline-function (call-node &optional defun-node)
  "Inline a function call, replacing it with the function's body.
   Inverse of code-extract-function.

   CALL-NODE is the call to inline.
   DEFUN-NODE, if given, is the definition to inline from.

   Searches for the definition in this order:
   1. Explicit DEFUN-NODE argument
   2. Enclosing flet/labels binding (for :local extractions)
   3. Sibling defun (for :toplevel extractions)

   Substitutes actual arguments for formal parameters in the body.
   If the defun has a single body form, it replaces the call directly.
   If multiple body forms, wraps in progn.

   For toplevel defuns: the defun is deleted after inlining.
   For flet/labels: if the last binding is removed, the flet/labels is
   dissolved and its body forms are promoted. If other bindings remain,
   only the target binding is removed.

   Examples:
     ;; Toplevel:
     (defun compute-offset (x) (+ x 1))
     (defun foo (x) (bar (compute-offset x) (* x 2)))
     → (defun foo (x) (bar (+ x 1) (* x 2)))

     ;; Local flet:
     (defun foo (x)
       (flet ((compute-offset () (+ x 1)))
         (bar (compute-offset) (* x 2))))
     → (defun foo (x) (bar (+ x 1) (* x 2)))

   Returns the node that replaced the call."
  (unless (string= (node-tag call-node) "call")
    (error "code-inline-function requires a call node, got ~A" (node-tag call-node)))
  (let* ((call-name (cdr (assoc "name" (node-attributes-alist call-node) :test #'string=)))
         (source (or (node-source-form call-node) (serialize-form call-node)))
         (actual-args (cdr source)))
    (unless call-name
      (error "Call node has no name attribute"))
    ;; Try to find the definition: flet/labels first, then toplevel defun
    (multiple-value-bind (flet-node flet-binding) (find-enclosing-flet call-node call-name)
      (cond
        ;; Case 1: explicit defun-node provided
        (defun-node
         (inline-from-defun call-node defun-node actual-args))
        ;; Case 2: found in enclosing flet/labels
        (flet-node
         (inline-from-flet call-node flet-node flet-binding actual-args))
        ;; Case 3: search for sibling defun
        (t
         (let* ((enclosing (find-enclosing-defun call-node))
                (parent (when enclosing (node-parent enclosing))))
           (when parent
             (setf defun-node
                   (find-if (lambda (n)
                              (and (string= (node-tag n) "defun")
                                   (string-equal (cdr (assoc "name" (node-attributes-alist n)
                                                             :test #'string=))
                                                 call-name)))
                            (node-children parent))))
           (unless defun-node
             (error "No definition for ~S found (checked flet/labels and sibling defuns)"
                    call-name))
           (inline-from-defun call-node defun-node actual-args)))))))

(defun extract-function-body (source)
  "Extract the body forms from a function definition source form,
   skipping docstrings and declare forms.
   Works for both (defun name params body...) and (name params body...) flet bindings."
  (let ((body (if (member (car source) '(defun defmacro) :test #'eq)
                  (cdddr source)   ; skip defun, name, params
                  (cddr source)))) ; skip name, params (flet binding)
    ;; Skip docstring
    (when (and (stringp (car body)) (cdr body))
      (pop body))
    ;; Skip declare forms
    (loop while (and body (consp (car body)) (eq (caar body) 'declare))
          do (pop body))
    body))

(defun substitute-params (body formal-params actual-args)
  "Substitute actual arguments for formal parameters in body forms."
  (loop with result = body
        for param in formal-params
        for arg in actual-args
        when (and (symbolp param)
                  (not (member param '(&optional &key &rest &body)
                              :test #'eq)))
        do (setf result (subst arg param result :test #'eq))
        finally (return result)))

(defun inline-from-defun (call-node defun-node actual-args)
  "Inline a call from a toplevel defun. Deletes the defun after inlining."
  (let* ((defun-source (or (node-source-form defun-node) (serialize-form defun-node)))
         (formal-params (third defun-source))
         (body (extract-function-body defun-source))
         (substituted (substitute-params body formal-params actual-args)))
    (let ((replacement
            (if (= (length substituted) 1)
                (code-replace call-node (first substituted))
                (code-replace call-node `(progn ,@substituted)))))
      (code-delete defun-node)
      replacement)))

(defun inline-from-flet (call-node flet-node binding actual-args)
  "Inline a call from an enclosing flet/labels binding.
   If last binding, dissolves the flet/labels entirely."
  (let* ((formal-params (second binding))
         (body (extract-function-body binding))
         (substituted (substitute-params body formal-params actual-args))
         ;; Get the flet source to check remaining bindings
         (flet-source (or (node-source-form flet-node) (serialize-form flet-node)))
         (op (car flet-source))
         (all-bindings (second flet-source))
         (flet-body (cddr flet-source))
         (remaining-bindings (remove binding all-bindings :test #'equal)))
    ;; First, substitute the call with the body in the flet's body
    (let* ((call-form (or (node-source-form call-node) (serialize-form call-node)))
           (new-flet-body (subst (if (= (length substituted) 1)
                                     (first substituted)
                                     `(progn ,@substituted))
                                 call-form flet-body :test #'equal)))
      (if remaining-bindings
          ;; Other bindings remain — rebuild flet with this one removed
          (code-replace flet-node `(,op ,remaining-bindings ,@new-flet-body))
          ;; Last binding — dissolve the flet, promote body
          (if (= (length new-flet-body) 1)
              (code-replace flet-node (first new-flet-body))
              (code-replace flet-node `(progn ,@new-flet-body)))))))

;;; ===================================================================
;;; Helpers
;;; ===================================================================

(defun invalidate-ancestors (node)
  "Clear source-form on NODE and all ancestors to force reconstruction
   during serialization."
  (when node
    (setf (node-source-form node) nil)
    (invalidate-ancestors (node-parent node))))

;;; ===================================================================
;;; Paren balance check
;;; ===================================================================

(defun balanced-parens-p (source)
  "Check whether SOURCE has balanced parentheses.
   SOURCE is a pathname or string.
   Returns T if balanced, or (values NIL line column depth) at the
   point where imbalance is detected or at EOF."
  (flet ((check-stream (stream)
           (let ((depth 0)
                 (line 1)
                 (col 0)
                 (in-string nil)
                 (in-line-comment nil)
                 (in-block-comment 0)
                 (escape nil)
                 (prev nil))
             (loop for ch = (read-char stream nil nil)
                   while ch do
                     (cond
                       ;; Previous char was backslash inside string
                       (escape (setf escape nil))
                       ;; Inside string
                       (in-string
                        (case ch
                          (#\\ (setf escape t))
                          (#\" (setf in-string nil))))
                       ;; Inside line comment
                       (in-line-comment
                        (when (char= ch #\Newline)
                          (setf in-line-comment nil)))
                       ;; Inside block comment #| ... |#
                       ((plusp in-block-comment)
                        (cond
                          ((and (char= ch #\|) (eql prev #\#))
                           (incf in-block-comment)
                           (setf prev nil ch nil))  ; don't double-count
                          ((and (char= ch #\#) (eql prev #\|))
                           (decf in-block-comment)
                           (setf prev nil ch nil))))
                       ;; Normal context
                       (t
                        (case ch
                          (#\" (setf in-string t))
                          (#\; (setf in-line-comment t))
                          (#\( (incf depth))
                          (#\) (decf depth)
                                (when (minusp depth)
                                  (return-from balanced-parens-p
                                    (values nil line col depth)))))))
                     (if (char= ch #\Newline)
                         (setf line (1+ line) col 0)
                         (incf col))
                     (setf prev ch))
             (if (zerop depth)
                 t
                 (values nil line col depth)))))
    (etypecase source
      (pathname
       (with-open-file (s source :direction :input)
         (check-stream s)))
      (string
       (with-input-from-string (s source)
         (check-stream s)))
      (stream
       (check-stream source)))))

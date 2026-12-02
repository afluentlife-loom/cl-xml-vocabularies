;;;; serializer.lisp — Convert Code DOM trees back to CL source.
;;;;
;;;; Two modes:
;;;; 1. serialize-form: DOM node → CL s-expression object
;;;; 2. serialize-file: DOM file node → written .lisp file (via pprint)

(in-package #:cl-xml-vocabularies/code-dom)

;;; ===================================================================
;;; DOM → s-expression
;;; ===================================================================

(defgeneric serialize-form (node)
  (:documentation "Convert a code DOM node back to a CL s-expression.
   Prefers the stored source form when available; reconstructs from
   children when the node has been modified."))

(defmethod serialize-form ((node code-atom))
  "Atoms serialize to their original source form."
  (node-source-form node))

(defmethod serialize-form ((node code-form))
  "Compound forms serialize from stored source or reconstruct from children."
  (if (and (node-source-form node)
           (not (node-modified-p node)))
      ;; Unmodified: return original form
      (node-source-form node)
      ;; Modified: reconstruct from DOM structure
      (reconstruct-form node)))

(defun node-modified-p (node)
  "True if NODE or an ancestor has been explicitly invalidated.
   Only checks this node's source-form — does NOT recurse into children.
   invalidate-ancestors marks the modified chain; unmodified siblings
   retain their source-forms and are used verbatim."
  (and (typep node 'code-form)
       (not (typep node 'code-atom))
       (null (node-source-form node))))

;;; ===================================================================
;;; Reconstruction from DOM structure
;;; ===================================================================

(defun reconstruct-form (node)
  "Rebuild a CL form from a code-form node's children and tag."
  (let ((tag (node-tag node)))
    (cond
      ;; Definition forms: reconstruct from structured children
      ((member tag '("defun" "defmacro") :test #'string=)
       (reconstruct-defun node))
      ((string= tag "defmethod")
       (reconstruct-defmethod node))
      ((member tag '("let" "let-star") :test #'string=)
       (reconstruct-let node))
      ((string= tag "cond")
       (reconstruct-cond node))
      ((member tag '("case" "ecase" "typecase" "etypecase") :test #'string=)
       (reconstruct-case node))
      ((string= tag "if")
       (reconstruct-if node))
      ((string= tag "lambda")
       (reconstruct-lambda node))
      ;; Call / generic form
      ((string= tag "call")
       (let ((name (cdr (assoc "name" (node-attributes-alist node) :test #'string=))))
         (cons (if name (intern name) (error "call node missing name"))
               (mapcar #'serialize-form (live-children node)))))
      ;; Structural wrapper nodes (params, body, bindings, etc.)
      ((member tag '("params" "body" "bindings" "superclasses" "slots"
                      "test" "then" "else" "clause" "keyform")
               :test #'string=)
       (mapcar #'serialize-form (live-children node)))
      ;; #+/#- that holds (a parent's LIVE-CHILDREN dropped one that does not): its form
      ((string= tag "feature")
       (serialize-form (first (node-children node))))
      ;; Quote
      ((string= tag "quote")
       (list 'quote (serialize-form (first (node-children node)))))
      ;; Generic: reconstruct as operator + children
      (t
       (let ((op (cdr (assoc "operator" (node-attributes-alist node) :test #'string=))))
         (if op
             (cons (intern (string-upcase op) :cl)
                   (mapcar #'serialize-form (live-children node)))
             (mapcar #'serialize-form (live-children node))))))))

;;; A `feature' node (#+/#-) keeps both branches in the DOM, which is a
;;; projection of the text; a live form is the image's, so reconstruction
;;; keeps only the branch the reader would.

(defun feature-holds-p (node)
  "Whether `feature' NODE's form would be READ in this image: its
   @expression evaluated against *FEATURES* (and / or / not, as the
   reader's #+ does), negated for polarity `-'."
  (labels ((holds (x)
             (cond ((symbolp x) (and (member x *features*) t))
                   ((and (consp x) (eq (car x) :and)) (every #'holds (cdr x)))
                   ((and (consp x) (eq (car x) :or)) (some #'holds (cdr x)))
                   ((and (consp x) (eq (car x) :not)) (not (holds (second x))))
                   (t nil))))
    (let* ((attrs (node-attributes-alist node))
           (expr (cdr (assoc "expression" attrs :test #'string=)))
           (plus (string= (cdr (assoc "polarity" attrs :test #'string=)) "+"))
           (test (and expr (ignore-errors
                            (let ((*package* (find-package :keyword)) (*read-eval* nil))
                              (read-from-string expr))))))
      (if (holds test) plus (not plus)))))

(defun live-children (node)
  "NODE's children that are forms in this image: a `feature' child whose
   test fails is dropped, as the reader would drop it."
  (remove-if (lambda (c) (and (string= (node-tag c) "feature") (not (feature-holds-p c))))
             (node-children node)))

(defun definer-name-form (node)
  "The live name of definer NODE: read from its original text when it has
   one — a (setf f) name is a list, which @name `(SETF F)' cannot give back
   through INTERN — else @name interned, as before."
  (let ((origin (node-origin node)))
    (if origin
        (second (read-origin origin))
        (intern (cdr (assoc "name" (node-attributes-alist node) :test #'string=))))))

(defun reconstruct-defun (node)
  "Reconstruct (defun name (params) [docstring] [declares] body...)."
  (let ((name (definer-name-form node))
        (tag-sym (intern (string-upcase (node-tag node)) :cl))
        (children (node-children node))
        (result nil))
    (push tag-sym result)
    (push name result)
    ;; Params
    (let ((params-node (find "params" children :key #'node-tag :test #'string=)))
      (push (if params-node (serialize-form params-node) nil) result))
    ;; Docstring
    (let ((doc-node (find "docstring" children :key #'node-tag :test #'string=)))
      (when doc-node
        (push (node-source-form doc-node) result)))
    ;; Body
    (let ((body-node (find "body" children :key #'node-tag :test #'string=)))
      (when body-node
        (dolist (child (live-children body-node))
          (push (serialize-form child) result))))
    (nreverse result)))

(defun reconstruct-defmethod (node)
  "Reconstruct (defmethod name [qualifiers] (params) body...)."
  (let ((name (definer-name-form node))
        (quals (cdr (assoc "qualifiers" (node-attributes-alist node) :test #'string=)))
        (children (node-children node))
        (result (list 'defmethod)))
    (push name result)
    (when quals
      (dolist (q (uiop:split-string quals :separator " "))
        (push (intern (string-upcase q) :keyword) result)))
    (let ((params-node (find "params" children :key #'node-tag :test #'string=)))
      (push (if params-node (serialize-form params-node) nil) result))
    (let ((body-node (find "body" children :key #'node-tag :test #'string=)))
      (when body-node
        (dolist (child (live-children body-node))
          (push (serialize-form child) result))))
    (nreverse result)))

(defun reconstruct-let (node)
  "Reconstruct (let/let* ((var val)...) body...)."
  ;; the operator attribute, not the tag: let* is tagged `let-star'
  (let ((op (intern (string-upcase (or (cdr (assoc "operator" (node-attributes-alist node)
                                                   :test #'string=))
                                       (node-tag node)))
                    :cl))
        (children (node-children node))
        (result nil))
    (push op result)
    ;; Bindings
    (let ((bindings-node (find "bindings" children :key #'node-tag :test #'string=)))
      (push (if bindings-node
                (loop for child in (node-children bindings-node)
                      collect (let ((name (cdr (assoc "name" (node-attributes-alist child)
                                                      :test #'string=))))
                                (if (node-children child)
                                    (list (intern name)
                                          (serialize-form (first (node-children child))))
                                    (intern name))))
                nil)
            result))
    ;; Body
    (let ((body-node (find "body" children :key #'node-tag :test #'string=)))
      (when body-node
        (dolist (child (live-children body-node))
          (push (serialize-form child) result))))
    (nreverse result)))

(defun reconstruct-cond (node)
  "Reconstruct (cond (test body...)...)."
  (cons 'cond
        (loop for clause in (node-children node)
              when (string= (node-tag clause) "clause")
              collect (let ((test-node (find "test" (node-children clause)
                                             :key #'node-tag :test #'string=))
                            (body-node (find "body" (node-children clause)
                                             :key #'node-tag :test #'string=)))
                        (cons (if test-node
                                  (serialize-form (first (node-children test-node)))
                                  t)
                              (when body-node
                                (mapcar #'serialize-form (live-children body-node))))))))

(defun reconstruct-case (node)
  "Reconstruct (case/ecase keyform (key body...)...)."
  (let ((op (intern (string-upcase (node-tag node)) :cl))
        (children (node-children node))
        (result nil))
    (push op result)
    ;; Keyform
    (let ((kf (find "keyform" children :key #'node-tag :test #'string=)))
      (push (if kf (serialize-form (first (node-children kf))) nil) result))
    ;; Clauses
    (dolist (clause (remove-if-not (lambda (c) (string= (node-tag c) "clause"))
                                    children))
      (let ((key-str (cdr (assoc "key" (node-attributes-alist clause) :test #'string=)))
            (body-node (find "body" (node-children clause) :key #'node-tag :test #'string=)))
        (push (cons (cond ((string= key-str "otherwise") 'otherwise)
                          ((find #\Space key-str)
                           (mapcar (lambda (k) (read-from-string k))
                                   (uiop:split-string key-str :separator " ")))
                          (t (read-from-string key-str)))
                    (when body-node
                      (mapcar #'serialize-form (live-children body-node))))
              result)))
    (nreverse result)))

(defun reconstruct-if (node)
  "Reconstruct (if test then [else] extra...): each extra element, an
   argument past the third (BUILD-IF-CHILDREN), written back in order."
  (let ((children (node-children node))
        (result (list 'if)))
    (let ((test-node (find "test" children :key #'node-tag :test #'string=)))
      (push (if test-node (serialize-form (first (node-children test-node))) nil) result))
    (let ((then-node (find "then" children :key #'node-tag :test #'string=)))
      (push (if then-node (serialize-form (first (node-children then-node))) nil) result))
    (let ((else-node (find "else" children :key #'node-tag :test #'string=)))
      (when else-node
        (push (serialize-form (first (node-children else-node))) result)))
    (dolist (extra-node (remove "extra" children :key #'node-tag :test-not #'string=))
      (push (serialize-form (first (node-children extra-node))) result))
    (nreverse result)))

(defun reconstruct-lambda (node)
  "Reconstruct (lambda (params) body...)."
  (let ((children (node-children node))
        (result (list 'lambda)))
    (let ((params-node (find "params" children :key #'node-tag :test #'string=)))
      (push (if params-node (serialize-form params-node) nil) result))
    (let ((body-node (find "body" children :key #'node-tag :test #'string=)))
      (when body-node
        (dolist (child (live-children body-node))
          (push (serialize-form child) result))))
    (nreverse result)))

;;; ===================================================================
;;; File serialization
;;; ===================================================================

(defun serialize-file (file-node &key (stream *standard-output*) path)
  "Write a code-file DOM node back to a .lisp file.
   Unmodified top-level forms are copied verbatim from the original source.
   Only modified forms are serialized via pprint."
  (let ((*package* *package*)
        (source-path (file-path file-node))
        (source-text nil))
    ;; Read original source text for verbatim copying
    (when source-path
      (setf source-text (uiop:read-file-string source-path)))
    (flet ((write-forms (s)
             (if (and source-text (not (some #'node-modified-p (node-children file-node))))
                 ;; No modifications — write original verbatim
                 (write-string source-text s)
                 ;; Has modifications — serialize form by form
                 (serialize-forms-with-source s file-node source-text))))
      (if path
          (with-open-file (f path :direction :output
                                  :if-exists :supersede
                                  :if-does-not-exist :create)
            (write-forms f))
          (write-forms stream)))))

(defun serialize-forms-with-source (stream file-node source-text)
  "Write forms to STREAM, using original source text for unmodified forms
   and pprint for modified ones."
  (let ((*package* *package*))
    (if (null source-text)
        ;; No source text available — fall back to pprint for everything
        (dolist (child (node-children file-node))
          (let ((form (serialize-form child)))
            (when (and (consp form) (eq (car form) 'in-package))
              (let ((pkg (find-package (second form))))
                (when pkg (setf *package* pkg))))
            (pprint form stream)
            (terpri stream)))
        ;; Source text available — use verbatim for unmodified forms
        (let ((pos 0)
              (text-len (length source-text)))
          (dolist (child (node-children file-node))
            (cond
              ;; Unmodified: find and copy original text
              ((not (node-modified-p child))
               (let ((form (node-source-form child)))
                 ;; Track in-package
                 (when (and (consp form) (eq (car form) 'in-package))
                   (let ((pkg (find-package (second form))))
                     (when pkg (setf *package* pkg))))
                 ;; Find this form's text in source by scanning for next top-level open paren
                 (multiple-value-bind (start end)
                     (find-top-level-form-bounds source-text pos)
                   (when start
                     ;; Write any whitespace/comments before the form
                     (write-string source-text stream :start pos :end start)
                     ;; Write the form text
                     (write-string source-text stream :start start :end end)
                     (setf pos end)))))
              ;; Modified: pprint the reconstructed form
              (t
               ;; Skip past the original form in source text
               (multiple-value-bind (start end)
                   (find-top-level-form-bounds source-text pos)
                 (when start
                   ;; Write whitespace/comments before
                   (write-string source-text stream :start pos :end start)
                   (setf pos end)))
               ;; Write the modified form
               (let ((form (serialize-form child)))
                 (when (and (consp form) (eq (car form) 'in-package))
                   (let ((pkg (find-package (second form))))
                     (when pkg (setf *package* pkg))))
                 (pprint form stream)
                 (terpri stream)))))
          ;; Write any trailing content (comments, whitespace)
          (when (< pos text-len)
            (write-string source-text stream :start pos))))))

(defun find-top-level-form-bounds (text start)
  "Find the start and end positions of the next top-level s-expression in TEXT
   starting from START. Returns (values form-start form-end) or NIL."
  (let ((len (length text))
        (pos start)
        (form-start nil)
        (depth 0)
        (in-string nil)
        (in-line-comment nil)
        (in-block-comment 0)
        (escape nil)
        (prev nil))
    ;; Skip to first open paren
    (loop while (< pos len) do
      (let ((ch (char text pos)))
        (cond
          (in-line-comment
           (when (char= ch #\Newline) (setf in-line-comment nil)))
          ((plusp in-block-comment)
           (cond
             ((and (char= ch #\|) (eql prev #\#))
              (incf in-block-comment) (setf prev nil))
             ((and (char= ch #\#) (eql prev #\|))
              (decf in-block-comment) (setf prev nil))))
          ((char= ch #\;) (setf in-line-comment t))
          ((and (char= ch #\|) (eql prev #\#))
           (setf in-block-comment 1) (setf prev nil))
          ((char= ch #\()
           (setf form-start pos)
           (return)))
        (setf prev ch)
        (incf pos)))
    (unless form-start (return-from find-top-level-form-bounds nil))
    ;; Now scan for the matching close paren
    (setf depth 0 in-string nil escape nil prev nil)
    (loop for i from form-start below len do
      (let ((ch (char text i)))
        (cond
          (escape (setf escape nil))
          (in-string
           (cond ((char= ch #\\) (setf escape t))
                 ((char= ch #\") (setf in-string nil))))
          (in-line-comment
           (when (char= ch #\Newline) (setf in-line-comment nil)))
          ((plusp in-block-comment)
           (cond
             ((and (char= ch #\|) (eql prev #\#))
              (incf in-block-comment) (setf prev nil ch nil))
             ((and (char= ch #\#) (eql prev #\|))
              (decf in-block-comment) (setf prev nil ch nil))))
          (t
           (case ch
             (#\" (setf in-string t))
             (#\; (setf in-line-comment t))
             (#\( (incf depth))
             (#\) (decf depth)
                  (when (zerop depth)
                    (return-from find-top-level-form-bounds
                      (values form-start (1+ i))))))))
        (setf prev ch)))
    ;; Didn't find matching close
    (values form-start len)))

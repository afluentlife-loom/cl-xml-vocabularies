;;;; refactor.lisp — Structural refactoring transforms for CL Code DOM.
;;;;
;;;; Higher-level operations that analyze code structure and produce
;;;; semantically equivalent transformations.

(in-package #:cl-xml-vocabularies/code-dom)

;;; ===================================================================
;;; if → cond
;;; ===================================================================
(define-condition if->cond-extra-arguments (error)
  ((form :initarg :form :reader if->cond-extra-arguments-form)
   (count :initarg :count :reader if->cond-extra-arguments-count))
  (:report (lambda (c stream)
             (format stream "if->cond: ~S has ~D argument~:P past its third (CLHS Special Operator IF takes at most three); refused, not dropped"
                     (if->cond-extra-arguments-form c)
                     (if->cond-extra-arguments-count c))))
  (:documentation
   "An IF of the chain IF->COND reads has arguments past its third (the
    code DOM's extra elements, internal record of 2026-11-27): FORM the IF, COUNT how many.
    Signalled by either path before the tree is touched, where the base
    dropped them (internal record of 2026-11-27, decision of 2026-11-27)."))

(defun if->cond (if-node)
  "Transform a nested if-chain into a single cond form.
   IF-NODE must be a code-form with tag \"if\".

   (if test1 body1 (if test2 body2 default))
   → (cond (test1 body1) (test2 body2) (t default))

   Returns the new cond node (already spliced into the tree). An IF of the
   chain with arguments past its third is refused, the tree untouched:
   IF->COND-EXTRA-ARGUMENTS, on either path (internal record of 2026-11-27)."
  (unless (string= (node-tag if-node) "if")
    (error "if->cond requires an if node, got ~A" (node-tag if-node)))
  (let ((clauses (collect-if-chain if-node)))
    (code-replace if-node (build-cond-form clauses))))

(defun collect-if-chain (if-node)
  "Walk a chain of nested if forms, collecting (test . body) pairs.
   The final else becomes a (t . body) clause."
  (let ((source (node-source-form if-node)))
    (if source
        (collect-if-chain-from-form source)
        ;; Reconstruct from DOM if source is gone
        (collect-if-chain-from-dom if-node))))

(defun collect-if-chain-from-form (form)
  "Collect if-chain clauses from a CL form."
  (cond
    ((not (and (consp form) (eq (car form) 'if)))
     ;; Terminal: this is the final else body
     (list (cons t (list form))))
    ((nthcdr 4 form)
     (error 'if->cond-extra-arguments :form form :count (length (nthcdr 4 form))))
    (t
     (let ((test (second form))
           (then (third form))
           (else (fourth form)))
       (cons (cons test (list then))
             (if else
                 (collect-if-chain-from-form else)
                 nil))))))

(defun collect-if-chain-from-dom (if-node)
  "Collect if-chain clauses from DOM nodes."
  (let* ((children (node-children if-node))
         (test-node (find "test" children :key #'node-tag :test #'string=))
         (then-node (find "then" children :key #'node-tag :test #'string=))
         (else-node (find "else" children :key #'node-tag :test #'string=))
         (test-form (when test-node
                      (serialize-form (first (node-children test-node)))))
         (then-form (when then-node
                      (serialize-form (first (node-children then-node)))))
         (extras (count "extra" children :key #'node-tag :test #'string=)))
    (when (plusp extras)
      (error 'if->cond-extra-arguments :form (serialize-form if-node) :count extras))
    (if else-node
        (let ((else-child (first (node-children else-node))))
          (cons (cons test-form (list then-form))
                (if (and else-child (string= (node-tag else-child) "if"))
                    (collect-if-chain-from-dom else-child)
                    (list (cons t (list (serialize-form else-child)))))))
        (list (cons test-form (list then-form))))))

(defun build-cond-form (clauses)
  "Build a cond form from a list of (test . (body...)) clauses."
  (cons 'cond clauses))

;;; ===================================================================
;;; cond → case
;;; ===================================================================

(defun cond->case (cond-node)
  "Transform a cond into a case when clauses test the same keyform.
   Handles guard-clause prefix, case-convertible middle block, and default.
   Returns the new node, or NIL if no case-convertible block found."
  (unless (string= (node-tag cond-node) "cond")
    (error "cond->case requires a cond node, got ~A" (node-tag cond-node)))
  (let ((source (node-source-form cond-node)))
    (unless source
      (setf source (serialize-form cond-node)))
    ;; Try full conversion first
    (multiple-value-bind (convertible-p keyform case-clauses)
        (analyze-cond-for-case source)
      (if convertible-p
          (code-replace cond-node (build-case-form keyform case-clauses))
          ;; Try partial conversion: extract the case-convertible middle block
          (multiple-value-bind (prefix keyform case-clauses suffix)
              (analyze-cond-for-partial-case source)
            (when (and keyform (>= (length case-clauses) 3))
              ;; Build: (cond prefix... (t (case keyform clauses... (otherwise suffix...))))
              (let* ((case-form (build-case-form keyform
                                  (append case-clauses
                                          (when suffix
                                            (list (cons 'otherwise
                                                        (if (= (length suffix) 1)
                                                            (cdar suffix)
                                                            (list (cons 'cond suffix)))))))))
                     (new-cond (append (list 'cond)
                                       prefix
                                       (list (list t case-form)))))
                (code-replace cond-node new-cond))))))))

(defun analyze-cond-for-case (cond-form)
  "Analyze a cond form to see if it can become a case.
   Returns (values convertible-p keyform case-clauses).

   Recognizes patterns:
   - (eq/eql/equal EXPR constant)
   - (member EXPR '(constants...))
   - (string= EXPR string-literal) [for string keys]"
  (let ((clauses (cdr cond-form))
        (keyform nil)
        (case-clauses nil))
    (dolist (clause clauses)
      (unless (consp clause)
        (return-from analyze-cond-for-case nil))
      (let ((test (car clause))
            (body (cdr clause)))
        (cond
          ;; Default clause: (t body...) or (otherwise body...)
          ((member test '(t otherwise))
           (push (cons 'otherwise body) case-clauses))
          ;; (eq/eql/equal keyform constant)
          ((and (consp test)
                (member (car test) '(eq eql equal string= string-equal char=)
                        :test #'string-equal)
                (= (length test) 3))
           (let ((lhs (second test))
                 (rhs (third test)))
             (multiple-value-bind (key expr)
                 (extract-case-key lhs rhs)
               (unless key
                 (return-from analyze-cond-for-case nil))
               ;; Verify all clauses test the same keyform
               (cond
                 ((null keyform) (setf keyform expr))
                 ((not (equal keyform expr))
                  (return-from analyze-cond-for-case nil)))
               (push (cons key body) case-clauses))))
          ;; (member keyform '(constants...))
          ((and (consp test)
                (string-equal (car test) 'member)
                (= (length test) 4)
                (consp (third test))
                (eq (car (third test)) 'quote)
                (listp (cadr (third test))))
           (let ((expr (second test))
                 (keys (cadr (third test))))
             ;; Check all keys are constants
             (unless (every #'constantp keys)
               (return-from analyze-cond-for-case nil))
             (cond
               ((null keyform) (setf keyform expr))
               ((not (equal keyform expr))
                (return-from analyze-cond-for-case nil)))
             (push (cons keys body) case-clauses)))
          ;; Non-matching clause
          (t (return-from analyze-cond-for-case nil)))))
    (values (and keyform case-clauses)
            keyform
            (nreverse case-clauses))))

(defun analyze-cond-for-partial-case (cond-form)
  "Analyze a cond form for partial case conversion.
   Finds the longest contiguous block of eq/eql/member-on-same-keyform clauses.
   Returns (values prefix-clauses keyform case-clauses suffix-clauses).

   Handles the real-world pattern: guard clauses, then case-block, then default."
  (let ((clauses (cdr cond-form))
        (prefix nil)
        (keyform nil)
        (case-block nil)
        (suffix nil)
        (in-case nil))
    (dolist (clause clauses)
      (cond
        ((not (consp clause))
         (if in-case (push clause suffix) (push clause prefix)))
        ;; Already past the case block — collect suffix
        (suffix (push clause suffix))
        ;; Default clause
        ((member (car clause) '(t otherwise))
         (if in-case
             ;; Default ends the case block
             (progn (push (cons 'otherwise (cdr clause)) case-block)
                    (setf in-case nil))
             (push clause prefix)))
        ;; Try to match eq/eql/member on keyform
        (t
         (multiple-value-bind (key expr) (classify-case-clause (car clause))
           (cond
             ;; Matches and keyform consistent → add to case block
             ((and key (or (null keyform) (equal expr keyform)))
              (setf keyform expr in-case t)
              (if (eq key :member-keys)
                  ;; member clause: keys are a list
                  (push (cons (cadr (third (car clause))) (cdr clause)) case-block)
                  (push (cons key (cdr clause)) case-block)))
             ;; Doesn't match — either prefix or end of case block
             (in-case
              (push clause suffix))
             (t
              (push clause prefix)))))))
    (values (nreverse prefix) keyform (nreverse case-block) (nreverse suffix))))

(defun classify-case-clause (test)
  "Classify a cond test form for case conversion.
   Returns (values key keyform) where key is the constant value and
   keyform is the expression being tested, or NIL if not case-convertible."
  (when (consp test)
    (cond
      ;; (eq/eql/equal expr constant)
      ((and (member (car test) '(eq eql equal) :test #'string-equal)
            (= (length test) 3))
       (extract-case-key (second test) (third test)))
      ;; (member expr '(constants...))
      ((and (string-equal (car test) 'member)
            (>= (length test) 3)
            (let ((quoted (third test)))
              (and (consp quoted) (eq (car quoted) 'quote)
                   (listp (cadr quoted))
                   (every #'constantp (cadr quoted)))))
       (values :member-keys (second test)))
      (t nil))))

(defun extract-case-key (lhs rhs)
  "Given a comparison (OP LHS RHS), identify which is the constant key
   and which is the keyform expression.
   Returns (values key-value keyform-expression).
   Rejects T and NIL as keys since they have special meaning in CASE."
  (flet ((valid-key-p (x)
           (and (constantp x)
                (not (eq x t))
                (not (eq x nil)))))
    (cond
      ((valid-key-p rhs) (values rhs lhs))
      ((valid-key-p lhs) (values lhs rhs))
      (t nil))))

(defun build-case-form (keyform clauses)
  "Build a case form from keyform and ((key . body)...) clauses."
  (cons 'case
        (cons keyform
              (mapcar (lambda (clause)
                        (cons (car clause) (cdr clause)))
                      clauses))))

;;; ===================================================================
;;; rename-symbol
;;; ===================================================================

(defun rename-symbol-in-tree (dom old-name new-name &key (test #'string=))
  "Rename all occurrences of OLD-NAME to NEW-NAME in the code DOM tree.
   Uses XPath to find matching symbol nodes, then updates them.

   Returns the count of renamed occurrences."
  (let* ((matches (code-query dom
                   (format nil "//symbol[@name='~A']" old-name)))
         (match-list (if (listp matches) matches (list matches)))
         (count 0))
    (dolist (node match-list)
      (when (and (typep node 'code-node)
                 (funcall test
                          (cdr (assoc "name" (node-attributes-alist node) :test #'string=))
                          old-name))
        ;; Update the attribute
        (setf (node-attributes-alist node)
              (mapcar (lambda (pair)
                        (if (string= (car pair) "name")
                            (cons "name" new-name)
                            pair))
                      (node-attributes-alist node)))
        ;; Update source form
        (when (and (node-source-form node) (symbolp (node-source-form node)))
          (setf (node-source-form node)
                (intern new-name (symbol-package (node-source-form node)))))
        (invalidate-ancestors (node-parent node))
        (incf count)))
    count))

;;; ===================================================================
;;; Query helpers for finding refactoring candidates
;;; ===================================================================

(defun find-nested-ifs (dom)
  "Find all if forms that contain nested if forms in their else branch.
   These are candidates for if→cond transformation."
  (code-query dom "//if[else/if]"))

(defun find-case-convertible-conds (dom)
  "Find all cond forms that could potentially be converted to case.
   Returns nodes where analysis confirms case-convertibility."
  (let ((conds (code-query dom "//cond"))
        (candidates nil))
    (dolist (node (if (listp conds) conds (when conds (list conds))))
      (when (typep node 'code-form)
        (let ((source (or (node-source-form node) (serialize-form node))))
          (multiple-value-bind (ok keyform)
              (analyze-cond-for-case source)
            (declare (ignore keyform))
            (when ok (push node candidates))))))
    (nreverse candidates)))

;;;; registry.lisp — define-fix macro + global registry of named fixes.
;;;;
;;;; A fix is a declarative spec with two readability targets:
;;;;
;;;;   non-programmer (intent layer): description + rationale +
;;;;     domain-vocabulary clauses (:affects, :where, :action) —
;;;;     read this and understand *what* the fix does and *why*.
;;;;
;;;;   programmer (implementation layer): the :where clause expands
;;;;     into a navigator predicate; :action expands into navigator
;;;;     mutation operators; the registry exposes everything for
;;;;     introspection, listing, dry-run.

(in-package #:cl-xml-vocabularies/transforms)

(defstruct fix
  "A declarative document-transformation specification.

   Slots:
     name          — symbol; the registry key.
     description   — string; non-programmer-readable explanation of
                     what the fix does (the *what*).
     affects       — string; what kind of node the fix targets
                     (\"paragraphs\", \"styles\", etc.) — purely
                     descriptive, used in reports.
     where-source  — list (the unexpanded :where clause) for
                     introspection / report generation.
     where-fn      — function (cursor → boolean); the compiled
                     predicate. Returns true when CURSOR matches.
     action-source — list (the unexpanded :action clause) for
                     introspection.
     action-fn     — function (cursor → result); applied to each
                     matching cursor. May mutate via navigator
                     operators or just record review items.
     rationale     — string; the *why* — context the audience
                     needs to evaluate whether the fix is correct.
     intent        — :repair (default) or :flag. A :repair fix mutates
                     to null a violation and should converge (its :where
                     stops matching once applied); a :flag fix records a
                     review item without mutating, so its :where matches
                     by design and its post-run residual is *expected*,
                     not an escalation. run-pipeline uses this to iterate
                     only repairs to quiescence and to split the residual
                     report into 'unrepaired' vs 'awaiting review'."
  name
  description
  affects
  where-source
  (where-fn (lambda (cursor) (declare (ignore cursor)) nil))
  action-source
  (action-fn (lambda (cursor) (declare (ignore cursor)) nil))
  rationale
  (intent :repair))

(defvar *fix-registry* (make-hash-table :test 'eq)
  "Global registry of named fixes. Keys are symbols (the fix names);
   values are FIX structs.")

(define-condition fix-error (simple-error) ())

(define-condition undefined-fix-error (fix-error)
  ((name :initarg :name :reader undefined-fix-name))
  (:report
   (lambda (c stream)
     (format stream "No fix named ~S registered." (undefined-fix-name c)))))

(defun register-fix (fix)
  "Register FIX, replacing any existing entry with the same name."
  (setf (gethash (fix-name fix) *fix-registry*) fix)
  fix)

(defun find-fix (name &key (errorp t))
  "Look up the fix registered under NAME (a symbol). When ERRORP is T
   (default), signal UNDEFINED-FIX-ERROR if not found; otherwise
   return NIL."
  (or (gethash name *fix-registry*)
      (and errorp (error 'undefined-fix-error :name name))))

(defun all-fixes ()
  "Return a list of all registered FIX structs."
  (let ((result nil))
    (maphash (lambda (k v) (declare (ignore k)) (push v result))
             *fix-registry*)
    result))

(defun list-fixes (&optional (stream *standard-output*))
  "Print a human-readable listing of all registered fixes to STREAM."
  (let ((fixes (sort (all-fixes) #'string< :key (lambda (f)
                                                  (string (fix-name f))))))
    (format stream "~&~D registered fix~:P:~%~%" (length fixes))
    (dolist (f fixes)
      (format stream "  ~A~%" (fix-name f))
      (when (fix-description f)
        (format stream "    ~A~%" (fix-description f)))
      (when (fix-affects f)
        (format stream "    affects: ~A~%" (fix-affects f)))
      (terpri stream))))

;;; ===================================================================
;;; The DSL macro
;;; ===================================================================

(defmacro define-fix (name &key description affects where action rationale
                             (intent :repair))
  "Define and register a fix.

   NAME is a symbol (the registry key — typically a kebab-case
   verb-noun phrase).

   :DESCRIPTION (string, required) — what the fix does, in
   non-programmer-readable form. The *what*.

   :AFFECTS (string) — what kind of node it targets, descriptive
   only. Examples: \"paragraphs\", \"runs\", \"styles\".

   :WHERE (form) — a predicate over a cursor. May be:
     - a function reference (#'predicate-fn)
     - an inline lambda
     - a domain-DSL form like (has-style \"LDClause\") which expands
       to a predicate-returning function call.

   :ACTION (form) — what to do for matching cursors. Same forms
   as :where, expected to return a result (typically NIL or a
   record-keeping value).

   :RATIONALE (string) — the *why* — context for evaluating
   correctness. Goes into errata reports.

   Example:

     (define-fix promote-ldclauseheading-to-outline-3
       :description
       \"Major group headings inside a knowledge unit (e.g.
        'Aerodynamics') should appear in the outline below the
        Heading3 unit level.\"
       :affects \"styles\"
       :where (style-named \"LDClauseHeading\")
       :action (set-outline-level 3)
       :rationale
       \"Without an explicit outline level these headings don't
        render in Word's auto-generated TOC; the published
        version has them at level 3.\")"
  (unless description
    (error "define-fix ~S: :DESCRIPTION is required" name))
  (let ((where-fn (compile-clause-fn where 'where))
        (action-fn (compile-clause-fn action 'action)))
    `(register-fix
       (make-fix
         :name           ',name
         :description    ,description
         :affects        ,affects
         :where-source   ',where
         :where-fn       ,where-fn
         :action-source  ',action
         :action-fn      ,action-fn
         :rationale      ,rationale
         :intent         ,intent))))

(defun compile-clause-fn (form clause-kind)
  "Convert a :where or :action form into a function expression.
   Forms accepted:
     - NIL → constant function returning NIL
     - #'fn → fn directly
     - (lambda ...) → lambda directly
     - (operator ...args) → call the operator (assumed to return a
       function-of-cursor); a thin closure to delay arg evaluation.

   The DSL convention is that domain-DSL forms like (has-style \"X\")
   are *function-returning* operators — they take their args and
   return a closure (cursor → ...). This lets us write inline
   forms in the macro and still defer their evaluation to call
   time."
  (declare (ignore clause-kind))
  (cond
    ((null form) '(lambda (cursor) (declare (ignore cursor)) nil))
    ((and (consp form) (eq (car form) 'function)) form)
    ((and (consp form) (eq (car form) 'lambda)) form)
    ((consp form)
     ;; (op . args) — the op should return a function of CURSOR.
     ;; We expand to that call directly; it evaluates at register-fix
     ;; time which is fine (the closures it builds are reusable).
     form)
    (t
     `(lambda (cursor) (declare (ignore cursor)) ,form))))

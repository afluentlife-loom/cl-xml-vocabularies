;;;; src/xquery-update/xqueryx.lisp — the XQuery Update Facility 3.0's
;;;; XQueryX: the facility's IR heads written as XQUF 3.0 (W3C Working Group
;;;; Note, 24 January 2017) Appendix E.1's schema text spells them, and those
;;;; elements read back to the IR the text reader builds (internal record of 2026-11-23,
;;;; decision of 2026-11-23).
;;;;
;;;; THE SEAM. The core's emitter (src/xquery/xqueryx-emit.lisp) and reader
;;;; (src/xquery/xqueryx.lisp) name no extension; the facility registers its
;;;; elements here, through their own tables (*EMITTERS*, *CLAUSES*), as its
;;;; grammar goes through REGISTER-GRAMMAR-EXTENSION. Off, an update element
;;;; is refused by name both ways, as update text is XPST0003.
;;;;
;;;; THE SPELLING, XQUF 3.0 Appendix E.1's, in its namespace
;;;; http://www.w3.org/2007/xquery-update-10: insertExpr, deleteExpr,
;;;; replaceExpr, renameExpr, copyModifyExpr (the schema's alias of
;;;; transformExpr; both are read), transformWithExpr, updatingFunctionCall.
;;;; Copy modify and transform with are read off the FLWOR the facility's
;;;; COPY-MODIFY-IR and TRANSFORM-WITH-IR build, and read back through the
;;;; same two functions: one owner of each shape. %updating stays XQueryX
;;;; 3.1's <annotation>: the IR keeps no trace of the bare keyword, which XQUF
;;;; 3.0 §2.3.1 says `behaves exactly as if the %updating annotation was
;;;; specified instead', so the schema's updatingFunction attribute is never
;;;; written. NOTHING IS INVENTED: a form the schema text has no spelling for
;;;; is refused by name and reason (XQUERYX-NO-STANDARD-SPELLING, a kind of
;;;; XQUERYX-EMIT-UNSUPPORTED; internal record of 2026-11-24, decision of 2026-11-23) — `invoke updating'
;;;; over a primary that is no named function reference of its arity
;;;; (updatingFunctionCall is an xqx:functionCallExpr: a NAME and arguments),
;;;; and transform with whose modify is not one update expression
;;;; (transformWithExpr holds a pathExpr and one optional xqxuf:expr).
;;;;
;;;; THE REVALIDATION DECLARATION (XQUF 3.0 §4.1), which the IR keeps as the
;;;; module's :revalidation stamp since internal record of 2026-11-23, is written as Appendix
;;;; E.1's revalidationDecl in the prolog and read back to that stamp, through
;;;; the core's setter seams (REGISTER-SETTER-EMITTER, REGISTER-SETTER-READER;
;;;; internal record of 2026-11-24). Two are XUST0003 both ways.

(in-package #:cl-xml-vocabularies/xqueryx)

(defparameter +xqxuf-namespace+ "http://www.w3.org/2007/xquery-update-10"
  "XQUF 3.0 Appendix E.1's target namespace, written with the prefix xqxuf.")

(defparameter +xqxuf-insert-positions+
  '((:into "insertInto")
    (:as-first "insertInto" "insertAsFirst")
    (:as-last "insertInto" "insertAsLast")
    (:after "insertAfter")
    (:before "insertBefore"))
  "An :XQUF-INSERT POSITION (XQUF 3.0 §5.1's InsertExprTargetChoice) ->
   the element of XQUF 3.0 Appendix E.1's insertExpr choice that spells it,
   and the empty element inside it, if any. Read both ways, so each name is
   written once.")

(defvar *xqxuf-declared* nil
  "True while an element being written is inside one that declares the
   xqxuf prefix (CALL-WITH-XQXUF), so the outermost alone declares it.")

(defun call-with-xqxuf (name stream thunk)
  "Write <xqxuf:NAME>…</xqxuf:NAME> to STREAM, THUNK writing the content;
   the prefix is declared on the outermost such element only."
  (write-string "<xqxuf:" stream)
  (write-string name stream)
  (unless *xqxuf-declared*
    (write-string " xmlns:xqxuf=\"" stream)
    (write-string +xqxuf-namespace+ stream)
    (write-string "\"" stream))
  (write-string ">" stream)
  (let ((*xqxuf-declared* t))
    (funcall thunk))
  (write-string "</xqxuf:" stream)
  (write-string name stream)
  (write-string ">" stream))

(defmacro with-xqxuf ((stream name) &body body)
  "WITH-XQX for an element of the update namespace: BODY writes its
   content (CALL-WITH-XQXUF)."
  `(call-with-xqxuf ,name ,stream (lambda () ,@body)))

(defun emit-xqxuf-wrapped (name form stream)
  "<xqxuf:NAME>FORM</xqxuf:NAME>: one of XQUF 3.0 Appendix E.1's
   xqx:exprWrapper children (sourceExpr, targetExpr, copySource, …)."
  (with-xqxuf (stream name) (emit-expr form stream)))

(defun refuse-no-standard-spelling (head reason)
  "Refuse the form HEAD names: Appendix E.1's schema text has no spelling
   for it, REASON saying what the schema holds where the form needs more
   (XQUERYX-NO-STANDARD-SPELLING; internal record of 2026-11-24, decision of 2026-11-23). Nothing is
   invented in its place."
  (error 'xqueryx-no-standard-spelling :head head :reason reason))

(define-xqx-emit :xquf-insert (f s)
  ;; XQUF 3.0 §5.1; Appendix E.1's insertExpr
  (destructuring-bind (position source target) (rest f)
    (let ((spelling (rest (assoc position +xqxuf-insert-positions+))))
      (unless spelling
        (error 'xqueryx-emit-unsupported :head (list :xquf-insert position)))
      (with-xqxuf (s "insertExpr")
        (emit-xqxuf-wrapped "sourceExpr" source s)
        (destructuring-bind (choice &optional inner) spelling
          (with-xqxuf (s choice)
            (when inner (with-xqxuf (s inner)))))
        (emit-xqxuf-wrapped "targetExpr" target s)))))

(define-xqx-emit :xquf-delete (f s)
  ;; XQUF 3.0 §5.2; Appendix E.1's deleteExpr
  (with-xqxuf (s "deleteExpr")
    (emit-xqxuf-wrapped "targetExpr" (second f) s)))

(defun emit-replace (value-p target with stream)
  "XQUF 3.0 §5.3's replace expression as Appendix E.1's replaceExpr: the
   empty replaceValue for `replace value of node' (VALUE-P), the target,
   the replacement."
  (with-xqxuf (stream "replaceExpr")
    (when value-p (with-xqxuf (stream "replaceValue")))
    (emit-xqxuf-wrapped "targetExpr" target stream)
    (emit-xqxuf-wrapped "replacementExpr" with stream)))

(define-xqx-emit :xquf-replace-node (f s)
  (emit-replace nil (second f) (third f) s))

(define-xqx-emit :xquf-replace-value (f s)
  (emit-replace t (second f) (third f) s))

(define-xqx-emit :xquf-rename (f s)
  ;; XQUF 3.0 §5.4; Appendix E.1's renameExpr
  (with-xqxuf (s "renameExpr")
    (emit-xqxuf-wrapped "targetExpr" (second f) s)
    (emit-xqxuf-wrapped "newNameExpr" (third f) s)))

(define-xqx-emit :xquf-invoke-updating (f s)
  ;; XQUF 3.0 §5.5. Appendix E.1's updatingFunctionCall is an
  ;; xqx:functionCallExpr — a function NAME and its arguments — so only a
  ;; primary that is a named function reference of the call's arity has a
  ;; spelling; any other is refused by name.
  (destructuring-bind (function arguments) (rest f)
    (unless (and (consp function) (eq (first function) :named-fn-ref))
      (let ((kind (if (consp function) (first function) function)))
        (refuse-no-standard-spelling
         (list :xquf-invoke-updating kind)
         (format nil "invoke updating over ~(~s~), no named function reference: XQUF 3.0 Appendix E.1's updatingFunctionCall is an xqx:functionCallExpr, a function name and its arguments" kind))))
    (unless (eql (third function) (length arguments))
      (refuse-no-standard-spelling
       '(:xquf-invoke-updating :arity)
       "invoke updating over a named function reference whose arity is not the call's: XQUF 3.0 Appendix E.1's updatingFunctionCall is an xqx:functionCallExpr, a function name and its arguments, which carries no arity of its own"))
    (with-xqxuf (s "updatingFunctionCall")
      (emit-function-name "functionName" (second function) s)
      (emit-arguments arguments s))))

(defun copy-modify-parts (form)
  "(values BINDINGS MODIFY RETURN) when FORM is the IR XQ::COPY-MODIFY-IR
   builds for `copy $v := S, … modify M return R' (XQUF 3.0 §5.6) — a
   FLWOR of let clauses over (:xquf-copy S), returning (:xquf-modify VARS M
   R) with VARS the clauses' variables — BINDINGS ((V S) …); NIL for any
   other FORM."
  (when (and (consp form) (eq (first form) :flwor))
    (let ((lets (butlast (rest form)))
          (ret (car (last form))))
      (when (and lets
                 (every (lambda (c)
                          (and (consp c) (eq (first c) :let) (= (length c) 4) (eq (third c) :=)
                               (consp (fourth c)) (eq (first (fourth c)) :xquf-copy)))
                        lets)
                 (consp ret) (eq (first ret) :return)
                 (consp (second ret)) (eq (first (second ret)) :xquf-modify)
                 (= (length (second ret)) 4)
                 (equal (second (second ret))
                        (loop for c in lets collect (list :variable (second c)))))
        (values (loop for c in lets collect (list (second c) (second (fourth c))))
                (third (second ret))
                (fourth (second ret)))))))

(defun transform-with-parts (form)
  "(values T OPERAND MODIFY) when FORM is the IR XQ::TRANSFORM-WITH-IR
   builds for `OPERAND transform with { MODIFY }' (XQUF 3.0 §5.7), MODIFY
   NIL for `{ }'; NIL for any other FORM. Asked of TRANSFORM-WITH-IR
   itself, so the shape has one owner."
  (multiple-value-bind (bindings modify) (copy-modify-parts form)
    (when (= (length bindings) 1)
      (let* ((operand (second (first bindings)))
             (u (and (consp modify) (eq (first modify) :xquf-focus) (third modify))))
        (when (equal form (xq::transform-with-ir operand u))
          (values t operand u))))))

(defun xqxuf-expression-p (form)
  "Is FORM written as an element of XQUF 3.0 Appendix E.1's xqxuf:expr
   substitution group — one of the facility's own expressions, which is
   all a transformWithExpr may hold after its pathExpr?"
  (and (consp form)
       (or (member (first form) '(:xquf-insert :xquf-delete :xquf-replace-node :xquf-replace-value
                                  :xquf-rename :xquf-invoke-updating))
           (and (copy-modify-parts form) t))))

(defun emit-copy-modify (form stream)
  "Write FORM as Appendix E.1's transformWithExpr (XQUF 3.0 §5.7) or
   copyModifyExpr (§5.6) and answer T, or answer NIL, writing nothing, when
   FORM is neither's IR. transformWithExpr is a pathExpr, then the modify
   when there is one, which must be one xqxuf:expr (XQXUF-EXPRESSION-P):
   any other modify is refused by name."
  (multiple-value-bind (with-p operand u) (transform-with-parts form)
    (when with-p
      (when (and u (not (xqxuf-expression-p u)))
        (let ((kind (if (consp u) (first u) u)))
          (refuse-no-standard-spelling
           (list :xquf-transform-with kind)
           (format nil "transform with whose modify is ~(~s~), not one update expression: XQUF 3.0 Appendix E.1's transformWithExpr holds a pathExpr and at most one xqxuf:expr" kind))))
      (with-xqxuf (stream "transformWithExpr")
        (emit-as-path operand stream)
        (when u (emit-expr u stream)))
      (return-from emit-copy-modify t)))
  (multiple-value-bind (bindings modify return) (copy-modify-parts form)
    (when bindings
      (with-xqxuf (stream "copyModifyExpr")
        (with-xqxuf (stream "transformCopies")
          (loop for (var source) in bindings
                do (with-xqxuf (stream "transformCopy")
                     (emit-expr (list :variable var) stream)
                     (emit-xqxuf-wrapped "copySource" source stream))))
        (emit-xqxuf-wrapped "modifyExpr" modify stream)
        (emit-xqxuf-wrapped "returnExpr" return stream))
      t)))

(defvar *core-flwor-emitter* (gethash :flwor *emitters*)
  "The core's :FLWOR emitter, taken once when the facility loads: a FLWOR
   that is no copy modify or transform with (EMIT-COPY-MODIFY) is written
   by it.")

(define-xqx-emit :flwor (f s)
  ;; copy modify and transform with are FLWORs in the IR (COPY-MODIFY-IR):
  ;; written as theirs, every other FLWOR as the core writes it
  (unless (emit-copy-modify f s)
    (funcall *core-flwor-emitter* f s)))

(define-xqx "insertExpr" (n)
  ;; XQUF 3.0 §5.1: the position from the choice element and the empty
  ;; element in it, by +XQXUF-INSERT-POSITIONS+
  (let* ((choice (find-if (lambda (k) (find (elt-name k) +xqxuf-insert-positions+
                                            :key #'second :test #'string=))
                          (els n)))
         (inner (and choice (first (els choice))))
         (entry (and choice
                     (find-if (lambda (e)
                                (and (string= (second e) (elt-name choice))
                                     (equal (third e) (and inner (elt-name inner)))))
                              +xqxuf-insert-positions+))))
    (unless entry
      (malformed "<insertExpr> holds no insertInto, insertAfter or insertBefore it can read"))
    (list :xquf-insert (first entry)
          (xl-only (el! n "sourceExpr")) (xl-only (el! n "targetExpr")))))

(define-xqx "deleteExpr" (n)
  (list :xquf-delete (xl-only (el! n "targetExpr"))))

(define-xqx "replaceExpr" (n)
  ;; XQUF 3.0 §5.3: replaceValue is `replace value of node'
  (list (if (el n "replaceValue") :xquf-replace-value :xquf-replace-node)
        (xl-only (el! n "targetExpr")) (xl-only (el! n "replacementExpr"))))

(define-xqx "renameExpr" (n)
  (list :xquf-rename (xl-only (el! n "targetExpr")) (xl-only (el! n "newNameExpr"))))

(define-xqx "updatingFunctionCall" (n)
  ;; XQUF 3.0 §5.5 over a function NAME: `invoke updating' of the named
  ;; function reference of the call's arity
  (let ((arguments (let ((a (el n "arguments"))) (if a (xl-all a) '()))))
    (list :xquf-invoke-updating
          (list :named-fn-ref (fn-name-of (el! n "functionName")) (length arguments))
          arguments)))

(define-xqx "copyModifyExpr" (n)
  ;; XQUF 3.0 §5.6, through the facility's own COPY-MODIFY-IR
  (xq::copy-modify-ir
   (loop for copy in (els-named (el! n "transformCopies") "transformCopy")
         collect (list (qname-string (el! (el! copy "varRef") "name"))
                       (xl-only (el! copy "copySource"))))
   (xl-only (el! n "modifyExpr"))
   (xl-only (el! n "returnExpr"))))

(define-xqx-alias "transformExpr" "copyModifyExpr")

(define-xqx "transformWithExpr" (n)
  ;; XQUF 3.0 §5.7, through the facility's own TRANSFORM-WITH-IR: the
  ;; operand (a pathExpr), then the modify if there is one
  (let ((kids (els n)))
    (unless (<= 1 (length kids) 2)
      (malformed "<transformWithExpr> expects one or two children, got ~d" (length kids)))
    (xq::transform-with-ir (xl (first kids)) (and (second kids) (xl (second kids))))))

(defun emit-revalidation-decl (mode stream)
  "XQUF 3.0 §4.1's revalidation declaration, the module's :REVALIDATION
   stamp MODE (:STRICT, :LAX or :SKIP; XQ::MODULE-EXPRESSION-STAMP), as
   Appendix E.1's revalidationDecl: an element of the prolog's part one
   (substitutionGroup xqx:prologPartOneItem) whose content is the mode, an
   NMTOKEN strict | lax | skip. Written since internal record of 2026-11-24; before it the
   stamp was refused by its head."
  (with-xqxuf (stream "revalidationDecl")
    (write-string (string-downcase (symbol-name mode)) stream)))

(defun read-revalidation-decls (decls)
  "The revalidation mode, :STRICT, :LAX or :SKIP, of a prolog's
   revalidationDecl elements DECLS (XQUF 3.0 Appendix E.1) — the setting
   the text reader's XQ::READ-REVALIDATION-DECLARATION answers for the same
   declaration. XQUF 3.0 §4.1: `If a Prolog contains more than one
   revalidation declaration, a static error is raised [err:XUST0003].' A
   mode outside the schema's enumeration is not XQueryX: malformed."
  (when (rest decls)
    (cl-xml-vocabularies/eval::eval-error :XUST0003 "a prolog contains ~d revalidation declarations"
                                          (length decls)))
  (let ((mode (trim-ws (txt (first decls)))))
    (unless (member mode '("strict" "lax" "skip") :test #'string=)
      (malformed "<revalidationDecl> holds ~s, not strict, lax or skip" mode))
    (intern (string-upcase mode) :keyword)))

(register-setter-emitter :revalidation 'emit-revalidation-decl)

(register-setter-reader "revalidationDecl" :revalidation 'read-revalidation-decls)

;;;; src/xquery-update/static.lisp — every expression simple or updating, and
;;;; the static errors of the category rules (XQUF 3.0 §2.2, §4, §5, §7).
;;;;
;;;; XQUF 3.0 §2.2: `An updating expression is an expression that can return a
;;;; non-empty pending update list. This includes basic updating expressions,
;;;; static function calls to an updating function, or any expression that
;;;; directly contains an updating expression (other than the modify
;;;; expression of a copy modify or transform with expression).' 3.0 is
;;;; permissive where 1.0 was not: most operands may be of either category,
;;;; and XUST0001 is raised only where a rule prohibits an updating one — a
;;;; FLWOR clause other than return (§7.1), the test of a conditional,
;;;; typeswitch or switch and a switch's case operands (§7.4, §7.2, §7.3),
;;;; every expression §7.13 calls other, a variable's or a context item's
;;;; value (§4.3, §4.4), a simple function's body (§4.2). One walker over the
;;;; IR, before the query is evaluated (XQUF-QUERY-EXTENT): XQUF-CATEGORY,
;;;; dispatching on an IR head to one rule each (+XQUF-CATEGORY-RULES+).

(in-package #:cl-xml-vocabularies/xquery)

;;; Copy modify and transform with reach here as a FLWOR (COPY-MODIFY-IR):
;;; let clauses binding (:xquf-copy SOURCE), returning (:xquf-modify …).

(defparameter +xquf-basic-updating-heads+
  '(:xquf-insert :xquf-delete :xquf-replace-node :xquf-replace-value :xquf-rename
    :xquf-invoke-updating)
  "XQUF 3.0 §2.2's basic updating expressions: `Basic updating expression are
   always classified as updating expressions.'")

(defparameter +xquf-transparent-heads+
  '(:sequence :try :extension :element :attribute :text :comment :pi :document
    :namespace :language-version :prolog-namespaces :import-schemas :construction-mode
    :serialization-parameters :with-user-functions :revalidation)
  "Heads whose category is the OR of their operands', none prohibited: the
   comma (XQUF 3.0 §7.6), try/catch (§7.5), an extension expression (§7.8),
   the node constructors (§7.12), and the module's own wrappers around its
   body (EVAL-FORM's), which are no expressions of the query's — the
   facility's revalidation-mode stamp among them (internal record of 2026-11-23).")

(defun xquf-annotation-p (annotations local)
  "Does the annotation list ANNOTATIONS, each (NAME VALUE-IR …), hold
   %LOCAL in the XQuery namespace?"
  (find (cons "http://www.w3.org/2012/xquery" local) annotations
        :key #'first :test #'equal))

(defun xquf-refuse-category-annotations (annotations what)
  "XUST0033 when the annotation list ANNOTATIONS holds more than one
   %updating or %simple annotation; WHAT names what carries it. XQUF 3.0
   §2.3.1 and XQUF 3.0 §7.9: `It is a static error to use more than one
   %updating or %simple annotation in a given annotation set
   [err:XUST0033].' XQUF 3.0 §2.3.1's grammar lists the InlineFunctionExpr beside
   the AnnotatedDecl. Asked by XQUF-CHECK-FUNCTION-DECLARATION and
   XQUF-INLINE-FUNCTION-CATEGORY: until internal record of 2026-11-17 (decision of 2026-11-17) the count
   was the declaration's own, and an inline function's set was not
   counted."
  (when (> (count-if (lambda (a) (member (first a)
                                         '(("http://www.w3.org/2012/xquery" . "updating")
                                           ("http://www.w3.org/2012/xquery" . "simple"))
                                         :test #'equal))
                     annotations)
           1)
    (eval::eval-error :XUST0033 "~a carries more than one %updating or %simple annotation" what)))

(defun ir-key-value (list key)
  "The value after KEY in LIST, an IR form's tail, or NIL — GETF without
   its demand that LIST be a property list: a prolog declaration's tail is
   one only for some heads ((:variable NAME := EXPR …), (:context-item EXPR)
   are not), and GETF signals on the others."
  (loop for tail on list
        when (eq (car tail) key) return (cadr tail)))

(defun xust0001 (where)
  (eval::eval-error :XUST0001 "an updating expression is used ~a, which XQUF 3.0's category rules prohibit"
                    where))

(defparameter +xquf-module-wrapper-heads+
  '(:language-version :prolog-namespaces :import-schemas :construction-mode
    :serialization-parameters)
  "The heads of the stamps EVAL-FORM passes through before it reaches a
   main module, each (HEAD VALUE INNER) (XQ::MAIN-MODULE-LANGUAGE-STAMP,
   XQ::PROLOG-NAMESPACES-STAMP, XQ::STAMPED-SETTING): read through by
   XQUF-MODULE-FORM and XQUF-MODULE-NAMESPACES.")

(defun xquf-module-form (form)
  "The module inside FORM's outer wrappers — (:language-version VERSION
   MODULE), (:prolog-namespaces NAMESPACES MODULE), and the import-schemas,
   construction-mode and serialization-parameters stamps, each (HEAD VALUE
   INNER), the heads EVAL-FORM passes through before it reaches a module
   (+XQUF-MODULE-WRAPPER-HEADS+) — or FORM itself. Until internal record of 2026-11-18 only
   the version wrapper was read through (internal record of 2026-11-17, decision of 2026-11-17), so a
   main module whose prolog binds a prefix — `declare namespace', `import
   module namespace' — hid its prolog behind :prolog-namespaces, and its
   declared updating functions were not known."
  (loop while (and (consp form) (member (first form) +xquf-module-wrapper-heads+))
        do (setf form (third form)))
  form)

(defun xquf-module-namespaces (form)
  "((PREFIX . URI) …) the module FORM binds itself, which its function
   names are expanded in ahead of the namespaces in force: a main module's
   (:prolog-namespaces NAMESPACES MODULE) stamp — its `declare namespace'
   and `import module namespace' prefixes (XQ::PROLOG-NAMESPACES-STAMP) —
   or a library's own `module namespace' prefix (:module :prefix P :uri U,
   as XQ::LIBRARY-MODULE-FROM-TEXT reads one). Added by internal record of 2026-11-18
   (decision of 2026-11-18) for CHECK-UPDATE-CATEGORIES."
  (loop while (and (consp form) (member (first form) +xquf-module-wrapper-heads+))
        when (eq (first form) :prolog-namespaces)
          return (second form)
        do (setf form (third form))
        finally (return (and (consp form) (eq (first form) :module)
                             (ir-key-value (rest form) :prefix)
                             (list (cons (ir-key-value (rest form) :prefix)
                                         (ir-key-value (rest form) :uri)))))))

(defun declared-updating-functions (form)
  "((URI LOCAL ARITY) …) of the functions module FORM's own prolog
   declares %updating (or with the bare keyword), each at every arity of
   its range — a main module (:main-module, or inside its outer stamps) or
   a library (:module, as XQ::LIBRARY-MODULE-FROM-TEXT reads one). Each is
   the evaluator's own key, XQ::FUNCTION-REGISTRY-KEY's expanded QName and
   arity (through XQ::FUNCTION-DECLARATION-KEYS), its name expanded in the
   statically known namespaces in force, which the caller binds to the
   module's. Split out of MODULE-UPDATING-FUNCTIONS by internal record of 2026-11-18 (decision
   596). Until internal record of 2026-11-18 (decision of 2026-11-18) a declaration was recorded by its
   lexical (PREFIX LOCAL), so a call naming it any other way — by EQName,
   under another prefix bound to its namespace, unprefixed under a default
   function namespace — was not known, and one declared by EQName or
   unprefixed was not known at all."
  (setf form (xquf-module-form form))
  (when (and (consp form) (member (first form) '(:main-module :library-module :module)))
    (loop for decl in (ir-key-value (rest form) :prolog)
          when (and (consp decl) (eq (first decl) :function)
                    (xquf-annotation-p (ir-key-value (cddr decl) :annotations) "updating"))
            append (function-declaration-keys (second decl) (ir-key-value (cddr decl) :params)))))

(defun module-updating-functions (form &optional libraries)
  "((URI LOCAL ARITY) …), XQ::FUNCTION-REGISTRY-KEY's expanded QName and
   arity, of the functions the prolog of module FORM declares %updating —
   or with the bare keyword, which reads as %updating
   (*DECLARATION-ANNOTATION-READERS*) — and fn:put, which XQUF 3.0 §6.1
   says `is an updating function', and those LIBRARIES, FORM's imports as
   XQUF-IMPORTED-LIBRARIES answers them, declare so, each library's names
   expanded in its own namespaces. A main module declaring `xquery version
   \"4.0\"' is read inside its (:language-version VERSION MODULE) stamp
   (XQ::MAIN-MODULE-LANGUAGE-STAMP, the one wrapper the reader puts round a
   module): until internal record of 2026-11-17 (decision of 2026-11-17) the stamp hid its prolog, so
   under 4.0 no declared updating function was known, and the XUST0001 of
   XQUF 3.0 §7.1, XQUF 3.0 §7.4 and XQUF 3.0 §7.13 was not raised for a call
   of one. A declaration is recorded at every arity of its range
   (XQ::FUNCTION-ARITY-RANGE, M required parameters to N in all; XQuery 4.0
   spec:xquery-40#id-function-parameters “Function Parameters”): until
   internal record of 2026-11-17 (decision of 2026-11-17) only N was, so a 4.0 call leaving an optional
   parameter to its default was not known as a call of an updating
   function. An imported library's are the importer's too:
   spec:xquery-40#id-module-import “Module Import”, `the static context of
   module A will contain the statically known function definitions … of
   module B', and XQUF 3.0 §7.10, `A function call of an updating function
   is an updating expression'. Until internal record of 2026-11-18 (decision of 2026-11-18, internal record of 2026-11-17 R2)
   they were not known, from a 3.1 library or a 4.0 one, and a library
   module (head :module) was read as no module. Until internal record of 2026-11-18 (decision
   608, internal record of 2026-11-18 R2) every entry was a lexical (PREFIX LOCAL ARITY), a
   library's under its import's prefix, and fn:put was (\"fn\" \"put\") or
   (NIL \"put\") — matched by spelling, where XQuery 3.1 §3.1.5 Static
   Function Calls matches `the expanded QName and number of arguments'."
  (append
   (loop for arity in '(2 3)
         collect (list "http://www.w3.org/2005/xpath-functions" "put" arity))
   (declared-updating-functions form)
   (loop for (library namespaces) in libraries
         append (let ((dom:*static-namespace-bindings*
                        (append namespaces dom:*static-namespace-bindings*)))
                  (declared-updating-functions library)))))

(defun xquf-imported-libraries (form)
  "((LIBRARY NAMESPACES) …): each library module the prolog of module FORM
   imports, read as the evaluator will read it (XQ::FIND-LIBRARY-MODULES,
   its location hints and the host's module locations), with the
   namespaces it binds — its own `module namespace' prefix
   (XQUF-MODULE-NAMESPACES) ahead of its prolog's, which its function names
   are expanded in. A library that cannot be found or read is left out
   here: the import's own error is raised where the evaluator processes it,
   as before. Asked by CHECK-UPDATE-CATEGORIES (internal record of 2026-11-18, decision of 2026-11-18).
   Until internal record of 2026-11-18 (decision of 2026-11-18) a library was keyed by the prefix its
   import binds, and an import binding none was left out."
  (setf form (xquf-module-form form))
  (when (and (consp form) (member (first form) '(:main-module :library-module :module)))
    (loop for decl in (ir-key-value (rest form) :prolog)
          when (and (consp decl) (eq (first decl) :import-module))
            append (destructuring-bind (uri hints) (cddr decl)
                     (mapcar (lambda (module)
                               (destructuring-bind (library namespaces) module
                                 (list library (append (xquf-module-namespaces library) namespaces))))
                             (handler-case (find-library-modules uri hints :XQST0059 nil)
                               (error () nil)))))))

(defun check-update-categories (form &optional seen namespaces)
  "Classify every expression of the module or expression FORM as simple or
   updating, raising XUST0001, XUST0032 or XUST0033 where XQUF 3.0's rules
   say so. Answers :updating or :simple for FORM itself. The functions
   known updating are FORM's own, fn:put and those of the libraries it
   imports (MODULE-UPDATING-FUNCTIONS); each library imported is then
   classified the same way, once on any path (SEEN, the target namespaces
   already walked, so a cycle of imports ends). A library is evaluated
   inside its importer's snapshot (XQUF-QUERY-EXTENT), so this is where
   its own rules are asked: XQUF 3.0 §4.2, `If a simple function is not
   declared as external, its FunctionBody must be a simple expression
   [err:XUST0001]'. Until internal record of 2026-11-18 (decision of 2026-11-18) no library was
   walked. The module's function names, declared and called, are expanded
   in NAMESPACES — a library's, as XQUF-IMPORTED-LIBRARIES answers them —
   or the module's own (XQUF-MODULE-NAMESPACES), ahead of the namespaces
   in force: XQuery 3.1 §3.1.5.1 Evaluating Static and Dynamic Function
   Calls, `Using the expanded QName corresponding to FC's EQName, and the
   arity of FC's ArgumentList, the corresponding function is looked up'
   (internal record of 2026-11-18, decision of 2026-11-18)."
  (let ((dom:*static-namespace-bindings*
          (append (or namespaces (xquf-module-namespaces form)) dom:*static-namespace-bindings*)))
    (let* ((libraries (xquf-imported-libraries form))
           (category (xquf-category form (module-updating-functions form libraries))))
      (loop for (library library-namespaces) in libraries
            for uri = (ir-key-value (rest library) :uri)
            unless (member uri seen :test #'equal)
              do (push uri seen)
                 (check-update-categories library seen library-namespaces))
      category)))

;;; ------------------------------------------------------------------
;;; The walker: FNS, every rule's second argument, is the module's
;;; updating functions (MODULE-UPDATING-FUNCTIONS)

(defun xquf-updating-p (f fns)
  (eq (xquf-category f fns) :updating))

(defun xquf-some-updating-p (forms fns)
  "Is any of FORMS updating? Every one of FORMS is walked, so each applies
   its own rules, before the answer: XQUF 3.0's `can be expressions of any
   category' (XQUF 3.0 §7.6 the comma, §7.10 a call's arguments, §7.4 a
   conditional's branches, §7.5 the try clause and its catch clauses) says
   what the containing expression's category is, and exempts no operand
   from its own rules. Until internal record of 2026-11-16 this was LOOP … THEREIS, which
   stopped at the first updating operand, so a prohibited form behind one —
   `(delete node $x/b, let $v := delete node $x/c return ())' — was never
   walked and its XUST0001 never raised. FORMS may be dotted: the IR
   carries pairs, a namespace declaration's (PREFIX . URI) among them."
  (let ((updating nil))
    (loop for tail = forms then (cdr tail)
          while (consp tail)
          do (when (xquf-updating-p (car tail) fns)
               (setf updating t)))
    updating))

(defun xquf-any (forms fns)
  (if (xquf-some-updating-p forms fns) :updating :simple))

(defun xquf-simple-only (forms where fns)
  "XUST0001 when any of FORMS is updating, WHERE saying where."
  (when (xquf-some-updating-p forms fns) (xust0001 where)))

(defparameter +xquf-category-rules+
  '((:xquf-copy . xquf-copy-category)
    (:xquf-focus . xquf-focus-category)
    (:xquf-modify . xquf-modify-category)
    (:main-module . xquf-module-category)
    (:library-module . xquf-module-category)
    ;; a library as XQ::LIBRARY-MODULE-FROM-TEXT reads one (internal record of 2026-11-18)
    (:module . xquf-module-category)
    (:flwor . xquf-flwor-category)
    (:let . xquf-binding-category)
    (:for . xquf-binding-category)
    (:if . xquf-if-category)
    (:typeswitch . xquf-switch-category)
    (:switch . xquf-switch-category)
    (:call . xquf-call-category)
    (:filter . xquf-filter-category)
    (:dynamic-call . xquf-dynamic-call-category)
    (:keyword-argument . xquf-keyword-argument-category)
    (:catch . xquf-catch-category)
    (:inline-fn . xquf-inline-function-category)
    (:variable . xquf-simple-category))
  "IR head -> the rule classifying a form with it, each (F FNS). A head
   not here, nor basic updating, nor transparent, is one of XQUF 3.0
   §7.13's other expressions (XQUF-OTHER-CATEGORY).")

(defun xquf-category-rule (head)
  (cond ((member head +xquf-basic-updating-heads+) 'xquf-basic-category)
        ((or (member head +module-stamp-heads+) (member head +xquf-transparent-heads+))
         'xquf-transparent-category)
        (t (or (cdr (assoc head +xquf-category-rules+)) 'xquf-other-category))))

(defun xquf-category (f fns)
  "The category of the IR form F, :updating or :simple, raising what the
   rule for its head raises."
  (cond ((atom f) :simple)
        ;; a list of forms or clauses, not an expression
        ((not (keywordp (first f))) (xquf-any f fns))
        (t (funcall (xquf-category-rule (first f)) f fns))))

(defun xquf-basic-category (f fns)
  ;; `The SourceExpr and TargetExpr can be expressions of any category'
  ;; (XQUF 3.0 §5.1, and so for §5.2 … §5.5)
  (xquf-any (rest f) fns)
  :updating)

(defun xquf-transparent-category (f fns)
  (xquf-any (rest f) fns))

(defun xquf-simple-category (f fns)
  (declare (ignore f fns))
  :simple)

(defun xquf-copy-category (f fns)
  ;; a copy clause's source: XQUF 3.0 §5.6, `If any of the copy modify
  ;; expression's copy or return clauses have operand expressions that are
  ;; updating expressions, then the copy modify expression is a updating
  ;; expression'
  (xquf-category (second f) fns))

(defun xquf-focus-category (f fns)
  (xquf-category (third f) fns))

(defun xquf-modify-category (f fns)
  ;; the modify clause may be of any category (XQUF 3.0 §5.6); the return
  ;; clause's category is the copy modify's
  (xquf-category (third f) fns)
  (xquf-category (fourth f) fns))

(defun xquf-copy-clause-p (clause)
  "Is CLAUSE a copy modify's copy clause, a let binding (:xquf-copy …)
   (COPY-MODIFY-IR)?"
  (and (eq (first clause) :let) (consp (fourth clause))
       (eq (first (fourth clause)) :xquf-copy)))

(defun xquf-flwor-category (f fns)
  "XQUF 3.0 §7.1: `If any ForClause, LetClause, WindowClause, WhereClause,
   GroupByClause, or OrderByClause has operand expressions that are an
   updating expression, an error is raised [err:XUST0001]'; the FLWOR's
   category is its return clause's — and a copy modify's copy clause, a
   let clause here, may be of either."
  (let ((copy-updating nil))
    (dolist (clause (rest f))
      (cond ((eq (first clause) :return))
            ((xquf-copy-clause-p clause)
             (when (xquf-updating-p (fourth clause) fns) (setf copy-updating t)))
            (t (xquf-simple-only (rest clause) "in a FLWOR clause other than return" fns))))
    (if (or (xquf-updating-p (second (assoc :return (rest f))) fns) copy-updating)
        :updating
        :simple)))

(defun xquf-binding-category (f fns)
  ;; the FLWOR the reader writes as XPath's for or let, (HEAD ((:binding
  ;; VAR EXPR) …) BODY): XQUF 3.0 §7.1 again
  (xquf-simple-only (list (second f)) "in a for or let clause" fns)
  (xquf-category (third f) fns))

(defun xquf-if-category (f fns)
  ;; XQUF 3.0 §7.4: `If test is an updating expression, an error is raised
  ;; [err:XUST0001].'
  (xquf-simple-only (list (second f)) "as a conditional's test" fns)
  (xquf-any (cddr f) fns))

(defun xquf-switch-category (f fns)
  "XQUF 3.0 §7.2 and §7.3: the test, and a switch's case operands, must be
   simple; each clause's last element is its branch."
  (xquf-simple-only (list (second f)) "as a typeswitch or switch test" fns)
  (dolist (c (cddr f))
    (xquf-simple-only (butlast (rest c)) "as a case operand" fns))
  (xquf-any (mapcar (lambda (c) (car (last c))) (cddr f)) fns))

(defun xquf-partial-application-p (arguments)
  "Is a static call whose ARGUMENTS are these a partial function
   application? spec:xquery-40#id-partial-function-application “Partial
   Function Application”: `A static or dynamic function call is a partial
   function application if one or more arguments is an
   ArgumentPlaceholder', and spec:xquery-40#id-function-calls “Static
   Function Call Syntax”, `KeywordArgument ::= EQName \":=\" Argument',
   lets the placeholder stand behind a keyword,
   (:keyword-argument NAME (:placeholder)). EVAL::CALL-ARGUMENT-FORM, which
   XQUF-CALL-CATEGORY asked until internal record of 2026-11-17 (decision of 2026-11-16), answers :keyword
   before it looks for a placeholder, so `local:f(a := ?)' was walked as a
   call of an updating function."
  (some (lambda (a)
          (or (eval::placeholder-ir-p a)
              (and (eval::keyword-argument-ir-p a) (eval::placeholder-ir-p (third a)))))
        arguments))

(defun xquf-call-category (f fns)
  "XQUF 3.0 §7.10: `A function call of an updating function is an updating
   expression. The argument expressions … can be expressions of any
   category.' — and `If the function call is a partial function
   application of an updating function, then it is a simple expression
   returning an updating function': a call with an argument placeholder
   (XQUF-PARTIAL-APPLICATION-P) takes its arguments' category alone, never
   the function's. Until internal record of 2026-11-16 a partial application of a declared
   updating function was walked as a call of it, so it was XUST0001
   wherever an updating operand is prohibited. The call is matched by its
   expanded QName and arity, XQ::FUNCTION-REGISTRY-KEY in the module's
   namespaces (CHECK-UPDATE-CATEGORIES binds them), as FNS is keyed: until
   internal record of 2026-11-18 (decision of 2026-11-18) by its lexical prefix and local name, so
   `Q{urn:u}upd(…)', `n:upd(…)' under another prefix bound to urn:u, or
   `upd(…)' under a default function namespace urn:u was not a call of
   u:upd."
  (let ((arguments (xquf-any (cddr f) fns)))
    (if (and (not (xquf-partial-application-p (cddr f)))
             (member (function-registry-key (second f) (length (cddr f))) fns
                     :test #'equal))
        :updating
        arguments)))

(defun xquf-filter-category (f fns)
  "A dynamic function invocation (XQUF 3.0 §7.11): its PrimaryExpr and
   arguments `can be expressions of any category'; any other filter is an
   other expression."
  (if (every (lambda (s) (and (consp s) (eq (first s) :dynamic-call))) (cddr f))
      (xquf-any (rest f) fns)
      (xquf-other-category f fns)))

(defun xquf-dynamic-call-category (f fns)
  "A dynamic function invocation's argument list, (:dynamic-call ARG …)
   inside its :filter: XQUF 3.0 §7.11, `The PrimaryExpr and the argument
   expressions of a dynamic function invocation can be expressions of any
   category.' Until internal record of 2026-11-16 the head had no rule and was one of XQUF 3.0
   §7.13's other expressions, so any updating argument was XUST0001."
  (xquf-any (rest f) fns))

(defun xquf-keyword-argument-category (f fns)
  "A static call's keyword argument, (:keyword-argument NAME EXPR): its
   expression's category. XQUF 3.0 §7.10: `The argument expressions of a
   function call or partial function application can be expressions of any
   category' — and spec:xquery-40#id-function-calls “Static Function Call
   Syntax” makes an argument `either supplied positionally, or identified
   by a name (called a keyword)'. Until
   internal record of 2026-11-17 (decision of 2026-11-16) the head had no rule and was one of XQUF 3.0
   §7.13's other expressions, so an updating keyword argument was XUST0001
   where the same argument written positionally was not."
  (xquf-category (third f) fns))

(defun xquf-catch-category (f fns)
  "A try/catch's catch clause, (:catch TESTS HANDLER): its handler's
   category, its error list no expression. XQUF 3.0 §7.5: `If the
   TryTargetExpr or one of the catch expressions is an updating expression,
   then the conditional expression is an updating expression.' — the
   try/catch, a transparent head, is the OR of its try clause and these.
   Until internal record of 2026-11-16 a catch clause had no rule and was one of §7.13's other
   expressions, XUST0001 for an updating handler."
  (xquf-category (third f) fns))

(defun xquf-mark-updating-inline-function (f)
  "Mark the inline function expression F, (:inline-fn PARAMS RETURN-TYPE
   BODY [:annotations ANNOTATIONS] [:updating T]), whose body the walker
   found updating under no %simple or %updating, as returning an updating
   function: XQUF 3.0 §7.9, `If the FunctionBody is an updating expression,
   the inline function expression is a simple expression, returning an
   updating function'. It writes `:updating t', which EVAL::EVAL-INLINE-FN
   makes the item's UPDATING flag — so EVAL::REFUSE-UPDATING-DYNAMIC-CALL
   refuses its dynamic call (XUDY0038, XQUF 3.0 §7.11), and a partial
   application and a coercion keep it. Destructive, and idempotent. Added
   internal record of 2026-11-17 (decision of 2026-11-17): until then the item was not updating, and its
   dynamic call applied the update. Until internal record of 2026-11-18 (decision of 2026-11-18) the mark
   was a %updating written into ANNOTATIONS, which under XQuery 4.0
   fn:function-annotations reported though the query had not written it
   (spec:fn-40#func-function-annotations “fn:function-annotations”)."
  (unless (getf (nthcdr 4 f) :updating)
    (setf (cdr (last f)) (list :updating t)))
  f)

(defun xquf-inline-function-category (f fns)
  "An inline function expression, (:inline-fn PARAMS RETURN-TYPE BODY
   [:annotations ANNOTATIONS]) (EVAL::EVAL-INLINE-FN): simple, its body
   walked. XQUF 3.0 §7.9: `If %simple is specified: The FunctionBody must
   not be an updating expression [err:XUST0001]'; under %updating or no
   annotation `The FunctionBody can be an expression of any category'.
   Until internal record of 2026-11-17 (decision of 2026-11-17) the rule walked (CAR (LAST F)) — the
   annotation list when there is one, so an annotated function's body was
   never walked: %simple over an updating body passed, and so did a
   prohibited form inside a %updating body. Its annotation set holds at
   most one %updating or %simple (XQUF-REFUSE-CATEGORY-ANNOTATIONS, XUST0033;
   internal record of 2026-11-17, decision of 2026-11-17), and with neither and an updating body it
   returns an updating function (XQUF-MARK-UPDATING-INLINE-FUNCTION;
   internal record of 2026-11-17, decision of 2026-11-17)."
  (destructuring-bind (params return-type body &key annotations updating) (rest f)
    (declare (ignore params return-type updating))
    (xquf-refuse-category-annotations annotations "an inline function")
    (let ((updating (xquf-updating-p body fns)))
      (when (and updating (xquf-annotation-p annotations "simple"))
        (xust0001 "as the body of a %simple inline function"))
      (when (and updating (not (xquf-annotation-p annotations "updating")))
        (xquf-mark-updating-inline-function f))
      :simple)))

(defun xquf-other-category (f fns)
  ;; XQUF 3.0 §7.13: `The expression is a simple expression. If an operand
  ;; expression of the expresion is an updating expression, a static error
  ;; is raised [err:XUST0001].'
  (xquf-simple-only (rest f) (format nil "as an operand of ~(~a~)" (first f)) fns)
  :simple)

;;; ------------------------------------------------------------------
;;; A module: its prolog's declarations, then its body

(defun xquf-module-category (f fns)
  (dolist (decl (ir-key-value (rest f) :prolog))
    (when (consp decl)
      (xquf-check-declaration decl fns)))
  (xquf-category (ir-key-value (rest f) :body) fns))

(defun xquf-check-declaration (decl fns)
  (case (first decl)
    (:function (xquf-check-function-declaration decl fns))
    (:variable (xquf-check-variable-declaration decl fns))
    ;; XQUF 3.0 §4.4, the context item declaration, and any other
    (t (xquf-simple-only (rest decl) "in a prolog declaration" fns))))

(defun xquf-check-function-declaration (decl fns)
  "XQUF 3.0 §2.3.1: `It is a static error to use more than one %updating or
   %simple annotation in a given annotation set [err:XUST0033].' XQUF 3.0
   §4.2: `If a simple function is not declared as external, its
   FunctionBody must be a simple expression [err:XUST0001].'"
  (let ((annotations (ir-key-value (cddr decl) :annotations)))
    (xquf-refuse-category-annotations annotations "a function declaration")
    (when (and (xquf-updating-p (ir-key-value (cddr decl) :body) fns)
               (not (xquf-annotation-p annotations "updating")))
      (xust0001 "as the body of a simple function"))))

(defun xquf-check-variable-declaration (decl fns)
  "XQUF 3.0 §2.3.1: `If an %updating or %simple annotation is used on a
   VarDecl a static error is raised [err:XUST0032].' XQUF 3.0 §4.3: `The
   VarValue or VarDefaultValue of a variable declaration must be a simple
   expression'."
  (let ((annotations (ir-key-value (cddr decl) :annotations)))
    (when (or (xquf-annotation-p annotations "updating")
              (xquf-annotation-p annotations "simple"))
      (eval::eval-error :XUST0032 "a variable declaration carries an %updating or %simple annotation")))
  (xquf-simple-only (cddr decl) "as a variable's value" fns))

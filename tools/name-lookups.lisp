;;;; tools/name-lookups.lisp — every run-time name lookup, resolved after load.
;;;; Each NAME LOOKUP in src/ and in the contrib systems the gate loads, found
;;;; by the code DOM and RESOLVED in the image after the gate's full load
;;;; (internal record of 2026-12-04, decision of 2026-12-04).
;;;;
;;;; WHY. A function or symbol reached by name at run time fails only at run
;;;; time: `(funcall (find-symbol "X" "PKG") …)' is an undefined-function
;;;; error on the one path that runs it, and the guarded shape `(let ((p
;;;; (find-symbol …))) (if (and p (fboundp p)) (funcall p …) FALLBACK))'
;;;; silently takes its fallback when X is renamed or never loads. The
;;;; compiler cannot see either, so cold-compile-guard's undefined-function
;;;; check cannot; tools/dynamism-census.lisp classes the doors of three
;;;; directories and resolves no name. This resolves them.
;;;;
;;;; WHAT A LOOKUP IS (the walker; CENSUS). A call, found by code-query over
;;;; each file's code DOM and its head read as the file reads it (so a local
;;;; function of the same name is not one), of:
;;;;   find-symbol, uiop:find-symbol*        a name in a package
;;;;   uiop:symbol-call                       a function by name, called
;;;;   intern                                 only of a LITERAL name whose value
;;;;                                          is used as a function or variable
;;;;   symbol-function, fdefinition, fboundp  of a quoted symbol
;;;;   funcall, apply, symbol-value, boundp   of a quoted symbol written in
;;;;                                          another package than its file's
;;;; and every #'find-symbol / #'intern passed on (a lookup whose arguments
;;;; the walker cannot see: it must be classed, or it fails).
;;;; Each site carries: its NAME (a literal, the strings of a literal list a
;;;; dolist walks, or :derived and the text), its PACKAGE (a literal
;;;; designator, (find-package "LIT"), a binding of one, a package function
;;;; of +PACKAGE-FUNCTIONS+, a global special, or :derived), the KIND its
;;;; value is used as (:function, :variable, :class, or :symbol only — read
;;;; from where the value flows: the call it is an argument of, or each use
;;;; of the variable it is bound to), and its SHAPE (:bare, :guarded — the
;;;; value or its variable tested before use — or :load-time-value).
;;;;
;;;; WHAT RESOLVES (RESOLVE). After the full load, a literal name in a
;;;; literal package: the package exists, the symbol is present, and it is of
;;;; its kind (fbound and no macro; bound or proclaimed special; a class;
;;;; present). A lookup whose target lives in an OPTIONAL system
;;;; (*OPTIONAL-TARGETS*) is checked only when that system is loaded. A
;;;; lookup whose name or package is data (a name built at run time, a
;;;; vocabulary package taken from a node's class) is not resolved: it is
;;;; LISTED with its class — the dynamism census's (*CLASSES*) for a form in
;;;; its directories, *DATA-LOOKUPS*' (in the census's class vocabulary)
;;;; elsewhere — and one with no class FAILS: no silent skip.
;;;;
;;;; THE CHECK (CHECK, the gate's name-lookups-resolve): every literal lookup
;;;; resolved or optional-and-unloaded; every other lookup classed; both
;;;; declared tables closed (an entry matching no site is stale); and the
;;;; planted CELLS, each red where it must be.
;;;;
;;;; Usage (a loaded image; the gate runs it after its full load):
;;;;   (load "tools/name-lookups.lisp")
;;;;   (name-lookups:report)          ; every site and its resolution
;;;;   (name-lookups:check)           ; (values PASS FAIL)

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/code-dom"))

(defpackage #:name-lookups
  (:use #:cl)
  (:local-nicknames (#:cd #:cl-xml-vocabularies/code-dom)
                    (#:sp #:cl-xml-vocabularies/source-parse))
  (:export #:census #:census-text #:resolve #:report #:check #:cells
           #:source-files #:*optional-targets* #:*data-lookups*
           #:+package-functions+))

(in-package #:name-lookups)

;;; ===================================================================
;;; The code DOM, as this walker reads it
;;; ===================================================================

(defun tag (n) (cd:node-tag n))

(defun attr (n name)
  (cdr (assoc name (cd:node-attributes-alist n) :test #'string=)))

(defun kids (n)
  "N's element children, its head token aside."
  (remove "head" (cd:node-children n) :key #'cd:node-tag :test #'string=))

(defun up (n) (cd:node-parent n))

(defun node-sym (n)
  "The symbol N names (a symbol atom's, a call's head) as its file reads it,
   interning nothing: (values SYMBOL HOME NAME), cd::NODE-SYMBOL's answer."
  (multiple-value-bind (reading default-p) (cd::reading-package n)
    (cd::node-symbol n reading default-p)))

(defun uninterned-name (n)
  "#:NAME's NAME when N is a symbol atom written uninterned, else NIL."
  (let ((pn (car (cd::node-origin n))))
    (and pn (eq (sp:node-kind pn) :token) (eq (sp:node-package pn) :uninterned)
         (sp:node-name pn))))

(defun node-start (n)
  "The character position N's text starts at, from it or its nearest
   ancestor that has one."
  (loop for m = n then (up m)
        while m
        thereis (let ((pn (car (cd::node-origin m)))) (and pn (sp:node-start pn)))))

(defun top-form (n)
  "The top-level form N stands in: the ancestor whose parent is the file."
  (loop for m = n then (up m)
        while (and m (up m))
        when (string= (tag (up m)) "file") return m))

(defun form-label (top)
  "TOP's label as tools/dynamism-census.lisp's FORM-LABEL spells it — its
   name lowercase, a function-library definition's `fn:|name|', a nameless
   form `(HEAD)' — read from its parse tree, never by READ, which would
   intern every symbol the form names (a planted cell's absent target with
   them)."
  (let* ((pn (and top (car (cd::node-origin top))))
         (parts (and pn (cd::significant-children pn)))
         (head (first parts)) (name (second parts)))
    (cond
      ((and name (eq (sp:node-kind name) :token) (not (eq (sp:node-package name) :keyword))
            (sp:node-name name))
       (multiple-value-bind (reading default-p) (cd::reading-package top)
         (multiple-value-bind (symbol home) (cd::token-symbol name reading default-p)
           (declare (ignore symbol))
           (if (and home (string= (package-name home) "com.afluentlife.fn"))
               (format nil "fn:|~a|" (sp:node-name name))
               (string-downcase (sp:node-name name))))))
      ((and head (eq (sp:node-kind head) :token) (sp:node-name head))
       (format nil "(~(~a~))" (sp:node-name head)))
      (t (format nil "(~(~a~))" (if top (tag top) "?"))))))

(defvar *text* nil
  "The source text of the file DOM-SITES is reading, for RENDER.")

(defun render (n)
  "N's text as written (*TEXT* at its parse node's span), each run of white
   space one space, cut at 110 characters; `<TAG>' when it has none. Never
   READ: reading would intern what the form names."
  (let* ((pn (car (cd::node-origin n)))
         (s (if (and pn *text* (sp:node-start pn) (sp:node-end pn)
                     (<= (sp:node-end pn) (length *text*)))
                (with-output-to-string (o)
                  (let ((space nil))
                    (loop for c across (subseq *text* (sp:node-start pn) (sp:node-end pn))
                          do (if (member c '(#\Space #\Tab #\Newline #\Return))
                                 (setf space t)
                                 (progn (when space (write-char #\Space o) (setf space nil))
                                        (write-char c o))))))
                (format nil "<~a>" (tag n)))))
    (if (> (length s) 110) (concatenate 'string (subseq s 0 109) "…") s)))

(defparameter +operators+
  '((find-symbol . :find) (uiop:find-symbol* . :find)
    (uiop:symbol-call . :symbol-call) (intern . :intern)
    (symbol-function . :function-of) (fdefinition . :function-of)
    (fboundp . :fboundp) (funcall . :call) (apply . :call)
    (symbol-value . :variable-of) (boundp . :variable-of))
  "Each operator the walker reads, by the symbol its call's head IS, and its
   role: :FIND a name in a package; :SYMBOL-CALL a function by name, called;
   :INTERN a name made (a lookup only when literal and used as a function or
   variable); the rest consumers, a lookup only of a QUOTED symbol
   (:FUNCTION-OF and :FBOUNDP any, :CALL and :VARIABLE-OF one written in
   another package than its file's).")

(defparameter +package-functions+
  '(("FN-HOME" . "CL-XML-VOCABULARIES/EQNAME"))
  "Functions of no argument that answer a package, (NAME . PACKAGE): a
   lookup whose package is a call of one is resolved by calling it after the
   load (the fn: namespace's registered home, which no literal names).")

(defun operator-role (call)
  "CALL's role in +OPERATORS+ when its head IS one of them, else NIL."
  (let ((s (node-sym call)))
    (and s (cdr (assoc s +operators+)))))

(defun binding-of (var-node)
  "Where the variable VAR-NODE (a symbol atom) is bound, nearest first:
   (:INIT NODE) for a let / let* binding with an init, (:DOLIST NODE) for a
   dolist's variable or a lambda's that MAPCAR and its kin map over a list
   (NODE that list form), or NIL — another parameter, a global, or
   a binding with no init."
  (let ((name (attr var-node "name")))
    (loop for a = (up var-node) then (up a)
          while a
          do (cond
               ((member (tag a) '("let" "let-star") :test #'string=)
                (let* ((bindings (find "bindings" (kids a) :key #'tag :test #'string=))
                       (b (and bindings
                               (find-if (lambda (b) (and (string= (tag b) "binding")
                                                         (equal (attr b "name") name)))
                                        (kids bindings)))))
                  (when b
                    (return (and (kids b) (list :init (first (kids b))))))))
               ;; (mapcar (lambda (VAR) …) 'LIST) and its kin: VAR walks LIST
               ((and (string= (tag a) "lambda")
                     (let ((params (find "params" (kids a) :key #'tag :test #'string=)))
                       (and params (some (lambda (p) (equal (attr p "name") name)) (kids params)))))
                (let ((caller (up a)))
                  (return (and caller (string= (tag caller) "call")
                               (member (node-sym caller) '(mapcar mapc mapcan some every notany notevery
                                                           find-if remove-if remove-if-not count-if))
                               (eq a (first (kids caller)))
                               (second (kids caller))
                               (list :dolist (second (kids caller)))))))
               ((string= (tag a) "dolist")
                ;; (VAR LIST-FORM): a list, or — its car a symbol — a call
                ;; whose head is VAR and whose first argument is LIST-FORM
                (let ((spec (first (kids a))))
                  (cond ((and spec (string= (tag spec) "list")
                              (kids spec) (equal (attr (first (kids spec)) "name") name))
                         (return (and (second (kids spec)) (list :dolist (second (kids spec))))))
                        ((and spec (string= (tag spec) "call") (equal (attr spec "name") name))
                         (return (and (first (kids spec)) (list :dolist (first (kids spec)))))))))))))

(defun quoted-strings (n)
  "The strings of N when N is a quoted list of strings only, else NIL."
  (when (and n (string= (tag n) "quote"))
    (let ((l (first (kids n))))
      (when (and l (string= (tag l) "list") (kids l)
                 (every (lambda (k) (string= (tag k) "string")) (kids l)))
        (mapcar (lambda (k) (attr k "value")) (kids l))))))

(defun name-of (n)
  "The NAME a lookup asks for, from its argument node N: (values HOW VALUE),
   HOW :LITERAL (VALUE the string), :LIST (the strings of a quoted list a
   dolist walks) or :DERIVED (VALUE the argument's text)."
  (cond
    ((null n) (values :derived "(none)"))
    ((string= (tag n) "string") (values :literal (attr n "value")))
    ((string= (tag n) "keyword") (values :literal (attr n "name")))
    ((and (string= (tag n) "symbol") (not (uninterned-name n)))
     (destructuring-bind (&optional how init) (binding-of n)
       (cond ((and (eq how :init) (string= (tag init) "string"))
              (values :literal (attr init "value")))
             ((and (eq how :dolist) (quoted-strings init))
              (values :list (quoted-strings init)))
             (t (values :derived (render n))))))
    (t (values :derived (render n)))))

(defun package-of (n &optional (depth 0))
  "The PACKAGE a lookup asks in, from its argument node N: (values HOW
   VALUE), HOW :LITERAL (VALUE a designator's name, as FIND-PACKAGE takes it:
   a string as written, a keyword's or uninterned symbol's name, (find-package
   \"LIT\"), or a variable bound to one of these), :FUNCTION (VALUE the
   +PACKAGE-FUNCTIONS+ entry called), :SPECIAL (VALUE a global special's
   symbol, read after the load), :CURRENT (no argument: *PACKAGE* at run
   time) or :DERIVED (VALUE the argument's text)."
  (flet ((derived () (values :derived (render n))))
    (cond
      ((null n) (values :current nil))
      ((> depth 4) (derived))
      ((string= (tag n) "string") (values :literal (attr n "value")))
      ((string= (tag n) "keyword") (values :literal (attr n "name")))
      ((uninterned-name n) (values :literal (uninterned-name n)))
      ((string= (tag n) "quote")
       (let ((s (first (kids n))))
         (if (and s (member (tag s) '("symbol" "keyword") :test #'string=))
             (values :literal (or (uninterned-name s) (attr s "name")))
             (derived))))
      ((member (tag n) '("and" "or") :test #'string=)
       (if (kids n) (package-of (car (last (kids n))) (1+ depth)) (derived)))
      ((string= (tag n) "symbol")
       (destructuring-bind (&optional how init) (binding-of n)
         (cond ((eq how :init) (package-of init (1+ depth)))
               (how (derived))
               (t (let ((s (node-sym n)))
                    (if (and s (boundp s) (packagep (symbol-value s)))
                        (values :special s)
                        (derived)))))))
      ((string= (tag n) "call")
       (let ((s (node-sym n)))
         (cond ((eq s 'find-package) (package-of (first (kids n)) (1+ depth)))
               ((and s (null (kids n))
                     (find-if (lambda (e) (and (string= (car e) (symbol-name s))
                                               (symbol-package s)
                                               (string= (cdr e) (package-name (symbol-package s)))))
                              +package-functions+))
                (values :function s))
               (t (derived)))))
      (t (derived)))))

(defun var-uses (scope name exclude)
  "Every symbol atom named NAME under SCOPE, none inside EXCLUDE: the uses of
   a variable SCOPE binds (its binding's own init being EXCLUDE)."
  (let ((out '()))
    (labels ((walk (n)
               (unless (eq n exclude)
                 (if (and (string= (tag n) "symbol") (equal (attr n "name") name))
                     (push n out)
                     (mapc #'walk (kids n))))))
      (walk scope))
    (nreverse out)))

(defun consumer-kind (call position)
  "What a value passed as argument POSITION (from 0) of CALL is used as:
   :FUNCTION, :VARIABLE or :CLASS — :TESTED-FUNCTION / :TESTED-VARIABLE for
   FBOUNDP / BOUNDP, which test it as well — or :SYMBOL, a symbol only (a
   key, a comparison, an argument of anything else)."
  (let* ((op (node-sym call))
         (before (and position (plusp position) (nth (1- position) (kids call)))))
    (cond
      ((and before (string= (tag before) "keyword")
            (member (attr before "name") '("KEY" "TEST" "TEST-NOT") :test #'equal))
       :function)
      ((and (member op '(funcall apply symbol-function fdefinition)) (eql position 0)) :function)
      ((and (eq op 'uiop:symbol-call) (eql position 1)) :function)
      ((and (eq op 'fboundp) (eql position 0)) :tested-function)
      ((and (member op '(symbol-value set makunbound progv)) (eql position 0)) :variable)
      ((and (eq op 'boundp) (eql position 0)) :tested-variable)
      ((and (member op '(find-class make-instance)) (eql position 0)) :class)
      ((and (eq op 'list) (up call) (string= (tag (up call)) "call")
            (eq (node-sym (up call)) 'progv) (eq call (first (kids (up call)))))
       :variable)
      (t :symbol))))

(defun flow (n &optional (depth 0))
  "Where the value of N goes: (values KINDS TESTED LTV). KINDS, what it is
   used as (CONSUMER-KIND's, the TESTED- prefix dropped); TESTED, true when
   it (or a variable bound to it) is tested on its way — an AND / OR operand
   before the last, a WHEN / UNLESS / IF / COND test, FBOUNDP or BOUNDP;
   LTV, true under LOAD-TIME-VALUE. The value is followed up through AND,
   OR, WHEN, UNLESS, IF, PROGN, a body's last form and LOAD-TIME-VALUE, and
   into each use of a LET / LET* / MULTIPLE-VALUE-BIND variable bound to it
   (three variables deep); it stops at a function's return (KINDS empty)."
  (let ((kinds '()) (tested nil) (ltv nil) (cur n))
    (flet ((last-p (c p) (eq c (car (last (kids p)))))
           (merge-uses (uses)
             (when (< depth 3)
               (dolist (use uses)
                 (multiple-value-bind (k te lt) (flow use (1+ depth))
                   (setf kinds (union kinds k))
                   (when te (setf tested t))
                   (when lt (setf ltv t)))))))
      (loop
        (let* ((p (up cur)) (ptag (and p (tag p))))
          (cond
            ((null p) (return))
            ((member ptag '("and" "or") :test #'string=)
             (cond ((last-p cur p) (setf cur p))
                   ((string= ptag "or") (setf tested t cur p))
                   (t (setf tested t) (return))))
            ((member ptag '("when" "unless") :test #'string=)
             (cond ((eq cur (first (kids p))) (setf tested t) (return))
                   ((last-p cur p) (setf cur p))
                   (t (return))))
            ((string= ptag "test") (setf tested t) (return))
            ((member ptag '("then" "else") :test #'string=) (setf cur (up p)))
            ((member ptag '("progn" "the" "if") :test #'string=)
             (if (last-p cur p) (setf cur p) (return)))
            ((string= ptag "body")
             (let ((pp (up p)))
               (if (and pp (last-p cur p)
                        (not (member (tag pp) '("defun" "defmethod" "defmacro" "lambda") :test #'string=)))
                   (setf cur (if (string= (tag pp) "clause") (up pp) pp))
                   (return))))
            ((string= ptag "binding")
             (let ((letn (up (up p))))
               (merge-uses (var-uses letn (attr p "name") p))
               (return)))
            ((and (string= ptag "multiple-value-bind") (eq cur (second (kids p))))
             (let* ((vars (first (kids p)))
                    (var (cond ((null vars) nil)
                               ((string= (tag vars) "call") (attr vars "name"))
                               ((kids vars) (attr (first (kids vars)) "name")))))
               (when var
                 (merge-uses (remove-if (lambda (u) (eq (up u) vars))
                                        (var-uses p var cur))))
               (return)))
            ((and (string= ptag "call") (eq (node-sym p) 'load-time-value))
             (setf ltv t cur p))
            ((string= ptag "call")
             (let ((k (consumer-kind p (position cur (kids p)))))
               (case k
                 (:tested-function (setf tested t) (pushnew :function kinds))
                 (:tested-variable (setf tested t) (pushnew :variable kinds))
                 (t (pushnew k kinds)))
               (return)))
            (t (pushnew :symbol kinds) (return))))))
    (values kinds tested ltv)))

(defun kind-of (kinds)
  "The one KIND a site's uses require, strongest first: :FUNCTION,
   :VARIABLE, :CLASS, else :SYMBOL (present only; also a value returned)."
  (cond ((member :function kinds) :function)
        ((member :variable kinds) :variable)
        ((member :class kinds) :class)
        (t :symbol)))

(defun feature-skipped-p (n)
  "True when N stands under a #+ / #- whose expression this image's
   *FEATURES* reject: code the compiler never read here."
  (loop for a = (up n) then (up a)
        while a
        thereis (and (string= (tag a) "feature")
                     (let* ((text (attr a "expression"))
                            (expr (and text (ignore-errors
                                             (let ((*package* (find-package "KEYWORD")) (*read-eval* nil))
                                               (read-from-string text)))))
                            (in (and text (uiop:featurep expr))))
                       (if (equal (attr a "polarity") "-") in (not in))))))

(defun quoted-symbol (n)
  "The symbol atom N quotes ('SYM), or NIL."
  (and n (string= (tag n) "quote")
       (let ((s (first (kids n))))
         (and s (string= (tag s) "symbol") (not (uninterned-name s)) s))))

(defun fboundp-tested-p (sym-node)
  "True when SYM-NODE's top-level form asks FBOUNDP or BOUNDP of the same
   quoted symbol: a reach the form guards."
  (let ((name (attr sym-node "name")) (pkg (attr sym-node "package")))
    (labels ((walk (n)
               (or (and (string= (tag n) "call")
                        (member (node-sym n) '(fboundp boundp))
                        (let ((q (quoted-symbol (first (kids n)))))
                          (and q (equal (attr q "name") name) (equal (attr q "package") pkg))))
                   (some #'walk (kids n)))))
      (walk (top-form sym-node)))))

(defun call-site (call role)
  "The lookup CALL makes (its head's ROLE in +OPERATORS+), as a plist — :OPERATOR
   :NAME-HOW :NAME :PACKAGE-HOW :PACKAGE :KIND :SHAPE, and :SYMBOL for a
   quoted one (the symbol as its file reads it, or NIL) — or NIL when CALL
   is no lookup: an INTERN that makes a name, a consumer of anything but a
   quoted symbol, a FUNCALL of one in its own file's package."
  (let ((args (kids call))
        (operator (string-downcase (symbol-name (node-sym call)))))
    (flet ((shape (tested ltv) (cond (ltv :load-time-value) (tested :guarded) (t :bare)))
           (site (name-node package-node kind shape)
             (multiple-value-bind (nh nv) (name-of name-node)
               (multiple-value-bind (ph pv) (package-of package-node)
                 (list :operator operator :name-how nh :name nv
                       :package-how ph :package pv :kind kind :shape shape)))))
      (ecase role
        (:find
         (multiple-value-bind (kinds tested ltv) (flow call)
           (site (first args) (second args) (kind-of kinds) (shape tested ltv))))
        (:symbol-call
         (multiple-value-bind (kinds tested ltv) (flow call)
           (declare (ignore kinds))
           (site (second args) (first args) :function (shape tested ltv))))
        (:intern
         (multiple-value-bind (kinds tested ltv) (flow call)
           (let ((kind (kind-of kinds)))
             (when (and (member kind '(:function :variable))
                        (eq (name-of (first args)) :literal))
               (site (first args) (second args) kind (shape tested ltv))))))
        ((:function-of :fboundp :call :variable-of)
         (let ((q (quoted-symbol (first args))))
           (when q
             (multiple-value-bind (sym home) (node-sym q)
               (let ((written (attr q "package"))
                     (reading (cd::reading-package q)))
                 (when (or (member role '(:function-of :fboundp))
                           (and written (not (eq (let ((*package* reading)) (find-package written)) reading))
                                (not (eq home reading))))
                   (list :operator operator :name-how :quoted :name (attr q "name")
                         :package-how :literal
                         :package (cond (home (package-name home)) (written) (t (package-name reading)))
                         :kind (if (eq role :variable-of) :variable :function)
                         :shape (if (or (eq role :fboundp) (fboundp-tested-p q)) :guarded :bare)
                         :symbol sym)))))))))))

(defparameter +operator-xpath+
  (format nil "//call[@name = (~{'~a'~^, ~})]"
          (remove-duplicates (mapcar (lambda (e) (symbol-name (car e))) +operators+) :test #'string=))
  "The calls that may be lookups, by their written head's name; each is then
   read as its file reads it (OPERATOR-ROLE), so a local function of one of
   these names is not taken.")

(defparameter +passed-xpath+
  "//function-ref[symbol/@name = ('FIND-SYMBOL', 'FIND-SYMBOL*', 'INTERN', 'SYMBOL-CALL', 'SYMBOL-FUNCTION', 'FDEFINITION')]"
  "#'FIND-SYMBOL and its kin passed on: a lookup whose arguments the walker
   cannot see, so it is UNSEEN — classed in a declared table, or a failure.")

(defun dom-sites (dom rel text)
  "Every lookup in DOM (a file's code DOM; REL its project-relative name,
   TEXT its source, for line numbers), each CALL-SITE's plist with :FILE
   :FORM :LINE :TEXT and :SKIPPED (under a #+ / #- this image rejects)."
  (flet ((line (n)
           (let ((pos (node-start n)))
             (if (and pos text) (1+ (count #\Newline text :end (min pos (length text)))) 0)))
         (place (n site)
           (append (list :file rel :form (form-label (top-form n)))
                   site
                   (list :text (render n) :skipped (feature-skipped-p n)))))
    (let ((out '()) (*text* text))
      (dolist (call (cd:code-query dom +operator-xpath+))
        (let* ((role (operator-role call))
               (site (and role (call-site call role))))
          (when site
            (push (list* :line (line call) (place call site)) out))))
      (dolist (ref (cd:code-query dom +passed-xpath+))
        (let ((s (first (kids ref))))
          (when (and s (assoc (node-sym s) +operators+))
            (push (list* :line (line ref)
                         (place ref (list :operator (string-downcase (attr s "name"))
                                          :name-how :unseen :name nil :package-how :unseen
                                          :package nil :kind :symbol :shape :passed)))
                  out))))
      (sort out #'< :key (lambda (s) (getf s :line))))))

(defun project-root ()
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun relative (path)
  "PATH relative to the project root, as a string."
  (let ((root (namestring (project-root))) (full (namestring path)))
    (if (and (> (length full) (length root)) (string= root full :end2 (length root)))
        (subseq full (length root))
        full)))

(defun loaded-contrib-files ()
  "The source files of every LOADED system whose files lie in the project
   but outside src/, test/ and tools/: the contrib systems the gate loads
   (xforms, scxml, …), what was loaded being what the gate loaded."
  (let ((out '()))
    (dolist (name (asdf:already-loaded-systems))
      (let ((system (asdf:find-system name nil)))
        (when system
          (labels ((walk (c)
                     (typecase c
                       (asdf:cl-source-file
                        (let ((rel (relative (asdf:component-pathname c))))
                          ;; outside the project: RELATIVE left it absolute — `/…', or on
                          ;; Windows `C:/…' (internal record of 2026-12-16's rule, DOM:NATIVE-ABSOLUTE-PATH-STRING-P)
                          (unless (or (uiop:symbol-call "CL-XML-VOCABULARIES/DOM" "NATIVE-ABSOLUTE-PATH-STRING-P" rel)
                                      (some (lambda (d) (and (>= (length rel) (length d))
                                                             (string= d rel :end2 (length d))))
                                            '("src/" "test/" "tools/"))
                                      (search "/test/" rel) (search "/tests/" rel))
                            (pushnew rel out :test #'string=))))
                       (asdf:parent-component (mapc #'walk (asdf:component-children c))))))
            (walk system)))))
    out))

(defun source-files ()
  "Every .lisp file under src/, and LOADED-CONTRIB-FILES, project-relative,
   sorted."
  (sort (remove-duplicates
         (append (mapcar #'relative (directory (merge-pathnames "src/**/*.lisp" (project-root))))
                 (loaded-contrib-files))
         :test #'string=)
        #'string<))

(defun gate-systems (&key (file "tools/verify-everything.lisp"))
  "The systems RUN-ALL in FILE loads, in its text order: every literal string
   or keyword in RUN-ALL that names a system ASDF can find under
   cl-xml-vocabularies — what its LOAD-SUITE, LOAD-WITHOUT-RELOAD and
   load lists name, read from its code DOM."
  (let* ((dom (cd:file-to-dom (merge-pathnames file (project-root))))
         (run-all (first (cd:code-query dom "//defun[@name = 'RUN-ALL']")))
         (out '()))
    (labels ((walk (n)
               (let ((name (cond ((string= (tag n) "string") (attr n "value"))
                                 ((string= (tag n) "keyword") (string-downcase (attr n "name"))))))
                 (when (and name (> (length name) 19)
                            (string-equal "cl-xml-vocabularies" name :end2 19)
                            (not (find #\Space name)) (not (find #\. name))
                            (ignore-errors (asdf:find-system (string-downcase name) nil)))
                   (pushnew (string-downcase name) out :test #'string=)))
               (mapc #'walk (kids n))))
      (when run-all (walk run-all)))
    (nreverse out)))

(defun load-gate-systems (&key (systems (gate-systems)) (stream *standard-output*))
  "Load each of SYSTEMS (GATE-SYSTEMS) not loaded yet, in order, none loaded
   again (LOAD-WITHOUT-RELOAD), so the census is resolved in the image a
   whole gate ends in whatever part of it ran. Returns the systems that did
   not load, each with its error, after naming each on STREAM — a FAIL of the
   suite that asked, never a silent shorter list."
  (let ((failed '()))
    (dolist (s systems (nreverse failed))
      (unless (asdf:component-loaded-p s)
        (handler-case
            (let ((*standard-output* (make-broadcast-stream))
                  (*error-output* (make-broadcast-stream)))
              (load-without-reload:load-without-reload s))
          (error (e)
            (format stream "~&  x  the gate's system ~a did not load: ~a~%" s e)
            (push (list s (princ-to-string e)) failed)))))))

(defun loaded-files ()
  "A table of the project-relative files every loaded system compiled."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (name (asdf:already-loaded-systems) table)
      (let ((system (asdf:find-system name nil)))
        (when system
          (labels ((walk (c)
                     (typecase c
                       (asdf:cl-source-file
                        (setf (gethash (relative (asdf:component-pathname c)) table) t))
                       (asdf:parent-component (mapc #'walk (asdf:component-children c))))))
            (walk system)))))))

(defun file-string (path)
  (with-open-file (s path :external-format :utf-8)
    (let ((buf (make-string (file-length s))))
      (subseq buf 0 (read-sequence buf s)))))

(defun census (&key (files (source-files)))
  "Every lookup of FILES (SOURCE-FILES), each DOM-SITES' plist with :LOADED
   (its file compiled by a loaded system). A file whose code DOM cannot be
   built is one site of its own, :NAME-HOW :UNREADABLE — a failure, never a
   file left out."
  (let ((loaded (loaded-files)) (out '()))
    (dolist (rel files (nreverse out))
      (let ((path (merge-pathnames rel (project-root))))
        (handler-case
            (let* ((text (file-string path))
                   (dom (cd:file-to-dom path)))
              (dolist (site (dom-sites dom rel text))
                (push (append site (list :loaded (gethash rel loaded))) out)))
          (error (e)
            (push (list :file rel :form "(file)" :line 0 :operator "file-to-dom"
                        :name-how :unreadable :name (princ-to-string e)
                        :package-how :unreadable :package nil :kind :symbol :shape :bare
                        :text "" :skipped nil :loaded (gethash rel loaded))
                  out)))))))

(defun census-text (text &key (rel "planted.lisp") (loaded t))
  "The lookups of TEXT, Lisp source not in a file (the planted cells), as
   CENSUS would list them were it the file REL."
  (mapcar (lambda (site) (append site (list :loaded loaded)))
          (dom-sites (cd:text-to-dom text) rel text)))

(defparameter *optional-targets*
  '(;; xslt-stp's RESULT-BUILDER-P and MAKE-STP-BUILDER were looked up here
    ;; until internal record of 2026-12-04 S3 retired both (STP-RESULT-BUILDER-P, *STP-BUILDER-MAKER*)
    ;; /reader's READ-TYPED too, until internal record of 2026-12-04 S3 found /reader loads before
    ;; /fn and called it directly
    ("SB-MD5" "MD5SUM-SEQUENCE" "sb-md5"
     "SBCL's md5 contrib, REQUIREd by a text fragment's md5 check when one asks, and by nothing else.")
    ;; internal record of 2026-12-08: SBCL 2.6.11 moved the weak vector from SB-EXT to SB-INT;
    ;; the facade looks in each home, and one of the two is absent on any SBCL
    ("SB-INT" "MAKE-WEAK-VECTOR" (:home "SB-EXT")
     "SB-INT's from SBCL 2.6.11; before it SB-EXT's (src/host/facade.lisp, MOVED IN THE WINDOW).")
    ("SB-EXT" "MAKE-WEAK-VECTOR" (:home "SB-INT")
     "SB-EXT's to SBCL 2.6.10; from 2.6.11 SB-INT's (src/host/facade.lisp, MOVED IN THE WINDOW).")
    ("SB-INT" "WEAK-VECTOR-P" (:home "SB-EXT")
     "SB-INT's from SBCL 2.6.11; before it SB-EXT's (src/host/facade.lisp, MOVED IN THE WINDOW).")
    ("SB-EXT" "WEAK-VECTOR-P" (:home "SB-INT")
     "SB-EXT's to SBCL 2.6.10; from 2.6.11 SB-INT's (src/host/facade.lisp, MOVED IN THE WINDOW)."))
  "Literal lookups whose target lives in an OPTIONAL system: (PACKAGE NAME
   SYSTEM REASON), SYSTEM an ASDF system or an SBCL module. Checked as any
   other when SYSTEM is loaded; listed, not failed, when it is not. SYSTEM
   (:HOME PKG) instead names the other package a name SBCL moved inside the
   support window has lived in (internal record of 2026-12-08): absent here, it passes as
   :OTHER-HOME when PKG has it, of its kind. An entry matching no site is
   stale (CHECK).")

(defparameter *data-lookups*
  '(;; --- the reader's and the query's own names (code-dom) -------------
    ("src/code-dom/builder.lisp" "call-in-default-package" :name-to-symbol
     "A default symbol's name asked of the scratch package the code DOM reads in: is that name there already. The name is the source's, never a definition's.")
    ("src/code-dom/edit.lisp" "default-symbol" :name-to-symbol
     "An unqualified token's name looked up in each package the default package uses, as READ would find it.")
    ("src/code-dom/edit.lisp" "token-symbol" :name-to-symbol
     "A token's name looked up in the package READ would read it in, interning nothing (internal record of 2026-11-19).")
    ("src/code-dom/edit.lisp" "cl-qualified-name-matches-p" :name-to-symbol
     "A code query's PKG::SYM name test: the symbol looked up in the package the query names (internal record of 2026-11-18).")
    ("src/text/octets.lisp" "canonical-encoding" :name-to-symbol
     "An encoding's name, upper-cased, looked up as a keyword to ask babel whether it names one of its encodings, interning nothing; absent, the name is UNKNOWN-ENCODING (the octets meet, internal record of 2026-12-10).")
    ("src/docrecord/index.lisp" "resolve-definition" :name-to-symbol
     "A definition a document cites, looked up by its name in its package to say whether it is defined.")
    ("src/dom/scaffold.lisp" "%refuse-past-new-name-limits" :name-to-symbol
     "A parsed document's local name looked up in its namespace's home, interning nothing, to count the names the parse would add to the image before any is made (internal record of 2026-12-17).")
    ;; --- declared name tables, each entry resolved here ---------------
    ("src/dom/engine-scope.lisp" "engine-scope-symbols" :name-to-symbol
     "Each (PACKAGE NAME) of *ENGINE-SCOPE-SPECIALS*, the specials WITH-ENGINE-SCOPE binds fresh; ENGINE-SCOPE-SYMBOLS drops one that does not resolve, so each is resolved here, as a variable."
     :table "CL-XML-VOCABULARIES/DOM::*ENGINE-SCOPE-SPECIALS*" :entry :package-name :kind :variable)
    ("src/text/heddle-unicode.lisp" "install-heddle-unicode" :host-interop
     "Each heddle function +HEDDLE-UNICODE-ENCAPSULATIONS+ names, encapsulated so the seam answers heddle's Unicode questions; each resolved here, as a function in HEDDLE."
     :table "CL-XML-VOCABULARIES/TEXT::+HEDDLE-UNICODE-ENCAPSULATIONS+" :entry :car-name :package "HEDDLE" :kind :function)
    ("src/dom/mutation.lisp" "%pd-slot-accessor" :accessor-by-name
     "A piece document's PD- reader chosen by its slot's name: a closed dispatch over the record's own slots.")
    ;; --- load-order lookups (the census's :layer-hook) -----------------
    ("src/dom/reading-profiles.lisp" "%static-error-p" :layer-hook
     "Two condition classes by name, each (NAME PACKAGE) of a literal list the form's LOOP destructures — XPATH-STATIC-ERROR in CL-XML-VOCABULARIES/EVAL, XSLT-COMPILATION-ERROR in CL-XML-VOCABULARIES/XSLT — whose systems load after /dom; absent (a system not loaded), the condition is not that static error (internal record of 2026-12-09, decision of 2026-12-09; classed by internal record of 2026-12-09).")
    ;; --- names are symbols: schema vocabularies ----------------------
    ("src/types/registry.lisp" "populate-type-symbols" :name-to-symbol
     "Each built-in atomic type's name looked up in the xs: namespace's registered home.")
    ("src/types/registry.lisp" "atype-type-symbol" :name-to-symbol
     "An atomic type's name looked up in the xs: namespace's registered home.")
    ("src/types/registry.lisp" "type-symbol-for-name" :name-to-symbol
     "A type's local name looked up in the xs: namespace's registered home.")
    ("src/xsd/define-vocabulary.lisp" "define-schema-vocabulary" :macro-time
     "*REGISTRY* interned in the package the schema vocabulary being defined names, by its own expansion, at load.")
    ("src/xsd/dom-to-clos.lisp" "find-child-element-class-in-type" :name-to-symbol
     "A schema type's local name looked up as its class in the vocabulary's target package (schemas to CLOS classes).")
    ("src/xsd/dom-to-clos.lisp" "s-xml-tree-to-clos" :name-to-symbol
     "The root type's local name looked up as its class in the vocabulary's target package.")
    ("src/xsd/dom-to-clos.lisp" "walk-particle-for-element-name" :name-to-symbol
     "A particle's type's local name looked up as its class in its element class's package.")
    ("src/xsd/symbol-tree-builder.lisp" "resolve-name" :name-to-symbol
     "An XML name's local part looked up in the schema vocabulary's package.")
    ("src/xsd/symbol-tree-builder.lisp" "resolve-element-name" :name-to-symbol
     "An element name's local part looked up in the schema vocabulary's package.")
    ("src/xsd/symbol-tree-builder.lisp" "resolve-attr-name" :name-to-symbol
     "An attribute name's local part looked up in the schema vocabulary's package.")
    ;; --- systems the gate does not load (their files are listed, not resolved, in the gate) ---
    ("src/transforms/actions.lisp" "*" :name-to-symbol
     "WordprocessingML names (CT_* classes, their slots) looked up in the package of the node being transformed: the document's vocabulary, never a literal (cl-xml-vocabularies-contrib/transforms).")
    ("src/transforms/predicates.lisp" "*" :name-to-symbol
     "WordprocessingML names looked up in the package of the node being tested (cl-xml-vocabularies-contrib/transforms).")
    ("src/expath/binary.lisp" "register" :name-to-function
     "Each EXPath Binary function's local name to its BIN- implementation, from the module's own table (cl-xml-vocabularies/expath-binary).")
    ("src/expath/file.lisp" "register" :name-to-function
     "Each EXPath File function's local name to its FILE- implementation, from the module's own table (cl-xml-vocabularies/expath-file)."))
  "Lookups whose name or package is DATA, outside the dynamism census's
   directories (whose *CLASSES* class theirs): (FILE FORM CLASS REASON
   &key TABLE ENTRY PACKAGE KIND), FILE project-relative, FORM as FORM-LABEL
   spells it (\"*\": every form of the file), CLASS one of the dynamism
   census's (+CLASS-ORDER+). One entry classes every such site of the form.
   With TABLE, the declared name table the form walks is resolved entry by
   entry (TABLE-FAILURES). An entry matching no site is stale (CHECK).")

(defun kind-ok-p (symbol kind)
  "SYMBOL is of KIND: a function (fbound, neither a macro nor a special
   operator), a variable (bound: a DEFVAR with no value is no variable to
   read, and every one a lookup reads at the base is bound), a class,
   or — :SYMBOL — merely present."
  (ecase kind
    (:function (and (fboundp symbol) (not (macro-function symbol)) (not (special-operator-p symbol))))
    (:variable (boundp symbol))
    (:class (and (find-class symbol nil) t))
    (:symbol t)))

(defun census-classes ()
  "(values CLASSES DIRECTORIES): the dynamism census's *CLASSES* and
   *DIRECTORIES*, its file loaded when it is not."
  (unless (find-package "DYNAMISM-CENSUS")
    (cl:load (merge-pathnames "tools/dynamism-census.lisp" (project-root))))
  (values (symbol-value (find-symbol "*CLASSES*" "DYNAMISM-CENSUS"))
          (symbol-value (find-symbol "*DIRECTORIES*" "DYNAMISM-CENSUS"))))

(defun data-entry (site &key (data *data-lookups*))
  "The *DATA-LOOKUPS* entry (of DATA) for SITE: its file's and form's, or
   its file's entry for every form (FORM \"*\")."
  (let ((file (getf site :file)) (form (getf site :form)))
    (find-if (lambda (c) (and (string= (first c) file)
                              (or (string= (second c) form) (string= (second c) "*"))))
             data)))

(defun data-class (site &key (data *data-lookups*))
  "The class of SITE, a lookup of data: (values CLASS REASON SOURCE ENTRY),
   from the dynamism census's *CLASSES* for a file in its *DIRECTORIES*
   (SOURCE :CENSUS), else from DATA (SOURCE :DATA, ENTRY the entry); NIL
   when neither classes it."
  (multiple-value-bind (classes directories) (census-classes)
    (let ((file (getf site :file)) (form (getf site :form)))
      (if (some (lambda (d) (and (>= (length file) (length d)) (string= d file :end2 (length d))))
                directories)
          (let ((e (find-if (lambda (c) (and (string= (first c) (pathname-name file))
                                             (string= (second c) form)))
                            classes)))
            (and e (values (third e) (fourth e) :census nil)))
          (let ((e (data-entry site :data data)))
            (and e (values (third e) (fourth e) :data e)))))))

(defun table-failures (entry)
  "For a *DATA-LOOKUPS* ENTRY with :TABLE, every entry of that table that
   does not resolve, each (PACKAGE NAME WHY); NIL when all do or there is no
   table. :TABLE names a global by \"PKG::NAME\"; :ENTRY says how a table
   entry gives its name — :PACKAGE-NAME, (PACKAGE NAME …); :CAR-NAME, (NAME
   . x) in :PACKAGE — and :KIND what each must be (KIND-OK-P)."
  (destructuring-bind (&key table (entry :package-name) package (kind :symbol)) (nthcdr 4 entry)
    (when table
      (let* ((split (search "::" table))
             (p (and split (find-package (subseq table 0 split))))
             (var (and p (find-symbol (subseq table (+ split 2)) p))))
        (if (not (and var (boundp var)))
            (list (list table "" "the table itself is not there"))
            (loop for e in (symbol-value var)
                  for (pk nm) = (ecase entry
                                  (:package-name (list (first e) (second e)))
                                  (:car-name (list package (car e))))
                  for pkg = (find-package pk)
                  for s = (and pkg (find-symbol nm pkg))
                  unless (and s (kind-ok-p s kind))
                    collect (list pk nm (cond ((null pkg) "no such package")
                                              ((null s) "no such symbol")
                                              (t (format nil "not a ~(~a~)" kind))))))))))

(defun site-package (site)
  "The package a resolvable SITE asks in, after the load, or NIL."
  (let ((v (getf site :package)))
    (ecase (getf site :package-how)
      (:literal (find-package v))
      (:function (let ((p (ignore-errors (funcall v)))) (and (packagep p) p)))
      (:special (let ((p (and (boundp v) (symbol-value v)))) (and (packagep p) p))))))

(defun optional-entry (site name optional)
  "The *OPTIONAL-TARGETS* entry (of OPTIONAL) for SITE's NAME, or NIL."
  (let ((designator (let ((v (getf site :package)))
                      (if (symbolp v) (and v (symbol-name v)) v))))
    (find-if (lambda (e) (and (stringp designator) (string-equal (first e) designator)
                              (string= (second e) name)))
             optional)))

(defun system-loaded-p (name)
  "NAME, an ASDF system or an SBCL module, is loaded."
  (or (ignore-errors (asdf:component-loaded-p name))
      (and (member name *modules* :test #'string-equal) t)))

(defun resolve (site &key (optional *optional-targets*) (data *data-lookups*))
  "SITE (a CENSUS plist) after the load: (values STATUS DETAIL). Passing:
   :RESOLVED, :OPTIONAL-UNLOADED (its target's optional system is not
   loaded), :OTHER-HOME (a name SBCL moved inside the support window,
   absent from this home and present in the other its entry names),
   :CLASSED (data; DETAIL its class), :FILE-NOT-LOADED (no loaded
   system compiles its file), :NOT-READ-HERE (under a #+ / #- this image
   rejects). Failing: :PACKAGE-ABSENT, :SYMBOL-ABSENT, :WRONG-KIND,
   :UNCLASSIFIED (data no table classes), :TABLE-ENTRY-ABSENT (an entry of
   the declared name table its class names that does not resolve),
   :UNREADABLE."
  (let ((how (getf site :name-how)) (phow (getf site :package-how)))
    (cond
      ((eq how :unreadable) (values :unreadable (getf site :name)))
      ((getf site :skipped) (values :not-read-here nil))
      ((not (getf site :loaded)) (values :file-not-loaded nil))
      ((and (member how '(:literal :list :quoted)) (member phow '(:literal :function :special)))
       (let ((package (site-package site))
             (names (case how (:list (getf site :name)) (t (list (getf site :name))))))
         (dolist (name names (values :resolved nil))
           (let* ((symbol (cond ((eq how :quoted) (getf site :symbol))
                                (package (find-symbol name package))))
                  (failure (cond ((and (null package) (not (eq how :quoted))) :package-absent)
                                 ((null symbol) :symbol-absent)
                                 ((not (kind-ok-p symbol (getf site :kind))) :wrong-kind)))
                  (entry (and failure (optional-entry site name optional))))
             (cond ((null failure))
                   ;; a name SBCL moved inside the support window (internal record of 2026-12-08):
                   ;; absent here, present in the other home the entry names
                   ((and entry (consp (third entry)) (eq (first (third entry)) :home))
                    (let ((other (find-package (second (third entry)))))
                      (if (and other (find-symbol name other) (kind-ok-p (find-symbol name other) (getf site :kind)))
                          (return (values :other-home (format nil "~a in ~a here" name (second (third entry)))))
                          (return (values failure (format nil "~a in neither ~a nor ~a, wanted ~(~a~)"
                                                          name (getf site :package) (second (third entry))
                                                          (getf site :kind)))))))
                   ((and entry (not (system-loaded-p (third entry))))
                    (return (values :optional-unloaded (third entry))))
                   (t (return (values failure (format nil "~a in ~a, wanted ~(~a~)"
                                                      name (getf site :package) (getf site :kind))))))))))
      (t (multiple-value-bind (class reason source entry) (data-class site :data data)
           (declare (ignore reason source))
           (let ((bad (and entry (table-failures entry))))
             (cond ((null class) (values :unclassified nil))
                   (bad (values :table-entry-absent (format nil "~{~{~a ~a: ~a~}~^; ~}" bad)))
                   (t (values :classed class)))))))))

(defparameter +passing+
  '(:resolved :optional-unloaded :other-home :classed :file-not-loaded :not-read-here)
  "The RESOLVE statuses that pass.")

(defun report (&key (sites (census)) (stream *standard-output*))
  "One line per site: STATUS FILE:LINE FORM OPERATOR NAME-HOW NAME PACKAGE
   KIND SHAPE TEXT, tab-separated, sorted by file and line; then a count of
   each status. Returns the sites, each with :STATUS and :DETAIL added."
  (let ((rows (mapcar (lambda (s)
                        (multiple-value-bind (status detail) (resolve s)
                          (append (list :status status :detail detail) s)))
                      sites)))
    (dolist (r rows)
      (format stream "~(~a~)~@[ (~a)~]	~a:~d	~a	~a	~(~a~)	~a	~a	~(~a~)	~(~a~)	~a~%"
              (getf r :status) (getf r :detail) (getf r :file) (getf r :line) (getf r :form)
              (getf r :operator) (getf r :name-how)
              (let ((n (getf r :name))) (if (listp n) (format nil "~{~a~^,~}" n) n))
              (let ((p (getf r :package))) (if (symbolp p) (and p (symbol-name p)) p))
              (getf r :kind) (getf r :shape) (getf r :text)))
    (let ((counts '()))
      (dolist (r rows) (incf (getf counts (getf r :status) 0)))
      (format stream "~&TOTAL ~d sites:~{ ~(~a~) ~d~^,~}~%" (length rows) counts))
    rows))

(defun swallowing-p (n)
  "N is a guard that swallows an error whole: (ignore-errors …), or a
   handler-case with a clause (error () [nil]) — which the code DOM builds as
   a call named ERROR whose children are all the symbol NIL (the empty lambda
   list is NIL)."
  (or (and (string= (tag n) "call") (eq (node-sym n) 'ignore-errors))
      (and (string= (tag n) "handler-case")
           (some (lambda (clause)
                   (and (string= (tag clause) "call")
                        (equal (attr clause "name") "ERROR")
                        (kids clause)
                        (every (lambda (k) (and (string= (tag k) "symbol")
                                                (equal (attr k "name") "NIL")))
                               (kids clause))))
                 (rest (kids n))))))

(defun suite-labels-under (n)
  "The literal labels of every RUN-SUITE-FN call under N, in text order, and
   the text of each non-literal one."
  (let ((out '()))
    (labels ((walk (m)
               (when (and (string= (tag m) "call") (equal (attr m "name") "RUN-SUITE-FN"))
                 (let ((a (first (kids m))))
                   (push (if (and a (string= (tag a) "string")) (attr a "value") (list :derived (render a)))
                         out)))
               (mapc #'walk (kids m))))
      (walk n))
    (nreverse out)))

(defun gate-load-sites (&key (file "tools/verify-everything.lisp"))
  "RUN-ALL's own guarded loads (A3): every swallowing guard (SWALLOWING-P)
   in FILE's RUN-ALL that holds a LOAD, LOAD-WITHOUT-RELOAD or
   LOAD-SYSTEM, each (:LINE :GUARD :LOADS :LABELS :BLOCK): LOADS the text
   of what it loads, LABELS the RUN-SUITE-FN labels of the block the guard
   stands in (the nearest enclosing LET, WHEN or DOLIST that holds one) —
   the suites a failure of this load leaves unrun."
  (let* ((path (merge-pathnames file (project-root)))
         (text (file-string path))
         (dom (cd:file-to-dom path))
         (run-all (first (cd:code-query dom "//defun[@name = 'RUN-ALL']")))
         (out '())
         (*text* text))
    (labels ((loads (n)
               (let ((acc '()))
                 (labels ((walk (m)
                            (when (and (string= (tag m) "call")
                                       (member (attr m "name") '("LOAD" "LOAD-WITHOUT-RELOAD" "LOAD-SYSTEM" "QUICKLOAD")
                                               :test #'equal))
                              (push (render m) acc))
                            (mapc #'walk (kids m))))
                   (walk n))
                 (nreverse acc)))
             (block-of (n)
               (loop for a = (up n) then (up a)
                     while (and a (not (eq a run-all)))
                     when (and (member (tag a) '("let" "let-star" "when" "dolist" "progn") :test #'string=)
                               (suite-labels-under a))
                       return a))
             (walk (n)
               (if (and (swallowing-p n) (loads n))
                   (let ((b (block-of n)))
                     (push (list :line (1+ (count #\Newline text :end (node-start n)))
                                 :guard (if (string= (tag n) "handler-case") "handler-case" "ignore-errors")
                                 :loads (loads n)
                                 :labels (and b (suite-labels-under b)))
                           out))
                   (mapc #'walk (kids n)))))
      (when run-all (walk run-all)))
    (nreverse out)))

(defun run-all-labels (&key (file "tools/verify-everything.lisp"))
  "Every label RUN-ALL in FILE hands RUN-SUITE-FN: (values LITERALS
   DERIVED), the literal labels (sorted, once each) and the text of each
   label that is not a literal."
  (let* ((path (merge-pathnames file (project-root)))
         (dom (cd:file-to-dom path))
         (run-all (first (cd:code-query dom "//defun[@name = 'RUN-ALL']")))
         (found (and run-all (suite-labels-under run-all))))
    (values (sort (remove-duplicates (remove-if-not #'stringp found) :test #'string=) #'string<)
            (mapcar #'second (remove-if #'stringp found)))))

(defparameter +cells+
  '(("a present target resolves (control)"
     "(defun planted (x) (funcall (find-symbol \"EVALUATE-XPATH\" \"CL-XML-VOCABULARIES/EVAL\") x))"
     ((:resolved :function :bare)))
    ("a renamed target is red"
     "(defun planted (x) (funcall (find-symbol \"EVALUATE-XPATH-RENAMED\" \"CL-XML-VOCABULARIES/EVAL\") x))"
     ((:symbol-absent :function :bare)))
    ("a target in a system not loaded is red"
     "(defun planted () (funcall (find-symbol \"RUN\" \"PLANTED-SYSTEM-NOT-LOADED\")))"
     ((:package-absent :function :bare)))
    ("the same target declared optional, its system not loaded, is listed"
     "(defun planted () (funcall (find-symbol \"RUN\" \"PLANTED-SYSTEM-NOT-LOADED\")))"
     ((:optional-unloaded :function :bare))
     :optional (("PLANTED-SYSTEM-NOT-LOADED" "RUN" "planted-system-not-loaded" "planted")))
    ("a target declared optional whose system IS loaded is checked, and red when absent"
     "(defun planted () (funcall (find-symbol \"NO-SUCH-PLANTED\" \"CL-XML-VOCABULARIES/CODE-DOM\")))"
     ((:symbol-absent :function :bare))
     :optional (("CL-XML-VOCABULARIES/CODE-DOM" "NO-SUCH-PLANTED" "cl-xml-vocabularies/code-dom" "planted")))
    ("a guarded site whose target vanished is red, not its fallback taken"
     "(defun planted (b) (let ((p (find-symbol \"RESULT-BUILDER-P-GONE\" :cl-xml-vocabularies/xslt))) (if (and p (fboundp p)) (funcall p b) :fallback)))"
     ((:symbol-absent :function :guarded)))
    ("a variable called as a function is red"
     "(defun planted () (funcall (find-symbol \"*XPATH-1.0-COMPAT*\" \"CL-XML-VOCABULARIES/EVAL\")))"
     ((:wrong-kind :function :bare)))
    ("a variable read as one resolves, guarded by BOUNDP"
     "(defun planted () (let ((s (find-symbol \"*XPATH-1.0-COMPAT*\" \"CL-XML-VOCABULARIES/EVAL\"))) (and s (boundp s) (symbol-value s))))"
     ((:resolved :variable :guarded)))
    ("each name of a literal list a dolist walks is resolved"
     "(defun planted () (dolist (n '(\"EVALUATE-XPATH\" \"NO-SUCH-PLANTED\")) (funcall (find-symbol n \"CL-XML-VOCABULARIES/EVAL\"))))"
     ((:symbol-absent :function :bare)))
    ("each name of a literal list a mapped lambda walks is resolved"
     "(defun planted () (mapcar (lambda (n) (find-symbol n \"CL-XML-VOCABULARIES/EVAL\")) '(\"EVALUATE-XPATH\" \"NO-SUCH-PLANTED\")))"
     ((:symbol-absent :symbol :bare)))
    ("a quoted symbol's function, absent, is red"
     "(defun planted () (symbol-function 'cl-xml-vocabularies/eval::no-such-planted))"
     ((:symbol-absent :function :bare)))
    ("a literal intern called is red when nothing defines it; one used as a name is no lookup"
     "(defun planted (x) (eq x (intern \"KEY\" :keyword)) (funcall (intern \"NO-SUCH-PLANTED\" \"CL-XML-VOCABULARIES/EVAL\")))"
     ((:symbol-absent :function :bare)))
    ("a load-time lookup is its own shape"
     "(defun planted (x) (funcall (load-time-value (find-symbol \"EVALUATE-XPATH\" \"CL-XML-VOCABULARIES/EVAL\")) x))"
     ((:resolved :function :load-time-value)))
    ("a lookup the walker cannot see is red unclassed"
     "(defun planted (names) (mapcar #'find-symbol names))"
     ((:unclassified :symbol :passed)))
    ("a name built at run time is red unclassed"
     "(defun planted (n) (funcall (find-symbol (format nil \"X-~a\" n) \"CL-XML-VOCABULARIES/EVAL\")))"
     ((:unclassified :function :bare)))
    ("the same, classed in the data table, is listed"
     "(defun planted (n) (funcall (find-symbol (format nil \"X-~a\" n) \"CL-XML-VOCABULARIES/EVAL\")))"
     ((:classed :function :bare))
     :data (("planted.lisp" "planted" :name-to-function "planted"))))
  "The planted cells: (NAME TEXT EXPECTED &key OPTIONAL DATA), TEXT a file's
   source read in CL-USER, EXPECTED each of its sites' (STATUS KIND SHAPE)
   in order, OPTIONAL and DATA the declared tables RESOLVE is given.")

(defun cells (&key (stream *standard-output*))
  "Run +CELLS+: (values PASS FAIL), one each, a failing cell printed with
   what the walker and resolver answered."
  (let ((pass 0) (fail 0))
    (dolist (cell +cells+ (values pass fail))
      (destructuring-bind (name text expected &key optional data) cell
        (let* ((sites (census-text (concatenate 'string "(in-package #:cl-user)" (string #\Newline) text)))
               (got (mapcar (lambda (s)
                              (list (resolve s :optional optional :data data)
                                    (getf s :kind) (getf s :shape)))
                            sites)))
          (if (equal got expected)
              (incf pass)
              (progn (incf fail)
                     (format stream "~&  x  cell ~s~%     expected: ~s~%     got:      ~s~%" name expected got))))))))

(defun data-site-p (site)
  "SITE asks for a name or in a package that is data: no literal name in a
   literal (or called, or special) package, and readable."
  (not (or (eq (getf site :name-how) :unreadable)
           (and (member (getf site :name-how) '(:literal :list :quoted))
                (member (getf site :package-how) '(:literal :function :special))))))

(defun stale-entries (sites &key (optional *optional-targets*) (data *data-lookups*))
  "(values STALE-OPTIONAL STALE-DATA): the declared entries no site of SITES
   matches — an optional target no literal lookup names; a data entry whose
   file and form (or file, for \"*\") hold no lookup of data, its file
   loaded or not."
  (values
   (remove-if (lambda (e)
                (some (lambda (s)
                        (and (not (data-site-p s))
                             (some (lambda (n) (optional-entry s n (list e)))
                                   (let ((n (getf s :name))) (if (listp n) n (list n))))))
                      sites))
              optional)
   (remove-if (lambda (e)
                (some (lambda (s) (and (data-site-p s)
                                       (eq (data-entry s :data (list e)) e)))
                      sites))
              data)))

(defun check (&key load-systems (stream *standard-output*))
  "The gate's name-lookups-resolve: (values PASS FAIL). LOAD-SYSTEMS true
   (an evidence run, never the gate's call: loading them inside RUN-ALL
   reloaded loaded systems, XR1): first the gate's systems not loaded yet, in
   its order (LOAD-GATE-SYSTEMS), each that does not load a failure. Then
   one check per site —
   resolved, optional and unloaded, classed, or out of this image's reading
   (+PASSING+) — each failing one printed with its place and why; one per
   declared entry still matching a site; one per planted cell."
  (let* ((unloaded (and load-systems (load-gate-systems :stream stream)))
         (sites (census))
         (pass 0) (fail (length unloaded)) (counts '()))
    (dolist (s sites)
      (multiple-value-bind (status detail) (resolve s)
        (incf (getf counts status 0))
        (if (member status +passing+)
            (incf pass)
            (progn (incf fail)
                   (format stream "~&  x  ~a:~d ~a — ~(~a~)~@[ (~a)~]: ~a~%"
                           (getf s :file) (getf s :line) (getf s :form) status detail (getf s :text))))))
    (multiple-value-bind (stale-optional stale-data) (stale-entries sites)
      (dolist (e stale-optional)
        (incf fail)
        (format stream "~&  x  *optional-targets* entry matches no lookup (retire it): ~s~%" e))
      (dolist (e stale-data)
        (incf fail)
        (format stream "~&  x  *data-lookups* entry matches no lookup of data (retire it): ~s~%" e))
      (incf pass (- (+ (length *optional-targets*) (length *data-lookups*))
                    (+ (length stale-optional) (length stale-data)))))
    (multiple-value-bind (p f) (cells :stream stream)
      (incf pass p) (incf fail f))
    (format stream "~&  name-lookups: ~d sites —~{ ~(~a~) ~d~^,~}; ~d cells~%"
            (length sites) counts (length +cells+))
    (values pass fail)))

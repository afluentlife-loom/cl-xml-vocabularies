;;;; grammar-conflict-guard.lisp — a CEILING on the XPath grammar's
;;;; LALR conflicts.
;;;;
;;;; WHY THIS EXISTS. `src/parser/grammar.lisp` declares
;;;; `(:muffle-conflicts t)`, and it has to: XPath 2.0/3.1 is
;;;; genuinely ambiguous in the LALR sense (the same NCName is an
;;;; operator, an axis, a kind test and a name test depending on what
;;;; follows), so the grammar ships with conflicts that cl-yacc
;;;; resolves by its documented default — shift over reduce, and the
;;;; EARLIER production on reduce/reduce.
;;;;
;;;; The cost of that option is that it is total. Once conflicts are
;;;; muffled, a change that adds a NEW one is silent, and a new
;;;; reduce/reduce conflict silently deletes a production's reachable
;;;; language — which reads, downstream, as "that expression is a
;;;; parse error" with nothing pointing at the grammar. This guard is
;;;; the same instrument tools/perf-ratchet.lisp is for cost: the
;;;; number may fall and must never rise.
;;;;
;;;; MEASURED 2026-08-23, before the `?*` lexer change (item 4 of
;;;; docs/fuzz-findings-scope.md) touched the grammar:
;;;;
;;;;     16 shift-reduce, 175 reduce-reduce
;;;;
;;;; That is the ceiling below, and the reason it is recorded as two
;;;; numbers rather than one total: they fail differently. A
;;;; shift/reduce resolved by shift is usually the intended greedy
;;;; reading; a reduce/reduce resolved by production order is a
;;;; language change, and the pair moving in opposite directions
;;;; would net to zero in a single total.
;;;;
;;;; PER-TERMINAL, NOT JUST TOTALS. The totals are the ratchet; the
;;;; per-(kind, terminal) table is the diagnosis. Guard 26's lesson
;;;; (rung-4 review, 2026-08-23) applies exactly: a COUNT does not
;;;; move when one conflict is removed and another added, so the
;;;; guard reports a terminal that is NEW to the conflict set even
;;;; when the totals are unchanged.
;;;;
;;;; HOW IT MEASURES. cl-yacc signals its conflicts as WARNINGS at
;;;; parser-construction time, and `:muffle-conflicts t` muffles
;;;; them. So the guard reads the `define-parser` FORM out of the
;;;; source (it cannot ask the built parser — the constructed object
;;;; keeps only states/goto/action, no record of what was resolved),
;;;; rewrites the option to NIL, evaluates it under a handler that
;;;; counts, and throws the probe parser away. Reading the form is
;;;; also why this is a tools/ script and not a test: it needs the
;;;; source text, not the image's parser.
;;;;
;;;; TO RUN
;;;;
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;     --eval '(asdf:load-system :cl-xml-vocabularies/impl)' \
;;;;     --load tools/grammar-conflict-guard.lisp \
;;;;     --eval '(grammar-conflict-guard:report)'
;;;;
;;;; (grammar-conflict-guard:check)  => (values pass fail)  — the gate
;;;; (grammar-conflict-guard:report) => the per-terminal table

(unless (find-package "CL-XML-VOCABULARIES/PARSER")
  (asdf:load-system "cl-xml-vocabularies/impl"))

(defpackage #:grammar-conflict-guard
  (:use #:cl)
  (:nicknames #:gcg)
  (:export #:check #:report #:measure
           #:+shift-reduce-ceiling+ #:+reduce-reduce-ceiling+
           #:+known-conflict-terminals+))

(in-package #:grammar-conflict-guard)

;;; ===================================================================
;;; The ceilings
;;; ===================================================================

(defconstant +shift-reduce-ceiling+ 16
  "Measured 2026-08-23 on src/parser/grammar.lisp. May fall; must
   never rise without a decision recorded here.")

(defconstant +reduce-reduce-ceiling+ 175
  "Measured 2026-08-23. See +SHIFT-REDUCE-CEILING+.

   This number is large because XPath's grammar is: an NCName in
   operator position may be `div`, `mod`, `and`, `or`, `to`, `is`,
   `eq`… and the LALR machine cannot know which production to reduce
   by until it has seen the token after it. cl-yacc's earlier-
   production rule picks correctly for every case the conformance
   suites reach; the fixup lexer (make-xpath2-fixup-lexer) is what
   makes that true, by rewriting those NCNames to keywords BEFORE
   the parser sees them. A rise here means the fixup lexer stopped
   covering a case it used to.")

(defparameter +known-conflict-terminals+
  '(
    "REDUCE-REDUCE !="
    "REDUCE-REDUCE +"
    "REDUCE-REDUCE -"
    "REDUCE-REDUCE <"
    "REDUCE-REDUCE <<"
    "REDUCE-REDUCE <="
    "REDUCE-REDUCE ="
    "REDUCE-REDUCE >"
    "REDUCE-REDUCE >="
    "REDUCE-REDUCE >>"
    "REDUCE-REDUCE AND"
    "REDUCE-REDUCE COLON"
    "REDUCE-REDUCE COMMA"
    "REDUCE-REDUCE CONCAT-OP"
    "REDUCE-REDUCE DIV"
    "REDUCE-REDUCE ELSE"
    "REDUCE-REDUCE EQ"
    "REDUCE-REDUCE EXCEPT"
    "REDUCE-REDUCE GE"
    "REDUCE-REDUCE GT"
    "REDUCE-REDUCE IDIV"
    "REDUCE-REDUCE INSTANCE-OF"
    "REDUCE-REDUCE INTERSECT"
    "REDUCE-REDUCE IS"
    "REDUCE-REDUCE LE"
    "REDUCE-REDUCE LT"
    "REDUCE-REDUCE MOD"
    "REDUCE-REDUCE MULTIPLY"
    "REDUCE-REDUCE NE"
    "REDUCE-REDUCE OR"
    "REDUCE-REDUCE PIPE"
    "REDUCE-REDUCE RBRACE"
    "REDUCE-REDUCE RBRACKET"
    "REDUCE-REDUCE RETURN"
    "REDUCE-REDUCE RPAREN"
    "REDUCE-REDUCE SATISFIES"
    "REDUCE-REDUCE TO"
    "REDUCE-REDUCE UNION"
    "REDUCE-REDUCE YACC-EOF-SYMBOL"
    "REDUCE-REDUCE ARROW"
    ;; XPath 4.0's two operator terminals, `=!>' and `->' (2026-10-12,
    ;; mac-y Y4). Each can follow an operand, so each is one more lookahead
    ;; for the SAME two reduce-reduce conflicts every other
    ;; operand-following terminal in this list has (measured: 2 apiece, as
    ;; ARROW, BANG, CAST … have; the total 91 -> 95, ceiling 175). No new
    ;; conflict of their own: shift-reduce is unchanged at 16.
    "REDUCE-REDUCE MAPPING-ARROW"
    "REDUCE-REDUCE THIN-ARROW"
    ;; XPath 4.0's three node comparison terminals (2026-10-12, mac-z Z1),
    ;; `is-not', `precedes-or-is', `follows-or-is': operand-following
    ;; terminals like IS, << and >> beside them, so each is one more
    ;; lookahead for the same two reduce-reduce conflicts (measured: 2
    ;; apiece; the total 95 -> 101, ceiling 175; shift-reduce unchanged).
    ;; `precedes' and `follows' are lexed to << and >> and add nothing.
    "REDUCE-REDUCE IS-NOT"
    "REDUCE-REDUCE PRECEDES-OR-IS"
    "REDUCE-REDUCE FOLLOWS-OR-IS"
    ;; XPath 4.0's `otherwise' (2026-10-12, mac-z Z6): one more
    ;; operand-following terminal, the same two reduce-reduce conflicts
    ;; (measured below; shift-reduce unchanged).
    "REDUCE-REDUCE OTHERWISE"
    ;; XPath 4.0's `but with' (internal record of 2026-11-13, decision of 2026-11-09): one more
    ;; operand-following terminal, the same two reduce-reduce conflicts
    ;; (measured: 2; the total 103 -> 105, ceiling 175; shift-reduce
    ;; unchanged at 16).
    "REDUCE-REDUCE BUT-WITH"
    ;; XPath 4.0's `coerce as' (internal record of 2026-11-16, decision of 2026-11-16): the lexer's
    ;; :coerce, one more operand-following terminal, the same two
    ;; reduce-reduce conflicts (measured: 2; the total 105 -> 107, ceiling
    ;; 175; shift-reduce unchanged at 16).
    "REDUCE-REDUCE COERCE"
    "REDUCE-REDUCE BANG"
    "REDUCE-REDUCE CAST"
    "REDUCE-REDUCE CASTABLE"
    "REDUCE-REDUCE LBRACE"
    "REDUCE-REDUCE QUESTION"
    "REDUCE-REDUCE STAR"
    "REDUCE-REDUCE TREAT"
    "REDUCE-REDUCE /"
    "REDUCE-REDUCE //"
    "REDUCE-REDUCE LBRACKET"
    "SHIFT-REDUCE +"
    "SHIFT-REDUCE AND"
    "SHIFT-REDUCE DIV"
    "SHIFT-REDUCE EQ"
    "SHIFT-REDUCE GE"
    "SHIFT-REDUCE GT"
    "SHIFT-REDUCE IS"
    "SHIFT-REDUCE LE"
    "SHIFT-REDUCE LT"
    "SHIFT-REDUCE MOD"
    "SHIFT-REDUCE MULTIPLY"
    "SHIFT-REDUCE NE"
    "SHIFT-REDUCE OR"
    "SHIFT-REDUCE QUESTION"
    "SHIFT-REDUCE STAR"
    "SHIFT-REDUCE TO"
    )
  "The 66 (kind, terminal) pairs the grammar conflicted on at the
   2026-08-23 ceiling measurement, as \"KIND TERMINAL\" strings.

   STRINGS, not conses of symbols, for one reason worth stating: one
   of these terminals is YACC::YACC-EOF-SYMBOL, an internal symbol of
   another package, and a literal reference to it would make this
   guard fail to READ if cl-yacc ever renamed it — a guard that
   cannot load is worse than one that reports a drift.

   GENERATED BY THIS FILE'S OWN MEASURE, never hand-written. The
   rung-4 review (Guard 26, 2026-08-23) paid for that rule: a table
   built by a twin of the scanner disagreed with the scanner on one
   rule and produced five phantom entries. The first draft of THIS
   list was hand-guessed and wrong in 46 of 66 places, which the
   guard reported as 46 new terminals on its first run — the
   instrument catching its own author.")

;;; ===================================================================
;;; Measuring
;;; ===================================================================

(defun %grammar-form ()
  "The `yacc:define-parser` form out of src/parser/grammar.lisp,
   read in the parser's own package so its symbols intern where the
   grammar expects them."
  (let ((path (merge-pathnames "src/parser/grammar.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
    (with-open-file (in path :external-format :utf-8)
      (let ((*package* (find-package "CL-XML-VOCABULARIES/PARSER"))
            (*read-eval* nil))
        (loop for form = (read in nil :eof)
              until (eq form :eof)
              when (and (consp form)
                        (eq (car form) (find-symbol "DEFINE-PARSER" "YACC")))
                return form)))))

(defun %terminal-key (kind-and-terminal)
  "\"KIND TERMINAL\" — the shape +KNOWN-CONFLICT-TERMINALS+ stores."
  (format nil "~A ~A" (car kind-and-terminal) (cdr kind-and-terminal)))

(defun %sorted-rows (table)
  "TABLE's entries as ((kind . terminal) . count), busiest first."
  (let ((rows '()))
    (maphash (lambda (k v) (push (cons k v) rows)) table)
    (sort rows (lambda (a b)
                 (or (> (cdr a) (cdr b))
                     (and (= (cdr a) (cdr b))
                          (string< (princ-to-string (car a))
                                   (princ-to-string (car b)))))))))

(defun %probe-parser-symbol ()
  (intern "*GRAMMAR-CONFLICT-PROBE-PARSER*" "CL-XML-VOCABULARIES/PARSER"))

(defun %unmuffled (form)
  "FORM with :MUFFLE-CONFLICTS turned off and the parser renamed, so
   the probe cannot clobber the parser the image is actually using."
  (let* ((form (copy-tree form))
         (option (find-if (lambda (x) (and (consp x) (eq (car x) :muffle-conflicts)))
                          form)))
    (unless option
      (error "grammar-conflict-guard: no :MUFFLE-CONFLICTS option — the ~
              grammar's shape changed; re-read this guard"))
    (setf (second option) nil)
    (setf (second form) (%probe-parser-symbol))
    form))

(defun measure ()
  "Build a throwaway copy of the grammar with conflicts UNMUFFLED.
   Returns (values shift-reduce reduce-reduce terminals), where
   TERMINALS is a list of ((kind . terminal) . count)."
  (let ((form (%grammar-form))
        (shift-reduce 0)
        (reduce-reduce 0)
        (table (make-hash-table :test 'equal))
        (summary (find-symbol "CONFLICT-SUMMARY-WARNING" "YACC"))
        (individual (find-symbol "CONFLICT-WARNING" "YACC")))
    (unless form
      (error "grammar-conflict-guard: no DEFINE-PARSER form in grammar.lisp"))
    (flet ((note (w)
             (cond
               ((and summary (typep w summary))
                (setf shift-reduce
                      (funcall (find-symbol "CONFLICT-SUMMARY-WARNING-SHIFT-REDUCE" "YACC") w)
                      reduce-reduce
                      (funcall (find-symbol "CONFLICT-SUMMARY-WARNING-REDUCE-REDUCE" "YACC") w)))
               ((and individual (typep w individual))
                (let ((key (cons (funcall (find-symbol "CONFLICT-WARNING-KIND" "YACC") w)
                                 (funcall (find-symbol "CONFLICT-WARNING-TERMINAL" "YACC") w))))
                  (incf (gethash key table 0)))))))
      (handler-bind ((warning (lambda (w) (note w) (muffle-warning w))))
        (let ((*package* (find-package "CL-XML-VOCABULARIES/PARSER")))
          (eval (%unmuffled form)))))
    ;; Drop the probe parser: it is a large object and nothing reads it.
    (let ((sym (%probe-parser-symbol)))
      (when (boundp sym) (makunbound sym)))
    (values shift-reduce reduce-reduce (%sorted-rows table))))

;;; ===================================================================
;;; The gate
;;; ===================================================================

(defun check (&key verbose)
  "Returns (values pass fail). Three checks:
     1. shift-reduce <= ceiling
     2. reduce-reduce <= ceiling
     3. no conflict terminal outside +KNOWN-CONFLICT-TERMINALS+

   Check 3 is the one that catches a change which trades one conflict
   for another — the totals do not move and the language still
   changed."
  (multiple-value-bind (shift-reduce reduce-reduce terminals) (measure)
    (let* ((new (remove-if (lambda (row)
                             (member (%terminal-key (car row))
                                     +known-conflict-terminals+
                                     :test #'string=))
                           terminals))
           (results
             (list (list "shift-reduce within ceiling"
                         (<= shift-reduce +shift-reduce-ceiling+)
                         (format nil "~D (ceiling ~D)" shift-reduce +shift-reduce-ceiling+))
                   (list "reduce-reduce within ceiling"
                         (<= reduce-reduce +reduce-reduce-ceiling+)
                         (format nil "~D (ceiling ~D)" reduce-reduce +reduce-reduce-ceiling+))
                   (list "no conflict on an unlisted terminal"
                         (null new)
                         (if new
                             (format nil "~D NEW: ~{~A~^, ~}"
                                     (length new)
                                     (mapcar (lambda (r) (%terminal-key (car r))) new))
                             "none"))))
           (pass (count t results :key #'second))
           (fail (- (length results) pass)))
      (when verbose
        (format t "~&~%  ---- grammar conflict guard ----~%")
        (dolist (r results)
          (format t "  ~:[FAIL~;ok  ~] ~A: ~A~%" (second r) (first r) (third r)))
        (when (and (plusp fail) terminals)
          (format t "  full table:~%")
          (dolist (row terminals)
            (format t "    ~24S ~D~%" (car row) (cdr row)))))
      (values pass fail))))

(defun report ()
  "The per-terminal table, for reading rather than gating."
  (multiple-value-bind (shift-reduce reduce-reduce terminals) (measure)
    (format t "~&~%  ---- XPath grammar conflicts (muffle off) ----~%")
    (format t "  shift-reduce ~D (ceiling ~D)~%  reduce-reduce ~D (ceiling ~D)~%~%"
            shift-reduce +shift-reduce-ceiling+
            reduce-reduce +reduce-reduce-ceiling+)
    (dolist (row terminals)
      (format t "    ~16S ~14S ~D~%" (car (car row)) (cdr (car row)) (cdr row)))
    (values shift-reduce reduce-reduce)))

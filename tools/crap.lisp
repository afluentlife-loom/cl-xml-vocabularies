;;;; crap.lisp — which functions are both branchy and untested.
;;;;
;;;;   CRAP(f) = CC(f)^2 * (1 - cov(f))^3 + CC(f)
;;;;
;;;; The Change Risk Anti-Patterns score (Csallner & Smaragdakis, via
;;;; getotterwise.com's explainer). A function with CC 10 costs 110 at
;;;; zero coverage, 22.5 at half, and 10 when fully covered: the cube
;;;; means coverage only stops hurting when it is nearly complete, and
;;;; the square means complexity hurts even when it is.
;;;;
;;;; WHY IT EXISTS. This project has three ratchets and a linter, and
;;;; none of them answers "which function would hurt most to change":
;;;; the gate says whether the engine is RIGHT, perf-ratchet says
;;;; whether it got SLOWER, depth-lint says how many environments a
;;;; line closes at once, select-tests says which conformance sets a
;;;; change can REACH by name — not whether those sets execute a line
;;;; of it. CRAP is the product of the two things nothing here has
;;;; measured: a per-function branch count and a per-function coverage
;;;; figure. Scope, with every number measured before a line was
;;;; written: docs/crap-metric-scope.md.
;;;;
;;;; TWO HALVES THAT RUN APART.
;;;;
;;;;   (crap:cc-report)  — complexity only. NO DEPENDENCIES AT ALL:
;;;;     this file loads into a bare SBCL and reads source with the CL
;;;;     reader, so it works when the engine will not build. Every
;;;;     loaded file in ~200 ms; a bare SBCL reads a file only up to
;;;;     its first package-qualified symbol from an unloaded package
;;;;     (129 of 229 stop early, honestly), so the full table wants an
;;;;     image with the engine loaded — the MCP image, or the
;;;;     collect-coverage run, which reads there anyway.
;;;;
;;;;   (crap:collect-coverage) — cold, instrumented, expensive. Loads
;;;;     the engine under sb-cover's policy, runs a workload, and
;;;;     writes ONE artifact holding both halves.
;;;;
;;;;   (crap:report :from "crap-data.sexp") — joins them and scores.
;;;;
;;;; THE HAZARD THIS FILE IS BUILT AROUND. sb-cover attributes every
;;;; record to a source path whose LAST element is the top-level-form
;;;; index — so per-function coverage is a filter, with no line maps
;;;; involved. That is the whole trick, and it is only sound if this
;;;; file's idea of "top-level form 7" is the compiler's. It is not
;;;; free: code-dom's reader, which the scoping prototype used, skips
;;;; a line and resyncs on a read error and drops top-level NILs, and
;;;; both DRIFT the index — silently joining a function to its
;;;; neighbour's coverage, which looks exactly like a real number.
;;;; So, in order:
;;;;
;;;;   1. The reader here NEVER resyncs. On a read error it stops, and
;;;;      the file is :PARTIAL from that index on. A prefix is
;;;;      trustworthy because the reader consumed exactly those forms;
;;;;      anything after a failed read is not, and is not offered.
;;;;   2. Every definition the running image can find is checked
;;;;      against SB-INTROSPECT:DEFINITION-SOURCE-FORM-PATH — the
;;;;      compiler's OWN record of which top-level form defined it.
;;;;      One mismatch marks the whole file :UNJOINABLE and it is
;;;;      never scored. (This is stronger than the scope predicted:
;;;;      the check is per-function, not per-file counts.)
;;;;   3. A file with no coverage records at all is :NOT-LOADED, not
;;;;      0% covered. 52 of 229 files under src/ are not in
;;;;      cl-xml-vocabularies/impl; scoring them as untested would put
;;;;      every function in them at the top of the table for the
;;;;      wrong reason.
;;;;
;;;; REPORT, NOT GATE. Ratcheting a number nobody has read yet is
;;;; Deming's funnel — the same argument that keeps spec-prose's
;;;; audit-codes a report. Stage 3 (a ceiling on the COUNT of
;;;; functions in the 60+ band) waits until the first table has been
;;;; read by a person.
;;;;
;;;; Run:
;;;;   sbcl --non-interactive --load tools/crap.lisp \
;;;;        --eval '(crap:cc-report)'
;;;;   sbcl --dynamic-space-size 4096 --non-interactive \
;;;;        --load ~/quicklisp/setup.lisp --load tools/crap.lisp \
;;;;        --eval '(crap:collect-coverage :workload :gate)'
;;;;   sbcl --non-interactive --load tools/crap.lisp \
;;;;        --eval '(crap:report)'

;;;; "No dependencies" means no PROJECT dependencies and no Quicklisp.
;;;; These three are SBCL contribs, present in any bare SBCL, and they
;;;; must be required at READ time because this file names symbols in
;;;; their packages.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :asdf)
  (require :sb-cover)
  (require :sb-introspect))

(defpackage #:crap
  (:use #:cl)
  (:export #:cc-report #:history-report #:history-rows #:collect-coverage #:report
           #:clause-churn #:clause-churn-data #:clause-regions #:clause-co-change #:clause-churn-rollup #:*region-min-tokens*
           #:cc-of-form #:read-tlfs #:file-defs #:project-root #:*root*
           #:*count-and-or* #:*one-branch-forms* #:*loop-forms*
           #:*case-forms* #:*clause-forms* #:*loop-decision-keywords*
           #:*loop-driver-keywords* #:*project-function-definers*
           #:*zero-cost-forms* #:*default-artifact*
           #:crap-score #:band #:self-test #:*self-test-cases*
           #:cc-ratchet #:risk-ratchet #:emit-cc-ceilings #:emit-risk-ledger
           #:*cc-ceilings* #:*risk-ledger* #:*cc-threshold*
           #:*cc-ledger-provenance* #:*risk-ledger-provenance* #:load-ledgers))

(in-package #:crap)

;; Part 6 (collect-coverage) calls into parts 7 and 8, which are
;; defined after it. Loading this file as SOURCE compiles each form on
;; its own and warns on every such call; compile-file sees the whole
;; unit and does not — so the warning appears in the gate and the MCP
;; image, and not in the compile check. Each name here has been
;; reported by one or the other at some point; the list is the fix.
(declaim (ftype function report risk-ratchet join read-artifact))

;;; The ledgers and their keys are defined up here, ahead of every
;;; part that reads them: JOIN (part 7) keys the scored rows, and the
;;; ratchets (part 8) hold the data. See part 8 for what they mean.

(defvar *cc-ceilings* '()
  "Every definition above *CC-THRESHOLD*, as (\"file NAME\" . CC).
   LOADED FROM tools/crap-cc-ledger.lisp, which (crap:emit-cc-ceilings
   :write t) generates. Never hand-typed: the first two ledgers were
   pasted into this file and both pastes broke the read — a
   search-and-replace that ate the closing parens, then one that
   fused the list into the docstring.

   A ceiling, not a record: the number is what that function's
   complexity WAS when last accepted, and CC-RATCHET fails if it grows.
   A function absent from this list that is above the threshold is a
   NEW arrival and also fails — entering the band is the anti-pattern
   the metric is named for. When a function improves the suite says
   TIGHTEN and the entry is lowered; when it drops below the threshold
   the entry is removed.

   Generate it where the gate runs: after a full RUN-ALL, which loads
   more of src/ than any single system does. The first ledger was
   made with only /impl loaded (209 files readable) and the gate
   promptly found two functions over the threshold in
   src/xpath-stream/xpath-stream.lisp, a file the streamability suite
   loads and impl does not. Neither was a regression; both had been
   there all along, unseen.")

(defvar *cc-ledger-provenance* '()
  "Plist written beside the ledger: :measured :commit :files-read
   :files-total :threshold. Printed by the ratchet so a stale ledger
   is visible as a date, not discovered as a surprise.")

(defvar *risk-ledger* '()
  "The \"split it or test it\" list: definitions with CC above
   *CC-THRESHOLD* AND branch coverage below 50% under the gate, as
   (\"file NAME\" . CC). LOADED FROM tools/crap-risk-ledger.lisp, which
   (crap:emit-risk-ledger :write t) generates.

   This is the CRAP half of the ratchet, and it cannot live in the
   gate — see the head of PART 8. It is checked at the end of
   COLLECT-COVERAGE, where the coverage that defines it exists, and
   ONLY when the artifact's workload is the one the ledger was
   measured under: a narrower workload would show every entry as a
   new arrival, a wider one would show entries as gone, and neither
   is information about the code.")

(defvar *risk-ledger-provenance* '()
  "Plist written beside the ledger: :measured :commit :workload
   :files-scored :definitions-scored.")

(defun ledger-key (def)
  "Identity of a definition for the ledgers: file plus display name,
   plus an ordinal when that pair is not unique in the file. The file
   is needed because names repeat across files; the display name
   carries a method's qualifiers and specializers, so ten methods on
   one generic stay ten rows; and the ordinal exists because the
   review measured THREE collisions the pair alone does not separate —
   a defun and its define-compiler-macro (xsl-element-p, read-typed),
   and four define-validation-rule forms for one code (XTSE0010). A
   shared key would let one function's ceiling silently cover
   another's. Keys are assigned in file order by ASSIGN-LEDGER-KEYS;
   the first occurrence keeps the plain key, so no existing ledger
   entry changed."
  (or (getf def :key)
      (format nil "~A ~A" (getf def :file) (getf def :name))))

(defun assign-ledger-keys (defs)
  "Give every def in DEFS (one file, in file order) a :KEY, suffixing
   #2, #3 ... to repeats of the same file+name."
  (let ((seen (make-hash-table :test 'equal)))
    (mapcar (lambda (d)
              (let* ((base (format nil "~A ~A" (getf d :file) (getf d :name)))
                     (n (incf (gethash base seen 0))))
                (list* :key (if (= n 1) base (format nil "~A#~D" base n)) d)))
            defs)))


;;; ===================================================================
;;; Where things are
;;; ===================================================================

(defparameter *root*
  ;; Captured at READ time (#.), not load time and not call time.
  ;; Call time: *load-truename* is NIL by then, and the fallback to
  ;; the working directory silently walked one level ABOVE the
  ;; repository, which read as "no definitions found" rather than as
  ;; an error. Load time: a fasl loaded out of an ASDF cache has the
  ;; CACHE as its truename, and the root would be computed from that.
  ;; #. bakes the source file's own location into the compiled code.
  (let ((here #.(or *compile-file-truename* *load-truename*)))
    (if here
        (make-pathname :directory (butlast (pathname-directory here))
                       :name nil :type nil :defaults here)
        *default-pathname-defaults*))
  "Repository root, derived from this file's own location at load time.")

(defun project-root ()
  "The repository root. Setf *ROOT* to point the tool elsewhere."
  *root*)

(defparameter *default-artifact* "crap-data.sexp"
  "Default name for the collect-coverage artifact, relative to the root.")

(defun artifact-path (name)
  (merge-pathnames (or name *default-artifact*) (project-root)))

(defun relative-name (path)
  (let ((root (namestring (project-root)))
        (full (namestring path)))
    (if (and (>= (length full) (length root))
             (string= root full :end2 (length root)))
        (subseq full (length root))
        full)))

;;; ===================================================================
;;; PART 1 — cyclomatic complexity over the form as WRITTEN
;;; ===================================================================
;;;
;;; CRAP is a change-risk score and the thing a person changes is the
;;; source form, not its macroexpansion, so every rule below reads the
;;; form as written. The compiler's post-optimisation branch count is
;;; kept as a CROSS-CHECK (part 4) rather than as the number: measured
;;; during scoping, it agreed with the source count on one probe
;;; function and under-counted the next by half, because constant
;;; folding had removed two branches a reader still has to read.

(defparameter *one-branch-forms*
  '("IF" "WHEN" "UNLESS" "IGNORE-ERRORS"
    ;; anaphoric/binding conditionals, none of which src/ uses today —
    ;; here so that adopting one does not silently under-count.
    "AIF" "AWHEN" "AUNLESS" "IF-LET" "WHEN-LET" "WHEN-LET*" "IF-LET*")
  "One predicate each: +1.")

(defparameter *loop-forms*
  '("DO" "DO*" "DOLIST" "DOTIMES" "DO-SYMBOLS" "DO-EXTERNAL-SYMBOLS"
    "DO-ALL-SYMBOLS" "DO-HASH" "MAPHASH-KEYS")
  "An iteration: +1 for the loop-back edge.")

(defparameter *case-forms*
  '("CASE" "ECASE" "CCASE" "TYPECASE" "ETYPECASE" "CTYPECASE"
    "STRING-CASE" "SWITCH")
  "+1 per clause that is not the T/OTHERWISE fall-through. The clause
   KEYS are data and are not descended into — (case x ((and or) ...))
   must not read as a two-armed AND.")

(defparameter *clause-forms*
  '("HANDLER-CASE" "RESTART-CASE")
  "+1 per clause, as Java's cyclomatic complexity counts a CATCH. The
   first subform is the protected form and is descended into; each
   clause's type specifier / lambda list is not.")

(defparameter *loop-driver-keywords*
  '("FOR" "AS" "REPEAT" "WHILE" "UNTIL")
  "Extended-LOOP clauses that each carry a TERMINATION TEST: FOR/AS
   (the implicit endp or bound), REPEAT (the count), WHILE/UNTIL (the
   stated predicate). A loop's iteration costs MAX(1, #drivers): a
   bare (loop ...) with no test still has its back edge and costs 1,
   as Java counts `while (true)`; (loop while (p) ...) costs 1, not
   2, because the iteration IS the predicate. The first cut counted
   the loop AND its WHILE, which scored a plain while-loop 3 against
   the 2 every other CC tool gives it.")

(defparameter *loop-decision-keywords*
  '("WHEN" "IF" "UNLESS" "ALWAYS" "NEVER" "THEREIS")
  "Extended-LOOP clauses that are a predicate ON TOP of the iteration:
   +1 each. Counted only at the loop's OWN clause level — a nested
   loop's keywords sit inside a cons and are counted against the
   nested loop instead.")

(defparameter *zero-cost-forms*
  '("MAPCAR" "MAPC" "MAPCAN" "MAPHASH" "REDUCE" "SOME" "EVERY" "NOTANY"
    "FIND-IF" "POSITION-IF" "REMOVE-IF" "REMOVE-IF-NOT" "COUNT-IF"
    "SORT" "STABLE-SORT" "ASSERT" "CHECK-TYPE")
  "Calls, not branches. The branch lives in the callee, or in the
   lambda passed to them — which IS counted, because a nested LAMBDA
   is counted into the definition that encloses it. ASSERT and
   CHECK-TYPE follow Java CC, which does not count `assert` either.")

(defvar *count-and-or* t
  "Count (AND a b c) and (OR a b c) as n-1 decision points.

   THE ONE POLICY KNOB THAT MOVES THE PICTURE, measured over src/:
   ON  — mean CC 4.38, 57 functions over 20, 262 over 10
   OFF — mean CC 3.60, 35 functions over 20, 177 over 10
   (scaffold-scan is 305 with, 245 without.)

   Default ON: short-circuit evaluation is a branch, most CC tools
   count && and ||, and with 1,590 uses of AND and 843 of OR this is
   how the codebase writes most of its predicates. Turning it off
   hides them. Both columns appear in the report.")

(declaim (inline name=))
(defun name= (thing string)
  "Compare by SYMBOL-NAME, deliberately package-blind: a file read in
   a package with local nicknames, or one that shadows a CL symbol,
   still gets its conditionals counted."
  (and (symbolp thing) thing (string= (symbol-name thing) string)))

(defun name-in (thing names)
  (and (symbolp thing) thing (member (symbol-name thing) names :test #'string=)))

(defun proper-elements (list)
  "Elements of LIST, stopping at a dotted tail. Source contains dotted
   pairs as data ((a . b) in alists), and MAPping over them errors."
  (loop for tail = list then (cdr tail)
        while (consp tail)
        collect (car tail)))

(declaim (ftype (function (t) unsigned-byte) decisions)
         (ftype (function (list) unsigned-byte) descend))

(defun otherwise-clause-p (clause)
  (and (consp clause) (name-in (car clause) '("T" "OTHERWISE"))))

(defun decisions (form)
  "Decision points in FORM and everything below it, NOT counting the
   base 1. See the rule tables above for what counts and why."
  (if (atom form)
      0
      (let ((head (car form))
            (args (proper-elements (cdr form))))
        (cond
          ;; Quoted data is not code. #'foo is (function foo) and is
          ;; descended into, because #'(lambda ...) must be.
          ((name= head "QUOTE") 0)

          ;; TYPE SPECIFIERS ARE NOT CODE. (declare (type (or null
          ;; string) x)), (the (or a b) v), (check-type x (or a b)) all
          ;; contain an OR that is a type union, not a branch. Measured
          ;; absent in src/ today (0 sites), pinned anyway: the rule
          ;; table is the metric, and this is the cheapest wrong answer
          ;; it could give.
          ((name-in head '("DECLARE" "DECLAIM" "PROCLAIM")) 0)
          ((name= head "THE") (descend (rest args)))
          ((name= head "CHECK-TYPE") (descend (list (first args))))

          ((name-in head *zero-cost-forms*) (descend args))

          ((name-in head *one-branch-forms*) (+ 1 (descend args)))

          ((name-in head *loop-forms*) (+ 1 (descend args)))

          ((name= head "COND")
           (+ (count-if-not #'otherwise-clause-p (remove-if-not #'consp args))
              (descend args)))

          ((name-in head *case-forms*)
           ;; args = (keyform clause...). Descend into the keyform and
           ;; each clause BODY; never into the keys.
           (+ (count-if-not #'otherwise-clause-p
                            (remove-if-not #'consp (rest args)))
              (descend (list (first args)))
              (loop for clause in (rest args)
                    when (consp clause)
                      sum (descend (proper-elements (cdr clause))))))

          ((name-in head *clause-forms*)
           ;; args = (protected-form clause...). A clause is
           ;; (typespec (var) body...) or (name lambda-list body...);
           ;; only the body is code.
           (+ (count-if #'consp (rest args))
              (descend (list (first args)))
              (loop for clause in (rest args)
                    when (consp clause)
                      sum (descend (proper-elements (cddr clause))))))

          ((name= head "LOOP")
           (+ (max 1 (count-if (lambda (x) (name-in x *loop-driver-keywords*)) args))
              (count-if (lambda (x) (name-in x *loop-decision-keywords*)) args)
              (descend args)))

          ((and *count-and-or* (name-in head '("AND" "OR")))
           (+ (max 0 (1- (length args))) (descend args)))

          ;; Everything else — a call, a binding form, a definer, a
          ;; literal list — contributes nothing itself. A nested
          ;; LAMBDA/FLET/LABELS body is reached here and counted into
          ;; the enclosing definition, which is right: the reader
          ;; changes it together with the function it lives in.
          ;;
          ;; THE CAR IS ONLY SKIPPABLE WHEN IT IS AN OPERATOR. When the
          ;; head is itself a cons the form is a LIST of forms — a LET
          ;; binding pair, a COND clause, a lambda list — and descending
          ;; into the cdr alone drops it. Found by the self-test:
          ;; (let ((a (and p q))) a) counted 1 instead of 2, which means
          ;; every AND/OR/IF inside a binding value or a COND test list
          ;; was invisible.
          (t (if (symbolp head)
                 (descend args)
                 (descend (proper-elements form))))))))

(defun descend (forms)
  (loop for f in forms sum (decisions f)))

(defun cc-of-form (form &key (count-and-or *count-and-or*))
  "Cyclomatic complexity of FORM: 1 + its decision points."
  (let ((*count-and-or* count-and-or))
    (1+ (decisions form))))

;;; ===================================================================
;;; PART 2 — reading top-level forms at the compiler's own indices
;;; ===================================================================

(defun skip-to-form-start (string pos)
  "Advance POS past whitespace, ; comments and #| |# comments, so the
   recorded position is the form's first character and its line number
   is the one a person would click."
  (let ((n (length string)))
    (loop
      (cond ((>= pos n) (return pos))
            ((member (char string pos) '(#\Space #\Tab #\Newline #\Return #\Page))
             (incf pos))
            ((char= (char string pos) #\;)
             (let ((nl (position #\Newline string :start pos)))
               (if nl (setf pos (1+ nl)) (return n))))
            ((and (char= (char string pos) #\#)
                  (< (1+ pos) n)
                  (char= (char string (1+ pos)) #\|))
             (let ((end (search "|#" string :start2 (+ pos 2))))
               (if end (setf pos (+ end 2)) (return n))))
            (t (return pos))))))

(defun line-of (string pos)
  (1+ (count #\Newline string :end (min pos (length string)))))

(defun read-tlfs (path)
  "Read PATH and return (values TLFS STATUS TEXT).

   TLFS is a list of (INDEX FORM CHAR-POS), one per top-level form, at
   the index the FILE COMPILER gives it — every form counts, including
   IN-PACKAGE, DEFPACKAGE and a bare NIL, because sb-cover's source
   paths are keyed on exactly that number.

   STATUS is :OK, or (:PARTIAL :AT n :WHY string) when a read failed.
   THE READER NEVER RESYNCS. Skipping a line to recover, which is what
   code-dom's reader does, shifts every later index by one and joins
   each function to a neighbour's coverage. A short honest prefix
   beats a long wrong list."
  (let* ((text (with-open-file (in path :direction :input
                                        :external-format :utf-8)
                 (let ((s (make-string (file-length in))))
                   (subseq s 0 (read-sequence s in)))))
         (eof '#:eof)
         (*package* *package*)
         (tlfs '())
         (status :ok))
    (with-input-from-string (in text)
      (loop for index from 0
            for start = (skip-to-form-start text (file-position in))
            for form = (handler-case (read in nil eof)
                         (error (e)
                           (setf status
                                 (list :partial :at index
                                       :why (princ-to-string e)))
                           eof))
            until (eq form eof)
            do (push (list index form start) tlfs)
               ;; Track IN-PACKAGE so that symbols in later forms are
               ;; read into the file's own package — this is what makes
               ;; the sb-introspect check in part 4 able to find them.
               (when (and (consp form) (name= (car form) "IN-PACKAGE"))
                 (let ((pkg (find-package (second form))))
                   (when pkg (setf *package* pkg))))))
    (values (nreverse tlfs) status text)))

;;; ===================================================================
;;; PART 3 — which top-level forms are definitions, and their names
;;; ===================================================================

(defparameter *function-definers*
  '("DEFUN" "DEFMETHOD" "DEFMACRO" "DEFGENERIC" "DEFINE-COMPILER-MACRO"
    "DEFINE-METHOD-COMBINATION" "DEFINE-SETF-EXPANDER" "DEFTRANSFORM")
  "Forms whose complexity is a function's complexity. Everything else
   beginning with DEF is scored too, but tagged :OTHER, so a
   defparameter holding a big table does not crowd the table of
   functions. A DEFMETHOD gets its own row: one method, one number —
   the generic's dispatch is not this method's complexity.")

(defparameter *project-function-definers*
  '("DEFINE-XQX" "DEFINE-VALIDATION-RULE")
  "This project's own definers whose &BODY is a function body, so
   their complexity is a function's complexity and belongs in the
   function table. Found by the review: 53 define-xqx and 12
   define-validation-rule forms sat under :OTHER, outside the default
   report, with nothing saying so. The report now prints the :OTHER
   histogram so the next such definer is a visible line, not a silent
   omission. A definer belongs here when its macro takes &BODY and
   wraps it in a LAMBDA or DEFUN — read the defmacro, do not guess.")

(defun definer-kind (form)
  (when (and (consp form) (symbolp (car form)) (car form) (cdr form))
    (let ((n (symbol-name (car form))))
      (cond ((member n *function-definers* :test #'string=) :function)
            ((member n *project-function-definers* :test #'string=) :function)
            ((and (> (length n) 3) (string= "DEF" n :end2 3)) :other)
            (t nil)))))

(defun method-specializers (form)
  "The specializer list of a DEFMETHOD, as a display string, so that
   ten methods on one generic in one file are ten distinguishable rows."
  (let* ((rest (cddr form))
         (lambda-list (find-if #'listp rest)))
    (when lambda-list
      (let ((specs (loop for p in (proper-elements lambda-list)
                         until (and (symbolp p) p
                                    (char= #\& (char (symbol-name p) 0)))
                         collect (cond ((consp p)
                                        (let ((s (second p)))
                                          (if (consp s)
                                              (format nil "~(~A ~A~)" (first s) (second s))
                                              (format nil "~(~A~)" s))))
                                       (t "t")))))
        (when specs (format nil "(~{~A~^ ~})" specs))))))

(defun def-display-name (form)
  (let* ((raw (second form))
         (base (cond ((symbolp raw) (and raw (symbol-name raw)))
                     ((and (consp raw) (symbolp (car raw)))
                      (format nil "(~{~A~^ ~})" (proper-elements raw)))
                     (t (princ-to-string raw)))))
    (if (name= (car form) "DEFMETHOD")
        (let ((quals (loop for x in (proper-elements (cddr form))
                           until (listp x) collect x))
              (specs (method-specializers form)))
          (format nil "~A~{ ~(~A~)~}~@[ ~A~]" base quals specs))
        base)))

(defun def-symbol (form)
  "The symbol a definer names, when it names one, for the
   sb-introspect check. NIL for (setf foo) and odd shapes."
  (let ((raw (second form)))
    (and (symbolp raw) raw)))

(defparameter *wrapper-forms*
  '("PROGN" "EVAL-WHEN" "MACROLET" "SYMBOL-MACROLET" "LET" "LET*"
    "LOCALLY" "FLET" "LABELS")
  "Top-level forms that are not definitions but may CONTAIN them:
   (let ((counter 0)) (defun next () (incf counter))) is the classic.
   The review found 17 definitions inside 7 such wrappers, none of
   them scored and nothing saying so. They are found by descending
   these, and scored EXACTLY rather than by their wrapper's coverage:
   sb-cover's record paths carry the position within the top-level
   form, so a definition at subform 2 of top-level form 10 owns the
   records whose path ends (... 2 10). sb-introspect, by contrast,
   records only the (10) — so the compiler check verifies the
   top-level index for nested definitions and nothing finer.")

(defun wrapper-form-p (form)
  (and (consp form) (name-in (car form) *wrapper-forms*)))

(defun definitions-in (form path)
  "(FORM . PATH) for FORM if it is a definer, else for every definer
   found by descending wrappers. PATH is top-down: (tlf sub sub ...)."
  (cond ((definer-kind form) (list (cons form path)))
        ((wrapper-form-p form)
         (loop for sub in (proper-elements form) for k from 0
               append (definitions-in sub (append path (list k)))))
        (t nil)))

(defun file-defs (path &key (count-and-or *count-and-or*))
  "Definitions in PATH as plists, with their compiler top-level-form
   index, their path within it, and complexity both ways round. Second
   value is the read status; third is the total top-level form count."
  (multiple-value-bind (tlfs status text) (read-tlfs path)
    (values
     (loop for (index form pos) in tlfs
           append (loop for (def . dpath) in (definitions-in form (list index))
                        collect (list :tlf index
                                      :path dpath
                                      :kind (definer-kind def)
                                      :operator (string-downcase (symbol-name (car def)))
                                      :name (def-display-name def)
                                      :symbol (def-symbol def)
                                      :cc (cc-of-form def :count-and-or count-and-or)
                                      :cc-no-and-or (cc-of-form def :count-and-or nil)
                                      :line (line-of text pos))))
     status
     (length tlfs))))

(defun source-files (&key (subdir "src/"))
  (sort (directory (merge-pathnames (concatenate 'string subdir "**/*.lisp")
                                    (project-root)))
        #'string< :key #'namestring))

;;; ===================================================================
;;; PART 4 — the self-check: does the compiler agree about the index?
;;; ===================================================================
;;;
;;; The join is only sound if this file's "top-level form 7" is the
;;; compiler's. SB-INTROSPECT knows the answer for anything the image
;;; has loaded: DEFINITION-SOURCE-FORM-PATH's first element IS the
;;; top-level form number. Verified against src/code-dom/builder.lisp
;;; during the build — read-code-file reports (1), and it is the
;;; second top-level form in the file.
;;;
;;; ONE MISMATCH CONDEMNS THE FILE. This is select-tests' rule (never
;;; return an empty selection as though it were good news) applied to
;;; the join: a file whose indices cannot be confirmed is :UNJOINABLE
;;; and is listed, never scored.

(defparameter *introspect-types-by-definer*
  '(("DEFUN"                   :function)
    ("DEFMACRO"                :macro)
    ("DEFGENERIC"              :generic-function :function)
    ("DEFMETHOD"               :method)
    ("DEFINE-COMPILER-MACRO"   :compiler-macro)
    ("DEFINE-SETF-EXPANDER"    :setf-expander)
    ("DEFINE-METHOD-COMBINATION" :method-combination)
    ("DEFINE-CONDITION"        :condition :class)
    ("DEFCLASS"                :class)
    ("DEFSTRUCT"               :structure :class)
    ("DEFTYPE"                 :type)
    ("DEFVAR"                  :variable)
    ("DEFPARAMETER"            :variable)
    ("DEFCONSTANT"             :constant :variable))
  "Which SB-INTROSPECT definition types a given definer should be
   checked against.

   THE CHECK MUST COMPARE LIKE WITH LIKE. Its first version asked only
   whether SOME function of that name lived at that index, and
   condemned eight files on its first real run — every one of them a
   FALSE ALARM where a name is defined twice in one file at two
   indices, in two different namespaces:

     (define-condition xpointer-syntax-error ...)  ; form 2
     (defun xpointer-syntax-error ...)             ; form 4
     (defun same-key-p ...)                        ; form 2
     (define-hash-table-test same-key-p ...)       ; form 4
     (defun xsl-element-p ...)                     ; form 6
     (define-compiler-macro xsl-element-p ...)     ; form 7

   The indices were right in all eight; the question was wrong. A
   definer with no entry here is UNVERIFIABLE, which is honest — never
   a mismatch, because \"I cannot check this\" and \"this is wrong\" are
   different answers and only one of them should condemn a file.")

(defun introspect-tlfs (symbol types)
  "Top-level form indices the image believes define SYMBOL as one of
   TYPES, as ((pathname . tlf) ...)."
  (let ((out '()))
    (dolist (type types)
      (ignore-errors
       (dolist (ds (sb-introspect:find-definition-sources-by-name symbol type))
         (let ((p (sb-introspect:definition-source-pathname ds))
               (fp (sb-introspect:definition-source-form-path ds)))
           (when (and p (consp fp) (integerp (first fp)))
             (push (cons (namestring p) (first fp)) out))))))
    out))

(defun verify-file-defs (path defs)
  "Check each def's top-level-form index against the compiler's own.
   Returns (values VERIFIED MISMATCHED UNKNOWN MISMATCH-DETAIL).
   UNKNOWN is not a failure — a macro-generated or unloaded definition
   simply has nothing to check against."
  (let ((full (namestring path))
        (verified 0) (mismatched 0) (unknown 0) (detail '()))
    (dolist (d defs)
      (let* ((sym (getf d :symbol))
             (types (rest (assoc (string-upcase (getf d :operator))
                                 *introspect-types-by-definer*
                                 :test #'string=))))
        (if (or (null sym) (null types))
            (incf unknown)
            (let ((claims (remove-if-not (lambda (c) (string= (car c) full))
                                         (introspect-tlfs sym types))))
              (cond ((null claims) (incf unknown))
                    ((member (getf d :tlf) claims :key #'cdr)
                     (incf verified))
                    (t (incf mismatched)
                       (push (list :name (getf d :name)
                                   :ours (getf d :tlf)
                                   :compiler (mapcar #'cdr claims))
                             detail)))))))
    (values verified mismatched unknown (nreverse detail))))

;;; ===================================================================
;;; PART 5 — stage 1 entry point: complexity alone
;;; ===================================================================

(defun collect-defs (&key (subdir "src/") (count-and-or *count-and-or*)
                          verify)
  "Every definition under SUBDIR with its complexity, plus a per-file
   status. VERIFY runs the sb-introspect check (only meaningful in an
   image that has the code loaded)."
  (loop for path in (source-files :subdir subdir)
        collect (multiple-value-bind (defs status n-tlfs)
                    (file-defs path :count-and-or count-and-or)
                  (multiple-value-bind (ok bad unknown detail)
                      (if verify
                          (verify-file-defs path defs)
                          (values 0 0 (length defs) nil))
                    (list :file (relative-name path)
                          :status (if (and verify (plusp bad))
                                      (list :unjoinable :mismatches detail)
                                      status)
                          :tlf-count n-tlfs
                          :verified ok :mismatched bad :unverifiable unknown
                          :defs defs)))))

(defun bar (n width max)
  (let ((k (if (plusp max) (round (* width n) max) 0)))
    (format nil "~A~A" (make-string k :initial-element #\#)
            (make-string (max 0 (- width k)) :initial-element #\Space))))

(defun cc-report (&key (subdir "src/") (top 20) (count-and-or t)
                       (stream *standard-output*))
  "STAGE 1. Complexity of every definition under SUBDIR. No coverage,
   no engine, no dependencies — this runs in a bare SBCL."
  (let* ((start (get-internal-real-time))
         (files (collect-defs :subdir subdir :count-and-or count-and-or))
         (ms (round (* 1000 (- (get-internal-real-time) start))
                    internal-time-units-per-second))
         (all (loop for f in files
                    append (loop for d in (getf f :defs)
                                 when (eq :function (getf d :kind))
                                   collect (list* :file (getf f :file) d))))
         (ccs (mapcar (lambda (d) (getf d :cc)) all))
         (partial (remove-if (lambda (f) (eq :ok (getf f :status))) files)))
    (format stream "~&~%=========================================================~%")
    (format stream "  crap — cyclomatic complexity, ~A~%" subdir)
    (format stream "  AND/OR counted: ~:[NO~;YES~]~%" count-and-or)
    (format stream "=========================================================~%~%")
    (when (null all)
      (format stream "  no definitions read.~%")
      (return-from cc-report (values nil files)))
    (format stream "  ~D definitions in ~D files, ~D ms~%"
            (length all) (length files) ms)
    (format stream "  mean CC ~,2F, max ~D~%~%"
            (/ (reduce #'+ ccs) (length ccs)) (reduce #'max ccs))
    (let ((b1 (count-if (lambda (c) (<= c 6)) ccs))
          (b2 (count-if (lambda (c) (<= 7 c 9)) ccs))
          (b3 (count-if (lambda (c) (<= 10 c 20)) ccs))
          (b4 (count-if (lambda (c) (> c 20)) ccs)))
      (format stream "  band            count  ~%")
      (format stream "  1-6   low       ~5D  ~A~%" b1 (bar b1 40 (length ccs)))
      (format stream "  7-9   moderate  ~5D  ~A~%" b2 (bar b2 40 (length ccs)))
      (format stream "  10-20 high      ~5D  ~A~%" b3 (bar b3 40 (length ccs)))
      (format stream "  20+   very high ~5D  ~A~%~%" b4 (bar b4 40 (length ccs))))
    (format stream "  top ~D by complexity:~%~%" top)
    (format stream "    ~4@A ~5@A   ~A~%" "cc" "-a/o" "definition")
    (dolist (d (subseq (sort (copy-list all) #'> :key (lambda (x) (getf x :cc)))
                       0 (min top (length all))))
      (format stream "    ~4D ~5D   ~A:~D ~A~%"
              (getf d :cc) (getf d :cc-no-and-or)
              (getf d :file) (getf d :line) (getf d :name)))
    (when partial
      (format stream "~%  ~D file(s) not fully read (indices trustworthy up to~%"
              (length partial))
      (format stream "  the stop; nothing after it is offered):~%")
      (dolist (f (subseq partial 0 (min 8 (length partial))))
        (format stream "    ~A — stopped at form ~A~%"
                (getf f :file) (getf (rest (getf f :status)) :at)))
      (when (> (length partial) 8)
        (format stream "    ... and ~D more~%" (- (length partial) 8))))
    (values all files)))

(defun %history-rows (subdir sha)
  "One row per function under SUBDIR: complexity from the working tree, and
   the change DATES (newest first) of its definition as of commit SHA —
   dates, not ages, so a cached row stays true as time passes."
  (let ((index (uiop:symbol-call :rev-uri :history-index "cl-xml-vocabularies" sha subdir :compare :tokens))
        (rows '()))
    (dolist (f (collect-defs :subdir subdir) (nreverse rows))
      (let* ((file (getf f :file))
             (ages (cdr (assoc file index :test #'string=)))
             (text (uiop:read-file-string (merge-pathnames file (project-root))))
             (by-line (make-hash-table)))
        (loop for r in (uiop:symbol-call :rev-uri :scan-forms text)
              for p in (uiop:symbol-call :rev-uri :form-pointers text)
              do (setf (gethash (line-of text (getf r :start)) by-line) p))
        (dolist (d (getf f :defs))
          (when (eq (getf d :kind) :function)
            (let* ((ptr (gethash (getf d :line) by-line))
                   (wrapped (and ptr (eql 0 (search "form(" ptr))))
                   (h (and ptr (find ptr ages :key (lambda (a) (getf a :pointer)) :test #'string=))))
              (push (list :file file :line (getf d :line) :name (getf d :name) :cc (getf d :cc)
                          :pointer ptr :wrapped wrapped
                          ;; new = a definition the commit does not have; a WRAPPED one
                          ;; has no history of its own (its wrapper is anonymous, and
                          ;; form(n) numbering moves between versions) — not new
                          :new (and ptr (null h) (not wrapped))
                          :dates (and h (mapcar (lambda (c) (getf c :date)) (getf h :history))))
                    rows))))))))

(defun %report-cache-file (subdir sha)
  "Where the rows for SUBDIR at commit SHA, given TODAY's working tree and
   tools, are kept. The key digests every source file's path and content
   (crap reads the working tree, not the commit), this file (crap's own
   rules), and rev-uri's scanner key."
  (let* ((md5 (lambda (s) (uiop:symbol-call :rev-uri '%md5 s)))
         (tree (funcall md5 (format nil "~{~a~%~}"
                                    (mapcar (lambda (p) (format nil "~a ~a" (relative-name p)
                                                                (funcall md5 (uiop:read-file-string p))))
                                            (sort (copy-list (source-files :subdir subdir)) #'string<
                                                  :key #'namestring)))))
         (tools (funcall md5 (format nil "~a ~a"
                                     (funcall md5 (uiop:read-file-string (merge-pathnames "tools/crap.lisp" (project-root))))
                                     (uiop:symbol-call :rev-uri :scanner-key))))
         (key (funcall md5 (format nil "~a|~a|~a|~a" sha subdir tree tools)))
         (xdg (or (uiop:getenv "XDG_CACHE_HOME") (namestring (merge-pathnames ".cache/" (user-homedir-pathname))))))
    (pathname (format nil "~a/cl-xml-vocabularies/crap/history-report/~a.sexp" (string-right-trim "/" xdg) key))))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record plan-0606, decision 1023)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun history-rows (&key (subdir "src/") (cache t))
  "The rows of HISTORY-REPORT for the checked-out commit — from the per-
   commit cache when one exists for this commit, working tree and toolset
   (CACHE NIL recomputes and does not write). (values ROWS COMMIT FROM-CACHE)."
  (load-without-reload:load-without-reload "cl-xml-vocabularies/rev-uri")
  (let* ((sha (string-trim '(#\Newline #\Space)
                           (uiop:run-program (list "git" "-C" (namestring (project-root)) "rev-parse" "HEAD")
                                             :output :string)))
         (file (and cache (%report-cache-file subdir sha)))
         (hit (and file (probe-file file)
                   (ignore-errors (with-open-file (in file)
                                    (with-standard-io-syntax (let ((*read-eval* nil)) (read in))))))))
    (if (and (consp hit) (eq (first hit) :history-rows) (equal (second hit) sha))
        (values (third hit) sha t)
        (let ((rows (%history-rows subdir sha)))
          (when file
            (ensure-directories-exist file)
            (let ((tmp (make-pathname :type (format nil "tmp~36r" (random (expt 36 6))) :defaults file)))
              (with-open-file (o tmp :direction :output :if-exists :supersede)
                (with-standard-io-syntax (let ((*print-readably* nil)) (prin1 (list :history-rows sha rows) o))))
              (rename-file tmp file)))
          (values rows sha nil)))))

(defun history-report (&key (subdir "src/") (top 20) (recent-days 90) (min-cc 10) (cache t)
                            (stream *standard-output*))
  "Complexity beside each function's AGE and CHURN — a report, not a ratchet.
   Old code tends to be stable code (fault studies since Graves et al., 2000):
   what matters is when the DEFINITION last changed, not the file, so this
   follows each function's identity back through history (tools/rev-uri.lisp,
   DEFINITION-AGES; comments and whitespace ignored), memoised per blob and
   per file, and the rows per commit (HISTORY-ROWS) — ages and recent churn
   are derived here, from the rows' dates, so a cached report stays true.
   Crap READs source, so the rows reflect the packages of the image that
   computed them.

   HOTSPOTS: complexity × changes in the last RECENT-DAYS. OLD AND COMPLEX:
   cc >= MIN-CC, longest unchanged first. A definition inside a wrapper
   (eval-when …) has no history of its own — its wrapper is anonymous, and
   form(n) numbering moves between versions — so it is counted apart. A
   function the commit does not have yet is `new'. Returns the rows, with
   :age, :changes and :recent filled in."
  (let ((start (get-internal-real-time)))
    (multiple-value-bind (stored sha from-cache) (history-rows :subdir subdir :cache cache)
      (let* ((now (- (get-universal-time) (encode-universal-time 0 0 0 1 1 1970 0)))
             (since (- now (* recent-days 86400)))
             (rows (mapcar (lambda (r)
                             (let ((dates (getf r :dates)))
                               (append r (list :age (and dates (floor (- now (first dates)) 86400))
                                               :changes (and dates (length dates))
                                               :recent (count-if (lambda (d) (>= d since)) dates)))))
                           stored))
             (known (remove-if-not (lambda (r) (getf r :age)) rows))
             (ms (round (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second)))
        (flet ((row (r) (format stream "    ~4D ~6D ~7D ~6D   ~A:~D ~A~%"
                                (getf r :cc) (getf r :recent) (getf r :changes) (getf r :age)
                                (getf r :file) (getf r :line) (getf r :name))))
          (format stream "~&~%=========================================================~%")
          (format stream "  crap — complexity, age and churn, ~A at ~A~:[~; (cached)~]~%" subdir (subseq sha 0 8) from-cache)
          (format stream "=========================================================~%~%")
          (format stream "  ~D functions: ~D with a history, ~D new (not in ~A), ~D inside a wrapper (no history of their own), ~D unjoined; ~D ms~%~%"
                  (length rows) (length known) (count-if (lambda (r) (getf r :new)) rows) (subseq sha 0 8)
                  (count-if (lambda (r) (getf r :wrapped)) rows)
                  (count-if (lambda (r) (null (getf r :pointer))) rows) ms)
          (format stream "  HOTSPOTS — complexity × changes in the last ~D days:~%~%" recent-days)
          (format stream "    ~4@A ~6@A ~7@A ~6@A   ~A~%" "cc" "recent" "changes" "age d" "definition")
          (let ((hot (sort (remove-if-not (lambda (r) (plusp (getf r :recent))) (copy-list known)) #'>
                           :key (lambda (r) (* (getf r :cc) (getf r :recent))))))
            (dolist (r (subseq hot 0 (min top (length hot)))) (row r)))
          (format stream "~%  OLD AND COMPLEX — cc >= ~D, longest unchanged first:~%~%" min-cc)
          (format stream "    ~4@A ~6@A ~7@A ~6@A   ~A~%" "cc" "recent" "changes" "age d" "definition")
          (let ((old (sort (remove-if-not (lambda (r) (>= (getf r :cc) min-cc)) (copy-list known))
                           ;; longest unchanged first; equal ages (one large initial
                           ;; import dates many alike) by complexity
                           (lambda (a b) (or (> (getf a :age) (getf b :age))
                                             (and (= (getf a :age) (getf b :age)) (> (getf a :cc) (getf b :cc))))))))
            (dolist (r (subseq old 0 (min top (length old)))) (row r))))
        rows))))

(defparameter *region-min-tokens* 30
  "CLAUSE-CHURN splits a form into named regions only when it holds more
   than this many tokens; a smaller form is one region. A region is a place
   an edit can LAND — the unit below the definition that HISTORY-REPORT
   counts — so the threshold trades resolution for noise.")

(defparameter *region-forms*
  '(:binders ("let" "let*" "labels" "flet" "macrolet" "symbol-macrolet")
    :functions ("labels" "flet" "macrolet")
    :cases ("case" "ecase" "ccase" "typecase" "etypecase" "ctypecase")
    :definers ("defun" "defmacro" "defmethod" "defgeneric"))
  "The heads whose sub-forms CLAUSE-REGIONS names by MEANING rather than by
   position: a binder's bindings by the name bound (fn: for a local
   function, var: otherwise), a cond clause by its test, a case clause by
   its keys, a definer's lambda list and docstring. Every other form's
   sub-forms are named by head and ordinal among same-head siblings.")

(defun %region-marker-p (item)
  "Is ITEM one of rev-uri's token MARKERS — (:string S), (:char S),
   (:prefixed P ITEM) — rather than a list of items?"
  (and (consp item) (keywordp (first item))))

(defun %region-tokens (item)
  "How many tokens ITEM holds."
  (cond ((%region-marker-p item)
         (if (eq (first item) :prefixed) (%region-tokens (third item)) 1))
        ((consp item) (reduce #'+ item :key #'%region-tokens))
        (t 1)))

(defun %region-head (item)
  "ITEM's operator, lowercased, when it is a list headed by a token."
  (and (consp item) (not (%region-marker-p item)) (stringp (first item))
       (string-downcase (first item))))

(defun %region-label (item &optional (max 48))
  "ITEM printed compactly, lowercased, cut at MAX characters — a region's name."
  (let ((s (labels ((p (x)
                      (cond ((stringp x) (string-downcase x))
                            ((%region-marker-p x)
                             (ecase (first x)
                               (:string (format nil "~s" (second x)))
                               (:char (second x))
                               (:prefixed (concatenate 'string (second x) (p (third x))))))
                            ((listp x) (format nil "(~{~a~^ ~})" (mapcar #'p x))))))
             (p item))))
    (if (> (length s) max) (concatenate 'string (subseq s 0 (1- max)) "…") s)))

(defun %region-namer ()
  "A closure (NAME SUB) -> (NAME' . SUB) that numbers repeated names #2,
   #3 …, the first keeping the plain name, and (the closure called with
   no arguments) the pairs so far, in order."
  (let ((seen (make-hash-table :test 'equal)) (out '()))
    (lambda (&optional (name nil name-p) sub)
      (if name-p
          (let ((k (incf (gethash name seen 0))))
            (push (cons (if (= k 1) name (format nil "~a#~d" name k)) sub) out))
          (reverse out)))))

(defun %region-form-name (x)
  "A sub-form named by what it is: its head, else the marker kind, else `atom'."
  (or (%region-head x)
      (and (%region-marker-p x) (string-downcase (string (first x))))
      "atom"))

(defun %region-definer-children (item add)
  "(defun NAME [qualifiers] ARGS [DOC] . BODY): ARGS, DOC, then the body forms."
  (let ((rest (cddr item)))
    (loop while (and rest (stringp (first rest))) do (pop rest)) ; a method's qualifiers
    (when rest (funcall add "args" (pop rest)))
    (when (and (cdr rest) (%region-marker-p (first rest)) (eq (first (first rest)) :string))
      (funcall add "doc" (pop rest)))
    (dolist (x rest) (funcall add (%region-form-name x) x))))

(defun %region-binder-children (item head add)
  "(let BINDINGS . BODY): each binding by the name it binds, then the body."
  (let ((kind (if (member head (getf *region-forms* :functions) :test #'string=) "fn" "var")))
    (when (listp (second item))
      (dolist (b (second item))
        (let ((name (if (and (consp b) (not (%region-marker-p b))) (first b) b)))
          (funcall add (format nil "~a:~a" kind (%region-label name 32)) b))))
    (dolist (x (cddr item)) (funcall add (%region-form-name x) x))))

(defun %region-loop-children (item add)
  "(loop …): each sub-form named by the loop keyword before it and its head."
  (let ((kw "loop"))
    (dolist (x (rest item))
      (if (stringp x)
          (setf kw (string-downcase x))
          (funcall add (format nil "~a ~a" kw (%region-form-name x)) x)))))

(defun %region-children (item)
  "ITEM's named sub-regions, in order: a list of (NAME . SUB-ITEM). See
   *REGION-FORMS* for which heads name their parts by meaning."
  (let ((head (%region-head item)) (add (%region-namer)))
    (flet ((in (key) (member head (getf *region-forms* key) :test #'equal)))
      (cond ((in :definers) (%region-definer-children item add))
            ((in :binders) (%region-binder-children item head add))
            ((equal head "cond")
             (dolist (c (rest item))
               (funcall add (format nil "clause ~a" (%region-label (if (consp c) (first c) c) 40)) c)))
            ((in :cases)
             (funcall add "key" (second item))
             (dolist (c (cddr item))
               (funcall add (format nil "clause ~a" (%region-label (if (consp c) (first c) c) 40)) c)))
            ((equal head "loop") (%region-loop-children item add))
            ((consp item)
             (dolist (x (if head (rest item) item))
               (when (consp x) (funcall add (%region-form-name x) x))))))
    (funcall add)))

(defun clause-regions (item &key (min-tokens *region-min-tokens*))
  "Every region of ITEM — a definition's token tree (rev-uri's %TOKENS:
   comments and whitespace gone) — as (PATH . SUB-ITEM), the whole
   definition first under PATH \"\". A region is divided into
   %REGION-CHILDREN only when it holds more than MIN-TOKENS tokens; a
   child's PATH is its parent's, ` / ', and its own name."
  (let ((out '()))
    (labels ((walk (path x)
               (push (cons path x) out)
               (when (and (consp x) (not (%region-marker-p x)) (> (%region-tokens x) min-tokens))
                 (dolist (c (%region-children x))
                   (walk (if (string= path "") (car c) (format nil "~a / ~a" path (car c))) (cdr c))))))
      (walk "" item))
    (nreverse out)))

(defun %path-under-p (q p)
  "Is region path Q strictly inside region path P?"
  (and (string/= q p)
       (or (string= p "")
           (and (> (length q) (+ 3 (length p)))
                (string= p q :end2 (length p))
                (string= " / " q :start2 (length p) :end2 (+ 3 (length p)))))))

(defun %clause-churn-step (table regions i)
  "Fold version I's REGIONS into TABLE (path -> plist); the regions the
   version's edits LANDED in: a changed region with no changed region
   beneath it (one with is the frame, not the place), and a born region
   (after version 1) whose parent was not born with it — a new clause is
   one edit, landed in the clause, not one per form inside it."
  (let ((changed '()) (born '()))
    (dolist (r regions)
      (let ((e (gethash (car r) table)))
        (cond ((null e)
               (setf (gethash (car r) table) (list :changes 0 :own 0 :born i :item (cdr r)))
               (when (> i 1) (push (car r) born)))
              ((not (equal (getf e :item) (cdr r)))
               (incf (getf (gethash (car r) table) :changes))
               (setf (getf (gethash (car r) table) :item) (cdr r))
               (push (car r) changed)))
        (setf (getf (gethash (car r) table) :tokens) (%region-tokens (cdr r))
              (getf (gethash (car r) table) :alive) i)))
    (let* ((born-roots (remove-if (lambda (p) (some (lambda (q) (%path-under-p p q)) born)) born))
           (moved (append changed born-roots))
           (landed (remove-if (lambda (p) (some (lambda (q) (%path-under-p q p)) moved)) moved)))
      (dolist (p landed) (incf (getf (gethash p table) :own)))
      (sort landed #'string<))))

(defun clause-churn-data (uri &key (min-tokens *region-min-tokens*))
  "Where the edits to the definition URI names (a rev: URI with a
   definition pointer) LANDED, version by version, oldest first.
   (values REGIONS VERSIONS HISTORY): REGIONS, one plist per region ever
   seen — :path, :own (edits that landed in it and nothing beneath it,
   births included), :changes (versions in which anything in it changed),
   :born (version index), :tokens (its size when last seen), :live;
   VERSIONS, one plist per version — :version :commit :date :subject
   :changed (its deepest changed regions); HISTORY, rev-uri's
   DEFINITION-HISTORY. Compared as tokens: a comment-only edit is no edit."
  (load-without-reload:load-without-reload "cl-xml-vocabularies/rev-uri")
  (let* ((h (uiop:symbol-call :rev-uri :definition-history uri :compare :tokens))
         (table (make-hash-table :test 'equal)) (order '()) (versions '()) (i 0))
    (dolist (v (reverse (getf h :history)))
      (incf i)
      (let* ((text (uiop:symbol-call :rev-uri :resolve
                                     (format nil "rev:~a@~a/~a#~a" (getf h :repo) (getf v :commit)
                                             (getf v :path) (getf h :pointer))))
             (regions (clause-regions (uiop:symbol-call :rev-uri '%tokens text) :min-tokens min-tokens)))
        (dolist (r regions) (unless (gethash (car r) table) (push (car r) order)))
        (push (list :version i :commit (getf v :commit) :date (getf v :date) :subject (getf v :subject)
                    :changed (%clause-churn-step table regions i))
              versions)))
    (values (loop for p in (reverse order) for e = (gethash p table)
                  collect (list :path p :own (getf e :own) :changes (getf e :changes) :born (getf e :born)
                                :tokens (getf e :tokens) :live (= (getf e :alive) i)))
            (nreverse versions) h)))

(defun clause-co-change (versions &key (wide 8))
  "Pairs of regions whose edits landed in the same version, with how often:
   ((COUNT A B) …), most frequent first. A version whose edits landed in
   more than WIDE regions is a sweep (a rename, a dispatch rewrite) and is
   left out — it would pair everything with everything."
  (let ((pairs (make-hash-table :test 'equal)))
    (dolist (v versions)
      (let ((ps (getf v :changed)))
        (when (<= 2 (length ps) wide)
          (loop for (a . rest) on (sort (copy-list ps) #'string<)
                do (dolist (b rest) (incf (gethash (cons a b) pairs 0)))))))
    (let ((out '()))
      (maphash (lambda (k n) (push (list n (car k) (cdr k)) out)) pairs)
      (sort out (lambda (x y) (or (> (first x) (first y))
                                  (and (= (first x) (first y)) (string< (second x) (second y)))))))))

(defun clause-churn-rollup (regions versions depth)
  "REGIONS and VERSIONS (CLAUSE-CHURN-DATA's) seen DEPTH path components
   deep: each version's edits attributed to their ancestor at DEPTH (an
   edit shallower than DEPTH stays where it is), one edit per ancestor per
   version. (values REGIONS' VERSIONS'), the same shapes; a rolled-up
   region's :changes is its :own."
  (flet ((cut (p) ;; the end of the DEPTH-th component: the DEPTH-th " / " (names may hold "/")
             (let ((end (length p)) (start 0))
               (dotimes (k depth)
                 (let ((s (search " / " p :start2 start)))
                   (if s
                       (setf end s start (+ s 3))
                       (return (setf end (length p))))))
               (subseq p 0 end))))
    (let* ((versions (mapcar (lambda (v)
                               (let ((v (copy-list v)))
                                 (setf (getf v :changed) (remove-duplicates (mapcar #'cut (getf v :changed))
                                                                            :test #'string= :from-end t))
                                 v))
                             versions))
           (own (make-hash-table :test 'equal)))
      (dolist (v versions) (dolist (p (getf v :changed)) (incf (gethash p own 0))))
      (values (loop for r in regions
                    for n = (gethash (getf r :path) own)
                    when n collect (let ((r (copy-list r))) (setf (getf r :own) n (getf r :changes) n) r))
              versions))))

(defun %clause-churn-uri (target name)
  "TARGET as a rev: URI: TARGET itself when it is one, else the definition
   named NAME (any namespace; the function first) in project file TARGET at
   HEAD."
  (if (eql 0 (search "rev:" target))
      target
      (let* ((sha (string-trim '(#\Newline #\Space)
                               (uiop:run-program (list "git" "-C" (namestring (project-root)) "rev-parse" "HEAD")
                                                 :output :string)))
             (text (uiop:symbol-call :rev-uri :file-text "cl-xml-vocabularies" sha target))
             (suffix (format nil "::~a)" (string-downcase name)))
             (ptrs (remove-if-not (lambda (p) (and p (let ((s (search suffix (string-downcase p) :from-end t)))
                                                       (and s (= (+ s (length suffix)) (length p))))))
                                  (uiop:symbol-call :rev-uri :form-pointers text)))
             (ptr (or (find "function(" ptrs :test (lambda (pre p) (eql 0 (search pre p)))) (first ptrs))))
        (unless ptr (error "crap:clause-churn — no definition named ~a in ~a at ~a" name target (subseq sha 0 8)))
        (format nil "rev:cl-xml-vocabularies@~a/~a#~a" sha target ptr))))

(defun clause-churn (target &key name (top 25) (min-tokens *region-min-tokens*) (wide 8) depth
                                 (stream *standard-output*))
  "Where a hotspot's edits LAND, and which land together — the step below
   HISTORY-REPORT, which counts a definition's changes but not their places.
   TARGET is a rev: URI with a definition pointer, or a project file with
   NAME (`(crap:clause-churn \"src/dom/scaffold.lisp\" :name \"scaffold-scan\")').

   REGIONS: the definition's named parts (CLAUSE-REGIONS), by OWN — edits
   that landed there and nowhere beneath. A few regions holding most of the
   edits is volatility a helper can take out of the definition.
   WIDE VERSIONS and CO-CHANGE: one commit landing in many regions, and
   region pairs that keep landing together — one concern spread across
   parts, a sign it is controlled at the wrong level (narrative
   clause-churn-2026-10). DEPTH reads it coarser (CLAUSE-CHURN-ROLLUP): a
   region path is `let* / labels / fn:scan-text / …', so DEPTH 3 asks
   which local FUNCTION the edits landed in, not which form inside it.
   Returns (values REGIONS VERSIONS)."
  (let ((uri (progn (load-without-reload:load-without-reload "cl-xml-vocabularies/rev-uri") (%clause-churn-uri target name)))
        (start (get-internal-real-time)))
    (multiple-value-bind (regions versions h) (clause-churn-data uri :min-tokens min-tokens)
      (when depth
        (multiple-value-setq (regions versions) (clause-churn-rollup regions versions depth)))
      (let ((edited (sort (remove-if-not (lambda (r) (plusp (getf r :own))) (copy-list regions))
                          (lambda (a b) (or (> (getf a :own) (getf b :own))
                                            (and (= (getf a :own) (getf b :own)) (> (getf a :changes) (getf b :changes)))))))
            (wide-versions (sort (remove-if-not (lambda (v) (>= (length (getf v :changed)) 3)) (copy-list versions))
                                 #'> :key (lambda (v) (length (getf v :changed)))))
            (pairs (remove-if (lambda (p) (< (first p) 2)) (clause-co-change versions :wide wide))))
        (format stream "~&~%  crap — clause churn, ~a~%  ~a@~a: ~d versions, ~d regions (split above ~d tokens~@[, rolled up to depth ~d~]), ~d edits; ~d ms~%~%"
                (getf h :pointer) (getf h :path) (subseq (getf h :as-of) 0 8) (length versions) (length regions)
                min-tokens depth (reduce #'+ regions :key (lambda (r) (getf r :own)))
                (round (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second))
        (format stream "  REGIONS — where the edits landed (own: here and nowhere beneath; any: anything inside):~%~%")
        (format stream "    ~4@a ~4@a ~6@a ~4@a   ~a~%" "own" "any" "tokens" "born" "region")
        (dolist (r (subseq edited 0 (min top (length edited))))
          (format stream "    ~4d ~4d ~6d ~4@a   ~a~:[  (gone)~;~]~%" (getf r :own) (getf r :changes) (getf r :tokens)
                  (format nil "v~d" (getf r :born)) (if (string= (getf r :path) "") "(the definition itself)" (getf r :path))
                  (getf r :live)))
        (format stream "~%  WIDE VERSIONS — edits landing in 3 or more regions at once:~%~%")
        (dolist (v (subseq wide-versions 0 (min 12 (length wide-versions))))
          (let ((ps (getf v :changed)))
            (format stream "    v~d ~a ~3d  ~a~%        ~{~a~^ · ~}~@[ · … ~d more~]~%" (getf v :version) (subseq (getf v :commit) 0 8)
                    (length ps) (let ((s (getf v :subject))) (subseq s 0 (min 80 (length s))))
                    (subseq ps 0 (min 6 (length ps))) (and (> (length ps) 6) (- (length ps) 6)))))
        (format stream "~%  CO-CHANGE — region pairs edited together twice or more (versions wider than ~d left out):~%~%" wide)
        (dolist (p (subseq pairs 0 (min top (length pairs))))
          (format stream "    ~3d  ~a  ⟷  ~a~%" (first p) (second p) (third p)))
        (values regions versions)))))

;;; ===================================================================
;;; PART 6 — stage 2a: the cold instrumented collection
;;; ===================================================================

(defparameter *workloads*
  '((:gate      . (progn (crap::load-tool "verify-everything.lisp")
                         (funcall (crap::tool-symbol "RUN-ALL"
                                                     "CL-XML-VOCABULARIES/VERIFY"))))
    (:gate-qt3  . (progn (crap::load-tool "verify-everything.lisp")
                         (funcall (crap::tool-symbol "RUN-ALL"
                                                     "CL-XML-VOCABULARIES/VERIFY")
                                  :include-qt3 t)))
    (:ratchet   . (progn (crap::load-tool "perf-ratchet.lisp")
                         (funcall (crap::tool-symbol "RUN" "PERF-RATCHET")))))
  "Named workloads. The name is written into the artifact and printed
   in the report header, because a coverage figure means nothing
   without the run that produced it.

   Each one LOADS ITS TOOL FIRST. verify-everything.lisp is a script,
   not a system: nothing defines CL-XML-VOCABULARIES/VERIFY until it
   is loaded, and the first gate run here failed on exactly that —
   in 0 ms, having measured nothing, while still producing a
   perfectly well-formed artifact reading 0% everywhere. See
   *workload-error* for what now stops that being mistaken for a
   result.

   Instrumentation is per ASDF component (see the PERFORM :AROUND
   method), so a test suite's own files are never instrumented and a
   src/ file the suite pulls in lazily always is.")

(defun load-tool (name)
  (load (merge-pathnames (concatenate 'string "tools/" name) (project-root))))

(defun tool-symbol (name package)
  (let ((sym (find-symbol name (or (find-package package)
                                   (error "Package ~A does not exist after ~
                                           loading its tool." package)))))
    (or sym (error "~A is not present in ~A." name package))))

(defvar *workload-error* nil
  "NIL, or the error string from a workload that did not complete. A
   failed workload still produces a well-formed artifact in which
   everything reads 0% covered — indistinguishable, by shape, from a
   real result. It is recorded here, written into the artifact, and
   shouted about at the top of any report built from it.")

(defvar *instrumenting* nil
  "NIL, or the directory namestring whose files are to be instrumented,
   set by COLLECT-COVERAGE for the duration of the load and workload.
   The :AROUND method below is defined unconditionally at load time;
   this is what makes it inert in every image that is not collecting.")

(defun instrument-file-p (pathname)
  (and *instrumenting*
       (let ((f (namestring pathname)))
         (and (>= (length f) (length *instrumenting*))
              (string= *instrumenting* f :end2 (length *instrumenting*))))))

(defmethod asdf:perform :around ((op asdf:compile-op) (c asdf:cl-source-file))
  "Instrument THIS PROJECT'S files, and only those, WHENEVER they are
   compiled.

   The first cut scoped the policy by TIME: load the dependencies,
   proclaim, load the project, un-proclaim, run the workload. Two
   measured failures of that shape. (1) Redirecting fasls after the
   dependency load defeated it — ASDF rebuilt all 167 dependency
   systems under the policy, the exact thing the ordering existed to
   prevent. (2) Worse and quieter: the GATE loads test systems, and
   those pull in 21 src/ files the base system does not —
   xslt/serializer/*, xpath-stream/*, graph/*, stp-sink — AFTER the
   policy was off. They compiled uninstrumented, and the report called
   them :NOT-LOADED, although the gate exercises them hard
   (xpath-stream alone is a 21-second suite). The \"52 files not
   loaded\" figure was, for 21 of them, this tool's own doing.

   Scoping by COMPONENT instead: a file is instrumented iff it lives
   under the directory being scored (src/), no matter which system
   loads it or when. Dependencies are never touched, so no pre-load
   dance; a src/ file pulled in lazily by a test suite is instrumented;
   a test suite's own files are not. (The first version of THIS method
   keyed on the system name instead, and instrumented 27 test-suite
   files along with the 229 it meant to — the project's test systems
   are project systems too.)"
  (if (instrument-file-p (asdf:component-pathname c))
      (progn
        (proclaim '(optimize sb-cover:store-coverage-data))
        (unwind-protect (call-next-method)
          (proclaim '(optimize (sb-cover:store-coverage-data 0)))))
      (call-next-method)))

(defun check-heap (workload)
  "The gate already needs 3 GB; instrumentation added 25% RSS when it
   was measured. Refuse in one second, naming the command, rather than
   dying forty minutes in with no totals — the same idiom as
   verify-everything's check-heap-for-qt3."
  (let ((need (if (member workload '(:gate :gate-qt3)) (* 4 1024 1024 1024) 0))
        (have (sb-ext:dynamic-space-size)))
    (when (> need have)
      (format t "~&~%  REFUSING: workload ~A under coverage needs ~D GB of ~
                 dynamic space; this image has ~,1F GB.~%"
              workload (round need (* 1024 1024 1024))
              (/ have 1024.0 1024 1024))
      (format t "  Run:  sbcl --dynamic-space-size 4096 --non-interactive \\~%")
      (format t "          --load ~~/quicklisp/setup.lisp --load tools/crap.lisp \\~%")
      (format t "          --eval '(crap:collect-coverage :workload ~(~S~))'~%~%"
              workload)
      t)))

(defun strip-symbol (def)
  "Drop the :SYMBOL entry before writing: it is a live symbol whose
   package may not exist in the image that later reads the artifact,
   and it has already done its job in verify-file-defs."
  (loop for (k v) on def by #'cddr
        unless (eq k :symbol) append (list k v)))

(defun remove-def-key (file-plist)
  (loop for (k v) on file-plist by #'cddr
        unless (eq k :defs) append (list k v)))

(defun collect-coverage (&key (workload :gate)
                              (system "cl-xml-vocabularies/impl")
                              (subdir "src/")
                              (out *default-artifact*)
                              (fasl-cache "/tmp/crap-cov-fasls/"))
  "STAGE 2a. Load SYSTEM under sb-cover's policy in a COLD image, run
   WORKLOAD, and write one artifact holding the coverage map, the
   complexity of every definition, and the verified top-level-form
   indices that join them.

   COLD ONLY. Instrumentation means recompiling the engine, and
   recompiling in a warm image is the defstruct-layout hazard
   CLAUDE.md refuses; there is nothing to be gained by trying.

   Fasls go to FASL-CACHE so the ordinary build cache stays
   uninstrumented — an instrumented fasl left in the shared cache
   would slow every later session by 12-26% with no sign of why."
  (require :sb-cover)
  (require :sb-introspect)
  (when (check-heap workload)
    (return-from collect-coverage nil))
  (let ((form (or (cdr (assoc workload *workloads*))
                  (if (consp workload) workload
                      (error "Unknown workload ~S. Known: ~{~S~^ ~}"
                             workload (mapcar #'car *workloads*))))))
    (format t "~&~%=========================================================~%")
    (format t "  crap — instrumented collection~%")
    (format t "  workload: ~S~%  system:   ~A~%" workload system)
    (format t "=========================================================~%~%")

    ;; 1. Private fasl cache, so the shared one never holds an
    ;;    instrumented fasl (12-26% slower, with no sign of why).
    (asdf:initialize-output-translations
     `(:output-translations :ignore-inherited-configuration
       (t (,fasl-cache :implementation))))

    ;; 2. Arm the :around method (see it for why scoping by component
    ;;    replaced scoping by time) and load. Dependencies compile
    ;;    clean; project files compile instrumented; and so does any
    ;;    project file a test suite pulls in later, during the
    ;;    workload — which is why *instrumenting* stays on until the
    ;;    workload has finished.
    (setf *instrumenting* (namestring (merge-pathnames subdir (project-root))))
    (format t "~&  loading ~A (project files instrumented)...~%" system)
    (let ((t0 (get-internal-real-time)))
      (asdf:load-system system)
      (format t "~&  loaded in ~D ms~%"
              (round (* 1000 (- (get-internal-real-time) t0))
                     internal-time-units-per-second)))

    ;; 3. Run the workload with a clean slate.
    (sb-cover:reset-coverage)
    (format t "~&~%  running workload...~%~%")
    (let ((t0 (get-internal-real-time))
          (failure nil))
      (handler-case (eval form)
        (error (e)
          (setf failure (princ-to-string e))
          (format t "~&~%  *** WORKLOAD FAILED: ~A~%" e)
          (format t "  *** The artifact will be written and MARKED FAILED. ~
                     Every~%      coverage figure in it is meaningless.~%~%")))
      (setf *workload-error* failure)
      ;; The gate contains perf-ratchet, and instrumentation makes
      ;; everything 12-26% slower — enough to trip ceilings that carry
      ;; ~35% headroom. Measured 2026-08-23: 7 pass/0 fail
      ;; uninstrumented, 4 pass/3 fail under coverage, on the same
      ;; HEAD. Say so where the failures appear, or the next person
      ;; reads three red lines as a regression they caused.
      (when (member workload '(:gate :gate-qt3))
        (format t "~&  NOTE: perf-ratchet failures in an INSTRUMENTED run are~%")
        (format t "        expected — coverage costs 12-26%, and its ceilings~%")
        (format t "        carry ~~35% headroom. This run cannot judge~%")
        (format t "        performance. Conformance counts are unaffected.~%"))
      (format t "~&~%  workload finished in ~D ms~%"
              (round (* 1000 (- (get-internal-real-time) t0))
                     internal-time-units-per-second)))

    (setf *instrumenting* nil)

    ;; 4. Read the source in THIS image — every package is loaded here,
    ;;    so the reader resolves what a cold one cannot — and verify
    ;;    every index against the compiler before anything is written.
    (format t "~&  reading source and verifying indices...~%")
    (let* ((files (collect-defs :subdir subdir :verify t))
           (coverage (sb-cover:save-coverage))
           (path (artifact-path out)))
      (with-open-file (o path :direction :output :if-exists :supersede
                              :external-format :utf-8)
        (with-standard-io-syntax
          (let ((*print-circle* t) (*package* (find-package :keyword)))
            (prin1 (list :crap-coverage 1
                         :workload workload
                         :workload-error *workload-error*
                         :workload-form form
                         :system system
                         :universal-time (get-universal-time)
                         :root (namestring (project-root))
                         :count-and-or *count-and-or*
                         :files (loop for f in files
                                      collect (list* :defs
                                                     (loop for d in (getf f :defs)
                                                           collect (strip-symbol d))
                                                     (remove-def-key f)))
                         :coverage coverage)
                   o))))
      (format t "~&  wrote ~A~%~%" (namestring path))
      (report :from out)
      ;; STAGE 3, coverage half. Here and not in the gate: see PART 8.
      ;; A failed workload has already been shouted about by REPORT and
      ;; must not also be ratcheted — everything reads 0% covered, so
      ;; every risky function would look like a new arrival.
      (if *workload-error*
          (format t "~&  risk-ratchet skipped: the workload failed.~%~%")
          (let ((artifact (read-artifact out)))
            (multiple-value-bind (scored statuses) (join artifact)
              (multiple-value-bind (pass fail)
                  (risk-ratchet scored statuses (getf artifact :workload))
                (format t "~&  risk-ratchet: ~D held, ~D failed~%~%" pass fail)
                (values pass fail))))))))

;;; ===================================================================
;;; PART 7 — stage 2b: the join and the score
;;; ===================================================================

(defun tlf-of-path (path)
  "The top-level-form index a coverage record belongs to: the LAST
   element of its source path. Holds for branch records too —
   (:THEN 0 1 2) is top-level form 2."
  (let ((last (last path)))
    (and (consp last) (integerp (car last)) (car last))))

(defun branch-record-p (path)
  (and (consp path) (member (car path) '(:then :else))))

(defun index-coverage (coverage)
  "coverage is what SB-COVER:SAVE-COVERAGE returns: per file, a vector
   of source paths and a parallel bit vector of what ran. Returns a
   hash of NAMESTRING -> (hash of TLF -> list of (TOP-DOWN-PATH BRANCH-P
   HIT-P)). A record's source path is bottom-up and ends in the
   top-level-form index — (3 2 10) is subform 3 of subform 2 of form
   10, and a branch record is (:then 3 2 10). Reversed and stripped of
   the :then/:else, that is the top-down (10 2 3) a definition's own
   path can be matched against as a prefix."
  (let ((by-file (make-hash-table :test 'equal)))
    (dolist (entry coverage)
      (let* ((file (namestring (car entry)))
             (paths (cadr entry))
             (bits (cddr entry))
             (tbl (make-hash-table :test 'eql)))
        (loop for i from 0 below (length paths)
              for path = (aref paths i)
              for tlf = (tlf-of-path path)
              when tlf
                do (let* ((branch (branch-record-p path))
                          (numeric (if branch (cdr path) path)))
                     (push (list (reverse numeric) (and branch t) (= 1 (aref bits i)))
                           (gethash tlf tbl))))
        (setf (gethash file by-file) tbl)))
    by-file))

(defun records-for (def-path records)
  "The records under DEF-PATH, as (values expr-total expr-hit
   branch-total branch-hit). A top-level definition's path is (tlf) and
   owns every record of the form; a nested one owns its own subtree."
  (let ((et 0) (eh 0) (bt 0) (bh 0))
    (dolist (r records)
      (destructuring-bind (path branch hit) r
        (when (and (>= (length path) (length def-path))
                   (every #'eql def-path path))
          (if branch
              (progn (incf bt) (when hit (incf bh)))
              (progn (incf et) (when hit (incf eh)))))))
    (values et eh bt bh)))

(defun crap-score (cc coverage-fraction)
  "CRAP = CC^2 * (1 - cov)^3 + CC, with cov in [0,1]."
  (let ((u (- 1 (max 0 (min 1 coverage-fraction)))))
    (+ (* cc cc u u u) cc)))

(defun band (crap)
  (cond ((< crap 30) :acceptable)
        ((< crap 60) :attention)
        (t :high-risk)))

(defun join (artifact)
  "Join the complexity half to the coverage half on the top-level-form
   index. Returns (values SCORED FILE-STATUS).

   A file is scored only when its indices were verified. The three
   ways it can fail all end in a NAME, never in a number:
     :unjoinable — the compiler disagreed about an index
     :partial    — a read stopped part way; the prefix is still scored
     :not-loaded — no coverage records at all, because the workload's
                   system does not include the file. NOT 0% covered."
  (let* ((by-file (index-coverage (getf artifact :coverage)))
         (root (getf artifact :root))
         (scored '())
         (statuses '()))
    (dolist (f (getf artifact :files))
      (let* ((rel (getf f :file))
             (full (concatenate 'string root rel))
             (tbl (gethash full by-file))
             (status (getf f :status))
             (unjoinable (and (consp status) (eq :unjoinable (car status))))
             (state (cond (unjoinable :unjoinable)
                          ((null tbl) :not-loaded)
                          ((and (consp status) (eq :partial (car status))) :partial)
                          (t :ok))))
        (push (list :file rel :state state
                    :defs (length (getf f :defs))
                    :detail (when (consp status) (cdr status)))
              statuses)
        (when (and tbl (not unjoinable))
          (dolist (d (assign-ledger-keys
                      (mapcar (lambda (d) (list* :file rel d)) (getf f :defs))))
            (let ((records (gethash (getf d :tlf) tbl)))
              (when records
                (multiple-value-bind (etotal ehit btotal bhit)
                    (records-for (or (getf d :path) (list (getf d :tlf))) records)
                  ;; Branch coverage is the honest partner for a branch
                  ;; count, but straight-line code has no branch records
                  ;; at all — there, expression coverage IS the figure.
                  (let* ((use-branch (plusp btotal))
                         (cov (if use-branch
                                  (/ bhit (float btotal))
                                  (if (plusp etotal) (/ ehit (float etotal)) 0.0)))
                         (cc (getf d :cc)))
                    (push (list* :file rel
                                 :coverage cov
                                 :coverage-kind (if use-branch :branch :expression)
                                 :expr-total etotal :expr-hit ehit
                                 :branch-total btotal :branch-hit bhit
                                 :crap (crap-score cc cov)
                                 d)
                          scored)))))))))
    (values (nreverse scored) (nreverse statuses))))

(defun read-artifact (from)
  (let ((path (artifact-path from)))
    (unless (probe-file path)
      (error "No coverage artifact at ~A.~%Run (crap:collect-coverage) first ~
              — see the header of tools/crap.lisp for the cold command."
             (namestring path)))
    (with-open-file (in path :direction :input :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*read-eval* nil) (*package* (find-package :keyword)))
          (read in))))))

(defun pct (x) (* 100 x))

(defun report (&key (from *default-artifact*) (top 25) (kind :function)
                    (stream *standard-output*))
  "STAGE 2b. Join, score, and print. Runs anywhere — it needs only the
   artifact, not the engine."
  (let* ((artifact (read-artifact from)))
    (multiple-value-bind (scored statuses) (join artifact)
      (let* ((rows (if kind
                       (remove-if-not (lambda (d) (eq kind (getf d :kind))) scored)
                       scored))
             (sorted (sort (copy-list rows) #'> :key (lambda (d) (getf d :crap)))))
        (format stream "~&~%=========================================================~%")
        (format stream "  crap — change risk anti-patterns~%")
        (format stream "  CRAP = CC^2 * (1 - coverage)^3 + CC~%")
        (format stream "=========================================================~%~%")
        (format stream "  workload: ~S~%" (getf artifact :workload))
        (format stream "  system:   ~A~%" (getf artifact :system))
        (format stream "  measured: ~A~%"
                (multiple-value-bind (s m h d mo y)
                    (decode-universal-time (getf artifact :universal-time))
                  (declare (ignore s))
                  (format nil "~D-~2,'0D-~2,'0D ~2,'0D:~2,'0D" y mo d h m)))
        (format stream "  AND/OR counted: ~:[NO~;YES~]~%"
                (getf artifact :count-and-or))
        (when (getf artifact :workload-error)
          (format stream "~%  *****************************************************~%")
          (format stream "  *** THIS ARTIFACT'S WORKLOAD FAILED — NOT A RESULT ***~%")
          (format stream "  *****************************************************~%")
          (format stream "  ~A~%" (getf artifact :workload-error))
          (format stream "  Nothing ran, so everything below reads as untested.~%")
          (format stream "  Re-run the collection; do not read these numbers.~%"))
        (format stream "~%")

        ;; What could not be scored, and why — before any number, so a
        ;; reader never mistakes a partial table for the whole codebase.
        (flet ((in-state (state)
                 (remove-if-not (lambda (s) (eq state (getf s :state))) statuses)))
          (let ((unjoinable (in-state :unjoinable))
                (not-loaded (in-state :not-loaded))
                (partial (in-state :partial)))
          (format stream "  files: ~D scored, ~D not loaded by this workload, ~
                          ~D unjoinable, ~D partial~%"
                  (- (length statuses) (length unjoinable) (length not-loaded))
                  (length not-loaded) (length unjoinable) (length partial))
          (when unjoinable
            (format stream "~%  UNJOINABLE — the compiler disagreed about a ~
                            top-level form index.~%  These are NOT scored:~%")
            (dolist (s unjoinable)
              (format stream "    ~A~%" (getf s :file))
              (dolist (m (getf (getf s :detail) :mismatches))
                (format stream "      ~A: ours ~A, compiler ~A~%"
                        (getf m :name) (getf m :ours) (getf m :compiler)))))
          (when not-loaded
            (format stream "~%  NOT LOADED by ~A — reported, never scored 0%:~%"
                    (getf artifact :system))
            (dolist (s (subseq not-loaded 0 (min 6 (length not-loaded))))
              (format stream "    ~A (~D defs)~%" (getf s :file) (getf s :defs)))
            (when (> (length not-loaded) 6)
              (format stream "    ... and ~D more~%" (- (length not-loaded) 6))))))

        ;; What is deliberately outside the function table, BY NAME.
        ;; A definer that takes a function body and is not in
        ;; *project-function-definers* shows up here as a count, which
        ;; is the difference between an omission and a decision.
        (when (eq kind :function)
          (let ((h (make-hash-table :test 'equal)))
            (dolist (d scored)
              (unless (eq :function (getf d :kind))
                (incf (gethash (getf d :operator) h 0))))
            (let (rows) (maphash (lambda (k v) (push (cons k v) rows)) h)
              (when rows
                (format stream "~%  not in the function table (:other):~{ ~A ~D~^,~}~%"
                        (loop for (k . v) in (sort rows #'> :key #'cdr)
                              append (list k v)))))))

        (when (null sorted)
          (format stream "~%  nothing scored.~%")
          (return-from report (values nil statuses)))

        ;; The bands.
        (let* ((craps (mapcar (lambda (d) (getf d :crap)) sorted))
               (b1 (count-if (lambda (c) (< c 30)) craps))
               (b2 (count-if (lambda (c) (<= 30 c 60)) craps))
               (b3 (count-if (lambda (c) (> c 60)) craps))
               (n (length craps)))
          (format stream "~%  ~D definitions scored~%~%" n)
          (format stream "  0-30   acceptable  ~5D  ~A~%" b1 (bar b1 40 n))
          (format stream "  30-60  attention   ~5D  ~A~%" b2 (bar b2 40 n))
          (format stream "  60+    high risk   ~5D  ~A~%" b3 (bar b3 40 n)))

        (format stream "~%  top ~D by CRAP:~%~%" top)
        (format stream "    ~7@A ~4@A ~6@A  ~A~%" "crap" "cc" "cov" "definition")
        (dolist (d (subseq sorted 0 (min top (length sorted))))
          (format stream "    ~7,1F ~4D ~5,1F%~A ~A:~D ~A~%"
                  (getf d :crap) (getf d :cc) (pct (getf d :coverage))
                  (if (eq :expression (getf d :coverage-kind)) "e" " ")
                  (getf d :file) (getf d :line) (getf d :name)))

        ;; The actionable list: branchy AND barely tested.
        (let ((risky (remove-if-not
                      (lambda (d) (and (> (getf d :cc) 20)
                                       (< (getf d :coverage) 0.5)))
                      sorted)))
          (format stream "~%  CC > 20 and coverage < 50% — split it or test it ~
                          (~D):~%~%" (length risky))
          (dolist (d (subseq risky 0 (min top (length risky))))
            (format stream "    cc ~4D  cov ~5,1F%   ~A:~D ~A~%"
                    (getf d :cc) (pct (getf d :coverage))
                    (getf d :file) (getf d :line) (getf d :name))))

        (format stream "~%  (cov marked 'e' is expression coverage: the ~
                        definition has no~%   branch records, so there is ~
                        no branch coverage to report.)~%~%")
        (values sorted statuses)))))

;;; ===================================================================
;;; PART 8 — the ratchets (stage 3)
;;; ===================================================================
;;;
;;; WHY THERE ARE TWO, AND WHY ONE OF THEM IS NOT IN THE GATE.
;;;
;;; The scope's stage 3 was one line: "wire the 60+ band count into
;;; verify-everything as a ceiling." Building it surfaced a
;;; circularity that no amount of reading the scope would have shown:
;;;
;;;   CRAP needs per-function COVERAGE.
;;;   Coverage needs an instrumented build running a WORKLOAD.
;;;   The workload IS run-all.
;;;
;;; A CRAP suite inside run-all would therefore need run-all's
;;; coverage before run-all has run. The options were to gate against
;;; a stored artifact (which passes green against whatever code the
;;; artifact was built from — a ratchet that cannot see the change it
;;; is guarding is worse than none), or to split the metric along the
;;; line of what each half can actually see. Split:
;;;
;;;   CC-RATCHET   — the complexity half. No coverage, no engine,
;;;                  ~700 ms, deterministic. RUNS IN THE GATE.
;;;   RISK-RATCHET — the CRAP half, over the list the scope calls
;;;                  "split it or test it" (CC > 20 and coverage
;;;                  < 50%). RUNS AT THE END OF COLLECT-COVERAGE,
;;;                  which is the only place the data exists.
;;;
;;; Both follow *XSLT30-CEILING-SETS*' idiom: a ledger measured on the
;;; COMMITTED tree, moving in one direction, saying "tighten" when
;;; something improves. Neither carries headroom — unlike perf-ratchet,
;;; whose ratios flap with the machine, CC is an integer read off the
;;; source and coverage from a fixed workload is reproducible. A
;;; ratchet with slack it does not need is a ratchet that misses
;;; things.
;;;
;;; What each one asserts, in the scope's words: "a function may not
;;; ENTER the band; functions already in it are listed, not failed,
;;; until someone takes one out."

(defparameter *cc-threshold* 20
  "The article's line between \"high\" and \"very complex\". A function
   above it is in the ledger by name; a function that CROSSES it is a
   gate failure.")

(defparameter *cc-ledger-file* "tools/crap-cc-ledger.lisp")
(defparameter *risk-ledger-file* "tools/crap-risk-ledger.lisp")

(defun load-ledgers ()
  "Read both ledger files if present. Absent is not an error — a fresh
   checkout without ledgers gets an empty ratchet that SAYS it is
   empty, which is the honest state."
  (dolist (f (list *cc-ledger-file* *risk-ledger-file*))
    (let ((path (merge-pathnames f (project-root))))
      (when (probe-file path)
        (let ((*package* (find-package :crap)))
          (load path))))))

(defun functions-over (threshold &key (subdir "src/"))
  "(values DEFS UNREADABLE N-READ) — every :FUNCTION definition whose
   CC exceeds THRESHOLD, the files that could not be fully read, and
   how many were.

   UNREADABLE is returned rather than swallowed, and N-READ exists
   because of what the first run of this ratchet did: in a bare SBCL,
   129 of 229 files stop at their first symbol from an unloaded
   package, so 95 of 95 ledger entries had no function to match, every
   one was reported as \"gone from the band\", and THE RATCHET PASSED
   WITH ZERO FAILURES having checked nothing. A ratchet that cannot
   see the tree must say so, not agree with you."
  (let ((over '()) (unreadable '()) (n-read 0))
    (dolist (f (collect-defs :subdir subdir))
      (if (eq :ok (getf f :status))
          (incf n-read)
          (push (getf f :file) unreadable))
      (dolist (d (assign-ledger-keys
                  (mapcar (lambda (d) (list* :file (getf f :file) d)) (getf f :defs))))
        (when (and (eq :function (getf d :kind))
                   (> (getf d :cc) threshold))
          (push d over))))
    (values (sort over #'> :key (lambda (d) (getf d :cc)))
            (nreverse unreadable)
            n-read)))

(defun check-ledger (current ledger label stream
                     &key unreadable exact
                          (value-of (lambda (d) (getf d :cc)))
                          (describe (lambda (d) (format nil "cc ~D" (getf d :cc)))))
  "The shared ratchet body. CURRENT is a list of definitions that are
   in the band NOW; LEDGER is the accepted ((key . value) ...).
   Returns (values PASS FAIL UNCHECKED).

   EXACT (the CC ratchet; internal record plan-0144, review G8): the ledger counts exactly,
   so an entry whose value fell under its ceiling, or whose definition left
   the band, is a FAILURE until the ledger is re-emitted — a ceiling left
   above its reading is room a regression grows into unseen, gate-40's
   :stale rule. Without EXACT (the risk ledger, measured only when someone
   runs collect-coverage) both stay advice."
  (let ((pass 0) (fail 0) (seen (make-hash-table :test 'equal)))
    (dolist (d current)
      (let* ((key (ledger-key d))
             (entry (assoc key ledger :test #'string=))
             (value (funcall value-of d)))
        (setf (gethash key seen) t)
        (cond
          ((null entry)
           (incf fail)
           (format stream "~&  ~A ENTERED the band: ~A (~A)~%"
                   label key (funcall describe d))
           (format stream "    Nothing accepted it. Split it, test it, or add~%")
           (format stream "    it to the ledger in tools/crap.lisp saying why.~%"))
          ((> value (cdr entry))
           (incf fail)
           (format stream "~&  ~A WORSE: ~A is ~A, ceiling ~A~%"
                   label key value (cdr entry)))
          ((and exact (< value (cdr entry)))
           (incf fail)
           (format stream "~&  ~A improved: ~A is ~A, ceiling ~A — STALE: re-emit the ledger (crap:emit-cc-ceilings :write t)~%"
                   label key value (cdr entry)))
          (t
           (incf pass)
           (when (< value (cdr entry))
             (format stream "~&  ~A improved: ~A is ~A, ceiling ~A — TIGHTEN~%"
                     label key value (cdr entry)))))))
    ;; Entries with nothing to match. Two very different reasons, and
    ;; conflating them is what made the first run vacuous: a function
    ;; that IMPROVED out of the band is good news and its entry should
    ;; go, while one whose FILE WAS NEVER READ was simply not checked.
    (let ((unchecked 0))
      (dolist (entry ledger)
        (unless (gethash (car entry) seen)
          (cond ((some (lambda (f) (and (<= (length f) (length (car entry)))
                                        (string= f (car entry) :end2 (length f))))
                       unreadable)
                 (incf unchecked))
                (exact
                 (incf fail)
                 (format stream "~&  ~A gone from the band: ~A — STALE: remove its entry~%"
                         label (car entry)))
                (t
                 (format stream "~&  ~A gone from the band: ~A — remove its entry~%"
                         label (car entry))))))
      (values pass fail unchecked))))

(defun cc-ratchet (&key (subdir "src/") (stream *standard-output*) verbose-unreadable)
  "STAGE 3, gate half. No function may cross *CC-THRESHOLD* without
   being accepted, and no accepted function may grow. Needs no
   coverage, no instrumentation and no engine — this is exactly the
   half of CRAP that can be checked on every change.

   Returns (values PASS FAIL)."
  (multiple-value-bind (over unreadable n-read) (functions-over *cc-threshold* :subdir subdir)
    ;; Both ledgers age. The CC one is checked right here, every run;
    ;; the risk one only when someone runs collect-coverage, and
    ;; nothing schedules that. So its date is printed where people
    ;; look, because a ledger nobody has regenerated in a month is a
    ;; fact about the project, not about the code.
    (format stream "~&  cc-ratchet: CC ledger ~A (~A); risk ledger ~A (~A, ~A)~%"
            (getf *cc-ledger-provenance* :commit "none")
            (getf *cc-ledger-provenance* :measured "never")
            (getf *risk-ledger-provenance* :commit "none")
            (getf *risk-ledger-provenance* :measured "never")
            (getf *risk-ledger-provenance* :workload "no workload"))
    (when unreadable
      ;; Permanent and expected: ~20 files under src/ belong to systems
      ;; the gate does not load (clos-navigator, graph, form-schema,
      ;; web), so their packages do not exist and the CL reader stops.
      ;; Their complexity is outside this ratchet exactly as their
      ;; correctness is outside the gate. One line, because it is every
      ;; run — but never silence, because a NEW unreadable file would
      ;; take its functions out of reach without saying so.
      (format stream "~&  cc-ratchet: ~D file(s) outside reach (systems the gate ~
                      does not load)~%" (length unreadable))
      (when verbose-unreadable
        (dolist (f unreadable) (format stream "    ~A~%" f))))
    (multiple-value-bind (pass fail unchecked)
        (check-ledger over *cc-ceilings* "cc-ratchet" stream :unreadable unreadable :exact t)
      (when (and (zerop fail) (null *cc-ceilings*))
        ;; TWO CORRECTIONS to what this used to say, and both were the
        ;; difference between a command and a gesture. It said `run
        ;; (crap:emit-cc-ceilings)': without `:write t' that function
        ;; PRINTS the ledger and writes nothing, so following the
        ;; instruction exactly left the ledger just as empty; and the
        ;; ledger has to be measured in the image that ran the gate, not
        ;; in a fresh one — the first ledger was made with only /impl
        ;; loaded and missed two over-threshold functions in a file the
        ;; streamability suite loads (see *CC-CEILINGS*).
        ;;
        ;; This message is printed FROM INSIDE such an image, so the
        ;; in-image form is the one to follow; the cold command is for
        ;; the reader who met this in a log. Note it loads crap.lisp
        ;; BEFORE verify-everything: the gate runs this suite only when
        ;; `(find-package "CRAP")' already answers, and does not load it
        ;; itself.
        (format stream "~&  cc-ratchet: ledger EMPTY — in THIS image, run ~
                        (crap:emit-cc-ceilings :write t)~%~
                        ~&    — the `:write t' is what makes it write, and the ledger must be~%~
                        ~&      measured where the gate ran. From cold, from the project root:~%~
                        ~&        sbcl --dynamic-space-size 3072 --non-interactive \\~%~
                        ~&             --load ~~/quicklisp/setup.lisp \\~%~
                        ~&             --eval '(load \"tools/crap.lisp\")' \\~%~
                        ~&             --eval '(load \"tools/verify-everything.lisp\")' \\~%~
                        ~&             --eval '(cl-xml-vocabularies/verify:run-all :include-qt3 t)' \\~%~
                        ~&             --eval '(crap:emit-cc-ceilings :write t)'~%"))
      ;; VACUITY IS A FAILURE, NOT A NOTE, and it is counted against
      ;; the LEDGER rather than against a file total: what matters is
      ;; not how much of the tree this image could read but how much of
      ;; what the ledger promises to watch actually got watched. The
      ;; first version of this ratchet reported green in a bare SBCL
      ;; having matched 0 of 95 entries, because 129 files would not
      ;; read and every entry looked like a function that had improved
      ;; out of the band.
      (when (plusp unchecked)
        (format stream "~&  cc-ratchet: REFUSING — ~D of ~D ledger entries could ~
                        not be checked~%    because their files did not read in ~
                        this image (~D of ~D files read).~%    Run where the gate ~
                        runs; a bare SBCL stops at the first symbol~%    of an ~
                        unloaded package, and a ratchet that cannot see the tree~%~
                            must say so rather than agree with you.~%"
                unchecked (length *cc-ceilings*) n-read (+ n-read (length unreadable)))
        (incf fail))
      (values pass fail))))

(defun risky-definitions (scored)
  (remove-if-not (lambda (d) (and (eq :function (getf d :kind))
                                  (> (getf d :cc) *cc-threshold*)
                                  (< (getf d :coverage) 0.5)))
                 scored))

(defun risk-ratchet (scored statuses workload &key (stream *standard-output*))
  "STAGE 3, coverage half. SCORED and STATUSES are JOIN's two values;
   WORKLOAD is the artifact's. Returns (values PASS FAIL), or
   (values 0 0) with a message when there is nothing honest to check.

   Two refusals, both found by asking what the first version would
   have said in the wrong circumstances: under a workload other than
   the ledger's, every entry is a new arrival or a departure and
   neither is news about the code; and a file the workload did not
   load has entries that were NOT CHECKED, which must not read as
   functions that improved out of the band."
  (let ((ledger-workload (getf *risk-ledger-provenance* :workload)))
    (when (null *risk-ledger*)
      (format stream "~&  risk-ratchet: ledger EMPTY — run (crap:emit-risk-ledger :write t).~%")
      (return-from risk-ratchet (values 0 0)))
    (unless (eq workload ledger-workload)
      (format stream "~&  risk-ratchet: not run — the ledger was measured under ~S, ~
                      this artifact is ~S.~%" ledger-workload workload)
      (return-from risk-ratchet (values 0 0)))
    (let ((unloaded (loop for st in statuses
                          unless (member (getf st :state) '(:ok :partial))
                            collect (getf st :file))))
      (multiple-value-bind (pass fail unchecked)
          (check-ledger (risky-definitions scored) *risk-ledger* "risk-ratchet" stream
                        :unreadable unloaded
                        :describe (lambda (d) (format nil "cc ~D, cov ~,1F%"
                                                      (getf d :cc)
                                                      (* 100 (getf d :coverage)))))
        (when (plusp unchecked)
          (format stream "~&  risk-ratchet: REFUSING — ~D of ~D ledger entries are in ~
                          files this run did not load.~%"
                  unchecked (length *risk-ledger*))
          (incf fail))
        (values pass fail)))))

;;; --- generators: a ledger is emitted, never hand-typed -------------

(defun git-commit ()
  (or (ignore-errors
       (string-trim '(#\Newline #\Space)
                    (uiop:run-program (list "git" "-C" (namestring (project-root))
                                            "rev-parse" "--short" "HEAD")
                                      :output :string)))
      "unknown"))

(defun timestamp ()
  (multiple-value-bind (s m h d mo y) (decode-universal-time (get-universal-time) 0)
    (declare (ignore s))
    (format nil "~D-~2,'0D-~2,'0D ~2,'0D:~2,'0D UTC" y mo d h m)))

(defun harvest-ledger-annotations (file)
  "Read the ledger at FILE and return an alist of (KEY . COMMENT-LINES)
   — every run of `;;` lines that immediately precedes a row, keyed by
   that row's ledger key.

   WHY THIS EXISTS. A ledger is emitted, never hand-typed, and the
   header says so. That instruction works: nobody edits the numbers.
   What people write instead is PROSE beside an entry saying WHY it was
   raised, which is the whole point of a ratchet — a raise is supposed
   to be deliberate and on notice, and the notice is the sentence.
   Until 2026-08-31 EMIT-LEDGER wrote only (key . value) pairs, so
   every regeneration deleted all of it, silently. Measured over this
   file's own history: 2 -> 13 -> 22 -> 46 -> 73 comment lines
   accumulated across four commits, then back to 2 in one (db5946f,
   item 24 phase 7) — 71 lines destroyed, six entries' reasons gone,
   including one that read \"RAISED DELIBERATELY AND ON NOTICE, not
   accepted\".

   A GENERATED file is only safely regenerable if the generator can
   reproduce everything in it. A do-not-hand-edit header does not make
   that true; it only says which half people will edit anyway. So the
   generator now READS BEFORE IT WRITES.

   It reads everything EMIT-LEDGER writes, or the second emit loses
   what the first kept (internal record plan-0167, decision 148). Two places did not
   read until then. The first row's block begins ON the list's opening
   `'(' line — EMIT-LEDGER writes the block's first line straight after
   it — so the text after `'(' is that block's first line; read as
   neither comment nor row, it was dropped, one line more per emit. And
   the ORPHANED ANNOTATIONS tail: each `;;;; KEY' line there opens the
   block of the key it names, which is harvested under that key (the
   writer then carries it forward, or reattaches it if the row is back);
   under the banners' reset it survived exactly one emit.

   Returns NIL when FILE does not exist — a first emit has nothing to
   preserve."
  (let ((path (merge-pathnames file (project-root))))
    (when (probe-file path)
      (with-open-file (in path)
        (loop with pending = '()
              with acc = '()
              with in-orphans = nil
              with orphan-key = nil
              for line = (read-line in nil)
              while line
              do (let ((trimmed (string-left-trim '(#\Space #\Tab) line)))
                   (cond
                     ;; A `;;;;` banner is the generator's own header,
                     ;; never an annotation — but in the ORPHANED tail a
                     ;; `;;;; KEY' line closes the block before it and
                     ;; names the key of the one after.
                     ((and (>= (length trimmed) 4) (string= ";;;;" trimmed :end2 4))
                      (when (and orphan-key pending)
                        (push (cons orphan-key (nreverse pending)) acc))
                      (setf pending '() orphan-key nil)
                      (let ((text (string-trim '(#\Space #\Tab) (subseq trimmed 4))))
                        (cond ((eql 0 (search "ORPHANED ANNOTATIONS" text))
                               (setf in-orphans t))
                              ((and in-orphans (plusp (length text))
                                    (not (eql 0 (search "Kept because" text))))
                               (setf orphan-key text)))))
                     ((and (>= (length trimmed) 2) (string= ";;" trimmed :end2 2))
                      (push line pending))
                     ((and pending (>= (length trimmed) 1) (char= (char trimmed 0) #\())
                      (let ((key (ignore-errors (car (read-from-string trimmed)))))
                        (when (stringp key)
                          (push (cons key (nreverse pending)) acc)))
                      (setf pending '()))
                     ;; The list's opening line, carrying the first row's
                     ;; first comment line after the `'('.
                     ((and (>= (length trimmed) 2) (string= "'(" trimmed :end2 2)
                           (let ((rest (string-left-trim '(#\Space #\Tab) (subseq trimmed 2))))
                             (and (>= (length rest) 2) (string= ";;" rest :end2 2))))
                      (setf pending (list (subseq trimmed 2))))
                     (t (setf pending '()))))
              finally (when (and orphan-key pending)
                        (push (cons orphan-key (nreverse pending)) acc))
                      (return (nreverse acc)))))))

(defun emit-ledger (rows name provenance stream &key (provenance-var nil)
                                                     annotations
                                                     (report *standard-output*))
  "Write one ledger as a loadable file body: a header a person can
   read, the provenance as data, and the rows. The file is loaded with
   *PACKAGE* bound to CRAP, so the symbols need no prefix.

   ANNOTATIONS is the alist HARVEST-LEDGER-ANNOTATIONS returned from
   the file about to be superseded; each entry's comment block is
   re-attached above its row. A block whose key is no longer in ROWS —
   the function dropped below threshold, or was renamed — is NOT
   dropped silently, which would be the same loss one release later:
   it is written at the tail under an ORPHANED banner, carrying the key
   it was attached to, and REPORT gets a line naming it. Deciding what
   a stale reason is worth is a reader's job; losing it is not the
   generator's call to make."
  (format stream ";;;; GENERATED — rows are emitted; do not edit numbers upward by hand.~%")
  (format stream ";;;; Comments BESIDE a row are preserved across regeneration ~
                   (HARVEST-LEDGER-ANNOTATIONS) — write the reason for a raise here.~%")
  (format stream ";;;; ~{~(~A~) ~A~^, ~}~%~%" provenance)
  (when provenance-var
    (format stream "(setf ~A~%      '~S)~%~%" provenance-var provenance))
  (format stream "(setf ~A~%      '(" name)
  ;; Written as plain conditionals, not a nested ~:[~;~]: the first cut
  ;; of this loop spelled the block/first cases as one directive, and
  ;; the untaken branch did not consume its argument, so every
  ;; annotated row emitted as `(NIL . src/eval/eval.lisp
  ;; APPLY-XS-CONSTRUCTOR)` -- a corrupted ledger from the very commit
  ;; that was fixing ledger corruption. Caught by the FIXPOINT cell
  ;; (emit, then re-harvest what was emitted), which is the cell worth
  ;; keeping: a generator that cannot read its own output has not
  ;; preserved anything, it has only postponed the loss by one run.
  (loop for (key . value) in rows
        for first = t then nil
        for block = (cdr (assoc key annotations :test #'equal))
        do (cond (block
                  (unless first (format stream "~%"))
                  (dolist (line block) (format stream "~A~%" line))
                  (format stream "        "))
                 ((not first) (format stream "~%        ")))
           (format stream "(~S . ~D)" key value))
  (format stream "))~%")
  (let ((orphans (remove-if (lambda (a) (assoc (car a) rows :test #'equal)) annotations)))
    (when orphans
      (format stream "~%;;;; ORPHANED ANNOTATIONS — the rows these described are no ~
                      longer over threshold.~%;;;; Kept because deleting a reason is ~
                      not the generator's call; delete by hand when it is settled.~%")
      (dolist (o orphans)
        (format stream ";;;; ~A~%" (car o))
        (dolist (line (cdr o)) (format stream "~A~%" line)))
      (format report "~&  NOTE: ~D ledger annotation~:P orphaned (row gone): ~{~A~^, ~}~%"
              (length orphans) (mapcar #'car orphans)))))

(defun write-or-print (thunk write file stream)
  (if write
      (let ((path (merge-pathnames file (project-root))))
        (with-open-file (o path :direction :output :if-exists :supersede)
          (funcall thunk o))
        (format stream "~&  wrote ~A~%" (namestring path)))
      (funcall thunk stream)))

(defun emit-cc-ceilings (&key (subdir "src/") write (stream *standard-output*))
  "Generate the CC ledger for the current tree; WRITE it to
   *CC-LEDGER-FILE* or print it. Run where the gate runs — after a
   full RUN-ALL — and read the files-read count it reports."
  (multiple-value-bind (over unreadable n-read) (functions-over *cc-threshold* :subdir subdir)
    (let ((provenance (list :measured (timestamp) :commit (git-commit)
                            :files-read n-read
                            :files-total (+ n-read (length unreadable))
                            :threshold *cc-threshold*)))
      (when (and *cc-ledger-provenance*
                 (< n-read (getf *cc-ledger-provenance* :files-read 0)))
        (format stream "~&  WARNING: this image reads ~D files; the current ledger ~
                        was measured over ~D.~%  Generate after a full run-all.~%"
                n-read (getf *cc-ledger-provenance* :files-read)))
      ;; HARVEST BEFORE WRITE-OR-PRINT: it opens the file :SUPERSEDE,
      ;; so anything not read by this point is already gone.
      (let ((annotations (harvest-ledger-annotations *cc-ledger-file*)))
        (write-or-print
         (lambda (o) (emit-ledger (mapcar (lambda (d) (cons (ledger-key d) (getf d :cc))) over)
                                  "*cc-ceilings*" provenance o
                                  :provenance-var "*cc-ledger-provenance*"
                                  :annotations annotations
                                  :report stream))
         write *cc-ledger-file* stream))
      (values (length over) n-read))))

(defun ledger-lines-sans-provenance (path)
  "PATH's lines without the provenance: the header line that says when and
   where it was measured (`;;;; measured …') and the *CC-LEDGER-PROVENANCE*
   form, through the blank line closing it. Found by what they say, not by
   number: a regeneration rewrites exactly these, by design."
  (with-open-file (in path :external-format :utf-8)
    (let ((skipping nil) (kept '()))
      (loop for line = (read-line in nil)
            while line
            do (let ((trimmed (string-left-trim '(#\Space #\Tab) line)))
                 (when (eql 0 (search "(setf *cc-ledger-provenance*" trimmed :test #'char-equal))
                   (setf skipping t))
                 (unless (or skipping (eql 0 (search ";;;; measured " trimmed)))
                   (push line kept))
                 (when (and skipping (zerop (length trimmed)))
                   (setf skipping nil))))
      (nreverse kept))))

(defun cc-ledger-fixpoint (&key (stream *standard-output*))
  "THE EMITTER'S FIXPOINT, gate half (internal record plan-0174, decision 167). Copy the
   committed CC ledger to a temp file, EMIT-CC-CEILINGS into it twice with
   *CC-LEDGER-FILE* bound to it, and require each emit equal to the
   committed ledger outside its provenance (LEDGER-LINES-SANS-PROVENANCE).
   The committed file is never written.

   WHY. A ledger is only safely regenerable if the generator reproduces
   everything in it, and until internal record plan-0167 it did not: the first row's first
   comment line was lost on every emit, and an orphaned annotation survived
   exactly one. Nothing in the gate could see that, because the ratchet
   reads the rows and only the rows. Two emits, because the first loss
   compounded, one line more per emit: emit-2 is the one that says the
   harvester reads back what the writer wrote.

   Needs the image CC-RATCHET runs in: the rows are the committed ones only
   where the gate's systems are loaded (a bare image reads fewer files and
   emits fewer rows). Returns (values PASS FAIL), one check per emit."
  (let* ((committed (merge-pathnames *cc-ledger-file* (project-root)))
         (temp (uiop:tmpize-pathname
                (merge-pathnames "crap-cc-fixpoint.lisp" (uiop:temporary-directory))))
         (want (ledger-lines-sans-provenance committed))
         (pass 0) (fail 0))
    (unwind-protect
         (progn
           (uiop:copy-file committed temp)
           (dolist (n '(1 2))
             (let ((*cc-ledger-file* (namestring temp)))
               (emit-cc-ceilings :write t :stream (make-broadcast-stream)))
             (let* ((got (ledger-lines-sans-provenance temp))
                    (lost (remove-if (lambda (l) (member l got :test #'string=)) want))
                    (new (remove-if (lambda (l) (member l want :test #'string=)) got)))
               (cond ((equal got want) (incf pass))
                     (t (incf fail)
                        (format stream "~&  crap-cc-fixpoint: emit-~D differs from ~A outside ~
                                        its provenance — ~D line(s) lost, ~D new~%"
                                n *cc-ledger-file* (length lost) (length new))
                        (dolist (l lost) (format stream "    lost: ~A~%" l))
                        (dolist (l new) (format stream "    new:  ~A~%" l)))))))
      (ignore-errors (delete-file temp)))
    (values pass fail)))

(defun emit-risk-ledger (&key (from *default-artifact*) write (stream *standard-output*))
  "Generate the risk ledger from a coverage artifact; WRITE it to
   *RISK-LEDGER-FILE* or print it."
  (let* ((artifact (read-artifact from))
         (scored (join artifact))
         (risky (sort (risky-definitions scored) #'> :key (lambda (d) (getf d :cc))))
         (provenance (list :measured (timestamp) :commit (git-commit)
                           :workload (getf artifact :workload)
                           :definitions-scored (length scored)
                           :threshold *cc-threshold*)))
    (when (getf artifact :workload-error)
      (error "Refusing to generate a risk ledger from a FAILED workload (~A)."
             (getf artifact :workload-error)))
    (let ((annotations (harvest-ledger-annotations *risk-ledger-file*)))
      (write-or-print
       (lambda (o) (emit-ledger (mapcar (lambda (d) (cons (ledger-key d) (getf d :cc))) risky)
                                "*risk-ledger*" provenance o
                                :provenance-var "*risk-ledger-provenance*"
                                :annotations annotations
                                :report stream))
       write *risk-ledger-file* stream))
    (length risky)))

;;; ===================================================================
;;; PART 8 — self-test: the rule table against hand-counted forms
;;; ===================================================================
;;;
;;; The rule table IS the metric, so it gets pinned rather than
;;; trusted. Each case below was counted by hand first. The awkward
;;; ones are the point: a CASE key list that happens to spell (AND OR
;;; NOT) is data and must count nothing, a quoted IF is data, a LAMBDA
;;; passed to MAPCAR is code and counts into its enclosing definition.

(defparameter *self-test-cases*
  '((1 (defun f (x) x)                                    "straight line")
    (2 (defun f (x) (if x 1 2))                           "one IF")
    (2 (defun f (x) (when x 1))                           "WHEN")
    (2 (defun f (x) (unless x 1))                         "UNLESS")
    (3 (defun f (x) (cond ((a) 1) ((b) 2) (t 3)))         "COND: T is not a decision")
    (3 (defun f (x) (and a b c))                          "AND is n-1")
    (1 (defun f (x) (and a))                              "one-armed AND is not a branch")
    (3 (defun f (x) (case x (1 :a) (2 :b) (t :c)))        "CASE: OTHERWISE is not a decision")
    (2 (defun f (x) (case x ((and or not) :a)))           "CASE keys are DATA, not an AND")
    (3 (defun f (x) (loop for i in x when (p i) collect i)) "LOOP + its WHEN")
    (2 (defun f (x) (loop for i in x collect i))          "plain LOOP")
    (2 (defun f (x) (loop while (p x) do (g)))            "LOOP WHILE is one test, not two")
    (3 (defun f (x) (loop for i in x while (p i) do (g))) "FOR and WHILE are two tests")
    (2 (defun f (x) (loop (g x)))                         "bare LOOP still has its back edge")
    (2 (defun f (x) (loop repeat 3 do (g)))               "REPEAT is the iteration's own test")
    (1 (defun f (x) (declare (type (or null string) x)) x) "type union in DECLARE is not a branch")
    (1 (defun f (x) (the (or null fixnum) x))             "type union in THE is not a branch")
    (1 (defun f (x) (check-type x (or null string)) x)    "type union in CHECK-TYPE is not a branch")
    (2 (defun f (x) (the fixnum (if x 1 2)))              "but THE's value form is code")
    (3 (defun f (x) (dolist (i x) (when i (return))))     "DOLIST + WHEN")
    (1 (defun f (x) '(if a b))                            "quoted IF is data")
    (1 (defun f (x) (list :if :cond :and))                "keywords are not operators")
    (3 (defun f (x) (handler-case (g) (error () 1) (warning () 2))) "two handlers")
    (2 (defun f (x) (ignore-errors (g)))                  "IGNORE-ERRORS is a handler")
    (2 (defun f (x) (mapcar (lambda (y) (if y 1 2)) x))   "the LAMBDA counts, MAPCAR does not")
    (1 (defun f (x) (assert (plusp x)))                   "ASSERT is not a branch")
    (2 (defun f (x) (let ((a (and p q))) a))              "AND in a binding value")
    (3 (defun f (x) (cond ((and p q) 1) (t 2)))           "AND inside a COND test")
    (3 (defun f (x) (let* ((a (if p 1 2)) (b (when q 3))) (list a b))) "two binding values")
    (2 (defun f (x) (flet ((g (y) (if y 1 2))) (g x)))    "FLET body counts into the defun")
    (4 (defun f (x) (if (and a b) (when c 1) 2))          "nesting adds up")
    (1 (defmethod f ((x integer)) x)                      "DEFMETHOD base")
    (2 (defun f (x) (or a b))                             "OR is n-1"))
  "(EXPECTED-CC FORM DESCRIPTION), every expectation counted by hand.")

(defun self-test (&key (stream *standard-output*))
  "Check the walker against hand-counted forms. Returns (values PASS FAIL)."
  (let ((pass 0) (fail 0))
    (format stream "~&~%  crap self-test — rule table vs hand counts~%~%")
    (dolist (case *self-test-cases*)
      (destructuring-bind (expected form why) case
        (let ((got (cc-of-form form)))
          (if (= got expected)
              (progn (incf pass)
                     (format stream "    ok   cc ~2D  ~A~%" got why))
              (progn (incf fail)
                     (format stream "    FAIL expected ~D, got ~D — ~A~%    ~5T~S~%"
                             expected got why form))))))
    ;; AND/OR off is the other supported policy and must also hold.
    (let ((got (cc-of-form '(defun f (x) (and a b c)) :count-and-or nil)))
      (if (= got 1)
          (progn (incf pass) (format stream "    ok   cc  1  AND/OR off~%"))
          (progn (incf fail) (format stream "    FAIL AND/OR off: expected 1, got ~D~%" got))))
    ;; Definitions nested in wrapper forms must be found, with the
    ;; path that lets their coverage be filtered exactly.
    (let* ((tlf '(let ((n 0)) (defun next () (incf n)) (defun peek () n)))
           (found (definitions-in tlf (list 10)))
           (paths (mapcar #'cdr found)))
      (if (equal paths '((10 2) (10 3)))
          (progn (incf pass) (format stream "    ok   nested defuns found at (10 2) (10 3)~%"))
          (progn (incf fail) (format stream "    FAIL nested defuns: got paths ~S~%" paths))))
    ;; And the prefix filter: records under (10 2) belong to the first.
    (multiple-value-bind (et eh bt bh)
        (records-for '(10 2) '(((10 2 1) nil t) ((10 2 1 0) t nil) ((10 3 1) nil t) ((10) nil t)))
      (if (and (= et 1) (= eh 1) (= bt 1) (= bh 0))
          (progn (incf pass) (format stream "    ok   path-prefix filter owns exactly its subtree~%"))
          (progn (incf fail) (format stream "    FAIL path-prefix filter: ~D ~D ~D ~D~%" et eh bt bh))))
    ;; THE RATCHET MUST BE ABLE TO FAIL. Every case below is a
    ;; synthetic ledger run: a ratchet nobody has watched go red is an
    ;; assumption, and this file has already shipped one instrument
    ;; (the first cc-ratchet) that passed green having checked nothing.
    (let ((ledger '(("f.lisp A" . 30) ("f.lisp B" . 25)))
          (null-stream (make-broadcast-stream)))
      (flet ((run (defs &optional unreadable exact)
               (multiple-value-list
                (check-ledger defs ledger "t" null-stream :unreadable unreadable :exact exact)))
             (def (name cc) (list :file "f.lisp" :name name :cc cc :kind :function)))
        (dolist (case (list
                       ;; (pass fail unchecked)
                       ;; at ceiling: passes
                       (list "at ceiling passes" (run (list (def "A" 30))) '(1 0 0))
                       ;; below ceiling: passes, and says tighten
                       (list "below ceiling passes" (run (list (def "A" 20))) '(1 0 0))
                       ;; above ceiling: FAILS
                       (list "growth FAILS" (run (list (def "A" 31))) '(0 1 0))
                       ;; not in ledger, over threshold: FAILS
                       (list "new arrival FAILS" (run (list (def "C" 99))) '(0 1 0))
                       ;; several at once
                       (list "two failures counted" (run (list (def "A" 31) (def "C" 99))) '(0 2 0))
                       ;; THE VACUITY CASE. Nothing readable, so nothing
                       ;; matched — and the ledger's entries must come back
                       ;; as UNCHECKED, not as functions that improved out
                       ;; of the band. This is the distinction whose absence
                       ;; made the first cc-ratchet report green over a tree
                       ;; it had not read.
                       (list "unreadable is UNCHECKED, not gone" (run '() '("f.lisp")) '(0 0 2))
                       ;; EXACT, the CC ratchet's mode (internal record plan-0144): a
                       ;; ceiling above its reading, or an entry whose
                       ;; definition left the band, FAILS; unread stays
                       ;; UNCHECKED
                       (list "exact: below ceiling FAILS" (run (list (def "A" 20) (def "B" 25)) nil t) '(1 1 0))
                       (list "exact: gone from the band FAILS" (run (list (def "A" 30)) nil t) '(1 1 0))
                       (list "exact: at ceiling passes" (run (list (def "A" 30) (def "B" 25)) nil t) '(2 0 0))
                       (list "exact: unreadable is still UNCHECKED" (run '() '("f.lisp") t) '(0 0 2))))
          (destructuring-bind (why got want) case
            (if (equal got want)
                (progn (incf pass) (format stream "    ok   ratchet ~A~%" why))
                (progn (incf fail)
                       (format stream "    FAIL ratchet ~A: got ~S want ~S~%" why got want)))))))
    ;; Ledger keys: same name twice in one file gets #2, first keeps
    ;; the plain key (so no existing ledger entry changed when this
    ;; rule arrived).
    (let ((keys (mapcar (lambda (d) (getf d :key))
                        (assign-ledger-keys
                         (list (list :file "f.lisp" :name "A") (list :file "f.lisp" :name "B")
                               (list :file "f.lisp" :name "A") (list :file "f.lisp" :name "A"))))))
      (if (equal keys '("f.lisp A" "f.lisp B" "f.lisp A#2" "f.lisp A#3"))
          (progn (incf pass) (format stream "    ok   ledger keys: repeats get #2 #3, first is plain~%"))
          (progn (incf fail) (format stream "    FAIL ledger keys: ~S~%" keys))))
    ;; risk-ratchet under the wrong workload must decline, not judge.
    (let ((*risk-ledger* '(("f.lisp A" . 30)))
          (*risk-ledger-provenance* '(:workload :gate))
          (null-stream (make-broadcast-stream)))
      (let ((got (multiple-value-list (risk-ratchet '() '() :ratchet :stream null-stream))))
        (if (equal got '(0 0))
            (progn (incf pass) (format stream "    ok   risk-ratchet declines a foreign workload~%"))
            (progn (incf fail) (format stream "    FAIL risk-ratchet foreign workload: ~S~%" got))))
      ;; and a ledger entry in a file the workload did not load is
      ;; UNCHECKED — a refusal, not a departure.
      (let ((got (multiple-value-list
                  (risk-ratchet '() '((:file "f.lisp" :state :not-loaded)) :gate :stream null-stream))))
        (if (equal got '(0 1))
            (progn (incf pass) (format stream "    ok   risk-ratchet refuses on an unloaded ledger file~%"))
            (progn (incf fail) (format stream "    FAIL risk-ratchet unloaded file: ~S~%" got)))))
    (format stream "~%  ~D passed, ~D failed~%~%" pass fail)
    (values pass fail)))

;;; The ledgers are data files beside this one; see *CC-CEILINGS*.
(load-ledgers)

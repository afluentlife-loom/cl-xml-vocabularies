;;;; spec-rule-conformance.lisp — are the declared normative sentences
;;;; still what the REC says, and is the engine still calling them?
;;;;
;;;; The sibling of tools/spec-code-conformance.lisp. That one checks
;;;; every code RAISED in src/ is declared in +SPEC-ERROR-CODES+; this
;;;; one checks every sentence DECLARED in *SPEC-RULES* is present
;;;; verbatim in the document it cites, and that the function it names
;;;; exists.
;;;;
;;;; WHY VERBATIM AND NOT SIMILAR. `spec-prose:audit-codes` already
;;;; ranks glosses against the spec by keyword overlap, and 2026-08-28
;;;; measured what that cannot see: FOCA0002's gloss had been narrowed
;;;; to `fn:QName`, the consumer F&O's own summary sentence also names,
;;;; so the WRONG description scored BETTER than a correct general one
;;;; would have. A similarity metric rewards a paraphrase that drifts
;;;; toward the words it is compared against. Exact containment has no
;;;; such gradient: the sentence is there or it is not.
;;;;
;;;; The cost is that a rule may not paraphrase, only re-indent. That
;;;; is the constraint doing its job — the judgment-census skill's
;;;; standing rule is that a rule you can restate in your own words is
;;;; a rule you have not read.

(unless (find-package "CL-XML-VOCABULARIES/SPEC-PROSE")
  (load (merge-pathnames "spec-prose.lisp"
                         (or *load-truename* *default-pathname-defaults*))))

;; SPEC-COPIES (tools/spec-copies.lisp, internal record plan-0683): a rule whose cited copy
;; this tree lacks skips its reading cells by the copy's name
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

(defpackage #:cl-xml-vocabularies/spec-rule-conformance
  (:nicknames #:spec-rule-conformance)
  (:use #:cl)
  (:local-nicknames (#:prose #:cl-xml-vocabularies/spec-prose))
  (:export #:run #:collapse-whitespace))

(in-package #:cl-xml-vocabularies/spec-rule-conformance)

(defun collapse-whitespace (s)
  "S with every run of whitespace collapsed to one space and the ends
   trimmed — the form `prose:stripped-text` renders a document in, so a
   quote written across source lines compares equal to the same words
   in the REC."
  (let ((out (make-string-output-stream)) (pending nil) (started nil))
    (loop for c across s
          do (if (member c '(#\Space #\Tab #\Newline #\Return #\Page))
                 (setf pending started)
                 (progn (when pending (write-char #\Space out))
                        (setf pending nil started t)
                        (write-char c out))))
    (get-output-stream-string out)))

(defun %rules ()
  (let ((tbl (find-symbol "*SPEC-RULES*" "CL-XML-VOCABULARIES/EVAL")))
    (if (and tbl (boundp tbl))
        (let (out) (maphash (lambda (k v) (declare (ignore k)) (push v out))
                            (symbol-value tbl))
             out)
        '())))

(defun %slot (rule name)
  (funcall (find-symbol name "CL-XML-VOCABULARIES/EVAL") rule))

(defun %declared-codes ()
  "The codes +SPEC-ERROR-CODES+ declares."
  (let ((sym (find-symbol "+SPEC-ERROR-CODES+" "CL-XML-VOCABULARIES/EVAL")))
    (and sym (boundp sym) (mapcar #'first (symbol-value sym)))))

(defun %raise-sites ()
  "CODE -> list of file:line, from the raise-site scanner. Reused rather
   than re-derived: a second scanner is a second thing to drift."
  (let ((f (find-symbol "SCAN-SOURCES" "CL-XML-VOCABULARIES/SPEC-CODE-CONFORMANCE")))
    (if (and f (fboundp f))
        (funcall f)
        (make-hash-table :test 'equal))))

(defvar *xslt-host* nil
  "True while an XSLT rule's entailments are discharged: its :EVALUATES
   rows are XPath in an XSLT host, where the XSLT-defined functions
   (system-property, function-available, ...) are in the static context.
   An F&O or XPath rule's are XPath run alone, where they are not.")

(defun %evaluate (expr)
  (let ((f (find-symbol "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL"))
        (str (find-symbol "TO-XPATH-STRING" "CL-XML-VOCABULARIES/FN")))
    (handler-case (princ-to-string (funcall str (funcall f expr :xslt-host *xslt-host*)))
      (error (c)
        (let ((m (cl-ppcre:scan-to-strings "[A-Z]{4}[0-9]{4}" (princ-to-string c))))
          (format nil "ERR:~a" (or m "?")))))))

(defvar +transform-unavailable+ "XSLT-ABSENT"
  "What %TRANSFORM answers when the XSLT system is not in the image.

   A distinguished value rather than a failure: this file is
   documented as runnable standalone against the EVAL subsystem, and
   an entailment that needs a stylesheet cannot be discharged there.
   Reported as UNCHECKED, never as a pass — the same posture the
   linkage check takes when the code graph is absent, and for the same
   reason: a check that goes quietly inert when its instrument is
   missing is worse than one that fails.")

(defun %transform (stylesheet source)
  "SOURCE transformed by STYLESHEET through the live engine, as a
   string — or +TRANSFORM-UNAVAILABLE+ when XSLT is not loaded.

   The XSLT counterpart of %EVALUATE, and resolved the same way: by
   FIND-SYMBOL at call time, because this tool loads beneath the layer
   it measures. Errors are rendered `ERR:CODE` exactly as %EVALUATE
   renders them, so a rule can entail a REFUSAL as readily as a result.

   NO NORMALISATION. The result is returned as the engine serialised
   it, trimmed only of surrounding whitespace — the XML declaration
   included. A rule that does not want the declaration writes
   `omit-xml-declaration=\"yes\"` in its own stylesheet, and a rule
   whose subject IS the declaration (the serialization defaults, F55
   to F58) can assert on it. Stripping it here would have made the
   second kind unwritable to spare the first kind a line."
  (let ((f (and (find-package "CL-XML-VOCABULARIES/XSLT")
                (find-symbol "TRANSFORM-STRING" "CL-XML-VOCABULARIES/XSLT"))))
    (cond
      ((not (and f (fboundp f))) +transform-unavailable+)
      (t (handler-case
             (string-trim '(#\Space #\Tab #\Newline #\Return)
                          (funcall f stylesheet source))
           (error (c)
             (let ((m (cl-ppcre:scan-to-strings "[A-Z]{4}[0-9]{4}"
                                                (princ-to-string c))))
               (format nil "ERR:~a" (or m "?")))))))))

(defun %query (query)
  "QUERY, an XQuery main module, evaluated through the live engine and
   rendered as %EVALUATE renders an XPath — or +TRANSFORM-UNAVAILABLE+'s
   twin, the string XQUERY-ABSENT, when the XQuery system is not loaded.

   The XQuery counterpart of %EVALUATE, added 2026-10-21 (afl-cq C4) for
   the appendix entries about XQuery's SURFACE syntax — pragmas, option
   declarations, annotations, err:additional — which no XPath can write.
   Resolved by FIND-SYMBOL at call time for the same load-order reason as
   %TRANSFORM. A singleton renders as itself; errors as `ERR:CODE'."
  (let ((f (and (find-package "CL-XML-VOCABULARIES/XQUERY")
                (find-symbol "EVALUATE-XQUERY" "CL-XML-VOCABULARIES/XQUERY")))
        (str (find-symbol "TO-XPATH-STRING" "CL-XML-VOCABULARIES/FN")))
    (cond
      ((not (and f (fboundp f))) "XQUERY-ABSENT")
      (t (handler-case (princ-to-string (funcall str (funcall f query)))
           (error (c)
             (let ((m (cl-ppcre:scan-to-strings "[A-Z]{4}[0-9]{4}" (princ-to-string c))))
               (format nil "ERR:~a" (or m "?")))))))))

(defun %resolve-implemented-by (impl)
  "IMPL as a symbol, or (values NIL REASON) when it cannot be resolved.

   A STRING is accepted as well as a symbol, and that is a LOAD-ORDER
   accommodation rather than a convenience. `spec-rules.lisp` is
   compiled into the EVAL subsystem, which loads before XSLT — so a
   rule naming `cl-xml-vocabularies/xslt::serialize-xml` as a literal
   symbol is a READ ERROR at compile time: `Package
   CL-XML-VOCABULARIES/XSLT does not exist`. Found 2026-08-28 by the
   XSLT appendix F sweep, where three rules had real implementation
   sites in a layer the registry loads beneath.

   The alternative was to record those as :IMPLEMENTED-BY NIL, which
   would have been a lie of a familiar kind — `no single site` where
   the truth is `a site this file cannot NAME`. A string defers
   resolution to check time, when everything is loaded, and a string
   that fails to resolve is reported rather than skipped.

   KNOWN LIMIT: the string is UPCASED, so a pipe-quoted lowercase
   symbol (`fn:|doc|` and the whole namespace-package population)
   cannot be named this way — the same case trap that produced 21
   false `no site` results in the appendix D sweep. Those symbols
   live in packages the registry CAN read at compile time, so name
   them literally; the string form exists only for layers that load
   above eval."
  (etypecase impl
    (symbol (values impl nil))
    (string
     (let* ((colon (search "::" impl))
            (colon1 (or colon (position #\: impl)))
            (pkg-name (string-upcase (subseq impl 0 colon1)))
            (sym-name (string-upcase (subseq impl (+ colon1 (if colon 2 1)))))
            (pkg (find-package pkg-name)))
       (cond ((null pkg) (values nil (format nil "package ~a does not exist" pkg-name)))
             (t (let ((sym (find-symbol sym-name pkg)))
                  (if sym (values sym nil)
                      (values nil (format nil "~a not found in ~a" sym-name pkg-name))))))))))


(defun %parse-entry-list (text pos)
  "Integers following POS in TEXT, separated by commas, whitespace and
   the word `and'. Stops at the first token that is none of those."
  (let ((out '()) (i pos) (n (length text)))
    (loop
      (loop while (and (< i n)
                       (or (member (char text i)
                                   '(#\Space #\Tab #\Newline #\Return #\,))
                           (and (char= (char text i) #\a)
                                (<= (+ i 3) n)
                                (string= "and" text :start2 i :end2 (+ i 3)))))
            do (incf i (if (char= (char text i) #\a) 3 1)))
      (let ((start i))
        (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
        (if (> i start)
            (push (parse-integer text :start start :end i) out)
            (return (nreverse out)))))))

(defun %appendix-claims (text appendix)
  "Entry numbers claimed in TEXT as `appendix <A> entry N` or
   `appendix <A> entries N, M and K`."
  (let ((needle (format nil "appendix ~a entr" appendix))
        (out '()) (from 0))
    (loop for hit = (search needle text :start2 from)
          while hit
          do (let ((i (+ hit (length needle))))
               (loop while (and (< i (length text))
                                (alpha-char-p (char text i)))
                     do (incf i))
               (setf out (nconc out (%parse-entry-list text i))
                     from (1+ hit))))
    out))

(defun %namespace-entry-point-p (sym)
  "Is SYM a function the engine reaches BY NAME rather than by call?

   Measured 2026-08-28: `env-resolve-function` (environment.lisp:368)
   resolves an XPath function name with `(find-symbol local-name pkg)`
   into the namespace package — there is NO dispatch table. So for a
   symbol homed in an XML-namespace package, being interned and fbound
   IS being reachable, and the caller question does not apply: nothing
   in the engine calls `fn:|doc|` by symbol, and nothing should."
  (let ((p (package-name (symbol-package sym))))
    (not (and (>= (length p) 19)
              (string= "CL-XML-VOCABULARIES" p :end2 19)))))

(defun %callers-of (sym)
  "Callers of SYM per the code graph, or :UNAVAILABLE.

   The graph is built ONCE per image and cached in CG:*GRAPH*; the
   build is ~9 s and every query after it is sub-millisecond
   (measured: 26 queries in 22 ms). The gate already pays that build
   for `boundary-control`, and both suites share one image, so running
   this check first moves the cost rather than adding it."
  ;; FIND-PACKAGE FIRST: `(find-symbol "CALLERS" "CG")` SIGNALS a
  ;; package-error when CG does not exist, so the obvious spelling
  ;; turns "the graph is absent" into a crash. Found by falsifying the
  ;; unavailable path rather than by reading it — the check for the
  ;; absent-graph case was itself absent.
  (let* ((pkg (find-package "CG"))
         (callers (and pkg (find-symbol "CALLERS" pkg))))
    (if (and callers (fboundp callers))
        ;; AN ERROR IS NOT AN EMPTY ANSWER. The first version wrote
        ;; `(or (ignore-errors …) \'())` — collapsing a query that
        ;; SIGNALLED into `no callers`, which the caller then reports
        ;; as `fbound but NOTHING CALLS IT`. A build failure inside
        ;; cg:build (the first query triggers it) would have accused
        ;; all fourteen checked rules of naming dead code at once.
        ;; The one-sided-oracle shape: the direction the check cannot
        ;; see is the direction a defect is rewarded — found by this
        ;; review reading the code, not by it happening.
        (multiple-value-bind (result condition)
            (ignore-errors (values (funcall callers (symbol-name sym))))
          (if condition :unavailable (or result '())))
        :unavailable)))

(defvar *doc* ""
  "The stripped text of the document the rule under check cites — bound
   per rule so :SECTION-EXISTS resolves against the right one.")

(defvar *iff-table* nil
  "The rule under check's :IFF-TABLE, bound per rule so :IFF-COMPLETE
   can reach it.")

(defun %accepts-p (subject lexical)
  "Does the engine accept LEXICAL as SUBJECT? A constructor call, so
   this asks the same door a user would."
  (let ((f (find-symbol "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")))
    (handler-case (progn (funcall f (format nil "~a(~s)" subject lexical)) t)
      (error () nil))))

(defun discharge-iff-table (id table)
  "Discharge a biconditional given as a TRUTH TABLE.

   TWO CHECKS, and the first is the one that makes this shape different
   from every other term in this file:

     COMPLETENESS — all four quadrants of (LEFT, RIGHT) must be
       witnessed. A biconditional witnessed only where its sides AGREE
       is satisfied by an engine that accepts everything; only where
       they DISAGREE, by one that accepts nothing. A partial table is
       not a weaker result, it is NO result that reads like one.

     AGREEMENT — per cell, the engine must accept exactly when
       LEFT <-> RIGHT. The expected outcome is DERIVED here, never read
       from the declaration, so a cell cannot be annotated into
       agreement."
  (let* ((subject (getf table :subject))
         (cells (getf table :cells))
         (pass 0) (fail 0)
         (quadrants (remove-duplicates
                     (mapcar (lambda (c) (list (and (second c) t) (and (third c) t)))
                             cells)
                     :test #'equal)))
    (if (< (length quadrants) 4)
        (progn
          (format t "  FAIL ~a: :IFF-TABLE witnesses ~d of 4 quadrants ~s — ~
                     a partial biconditional proves nothing: agreeing rows ~
                     alone pass on an accept-everything engine, disagreeing ~
                     rows alone on a refuse-everything one~%"
                  id (length quadrants) quadrants)
          (incf fail))
        (incf pass))
    (dolist (c cells)
      (destructuring-bind (lexical left right) c
        (let* ((want (eq (and left t) (and right t)))
               (got (%accepts-p subject lexical)))
          (if (eq want got)
              (incf pass)
              (progn
                (incf fail)
                (format t "  FAIL ~a: ~a(~s) — LEFT=~a RIGHT=~a so the ~
                           biconditional makes it ~a, engine ~a it~%"
                        id subject lexical (and left t) (and right t)
                        (if want "VALID" "INVALID")
                        (if got "ACCEPTS" "REFUSES")))))))
    (values pass fail)))

(defvar *law* nil
  "The rule under check's :LAW, bound per rule so :LAW-HOLDS can reach
   it.")

(defun %result-keyword (s)
  (cond ((string= s "true") :true) ((string= s "false") :false) (t nil)))

(defun discharge-law (id law)
  "Discharge an equation between two expression FORMS.

   THREE CHECKS, and the middle one is what this shape needed that a
   table did not.

     NON-DEGENERATE — the two sides of a pair must differ textually. An
       equation between an expression and itself holds for every engine
       ever written, and is the one degenerate form a reviewer skims
       past.

     AGREEMENT — each pair's sides evaluate equal. This is the law.

     RANGE, checked EXACTLY against the declaration — the observed
       results must be neither more nor less than :RANGE. Both
       directions earn their keep:
         missing a declared outcome = the witness set is VACUOUS. Feed
           the swap law nothing but NaN pairs and both sides are false
           throughout; the equation holds, and would hold between two
           functions that always return false.
         producing an UNdeclared outcome = the law has been given a
           witness OUTSIDE ITS SCOPE. `ne` looks like a comparison
           operator and inverts the NaN rule, so :RANGE (:FALSE) is
           what stops it being quietly folded in."
  (let* ((name (getf law :name))
         (declared (getf law :range))
         (pairs (getf law :pairs))
         (pass 0) (fail 0) (observed '()))
    (dolist (p pairs)
      (destructuring-bind (lhs rhs) p
        (cond
          ((equal lhs rhs)
           (incf fail)
           (format t "  FAIL ~a: law ~s has a pair whose sides are identical ~
                      (~s) — an equation with itself holds vacuously~%"
                   id name lhs))
          (t
           (let* ((a (%evaluate lhs)) (b (%evaluate rhs))
                  (kw (%result-keyword a)))
             (pushnew kw observed)
             (cond
               ((not (equal a b))
                (incf fail)
                (format t "  FAIL ~a: law ~s broken — ~s = ~s but ~s = ~s~%"
                        id name lhs a rhs b))
               ;; Equal is not enough: two sides that raise the SAME
               ;; error agree without witnessing the law at all. Every
               ;; pair's outcome must lie inside the declared range —
               ;; per pair, not just in aggregate, because one erroring
               ;; pair among sound ones vanishes from the aggregate
               ;; (its nil keyword is dropped before the set compare).
               ((not (member kw declared))
                (incf fail)
                (format t "  FAIL ~a: law ~s — pair ~s agreed on ~s, which ~
                           is outside :RANGE ~s (an erroring or non-boolean ~
                           pair agrees without witnessing anything)~%"
                        id name lhs a declared))
               (t (incf pass))))))))
    (let* ((obs (remove nil observed))
           (missing (set-difference declared obs))
           (extra (set-difference obs declared)))
      (cond
        (missing
         (incf fail)
         (format t "  FAIL ~a: law ~s declares :RANGE ~s but never produced ~s ~
                    — the witness set is vacuous for that outcome~%"
                 id name declared missing))
        (extra
         (incf fail)
         (format t "  FAIL ~a: law ~s produced ~s, outside its declared :RANGE ~
                    ~s — a witness has been included that the law does not ~
                    govern~%" id name extra declared))
        (t (incf pass))))
    (values pass fail)))

(defun discharge (id entail sites declared)
  "Try to discharge one entailment. Returns (values pass fail).

   THE ENTAILMENT TERMS, and why each is checkable rather than a note:

     (:CODE-UNOWED c)  — the choice implies the engine never raises C.
                         So C must be absent from +SPEC-ERROR-CODES+ AND
                         have no raise site in src/. If someone adds
                         one, the CHOICE has silently changed and this
                         says so.
     (:CODE-OWED c)    — the choice implies the engine CAN raise C, so
                         C must be declared and have a site. The
                         opposite direction, and having both is what
                         makes the pair an obligation rather than a
                         one-sided leak check.
     (:EVALUATES e v)  — the choice has an observable, and this is it.
                         Runs through the live engine, so the
                         declaration is about the shipped behaviour and
                         not a model of it.
     (:TRANSFORMS s d v) — the same, for a choice whose observable needs
                         a STYLESHEET. XSLT's implementation-defined
                         features are mostly about stylesheet
                         processing, so :EVALUATES could not reach them
                         and six appendix F rules carried a measurement
                         in prose with no entailment at all. This is
                         that gap closed: S is a stylesheet, D a source
                         document, V the serialised result.
     (:QUERIES q v)    — the same, for a choice whose observable is
                         XQuery SURFACE syntax (a pragma, an option
                         declaration, an annotation): Q is a main module,
                         V its rendered value (afl-cq C4, 2026-10-21).

   Returns a THIRD value, UNCHECKED, for an entailment whose instrument
   is absent from the image — :TRANSFORMS when XSLT is not loaded,
   :QUERIES when XQuery is not. Counted and reported separately; never folded into
   pass."
  (flet ((ok (fmt &rest args)
           (declare (ignore fmt args)) (values 1 0 0))
         (no (fmt &rest args)
           (format t "  FAIL ~a: ~?~%" id fmt args) (values 0 1 0))
         (un (fmt &rest args)
           (format t "  ?  ~a: ~?~%" id fmt args) (values 0 0 1)))
    (declare (ignorable #'un))
    (ecase (first entail)
      (:code-unowed
       (let* ((code (second entail))
              (dec (member code declared :test #'equal))
              (used (gethash code sites)))
         (cond (dec (no "entails ~a is UNOWED, but it is declared in ~
                         +SPEC-ERROR-CODES+" code))
               (used (no "entails ~a is UNOWED, but it is raised at ~{~a~^, ~} ~
                          — the choice has changed" code used))
               (t (ok "")))))
      (:code-owed
       (let* ((code (second entail))
              (dec (member code declared :test #'equal))
              (used (gethash code sites)))
         (cond ((not dec) (no "entails ~a is OWED, but it is not declared" code))
               ((null used) (no "entails ~a is OWED, but nothing raises it" code))
               (t (ok "")))))
      (:evaluates
       (let* ((expr (second entail)) (want (third entail)) (got (%evaluate expr)))
         (if (equal got want)
             (ok "")
             (no "entails ~s = ~s, got ~s" expr want got))))
      (:transforms
       (destructuring-bind (stylesheet source want) (rest entail)
         (let ((got (%transform stylesheet source)))
           (cond
             ((equal got +transform-unavailable+)
              (un "entailment :TRANSFORMS UNCHECKED — the XSLT system is ~
                   not loaded in this image"))
             ((equal got want) (ok ""))
             (t (no "entails a transform yielding ~s, got ~s" want got))))))
      (:queries
       (destructuring-bind (query want) (rest entail)
         (let ((got (%query query)))
           (cond
             ((equal got "XQUERY-ABSENT")
              (un "entailment :QUERIES UNCHECKED — the XQuery system is ~
                   not loaded in this image"))
             ((equal got want) (ok ""))
             (t (no "entails the query ~s = ~s, got ~s" query want got))))))
      ;; A cited delegation must name a real section. Cheap, and it
      ;; catches the failure mode a pipeline is most prone to: a stage
      ;; whose "as described in ..." points at a section that has been
      ;; renumbered.
      (:section-exists
       (let ((needle (collapse-whitespace (second entail))))
         (if (search needle *doc*)
             (ok "")
             (no "delegates to ~s, which is not a section of this document"
                 (second entail)))))
      ;; ORDER, which is the term this file was extended for.
      ;;
      ;; A pipeline's order is invisible while at most one stage
      ;; objects. It shows exactly where TWO stages would refuse the
      ;; same value with DIFFERENT codes: the code that surfaces names
      ;; the EARLIER stage.
      ;;
      ;; THE CONTROL IS MANDATORY, and positional so it cannot be
      ;; forgotten. Without it the discriminator alone is satisfied by
      ;; an engine whose later stage never raises at all — passing for
      ;; the wrong reason and proving nothing about order. The control
      ;; is a value the earlier stage ACCEPTS and the later one
      ;; REFUSES, which demonstrates the losing branch is live.
      ;; The two delegating arms pad to three values: their helpers
      ;; predate the UNCHECKED counter and answer (values pass fail),
      ;; which would leave the third slot NIL rather than 0.
      (:law-holds
       (if (null *law*)
           (no "entails :LAW-HOLDS but the rule declares no :LAW")
           (multiple-value-bind (p f) (discharge-law id *law*)
             (values p f 0))))
      (:iff-complete
       (if (null *iff-table*)
           (no "entails :IFF-COMPLETE but the rule declares no :IFF-TABLE")
           (multiple-value-bind (p f) (discharge-iff-table id *iff-table*)
             (values p f 0))))
      (:stage-order
       (destructuring-bind (disc earlier ctrl later) (rest entail)
         (cond
           ((equal earlier later)
            (no "stage-order ~s: earlier and later codes are both ~s, so ~
                 the observation cannot discriminate" disc earlier))
           (t
            (let ((g1 (%evaluate disc)) (g2 (%evaluate ctrl)))
              (cond
                ((not (equal g1 earlier))
                 (no "stage-order: ~s should surface the EARLIER stage's ~
                      ~s, got ~s — the stages are running in the wrong ~
                      order, or the earlier one has stopped refusing"
                     disc earlier g1))
                ((not (equal g2 later))
                 (no "stage-order: the CONTROL ~s should surface the LATER ~
                      stage's ~s, got ~s — the later stage is not live, so ~
                      the discriminator above proves nothing"
                     ctrl later g2))
                (t (ok "")))))))))))

(defun %check-section-citations (rules verbose)
  "Does every §-number a rule DECLARES exist in the document it cites?

   Returns (values pass fail reported).

   WHY THIS EXISTS, measured 2026-09-07. The registry was migrated from
   the XSLT 3.0 Last Call draft to the 8 June 2017 REC on 2026-08-29.
   The quotes were re-checked and appendix F was re-based 61 -> 49, and
   both have had a check since. The SECTION NUMBERS were not, and
   nothing could see them: the appendix-coverage check reads :SECTION
   only for its `appendix F entry N` claims, and section-anchor-check
   checks the derived TABLE against the documents, never a number
   written in a rule or a docstring. Nine of the twenty numbered XSLT30
   rules were still carrying the DRAFT's numbering — §23 Extensibility
   where the REC has §23 Diagnostics and Extensibility at §24, §2.11
   Error Handling where the REC has §2.14, §5.4.1 which the REC does
   not have at all. Two of them named a section that EXISTS and says
   something else, which is the citation apparatus asserting a
   falsehood with every guard green.

   The re-basing itself was done by ANCHOR, and that is worth writing
   down because backlog_xslt30_rec_migration recorded two instruments
   as measured-unreliable for it (token overlap: 16 of 61 needing hand
   adjudication, several visibly wrong; section back-reference: worse,
   because the section numbers moved too). Both were tried on appendix
   F ENTRIES, which have no stable ids. Sections do: `#packages` is
   §3.6 in the draft and §3.5 in the REC, `#errors` 2.11 -> 2.14,
   `#extension` 23 -> 24, `#static-context` 5.4.1 -> 5.3.1. The anchor
   is the invariant across the renumbering, and reading the two
   documents through it is exact rather than fuzzy.

   TWO STATES, DELIBERATELY. A number that does not resolve is a FAIL:
   objective, and no paraphrase can produce one. A number that resolves
   under a heading the :SECTION text does not name is REPORTED, on the
   summary line rather than only in the verbose stream — the same
   posture this file already takes for `:OURS outside :OPTIONS`.
   Failing it was tried first and is too strict to keep: `17.5 JSON
   functions` for `17.5 Functions on JSON Data`, `3.12 FLWOR` for
   `3.12 FLWOR Expressions` are legitimate labels, and a guard that
   cries wolf at those gets loosened, which is how the draft numbers
   survived in the first place.

   THE RUNG ABOVE THIS is an explicit :ANCHOR slot on the rule, checked
   against the document's own (number, title) for that anchor — exact,
   paraphrase-tolerant, and immune to the next renumbering. Chipped
   rather than built here: it needs a slot on DEFINE-SPEC-RULE and an
   anchor for all 63 rules, including the 29 whose :SECTION is an F&O
   appendix-D label carrying no number at all."
  ;; The section table lives in spec-cohesion, which the gate loads for
  ;; citation-targets — AFTER this suite. Load it here when absent, the
  ;; same way the fragment-scoped quotes load spec-queries a few forms
  ;; down. Without this the check does not fail, which would be worse:
  ;; it finds no table for any spec, passes zero, fails zero, and reads
  ;; exactly like a green check that has nothing to say.
  (unless (find-package "CL-XML-VOCABULARIES/SPEC-COHESION")
    (handler-case (asdf:load-system "cl-xml-vocabularies/spec-cohesion")
      (error () nil)))
  (let ((pass 0) (fail 0) (reported 0) (uncheckable '())
        (tables (make-hash-table :test #'eq)))
    (labels ((table-key (spec)
               (cdr (assoc spec '((:xslt30 . :xslt-30) (:xslt20 . :xslt-20)
                                  (:fo30 . :fn-30) (:fo31 . :fn-31)
                                  (:fo20 . :fn-20) (:xpath31 . :xpath-31)
                                  (:xquery31 . :xquery-31) (:ser31 . :ser-31)))))
             (table-for (spec)
               (multiple-value-bind (v found) (gethash spec tables)
                 (if found v
                     (setf (gethash spec tables)
                           ;; FIND-SYMBOL SIGNALS on a package that does not
                           ;; exist, and in the gate this suite runs BEFORE
                           ;; spec-cohesion is loaded — so the unguarded call
                           ;; aborted the whole runner and the suite reported
                           ;; `pass 0, fail 1` where a cold standalone run
                           ;; said 351/0 (measured, gate 1 of this arc).
                           ;; Which is this very file's own lesson, committed
                           ;; in the same change: an oracle that cannot answer
                           ;; must SAY SO, never answer NO — and never take
                           ;; the caller down with it. No table means every
                           ;; rule of that spec is UNCHECKABLE, below.
                           (let* ((key (table-key spec))
                                  (pkg (find-package "CL-XML-VOCABULARIES/SPEC-COHESION"))
                                  (sym (and pkg (find-symbol "*DERIVED-SECTION-TITLES*" pkg)))
                                  (rows (and key sym (boundp sym)
                                             (cdr (assoc key (symbol-value sym))))))
                             (when rows
                               (let ((h (make-hash-table :test #'equal)))
                                 (dolist (r rows h)
                                   (setf (gethash (first r) h) (third r)))))))))) 
             (norm (s) (string-downcase (remove-if-not #'alphanumericp s)))
             (cited-numbers (s)
               ;; Numbers in CITATION position only — at the start of the
               ;; string, or just after a "/ " separator. Not the bare
               ;; numbers in `appendix F entries 15, 16, 17`, which name
               ;; entries rather than sections.
               (let (out (n (length s)))
                 (flet ((grab (i)
                          (let ((j i))
                            (loop while (and (< j n)
                                             (or (digit-char-p (char s j))
                                                 (and (char= (char s j) #\.)
                                                      (< (1+ j) n)
                                                      (digit-char-p (char s (1+ j))))))
                                  do (incf j))
                            (when (and (> j i) (or (= j n) (char= (char s j) #\Space)))
                              (push (subseq s i j) out)))))
                   (grab 0)
                   (loop for i from 0 below (max 0 (- n 2))
                         when (and (char= (char s i) #\/) (char= (char s (1+ i)) #\Space))
                           do (grab (+ i 2))))
                 (nreverse out))))
      (dolist (rule rules)
        (let* ((spec (%slot rule "SPEC-RULE-SPEC"))
               (id (%slot rule "SPEC-RULE-ID"))
               (sec (or (%slot rule "SPEC-RULE-SECTION") ""))
               (tbl (table-for spec))
               (nums (and tbl (cited-numbers sec))))
          ;; No derived table (a spec with no tracked document) and a
          ;; :SECTION that names no number (the F&O appendix-D labels)
          ;; are both UNCHECKABLE, and neither is counted as a pass.
          ;; A MISSING TABLE is named on the summary rather than passed
          ;; over: if spec-cohesion ever stops loading, this check goes
          ;; quiet, and a quiet check and a satisfied one are the same
          ;; shape from outside.
          (unless tbl (pushnew spec uncheckable))
          (dolist (num nums)
            (let ((title (gethash num tbl)))
              (cond
                ((null title)
                 (incf fail)
                 (format t "  FAIL ~a: §~a is not a section of ~a — the cited ~
                            document has no such number~%" id num spec))
                ((not (search (norm title) (norm sec)))
                 (incf reported)
                 (format t "  ·  ~a: §~a is ~s in ~a — :section calls it ~
                            something else~%" id num title spec))
                (t (incf pass)
                   (when verbose
                     (format t "  +  ~a: §~a resolves (~a)~%" id num title))))))))
      (when uncheckable
        (format t "  ~~  section citations UNCHECKABLE for ~{~a~^, ~} — no ~
                   derived section table~%" (reverse uncheckable))))
    (values pass fail reported)))

(defun run (&key (verbose t))
  "Check every declared spec rule. Returns (values passed failed), and
   the skips third when a cited spec copy is absent (internal record plan-0683).

   Three checks per rule, and the third is the one that keeps this
   honest rather than decorative:

     QUOTE   — every fragment appears verbatim in the cited document.
     DOC     — the cited document is one `spec-prose` actually carries
               (a rule citing XSD Part 2, which is NOT in this tree,
               cannot be checked and must not silently pass).
     LIVE    — the function named by :IMPLEMENTED-BY exists. A rule
               whose implementation has been renamed or deleted is a
               declaration about nothing, which is the failure mode
               `spec-codes.lisp`'s own header calls out for the codes."
  (let ((pass 0) (fail 0) (skipped 0) (unlocated 0) (outside-options 0) (unchecked 0)
        (mislabelled-sections 0) (rules (%rules))
        (sites (%raise-sites)) (declared (%declared-codes)))
    (when (null rules)
      (format t "~&  spec-rule-conformance: NO RULES DECLARED — the ~
                 registry is empty, which is a broken load rather than ~
                 a clean run~%")
      (return-from run (values 0 1)))
    (dolist (rule rules)
      (let* ((id (%slot rule "SPEC-RULE-ID"))
             (spec (%slot rule "SPEC-RULE-SPEC"))
             (quotes (%slot rule "SPEC-RULE-QUOTES"))
             (impl (%slot rule "SPEC-RULE-IMPLEMENTED-BY"))
             (entry (assoc spec (prose:spec-files)))
             ;; the copy spec-prose registers for SPEC, when this tree
             ;; lacks it (internal record plan-0683): its quotes and the entailments that
             ;; read it are skips naming it, never a pass or a fail
             (absent (and (null entry)
                          (let ((registered (assoc spec (prose:spec-files :all t))))
                            (and registered
                                 (not (spec-copies:copy-present-p (file-namestring (cdr registered))))
                                 (file-namestring (cdr registered)))))))
        (cond
          (absent
           (incf skipped (max 1 (length quotes)))
           (format t "  -  ~a: ~d quote~:p skipped — ~a~%"
                   id (length quotes) (spec-copies:absent-reason absent)))
          ((null entry)
           (incf fail)
           (format t "  FAIL ~a: cites ~a, which spec-prose does not carry — ~
                      unverifiable, not passing~%" id spec))
          (t
           (let ((doc (prose:stripped-text (cdr entry)))
                 (pointer (progn
                            ;; The fragment-scoped quotes need spec-queries;
                            ;; in the gate this suite runs BEFORE that one
                            ;; loads (gate 2 of the xlink arc booked the
                            ;; pair as UNCHECKED, 333 -> 332), so load it
                            ;; here when absent, as citation-targets does.
                            (unless (find-package "SPEC-QUERIES")
                              (ignore-errors
                               (load (merge-pathnames "tools/spec-queries.lisp"
                                                      (asdf:system-source-directory :cl-xml-vocabularies)))))
                            (let ((p (find-package "SPEC-QUERIES")))
                              (and p (find-symbol "POINTER" p))))))
             (dolist (q quotes)
               ;; A quote is a string, checked anywhere in the document
               ;; (R2), or a (FRAGMENT TEXT) pair, checked inside the
               ;; text FRAGMENT resolves to (the fragment-scoped R2:
               ;; a sentence from the wrong section cannot certify the
               ;; right code). The pair needs spec-queries; without it
               ;; the pair is UNCHECKED and says so, never a pass.
               (if (consp q)
                   (destructuring-bind (fragment text) q
                     ;; THREE STATES, NOT TWO — the same distinction this
                     ;; file draws for :IMPLEMENTED-BY, and it was missing
                     ;; here. `(ignore-errors (funcall pointer …))` gave
                     ;; NIL both when the document genuinely has no such
                     ;; anchor and when spec-queries could not answer at
                     ;; all, and reported the second as the first —
                     ;; "fragment #extension does not resolve in XSLT30",
                     ;; a sentence about the REC, when the truth was
                     ;; "the xpointer module is not loaded", a sentence
                     ;; about the image. Measured 2026-09-07: that message
                     ;; sent this arc looking for a migration defect in a
                     ;; document that was correct. An oracle that cannot
                     ;; answer must say so, never answer NO.
                     (let* ((needle (collapse-whitespace text))
                            (why nil)
                            (target (and pointer
                                         (handler-case (funcall pointer spec fragment)
                                           (error (c) (setf why (princ-to-string c)) nil)))))
                       (cond
                         ((null pointer)
                          (incf unchecked)
                          (format t "  ?  ~a: fragment-scoped quote UNCHECKED — spec-queries not loaded~%" id))
                         (why
                          (incf unchecked)
                          (format t "  ?  ~a: fragment #~a UNCHECKED — spec-queries could not answer: ~a~%"
                                  id fragment why))
                         ((null target)
                          (incf fail)
                          (format t "  FAIL ~a: fragment #~a does not resolve in ~a~%" id fragment spec))
                         ((search (remove #\Space needle)
                                  (remove #\Space (collapse-whitespace
                                                    (if (listp target) (format nil "~{~a ~}" target) target))))
                          (incf pass)
                          (when verbose
                            (format t "  +  ~a: quote present in #~a (~d chars)~%" id fragment (length needle))))
                         (t
                          (incf fail)
                          (format t "  FAIL ~a: quote NOT found in fragment #~a of ~a~%       ~s~%"
                                  id fragment spec (subseq needle 0 (min 90 (length needle))))))))
                   (let ((needle (collapse-whitespace q)))
                     (if (search needle doc)
                         (progn (incf pass)
                                (when verbose
                                  (format t "  +  ~a: quote present (~d chars)~%"
                                          id (length needle))))
                         (progn (incf fail)
                                (format t "  FAIL ~a: quote NOT found verbatim in ~a~%       ~s~%"
                                        id spec
                                        (subseq needle 0 (min 90 (length needle))))))))))))
        ;; THREE STATES, NOT TWO. A rule naming a function that is not
        ;; fbound has been renamed out from under; a rule naming NIL has
        ;; no single site to name — which happens when the choice is the
        ;; ABSENCE of behaviour (we raise no warning) rather than any
        ;; line of code. Conflating them would report a legitimate
        ;; declaration as a defect and hide a real one among them.
        ;; A string :IMPLEMENTED-BY is resolved here, not at read time
        ;; (see %RESOLVE-IMPLEMENTED-BY); an unresolvable one FAILS
        ;; rather than passing as unlocated.
        (multiple-value-bind (resolved why) (and impl (%resolve-implemented-by impl))
          (when (and impl (null resolved))
            (incf fail)
            (format t "  FAIL ~a: :IMPLEMENTED-BY ~s cannot be resolved — ~a~%"
                    id impl why))
          (setf impl (if (and impl resolved) resolved impl)))
        (cond
          ((null impl)
           (incf unlocated)
           (when verbose
             (format t "  ·  ~a: UNLOCATED — no single implementation site; ~
                        see the rule's note~%" id)))
          ((stringp impl))              ; already reported above
          ((fboundp impl)
           (incf pass)
           (when verbose (format t "  +  ~a: ~a is defined~%" id impl))
           ;; DEFINED IS NOT REACHED. `fboundp` says the symbol names a
           ;; function; it does not say the engine still calls it. The
           ;; measured shape is task_6b5348c2 — a function defined,
           ;; exported, and called by nothing.
           ;;
           ;; TWO POPULATIONS ARE SKIPPED, both for stated reasons
           ;; rather than convenience, and they are 13 of 26:
           ;;   · namespace entry points, where find-symbol IS the
           ;;     linkage (see %NAMESPACE-ENTRY-POINT-P);
           ;;   · GENERIC functions, where the graph is blind —
           ;;     XPATH-ADD reports no callers while being called at
           ;;     eval.lisp:4067 and via #'xpath-add inside REDUCE.
           ;; Checking either would produce a guard that is wrong half
           ;; the time, which is worse than one that is silent.
           (cond
             ((%namespace-entry-point-p impl)
              (when verbose
                (format t "  ·  ~a: ~a reached by name, not by call — ~
                           fboundp is its linkage~%" id impl)))
             ((typep (fdefinition impl) 'generic-function)
              (when verbose
                (format t "  ·  ~a: ~a is GENERIC — the call graph ~
                           cannot see its call sites~%" id impl)))
             (t
              (let ((callers (%callers-of impl)))
                (cond
                  ((eq callers :unavailable)
                   ;; LOUD, never silent. `boundary-control` wraps the
                   ;; same query in `(when callers …)` inside
                   ;; IGNORE-ERRORS, so its inverse-door check goes
                   ;; quietly inert when the graph is absent — the
                   ;; failure mode this one is written to avoid.
                   (incf unchecked)
                   (format t "  ?  ~a: linkage UNCHECKED — the code graph ~
                              is not loaded~%" id))
                  ((null callers)
                   (incf fail)
                   (format t "  FAIL ~a: ~a is fbound but NOTHING CALLS IT — ~
                              the rule names dead code~%" id impl))
                  (t
                   (incf pass)
                   (when verbose
                     (format t "  +  ~a: ~a has ~d caller~:p~%"
                             id impl (length callers)))))))))
          (t
           (incf fail)
           (format t "  FAIL ~a: :IMPLEMENTED-BY names ~a, which is not ~
                      fbound — the rule describes nothing~%" id impl)))
        ;; THE CHOICE HALF. A declared choice with no discharged
        ;; consequence is a checklist box; these are the consequences.
        (let ((ours (%slot rule "SPEC-RULE-OURS"))
              (options (%slot rule "SPEC-RULE-OPTIONS"))
              (entails (%slot rule "SPEC-RULE-ENTAILS")))
          (when (and ours options (not (member ours options)))
            ;; :NEITHER-ARISES and friends are legitimate answers to a
            ;; two-way choice when the antecedent is empty, so this is
            ;; reported rather than failed — but it must be VISIBLE,
            ;; because the same shape covers a typo. Visibility means
            ;; the SUMMARY line, not the verbose stream: the gate runs
            ;; :VERBOSE NIL, and 2026-08-28's review found two
            ;; near-miss spellings (:declared-default-utf-8 against
            ;; option :declared-default) sitting exactly here, unseen.
            (incf outside-options)
            (format t "  ·  ~a: :OURS ~s is outside :OPTIONS ~s — ~
                       check the note explains why~%" id ours options))
          (dolist (e (if absent
                         (let ((reading (remove :section-exists entails :key #'first :test-not #'eq)))
                           (when reading
                             (incf skipped (length reading))
                             (format t "  -  ~a: ~d :section-exists entailment~:p skipped — ~a~%"
                                     id (length reading) (spec-copies:absent-reason absent)))
                           (remove :section-exists entails :key #'first))
                         entails))
            (multiple-value-bind (p f u)
                (let ((*doc* (if entry (prose:stripped-text (cdr entry)) ""))
                      (*iff-table* (%slot rule "SPEC-RULE-IFF-TABLE"))
                      (*law* (%slot rule "SPEC-RULE-LAW"))
                      ;; an XSLT rule's :EVALUATES rows ask as an XSLT host
                      (*xslt-host* (and (member (%slot rule "SPEC-RULE-SPEC")
                                                '(:xslt30 :xslt20 :xslt40))
                                        t)))
                  (discharge id e sites declared))
              (incf pass p) (incf fail f) (incf unchecked (or u 0))
              (when (and verbose (plusp p))
                (format t "  +  ~a: entailment ~a discharged~%" id (first e))))))))
    ;; SECTION CITATIONS — every §-number a rule declares, against the
    ;; section table of the document it cites. See the docstring of
    ;; %CHECK-SECTION-CITATIONS for what this caught and why a number
    ;; that resolves under the wrong heading is reported and not failed.
    (multiple-value-bind (sp sf sr) (%check-section-citations rules verbose)
      (incf pass sp) (incf fail sf) (incf mislabelled-sections sr))
    ;; APPENDIX COVERAGE — computed EVERY run, because both times it
    ;; was a hand count it was wrong first: appendix D sat at 51/52
    ;; with nothing counting the union (the miss is recorded in
    ;; :FO30-D-DOCUMENT-URI-ROUND-TRIP's note), and the F sweep's own
    ;; header warns that omitting the harness-boundary entries "would
    ;; leave the appendix silently 52/61". Until 2026-08-28 nothing
    ;; enforced either number — 52/52 and 61/61 were one-shot REPL
    ;; measurements, and the next edit could have reopened the hole
    ;; without a sound. Claims are read from the DECLARED slots only
    ;; (:section and :notes), and only from rules of the appendix's
    ;; own spec, so a comment or a cross-spec aside cannot satisfy it.
    ;; XSLT30's denominator is 49, not 61: appendix F was CONSOLIDATED
    ;; between the Last Call draft and the 8 June 2017 REC, and this
    ;; registry read the draft until 2026-08-29.
    ;; (SPEC APPENDIX TOTAL CROSS-SPEC-P). The first two appendices are
    ;; answered by rules OF THAT SPEC, so they are counted same-spec —
    ;; a cross-spec aside must not satisfy them. XPath 3.1's is the
    ;; opposite case and the reason the flag exists: 12 of its 14
    ;; entries are answered by F&O and XSLT rules, because the CHOICE
    ;; was already recorded there and a second specification asking the
    ;; same question does not create a second choice. Counting it
    ;; same-spec would report 12 missing entries and invite twelve
    ;; duplicate rules — the exact duplication the coupling exists to
    ;; avoid.
    (dolist (cov '((:fo30 "D" 52 nil) (:xslt30 "F" 49 nil)
                   (:xpath31 "XPath" 14 t) (:fo31 "E" 70 t)
                   (:xquery31 "XQuery" 34 t)))
      (destructuring-bind (spec appendix total cross-spec-p) cov
        (let ((claimed (make-array (1+ total) :initial-element nil))
              (out-of-range '()))
          (dolist (rule rules)
            (when (or cross-spec-p (eq (%slot rule "SPEC-RULE-SPEC") spec))
              (let ((text (format nil "~a ~a"
                                  (or (%slot rule "SPEC-RULE-SECTION") "")
                                  (or (%slot rule "SPEC-RULE-NOTES") ""))))
                (dolist (n (%appendix-claims text appendix))
                  (if (<= 1 n total)
                      (setf (aref claimed n) t)
                      (pushnew n out-of-range))))))
          (let ((missing (loop for i from 1 to total
                               unless (aref claimed i) collect i)))
            (cond ((or missing out-of-range)
                   (incf fail)
                   (format t "  FAIL appendix ~a coverage:~@[ missing entries ~{~d~^, ~}~]~
                              ~@[ out-of-range claims ~{~d~^, ~}~]~%"
                           appendix missing (nreverse out-of-range)))
                  (t
                   (incf pass)
                   (when verbose
                     (format t "  +  appendix ~a: all ~d entries claimed~%"
                             appendix total))))))))
    (format t "~&  spec-rule-conformance: ~d rule~:p, ~d pass, ~d fail~
               ~[~:;, ~:*~d unlocated (choice with no single site)~]~
               ~[~:;, ~:*~d outside declared options (see notes)~]~
               ~[~:;, ~:*~d linkage UNCHECKED~]~
               ~[~:;, ~:*~d §-number under another heading~]~%"
            (length rules) pass fail unlocated outside-options unchecked
            mislabelled-sections)
    ;; a skip only when a copy was absent (internal record plan-0683): with every copy
    ;; present the answer is the two values it always was
    (if (plusp skipped)
        (progn (format t "~&  spec-rule-conformance: ~d skipped — a cited spec copy is absent~%" skipped)
               (values pass fail skipped))
        (values pass fail))))

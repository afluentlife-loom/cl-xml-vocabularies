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
;;;;
;;;; WHAT EACH IMAGE GIVES (internal record of 2026-12-07). RUN completes in any image that
;;;; holds the EVAL subsystem. A check whose instrument the image lacks is a
;;;; SKIP in RUN's third value, each with its own `-' line naming what is
;;;; missing; an instrument that IS loaded and cannot answer (its package
;;;; without its function, a load that signalled) is a FAILURE (see
;;;; *INSTRUMENTS*). Nothing is tallied beside the count.
;;;;   THE GATE (tools/verify-everything.lisp loads XSLT, XQuery, the code
;;;;     graph and spec-code-conformance before this suite): every check
;;;;     reaches a verdict; no skip.
;;;;   THE EVAL SUBSYSTEM ALONE — the system cl-xml-vocabularies/xpath
;;;;     loaded, then this file (internal record of 2026-12-07/instruments/standalone.lisp):
;;;;     no failure, and these skips:
;;;;       the linkage checks and the 4 linkage cells — no code graph;
;;;;       the :TRANSFORMS entailments, and the :IMPLEMENTED-BY strings and
;;;;         :EVALUATES rows that need XSLT (fn:transform) — no XSLT;
;;;;       the :QUERIES entailments, and the :IMPLEMENTED-BY strings and
;;;;         :EVALUATES rows that need XQuery (fn:load-xquery-module) —
;;;;         no XQuery;
;;;;       the fragment-scoped quote — spec-queries needs XPOINTER;
;;;;       the :CODE-OWED and :CODE-UNOWED entailments — no raise-site
;;;;         scanner; load tools/spec-code-conformance.lisp first to judge
;;;;         them.
;;;;     The figures for both images, at the plan that wrote this, are in
;;;;     internal record of 2026-12-07.

(unless (find-package "CL-XML-VOCABULARIES/SPEC-PROSE")
  (load (merge-pathnames "spec-prose.lisp"
                         (or *load-truename* *default-pathname-defaults*))))

;; SPEC-COPIES (tools/spec-copies.lisp, internal record of 2026-12-01): a rule whose cited copy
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

(defvar *instruments*
  '((:spec-queries "SPEC-QUERIES" "POINTER" "spec-queries (tools/spec-queries.lisp)"
     ("CL-XML-VOCABULARIES/XPOINTER"))
    (:xslt "CL-XML-VOCABULARIES/XSLT" "TRANSFORM-STRING" "the XSLT system")
    (:xquery "CL-XML-VOCABULARIES/XQUERY" "EVALUATE-XQUERY" "the XQuery system")
    (:raise-sites "CL-XML-VOCABULARIES/SPEC-CODE-CONFORMANCE" "SCAN-SOURCES"
     "spec-code-conformance's raise-site scanner (tools/spec-code-conformance.lisp)"))
  "KIND -> (PACKAGE FUNCTION WHAT [REQUIRES]): the instruments this suite's checks
   need and this file cannot name at read time, because it loads beneath them —
   the fragment-scoped quotes (SPEC-QUERIES:POINTER), the :TRANSFORMS
   entailments (XSLT's TRANSFORM-STRING) and the :QUERIES entailments
   (XQuery's EVALUATE-XQUERY); since internal record of 2026-12-07 also the :CODE-OWED and
   :CODE-UNOWED entailments (spec-code-conformance's SCAN-SOURCES, through
   %RAISE-SITES), the :IMPLEMENTED-BY strings naming an instrument's package
   (%IMPLEMENTED-BY-VERDICT) and the :EVALUATES rows naming a function an
   instrument provides (*EVALUATES-INSTRUMENTS*). Resolved by %INSTRUMENT at check time; a
   special variable so the suite's own cells (%SELF-CELLS) can stand an
   instrument in absent, or present and unable to answer. REQUIRES names the
   packages the function needs loaded beside it, which it resolves at call
   time: POINTER answers `the xpointer module is not loaded' without
   CL-XML-VOCABULARIES/XPOINTER (measured in the EVAL-only image, internal record of 2026-12-07
   S2), a fact about the image like the instrument's own absence.

   Until internal record of 2026-12-07 each was resolved where it was used, and an instrument the
   image lacked was tallied UNCHECKED — a count on the summary line that no
   verdict read (the shape internal record of 2026-12-07 removed from the linkage check). Worse,
   a package present without its function (a renamed API) read the same as
   no package at all.")

(defvar *instrument-load-errors* '()
  "KIND -> the text of the condition a load of that instrument signalled
   (RUN's load of tools/spec-queries.lisp). A tracked instrument that does
   not load is present and cannot answer, not absent: %INSTRUMENT says so.")

(defun %instrument (kind)
  "The instrument KIND names in *INSTRUMENTS*, as three answers (internal record of 2026-12-07):
     (values FUNCTION :PRESENT)
     (values NIL :ABSENT WHY)   its package, or a package its REQUIRES names,
                                is not in this image: a fact about
                                the IMAGE (this file is documented as runnable
                                standalone against the EVAL subsystem), so its
                                checks are SKIPS, in RUN's third value;
     (values NIL :REFUSED WHY)  its package is loaded without the function, or
                                its load signalled: the instrument is there and
                                cannot answer, a defect, so its checks FAIL.
   A call that signals is the caller's to judge (a fragment the pointer cannot
   resolve fails; an engine error in a transform is an answer, ERR:CODE)."
  (destructuring-bind (package-name function-name what &optional requires)
      (rest (assoc kind *instruments*))
    (let* ((pkg (find-package package-name))
           (sym (and pkg (find-symbol function-name pkg)))
           (load-error (cdr (assoc kind *instrument-load-errors*)))
           (missing (remove-if #'find-package requires)))
      (cond
        ((and sym (fboundp sym) missing)
         (values nil :absent (format nil "~a needs ~{~a~^, ~}, not loaded in this image"
                                     what missing)))
        ((and sym (fboundp sym)) (values (symbol-function sym) :present nil))
        (pkg (values nil :refused (format nil "~a is loaded but ~a::~a is not a function"
                                          what package-name function-name)))
        (load-error (values nil :refused (format nil "~a did not load: ~a" what load-error)))
        (t (values nil :absent (format nil "~a is not loaded in this image" what)))))))

(defun %raise-sites ()
  "CODE -> list of file:line, from the raise-site scanner. Reused rather
   than re-derived: a second scanner is a second thing to drift.

   Or, when the scanner cannot be used, (:ABSENT . WHY) or (:REFUSED . WHY)
   from %INSTRUMENT :RAISE-SITES (internal record of 2026-12-07), which DISCHARGE's :CODE-OWED
   and :CODE-UNOWED skip and fail as it does :TRANSFORMS. Until then this
   called FIND-SYMBOL on spec-code-conformance's package unguarded, which
   SIGNALS when the package does not exist: RUN could not complete in the
   EVAL-only image (internal record of 2026-12-07, question 2). And a package present without
   SCAN-SOURCES answered an EMPTY table, under which every :CODE-UNOWED
   passed for the wrong reason and every :CODE-OWED failed for it."
  (multiple-value-bind (f state why) (%instrument :raise-sites)
    (if (eq state :present)
        (funcall f)
        (cons state why))))

(defun %transform (stylesheet source)
  "SOURCE transformed by STYLESHEET through the live engine, as a
   string — or, when the XSLT instrument cannot be used, (:ABSENT . WHY)
   or (:REFUSED . WHY) from %INSTRUMENT (internal record of 2026-12-07): DISCHARGE skips the
   first and fails the second.

   The XSLT counterpart of %EVALUATE, and resolved the same way: at call
   time, because this tool loads beneath the layer it measures. Errors are
   rendered `ERR:CODE` exactly as %EVALUATE renders them, so a rule can
   entail a REFUSAL as readily as a result.

   NO NORMALISATION. The result is returned as the engine serialised
   it, trimmed only of surrounding whitespace — the XML declaration
   included. A rule that does not want the declaration writes
   `omit-xml-declaration=\"yes\"` in its own stylesheet, and a rule
   whose subject IS the declaration (the serialization defaults, F55
   to F58) can assert on it. Stripping it here would have made the
   second kind unwritable to spare the first kind a line."
  (multiple-value-bind (f state why) (%instrument :xslt)
    (if (not (eq state :present))
        (cons state why)
        (handler-case
            (string-trim '(#\Space #\Tab #\Newline #\Return)
                         (funcall f stylesheet source))
          (error (c)
            (let ((m (cl-ppcre:scan-to-strings "[A-Z]{4}[0-9]{4}"
                                               (princ-to-string c))))
              (format nil "ERR:~a" (or m "?"))))))))

(defun %query (query)
  "QUERY, an XQuery main module, evaluated through the live engine and
   rendered as %EVALUATE renders an XPath — or, as %TRANSFORM answers,
   (:ABSENT . WHY) or (:REFUSED . WHY) when the XQuery instrument cannot be
   used (internal record of 2026-12-07).

   The XQuery counterpart of %EVALUATE, added 2026-10-21 (afl-cq C4) for
   the appendix entries about XQuery's SURFACE syntax — pragmas, option
   declarations, annotations, err:additional — which no XPath can write.
   Resolved at call time for the same load-order reason as %TRANSFORM. A
   singleton renders as itself; errors as `ERR:CODE'."
  (multiple-value-bind (f state why) (%instrument :xquery)
    (if (not (eq state :present))
        (cons state why)
        (let ((str (find-symbol "TO-XPATH-STRING" "CL-XML-VOCABULARIES/FN")))
          (handler-case (princ-to-string (funcall str (funcall f query)))
            (error (c)
              (let ((m (cl-ppcre:scan-to-strings "[A-Z]{4}[0-9]{4}" (princ-to-string c))))
                (format nil "ERR:~a" (or m "?")))))))))

(defun %resolve-implemented-by (impl)
  "IMPL as a symbol, or (values NIL REASON) when it cannot be resolved —
   or (values NIL WHY :ABSENT) when its package is an instrument's package
   (*INSTRUMENTS*: XSLT, XQuery) and that instrument is absent from the
   image (internal record of 2026-12-07; judged by %IMPLEMENTED-BY-VERDICT).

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
       (cond ((null pkg)
              ;; internal record of 2026-12-07: a package that is an instrument's (XSLT,
              ;; XQuery), absent from this image, is a fact about the
              ;; image — a third value, :ABSENT, which RUN skips. Any other
              ;; package that does not exist is a defect (a typo, a rename).
              (let ((kind (first (find pkg-name *instruments* :key #'second
                                                              :test #'string=))))
                (multiple-value-bind (f state why) (and kind (%instrument kind))
                  (declare (ignore f))
                  (if (eq state :absent)
                      (values nil why :absent)
                      (values nil (format nil "package ~a does not exist" pkg-name))))))
             (t (let ((sym (find-symbol sym-name pkg)))
                  (if sym (values sym nil)
                      (values nil (format nil "~a not found in ~a" sym-name pkg-name))))))))))

(defun %implemented-by-verdict (id impl)
  "Rule ID's :IMPLEMENTED-BY, resolved: (values IMPL VERDICT). VERDICT is NIL
   when IMPL needs no verdict here (NIL, a symbol, or a string that resolves:
   IMPL is then the symbol, for RUN's liveness check); for a string that does
   not resolve IMPL comes back as given and VERDICT is
     :SKIP — its package is an absent instrument's (internal record of 2026-12-07), a fact about
             the image, counted in RUN's third value;
     :FAIL — any other: a pointer the image cannot resolve is exactly what
             the liveness check is for.
   Prints the line for either. Until internal record of 2026-12-07 both were :FAIL, so the 4
   strings naming the XSLT and XQuery packages failed in the EVAL-only image."
  (if (null impl)
      (values nil nil)
      (multiple-value-bind (resolved why absent) (%resolve-implemented-by impl)
        (cond
          (resolved (values resolved nil))
          (absent
           (format t "  -  ~a: :IMPLEMENTED-BY ~s SKIPPED — ~a~%" id impl why)
           (values impl :skip))
          (t
           (format t "  FAIL ~a: :IMPLEMENTED-BY ~s cannot be resolved — ~a~%"
                   id impl why)
           (values impl :fail))))))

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

(defun %graph-name (designator)
  "DESIGNATOR as the code graph is asked for it: a symbol as PKG::NAME, its
   HOME package's name and its own (internal record of 2026-12-07); a string as it is given.

   Never the bare name. CG:CALLERS matches a bare name against every
   project function's symbol-name and REFUSES one that more than one
   package defines (CODE-GRAPH:AMBIGUOUS-NAME, decision of 2026-11-21). In the gate
   image XForms is loaded, and both src/datetime/types.lisp and
   xforms/src/form-functions.lisp define PARSE-DURATION, so the bare name
   left FO30-8.1-DURATION-T-DESIGNATOR's linkage unanswered (internal record of 2026-12-07 F2).
   A qualified name is resolved to that function directly and cannot be
   ambiguous."
  (etypecase designator
    (symbol (format nil "~a::~a" (package-name (symbol-package designator))
                    (symbol-name designator)))
    (string designator)))

(defun %callers-of (designator)
  "Callers of DESIGNATOR (a symbol, asked as PKG::NAME — %GRAPH-NAME — or a
   string, asked as given) per the code graph: a list (empty when nothing
   calls it), :UNAVAILABLE when no code graph is loaded, or
   (:REFUSED . WHY) when the graph is loaded and the query signalled — a
   name it refuses as ambiguous, or a build that failed.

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
        ;; AN ERROR IS NOT AN EMPTY ANSWER, AND NOT AN ABSENT GRAPH EITHER.
        ;; The first version collapsed a query that SIGNALLED into `no
        ;; callers`, which accused the rule of naming dead code; the second
        ;; collapsed it into :UNAVAILABLE, which the caller reported as `the
        ;; code graph is not loaded` — untrue in the gate image, where the
        ;; graph was loaded and refused the bare name PARSE-DURATION as
        ;; ambiguous (internal record of 2026-12-07 F2, internal record of 2026-12-07). A refusal is its own answer.
        (handler-case (or (values (funcall callers (%graph-name designator))) '())
          (error (c) (cons :refused (substitute #\Space #\Newline (princ-to-string c)))))
        :unavailable)))

(defun %check-linkage (id designator verbose)
  "The LINKAGE check of rule ID: is the function DESIGNATOR names still
   called? Prints its line and returns :PASS, :FAIL or :SKIP.

   THREE ANSWERS, AND NONE OF THEM SILENT (internal record of 2026-12-07). Until then a query
   the graph could not answer was tallied UNCHECKED, a count on the summary
   line that no verdict reads: the rule passed its other checks and its
   linkage simply went missing, so the suite read one check LIGHTER and
   still green (FO30-8.1-DURATION-T-DESIGNATOR, 405 for 406). Now:
     callers          :PASS
     no callers       :FAIL — the rule names dead code
     REFUSED          :FAIL — the graph is loaded and cannot say which
                      function the name means (or could not answer at
                      all): a name that no longer resolves is a defect in
                      the rule or the graph, and must be seen as one
     no code graph    :SKIP — the instrument is absent from this IMAGE (a
                      child without cl-xml-vocabularies/graph, internal record of 2026-12-07's
                      child0), which says nothing about the rule; counted
                      in RUN's skips, its third value, so the gate shows it."
  (let ((callers (%callers-of designator)))
    (cond
      ((eq callers :unavailable)
       (format t "  -  ~a: linkage SKIPPED — no code graph in this image ~
                  (CG:CALLERS absent)~%" id)
       :skip)
      ((and (consp callers) (eq (car callers) :refused))
       (format t "  FAIL ~a: linkage REFUSED — the code graph cannot answer for ~a: ~a~%"
               id (%graph-name designator) (cdr callers))
       :fail)
      ((null callers)
       ;; not `is fbound': a string designator may name no function at
       ;; all, and a qualified name is not checked for existence by the
       ;; graph — it answers no callers for it (internal record of 2026-12-07 S1)
       (format t "  FAIL ~a: NOTHING CALLS ~a in the code graph — ~
                  the rule names dead code, or no function~%" id (%graph-name designator))
       :fail)
      (t
       (when verbose
         (format t "  +  ~a: ~a has ~d caller~:p~%"
                 id (%graph-name designator) (length callers)))
       :pass))))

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

(defvar *evaluates-instruments*
  '(("transform" . :xslt) ("load-xquery-module" . :xquery))
  "fn:NAME -> the instrument (*INSTRUMENTS*) that provides it (internal record of 2026-12-07):
   an :EVALUATES row naming one of these functions is about a layer above
   the EVAL subsystem, so in an image without that instrument it is a SKIP,
   and with the instrument refused a FAILURE (DISCHARGE). fn:transform is
   the XSLT system's, fn:load-xquery-module the XQuery system's: without
   them FUNCTION-LOOKUP answers the empty sequence, which the EVAL-only
   image read as 4 FO31 failures (internal record of 2026-12-07, question 2). A row names a
   function when its text holds `fn:NAME' not continued by a name
   character — a call or a QName string alike; an unprefixed or Q{}-written
   name is not routed (no row is written so).")

(defun %evaluates-instrument (expr)
  "The instrument kind an :EVALUATES row's EXPR needs beyond the EVAL
   subsystem (*EVALUATES-INSTRUMENTS*), or NIL."
  (loop for (name . kind) in *evaluates-instruments*
        when (cl-ppcre:scan (format nil "(?<![\\w:-])fn:~a(?![\\w.-])"
                                    (cl-ppcre:quote-meta-chars name))
                            expr)
          return kind))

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

   Returns a THIRD value, SKIPPED, for an entailment whose instrument is
   ABSENT from the image — :TRANSFORMS when XSLT is not loaded, :QUERIES
   when XQuery is not (%INSTRUMENT): RUN counts it in its own third value,
   the gate's skip column. An instrument PRESENT and unable to answer (its
   package loaded without its function) is a FAILURE. Until internal record of 2026-12-07 both
   were one UNCHECKED tally on the summary line that no verdict read.
   internal record of 2026-12-07 sent three more through the same rule: :CODE-OWED and
   :CODE-UNOWED when SITES is the raise-site scanner's absent or refused
   answer (%RAISE-SITES), and an :EVALUATES row naming fn:transform or
   fn:load-xquery-module when XSLT or XQuery is absent or refused
   (*EVALUATES-INSTRUMENTS*)."
  (flet ((ok (fmt &rest args)
           (declare (ignore fmt args)) (values 1 0 0))
         (no (fmt &rest args)
           (format t "  FAIL ~a: ~?~%" id fmt args) (values 0 1 0))
         (sk (fmt &rest args)
           (format t "  -  ~a: ~?~%" id fmt args) (values 0 0 1)))
    (ecase (first entail)
      ;; SITES is (:ABSENT . WHY) or (:REFUSED . WHY) when the raise-site
      ;; scanner cannot be used (%RAISE-SITES, internal record of 2026-12-07): a skip or a
      ;; failure, never a judgment against an empty table
      (:code-unowed
       (let* ((code (second entail))
              (dec (member code declared :test #'equal))
              (used (and (hash-table-p sites) (gethash code sites))))
         (cond ((and (consp sites) (eq (car sites) :absent))
                (sk "entailment :CODE-UNOWED SKIPPED — ~a" (cdr sites)))
               ((consp sites) (no "entailment :CODE-UNOWED REFUSED — ~a" (cdr sites)))
               (dec (no "entails ~a is UNOWED, but it is declared in ~
                         +SPEC-ERROR-CODES+" code))
               (used (no "entails ~a is UNOWED, but it is raised at ~{~a~^, ~} ~
                          — the choice has changed" code used))
               (t (ok "")))))
      (:code-owed
       (let* ((code (second entail))
              (dec (member code declared :test #'equal))
              (used (and (hash-table-p sites) (gethash code sites))))
         (cond ((and (consp sites) (eq (car sites) :absent))
                (sk "entailment :CODE-OWED SKIPPED — ~a" (cdr sites)))
               ((consp sites) (no "entailment :CODE-OWED REFUSED — ~a" (cdr sites)))
               ((not dec) (no "entails ~a is OWED, but it is not declared" code))
               ((null used) (no "entails ~a is OWED, but nothing raises it" code))
               (t (ok "")))))
      ;; a row naming a function a layer above EVAL provides
      ;; (*EVALUATES-INSTRUMENTS*, internal record of 2026-12-07) is evaluated only with that
      ;; layer's instrument present: absent a skip, refused a failure
      (:evaluates
       (let* ((expr (second entail)) (want (third entail))
              (kind (%evaluates-instrument expr)))
         (multiple-value-bind (f state why) (if kind (%instrument kind) (values nil :present))
           (declare (ignore f))
           (case state
             (:absent (sk "entailment :EVALUATES SKIPPED — ~a, which the row needs: ~s"
                          why expr))
             (:refused (no "entailment :EVALUATES REFUSED — ~a, which the row needs: ~s"
                           why expr))
             (t (let ((got (%evaluate expr)))
                  (if (equal got want)
                      (ok "")
                      (no "entails ~s = ~s, got ~s" expr want got))))))))
      (:transforms
       (destructuring-bind (stylesheet source want) (rest entail)
         (let ((got (%transform stylesheet source)))
           (cond
             ((and (consp got) (eq (car got) :absent))
              (sk "entailment :TRANSFORMS SKIPPED — ~a" (cdr got)))
             ((consp got)
              (no "entailment :TRANSFORMS REFUSED — ~a" (cdr got)))
             ((equal got want) (ok ""))
             (t (no "entails a transform yielding ~s, got ~s" want got))))))
      (:queries
       (destructuring-bind (query want) (rest entail)
         (let ((got (%query query)))
           (cond
             ((and (consp got) (eq (car got) :absent))
              (sk "entailment :QUERIES SKIPPED — ~a" (cdr got)))
             ((consp got)
              (no "entailment :QUERIES REFUSED — ~a" (cdr got)))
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
      ;; predate the third value (UNCHECKED, a skip since internal record of 2026-12-07) and
      ;; answer (values pass fail),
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

(defun %discharge-all (id entails sites declared verbose)
  "Discharge every entailment in ENTAILS for rule ID, in the caller's
   bindings of *DOC*, *IFF-TABLE*, *LAW* and *XSLT-HOST*. Returns
   (values pass fail skip): the SKIP is DISCHARGE's third value, an
   entailment whose instrument is absent from the image, and RUN adds it to
   its own third value, the gate's skip column (internal record of 2026-12-07). Until then RUN
   added it to an UNCHECKED tally that only the summary line printed; this is
   the routing the suite's cells check (%SELF-CELLS)."
  (let ((pass 0) (fail 0) (skip 0))
    (dolist (e entails)
      (multiple-value-bind (p f s) (discharge id e sites declared)
        (incf pass p) (incf fail f) (incf skip (or s 0))
        (when (and verbose (plusp p))
          (format t "  +  ~a: entailment ~a discharged~%" id (first e)))))
    (values pass fail skip)))

(defun %load-spec-queries ()
  "Load tools/spec-queries.lisp when its package is absent and no earlier
   load of it signalled; a load that signals is recorded in
   *INSTRUMENT-LOAD-ERRORS*, so the fragment-scoped quotes FAIL naming it
   rather than reading as an instrument this image never had (internal record of 2026-12-07).
   The fragment-scoped quotes need it, and in the gate this suite runs
   BEFORE that one loads (gate 2 of the xlink arc booked the pair as
   UNCHECKED, 333 -> 332): so it is loaded here, as citation-targets does."
  (unless (or (find-package (second (assoc :spec-queries *instruments*)))
              (assoc :spec-queries *instrument-load-errors*))
    (handler-case
        (load (merge-pathnames "tools/spec-queries.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies)))
      (error (c)
        (push (cons :spec-queries (substitute #\Space #\Newline (princ-to-string c)))
              *instrument-load-errors*)))))

(defun %check-fragment-quote (id spec fragment text verbose)
  "The fragment-scoped R2 for rule ID: is TEXT inside what FRAGMENT resolves
   to in SPEC (a sentence from the wrong section cannot certify the right
   code)? Prints its line and returns :PASS, :FAIL or :SKIP (internal record of 2026-12-07).
     the quote is in the fragment     :PASS
     it is not, or FRAGMENT does not
       resolve in SPEC                :FAIL
     spec-queries cannot answer — its
       package loaded without POINTER,
       its load signalled, or POINTER
       signalled for this fragment    :FAIL — the instrument is there and
                                      broken, a defect
     spec-queries not in the image    :SKIP — a fact about the image; counted
                                      in RUN's third value
   Until internal record of 2026-12-07 the last two were one UNCHECKED tally that no verdict
   read.

   THREE STATES, NOT TWO, for the pointer — the same distinction this file
   draws for :IMPLEMENTED-BY. `(ignore-errors (funcall pointer ...))' gave
   NIL both when the document genuinely has no such anchor and when
   spec-queries could not answer at all, and reported the second as the
   first — \"fragment #extension does not resolve in XSLT30\", a sentence
   about the REC, when the truth was \"the xpointer module is not loaded\",
   a sentence about the image. Measured 2026-09-07: that message sent an arc
   looking for a migration defect in a document that was correct. An oracle
   that cannot answer must say so, never answer NO."
  (multiple-value-bind (pointer state why) (%instrument :spec-queries)
    (let* ((needle (collapse-whitespace text))
           (signalled nil)
           (target (and pointer
                        (handler-case (funcall pointer spec fragment)
                          (error (c) (setf signalled (princ-to-string c)) nil)))))
      (cond
        ((eq state :absent)
         (format t "  -  ~a: fragment-scoped quote SKIPPED — ~a~%" id why)
         :skip)
        ((eq state :refused)
         (format t "  FAIL ~a: fragment #~a REFUSED — ~a~%" id fragment why)
         :fail)
        (signalled
         (format t "  FAIL ~a: fragment #~a REFUSED — spec-queries could not answer: ~a~%"
                 id fragment (substitute #\Space #\Newline signalled))
         :fail)
        ((null target)
         (format t "  FAIL ~a: fragment #~a does not resolve in ~a~%" id fragment spec)
         :fail)
        ((search (remove #\Space needle)
                 (remove #\Space (collapse-whitespace
                                  (if (listp target) (format nil "~{~a ~}" target) target))))
         (when verbose
           (format t "  +  ~a: quote present in #~a (~d chars)~%" id fragment (length needle)))
         :pass)
        (t
         (format t "  FAIL ~a: quote NOT found in fragment #~a of ~a~%       ~s~%"
                 id fragment spec (subseq needle 0 (min 90 (length needle))))
         :fail)))))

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

;;; ── THE SUITE'S OWN CELLS (internal record of 2026-12-07, decisions of 2026-12-07 and 2026-12-07) ─────────
;;;
;;; Each check above that consults an instrument has three answers, and the
;;; gate image only ever exercises one of them (everything is loaded, nothing
;;; is ambiguous but what XForms happens to collide with). These cells stand
;;; the instruments in each state and assert the verdict, so an edit that
;;; returns a check to the posture internal record of 2026-12-07 and internal record of 2026-12-07 removed — a bare
;;; name asked of the graph, a refusal folded into a skip, an absent or
;;; broken instrument tallied where no verdict reads it — turns the suite red
;;; in the gate image itself. Each cell is one pass or one fail of RUN.

(defun %cell (name expected thunk verbose)
  "One cell: THUNK's value, its output captured, against EXPECTED (EQUAL).
   Prints one line (a FAIL with the captured lines beneath it) and returns
   :PASS or :FAIL; a THUNK that signals is a value, (:SIGNALLED TEXT)."
  (let* ((captured (make-string-output-stream))
         (got (handler-case (let ((*standard-output* captured)) (funcall thunk))
                (error (c) (list :signalled (substitute #\Space #\Newline (princ-to-string c))))))
         (lines (get-output-stream-string captured))
         ;; one line per cell: the pretty printer broke a list after a
         ;; long name across lines (internal record of 2026-12-07's first run)
         (*print-pretty* nil))
    (cond
      ((equal got expected)
       (when verbose (format t "  +  CELL ~a: ~s~%" name got))
       :pass)
      (t
       (format t "  FAIL CELL ~a: expected ~s, got ~s~%" name expected got)
       (with-input-from-string (s lines)
         (loop for line = (read-line s nil) while line
               do (format t "       | ~a~%" line)))
       :fail))))

(defun %cell-signalling-instrument (&rest args)
  "An instrument that is present and signals: the cells' stand-in for a
   SPEC-QUERIES:POINTER that cannot answer (reached by name, through
   *INSTRUMENTS*, never called directly)."
  (error "internal record of 2026-12-07 cell: an instrument that signals (~s)" args))

(defun %linkage-fixture ()
  "A bare name the code graph refuses as ambiguous, and one of the functions
   it names that has callers: (values BARE SYMBOL), or NIL.

   FOUND, NOT WRITTEN. internal record of 2026-12-07's fixture was PARSE-DURATION, which is
   ambiguous only while XForms defines one beside the datetime package's; a
   cell naming it would go red the day XForms renames its own, and say
   nothing about this file. So the image's project functions are grouped by
   name, as CG:CALLERS' %RESOLVE groups them to refuse a bare name, and the
   first ambiguous name (in STRING< order) with a candidate the graph gives
   callers is taken. Asked of CG:CALLERS directly, qualified, never through
   %CALLERS-OF: the cells judge that function, so they must not choose their
   fixture with it."
  (let* ((cg (find-package "CG"))
         (functions (and cg (find-symbol "PROJECT-FUNCTIONS" cg)))
         (callers (and cg (find-symbol "CALLERS" cg)))
         (by-name (make-hash-table :test 'equal)))
    (when (and functions (fboundp functions) callers (fboundp callers))
      (dolist (s (funcall functions))
        (push s (gethash (string-upcase (symbol-name s)) by-name)))
      (let ((names (sort (loop for name being the hash-keys of by-name using (hash-value syms)
                               when (rest syms) collect name)
                         #'string<)))
        (dolist (name names)
          (dolist (s (sort (copy-list (gethash name by-name)) #'string<
                           :key (lambda (s) (package-name (symbol-package s)))))
            (when (ignore-errors
                   (plusp (length (funcall callers (format nil "~a::~a"
                                                           (package-name (symbol-package s))
                                                           (symbol-name s))))))
              (return-from %linkage-fixture (values (symbol-name s) s)))))))))

(defun %self-cells (verbose)
  "The suite's own cells; returns (values pass fail skip), which RUN adds to
   its own (internal record of 2026-12-07; 14 cells, and 9 more at internal record of 2026-12-07).

   LINKAGE (decision of 2026-12-07; internal record of 2026-12-07's fixture made permanent), on the
   bare name %LINKAGE-FIXTURE finds: %CHECK-LINKAGE handed the bare name is
   REFUSED and FAILS; the same function qualified, and the symbol itself,
   PASS; a qualified name of no function FAILS. Red if %CALLERS-OF returns
   to bare names (the symbol cell) or folds a refusal into a skip (the bare
   cell). With no code graph in the image the four are SKIPS.
   FRAGMENT-SCOPED QUOTES (decision of 2026-12-07): spec-queries absent, or a
   package it requires absent -> :SKIP; loaded without POINTER, or its load
   signalled, or POINTER signalling -> :FAIL.
   ENTAILMENTS (decision of 2026-12-07): :TRANSFORMS and :QUERIES each with the
   engine instrument absent -> one skip, (0 0 1); present without its
   function -> one failure, (0 1 0); and the routing, %DISCHARGE-ALL of
   both with both absent -> (0 0 2), the two skips RUN adds to its third
   value. The entailments are true of the live engine, so a check that
   ignored *INSTRUMENTS* would PASS them, and still go red here.
   THE ROUTES (decision of 2026-12-07, internal record of 2026-12-07), 3 cells each: the raise-site
   scanner absent -> :CODE-OWED and :CODE-UNOWED (0 0 1), its package loaded
   without SCAN-SOURCES -> :CODE-UNOWED (0 1 0) (the base's empty table
   PASSED it); an :IMPLEMENTED-BY string in an absent instrument's package
   -> :SKIP, in a package of no instrument -> :FAIL, in a loaded
   instrument's package naming no symbol -> :FAIL; an :EVALUATES row naming
   fn:transform with XSLT absent -> (0 0 1), naming fn:load-xquery-module
   with XQuery refused -> (0 1 0), and a row naming neither (fn:transformer)
   with both absent still evaluated -> (1 0 0)."
  (let ((pass 0) (fail 0) (skip 0)
        (here "CL-XML-VOCABULARIES/SPEC-RULE-CONFORMANCE")
        (nowhere "CL-XML-VOCABULARIES/SPEC-RULE-CONFORMANCE/NO-SUCH-PACKAGE-P844")
        (transform '(:transforms
                     "<xsl:stylesheet version=\"3.0\" xmlns:xsl=\"http://www.w3.org/1999/XSL/Transform\"><xsl:output method=\"text\"/><xsl:template match=\"/\">ok</xsl:template></xsl:stylesheet>"
                     "<a/>" "ok"))
        (query '(:queries "1 + 1" "2")))
    (labels ((tally (verdict)
               (ecase verdict (:pass (incf pass)) (:fail (incf fail))))
             (cell (name expected thunk)
               (tally (%cell name expected thunk verbose)))
             (standing (kind package function thunk &optional load-error)
               ;; THUNK with instrument KIND stood in as PACKAGE::FUNCTION
               (let ((*instruments* (cons (list kind package function
                                                (format nil "the cell's ~(~a~)" kind))
                                          *instruments*))
                     (*instrument-load-errors* (and load-error
                                                    (list (cons kind load-error)))))
                 (funcall thunk))))
      ;; LINKAGE
      (let ((cg (find-package "CG")))
        (if (not (and cg (find-symbol "CALLERS" cg) (fboundp (find-symbol "CALLERS" cg))))
            (progn (incf skip 4)
                   (format t "  -  CELL linkage: 4 cells SKIPPED — no code graph in this ~
                              image (CG:CALLERS absent)~%"))
            (multiple-value-bind (bare sym) (%linkage-fixture)
              (if (null bare)
                  (progn (incf fail)
                         (format t "  FAIL CELL linkage: the code graph is loaded and no bare ~
                                    name is ambiguous with a candidate it gives callers — the ~
                                    fixture cannot be built (CG::PROJECT-FUNCTIONS renamed?)~%"))
                  (let ((qualified (format nil "~a::~a" (package-name (symbol-package sym))
                                           (symbol-name sym))))
                    (cell (format nil "linkage, bare ambiguous ~s refused" bare) '(:fail :refused)
                          (lambda ()
                            (list (%check-linkage "CELL" bare nil)
                                  (let ((c (%callers-of bare))) (if (consp c) (car c) c)))))
                    (cell (format nil "linkage, qualified ~a" qualified) :pass
                          (lambda () (%check-linkage "CELL" qualified nil)))
                    (cell (format nil "linkage, the symbol ~s" sym) :pass
                          (lambda () (%check-linkage "CELL" sym nil)))
                    (cell "linkage, a qualified name of no function" :fail
                          (lambda ()
                            (%check-linkage "CELL" (format nil "~a::NO-SUCH-FUNCTION-P844" here)
                                            nil))))))))
      ;; FRAGMENT-SCOPED QUOTES
      (flet ((fragment () (%check-fragment-quote "CELL" :xslt30 "extension" "cell" nil)))
        (cell "fragment quote, spec-queries absent" :skip
              (lambda () (standing :spec-queries nowhere "POINTER" #'fragment)))
        (cell "fragment quote, spec-queries without POINTER" :fail
              (lambda () (standing :spec-queries here "NO-SUCH-FUNCTION-P844" #'fragment)))
        (cell "fragment quote, POINTER signals" :fail
              (lambda () (standing :spec-queries here "%CELL-SIGNALLING-INSTRUMENT" #'fragment)))
        (cell "fragment quote, spec-queries' load signalled" :fail
              (lambda () (standing :spec-queries nowhere "POINTER" #'fragment
                                   "the cell's load that signalled")))
        ;; a POINTER that would signal, beside a package it requires that is
        ;; absent: a skip, never the failure the call would give
        (cell "fragment quote, a package spec-queries requires absent" :skip
              (lambda ()
                (let ((*instruments* (cons (list :spec-queries here "%CELL-SIGNALLING-INSTRUMENT"
                                                 "the cell's spec-queries" (list nowhere))
                                           *instruments*))
                      (*instrument-load-errors* '()))
                  (fragment)))))
      ;; ENTAILMENTS
      (let ((sites (make-hash-table :test 'equal)))
        (flet ((discharged (entail)
                 (lambda () (multiple-value-list (discharge "CELL" entail sites '())))))
          (cell ":TRANSFORMS, XSLT absent" '(0 0 1)
                (lambda () (standing :xslt nowhere "TRANSFORM-STRING" (discharged transform))))
          (cell ":TRANSFORMS, XSLT without TRANSFORM-STRING" '(0 1 0)
                (lambda () (standing :xslt here "NO-SUCH-FUNCTION-P844" (discharged transform))))
          (cell ":QUERIES, XQuery absent" '(0 0 1)
                (lambda () (standing :xquery nowhere "EVALUATE-XQUERY" (discharged query))))
          (cell ":QUERIES, XQuery without EVALUATE-XQUERY" '(0 1 0)
                (lambda () (standing :xquery here "NO-SUCH-FUNCTION-P844" (discharged query))))
          (cell "entailment skips routed to RUN's third value" '(0 0 2)
                (lambda ()
                  (standing :xslt nowhere "TRANSFORM-STRING"
                            (lambda ()
                              (standing :xquery nowhere "EVALUATE-XQUERY"
                                        (lambda ()
                                          (multiple-value-list
                                           (%discharge-all "CELL" (list transform query)
                                                           sites '() nil))))))))))
      ;; THE ROUTES (internal record of 2026-12-07): the raise-site scanner, an :IMPLEMENTED-BY
      ;; string in an instrument's package, an :EVALUATES row naming a
      ;; function an instrument provides
      (flet ((owed (kind)
               (lambda ()
                 (multiple-value-list
                  (discharge "CELL" (list kind "XPTY0004") (%raise-sites) '()))))
             (verdict (impl)
               (lambda () (nth-value 1 (%implemented-by-verdict "CELL" impl))))
             (evaluated (expr want)
               ;; :EVALUATES reads no raise sites: NIL for SITES
               (lambda ()
                 (multiple-value-list
                  (discharge "CELL" (list :evaluates expr want) nil '())))))
        (cell ":CODE-OWED, raise-site scanner absent" '(0 0 1)
              (lambda () (standing :raise-sites nowhere "SCAN-SOURCES" (owed :code-owed))))
        (cell ":CODE-UNOWED, raise-site scanner absent" '(0 0 1)
              (lambda () (standing :raise-sites nowhere "SCAN-SOURCES" (owed :code-unowed))))
        (cell ":CODE-UNOWED, spec-code-conformance without SCAN-SOURCES" '(0 1 0)
              (lambda () (standing :raise-sites here "NO-SUCH-FUNCTION-P848" (owed :code-unowed))))
        (cell ":IMPLEMENTED-BY in an absent instrument's package" :skip
              (lambda () (standing :xslt nowhere "TRANSFORM-STRING"
                                   (verdict (format nil "~a::EXEC-ASSERT" nowhere)))))
        (cell ":IMPLEMENTED-BY in a package of no instrument" :fail
              (verdict "cl-xml-vocabularies/no-such-package-p848::exec-assert"))
        (cell ":IMPLEMENTED-BY in a loaded instrument's package, no such symbol" :fail
              (lambda () (standing :xslt here "%CELL"
                                   (verdict (format nil "~a::NO-SUCH-SYMBOL-P848" here)))))
        (cell ":EVALUATES naming fn:transform, XSLT absent" '(0 0 1)
              (lambda ()
                (standing :xslt nowhere "TRANSFORM-STRING"
                          (evaluated "count(fn:function-lookup(xs:QName('fn:transform'),1))" "1"))))
        (cell ":EVALUATES naming fn:load-xquery-module, XQuery without its function" '(0 1 0)
              (lambda ()
                (standing :xquery here "NO-SUCH-FUNCTION-P848"
                          (evaluated "count(fn:function-lookup(xs:QName('fn:load-xquery-module'),1))"
                                     "1"))))
        (cell ":EVALUATES naming neither (fn:transformer), XSLT and XQuery absent" '(1 0 0)
              (lambda ()
                (standing :xslt nowhere "TRANSFORM-STRING"
                          (lambda ()
                            (standing :xquery nowhere "EVALUATE-XQUERY"
                                      (evaluated "string-length('fn:transformer')" "14"))))))))
    (values pass fail skip)))

(defun run (&key (verbose t))
  "Check every declared spec rule. Returns (values passed failed), and
   the skips third when a cited spec copy is absent (internal record of 2026-12-01), the
   image has no code graph for the linkage checks (internal record of 2026-12-07), or no
   spec-queries, XSLT or XQuery for the checks that need them (internal record of 2026-12-07),
   or no raise-site scanner (spec-code-conformance) for :CODE-OWED and
   :CODE-UNOWED (internal record of 2026-12-07). See the file's header: WHAT EACH IMAGE GIVES.
   Nothing is tallied apart from a verdict: every check is a pass, a
   failure or a skip, the suite's own cells included (%SELF-CELLS).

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
  (let ((pass 0) (fail 0) (skipped 0) (unlocated 0) (outside-options 0)
        (linkage-skipped 0) (instrument-skipped 0)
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
             ;; lacks it (internal record of 2026-12-01): its quotes and the entailments that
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
           (let ((doc (prose:stripped-text (cdr entry))))
             (%load-spec-queries)
             (dolist (q quotes)
               ;; A quote is a string, checked anywhere in the document
               ;; (R2), or a (FRAGMENT TEXT) pair, checked inside the
               ;; text FRAGMENT resolves to (the fragment-scoped R2:
               ;; a sentence from the wrong section cannot certify the
               ;; right code). The pair needs spec-queries: without it
               ;; the pair is a SKIP, and with it unable to answer a
               ;; FAILURE (%CHECK-FRAGMENT-QUOTE, internal record of 2026-12-07), never a pass.
               (if (consp q)
                   (destructuring-bind (fragment text) q
                     (ecase (%check-fragment-quote id spec fragment text verbose)
                       (:pass (incf pass))
                       (:fail (incf fail))
                       (:skip (incf instrument-skipped))))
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
        ;; rather than passing as unlocated — unless its package is an
        ;; absent instrument's, a SKIP (%IMPLEMENTED-BY-VERDICT, internal record of 2026-12-07).
        (multiple-value-bind (resolved verdict) (%implemented-by-verdict id impl)
          (case verdict
            (:fail (incf fail))
            (:skip (incf instrument-skipped)))
          (setf impl resolved))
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
              ;; LOUD, never silent. `boundary-control` wraps the same
              ;; query in `(when callers …)` inside IGNORE-ERRORS, so its
              ;; inverse-door check goes quietly inert when the graph is
              ;; absent — the failure mode this one is written to avoid.
              ;; Since internal record of 2026-12-07 a linkage the graph cannot answer is no
              ;; longer a tally beside a green count: a refused name FAILS
              ;; and an absent graph is a SKIP (see %CHECK-LINKAGE).
              (ecase (%check-linkage id impl verbose)
                (:pass (incf pass))
                (:fail (incf fail))
                (:skip (incf linkage-skipped))))))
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
          (multiple-value-bind (p f s)
              (let ((*doc* (if entry (prose:stripped-text (cdr entry)) ""))
                    (*iff-table* (%slot rule "SPEC-RULE-IFF-TABLE"))
                    (*law* (%slot rule "SPEC-RULE-LAW"))
                    ;; an XSLT rule's :EVALUATES rows ask as an XSLT host
                    (*xslt-host* (and (member (%slot rule "SPEC-RULE-SPEC")
                                              '(:xslt30 :xslt20 :xslt40))
                                      t)))
                (%discharge-all
                 id
                 (if absent
                     (let ((reading (remove :section-exists entails :key #'first :test-not #'eq)))
                       (when reading
                         (incf skipped (length reading))
                         (format t "  -  ~a: ~d :section-exists entailment~:p skipped — ~a~%"
                                 id (length reading) (spec-copies:absent-reason absent)))
                       (remove :section-exists entails :key #'first))
                     entails)
                 sites declared verbose))
            ;; S: entailments whose instrument is absent from the image —
            ;; skips, in RUN's third value (internal record of 2026-12-07)
            (incf pass p) (incf fail f) (incf instrument-skipped s)))))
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
    ;; THE SUITE'S OWN CELLS (internal record of 2026-12-07): each instrument's three answers,
    ;; stood in and asserted — see %SELF-CELLS. Their skips (no code graph:
    ;; the linkage cells) are linkage skips.
    (multiple-value-bind (cp cf cs) (%self-cells verbose)
      (incf pass cp) (incf fail cf) (incf linkage-skipped cs))
    (format t "~&  spec-rule-conformance: ~d rule~:p, ~d pass, ~d fail~
               ~[~:;, ~:*~d unlocated (choice with no single site)~]~
               ~[~:;, ~:*~d outside declared options (see notes)~]~
               ~[~:;, ~:*~d §-number under another heading~]~%"
            (length rules) pass fail unlocated outside-options
            mislabelled-sections)
    ;; a skip only when a copy was absent (internal record of 2026-12-01), the image has no
    ;; code graph for the linkage checks (internal record of 2026-12-07), or no spec-queries,
    ;; XSLT or XQuery for the fragment-scoped quotes and the :TRANSFORMS and
    ;; :QUERIES entailments (internal record of 2026-12-07): with every copy present and every
    ;; instrument loaded the answer is the two values it always was
    (when (plusp skipped)
      (format t "~&  spec-rule-conformance: ~d skipped — a cited spec copy is absent~%" skipped))
    (when (plusp linkage-skipped)
      (format t "~&  spec-rule-conformance: ~d linkage check~:p skipped — no code graph in this image~%"
              linkage-skipped))
    (when (plusp instrument-skipped)
      (format t "~&  spec-rule-conformance: ~d check~:p skipped — an instrument is not in this ~
                 image (spec-queries, spec-code-conformance, XSLT or XQuery)~%"
              instrument-skipped))
    (let ((skips (+ skipped linkage-skipped instrument-skipped)))
      (if (plusp skips)
          (values pass fail skips)
          (values pass fail)))))

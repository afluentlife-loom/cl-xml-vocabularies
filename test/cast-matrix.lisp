;;;; cast-matrix.lisp — the casting operators' truth table.
;;;;
;;;; declared-domain-tables item 2 (design_declared_domain_tables.md,
;;;; 2026-08-24): F&O 19.1's casting table, the most literally
;;;; table-shaped text in the spec, arbitrated the same way the
;;;; comparison matrix arbitrated B.2 — enumerate the cells, PREDICT
;;;; from the engine's own +CAST-MATRIX+ (imported, not re-
;;;; transcribed: cl-xml-vocabularies/eval already carries this table
;;;; as data, unlike comparison, which had none until item 24 phase 1
;;;; built one), arbitrate every prediction against SaxonC-HE, freeze
;;;; only at zero spec-wrong, and only THEN measure the engine's own
;;;; CAST AS / CASTABLE AS behaviour against the frozen truth.
;;;;
;;;; Two levels per cell, because F&O's table has two questions:
;;;;   FAMILY  -- is SOURCE-KIND castable to TARGET-FAMILY at all
;;;;              (+CAST-MATRIX+'s own granularity; a static XPTY0004
;;;;              question, decided before any string is read)
;;;;   LEXICAL -- for an ALLOWED family pair, does THIS representative
;;;;              value actually cast (FORG0001 lives here, and is
;;;;              type-name-grained, not family-grained -- xs:integer
;;;;              and xs:double are one FAMILY with different lexical
;;;;              spaces, which is why +CAST-LEXICAL-TESTS+ keys by
;;;;              type name and this matrix probes at least two
;;;;              numeric representatives)

(defpackage #:cast-matrix
  (:use #:cl)
  (:local-nicknames (#:xe #:cl-xml-vocabularies/eval))
  (:export #:cells #:check #:report #:emit-divergences
           #:*known-divergences*))

(in-package #:cast-matrix)

;;; ===================================================================
;;; Source kinds -- one representative literal each, matching
;;; XE:CAST-SOURCE-KIND's own classification exactly.
;;; ===================================================================

(defparameter *sources*
  '((:string        "'abc'")
    (:any-uri       "xs:anyURI('http://e/a')")
    (:numeric       "5")
    (:boolean       "true()")
    (:date-time     "xs:dateTime('2020-01-01T10:00:00')")
    (:date          "xs:date('2020-01-01')")
    (:time          "xs:time('10:00:00')")
    (:duration      "xs:duration('P1Y1D')")
    ;; :YM-DURATION/:DT-DURATION are ROW LABELS for this matrix's own
    ;; cells, not real XE:CAST-SOURCE-KIND outputs -- that function
    ;; classifies every XPATH-DURATION subclass (plain, yearMonth,
    ;; dayTime) as the ONE kind :DURATION, so a yearMonthDuration
    ;; value reads +CAST-MATRIX+'s :DURATION row same as any other
    ;; duration. Kept as separate ROWS to measure the engine's actual
    ;; per-value behaviour (a value's own family may still matter past
    ;; the static matrix check, e.g. RESULT validity), but PREDICTED
    ;; from :DURATION -- the first cut used :YM-DURATION/:DT-DURATION
    ;; as prediction keys too, and since neither is a real row in
    ;; +CAST-MATRIX+, CAST-ALLOWED-P silently answered NIL (false) for
    ;; everything, producing ten false spec-wrong cells that were a
    ;; bug in this matrix, not in the engine or the table it reads.
    (:ym-duration   "xs:yearMonthDuration('P1Y')" :duration)
    (:dt-duration   "xs:dayTimeDuration('P1D')" :duration)
    (:g-year        "xs:gYear('2020')")
    (:g-year-month  "xs:gYearMonth('2020-01')")
    (:g-month       "xs:gMonth('--01')")
    (:g-month-day   "xs:gMonthDay('--01-01')")
    (:g-day         "xs:gDay('---01')")
    (:hex-binary    "xs:hexBinary('00')")
    (:base64-binary "xs:base64Binary('AA==')")
    (:qname         "xs:QName('a')"))
  "(SOURCE-KIND LITERAL &OPTIONAL PREDICT-AS). Three duration rows
   share one CAST-SOURCE-KIND classification (:DURATION -- see the
   PREDICT-AS note on the yearMonth/dayTime entries above) but stay
   separate ROWS here to measure the engine's actual per-value
   behaviour, not just the static matrix question.")

(defparameter *target-families*
  '((:string-f      "string")
    ;; :NAME-F's representative is "token", not "NCName" -- NCName's
    ;; lexical space forbids ':' and a leading digit, so it fails on
    ;; several sources' own canonical string rendering (a dateTime's
    ;; ':' separators, a numeric's leading digit) for reasons that
    ;; have nothing to do with FAMILY-level castability, which is
    ;; this table's question. token carries the whiteSpace=collapse
    ;; facet, applied BEFORE any further lexical test -- so it is not
    ;; that its lexical space FORBIDS padding (the review of this
    ;; build measured `'a  b' castable as xs:token` TRUE in both
    ;; engines, correcting an earlier version of this comment that
    ;; claimed padding was rejected); rather, collapse NORMALISES it
    ;; away before token's own space is even asked, so every
    ;; canonical rendering this matrix produces reaches the family
    ;; question cleanly regardless of whatever whitespace it has.
    (:name-f        "token")
    (:any-uri       "anyURI")
    (:numeric       "integer")
    (:numeric       "double")
    (:boolean       "boolean")
    (:date-time     "dateTime")
    (:date          "date")
    (:time          "time")
    (:g-year        "gYear")
    (:g-year-month  "gYearMonth")
    (:g-month       "gMonth")
    (:g-month-day   "gMonthDay")
    (:g-day         "gDay")
    (:duration      "duration")
    (:ym-duration   "yearMonthDuration")
    (:dt-duration   "dayTimeDuration")
    (:qname         "QName")
    (:hex-binary    "hexBinary")
    (:base64-binary "base64Binary")
    ;; xs:error (XSD 1.1, XPath 3.1 §2.5.5.4): the empty type, its own
    ;; family in XE:CAST-TARGET-FAMILY rather than falling to :OTHER
    ;; (found live 2026-08-25, after the item-5-judgment-2 build made
    ;; "error" resolve as a recognised type-name keyword instead of
    ;; raising XPST0051 ahead of ever reaching this matrix -- the
    ;; static error had been masking a real gap: :OTHER shares
    ;; +CAST-MATRIX+'s :ALL rows with :STRING, so every source cast
    ;; TRUE). XE:CAST-ALLOWED-P hard-overrides :ERROR to NIL for every
    ;; source-kind, so every row below predicts false uniformly --
    ;; there is no allowed source, unlike every other row here.
    (:error         "error"))
  "(TARGET-FAMILY TYPE-NAME). TYPE-NAME is a representative member of
   TARGET-FAMILY at XE:+CAST-TARGET-FAMILIES+'s granularity. :numeric
   gets TWO representatives (integer, double) because the family
   groups types whose LEXICAL spaces differ, even though family-level
   castability doesn't.")

;;; ===================================================================
;;; Cells and prediction
;;; ===================================================================

(defstruct cell id source-kind literal target-family type-name
           expr-castable predicted-family
           ;; EXPR-CAST-VALUE: the "cast as" value probe (wrapped in
           ;; fn:string() so the comparison is against the XDM's own
           ;; serialization, not a raw Lisp print representation --
           ;; the harness bug the first draft of this check hit).
           ;; NIL for cells that are not FAMILY-allowed (nothing to
           ;; cast) or predicted :INVALID (the cast is expected to
           ;; fail, and CHECK's :EXPR-CASTABLE probe already covers
           ;; that side). Added closing a gap the Opus review found:
           ;; the 96-cell positive-value sweep this build's own
           ;; commit message described was run by hand and never
           ;; landed in the instrument, so guard 30 could not catch a
           ;; regression in it.
           expr-cast-value)

(defparameter *string-source-lexical*
  '(("string" . "'abc'") ("token" . "'abc'") ("anyURI" . "'http://e/a'")
    ("integer" . "'5'") ("double" . "'5.5'")
    ("boolean" . "'true'")
    ("dateTime" . "'2020-01-01T10:00:00'") ("date" . "'2020-01-01'")
    ("time" . "'10:00:00'")
    ("gYear" . "'2020'") ("gYearMonth" . "'2020-01'") ("gMonth" . "'--01'")
    ("gMonthDay" . "'--01-01'") ("gDay" . "'---01'")
    ("duration" . "'P1Y1D'") ("yearMonthDuration" . "'P1Y'")
    ("dayTimeDuration" . "'P1D'")
    ("QName" . "'a'") ("hexBinary" . "'00'") ("base64Binary" . "'AA=='"))
  "The FAMILY question -- is SOURCE-KIND castable to TARGET-FAMILY at
   all, +CAST-MATRIX+'s own question, decided before any lexical form
   is read -- is not the same question a `castable as` EXPRESSION asks
   when the literal is a STRING: a string's family row is :ALL, the
   lexical space decides at parse, so a family-level truth needs a
   LEXICALLY VALID representative to probe honestly. Every other
   source kind already IS a well-typed value with no ambiguity here;
   only the string row needs this table.

   Built after the first cast-matrix run found 38 false spec-wrong
   cells, all the bare source literal (not lexically valid for most
   targets) castable as xs:TARGET -- the LEXICAL question's true
   answer standing in for the FAMILY question this matrix asks. The
   instrument's own prediction column caught its own defect, same as
   the comparison matrix's founding pattern.")

(defparameter *invalid-lexical*
  '(("string" . nil) ("token" . nil)                ; string family has no invalid form to probe
    ;; anyURI has none either -- measured against BOTH SaxonC-HE and
    ;; Saxon-EE (2026-08-24, review of this build): xs:anyURI's
    ;; lexical space is unconstrained under XSD 1.1, which is what
    ;; this engine's OWN QT3 driver already declares (it skips every
    ;; xsd-version != 1.1 castable/cast test). '%' -- the ONE case
    ;; this engine used to reject, via a since-deleted XSD-1.0-only
    ;; predicate (LEX-ANY-URI-P, src/eval/eval.lisp) -- came back
    ;; TRUE from both oracles. Even embedded whitespace and an
    ;; RFC-3986-illegal IPv6 bracket form came back TRUE. No
    ;; representative invalid literal belongs here.
    ("integer" . "'not-a-number'") ("double" . "'not-a-number'")
    ("boolean" . "'maybe'")
    ("dateTime" . "'not-a-date'") ("date" . "'not-a-date'") ("time" . "'not-a-time'")
    ("gYear" . "'not-a-year'") ("gYearMonth" . "'2020'") ("gMonth" . "'01'")
    ("gMonthDay" . "'01-01'") ("gDay" . "'01'")
    ("duration" . "'not-a-duration'") ("yearMonthDuration" . "'P1D'")
    ("dayTimeDuration" . "'P1Y'")
    ("QName" . "':::'") ("hexBinary" . "'zz'") ("base64Binary" . "'@@@'"))
  "One INVALID lexical form per target type name -- the other half of
   the LEXICAL question this module's header promises (F&O 19.1's
   FORG0001 side, not just its XPTY0004 side). NIL for the two
   :STRING-F-adjacent representatives (string, token) because their
   lexical space is unrestricted -- there is no invalid string.")

(defparameter *padded-lexical*
  '(("integer" . "'  127  '") ("double" . "'  1.5  '")
    ("date" . "' 2020-01-01 '") ("token" . "'  abc  '")
    ("byte" . "'  100  '"))
  "A WHITESPACE-PADDED but otherwise valid lexical form per target
   type name -- the padded forms xs:date(' 2004-10-13 ') etc. are
   legal input (F&O's whiteSpace=collapse facet strips padding before
   the lexical test runs; src/eval/eval.lisp's CAST-APPLY-WHITESPACE-
   FACET). Built to close a real blind spot the Opus review of this
   build found: guard 30 is BLIND to CAST-SOURCE-KIND misclassifying
   a genuine :STRING source as :OTHER, because both rows read :ALL
   from +CAST-MATRIX+ (family-level castability is identical either
   way) -- but only a TRUE :string source gets the whitespace facet
   applied at all (src/eval/eval.lisp's `(member kind '(:string
   :any-uri))` gate), so under that specific misclassification these
   padded forms would wrongly fail where the other 375+ cells --
   built from already-canonical, unpadded literals -- would not.")

(defparameter *error-code-cells*
  '(("'1' cast as xs:error"                      . :FORG0001)
    ("5 cast as xs:error"                        . :FORG0001)
    ("xs:date('2020-01-01') cast as xs:error"    . :FORG0001)
    ("xs:error('x')"                             . :FORG0001)
    ;; THE CONTRAST ROWS, and the reason this table is not a
    ;; tautology: an ordinary FAMILY refusal must stay XPTY0004 and a
    ;; LEXICAL failure must stay FORG0001. Without them, every row
    ;; above would pass just as well if the whole matrix raised one
    ;; single code for everything -- which is precisely the state the
    ;; xs:error rows exist to rule out.
    ("xs:date('2020-01-01') cast as xs:integer"  . :XPTY0004)
    ("'abc' cast as xs:integer"                  . :FORG0001))
  "Expected ERROR CODE per failing cast -- the column CELLS below
   cannot express, because CASTABLE-AS collapses every code to
   `false` and CELL-EXPR-CAST-VALUE is NIL for anything that fails.

   Built closing a hole this instrument's own xs:error row could not
   see (review of task_30fc27db, 2026-08-25). XPath 3.1 §2.5.5.4 /
   F&O §18.4 make `cast as xs:error` a DYNAMIC error (err:FORG0001,
   per the QT3TS bug-29173 resolution) rather than the matrix's usual
   static-ish XPTY0004 -- but in THIS engine EVAL-ERROR raises both
   codes as XPATH-DYNAMIC-ERROR, so CASTABLE-EXPRESSION-P swallows
   them identically and answers `false` either way. The distinction
   the fix exists to make was therefore invisible to every other cell
   here: reverting SIGNAL-CAST-FAMILY-REFUSAL to a plain XPTY0004
   left guard 30 fully green. This table is what fails instead.

   FROZEN, not live-predicted, and checked on EVERY run rather than
   only under :arbitrate -- the same house pattern as CAST-MATRIX-
   DIVERGENCES.LISP. Each code was read from SaxonC-HE once
   (2026-08-25, via xsl:try/$err:code, which reports the code itself
   rather than merely that something failed): all four xs:error rows
   and 'abc'-to-integer answer err:FORG0001 there.")

(defun error-code-of (expr)
  "The engine's error CODE for EXPR, or a marker if it did not fail."
  (handler-case (progn (cl-xml-vocabularies/eval:evaluate-xpath expr) :NO-ERROR)
    (cl-xml-vocabularies/eval:xpath-evaluation-error (c)
      (cl-xml-vocabularies/eval:xpath-error-code c))
    (error () :NON-XPATH-ERROR)))

(defun cells ()
  (let (out)
    (dolist (s *sources*)
      (destructuring-bind (kind literal &optional (predict-as kind)) s
        (dolist (tg *target-families*)
          (destructuring-bind (family type-name) tg
            (let ((probe (if (eq kind :string)
                             (or (cdr (assoc type-name *string-source-lexical* :test #'string=))
                                 literal)
                             literal)))
              (push (make-cell
                     :id (format nil "~(~a/~a~)" kind type-name)
                     :source-kind kind :literal literal
                     :target-family family :type-name type-name
                     :expr-castable (format nil "(~a) castable as xs:~a" probe type-name)
                     :expr-cast-value (and (xe:cast-allowed-p predict-as family)
                                           (format nil "string((~a) cast as xs:~a)" probe type-name))
                     :predicted-family (xe:cast-allowed-p predict-as family))
                    out)
              ;; The FAMILY-allowed, string-sourced, LEXICAL-invalid
              ;; cell: only meaningful once (per target, not per
              ;; source) and only when a string source can even
              ;; reach this target's lexical test -- :STRING's family
              ;; row is :ALL, so every target qualifies.
              (when (and (eq kind :string) (xe:cast-allowed-p :string family))
                (let ((bad (cdr (assoc type-name *invalid-lexical* :test #'string=))))
                  (when bad
                    (push (make-cell
                           :id (format nil "~(invalid/~a~)" type-name)
                           :source-kind :string :literal bad
                           :target-family family :type-name type-name
                           :expr-castable (format nil "(~a) castable as xs:~a" bad type-name)
                           :predicted-family :invalid)
                          out))))
              (when (and (eq kind :string) (xe:cast-allowed-p :string family))
                (let ((padded (cdr (assoc type-name *padded-lexical* :test #'string=))))
                  (when padded
                    (push (make-cell
                           :id (format nil "~(padded/~a~)" type-name)
                           :source-kind :string :literal padded
                           :target-family family :type-name type-name
                           :expr-castable (format nil "(~a) castable as xs:~a" padded type-name)
                           :predicted-family t)
                          out)))))))))
    (nreverse out)))

;;; ===================================================================
;;; Measurement -- ours and Saxon's
;;; ===================================================================

(defun ours (expr)
  (handler-case
      (let ((v (cl-xml-vocabularies/eval:evaluate-xpath expr)))
        (cond ((eq v :true) "true") ((eq v :false) "false") (t (princ-to-string v))))
    (error () :error)))

(defvar *saxon-checked* nil)

(defun saxon-available-p ()
  (unless *saxon-checked*
    (setf *saxon-checked* t)
    (handler-case
        (load (merge-pathnames "tools/saxon-differential.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies)))
      (error () nil)))
  (let ((f (find-symbol "SAXON-AVAILABLE-P" "SAXON-DIFFERENTIAL")))
    (and f (fboundp f) (funcall f))))

(defun %xml-escape (s)
  (with-output-to-string (out)
    (loop for c across s
          do (case c
               (#\' (write-string "&apos;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (t (write-char c out))))))

(defun theirs (expr)
  (handler-case
      (funcall (find-symbol "TRANSFORM-STRING" "SAXON-DIFFERENTIAL")
               (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' xmlns:xs='http://www.w3.org/2001/XMLSchema'><xsl:output method='text'/><xsl:template match='/'><xsl:value-of select=\"~a\"/></xsl:template></xsl:stylesheet>"
                       (%xml-escape expr))
               "<r/>")
    (error () :error)))

(defparameter *known-divergences* '()
  "Cell ids where OURS's castable-as answer is known not to match the
   arbitrated prediction. Same double ratchet as the comparison
   matrix: an unlisted divergence fails, and a listed cell that starts
   passing fails until its line is deleted. Populated from
   cast-matrix-divergences.lisp, a GENERATED file (EMIT-DIVERGENCES).")

(let ((f (merge-pathnames "test/cast-matrix-divergences.lisp"
                          (asdf:system-source-directory :cl-xml-vocabularies))))
  (when (probe-file f) (load f)))

(defun predicted-string (c)
  "true or false, as a STRING -- CELL-PREDICTED-FAMILY is a boolean
   EXCEPT the sentinel :INVALID (a lexically-bad string on an
   allowed family pair: FAMILY says yes, LEXICAL says no, so the
   cell's true prediction is false)."
  (if (eq (cell-predicted-family c) :invalid) "false"
      (if (cell-predicted-family c) "true" "false")))

(defun emit-divergences (&key (out (merge-pathnames
                                    "test/cast-matrix-divergences.lisp"
                                    (asdf:system-source-directory :cl-xml-vocabularies))))
  "Regenerate the declared-divergences file from the CURRENT engine
   against the CURRENT (Saxon-arbitrated) predictions. Read the diff
   before committing it: an ADDED line declares a new divergence; a
   REMOVED line claims a fix."
  (let (ids)
    (dolist (c (cells))
      (let* ((pred (predicted-string c))
             (o (ours (cell-expr-castable c))))
        (unless (equal pred o) (push (cell-id c) ids))))
    (setf ids (nreverse ids))
    (with-open-file (s out :direction :output :if-exists :supersede)
      (format s ";;;; GENERATED by (cast-matrix::emit-divergences) — do not edit ids in by hand.~%")
      (format s ";;;; Adding a line = declaring a new divergence; deleting one = claiming a fix.~%")
      (format s "(in-package #:cast-matrix)~%(setf *known-divergences*~%  '(~{~s~^~%    ~}))~%"
              ids))
    (length ids)))

(defun check (&key verbose (arbitrate t))
  "(values PASS FAIL). SPEC-WRONG (prediction vs Saxon, family-level
   castable-as), DIVERGED (ours vs truth, unlisted), FIXED (listed but
   now agreeing)."
  (let ((pass 0) (fail 0) (spec-wrong 0) (diverged 0) (fixed 0)
        (saxon (and arbitrate (saxon-available-p)))
        samples)
    (labels ((sample (&rest r) (when (< (length samples) 15) (push r samples)))
             ;; THE VALUE COLUMN (Opus review of this build,
             ;; 2026-08-24): does an ALLOWED cast actually PRODUCE the
             ;; Saxon-agreeing VALUE, not just answer "castable"? This
             ;; 96-cell sweep was run by hand while building the
             ;; instrument and never landed in it -- guard 30 could
             ;; not have caught a regression here. Own ID namespace
             ;; ("/value" suffix) so it shares *KNOWN-DIVERGENCES*
             ;; without colliding with the family-level id.
             ;;
             ;; UNLIKE the family column, there is no cheap LIVE
             ;; prediction for an exact result STRING the way
             ;; XE:CAST-ALLOWED-P is one for castability -- the only
             ;; source of truth is Saxon itself. So this column is
             ;; SKIPPED under :arbitrate nil (guard 30's own mode)
             ;; rather than silently auto-passing with nothing
             ;; checked, which would make the "96/96" claim a fiction
             ;; the gate cannot back up. Re-run (cast-matrix:check
             ;; :arbitrate t) by hand to exercise it -- the same
             ;; discipline the family column already asks for when
             ;; +CAST-MATRIX+ changes, extended honestly rather than
             ;; faked cheaply.
             ;;
             ;; Not quite the last word (Fable's final assessment of
             ;; item 2, 2026-08-24): "no cheap prediction exists" is
             ;; true for a LIVE one, but CAST-MATRIX-DIVERGENCES.LISP
             ;; is exactly this instrument's own house pattern for a
             ;; FROZEN one -- a generated, Saxon-verified-once,
             ;; checked-every-run artifact with a double ratchet. An
             ;; analogous emit-values-style file of the 96 expected
             ;; strings would give this column unarbitrated coverage
             ;; at zero per-run Saxon cost. Not built: recorded as the
             ;; next refinement, not a gap this skip-with-comment
             ;; needs to apologise for.
             (run-value-cell (id expr)
               (when saxon
                 (let* ((o (ours expr))
                        (s (theirs expr))
                        (known (member id *known-divergences* :test #'string=)))
                   (cond
                     ((equal s o)
                      (if known
                          (progn (incf fixed) (incf fail) (sample id :FIXED-DELETE-FROM-LIST))
                          (incf pass)))
                     (known (incf pass))
                     (t (incf diverged) (incf fail)
                        (sample id :DIVERGED :ours o :saxon s :expr expr)))))))
      (dolist (c (cells))
        (let* ((pred (predicted-string c))
               (o (ours (cell-expr-castable c)))
               (s (and saxon (theirs (cell-expr-castable c))))
               (known (member (cell-id c) *known-divergences* :test #'string=))
               (truth (or s pred)))
          (cond
            ((and s (not (equal pred s)))
             (incf spec-wrong) (incf fail)
             (sample (cell-id c) :SPEC-WRONG :predicted pred :saxon s :expr (cell-expr-castable c)))
            ((equal truth o)
             (if known
                 (progn (incf fixed) (incf fail) (sample (cell-id c) :FIXED-DELETE-FROM-LIST))
                 (incf pass)))
            (known (incf pass))
            (t (incf diverged) (incf fail)
               (sample (cell-id c) :DIVERGED :want truth :ours o :expr (cell-expr-castable c))))
          (when (cell-expr-cast-value c)
            (run-value-cell (concatenate 'string (cell-id c) "/value")
                             (cell-expr-cast-value c)))))
      ;; The CODE column. Unconditional -- see *ERROR-CODE-CELLS*:
      ;; these are frozen constants, not Saxon-predicted, precisely so
      ;; the one distinction guard 30 was blind to is checked on every
      ;; gate run rather than only when an oracle happens to be
      ;; installed.
      (dolist (ec *error-code-cells*)
        (let ((got (error-code-of (car ec))))
          (if (eq got (cdr ec))
              (incf pass)
              (progn (incf diverged) (incf fail)
                     (sample (car ec) :WRONG-CODE :want (cdr ec) :ours got))))))
    (when verbose
      (format t "~&~%  ---- cast matrix (~:[PREDICTION ONLY~;Saxon-arbitrated~]) ----~%" saxon)
      (format t "  ~d cells (~d sources x ~d target reps) + ~d error-code cells~%"
              (length (cells)) (length *sources*) (length *target-families*)
              (length *error-code-cells*))
      (format t "  ~d as declared, ~d not (~d spec-wrong, ~d diverged, ~d fixed-but-listed)~%"
              pass fail spec-wrong diverged fixed)
      (dolist (s (reverse samples)) (format t "    ~s~%" s)))
    (values pass fail)))

(defun report ()
  (dolist (c (cells))
    (format t "~&~a~40tpred=~a ours=~a~%" (cell-id c)
            (predicted-string c) (ours (cell-expr-castable c)))))

;;;; compare-matrix.lisp — the comparison operators' truth table.
;;;;
;;;; David's observation (2026-08-24, closing the review of typing-rung
;;;; item 20): "the permutations of parameters possible for
;;;; xpath-value-compare should be enumerable, which would give a
;;;; precise value for requisite complexity." They are, and the
;;;; enumeration is the SPEC'S OWN: XPath 3.1 appendix B.2, the
;;;; operator mapping table, names for every (operand-type-pair,
;;;; operator-class) the F&O function that implements it — or names
;;;; nothing, which is XPTY0004. That table, transcribed as data
;;;; below, IS the requisite variety of xpath-value-compare: every
;;;; behaviour not derivable from it is either a missing arm or an
;;;; arm the spec does not ask for (item 20 deleted four of the
;;;; latter from the as= coercer; this table is the same audit for
;;;; the comparison dispatch itself).
;;;;
;;;; The shape is the naming truth table's, fourth instrument in that
;;;; family: enumerate the space, PREDICT every cell from a written
;;;; transcription of the rules, have Saxon arbitrate the prediction,
;;;; and only then measure the engine. Divergences are DECLARED and
;;;; ratcheted in both directions.
;;;;
;;;; Two comparison KINDS, because the untypedAtomic rules differ and
;;;; conflating them is exactly the defect item 19 found built in:
;;;;   VALUE   (eq/lt …)  §3.7.1: untypedAtomic → xs:string, full stop
;;;;   GENERAL (= / < …)  §3.7.2: untypedAtomic → the OTHER side's type
;;;; and two OP CLASSES, because B.2's rows split there:
;;;;   :eq  (eq, ne / =, !=)     :ord (lt le gt ge / < <= > >=)
;;;; Within a class, comparability is identical across the operators;
;;;; the class representative (eq, lt) stands for its class.

(defpackage #:compare-matrix
  (:use #:cl)
  (:local-nicknames (#:xt #:cl-xml-vocabularies/types))
  (:export #:cells #:check #:report #:requisite-complexity
           #:*known-divergences*))

(in-package #:compare-matrix)

;;; ===================================================================
;;; The families, each with a literal that constructs a value of it
;;; ===================================================================

(defparameter *families*
  '((:numeric      "1"                                   "2")
    ;; hi is "z", not "b": the anyURI representatives' lexical forms
    ;; begin "http://…", and cross-family string↔anyURI order cells
    ;; compare LEXICALLY after promotion — "http://e/a" lt "b" is
    ;; FALSE ('h' > 'b'), which read as two spec-wrong cells until
    ;; the harness's own arbitration column caught its lo/hi
    ;; convention breaking across families.
    (:string       "'a'"                                 "'z'")
    (:anyURI       "xs:anyURI('http://e/a')"             "xs:anyURI('http://e/b')")
    (:boolean      "false()"                             "true()")
    (:date         "xs:date('2020-01-01')"               "xs:date('2021-01-01')")
    (:time         "xs:time('10:00:00')"                 "xs:time('11:00:00')")
    (:dateTime     "xs:dateTime('2020-01-01T10:00:00')"  "xs:dateTime('2021-01-01T10:00:00')")
    (:yearMonthDuration "xs:yearMonthDuration('P1Y')"    "xs:yearMonthDuration('P2Y')")
    (:dayTimeDuration   "xs:dayTimeDuration('P1D')"      "xs:dayTimeDuration('P2D')")
    (:duration     "xs:duration('P1Y1D')"                "xs:duration('P2Y1D')")
    (:gYear        "xs:gYear('2020')"                    "xs:gYear('2021')")
    (:gYearMonth   "xs:gYearMonth('2020-01')"            "xs:gYearMonth('2021-01')")
    (:gMonth       "xs:gMonth('--01')"                   "xs:gMonth('--02')")
    (:gMonthDay    "xs:gMonthDay('--01-01')"             "xs:gMonthDay('--02-01')")
    (:gDay         "xs:gDay('---01')"                    "xs:gDay('---02')")
    (:hexBinary    "xs:hexBinary('00')"                  "xs:hexBinary('FF')")
    (:base64Binary "xs:base64Binary('AA==')"             "xs:base64Binary('/w==')")
    (:QName        "xs:QName('a')"                       "xs:QName('b')")
    (:untypedAtomic nil nil))
  "(FAMILY LO HI) — two literals per family, LO ordered before HI
   where order is defined. untypedAtomic's literals are PER-PARTNER
   (see UNTYPED-LEXICAL): its whole point is that the lexical form is
   read in the partner's space.")

(defun untyped-lexical (partner which)
  "An xs:untypedAtomic literal whose string is WHICH's ('lo/'hi)
   lexical form in PARTNER's space — so a GENERAL comparison's cast
   to the partner type succeeds and the cell measures COMPARABILITY,
   not a chosen-bad lexical form."
  (let ((s (ecase partner
             (:numeric      (if (eq which :lo) "1" "2"))
             (:string       (if (eq which :lo) "a" "z"))
             (:anyURI       (if (eq which :lo) "http://e/a" "http://e/b"))
             (:boolean      (if (eq which :lo) "false" "true"))
             (:date         (if (eq which :lo) "2020-01-01" "2021-01-01"))
             (:time         (if (eq which :lo) "10:00:00" "11:00:00"))
             (:dateTime     (if (eq which :lo) "2020-01-01T10:00:00" "2021-01-01T10:00:00"))
             (:yearMonthDuration (if (eq which :lo) "P1Y" "P2Y"))
             (:dayTimeDuration   (if (eq which :lo) "P1D" "P2D"))
             (:duration     (if (eq which :lo) "P1Y1D" "P2Y1D"))
             (:gYear        (if (eq which :lo) "2020" "2021"))
             (:gYearMonth   (if (eq which :lo) "2020-01" "2021-01"))
             (:gMonth       (if (eq which :lo) "--01" "--02"))
             (:gMonthDay    (if (eq which :lo) "--01-01" "--02-01"))
             (:gDay         (if (eq which :lo) "---01" "---02"))
             (:hexBinary    (if (eq which :lo) "00" "FF"))
             (:base64Binary (if (eq which :lo) "AA==" "/w=="))
             (:QName        (if (eq which :lo) "a" "b"))
             (:untypedAtomic (if (eq which :lo) "a" "b")))))
    (format nil "xs:untypedAtomic('~a')" s)))

;;; ===================================================================
;;; B.2, transcribed
;;; ===================================================================

;;; IMPORTED, not transcribed twice. src/types/compare-table.lisp
;;; holds B.2 as the ENGINE's table (item 24 phase 1); this file used
;;; to carry its own copy, and one transcription or two that drift is
;;; the naming rung's founding lesson. The matrix now measures the
;;; engine against the very table the engine dispatches on — which is
;;; what makes a divergence a DISPATCH bug rather than a disagreement
;;; between two readings of the appendix.

(defun b2-defined-p (op-class fa fb)
  (xt:b2-defined-p op-class fa fb))

(defun untyped-partner-family (kind partner)
  "Delegates to the engine's B2-EFFECTIVE-FAMILY — same reason as
   B2-DEFINED-P above: the untypedAtomic rules are part of B.2's
   requisite variety and belong to the one table."
  (xt:b2-effective-family :untypedAtomic partner kind))

;;; ===================================================================
;;; Cells and prediction
;;; ===================================================================

(defstruct cell id kind op-class fa fb expr predicted
                (operands :distinct))

;;; OPERANDS — :DISTINCT compares a lo value against a hi one;
;;; :EQUAL compares a value against ITSELF. The distinction exists
;;; because le/ge are implemented as (or equal-p less-p), so an
;;; EQUAL pair can short-circuit on the equality arm and never reach
;;; the ordering one. A matrix of distinct pairs alone is BLIND to
;;; that whole class of bug — and it hid a real one: bucket 2 split
;;; the duration lt methods by class but left le/ge answering TRUE
;;; for `xs:duration('P1Y') le xs:duration('P1Y')`, where Saxon-EE
;;; says XPTY0004. Found by the Opus review of bucket 2 (2026-08-24)
;;; by reading the dispatch, NOT by this matrix; these cells are what
;;; make the matrix able to find the next one itself.

(defun family-lexical (family which)
  (let ((row (assoc family *families*)))
    (if (eq family :untypedAtomic)
        (error "untypedAtomic lexicals come from UNTYPED-LEXICAL")
        (ecase which (:lo (second row)) (:hi (third row))))))

(defun effective-family (kind fam partner)
  "FAM as the comparison rules see it against PARTNER."
  (if (eq fam :untypedAtomic) (untyped-partner-family kind partner) fam))

(defun cell-lexicals-equal (fa fb)
  "(values LEX-A LEX-B) denoting the SAME value, or NIL when no such
   pair is constructible for these two families.

   NIL is the important half. Taking the LO literal on both sides is
   only equality-producing WITHIN a family: across families the two
   lo literals are simply two different values, and a cell built that
   way tests ordinary ordering while CLAIMING to test the equality
   short-circuit. The first cut did exactly that and mispredicted
   `xs:anyURI('http://e/a') le 'a'` as true — the instrument's own
   defect, caught by its prediction column disagreeing with a correct
   engine answer, which is the column's whole purpose.

   Constructible equality:
     same family          — the lo literal on both sides
     untypedAtomic vs X   — X's lo lexical, read in X's space
     string vs anyURI     — one token, which promotion makes equal
     duration families    — zero-length, equal across all three
   Everything else: no shared value exists, so no cell."
  (flet ((both (la lb) (values la lb)))
    (cond
      ((eq fa fb)
       (if (eq fa :untypedAtomic)
           (both (untyped-lexical :string :lo) (untyped-lexical :string :lo))
           (both (family-lexical fa :lo) (family-lexical fa :lo))))
      ((eq fa :untypedAtomic) (both (untyped-lexical fb :lo) (family-lexical fb :lo)))
      ((eq fb :untypedAtomic) (both (family-lexical fa :lo) (untyped-lexical fa :lo)))
      ((and (member fa '(:string :anyURI)) (member fb '(:string :anyURI)))
       (both (if (eq fa :string) "'a'" "xs:anyURI('a')")
             (if (eq fb :string) "'a'" "xs:anyURI('a')")))
      ;; The zero-length durations: P0Y, P0D and PT0S are all the same
      ;; value, equal across every duration family — which is what
      ;; makes `xs:yearMonthDuration('P0Y') le xs:dayTimeDuration('P0D')`
      ;; expressible at all, and that cell is the one the bucket-2
      ;; review's engine bug actually hid behind.
      ((and (member fa '(:duration :yearMonthDuration :dayTimeDuration))
            (member fb '(:duration :yearMonthDuration :dayTimeDuration)))
       (flet ((zero (f) (ecase f
                          (:duration "xs:duration('PT0S')")
                          (:yearMonthDuration "xs:yearMonthDuration('P0Y')")
                          (:dayTimeDuration "xs:dayTimeDuration('P0D')"))))
         (both (zero fa) (zero fb))))
      (t nil))))

(defun cell-lexicals (fa fb)
  "(values LEX-A LEX-B) — LO on the A side, HI on the B side, so a
   defined order cell is TRUE for lt and a defined eq cell with
   DISTINCT values is FALSE for eq (identical-value eq cells would
   not distinguish an arm that answers a constant true)."
  (values
   (if (eq fa :untypedAtomic) (untyped-lexical fb :lo) (family-lexical fa :lo))
   (if (eq fb :untypedAtomic) (untyped-lexical fa :hi) (family-lexical fb :hi))))

(defun predict-equal (kind op-class fa fb)
  "The predicted answer for an EQUAL-operand cell. B.2 decides
   comparability exactly as for distinct operands — what changes is
   only the ANSWER when defined: eq is true (same value), and every
   order operator in the :ord class is represented by le, which is
   also true for equal operands. An undefined pair is still :error,
   and that is the case these cells exist to pin."
  (let* ((ea (effective-family kind fa fb))
         (eb (effective-family kind fb fa)))
    (if (b2-defined-p op-class ea eb) "true" :error)))

(defun predict (kind op-class fa fb)
  "The cell's PREDICTED answer: \"true\"/\"false\", or :error.

   Effective families first (the untypedAtomic rules), then B.2.
   A defined :ord cell is lo-vs-hi, so lt is true. A defined :eq
   cell is lo-vs-hi with distinct values, so eq is false — EXCEPT
   the cross-duration pairs, whose two values are unequal anyway
   (P1Y vs P2D...), still false. One special case: numeric-vs-
   boolean under GENERAL with an untypedAtomic operand does not
   arise because effective families are computed per side."
  (let* ((ea (effective-family kind fa fb))
         (eb (effective-family kind fb fa)))
    (if (b2-defined-p op-class ea eb)
        (ecase op-class (:eq "false") (:ord "true"))
        :error)))

(defun cells ()
  (let ((fams (mapcar #'car *families*)) (out '()))
    (dolist (fa fams)
      (dolist (fb fams)
        (dolist (kind '(:value :general))
          (dolist (op-class '(:eq :ord))
            ;; DISTINCT operands: lo vs hi.
            (multiple-value-bind (la lb) (cell-lexicals fa fb)
              (let ((op (ecase kind
                          (:value (ecase op-class (:eq "eq") (:ord "lt")))
                          (:general (ecase op-class (:eq "=") (:ord "<"))))))
                (push (make-cell
                       :id (format nil "~(~a/~a/~a/~a~)" kind op-class fa fb)
                       :kind kind :op-class op-class :fa fa :fb fb
                       :operands :distinct
                       :expr (format nil "~a ~a ~a" la op lb)
                       :predicted (predict kind op-class fa fb))
                      out)))
            ;; EQUAL operands, ORD class only. The operator is le (or
            ;; <=), never lt: `x lt x` is false whether or not the
            ;; pair is ordered, so it cannot distinguish a refusal
            ;; from a legitimate false. le CAN -- it is true when the
            ;; pair is ordered and XPTY0004 when it is not, which is
            ;; exactly the equality-short-circuit trap. The :eq class
            ;; is skipped: an equal-operand eq cell adds nothing the
            ;; distinct one does not already pin.
            (when (eq op-class :ord)
              (multiple-value-bind (la lb) (cell-lexicals-equal fa fb)
                (when la
                (let ((op (if (eq kind :value) "le" "<=")))
                  (push (make-cell
                         :id (format nil "~(~a/ord-eq/~a/~a~)" kind fa fb)
                         :kind kind :op-class op-class :fa fa :fb fb
                         :operands :equal
                         :expr (format nil "~a ~a ~a" la op lb)
                         :predicted (predict-equal kind op-class fa fb))
                        out)))))))))
    (nreverse out)))

(defun requisite-complexity ()
  "The precise requisite-variety numbers for the comparison dispatch:
   (values DEFINED-TYPED-BEHAVIOURS TOTAL-CELLS DEFINED-CELLS).
   DEFINED-TYPED-BEHAVIOURS is |B.2 eq rows| + |B.2 ord rows| + the 2
   untypedAtomic rules — the count of distinct rules a minimal
   conformant dispatch must encode, the number CC is answerable to."
  (let* ((cells (cells))
         (defined (count-if-not (lambda (c) (eq (cell-predicted c) :error)) cells)))
    (values (xt:b2-requisite-variety) (length cells) defined)))

;;; ===================================================================
;;; Measurement — ours and Saxon's
;;; ===================================================================

(defun ours (expr)
  (handler-case
      (let ((v (cl-xml-vocabularies/eval:evaluate-xpath expr)))
        (cond ((eq v :true) "true") ((eq v :false) "false")
              (t (princ-to-string v))))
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

(defun %xml-escape-apos (s)
  "Escape for an XML attribute: apostrophes AND the comparison
   operators' own < > — the matrix's general-comparison exprs carry a
   raw <, which broke Saxon's PARSE of the probe sheet and read back
   as :ERROR on every general/ord cell (the harness's own first
   defect, caught by its spec-wrong column on `1 < 2`)."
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
                       (%xml-escape-apos expr))
               "<r/>")
    (error () :error)))

(defparameter *known-divergences* '()
  "Cell ids where OURS is known not to match the arbitrated answer.
   Same double ratchet as the naming table: an unlisted divergence
   fails, and a listed cell that starts passing fails until its line
   is deleted. POPULATED from compare-matrix-divergences.lisp, a
   GENERATED file (EMIT-DIVERGENCES) — 600-odd lines of ids is data,
   not prose, and hand-maintaining them is how a list drifts.")

(let ((f (merge-pathnames "test/compare-matrix-divergences.lisp"
                          (asdf:system-source-directory :cl-xml-vocabularies))))
  (when (probe-file f) (load f)))

(defun emit-divergences (&key (out (merge-pathnames
                                    "test/compare-matrix-divergences.lisp"
                                    (asdf:system-source-directory :cl-xml-vocabularies))))
  "Regenerate the declared-divergences file from the CURRENT engine
   against the CURRENT predictions. Run it after fixing an engine
   divergence (the double ratchet fails on FIXED cells until their
   lines go) — and READ the diff before committing it: a regeneration
   that ADDS lines is declaring a new divergence, which is the thing
   the ratchet exists to make loud."
  (let ((ids '()))
    (dolist (c (cells))
      (let ((pred (cell-predicted c)) (o (ours (cell-expr c))))
        (unless (equal (if (eq pred :error) :error pred) o)
          (push (cell-id c) ids))))
    (setf ids (nreverse ids))
    (with-open-file (s out :direction :output :if-exists :supersede)
      (format s ";;;; GENERATED by (compare-matrix::emit-divergences) — do not edit ids in by hand.~%")
      (format s ";;;; Adding a line = declaring a new divergence; deleting one = claiming a fix.~%")
      (format s "(in-package #:compare-matrix)~%(setf *known-divergences*~%  '(~{~s~^~%    ~}))~%"
              ids))
    (length ids)))

(defun check (&key verbose (arbitrate t))
  "(values PASS FAIL). SPEC-WRONG (prediction vs Saxon), DIVERGED
   (ours vs truth, unlisted), FIXED (listed but now agreeing)."
  (let ((pass 0) (fail 0) (spec-wrong 0) (diverged 0) (fixed 0)
        (saxon (and arbitrate (saxon-available-p)))
        (samples '()))
    (flet ((sample (&rest r) (when (< (length samples) 12) (push r samples))))
      (dolist (c (cells))
        (let* ((pred (cell-predicted c))
               (pred (if (eq pred :error) :error pred))
               (o (ours (cell-expr c)))
               (s (and saxon (theirs (cell-expr c))))
               (known (member (cell-id c) *known-divergences* :test #'string=))
               (truth (or s pred)))
          (cond
            ((and s (not (equal pred s)))
             (incf spec-wrong) (incf fail)
             (sample (cell-id c) :SPEC-WRONG :predicted pred :saxon s))
            ((equal truth o)
             (if known
                 (progn (incf fixed) (incf fail)
                        (sample (cell-id c) :FIXED-DELETE-FROM-LIST))
                 (incf pass)))
            (known (incf pass))
            (t (incf diverged) (incf fail)
               (sample (cell-id c) :DIVERGED :want truth :ours o))))))
    (when verbose
      (multiple-value-bind (req total defined) (requisite-complexity)
        (format t "~&~%  ---- comparison matrix (~:[PREDICTION ONLY~;Saxon-arbitrated~]) ----~%" saxon)
        (format t "  ~d cells (~d families^2 x 2 kinds x 2 op-classes, plus ~
                   equal-operand ord cells); ~d defined, ~d XPTY0004~%"
                total (length *families*) defined (- total defined))
        (format t "  requisite variety: ~d distinct B.2 rows + untypedAtomic rules~%" req)
        (format t "  ~d as declared, ~d not (~d spec-wrong, ~d diverged, ~d fixed-but-listed)~%"
                pass fail spec-wrong diverged fixed))
      (dolist (s (reverse samples)) (format t "    ~s~%" s)))
    (values pass fail)))

(defun operand-values (c)
  "(values A B) — the two operands of cell C, evaluated. NIL when the
   expression cannot be split (never, for generated cells)."
  (let* ((general (eq (cell-kind c) :general))
         (equalp-cell (eq (cell-operands c) :equal))
         (sep (cond
                (equalp-cell (if general " <= " " le "))
                (general (ecase (cell-op-class c) (:eq " = ") (:ord " < ")))
                (t (ecase (cell-op-class c) (:eq " eq ") (:ord " lt ")))))
         (p (search sep (cell-expr c))))
    (when p
      (values (ignore-errors (cl-xml-vocabularies/eval:evaluate-xpath
                              (subseq (cell-expr c) 0 p)))
              (ignore-errors (cl-xml-vocabularies/eval:evaluate-xpath
                              (subseq (cell-expr c) (+ p (length sep)))))))))

(defun check-leak-coverage (&key verbose)
  "(values COVERED UNCOVERED) — does an equal-operand cell exist,
   with the predicted answer :ERROR, for every pair XT:B2-LEAK says
   MUST be guarded? LE and GE are the only operators with a non-empty
   leak (the composition algebra in src/types/compare-table.lisp), and
   each leaked pair is an obligation in BOTH comparison kinds, so the
   obligation count is 2 operators x 10 pairs x 2 kinds = 40. This
   asks whether the matrix's cell generator actually produces a cell
   for every one of them, rather than covering them by accident the
   way it did before this check existed — the equal-operand cells
   were built to close a bug found by READING code, and this is what
   makes that closure a DERIVED guarantee instead of a lucky one."
  (let ((uncovered '()) (covered 0) (all (cells)) (obligations 0))
    ;; EVERY operator with a non-empty leak, and BOTH comparison
    ;; kinds. The first cut iterated (b2-leak :le) and :value cells
    ;; only, while its docstring claimed le AND ge -- le and ge have
    ;; identical leaks today, so it passed, but nothing DERIVED that
    ;; and a future divergence would have gone unchecked. Caught
    ;; reviewing this build: a check whose scope is narrower than its
    ;; docstring is a check that lies about what it proves.
    ;; The operator list is DERIVED (B2-LEAKY-OPERATORS), not
    ;; enumerated — the Fable review's refinement of the Opus
    ;; review's own widening: '(:le :ge) was correct today for the
    ;; same reason the narrow :le-only check was correct today, and
    ;; would have gone stale the same way.
    (dolist (op (xt:b2-leaky-operators))
      (dolist (pair (xt:b2-leak op))
        (destructuring-bind (fa fb) pair
          (dolist (kind '(:value :general))
            (incf obligations)
            (let ((found (find-if (lambda (c)
                                    (and (eq (cell-operands c) :equal)
                                         (eq (cell-op-class c) :ord)
                                         (eq (cell-kind c) kind)
                                         (or (and (eq (cell-fa c) fa) (eq (cell-fb c) fb))
                                             (and (eq (cell-fa c) fb) (eq (cell-fb c) fa)))))
                                  all)))
              (cond
                ((null found) (push (list op kind pair :no-cell) uncovered))
                ((not (eq (cell-predicted found) :error))
                 (push (list op kind pair :predicted (cell-predicted found)) uncovered))
                (t (incf covered))))))))
    (when (and verbose uncovered)
      (format t "~&  leak-coverage: ~d of ~d B2-LEAK obligations have no confirming cell~%"
              (length uncovered) obligations)
      (dolist (u uncovered) (format t "    ~s~%" u)))
    (values covered (length uncovered))))

(defun check-b2-agreement (&key verbose)
  "(values AGREE DISAGREE) — does the ENGINE's reading of B.2, taken
   from VALUES at runtime (EVAL::B2-COMPARABLE-P), match this
   matrix's, taken from DECLARED FAMILIES? They share the table, but
   they reach it by different routes: the engine classifies a value's
   dynamic type, the matrix knows which family it generated. Phases
   2-6 of item 24 make the dispatch OBEY the table, so a route that
   disagreed would drain the wrong cells — this is the property that
   makes the drain safe, and it is checked every gate rather than
   once (item 24 phase 1, 2026-08-24: 1444/1444 at the outset)."
  (let ((agree 0) (disagree '()))
    (dolist (c (cells))
      (multiple-value-bind (va vb) (operand-values c)
        (let* ((op (ecase (cell-op-class c) (:eq :eq) (:ord :lt)))
               (general (eq (cell-kind c) :general))
               (engine (and (cl-xml-vocabularies/eval::b2-comparable-p op va vb general) t))
               (matrix (and (not (eq (cell-predicted c) :error)) t)))
          (if (eq matrix engine) (incf agree) (push (cell-id c) disagree)))))
    (when (and verbose disagree)
      (format t "~&  b2-agreement: ~d cells where the engine and the matrix read B.2 differently~%"
              (length disagree))
      (dolist (d (subseq (reverse disagree) 0 (min 10 (length disagree))))
        (format t "    ~a~%" d)))
    (values agree (length disagree))))

(defun report ()
  (dolist (c (cells))
    (format t "~&~a~40tpred=~a ours=~a~%" (cell-id c) (cell-predicted c) (ours (cell-expr c)))))

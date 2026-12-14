;;;; rdf-compare-matrix.lisp — the SPARQL comparison operators' truth
;;;; table, checked against src/sparql/dispatch/rdf-compare-table.lisp.
;;;;
;;;; declared-domain-tables item 1 (design_declared_domain_tables.md,
;;;; 2026-08-24). Same shape as test/compare-matrix.lisp (guard 29)
;;;; and test/cast-matrix.lisp (guard 30): PREDICT every cell from an
;;;; independent transcription of the spec, then CHECK the prediction
;;;; against the real engine entry points.
;;;;
;;;; NO LIVE ORACLE (see rdf-compare-table.lisp's header for why) —
;;;; this is an ENGINE-VS-TABLE AGREEMENT check, the same kind guard
;;;; 29's CHECK-B2-AGREEMENT runs, not a Saxon-style arbitration. Its
;;;; falsification target is therefore the CONSULTATION (does
;;;; %RDF-COMPARE actually reach the row RDF-DECLARED-VERDICT says it
;;;; should?), not spec-correctness of the table itself — exactly the
;;;; distinction guard 29/30's docstrings insist on, because a
;;;; falsification that breaks the shared source of truth moves both
;;;; sides together and cannot fail.
;;;;
;;;; Cells cover every row in +RDF-COMPARE-ROWS+ at least once, in two
;;;; groups: RAW cells, whose operands are written as they appear in
;;;; the AST / graph, and ATOMIZED cells, whose operands are put
;;;; through ATOMIZE-FOR-XPATH first — the shape a bound variable
;;;; actually presents. The atomized set is what caught the
;;;; xpath-decimal gap: the raw-literal cell for :NUMERIC was always
;;;; green (both sides stay rdf:literal structs and hit the
;;;; opaque-same-dt row under :rdfterm) — only the atomized cell
;;;; exercises the shape the bug lived in.
;;;;
;;;; :BOOLEAN and :BOOLEAN-MIXED are reachable from EITHER group as of
;;;; the @grammar/SPARQL-term-shadow fix (2026-08-24): %RDF-COMPARE's
;;;; own internal pre-coercion now recognises a raw xsd:boolean
;;;; literal too, not only ATOMIZE-FOR-XPATH's pre-atomized keyword —
;;;; needed because that fix made EQ/NE (term-aware builtins) receive
;;;; the raw literal for a real shadowed variable, and before this a
;;;; raw boolean had no dedicated shape at all (:OPAQUE-LITERAL,
;;;; comparing "0"/"false" — the same VALUE, different lex — as
;;;; UNEQUAL; found via the W3C data-r2/expr-equals eq-bool case).
;;;;
;;;; The RAW/ATOMIZED split is NOT a claim about which entry points
;;;; are reachable — every cell checks all four (see BUILD-CELL). It
;;;; also does not mean atomized values are unreachable at
;;;; RDFTERM-EQUAL-P: f5de599 assumed exactly that (sameTerm's `!term`
;;;; shadow args are "never atomized") and the Opus review measured it
;;;; false for a bare variable reference — the shadow rewrite was
;;;; inert (SHADOW-ARG-IF-VARIABLE guarded on a string where PARSE-
;;;; XPATH emits a symbol; now fixed) — and it is STILL true today for
;;;; a non-variable argument: `sameTerm(xsd:integer(?x), ?y)` hands
;;;; RDFTERM-EQUAL-P whatever the cast returns, which is atomized, and
;;;; no shadow rewrite applies to a function call's result. Both
;;;; groups are real, reachable shapes; neither is a coverage nicety.

(defpackage #:rdf-compare-matrix
  (:use #:cl)
  (:local-nicknames (#:sparql #:cl-xml-vocabularies/sparql)
                     (#:rdf   #:cl-xml-vocabularies/rdf)
                     (#:xnum  #:cl-xml-vocabularies/xnum))
  (:export #:cells #:check #:report #:requisite-complexity
           #:check-coverage))

(in-package #:rdf-compare-matrix)

;;; ===================================================================
;;; Term builders
;;; ===================================================================

(defun xsd (suffix) (concatenate 'string rdf:+xsd-namespace+ suffix))

(defun typed (lex dt-suffix) (rdf:typed-literal lex (xsd dt-suffix)))
(defun plain (s) (rdf:plain-literal s))
(defun lang (s tag) (rdf:lang-literal s tag))
(defun bnode (label) (rdf:make-blank-node :label label))
(defun atomized (raw-literal) (sparql:atomize-for-xpath raw-literal))

;;; ===================================================================
;;; Cells
;;; ===================================================================
;;;
;;; Each cell: (ID A B). Both DISTINCT-value and EQUAL-value pairs are
;;; included per row where the distinction matters (equal-operand
;;; coverage is what compare-matrix's own review of item 24 bucket 2
;;; found necessary — a matrix built only from distinct values cannot
;;; see an equality-branch bug).

;;; One shared object, used by the :IDENTITY cells below. It must be a
;;; value %RDF-COMPARE recognises in NO other arm, or the identity
;;; short-circuit is indistinguishable from the row that would have
;;; answered anyway: an XNUM:XPATH-DECIMAL in :rdfterm mode is exactly
;;; that (NUMBERP is false for a struct, and no literal/bnode/IRI arm
;;; matches), and it is the shape f5de599's table classified :NUMBER
;;; and then crashed CL:= on.
(defparameter *shared-decimal* (xnum:make-xpath-decimal 5))

(defparameter *raw-cells*
  (list
   ;; :numeric — in :value mode %RDF-COMPARE's OWN pre-coercion turns
   ;; these into bare CL numbers, so they DO hit the numeric hot path
   ;; for value/order; only :rdfterm mode skips it and lands them on
   ;; opaque-same-dt.
   (list :numeric-distinct (typed "5" "integer") (typed "7" "integer"))
   (list :numeric-equal    (typed "5" "integer") (typed "5" "integer"))
   (list :numeric-mixed    (typed "5" "integer") (plain "5"))
   ;; :numeric-nan / non-finite regression pins (task_b2e04911). Raw
   ;; literals now pre-coerce non-finite xsd:double/xsd:float lexical
   ;; forms too, under :value mode — same reasoning as :numeric above,
   ;; :rdfterm stays opaque-same-dt (same lex → :EQUAL, since sameTerm
   ;; is structural and two "NaN"^^xsd:double terms ARE the same term).
   (list :numeric-nan-equal    (typed "NaN" "double") (typed "NaN" "double"))
   (list :numeric-nan-vs-finite (typed "NaN" "double") (typed "5" "double"))
   ;; ── Review of the NaN/INF + RCE commits (2026-08-24) ────────────
   ;;
   ;; Non-canonical non-finite spellings. XSD 1.1 §3.3.5's lexical
   ;; space for xsd:double is exactly INF / +INF / -INF / NaN;
   ;; XNUM:PARSE-XNUM additionally takes the Java-style "Infinity",
   ;; and the security sweep's swap from READ-FROM-STRING to bare
   ;; PARSE-XNUM inherited that leniency at ~10 sites at once
   ;; (READ-FROM-STRING could read NO non-finite spelling, so the old
   ;; code was accidentally strict). "Infinity" must NOT parse as a
   ;; double, so these two literals are two distinct OPAQUE literals
   ;; differing in lex → :INCOMP, not :EQUAL.
   (list :nonfinite-noncanonical-vs-canonical (typed "Infinity" "double") (typed "INF" "double"))
   (list :nonfinite-noncanonical-self (typed "Infinity" "double") (typed "Infinity" "double"))
   ;; +INF is canonical in XSD 1.1 (added there; 1.0 had only INF),
   ;; so this pair DOES compare equal — the narrowing must not
   ;; overshoot into rejecting a spelling the spec added.
   (list :nonfinite-plus-inf-canonical (typed "+INF" "double") (typed "INF" "double"))
   (list :numeric-inf-equal    (typed "INF" "double") (typed "INF" "double"))
   (list :numeric-inf-vs-ninf  (typed "INF" "double") (typed "-INF" "double"))
   (list :numeric-inf-vs-finite (typed "INF" "double") (typed "5" "double"))
   (list :numeric-float-nan-equal (typed "NaN" "float") (typed "NaN" "float"))
   ;; :boolean — a raw literal now pre-coerces to :bool under :value
   ;; mode (2026-08-24 boolean fix) but stays :opaque-literal under
   ;; :rdfterm (sameTerm is structural; "1"^^boolean and "true"^^boolean
   ;; are different TERMS even though they denote the same value).
   (list :boolean-distinct (typed "true" "boolean") (typed "false" "boolean"))
   (list :boolean-equal    (typed "true" "boolean") (typed "true" "boolean"))
   ;; The regression pin for the boolean fix itself: DIFFERENT lexical
   ;; forms ("0" / "false") denoting the SAME value. Before the fix
   ;; these were :opaque-same-dt with different lex → :INCOMP; W3C
   ;; data-r2/expr-equals' eq-bool needs this pair (and its "1"/"true"
   ;; sibling) to compare :EQUAL under :value mode. :rdfterm mode still
   ;; answers :INCOMP (different datatype IRI lex, no dedicated arm) —
   ;; correct, since sameTerm must NOT conflate them.
   (list :boolean-value-different-lex (typed "0" "boolean") (typed "false" "boolean"))
   ;; A raw boolean vs. a non-boolean literal: :BOOLEAN-MIXED under
   ;; :value mode (bool vs string-literal), :LITERAL-MIXED under
   ;; :rdfterm (opaque-literal vs string-literal — no arm treats them
   ;; as comparable kinds at all). One cell, two different declared
   ;; rows depending on mode — RDF-DECLARED-VERDICT tracks both (see
   ;; ROW-ID vs RDFTERM-ROW-ID in BUILD-CELL).
   (list :literal-mixed-bool-string (typed "true" "boolean") (plain "true"))
   (list :datetime-distinct (typed "2024-01-01T00:00:00Z" "dateTime")
                             (typed "2024-06-01T00:00:00Z" "dateTime"))
   (list :datetime-equal    (typed "2024-01-01T00:00:00Z" "dateTime")
                             (typed "2024-01-01T00:00:00Z" "dateTime"))
   (list :date-distinct (typed "2024-01-01" "date") (typed "2024-06-01" "date"))
   (list :date-equal    (typed "2024-01-01" "date") (typed "2024-01-01" "date"))
   (list :time-distinct (typed "01:00:00" "time") (typed "06:00:00" "time"))
   (list :time-equal    (typed "01:00:00" "time") (typed "01:00:00" "time"))
   (list :date-cross (typed "2024-01-01T00:00:00Z" "dateTime") (typed "2024-01-01" "date"))
   (list :date-cross-vs-other (typed "2024-01-01" "date") (plain "abc"))
   (list :iri-distinct "http://example/a" "http://example/b")
   (list :iri-equal    "http://example/a" "http://example/a")
   (list :lang-same-distinct (lang "abc" "en") (lang "xyz" "en"))
   (list :lang-same-equal    (lang "abc" "en") (lang "abc" "EN"))  ; BCP-47 ci
   (list :lang-diff (lang "abc" "en") (lang "abc" "fr"))
   (list :lang-one-side (lang "abc" "en") (plain "abc"))
   (list :string-mixed-distinct (plain "abc") "xyz")
   (list :string-mixed-equal    (plain "abc") "abc")
   (list :string-pair-distinct (plain "abc") (typed "xyz" "string"))
   (list :string-pair-equal    (plain "abc") (typed "abc" "string"))
   (list :opaque-same-dt-equal    (typed "AB" "hexBinary") (typed "AB" "hexBinary"))
   (list :opaque-same-dt-distinct (typed "AB" "hexBinary") (typed "CD" "hexBinary"))
   (list :opaque-diff-dt (typed "AB" "hexBinary") (typed "1" "custom-dt"))
   (list :literal-mixed (lang "abc" "en") (typed "AB" "hexBinary"))
   (list :bnode-distinct (bnode "b1") (bnode "b2"))
   (list :bnode-equal    (bnode "b1") (bnode "b1"))
   (list :cross-kind-literal-iri (plain "abc") "http://example/abc")
   (list :cross-kind-literal-bnode (plain "abc") (bnode "b1"))
   (list :cross-kind-bnode-iri (bnode "b1") "http://example/b1")
   (list :cross-kind-opaque-iri (typed "AB" "hexBinary") "http://example/AB")
   (list :fallback-unbound nil (typed "5" "integer"))
   ;; ── Opus review of f5de599 — three regression pins ──────────────
   ;;
   ;; KIND-RANK. Same row (:numeric-mixed → :incomp) as the cell above
   ;; it, but chosen so the ORDER-BY fallback actually discriminates:
   ;; %KIND-RANK ranks both operands 3 (both raw literals) and breaks
   ;; the tie on PRINC-TO-STRING, which puts `"5"^^<…integer>` BEFORE
   ;; `"zzz"` — while a :value-mode classification ranks the coerced
   ;; left operand 4 and answers the opposite. The pre-fix instrument
   ;; predicted +1 here against the engine's -1; :NUMERIC-MIXED with
   ;; `(plain "5")` could not see it because the print forms happen to
   ;; order the same way the wrong ranks do.
   (list :numeric-mixed-order (typed "5" "integer") (plain "zzz"))
   ;; :IDENTITY, and the crash pin. Same object twice: :value mode
   ;; pre-coerces both to the rational 5 and lands on :NUMERIC, while
   ;; :rdfterm mode has no arm for the struct and reaches
   ;; %RDF-COMPARE's `(eq a b)` short-circuit — the row f5de599 never
   ;; declared. RDF-DECLARED-VERDICT used to signal TYPE-ERROR here.
   (list :identity-shared-decimal *shared-decimal* *shared-decimal*)
   ;; The same shape WITHOUT identity: two separately-constructed
   ;; equal decimals. :value mode still says :EQUAL (both coerce to 5),
   ;; :rdfterm mode falls to the catch-all and sameTerm answers NIL.
   ;; This is the pair a real `sameTerm(?x, ?y)` over two xsd:decimal
   ;; bindings actually produces — see BUILD-CELL's docstring.
   (list :decimal-pair-no-identity
         (xnum:make-xpath-decimal 5) (xnum:make-xpath-decimal 5))
   ;; The pre-coercion's NIL-vs-fallback pin. PARSE-DATE answers NIL
   ;; for "2024-13-45" WITHOUT signalling (PARSE-DATETIME and
   ;; PARSE-TIME-VALUE signal instead), and %RDF-COMPARE runs
   ;; DATE-FAMILY-LITERAL->STRUCT's result through `(or … a)` so the
   ;; literal survives and compares as an opaque one. f5de599's
   ;; independent re-derivation returned the NIL, classifying the term
   ;; :UNBOUND and predicting :INCOMP against the engine's :EQUAL /
   ;; :LESS. Two cells: same lex (engine :EQUAL) and against a
   ;; well-formed date (engine :LESS via the date-cross arm).
   (list :illformed-date-same-lex (typed "2024-13-45" "date") (typed "2024-13-45" "date"))
   (list :illformed-date-vs-good  (typed "2024-13-45" "date") (typed "2024-01-01" "date"))))

(defparameter *atomized-cells*
  (list
   ;; The decimal cell is the regression pin for the bug this build
   ;; found and fixed — an integer-valued lexical form is what
   ;; triggered XNUM:XPATH-DECIMAL over a bare CL number.
   (list :numeric-decimal-equal    (typed "5" "decimal") (typed "5" "decimal"))
   (list :numeric-decimal-distinct (typed "5" "decimal") (typed "7" "decimal"))
   (list :numeric-int-equal    (typed "5" "integer") (typed "5" "integer"))
   (list :numeric-int-distinct (typed "5" "integer") (typed "7" "integer"))
   (list :numeric-double-equal (typed "5.0" "double") (typed "5.0" "double"))
   ;; The regression pin ATOMIZE-FOR-XPATH's own bug lived in: a
   ;; variable BOUND to a non-finite double, atomized via the real
   ;; ATOMIZE-FOR-XPATH path (not %RDF-COMPARE's internal pre-coercion,
   ;; which the raw cells above exercise).
   (list :numeric-nan-equal-atomized (typed "NaN" "double") (typed "NaN" "double"))
   (list :numeric-inf-equal-atomized (typed "INF" "double") (typed "INF" "double"))
   (list :numeric-inf-vs-ninf-atomized (typed "INF" "double") (typed "-INF" "double"))
   (list :boolean-equal    (typed "true" "boolean") (typed "true" "boolean"))
   (list :boolean-distinct (typed "true" "boolean") (typed "false" "boolean"))
   ;; :BOOLEAN-MIXED via the atomized shape too — kept alongside the
   ;; raw :literal-mixed-bool-string cell above (which now also hits
   ;; this row under :value mode, since the boolean fix) so both the
   ;; ATOMIZE-FOR-XPATH path and %RDF-COMPARE's own internal
   ;; pre-coercion are independently exercised.
   (list :boolean-mixed (typed "true" "boolean") (plain "abc"))
   (list :datetime-equal    (typed "2024-01-01T00:00:00Z" "dateTime")
                             (typed "2024-01-01T00:00:00Z" "dateTime"))
   (list :datetime-distinct (typed "2024-01-01T00:00:00Z" "dateTime")
                             (typed "2024-06-01T00:00:00Z" "dateTime"))
   (list :date-equal    (typed "2024-01-01" "date") (typed "2024-01-01" "date"))
   (list :date-distinct (typed "2024-01-01" "date") (typed "2024-06-01" "date"))))

;;; ===================================================================
;;; Prediction
;;; ===================================================================

(defun kind-rank (term)
  "Mirrors equality.lisp's private %KIND-RANK (unbound < bnode < IRI
   < literal < other), rebuilt from the exported RDF-TERM-SHAPE
   rather than reached into directly — the fallback ranking is a
   simple, separately-obvious rule, not part of the CC-102 dispatch
   this table audits.

   :MODE :RDFTERM is load-bearing, not a default-avoidance tic.
   SPARQL-ORDER-COMPARE hands %CROSS-KIND-ORDER the ORIGINAL a / b,
   not the pre-coerced ones — %RDF-COMPARE's `setf a` is on its own
   lexical binding — so %KIND-RANK ranks a raw `\"5\"^^xsd:integer`
   literal as a LITERAL (3). Classifying in :value mode instead
   pre-coerces it to a CL number and ranks it 4, and the two answers
   differ on every INCOMP pair with one numeric-typed-literal operand.
   f5de599 shipped the :value-mode spelling; its :NUMERIC-MIXED cell
   passed only because the two operands' PRINT representations happen
   to order the same way the wrong ranks do. Swap that cell's `(plain
   \"5\")` for `(plain \"zzz\")` and the pre-fix instrument predicted
   +1 where the engine answered -1. (Opus review of f5de599.)"
  (case (sparql:rdf-term-shape term :mode :rdfterm)
    (:unbound 0)
    (:bnode 1)
    (:iri 2)
    ((:lang-literal :string-literal :opaque-literal) 3)
    (t 4)))

(defun predict-cross-kind-order (a b)
  (let ((ra (kind-rank a)) (rb (kind-rank b)))
    (cond ((< ra rb) :less)
          ((> ra rb) :greater)
          (t (let ((sa (princ-to-string a)) (sb (princ-to-string b)))
               (cond ((string= sa sb) :equal) ((string< sa sb) :less) (t :greater)))))))

(defun predict-literal-pair-order (a b row)
  "The fixed order for a pair in one of the declared rows whose :LESS is
   `not equal', not an order (:lang-one-side, :lang-diff, :date-cross),
   SPARQL 1.1 Query, section 15.1 leaving it undefined (internal record of 2026-11-30, decision
   1083): an untagged literal, then a tagged one, then a date-family value
   (date, dateTime, time, by that name ignoring case); two tags by their
   string ignoring case. Read from the declared row and RDF-TERM-SHAPE, not
   from the engine's classes. NIL for any other row."
  (flet ((class-of-shape (shape)
           (case shape
             ((:datetime :date :time) 2)
             (:lang-literal 1)
             (t 0)))
         (type-name (shape)
           (case shape (:datetime "dateTime") (:date "date") (:time "time"))))
    (let* ((sa (sparql:rdf-term-shape a)) (sb (sparql:rdf-term-shape b))
           (ca (class-of-shape sa)) (cb (class-of-shape sb)))
      (case row
        ((:lang-one-side :date-cross)
         (cond ((< ca cb) :less)
               ((> ca cb) :greater)
               ((string-lessp (type-name sa) (type-name sb)) :less)
               (t :greater)))
        (:lang-diff
         (if (string-lessp (rdf:literal-language a) (rdf:literal-language b))
             :less
             :greater))))))

(defun predict-order (a b)
  "SPARQL 1.1 Query, section 15.1's kinds first (unbound, blank nodes,
   IRIs, RDF literals: KIND-RANK with a literal and any other value as one
   rank), then, for a pair of one kind, the declared verdict, falling back
   to the cross-kind rank+lex rule on INCOMP exactly as
   SPARQL-ORDER-COMPARE does. Before internal record of 2026-11-29 (decision of 2026-10-06) it read the
   declared verdict first, so its :cross-kind cells predicted the
   verdict's `not equal' :LESS as an order, as the engine answered. Within
   one kind, a pair in a row whose :LESS is `not equal' takes
   PREDICT-LITERAL-PAIR-ORDER's fixed order (internal record of 2026-11-30, decision of 2026-11-29);
   before, its :lang-one-side, :literal-mixed and two :date-cross cells
   predicted that :LESS too."
  (let ((ra (min (kind-rank a) 3)) (rb (min (kind-rank b) 3)))
    (cond ((< ra rb) :less)
          ((> ra rb) :greater)
          (t (multiple-value-bind (v row) (sparql:rdf-declared-verdict a b)
               (or (predict-literal-pair-order a b row)
                   (if (eq v :incomp) (predict-cross-kind-order a b) v)))))))

;;; ===================================================================
;;; Cell record + check
;;; ===================================================================

(defstruct cell id kind a b row-id rdfterm-row-id
  declared rdfterm-expect value-expect order-expect
  rdfterm-actual value-actual order-actual)

(defun build-cell (id kind a b)
  "Every cell checks all four entry points. KIND records only whether
   the operands were passed through ATOMIZE-FOR-XPATH (:ATOMIZED) or
   used as written (:RAW) — it no longer gates which entry points run.

   f5de599 excluded :ATOMIZED cells from RDFTERM-EQUAL-P, on the
   stated ground that `an already-atomized value never reaches
   RDFTERM-EQUAL-P in real evaluation (its `!term` shadow args are
   never atomized)`. The Opus review measured that against a real
   parsed query and it is false: SHADOW-ARG-IF-VARIABLE
   (src/sparql/parser/main.lisp) guards on `(stringp (second arg))`
   while PARSE-XPATH emits `(:variable SYMBOL)`, so the term-shadow
   rewrite never fires and `sameTerm(?x, ?y)` reaches RDFTERM-EQUAL-P
   with the ATOMIZED bindings — an XNUM:XPATH-DECIMAL for an
   xsd:decimal, which is precisely the shape the exclusion assumed
   unreachable. The exclusion was a coverage gap, not a scoping
   decision; it is removed."
  (multiple-value-bind (declared row-id) (sparql:rdf-declared-verdict a b)
    (multiple-value-bind (declared-rdfterm rdfterm-row-id)
        (sparql:rdf-declared-verdict a b :mode :rdfterm)
      (let ((order (predict-order a b)))
        (make-cell
         :id id :kind kind :a a :b b :declared declared :row-id row-id
         :rdfterm-row-id rdfterm-row-id
         :rdfterm-expect (eq declared-rdfterm :equal)
         ;; :UNORDERED (two NaNs) is deliberately spelled out in both
         ;; columns rather than left to CASE's NIL fallthrough: the
         ;; value column happens to want NIL, so an implicit fall
         ;; would be RIGHT BY ACCIDENT and would stop being right the
         ;; moment the verdict's meaning shifted. The order column
         ;; genuinely differs — 0, a tie, not NIL.
         :value-expect (case declared
                         (:equal t)
                         ((:less :greater :unordered) nil)
                         (:incomp :error))
         :order-expect (case order
                         (:equal 0)
                         (:unordered 0)
                         (:less -1)
                         (:greater 1))
         :rdfterm-actual (sparql:rdfterm-equal-p a b)
         :value-actual (handler-case (sparql:sparql-value-equal a b)
                         (sparql:sparql-type-error () :error)
                         (error (e) (list :unexpected-error (type-of e))))
         :order-actual (sparql:sparql-order-compare a b))))))

(defun cells ()
  (append
   (loop for (id a b) in *raw-cells*
         collect (build-cell id :raw a b))
   (loop for (id a b) in *atomized-cells*
         collect (build-cell id :atomized (atomized a) (atomized b)))))

(defun cell-agree-p (c)
  (and (eq (cell-rdfterm-expect c) (cell-rdfterm-actual c))
       (equal (cell-value-expect c) (cell-value-actual c))
       (eql (cell-order-expect c) (cell-order-actual c))))

(defun check (&key (verbose nil))
  "(values PASS FAIL) — cells where engine and declared table agree
   on all three entry points vs. cells where they don't."
  (let ((cs (cells)) (pass 0) (fail 0))
    (dolist (c cs)
      (if (cell-agree-p c)
          (incf pass)
          (progn
            (incf fail)
            (when verbose
              (format t "DISAGREE ~A (~A): declared=~A rdfterm ~A/~A value ~A/~A order ~A/~A~%"
                      (cell-id c) (cell-kind c) (cell-declared c)
                      (cell-rdfterm-expect c) (cell-rdfterm-actual c)
                      (cell-value-expect c) (cell-value-actual c)
                      (cell-order-expect c) (cell-order-actual c))))))
    (values pass fail)))

(defun requisite-complexity ()
  (sparql:rdf-requisite-variety))

(defun check-coverage (&key (verbose nil))
  "(values COVERED MISSING) — every row in +RDF-COMPARE-ROWS+ that at
   least one cell actually exercises vs. the row-ids that don't. A
   table row nothing in the matrix hits is uncounted requisite
   variety — declared but never checked, the same coverage gap guard
   29's CHECK-LEAK-COVERAGE exists to catch for B.2."
  (let* ((all (mapcar #'first sparql:+rdf-compare-rows+))
         (cs (cells))
         (hit (remove-duplicates
               (append (mapcar #'cell-row-id cs)
                       (remove nil (mapcar #'cell-rdfterm-row-id cs)))))
         (missing (set-difference all hit)))
    (when (and verbose missing)
      (format t "UNCOVERED ROWS: ~S~%" missing))
    (values (length hit) missing)))

(defun report ()
  (multiple-value-bind (pass fail) (check :verbose t)
    (format t "~%rdf-compare-matrix: ~D pass / ~D fail (of ~D), requisite variety ~D~%"
            pass fail (+ pass fail) (requisite-complexity))))

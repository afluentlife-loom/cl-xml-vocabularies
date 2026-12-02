;;;; xquery-tests.lisp — s-xquery evaluator regression suite.
;;;;
;;;; Why this file exists
;;;; ───────────────────────────────────────────────────────────────────
;;;; The XQuery v0.1–v0.4 arc (2026-05-08) was verified by smoke tests
;;;; that lived only in the build session. Nothing persisted, nothing
;;;; ran in the gate, and `src/xquery` was consequently the only major
;;;; language surface in the engine outside `verify-everything`. Three
;;;; months of XPath/XSLT churn (tuple-stream, streaming, backward-
;;;; compat, conversion-rule tables) went past with nothing watching
;;;; it. It happened to survive; that was luck, not verification.
;;;;
;;;; This suite reconstructs that coverage as a standing gate. It is
;;;; deliberately written against the PUBLIC AST-construction helpers
;;;; (xq:flwor, xq:for-clause, …) rather than raw s-expressions, so it
;;;; doubles as the executable documentation of that API — and so a
;;;; future string-syntax parser can be differentiated against it.
;;;;
;;;; Expression operands are produced by PARSE:PARSE-XPATH rather than
;;;; hand-built IR. That is a discipline lifted from the v0.1 arc's
;;;; first false-start: hand-rolling `(:range 1 10)` for `1 to 10` cost
;;;; a debugging cycle because the real IR is `(:TO (:NUMBER 1) …)`.
;;;; Parsing the XPath is how the test states what it means without
;;;; asserting the IR shape it does not care about.

(in-package #:cl-xml-vocabularies/test)

;;; ===================================================================
;;; Helpers
;;; ===================================================================

(defun xqx (expr)
  "Parse EXPR as XPath, yielding IR usable as an s-xquery operand.
   Every s-xquery expression slot takes XPath IR — that is the whole
   point of the s-xquery design (see src/xquery/package.lisp)."
  (parse:parse-xpath expr))

(defun xq-eval (form)
  "Evaluate s-xquery FORM, returning the result sequence."
  (xq:eval-s-xquery form))

(defun node->xml (node)
  "Serialize a constructor-result node to XML text for comparison.

   Constructor results are nodes, and comparing nodes by identity or
   by print-form tells us nothing useful about whether the
   constructor built the right tree. The serialized form is the
   observable the spec actually talks about.

   ▶ Two substrates now, and the helper has to know it. The document
   constructor moved to PIECE documents on 2026-08-18 (XDM's document
   model, which cxml-stp's could not hold), so a result may be a
   piece-node or an STP node depending on which constructor made it.
   This suite crashed outright on the change — `stp:serialize` has no
   applicable method for a piece-node — and it crashed for the right
   reason: the helper named the SUBSTRATE where it meant the
   OBSERVABLE. Dispatching here keeps every existing expected-string
   intact, which is the evidence that only the representation moved."
  ;; Any node, through the engine's own serialiser: a non-document node
  ;; is copied into a fresh piece document under nav:*sink* and
  ;; serialised from there. The STP branch this had until 2026-08-19
  ;; became unreachable when the last STP-producing constructor moved.
  (let ((doc (if (eq :document (nav:node-type node))
                 node
                 (let ((b (nav:make-piece-builder)))
                   (let ((nav:*sink* b)) (nav:sink-copy node))
                   (nav:piece-builder-root b)))))
    (sb-ext:octets-to-string
     (nav:piece-to-xml-octets doc :omit-xml-declaration t)
     :external-format :utf-8)))

(defun xq-eval->xml (form)
  "Evaluate FORM and serialize its single-node result."
  (let ((result (xq-eval form)))
    (node->xml (if (listp result) (first result) result))))

;;; ===================================================================
;;; Declared gaps
;;; ===================================================================

(defvar *xquery-pending* 0
  "Count of DECLARED gaps skipped in the last run — behaviours known
   to be unimplemented, asserted as still-unimplemented so the gate
   stays green while the gap stays visible and counted.")

(defun pending (name reason thunk)
  "Assert that THUNK still signals — i.e. the declared gap REASON is
   still open — and count it as a skip rather than a pass or a fail.

   The asymmetry is deliberate and self-retiring: if THUNK ever
   SUCCEEDS, the gap has closed and this is recorded as a FAILURE,
   because a pending marker that outlives its defect is how a suite
   starts lying about its own coverage. When that fires, promote the
   case to a real CHECK — don't delete the marker."
  (incf *xquery-pending*)
  (handler-case
      (let ((value (funcall thunk)))
        (incf *fail-count*)
        (%record-failure :name name
                         :expected :still-broken
                         :actual value)
        (format t "  !  ~A~%     PENDING GAP HAS CLOSED — promote to a check~%     reason was: ~A~%     now returns: ~S~%"
                name reason value))
    (error ()
      (format t "  -  ~A  [pending: ~A]~%" name reason))))

;;; ===================================================================
;;; v0.1 — FLWOR core
;;; ===================================================================

(defun test-xquery-flwor ()
  (format t "~%--- XQuery: FLWOR (v0.1) ---~%")

  (check "flwor: for/return"
         '(10 20 30)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(10,20,30)"))
                            (xq:return-clause (xqx "$i")))))

  (check "flwor: for/where/return"
         '(10 30 50)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "1 to 5"))
                            (xq:where-clause (xqx "$i mod 2 = 1"))
                            (xq:return-clause (xqx "$i * 10")))))

  (check "flwor: let binds once per tuple (no expansion)"
         '(11 12 13)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "1 to 3"))
                            (xq:let-clause "base" (xqx "10"))
                            (xq:return-clause (xqx "$base + $i")))))

  ;; Two for-clauses are a cartesian product, in document-of-clauses
  ;; order — the outer clause varies slowest.
  (check "flwor: two for-clauses cartesian"
         '("a1" "a2" "b1" "b2")
         (xq-eval (xq:flwor (xq:for-clause "x" (xqx "('a','b')"))
                            (xq:for-clause "y" (xqx "(1,2)"))
                            (xq:return-clause (xqx "concat($x,$y)")))))

  (check "flwor: for ... at $p positional binding"
         '("1a" "2b")
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "('a','b')") :at "p")
                            (xq:return-clause (xqx "concat($p,$i)")))))

  (check "flwor: order by ascending (default)"
         '(1 2 3)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(3,1,2)"))
                            (xq:order-by-clause (xqx "$i"))
                            (xq:return-clause (xqx "$i")))))

  (check "flwor: order by descending"
         '(3 2 1)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(3,1,2)"))
                            (xq:order-by-clause (list (xqx "$i") :desc))
                            (xq:return-clause (xqx "$i")))))

  ;; A where BEFORE the second for filters before that for runs —
  ;; FLWOR clause order is semantic, not cosmetic.
  (check "flwor: where between two for-clauses filters early"
         '("b1" "b2")
         (xq-eval (xq:flwor (xq:for-clause "x" (xqx "('a','b')"))
                            (xq:where-clause (xqx "$x = 'b'"))
                            (xq:for-clause "y" (xqx "(1,2)"))
                            (xq:return-clause (xqx "concat($x,$y)")))))

  (check "flwor: empty input yields empty sequence"
         'nil
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "()"))
                            (xq:return-clause (xqx "$i"))))))

;;; ===================================================================
;;; order by … empty greatest | least  (XQuery 3.1 §3.12.8, §2.1.1)
;;; ===================================================================
;;;
;;; THE CONTRACT THAT HAD NO TEST. `xq:order-by-clause`'s docstring has
;;; documented `[:empty :greatest|:least]` since the file was written.
;;; Nothing honoured it: the XQueryX translator never emitted :empty,
;;; PARSE-ORDER-SPEC never matched it, and ORDER-LESS-P hardcoded
;;; `NIL is least', so `order by $x empty greatest` sorted empties least
;;; — the opposite of the request, silently. This section is what makes
;;; the docstring a contract rather than a claim.
;;;
;;; Expected results are the QT3 corpus's, not invented: prod/
;;; EmptyOrderDecl arbitrates the module declaration (its twins were
;;; checked against their source queries and are not poisoned) and
;;; prod/OrderByClause's K2-OrderbyExprWithout-46..49 arbitrate the
;;; per-clause modifier.

(defun order-key-tuples ()
  "`for $i in (1,2,3) order by (if ($i = 2) then () else $i)` — a key
   sequence with a HOLE in the middle, which is how an orderspec sees
   an empty sequence without needing a document to select nothing from."
  (xqx "if ($i = 2) then () else $i"))

(defun test-xquery-empty-order ()
  (format t "~%--- XQuery: order by … empty greatest|least ---~%")

  ;; ── The per-clause modifier ─────────────────────────────────────
  (check "empty least: the empty key sorts first, ascending"
         '(2 1 3)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(1,2,3)"))
                            (xq:order-by-clause
                             (list (order-key-tuples) :asc :empty :least))
                            (xq:return-clause (xqx "$i")))))

  (check "empty greatest: the empty key sorts last, ascending"
         '(1 3 2)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(1,2,3)"))
                            (xq:order-by-clause
                             (list (order-key-tuples) :asc :empty :greatest))
                            (xq:return-clause (xqx "$i")))))

  ;; DESCENDING REVERSES THE EMPTY PLACEMENT TOO, and that is the
  ;; corpus's answer rather than a reading of the prose:
  ;; emptyorderdecl-20 declares `empty least`, sorts descending, and
  ;; expects NaN LAST. `least` is a property of the key; the direction
  ;; flip applies to the whole comparison.
  (check "empty least + descending puts the empty key LAST"
         '(3 1 2)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(1,2,3)"))
                            (xq:order-by-clause
                             (list (order-key-tuples) :desc :empty :least))
                            (xq:return-clause (xqx "$i")))))

  (check "empty greatest + descending puts the empty key FIRST"
         '(2 3 1)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(1,2,3)"))
                            (xq:order-by-clause
                             (list (order-key-tuples) :desc :empty :greatest))
                            (xq:return-clause (xqx "$i")))))

  ;; A spec may carry the modifier with NO direction — that is what
  ;; `order by $x empty greatest` translates to. PARSE-ORDER-SPEC has
  ;; to read it as a spec, not as a bare expression to call.
  (check "an :empty modifier alone still reads as a spec"
         '(1 3 2)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(1,2,3)"))
                            (xq:order-by-clause
                             (list (order-key-tuples) :empty :greatest))
                            (xq:return-clause (xqx "$i")))))

  ;; ── NaN travels with the empty sequence ─────────────────────────
  ;; QT3 emptyorderdecl-23/25/27/29 and K2-OrderbyExprWithout-46..49
  ;; all assert this; implementing the empty sequence alone leaves
  ;; every one of them failing.
  (check "NaN sorts with the empty sequences: least"
         '(:nan 1 3)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(1, 0 div 0E0, 3)"))
                            (xq:order-by-clause
                             (list (xqx "$i") :asc :empty :least))
                            (xq:return-clause (xqx "$i")))))

  (check "NaN sorts with the empty sequences: greatest"
         '(1 3 :nan)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(1, 0 div 0E0, 3)"))
                            (xq:order-by-clause
                             (list (xqx "$i") :asc :empty :greatest))
                            (xq:return-clause (xqx "$i")))))

  ;; ── empty and NaN are ADJACENT RANKS, not one bucket ────────────
  ;; W3C erratum XQ.E17's rules are applied IN ORDER, and rule 1's
  ;; "W is not an empty sequence" INCLUDES NaN:
  ;;     empty least     empty  < NaN < values
  ;;     empty greatest  values < NaN < empty
  ;; A single orderspec, so no second spec can mask the ranking. THE
  ;; QT3 CORPUS CANNOT ARBITRATE THIS — the only four order-by cases
  ;; mixing () and NaN in one key return `xs:double($i/text())', which
  ;; is empty for the empty-keyed tuples, so their position never
  ;; reaches the assertion. An earlier cut of this suite tied the two
  ;; and passed.
  (check "empty least: empty sorts BELOW NaN, which sorts below values"
         '(1 :nan 3)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(0 div 0E0, 3, 1)"))
                            (xq:order-by-clause
                             (list (xqx "if ($i = 1) then () else $i") :asc
                                   :empty :least))
                            (xq:return-clause (xqx "$i")))))

  (check "empty greatest: empty sorts ABOVE NaN, which sorts above values"
         '(3 :nan 1)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(0 div 0E0, 3, 1)"))
                            (xq:order-by-clause
                             (list (xqx "if ($i = 1) then () else $i") :asc
                                   :empty :greatest))
                            (xq:return-clause (xqx "$i")))))

  ;; Because rule 1 already orders that pair, a SECOND orderspec must
  ;; never be consulted for it — the answer is the same whichever way
  ;; spec 2 points. Asserting both directions is what distinguishes
  ;; "ranked" from "tied and then broken by spec 2", which is the
  ;; wrong implementation this pair exists to exclude.
  (dolist (secondary '(:asc :desc))
    (check (format nil "the empty/NaN rank is not a tie for spec 2 to break (~(~a~))"
                   secondary)
           '(1 :nan 3)
           (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(1, 0 div 0E0, 3)"))
                              (xq:order-by-clause
                               (list (xqx "if ($i = 1) then () else $i") :asc
                                     :empty :least)
                               (list (xqx "$i") secondary))
                              (xq:return-clause (xqx "$i"))))))

  ;; Two keys of the SAME class DO tie, and a second spec breaks that.
  ;; Both keys here are empty, so spec 1 is silent and spec 2 decides.
  (check "two empty keys tie; a second spec breaks it"
         '(3 1)
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(1, 3)"))
                            (xq:order-by-clause
                             (list (xqx "()") :asc :empty :least)
                             (list (xqx "$i") :desc))
                            (xq:return-clause (xqx "$i")))))

  ;; ── The module default, and the per-clause override ─────────────
  ;; The `(:default-order-empty MODE ir)` stamp is what the XQueryX
  ;; translator emits for `declare default order empty …`; asserting
  ;; against the stamp is asserting the seam the two modules share.
  (check "the module declaration sets the default for a spec with no modifier"
         '(1 3 2)
         (xq-eval
          (list :default-order-empty :greatest
                (xq:flwor (xq:for-clause "i" (xqx "(1,2,3)"))
                          (xq:order-by-clause (list (order-key-tuples) :asc))
                          (xq:return-clause (xqx "$i"))))))

  (check "a per-clause modifier OVERRIDES the module declaration"
         '(2 1 3)
         (xq-eval
          (list :default-order-empty :greatest
                (xq:flwor (xq:for-clause "i" (xqx "(1,2,3)"))
                          (xq:order-by-clause
                           (list (order-key-tuples) :asc :empty :least))
                          (xq:return-clause (xqx "$i"))))))

  ;; The declaration is SCOPED to the stamp, not global: a FLWOR
  ;; outside it must go back to the implementation default.
  (check "the declaration does not leak past its stamp"
         '(2 1 3)
         (progn
           (xq-eval (list :default-order-empty :greatest
                          (xq:flwor (xq:for-clause "i" (xqx "(1)"))
                                    (xq:return-clause (xqx "$i")))))
           (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(1,2,3)"))
                              (xq:order-by-clause (list (order-key-tuples) :asc))
                              (xq:return-clause (xqx "$i"))))))

  ;; §2.1.1 makes this component implementation-defined. This engine
  ;; answers `least`, which is what it always did — pinned so that the
  ;; choice is a decision rather than an accident.
  (check "undeclared, the implementation default is empty least"
         :least
         xq::*default-order-empty*
         :test #'eql)

  ;; ── The adjacent defect the corpus exposed ──────────────────────
  ;; ±INF is the keyword :+INF / :-INF in this engine, which NUMBERP
  ;; refuses, so both infinities used to reach ORDER-LESS-P's
  ;; PRINC-TO-STRING fallback and order as the strings ":+INF" <
  ;; ":-INF". K2-OrderbyExprWithout-46 puts -INF, INF and NaN in one
  ;; sequence, so the modifier could not be shown correct against the
  ;; corpus while this was wrong.
  (check "infinities order numerically, not by their printed keyword"
         '(:-inf 1 :+inf)
         (xq-eval (xq:flwor
                   (xq:for-clause "i" (xqx "(xs:double('INF'), 1, xs:double('-INF'))"))
                   (xq:order-by-clause (list (xqx "$i") :asc))
                   (xq:return-clause (xqx "$i")))))

  ;; ▶ THE REGRESSION THE FIRST CUT OF THAT FIX SHIPPED, pinned so it
  ;; cannot come back. Guarding the numeric arm on XN:XNUM-P looked
  ;; like the natural spelling and silently excluded SINGLE-FLOAT —
  ;; which is exactly what `xs:float' casts to — so xs:float keys came
  ;; back DESCENDING from an ascending sort. No QT3 XQuery-band case
  ;; orders xs:float keys, so the gate was green through it; only an
  ;; adversarial review found it. A REPRESENTATION-typed guard on a
  ;; question about ORDER is the mistake, and this case is the record.
  (check "xs:float keys order numerically (single-float is not an xnum)"
         '(9.0 10.0)
         (xq-eval (xq:flwor
                   (xq:for-clause "i" (xqx "(xs:float('10'), xs:float('9'))"))
                   (xq:order-by-clause (list (xqx "$i") :asc))
                   (xq:return-clause (xqx "$i")))))

  (check "xs:float sorts against an integer, and against infinity"
         '(:-inf 2 9.0 :+inf)
         (xq-eval (xq:flwor
                   (xq:for-clause "i" (xqx "(xs:float('9'), xs:double('INF'), 2, xs:double('-INF'))"))
                   (xq:order-by-clause (list (xqx "$i") :asc))
                   (xq:return-clause (xqx "$i"))))))

;;; ===================================================================
;;; v0.1 — Constructors
;;; ===================================================================

(defun test-xquery-constructors ()
  (format t "~%--- XQuery: constructors (v0.1) ---~%")

  (check "constructor: element with attribute and text content"
         "<row n=\"2\">hi</row>"
         (xq-eval->xml
          (xq:element-constructor
           "row"
           :attrs (list (xq:attribute-constructor "n" (xqx "1+1")))
           :content (list (xqx "'hi'")))))

  (check "constructor: nested elements"
         "<outer><inner>x</inner></outer>"
         (xq-eval->xml
          (xq:element-constructor
           "outer"
           :content (list (xq:element-constructor "inner"
                                                  :content (list (xqx "'x'")))))))

  (check "constructor: computed element name"
         "<row>1</row>"
         (xq-eval->xml
          (xq:element-constructor (xqx "concat('ro','w')")
                                  :content (list (xqx "1")))))

  (check "constructor: text"
         "text"
         (xq-eval->xml (xq:text-constructor (xqx "'text'"))))

  (check "constructor: comment"
         "<!--note-->"
         (xq-eval->xml (xq:comment-constructor (xqx "'note'"))))

  (check "constructor: processing instruction"
         "<?target data?>"
         (xq-eval->xml (xq:pi-constructor "target" (xqx "'data'"))))

  ;; The document node's serialization is its element child's — no
  ;; wrapper of the constructor's own invention. This asserted
  ;; `<_xq-doc><r>v</r></_xq-doc>` before 2026-08-17.
  (check "constructor: document node wrapping an element"
         "<r>v</r>"
         (xq-eval->xml
          (xq:document-constructor
           (xq:element-constructor "r" :content (list (xqx "'v'"))))))

  ;; ── GAP CLOSED 2026-08-18: multi-child document nodes ─────────────
  ;; This was a DECLARED GAP for as long as the document constructor
  ;; built cxml-stp documents: XDM lets a document node hold any
  ;; number of element children plus top-level text, and STP admits
  ;; exactly one element and no text, so the constructor signalled
  ;; rather than approximating. Moving it to a piece document — whose
  ;; model IS XDM's — closed the gap, and the declared-gap assertion
  ;; became the thing that noticed: `pending` FAILS when the
  ;; behaviour it pins starts working, which is exactly what a
  ;; declared gap is for.
  (check "constructor: document with two element children"
         "<a/><b/>"
         (node->xml (let ((r (xq-eval (xq:document-constructor
                                       (xq:element-constructor "a")
                                       (xq:element-constructor "b")))))
                      (if (listp r) (first r) r))))

  ;; Top-level text, the other half STP could not hold.
  (check "constructor: document with top-level text between elements"
         "<a/>mid<b/>"
         (node->xml (let ((r (xq-eval (xq:document-constructor
                                       (xq:element-constructor "a")
                                       (xqx "'mid'")
                                       (xq:element-constructor "b")))))
                      (if (listp r) (first r) r))))

  ;; The cross-clause case the v0.1 arc was actually built for:
  ;; a FLWOR whose return is a constructor.
  (check "constructor: built per-tuple inside a FLWOR return"
         '("<v n=\"1\"/>" "<v n=\"2\"/>")
         (mapcar #'node->xml
                 (xq-eval (xq:flwor
                           (xq:for-clause "i" (xqx "1 to 2"))
                           (xq:return-clause
                            (xq:element-constructor
                             "v"
                             :attrs (list (xq:attribute-constructor
                                           "n" (xqx "$i"))))))))))

;;; ===================================================================
;;; v0.2 — typeswitch, count, group by, declarations
;;; ===================================================================

(defun test-xquery-v02 ()
  (format t "~%--- XQuery: typeswitch / count / group-by / declarations (v0.2) ---~%")

  (check "typeswitch: matching case wins"
         "is-string"
         (xq-eval (xq:typeswitch-form
                   (xqx "'abc'")
                   (xq:typeswitch-case '(:seq-type (:atomic-type "xs" "string"))
                                       (xqx "'is-string'"))
                   (list :default (xqx "'other'")))))

  (check "typeswitch: falls through to default"
         "other"
         (xq-eval (xq:typeswitch-form
                   (xqx "42")
                   (xq:typeswitch-case '(:seq-type (:atomic-type "xs" "string"))
                                       (xqx "'is-string'"))
                   (list :default (xqx "'other'")))))

  (check "typeswitch: case :as binds the operand"
         "len-3"
         (xq-eval (xq:typeswitch-form
                   (xqx "'abc'")
                   (xq:typeswitch-case '(:seq-type (:atomic-type "xs" "string"))
                                       (xqx "concat('len-',string-length($v))")
                                       :as "v")
                   (list :default (xqx "'other'")))))

  (check "count: binds 1-based tuple position"
         '("1:10" "2:20" "3:30")
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "(10,20,30)"))
                            (xq:count-clause "n")
                            (xq:return-clause (xqx "concat($n,':',$i)")))))

  ;; count comes AFTER where, so it numbers the surviving tuples —
  ;; that is the whole reason the clause exists.
  (check "count: numbers post-filter tuples"
         '("1:2" "2:4")
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "1 to 5"))
                            (xq:where-clause (xqx "$i mod 2 = 0"))
                            (xq:count-clause "n")
                            (xq:return-clause (xqx "concat($n,':',$i)")))))

  ;; XQuery 3.x group-by collapses NON-key variables to the sequence
  ;; of values they held across the merged tuples — unlike SQL, which
  ;; projects to scalar aggregates.
  (check "group-by: non-key variables collapse to sequences"
         '("1=3" "0=3")
         (xq-eval (xq:flwor (xq:for-clause "i" (xqx "1 to 6"))
                            (xq:let-clause "k" (xqx "$i mod 2"))
                            (xq:group-by-clause "k")
                            (xq:return-clause (xqx "concat($k,'=',count($i))")))))

  (check "declare function: called from the module body"
         42
         (xq-eval (xq:main-module
                   (list (xq:declare-function "double" (list "x") (xqx "$x * 2")))
                   (xqx "double(21)"))))

  (check "declare variable: visible to the module body"
         8
         (xq-eval (xq:main-module
                   (list (xq:declare-variable "g" (xqx "7")))
                   (xqx "$g + 1"))))

  ;; A call in the RETURN position of a FLWOR still works, because the
  ;; return body IS the call form and so EVAL-FORM sees it.
  (check "declare function: called from a FLWOR return"
         '(2 4)
         (xq-eval (xq:main-module
                   (list (xq:declare-function "dbl" (list "x") (xqx "$x * 2")))
                   (xq:flwor (xq:for-clause "i" (xqx "1 to 2"))
                             (xq:return-clause (xqx "dbl($i)"))))))

  ;; ── Calls in non-outermost position ───────────────────────────────
  ;;
  ;; These four were `pending` markers between 2026-08-17 morning and
  ;; afternoon. XQUERY:EVAL-FORM used to intercept a declared-function
  ;; call by inspecting the head of the form it was handed, so the
  ;; moment a call was nested inside an XPath construct — arithmetic,
  ;; an if, an argument — nothing saw it and the call raised XPST0017.
  ;; That had been true since v0.2 (2026-05), making `declare
  ;; function` decorative for anything but a whole-body call.
  ;;
  ;; Resolution now happens in the evaluator's shared
  ;; declared-function channel, which xsl:function reaches through
  ;; too, and which is consulted wherever a call appears because the
  ;; evaluator itself does the lookup. Each of these is a distinct
  ;; nesting shape, and each was individually broken.

  (check "declare function: recursive call"
         120
         (xq-eval (xq:main-module
                   (list (xq:declare-function
                          "fact" (list "n")
                          (xqx "if ($n <= 1) then 1 else $n * fact($n - 1)")))
                   (xqx "fact(5)"))))

  (check "declare function: call nested in arithmetic"
         43
         (xq-eval (xq:main-module
                   (list (xq:declare-function "dbl" (list "x") (xqx "$x * 2")))
                   (xqx "dbl(21) + 1"))))

  (check "declare function: call as an argument to a built-in"
         "v8"
         (xq-eval (xq:main-module
                   (list (xq:declare-function "dbl" (list "x") (xqx "$x * 2")))
                   (xqx "concat('v', dbl(4))"))))

  (check "declare function: one user function calling another"
         11
         (xq-eval (xq:main-module
                   (list (xq:declare-function "b" (list "n") (xqx "$n * 2"))
                         (xq:declare-function "a" (list "n") (xqx "b($n) + 1")))
                   (xqx "a(5)"))))

  ;; Name AND arity identify a function (§4.18), so a call whose arity
  ;; matches no declaration must fall through to the built-in rather
  ;; than being claimed by the same-named declaration and erroring.
  (check "declare function: arity mismatch falls through to the built-in"
         "ab"
         (xq-eval (xq:main-module
                   (list (xq:declare-function "concat" (list "x") (xqx "'shadowed'")))
                   (xqx "concat('a','b')"))))

  (check "declare function: declared functions may shadow a built-in at their own arity"
         "shadowed"
         (xq-eval (xq:main-module
                   (list (xq:declare-function "concat" (list "x") (xqx "'shadowed'")))
                   (xqx "concat('a')"))))

  ;; The channel must not leak between hosts: with no module in
  ;; evaluation, *user-functions* is NIL and the provider declines, so
  ;; a bare XPath call resolves to the built-in exactly as before.
  (check "declared-function channel: inert outside a module evaluation"
         "ab"
         (xq-eval (xqx "concat('a','b')"))))

;;; ===================================================================
;;; v0.3 — import + window clauses
;;; ===================================================================

(defun test-xquery-v03 ()
  (format t "~%--- XQuery: import / windows (v0.3) ---~%")

  (check "import: library-module functions merge into the registry"
         30
         (xq-eval (xq:main-module
                   (list (xq:import-clause
                          (xq:module :prefix "lib" :uri "http://example.com/lib"
                                     :prolog (list (xq:declare-function
                                                    "triple" (list "x")
                                                    (xqx "$x * 3"))))))
                   (xqx "triple(10)"))))

  ;; Tumbling windows do not overlap: the next window starts after the
  ;; closed one ends.
  (check "tumbling-window: non-overlapping runs of 3"
         '(3 3)
         (xq-eval (xq:flwor
                   (xq:tumbling-window-clause
                    "w" (xqx "1 to 6")
                    :start-item "s" :start-when (xqx "true()")
                    :end-item "e" :end-when (xqx "$e mod 3 = 0"))
                   (xq:return-clause (xqx "count($w)")))))

  ;; Sliding windows open at EVERY position the start condition holds,
  ;; so they overlap. The trailing short window is the tail that never
  ;; satisfied the end condition — W3C includes it absent `only end`.
  (check "sliding-window: overlapping pairs plus unterminated tail"
         '(2 2 2 1)
         (xq-eval (xq:flwor
                   (xq:sliding-window-clause
                    "w" (xqx "1 to 4")
                    :start-item "s" :start-when (xqx "true()")
                    :end-item "e" :end-when (xqx "$e - $s = 1"))
                   (xq:return-clause (xqx "count($w)")))))

  ;; The start-binding visible in the end condition must be the one
  ;; captured when THAT window opened — the v0.3 arc's one real bug.
  (check "sliding-window: end condition sees its own window's start"
         '(1 2 3)
         (xq-eval (xq:flwor
                   (xq:sliding-window-clause
                    "w" (xqx "1 to 3")
                    :start-item "s" :start-at "si" :start-when (xqx "true()")
                    :end-item "e" :end-when (xqx "$e - $s = 1"))
                   (xq:return-clause (xqx "$si"))))))

;;; ===================================================================
;;; v0.4 — switch, try/catch
;;; ===================================================================

(defun test-xquery-v04 ()
  (format t "~%--- XQuery: switch / try-catch (v0.4) ---~%")

  (check "switch: matches by value equality"
         "two"
         (xq-eval (xq:switch-form (xqx "2")
                                  (xq:switch-case (list (xqx "1")) (xqx "'one'"))
                                  (xq:switch-case (list (xqx "2")) (xqx "'two'"))
                                  (list :default (xqx "'other'")))))

  (check "switch: a case may list several match values"
         "small"
         (xq-eval (xq:switch-form (xqx "3")
                                  (xq:switch-case (list (xqx "1") (xqx "2") (xqx "3"))
                                                  (xqx "'small'"))
                                  (list :default (xqx "'big'")))))

  (check "switch: falls through to default"
         "other"
         (xq-eval (xq:switch-form (xqx "99")
                                  (xq:switch-case (list (xqx "1")) (xqx "'one'"))
                                  (list :default (xqx "'other'")))))

  (check "try/catch: handler runs on a dynamic error"
         "caught"
         (xq-eval (xq:try-form (xqx "1 idiv 0")
                               (xq:catch-clause (xqx "'caught'")))))

  (check "try/catch: body value passes through when nothing raises"
         7
         (xq-eval (xq:try-form (xqx "3 + 4")
                               (xq:catch-clause (xqx "'caught'"))))))

;;; ===================================================================
;;; Entry point
;;; ===================================================================

(defun test-xquery-ebv-doors ()
  "The FLWOR `where` clause and the window `when` condition are both
   defined by the EFFECTIVE BOOLEAN VALUE of their predicate (§3.10.5,
   §3.10.4). Until 2026-08-27 both went through a local wrapper whose
   docstring said EBV and whose body called XT:XPATH-TRUTHY, which is
   CL truthiness with :FALSE added — so `where 0` kept every tuple.
   See docs/ebv-door-census.md.

   Each falsy cell is paired with a truthy control: a `where` that
   drops everything and a `where` that drops nothing fail this suite
   in opposite directions, and only the pair distinguishes a repaired
   door from a jammed one."
  (format t "~%--- XQuery: EBV doors (where / when) ---~%")
  (flet ((where-rows (expr)
           (xq-eval (xq:flwor (xq:for-clause "x" (xqx "(1,2,3)"))
                              (xq:where-clause (xqx expr))
                              (xq:return-clause (xqx "$x"))))))
    (dolist (row '(("0"                nil)
                   ("''"               nil)
                   ("xs:long(0)"       nil)
                   ("xs:nonPositiveInteger(0)" nil)
                   ("xs:double('NaN')" nil)
                   ("()"               nil)
                   ("1"                (1 2 3))
                   ("'x'"              (1 2 3))
                   ("true()"           (1 2 3))
                   ("$x gt 1"          (2 3))))
      (destructuring-bind (expr expected) row
        (check (format nil "where ~a" expr) expected (where-rows expr))))))

(defun test-xquery-default-collation ()
  "XQuery 3.1 §4.4 `declare default collation' reaches the static
   context (Arc 1 of the collation census, 2026-09-02 —
   docs/census-targets/collation-selection.md). Through the PEG route
   (EVALUATE-XQUERY), which carries the declaration as a
   `(:default-collation URI)' prolog entry that EVAL-MODULE binds around
   the whole module — initializers, function bodies and body alike.

   KILL FLOOR on 86d7a8b: every row below that expects :TRUE answered
   :FALSE, default-collation() answered the codepoint URI inside a
   module that declared otherwise, and both XQST0038 rows evaluated
   to 1. The two codepoint controls are what a too-eager carrier would
   break: no declaration means codepoint, and an EXPLICIT collation
   argument beats the default."
  (format t "~%--- XQuery: declare default collation (§4.4) ---~%")
  (let ((cb "http://www.w3.org/2010/09/qt-fots-catalog/collation/caseblind"))
    (flet ((q (text) (xq:evaluate-xquery text))
           (decl (body) (format nil "declare default collation '~a'; ~a" cb body)))
      ;; EVALUATE-XQUERY returns a singleton as the bare item.
      (check "default collation: 'a' eq 'A'" :true (q (decl "'a' eq 'A'")))
      (check "default collation: general = " :true (q (decl "'a' = 'A'")))
      (check "default collation: compare()" 0 (q (decl "compare('a','A')")))
      (check "default collation: contains()" :true (q (decl "contains('xAx','a')")))
      (check "default collation: fn:default-collation()" cb
             (q (decl "default-collation()")))
      (check "default collation: variable initializer sees it" :true
             (q (decl "declare variable $v := 'a' eq 'A'; $v")))
      (check "default collation: function body sees it" :true
             (q (decl "declare function local:f() { 'a' eq 'A' }; local:f()")))
      ;; Controls — the polarity check.
      (check "no declaration: codepoint" :false (q "'a' eq 'A'"))
      (check "no declaration: fn:default-collation()"
             "http://www.w3.org/2005/xpath-functions/collation/codepoint"
             (q "default-collation()"))
      (check "explicit collation beats the default" 1
             (q (decl "compare('a','A','http://www.w3.org/2005/xpath-functions/collation/codepoint')")))
      ;; XQST0038, both arms of §4.4's sentence.
      (check-error "XQST0038: two declarations"
                   (lambda () (q (format nil "declare default collation '~a'; declare default collation '~a'; 1" cb cb))))
      (check-error "XQST0038: unrecognised collation"
                   (lambda () (q "declare default collation 'http://example.com/no-such-collation'; 1"))))))

(defun test-xquery-orderby-collation ()
  "XQuery 3.1 §3.12.8: an orderspec's own `collation', and the
   module's default collation reaching `order by' (Arc 2 of the
   collation census, 2026-09-02). Kill floor on 1bb6220: both
   collation rows answered codepoint order (A B a b) and the
   unrecognised URI was accepted. fn:deep-equal over NODES is here
   too — it had no node arm at all, so two distinct nodes were never
   deep-equal — with the codepoint control that must stay false."
  (format t "~%--- XQuery: order by collation (§3.12.8), deep-equal over nodes (F&O §14.2.3) ---~%")
  (let ((cb "http://www.w3.org/2010/09/qt-fots-catalog/collation/caseblind"))
    (flet ((q (text) (xq:evaluate-xquery text)))
      (check "order by ... collation" '("A" "a" "b" "B")
             (q (format nil "for $s in ('b','A','a','B') order by $s collation '~a' return $s" cb)))
      (check "order by under the module's default collation" '("A" "a" "b" "B")
             (q (format nil "declare default collation '~a'; for $s in ('b','A','a','B') order by $s return $s" cb)))
      (check "control — order by, codepoint" '("A" "B" "a" "b")
             (q "for $s in ('b','A','a','B') order by $s return $s"))
      (check-error "XQST0076: unrecognised orderspec collation"
                   (lambda () (q "for $s in ('b','A') order by $s collation 'http://example.com/nope' return $s")))
      ;; Arc 3: exact recognition — a URI that merely CONTAINS `codepoint'
      ;; was accepted until 2026-09-02; a relative reference with no
      ;; module base URI is unresolvable (F&O §5.3.5 arm 3).
      (check-error "XQST0076: a URI that only contains `codepoint'"
                   (lambda () (q "for $s in ('b','A') order by $s collation 'http://example.com/codepoint-foo' return $s")))
      (check-error "XQST0038: relative default collation with no base URI"
                   (lambda () (q "declare default collation 'collation/codepoint'; 1")))
      (check "deep-equal: two equal elements" :true (q "deep-equal(<a b='1'>x</a>, <a b='1'>x</a>)"))
      (check "deep-equal: attribute values differ" :false (q "deep-equal(<a b='1'>x</a>, <a b='2'>x</a>)"))
      (check "deep-equal: names differ" :false (q "deep-equal(<a>x</a>, <b>x</b>)"))
      (check "deep-equal: nested text under a case-blind collation" :true
             (q (format nil "deep-equal(<a><c>x</c></a>, <a><c>X</c></a>, '~a')" cb)))
      (check "control — deep-equal: text differs by case, codepoint" :false
             (q "deep-equal(<a>x</a>, <a>X</a>)")))))

(defun run-xquery-tests ()
  "Run the s-xquery evaluator suite.
   Returns (values pass fail pending) — pending counts DECLARED gaps
   (see PENDING), which are skips, not passes."
  (reset-counts)
  (setf *xquery-pending* 0)
  (format t "~%========================================~%")
  (format t "  XQuery (s-xquery) Evaluator Suite~%")
  (format t "========================================~%")
  (test-xquery-flwor)
  (test-xquery-empty-order)
  (test-xquery-constructors)
  (test-xquery-v02)
  (test-xquery-v03)
  (test-xquery-v04)
  (test-xquery-ebv-doors)
  (test-xquery-default-collation)
  (test-xquery-orderby-collation)
  (format t "~%========================================~%")
  (when (plusp *xquery-pending*)
    (format t "~D declared gap~:P skipped (see PENDING call sites)~%"
            *xquery-pending*))
  (multiple-value-bind (pass fail) (report)
    (values pass fail *xquery-pending*)))

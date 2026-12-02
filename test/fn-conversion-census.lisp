;;;; fn-conversion-census.lisp — the §3.1.5.2 function conversion rules,
;;;; as a door audit.
;;;;
;;;; The fifth exercise of `.claude/skills/judgment-census`, against
;;;; `docs/census-targets/function-conversion-rules.md` (2026-08-31).
;;;;
;;;; THE JUDGMENT. Given a value V and an expected SequenceType ST — a
;;;; function parameter's declared type — the function conversion rules
;;;; either produce a converted value or raise err:XPTY0004. Which, and
;;;; which converted value. One pipeline, reached from every
;;;; function-call door in the engine.
;;;;
;;;; WHAT THE RUN FOUND, all of it measured and all of it written back
;;;; into the target file:
;;;;
;;;;   * THE PIPELINE WAS NOT MISSING. CONVERT-FN-VALUE /
;;;;     CONVERT-FN-ITEM have implemented §3.1.5.2 — cardinality check
;;;;     included — since 2026-08-06. What they never had was the
;;;;     EXPECTED TYPE for a BUILT-IN call, because no declared
;;;;     SequenceType for one existed anywhere in the engine. The census
;;;;     is therefore not "write a pipeline"; it is "supply the data the
;;;;     pipeline was waiting for, and route the three starved doors
;;;;     through it".
;;;;   * THE CLOSURE NUMBER IN THE TARGET IS WRONG, and wrong in the
;;;;     direction that ships a short table. It says F&O 3.1 carries
;;;;     "493 class='proto' divs, each a fully structured signature".
;;;;     493 is the count of proto-CLASSED ELEMENTS — 402 <div> plus 91
;;;;     <table>, every table nested inside its own wrapper div. The
;;;;     population is 402. See tools/fn-signatures.xsl for the three
;;;;     separate silent ways that one markup convention loses rows.
;;;;   * THE DOOR PARTITION IS EXACT. Re-mined at run time, the 73
;;;;     XPTY0004 rows split 42 / 3 / 6 / 20 / 2 across function
;;;;     conversion, callback-result coercion, sort-key comparability,
;;;;     arithmetic and the map constructor. The target predicted "~42"
;;;;     for this door and was right.
;;;;   * SEVEN OF THE 42 ARE NOT THIS ENGINE'S TO RAISE, and saying so
;;;;     is the honest end of the drain rather than a shortfall to
;;;;     apologise for. Six use the corpus idiom
;;;;     `if (current-dateTime() eq dateTime(current-date(),
;;;;     current-time())) then <legal> else <illegal>` — a condition
;;;;     that is TRUE at run time, so the illegal branch is never
;;;;     evaluated. They exist to make a STATIC analyser report an error
;;;;     no dynamic evaluation can reach. The seventh, fn-has-children-006,
;;;;     is `fn:has-children(.)` with an ABSENT context item, which is
;;;;     XPDY0002's judgment, not this one.
;;;;
;;;; POLARITY, and why the ACCEPT and COMPAT legs are not optional. Every
;;;; mined cell expects a REFUSAL, so an instrument that refused every
;;;; call would score perfectly on the REFUSE leg alone. It would also
;;;; have shipped: the first cut of the context-item rule typed
;;;; fn:string-length()'s context item as xs:string? and began refusing
;;;; `1 ! fn:string-length()`, a call the specification defines — and
;;;; not one refusal cell could see it. The ACCEPT leg caught it.
;;;;
;;;; WHY IT MINES AT RUN TIME. The same reason as its four siblings: a
;;;; suite that reads the ledger and the corpus on every run cannot
;;;; drift from them, because its cells ARE them.

(defpackage #:fn-conversion-census
  (:use #:cl)
  (:export #:check))

(in-package #:fn-conversion-census)

;;; ===================================================================
;;; The door
;;; ===================================================================

(defun door (expr)
  "Put EXPR to the XPath front door and report what came back: a code
   string, :NO-ERROR, or :UNCODED.

   :UNCODED is its own answer rather than a failure, because a refusal
   carrying no code at all fails this judgment differently from one
   carrying the wrong code, and folding them together hides which."
  (handler-case (progn (cl-xml-vocabularies/eval:evaluate-xpath expr) :no-error)
    (error (e)
      (let ((code (cl-ppcre:scan-to-strings "[A-Z]{4}[0-9]{4}"
                                            (princ-to-string e))))
        (or code :uncoded)))))

(defun answer (expr)
  "EXPR's VALUE, or :ERROR. The ACCEPT leg asks what a call produces,
   not merely that it survived — a conversion that silently changes the
   answer is this judgment's characteristic defect, so a leg that only
   checked for absence of an error would be blind to exactly the class
   the census exists to close."
  (handler-case (cl-xml-vocabularies/eval:evaluate-xpath expr)
    (error () :error)))

;;; ===================================================================
;;; Leg 1 — CLOSURE. The artefact's own arithmetic.
;;; ===================================================================

(defparameter +expected-closure+
  '((:protos                  . 402)
    (:callable-signatures     . 273)
    (:context-item-signatures .  30))
  "The counts that make the domain closed, frozen so the document and
   the stylesheet cannot move under the engine without saying so.

   PROTOS is every signature F&O 3.1 declares. CALLABLE-SIGNATURES is
   the fn/math/map/array subset less §1.4's three notation examples —
   the population subject to the function conversion rules; op: (66) is
   the arithmetic door's and xs: (50) is the cast door's, and eg: (10)
   is §14's non-normative examples. CONTEXT-ITEM-SIGNATURES is the rows
   whose section carries F&O's verbatim sentence \"If the context item
   is not a node, type error [err:XPTY0004]\" — fifteen sections, two
   arities each.

   A CHANGED COUNT IS A FINDING, NOT A FAILURE TO PATCH. If the tracked
   document is updated these move, and the right response is to read
   which way and why before touching the number.")

(defun closure-counts ()
  (let* ((rows (loop for spec in (symbol-value
                                  (find-symbol "*DERIVED-FN-SIGNATURES*"
                                               "CL-XML-VOCABULARIES/EVAL"))
                     append (cdr spec)))
         (callable (remove-if-not
                    (lambda (r) (and (member (first r) '("fn" "math" "map" "array")
                                             :test #'string=)
                                     (not (string= (sixth r) "func-signatures"))))
                    rows)))
    (list (cons :protos (length rows))
          (cons :callable-signatures (length callable))
          (cons :context-item-signatures (count-if #'seventh callable)))))

;;; ===================================================================
;;; Leg 2 — REFUSE. The cells the corpus says must raise.
;;; ===================================================================

(defparameter +refusal-cells+
  '(;; argument TYPE — no conversion is on offer, so the terminal
    ;; SequenceType match decides
    ("fn-has-children-009" "fn:has-children(1)")
    ("fn-has-children-010" "fn:has-children(fn:concat#2)")
    ("K2-NodeNameFunc-2"   "node-name(\"string\")")
    ("K3-NodeNameFunc-1"   "node-name(3.3)")
    ("K-NilledFunc-4"      "nilled(1)")
    ("fn-in-scope-prefixes-2" "in-scope-prefixes(200)")
    ;; the payoff cell the target names: an xs:decimal in an xs:integer
    ;; position. B.1 promotes decimal UP to float/double and never down,
    ;; so no conversion applies and the match fails. Before this census
    ;; the double silently ACTED as a position and the call answered
    ;; (2 3) — a wrong VALUE, not a wrong code.
    ("K-SeqRemoveFunc-25"  "remove(1 to 10, 1.0)")
    ;; argument CARDINALITY — the occurrence indicator, which the
    ;; convention table had no way to express at all
    ("K-StringJoinFunc-7"  "string-join(\"a string\", ())")
    ("K2-ConcatFunc-1"     "concat((\"a\", \"b\"), \"c\")")
    ("K-MatchesFunc-3"     "matches(\"input\", \"pattern\", ())")
    ("K-ReplaceFunc-3"     "replace(\"input\", \"pattern\", ())")
    ("K2-TranslateFunc-1"  "fn:translate(\"arg\", (), \"transString\")")
    ("K-SeqInsertBeforeFunc-4" "insert-before((), (), \"a string\")")
    ("K-SeqIndexOfFunc-3"  "index-of((1, 2, 3), 1, ())")
    ("map-get-901"         "map:get(map{1:\"a\"}, (1 to 5)[10])")
    ("map-contains-901"    "map:contains(map{1:\"a\"}, (1 to 5)[10])")
    ;; the CONTEXT ITEM standing in for an argument nobody wrote
    ("fn-has-children-007" "(1)[fn:has-children()]")
    ("fn-has-children-008" "(fn:concat#2)[fn:has-children()]")
    ("fn-base-uri-2"       "(1 to 100)[fn:base-uri()]")
    ("fn-namespace-uri-3"  "(1 to 100)[fn:namespace-uri()]")
    ("fn-nilled-28"        "23[nilled()]")
    ("fn-node-name-30"     "79[node-name()]")
    ("fn-node-name-31"     "node-name#0!node-name()"))
  "Corpus cells this door owes XPTY0004, keyed by their QT3 case name.

   NOT A SUBSTITUTE FOR THE CORPUS LEG, which the QT3 driver runs over
   all 42. These are the ones that evaluate standalone, kept here so a
   regression names the RULE it broke rather than a set file — and so
   the compat leg below has cells to run.")

;;; ===================================================================
;;; Leg 3 — ACCEPT. The conversions that must keep happening.
;;; ===================================================================

(defparameter +accept-cells+
  '(("integer in an integer position"      "remove((1,2,3), 2)"          (1 3))
    ;; §3.1.5.2 step 2b: an xs:untypedAtomic argument is CAST to the
    ;; expected generalized atomic type. Refusing it would be this
    ;; census breaking the rule it is about.
    ("untypedAtomic cast to xs:integer"    "remove((1,2,3), xs:untypedAtomic(\"2\"))" (1 3))
    ("untypedAtomic cast to xs:string"     "upper-case(xs:untypedAtomic(\"ab\"))" "AB")
    ;; B.1 numeric promotion, upward: fn:substring declares xs:double
    ;; for $startingLoc (it is defined by rounding), and an integer
    ;; promotes into it.
    ("integer promoted to xs:double"       "substring(\"hello\", 2)"     "ello")
    ("fractional xs:double startingLoc"    "substring(\"hello\", 2.6)"   "llo")
    ;; the variadic signature: fn:concat is arity 2 with `, ...`, so
    ;; every position past the last declared one repeats its type
    ("variadic beyond the declared arity"  "concat(\"a\",\"b\",\"c\")"   "abc")
    ;; a node is not atomized for an item()? parameter, and an integer
    ;; IS an acceptable context item for fn:string — the two halves of
    ;; the rule that fn:has-children() refuses an integer and
    ;; fn:string() does not
    ("integer context item for fn:string"  "1 ! fn:string()"             ("1"))
    ;; THE CELL THAT CAUGHT THE CONTEXT-ITEM RULE'S FIRST VERSION.
    ;; fn:string-length() is fn:string-length(fn:string(.)), NOT
    ;; fn:string-length(.), so typing its context item as its 1-arity
    ;; argument (xs:string?) refuses a call the specification defines.
    ;; No refusal cell could have seen this.
    ("integer context item, string-length" "1 ! fn:string-length()"      (1))
    ("integer context item, fn:number"     "1 ! fn:number()"             (1.0d0))
    ("sequence into item()*"               "count((1,2,3))"              3)
    ("function item into a typed test"     "filter(1 to 5, function($x){$x gt 2})" (3 4 5))
    ("map into map(*)"                     "map:get(map{1:\"a\"}, 1)"    "a")
    ("array into array(*)"                 "array:get([1,2,3], 2)"       2))
  "Calls whose conversion must still happen, with the value it must
   still produce. (label expression expected-value).

   THE VALUE IS CHECKED, not merely the absence of an error. This
   judgment's characteristic defect is a silent WRONG VALUE — the
   engine answered `(2 3)` for `remove((1,2,3), 1.0)` and `false` for
   `fn:has-children(1)` — so an ACCEPT leg that only asked \"did it
   survive\" would be blind to the class the census exists to close.")

;;; ===================================================================
;;; Leg 4 — COMPAT. P1: the leniency is GATED, never deleted.
;;; ===================================================================
;;;
;;; §3.1.5.2's compatibility clause prepends V[1] / fn:string(V) /
;;; fn:number(V) *in a static function call, if XPath 1.0 compatibility
;;; mode is true and an argument is not of the expected type* — three
;;; conversions whose entire purpose is to make values that DO NOT match
;;; the declared type acceptable. A refusal placed in front of them
;;; would delete the leniency rather than gate it, which is the premise
;;; docs/typing-rung-scope.md §20 pre-pinned for the comparison matrix
;;; and this census inherits.
;;;
;;; The leg is a FALSIFICATION, not a smoke test: under compat every
;;; refusal cell above must go back to answering, and if the gate were
;;; removed this leg is what would go red rather than the XSLT
;;; `backwards` sets discovering it three arcs later.

(defparameter +compat-exempt+ '()
  "Refusal cells that raise under compat anyway, for a reason that is
   not this gate. EMPTY, and that is a measurement rather than a
   starting assumption.

   Six were predicted here — the cells built out of function items,
   maps, and empty-sequence arguments, on the reasoning that XPath 1.0
   has none of those and so the compatibility conversions could not
   reach them. Measured 2026-08-31: all six answer under compat, and so
   does every other cell. The gate is TOTAL over this census's refusals.

   The reasoning was wrong in an instructive way. The compatibility
   conversions do not need to UNDERSTAND a function item to make its
   call legal; V[1] on a one-item sequence is the identity, and what
   actually decides is that the new SequenceType check does not run at
   all under compat. The exemption list was a guess about which values
   the leniency could express, where the only question was where the
   gate sits.

   Kept as an empty declared list rather than deleted, because a list
   that GREW would say the gate had stopped being total and this leg
   would be the thing that noticed.")

;;; ===================================================================
;;; The run
;;; ===================================================================

(defun check ()
  "Returns (VALUES pass fail)."
  (let ((pass 0) (fail 0))
    (flet ((ok (fmt &rest args) (declare (ignore fmt args)) (incf pass))
           (bad (fmt &rest args)
             (incf fail)
             (format t "~&  FN-CONVERSION-CENSUS: ~?~%" fmt args)))

      ;; Leg 1 — closure
      (let ((got (closure-counts)))
        (dolist (want +expected-closure+)
          (let ((have (cdr (assoc (car want) got))))
            (if (eql have (cdr want))
                (ok "")
                (bad "closure ~A: expected ~D, artefact has ~D — read WHICH WAY \
the document moved before touching the number"
                     (car want) (cdr want) have)))))

      ;; Leg 1b — every declared argument type PARSES.
      ;;
      ;; FN-SEQ-TYPE-IR discharges an unparseable SequenceType to NIL,
      ;; which silently disables the check for that argument position —
      ;; "a refusal not made", the failure this census exists to close.
      ;; The discharge is declared (guard 5) and logged; this is the leg
      ;; that makes it unable to fire unseen. Every distinct argument
      ;; type in the artefact must come back with an IR.
      (let* ((rows (loop for spec in (symbol-value
                                      (find-symbol "*DERIVED-FN-SIGNATURES*"
                                                   "CL-XML-VOCABULARIES/EVAL"))
                         append (cdr spec)))
             (ir (find-symbol "FN-SEQ-TYPE-IR" "CL-XML-VOCABULARIES/EVAL"))
             (types (remove-duplicates
                     (loop for r in rows
                           when (and (member (first r) '("fn" "math" "map" "array")
                                             :test #'string=)
                                     (not (string= (sixth r) "func-signatures")))
                             append (eighth r))
                     :test #'string=))
             (unparseable (remove-if (lambda (s) (funcall ir s)) types)))
        (if (null unparseable)
            (ok "")
            (bad "~D declared argument type(s) do not parse, so no check ~
runs for those positions: ~{~S~^, ~}" (length unparseable) unparseable))
        ;; The population itself is frozen: a document change that added
        ;; or removed a SequenceType is a finding about the domain's
        ;; closure, not a number to bump.
        ;; 42, and Phase 0 of this census said 43. The 43 was counted
        ;; off a reconnaissance stylesheet that joined the raw type
        ;; strings; the artefact NORMALISES them (F&O writes ` as ` with
        ;; non-breaking spaces, so one type had two spellings). The
        ;; artefact's number is the authoritative one — a scoping count
        ;; taken before the normalisation existed is not evidence
        ;; against it.
        (if (= (length types) 42)
            (ok "")
            (bad "the declared argument-type population is ~D, not 42 — ~
the ST domain moved; read which way before touching the number"
                 (length types))))

      ;; Leg 2 — refuse
      (dolist (cell +refusal-cells+)
        (destructuring-bind (name expr) cell
          (let ((got (door expr)))
            (if (equal got "XPTY0004")
                (ok "")
                (bad "~A: ~A~%      expected XPTY0004, got ~A" name expr got)))))

      ;; Leg 3 — accept
      (dolist (cell +accept-cells+)
        (destructuring-bind (label expr want) cell
          (let ((got (answer expr)))
            (if (equalp got want)
                (ok "")
                (bad "~A: ~A~%      expected ~S, got ~S" label expr want got)))))

      ;; Leg 4 — compat
      (let ((compat (find-symbol "*XPATH-1.0-COMPAT*" "CL-XML-VOCABULARIES/EVAL")))
        (if (null compat)
            (bad "compat leg: *XPATH-1.0-COMPAT* not found — the P1 gate \
cannot be falsified, which is worse than it being wrong")
            (progv (list compat) (list t)
              (dolist (cell +refusal-cells+)
                (destructuring-bind (name expr) cell
                  (let ((got (door expr)))
                    (cond
                      ((member name +compat-exempt+ :test #'string=)
                       (if (equal got "XPTY0004")
                           (ok "")
                           (bad "~A is declared compat-exempt but answered ~S \
under compat — the exemption is stale" name got)))
                      ((eq got :no-error) (ok ""))
                      (t (bad "~A: ~A~%      raised ~A under XPath 1.0 \
compatibility mode — the leniency was DELETED, not gated (P1)"
                              name expr got))))))))))
    (values pass fail)))

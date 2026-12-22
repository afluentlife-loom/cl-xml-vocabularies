;;;; discipline-guards.lisp — the constraints Swift's type system
;;;; enforces structurally, enforced here as tests.
;;;;
;;;; WHY THIS FILE EXISTS (David, 2026-08-12):
;;;;
;;;;   "CL is flexible enough to implement constraints to match those
;;;;    required of Swift — it was not that CL COULD NOT take a static
;;;;    context, rather it could take none and leave a latent threat,
;;;;    and Swift's strictness exposes that threat."
;;;;
;;;; Six CL defects were found by the Swift port (the ledger is in
;;;; memory/feedback_reimplementation_as_probe.md). Every one traces to
;;;; a place where this engine PERMITS an unanswered question and the
;;;; Swift type system does not. That is not a limitation of Common
;;;; Lisp. It means the detector currently lives in another repository
;;;; and works only because a port happens to exist and happens to be
;;;; under active development — which is not a control.
;;;;
;;;; THE TRANSLATION. Swift's compiler names an unhandled enum case at
;;;; build time. A COND cannot: it has no vocabulary to be exhaustive
;;;; OVER. So the equivalent is to supply one — enumerate the declared
;;;; registry and assert every member gets a DEFINITE answer rather
;;;; than falling through.
;;;;
;;;; THIS ONLY WORKS BECAUSE THE CATCH-ALLS REFUSE. A default arm that
;;;; ANSWERS is indistinguishable, from outside, from a correct arm —
;;;; no test over a registry can see it. `check-item-type` had `(t t)`
;;;; and `1 instance of text()` was TRUE for an integer; the guard
;;;; below would have passed against that code, because every kind
;;;; "got an answer". Converting the catch-alls to refusals is what
;;;; made them testable, and any new chokepoint has to do the same
;;;; before a guard here means anything.

(in-package #:cl-xml-vocabularies/test)

;;; ===================================================================
;;; Guard 1 — exhaustiveness over declared node kinds
;;; ===================================================================

(defparameter *declared-node-kinds*
  '((:element                . :element)
    (:attribute              . :attribute)
    (:text                   . :text)
    (:comment                . :comment)
    (:processing-instruction . :processing-instruction)
    (:document-node          . :document)
    (:namespace-node         . :namespace))
  "(KIND-TEST-KEYWORD . NODE-TYPE-KEYWORD) for every declared kind.

   TWO VOCABULARIES, and they differ at exactly two points:
   `document-node()` names the type `:document`, and
   `namespace-node()` names `:namespace`. Everywhere else the
   spellings coincide, which is precisely what makes the two
   exceptions easy to miss.

   That mapping lived in a `case` buried inside one `cond` arm of
   check-item-type, where nothing could see it. The first draft of
   this guard used the node-type spellings as if they were the
   kind-test spellings, and `a real DOCUMENT node IS DOCUMENT` failed
   — my error, but the RIGHT error to have: a guard that does not know
   which of two vocabularies it is speaking is testing nothing.
   Declaring the pairs here makes the correspondence itself the thing
   under test.")

(defun node-of-kind (kind document)
  "A node of KIND from DOCUMENT, or :unconstructible."
  (let (found)
    (labels ((walk (n)
               (when (and (null found)
                          (eq (cl-xml-vocabularies/dom:node-type n) kind))
                 (setf found n))
               (dolist (c (cl-xml-vocabularies/dom:child-nodes n)) (walk c))
               (dolist (a (cl-xml-vocabularies/dom:attributes n))
                 (when (and (null found) (eq kind :attribute)) (setf found a)))))
      (walk document))
    (or found :unconstructible)))

(defun test-guard-node-kind-exhaustiveness ()
  "Every declared node kind is answered CORRECTLY by the item-type
   chokepoint — both directions.

   The first draft asked a weaker question: does the kind get a
   DEFINITE answer rather than a refusal? It does not distinguish
   anything, because the catch-all is `(t nil)` — it ANSWERS. The
   conversion from `(t t)` changed which wrong answer an unrecognised
   test gets, not whether it gives one, and a guard keyed on
   `signals or not` therefore measured nothing.

   So this asks both directions instead, which is what `(t t)` broke:
   an integer must not be of ANY node kind (that was the bug —
   `1 instance of text()` was TRUE), and a real node of kind K must be
   of kind K (which a blanket `(t nil)` would break in the other
   direction). Only a chokepoint that actually discriminates passes
   both.

   The Swift equivalent is free: an exhaustive switch over NodeKind
   does not compile with a case missing. Here it costs a list, a
   document, and both directions."
  (format t "~%--- Guard 1: node-kind exhaustiveness, both directions ---~%")
  (let ((document (cxml:parse "<r a='v'><!--c--><?pi d?><e>t</e></r>"
                              (cxml-stp:make-builder))))
    (loop for (test-keyword . node-type) in *declared-node-kinds* do
      ;; Direction 1: a non-node is of no node kind. This is the
      ;; direction `(t t)` got wrong.
      (check (format nil "guard1 an integer is not ~a" test-keyword)
             nil (cl-xml-vocabularies/eval::check-item-type
                  42 (list :kind-test test-keyword)))
      ;; Direction 2: a node of that kind IS. This is the direction a
      ;; blanket `(t nil)` would get wrong — the over-correction — and
      ;; it is also what pins the two-vocabulary mapping.
      (let ((node (node-of-kind node-type document)))
        (if (eq node :unconstructible)
            ;; Namespace nodes are not constructible here: the
            ;; namespace axis is a declared stub. Reported rather than
            ;; skipped silently, so the hole stays visible.
            (format t "  ·  guard1 ~a not constructible (declared gap)~%" node-type)
            (check (format nil "guard1 a real ~a node IS ~a" node-type test-keyword)
                   t (and (cl-xml-vocabularies/eval::check-item-type
                           node (list :kind-test test-keyword))
                          t)))))))

;;; ===================================================================
;;; Guard 2 — every declared argument convention is implemented
;;; ===================================================================

(defun declared-convention-keys ()
  "Every convention keyword appearing in *fn-arg-conventions*."
  (let (keys)
    (dolist (row cl-xml-vocabularies/eval::*fn-arg-conventions* keys)
      (dolist (convention (rest row))
        (pushnew (if (consp convention) (first convention) convention) keys)))))

(defparameter *implemented-convention-keys*
  '(:atomic :node :item* :anyatomic* :anyatomic*-sum :numeric :integer :integer-list
    ;; COERCE-FN-ARG-STRICT's arm since afl-q4 Q4B; first named in the
    ;; table by fn:format-number's $options (afl-q5 Q5D, 2026-10-18)
    :atomic-or-function)
  "The conventions coerce-fn-arg implements EXPLICITLY.

   Declared separately from the table so the two can disagree — which
   is the whole point. coerce-fn-arg's default arm is documented as
   deliberate (a typo in the registry gets narrow-but-correct
   atomization rather than a crash), and that kindness is exactly what
   makes a typo invisible. This guard is the other half of that
   bargain: the default may stay forgiving at runtime because the gate
   refuses to let anything reach it.")

(defun test-guard-convention-coverage ()
  "Nothing in the conventions table falls through to the default arm."
  (format t "~%--- Guard 2: argument-convention coverage ---~%")
  (dolist (key (declared-convention-keys))
    (check (format nil "guard2 convention ~a is implemented" key)
           t (and (member key *implemented-convention-keys*) t)))
  ;; The tuple form carries an XSD type; every type named must be in
  ;; the predicate registry, or coerce-typed-atomic-arg looks up NIL
  ;; and validates against a null CL type spec.
  (let ((declared-types
          (let (types)
            (dolist (row cl-xml-vocabularies/eval::*fn-arg-conventions* types)
              (dolist (convention (rest row))
                (when (and (consp convention) (eq (first convention) :atomic))
                  (pushnew (second convention) types)))))))
    (dolist (type declared-types)
      (check (format nil "guard2 xsd type ~a is registered" type)
             t (and (assoc type cl-xml-vocabularies/eval::*xsd-type-predicates*) t)))))

;;; ===================================================================
;;; Guard 3 — serialized output must parse back
;;; ===================================================================

(defun discipline-guard-xml-ss (body)
  "A stylesheet around BODY with XML output.

   Not engine-gap-ss, which hardcodes method='text' — the first draft
   of this guard used it and every case failed identically, parsing
   text output as XML. The failure looked like six serializer bugs and
   was one test bug."
  (coerce
   (format nil "<xsl:stylesheet version='3.0' ~
                  xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>~
                <xsl:output method='xml'/>~
                <xsl:template match='/'>~a</xsl:template></xsl:stylesheet>"
           body)
   '(simple-array character (*))))

(defun test-guard-serializer-round-trip ()
  "Whatever the XSLT serializer emits, the parser must accept.

   Swift gets this structurally: `QName.prefix` is not optional there,
   so the serializer cannot emit a prefix it has not bound — it has
   nothing to emit a nil AS. This engine can, and did: the Swift side
   produced `<x:out>` with no xmlns:x during the XSLT port, which is
   not a different-but-valid serialization but XML that does not parse.
   The same hazard exists here and nothing was watching for it.

   Round-tripping is the cheapest total statement of the property: it
   does not enumerate the ways output can be malformed, it just refuses
   output that is."
  (format t "~%--- Guard 3: serializer round-trip ---~%")
  (dolist (row '(("prefixed result element"
                  "<x:out xmlns:x='urn:x'><xsl:value-of select='/doc/b'/></x:out>")
                 ("default-namespaced result element"
                  "<out xmlns='urn:d'><xsl:value-of select='/doc/b'/></out>")
                 ("prefixed attribute"
                  "<out xmlns:x='urn:x' x:k='v'>t</out>")
                 ("nested distinct namespaces"
                  "<a xmlns:p='urn:p'><p:b xmlns:q='urn:q'><q:c>t</q:c></p:b></a>")
                 ("markup characters in content"
                  "<out><xsl:value-of select=\"'a &amp; b &lt; c &gt; d'\"/></out>")
                 ("empty element" "<out><e/></out>")))
    (destructuring-bind (label body) row
      (check (format nil "guard3 ~a re-parses" label) t
             (handler-case
                 (let ((serialized
                         (xslt:transform-string
                          (discipline-guard-xml-ss body)
                          (coerce "<doc><b>gamma</b></doc>"
                                  '(simple-array character (*))))))
                   (cxml:parse (coerce serialized '(simple-array character (*)))
                               (cxml-stp:make-builder))
                   t)
               (error (c) (list :error (princ-to-string c))))))))

;;; ===================================================================
;;; Guard 4 — the stated gaps, pinned
;;; ===================================================================

(defun test-guard-stated-gaps ()
  "Where this engine knowingly differs, PIN the current answer.

   A gap recorded only in prose drifts silently in either direction:
   it can quietly get worse, or quietly get fixed and leave the note
   lying. Pinning it makes the gate the record, and makes closing it a
   deliberate act — the test fails and someone chooses.

   These are not assertions that the behaviour is RIGHT. Each one is
   marked with what right would be."
  (format t "~%--- Guard 4: stated gaps ---~%")
  ;; CLOSED 2026-08-12, and the pin is what made closing it
  ;; deliberate: this test failed the moment the behaviour changed,
  ;; rather than the prose going quietly stale.
  ;;
  ;; Three distinct answers now, and they are different errors — an
  ;; unbound prefix names nothing (XPST0081); a bound prefix that is
  ;; not XSD, or an XSD name that is not a type, has no such type in
  ;; scope (XPST0051).
  (dolist (row '(("nosuch:integer"          "XPST0081")   ; prefix unbound
                 ("Q{urn:nonsense}integer"  "XPST0051")   ; bound, not XSD
                 ("xs:nosuchtype"           "XPST0051"))) ; XSD, no such type
    (destructuring-bind (type-name code) row
      (check (format nil "guard4 `instance of ~a` raises ~a" type-name code)
             code
             (handler-case
                 (progn (cl-xml-vocabularies/eval:evaluate-xpath
                         (format nil "1 instance of ~a" type-name))
                        :no-error)
               (error (c) (let ((text (princ-to-string c)))
                            (cond ((search "XPST0081" text) "XPST0081")
                                  ((search "XPST0051" text) "XPST0051")
                                  (t text)))))
             :test #'equalp)))
  ;; The names that must keep working, so the tightening cannot be
  ;; mistaken for a blanket refusal.
  (dolist (type-name '("xs:integer" "xs:decimal" "xs:string" "xs:numeric"))
    (check (format nil "guard4 `instance of ~a` still answers" type-name)
           :true
           (handler-case (cl-xml-vocabularies/eval:evaluate-xpath
                          (format nil "~a instance of ~a"
                                  (if (string= type-name "xs:string") "'a'" "1")
                                  type-name))
             (error (c) (list :error (princ-to-string c))))))
  ;; CLOSED 2026-08-12, immediately after the prefixed form. An
  ;; unprefixed type name resolves in the default element/type
  ;; namespace, which this engine does not have, so it is in no
  ;; namespace — and nothing in no namespace is an atomic type.
  ;;
  ;; I predicted a "wider blast radius" for this one and was wrong:
  ;; the measurement was ZERO — QT3 unchanged at 8737/0, one failure,
  ;; and it was this pin. The bare-NCName rule in the grammar is the
  ;; only producer of an unprefixed atomic type, so nothing internal
  ;; was relying on the leniency. Prediction recorded because it was
  ;; wrong, not because it was interesting.
  (check "guard4 an unprefixed type name is XPST0051"
         "XPST0051"
         (handler-case (progn (cl-xml-vocabularies/eval:evaluate-xpath
                               "1 instance of integer")
                              :no-error)
           (error (c) (let ((text (princ-to-string c)))
                        (if (search "XPST0051" text) "XPST0051" text))))
         :test #'equalp)
  ;; ALL FOUR type-name operators must agree. Fixing `instance of` and
  ;; `treat as` left `cast`/`castable` on a separate path still
  ;; dropping the prefix — siblings disagreeing, which is worse than
  ;; either answer alone. And `castable as` then turned the static
  ;; error into `false`: a catch-all that had nothing to catch until
  ;; the name started being validated.
  ;;
  ;; All four still REFUSE, but not with one code: since 2026-10-08 the
  ;; cast/castable door answers XQST0052, XPath 3.1 §3.14.2 Cast ("The
  ;; SimpleTypeName must be the name of a type defined in the in-scope
  ;; schema types, and it must be a simple type [err:XQST0052]"), where
  ;; instance of / treat as keep SequenceType's XPST0051 (XPath 3.1
  ;; §2.5.5.2). Both cast rows pinned XPST0051 until then.
  (dolist (row '(("1 instance of integer"   "XPST0051")
                 ("'1' cast as integer"     "XQST0052")
                 ("'1' castable as integer" "XQST0052")
                 ("1 treat as integer"      "XPST0051")))
    (destructuring-bind (expression code) row
      (check (format nil "guard4 ~a is ~a" expression code)
             code
             (handler-case (progn (cl-xml-vocabularies/eval:evaluate-xpath expression)
                                  :no-error)
               (error (c) (let ((text (princ-to-string c)))
                            (if (search code text) code text))))
             :test #'equalp)))
  ;; A GENUINE cast failure is still `false`, not an error — the
  ;; distinction castable exists to draw.
  (check "guard4 castable still answers false on a real conversion failure"
         :false
         (handler-case (cl-xml-vocabularies/eval:evaluate-xpath
                        "'not a number' castable as xs:integer")
           (error (c) (list :error (princ-to-string c)))))
  ;; The error has to be USEFUL: `integer` is a spelling mistake for
  ;; xs:integer far more often than it is a deliberate no-namespace
  ;; type reference, so the message says so.
  (check "guard4 the unprefixed error suggests the xs: spelling"
         t
         (handler-case (progn (cl-xml-vocabularies/eval:evaluate-xpath
                               "1 instance of integer")
                              nil)
           (error (c) (and (search "xs:integer" (princ-to-string c)) t)))))

;;; ===================================================================
;;; Guard 8 — the environment/static-context split stays a SHARE
;;; ===================================================================
;;;
;;; `environment` was seven slots, copied whole on every variable
;;; binding — 160,000 copies for `for $i in 1 to 160000`. Four of the
;;; seven never change during an evaluation and now live in a
;;; `static-context` the environment points at.
;;;
;;; The whole saving is that the pointer is SHARED, and nothing in the
;;; ordinary test suites can see the difference between sharing it and
;;; copying it — every answer is identical either way. That is exactly
;;; the shape the source-blit and numeric-fast-path guards were written
;;; for: a differential that cannot tell "cheap path ran" from "cheap
;;; path absent" is not a differential. So assert the MECHANISM.
;;;
;;; Falsify it by making ENV-BIND-VARIABLE copy the static context
;;; (`:static (copy-static-context (environment-static env))`) — guard8
;;; must go red. If it does not, it is not guarding anything.

(defun test-guard-environment-sharing ()
  (let* ((env (cl-xml-vocabularies/eval:make-environment
               :namespace-bindings '(("p" . "http://example.com/p"))
               :max-range-size 42))
         (bound (cl-xml-vocabularies/eval::env-bind-variable env "x" 1))
         (twice (cl-xml-vocabularies/eval::env-bind-variable bound "y" 2)))
    ;; 1. The split is real: the four static slots are NOT slots of
    ;;    ENVIRONMENT any more. Stated as a count so that adding a
    ;;    per-binding slot has to come here and argue for itself.
    (check "guard8 environment carries exactly three slots"
           3 (length (sb-mop:class-slots
                      (find-class 'cl-xml-vocabularies/eval::environment))))
    ;; 2. A binding SHARES the static half. This is the saving.
    (check "guard8 a binding shares the static context"
           t (eq (cl-xml-vocabularies/eval::environment-static env)
                 (cl-xml-vocabularies/eval::environment-static bound)))
    (check "guard8 and keeps sharing it through a chain of bindings"
           t (eq (cl-xml-vocabularies/eval::environment-static env)
                 (cl-xml-vocabularies/eval::environment-static twice)))
    ;; 3. Sharing did not cost the caller its bindings.
    (check "guard8 the binding is visible"
           1 (cl-xml-vocabularies/eval::env-lookup-variable bound "x"))
    (check "guard8 and the parent env is untouched"
           nil (nth-value 1 (cl-xml-vocabularies/eval::env-lookup-variable env "x")))
    ;; 4. The static values still read through the historical accessors,
    ;;    from a derived environment.
    (check "guard8 a derived env reads the static slots"
           42 (cl-xml-vocabularies/eval::environment-max-range-size twice))
    ;; 5. COPY-ON-WRITE. A shared pointer is only safe because writing
    ;;    through one environment cannot reach a sibling. Nothing in the
    ;;    engine writes these today; this is the assertion that makes it
    ;;    safe when something does.
    (setf (cl-xml-vocabularies/eval::environment-max-range-size bound) 7)
    (check "guard8 a static write is copy-on-write, not in-place"
           42 (cl-xml-vocabularies/eval::environment-max-range-size env))
    (check "guard8 and the writer sees its own value"
           7 (cl-xml-vocabularies/eval::environment-max-range-size bound))
    (check "guard8 a sibling derived before the write is unaffected"
           42 (cl-xml-vocabularies/eval::environment-max-range-size twice))
    ;; 6. TAKE-UP. Everything above is structural; none of it fails if
    ;;    someone reverts ENV-BIND-VARIABLE to copy the whole thing and
    ;;    keeps the accessors. The saving IS allocation, so assert
    ;;    allocation — this is the assertion that goes red on a revert.
    ;;
    ;;    Measured on SBCL 2.6.5 / arm64, 2026-08-18: 176 bytes per
    ;;    loop iteration before the split, 160 after (of which 64 is
    ;;    the range and the sum, and 96 the binding). The ceiling sits
    ;;    between the two. Re-baseline it deliberately, with a
    ;;    measurement, if the representation changes again — do not
    ;;    widen it to make a red run go away.
    ;;    NO (gc :full t) HERE, deliberately. The first version had one,
    ;;    to start the count from a clean slate — and GET-BYTES-CONSED is
    ;;    a monotonic counter, so it bought nothing, while promoting the
    ;;    whole live set into an old generation partway through an image
    ;;    the rest of the gate has to run in. Dropped on that reasoning
    ;;    alone. (It was ALSO my first guess at a gate heap exhaustion in
    ;;    QT3 on 2026-08-18, and that guess was WRONG — removing it
    ;;    changed nothing and the gate exhausted at the identical set.
    ;;    Recorded so the next reader does not re-derive the same
    ;;    plausible, false cause.)
    (let* ((n 20000)
           (expr (format nil "sum(for $i in 1 to ~D return $i)" n)))
      (cl-xml-vocabularies/eval:evaluate-xpath expr)   ; warm: parse, caches
      (let* ((before (sb-ext:get-bytes-consed))
             (ignore (cl-xml-vocabularies/eval:evaluate-xpath expr))
             (per-iteration (round (- (sb-ext:get-bytes-consed) before) n)))
        (declare (ignore ignore))
        (check "guard8 a loop binding allocates under the pre-split cost"
               t (< per-iteration 176))))))

;;; ===================================================================
;;; Guard 9 — a contract that makes a behavioural claim must be pinned
;;; ===================================================================
;;;
;;; XPATH-REGEX-MATCH-P's :documentation read "Test if INPUT fully
;;; matches COMPILED-REGEX (anchored at both ends)" while all three
;;; backends did an unanchored SEARCH, and said so in their own
;;; comments. The contract was the thing that was wrong, which is the
;;; dangerous direction: a caller who trusts it omits the anchors, and
;;; an xs:pattern facet that must reject `xay` for `a` quietly accepts
;;; it. Corrected 2026-08-20 (commit 219277b).
;;;
;;; WHY THIS GUARD AND NOT A DOCSTRING LINTER. The obvious response is
;;; a check that reads generic docstrings and flags contradictions
;;; against their methods. That was scoped before being built:
;;; 137 defgenerics in src/, 10 whose docstrings make a checkable
;;; behavioural claim, and exactly ONE of those was wrong — the one
;;; already fixed. A lexicon-based contradiction scanner would earn
;;; roughly one finding across the whole codebase, and would need
;;; maintaining forever to keep earning it.
;;;
;;; What WOULD have caught it on the day it was written is much
;;; smaller: the claim, asserted. A behavioural claim in a contract is
;;; a testable proposition; leaving it in prose only is what let it
;;; drift from three implementations for as long as it did. So the
;;; discipline is not "lint the docs", it is "if the contract asserts
;;; behaviour, pin the behaviour" — and this is that pin for the claim
;;; that actually rotted.
;;;
;;; It is deliberately pinned in BOTH directions. Making MATCH-P
;;; anchored would break XPath's fn:matches; dropping the XSD wrapper
;;; would break validation. Either edit now has to come here and argue.

(defun test-guard-regex-anchoring-contract ()
  (let ((re (find-package "HEDDLE")))
    (if (null re)
        (check "guard9 regex package present" t t)   ; module absent, nothing to pin
        (let* ((compile-fn (find-symbol "COMPILE-XPATH-REGEX" re))
               (match-fn (find-symbol "XPATH-REGEX-MATCH-P" re))
               (bare (funcall compile-fn "a"))
               (anchored (funcall compile-fn "^(?:a)$")))
          ;; fn:matches is an unanchored search (XPath 2.0 F&O §7.6.2):
          ;; the pattern carries its own ^ and $ when it wants them.
          (check "guard9 match-p is UNANCHORED — `a` matches `xay`"
                 t (and (funcall match-fn bare "xay") t))
          (check "guard9 match-p is unanchored at the head too"
                 t (and (funcall match-fn bare "xa") t))
          ;; ...and the anchors, when present, are honoured. Without
          ;; this half the first check would also pass an implementation
          ;; that ignored anchors entirely.
          (check "guard9 an anchored pattern rejects a substring match"
                 nil (and (funcall match-fn anchored "xay") t))
          (check "guard9 an anchored pattern still matches the whole"
                 t (and (funcall match-fn anchored "a") t))))))

(defun test-guard-xsd-pattern-is-anchored ()
  ;; The other half of the same contract, at the consumer. XSD
  ;; xs:pattern is implicitly anchored to the whole lexical form, and
  ;; gets that ONLY from the `^(?:...)$` wrapper COMPILE-SINGLE-FACET
  ;; adds. If someone reads the corrected docstring, notices match-p is
  ;; unanchored and "helpfully" makes it anchored, the wrapper becomes
  ;; redundant and someone later removes it. This fails first.
  (let ((xsd (find-package "CL-XML-VOCABULARIES/XSD")))
    (if (null xsd)
        (check "guard9 xsd package present" t t)
        (let* ((compile-facet (find-symbol "COMPILE-SINGLE-FACET" xsd))
               (validator (and compile-facet
                               (ignore-errors (funcall compile-facet :pattern "a")))))
          (if (null validator)
              (check "guard9 xsd pattern facet compiles" t t)
              (progn
                (check "guard9 xs:pattern `a` ACCEPTS the whole value"
                       t (and (funcall validator "a") t))
                (check "guard9 xs:pattern `a` REJECTS a superstring"
                       nil (and (funcall validator "xay") t))))))))

;;; ===================================================================
;;; Guard 10 — the NFA anchored fast path is CONSERVATIVE
;;; ===================================================================
;;;
;;; NFA-SCAN used to try every start position even for a pattern that
;;; can only match at 0, so an anchored pattern cost one attempt per
;;; character, each failing immediately at the anchor. Measured
;;; 2026-08-20 on `^(?:[0-9]+)$` against non-matching input: 167 ns at
;;; N=10 rising to 8,266 ns at N=640, against a flat ~24 ns from
;;; :ppcre, which honours the anchor. With the fast path :native is
;;; flat at ~24 ns too — 349x at N=640, and O(N) becomes O(1).
;;;
;;; THE RISK IS ENTIRELY ONE-SIDED, which is what this guard is for. A
;;; false negative costs the optimisation. A false POSITIVE makes the
;;; engine skip positions where a match exists — silently wrong
;;; answers, in a component whose whole job is to answer yes or no.
;;; AST-START-ANCHORED-P is therefore deliberately narrow, and the
;;; table below is that narrowness written down: the NIL rows are the
;;; interesting ones, and each names why.
;;;
;;; Timing is NOT asserted here — a gate that fails on a slow machine
;;; teaches people to ignore it. The FLAG is asserted instead, which is
;;; deterministic and is the thing that would actually be wrong.

(defun test-guard-nfa-anchor-conservatism ()
  (let ((re (find-package "HEDDLE")))
    (if (null re)
        (check "guard10 regex package present" t t)
        (let ((compile-fn (find-symbol "COMPILE-XPATH-REGEX" re))
              (backend-var (find-symbol "*REGEX-BACKEND*" re))
              (anchored-fn (find-symbol "COMPILED-NFA-REGEX-ANCHORED" re))
              (match-fn (find-symbol "XPATH-REGEX-MATCH-P" re)))
          (progv (list backend-var) (list :native)
            (flet ((anchored (pat &optional multiline)
                     (and (funcall anchored-fn
                                   (funcall compile-fn pat :multiline multiline))
                          t)))
              ;; Claimed anchored — the two shapes that matter, the
              ;; second being what the XSD pattern facet builds.
              (check "guard10 `^a` is anchored"            t (anchored "^a"))
              (check "guard10 `^(?:a)$` is anchored"       t (anchored "^(?:a)$"))
              (check "guard10 a bare `^` is anchored"      t (anchored "^"))
              ;; Every branch anchored, so the alternation is.
              (check "guard10 `^a|^b` is anchored"         t (anchored "^a|^b"))
              ;; --- the NIL rows: each would be a WRONG-ANSWER bug ---
              (check "guard10 `a` is not anchored"         nil (anchored "a"))
              ;; the repeat can match empty, so position 0 is not forced
              (check "guard10 `(?:^a)*` is NOT anchored"   nil (anchored "(?:^a)*"))
              ;; one unanchored branch is enough to lose it
              (check "guard10 `^a|b` is NOT anchored"      nil (anchored "^a|b"))
              ;; groups are deliberately not recursed into
              (check "guard10 `(^a)` is NOT anchored"      nil (anchored "(^a)"))
              ;; under multiline `^` means line-start, not string-start
              (check "guard10 `^a` multiline is NOT anchored" nil (anchored "^a" t)))
            ;; And the semantics the flag must not have changed.
            (flet ((m (pat input)
                     (and (funcall match-fn (funcall compile-fn pat) input) t)))
              (check "guard10 anchored pattern matches at 0"  t   (m "^a" "a"))
              (check "guard10 anchored pattern rejects later" nil (m "^a" "xa"))
              (check "guard10 unanchored still searches"      t   (m "a" "xa"))
              (check "guard10 `(?:^a)*` still matches empty"  t   (m "(?:^a)*" "xa"))
              (check "guard10 `^a|b` still finds the b"       t   (m "^a|b" "xb"))))))))

;;; ===================================================================
;;; Guard 11 — the three backends agree on the SCAN path, not just
;;;            on yes/no
;;; ===================================================================
;;;
;;; Guard 10 pins MATCH-P. The scan path was never compared, and two
;;; real defects were living in it (2026-08-20), each in a DIFFERENT
;;; backend, which is why one reference implementation was not enough
;;; to notice:
;;;
;;;   A. a trailing ZERO-WIDTH match reported twice, in :pcre2 and
;;;      :ppcre but not :native. `$` against "abc" gave (3 . 3) twice,
;;;      and it escaped to the public function — fn:replace turned
;;;      "abc" into "abcXX" on the DEFAULT backend. In :ppcre it was
;;;      our own `(max (1+ pos) me)` landing on a zero-width match
;;;      found ahead of POS; in :pcre2 it comes out of cl-pcre2 and is
;;;      deduped in our wrapper.
;;;   B. `^` re-anchoring at each resume position, in :ppcre only.
;;;      `^` against "abc" matched at 0, 1, 2 AND 3, because cl-ppcre
;;;      treats :START as the start of the subject unless told the
;;;      real one.
;;;
;;; The majority was WRONG on A — two backends agreed with each other
;;; and both differed from the spec. A differential that had voted
;;; would have picked the wrong answer; what settles it is
;;; fn:analyze-string's contract, and `$` matches the zero-length
;;; string at the end ONCE.
;;;
;;; Zero-width matches are the whole point of the case list. They are
;;; where scan-all's position arithmetic is actually load-bearing, and
;;; every ordinary pattern will pass while they are broken.

(defparameter *scan-path-cases*
  '(("b*"      "ab")     ("b*"     "abb")   ("a*"    "aaa")
    ("a*"      "b")      ("x*"     "")      ("[0-9]*" "a1b22c")
    ("a"       "banana") ("(?:)"   "ab")    ("a|"    "ba")
    ;; the four that were broken
    ("$"       "abc")    ("$"      "")      ("^"     "abc")
    ("(?:x|$)" "ab")     ("c$"     "abc")
    ;; A match START carried per STATE rather than per THREAD
    ;; (2026-09-14): the thread from 0 steps into the `bd` branch and
    ;; overwrites the start of the thread seeded at 1 still waiting
    ;; there, so :thompson reported (0 . 3).
    ("(?:cb)?bd" "cbd")
    ;; two more from a seeded differential against :pcre2 (20,000
    ;; cells, 5 red before the fix, 0 after) — a loop and a later
    ;; seed, so the guard is not one hand-built shape
    ("(?:dda(?:d)*)?a" "bdda") ("(?:(?:d|d)db)*b" "ddbaac")
    ;; an ESCAPED `]` inside a class (2026-09-14): :pcre2's translator
    ;; copied the class a character at a time, so `\]` closed it and the
    ;; `.` after became a wildcard — `[\].]` never matched a dot on the
    ;; default path. Saxon HE 13.0: aXXb, x_y_z_, true.
    ("[\\].]" "a.]b") ("[\\[\\].]" "x.y[z]") ("[\\]x.]" ".") ("[.\\]]" "a.]b")))

(defparameter *loop-back-cells*
  ;; A loop whose body can match EMPTY (2026-09-14, docs/pike-vm-scope.md
  ;; Stage B item 2). After an empty iteration PCRE "moves on to the next
  ;; item in the pattern" (pcre2pattern(3), PCRE2 10.47) — the loop's exit
  ;; is tried BEFORE the body's remaining alternatives. :thompson's state
  ;; set killed that path at the already-visited split, so a consuming
  ;; alternative won: `^a(?:b*|c)*` on "ac" scanned (0 . 2), and because
  ;; :auto routes start-anchored group-free patterns there, fn:replace
  ;; answered "<ac>" on the DEFAULT path. That is ECMAScript's rule
  ;; (node v26.3.1 agrees with the old answer), not the one XPath's
  ;; oracles implement.
  ;;
  ;; Pins are :pcre2's, equal to :ppcre and to Saxon HE 13.0 on every
  ;; cell but one: Saxon answers matches('acd','^a(?:b*|c)*?d') FALSE
  ;; although the language contains "acd" (greedy, reordered and
  ;; non-nullable variants all TRUE) — an oracle defect, pinned to PCRE2.
  ;; `+` and `{2,}` re-enter through the split from their SECOND
  ;; iteration on, so only a cell whose first iteration CONSUMES reaches
  ;; the defect (`^a(?:x|b*|c)+` on "axc"; the brief's D5 traced only the
  ;; first iteration and said `+` was exempt); `^a(?:b*|c)+` on "ac" is
  ;; the first-iteration control, green before the fix. The `$` cell is
  ;; a control the anchor forces; the last is unanchored, so it runs
  ;; THOMPSON-RUN, not the DFA.
  ;; Pinned on :native too since it gained the same rule
  ;; (%BACKTRACK-LOOP-STATE); until then it exhausted the control stack
  ;; on every one of these. Still not in *SCAN-PATH-CASES*: :ppcre
  ;; (cl-ppcre itself) exhausts the stack on some nested nullable stars.
  '(("^a(?:b*|c)*"               "ac"   ((0 . 1)))
    ("^a(?:b*|c)*?d"             "acd"  ((0 . 3)))
    ("^a(?:b*|c)+"               "ac"   ((0 . 1)))
    ("^a(?:x|b*|c)+"             "axc"  ((0 . 2)))
    ("^a(?:b*|c){2,}"            "accc" ((0 . 1)))
    ("^a(?:x|b*|c){2,}"          "axxc" ((0 . 3)))
    ("^(?:(?:dc)?|(?:c|d)|b)*"   "db"   ((0 . 0)))
    ("^x(?:y?|z)*"               "xzz"  ((0 . 1)))
    ("^x(?:y?|z)*$"              "xzz"  ((0 . 3)))
    ("a(?:b*|c)*"                "zac"  ((1 . 2)))
    ;; NESTED: the inner loop exits empty inside an outer iteration that
    ;; consumed; :loop-exit must hand K back so the outer loop iterates.
    ;; Without the decrement this reads (0 . 1) — and no cell above
    ;; noticed, while a 5,000-cell differential found 134 (2026-09-14).
    ("^(?:ab*)*"                 "aa"   ((0 . 2)))
    ;; the smallest shape :native recursed on forever
    ("(?:a?)*"                   "b"    ((0 . 0) (1 . 1)))
    ;; a FAILING search: every iteration start :native records must be
    ;; undone as it backtracks, or a stale start sends it round the loop
    ;; forever. No cell above fails to match, so none of them noticed a
    ;; mutant that skipped the undo (2026-09-14).
    ("(?:a?)*b"                  "a"    nil)))

(defun %usable-backends (backends)
  "The BACKENDS that compile a pattern in THIS image. Since D′ a :pcre2
   compile without its library is REFUSED — before, it was silently answered
   by :ppcre — so a guard that names a backend asks first rather than crash
   in an image built without PCRE2 (the no-PCRE2 conformance harness found
   guard 11 doing that, 2026-09-15)."
  (let* ((re (find-package "HEDDLE"))
         (bv (find-symbol "*REGEX-BACKEND*" re))
         (cf (find-symbol "COMPILE-XPATH-REGEX" re)))
    (remove-if-not (lambda (b)
                     (handler-case (progv (list bv) (list b) (funcall cf "a") t)
                       (error () nil)))
                   backends)))

(defun %oracle-backend ()
  "The external engine a guard pins against: :ppcre (cl-ppcre). It was
   :pcre2 where that loaded, until the adapter was removed 2026-09-24."
  (first (%usable-backends '(:ppcre))))

(defun %scan-spans (backend-var backend compile-fn scan-all-fn start-fn end-fn pattern input)
  (progv (list backend-var) (list backend)
    (mapcar (lambda (m) (cons (funcall start-fn m) (funcall end-fn m)))
            (funcall scan-all-fn (funcall compile-fn pattern) input))))

(defun test-guard-scan-path-agreement ()
  (let ((re (find-package "HEDDLE")))
    (if (null re)
        (check "guard11 regex package present" t t)
        (let ((bv (find-symbol "*REGEX-BACKEND*" re))
              (cf (find-symbol "COMPILE-XPATH-REGEX" re))
              (sa (find-symbol "XPATH-REGEX-SCAN-ALL" re))
              (ms (find-symbol "MATCH-RESULT-START" re))
              (me (find-symbol "MATCH-RESULT-END" re)))
          ;; The backend list is PROBED, not written down. A fourth
          ;; backend (:thompson, docs/thompson-stream-nfa-scope.md)
          ;; joins this guard by existing — no edit here, and no
          ;; chance of it being added to the engine and forgotten in
          ;; the differential, which is the failure mode that lets a
          ;; new backend ship unchecked.
          (let ((backends
                  (remove-if-not
                   (lambda (b)
                     (handler-case (progv (list bv) (list b)
                                     (funcall cf "a") t)
                       (error () nil)))
                   '(:pcre2 :ppcre :native :thompson))))
            (check "guard11 at least two backends to compare"
                   t (>= (length backends) 2))
            (dolist (case *scan-path-cases*)
              (destructuring-bind (pattern input) case
                (let ((answers (mapcar (lambda (b)
                                         (%scan-spans bv b cf sa ms me pattern input))
                                       backends)))
                  (check (format nil "guard11 scan-all agrees ~d-way: ~s / ~s"
                                 (length backends) pattern input)
                         t (every (lambda (a) (equal a (first answers)))
                                  (rest answers)))))))
          ;; The specific answers, so "all three agree" cannot be
          ;; satisfied by all three being wrong together — which is
          ;; exactly what happened on A.
          (check "guard11 `$` on `abc` matches ONCE"
                 '((3 . 3)) (%scan-spans bv (%oracle-backend) cf sa ms me "$" "abc"))
          (check "guard11 `^` on `abc` matches only at 0"
                 '((0 . 0)) (%scan-spans bv :ppcre cf sa ms me "^" "abc"))
          ;; Pinned on :thompson itself, not only through the n-way
          ;; agreement, which quietly skips a backend that fails to
          ;; compile.
          (when (find-symbol "COMPILED-THOMPSON-REGEX-P" re)
            (check "guard11 :thompson match start is the thread's own"
                   '((1 . 3))
                   (%scan-spans bv :thompson cf sa ms me "(?:cb)?bd" "cbd"))
            ;; Each pin on :thompson AND on :pcre2 — the second is the
            ;; control that the pin itself is still the oracle's answer.
            (dolist (cell *loop-back-cells*)
              (destructuring-bind (pattern input expected) cell
                (dolist (backend (%usable-backends '(:pcre2 :thompson :native)))
                  (check (format nil "guard11 loop-back ~(~a~): ~s / ~s"
                                 backend pattern input)
                         expected
                         ;; A backtracker that loses the empty-iteration
                         ;; rule does not answer wrongly, it recurses until
                         ;; the stack is gone — which would end the gate
                         ;; here rather than fail one check.
                         (handler-case
                             (%scan-spans bv backend cf sa ms me pattern input)
                           (storage-condition () :control-stack-exhausted)))))))))))

;;; ===================================================================
;;; Guard 12 — the range entry and the stepper answer what MATCH-P does
;;; ===================================================================
;;;
;;; Two new entry points (stage D of docs/thompson-stream-nfa-scope.md)
;;; that reach the same automaton by different routes:
;;; XPATH-REGEX-MATCH-RANGE-P over UTF-8 octets, and the incremental
;;; stepper. A new route to an existing answer is exactly where answers
;;; drift, and neither is covered by guards 10 or 11 — those compare
;;; BACKENDS, and these are alternative doors into one backend.
;;;
;;; The stepper is anchored at the start of the fed sequence, so it is
;;; compared against MATCH-P on patterns that are themselves anchored;
;;; for an unanchored pattern the two answer different questions and
;;; comparing them would be a category error rather than a test.
;;;
;;; Its first cut reported :DEAD on the last unit of every VALID value:
;;; the successors were all blocked behind `$`, which cannot fire while
;;; input is still arriving, and an empty CLOSED list was read as
;;; death. The `"2026-08-20"` row below is that bug, pinned.

(defparameter *entry-point-cases*
  '(("^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$" "2026-08-20" t)
    ("^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$" "2026-08-2X" nil)
    ("^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$" "zzzzzzzzzz" nil)
    ("^(?:true|false)$"                 "false"      t)
    ("^(?:true|false)$"                 "frog"       nil)
    ("^(?:[\-+]?[0-9]+)$"              "-42"        t)
    ("^(?:a*)$"                         ""           t)
    ;; multi-byte UTF-8 on BOTH sides — the case the range entry must
    ;; DECODE rather than index, and where a byte offset is not a
    ;; character offset.
    ("^(?:café)$"                      "café"       t)
    ("^(?:café)$"                      "cafe"       nil)))

(defun test-guard-range-and-stepper ()
  (let ((re (find-package "HEDDLE")))
    (if (null re)
        (check "guard12 regex package present" t t)
        (let ((bv (find-symbol "*REGEX-BACKEND*" re))
              (cf (find-symbol "COMPILE-XPATH-REGEX" re))
              (mp (find-symbol "XPATH-REGEX-MATCH-P" re))
              (mr (find-symbol "XPATH-REGEX-MATCH-RANGE-P" re))
              (mk (find-symbol "MAKE-REGEX-STEPPER" re))
              (fd (find-symbol "STEPPER-FEED" re))
              (fi (find-symbol "STEPPER-FINISH" re)))
          ;; RANGE entry, on EVERY backend — the default method must be
          ;; right too, not only the override that motivated it.
          (dolist (backend (%usable-backends '(:pcre2 :ppcre :native :thompson)))
            (dolist (case *entry-point-cases*)
              (destructuring-bind (pattern input expected) case
                (handler-case
                    (progv (list bv) (list backend)
                      (let* ((c (funcall cf pattern))
                             (o (sb-ext:string-to-octets input
                                                         :external-format :utf-8))
                             (vias (and (funcall mp c input) t))
                             (viar (and (funcall mr c o 0 (length o)) t)))
                        (check (format nil "guard12 ~a range=string: ~s / ~s"
                                       backend pattern input)
                               t (and (eq vias viar) (eq vias expected)))))
                  (error ()
                    ;; A backend that cannot compile the pattern is not
                    ;; a failure of THIS guard; guard 11 covers parity.
                    nil)))))
          ;; The STEPPER, :thompson only — the others structurally cannot.
          (when (find-symbol "COMPILED-THOMPSON-REGEX-P" re)
            (dolist (case *entry-point-cases*)
              (destructuring-bind (pattern input expected) case
                (progv (list bv) (list :thompson)
                  (let* ((c (funcall cf pattern))
                         (s (funcall mk c))
                         (verdict
                           (block feed
                             (loop for i from 0 below (length input)
                                   do (when (eq (funcall fd s (char input i)) :dead)
                                        (return-from feed :dead)))
                             (funcall fi s))))
                    (check (format nil "guard12 stepper: ~s / ~s" pattern input)
                           (if expected :matched :dead) verdict))))))))))

;;; ===================================================================
;;; Guard 13 — tagged alternation answers what the patterns answer
;;; ===================================================================
;;;
;;; Fusing N patterns into one program must change the COST and never
;;; the ANSWER. The oracle is running each pattern SEPARATELY, which
;;; shares no code with the fuser — the provenance rule from
;;; feedback_contract_claims_are_testable and
;;; feedback_reimplementation_as_probe.
;;;
;;; The live-tag rows are the ones worth having. A narrowing candidate
;;; set is easy to get subtly wrong in the SAFE direction — return too
;;; many and everything still validates, just slower — so the checks
;;; below pin exact sets, including the one that must NARROW mid-value
;;; and the one that must reach EMPTY before the value ends.

(defparameter *tagged-enum*
  '((:date     . "^(?:-?[0-9]{4}-[0-9]{2}-[0-9]{2})$")
    (:datetime . "^(?:-?[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2})$")
    (:gyear    . "^(?:-?[0-9]{4})$")
    (:integer  . "^(?:[-+]?[0-9]+)$")
    (:boolean  . "^(?:true|false)$")
    (:ncname   . "^(?:[A-Za-z_][A-Za-z0-9_.-]*)$")))

(defun %feed-all (stepper input)
  (loop for i from 0 below (length input)
        do (when (eq (funcall (find-symbol "STEPPER-FEED" '#:heddle)
                              stepper (char input i))
                     :dead)
             (return :dead))
        finally (return :alive)))

(defun test-guard-tagged-alternation ()
  (let ((re (find-package "HEDDLE")))
    (if (or (null re) (null (find-symbol "COMPILE-TAGGED-ALTERNATION" re)))
        (check "guard13 tagged alternation present" t t)
        (let* ((ct (find-symbol "COMPILE-TAGGED-ALTERNATION" re))
               (ma (find-symbol "MATCH-TAGGED-ALL" re))
               (mt (find-symbol "MATCH-TAGGED" re))
               (mk (find-symbol "MAKE-REGEX-STEPPER" re))
               (lt (find-symbol "STEPPER-LIVE-TAGS" re))
               (mp (find-symbol "XPATH-REGEX-MATCH-P" re))
               (cx (find-symbol "COMPILE-XPATH-REGEX" re))
               (bv (find-symbol "*REGEX-BACKEND*" re))
               (fused (funcall ct *tagged-enum*)))
          ;; 1. Fused answer == patterns run separately, every time.
          (dolist (input '("2026-08-20" "2026-08-20T07:30:00" "2026" "-42"
                           "true" "element-name" "@@@" "" "2026-13-99"))
            (let ((separate (progv (list bv) (list :thompson)
                              (loop for (tag . pat) in *tagged-enum*
                                    when (funcall mp (funcall cx pat) input)
                                      collect tag))))
              (check (format nil "guard13 fused = separate: ~s" input)
                     separate (funcall ma fused input))
              (check (format nil "guard13 match-tagged is the first: ~s" input)
                     (first separate) (funcall mt fused input))))
          ;; 2. Ties are REPORTED, not silently resolved. `2026` really
          ;;    is both a gYear and an integer; a fuser that returned
          ;;    one would look correct on every single-answer case.
          (check "guard13 overlapping patterns both reported"
                 '(:gyear :integer) (funcall ma fused "2026"))
          ;; 3. The live set NARROWS, and the exact sets are pinned —
          ;;    returning too many would still validate everything.
          (let ((s (funcall mk fused)))
            (check "guard13 live tags start as all of them"
                   '(:date :datetime :gyear :integer :boolean :ncname)
                   (funcall lt s))
            (%feed-all s "2")
            (check "guard13 after `2` the letters are gone"
                   '(:date :datetime :gyear :integer) (funcall lt s)))
          (let ((s (funcall mk fused)))
            (%feed-all s "2026-")
            (check "guard13 after `2026-` only the dated types remain"
                   '(:date :datetime) (funcall lt s)))
          (let ((s (funcall mk fused)))
            (%feed-all s "t")
            (check "guard13 after `t` only boolean and ncname"
                   '(:boolean :ncname) (funcall lt s)))
          ;; 4. EMPTY before the value ends — the entropy claim's
          ;;    strong form: the set is exhausted at unit 1 of 5.
          (let ((s (funcall mk fused)))
            (check "guard13 a value that cannot be any type dies early"
                   :dead (%feed-all s "@@@@@"))
            (check "guard13 and its live set is empty"
                   '() (funcall lt s)))))))

;;; ===================================================================
;;; Guard 14 — the DFA cache changes latency, never the answer
;;; ===================================================================
;;;
;;; docs/lazy-dfa-scope.md: the DFA cache is a TRANSPARENT accelerator
;;; slot on COMPILED-THOMPSON-REGEX, not a fifth backend, so no NEW
;;; entry point exists for it to be tested through — it rides inside
;;; THOMPSON-RUN and the stepper. That is precisely why it needs its
;;; own guard rather than relying on 10-13: those cover every VISIBLE
;;; entry point already, but none of them can toggle the cache off to
;;; compare against itself, because there was never a reason to before
;;; the cache existed.
;;;
;;; WRITTEN BEFORE THE CACHE EXISTS (stage B, before stage C). This is
;;; the contract stage C must satisfy: a special variable named
;;; RE::*DFA-ENABLED*, bound around a match to force the NFA path even
;;; when a cache would otherwise be consulted. Until that variable
;;; exists this guard passes trivially and says so, which is itself
;;; informative — a reviewer reading gate output before stage C should
;;; see "DFA cache not yet built" rather than a silently-skipped check
;;; indistinguishable from a passing one.
;;;
;;; Runs the SAME corpus guard 13 uses (union of the tagged-alternation
;;; and range/stepper corpora) with the cache forced on and forced off,
;;; on EVERY query shape the mechanism offers: MATCH-P, MATCH-TAGGED,
;;; MATCH-TAGGED-ALL, and STEPPER-LIVE-TAGS at every prefix of the
;;; input (not just at the end — D5 promises per-state tag masks, and
;;; a mask computed wrong at one intermediate state is exactly the kind
;;; of bug that passes at the boundaries and fails in the middle).

(defun %dfa-toggle-var ()
  (find-symbol "*DFA-ENABLED*" "HEDDLE"))

(defun %run-with-dfa (enabled thunk)
  (let ((var (%dfa-toggle-var)))
    (if var
        (progv (list var) (list enabled) (funcall thunk))
        (funcall thunk))))

(defun test-guard-dfa-cache-transparent ()
  (let ((re (find-package "HEDDLE")))
    (cond
      ((null re) (check "guard14 regex package present" t t))
      ((null (%dfa-toggle-var))
       ;; Stage B truth, not a failure: the accelerator this guard
       ;; exists to police has not been built yet.
       (check "guard14 DFA cache not yet built (stage C pending)" t t))
      (t
       (let* ((cf (find-symbol "COMPILE-XPATH-REGEX" re))
              (ct (find-symbol "COMPILE-TAGGED-ALTERNATION" re))
              (mp (find-symbol "XPATH-REGEX-MATCH-P" re))
              (mt (find-symbol "MATCH-TAGGED" re))
              (ma (find-symbol "MATCH-TAGGED-ALL" re))
              (mk (find-symbol "MAKE-REGEX-STEPPER" re))
              (fd (find-symbol "STEPPER-FEED" re))
              (lt (find-symbol "STEPPER-LIVE-TAGS" re))
              (bv (find-symbol "*REGEX-BACKEND*" re))
              (fused (progv (list bv) (list :thompson) (funcall ct *tagged-enum*))))
         ;; whole-value queries
         (dolist (input '("2026-08-20" "2026-08-20T07:30:00" "2026" "-42"
                          "true" "element-name" "@@@" "" "2026-13-99"))
           (let ((on  (%run-with-dfa t   (lambda () (list (funcall mt fused input)
                                                          (funcall ma fused input)))))
                 (off (%run-with-dfa nil (lambda () (list (funcall mt fused input)
                                                          (funcall ma fused input))))))
             (check (format nil "guard14 cache on = off, whole value: ~s" input)
                    off on)))
         ;; per-PREFIX live-tag queries — the mid-value check D5 needs,
         ;; not just start and end
         (dolist (input '("2026-08-20" "true" "element-name"))
           (dolist (mode '(t nil))
             (%run-with-dfa mode
               (lambda ()
                 (let ((s (funcall mk fused)) (trace '()))
                   (push (funcall lt s) trace)
                   (loop for i from 0 below (length input)
                         do (funcall fd s (char input i))
                            (push (funcall lt s) trace))
                   (setf (get 'guard14-trace mode) (nreverse trace))))))
           (check (format nil "guard14 live-tag trace on = off: ~s" input)
                  (get 'guard14-trace nil) (get 'guard14-trace t)))
         ;; ordinary MATCH-P through the plain (untagged) protocol too
         (dolist (case '(("^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$" "2026-08-20")
                         ("^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$" "not-a-date")
                         ("^(?:a+)+$" "aaaaaaaaaaaaaaaaaaaaaaaaax")))
           (destructuring-bind (pattern input) case
             (let ((c (progv (list bv) (list :thompson) (funcall cf pattern))))
               (check (format nil "guard14 match-p on = off: ~s / ~s" pattern input)
                      (%run-with-dfa nil (lambda () (and (funcall mp c input) t)))
                      (%run-with-dfa t   (lambda () (and (funcall mp c input) t))))))))))))

;;; ===================================================================
;;; Guard 15 — steady-state matching on :thompson allocates NOTHING
;;; ===================================================================
;;;
;;; Review F2 (2026-08-20): commit 15354d6 reported 0 bytes/call, and
;;; the lazy DFA regressed it to 42.6 the SAME DAY — re-interning the
;;; start state per call — and the gate stayed green, because the
;;; property lived in a commit message. Guards pin answers; nothing
;;; pinned allocation. This does. It is gate-safe where a TIMING
;;; assertion would not be: GET-BYTES-CONSED counts allocation exactly
;;; and deterministically for a fixed code path, so zero means zero on
;;; any machine at any load. Its heap is settled by SETTLE-HEAP
;;; (test/harness.lisp, since internal record of 2026-12-06).

(defun allocation-region-bytes ()
  "The size of one allocation region, as this SBCL's collector has it:
   SB-VM:GENCGC-PAGE-BYTES, the page a thread's open region for small
   objects is carved from (32,768 on x86-64 here). GET-BYTES-CONSED moves
   when a region is closed, not per object: on this build 2,000 conses
   read 0 and 2,048 read 32,752 — one page, less its header. Read from
   the runtime rather than written down, so another platform's or
   build's page is right by construction."
  sb-vm:gencgc-page-bytes)

(defun steady-state-bytes-consed (label measure)
  "The bytes MEASURE, a thunk of some thousands of calls, conses from a
   settled heap (SETTLE-HEAP) — guard 15's one measurement, every cell's.

   THE RULE. A reading that is non-zero and NO LARGER THAN ONE
   ALLOCATION REGION (ALLOCATION-REGION-BYTES) is taken again, once,
   from a heap settled again, and the second reading is the answer. A
   line says so, with the first reading, so a rising rate shows in a
   gate log. A reading above one region is never taken again, and two
   readings within one region in a row are the second, non-zero: both
   fail a cell that expects 0.

   WHY. GET-BYTES-CONSED is process-global and moves a region at a time.
   Something outside the measured calls — a finalizer the collector
   queued, the runtime's own bookkeeping after a full GC — now and then
   closes one region inside the window, and the cell reads that region
   where the code under test consed nothing. Measured 2026-10-10 on
   x86-64 (WSL2, SBCL 2.6.9), main 4cf1f1f3, fresh images one at a time:
   3 of 50 run alone and 0 of 50 after the engine-gap suite and every
   earlier guard; always the first cell, always one region (32,704,
   32,736, 32,768 bytes). Nothing in the measured code changes between
   such a reading and the next image's 0.

   WHAT IT CANNOT HIDE. A real per-call cost: one cons added to each of
   the first cell's 10,000 passes read 131,008 bytes, four regions, and
   failed on the first reading with no second taken. Nor a cost that
   recurs: one region's worth of conses inside every measurement read
   32,752 twice running and failed every cell. What one re-measurement
   forgives is a single region, once: the same conses inside the first
   measurement only passed, with the line printed; two regions' worth
   there (65,504) failed outright (all four measured 2026-10-10).

   A cell that compares two readings instead of expecting 0 (the scan
   cell) measures through here too, but its megabytes are above the
   bound and are never taken again."
  (flet ((reading ()
           (settle-heap)
           (let ((before (sb-ext:get-bytes-consed)))
             (funcall measure)
             (- (sb-ext:get-bytes-consed) before))))
    (let ((first (reading)))
      (cond ((and (plusp first) (<= first (allocation-region-bytes)))
             (format t "~&  guard15 re-measured ~a: the first reading was ~:d bytes, within one allocation region (~:d)~%"
                     label first (allocation-region-bytes))
             (reading))
            (t first)))))

(defun test-guard-thompson-zero-alloc ()
  (let ((re (find-package "HEDDLE")))
    (if (null re)
        (check "guard15 regex package present" t t)
        (let* ((cf (find-symbol "COMPILE-XPATH-REGEX" re))
               (mp (find-symbol "XPATH-REGEX-MATCH-P" re))
               (bv (find-symbol "*REGEX-BACKEND*" re)))
          (progv (list bv) (list :thompson)
            (let ((c (funcall cf "^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$")))
              ;; Warm up: build the DFA states and any lazy scratch.
              (dotimes (i 50)
                (funcall mp c "2026-08-20")
                (funcall mp c "not-a-date"))
              ;; REP COUNT IS LOAD-BEARING, found the hard way: the
              ;; first cut used 400 calls and PASSED against F2's
              ;; reintroduced fault (42.6 bytes/call, plainly visible
              ;; to a 20,000-rep probe). GET-BYTES-CONSED advances at
              ;; allocation-REGION granularity in SBCL, so ~17KB of
              ;; real consing hid inside the open region and read as
              ;; zero. 20,000 calls puts a genuine leak near a
              ;; megabyte — unmissable — while a truly zero-allocation
              ;; path still reads exactly 0. The GC call closes the
              ;; current region so the baseline is clean
              ;; (STEADY-STATE-BYTES-CONSED, which also says what a
              ;; reading of one region is and is not).
              (check "guard15 steady-state match-p conses zero bytes"
                     0 (steady-state-bytes-consed
                        "steady-state match-p"
                        (lambda ()
                          (dotimes (i 10000)
                            (funcall mp c "2026-08-20")
                            (funcall mp c "not-a-date"))))))
            ;; Captures (regex-engine C1). The rows live in the borrowed
            ;; simulation, allocated once; a grouped pattern must not
            ;; allocate per call on either path — the DFA (anchored match-p
            ;; carries no rows) or THOMPSON-RUN (unanchored match-p, which
            ;; copies rows and conses only a hit's group vector — never
            ;; reached by match-p). The group-free run is the control that
            ;; the row machinery costs nothing when W = 0.
            (dolist (case '(("^([0-9]{4})-([0-9]{2})-([0-9]{2})$" "2026-08-20" "grouped, anchored (DFA)")
                            ("[0-9]{4}-[0-9]{2}"                 "on 2026-08-20" "group-free, unanchored (THOMPSON-RUN)")
                            ("([0-9]{4})-([0-9]{2})"             "on 2026-08-20" "grouped, unanchored (THOMPSON-RUN)")))
              (destructuring-bind (pattern input label) case
                (let ((c (funcall cf pattern)))
                  ;; Warm to STEADY STATE, as the P1 `bytes' cell below
                  ;; does and for the same reason: heddle builds a regex's
                  ;; search machinery once it has searched *DFA-WARM-WORK*
                  ;; characters (4,096). These 50 pairs search 1,250, so
                  ;; the build fell inside the measured loop, at about the
                  ;; 164th pair, and closed one allocation region there.
                  ;; Measured 2026-10-12 on heddle 102101b, fresh images:
                  ;; the grouped, unanchored cell's first reading was
                  ;; 32,768 bytes in 60 of 60 (alone and after the other
                  ;; cells, with the tracked search on and off), and 0 in
                  ;; 9 of 9 once the warm-up was 200 pairs or more. Bound
                  ;; to 0 by name: a heddle without warm-up has no such
                  ;; variable.
                  (let ((warm (find-symbol "*DFA-WARM-WORK*" "HEDDLE")))
                    (progv (if warm (list warm) '()) (if warm (list 0) '())
                      (dotimes (i 50) (funcall mp c input) (funcall mp c "no date here"))))
                  (check (format nil "guard15 match-p conses zero bytes: ~a" label)
                         0 (steady-state-bytes-consed
                            label
                            (lambda ()
                              (dotimes (i 10000)
                                (funcall mp c input)
                                (funcall mp c "no date here"))))))))
            ;; P1 (regex-engine C6): NAMES COST NOTHING PER MATCH. A named
            ;; pattern and its unnamed twin compile to the same program — row
            ;; width and marker arrays — so match-p conses nothing and scan
            ;; conses exactly what the twin's does.
            (let ((cs (find-symbol "COMPILE-SEXP-REGEX" re)))
              (when cs
                (flet ((tree (named)
                         (flet ((group (name body) (if named (list :named-register name body) (list :register body))))
                           `(:sequence :modeless-start-anchor
                                       ,(group 'y '(:greedy-repetition 4 4 :digit-class)) "-"
                                       ,(group 'm '(:greedy-repetition 2 2 :digit-class)) "-"
                                       ,(group 'd '(:greedy-repetition 2 2 :digit-class))
                                       :modeless-end-anchor-no-newline))))
                  (let* ((named (funcall cs (tree t)))
                         (twin (funcall cs (tree nil)))
                         (prog (find-symbol "COMPILED-THOMPSON-REGEX-PROGRAM" re)))
                    (check "guard15 P1: a named pattern compiles to its unnamed twin's program"
                           t
                           (let ((a (funcall prog named)) (b (funcall prog twin)))
                             (and (= (funcall (find-symbol "TP-ROW-WIDTH" re) a) (funcall (find-symbol "TP-ROW-WIDTH" re) b))
                                  (every (lambda (accessor)
                                           (equalp (funcall (find-symbol accessor re) a)
                                                   (funcall (find-symbol accessor re) b)))
                                         '("TP-GROUP-OPEN" "TP-GROUP-CLOSE" "TP-CLOSE-BASE"))
                                  t)))
                    (dotimes (i 50) (funcall mp named "2026-08-20") (funcall mp named "not-a-date"))
                    (check "guard15 P1: match-p on a NAMED grouped pattern conses zero bytes"
                           0 (steady-state-bytes-consed
                              "P1 named match-p"
                              (lambda ()
                                (dotimes (i 10000) (funcall mp named "2026-08-20") (funcall mp named "not-a-date")))))
                    (let ((sc (find-symbol "XPATH-REGEX-SCAN" re)))
                      (flet ((bytes (c)
                               ;; Warm to STEADY STATE: heddle builds a
                               ;; regex's search machinery once it has
                               ;; searched *DFA-WARM-WORK* characters
                               ;; (4,096), past 50 calls of 10. A fresh
                               ;; twin otherwise warmed INSIDE the loop
                               ;; below, and its one-time build tipped
                               ;; GET-BYTES-CONSED by a 64 KB region's
                               ;; 16-byte tail (2026-10-09, heddle
                               ;; 21fc52a: 2,817,376 vs 2,817,360 — a
                               ;; build, not a per-call cost). Bound to 0
                               ;; by name: a heddle without warm-up has
                               ;; no such variable.
                               (let ((warm (find-symbol "*DFA-WARM-WORK*" "HEDDLE")))
                                 (progv (if warm (list warm) '()) (if warm (list 0) '())
                                   (dotimes (i 50) (funcall sc c "2026-08-20"))))
                               (steady-state-bytes-consed
                                "P1 scan"
                                (lambda () (dotimes (i 20000) (funcall sc c "2026-08-20"))))))
                        (check "guard15 P1: scan conses the same bytes named as unnamed"
                               (bytes twin) (bytes named))))))))
            ;; The lexer door (regex-engine C3): a group-free token costs one
            ;; DFA walk and allocates nothing, on strings and on bytes; a
            ;; grouped pattern asked for :CAPTURES NIL is the same walk. 4,000
            ;; passes of five tokens: guard 15's 20,000-call floor.
            (let* ((lt (find-symbol "LEX-TOKEN" re))
                   (lr (find-symbol "LEX-TOKEN-RANGE" re))
                   (machine (and lt (funcall (find-symbol "COMPILE-TAGGED-ALTERNATION" re)
                                             '((:num . "^(?:([0-9]+)(?:\\.([0-9]+))?)")
                                               (:id . "^(?:[A-Za-z_][A-Za-z0-9_]*)")
                                               (:ws . "^(?:[ ]+)")))))
                   (text "count 12.5 xs")
                   (bytes (sb-ext:string-to-octets text :external-format :utf-8)))
              (when lt
                (flet ((lex-all (captures)
                         (let ((pos 0))
                           (loop while (< pos (length text))
                                 do (multiple-value-bind (tag end)
                                        (funcall lt machine text :start pos :captures captures)
                                      (declare (ignore tag))
                                      (setf pos end)))))
                       (lex-all-bytes ()
                         (let ((pos 0))
                           (loop while (< pos (length bytes))
                                 do (multiple-value-bind (tag end)
                                        (funcall lr machine bytes pos (length bytes) :captures nil)
                                      (declare (ignore tag))
                                      (setf pos end))))))
                  (dotimes (i 50) (lex-all nil) (lex-all-bytes))
                  (check "guard15 lex-token conses zero bytes: every token, :captures nil"
                         0 (steady-state-bytes-consed
                            "lex-token" (lambda () (dotimes (i 4000) (lex-all nil)))))
                  (check "guard15 lex-token-range conses zero bytes: every token, :captures nil"
                         0 (steady-state-bytes-consed
                            "lex-token-range" (lambda () (dotimes (i 4000) (lex-all-bytes)))))))))))))

;;; ===================================================================
;;; Guard 16 — the DFA budget bounds the REACHABLE GRAPH, not the table
;;; ===================================================================
;;;
;;; docs/lazy-dfa-scope.md's D4 promises that a pattern whose working
;;; set exceeds the cap "degrades toward NFA speed rather than failing
;;; or growing without bound". Stage D reported that prediction as
;;; "verified DIRECTLY" — and verified the wrong quantity. It checked
;;; (HASH-TABLE-COUNT table), which CLRHASH trivially keeps under the
;;; cap by construction, while the thing that actually consumes memory
;;; is the state graph reachable from the cached root: every DFA-STATE
;;; holds its successors in its own transition cache, so a pinned root
;;; keeps everything ever walked alive and CLRHASH frees only what the
;;; root cannot reach.
;;;
;;; Measured 2026-08-20 on ^(?:[ab]*a[ab]{11})$ (the classic
;;; k-from-the-end family, ~2^11 DFA states): table 493 against a cap
;;; of 512 — passing the old check with room to spare — while 62,445
;;; states stayed reachable and 140 MB was retained. After re-rooting
;;; on clear: 100 states, 63.5 MB.
;;;
;;; So this guard walks the graph. A table-count assertion cannot fail
;;; in the direction that matters, which makes it worse than no check —
;;; it reads like coverage.

(defun %dfa-graph-size (start ascii-fn extra-fn)
  "Distinct DFA-STATE objects reachable from START through the cached
   transitions — what a running matcher can still get to, whatever the
   intern table currently holds."
  (let ((seen (make-hash-table :test 'eq))
        (queue (list start)))
    (loop while queue
          do (let ((s (pop queue)))
               (when (and s (not (eq s :dead)) (not (eq s :unbuilt))
                          (not (gethash s seen)))
                 (setf (gethash s seen) t)
                 (let ((a (funcall ascii-fn s)))
                   (dotimes (i (length a))
                     (let ((n (svref a i)))
                       (when (and n (not (eq n :unbuilt)) (not (eq n :dead)))
                         (push n queue)))))
                 (loop for rest on (funcall extra-fn s) by #'cddr
                       for v = (second rest)
                       do (when (and v (not (eq v :unbuilt)) (not (eq v :dead)))
                            (push v queue))))))
    (hash-table-count seen)))

(defun test-guard-dfa-budget-bounds-graph ()
  (let ((re (find-package "HEDDLE")))
    (if (null re)
        (check "guard16 regex package present" t t)
        (let ((cf (find-symbol "COMPILE-XPATH-REGEX" re))
              (mp (find-symbol "XPATH-REGEX-MATCH-P" re))
              (bv (find-symbol "*REGEX-BACKEND*" re))
              (start-fn (find-symbol "COMPILED-THOMPSON-REGEX-DFA-START" re))
              (budget-fn (find-symbol "COMPILED-THOMPSON-REGEX-DFA-BUDGET" re))
              (ascii-fn (find-symbol "DFAS-ASCII" re))
              (extra-fn (find-symbol "DFAS-EXTRA" re)))
          (if (not (and cf mp bv start-fn budget-fn ascii-fn extra-fn))
              (check "guard16 DFA internals present" t t)
              (progv (list bv) (list :thompson)
                (let ((c (funcall cf "^(?:[ab]*a[ab]{11})$"))
                      (seed 12345))
                  (flet ((nxt ()
                           (setf seed (mod (+ (* seed 1103515245) 12345)
                                           2147483648))))
                    ;; Deterministic pseudo-random drive: the point is
                    ;; to visit MANY distinct state-sets, and a fixed
                    ;; seed keeps the guard reproducible.
                    (dotimes (i 3000)
                      (let* ((len (+ 20 (mod (nxt) 20)))
                             (s (make-string len)))
                        (dotimes (j len)
                          (setf (char s j)
                                (if (evenp (ash (nxt) -8)) #\a #\b)))
                        (funcall mp c s))))
                  (let* ((budget (funcall budget-fn c))
                         (start (funcall start-fn c))
                         (reach (if start
                                    (%dfa-graph-size start ascii-fn extra-fn)
                                    0)))
                    ;; 2x the cap is deliberately loose — a match in
                    ;; flight when the clear fires legitimately keeps
                    ;; its own path alive. The fault this catches
                    ;; overshot by 122x, so the slack costs nothing.
                    (check "guard16 budget bounds the reachable DFA graph"
                           t (<= reach (* 2 budget)))))))))))

;;; ===================================================================
;;; Guard 17 — shared compiled regexes are safe under concurrent use
;;; ===================================================================
;;;
;;; W2(f) of docs/regex-auto-routing-scope.md. Compiled regexes are
;;; GLOBALLY MEMOISED, so every mutable thing hanging off one — the
;;; borrowed simulation, the decode scratch, the DFA intern table and
;;; its per-state transition caches — is shared by every caller in the
;;; image the moment two of them run at once.
;;;
;;; What this guard is worth, stated honestly: a racy PASS proves less
;;; than a racy FAIL. It cannot prove thread-safety; it catches
;;; regressions of the GROSS kind, which is what the real bugs here
;;; were. Calibration, measured by reverting each fix in turn:
;;;
;;;   - the scratch race (%GROW-SCRATCH handing one mutable string to
;;;     concurrent decoders): 60,757 wrong answers in 320,000 calls —
;;;     a ~19% error rate, caught within the first handful of
;;;     iterations every run.
;;;   - the %DFA-TRANSITION return-then-read: 1 in 40,000 — real, but
;;;     narrow enough that this guard would not reliably catch it. Said
;;;     out loud rather than implied away: guard 17 is a floor under
;;;     category (a), not a proof about category (d).
;;;   - the missing RELEASE on every borrow-return (2026-08-23): the
;;;     CAS borrow acquires, but the return was a plain SETF, so on
;;;     arm64 the owner's last stores into the sim or scratch could
;;;     land AFTER the next borrower took them. This guard caught it
;;;     ONCE — 1 wrong in 12,000 on the range entry, the only check
;;;     here that reaches THOMPSON-RUN rather than the DFA — in a cold
;;;     clone gate while another SBCL loaded the machine, then passed
;;;     3/3 isolated re-runs. It is NOT noise: reproduced at 26 wrong
;;;     in 128,000,000 (two SBCLs, 16 matchers + 24 memory-thrashers
;;;     each, Apple M5 Max) and 0 in 192,000,000 with %PUBLISH's
;;;     barrier (src/regex/thompson.lisp). At 4x3000 this guard sees
;;;     that class only under external load; a single failure of the
;;;     range-entry check is a finding to chase, not a flake to re-run.
;;;
;;; Iteration counts are sized so the (a)-class fault fails on every
;;; run rather than most runs, while keeping the guard under a second.

#+sb-thread
(defun %hammer (n-threads iters thunk)
  "Run THUNK (an index -> boolean-correct fn) on N-THREADS concurrently,
   returning the total number of WRONG answers observed."
  (let ((bad 0)
        (lock (sb-thread:make-mutex)))
    (let ((threads
            (loop for k from 0 below n-threads
                  collect (sb-thread:make-thread
                           (lambda ()
                             (let ((local 0))
                               (dotimes (i iters)
                                 (unless (funcall thunk i)
                                   (incf local)))
                               (when (plusp local)
                                 (sb-thread:with-mutex (lock)
                                   (incf bad local)))))))))
      (mapc #'sb-thread:join-thread threads))
    bad))

(defun test-guard-shared-regex-thread-safety ()
  #-sb-thread
  (check "guard17 SBCL built without threads — not applicable" t t)
  #+sb-thread
  (let ((re (find-package "HEDDLE")))
    (if (null re)
        (check "guard17 regex package present" t t)
        (let* ((cf (find-symbol "COMPILE-XPATH-REGEX" re))
               (ct (find-symbol "COMPILE-TAGGED-ALTERNATION" re))
               (mp (find-symbol "XPATH-REGEX-MATCH-P" re))
               (mr (find-symbol "XPATH-REGEX-MATCH-RANGE-P" re))
               (ma (find-symbol "MATCH-TAGGED-ALL" re))
               (bv (find-symbol "*REGEX-BACKEND*" re)))
          (progv (list bv) (list :thompson)
            (let* ((date (funcall cf "^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$"))
                   (fused (funcall ct '((:date . "^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$")
                                        (:int  . "^(?:[-+]?[0-9]+)$")
                                        (:bool . "^(?:true|false)$")
                                        (:name . "^(?:[A-Za-z_][A-Za-z0-9_.-]*)$"))))
                   ;; Two lengths, so a torn shared buffer flips the
                   ;; verdict rather than coincidentally still parsing.
                   (good (sb-ext:string-to-octets "2026-08-20"
                                                  :external-format :utf-8))
                   (bad  (sb-ext:string-to-octets "xxxxxxxxxxxxxxxxxxxx"
                                                  :external-format :utf-8)))
              ;; (1) the range entry — where the 19%-error scratch race
              ;;     lived, and the only check here that runs the NFA
              ;;     simulation (the other two take the DFA), so the
              ;;     borrow/return protocol is exercised by THIS one.
              (check "guard17 range entry: shared compiled regex, 4x3000 concurrent"
                     0 (%hammer 4 3000
                                (lambda (i)
                                  (let* ((g (evenp i))
                                         (buf (if g good bad)))
                                    (eq (and (funcall mr date buf 0 (length buf)) t)
                                        g)))))
              ;; (2) whole-string match-p on one shared object
              (check "guard17 match-p: shared compiled regex, 4x3000 concurrent"
                     0 (%hammer 4 3000
                                (lambda (i)
                                  ;; NB "2026-13-99" would MATCH — the
                                  ;; pattern is a shape, not a calendar.
                                  ;; The guard caught that mistake on
                                  ;; its first run, which is at least
                                  ;; one direction of non-vacuity for
                                  ;; free.
                                  (let* ((g (evenp i))
                                         (s (if g "2026-08-20" "2026-1x-99")))
                                    (eq (and (funcall mp date s) t) g)))))
              ;; (3) tagged queries, which exercise the intern table and
              ;;     the per-state tag masks concurrently
              (check "guard17 match-tagged-all: shared fused program, 4x2000 concurrent"
                     0 (%hammer 4 2000
                                (lambda (i)
                                  (let* ((k (mod i 4))
                                         (s (nth k '("2026-08-20" "-42" "true" "zz_name")))
                                         (want (nth k '((:date) (:int) (:bool :name)
                                                        (:name)))))
                                    (equal (funcall ma fused s) want)))))
              ;; (3b) CAPTURE ROWS (regex-engine C1): grouped SCAN on one
              ;;      shared object, asserting group VALUES. The rows live
              ;;      in the borrowed simulation and the numbered vector is
              ;;      built before it is published back; a torn row reads as
              ;;      another input's digits, which the two date values make
              ;;      visible in every group.
              (let ((grouped (funcall cf "^([0-9]{4})-([0-9]{2})-([0-9]{2})$"))
                    (sc (find-symbol "XPATH-REGEX-SCAN" re))
                    (mg (find-symbol "MATCH-RESULT-GROUPS" re)))
                (check "guard17 grouped scan: shared compiled regex, 4x3000 concurrent, group values"
                       0 (%hammer 4 3000
                                  (lambda (i)
                                    (let* ((g (evenp i))
                                           (s (if g "2026-08-20" "1999-12-31"))
                                           (m (funcall sc grouped s)))
                                      (and m
                                           (equal (coerce (subseq (funcall mg m) 1) 'list)
                                                  (if g
                                                      '((0 . 4) (5 . 7) (8 . 10))
                                                      '((0 . 4) (5 . 7) (8 . 10))))
                                           ;; same offsets for both shapes, so
                                           ;; also check the TEXT they cover
                                           (string= (subseq s (car (svref (funcall mg m) 1))
                                                            (cdr (svref (funcall mg m) 1)))
                                                    (if g "2026" "1999"))))))))
              ;; (3c) THE LEXER DOOR (regex-engine C3): LEX-TOKEN-RANGE on one
              ;;      shared machine, asserting tag, byte end and group VALUES.
              ;;      It borrows three things — the DFA's transition caches, the
              ;;      decode scratch and the simulation for the capture pass —
              ;;      and two numbers of different lengths make a torn scratch
              ;;      or row visible as the other token's digits.
              (let ((lr (find-symbol "LEX-TOKEN-RANGE" re)))
                (when lr
                  (let* ((machine (funcall ct '((:num . "^(?:([0-9]+)(?:\\.([0-9]+))?)")
                                                (:id . "^(?:[a-z]+)"))))
                         (short (sb-ext:string-to-octets "7.25 x" :external-format :utf-8))
                         (long (sb-ext:string-to-octets "123456.5 x" :external-format :utf-8)))
                    (check "guard17 lex-token-range: shared tagged machine, 4x3000 concurrent, group values"
                           0 (%hammer 4 3000
                                      (lambda (i)
                                        (let ((g (evenp i)))
                                          (multiple-value-bind (tag byte-end chars groups)
                                              (funcall lr machine (if g short long) 0
                                                       (length (if g short long)))
                                            (and (eq tag :num)
                                                 (= byte-end chars (if g 4 8))
                                                 (equalp groups
                                                         (if g
                                                             #(nil (0 . 1) (2 . 4))
                                                             #(nil (0 . 6) (7 . 8)))))))))))))
              ;; (3d) BINDING BY NAME (regex-engine C6): WITH-CAPTURES in a
              ;;      compiled function whose pattern is a LOAD-TIME-VALUE — one
              ;;      compiled object shared by every caller — asserting the
              ;;      values, two dates so a torn row shows the other's digits.
              (let ((wc (find-symbol "WITH-CAPTURES" re)))
                (when wc
                  (let ((fn (let ((*error-output* (make-broadcast-stream)))
                              (compile nil `(lambda (s)
                                              (,wc ((year #'parse-integer) month)
                                                   ('(:sequence (:named-register year (:greedy-repetition 4 4 :digit-class))
                                                      "-" (:named-register month (:greedy-repetition 2 2 :digit-class)))
                                                    s)
                                                (list year month)))))))
                    (check "guard17 with-captures: one shared compiled pattern, 4x3000 concurrent, values"
                           0 (%hammer 4 3000
                                      (lambda (i)
                                        (let ((g (evenp i)))
                                          (equal (funcall fn (if g "on 2026-09-15" "at 1999-12-31"))
                                                 (if g '(2026 "09") '(1999 "12"))))))))))
              ;; (4) first-touch contention: many threads racing to
              ;;     build the intern TABLE itself on a cold object
              (let ((cold (funcall ct '((:date . "^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$")
                                        (:int  . "^(?:[-+]?[0-9]+)$")))))
                (check "guard17 cold-object first-touch: 12 threads, one shared table"
                       0 (%hammer 12 1
                                  (lambda (i)
                                    (declare (ignore i))
                                    (equal (funcall ma cold "2026-08-20")
                                           '(:date))))))))))))

;;; ===================================================================
;;; Guard 18 — :AUTO routing changes latency, never an answer
;;; ===================================================================
;;;
;;; W1 of docs/regex-auto-routing-scope.md made :AUTO the DEFAULT value
;;; of *REGEX-BACKEND*, so this is the one guard standing between a
;;; routing mistake and EVERY regex user in the engine. Since C4
;;; (docs/pike-vm-scope.md D10) routing has TWO tables, chosen by
;;; *AUTO-FALLBACK-BACKEND*: with :pcre2 (the library loads) :thompson
;;; takes only the anchored group-free shapes it is faster on; with a
;;; backtracking fallback it takes everything it can express except a
;;; capture F&O §5.6.1.3 leaves implementation-dependent. Both tables are
;;; checked in every image, each bound explicitly, so an image WITH the
;;; library still proves the table it would use WITHOUT it.
;;;
;;; (a) ANSWER PARITY against the fallback, per table, on every query shape
;;;     — match-p, replace with $0 and with $1, split (value or error), and
;;;     scan's group vector. Routing is only ever a latency change.
;;; (b) THE INVARIANTS, per table, stated rather than sampled: what may and
;;;     may not reach :thompson, and why (the REASON keyword).
;;; (c) THE CONFIGURATION: the image's fallback is :pcre2 exactly when
;;;     the library loads, and the zone predicate's own cells.
;;;
;;; Why both (a) and (b): (a) alone is a sample, (b) alone permits a correct
;;; table feeding a broken engine. Neither implies the other.

(defparameter *routing-parity-patterns*
  '(("^(?:[-+]?[0-9]+)$") ("^(?:[0-9]{4}-[0-9]{2}-[0-9]{2})$") ("^(?:true|false)$")
    ("^(?:[A-Za-z_][A-Za-z0-9_.-]*)$") ("^(?:a|b)+$") ("^(?:.*)$")
    ("[0-9]+") ("a.c") ("^(a)(b)$") ("^(a+)$") ("^abc$")
    ;; routed, with a loop over a nullable body: fn:replace answered "<ac>"
    ;; here until :loop-back (2026-09-14)
    ("^a(?:b*|c)*") ("^a(?:b*|c)+") ("^x(?:y?|z)*")
    ;; grouped and unanchored: :thompson under a backtracking fallback
    ("([0-9]+)-([0-9]+)") ("(a|ab)(c|bcd)(d*)") ("(?:(a)|b)+") ("([a-c])\\1")
    ;; the capture zone: stays on the fallback in both tables
    ("(a*)+") ("(?:(a)|b?)*")
    ;; multiline: :thompson under a backtracking fallback
    ("^([a-z]+)$" :multiline t) ("^a" :multiline t))
  "Patterns (with compile flags) guard 18 compares :AUTO against the fallback on.")

(defparameter *routing-parity-inputs*
  '("2026-08-20" "-42" "true" "false" "abc" "ab" "" "123" "a1c" "element-name"
    "+7" "xyz" "aaa" "2026-08" "a-b-c" "ac" "acc" "xzz" "12-34 x 5-6" "abcd"
    "aa" "ba" (format nil "ab~%cd")))

(defun %routing-parity-bad (sym fallback)
  "Disagreements between :AUTO and FALLBACK, with *AUTO-FALLBACK-BACKEND*
   bound to FALLBACK, over every pattern, input and query shape."
  (let ((bad 0) (examples '()))
    (progv (list (funcall sym "*AUTO-FALLBACK-BACKEND*")) (list fallback)
      (dolist (spec *routing-parity-patterns*)
        (destructuring-bind (p &rest flags) spec
          (flet ((compiled (backend)
                   (progv (list (funcall sym "*REGEX-BACKEND*")) (list backend)
                     (apply (funcall sym "COMPILE-XPATH-REGEX") p flags)))
                 (answers (c input)
                   (flet ((try (thunk)
                            (handler-case (funcall thunk) (error () :error))))
                     (list (try (lambda () (and (funcall (funcall sym "XPATH-REGEX-MATCH-P") c input) t)))
                           (try (lambda () (funcall (funcall sym "XPATH-REGEX-REPLACE-ALL") c input "<$0>")))
                           (try (lambda () (funcall (funcall sym "XPATH-REGEX-REPLACE-ALL") c input "[$1]")))
                           (try (lambda () (funcall (funcall sym "XPATH-REGEX-SPLIT") c input)))
                           (try (lambda ()
                                  (let ((m (funcall (funcall sym "XPATH-REGEX-SCAN") c input)))
                                    (and m (coerce (funcall (funcall sym "MATCH-RESULT-GROUPS") m)
                                                   'list)))))))))
            (let ((auto (compiled :auto)) (base (compiled fallback)))
              (dolist (input *routing-parity-inputs*)
                (let ((input (if (stringp input) input (eval input))))
                  (unless (equal (answers auto input) (answers base input))
                    (incf bad)
                    (when (< (length examples) 3)
                      (push (list p input (answers auto input) (answers base input))
                            examples))))))))))
    (values bad examples)))

(defun test-guard-auto-routing ()
  ;; ONE table since 2026-09-24: the :pcre2 adapter and its table are gone
  ;; (narrative heddle-delegation-no-pcre2-2026-09). This guard used to
  ;; open with `(null PCRE2-LIBRARY-AVAILABLE-P)' as its presence test —
  ;; left as it was, the removal would have shrunk the whole guard to one
  ;; stub check that reads green.
  (let* ((re (find-package "HEDDLE"))
         (sym (lambda (name) (and re (find-symbol name re)))))
    (if (or (null re) (null (funcall sym "REGEX-ROUTING-INFO")))
        (check "guard18 routing API present" nil t)
        (flet ((route (pattern &rest flags)
                 (progv (list (funcall sym "*AUTO-FALLBACK-BACKEND*")) (list :native)
                   (multiple-value-list (apply (funcall sym "REGEX-ROUTING-INFO") pattern flags)))))
          ;; (a) parity against the fallback
          (multiple-value-bind (bad examples) (%routing-parity-bad sym :native)
            (check (format nil "guard18 :auto agrees with the :native fallback on every query shape~@[ ~s~]"
                           examples)
                   0 bad))
          ;; (b) the table: no grouped pattern reaches the backtracker while
          ;; :thompson can express it
          (dolist (row '(("^(a)(b)$"          (:thompson :linear-time))
                         ("([0-9]+)-([0-9]+)" (:thompson :linear-time))
                         ("(?:(a)|b)+"        (:thompson :linear-time))
                         ("[0-9]+"            (:thompson :linear-time))
                         ("^(?:[-+]?[0-9]+)$" (:thompson :linear-time))
                         ("(a*)+"             :capture-zone)
                         ("(?:(a)+)*"         :capture-zone)
                         ("(a?)+"             :capture-zone)
                         ("(a*)*b"            :capture-zone)
                         ("(a)\\1"          (:native :backreferences))
                         ("a*(?:b*)*"         (:thompson :linear-time))))
            ;; A capture zone goes to :thompson with EXACT captures where
            ;; heddle has a bounded backtracker (*BOUNDED-CAPTURE-ZONES*),
            ;; to the :native backtracker otherwise; either way the
            ;; captures are the backtracker's. With the flag present, NIL
            ;; must restore the :native row, so the flag is falsified too.
            (destructuring-bind (p expected) row
              (let* ((flag (funcall sym "*BOUNDED-CAPTURE-ZONES*"))
                     (bounded (and flag (boundp flag) (symbol-value flag)))
                     (want (if (eq expected :capture-zone)
                               (list (if bounded :thompson :native) :capture-zone)
                               expected)))
                (check (format nil "guard18 ~s routes ~s" p want) want (route p))
                (when (and bounded (eq expected :capture-zone))
                  (check (format nil "guard18 ~s routes (:NATIVE :CAPTURE-ZONE) with *bounded-capture-zones* NIL" p)
                         '(:native :capture-zone)
                         (progv (list flag) (list nil) (route p)))))))
          (check "guard18 multiline with groups is routed to :thompson"
                 '(:thompson :linear-time) (route "^([a-z]+)$" :multiline t))
          ;; :EXPANSION — :thompson unrolls counted repetition; QT3
          ;; cbcl-matches-038 (`a{2147483647}`, expected false) exhausted a 3 GB
          ;; heap in the no-PCRE2 image before this rule (2026-09-15). Since
          ;; internal record of 2026-11-15 (decision of 2026-11-15) :native counts a large repetition and
          ;; :auto sends it there, not to :ppcre, whose matcher recursed
          (check "guard18 an unrolling-sized count goes to an engine that counts (:native)"
                 '((:native :expansion) (:native :expansion))
                 (list (route "a{2147483647}") (route "^(?:(?:[0-9]{1,1000}){1,1000})$")))
          (check "guard18 an XSD-sized count still routes by the table"
                 '(:thompson :linear-time) (route "^(?:[a-z]{1,1000})$"))
          (check "guard18 :thompson refuses an unrolling-sized count, :native counts it, neither exhausts the heap"
                 '(:refused :compiled)
                 (mapcar (lambda (backend)
                           (handler-case (progn (funcall (funcall sym "COMPILE-XPATH-REGEX-WITH-BACKEND")
                                                         backend "a{2147483647}")
                                                :compiled)
                             (error () :refused)))
                         '(:thompson :native)))
          (check "guard18 a backreference never reaches :thompson"
                 :native (first (route "(a)\\1")))
          ;; (b') the engines the table leans on, on the QT3 cases that found
          ;; them: each was answered by :pcre2 in every image with the library,
          ;; so no parity comparison could see it (C4, 2026-09-15)
          (flet ((engine (backend pattern &rest flags)
                   (apply (funcall sym "COMPILE-XPATH-REGEX-WITH-BACKEND") backend pattern flags)))
            (check "guard18 :native matches a backreference case-insensitively under i (K2-MatchesFunc-17)"
                   t (and (funcall (funcall sym "XPATH-REGEX-MATCH-P")
                                   (engine :native "(a)\\1" :case-insensitive t) "aA")
                          t))
            (dolist (backend '(:native :thompson))
              (check (format nil "guard18 ~(~s~) multiline `^` does not match after a trailing newline (fn-matches-26)" backend)
                     nil (and (funcall (funcall sym "XPATH-REGEX-MATCH-P")
                                       (engine backend "^$" :multiline t)
                                       (format nil "abcd~%defg~%"))
                              t))
              (check (format nil "guard18 ~(~s~) compiles a one-character q-flag pattern (fn-tokenize-31)" backend)
                     '("abc" "def" "gh")
                     (handler-case (funcall (funcall sym "XPATH-REGEX-SPLIT")
                                            (engine backend "." :quote t) "abc.def.gh")
                       (error (e) (princ-to-string e))))))
          (dolist (backend '(:native :thompson))
            (check (format nil "guard18 ~(~s~) knows the XSD block spelling IsArabicPresentationForms-A (regex-syntax-0291)" backend)
                   t (and (funcall (funcall sym "XPATH-REGEX-MATCH-P")
                                   (funcall (funcall sym "COMPILE-XPATH-REGEX-WITH-BACKEND") backend
                                            "^\\p{IsArabicPresentationForms-A}+$")
                                   (coerce (list (code-char #xFB50) (code-char #xFDFF)) 'string))
                          t)))
          ;; (c) the configuration and the zone predicate
          (check "guard18 the image's fallback is :native"
                 :native (symbol-value (funcall sym "*AUTO-FALLBACK-BACKEND*")))
          (check "guard18 there is no :pcre2 backend — compiling on it is refused"
                 :refused
                 (handler-case (progn (funcall (funcall sym "COMPILE-XPATH-REGEX-WITH-BACKEND") :pcre2 "(a)")
                                      :compiled)
                   (error () :refused)))
          (dolist (row '(("(a*)+" t) ("(a?)+" t) ("(?:(a)+)*" t) ("(?:a*(b))+" t) ("(?:(a)|b?)*" t)
                         ("(a)*" nil) ("(?:(a)|b)+" nil) ("(a){2}" nil) ("(?:(a)?)?" nil)
                         ("a*(b)" nil) ("(?:a*)+" nil) ("(a)" nil)))
            (destructuring-bind (p expected) row
              (check (format nil "guard18 capture zone (F&O 5.6.1.3) ~s: ~a" p expected)
                     expected
                     (and (funcall (funcall sym "AST-CAPTURE-ZONE-P")
                                   (funcall (funcall sym "PARSE-REGEX") p))
                          t))))))))

;;; Guard 18, at every Unicode version (internal record of 2026-11-16, closing internal record of 2026-11-15's E1).
;;; cl-ppcre answers \p from its own tables: the version seam
;;; (src/text/heddle-unicode.lisp) reaches heddle's node tests, never
;;; cl-ppcre's. E1 was :AUTO sending a count past the NFA limit there
;;; (:EXPANSION, before decision of 2026-11-15), so unicode-90's fn-matches22 read
;;; U+0560 as Ll at 9.0.0. Each row of REGEX-ROUTING-INFO's table, built on
;;; \p{Ll}, is compiled through the engine's own door at every shipped
;;; version but the default and asked about U+0560 (Cn before 11.0): no
;;; route may reach :ppcre, and every answer must be the version's. The
;;; fallback is the image's, never bound here, so a fallback or table that
;;; sends a route to :ppcre is what this sees (internal record of 2026-11-16 s3-falsify.txt).

(defparameter *routing-version-shapes*
  '(("^\\p{Ll}$" t 1) ("^(\\p{Ll}*)+$" t 1) ("^(\\p{Ll}*)+$" nil 1) ("^(\\p{Ll})\\1$" t 2)
    ("^\\p{Ll}{25000}$" t 25000) ("^(?!\\P{Ll})\\p{Ll}$" t 1) ("^\\p{Ll}(?=\\p{Ll})" t 2))
  "(PATTERN CAPTURES COPIES): one per row of REGEX-ROUTING-INFO's table —
   :linear-time, :capture-zone with captures read and with none,
   :backreferences, :expansion, :lookaround, :trailing-lookahead — each
   asked of COPIES of U+0560.")

(defun test-guard-auto-routing-unicode-versions ()
  (let* ((sym (lambda (name package) (and (find-package package) (find-symbol name package))))
         ;; the installable versions, each answered from its installed pack
         ;; since the in-repo sets left (internal record of 2026-12-08 slice 3)
         (versions (funcall sym "+INSTALLABLE-UNICODE-VERSIONS+" "CL-XML-VOCABULARIES/TEXT"))
         (default (funcall sym "+DEFAULT-UNICODE-VERSION+" "CL-XML-VOCABULARIES/TEXT"))
         (compile-pattern (funcall sym "COMPILE-PATTERN" "CL-XML-VOCABULARIES/FN")))
    (if (not (and versions default compile-pattern (funcall sym "REGEX-ROUTING-INFO" "HEDDLE")))
        (check "guard18 the Unicode version seam and the engine's compile door present" nil t)
        (flet ((cells (version)
                 ;; (route class answer) for each shape under VERSION, at 4.0
                 ;; for the look-around rows
                 (progv (list (funcall sym "*UNICODE-VERSION*" "CL-XML-VOCABULARIES/TEXT")
                              (funcall sym "*LANGUAGE-VERSION*" "CL-XML-VOCABULARIES/COERCION-KERNEL"))
                     (list version :4.0)
                   (loop for (pattern captures copies) in *routing-version-shapes*
                         collect (let ((compiled (handler-case (funcall compile-pattern pattern ""
                                                                        :captures captures)
                                                   (error () nil))))
                                   (list (first (multiple-value-list
                                                 (funcall (funcall sym "REGEX-ROUTING-INFO" "HEDDLE")
                                                          pattern :captures captures)))
                                         (and compiled (class-name (class-of compiled)))
                                         (and compiled
                                              (funcall (funcall sym "XPATH-REGEX-MATCH-P" "HEDDLE") compiled
                                                       (make-string copies :initial-element (code-char #x0560)))
                                              t)))))))
          (let ((routes '()))
            (dolist (version (remove-if-not
                              (lambda (v)
                                ;; a version this host has no pack for: its two cells
                                ;; are skips naming the pack, not failures
                                (or (probe-file (funcall (funcall sym "PACK-FILE" "CL-XML-VOCABULARIES/TEXT") v
                                                         :directory (symbol-value (funcall sym "*UNICODE-PACK-DIRECTORY*"
                                                                                           "CL-XML-VOCABULARIES/TEXT"))))
                                    (let ((pack (format nil "Unicode pack unicode-~a.tsv (tools/ucd-tables.sh pack ~a)" v v)))
                                      (skip-check (format nil "guard18 at Unicode ~a no :auto route reaches :ppcre" v) pack)
                                      (skip-check (format nil "guard18 at Unicode ~a every :auto route answers U+0560 from the version (Cn before 11.0)" v) pack)
                                      nil)))
                              (symbol-value versions)))
              (let ((cells (cells version)))
                (push (mapcar #'first cells) routes)
                (unless (string= version (symbol-value default))
                  (check (format nil "guard18 at Unicode ~a no :auto route reaches :ppcre" version)
                         nil (loop for (route class) in cells
                                   for (pattern) in *routing-version-shapes*
                                   when (or (eq route :ppcre) (null class)
                                            (search "PPCRE" (symbol-name class)))
                                     collect (list pattern route class)))
                  (check (format nil "guard18 at Unicode ~a every :auto route answers U+0560 from the version (Cn before 11.0)"
                                 version)
                         nil (loop for (nil nil answer) in cells
                                   for (pattern) in *routing-version-shapes*
                                   unless (eq answer (>= (parse-integer version :junk-allowed t) 11))
                                     collect (list pattern answer))))))
            (check "guard18 :auto routes each row alike at every Unicode version"
                   1 (length (remove-duplicates routes :test #'equal))))))))

;;; ===================================================================
;;; Guard 19 — the two Unicode block tables cannot drift apart
;;; ===================================================================
;;;
;;; The block ranges exist twice: +UNICODE-BLOCK-RANGES+ in
;;; unicode.lisp as numeric pairs (what :native and :thompson match
;;; against) and *UNICODE-BLOCK-RANGES* in pcre2-ffi.lisp as PCRE2
;;; class strings (what :pcre2 translates to). The numeric table was
;;; DERIVED from the string one on 2026-08-20, so they agree today by
;;; construction — this guard is what keeps that true tomorrow.
;;;
;;; Deriving one from the other at load time would be better than a
;;; guard, but unicode.lisp loads BEFORE pcre2-ffi.lisp and the
;;; :pcre2 backend is the one currently answering these correctly;
;;; rewriting its literal table to a generated one is a change to
;;; working code with no test behind it. A drift check buys the same
;;; no-silent-divergence property at zero risk to that backend, which
;;; is the trade the +NAME-START-CHAR-RANGES+ comment argues for in
;;; the first place.

(defun test-guard-block-tables-agree ()
  ;; There is ONE block table since 2026-09-24: the :pcre2 adapter's
  ;; string copy (*UNICODE-BLOCK-RANGES*) left with it (narrative
  ;; heddle-delegation-no-pcre2-2026-09), so there is nothing left to
  ;; drift against. What stays checkable is the table's own shape: a
  ;; malformed range would silently widen or empty a \p{IsXxx}. No
  ;; external oracle fits — cl-unicode has TODAY's blocks, and this table
  ;; is XSD's Unicode 3.1 ranges by design (see +UNICODE-BLOCK-RANGES+).
  (let* ((re (find-package "HEDDLE"))
         (numeric (and re (find-symbol "+UNICODE-BLOCK-RANGES+" re))))
    (if (not (and numeric (boundp numeric)))
        (check "guard19 the block table is present" nil t)
        (let* ((table (symbol-value numeric))
               (ranges (sort (loop for (name . rs) in table
                                   append (loop for r in rs collect (list (car r) (cdr r) name)))
                             #'< :key #'first)))
          (check "guard19 the block table is not empty" t (> (length table) 50))
          (check "guard19 every block range runs forward"
                 '() (remove-if (lambda (r) (<= (first r) (second r))) ranges))
          ;; Two NAMES may share a range — XSD's pre-rename spellings sit
          ;; beside Unicode's (Greek / GreekandCoptic, CombiningMarksforSymbols,
          ;; PrivateUse over the three private-use areas) — but only the SAME
          ;; range: a partial overlap would make one block claim part of
          ;; another's code points.
          (check "guard19 block ranges overlap only as identical aliases"
                 '() (loop for (a b) on ranges
                           when (and b (<= (first b) (second a))
                                     (not (and (= (first a) (first b)) (= (second a) (second b)))))
                             collect (list (third a) (third b))))
          (check "guard19 no block name is written twice"
                 (length table)
                 (length (remove-duplicates (mapcar #'first table) :test #'string-equal)))))))

;;; ===================================================================
;;; Guard 20 — the reject machine is COMPLETE, and the wired
;;; composition agrees with the slow path
;;; ===================================================================
;;;
;;; docs/reject-machine-scope.md, stage C's OWN staging text: "a gate
;;; guard pinning corpus completeness lands here." Stage C shipped the
;;; wiring and the registered-benchmark win and did NOT ship the
;;; guard; stage D caught the omission — the differentials in tools/
;;; are run by hand, and a property verified only by hand is one
;;; regression away from being prose. This is that guard.
;;;
;;; Two properties, deliberately checked TOGETHER on the same inputs:
;;;
;;;   COMPLETENESS: slow path accepts => DEFINITELY-NOT-P returns NIL.
;;;     A violation is a WRONG ABSENCE — an item silently missing from
;;;     a :typed query result. This is the reject machine's one
;;;     dangerous direction (its accept-side twin fails safe).
;;;   COMPOSITION PARITY: CAPTURE-TYPED's exact fallback order
;;;     (BYTES->ATOMIC, then DEFINITELY-NOT-P, then STRING->ATOMIC)
;;;     agrees with STRING->ATOMIC alone. Both halves being correct in
;;;     isolation does not make the wiring correct — a demand routed
;;;     to the wrong branch would pass both isolated differentials.
;;;
;;; NON-VACUITY IS BUILT IN, every run: the numeric alphabet with `e`
;;; removed must produce a completeness violation on "1e5" (which the
;;; slow path accepts). If the seeded fault passes, the guard fails
;;; ITSELF as vacuous. Same construction as the stage-B differentials,
;;; inherited from guard 15's lesson.

(defun test-guard-reject-machine ()
  (let ((xs (find-package "CL-XML-VOCABULARIES/XPATH-STREAM")))
    (if (null xs)
        (check "guard20 xpath-stream package present" t t)
        (let ((dnp (find-symbol "DEFINITELY-NOT-P" xs))
              (b2a (find-symbol "BYTES->ATOMIC" xs))
              (s2a (find-symbol "STRING->ATOMIC" xs))
              (alpha (find-symbol "+NUMERIC-ALPHABET+" xs))
              (mbs (find-symbol "%MAKE-BYTE-SET" xs)))
          (if (not (and dnp b2a s2a alpha mbs))
              (check "guard20 reject-machine API present" t t)
              (let ((inputs '("" " " "  " "42" " 42" "42 " "-42" "+42" "007"
                              "3.14" ".5" "5." "." "1e5" "1E5" "-1.5e-10"
                              "INF" "-INF" "NaN" "inf" "nan" "true" "false"
                              "trus" " true " "TRUE" "e" "aeflrstu"
                              "2026-08-20" "2026-08-20Z" "2026-08-20+10:00"
                              "2026-08-20XYZZY" "2026-08-20T10:30:00"
                              "2023-04-31" "2024-02-29" "hello world"
                              "12345678901234567890" "0x1F" "1_0" "<p>x</p>"
                              "the quick brown fox" "Widget-7" "  \t\n  "))
                    (demands '(nil "xs:integer" "xs:decimal" "xs:boolean"
                               "xs:date" "xs:duration"))
                    (completeness-bad 0)
                    (parity-bad 0)
                    (checked 0))
                (flet ((slow (s as)
                         (multiple-value-bind (v ok)
                             (ignore-errors (funcall s2a s as))
                           (values v (and ok t)))))
                  (dolist (s inputs)
                    (let ((bytes (sb-ext:string-to-octets
                                  s :external-format :utf-8)))
                      (dolist (as demands)
                        (incf checked)
                        (multiple-value-bind (sv sok) (slow s as)
                          (let ((rejected (funcall dnp bytes 0 (length bytes) as)))
                            ;; completeness
                            (when (and sok rejected) (incf completeness-bad))
                            ;; composition parity, CAPTURE-TYPED's order
                            (multiple-value-bind (wv wok)
                                (multiple-value-bind (v ok)
                                    (funcall b2a bytes 0 (length bytes) as)
                                  (cond (ok (values v ok))
                                        (rejected (values nil nil))
                                        (t (slow s as))))
                              (unless (and (eq (and wok t) sok)
                                           (or (not wok) (equal wv sv)
                                               (equalp wv sv)))
                                (incf parity-bad))))))))
                  (check "guard20 completeness: slow-accepted inputs never definitively rejected"
                         0 completeness-bad)
                  (check "guard20 composition parity with the slow path"
                         0 parity-bad)
                  (check "guard20 checked a real input volume" t (> checked 200))
                  ;; the seeded fault, every run
                  (let ((broken (funcall mbs
                                         (append (map 'list #'char-code
                                                      "+-.0123456789FINa")
                                                 '(9 10 13 32))))
                        (caught nil))
                    (progv (list alpha) (list broken)
                      (dolist (s '("1e5" "1E5" "-1.5e-10"))
                        (let ((bytes (sb-ext:string-to-octets
                                      s :external-format :utf-8)))
                          (when (and (nth-value 1 (slow s nil))
                                     (funcall dnp bytes 0 (length bytes) nil))
                            (setf caught t)))))
                    (check "guard20 seeded drop-e fault is caught (non-vacuous)"
                           t caught)))))))))

;;; ===================================================================
;;; Guard 21 — numeric and date lexical spaces are ASCII digits ONLY
;;; ===================================================================
;;;
;;; XSD Part 2 writes every numeric and date/time lexical space in
;;; terms of decimal digits #x30-#x39 (§3.4.13 integer, §3.3.1.2's
;;; `digit ::= [0-9]`, and the date/time productions). CL:DIGIT-CHAR-P
;;; is WIDER than that in SBCL — it answers for Unicode Nd — so both
;;; the numeric lexer and the datetime parser accepted other digit
;;; families until 2026-08-20.
;;;
;;; This guard exists because the fix is a one-character-class decision
;;; in two files that a future reader could plausibly "simplify" back
;;; to DIGIT-CHAR-P, and because the old behaviour LOOKED fine: the
;;; gate was green over it for the engine's whole life.
;;;
;;; ▶ THE OLD BEHAVIOUR WAS NOT MERELY WIDE, IT WAS INCOHERENT, and
;;; that is the part worth pinning. Measured: SBCL's DIGIT-CHAR-P
;;; returns NIL for ARABIC-INDIC DIGIT ZERO (U+0660) while returning
;;; weights for U+0661-U+0669 — a quirk isolated to that ONE code
;;; point (every other family's zero answers normally). So the same
;;; class of input got three different outcomes depending on which
;;; code points it happened to contain: silently accepted, cleanly
;;; declined, or a raised parse error. The check below therefore
;;; asserts UNIFORMITY across families, not just rejection.
;;;
;;; NOT COVERED, deliberately: fn:format-number / fn:format-integer
;;; picture strings, which DO support Unicode decimal digit families
;;; per F&O — output formatting, a different question, a different
;;; code path (they do not use the numeric lexer). A guard that
;;; rejected Unicode digits there would be enforcing the wrong spec.

(defun test-guard-ascii-lexical-space ()
  (let ((xn (find-package "CL-XML-VOCABULARIES/XNUM"))
        (rd (find-package "CL-XML-VOCABULARIES/READER"))
        (dt (find-package "CL-XML-VOCABULARIES/DATETIME")))
    (if (not (and xn rd dt))
        (check "guard21 numeric/date packages present" t t)
        (let ((parse-xnum (find-symbol "PARSE-XNUM" xn))
              (read-typed (find-symbol "READ-TYPED" rd))
              (parse-date (find-symbol "PARSE-DATE" dt))
              ;; base code points of six decimal digit families
              (families '(("Arabic-Indic" #x0660) ("Ext Arabic" #x06F0)
                          ("Devanagari" #x0966) ("Thai" #x0E50)
                          ("Fullwidth" #xFF10))))
          (flet ((digits (base str)
                   ;; render an ASCII digit string in the family at BASE
                   (map 'string
                        (lambda (c)
                          (if (char<= #\0 c #\9)
                              (code-char (+ base (- (char-code c) 48)))
                              c))
                        str))
                 (numeric-ok (s)
                   (nth-value 1 (ignore-errors (funcall parse-xnum s))))
                 (date-ok (s)
                   (handler-case (and (funcall parse-date s) t)
                     (error () nil))))
            ;; WHICH parse-xnum implementation is installed. Asserted
            ;; from AMBIENT state on purpose: the strictness below is a
            ;; property of the WIRING, not of any one parser, and the
            ;; wiring is what broke. Binding the implementation here
            ;; would make this guard test the parser and stop testing
            ;; the thing that failed — this defect was visible at all
            ;; only because the checks below read ambient state.
            ;; What these lines add is a NAME: without one, the
            ;; load-order downgrade reported as nine Unicode
            ;; digit-family strings parsing as numbers, several
            ;; inference steps from its cause.
            ;;
            ;; BOTH the name and the function are asserted. The name
            ;; alone can lie: *parse-xnum-implementation* is exported
            ;; and still bare-setf-able, and a bare setf — the revert
            ;; this arc deleted from the docs, which habits outlive —
            ;; leaves the name saying :READER while legacy runs, so the
            ;; diagnostic would point away from the cause it exists to
            ;; name. See xn:install-parse-xnum-implementation.
            (let ((name (find-symbol "*PARSE-XNUM-IMPLEMENTATION-NAME*" xn))
                  (fn (find-symbol "*PARSE-XNUM-IMPLEMENTATION*" xn))
                  (via (find-symbol "PARSE-XNUM-VIA-READER" rd)))
              (check "guard21 the /reader parse-xnum implementation is installed"
                     :reader (and name (boundp name) (symbol-value name)))
              (check "guard21 the installed function IS the /reader wrapper"
                     t (and fn via (boundp fn) (fboundp via)
                            (eq (symbol-value fn) (fdefinition via)) t)))
            ;; WITH-LEGACY-PARSE-XNUM is the supported revert, and it
            ;; had no automated coverage — the A/B its docstring
            ;; advertises was only ever performed by hand. Exercise it
            ;; here: legacy inside, whatever was installed restored
            ;; outside. This is the one place the guard binds the
            ;; implementation, and it binds it to prove the BINDING
            ;; works, not to isolate the checks around it.
            (let* ((macro (find-symbol "WITH-LEGACY-PARSE-XNUM" xn))
                   (fw (digits #xFF10 "42"))
                   ;; Compiled in a null lexical environment, so the
                   ;; parser and the input come in as arguments rather
                   ;; than from the FLETs above.
                   (probe (and macro
                               (let ((*error-output* (make-broadcast-stream)))
                                 (compile nil `(lambda (p s)
                                                 (,macro
                                                  (list (nth-value 1 (ignore-errors (funcall p "42")))
                                                        (nth-value 1 (ignore-errors (funcall p s))))))))))
                   (inside (and probe (funcall probe parse-xnum fw))))
              (check "guard21 with-legacy-parse-xnum routes to the lenient impl"
                     '(t t) inside)
              (check "guard21 with-legacy-parse-xnum unwinds" nil (numeric-ok fw)))
            ;; ASCII still works — the fix must not have broken the
            ;; common path, and zeros matter (an ASCII-weight helper
            ;; returning 0 is TRUE in CL; a naive rewrite stops there).
            (check "guard21 ASCII numerics still parse"
                   t (and (numeric-ok "42") (numeric-ok "0") (numeric-ok "100")
                          (numeric-ok "-0.05") (numeric-ok "1e5") t))
            (check "guard21 ASCII zero-heavy dates still parse"
                   t (and (date-ok "2000-01-01") (date-ok "2026-08-20")
                          (date-ok "0001-01-01") t))
            ;; No non-ASCII digit family is accepted, by ANY numeric
            ;; target or by the date parser — and uniformly so.
            (let ((numeric-accepted '())
                  (date-accepted '()))
              (dolist (f families)
                (destructuring-bind (name base) f
                  (when (numeric-ok (digits base "42")) (push name numeric-accepted))
                  (when (numeric-ok (digits base "2026")) (push name numeric-accepted))
                  (dolist (tgt '(:xs-integer :xs-decimal :xs-double))
                    (when (funcall read-typed (digits base "42")
                                   :target tgt :on-fail :empty)
                      (push (format nil "~a/~a" name tgt) numeric-accepted)))
                  (when (date-ok (digits base "2026-08-20"))
                    (push name date-accepted))))
              (check "guard21 no Unicode digit family parses as a number"
                     '() numeric-accepted)
              (check "guard21 no Unicode digit family parses as a date"
                     '() date-accepted)))))))

;;; ===================================================================
;;; Guard 22 — nav:name backend agreement (names-as-symbols-2026-08, rung 2)
;;; ===================================================================
;;;
;;; nav:name's entire point is EQ across representations: the same
;;; expanded name, reached through any backend, must resolve to the
;;; SAME symbol object. A guard that only checked "some symbol comes
;;; back" would pass a bug where a backend interned into its own copy
;;; of a URI's package — a missed registration, an ASDF load-order
;;; accident splitting the registry — and never notice, because every
;;; backend would still individually "work".
;;;
;;; Exercises every non-trivial path: the two dictionary overrides
;;; (SLICE-NODE via SN-NAME-SYMBOL, PIECE-NODE via PN-NAME-SYMBOL —
;;; built at parse/blit time, O(1) per lookup), the hybrid override
;;; (SXML-NODE: reuses its form's car directly when already a symbol;
;;; interns a bare-string car into *NO-NAMESPACE-PACKAGE*), and the
;;; default derive-and-intern method that every other backend falls
;;; through to (proven here via cxml-stp AND fxml — two independent
;;; tree libraries with no special case — and via the synthesised
;;; namespace-axis node, which needs no override at all because its
;;; LOCAL-NAME is already the bare prefix with NAMESPACE-URI "").
;;; Processing-instruction targets are the one non-element/attribute
;;; kind that HAS a name (XDM: an NCName in no namespace) — checked
;;; across the dictionary and default paths too, since a backend that
;;; answered NIL there would agree with nothing.

(defparameter +i2-allowlist+
  '(
    ;; DTD V1 (2026-10-18): DTD validity is over names AS WRITTEN — a DTD
    ;; is not namespace-aware, and XML 1.0 §2.8 VC: Root Element Type has
    ;; "The Name in the document type declaration MUST match the element
    ;; type of the root element" — the qualified name, prefix and all. An
    ;; identity comparison (NAV:NAME) would take <a:x> for a DTD's b:x
    ;; whenever both prefixes bind one URI, which the REC calls invalid.
    ;; There is no interned name to compare instead. 0/1. The comparison
    ;; moved from DTD-VALIDATE into %DTD-VALIDATE-WITH, its one body shared
    ;; with partial validation (afl-fp P2, 2026-10-22).
    ("src/dom/dtd-validate.lisp" "%dtd-validate-with" 0 1)
    ;; Form partial validation (afl-fp P2, 2026-10-22): %DTD-ATTRIBUTE-
    ;; DISPOSITION finds the ATTLIST definition for a violation's attribute
    ;; by its name AS WRITTEN — the same reason as DTD-VALIDATE: a DTD's
    ;; attribute names are qualified names, prefix and all (XML 1.0 §3.3,
    ;; not namespace-aware). 0/1.
    ("src/dom/dtd-partial.lisp" "%dtd-attribute-disposition" 0 1)
    ;; internal record of 2026-11-17 (decision of 2026-11-16): REFUSE-UPDATING-DYNAMIC-CALL asks whether
    ;; a function item is annotated %updating — one fixed name of XQUF 3.0
    ;; §2.3.1's vocabulary, in the reserved XQuery namespace, as fn:put#2's
    ;; item and FUNCTION-ANNOTATION-VALUES write it (an xs:QName, which has
    ;; no interned name to compare instead). 0/1. Since internal record of 2026-11-18 (decision
    ;; 595) the refusal reads the item's UPDATING flag, and the one
    ;; comparison is UPDATING-ANNOTATION-P's, where an item is made from
    ;; what was written.
    ("src/eval/eval.lisp" "updating-annotation-p" 0 1)
    ;; Streamed validation W0 (2026-10-20): DTD-NODE-PATH numbers an element
    ;; among its same-named siblings for the location a DTD finding carries
    ;; (`/r[1]/a[2]'). Same reason as DTD-VALIDATE above: DTD names are
    ;; names AS WRITTEN, prefix and all, and the path must agree with the
    ;; streamed validator's, which reads the written name. 1/0.
    ("src/dom/dtd-stream.lisp" "dtd-node-path" 1 0)
    ;; T-A2 review (2026-08-23): the designator's two comparisons are
    ;; the same two — `(member prefix '("xs" "xsd"))` and the equal
    ;; against the resolved URI — but resolution now comes FIRST
    ;; through a LET, and the scanner classifies the member on the
    ;; raw prefix as vocabulary once the resolved name is bound
    ;; beside it. Reclassified, not added: 2/0 -> 1/1.
    ("src/eval/eval.lisp" "xsd-namespace-designator-p" 1 1)
    ;; The resolver's comparison moved with its body when the memo
    ;; front was added; the front itself compares nothing.
    ("src/eval/eval.lisp" "%resolve-atomic-type-keyword-1" 1 0)
    ;; T2 (2026-10-08, booked at integration 2026-10-10): a kind test's
    ;; TypeName is asked BY NAME of the static context (XPath 3.1
    ;; §2.5.5.3), and the XS namespace is the one whose types live in the
    ;; built-in registry rather than an imported schema's — the resolved
    ;; URI against +XSD-NAMESPACE-URI+ picks the registry. 0/1.
    ("src/eval/eval.lisp" "schema-type-name-in-scope-p" 0 1)
    ;; T3 (2026-10-08, booked at integration 2026-10-10): an UNPREFIXED
    ;; cast target is the XS NOTATION only when the default element
    ;; namespace is the XS namespace — the prefixed arm goes through
    ;; XSD-NAMESPACE-DESIGNATOR-P; the unprefixed one compares the
    ;; default namespace's URI. 1/0 (QT3 cbcl-cast-derived-001).
    ;; extract-single-type's comparison until internal record of 2026-12-04, which shares it
    ("src/eval/eval.lisp" "non-constructor-target-type-p" 1 0)
    ;; W4 (2026-10-10, booked at integration): a built-in is an XSD type
    ;; object whose QName is in the XS namespace — the namespace picks
    ;; the keyword spine; the local name then goes through
    ;; XT:TYPE-SYMBOL-FOR-NAME, the identity layer, not a spelling. 1/0.
    ("src/eval/eval.lisp" "%atomic-type-designator" 1 0)
    ;; J3c (2026-10-15): a JNode's jkey is an xs:QName VALUE, not a node
    ;; name — no interned name exists to compare instead. The full name goes
    ;; through atomic-equal (MAP:SAME-KEY-P); the two wildcard selectors
    ;; compare one part of it (spec:xpath-40#id-selectors-for-JNodes “Selectors for JNodes”: `using the same rules as
    ;; for wildcards in XNode steps'). 1/0. The XNode reading of {E} goes
    ;; through NAV:NODE-TEST-MATCHES-P and adds nothing here.
    ("src/eval/eval.lisp" "%jkey-selected-p" 1 0)
    ;; `xsl:default-collation` on a literal result element (XSLT 3.0
    ;; §3.4), added 2026-09-02 with the default-collation carrier
    ;; (narrative/collations-2026-09.md, Arc 1). The element side goes
    ;; through XSL-ELEMENT-P; the ATTRIBUTE side has no such predicate,
    ;; so one identity comparison against +XSL-NAMESPACE+ remains. The
    ;; first cut had two and no allowlist row, and the guard caught it.
    ("src/xslt/compiler.lisp" "element-default-collation-attribute" 1 0)
    ;; The streamed doors' usage table (XSLT 3.0 §19.8.9) is keyed by
    ;; the function's RESOLVED prefix and local name — the derived
    ;; table's own key shape — and four fn: rows are re-classified from
    ;; absorption to :copy by local name (copy-of, snapshot, deep-equal,
    ;; serialize: they read the subtree but want the NODE). One
    ;; vocabulary comparison, against the table's key, 2026-09-09
    ;; (narrative/streamed-execution-2026-09.md).
    ("src/xslt/streamed.lisp" "stream-kernel-usage" 0 1)
    ;; The same key shape for the one fn: call whose absorbed operand the
    ;; walk delivers as its STRING VALUE, not its typed value: fn:string,
    ;; by the call's RESOLVED prefix "fn" and its local name (XSLT 3.0
    ;; §19.3 Operand Roles names both absorptions; internal record of 2026-12-05). Two
    ;; vocabulary comparisons, the prefix and the name, so that a
    ;; stylesheet's own my:string is not taken for it.
    ("src/xslt/streamed.lisp" "%stream-reads-string-value-p" 0 2)
    ;; The same key shape for the walked filter-category functions
    ;; (XSLT 3.0 §19.8.9) and fn:outermost: the call's RESOLVED prefix is
    ;; "fn" and its local name selects the arity row. One vocabulary
    ;; comparison, against the table's key (intel-fs F2, 2026-10-21).
    ("src/xslt/streamed.lisp" "%stream-sequence-function" 0 1)
    ;; The same key shape for the two fn: calls whose value IS the
    ;; kernel's copies — fn:copy-of and fn:snapshot (XSLT 3.0 §18.3, XSLT
    ;; 3.0 §18.4) — kept out of the grounded selection's door. One
    ;; vocabulary comparison, against the table's key (G3, 2026-10-21).
    ;; Moved from %STREAM-COPY-RETURNING-PARENT-P to the owner both it and
    ;; G13's walked fn:copy-of read (%STREAM-COPY-OF-ARG), 0/1 -> 0/1, the
    ;; ceiling unchanged (the x86-64 Linux machine day9, 2026-10-22).
    ("src/xslt/streamed.lisp" "%stream-fn-copy-kind" 0 1)
    ;; The same key shape for the fn: functions whose answer on a node is
    ;; not a function of its subtree (root, path, generate-id,
    ;; accumulator-before …): the call's RESOLVED prefix is "fn" and its
    ;; local name is looked up in +STREAM-BEYOND-SUBTREE-FUNCTIONS+, so a
    ;; simple map's operand is walked over fn:copy-of's copies only when it
    ;; reads none (XSLT 3.0 §18.3). One vocabulary comparison, against the
    ;; table's key (internal record of 2026-12-02 H2, 2026-12-02).
    ("src/xslt/streamed.lisp" "%stream-subtree-only-p" 0 1)
    ;; The PI TARGET comparison, split out of CHECK-ITEM-TYPE when the
    ;; arm stopped ignoring its argument (kind-test-prefix-resolution-
    ;; 2026-08). Comparing this name AS TEXT is correct and not an I2
    ;; violation: a PI target is an NCName that is in NO namespace by
    ;; definition, so the text IS the identity — there is no expanded
    ;; QName to compare structurally. The exact precedent is the
    ;; PATH-side door onto the same judgment, NODE-TEST-MATCHES-P
    ;; below, whose allowlisted 7 already include this same comparison
    ;; in its own PI arm.
    ("src/eval/eval.lisp" "kind-test-pi-target-matches-p" 1 0)
    ("src/eval/eval.lisp" "schema-type-instance-of-p" 1 0)
    ;; *DEFAULT-ATTRIBUTE-MATERIALIZER*'s body (default-attribute-
    ;; value-2026-09): does an XSD attribute-use ALREADY have a real
    ;; attribute present, by (namespace-uri, local-name)? Both
    ;; comparisons are membership tests against the CANDIDATE's own
    ;; declared name, the same shape APPLY-STEP's allowlisted pair is
    ;; — not a vocabulary DISPATCH decision that symbol/EQ comparison
    ;; would replace, since there is no interned name-symbol to
    ;; compare here in the first place (a synthesized attribute has
    ;; none until this function decides to build it).
    ("src/eval/eval.lisp" "%materialize-default-attributes" 0 2)
    ;; XSLT 3.0 §26's default output method: `local part html (in any
    ;; combination of upper and lower case)' — a TEXT rule by the
    ;; REC's own words, so STRING-EQUAL on the local name is the
    ;; comparison it asks for (the xhtml `html' is by identity). 2026-09-16.
    ("src/xslt/builder.lisp" "%default-output-method" 0 1)
    ("src/xslt/builder.lisp" "make-qualified-name" 0 1)
    ;; 2026-09-18: an unprefixed elements= name now requires NO namespace
    ;; (strip-space-018), so the local name is compared as text ONCE and the
    ;; namespace is checked beside it — one text comparison of four name
    ;; uses, where it was two of three.
    ;; 1/4 -> 1/1 (internal record of 2026-12-08, decision of 2026-12-08): tightened to %I2-SCAN's count.
    ("src/xslt/builder.lisp" "rule-matches-element-p" 1 1)
    ;; 2026-09-19: the xml:space attribute is FOUND in one place, which
    ;; both the value test and the closest-ancestor walk (§4.4.2) share —
    ;; the same two comparisons, moved from XML-SPACE-PRESERVE-P.
    ("src/xslt/builder.lisp" "xml-space-attribute" 0 2)
    ("src/xslt/compiler.lisp" "walk-stylesheet-module" 0 3)
    ("src/xslt/compiler.lisp" "override-component-kind" 0 4)
    ("src/xslt/compiler.lisp" "apply-overrides" 0 3)
    ("src/xslt/compiler.lisp" "process-import-schema" 0 2)
    ;; moved with its body: slice 3 split COMPILE-ATTRIBUTE-SET into a
    ;; header + finish, and the may-contain-only-xsl:attribute test went
    ;; with the children (2026-10-04)
    ("src/xslt/compiler.lisp" "compile-attribute-set-header" 0 1)
    ("src/xslt/compiler.lisp" "compile-xsl-try" 1 0)
    ("src/xslt/compiler.lisp" "compile-sequence-constructor" 1 0)
    ("src/xslt/compiler.lisp" "default-mode-attr-of" 0 1)
    ("src/xslt/compiler.lisp" "expand-text-attr-of" 0 1)
    ;; 2026-09-06 (default-validation): the third reader of a standard
    ;; attribute under the namespace rule, the same one vocabulary
    ;; comparison as its two siblings above.
    ("src/xslt/compiler.lisp" "default-validation-attr-of" 0 1)
    ("src/xslt/compiler.lisp" "compile-analyze-string" 0 3)
    ("src/xslt/compiler.lisp" "compile-sequence-constructor-skipping-sorts" 1 1)
    ("src/xslt/compiler.lisp" "compile-choose-branches" 0 2)
    ("src/xslt/compiler.lisp" "compile-literal-result-element" 0 1)
    ;; 1/3 -> 2/0 (2026-10-04, attr-value-unqualified): RECLASSIFIED, not
    ;; raised — four counted comparisons became two. The namespace test
    ;; `(equal (nav:namespace-uri a) namespace-uri)' was always identity;
    ;; the scanner filed it as vocabulary because the NEXT line held a ""
    ;; literal. The two "" comparisons left with the any-namespace bug:
    ;; NIL/"" now selects through UNQUALIFIED-ATTRIBUTE-P.
    ("src/xslt/compiler.lisp" "attr-value" 2 0)
    ("src/xslt/instructions.lisp" "make-detached-namespace" 0 1)
    ;; 0/2 -> 0/1 (2026-09-30): tightened at the guard's advice.
    ("src/xslt/static-exclusion.lisp" "static-parameter-bindings" 0 1)
    ("src/xslt/static-exclusion.lisp" "shadow-attribute-p" 0 1)
    ("src/xslt/validate.lisp" "validate-stylesheet" 1 0)
    ("src/xslt/validate.lisp" ":XTSE0090" 0 2)
    ("src/xslt/validate.lisp" ":XTSE0020" 1 1)
    ("src/xslt/validate.lisp" "content-model-violation" 1 3)
    ("src/xslt/validate.lisp" ":XTSE0010" 2 1)
    ("src/xslt/validate.lisp" ":XTSE0260" 1 0)
    ("src/xslt/validate.lisp" ":XTSE1660" 1 0)
    ;; An ATTRIBUTE in the XSLT namespace on a literal result element
    ;; (2026-10-04): XSL-ELEMENT-P answers for elements only, and the
    ;; element half of this rule already uses it.
    ("src/xslt/validate.lisp" ":XTSE0805" 1 0)
    ("src/dom/cxml-navigator.lisp" "nav:attributes" 0 1)
    ("src/dom/fxml-navigator.lisp" "attributes" 0 1)
    ("src/dom/fxml-navigator.lisp" "namespace-uri-for-prefix" 1 0)
    ("src/dom/mutation.lisp" "%pb-filtered-attributes" 0 2)
    ;; XQUF 3.0 §8.1.11 upd:rename (the x86-64 Linux machine day12 item 01, 2026-10-23): whether
    ;; PREFIX already resolves to URI at the renamed element is asked of the
    ;; resolved URI — the namespace binding IS the (prefix . URI) pair, so
    ;; the comparison is the vocabulary's, and there is no identity to ask
    ("src/dom/mutation.lisp" "%pd-bind-namespace" 0 1)
    ;; internal record of 2026-11-22 (decision of 2026-11-22): %PD-KEEP-NAMESPACES asks, of each binding
    ;; in scope before a rename, whether its prefix is the new name's and
    ;; whether it still resolves to its URI — the same (prefix . URI) pair
    ;; %PD-BIND-NAMESPACE compares, with no identity to ask instead. 0/2.
    ("src/dom/mutation.lisp" "%pd-keep-namespaces" 0 2)
    ("src/dom/navigator.lisp" "node-xsi-nil-p" 0 2)
    ;; 2026-10-19 (afl-i82 I6; PR #33's built-in record types): F&O 4.0
    ;; Appendix C writes its record names with the `fn' prefix, and a
    ;; PREFIX is lexical — there is no interned symbol to dispatch on, so
    ;; `(equal qualifier "fn")' is the rule itself. One owner: the copy #33
    ;; also wrote into EVALUATE-XPATH now calls this one.
    ("src/eval/eval.lisp" "%fn-prefix-resolver" 0 1)
    ;; 2026-10-12 (T3): the ONE owner both of those doors hand XPath 4.0's
    ;; wildcards in a kind test's name to — `*:local' compares the local
    ;; name, `prefix:*' and `Q{uri}*' the namespace URI, each the
    ;; comparison spec:xpath-40#id-element-test “Element Types” states for it. New
    ;; comparisons in one new definition, not a second copy of an old one.
    ("src/dom/navigator.lisp" "kind-test-name-40-matches-p" 1 2)
    ;; 7 -> 6 (2026-09-28): an element string test delegates to the NAME
    ;; arm; its local-name-in-any-namespace comparison is gone.
    ;; 6/2 -> 3/0 (internal record of 2026-12-08, decision of 2026-12-08): tightened to %I2-SCAN's count.
    ("src/dom/navigator.lisp" "node-test-matches-p" 3 0)
    ("src/dom/octet-sink.lisp" "%sink-attribute" 1 0)
    ("src/dom/stp-navigator.lisp" "nav:child-nodes" 0 1)
)
  "Invariant I2's ALLOWLIST: every (FILE DEFINITION IDENTITY VOCABULARY)
   where the engine still compares a NAME as a string, with the count
   of each kind it is allowed. Generated from the tree 2026-08-23
   (rung-4 review) BY THE GUARD'S OWN SCANNER — %I2-SCAN printed it —
   so table and instrument cannot disagree on attribution; 54
   definitions, 41 identity, 62 vocabulary (2026-08-23, after the
   xsl-vocabulary-dispatch second cut folded the paired
   namespace+local-name tests into XSL-ELEMENT-P: 10 identity and 28
   vocabulary comparisons left the tree).

   TIGHTENED 2026-12-08 (internal record of 2026-12-08, decision of 2026-12-08) by the same scanner,
   to what the tree holds: 62 definitions, 31 identity, 64 vocabulary.
   Two rows fell (RULE-MATCHES-ELEMENT-P 1/4 -> 1/1, NODE-TEST-MATCHES-P
   6/2 -> 3/0) and fourteen left the table because the tree no longer
   compares there: the six src/xslt/stp-sink.lisp rows (the file retired
   by internal record of 2026-12-06), COMPILE-NODE-TEST, APPLY-STEP, %DESCENDANT-QNAME-WALK,
   eval.lisp's KIND-TEST-NAME-MATCHES-P and %KIND-TEST-UNPREFIXED-NAME-
   MATCHES-P, and navigator.lisp's %KIND-TEST-NAME-MATCHES-P, %KIND-TEST-
   PREFIXED-NAME-MATCHES-P and %KIND-TEST-UNPREFIXED-NAME-MATCHES-P.
   TEST-PLAN-0943-I2-ALLOWLIST-IS-THE-TREE pins the table to the scan.

   The spec's §7e asked for an allowlist and the first cut of this
   guard built a COUNT. A count is the weaker instrument: remove a
   comparison in one definition and add one in another and the count
   does not move. This table is per DEFINITION, so a new comparison
   anywhere — or one more in a definition that already has some — is
   a change the guard sees and names.

   I2 says \"no string comparison of names outside §4\" and was
   written expecting zero. It will not reach zero, and the reason is
   worth stating rather than quietly relaxing:

   IDENTITY comparisons (a name against another name) are the real
   invariant. About ten of the 48 are the name-test FALLBACKS on
   backends with no name dictionary, which phase C measured and kept
   (NAV:NAME costs 4 ms against the string path's 1 ms over 80,000
   STP nodes). Most of the rest are `(equal (namespace-uri x)
   +xsl-namespace+)` — is this element in the XSL namespace — which
   under identity is a PACKAGE test. Converting those is a rung of its
   own.

   VOCABULARY comparisons (a name against a string LITERAL) ask which
   XSLT instruction this is, a different question, counted separately.
   They are also the largest application of the hypothesis left in the
   engine: the xsl: vocabulary is a registered namespace whose symbols
   already exist, so every one could become an EQ test. Expect
   FRICTION from this half: supporting a new xsl:instruction the old
   way adds a vocabulary comparison and fails this guard. That is the
   guard working. The two honest responses are to dispatch on the
   interned symbol instead, or to raise the entry with a one-line
   reason — the same rule the xslt30 ceilings follow.

   Every number may fall and none may rise; a definition may leave the
   table and none may join it.

   ▶ A BLIND SPOT THIS GUARD HAD, and how it was found. The first
   scanner was line-based: it saw a comparison only when `local-name`
   (or `namespace-uri`, `qualified-name`) appeared in the same line or
   the next, so it could not see the commonest dispatch idiom,

       (let ((name (nav:local-name child)))
         (cond ((equal name \"template\") …)))

   where the name is bound first and compared later. 59 such
   comparisons in the compiler's two element-dispatch sites were
   converted to EQ on the vocabulary symbol on 2026-08-23 and this
   guard's counts DID NOT MOVE — which is how the hole was found. The
   scanner now tracks, per definition, every variable bound to a name
   accessor and counts comparisons against it: 3 more identity and 14
   more vocabulary comparisons surfaced, all outside the two converted
   sites. What a regex still cannot follow (a name passed through a
   function parameter, a rebinding) is for `code-query` — XPath over
   CL source — and is scoped, not claimed.")

(defun %i2-scan ()
  "Scan the I2 directories and return a list of ((FILE . DEFINITION)
   IDENTITY VOCABULARY), attributing each comparison to the top-level
   definition it sits in (a line beginning `(def`). The same scanner
   that generated +I2-ALLOWLIST+, in Lisp."
  (let ((table (make-hash-table :test 'equal))
        (order '())
        (root (asdf:system-source-directory :cl-xml-vocabularies)))
    (flet ((code (line) (subseq line 0 (or (position #\; line) (length line))))
           (def-name (line)
             ;; `(defun name`, `(defmethod (setf name)`, `(defmethod nav:name`
             (when (and (> (length line) 4) (string= "(def" line :end2 4))
               (let* ((sp (position #\Space line))
                      (rest (and sp (string-left-trim " (" (subseq line sp))))
                      (end (and rest (position-if (lambda (c) (member c '(#\Space #\( #\))))
                                                  rest))))
                 (and rest (subseq rest 0 (or end (length rest))))))))
      (dolist (dir '("src/eval/" "src/xslt/" "src/xpath-stream/" "src/dom/"))
        (dolist (file (sort (directory (merge-pathnames (concatenate 'string dir "*.lisp") root))
                            #'string< :key #'namestring))
          (let ((rel (concatenate 'string dir (file-namestring file)))
                (cur "(top level)")
                (bound '())          ; variables holding a NAME in CUR
                (lines (with-open-file (in file)
                         (loop for l = (read-line in nil) while l collect l))))
            (loop for (line next) on lines
                  do (let ((d (def-name line)))
                       (when d (setf cur d bound '())))
                     ;; A LET binding of a name accessor — `(VAR
                     ;; (nav:local-name x))` — makes VAR a name for the
                     ;; rest of the definition. This is the commonest
                     ;; dispatch idiom and the first scanner could not
                     ;; see it (59 comparisons, found when converting
                     ;; them moved nothing).
                     (let ((c (code line)))
                       (dolist (acc '("(nav:local-name " "(local-name "
                                      "(nav:namespace-uri " "(namespace-uri "))
                         (let ((pos (search acc c)))
                           (when (and pos (> pos 1)
                                      (char= (char c (1- pos)) #\Space))
                             (let* ((end (1- pos))
                                    (start (or (position #\( c :end end :from-end t) -1))
                                    (var (subseq c (1+ start) end)))
                               (when (and (plusp (length var))
                                          (not (member var '("equal" "equalp" "string="
                                                             "string-equal" "when" "unless"
                                                             "if" "and" "or" "not" "cond"
                                                             "member" "find" "assoc" "position"
                                                             "search" "format" "list" "cons"
                                                             "push" "setf" "funcall" "apply"
                                                             "values" "return-from" "incf"
                                                             "declare" "ignore")
                                                       :test #'string=)))
                                 (pushnew var bound :test #'string=)))))))
                     (let* ((c (code line))
                            (at (let ((best nil))
                                  (dolist (op '("(string=" "(string-equal" "(equalp" "(equal") best)
                                    (let ((pos (search op c)))
                                      (when (and pos (or (null best) (< pos best)))
                                        (setf best pos)))))))
                       (when at
                         (let ((seg (concatenate 'string (subseq c at) " "
                                                 (if next (code next) ""))))
                           (when (or (search "local-name" seg) (search "namespace-uri" seg)
                                     (search "qualified-name" seg)
                                     ;; ...or the comparison is against a
                                     ;; variable this definition bound to
                                     ;; a name accessor earlier.
                                     (some (lambda (v)
                                             (some (lambda (op)
                                                     (search (concatenate 'string op v " ") seg))
                                                   '("(equal " "(equalp " "(string= " "(string-equal ")))
                                           bound))
                             (let ((key (cons rel cur)))
                               (unless (gethash key table)
                                 (setf (gethash key table) (list 0 0))
                                 (push key order))
                               (incf (nth (if (find #\" seg) 1 0) (gethash key table)))))))))))))
    (mapcar (lambda (k) (cons k (gethash k table))) (nreverse order))))


(defun test-guard-type-symbols ()
  "Guard 27a — a built-in type's identity is its NAME-SYMBOL, and the
   two sources of that identity agree.

   T-A of docs/typing-rung-scope.md introduces a SECOND place a
   built-in atomic type can be found: the atype spine (by local name)
   and now the name-symbol's plist. Two sources of one identity is
   exactly the shape that drifts — the naming rung paid for it twice
   (accumulators keyed `uri|local` beside the symbol table; modes
   keyed in KEYWORD beside the namespace package). So the guard is
   BOTH directions, not a spot check: every spine entry reachable from
   its symbol, and every symbol that answers an atype naming the same
   type the spine does.

   Risk 5 of the scope. Falsified 2026-08-23 by removing one
   population entry."
  (let* ((types (find-package "CL-XML-VOCABULARIES/TYPES"))
         (xs (funcall (find-symbol "XSD-NAMESPACE-PACKAGE" types)))
         (atype-of (find-symbol "TYPE-SYMBOL-ATYPE" types))
         (sym-of (find-symbol "ATYPE-TYPE-SYMBOL" types))
         (names (cl-xml-vocabularies/atomic-types:all-atype-names)))
    (check "guard27a the XSD namespace package is found" t (and xs t))
    ;; -> every spine entry is reachable from its name-symbol
    (let ((unreachable
            (remove-if (lambda (n)
                         (let ((sym (find-symbol n xs)))
                           (and sym (funcall atype-of sym))))
                       names)))
      (check "guard27a every spine type is reachable from its symbol"
             nil unreachable :test #'equal))
    ;; <- and the round trip lands back on the same name
    (let ((mismatched
            (remove-if (lambda (n)
                         (let* ((sym (find-symbol n xs))
                                (a (and sym (funcall atype-of sym))))
                           (or (null a)
                               (equal n (cl-xml-vocabularies/atomic-types:atype-name a)))))
                       names)))
      (check "guard27a the symbol round-trips to the same type name"
             nil mismatched :test #'equal))
    (check "guard27a atype-type-symbol inverts type-symbol-atype"
           t
           (let ((sym (find-symbol "integer" xs)))
             (eq sym (funcall sym-of (funcall atype-of sym)))))
    ;; A symbol that names no type answers NIL rather than guessing.
    (check "guard27a a non-type symbol has no atype"
           nil (funcall atype-of 'cl:car))
    ;; The xs: package carries names that are NOT atomic types
    ;; (element names like xs:schema, attribute names). Those must not
    ;; acquire an atype — the plist is the type rung, not a namespace
    ;; dump.
    (check "guard27a a non-type name in the xs package has no atype"
           nil (let ((sym (find-symbol "schema" xs)))
                 (and sym (funcall atype-of sym))))))


;;; ===================================================================
;;; Guard 28 — a TYPE is not decided by the spelling of its name
;;; ===================================================================
;;;
;;; T-C of docs/typing-rung-scope.md, scoped in section 12 after the
;;; G/F/E review. Guard 26 counts comparisons of a NAME as text; this
;;; counts the narrower and more dangerous shape the typing rung kept
;;; producing — a definition deciding which TYPE a name denotes by
;;; looking at how it is spelt, instead of asking the resolver.
;;;
;;; Every defect on this rung was this shape:
;;;   a0d03ff  `as="xsd:boolean"` was not xs:boolean (literal compare)
;;;   54f3f96  (member prefix '("xs" "xsd")) beat the binding, and
;;;            (intern (string-upcase local) :keyword) made xs:INTEGER
;;;            a type
;;;   3e8826d  the same two at four more sites
;;;   0d32a35  G's own check re-derived it AGAIN and split Q{uri}local
;;;            at the URI's colon — every imported-schema type in
;;;            `as=` refused, and no gate saw it
;;;
;;; So the shapes counted are exactly those two:
;;;   (a) an UPCASE-INTERN — (intern (string-upcase X) ...) — which is
;;;       how a case-sensitive XSD name becomes a case-insensitive
;;;       keyword;
;;;   (b) a comparison or membership test (equal / equalp / string= /
;;;       string-equal / member / assoc / find / position / case /
;;;       ecase) carrying a TYPE-SHAPED string literal: "xs", "xsd",
;;;       anything spelt `xs:`/`xsd:`, or a bare XSD built-in local
;;;       name read from the atomic-type spine, so the guard cannot
;;;       drift from the engine's own register of what a type is.
;;;
;;; READER-BASED, not line-based. Guard 26's scanner is lines, and its
;;; own history says why that is not enough: the vocabulary guard
;;; reported 68 = 68 for as long as one test happened to wrap across
;;; two lines. Each file is READ in its own `in-package` package so
;;; `nav:` and `xt:` resolve, with *READ-EVAL* off. A file whose
;;; package is absent is REPORTED, never silently skipped — that is
;;; the degraded-stub failure guard 18 and the reject-machine arc both
;;; paid for.

(defparameter +type-spelling-scan-dirs+
  '("src/eval/" "src/xslt/" "src/fn/" "src/types/")
  "Where a type decision could plausibly live. src/xsd/ and
   src/atomic-types/ are the REGISTRIES — a spelling there is the
   definition of the name, not a re-derivation of it — and are out of
   scope by construction rather than by allowlist. src/xpath-stream/
   is out for a different reason: its package is not loaded in the
   image the guards run in, so its files could only be reported as
   skipped, and a skip that looks like a pass is the degraded-stub
   shape. When the typing rung reaches the stream path, load the
   system here and add the directory.")

(defparameter +type-spelling-ambiguous-bare+
  '("string" "boolean")
  "Spine locals too generic to read as a TYPE decision when written
   BARE. Measured, not guessed (2026-08-23): excluding exactly these
   two removes all three false-positive definitions the first scan
   found — NON-POSITIONAL-PREDICATE-P and %PREDICATE-INVARIANCE (2→0
   each, XPath predicate shapes) and %XML-TO-JSON-NODE (2→0, JSON's
   own type words) — at a cost of 3 counts inside two definitions
   that are allowlisted anyway (APPLY-XS-CONSTRUCTOR 26→24,
   CAST-RESULT-VALID-P 12→11). `xs:string` and `xs:boolean` still
   count: it is the BARE spelling that is ambiguous, and the prefixed
   one that is unmistakably a type.")

(defparameter +type-spelling-allowlist+
  '(;; THE RESOLVER — the one place a type name becomes a type, so a
    ;; spelling here is the definition and not a copy of it.
    ;;
    ;; 2, RE-DERIVED from the scanner (2026-08-26). It counts exactly
    ;; two forms here:
    ;;   (member prefix '("xs" "xsd") :test #'string=)  — arm (b), the
    ;;     predeclared-prefix fallback.
    ;;   (intern (string-upcase local) :keyword)        — arm (a), the
    ;;     keyword CARRIER the resolver still returns.
    ;; It counts NEITHER the xs:numeric arm, NOR the xs:error arm, NOR
    ;; the IDREFS/NMTOKENS/ENTITIES member — all three for one reason:
    ;; on a BARE LOCAL-NAME literal (one that is not "xs"/"xsd" and
    ;; carries no "xs:"/"xsd:" prefix, which %TYPE-SHAPED-STRING-P
    ;; matches by their own clauses — that is why the member form above
    ;; DOES count) arm (b) fires only when the literal is in KNOWN
    ;; (ATOMIC-TYPES:ALL-ATYPE-NAMES), and none of "numeric", "error",
    ;; "IDREFS", "NMTOKENS", "ENTITIES" is in the spine — the spine
    ;; carries the singular IDREF/NMTOKEN/ENTITY only. Their
    ;; spine-absence is precisely what each of those arms exists to
    ;; compensate for; for xs:error it is load-bearing (that arm's own
    ;; comment: :ERROR's absence is what keeps the empty type empty).
    ;;
    ;; So the 2 -> 3 bump that landed with the xs:error arm (2026-08-25,
    ;; declared-domain-tables item 5 judgment 2, docs/typing-rung-scope.md
    ;; §31) can only have been hand-written: this scanner cannot return 3
    ;; for this definition. That is exactly the failure this entry's own
    ;; docstring names — "generated by the scanner ... never
    ;; hand-counted" — and the standing drift note was the guard
    ;; reporting it for a day. The numbers came from the scanner; the
    ;; PROSE beside them did not, and prose is what carried the error
    ;; ("the predeclared xs/xsd fallback, and xs:numeric" names one form
    ;; that counts and one that does not).
    ("src/eval/eval.lisp" "%resolve-atomic-type-keyword-1" 2)
    ;; F&O's OWN type strings, parsed by FN-SEQ-TYPE-IR: there `xs' is
    ;; XSD by the document's definition, never a user's binding, and
    ;; this is the one place that spelling is turned INTO the URI
    ;; designator (+XSD-TYPE-PREFIX+) so nothing downstream resolves it
    ;; through a caller's static context (string-134, 2026-09-24).
    ("src/eval/eval.lisp" "%engine-xsd-types" 1)
    ("src/eval/eval.lisp" "xsd-namespace-designator-p" 1)
    ("src/fn/context.lisp" "%resolve-static-prefix" 1)
    ;; The as= side's single source of identity, decoding the
    ;; canonical carrier CANONICAL-AS-TYPE writes: by that function's
    ;; own design the XSD namespace is spelt `xs:` and every other
    ;; namespace `Q{uri}`, so the one `(string= "xs:" ...)` here is
    ;; reading the carrier's convention, not deciding a type by a
    ;; user's spelling. Became visible when the review of cuts 1-3
    ;; widened %TYPE-SHAPED-STRING-P to see the bare "xs:" literal.
    ;; Retiring it means the canonical form spells XSD as Q{} too --
    ;; T-D's string-carrier work, out of scope here. Moved from
    ;; %AS-ITEM-TYPE-IDENTITY-1 to %AS-ITEM-TYPE-SPLIT (item 15,
    ;; section 13) when the split it did inline became its own
    ;; function, shared with %AS-ITEM-TYPE-LOCAL-NAME -- same
    ;; literal, same reason, new name.
    ("src/xslt/instructions.lisp" "%as-item-type-split" 1)
    ;; THE CAST / CONSTRUCTOR MATRIX. §18.1 gives every built-in a
    ;; constructor named by its LOCAL name, so this dispatch is keyed
    ;; on the spelling by the spec's own design. Scoped in §12 cut 2
    ;; to become eq-on-symbol; until then these are the largest
    ;; legitimate concentration in the engine.
    ;; 24 -> 25 (2026-08-29): one more type SPELLING, because
    ;; xs:dateTimeStamp gained a constructor it never had. This function
    ;; is the allowlisted place where a type name is decided as text —
    ;; it dispatches XPath's `xs:NAME(...)` on the name the parser
    ;; produced — so a new constructor necessarily costs it one.
    ("src/eval/eval.lisp" "apply-xs-constructor" 25)
    ;; 11 -> 9, and APPLY-CAST-EXPRESSION's 2 -> gone (2026-08-26, the
    ;; list-type cast arc): both counts were the SAME question spelt
    ;; twice each — "does this name denote an XSD list type?", asked by
    ;; upcase-interning the name against +XSD-LIST-TYPES+. It is now
    ;; XSD-LIST-ITEM-TYPE, asked case-exactly (which is what every door
    ;; into the cast pipeline already enforces), so the shape this
    ;; guard counts is gone rather than moved: the new definition does
    ;; not appear below because its count is 0.
    ;; 9 -> 8 (2026-08-28, cast-error-code census): the thirteen-name
    ;; integer-family MEMBER moved out to +INTEGER-FAMILY-TYPE-NAMES+,
    ;; which REFUSE-SPECIAL-NUMERIC-CAST also reads. One decision, one
    ;; list, two readers — so the count falls here rather than being
    ;; copied. The ratchet only moves down and this is it moving down.
    ("src/eval/eval.lisp" "cast-result-valid-p" 8)
    ;; NEW (2026-08-28, cast-error-code census). Decides, by spelling,
    ;; whether the cast TARGET is xs:decimal or one of the thirteen
    ;; integer types — the closed set F&O §18.1.2.3/§18.1.2.4 name, and
    ;; the only thing this function asks. Allowed for the same reason
    ;; CAST-RESULT-VALID-P and CAST-TARGET-FAMILY above it are: the
    ;; whole cast pipeline is keyed on TYPE-NAME as a string, from
    ;; CAST-VALUE's argument inward, because that is what both doors
    ;; hand it — an atomic-type KEYWORD does not exist yet at this
    ;; point and manufacturing one to compare would be the copy this
    ;; guard exists to prevent, not an avoidance of it.
    ;;
    ;; 1, from the scanner, not hand-counted — and the function has TWO
    ;; spelling comparisons, so which one counts is worth stating
    ;; because it is measurable rather than guessable. It is the
    ;; `(string= type-name "decimal")`. The `(member type-name
    ;; +integer-family-type-names+ ...)` counts ZERO, because the
    ;; scanner reads LITERALS and that list is now behind a constant
    ;; name. The evidence is the entry above: CAST-RESULT-VALID-P fell
    ;; 9 -> 8 when its inline thirteen-name list became that constant —
    ;; by ONE, not by thirteen, so an inline list counts once and a
    ;; named one not at all.
    ;;
    ;; Which is a real caveat on this guard, recorded here rather than
    ;; enjoyed: naming a list moves its decision out of view without
    ;; moving it out of the code. This entry is allowed on the argument
    ;; above, not on the count being small.
    ("src/eval/eval.lisp" "refuse-special-numeric-cast" 1)
    ("src/eval/eval.lisp" "cast-source-kind" 1)
    ("src/eval/eval.lisp" "convert-fn-item" 1)
    ;; SCHEMA-TYPE-INSTANCE-OF-P is REMOVED (2026-08-26). Its allowed
    ;; count of 1 was one specific form — `(intern (string-upcase
    ;; (xsd:qname-local q)) :keyword)` — and commit dcc28ad (typing rung
    ;; §13 item 18) DELETED it, replacing the name comparison with an EQ
    ;; check against the value's TV-SCHEMA-TYPE stamp and its base
    ;; chain. The scan now measures 0 and the guard's own note said
    ;; "no longer decides — remove".
    ;;
    ;; Stated exactly, because the honest claim is narrower than "no
    ;; longer decides by spelling": the built-in fallback branch still
    ;; upcases QNAME-LOCAL, but through FIND-SYMBOL, and arm (a) matches
    ;; only a head of INTERN. So this is a scanner BLIND SPOT of the
    ;; same family as the ITEM-TYPE-SUBTYPE-P one recorded in the
    ;; docstring below — not a hidden one. It is defensible on its own
    ;; terms (that qname comes from the canonicalised schema-type
    ;; object, i.e. system text, not from a user's spelling), but if
    ;; arm (a) is ever widened to FIND-SYMBOL, expect this definition to
    ;; reappear as NEW — and that will be the guard working, not a
    ;; regression.
    ;; xsl:sort/@data-type — which may legitimately name a type EQName,
    ;; so its upcase is counted and allowed rather than excluded. (Its
    ;; sibling row for xsl:*/@type resolution, RESOLVE-SCHEMA-TYPE-
    ;; ATTRIBUTE, went at the guard's advice on 2026-09-30: it no longer
    ;; decides by spelling.)
    ("src/xslt/compiler.lisp" "compile-xsl-sorts" 1)
    ;; Schema-aware arc 8 (2026-09): fn:id/fn:idref's ID/IDREF(S)
    ;; recognition. "ID"/"IDREF"/"IDREFS" ARE the type's identity
    ;; here, not a stand-in decided instead of one — XSD has no
    ;; structural marker for "this is the ID-ness family" separate
    ;; from a type BEING xs:ID or a restriction of it; §3.3.4/§3.3.5
    ;; define the family entirely by name. Same shape as the pre-
    ;; existing TYPE-DERIVED-FROM-QNAME-OR-NOTATION-P a few functions
    ;; above checking for "QName"/"NOTATION" by name for the identical
    ;; reason (its own XTTE1545 guard). 2 KIND-OF-LOCAL comparisons
    ;; the scanner counts: "ID", "IDREF"/"IDREFS" (the two-armed OR).
    ("src/eval/eval.lisp" "%xsd-id-kind-of-annotation" 2))
  "(FILE DEFINITION COUNT) — every definition allowed to decide a type
   by spelling, with the count it is allowed. A NEW definition, or a
   RISEN count, fails; the ratchet only moves down. Generated by the
   scanner below and then annotated, never hand-counted: the naming
   truth table's own history is that a table and the instrument
   checking it must come from ONE scanner or they drift.

   KNOWN BLIND SPOT, measured 2026-08-23. The upcase shape is
   recognised by the ARGUMENT's name (see %TYPE-ISH-ARGUMENT-P), so
   ITEM-TYPE-SUBTYPE-P — which upcases `(third a)` and `(third b)`,
   naming its two item types `a` and `b` — is invisible here. That is
   the price of reading the engine's own naming as evidence, and it
   is a real type decision this guard does not see. It remains
   scoped, not fixed, in §12 cut 2 as written after cut 2's first
   pass — item-type-subtype-p was deliberately left for a future cut
   rather than folded in, since it decides SUBTYPE relationships (not
   identity) and belongs with whatever eventually replaces
   xpath-subtype-p's own keyword walk.

   COERCE-SINGLE-ITEM-FOR-TYPE and STRING-RETURN-TYPE-P — 5 and 1
   counts respectively — left this list in cut 2 (2026-08-23):
   converted to EQ on %AS-ITEM-TYPE-IDENTITY's answer. Their absence
   IS the fix; do not re-add them without a reason as strong as G's.")

(defparameter +type-spelling-ops+
  '(equal equalp string= string-equal member assoc find position case ecase)
  "Forms whose type-shaped string literal is a spelling DECISION.")

(defun %type-shaped-string-p (s known)
  ;; >= not >: the bare prefix literal "xs:" IS a spelling decision --
  ;; `(string= "xs:" name :end2 3)` decides a name is in the XSD
  ;; namespace by how its prefix is spelt, and it is the shape this
  ;; very predicate uses. The review of cuts 1-3 found the guard could
  ;; not see it in %AS-ITEM-TYPE-IDENTITY-1, the one definition built
  ;; to be the as= side's single source of identity.
  (and (stringp s)
       (or (string= s "xs") (string= s "xsd")
           (and (>= (length s) 3) (string= "xs:" s :end2 3))
           (and (>= (length s) 4) (string= "xsd:" s :end2 4))
           (and (member s known :test #'string=)
                (not (member s +type-spelling-ambiguous-bare+ :test #'string=))))))

(defun %type-ish-argument-p (form)
  "Is FORM plainly a TYPE name — a variable or accessor whose own name
   says so? Any symbol spelling TYPE, or a LOCAL / LOCAL-NAME /
   QNAME-LOCAL accessor, at any depth. The engine's own naming is the
   evidence: the resolver upcases `local`, the cast paths upcase
   `type-name`, CONVERT-FN-ITEM upcases `(third item-type)`."
  (cond ((symbolp form)
         (let ((nm (symbol-name form)))
           (or (search "TYPE" nm)
               (string= nm "LOCAL")
               (search "LOCAL-NAME" nm)
               (search "QNAME-LOCAL" nm))))
        ((consp form) (or (%type-ish-argument-p (car form))
                          (%type-ish-argument-p (cdr form))))
        (t nil)))

(defun %tree-has-type-string-p (form known)
  (cond ((%type-shaped-string-p form known) t)
        ((consp form) (or (%tree-has-type-string-p (car form) known)
                          (%tree-has-type-string-p (cdr form) known)))
        (t nil)))

(defun %count-type-spellings (form known)
  "How many type-by-spelling decisions FORM makes."
  (let ((n 0))
    (labels ((walk (f)
               (when (consp f)
                 (let ((head (car f)))
                   (cond
                     ;; (a) the upcase-intern: a case-sensitive XSD
                     ;; name becoming a case-insensitive keyword —
                     ;; but only when what is being upcased is a TYPE
                     ;; name. Measured 2026-08-23: counting every
                     ;; (intern (string-upcase X) :keyword) also caught
                     ;; encodings, `validation`, xsl:number's `level`
                     ;; and serialization params, none of them types.
                     ((and (eq head 'intern) (consp (second f))
                           (eq (car (second f)) 'string-upcase)
                           (%type-ish-argument-p (second (second f))))
                      (incf n))
                     ;; (b) a comparison carrying a type-shaped literal.
                     ((and (symbolp head)
                           (member (symbol-name head) +type-spelling-ops+
                                   :key #'symbol-name :test #'string=)
                           (%tree-has-type-string-p (cdr f) known))
                      (incf n))))
                 (walk (car f))
                 (walk (cdr f)))))
      (walk form))
    n))

(defun %definition-name (form)
  (when (and (consp form) (symbolp (car form))
             (> (length (symbol-name (car form))) 3)
             (string= "DEF" (symbol-name (car form)) :end2 3))
    (let ((n (second form)))
      (cond ((symbolp n) (string-downcase (symbol-name n)))
            ((and (consp n) (symbolp (second n)))
             (format nil "(setf ~(~a~))" (symbol-name (second n))))
            (t nil)))))

(defun %type-spelling-scan ()
  "((FILE . DEFINITION) COUNT) for every definition that decides a
   type by spelling. Second value: files that could not be read."
  (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
         (known (cl-xml-vocabularies/atomic-types:all-atype-names))
         (found '()) (unreadable '()) (skipped '()))
    (dolist (dir +type-spelling-scan-dirs+)
      (dolist (file (sort (directory (merge-pathnames
                                      (concatenate 'string dir "*.lisp") root))
                          #'string< :key #'namestring))
        (let* ((rel (concatenate 'string dir (file-namestring file)))
               (pkg-name (with-open-file (in file :external-format :utf-8)
                           (loop for l = (read-line in nil) while l
                                 for p = (search "(in-package" l)
                                 when p
                                   return (string-trim " ()#:"
                                                       (subseq l (+ p 11))))))
               (pkg (and pkg-name (find-package (string-upcase pkg-name)))))
          (if (not pkg)
              ;; No in-package (a package.lisp) or a package this image
              ;; has not loaded. Neither is a read FAILURE; both are
              ;; reported so a silently-unscanned file cannot pass for
              ;; a clean one.
              (push rel skipped)
              (handler-case
                  (let ((*package* pkg) (*read-eval* nil))
                    (with-open-file (in file :external-format :utf-8)
                      (loop for form = (read in nil :eof)
                            until (eq form :eof)
                            do (let ((name (%definition-name form)))
                                 (when name
                                   (let ((c (%count-type-spellings form known)))
                                     (when (plusp c)
                                       (push (list (cons rel name) c) found))))))))
                (error () (push rel unreadable)))))))
    (values (nreverse found) (nreverse unreadable) (nreverse skipped))))

(defun test-guard-type-spelling ()
  "Guard 28 — no definition decides which TYPE a name denotes by the
   spelling of that name, outside the allowlist. See the header above.

   28, not 27: TEST-GUARD-TYPE-SYMBOLS already prints guard27a (the
   identity layer's two sources agreeing). Two guards numbered 27
   would be a permanent reading hazard."
  (format t "~%--- Guard 28: type identity is not a spelling ---~%")
  (multiple-value-bind (found unreadable skipped) (%type-spelling-scan)
    (check "guard28 every scanned file was readable" nil unreadable :test #'equal)
    (dolist (u unreadable) (format t "     UNREADABLE: ~a~%" u))
    ;; A skip is legitimate ONLY for the files that define packages.
    ;; Pinned so a file that stops being scannable for any OTHER
    ;; reason fails rather than quietly leaving the scan.
    (check "guard28 the only unscanned files are the package definitions"
           nil (remove-if (lambda (f) (search "package.lisp" f)) skipped)
           :test #'equal)
    (dolist (k skipped) (format t "     not scanned (defines a package): ~a~%" k))
    (let ((new '()) (risen '()) (fallen 0))
      (dolist (f found)
        (let* ((key (first f)) (n (second f))
               (a (find-if (lambda (e) (and (string= (first e) (car key))
                                            (string= (second e) (cdr key))))
                           +type-spelling-allowlist+)))
          (cond ((null a) (push (format nil "~a ~a (~d)" (car key) (cdr key) n) new))
                ((> n (third a))
                 (push (format nil "~a ~a ~d > allowed ~d"
                               (car key) (cdr key) n (third a))
                       risen))
                ((< n (third a)) (incf fallen)))))
      (check "guard28 no definition decides a type by spelling outside the allowlist"
             nil new :test #'equal)
      (check "guard28 no allowed definition decides more than it did"
             nil risen :test #'equal)
      (dolist (x new) (format t "     NEW: ~a~%" x))
      (dolist (x risen) (format t "     RISEN: ~a~%" x))
      (when (plusp fallen)
        (format t "     ~d definition~:p below allowance — tighten +TYPE-SPELLING-ALLOWLIST+~%"
                fallen))
      (let ((gone (remove-if (lambda (a)
                               (find-if (lambda (f)
                                          (and (string= (car (first f)) (first a))
                                               (string= (cdr (first f)) (second a))))
                                        found))
                             +type-spelling-allowlist+)))
        (when gone
          (format t "     ~d allowed definition~:p no longer decide~:p — remove from the allowlist~%"
                  (length gone))))
      ;; The instrument must be able to SEE one, or it guards nothing.
      (check "guard28 the scan recognises a type spelling at all"
             t (plusp (reduce #'+ found :key #'second)))
      ;; The probe names its variable LOCAL because the shape is
      ;; recognised by the ARGUMENT's name. The first draft of this
      ;; check used `l` and FAILED once the shape was narrowed — the
      ;; self-test catching the narrowing, which is what it is for.
      (check "guard28 ...and recognises the upcase-intern shape"
             1 (%count-type-spellings
                '(defun probe (local) (intern (string-upcase local) :keyword))
                '("integer")))
      (check "guard28 ...and does NOT count upcasing something that is not a type"
             0 (%count-type-spellings
                '(defun probe (encoding) (intern (string-upcase encoding) :keyword))
                '("integer")))
      (check "guard28 ...and does NOT count a bare ambiguous spine name"
             0 (%count-type-spellings
                '(defun probe (x) (equal x "string")) '("string" "integer")))
      (check "guard28 ...and a type-shaped literal comparison"
             1 (%count-type-spellings
                '(defun probe (x) (equal x "xs:boolean")) '("integer")))
      (check "guard28 ...and a bare spine name, read from the spine"
             1 (%count-type-spellings
                '(defun probe (x) (string= x "integer")) '("integer")))
      (check "guard28 ...and does NOT count an ordinary string compare"
             0 (%count-type-spellings
                '(defun probe (x) (equal x "template")) '("integer"))))))

(defun %i2-judge (found &optional (allowlist +i2-allowlist+))
  "Guard 26's judgment of FOUND (%I2-SCAN's rows) against ALLOWLIST, as
   (values NEW RISEN FALLEN GONE): NEW and RISEN the lines naming a
   definition outside the table or above its allowance (each red); FALLEN
   the number of rows below their allowance and GONE the rows the tree no
   longer holds (each a note asking to tighten). A table equal to the tree
   answers NIL NIL 0 NIL (internal record of 2026-12-08, decision of 2026-12-08)."
  (let ((allowed (mapcar (lambda (e) (cons (cons (first e) (second e)) (cddr e)))
                         allowlist))
        (new '()) (risen '()) (fallen 0))
    (dolist (f found)
      (destructuring-bind ((file . def) id voc) f
        (let ((a (cdr (assoc (cons file def) allowed :test #'equal))))
          (cond ((null a) (push (format nil "~a ~a (~d/~d)" file def id voc) new))
                ((or (> id (first a)) (> voc (second a)))
                 (push (format nil "~a ~a ~d/~d > allowed ~d/~d" file def id voc
                               (first a) (second a))
                       risen))
                ((or (< id (first a)) (< voc (second a))) (incf fallen))))))
    (values new risen fallen
            (remove-if (lambda (a) (assoc (car a) found :test #'equal)) allowed))))

(defun test-guard-i2-name-comparisons ()
  "Guard 26 — invariant I2 as a per-definition allowlist ratchet.

   Falsify it by adding `(equal (nav:local-name x) (nav:local-name y))`
   to any definition under src/eval, src/xslt, src/xpath-stream or
   src/dom: that definition's identity count rises (or the definition
   appears) and this goes red, naming it. The judgment is %I2-JUDGE's."
  (format t "~%--- Guard 26: I2 name-comparison allowlist ---~%")
  (let ((found (%i2-scan)))
    (multiple-value-bind (new risen fallen gone) (%i2-judge found)
      (check "guard26 no definition compares names as text outside the allowlist"
             nil new :test #'equal)
      (check "guard26 no allowed definition compares more names than it did"
             nil risen :test #'equal)
      (dolist (n new) (format t "     NEW: ~a~%" n))
      (dolist (r risen) (format t "     RISEN: ~a~%" r))
      (when (plusp fallen)
        (format t "     ~d definition~:p below allowance — tighten +I2-ALLOWLIST+~%" fallen))
      (when gone
        (format t "     ~d allowed definition~:p no longer compare — remove from +I2-ALLOWLIST+~%"
                (length gone))))
    ;; Totals, the coarse view the first cut had.
    ;; 41/62 -> 40/63 at the T-A2 review: one comparison in
    ;; xsd-namespace-designator-p reclassified identity -> vocabulary
    ;; (see the allowlist row). The total was unchanged at 103.
    ;; 40 -> 41 (total 104) for KIND-TEST-PI-TARGET-MATCHES-P, the one
    ;; comparison this ratchet has been RAISED for rather than
    ;; reclassified: `processing-instruction(foo)` did not compare the
    ;; target at all and so matched every PI, and checking it is one
    ;; more name-as-text comparison than the file had. Raised by
    ;; exactly one, with the allowlist row above naming where it went;
    ;; the ratchet is worth nothing if a raise is not this explicit.
    ;; 41 -> 43 / 63 -> 67 (2026-08-27, kind-test path door):
    ;; %KIND-TEST-NAME-MATCHES-P went 1/0 -> 3/4 when it stopped
    ;; comparing local name only -- +2 identity, +4 vocabulary: the
    ;; ceilings move by EXACTLY the allowlist row's delta and nothing
    ;; else. Same protocol as the 40 -> 41 raise above: a raise is
    ;; worth nothing unless it names where it went.
    ;; 43 -> 44 (2026-09-02, default-collation carrier): the
    ;; ELEMENT-DEFAULT-COLLATION-ATTRIBUTE row above, +1 identity —
    ;; the ceiling moves by exactly that row's delta.
    ;; 67 -> 69 (2026-09-05, default-attribute-value carrier): the
    ;; %MATERIALIZE-DEFAULT-ATTRIBUTES row above, +2 vocabulary — the
    ;; ceiling moves by exactly that row's delta.
    ;; 44 -> 31 (2026-12-08, internal record of 2026-12-08, decision of 2026-12-08): tightened to the
    ;; tree with the table, %I2-SCAN's total.
    (check "guard26 identity comparisons <= 31"
           t (<= (reduce #'+ found :key #'second) 31))
    ;; 69 -> 73 (2026-09-06, typed-patterns): the two kind-test name
    ;; doors gained the unprefixed-name rule (XPath 3.1 §2.5.5.3/4).
    ;; 73 -> 74 (2026-10-19, afl-i82 I6): the %FN-PREFIX-RESOLVER row
    ;; above, +1 vocabulary — the ceiling moves by exactly that row's delta;
    ;; EVALUATE-XPATH's copy of the same comparison was removed, not booked.
    ;; 74 -> 75 (2026-10-21, intel-fs F2): the %STREAM-SEQUENCE-FUNCTION
    ;; row above, +1 vocabulary — by exactly that row's delta.
    ;; 75 -> 76 (2026-10-21, G3 on the x86-64 Linux machine day7): the
    ;; %STREAM-COPY-RETURNING-PARENT-P row above, +1 vocabulary — by
    ;; exactly that row's delta.
    ;; 76 -> 77 (2026-10-22, afl-fp P2): the %DTD-ATTRIBUTE-DISPOSITION row
    ;; above, +1 vocabulary; DTD-VALIDATE's row moved with its comparison
    ;; to %DTD-VALIDATE-WITH, +0.
    ;; 77 -> 78 (2026-10-23, the x86-64 Linux machine day12 item 01): the %PD-BIND-NAMESPACE row
    ;; above, +1 vocabulary — by exactly that row's delta.
    ;; 78 -> 79 (2026-11-17, internal record of 2026-11-17): the REFUSE-UPDATING-DYNAMIC-CALL
    ;; row above, +1 vocabulary — by exactly that row's delta.
    ;; 79 -> 64 (2026-12-08, internal record of 2026-12-08, decision of 2026-12-08): tightened to the
    ;; tree with the table, %I2-SCAN's total.
    (check "guard26 vocabulary comparisons <= 64"
           t (<= (reduce #'+ found :key #'third) 64))
    ;; The instrument has to be able to SEE one, or it is guarding
    ;; nothing: this is the shape it counts.
    (check "guard26 the scan recognises an identity comparison"
           t (plusp (reduce #'+ found :key #'second)))
    (check "guard26 ...and tells it from a vocabulary one"
           t (plusp (reduce #'+ found :key #'third)))))

(defun test-plan-0943-i2-allowlist-is-the-tree ()
  "internal record of 2026-12-08 (decision of 2026-12-08): +I2-ALLOWLIST+ is what %I2-SCAN finds in the
   tree, so guard 26 passes with no note — no row below its allowance, no
   row the tree no longer holds — and a planted definition outside the
   table is red, named. Before the tightening the first two were red (2
   rows below, 14 gone: internal record of 2026-12-08 F8's note)."
  (format t "~%--- internal record of 2026-12-08: +I2-ALLOWLIST+ is the tree ---~%")
  (let ((found (%i2-scan)))
    (multiple-value-bind (new risen fallen gone) (%i2-judge found)
      (check "0943 i2: no allowlist row is below the tree's count (no tighten note)"
             0 fallen)
      (check "0943 i2: every allowlist row is still in the tree (no remove note)"
             '() (mapcar (lambda (a) (format nil "~a ~a" (caar a) (cdar a))) gone)
             :test #'equal)
      (check "0943 i2: the tree passes the judgment (no NEW, no RISEN)"
             '(nil nil) (list new risen) :test #'equal))
    (let ((new (%i2-judge (append found
                                  '((("src/eval/eval.lisp" . "plan-0943-planted") 1 0))))))
      (check "0943 i2: a planted definition outside the table is red, by name"
             '("src/eval/eval.lisp plan-0943-planted (1/0)") new :test #'equal))))

(defun test-guard-components-are-symbols ()
  "Guard 25 — a COMPONENT is identified by (kind, symbol[, arity]),
   not by a spelling.

   Rung 3 phase B. Phase A gave the variable ENVIRONMENT identity;
   this is the other half — the per-kind component tables, the
   visibility table an xsl:accept reads, the function table's arity.
   The claims the string form could not make:

   1. every component table is keyed by the interned name, so a
      template declared `t` and one referenced `Q{}t` are one entry;
   2. the composite keys are STRUCTURED — `(kind . name)` and
      `(name . arity)` — not `kind|name` / `name/arity` text, which
      could not survive a symbol (~A drops the package) and which six
      sites used to parse back apart;
   3. a name still RENDERS as the EQName it is, so messages say what
      they said.

   Falsify it by making COMPONENT-KEY format a string again — claim 2
   goes red, and so does any name whose local part contains `|`."
  (format t "~%--- Guard 25: components are symbols ---~%")
  (let* ((ns "urn:guard25")
         (sheet (format nil "<xsl:stylesheet version='3.0' ~
                             xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ~
                             xmlns:g='~a'><xsl:output method='text'/>~
                             <xsl:template name='g:t'>T</xsl:template>~
                             <xsl:template match='/'>~
                             <xsl:call-template name='g:t'/></xsl:template>~
                             </xsl:stylesheet>" ns))
         (compiled (cl-xml-vocabularies/xslt::compile-stylesheet
                     (nav:parse-xml sheet)))
         (named (cl-xml-vocabularies/xslt::xslt-stylesheet-named-templates
                  compiled))
         (keys (let (ks) (maphash (lambda (k v) (declare (ignore v)) (push k ks))
                                  named)
                    ks)))
    ;; 1. the named-template table is keyed by the identity.
    (check "guard25 a named template is keyed by its symbol"
           t (and (= 1 (length keys)) (symbolp (first keys))))
    (check "guard25 ...the same symbol NAV:NAME gives that expanded name"
           t (eq (first keys)
                 (nav:name (nav:document-element
                             (nav:parse-xml (format nil "<t xmlns='~a'/>" ns))))))
    ;; 2. composite keys are structured, and survive a `|` in a name.
    ;; Built at run time, not written as a literal: a
    ;; package-qualified symbol in source is read before the
    ;; namespace's package exists.
    (check "guard25 a component key is a cons of (kind . name)"
           t (let ((sym (cl-xml-vocabularies/eqname:name-symbol
                          (format nil "Q{~a}t" ns))))
               (equal (cl-xml-vocabularies/eqname:component-key "template" sym)
                      (cons "template" sym))))
    (check "guard25 a function key carries its arity"
           2 (cdr (cl-xml-vocabularies/eqname:function-key
                    (cl-xml-vocabularies/eqname:name-symbol "f") 2)))
    (check "guard25 two arities of one name are different keys"
           t (not (equal (cl-xml-vocabularies/eqname:function-key
                           (cl-xml-vocabularies/eqname:name-symbol "f") 1)
                         (cl-xml-vocabularies/eqname:function-key
                           (cl-xml-vocabularies/eqname:name-symbol "f") 2))))
    (check "guard25 a name containing | still keys distinctly"
           t (not (equal (cl-xml-vocabularies/eqname:component-key
                           "mode" (cl-xml-vocabularies/eqname:name-symbol "a|b"))
                         (cl-xml-vocabularies/eqname:component-key
                           "mode|a" (cl-xml-vocabularies/eqname:name-symbol "b")))))
    ;; 3. rendering is unchanged, so messages still read as EQNames.
    (check "guard25 a name renders as its EQName"
           "Q{urn:guard25}t"
           (cl-xml-vocabularies/eqname:name-string
             (cl-xml-vocabularies/eqname:name-symbol (format nil "Q{~a}t" ns)))
           :test #'equal)
    (check "guard25 a no-namespace name renders as Q{}local"
           "Q{}t" (cl-xml-vocabularies/eqname:name-string
                    (cl-xml-vocabularies/eqname:name-symbol "t"))
           :test #'equal)
    ;; 5. Accumulators were the last kind keyed by a private string
    ;;    scheme (`uri|local`); declared under one prefix, asked for
    ;;    under another, they are one accumulator.
    (check "guard25 an accumulator is one component under two prefixes"
           "2"
           (cl-xml-vocabularies/xslt:transform-string
             (format nil "<xsl:stylesheet version='3.0' ~
                          xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ~
                          xmlns:g='~a' xmlns:h='~a'><xsl:output method='text'/>~
                          <xsl:accumulator name='g:n' initial-value='0'>~
                          <xsl:accumulator-rule match='x' select='$value + 1'/>~
                          </xsl:accumulator>~
                          <xsl:mode use-accumulators='h:n'/>~
                          <xsl:template match='/'>~
                          <xsl:value-of select='accumulator-after(\"h:n\")'/>~
                          </xsl:template></xsl:stylesheet>" ns ns)
             "<r><x/><x/></r>")
           :test #'equalp)
    ;; 6. Two arities of one name are two FUNCTIONS — the function
    ;;    table is keyed by (name . arity) and the call's arity picks
    ;;    the entry. The review's staged tree registered under a
    ;;    string and looked up by the cons, missed, and fell back to
    ;;    the bare name: last-wins across arities (function-1002).
    (check "guard25 two arities of one function name are two functions"
           "1|2"
           (cl-xml-vocabularies/xslt:transform-string
             (format nil "<xsl:stylesheet version='3.0' ~
                          xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ~
                          xmlns:g='~a'><xsl:output method='text'/>~
                          <xsl:function name='g:f'><xsl:param name='a'/>1</xsl:function>~
                          <xsl:function name='g:f'><xsl:param name='a'/><xsl:param name='b'/>2</xsl:function>~
                          <xsl:template match='/'>~
                          <xsl:value-of select='concat(g:f(0), \"|\", g:f(0,0))'/>~
                          </xsl:template></xsl:stylesheet>" ns)
             "<r/>")
           :test #'equalp)
    ;; 7. A BEHAVIOUR table keyed by identity, not by spelling (phase
    ;;    C). The argument conventions decide whether an argument is
    ;;    atomised before the function sees it, and they were keyed by
    ;;    the PREFIX a call was written with: the same function reached
    ;;    by its namespace got the all-:atomic default, so a node
    ;;    argument atomised and fn:nilled answered () instead of false.
    (let ((fn-ns "http://www.w3.org/2005/xpath-functions"))
      (dolist (pair (list
                      (list (format nil "string(fn:nilled(parse-xml('<a/>')/a))")
                            (format nil "string(Q{~a}nilled(parse-xml('<a/>')/a))" fn-ns))
                      (list "string(fn:local-name(parse-xml('<a/>')/a))"
                            (format nil "string(Q{~a}local-name(parse-xml('<a/>')/a))" fn-ns))))
        (destructuring-bind (by-prefix by-uri) pair
          (check (format nil "guard25 conventions follow the function, not the spelling (~a)"
                         (subseq by-prefix 0 (min 24 (length by-prefix))))
                 (cl-xml-vocabularies/eval:evaluate-xpath
                   by-prefix :environment (cl-xml-vocabularies/eval:make-environment))
                 (cl-xml-vocabularies/eval:evaluate-xpath
                   by-uri :environment (cl-xml-vocabularies/eval:make-environment))
                 :test #'equal))))
    ;; 8. The vocabulary drift check is a BUILD failure. XSL-ELT and
    ;;    XSL-ELEMENT-P's compiler macro resolve a literal element name
    ;;    through LOAD-TIME-VALUE, so a compiler branch naming an
    ;;    element src/vocab/xslt-elements.lisp does not list cannot be
    ;;    loaded. Tested through COMPILE-FILE + LOAD because that is
    ;;    the build path: under plain COMPILE, SBCL reports the
    ;;    load-time-value failure as a caught compiler diagnostic and
    ;;    defers the error to the call, which a HANDLER-CASE around
    ;;    COMPILE does not see (the second-cut review's falsification
    ;;    first went through COMPILE and wrongly read \"silent\").
    (check "guard25 an element name the vocabulary does not list fails to build"
           :refused
           (let* ((dir (uiop:temporary-directory))
                  (src (merge-pathnames "guard25-drift-probe.lisp" dir))
                  (fasl (merge-pathnames "guard25-drift-probe.fasl" dir)))
             (with-open-file (o src :direction :output :if-exists :supersede)
               (format o "(in-package :cl-xml-vocabularies/xslt)~%~
                          (defun %guard25-drift-probe (n) (xsl-element-p n \"no-such-element\"))~%"))
             (handler-case
                 (progn
                   (let ((*error-output* (make-broadcast-stream))
                         (*standard-output* (make-broadcast-stream)))
                     (compile-file src :output-file fasl)
                     (load fasl))
                   :loaded)
               (error () :refused))))
    (check "guard25 ...and a listed one builds"
           :loaded
           (let* ((dir (uiop:temporary-directory))
                  (src (merge-pathnames "guard25-drift-probe-ok.lisp" dir))
                  (fasl (merge-pathnames "guard25-drift-probe-ok.fasl" dir)))
             (with-open-file (o src :direction :output :if-exists :supersede)
               (format o "(in-package :cl-xml-vocabularies/xslt)~%~
                          (defun %guard25-drift-probe-ok (n) (xsl-element-p n \"template\"))~%"))
             (handler-case
                 (progn
                   (let ((*error-output* (make-broadcast-stream))
                         (*standard-output* (make-broadcast-stream)))
                     (compile-file src :output-file fasl)
                     (load fasl))
                   :loaded)
               (error () :refused))))
    ;; 9. end to end: declared with a prefix, called with another.
    (check "guard25 one expanded name, two prefixes, one component"
           "T"
           (cl-xml-vocabularies/xslt:transform-string
             (format nil "<xsl:stylesheet version='3.0' ~
                          xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ~
                          xmlns:g='~a' xmlns:h='~a'><xsl:output method='text'/>~
                          <xsl:template name='g:t'>T</xsl:template>~
                          <xsl:template match='/'>~
                          <xsl:call-template name='h:t'/></xsl:template>~
                          </xsl:stylesheet>" ns ns)
             "<r/>")
           :test #'equalp)))

(defun test-guard-names-are-symbols ()
  "Guard 24 — a name in the variable environment IS a symbol, and it
   is THE symbol: the same object NAV:NAME gives a node with that
   expanded name.

   This is the naming substrate's invariant I1 arriving where three
   phases of canonical STRINGS could not carry it (rung 3 phase A,
   docs/symbol-conversion-scope.md). The four claims below are the
   ones the string form could not make:

   1. the environment stores symbols, whatever a caller passes;
   2. `x` and `Q{}x` are ONE name (the truth table's mechanism D for
      variables — the residue phases 1-3 left);
   3. a namespaced variable and an ELEMENT of the same expanded name
      are the same object, which is the whole hypothesis;
   4. interning is INJECTIVE — two names that differed as strings
      still differ, so nothing silently merged when they converted.

   Falsify it by making NAME-SYMBOL intern everything in one package
   (claim 3 and 4 go red) or by restoring ASSOC :TEST #'STRING= in
   ENV-LOOKUP-VARIABLE (claim 2 goes red)."
  (let* ((ns "urn:guard24")
         (env (cl-xml-vocabularies/eval:make-environment))
         (bound (cl-xml-vocabularies/eval::env-bind-variable env "x" 1))
         (nsb (cl-xml-vocabularies/eval::env-bind-variable
                env (format nil "Q{~a}v" ns) 7)))
    ;; 1. Stored as a symbol, not the string it arrived as.
    (check "guard24 the environment stores a name as a SYMBOL"
           t (symbolp (car (first (cl-xml-vocabularies/eval::environment-variables
                                   bound)))))
    ;; 2. One name, two spellings — either finds it.
    (check "guard24 an unprefixed name binds where Q{}name looks it up"
           '(1 t)
           (multiple-value-list
             (cl-xml-vocabularies/eval:env-lookup-variable bound "Q{}x"))
           :test #'equal)
    (check "guard24 ...and the reverse spelling agrees"
           '(1 t)
           (multiple-value-list
             (cl-xml-vocabularies/eval:env-lookup-variable
               (cl-xml-vocabularies/eval::env-bind-variable env "Q{}x" 1)
               "x"))
           :test #'equal)
    ;; 3. THE hypothesis: one object per expanded name, across the
    ;;    variable/node boundary. NAV:NAME is rung 2's accessor.
    (check "guard24 a variable's symbol is EQ to a node's of that name"
           t
           (let* ((doc (nav:parse-xml (format nil "<v xmlns='~a'/>" ns)))
                  (el  (nav:document-element doc)))
             (eq (nav:name el)
                 (car (first (cl-xml-vocabularies/eval::environment-variables
                              nsb))))))
    ;; 4. Injective: distinct resolved names stay distinct.
    (check "guard24 interning does not merge distinct names"
           t
           (let ((a (cl-xml-vocabularies/eval:name-symbol "Q{urn:a}n"))
                 (b (cl-xml-vocabularies/eval:name-symbol "Q{urn:b}n"))
                 (c (cl-xml-vocabularies/eval:name-symbol "n")))
             (and (not (eq a b)) (not (eq a c)) (not (eq b c)))))
    (check "guard24 and is idempotent on a symbol"
           t (let ((s (cl-xml-vocabularies/eval:name-symbol "Q{urn:a}n")))
               (eq s (cl-xml-vocabularies/eval:name-symbol s))))
    ;; 5. End to end: a stylesheet's own variable lands as a symbol
    ;;    in the transform context, which IS the XPath environment's
    ;;    alist — the two halves the conversion had to cross at once.
    (check "guard24 a namespaced variable round-trips through a transform"
           "7"
           (let ((sheet (format nil "<xsl:stylesheet version='3.0' ~
                                     xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ~
                                     xmlns:g='~a'>~
                                     <xsl:output method='text'/>~
                                     <xsl:variable name='g:v' select='7'/>~
                                     <xsl:template match='/'>~
                                     <xsl:value-of select='$g:v'/>~
                                     </xsl:template></xsl:stylesheet>" ns)))
             ;; TRANSFORM-STRING, not TRANSFORM: the latter returns
             ;; the result TREE, and comparing a node to "7" tests
             ;; nothing (it was this guard's own first bug).
             (cl-xml-vocabularies/xslt:transform-string sheet "<r/>"))
           :test #'equalp)
    ;; ---- the phase-A review's three findings, pinned ----
    ;; 6. The LEXER interns a context-free variable name, so the IR
    ;;    carries the symbol and a reference costs one SYMBOLP test
    ;;    (interning per evaluation measured 5-25% slower than the
    ;;    STRING= alist it replaced). A prefixed name needs the static
    ;;    context and stays a string.
    (let ((bare     (second (parse:parse-xpath "$x")))
          (braced   (second (parse:parse-xpath (format nil "$Q{~a}v" ns))))
          (prefixed (second (parse:parse-xpath "$p:x"))))
      (check "guard24 the lexer interns $x"
             t (and (symbolp bare)
                    (eq bare (cl-xml-vocabularies/eval:name-symbol "x"))))
      (check "guard24 the lexer interns $Q{u}v as the element's own symbol"
             t (let* ((doc (nav:parse-xml (format nil "<v xmlns='~a'/>" ns))))
                 (eq braced (nav:name (nav:document-element doc)))))
      (check "guard24 $p:x stays a string until the static context resolves it"
             t (stringp prefixed)))
    ;; 7. A typeswitch operand is bound to a GENSYM. Before the review
    ;;    it was `_ts_<random>` — a GC'd string that became a permanent
    ;;    interned symbol per evaluation once names were interned.
    (let* ((pkg nav:*no-namespace-package*)
           (count-symbols (lambda ()
                            (let ((n 0))
                              (do-symbols (sym pkg) (declare (ignorable sym)) (incf n))
                              n)))
           (form (xq:typeswitch-form
                   (parse:parse-xpath "'abc'")
                   (xq:typeswitch-case '(:seq-type (:atomic-type "xs" "string"))
                                       (parse:parse-xpath "'s'"))
                   (list :default (parse:parse-xpath "'o'")))))
      (xq:eval-s-xquery form)                        ; warm: any one-off interning
      (let ((before (funcall count-symbols)))
        (dotimes (i 50) (xq:eval-s-xquery form))
        (check "guard24 typeswitch operands do not accumulate in a package"
               before (funcall count-symbols))))
    ;; 8. A NAMESPACED group-by key keeps its value. The key names come
    ;;    from the clause as strings and the tuple's variables come
    ;;    back from the environment as symbols; STRING= across that
    ;;    pair held for bare names by the string-designator rule and
    ;;    failed for `Q{u}k`, which was then rebound as a non-key.
    (check "guard24 a namespaced group-by key keeps its value"
           '("0=3" "1=3")
           (let ((k (format nil "Q{~a}k" ns)))
             (sort (copy-list
                     (xq:eval-s-xquery
                       (xq:flwor (xq:for-clause "i" (parse:parse-xpath "1 to 6"))
                                 (xq:let-clause k (parse:parse-xpath "$i mod 2"))
                                 (xq:group-by-clause k)
                                 (xq:return-clause
                                   (parse:parse-xpath
                                     (format nil "concat($~a,'=',count($i))" k))))))
                   #'string<))
           :test #'equal)))

(defun test-guard-name-symbol-agreement ()
  "nav:name agrees, EQ, across every backend and override path."
  (format t "~%--- Guard 22: nav:name backend agreement ---~%")
  (let* ((uri "urn:cl-xml-vocabularies:discipline-guard:name-agreement")
         (xml (format nil "<a:root xmlns:a=\"~a\" plain=\"v\" a:qualified=\"w\"><?target x?><a:child/></a:root>"
                      uri))
         (slice-doc (nav:scaffold-parse xml))
         (slice-root (nav:document-element slice-doc))
         (piece-doc (nav:pd-from-scaffold slice-root))
         (piece-root (nav:document-element piece-doc))
         (stp-doc (cxml:parse xml (cxml-stp:make-builder)))
         (stp-root (cxml-stp:document-element stp-doc))
         (fxml-doc (fxml:parse xml (fxml.rune-dom:make-dom-builder)))
         (fxml-root (fxml.dom:document-element fxml-doc))
         (other-doc (nav:scaffold-parse (format nil "<a:other xmlns:a=\"~a\"/>" uri)))
         (other-root (nav:document-element other-doc))
         (slice-name (nav:name slice-root))
         (slice-plain (find "plain" (nav:attributes slice-root)
                             :key #'nav:local-name :test #'string=))
         (piece-plain (find "plain" (nav:attributes piece-root)
                             :key #'nav:local-name :test #'string=))
         (sxml-node (nav::make-sxml-node :form (list slice-name nil)))
         (sxml-string-node (nav::make-sxml-node :form (list "plain" nil)))
         (ns-node (nav::make-namespace-node "a" uri slice-root))
         (default-binding-node (nav::make-namespace-node "" "" slice-root))
         (pi-of (lambda (root) (find :processing-instruction (nav:child-nodes root)
                                     :key #'nav:node-type))))
    (check "guard22 the root's name is a symbol" t (and (symbolp slice-name) t))
    (check "guard22 the symbol is interned in the URI's own package"
           uri (package-name (symbol-package slice-name)) :test #'string=)
    (check "guard22 piece (dictionary override) agrees, EQ"
           t (and (eq slice-name (nav:name piece-root)) t))
    (check "guard22 cxml-stp (default derive-and-intern) agrees, EQ"
           t (and (eq slice-name (nav:name stp-root)) t))
    (check "guard22 fxml (default derive-and-intern, second library) agrees, EQ"
           t (and (eq slice-name (nav:name fxml-root)) t))
    (check "guard22 sxml (form-car reuse override) agrees, EQ"
           t (and (eq slice-name (nav:name sxml-node)) t))
    (check "guard22 a DIFFERENT local name is NOT eq"
           nil (eq slice-name (nav:name other-root)))
    (check "guard22 a no-namespace attribute lands in *no-namespace-package*"
           t (and (eq (symbol-package (nav:name slice-plain)) nav:*no-namespace-package*) t))
    (check "guard22 the no-namespace attribute agrees across backends, EQ"
           t (and (eq (nav:name slice-plain) (nav:name piece-plain)) t))
    (check "guard22 sxml bare-string car lands in *no-namespace-package*, EQ to the attribute"
           t (and (eq (nav:name sxml-string-node) (nav:name slice-plain)) t))
    (check "guard22 a PI target is a no-namespace name on every backend, EQ"
           t (let ((names (mapcar (lambda (r) (nav:name (funcall pi-of r)))
                                  (list slice-root piece-root stp-root fxml-root))))
               (and (every #'symbolp names)
                    (every (lambda (s) (eq s (first names))) names)
                    (eq (symbol-package (first names)) nav:*no-namespace-package*)
                    t)))
    (check "guard22 the namespace axis node's name is its prefix, no namespace"
           t (and (eq (nav:name ns-node) (intern "a" nav:*no-namespace-package*)) t))
    (check "guard22 the default binding's namespace node has no name"
           t (null (nav:name default-binding-node)))))

;;; ===================================================================
;;; Guard 23 — the naming truth table (naming-truth-table-2026-08)
;;; ===================================================================
;;;
;;; test/naming/truth-table.lisp generates every (lexical form x
;;; namespace context x position) cell of name resolution, PREDICTS
;;; each from the R-E/R-F/R-0 rules in docs/naming-substrate-spec.md,
;;; has Saxon arbitrate the prediction, and only then measures the
;;; engine. See that file's header for why the prediction column
;;; exists at all — during the build it caught two probe defects that
;;; a plain engine-vs-Saxon differential would have scored as
;;; agreement, because both processors answered the empty set to a
;;; question neither was being asked.
;;;
;;; The 24 cells this engine currently gets wrong are DECLARED in
;;; *KNOWN-DIVERGENCES* and ratcheted in both directions: fixing one
;;; without deleting its line fails here too.

(defun test-guard-compare-matrix ()
  "Guard 29 — the comparison operators' truth table (compare-matrix,
   2026-08-24). Every (family × family × op-class × value/general)
   cell, predicted from a transcription of XPath 3.1 appendix B.2 and
   frozen only after a full Saxon arbitration read ZERO spec-wrong
   cells; the engine's 658 divergences are DECLARED in a generated
   ledger and ratcheted in both directions. The gate runs it
   UNARBITRATED — the predictions are Saxon-verified data, and
   re-paying 1444 Saxon transforms every run buys nothing; re-run
   (compare-matrix:check :arbitrate t) by hand when the PREDICTIONS
   change."
  (format t "~%--- Guard 29: comparison matrix ---~%")
  (let ((file (merge-pathnames "test/compare-matrix.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
    (if (not (probe-file file))
        (check "guard29 compare-matrix source is present" t nil)
        (progn
          (unless (find-package "COMPARE-MATRIX")
            (handler-case (load file) (error () nil)))
          (let ((checker (and (find-package "COMPARE-MATRIX")
                              (find-symbol "CHECK" "COMPARE-MATRIX"))))
            (if (not (and checker (fboundp checker)))
                (check "guard29 compare-matrix loaded" t nil)
                (multiple-value-bind (pass fail)
                    (funcall checker :verbose t :arbitrate nil)
                  (check "guard29 every comparison cell is as declared" 0 fail)
                  ;; 1444 -> 1570 by the review of bucket 2
                  ;; (2026-08-24): equal-operand ord cells, which the
                  ;; distinct-operand matrix was blind to by
                  ;; construction and which hid a real le/ge bug.
                  (check "guard29 the matrix has not shrunk" t (>= pass 1570))
                  ;; The engine and the matrix must read B.2 the SAME
                  ;; WAY — the engine from a value's dynamic type at
                  ;; runtime, the matrix from the family it generated.
                  ;; Item 24's phases 2-6 make the dispatch obey the
                  ;; table bucket by bucket; a route that disagreed
                  ;; would drain the wrong cells, so this is checked
                  ;; every gate rather than once.
                  (let ((agreef (find-symbol "CHECK-B2-AGREEMENT" "COMPARE-MATRIX")))
                    (when (and agreef (fboundp agreef))
                      (multiple-value-bind (agree disagree) (funcall agreef :verbose t)
                        (check "guard29 engine and matrix read B.2 alike" 0 disagree)
                        (check "guard29 B.2 agreement covers the matrix" t (>= agree 1444)))))
                  ;; The composition algebra (src/types/compare-table.lisp,
                  ;; review of item 24 bucket 2, 2026-08-24) derives which
                  ;; pairs le/ge MUST guard explicitly — every pair where
                  ;; B.2 defines eq but not order. This checks the matrix
                  ;; actually carries a confirming cell for each one,
                  ;; rather than covering them by accident, which is how
                  ;; the duration bug that review found stayed invisible
                  ;; through bucket 2's own 1444/0 green.
                  (let ((leakf (find-symbol "CHECK-LEAK-COVERAGE" "COMPARE-MATRIX")))
                    (when (and leakf (fboundp leakf))
                      (multiple-value-bind (covered uncovered) (funcall leakf :verbose t)
                        (declare (ignorable covered))
                        (check "guard29 every B2-LEAK pair has a confirming cell" 0 uncovered))))
                  ;; The leak's DUAL (Fable review, 2026-08-24): a pair
                  ;; DECLARED for a composed operator that one of its
                  ;; unconditionally-evaluated components cannot handle
                  ;; would signal on a comparison the spec DEFINES.
                  ;; Zero today because +b2-ord+ is pairwise a subset
                  ;; of +b2-eq+ — a load-bearing relation between the
                  ;; two tables that nothing else checks.
                  (let ((starvef (find-symbol "B2-STARVATION"
                                              "CL-XML-VOCABULARIES/TYPES")))
                    (when (and starvef (fboundp starvef))
                      (let ((starved (loop for op in '(:eq :ne :lt :gt :le :ge)
                                           sum (length (funcall starvef op)))))
                        (check "guard29 no composed operator starves a declared pair"
                               0 starved))))
                  ;; B2-DEFINED-P reads a matrix built once from the
                  ;; tables (2026-12-15: the list search per comparison
                  ;; was 6.8% of a QT3 slice's CPU). The matrix must give
                  ;; its definition's answer on every cell, a family
                  ;; outside the set and NIL included.
                  (let ((fast (find-symbol "B2-DEFINED-P" "CL-XML-VOCABULARIES/TYPES"))
                        (slow (find-symbol "%B2-DEFINED-P-BY-SEARCH" "CL-XML-VOCABULARIES/TYPES"))
                        (fams (find-symbol "+B2-FAMILIES+" "CL-XML-VOCABULARIES/TYPES")))
                    (when (and slow (fboundp slow))
                      (let ((families (list* nil :no-such-family (symbol-value fams))))
                        (check "guard29 the B.2 matrix gives the table search's answer"
                               0
                               (loop for c in '(:eq :ord)
                                     sum (loop for v in '(nil :4.0)
                                               sum (loop for a in families
                                                         sum (loop for b in families
                                                                   count (not (eq (funcall fast c a b v)
                                                                                  (funcall slow c a b v))))))))))))))))))

(defun test-guard-cast-matrix ()
  "Guard 30 -- the casting operators' truth table (cast-matrix,
   declared-domain-tables item 2, 2026-08-24). Every (source-kind x
   target-type) FAMILY-castability cell (F&O 19.1) plus a LEXICAL-
   invalidity cell per target, predicted from the engine's own
   CL-XML-VOCABULARIES/EVAL:+CAST-MATRIX+ (imported, not re-
   transcribed -- unlike comparison, this table already existed and
   was already correct; the instrument's contribution is proving
   that and guarding it, not fixing a bug) and frozen only after a
   full Saxon arbitration read ZERO spec-wrong cells. 405/405 clean:
   no declared divergences to ratchet, unlike guard 29's 658 -- so
   this guard has no ledger, only a shrink floor.

   That floor read 377 from the original freeze until 2026-08-25 and
   was STALE by then: the live count was already 381, four cells
   having accrued from later target/lexical rows without the floor
   following. Recorded rather than quietly corrected, because it is
   the failure mode a shrink floor has -- it only ever catches
   SHRINKAGE, so drift upward leaves it silently slack, and a floor
   four under the truth would not have noticed four cells being
   deleted. task_30fc27db then added 18 (the xs:error target row, one
   cell per source row, once CAST-TARGET-FAMILY/CAST-ALLOWED-P gave
   it its own family instead of leaking through :OTHER's :ALL row)
   and 6 error-CODE cells: 381 + 18 + 6 = 405.

   What this guard can and cannot catch, precisely: CAST-MATRIX's
   own PREDICTED-FAMILY reads the SAME live +CAST-MATRIX+ the engine
   consults, so a bug IN THE TABLE moves both together and is
   INVISIBLE here by construction -- exactly guard 29's own reasoning
   (the table's spec-correctness is Saxon's job, done once; re-run
   (cast-matrix:check :arbitrate t) by hand if +CAST-MATRIX+ or
   +CAST-TARGET-FAMILIES+ change). What this guard DOES catch is
   engine drift AWAY from the table it is supposed to consult --
   falsified by neutering CAST-VALUE's own gate-check (the (unless
   (cast-allowed-p ...) (eval-error ...)) in src/eval/eval.lisp)
   rather than the table, which is the only falsification that can
   actually distinguish the two."
  (format t "~%--- Guard 30: cast matrix ---~%")
  (let ((file (merge-pathnames "test/cast-matrix.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
    (if (not (probe-file file))
        (check "guard30 cast-matrix source is present" t nil)
        (progn
          (unless (find-package "CAST-MATRIX")
            (handler-case (load file) (error () nil)))
          (let ((checker (and (find-package "CAST-MATRIX")
                              (find-symbol "CHECK" "CAST-MATRIX"))))
            (if (not (and checker (fboundp checker)))
                (check "guard30 cast-matrix loaded" t nil)
                (multiple-value-bind (pass fail)
                    (funcall checker :verbose t :arbitrate nil)
                  (check "guard30 every cast cell is as declared" 0 fail)
                  (check "guard30 the matrix has not shrunk" t (>= pass 405)))))))))

(defun test-guard-rdf-compare-matrix ()
  "Guard 31 -- the SPARQL comparison operators' truth table
   (rdf-compare-matrix, declared-domain-tables item 1, 2026-08-24).
   %RDF-COMPARE (src/sparql/dispatch/equality.lisp, CC 102, the risk
   ledger's #1) already carried its decision table as a docstring;
   src/sparql/dispatch/rdf-compare-table.lisp transcribes it as data
   (22 rows -- the requisite variety CC's answerable to; CC has moved
   twice since the 102 above was measured, see the ledger) and
   test/rdf-compare-matrix.lisp is the ENGINE-VS-TABLE agreement
   check, same shape as guard 29/30's.

   NO LIVE ORACLE, unlike guard 29/30's Saxon arbitration -- no SPARQL
   reference engine is available in this environment (checked
   2026-08-24: no Jena, no rdflib). This guard's correctness rests on
   careful transcription against the W3C spec text plus the DAWG
   suite (test/sparql-dawg, wired separately into this gate) as a
   backstop, NOT on an independent arbiter -- so unlike guard 29/30 a
   TABLE bug could in principle move prediction and engine together.
   What this guard reliably catches is drift between %RDF-COMPARE and
   its own declared table, which is exactly what it caught during the
   build: XNUM:XPATH-DECIMAL (the atomized xsd:decimal wrapper) failed
   NUMBERP and fell through the entire cond ladder to INCOMP, so
   `?x = ?y` for equal xsd:decimal bindings signalled a type error
   instead of TRUE -- fixed in equality.lisp's NUMERIC-TYPED-LITERAL-
   >NUMBER. Falsified by neutering %RDF-COMPARE's boolean arm, not the
   shared row list, per guard 29/30's own reasoning about which
   falsification can actually distinguish 'the table is wrong' from
   'the engine ignores the table'. (f5de599's docstring named
   RDF-TERM-SHAPE's :bool branch here; that was the falsification
   ATTEMPT that crashed, not the one that ran.)

   The Opus review of f5de599 raised the cell count 47 -> 52 and the
   row count 20 -> 21. Findings, each with its own pinning cell:
   the undeclared :IDENTITY row (%RDF-COMPARE line 251's `(eq a b)`,
   the only arm that answers for a value no other row recognises);
   RDF-TERM-SHAPE classifying XNUM:XPATH-DECIMAL as :NUMBER in
   :rdfterm mode, which made the walker signal TYPE-ERROR on a shape
   the engine reaches routinely; and the matrix's own KIND-RANK
   classifying in :value mode where %KIND-RANK sees the RAW term.
   f5de599 also excluded atomized cells from RDFTERM-EQUAL-P on the
   ground that sameTerm never sees an atomized value -- measured
   false (the term-shadow rewrite was INERT: SHADOW-ARG-IF-VARIABLE
   guarded on a string where PARSE-XPATH emits a symbol, so it never
   fired for a real variable reference; see BUILD-CELL), so all four
   entry points now run on all cells. And its independently re-
   derived pre-coercion dropped %RDF-COMPARE's `(or … a)` fallback,
   so an ill-formed xsd:date whose parser answers NIL WITHOUT
   signalling (\"2024-13-45\") classified :UNBOUND and predicted
   :INCOMP against a clean engine answer.

   2026-08-24, @grammar/SPARQL-term-shadow fixed (main.lisp's
   SHADOW-ARG-IF-VARIABLE, eval.lisp's COLLECT-VARIABLE-REFERENCES):
   the exclusion above is no longer just wrong in theory, it is
   reachable in practice -- EQ/NE (mapped from SPARQL =/!=) now really
   do receive the RAW term for a shadowed variable, which surfaced a
   SECOND, previously-masked gap the fix's own regression testing
   found: a raw xsd:boolean literal had no dedicated shape in either
   %RDF-COMPARE or this table (:OPAQUE-LITERAL, comparing \"0\" and
   \"false\" -- the same VALUE -- as UNEQUAL; W3C data-r2/expr-equals'
   eq-bool caught it, 2 rows where 6 were expected). Fixed with a
   third pre-coercion, BOOLEAN-TYPED-LITERAL->KEYWORD, independently
   re-derived in rdf-compare-table.lisp per this guard's own
   discipline. Cell count 52 -> 53, row count unchanged at 21 (the
   fix makes MORE inputs reach the existing :BOOLEAN / :BOOLEAN-MIXED
   rows, not new rows).

   2026-08-24, task_b2e04911 (also Opus's review of f5de599): NaN/INF.
   READ-FROM-STRING cannot read \"NaN\" / \"INF\" / \"-INF\", valid
   xsd:double/xsd:float lexical forms per XSD 1.1, so a non-finite
   literal fell through NUMERIC-TYPED-LITERAL->NUMBER unparsed, stayed
   an opaque literal, and compared by LEX -- \"NaN\"^^xsd:double =
   \"NaN\"^^xsd:double answered TRUE where §17.3 routes two xsd:doubles
   to op:numeric-equal, for which NaN=NaN is FALSE per F&O 10.4. THIS
   IS THE BLIND SPOT THE GUARD'S OWN NO-LIVE-ORACLE SECTION NAMES: the
   table's old pre-coercion had the identical READ-FROM-STRING gap, so
   it AGREED with the wrong engine answer -- 52/52 green never saw it.
   Fixed both sides with XNUM:PARSE-XNUM (general codebase
   infrastructure, not the narrow coercion under audit -- reused
   directly per this file's own predicate-vs-coercion distinction) and
   a new declared row, :NUMERIC-NAN (F&O 10.4.4's own explicit NaN
   carve-out is a separately normative sentence, not folded into
   :NUMERIC's general rule; :+INF/:-INF get no such carve-out and stay
   on the :NUMERIC row). Cell count 53 -> 62, row count 21 -> 22."
  (format t "~%--- Guard 31: RDF compare matrix ---~%")
  (handler-case (load-without-reload "cl-xml-vocabularies/sparql") (error () nil))
  (let ((file (merge-pathnames "test/rdf-compare-matrix.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
    (if (not (probe-file file))
        (check "guard31 rdf-compare-matrix source is present" t nil)
        (progn
          (unless (find-package "RDF-COMPARE-MATRIX")
            (handler-case (load file) (error () nil)))
          (let ((checker (and (find-package "RDF-COMPARE-MATRIX")
                              (find-symbol "CHECK" "RDF-COMPARE-MATRIX"))))
            (if (not (and checker (fboundp checker)))
                (check "guard31 rdf-compare-matrix loaded" t nil)
                (multiple-value-bind (pass fail) (funcall checker :verbose t)
                  (check "guard31 every rdf-compare cell is as declared" 0 fail)
                  (check "guard31 the matrix has not shrunk" t (>= pass 65))
                  (let ((covf (find-symbol "CHECK-COVERAGE" "RDF-COMPARE-MATRIX")))
                    (when (and covf (fboundp covf))
                      (multiple-value-bind (covered missing) (funcall covf :verbose t)
                        (declare (ignorable covered))
                        (check "guard31 every declared row has a confirming cell"
                               0 (length missing))))))))))))

;;; ===================================================================
;;; Guard 32 — a `#.` reader form in an RDF literal's lexical form
;;; must never execute (backlog_security_hardening, 2026-08-24)
;;; ===================================================================
;;;
;;; The vulnerability, found by the Opus review of declared-domain-
;;; tables item 1 (f5de599) and fixed the same day: ~13 SPARQL call
;;; sites parsed an rdf:literal's lexical form with READ-FROM-STRING
;;; without binding *READ-EVAL* to NIL. *READ-EVAL* defaults to T, so
;;; a `#.(...)` reader form embedded in ordinary Turtle/SPARQL input
;;; — no special syntax needed, just a typed literal — was EVALUATED
;;; at parse time. Confirmed end to end: a graph with
;;; `"#.(setf cl-user::*pwned* :rce)"^^xsd:integer` reaching an
;;; ordinary FILTER(?x = ?y) executed arbitrary Lisp.
;;;
;;; Every site was switched to XNUM:PARSE-XNUM (a hand-rolled character
;;; scanner with no CL reader involved at all — immune by construction,
;;; not just by an extra binding) or, where PARSE-XNUM's numeric-only
;;; grammar doesn't fit (JSON number literals in src/fn/json.lisp),
;;; *READ-EVAL* NIL directly. What makes the fix DURABLE rather than a
;;; one-time patch is this guard: it feeds the payload through every
;;; site's real entry point with *READ-EVAL* at its ORDINARY value (T)
;;; — the guard does NOT bind *READ-EVAL* itself, because doing so
;;; would make even an unprotected, regressed site look safe. If a
;;; future edit reintroduces a bare READ-FROM-STRING anywhere on this
;;; list, the canary fires and this guard fails loudly.

(defvar *guard32-canary* nil)

(defun guard32-payload (datatype-suffix)
  "A literal whose lexical form is a `#.` reader form that flips
   *GUARD32-CANARY*, typed as DATATYPE-SUFFIX (an xsd: local name).
   Used unevaluated by every safe coercion; used AS a live payload by
   any coercion still calling bare READ-FROM-STRING."
  (cl-xml-vocabularies/rdf:typed-literal
   "#.(setf cl-xml-vocabularies/test::*guard32-canary* :pwned)"
   (concatenate 'string cl-xml-vocabularies/rdf:+xsd-namespace+ datatype-suffix)))

(defun guard32-check-inert (label thunk)
  "Run THUNK (which should invoke one coercion path on a #.-bearing
   literal), then assert *GUARD32-CANARY* is still NIL. Errors from
   THUNK itself are fine and expected (an ill-formed / unparseable
   literal is supposed to signal or return NIL) — only the canary
   firing is a guard failure."
  (setf *guard32-canary* nil)
  (handler-case (funcall thunk) (error () nil) (condition () nil))
  (check (format nil "guard32 ~A never evaluates the payload" label)
         nil *guard32-canary*))

(defun test-guard-read-eval-inert ()
  "Guard 32 -- see the section header above for the vulnerability and
   fix. Exercises the coercion functions directly (most are internal,
   reached via SPARQL:: — the precise regression target, independent
   of which public entry point happens to call them today) plus two
   full SPARQL-query paths matching the original PoC and its EBV
   sibling, so both the unit-level fix and the end-to-end behaviour
   are pinned."
  (format t "~%--- Guard 32: #. reader forms stay inert ---~%")
  (handler-case (load-without-reload "cl-xml-vocabularies/sparql") (error () nil))
  (if (not (find-package "CL-XML-VOCABULARIES/SPARQL"))
      (check "guard32 sparql system loaded" t nil)
      (let ((int-lit (guard32-payload "integer"))
            (dec-lit (guard32-payload "decimal"))
            (dbl-lit (guard32-payload "double"))
            (flt-lit (guard32-payload "float")))
        ;; Unit-level: each fixed coercion function, directly.
        (guard32-check-inert "NUMERIC-TYPED-LITERAL->NUMBER"
          (lambda () (funcall (find-symbol "NUMERIC-TYPED-LITERAL->NUMBER" "CL-XML-VOCABULARIES/SPARQL") int-lit)))
        (guard32-check-inert "TERM-NUMERIC-VALUE"
          (lambda () (funcall (find-symbol "TERM-NUMERIC-VALUE" "CL-XML-VOCABULARIES/SPARQL") int-lit)))
        (guard32-check-inert "NUMERIC-COERCE-ONE"
          (lambda () (funcall (find-symbol "NUMERIC-COERCE-ONE" "CL-XML-VOCABULARIES/SPARQL") dec-lit)))
        (guard32-check-inert "NUMERIC-LESS-P"
          (lambda () (funcall (find-symbol "NUMERIC-LESS-P" "CL-XML-VOCABULARIES/SPARQL") int-lit 5)))
        (guard32-check-inert "PARSE-NUMERIC-LITERAL (solution-compare)"
          (lambda () (funcall (find-symbol "PARSE-NUMERIC-LITERAL" "CL-XML-VOCABULARIES/SPARQL") int-lit)))
        (guard32-check-inert "%RDF-PRE-COERCE-VALUE-MODE (rdf-compare-table)"
          (lambda () (funcall (find-symbol "%RDF-PRE-COERCE-VALUE-MODE" "CL-XML-VOCABULARIES/SPARQL") int-lit)))
        (guard32-check-inert "ATOMIZE-FOR-XPATH decimal branch"
          (lambda () (funcall (find-symbol "ATOMIZE-FOR-XPATH" "CL-XML-VOCABULARIES/SPARQL") dec-lit)))
        (guard32-check-inert "ATOMIZE-FOR-XPATH double branch"
          (lambda () (funcall (find-symbol "ATOMIZE-FOR-XPATH" "CL-XML-VOCABULARIES/SPARQL") dbl-lit)))
        (guard32-check-inert "SPARQL-EBV-EXTENSION numeric branch"
          (lambda () (funcall (find-symbol "SPARQL-EBV-EXTENSION" "CL-XML-VOCABULARIES/SPARQL") int-lit)))
        (guard32-check-inert "|cast| xsd:float"
          (lambda () (funcall (find-symbol "|cast|" "|com.afluentlife.sparql-fn|")
                               (concatenate 'string cl-xml-vocabularies/rdf:+xsd-namespace+ "float")
                               (cl-xml-vocabularies/rdf:literal-lexical-form flt-lit))))
        ;; End-to-end: the original PoC (FILTER equality) and its EBV
        ;; sibling (FILTER(?x) truthiness), through the real parser.
        (let ((payload-ttl
                (format nil "@prefix ex: <http://ex/> . ex:s ex:p \"#.(setf cl-xml-vocabularies/test::*guard32-canary* :pwned)\"^^<~Ainteger> ; ex:q \"5\"^^<~Ainteger> ."
                        cl-xml-vocabularies/rdf:+xsd-namespace+
                        cl-xml-vocabularies/rdf:+xsd-namespace+)))
          (flet ((run (q)
                   (let* ((graph (cl-xml-vocabularies/rdf:read-turtle-from-string payload-ttl))
                          (ds (cl-xml-vocabularies/rdf:make-dataset :default-graph graph :named-graphs nil)))
                     (cl-xml-vocabularies/sparql:eval-s-sparql
                      (cl-xml-vocabularies/sparql:parse-sparql q)
                      :dataset ds))))
            (guard32-check-inert "end-to-end FILTER(?x = ?y)"
              (lambda ()
                (run "PREFIX ex: <http://ex/> SELECT ?x WHERE { ex:s ex:p ?x . ex:s ex:q ?y . FILTER(?x = ?y) }")))
            (guard32-check-inert "end-to-end FILTER(?x) EBV"
              (lambda ()
                (run "PREFIX ex: <http://ex/> SELECT ?x WHERE { ex:s ex:p ?x . FILTER(?x) }"))))))))

;;; ===================================================================
;;; Guard 33 — the W3C SPARQL 1.0 leaf manifests, ratcheted
;;; ===================================================================
;;;
;;; WHY THIS EXISTS, and it is the sharpest lesson of the item-1 arc:
;;; the gate's only end-to-end SPARQL coverage was 11 hand-translated
;;; cases (RUN-CURATED). src/sparql/README.md claimed "410 / 410" until
;;; Fable's closing assessment measured it and corrected the number.
;;; Every correctness claim in that arc — the declared-domain table,
;;; guard 31's agreement check, three separate bug fixes — leaned on a
;;; backstop an order of magnitude thinner than advertised.
;;;
;;; The corpus was on disk the whole time (test/rdf-tests/sparql/
;;; sparql10/*/manifest.ttl) and simply unwired. Measured 2026-08-24
;;; while reviewing the three followup commits: those commits moved
;;; this sweep from 261 to 280 passing — NINETEEN W3C conformance
;;; tests, including the whole term-aware-builtin family (str, lang,
;;; datatype, isLiteral, sameTerm, LangMatches, regex) that the inert
;;; term-shadow rewrite had been silently breaking. The gate saw none
;;; of it, in either direction. That is the gap this guard closes.
;;;
;;; Ratcheted, not asserted-green: three cases fail for reasons that
;;; PRE-DATE the arc (verified by re-running the sweep at 82418c0),
;;; declared rather than fixed, so a NEW failure is a gate
;;; failure while the known three stay visible and named. Since
;;; internal record of 2026-11-24 (decision of 2026-11-23) the declaration is not here: it is the
;;; manifest ceilings' booking, read by GUARD33-DECLARED-FAILURES.
;;;
;;; NOT the whole corpus: RUN-MANIFEST cannot follow mf:include, so
;;; the top-level sparql11/manifest-all.ttl still reads zero entries
;;; and sparql11 remains unwired. Leaf manifests only. Naming the
;;; limit here rather than letting "wired to the gate" imply more than
;;; it does — the exact failure mode the 410 claim had.

(defparameter +guard33-sparql10-dirs+
  '("algebra" "ask" "basic" "bnode-coreference" "boolean-effective-value"
    "bound" "cast" "construct" "dataset" "distinct" "expr-builtin"
    "expr-equals" "expr-ops" "graph" "i18n" "open-world" "optional-filter"
    "optional" "reduced" "regex" "solution-seq" "sort" "triple-match"
    "type-promotion")
  "Every sparql10 subdirectory whose manifest.ttl is a LEAF (no
   mf:include). Enumerated rather than globbed so a corpus that grows
   a directory does not silently change what the gate asserts.")

(defun guard33-declared-failures ()
  "The cases guard33 lets fail, `DIR/NAME': since 2026-11-24 (internal record of 2026-11-24,
   decision of 2026-11-23) no list of its own but the names
   *MANIFEST-UNAPPROVED-CEILINGS* (test/sparql-dawg/manifest.lisp, the one
   home for the gate's SPARQL failure bookings) books for the sparql10
   manifests it runs, read through BOOKED-MANIFEST-FAILURES. A booking
   removed there reds sparql-manifest-ceilings and this guard alike; NIL
   when sparql-dawg did not load (the runner check then fails).

   Its own list held, until then, `open-world/date-1' (mf:requires
   mf:XsdDateOperations; its reason now beside its booking there), as the
   ceilings did: internal record of 2026-11-23's R2. Before that it held
   `optional-filter/dawg-optional-filter-005-not-simplified', REMOVED
   2026-11-23 (passes since the OPTIONAL translation lifts only the body's
   own filters, SPARQL 1.1 Query §18.2.2.6, internal record of 2026-11-23), and `expr-ops/Unary
   Plus with various datatype', REMOVED 2026-08-24 (passing as a side
   effect of task_2178bf17's NUMERIC-LESS-P/NUMERIC-COERCE-ONE
   XNUM:XPATH-DECIMAL clauses; guard 33 itself caught the stale entry).

   Removing a booking when the case starts passing is the ratchet's other
   direction, exactly as guard 29's divergence ledger works."
  (let ((booked (let ((pkg (find-package "CL-XML-VOCABULARIES/SPARQL-DAWG")))
                  (and pkg (find-symbol "BOOKED-MANIFEST-FAILURES" pkg)))))
    (when (and booked (fboundp booked))
      (loop for d in +guard33-sparql10-dirs+
            append (mapcar (lambda (name) (format nil "~A/~A" d name))
                           (funcall booked (format nil "sparql/sparql10/~A/manifest.ttl" d)))))))

(defun test-guard-sparql10-manifests ()
  "Guard 33 — see the section header for why the gate had no real
   SPARQL conformance coverage until this landed."
  (format t "~%--- Guard 33: W3C SPARQL 1.0 leaf manifests ---~%")
  (handler-case (load-without-reload "cl-xml-vocabularies/sparql-dawg") (error () nil))
  (let ((runner (let ((pkg (find-package "CL-XML-VOCABULARIES/SPARQL-DAWG")))
                  (and pkg (find-symbol "RUN-MANIFEST" pkg)))))
    (if (not (and runner (fboundp runner)))
        (check "guard33 sparql-dawg manifest runner is available" t nil)
        (let ((passed 0) (failing '()))
          (dolist (d +guard33-sparql10-dirs+)
            (let ((res (handler-case
                           (funcall runner (format nil "sparql/sparql10/~A/manifest.ttl" d)
                                    :verbose nil :only-approved nil)
                         (error () :unreadable))))
              (cond
                ;; A manifest that will not read is NOT zero failures —
                ;; it is zero INFORMATION, and the shrink check below is
                ;; what catches it rather than a silent skip. (The
                ;; crap-ratchet's own founding bug: 95 ledger entries
                ;; matched nothing and it passed having checked nothing.)
                ((eq res :unreadable)
                 (push (format nil "~A/<manifest unreadable>" d) failing))
                (t
                 (dolist (r res)
                   (if (eq (getf r :status) :pass)
                       (incf passed)
                       (push (format nil "~A/~A" d (getf r :id)) failing)))))))
          (let* ((declared (guard33-declared-failures))
                 (undeclared (sort (set-difference failing declared :test #'string=)
                                   #'string<))
                 (fixed (sort (set-difference declared failing :test #'string=)
                              #'string<)))
            (when undeclared
              (format t "~&  NEW SPARQL conformance failures:~%")
              (dolist (u undeclared) (format t "    ~A~%" u)))
            (when fixed
              (format t "~&  now PASSING — remove from *MANIFEST-UNAPPROVED-CEILINGS* (test/sparql-dawg/manifest.lisp):~%")
              (dolist (f fixed) (format t "    ~A~%" f)))
            (check "guard33 no undeclared SPARQL conformance failures" 0 (length undeclared))
            (check "guard33 declared-failure list has no stale entries" 0 (length fixed))
            ;; 280 measured 2026-08-24 after the three followup commits
            ;; (261 before them); 281 at 7ae32c03, 279 while sort-6 and
            ;; sort-8 were judged in order and failed, booked by name
            ;; (internal record of 2026-11-28, decision of 2026-11-28), and 281 again since the kinds
            ;; are ranked first in ORDER BY (internal record of 2026-11-29, decision of 2026-10-06).
            ;; A shrink means coverage was lost, which an all-green
            ;; failure check alone cannot see.
            (check "guard33 the sweep has not shrunk" t (>= passed 281)))))))

;;; ===================================================================
;;; Guard 34 — W3C SPARQL 1.1 aggregates (real coverage for the
;;; eval-form-on-solution symbol/string bug, task_2178bf17)
;;; ===================================================================
;;;
;;; sparql11/aggregates/manifest.ttl is a LEAF (no mf:include) that
;;; RUN-MANIFEST can already read directly — sparql11 as a whole
;;; remains unwired (see guard 33's header), but this one directory
;;; does not need the mf:include fix to be reachable.
;;;
;;; Measured 2026-08-24 with EVAL-FORM-ON-SOLUTION's pre-fix behavior
;;; (symbol/string mismatch left every simple-variable aggregate
;;; unable to find its binding) reinstated under unwind-protect:
;;; 11/47 pass. After the fix (plus the NUMERIC-COERCE-ONE /
;;; NUMERIC-LESS-P XNUM:XPATH-DECIMAL clauses): 38/47. This guard is
;;; the regression pin for that 27-test jump — guard 33's sparql10
;;; corpus has no aggregate functions at all (SPARQL 1.0 predates
;;; them) and could not have caught this bug.
;;;
;;; Ratcheted, not asserted-green: 2 cases fail for reasons unrelated
;;; to this fix (GROUP BY over a function call, COUNT(DISTINCT *) with
;;; GROUP BY) — declared rather than chased, exactly as guard 33
;;; declares its own three; since internal record of 2026-11-24 (decision of 2026-11-23) the
;;; declaration is the manifest ceilings' booking, read by
;;; GUARD34-DECLARED-FAILURES.
;;;
;;; The COUNT 8..12 mf:NegativeSyntaxTest11 quintet (each query
;;; DELIBERATELY illegal — projecting a variable/expression that is
;;; not a group key, per §18.2.4.1) was declared here until the
;;; parser grew the @grammar/Aggregate-projection-validity check
;;; (main.lisp SP-CHECK-AGGREGATE-PROJECTION): 40/47 → 45/47.

(defun guard34-declared-failures ()
  "The cases guard34 lets fail: since 2026-11-24 (internal record of 2026-11-24, decision of 2026-11-23)
   no list of its own but the names *MANIFEST-UNAPPROVED-CEILINGS*
   (test/sparql-dawg/manifest.lisp, the one home for the gate's SPARQL
   failure bookings) books for sparql11/aggregates, read through
   BOOKED-MANIFEST-FAILURES — `COUNT(DISTINCT *) with GROUP BY', which its
   own list and the ceilings both booked until then. NIL when sparql-dawg
   did not load (the runner check then fails).

   \"GROUP BY with a function\" was declared here too, with the note
   that the mechanism worked on simple data and \"whatever fails is
   specific to the W3C data set. Unexamined further.\" It was never
   examined, and it did not need to be: the 2026-09-08 repair to
   ATOMIZE-FOR-XPATH's xsd:decimal arm fixed it as a side effect,
   because the data set's decimals had never been atomizing. THE
   STALENESS CHECK IS WHAT NOTICED — the case started passing and the
   guard failed on the entry that no longer describes anything, which
   is the only reason this docstring is being corrected rather than
   quietly outliving its subject."
  (let ((booked (let ((pkg (find-package "CL-XML-VOCABULARIES/SPARQL-DAWG")))
                  (and pkg (find-symbol "BOOKED-MANIFEST-FAILURES" pkg)))))
    (when (and booked (fboundp booked))
      (funcall booked "sparql/sparql11/aggregates/manifest.ttl"))))

(defun test-guard-sparql11-aggregates ()
  "Guard 34 — see the section header for provenance and the measured
   before/after pass counts."
  (format t "~%--- Guard 34: W3C SPARQL 1.1 aggregates manifest ---~%")
  (handler-case (load-without-reload "cl-xml-vocabularies/sparql-dawg") (error () nil))
  (let ((runner (let ((pkg (find-package "CL-XML-VOCABULARIES/SPARQL-DAWG")))
                  (and pkg (find-symbol "RUN-MANIFEST" pkg)))))
    (if (not (and runner (fboundp runner)))
        (check "guard34 sparql-dawg manifest runner is available" t nil)
        (let ((res (handler-case
                       (funcall runner "sparql/sparql11/aggregates/manifest.ttl"
                                :verbose nil :only-approved nil)
                     (error () :unreadable))))
          (if (eq res :unreadable)
              (check "guard34 sparql11/aggregates manifest is readable" t nil)
              (let* ((failing (loop for r in res
                                     unless (eq (getf r :status) :pass)
                                       collect (getf r :id)))
                     (passed (- (length res) (length failing)))
                     (declared (guard34-declared-failures))
                     (undeclared (sort (set-difference failing declared :test #'string=)
                                       #'string<))
                     (fixed (sort (set-difference declared failing :test #'string=)
                                  #'string<)))
                (when undeclared
                  (format t "~&  NEW SPARQL 1.1 aggregate failures:~%")
                  (dolist (u undeclared) (format t "    ~A~%" u)))
                (when fixed
                  (format t "~&  now PASSING — remove from *MANIFEST-UNAPPROVED-CEILINGS* (test/sparql-dawg/manifest.lisp):~%")
                  (dolist (f fixed) (format t "    ~A~%" f)))
                (check "guard34 no undeclared SPARQL 1.1 aggregate failures" 0 (length undeclared))
                (check "guard34 declared-failure list has no stale entries" 0 (length fixed))
                (check "guard34 the sweep has not shrunk" t (>= passed 45))))))))

;;; ── Guard 35: W3C SPARQL Results JSON (.srj) ────────────────────────
;;;
;;; The 2026-08-25 .srj reader landed with its only coverage being two
;;; aggregates cases (guard 34) that are both SELECT-over-typed-literal.
;;; Everything else the reader claims in its docstrings — ASK true, ASK
;;; FALSE, uri, bnode, and the unbound-variable/OPTIONAL shape — was
;;; asserted and unexercised, which is the failure mode
;;; feedback_contract_claims_are_testable names: a docstring is a claim.
;;;
;;; sparql11/json-res is the W3C's own manifest for exactly this format
;;; and covers exactly those paths (jsonres01 SELECT *, 02 OPTIONAL, 03
;;; ASK true, 04 ASK false). Another leaf manifest, so RUN-MANIFEST
;;; reaches it directly despite sparql11 being unwired at the top level.
;;; All 4 passed on first run — this guard exists to keep them passing,
;;; not because it found something.
;;;
;;; Asserted green, not ratcheted: unlike guards 33/34 there is no
;;; declared-failure list, because there are no failures to declare.

(defun test-guard-sparql-results-json ()
  "Guard 35 — the .srj reader against the W3C json-res manifest."
  (format t "~%--- Guard 35: W3C SPARQL Results JSON manifest ---~%")
  (handler-case (load-without-reload "cl-xml-vocabularies/sparql-dawg") (error () nil))
  (let ((runner (let ((pkg (find-package "CL-XML-VOCABULARIES/SPARQL-DAWG")))
                  (and pkg (find-symbol "RUN-MANIFEST" pkg)))))
    (if (not (and runner (fboundp runner)))
        (check "guard35 sparql-dawg manifest runner is available" t nil)
        (let ((res (handler-case
                       (funcall runner "sparql/sparql11/json-res/manifest.ttl"
                                :verbose nil :only-approved nil)
                     (error () :unreadable))))
          (if (eq res :unreadable)
              (check "guard35 sparql11/json-res manifest is readable" t nil)
              (let ((failing (loop for r in res
                                   unless (eq (getf r :status) :pass)
                                     collect (getf r :id))))
                (when failing
                  (format t "~&  SPARQL Results JSON failures:~%")
                  (dolist (f failing) (format t "    ~A~%" f)))
                (check "guard35 every json-res case passes" 0 (length failing))
                ;; A RATCHET on the count, for the same reason guard 23
                ;; carries one: an empty manifest also reports zero
                ;; failures.
                (check "guard35 the manifest has not shrunk" t (>= (length res) 4)))))))
  ;; ── The refusal contract, pinned directly ─────────────────────────
  ;;
  ;; The manifest above only exercises WELL-FORMED documents. Measured
  ;; 2026-08-25 before the fix: a corrupt .srj — `{}`, a bare array,
  ;; an object with neither `boolean` nor `results` — read as an EMPTY
  ;; SELECT RESULT, which compares equal to an empty expected set and
  ;; can green a test that should fail (the silent-emptiness class of
  ;; task_2178bf17), and `\"boolean\": \"true\"` reported ASK=false —
  ;; a silently INVERTED answer. These checks pin the loud-refusal
  ;; behaviour the corpus can never exercise.
  (let* ((pkg (find-package "CL-XML-VOCABULARIES/SPARQL"))
         (reader (and pkg (find-symbol "READ-SPARQL-RESULTS-JSON-FROM-STRING" pkg)))
         (err-type (and pkg (find-symbol "SPARQL-ERROR" pkg))))
    (if (not (and reader (fboundp reader)))
        (check "guard35 .srj string reader is available" t nil)
        (progn
          (loop for (label . s)
                  in '(("top level not an object" . "[1,2,3]")
                       ("empty object" . "{}")
                       ("string-typed boolean" . "{\"head\":{},\"boolean\":\"true\"}")
                       ("boolean null" . "{\"head\":{},\"boolean\":null}")
                       ("results without bindings" . "{\"head\":{\"vars\":[\"x\"]},\"results\":{}}")
                       ("non-object binding set" . "{\"results\":{\"bindings\":[5]}}")
                       ("non-string binding value" . "{\"results\":{\"bindings\":[{\"x\":{\"type\":\"literal\",\"value\":5}}]}}"))
                do (check (format nil "guard35 refuses ~A as sparql-error" label)
                          :refused
                          (handler-case (progn (funcall reader s) :accepted)
                            (error (e)
                              (if (and err-type (typep e err-type))
                                  :refused
                                  (list :wrong-condition (type-of e)))))))
          ;; The refusals must not over-reach: the two legitimate
          ;; hard-to-distinguish neighbours still read correctly.
          (check "guard35 ASK false still reads as NIL, not a refusal"
                 '(nil :ask)
                 (handler-case
                     (multiple-value-bind (vars sols kind)
                         (funcall reader "{\"head\":{},\"boolean\":false}")
                       (declare (ignore vars))
                       (list sols kind))
                   (error () :error)))
          (check "guard35 empty bindings array still reads as empty SELECT"
                 '(nil :select)
                 (handler-case
                     (multiple-value-bind (vars sols kind)
                         (funcall reader "{\"head\":{\"vars\":[\"x\"]},\"results\":{\"bindings\":[]}}")
                       (declare (ignore vars))
                       (list sols kind))
                   (error () :error)))))))

;;; ── Guard 36: ItemType subtype judgment (§2.5.6.2) ──────────────────
;;;
;;; Declared-domain-tables item 5's first judgment (docs/typing-rung-
;;; scope.md §29), built 2026-08-25. src/types/subtype-table.lisp
;;; declares the ItemType KIND hierarchy (+ITEM-KIND-SUPERTYPE+, 14
;;; edges — XDM §2.7.4's diagram transcribed) as data; test/subtype-
;;; matrix.lisp expands it plus 36 hand-transcribed same-kind
;;; REFINEMENT cells (element/attribute name+type+nillable, map/array
;;; covariance, document-node nesting, atomic delegation, function
;;; variance) and 7 value-level cells into 299 checked cells.
;;;
;;; Unlike guard 29's B.2, §2.5.6.2 needed no Saxon arbitration loop —
;;; it is a literal spec enumeration, not something with genuinely
;;; ambiguous edges; the cells are TRANSCRIBED, not empirically
;;; probed, so this guard has no ratchet ledger, only a shrink floor.
;;;
;;; The build found TWO real bugs in ITEM-TYPE-SUBTYPE-P (src/eval/
;;; eval.lisp), both starvation — the failure mode docs/typing-rung-
;;; scope.md §29 predicted for this judgment (arithmetic's dispatch
;;; LEAKED; this one silently answers FALSE): it had NO arms for
;;; MAP-TEST / ARRAY-TEST at all (a map compared to ITSELF answered
;;; NIL, invisible to the MATCHES judgment's own map/array support
;;; but live for function-item coercion contravariance), and its
;;; node-kind arm compared only the bare kind keyword, so
;;; `element(foo) instance-of-relation element(bar)` answered T,
;;; ignoring name/type/nillable refinement entirely. Falsified by
;;; reinstating the OLD body under UNWIND-PROTECT: 24 of 299 cells
;;; failed: restored, 0/299.
;;;
;;; Also lands item 26 (docs/typing-rung-scope.md, duration subtype
;;; inferred from FIELDS rather than the constructed CLOS class,
;;; Saxon-arbitrated inverted on three cells) — DURATION-SUBTYPE now
;;; TYPECASEs the class directly; the matrix's *VALUE-LEVEL-CELLS*
;;; pin all three.
(defun test-guard-subtype-matrix ()
  "Guard 36 — the ItemType subtype judgment's truth table
   (subtype-matrix, declared-domain-tables item 5, 2026-08-25)."
  (format t "~%--- Guard 36: subtype matrix (§2.5.6.2) ---~%")
  (let ((file (merge-pathnames "test/subtype-matrix.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
    (if (not (probe-file file))
        (check "guard36 subtype-matrix source is present" t nil)
        (progn
          (unless (find-package "SUBTYPE-MATRIX")
            (handler-case (load file) (error () nil)))
          (let ((checker (and (find-package "SUBTYPE-MATRIX")
                              (find-symbol "CHECK" "SUBTYPE-MATRIX"))))
            (if (not (and checker (fboundp checker)))
                (check "guard36 subtype-matrix loaded" t nil)
                (multiple-value-bind (pass fail) (funcall checker :verbose t)
                  (check "guard36 every subtype cell is as declared" 0 fail)
                  (check "guard36 the matrix has not shrunk" t (>= pass 299)))))))))

;;; ── Guard 37: matches judgment (§2.5.5.2) ───────────────────────────
;;;
;;; Declared-domain-tables item 5, judgment 2 of 3 (docs/typing-rung-
;;; scope.md §29/§31), built 2026-08-25. CHECK-ITEM-TYPE (the matches
;;; chokepoint, CC 47) doesn't reduce to a lattice the way judgment
;;; 1's subtype relation did — matches(value, ItemType) is VALUE
;;; inspection, not two-ItemType comparison — so this is 45 cells
;;; transcribed from live probes and the spec text, not a declared
;;; table with its own cross-check. Guard 1 already covers the 7 bare
;;; node kinds exhaustively in both directions; this covers what
;;; guard 1 does not: parameterized forms (element/attribute name +
;;; type + nillable, document-node nesting, typed function/map/array
;;; tests), the non-node kinds (atomic-type, item(), the function
;;; family), schema-element/schema-attribute, xs:error, and CHECK-
;;; INSTANCE-OF's occurrence/empty-sequence composition.
;;;
;;; Extensive probing before touching anything found the dispatch
;;; solid — one narrow area held both real bugs, both starvation
;;; (matches judgment 1's own failure-mode inversion, not
;;; independently rediscovered): CHECK-ITEM-TYPE had NO arm at all
;;; for :SCHEMA-ATTRIBUTE — it never matched anything, for any
;;; attribute, validated or not (the grammar parses `schema-
;;; attribute(name)` fine; the dispatch had nowhere to send it except
;;; the `(t nil)` catch-all) — and `xs:error` (XPath 3.1 §2.5.5.4, the
;;; deliberately EMPTY type) raised XPST0051 at name-resolution
;;; instead of resolving and answering FALSE. The schema-attribute fix
;;; is NOT a copy of the pre-existing schema-element arm: an
;;; unvalidated ELEMENT defaults to xs:untyped but an unvalidated
;;; ATTRIBUTE defaults to xs:untypedAtomic (different XDM defaults,
;;; §6.2.3 and §6.3.3) — copying schema-element's exclusion check verbatim would
;;; have shipped a SECOND bug arriving with the fix for the first,
;;; excluding nothing and making every unvalidated attribute
;;; spuriously match.
;;;
;;; Also found, filed rather than fixed here (task_30fc27db, out of
;;; this judgment's scope): the xs:error fix newly exposed that item
;;; 2's closed cast-matrix has no distinct family for it, so `castable
;;; as xs:error` answers TRUE and `cast as xs:error` succeeds — both
;;; should always fail per the same spec section. Unobservable before
;;; this build, since XPST0051 previously short-circuited before ever
;;; reaching the cast matrix.
;;;
;;; RESOLVED (2026-08-25, same task): :ERROR is now its own
;;; XE:CAST-TARGET-FAMILY, hard-refused by XE:CAST-ALLOWED-P for every
;;; source-kind (it cannot ride :STRING/:OTHER's blanket :ALL row the
;;; way an ordinary unclassified family would), and CAST-VALUE raises
;;; err:FORG0001 — a DYNAMIC error, confirmed against the QT3TS
;;; bug-29173 resolution AND against live SaxonC-HE via
;;; xsl:try/$err:code — rather than the matrix's usual XPTY0004.
;;; Guard 30 (test-guard-cast-matrix below) carries a dedicated
;;; :error target row plus an error-CODE column in test/cast-
;;; matrix.lisp.
;;;
;;; The code column is the load-bearing half and did not exist until
;;; this fix was REVIEWED: `castable as` collapses every code to
;;; `false`, and in this engine EVAL-ERROR raises XPTY0004 and
;;; FORG0001 as the same XPATH-DYNAMIC-ERROR class, so
;;; CASTABLE-EXPRESSION-P swallows both identically. Guard 30 stayed
;;; fully green with the fix's error code reverted to XPTY0004 — the
;;; spec distinction the fix exists to make was invisible to all 399
;;; family cells. It now costs 4 failures. Same lesson as
;;; feedback_falsify_the_guard, one rung further in: falsifying the
;;; part of a fix that HAS a cell proves nothing about the part that
;;; does not.
;;;
;;; Also found in that review and fixed with it: `xs:error('x')` — the
;;; same cast written as a §18.1 constructor CALL, which CAST-VALUE's
;;; own docstring says routes through the identical pipeline — raised
;;; XPST0017 "unknown function", because XS-TYPE-CONSTRUCTOR-P gates
;;; on XT:TYPE-SYMBOL-FOR-NAME and the `xs` vocabulary has no symbol
;;; for the empty type. SaxonC-HE raises err:FORG0001 there. The
;;; sibling-disagreement shape EXTRACT-SINGLE-TYPE's docstring warns
;;; about, recurring one call site over.
;;;
;;; No twin-dispatch found: CHECK-ITEM-TYPE / CHECK-INSTANCE-OF are
;;; the SOLE consumer of every call site checked (TREAT AS, function-
;;; item coercion's approximated arm, XSLT context-item checks) — the
;;; item-4 "eight sites" shape this arc keeps finding elsewhere did
;;; not recur here.
;;;
;;; Falsified independently for both fixes (symbol-function swap under
;;; UNWIND-PROTECT, not merely code inspection): reinstating the
;;; pre-fix xs:error resolution fails 3/45; reinstating the missing
;;; schema-attribute arm fails 1/45 (the constructible cell — a
;;; VALIDATED schema-attribute positive match needs a live schema
;;; import this harness does not wire, the same honest limitation the
;;; pre-existing schema-element arm's own comment already states).
(defun test-guard-matches-matrix ()
  "Guard 37 — the instance-of/treat-as MATCHES judgment's regression
   net (matches-matrix, declared-domain-tables item 5, 2026-08-25)."
  (format t "~%--- Guard 37: matches matrix (§2.5.5.2) ---~%")
  (let ((file (merge-pathnames "test/matches-matrix.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
    (if (not (probe-file file))
        (check "guard37 matches-matrix source is present" t nil)
        (progn
          (unless (find-package "MATCHES-MATRIX")
            (handler-case (load file) (error () nil)))
          (let ((checker (and (find-package "MATCHES-MATRIX")
                              (find-symbol "CHECK" "MATCHES-MATRIX"))))
            (if (not (and checker (fboundp checker)))
                (check "guard37 matches-matrix loaded" t nil)
                (multiple-value-bind (pass fail) (funcall checker :verbose t)
                  (check "guard37 every matches cell is as declared" 0 fail)
                  ;; 45 -> 59: the kind-test NAME-resolution and
                  ;; processing-instruction(TARGET) cells
                  ;; (kind-test-prefix-resolution-2026-08). The floor is
                  ;; the point of the guard — raise it with the cells or
                  ;; they can be deleted without the gate noticing.
                  (check "guard37 the matrix has not shrunk" t (>= pass 59)))))))))

;;; ── Guard 38: coerce judgment (§3.1.5.2) ────────────────────────────
;;;
;;; Declared-domain-tables item 5, judgment 3 of 3 — the LAST judgment
;;; (docs/typing-rung-scope.md §29/§32), built 2026-08-25. coerce(value,
;;; SeqType) is XSLT's `as=` path (COERCE-ITEM-BY-PLAN / AS-ITEM-TYPE-
;;; PLAN, src/xslt/instructions.lisp) — §3.1.5.2's function conversion
;;; rules applied to whichever ItemType the as= string names. Like
;;; judgment 2, this doesn't reduce to a lattice; the matrix is 19
;;; cells transcribed from live probes, not a table with its own
;;; cross-check.
;;;
;;; Before this build COERCE-ITEM-BY-PLAN was correct for ATOMIC types
;;; (numeric/URI promotion, untypedAtomic casting — reviewed across
;;; several prior arcs) but had NO instance-of check for `map(*)`,
;;; `array(*)`, `function(*)`: all three fell through to the
;;; permissive `(t value)` floor, so `as="map(*)" select="1"` bound 1
;;; unchanged instead of raising XTTE0570 — the SAME starvation shape
;;; judgments 1 and 2 each found in their own dispatch. Fixed by
;;; threading a fifth AS-ITEM-TYPE-PLAN return value, KIND-SHAPE,
;;; through to COERCE-ITEM-BY-PLAN.
;;;
;;; The fix's OWN first draft repeated the pattern one level down: its
;;; new :FUNCTION arm checked only XPATH-FUNCTION-ITEM-P/FUNCTIONP,
;;; forgetting maps and arrays ARE function items too (§2.5.5.3) — a
;;; fact the fix's own docstring already stated but the code didn't
;;; implement. Caught by the matrix's own "function(*) admits a
;;; map"/"admits an array" cells failing on the first run (16/19);
;;; fixed by matching CHECK-ITEM-TYPE's FUNCTION-ITEM-MATCHES-TEST-P
;;; predicate exactly (adds HASH-TABLE-P and vectorp-not-string).
;;;
;;; A second failure on that same first run ("xs:integer vs
;;; untypedAtomic('5')") was the TEST HARNESS, not the fix: %RUN's
;;; stylesheet template used single-quote XML attribute delimiters,
;;; which a single-quoted XPath string literal inside a select=
;;; value (`xs:untypedAtomic('5')`) truncates early — a malformed
;;; document that "passed" by raising :ERROR for the wrong reason.
;;; Fixed in the matrix file itself (double-quote delimiters); the
;;; underlying coercion logic was already correct, confirmed by a
;;; standalone live probe before touching the harness.
;;;
;;; DELIBERATELY NOT extended to node kinds (element/attribute/
;;; document-node/...): the code's own pre-existing comment records
;;; why checking those needs a companion fix in EVALUATE-BINDING-
;;; SOURCE first (a body-valued variable's RTF wrapping would make a
;;; CORRECT value fail the check) — a different, already-tracked
;;; repair (XSLT30TS variable-0116/0117), not silently rolled into
;;; this narrower fix. Nor to TYPED map(K,V)/array(ST)/function
;;; signatures, which would need this file's own `(:kind LOCAL ARGS)`
;;; IR bridged to the XPath-side IR CHECK-ITEM-TYPE reads — a second
;;; representation this build does not touch.
;;;
;;; Falsified independently (symbol-function swap under UNWIND-
;;; PROTECT, not code inspection alone): suppressing KIND-SHAPE so
;;; COERCE-ITEM-BY-PLAN never sees it reproduces the pre-fix
;;; permissive floor and fails 4/19; restoring passes 19/19.
(defun test-guard-coerce-matrix ()
  "Guard 38 — the as= COERCE judgment's regression net (coerce-matrix,
   declared-domain-tables item 5, 2026-08-25)."
  (format t "~%--- Guard 38: coerce matrix (§3.1.5.2) ---~%")
  (let ((file (merge-pathnames "test/coerce-matrix.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
    (if (not (probe-file file))
        (check "guard38 coerce-matrix source is present" t nil)
        (progn
          (unless (find-package "COERCE-MATRIX")
            (handler-case (load file) (error () nil)))
          (let ((checker (and (find-package "COERCE-MATRIX")
                              (find-symbol "CHECK" "COERCE-MATRIX"))))
            (if (not (and checker (fboundp checker)))
                (check "guard38 coerce-matrix loaded" t nil)
                (multiple-value-bind (pass fail) (funcall checker :verbose t)
                  (check "guard38 every coerce cell is as declared" 0 fail)
                  (check "guard38 the matrix has not shrunk" t (>= pass 19)))))))))
;;; ── Guard 39: SPARQL aggregate strictness over mixed-type groups ───
;;;
;;; Per §17.4.4.3/.4, Sum and Avg are folds of op:numeric-add over the
;;; WHOLE multiset: one non-numeric member is a type error and the
;;; group's binding is left UNSET. Until 2026-08-25 the :sum arm
;;; filtered non-numerics and summed the survivors — an all-non-numeric
;;; group summed to 0, `SUM(?p)+5` resurrected the filtered subset into
;;; a compound projection (14 = 9+5), and `HAVING (SUM(?p) > n)` kept
;;; groups it should drop. Once the :error sentinel existed, the HAVING
;;; path escalated to a raw XPATH-EVALUATION-ERROR ("unexpected atom in
;;; IR: :ERROR") because GROUP-PASSES-HAVING-P had neither of
;;; EVAL-PROJECTION-EXPR's two :error guards — pre-existing via AVG,
;;; surfaced by SUM.
;;;
;;; NO W3C TEST EXERCISES ANY OF THIS. Guard 34's manifest points every
;;; SUM case at agg-numeric*.ttl, and its only mixed-type fixture
;;; (agg-err-01.ttl) is used by AVG and MIN/MAX, never SUM — measured:
;;; guard 34 was green with the defect live, and gate totals were
;;; IDENTICAL before/after the fix. Guard 35's pattern applies: the
;;; corpus cannot see these cells, so the gate pins them inline. (A
;;; curated-DAWG case was rejected as the home for this pin: its
;;; :data/:expected files would live in the gitignored, separately-
;;; cloned corpus tree, where a hand-added fixture vanishes on a fresh
;;; clone.)
;;;
;;; MIN/MAX are pinned NON-strict: §17.4.4.5/.6 range over the total
;;; term order, so a reflexive "mirror the SUM fix" there would be a
;;; new defect, not a fix. (Their lexical fallback comparator is a
;;; separate real gap — task_10de4c1b — pinned here only as "still
;;; binds".)

(defun test-guard-sparql-sum-strictness ()
  "Guard 39 — SUM/AVG refuse mixed-type groups; the cells guard 34's
   corpus cannot exercise."
  (format t "~%--- Guard 39: SPARQL aggregate strictness (mixed-type groups) ---~%")
  (handler-case (load-without-reload "cl-xml-vocabularies/sparql-dawg") (error () nil))
  (let* ((sp (find-package "CL-XML-VOCABULARIES/SPARQL"))
         (rp (find-package "CL-XML-VOCABULARIES/RDF"))
         (parse (and sp (find-symbol "PARSE-SPARQL" sp)))
         (evals (and sp (find-symbol "EVAL-S-SPARQL" sp)))
         (read-ttl (and rp (find-symbol "READ-TURTLE" rp)))
         (mk-ds (and rp (find-symbol "MAKE-DATASET" rp)))
         (lit-p (and rp (find-symbol "LITERAL-P" rp)))
         (lex-of (and rp (find-symbol "LITERAL-LEXICAL-FORM" rp))))
    (if (not (and parse (fboundp parse) evals (fboundp evals)
                  read-ttl (fboundp read-ttl) mk-ds (fboundp mk-ds)))
        (check "guard39 SPARQL evaluator is available" t nil)
        (let* ((graph (with-input-from-string
                          (s "@prefix : <http://example.com/g36#> .
:g1 :p 4 . :g1 :p _:b1 . :g1 :p 5 . :g2 :p 1 . :g2 :p 2 .")
                        (funcall read-ttl s)))
               (ds (funcall mk-ds :default-graph graph)))
          (labels ((run (q)
                     (handler-case
                         (funcall evals
                                  (funcall parse
                                           (concatenate 'string
                                                        "PREFIX : <http://example.com/g36#> " q))
                                  :dataset ds)
                       (error (e) (list :raised (princ-to-string e)))))
                   (raised-p (r) (and (consp r) (eq (first r) :raised)))
                   (sols (r) (if (raised-p r) nil r))
                   (bnd (sol name)
                     (and (consp sol) (cdr (assoc name sol :test #'string=))))
                   ;; Compare LEXICAL FORMS via the RDF API, never
                   ;; printed output: a binding is an RDF:LITERAL
                   ;; struct whose printer emits escaped quotes under
                   ;; both princ and prin1, so substring assertions on
                   ;; print forms silently never match (measured while
                   ;; building this guard's probe).
                   (lex (sol name)
                     (let ((v (bnd sol name)))
                       (cond ((null v) nil)
                             ((and lit-p (funcall lit-p v)) (funcall lex-of v))
                             (t (princ-to-string v)))))
                   (by-g (r tag)
                     (find-if (lambda (s) (search tag (or (lex s "g") "")))
                              (sols r))))
            (let ((r (run "SELECT ?g (SUM(?p) AS ?s) WHERE { ?g :p ?p } GROUP BY ?g")))
              (check "guard39 SUM over mixed group is unbound" nil (lex (by-g r "g1") "s"))
              (check "guard39 SUM over numeric sibling group still 3" "3" (lex (by-g r "g2") "s")))
            (let ((r (run "SELECT (SUM(?p) AS ?s) WHERE { :g1 :p ?p . FILTER(isBlank(?p)) }")))
              (check "guard39 SUM of all-non-numeric group unbound, not 0"
                     nil (or (raised-p r) (lex (first (sols r)) "s"))))
            (let ((r (run "SELECT ?g ((SUM(?p) + 5) AS ?c) WHERE { ?g :p ?p } GROUP BY ?g")))
              (check "guard39 compound SUM+5 over mixed unbound, no raise"
                     nil (or (raised-p r) (lex (by-g r "g1") "c")))
              (check "guard39 compound SUM+5 over numeric = 8" "8" (lex (by-g r "g2") "c")))
            (let ((r (run "SELECT ?g WHERE { ?g :p ?p } GROUP BY ?g HAVING (SUM(?p) > 2)")))
              (check "guard39 HAVING over erroring SUM: no raise, g1 out, g2 in"
                     '(nil nil t)
                     (list (raised-p r) (and (by-g r "g1") t) (and (by-g r "g2") t))))
            (let ((r (run "SELECT (SUM(?p) AS ?s) WHERE { ?g :p ?p . FILTER(?p > 100) }")))
              (check "guard39 SUM of genuinely empty group is still 0"
                     "0" (lex (first (sols r)) "s")))
            (let ((r (run "SELECT (SUM(DISTINCT ?p) AS ?s) WHERE { :g1 :p ?p }")))
              (check "guard39 SUM DISTINCT does not launder the bnode"
                     nil (or (raised-p r) (lex (first (sols r)) "s"))))
            (let ((r (run "SELECT (AVG(?p) AS ?a) WHERE { :g1 :p ?p }")))
              (check "guard39 AVG over mixed group unbound (agg-err-01 shape)"
                     nil (or (raised-p r) (lex (first (sols r)) "a"))))
            (let ((r (run "SELECT (MIN(?p) AS ?mn) (MAX(?p) AS ?mx) WHERE { :g1 :p ?p }")))
              (check "guard39 MIN/MAX stay NON-strict over mixed (must bind)"
                     '(t t)
                     (list (and (bnd (first (sols r)) "mn") t)
                           (and (bnd (first (sols r)) "mx") t)))))))))
;;; ===================================================================
;;; Guard 40 — the EMPTY-GROUP row of the aggregate result table
;;; ===================================================================
;;;
;;; WHY THIS EXISTS. SPARQL §17.4.4 defines a result for every
;;; aggregate over an EMPTY multiset, and nothing in the corpus on disk
;;; exercises the AVG cell. Measured 2026-08-25, before the fix this
;;; guard protects: AVG over an empty group returned "0.0"^^xsd:decimal
;;; where §17.4.4.4 mandates "0"^^xsd:integer — while SUM over the same
;;; empty group returned "0"^^xsd:integer correctly (§17.4.4.3). Two
;;; empty-group aggregates disagreeing about how to spell zero, only
;;; one of them matching the spec, is what made it a bug rather than a
;;; style choice.
;;;
;;; THE GATE COULD NOT SEE IT, IN EITHER DIRECTION. Guard 34's
;;; sparql11/aggregates manifest sat at 45/47 with the deviation
;;; present; the `agg-empty-group-*` fixtures cover MAX and COUNT, not
;;; AVG. Gate totals were byte-identical before and after the fix —
;;; pass, fail AND skip. So this guard is the only thing standing
;;; between that fix and a silent regression, the same role guard 35's
;;; second half plays for the .srj refusal contract.
;;;
;;; THE TRAP IT PINS, and why the fix needed a sentinel rather than a
;;; value test: a COMPUTED average can legitimately BE zero — AVG of a
;;; single 0, or of (-1, 1) — and that zero must stay xsd:decimal. So
;;; `(zerop value)` is NOT a safe discriminator for "empty group", and
;;; a fix reaching for one would satisfy every empty-group cell below
;;; while silently corrupting the over-reach cells. Both halves are
;;; checked here; the over-reach half is the one that would catch it.
;;;
;;; BOTH EVAL PATHS. eval/CLAUDE.md documents the after-WHERE pipeline
;;; as shared between the linear walker and the algebra evaluator.
;;; Documented-as-shared is a claim, not a measurement, so every cell
;;; runs under both settings of *SPARQL-USE-ALGEBRA* rather than
;;; trusting the doc. (Measured 2026-08-25: they do agree, on all of
;;; it. The check costs milliseconds and would have caught the
;;; alternative.)
;;;
;;; FALSIFIED, not merely observed green (2026-08-25, and by accident,
;;; which is the only reason it is worth writing down). A standalone
;;; run of this guard was pinned with a hand-rolled
;;; `(let ((asdf:*central-registry* ...)))` — the exact form
;;; memory:feedback_worktree_gate_registry_trap warns does NOT hold —
;;; so `asdf:load-system "cl-xml-vocabularies/test"` re-resolved
;;; eval.lisp to the PRIMARY checkout and the guard ran against the
;;; UNFIXED engine. It went red on the AVG empty-group cell, on both
;;; eval paths, and on nothing else: `got: ("0.0" "decimal")`. So this
;;; guard is known to fail when the bug is present, which is the claim
;;; a green guard cannot make about itself. (That red predates the
;;; DISTINCT / unbound-expr cells, which reach the same fixed branch
;;; and would now redden with it — so against an unfixed tree expect
;;; the AVG-empty family red, everything else green.) It also means
;;; the guard doubles as a detector for that registry trap — if the
;;; AVG-empty cells redden alone, suspect the tree before the code.
;;;
;;; NUMBERED 37, NOT 36: guard 36 is claimed by the SUM/AVG
;;; mixed-group strictness work on the unmerged `lucid-kalam-02ecc9`
;;; branch. A skipped number costs nothing; two guard 36s cost a
;;; reader.

(defparameter +guard40-empty-group-row+
  '(("COUNT(?p)"        "0" "integer" :spec)
    ("COUNT(*)"         "0" "integer" :spec)
    ("SUM(?p)"          "0" "integer" :spec)
    ("AVG(?p)"          "0" "integer" :spec)
    ("GROUP_CONCAT(?p)" ""  "string"  :spec)
    ("MIN(?p)"          :unbound      :observed)
    ("MAX(?p)"          :unbound      :observed)
    ("SAMPLE(?p)"       :unbound      :observed))
  "The empty-group row of the aggregate result table: for each
   aggregate, the result over a group with zero members, as
   (LEXICAL DATATYPE-SUFFIX PROVENANCE) or (:UNBOUND PROVENANCE).

   PROVENANCE is deliberate, because a declared table that agrees with
   the engine proves nothing about the spec (the lesson of the NaN/INF
   equality cell, which was wrong WITH its table agreeing):

     :spec     — §17.4.4 states the value verbatim. Count/Sum/Avg of
                 the empty multiset are 0 (§17.4.4.1/.3/.4);
                 GroupConcat of the empty multiset is the empty string
                 (§17.4.4.7), an RDF 1.1 simple literal and therefore
                 xsd:string.
     :observed — the spec gives Min/Max/Sample no value to return over
                 an empty multiset; the aggregate is in error and the
                 projection leaves the binding UNSET. That is what the
                 engine does and it is consistent with the spec's
                 error-to-unbound rule, but the cell is transcribed
                 from the engine, not quoted from the spec. Treat a
                 change here as a question, not automatically a bug.")

(defparameter +guard40-type-lattice+
  '(;; (AGGREGATE INPUT-TYPE EXPECTED-SUFFIX) over two literals
    ;; "1.0"/"3.0" typed as INPUT-TYPE. Every cell asserts the SPEC
    ;; answer — this table was a +GUARD40-KNOWN-DEVIATIONS+ list of
    ;; seven cells asserting the engine still got them WRONG until
    ;; 2026-08-26, when both root causes were fixed and the entries
    ;; flipped from declared-broken to asserted-correct rather than
    ;; being deleted (deleting them would have dropped the coverage
    ;; that proves the fix, which is the failure mode the shrink
    ;; ratchet at the end of this guard exists to refuse).
    ;;
    ;; Was Deviation A — xs:float collapsed to xs:double for all four
    ;; aggregates, because NUMERIC-COERCE-ONE's datatype sniff mapped
    ;; BOTH "double" and "float" to CL double-float. Fixed by
    ;; DOUBLE-OR-FLOAT-COERCE; these four now assert xs:float.
    ("AVG(?p)" "float" "float")
    ("SUM(?p)" "float" "float")
    ("MIN(?p)" "float" "float")
    ("MAX(?p)" "float" "float")
    ;; Was Deviation B — a whole-valued xs:decimal lost its
    ;; decimal-ness: 1.0 + 3.0 = 4, a CL integer indistinguishable
    ;; from a genuine xs:integer sum. Fixed by threading
    ;; ALL-INTEGER-P / INTEGER-P provenance out of
    ;; NUMERIC-MEMBERS-OR-ERROR and NUMERIC-COERCE-ONE.
    ("SUM(?p)" "decimal" "decimal")
    ("MIN(?p)" "decimal" "decimal")
    ("MAX(?p)" "decimal" "decimal")
    ;; AVG over decimal was never in the deviation list — it has no
    ;; INTEGERP arm by construction — but it belongs in the positive
    ;; table, because "immune by construction" is a claim worth
    ;; pinning rather than trusting.
    ("AVG(?p)" "decimal" "decimal")
    ;; The xs:double axis, fixed a day earlier (2026-08-25) and never
    ;; a deviation entry, pinned here so all three numeric families
    ;; are covered by ONE table instead of the fixed ones being
    ;; invisible.
    ("AVG(?p)" "double" "double")
    ("SUM(?p)" "double" "double")
    ("MIN(?p)" "double" "double")
    ("MAX(?p)" "double" "double"))
  "Cells where the engine is KNOWN to deviate, declared rather than
   silently pinned as correct, in guard 33/34's idiom: each entry is
   (AGGREGATE INPUT-TYPE OBSERVED-SUFFIX SPEC-SUFFIX), evaluated by
   GUARD37-CELL over two literals \"1.0\"/\"3.0\" typed as INPUT-TYPE.
   TWO DISTINCT bugs share this table, both found 2026-08-25 while
   building and then fixing this guard's original two-entry version
   (AVG/SUM over xs:double, since removed — deleting a FIXED entry
   rather than leaving it to redden by design is itself part of the
   contract; see the note at the end of this docstring).

   DEVIATION A — xs:float collapses to xs:double, for all four
   numeric aggregates. Root cause is NUMERIC-COERCE-ONE (eval.lisp):
   its datatype-sniffing branch maps BOTH `search \"double\"` and
   `search \"float\"` in the literal's datatype IRI to
   `(coerce n 'double-float)`, and COMPUTE-AGGREGATE's :sum/:avg/:min/
   :max arms all route every value through it (:min/:max via the
   `(or (numeric-coerce-one winner) winner)` re-coercion of the
   winning element). A CL single-float can therefore never reach
   WRAP-AGGREGATE-RESULT-FOR-OUTPUT through this path — confirmed by
   XNUM:PARSE-XNUM's own documented return contract (integer,
   double-float, :nan, :+inf, :-inf — no single-float clause exists to
   return). This is NOT a gap in this function: the rest of the engine
   (ATOMIZE-FOR-XPATH, XPATH-RESULT-TO-TERM, the `cast` builtin) all
   correctly preserve single-float for xs:float, so NUMERIC-COERCE-ONE
   is the outlier, not the norm. Confined to the four aggregates
   (NUMERIC-COERCE / NUMERIC-COERCE-ONE have no other callers) —
   ordinary XPath arithmetic and comparisons are unaffected. (Footnote:
   the AVG/SUM entries below say OBSERVED=\"double\" — that is only
   true once the xs:double/xs:decimal fix above has landed. Checked
   out before that fix, the SAME float input produces \"decimal\":
   the bigger bug masked this one entirely, since every non-integer
   AVG/SUM landed on decimal regardless of what it should have been.)

   DEVIATION B — a whole-valued xs:decimal loses its decimal-ness.
   `\"1.0\"^^xs:decimal` parses to the CL rational 1, which CL
   auto-simplifies to the integer 1 (a ratio with denominator 1 IS an
   integer in Common Lisp — there is no separate representation to
   preserve). SUM/MIN/MAX's wrapper arms check `(integerp value)`
   FIRST, so a decimal SUM/MIN/MAX that happens to land on a whole
   number binds xs:INTEGER instead of xs:decimal — e.g.
   `SUM(\"1.5\"^^xs:decimal, \"2.5\"^^xs:decimal)` = 4, and 4 is
   `integerp`, so the SUM binds xs:integer where §17.4.1 wants
   xs:decimal (decimal + decimal is decimal, regardless of the
   resulting value). This is the SAME failure shape as the empty-
   group bug this guard was built for — a CL value alone cannot carry
   the XSD type its INPUTS actually had — but the fix needs
   COMPUTE-AGGREGATE to track \"was any input decimal-typed\"
   separately from the numeric accumulator, the same kind of sentinel
   EMPTYP already is for AVG's empty case. That is design work with
   its own W3C blast radius, not a two-line wrapper edit, hence not
   attempted here.

   NEITHER deviation is fixed here: this guard exists to make the gap
   VISIBLE, not to close it in a chip whose actual job was the
   xs:double / xs:decimal asymmetry (now fixed — see the docstrings of
   WRAP-AGGREGATE-RESULT-FOR-OUTPUT and WRAP-NUMERIC-AGGREGATE). If
   one of these checks FAILS, the deviation it names was fixed: delete
   that entry rather than reverting the fix.")

(defun guard40-xsd-suffix (iri)
  "xsd datatype IRI -> its local name, or the IRI unchanged."
  (let ((ns cl-xml-vocabularies/rdf:+xsd-namespace+))
    (cond
      ((and (stringp iri)
            (> (length iri) (length ns))
            (string= ns iri :end2 (length ns)))
       (subseq iri (length ns)))
      (t iri))))

(defun guard40-cell (aggregate turtle where algebra)
  "Evaluate `SELECT (AGGREGATE AS ?a) WHERE { WHERE }` over TURTLE with
   *SPARQL-USE-ALGEBRA* bound to ALGEBRA. Returns (LEXICAL SUFFIX),
   :UNBOUND, :NO-SOLUTION, or (:ERROR type)."
  (handler-case
      (let* ((q (format nil "PREFIX : <http://example.org/> ~
                             SELECT (~A AS ?a) WHERE { ~A }"
                        aggregate where))
             (graph (cl-xml-vocabularies/rdf:read-turtle-from-string turtle))
             (ds (cl-xml-vocabularies/rdf:make-dataset :default-graph graph
                                                       :named-graphs nil))
             (use-algebra (find-symbol "*SPARQL-USE-ALGEBRA*"
                                       "CL-XML-VOCABULARIES/SPARQL"))
             (lookup (find-symbol "SOLUTION-LOOKUP" "CL-XML-VOCABULARIES/SPARQL"))
             (sols (progv (and use-algebra (list use-algebra))
                       (and use-algebra (list algebra))
                     (cl-xml-vocabularies/sparql:eval-s-sparql
                      (cl-xml-vocabularies/sparql:parse-sparql q)
                      :dataset ds))))
        (cond
          ((null sols) :no-solution)
          (t (let ((v (funcall lookup (first sols) "a")))
               (cond
                 ((null v) :unbound)
                 ((cl-xml-vocabularies/rdf:literal-p v)
                  (list (cl-xml-vocabularies/rdf:literal-lexical-form v)
                        (guard40-xsd-suffix
                         (cl-xml-vocabularies/rdf:literal-datatype v))))
                 (t (list :non-literal v)))))))
    (error (e) (list :error (type-of e)))))

;; One numeric triple; FILTER(?p > 100) excludes it, so the implicit
;; group is EMPTY while the data is not — the shape the bug needed.
(defparameter +guard40-empty-data+ "@prefix : <http://example.org/> . :s :p 5 .")
(defparameter +guard40-empty-where+ ":s :p ?p . FILTER(?p > 100)")

(defun test-guard-empty-group-aggregates ()
  "Guard 40 — see the section header above."
  (format t "~%--- Guard 40: empty-group aggregate result table ---~%")
  (handler-case (load-without-reload "cl-xml-vocabularies/sparql") (error () nil))
  (if (not (find-package "CL-XML-VOCABULARIES/SPARQL"))
      (check "guard40 sparql system loaded" t nil)
      (progn
        ;; GUARD37-CELL's two find-symbols degrade differently when
        ;; they miss: SOLUTION-LOOKUP nil makes every cell error
        ;; loudly, but *SPARQL-USE-ALGEBRA* nil makes PROGV bind
        ;; nothing — both dolist iterations then run the SAME ambient
        ;; path and all cells stay green while the [walker] labels lie
        ;; about coverage. That is guard 20's degraded-to-stub failure
        ;; mode (see the gate-wiring comment in verify-everything),
        ;; so pin the precondition loudly, guard 35's
        ;; "runner is available" idiom. If the walker path is ever
        ;; deleted or the var renamed, this check names what happened
        ;; instead of the guard silently halving its claim.
        (check "guard40 *sparql-use-algebra* resolves (two-path coverage is real, not ambient)"
               t
               (and (find-symbol "*SPARQL-USE-ALGEBRA*"
                                 "CL-XML-VOCABULARIES/SPARQL")
                    t))
        (dolist (algebra '(t nil))
        (format t "~&  ·· *sparql-use-algebra* = ~A~%" algebra)
        ;; ── The empty-group row ──────────────────────────────────────
        (dolist (row +guard40-empty-group-row+)
          (let* ((agg (first row))
                 (unbound-row (eq (second row) :unbound))
                 (expected (if unbound-row
                               :unbound
                               (list (second row) (third row)))))
            (check (format nil "guard40 [~:[algebra~;walker~]] ~A over an empty group => ~S"
                           (not algebra) agg expected)
                   expected
                   (guard40-cell agg +guard40-empty-data+ +guard40-empty-where+
                                 algebra))))
        ;; Two OTHER routes into the same empty multiset, because a fix
        ;; keyed on "the WHERE returned no solutions" would satisfy the
        ;; row above and miss both of these: DISTINCT reaches the empty
        ;; case through AGGREGATE-DISTINCT, and an inner expression
        ;; unbound for every member reaches it with solutions present
        ;; (COMPUTE-AGGREGATE's `when v collect v` discards them all).
        (check (format nil "guard40 [~:[algebra~;walker~]] AVG(DISTINCT ?p) over an empty group => (\"0\" \"integer\")"
                       (not algebra))
               '("0" "integer")
               (guard40-cell "AVG(DISTINCT ?p)" +guard40-empty-data+
                             +guard40-empty-where+ algebra))
        (check (format nil "guard40 [~:[algebra~;walker~]] AVG over members whose expr is unbound for all => (\"0\" \"integer\")"
                       (not algebra))
               '("0" "integer")
               (guard40-cell "AVG(?q)" "@prefix : <http://example.org/> . :a :p 1 ."
                             "?g :p ?p . OPTIONAL { ?g :q ?q }" algebra))
        ;; ── The over-reach half ──────────────────────────────────────
        ;; A computed average that IS zero must stay xsd:decimal. These
        ;; are the cells a `(zerop value)` discriminator would break,
        ;; and the empty-group cells above cannot see that breakage.
        (dolist (spec '(("AVG(?p)" ":a :p 0 ."          ("0.0" "decimal")
                         "a computed average of a single 0")
                        ("AVG(?p)" ":a :p 0 . :b :p 0 ." ("0.0" "decimal")
                         "a computed average of two 0s")
                        ("AVG(?p)" ":a :p -1 . :b :p 1 ." ("0.0" "decimal")
                         "a computed average of -1 and 1")
                        ("AVG(?p)" ":a :p 2 . :b :p 4 ."  ("3.0" "decimal")
                         "a computed whole-number average")
                        ("AVG(?p)" ":a :p 2 . :b :p 3 ."  ("2.5" "decimal")
                         "a computed fractional average")
                        ("SUM(?p)" ":a :p 2 . :b :p 4 ."  ("6" "integer")
                         "a computed sum")
                        ("COUNT(?p)" ":a :p 2 . :b :p 4 ." ("2" "integer")
                         "a computed count")
                        ;; AVG's immunity to deviation B (below): a
                        ;; whole-valued xs:decimal input still must
                        ;; not make AVG report xs:integer. AVG has no
                        ;; INTEGERP arm at all, so this is a genuine
                        ;; positive proof, not a coincidence of the
                        ;; test data.
                        ("AVG(?p)"
                         ":a :p \"1.0\"^^<http://www.w3.org/2001/XMLSchema#decimal> . :b :p \"3.0\"^^<http://www.w3.org/2001/XMLSchema#decimal> ."
                         ("2.0" "decimal")
                         "AVG immune to deviation B: whole-valued xs:decimal average")))
          (destructuring-bind (agg triples expected label) spec
            (check (format nil "guard40 [~:[algebra~;walker~]] ~A stays ~S"
                           (not algebra) label expected)
                   expected
                   (guard40-cell
                    agg
                    (concatenate 'string "@prefix : <http://example.org/> . " triples)
                    "?g :p ?p"
                    algebra))))
        ;; ── The numeric type lattice, asserted CORRECT ───────────────
        (dolist (cell +guard40-type-lattice+)
          (destructuring-bind (agg in-type expected) cell
            (let* ((ttl (format nil "@prefix : <http://example.org/> .~% ~
                                     :a :p \"1.0\"^^<~A~A> . :b :p \"3.0\"^^<~A~A> ."
                                cl-xml-vocabularies/rdf:+xsd-namespace+ in-type
                                cl-xml-vocabularies/rdf:+xsd-namespace+ in-type))
                   (got (guard40-cell agg ttl "?g :p ?p" algebra)))
              (check (format nil "guard40 [~:[algebra~;walker~]] ~A over xs:~A ~
                                  binds xs:~A"
                             (not algebra) agg in-type expected)
                     expected
                     (if (consp got) (second got) got))))))))
  ;; A ratchet, for guard 35's reason: an empty table also reports no
  ;; failures. Both halves must stay populated.
  (check "guard40 the empty-group row has not shrunk"
         t (>= (length +guard40-empty-group-row+) 8))
  (check "guard40 the type-lattice table has not silently emptied"
         t (>= (length +guard40-type-lattice+) 12)))

(defun test-guard-embedded-exists-dataset ()
  "Guard 51 — an EXISTS embedded in a FILTER expression (§17.4.1.5,
   `FILTER(?o = 1 || EXISTS { ... })`) sees the dataset, on BOTH
   evaluation paths. RESOLVE-EMBEDDED-EXISTS reads the special
   *FILTER-PASSES-DATASET*, which EVAL-FILTER (walker) and
   ALGEBRA-EVAL-FILTER bind. Until 2026-10-05 its DEFVAR followed
   EVAL-FILTER in eval.lisp, so the walker's binding compiled LEXICAL:
   every embedded EXISTS there read NIL and evaluated false (W3C
   negation subset-02 failed on the walker only; the gate's manifest
   ceilings run the algebra path alone, so nothing saw it). The second
   cell nests one inside a GRAPH, where the inner FILTER must see the
   named graph — the walker's own binding, not an outer one."
  (format t "~%--- Guard 51: embedded EXISTS sees the dataset ---~%")
  (handler-case (load-without-reload "cl-xml-vocabularies/sparql") (error () nil))
  (let ((use-algebra (find-symbol "*SPARQL-USE-ALGEBRA*" "CL-XML-VOCABULARIES/SPARQL")))
    (check "guard51 *sparql-use-algebra* resolves (two-path coverage is real, not ambient)"
           t (and use-algebra t))
    (flet ((rows (algebra turtle query &optional named)
             (handler-case
                 (let ((ds (cl-xml-vocabularies/rdf:make-dataset
                            :default-graph (cl-xml-vocabularies/rdf:read-turtle-from-string turtle)
                            :named-graphs
                            (loop for (iri . ttl) in named
                                  collect (cons iri (cl-xml-vocabularies/rdf:read-turtle-from-string ttl))))))
                   (progv (and use-algebra (list use-algebra)) (and use-algebra (list algebra))
                     (length (cl-xml-vocabularies/sparql:eval-s-sparql
                              (cl-xml-vocabularies/sparql:parse-sparql query)
                              :dataset ds))))
               (error (e) (list :error (type-of e))))))
      (dolist (algebra '(t nil))
        (check (format nil "guard51 [~:[algebra~;walker~]] FILTER(?o = 1 || EXISTS {...}) keeps both rows"
                       (not algebra))
               2
               (rows algebra
                     "<http://e/a> <http://e/p> 1 . <http://e/b> <http://e/p> 2 ."
                     "SELECT ?s WHERE { ?s <http://e/p> ?o
                        FILTER(?o = 1 || EXISTS { <http://e/b> <http://e/p> 2 }) }"))
        (check (format nil "guard51 [~:[algebra~;walker~]] nested embedded EXISTS under GRAPH sees the named graph"
                       (not algebra))
               1
               (rows algebra
                     "<http://e/a> <http://e/p> 1 ."
                     "SELECT ?s WHERE { ?s <http://e/p> ?o
                        FILTER(?o = 9 || EXISTS { GRAPH <http://e/g> { ?x <http://e/q> ?v
                          FILTER(?v = 9 || EXISTS { ?x <http://e/q> 1 }) } }) }"
                     '(("http://e/g" . "<http://e/x> <http://e/q> 1 ."))))))))

(defun test-guard-naming-truth-table ()
  "The name-resolution truth table, Saxon-arbitrated where available."
  (format t "~%--- Guard 23: naming truth table ---~%")
  (let ((file (merge-pathnames "test/naming/truth-table.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
    (if (not (probe-file file))
        (check "guard23 truth-table source is present" t nil)
        (progn
          (unless (find-package "NAMING-TRUTH-TABLE")
            (handler-case (load file) (error () nil)))
          (let ((checker (and (find-package "NAMING-TRUTH-TABLE")
                              (find-symbol "CHECK" "NAMING-TRUTH-TABLE"))))
            (if (not (and checker (fboundp checker)))
                (check "guard23 truth-table loaded" t nil)
                (multiple-value-bind (pass fail) (funcall checker :verbose t)
                  ;; One check, not 184: the table reports its own
                  ;; breakdown, and a per-cell check here would bury
                  ;; the gate's totals under a suite that is meant to
                  ;; be read as a single claim.
                  (check "guard23 every truth-table cell is as declared" 0 fail)
                  ;; A RATCHET on the cell count, not a liveness
                  ;; check: 236 naming + 216 type + 24 user-type cells
                  ;; (T-A2 item 4, its review, and section 12 cut 1). Deleting a row would otherwise leave the
                  ;; gate green with less coverage, which is how a
                  ;; table quietly stops being one.
                  (check "guard23 the table has not shrunk" t (>= pass 476)))))))))

;;; ===================================================================
;;; Guard 41 — every late-bound hook is a DEFVAR, and is wired
;;; ===================================================================
;;;
;;; This engine's modules are deliberately acyclic: /xpath-fn does not
;;; depend on the evaluator, /xnum does not depend on /reader, /dom
;;; does not depend on /eval. Re-entry across those seams is done by a
;;; special variable in the lower module that the higher module SETFs
;;; at load time. That is a sound pattern with one sharp edge: the
;;; write is a load-time side effect, so it is a claim about ASDF plan
;;; order, and it holds only while the lower module's own definition
;;; does not ALSO write the variable.
;;;
;;; DEFVAR does not. DEFPARAMETER does — it re-assigns on every load,
;;; which makes the defining file a second load-time writer, of NIL.
;;;
;;; Both instances found so far were found by accident, months apart:
;;;
;;;   xn:*parse-xnum-implementation*  — two explicit setfs (main f35c918)
;;;   fn::*function-invoke-hook*      — defparameter, this guard's arc
;;;   fn::*function-lookup-hook*      — defparameter, this guard's arc
;;;
;;; and the enumeration written to close the first one MISSED the
;;; second, because it was a single regex anchored at column 0 and
;;; three of the installs are wrapped in EVAL-WHEN. So the interesting
;;; check here is not the two liveness assertions — it is the
;;; COMPLETENESS ratchet: the scan below finds the installs, the
;;; declared table below says which ones we know about, and a
;;; twelfth hook appearing anywhere in src/ fails the gate until it is
;;; declared. A set you did not enumerate is a set you cannot claim.

(defparameter +late-bound-hooks+
  '(("CL-XML-VOCABULARIES/TYPES" "*SCHEMA-TYPE-LABELLER*"
     "src/eval/eval.lisp" "src/types/registry.lisp")
    ;; internal record of 2026-12-04 (decision of 2026-12-04): the layer hooks and load-order lookups a
    ;; lower file made by name, each now a hook it declares and a later
    ;; layer fills when it loads
    ("CL-XML-VOCABULARIES/FN"    "*NODE-ATOMIZER*"
     "src/eval/eval.lisp" "src/fn/context.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*DYNAMIC-EVALUATION-READER*"
     "src/xslt/package.lisp" "src/fn/context.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*PROCESSOR-VERSION-READER*"
     "src/eval/environment.lisp" "src/fn/context.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*XSLT-ONLY-FUNCTIONS*"
     "src/eval/environment.lisp" "src/fn/context.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*XPATH-1.0-COMPAT-READER*"
     "src/eval/eval.lisp" "src/fn/context.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*NAMED-FUNCTION-LOOKUP*"
     "src/eval/eval.lisp" "src/fn/context.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*SCHEMA-TYPE-FINDER*"
     "src/eval/eval.lisp" "src/fn/context.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*EVALUATOR-LOADED-P*"
     "src/eval/eval.lisp" "src/fn/runtime.lisp")
    ;; internal record of 2026-12-04: fn:partial-apply coerces what it binds by the evaluator's
    ;; rules, which load after it
    ("CL-XML-VOCABULARIES/FN"    "*PARTIAL-ARGUMENT-HOOK*"
     "src/eval/eval.lisp" "src/fn/runtime.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*RECORD-FIELD-CONVERTER*"
     "src/eval/eval.lisp" "src/fn/runtime.lisp")
    ;; internal record of 2026-12-05: the 4.0 functions' option readers convert an option's value
    ;; by the evaluator's coercion rules, which load after them
    ("CL-XML-VOCABULARIES/FN"    "*OPTION-VALUE-CONVERTER*"
     "src/eval/eval.lisp" "src/fn/fn40-options.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*MAP-OR-ARRAY-CALLER*"
     "src/eval/eval.lisp" "src/fn/sequences.lisp")
    ("CL-XML-VOCABULARIES/ERROR-KIND" "*CODE-CONDITION-CLASS-FINDER*"
     "src/eval/environment.lisp" "src/vocab/error-kind.lisp")
    ("CL-XML-VOCABULARIES/DOM"   "*SAFETY-READER*"
     "src/eval/eval.lisp" "src/dom/sink.lisp")
    ("CL-XML-VOCABULARIES/TEXT"  "*PATTERN-MEMO-CLEARER*"
     "src/fn/regex.lisp" "src/text/heddle-unicode.lisp")
    ;; The XDM map protocol's key semantics (op:same-key): the map
    ;; package installs them, since they need the fn: value types the
    ;; protocol sits below (2026-10-08).
    ("CL-XML-VOCABULARIES/XDM-MAP" "*MAP-KEY-TEST*"
     "src/map/functions.lisp" "src/xdm-map/hamt.lisp")
    ("CL-XML-VOCABULARIES/XDM-MAP" "*MAP-KEY-HASH*"
     "src/map/functions.lisp" "src/xdm-map/hamt.lisp")
    ;; a key's canonical form under op:same-key, for a caller below the map
    ;; package with its own EQUAL table: XSLT 4.0's fn:key (2026-12-15)
    ("CL-XML-VOCABULARIES/XDM-MAP" "*MAP-KEY-CANONICAL*"
     "src/map/functions.lisp" "src/xdm-map/hamt.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*FUNCTION-INVOKE-HOOK*"
     "src/eval/eval.lisp" "src/fn/runtime.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*FUNCTION-LOOKUP-HOOK*"
     "src/eval/eval.lisp" "src/fn/sequences.lisp")
    ;; the scope a function item keeps for a later call: its query's
    ;; installed record types (internal record of 2026-11-18)
    ("CL-XML-VOCABULARIES/FN"    "*FUNCTION-ITEM-SCOPE*"
     "src/eval/eval.lisp" "src/fn/runtime.lisp")
    ("CL-XML-VOCABULARIES/DOM"   "*ANNOTATION-VALUE-PARSER*"
     "src/eval/eval.lisp" "src/dom/navigator.lisp")
    ("CL-XML-VOCABULARIES/DOM"   "*KIND-TEST-ANNOTATION-DERIVES-FROM-P*"
     "src/eval/eval.lisp" "src/dom/navigator.lisp")
    ;; XSD 1.1 conditional type assignment: the validator asks the
    ;; evaluator whether an xs:alternative's test holds (2026-09-06).
    ("CL-XML-VOCABULARIES/XSD"   "*TYPE-ALTERNATIVE-TEST-FN*"
     "src/eval/eval.lisp" "src/xsd/instance-validator.lisp")
    ;; XSD 1.1 assertions: the validator asks the evaluator for the first
    ;; false xs:assert or assertions facet (internal record of 2026-11-24)
    ("CL-XML-VOCABULARIES/XSD"   "*ASSERTION-TEST-FN*"
     "src/eval/eval.lisp" "src/xsd/instance-validator.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*ANALYZE-STRING-RESULT-ANNOTATOR*"
     "src/eval/eval.lisp" "src/fn/runtime.lisp")
    ("CL-XML-VOCABULARIES/EVAL"  "*LITERAL-PREDICATES*"
     "src/sparql/builtins.lisp" "src/eval/eval.lisp")
    ("CL-XML-VOCABULARIES/TYPES" "*EBV-EXTENSION*"
     "src/sparql/dispatch/ebv.lisp" "src/types/registry.lisp")
    ;; The two EBV hooks added 2026-08-30 with XPath 3.1 §2.4.3 rule 6
    ;; (docs/census-targets/ebv-domain-forg0006.md). They exist for the
    ;; same reason as *EBV-EXTENSION* above and are installed the same
    ;; way: /types is a SIBLING of /dom and /sequences and can see
    ;; neither, but §2.4.3 rule 2 needs the node concept and the
    ;; sequence rules need the range/lazy-seq carriers. /xpath-fn
    ;; depends on all three, so it installs both.
    ("CL-XML-VOCABULARIES/TYPES" "*EBV-NODE-PREDICATE*"
     "src/fn/boolean.lisp" "src/types/registry.lisp")
    ("CL-XML-VOCABULARIES/TYPES" "*EBV-SEQUENCE-VIEW*"
     "src/fn/boolean.lisp" "src/types/registry.lisp")
    ("CL-XML-VOCABULARIES/XNUM"  "*TYPED-VALUE-UNWRAPPER*"
     "src/types/registry.lisp" "src/xnum/xnum.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*XSLT-INSTRUCTION-NAMES*"
     "src/xslt/compiler.lisp" "src/fn/context.lisp")
    ;; …and every implemented xsl: element, which XSLT 3.0's
    ;; element-available answers true for too (2026-09-25).
    ("CL-XML-VOCABULARIES/FN"    "*XSLT-ELEMENT-NAMES*"
     "src/xslt/compiler.lisp" "src/fn/context.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*SERIALIZE-HOOK*"
     "src/xslt/xslt.lisp" "src/fn/json.lisp")
    ;; fn:json-to-xml's `validate' (2026-10-05): the XSLT layer owns the
    ;; annotation hooks and the schema walk; /fn cannot see /xsd
    ("CL-XML-VOCABULARIES/FN"    "*JSON-TO-XML-VALIDATOR*"
     "src/xslt/instructions.lisp" "src/fn/json.lisp")
    ;; fn:doc's and fn:parse-xml's xsd-validation (day3 item 03,
    ;; 2026-10-20): spec:fn-40#func-doc “fn:doc” defines it as a validate expression
    ;; after the parse, which src/xquery owns and /fn cannot see
    ("CL-XML-VOCABULARIES/FN"    "*XSD-VALIDATION-HOOK*"
     "src/xquery/fn40-xsd-validator.lisp" "src/fn/context.lisp")
    ;; fn:doc's and fn:parse-xml's xinclude option (internal record of 2026-11-26, decision
    ;; 894): /xinclude depends on /xpath-fn's resolver, so /fn cannot see it
    ("CL-XML-VOCABULARIES/FN"    "*XINCLUDE-HOOK*"
     "src/xinclude/fn-option.lisp" "src/fn/context.lisp")
    ;; XSLT 3.0 §3.5.3.6 (2026-10-06): fn:function-lookup's dynamic
    ;; reference reaches a package's own declarations, not another
    ;; package's overrides; the XSLT layer knows packages, /eval does not
    ("CL-XML-VOCABULARIES/EVAL"  "*XSL-DYNAMIC-FUNCTION-FILTER*"
     "src/xslt/instructions.lisp" "src/eval/eval.lisp")
    ;; F&O 3.1 §5.3.5 arm 3 — the collation module asks the runtime
    ;; for the static base URI a relative collation reference resolves
    ;; against (Arc 3 of the collation census, 2026-09-02).
    ("CL-XML-VOCABULARIES/COLLATION" "*RELATIVE-COLLATION-BASE*"
     "src/fn/uri-schemes.lisp" "src/collation/compare.lisp")
    ;; Schema-aware arc 8 (2026-09): the substitution-group query
    ;; pattern matching consults, and the schema-typed xs:ID/IDREF
    ;; predicate fn:id/fn:idref consult. Same bridge idiom, same
    ;; reason — src/dom and src/fn cannot reference src/xsd's registry
    ;; or *IN-SCOPE-SCHEMA-VOCABULARIES* at read time; src/eval, which
    ;; loads after all three, installs both.
    ("CL-XML-VOCABULARIES/DOM"   "*SUBSTITUTION-GROUP-HEADS-FN*"
     "src/eval/eval.lisp" "src/dom/navigator.lisp")
    ;; typed-patterns (2026-09-06): schema-element(N)/schema-attribute(N)
    ;; ask the DECLARED type of N (XPath 3.1 §2.5.5.6/7's ET) through
    ;; the same bridge, for the same reason.
    ("CL-XML-VOCABULARIES/DOM"   "*SCHEMA-DECLARATION-TYPE-FN*"
     "src/eval/eval.lisp" "src/dom/navigator.lisp")
    ("CL-XML-VOCABULARIES/FN"    "*ATTRIBUTE-ID-KIND-FN*"
     "src/eval/eval.lisp" "src/fn/context.lisp")
    ;; is-id arc (2026-09-04): a copy made under validation=strip asks
    ;; whether the annotation it is dropping derives from xs:ID /
    ;; xs:IDREF(S), so it can keep the is-id / is-idrefs PROPERTY the
    ;; strip leaves unchanged (XSLT 3.0 §25.1). Same bridge, same
    ;; reason: src/dom cannot see src/xsd's registry.
    ("CL-XML-VOCABULARIES/DOM"   "*ANNOTATION-ID-KIND-HOOK*"
     "src/eval/eval.lisp" "src/dom/navigator.lisp")
    ;; deep-equal by content variety (2026-10-09, U1): fn:deep-equal
    ;; (src/fn, through DOM's ELEMENT-CONTENT-VARIETY) asks whether a
    ;; validated element's annotation is a simple type, element-only,
    ;; mixed or empty (F&O 3.1 §14.2.1). Same bridge, same reason:
    ;; src/dom cannot see src/xsd's registry.
    ("CL-XML-VOCABULARIES/DOM"   "*ANNOTATION-CONTENT-VARIETY-HOOK*"
     "src/eval/eval.lisp" "src/dom/navigator.lisp")
    ;; default-attribute-value arc (2026-09-05): the ATTRIBUTES :AROUND
    ;; method (src/dom, loads before src/xsd and src/eval) asks whether
    ;; an ELEMENT's validated type declares an absent attribute's
    ;; default/fixed value — same bridge, same reason as *SUBSTITUTION-
    ;; GROUP-HEADS-FN* just above.
    ("CL-XML-VOCABULARIES/DOM"   "*DEFAULT-ATTRIBUTE-MATERIALIZER*"
     "src/eval/eval.lisp" "src/dom/navigator.lisp")
    ;; packages-override arc (2026-09-05): RESOLVE-XSL-FUNCTION (src/eval)
    ;; answers the symbolic reference xsl:original (XSLT 3.0 §3.5.3.4)
    ;; by asking the XSLT layer which component is running; src/eval
    ;; loads first and cannot name *CURRENT-COMPONENT*, so
    ;; instructions.lisp installs the resolver. Same bridge, same reason.
    ("CL-XML-VOCABULARIES/EVAL"  "*XSL-ORIGINAL-RESOLVER*"
     "src/xslt/instructions.lisp" "src/eval/eval.lisp")
    ;; intel-sf S1 (2026-10-24): the typing kernel (src/eval) decides
    ;; fold-left's type-determined usage from a STYLESHEET function's
    ;; declared parameter types, which only the XSLT layer knows; the
    ;; same bridge as the two above, installed by the streamability pass.
    ("CL-XML-VOCABULARIES/EVAL"  "*STREAM-USER-FUNCTION-PARAM-TYPES*"
     "src/xslt/streamability.lisp" "src/eval/stream-type.lisp"))
  "(HOME-PACKAGE VAR-NAME INSTALLING-FILE DEFINING-FILE) for every
   cross-module late-bound hook in src/.

   MEASURED 2026-08-26 by two independent search shapes that agree:
   every load-time `(setf <qualified> *var* ...)` in src/ (32 setf hits,
   11 of them outside any defun), and every definition of those 11
   names. The first shape is reproduced by %LATE-BOUND-HOOK-SCAN below
   so the gate re-derives it rather than trusting this list.

   xn:*PARSE-XNUM-IMPLEMENTATION* is deliberately ABSENT: its defining
   file no longer writes it at all (main f35c918 made the legacy
   implementation PARSE-XNUM's NIL fallback), so it has one writer and
   no default-install to race. Guard 21 asserts its wiring.")

(defparameter +hooks-installed-by-name+
  '(("CL-XML-VOCABULARIES/FN" "*FUNCTION-LOOKUP-HOOK*"
     "CL-XML-VOCABULARIES/EVAL" "LOOKUP-NAMED-FUNCTION-AS-ITEM")
    ("CL-XML-VOCABULARIES/FN" "*NAMED-FUNCTION-LOOKUP*"
     "CL-XML-VOCABULARIES/EVAL" "LOOKUP-NAMED-FUNCTION-AS-ITEM")
    ;; decision of 2026-12-06: every other hook installed with a named function
    ("CL-XML-VOCABULARIES/TYPES" "*SCHEMA-TYPE-LABELLER*"
     "CL-XML-VOCABULARIES/EVAL" "SCHEMA-TYPE-LABEL")
    ("CL-XML-VOCABULARIES/FN" "*PARTIAL-ARGUMENT-HOOK*"
     "CL-XML-VOCABULARIES/EVAL" "COERCE-PARTIAL-ARGUMENT")
    ;; the hottest: every inline function call. Timed by name against the
    ;; function object before it moved — about 11 instructions a call, a
    ;; quarter of a percent of an inline call's own work
    ("CL-XML-VOCABULARIES/FN" "*FUNCTION-INVOKE-HOOK*"
     "CL-XML-VOCABULARIES/EVAL" "INVOKE-INLINE-FUNCTION")
    ("CL-XML-VOCABULARIES/DOM" "*KIND-TEST-ANNOTATION-DERIVES-FROM-P*"
     "CL-XML-VOCABULARIES/EVAL" "KIND-TEST-TYPE-MATCHES-P")
    ("CL-XML-VOCABULARIES/XSD" "*TYPE-ALTERNATIVE-TEST-FN*"
     "CL-XML-VOCABULARIES/EVAL" "%TYPE-ALTERNATIVE-TEST")
    ("CL-XML-VOCABULARIES/XSD" "*ASSERTION-TEST-FN*"
     "CL-XML-VOCABULARIES/EVAL" "%FIRST-FALSE-ASSERTION")
    ("CL-XML-VOCABULARIES/TYPES" "*EBV-EXTENSION*"
     "CL-XML-VOCABULARIES/SPARQL" "SPARQL-EBV-EXTENSION")
    ("CL-XML-VOCABULARIES/TYPES" "*EBV-NODE-PREDICATE*"
     "CL-XML-VOCABULARIES/DOM" "GNODE-P")
    ("CL-XML-VOCABULARIES/TYPES" "*EBV-SEQUENCE-VIEW*"
     "CL-XML-VOCABULARIES/FN" "EBV-SEQUENCE-VIEW")
    ("CL-XML-VOCABULARIES/FN" "*SERIALIZE-HOOK*"
     "CL-XML-VOCABULARIES/XSLT" "SERIALIZE-ITEMS-FOR-FN")
    ("CL-XML-VOCABULARIES/EVAL" "*XSL-DYNAMIC-FUNCTION-FILTER*"
     "CL-XML-VOCABULARIES/XSLT" "DYNAMIC-FUNCTION-ANSWER")
    ("CL-XML-VOCABULARIES/DOM" "*ANNOTATION-ID-KIND-HOOK*"
     "CL-XML-VOCABULARIES/EVAL" "%ID-KIND-OF-ANNOTATION")
    ("CL-XML-VOCABULARIES/DOM" "*ANNOTATION-CONTENT-VARIETY-HOOK*"
     "CL-XML-VOCABULARIES/EVAL" "%XSD-CONTENT-VARIETY-OF-ANNOTATION")
    ("CL-XML-VOCABULARIES/DOM" "*DEFAULT-ATTRIBUTE-MATERIALIZER*"
     "CL-XML-VOCABULARIES/EVAL" "%MATERIALIZE-DEFAULT-ATTRIBUTES")
    ("CL-XML-VOCABULARIES/EVAL" "*STREAM-USER-FUNCTION-PARAM-TYPES*"
     "CL-XML-VOCABULARIES/XSLT" "SA-USER-FUNCTION-PARAM-TYPES"))
  "(HOOK-PACKAGE HOOK-NAME TARGET-PACKAGE TARGET-NAME) for each late-bound hook
   that must hold its target's SYMBOL, never the function object (decision
   2465): a relied-on component another party serves is installed by name, so
   a call through the hook passes through the name — which an encapsulation
   (the watcher's mechanism) sees and an override swaps. A function object
   hides those calls: fn:function-lookup's, through *FUNCTION-LOOKUP-HOOK*,
   were invisible until the hook was installed by name.

   Since decision of 2026-12-06 every hook of +LATE-BOUND-HOOKS+ installed with a
   NAMED function is here. Those still holding a function object hold a
   LAMBDA (no name to install yet: *ANNOTATION-VALUE-PARSER*,
   *ANALYZE-STRING-RESULT-ANNOTATOR*, *JSON-TO-XML-VALIDATOR*,
   *RELATIVE-COLLATION-BASE*, *SUBSTITUTION-GROUP-HEADS-FN*,
   *SCHEMA-DECLARATION-TYPE-FN*, *ATTRIBUTE-ID-KIND-FN*,
   *XSL-ORIGINAL-RESOLVER*); a hook installed with #'NAME is a row here or,
   when its cost by name is measured and declined, of +HOOKS-HELD-AS-OBJECTS+.")

(defparameter +hooks-held-as-objects+
  '(("CL-XML-VOCABULARIES/XNUM" "*TYPED-VALUE-UNWRAPPER*"
     "CL-XML-VOCABULARIES/TYPES" "UNWRAP"
     "every numeric test (nan-p, infinite-p ...) calls through it: by its symbol, perf-ratchet's
      rows read up to 1.2% more instructions, 0.6% on their geometric mean (decision of 2026-12-06's
      measurement; the other fifteen hooks moved together read 0.07% less)"))
  "(HOOK-PACKAGE HOOK-NAME TARGET-PACKAGE TARGET-NAME WHY) for each late-bound
   hook that holds a NAMED function's object on purpose: its install by name
   was measured and costs what WHY says. Guard41's fifth check passes it, and
   only while it holds exactly that target's function object: a hook here is
   one the watcher cannot see through by decision, not by oversight.")

(defun %late-bound-hook-scan ()
  "Every cross-module load-time write of a special variable in src/.
   Returns (FILE LINE VAR-NAME) triples, VAR-NAME upcased and stripped
   of its package qualifier.

   Line-based, and that is the point. The enumeration this replaces was
   a regex anchored at column 0, which cannot see the three installs
   wrapped in (EVAL-WHEN (:LOAD-TOPLEVEL :EXECUTE) ...). Tracking the
   enclosing top-level form by indentation instead catches any nesting,
   and excludes the setfs that live inside a DEFUN/DEFMACRO (runtime
   assignment, not an install).

   SCOPE, stated so it is not mistaken for totality: a write counts
   only if the variable is PACKAGE-QUALIFIED, which is what makes it
   cross-module. A module writing its own special at load time is a
   different shape and is not this guard's business."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies))
        (found '()))
    (dolist (file (sort (directory (merge-pathnames "src/**/*.lisp" root))
                        #'string< :key #'namestring))
      (let ((rel (enough-namestring file root))
            (top "")
            (n 0))
        (with-open-file (in file :external-format :utf-8)
          (loop for line = (read-line in nil) while line
                do (incf n)
                   (when (and (plusp (length line)) (char= (char line 0) #\())
                     (setf top line))
                   (let* ((code (subseq line 0 (or (position #\; line) (length line))))
                          (at (search "(setf " code)))
                     (when (and at (not (and (> (length top) 4)
                                             (string= "(def" top :end2 4))))
                       (let* ((rest (string-left-trim " " (subseq code (+ at 6))))
                              (end (or (position-if (lambda (c)
                                                      (member c '(#\Space #\( #\) #\Newline)))
                                                    rest)
                                       (length rest)))
                              (tok (subseq rest 0 end))
                              (colon (position #\: tok :from-end t)))
                         (when (and colon
                                    (< (1+ colon) (length tok))
                                    (char= (char tok (1+ colon)) #\*)
                                    (char= (char tok (1- (length tok))) #\*))
                           (push (list rel n (string-upcase (subseq tok (1+ colon))))
                                 found))))))))) 
    (nreverse found)))

(defun test-guard-late-bound-hooks ()
  (let* ((scanned (%late-bound-hook-scan))
         (scanned-names (sort (mapcar #'third scanned) #'string<))
         (declared-names (sort (mapcar #'second +late-bound-hooks+) #'string<)))
    ;; 1. COMPLETENESS. The scan re-derives the set; the table declares
    ;;    it. A new hook, or a deleted one, moves these apart.
    (check "guard41 the scan finds exactly the declared hook installs"
           declared-names scanned-names)
    ;; 2. THE CLASS INVARIANT. Every hook's DEFINING form must be a
    ;;    DEFVAR. A DEFPARAMETER makes the defining file a second
    ;;    load-time writer of NIL — which is the whole defect.
    (let ((root (asdf:system-source-directory :cl-xml-vocabularies))
          (bad '()))
      (dolist (h +late-bound-hooks+)
        (destructuring-bind (pkg name installer definer) h
          (declare (ignore pkg installer))
          (let ((seen nil))
            (with-open-file (in (merge-pathnames definer root) :external-format :utf-8)
              (loop for line = (read-line in nil) while line
                    do (dolist (form '("(defvar " "(defparameter "))
                         (when (and (>= (length line) (length form))
                                    (string= form line :end2 (length form))
                                    (let ((rest (string-left-trim " " (subseq line (length form)))))
                                      (and (>= (length rest) (length name))
                                           (string-equal name rest :end2 (length name)))))
                           (setf seen form)))))
            (unless (equal seen "(defvar ")
              (push (list name definer (or seen :not-found)) bad)))))
      (check "guard41 every late-bound hook is defined with DEFVAR" '() bad))
    ;; 3. LIVENESS. All eleven are wired in the gate's image (measured
    ;;    2026-08-26: eleven of eleven, no exceptions to declare).
    (let ((unwired '()))
      (dolist (h +late-bound-hooks+)
        (destructuring-bind (pkg name installer definer) h
          (declare (ignore installer definer))
          (let* ((p (find-package pkg))
                 (s (and p (find-symbol name p))))
            (unless (and s (boundp s) (symbol-value s))
              (push (list pkg name (cond ((not p) :no-package)
                                         ((not s) :no-symbol)
                                         ((not (boundp s)) :unbound)
                                         (t :nil)))
                    unwired)))))
      (check "guard41 every late-bound hook is wired" '() unwired))
    ;; 4. BY NAME (decision of 2026-12-13). Each hook of +HOOKS-INSTALLED-BY-NAME+
    ;;    holds its target's symbol, fbound: a function object installed
    ;;    there again hides the calls through it from the watcher.
    (check "guard41 the relied-on hooks are installed by name, not as function objects"
           '()
           (loop for (hpkg hname tpkg tname) in +hooks-installed-by-name+
                 for hook = (and (find-package hpkg) (find-symbol hname hpkg))
                 for target = (and (find-package tpkg) (find-symbol tname tpkg))
                 for value = (and hook (boundp hook) (symbol-value hook))
                 unless (and target (fboundp target) (eq value target))
                   collect (list hname (cond ((null hook) :no-hook)
                                             ((null target) :no-target)
                                             ((functionp value) :function-object)
                                             (t value)))))
    ;; 5. NO NAMED FUNCTION AS AN OBJECT (decision of 2026-12-06). A hook of
    ;;    +LATE-BOUND-HOOKS+ holding a global function's object — an
    ;;    install written #'NAME — hides its calls as 4 says; it belongs in
    ;;    +HOOKS-INSTALLED-BY-NAME+, installed as 'NAME — or, its cost by
    ;;    name measured and declined, in +HOOKS-HELD-AS-OBJECTS+, which it
    ;;    must then match (a row there whose hook holds anything but its
    ;;    target's object is stale). A lambda has no name to install and is
    ;;    not this check's.
    (check "guard41 no late-bound hook holds a named function as an object, but those declared so"
           '()
           (append
            (loop for (pkg name) in +late-bound-hooks+
                  for hook = (and (find-package pkg) (find-symbol name pkg))
                  for value = (and hook (boundp hook) (symbol-value hook))
                  for fname = (and (functionp value)
                                   (nth-value 2 (function-lambda-expression value)))
                  when (and fname (symbolp fname) (fboundp fname)
                            (eq (fdefinition fname) value)
                            (not (find name +hooks-held-as-objects+ :key #'second :test #'string=)))
                    collect (list name fname))
            (loop for (hpkg hname tpkg tname) in +hooks-held-as-objects+
                  for hook = (and (find-package hpkg) (find-symbol hname hpkg))
                  for target = (and (find-package tpkg) (find-symbol tname tpkg))
                  unless (and hook target (boundp hook) (fboundp target)
                              (eq (symbol-value hook) (fdefinition target)))
                    collect (list hname :declared-held-as-object-but-is
                                  (and hook (boundp hook) (symbol-value hook))))))))

(defparameter *capture-cells*
  ;; Guard 42 — capture groups, pinned before :thompson has any
  ;; (docs/regex-engine-scope.md, stage B′). Each row: pattern, input, the
  ;; first match's span, and its groups 1..G as (start . end) or NIL.
  ;; Every pin is the answer :pcre2, :ppcre and :native give (measured
  ;; 2026-09-15, all three agree on all ten) and, where noted, Saxon HE
  ;; 13.0 (docs/pike-vm-scope.md, Stage B items 6, 7, 14). Each row
  ;; indicts one mechanism the capture tier must get right:
  ;;   RETENTION  group 1 keeps an earlier iteration's capture (Saxon [a])
  ;;   PRIORITY   leftmost-first per group (Saxon [a][bcd][])
  ;;   ZONE       F&O 5.6.1.3 permits either answer; every oracle picks empty
  ;;   RESTORE    a failed branch's writes must not leak (Saxon [][][a][c])
  ;;   REC        the example in F&O 5.6.4
  ;;   LAST       "only the last substring", F&O 5.6.1.3
  ;;   NESTED, LEXER (optional group present / absent), UNSET (NIL, not absent)
  '(("^(?:(a)|b)+$"               "ab"    (0 . 2) ((0 . 1)))
    ("(a|ab)(c|bcd)(d*)"          "abcd"  (0 . 4) ((0 . 1) (1 . 4) (4 . 4)))
    ("(a*)+"                      "aaaa"  (0 . 4) ((4 . 4)))
    ("(a)(b)|(a)(c)"              "ac"    (0 . 2) (nil nil (0 . 1) (1 . 2)))
    ("(ab)|(a)"                   "abcd"  (0 . 2) ((0 . 2) nil))
    ("(a)*"                       "aaa"   (0 . 3) ((2 . 3)))
    ("((a)b)"                     "ab"    (0 . 2) ((0 . 2) (0 . 1)))
    ("([0-9]+)(?:\\.([0-9]+))?"   "12.5x" (0 . 4) ((0 . 2) (3 . 4)))
    ("([0-9]+)(?:\\.([0-9]+))?"   "12x"   (0 . 2) ((0 . 2) nil))
    ("x(a)?y"                     "xy"    (0 . 2) (nil))
    ;; RESTORE AT A CLOSE (regex-engine C1): branch 1 opens and CLOSES
    ;; group 1 empty before failing at `y`; its commit must be undone for
    ;; branch 2. The RESTORE row above cannot see this — its failed branch
    ;; closes nothing before it fails. A Pike closure that skipped the
    ;; close-side restore answered ((0 . 0)) here, found by the seeded
    ;; group differential (1 cell in 5,000).
    ("(?:(x?)y|z)"                "z"     (0 . 1) (nil))))

(defun %scan-capture (backend-var backend compile-fn scan-fn start-fn end-fn groups-fn pattern input)
  "(span groups) of the first match, or :CONTROL-STACK-EXHAUSTED."
  (handler-case
      (progv (list backend-var) (list backend)
        (let ((m (funcall scan-fn (funcall compile-fn pattern) input)))
          (and m (list (cons (funcall start-fn m) (funcall end-fn m))
                       (coerce (subseq (funcall groups-fn m) 1) 'list)))))
    (storage-condition () :control-stack-exhausted)))

(defun test-guard-capture-cells ()
  "Guard 42. The pinned capture vectors on every backend that captures.

   :thompson joined the pinned set with the Pike VM tier (regex-engine C1,
   2026-09-15). Until then its SCAN returned the span with an empty group
   vector, pinned here as a STATED GAP naming the right answer; C1 failed
   all ten gap checks at once — each because :thompson now gave the pin —
   and the gap was replaced by the pin, as the idiom intends."
  (let ((re (find-package "HEDDLE")))
    (if (null re)
        (check "guard42 regex package present" t t)
        (let ((bv (find-symbol "*REGEX-BACKEND*" re))
              (cf (find-symbol "COMPILE-XPATH-REGEX" re))
              (sc (find-symbol "XPATH-REGEX-SCAN" re))
              (ms (find-symbol "MATCH-RESULT-START" re))
              (me (find-symbol "MATCH-RESULT-END" re))
              (mg (find-symbol "MATCH-RESULT-GROUPS" re)))
          (dolist (cell *capture-cells*)
            (destructuring-bind (pattern input span groups) cell
              (dolist (backend (%usable-backends '(:pcre2 :ppcre :native :thompson)))
                (check (format nil "guard42 ~(~a~) captures: ~s / ~s" backend pattern input)
                       (list span groups)
                       (%scan-capture bv backend cf sc ms me mg pattern input)))))))))

(defun derive-named-captures (groups names)
  "The value each capture NAME must have, derived from a NUMBERED match —
   the oracle for symbol-named captures (docs/regex-engine-scope.md N3,
   §7), computed from what a numbered backend returns rather than written
   by hand. GROUPS is the list of group extents 1..G ((start . end) or
   NIL); NAMES is an alist (group-number . symbol). Returns an alist
   (symbol . extent-or-NIL) in first-appearance order.

   N3: every group carrying a name writes ONE shared capture, and the
   later write wins. On a match's single path that is the participating
   group that ENDS last; at an equal end, the ENCLOSING group (the smaller
   start), which closes after the group inside it. A retained group from
   an earlier iteration always ends before a later iteration's write, so
   the rule holds under repetition too."
  (let ((result '()))
    (loop for (number . name) in names
          do (let ((extent (nth (1- number) groups))
                   (entry (assoc name result)))
               (unless entry
                 (setf entry (cons name nil))
                 (setf result (append result (list entry))))
               (when extent
                 (let ((best (cdr entry)))
                   (when (or (null best)
                             (> (cdr extent) (cdr best))
                             (and (= (cdr extent) (cdr best))
                                  (< (car extent) (car best))))
                     (setf (cdr entry) extent))))))
    result))

(defparameter *named-capture-cells*
  ;; Guard 43. Each row: a NUMBERED pattern the engine parses today, the
  ;; names the capture tier will attach to its groups ((number . symbol)),
  ;; an input, and the named values N3 DECIDES — written here because they
  ;; are decisions (David, 2026-09-15: duplicate names share one capture),
  ;; and checked against DERIVE-NAMED-CAPTURES applied to what every
  ;; numbered backend actually returns. When C0/C5 give the engine names,
  ;; its named answer is checked against the same derivation, not against
  ;; this column. Shapes, in order: a duplicate across alternatives (each
  ;; branch), both duplicates on one path (the later write), duplicates
  ;; under repetition (the last iteration's write), nested duplicates at an
  ;; equal end (the enclosing group closes last), unset, an optional group
  ;; present and absent, and named groups mixed with unnamed ones.
  '(("([0-9]{4})-[0-9]{2}|[0-9]{2}/([0-9]{4})" ((1 . year) (2 . year)) "2026-09"
     ((year . (0 . 4))))
    ("([0-9]{4})-[0-9]{2}|[0-9]{2}/([0-9]{4})" ((1 . year) (2 . year)) "09/2026"
     ((year . (3 . 7))))
    ("(a)(b)"                   ((1 . n) (2 . n))      "ab"   ((n . (1 . 2))))
    ("(?:(a)|(b))+"             ((1 . n) (2 . n))      "ba"   ((n . (1 . 2))))
    ;; the same on "ab": here group 1 holds the EARLIER write, so a
    ;; first-write rule reads it — the "ba" row alone cannot tell them apart
    ("(?:(a)|(b))+"             ((1 . n) (2 . n))      "ab"   ((n . (1 . 2))))
    ("((a)b)"                   ((1 . n) (2 . n))      "ab"   ((n . (0 . 2))))
    ;; an EQUAL end, which ((a)b) never reaches: the enclosing group closes
    ;; after the one inside it, so it is the later write
    ("(a(b))"                   ((1 . n) (2 . n))      "ab"   ((n . (0 . 2))))
    ("x(a)?y"                   ((1 . n))              "xy"   ((n . nil)))
    ("([0-9]+)(?:\\.([0-9]+))?" ((1 . int) (2 . frac)) "12.5" ((int . (0 . 2)) (frac . (3 . 4))))
    ("([0-9]+)(?:\\.([0-9]+))?" ((1 . int) (2 . frac)) "12"   ((int . (0 . 2)) (frac . nil)))
    ("(a)(b)(c)"                ((1 . x) (3 . z))      "abc"  ((x . (0 . 1)) (z . (2 . 3))))))

(defun test-guard-named-capture-oracle ()
  "Guard 43. The named-capture ORACLE, before names exist: for every cell
   and every numbered backend, DERIVE-NAMED-CAPTURES over the backend's
   own groups must give the values N3 decides. A backend disagreement or a
   wrong derivation rule both read red here, long before an engine with
   names is judged against the derivation."
  (let ((re (find-package "HEDDLE")))
    (if (null re)
        (check "guard43 regex package present" t t)
        (let ((bv (find-symbol "*REGEX-BACKEND*" re))
              (cf (find-symbol "COMPILE-XPATH-REGEX" re))
              (sc (find-symbol "XPATH-REGEX-SCAN" re))
              (ms (find-symbol "MATCH-RESULT-START" re))
              (me (find-symbol "MATCH-RESULT-END" re))
              (mg (find-symbol "MATCH-RESULT-GROUPS" re)))
          (dolist (cell *named-capture-cells*)
            (destructuring-bind (pattern names input decided) cell
              (dolist (backend (%usable-backends '(:pcre2 :ppcre :native)))
                (let ((numbered (%scan-capture bv backend cf sc ms me mg pattern input)))
                  (check (format nil "guard43 ~(~a~) derived names: ~s ~s / ~s"
                                 backend (mapcar #'cdr names) pattern input)
                         decided
                         (and (consp numbered)
                              (derive-named-captures (second numbered) names)))))))))))

(defun test-guard-capture-table ()
  "Guard 44 (regex-engine C0). The capture table, and the first engine that
   answers by NAME. No syntax names a group yet, so each cell parses its
   numbered pattern, sets RX-GROUP-NAME on the groups guard 43's cell names,
   and compiles through COMPILE-NFA-REGEX-FROM-AST on :native. Checked:
   (1) the table's group→slot map for shapes with no names, a shared name,
   mixed, a duplicate across alternatives and a non-adjacent duplicate;
   (2) every named value from MATCH-CAPTURE equals DERIVE-NAMED-CAPTURES over
   :pcre2's NUMBERED groups for the same pattern — the engine judged against
   the derivation, not against written values; (3) the numbered view of a
   shared name shows the shared extent under both numbers (N2, stated)."
  (let* ((re (find-package "HEDDLE"))
         (sym (lambda (name) (and re (find-symbol name re)))))
    (if (or (null re) (null (funcall sym "BUILD-CAPTURE-TABLE")))
        (check "guard44 capture table present" t t)
        (labels ((fn (name) (symbol-function (funcall sym name)))
                 (named-ast (pattern names)
                   (multiple-value-bind (ast group-count) (funcall (fn "PARSE-REGEX") pattern)
                     (labels ((walk (node)
                                (cond ((funcall (fn "RX-GROUP-P") node)
                                       (let ((name (cdr (assoc (funcall (fn "RX-GROUP-INDEX") node) names))))
                                         (when name
                                           (setf (slot-value node (funcall sym "NAME")) name)))
                                       (walk (funcall (fn "RX-GROUP-BODY") node)))
                                      ((funcall (fn "RX-SEQUENCE-P") node)
                                       (mapc #'walk (funcall (fn "RX-SEQUENCE-CHILDREN") node)))
                                      ((funcall (fn "RX-ALTERNATION-P") node)
                                       (mapc #'walk (funcall (fn "RX-ALTERNATION-BRANCHES") node)))
                                      ((funcall (fn "RX-QUANTIFIER-P") node)
                                       (walk (funcall (fn "RX-QUANTIFIER-BODY") node))))))
                       (walk ast))
                     (values ast group-count)))
                 (native-named (pattern names)
                   (multiple-value-bind (ast group-count) (named-ast pattern names)
                     (funcall (fn "COMPILE-NFA-REGEX-FROM-AST") ast group-count pattern)))
                 (thompson-named (pattern names)
                   (multiple-value-bind (ast group-count) (named-ast pattern names)
                     (funcall (fn "COMPILE-THOMPSON-REGEX-FROM-AST") ast group-count pattern))))
          ;; (1) the table
          (dolist (row '(("(a)(b)"    ()                    #(0 1 2)   2)
                         ("(a)(b)"    ((1 . n) (2 . n))     #(0 1 1)   1)
                         ("(a)(b)(c)" ((1 . x) (3 . z))     #(0 1 2 3) 3)
                         ("(a)(b)(c)" ((1 . n) (3 . n))     #(0 1 2 1) 2)
                         ("([0-9]{4})-[0-9]{2}|[0-9]{2}/([0-9]{4})" ((1 . year) (2 . year)) #(0 1 1) 1)))
            (destructuring-bind (pattern names group-slot slot-count) row
              (multiple-value-bind (ast group-count) (named-ast pattern names)
                (let ((table (funcall (fn "BUILD-CAPTURE-TABLE") ast group-count)))
                  (check (format nil "guard44 table ~s ~s: group→slot ~s, ~d slot~:p"
                                 pattern (mapcar #'cdr names) group-slot slot-count)
                         (list (coerce group-slot 'list) slot-count)
                         (list (coerce (funcall (fn "CAPTURE-TABLE-GROUP-SLOT") table) 'list)
                               (funcall (fn "CAPTURE-TABLE-SLOT-COUNT") table)))))))
          ;; (2) named answers against the derivation over :pcre2's numbered groups
          (let ((bv (funcall sym "*REGEX-BACKEND*"))
                (cf (funcall sym "COMPILE-XPATH-REGEX"))
                (sc (funcall sym "XPATH-REGEX-SCAN"))
                (ms (funcall sym "MATCH-RESULT-START"))
                (me (funcall sym "MATCH-RESULT-END"))
                (mg (funcall sym "MATCH-RESULT-GROUPS")))
            (dolist (cell *named-capture-cells*)
              (destructuring-bind (pattern names input decided) cell
                (declare (ignore decided))
                (let* ((numbered (%scan-capture bv (%oracle-backend) cf sc ms me mg pattern input))
                       (derived (and (consp numbered)
                                     (derive-named-captures (second numbered) names))))
                  (dolist (engine-spec (list (cons :native #'native-named)
                                             (cons :thompson #'thompson-named)))
                    (let* ((m (handler-case (funcall (fn "XPATH-REGEX-SCAN")
                                                     (funcall (cdr engine-spec) pattern names) input)
                                (storage-condition () nil)))
                           (engine (and m (mapcar (lambda (entry)
                                                    (cons (car entry)
                                                          (funcall (fn "MATCH-CAPTURE") m (car entry))))
                                                  derived))))
                      (check (format nil "guard44 ~(~s~) by name = derivation: ~s ~s / ~s"
                                     (car engine-spec) (mapcar #'cdr names) pattern input)
                             derived engine)))))))
          ;; (3) the numbered view of a shared name
          (dolist (compile-named (list #'native-named #'thompson-named))
            (let ((m (funcall (fn "XPATH-REGEX-SCAN") (funcall compile-named "(a)(b)" '((1 . n) (2 . n))) "ab")))
              (check "guard44 a shared name shows its one extent under both numbers (N2)"
                     '((1 . 2) (1 . 2))
                     (coerce (subseq (funcall (fn "MATCH-RESULT-GROUPS") m) 1) 'list))))))))

(defun test-guard-lexer-door ()
  "Guard 45 (regex-engine C3). LEX-TOKEN / LEX-TOKEN-RANGE: maximal munch
   for the END, declaration order for the TAG, the Pike VM over exactly the
   span for the groups. Every cell runs twice, with *DFA-ENABLED* T (the DFA
   span pass) and NIL (the NFA span pass), which must agree — guard 14's
   contract for the new door. Each cell names the mechanism it indicts:
   `iffy` (longest, not first), `if ` (declaration order), `a|ab` and
   `(a)|(a)(b)` (an early accept is ignored, never a cut — the no-cut
   control), `(a$)|(a)` on \"ab\" (`$` means END, not the token's end),
   START > 0 (group offsets), the empty token, a UTF-8 byte end. Then the
   N7 row width (3 and 1 groups → 9, where summed tables would be 12), the
   compile-time refusal of a state shared by two tags, and that a tagged
   machine's ordinary SCAN carries no rows (its tags number groups
   independently). Values pinned from the seeded differential against
   :pcre2 `^(?:P)$` on the lexeme (scratch lex-probe, 2026-09-15)."
  (let* ((re (find-package "HEDDLE"))
         (sym (lambda (name) (and re (find-symbol name re)))))
    (if (or (null re) (null (funcall sym "LEX-TOKEN")))
        (check "guard45 lexer door present" t t)
        (labels ((fn (name) (symbol-function (funcall sym name)))
                 (tagged (pairs) (funcall (fn "COMPILE-TAGGED-ALTERNATION") pairs))
                 (plain (pattern) (funcall (fn "COMPILE-XPATH-REGEX-WITH-BACKEND") :thompson pattern))
                 (octets (s) (sb-ext:string-to-octets s :external-format :utf-8))
                 (answer (thunk)
                   (handler-case (multiple-value-list (funcall thunk))
                     (error (e) (list :error (princ-to-string e))))))
          (let ((kw (tagged '((:kw . "^(?:if)") (:id . "^(?:[a-z]+)"))))
                (num (tagged '((:num . "^(?:([0-9]+)(?:\\.([0-9]+))?)") (:id . "^(?:[a-z]+)"))))
                (word (tagged '((:w . "^(?:(\\p{L}+)([0-9]*))") (:sp . "^(?: +)"))))
                (dollar (plain "^(?:(a$)|(a))")))
            (dolist (cell
                     (list
                      (list "`iffy` is the identifier (longest)" (lambda () (funcall (fn "LEX-TOKEN") kw "iffy")) '(:id 4 nil))
                      (list "`if ` is the keyword (declaration order)" (lambda () (funcall (fn "LEX-TOKEN") kw "if ")) '(:kw 2 nil))
                      (list "12.5x groups" (lambda () (funcall (fn "LEX-TOKEN") num "12.5x")) '(:num 4 #(nil (0 . 2) (3 . 4))))
                      (list "12x group 2 unset" (lambda () (funcall (fn "LEX-TOKEN") num "12x")) '(:num 2 #(nil (0 . 2) nil)))
                      (list "START 2: offsets in INPUT" (lambda () (funcall (fn "LEX-TOKEN") num "xx12.5" :start 2)) '(:num 6 #(nil (2 . 4) (5 . 6))))
                      (list ":captures nil" (lambda () (funcall (fn "LEX-TOKEN") num "12.5x" :captures nil)) '(:num 4 nil))
                      (list "a|ab is 2" (lambda () (funcall (fn "LEX-TOKEN") (plain "^(?:a|ab)") "ab")) '(t 2 nil))
                      (list "an early accept is not a cut" (lambda () (funcall (fn "LEX-TOKEN") (plain "^(?:(a)|(a)(b))") "abz")) '(t 2 #(nil nil (0 . 1) (1 . 2))))
                      (list "`$` is END, not the token end" (lambda () (funcall (fn "LEX-TOKEN") dollar "ab")) '(t 1 #(nil nil (0 . 1))))
                      (list "`$` at END" (lambda () (funcall (fn "LEX-TOKEN") dollar "a")) '(t 1 #(nil (0 . 1) nil)))
                      (list "no accept" (lambda () (funcall (fn "LEX-TOKEN") (plain "^(?:[0-9]+)") "x")) '(nil nil nil))
                      (list "the empty token" (lambda () (funcall (fn "LEX-TOKEN") (plain "^(?:a*)") "b")) '(t 0 nil))
                      (list "range: UTF-8 byte end, char length" (lambda () (funcall (fn "LEX-TOKEN-RANGE") word (octets "héllo9 x") 0 9)) '(:w 7 6 #(nil (0 . 5) (5 . 6))))
                      (list "range: from byte 7" (lambda () (funcall (fn "LEX-TOKEN-RANGE") word (octets "héllo9 x") 7 9)) '(:sp 8 1 nil))
                      (list "range: `$` at the END byte" (lambda () (funcall (fn "LEX-TOKEN-RANGE") dollar (octets "ab") 0 1)) '(t 1 1 #(nil (0 . 1) nil)))
                      (list "range: `$` is END, not the token end" (lambda () (funcall (fn "LEX-TOKEN-RANGE") dollar (octets "ab") 0 2)) '(t 1 1 #(nil nil (0 . 1))))))
              (destructuring-bind (label thunk expected) cell
                (dolist (dfa '(t nil))
                  (progv (list (funcall sym "*DFA-ENABLED*")) (list dfa)
                    (check (format nil "guard45 ~a [dfa ~a]" label dfa)
                           expected (answer thunk))))))
            (check "guard45 N7: tags with 3 and 1 groups share a 9-word row"
                   9 (funcall (fn "TP-ROW-WIDTH")
                              (funcall (fn "COMPILED-THOMPSON-REGEX-PROGRAM")
                                       (tagged '((:three . "^(?:(a)(b)(c))") (:one . "^(?:(d))"))))))
            (check "guard45 a state claimed by two tags is refused at compile time"
                   :refused
                   (handler-case (let ((claims (make-hash-table :test 'eq))
                                       (s (funcall (fn "MAKE-NFA-STATE") :kind :accept)))
                                   (funcall (fn "%CLAIM-FRAGMENT-STATES") s nil claims :a)
                                   (funcall (fn "%CLAIM-FRAGMENT-STATES") s nil claims :b)
                                   :accepted)
                     (error () :refused)))
            (check "guard45 a tagged machine's SCAN carries no rows"
                   '(nil)
                   (coerce (funcall (fn "MATCH-RESULT-GROUPS") (funcall (fn "XPATH-REGEX-SCAN") num "12.5")) 'list))
            (check "guard45 a multiline regex is refused"
                   :refused
                   (handler-case (progn (funcall (fn "LEX-TOKEN")
                                                 (funcall (fn "COMPILE-XPATH-REGEX-WITH-BACKEND") :thompson "^a" :multiline t)
                                                 "a")
                                        :accepted)
                     (error () :refused))))))))

(defun test-guard-sexp-front-end ()
  "Guard 46 (regex-engine C5). The s-expression front end against cl-ppcre
   itself, LIVE — cl-ppcre is the oracle and is loaded with the regex system.
   (1) One cell per semantic the front end had to reproduce from cl-ppcre's
   source rather than borrow from the XPath dialect: dot and #\\Return, `$`
   before a final newline, \\z, multiline `^` after a trailing newline, ASCII
   \\d, \\w, \\s, word boundaries, CHAR-EQUAL literals, case-insensitive and
   inverted classes, mode leaking across :ALTERNATION but not out of :GROUP or
   :REGISTER, (:FLAGS), lazy repetition, an empty iteration, back-references
   with and without case — first match, its registers and every match span,
   on :thompson and :native. (2) The refusal table: every refused form
   signals SEXP-REGEX-REFUSED. (3) The one deliberate difference: names are
   symbols (a string is refused) and a shared name is one capture. (4) An
   anchor that reads neighbouring characters keeps its program off the DFA,
   the stepper and the lexer door."
  (let* ((re (find-package "HEDDLE"))
         (sym (lambda (name) (and re (find-symbol name re)))))
    (if (or (null re) (null (funcall sym "COMPILE-SEXP-REGEX")) (null (find-package "CL-PPCRE")))
        (check "guard46 s-expression front end present" t t)
        (labels ((fn (name) (symbol-function (funcall sym name)))
                 (ppcre-fn (name) (symbol-function (find-symbol name "CL-PPCRE")))
                 (ppcre (tree s modes)
                   (let ((scanner (apply (ppcre-fn "CREATE-SCANNER") (copy-tree tree) modes)))
                     (multiple-value-bind (ms me rs re*) (funcall (ppcre-fn "SCAN") scanner s)
                       (list (and ms (cons ms me))
                             (and ms (loop for a across rs for b across re* collect (and a (cons a b))))
                             ;; ALL-MATCHES, not SCAN :START in a loop: cl-ppcre's
                             ;; `^` holds at a :START position, which read as two
                             ;; extra empty matches here on the first run
                             (loop for (a b) on (funcall (ppcre-fn "ALL-MATCHES") scanner s) by #'cddr
                                   collect (cons a b))))))
                 (ours (tree s modes backend)
                   (handler-case
                       (let* ((c (apply (fn "COMPILE-SEXP-REGEX") tree :backend backend modes))
                              (m (funcall (fn "XPATH-REGEX-SCAN") c s)))
                         (list (and m (cons (funcall (fn "MATCH-RESULT-START") m) (funcall (fn "MATCH-RESULT-END") m)))
                               (and m (coerce (subseq (funcall (fn "MATCH-RESULT-GROUPS") m) 1) 'list))
                               (mapcar (lambda (m) (cons (funcall (fn "MATCH-RESULT-START") m)
                                                         (funcall (fn "MATCH-RESULT-END") m)))
                                       (funcall (fn "XPATH-REGEX-SCAN-ALL") c s))))
                     (error (e) (list :error (princ-to-string e))))))
          (let ((nl (string #\Newline)) (cr (string #\Return)))
            ;; (1) semantics against cl-ppcre
            (dolist (cell
                     (list
                      (list "dot refuses #\\Newline, not #\\Return" '(:greedy-repetition 1 nil :everything) (format nil "ab~aq~acd" cr nl) nil)
                      (list "dot under single-line" '(:greedy-repetition 1 nil :everything) (format nil "ab~acd" nl) '(:single-line-mode t))
                      (list "`$` before a final newline" '(:sequence "ab" :end-anchor) (format nil "ab~a" nl) nil)
                      (list "\\z is the end only" '(:sequence "ab" :modeless-end-anchor-no-newline) (format nil "ab~a" nl) nil)
                      (list "multiline `^` after a trailing newline" '(:sequence :start-anchor (:greedy-repetition 0 nil :everything) :end-anchor) (format nil "a~ab~a" nl nl) '(:multi-line-mode t))
                      (list "\\d is ASCII" '(:greedy-repetition 1 nil :digit-class) (format nil "x~a12" (code-char #x0661)) nil)
                      (list "\\w is ALPHANUMERICP or _" '(:greedy-repetition 1 nil :word-char-class) (format nil "~ae_1-z" (code-char #x00C9)) nil)
                      (list "\\s is five characters" '(:greedy-repetition 1 nil :whitespace-char-class) (format nil "a ~a~a~ab" (code-char 11) cr nl) nil)
                      (list "word boundaries" '(:sequence :word-boundary "ab" :word-boundary) "xab ab_ ab" nil)
                      (list "a non-word boundary" '(:sequence :non-word-boundary "b") "ab b" nil)
                      (list "a case-insensitive literal" '(:sequence "aB") "xAbAB" '(:case-insensitive-mode t))
                      (list "a case-insensitive class with a range" '(:greedy-repetition 1 nil (:char-class (:range #\a #\c) #\X)) "ZAbCxq" '(:case-insensitive-mode t))
                      (list "a case-insensitive inverted class" '(:greedy-repetition 1 nil (:inverted-char-class (:range #\a #\c))) "AbZzq" '(:case-insensitive-mode t))
                      (list "a mode leaks across :alternation" '(:alternation (:sequence :case-insensitive-p "x") "y") "Y" nil)
                      (list "a mode stays inside :group" '(:sequence (:group :case-insensitive-p "x") "y") "XY" nil)
                      (list "a mode stays inside :register" '(:sequence (:register :case-insensitive-p "x") "y") "XY" nil)
                      (list "(:flags …)" '(:sequence (:flags :case-insensitive-p) "ab") "AB" nil)
                      (list "lazy then greedy registers" '(:sequence (:register (:non-greedy-repetition 1 3 "a")) (:register (:greedy-repetition 0 nil "a"))) "aaaa" nil)
                      (list "an empty iteration moves on" '(:greedy-repetition 0 nil (:register (:greedy-repetition 0 nil "a"))) "aab" nil)
                      (list "leftmost-first alternation registers" '(:sequence (:register (:alternation "a" "ab")) (:register (:alternation "c" "bcd"))) "abcd" nil)))
              (destructuring-bind (label tree s modes) cell
                (let ((want (ppcre tree s modes)))
                  (dolist (backend '(:thompson :native))
                    (check (format nil "guard46 ~a [~(~s~)] = cl-ppcre" label backend)
                           want (ours tree s modes backend))))))
            (dolist (cell (list (list "a back-reference" '(:sequence (:register (:char-class #\a #\b)) (:back-reference 1)) "abba" nil)
                                (list "a back-reference under case-insensitive mode" '(:sequence (:register "a") (:back-reference 1)) "aA" '(:case-insensitive-mode t))))
              (destructuring-bind (label tree s modes) cell
                (check (format nil "guard46 ~a [:native] = cl-ppcre" label)
                       (ppcre tree s modes) (ours tree s modes :native)))))
          ;; (2) the refusal table
          (dolist (tree '((:positive-lookahead "a") (:negative-lookahead "a") (:positive-lookbehind "a")
                          (:negative-lookbehind "a") (:branch (:positive-lookahead "a") "a" "b")
                          (:standalone "a") (:filter identity) (:regex "a+") (:property "Letter")
                          (:inverted-property "Letter") (:char-class (:property "Letter"))
                          :a-parse-tree-synonym (:back-reference 2) (:named-register "year" "a")
                          (:char-class)))
            (check (format nil "guard46 ~s is refused" tree)
                   :refused
                   (handler-case (progn (funcall (fn "COMPILE-SEXP-REGEX") tree) :accepted)
                     (error (c) (if (typep c (funcall sym "SEXP-REGEX-REFUSED")) :refused (list :other-error c))))))
          ;; (3) names: symbols, and a shared name is one capture
          (let ((m (funcall (fn "XPATH-REGEX-SCAN")
                            (funcall (fn "COMPILE-SEXP-REGEX")
                                     '(:sequence (:named-register year (:greedy-repetition 4 4 :digit-class))
                                       "-" (:named-register month (:greedy-repetition 2 2 :digit-class))))
                            "on 2026-09")))
            (check "guard46 captures read by symbol name"
                   '((3 . 7) (8 . 10))
                   (list (funcall (fn "MATCH-CAPTURE") m 'year) (funcall (fn "MATCH-CAPTURE") m 'month))))
          (let ((m (funcall (fn "XPATH-REGEX-SCAN")
                            (funcall (fn "COMPILE-SEXP-REGEX")
                                     '(:alternation (:named-register n "a") (:named-register n "b")))
                            "b")))
            (check "guard46 a shared name is one capture (N3), the participating group's extent"
                   '((0 . 1) (0 . 1))
                   (list (funcall (fn "MATCH-CAPTURE") m 'n)
                         (svref (funcall (fn "MATCH-RESULT-GROUPS") m) 1))))
          ;; (4) context anchors stay off the DFA, the stepper and the lexer door
          (let ((anchored (funcall (fn "COMPILE-SEXP-REGEX") '(:sequence :modeless-start-anchor "ab" :end-anchor))))
            (dolist (dfa '(t nil))
              (progv (list (funcall sym "*DFA-ENABLED*")) (list dfa)
                (check (format nil "guard46 an anchored `$`-before-newline match-p [dfa ~a]" dfa)
                       '(t t nil)
                       (mapcar (lambda (s) (and (funcall (fn "XPATH-REGEX-MATCH-P") anchored s) t))
                               (list "ab" (format nil "ab~%") (format nil "ab~%~%"))))))
            (check "guard46 a context anchor refuses a stepper and the lexer door"
                   '(:refused :refused)
                   (list (handler-case (progn (funcall (fn "MAKE-REGEX-STEPPER") anchored) :accepted)
                           (error () :refused))
                         (handler-case (progn (funcall (fn "LEX-TOKEN") anchored "ab") :accepted)
                           (error () :refused)))))))))

(defun test-guard-capture-macros ()
  "Guard 47 (regex-engine C6). WITH-CAPTURES, DO-CAPTURES and LEX-CASE bind
   by NAME. (1) Values, on a literal pattern (resolved at expansion) and on
   the same pattern held in a variable (resolved at the first call), which
   must agree. (2) N5 — AST-NAME-MANDATORY-P's twelve cells, among them the
   shared-name alternation (T) and a name on one branch (NIL), and the
   declarations it drives: STRING for a mandatory capture, (OR NULL CONS)
   for an optional extent, none for a converted one. (3) P-N4 — thirty
   misnamed bindings (ten misspelt, ten names the pattern lacks, five
   optional captures claimed :REQUIRED, five bindings that are no variable
   name): every one refused WHEN THE MACRO EXPANDS, the pattern's names in
   the message wherever a name was the fault, and every one refused on the
   non-literal path before a body runs. (4) Hygiene: a binding may share its
   name with the variable the string comes from."
  (let* ((re (find-package "HEDDLE"))
         (sym (lambda (name) (and re (find-symbol name re)))))
    (if (or (null re) (null (funcall sym "WITH-CAPTURES")))
        (check "guard47 capture macros present" t t)
        (let ((wc (funcall sym "WITH-CAPTURES"))
              (dc (funcall sym "DO-CAPTURES"))
              (lc (funcall sym "LEX-CASE"))
              (err (funcall sym "CAPTURE-BINDING-ERROR"))
              (date ''(:sequence (:named-register year (:greedy-repetition 4 4 :digit-class)) "-"
                       (:named-register month (:greedy-repetition 2 2 :digit-class))
                       (:greedy-repetition 0 1 (:sequence "-" (:named-register day (:greedy-repetition 2 2 :digit-class)))))))
          (flet ((run (form)
                   (handler-case (let ((*error-output* (make-broadcast-stream)))
                                   (multiple-value-list (eval form)))
                     (error (e) (list :error (princ-to-string e))))))
            ;; (1) values, literal and non-literal
            (check "guard47 with-captures: conversion, substring, unset — literal pattern"
                   '((2026 "09" nil))
                   (run `(,wc ((year #'parse-integer) month day) (,date "on 2026-09 x") (list year month day))))
            (check "guard47 with-captures: the same through a variable (first-call resolution), twice"
                   '(((2026 "09" nil) (2026 "09" nil)))
                   (run `(let ((p ,date))
                           (loop repeat 2 collect (,wc ((year #'parse-integer) month day) (p "on 2026-09 x")
                                                   (list year month day))))))
            (check "guard47 one binding site, two patterns placing the name in different groups"
                   '(("b" "a"))
                   (run `(loop for p in (list '(:sequence (:register "a") (:named-register x "b"))
                                              '(:sequence (:named-register x "a") (:register "b")))
                               collect (,wc (x) (p "ab") x))))
            (check "guard47 with-captures: :extent, and NIL without the body when nothing matches"
                   '(((8 . 10) nil))
                   (run `(list (,wc ((month :extent)) (,date "on 2026-09") month)
                               (,wc (month) (,date "no date") (error "the body ran")))))
            (check "guard47 do-captures over every match"
                   '((("a" . "1") ("bb" . "22")))
                   (run `(let ((acc '()))
                           (,dc ((k v) ('(:sequence (:named-register k (:greedy-repetition 1 nil :word-char-class)) "="
                                           (:named-register v (:greedy-repetition 1 nil :digit-class)))
                                        "a=1 bb=22")
                                 (nreverse acc))
                             (push (cons k v) acc)))))
            (check "guard47 lex-case: each tag's names against its own pattern, token end bound"
                   '(((:id "x" 1) (:num "12" "5" 5) :other (:id "y" 7)))
                   (run `(let ((out '()) (pos 0) (text "x12.5 y"))
                           (loop while (< pos (length text))
                                 do (,lc ('((:num . (:sequence (:named-register int (:greedy-repetition 1 nil :digit-class))
                                                     (:greedy-repetition 0 1 (:sequence #\. (:named-register frac (:greedy-repetition 1 nil :digit-class))))))
                                            (:id . (:named-register name (:greedy-repetition 1 nil (:char-class (:range #\a #\z)))))
                                            (:ws . " "))
                                          text :start pos :token-end e)
                                      (:num (int frac) (push (list :num int frac e) out) (setf pos e))
                                      (:id (name) (push (list :id name e) out) (setf pos e))
                                      (otherwise (push :other out) (setf pos (if e (max e (1+ pos)) (1+ pos))))))
                           (nreverse out))))
            ;; (2) N5 and the declarations it drives
            (dolist (row '(((:named-register n "a") n t)
                           ((:alternation (:named-register n "a") (:named-register n "b")) n t)
                           ((:alternation (:named-register n "a") "b") n nil)
                           ((:greedy-repetition 0 1 (:named-register n "a")) n nil)
                           ((:greedy-repetition 1 nil (:named-register n "a")) n t)
                           ((:greedy-repetition 0 nil (:named-register n "a")) n nil)
                           ((:sequence "x" (:named-register n "a")) n t)
                           ((:sequence (:alternation "x" "y") (:named-register n "a")) n t)
                           ((:named-register m (:named-register n "a")) n t)
                           ((:named-register n (:named-register m (:greedy-repetition 0 1 "a"))) m t)
                           ((:alternation (:sequence (:named-register n "a") "b") (:named-register n "c")) n t)
                           ((:greedy-repetition 2 3 (:alternation (:named-register n "a") "b")) n nil)))
              (destructuring-bind (tree name expected) row
                (check (format nil "guard47 N5 ~s mandatory in ~s" name tree)
                       expected
                       (and (funcall (symbol-function (funcall sym "AST-NAME-MANDATORY-P"))
                                     (funcall (symbol-function (funcall sym "PARSE-SEXP-REGEX")) tree)
                                     name)
                            t))))
            (check "guard47 declarations follow N5: STRING mandatory, (OR NULL CONS) optional extent, none converted"
                   '((type string year) (type (or null cons) day))
                   (let ((acc '()))
                     (labels ((walk (x)
                                (when (consp x)
                                  (when (eq (car x) 'declare) (setf acc (append acc (rest x))))
                                  (mapc #'walk (remove-if-not #'consp x)))))
                       (walk (macroexpand-1 `(,wc (year (day :extent) (month #'identity)) (,date "x") t))))
                     acc))
            ;; (3) P-N4: thirty misnamed bindings
            (let ((mutants (append (mapcar (lambda (n) (list :misspelt n)) '(yeer mnth dya years months yr mon days date2 yaer))
                                   (mapcar (lambda (n) (list :absent n)) '(hour minute second zone week era tz ms quarter weekday))
                                   (mapcar (lambda (n) (list :required n))
                                           '((day :required) (day #'parse-integer :required) (day :extent :required)
                                             (day :required :extent) (day :required #'identity)))
                                   (mapcar (lambda (n) (list :not-a-variable n)) '(:year t nil pi (most-positive-fixnum)))))
                  (at-expansion 0) (names-shown 0) (name-faults 0) (never-ran 0))
              (dolist (mutant mutants)
                (destructuring-bind (kind binding) mutant
                  (unless (eq kind :not-a-variable) (incf name-faults))
                  (handler-case (macroexpand-1 `(,wc (,binding) (,date "2026-09") t))
                    (error (c)
                      (when (typep c err)
                        (incf at-expansion)
                        ;; the NAMES slot, not the printed text: the symbols print
                        ;; package-qualified from another *PACKAGE* (the first cut
                        ;; searched for "(YEAR MONTH DAY)" and counted 0)
                        (when (and (not (eq kind :not-a-variable))
                                   (equal (funcall (symbol-function (funcall sym "CAPTURE-BINDING-ERROR-NAMES")) c)
                                          '(year month day))
                                   (search "the pattern's names are" (princ-to-string c)))
                          (incf names-shown)))))
                  ;; REFUSED, not merely not run: a crash would also skip the
                  ;; body. The condition itself, or — a binding that is no
                  ;; variable name is still refused at expansion there — SBCL's
                  ;; macroexpansion wrapper naming the macro.
                  (let ((ran nil))
                    (handler-case (let ((*error-output* (make-broadcast-stream)))
                                    (eval `(let ((p ,date)) (,wc (,binding) (p "2026-09") (setf ran t)))))
                      (error (c)
                        (when (or (typep c err)
                                  (and (typep c 'program-error)
                                       (search "WITH-CAPTURES" (princ-to-string c))))
                          (incf never-ran))))
                    (when ran (decf never-ran)))))
              (check "guard47 P-N4: 30 misnamed bindings refused at expansion" 30 at-expansion)
              (check "guard47 P-N4: every name fault's message lists the pattern's names" name-faults names-shown)
              (check "guard47 P-N4: the non-literal path refuses all 30 before a body runs" 30 never-ran))
            (check "guard47 lex-case refuses a clause for a tag the machine lacks, at expansion"
                   :refused
                   (handler-case (progn (macroexpand-1 `(,lc ('((:num . (:named-register int (:greedy-repetition 1 nil :digit-class)))) "1")
                                                           (:nope (int) int)))
                                        :expanded)
                     (error (c) (if (typep c err) :refused (list :other c)))))
            ;; (4) hygiene
            (check "guard47 a binding may share its name with the string's variable"
                   '("2026")
                   (run `(let ((year "2026-09")) (,wc (year) (,date year) year)))))))))

(defun test-guard-date-capture-reader ()
  "Guard 48 (regex-engine C7). The xs:date capture-to-slot pilot,
   %DATE-FROM-BYTES: one statement of XSD's dateLexicalRep whose capture
   names are DT::XPATH-DATE's slot names. P-N6 judged it 2.8-3.1x slower than
   BYTES->ATOMIC, so by the pre-registered rule it is NOT on the fast path;
   it stays as the second statement of the grammar, held to DT:PARSE-DATE
   here. (1) Edge cells — every fragment boundary, the calendar (leap years,
   day 29-31), timezone bounds (+14:00, +14:01, +13:59, minute 60), year
   width and leading zeros, sign, trailing and leading garbage. (2) A seeded
   sweep of 5,000 damaged date-shaped strings. (3) WITH-RANGE-CAPTURES:
   :SLOTS-OF refuses a name set that is not the class's slots, at expansion;
   and byte extents are BYTES over a non-ASCII range."
  (let* ((td (find-package "CL-XML-VOCABULARIES/XPATH-STREAM"))
         (dt (find-package "CL-XML-VOCABULARIES/DATETIME"))
         (re (find-package "HEDDLE"))
         (reader (and td (find-symbol "%DATE-FROM-BYTES" td))))
    (if (or (null reader) (not (fboundp reader)) (null dt) (null re))
        (check "guard48 date capture reader present" t t)
        (flet ((both (s)
                 (let ((bytes (sb-ext:string-to-octets s :external-format :utf-8)))
                   (list (handler-case (funcall (symbol-function (find-symbol "PARSE-DATE" dt)) s)
                           (error () nil))
                         (handler-case (funcall reader bytes 0 (length bytes))
                           (error (e) (list :error (princ-to-string e))))))))
          ;; (1) edges
          (let ((bad '()))
            (dolist (s '("2026-09-15" "0000-01-01" "-0001-12-31" "12345-06-07" "01999-01-01" "999-01-01"
                         "2000-02-29" "1900-02-29" "2004-02-29" "2100-02-29" "2026-04-31" "2026-01-31"
                         "2026-00-10" "2026-13-10" "2026-12-00" "2026-12-32" "2026-1-10" "2026-01-1"
                         "2026-09-15Z" "2026-09-15z" "2026-09-15+14:00" "2026-09-15-14:00" "2026-09-15+14:01"
                         "2026-09-15+13:59" "2026-09-15+10:60" "2026-09-15+05:30" "2026-09-15-00:00"
                         "2026-09-15+5:30" "2026-09-15+0530" "2026-09-15 " " 2026-09-15" "+2026-09-15"
                         "2026/09/15" "2026-09-15T00:00:00" "" "-" "2026-09-15Z+01:00"))
              (destructuring-bind (oracle got) (both s)
                (unless (equalp oracle got) (push (list s oracle got) bad))))
            (check "guard48 %date-from-bytes = dt:parse-date on 37 edge strings" '() bad))
          ;; (2) a seeded sweep
          (let ((state (sb-ext:seed-random-state 71)) (bad 0) (valid 0) (first-bad nil))
            (flet ((r (k) (random k state)))
              (flet ((digits (n) (coerce (loop repeat n collect (code-char (+ 48 (r 10)))) 'string)))
                (dotimes (i 5000)
                  (let* ((s (format nil "~a~a~a~a~a~a"
                                    (case (r 6) (0 (format nil "-~a" (digits 4))) (1 (digits (+ 4 (r 3))))
                                      (2 (format nil "0~a" (digits (+ 3 (r 2))))) (t (format nil "~d" (+ 1583 (r 1000)))))
                                    (if (zerop (r 12)) "/" "-")
                                    (case (r 5) (0 (digits 2)) (t (format nil "~2,'0d" (1+ (r 12)))))
                                    "-"
                                    (case (r 6) (0 (digits 2)) (1 "29") (2 "31") (3 "30") (t (format nil "~2,'0d" (1+ (r 28)))))
                                    (case (r 8) ((0 1 2) "") (3 "Z")
                                      (4 (format nil "~a~2,'0d:~2,'0d" (if (zerop (r 2)) "+" "-") (r 16) (nth (r 4) '(0 30 59 60))))
                                      (t (format nil "~a~2,'0d:~2,'0d" (if (zerop (r 2)) "+" "-") (r 14) (r 60))))))
                         (pair (both s)))
                    (when (first pair) (incf valid))
                    (unless (equalp (first pair) (second pair))
                      (incf bad)
                      (unless first-bad (setf first-bad (list s pair))))))))
            (check (format nil "guard48 %date-from-bytes = dt:parse-date on 5,000 seeded strings (~d valid)~@[ ~s~]"
                           valid first-bad)
                   0 bad))
          ;; (3) with-range-captures' own claims
          (let ((wrc (find-symbol "WITH-RANGE-CAPTURES" re)))
            (check "guard48 :slots-of refuses names that are not the class's slots, at expansion"
                   :refused
                   (handler-case
                       (progn (macroexpand-1
                               `(,wrc (year) ('(:named-register year "1") buf 0 1
                                              :slots-of ,(find-symbol "XPATH-DATE" dt))
                                  year))
                              :expanded)
                     (error (c) (if (typep c (find-symbol "CAPTURE-BINDING-ERROR" re)) :refused (list :other c)))))
            (check "guard48 with-range-captures binds BYTE extents over a non-ASCII range"
                   '((3 . 6))
                   (handler-case
                       (let ((*error-output* (make-broadcast-stream)))
                         (multiple-value-list
                          (eval `(let ((buf (sb-ext:string-to-octets ,(format nil "é~a~a" #\x "é1") :external-format :utf-8)))
                                   (,wrc ((w :required)) ('(:sequence (:greedy-repetition 0 nil (:char-class #\x (:range #\a #\z) (:range ,(code-char #xE0) ,(code-char #xFF))))
                                                         (:named-register w (:sequence ,(code-char #xE9) :digit-class)))
                                                         buf 0 (length buf))
                                     w)))))
                     (error (e) (list :error (princ-to-string e))))))))))

(defun %system-closure (name)
  "Every system NAME depends on, transitively, by lowercase name."
  (let ((seen '()))
    (labels ((walk (n)
               (let ((key (string-downcase (if (consp n) (second n) (string n)))))
                 (unless (member key seen :test #'string=)
                   (push key seen)
                   (let ((system (asdf:find-system key nil)))
                     (when system (mapc #'walk (asdf:system-depends-on system))))))))
      (walk name))
    (remove (string-downcase name) seen :test #'string=)))

(defun %cold-sbcl (forms &key (limit 300) cold)
  "Run FORMS in a fresh SBCL — THIS image's runtime, loading the user's
   init as every cold run does — killed after LIMIT seconds; the combined
   output as a string, ending with one `COLD-SBCL-STATUS' line naming the
   exit code or the kill.

   Until 2026-10-08 the child ran under `/usr/bin/env timeout 300 sbcl':
   `timeout' is GNU coreutils, present on a Homebrew Mac and absent from a
   stock one, where env exited 127 before any SBCL started — guard49's
   three cold checks then read `got: NIL' on the x86-64 Intel Mac Mac's baseline with
   nothing saying a child never ran. The limit is now this image's own
   (RUN-PROGRAM :WAIT NIL and a deadline), and the output goes through a
   FILE so nothing has to serve events while the child runs.

   The child compiles into a scratch FASL translation of its own, never
   into this image's cache (decision of 2026-11-09, internal record of 2026-11-14: the gate's one owner,
   CL-XML-VOCABULARIES/VERIFY:CALL-WITH-CHILD-FASL-SCRATCH); COLD names the
   source directories it is to compile cold, as that owner takes them."
  (unless (find-package "CL-XML-VOCABULARIES/VERIFY")
    (let ((*standard-output* (make-broadcast-stream)))
      (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/verify-everything.lisp"))))
  (uiop:with-temporary-file (:pathname log :type "log")
    (uiop:symbol-call
     "CL-XML-VOCABULARIES/VERIFY" "CALL-WITH-CHILD-FASL-SCRATCH"
     (lambda (environment scratch)
       (declare (ignore scratch))
       (let* ((process (handler-case
                           (sb-ext:run-program sb-ext:*runtime-pathname*
                                               (cons "--non-interactive"
                                                     (loop for f in forms append (list "--eval" f)))
                                               :output log :if-output-exists :supersede
                                               :error :output :wait nil :environment environment)
                         ;; A child that cannot START is a status, not a crash
                         ;; of the guard that asked for it.
                         (error (c)
                           (return-from %cold-sbcl
                             (format nil "COLD-SBCL-STATUS could not start ~a: ~a~%"
                                     sb-ext:*runtime-pathname* c)))))
              (deadline (+ (get-internal-real-time)
                           (* limit internal-time-units-per-second)))
              (killed nil))
         (loop while (and (sb-ext:process-alive-p process)
                          (< (get-internal-real-time) deadline))
               do (sleep 0.2))
         (when (sb-ext:process-alive-p process)
           (setf killed t)
           (sb-ext:process-kill process 9))
         (sb-ext:process-wait process)
         (format nil "~a~&COLD-SBCL-STATUS ~:[exit ~a~;killed after ~*~a s~]~%"
                 (uiop:read-file-string log)
                 killed (sb-ext:process-exit-code process) limit)))
     :cold cold)))

(defun %cold-marker (output marker)
  "The rest of OUTPUT's line after MARKER, trimmed — or, when the child
   printed no such line, a string saying so with the child's status and the
   start of its output, so a failed check names WHY instead of `NIL'."
  (let ((at (search marker output)))
    (if at
        (string-trim " " (subseq output (+ at (length marker))
                                 (position #\Newline output :start at)))
        (let ((status (search "COLD-SBCL-STATUS " output)))
          (format nil "no ~a line; ~a; output began: ~s"
                  (string-trim " " marker)
                  (if status
                      (subseq output status (position #\Newline output :start status))
                      "no status line")
                  (subseq output 0 (min 200 (length output))))))))

(defun test-guard-regex-load-graph ()
  "Guard 49 (regex-engine D′). The regex engine is four systems and an
   umbrella, and each claims what it does NOT need. (1) The ASDF closures:
   regex-core depends on nothing at all; regex-xpath reaches cl-ppcre ONLY
   through cl-unicode (cl-unicode/base depends on cl-ppcre — found by this
   guard's first run, 2026-09-15), never directly; and nothing the umbrella
   loads reaches cl-pcre2, whose adapter was removed 2026-09-24.
   (2) A COLD image loads regex-core alone: no CL-PPCRE, CL-PCRE2 or
   CL-UNICODE package exists afterwards, the compile reports no undefined
   function, and the core works — an s-expression pattern compiles, scans,
   lexes and binds by name. (3) A cold image loading the umbrella has no
   CL-PCRE2 package, its :auto fallback is :NATIVE, and compiling on :pcre2
   is REFUSED (there is no such backend)."
  ;; (1) the closures, read from ASDF
  (flet ((closure (name) (%system-closure name)))
    (check "guard49 regex-core depends on no system at all"
           '() (closure "heddle"))
    (let ((unicode (cons "cl-unicode" (closure "cl-unicode"))))
      (flet ((beyond-unicode (name)
               (set-difference (closure name) unicode :test #'string=)))
        (check "guard49 regex-xpath reaches no regex library except cl-unicode's own cl-ppcre"
               '()
               (intersection '("cl-ppcre" "cl-ppcre-unicode" "cl-pcre2")
                             (beyond-unicode "heddle/xpath") :test #'string=))
        (check "guard49 nothing the regex umbrella loads reaches cl-pcre2"
               nil
               (and (member "cl-pcre2" (closure "cl-xml-vocabularies/regex") :test #'string=) t))
        (check "guard49 nothing the engine (/impl) loads reaches cl-pcre2"
               nil
               (and (member "cl-pcre2" (closure "cl-xml-vocabularies/impl") :test #'string=) t)))))
  ;; (2) the core, alone, cold
  (let ((output (%cold-sbcl
                 ;; :FORCE T — the check below reads the COMPILER's warnings, and
                 ;; a subprocess finding current FASLs compiles nothing and warns
                 ;; nothing: the first cut passed a core that called the dialect's
                 ;; parser, because the gate image had already compiled it.
                 ;; INTO A SCRATCH CACHE of its own (internal record of 2026-11-13, decision of 2026-11-12):
                 ;; a child that shared the gate image's FASL cache rewrote,
                 ;; by this forced recompile, the FASLs the image had loaded
                 ;; heddle from, so the gate's next load reaching heddle
                 ;; reloaded it and recompiled and reloaded its 18 dependents.
                 ;; Every child's scratch is %COLD-SBCL's now (decision of 2026-11-09,
                 ;; internal record of 2026-11-14); :COLD keeps heddle's FASLs out of it, so the
                 ;; compile is cold as well as forced
                 (list "(asdf:load-system \"heddle\" :force t)"
                       "(format t \"~&GUARD49-PACKAGES ~s~%\" (remove nil (mapcar #'find-package '(\"CL-PPCRE\" \"CL-PCRE2\" \"CL-UNICODE\"))))"
                       "(let* ((re (find-package \"HEDDLE\")) (c (funcall (find-symbol \"COMPILE-SEXP-REGEX\" re) '(:sequence (:named-register cl-user::y (:greedy-repetition 4 4 :digit-class)) \"-\" (:named-register cl-user::m (:greedy-repetition 2 2 :digit-class))))) (m (funcall (find-symbol \"XPATH-REGEX-SCAN\" re) c \"on 2026-09\"))) (format t \"~&GUARD49-WORKS ~s~%\" (list (funcall (find-symbol \"MATCH-CAPTURE\" re) m 'cl-user::y) (multiple-value-list (funcall (find-symbol \"LEX-TOKEN\" re) c \"2026-09x\" :captures nil)) (eval `(,(find-symbol \"WITH-CAPTURES\" re) (cl-user::m) ('(:named-register cl-user::m \"ab\") \"xab\") cl-user::m)))))")
                 :cold (list (asdf:system-source-directory "heddle")))))
    (check "guard49 a cold image loading regex-core alone has no regex library package"
           "NIL"
           (%cold-marker output "GUARD49-PACKAGES "))
    (check "guard49 regex-core compiles with no undefined function"
           nil (and (search "Undefined function" output :test #'char-equal) t))
    (check "guard49 regex-core alone compiles, scans, lexes and binds by name"
           "((3 . 7) (T 7 NIL) \"ab\")"
           (%cold-marker output "GUARD49-WORKS ")))
  ;; (3) the umbrella, cold: no PCRE2 anywhere, fallback :native, :pcre2 refused
  (let ((output (%cold-sbcl
                 (list "(asdf:load-system \"cl-xml-vocabularies/regex\")"
                       "(let ((re (find-package \"HEDDLE\"))) (format t \"~&GUARD49-ABSENT ~s ~s ~s~%\" (and (find-package \"CL-PCRE2\") t) (symbol-value (find-symbol \"*AUTO-FALLBACK-BACKEND*\" re)) (handler-case (type-of (funcall (find-symbol \"COMPILE-XPATH-REGEX-WITH-BACKEND\" re) :pcre2 \"(a)(b)\")) (error () :refused))))"))))
    (check "guard49 the umbrella, cold: no CL-PCRE2 package, :auto falls back to :native, :pcre2 refuses"
           "NIL :NATIVE :REFUSED"
           (%cold-marker output "GUARD49-ABSENT "))))

(defun test-guard-xpath-lexer-port ()
  "Guard 50 (regex-engine C8). The XPath deflexer on heddle's lexer door.
   (a) Token streams (name value start end synthetic) PINNED from the
   cl-ppcre lexer at 1effff3 (scratch c8-pin, 2026-09-15) over every rule
   and mechanism — punctuation, both variable forms, the three EQName
   forms, names (`١` U+0661 is a NAME: XML [4] reaches #x37F-#x1FFF, so
   the number rules must say `[0-9]`, never the dialect's Unicode `\\d`),
   doubled quotes, every numeric spelling, every operator, `*` after each
   kind of neighbour, comments with and without a leading space, nesting,
   XML S, two lexical failures, an unterminated comment, and the
   near-misses of the Q forms. Three cells differ from the pin BY DESIGN:
   `.5` is now the number 1/2 (XPath A.2.1 `\".\" Digits`; the old action
   raised a non-XPST0003 error), a form feed is refused (not XML S), and
   `1.5.3` lexes through.
   (b) A seeded differential: the retired fused cl-ppcre scanner over
   *XPATH2-LEXER-RULES* — first alternative in declaration order — against
   the heddle machine over the same strings — longest, then declaration
   order — at every token position of the pinned expressions and 3,000
   generated token soups. The port's claim is that the two contracts
   coincide on this rule set.
   (c) The known-bad control: `|` declared before `||` makes them part,
   so the differential can see.
   (d) The dependency: xpath-syntax names regex-xpath and not cl-ppcre."
  (let* ((p (find-package "CL-XML-VOCABULARIES/PARSER"))
         (re (find-package "HEDDLE"))
         (sym (lambda (name) (and p (find-symbol name p)))))
    (if (or (null p) (null re) (null (funcall sym "*XPATH2-LEXER-RULES*")))
        (check "guard50 heddle-backed xpath lexer present" t t)
        (labels ((fn (name) (symbol-function (funcall sym name)))
                 (norm (v)
                   (typecase v
                     (symbol (let ((*package* (find-package "KEYWORD"))) (prin1-to-string v)))
                     ((or string number cons) v)
                     (t (prin1-to-string v))))
                 (stream-of (expr)
                   (multiple-value-bind (toks failure) (funcall (fn "XPATH-TOKENS") expr)
                     (list (map 'list (lambda (tok)
                                        (list (funcall (fn "TOK-NAME") tok)
                                              (norm (funcall (fn "TOK-VALUE") tok))
                                              (funcall (fn "TOK-START") tok)
                                              (funcall (fn "TOK-END") tok)
                                              (funcall (fn "TOK-SYNTHETIC") tok)))
                                toks)
                           (and failure (let ((s (princ-to-string failure)))
                                          ;; 40: up to the offending text, which
                                          ;; one cell spells with a form feed.
                                          (subseq s 0 (min 40 (length s))))))))
                 (skip-blank (text pos)
                   (let ((len (length text)))
                     (loop
                       (loop while (and (< pos len) (member (char text pos) '(#\Space #\Tab #\Newline #\Return)))
                             do (incf pos))
                       (if (and (< (1+ pos) len) (char= (char text pos) #\() (char= (char text (1+ pos)) #\:))
                           (setf pos (handler-case (funcall (fn "SKIP-COMMENT") text pos)
                                       (error () (return len))))
                           (return pos)))))
                 (differential (rules texts)
                   ;; (values tokens disagreements first-example)
                   (let* ((fused (cl-ppcre:create-scanner (format nil "^(?:~{(~A)~^|~})" rules)))
                          (machine (funcall (fn "LEXER-MACHINE") rules))
                          (lex (symbol-function (find-symbol "LEX-TOKEN" re)))
                          (tokens 0) (bad 0) (example nil))
                     (dolist (text texts)
                       (let ((pos 0) (len (length text)))
                         (loop
                           (setf pos (skip-blank text pos))
                           (when (>= pos len) (return))
                           (multiple-value-bind (ms me rs) (cl-ppcre:scan fused text :start pos)
                             (declare (ignore ms))
                             (let ((first-rule (and me (position-if #'identity rs))))
                               (multiple-value-bind (tag end) (funcall lex machine text :start pos :captures nil)
                                 (incf tokens)
                                 (unless (and (eql first-rule tag) (eql me end))
                                   (incf bad)
                                   (unless example
                                     (setf example (list (subseq text pos (min len (+ pos 16)))
                                                         :ppcre (list first-rule me) :heddle (list tag end)))))
                                 (let ((next (or end me)))
                                   (setf pos (if (and next (> next pos)) next (1+ pos))))))))))
                     (values tokens bad example))))
          ;; (a) the pinned streams
          (let ((v (lambda (s) s)))
            (dolist (row
                     (list
                      (list "( ) [ ] { } .. @ , ? # := :: :"
                            '((:lparen ":LPAREN" 0 1 nil) (:rparen ":RPAREN" 2 3 nil) (:lbracket ":LBRACKET" 4 5 nil)
                              (:rbracket ":RBRACKET" 6 7 nil) (:lbrace ":LBRACE" 8 9 nil) (:rbrace ":RBRACE" 10 11 nil)
                              (:two-dots ":TWO-DOTS" 12 14 nil) (:at ":AT" 15 16 nil) (:comma ":COMMA" 17 18 nil)
                              (:question ":QUESTION" 19 20 nil) (:hash ":HASH" 21 22 nil) (:assign ":ASSIGN" 23 25 nil)
                              (:colons "COMMON-LISP:NIL" 26 28 nil) (:colon "COMMON-LISP:NIL" 29 30 nil))
                            nil)
                      (list "$Q{ urn:x }a $p:b $c"
                            (list (list :variable (funcall v "|urn:x|::|a|") 0 12 nil) '(:variable "p:b" 13 17 nil)
                                  (list :variable (funcall v "|com.afluentlife.no-namespace|::|c|") 18 20 nil))
                            nil)
                      (list "Q{ urn:x }* Q{urn:y}local élan ns:élan _a-b.c9"
                            '((:uri-namespace "urn:x" 0 11 nil) (:uri-qualified-name ("urn:y" . "local") 12 25 nil)
                              (:ncname "élan" 26 30 nil) (:qname ("ns" . "élan") 31 38 nil) (:ncname "_a-b.c9" 39 46 nil))
                            nil)
                      (list "\"a\"\"b\" 'It''s' '' \"\""
                            '((:literal "a\"b" 0 6 nil) (:literal "It's" 7 14 nil) (:literal "" 15 17 nil) (:literal "" 18 20 nil))
                            nil)
                      (list "1.5e3 .5E-2 1.e5 42 1.25 1. . .5 007"
                            '((:number 1500.0d0 0 5 nil) (:number 0.005d0 6 11 nil) (:number 100000.0d0 12 16 nil)
                              (:number 42 17 19 nil) (:number 5/4 20 24 nil) (:number "#<xs:DECIMAL 1>" 25 27 nil)
                              (:dot "COMMON-LISP:NIL" 28 29 nil) (:number 1/2 30 32 nil) (:number 7 33 36 nil))
                            nil)
                      (list "// / || | => != ! << >> <= < >= > + - = *"
                            '((:// "COMMON-LISP:NIL" 0 2 nil) (:/ "COMMON-LISP:NIL" 3 4 nil) (:concat-op ":CONCAT-OP" 5 7 nil)
                              (:pipe ":PIPE" 8 9 nil) (:arrow ":ARROW" 10 12 nil) (:!= ":!=" 13 15 nil) (:bang ":BANG" 16 17 nil)
                              (:<< ":<<" 18 20 nil) (:>> ":>>" 21 23 nil) (:<= "COMMON-LISP:NIL" 24 26 nil) (:< "COMMON-LISP:NIL" 27 28 nil)
                              (:>= "COMMON-LISP:NIL" 29 31 nil) (:> "COMMON-LISP:NIL" 32 33 nil) (:+ ":+" 34 35 nil) (:- ":-" 36 37 nil)
                              (:= ":=" 38 39 nil) (:star ":STAR" 40 41 nil))
                            nil)
                      (list "a/* /* a * b (*) [*] $m?* xs:integer? * 2 a,* 1 to * div *"
                            (list '(:ncname "a" 0 1 nil) '(:/ "COMMON-LISP:NIL" 1 2 nil) '(:star ":STAR" 2 3 nil) '(:/ "COMMON-LISP:NIL" 4 5 nil)
                                  '(:star ":STAR" 5 6 nil) '(:ncname "a" 7 8 nil) '(:star-or-multiply ":STAR-OR-MULTIPLY" 9 10 nil)
                                  '(:ncname "b" 11 12 nil) '(:lparen ":LPAREN" 13 14 nil) '(:star ":STAR" 14 15 nil) '(:rparen ":RPAREN" 15 16 nil)
                                  '(:lbracket ":LBRACKET" 17 18 nil) '(:star ":STAR" 18 19 nil) '(:rbracket ":RBRACKET" 19 20 nil)
                                  (list :variable (funcall v "|com.afluentlife.no-namespace|::|m|") 21 23 nil)
                                  '(:question ":QUESTION" 23 24 nil) '(:star-or-multiply ":STAR-OR-MULTIPLY" 24 25 nil)
                                  '(:qname ("xs" . "integer") 26 36 nil)
                                  '(:question ":QUESTION" 36 37 nil) '(:star-or-multiply ":STAR-OR-MULTIPLY" 38 39 nil) '(:number 2 40 41 nil)
                                  '(:ncname "a" 42 43 nil) '(:comma ":COMMA" 43 44 nil) '(:star ":STAR" 44 45 nil) '(:number 1 46 47 nil)
                                  '(:ncname "to" 48 50 nil) '(:star-or-multiply ":STAR-OR-MULTIPLY" 51 52 nil) '(:ncname "div" 53 56 nil)
                                  '(:star-or-multiply ":STAR-OR-MULTIPLY" 57 58 nil))
                            nil)
                      (list "(: c :) 1" '((:comment "(: c :)" 0 7 nil) (:number 1 8 9 nil)) nil)
                      (list " (: c :) 1" '((:comment "(: c :)" 1 8 nil) (:number 1 9 10 nil)) nil)
                      (list "a (: outer (: inner :) still :) b"
                            '((:ncname "a" 0 1 nil) (:comment "(: outer (: inner :) still :)" 2 31 nil) (:ncname "b" 32 33 nil)) nil)
                      (list (format nil "a~Cb~Cc~C~Cd" #\Tab #\Newline #\Return #\Space)
                            '((:ncname "a" 0 1 nil) (:ncname "b" 2 3 nil) (:ncname "c" 4 5 nil) (:ncname "d" 7 8 nil)) nil)
                      (list (format nil "a~Cb" #\Page) '((:ncname "a" 0 1 nil)) "[XPST0003] lexer failed at position 1 in")
                      (list "١" '((:ncname "١" 0 1 nil)) nil)
                      ;; `١` alone cannot catch a `\d` in the number rules — the
                      ;; NCName rule is declared first at equal length. `1١` can:
                      ;; `\d+` would take both characters as one number, and
                      ;; lex clean. Since 2026-10-04 the number stops at `1'
                      ;; and is then REFUSED: `١' (U+0661) is an
                      ;; NCNameStartChar (XML 1.0 [4], #x37F-#x1FFF), so a
                      ;; literal running into it breaks XPath 3.1 A.2.2's
                      ;; terminal delimitation (SaxonJ-HE 13.0: `(1١)' is
                      ;; XPST0003). Still the `\d' witness — one number token
                      ;; would raise nothing.
                      (list "1١" nil "[XPST0003] a numeric literal must be sep")
                      (list "foo#3 map{'a':1} array{1,2} a[.=1] @x/..//y"
                            '((:ncname "foo" 0 3 nil) (:hash ":HASH" 3 4 nil) (:number 3 4 5 nil) (:ncname "map" 6 9 nil)
                              (:lbrace ":LBRACE" 9 10 nil) (:literal "a" 10 13 nil) (:colon "COMMON-LISP:NIL" 13 14 nil) (:number 1 14 15 nil)
                              (:rbrace ":RBRACE" 15 16 nil) (:ncname "array" 17 22 nil) (:lbrace ":LBRACE" 22 23 nil) (:number 1 23 24 nil)
                              (:comma ":COMMA" 24 25 nil) (:number 2 25 26 nil) (:rbrace ":RBRACE" 26 27 nil) (:ncname "a" 28 29 nil)
                              (:lbracket ":LBRACKET" 29 30 nil) (:dot "COMMON-LISP:NIL" 30 31 nil) (:= ":=" 31 32 nil) (:number 1 32 33 nil)
                              (:rbracket ":RBRACKET" 33 34 nil) (:at ":AT" 35 36 nil) (:ncname "x" 36 37 nil) (:/ "COMMON-LISP:NIL" 37 38 nil)
                              (:two-dots ":TWO-DOTS" 38 40 nil) (:// "COMMON-LISP:NIL" 40 42 nil) (:ncname "y" 42 43 nil))
                            nil)
                      (list "'abc" nil "[XPST0003] lexer failed at position 0 in")
                      (list "a`b" '((:ncname "a" 0 1 nil)) "[XPST0003] lexer failed at position 1 in")
                      (list "" nil nil)
                      (list "   " nil nil)
                      (list "1.5.3 1..2 a..b"
                            '((:number 3/2 0 3 nil) (:number 3/10 3 5 nil) (:number "#<xs:DECIMAL 1>" 6 8 nil) (:number 1/5 8 10 nil)
                              (:ncname "a..b" 11 15 nil))
                            nil)
                      (list "(: unterminated" nil "[XPST0003] unterminated comment at posit")
                      (list "$Q{urn:x}"
                            (list (list :variable (funcall v "|com.afluentlife.no-namespace|::Q") 0 2 nil) '(:lbrace ":LBRACE" 2 3 nil)
                                  '(:qname ("urn" . "x") 3 8 nil) '(:rbrace ":RBRACE" 8 9 nil))
                            nil)
                      (list "Q{urn:x}"
                            '((:ncname "Q" 0 1 nil) (:lbrace ":LBRACE" 1 2 nil) (:qname ("urn" . "x") 2 7 nil) (:rbrace ":RBRACE" 7 8 nil))
                            nil)
                      (list "Q{u{v}x"
                            '((:ncname "Q" 0 1 nil) (:lbrace ":LBRACE" 1 2 nil) (:ncname "u" 2 3 nil) (:lbrace ":LBRACE" 3 4 nil)
                              (:ncname "v" 4 5 nil) (:rbrace ":RBRACE" 5 6 nil) (:ncname "x" 6 7 nil))
                            nil)))
              (destructuring-bind (expr tokens failure) row
                (check (format nil "guard50 tokens of ~s" (substitute #\space #\Newline expr))
                       (list tokens failure) (stream-of expr)))))
          ;; (b) the differential over the pinned expressions and a seeded soup
          (let* ((rules (symbol-value (funcall sym "*XPATH2-LEXER-RULES*")))
                 (state (sb-ext:seed-random-state 50))
                 (pieces #("(" ")" "[" "]" "{" "}" ".." "@" "," "?" "#" ":=" "::" ":" "$Q{u}x" "$Q{ urn:x }a" "$x" "$p:x"
                           "Q{u}*" "Q{u}x" "Q{u}" "Q" "a" "élan" "_a-b.c9" "١" "\"a\"\"b\"" "'It''s'" "''" "1.5e3" ".5E-2"
                           "1.e5" "42" "1.25" "1." "." ".5" "1e" "1.5e+" "//" "/" "||" "|" "=>" "!=" "!" "<<" ">>" "<=" "<"
                           ">=" ">" "+" "-" "=" "*" " " " " "	" "
" "(: c :)" "e" "E" "0" "9" "'" "\"" "$" "{" "}"))
                 (texts (loop repeat 3000
                              collect (with-output-to-string (s)
                                        (dotimes (i (1+ (random 12 state)))
                                          (write-string (svref pieces (random (length pieces) state)) s)
                                          (when (zerop (random 3 state)) (write-char #\Space s)))))))
            ;; 36 -> 37 (2026-09-28): the base lexer's prefixed-QName rule — a
            ;; QName is ADJACENT parts, so the lexer, which sees positions,
            ;; forms it (the fixup lexer's whitespace-blind merge removed)
            ;; 37 -> 39 on 2026-10-07: `NCName:*' and `*:NCName' moved from
            ;; the fixup lexer into these rules, so a wildcard is one
            ;; adjacent token (XPath 3.1 A.2.2; narrative qt3-frontier-2026-10)
            ;; 39 -> 41 on 2026-10-12 (mac-y Y4): `=!>' and `->', XPath
            ;; 4.0's mapping arrow and pipeline operator, each one token
            ;; 41 -> 44 on 2026-10-12 (mac-z Z2): XPath 4.0's QName literal,
            ;; `#' and an EQName with nothing between — one token in each of
            ;; the EQName's three spellings, declared before the bare `#'
            ;; 44 -> 48 on 2026-10-12 (mac-z Z3): XPath 4.0's hexadecimal
            ;; and binary integer literals, and `×' and `÷' (the decimal
            ;; rules' underscores changed three regexes, not the count)
            ;; 48 -> 49 on 2026-10-12 (mac-z Z4): a `$' no name follows, the
            ;; opening of XPath 4.0's destructuring let bindings
            ;; 49 -> 50 on 2026-10-13 (mac-t T6): XPath 4.0's string
            ;; template, one complex terminal from back-tick to back-tick
            ;; (PARSE::STRING-TEMPLATE-RX proposes its extent); no other
            ;; rule starts with a back-tick
            ;; 50 -> 51 on 2026-10-20 (day item 03): `=?>', XPath 4.0's
            ;; method call operator, one token, declared before `=>' and `='
            (check "guard50 51 rules" 51 (length rules))
            (multiple-value-bind (tokens bad example)
                (differential rules (append (list "( ) [ ] { } .. @ , ? # := :: :" "$Q{ urn:x }a $p:b $c"
                                                  "Q{ urn:x }* Q{urn:y}local élan ns:élan _a-b.c9"
                                                  "\"a\"\"b\" 'It''s' '' \"\"" "1.5e3 .5E-2 1.e5 42 1.25 1. . .5 007"
                                                  "// / || | => != ! << >> <= < >= > + - = *"
                                                  "a/* /* a * b (*) [*] $m?* xs:integer? * 2 a,* 1 to * div *"
                                                  "foo#3 map{'a':1} array{1,2} a[.=1] @x/..//y" "1.5.3 1..2 a..b"
                                                  "$m =?> f() $m=?>f() = ?> =? >")
                                            texts))
              (check "guard50 differential saw at least 12,000 tokens" t (>= tokens 12000))
              (check "guard50 first-in-declaration-order = longest-then-declaration-order" '(0 nil) (list bad example)))
            ;; (c) the known-bad control
            (let ((swapped (let ((r (copy-list rules)))
                             (rotatef (nth (position "\\|\\|" r :test #'string=) r)
                                      (nth (position "\\|" r :test #'string=) r))
                             r)))
              (multiple-value-bind (tokens bad) (differential swapped (list "a || b" "x||y"))
                (declare (ignore tokens))
                (check "guard50 control: `|` before `||` parts the two contracts" 2 bad))))
          ;; (d) the dependency
          (let ((deps (mapcar (lambda (d) (string-downcase (princ-to-string d)))
                              (asdf:system-depends-on (asdf:find-system "cl-xml-vocabularies/xpath-syntax")))))
            (check "guard50 xpath-syntax depends on regex-xpath, not cl-ppcre"
                   '(t nil)
                   (list (and (member "heddle/xpath" deps :test #'string=) t)
                         (and (member "cl-ppcre" deps :test #'string=) t))))))))

(defun %inert-sharp-dot (readtable)
  "A copy of READTABLE whose #. reads its form and does NOT evaluate it,
   so a source scan reads every file without running any of it."
  (let ((rt (copy-readtable readtable)))
    (set-dispatch-macro-character #\# #\.
      (lambda (stream char arg)
        (declare (ignore char arg))
        (read stream t nil t)
        :read-time-eval)
      rt)
    rt))

(defun %source-forms (path)
  "Top-level forms of PATH, read as the compiler reads them: *PACKAGE*
   follows IN-PACKAGE, and #. is read but not evaluated. Second value: T
   when reading stopped early."
  (let* ((text (with-open-file (in path :external-format :utf-8)
                 (let* ((buf (make-string (file-length in)))
                        (n (read-sequence buf in)))
                   (subseq buf 0 n))))
         (*package* (find-package "CL-USER"))
         (*readtable* (%inert-sharp-dot nil))
         (*read-eval* nil)
         (forms '()))
    (handler-case
        (with-input-from-string (in text)
          (loop for f = (read in nil in) until (eq f in)
                do (push f forms)
                   (when (and (consp f) (eq (car f) 'in-package))
                     (let ((p (find-package (second f))))
                       (if p
                           (setf *package* p)
                           (return-from %source-forms (values (nreverse forms) t)))))
                   ;; A file that switches readtable (rev-uri's #R, by
                   ;; NAMED-READTABLES:IN-READTABLE) is read in it, #.
                   ;; still inert; one this image cannot find is unread.
                   (when (and (consp f) (symbolp (car f))
                              (string= (symbol-name (car f)) "IN-READTABLE"))
                     (let* ((finder (find-symbol "FIND-READTABLE" "EDITOR-HINTS.NAMED-READTABLES"))
                            (rt (and finder (ignore-errors (funcall finder (second f))))))
                       (if rt
                           (setf *readtable* (%inert-sharp-dot rt))
                           (return-from %source-forms (values (nreverse forms) t)))))))
      (error () (return-from %source-forms (values (nreverse forms) t))))
    (values (nreverse forms) nil)))

(defun %earmuffed-binders (form)
  "The *EARMUFFED* symbols FORM binds with LET, LET* or
   MULTIPLE-VALUE-BIND, anywhere inside it. Symbols of a locked package
   (CL's own *PRINT-PRETTY* and the like) are special from the start and
   cannot be bound before their definition, so they are left out."
  (let ((acc '()))
    (labels ((earmuffed-p (s)
               (and (symbolp s) (not (keywordp s))
                    (let ((p (symbol-package s)))
                      (not (and p (sb-ext:package-locked-p p))))
                    (let ((n (symbol-name s)))
                      (and (> (length n) 2)
                           (char= (char n 0) #\*)
                           (char= (char n (1- (length n))) #\*)))))
             (note (s) (when (earmuffed-p s) (pushnew s acc)))
             (walk (x)
               (when (consp x)
                 (case (car x)
                   ((let let*)
                    (when (listp (second x))
                      (dolist (b (second x)) (note (if (consp b) (car b) b)))))
                   (multiple-value-bind
                    (when (listp (second x)) (mapc #'note (second x)))))
                 (loop for tail on x while (consp tail) do (walk (car tail))))))
      (walk form))
    acc))

(defun %load-ordered-sources (system)
  "SYSTEM's Lisp source files in the order a load compiles them: this
   project's systems it depends on first, then each module's children
   with every sibling dependency ahead of its dependent, a component whose
   :IF-FEATURE does not hold in this image left out, as a load leaves it
   (internal record of 2026-12-09: the layer's CCL backend in an SBCL image).

   Walked by hand, not planned. An ASDF plan of a LOADED system holds no
   actions, so a planned version of this scanned ZERO files and called
   the tree clean (2026-10-05, the first draft of this guard)."
  (let ((seen-systems '()) (seen (make-hash-table)) (files '()))
    (labels ((ours (name)
               (let ((n (string-downcase (if (consp name) (second name) (string name)))))
                 (and (>= (length n) 19) (string= "cl-xml-vocabularies" n :end2 19) n)))
             (component (c)
               ;; a component under an :IF-FEATURE that does not hold is not
               ;; loaded here (ASDF's own rule): src/host/ccl.lisp in SBCL
               (unless (or (gethash c seen)
                           (let ((f (asdf/component:component-if-feature c)))
                             (and f (not (uiop:featurep f)))))
                 (setf (gethash c seen) t)
                 (let ((parent (asdf:component-parent c)))
                   (when parent
                     (dolist (d (asdf:component-sideway-dependencies c))
                       (let ((dc (asdf:find-component parent (if (consp d) (car (last d)) d))))
                         (when dc (component dc))))))
                 (typecase c
                   (asdf:cl-source-file (push (asdf:component-pathname c) files))
                   (asdf:parent-component (mapc #'component (asdf:component-children c))))))
             (sys (name)
               (let ((n (ours name)))
                 (when (and n (not (member n seen-systems :test #'string=)))
                   (push n seen-systems)
                   (let ((s (asdf:find-system n nil)))
                     (when s
                       (mapc #'sys (asdf:system-depends-on s))
                       (component s)))))))
      (sys system))
    (nreverse files)))

(defun specials-bound-before-defined (systems)
  "(SYMBOL BINDER-FILE DEFINER-FILE) for each *EARMUFFED* symbol some form
   in SYSTEMS binds before the DEFVAR or DEFPARAMETER that proclaims it
   special, in load order. Values: those triples, the files whose reading
   stopped early, and how many files were scanned."
  (let ((cache (make-hash-table :test #'equal)) (found '()) (unread '()))
    (dolist (system systems)
      (let ((defined (make-hash-table)) (pending (make-hash-table)))
        (dolist (path (%load-ordered-sources system))
          (destructuring-bind (forms . partial)
              (or (gethash path cache)
                  (setf (gethash path cache)
                        (multiple-value-bind (fs p) (%source-forms path) (cons fs p))))
            (when partial (pushnew (namestring path) unread :test #'string=))
            (dolist (f forms)
              (dolist (s (%earmuffed-binders f))
                (unless (gethash s defined)
                  (pushnew path (gethash s pending) :test #'equal)))
              (when (and (consp f) (member (car f) '(defvar defparameter))
                         (symbolp (second f)))
                (let ((s (second f)))
                  (unless (gethash s defined)
                    (setf (gethash s defined) t)
                    (dolist (binder (gethash s pending))
                      (pushnew (list s (namestring binder) (namestring path))
                               found :test #'equal))))))))))
    (values found unread (hash-table-count cache))))

(defun test-guard-specials-defined-before-bound ()
  "Guard — no LET binds a *SPECIAL* before its DEFVAR has been read.

   A LET of *FOO* compiled before (DEFVAR *FOO*) is LEXICAL: callees
   reading the special never see it. SBCL says so once, as a style
   warning (\"using the lexical binding of the symbol ... not the dynamic
   binding\"), and only when that file is compiled in an image where the
   DEFVAR has not been loaded yet: a warm gate image loads cached FASLs
   with every DEFVAR already proclaimed, so catching the warning there
   would see nothing. This checks the invariant from source instead, in
   load order, in about a tenth of a second.

   Found 2026-10-05, both dead since written: *RESULT-IS-FRAGMENT*
   (test/xslt30-driver.lisp — the assert-message arm bound it ahead of
   its DEFVAR, so CHECK-ASSERT-XML never saw it true) and
   SPARQL::*FILTER-PASSES-DATASET* (EVAL-FILTER bound it ahead of its
   DEFVAR, so an embedded EXISTS on that path read a NIL dataset). The
   same shape had already hidden *INHERITED-STATIC-BINDINGS* in
   src/xslt/compiler.lisp.

   Falsify it by moving either DEFVAR back below its first binder: that
   pair goes red, by name."
  (format t "~%--- Guard: specials defined before they are bound ---~%")
  (let ((systems (remove-if-not
                  (lambda (name)
                    (and (>= (length name) 19)
                         (string= "cl-xml-vocabularies" name :end2 19)
                         (asdf:component-loaded-p name)))
                  (asdf:registered-systems))))
    (multiple-value-bind (found unread scanned)
        (specials-bound-before-defined systems)
      ;; A scan that reads nothing finds nothing: the planned first
      ;; draft scanned zero files and passed. 200 is well under the
      ;; test system's own 232.
      (check "specials guard scanned the loaded systems' sources"
             t (>= scanned 200))
      (check "specials guard read every file to the end"
             '() unread :test #'equal)
      (check "no *special* is bound before its DEFVAR/DEFPARAMETER"
             '() (mapcar (lambda (row)
                           (format nil "~S bound in ~A before its definition in ~A"
                                   (first row)
                                   (enough-namestring (second row) (asdf:system-source-directory :cl-xml-vocabularies))
                                   (enough-namestring (third row) (asdf:system-source-directory :cl-xml-vocabularies))))
                         found)
             :test #'equal))))

(defparameter +xdm-map-protocol-hash-table-p-allowed+
  '(("src/fn/rbnf.lisp" "RBNF-RULE-SETS"
     "the compiled rule-set cache, not an XDM map")
    ("src/xslt/fn-transform.lisp" "%FN-TRANSFORM-RESULT-MAP"
     "the transform's result-documents table (href → document), not an XDM map")
    ("src/xslt/fn-transform.lisp" "%FN-TRANSFORM-MARK-RESULTS"
     "the same result-documents table, its values marked when untrusted (internal record of 2026-11-09), not an XDM map")
    ("src/xslt/ir-shapes.lisp" "VALIDATE-STYLESHEET-IR"
     "the compiler's own tables inside the stylesheet IR")
    ("src/xslt/xslt.lisp" "CALL-WITH-TRANSFORM-SCOPE"
     "*PACKAGE-GLOBALS-CACHE*, a compiler cache"))
  "(FILE DEFINITION WHY) — the HASH-TABLE-P uses in src/ outside the XDM
   map protocol that are not asking whether something is an XDM map.")

(defun %xdm-map-protocol-scan ()
  "Every top-level definition in src/ outside src/xdm-map/ that mentions
   CL:HASH-TABLE-P, as (FILE NAME); and every MAKE-HASH-TABLE whose :TEST
   is the map key test, as (FILE NAME). Third value: files scanned."
  (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
         (files (directory (merge-pathnames "src/**/*.lisp" root)))
         (same-key (find-symbol "SAME-KEY-P" "CL-XML-VOCABULARIES/MAP"))
         (probes '()) (tables '()) (scanned 0))
    (dolist (path files)
      (let ((file (enough-namestring path root)))
        (unless (search "src/xdm-map/" file)
          (incf scanned)
          (dolist (form (%source-forms path))
            (let ((name (%definition-name form)) (probe nil) (table nil))
              (labels ((unquote (v)
                         (if (and (consp v) (member (car v) '(quote function))) (second v) v))
                       (walk (x)
                         (cond ((eq x 'hash-table-p) (setf probe t))
                               ((consp x)
                                (when (and (eq (car x) 'make-hash-table)
                                           (member same-key (mapcar #'unquote (rest x))))
                                  (setf table t))
                                (loop for tail on x while (consp tail) do (walk (car tail)))))))
                (walk form))
              (let ((row (list file (if name (string-upcase name) "?"))))
                (when probe (pushnew row probes :test #'equal))
                (when table (pushnew row tables :test #'equal))))))))
    (values probes tables scanned)))

(defparameter +inline-table-scan-unreadable+
  '(("test/code-dom-builder/dotted.lisp"
     "a reader fixture that is malformed on purpose (a splicing comma after a dot)")
    ("tools/citation-graph.lisp"
     "reads in rev-uri's :REFERENCES readtable (#R), when the gate image has not loaded it")
    ("tools/reltable-complete.lisp"
     "reads in rev-uri's :REFERENCES readtable (#R), when the gate image has not loaded it"))
  "(FILE WHY) — tools/ and test/ files %INLINE-TABLE-SCAN may fail to read.")

(defun %inline-table-scan ()
  "Every place in tools/ and test/ where a FRESH hash table is handed
   straight into a global function as an argument — (f ... (make-hash-table)
   ...), not bound to a name, not a keyword argument's value, not an
   assignment, and F not a local function of the same definition — as
   (FILE DEFINITION CALLED). That is the shape of a raw table standing in
   for an XDM map: tools/coercion-kernel-check.lisp passed
   (convert (make-hash-table) :wildcard :map) as its map(*) sample and went
   red the day a map stopped being a hash table (2026-10-08). A table the
   code itself uses is bound and used by name, or handed fresh to its own
   FLET / LABELS walker as a visited set; neither is this shape.
   Second value: files that could not be read to the end, with why.

   EVERY file is read in one private package (CL only), its own DEFPACKAGE
   and IN-PACKAGE skipped: the walk asks only about CL's operators, and a
   scan must leave the image as it found it. A first cut evaluated a tools
   file's DEFPACKAGE and made a temporary package for each prefix it could
   not resolve, then deleted them — and the gate's later loads of
   tools/boundary-audit.lisp and tools/derivation-clones.lisp then failed
   (`Package SF does not exist', SOURCE-FORMS left an empty husk), killing
   the E1c gate's afl shard (2026-10-08). Now a prefix naming a package this
   image lacks reads its symbol UNINTERNED; one naming a real package whose
   symbol is absent interns it (SBCL's only restart there) and the scan
   uninterns it again."
  (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
         ;; the ONE package anything is read into: private by name, so it can
         ;; never be a system's or a tool's, and deleted at the end
         (made (make-package (format nil "CL-XML-VOCABULARIES/TEST/INLINE-TABLE-SCAN-~36r"
                                     (random (expt 36 8) (make-random-state t)))
                             :use '(cl)))
         (forced '()) (hits '()) (unread '())
         (assignment '(setf setq psetf push pushnew incf decf or and if when unless
                       values the progn prog1 prog2 list list* cons vector
                       load-time-value return return-from
                       defvar defparameter defconstant))
         (definers '(defun defmacro defmethod defgeneric)))
    (labels ((hit (file name head) (pushnew (list file name (string-upcase (princ-to-string head))) hits :test #'equal))
             (proper (x) (loop for tail on x while (consp tail) collect (car tail)))
             (table-p (a) (and (consp a) (eq (car a) 'make-hash-table)))
             (walk (x file name locals)
               (when (consp x)
                 (let ((head (car x)) (args (proper (cdr x))))
                   (flet ((each (forms &optional (locals locals))
                            (dolist (f forms) (walk f file name locals))))
                     (cond
                       ((member head '(quote defstruct defclass declare)))
                       ((member head '(let let*))
                        (dolist (b (and (listp (first args)) (first args)))
                          (when (consp b) (each (proper (cdr b)))))
                        (each (rest args)))
                       ((member head '(multiple-value-bind destructuring-bind))
                        (each (rest args)))
                       ((member head '(flet labels macrolet))
                        (let* ((defs (remove-if-not #'consp (and (listp (first args)) (first args))))
                               (inner (append (mapcar #'car defs) locals)))
                          (dolist (d defs) (each (proper (cddr d)) inner))
                          (each (rest args) inner)))
                       ((eq head 'lambda) (each (rest args)))
                       ((member head definers)
                        ;; the body only: a lambda list's defaults are not calls
                        (each (rest (member-if #'listp (rest args)))))
                       ((member head '(cond case ecase typecase etypecase ccase ctypecase))
                        (dolist (c args) (if (consp c) (each (proper c)) (walk c file name locals))))
                       ((member head assignment) (each args))
                       ((symbolp head)
                        (unless (member head locals)
                          (loop for prev = nil then a for a in args
                                when (and (table-p a) (not (keywordp prev))) do (hit file name head)))
                        (each args))
                       (t (each (proper x)))))))))
      (unwind-protect
           (dolist (dir '("tools/**/*.lisp" "test/**/*.lisp"))
             (dolist (path (directory (merge-pathnames dir root)))
               (let ((file (enough-namestring path root))
                     (*package* made)
                     (*readtable* (%inert-sharp-dot nil))
                     (*read-eval* nil))
                 (handler-case
                     (handler-bind ((sb-int:simple-reader-package-error
                                      (lambda (c)
                                        (let ((pkg (package-error-package c))
                                              (args (ignore-errors (simple-condition-format-arguments c))))
                                          (if (and (stringp pkg) (not (find-package pkg)))
                                              ;; a package this image lacks: the
                                              ;; symbol uninterned, no package made
                                              (invoke-restart
                                               (find "UNINTERN" (compute-restarts c)
                                                     :key (lambda (r) (string (restart-name r)))
                                                     :test #'string=))
                                              ;; a real package: CONTINUE reads the
                                              ;; symbol — and interns it when absent,
                                              ;; so that one is noted and removed below
                                              (let ((p (find-package pkg)) (name (first args)))
                                                (when (and p (stringp name) (not (find-symbol name p)))
                                                  (push (cons name p) forced))
                                                (invoke-restart 'continue)))))))
                       (with-open-file (in path :external-format :utf-8)
                         (loop for f = (read in nil in) until (eq f in)
                               do (cond
                                    ;; every file reads in the one private
                                    ;; package: no file's own package is made,
                                    ;; evaluated or entered
                                    ((and (consp f) (member (car f) '(defpackage in-package))))
                                    ;; a file in its own readtable (rev-uri's #R) is
                                    ;; read in it, #. still inert, as %SOURCE-FORMS does
                                    ((and (consp f) (symbolp (car f))
                                          (string= (symbol-name (car f)) "IN-READTABLE"))
                                     (let* ((finder (find-symbol "FIND-READTABLE" "EDITOR-HINTS.NAMED-READTABLES"))
                                            (rt (and finder (ignore-errors (funcall finder (second f))))))
                                       (if rt
                                           (setf *readtable* (%inert-sharp-dot rt))
                                           (error "readtable ~s is not loaded" (second f)))))
                                    (t (walk f file (%definition-name f) '()))))))
                   (error (e) (push (format nil "~a: ~a" file
                                            (let ((m (remove #\Newline (princ-to-string e))))
                                              (subseq m 0 (min 100 (length m)))))
                                    unread))))))
        (loop for (name . p) in forced
              do (let ((s (find-symbol name p)))
                   (when (and s (not (fboundp s)) (not (boundp s)) (null (symbol-plist s)))
                     (unintern s p))))
        (delete-package made)))
    (values (reverse hits) (reverse unread))))

(defun test-guard-xdm-map-protocol ()
  "Guard — what an XDM map IS has one owner: the XDM map protocol
   (src/xdm-map/, CL-XML-VOCABULARIES/XDM-MAP). XPath 3.1 §3.11.1: \"A map
   is a function that associates a set of keys with values, resulting in a
   collection of key / value pairs.\"
   Every site that recognises, reads, iterates or builds one goes through
   XM:XDM-MAP-P, XM:MAP-LOOKUP, XM:DO-MAP and the builder; none asks
   HASH-TABLE-P or builds a table under the map key test itself.

   Why it is a guard: the representation is to change behind the
   protocol (a persistent map, so map:put stops copying the table), and a
   site still reading a map as a hash table is then a TYPE-ERROR at run
   time on exactly the queries that reach it. Routed 2026-10-08; the
   allowed HASH-TABLE-P uses ask about a table that is not an XDM map,
   each with its reason, and an allowance whose use has gone is red too.

   Falsify it by writing (hash-table-p x) into any src/fn definition: that
   definition is named."
  (format t "~%--- Guard: the XDM map protocol owns the map representation ---~%")
  (multiple-value-bind (probes tables scanned) (%xdm-map-protocol-scan)
    (flet ((allowed-p (row)
             (find-if (lambda (a) (and (equal (first a) (first row))
                                       (equal (second a) (second row))))
                      +xdm-map-protocol-hash-table-p-allowed+)))
      (check "xdm-map guard scanned src/" t (>= scanned 250))
      (check "no HASH-TABLE-P on an XDM map outside the protocol (allowed: non-map tables, by name)"
             '() (remove-if #'allowed-p probes) :test #'equal)
      (check "every allowed HASH-TABLE-P use is still there (a stale allowance is a hole)"
             '()
             (loop for a in +xdm-map-protocol-hash-table-p-allowed+
                   unless (find (subseq a 0 2) probes :test #'equal)
                     collect (subseq a 0 2))
             :test #'equal)
      (check "no table is built under the map key test outside the protocol"
             '() tables :test #'equal)))
  ;; and the other side of the door: tools/ and test/ handing the engine a
  ;; raw hash table where a map is meant (coercion-kernel-check's map(*)
  ;; sample, 2026-10-08)
  (multiple-value-bind (hits unread) (%inline-table-scan)
    (check "no fresh hash table handed to a global function in tools/ or test/ (a raw table posing as an XDM map)"
           '() hits :test #'equal)
    (check "the tools/ and test/ scan read every file but the declared unreadable ones"
           '()
           (remove-if (lambda (u)
                        (find-if (lambda (a) (eql 0 (search (concatenate 'string (first a) ":") u)))
                                 +inline-table-scan-unreadable+))
                      unread)
           :test #'equal)))

(defparameter +xslt-40-door-version-symbols+
  '(("CL-XML-VOCABULARIES/XSLT" "*COMPILE-EFFECTIVE-VERSION*")
    ("CL-XML-VOCABULARIES/XSLT" "*VALIDATING-VERSION*")
    ("CL-XML-VOCABULARIES/XSLT" "PARSE-VERSION-DECIMAL")
    ("CL-XML-VOCABULARIES/XSLT" "ELEMENT-DECLARED-VERSION")
    ("CL-XML-VOCABULARIES/XSLT" "TREE-EFFECTIVE-VERSION"))
  "The symbols through which src/ reads the version a stylesheet declares:
   the compiler's and the validator's effective version in scope, the one
   parser of a version attribute, the validator's per-element reading, and
   the effective version read from the tree (internal record of 2026-12-11).
   A form that names none of these does not know a stylesheet's version
   (intel-x6 X1, 2026-10-14).")

(defparameter +xslt-40-door-version-readers+
  '(("src/xslt/compiler.lisp" "xslt-40-compile-p" :door
     "the door itself")
    ("src/xslt/compiler.lisp" "xslt-40-version-keyed-p" :asks-door
     "a rule the draft keys on the version itself (spec:xslt-40#apply-imports “Overriding Template Rules”): the door, and the version 4.0 or later unless switch 1 is processor-level (reading D keeps it keyed; internal record of 2026-12-10, decision of 2026-12-06)")
    ("src/xslt/compiler.lisp" "*compile-effective-version*" :scope
     "its definition")
    ("src/xslt/compiler.lisp" "parse-version-decimal" :scope
     "the one parser of a version attribute, which the door calls")
    ("src/xslt/compiler.lisp" "walk-stylesheet-module" :scope
     "binds a module's version")
    ("src/xslt/compiler.lisp" "%walk-top-level-children" :scope
     "binds a declaration's own version")
    ("src/xslt/compiler.lisp" "compile-template-header" :scope
     "binds a template's own version")
    ;; internal record of 2026-12-07 S5 moved COMPILE-BODY-ELEMENT's and
    ;; COMPILE-LITERAL-RESULT-ELEMENT's bindings here (internal record of 2026-12-08 S2c)
    ("src/xslt/compiler.lisp" "call-with-element-static-context" :scope
     "binds an element's effective version (its own [xsl:]version, else inherited): an instruction, a literal result element, every non-instruction carrier")
    ("src/xslt/compiler.lisp" "schedule-deferred-body" :scope
     "carries the version in scope to a deferred body")
    ("src/xslt/compiler.lisp" "compiled-fallback-body" :scope
     "binds an xsl:fallback's version")
    ("src/xslt/compiler.lisp" "fallback-compile-version" :scope
     "an xsl:fallback's version, as the string the compiler binds")
    ("src/xslt/compiler.lisp" "fallback-effective-version" :asks-door
     "an xsl:fallback's version; whether its scope is 4.0 is the door's (2026-10-14)")
    ("src/xslt/compiler.lisp" "module-fixed-namespace-bindings" :asks-door
     "fixed-namespaces, read where the module root's version passes the door")
    ("src/xslt/compiler.lisp" "stylesheet-language-version" :asks-door
     "the XPath language version: :4.0 where the principal module's version passes the door (X2, 2026-10-14)")
    ("src/xslt/compiler.lisp" "element-language-version" :asks-door
     "a region's XPath language: :4.0 where its effective version passes the door (decision of 2026-12-04, internal record of 2026-12-04)")
    ("src/xslt/compiler.lisp" "region-language-version" :asks-door
     "the same, for the element the compiler enters (decision of 2026-12-04, internal record of 2026-12-04)")
    ("src/xslt/compiler.lisp" "static-element-language-version" :asks-door
     "the same, for a static expression's element, its version read from the tree (decision of 2026-12-04, internal record of 2026-12-04)")
    ("src/xslt/compiler.lisp" "tree-effective-version" :scope
     "an element's effective version read from the tree, the innermost [xsl:]version (STATIC-ELEMENT-LANGUAGE-VERSION's reading, given one owner by internal record of 2026-12-11)")
    ("src/xslt/compiler.lisp" "enclosing-mode-templates" :asks-door
     "enclosing modes, read where the xsl:mode's version passes the door")
    ("src/xslt/compiler.lisp" "forwards-compatible-compile-p" :forwards
     "forwards compatible processing: above the processor's version (VERSION-FORWARDS-COMPATIBLE-P, X43a)")
    ("src/xslt/compiler.lisp" "element-forwards-compatible-p" :forwards
     "the same, for an element's own version attribute")
    ("src/xslt/compiler.lisp" "bc-compile-p" :backwards
     "XSLT 1.0 compatibility: below 2.0")
    ("src/xslt/compiler.lisp" "%xslt-processor-admits-40-catch-variables-p" :judged
     "a warning only: a clause below 4.0 naming XSLT 4.0's catch variables at the 4.0 level is reported whatever switch 1 reads, the door open for it under reading D (decision of 2026-12-07(a); internal record of 2026-12-11 round 2); what is declared is the level's")
    ("src/xslt/compiler.lisp" "%xslt-40-function-use-reported-p" :judged
     "a warning only: a region below 4.0 calling an F&O 4.0 function the 4.0 level admits is reported whatever switch 1 reads, its language 4.0 under reading D (internal record of 2026-12-11, as internal record of 2026-12-11 round 2 for the catch variables); what resolves is the level's")
    ("src/xslt/compiler.lisp" "%report-compile-time-xslt-40-function-use" :judged
     "the same report at compile time, the version of the element the call is written on (internal record of 2026-12-11)")
    ("src/xslt/builder.lisp" "%principal-version-1.0-p" :backwards
     "the 1.0 output-method default for an html result")
    ;; moved from %USE-WHEN-ERROR-DISCHARGED-P (internal record of 2026-10-31, reading B): the
    ;; discharge now asks only whether forwards compatible processing
    ;; ignores the element, and this is where the version is read
    ("src/xslt/static-exclusion.lisp" "%forwards-compatible-ignored-p" :forwards
     "an element forwards compatible processing ignores — above the processor's version — has its static-expression error discharged")
    ("src/xslt/fn-transform.lisp" "%fn-transform-processor-version" :scope
     "fn:transform's requested XSLT version (F&O 4.0) selects the processor's level the door reads (internal record of 2026-12-01)")
    ("src/xslt/static-exclusion.lisp" "discarded-xsl-note-p" :asks-door
     "xsl:note, discarded where its version passes the door (2026-10-14)")
    ("src/xslt/validate.lisp" "*validating-version*" :scope
     "its definition")
    ("src/xslt/validate.lisp" "element-declared-version" :scope
     "an element's own [xsl:]version")
    ("src/xslt/validate.lisp" "validate-stylesheet" :scope
     "binds the validator's version per element; an island is forwards compatible")
    ("src/xslt/validate.lisp" "validating-as-xslt-30-p" :judged
     "a region at 3.0 or below is judged by a schema; decoupled from the door, which no longer suspends it (internal record of 2026-12-10, decision of 2026-12-06)")
    ("src/xslt/validate.lisp" "validating-under-xslt-40-rules-p" :asks-door
     "which rules judge a region at 3.0 or below: XSLT 4.0's where the door is open for it, else XSLT 3.0's (internal record of 2026-12-10)")
    ("src/xslt/validate.lisp" "%function-parameter-under-40-p" :asks-door
     "required=\"no\" on a function parameter, where the door is open")
    ("src/xslt/validate.lisp" "xtse0010" :forwards
     "a top-level child declaring a version above the processor's is a forwards compatible island"))
  "(FILE DEFINITION ROLE WHY) — every top-level form in src/ that reads a
   stylesheet's version (+XSLT-40-DOOR-VERSION-SYMBOLS+), and why it may.
   ROLE is :DOOR (XSLT-40-COMPILE-P itself), :SCOPE (binds or computes the
   effective version the door reads), :FORWARDS (XSLT 3.0's forwards
   compatible processing, above 3.0), :BACKWARDS (XSLT 1.0 compatibility,
   below 2.0), :ASKS-DOOR (reads a version only to hand it to the door), or :JUDGED (the
   validator's threshold: a region at 3.0 or below is judged by a schema, which one being an
   :ASKS-DOOR reader's answer; internal record of 2026-12-10). intel-x6 X1, 2026-10-14.")

(defun %xslt-40-door-scan ()
  "(FILE DEFINITION) for every top-level form in src/ that names one of
   +XSLT-40-DOOR-VERSION-SYMBOLS+; second value the files scanned."
  (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
         (symbols (loop for (p n) in +xslt-40-door-version-symbols+
                        for s = (and (find-package p) (find-symbol n p))
                        when s collect s))
         (rows '()) (scanned 0))
    (dolist (path (directory (merge-pathnames "src/**/*.lisp" root)))
      (incf scanned)
      (let ((file (enough-namestring path root)))
        (dolist (form (%source-forms path))
          (let ((hit nil))
            (labels ((walk (x)
                       (cond (hit)
                             ((symbolp x) (when (member x symbols) (setf hit t)))
                             ((consp x)
                              (loop for tail on x while (consp tail) do (walk (car tail)))))))
              (walk form))
            (when hit
              (pushnew (list file (or (%definition-name form)
                                      (and (consp form) (symbolp (car form))
                                           (string-downcase (symbol-name (car form))))
                                      "?"))
                       rows :test #'equal))))))
    (values (nreverse rows) scanned)))

(defun test-guard-xslt-40-door ()
  "Guard — David's decision (2026-10-14) that this engine honours the
   version a stylesheet declares has ONE door, XSLT-40-COMPILE-P, so that
   the other reading (a processor configured as 4.0, as the XSLT 4.0
   corpus assumes: spec:xslt-40#backwards-3.0 “XSLT 3.0 Compatibility Mode”) is one
   edit there. Every form in src/ that reads a stylesheet's version is
   listed in +XSLT-40-DOOR-VERSION-READERS+ with the reason it may; a new
   reader is red until it is classified — the second door this guard
   exists to stop. Three were routed to the door when it was written
   (DISCARDED-XSL-NOTE-P, FALLBACK-EFFECTIVE-VERSION,
   ISLAND-FALLBACK-CHILDREN), and the validator's twelve 3.0-schema
   suspensions now ask VALIDATING-AS-XSLT-30-P. The dynamic half, each 4.0
   behaviour with the door forced open and shut, is
   TEST-XQUERY-READER-X6-1-VERSION-DOOR.

   Falsify it by writing `(>= (parse-version-decimal v) 4)' into any
   src/xslt definition: that definition is named."
  (format t "~%--- Guard: one door to XSLT 4.0 behaviour (XSLT-40-COMPILE-P) ---~%")
  (multiple-value-bind (rows scanned) (%xslt-40-door-scan)
    (flet ((listed-p (row)
             (find-if (lambda (a) (and (equal (first a) (first row))
                                       (equal (second a) (second row))))
                      +xslt-40-door-version-readers+)))
      (check "xslt-40 door guard scanned src/" t (>= scanned 250))
      (check "the door is among the readers (the scan sees what it should)"
             t (and (find '("src/xslt/compiler.lisp" "xslt-40-compile-p") rows :test #'equal) t))
      (check "no version reader in src/ the door does not account for (classify it, or ask XSLT-40-COMPILE-P)"
             '() (remove-if #'listed-p rows) :test #'equal)
      (check "every listed version reader still reads a version (a stale row is a hole)"
             '()
             (loop for a in +xslt-40-door-version-readers+
                   unless (find (subseq a 0 2) rows :test #'equal)
                     collect (subseq a 0 2))
             :test #'equal)
      (check "every listed reader has a known role"
             '()
             (remove-if (lambda (a) (member (third a) '(:door :scope :forwards :backwards :asks-door :judged)))
                        +xslt-40-door-version-readers+)
             :test #'equal))))

(defparameter +duplicate-function-definitions-allowed+
  '()
  "((PACKAGE NAME WHY) …) — the function names DELIBERATELY defined twice in
   one package under src/, tools/ and test/: a later definition that means
   to replace an earlier one, each with its reason. EMPTY on 2026-10-15
   (afl-lz L8): the first scan found one duplicate, SPARQL-DAWG::RDF-IRI in
   test/sparql-dawg/manifest.lisp and curated.lisp, the same function twice
   and no one's intention, and it was removed rather than allowed. An entry
   whose name is no longer defined twice fails the guard as STALE.")

(defun %duplicate-function-definition-scan (&optional (dirs '("src/" "tools/" "test/")))
  "SM:DUPLICATE-FUNCTION-DEFINITIONS over each of DIRS under the system's
   source directory (tools/source-map.lisp loaded when it is not), as
   (values DUPLICATES FILES-READ). Each duplicate is ((PACKAGE . NAME)
   (OPERATOR FILE ORDINAL) …)."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (unless (find-package "SOURCE-MAP")
      (load (merge-pathnames "tools/source-map.lisp" root)))
    (let ((dups '()) (files 0))
      (dolist (dir dirs)
        (multiple-value-bind (d n)
            (funcall (find-symbol "DUPLICATE-FUNCTION-DEFINITIONS" "SOURCE-MAP")
                     (merge-pathnames dir root))
          (setf dups (append dups d)) (incf files n)))
      (values dups files))))

(defun test-guard-no-duplicate-function-definitions ()
  "Guard — no function name is defined twice in one package (DEFUN,
   DEFMACRO or DEFGENERIC, in one file or across files) unless
   +DUPLICATE-FUNCTION-DEFINITIONS-ALLOWED+ says why. A name defined once
   in each of several files ASDF loads under different :IF-FEATUREs
   (%FEATURE-GATED-FILES) is a backend's alternatives and passes: no
   image loads two of them (internal record of 2026-12-09).

   The later definition replaces the earlier one silently: SBCL warns
   only when both are compiled in one file, and a warm image loading
   cached FASLs says nothing at all. Found 2026-10-14 the hard way: a
   draft of the H2 queue defined %EMIT-PI a second time in the DOM
   package and broke parse-xml, and only fn40 noticed. Read from source
   by the structural instrument (SM:DUPLICATE-FUNCTION-DEFINITIONS in
   tools/source-map.lisp), so it judges what the files say, loaded or not.

   Falsify it by defining any existing src/ function a second time in a
   file of the same package: that name goes red, with both sites."
  (format t "~%--- Guard: no function defined twice in one package ---~%")
  (multiple-value-bind (dups files) (%duplicate-function-definition-scan)
    (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
           (allowed (mapcar (lambda (e) (cons (first e) (second e)))
                            +duplicate-function-definitions-allowed+))
           (gated (%feature-gated-files))
           ;; once in each of several files no image loads together (each
           ;; under its own :IF-FEATURE) is a backend's alternatives, not a
           ;; replacement: internal record of 2026-12-09's facade.lisp and ccl.lisp — the rule
           ;; in test/harness.lisp, which xqueryx-tests' L8 asks too
           (dups (remove-if (lambda (d) (%feature-gated-alternatives-p (cdr d) gated)) dups)))
      ;; a scan that reads nothing finds nothing (the specials guard's lesson)
      (check "duplicate-definition guard read src/, tools/ and test/"
             t (>= files 500))
      (check "no function name is defined twice in one package"
             '() (loop for (key . sites) in dups
                       unless (member key allowed :test #'equal)
                         collect (format nil "~a::~a — ~{~a~^, ~}"
                                         (car key) (cdr key)
                                         (mapcar (lambda (s)
                                                   (format nil "~(~a~) ~a form ~d" (first s)
                                                           (enough-namestring (second s) root)
                                                           (third s)))
                                                 sites)))
             :test #'equal)
      (check "every allowed duplicate is still defined twice (none stale)"
             '() (loop for key in allowed
                       unless (assoc key dups :test #'equal)
                         collect (format nil "~a::~a" (car key) (cdr key)))
             :test #'equal))))

(defun test-guard-suite-failure-line-whole ()
  "Guard — RUN-SUITE-FN's line for a runner that signals prints the
   condition WHOLE, its lines folded into one (internal record of 2026-11-15, decision of 2026-11-14;
   pinned by internal record of 2026-11-16, decision of 2026-11-15). It was cut to 80 characters, and on
   the x86-64 Intel Mac's temporary path the cut fell inside cxv-PID, so the line named
   the gate's process directory as refusing a subdirectory when the message
   went on to name another directory and its cause. No suite checked the
   line: internal record of 2026-11-15's F4 put the cut back and every pin stayed green.

   A planted condition of two lines and more than 80 characters, its tail a
   marker, through RUN-SUITE-FN with the gate's state bound inert — no shard
   filter, the results stream's depth past the outermost (so no <suite> is
   written and no suite boundary is crossed), its own suite times, no peak
   sampler to re-label.

   Falsify it by putting the 80-character cut back into RUN-SUITE-FN: both
   cells go red."
  (format t "~%--- Guard: RUN-SUITE-FN prints a runner's condition whole ---~%")
  (unless (find-package "CL-XML-VOCABULARIES/VERIFY")
    (let ((*standard-output* (make-broadcast-stream)))
      (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/verify-everything.lisp"))))
  (let* ((verify "CL-XML-VOCABULARIES/VERIFY")
         (message (format nil "guard p318: a planted condition, its first line ~a~%its second line, ending P318-TAIL"
                          (make-string 90 :initial-element #\x)))
         (line (with-output-to-string (*standard-output*)
                 (progv (list (find-symbol "*SHARD-LABELS*" verify)
                              (find-symbol "*RESULTS-SUITE-DEPTH*" verify)
                              (find-symbol "*SUITE-TIMES*" verify)
                              (find-symbol "*PEAK-SAMPLER*" verify))
                     (list nil 1 nil nil)
                   (uiop:symbol-call verify "RUN-SUITE-FN" "guard-p318-planted"
                                     (lambda () (error "~a" message)))))))
    (check "RUN-SUITE-FN's line holds a planted 130-character condition whole, its lines folded"
           t (and (search (substitute #\Space #\Newline message) line) t))
    (check "RUN-SUITE-FN's line for the planted condition is one line, ending at its tail"
           t (and (search "P318-TAIL]" line)
                  ;; one line: the text, trimmed of its line ends, holds none
                  (not (find #\Newline (string-trim '(#\Newline) line)))
                  t))))

(defun test-guard-suite-serious-condition-is-a-failure ()
  "Guard — RUN-SUITE-FN reports a runner that ends in a SERIOUS-CONDITION
   that is not an ERROR as that suite's failure, named, and returns, so the
   next suite runs (internal record of 2026-12-16 H4, internal record of 2026-12-15 R3). DOM:SYSTEM-IDENTIFIER-UNBASED
   is such a condition by design, and on Windows one ended the whole gate
   image twice, every later suite of its block unrun.

   The planted runner signals that condition itself, unhandled, through
   RUN-SUITE-FN with the gate's state bound inert, as
   TEST-GUARD-SUITE-FAILURE-LINE-WHOLE binds it; a second planted suite after
   it must run. Falsify it by narrowing RUN-SUITE-FN's clause back to ERROR:
   the condition then escapes this cell (and the cell reports the escape)."
  (format t "~%--- Guard: RUN-SUITE-FN fails a suite that ends in a non-ERROR serious condition ---~%")
  (unless (find-package "CL-XML-VOCABULARIES/VERIFY")
    (let ((*standard-output* (make-broadcast-stream)))
      (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/verify-everything.lisp"))))
  (let* ((verify "CL-XML-VOCABULARIES/VERIFY")
         (after nil)
         (escaped nil)
         (results nil)
         (line (with-output-to-string (*standard-output*)
                 (progv (list (find-symbol "*SHARD-LABELS*" verify)
                              (find-symbol "*RESULTS-SUITE-DEPTH*" verify)
                              (find-symbol "*SUITE-TIMES*" verify)
                              (find-symbol "*PEAK-SAMPLER*" verify))
                     (list nil 1 nil nil)
                   (handler-case
                       (setf results
                             (list (uiop:symbol-call verify "RUN-SUITE-FN" "guard-p1134-planted"
                                                     (lambda ()
                                                       (error 'cl-xml-vocabularies/dom:system-identifier-unbased
                                                              :path "planted.dtd")))
                                   (uiop:symbol-call verify "RUN-SUITE-FN" "guard-p1134-after"
                                                     (lambda () (setf after t) (values 1 0)))))
                     (serious-condition (c) (setf escaped (type-of c))))))))
    (check "the planted condition is serious and not an error (the shape the clause is for)"
           '(t nil) (let ((c (make-condition 'cl-xml-vocabularies/dom:system-identifier-unbased :path "p")))
                      (list (typep c 'serious-condition) (typep c 'error)))
           :test #'equal)
    (check "RUN-SUITE-FN does not let it escape the suite" nil escaped)
    (check "the planted suite is one failure, named, its condition on its line"
           '(("guard-p1134-planted" 0 1 nil) t)
           (list (first results) (and (search "guard-p1134-planted: runner errored mid-run" line)
                                      (search "planted.dtd" line) t))
           :test #'equal)
    (check "the suite after it runs" t after)))

;;; ===================================================================
;;; Guard — every IR pin binds the update facility's state (internal record of 2026-11-26)
;;; ===================================================================

(defparameter +facility-binding-ir-producers+
  '(("CL-XML-VOCABULARIES/XQUERYX" "TRANSLATE-DOCUMENT")
    ("CL-XML-VOCABULARIES/XQUERYX" "TRANSLATE-FILE")
    ("CL-XML-VOCABULARIES/XQUERY" "PARSE-XQUERY"))
  "(PACKAGE NAME) of each function whose value is an XQuery IR the update
   facility's state decides (internal record of 2026-11-26): the XQueryX translator's, the
   reader's. While the facility is loaded and on, a main module's IR is
   stamped (:revalidation :skip IR) (XQuery Update Facility 3.0 §5.6,
   decision of 2026-11-25) and a function test's carries :UPDATING-ADMITS (XQuery
   Update Facility 3.0 §2.3.2).")

(defparameter +facility-binding-opaque-calls+
  '(("CL-XML-VOCABULARIES/XQUERY" "EVAL-S-XQUERY")
    ("CL-XML-VOCABULARIES/XQUERY" "EVALUATE-XQUERY")
    ("CL-XML-VOCABULARIES/EVAL" "EVALUATE-XPATH"))
  "(PACKAGE NAME) of each evaluator: its value is a query's result, never
   the IR it was handed, so an IR stops at it. Every other call is read as
   passing an IR in its arguments on to its value.")

(defparameter +facility-binding-indirect-pins+
  '(("TEST-XQUERYX-DIFFERENTIAL"
     "its checks compare counts RUN-XQUERYX-DIFFERENTIAL accumulates by INCF over the translator's and the parser's IR")
    ("TEST-XQUERY-READER-PLAN-0027-S3-XQUERY-CASES"
     "its checks read rows of the JSON tools/emit-qt3-cases.lisp writes from the reader's IR"))
  "(PIN WHY) for each pin of internal record of 2026-11-26's census whose IR reaches its checks
   by a route the walk does not follow (internal record of 2026-11-26 F2): each must bind the
   facility's state as the walked pins do.")

(defparameter +facility-binding-allowed-unbound+
  '()
  "Pins of the shape allowed NOT to bind the update facility's state: none.
   Plan-0570 allowed 63 by name, each green with the facility on and off
   with the cases it held (internal record of 2026-11-26 F1); internal record of 2026-11-27 bound them all
   (decision of 2026-11-26) — 62 (with-update-facility (:off) …), and
   TEST-PLAN-0462-FUNCTION-TEST-ASSERTION-ARGUMENTS (:on), the state its
   cases declare — so a comparison that reads a main module's stamp (XQuery
   Update Facility 3.0 §5.6) or a function test's :UPDATING-ADMITS (XQuery
   Update Facility 3.0 §2.3.2) never leans on the image's state. It stays
   empty: TEST-GUARD-FACILITY-BINDING fails on any entry, by name. A pin of
   the shape binds.")

(defstruct (fb-scan (:constructor %make-fb-scan))
  "The facility-binding walk of one file's DEFUNs, to a fixpoint. DEFS:
   NAME -> (LAMBDA-LIST . BODY). RETURNS: NAME -> T when its value may carry
   an IR. PARAM-CHECKS: NAME -> T when it CHECKs a value a parameter
   carries. SITES: NAME -> ((BOUND-P KIND) …), its IR check sites, as the
   last pass found them; NEXT-SITES the pass being written. UNREAD: (NAME .
   WHY) for a DEFUN the walk could not read."
  (defs (make-hash-table))
  (returns (make-hash-table))
  (param-checks (make-hash-table))
  (sites (make-hash-table))
  (next-sites (make-hash-table))
  (unread '()))

(defun %fb-proper (x)
  "X's elements up to any dotted tail."
  (loop for tail on x while (consp tail) collect (car tail)))

(defun %fb-body-value (body)
  "The form whose value is BODY's: its last, up to any dotted tail."
  (car (last (%fb-proper body))))

(defun %fb-join (&rest xs)
  "T when any of XS is T (an IR), else the first non-NIL (:PARAM, a value a
   parameter carries), else NIL."
  (if (member t xs) t (find-if #'identity xs)))

(defun %fb-lambda-vars (lambda-list)
  "Every variable LAMBDA-LIST (or a destructuring pattern, or a LOOP
   variable spec) names, its keywords left out."
  (let ((out '()))
    (labels ((walk (x)
               (cond ((and x (symbolp x) (not (member x lambda-list-keywords))) (push x out))
                     ((consp x) (walk (car x)) (walk (cdr x))))))
      (walk lambda-list))
    out))

(defun %fb-named-p (symbol table)
  "Is SYMBOL one of TABLE's (PACKAGE NAME) entries?"
  (and (symbolp symbol) (symbol-package symbol)
       (member (list (package-name (symbol-package symbol)) (symbol-name symbol)) table
               :test #'equal)
       t))

(defun %fb-key-binding-p (bindings)
  "Do a LET's BINDINGS bind the facility's key, EVAL::*LOADED-EXTENSIONS*?"
  (and (listp bindings)
       (some (lambda (b)
               (let ((v (if (consp b) (car b) b)))
                 (and (symbolp v) (string= (symbol-name v) "*LOADED-EXTENSIONS*"))))
             (%fb-proper bindings))
       t))

(defun %fb-value (form env fenv scan)
  "May FORM's value carry an XQuery IR? T for an IR (a producer's value,
   through value positions and any call's arguments, never through an
   evaluator), :PARAM when only a parameter's value reaches it, NIL for
   neither. ENV: variable -> T | :PARAM | NIL; FENV: local function -> its
   value; SCAN: the file's DEFUNs and which of them return an IR."
  (labels ((v (f) (%fb-value f env fenv scan))
           (any (forms)
             (let ((r nil))
               (dolist (f (%fb-proper forms) r)
                 (let ((x (v f)))
                   (cond ((eq x t) (return t))
                         (x (setf r x)))))))
           (bind (vars x e) (append (mapcar (lambda (s) (cons s x)) (%fb-lambda-vars vars)) e))
           (lambda-value (f)
             (and (consp f) (eq (car f) 'lambda)
                  (%fb-value (%fb-body-value (cddr f)) (bind (second f) nil env) fenv scan))))
    (cond ((null form) nil)
          ((symbolp form) (cdr (assoc form env)))
          ((atom form) nil)
          ((not (symbolp (car form))) (lambda-value (car form)))
          (t
           (let ((op (car form)) (args (%fb-proper (cdr form))))
             (case op
               ((quote function lambda check) nil)
               ((let let*)
                (let ((e env))
                  (dolist (b (%fb-proper (first args)))
                    (push (cons (if (consp b) (car b) b)
                                (and (consp b) (%fb-value (second b) (if (eq op 'let*) e env) fenv scan)))
                          e))
                  (%fb-value (%fb-body-value (rest args)) e fenv scan)))
               ((multiple-value-bind destructuring-bind)
                (%fb-value (%fb-body-value (cddr args)) (bind (first args) (v (second args)) env) fenv scan))
               ((progn block return-from the locally tagbody and)
                (v (%fb-body-value args)))
               ((prog1 unwind-protect multiple-value-list values-list) (v (first args)))
               (handler-case
                (any (cons (first args) (mapcar (lambda (c) (and (consp c) (%fb-body-value (cddr c))))
                                                (rest args)))))
               ((handler-bind with-update-facility when unless dolist dotimes)
                (v (%fb-body-value (rest args))))
               (ignore-errors (v (%fb-body-value args)))
               (if (any (rest args)))
               (cond (any (mapcar (lambda (c) (and (consp c) (if (rest c) (%fb-body-value (rest c)) (first c))))
                                  args)))
               ((case ecase typecase etypecase)
                (any (mapcar (lambda (c) (and (consp c) (%fb-body-value (rest c)))) (rest args))))
               ((flet labels)
                (let ((fe fenv))
                  (dolist (d (%fb-proper (first args)))
                    (when (consp d)
                      (push (cons (car d) (%fb-value (%fb-body-value (cddr d)) (bind (second d) nil env) fenv scan))
                            fe)))
                  (%fb-value (%fb-body-value (rest args)) env fe scan)))
               (t
                (cond ((%fb-named-p op +facility-binding-ir-producers+) t)
                      ((%fb-named-p op +facility-binding-opaque-calls+) nil)
                      ((assoc op fenv) (%fb-join (cdr (assoc op fenv)) (any args)))
                      ((eq (gethash op (fb-scan-returns scan)) t) t)
                      (t (apply #'%fb-join (any args) (mapcar #'lambda-value args)))))))))))

(defun %fb-walk (form env fenv bound scan here)
  "Walk FORM, inside the DEFUN HERE, for its IR check sites, each recorded
   (BOUND-P KIND) in SCAN's next pass: a CHECK whose expected or actual
   value carries an IR (KIND (:CHECK LABEL)); an IR handed to a DEFUN that
   checks its parameter ((:PASSES-IR-TO NAME)); a call of a DEFUN with an
   unbound site ((:CALLS NAME)). BOUND is true inside WITH-UPDATE-FACILITY
   or a LET / LET* of the facility's key."
  (labels ((walk (f &optional (e env) (fe fenv) (b bound)) (%fb-walk f e fe b scan here))
           (walk-all (fs &optional (e env) (fe fenv) (b bound))
             (dolist (f (%fb-proper fs)) (walk f e fe b)))
           (value (f &optional (e env)) (%fb-value f e fenv scan))
           (bind (vars x e) (append (mapcar (lambda (s) (cons s x)) (%fb-lambda-vars vars)) e))
           (site (kind)
             (pushnew (list bound kind) (gethash here (fb-scan-next-sites scan)) :test #'equal)))
    (when (and (consp form) (symbolp (car form)))
      (let ((op (car form)) (args (%fb-proper (cdr form))))
        (case op
          ((quote function) nil)
          (with-update-facility (walk-all (rest args) env fenv t))
          ((let let*)
           (let ((e env) (b (or bound (%fb-key-binding-p (first args)))))
             (dolist (bd (%fb-proper (first args)))
               (when (consp bd) (walk (second bd) (if (eq op 'let*) e env)))
               (push (cons (if (consp bd) (car bd) bd)
                           (and (consp bd) (value (second bd) (if (eq op 'let*) e env))))
                     e))
             (walk-all (rest args) e fenv b)))
          ((multiple-value-bind destructuring-bind)
           (walk (second args))
           (walk-all (cddr args) (bind (first args) (value (second args)) env)))
          ((flet labels)
           (let ((fe fenv))
             (dolist (d (%fb-proper (first args)))
               (when (consp d)
                 (let ((e (bind (second d) :param env)))
                   (walk-all (cddr d) e fenv)
                   (push (cons (car d) (value (%fb-body-value (cddr d)) e)) fe))))
             (walk-all (rest args) env fe)))
          (lambda (walk-all (cddr args) (bind (first args) nil env)))
          (dolist
           (when (consp (first args))
             (walk (second (first args)))
             (walk-all (rest args) (acons (car (first args)) (value (second (first args))) env))))
          (loop
           ;; FOR / WITH / AND VAR (= | IN | ON | ACROSS | BEING) FORM
           (let ((e env))
             (loop for (a b c d) on args
                   when (and (symbolp a) (member (symbol-name a) '("FOR" "WITH" "AS" "AND") :test #'string=)
                             (symbolp c) (member (symbol-name c) '("=" "IN" "ON" "ACROSS" "BEING") :test #'string=))
                     do (let ((x (value d e)))
                          (dolist (s (%fb-lambda-vars b)) (push (cons s x) e))))
             (walk-all (remove-if-not #'consp args) e)))
          (check
           (let ((x (%fb-join (value (second args)) (value (third args)))))
             (cond ((eq x t)
                    (site (list :check (let ((label (if (stringp (first args))
                                                      (first args)
                                                      (let ((*print-pretty* nil)) (prin1-to-string (first args))))))
                                         (subseq label 0 (min 90 (length label)))))))
                   (x (setf (gethash here (fb-scan-param-checks scan)) t))))
           (walk-all args))
          (t
           (when (gethash op (fb-scan-defs scan))
             (when (and (gethash op (fb-scan-param-checks scan))
                        (some (lambda (a) (eq (value a) t)) args))
               (site (list :passes-ir-to op)))
             (when (some (lambda (s) (not (first s))) (gethash op (fb-scan-sites scan)))
               (site (list :calls op))))
           (walk-all args)))))))

(defun %fb-scan-forms (forms)
  "The facility-binding walk of FORMS (a file's top-level forms), passes to
   a fixpoint: which DEFUNs return an IR, which check a parameter's value,
   and each one's IR check sites. A DEFUN the walk cannot read is kept in
   the scan's UNREAD, not skipped in silence."
  (let ((scan (%make-fb-scan)))
    (dolist (f forms)
      (when (and (consp f) (eq (first f) 'defun) (symbolp (second f)))
        (setf (gethash (second f) (fb-scan-defs scan)) (cddr f))))
    (flet ((signature ()
             (list (loop for v being the hash-values of (fb-scan-returns scan) count (eq v t))
                   (hash-table-count (fb-scan-param-checks scan))
                   (loop for v being the hash-values of (fb-scan-sites scan) sum (length v)))))
      (loop for pass from 1 to 30
            for before = (signature)
            do (setf (fb-scan-next-sites scan) (make-hash-table))
               (maphash (lambda (name def)
                          (handler-case
                              (let ((params (%fb-lambda-vars (first def))))
                                (setf (gethash name (fb-scan-returns scan))
                                      (%fb-value (%fb-body-value (rest def))
                                                 (mapcar (lambda (p) (cons p nil)) params) nil scan))
                                (dolist (f (%fb-proper (rest def)))
                                  (%fb-walk f (mapcar (lambda (p) (cons p :param)) params) nil nil scan name)))
                            (error (e)
                              (pushnew (cons name (princ-to-string e)) (fb-scan-unread scan) :key #'car))))
                        (fb-scan-defs scan))
               (setf (fb-scan-sites scan) (fb-scan-next-sites scan))
            until (equal before (signature))))
    scan))

(defun %fb-extension-pins (path)
  "QT4-EXTENSION-PINS:+PINS+, read from PATH's source (#. inert) without
   loading it: the gate's image need not hold that package."
  (with-open-file (in path :external-format :utf-8)
    (let ((*package* (find-package "CL-USER"))
          (*readtable* (%inert-sharp-dot nil))
          (*read-eval* nil))
      (loop for f = (read in nil in)
            until (eq f in)
            when (and (consp f) (symbolp (first f)) (string= (symbol-name (first f)) "DEFPARAMETER")
                      (symbolp (second f)) (string= (symbol-name (second f)) "+PINS+")
                      (consp (third f)) (eq (first (third f)) 'quote))
              return (remove-if-not #'symbolp (second (third f)))))))

(defun %facility-binding-scan (&optional (file "test/xqueryx-tests.lisp"))
  "The pins of FILE (a path under the system's source directory, or an
   absolute one) — the DEFUNs %RUN-XQUERYX-TESTS calls and
   QT4-EXTENSION-PINS:+PINS+ — walked for their IR check sites, as a plist:
   :PINS every pin's name; :SHAPE the pins with an IR check site; :UNBOUND
   ((PIN KIND) …) for each pin with a site outside the facility's binding,
   KIND its first such site; :BINDS the pins whose body binds the
   facility's key (WITH-UPDATE-FACILITY, or a LET / LET* of it); :DEFS the
   DEFUNs read; :UNREAD the DEFUNs the walk could not read; :EARLY true when
   reading FILE stopped early."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (multiple-value-bind (forms early) (%source-forms (merge-pathnames file root))
      (let* ((scan (%fb-scan-forms forms))
             (defs (fb-scan-defs scan))
             (runner (gethash (find-symbol "%RUN-XQUERYX-TESTS" "CL-XML-VOCABULARIES/TEST") defs))
             (pins (remove-duplicates
                    (append (loop for f in (rest runner)
                                  when (and (consp f) (gethash (first f) defs)) collect (first f))
                            (%fb-extension-pins (merge-pathnames "test/qt4-extension-pins.lisp" root)))
                    :from-end t)))
        (labels ((binds-p (x)
                   (and (consp x)
                        (or (and (symbolp (car x)) (string= (symbol-name (car x)) "WITH-UPDATE-FACILITY"))
                            (and (member (car x) '(let let*)) (%fb-key-binding-p (second x)))
                            (some #'binds-p (%fb-proper x))))))
          (list :pins pins
                :shape (remove-if-not (lambda (p) (gethash p (fb-scan-sites scan))) pins)
                :unbound (loop for p in pins
                               for loose = (find-if-not #'first (gethash p (fb-scan-sites scan)))
                               when loose collect (list p (second loose)))
                :binds (remove-if-not (lambda (p) (binds-p (gethash p defs))) pins)
                :defs (hash-table-count defs)
                :unread (fb-scan-unread scan)
                :early early))))))

(defun test-guard-facility-binding (&optional (file "test/xqueryx-tests.lisp"))
  "Guard — every pin that compares an XQuery front end's IR binds the update
   facility's state for its own extent (internal record of 2026-11-26, decision of 2026-11-26; internal record of 2026-11-26
   R3). While the facility is loaded and on, a main module's IR is stamped
   (:revalidation :skip IR) (XQuery Update Facility 3.0 §5.6, decision of 2026-11-25)
   and a function test's carries :UPDATING-ADMITS (XQuery Update Facility
   3.0 §2.3.2), so such a pin reads the image's state unless it says which
   state it asserts under (WITH-UPDATE-FACILITY, test/xqueryx-tests.lisp).
   The gate never meets it — xqueryx-tests' image loads no extension
   (internal record of 2026-11-13) — so this reads the pins instead: FILE's DEFUNs walked from
   source (%FB-SCAN-FORMS) for each CHECK whose expected or actual value
   carries the translator's or the reader's IR, through the file's own
   helpers, and whether it lies inside the binding.

   Built on internal record of 2026-11-26's census: the walk finds 183 of its 185 pins; the two
   whose IR travels another way are +FACILITY-BINDING-INDIRECT-PINS+, and
   each must bind. No pin of the shape is allowed unbound:
   +FACILITY-BINDING-ALLOWED-UNBOUND+ is empty since internal record of 2026-11-27 bound
   internal record of 2026-11-26's 63 (decision of 2026-11-26), and an entry there fails the last check.
   A new pin of the shape that binds nothing fails here by name.

   ITS LIMIT (decision of 2026-11-26): the walk reads FILE alone —
   test/xqueryx-tests.lisp, its pins and their CHECKs, through that file's
   own DEFUNs. A pin in another file of test/, and an IR that reaches its
   CHECK by a route the walk does not follow (an aggregate it accumulates,
   a file an emitter writes), is not seen; such a pin is registered by hand
   in +FACILITY-BINDING-INDIRECT-PINS+, with its route, and must bind.

   Falsify it by adding to %RUN-XQUERYX-TESTS a pin that compares
   (xq:parse-xquery \"1\") with a literal, unbound (internal record of 2026-11-26 S2), or by
   removing one pin's (with-update-facility (:off) …) (internal record of 2026-11-26 S3,
   internal record of 2026-11-27 S3): that pin goes red, named."
  (format t "~%--- Guard: every IR pin binds the update facility's state ---~%")
  (let* ((r (%facility-binding-scan file))
         (pins (getf r :pins))
         (shape (getf r :shape))
         (unbound (getf r :unbound))
         (named (lambda (s) (find-symbol s "CL-XML-VOCABULARIES/TEST")))
         (allowed (mapcar named +facility-binding-allowed-unbound+)))
    ;; a scan that reads nothing finds nothing (the specials guard's lesson)
    (check "facility-binding guard read the pins' file whole, every DEFUN"
           '(nil nil t t)
           (list (getf r :early) (mapcar #'car (getf r :unread))
                 (>= (getf r :defs) 1000) (>= (length pins) 900))
           :test #'equal)
    (check "facility-binding guard found internal record of 2026-11-26's census in the shape (at least 183 bound pins)"
           t (>= (count-if (lambda (p) (and (member p shape) (member p (getf r :binds)))) pins) 183))
    (check "every pin that compares an XQuery front end's IR binds the update facility's state"
           '() (loop for (pin kind) in unbound
                     unless (member pin allowed)
                       collect (format nil "~a — ~(~a~) ~a" pin (first kind) (second kind)))
           :test #'equal)
    (check "every pin whose IR the walk cannot see binds the update facility's state"
           '() (loop for (name why) in +facility-binding-indirect-pins+
                     for pin = (funcall named name)
                     unless (and pin (member pin pins) (member pin (getf r :binds)))
                       collect (format nil "~a — ~a" name why))
           :test #'equal)
    (check "no pin is allowed to compare an XQuery front end's IR unbound (the allowance empty)"
           '() +facility-binding-allowed-unbound+
           :test #'equal)))

(defun %gate-image-extension-reach (&optional (file "test/xqueryx-tests.lisp"))
  "FILE's pins as the gate image runs them, read from source (a path under
   the system's source directory, or an absolute one), as a plist:
   :RUNNER-PINS the DEFUNs %RUN-XQUERYX-TESTS calls, in order;
   :EXTENSION-PINS QT4-EXTENSION-PINS:+PINS+, the child suite's;
   :LEAKS ((PIN . ROUTE) …) for each runner pin whose body reaches a +PINS+
   pin through FILE's DEFUNs, ROUTE the DEFUNs from it to that pin; :DEFS
   the DEFUNs read; :EARLY true when reading FILE stopped early. A DEFUN's
   edges are every symbol in its body naming a DEFUN of FILE — a call, #'F
   or a quoted name alike; a pin's name in a STRING, handed to a child
   image, is not one: that call runs in the child."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies))
        (defs (make-hash-table))
        (callers (make-hash-table))
        (next (make-hash-table)))
    (multiple-value-bind (forms early) (%source-forms (merge-pathnames file root))
      (dolist (f forms)
        (when (and (consp f) (eq (first f) 'defun) (symbolp (second f)))
          (setf (gethash (second f) defs) (cddr f))))
      (maphash (lambda (name def)
                 (let ((seen (make-hash-table)))
                   (labels ((walk (x)
                              (cond ((and (symbolp x) x (gethash x defs) (not (gethash x seen)))
                                     (setf (gethash x seen) t)
                                     (push name (gethash x callers)))
                                    ((consp x) (walk (car x)) (walk (cdr x))))))
                     (walk def))))
               defs)
      (let* ((runner (gethash (find-symbol "%RUN-XQUERYX-TESTS" "CL-XML-VOCABULARIES/TEST") defs))
             (pins (loop for f in (rest runner)
                         when (and (consp f) (gethash (first f) defs)) collect (first f)))
             (extension (%fb-extension-pins (merge-pathnames "test/qt4-extension-pins.lisp" root)))
             (queue (copy-list extension)))
        ;; backwards from the child suite's pins: NEXT is each caller's next
        ;; step towards one
        (dolist (p extension) (setf (gethash p next) :pin))
        (loop while queue
              do (let ((callee (pop queue)))
                   (dolist (caller (gethash callee callers))
                     (unless (gethash caller next)
                       (setf (gethash caller next) callee)
                       (setf queue (nconc queue (list caller)))))))
        (list :runner-pins pins
              :extension-pins extension
              :leaks (loop for p in pins
                           when (gethash p next)
                             collect (cons p (loop for n = p then (gethash n next)
                                                   collect n
                                                   until (eq (gethash n next) :pin))))
              :defs (hash-table-count defs)
              :early early)))))

(defun test-guard-gate-image-extension-pins (&optional (file "test/xqueryx-tests.lisp"))
  "Guard — the gate image stays free of the QT4 extensions by its pins'
   order and calls, read from source (internal record of 2026-11-27, decision of 2026-11-26; internal record of 2026-11-26
   R3). TEST-PLAN-0214-QT4-EXTENSIONS-ABSENT proves none of the optional
   extension systems loaded in xqueryx-tests' image (decision of 2026-11-12), but only
   for what ran before it, and only for a load: so (a) it is the LAST pin
   %RUN-XQUERYX-TESTS calls — internal record of 2026-11-26 found eight pins run after it, one
   loading the update facility unseen — and (b) no pin %RUN-XQUERYX-TESTS
   calls reaches a pin of the child suite qt4-extension-pins
   (QT4-EXTENSION-PINS:+PINS+, the pins that load an extension) through
   FILE's DEFUNs — internal record of 2026-11-26's X4 site called internal record of 2026-11-24's pin, which loads
   the update facility. Each failure names the pin, and for (b) its route.
   Like TEST-GUARD-FACILITY-BINDING it reads FILE alone: a pin defined in
   another file is not followed.

   Falsify it by moving (test-plan-0214-qt4-extensions-absent) earlier in
   %RUN-XQUERYX-TESTS (a), or by adding to it a pin that calls
   TEST-PLAN-0501-XQUERYX-GAPS (b) (internal record of 2026-11-27 S3): that check alone goes
   red, naming it."
  (format t "~%--- Guard: the gate image's pins call no extension pin; the absence pin last ---~%")
  (let* ((r (%gate-image-extension-reach file))
         (pins (getf r :runner-pins))
         (absence (find-symbol "TEST-PLAN-0214-QT4-EXTENSIONS-ABSENT" "CL-XML-VOCABULARIES/TEST")))
    ;; a scan that reads nothing finds nothing (the specials guard's lesson)
    (check "gate-image extension guard read the pins' file whole and both pin lists"
           '(nil t t t)
           (list (getf r :early) (>= (getf r :defs) 1000) (>= (length pins) 800)
                 (>= (length (getf r :extension-pins)) 40))
           :test #'equal)
    (check "TEST-PLAN-0214-QT4-EXTENSIONS-ABSENT is the last pin %RUN-XQUERYX-TESTS runs (none after it)"
           '() (if (and absence (member absence pins))
                   (mapcar #'symbol-name (rest (member absence pins)))
                   (list "TEST-PLAN-0214-QT4-EXTENSIONS-ABSENT is not called"))
           :test #'equal)
    (check "no pin the gate image runs calls a pin of the qt4-extension-pins suite"
           '() (loop for (pin . route) in (getf r :leaks)
                     collect (format nil "~a — ~{~a~^ → ~}" pin route))
           :test #'equal)))

(defun %direct-load-census (path)
  "The census at PATH (internal record of 2026-11-27's, as internal record of 2026-11-28 and internal record of 2026-12-02 re-ran it) as
   ((CLASS FILE TEXT) …), one per entry of its body: a line CLASS FILE:LINE
   followed by a line of fourteen spaces and the occurrence's text, cut to
   117 characters and \"...\" past 120. Its header's lines are not entries."
  (let ((lines (with-open-file (in path :external-format '(:utf-8 :replacement #\?))
                 (loop for line = (read-line in nil) while line collect line)))
        (indent (make-string 14 :initial-element #\Space)))
    (loop for (line next) on lines
          for match = (nth-value 1 (cl-ppcre:scan-to-strings "^([A-Z][A-Z-]*) +(\\S+):\\d+ " line))
          when (and match next (eql 0 (search indent next)))
            collect (list (aref match 0) (aref match 1)
                          (string-trim '(#\Space #\Tab #\Return #\Page) next)))))

(defun %direct-load-scan (&key (root (asdf:system-source-directory :cl-xml-vocabularies))
                               (census "docs/investigations/plan-0616/census.txt")
                               (directories '("test/" "tools/" "xforms/tools/")))
  "Every direct ASDF / Quicklisp load in DIRECTORIES under ROOT, judged
   against the CENSUS (a path under ROOT), as a plist: :ENTRIES the census's
   entries of a justified class; :FILES the .lisp files read; :OCCURRENCES
   the lines that load; :HELPER (\"FILE:LINE\" …) those inside test/harness.lisp's
   (DEFUN LOAD-WITHOUT-RELOAD …), the helper's own load; :UNJUSTIFIED
   (\"FILE:LINE  TEXT\" …) the rest that no entry carries. An OCCURRENCE is
   a line the census's regex matches (ASDF:LOAD-SYSTEM, ASDF:OPERATE,
   QL:QUICKLOAD, ASDF:OOS, QUICKLOAD, 'ASDF:LOAD-OP, ASDF:REQUIRE-SYSTEM, in
   lower case) or a spelling it misses: ASDF::LOAD-SYSTEM and its kin,
   ASDF:MAKE, UIOP:SYMBOL-CALL of an ASDF or Quicklisp load, FIND-SYMBOL of
   its name, CL:REQUIRE of a module that is not a contrib (SB-…, ASDF,
   UIOP). An entry JUSTIFIES an occurrence of its file when its class is one
   internal record of 2026-11-27's census justifies — GUARDED, SUBJECT, CHILD, CHILD-STRING,
   LAUNCHER, OBJECT, COMMENT — and its text is the line's, whole or (cut)
   its first 117 characters; each entry justifies one occurrence. CONVERT
   (now a LOAD-WITHOUT-RELOAD call), REQUIRE and HELPER justify nothing."
  (let* ((root (truename root))
         (classes '("GUARDED" "SUBJECT" "CHILD" "CHILD-STRING" "LAUNCHER" "OBJECT" "COMMENT"))
         (scanner (cl-ppcre:create-scanner
                   (concatenate 'string
                                "asdf:load-system|asdf:operate|ql:quickload|asdf:oos|quickload|'asdf:load-op|asdf:require-system"
                                "|asdf::(?:load-system|require-system|operate|oos)|asdf:make[ )]"
                                "|symbol-call\\s+[:'#\"]*(?:asdf|ASDF|ql|QL|quicklisp|QUICKLISP)\"?\\s+[:'#\"]*"
                                "(?:load-system|LOAD-SYSTEM|require-system|REQUIRE-SYSTEM|operate|OPERATE|oos|OOS|make|MAKE|quickload|QUICKLOAD)\\b"
                                "|find-symbol\\s+\"(?:LOAD-SYSTEM|REQUIRE-SYSTEM|OPERATE|OOS|MAKE|QUICKLOAD)\""
                                "|\\((?:cl:)?require\\s+[:'#\"]*(?!sb-|asdf\\b|uiop\\b)[a-zA-Z]")))
         (entries (remove-if-not (lambda (e) (member (first e) classes :test #'string=))
                                 (%direct-load-census (merge-pathnames census root))))
         (open (make-hash-table :test #'equal))
         (files 0) (occurrences 0) (helper '()) (unjustified '()))
    (dolist (e entries)
      (push (third e) (gethash (second e) open)))
    (dolist (directory directories)
      (dolist (path (sort (mapcar #'namestring
                                  (directory (merge-pathnames (concatenate 'string directory "**/*.lisp") root)
                                             :resolve-symlinks nil))
                          #'string<))
        (let ((file (enough-namestring path root)) (top ""))
          (incf files)
          (with-open-file (in path :external-format '(:utf-8 :replacement #\?))
            (loop for line = (read-line in nil)
                  for n from 1
                  while line
                  do (when (and (plusp (length line)) (char= (char line 0) #\())
                       (setf top line))
                     (when (cl-ppcre:scan scanner line)
                       (incf occurrences)
                       (let* ((text (string-trim '(#\Space #\Tab #\Return #\Page) line))
                              (entry (find-if (lambda (code)
                                                (or (string= code text)
                                                    (and (= (length code) 120)
                                                         (eql 117 (search "..." code :from-end t))
                                                         (eql 0 (search (subseq code 0 117) text)))))
                                              (gethash file open))))
                         (cond ((and (string= file "test/harness.lisp")
                                     (eql 0 (search "(defun load-without-reload " top)))
                                (push (format nil "~a:~d" file n) helper))
                               (entry
                                (setf (gethash file open) (remove entry (gethash file open) :count 1)))
                               (t
                                (push (format nil "~a:~d  ~a" file n
                                              (if (> (length text) 120) (concatenate 'string (subseq text 0 117) "...") text))
                                      unjustified))))))))))
    (list :entries (length entries) :files files :occurrences occurrences
          :helper (nreverse helper) :unjustified (nreverse unjustified))))

(defun test-guard-direct-loads ()
  "Guard — no direct ASDF / Quicklisp load in test/, tools/ or xforms/tools/
   outside the classes the census justifies (internal record of 2026-12-02, decision of 2026-11-28;
   internal record of 2026-11-28 R2). A load of an absent system from a running image goes
   through LOAD-WITHOUT-RELOAD (test/harness.lisp; tools/load-without-reload.lisp
   for a LOADed file), which reloads no system already loaded: ASDF 3.3.1's
   REQUIRE-SYSTEM and LOAD-SYSTEM do (internal record of 2026-11-27 F3, internal record of 2026-11-28 F1). Every
   other load site is a case the census justifies by its class — guarded,
   a pin's subject, a child image's code or a printed command, a launcher,
   an operation object, a comment — and the census
   (internal record of 2026-12-02, internal record of 2026-11-27's re-run) is the
   guard's only list: %DIRECT-LOAD-SCAN reads it and the tree, and a line
   that loads which no entry of its file carries fails here, named. The
   helper's own LOAD-SYSTEM is excepted by its form.

   A NEW SITE: call the helper; or, when it is one of the justified kinds,
   re-run the census (a plan's census, its classes internal record of 2026-11-27's) and point
   %DIRECT-LOAD-SCAN's CENSUS at it.

   Falsify it by planting (asdf:load-system \"cl-xml-vocabularies/corpora\")
   in a tools/ file, or a second copy of a GUARDED line in its own file
   (internal record of 2026-12-02 S3): that line goes red, named."
  (format t "~%--- Guard: no direct ASDF / Quicklisp load outside the census's justified classes ---~%")
  (let ((r (%direct-load-scan)))
    ;; a scan that reads nothing finds nothing (the specials guard's lesson)
    (check "direct-load guard read the census and the tree (at least 150 justified entries, 150 loads)"
           '(t t) (list (>= (getf r :entries) 150) (>= (getf r :occurrences) 150))
           :test #'equal)
    (check "the helper's own load found once, in test/harness.lisp's LOAD-WITHOUT-RELOAD"
           1 (length (getf r :helper)))
    (check "no direct ASDF / Quicklisp load in test/, tools/ or xforms/tools/ outside the census's justified classes"
           '() (getf r :unjustified)
           :test #'equal)))

(defun test-guard-fixture-uri-sites ()
  "Guard — no new fixture-URI site outside the one rule (internal record of 2026-12-17, internal record of 2026-12-17
   Q5): every row of tools/fixture-uri-sites.lisp's GUARDED classes
   (uri-concat, native-href, uri-strip, tmp, name-compare — a file URI or a
   temporary directory built the POSIX way in test/, tools/ or xforms/test/,
   found by code-query) is named in data/fixture-uri-sites.sexp with why, and
   every named entry is still a row; href-slot rows are counted, advisory.
   The guard first sees a PLANTED tree: a (concatenate 'string \"file://\" p)
   with an empty list is one unnamed row, and an entry for a site that is not
   there is one stale entry."
  (format t "~%--- Guard: fixture-URI sites outside the one rule (internal record of 2026-12-17) ---~%")
  (load-without-reload "cl-xml-vocabularies/code-dom")
  (unless (find-package "FIXTURE-URI-SITES")
    (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/fixture-uri-sites.lisp")))
  (let ((check (find-symbol "CHECK" "FIXTURE-URI-SITES"))
        (plant (merge-pathnames (format nil "cxv-1161-plant-~d/" (random 1000000)) (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (ensure-directories-exist (merge-pathnames "test/" plant))
           (ensure-directories-exist (merge-pathnames "data/" plant))
           (with-open-file (o (merge-pathnames "test/planted.lisp" plant) :direction :output :if-exists :supersede)
             (write-string "(defun planted-uri (p) (concatenate 'string \"file://\" p))" o))
           (with-open-file (o (merge-pathnames "data/fixture-uri-sites.sexp" plant) :direction :output :if-exists :supersede)
             (write-string "(:kept ((:tmp \"test/gone.lisp\" \"GONE\" \"\\\"/tmp\\\"\" \"planted: no such site\")))" o))
           (multiple-value-bind (unnamed stale) (funcall check plant)
             (check "fixture-URI guard sees a planted `file://' + a path (one unnamed row) and a planted entry with no site (one stale)"
                    '(1 1 :uri-concat) (list (length unnamed) (length stale) (first (first unnamed))))))
      (uiop:delete-directory-tree plant :validate t :if-does-not-exist :ignore))
    (multiple-value-bind (unnamed stale advisory rows)
        (funcall check (asdf:system-source-directory :cl-xml-vocabularies))
      (format t "~&  fixture-uri-sites: ~d rows, ~d guarded and named, ~d href-slot (advisory)~%"
              (length rows) (- (length rows) advisory (length unnamed)) advisory)
      (dolist (r unnamed)
        (format t "~&    UNNAMED ~(~a~) ~a:~d ~a ~a~%" (first r) (second r) (third r) (fourth r) (sixth r)))
      (dolist (e stale)
        (format t "~&    STALE ~s~%" e))
      (check "every guarded fixture-URI site in test/, tools/ and xforms/test/ is named in data/fixture-uri-sites.sexp (FN::PATH-TO-FILE-URI / FN::PARSE-FILE-URI otherwise)"
             nil (mapcar (lambda (r) (list (first r) (second r) (third r))) unnamed))
      (check "every entry of data/fixture-uri-sites.sexp is still a site" nil stale))))

;;; ---- every child suite with the harness carries registered records or is listed (internal record of 2026-12-07) ----

(defun %child-census-forms ()
  "tools/verify-everything.lisp's top-level forms, (values FORMS EARLY) as
   %SOURCE-FORMS reads them: what TEST-GUARD-CHILD-SUITE-CASE-RECORDS's
   census reads (internal record of 2026-12-07). A function of its own so a falsification arm
   can plant a call site with one redefinition."
  (%source-forms (merge-pathnames "tools/verify-everything.lisp"
                                  (asdf:system-source-directory :cl-xml-vocabularies))))

(defun %census-named-p (x name)
  "True when X is a symbol named NAME, in whatever package the census read it."
  (and x (symbolp x) (string= (symbol-name x) name)))

(defun %census-value (x env)
  "X's value as the code states it: a string, keyword, number, NIL or T is
   itself; a quoted form its datum; a variable ENV binds its binding; any
   other form :UNKNOWN."
  (cond ((or (null x) (eq x t) (stringp x) (keywordp x) (numberp x)) x)
        ((and (consp x) (%census-named-p (first x) "QUOTE")) (second x))
        ((symbolp x) (let ((b (assoc x env))) (if b (cdr b) :unknown)))
        (t :unknown)))

(defun %census-bind (pattern value env)
  "ENV with PATTERN — a variable, or a destructuring tree as DOLIST, LOOP
   FOR … IN and DESTRUCTURING-BIND take it (&OPTIONAL read past) — bound to
   VALUE's parts; a part of an :UNKNOWN value is :UNKNOWN."
  (cond ((null pattern) env)
        ((symbolp pattern) (acons pattern value env))
        ((not (consp pattern)) env)
        ((%census-named-p (car pattern) "&OPTIONAL") (%census-bind (cdr pattern) value env))
        (t (let ((known (and (listp value) value)))
             (%census-bind (cdr pattern) (if (listp value) (cdr known) :unknown)
                           (%census-bind (car pattern) (if (listp value) (car known) :unknown)
                                         env))))))

(defun %child-suite-sites (forms)
  "(values SITES CALLERS DEFUNS) of FORMS (%CHILD-CENSUS-FORMS): every
   RUN-SUITE-IN-CHILD / RUN-SUITE-IN-CHILD-RETRYING call, as a plist —
   :RUNNER, :LABEL (the enclosing RUN-SUITE-FN's, else NIL), :OWNER (the
   top-level DEFUN holding it), :CHILD (-RETRYING's own label), :FILE,
   :PACKAGE, :SYSTEMS — its arguments as the code states them
   (%CENSUS-VALUE): a variable bound by DOLIST, LOOP FOR … IN or
   DESTRUCTURING-BIND over a quoted list is walked once per element, an IF,
   WHEN or UNLESS on a value so known takes its branch, so a list of suites
   yields one site per suite; an argument the code does not state is
   :UNKNOWN. CALLERS: (LABEL . SYMBOL-NAMES) of each RUN-SUITE-FN with a
   stated label, the names its body mentions; DEFUNS: (NAME .
   SYMBOL-NAMES) of each top-level DEFUN."
  (let ((sites '()) (callers '()) (defuns '()))
    (labels ((names (tree)
               (let ((out '()))
                 (labels ((w (x) (cond ((and x (symbolp x)) (pushnew (symbol-name x) out :test #'string=))
                                       ((consp x) (w (car x)) (w (cdr x))))))
                   (w tree))
                 out))
             (walk-all (xs env label owner)
               (loop for y on xs while (consp y) do (walk (car y) env label owner)))
             (walk (x env label owner)
               (when (consp x)
                 (let ((head (first x)))
                   (cond
                     ((%census-named-p head "QUOTE"))
                     ((%census-named-p head "RUN-SUITE-FN")
                      (let ((l (%census-value (second x) env)))
                        (when (stringp l) (push (cons l (names (cddr x))) callers))
                        (walk-all (cddr x) env (if (stringp l) l label) owner)))
                     ((or (%census-named-p head "RUN-SUITE-IN-CHILD")
                          (%census-named-p head "RUN-SUITE-IN-CHILD-RETRYING"))
                      (let* ((retrying (%census-named-p head "RUN-SUITE-IN-CHILD-RETRYING"))
                             (args (if retrying (cddr x) (cdr x))))
                        (push (list :runner (symbol-name head) :label label :owner owner
                                    :child (and retrying (%census-value (second x) env))
                                    :file (%census-value (first args) env)
                                    :package (%census-value (second args) env)
                                    :systems (%census-value (third args) env))
                              sites)
                        (walk-all (cdr x) env label owner)))
                     ((and (%census-named-p head "DOLIST") (consp (second x)))
                      (let ((v (%census-value (second (second x)) env)))
                        (if (listp v)
                            (dolist (e v)
                              (walk-all (cddr x) (%census-bind (first (second x)) e env) label owner))
                            (walk-all (cddr x) env label owner))))
                     ((%census-named-p head "LOOP")
                      (let ((in (position-if (lambda (s) (%census-named-p s "IN")) x)))
                        (if (and in (>= in 3) (%census-named-p (nth (- in 2) x) "FOR"))
                            (let ((v (%census-value (nth (1+ in) x) env))
                                  (body (nthcdr (+ in 2) x)))
                              (if (listp v)
                                  (dolist (e v)
                                    (walk-all body (%census-bind (nth (1- in) x) e env) label owner))
                                  (walk-all body env label owner)))
                            (walk-all (cdr x) env label owner))))
                     ((%census-named-p head "DESTRUCTURING-BIND")
                      (walk-all (cdddr x) (%census-bind (second x) (%census-value (third x) env) env)
                                label owner))
                     ((and (or (%census-named-p head "IF") (%census-named-p head "WHEN")
                               (%census-named-p head "UNLESS"))
                           (not (eq (%census-value (second x) env) :unknown)))
                      (let ((true (%census-value (second x) env)))
                        (cond ((%census-named-p head "IF")
                               (walk (if true (third x) (fourth x)) env label owner))
                              ((eq (not true) (%census-named-p head "UNLESS"))
                               (walk-all (cddr x) env label owner)))))
                     ((and (%census-named-p head "DEFUN") (symbolp (second x)))
                      (push (cons (symbol-name (second x)) (names (cdddr x))) defuns)
                      (walk-all (cdddr x) env label (symbol-name (second x))))
                     (t (walk-all x env label owner)))))))
      (dolist (f forms) (walk f '() nil nil)))
    (values (nreverse sites) callers defuns)))

(defun %child-site-labels (site callers defuns)
  "The suite labels SITE (%CHILD-SUITE-SITES) runs under: its enclosing
   RUN-SUITE-FN's; else each RUN-SUITE-FN whose body names its DEFUN (#'F, a
   call), followed up through the DEFUNs that name it, four levels at most."
  (or (and (getf site :label) (list (getf site :label)))
      (let ((labels '()) (seen '()))
        (labels ((up (name depth)
                   (unless (or (null name) (> depth 4) (member name seen :test #'string=))
                     (push name seen)
                     (loop for (label . names) in callers
                           when (member name names :test #'string=)
                             do (pushnew label labels :test #'string=))
                     (loop for (caller . names) in defuns
                           when (and (string/= caller name) (member name names :test #'string=))
                             do (up caller (1+ depth))))))
          (up (getf site :owner) 0))
        (sort labels #'string<))))

(defun %system-holds-harness-p (name)
  "True when the ASDF system NAME has test/harness.lisp (this checkout's) as
   a component: the system whose load puts the harness's package, and so
   CALL-COLLECTING-CASE-SETS, in an image."
  (let ((system (asdf:find-system name nil))
        (harness (asdf:system-relative-pathname :cl-xml-vocabularies "test/harness.lisp")))
    (labels ((holds (c)
               (or (and (typep c 'asdf:source-file)
                        (uiop:pathname-equal (asdf:component-pathname c) harness))
                   (and (typep c 'asdf:parent-component)
                        (some #'holds (asdf:component-children c))))))
      (and system (holds system) t))))

(defun %child-image-harness (systems)
  "The system of SYSTEMS' transitive closure (SYSTEMS themselves included,
   %SYSTEM-CLOSURE) that holds the harness, or NIL: a child that loads
   SYSTEMS has the harness's package when its entry runs — the test
   %CHILD-COMMAND's collector makes — exactly when this is not NIL."
  (find-if #'%system-holds-harness-p
           (remove-duplicates (append (mapcar #'string-downcase systems)
                                      (mapcan #'%system-closure systems))
                              :test #'string=)))

(defun %case-register-suites ()
  "The suite labels heading rows of the tracked case register
   (READ-CASE-REGISTER): the suites whose records the register expects, so
   which must arrive. A function of its own for a falsification arm."
  (sort (remove-duplicates (mapcar #'first (read-case-register)) :test #'string=)
        #'string<))

(defun %suites-without-case-outcomes-read (forms)
  "+SUITES-WITHOUT-CASE-OUTCOMES+ as its DEFPARAMETER among FORMS
   (%CHILD-CENSUS-FORMS) states it, a list of labels, or :UNKNOWN. Read from
   the code, as the census is; a function of its own for a falsification
   arm."
  (let ((f (find-if (lambda (f)
                      (and (consp f) (%census-named-p (first f) "DEFPARAMETER")
                           (%census-named-p (second f) "+SUITES-WITHOUT-CASE-OUTCOMES+")))
                    forms)))
    (if f (%census-value (third f) '()) :unknown)))

(defun %child-suite-case-scan ()
  "The child-suite census and its verdicts (internal record of 2026-12-07), as a plist: :EARLY
   true when verify-everything.lisp's reading stopped early; :ROWS, one per
   call site and suite label, (LABEL SITE HARNESS VERDICT) — SITE the call
   site in words, HARNESS the system that puts the harness in the child's
   image or NIL, VERDICT one of \"registered\" (the case register has rows
   under LABEL: its records must arrive), \"listed\" (in
   +SUITES-WITHOUT-CASE-OUTCOMES+: the parent asks for none),
   \"no harness\" (its child cannot collect) or \"NEITHER\"; :UNRESOLVED the
   sites whose file, systems or label the code does not state; :LISTED and
   :REGISTERED the two lists read; :UNGUARDED the rows NEITHER; :UNCARRIABLE
   the registered rows whose child has no harness; :BOTH the rows both
   registered and listed."
  (multiple-value-bind (forms early) (%child-census-forms)
    (multiple-value-bind (sites callers defuns) (%child-suite-sites forms)
      (let ((listed (%suites-without-case-outcomes-read forms))
            (registered (%case-register-suites))
            (rows '()) (unresolved '()))
        (dolist (site sites)
          (let* ((labels (%child-site-labels site callers defuns))
                 (systems (getf site :systems))
                 (words (format nil "~a~@[ ~s~] of ~s~@[ in ~a~]"
                                (getf site :runner) (getf site :child) (getf site :file)
                                (getf site :owner))))
            (if (or (null labels) (not (stringp (getf site :file)))
                    (not (and (listp systems) (every #'stringp systems))))
                (push words unresolved)
                (let ((harness (%child-image-harness systems)))
                  (dolist (label labels)
                    (let ((reg (member label registered :test #'string=))
                          (lis (and (listp listed) (member label listed :test #'string=))))
                      (push (list label words harness
                                  (cond ((not harness) "no harness")
                                        ((and reg lis) "registered and listed")
                                        (reg "registered")
                                        (lis "listed")
                                        (t "NEITHER")))
                            rows)))))))
        (setf rows (nreverse rows))
        (flet ((named (verdict-test)
                 (loop for (label words harness verdict) in rows
                       when (funcall verdict-test label harness verdict)
                         collect (format nil "~a — ~a" label words))))
          (list :early early :forms (length forms) :rows rows
                :unresolved (nreverse unresolved) :listed listed :registered registered
                :unguarded (named (lambda (l h v) (declare (ignore l h)) (string= v "NEITHER")))
                :uncarriable (named (lambda (l h v) (declare (ignore v))
                                      (and (not h) (member l registered :test #'string=))))
                :both (named (lambda (l h v) (declare (ignore l h))
                               (string= v "registered and listed")))))))))

(defun test-guard-child-suite-case-records ()
  "Guard — no child suite silently drops or adds case records (internal record of 2026-12-07;
   internal record of 2026-12-07's question 2). Every RUN-SUITE-IN-CHILD / -RETRYING call site
   of tools/verify-everything.lisp whose child image holds the test harness
   — the image where %CHILD-COMMAND's collector, CALL-COLLECTING-CASE-SETS,
   runs and carries the suite's case sets back — is EITHER expected to carry
   them (the case register, test/case-register.sexp, has rows under its suite
   label) OR named in +SUITES-WITHOUT-CASE-OUTCOMES+ (its parent asks for
   none). One that is neither is red, named with its call site: a new child
   suite would add records no registration names (qt4-extension-pins would
   have: 17 pin sets, 59 findings). A registered suite whose child has no
   harness is red too: its records cannot arrive (internal record of 2026-12-07's move of scxml
   dropped 47).

   THE CENSUS IS THE CODE'S (%CHILD-SUITE-CASE-SCAN): the call sites and
   their arguments read from verify-everything.lisp, a suite list walked per
   suite, each site's label from its RUN-SUITE-FN or the one naming its
   DEFUN; the harness from the transitive ASDF closure of the SYSTEMS
   argument (the system holding test/harness.lisp). It never follows a
   child's calls, so a suite whose pins are another file's functions
   (qt4-extension-pins) is seen by what its image holds. Not seen: a child
   FILE that loads the test system at its own load, not through SYSTEMS (no
   child file does, internal record of 2026-12-07 S1).

   Falsify it by redefining %CASE-REGISTER-SUITES without scxml (arm A),
   %SUITES-WITHOUT-CASE-OUTCOMES-READ without qt4-extension-pins (arm B), or
   %CHILD-CENSUS-FORMS with a planted RUN-SUITE-FN over RUN-SUITE-IN-CHILD
   with the test system (arm C) (internal record of 2026-12-07 S2): the verdict check alone goes
   red, naming the suite."
  (format t "~%--- Guard: every child suite with the harness carries registered case records or is listed ---~%")
  (let ((r (%child-suite-case-scan)))
    (dolist (row (getf r :rows))
      (destructuring-bind (label words harness verdict) row
        (format t "  child ~a: ~a [harness ~a] — ~a~%" label words (or harness "none") verdict)))
    ;; a scan that reads nothing finds nothing (the specials guard's lesson)
    (check "child-suite case-records guard read verify-everything.lisp whole, its list and the register; every call site's file, systems and label stated (at least 15 children)"
           '(nil t t t ())
           (list (getf r :early) (>= (length (getf r :rows)) 15)
                 (and (consp (getf r :listed)) t) (>= (length (getf r :registered)) 10)
                 (getf r :unresolved))
           :test #'equal)
    (check "every child suite whose image holds the harness is registered in the case register or named in +SUITES-WITHOUT-CASE-OUTCOMES+"
           '() (getf r :unguarded)
           :test #'equal)
    (check "no registered child suite lacks the harness, and none is both registered and listed"
           '(() ()) (list (getf r :uncarriable) (getf r :both))
           :test #'equal)))

(defvar *compile-heap-marks* nil
  "(LABEL . BYTES) of each %COMPILE-HEAP-MARK the generated file of %COMPILE-HEAP-GROWTH
   reached while it compiled, the latest first.")

(defun %compile-heap-mark (label)
  "Called at compile time by the generated file: the live heap after a full collection, filed
   under LABEL in *COMPILE-HEAP-MARKS*."
  (sb-ext:gc :full t)
  (push (cons label (cl-xml-vocabularies/host:dynamic-usage)) *compile-heap-marks*))

(defun %compile-heap-growth (n &key (hooked t))
  "The live heap's growth, in MB, over the COMPILE-FILE of a generated file of N small DEFUNs,
   each holding HANDLER-CASEs (dynamic-extent regions: what the dumper's EQ-TABLE kept, internal record of 2026-12-07),
   compiled through CALL-RELEASING-DUMPED-COMPONENTS when HOOKED, bare otherwise. Measured from
   inside the compile — a mark after the first form and one after the last, each after a full
   collection — because what the file compiler holds is let go when COMPILE-FILE returns. The
   file and its FASL are temporary."
  (let* ((dir (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "plan-0868-heap-~d/" (random 1000000 (make-random-state t)))
                                (uiop:temporary-directory))))
         (source (merge-pathnames "generated.lisp" dir))
         (fasl (merge-pathnames "generated.fasl" dir))
         (*compile-heap-marks* '()))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (with-open-file (s source :direction :output :if-exists :supersede)
             (with-standard-io-syntax
               (format s "(in-package #:cl-user)~%")
               (format s "(eval-when (:compile-toplevel) (cl-xml-vocabularies/test::%compile-heap-mark :start))~%")
               ;; internal record of 2026-12-07's reproduction's form (its repro/make-repro.py): HANDLER-CASEs
               ;; in a loop and around a closure, NIL constants
               (dotimes (k n)
                 (format s "(defun plan-0868-heap-~d (x)~%  (let ((acc '()))~%    (dotimes (k 5) (push (handler-case (parse-integer (format nil \"~~a~~a\" x k)) (error (e) (princ-to-string e))) acc))~%    (handler-case (list acc (reverse acc) (length acc) (mapcar (lambda (y) (list y x)) acc)) (error () nil))))~%" k))
               (format s "(eval-when (:compile-toplevel) (cl-xml-vocabularies/test::%compile-heap-mark :end))~%")))
           (let ((compile (lambda ()
                            (let ((*compile-verbose* nil) (*compile-print* nil))
                              (handler-bind ((warning #'muffle-warning))
                                (compile-file source :output-file fasl))))))
             (if hooked (call-releasing-dumped-components compile) (funcall compile)))
           (let ((start (cdr (assoc :start *compile-heap-marks*)))
                 (end (cdr (assoc :end *compile-heap-marks*))))
             (and start end (/ (- end start) 1048576.0))))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defun test-guard-compile-heap-hook-engaged ()
  "Guard — the test module's compile-heap hook stays engaged (internal record of 2026-12-07, decision of 2026-12-07;
   internal record of 2026-12-07's Q2). CALL-RELEASING-DUMPED-COMPONENTS (test/compile-heap.lisp) finds every SBCL
   internal it needs by name and, missing one, calls the compile bare: so an SBCL upgrade that
   renames one would silently give back what internal record of 2026-12-07 took out of the file compiler's heap —
   SBCL 2.6.9 keeps every compiled component's IR to the end of the file, and xqueryx-tests'
   2,600 forms killed the gate's 3,072 MB heap. Two checks:
   (a) every entry of *COMPILE-HEAP-INTERNALS* — the hook's own list — is found, the missing ones
       named in the failure;
   (b) the live heap grows by less than 24 MB over the compile of a generated file of 300
       HANDLER-CASE defuns (internal record of 2026-12-07's reproduction's form) through the hook. Measured on SBCL
       2.6.9 x86-64 Linux (internal record of 2026-12-07 s4-guard.txt): 1.5 MB hooked, 97.9 MB bare, deterministic;
       arm64 holds more bare (internal record of 2026-12-07: both holders), so the bound parts the two on either chip.
   Falsify it with one redefinition each (internal record of 2026-12-07 instruments/arm-guard-*.lisp): the hook
   calling its thunk bare reds (b); an entry renamed reds (a), naming it, and (b), the hook then
   stepping aside."
  (format t "~%--- Guard: the compile-heap hook is engaged (every internal found; the heap stays flat) ---~%")
  (let ((missing (compile-heap-internals-missing)))
    (format t "  internals: ~d named, ~:[all found~;missing ~:*~{~a~^, ~}~]~%"
            (length *compile-heap-internals*) missing)
    (check "compile-heap hook: every SBCL internal it names is found (test/compile-heap.lisp *COMPILE-HEAP-INTERNALS*)"
           '() missing :test #'equal))
  (let ((growth (%compile-heap-growth 300)))
    (format t "  live-heap growth over 300 generated HANDLER-CASE defuns, through the hook: ~,1f MB (bound 24)~%"
            growth)
    (check "compile-heap hook: the live heap grows by less than 24 MB over 300 HANDLER-CASE defuns compiled through it"
           t (and growth (< growth 24)))))

;;; Guard — every function test/ and tools/ encapsulate is defined at the
;;; encapsulation (internal record of 2026-12-07, decision of 2026-12-07): SB-INT:ENCAPSULATE defines
;;; a name it is given, so a pin cannot notice its door's removal.
(defparameter +encapsulation-computed-sites+
  '(("test/harness.lisp" "call-with-unicode-pack-cells" "canonical"
     "TEXT:CANONICAL-UNICODE-VERSION, found by name in the text package at run time (the harness loads where it is absent); internal record of 2026-12-08 slice 3")
    ("test/engine-gaps.lisp" "%p704-calls" "fn"
     "refuses an unbound name itself: (when (fboundp fn) ...) answers NIL; its one caller passes a variable")
    ("test/gate-results-tests.lisp" "seed-launch-cells" "clone"
     "%CLONE-TREE, found by name in the verify package at run time (%VERIFY)")
    ("test/gate-results-tests.lisp" "saxon-processor-cells" "libraries"
     "found by name at run time; the cell runs only when it is found and MAKER is fbound, and says UNREACHED otherwise")
    ("test/gate-results-tests.lisp" "saxon-processor-cells" "maker"
     "found by name at run time, guarded by (fboundp maker)")
    ("test/streaming-census.lisp" "call-with-census-counting" "fn"
     "the names of +CENSUS-ENCAPSULATIONS+, a literal table in the same file")
    ("test/xqueryx-tests.lisp" "test-plan-0188-qt3-warm-one-time-state" "warm"
     "the seven QT3-WARM- names of a literal list in the same DEFUN")
    ("test/xqueryx-tests.lisp" "test-xquery-reader-pg3-child-seam" "child"
     "FIND-SYMBOL of RUN-SUITE-IN-CHILD in CL-XML-VOCABULARIES/VERIFY, after loading tools/verify-everything.lisp")
    ("test/xqueryx-tests.lisp" "test-plan-0440-apply-atomic" "(first fault)"
     "the first element of a local RUN's FAULT argument, a list the pin's cells give")
    ("test/xqueryx-tests.lisp" "test-plan-0582-xquf-row-ends-the-run" "case-json"
     "FIND-SYMBOL of XQUERY-CASE-JSON in CL-XML-VOCABULARIES/QT3-EXPORT, after loading tools/emit-qt3-cases.lisp")
    ("test/xqueryx-tests.lisp" "test-plan-0528-temp-exclusive" "kind"
     "FIND-SYMBOL of KIND in the package FILE names, at run time")
    ("tools/static-arg-probe.lisp" "call-with-blinding" "target"
     "one of two quoted names of an ECASE in the same DEFUN: XE:STATIC-TYPE-OF, XE::STATIC-ITEM-RELATION")
    ("tools/static-arg-probe.lisp" "install" "sym"
     "FIND-SYMBOL over +HOOKS+, guarded by (fboundp sym): an absent name is returned as absent")
    ("tools/static-arg-probe.lisp" "call-harvesting" "sym"
     "FIND-SYMBOL over +HARVEST-HOOKS+, guarded by (fboundp sym)"))
  "The encapsulations in test/ and tools/ that name their function by a
   variable or a form which no helper call resolves to a quoted name
   (%ENCAPSULATION-SCAN's :COMPUTED), each (FILE TOP ARGUMENT WHY): TOP the
   top-level form holding the call, ARGUMENT its first argument as written,
   WHY where the name comes from and what guards it. internal record of 2026-12-07's census
   (decision of 2026-12-07). TEST-GUARD-ENCAPSULATED-NAMES-DEFINED cannot judge
   these names from source, so a new one fails there until it is entered
   here with its WHY, and an entry that names no current call fails as
   stale.")

(defun %encapsulation-file-lines (path)
  "PATH's lines, as a vector."
  (with-open-file (in path :external-format '(:utf-8 :replacement #\?))
    (coerce (loop for line = (read-line in nil) while line collect line) 'vector)))

(defun %encapsulation-argument (lines i end)
  "The text of the first argument of the SB-INT:ENCAPSULATE call whose name
   ends at column END of line I of LINES: a token, or a parenthesised form
   whole on its line; read from the next non-blank line when the call's line
   ends at its name."
  (let ((text (string-left-trim '(#\Space #\Tab) (subseq (aref lines i) end))))
    (when (zerop (length text))
      (setf text (or (loop for j from (1+ i) below (length lines)
                           for l = (string-left-trim '(#\Space #\Tab) (aref lines j))
                           when (plusp (length l)) return l)
                     "")))
    (if (and (plusp (length text)) (char= (char text 0) #\())
        (subseq text 0 (1+ (or (position #\) text) (1- (length text)))))
        (subseq text 0 (or (position-if (lambda (c) (member c '(#\Space #\Tab #\)))) text)
                           (length text))))))

(defun %encapsulation-top-line (lines i)
  "The index of the line that begins the top-level form holding line I of
   LINES (the last line at or above it whose first character is an open
   parenthesis), or NIL."
  (loop for j downfrom i to 0
        when (let ((l (aref lines j))) (and (plusp (length l)) (char= (char l 0) #\()))
          return j))

(defun %encapsulation-helper-calls (lines i var)
  "When VAR, the text of the first argument of an encapsulation on line I of
   LINES, is the first parameter of the nearest helper above it in the same
   top-level form — that DEFUN itself, or a local function (NAME (VAR …) …)
   — the quoted names the helper's calls pass it, as ((LINE . TEXT) …), LINE
   counted from 1: the calls in that top-level form for a local function,
   in the whole file for a DEFUN. NIL when VAR is a form, no helper takes
   it, or no call passes a quoted name."
  (let ((top (%encapsulation-top-line lines i)))
    (unless (or (null top) (zerop (length var)) (char= (char var 0) #\())
      (let ((end (or (loop for j from (1+ i) below (length lines)
                           when (eql j (%encapsulation-top-line lines j)) return j)
                     (length lines)))
            (parameter (cl-ppcre:create-scanner
                        (format nil "\\((defun\\s+)?([^\\s()]+)\\s+\\(~a[\\s)]"
                                (cl-ppcre:quote-meta-chars var))
                        :case-insensitive-mode t))
            (helper nil)
            (whole-file nil))
        (loop for j downfrom i to top
              do (multiple-value-bind (s e starts ends) (cl-ppcre:scan parameter (aref lines j))
                   (declare (ignore e))
                   (when s
                     (setf helper (subseq (aref lines j) (aref starts 1) (aref ends 1))
                           whole-file (and (aref starts 0) t))
                     (return))))
        (when helper
          (let ((call (cl-ppcre:create-scanner
                       (format nil "\\(~a\\s+('[^\\s()]+)" (cl-ppcre:quote-meta-chars helper))
                       :case-insensitive-mode t))
                (calls '()))
            (loop for j from (if whole-file 0 top) below (if whole-file (length lines) end)
                  do (cl-ppcre:do-register-groups (name) (call (aref lines j))
                       (push (cons (1+ j) name) calls)))
            (nreverse calls)))))))

(defun %encapsulation-file-nicknames (lines)
  "The package-local nicknames the DEFPACKAGE forms of LINES declare, as
   ((NICKNAME . PACKAGE-NAME) …) upper-cased: each (#:NICK #:PACKAGE) pair
   on the lines of a DEFPACKAGE from its :LOCAL-NICKNAMES clause to the next
   clause. They resolve a prefix when the gate's image does not hold the
   file's package (a test or tool whose system it does not load)."
  (let ((pair (cl-ppcre:create-scanner "\\(#:([^\\s()]+)\\s+#:([^\\s()]+)\\)"))
        (in-defpackage nil) (in-clause nil) (out '()))
    (loop for line across lines
          do (when (and (plusp (length line)) (char= (char line 0) #\())
               (setf in-defpackage (eql 0 (search "(defpackage" line :test #'char-equal))
                     in-clause nil))
             (when in-defpackage
               (let ((clause (search "(:" line)))
                 (when clause
                   (setf in-clause (eql clause (search "(:local-nicknames" line :test #'char-equal)))))
               (when in-clause
                 (cl-ppcre:do-register-groups (nick target) (pair line)
                   (push (cons (string-upcase nick) (string-upcase target)) out)))))
    (nreverse out)))

(defun %encapsulation-site-prefix-p (prefix package nicknames)
  "True when PREFIX, the package prefix of an `(PREFIX:encapsulate' call in
   a file whose package is PACKAGE (a name) and whose own package-local
   nicknames are NICKNAMES, names a package whose ENCAPSULATE this guard
   reads: SB-INT, or the host layer CL-XML-VOCABULARIES/HOST that internal record of 2026-12-12
   moved SB-INT:ENCAPSULATE behind (its HOST:ENCAPSULATE takes the same NAME
   first). The host prefix is read as %ENCAPSULATED-FUNCTION reads one: with
   the file's package as *PACKAGE* when the image holds it, else through
   NICKNAMES, else as a global name — so HOST, the one-release alias SBCL,
   and the full name are all recognised, and no other prefix is."
  (let ((prefix (string-upcase prefix))
        (host (find-package "CL-XML-VOCABULARIES/HOST"))
        (own (find-package package)))
    (or (string= prefix "SB-INT")
        (and host
             (or (eq host (and own (let ((*package* own)) (find-package prefix))))
                 (string= "CL-XML-VOCABULARIES/HOST"
                          (or (cdr (assoc prefix nicknames :test #'string=)) ""))
                 (eq host (find-package prefix)))))))

(defun %encapsulation-scan (&key (root (asdf:system-source-directory :cl-xml-vocabularies))
                                (directories '("test/" "tools/" "xforms/tools/")))
  "Every SB-INT:ENCAPSULATE call in the .lisp files of DIRECTORIES under
   ROOT, as a plist. :FILES the files read; :SITES the calls; :NAMED ((FILE
   LINE PACKAGE TEXT VIA NICKNAMES) …), each quoted function name an encapsulation
   takes: a call's own first argument ('NAME, VIA NIL), or a quoted name
   a helper's call passes to the variable the call encapsulates
   (%ENCAPSULATION-HELPER-CALLS; LINE is then the helper call's, VIA
   \"FILE:LINE\" the encapsulation's); :COMPUTED ((FILE TOP ARGUMENT LINE)
   …) the calls that name their function by a variable or a form that no
   helper call resolves, TOP the name of the top-level form holding the call.
   A call is the lower-case text `(PREFIX:encapsulate' on a line that is not
   a comment, PREFIX sb-int or a name of the host layer that internal record of 2026-12-12 moved
   it behind, host:encapsulate (%ENCAPSULATION-SITE-PREFIX-P); PACKAGE is the name in the file's last IN-PACKAGE above it
   (CL-USER before any); NICKNAMES the file's own package-local nicknames
   (%ENCAPSULATION-FILE-NICKNAMES)."
  (let ((root (truename root))
        (site (cl-ppcre:create-scanner "\\(([^\\s()';`,\"]+):encapsulate(?=[\\s)]|$)"))
        (in-package (cl-ppcre:create-scanner "^\\(in-package\\s+[#:'\"]*([^\\s)\"]+)"))
        (top-name (cl-ppcre:create-scanner "^\\(\\S+\\s+([^\\s()]+)"))
        (files 0) (sites 0) (named '()) (computed '()))
    (dolist (directory directories)
      (dolist (path (sort (mapcar #'namestring
                                  (directory (merge-pathnames (concatenate 'string directory "**/*.lisp") root)
                                             :resolve-symlinks nil))
                          #'string<))
        (let* ((lines (%encapsulation-file-lines path))
               (file (enough-namestring path root))
               (nicknames (%encapsulation-file-nicknames lines))
               (package "CL-USER"))
          (incf files)
          (loop for i below (length lines)
                for line = (aref lines i)
                do (cl-ppcre:register-groups-bind (p) (in-package line)
                     (setf package (string-upcase p)))
                   (unless (eql 0 (search ";" (string-left-trim '(#\Space #\Tab) line)))
                     (cl-ppcre:do-scans (s e rs re site line)
                       (when (%encapsulation-site-prefix-p (subseq line (aref rs 0) (aref re 0))
                                                          package nicknames)
                         (incf sites)
                         (let ((argument (%encapsulation-argument lines i e)))
                           (if (and (> (length argument) 1) (char= (char argument 0) #\')
                                    (char/= (char argument 1) #\())
                               (push (list file (1+ i) package argument nil nicknames) named)
                               (let ((calls (%encapsulation-helper-calls lines i argument)))
                                 (if calls
                                     (loop for (n . text) in calls
                                           do (push (list file n package text (format nil "~a:~d" file (1+ i))
                                                          nicknames)
                                                    named))
                                     (push (list file
                                                 (or (cl-ppcre:register-groups-bind (name)
                                                         (top-name (aref lines (or (%encapsulation-top-line lines i) i)))
                                                       (string-downcase name))
                                                     "")
                                                 argument (1+ i))
                                           computed))))))))))))
    (list :files files :sites sites :named (nreverse named) :computed (nreverse computed))))

(defun %encapsulated-function (text package &optional nicknames)
  "The symbol TEXT names, when it is FBOUNDP in this image; else NIL (its
   package absent, its symbol absent, or its symbol unbound). TEXT is a
   quoted name as written, 'NAME or 'PREFIX::NAME, read as the file it is in
   reads it. A PREFIX is looked up with the file's package, PACKAGE (a
   name), as *PACKAGE*, so that its package-local nicknames apply. When the
   image does not hold that package, the prefix goes through NICKNAMES, the
   file's own declared local nicknames ((NICKNAME . PACKAGE-NAME) …), and
   then the global names. An unprefixed name is read in PACKAGE, or in
   CL-USER when the image does not hold it. The name is looked up with
   FIND-SYMBOL, never interned."
  (let* ((name (string-left-trim "'" text))
         (first-colon (position #\: name))
         (last-colon (position #\: name :from-end t))
         (prefix (and first-colon (string-upcase (subseq name 0 first-colon))))
         (own (find-package package))
         (home (cond (prefix
                      (or (and own (let ((*package* own)) (find-package prefix)))
                          (let ((target (cdr (assoc prefix nicknames :test #'string=))))
                            (and target (find-package target)))
                          (find-package prefix)))
                     (own)
                     (t (find-package "CL-USER"))))
         (symbol (and home (find-symbol (string-upcase (subseq name (if last-colon (1+ last-colon) 0)))
                                        home))))
    (and symbol (fboundp symbol) symbol)))

(defun test-guard-encapsulated-names-defined (&key (root (asdf:system-source-directory :cl-xml-vocabularies))
                                                   (directories '("test/" "tools/" "xforms/tools/")))
  "Guard — every function test/ and tools/ encapsulate is defined at the
   encapsulation (internal record of 2026-12-07, decision of 2026-12-07; internal record of 2026-12-06's C6).
   SB-INT:ENCAPSULATE of a name with no function silently defines it: the
   wrapper is installed, and the name is FBOUNDP until it is unencapsulated.
   So a pin that encapsulates a door to watch it, or to refuse it, cannot
   notice that the door was removed. internal record of 2026-12-06's C6 reddened nothing for
   that reason.

   This reads the tree instead (%ENCAPSULATION-SCAN): every
   SB-INT:ENCAPSULATE call in DIRECTORIES under ROOT (test/, tools/ and
   xforms/tools/ of the system's source). A quoted
   first argument, or a quoted name that a helper's call passes to the
   variable it encapsulates, must name a function FBOUNDP in this image,
   which is the gate's (%ENCAPSULATED-FUNCTION). Each failure is named by
   file and line. A call whose name no helper call resolves (a variable
   bound by FIND-SYMBOL, a list, a form) is in the census
   +ENCAPSULATION-COMPUTED-SITES+ with where its name comes from. A new one
   fails until it is entered there, and an entry with no call fails as
   stale.

   ITS LIMIT: a helper is followed one level: the nearest DEFUN or local
   function above the call whose first parameter the call encapsulates.
   Its calls are read in its top-level form (a local function) or its file
   (a DEFUN), and a call that passes the helper a variable is not followed.
   A name whose package this image does not hold fails, because the guard
   cannot tell it from a removed one. A prefix is read as its file reads it:
   with the file's package-local nicknames, taken from the image or from
   the file's own DEFPACKAGE (%ENCAPSULATED-FUNCTION), so a test or a tool
   whose own package the gate's image does not load is still judged. A computed site is checked for
   its presence only, not for its name.

   Falsify it by planting (SB-INT:ENCAPSULATE 'NAV::NO-SUCH-DOOR 'X
   (LAMBDA (F &REST A) (APPLY F A))), in lower case as code is written, in
   a scanned file, or in a directory
   added to DIRECTORIES: that line goes red, named. The same call with a
   variable in place of the quoted name reddens the census check, named
   (internal record of 2026-12-07 S2, its instruments/falsify.lisp and plants/)."
  (format t "~%--- Guard: every function test/ and tools/ encapsulate is defined ---~%")
  (let* ((r (%encapsulation-scan :root root :directories directories))
         (named (getf r :named))
         (computed (getf r :computed))
         (census +encapsulation-computed-sites+))
    ;; a scan that reads nothing finds nothing (the specials guard's lesson)
    (check "encapsulation guard read the tree (at least 300 files, 100 calls, 150 names)"
           '(t t t) (list (>= (getf r :files) 300) (>= (getf r :sites) 100) (>= (length named) 150))
           :test #'equal)
    (check "every function test/ and tools/ encapsulate by a quoted name is defined in the gate's image"
           '() (loop for (file line package text via nicknames) in named
                     unless (%encapsulated-function text package nicknames)
                       collect (format nil "~a:~d ~a~@[ (the helper encapsulates it at ~a)~]"
                                       file line text via))
           :test #'equal)
    (check "every encapsulation that names its function by a variable or a form is in the census"
           '() (loop for (file top argument line) in computed
                     unless (find-if (lambda (e) (and (string= (first e) file) (string= (second e) top)
                                                      (string= (third e) argument)))
                                     census)
                       collect (format nil "~a:~d ~a (in ~a)" file line argument top))
           :test #'equal)
    (check "every census entry names a current encapsulation (none stale)"
           '() (loop for (file top argument) in census
                     unless (find-if (lambda (c) (and (string= (first c) file) (string= (second c) top)
                                                      (string= (third c) argument)))
                                     computed)
                       collect (format nil "~a ~a ~a" file top argument))
           :test #'equal)))

;;; ---- Guard: a W3C-format driver reads a stylesheet through the processor's door ----
;;; internal record of 2026-12-08 (decision of 2026-12-08, internal record of 2026-12-08's question 4). Until internal record of 2026-12-08 the
;;; xslt30 driver's STYLESHEET-ROOT parsed the principal module itself, so a
;;; module the parser refuses escaped uncoded where every engine door answers
;;; XTSE0165 (XSLT:PARSE-STYLESHEET-FILE, internal record of 2026-11-19).
(defparameter +driver-door-parsers+
  '("PARSE-XML-FILE" "PARSE-FILE-WITH-BASE-URI" "PARSE-XML" "PARSE-FILE-TO-STP" "PARSE-FILE")
  "The symbol names of the parses a driver could read a stylesheet with
   instead of the processor's door, XSLT:PARSE-STYLESHEET-FILE: the
   drivers' own PARSE-XML-FILE, NAV's parses and CXML:PARSE-FILE.")

(defun %driver-door-files ()
  "test/'s W3C-format drivers, as relative names: every test/*-driver.lisp,
   and test/gate-40.lisp (xslt40-gate, qt4-gate and their bands, through
   the xslt30 and qt3 drivers)."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (append (sort (mapcar (lambda (p) (enough-namestring p root))
                          (directory (merge-pathnames "test/*-driver.lisp" root)))
                  #'string<)
            (list "test/gate-40.lisp"))))

(defun %driver-door-forms (file)
  "FILE's top-level forms (FILE relative to the system's source directory)."
  (%source-forms (merge-pathnames file (asdf:system-source-directory :cl-xml-vocabularies))))

(defun %driver-door-stylesheet-p (form)
  "Does FORM, a parse's argument, name a stylesheet or a package module: a symbol whose name
   holds STYLESHEET, or XSL not followed by T (XSL-PATH, but not *XSLT30-ROOT*, the catalogue's
   directory), or begins SS- (SS-PATH), or holds PACKAGE and is not Common Lisp's (PACKAGE-PATH,
   but not *PACKAGE* or PACKAGE-NAME), or the catalogue's \"stylesheet\" or \"package\" element?
   A package module is read through the processor's door as a stylesheet is (internal record of 2026-12-08,
   decision of 2026-12-08: one it refuses is not located, XTSE3000)."
  (labels ((xsl-p (n)
             (loop for i = (search "XSL" n) then (search "XSL" n :start2 (1+ i))
                   while i
                   thereis (not (and (< (+ i 3) (length n)) (char= (char n (+ i 3)) #\T)))))
           (walk (x)
             (cond ((symbolp x)
                    (let ((n (symbol-name x)))
                      (or (search "STYLESHEET" n) (xsl-p n)
                          (and (>= (length n) 3) (string= "SS-" n :end2 3))
                          (and (search "PACKAGE" n)
                               (not (eq (symbol-package x) (find-package :common-lisp)))))))
                   ((stringp x) (or (string-equal x "stylesheet") (string-equal x "package")))
                   ((consp x)
                    (loop for tail on x while (consp tail) thereis (walk (car tail)))))))
    (and (walk form) t)))

(defun %driver-door-parser (form)
  "The parse FORM calls, as (values NAME ARGUMENTS), when it is one of
   +DRIVER-DOOR-PARSERS+: (F ARG …), (FUNCALL 'F ARG …), (FUNCALL #'F …) or
   (FUNCALL (FIND-SYMBOL \"F\" …) ARG …)."
  (flet ((named (x)
           (cond ((symbolp x) (symbol-name x))
                 ((and (consp x) (member (car x) '(quote function)) (consp (cdr x))
                       (symbolp (second x)))
                  (symbol-name (second x)))
                 ((and (consp x) (symbolp (car x)) (string= (symbol-name (car x)) "FIND-SYMBOL")
                       (consp (cdr x)) (stringp (second x)))
                  (second x)))))
    (when (and (consp form) (consp (cdr form)))
      (let* ((funcall-p (eq (car form) 'funcall))
             (name (if funcall-p (named (second form)) (named (car form))))
             (args (if funcall-p (cddr form) (cdr form))))
        (when (and name (member name +driver-door-parsers+ :test #'string=) (listp args))
          (values name args))))))

(defun %driver-door-offenders (file forms)
  "\"FILE DEFINITION PARSER\" for each top-level form of FORMS that calls
   one of +DRIVER-DOOR-PARSERS+ on a stylesheet or a package module
   (%DRIVER-DOOR-STYLESHEET-P), or anywhere in the body of a DOLIST over the
   catalogue's <package> elements, (DOLIST (P (FIND-CHILDREN X \"package\")) …):
   whatever it parses there is a package's (internal record of 2026-12-08; REGISTER-CASE-PACKAGES
   read `(merge-pathnames file ts-dir)', a name no rule could see)."
  (flet ((package-loop-p (x)
           (and (consp x) (symbolp (car x)) (string= (symbol-name (car x)) "DOLIST")
                (consp (cdr x)) (consp (second x)) (consp (cdr (second x)))
                (let ((list-form (second (second x))))
                  (and (consp list-form) (symbolp (car list-form))
                       (string= (symbol-name (car list-form)) "FIND-CHILDREN")
                       (member "package" (cdr list-form) :test #'equalp))))))
    (let ((rows '()))
      (dolist (form forms (nreverse rows))
        (labels ((walk (x in-package-loop)
                   (when (consp x)
                     (multiple-value-bind (name args) (%driver-door-parser x)
                       (when (and name (or in-package-loop (some #'%driver-door-stylesheet-p args)))
                         (pushnew (format nil "~a ~a ~a" file
                                          (or (%definition-name form) "(top level)") name)
                                  rows :test #'string=)))
                     (let ((inside (or in-package-loop (package-loop-p x))))
                       (loop for tail on x while (consp tail) do (walk (car tail) inside))))))
          (walk form nil))))))

(defun %driver-door-scan ()
  "(values OFFENDERS FILES-READ) over %DRIVER-DOOR-FILES."
  (let ((files (%driver-door-files)) (rows '()))
    (dolist (file files)
      (setf rows (append rows (%driver-door-offenders file (%driver-door-forms file)))))
    (values rows (length files))))

(defun test-guard-driver-door ()
  "Guard — no W3C-format driver in test/ parses a stylesheet path itself:
   the principal module (and any stylesheet a driver runs) is read through
   the processor's door, XSLT:PARSE-STYLESHEET-FILE, so a module the parser
   refuses is the processor's XTSE0165, not a driver error (internal record of 2026-12-08,
   decision of 2026-12-08; internal record of 2026-12-08 repaired STYLESHEET-ROOT). Syntactic: a call of
   one of +DRIVER-DOOR-PARSERS+ whose argument names a stylesheet
   (%DRIVER-DOOR-STYLESHEET-P). Since internal record of 2026-12-08 (decision of 2026-12-08) a package
   module too: an argument naming a package, or any parse in a loop over the
   catalogue's <package> elements (%DRIVER-DOOR-OFFENDERS), since a module the
   door refuses is a package not located, XTSE3000. Since internal record of 2026-12-08 (decision
   2164) the driver reads a package through the engine's own door for it,
   XSLT:REGISTER-PACKAGE-FILE — a processor's door, not one of the parses this
   guard names (the planted loop calls it). A test-set, catalogue or
   source path is not judged here.

   Falsify it by writing `(parse-xml-file ss-path)' or
   `(parse-xml-file package-path)' into any driver: that definition is named."
  (format t "~%--- Guard: drivers read a stylesheet through the processor's door ---~%")
  (multiple-value-bind (rows files) (%driver-door-scan)
    (check "driver-door guard read test/'s W3C-format drivers" t (>= files 7))
    (check "no W3C-format driver parses a stylesheet itself (read it with XSLT:PARSE-STYLESHEET-FILE)"
           '() rows :test #'equal))
  (let ((planted (let ((*package* (find-package :cl-xml-vocabularies/test)))
                   (mapcar #'read-from-string
                           '("(defun planted-read (ss-path) (parse-xml-file ss-path))"
                             "(defun planted-funcall (stylesheet-path pkg)
                                (funcall (find-symbol \"PARSE-XML-FILE\" pkg) stylesheet-path))"
                             "(defun planted-door (ss-path ts-path)
                                (list (xslt:parse-stylesheet-file ss-path) (parse-xml-file ts-path)
                                      (parse-xml-file (merge-pathnames \"catalog.xml\" *xslt30-root*))))"
                             ;; internal record of 2026-12-08 (decision of 2026-12-08): a package module, by its argument's
                             ;; name and by the catalogue's <package> loop it is read in
                             "(defun planted-package (package-path) (parse-xml-file package-path))"
                             "(defun planted-package-loop (test ts-dir)
                                (dolist (p (find-children test \"package\"))
                                  (parse-xml-file (merge-pathnames (attr p \"file\") ts-dir))))"
                             "(defun planted-package-door (test ts-dir)
                                (dolist (p (find-children test \"package\"))
                                  (xslt:parse-stylesheet-file (merge-pathnames (attr p \"file\") ts-dir))
                                  ;; the engine's door for a package's file (internal record of 2026-12-08, decision of 2026-12-08)
                                  (xslt:register-package-file (merge-pathnames (attr p \"file\") ts-dir)
                                                              :name (attr p \"uri\")))
                                (parse-xml-file (format nil \"~a.xml\" (package-name *package*))))")))))
    (check "driver-door: a planted driver's own parse of a stylesheet is named, both shapes; the door, a test-set and the catalogue parse are not"
           '("test/planted-driver.lisp planted-read PARSE-XML-FILE"
             "test/planted-driver.lisp planted-funcall PARSE-XML-FILE")
           (%driver-door-offenders "test/planted-driver.lisp" (subseq planted 0 3))
           :test #'equal)
    (check "driver-door: a planted driver's own parse of a package module is named, by its argument and in the catalogue's <package> loop; the door is not (internal record of 2026-12-08)"
           '("test/planted-driver.lisp planted-package PARSE-XML-FILE"
             "test/planted-driver.lisp planted-package-loop PARSE-XML-FILE")
           (%driver-door-offenders "test/planted-driver.lisp"
                                   (remove-if-not (lambda (f) (search "PACKAGE" (symbol-name (second f))))
                                                  planted))
           :test #'equal)))
(defun %loop-append-finish-sites (text)
  "The start of each APPEND / APPENDING clause in TEXT's LOOP forms that is
   joined by AND to a DO / DOING whose compound forms hold (LOOP-FINISH):
   the shape SBCL 2.6.11 miscompiles. Read by the lexical parser
   (cl-xml-vocabularies/source-parse), so no file's packages need exist."
  (unless (find-package "CL-XML-VOCABULARIES/SOURCE-PARSE")
    (load-without-reload "cl-xml-vocabularies/source-parse"))
  (let ((sites '()))
    (flet ((sp (name &rest args)
             (apply (find-symbol name "CL-XML-VOCABULARIES/SOURCE-PARSE") args)))
      (labels ((named (n &rest names)
                 (and (eq (sp "NODE-KIND" n) :token) (member (sp "NODE-NAME" n) names :test #'equal)))
               (code (n)
                 (remove-if (lambda (c) (member (sp "NODE-KIND" c) '(:comment :block-comment)))
                            (sp "NODE-CHILDREN" n)))
               (finish-p (f)
                 (let ((head (first (code f)))) (and head (named head "LOOP-FINISH"))))
               (walk (n)
                 (let ((kids (and (eq (sp "NODE-KIND" n) :list) (code n))))
                   (when (and kids (named (first kids) "LOOP"))
                     (loop for (a nil k d . rest) on kids
                           when (and (named a "APPEND" "APPENDING") k (named k "AND")
                                     d (named d "DO" "DOING")
                                     (loop for f in rest while (eq (sp "NODE-KIND" f) :list)
                                           thereis (finish-p f)))
                             do (push (sp "NODE-START" a) sites))))
                 (mapc #'walk (sp "NODE-CHILDREN" n))))
        (mapc #'walk (sp "SOURCE-FORMS" (sp "PARSE-SOURCE" text)))))
    (nreverse sites)))

(defun test-guard-no-loop-append-then-finish
    (&key (root (asdf:system-source-directory :cl-xml-vocabularies))
          (directories '("src/" "tools/" "test/")))
  "Guard — no LOOP in src/, tools/ or test/ joins an APPEND clause by AND to
   a DO (LOOP-FINISH): `append X and do (loop-finish)'. SBCL 2.6.11 compiles
   that clause without the append, so X is lost: LOOP expands it to (SETQ
   TAIL (SB-IMPL::COPY-LIST-TO X TAIL)) then (GO END-LOOP), SBCL's fndb
   declares COPY-LIST-TO FLUSHABLE though it writes into TAIL, and 2.6.11
   drops the call with the dead SETQ. 2.6.9 and 2.6.10 keep it. Reproduced in
   plain CL by internal record of 2026-12-08
   on internal record of 2026-12-08's branch (play/wsl-wfu): (1 2 3) on 2.6.10, (1) on 2.6.11.
   The code DOM's ALIGNABLE-CHILDREN was the one site, and lost a dotted
   tail (code-dom-lossless's 13 l2-atom reds on 2.6.11); internal record of 2026-12-08 rewrote it
   (decision of 2026-12-08). Kept while 2.6.11 is in the SBCL window.

   Read lexically (%LOOP-APPEND-FINISH-SITES). Planted both ways: the
   reproducer's shape is refused, the head-collected rewrite is not.
   Falsify it by putting the base's ALIGNABLE-CHILDREN (f7b6514bf) back in
   src/code-dom/projection.lisp: the tree cell goes red, naming that file."
  (format t "~%--- Guard: no LOOP appends and finishes in one clause (SBCL 2.6.11) ---~%")
  (check "the LOOP-shape scan refuses the planted `append l and do (loop-finish)'"
         1 (length (%loop-append-finish-sites
                    "(defun appended-then-finished (l)
                       (loop for x in '(1 :stop)
                             if (eq x :stop)
                               append l and do (loop-finish)
                             else collect x))")))
  (check "the LOOP-shape scan passes the planted head-collected rewrite"
         0 (length (%loop-append-finish-sites
                    "(defun appended-then-finished (l)
                       (let ((tail '()))
                         (append (loop for x in '(1 :stop)
                                       when (eq x :stop) do (setf tail l) (loop-finish)
                                       collect x)
                                 tail)))")))
  (let ((files 0) (sites '()))
    (dolist (dir directories)
      (dolist (file (directory (merge-pathnames (concatenate 'string dir "**/*.lisp") root)))
        (incf files)
        (dolist (at (%loop-append-finish-sites (uiop:read-file-string file)))
          (push (format nil "~a at character ~d" (enough-namestring file root) at) sites))))
    (check "the LOOP-shape scan read src/, tools/ and test/" t (>= files 500))
    (check "no LOOP in src/, tools/ or test/ appends and finishes in one clause"
           '() (nreverse sites) :test #'equal)))

(defun run-discipline-guards ()
  "Returns (values PASS FAIL) for the gate."
  (let ((*test-count* 0) (*pass-count* 0) (*fail-count* 0))
    (test-guard-node-kind-exhaustiveness)
    (test-guard-late-bound-hooks)
    (test-guard-convention-coverage)
    (test-guard-serializer-round-trip)
    (test-guard-stated-gaps)
    (test-guard-discharge-registry)
    (test-guard-discharge-totality)
    (test-guard-discharge-capture)
    (test-guard-environment-sharing)
    (test-guard-regex-anchoring-contract)
    (test-guard-xsd-pattern-is-anchored)
    (test-guard-nfa-anchor-conservatism)
    (test-guard-scan-path-agreement)
    (test-guard-range-and-stepper)
    (test-guard-tagged-alternation)
    (test-guard-dfa-cache-transparent)
    (test-guard-thompson-zero-alloc)
    (test-guard-dfa-budget-bounds-graph)
    (test-guard-shared-regex-thread-safety)
    (test-guard-auto-routing)
    (test-guard-auto-routing-unicode-versions)
    (test-guard-capture-cells)
    (test-guard-named-capture-oracle)
    (test-guard-capture-table)
    (test-guard-lexer-door)
    (test-guard-sexp-front-end)
    (test-guard-capture-macros)
    (test-guard-date-capture-reader)
    (test-guard-regex-load-graph)
    (test-guard-xpath-lexer-port)
    (test-guard-block-tables-agree)
    (test-guard-reject-machine)
    (test-guard-ascii-lexical-space)
    (test-guard-name-symbol-agreement)
    (test-guard-naming-truth-table)
    (test-guard-compare-matrix)
    (test-guard-cast-matrix)
    (test-guard-rdf-compare-matrix)
    (test-guard-read-eval-inert)
    (test-guard-sparql10-manifests)
    (test-guard-sparql11-aggregates)
    (test-guard-sparql-results-json)
    (test-guard-subtype-matrix)
    (test-guard-matches-matrix)
    (test-guard-coerce-matrix)
    (test-guard-sparql-sum-strictness)
    (test-guard-empty-group-aggregates)
    (test-guard-embedded-exists-dataset)
    (test-guard-names-are-symbols)
    (test-guard-components-are-symbols)
    (test-guard-type-symbols)
    (test-guard-type-spelling)
    (test-guard-i2-name-comparisons)
    (test-plan-0943-i2-allowlist-is-the-tree)
    (test-guard-specials-defined-before-bound)
    (test-guard-xdm-map-protocol)
    (test-guard-xslt-40-door)
    (test-guard-driver-door)
    (test-guard-no-duplicate-function-definitions)
    (test-guard-suite-failure-line-whole)
    (test-guard-suite-serious-condition-is-a-failure)
    (test-guard-facility-binding)
    (test-guard-gate-image-extension-pins)
    (test-guard-direct-loads)
    (test-guard-fixture-uri-sites)
    (test-guard-child-suite-case-records)
    (test-guard-compile-heap-hook-engaged)
    (test-guard-encapsulated-names-defined)
    (test-guard-no-loop-append-then-finish)
    (values *pass-count* *fail-count*)))

;;; ===================================================================
;;; Guard 5 — the error DISCHARGE registry
;;; ===================================================================
;;;
;;; The other axis from composition. The law table models errors
;;; flowing THROUGH an operand hole; this models errors a construct
;;; catches and turns into a value. `castable as` swallowing XPST0051
;;; is not expressible as a composition law — measured directly:
;;;
;;;   (1 idiv 0) castable as xs:string  ->  FOAR0001 propagates
;;;   'abc' castable as xs:integer      ->  false     (discharged)
;;;
;;; The discharge acts on an error the operator GENERATES, between the
;;; operand and the result, where no hole is.
;;;
;;; WHY A REGISTRY RATHER THAN CASE-BY-CASE. Every discharge site is a
;;; handler whose correctness depends on the error set beneath it —
;;; and that set grows without the handler changing. This engine has
;;; hit that twice: `castable` swallowed XPST0051 the moment type
;;; names started being validated, and the XSLT key-pattern site
;;; masked XTDE0640 into "doesn't match" until gap 14 added a
;;; hand-written re-raise for that ONE code. Both were found by
;;; accident. A registry makes the third one fail the gate.

(defparameter *error-discharge-sites*
  '(;; 71 -> 72 on 2026-11-16 (internal record of 2026-11-16 S2): a labeled record type's
    ;; `where' predicate is asked of a map before it is labeled. The text
    ;; (spec:xquery-40#id-integrity-constraints) says an attempt to make an
    ;; instance `fails with a dynamic error if the predicate evaluates to
    ;; false, or if evaluation of the predicate fails': an error inside the
    ;; predicate is the answer `not satisfied', which LABEL-RECORD refuses
    ;; with XPTY0004, so nothing is made to succeed.
    ;; 72 -> 73 on 2026-11-24 (internal record of 2026-11-24): an XSD 1.1 assertion's test is
    ;; true `without raising any dynamic error or type error' (XSD 1.1 Part
    ;; 1 §3.13.4.1), so an error IS the answer false, and false is a
    ;; validity failure the host refuses with its own code: nothing is
    ;; made to succeed.
    (:name "XSD 1.1 assertion evaluation"
     :where "eval.lisp — %assertion-holds-p"
     :semantic t
     :discharges "any error an assertion's {test} raises, or its $value's cast, or a test that does not parse — the answer false, a validity failure (cvc-assertion / cvc-assertions-valid), refused by the host as XQDY0027, XTTE1510 / XTTE1515 or FORG0001"
     :propagates (:XQDY0027 :FORG0001))
    ;; 74 -> 77 on 2026-11-30 (internal record of 2026-11-30 R1, R4, R4b): three DECLINE
    ;; sites — no value is made of the error, the scan meets it again where
    ;; it always did (decision of 2026-11-29: an index never raises an error the
    ;; scan would not, nor swallows one it would)
    (:name "lifted comparison operand atomization"
     :where "eval.lisp — %hoisted-operand-atoms"
     :semantic t
     :discharges "any error atomizing a general comparison's operand lifted out of a filter's candidate loop — the answer `not atomized here': the cell is marked :failed and the comparison atomizes the operand itself, at the point and in the order the scan did, and raises there"
     :propagates ())
    (:name "hash join index build"
     :where "eval.lisp — %join-build"
     :semantic t
     :discharges "any error evaluating or atomizing a candidate's join key while the index is built — the answer `no index': the entry is :unusable and APPLY-PREDICATE's scan runs, meeting the error at the candidate it always did"
     :propagates ())
    (:name "sort-merge join index build"
     :where "eval.lisp — %range-join-build"
     :semantic t
     :discharges "any error evaluating, atomizing or converting a candidate's numeric join key while the sorted index is built — the answer `no index': the entry is :unusable and the scan runs, meeting the error where it always did"
     :propagates ())
    (:name "integrity constraint predicate"
     :where "eval.lisp — label-record"
     :semantic t
     :discharges "any error the record type's integrity constraint predicate raises — the answer `not satisfied', refused with XPTY0004"
     :propagates (:XPTY0004))
    ;; 73 -> 74 on 2026-11-25 (internal record of 2026-11-25): moved into src/ from the QT3
    ;; driver with the code rendering both it and tools/pul-wire.lisp read.
    ;; internal record of 2026-11-26 (2026-11-26): the only catch on the code's path is this
    ;; one — pul-wire's ERROR-CODE calls ERROR-CODE-NAME bare (its
    ;; IGNORE-ERRORS, in tools/, which the scan does not read, is gone), so
    ;; a failure of the reader itself is raised, never scraped; count 74
    (:name "error code rendering probe"
     :where "instructions.lisp — error-code-name"
     :semantic t
     :discharges "ERROR-CODE-XPATH-QNAME's refusal to build the code's QName — the answer `no QName', so the code is ERROR-CODE-QNAME's string, its err: prefix stripped; the condition itself is never discharged, only how its code is spelt, and a failure of ERROR-CODE-NAME or ERROR-CODE-QNAME themselves is not caught here: tools/pul-wire.lisp's ERROR-CODE raises it (internal record of 2026-11-26)"
     :propagates ())
    ;; 61 -> 62 on 2026-10-07 (qt3-frontier): a relative URI is looked up
    ;; in the resource mirror and the declared collections under its
    ;; absolutized form. fn:resolve-uri refusing the pair (FORG0002, an
    ;; unparseable `invalidURI%gg') means no key exists; the caller's own
    ;; FODC0002 / FOUT1170 is still raised, so nothing is made to succeed.
    (:name "static-base absolutization"
     :where "uri-schemes.lisp — %absolutized-against-static-base"
     :semantic t
     :discharges "fn:resolve-uri's refusal of a relative URI against the static base — no mapping can be keyed by it"
     :propagates (:FODC0002 :FOUT1170))
    ;; 62 -> 63 on 2026-10-09 (Q1): not a new handler but a MOVED one.
    ;; XQuery's constructor-name probe came down to EVAL with the static
    ;; analysis walk (XPath 3.1 §2.2.3.1), into a file this scan reads.
    ;; It is a QUESTION — can this constructor name be resolved? — and a
    ;; failure is the answer `no'; the walk then refuses the name itself
    ;; through REFUSE-UNRESOLVED-NAME, so nothing is made to succeed.
    (:name "static phase constructor-name probe"
     :where "eval.lisp — require-resolvable-names"
     :semantic t
     :discharges "XQuery's refusal to resolve a computed or direct constructor's name — the answer `unresolved', which the walk then refuses with the name's own code"
     :propagates (:XPST0081 :XQDY0074))
    ;; 63 -> 65 on 2026-10-10 (T2, booked at integration): two more
    ;; QUESTIONS for the same static walk. SEQ-TYPE-UNRESOLVED-NAME asks
    ;; whether a SequenceType's AtomicOrUnionType resolves; a refusal is
    ;; the answer (:ATOMIC-ITEM-TYPE ...), which the walk refuses through
    ;; ATOMIC-ITEM-TYPE-TARGET again, with its own code. SCHEMA-TYPE-
    ;; NAME-IN-SCOPE-P asks whether an xs: TypeName is a known atomic
    ;; type; a refusal is the answer `no', and REFUSE-UNDECLARED-SCHEMA-
    ;; TYPE raises XPST0008.
    (:name "static phase atomic item type probe"
     :where "eval.lisp — seq-type-unresolved-name"
     :semantic t
     :discharges "ATOMIC-ITEM-TYPE-TARGET's refusal of a SequenceType's AtomicOrUnionType — the answer `unresolved', which the walk refuses with the target's own code"
     :propagates (:XPST0081 :XPST0051))
    (:name "static phase kind-test TypeName probe"
     :where "eval.lisp — schema-type-name-in-scope-p"
     :semantic t
     :discharges "RESOLVE-ATOMIC-TYPE-KEYWORD's refusal of an xs: local name — the answer `not in scope'"
     :propagates (:XPST0008))
    ;; 65 -> 67 on 2026-10-10 (W4, booked at integration): function-test
    ;; subtyping asks derives-from of two atomic names (XPath 3.1
    ;; §2.5.6.2). A name that does not resolve in the static context is
    ;; not refused HERE — the SequenceType's own door refuses it
    ;; (XPST0051 / XPST0081); the judgment falls back to the two names
    ;; as keywords, as ITEM-TYPE-SUBTYPE-P did before W4. One site, two
    ;; IGNORE-ERRORS (one per name). W2's CAST-TO-UNION-TYPE holds the
    ;; member-selection catch that was CAST-TO-SCHEMA-TYPE's: moved, not
    ;; added.
    (:name "function-test atomic subtyping fallback"
     :where "eval.lisp — atomic-item-type-subtype-p"
     :semantic t
     :discharges "RESOLVE-ATOMIC-TYPE-KEYWORD's refusal of either atomic name — the judgment falls back to the names as keywords"
     :propagates ())
    ;; 67 -> 69 on 2026-10-29 (internal record of 2026-10-29 S2): two more QUESTIONS. Whether
    ;; a sequence type's item type is xs:error asks RESOLVE-ATOMIC-TYPE-
    ;; KEYWORD of its name, as the fallback above does; a name that does not
    ;; resolve is not xs:error, and the SequenceType's own door refuses it.
    ;; Whether an all-placeholder partial application names FD asks
    ;; EVAL-NAMED-FN-REF for the reference one argument longer; a refusal
    ;; (XPST0017) is the answer `FD takes no further argument', and the
    ;; partial application itself was already resolved, so nothing is made
    ;; to succeed.
    (:name "xs:error category probe"
     :where "eval.lisp — %xs-error-category"
     :semantic t
     :discharges "RESOLVE-ATOMIC-TYPE-KEYWORD's refusal of the item type's name — the answer `not xs:error'"
     :propagates ())
    ;; 70 -> 71 on 2026-11-05 (internal record of 2026-11-05 S3): substantive disjointness asks
    ;; whether two atomic types share an instance, by their designators; a
    ;; name that does not resolve (no static context, a complex TypeName) is
    ;; the answer `may overlap', which can only leave a function coercion
    ;; unrefused — the SequenceType's own door refuses the name.
    (:name "substantive disjointness atomic probe"
     :where "eval.lisp — %overlap-atomic-designator"
     :semantic t
     :discharges "RESOLVE-ATOMIC-TYPE-KEYWORD's refusal of an atomic name — the answer `may overlap', never a refusal"
     :propagates ())
    (:name "partial application arity probe"
     :where "eval.lisp — %partial-application-name"
     :semantic t
     :discharges "EVAL-NAMED-FN-REF's refusal of FD at one more argument — the answer `no further parameter', so the name is FD's"
     :propagates ())
    ;; 59 -> 60 on 2026-09-27 (missing-functions): fn:stream-available
    ;; is a QUESTION, like castable as: XSLT 3.0 §18.1.3 answers false
    ;; when "the processor detected some other condition that would
    ;; prevent a call on xsl:source-document with streamable=\"yes\"
    ;; executing successfully". Reading the file and parsing its prefix
    ;; is how it asks; a failure of either is the answer, not a fault.
    (:name "stream availability probe"
     :where "uri-schemes.lisp — fn:stream-available"
     :semantic t
     :discharges "a read or parse failure of the resource's prefix — the answer `false', which §18.1.3 defines"
     :propagates ())
    (:name "castable as"
     :where "eval::castable-expression-p"
     :semantic t
     :discharges "dynamic conversion failure — the question it asks"
     ;; XQST0052 was XPST0051 until 2026-10-08 (the cast door's code).
     ;; FOTY0013 since DF3 (2026-10-11): the operand is atomized BEFORE
     ;; the question, outside the discharge — XPath 3.1 §3.14.3 Castable,
     ;; `if the value of E cannot be atomized, the castable expression as
     ;; a whole fails' (EVAL::CAST-OPERAND-ATOMS; QT3 CastableAs666-668)
     :propagates (:XQST0052 :XPST0081 :FOTY0013))
    ;; 51 -> 52 on 2026-09-04 (typed-answers): the annotation typed-value
    ;; parser gained its user-type arm. Declared here, not smuggled: a
    ;; value that does not parse as its annotation's schema type declines
    ;; to the string default, which is XDM's answer for a typed value the
    ;; node cannot have; nothing propagates. The arc's other two new
    ;; catch-alls were COPIES of an existing pair and were folded back
    ;; into one shared helper (%xs-annotation-derives-from-p), so the
    ;; population grew by exactly this one.
    ;; 57 -> 58 on 2026-09-21 (fn40-arity): spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”'s
    ;; relabeling asks the xs: facet validators whether a datum is
    ;; inside a derived type's VALUE SPACE. The validators are compiled
    ;; closures written for lexical and typed inputs; handed a datum
    ;; they were not built for — a function item, a map, a struct —
    ;; they may signal. A FAILURE TO DECIDE IS NOT A FAILURE: the
    ;; answer is "does not relabel", and the caller then refuses with
    ;; its ordinary XPTY0004, which is the same answer it gave before
    ;; the rule existed. Nothing propagates, and nothing is silently
    ;; ACCEPTED — the discharge can only ever make the door stricter.
    (:name "4.0 relabeling value-space probe"
     :where "eval.lisp — %relabels-to-derived-p"
     :semantic t
     :discharges "a facet validator signalling on a datum outside its expected shape — read as `not in the value space', so the item is not relabeled"
     :propagates ())
    ;; 65 -> 67 on 2026-10-26 (i21 integration; internal record of 2026-10-26 S8, eff5bbea):
    ;; relabeling to a SCHEMA's atomic type asks two questions whose
    ;; refusal is the answer `no', and a `no' only makes the conversion
    ;; door stricter — the caller then refuses with its own code.
    (:name "schema relabeling facet probe"
     :where "eval.lisp — %relabel-to-schema-type"
     :semantic t
     :discharges "XSD:VALIDATE-AGAINST-TYPE's refusal of the datum against the schema type's facets — read as `not an instance', so the item is not relabeled"
     :propagates ())
    (:name "relabel target resolution fallback"
     :where "eval.lisp — %relabel-target"
     :semantic t
     :discharges "RESOLVE-ATOMIC-TYPE-KEYWORD's refusal of the atomic name — the relabeling falls back to the built-in keyword target"
     :propagates ())
    (:name "annotation typed-value parser, user-type arm"
     :where "eval.lisp — *annotation-value-parser* hook, cast-to-schema-type"
     :semantic t
     :discharges "a lexical value that fails the schema type's facets or its built-in ancestor's parse — the typed value then falls back to the string, as for any unparsable annotation"
     :propagates ())
    ;; 57 -> 58 on 2026-09-07 (evaluate): an xsl:evaluate target's
    ;; own handler. Not a discharge but a TRANSLATION — a static error
    ;; in the target (an XPST code other than XPST0008) becomes the
    ;; instruction's XTDE3160, §10.4; every other condition is
    ;; re-signalled unchanged, §10.4.3 "The XPath-defined error code is
    ;; used unchanged". Declared because the scan counts the spelling.
    ;; 58 -> 59 on 2026-09-16 (hof-maps-drain): xsl:try inside a
    ;; SEQUENCE-VALUED body (a function result, a variable under as=)
    ;; is collected by %COLLECT-TRY-ITEMS, whose handler IS the spec
    ;; the same way EXEC-TRY's is — XSLT 3.0 §6.4: the matching
    ;; xsl:catch's items replace the body's; an unmatched error is
    ;; re-signalled by RUN-MATCHING-CATCH. A translation to the
    ;; stylesheet's own catch, never a discharge to a value.
    ;; 2026-12-05 (internal record of 2026-12-05): the catch is CALL-IN-TRY-SCOPE's, which
    ;; %COLLECT-TRY-ITEMS, EXEC-TRY and %ASSERTION-TEST-HOLDS-P ask; it
    ;; re-signals the error of a variable declared outside the try (XSLT 3.0
    ;; §8.3 Try/Catch) before any recovery runs.
    (:name "xsl:try in a sequence-valued body"
     :where "xslt/instructions.lisp — call-in-try-scope, asked by %collect-try-items"
     :semantic t
     :discharges "nothing — the matching xsl:catch's items replace the body's; an unmatched error is re-signalled (RUN-MATCHING-CATCH)"
     :propagates ())
    ;; 60 -> 61 on 2026-10-06 (xslt30-residue): xsl:message's content.
    ;; XSLT 3.0 §23.1 makes this a discharge BY DEFINITION: "any dynamic
    ;; error that occurs while evaluating the select expression or the
    ;; contained sequence constructor … does not cause the transformation
    ;; to fail"; the message becomes the error's report (message-0404/
    ;; 0408/0409). Terminate= and its error code are untouched.
    (:name "xsl:message content"
     :where "xslt/instructions.lisp — %recovered-message-content"
     :semantic t
     :discharges "any error building the message content — the message is then the error's report, and the transformation continues (XSLT 3.0 §23.1 Messages); a failed xsl:assert's content the same, and the assertion then raises its own code (XSLT 3.0 §23.2 Assertions, internal record of 2026-12-05)"
     :propagates ())
    ;; 77 -> 78 on 2026-12-05 (internal record of 2026-12-05): xsl:assert's test, a discharge
    ;; BY DEFINITION as a message's content is.
    (:name "xsl:assert test"
     :where "xslt/instructions.lisp — call-in-try-scope, asked by %assertion-test-holds-p"
     :semantic t
     :discharges "a dynamic error in an xsl:assert's test, read as `false' — the assertion fails and raises its own code (XSLT 3.0 §23.2 Assertions); the error of a variable declared outside the test, a global's or a function's lazy local's, re-raises as itself (XSLT 3.0 §8.3 Try/Catch; internal record of 2026-12-05), and a static error is refused when the stylesheet is compiled"
     :propagates ())
    (:name "xsl:evaluate target"
     :where "xslt/instructions.lisp — %evaluate-target"
     :semantic t
     :discharges "nothing — a static error in the target, any XPST or XQST code (XPST0008 too since decision of 2026-12-10), is re-signalled as XTDE3160 (XSLT 3.0 §10.4 Dynamic XPath Evaluation; internal record of 2026-12-06), everything else — a type error among them — as itself"
     :propagates (:XTDE3160))
    (:name "XSLT key-pattern match"
     :where "xslt/patterns.lisp — key() pattern candidate test"
     :semantic t
     :discharges "key evaluation failure, read as `pattern does not match'"
     ;; Added one at a time, the hard way (gap 14). That is the
     ;; pattern this registry exists to stop.
     :propagates (:XTDE0640))
    (:name "XSLT pattern predicate"
     :where "xslt/patterns.lisp — EVAL-PREDICATE-ON-NODE, every `[…]` a pattern carries"
     :semantic t
     :discharges "a dynamic or type error in a pattern predicate, read as `does not match' — XSLT 3.0 §5.5.3's recoverable-error rule; static errors and XTDE0640 re-raise"
     :propagates (:XTDE0640))
    (:name "XSLT forward-pattern match"
     :where "xslt/patterns.lisp — MATCH-PATTERN-FORWARD, the equivalent expression evaluated from an anchor"
     :semantic t
     :discharges "a dynamic failure of the pattern's equivalent expression from one anchor (a `/` on a parentless tree, a doc() that will not load), read as `does not match from here'; static errors re-raise as for key() patterns"
     :propagates ())
    ;; 66 -> 65 on 2026-10-15 (XForms Q2): "backwards-compatible argument
    ;; coercion" (EVAL::COERCE-FN-ARG-BC's typed-atomic arm) is RETIRED with
    ;; its handler. It discharged a strict conversion's refusal to the raw
    ;; item, and XPath 3.1 §3.1.5.2 says the opposite: the compatibility
    ;; conversions come first, and `If, after the above conversions, the
    ;; resulting value does not match the expected type ... a type error is
    ;; raised [err:XPTY0004]'. The discharged string then died in a Lisp
    ;; ETYPECASE (`seconds-from-dateTime('1970-01-01T00:00:00Z')' in the
    ;; mode); pinned by test-xquery-reader-xf2-xpath10-idioms.
    (:name "arity / named-function introspection"
     :where "eval::cl-function-accepts-arity-p, %lookup-named-function-as-item"
     :semantic nil
     :discharges "absence — nil means `no such function', not `it failed'"
     :propagates ())
    (:name "regex compilation probe"
     :where "fn/regex.lisp"
     :semantic nil :discharges "probe" :propagates ())
    (:name "URI scheme probes"
     :where "fn/uri-schemes.lisp"
     :semantic nil :discharges "probe" :propagates ())
    (:name "fn:parse-xml-fragment well-formedness translation"
     :where "fn/uri-schemes.lisp — %CALL-RELABELLING-ILL-FORMED-INPUT, for fn:parse-xml and fn:parse-xml-fragment both; IN-MEMORY-TREE-LIMIT-EXCEEDED passes untouched (internal record of 2026-12-07)"
     :semantic "FODC0006"
     :discharges "a scaffold-error from the wrapper parse. The scanner
                  already refuses undefined entities, mismatched tags
                  and undeclared prefixes; this TRANSLATES those
                  refusals into the code F&O §14.9.2 owes, the same
                  move fn:parse-xml makes next door"
     :propagates ())
    (:name "error-message rendering fallback"
     :where "xslt/instructions.lisp — princ-to-string of a condition"
     :semantic nil
     :discharges "a condition that cannot be printed"
     :propagates ())
    ;; 76 -> 75 on 2026-12-07 (internal record of 2026-12-07, decision of 2026-12-07): BRIEF-VALUE and its
    ;; catch are gone with the focus report that called them (internal record of 2026-12-07);
    ;; BRIEF-NODE's stays, for the invocation trail, so the row narrows to it
    (:name "invocation trail node rendering fallback"
     :where "xslt/instructions.lisp — brief-node"
     :semantic nil
     :discharges "a node that cannot be printed. A diagnostic that
                  dies while rendering the thing it is diagnosing
                  destroys the only report anyone was going to read"
     :propagates ())
    (:name "diagnostic replay"
     :where "eval::evaluate-with-diagnosis — the re-run's inner handler"
     :semantic nil
     :discharges "the replayed error, which is already held as the
                  reported CONDITION; swallowing it twice would report
                  the same failure as if it were two"
     :propagates ())
    (:name "value shape description fallback"
     :where "eval::describe-xdm-value (inspection-enhancements-2026-08)"
     :semantic nil
     :discharges "a value whose shape cannot be classified — same
                  contract as the focus-rendering fallback above: a
                  diagnostic tool that errors on the value it is
                  diagnosing reports nothing, which is worse than an
                  approximate :OTHER answer"
     :propagates ())
    (:name "duration overflow translation"
     :where "eval.lisp — re-signals FODT0002"
     :semantic nil
     :discharges "translated, not swallowed" :propagates ())
    (:name "untypedAtomic cast for a typed parameter"
     :where "eval.lisp — cast-untyped-for-typed-parameter"
     :semantic nil
     :discharges "translated, not swallowed. §3.1.5.2 casts an
                  xs:untypedAtomic argument to the parameter's atomic
                  type by calling CAST-VALUE — the engine's one cast
                  pipeline — and CAST-VALUE does NOT carry a spec code
                  for the datetime/duration family: those lexical
                  parsers signal their own uncoded conditions, and
                  only `cast as` wrapped them, via
                  WITH-CAST-LEXICAL-ERRORS. This is that same
                  perception layer at the argument door, turning an
                  uncoded parser condition into FORG0001. A
                  spec-coded condition is re-raised UNTOUCHED by the
                  two clauses above the catch-all, for the reason
                  WITH-CAST-LEXICAL-ERRORS gives: translating one
                  would destroy the classification the discharge log
                  exists to preserve."
     :propagates ())
    (:name "union member cast selection"
     :where "eval.lisp — cast-to-union-type"
     :semantic t
     :discharges "a member type's cast failure. XSD's OWN membership
                  rule is try-each-member-in-declaration-order, first
                  acceptance wins — a member refusing IS the mechanism
                  by which the next member gets asked, so the failure
                  is the algorithm, not a swallowed fault. Every
                  member refusing re-raises as FORG0001 naming the
                  union."
     :propagates ())
    ;; 54 -> 55 on 2026-09-06 (match-residue): the compiler's first
    ;; static function check. Declared, not smuggled: the question is
    ;; "does the named-function-reference door resolve this name and
    ;; arity", and that door answers `no' by raising XPST0017 (or a
    ;; resolver failure of its own); the discharge turns the refusal
    ;; into the static XPST0017 the check then raises itself, once
    ;; the package's own xsl:functions and imported schema types have
    ;; been asked first.
    ;; 55 -> 57 on 2026-09-06 (import-schema-residue): the typed-value
    ;; parser hook gained two LIST arms — the built-in list types
    ;; (xs:NMTOKENS/IDREFS/ENTITIES, through CAST-TO-XSD-LIST) and a
    ;; list of qualified names lifted token by token in the node's
    ;; context. Both are the same discharge as the user-type arm
    ;; above: a value that does not parse as its annotation's type
    ;; declines to the string default; nothing propagates.
    (:name "annotation typed-value parser, list arms"
     :where "eval.lisp — *annotation-value-parser* hook, cast-to-xsd-list and the QName-list lift"
     :semantic t
     :discharges "a lexical list whose tokens fail the item type's parse or, for qualified names, whose prefix is unbound — the typed value then falls back to the string, as for any unparsable annotation"
     :propagates ())
    (:name "fn:collection's ignore-errors option"
     :where "fn/uri-schemes.lisp — %COLLECTION-MEMBER-NODES, under the option only"
     :semantic t
     :discharges "a member resource that cannot be retrieved as a document: spec:fn-40#func-collection “fn:collection”, `If set to true, indicates that resources that cannot be processed without error are skipped, rather than causing the function call to fail' (internal record of 2026-11-04 S3); without the option the first error is the call's"
     :propagates ())
    (:name "XSLT static function check"
     :where "xslt/compiler.lisp — CHECK-FUNCTION-REFERENCES, the named-function-reference probe"
     :semantic t
     :discharges "the reference door's XPST0017 (or any resolver error), read as `not available' — which the check reports as its own XPST0017 unless an xsl:function or schema-type constructor of that name and arity is in the package"
     :propagates ()))
  "Every place the engine turns an error into a value.

   `:semantic t` means the discharge is OBSERVABLE in a result — those
   are the ones whose declared :propagates set is measured below.
   `:semantic nil` sites answer `absent' or `unprintable', where an
   error genuinely is the answer.")

(defparameter *discharge-source-files*
  '("src/eval/eval.lisp" "src/fn/regex.lisp" "src/fn/uri-schemes.lisp"
    "src/xslt/patterns.lisp" "src/xslt/instructions.lisp"
    ;; Added item 17, section 13 (2026-08-24). THE CRITERION IS WHAT A
    ;; CATCH-ALL'S BODY CAN SIGNAL, not what its file raises -- a
    ;; handler swallows what runs INSIDE it, and a file that never
    ;; calls EVAL-ERROR itself can still wrap a call into the
    ;; evaluator. Item 17 stated the criterion the wrong way round
    ;; ("files that raise a spec-coded error") and reached the right
    ;; answer anyway; the review (same day) read every IGNORE-ERRORS
    ;; body in the 11 files NOT listed here -- editor-server.lisp,
    ;; archive/save.lisp, dom/{navigator,stp-navigator,scaffold,
    ;; piece}.lisp, xsd/facet-compiler.lisp, fn/{format-number,
    ;; format-datetime,json,runtime}.lisp, 25 sites -- and every one
    ;; wraps a LOCAL, non-engine operation: PARSE-INTEGER on a
    ;; substring, an SB-UNICODE or SB-DI lookup, a filesystem or zip
    ;; call, a CXML-STP accessor, a datetime LEXICAL parse that
    ;; signals no spec code. None can swallow an engine condition,
    ;; which is why they are out; that reading, not the file's own
    ;; raises, is the admission test for the next file.
    "src/xslt/compiler.lisp" "src/xslt/xslt.lisp" "src/xslt/validate.lisp")
  "Files scanned for undeclared discharge sites.")

(defparameter +discharge-handler-shapes+
  '("(error () " "(error (c) "
    ;; Item 17, section 13 (2026-08-24): IGNORE-ERRORS is a catch-all
    ;; by definition -- CL's own shorthand for (handler-case (progn
    ;; ...) (error () nil)) -- and Guard 5 never counted it. 47 sites
    ;; exist in src/ total; this scan sees the ones in the files
    ;; above.
    "(ignore-errors ")
  "The catch-all spellings the scan counts.

   BOTH, because three sites were changed from the bare form to one
   that binds and records — at which point a scan for the bare form
   alone reported the population DROPPING, while claiming to measure
   `handlers that turn an error into a value'. The ratchet caught its
   own instrument drifting, which is the most a tripwire can do for
   you.")

(defun count-discharge-handlers ()
  "How many error catch-alls exist in the scanned files.

   A SYNTACTIC count, deliberately. The graph tools answer questions
   about calls and types; `how many catch-alls are written here' is a
   question about source text, and a scan is the honest instrument for
   it. It is a tripwire, not an analysis: it cannot tell a good
   handler from a bad one, only that the population changed."
  (let ((total 0))
    (dolist (relative *discharge-source-files* total)
      (let ((path (merge-pathnames relative
                                   (asdf:system-source-directory :cl-xml-vocabularies))))
        (when (probe-file path)
          (with-open-file (in path :external-format :utf-8)
            (loop for line = (read-line in nil)
                  while line
                  do (dolist (shape +discharge-handler-shapes+)
                       ;; Each shape ends in a SPACE, which stands for
                       ;; "followed by whitespace": a clause spelt
                       ;; `(error ()` at the END of a line, its body on
                       ;; the next, is the same catch-all, and the
                       ;; review of item 15 (2026-08-23) found one
                       ;; that had slipped past this scan exactly so --
                       ;; a line break evaded the ratchet. The line is
                       ;; matched with a trailing space appended so the
                       ;; end-of-line spelling counts.
                       (let ((from 0)
                             (line (concatenate 'string line " ")))
                         (loop for hit = (search shape line :start2 from)
                               while hit
                               do (incf total)
                                  (setf from (1+ hit))))))))))))

(defparameter *declared-discharge-handler-count* 71 ; 72 -> 71 (2026-12-17, internal record of 2026-12-17): XSLT::EVALUATE-RESULT-ITEMS' XTDE3160 translation around xsl:evaluate's parse now names (AND ERROR (NOT NAV:QUOTA-EXCEEDED)), no catch-all — the quota's refusal, an ERROR since internal record of 2026-12-17, is not a parse error to translate; the syntactic scan no longer counts it; 73 -> 72 (2026-12-11, internal record of 2026-12-11 route, decision of 2026-12-11): XSLT::NUMERIC-VALUE*'s IGNORE-ERRORS around SB-UNICODE:NUMERIC-VALUE is gone — it asks TEXT:NUMERIC-VALUE, a table lookup that never signals, so there is no refusal left to discharge; 75 -> 73 (2026-12-07, internal record of 2026-12-07 S2, internal record of 2026-12-07 F2): fn:parse-xml's and fn:parse-xml-fragment's two HANDLER-CASE translations to FODC0006 are now ONE HANDLER-BIND in FN::%CALL-RELABELLING-ILL-FORMED-INPUT, which declines IN-MEMORY-TREE-LIMIT-EXCEEDED so the engine's refusal keeps XPDY0130 (decision of 2026-12-07) — not a translation removed, two spellings become one the syntactic scan does not see; the registry row \"fn:parse-xml-fragment well-formedness translation\" names it; 76 -> 75 (2026-12-07, internal record of 2026-12-07, decision of 2026-12-07): XSLT::BRIEF-VALUE's catch is gone with the function, uncalled since internal record of 2026-12-07 retired the focus report; the registry row \"focus rendering fallback\" narrows to BRIEF-NODE's, the invocation trail's, as \"invocation trail node rendering fallback\"; 78 -> 76 (2026-12-05, internal record of 2026-12-05 S2a-S2b): EXEC-TRY's, %COLLECT-TRY-ITEMS's and %ASSERTION-TEST-HOLDS-P's catches are now ONE, in XSLT::CALL-IN-TRY-SCOPE, which each asks with its own recovery — not a handler removed, three spellings become one; the registry rows \"xsl:try in a sequence-valued body\" and \"xsl:assert test\" name it; 77 -> 78 (2026-12-05, internal record of 2026-12-05 S2): XSLT::%ASSERTION-TEST-HOLDS-P's catch around an xsl:assert's test, registered as \"xsl:assert test\" — XSLT 3.0 §23.2 Assertions makes an error in the test the answer false; 74 -> 77 (2026-11-30, internal record of 2026-11-30 R1, R4, R4b): %HOISTED-OPERAND-ATOMS', %JOIN-BUILD's and %RANGE-JOIN-BUILD's catches, registered as \"lifted comparison operand atomization\", \"hash join index build\" and \"sort-merge join index build\" — each a decline: no value is made of the error, the scan meets it again where it always did; 73 -> 74 (2026-11-25, internal record of 2026-11-25 S2): XSLT:ERROR-CODE-NAME's IGNORE-ERRORS around ERROR-CODE-XPATH-QNAME, MOVED into src/ from test/qt3-driver.lisp's QT3-RAISED-CODE token for token (decision of 2026-11-25) — not a new handler, one the scan now sees — registered as \"error code rendering probe\": a refusal is the answer `no QName', and the code is then the string ERROR-CODE-QNAME gave; 72 -> 73 (2026-11-24, internal record of 2026-11-24 S2): EVAL::%ASSERTION-HOLDS-P's catch around an XSD 1.1 assertion's test and its $value, registered as \"XSD 1.1 assertion evaluation\" — XSD 1.1 Part 1 §3.13.4.1 makes an error in the test the answer false, a validity failure, never a value; 71 -> 72 (2026-11-16, internal record of 2026-11-16 S2): EVAL::LABEL-RECORD's catch around a labeled record type's integrity constraint, registered as \"integrity constraint predicate\" — spec:xquery-40#id-integrity-constraints makes a predicate whose evaluation fails a constraint not satisfied, and the answer is XPTY0004, never a value; 70 -> 71 (2026-11-05, internal record of 2026-11-05 S3): %OVERLAP-ATOMIC-DESIGNATOR's IGNORE-ERRORS around resolving an atomic name for substantive disjointness, registered as \"substantive disjointness atomic probe\" — a refusal is the answer `may overlap', which can only leave a coercion unrefused; 69 -> 70 (2026-11-04, internal record of 2026-11-04 S3): %COLLECTION-MEMBER-NODES's catch around a member's retrieval, under fn:collection's ignore-errors option only, registered as \"fn:collection's ignore-errors option\" — the draft requires the skip; 67 -> 69 (2026-10-29, internal record of 2026-10-29 S2): %XS-ERROR-CATEGORY's IGNORE-ERRORS around resolving the item type's name and %PARTIAL-APPLICATION-NAME's around the reference one argument longer, registered as \"xs:error category probe\" and \"partial application arity probe\" — each a refusal read as the answer `no', which can only leave the name absent or the type not xs:error; 65 -> 67 (2026-10-26, i21 integration): internal record of 2026-10-26 S8 (eff5bbea) relabels to a schema's atomic types — %RELABEL-TO-SCHEMA-TYPE's catch around XSD:VALIDATE-AGAINST-TYPE and %RELABEL-TARGET's IGNORE-ERRORS around resolving the name, registered as \"schema relabeling facet probe\" and \"relabel target resolution fallback\" — a refusal is the answer `not relabeled', which can only make the conversion door stricter; 66 -> 65 (2026-10-15, XForms Q2): COERCE-FN-ARG-BC's catch around the strict conversion of a typed-atomic argument is gone, and its registry row "backwards-compatible argument coercion" with it — XPath 3.1 §3.1.5.2 raises XPTY0004 when the value still does not match after the compatibility conversions, so the refusal is now the answer rather than the raw item passed on to die in a Lisp ETYPECASE; 67 -> 66 (2026-10-10, XO): ANALYZE-STRING-RESULT-VOCABULARY's catch around its one build is gone with the function — the engine's schemas are walked by XSD:ENGINE-SCHEMA-VOCABULARY from shipped files, and a file that will not walk is an error said at the call, not a result left untyped; 65 -> 67 (2026-10-10, W4 at integration): ATOMIC-ITEM-TYPE-SUBTYPE-P's two IGNORE-ERRORS around resolving each atomic name, registered as "function-test atomic subtyping fallback" — an unresolved name falls back to the keyword judgment, and the SequenceType's own door refuses it; W2 MOVED the union member-selection catch to CAST-TO-UNION-TYPE (count unchanged); 63 -> 65 (2026-10-10, T2 at integration): SEQ-TYPE-UNRESOLVED-NAME's and SCHEMA-TYPE-NAME-IN-SCOPE-P's probes for the static walk, registered as "static phase atomic item type probe" and "static phase kind-test TypeName probe" — a refusal is the answer `unresolved', which the walk refuses with XPST0051 / XPST0008; 62 -> 63 (2026-10-09, Q1): XQuery's constructor-name probe MOVED to EVAL's REQUIRE-RESOLVABLE-NAMES with the static analysis walk, registered as "static phase constructor-name probe" — a failure is the answer `unresolved', which the walk refuses with the name's own code; 61 -> 62 (2026-10-07, qt3-frontier): %ABSOLUTIZED-AGAINST-STATIC-BASE's catch around fn:resolve-uri, registered as "static-base absolutization" — a pair resolve-uri refuses keys no mapping, and the caller raises its own FODC0002 / FOUT1170; 60 -> 61 (2026-10-06, xslt30-residue): %RECOVERED-MESSAGE-CONTENT's catch around xsl:message's content, registered as "xsl:message content" — XSLT 3.0 §23.1 says such an error "does not cause the transformation to fail"; 59 -> 60 (2026-09-27, missing-functions): FN:STREAM-AVAILABLE's catch around reading and parsing the resource's prefix, registered as "stream availability probe" — a failure IS the answer false (XSLT 3.0 §18.1.3); 58 -> 59 (2026-09-26, packages-consolidation): EVALUATE-GLOBALS's catch around a global's value, which under *DEFER-GLOBAL-ERRORS* (a USED package's globals, evaluated on another package's behalf) binds a DYNAMIC error as XEVAL::DEFERRED-VARIABLE-ERROR and re-signals it on reference — the condition is KEPT, not discharged to a value, and a static error or any error outside that binding is re-signalled at once (XSLT 3.0 §2.14; accept-042); 57 -> 58 (2026-09-21, fn40-arity): %RELABELS-TO-DERIVED-P's probe of the xs: facet validators, registered as "4.0 relabeling value-space probe" — a validator that signals on an unexpected datum means "not in the value space", which can only make the conversion door stricter; 59 -> 57 (2026-09-18, xsl-number-attributes): XSL-NUMBER-TOKEN-START-P / -CHAR-P lost their IGNORE-ERRORS around SB-UNICODE:NUMERIC-VALUE — a token is now §12.4's alphanumeric run, read off GENERAL-CATEGORY, which never signals; 58 -> 59 (2026-09-16, hof-maps-drain): %COLLECT-TRY-ITEMS's catch for xsl:try in a sequence-valued body, registered as "xsl:try in a sequence-valued body"; 57 -> 58 (2026-09-07, evaluate): %EVALUATE-TARGET's XPST→XTDE3160 translation, registered as "xsl:evaluate target"; 55 -> 57 (2026-09-06, import-schema-residue): the typed-value parser hook's two list arms, registered as "annotation typed-value parser, list arms"; 54 -> 55 (2026-09-06, match-residue): CHECK-FUNCTION-REFERENCES's named-function-reference probe, registered as "XSLT static function check"; 52 -> 54 (2026-09-05, pattern-algebra): MATCH-PATTERN-FORWARD's and EVAL-PREDICATE-ON-NODE's catch-alls, registered as "XSLT forward-pattern match" and "XSLT pattern predicate"
  "Handlers the registry accounts for, measured 2026-08-13 (18),
   re-measured 2026-08-23 (28) when the scan learned to see the
   end-of-line spelling, re-measured 2026-08-24 (54) for item 17,
   section 13, and TIGHTENED to 50 the same day by item 17's review,
   which found four of the 26 \"benign\" sites were not: the three
   `version` parses (compiler.lisp x2, validate.lisp) and the as=
   :double arm all read untrusted stylesheet text with READ-FROM-
   STRING under IGNORE-ERRORS -- and the reader INTERNS a token into
   *PACKAGE* on its way to failing. Measured: version=\"ITEM17PROBESYM\"
   and select=\"'ITEM17DOUBLEPROBE'\" each left their symbol in
   COMMON-LISP-USER. Replaced by the engine's own parsers
   (PARSE-VERSION-DECIMAL over XN:PARSE-DECIMAL-STRING; XN:PARSE-XNUM),
   which intern nothing and need no handler -- four sites retired,
   not reclassified. 50 -> 49 on 2026-08-24 by item 18, which retired
   a FIFTH of the same kind: SCHEMA-TYPE-INSTANCE-OF-P interned a
   keyword from a schema type's local name under IGNORE-ERRORS, and
   now reads the value's own type stamp instead (FIND-SYMBOL for the
   xs: built-in arm that remains -- a keyword that does not already
   exist names no built-in). 49 -> 48 on 2026-08-24 by item 20, which
   deleted the as= :integer arm's lexical PARSE-INTEGER guess along
   with the other three permissive arms -- the function conversion
   rules do not guess at a lexical form, so there is nothing left to
   discharge. 48 -> 49 on 2026-08-26 by the untypedAtomic function
   conversion fix (narrative/untyped-atomic-fn-conversion-2026-08),
   which ADDS one TRANSLATION site: CAST-UNTYPED-FOR-TYPED-PARAMETER
   turns the datetime lexical parsers' uncoded conditions into
   FORG0001, the same move WITH-CAST-LEXICAL-ERRORS makes for the
   `cast as` door. Declared in *ERROR-DISCHARGE-SITES* above; the
   count moves because a site was ADDED, not because the scan
   changed. 49 -> 50 on 2026-08-28 by fn:parse-xml-fragment, also
   an ADDED site and also a TRANSLATION: the scaffold reader's
   refusals become FODC0006, exactly as fn:parse-xml's do next door. Item 17 as first written: IGNORE-ERRORS is a catch-all Guard 5 never counted at
   all (a different macro, not a different spelling of the two it
   scanned for), and three files that raise a spec-coded error
   (COMPILER.LISP, XSLT.LISP, VALIDATE.LISP -- measured by grepping
   every EVAL-ERROR/XSLT-ERROR/XSLT-COMPILE-ERROR/XPATH-TYPE-ERROR/
   XSLT-STATIC-ERROR call site in src/, not guessed) were never
   scanned at all. 26 new sites, all read and classified, not
   sampled:

     TRANSLATION (catch, re-signal with a spec code): compiler.lisp's
     inline/external xsl:import-schema loaders (XTSE0220 x2),
     external module resolution (XTSE0165), and the as= grammar
     probe that re-signals XTSE0020 one level up in its caller.

     DECLINE-ON-FAILURE, already documented at the site (a value
     that would break nothing new because CANONICAL-AS-TYPE's own
     floor already promises \"unchanged on any failure\", or a lax
     schema-validation annotator's own comment already promises
     \"leaves the rest untyped\"): compiler.lisp's version-string
     parse (x2 -- RETIRED by the review, see above),
     %CANONICAL-EQNAME-TOKEN, the #arity suffix parse;
     eval.lisp's diagnostic type/message-formatting fallbacks,
     KIND-TEST-TYPE-MATCHES-P's annotation-keyword resolution (x2),
     *ANNOTATION-VALUE-PARSER*'s documented decline, the analyze-
     string per-call lax validator, SCHEMA-TYPE-INSTANCE-OF-P's
     keyword intern; instructions.lisp's SB-UNICODE:NUMERIC-VALUE
     wrapper (x2) and its CODE-CHAR guard, and the :integer dedicated
     arm's own bare-string floor (item 20's territory; the :double
     arm's was RETIRED by the review, see above); xslt.lisp's
     per-document lax schema validator and its base-uri best-effort;
     validate.lisp's xsl:version parse (RETIRED by the review).

     FOUND WRONG, FIXED: ANALYZE-STRING-RESULT-VOCABULARY cached a
     BUILD FAILURE as NIL forever (the :UNBUILT sentinel only retries
     while it still reads :UNBUILT), degrading every future
     fn:analyze-string call to untyped result groups with nothing
     ever saying why -- the same class the optional-backend-silence
     arc closed a day earlier for a different site. Now WARNs once
     and stays a documented, visible degradation instead of a silent
     one; it moved from IGNORE-ERRORS to a registered translation
     site, net zero to the count.

   A RATCHET on the population. A new catch-all appearing in engine
   source fails the gate until someone classifies it — which is the
   whole point, because the two this engine has been bitten by were
   both invisible until something new was thrown beneath them.

   It has since fired on its author twice: once when three sites were
   changed to bind and record (the scan was counting the bare
   spelling and reported the population DROPPING), and once when
   evaluate-with-diagnosis added a twelfth, and once when the focus
   report's two rendering fallbacks made fourteen. THREE TIMES IN ONE
   DAY it stopped the gate until the change was accounted for, which
   is the entire behaviour being paid for — and every one of those was
   its own author adding a catch-all without noticing.

   FOURTH time, 2026-08-13 (14 -> 15): the `$v` pattern matcher reads
   the variable from the live environment and discharges a failure to
   NIL. That one is DELIBERATE and belongs here rather than being
   removed — a pattern is asked about every candidate node, so a
   template whose match= names a variable out of scope must simply not
   apply, not abort the dispatch. The guard cannot know that; it can
   only insist that somebody says it.

   FIFTH time, 2026-08-13 (15 -> 16): the anchored-pattern matcher
   (`$v/baz`, `doc('x')//foo`) evaluates its anchor at match time and
   discharges a failure to non-match. Identical in kind to the `$v`
   entry above and deliberate for the identical reason — a pattern is
   asked about every candidate node, so an anchor that cannot be
   evaluated here means this template does not apply, not that the
   transform is over.

   SIXTH time, 2026-08-21 (16 -> 17): cast-to-schema-type's UNION arm
   (schema-aware arc 3) tries each member type in declaration order
   and discharges a member's refusal — which is XSD's own membership
   algorithm, not a swallowed fault; all-members-refused re-raises as
   FORG0001. Registry entry `union member cast selection`. The
   ratchet fired exactly as designed, in the same gate run that
   caught the same arc storing composed content models over a pinned
   local-only contract — two different tripwires, one run, both
   right.

   SEVENTH time, 2026-08-21 (17 -> 18): DESCRIBE-XDM-VALUE
   (inspection-enhancements-2026-08 item 3, the value-shape describer
   built from the castable-006 diagnosis) wraps its whole body in a
   catch-all to keep its own never-signals contract — a diagnostic
   tool that errors on the value it is diagnosing is worse than one
   that reports an approximate :OTHER. Registry entry `value shape
   description fallback`.

   EIGHTH time, 2026-08-23 (18 -> 28), and this one is the
   INSTRUMENT's: the review of typing-rung item 15 found a catch-all
   the scan had not counted because it was spelt `(error ()` at the
   END of a line with the body on the next -- the shape list ends
   each spelling in a space, and a newline is not a space. Widening
   the scan to the end-of-line spelling surfaced TEN pre-existing
   handlers the ratchet had never seen, all of one kind -- TRANSLATION
   sites that catch and RE-SIGNAL with a spec code, never discharging
   to a value: convert-fn-item's numeric promotion (-> fn-conversion-
   error), regex compile-pattern (-> FORX0002), fn:parse-xml (->
   FODC0006), unparsed-text-read-file (-> FOUT1190), the pattern
   compiler (-> XTSE0340), exec-map's duplicate-key recode (FOJS0003
   -> XTDE3365), xsl:evaluate's parse (-> XTDE3160) and as= (->
   XTTE3210), analyze-string's FORX recode (-> XTDE1140), and
   exec-try's catch, which IS the spec (section 6.4, recorded there).
   The item-15 catch-all that exposed all this was removed, not
   registered. The count is now true; the ten are classified above
   by what they do, and any of them turning into a value-discharge is
   a change this ratchet will now see.

   50 -> 51 on 2026-08-31 by the function-conversion census, and this
   one is a VALUE-DISCHARGE that is kept deliberately rather than a
   translation. FN-SEQ-TYPE-IR parses each SequenceType F&O declares
   into the engine's own IR by handing it to the engine's own XPath
   parser; a type the parser cannot read discharges to NIL, which means
   no §3.1.5.2 check runs for that argument position. That is a refusal
   silently NOT MADE — the exact failure mode the census exists to
   close — so it would be the wrong default, and it is not the default:
   it is LOGGED via RECORD-DISCHARGE, and `fn-conversion-census`'s
   closure leg asserts that every declared argument type parses, so in a
   healthy tree the handler cannot fire without the gate going red and
   naming the type. What it buys is that a future F&O revision with a
   type this engine cannot yet read degrades one position instead of
   breaking every call to that function.")

(defun test-guard-discharge-registry ()
  "Declared discharge behaviour is MEASURED, and the population is
   ratcheted."
  (format t "~%--- Guard 5: error discharge registry ---~%")
  ;; 1. The population has not grown behind the registry's back.
  (check "guard5 no undeclared discharge handler has appeared"
         *declared-discharge-handler-count* (count-discharge-handlers))
  ;; 2. Every semantic site declares what it lets through.
  (dolist (site *error-discharge-sites*)
    (when (getf site :semantic)
      (check (format nil "guard5 ~a declares its discharges" (getf site :name))
             t (and (getf site :discharges) t))))
  ;; 3. `castable as` behaves as declared — discharged and propagated
  ;;    both measured, because declaring a propagate set that is never
  ;;    exercised is the same as not having one.
  (check "guard5 castable DISCHARGES a conversion failure"
         :false
         (handler-case (cl-xml-vocabularies/eval:evaluate-xpath
                        "'abc' castable as xs:integer")
           (error (c) (list :error (princ-to-string c)))))
  ;; xs:nosuchtype is XQST0052, the castable target's code (XPath 3.1
  ;; §3.14.2 Cast, which XPath 3.1 §3.14.3 Castable takes its target from); it
  ;; pinned SequenceType's XPST0051 until 2026-10-08.
  (dolist (row '(("'1' castable as nosuch:integer" "XPST0081")
                 ("'1' castable as xs:nosuchtype"  "XQST0052")
                 ;; a map cannot be atomized: XPath 3.1 §3.14.3 Castable
                 ("map { 1 : 2 } castable as xs:integer" "FOTY0013")))
    (destructuring-bind (expression code) row
      (check (format nil "guard5 castable PROPAGATES ~a" code)
             code
             (handler-case (progn (cl-xml-vocabularies/eval:evaluate-xpath expression)
                                  :no-error)
               (error (c) (let ((text (princ-to-string c)))
                            (if (search code text) code text))))
             :test #'equalp)))
  ;; 4. A dynamic error in a match-pattern predicate is "does not
  ;;    match" — XSLT 3.0 §5.5.4 Errors in Patterns, verbatim: "A
  ;;    dynamic error or type error that occurs during the evaluation
  ;;    of a pattern against a particular item has the effect that the
  ;;    item being tested is treated as not matching the pattern. The
  ;;    error does not cause the transformation to fail". Until
  ;;    2026-09-05 this cell pinned the OPPOSITE (the error propagating)
  ;;    as a discharge-scope discipline; the REC decides the behaviour,
  ;;    and the discipline is kept as the second half: the discharge is
  ;;    RECORDED, never silent (registry site "XSLT pattern predicate").
  (let* ((log-entries nil)
         ;; LET*, not LET: RESULT's init form SETFs LOG-ENTRIES, which
         ;; under a parallel LET named a binding not yet made.
         (result
          (cl-xml-vocabularies/eval:with-discharge-log (log)
            (prog1
                (handler-case
                    (xslt:transform-string
                     (coerce "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'><xsl:output method='text'/><xsl:template match='/'><xsl:apply-templates select='//b'/></xsl:template><xsl:template match='b[1 idiv 0]'>M</xsl:template><xsl:template match='b'>F</xsl:template></xsl:stylesheet>"
                             '(simple-array character (*)))
                     (coerce "<doc><b>x</b></doc>" '(simple-array character (*))))
                  (error (c) (list :error (princ-to-string c))))
              (setf log-entries (cl-xml-vocabularies/eval:discharge-log-entries log))))))
    (check "guard5 an erroring match predicate is `does not match' (§5.5.4), the other rule fires"
           "F" result :test #'equal)
    (check "guard5 … and the discharge is RECORDED, not silent"
           t (and (find "XSLT pattern predicate" log-entries
                        :key (lambda (e) (getf e :site)) :test #'equal)
                  (find :FOAR0001 log-entries :key (lambda (e) (getf e :code)))
                  t))))

;;; ===================================================================
;;; Guard 6 — raises(construct), DERIVED, and discharge totality
;;; ===================================================================
;;;
;;; The exhaustiveness half. Guard 5 checks that DECLARED codes behave
;;; as declared; it cannot check that the declaration COVERS what can
;;; actually reach the handler. That needs raises(construct).
;;;
;;; RECOVERABLE, AND FREE. Every QT3 test-set is named after the
;;; construct it tests, and its cases assert error codes as
;;; `<error code="…"/>`. So the union of codes asserted in a set is an
;;; empirical raises() for that construct — 221 sets, 129 distinct
;;; codes, and the whole scan takes well under a second.
;;;
;;; SO IT IS DERIVED, NOT CACHED. Caching it would be the maintained-
;;; list failure this project keeps finding; the suite is the source
;;; and it is cheap enough to read every time. `select-tests.lisp`
;;; carries the same rule in its header for the same reason.
;;;
;;; IT IS A LOWER BOUND, and says so. The suite exercises what it
;;; exercises; a code the spec permits but no case asserts will not
;;; appear. A lower bound is still enough to find an UNCLASSIFIED
;;; code, which is what this is for — and on its first run it found
;;; one: prod/CastableExpr declares XPST0080, this engine had no such
;;; code, and `'x' castable as xs:NOTATION` answered TRUE.

(defun qt3-declared-raises (set-name)
  "Error codes the QT3 set SET-NAME asserts, as keywords.

   Read from the test-set file each time. A textual scan for
   `<error code=` rather than a parse: the question is which codes the
   file mentions, the answer does not depend on document structure,
   and a parse would be slower for no more truth."
  (let* ((path (qt3-path (format nil "~a.xml" set-name)))
         (codes '()))
    (when (probe-file path)
      (with-open-file (in path :external-format '(:utf-8 :replacement #\?))
        (loop for line = (read-line in nil)
              while line
              do (let ((start 0))
                   (loop for hit = (search "<error code=\"" line :start2 start)
                         while hit
                         do (let* ((from (+ hit 13))
                                   (to (position #\" line :start from)))
                              (when to
                                (pushnew (intern (subseq line from to) :keyword)
                                         codes))
                              (setf start (or to (length line)))))))))
    codes))

(defparameter *castable-reachable-set* "prod/CastableExpr"
  "The QT3 set whose declared codes bound what `castable as` must
   classify. Named rather than inlined so the guard says WHERE its
   notion of reachable comes from.")

(defparameter *castable-unclassified-known* '(:XPST0003 :XQST0052 :FOTY0013)
  "Codes in the reachable set this engine does not classify, declared.

   XPST0003 is a grammar error — it cannot reach a handler that only
   runs after a successful parse. XQST0052 is XQuery-only. FOTY0013
   is the function-item typed-value error, unreachable from castable's
   operand in this engine's fragment.

   Declared rather than filtered so each exclusion is an argument
   someone made, and a NEW unclassified code fails the gate.")

(defun test-guard-discharge-totality ()
  "Every code that can reach `castable as` is classified."
  (format t "~%--- Guard 6: raises() derived, discharge totality ---~%")
  (let ((reachable (qt3-declared-raises *castable-reachable-set*)))
    (check "guard6 raises() is recoverable from the suite at all"
           t (and (> (length reachable) 3) t))
    ;; Every reachable code is either declared static (propagates),
    ;; declared unreachable-here, or discharged as a conversion
    ;; failure. Nothing may be merely unmentioned.
    (dolist (code reachable)
      (let ((classified
              (or (cl-xml-vocabularies/eval:static-error-code-p code)
                  (member code *castable-unclassified-known*)
                  ;; everything else is a conversion failure, which is
                  ;; the question castable asks
                  (member code '(:FOAR0001 :FOAR0002 :FODT0001 :FODT0002
                                 :FOCA0001 :FOCA0002 :FOCA0003 :FOCA0006
                                 :FORG0001 :FORG0006 :XPTY0004 :XPTY0117
                                 :XPDY0002 :XPST0005 :XPST0017 :XQST0034)))))
        (check (format nil "guard6 ~a is classified for castable" code)
               t (and classified t))))))

;;; ===================================================================
;;; Guard 7 — discharge capture
;;; ===================================================================
;;;
;;; A propagated error surfaces and can be read. A discharged one is
;;; GONE, and the caller sees a `false` with no story. Capture belongs
;;; at the discharge sites and nowhere else, because that is the only
;;; place information is destroyed — and it costs one NIL test on the
;;; happy path, where maintaining a frame stack per construct would
;;; cost on every evaluation and fight the streaming direction.

(defun test-guard-discharge-capture ()
  "Discharges are recorded, and every one carries a spec code."
  (format t "~%--- Guard 7: discharge capture ---~%")
  (cl-xml-vocabularies/eval:with-discharge-log (log)
    (cl-xml-vocabularies/eval:evaluate-xpath "'abc' castable as xs:integer")
    (let ((entries (cl-xml-vocabularies/eval:discharge-log-entries log)))
      (check "guard7 a discharge is recorded" 1 (length entries))
      (check "guard7 the record names its site"
             "castable as" (getf (first entries) :site) :test #'equalp)
      (check "guard7 the record carries the code"
             :FORG0001 (getf (first entries) :code))))
  ;; Nothing is recorded when nothing is discharged — a log that fills
  ;; up on success would be noise an investigator has to filter.
  (cl-xml-vocabularies/eval:with-discharge-log (log)
    (cl-xml-vocabularies/eval:evaluate-xpath "'12' castable as xs:integer")
    (check "guard7 a successful cast records nothing"
           0 (length (cl-xml-vocabularies/eval:discharge-log-entries log))))
  ;; EVERY discharge carries a spec code. Found by the log's first
  ;; run: 4 of 13 arrived with code NIL, all from the datetime and
  ;; duration lexical parsers, whose own diagnostics carry no code. A
  ;; condition crossing a discharge site uncoded cannot be classified
  ;; static or dynamic, so the class dispatch protecting `castable`
  ;; could not protect it.
  (cl-xml-vocabularies/eval:with-discharge-log (log)
    (dolist (target '("xs:integer" "xs:decimal" "xs:double" "xs:date" "xs:time"
                      "xs:dateTime" "xs:duration" "xs:dayTimeDuration"
                      "xs:yearMonthDuration" "xs:boolean" "xs:hexBinary"
                      "xs:base64Binary" "xs:anyURI" "xs:QName" "xs:gYear"))
      (handler-case (cl-xml-vocabularies/eval:evaluate-xpath
                     (format nil "'zzz' castable as ~a" target))
        (error () nil)))
    (let* ((entries (cl-xml-vocabularies/eval:discharge-log-entries log))
           (uncoded (remove-if (lambda (e) (getf e :code)) entries)))
      (check "guard7 discharges were actually exercised"
             t (> (length entries) 8))
      (check "guard7 every discharge carries a spec code"
             0 (length uncoded))))
  ;; The diagnosis entry point: gated, and usable AFTER the fact.
  ;; Nothing has to be recorded speculatively, because evaluation is
  ;; deterministic given the expression and environment — a caller who
  ;; finds an answer suspicious can simply ask again.
  (multiple-value-bind (result discharges)
      (cl-xml-vocabularies/eval:explain-evaluation "'abc' castable as xs:integer")
    (check "guard7 explain-evaluation returns the same answer" :false result)
    (check "guard7 and the discharge behind it" :FORG0001
           (getf (first discharges) :code)))
  (multiple-value-bind (result discharges)
      (cl-xml-vocabularies/eval:explain-evaluation "'12' castable as xs:integer")
    (check "guard7 a clean evaluation explains nothing" :true result)
    (check "guard7 and reports no discharges" 0 (length discharges)))
  ;; The fast path must stay fast: no capture unless asked.
  (check "guard7 capture is OFF by default"
         nil cl-xml-vocabularies/eval:*discharge-log*)
  ;; And the class split is what retired the hand-kept code list.
  (check "guard7 a static code is classified static"
         t (cl-xml-vocabularies/eval:static-error-code-p :XPST0080))
  (check "guard7 a dynamic code is not"
         nil (and (cl-xml-vocabularies/eval:static-error-code-p :FORG0001) t)))

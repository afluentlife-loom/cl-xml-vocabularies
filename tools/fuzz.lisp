;;;; fuzz.lisp — generated XPath the corpus never thought of.
;;;;
;;;; STAGE 0: atomics, no context document. Scope and staging in
;;;; docs/fuzzer-scope.md; narrative in memory/narrative/fuzzer-2026-08.md.
;;;;
;;;; WHY THIS EXISTS, as one measurement on somebody else's project.
;;;; pgrust passed all 46,066 PostgreSQL regression queries, Kani-verified
;;;; a third of its function surface, ran differential fuzzing and a
;;;; simulation-testing engagement — and SQLsmith segfaulted it on
;;;; `SELECT numrange_subdiff(1,1);` within days of release. A
;;;; verification stack stronger than this one in three dimensions was
;;;; defeated by a generator nobody on the project ran.
;;;;
;;;; Every instrument in this repo's gate runs CURATED input: the W3C
;;;; corpus, the hand corpus, the real-workload volumes, or a
;;;; differential over one of those. Not one of them generates an
;;;; expression nobody thought of. That is the gap.
;;;;
;;;; THE OUTPUT IS NOT A PASS COUNT. It is a ledger of minimised
;;;; reproducible failures, each one a rule the corpus does not encode.
;;;; REPLAY-LEDGER turns that ledger into a regression suite that grows
;;;; without anybody writing a test.
;;;;
;;;; ---------------------------------------------------------------
;;;; WHY IR AND NOT TEXT
;;;;
;;;; SQLsmith generates an AST, not a string, and the same four reasons
;;;; apply here, each sufficient on its own:
;;;;
;;;;   1. TYPED generation needs the signatures. A grammar walker emits
;;;;      `substring(true(), 'a')` and the oracle then compares error
;;;;      codes forever. A walker that consults *FN-SIGNATURES* and
;;;;      +CAST-MATRIX+ emits mostly well-typed expressions, so the
;;;;      oracle compares ANSWERS. Both regimes are wanted; the
;;;;      interesting one needs types, and types live on the tree.
;;;;   2. Minimisation is subtree replacement. Shrinking text re-parses
;;;;      every candidate.
;;;;   3. The Swift evaluator already consumes IR JSON through the
;;;;      emit-qt3-cases bridge, so generated cases reach a third
;;;;      opinion for free (stage 3).
;;;;   4. `parse(unparse(ir)) == ir` is a PARSER differential this repo
;;;;      does not otherwise have. The unparser is the cost of the
;;;;      decision and this is the first thing it buys back.
;;;;
;;;; The unparser prints WHAT IT IS GIVEN. It must never normalise,
;;;; reorder or repair the IR to make it print: an unparser that fixes
;;;; things up is a second parser with its own opinions, and the
;;;; round-trip check would then be checking those opinions against
;;;; themselves.
;;;;
;;;; ---------------------------------------------------------------
;;;; WHY A WRAPPER STYLESHEET
;;;;
;;;; The SaxonC-HE binding in the sibling saxon-xslt system exposes
;;;; exactly one entry point — `transform-string`. There is no XPath
;;;; API in the shim (checked: the dylib exports twelve symbols, all
;;;; transform or lifecycle). So every generated expression is embedded
;;;; in a stylesheet and both processors are asked the same question
;;;; through the same door.
;;;;
;;;; The wrapper emits ONE ELEMENT PER ITEM, not a joined string:
;;;;
;;;;   <r><i t="int">1</i><i t="str">a</i></r>
;;;;
;;;; because cardinality is exactly what a joined string hides — `()`
;;;; and `''` both render as nothing, and a sequence-arity bug is the
;;;; kind this is hunting. The `t` attribute is a fixed `instance of`
;;;; ladder over the generatable types, ordered so subtypes are tested
;;;; before supertypes (integer before decimal). It is there because
;;;; string value alone cannot tell 1 from 1.0 from '1', and numeric
;;;; promotion is a live bug class in this engine.
;;;;
;;;; WHAT STAGE 0 THEREFORE DOES NOT COMPARE, said plainly because a
;;;; denominator that is quietly chosen is not a measurement: type
;;;; distinctions FINER than that ladder (xs:long vs xs:integer,
;;;; xs:anyURI vs xs:string) are invisible here. They are Stage 1+
;;;; work, or a longer ladder if the findings say it matters.
;;;;
;;;; ---------------------------------------------------------------
;;;; OUTCOME CLASSES, in severity order
;;;;
;;;;   :INTERNAL       our side raised something that is not a spec
;;;;                   error — a TYPE-ERROR, an SB-KERNEL condition,
;;;;                   stack or heap exhaustion. THE SEGFAULT
;;;;                   ANALOGUE. Always a finding; a conformant
;;;;                   processor's only permitted answers are a value
;;;;                   or a coded error.
;;;;   :SELF-DISAGREE  our stylesheet path and our direct
;;;;                   EVALUATE-XPATH path disagree about whether the
;;;;                   expression succeeds, or about the code. Free
;;;;                   (no Saxon), and it is a real class: the two
;;;;                   paths are supposed to be the same evaluator.
;;;;   :ROUNDTRIP      parse(unparse(ir)) is not ir. Either the parser
;;;;                   or the unparser is wrong; both are ours.
;;;;   :DISAGREE       both processors produced output, canonical
;;;;                   forms differ.
;;;;   :CODE-MISMATCH  both refused, different error codes.
;;;;   :OURS-ONLY      we refused, Saxon answered.
;;;;   :SAXON-ONLY     Saxon refused, we answered.
;;;;   :SAXON-INTERNAL Saxon CRASHED (Java backtrace / "Internal
;;;;                   error") where we answered — the oracle's own
;;;;                   :INTERNAL, kept apart from refusals so it is
;;;;                   not counted against us.
;;;;   :AGREE          both answered, canonical forms equal.
;;;;   :BOTH-REFUSED   both refused with the same code.
;;;;   :BOTH-REFUSED-UNCODED
;;;;                   both refused, and Saxon reported no code to
;;;;                   compare against. SaxonC-HE does this for every
;;;;                   refusal through the current shim (measured), so
;;;;                   this is the common case, not an edge one.
;;;;
;;;; ONE-SIDED REFUSALS ARE TALLIED, NOT FAILED — the lesson
;;;; saxon-differential.lisp already records: a suite that reddens the
;;;; gate for a known feature gap stops being read. Drift in the RATIO
;;;; is the signal. The same goes for :CODE-MISMATCH, where the spec
;;;; frequently permits more than one code.
;;;;
;;;; ---------------------------------------------------------------
;;;; THE SEED IS THE CASE
;;;;
;;;; Generation runs off SB-EXT:SEED-RANDOM-STATE from an integer, the
;;;; precedent tools/mutation-differential.lisp set. A finding records
;;;; its seed AND its SBCL version, because a seeded random state is
;;;; reproducible within an implementation version and not across one.
;;;; The minimised IR is recorded too, and REPLAY-LEDGER replays THAT
;;;; rather than the seed — so a finding survives an SBCL upgrade and
;;;; a change to the generator.
;;;;
;;;; ---------------------------------------------------------------
;;;; TO RUN (about a minute for 200 seeds with Saxon; seconds without)
;;;;
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;     --eval '(asdf:load-system :cl-xml-vocabularies/impl)' \
;;;;     --load tools/fuzz.lisp \
;;;;     --eval '(fuzz:run :seeds 200 :verbose t)'
;;;;
;;;; Saxon is OPTIONAL. Without it the Saxon-dependent classes are not
;;;; produced and the run reports which legs it actually ran, rather
;;;; than a smaller number that looks like the same measurement.

(unless (find-package "CL-XML-VOCABULARIES/XSLT")
  (asdf:load-system "cl-xml-vocabularies/impl"))
(unless (find-package "SAXON-DIFFERENTIAL")
  (load (merge-pathnames "tools/saxon-differential.lisp"
                         (asdf:system-source-directory :cl-xml-vocabularies))))

(defpackage #:fuzz
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:ev #:cl-xml-vocabularies/eval)
                    (#:parser #:cl-xml-vocabularies/parser)
                    (#:sdiff #:saxon-differential))
  (:export #:run #:replay-ledger #:check #:promote
           #:hold-per-backend #:expectation #:expectation-cells
           #:generate #:unparse #:classify-one
           #:*pool* #:*ledger-directory* #:*allowlist*))

(in-package #:fuzz)

;;; ===================================================================
;;; Generatable types
;;; ===================================================================
;;;
;;; The atomic families Stage 0 knows how to BUILD a literal for. A
;;; function whose signature mentions anything outside this set is not
;;; in the pool — no node(), no map(), no array(), no function().
;;; Widening this list is how the pool grows; it is deliberately one
;;; list rather than a predicate scattered over the generator.

(defparameter *atomic-types*
  '("xs:integer" "xs:decimal" "xs:double" "xs:string" "xs:boolean")
  "The types the generator can produce a value of directly.")

(defparameter *type-aliases*
  '(("xs:anyAtomicType" . :any) ("item()" . :any)
    ("xs:numeric" . "xs:double")
    ;; F&O writes several parameters as xs:double where any numeric is
    ;; accepted by promotion; generating a double for them is correct
    ;; and generating an integer is also correct, so :any-numeric lets
    ;; the generator exercise the promotion path rather than avoid it.
    ("xs:float" . "xs:double")
    ("xs:anyURI" . "xs:string")
    ("xs:untypedAtomic" . "xs:string")
    ("xs:NCName" . "xs:string")
    ("xs:nonNegativeInteger" . "xs:integer")
    ("xs:long" . "xs:integer")
    ("xs:int" . "xs:integer"))
  "Signature spellings mapped onto a type the generator can build.
   A mapping here is a claim that a value of the RIGHT-hand type is
   substitutable in that argument position by promotion or subsumption
   — not that the types are equal.")

(defun %strip-occurrence (type-string)
  "TYPE-STRING without its trailing occurrence indicator.
   Returns (values base indicator) where indicator is :ONE :? :* :+."
  (let* ((s (string-trim " " type-string))
         (n (length s)))
    (if (zerop n)
        (values s :one)
        (case (char s (1- n))
          (#\? (values (subseq s 0 (1- n)) :?))
          (#\* (values (subseq s 0 (1- n)) :*))
          (#\+ (values (subseq s 0 (1- n)) :+))
          (t   (values s :one))))))

(defun %resolve-type (base)
  "BASE mapped onto a generatable type, or NIL if Stage 0 cannot build
   one. :ANY means the generator may pick freely."
  (cond ((member base *atomic-types* :test #'string=) base)
        ((cdr (assoc base *type-aliases* :test #'string=)))
        (t nil)))

;;; ===================================================================
;;; The function pool — declared data, not a hand-written list
;;; ===================================================================
;;;
;;; SQLsmith introspects pg_catalog for the functions, types and
;;; operators it may call. The equivalent here is already Lisp data:
;;; FN::*FN-SIGNATURES* carries (name arity arg-types return-type) for
;;; 93 functions with their F&O types. The pool is DERIVED from it, so
;;; a function implemented tomorrow is fuzzed tomorrow with no edit
;;; here — and one whose signature moves out of the atomic set drops
;;; out rather than silently generating ill-typed calls.

(defparameter *excluded-functions*
  '(;; Context-dependent: no context item exists in Stage 0, so these
    ;; would generate XPDY0002 on both sides forever — noise, not
    ;; signal. Stage 1 supplies a context and takes the exclusion out.
    "string" "data" "number" "boolean" "not" "position" "last"
    ;; XSLT 3.0 streaming accessors — context-dependent, and available
    ;; on the stylesheet path but not to bare EVALUATE-XPATH, so they
    ;; manufacture :SELF-DISAGREE that says nothing about the engine.
    "snapshot" "copy-of" "current" "current-group" "current-grouping-key"
    "current-merge-group" "current-merge-key" "has-children"
    "local-name" "name" "namespace-uri" "root" "string-length"
    "normalize-space" "base-uri" "document-uri" "nilled" "node-name"
    ;; Nondeterministic or environment-dependent: two processors are
    ;; ENTITLED to differ, so a disagreement here is not a finding.
    "current-date" "current-time" "current-dateTime" "implicit-timezone"
    "static-base-uri" "default-collation" "random-number-generator"
    "generate-id" "doc" "doc-available" "collection" "uri-collection"
    "unparsed-text" "unparsed-text-lines" "unparsed-text-available"
    "trace" "error" "environment-variable" "available-environment-variables")
  "Names kept out of the pool, each for a stated reason. An entry with
   no reason is a bug hidden behind a filter.")

(defstruct (fnspec (:conc-name fs-))
  (name "" :type string)
  (arity 0 :type fixnum)
  (arg-types nil :type list)            ; resolved generatable types
  (return-type nil))

(defun %build-pool ()
  "The pool, derived from FN::*FN-SIGNATURES*. A signature is usable
   when every argument type resolves and the name is not excluded."
  (let ((sigs (symbol-value (find-symbol "*FN-SIGNATURES*" "CL-XML-VOCABULARIES/FN")))
        (pool '()))
    (dolist (sig sigs (nreverse pool))
      (destructuring-bind (name arity arg-types return-type) sig
        (unless (member name *excluded-functions* :test #'string=)
          (let ((resolved
                  (loop for a in arg-types
                        for base = (%strip-occurrence a)
                        for r = (%resolve-type base)
                        unless r do (return :unusable)
                          collect r)))
            (unless (eq resolved :unusable)
              (push (make-fnspec :name name :arity arity
                                 :arg-types resolved
                                 :return-type return-type)
                    pool))))))))

(defvar *pool* nil
  "The generatable function pool. Built on first use; REBUILD-POOL to
   refresh after loading new functions into the image.")

(defun rebuild-pool ()
  (setf *pool* (coerce (%build-pool) 'vector)))

(defun pool ()
  (or *pool* (rebuild-pool)))

;;; ===================================================================
;;; Random helpers — every one takes the state explicitly
;;; ===================================================================

(defun %pick (sequence state)
  (elt sequence (random (length sequence) state)))

(defun %chance (n state)
  "True one time in N."
  (zerop (random n state)))

;;; ===================================================================
;;; The atomic value pool
;;; ===================================================================
;;;
;;; The generator's own bias is a risk the scope names: a generator
;;; that never emits (), NaN or the empty string never finds the bugs
;;; that live there. So the pool is DECLARED DATA, reviewable as such,
;;; and it leads with the awkward values rather than appending them.

(defparameter *integers*
  '(0 1 2 10 42
    2147483647 2147483648             ; xs:int boundary
    9223372036854775807               ; xs:long max
    9223372036854775808
    100000000000000000000)            ; beyond 64 bits: xs:integer is unbounded
  "Integer literals, NON-NEGATIVE. See THE PARSER'S IMAGE below.")

(defparameter *decimals*
  '(0 1/2 3/2 9/4 1/10 1/100 123456789/100 1/1000)
  "Decimal literals as exact rationals with terminating expansions,
   NON-NEGATIVE. Stored as rationals because that is what the parser
   produces for a decimal literal; %DECIMAL-TEXT renders them back
   exactly.")

(defparameter *doubles*
  '(0.0d0 1.0d0 0.5d0 1.0d-7 1.5d3 1.0d100 1.2345678901234567d20)
  "Finite double literals, NON-NEGATIVE. INF, -INF and NaN have no
   literal syntax in XPath and are generated as xs:double('INF') and
   friends — see %GEN-DOUBLE.")

;;; -------------------------------------------------------------------
;;; THE PARSER'S IMAGE — the generator's binding invariant
;;; -------------------------------------------------------------------
;;;
;;; THE GENERATOR MAY ONLY EMIT IR THAT PARSE-XPATH ITSELF PRODUCES.
;;; Anything else makes :ROUNDTRIP fire on the generator rather than on
;;; the engine, and a finding class that reports the harness is a class
;;; nobody will read twice.
;;;
;;; Measured on the first run of this file (40 seeds, 21 :ROUNDTRIP,
;;; every one of them the harness): three ways the first generator left
;;; the image, none of them an engine defect.
;;;
;;;   - NEGATIVE NUMERIC LITERALS. There is no such thing in XPath.
;;;     `-5` is unary minus applied to `5`, and the parser says
;;;     (:NEG (:NUMBER 5)). A pool holding -5 emitted (:NUMBER -5),
;;;     which unparses to "-5" and parses back to (:NEG (:NUMBER 5)) —
;;;     never equal, and worse, a pool holding both -5 and :NEG could
;;;     emit "--5".
;;;   - ONE-ITEM SEQUENCES. `(x)` is x; the parser never builds
;;;     (:SEQUENCE x). GENERATE now emits zero or two-or-more.
;;;   - The two compounding: (:NEG (:NUMBER -9223372036854775808))
;;;     unparsed to "--9223372036854775808".
;;;
;;; The fix went in the GENERATOR, deliberately, not in the unparser.
;;; The unparser was right both times — given (:NUMBER -1/2) it printed
;;; "-0.5", which is a faithful rendering of what it was handed. Making
;;; it "fix up" such a node into a :NEG would have been exactly the
;;; second-parser-with-opinions this file's header refuses, and it
;;; would have hidden the generator bug instead of reporting it.
;;;
;;; With the invariant held, :ROUNDTRIP means the parser or the
;;; unparser is wrong. That is the only reading that makes the class
;;; worth having.

(defun %maybe-negate (ir state)
  "IR, or unary minus applied to it. The ONLY way this generator
   produces a negative value, because it is the only way XPath has."
  (if (%chance 3 state) (list :neg ir) ir))

(defparameter *strings*
  '("" " " "a" "abc" "  leading and trailing  "
    "with 'apostrophe'" "with \"quote\""
    "with <angle> & ampersand"
    "0" "1" "-1" "1.5" "true" "false" "NaN" "INF"
    "  12  "                            ; casts to a number after trimming
    "λ" "𝔘" "a
b")
  "String literals. The numeric-looking ones matter because they are
   what cast and comparison disagree about; the markup one matters
   because it must survive the wrapper's escaping.")

;;; ===================================================================
;;; Random helpers — every one takes the state explicitly
;;; ===================================================================

;;; ===================================================================
;;; The generator
;;; ===================================================================
;;;
;;; Type-directed: GEN-EXPR is asked for a type and returns IR that
;;; SHOULD have it. "Should" is doing real work — the generator is not
;;; a type checker, and an expression it believes is xs:integer may be
;;; xs:decimal after promotion. That is deliberate. A generator that
;;; only emitted provably-typed expressions would never generate the
;;; promotion cases, which is where this engine's bugs have actually
;;; been.
;;;
;;; DEPTH is a budget, not a target: at zero the generator must return
;;; a leaf, which is what stops the recursion and what keeps minimised
;;; findings small.

(defun %gen-integer (state)
  (%maybe-negate `(:number ,(%pick *integers* state)) state))

(defun %gen-decimal (state)
  (%maybe-negate `(:number ,(%pick *decimals* state)) state))

(defun %gen-double (state)
  ;; One time in six, a special value — which has no literal form and
  ;; must go through the constructor function.
  (if (%chance 6 state)
      `(:call (:qfunc "xs" "double") (:literal ,(%pick '("INF" "-INF" "NaN") state)))
      (%maybe-negate `(:number ,(%pick *doubles* state)) state)))

(defun %gen-string (state)
  `(:literal ,(%pick *strings* state)))

(defun %gen-boolean (state)
  (list (if (%chance 2 state) "true" "false")))

(defun %gen-leaf (type state)
  (let ((type (if (eq type :any) (%pick *atomic-types* state) type)))
    (cond ((string= type "xs:integer") (%gen-integer state))
          ((string= type "xs:decimal") (%gen-decimal state))
          ((string= type "xs:double")  (%gen-double state))
          ((string= type "xs:string")  (%gen-string state))
          ((string= type "xs:boolean") (%gen-boolean state))
          (t (%gen-integer state)))))

(defparameter *numeric-ops* '(:+ :- :* :div :idiv :mod)
  "Arithmetic heads. IDIV and MOD are in because division by zero and
   the integer-only restriction are exactly the corners wanted.")

(defparameter *general-comparisons* '(:= :/= :< :<= :> :>=))
;; :/= and not :!= — the parser's head for `!=`. Guessed wrong on the
;; first cut and every `!=` expression came back :ROUNDTRIP, which is
;; the check doing its job on the harness.
(defparameter *value-comparisons* '(:eq :ne :lt :le :gt :ge))

(defun %numeric-type-p (type)
  (member type '("xs:integer" "xs:decimal" "xs:double") :test #'string=))

(defun %gen-call (state depth)
  "A call to a pooled function, arguments generated to its signature."
  (let* ((spec (%pick (pool) state))
         (args (loop for at in (fs-arg-types spec)
                     collect (gen-expr at state (1- depth)))))
    (cons (fs-name spec) args)))

(defun %gen-cast (state depth)
  "CAST / CASTABLE to a generatable target. The source is generated at
   a type picked INDEPENDENTLY of the target, because the interesting
   casts are the ones that may fail."
  (let ((target (%pick *atomic-types* state))
        (source (gen-expr :any state (1- depth))))
    (list (if (%chance 3 state) :castable :cast)
          source
          `(:single-type (:atomic-type "xs" ,(subseq target 3))
                         ,@(when (%chance 4 state) '(:optional))))))

(defun %gen-instance-of (state depth)
  (let ((target (%pick *atomic-types* state)))
    (list :instance-of
          (gen-expr :any state (1- depth))
          `(:seq-type (:atomic-type "xs" ,(subseq target 3))
                      ,@(when (%chance 2 state)
                          (list (%pick '(:? :* :+) state)))))))

(defun gen-expr (type state depth)
  "IR that should have TYPE. DEPTH is the remaining budget."
  (let ((type (if (eq type :any) (%pick *atomic-types* state) type)))
    (if (or (<= depth 0) (%chance 3 state))
        (%gen-leaf type state)
        (cond
          ;; A boolean can come from a comparison, which is where the
          ;; general/value distinction and the untyped rules live.
          ((string= type "xs:boolean")
           (case (random 5 state)
             (0 (%gen-leaf type state))
             (1 (let ((operand-type (%pick *atomic-types* state)))
                  (list (%pick *general-comparisons* state)
                        (gen-expr operand-type state (1- depth))
                        (gen-expr operand-type state (1- depth)))))
             (2 (let ((operand-type (%pick *atomic-types* state)))
                  (list (%pick *value-comparisons* state)
                        (gen-expr operand-type state (1- depth))
                        (gen-expr operand-type state (1- depth)))))
             (3 (%gen-instance-of state depth))
             (t (list (if (%chance 2 state) :and :or)
                      (gen-expr "xs:boolean" state (1- depth))
                      (gen-expr "xs:boolean" state (1- depth))))))
          ((%numeric-type-p type)
           (case (random 6 state)
             (0 (%gen-leaf type state))
             (1 (list (%pick *numeric-ops* state)
                      (gen-expr type state (1- depth))
                      (gen-expr type state (1- depth))))
             (2 (list :neg (gen-expr type state (1- depth))))
             (3 (%gen-call state depth))
             (4 (%gen-cast state depth))
             ;; Mixed-type arithmetic: the promotion path on purpose.
             (t (list (%pick *numeric-ops* state)
                      (gen-expr (%pick '("xs:integer" "xs:decimal" "xs:double") state)
                                state (1- depth))
                      (gen-expr (%pick '("xs:integer" "xs:decimal" "xs:double") state)
                                state (1- depth))))))
          ((string= type "xs:string")
           (case (random 4 state)
             (0 (%gen-leaf type state))
             (1 (list :string-concat
                      (gen-expr "xs:string" state (1- depth))
                      (gen-expr "xs:string" state (1- depth))))
             (2 (%gen-call state depth))
             (t (%gen-cast state depth))))
          (t (%gen-leaf type state))))))

(defun generate (seed &key (depth 4))
  "One expression's IR from SEED. The seed IS the case: same seed,
   same SBCL, same expression."
  (let ((state (sb-ext:seed-random-state seed)))
    ;; The top level is a sequence often enough that cardinality is
    ;; exercised, including the empty sequence.
    (case (random 8 state)
      (0 '(:sequence))
      ;; TWO or more: a one-item sequence is not something the parser
      ;; can produce, so generating one would only accuse the harness.
      (1 (list* :sequence (loop repeat (+ 2 (random 3 state))
                                collect (gen-expr :any state (1- depth)))))
      (2 (list :if (gen-expr "xs:boolean" state (1- depth))
               (gen-expr :any state (1- depth))
               (gen-expr :any state (1- depth))))
      (3 (list :to (gen-expr "xs:integer" state (1- depth))
               (gen-expr "xs:integer" state (1- depth))))
      (t (gen-expr :any state depth)))))

;;; ===================================================================
;;; The unparser
;;; ===================================================================
;;;
;;; Precedence levels are taken from the ORDER OF THE PRODUCTIONS in
;;; src/parser/grammar.lisp, which is the XPath 3.1 grammar's own
;;; nesting: expr < expr-single < or < and < comparison <
;;; string-concat < range < additive < multiplicative < union <
;;; intersect-except < instance-of < treat < castable < cast < arrow <
;;; unary < simple-map < path < filter < primary. Higher binds tighter.
;;;
;;; Reading the levels off the grammar rather than off the spec prose
;;; is deliberate: if the two ever disagree, the parser is what the
;;; unparser has to round-trip against.

(defconstant +prec-sequence+ 1)
(defconstant +prec-exprsingle+ 2)
(defconstant +prec-or+ 3)
(defconstant +prec-and+ 4)
(defconstant +prec-comparison+ 5)
(defconstant +prec-concat+ 6)
(defconstant +prec-range+ 7)
(defconstant +prec-additive+ 8)
(defconstant +prec-multiplicative+ 9)
(defconstant +prec-instance-of+ 12)
(defconstant +prec-treat+ 13)
(defconstant +prec-castable+ 14)
(defconstant +prec-cast+ 15)
(defconstant +prec-unary+ 17)
(defconstant +prec-primary+ 21)

(defparameter *binary-operators*
  `((:or  ,+prec-or+  "or" :left)
    (:and ,+prec-and+ "and" :left)
    (:=   ,+prec-comparison+ "=" :none)
    (:/=  ,+prec-comparison+ "!=" :none)
    (:<   ,+prec-comparison+ "<" :none)
    (:<=  ,+prec-comparison+ "<=" :none)
    (:>   ,+prec-comparison+ ">" :none)
    (:>=  ,+prec-comparison+ ">=" :none)
    (:eq  ,+prec-comparison+ "eq" :none)
    (:ne  ,+prec-comparison+ "ne" :none)
    (:lt  ,+prec-comparison+ "lt" :none)
    (:le  ,+prec-comparison+ "le" :none)
    (:gt  ,+prec-comparison+ "gt" :none)
    (:ge  ,+prec-comparison+ "ge" :none)
    (:string-concat ,+prec-concat+ "||" :left)
    (:to  ,+prec-range+ "to" :none)
    (:+   ,+prec-additive+ "+" :left)
    (:-   ,+prec-additive+ "-" :left)
    (:*   ,+prec-multiplicative+ "*" :left)
    (:div ,+prec-multiplicative+ "div" :left)
    (:idiv ,+prec-multiplicative+ "idiv" :left)
    (:mod ,+prec-multiplicative+ "mod" :left))
  "head -> (precedence spelling associativity). The spellings are the
   lexer's, so a keyword renamed there breaks the round-trip check
   rather than drifting silently.")

(defun %alphabetic-operator-p (spelling)
  (alpha-char-p (char spelling 0)))

(defun %decimal-text (r)
  "R as an XPath decimal literal, exactly. R is a rational whose
   denominator has only 2s and 5s (every literal in *DECIMALS* does),
   so the expansion terminates."
  (if (integerp r)
      (format nil "~D.0" r)
      (let ((k 0))
        (loop until (integerp (* r (expt 10 k)))
              do (incf k)
                 (when (> k 40)
                   (error "fuzz: decimal ~A has no terminating expansion" r)))
        (let* ((scaled (* r (expt 10 k)))
               (negative (minusp scaled))
               (digits (format nil "~D" (abs scaled)))
               (digits (if (< (length digits) (1+ k))
                           (concatenate 'string
                                        (make-string (- (1+ k) (length digits))
                                                     :initial-element #\0)
                                        digits)
                           digits))
               (split (- (length digits) k)))
          (format nil "~:[~;-~]~A.~A" negative
                  (subseq digits 0 split) (subseq digits split))))))

(defun %double-text (d)
  "D as an XPath double literal. ALWAYS exponential: `1500.0` is a
   DECIMAL literal in XPath, not a double, so a double that printed
   without an exponent would change its own type on the round trip.
   Verified in the image: ~,,,,,,'eE round-trips every value in
   *DOUBLES* back to the identical double."
  (format nil "~,,,,,,'eE" d))

(defun %number-text (n)
  (etypecase n
    (integer (format nil "~D" n))
    (ratio (%decimal-text n))
    (double-float (%double-text n))))

(defun %string-literal (s)
  "S as a single-quoted XPath string literal, apostrophes doubled."
  (with-output-to-string (out)
    (write-char #\' out)
    (loop for c across s
          do (when (char= c #\') (write-char #\' out))
             (write-char c out))
    (write-char #\' out)))

(defun %type-text (type-ir)
  "An (:ATOMIC-TYPE prefix local) or (:KIND-TEST k) node as text."
  (ecase (first type-ir)
    (:atomic-type (format nil "~A:~A" (second type-ir) (third type-ir)))
    (:kind-test (ecase (second type-ir)
                  (:item "item()")
                  (:empty-sequence "empty-sequence()")))))

(defun %seq-type-text (node)
  "(:SEQ-TYPE inner [occurrence]) as text."
  (format nil "~A~A" (%type-text (second node))
          (case (third node) (:? "?") (:* "*") (:+ "+") (t ""))))

(defun %single-type-text (node)
  "(:SINGLE-TYPE inner [:OPTIONAL]) as text."
  (format nil "~A~:[~;?~]" (%type-text (second node))
          (eq (third node) :optional)))

(defun %prec (ir)
  "The precedence of IR's top operator."
  (cond ((not (consp ir)) +prec-primary+)
        ((assoc (first ir) *binary-operators*)
         (second (assoc (first ir) *binary-operators*)))
        (t (case (first ir)
             (:sequence (if (<= (length (rest ir)) 1) +prec-primary+ +prec-sequence+))
             ((:if :for :let :some :every) +prec-exprsingle+)
             (:instance-of +prec-instance-of+)
             (:treat +prec-treat+)
             (:castable +prec-castable+)
             (:cast +prec-cast+)
             (:neg +prec-unary+)
             (t +prec-primary+)))))

(defun %paren (text needed ir)
  "TEXT parenthesised when IR binds looser than NEEDED."
  (if (< (%prec ir) needed)
      (concatenate 'string "(" text ")")
      text))

(defun %operand (ir needed)
  (%paren (unparse ir) needed ir))

(defun unparse (ir)
  "IR as XPath text. Prints what it is given: no normalisation, no
   reordering, no repair. PARSE-XPATH of the result must be EQUAL to
   IR, and CHECK-ROUNDTRIP is what says so."
  (cond
    ;; The (:call NAME . ARGS) head (2026-09-17): print its legacy
    ;; (NAME . ARGS) spelling through the two clauses below.
    ((and (consp ir) (eq (first ir) :call)) (unparse (cdr ir)))
    ;; A function call: (name . args) with a string or (:QFUNC p l) head.
    ((and (consp ir) (stringp (first ir)))
     (format nil "~A(~{~A~^, ~})" (first ir)
             (mapcar (lambda (a) (%operand a +prec-exprsingle+)) (rest ir))))
    ((and (consp ir) (consp (first ir)) (eq (first (first ir)) :qfunc))
     (format nil "~A:~A(~{~A~^, ~})"
             (second (first ir)) (third (first ir))
             (mapcar (lambda (a) (%operand a +prec-exprsingle+)) (rest ir))))
    ((not (consp ir)) (error "fuzz: cannot unparse atom ~S" ir))
    (t
     (let ((binary (assoc (first ir) *binary-operators*)))
       (if binary
           (destructuring-bind (head prec spelling assoc) binary
             (declare (ignore head))
             (let ((left-need (if (eq assoc :left) prec (1+ prec)))
                   (right-need (1+ prec)))
               (format nil (if (%alphabetic-operator-p spelling) "~A ~A ~A" "~A ~A ~A")
                       (%operand (second ir) left-need)
                       spelling
                       (%operand (third ir) right-need))))
           (case (first ir)
             (:number (%number-text (second ir)))
             (:literal (%string-literal (second ir)))
             (:variable (format nil "$~A" (second ir)))
             (:context-item ".")
             (:sequence
              (if (null (rest ir))
                  "()"
                  ;; A one-item sequence has no comma and so needs no
                  ;; parens; more than one does, always, because the
                  ;; comma is the loosest operator there is.
                  (if (= 1 (length (rest ir)))
                      (unparse (second ir))
                      (format nil "(~{~A~^, ~})"
                              (mapcar (lambda (e) (%operand e +prec-exprsingle+))
                                      (rest ir))))))
             (:neg (format nil "-~A" (%operand (second ir) +prec-unary+)))
             (:if (format nil "if (~A) then ~A else ~A"
                          (unparse (second ir))
                          (%operand (third ir) +prec-exprsingle+)
                          (%operand (fourth ir) +prec-exprsingle+)))
             (:instance-of (format nil "~A instance of ~A"
                                   (%operand (second ir) (1+ +prec-instance-of+))
                                   (%seq-type-text (third ir))))
             (:treat (format nil "~A treat as ~A"
                             (%operand (second ir) (1+ +prec-treat+))
                             (%seq-type-text (third ir))))
             (:castable (format nil "~A castable as ~A"
                                (%operand (second ir) (1+ +prec-castable+))
                                (%single-type-text (third ir))))
             (:cast (format nil "~A cast as ~A"
                            (%operand (second ir) (1+ +prec-cast+))
                            (%single-type-text (third ir))))
             (:filter (format nil "~A[~A]"
                              (%operand (second ir) +prec-primary+)
                              (unparse (third ir))))
             (t (error "fuzz: no unparse rule for head ~S" (first ir)))))))))

(defun check-roundtrip (ir)
  "(values ok reparsed-or-error). The parser differential the IR
   decision buys back."
  (let ((text (handler-case (unparse ir)
                (error (c) (return-from check-roundtrip
                             (values nil (list :unparse-error (princ-to-string c))))))))
    (handler-case
        (let ((again (parser:parse-xpath text)))
          (values (equal again ir) again))
      (error (c) (values nil (list :reparse-error (princ-to-string c) text))))))

;;; ===================================================================
;;; The oracle
;;; ===================================================================

(defparameter *type-ladder*
  '(("xs:integer" . "int") ("xs:decimal" . "dec") ("xs:double" . "dbl")
    ("xs:boolean" . "bool") ("xs:string" . "str"))
  "Ordered subtype-first: xs:integer is a subtype of xs:decimal, so
   testing decimal first would report every integer as `dec`.")

(defun %xml-escape-attribute (s)
  (with-output-to-string (out)
    (loop for c across s
          do (case c
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\" (write-string "&quot;" out))
               (#\' (write-string "&apos;" out))
               (#\Newline (write-string "&#10;" out))
               (#\Return (write-string "&#13;" out))
               (#\Tab (write-string "&#9;" out))
               (t (write-char c out))))))

(defun %type-probe-avt ()
  "The `t` attribute's value template: an instance-of ladder."
  (with-output-to-string (out)
    (write-string "{" out)
    (loop for (type . tag) in *type-ladder*
          do (format out "if (. instance of ~A) then '~A' else " type tag))
    (write-string "'other'}" out)))

(defun wrapper-stylesheet (expression-text)
  "The stylesheet both processors are asked. One <i> per item, so
   cardinality is visible; a type tag per item, so promotion is."
  (format nil
          "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ~
             xmlns:xs='http://www.w3.org/2001/XMLSchema'>~
           <xsl:output method='xml'/>~
           <xsl:template match='/'><r><xsl:for-each select=\"~A\">~
           <i t=\"~A\"><xsl:value-of select='.'/></i>~
           </xsl:for-each></r></xsl:template></xsl:stylesheet>"
          (%xml-escape-attribute expression-text)
          (%xml-escape-attribute (%type-probe-avt))))

(defparameter *dummy-source* "<d/>"
  "Stage 0 needs a source document only because a transform needs one;
   nothing in the generated expressions touches it.")

(defun %error-code (condition)
  "The spec error code CONDITION carries, or NIL."
  (or (and (typep condition 'ev:xpath-evaluation-error)
           (ignore-errors (ev:xpath-error-code condition)))
      ;; The parser and the XSLT layer put the code in the message.
      (let* ((text (princ-to-string condition))
             (open (position #\[ text))
             (close (and open (position #\] text :start open))))
        (when (and open close (= (- close open) 9))
          (subseq text (1+ open) close)))))

(defun %spec-error-p (condition)
  "True when CONDITION is a conformant refusal — a coded XPath, XSLT
   or parse error. Anything else is :INTERNAL, which is the whole
   point of this classifier."
  (or (typep condition 'ev:xpath-evaluation-error)
      (typep condition 'parser:xpath-parse-error)
      (typep condition 'xslt:xslt-error)
      (typep condition 'xslt:xslt-compilation-error)))

(defstruct (leg (:conc-name leg-))
  (status :ok)                          ; :ok | :refused | :internal
  (output nil)
  (code nil)
  (detail nil))

(defun run-ours (expression-text)
  "Our engine through the stylesheet path.
   SERIOUS-CONDITION, not ERROR: stack and heap exhaustion are
   STORAGE-CONDITIONs, and those are precisely the class this is
   hunting. Catching only ERROR would let the segfault analogue
   through as a crash of the harness."
  (handler-case
      (make-leg :status :ok
                :output (xslt:transform-string
                         (coerce (wrapper-stylesheet expression-text)
                                 '(simple-array character (*)))
                         (coerce *dummy-source* '(simple-array character (*)))))
    (serious-condition (c)
      (if (%spec-error-p c)
          (make-leg :status :refused :code (%error-code c)
                    :detail (princ-to-string c))
          (make-leg :status :internal :code (string (type-of c))
                    :detail (princ-to-string c))))))

(defun run-ours-direct (expression-text)
  "Our engine through EVALUATE-XPATH, bypassing the stylesheet. Only
   the success/failure and the code are compared — rendering the
   values would need a second renderer, and a renderer only the
   harness maintains is a renderer nothing keeps honest."
  (handler-case
      (progn (ev:evaluate-xpath expression-text) (make-leg :status :ok))
    (serious-condition (c)
      (if (%spec-error-p c)
          (make-leg :status :refused :code (%error-code c)
                    :detail (princ-to-string c))
          (make-leg :status :internal :code (string (type-of c))
                    :detail (princ-to-string c))))))

(defun %saxon-internal-p (detail)
  "True when DETAIL reads as a Saxon crash rather than a refusal."
  (and detail
       (or (search "java.lang." detail)
           (search "Internal error" detail))))

(defun run-saxon (expression-text)
  "Saxon through the same door, WITH FLOAT TRAPS MASKED.
   The mask is not tidiness. SaxonC is GraalVM native code running in
   THIS process, so it inherits SBCL's FPU control word — and SBCL
   enables the :divide-by-zero and :invalid traps by default. Measured
   on the first Saxon run of this file: `-(1.0e+100 div -1.5 div 0)`
   came back as a Lisp DIVISION-BY-ZERO raised inside the Saxon call,
   which the harness would have recorded as Saxon refusing when Saxon
   had done no such thing. IEEE 754 is what XPath doubles are defined
   over, and it wants infinities, not traps."
  (handler-case
      (make-leg :status :ok
                :output (sb-int:with-float-traps-masked
                            (:divide-by-zero :invalid :overflow :underflow :inexact)
                          (sdiff:transform-string (wrapper-stylesheet expression-text)
                                                  *dummy-source*)))
    (serious-condition (c)
      (make-leg :status :refused
                ;; a keyword, as RUN-OURS' codes are: the Java backend
                ;; answers "XPTY0004" where the SaxonC binding answered no
                ;; code at all, and CLASSIFY-ONE compares with EQUAL
                ;; (internal record of 2026-11-20: seven ledger entries read :CODE-MISMATCH
                ;; on :XPTY0004 against "XPTY0004")
                :code (or (let ((code (ignore-errors (sdiff:saxon-error-code c))))
                            (and code (intern (string-upcase code) :keyword)))
                          (%error-code c))
                :detail (princ-to-string c)))))

;;; ===================================================================
;;; The allowlist
;;; ===================================================================
;;;
;;; The I2 idiom from the gate's rung 4: known-and-explained
;;; divergences are named, each with its reason, and the list
;;; RATCHETS — it only shrinks without a decision. An entry with no
;;; reason is a finding in disguise, so REASON is not optional.
;;;
;;; It starts EMPTY on purpose. The scope predicted double formatting
;;; and collation as the noise sources; predicting is not measuring,
;;; and the first run's :DISAGREE cases are the evidence that says
;;; what actually belongs here.

(defstruct (allow (:conc-name allow-))
  (predicate nil :type (or symbol function))
  (reason "" :type string))

(defparameter *allowlist* '()
  "ALLOW structs. A case matching one is reclassified :ALLOWED.")

(defun %allowed-p (expression-text ours saxon)
  (dolist (a *allowlist*)
    (when (funcall (allow-predicate a) expression-text ours saxon)
      (return (allow-reason a)))))

;;; ===================================================================
;;; Classification
;;; ===================================================================

(defun classify-one (ir &key (use-saxon t))
  "One case, classified. Returns a plist: :class, :text, :ir, and
   whatever evidence the class needs."
  (multiple-value-bind (rt-ok rt-detail) (check-roundtrip ir)
    (unless rt-ok
      (return-from classify-one
        (list :class :roundtrip :ir ir
              :text (ignore-errors (unparse ir))
              :detail rt-detail))))
  (let* ((text (unparse ir))
         (ours (run-ours text))
         (direct (run-ours-direct text)))
    ;; :INTERNAL first and unconditionally — it outranks every
    ;; comparison, and it does not need a second processor to be a
    ;; finding. A non-spec condition is wrong on its own.
    (when (eq (leg-status ours) :internal)
      (return-from classify-one
        (list :class :internal :ir ir :text text
              :code (leg-code ours) :detail (leg-detail ours) :leg :stylesheet)))
    (when (eq (leg-status direct) :internal)
      (return-from classify-one
        (list :class :internal :ir ir :text text
              :code (leg-code direct) :detail (leg-detail direct) :leg :direct)))
    ;; The free leg: our two paths against each other.
    (unless (and (eq (leg-status ours) (leg-status direct))
                 (equal (leg-code ours) (leg-code direct)))
      (return-from classify-one
        (list :class :self-disagree :ir ir :text text
              :stylesheet (list (leg-status ours) (leg-code ours))
              :direct (list (leg-status direct) (leg-code direct))
              :detail (list (leg-detail ours) (leg-detail direct)))))
    (if (not (and use-saxon (sdiff:saxon-available-p)))
        (list :class :no-oracle :ir ir :text text)
        (let ((saxon (run-saxon text)))
          (let ((reason (%allowed-p text ours saxon)))
            (when reason
              (return-from classify-one
                (list :class :allowed :ir ir :text text :reason reason))))
          (cond
            ((and (eq (leg-status ours) :refused) (eq (leg-status saxon) :refused))
             ;; MEASURED 2026-08-23: SaxonC-HE reports no error code
             ;; through this shim — SAXON-ERROR-CODE was NIL for every
             ;; refusal in a 150-seed run, message text only. So a code
             ;; comparison against NIL is not a disagreement, it is a
             ;; missing field, and calling it :CODE-MISMATCH made 20 of
             ;; the first run's 30 "findings" pure harness noise.
             ;; Both refused with no comparable code is agreement about
             ;; the only thing this oracle can see: that the expression
             ;; is bad.
             (cond ((null (leg-code saxon))
                    (list :class :both-refused-uncoded :ir ir :text text
                          :ours (leg-code ours)))
                   ((equal (leg-code ours) (leg-code saxon))
                    (list :class :both-refused :ir ir :text text :code (leg-code ours)))
                   (t (list :class :code-mismatch :ir ir :text text
                            :ours (leg-code ours) :saxon (leg-code saxon)
                            :detail (list (leg-detail ours) (leg-detail saxon))))))
            ((eq (leg-status ours) :refused)
             (list :class :ours-only :ir ir :text text
                   :code (leg-code ours) :detail (leg-detail ours)
                   :saxon-output (leg-output saxon)))
            ((eq (leg-status saxon) :refused)
             ;; Saxon's own crashes are not refusals. A Java backtrace
             ;; or "Internal error" in the detail is Saxon's version of
             ;; our :INTERNAL — measured 2026-08-23:
             ;; round(1, -100000000000000000000) had SaxonC-HE throw
             ;; ArithmeticException out of BigIntegerValue.round while
             ;; we (correctly, after 839f093) answered 0. Tallied as
             ;; its own class so the oracle's faults are visible
             ;; instead of counted against us as "Saxon refused".
             (list :class (if (%saxon-internal-p (leg-detail saxon))
                              :saxon-internal
                              :saxon-only)
                   :ir ir :text text
                   :code (leg-code saxon) :detail (leg-detail saxon)
                   :our-output (leg-output ours)))
            (t
             (let ((ca (sdiff::canonical (leg-output ours)))
                   (cb (sdiff::canonical (leg-output saxon))))
               (if (and ca cb (equalp ca cb))
                   (list :class :agree :ir ir :text text)
                   (list :class :disagree :ir ir :text text
                         :ours (leg-output ours)
                         :saxon (leg-output saxon))))))))))

(defparameter *finding-classes*
  '(:internal :self-disagree :roundtrip :disagree :code-mismatch)
  "Classes that go in the ledger. One-sided refusals are TALLIED, not
   recorded: the hand corpus's lesson is that a feature gap which
   reddens the gate stops being read. Their RATIO is the signal, and
   RUN reports it.")

(defun finding-p (result)
  (member (getf result :class) *finding-classes*))

;;; ===================================================================
;;; Minimisation
;;; ===================================================================
;;;
;;; Delta-debugging on the tree, which is the second thing the IR
;;; decision buys. Two moves, applied to fixpoint:
;;;
;;;   HOIST    replace a node with one of its subexpressions
;;;   SIMPLIFY replace a node with the simplest leaf
;;;
;;; A move is kept only when the class is UNCHANGED. Keeping it on any
;;; finding class would let a minimiser walk a :DISAGREE into an
;;; unrelated :INTERNAL and report the wrong bug.

(defun %subexpressions (ir)
  "The child expressions of IR — not its type nodes or its name."
  (when (consp ir)
    (cond ((eq (first ir) :call) (cddr ir))
          ((stringp (first ir)) (rest ir))
          ((and (consp (first ir)) (eq (first (first ir)) :qfunc)) (rest ir))
          (t (case (first ir)
               ((:number :literal :variable :context-item) nil)
               ((:cast :castable :instance-of :treat) (list (second ir)))
               (:sequence (rest ir))
               (t (remove-if-not #'consp (rest ir))))))))

(defun substitute-subtree (ir old new)
  "IR with the first EQ occurrence of OLD replaced by NEW."
  (cond ((eq ir old) new)
        ((consp ir) (let ((hit nil))
                      (mapcar (lambda (x)
                                (cond (hit x)
                                      ((eq x old) (setf hit t) new)
                                      ((consp x) (let ((r (substitute-subtree x old new)))
                                                   (unless (eq r x) (setf hit t))
                                                   r))
                                      (t x)))
                              ir)))
        (t ir)))

(defun %all-nodes (ir)
  "Every expression node in IR, deepest last."
  (when (consp ir)
    (cons ir (loop for c in (%subexpressions ir) append (%all-nodes c)))))

(defun minimise (ir class &key (budget 200) (use-saxon t))
  "The smallest IR reachable by hoist/simplify that still classifies
   as CLASS. BUDGET caps oracle calls — Saxon compiles a stylesheet
   per call, so an unbounded minimiser is a minute per finding."
  (let ((best ir) (calls 0))
    (flet ((still (candidate)
             (and (< calls budget)
                  (progn (incf calls)
                         (eq class (getf (handler-case
                                             (classify-one candidate :use-saxon use-saxon)
                                           (serious-condition () '(:class :harness-error)))
                                         :class))))))
      (loop with progress = t
            while (and progress (< calls budget))
            do (setf progress nil)
               ;; Hoist: try each node's children in place of the whole.
               (dolist (node (rest (%all-nodes best)))
                 (when (and (not (equal node best)) (still node))
                   (setf best node progress t)
                   (return)))
               (unless progress
                 ;; Simplify: each subexpression down to a trivial leaf.
                 (dolist (node (rest (%all-nodes best)))
                   (dolist (leaf '((:number 1) (:literal "a") ("true")))
                     (let ((candidate (substitute-subtree best node leaf)))
                       (when (and (not (equal candidate best)) (still candidate))
                         (setf best candidate progress t)
                         (return))))
                   (when progress (return)))))
      (values best calls))))

;;; ===================================================================
;;; The ledger
;;; ===================================================================

(defparameter *generator-version* 1
  "Bumped when the GENERATOR's shape changes, so a ledger entry says
   which generator produced it. Not bumped when the pools grow.")

(defparameter *ledger-directory*
  (merge-pathnames "data/fuzz-findings/"
                   (asdf:system-source-directory :cl-xml-vocabularies))
  "One file per distinct finding. Keyed by the MINIMISED expression,
   so the same bug found from twenty seeds is one file.")

(defun %finding-key (result)
  "A stable filename stem for RESULT: class plus a hash of the
   minimised text. Not the seed — the seed is provenance, the
   minimised expression is identity."
  (format nil "~(~A~)-~36R"
          (getf result :class)
          (ldb (byte 40 0) (sxhash (list (getf result :class)
                                         (getf result :text))))))

(defun record-finding (result &key seed)
  "Write RESULT to the ledger unless an equal finding is already
   there. Returns the pathname, or NIL when it was already known."
  (ensure-directories-exist *ledger-directory*)
  (let ((path (merge-pathnames (format nil "~A.lisp" (%finding-key result))
                               *ledger-directory*)))
    (when (probe-file path)
      (return-from record-finding nil))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (let ((*print-readably* nil) (*print-pretty* t) (*print-right-margin* 72))
        (format out ";;;; fuzz finding — ~(~A~)~%" (getf result :class))
        (format out ";;;;~%")
        (format out ";;;; Provenance: seed ~S, ~A ~A, generator version ~D.~%"
                seed (lisp-implementation-type) (lisp-implementation-version)
                *generator-version*)
        (format out ";;;; A seeded random state is reproducible within an SBCL~%")
        (format out ";;;; version, not across one — so the IR below, not the~%")
        (format out ";;;; seed, is what REPLAY-LEDGER replays.~%~%")
        (prin1 (list :class (getf result :class)
                     ;; The class the replay EXPECTS today. Equal to
                     ;; :CLASS at discovery; PROMOTE rewrites it once a
                     ;; fix lands, which is what turns a finding into a
                     ;; regression test instead of a permanent skip.
                     :expected-class (getf result :class)
                     :text (getf result :text)
                     :ir (getf result :ir)
                     :seed seed
                     :generator-version *generator-version*
                     :sbcl (lisp-implementation-version)
                     :evidence (loop for (k v) on result by #'cddr
                                     unless (member k '(:class :text :ir))
                                       append (list k v)))
               out)
        (terpri out)))
    path))

(defun ledger-entries ()
  (when (probe-file *ledger-directory*)
    (loop for path in (directory (merge-pathnames "*.lisp" *ledger-directory*))
          collect (cons path (with-open-file (in path :external-format :utf-8)
                               (let ((*read-eval* nil)) (read in)))))))

(defun expectation (record backend)
  "The class RECORD's replay should give under BACKEND — :SAXONC, :JAVA, or
   NIL when no Saxon answers — and, second value, the per-backend row it is
   read from, or NIL when it is the entry's one expectation.

   PER BACKEND WHERE THE BACKENDS DIFFER (internal record of 2026-11-21, decision of 2026-11-20(a)). The
   ledger's expectations were the SaxonC-HE 12.9 binding's; through Saxon-HE
   13.0 for Java nine entries answer otherwise — seven because the Java arm
   carries the code the binding drops, two because 12.9 and 13.0 differ. An
   entry whose backends differ holds a row per backend in
   :BACKEND-EXPECTED, each (:BACKEND B :VERSION V :CLASS C) written by
   HOLD-PER-BACKEND from that backend's own answer, never by hand; an entry
   with no row for BACKEND keeps its one :EXPECTED-CLASS for it."
  (let ((row (and backend
                  (find backend (getf record :backend-expected)
                        :key (lambda (r) (getf r :backend))))))
    (values (if row
                (getf row :class)
                (getf record :expected-class (getf record :class)))
            row)))

(defun replay-ledger (&key (use-saxon t) verbose)
  "Replay every recorded finding. Returns (values as-expected changed
   failed).

   THIS IS THE REGRESSION SUITE THE FUZZER GROWS. Each entry carries
   two classes: :CLASS, what the fuzzer found (its identity and its
   filename), and :EXPECTED-CLASS, what replay should see today. At
   discovery they are equal. When a fix lands the entry's replay
   class changes; the human checks it is the RIGHT change (fixed,
   not became-a-different-bug) and runs PROMOTE, which rewrites
   :EXPECTED-CLASS. From then on the entry is a regression test —
   it passes while the fix holds and reports a change if the bug
   comes back. Entries are never deleted: a finding that returns is
   worth more than a clean directory, and its :CLASS still says
   what it was.

   Entries without :EXPECTED-CLASS (written before 2026-08-23) are
   read as expecting their :CLASS.

   An entry held PER BACKEND (EXPECTATION, internal record of 2026-11-21) is read against
   the row of the Saxon backend chosen now, else its one expectation;
   and one that answers otherwise while a backend is chosen is FAILED,
   not changed: its rows pin the oracle as well as the engine, so a
   Saxon upgrade that moves it is named — the entry, the backend, what
   was recorded and what answered — rather than skipped. With no Saxon
   at all nothing is recorded to break, and it is changed as any entry."
  (let* ((as-expected 0) (changed 0) (failed 0) (rows '())
         (backend (and use-saxon (sdiff:saxon-available-p)
                       sdiff::*saxon-backend*))
         (version (and backend (sdiff:backend-version))))
    (dolist (entry (ledger-entries))
      (destructuring-bind (path . record) entry
        ;; A finding recorded before 2026-09-17 stores its IR in the
        ;; legacy call spelling; the parser now emits (:call …), so the
        ;; roundtrip compares canonicalised against fresh (ten findings
        ;; read "changed class → roundtrip" on gate 12 for want of this).
        (let ((ir (cl-xml-vocabularies/eval::canonicalize-call-spelling (getf record :ir)))
              (now nil))
          (multiple-value-bind (expected row) (expectation record backend)
            (setf now (getf (handler-case (classify-one ir :use-saxon use-saxon)
                              (serious-condition (c)
                                (list :class :harness-error :detail (princ-to-string c))))
                            :class))
            (cond ((eq now expected) (incf as-expected))
                  ((and backend (getf record :backend-expected))
                   (incf failed)
                   (push (list :fail (pathname-name path) expected now backend
                               (if row (getf row :version) "its one expectation"))
                         rows))
                  (t (incf changed)
                     (push (list :changed (pathname-name path) expected now) rows)))))))
    (when verbose
      (format t "~&  ---- fuzz ledger replay ----~%")
      (format t "  ~D as expected, ~D changed class~@[, ~D held per backend and answered otherwise~]~%"
              as-expected changed (and (plusp failed) failed))
      (dolist (r (reverse rows))
        (if (eq (first r) :fail)
            (destructuring-bind (name expected now backend recorded) (rest r)
              (format t "    FAIL ~A: ~(~A~) recorded ~(~A~) (~A), answered ~(~A~) (~A)~%"
                      name backend expected recorded now version))
            (format t "    ~A: expected ~(~A~), now ~(~A~)~%" (second r) (third r) (fourth r)))))
    (values as-expected changed failed)))

(defun %rewrite-entry (path record lines)
  "Rewrite the ledger file PATH whole: its header comment, then LINES (each
   a ;;;; line, NIL ones left out), then RECORD — the shape RECORD-FINDING
   wrote. PROMOTE's and HOLD-PER-BACKEND's one way to change an entry."
  (let ((header (with-open-file (in path :external-format :utf-8)
                  (with-output-to-string (out)
                    (loop for line = (read-line in nil)
                          while (and line (plusp (length line))
                                     (char= (char line 0) #\;))
                          do (write-line line out))))))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (write-string header out)
      (dolist (line lines)
        (when line (format out ";;;; ~A~%" line)))
      (terpri out)
      (let ((*print-readably* nil) (*print-pretty* t) (*print-right-margin* 72))
        (prin1 record out)
        (terpri out)))))

(defun promote (&key names note (use-saxon t))
  "Rewrite each named ledger entry's :EXPECTED-CLASS to the class it
   replays as TODAY. NAMES are filename stems (as replay prints them);
   NIL promotes every entry whose replay class differs from its
   expected one. Returns the list of (name old new).

   This is the human step REPLAY-LEDGER's docstring describes, and it
   is deliberately not automatic: the call is the record that someone
   looked at the new class and agreed it is the fixed state. NOTE, when
   given, is written into the entry's header — for a promotion that is
   NOT a fix (the class moved for another reason) the note is where
   that reason lives, so the file does not read as \"fixed\"."
  (let ((done '()))
    (dolist (entry (ledger-entries) (nreverse done))
      (destructuring-bind (path . record) entry
        (let ((name (pathname-name path)))
          (when (or (null names) (member name names :test #'string=))
            (let* ((expected (getf record :expected-class (getf record :class)))
                   (now (getf (classify-one (cl-xml-vocabularies/eval::canonicalize-call-spelling (getf record :ir)) :use-saxon use-saxon) :class)))
              (unless (eq now expected)
                (let ((new-record (copy-list record)))
                  (setf (getf new-record :expected-class) now)
                  (%rewrite-entry path new-record
                                  (list (format nil "Promoted ~A: replay class ~(~A~) -> ~(~A~)."
                                                (lisp-implementation-version) expected now)
                                        note))
                  (push (list name expected now) done))))))))))

(defun hold-per-backend (&key names note)
  "Hold each named ledger entry's expectation PER BACKEND (EXPECTATION):
   replay it through the Saxon backend chosen now and, where the class it
   answers is not the entry's one expectation, write that answer as the
   backend's row — (:BACKEND B :VERSION V :CLASS C), V the backend's
   product as SAXON-DIFFERENTIAL:BACKEND-VERSION names it — replacing any
   row the entry held for B. NAMES are filename stems; NIL takes every
   entry. Returns the list of (name one-expectation row-class).

   PROMOTE's sibling, and the same human step: the call is the record that
   someone read the backend's answer and agreed it is that backend's, not
   the engine's, difference (internal record of 2026-11-21: the Java arm carries codes the
   SaxonC binding drops; 12.9 and 13.0 differ on two expressions). The row
   is the backend's own answer, never a class typed by hand. NOTE, when
   given, goes into the entry's header with the line saying what was held."
  (unless (sdiff:saxon-available-p)
    (error "hold-per-backend: no Saxon backend to hold a row for: ~a"
           (sdiff:saxon-unavailable-reason)))
  (let ((backend sdiff::*saxon-backend*)
        (version (sdiff:backend-version))
        (done '()))
    (dolist (entry (ledger-entries) (nreverse done))
      (destructuring-bind (path . record) entry
        (let ((name (pathname-name path)))
          (when (or (null names) (member name names :test #'string=))
            (let ((one (getf record :expected-class (getf record :class)))
                  (now (getf (classify-one (cl-xml-vocabularies/eval::canonicalize-call-spelling
                                            (getf record :ir)))
                             :class)))
              (unless (eq now one)
                (let ((new-record (copy-list record)))
                  (setf (getf new-record :backend-expected)
                        (append (remove backend (getf record :backend-expected)
                                        :key (lambda (r) (getf r :backend)))
                                (list (list :backend backend :version version :class now))))
                  (%rewrite-entry path new-record
                                  (list (format nil "Held per backend ~A: ~(~A~) (~A) replays ~(~A~); the one expectation ~(~A~) stays for every backend without a row."
                                                (lisp-implementation-version) backend version now one)
                                        note))
                  (push (list name one now) done))))))))))

;;; ===================================================================
;;; The run
;;; ===================================================================

(defun run (&key (seeds 200) (start 0) (depth 4) (use-saxon t) verbose
                 (minimise t) (record t))
  "Generate SEEDS expressions and classify each.
   Returns (values findings tally)."
  (rebuild-pool)
  (let ((tally (make-hash-table :test 'eq))
        (findings '())
        (saxon (and use-saxon (sdiff:saxon-available-p))))
    (when verbose
      (format t "~&~%  ---- fuzz stage 0: ~D seeds, depth ~D ----~%" seeds depth)
      (format t "  pool: ~D functions, ~D atomic types~%"
              (length (pool)) (length *atomic-types*))
      (format t "  oracle: ~:[NONE (self-checks only: internal, self-disagree, roundtrip)~;SaxonC-HE~]~%"
              saxon))
    (loop for seed from start below (+ start seeds)
          for ir = (handler-case (generate seed :depth depth)
                     (serious-condition (c)
                       (list :generator-error (princ-to-string c))))
          for result = (if (eq (first ir) :generator-error)
                           (list :class :generator-error :ir ir :detail (second ir))
                           (handler-case (classify-one ir :use-saxon saxon)
                             (serious-condition (c)
                               ;; The harness itself failing is a
                               ;; finding about the harness, reported
                               ;; rather than swallowed.
                               (list :class :harness-error :ir ir
                                     :detail (princ-to-string c)))))
          do (incf (gethash (getf result :class) tally 0))
             (when (finding-p result)
               (let ((final result))
                 (when minimise
                   (multiple-value-bind (small calls)
                       (minimise (getf result :ir) (getf result :class)
                                 :use-saxon saxon)
                     (declare (ignore calls))
                     (setf final (handler-case (classify-one small :use-saxon saxon)
                                   (serious-condition () result)))
                     ;; If minimisation lost the class, keep the original.
                     (unless (eq (getf final :class) (getf result :class))
                       (setf final result))))
                 (push (list* :seed seed final) findings)
                 (when record (record-finding final :seed seed))
                 (when verbose
                   (format t "  [~D] ~(~A~): ~A~%"
                           seed (getf final :class) (getf final :text))))))
    (when verbose
      (format t "~&  ---- tally ----~%")
      (let ((rows '()))
        (maphash (lambda (k v) (push (cons k v) rows)) tally)
        (dolist (row (sort rows #'> :key #'cdr))
          (format t "    ~(~24A~) ~D~%" (car row) (cdr row))))
      (let ((ours-only (gethash :ours-only tally 0))
            (saxon-only (gethash :saxon-only tally 0)))
        (format t "  one-sided refusal ratio: ours-only ~D, saxon-only ~D (of ~D)~%"
                ours-only saxon-only seeds))
      (format t "  findings: ~D~%" (length findings)))
    (values (nreverse findings) tally)))

(defun expectation-cells ()
  "EXPECTATION's cells, which need no Saxon and no ledger file: the names
   of those that do not hold (internal record of 2026-11-21's pins). One entry held per backend
   for :JAVA, one with only an :EXPECTED-CLASS, one from before
   :EXPECTED-CLASS existed."
  (let ((held '(:class :internal :expected-class :both-refused-uncoded
                :backend-expected ((:backend :java :version "Saxon-HE for Java HE 13.0"
                                    :class :both-refused))))
        (failing '()))
    (flet ((cell (name class row-p record backend)
             (multiple-value-bind (got row) (expectation record backend)
               (unless (and (eq got class) (eq (and row t) row-p))
                 (push name failing)))))
      (cell "the backend's row" :both-refused t held :java)
      (cell "a backend without a row: the one expectation" :both-refused-uncoded nil held :saxonc)
      (cell "no Saxon: the one expectation" :both-refused-uncoded nil held nil)
      (cell "one expectation, every backend" :agree nil
            '(:class :disagree :expected-class :agree) :java)
      (cell "before :expected-class: its class" :internal nil '(:class :internal) :java))
    (nreverse failing)))

(defun check (&key verbose)
  "Gate entry point: replay the ledger, nothing generated.
   Returns (values pass fail skip).

   GENERATION IS NOT IN THE GATE, and the reason is determinism, not
   cost. Cost was the suspicion and it was measured away: SaxonC-HE
   compiles and runs one wrapper stylesheet in 0.19 ms, a full
   classify is 0.28 ms, so ten thousand generated seeds is about three
   seconds — cheaper than several stages already in the gate. What
   rules it out is that the pool is DERIVED from *FN-SIGNATURES*, so
   implementing one function silently changes what gets generated, and
   a stage whose denominator moves on unrelated work is not a ratchet.
   Run generation on demand; gate the ledger.

   WHAT THE THREE VALUES MEAN. An entry replaying as its
   :EXPECTED-CLASS is a PASS — for an open finding that means the
   bug still reproduces (the ledger is accurate); for a PROMOTED
   entry it means the fix still holds (a regression test). An entry
   replaying as anything else is a SKIP with its name printed: it
   wants a human, because a fix and a became-a-different-bug look
   identical from here, and PROMOTE is how the human answers. FAIL
   is reserved for the harness itself failing, the only outcome that
   means this instrument has stopped measuring — and, since internal record of 2026-11-21,
   for an entry held PER BACKEND answering other than what was recorded
   for the backend chosen (REPLAY-LEDGER: a Saxon upgrade is named, not
   skipped), and for an EXPECTATION cell that does not hold. The cells
   count only when red, so PASS stays one per ledger entry."
  (let ((entries (ledger-entries))
        (red-cells (expectation-cells)))
    (when verbose
      (dolist (name red-cells)
        (format t "~&    FAIL expectation cell: ~A~%" name)))
    (if (null entries)
        (progn (when verbose
                 (format t "~&~%  ---- fuzz ledger: empty ----~%"))
               (values 0 (length red-cells) 0))
        (multiple-value-bind (still changed failed) (replay-ledger :verbose verbose)
          (values still (+ failed (length red-cells)) changed)))))

;;;; abs.lisp — fn:abs as CLOS generic

(in-package #:cl-xml-vocabularies/fn)

#|@topic fn:|abs|   ── context topic · inert to the loader · resolved by tools/topic ──
  ;; QUESTIONS — source of truth. Edit these; the resolver rewrites the answers.
  ;; Each is a standalone form: paste any one into the REPL for a live result
  ;; (no dynamic binding — the node is named explicitly, not held in *this*).
  ;; resolvers: cg:callees cg:callers [live] · sm:where sm:module-siblings
  ;;            tgraph:signature narrative:arcs-touching [proposed]
  ((place     (sm:where               'fn:|abs|))
   (kind      (tgraph:signature       'fn:|abs|))
   (calls     (cg:callees             'fn:|abs|))
   (called-by (cg:callers             'fn:|abs|))
   (siblings  (sm:module-siblings     'fn:|abs|))
   (arc       (narrative:arcs-touching 'fn:|abs|)))

  ;; ── resolved 2026-07-08 · regenerate: tools/topic abs.lisp · drift ⇔ re-eval ≠ below ──
  place     → impl  cl-xml-vocabularies/fn                     (src/fn/package.lisp)
              sym   com.afluentlife.fn  (nick fn)              (src/vocab/xpath-functions.lisp)
              ns    http://www.w3.org/2005/xpath-functions
              load  package → runtime → [abs] → ceiling → floor → round → …
  kind      → defgeneric fn:|abs| — dispatch: null · number · symbol
              · xt:typed-value · xn:xpath-decimal
  calls     → xn:nan-p xn:infinite-p xn:+nan+ xn:+positive-infinity+
              xt:tv-value xt:tv-type xt:make-typed-value
              xn:make-xpath-decimal xn:xpath-decimal-value cl:abs
              [cg:callees now auto-resolves the fn calls (inline-:method blind
               spot fixed 2026-07-08); cl:abs + the xn:+…+ constants are a CL
               builtin / defconstants, so they stay source-only]
  called-by → ∅ static — reached via the XPath function REGISTRY (QName dispatch),
              not by CL call sites  [cg:callers ⇒ ∅ is correct here, not a gap]
  siblings  → ceiling floor round round-half-to-even number   (numeric cluster)
  arc       → born   fa02490 2026-04-14  XPath 2.0 impl w/ CL Code DOM editor
              shaped 068e68a 2026-04-14  Wire type system: CLOS generic dispatch for fn: numeric
              grew   beefa24 2026-04-16  QT3 100%: xpath-decimal method
              theme  type-layer-spine-2026-05 · design_xpath_xsd_type_unification
              spine  memory/narrative/map.md   (no dedicated arc entry — gap)
|#

(defun numeric-result-in-argument-type (x result)
  "RESULT, the answer a numeric function computed from the UNWRAPPED
   value of X — a typed value — returned in X's type: the one owner of
   F&O 3.1 §4.4.1 fn:abs's \"if the type of $arg is an instance of type
   T then the result will also be an instance of T\", which F&O 3.1
   §4.4.2 fn:ceiling, F&O 3.1 §4.4.3 fn:floor and the two rounding
   functions share. A computed number is re-annotated with X's type,
   as each of the five functions did inline.

   A SPECIAL VALUE KEEPS ITS FLOAT. XN:'s NaN and infinities are bare
   keywords, which read as xs:double; an xs:float NaN or infinity exists
   only as a typed value of type :float. The five inline copies wrapped
   a NUMBER and passed a keyword through bare, so
   fn:abs(xs:float('-INF')) answered INF as an xs:double until
   2026-10-08 (QT3 fn-abs-more-args-009..012, fn-ceiling-float-8..10,
   fn-floor-float-8..10). A special under any other type is returned as
   it is — bare is already the xs:double it is."
  (if (or (numberp result)
          (and (eq (xt:tv-type x) :float) (or (xn:nan-p result) (xn:infinite-p result))))
      (xt:make-typed-value :type (xt:tv-type x) :value result)
      result))

(defun exact-result-as-float (r x)
  "R, the EXACT rational result fn:round, fn:round-half-to-even, fn:floor
   or fn:ceiling computed from the float X, as a float of X's own format,
   rounded ONCE by the engine: XN:PROMOTE-TO-FLOAT (RATIONAL-TO-FLOAT, XSD
   1.1 floatingPointRound), never the host's COERCE (internal record of 2026-12-08, decision
   2079, under 1973). spec:fn-40#func-round “fn:round”: the argument is
   cast to an unlimited xs:decimal, the function applied to it, \"and the
   resulting xs:decimal is cast back to xs:float or xs:double as
   appropriate\" — so an xs:float's result goes to xs:float in ONE step
   (through a double it could round twice: round(xs:float('7.0385313E-26'),
   32)), and a result past the range is :+INF / :-INF (round(1.7976931348623157E308,
   -299)). The sign of a zero result is the caller's: it is X's. An
   xs:float's INF is a typed value of type :float — a bare keyword reads as
   xs:double (NUMERIC-RESULT-IN-ARGUMENT-TYPE)."
  (let ((v (xn:promote-to-float r (if (typep x 'single-float) 'single-float 'double-float))))
    (if (and (symbolp v) (typep x 'single-float))
        (xt:make-typed-value :type :float :value v)
        v)))

(defgeneric fn:|abs| (x)
  (:documentation "fn:abs($arg as xs:numeric?) => xs:numeric?")
  (:method ((x null)) nil)
  (:method ((x number)) (cl:abs x))
  (:method ((x symbol))
    (cond ((xn:nan-p x) xn:+nan+)
          ((xn:infinite-p x) xn:+positive-infinity+)
          (t (error "fn:abs: not numeric: ~S" x))))
  (:method ((x xt:typed-value))
    (numeric-result-in-argument-type x (fn:|abs| (xt:tv-value x))))
  (:method ((x xn:xpath-decimal))
    (xn:make-xpath-decimal (cl:abs (xn:xpath-decimal-value x)))))

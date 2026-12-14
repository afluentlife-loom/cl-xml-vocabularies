;;;; coercion-tests.lisp — pinning suite for the function-call
;;;; argument coercion boundary.
;;;;
;;;; Drafted as the Cut 3 deliverable that guides the Cut 2
;;;; (Design C — convention-driven dispatcher) refactor of the
;;;; atomization pipeline. Tests fall into three layers:
;;;;
;;;; LAYER 1 — coerce-fn-arg per convention × per input shape.
;;;;   The leaves of the dispatch. Each cell of the convention ×
;;;;   shape matrix has an explicit expected value.
;;;;
;;;; LAYER 2 — end-to-end dispatch via eval-function-call with
;;;;   constructed IR. Exercises convention lookup + coercion +
;;;;   function call + output policy as a unit. The shapes that
;;;;   bit us in the 2026-04-27 morning :numeric regression are
;;;;   pinned here so any rewrite has to keep them green.
;;;;
;;;; LAYER 3 — output-policy verification. Confirms typed-value
;;;;   preservation works for the right functions (abs / floor /
;;;;   ceiling / round / round-half-to-even per spec — result has
;;;;   same type as argument) and not for others (count returns
;;;;   xs:integer regardless of input).
;;;;
;;;; Originally drafted with five [POST-CUT-2] tests pinning a
;;;; spec-incorrect interpretation: that bare xs:string passed to
;;;; a numeric function should promote via §3.4. Re-reading the
;;;; spec during Cut 2 implementation: §3.4 promotion applies only
;;;; to untypedAtomic, not xs:string. The QT3 tests we regressed
;;;; when the proposed routing went live were spec-correct
;;;; rejections of xs:string in numeric position. Those test cases
;;;; are now pinned to assert the rejection (any error class
;;;; matches; ideally an XPTY0004 typed error). The :numeric
;;;; convention itself remains as foundation for the future
;;;; routing once the atomization pipeline carries an
;;;; untypedAtomic tag through (separate substantive change).

(in-package #:cl-xml-vocabularies/test)

;;; ===================================================================
;;; Helpers — fixture construction
;;; ===================================================================

(defun ti (type value)
  "Construct a typed-value fixture. Shorthand for tests."
  (cl-xml-vocabularies/types:make-typed-value :type type :value value))

(defun parse-doc-element (xml local-name)
  "Parse XML and return the first element whose local-name matches.
   Used to build node fixtures from inline XML strings."
  (let* ((doc (nav:parse-xml xml))
         (root (nav:document-element doc)))
    (or (find-if (lambda (n) (and (elt-p n) (equal (nav:local-name n) local-name)))
                 (nav:axis-descendant-or-self root))
        nil)))

(defmacro check* (name expected actual-form &key (test '#'equalp))
  "Like CHECK but tolerates errors raised inside ACTUAL-FORM. The
   error is recorded as the actual value (a list of the form
   `(:error :condition-class \"<message>\")`), letting the runner
   complete the suite even when the implementation signals on
   inputs that the post-Cut-2 contract should accept."
  `(check ,name ,expected
          (handler-case ,actual-form
            (error (c)
              (list :error
                    (string (type-of c))
                    (princ-to-string c))))
          :test ,test))

(defun call-fn-via-dispatcher (fn-local-name &rest arg-values)
  "Construct an IR function-call form for FN-LOCAL-NAME with the
   given pre-evaluated argument VALUES, and run it through
   eval-function-call. Returns the function's return value.

   Bypasses the normal eval-xpath-ir step on each argument by
   wrapping each value in a (:literal …) form whose evaluator
   just returns the value unchanged. This lets us pin the
   dispatcher's coercion behaviour without re-implementing IR
   construction for every input shape."
  (let* ((env (cl-xml-vocabularies/eval:make-environment :context-item nil))
         (ir (cons fn-local-name
                   (mapcar (lambda (v) `(:literal-passthrough ,v))
                           arg-values))))
    ;; Need to register :literal-passthrough as a dispatched IR head
    ;; so the loop in eval-function-call's eval-xpath-ir step yields
    ;; the raw value. eval-xpath-ir handles unknown heads by routing
    ;; through eval-function-call; we use a known :literal head and
    ;; the runtime understands :literal as "return-as-is".
    (declare (ignore ir))
    ;; Simpler path: bypass eval-xpath-ir by calling eval-function-call
    ;; with IR whose args are :literal forms — the existing :literal
    ;; handler unwraps them.
    (let ((real-ir (cons fn-local-name
                         (mapcar (lambda (v) `(:literal ,v)) arg-values))))
      (cl-xml-vocabularies/eval::eval-function-call real-ir env))))

(defun call-coerce (value convention)
  "Direct call to the coercer for shape pinning. Uses the internal
   coerce-fn-arg symbol; if the function is renamed during Cut 2
   the import here will fail loudly rather than silently using
   stale behaviour."
  (cl-xml-vocabularies/eval::coerce-fn-arg value convention))

(defun call-coerce-error-code (value convention)
  "The error code (a string, \"XPTY0004\") the coercer raises for VALUE
   under CONVENTION, or :NO-ERROR when it returns. Only the engine's
   XPath errors are caught: anything else is the runner's error, a red
   suite (internal record of 2026-11-09)."
  (handler-case (progn (call-coerce value convention) :no-error)
    (cl-xml-vocabularies/eval::xpath-evaluation-error (c)
      (princ-to-string (cl-xml-vocabularies/eval::xpath-error-code c)))))

(defun typed-value-equal (a b)
  "Compare two typed-values by both type tag and value. Falls back
   to EQUALP for non-typed-value pairs so the same predicate
   works for all shapes in CHECK calls."
  (cond
    ((and (cl-xml-vocabularies/types:typed-value-p a)
          (cl-xml-vocabularies/types:typed-value-p b))
     (and (eq (cl-xml-vocabularies/types:tv-type a)
              (cl-xml-vocabularies/types:tv-type b))
          (equalp (cl-xml-vocabularies/types:tv-value a)
                  (cl-xml-vocabularies/types:tv-value b))))
    (t (equalp a b))))

(defun numeric-instance-of-p (value type-name)
  "True when VALUE is an instance of the numeric type TYPE-NAME (a local
   name, \"integer\"), derived types included: its XDM type, as the engine
   reports it (XPATH-TYPE-OF: a bare integer is xs:integer, a typed value
   its tag), is TYPE-NAME or derived from it. For the numeric types only,
   whose keywords are their lower-cased local names. internal record of 2026-11-09: F&O 3.1
   §4.4.1 guarantees fn:abs (and §4.4's siblings) an instance of the
   argument's primitive numeric type and only MAY return the derived one,
   so the result's type is judged by instance-of, not by representation."
  (and (cl-xml-vocabularies/atomic-types:subtype-of-p
        (string-downcase (symbol-name (cl-xml-vocabularies/types:xpath-type-of value)))
        type-name)
       t))

;;; ===================================================================
;;; LAYER 1 — coerce-fn-arg per (convention × input shape)
;;;
;;; Each test takes the form
;;;   (check "name" expected (call-coerce input convention))
;;;
;;; The expectations encode the post-Cut-2 contract per the
;;; investigation report's Design C. Tests that pass on the current
;;; code carry no annotation; tests that describe the post-rewrite
;;; contract carry [POST-CUT-2] in the name so the runner output
;;; makes the working set legible.
;;; ===================================================================

(defun test-coerce-shapes ()
  "Pin coerce-fn-arg's behaviour for each convention × input shape."

  ;; --- :atomic ---
  (check "atomic/bare-string"     "abc"   (call-coerce "abc" :atomic))
  (check "atomic/integer"         5       (call-coerce 5 :atomic))
  (check "atomic/double"          3.14d0  (call-coerce 3.14d0 :atomic))
  (check "atomic/empty-list"      nil     (call-coerce nil :atomic))
  (check "atomic/singleton-list"  "a"     (call-coerce '("a") :atomic))
  (check "atomic/multi-list"      '("a" "b") (call-coerce '("a" "b") :atomic))
  (check "atomic/true"            :true   (call-coerce :true :atomic))
  (check "atomic/false"           :false  (call-coerce :false :atomic))
  (check "atomic/nan"             :nan    (call-coerce :nan :atomic))
  (check "atomic/+inf"            :+inf   (call-coerce :+inf :atomic))
  (check "atomic/-inf"            :-inf   (call-coerce :-inf :atomic))
  (check "atomic/typed-value-passes-through"
         (ti :integer 5)
         (call-coerce (ti :integer 5) :atomic)
         :test #'typed-value-equal)
  (check "atomic/singleton-typed-value-unwraps-to-typed-value"
         (ti :integer 5)
         (call-coerce (list (ti :integer 5)) :atomic)
         :test #'typed-value-equal)
  ;; Node atomization — needs a node fixture
  (let ((node (parse-doc-element "<x>5</x>" "x")))
    (check "atomic/node-becomes-string-value"
           "5"
           (call-coerce node :atomic))
    (check "atomic/singleton-node-becomes-string-value"
           "5"
           (call-coerce (list node) :atomic)))

  ;; --- :node ---
  ;; Singleton-unwrap, no atomization. Node identity preserved.
  (check ":node/empty-list"       nil     (call-coerce nil :node))
  (check ":node/singleton-list-of-string" "a"
         (call-coerce '("a") :node))
  (let ((node (parse-doc-element "<y/>" "y")))
    (check ":node/singleton-list-of-node-preserves-node-identity"
           t
           (eq node (call-coerce (list node) :node)))
    (check ":node/bare-node-passes-through"
           t
           (eq node (call-coerce node :node))))

  ;; --- :item* ---
  ;; No coercion. Lists pass as lists; nodes pass as nodes.
  (let ((node (parse-doc-element "<z/>" "z")))
    (check ":item*/bare-node-passes-through"
           t
           (eq node (call-coerce node :item*)))
    (check ":item*/singleton-list-of-node-stays-list"
           (list node)
           (call-coerce (list node) :item*)
           :test (lambda (a b)
                   (and (consp b) (null (cdr b)) (eq (car a) (car b))))))
  (check ":item*/multi-list-passes-through"
         '(1 2 3) (call-coerce '(1 2 3) :item*))

  ;; --- :numeric ---
  ;; Discriminates by source-shape per F&O §3.4. Nodes (the natural
  ;; untypedAtomic source) atomize-and-promote to xs:double. Bare
  ;; xs:strings (literals or explicit xs:string-typed values) do
  ;; NOT promote: the coercer itself raises XPTY0004.
  (check ":numeric/integer-passes-through"
         5 (call-coerce 5 :numeric))
  (check ":numeric/double-passes-through"
         3.14d0 (call-coerce 3.14d0 :numeric))
  ;; internal record of 2026-11-09 (review G1): this cell expected the string back, and the
  ;; coercer's XPTY0004 killed the runner here, 33 cells unrun, while the
  ;; gate booked a constant pass 55. The spec's answer is the error: XPath
  ;; 3.1 §3.1.5.2 (id-function-conversion-rules) casts only untypedAtomic
  ;; and promotes only numerics, then "a type error is raised
  ;; [err:XPTY0004]"; spec:xpath-40#id-item-coercion-rules “Item Coercion
  ;; Rules” adds relabelling and numeric-to-numeric conversion, no
  ;; string-to-numeric.
  (check ":numeric/bare-string-does-not-promote"
         "XPTY0004" (call-coerce-error-code "3.1" :numeric))
  ;; internal record of 2026-11-09: an xs:integer is an instance of xs:numeric, "used
  ;; unchanged" (spec:xpath-40#id-item-coercion-rules “Item Coercion
  ;; Rules”); this engine's xs:integer IS the bare
  ;; integer, so the wrapper coming back unwrapped is the same XDM value.
  ;; The cell compared representations (typed-value against 5) and failed
  ;; on that alone, unseen while the runner died at the cell above.
  (check ":numeric/typed-value-preserved-on-input"
         5
         (call-coerce (ti :integer 5) :numeric)
         :test #'eql)
  (check ":numeric/nan-passes-through"
         :nan (call-coerce :nan :numeric))
  (check ":numeric/+inf-passes-through"
         :+inf (call-coerce :+inf :numeric))
  (check ":numeric/empty-list-passes-through"
         nil (call-coerce nil :numeric))
  ;; Node promotion: node with numeric content → xs:double; node with
  ;; non-numeric content → FORG0001. internal record of 2026-11-09: the untypedAtomic "is cast
  ;; to the expected generalized atomic type" (XPath 3.1 §3.1.5.2), and
  ;; "foo" is in no member's lexical space; NaN is fn:number's answer,
  ;; which only XPath 1.0 compatibility mode applies (to xs:double). The
  ;; cell expected NaN and never ran (the runner died at cell 25).
  (let ((numeric-node (parse-doc-element "<n>5</n>" "n"))
        (non-numeric (parse-doc-element "<n>foo</n>" "n")))
    (check ":numeric/node-with-numeric-content-promotes"
           5 (call-coerce numeric-node :numeric))
    (check ":numeric/singleton-list-of-numeric-node-promotes"
           5 (call-coerce (list numeric-node) :numeric))
    (check ":numeric/node-with-non-numeric-content-raises-forg0001"
           "FORG0001" (call-coerce-error-code non-numeric :numeric))))


;;; ===================================================================
;;; LAYER 2 — end-to-end dispatch via eval-function-call
;;;
;;; Construct IR forms with :literal arguments and run the whole
;;; dispatch pipeline. Pins the integration of:
;;;   - convention lookup
;;;   - per-arg coercion
;;;   - function call
;;;   - output policy (post-Cut-2)
;;;
;;; The shapes that regressed in the 2026-04-27 morning :numeric
;;; experiment are pinned here so any rewrite must keep them green.
;;; ===================================================================

(defun test-dispatch-integration ()
  "Pin end-to-end dispatch for representative function shapes."

  ;; --- Math monadic functions ---
  ;; Bare numbers — should work today and after rewrite.
  (check "abs/bare-negative-integer"
         5 (call-fn-via-dispatcher "abs" -5))
  (check "abs/bare-negative-double"
         5.5d0 (call-fn-via-dispatcher "abs" -5.5d0))
  (check "abs/zero"
         0 (call-fn-via-dispatcher "abs" 0))
  (check "abs/nan"
         :nan (call-fn-via-dispatcher "abs" :nan))
  (check "abs/+inf"
         :+inf (call-fn-via-dispatcher "abs" :+inf))
  (check "abs/-inf"
         :+inf (call-fn-via-dispatcher "abs" :-inf))

  ;; Typed-value preservation — abs of xs:integer should yield xs:integer.
  ;; This is what the morning :numeric regression broke. Pinned so
  ;; any future dispatcher rewrite must keep the type identity.
  ;; internal record of 2026-11-09: judged by value and instance-of (NUMERIC-INSTANCE-OF-P),
  ;; not by wrapper: the engine's xs:integer is a bare integer, and F&O 3.1
  ;; §4.4.1 guarantees abs(xs:short) an xs:integer, the xs:short only
  ;; "may". Both cells compared representations and failed on that alone,
  ;; unseen while the runner died in layer 1.
  (check "abs/xs-integer-preserves-type"
         '(5 t)
         (let ((r (call-fn-via-dispatcher "abs" (ti :integer -5))))
           (list r (numeric-instance-of-p r "integer"))))
  (check "abs/xs-short-preserves-type"
         '(5 t)
         (let ((r (call-fn-via-dispatcher "abs" (ti :short -5))))
           (list (if (cl-xml-vocabularies/types:typed-value-p r)
                     (cl-xml-vocabularies/types:tv-value r)
                     r)
                 (numeric-instance-of-p r "integer"))))

  ;; xs:string passed to a numeric function is XPTY0004 per spec
  ;; (§3.4 promotion is for untypedAtomic specifically, not for
  ;; bare strings). Currently surfaces as a generic
  ;; no-applicable-method; correct behavioural shape — only the
  ;; error class is suboptimal. Pinned as :error so the test
  ;; stays green if/when we wrap the generic failure as a typed
  ;; XPTY0004.
  (check "abs/string-arg-rejects"
         t
         (handler-case (progn (call-fn-via-dispatcher "abs" "3.1") nil)
           (error () t)))
  (check "abs/unparseable-string-also-rejects"
         t
         (handler-case (progn (call-fn-via-dispatcher "abs" "abc") nil)
           (error () t)))
  ;; Node-with-numeric-content reaches a numeric function as
  ;; xs:double per the §3.4 untypedAtomic promotion. This was the
  ;; opportunity opened by the source-shape discrimination; the
  ;; QT3 abs/floor/ceiling tests use this shape and the previous
  ;; no-applicable-method-on-string mode was a coincidental pass
  ;; (test had <error/> expected), not a feature. With math
  ;; routing through :numeric, abs(node-with-content-"-5") should
  ;; produce 5d0.
  (let ((numeric-node (parse-doc-element "<n>-5</n>" "n")))
    (check "abs/node-with-numeric-content-promotes-and-computes"
           5d0 (call-fn-via-dispatcher "abs" numeric-node)))

  ;; --- Floor / ceiling / round shapes ---
  (check "floor/positive-double"
         3.0 (call-fn-via-dispatcher "floor" 3.7))
  (check "floor/negative-double"
         -4.0 (call-fn-via-dispatcher "floor" -3.7))
  (check "ceiling/positive-double"
         4.0 (call-fn-via-dispatcher "ceiling" 3.2))
  (check "floor/string-arg-rejects"
         t
         (handler-case (progn (call-fn-via-dispatcher "floor" "3.7") nil)
           (error () t)))

  ;; --- Node-arg functions ---
  ;; local-name should receive the node, not its string-value.
  ;; This was the original whitelist target (node-preserving).
  (let ((node (parse-doc-element "<para id='p1'>text</para>" "para")))
    (check "local-name/preserves-node"
           "para" (call-fn-via-dispatcher "local-name" node))
    (check "local-name/singleton-list-of-node"
           "para" (call-fn-via-dispatcher "local-name" (list node))))

  ;; --- Mixed-arg functions ---
  ;; lang takes (xs:string?, node()) — first atomic, second node-preserving.
  (let ((node (parse-doc-element
                "<r xmlns:xml='http://www.w3.org/XML/1998/namespace'><x xml:lang='en'/></r>"
                "x")))
    (check "lang/string-and-node-mixed-conventions"
           :true (call-fn-via-dispatcher "lang" "en" node)))

  ;; --- Item-passthrough functions ---
  ;; subsequence on list of nodes preserves node identity through
  ;; the slice. This is what broke before *node-arg-fn-names* was
  ;; extended; now expressed via :item* convention.
  (let* ((doc-xml "<r><a/><b/><c/></r>")
         (root (parse-doc-element doc-xml "r"))
         (children (nav:child-nodes root)))
    (check* "subsequence/preserves-node-identity"
            t
            (let ((result (call-fn-via-dispatcher "subsequence"
                                                  children 2 1)))
              (and (consp result) (eq (car result) (second children)))))))


;;; ===================================================================
;;; LAYER 3 — output-policy verification (post-Cut-2 contract)
;;; ===================================================================

(defun test-output-policy ()
  "Pin the type-of-result contract per F&O / Design C output policies.

   abs / floor / ceiling / round / round-half-to-even all carry
   the :preserve-arg-1-type policy: result has the same type as
   the input argument. Other functions return fixed types
   (count → xs:integer, string → xs:string) and don't preserve
   input typing."

  ;; internal record of 2026-11-09: the two typed cells judged by instance-of
  ;; (NUMERIC-INSTANCE-OF-P). F&O 3.1 §4.4.1: "if the type of $arg is an
  ;; instance of type T then the result will also be an instance of T" for
  ;; T among float, double, decimal, integer; a type derived from them
  ;; "may" be returned. So abs(xs:short) owes an xs:integer, not an
  ;; xs:short, and ceiling(xs:integer 5) an xs:integer, which the bare
  ;; integer is. Both asked for a typed-value wrapper and failed on that
  ;; alone, unseen while the runner died in layer 1.
  (check* "[POST-CUT-2] abs-on-xs-short-returns-an-xs-integer"
          t
          (numeric-instance-of-p (call-fn-via-dispatcher "abs" (ti :short -5)) "integer"))
  (check* "[POST-CUT-2] floor-on-xs-double-returns-double"
          t
          (let ((r (call-fn-via-dispatcher "floor" 3.7d0)))
            (typep r 'double-float)))
  (check* "[POST-CUT-2] ceiling-on-xs-integer-returns-xs-integer"
          t
          (numeric-instance-of-p (call-fn-via-dispatcher "ceiling" (ti :integer 5)) "integer"))
  ;; abs(NaN) — type preservation doesn't apply because NaN isn't
  ;; numberp; the result is just :nan.
  (check "abs-on-nan-returns-nan-no-type-wrapping"
         :nan
         (call-fn-via-dispatcher "abs" :nan)))


;;; ===================================================================
;;; Driver
;;; ===================================================================

(defun run-coercion-tests ()
  "Run the full Cut 3 pinning suite. Returns nothing useful; report
   prints pass/fail counts. Tests carry [POST-CUT-2] in the name
   for behaviour that depends on the dispatcher rewrite landing —
   at the moment of writing those are expected to fail; after the
   rewrite they're expected to pass."
  (reset-counts)
  (with-test-captures
    (test-coerce-shapes)
    (test-dispatch-integration)
    (test-output-policy))
  (report)
  (when *failure-records*
    (format t "~%~%--- Failure records (post-mortem inspectable) ---~%")
    (dolist (rec (reverse *failure-records*))
      (format t "  ~A~%    expected: ~S~%    actual:   ~S~%"
              (getf rec :name) (getf rec :expected) (getf rec :actual)))))

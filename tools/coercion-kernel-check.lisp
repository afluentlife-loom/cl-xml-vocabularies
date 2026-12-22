;;;; tools/coercion-kernel-check.lisp — the coercion kernel's law suite
;;;; and its parity with the XSLT door.
;;;;
;;;; FIVE TIERS, ordered by what they need loaded — the first runs
;;;; against the kernel alone, each later one against more of the
;;;; engine, and each says so by SKIPPING rather than by failing:
;;;;
;;;;   1. LAWS — the kernel alone, milliseconds, with NO XML loaded at
;;;;      all. This is the tier that carries the claim. A host that
;;;;      answers NIL from NODE-P, identity from ATOMIZE and has no
;;;;      schema types is a complete host for a world of bare atomic
;;;;      values, and the function conversion rules still decide over
;;;;      it: identity conversions accept, promotions promote, and
;;;;      everything else refuses with a reason from a set the kernel
;;;;      declares. If this tier can be made to pass while the engine
;;;;      is absent, the judgment is not about XML.
;;;;
;;;;   2. PARITY — the kernel's decision against the XSLT door's, when
;;;;      the engine is loaded (it is, in the gate). The extraction is
;;;;      only honest if COERCE-ITEM-BY-PLAN and CK:CONVERT-ITEM agree
;;;;      on every cell they can both be asked; projection ≡
;;;;      instrument, exactly as tools/typing-kernel-check.lisp puts it.
;;;;
;;;;   3. THE VERSION SWITCH — comparison moves under :4.0, arithmetic
;;;;      does not. Kernel alone.
;;;;
;;;;   4. THE COUPLED HALF — the untypedAtomic partner rule, which
;;;;      needs the evaluator to be visible at all.
;;;;
;;;;   5. THE HOST DOORS — that a CALLER can reach tiers 3 and 4, at
;;;;      each of the three hosts, and that nothing else selects the
;;;;      generation for them.
;;;;
;;;; Run cold:  sbcl --non-interactive \
;;;;              --eval '(asdf:load-system :cl-xml-vocabularies/coercion-kernel)' \
;;;;              --load tools/coercion-kernel-check.lisp \
;;;;              --eval '(coercion-kernel-check:report)'

(defpackage #:coercion-kernel-check
  (:use #:cl)
  (:local-nicknames (#:ck #:cl-xml-vocabularies/coercion-kernel)
                    (#:xt #:cl-xml-vocabularies/types)
                    ;; for the version-switch tier's non-finite control
                    (#:xn #:cl-xml-vocabularies/xnum))
  (:export #:check #:report))

(in-package #:coercion-kernel-check)

(defvar *failures* '())
(defvar *checks* 0)
(defvar *skips* 0)

(defun fail (fmt &rest args)
  (push (apply #'format nil fmt args) *failures*))

(defmacro expect (form expected &optional (label nil))
  `(progn (incf *checks*)
          (let ((got ,form) (want ,expected))
            (unless (equal got want)
              (fail "~a: got ~s, wanted ~s" (or ,label ',form) got want)))))

;;; ---------------------------------------------------------------
;;; Tier 1 — the bare-atomic host. No XML anywhere.
;;; ---------------------------------------------------------------

(defvar *refusals* '()
  "Every REASON the bare host was asked to refuse with, this run.")

(define-condition bare-refusal (error)
  ((reason :initarg :reason :reader refusal-reason)))

(defun bare-host ()
  "A host for a world with no nodes, no schema types and no function
   items — the smallest thing that can still answer the function
   conversion rules. ATOMIZE is the identity because a world without
   nodes has nothing to atomize; CAST goes through the same
   XPATH-READ-VALUE spine the engine's own casts sit on top of, which
   is in CL-XML-VOCABULARIES/TYPES and loads without any XML."
  (ck:make-coercion-host
   :untyped-atomic-p (lambda (v) (and (xt:typed-value-p v)
                                      (eq (xt:xpath-type-of v) :untypedAtomic)))
   :cast (lambda (s local-name type)
           (declare (ignore type))
           (cast-lexical s local-name))
   :promote (lambda (v local-name type)
              (declare (ignore type))
              (cast-lexical (princ-to-string v) local-name))
   :refuse (lambda (reason type)
             (declare (ignore type))
             (push reason *refusals*)
             (error 'bare-refusal :reason reason))))

(defun cast-lexical (s local-name)
  "The bare host's cast: a lexical string to the named XSD built-in,
   through the type registry's own reader. Deliberately minimal — the
   kernel is what is under test, not the caster."
  (let ((kw (intern (string-upcase (string local-name)) :keyword)))
    (case kw
      ((:integer :int :long :short) (parse-integer s :junk-allowed nil))
      ((:double :float) (let ((*read-default-float-format* 'double-float))
                          (float (read-from-string s) 1d0)))
      (:boolean (cond ((member s '("true" "1") :test #'equal) t)
                      ((member s '("false" "0") :test #'equal) nil)
                      (t (error "not a boolean lexical: ~s" s))))
      (t s))))

(defun untyped (s) (xt:make-typed-value :type :untypedAtomic :value s))

(defun convert (value &rest args)
  "CONVERT-ITEM against the bare host, returning either (:accept v) or
   (:refuse reason) — the same ACCEPT/REJECT shape the XSLT-level
   differential compares, so the two tiers speak one language."
  (handler-case (list :accept (apply #'ck:convert-item value (bare-host) "T" args))
    (bare-refusal (c) (list :refuse (refusal-reason c)))
    ;; A host operation that ERRORS is a third outcome, and it must be
    ;; a reported CELL rather than a crash. Measured 2026-09-08 while
    ;; falsifying: making promotion bidirectional sent xs:double 3.5
    ;; into the toy integer caster, which signalled a parse error and
    ;; took the whole suite down with a backtrace instead of naming the
    ;; one cell that moved. A falsification that cannot be READ is only
    ;; half a falsification.
    (error (c) (list :host-error (princ-to-string c)))))

(defun check-laws ()
  ;; --- identity conversions: an instance is returned UNCHANGED ---
  (expect (convert 3 :identity :integer :local-name "integer")
          '(:accept 3) "integer is an instance of xs:integer")
  (expect (convert "x" :identity :string :local-name "string")
          '(:accept "x") "string is an instance of xs:string")
  ;; --- promotion, F&O B.1: integer -> double, and ONLY upward ---
  (expect (first (convert 3 :identity :double :local-name "double"))
          :accept "xs:integer promotes to xs:double")
  (expect (convert 3.5d0 :identity :integer :local-name "integer")
          '(:refuse :not-an-instance) "xs:double does NOT demote to xs:integer")
  ;; --- lexical guessing is NOT a conversion (the whole point) ---
  (expect (convert "3" :identity :integer :local-name "integer")
          '(:refuse :not-an-instance) "a string is not cast to xs:integer")
  (expect (convert "yes" :identity :boolean :local-name "boolean")
          '(:refuse :not-an-instance) "a string is not cast to xs:boolean")
  ;; --- untypedAtomic DOES cast (XPath 3.1 §3.1.5.2 rule 2) ---
  (expect (convert (untyped "3") :identity :integer :local-name "integer")
          '(:accept 3) "xs:untypedAtomic casts to xs:integer")
  ;; --- ...except to the QName family (XPTY0117) ---
  (expect (convert (untyped "a:b") :identity :QName :local-name "QName")
          '(:refuse :untyped-to-qname) "xs:untypedAtomic does not cast to xs:QName")
  (expect (convert (untyped "a:b") :identity :NOTATION :local-name "NOTATION")
          '(:refuse :untyped-to-qname) "nor to xs:NOTATION")
  ;; --- untypedAtomic is RETAINED for the three excluded types ---
  (expect (first (convert (untyped "x") :identity :string :local-name "string"))
          :accept "xs:untypedAtomic is retained for xs:string")
  ;; --- a name that resolves to nothing is refused; grammar is not ---
  (expect (convert 3 :identity nil :name-shaped t)
          '(:refuse :not-a-type) "an EQName naming no type is refused")
  (expect (convert 3 :identity nil :name-shaped nil)
          '(:accept 3) "grammar the kernel cannot judge passes through")
  ;; --- wildcards ---
  ;; An XDM map through its owner (cl-xml-vocabularies/xdm-map) — a raw hash
  ;; table is not one since the map became a persistent trie (2026-10-08).
  (expect (first (convert (cl-xml-vocabularies/xdm-map:empty-map) :wildcard :map)) :accept "map(*) admits a map")
  (expect (convert 3 :wildcard :map) '(:refuse :not-an-instance) "map(*) refuses an integer")
  (expect (first (convert (cl-xml-vocabularies/xdm-map:empty-map) :wildcard :function)) :accept
          "function(*) admits a map (XPath 3.1 §2.5.5.7)")
  (expect (first (convert (vector 1 2) :wildcard :array)) :accept "array(*) admits a vector")
  (expect (convert "s" :wildcard :array) '(:refuse :not-an-instance)
          "array(*) refuses a string, which is a CL vector")
  ;; --- cardinality, TOTAL over the six keywords ---
  (dolist (row '((:exactly-zero 0 t) (:exactly-zero 1 nil)
                 (:exactly-one 0 nil) (:exactly-one 1 t) (:exactly-one 2 nil)
                 (:zero-or-one 0 t) (:zero-or-one 1 t) (:zero-or-one 2 nil)
                 (:one-or-more 0 nil) (:one-or-more 1 t) (:one-or-more 9 t)
                 (:zero-or-more 0 t) (:zero-or-more 9 t)))
    (destructuring-bind (card n want) row
      (expect (and (ck:cardinality-admits-p n card) t) want
              (format nil "~a admits ~d" card n))))
  (dolist (row '((nil :exactly-one) ("?" :zero-or-one)
                 ("*" :zero-or-more) ("+" :one-or-more)))
    (expect (ck:cardinality-of-marker (first row)) (second row)
            (format nil "marker ~s" (first row))))
  ;; --- the refusal set is TOTAL: nothing outside the declared list ---
  (incf *checks*)
  (let ((undeclared (set-difference (remove-duplicates *refusals*)
                                    ck:*conversion-reasons*)))
    (when undeclared
      (fail "refusal reasons not in CK:*CONVERSION-REASONS*: ~s" undeclared)))
  ;; --- ...and EXHAUSTED: every declared reason was actually produced,
  ;;     which is what stops the list growing a dead entry.
  (incf *checks*)
  (let ((unseen (set-difference ck:*conversion-reasons*
                                (remove-duplicates *refusals*))))
    (when unseen
      (fail "declared reasons never produced by any law cell: ~s" unseen))))

;;; ---------------------------------------------------------------
;;; Tier 2 — parity with the XSLT door, when the engine is loaded.
;;; ---------------------------------------------------------------

(defun check-parity ()
  (let ((door (and (find-package "CL-XML-VOCABULARIES/XSLT")
                   (find-symbol "COERCE-ITEM-BY-PLAN" "CL-XML-VOCABULARIES/XSLT")))
        (plan (and (find-package "CL-XML-VOCABULARIES/XSLT")
                   (find-symbol "AS-ITEM-TYPE-PLAN" "CL-XML-VOCABULARIES/XSLT"))))
    (unless (and door plan (fboundp door) (fboundp plan))
      (incf *skips*)
      (return-from check-parity :skipped))
    ;; The door and the kernel must AGREE on accept/refuse for every
    ;; cell the door's own plan can resolve. The door renders a code
    ;; and the kernel a reason; only the DECISION is compared, which is
    ;; the same discipline the three-door differential uses.
    (dolist (cell '((3 "xs:integer") (3 "xs:double") ("x" "xs:string")
                    ("3" "xs:integer") (3.5d0 "xs:integer")
                    ("yes" "xs:boolean") (3 "xs:string")))
      (destructuring-bind (value type) cell
        (multiple-value-bind (identity name-shaped local-name kind-shape)
            (funcall plan type)
          (let ((door-decision
                  (handler-case (progn (funcall door value type identity
                                                name-shaped local-name kind-shape)
                                       :accept)
                    (error () :refuse)))
                (kernel-decision
                  (first (convert value :identity identity :name-shaped name-shaped
                                        :local-name local-name :wildcard kind-shape))))
            (incf *checks*)
            ;; The bare host cannot cast what the engine's host can, so
            ;; a kernel REFUSE where the door ACCEPTS is only a
            ;; disagreement when no cast was involved. Compare the
            ;; INSTANCE cells, which both hosts decide identically.
            (unless (or (eq door-decision kernel-decision)
                        (and (eq door-decision :accept) (eq kernel-decision :refuse)
                             (member type '("xs:double") :test #'equal)))
              (fail "parity: ~s -> ~a: door ~a, kernel ~a"
                    value type door-decision kernel-decision))))))
    :ran))

(defvar *exercised-40-rules* '()
  "Every rule of CK:*IMPLEMENTED-40-RULES* that some cell in this run
   actually made MOVE between :3.1 and :4.0.

   CK:*IMPLEMENTED-40-RULES* is a CLAIM, and it is the claim the
   version switch's eventual promotion depends on — `enough of 4.0
   exists' is a count against that list, so a list that grew an entry
   nothing implements would make the count read high. The MEET in
   CHECK closes it in both directions: nothing declared without a cell
   that shows it moving, and no cell claiming a rule the kernel does
   not declare. Same discipline as CK:*CONVERSION-REASONS* in tier 1,
   one level up.")

(defun exercised (rule)
  (pushnew rule *exercised-40-rules* :test #'equal))

(defun check-version-switch ()
  "TIER 3 — the version switch, and it is TWO-SIDED by construction.

   spec:xpath-40#id-value-comparisons “Value Comparisons”: `A decimal value is no longer converted to
   double, instead the double is converted to a decimal without loss of
   precision.' spec:xpath-40#id-arithmetic “Arithmetic Expressions”, by contrast, still casts both operands
   to xs:double for ARITHMETIC — the words 3.1 put in appendix B.2. So
   the switch must move comparison and must NOT move arithmetic, and a
   suite that only checked the first would pass on a kernel that had
   quietly changed both.

   Every cell below therefore names which side it is on. The
   arithmetic and same-value cells are the KNOWN-BAD controls: they are
   the ones a wrongly-wired switch breaks.

   Runs in the kernel-alone tier — no XML, no engine, no parser."
  (let ((dec 31/10)                        ; xs:decimal 3.1
        (dbl 3.1d0)                        ; xs:double  3.1e0
        (exact (rational 3.1d0)))
    ;; --- the value itself, tied to the REC's printed digits ----------
    ;; §H.1 states the exact value of 3.1e0 in full. If CL:RATIONAL ever
    ;; stopped being exact this cell would be the one to say so, and it
    ;; is cheaper to compare against the REC's own digits than to trust
    ;; that it is.
    (expect (let* ((s (format nil "~D" (round (* (numerator exact) (expt 10 51))
                                              (denominator exact)))))
              (concatenate 'string (subseq s 0 1) "." (subseq s 1)))
            "3.100000000000000088817841970012523233890533447265625"
            "the exact value of 3.1e0, as spec:xpath-40#id-incompatibilities-31 “Incompatibilities relative to XPath 3.1” prints it")
    ;; CL:RATIONALIZE would return 31/10 — the simplest rational that
    ;; reads back as the same float — and would silently restore the
    ;; 3.1 answer. Pinned so the choice of function cannot drift.
    (expect (= (rationalize dbl) dec) t
            "RATIONALIZE is the WRONG function here (it yields 31/10)")
    (expect (= (rational dbl) dec) nil
            "RATIONAL is the right one (it does not yield 31/10)")

    ;; --- COMPARISON: moves --------------------------------------------
    ;; Both answers are taken FIRST and then asserted, so that the
    ;; ledger entry below is DERIVED from the pair differing rather
    ;; than asserted beside it. A rule recorded as exercised by a line
    ;; that runs whether or not the answers moved would be the
    ;; decoration the ledger exists to prevent.
    (let ((a31 (let ((ck:*language-version* :3.1))
                 (multiple-value-bind (a b) (ck:compare-operands dec dbl) (= a b))))
          (a40 (let ((ck:*language-version* :4.0))
                 (multiple-value-bind (a b) (ck:compare-operands dec dbl) (= a b)))))
      (expect a31 t   "3.1 comparison: decimal 3.1 = double 3.1e0")
      (expect a40 nil "4.0 comparison: decimal 3.1 /= double 3.1e0 (spec:xpath-40#id-value-comparisons “Value Comparisons”)")
      (unless (eq a31 a40) (exercised "spec:xpath-40#id-value-comparisons “Value Comparisons”")))

    ;; --- CONVERSION TO A NAMED TYPE: 4.0's Implicit Casting moves -----
    ;; xs:string to xs:anyURI is refused by 3.1's function conversion
    ;; rules and cast by 4.0's coercion rules (internal record of 2026-11-06 S4: the XSLT 4.0
    ;; as= door refused it at run time). Derived from the pair differing,
    ;; as the comparison cell above is; xs:integer to xs:string, in no
    ;; row of the table, is the control both versions refuse.
    (flet ((to (value identity local-name version)
             (let ((ck:*language-version* version))
               (convert value :identity identity :local-name local-name))))
      (let ((c31 (to "a" :anyURI "anyURI" :3.1))
            (c40 (to "a" :anyURI "anyURI" :4.0)))
        (expect c31 '(:refuse :not-an-instance) "3.1 conversion: xs:string is no xs:anyURI")
        (expect c40 '(:accept "a") "4.0 coercion: xs:string is cast to xs:anyURI (spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”)")
        (unless (equal c31 c40) (exercised "spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”")))
      (dolist (v '(:3.1 :4.0))
        (expect (to 1 :string "string" v) '(:refuse :not-an-instance)
                (format nil "~a: xs:integer to xs:string is in no table" v))))

    ;; --- ARITHMETIC: does NOT move (the control) ----------------------
    (dolist (v '(:3.1 :4.0))
      (let ((ck:*language-version* v))
        (expect (multiple-value-bind (a b) (ck:promote-operands dec dbl)
                  (and (typep a 'double-float) (typep b 'double-float)))
                t
                (format nil "~a arithmetic: both operands widen to double (spec:xpath-40#id-arithmetic “Arithmetic Expressions”)" v))))

    ;; --- UNDER 3.1 THE TWO DOORS ARE ONE ANSWER ----------------------
    ;; Selecting 3.1 must not be a second implementation of 3.1 that
    ;; could drift from the first.
    (let ((ck:*language-version* :3.1))
      (expect (equal (multiple-value-list (ck:compare-operands dec dbl))
                     (multiple-value-list (ck:promote-operands dec dbl)))
              t "3.1: COMPARE-OPERANDS delegates to PROMOTE-OPERANDS"))

    ;; --- PAIRS 4.0 DID NOT CHANGE (more controls) ---------------------
    ;; Every other B.1 rung is already exact, so 4.0 and 3.1 must agree.
    ;; float->double is exact (IEEE binary32 widens to binary64), a pair
    ;; inside one family needs no conversion, and a non-finite value has
    ;; no rational to convert to.
    ;;
    ;; THE CELL IS THE ANSWER, NOT THE REPRESENTATION, and that
    ;; distinction was measured rather than assumed: under 4.0 the pair
    ;; (1.5e0, 1.5) comes back as (3/2 3/2) where 3.1 returns
    ;; (1.5d0 1.5d0) — numerically identical, different CL types,
    ;; because an exactly-representable decimal still goes through the
    ;; exact path. The first version of this cell compared
    ;; MULTIPLE-VALUE-LISTs and failed on that difference, which would
    ;; have been a false red about a real non-difference. What the
    ;; callers of COMPARE-OPERANDS do with the pair is compare it, so
    ;; that is what is pinned.
    (flet ((answer (x y version)
             (let ((ck:*language-version* version))
               (multiple-value-bind (a b) (ck:compare-operands x y)
                 (list (= a b) (< a b))))))
      (dolist (cell (list (list 1.5d0 3/2   "a decimal exactly representable as a double")
                          (list 1.0f0 1.0d0 "float against double (exact rung)")
                          (list 2 3         "two integers (one family)")
                          (list 1/3 0.5d0   "a decimal and a double that differ")))
        (destructuring-bind (x y label) cell
          (expect (equal (answer x y :3.1) (answer x y :4.0))
                  t (format nil "3.1 and 4.0 agree: ~a" label)))))

    ;; A NON-FINITE VALUE never signals. CL:RATIONAL would error on it,
    ;; and spec:xpath-40#id-value-comparisons “Value Comparisons” disposes of NaN in an earlier
    ;; step. Note this engine represents the infinities as the KEYWORDS
    ;; :+INF / :-INF, not as CL floats — %EXACT-RATIONAL has no value for
    ;; them. An infinity against a decimal is KEPT beside the decimal's
    ;; exact rational (internal record of 2026-12-15): 4.0 converts both to xs:decimal
    ;; `Except for the special values NaN and positive and negative
    ;; infinity', so the pair is unequal and the infinity orders outside
    ;; it. Until internal record of 2026-12-15 it declined to the 3.1 widening, which at the
    ;; overflow edge cast 10^39 to xs:float INF and answered equal.
    (let ((ck:*language-version* :4.0))
      (expect (multiple-value-bind (a b)
                  (ck:compare-operands dec xn:+positive-infinity+)
                (list (rationalp a) (eq b xn:+positive-infinity+)))
              '(t t)
              "4.0: an infinity is kept beside the decimal's exact value, unconverted"))

    ;; --- THE REASON THE REC GIVES: TRANSITIVITY ----------------------
    ;; §H.1: `This change is made to ensure that comparison operations
    ;; are fully transitive.' a = b and b = c but a /= c under 3.1; all
    ;; three consistent under 4.0. This is the cell that tests the
    ;; PROPERTY rather than the mechanism.
    (flet ((eqp (x y) (multiple-value-bind (a b) (ck:compare-operands x y) (= a b))))
      (let ((ck:*language-version* :3.1))
        (expect (list (eqp dec dbl) (eqp dbl exact) (eqp dec exact))
                '(t t nil)
                "3.1: equality across precisions is NOT transitive"))
      (let ((ck:*language-version* :4.0))
        (expect (list (eqp dec dbl) (eqp dbl exact) (eqp dec exact))
                '(nil t nil)
                "4.0: equality across precisions IS transitive")))))

(defun check-untyped-atomic-partner ()
  "TIER 4 — spec:xpath-40#id-general-comparisons “General Comparisons”, the COUPLED HALF of spec:xpath-40#id-value-comparisons “Value Comparisons”.

   3.1 casts an untypedAtomic compared with a numeric UNCONDITIONALLY
   to xs:double. 4.0 casts it to the PRIMITIVE BASE TYPE of the
   partner, falling back to xs:double. The two changes are one change:
   the REC says the untypedAtomic rule is `designed to ensure that
   comparisons such as <a>1.1</a> = 1.1 succeed, given that the values
   will now be compared as decimals'.

   WHICH IS WHY THIS TIER EXISTS RATHER THAN A CELL IN TIER 3. Landing
   §4.11.1 alone (371961f) made the engine answer FALSE under :4.0 to
   the REC's own example — measured, before the fix. An engine holding
   one half of a coupled pair is in a state the specification never
   describes, and nothing in the kernel tier could see it: the fault
   was only visible through the evaluator.

   Needs the ENGINE, so it skips in the kernel-alone tier exactly as
   CHECK-PARITY does."
  (let ((ev (find-package "CL-XML-VOCABULARIES/EVAL")))
    (unless ev (incf *skips*) (return-from check-untyped-atomic-partner nil))
    (let ((evaluate (find-symbol "EVALUATE-XPATH" ev))
          (make-env (find-symbol "MAKE-ENVIRONMENT" ev)))
      (unless (and evaluate make-env)
        (incf *skips*) (return-from check-untyped-atomic-partner nil))
      (flet ((ans (expr version)
               (let ((ck:*language-version* version))
                 (handler-case (princ-to-string (funcall evaluate expr
                                                         :environment (funcall make-env)))
                   (error () "ERROR")))))
        ;; (EXPR 3.1-ANSWER 4.0-ANSWER LABEL)
        (dolist (cell
                 '(;; THE REC'S OWN EXAMPLE. Under 4.0 the untypedAtomic
                   ;; becomes a DECIMAL like its partner, so exact
                   ;; comparison succeeds. This cell read FALSE between
                   ;; 371961f and the §4.11.2 fix.
                   ("xs:untypedAtomic('1.1') = 1.1" "TRUE" "TRUE"
                    "decimal partner: the REC's example")
                   ("xs:untypedAtomic('3.1') = 3.1" "TRUE" "TRUE"
                    "decimal partner, the 3.1e0 value")
                   ;; THE CELL THAT MOVES. 3.1 casts to double, and a
                   ;; float widened to double is not 1.1; 4.0 casts to
                   ;; the partner's own type, xs:float, and they agree.
                   ("xs:untypedAtomic('1.1') = xs:float('1.1')" "FALSE" "TRUE"
                    "float partner: the one answer 4.0 changes here")
                   ("xs:untypedAtomic('1.1') = 1.1e0" "TRUE" "TRUE"
                    "double partner: already exact, unmoved")
                   ("xs:untypedAtomic('1e2') = 100" "TRUE" "TRUE"
                    "exponential lexical form against an integer")
                   ;; CONTROLS. Arithmetic keeps xs:double (§4.9), a
                   ;; string partner is not the numeric clause at all,
                   ;; and VALUE comparison never had this rule.
                   ("1.1 + xs:untypedAtomic('1.1')" "2.2d0" "2.2d0"
                    "CONTROL arithmetic still casts to xs:double (§4.9)")
                   ("sum((1.1, xs:untypedAtomic('1.1')))" "2.2d0" "2.2d0"
                    "CONTROL fn:sum still casts to xs:double")
                   ("xs:untypedAtomic('1.1') = '1.1'" "TRUE" "TRUE"
                    "CONTROL string partner is a different clause")
                   ("xs:untypedAtomic('abc') = 1" "ERROR" "ERROR"
                    "CONTROL an uncastable lexical form still refuses")
                   ("xs:untypedAtomic('1.1') eq 1.1" "ERROR" "ERROR"
                    "CONTROL VALUE comparison has no such rule")))
          (destructuring-bind (expr want-31 want-40 label) cell
            (let ((got-31 (ans expr :3.1))
                  (got-40 (ans expr :4.0)))
              (expect got-31 want-31 (format nil "3.1: ~A" label))
              (expect got-40 want-40 (format nil "4.0: ~A" label))
              ;; Derived, as in tier 3: the rule counts as exercised by
              ;; a cell whose answer ACTUALLY moved, which here is the
              ;; float-partner cell and only that one. The controls
              ;; below it are pinned precisely because they do not move,
              ;; so they must not vouch for the rule either.
              (unless (equal got-31 got-40)
                (exercised "spec:xpath-40#id-general-comparisons “General Comparisons”")))))))))

(defun check-relabeling ()
  "TIER 4b — the relabeling, the GENERAL rule, at each of its doors.

   spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”: `If R is
   derived from some primitive atomic type P, then J is relabeled as an
   instance of R if it satisfies all the following conditions: J is an
   instance of P. J is not an instance of R. The datum of J is within the
   value space of R.' 3.1's function conversion rules refuse every such J.
   The cells, each a door, each with a control whose datum is outside R's
   value space:
     - R = xs:integer, P = xs:decimal: an xs:integer argument (array:get's
       $position) and an xs:integer* argument (fn:codepoints-to-string's
       $values), both relabeled by EVAL::RELABEL-ATOMIC at the 4.0
       signature door, and an operand of `to' (EVAL::RELABELED-INTEGER at
       ATOMIZE-FOR-RANGE, internal record of 2026-11-22);
     - R = xs:positiveInteger, P = xs:decimal (an xs:integer 3 is an
       xs:decimal): an inline function's declared parameter, relabeled by
       RELABEL-ATOMIC (CONVERT-FN-ITEM) — the REC's own example of the
       rule; 0 is outside the value space;
     - R = xs:token, P = xs:string: the same door; `a  b' (two spaces) is
       no token.
   Measured (internal record of 2026-11-23 S3, internal record of 2026-11-23 S1): with RELABELED-INTEGER answering
   NIL the argument cells still move, and its own argument clauses
   (COERCE-INTEGER-ARG, COERCE-INTEGER-LIST-ARG) decide only XSLT's
   signature-less xs:integer parameters and XPath 1.0 compatibility, which
   EVALUATE-XPATH does not reach. The rule counts as exercised only when
   EVERY door moves between :3.1 and :4.0 (internal record of 2026-11-23, decision of 2026-11-23;
   internal record of 2026-11-23, decision of 2026-11-23): a door that lost the rule turns its own cell
   red and the meet with it. The controls move at no door.

   Needs the ENGINE; skips in the kernel-alone tier."
  (let ((ev (find-package "CL-XML-VOCABULARIES/EVAL")))
    (unless ev (incf *skips*) (return-from check-relabeling nil))
    (let ((evaluate (find-symbol "EVALUATE-XPATH" ev)))
      (unless evaluate (incf *skips*) (return-from check-relabeling nil))
      (flet ((ans (expr version)
               (handler-case (princ-to-string (funcall evaluate expr :language-version version))
                 (error () "ERROR"))))
        (let ((cells '(("array:get([10, 20, 30], 2.0)" "ERROR" "20"
                        "RELABEL-ATOMIC: a whole decimal xs:integer argument" t)
                       ("codepoints-to-string((72.0, 105))" "ERROR" "Hi"
                        "RELABEL-ATOMIC: a whole decimal in an xs:integer* argument" t)
                       ("count(1.0 to 3)" "ERROR" "3"
                        "ATOMIZE-FOR-RANGE: a whole decimal operand of `to'" t)
                       ("string((function($p as xs:positiveInteger) { $p })(3))" "ERROR" "3"
                        "RELABEL-ATOMIC: an xs:integer as an xs:positiveInteger parameter" t)
                       ("string((function($t as xs:token) { $t })('a b'))" "ERROR" "a b"
                        "RELABEL-ATOMIC: an xs:string as an xs:token parameter" t)
                       ("array:get([10, 20, 30], 2.5)" "ERROR" "ERROR"
                        "CONTROL a decimal that is not whole is not relabeled" nil)
                       ("codepoints-to-string(72e0)" "ERROR" "ERROR"
                        "CONTROL an xs:double is no xs:decimal" nil)
                       ("count(1e0 to 3)" "ERROR" "ERROR"
                        "CONTROL an xs:double operand of `to' is not relabeled" nil)
                       ("string((function($p as xs:positiveInteger) { $p })(0))" "ERROR" "ERROR"
                        "CONTROL 0 is outside xs:positiveInteger's value space" nil)
                       ("string((function($t as xs:token) { $t })('a  b'))" "ERROR" "ERROR"
                        "CONTROL two spaces are outside xs:token's value space" nil)))
              (moved 0))
          ;; (EXPR 3.1-ANSWER 4.0-ANSWER LABEL DOOR-P)
          (dolist (cell cells)
            (destructuring-bind (expr want-31 want-40 label door-p) cell
              (let ((got-31 (ans expr :3.1))
                    (got-40 (ans expr :4.0)))
                (expect got-31 want-31 (format nil "3.1: ~A" label))
                (expect got-40 want-40 (format nil "4.0: ~A" label))
                (when (and door-p (not (equal got-31 got-40)))
                  (incf moved)))))
          (when (= moved (count-if #'fifth cells))
            (exercised "spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”: relabeling")))))))

(defun check-host-doors ()
  "TIER 5 — the OPT-IN, at each host door, and the control that says
   what the opt-in is NOT.

   Tiers 3 and 4 bind CK:*LANGUAGE-VERSION* directly, which tests the
   rule and says nothing about whether a caller can reach it. A rule
   with no door is a rule nobody can use; a door that binds the special
   but never unbinds it is worse, because it changes the answers of
   every LATER evaluation in the image. Both are cells here.

   THE STYLESHEET'S VERSION. Until 2026-10-14 the control here was that
   `version=\"4.0\"' on an xsl:stylesheet element did NOT select the 4.0
   rules (it meant forwards compatible mode, XSLT 3.0 §3.10 Forwards Compatible Processing, and
   honouring it would have promised a 4.0 this engine did not have).
   David decided that day: `we'll honour the version number in the
   stylesheet'. A version 4.0 stylesheet now selects 4.0 at both XSLT
   doors, a version 3.0 one keeps 3.1 unless the caller asks, and the
   binding is still restored after. See CK:LANGUAGE-VERSION-FOR, whose
   DECLARED argument now decides, and XSLT::STYLESHEET-LANGUAGE-VERSION,
   which reads the stylesheet through XSLT-40-COMPILE-P. Since decision
   1078 (internal record of 2026-12-01) that is so at the 4.0 processor level; at the 3.0
   level a version 4.0 stylesheet is forwards compatible and keeps 3.1.

   Needs the ENGINE; skips in the kernel-alone tier."
  (let ((ev (find-package "CL-XML-VOCABULARIES/EVAL"))
        (xs (find-package "CL-XML-VOCABULARIES/XSLT"))
        (dm (find-package "CL-XML-VOCABULARIES/DOM")))
    (unless (and ev xs dm) (incf *skips*) (return-from check-host-doors nil))
    (let ((evaluate    (find-symbol "EVALUATE-XPATH" ev))
          (make-env    (find-symbol "MAKE-ENVIRONMENT" ev))
          (to-string   (find-symbol "TRANSFORM-TO-STRING" xs))
          (compile-ss  (find-symbol "COMPILE-STYLESHEET" xs))
          (prepared    (find-symbol "TRANSFORM-PREPARED" xs))
          (serialize   (find-symbol "SERIALIZE-RESULT" xs))
          (output-spec (find-symbol "XSLT-STYLESHEET-OUTPUT-SPEC" xs))
          (parse-xml   (find-symbol "PARSE-XML" dm))
          ;; The one expression used at every door: a decimal against a
          ;; double, TRUE under 3.1 and FALSE under 4.0 (
          ;; spec:xpath-40#id-value-comparisons “Value Comparisons”). One expression across three hosts is deliberate —
          ;; a door that answered differently from its siblings would be
          ;; a door with a rule of its own, which is the thing a shared
          ;; kernel exists to make impossible.
          (expr "3.1 = 3.1e0"))
      (unless (and evaluate make-env to-string compile-ss prepared
                   serialize output-spec parse-xml)
        (incf *skips*) (return-from check-host-doors nil))
      (labels ((at-40 (thunk)
                 ;; the processor's XSLT level switched to 4.0 (internal record of 2026-12-01)
                 (progv (list (find-symbol "*XSLT-PROCESSOR-VERSION*" ev)) (list :4.0)
                   (funcall thunk)))
               (verdict (s)
                 (cond ((search ">true<" s) "TRUE")
                       ((search ">false<" s) "FALSE")
                       (t s)))
               (sheet (version)
                 (format nil "<xsl:stylesheet ~
                              xmlns:xsl='http://www.w3.org/1999/XSL/Transform' ~
                              version='~a'><xsl:template match='/'>~
                              <r><xsl:value-of select=\"~a\"/></r>~
                              </xsl:template></xsl:stylesheet>"
                         version expr))
               (xp (&rest keys)
                 (handler-case
                     (princ-to-string
                      (apply evaluate expr :environment (funcall make-env) keys))
                   (error (c) (format nil "ERROR: ~a" c))))
               (xf (version &rest keys)
                 (verdict
                  (handler-case
                      (apply to-string
                             (funcall parse-xml
                                      (coerce (sheet version)
                                              '(simple-array character (*))))
                             (funcall parse-xml
                                      (coerce "<d/>" '(simple-array character (*))))
                             keys)
                    (error (c) (format nil "ERROR: ~a" c))))))

        ;; --- XPath door ------------------------------------------------
        (expect (xp) "TRUE"                        "XPath door: default is 3.1")
        (expect (xp :language-version :3.1) "TRUE" "XPath door: :3.1 asked for explicitly")
        (expect (xp :language-version :4.0) "FALSE" "XPath door: :4.0 opts in")

        ;; --- THE BINDING IS RESTORED (the leak control) ----------------
        ;; A door that SETQ'd instead of binding would pass every cell
        ;; above and turn the whole image 4.0 from the first call.
        (expect ck:*language-version* :3.1
                "XPath door: the global is as it was, after a :4.0 call")

        ;; --- XSLT door, both entry points ------------------------------
        (expect (xf "3.0") "TRUE"                        "XSLT door: default is 3.1")
        (expect (xf "3.0" :language-version :4.0) "FALSE" "XSLT door: :4.0 opts in")

        ;; THE STYLESHEET'S VERSION SELECTS THE GENERATION (David,
        ;; 2026-10-14: `we'll honour the version number in the stylesheet';
        ;; until then this cell was the control that it did NOT). A 3.0
        ;; stylesheet keeps 3.1 — the cell above — and a 4.0 one asked for
        ;; :3.1 still runs 4.0: the declaration selects, nothing deselects.
        ;; …AT THE 4.0 PROCESSOR LEVEL (decision of 2026-11-29, internal record of 2026-12-01): at the
        ;; 3.0 level, the default, this is an XSLT 3.0 processor, and a
        ;; version 4.0 stylesheet is processed forwards compatibly (XSLT
        ;; 3.0 §3.10 Forwards Compatible Processing), in XPath 3.1
        (expect (at-40 (lambda () (xf "4.0"))) "FALSE"
                "XSLT: version='4.0' on the stylesheet selects 4.0 (the 4.0 level)")
        (expect (at-40 (lambda () (xf "4.0" :language-version :3.1))) "FALSE"
                "XSLT: version='4.0' selects 4.0 whatever the caller asked (the 4.0 level)")
        (expect (xf "4.0") "TRUE"
                "XSLT: version='4.0' at the 3.0 level is forwards compatible, 3.1 (decision of 2026-11-29)")
        (expect ck:*language-version* :3.1
                "XSLT door: the global is as it was, after a version='4.0' transform")

        ;; TRANSFORM-PREPARED is the second XSLT door, reached by callers
        ;; who compiled ahead of time; it binds the generation itself
        ;; rather than inheriting one from TRANSFORM, which it never calls.
        (flet ((pre (version &rest keys)
                 (verdict
                  (handler-case
                      (let ((compiled (funcall compile-ss
                                               (funcall parse-xml
                                                 (coerce (sheet version)
                                                   '(simple-array character (*)))))))
                        (multiple-value-bind (result c)
                            (apply prepared compiled
                                   (funcall parse-xml
                                     (coerce "<d/>" '(simple-array character (*))))
                                   keys)
                          (funcall serialize result (funcall output-spec c) c)))
                    (error (c) (format nil "ERROR: ~a" c))))))
          (expect (pre "3.0") "TRUE" "TRANSFORM-PREPARED: default is 3.1")
          (expect (pre "3.0" :language-version :4.0) "FALSE"
                  "TRANSFORM-PREPARED: :4.0 opts in")
          (expect (at-40 (lambda () (pre "4.0"))) "FALSE"
                  "TRANSFORM-PREPARED: version='4.0' on the stylesheet selects 4.0 (the 4.0 level)")
          (expect (pre "4.0") "TRUE"
                  "TRANSFORM-PREPARED: version='4.0' at the 3.0 level is forwards compatible, 3.1 (decision of 2026-11-29)"))

        ;; --- XQuery door ------------------------------------------------
        ;; The third host of the same kernel. It skips separately: the
        ;; XQuery system is not part of the engine the other tiers need,
        ;; and a tier that vanished wholesale because ONE host was absent
        ;; would take the other two doors' cells with it.
        (let* ((xq (find-package "CL-XML-VOCABULARIES/XQUERY"))
               (evalq (and xq (find-symbol "EVALUATE-XQUERY" xq))))
          (if (and evalq (fboundp evalq))
              (flet ((q (&rest keys)
                       (handler-case (princ-to-string (apply evalq expr keys))
                         (error (c) (format nil "ERROR: ~a" c)))))
                (expect (q) "TRUE" "XQuery door: default is 3.1")
                (expect (q :language-version :4.0) "FALSE" "XQuery door: :4.0 opts in")
                (expect ck:*language-version* :3.1
                        "XQuery door: the global is as it was, after a :4.0 call"))
              (incf *skips*)))))))

(defun check ()
  "Returns (values PASS REPORT SKIPS)."
  (let ((*failures* '()) (*checks* 0) (*skips* 0) (*refusals* '())
        (*exercised-40-rules* '()))
    (check-laws)
    (check-parity)
    (check-version-switch)
    (check-untyped-atomic-partner)
    (check-relabeling)
    (check-host-doors)
    ;; THE LEDGER MEET, both directions — but only where the evaluator
    ;; is loaded. In the kernel-alone tier the untypedAtomic rule has
    ;; no evaluator to move, so its absence there is a missing TIER,
    ;; not a missing implementation, and reporting it as the latter
    ;; would be a red that means the opposite of what it says.
    ;;
    ;; The condition is the EVALUATOR'S PRESENCE and not (zerop
    ;; *skips*): a skip is also how the XQuery door reports that its
    ;; system is not loaded, and gating on the count would let one
    ;; absent host quietly disable the meet for the rules two present
    ;; ones do exercise — a guard switched off by something unrelated
    ;; to what it guards.
    (when (find-package "CL-XML-VOCABULARIES/EVAL")
      (incf *checks*)
      (let ((declared (mapcar #'car ck:*implemented-40-rules*)))
        ;; Said whether green or red (the gate prints the report only when
        ;; red): the rules the meet saw moving, so a rule added to the list
        ;; is visibly seen (internal record of 2026-11-23, decision of 2026-11-23).
        (format t "~&coercion-kernel: 4.0 rules seen moving, ~d of ~d declared~{~%    ~a~}~%"
                (count-if (lambda (rule) (member rule *exercised-40-rules* :test #'equal)) declared)
                (length declared) (reverse *exercised-40-rules*))
        (let ((unexercised (set-difference declared *exercised-40-rules*
                                           :test #'equal)))
          (when unexercised
            (fail "declared implemented, but no cell shows the answer MOVING: ~s"
                  unexercised)))
        (incf *checks*)
        (let ((undeclared (set-difference *exercised-40-rules* declared
                                          :test #'equal)))
          (when undeclared
            (fail "a cell moves under a rule CK:*IMPLEMENTED-40-RULES* does not declare: ~s"
                  undeclared)))))
    (values (null *failures*)
            (format nil "coercion-kernel: ~d checks, ~d failure~:p~@[, ~d skipped~]~
                         ~{~%    ~a~}"
                    *checks* (length *failures*) (and (plusp *skips*) *skips*)
                    (reverse *failures*))
            *skips*)))

(defun report ()
  (multiple-value-bind (pass report) (check)
    (format t "~&~a~%" report)
    (unless pass (sb-ext:exit :code 1))))

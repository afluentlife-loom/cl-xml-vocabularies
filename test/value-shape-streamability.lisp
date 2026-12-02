;;;; value-shape-streamability.lisp — the oracle for the v0.2 value
;;;; fragment of src/xpath-stream's streamability classifier.
;;;;
;;;; ===================================================================
;;;; WHY THIS FILE EXISTS AT ALL
;;;; ===================================================================
;;;;
;;;; Because the suite that looks like it should cover this CANNOT.
;;;;
;;;; `streamability-conformance` scores the classifier against the W3C
;;;; posture-and-sweep sets — 66,643 striding rows, and the number that
;;;; matters here was MEASURED on 2026-08-26 by bucketing every one of
;;;; them by its parsed IR head:
;;;;
;;;;     SCORED-ROWS 66643
;;;;        46128  PATH guaranteed
;;;;        20515  PATH not-guaranteed
;;;;
;;;; Every row is a path. There is not one value-shaped expression in
;;;; the entire corpus. So the W3C suite cannot confirm this extension
;;;; and cannot refute it: run before and after the v0.2 change it
;;;; returns bit-identical numbers (117 / 20,515 / 46,011 / unsound 0),
;;;; which is a REGRESSION PIN on the path fragment and no evidence
;;;; whatever about value shape.
;;;;
;;;; That cuts both ways, and the second way is the reason for the
;;;; known-bad cells below. An oracle that cannot see a change also
;;;; cannot see a change going WRONG. If the value fragment were
;;;; written to accept everything it was handed, `streamability-
;;;; conformance` would stay green at exactly 20,632 and the ratchet
;;;; would not move a digit. Nothing in the gate would notice. So the
;;;; must-REJECT cells here are not decoration around the must-accept
;;;; ones; they are the only thing standing between "classifies value
;;;; expressions" and "says yes".
;;;;
;;;; ===================================================================
;;;; THE DISTINCTION THIS SUITE EXISTS TO HOLD
;;;; ===================================================================
;;;;
;;;; Two consumers ask different questions of one verdict:
;;;;
;;;;   - the W3C sets ask GUARANTEED-STREAMABLE, which is (not roaming)
;;;;     and (not free-ranging). Consuming passes.
;;;;   - an xsl:accumulator with streamable="yes" asks XSLT 3.0 §18.2,
;;;;     which is MOTIONLESS. Consuming fails.
;;;;
;;;; `string(.)` sits exactly on that line: motionless on a text node,
;;;; consuming on an element, and the expression does not contain the
;;;; fact that decides which. Collapsing the two questions into one
;;;; boolean is how a rule body that must read a whole subtree gets
;;;; accepted as motionless, so the pair of checks asserting
;;;; streamable-but-NOT-motionless is load-bearing.

(in-package #:cl-xml-vocabularies/test)

(defun %vs-query (expr &optional context-kind)
  (handler-case
      (cl-xml-vocabularies/xpath-stream:compile-stream-query
       expr :context-kind context-kind)
    (error () nil)))

(defun %vs-classify (expr &optional context-kind)
  "(list VERDICT POSTURE SWEEP) or (list :reject KIND) — the shape the
   cells below assert against."
  (let ((q (%vs-query expr context-kind)))
    (cond ((null q) (list :error nil))
          ((cl-xml-vocabularies/xpath-stream:query-streamable-p q)
           (list :streamable
                 (cl-xml-vocabularies/xpath-stream:query-posture q)
                 (cl-xml-vocabularies/xpath-stream:query-sweep q)))
          (t (list :reject
                   (cl-xml-vocabularies/xpath-stream:query-reason-kind q))))))

(defun %vs-motionless-p (expr &optional context-kind)
  (let ((q (%vs-query expr context-kind)))
    (and q (cl-xml-vocabularies/xpath-stream:query-motionless-p q))))

;;; The four accumulator-rule bodies of test/scope.xsl, verbatim. These
;;; are the expressions the accumulator-scope-oracle arc measured coming
;;; back :COVERAGE from the v0.1 fragment — the whole reason for v0.2.
(defparameter +scope-xsl-rule-bodies+
  '(("($value, '(')"                                              nil)
    ("$value[position() lt index-of($value, '(')[last()]]"         nil)
    ("($value, concat('?', string(.)))"                            :text)
    ("(for $i in 1 to count($value)-1 return $value[$i], substring($value[last()],2))" nil))
  "(EXPRESSION CONTEXT-KIND). The :text on the third is not a
   convenience — that rule matches a text() node, which is precisely
   what makes its string(.) motionless. Change the match to an element
   and the same expression becomes consuming and inadmissible.")

(defun test-value-shape-accepts ()
  ;; ---- the expressions this extension was built for ----
  (loop for (expr ck) in +scope-xsl-rule-bodies+
        do (check (format nil "value-shape: scope.xsl rule body is motionless — ~a"
                          (subseq expr 0 (min 44 (length expr))))
                  t (%vs-motionless-p expr ck)))

  ;; ---- the primitives, each on its own so a failure names itself ----
  (dolist (expr '("$value" "'lit'" "42" "$a + 1" "$a lt $b" "$a and $b"
                  "($a, $b)" "1 to count($a)-1" "count($value)"
                  "$value[last()]" "$value[position() lt 3]"
                  "concat($a, $b)" "substring($v, 2)" "starts-with($v, '?')"
                  "string-join($s, ',')" "index-of($value, '(')"
                  "if (starts-with($v,'?')) then substring($v,2) else $v"
                  "for $i in $s return $i + 1"
                  "let $x := 1 return $x"
                  "some $x in $s satisfies $x lt 3"
                  "$a instance of xs:string"
                  "reverse($a)" "not($a)" "sum($a)" "local-name(.)"))
    (check (format nil "value-shape: motionless — ~a" expr)
           t (%vs-motionless-p expr))))

(defun test-value-shape-string-boundary ()
  "The interesting boundary, asserted in BOTH directions.

   The second and third cells are the ones that matter: they assert an
   expression is STREAMABLE and NOT MOTIONLESS. A classifier that
   answered one boolean could not make them both pass."
  (check "value-shape: string(.) on a text node is motionless"
         '(:streamable :grounded :motionless) (%vs-classify "string(.)" :text))
  (check "value-shape: string(.) on an element is CONSUMING, not motionless"
         '(:streamable :grounded :consuming) (%vs-classify "string(.)" :element))
  (check "value-shape: string(.) with unknown context defaults to consuming"
         '(:streamable :grounded :consuming) (%vs-classify "string(.)" nil))
  (check "value-shape: consuming is streamable but NOT motionless (the §18.2 line)"
         t (and (cl-xml-vocabularies/xpath-stream:query-streamable-p
                 (%vs-query "string(.)" :element))
                (not (%vs-motionless-p "string(.)" :element))))
  ;; the atomizer must propagate, not be sniffed for at top level only
  (check "value-shape: a consuming atomizer NESTED in a sequence still consumes"
         '(:streamable :grounded :consuming)
         (%vs-classify "($value, concat('?', string(.)))" :element))
  (check "value-shape: ...and the same expression is motionless over text()"
         t (%vs-motionless-p "($value, concat('?', string(.)))" :text)))

(defun test-value-shape-rejects ()
  "The cells that make the accepting cells mean something.

   Split by REASON KIND deliberately. :JUDGMENT is a claim about the
   expression that could be wrong and is checkable against the W3C
   tables; :COVERAGE is this module declaring a limit. A fragment that
   answered :coverage for everything would be narrow but honest; one
   that answered :judgment for everything would be lying."
  ;; roaming functions — a claim ABOUT THE EXPRESSION
  (dolist (expr '("root()" "id('x')" "key('k','v')" "doc('u')"
                  "collection()" "generate-id()"))
    (check (format nil "value-shape: rejected as JUDGMENT — ~a" expr)
           '(:reject :judgment) (%vs-classify expr)))
  ;; upward motion
  (check "value-shape: `..` climbs and is rejected as judgment"
         '(:reject :judgment) (%vs-classify ".."))
  ;; declared module limits — a claim about THIS MODULE
  (dolist (expr '("unknown-fn($a)" "fn:no-such-function(1)"))
    (check (format nil "value-shape: rejected as COVERAGE — ~a" expr)
           '(:reject :coverage) (%vs-classify expr)))
  (check "value-shape: a nested path inside a value expression is coverage-rejected"
         '(:reject :coverage) (%vs-classify "($value, a/b/c)"))
  ;; DEFAULT-DENY, stated as a cell: an unrecognized head must not be
  ;; waved through. If this ever goes green by accepting, the fragment
  ;; has stopped being a whitelist.
  (check "value-shape: an unknown function is NOT accepted"
         nil (%vs-motionless-p "totally-made-up-function($a, $b)")))

(defun test-value-shape-atomization ()
  "The review's catch (2026-08-26, Fable): atomization was priced at
   string(.) and NOWHERE ELSE.

   The build's fragment put every value-reading function in one
   motionless table and ignored argument POSTURE outside string/data
   -- so concat(., 'x'), sum(.), normalize-space() and `. lt 3` on an
   ELEMENT all claimed motionless while reading the element's whole
   string value. The build's own known-bads never put a node into a
   whitelisted function's argument, which is why 53/0 never saw it.

   Three rules, each asserted in both directions:
   - a value-reading function ATOMIZES a node argument (costs what
     string(.) costs);
   - a ZERO-ARG implicit-context form (normalize-space()) is the same
     read with the argument unwritten;
   - arithmetic and comparison operators atomize node operands.
   And the structural controls -- count/local-name/boolean -- must
   STAY motionless, or the repair has over-corrected into narrowness."
  ;; value-reading functions atomize node arguments
  (dolist (expr '("concat(., 'x')" "starts-with(., 'x')" "sum(.)"
                  "substring(., 2)" "number(.)"))
    (check (format nil "atomize: ~a on an ELEMENT is consuming, not motionless" expr)
           '(:streamable :grounded :consuming) (%vs-classify expr :element))
    (check (format nil "atomize: ~a on a TEXT node is motionless" expr)
           t (%vs-motionless-p expr :text)))
  ;; zero-arg implicit-context-value forms
  (dolist (expr '("normalize-space()" "string-length()" "number()"))
    (check (format nil "atomize: zero-arg ~a is an implicit context-value read" expr)
           '(:streamable :grounded :consuming) (%vs-classify expr :element)))
  ;; operators atomize node operands
  (check "atomize: `. lt 3` on an element is consuming"
         '(:streamable :grounded :consuming) (%vs-classify ". lt 3" :element))
  (check "atomize: `. = 'x'` on an element is consuming"
         '(:streamable :grounded :consuming) (%vs-classify ". = 'x'" :element))
  (check "atomize: `. lt 3` over text() is motionless"
         t (%vs-motionless-p ". lt 3" :text))
  ;; structural controls: the repair must not have taken these with it
  (dolist (expr '("count(.)" "local-name(.)" "boolean(.)" "exists(.)"))
    (check (format nil "structural: ~a on an element STAYS motionless (no value read)" expr)
           t (%vs-motionless-p expr :element)))
  (check "structural: `$a and $b` stays motionless (EBV, not atomization)"
         t (%vs-motionless-p "$a and $b" :element)))

(defun test-value-shape-path-unchanged ()
  "Regression pins on the path fragment.

   The value branch is only reached when the IR is not (:path ...), so
   these should be untouched — but 'should be' is the claim, and 46,011
   rows of ratchet depend on it holding."
  (check "value-shape: a downward path is still streamable"
         '(:streamable :striding :consuming) (%vs-classify "child::a/child::b"))
  (check "value-shape: a descendant path is still streamable"
         t (cl-xml-vocabularies/xpath-stream:query-streamable-p
            (%vs-query "child::a/descendant::b")))
  (check "value-shape: a reverse axis is still rejected"
         nil (cl-xml-vocabularies/xpath-stream:query-streamable-p
              (%vs-query "ancestor::x")))
  (check "value-shape: a path is NOT motionless however streamable it is"
         nil (%vs-motionless-p "child::a/child::b")))

(defun test-value-shape-not-executable ()
  "A value-shaped query is classified, not runnable.

   Its step vector is legitimately empty. Run as a path it would match
   nothing and return an empty selection — a wrong answer shaped
   exactly like a right one, which is the failure mode this codebase
   keeps meeting. So the refusal is asserted, not assumed."
  (let ((q (%vs-query "$value")))
    (check "value-shape: the query is marked :value shape"
           :value (cl-xml-vocabularies/xpath-stream:query-shape q))
    (check "value-shape: a path query is marked :path shape"
           :path (cl-xml-vocabularies/xpath-stream:query-shape
                  (%vs-query "child::a/child::b")))
    (check "value-shape: RUN-STREAM-QUERY REFUSES a value-shaped query"
           t (handler-case
                 (progn (cl-xml-vocabularies/xpath-stream:run-stream-query
                         q (list (cl-xml-vocabularies/xpath-stream:start-event "a")
                                 (cl-xml-vocabularies/xpath-stream:end-event "a")))
                        nil)
               (error () t)))))

(defun test-value-shape-explain ()
  "explain-query must give the §18.2 answer for value shape, not a
   path account. Before the review it printed `state bound: depth x 0
   steps` — a description of an automaton that does not exist."
  (let ((motionless (cl-xml-vocabularies/xpath-stream:explain-query
                     (%vs-query "($value, '(')" nil)))
        (consuming (cl-xml-vocabularies/xpath-stream:explain-query
                    (%vs-query "string(.)" :element))))
    (check "explain: a value query is explained as value shape, not steps"
           t (and (search "shape: value" motionless)
                  (not (search "state bound" motionless))))
    (check "explain: a motionless value query says MOTIONLESS"
           t (and (search "MOTIONLESS" motionless) t))
    (check "explain: a consuming value query says not motionless"
           t (and (search "not motionless" consuming) t))))

(defun run-value-shape-streamability ()
  "The v0.2 value fragment's oracle. Returns (values PASS FAIL)."
  (let ((*test-count* 0) (*pass-count* 0) (*fail-count* 0))
    (test-value-shape-accepts)
    (test-value-shape-string-boundary)
    (test-value-shape-rejects)
    (test-value-shape-atomization)
    (test-value-shape-path-unchanged)
    (test-value-shape-not-executable)
    (test-value-shape-explain)
    (values *pass-count* *fail-count*)))

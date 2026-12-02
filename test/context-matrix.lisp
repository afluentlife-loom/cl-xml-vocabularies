;;;; context-matrix.lisp — Phase 3 of the xquery-environment-layer arc:
;;;; the probe matrix, and the engine-vs-accessor agreement check.
;;;;
;;;; ===================================================================
;;;; THE PERMISSIVE DIRECTION IS DESIGNED FIRST. THAT IS THE POINT.
;;;; ===================================================================
;;;;
;;;; Phases 2 and 2b each shipped a differential over the 29,046-file
;;;; XQueryX corpus: "every variable reference must resolve" (97.80%),
;;;; "every prefixed name must be in scope" (99.73%). Both numbers read
;;;; as quality scores. Neither is.
;;;;
;;;; Both oracles detect UNDER-resolution only. An accessor that
;;;; resolves too MUCH — a scope leaking sideways, an exclusion whose
;;;; binding-expr is misspelled so a variable stays visible inside its
;;;; own initialiser — produces FEWER unresolved references. The rate
;;;; goes UP. The oracle reports an improvement.
;;;;
;;;;   THE DIRECTION AN ORACLE CANNOT SEE IS THE DIRECTION IN WHICH A
;;;;   DEFECT IS REWARDED.
;;;;
;;;; That is not hypothetical here. Three of five binding-expr
;;;; spellings had no known-bad cell — including letExpr, the most
;;;; common at 2,885 corpus occurrences — and a typo in any of them
;;;; would have RAISED both rates. %ELEMENT-CONSTRUCTOR-NAMESPACES
;;;; looked under the wrong parent and returned nothing for 719
;;;; occurrences, surviving a build, a falsification round and a full
;;;; adversarial review.
;;;;
;;;; So this file is ordered deliberately: +CONTEXT-PERMISSIVE-CELLS+
;;;; comes FIRST, before the value cells, before the agreement check.
;;;; Each is a case the engine must REFUSE. See
;;;; memory feedback_one_sided_oracle.
;;;;
;;;; ===================================================================
;;;; AND THE STRONGER MOVE: INVERT THE ASYMMETRY USING THE ENGINE
;;;; ===================================================================
;;;;
;;;; A hand-written cell only covers the leak someone thought of. But
;;;; a SECOND implementation of the same judgment exists — the engine
;;;; itself resolves variables and prefixes while evaluating. So:
;;;;
;;;;   the engine raising XPST0008 where the accessor predicted FULL
;;;;   resolution IS a permissive leak, mechanically.
;;;;
;;;; That check (TEST-CONTEXT-ENGINE-AGREEMENT) is the detector the
;;;; corpus differential can never be. QUALIFIED, by measured
;;;; attribution rather than by hope: it is mechanical only for leaks
;;;; on names bound NOWHERE in their tree. A SCOPE-BOUNDARY leak — a
;;;; name bound somewhere but not here — lives in files its selector
;;;; structurally excludes, and under the exclusion-removed mutation
;;;; the agreement check contributed ZERO failures (the hand cells
;;;; contributed 2). The pinned manifest below
;;;; (+CONTEXT-KNOWN-REFUSAL-MANIFEST+) is what covers that class: 39
;;;; corpus files the engine refuses whose names are all
;;;; bound-somewhere, examined unconditionally, silenceable by no
;;;; accessor mutation because a file list has no code path through
;;;; the component under test.
;;;;
;;;; ===================================================================
;;;; A DIVERGENCE DECLARED UP FRONT, NOT DISCOVERED LATER
;;;; ===================================================================
;;;;
;;;; Phase 0 measured that XPST0008 is raised from EVAL-XPATH-IR — at
;;;; evaluation time, in the evaluator — and that this engine has NO
;;;; static analysis phase for XQuery. Per §2.1.1 an unbound variable
;;;; is a STATIC error, so `if (true()) then 1 else $undeclared' must
;;;; raise before evaluation and in this engine cannot.
;;;;
;;;; Consequences, stated before any cell can be surprised by them:
;;;;   - Every permissive cell below puts the offending construct on
;;;;     the EVALUATED path. A cell relying on static detection would
;;;;     fail for a reason that has nothing to do with the accessor.
;;;;   - The agreement check is therefore ONE-DIRECTIONAL BY DESIGN:
;;;;     engine-raises + accessor-resolved is a real defect; engine-
;;;;     silent + accessor-unresolved is NOT, because the path may
;;;;     simply not have been evaluated.
;;;;   - +CONTEXT-STATIC-DETECTION-GAP+ pins the divergence itself, so
;;;;     that if the engine ever grows a static pass, this file fails
;;;;     and says so rather than silently continuing to test less.

(in-package #:cl-xml-vocabularies/test)

(defun %matrix-module (body)
  "An XQueryX main module document whose content is BODY."
  (nav:scaffold-parse
   (format nil "<?xml version='1.0'?>
<xqx:module xmlns:xqx='http://www.w3.org/2005/XQueryX'>
  <xqx:mainModule>~A</xqx:mainModule></xqx:module>" body)))

(defun %matrix-eval (body)
  "Translate and evaluate BODY. Returns (values RESULT CODE), CODE
   being the spec error code keyword when the engine refused.

   The query's own prolog namespaces are installed into the
   environment, mirroring what the QT3 driver does — otherwise every
   cell using a prefix it declared itself would raise XPST0081 and the
   matrix would measure the harness."
  (handler-case
      (let* ((root (nav:document-element (%matrix-module body))))
        (multiple-value-bind (form ns) (xqx::translate root)
          (values (xq:eval-s-xquery
                   form
                   :environment (xeval:make-environment :namespace-bindings ns))
                  nil)))
    (xeval:xpath-evaluation-error (e) (values nil (xeval:xpath-error-code e)))
    (error (e) (values nil (list :non-spec-error (type-of e))))))

;;; ===================================================================
;;; 1. THE PERMISSIVE CELLS — written FIRST, before anything that
;;;    could make them look unnecessary.
;;; ===================================================================

(defparameter +context-permissive-cells+
  (list
   ;; --- in-scope variables: the exclusion rules -------------------
   (list "a bare undeclared variable" :xpst0008
         "<xqx:queryBody><xqx:varRef><xqx:name>nope</xqx:name></xqx:varRef></xqx:queryBody>")

   (list "`let $x := $x` — the initialiser must not see its own binding"
         :xpst0008
         "<xqx:queryBody><xqx:flworExpr>
            <xqx:letClause><xqx:letClauseItem>
              <xqx:typedVariableBinding><xqx:varName>x</xqx:varName></xqx:typedVariableBinding>
              <xqx:letExpr><xqx:varRef><xqx:name>x</xqx:name></xqx:varRef></xqx:letExpr>
            </xqx:letClauseItem></xqx:letClause>
            <xqx:returnClause><xqx:varRef><xqx:name>x</xqx:name></xqx:varRef></xqx:returnClause>
          </xqx:flworExpr></xqx:queryBody>")

   (list "`for $x in $x` — same rule, the forExpr spelling" :xpst0008
         "<xqx:queryBody><xqx:flworExpr>
            <xqx:forClause><xqx:forClauseItem>
              <xqx:typedVariableBinding><xqx:varName>x</xqx:varName></xqx:typedVariableBinding>
              <xqx:forExpr><xqx:varRef><xqx:name>x</xqx:name></xqx:varRef></xqx:forExpr>
            </xqx:forClauseItem></xqx:forClause>
            <xqx:returnClause><xqx:varRef><xqx:name>x</xqx:name></xqx:varRef></xqx:returnClause>
          </xqx:flworExpr></xqx:queryBody>")

   ;; --- scope boundaries -------------------------------------------
   (list "a FLWOR variable does not leak to a following sibling" :xpst0008
         "<xqx:queryBody><xqx:sequenceExpr>
            <xqx:flworExpr>
              <xqx:letClause><xqx:letClauseItem>
                <xqx:typedVariableBinding><xqx:varName>q</xqx:varName></xqx:typedVariableBinding>
                <xqx:letExpr><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:letExpr>
              </xqx:letClauseItem></xqx:letClause>
              <xqx:returnClause><xqx:varRef><xqx:name>q</xqx:name></xqx:varRef></xqx:returnClause>
            </xqx:flworExpr>
            <xqx:varRef><xqx:name>q</xqx:name></xqx:varRef>
          </xqx:sequenceExpr></xqx:queryBody>")

   ;; --- statically known namespaces --------------------------------
   (list "an undeclared prefix on a function name" :xpst0081
         "<xqx:queryBody><xqx:functionCallExpr>
            <xqx:functionName xqx:prefix='nosuch'>f</xqx:functionName>
            <xqx:arguments/>
          </xqx:functionCallExpr></xqx:queryBody>")

   (list "a constructor's xmlns does not reach its following sibling"
         :xpst0081
         "<xqx:queryBody><xqx:sequenceExpr>
            <xqx:elementConstructor>
              <xqx:tagName>e</xqx:tagName>
              <xqx:attributeList><xqx:namespaceDeclaration>
                <xqx:prefix>c</xqx:prefix>
                <xqx:uri>http://example.com/c</xqx:uri>
              </xqx:namespaceDeclaration></xqx:attributeList>
            </xqx:elementConstructor>
            <xqx:functionCallExpr>
              <xqx:functionName xqx:prefix='c'>f</xqx:functionName>
              <xqx:arguments/>
            </xqx:functionCallExpr>
          </xqx:sequenceExpr></xqx:queryBody>"))
  "Cases the engine MUST REFUSE, and the reason this file opens with
   them rather than closing with them.

   Every entry is (LABEL EXPECTED-CODE XQUERYX-BODY). Each pins a
   direction the corpus differentials are structurally blind to: an
   accessor that leaked in any of these ways would score BETTER on
   both, because there would be fewer unresolved references to count.

   Each offending construct sits on the EVALUATED path deliberately —
   see the static-detection divergence in the file header.")

;;; ===================================================================
;;; 2. THE VALUE CELLS — the must-succeed direction.
;;; ===================================================================

(defparameter +context-value-cells+
  (list
   (list "`let $a := 41 return $a`" 41
         "<xqx:queryBody><xqx:flworExpr>
            <xqx:letClause><xqx:letClauseItem>
              <xqx:typedVariableBinding><xqx:varName>a</xqx:varName></xqx:typedVariableBinding>
              <xqx:letExpr><xqx:integerConstantExpr><xqx:value>41</xqx:value></xqx:integerConstantExpr></xqx:letExpr>
            </xqx:letClauseItem></xqx:letClause>
            <xqx:returnClause><xqx:varRef><xqx:name>a</xqx:name></xqx:varRef></xqx:returnClause>
          </xqx:flworExpr></xqx:queryBody>")

   (list "a later let sees an earlier one" 7
         "<xqx:queryBody><xqx:flworExpr>
            <xqx:letClause>
              <xqx:letClauseItem>
                <xqx:typedVariableBinding><xqx:varName>a</xqx:varName></xqx:typedVariableBinding>
                <xqx:letExpr><xqx:integerConstantExpr><xqx:value>7</xqx:value></xqx:integerConstantExpr></xqx:letExpr>
              </xqx:letClauseItem>
              <xqx:letClauseItem>
                <xqx:typedVariableBinding><xqx:varName>b</xqx:varName></xqx:typedVariableBinding>
                <xqx:letExpr><xqx:varRef><xqx:name>a</xqx:name></xqx:varRef></xqx:letExpr>
              </xqx:letClauseItem>
            </xqx:letClause>
            <xqx:returnClause><xqx:varRef><xqx:name>b</xqx:name></xqx:varRef></xqx:returnClause>
          </xqx:flworExpr></xqx:queryBody>"))
  "(LABEL EXPECTED-VALUE XQUERYX-BODY). The must-succeed half.

   Deliberately small. Value cells are the direction BOTH corpus
   differentials already cover densely — 29,027 files of them — so
   adding more here buys little. The permissive cells above are the
   ones no other instrument in this arc can supply.")

(defun %first-atom (result)
  "The single atomic value of a result sequence, unwrapped."
  (let ((v (if (listp result) (first result) result)))
    (if (and v (not (numberp v)) (not (stringp v)))
        (ignore-errors (xt:unwrap v))
        v)))

(defun %accessor-refuses-p (body)
  "Does the ACCESSOR also decline to resolve everything in BODY?

   Separate from the engine's answer on purpose. The first version of
   these cells asserted only the engine's error code — which made them
   valid ENGINE tests that pinned the accessor NOT AT ALL: deleting the
   accessor's binding-expression exclusion left every one of them
   green, because the engine has its own resolution and never consults
   this file. A cell in a matrix about an accessor that cannot fail
   when the accessor breaks is decoration.

   Falsification is what surfaced it: `binding-expression exclusion
   removed' came back NOT FALSIFIED.

   NOTE FOR THE NEXT CELL AUTHOR: this ORs the variable and prefix
   oracles, so a cell containing BOTH a doomed variable and a doomed
   prefix would pass while one of the two leaked. The current six are
   unambiguous — cells 1-4 contain no prefixed names, 5-6 no
   variables — and a new cell must keep that separation or assert the
   specific kind instead."
  (let ((root (nav:document-element (%matrix-module body))))
    (or (xqx::unresolved-variable-references root)
        (xqx::unresolved-prefix-references root))))

(defun test-context-permissive-cells ()
  (format t "~%--- Context matrix: PERMISSIVE cells (must refuse) ---~%")
  (dolist (cell +context-permissive-cells+)
    (destructuring-bind (label expected body) cell
      (multiple-value-bind (result code) (%matrix-eval body)
        (declare (ignore result))
        (check (format nil "matrix/refuse[engine]: ~A" label) expected code))
      ;; BOTH implementations must refuse. The engine half alone is
      ;; blind to the accessor; the accessor half alone is blind to
      ;; the engine.
      (check (format nil "matrix/refuse[accessor]: ~A" label)
             t (and (%accessor-refuses-p body) t)))))

(defun test-context-value-cells ()
  (format t "~%--- Context matrix: VALUE cells (must succeed) ---~%")
  (dolist (cell +context-value-cells+)
    (destructuring-bind (label expected body) cell
      (multiple-value-bind (result code) (%matrix-eval body)
        (if code
            (check (format nil "matrix/value: ~A" label) expected (list :raised code))
            (check (format nil "matrix/value: ~A" label)
                   expected (%first-atom result)))))))

;;; ===================================================================
;;; 3. THE DECLARED DIVERGENCE
;;; ===================================================================

(defparameter +context-static-detection-gap+
  "<xqx:queryBody><xqx:ifThenElseExpr>
     <xqx:ifClause>
       <xqx:functionCallExpr><xqx:functionName xqx:prefix='fn'>true</xqx:functionName>
         <xqx:arguments/></xqx:functionCallExpr>
     </xqx:ifClause>
     <xqx:thenClause><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:thenClause>
     <xqx:elseClause><xqx:varRef><xqx:name>neverEvaluated</xqx:name></xqx:varRef></xqx:elseClause>
   </xqx:ifThenElseExpr></xqx:queryBody>"
  "`if (true()) then 1 else $neverEvaluated`.

   §2.1.1 makes an unbound variable a STATIC error, so a conformant
   processor refuses this query without evaluating it.

   Pinned as a DIVERGENCE until 2026-10-09: the engine raised XPST0008
   only from EVAL-XPATH-IR and so returned 1, and the cell asserted that
   so that the day a static analysis pass appeared this file would fail
   and name the reason. Q1 (XPath 3.1 §2.2.3.1, the static analysis
   phase) is that day: the query is refused, XPST0008, before the
   branch is taken. The cell now pins the CONFORMANT answer.")

(defun test-context-static-detection-divergence ()
  (format t "~%--- Context matrix: the declared static/dynamic divergence ---~%")
  (multiple-value-bind (result code) (%matrix-eval +context-static-detection-gap+)
    (check "matrix/static: unbound var on an UNEVALUATED branch is XPST0008 (the static analysis phase)"
           '(nil :xpst0008)
           (list (%first-atom result) code))))

;;; ===================================================================
;;; 4. THE AGREEMENT CHECK — the engine as the detector the corpus
;;;    differential can never be.
;;; ===================================================================

(defun %matrix-refusal-candidate-p (root)
  "Is ROOT a file where the engine plausibly refuses a variable?

   INDEPENDENT OF THE ACCESSOR, deliberately and at the second attempt.
   A file qualifies when it contains a varRef whose name is bound
   NOWHERE in its tree — a purely structural question (does any
   varName / variableBinding / window-var / param anywhere carry this
   name?) that says nothing about SCOPE and so cannot be silenced by
   mutating the scope logic under test.

   The first version asked the accessor (`did you predict an
   unresolved reference?') with a fallback to `does the tree contain
   any varRef at all'. Both were wrong in the same direction: the
   fallback matched nearly every file, so the population became an
   arbitrary prefix again and the control reported 0 refusals
   confirmed out of 300. A selector that routes through the component
   under test, or that selects almost everything, is not a selector.
   (An earlier revision of THIS version kept an `unresolved' parameter
   whose docstring promised a fast path while the body ignored it — a
   claim and a (declare (ignore …)) three lines apart.)

   TWO DECLARED LIMITS, neither guessed:
   - This test cannot see SCOPE, so a file whose every unresolved name
     is bound somewhere fails it — which is exactly the scope-boundary
     refusal population. Those 39 files are covered by
     +CONTEXT-KNOWN-REFUSAL-MANIFEST+ below, not by this selector.
   - countClause spells its BINDING as a varRef, so `count $c' files
     read as candidates (the binding looks like an unbound reference).
     Benign: the engine evaluates them fine, they just spend sample
     slots. The list here is a spelling census like every other in
     this arc, and it will rot the same way if the vocabulary grows —
     the manifest and the cells are the checks that do not."
  (let ((bound '()) (refs '()))
    (labels ((scan (n)
               (let ((name (xqx::elt-name n)))
                 (cond ((member name '("varName" "variableBinding"
                                       "positionalVariableBinding"
                                       "currentItem" "previousItem" "nextItem")
                                :test #'string=)
                        (push (xqx::txt n) bound))
                       ((string= name "varRef")
                        (let ((nm (xqx::el n "name")))
                          (when nm (push (xqx::txt nm) refs))))))
               (mapc #'scan (xqx::els n))))
      (scan root))
    (and refs
         (some (lambda (r) (not (member r bound :test #'string=))) refs))))

(defparameter +context-known-refusal-manifest+
  '("misc/misc-HigherOrderFunctions/inline-function-10.xml"
    "misc/misc-HigherOrderFunctions/inline-function-12.xml"
    "prod/prod-ForClause/ForExpr002.xml"
    "prod/prod-ForClause/ForExpr009.xml"
    "prod/prod-ForClause/K-ForExprWithout-36.xml"
    "prod/prod-ForClause/K-ForExprWithout-37.xml"
    "prod/prod-ForClause/K-ForExprWithout-38.xml"
    "prod/prod-ForClause/K-ForExprWithout-39.xml"
    "prod/prod-ForClause/K-ForExprWithout-40.xml"
    "prod/prod-ForClause/K-ForExprWithout-41.xml"
    "prod/prod-ForClause/K-ForExprWithout-42.xml"
    "prod/prod-ForClause/K-ForExprWithout-43.xml"
    "prod/prod-ForClause/K-ForExprWithout-44.xml"
    "prod/prod-ForClause/K-ForExprWithout-45.xml"
    "prod/prod-FunctionDecl/K-FunctionProlog-36.xml"
    "prod/prod-FunctionDecl/K-FunctionProlog-60.xml"
    "prod/prod-FunctionDecl/K-FunctionProlog-61.xml"
    "prod/prod-LetClause/K-LetExprWithout-1.xml"
    "prod/prod-PositionalVar/K-ForExprPositionalVar-1.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-62.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-63.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-64.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-65.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-66.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-67.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-68.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-69.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-70.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-71.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-72.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-73.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-76.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-77.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-78.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-79.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-80.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-81.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-82.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-83.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-84.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-85.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-86.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-87.xml"
    "prod/prod-QuantifiedExpr/K-QuantExprWithout-88.xml"
    "prod/prod-TypeswitchExpr/K2-sequenceExprTypeswitch-10.xml"
    "prod/prod-TypeswitchExpr/K2-sequenceExprTypeswitch-11.xml"
    "prod/prod-TypeswitchExpr/K2-sequenceExprTypeswitch-4.xml"
    "prod/prod-TypeswitchExpr/K2-sequenceExprTypeswitch-6.xml"
    "prod/prod-TypeswitchExpr/K2-sequenceExprTypeswitch-7.xml"
    "prod/prod-TypeswitchExpr/K2-sequenceExprTypeswitch-9.xml")
  "39 corpus files, relative to test/qt3tests/xqueryx/, where the
   engine raises XPST0008 and every unresolved name is bound
   SOMEWHERE in its tree — the scope-boundary refusal population:
   binding-expression self-references, quantifier source shadows,
   function-prolog and typeswitch scope cases.

   THE MANIFEST EXISTS BECAUSE THE SELECTOR CANNOT SEE THESE FILES.
   %MATRIX-REFUSAL-CANDIDATE-P asks `is any referenced name bound
   nowhere?', which is exactly the wrong question for a scope leak —
   a leak is a name bound SOMEWHERE being visible where it should not
   be. Measured attribution before this manifest existed: under the
   exclusion-removed mutation the hand cells failed 2 and the
   agreement check failed 0. The mechanical detector was blind to the
   very class the arc's permissive-direction rule is about.

   A LITERAL FILE LIST IS THE POINT. It routes through no code under
   test: whatever is done to the accessor, these files get examined,
   the engine still refuses them, and an accessor that claims they
   resolve is reported as leaking. Found by probe on 2026-08-26
   (accessor-unresolved ∩ all-names-bound-somewhere ∩
   engine-XPST0008); if the corpus is re-imported and paths move, the
   existence control below fails loudly rather than the coverage
   silently shrinking.

   RE-DERIVED 2026-08-26 (39 -> 50 files) AFTER THE S2 DIFFERENTIAL
   CAUGHT A LEAK, and the reason it had to be is the insight: this
   manifest was first derived from accessor-unresolved files, so the
   files the accessor was WRONGLY RESOLVING could not be in it -- a
   manifest derived from the component's own answers inherits the
   component's blind spots. The 11 additions are exactly the
   quantifier / inline-function / typeswitch leak files (including two
   typeswitch cases nobody had noticed were leaking). Protocol: any
   time the accessor's PERMISSIVE direction is repaired, re-run the
   derivation probe and extend this list; it can only grow, and a
   shrink means the engine stopped refusing something it used to.")

(defparameter +context-agreement-sample+ 300
  "How many SELECTOR-CHOSEN files the agreement check evaluates.

   The selector is %MATRIX-REFUSAL-CANDIDATE-P — structural, accessor-
   independent. The population choice is the whole correctness of this
   check, and the first version got it wrong by sampling an arbitrary
   corpus prefix instead.

   MEASURED, because the failure was silent: over an arbitrary
   1,200-file prefix the engine raises XPST0008 exactly 15 times, and
   the 600-file prefix the falsification run used contained ZERO. So
   the leak detector had nothing to detect and reported a clean
   `200 files evaluated, 200 agreed, 0 permissive leaks' — a uniform
   answer, which is evidence about the probe
   ([[feedback_uniform_probe_answer_is_harness]]). Restricted to the
   predicted-refusal population, 254 of 300 raise XPST0008. That is a
   detector with teeth.")

(defun test-context-engine-agreement (&key (limit +context-agreement-sample+))
  "Engine vs accessor, asserting on the ONE disagreement direction the
   corpus differentials are blind to.

   TWO POPULATIONS, because measurement showed one is not enough:

   1. SELECTOR-CHOSEN (bound-nowhere references): where gross
      permissiveness is caught — 254 of 300 refuse.
   2. THE PINNED MANIFEST (bound-somewhere refusals): where
      SCOPE-BOUNDARY leaks are caught. The selector structurally
      excludes these, and before the manifest existed the agreement
      check contributed zero failures under a scope-leak mutation.

   A leak, in both populations: the accessor claims FULL resolution
   and the engine raises XPST0008 anyway.

   The converse is NOT asserted, by design: the engine staying silent
   while the accessor reports an unresolved reference means only that
   the path was not evaluated (no static pass — see the header) or
   that a fixture would have supplied the variable."
  (format t "~%--- Context matrix: engine-vs-accessor agreement ---~%")
  (let ((examined 0) (confirmed 0) (leaks '())
        (manifest-found 0) (manifest-confirmed 0)
        (corpus (corpus-cache:corpus-root :qt3tests "xqueryx/")))
    (flet ((examine (p &key from-manifest)
             (handler-case
                 (let* ((root (nav:document-element (nav:scaffold-parse p)))
                        (unresolved (and root (xqx::unresolved-variable-references root))))
                   (when root
                     (multiple-value-bind (form ns) (xqx::translate root)
                       (handler-case
                           (xq:eval-s-xquery
                            form
                            :environment (xeval:make-environment
                                          :namespace-bindings ns))
                         (xeval:xpath-evaluation-error (e)
                           (when (eq (xeval:xpath-error-code e) :xpst0008)
                             (cond ((null unresolved)
                                    (push (file-namestring p) leaks))
                                   (from-manifest (incf manifest-confirmed))
                                   (t (incf confirmed)))))
                         (error () nil)))))
               (error () nil))))
      ;; Population 1: selector-chosen, capped.
      (labels ((walk (dir)
                 (dolist (p (directory (merge-pathnames "*.*" dir)))
                   (when (>= examined limit) (return-from walk))
                   (cond ((null (pathname-name p)) (walk p))
                         ((equal (pathname-type p) "xml")
                          (handler-case
                              (let ((root (nav:document-element (nav:scaffold-parse p))))
                                (when (and root (%matrix-refusal-candidate-p root))
                                  (incf examined)
                                  (examine p)))
                            (error () nil)))))))
        (walk corpus))
      ;; Population 2: the manifest, unconditionally and in full.
      (dolist (rel +context-known-refusal-manifest+)
        (let ((p (merge-pathnames rel corpus)))
          (when (probe-file p)
            (incf manifest-found)
            (examine p :from-manifest t)))))
    (format t "     selector: ~D examined, ~D refusals confirmed~%" examined confirmed)
    (format t "     manifest: ~D/~D found, ~D refusals confirmed~%"
            manifest-found (length +context-known-refusal-manifest+) manifest-confirmed)
    (format t "     permissive leaks: ~D~%" (length leaks))
    (when leaks
      (format t "     leaking: ~{~A~^ ~}~%" (subseq leaks 0 (min 8 (length leaks)))))
    ;; KNOWN-GOOD CONTROLS FIRST, one per population: a detector that
    ;; examines nothing passes vacuously, which is how the first
    ;; version of this check reported success.
    (check "matrix/agreement: the selector sample contains files the engine refuses"
           t (>= confirmed 20))
    (check "matrix/agreement: the manifest files exist in the corpus"
           (length +context-known-refusal-manifest+) manifest-found)
    (check "matrix/agreement: the manifest files still refuse (scope-boundary control)"
           t (>= manifest-confirmed 40))
    (check "matrix/agreement: no file where the engine refuses a variable the accessor resolved"
           '() leaks)))

(defun run-context-matrix (&key (limit +context-agreement-sample+))
  "Phase 3's suite. Returns (values PASS FAIL)."
  (let ((*test-count* 0) (*pass-count* 0) (*fail-count* 0))
    (test-context-permissive-cells)
    (test-context-value-cells)
    (test-context-static-detection-divergence)
    (test-context-engine-agreement :limit limit)
    (values *pass-count* *fail-count*)))

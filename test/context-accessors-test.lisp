;;;; context-accessors-test.lisp — cells for the XQueryX context
;;;; accessors, and the corpus differential that settles kill
;;;; criterion 1.
;;;;
;;;; TWO KINDS OF EVIDENCE, deliberately, because neither alone is
;;;; worth much:
;;;;
;;;;   CELLS — small hand-written queries whose in-scope set is
;;;;   obvious by inspection, including KNOWN-BAD ones. A suite of
;;;;   known-good cells cannot tell a correct accessor from one that
;;;;   returns every name it has ever seen; the `let $x := $x` and
;;;;   sibling-scope cells are what make the passes mean something.
;;;;
;;;;   THE DIFFERENTIAL — every varRef in all 29,046 corpus files. A
;;;;   valid query references only variables that are in scope, so a
;;;;   correct accessor resolves them all. This needs no Saxon and no
;;;;   expected-output files: the corpus checks the accessor against
;;;;   itself. What it CANNOT do is distinguish the three reasons a
;;;;   reference goes unresolved, which is why
;;;;   UNRESOLVED-VARIABLE-REFERENCES returns a KIND per reference and
;;;;   this suite asserts on the kinds rather than on a bare count.

(in-package #:cl-xml-vocabularies/test)

(defun %xqx-doc (body)
  "An XQueryX main module whose queryBody is BODY."
  (nav:scaffold-parse
   (format nil "<?xml version='1.0'?>
<xqx:module xmlns:xqx='http://www.w3.org/2005/XQueryX'>
  <xqx:mainModule>~A</xqx:mainModule></xqx:module>" body)))

(defun %xqx-root (body)
  (nav:document-element (%xqx-doc body)))

(defun %unresolved-kinds (body)
  "The KINDs of unresolved references in BODY, in document order."
  (mapcar #'second
          (xqx::unresolved-variable-references (%xqx-root body))))

(defun %scope-at-first (body element-name)
  "In-scope variables at the first ELEMENT-NAME element in BODY."
  (let ((root (%xqx-root body))
        (target nil))
    (xqx::walk-xqueryx-with-scope
     root
     (lambda (node scope ns shadowed)
       (declare (ignore scope ns shadowed))
       (when (and (null target)
                  (string= (xqx::elt-name node) element-name))
         (setf target node))))
    (and target (xqx::in-scope-variables-at root target))))

;;; A `for` clause binding, and the reference in its own binding
;;; expression that must NOT see it.
(defparameter +cell-for-self-reference+
  "<xqx:queryBody><xqx:flworExpr>
     <xqx:forClause><xqx:forClauseItem>
       <xqx:typedVariableBinding><xqx:varName>x</xqx:varName></xqx:typedVariableBinding>
       <xqx:forExpr><xqx:varRef><xqx:name>x</xqx:name></xqx:varRef></xqx:forExpr>
     </xqx:forClauseItem></xqx:forClause>
     <xqx:returnClause><xqx:varRef><xqx:name>x</xqx:name></xqx:varRef></xqx:returnClause>
   </xqx:flworExpr></xqx:queryBody>")

(defparameter +cell-let-sequence+
  "<xqx:queryBody><xqx:flworExpr>
     <xqx:letClause>
       <xqx:letClauseItem>
         <xqx:typedVariableBinding><xqx:varName>a</xqx:varName></xqx:typedVariableBinding>
         <xqx:letExpr><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:letExpr>
       </xqx:letClauseItem>
       <xqx:letClauseItem>
         <xqx:typedVariableBinding><xqx:varName>b</xqx:varName></xqx:typedVariableBinding>
         <xqx:letExpr><xqx:varRef><xqx:name>a</xqx:name></xqx:varRef></xqx:letExpr>
       </xqx:letClauseItem>
     </xqx:letClause>
     <xqx:returnClause><xqx:varRef><xqx:name>b</xqx:name></xqx:varRef></xqx:returnClause>
   </xqx:flworExpr></xqx:queryBody>")

;;; TWO SEPARATE FLWORs, each binding $q. The second must not see the
;;; first — the cell that catches an accessor which merely accumulates
;;; every name it encounters in document order.
(defparameter +cell-sibling-scopes+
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

(defparameter +cell-prolog-forward-reference+
  "<xqx:prolog>
     <xqx:varDecl>
       <xqx:varName>later</xqx:varName>
       <xqx:varValue><xqx:varRef><xqx:name>earlier</xqx:name></xqx:varRef></xqx:varValue>
     </xqx:varDecl>
     <xqx:varDecl>
       <xqx:varName>earlier</xqx:varName>
       <xqx:varValue><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:varValue>
     </xqx:varDecl>
   </xqx:prolog>
   <xqx:queryBody><xqx:varRef><xqx:name>later</xqx:name></xqx:varRef></xqx:queryBody>")

(defun %namespaces-at-first (body element-name)
  "In-scope namespaces at the first ELEMENT-NAME element in BODY."
  (let ((root (%xqx-root body))
        (target nil))
    (xqx::walk-xqueryx-with-scope
     root
     (lambda (node scope ns shadowed)
       (declare (ignore scope ns shadowed))
       (when (and (null target)
                  (string= (xqx::elt-name node) element-name))
         (setf target node))))
    (and target (xqx::statically-known-namespaces-at root target))))

;;; A constructor declaring xmlns:c, with a prefixed name INSIDE its
;;; content and another OUTSIDE it. The declaration lives under
;;; <attributeList>, which is the shape the accessor originally missed.
(defparameter +cell-constructor-xmlns+
  "<xqx:queryBody><xqx:sequenceExpr>
     <xqx:elementConstructor>
       <xqx:tagName>e</xqx:tagName>
       <xqx:attributeList>
         <xqx:namespaceDeclaration>
           <xqx:prefix>c</xqx:prefix>
           <xqx:uri>http://example.com/c</xqx:uri>
         </xqx:namespaceDeclaration>
       </xqx:attributeList>
       <xqx:elementContent><xqx:pathExpr><xqx:stepExpr>
         <xqx:nameTest xqx:prefix='c'>inner</xqx:nameTest>
       </xqx:stepExpr></xqx:pathExpr></xqx:elementContent>
     </xqx:elementConstructor>
     <xqx:functionCallExpr>
       <xqx:functionName xqx:prefix='c'>outside</xqx:functionName>
       <xqx:arguments/>
     </xqx:functionCallExpr>
   </xqx:sequenceExpr></xqx:queryBody>")

(defparameter +accessor-implemented-sites+
  (list (cons :statically-known-namespaces xqx::+xqx-namespace-declaration-sites+)
        (cons :in-scope-variables xqx::+xqx-variable-declaration-sites+)
        (cons :boundary-space-policy (list "boundarySpaceDecl")))
  "component → that accessor's declared element-site list — one row
   per component src/xquery/context-accessors.lisp implements an accessor
   for. Moved here from that file, the cell below its only reader (decision
   885, internal record of 2026-11-25).

   THE GENERALISED CROSS-CHECK (Fable review of the namespaces bug).
   Phase 1's table lists each component's :contributors from the spec;
   this alist is what the Phase 2 accessors actually consult; the cell
   in TEST-CONTEXT-ACCESSOR-CELLS asserts, for EVERY row here, that the
   table's contributors are covered. The namespaces accessor shipped
   implementing two of its row's five contributors while nothing
   compared the artifacts — one component, one hand-written cell would
   have closed only that instance; this alist closes the class for every
   accessor that file ever grows — provided a new accessor adds its row
   here, which the review checklist (not a machine) must carry: no cheap
   mechanical check can enumerate `the accessors this file implements',
   and pretending one could would be this arc's own error again.")

(defun test-context-accessor-cells ()
  "Hand-written cells, including the ones that must NOT resolve."
  (format t "~%--- Accessors: cells ---~%")

  ;; KNOWN-BAD, and the whole point of the exclusion rule.
  (check "accessor: `for $x in $x` — inner reference is shadowed, outer resolves"
         '(:binding-expr-shadow)
         (%unresolved-kinds +cell-for-self-reference+))
  (check "accessor: the return of `for $x` DOES see $x"
         '("x")
         (%scope-at-first +cell-for-self-reference+ "returnClause"))

  ;; Left-to-right sibling threading.
  (check "accessor: `let $a := 1, $b := $a` resolves fully"
         '() (%unresolved-kinds +cell-let-sequence+))

  ;; KNOWN-BAD: scope does not leak sideways out of a FLWOR.
  (check "accessor: a sibling expression does NOT see a FLWOR's variable"
         '(:unbound-in-tree)
         (%unresolved-kinds +cell-sibling-scopes+))

  ;; The hybrid half — prolog variables are module-wide, so a forward
  ;; reference between declarations is legal.
  (check "accessor: prolog variables are module-wide (forward reference legal)"
         '() (%unresolved-kinds +cell-prolog-forward-reference+))

  ;; The prolog-algebra accessor.
  (check "accessor: boundary-space is :default when undeclared"
         :default
         (xqx::boundary-space-policy-of
          (%xqx-root "<xqx:queryBody><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:queryBody>")))
  (check "accessor: boundary-space reads a declared preserve"
         :preserve
         (xqx::boundary-space-policy-of
          (%xqx-root "<xqx:prolog><xqx:boundarySpaceDecl>preserve</xqx:boundarySpaceDecl></xqx:prolog>
                      <xqx:queryBody><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:queryBody>")))
  ;; The :strip branch had NO cell — the accessor's third answer was
  ;; never probed (Fable review sweep). The content model (the value
  ;; is the element's own text) is confirmed by the W3C serialiser:
  ;; tools/xqueryx.xsl's boundarySpaceDecl template is value-of ".".
  (check "accessor: boundary-space reads a declared strip"
         :strip
         (xqx::boundary-space-policy-of
          (%xqx-root "<xqx:prolog><xqx:boundarySpaceDecl>strip</xqx:boundarySpaceDecl></xqx:prolog>
                      <xqx:queryBody><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:queryBody>")))

  ;; ===== THE THREE UNTESTED BINDING-EXPR EXCLUSIONS (Fable review) ====
  ;; forExpr and sourceExpr each had a known-bad cell; letExpr,
  ;; bindingSequence and groupVarInitialize did not — and a WRONG
  ;; binding-expr child name fails PERMISSIVELY, the direction neither
  ;; differential can see. These three pin the three spellings.
  (check "accessor: `let $x := $x` — the letExpr exclusion fires"
         '(:binding-expr-shadow)
         (%unresolved-kinds
          "<xqx:queryBody><xqx:flworExpr>
             <xqx:letClause><xqx:letClauseItem>
               <xqx:typedVariableBinding><xqx:varName>x</xqx:varName></xqx:typedVariableBinding>
               <xqx:letExpr><xqx:varRef><xqx:name>x</xqx:name></xqx:varRef></xqx:letExpr>
             </xqx:letClauseItem></xqx:letClause>
             <xqx:returnClause><xqx:varRef><xqx:name>x</xqx:name></xqx:varRef></xqx:returnClause>
           </xqx:flworExpr></xqx:queryBody>"))
  (check "accessor: a window variable is shadowed in its own bindingSequence"
         '(:binding-expr-shadow)
         (%unresolved-kinds
          "<xqx:queryBody><xqx:flworExpr>
             <xqx:windowClause><xqx:tumblingWindowClause>
               <xqx:typedVariableBinding><xqx:varName>w</xqx:varName></xqx:typedVariableBinding>
               <xqx:bindingSequence><xqx:varRef><xqx:name>w</xqx:name></xqx:varRef></xqx:bindingSequence>
               <xqx:windowStartCondition>
                 <xqx:windowVars><xqx:currentItem>s</xqx:currentItem></xqx:windowVars>
                 <xqx:winStartExpr><xqx:varRef><xqx:name>s</xqx:name></xqx:varRef></xqx:winStartExpr>
               </xqx:windowStartCondition>
             </xqx:tumblingWindowClause></xqx:windowClause>
             <xqx:returnClause><xqx:varRef><xqx:name>w</xqx:name></xqx:varRef></xqx:returnClause>
           </xqx:flworExpr></xqx:queryBody>"))
  (check "accessor: `group by $y := $y` — the groupVarInitialize exclusion fires"
         '(:binding-expr-shadow)
         (%unresolved-kinds
          "<xqx:queryBody><xqx:flworExpr>
             <xqx:forClause><xqx:forClauseItem>
               <xqx:typedVariableBinding><xqx:varName>x</xqx:varName></xqx:typedVariableBinding>
               <xqx:forExpr><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:forExpr>
             </xqx:forClauseItem></xqx:forClause>
             <xqx:groupByClause><xqx:groupingSpec>
               <xqx:varName>y</xqx:varName>
               <xqx:groupVarInitialize><xqx:varValue>
                 <xqx:varRef><xqx:name>y</xqx:name></xqx:varRef>
               </xqx:varValue></xqx:groupVarInitialize>
             </xqx:groupingSpec></xqx:groupByClause>
             <xqx:returnClause><xqx:varRef><xqx:name>y</xqx:name></xqx:varRef></xqx:returnClause>
           </xqx:flworExpr></xqx:queryBody>"))

  ;; SHADOWING (Fable review — the two cells the first suite lacked).
  ;; Order is the contract: innermost first, duplicates retained, so
  ;; the head of the list is the binding a compiler must resolve to.
  (check "accessor: scope is innermost-first across nested binders"
         '("b" "a")
         (%scope-at-first
          "<xqx:queryBody><xqx:flworExpr>
             <xqx:letClause><xqx:letClauseItem>
               <xqx:typedVariableBinding><xqx:varName>a</xqx:varName></xqx:typedVariableBinding>
               <xqx:letExpr><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:letExpr>
             </xqx:letClauseItem></xqx:letClause>
             <xqx:returnClause><xqx:flworExpr>
               <xqx:letClause><xqx:letClauseItem>
                 <xqx:typedVariableBinding><xqx:varName>b</xqx:varName></xqx:typedVariableBinding>
                 <xqx:letExpr><xqx:integerConstantExpr><xqx:value>2</xqx:value></xqx:integerConstantExpr></xqx:letExpr>
               </xqx:letClauseItem></xqx:letClause>
               <xqx:returnClause><xqx:varRef><xqx:name>b</xqx:name></xqx:varRef></xqx:returnClause>
             </xqx:flworExpr></xqx:returnClause>
           </xqx:flworExpr></xqx:queryBody>" "varRef"))
  (check "accessor: an inner same-named binding shadows (dup retained, inner first)"
         '("x" "x")
         (%scope-at-first
          "<xqx:queryBody><xqx:flworExpr>
             <xqx:letClause><xqx:letClauseItem>
               <xqx:typedVariableBinding><xqx:varName>x</xqx:varName></xqx:typedVariableBinding>
               <xqx:letExpr><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:letExpr>
             </xqx:letClauseItem></xqx:letClause>
             <xqx:returnClause><xqx:flworExpr>
               <xqx:letClause><xqx:letClauseItem>
                 <xqx:typedVariableBinding><xqx:varName>x</xqx:varName></xqx:typedVariableBinding>
                 <xqx:letExpr><xqx:integerConstantExpr><xqx:value>2</xqx:value></xqx:integerConstantExpr></xqx:letExpr>
               </xqx:letClauseItem></xqx:letClause>
               <xqx:returnClause><xqx:varRef><xqx:name>x</xqx:name></xqx:varRef></xqx:returnClause>
             </xqx:flworExpr></xqx:returnClause>
           </xqx:flworExpr></xqx:queryBody>" "varRef"))

  ;; QUANTIFIED: the predicate sees the variable; its own sourceExpr
  ;; does not (`some $q in $q satisfies $q` — first $q is outer).
  (check "accessor: quantified var visible in predicate, shadowed in own source"
         '(:binding-expr-shadow)
         (%unresolved-kinds
          "<xqx:queryBody><xqx:quantifiedExpr>
             <xqx:quantifier>some</xqx:quantifier>
             <xqx:quantifiedExprInClause>
               <xqx:typedVariableBinding><xqx:varName>q</xqx:varName></xqx:typedVariableBinding>
               <xqx:sourceExpr><xqx:varRef><xqx:name>q</xqx:name></xqx:varRef></xqx:sourceExpr>
             </xqx:quantifiedExprInClause>
             <xqx:predicateExpr><xqx:varRef><xqx:name>q</xqx:name></xqx:varRef></xqx:predicateExpr>
           </xqx:quantifiedExpr></xqx:queryBody>"))

  ;; TYPESWITCH, in the corpus's own spelling: <variableBinding> text,
  ;; NOT <varName> — the spelling the first binder table guessed wrong.
  (check "accessor: typeswitch case variable resolves in its resultExpr"
         '()
         (%unresolved-kinds
          "<xqx:queryBody><xqx:typeswitchExpr>
             <xqx:argExpr><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:argExpr>
             <xqx:typeswitchExprCaseClause>
               <xqx:variableBinding>v</xqx:variableBinding>
               <xqx:sequenceType><xqx:atomicType xqx:prefix='xs'>integer</xqx:atomicType></xqx:sequenceType>
               <xqx:resultExpr><xqx:varRef><xqx:name>v</xqx:name></xqx:varRef></xqx:resultExpr>
             </xqx:typeswitchExprCaseClause>
             <xqx:typeswitchExprDefaultClause>
               <xqx:variableBinding>w</xqx:variableBinding>
               <xqx:resultExpr><xqx:varRef><xqx:name>w</xqx:name></xqx:varRef></xqx:resultExpr>
             </xqx:typeswitchExprDefaultClause>
           </xqx:typeswitchExpr></xqx:queryBody>"))

  ;; COUNT, in the corpus's own spelling: the binding is a varRef CHILD,
  ;; so the binder must put the name in scope for its own occurrence.
  (check "accessor: count clause binds via its varRef spelling"
         '()
         (%unresolved-kinds
          "<xqx:queryBody><xqx:flworExpr>
             <xqx:forClause><xqx:forClauseItem>
               <xqx:typedVariableBinding><xqx:varName>i</xqx:varName></xqx:typedVariableBinding>
               <xqx:forExpr><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:forExpr>
             </xqx:forClauseItem></xqx:forClause>
             <xqx:countClause><xqx:varRef><xqx:name>c</xqx:name></xqx:varRef></xqx:countClause>
             <xqx:returnClause><xqx:varRef><xqx:name>c</xqx:name></xqx:varRef></xqx:returnClause>
           </xqx:flworExpr></xqx:queryBody>"))

  ;; CATCH: the seven err:* variables are implicitly bound (local-name
  ;; matching — the accessor is declared prefix-blind); a name outside
  ;; the seven stays unresolved, which is the $err:other control.
  (check "accessor: catch clause binds err:code implicitly"
         '()
         (%unresolved-kinds
          "<xqx:queryBody><xqx:tryCatchExpr>
             <xqx:tryClause><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:tryClause>
             <xqx:catchClause>
               <xqx:catchErrorList><xqx:Wildcard/></xqx:catchErrorList>
               <xqx:catchExpr><xqx:varRef><xqx:name xqx:prefix='err'>code</xqx:name></xqx:varRef></xqx:catchExpr>
             </xqx:catchClause>
           </xqx:tryCatchExpr></xqx:queryBody>"))
  (check "accessor: a non-implicit err name stays unresolved in catch"
         '(:unbound-in-tree)
         (%unresolved-kinds
          "<xqx:queryBody><xqx:tryCatchExpr>
             <xqx:tryClause><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:tryClause>
             <xqx:catchClause>
               <xqx:catchErrorList><xqx:Wildcard/></xqx:catchErrorList>
               <xqx:catchExpr><xqx:varRef><xqx:name xqx:prefix='err'>other</xqx:name></xqx:varRef></xqx:catchExpr>
             </xqx:catchClause>
           </xqx:tryCatchExpr></xqx:queryBody>"))

  ;; ===== NAMESPACES — the accessor Phase 2 shipped with ZERO cells =====
  ;; It was broken the whole time: %ELEMENT-CONSTRUCTOR-NAMESPACES
  ;; looked for <namespaceDeclaration> as a direct child of the
  ;; constructor, and all 719 corpus occurrences are under
  ;; <attributeList>. Nineteen checks, none touching namespaces, so a
  ;; build, a falsification round and a full review all passed over it.
  ;; These cells exist so that cannot happen silently again.
  (check "accessor: a prolog namespaceDecl is in scope in the body"
         "http://example.com/p"
         (cdr (assoc "p"
                     (%namespaces-at-first
                      "<xqx:prolog><xqx:namespaceDecl>
                         <xqx:prefix>p</xqx:prefix>
                         <xqx:uri>http://example.com/p</xqx:uri>
                       </xqx:namespaceDecl></xqx:prolog>
                       <xqx:queryBody><xqx:pathExpr><xqx:stepExpr>
                         <xqx:nameTest xqx:prefix='p'>e</xqx:nameTest>
                       </xqx:stepExpr></xqx:pathExpr></xqx:queryBody>"
                      "nameTest")
                     :test #'string=)))

  ;; THE CELL THAT WOULD HAVE CAUGHT THE BUG: a direct element
  ;; constructor's xmlns, which lives under <attributeList>.
  (check "accessor: a constructor's xmlns is in scope INSIDE it"
         "http://example.com/c"
         (cdr (assoc "c" (%namespaces-at-first +cell-constructor-xmlns+ "nameTest")
                     :test #'string=)))
  ;; KNOWN-BAD: and NOT outside it. Without this, an accessor that
  ;; leaked constructor declarations module-wide would pass the cell
  ;; above and be wrong.
  (check "accessor: a constructor's xmlns is NOT in scope outside it"
         nil
         (assoc "c" (%namespaces-at-first +cell-constructor-xmlns+ "functionName")
                :test #'string=))

  (check "accessor: a schemaImport prefix is in scope (namespacePrefix spelling)"
         "http://example.com/s"
         (cdr (assoc "si"
                     (%namespaces-at-first
                      "<xqx:prolog><xqx:schemaImport>
                         <xqx:namespacePrefix>si</xqx:namespacePrefix>
                         <xqx:targetNamespace>http://example.com/s</xqx:targetNamespace>
                       </xqx:schemaImport></xqx:prolog>
                       <xqx:queryBody><xqx:pathExpr><xqx:stepExpr>
                         <xqx:nameTest xqx:prefix='si'>e</xqx:nameTest>
                       </xqx:stepExpr></xqx:pathExpr></xqx:queryBody>"
                      "nameTest")
                     :test #'string=)))

  ;; Membership, not order: §2.1.1 says these are predefined, it says
  ;; nothing about the order an implementation holds them in. The first
  ;; version of this cell asserted a list and failed on ("xs" "fn" ...)
  ;; -- a test wrong about its own claim, which is worth more attention
  ;; than a passing one, since it would have blocked a correct change.
  (check "accessor: §2.1.1's predeclared prefixes are present with no declaration"
         '()
         (set-difference
          ;; all NINE of §2.1.1's list — the first version of this cell
          ;; sampled three, which leaves six spellings unprobed.
          '("xml" "xs" "xsi" "fn" "math" "map" "array" "err" "local")
          (let ((ns (%namespaces-at-first
                    "<xqx:queryBody><xqx:pathExpr><xqx:stepExpr>
                       <xqx:nameTest xqx:prefix='fn'>e</xqx:nameTest>
                     </xqx:stepExpr></xqx:pathExpr></xqx:queryBody>"
                    "nameTest")))
            (mapcar #'car ns))
          :test #'string=))

  ;; KNOWN-BAD: a computed namespace constructor is NOT a declaration
  ;; site — it binds at runtime, on the constructed node. The corpus
  ;; pins this three times over (nscons-023/024/025, all catalogued
  ;; XPST0081), and this cell keeps a future `improvement' from
  ;; quietly moving it to the static side.
  (check "accessor: a computed namespace constructor does NOT bind statically"
         '(:undeclared-in-tree)
         (mapcar #'second
                 (xqx::unresolved-prefix-references
                  (%xqx-root
                   "<xqx:queryBody><xqx:elementConstructor>
                      <xqx:tagName xqx:prefix='z'>e</xqx:tagName>
                      <xqx:elementContent>
                        <xqx:computedNamespaceConstructor>
                          <xqx:prefix>z</xqx:prefix>
                          <xqx:URIExpr><xqx:stringConstantExpr>
                            <xqx:value>http://example.com/z</xqx:value>
                          </xqx:stringConstantExpr></xqx:URIExpr>
                        </xqx:computedNamespaceConstructor>
                      </xqx:elementContent>
                    </xqx:elementConstructor></xqx:queryBody>"))))

  ;; THE CROSS-CHECK BETWEEN THE TWO ARTIFACTS, GENERALISED (Fable
  ;; review). Phase 1's table listed all five namespace contributor
  ;; elements; Phase 2's accessor implemented two, and nothing
  ;; compared them. The first repair checked that ONE component by
  ;; hand; this checks EVERY component the accessor file declares an
  ;; implementation for, so the next accessor is born covered. A
  ;; table row and the code implementing it should not both be able
  ;; to pass while disagreeing about which elements matter.
  (check "accessor: every implemented accessor's sites cover its TABLE contributors"
         '()
         (loop for (component . sites) in +accessor-implemented-sites+
               append (loop for contributor
                              in (xq::context-component-contributors
                                  (xq::context-component component))
                            unless (member contributor sites :test #'string=)
                              collect (list component contributor))))

  ;; SCOPE BOUNDARIES (found by the S1/S2 accumulator differential,
  ;; 2026-08-26). Both are the PERMISSIVE direction, which the corpus
  ;; differential structurally cannot see: a leak makes MORE
  ;; references resolve and the rate go UP. These cells are the only
  ;; thing standing between the accessor and that regression.
  (check "accessor: a quantifier's variable does NOT escape to a following sibling"
         '(:unbound-in-tree)
         (%unresolved-kinds
          "<xqx:queryBody><xqx:sequenceExpr>
             <xqx:quantifiedExpr><xqx:quantifier>some</xqx:quantifier>
               <xqx:quantifiedExprInClause>
                 <xqx:typedVariableBinding><xqx:varName>a</xqx:varName></xqx:typedVariableBinding>
                 <xqx:sourceExpr><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:sourceExpr>
               </xqx:quantifiedExprInClause>
               <xqx:predicateExpr><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:predicateExpr>
             </xqx:quantifiedExpr>
             <xqx:varRef><xqx:name>a</xqx:name></xqx:varRef>
           </xqx:sequenceExpr></xqx:queryBody>"))
  (check "accessor: an inline function's parameter does NOT escape to a following sibling"
         '(:unbound-in-tree)
         (%unresolved-kinds
          "<xqx:queryBody><xqx:sequenceExpr>
             <xqx:inlineFunctionExpr>
               <xqx:paramList><xqx:param><xqx:varName>p</xqx:varName></xqx:param></xqx:paramList>
               <xqx:functionBody><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:functionBody>
             </xqx:inlineFunctionExpr>
             <xqx:varRef><xqx:name>p</xqx:name></xqx:varRef>
           </xqx:sequenceExpr></xqx:queryBody>"))
  ;; EXACT set, not containment: the first version used
  ;; set-difference(expected, actual), which passes when the actual
  ;; set GAINS or KEEPS members the expectation never named -- the
  ;; one-directional-obligation error this arc has already paid for
  ;; twice, reproduced in the very cell meant to pin the fix.
  (check "accessor: the scope-boundary set is EXACTLY the declared seven"
         '()
         (set-exclusive-or
          '("flworExpr" "quantifiedExpr"
            "typeswitchExprCaseClause" "typeswitchExprDefaultClause"
            "functionDecl" "inlineFunctionExpr" "catchClause")
          xqx::+xqx-scope-boundaries+ :test #'string=))
  ;; The three boundaries the S2 commit left UNPINNED, each with its
  ;; own escape cell -- a boundary without one is protected only by
  ;; the corpus happening to contain its negative.
  (check "accessor: a typeswitch case variable does NOT escape the typeswitch"
         '(:unbound-in-tree)
         (%unresolved-kinds
          "<xqx:queryBody><xqx:sequenceExpr>
             <xqx:typeswitchExpr>
               <xqx:argExpr><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:argExpr>
               <xqx:typeswitchExprCaseClause>
                 <xqx:variableBinding>v</xqx:variableBinding>
                 <xqx:sequenceType><xqx:anyKindTest/></xqx:sequenceType>
                 <xqx:resultExpr><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:resultExpr>
               </xqx:typeswitchExprCaseClause>
             </xqx:typeswitchExpr>
             <xqx:varRef><xqx:name>v</xqx:name></xqx:varRef>
           </xqx:sequenceExpr></xqx:queryBody>"))
  (check "accessor: catchClause's err names do NOT escape the catch"
         '(:unbound-in-tree)
         (%unresolved-kinds
          "<xqx:queryBody><xqx:sequenceExpr>
             <xqx:tryCatchExpr>
               <xqx:tryClause><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:tryClause>
               <xqx:catchClause>
                 <xqx:catchErrorList><xqx:Wildcard/></xqx:catchErrorList>
                 <xqx:catchExpr><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:catchExpr>
               </xqx:catchClause>
             </xqx:tryCatchExpr>
             <xqx:varRef><xqx:name>code</xqx:name></xqx:varRef>
           </xqx:sequenceExpr></xqx:queryBody>"))
  (check "accessor: a functionDecl's parameter does NOT escape to the query body"
         '(:unbound-in-tree)
         (let ((root (%xqx-root
          "<xqx:prolog><xqx:functionDecl>
             <xqx:functionName>f</xqx:functionName>
             <xqx:paramList><xqx:param><xqx:varName>p</xqx:varName></xqx:param></xqx:paramList>
             <xqx:functionBody><xqx:integerConstantExpr><xqx:value>1</xqx:value></xqx:integerConstantExpr></xqx:functionBody>
           </xqx:functionDecl></xqx:prolog>
           <xqx:queryBody><xqx:varRef><xqx:name>p</xqx:name></xqx:varRef></xqx:queryBody>")))
           (mapcar #'second (xqx::unresolved-variable-references root))))

  ;; The binder table is a claim about the corpus, so pin it against
  ;; the corpus census rather than against itself. These five are
  ;; every element the 29,046 files put a <typedVariableBinding>
  ;; under, measured 2026-08-26.
  (check "accessor: binder table covers every measured typedVariableBinding parent"
         '()
         (set-difference
          '("letClauseItem" "forClauseItem" "quantifiedExprInClause"
            "tumblingWindowClause" "slidingWindowClause")
          (mapcar #'xqx::xqx-binder-element xqx::+xqx-binders+)
          :test #'string=))
  (check "accessor: window item variables are bound by the CONDITIONS, not the clause"
         '("windowStartCondition" "windowEndCondition")
         (remove-if-not
          (lambda (e) (member e '("windowStartCondition" "windowEndCondition")
                              :test #'string=))
          (mapcar #'xqx::xqx-binder-element xqx::+xqx-binders+))))

(defparameter +context-accessor-corpus-floor+ 97.5
  "The corpus resolution rate this accessor must not fall below.

   A FLOOR, not a target. 100% is not the goal and would be a bug: the
   corpus deliberately contains queries whose variables are supplied
   by the QT3 <environment>, and those MUST stay unresolved when the
   accessor is given only the tree — that is what makes the
   deterministic signature (environment document, tree, node) rather
   than (tree, node).

   Measured 2026-08-26: 97.53%, then 97.80% (28,389) after the Fable
   review repaired three binder rows the residue had been hiding, then
   **97.76% (28,377)** after the scope-boundary fix — and that last
   move is DOWNWARD BECAUSE THE ACCESSOR GOT MORE CORRECT. Closing the
   quantifier / inline-function leak refuses 12 files' references that
   used to resolve wrongly, so the headline number fell while the
   accessor improved.

   THAT IS THE CLEAREST STATEMENT OF WHY THIS FLOOR IS NOT A QUALITY
   SCORE. A rate that RISES on a permissive leak and FALLS on its
   repair cannot be read as goodness in either direction: it is a
   regression tripwire for the UNDER-resolution direction only. The
   over-resolution direction is held by the known-bad cells above and
   by the accumulator differential — see [[feedback_one_sided_oracle]],
   whose prediction this episode cashed")

(defun test-context-accessor-corpus-differential (&key (limit nil))
  "Every varRef in the corpus, resolved against the tree.

   LIMIT caps the files scanned, for a quick run; the gate passes NIL."
  (format t "~%--- Accessors: corpus differential ---~%")
  (let ((files 0) (parsed 0) (clean 0)
        (kinds (make-hash-table :test #'eq)))
    (labels ((walk (dir)
               (dolist (p (directory (merge-pathnames "*.*" dir)))
                 (when (and limit (>= files limit)) (return-from walk))
                 (cond ((null (pathname-name p)) (walk p))
                       ((equal (pathname-type p) "xml")
                        (incf files)
                        (handler-case
                            (let ((root (nav:document-element
                                         (nav:scaffold-parse p))))
                              (when root
                                (incf parsed)
                                (let ((bad (xqx::unresolved-variable-references root)))
                                  (if bad
                                      (dolist (b bad)
                                        (incf (gethash (second b) kinds 0)))
                                      (incf clean)))))
                          (error () nil)))))))
      (walk (corpus-cache:corpus-root :qt3tests "xqueryx/")))
    (let ((rate (if (plusp parsed) (* 100.0 (/ clean parsed)) 0.0)))
      (format t "     ~D files, ~D parsed, ~D fully resolved (~,2F%)~%"
              files parsed clean rate)
      (format t "     unresolved by kind: ~{~A~^ ~}~%"
              (loop for k being the hash-keys of kinds using (hash-value v)
                    collect (format nil "~(~A~)=~D" k v)))
      (check "accessor: corpus resolution rate holds its floor"
             t (>= rate +context-accessor-corpus-floor+))
      ;; The kinds are the real assertion. An accessor defect shows up
      ;; as a NEW kind or as shadow-count drift, not as the rate alone.
      (check "accessor: every unresolved reference has a declared kind"
             '()
             (set-difference (loop for k being the hash-keys of kinds collect k)
                             '(:unbound-in-tree :binding-expr-shadow)))
      ;; FULL RUNS ONLY, and the reason is worth stating: the shadow
      ;; case (`for $x in $x`) occurs 20 times in 29,027 files, so any
      ;; prefix of the corpus can legitimately contain none. Asserting
      ;; it unconditionally made a 4,000-file falsification run report
      ;; a baseline failure that was an artifact of the cap, not a
      ;; defect — and a harness with a non-zero clean baseline is one
      ;; that can hide the very regression it is watching for. The
      ;; BEHAVIOUR is pinned unconditionally by the
      ;; `for $x in $x` cell above; this check adds only that real
      ;; corpus data still exercises it.
      (when (null limit)
        (check "accessor: the binding-expression exclusion still fires on the corpus"
               t (plusp (gethash :binding-expr-shadow kinds 0)))))))


(defparameter +context-accessor-prefix-floor+ 99.7
  "The corpus PREFIX resolution rate the namespaces accessor must hold.

   Measured 2026-08-26 at 99.73% (28,949 of 29,027 files with every
   prefixed name resolved). The residue is 154 references, ALL
   classified (Fable review closed the last 3, and re-derived the
   whole set by asking, per reference, whether its tree declares the
   prefix ANYWHERE): 151 declared nowhere in their tree — QT3
   <environment>-declared (`atomic' alone is 92), self-naming XPST0081
   negatives (`notBound', `prefixDoesNotExist', …), 6 that are not
   prefixes at all (Q{…} BracedURILiterals and the `xmlns'
   pseudo-attribute, read out of the xqx:prefix attribute — a declared
   limitation, not a defect), and the 3 formerly-unclassified `z'
   references, which are nscons-023/024/025: computed namespace
   constructors, catalogued XPST0081 — the accessor refusing to treat
   a runtime construct as a static declaration site, pinned by a cell.
   The OTHER 3 (`cm', `ns', `d') ARE declared in their trees — inside
   a direct constructor, referenced outside it, catalogued XPST0081
   every one: the constructor-scope known-bad cell, live in the
   corpus. Zero defect signatures in either class.

   THIS RATCHET IS WHY THE ACCESSOR'S BUG WAS FINDABLE. Before it,
   statically-known-namespaces-at had no test of any kind and its
   lexical half was returning nothing at all — through a build, a
   falsification round and a full review.")

(defun test-context-accessor-prefix-differential (&key (limit nil))
  "Every prefixed name in the corpus, resolved against the tree.

   The namespaces counterpart of the variable differential, and a
   denser probe: 48,623 prefixed names across functionName, atomicType,
   nameTest, tagName and attributeName, against ~500 varRefs per file."
  (format t "~%--- Accessors: prefix differential ---~%")
  (let ((parsed 0) (clean 0) (unresolved 0))
    (labels ((walk (dir)
               (dolist (p (directory (merge-pathnames "*.*" dir)))
                 (when (and limit (>= parsed limit)) (return-from walk))
                 (cond ((null (pathname-name p)) (walk p))
                       ((equal (pathname-type p) "xml")
                        (handler-case
                            (let ((root (nav:document-element (nav:scaffold-parse p))))
                              (when root
                                (incf parsed)
                                (let ((bad (xqx::unresolved-prefix-references root)))
                                  (if bad (incf unresolved (length bad)) (incf clean)))))
                          (error () nil)))))))
      (walk (corpus-cache:corpus-root :qt3tests "xqueryx/")))
    (let ((rate (if (plusp parsed) (* 100.0 (/ clean parsed)) 0.0)))
      (format t "     ~D parsed, ~D with every prefix resolved (~,2F%), ~D unresolved refs~%"
              parsed clean rate unresolved)
      (check "accessor: corpus PREFIX resolution rate holds its floor"
             t (>= rate +context-accessor-prefix-floor+)))))

(defun run-context-accessor-tests (&key (limit nil))
  "Cells + differential. Returns (values PASS FAIL)."
  (let ((*test-count* 0) (*pass-count* 0) (*fail-count* 0))
    (test-context-accessor-cells)
    (test-context-accessor-corpus-differential :limit limit)
    (test-context-accessor-prefix-differential :limit limit)
    (values *pass-count* *fail-count*)))

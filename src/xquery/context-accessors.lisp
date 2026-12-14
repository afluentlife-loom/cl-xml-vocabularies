;;;; context-accessors.lisp — evaluation-context components computed
;;;; from the XQueryX tree, one accessor per scoping algebra.
;;;;
;;;; THE IDEA UNDER TEST. XQueryX is XQuery as an XML tree, so a
;;;; context component's value AT A NODE should be an accessor over
;;;; that tree — the same kind of object as XML's own
;;;; in-scope-namespaces accessor. src/xquery/context-table.lisp
;;;; classifies all 39 §2.1.1/§2.1.2 components by the ALGEBRA that
;;;; determines them; this file builds one accessor per algebra that
;;;; a tree can reach, and measures whether the classification holds.
;;;;
;;;; These are PURE FUNCTIONS OF THE TREE. Nothing here evaluates, and
;;;; nothing here consults the engine's own context carriers. That is
;;;; the point: the accessor is a specification the compiler can be
;;;; checked AGAINST, not a reading of what the compiler already does.
;;;;
;;;; ===================================================================
;;;; KILL CRITERION 1 — WHAT THIS FILE EXISTS TO ANSWER
;;;; ===================================================================
;;;;
;;;; The arc's scoping declared a kill criterion: if in-scope-variables
;;;; is NOT expressible as a fixed-axis fold over the tree, the
;;;; declared-domain-table pattern does not extend into structure-space
;;;; and the arc stops. Four document revisions deferred that question
;;;; rather than answering it, and the Phase 1 review caught the
;;;; :LEXICAL docstring asserting the answer as fact. So, stated
;;;; precisely before the code:
;;;;
;;;;   A FIXED-AXIS FOLD means each node's value is a function of its
;;;;   ANCESTORS and their PRECEDING SIBLINGS — computable in one
;;;;   top-down pass carrying an accumulator, with no value inspection,
;;;;   no evaluation, and no fixpoint.
;;;;
;;;; WALK-XQUERYX-WITH-SCOPE below is that pass IN KIND, with one
;;;; honesty note on the wording (Fable review). The grammar is
;;;; L-attributed — each node's inherited scope depends only on its
;;;; parent's inherited scope and its earlier siblings' synthesized
;;;; exports — and every L-attributed grammar is evaluable in ONE
;;;; depth-first left-to-right pass by threading the synthesized
;;;; attribute up the same recursion. THIS implementation does not
;;;; thread it: %EXPORTS recomputes a child's exports by re-walking
;;;; its structural spine at each sibling boundary, so the code as
;;;; written is O(n · d) where d is the nesting depth of binding
;;;; containers (re-visits touch only clause/binder structure, never
;;;; expression subtrees; corpus d ≤ 3). The EXPRESSIBILITY claim the
;;;; kill criterion is written against is the single-pass form, which
;;;; this is equivalent to by construction; the recomputing shape was
;;;; kept because it reads as the specification it is.
;;;;
;;;; THE ANSWER IS QUALIFIED, AND THE QUALIFICATION IS THE FINDING.
;;;; Two facts fall out of the XQueryX shapes, both measured, and
;;;; neither visible from the spec prose alone:
;;;;
;;;;   1. A BINDER'S OWN BINDING EXPRESSION MUST NOT SEE THE BINDING.
;;;;      `for $x in E` does not bind $x inside E — `for $x in $x`
;;;;      refers to an OUTER $x. But XQueryX serialises
;;;;      <typedVariableBinding> BEFORE <forExpr>, so the binder's name
;;;;      PRECEDES its own binding expression in document order. A fold
;;;;      keyed on document-order precedence alone therefore gets this
;;;;      WRONG in the permissive direction — it would let a query
;;;;      reference a variable the spec says is not yet in scope.
;;;;      The fold stays fixed-axis, but the axis is not "preceding":
;;;;      it is "preceding SIBLING of the binder, plus the binder
;;;;      itself for every child EXCEPT its binding-expression child".
;;;;      That exclusion is a function of WHICH CHILD the path descends
;;;;      into — still structural, still one pass, no values.
;;;;
;;;;   2. PROLOG VARIABLES ARE NOT LEXICAL AT ALL. A module's
;;;;      `declare variable` is visible throughout the module
;;;;      regardless of position — XQuery permits forward references
;;;;      between prolog declarations. So in-scope-variables is a
;;;;      HYBRID: a module-wide set unioned with a lexical fold. It is
;;;;      not one algebra, and context-table.lisp classifying it
;;;;      :LEXICAL is therefore an approximation that this file
;;;;      corrects.
;;;;
;;;; VERDICT: the criterion is NOT triggered — the fold exists, is one
;;;; pass, and is measured against every varRef in the corpus by
;;;; test/context-accessors-test.lisp. But the classification it was
;;;; written against was too coarse in both directions above. The
;;;; pattern extends into structure-space; the algebra column needs a
;;;; :hybrid grade to describe what it extends to.

;;;; HOME PACKAGE. `/xqueryx`, not `/xquery` — the translator's tree
;;;; helpers (ELT-NAME, EL, ELS, TXT) live here, and this file's whole
;;;; subject is the XQueryX tree, which is this package's subject too.
;;;; The first draft used `/xquery` on the assumption that a file in
;;;; src/xquery/ shares its siblings' package; xqueryx.lisp does not,
;;;; and the known-good control caught it on the first probe rather
;;;; than the corpus run mistaking the failure for a result.
;;;; (CLAUDE.md: a prefix resolves via the FILE's in-package.)
(in-package #:cl-xml-vocabularies/xqueryx)

;;; ===================================================================
;;; The binder table — declared, not scattered through the walker
;;; ===================================================================

(defstruct (xqx-binder (:constructor make-xqx-binder
                           (element names-from &key binding-expr note)))
  "One XQueryX element that BINDS variables.

   NAMES-FROM says where the bound names live, and the shapes are NOT
   interchangeable — measured from the corpus, because guessing was
   going to be wrong, and WAS twice: `<varName>` is a CHILD ELEMENT
   (forClauseItem, letClauseItem, groupingSpec); windowVars' children
   and typeswitch's <variableBinding> carry the name as TEXT CONTENT;
   countClause spells its binding as a <varRef> CHILD; and catchClause
   binds seven IMPLICIT names spelled NOWHERE in the tree
   (:constant-names). The first draft guessed varName for typeswitch
   (matched nothing, 154 corpus occurrences) and had no catchClause
   row at all (167 files) — both surfaced as :unbound-in-tree residue
   that a spot-check had already misfiled as externally-supplied.

   BINDING-EXPR names the child whose subtree does NOT see this
   binder's variables — see KILL CRITERION 1 note 1 in the file
   header. NIL means every child sees them."
  (element nil :type string)
  (names-from '() :type list)      ; (:child-var-name "typedVariableBinding")
                                   ; (:text "positionalVariableBinding")
                                   ; (:text-children "windowVars")
                                   ; (:params "paramList")
  (binding-expr nil)               ; child element name, or NIL
  (note nil))

(defparameter +xqx-binders+
  (list
   (make-xqx-binder "forClauseItem"
                    '((:child-var-name "typedVariableBinding")
                      (:text "positionalVariableBinding"))
                    :binding-expr "forExpr"
                    :note "`for $x at $p in E` — neither $x nor $p is
                           visible inside E.")
   (make-xqx-binder "letClauseItem"
                    '((:child-var-name "typedVariableBinding"))
                    :binding-expr "letExpr"
                    :note "`let $x := E` — $x is not visible in E.")
   (make-xqx-binder "quantifiedExprInClause"
                    '((:child-var-name "typedVariableBinding"))
                    :binding-expr "sourceExpr")
   (make-xqx-binder "tumblingWindowClause"
                    '((:child-var-name "typedVariableBinding"))
                    :binding-expr "bindingSequence"
                    :note "Binds only the WINDOW variable here. The
                           start/end item variables are bound one level
                           down, in the conditions — see below.")
   (make-xqx-binder "slidingWindowClause"
                    '((:child-var-name "typedVariableBinding"))
                    :binding-expr "bindingSequence")
   (make-xqx-binder "windowStartCondition"
                    '((:text-children "windowVars"))
                    :note "MEASURED, and it corrected a guess. The first
                           draft hung windowVars off the window CLAUSE;
                           the corpus puts it under the CONDITIONS —
                           123 under windowStartCondition, 119 under
                           windowEndCondition, zero under either clause.
                           No binding-expression exclusion: `start $s
                           when $s/@x` means the condition's own
                           expression DOES see the variables it binds,
                           which is the opposite of the for/let rule and
                           the reason BINDING-EXPR is per-binder rather
                           than a global convention.")
   (make-xqx-binder "windowEndCondition"
                    '((:text-children "windowVars")))
   (make-xqx-binder "groupingSpec"
                    '((:child-var-name-self "varName"))
                    :binding-expr "groupVarInitialize"
                    :note "`group by $x` re-binds an upstream name
                           (harmless); `group by $y := E` binds a NEW
                           $y, and E must not see it — hence the
                           exclusion. groupVarInitialize itself binds
                           nothing (the name lives HERE), so it is not
                           a row; the first draft had it as one, with
                           a names-from shape that matched nothing.")
   (make-xqx-binder "typeswitchExprCaseClause"
                    '((:text "variableBinding"))
                    :note "`case $v as T return E` — $v is visible in
                           the case's own resultExpr, so there is no
                           binding-expression exclusion. SPELLING
                           MEASURED (Fable review): the corpus writes
                           <variableBinding>v</> as the element's own
                           text — 129 occurrences, zero <varName> —
                           where the first draft guessed varName and
                           matched NOTHING, leaving every typeswitch
                           case variable unresolved and misfiled as
                           externally-supplied in the residue.")
   (make-xqx-binder "typeswitchExprDefaultClause"
                    '((:text "variableBinding")))
   (make-xqx-binder "countClause"
                    '((:varref-name "varRef"))
                    :note "`count $c` — visible to later clauses. The
                           corpus serialises the bound name as a
                           <varRef> CHILD (19 files, zero <varName>),
                           so the binding occurrence itself reads as a
                           variable REFERENCE; binding it here puts
                           the name in scope for that varRef's own
                           visit, which is what keeps the differential
                           from counting every count-clause as its own
                           failure.")
   (make-xqx-binder "catchClause"
                    '((:constant-names ("code" "description" "value"
                                        "module" "line-number"
                                        "column-number" "additional")))
                    :note "IMPLICIT binder (Fable review): try/catch
                           binds the seven err:* variables with no
                           varName child anywhere, so no enumeration
                           of name-carrying elements could find it —
                           167 corpus files, 49 err-prefixed
                           references, all misfiled :unbound-in-tree
                           until this row. PREFIX-BLINDNESS declared:
                           scope names are LOCAL names (the xqx:prefix
                           attribute is not read), so $err:code
                           matches by its local text `code', and a
                           same-named reference under a DIFFERENT
                           prefix would wrongly resolve. The corpus's
                           one $err:other (not an implicit variable)
                           stays correctly unresolved.")
   (make-xqx-binder "functionDecl"
                    '((:params "paramList"))
                    :note "parameters are visible in functionBody.")
   (make-xqx-binder "inlineFunctionExpr"
                    '((:params "paramList"))))
  "Every XQueryX element that extends the in-scope variable set.

   A DECLARED TABLE rather than a case in the walker, for the reason
   the whole arc exists: a binder missing from a walker is invisible,
   while a binder missing from a table is a row someone can look for.
   The corpus differential in test/context-accessors-test.lisp is what
   turns that from a hope into a measurement — an omitted binder shows
   up as unresolved variable references, not as silence.")

(defun xqx-binder-for (element-name)
  (find element-name +xqx-binders+ :key #'xqx-binder-element :test #'string=))

(defun %name-from-child-var-name (node arg)
  "ARG names a holder element whose <varName> child carries the name —
   forClauseItem/letClauseItem/quantifiedExprInClause via
   <typedVariableBinding>."
  (let* ((holder (el node arg))
         (vn (and holder (el holder "varName"))))
    (and vn (list (txt vn)))))

(defun %name-from-child-var-name-self (node arg)
  "ARG is a direct <varName>-ish child of NODE — groupingSpec."
  (let ((vn (el node arg)))
    (and vn (list (txt vn)))))

(defun %name-from-text (node arg)
  "ARG names a child carrying the name as its own TEXT —
   forClauseItem's <positionalVariableBinding>, and typeswitch's
   <variableBinding>."
  (let ((c (el node arg)))
    (and c (list (txt c)))))

(defun %names-from-text-children (node arg)
  "ARG names a holder whose every child carries a name as TEXT —
   <windowVars> (currentItem / positionalVariableBinding /
   previousItem / nextItem)."
  (let ((holder (el node arg)))
    (when holder
      (loop for c in (els holder)
            for v = (txt c)
            when (plusp (length v)) collect v))))

(defun %names-from-params (node arg)
  "ARG names a <paramList>; each <param> has a <varName>."
  (let ((pl (el node arg)))
    (when pl
      (loop for p in (els-named pl "param")
            for vn = (el p "varName")
            when vn collect (txt vn)))))

(defun %name-from-varref (node arg)
  "ARG names a child spelled as a <varRef> — countClause, whose
   BINDING is written in the reference shape. Measured: 24 corpus
   occurrences, zero <varName>."
  (let* ((vr (el node arg))
         (nm (and vr (el vr "name"))))
    (and nm (list (txt nm)))))

(defun %constant-names (node arg)
  "ARG is a literal name list — catchClause's implicit err:* set,
   which has no child element to read at all."
  (declare (ignore node))
  (copy-list arg))

(defparameter +xqx-name-shapes+
  (list (cons :child-var-name      #'%name-from-child-var-name)
        (cons :child-var-name-self #'%name-from-child-var-name-self)
        (cons :text                #'%name-from-text)
        (cons :text-children       #'%names-from-text-children)
        (cons :params              #'%names-from-params)
        (cons :varref-name         #'%name-from-varref)
        (cons :constant-names      #'%constant-names))
  "Shape keyword -> extractor.

   A DISPATCH TABLE rather than the ecase this started as, and for the
   same reason +XQX-BINDERS+ is a table: the shapes are data about the
   XQueryX vocabulary, and a reader looking for `how is a countClause
   binding spelled' should find a row, not a branch buried in a
   walker. The complexity ratchet is what forced the issue —
   %BINDER-NAMES reached CC 22 as shapes accumulated — but the
   refactor is the one the file's own argument already implied.")

(defun %binder-names (node binder)
  "The variable names NODE binds, per BINDER's NAMES-FROM shapes."
  (loop for (shape arg) in (xqx-binder-names-from binder)
        for extractor = (or (cdr (assoc shape +xqx-name-shapes+))
                            (error "no extractor for binder name shape ~S" shape))
        append (funcall extractor node arg)))

;;; ===================================================================
;;; Algebra :PROLOG — module-wide, one declaration site
;;; ===================================================================

(defun xqx-module-prolog (root)
  "The <prolog> of ROOT's module, or NIL. ROOT may be <module>,
   <mainModule> or <libraryModule>."
  (let ((module (cond ((string= (elt-name root) "module")
                       (or (el root "mainModule") (el root "libraryModule")))
                      ((member (elt-name root) '("mainModule" "libraryModule")
                               :test #'string=)
                       root)
                      (t nil))))
    (and module (el module "prolog"))))

(defun boundary-space-policy-of (root)
  "The module's boundary-space policy: :PRESERVE, :STRIP, or :DEFAULT.

   The simplest algebra in the table — one declaration site, module
   wide, no composition — and included precisely because a prototype
   that only exercised the hard case would not show that the easy ones
   collapse to a lookup.

   Returns :DEFAULT when undeclared, which §2.1.1 fixes as `strip`.
   The distinction is kept rather than folded because `declared strip`
   and `undeclared` are different facts about the query, and the whole
   arc turns on not conflating a declared answer with an absent one."
  (let* ((prolog (xqx-module-prolog root))
         (decl (and prolog (el prolog "boundarySpaceDecl"))))
    (if (null decl)
        :default
        (let ((mode (txt decl)))
          (cond ((search "preserve" mode) :preserve)
                ((search "strip" mode) :strip)
                (t :default))))))

;;; ===================================================================
;;; Algebra :LEXICAL — statically known namespaces
;;; ===================================================================

(defun %element-constructor-namespaces (node)
  "Prefix→URI bindings a direct element constructor declares on itself.

   This is the second declaration site Phase 0 found the translator
   dropping — recorded there as residue, reachable here because an
   accessor over the tree sees what the translator discarded.

   THE DECLARATIONS LIVE UNDER <attributeList>, NOT DIRECTLY ON THE
   CONSTRUCTOR, and this function looked in the wrong place until it
   was measured: **719 corpus occurrences, ALL under attributeList,
   ZERO as a direct child**. So the lexical half of
   STATICALLY-KNOWN-NAMESPACES-AT returned nothing, ever, and the
   scoping's claim that this accessor `closes the 7727ea4 residue by
   construction' was false — it closed nothing.

   It shipped through a build, a falsification round AND a full review
   because no cell exercised this accessor: 19 checks, none of them
   touching namespaces. That is the arc's own lesson landing on the
   arc — a claim nobody probed reads exactly like a claim that holds.
   The cells and the prefix differential in
   test/context-accessors-test.lisp exist so it cannot recur silently.

   Both the constructor itself and its attributeList are searched: the
   corpus is unanimous today, but a serialiser that put a declaration
   directly on the constructor would be within the XQueryX schema, and
   a reader of this function should not have to know which shape the
   corpus happens to use."
  (append (%namespace-declarations-in node)
          (let ((al (el node "attributeList")))
            (and al (%namespace-declarations-in al)))))

(defun %namespace-declarations-in (holder)
  "The (prefix . uri) pairs HOLDER's namespaceDeclaration children give.
   A default declaration (`xmlns=`) has no <prefix> child; it binds the
   empty prefix."
  (loop for nd in (els-named holder "namespaceDeclaration")
        for prefix = (el nd "prefix")
        for uri = (el nd "uri")
        when uri
          collect (cons (if prefix (txt prefix) "") (txt uri))))

(defparameter +xqx-predeclared-namespaces+
  (cl-xml-vocabularies/dom:standard-namespaces :xquery)
  "The :xquery rows of DOM's one table of standard namespaces (internal record of 2026-11-05
   S6): xml, xs, xsi, fn, math, map, array, err, local.

   The namespaces §2.1.1 PREDEFINES in every module's statically known
   namespaces, verbatim: `Some namespaces are predefined; additional
   namespaces can be added to the statically known namespaces by
   namespace declarations, schema imports, or module imports in a
   Prolog, by a module declaration, and by namespace declaration
   attributes in direct element constructors.'

   These are SEEDED into the accessor's initial namespace set rather
   than special-cased at the point of use. The first version listed
   the prefixes and reported them as a separate `:predeclared' kind of
   unresolved reference, which was a modelling error with a
   measurement consequence: 43,368 of 44,375 prefixed names in the
   corpus reported as unresolved-but-fine, drowning the 1,007 that
   actually needed classifying. A component the spec says is PRESENT
   should be present in the model, not excused at the boundary.")

(defparameter +xqx-prolog-namespace-sites+
  '(("namespaceDecl" "prefix"          "uri")
    ("schemaImport"  "namespacePrefix" "targetNamespace")
    ("moduleImport"  "namespacePrefix" "targetNamespace"))
  "The prolog elements that add to statically known namespaces, and
   the child names each spells its prefix and URI with.

   ALL FIVE SITES, and the count is the point. §2.1.1 names them
   verbatim — `namespace declarations, schema imports, or module
   imports in a Prolog, by a module declaration, and by namespace
   declaration attributes in direct element constructors' — and the
   first version of this accessor implemented TWO of them while
   quoting that sentence in its own docstring. The gap was invisible
   until the prefix differential's residue was classified rather than
   assumed external: only 3 of the top 12 unresolved prefixes were
   QT3-environment declared, and the other nine came through imports.

   NOTE THE SPELLINGS DIFFER. namespaceDecl and moduleDecl use
   <prefix>/<uri>; the two IMPORTS use
   <namespacePrefix>/<targetNamespace>. Measured — 494 schemaImport
   and 133 moduleImport occurrences carry a prefix — because guessing
   one spelling for all of them is exactly the error this file has
   already made twice.")

(defparameter +xqx-namespace-declaration-sites+
  '("namespaceDecl" "schemaImport" "moduleImport" "moduleDecl"
    "namespaceDeclaration")
  "EVERY XQueryX element this accessor treats as adding to statically
   known namespaces — the union of the prolog table above, moduleDecl,
   and the direct-constructor site.

   DECLARED SO A GUARD CAN CHECK IT AGAINST THE TABLE, and the reason
   is the arc's own thesis landing on the arc. Phase 1's
   context-table.lisp row for :statically-known-namespaces already
   listed all five of these in its :contributors column — correctly,
   from the spec. Phase 2's accessor, which exists to implement that
   row, consulted the corpus and my memory instead of the table and
   implemented TWO. The declared table was right the whole time and
   nothing compared the two artifacts.

   That comparison is now a cell (test/context-accessors-test.lisp),
   which is the cheapest possible closure of the class: a table row
   and an implementation that disagree about which elements matter
   should not both be able to pass.")

(defparameter +xqx-variable-declaration-sites+
  (append '("varDecl") (mapcar #'xqx-binder-element +xqx-binders+))
  "Every XQueryX element the VARIABLES accessor treats as declaring or
   binding variables: the module-wide prolog site plus the whole
   binder table. DERIVED from +XQX-BINDERS+ rather than written twice,
   so it cannot drift from the implementation; declared as a name so
   the table cross-check can reach it.")

;;; The table of what each accessor this file implements consults — one
;;; row per component, for the cross-check against Phase 1's contributors —
;;; is +ACCESSOR-IMPLEMENTED-SITES+ in test/context-accessors-test.lisp,
;;; beside the cell that reads it (decision of 2026-11-25, internal record of 2026-11-25): a new accessor
;;; here adds its row there.
(defun %prolog-namespaces (root)
  "Prefix→URI from every prolog declaration site, plus moduleDecl.

   moduleDecl is handled apart from the table because it is a sibling
   of the prolog rather than a child of it: a library module's
   `module namespace p = \"...\"` sits on the module element itself.

   Every URI through XQ:URI-LITERAL-VALUE, as the translator's
   MODULE-NAMESPACES reads the same sites (2026-10-08; taken as written
   until then, so a URI with edge whitespace was one namespace to the
   translator and another to this accessor). The module declaration's
   binding is MODULE-DECL-NAMESPACE's, the translator's one reading of it,
   since 2026-10-08 (this file's own %MODULE-DECL-NAMESPACE until then)."
  (let ((prolog (xqx-module-prolog root)))
    (append
     (when prolog
       (loop for (element prefix-child uri-child) in +xqx-prolog-namespace-sites+
             append (loop for d in (els-named prolog element)
                          for prefix = (el d prefix-child)
                          for uri = (el d uri-child)
                          when (and prefix uri)
                            collect (cons (txt prefix) (xq:uri-literal-value (txt uri))))))
     (module-decl-namespace root))))


;;; ===================================================================
;;; THE FOLD
;;; ===================================================================

(defparameter +xqx-binding-containers+
  '("forClause" "letClause" "windowClause" "groupByClause"
    "tumblingWindowClause" "slidingWindowClause" "quantifiedExpr"
    "windowStartCondition" "windowEndCondition")
  "Elements whose DESCENDANTS bind, and whose bindings must reach the
   container's own following siblings.

   MEASURED, not assumed. The first draft of the fold propagated
   bindings only from immediate children, and the known-good control
   showed `for $var in … where … return $var` resolving NOTHING: the
   binder is <forClauseItem>, a GRANDCHILD of <flworExpr>, so its
   binding never reached <whereClause>. A clause exports what its
   items bind.")

(defparameter +xqx-scope-boundaries+
  '("flworExpr" "quantifiedExpr"
    "typeswitchExprCaseClause" "typeswitchExprDefaultClause"
    "functionDecl" "inlineFunctionExpr" "catchClause")
  "Elements NOTHING escapes: a construct whose bindings are scoped to
   itself and are invisible to its following siblings.

   FOUND BY DIFFERENTIAL, 2026-08-26, against an independent
   reimplementation of this accessor as an xsl:accumulator stylesheet
   (arc: accumulator-scope-oracle). Two rows leaked before this list
   existed:

     (some $a in (1) satisfies 1, $a)      -- the trailing $a RESOLVED
     (function($p){1}, $p)                 -- the trailing $p RESOLVED

   because %EXPORTS treated `quantifiedExpr' as a binding CONTAINER
   (so it recursed and handed its clauses' names outward) and treated
   `inlineFunctionExpr'/`functionDecl' as BINDERS (so they handed
   their parameters outward). Both are scope boundaries: the names are
   real inside, invisible outside.

   WHY NO EXISTING INSTRUMENT COULD SEE THIS. The corpus differential
   asserts that every varRef RESOLVES, so it detects under-resolution
   only — a leak makes MORE references resolve and the rate go UP.
   This is [[feedback_one_sided_oracle]] with its prediction cashed:
   the defect lived in the direction the oracle rewards, and it took a
   second implementation, structured differently, to expose it. The
   corpus files that name it are the K-QuantExprWithout / inline-
   function / K-FunctionProlog out-of-scope negatives, which had been
   scored as agreements for as long as this accessor has existed.")

(defun %exports (node)
  "The variables NODE's subtree contributes to NODE's FOLLOWING
   siblings — a SYNTHESIZED attribute, bottom-up.

   This is the half the first draft was missing, and it sharpens the
   kill-criterion answer rather than merely fixing a bug. In-scope
   variables is not one attribute but TWO composed: an INHERITED one
   passed down (what is visible here) and a SYNTHESIZED one passed up
   (what this clause exports rightward). That is an attribute grammar
   in miniature — L-attributed, hence ONE-PASS EXPRESSIBLE, no values,
   no fixpoint, still a fixed-axis fold; but `ancestors and preceding
   siblings' understates it, because what a preceding sibling
   contributes is computed from that sibling's own descendants.
   NOTE: this implementation RECOMPUTES the synthesized half at each
   sibling boundary rather than threading it up the recursion — see
   the file header for why that is O(n · d) and why it changes
   nothing about the expressibility claim."
  (when (member (elt-name node) +xqx-scope-boundaries+ :test #'string=)
    ;; A scope boundary contributes NOTHING rightward, whatever it
    ;; binds or contains internally. Checked FIRST, because a node can
    ;; be a boundary AND a binder (inlineFunctionExpr binds its params)
    ;; or a boundary AND a container (quantifiedExpr holds its
    ;; clauses) -- and both of those were the leak.
    (return-from %exports '()))
  (let* ((binder (xqx-binder-for (elt-name node)))
         (own (if binder (%binder-names node binder) '()))
         (container-p (member (elt-name node) +xqx-binding-containers+
                              :test #'string=)))
    ;; A node may be BOTH — tumblingWindowClause binds its own window
    ;; variable AND contains the conditions that bind the item
    ;; variables. The first draft treated the two as exclusive
    ;; (`cond`), so a window clause exported its own variable and
    ;; swallowed its conditions' — which is what left every
    ;; s_curr / wENext / bSCur reference in the corpus unresolved.
    (append own
            (when container-p
              (loop for child in (els node)
                    ;; Recurse only through structural children.
                    ;; An ordinary EXPRESSION child must not export:
                    ;; a FLWOR nested inside a where-clause does not
                    ;; leak its variables to the outer clause list.
                    when (or (xqx-binder-for (elt-name child))
                             (member (elt-name child)
                                     +xqx-binding-containers+
                                     :test #'string=))
                      append (%exports child))))))

(defun %scope-after-binder (node scope)
  "SCOPE extended by everything NODE's subtree exports."
  (append (%exports node) scope))

(defun %scope-inside-binder (node child scope)
  "The scope CHILD of binder NODE should be visited with.

   This one function is where KILL CRITERION 1 lives. A binder's
   variables are visible to all of its children EXCEPT the child named
   by BINDING-EXPR — so the value depends on WHICH CHILD we descend
   into, and on nothing else. No values, no evaluation, one pass."
  (let ((binder (xqx-binder-for (elt-name node))))
    (cond ((null binder) scope)
          ((and (xqx-binder-binding-expr binder)
                (string= (elt-name child) (xqx-binder-binding-expr binder)))
           scope)                                   ; the exclusion
          (t (append (%binder-names node binder) scope)))))

(defun %shadowed-inside-binder (node child shadowed)
  "Names EXCLUDED on the path into CHILD — the binder's own names when
   CHILD is its binding expression.

   Tracked separately from SCOPE because the two answer different
   questions, and conflating them misreads the corpus. `for $folder in
   $folder/File` is REAL and occurs in the corpus: the inner reference
   is correctly out of scope here and refers to an OUTER $folder. An
   unresolved reference whose name is shadowed on the path is the
   exclusion rule WORKING, not failing — and without this distinction
   a differential counts those as accessor defects, which is precisely
   the misreading the first classification pass made."
  (let ((binder (xqx-binder-for (elt-name node))))
    (if (and binder
             (xqx-binder-binding-expr binder)
             (string= (elt-name child) (xqx-binder-binding-expr binder)))
        (append (%binder-names node binder) shadowed)
        shadowed)))

(defun walk-xqueryx-with-scope (node fn &key scope namespaces)
  "Call FN on every element at or below NODE with its in-scope
   variables and namespaces.

   FN is (lambda (node scope namespaces)). SCOPE is a list of
   variable-name strings, innermost first; NAMESPACES an alist of
   (prefix . uri).

   THE SHAPE IS THE ARGUMENT. One top-down pass; the accumulator is
   threaded left-to-right across siblings (so a binder is visible to
   its LATER siblings, which is what gives `let $a := 1, $b := $a` its
   meaning) and narrowed per-child on the way down (which is what
   keeps `let $x := $x` referring to an outer $x). Ancestors and
   preceding siblings, and nothing else — the definition of a
   fixed-axis fold."
  (labels ((visit (n scope ns shadowed)
             (funcall fn n scope ns shadowed)
             (let ((ns (append (%element-constructor-namespaces n) ns))
                   (running scope))
               (dolist (child (els n))
                 ;; The child sees: everything bound so far by earlier
                 ;; siblings (RUNNING), narrowed by N's own binding
                 ;; exclusion if N is a binder.
                 (visit child
                        (%scope-inside-binder n child running)
                        ns
                        (%shadowed-inside-binder n child shadowed))
                 ;; ...and later siblings additionally see whatever
                 ;; this child bound.
                 (setf running (%scope-after-binder child running))))))
    (visit node scope namespaces '())))

(defun prolog-variable-names (root)
  "Variables the module's prolog declares.

   MODULE-WIDE, not lexical: XQuery permits a prolog variable to be
   referenced before its declaration, so these are seeded into the
   fold's initial scope rather than accumulated positionally. This is
   the hybrid half of in-scope-variables — see the file header."
  (let ((prolog (xqx-module-prolog root)))
    (when prolog
      (loop for d in (els-named prolog "varDecl")
            for vn = (el d "varName")
            when vn collect (txt vn)))))

(defun in-scope-variables-at (root target)
  "The in-scope variable names at TARGET, an element in ROOT's tree.

   Returns the names as strings, innermost first, or :NOT-FOUND if
   TARGET is not in ROOT. The module-wide prolog variables are
   included per PROLOG-VARIABLE-NAMES."
  (let ((answer :not-found))
    (walk-xqueryx-with-scope
     root
     (lambda (node scope ns shadowed)
       (declare (ignore ns shadowed))
       (when (eq node target) (setf answer scope)))
     :scope (prolog-variable-names root)
     :namespaces (append (%prolog-namespaces root)
                         +xqx-predeclared-namespaces+))
    answer))

(defun statically-known-namespaces-at (root target)
  "The prefix→URI bindings in scope at TARGET, innermost first.

   Prolog `declare namespace` seeds the walk; direct element
   constructors extend it for their own subtrees, which is the
   lexical half §2.1.1 describes as `namespace declaration attributes
   in direct element constructors'."
  (let ((answer :not-found))
    (walk-xqueryx-with-scope
     root
     (lambda (node scope ns shadowed)
       (declare (ignore scope shadowed))
       (when (eq node target) (setf answer ns)))
     :scope (prolog-variable-names root)
     :namespaces (append (%prolog-namespaces root)
                         +xqx-predeclared-namespaces+))
    answer))

;;; ===================================================================
;;; The differential — variable references as a self-checking oracle
;;; ===================================================================

(defun unresolved-variable-references (root)
  "Every varRef in ROOT whose name is not in scope where it appears.

   THE ORACLE, AND IT NEEDS NO SAXON. A well-formed query references
   only variables that are in scope, so an accessor that is correct
   resolves every varRef in a corpus of valid queries. Each unresolved
   reference is therefore either a defect in this accessor, a missing
   row in +XQX-BINDERS+, or a genuine XPST0008 case the corpus
   includes on purpose — three outcomes a single number cannot
   distinguish, so this returns the REFERENCES rather than a count.

   Returns a list of (NAME KIND SCOPE), KIND being:

     :BINDING-EXPR-SHADOW — the name IS bound by an enclosing binder,
       but this reference sits inside that binder's own binding
       expression, so it correctly refers to an OUTER binding. The
       exclusion rule WORKING. `for $folder in $folder/File` is a real
       corpus shape, not a hypothetical.
     :UNBOUND-IN-TREE — nothing in this tree binds the name, so it is
       supplied externally (QT3 <param>, or a context item). Correct
       too, and the reason the deterministic signature is
       (environment document, tree, node) rather than (tree, node).

   NEITHER kind is an accessor defect on its own. A defect looks like
   :UNBOUND-IN-TREE for a name the tree DOES bind in an enclosing
   scope — which is what the differential in
   test/context-accessors-test.lisp isolates.

   DECLARED LIMIT (Fable review): this oracle is ONE-SIDED. It
   detects under-resolution only; an accessor whose scope includes
   too MUCH (a leak across sibling scopes, prefix-blind collision)
   makes the differential look BETTER, not worse. The permissive
   direction is pinned by the known-bad cells instead — the
   sibling-scope cell, the shadow cells, and the $err:other control —
   and any new binder row must bring a known-bad cell with it."
  (let ((bad '()))
    (walk-xqueryx-with-scope
     root
     (lambda (node scope ns shadowed)
       (declare (ignore ns))
       (when (string= (elt-name node) "varRef")
         (let* ((nm (el node "name"))
                (name (and nm (txt nm))))
           (when (and name (not (member name scope :test #'string=)))
             (push (list name
                         (if (member name shadowed :test #'string=)
                             :binding-expr-shadow
                             :unbound-in-tree)
                         scope)
                   bad)))))
     :scope (prolog-variable-names root)
     :namespaces (%prolog-namespaces root))
    (nreverse bad)))

;;; -------------------------------------------------------------------
;;; The prefix differential — the namespaces accessor's oracle
;;; -------------------------------------------------------------------


(defun unresolved-prefix-references (root)
  "Every prefixed name in ROOT whose prefix is not in scope there.

   THE SAME SELF-CHECKING SHAPE AS THE VARIABLE ORACLE, and the one
   this accessor lacked. A prefixed name is to namespaces what a
   varRef is to variables: a valid query uses only prefixes that are
   in scope, so a correct accessor resolves them all. The corpus
   carries 48,623 prefixed names across functionName, atomicType,
   nameTest, tagName, attributeName and others — a far denser probe
   than the 519 the variable oracle sees per file.

   Its absence is why %ELEMENT-CONSTRUCTOR-NAMESPACES could look in
   the wrong place through a build, a falsification round and a full
   review without anything noticing.

   Returns a list of (PREFIX KIND ELEMENT-NAME), KIND being:

     :UNDECLARED-IN-TREE — nothing in this tree binds the prefix, and
       it is not one §2.1.1 predefines. Supplied by the QT3
       <environment>'s <namespace> elements, the same external-input
       story the variable oracle has."
  (let ((bad '()))
    (walk-xqueryx-with-scope
     root
     (lambda (node scope ns shadowed)
       (declare (ignore scope shadowed))
       (let ((prefix (att node "prefix")))
         (when (and prefix (plusp (length prefix))
                    (not (assoc prefix ns :test #'string=)))
           (push (list prefix :undeclared-in-tree (elt-name node)) bad))))
     :scope (prolog-variable-names root)
     :namespaces (append (%prolog-namespaces root)
                         +xqx-predeclared-namespaces+))
    (nreverse bad)))

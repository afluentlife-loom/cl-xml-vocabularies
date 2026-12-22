;;;; context-table.lisp — the XQuery 3.1 evaluation context, declared.
;;;;
;;;; WHAT THIS IS. XQuery 3.1 §2.1.1 and §2.1.2 declare the static and
;;;; dynamic evaluation context as COMPONENT TABLES: 22 static
;;;; components plus 17 dynamic-additional ones, each a named question
;;;; an implementation must be able to answer. §2.1.2 makes the
;;;; relation between them explicit, verbatim:
;;;;
;;;;   "The dynamic context consists of all the components of the
;;;;    static context, and the additional components listed below."
;;;;
;;;; So this is ONE component set with a static/dynamic partition, not
;;;; two sets. This file transcribes that set as engine data and joins
;;;; each component to the code that carries it.
;;;;
;;;; WHY IT EXISTS. The knowledge in this table already existed in the
;;;; engine — spread across a struct docstring, a translator's prose
;;;; enumeration, and several `(or …)` fallbacks. Spread that way it
;;;; cannot be checked, and it drifted: see docs/xquery-context-scope.md
;;;; for the Phase 0 measurement, and the guard in
;;;; test/context-table-guard.lisp for what keeps this file honest.
;;;;
;;;; HOW IT WAS BUILT — this matters, and it is the arc's main result.
;;;; Phase 0 assembled a carrier census by pattern-matching NAMES in
;;;; the source (`defvar *…context…*`, `defstruct …context…`). That
;;;; census was wrong THREE times, each error inside the previous fix
;;;; (9 → 17 → 18 → 22+ components credited). Both directions of error
;;;; came from the one instrument choice: it credited
;;;; `*collation-table*` (a codepoint→weights hash — spelling matched,
;;;; concept did not) and missed `xpath-runtime` (the engine's actual
;;;; dynamic-context struct — concept matched, spelling did not).
;;;;
;;;;   A SEARCH FOR CARRIER-SHAPED NAMES CANNOT FIND A CARRIER THAT IS
;;;;   A FUNCTION.
;;;;
;;;; This table is therefore keyed on the SPEC'S component list and
;;;; JOINED to the code, never assembled from the code and diffed
;;;; against the spec. Every row carries a READER CITATION: the
;;;; file:line that actually READS the carrier at evaluation time. A
;;;; row without one is not a finding, and the guard enforces that.
;;;;
;;;; THE COUNTING RULE (stated BEFORE the walk, deliberately). Phase 0
;;;; produced two different answers from one body of evidence because
;;;; it never wrote down whether a hardcoded return counts as a
;;;; carrier: it credited `fn:default-collation`'s constant while not
;;;; crediting `fn:collection`'s declared "none configured", which is
;;;; the same evidence shape. The rule, applied uniformly here:
;;;;
;;;;   :FULL     — a store exists, something reads it, and the engine
;;;;               can represent every value the spec allows.
;;;;   :PARTIAL  — reads exist, but the representable range or the
;;;;               write path is narrower than the spec. The row must
;;;;               say WHAT is missing.
;;;;   :CONSTANT — the implementing function exists and returns a
;;;;               DECLARED answer, but consults no store and has no
;;;;               write path. A conformant answer, not a carrier.
;;;;   :ABSENT-DECLARED — the implementing function exists and
;;;;               declares the component unavailable (returns empty,
;;;;               or raises a specified error). Distinguished from
;;;;               :NONE because the engine has *decided*, and the
;;;;               decision is checkable.
;;;;   :NONE     — no implementing function, or one that ignores the
;;;;               component entirely.
;;;;
;;;; :CONSTANT and :ABSENT-DECLARED are the same evidence shape with
;;;; opposite polarity, and the rule keeps them together rather than
;;;; letting one be scored as modelled and the other as starved.
;;;;
;;;; NO TOTAL IS RECORDED HERE, on purpose. A count is what three
;;;; passes got wrong; the per-row evidence is what survived review.
;;;; Ask this table a question with CONTEXT-COMPONENTS-BY-COVERAGE
;;;; rather than quoting a number at it.

(in-package #:cl-xml-vocabularies/xquery)

;;; ===================================================================
;;; Row representation
;;; ===================================================================

(defstruct (context-carrier (:constructor make-context-carrier
                                (mechanism name reader-file reader-anchor
                                 &key note)))
  "One place a context component is held, and the place that READS it.

   READER-FILE/READER-ANCHOR are the citation: a read, not a definition.

   THE ANCHOR IS THE LINE'S OWN TEXT, not its NUMBER, and that changed
   on 2026-08-28 after line numbers red the gate THREE TIMES IN ONE
   SESSION — every time from ordinary edits ABOVE a citation in
   src/fn/uri-schemes.lisp, each costing a full gate cycle to relocate
   by hand.

   A number is the wrong anchor twice over. It goes stale on any edit
   above it, and when it does the guard can only guess the repair: it
   reports the NEAREST line naming the carrier, which is ambiguous
   wherever a carrier is cited twice — measured at 928ef2b, three of
   five suggested values were right and two were wrong, and taking
   them would have produced citations that still PASSED while pointing
   at the wrong occurrence.

   Text cannot do either. It survives edits elsewhere in the file, and
   when the cited line itself changes the guard says the FRAGMENT IS
   GONE rather than silently pointing somewhere else. Verified at
   conversion: all 43 cited lines are textually unique within their own
   file, so the anchor identifies exactly one site.
   The definition of a variable proves nothing — Phase 0 credited two
   carriers that nothing read (`xpath-runtime-variables`, write-only;
   `*document-base-uris*`, a different concept wearing the same name).
   Citing the reader is what makes a row falsifiable."
  (mechanism nil :type keyword)   ; :runtime-slot :struct-slot :special
                                  ; :ir-stamp :handler-registry
                                  ; :ambient-os :fixed-constant :ast-node
  (name nil :type string)
  (reader-file nil :type string)
  ;; The line's own TEXT, trimmed. See the docstring above for why this
  ;; is not a line number.
  (reader-anchor nil :type string)
  (note nil))

(defstruct (context-component (:constructor make-context-component
                                  (name spec-section kind algebra
                                   coverage &key contributors corpus-count
                                   carriers precedence static-errors
                                   oracle-status note)))
  "One §2.1.1 / §2.1.2 component, joined to the engine.

   ALGEBRA is how the component's value is DETERMINED, which is what
   an accessor over the XQueryX tree would have to implement:
     :PROLOG  — one declaration site, module-wide, no composition
     :LEXICAL — accumulates along an ancestor/preceding-sibling path;
                inner shadows outer. The only algebra with
                composition, and so the only one where a leak /
                starvation obligation can be derived structurally.
                Kill criterion 1 (is the composition expressible as a
                fixed-axis fold?) was ANSWERED BY MEASUREMENT in
                Phase 2 — see src/xquery/context-accessors.lisp's
                header: yes, qualified (an L-attributed inherited +
                synthesized pair, one-pass expressible), and the
                measurement moved three rows to :HYBRID below.
     :IMPORT  — not tree-derivable; needs an external input document
     :FOCUS   — a function of evaluation state, not of program text.
                Outside any accessor-over-the-tree model.
     :FIXED   — constant across one query run, supplied by the
                environment
     :HYBRID  — determined by TWO algebras at once: a MODULE-WIDE
                prolog declaration site (referencable before its
                declaration) unioned with a LEXICAL accumulation site.
                Added in Phase 2 by measurement for in-scope-variables
                (prolog varDecl ∪ binder fold); the Fable review then
                applied the same criterion to its two siblings, which
                the first reclassification changed without —
                statically-known-namespaces (prolog namespaceDecl ∪
                constructor xmlns) and default element/type namespace
                (prolog defaultNamespaceDecl ∪ constructor default
                xmlns) have the identical shape, and
                src/xquery/context-accessors.lisp implements the
                namespaces accessor exactly that way (module-wide
                seed, lexical extension). A component is :HYBRID iff
                it has BOTH kinds of declaration site; context item
                static type stays :LEXICAL because its
                expression-varying half is inference, not a second
                declaration site."
  (name nil :type keyword)
  (spec-section nil :type string)
  (kind nil :type keyword)        ; :static | :dynamic-additional
  (algebra nil :type keyword)
  (coverage nil :type keyword)    ; see THE COUNTING RULE above
  (contributors '() :type list)   ; XQueryX element names
  (corpus-count nil)              ; files in the 29,046-file corpus
  (carriers '() :type list)
  (precedence nil)                ; ORDERED chain when >1 carrier
  (static-errors '() :type list)
  (oracle-status nil :type (or null keyword))
  (note nil))

;;; ===================================================================
;;; §2.1.1 — the static context (22 components)
;;; ===================================================================

(defparameter +xquery-static-context-components+
  (list
   (make-context-component
    :xpath-1.0-compatibility-mode "2.1.1" :static :prolog :full
    :carriers (list (make-context-carrier
                     :special "*xpath-1.0-compat*"
                     "src/eval/eval.lisp"
                     "(if *xpath-1.0-compat*"
                     :note "read by COERCE-FN-ARG; set from XSLT
                            backwards-compatible scope via an IR stamp"))
    :note "XQuery fixes this component to false (§2.1.1). The engine
           carries it for the XSLT 1.0 BC path, which is a superset of
           what XQuery needs — full for the component's own range.
           RESIDUE (Fable review): nothing in src/xquery/ pins the
           special to NIL on XQuery entry, so an XQuery evaluation
           nested inside an XSLT backwards-compatible dynamic extent
           would inherit compat mode the spec fixes false. Unreachable
           today (no XQuery-under-BC path exists); becomes real the day
           fn:transform or xsl:evaluate grows an XQuery band.")

   (make-context-component
    :statically-known-namespaces "2.1.1" :static :hybrid :full
    :contributors '("namespaceDecl" "moduleDecl" "schemaImport"
                    "moduleImport" "namespaceDeclaration")
    :corpus-count 1731
    :carriers (list (make-context-carrier
                     :struct-slot "environment-namespace-bindings"
                     "src/eval/eval.lisp"
                     "(or (environment-namespace-bindings *environment*)"
                     :note "head of the chain")
                    (make-context-carrier
                     :special "*static-namespace-bindings*"
                     "src/dom/navigator.lisp"
                     "(or (cdr (assoc prefix *static-namespace-bindings* :test #'string=))"
                     :note "read by RESOLVE-NAME-TEST-PREFIX — every
                            component reader reads the special; the
                            eval.lisp:41 site is where it is BOUND,
                            which is a write, not the citation"))
    :precedence '("environment-namespace-bindings"
                  "*static-namespace-bindings*")
    :static-errors '(:xpst0081)
    :oracle-status :arbitrable
    :note "A CHAIN, not rival authorities: the binding sites are
           literally (or (environment-namespace-bindings env)
           nav:*static-namespace-bindings*). Direct-constructor
           xmlns= is a second declaration site the translator drops.")

   (make-context-component
    :default-element-type-namespace "2.1.1" :static :hybrid :full
    :contributors '("defaultNamespaceDecl" "namespaceDeclaration")
    :corpus-count 228
    :carriers (list (make-context-carrier
                     :special "*default-element-namespace*"
                     "src/dom/navigator.lisp"
                     "*default-element-namespace*))"
                     :note "read by NODE-TEST-MATCHES-P as the default
                            for unprefixed element tests; REBOUND (a
                            write) by the IR-stamp arm at
                            src/xquery/eval.lisp:148")
                    (make-context-carrier
                     :ir-stamp ":default-element-namespace"
                     "src/xquery/eval.lisp"
                     ";; The :DEFAULT-ELEMENT-NAMESPACE stamp is an XPath-IR head, and"
                     :note "the consuming arm of EVAL-FORM; declared at
                            ir-manifest.lisp:59, emitted by the XQueryX
                            translator from four sites and by the XSLT
                            compiler"))
    :oracle-status :arbitrable)

   (make-context-component
    :default-function-namespace "2.1.1" :static :prolog :partial
    :contributors '("defaultNamespaceDecl")
    :carriers (list (make-context-carrier
                     :struct-slot "environment-namespace-packages"
                     "src/eval/environment.lisp"
                     "(cdr (assoc prefix (environment-namespace-packages env)"
                     :note "read by ENV-RESOLVE-FUNCTION; the (NIL . …)
                            entry at environment.lisp:141-150 is
                            commented `default function namespace' in
                            the source itself"))
    :note "PARTIAL: fixed default, no prolog write path — a
           `declare default function namespace' cannot change it.
           Two Phase 0 passes filed this carrier as a NON-component.")

   (make-context-component
    :in-scope-schema-types "2.1.1" :static :import :partial
    :contributors '("schemaImport")
    :corpus-count 630
    :carriers (list (make-context-carrier
                     :special "*in-scope-schema-vocabularies*"
                     "src/eval/eval.lisp"
                     "(loop for vocab in *in-scope-schema-vocabularies*"
                     :note "read by FIND-IN-SCOPE-SCHEMA-TYPE; bound
                            from xsl:import-schema and the QT3 driver's
                            <schema> element"))
    :oracle-status :arbitrable
    :note "PARTIAL: reachable from XSLT and the QT3 driver, NOT from
           an XQuery prolog — the translator drops schemaImport's
           SCHEMA (its namespace PREFIX is bound since 2026-09-10,
           MODULE-NAMESPACES, so `s:T' resolves against whatever the
           driver or stylesheet imported). The engine is partially
           schema-aware; Phase 0's claim that it is not was false.")

   (make-context-component
    :in-scope-element-declarations "2.1.1" :static :import :partial
    :contributors '("schemaImport")
    :carriers (list (make-context-carrier
                     :struct-slot "xslt-stylesheet-imported-schemas"
                     "src/xslt/instructions.lisp"
                     "(t (xslt-stylesheet-imported-schemas compiled))))"
                     :note "read by VALIDATION-SCHEMAS — the unnamed
                            schema role's; a named role's comes from
                            its SCHEMA-ROLE-SCOPE (spec:xslt-40#multiple-schemas “Multiple Schemas”,
                            internal record of 2026-10-29) — which VALIDATE-CONSTRUCTED-
                            NODE-OR-FAIL hands to xsd:validate-instance"))
    :note "PARTIAL, and the asymmetry is with its own ATTRIBUTE
           sibling, not with types. xsd:FIND-ATTRIBUTE-DECLARATION
           exists (src/xslt/instructions.lisp:1267) and gives
           attribute declarations a by-name lookup; there is NO
           find-element-declaration anywhere in src/. So element
           declarations are reachable only by handing the whole
           imported-schema store to xsd:validate-instance. Found by the
           table's own guard: the first draft of this row asserted
           `no by-name lookup' for BOTH, and the citation check sent me
           to the line that disproved half of it.")

   (make-context-component
    :in-scope-attribute-declarations "2.1.1" :static :import :partial
    :contributors '("schemaImport")
    :carriers (list (make-context-carrier
                     :handler-registry "xsd:find-attribute-declaration"
                     "src/xslt/instructions.lisp"
                     "(let ((decl (xsd:find-attribute-declaration"
                     :note "a BY-NAME lookup, unlike the element side"))
    :note "PARTIAL for the same reach reason as its siblings (XSLT /
           QT3 only, no XQuery schemaImport path) — but UNLIKE the
           element side it HAS a by-name lookup,
           xsd:FIND-ATTRIBUTE-DECLARATION. The first draft's note here
           said `store, no by-name accessor', contradicting its own
           carrier one line up; the asymmetry is recorded on the
           element row.")

   (make-context-component
    :in-scope-variables "2.1.1" :static :hybrid :partial
    :contributors '("varDecl" "functionDecl")
    :corpus-count 792
    :carriers (list (make-context-carrier
                     :struct-slot "environment-variables"
                     "src/eval/environment.lisp"
                     "(let ((binding (assoc (name-symbol name) (environment-variables env)"
                     :note "read by ENV-LOOKUP-VARIABLE"))
    :static-errors '(:xpst0008 :xqst0049)
    :oracle-status :arbitrable
    :note "PARTIAL — NAME-SET ONLY. The spec's component maps an
           expanded QName to a TYPE (the variable's static type); the
           engine's alist maps a name to a VALUE. Phase 0 credited
           this component on the evidence of the value alist, which
           conflated it with variable-values (§2.1.2). They are
           different components and this engine models one of them.")

   (make-context-component
    :context-item-static-type "2.1.1" :static :lexical :partial
    :contributors '("contextItemDecl")
    :corpus-count 36
    :carriers (list (make-context-carrier
                     :struct-slot "xslt-template-context-item-type"
                     "src/xslt/instructions.lisp"
                     "(type (xslt-template-context-item-type tmpl)))"
                     :note "read by TEMPLATE-INVOCATION-CONTEXT")
                    (make-context-carrier
                     :struct-slot "deferred-typed-context-item-type"
                     "src/eval/eval.lisp"
                     "(deferred-typed-context-item-type ctx))"
                     :note "read by RESOLVE-CONTEXT-ITEM-CHECKS"))
    :note "PARTIAL: carried from xsl:global-context-item /
           xsl:context-item, NOT from an XQuery contextItemDecl (the
           translator drops it). Phase 0 credited no carrier at all
           for this component — a name-keyed census could not see it,
           because the carriers are named for XSLT constructs.")

   (make-context-component
    :statically-known-function-signatures "2.1.1" :static :import :partial
    :contributors '("functionDecl" "moduleImport")
    :corpus-count 2075
    :carriers (list (make-context-carrier
                     :struct-slot "environment-namespace-packages"
                     "src/eval/environment.lisp"
                     "(cdr (assoc prefix (environment-namespace-packages env)"
                     :note "ENV-RESOLVE-FUNCTION resolves built-ins —
                            the NAME half of the mapping only")
                    (make-context-carrier
                     :special "*fn-signatures*"
                     "src/fn/signatures.lisp"
                     "(dolist (entry *fn-signatures* table)"
                     :note "the SIGNATURE half: declared spec-text
                            sequence types, read via
                            ENSURE-FN-SIGNATURE-CACHE. Since internal record of 2026-11-05
                            S3 its rows are derived from F&O 3.1's
                            table (EVAL::INSTALL-DERIVED-FN-SIGNATURES)
                            but for XSLT's own two, and a typed function
                            test reads the derived tables first
                            (EVAL::%BUILTIN-ITEM-SIGNATURE, internal record of 2026-11-05
                            S3), reaching these rows only for an fn
                            name neither F&O table declares")
                    (make-context-carrier
                     :special "*user-functions*"
                     "src/xquery/eval.lisp"
                     "(cdr (assoc (function-registry-key name arity) *user-functions*"
                     :note "the declared-function lookup, keyed by
                            expanded QName and arity (FUNCTION-REGISTRY-KEY,
                            2026-10-07); registry built by EVAL-MODULE"))
    :static-errors '(:xpst0017)
    :oracle-status :arbitrable
    :note "PARTIAL, not full (Fable review): this component maps
           (QName, arity) to a SIGNATURE — types and annotations, not
           just callability. The signature half lives in
           *fn-signatures* (src/fn/signatures.lisp; derived from F&O
           3.1's table since internal record of 2026-11-05 S3, the 4.0 rows read from
           F&O 4.0's), and user-declared functions' types are not
           entered at all. The first draft cited only the name-resolution
           carriers, which are the NAMED-FUNCTIONS (§2.1.2) story —
           collapsing two components the spec keeps distinct.
           Algebra is :IMPORT, not :LEXICAL. Phase 0 classified it
           lexical on the assumption that inline functions extend it;
           §2.1.1 lists its sources as built-ins, current-module
           declarations, module imports and constructor functions, and
           an inline function extends IN-SCOPE VARIABLES with its
           parameters (§2.1.1, in-scope-variables). Nothing extends it
           lexically, so it is a module-wide lookup — which is why
           Phase 2 must NOT build a shadowing fold for it.")

   (make-context-component
    :statically-known-collations "2.1.1" :static :prolog :partial
    :carriers (list (make-context-carrier
                     :handler-registry "collation:parse-collation-uri"
                     "src/fn/sequences.lisp"
                     "(cl-xml-vocabularies/collation:parse-collation-uri collation)"
                     :note "consulted by fn:distinct-values / index-of /
                            max / min through REQUIRE-SUPPORTED-
                            COLLATION; the other ten doors reach it
                            through EFFECTIVE-COLLATION-STRENGTH ->
                            RESOLVE-COLLATION (2026-09-02)"))
    :note "PARTIAL: the recognised URI set is real, but several
           collation-sensitive consumers (declare (ignore collation)),
           so the component is read on some paths and not others.")

   (make-context-component
    :default-collation "2.1.1" :static :prolog :partial
    :contributors '("defaultCollationDecl")
    :corpus-count 20
    :carriers (list (make-context-carrier
                     :special "*default-collation*"
                     "src/collation/compare.lisp"
                     "(if *default-collation*"
                     :note "DEFAULT-COLLATION-URI reads the carrier for
                            fn:default-collation;
                            XPATH-VALUE-COMPARE's string arm and every
                            $collation door read it through
                            EFFECTIVE-COLLATION-STRENGTH")
                    (make-context-carrier
                     :ir-stamp ":default-collation"
                     "src/xquery/ast.lisp"
                     "(wrap :default-collation default-collation"
                     :note "MODULE-EXPRESSION-STAMP — the owner both
                            front ends call since 2026-10-08 — stamps a
                            module's DefaultCollationDecl around the
                            body and, through MODULE-DECLARATIONS, every
                            initializer and function body, exactly as
                            :default-element-namespace (re-anchored when
                            the translator's stamp helper was removed)"))
    :oracle-status :driver-gap
    :note "PARTIAL (2026-09-02, Arc 1 of the collation census —
           narrative/collations-2026-09.md): the carrier exists and is
           read on the comparison paths, and both program routes
           write it (since 2026-10-08 one stamp, placed for both by
           XQ:MAIN-MODULE-FORM; the PEG route's prolog entry until
           then). Still narrower than the spec: XQST0038 is raised
           only on the PEG route (the translator raises no static
           error, as its emptyOrderingDecl sibling records), a
           relative URI is resolved against the declared base URI only
           (not an undeclared module base), and the driver parses none
           of the corpus's 12 <collation> environments
           (docs/xquery-context-scope.md §4).")

   (make-context-component
    :construction-mode "2.1.1" :static :prolog :none
    :contributors '("constructionDecl")
    :corpus-count 78
    :note "No carrier of any kind: measured by searching for a store
           AND by asking what the constructors read. Constructed
           element nodes take a fixed type regardless of a declared
           preserve/strip.")

   (make-context-component
    :ordering-mode "2.1.1" :static :prolog :constant
    :contributors '("orderingModeDecl" "unorderedExpr" "orderedExpr")
    :corpus-count 33
    :carriers (list (make-context-carrier
                     :ast-node "unorderedExpr"
                     "src/xquery/xqueryx.lisp"
                     "(define-xqx \"unorderedExpr\" (n)"
                     :note "(define-xqx \"unorderedExpr\" (n) …) — translates
                            to its operand through
                            xq:ordering-mode-expression, the owner the
                            text reader's [135]/[136] call too (2026-10-07)"))
    :note "CONSTANT: the engine is always `ordered'. unordered{E}
           is a declared pass-through, which is a conformant answer
           (the spec permits an implementation to return items in any
           order, and document order is an allowed one). Recorded as
           a decision rather than a gap; the decision lives in
           xq:ordering-mode-expression, for both front ends. A second
           orderingModeDecl is XQST0065 since 2026-10-08
           (XQ:REFUSE-REPEATED-PROLOG-DECLARATIONS, :ordering-mode); the
           declared mode itself is still not acted on.")

   (make-context-component
    :default-order-for-empty-sequences "2.1.1" :static :prolog :full
    :contributors '("emptyOrderingDecl" "orderBySpec")
    :corpus-count 41
    :static-errors '(:xqst0069)
    :carriers (list (make-context-carrier
                     :special "*default-order-empty*"
                     "src/xquery/eval.lisp"
                     "(let* ((mode (or empty-order *default-order-empty*))"
                     :note "read by ORDER-KEY-LESS-P for any orderspec
                            carrying no `empty' modifier of its own")
                    (make-context-carrier
                     :ir-stamp ":default-order-empty"
                     "src/xquery/eval.lisp"
                     "((and (consp form) (eq (first form) :default-order-empty))"
                     :note "the EVAL-FORM arm that rebinds the special;
                            emitted by the XQueryX translator from the
                            three module-static-context sites. NOT in
                            +XPATH-IR-HEADS+ on purpose — that manifest
                            is the XPath core vocabulary and this head
                            is XQuery-only, like :FLWOR"))
    :oracle-status :arbitrable
    :note "FULL as of 2026-08-26; this row recorded the defect that
           produced the fix, and the history is kept because the SHAPE
           of it recurs. It was a THREE-WAY INCONSISTENCY:
             (a) ast.lisp documented the clause shape as
                 (expr [:asc|:desc] [:empty :greatest|:least]);
             (b) the XQueryX translator emitted only (expr :asc) /
                 (expr :desc), no :empty, and dropped emptyOrderingDecl
                 from the prolog outright;
             (c) PARSE-ORDER-SPEC matched only :desc and :asc and would
                 have ignored :empty if it had arrived.
           Behaviour was hardcoded in ORDER-LESS-P as `NIL is least',
           so `order by $x empty greatest' silently sorted empties
           LEAST — a docstring claiming a modifier no code honoured.
           Now: the translator emits :empty and stamps the declaration,
           PARSE-ORDER-SPEC returns it as a third value, and
           ORDER-KEY-LESS-P applies the empty/NaN rule before any type
           comparison. Arbitrated against QT3 prod/EmptyOrderDecl
           (XQuery band 10 pass / 8 fail → 16 / 2) and
           prod/OrderByClause (44 / 15 → 48 / 11); the twins for both
           sets were checked construct-by-construct against their
           source queries and are NOT poisoned the way
           prod-BoundarySpaceDecl's are.
           XQST0069 (two emptyOrderingDecls in one prolog) was the
           missing piece recorded here — first won, silently. RAISED
           since 2026-10-08 for both front ends by
           XQ:REFUSE-REPEATED-PROLOG-DECLARATIONS (:empty-order), and
           prod/EmptyOrderDecl's last two band failures pass.")

   (make-context-component
    :boundary-space-policy "2.1.1" :static :prolog :none
    :contributors '("boundarySpaceDecl")
    :corpus-count 0
    :oracle-status :poisoned-corpus
    :note "ORACLE IS POISONED — do not mark this row `no corpus case'.
           boundarySpaceDecl occurs in ZERO of 29,046 XQueryX files,
           but 27 twins exist under
           test/qt3tests/xqueryx/prod/prod-BoundarySpaceDecl/ whose
           SOURCE queries declare boundary-space and whose <xqx:prolog>
           is EMPTY: the W3C converter dropped the declaration, and
           only 2 cases are recorded in
           tools/xqx-conversion-failures.properties. Those twins
           TRANSLATE CLEANLY and assert the wrong thing. The set is in
           neither *qt3-implemented-sets* nor *qt3-xquery-band-sets*
           today; the moment it enters the band, corpus damage will
           present as engine failure. Remedy is exclusion or a
           text-parse fallback, NOT a coverage marker.")

   (make-context-component
    :copy-namespaces-mode "2.1.1" :static :prolog :partial
    :contributors '("copyNamespacesDecl")
    :corpus-count 56
    :carriers (list (make-context-carrier
                     :special "*copy-namespaces*"
                     "src/xslt/builder.lisp"
                     "(nav:sink-copy node :copy-namespaces *copy-namespaces*))"
                     :note "read by APPEND-COPY-OF, which hands it to
                            nav:sink-copy; bound by EXEC-COPY-OF from
                            xsl:copy-of/@copy-namespaces. Defined at
                            709, which is not the citation")
                    (make-context-carrier
                     :ir-stamp ":copy-namespaces"
                     "src/xquery/eval.lisp"
                     "((and (consp form) (eq (first form) :copy-namespaces))"
                     :note "the EVAL-FORM arm that binds
                            *COPY-NAMESPACES-MODE* from an XQuery prolog's
                            copyNamespacesDecl, placed for both front ends
                            by XQ:MODULE-EXPRESSION-STAMP; read by PE-EMIT
                            (2026-10-08). A second declaration is XQST0055
                            (XQ:REFUSE-REPEATED-PROLOG-DECLARATIONS)"))
    :note "PARTIAL — HALF THE COMPONENT. §2.1.1: the value `consists
           of two parts: preserve or no-preserve, AND inherit or
           no-inherit'. Since 2026-10-08 an XQuery prolog sets both, the
           IR carries both, and element constructors honour the preserve
           axis; the inherit axis is still not acted on (a copy always
           inherits) — the piece tree's scope walk has no boundary for
           one copied child (PE-EMIT's docstring).")

   (make-context-component
    :static-base-uri "2.1.1" :static :prolog :partial
    :contributors '("baseUriDecl")
    :corpus-count 91
    :carriers (list (make-context-carrier
                     :runtime-slot "xpath-runtime-xslt-base-uri"
                     "src/fn/uri-schemes.lisp"
                     "(let ((b (cl-xml-vocabularies/fn::xpath-runtime-xslt-base-uri"
                     :note "read by fn:static-base-uri")
                    (make-context-carrier
                     :ir-stamp ":static-base-uri"
                     "src/xquery/eval.lisp"
                     "((and (consp form) (eq (first form) :static-base-uri))"
                     :note "the EVAL-FORM arm that binds the runtime slot
                            above to the declared URI, made absolute by
                            DECLARED-STATIC-BASE-URI; placed for both
                            front ends by XQ:MODULE-EXPRESSION-STAMP
                            (2026-10-08). Constructed elements and
                            documents take it as their base-uri
                            (WITH-STATIC-BASE)"))
    :oracle-status :driver-gap
    :note "PARTIAL: fed from an XQuery prolog since 2026-10-08 (both
           front ends dropped baseUriDecl until then), and read by
           fn:static-base-uri, fn:resolve-uri, relative collations and
           the element and document constructors. Not yet read by
           module-import or schema-import location resolution, which
           happen outside the per-expression stamp. Like default
           collation, it also starves on the environment side — the
           corpus has 13 <static-base-uri> environments and the driver
           parses none, and the driver's external base is the set's
           directory, not its file (QT3 K2-BaseURIProlog-5). NOTE: dom:*document-base-uris* is NOT a
           carrier for this component; it holds the DATA-MODEL node
           property base-uri, a different question with the same name.")

   (make-context-component
    :statically-known-documents "2.1.1" :static :import :none
    :note "A STATIC TYPING component (a map from URI to the static
           type of fn:doc on that URI). This engine performs no static
           type inference, so there is nothing to carry. Absent BY
           DESIGN — the distinction this table exists to record.")

   (make-context-component
    :statically-known-collections "2.1.1" :static :import :none
    :note "Static typing, as for statically known documents. Absent by
           design. Distinct from AVAILABLE collections (§2.1.2), which
           IS carried.")

   (make-context-component
    :statically-known-default-collection-type "2.1.1" :static :import :none
    :note "Static typing. Absent by design; the spec's own default is
           item()*, which is what an engine with no inference behaves
           as anyway.")

   (make-context-component
    :statically-known-decimal-formats "2.1.1" :static :prolog :partial
    :contributors '("decimalFormatDecl")
    :corpus-count 52
    :carriers (list (make-context-carrier
                     :special "*decimal-formats-registry*"
                     "src/fn/format-number.lisp"
                     "(:method ((stylesheet t)) *decimal-formats-registry*))"
                     :note "DECIMAL-FORMATS-OF's default method — what
                            RESOLVE-DECIMAL-FORMAT reads when the XPath
                            runtime carries no XSLT package (bare XPath,
                            XQuery); inside a package the package's own
                            table answers instead (decimal formats are
                            package-local, 2026-09-05). xslt:transform
                            binds this to the principal's table. Defined
                            at 53, which is not the citation")
                    (make-context-carrier
                     :ir-stamp ":decimal-formats"
                     "src/xquery/eval.lisp"
                     "((and (consp form) (eq (first form) :decimal-formats))"
                     :note "the EVAL-FORM arm that binds the special above
                            to the module's declared formats
                            (DECIMAL-FORMATS-TABLE); placed for both front
                            ends by XQ:MODULE-EXPRESSION-STAMP and judged
                            by XQ:DECIMAL-FORMAT-DECLARATION(S) — XQST0097,
                            XQST0098, XQST0111, XQST0114 (2026-10-08)"))
    :oracle-status :arbitrable
    :note "PARTIAL: populated from a compiled stylesheet's
           xsl:decimal-format, and since 2026-10-08 from an XQuery
           decimalFormatDecl on both front ends (both dropped it until
           then). Still narrower than the spec where every setting is: a
           library module that declares no format carries no stamp and
           formats with its caller's (PROLOG-SETTINGS' recorded
           limitation)."))
  "XQuery 3.1 §2.1.1 static context components, joined to the engine.
   See the file header for THE COUNTING RULE and for why every row
   carries a reader citation rather than a definition site.")

;;; ===================================================================
;;; §2.1.2 — the dynamic context (17 additional components)
;;; ===================================================================

(defparameter +xquery-dynamic-context-components+
  (list
   (make-context-component
    :context-item "2.1.2" :dynamic-additional :focus :full
    :contributors '("contextItemExpr")
    :carriers (list (make-context-carrier
                     :runtime-slot "xpath-runtime-context-item"
                     "src/fn/runtime.lisp"
                     "`(xpath-runtime-context-item *xpath-runtime*))"
                     :note "read by the CONTEXT-ITEM accessor macro")
                    (make-context-carrier
                     :struct-slot "environment-context-item"
                     "src/eval/eval.lisp"
                     "\"Unwrap CTX (an ENVIRONMENT-CONTEXT-ITEM value) into the real"
                     :note "read via RESOLVE-CONTEXT-ITEM-CHECKS where
                            an absolute path needs the root; WRITTEN in
                            the same let as the runtime binding at
                            eval.lisp:7277-7283, which is the
                            both-channels site the note below cites"))
    :precedence :parallel
    :static-errors '(:xpdy0002)
    :oracle-status :arbitrable
    :note "THE ONE GENUINELY PARALLEL PAIR in the engine. Both
           channels are read by different consumers — eval.lisp:7261
           records QT3 reverse-003 as the proving bug. Every other
           multi-carrier component in this table is an (or …)
           precedence chain with a single authority. The distinction
           matters: a chain is a design, rival authorities are a
           latent divergence.")

   (make-context-component
    :context-position "2.1.2" :dynamic-additional :focus :full
    :carriers (list (make-context-carrier
                     :runtime-slot "xpath-runtime-context-position"
                     "src/fn/context.lisp"
                     "(xpath-runtime-context-position *xpath-runtime*))"
                     :note "read by fn:position"))
    :oracle-status :arbitrable)

   (make-context-component
    :context-size "2.1.2" :dynamic-additional :focus :full
    :carriers (list (make-context-carrier
                     :runtime-slot "xpath-runtime-context-size"
                     "src/fn/context.lisp"
                     "(let ((size (xpath-runtime-context-size *xpath-runtime*)))"
                     :note "read by fn:last"))
    :oracle-status :arbitrable)

   (make-context-component
    :variable-values "2.1.2" :dynamic-additional :focus :full
    :contributors '("varDecl")
    :carriers (list (make-context-carrier
                     :struct-slot "environment-variables"
                     "src/eval/environment.lisp"
                     "(let ((binding (assoc (name-symbol name) (environment-variables env)"
                     :note "read by ENV-LOOKUP-VARIABLE"))
    :oracle-status :arbitrable
    :note "The runtime struct ALSO has a `variables' slot, copied on
           every eval entry (eval.lisp:52) — but xpath-runtime-variables
           is WRITE-ONLY: clgrep across src/, test/ and tools/ finds it
           only as a package export (src/fn/package.lisp:44), with no
           reader anywhere. It is dead weight beside the
           self-documented dead `current-datetime' slot. Phase 0 called
           it a second carrier; a cell nothing reads is not a carrier,
           which is why this table cites readers and not definitions.")

   (make-context-component
    :named-functions "2.1.2" :dynamic-additional :fixed :full
    :contributors '("functionDecl")
    :carriers (list (make-context-carrier
                     :struct-slot "environment-namespace-packages"
                     "src/eval/environment.lisp"
                     "(cdr (assoc prefix (environment-namespace-packages env)"
                     :note "ENV-RESOLVE-FUNCTION")
                    (make-context-carrier
                     :handler-registry "lookup-named-function-as-item"
                     "src/eval/eval.lisp"
                     "(defun lookup-named-function-as-item (qname arity)"
                     :note "the fn:function-lookup hook"))
    :oracle-status :arbitrable)

   (make-context-component
    :current-datetime "2.1.2" :dynamic-additional :fixed :full
    :carriers (list (make-context-carrier
                     :special "*current-datetime-pin*"
                     "src/fn/datetime.lisp"
                     "(let ((cell *current-datetime-pin*))"
                     :note "read by ENSURE-CURRENT-DATETIME (for
                            fn:current-dateTime); the pin is what makes
                            repeated calls in one query stable, as
                            §2.1.2 requires. Defined at 177, which is
                            not the citation"))
    :oracle-status :arbitrable)

   (make-context-component
    :implicit-timezone "2.1.2" :dynamic-additional :fixed :full
    :carriers (list (make-context-carrier
                     :struct-slot "environment-implicit-timezone"
                     "src/eval/eval.lisp"
                     ":implicit-timezone (environment-implicit-timezone *environment*))"
                     :note "head of the chain: read once per evaluation
                            entry to seed the runtime slot")
                    (make-context-carrier
                     :runtime-slot "xpath-runtime-implicit-timezone"
                     "src/fn/datetime.lisp"
                     "(or (xpath-runtime-implicit-timezone *xpath-runtime*)"
                     :note "first arm of GET-IMPLICIT-TIMEZONE-MINUTES")
                    (make-context-carrier
                     :special "*default-implicit-timezone-minutes*"
                     "src/fn/datetime.lisp"
                     "*default-implicit-timezone-minutes*))"
                     :note "declared UTC-0 default, second arm"))
    :precedence '("environment-implicit-timezone"
                  "xpath-runtime-implicit-timezone"
                  "*default-implicit-timezone-minutes*")
    :oracle-status :arbitrable
    :note "A CHAIN with one authority — struct slot feeds the runtime
           slot at eval.lisp:53, and GET-IMPLICIT-TIMEZONE-MINUTES is
           literally (or runtime-slot declared-default). Phase 0 read
           this as two rival carriers; it is a documented fallback.
           PLACEMENT NOTE: the head of the chain is a spec-DYNAMIC
           component living in the engine's STATIC-CONTEXT struct,
           which is shared BY POINTER between sibling environments.
           Nothing is broken today; the table records it so a future
           writer to that slot cannot reach a sibling silently.")

   (make-context-component
    :default-language "2.1.2" :dynamic-additional :fixed :partial
    :carriers (list (make-context-carrier
                     :special "*default-language*"
                     "src/fn/context.lisp"
                     "(xt:make-typed-value :type :language :value *default-language*))"
                     :note "read by fn:default-language; \"en\" unless a
                            host binds another (the QT3 driver binds a
                            case's default-language dependency)"))
    :note "PARTIAL since internal record of 2026-11-09 S2 (2026-11-09), a CONSTANT before:
           the store exists and a host may write it, but only
           fn:default-language reads it. The format-* family's absent
           $language still means English (%FORMAT-DT-ENTRY,
           FN:|FORMAT-INTEGER|), where F&O 3.1 §9.8.4.8 and §4.6.1 say
           the default language from the dynamic context.")

   (make-context-component
    :default-calendar "2.1.2" :dynamic-additional :fixed :none
    :note "No implementing function and no store. The $calendar
           argument to the format-* family is accepted and explicitly
           ignored (src/fn/format-datetime.lisp:271-272) — an ignored
           parameter is not a carrier.")

   (make-context-component
    :default-place "2.1.2" :dynamic-additional :fixed :partial
    :carriers (list (make-context-carrier
                     :ambient-os "uiop:getenv"
                     "src/eval/tz.lisp"
                     "(let* ((tz (uiop:getenv \"TZ\"))"
                     :note "%TZ-DEFAULT-PLACE, for fn:civil-timezone with
                            no $place (spec:fn-40#func-civil-timezone “fn:civil-timezone”): $TZ as a zone
                            name or a POSIX TZ string")
                    (make-context-carrier
                     :special "*tz-localtime-file*"
                     "src/eval/tz.lisp"
                     "(t (let ((tzif (read-tzif *tz-localtime-file*)))"
                     :note "its second arm: the machine's zone file,
                            /etc/localtime; with neither, UTC — a reading
                            beyond the REC, warned of and refused under
                            DOM:*STRICT-READINGS* (TZ-F6)"))
    :note "PARTIAL: the machine's place is read (Cloud1 TZ, 2026-10-19;
           this row said :none until the PR #40 review, TZ-F7), but no
           host can set it — there is no dynamic-context slot or
           evaluation keyword, only the process environment — and the
           format-* family's $place still keeps its own table
           (FN::%APPLY-PLACE, src/fn/format-datetime.lisp), whose
           unrecognized place is the `us' names, not this one.")

   (make-context-component
    :available-documents "2.1.2" :dynamic-additional :fixed :full
    :carriers (list (make-context-carrier
                     :runtime-slot "xpath-runtime-document-resolver"
                     "src/fn/context.lisp"
                     "(let ((resolver (and *xpath-runtime* (xpath-runtime-document-resolver *xpath-runtime*))))"
                     :note "read by %RESOLVER-DOCUMENT, consulted FIRST
                            by RESOLVE-AND-PARSE-DOCUMENT and, in the
                            same order, by the dtd-validation door
                            (internal record of 2026-12-01); NIL means fall through to the
                            filesystem resolver")
                    (make-context-carrier
                     :special "*uri-resource-overrides*"
                     "src/fn/uri-schemes.lisp"
                     "(cdr (assoc uri *uri-resource-overrides* :test #'string=)))"
                     :note "read by %OVERRIDE-ENTRY, for URI-OVERRIDE
                            and RETRIEVE-RESOURCE; the QT3 driver's
                            uri-map channel, and since 2026-09-27 the
                            XSLT30 driver's catalog <resource>s and
                            offline mirror. Defined in runtime.lisp,
                            which is not the citation"))
    :oracle-status :arbitrable)

   (make-context-component
    :available-text-resources "2.1.2" :dynamic-additional :fixed :full
    :carriers (list (make-context-carrier
                     :special "*uri-resource-overrides*"
                     "src/fn/uri-schemes.lisp"
                     "(cdr (assoc uri *uri-resource-overrides* :test #'string=)))"
                     :note "read by %OVERRIDE-ENTRY on the
                            fn:unparsed-text path (RETRIEVE-RESOURCE),
                            which also takes a mirror entry's charset
                            as external encoding information"))
    :oracle-status :arbitrable)

   (make-context-component
    :available-collections "2.1.2" :dynamic-additional :fixed :full
    :carriers (list (make-context-carrier
                     :special "*available-collections*"
                     "src/fn/uri-schemes.lisp"
                     "(or (assoc uri *available-collections* :test #'string=)"
                     :note "read by %DECLARED-COLLECTION for fn:collection:
                            a DECLARED collection's sources, retrieved as
                            documents — under the URI as written, or
                            absolutized against the static base")
                    (make-context-carrier
                     :handler-registry "dispatch-uri-collection"
                     "src/fn/uri-schemes.lisp"
                     "(multiple-value-bind (members found) (dispatch-uri-collection listed)"
                     :note "read by fn:collection for a URI whose scheme
                            has a handler — the handler's answer as it
                            stands when it maps a collection (its FOUND,
                            internal record of 2026-11-27 R6); an unmapped URI is FODC0002"))
    :oracle-status :arbitrable
    :note "The corpus has ~5 <collection> environments and the driver
           parsed none — a tenth environment child kind that Phase 0's
           nine-name list missed by assuming its own completeness.
           Closed 2026-09-27 (xsl:merge): the XSLT30 driver's
           CASE-COLLECTIONS binds *AVAILABLE-COLLECTIONS* per case.")

   (make-context-component
    :default-collection "2.1.2" :dynamic-additional :fixed :absent-declared
    :carriers (list (make-context-carrier
                     :fixed-constant "fn:|collection|"
                     "src/fn/uri-schemes.lisp"
                     "(defun fn:|collection| (&optional uri options)"
                     :note "no-arg branch raises err:FODC0002 — no
                            default collection is configured"))
    :static-errors '(:fodc0002)
    :note "ABSENT-DECLARED, not NONE: the engine has decided and says
           so. Until 2026-10-07 fn:collection returned EMPTY where its
           sibling fn:uri-collection RAISED FODC0002 for the same
           situation; both now answer absent (narrative
           qt3-frontier-2026-10; QT3 collection-901/903).")

   (make-context-component
    :available-uri-collections "2.1.2" :dynamic-additional :fixed :full
    :carriers (list (make-context-carrier
                     :handler-registry "dispatch-uri-collection"
                     "src/fn/uri-schemes.lisp"
                     "(dispatch-uri-collection uri)     ; the scheme's handler"
                     :note "read by fn:uri-collection through
                            %COLLECTION-MEMBER-URIS — the SAME registry
                            that serves available collections, after
                            the declared ones and before a schemeless
                            URI's file: glob (each row cites its own
                            read)")
                    (make-context-carrier
                     :special "*available-collections*"
                     "src/fn/uri-schemes.lisp"
                     "(or (cdr (assoc uri *available-collections* :test #'string=))"
                     :note "read by %COLLECTION-MEMBER-URIS: a declared
                            collection's member URIs, first"))
    :note "Phase 0 asserted this component had `no carrier of any kind'
           on the strength of a direct search. The carrier is a
           FUNCTION, which is precisely what a name-keyed search cannot
           see — the false negative that cost that census its sign-off.")

   (make-context-component
    :default-uri-collection "2.1.2" :dynamic-additional :fixed :absent-declared
    :carriers (list (make-context-carrier
                     :fixed-constant "fn:|uri-collection|"
                     "src/fn/uri-schemes.lisp"
                     "(defun fn:|uri-collection| (&optional uri options)"
                     :note "no-arg branch raises err:FODC0002"))
    :static-errors '(:fodc0002))

   (make-context-component
    :environment-variables "2.1.2" :dynamic-additional :fixed :full
    :carriers (list (make-context-carrier
                     :special "*environment-variables*"
                     "src/fn/context.lisp"
                     "(t (cdr (assoc n *environment-variables* :test #'string=))))))"
                     :note "fn:environment-variable when a host binds
                            the set (the QT3 driver binds QTTEST,
                            QTTEST2, QTTESTEMPTY); untrusted code
                            (DOM:*TRUST-ENVIRONMENT* NIL) sees none
                            (decision of 2026-11-15, internal record of 2026-11-15)")
                    (make-context-carrier
                     :ambient-os "process-environment-value"
                     "src/fn/context.lisp"
                     "((eq *environment-variables* :process) (process-environment-value n))"
                     :note "fn:environment-variable under the default
                            :PROCESS — the spec's own suggested POSIX
                            implementation: the process's HOST:POSIX-ENVIRON
                            entry for the name exactly as listed, the list
                            fn:available-environment-variables reads (no
                            longer uiop:getenv, whose Windows lookup ignores
                            case; internal record of 2026-12-16); trusted code only (decision
                            519)"))
    :oracle-status :arbitrable))
  "XQuery 3.1 §2.1.2 dynamic context components — the ones ADDITIONAL
   to the static context, per §2.1.2's containment sentence.")

(defparameter +xquery-context-components+
  (append +xquery-static-context-components+
          +xquery-dynamic-context-components+)
  "All 39 declared components. No summary count of what is carried is
   published here on purpose — see the file header.")

;;; ===================================================================
;;; Queries
;;; ===================================================================

(defun context-component (name)
  "The row for NAME, or NIL."
  (find name +xquery-context-components+ :key #'context-component-name))

(defun context-components-by-coverage (coverage)
  "Every row whose coverage is COVERAGE — :full :partial :constant
   :absent-declared :none. Ask the table this rather than quoting a
   total at it; a total is what three Phase 0 passes got wrong."
  (remove coverage +xquery-context-components+
          :key #'context-component-coverage :test-not #'eq))

(defun context-components-by-algebra (algebra)
  "Every row determined by ALGEBRA — :prolog :lexical :import :focus
   :fixed. Phase 2's accessors are organised by this column: :FOCUS is
   a function of evaluation state and is outside any
   accessor-over-the-tree model, and :LEXICAL is the only algebra with
   composition."
  (remove algebra +xquery-context-components+
          :key #'context-component-algebra :test-not #'eq))

(defun context-components-with-carriers ()
  "Rows that name at least one carrier — i.e. rows the agreement guard
   can check against the running engine."
  (remove-if #'null +xquery-context-components+
             :key #'context-component-carriers))

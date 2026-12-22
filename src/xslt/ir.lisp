;;;; ir.lisp — XSLT IR data structures, one per XSLT 3.0 §5.7 instruction
;;;; (an undeclared § here is XSLT 3.0's).
;;;;
;;;; The stylesheet is compiled into this IR at load time; transforms
;;;; just walk it. Instructions are keyword-tagged cons cells (like the
;;;; XPath IR) so they're easy to match on in instructions.lisp.
;;;;
;;;; Instruction forms (M1 subset):
;;;;   (:literal-result-element namespace-uri local-name attrs children)
;;;;   (:text string)
;;;;   (:value-of xpath-ir separator?)
;;;;   (:value-of-body body separator?)  -- body form (§5.5.3, no select)
;;;;   (:apply-templates select-ir mode)
;;;;   (:copy use-sets ns-flags select-ir . body)
;;;;                                — xsl:copy (shallow; SELECT-IR nil
;;;;                                  unless @select is present)
;;;;   (:copy-of select-ir)         — xsl:copy-of (deep)
;;;;   (:sequence body)             — xsl:sequence / sequence constructor group
;;;;
;;;; An attribute in a literal-result-element:
;;;;   (:attribute-constant ns local value)   — static attribute
;;;;   (:attribute-avt ns local template-ir)  — attribute value template (M2)

(in-package #:cl-xml-vocabularies/xslt)

(defparameter +xslt-ir-heads+
  '(;; --- Text and values -------------------------------------------
    (:text                    :instruction "Literal text; one-segment text value template.")
    (:tvt                     :instruction "Text value template (XSLT 3.0 §5.8): segments alternate strings and (:expr ir).")
    (:value-of                :instruction "xsl:value-of with @select.")
    (:value-of-body           :instruction "xsl:value-of over a sequence constructor (§5.5.3, no @select).")
    (:disable-escaping        :instruction "xsl:text / xsl:value-of with disable-output-escaping=yes (§26.2): the one inner instruction, its text marked.")
    (:cdata                   :instruction "xsl:text / xsl:value-of with an XSLT 4.0 cdata attribute (spec:xslt-40#generating-cdata “Generating CDATA Sections”): its AVT (NIL for yes), the one inner instruction, its text a CDATA request.")
    (:xsl-sequence            :instruction "xsl:sequence.")
    (:xsl-sequence-as         :instruction "xsl:sequence with an XSLT 4.0 as attribute (spec:xslt-40#constructing-sequences “The xsl:sequence Instruction”): the sequence type, the body (the select's (:xsl-sequence ir) or the sequence constructor); its result coerced.")
    (:sequence              :instruction "A sequence constructor group.")
    (:fork                    :instruction "xsl:fork (§16.1); unstreamed, a sequence.")
    ;; --- Template dispatch -----------------------------------------
    (:apply-templates         :instruction "xsl:apply-templates.")
    (:apply-imports           :instruction "xsl:apply-imports.")
    (:next-match              :instruction "xsl:next-match.")
    (:call-template           :instruction "xsl:call-template.")
    (:template-param          :internal    "xsl:param marker split off at compile time; reaching the executor is an internal error.")
    ;; --- Copying and construction ----------------------------------
    (:copy                    :instruction "xsl:copy (shallow).")
    (:copy-of                 :instruction "xsl:copy-of (deep).")
    (:literal-result-element  :instruction "A literal result element with its attributes and children.")
    (:xsl-element             :instruction "xsl:element.")
    (:xsl-attribute           :instruction "xsl:attribute.")
    (:xsl-comment             :instruction "xsl:comment.")
    (:xsl-pi                  :instruction "xsl:processing-instruction.")
    (:xsl-namespace           :instruction "xsl:namespace.")
    (:document                :instruction "xsl:document.")
    (:map                     :instruction "xsl:map.")
    (:map-entry               :instruction "xsl:map-entry.")
    (:array                   :instruction "xsl:array (spec:xslt-40#array-construction “Array Construction”): for-each, select, body.")
    (:array-member            :instruction "xsl:array-member (spec:xslt-40#array-construction “Array Construction”): select, body; a JNode.")
    ;; --- Control ---------------------------------------------------
    (:if                      :instruction "xsl:if.")
    (:choose                  :instruction "xsl:choose with its when/otherwise arms.")
    (:switch                  :instruction "xsl:switch (spec:xslt-40#xsl-switch “Conditional Processing with xsl:switch”): selector, collation, xsl:choose's arms.")
    (:for-each                :instruction "xsl:for-each.")
    (:for-each-group          :instruction "xsl:for-each-group.")
    (:perform-sort            :instruction "xsl:perform-sort.")
    (:merge                   :instruction "xsl:merge (§15): merge sources, keys, and the xsl:merge-action.")
    (:iterate                 :instruction "xsl:iterate (§14.1).")
    (:break                   :instruction "xsl:break.")
    (:next-iteration          :instruction "xsl:next-iteration.")
    (:try                     :instruction "xsl:try / xsl:catch (XSLT 3.0 §8.3 Try/Catch).")
    (:where-populated         :instruction "xsl:where-populated.")
    (:conditional-content     :instruction "xsl:on-empty / xsl:on-non-empty host (§10.3.1); its arms are the two heads below.")
    (:on-empty                :conditional-content-arm "xsl:on-empty, held inside :conditional-content; never dispatched at top level.")
    (:on-non-empty            :conditional-content-arm "xsl:on-non-empty, held inside :conditional-content; never dispatched at top level.")
    ;; --- Variables and evaluation ----------------------------------
    (:variable                :instruction "xsl:variable; scoped by execute-body across siblings.")
    (:evaluate                :instruction "xsl:evaluate (§10.4).")
    ;; --- Output and diagnostics ------------------------------------
    (:xsl-number              :instruction "xsl:number.")
    (:analyze-string          :instruction "xsl:analyze-string.")
    (:xsl-message             :instruction "xsl:message.")
    (:xsl-assert              :instruction "xsl:assert.")
    (:result-document         :instruction "xsl:result-document (§25).")
    (:source-document         :instruction "xsl:source-document (§18.1).")
    ;; --- Static context --------------------------------------------
    (:schema-role             :instruction "An element with [xsl:]schema-role (spec:xslt-40#multiple-schemas “Multiple Schemas”): its SCHEMA-ROLE-SCOPE, the one inner instruction, run with that role's schemas in scope.")
    ;; --- Extension seam --------------------------------------------
    (:extension-instruction-unavailable
                              :instruction "An unimplemented extension instruction with no xsl:fallback; XTDE1450 at run time (XSLT 3.0 §24.2.3)."))
  "The XSLT IR head vocabulary, declared — the XSLT half of what
   src/eval/ir-manifest.lisp declares for XPath, and for the same
   reason: a head set that exists only as the keys of one CASE is
   enough for an interpreter and not enough for anything that must
   walk the IR TOTALLY (the streamability analysis, an emitter, a
   pass). Measured 2026-09-17: %EXECUTE-INSTRUCTION dispatched 43
   heads and streamability.lisp's own list declared 45, and nothing
   compared them; they agreed by luck. Now streamability derives its
   list from here and tools/ir-manifest-conformance.lisp holds this
   list equal to the dispatch.

   Each entry is (HEAD KIND DOC). KIND is :instruction (dispatched by
   %EXECUTE-INSTRUCTION), :internal (dispatched, only to raise), or
   :conditional-content-arm (lives inside :conditional-content and
   is never a top-level arm). Every kind except the last must appear
   in the dispatch; the last must not.")

(defparameter +xslt-ir-escape+
  '((:text . :none) (:tvt . :none) (:value-of . :none) (:value-of-body . :none) (:disable-escaping . :none) (:cdata . :none)
    (:xsl-sequence . :none) (:xsl-sequence-as . :none) (:sequence . :none) (:fork . :none)
    ;; Template dispatch carries xsl:with-param into the callee's
    ;; frame, and tunnel parameters further down: the binding door.
    (:apply-templates . :binds) (:apply-imports . :binds) (:next-match . :binds)
    (:call-template . :binds) (:template-param . :binds)
    (:copy . :none) (:copy-of . :none) (:literal-result-element . :none)
    (:xsl-element . :none) (:xsl-attribute . :none) (:xsl-comment . :none)
    (:xsl-pi . :none) (:xsl-namespace . :none) (:document . :none)
    ;; xsl:map / xsl:map-entry build persistent values.
    (:map . :persists) (:map-entry . :persists)
    ;; …and xsl:array / xsl:array-member (spec:xslt-40#array-construction “Array Construction”, X40b)
    (:array . :persists) (:array-member . :persists)
    (:if . :none) (:choose . :none) (:switch . :none) (:for-each . :none) (:for-each-group . :none)
    (:perform-sort . :none) (:merge . :none)
    ;; xsl:iterate's params live across iterations; next-iteration rebinds them.
    (:iterate . :binds) (:break . :none) (:next-iteration . :binds)
    (:try . :none) (:where-populated . :none)
    (:conditional-content . :none) (:on-empty . :none) (:on-non-empty . :none)
    ;; The variable door — and its temporary tree, when it has content.
    (:variable . :binds)
    ;; xsl:evaluate binds with-param into the dynamic expression, and
    ;; is besides the interpreter door the compiled tier refuses.
    (:evaluate . :binds)
    (:xsl-number . :none) (:analyze-string . :none)
    ;; Sinks and registries outside the result flow.
    (:xsl-message . :registers) (:result-document . :registers)
    (:xsl-assert . :none) (:source-document . :none) (:schema-role . :none)
    (:extension-instruction-unavailable . :none))
  "HEAD → escape class (see +IR-ESCAPE-CLASSES+ in src/eval/ir-manifest.lisp)
   for every head of +XSLT-IR-HEADS+: how a value produced under the
   instruction can outlive the evaluation that produced it. The
   :binds, :persists and :registers rows are the XSLT escape doors;
   tools/ir-manifest-conformance.lisp holds this table total against
   the manifest. Declared 2026-09-17.")

(defstruct xslt-accumulator
  "One xsl:accumulator declaration. INITIAL-VALUE and each rule's
   VALUE are (:xpath ir) / (:rtf body) sources for
   evaluate-binding-source — the same shapes xsl:variable compiles
   to, deliberately: an accumulator rule IS a variable binding whose
   scope is the walk."
  ;; The accumulator's IDENTITY: the symbol EQNAME:NAME-SYMBOL interns
  ;; for its expanded name (phase B review, 2026-08-23). It was a
  ;; `uri|local` STRING with `:type string` — the one typed name slot
  ;; in this file, and so the one that refused a symbol outright when
  ;; the resolver moved.
  (name nil :type (or null string symbol))
  (initial-value nil)
  (as-type nil)
  ;; XSLT 3.0 §18.2.9: streamable="yes" — the declaration of intent
  ;; src/xslt/streamability.lisp holds to its guarantee (XTSE3430).
  (streamable nil)
  ;; List of (compiled-pattern phase source) — phase :start or :end;
  ;; LAST declared matching rule wins, per the template-rule shape.
  (rules nil :type list))

(cl-xml-vocabularies/records:define-record xslt-stylesheet
  "Compiled XSLT stylesheet.

   TEMPLATES is the list of match-bearing templates, dispatched
   through TEMPLATE-TABLE. NAMED-TEMPLATES is the name→template map
   used by xsl:call-template (templates may have BOTH match= and
   name=, in which case they appear in both).

   GLOBALS is the list of top-level xsl:variable / xsl:param
   declarations as (:global kind name source) triples, evaluated at
   transform time with the source document as context."
  (templates nil :type list)
  (template-table nil)
  (named-templates nil)
  (globals nil :type list)
  ;; (name . value) for every `xsl:param static="yes"`, resolved at
  ;; COMPILE time — the caller's value if supplied, else the
  ;; declaration's own select.
  ;;
  ;; A static parameter is not only a compile-time switch: it is also
  ;; an ordinary global variable, and its runtime value is the static
  ;; one (§3.5 @settled-before-use). Kept here because that value is settled before the
  ;; globals are evaluated and cannot be re-derived from the
  ;; declaration afterwards — the caller's override lives nowhere else.
  (static-params nil :type list)
  (strip-rules nil :type list)          ; (:strip|:preserve name-test specificity precedence), declaration order
  ;; XSLT 3.0 §4.4.1 input-type-annotations on the principal
  ;; stylesheet module: :strip, :preserve or :unspecified (the
  ;; default). :strip strips every source document's annotations
  ;; before the transform reads it (see TRANSFORM's call of
  ;; NAV:STRIP-INPUT-ANNOTATIONS); the other two leave them.
  (input-type-annotations :unspecified :type keyword)
  (key-decls nil :type list)            ; list of XSLT-KEY
  (user-functions nil)                  ; hash-table: "prefix:local" → xslt-function
  (attribute-sets nil)                  ; hash-table: "qname" → LIST of xslt-attribute-set, §10.2 merge order
  (output-spec nil)                     ; xslt-output-spec or NIL
  ;; XSLT 3.0 §26: the NAMED output definitions — `xsl:output name=`
  ;; declarations merged per name, keyed by the name's identity
  ;; symbol — which an xsl:result-document selects with format=
  ;; (§25.1). Until 2026-09-16 a named declaration was merged INTO the
  ;; unnamed definition, so `<xsl:output name="t" method="text"/>'
  ;; silently made the principal result text.
  (named-output-specs nil)              ; hash-table: name-symbol → xslt-output-spec
  (character-maps nil)                  ; hash-table: "qname" → xslt-character-map
  ;; XSLT 3.0 §2.3.3 @default-initial-mode: "If no initial mode is supplied explicitly, then
  ;; the initial mode is that named in the default-mode attribute of
  ;; the (explicit or implicit) xsl:package element of the top-level
  ;; package or in the absence of such an attribute, the unnamed
  ;; mode." The ROOT element's default-mode as a dispatch key, or NIL.
  ;; Unused until 2026-09-05 (the slot existed, nothing filled it).
  (default-mode nil)
  ;; §3.5.3's declared-modes: T for an explicit xsl:package unless it
  ;; says declared-modes="no"; NIL for an implicit package (an
  ;; xsl:stylesheet root), where "modes can be implicitly declared as
  ;; in previous XSLT versions". Read by the initial-mode eligibility
  ;; check (§2.3.3's @last-tier last tier).
  (declared-modes-p nil)
  (source-document nil)
  ;; Namespaces declared on xsl:stylesheet that should propagate to
  ;; the result tree's literal result elements per spec §11.1, minus
  ;; the xsl: namespace itself, anything listed in
  ;; exclude-result-prefixes (including the special token "#all" or
  ;; "#default"), and anything listed in extension-element-prefixes.
  ;; Each entry is a cons (prefix-string . uri-string); empty prefix
  ;; (default-namespace declaration) is allowed only when not also
  ;; the literal result element's own namespace, but STP's
  ;; add-extra-namespace handles the redundant-decl case during
  ;; serialization.
  (result-namespaces nil :type list)
  ;; xsl:import-schema results (schema-aware slice 2): a list of
  ;; xsd:xsd-vocabulary structs, one per imported target namespace,
  ;; each carrying its element/type tables and an xsd-registry
  ;; parented at the built-ins. Slice 3's validator and slice 4's
  ;; typed matching consult these; nothing else does yet.
  (imported-schemas nil :type list)
  ;; The XSD:*VOCABULARY-SCOPE* the compilation ran under — every
  ;; vocabulary its xsl:import-schema declarations (and their xs:import
  ;; / xs:include reach) walked, keyed by namespace URI, the
  ;; stylesheet's OWN (XSLT 3.0 §3.14). The transform rebinds it so
  ;; run-time lookups see what the compile saw, whatever other
  ;; stylesheets were compiled in between (2026-09-06).
  (schema-scope nil)
  ;; THE TRANSFORMATION'S SCHEMA REGISTRY as this package sees it (internal record of 2026-12-05
  ;; C2): every schema component set imported into this package or into a
  ;; package it uses, transitively, as (VOCABULARY . DOCUMENTS) — DOCUMENTS
  ;; the identities of the schema documents walked into it
  ;; (SCHEMA-DOCUMENT-IDENTITY). One name in one XSD symbol space is one
  ;; component across the packages of a stylesheet (XSLT 3.0 §3.15
  ;; Importing Schema Components), so a using package merges this list
  ;; (PROCESS-USE-PACKAGE), takes the vocabulary a used package walked from
  ;; the same document rather than walking it again, and refuses a
  ;; same-named component from a different document (XTSE0220). Validation
  ;; reads the principal's (VALIDATION-SCHEMAS).
  (schema-registry nil :type list)
  ;; xsl:accumulator declarations (XSLT 3.0 §18.2): "uri|local" →
  ;; xslt-accumulator. Values are computed lazily per document by
  ;; src/xslt/accumulators.lisp.
  (accumulators nil)
  ;; XSLT 3.0 §3.5 @package-identity packages. NAME/VERSION identify this compiled unit
  ;; in the package library; VISIBILITY records what each component
  ;; may cross a package boundary as: "kind|name" → :public :private
  ;; :final :abstract :hidden. Components declared without an
  ;; explicit visibility are PRIVATE (§3.5.2), which is why the map
  ;; is consulted rather than defaulted to public.
  (package-name nil)
  (package-version nil)
  (visibility nil)
  ;; spec:xslt-40#named-types-in-packages “Named Types in Packages”: ((URI . LOCAL) . EXPANDED)
  ;; for every named item type of this package, EXPANDED the CANONICAL-AS-
  ;; TYPE string with every name in it read here, since `the
  ;; intepretation of any type name is always defined entirely by the
  ;; package in which the type is declared'. Which cross is VISIBILITY's
  ;; ("item-type" . name symbol) entry (X41b-4, 2026-10-17).
  (item-types nil :type list)
  ;; xsl:global-context-item (S1 remainder, 2026-08-21): the merged,
  ;; consistency-checked declaration (XTSE3087) across every module in
  ;; this package — NIL/:REQUIRED when the stylesheet never declares
  ;; one, matching the spec's default. GLOBAL-CONTEXT-ITEM-TYPE is a
  ;; parsed sequence type or NIL (no `as`); GLOBAL-CONTEXT-ITEM-USE is
  ;; :REQUIRED, :OPTIONAL, or :ABSENT.
  (global-context-item-type nil)
  ;; :OPTIONAL when nothing is declared — "if the xsl:global-context-item
  ;; element is omitted, then there may or may not be a global context
  ;; item" (XSLT 3.0 §declaring-global-context-item); :REQUIRED only for
  ;; an explicit use="required" (was the default until 2026-09-10, which
  ;; would have made every library package look as if it required one).
  (global-context-item-use :optional)
  ;; …and its as= as written (canonical, trimmed), or NIL: what the global
  ;; context item is converted to by the function conversion rules
  ;; (COERCE-SUPPLIED-PARAM-FOR-AS reads an as= string), XSLT 3.0 §3.5.6
  ;; Declaring the Global Context Item: `it must conform to the required
  ;; type, after conversion (if necessary) using the function conversion
  ;; rules' (internal record of 2026-12-05 C4).
  (global-context-item-as nil)
  ;; Every prefix→URI declaration found anywhere in the stylesheet
  ;; document, for resolving name-test prefixes in XPath expressions
  ;; and match patterns. Distinct from RESULT-NAMESPACES above, which
  ;; is deliberately FILTERED for output (no xsl:, no excluded
  ;; prefixes) — a prefix excluded from the result tree is still a
  ;; perfectly good prefix to write `foo:bar` with.
  ;;
  ;; Collected document-wide rather than per-expression: XPath's
  ;; static context is per-expression in the spec, and this engine
  ;; does not carry the declaring element down to the name test. The
  ;; over-approximation can only turn XPST0081 into a match, never a
  ;; correct match into an error — the safe direction, given the
  ;; alternative is refusing stylesheets that work.
  (static-namespaces nil :type list)
  ;; xsl:namespace-alias (§11.1.4): hash table mapping
  ;; stylesheet-URI → (cons result-URI result-prefix). When a literal
  ;; result element or attribute carries the stylesheet-URI, the URI
  ;; is substituted at emission. Empty-string URI represents the
  ;; "#default" pseudo-prefix (no namespace).
  (namespace-aliases (make-hash-table :test 'equal))
  ;; xsl:decimal-format (§5.4 / F&O §4.7.3): hash table mapping
  ;; QName-string-or-NIL → fn:decimal-format. The key NIL stands for
  ;; the "default decimal-format" (no name attribute), which fn:format-
  ;; number consults when called without an explicit format name.
  ;;
  ;; Stores fn:decimal-format instances directly (the fn module owns
  ;; the canonical decimal-format struct; the xslt compiler populates
  ;; it). transform/transform-prepared exposes this registry via the
  ;; xpath-context :decimal-formats key so fn:format-number can resolve
  ;; named formats without an XSLT-layer round-trip.
  (decimal-formats (make-hash-table :test 'equal))
  ;; xsl:mode declarations (XSLT 3.0 §6.6) — hash table mapping
  ;; mode-keyword → xslt-mode-policy. The key :default stands for the
  ;; default mode (xsl:mode with no @name). apply-template-to-node
  ;; consults this when no user template matches, branching on the
  ;; declared on-no-match policy instead of always falling through to
  ;; apply-builtin-template.
  (modes (make-hash-table :test 'eq))
  ;; IR cons → (module-uri line . column) — source-location-2026-08.
  ;; The SAME table COMPILE-STATE-INSTRUCTION-LOCATIONS built during
  ;; compile, carried over rather than copied (COMPILE-STYLESHEET's
  ;; MAKE-XSLT-STYLESHEET call). Read at xsl:catch time via CTX's
  ;; PRINCIPAL-STYLESHEET (never the per-template rebound one) for
  ;; $err:module/$err:line-number/$err:column-number. A miss —
  ;; *CURRENT-INSTRUCTION* not found — is the designed empty-sequence
  ;; degradation, not an error.
  (instruction-locations (make-hash-table :test 'eq))
  ;; XSLT 3.0 §14.2.1 / §14.2.2: the invocation IR nodes inside a
  ;; declared-streamable construct (MARK-GROUP-CLEARING-INVOCATIONS), an
  ;; EQ table, or NIL when the stylesheet has none — so EXEC-INVOCATION
  ;; costs one slot read where nothing streams (2026-10-05; a global
  ;; weak, synchronized table cost the perf-ratchet's xslt-params 4.5%).
  (group-clearing-invocations nil)
  ;; The static base URI the compilation ran under, as the pathname
  ;; TRANSFORM binds for the run (STYLESHEET-MODULE-PATHNAME, or the
  ;; caller's :base-uri), or NIL when the stylesheet had none. XSLT 3.0
  ;; §5.3.1: "the static base URI of an expression in the stylesheet is
  ;; the base URI of the containing element in the stylesheet" — so a
  ;; PREPARED transform reads it here. Until 2026-10-11 TRANSFORM-PREPARED
  ;; took the SOURCE document's base instead, or the working directory
  ;; (XT-Speedo xquery-lexer-test: unparsed-text('xqdoc-display1.xqy')
  ;; beside the stylesheet, FOUT1170).
  (module-base nil)
  ;; The DOM:READING-PROFILE the stylesheet was compiled under (COMPILE-STYLESHEET's
  ;; :readings, or the one in force), or NIL: none asked for. A prepared run keeps it and
  ;; refuses another (DOM:READINGS-FOR-DOOR; internal record of 2026-12-09, decision of 2026-12-06): the readings are
  ;; decided when the stylesheet is compiled.
  (reading-profile nil))

(defmethod cl-xml-vocabularies/fn::decimal-formats-of ((stylesheet xslt-stylesheet))
  "A package's own decimal formats — see the generic in
   src/fn/format-number.lisp: fn:format-number inside a used package's
   component reads that package's declarations, not the principal's
   (use-package-101, override-misc-006)."
  (xslt-stylesheet-decimal-formats stylesheet))

(defun %copy-ir-instance (instance)
  "A fresh instance of INSTANCE's class sharing every bound slot's value —
   COPY-STRUCTURE for the IR types that are classes (internal record of 2026-11-21: their
   COPY- functions keep the defstructs' copiers' surface)."
  (let* ((class (class-of instance))
         (copy (allocate-instance class)))
    (dolist (slot (host:class-slots class) copy)
      (let ((name (host:slot-definition-name slot)))
        (when (slot-boundp instance name)
          (setf (slot-value copy name) (slot-value instance name)))))))

(defclass xslt-mode-policy ()
  ((name :initarg :name :initform :default :accessor xslt-mode-policy-name)
   (on-no-match :initarg :on-no-match :initform :default ; absent: the 2.0 built-in rule (= §6.7's @text-only-copy-default text-only-copy default)
                :accessor xslt-mode-policy-on-no-match)
   (on-multiple-match :initarg :on-multiple-match :initform :use-last
                      :accessor xslt-mode-policy-on-multiple-match)
   (warning-on-no-match :initarg :warning-on-no-match :initform nil
                        :accessor xslt-mode-policy-warning-on-no-match)
   (warning-on-multiple-match :initarg :warning-on-multiple-match :initform nil
                              :accessor xslt-mode-policy-warning-on-multiple-match)
   (typed :initarg :typed :initform :unspecified :accessor xslt-mode-policy-typed)
   (use-accumulators :initarg :use-accumulators :initform :unspecified
                     :accessor xslt-mode-policy-use-accumulators)
   (streamable :initarg :streamable :initform nil :accessor xslt-mode-policy-streamable)
   (copy-namespaces :initarg :copy-namespaces :initform t :accessor xslt-mode-policy-copy-namespaces)
   (as-type :initarg :as-type :initform nil :accessor xslt-mode-policy-as-type)
   ;; AS-TYPE's as= plan (internal record of 2026-12-16), set with it: the mode's result door
   ;; reads it with no lookup by AS-TYPE
   (as-plan :initarg :as-plan :initform nil :accessor xslt-mode-policy-as-plan))
  (:documentation
   "A compiled xsl:mode definition (XSLT 3.0 §6.6.1 — every
   declaration of one name folds into ONE definition). NAME = mode
   keyword (or :default). ON-NO-MATCH is one of :shallow-copy /
   :deep-copy / :text-only-copy / :deep-skip / :shallow-skip / :fail,
   or :DEFAULT for an absent attribute — the XSLT 2.0 built-in rules
   (APPLY-BUILTIN-TEMPLATE), which §6.7 @names-text-only-copy names text-only-copy. Until
   2026-09-03 the absent case and shallow-skip shared one keyword, so
   shallow-skip emitted text. ON-MULTIPLE-MATCH is :use-last
   (default — recover quietly) or :fail. Warnings are advisory; we
   honour the boolean flags but don't yet route them to a logger.

   TYPED is §6.6.3's attribute: :yes / :no / :strict / :lax /
   :unspecified (the default) — XTTE3100 is raised when a mode with
   :yes, :strict or :lax is applied to an untyped element or
   attribute. USE-ACCUMULATORS is §18.2.2's set for the initial match
   selection: :UNSPECIFIED (no declaration of the mode gave the
   attribute — read as EVERY accumulator, see
   INITIAL-SELECTION-ACCUMULATORS for the suite's three-way reading),
   NIL (an explicit empty attribute: none), :ALL, or a list of
   accumulator name symbols. STREAMABLE is recorded for the conflict
   check only; this processor does not stream.

   XSLT 4.0 (2026-10-12; read only at effective version 4.0 or later):
   ON-NO-MATCH may be :shallow-copy-all; COPY-NAMESPACES, T by default,
   is the copy-namespaces the built-in xsl:copy / xsl:copy-of of
   shallow-copy, shallow-copy-all and deep-copy takes (spec:xslt-40#declaring-modes “Declaring Modes”:
   `this attribute determines the effective value of the
   copy-namespaces attribute on the implicit xsl:copy or xsl:copy-of
   instruction in the built-in template rule'). AS-TYPE is the mode's
   result type (spec:xslt-40#mode-result-type “Declaring the Result Type of a Mode”), a
   canonical as= string, NIL for an absent attribute (item()*).

   A class, not a structure (internal record of 2026-11-21, decision of 2026-11-20): its slot list
   still churns, and a slot added to a class reloads into a warm image.
   MAKE-XSLT-MODE-POLICY, COPY-XSLT-MODE-POLICY and XSLT-MODE-POLICY-P
   keep the defstruct's surface."))

(defun make-xslt-mode-policy (&rest initargs)
  "The defstruct's keyword constructor: a slot's keyword is its initarg,
   an absent one the slot's initform (see MAKE-XSLT-OUTPUT-SPEC)."
  (apply #'make-instance 'xslt-mode-policy initargs))

(defun copy-xslt-mode-policy (policy)
  "The defstruct's copier: a fresh instance sharing every slot value."
  (check-type policy xslt-mode-policy)
  (%copy-ir-instance policy))

(defun xslt-mode-policy-p (object)
  "The defstruct's predicate."
  (typep object 'xslt-mode-policy))

(defstruct xslt-character-map
  "A compiled `xsl:character-map` (XSLT 3.0 §26.1). MAPPINGS is a list of
   `(input-char . replacement-string)` pairs from xsl:output-character
   children. USE-MAPS names other character-maps to chain BEFORE this
   one — the serializer flattens the chain into a single map at the
   point of first use, later entries overriding earlier ones."
  (name nil)
  (mappings nil :type list)
  (use-maps nil :type list))

(defclass xslt-output-spec ()
  ((method :initarg :method :initform :xml :accessor xslt-output-spec-method) ; :xml | :html | :xhtml | :text
   (encoding :initarg :encoding :initform "UTF-8" :accessor xslt-output-spec-encoding)
   (omit-xml-declaration :initarg :omit-xml-declaration :initform nil ; T suppresses <?xml ...?>
                         :accessor xslt-output-spec-omit-xml-declaration)
   (standalone :initarg :standalone :initform nil ; :yes | :no | nil (= omit)
               :accessor xslt-output-spec-standalone)
   (indent :initarg :indent :initform nil ; T requests pretty-printed output
           :accessor xslt-output-spec-indent)
   (version :initarg :version :initform nil ; typically "1.0" or "5.0" for html
            :accessor xslt-output-spec-version)
   (doctype-public :initarg :doctype-public :initform nil :accessor xslt-output-spec-doctype-public)
   (doctype-system :initarg :doctype-system :initform nil :accessor xslt-output-spec-doctype-system)
   (media-type :initarg :media-type :initform nil :accessor xslt-output-spec-media-type)
   (cdata-section-elements :initarg :cdata-section-elements :initform nil :type list ; list of local-name strings
                           :accessor xslt-output-spec-cdata-section-elements)
   (use-character-maps :initarg :use-character-maps :initform nil :type list ; list of character-map names
                       :accessor xslt-output-spec-use-character-maps)
   (include-content-type :initarg :include-content-type :initform t
                         :accessor xslt-output-spec-include-content-type)
   ;; Serialization 3.1 §2 / XSLT 3.0 §26.1: the string inserted as a
   ;; text node between adjacent items of the raw result when a result
   ;; tree is built by sequence normalization; NIL = absent (a single
   ;; space between adjacent ATOMIC values only). Parsed 2026-09-06.
   (item-separator :initarg :item-separator :initform nil :accessor xslt-output-spec-item-separator)
   ;; The JSON output method's own parameters (Serialization 3.1 §9.1.16
   ;; and Serialization 3.1 §9.1.17) and XSLT 3.0 §25.1's build-tree — :YES / :NO /
   ;; NIL for "the method's default" (no for json and adaptive, yes
   ;; otherwise). Added 2026-09-16 (json-serialization arc).
   (json-node-output-method :initarg :json-node-output-method :initform :xml ; :xml | :xhtml | :html | :text
                            :accessor xslt-output-spec-json-node-output-method)
   (allow-duplicate-names :initarg :allow-duplicate-names :initform nil
                          :accessor xslt-output-spec-allow-duplicate-names)
   (build-tree :initarg :build-tree :initform nil :accessor xslt-output-spec-build-tree)
   ;; Serialization 3.1 §7.4.1: the requested HTML version is html-version
   ;; when present, else version — a decimal as written ("5", "5.0",
   ;; "5.00" all name 5.0); Serialization 3.1 §7.4.6 and Serialization
   ;; 3.1 §6.1.7 write `<!DOCTYPE html>' for 5.0 with no doctype
   ;; identifiers. Serialization 3.1 §3: byte-order-mark, U+FEFF first
   ;; when the encoding has one. Both added 2026-09-16 (html5-doctype-bom).
   (html-version :initarg :html-version :initform nil :accessor xslt-output-spec-html-version)
   (byte-order-mark :initarg :byte-order-mark :initform nil :accessor xslt-output-spec-byte-order-mark)
   ;; spec:ser-40#XML_INDENT-UNIT “XML Output Method: indent-unit” indent-unit, spec:ser-40#XML_INDENT-ATTRIBUTES “XML Output Method: indent-attributes”
   ;; indent-attributes and spec:ser-40#XML_LINE-ENDING “XML Output Method: line-ending” line-ending (X40a, 2026-10-16): the unit and line end as
   ;; DOM's owners read them (%SERIALIZATION-INDENT-UNIT, -LINE-ENDING), NIL
   ;; for absent; indent-attributes a boolean the serializer may honour and
   ;; does not (`the serializer may output any attribute of an element on
   ;; a separate line').
   (indent-unit :initarg :indent-unit :initform nil :accessor xslt-output-spec-indent-unit)
   (line-ending :initarg :line-ending :initform nil :accessor xslt-output-spec-line-ending)
   (indent-attributes :initarg :indent-attributes :initform nil
                      :accessor xslt-output-spec-indent-attributes)
   ;; spec:ser-40#JSON_ESCAPE-SOLIDUS “JSON Output Method: escape-solidus” escape-solidus (X40a-3, 2026-10-16): XSLT
   ;; 4.0's xsl:output `The default value is yes'
   (escape-solidus :initarg :escape-solidus :initform t :accessor xslt-output-spec-escape-solidus)
   ;; spec:ser-40#id-json-lines “JSON Lines” / spec:ser-40#JSON_JSON-LINES “JSON Output Method: json-lines” json-lines (X40a-4, 2026-10-16)
   (json-lines :initarg :json-lines :initform nil :accessor xslt-output-spec-json-lines)
   ;; spec:ser-40#XML_CANONICAL “XML Output Method: canonical” / spec:ser-40#XHTML_CANONICAL “XHTML Output Method: canonical” / spec:ser-40#JSON_CANONICAL “JSON Output Method: canonical” canonical (X40a-5)
   (canonical :initarg :canonical :initform nil :accessor xslt-output-spec-canonical)
   ;; spec:ser-40#CSV_SEPARATOR “CSV Output Method: csv-separator” csv-separator, spec:ser-40#CSV_QUOTE-CHARACTER “CSV Output Method: csv-quote-character”
   ;; csv-quote-character (each a string as written, NIL for the default;
   ;; SERIALIZE-CSV-ITEMS judges the domain) and spec:ser-40#CSV_HEADER “CSV Output Method: csv-header”
   ;; csv-header, a boolean (afl-q5 Q5C, 2026-10-18; section 10.2.x
   ;; before the draft of 13 October 2026 renumbered them)
   (csv-separator :initarg :csv-separator :initform nil :accessor xslt-output-spec-csv-separator)
   (csv-quote-character :initarg :csv-quote-character :initform nil
                        :accessor xslt-output-spec-csv-quote-character)
   (csv-header :initarg :csv-header :initform nil :accessor xslt-output-spec-csv-header)
   ;; The last slot-less parameters (2026-09-16, slotless-serialization-
   ;; parameters arc). escape-uri-attributes: Serialization 3.1 §7.4.12 /
   ;; Serialization 3.1 §6.1.13, default yes (XSLT 3.0 §26 @indent-default-yes). normalization-form:
   ;; Serialization 3.1 §5.1.9, a form name or NIL for none.
   ;; suppress-indentation: Serialization 3.1 §7.4.3, a list of
   ;; (uri . local) pairs. undeclare-prefixes: Serialization 3.1 §5.1.8,
   ;; carried, not yet written (XML 1.1 output is not produced).
   ;; character-map-entries: the inline character map a parameter
   ;; document supplies (Serialization 3.1 §3.1), an alist char → string.
   ;; XSLT 3.0 §26 @default-output-method: "The default output method is used if the selected
   ;; output definition does not include a method attribute" — chosen
   ;; from the result tree at serialization (%DEFAULT-OUTPUT-METHOD).
   ;; METHOD's :xml initform cannot tell "absent" from "xml"; this bit
   ;; can (2026-09-16).
   (method-declared :initarg :method-declared :initform nil :accessor xslt-output-spec-method-declared)
   (escape-uri-attributes :initarg :escape-uri-attributes :initform t
                          :accessor xslt-output-spec-escape-uri-attributes)
   (normalization-form :initarg :normalization-form :initform nil
                       :accessor xslt-output-spec-normalization-form)
   (suppress-indentation :initarg :suppress-indentation :initform nil :type list
                         :accessor xslt-output-spec-suppress-indentation)
   (undeclare-prefixes :initarg :undeclare-prefixes :initform nil
                       :accessor xslt-output-spec-undeclare-prefixes)
   (character-map-entries :initarg :character-map-entries :initform nil :type list
                          :accessor xslt-output-spec-character-map-entries)
   ;; The PACKAGE that declared this output definition, when it was
   ;; selected by an xsl:result-document running in that package's scope
   ;; (EXEC-RESULT-DOCUMENT's format lookup): its use-character-maps name
   ;; THAT package's maps (use-package-108: a library's `with-maps' names
   ;; the library's `cm', which the principal does not have). NIL: the
   ;; running stylesheet's. Added 2026-09-26.
   (owner :initarg :owner :initform nil :accessor xslt-output-spec-owner)
   ;; The serialization attributes this definition ACTUALLY DECLARED, by
   ;; local name — what OUTPUT-SPEC-FROM-READER's reader answered for.
   ;; MERGE-OUTPUT-SPEC picks by this set rather than by "the slot differs
   ;; from the default", which cannot tell an explicit `no' on a boolean
   ;; from an absent attribute: output-0308 merges two definitions where
   ;; the HIGHER import precedence says undeclare-prefixes="no" and the
   ;; lower says "yes", and the higher was invisible (2026-09-23). Every
   ;; boolean parameter had the same disease; nothing read them in a way
   ;; that could tell.
   (declared :initarg :declared :initform nil :type list :accessor xslt-output-spec-declared))
  (:documentation
   "Parsed `xsl:output` declaration (XSLT 2.0 §20 @xsl-output-declaration). We collect a flat bag of
   options at compile time; the serializer consults them when writing
   out the result tree. Unknown / unimplemented options are silently
   retained so future serializers can honour them without churning
   the compiler.

   Defaults match XSLT 2.0 §20 @xml-method-defaults for method=xml.

   A class, not a structure (internal record of 2026-11-21, decision of 2026-11-20): its slot list
   still churns, and a slot added to a class reloads into a warm image.
   MAKE-XSLT-OUTPUT-SPEC, COPY-XSLT-OUTPUT-SPEC and XSLT-OUTPUT-SPEC-P
   keep the defstruct's surface."))

(defun make-xslt-output-spec (&rest initargs)
  "The defstruct's keyword constructor: a slot's keyword is its initarg,
   an absent one the slot's initform. The keywords are the class's own, not
   a second list here, so a slot added to the class is a keyword at once
   (internal record of 2026-11-21: one place to edit, in a warm image); MAKE-INSTANCE refuses
   an unknown one."
  (apply #'make-instance 'xslt-output-spec initargs))

(defun copy-xslt-output-spec (spec)
  "The defstruct's copier: a fresh instance sharing every slot value."
  (check-type spec xslt-output-spec)
  (%copy-ir-instance spec))

(defun xslt-output-spec-p (object)
  "The defstruct's predicate."
  (typep object 'xslt-output-spec))

(defstruct xslt-attribute-set
  "A compiled `xsl:attribute-set` (§10.2). ATTRS is the list of
   compiled xsl:attribute IR instructions (all children are required
   to be xsl:attribute — validated at compile time). USE-SETS names
   other attribute-sets to expand BEFORE this set's own attributes,
   so chaining `use-attribute-sets=\"a b\"` lets `b` override `a`
   and this set's attributes in turn override both."
  (name nil)
  (use-sets nil :type list)
  ;; XSLT 3.0 §10.2.3: this declaration's streamable="yes". Read by
  ;; src/xslt/streamability.lisp — XSLT 3.0 §19.8.6's analysis, XTSE0730
  ;; for a use-attribute-sets reference to a set that is not, and the
  ;; guarantee (XTSE3430). Not recorded before 2026-09-07.
  (streamable nil)
  ;; XSLT 3.0 §3.5.3.2: declared visibility="abstract" — a declaration
  ;; with no implementation; APPLY-ATTRIBUTE-SETS raises XTDE3052 when
  ;; one is invoked. On the OBJECT, as the function's is, because a
  ;; set crosses into a using package as the same object and is reached
  ;; through whatever table the caller's stylesheet holds (accept-909:
  ;; an abstract set accepted hidden, used by the library's own
  ;; template, must still raise). Added 2026-09-26.
  (abstract nil)
  ;; The package that DECLARED this set, when it was merged into another
  ;; (PROCESS-USE-PACKAGE copies it with this stamped, as it does
  ;; templates and functions): its use-attribute-sets chain and its
  ;; attributes resolve THERE. accept-047b's public `a1-proxy' names the
  ;; library's abstract `a1', which the principal accepted hidden, so
  ;; resolved in the principal the chain found nothing (XTSE0710) where
  ;; XTDE3052 is due. NIL: the running package's own. Added 2026-09-26.
  (home nil)
  (attrs nil :type list))

(defun as-admits-empty-sequence-p (as-string)
  "Does the `as=' sequence type AS-STRING admit the empty sequence?

   The occurrence indicator alone decides it: `?' and `*' admit the
   empty sequence, everything else (including an absent indicator,
   which means exactly-one) does not. NIL — no as= at all — admits it,
   since an undeclared parameter defaults to item()*.

   ONE PREDICATE, THREE CALLERS, because the concept is one:
   XSLT 3.0 calls a parameter with no select, an empty sequence
   constructor and such an as= **implicitly mandatory** — its absent
   default could not be valid, so a value must be supplied.

     - CHECK-ITERATE-PARAMS raises XTSE3520 for it STATICALLY, which
       §8.3 makes a static error for xsl:iterate alone;
     - BIND-TEMPLATE-PARAMS! raises XTDE0700 for it DYNAMICALLY —
       \"a template that has an explicitly mandatory or IMPLICITLY
       MANDATORY parameter is invoked without supplying a value\".

   Until 2026-09-08 only the first existed, so the same declaration on
   an xsl:template or a stylesheet parameter bound the empty sequence
   in silence against an as= that forbids it (XSLT30TS error-0610b,
   error-0610d)."
  (let ((s (and as-string (string-right-trim '(#\Space #\Tab #\Newline #\Return)
                                             as-string))))
    (or (null s)
        (zerop (length s))
        (and (find (char s (1- (length s))) "?*") t))))

(defparameter +xslt-streamability-categories+
  '(("unclassified"    . :unclassified)
    ("absorbing"       . :absorbing)
    ("inspection"      . :inspection)
    ("filter"          . :filter)
    ("shallow-descent" . :shallow-descent)
    ("deep-descent"    . :deep-descent)
    ("ascent"          . :ascent))
  "The streamability categories XSLT 3.0 §19.8.5 @categories-defined defines, written once.

   `The streamability categories defined in this specification are:
   unclassified, absorbing, inspection, filter, shallow-descent,
   deep-descent, and ascent.'

   TWO CONSUMERS, AND THEY ASK DIFFERENT QUESTIONS of the same list —
   which is why it is here, in the file both can see, rather than
   written out twice. SA-FUNCTION-CATEGORY (streamability.lisp) maps a
   value to its keyword; ATTRIBUTE-VALUE-VALID-P (validate.lisp) asks
   whether a value is in the lexical space at all. Before 2026-09-08
   only the first existed, so nothing decided the second and every
   unrecognised value became :UNCLASSIFIED.

   THE LIST IS NOT THE WHOLE LEXICAL SPACE, and the difference is the
   entire point of the distinction those two consumers draw. The W3C's
   own schema types the attribute as a UNION:

     <xs:simpleType name=\"streamability-type\">
       <xs:union memberTypes=\"xsl:EQName-in-namespace\"> … the seven … </xs:union>

   so a QName IN A NAMESPACE is equally permitted, and
   XSLT 3.0 §19.8.5 @rec-wording says
   what it means: `a processor that does not recognize a category
   defined in this way must analyze the function as if
   streamability=\"unclassified\" were specified.' An unprefixed token
   that is not one of the seven is neither — not a category, and not an
   EQName-in-namespace — so it is outside the lexical space and
   XTSE0020 applies, which is what validate.lisp now says.

   Measured 2026-09-07 before the split existed: `streamability=\"ex:mine\"`
   and `streamability=\"nonsense\"` behaved identically, and only the
   first of those was right.")

(cl-xml-vocabularies/records:define-record xslt-function
  "A user-defined xsl:function declaration. PARAMS is a list of
   (name-string . as-type-string-or-nil) in declaration order —
   arity is implicit from its length, the as= type drives argument
   coercion at call time. BODY is the compiled sequence constructor
   whose value is the function result."
  (name nil)              ; "prefix:local" string
  ;; The PREFIX the declaration spelled its name with (NIL for none or a
  ;; `Q{uri}local' name): fn:function-name of a reference answers the
  ;; DECLARED lexical QName — `g:add#1', g and f bound alike, names f:add
  ;; (SaxonJ-HE 13.0; the Rust tier's step 44).
  (prefix nil)
  (params nil :type list) ; list of (name . as-type) conses (in order)
  (return-type nil)       ; the function's own as= string, or NIL
  ;; The as= PLANS of the declaration (internal record of 2026-12-16), held here so a call
  ;; reads them with no lookup: one per param, in PARAMS' order, NIL for a
  ;; param with no as=; and the result's, NIL for none.
  (param-plans nil :type list)
  (return-plan nil)
  ;; §3.5 @declaring-package: the compiled package this function was DECLARED in, set
  ;; when xsl:use-package carries it across a boundary. A component
  ;; keeps its home's static context: the body of a public function
  ;; may call its package's PRIVATE functions, which the importing
  ;; package cannot see. Without this the merge looked right and the
  ;; first real package failed on exactly that call.
  (home nil)
  ;; XSLT 3.0 §3.5 @component-visibility: a component's visibility. Read for one question
  ;; only — whether a function may be the transformation's ENTRY POINT,
  ;; which §2.3 restricts to public ones (XTDE0041). Package-level
  ;; visibility semantics are not implemented; this is not them.
  (visibility nil)        ; "public" / "private" / "final" / … or NIL
  ;; XSLT 3.0 §10.3.5 / §19.8.5: the `streamability' attribute as
  ;; written — one of +XSLT-STREAMABILITY-CATEGORIES+ below, or an
  ;; implementation-defined QName IN A NAMESPACE (read as unclassified)
  ;; — or NIL. A value other than unclassified makes the function
  ;; declared-streamable and its first parameter the streaming
  ;; parameter (src/xslt/streamability.lisp).
  (streamability nil)
  (body nil :type list)
  ;; spec:xslt-40#multiple-schemas “Multiple Schemas”: as XSLT-TEMPLATE's (internal record of 2026-10-29 S4)
  (schema-role-scope nil)
  ;; The argument lists of the calls BODY makes in tail position, its
  ;; result's only items (FUNCTION-TAIL-SITES, set with BODY): the calls
  ;; APPLY-USER-XSL-FUNCTION runs in this one's place (internal record of 2026-12-03 H1)
  (tail-sites nil :type list))

(defstruct xslt-key
  "xsl:key declaration. MATCH is a compiled PATTERN. The key specifier
   (XSLT 3.0 §20.2.1) is EITHER USE-IR, the compiled XPath of the use
   attribute, OR BODY, the compiled sequence constructor (since
   2026-09-18; the engine refused a body before) — each evaluated with a
   matching node as the context item and atomized."
  (name nil)
  (match nil)
  (use-ir nil)
  (collation nil)
  (body nil)
  ;; XSLT 3.0 §20.2.1: composite="yes" — the key specifier's whole
  ;; atomized sequence is ONE key value, matched item by item; read by
  ;; BUILD-KEY-INDEX and FN:|key| (2026-10-05; until then the attribute
  ;; was read only for XTSE1222's consistency check, and every item
  ;; keyed the node on its own — key-096).
  (composite nil)
  ;; XSLT 3.0 §20.2.2: a key declared with backwards-compatible
  ;; behaviour (and not composite) casts its key values, and key()'s
  ;; $key-value, to xs:string and compares them as strings — read by
  ;; %KEY-HASH-KEYS (backwards-038, 2026-10-05)
  (backwards nil))

(cl-xml-vocabularies/records:define-record xslt-template
  "A compiled XSLT template rule.

   PATTERN is a compiled PATTERN or PATTERN-UNION, or NIL for a
   name-only template (only reachable via xsl:call-template).
   BODY is a list of IR instructions following any xsl:param
   declarations. PARAMS captures those declarations as
   `(param-name default-source required-p)` tuples so xsl:call-template
   can supply defaults when the caller omits a value.
   PRIORITY, MODE, NAME, IMPORT-PRECEDENCE, DOCUMENT-ORDER drive
   dispatch for match-bearing templates."
  (pattern nil)
  (body nil :type list)
  (priority 0.5 :type number)
  (mode :default)
  (name nil)
  (params nil :type list)
  ;; RATIONAL since 2026-10-05: an import's precedence is a point inside
  ;; its importer's interval (%ALLOCATE-IMPORT-PRECEDENCE).
  (import-precedence 0 :type rational)
  ;; The template's `as' attribute, canonicalised (CANONICAL-AS-TYPE),
  ;; or NIL — added 2026-09-06 (import-schema-residue): XSLT 3.0 §10.1
  ;; applies the function conversion rules to a template's result, and
  ;; XTTE0505 is the type error when they fail; until then the
  ;; attribute was not even recorded (CHECK-OVERRIDE-SIGNATURE's own
  ;; docstring says so), so `as="schema-element(z:person)"' over an
  ;; unvalidated element bound it (XSLT30TS import-schema-135/138).
  (as-type nil)
  ;; …and its as= PLAN (internal record of 2026-12-16), which the result's door reads with no
  ;; lookup by AS-TYPE; NIL with it
  (as-plan nil)
  ;; xsl:context-item (S1 remainder, 2026-08-21): CONTEXT-ITEM-TYPE is
  ;; a parsed sequence type (see PARSE-AS-SEQUENCE-TYPE) or NIL for no
  ;; declared `as`; CONTEXT-ITEM-USE is :REQUIRED (the default — a
  ;; template with no xsl:context-item child behaves exactly as if it
  ;; declared `use="required"` with no type, which is why NIL/:REQUIRED
  ;; costs nothing for the overwhelming majority of templates that
  ;; never write the element), :OPTIONAL, or :ABSENT.
  (context-item-type nil)
  (context-item-use :required)
  ;; §3.5.2: the package this template was DECLARED in, set when
  ;; xsl:use-package carries it across. A component keeps its home's
  ;; component bindings — including that package's GLOBAL VARIABLES,
  ;; which xsl:override may have replaced differently for two
  ;; packages using the same library.
  (home nil)
  (document-order 0 :type integer)
  ;; spec:xslt-40#multiple-schemas “Multiple Schemas”: the SCHEMA-ROLE-SCOPE its body runs in — set only in
  ;; a package with a named schema role (NIL otherwise: today's path), so a
  ;; template of the unnamed role called from inside a named region gets
  ;; the unnamed role's schemas back (internal record of 2026-10-29 S4)
  (schema-role-scope nil))

(defstruct (schema-role-scope
            (:print-object (lambda (scope stream)
                             (print-unreadable-object (scope stream :type t)
                               (format stream "~:[(unnamed)~;~:*~a~] ~d schema~:p"
                                       (schema-role-scope-name scope)
                                       (length (schema-role-scope-vocabularies scope)))))))
  "One schema role of a package at run time (spec:xslt-40#multiple-schemas “Multiple Schemas” Multiple
   Schemas): NAME, the role attribute's NCName or NIL for the unnamed role,
   and VOCABULARIES, the xsd-vocabulary structs of that role's synthetic
   schema document. One per role per package, made while the package
   compiles (SCHEMA-ROLE-SCOPE-FOR) and filled once its every
   xsl:import-schema is in (FILL-SCHEMA-ROLE-SCOPES): the IR of a region
   and its components hold the struct, never the list, which the compile
   still extends. Printed short, since it sits inside IR. UNNAMED is the
   same package's unnamed-role scope (itself, for that one): where a
   component of the unnamed role is entered from inside a named region,
   the schemas it gets back. VOCABULARY-SCOPE, a named role's: the
   XSD:*VOCABULARY-SCOPE* its documents were walked into, bound while it
   is in force so a lookup by namespace finds the role's own vocabulary."
  (name nil)
  (vocabularies nil :type list)
  (unnamed nil)
  (vocabulary-scope nil))

(defvar *component-originals* (host:make-hash-table* :test 'eq :weakness :key)
  "Overriding component → the component it overrides: §3.5.3.3's
   hidden component CPQ, \"whose body is the same as the body of CQ
   and whose visibility is hidden\", which §3.5.3.4 binds the symbolic
   reference xsl:original to. Keyed by the overriding OBJECT — the
   compiled xslt-function, xslt-template, global entry or
   xslt-attribute-set — because a reference to xsl:original means
   \"the original of the component I am inside\", and two overrides in
   one package each have their own. The runtime finds the component
   it is inside through *CURRENT-COMPONENT* (instructions.lisp).
   Weak on the key so a discarded compilation's components go.")

(defparameter +xsl-original-name+
  (cl-xml-vocabularies/eqname:name-symbol
    (format nil "Q{~a}original" +xsl-namespace+))
  "The expanded name of the symbolic reference xsl:original (§3.5.3.4),
   as every resolved component name is spelled.")

(defun record-original (overriding original)
  "File ORIGINAL as what OVERRIDING replaces (see *COMPONENT-ORIGINALS*);
   a NIL ORIGINAL (nothing to replace — CHECK-OVERRIDE-TARGET has
   already refused that) records nothing. Returns OVERRIDING."
  (when original
    (setf (gethash overriding *component-originals*) original))
  overriding)

(defun original-component (component)
  "The component COMPONENT overrides, or NIL — xsl:original's target."
  (and component (gethash component *component-originals*)))

(defvar *component-declaring-packages* (host:make-hash-table* :test 'eq :weakness :key)
  "Component → the package whose CODE it is, where that is not its HOME.
   One kind today: a NAMED xsl:override template, homed in the library
   CLONE so the library's internal calls reach it (OVERRIDE-TEMPLATE),
   whose body is nevertheless written in the using package. What runs
   by the home: name resolution and globals. What must run by this: the
   source-tree preprocessing a doc() in that body gets, since XSLT 3.0
   §4.4 gives each package its own mappings for calls to these functions
   \"appearing within\" it (XSLT30TS document-2401/2402). The value is a
   compiled stylesheet, or :USING-PACKAGE-ROOT until
   HOME-USING-PACKAGE-COMPONENTS resolves it. Weak on the key, as
   *COMPONENT-ORIGINALS* is.")

(defun record-declaring-package (component package)
  "File PACKAGE as the package COMPONENT's code belongs to (see
   *COMPONENT-DECLARING-PACKAGES*). Returns COMPONENT."
  (setf (gethash component *component-declaring-packages*) package)
  component)

(defun component-declaring-package (component)
  "The package COMPONENT's code belongs to when that is not its home, or
   NIL."
  (and component (gethash component *component-declaring-packages*)))

(defun carry-component-records (from to)
  "File TO, a copy of the component FROM, under what the side tables
   hold for FROM — its original (*COMPONENT-ORIGINALS*) and its
   declaring package (*COMPONENT-DECLARING-PACKAGES*) — and return TO.

   The tables are keyed by the OBJECT, so a copy is a stranger to them.
   PROCESS-USE-PACKAGE copies every component it carries into the using
   package, which made an override lose both once its package was used
   by a third: xsl:original in it was XTSE0650 \"no template named
   xsl:original\", and a doc() in it was preprocessed by the library's
   rules rather than the overriding package's (2026-09-29)."
  (let ((original (original-component from))
        (declaring (component-declaring-package from)))
    (when original (record-original to original))
    (when declaring (record-declaring-package to declaring))
    to))

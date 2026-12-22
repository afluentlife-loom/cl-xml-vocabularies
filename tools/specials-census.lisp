;;;; tools/specials-census.lisp — every special variable in src/eval,
;;;; src/xslt and src/fn, with who reads it, what kind of state it is, and — for
;;;; the ones a run reads — what ROLE it plays for a compiler.
;;;;
;;;; WHY THIS EXISTS
;;;;
;;;; A compiler collects the debts an interpreter runs up in dynamic
;;;; scope. Every special the evaluator reads at run time is context the
;;;; interpreter passes IMPLICITLY and a compiled stylesheet must pass
;;;; explicitly — backlog_wasm_compilation named it the main leak risk
;;;; ("reify implicit context on any lowering"), and the client-delivery
;;;; assay (2026-08-09) asked for the count before anything is built.
;;;; Measured 2026-09-17: the dynamic FOCUS is already one struct
;;;; (`xpath-runtime`, 16 slots, behind `*xpath-runtime*`), which is
;;;; the good news; the rest is 214 specials in the two directories
;;;; that nothing had classified. This tool is the classification, kept
;;;; current by the gate.
;;;;
;;;; WHAT IT PRODUCES. docs/specials-census.md: for each `defvar` /
;;;; `defparameter` in the two directories — its file, the first line
;;;; of its docstring, every top-level form that mentions it (by file),
;;;; and a CLASS:
;;;;
;;;;   :declared-constant  a `+name+` — constant data by the naming
;;;;                       convention already in force; emitted as a
;;;;                       table or compiled away
;;;;   :memo               a cache or memo table (named so); recompute or
;;;;                       precompute under a compiler, never context
;;;;   :analysis           mentioned only by the static analyses
;;;;                       (streamability, stream typing, static typing)
;;;;                       — state of a pass, gone before any run
;;;;   :compile-time       mentioned only by the stylesheet compiler and
;;;;                       its validators — likewise gone before any run
;;;;   :eval-time          mentioned by at least one run-time file — the
;;;;                       implicit context the compiler must make
;;;;                       explicit. The class is the CONSERVATIVE one:
;;;;                       one run-time mention puts a variable here.
;;;;
;;;; The classification is by the FILE of each mention, against two
;;;; declared file lists below. Reading the source, not the image, for
;;;; the reason tools/ir-manifest-conformance.lisp gives: the question
;;;; is what the files say. Symbols are compared EQ after reading in
;;;; each file's own package — a `*name*` in a string or a comment is
;;;; not a mention, and `pkg::*name*` from another package is.
;;;;
;;;; AND THEN A ROLE, FOR THE EVAL-TIME ONES (2026-09-17, the step after
;;;; the census). File-of-mention can say "a run reads this"; it cannot
;;;; say what the compiler should DO about it. That is a judgment per
;;;; variable, made once by reading its docstring and its readers, and
;;;; held here as data — `*roles*` — so that the census renders it and
;;;; the gate keeps it CLOSED: an eval-time special without a role, or
;;;; a role naming a special that is no longer eval-time, is red. The
;;;; vocabulary is the compiler's view:
;;;;
;;;;   :context-field     dynamic state of ONE evaluation that a compiled
;;;;                      artefact threads as a parameter (a field of an
;;;;                      explicit context beside xpath-runtime's 16), or
;;;;                      that is a CONSTANT at each compiled site
;;;;   :transform-state   per-run registries and counters; a field of a
;;;;                      run struct, freed with the run
;;;;   :configuration     a host switch, constant for a run; a build-time
;;;;                      constant or a kernel parameter
;;;;   :extension-seam    a host-supplied resolver, provider, sink or
;;;;                      hook; a kernel import
;;;;   :debug-hook        observability; absent from compiled code
;;;;   :analysis-state    state of an analysis that the streamed executor
;;;;                      re-runs at run time (STREAM-CLASSIFY); in the
;;;;                      compiled tier the analysis ran once, at compile
;;;;                      time, and the state does not exist
;;;;   :compile-time-only mentioned from a run-time FILE but only at
;;;;                      compile time (patterns.lisp hosts both)
;;;;   :registration      a registry filled at load by a definition macro,
;;;;                      never written at run time
;;;;   :declared-table    constant data not spelled `+name+`
;;;;   :memo              a cache not named so
;;;;
;;;; The count that matters is the :context-field row of the roles
;;;; summary — the implicit context, enumerated.
;;;;
;;;; WHAT IT DOES NOT DO. It does not distinguish READ from BIND: a
;;;; `(let ((*x* …)) …)` and a `*x*` read both count as a mention. That
;;;; is the right bound for the compiler question — a binding site is
;;;; where the implicit channel is written, and it must become an
;;;; explicit parameter just as surely — but it means the table says
;;;; "mentions", not "reads".
;;;;
;;;; Usage (cold image; both systems — EMIT and CHECK refuse an image
;;;; missing a package a censused file names, see READ-FORMS; the
;;;; navigator backends' packages this file loads itself, below. Until
;;;; internal record of 2026-12-06 retired it, xslt-stp was a third, for the STP package its
;;;; src/xslt/stp-sink.lisp read in):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/impl")' \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/xquery")' \
;;;;        --eval '(load "tools/specials-census.lisp")' \
;;;;        --eval '(specials-census:emit)'
;;;; The gate calls `check`, which renders to a string and compares with
;;;; the tracked file — nothing is written (the ontology-freshness rule:
;;;; a gate must not mutate the tree it judges) — and then asserts the
;;;; roles are closed.

;;; src/dom's backend adapters over foreign trees read in packages their own
;;; systems make (CL-XML-VOCABULARIES/DOM/CXML, /DOM-FXML, /DOM/STP and the
;;; HTML5 navigator's), and READ-FORMS refuses a file whose package the image
;;; lacks. Since internal record of 2026-11-18 walks src/dom whole, the census loads them itself,
;;; unconditionally, as tools/navigator-conformance.lisp loads dom-stp: the
;;; gate image loads dom-html5 only after this label and dom-cxml not at all.

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a
  ;; system loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  ;; the reach (decision of 2026-12-11) asks the compiler's own record of where a
  ;; function was defined
  (cl:require :sb-introspect))

(dolist (system '("cl-xml-vocabularies/dom-stp" "cl-xml-vocabularies/dom-fxml"
                  "cl-xml-vocabularies/dom-cxml" "cl-xml-vocabularies/dom-html5"))
  (load-without-reload:load-without-reload system))

(defpackage #:specials-census
  (:use #:cl)
  (:export #:emit #:render-to-string #:check #:census #:roles-closure #:named-closure
           #:*directories* #:*named-specials* #:*analysis-files* #:*compile-time-files*
           #:*roles*
           ;; the engine scope (internal record of 2026-11-19)
           #:globally-written #:engine-scope-table #:engine-scope-closure #:*engine-scope*
           ;; the reach (decision of 2026-12-11, internal record of 2026-12-11)
           #:reach #:xref-harvest #:*reach-depth-limit*
           #:role-misfit #:role-fit-closure #:*role-misfits-observed*))

(in-package #:specials-census)

(defparameter *directories* '("src/eval/" "src/xslt/" "src/fn/"
                              "src/dom/" "src/xquery/" "src/xquery-update/" "src/parser/")
  "Where the census walks, project-root relative: the evaluator, the XSLT
   engine and, since X52c (2026-10-20), the function library — which is
   where an implicit channel between compile time and run time can exist.
   src/fn was left out at first because its `*xpath-runtime*` is the ONE
   struct the focus already lives in; but it holds 57 more channels a run
   reads (the JSON reader's options, the document caches, the layer hooks,
   X51a's `*xslt-current-context*`), and they were counted nowhere.
   ENUMERATED before widening: of every other src/ directory, only the
   specials the evaluator itself mentions are channels in this sense —
   30 in eight directories (src/dom 16, src/xsd 5, src/types 3,
   src/collation 2, and one each in src/coercion-kernel, src/parser,
   src/vocab and src/xdm-map) — and walking any of those directories
   whole would census every special of it (src/dom 57 eval-time by
   file of mention, src/xquery 43), which is a different question. Those
   30 are censused by name instead: *NAMED-SPECIALS* (2026-10-21).
   WIDENED by internal record of 2026-11-18 (decision of 2026-11-18, 2026-11-18) to src/dom, src/xquery,
   src/xquery-update and src/parser: the question became the engine's
   whole dynamic state — what a WITH-ENGINE-SCOPE would have to bind — so
   every special of the navigator, the XQuery engine and the XPath parser
   is censused, and the src/dom and src/parser entries of *NAMED-SPECIALS*
   and *FILES* / *MENTION-FILES* are subsumed.")

(defparameter *files* '()
  "Single files outside *DIRECTORIES* the census also walks: engine-wide
   configuration that must load before the evaluator. src/dom/readings.lisp
   holds *STRICT-READINGS*, the one switch for every reading beyond the REC
   (Q3R-1, 2026-10-16; David: \"one strict flag for both\") — documented
   here, with the other configuration switches, though it lives in DOM,
   which loads before both readers that consult it.")

(defparameter *mention-files*
  '()
  "Files read for MENTIONS of the censused specials only — the DOM readers
   of *STRICT-READINGS* (the serializer's name matching, the undeclared-
   entity door, the stream producer's carry). Their own specials are not
   censused: walking them whole would bring twenty DOM specials in for
   one switch.")

(defparameter *named-specials*
  '(("src/coercion-kernel/convert.lisp" "*language-version*")
    ("src/collation/compare.lisp" "*default-collation*" "*relative-collation-base*")
    ;; the src/dom and src/parser entries are under *DIRECTORIES* since
    ;; internal record of 2026-11-18 (decision of 2026-11-18)
    ;; read by the ledger's `to' (internal record of 2026-11-22): a range past it is never made
    ("src/protocol/sequences.lisp" "*materialize-limit*")
    ;; internal record of 2026-12-04 (decision of 2026-12-04): hooks a lower layer declares and the
    ;; function library or the evaluator fills
    ("src/text/heddle-unicode.lisp" "*pattern-memo-clearer*")
    ;; internal record of 2026-12-12 (decision of 2026-12-11): the seam moved with the Unicode library
    ("src/unicode/unicode-database.lisp" "*unicode-version*")
    ("src/types/registry.lisp"
     "*ebv-node-predicate*" "*ebv-sequence-view*" "*schema-type-labeller*")
    ("src/vocab/eqname.lisp" "*no-namespace-package*")
    ("src/vocab/error-kind.lisp" "*code-condition-class-finder*")   ; internal record of 2026-12-04
    ("src/xdm-map/hamt.lisp" "*map-key-test*" "*map-key-canonical*")
    ("src/xsd/instance-validator.lisp"
     "*annotating-vocabularies*" "*element-value-constraint-hook*"
     "*type-alternative-test-fn*" "*assertion-test-fn*"
     "*annotate-not-known-elements*")                               ; internal record of 2026-12-06
    ("src/xsd/registry.lisp" "*builtin-registry*")
    ("src/xsd/symbol-walker.lisp" "*vocabulary-scope*")
    ;; internal record of 2026-12-15: the numeric digit cap, which the evaluator's cast door
    ;; and the transform-untrusted profile mention
    ("src/xnum/xnum.lisp" "*numeric-digit-limit*"))
  "(FILE NAME…): specials defined OUTSIDE *DIRECTORIES* that the census
   takes in one by one — the channels the evaluator itself mentions from
   another directory (X52c's enumeration, 2026-10-20; David chose this
   list over widening src/dom, src/xsd, src/types and src/collation whole,
   which would census every special local to them). Each is censused like
   a special of *DIRECTORIES*: its mentions are those of the walked files,
   not of its own directory, so its class says what the evaluator does
   with it. The list is CLOSED (NAMED-CLOSURE): every non-`+name+`
   `defvar` / `defparameter` under src/ outside *DIRECTORIES* and *FILES*
   that a form in *DIRECTORIES* mentions is here, and nothing else is.")

(defparameter *analysis-files*
  '("streamability" "stream-type" "static-type" "stream-usages-derived")
  "Basenames whose mentions classify a special as :analysis when they
   are its ONLY mentions: the XSLT 3.0 §19 analyses and the static
   typing pass. State of a pass, not of a run. `static-type` joined on
   2026-09-17 — the first census listed it as `static-typing`, which
   is not the file's name, and eleven analysis variables landed in
   eval-time for it.")

(defparameter *compile-time-files*
  '("compiler" "vocabulary" "attribute-models" "static-exclusion"
    "validate" "sort-notes" "ir" "ir-manifest" "fn-signatures-derived"
    "b2-arith-derived")
  "Basenames whose mentions classify a special as :compile-time when
   they, with *ANALYSIS-FILES*, are its only mentions: the stylesheet
   compiler, its validators and the declared tables it reads.")

(defparameter *output* "docs/specials-census.md")

;;; ===================================================================
;;; The roles — one judgment per eval-time `*special*`
;;; ===================================================================

(defparameter *roles*
  '(;; --- :context-field — the implicit context, enumerated ----------
    ("*environment*"            :context-field "THE XPath evaluation environment; the root of the channel.")
    ("*current-component*"      :context-field "What xsl:original is relative to; static at each compiled site.")
    ("*current-instruction*"    :context-field "Provenance and messages name it; static at each compiled site.")
    ("*copy-namespaces*"        :context-field "xsl:copy/@copy-namespaces in force for a deep copy; a constant at the site.")
    ("*as-conversion-code*"     :context-field "The code an as= failure owes at THIS door; a constant at the site.")
    ("*final-output-sink*"      :context-field "Final vs temporary output state (§13.2); bound at two sites, read by the builder.")
    ("*temporary-output-state*" :context-field "The §25.2 output-state flag xsl:result-document refuses (XTDE1480); bound by the eight constructs the spec names.")
    ("*xslt-functions-visible*" :context-field "The host language: are XSLT's own functions in the static context? T inside XSLT, NIL for XPath or XQuery run alone; bound at their entry points.")
    ("*message-namespace-role*" :context-field "The host language, for messages: whose predeclared prefixes FN:MESSAGE-EQNAME writes (:xpath, or :xquery bound by EVAL-S-XQUERY-1, so a declared function is local:f#1; src/dom/navigator.lisp, internal record of 2026-11-05 S4); a conversion error captures it when made.")
    ("*for-expression-name*"    :context-field "The host language, for the ledger: the name EVAL-FOR asks by — `a for expression' (XPath 3.1 §3.9), bound `a FLWOR' by EVAL-S-XQUERY-1 (XQuery 3.1 §3.12) and back by EVALUATE-XPATH and fn:transform; read once per EVAL-FOR call (internal record of 2026-11-24, decision of 2026-11-24).")
    ("*disable-output-escaping*" :context-field "d-o-e (§26.2) in force for the text the current xsl:text / xsl:value-of appends; bound at its one door, read by APPEND-TEXT.")
    ("*schema-role-scope*"      :context-field "The XSLT 4.0 schema role in force (spec:xslt-40#multiple-schemas “Multiple Schemas”) — its schemas the ones a validation uses; bound at a schema-role region or a component's entry (CALL-WITH-SCHEMA-ROLE-SCOPE), read by VALIDATION-SCHEMAS (internal record of 2026-10-29).")
    ("*cdata-text*" :context-field "XSLT 4.0 cdata=yes (spec:xslt-40#generating-cdata “Generating CDATA Sections”) in force for the text the current xsl:text / xsl:value-of appends; bound at its one door (EXEC-CDATA), read by APPEND-TEXT.")
    ("*item-separator*"         :context-field "Sequence normalization's separator for the final tree being built.")
    ("*item-separator-sink*"    :context-field "The one sink *item-separator* applies to; EQ against it is the discipline.")
    ("*dtd-id-declarations-sink*" :context-field "Where SCAFFOLD-SCAN hands the DOCTYPE's ATTLIST kinds; bound at its one door, the stream door's prolog read (%STREAM-PROLOG-UNPARSED-ENTITIES), NIL elsewhere (internal record of 2026-12-08, decision of 2026-12-08).")
    ("*reading-switches*" :registration "The reading switches' registry (src/dom/reading-profiles.lisp), filled at load by DEFINE-READING-SWITCH, never written at run time (internal record of 2026-12-09, decisions of 2026-12-06, 2026-12-06).")
    ("*reading-profile*" :context-field "The READING-PROFILE in force, NIL when none was asked for; bound at an API door (ENTER-READINGS) or by WITH-READINGS, never set (internal record of 2026-12-09, decisions of 2026-12-06, 2026-12-06).")
    ("*json-character-map*"     :context-field "The character map the JSON writer maps strings through, before escaping.")
    ("*json-repertoire*"        :context-field "What the JSON writer's encoding can represent: a character outside it is escaped (Serialization 3.1 §9).")
    ("*json-normalization*"     :context-field "The normalization form the JSON writer puts each unmapped string run in (Serialization 3.1 §9).")
    ("*json-canonical*"         :context-field "Whether the JSON writer is under canonical: RFC 8785 strings, numbers and property order (spec:ser-40#JSON_CANONICAL “JSON Output Method: canonical”).")
    ("*document-content*"       :context-field "The (sink . open element) where a document node's content began; XTDE0420 compares against it.")
    ("*matching-item*"          :context-field "fn:current inside a pattern (§20.4.1); the pattern matcher's own focus.")
    ("*template-call-depth*"    :context-field "Depth of nested template dispatch; a counter threaded through calls.")
    ("*builtin-with-params*"    :context-field "The parameters a built-in rule passes on (§6.7); threaded through the dispatch, as the compiled tier's `params' is.")
    ("*template-rule-supplied-params*" :context-field "The non-tunnel parameters the current template rule's invocation supplied, which an XSLT 4.0 xsl:next-match / xsl:apply-imports passes on (spec:xslt-40#apply-imports “Overriding Template Rules”); bound per rule entry, as the current template rule is carried.")
    ("*lazy-function-locals*"   :context-field "Whether a local xsl:variable binds lazily: true in a stylesheet function's body, a constant at each compiled site.")
    ("*try-scope*"              :context-field "The try/catch context running here (XSLT 3.0 §8.3 Try/Catch): the tokens of the xsl:try instructions and assertion tests whose content is evaluated; bound by CALL-IN-TRY-SCOPE, captured by a lazy variable where it is declared (internal record of 2026-12-05).")
    ("*clear-group-at-entry*"   :context-field "That constant, carried from the invocation to the template entry it reaches; threaded through the dispatch.")
    ("*xsl-function-depth*"     :context-field "Depth of nested xsl:function calls; likewise.")
    ("*xsl-tail-call-sites*"    :context-field "The running stylesheet function's calls in tail position, bound around its body, NIL around any other evaluation (internal record of 2026-12-03).")
    ("*xpath-1.0-compat*"       :context-field "The compile stamp in force; a constant at each compiled expression.")
    ("*bc-v1-by-declared-type*" :context-field "Whether THIS argument's declared SequenceType already decided 1.0 compatibility's V[1]; bound per argument by CONVERT-FN-ARGS-BC, read only by COERCE-FN-ARG-BC one frame down.")
    ("*generate-prefix*"        :context-field "How many items the one fn:generate application about to run will be read (spec:fn-40#func-generate “fn:generate”); bound by EVAL::EVAL-GENERATE-PREFIX around that application only, rebound NIL before $step runs (internal record of 2026-11-04 S3). A compiled tier passes it as the call's argument.")
    ("*update-attribute-names*" :context-field "The attribute names already written to the element fn:update is constructing (spec:fn-40#func-update “fn:update”'s FOUP0004 for two of one name); bound per element by %UPDATE-CONSTRUCT-ELEMENT, NIL for a parentless C (internal record of 2026-11-04 S3).")
    ("*stream-usage*"           :context-field "The usage a door declares for a consuming operand; static per site.")
    ("*stream-precomputed*"     :context-field "Fan-out answers for the branches of one streamed subtree; per evaluation.")
    ("*adaptive-omit-declaration*" :context-field "A serialization parameter in force for a delegated node; per serialization.")
    ;; --- :transform-state — a run struct's fields ---------------------
    ("*xslt-global-vars*"       :transform-state "The stylesheet's global bindings, bound around the transform body.")
    ("*variable-evaluation-errors*" :transform-state "Conditions that escaped a lazily forced variable's evaluation, to the try/catch contexts of the variables they escaped, which xsl:try asks (XSLT 3.0 §8.3 Try/Catch; internal record of 2026-12-05); weak on the key.")
    ("*globals-in-progress*"    :transform-state "Cycle detection over global initialisers, per run.")
    ("*stylesheet-namespace-scope*" :transform-state "The transform-wide union of the stylesheet's namespace declarations, by identity (src/dom/navigator.lisp): bound once per run by XSLT's CALL-WITH-TRANSFORM-SCOPE, never written; a run-time lexical QName resolves only in the stamps in front of it (XSLT 3.0 §5.3.1; internal record of 2026-12-13).")
    ("*packages-evaluating-globals*" :transform-state "The packages whose globals are being evaluated, innermost first; a function homed in one keeps the running globals.")
    ("*defer-global-errors*"    :transform-state "True while a USED package's globals are evaluated for another: a dynamic error is kept until the variable is read.")
    ("*installed-record-types*" :transform-state "Per query: each labeled record type its declaring module installed initializers and a constraint on, by name and module instance, which an importer's copy resolves to (internal record of 2026-11-17).")
    ("*cycle-exempt-globals*"   :transform-state "Bound per transform; see CYCLE-EXEMPT-GLOBAL-NAMES.")
    ("*in-scope-schema-vocabularies*" :context-field "The static context's in-scope schema types (XPath 3.1 §2.1.1; src/xquery/context-table.lisp's carrier): imported schemas' types, static per stylesheet or module, bound per run (internal record of 2026-12-11).")
    ("*transformation-schemas*" :transform-state "The union of the schema components imported into every package of the transformation, which validation outside a schema role reads (VALIDATION-SCHEMAS); bound once per run from the principal's registry (internal record of 2026-12-05 C4).")
    ("*initial-selection-accumulators*" :transform-state "Accumulators applicable per initial tree (§18.2.2), per run.")
    ("*merge-document-accumulators*" :transform-state "Accumulators applicable per xsl:merge-source document (§15.3 use-accumulators), collected per xsl:merge.")
    ("*instruction-read-documents*" :transform-state "The parses xsl:source-document's tree route and xsl:merge-source read past fn:doc's validation under an imported schema (XSLT 3.0 §25.4 Validation: they perform no validation unless asked), a pool of their own per transform (internal record of 2026-12-06).")
    ("*principal-uri-claim*" :transform-state "XTDE1490 bookkeeping for the principal result's URI — its builder, whether an href-less xsl:result-document claimed it, and the content mark after — per transform.")
    ("*principal-output-spec-override*" :transform-state "The principal result's chosen output definition, per run.")
    ("*result-output-specs*"    :transform-state "Result document → its output spec; a per-run side table, weak on the tree.")
    ("*synthesised-ns-counter*" :transform-state "Synthesised prefix counter, bound per run for determinism.")
    ("*dispatch-frames*"        :transform-state "The template dispatch's frames by dispatch depth (DISPATCH-FRAME, internal record of 2026-12-02 R1): bound fresh per transform on its thread by CALL-WITH-TRANSFORM-SCOPE, grown in place; NIL outside a transform.")
    ("*document-creation-counter*" :transform-state "The counter every tree takes its creation order from when it is made (document order across trees, src/dom/scaffold.lisp); never bound, only incremented. fn:generate reads it as it starts, so a tree with a later order was built by its $step (DOM:CONSTRUCTED-TREE-SINCE, internal record of 2026-11-06 S1).")
    ("*mounted-documents*"      :transform-state "How many piece documents are mounted (MOUNT-PIECE-DOCUMENT, src/dom/piece.lisp); never bound, only counted up and down. DOCUMENT-ORDER-INDEX consults a node's mount only while it is not zero (internal record of 2026-11-26).")
    ("*pending-atomic*"         :transform-state "A builder slot in disguise (sink → last append was atomic); per run.")
    ("*top-level-item-seen*"    :transform-state "A builder slot in disguise (sink → an item has been appended); per run.")
    ;; --- :configuration — constant for a run --------------------------
    ("*dynamic-evaluation-enabled*" :configuration "Whether xsl:evaluate may run; granted at the trust boundary.")
    ("*safety*"                 :configuration "How much the engine checks what it can otherwise trust, after CL's (optimize (safety N)): 0 labels a built-in's record result, ≥1 coerces it (BUILTIN-RESULT-DOOR; #20 call 3, PR #33).")
    ("*trust-external*"         :configuration "Whether the parse may fetch what it does not hold (an external DTD subset or entity); NIL refuses at the one fetch point, FODC0016. The doors with a trust-external option bind it; T outside them (issue #30, AM3).")
    ("*trust-environment*"      :configuration "Whether the executing code may read the environment variables: T (the default) or NIL, under which fn:environment-variable and fn:available-environment-variables answer none; bound NIL for untrusted nested code and restored for a function item the trusted caller made (internal record of 2026-11-15, decision of 2026-11-15).")
    ("*trust-local-files*"      :configuration "Whether the code may read the local file system and where delivery may write: T (the default), NIL, or a root directory; read at the fall-through points after the host's own answers, FODC0016 (REFUSE-UNTRUSTED-PATH); bound NIL for untrusted nested code (internal record of 2026-11-09, review decisions of 2026-11-09 and 2026-11-09).")
    ("*external-trust-door*"    :configuration "True inside a door %WITH-EXTERNAL-TRUST opened, so a door entered from another without options of its own inherits the outer trust-external decision; bound per door, read at the fetch point (issue #30, AM3).")
    ("*engine-refusal-door*"    :configuration "True inside an engine door that turns a refused fetch into its own error (%WITH-EXTERNAL-TRUST binds it); a host door (CALL-WITH-REFUSAL-AS-ERROR: DOM:PARSE-XML, the principal source, the cxml parses) inside one lets the refusal reach it as itself, outside every one raises err:FODC0016 (internal record of 2026-11-22).")
    ("*tz-localtime-file*"      :configuration "The machine's zone file the default place reads when $TZ names none (/etc/localtime); a special so a test can name a machine without one (src/eval/tz.lisp, TZ-F6).")
    ("*timezone-pack-directory*" :configuration "Where installed time-zone packs live: CL_XML_VOCABULARIES_TZ_PACKS, else $XDG_DATA_HOME/cl-xml-vocabularies/tz/; the pinned release's compiled pack there is the :PACK source (src/eval/tz.lisp, internal record of 2026-12-16).")
    ("*timezone-database-override*" :configuration "An explicit time-zone database fn:civil-timezone consults first: a directory of TZif files or tz text source; NIL defers to CL_XML_VOCABULARIES_TZDIR (src/eval/tz.lisp, Cloud1 TZ 2026-10-19).")
    ("*strict-readings*"        :configuration "REC-only behaviour: T refuses every reading beyond the REC (HTML entities under a listed DOCTYPE, -57's MathML case matching, the corpus option keys `trusted' and `strip-space-2684'); NIL applies each with a READING-BEYOND-THE-REC warning (src/dom/readings.lisp).")
    ("*xsl-assertions-enabled*" :configuration "Whether xsl:assert asserts (XSLT 3.0 §23.2): T for a transformation the engine runs itself, bound by fn:transform from its enable-assertions option, default false (spec:fn-40#func-transform “fn:transform”; internal record of 2026-10-26 S6).")
    ("*xslt-host-language-version*" :configuration "The XPath language version the HOST asked for (TRANSFORM's LANGUAGE-VERSION, else the version in force), bound at TRANSFORM's and COMPILE-STYLESHEET's entry before the stylesheet's own version is read: what a region whose effective version does not select 4.0 compiles and runs in (XSLT::ELEMENT-LANGUAGE-VERSION; decision of 2026-12-04, internal record of 2026-12-04).")
    ("*xslt-processor-version*" :configuration "The XSLT processor's level, :3.0 (default) or :4.0 — an explicit opt-in the host makes, Saxon 13's -xsltversion:4.0 / setXsltLanguageVersion(\"4.0\"). :4.0 admits F&O 4.0's functions to a lower-version stylesheet (spec:xslt-40#static-context “Initializing the Static Context”, spec:xslt-40#backwards-3.0 “XSLT 3.0 Compatibility Mode”), each use an XSLT-40-FUNCTION-PORTABILITY-WARNING; :3.0 keeps the 2026-10-14 rule for a lower version and processes a version=\"4.0\" stylesheet forwards compatibly, as an XSLT 3.0 processor (XSLT 3.0 §3.10; decision of 2026-11-29, internal record of 2026-12-01); at :4.0 a version=\"4.0\" stylesheet is 4.0. Not *strict-readings*: that is REC-only versus beyond-the-REC, this the processor's capability level (David, 2026-10-17; X42 item 0).")
    ("*xslt-40-declared-versions*" :memo "Compiled stylesheet -> its version attribute as written, for the portability warning a run-time resolution gives; weak on the stylesheet (X42 item 0).")
    ("*xslt-40-functions-reported*" :memo "Compiled stylesheet (or, during a compile, the compile's token) -> the F&O 4.0 function symbols already reported for it: the portability warning's dedupe, per function per compilation, shared by the compile-time and the run-time report; weak on the stylesheet (internal record of 2026-12-11).")
    ("*xslt-40-function-use-hook*" :extension-seam "Layer wiring like *xsl-original-resolver*: eval reports an F&O 4.0 function the processor level admitted; the XSLT layer, which knows the stylesheet's version and module, warns (compile and transform bind it).")
    ("*configured-schemas*"     :configuration "Schemas the host holds beside the stylesheet's imports (§3.14), for validated input reads; constant for a run.")
    ("*stream-execution*"       :configuration "Whether streamable source documents are read as streams; the differential's switch.")
    ("*stream-extensions*"      :configuration "Whether §19.10 processor extensions to streamability are in force.")
    ("*static-error-policy*"    :configuration ":first or :all static errors (§2.9).")
    ("*template-call-max-depth*" :configuration "Optional hard cap on template chains (NIL: the control stack bounds them).")
    ("*xsl-function-max-depth*" :configuration "Optional hard cap on xsl:function chains (NIL: the control stack bounds them).")
    ("*recursion-stack-reserve*" :configuration "Control stack kept free under template / function recursion.")
    ("*arithmetic-strict-mode*" :configuration "NaN-on-parse-failure vs XPTY0004; fixed per host language (SPARQL binds it).")
    ("*octet-input-enabled*"    :configuration "Whether a built-in in *OCTET-INPUT-FUNCTIONS* is handed a node argument's octets; NIL atomizes every argument, for a test to hold the two against each other.")
    ("*string-value-arguments-enabled*" :configuration "Whether CONVERT-FN-ARGS hands one unvalidated node to a string parameter its string value directly; NIL converts every argument the long way, for a test to hold the two against each other.")
    ("*warn-on-non-xsd-typed-operand*" :configuration "A type-leak tripwire warning.")
    ("*compile-xpath-ir*"       :configuration "Whether the XPath doors evaluate an expression by its compiled closures (:HOT from its second evaluation, :ALWAYS, NIL never); a differential binds it (closures.lisp, internal record of 2026-12-02).")
    ("*interpreter*"            :configuration "EVAL-XPATH-IR's definition when closures.lisp was loaded; a door compiles only while it is still in force, so advice or a trace sees every evaluation (internal record of 2026-12-02).")
    ;; --- :extension-seam — kernel imports ------------------------------
    ("*declared-function-providers*" :extension-seam "Host languages contributing declared functions, in registration order.")
    ("*profile-closed-cells*" :extension-seam "Layer wiring like *dynamic-evaluation-reader*: the capabilities a later layer's special holds (the XSLT layer's xsl:evaluate switch), each bound NIL by the transform-untrusted profile, filled when that layer loads (internal record of 2026-12-17).")
    ("*extended-lists*"       :compile-time-only "The XPath reader's own table, bound fresh by PARSE-XPATH for one parse: the left-recursive rules' lists extended in place (internal record of 2026-12-17). The IR is built before it is evaluated; nothing a run reads.")
    ("*dynamic-evaluation-reader*" :extension-seam "The XSLT layer's reader of its xsl:evaluate switch, filled when it loads, for the function library, which loads first (internal record of 2026-12-04, decision of 2026-12-04).")
    ("*processor-version-reader*" :extension-seam "The evaluator's reader of the processor level, filled when it loads, for the function library's system-property, which loads first (internal record of 2026-12-04, decision of 2026-12-04).")
    ("*xpath-1.0-compat-reader*" :extension-seam "The evaluator's reader of XPath 1.0 compatibility mode, filled when it loads, for the function library's function-available, which loads first (internal record of 2026-12-04, decision of 2026-12-04).")
    ("*xslt-only-functions*" :extension-seam "The evaluator's +XSLT-ONLY-FUNCTIONS+, handed to the function library, which loads first, when the evaluator loads (internal record of 2026-12-04, decision of 2026-12-04).")
    ("*named-function-lookup*" :extension-seam "The evaluator's named-function lookup, filled when it loads, for the function library's function-available, which loads first (internal record of 2026-12-04, decision of 2026-12-04).")
    ("*schema-type-finder*" :extension-seam "The evaluator's in-scope schema type finder, filled when it loads, for the function library's type-available, which loads first (internal record of 2026-12-04, decision of 2026-12-04).")
    ("*safety-reader*" :extension-seam "The evaluator's reader of *SAFETY*, filled when it loads, for DOM:CURRENT-SAFETY, which every system below the evaluator calls (internal record of 2026-12-04, decision of 2026-12-04).")
    ("*code-condition-class-finder*" :extension-seam "The evaluator's CODE-CONDITION-CLASS, filled when it loads, for ERROR-KIND:CODED-ERROR below it (internal record of 2026-12-04, decision of 2026-12-04).")
    ("*evaluator-loaded-p*" :extension-seam "Set by the evaluator when it loads, for the function library's message on an uninstalled hook, which loads first (internal record of 2026-12-04, decision of 2026-12-04).")
    ("*record-field-converter*" :extension-seam "The evaluator's record-field argument conversion, filled when it loads, for the function library's built-in records, which load first (internal record of 2026-12-04, decision of 2026-12-04).")
    ("*partial-argument-hook*" :extension-seam "The evaluator's conversion of an argument a partial application binds (EVAL::COERCE-PARTIAL-ARGUMENT), filled when it loads, for the function library's fn:partial-apply, which loads first (internal record of 2026-12-04).")
    ("*option-value-converter*" :extension-seam "The evaluator's conversion of an option's value to its declared type (EVAL::CONVERT-OPTION-VALUE), filled when it loads, for the function library's option readers, which load first (internal record of 2026-12-05).")
    ("*map-or-array-caller*" :extension-seam "The evaluator's map/array call door, filled when it loads, for the function library's function coercion, which loads first (internal record of 2026-12-04, decision of 2026-12-04).")
    ("*node-atomizer*" :extension-seam "The evaluator's ATOMIZE, filled when the evaluator loads, for the function library's xsl:key index, which loads first: the declared hook that replaced a lookup of ATOMIZE by name (internal record of 2026-12-04, decision of 2026-12-04).")
    ("*extension-function-providers*" :extension-seam "Optional extensions' functions no built-in names (XQUF's fn:put), asked only once a call resolves to no built-in (afl-pt P1, 2026-10-24).")
    ("*function-libraries*"     :extension-seam "Optional systems' function libraries (EXPath Binary, File), registered when the system loads: namespace -> package and signatures (E1, 2026-10-23).")
    ("*extension-elements*"     :extension-seam "The extension elements this processor implements, registered when the XSLT system loads: (URI LOCAL COMPILER), exsl:document (decision of 2026-11-29, internal record of 2026-11-29); fn:element-available and the compiler ask it.")
    ("*ir-extension-forms*"     :extension-seam "Consumer-registered IR heads (SPARQL's COALESCE); the IR's one open door, enumerable.")
    ("*literal-predicates*"     :extension-seam "rdf's literal recognisers, registered to avoid an eval→rdf dependency.")
    ("*result-delivery-schemes*" :extension-seam "URI scheme → delivery handler class.")
    ("*stream-source-resolver*" :extension-seam "Host mapping of xsl:source-document hrefs to files.")
    ("*civil-timezone-resolver*" :extension-seam "Source of civil time zones for fn:civil-timezone, seconds east of UTC; defaults to the engine's database (TZ-CIVIL-TIMEZONE-RESOLVER, Cloud1 TZ 2026-10-19), a host may rebind it.")
    ("*xsl-message-sink*"       :extension-seam "Where xsl:message content goes when a host collects it.")
    ("*xsl-warning-sink*"       :extension-seam "Where processor warnings (xsl:mode warning-on-*) go when a host collects them.")
    ("*xsl-original-resolver*"  :extension-seam "Layer wiring, not a host seam: eval cannot name the XSLT layer that installs it.")
    ("*xsl-dynamic-function-filter*" :extension-seam "Layer wiring like *xsl-original-resolver*: the XSLT layer's answer to which function a dynamic reference may reach (XSLT 3.0 §3.5.3.6).")
    ("*static-argument-check-suppressed*" :analysis-state "True while expressions are compiled that the static argument check must not refuse — an xsl:try's own content, fn:transform's run-time compile (internal record of 2026-11-05 S4); bound by the engine, never by a user.")
    ("*dynamic-function-reference*" :analysis-state "True while fn:function-lookup resolves a name, so resolution takes the dynamic-reference rules (XSLT 3.0 §3.5.3.6).")
    ;; --- :debug-hook — absent from compiled code ----------------------
    ("*discharge-log*"          :debug-hook "Collector for errors swallowed by discharge sites.")
    ("*focus-observer*"         :debug-hook "The instrumentation injection point at every new focus.")
    ("*stream-degrades*"        :debug-hook "Reason → count of operands that took a snapshot instead of the stream.")
    ("*stream-door-counts*"     :debug-hook "Door → count of operands that streamed.")
    ;; --- :analysis-state — run-time re-classification by the streamed executor
    ("*stream-user-functions*"  :analysis-state "The stylesheet's function table while STREAM-CLASSIFY runs at run time.")
    ("*stream-user-function-rule-hook*" :analysis-state "§19.8.5's rule, wired from streamability.lisp at load.")
    ("*stream-kernel-head-extra*" :analysis-state "One more kernel head while a group body is planned.")
    ("*stream-normalize-stamps*" :analysis-state "The stamps the kernel normalizer has crossed, an inlined function's argument wrapped in them again (internal record of 2026-12-02 H7).")
    ("*stream-inlining*"        :analysis-state "The stylesheet functions the kernel normalizer is inlining, so a recursive one is never unfolded (internal record of 2026-12-02 H7).")
    ("*static-default-function-prefix*" :analysis-state "fn, bound while the streamed door reads an inlined body's static type (internal record of 2026-12-02 H7).")
    ("*stream-current-group*"   :analysis-state "§19.8.9.4's current-group posture, consulted by the door at run time.")
    ("*stream-type-declines*"   :analysis-state "Coverage declines of one STREAM-TYPE-OF, counted by the door.")
    ("*stream-under-higher-order*" :analysis-state "The higher-order-operand flag of the typing walk.")
    ("*stream-user-function-rule*" :analysis-state "§19.8.5's rule bound while the door classifies.")
    ;; --- :compile-time-only — a run-time file, a compile-time mention
    ("*compile-element*"        :compile-time-only "The element being compiled; patterns.lisp compiles patterns too.")
    ("*pattern-irs*"            :compile-time-only "Each compiled pattern's IR, bound per compilation for the XPST0008 check, and each union branch's alternative for the template rule's split (internal record of 2026-12-01); patterns.lisp files it.")
    ;; --- :declared-table / :memo not spelled by name ------------------
    ("*array-arg-conventions*"  :declared-table "Per-position conventions for array:.")
    ("*octet-input-functions*"  :declared-table "Built-ins that can read their first argument as UTF-8 octets, each with the function that does.")
    ("*builtin-allocations*"    :declared-table "The census in code (internal record of 2026-11-22): a builtin's name -> the bytes its call is about to hold, asked of the evaluation's ledger before it runs, the port's ALLOCATION; read only while a ledger is kept.")
    ("*map-arg-conventions*"    :declared-table "Per-position conventions for map:.")
    ("*math-arg-conventions*"   :declared-table "Per-position conventions for math:.")
    ("*fn-arg-conventions*"     :declared-table "Per-function argument-coercion table.")
    ("*engine-fn-arg-conventions*" :declared-table "The rows of *fn-arg-conventions* the engine declares; a row a dependent pushes is an extension function's (EXTENSION-FUNCTION-P, internal record of 2026-11-19).")
    ("*fn-signature-index*"     :memo "Built on first use from *derived-fn-signatures*; FORGET-FUNCTION-LIBRARY-MEMOS clears it (internal record of 2026-12-11).")
    ("*fn-signature-index-40*"  :memo "The 4.0 view of the same index — the adopted functions' F&O 4.0 rows — built once on first 4.0 use (2026-10-12).")
    ("*builtin-item-signatures*" :declared-table "A function item's declared signature per (version, prefix, local, arity), read from the two derived signature tables once per key (internal record of 2026-11-05 S3).")
    ("*derived-table-prefixes*" :memo "The prefixes the two derived signature tables key rows by, and the XSD namespace's, read from them once (internal record of 2026-11-05 S3).")
    ("*derived-fn-signatures*"  :declared-table "Derived from the tracked F&O document.")
    ("*derived-fn-signatures-40*" :declared-table "The same, for F&O 4.0. Joined the build 2026-09-21 when the version gate gave it a consumer.")
    ("*fn-40-only-symbols*"     :memo "The set difference of the two tables above, memoised on first use: the functions a 3.1 host must NOT see; FORGET-FN-40-ONLY-SYMBOLS clears it (internal record of 2026-12-11).")
    ("*fn-40-only-table*"       :memo "The same set as an EQ hash, which is the form the call door asks; a MEMBER there cost fn-string 2% of its perf ceiling.")
    ("*number-format-zero-pairings*" :declared-table "Zero → positives pairings for numbering sequences.")
    ("*placeholder-hole*"       :declared-table "The `?` sentinel of a partial application.")
    ("*spec-rules*"             :declared-table "ID → spec rule (F&O appendix D and five shapes).")
    ("*xpath-axis-keywords*"    :declared-table "The heads of a location-step IR.")
    ("*xsd-type-predicates*"    :declared-table "XSD type → validation quadruple.")
    ("*xslt-coercion-host*"     :declared-table "The one coercion host object, built at load.")
    ("*function-optional-defaults*" :declared-table "XSLT-FUNCTION → the defaults of its XSLT 4.0 optional parameters, filed by the compiler with the declaration; the call reads it (P1, 2026-10-13).")
    ("*globals-in-own-scope*"   :declared-table "A global declaration's compiled source → T where XSLT 4.0 puts the global in scope within itself, filed by the compiler with the declaration; the static check and the dependency walk read it (afl-q4c Q1c, 2026-10-22).")
    ("*static-global-sources*"  :declared-table "A global declaration's compiled source → T where the declaration is static, filed by the compiler with the declaration; EVALUATE-GLOBALS reads it to give a static variable its static value (internal record of 2026-12-10, decision of 2026-12-10).")
    ("*sequence-vector-last*"   :memo "The last list SEQUENCE-ITEM-AT read and its vector, both weak: *SEQUENCE-VECTOR-MEMO*'s one-entry front, replaced whole (internal record of 2026-11-30 R1).")
    ("*interned-variables-last*" :memo "The last variable alist %INTERNED-VARIABLES found to hold symbols alone, held weakly: a later walk stops at it; replaced whole (internal record of 2026-12-01 R4).")
    ("*compiled-ir-front*"      :memo "*COMPILED-IR-MEMO*'s 256-slot front, indexed by an IR's address, each (IR . CLOSURE) entry replaced whole (closures.lisp, internal record of 2026-12-02).")
    ("*as-plan-recent*"         :memo "*AS-PLAN-MEMO*'s eight-slot lock-free front: an as= string object → its AS-PLAN, each (STRING . PLAN) entry replaced whole (instructions.lisp).")
    ("*as-plan-recent-next*"    :memo "The next slot *AS-PLAN-RECENT* writes, always 0-7; a lost race only overwrites a slot another writer chose, never a wrong plan.")
    ("*cast-target-family-table*" :memo "+CAST-TARGET-FAMILIES+ as an EQUAL table, built on first use, first entry winning as ASSOC did; rebuilt if the alist is replaced (eval.lisp).")
    ("*stream-group-plans*"     :memo "Group body IR → plan; a cache keyed on IR, precomputed in the compiled tier.")
    ("*stream-kernel-plans*"    :memo "IR → stream-kernel plan; likewise.")
    ("*stream-snapshot-irs*"    :memo "A collected select's IR → its snapshot(select) IR, made once so its plan is cached (internal record of 2026-12-02 H5).")
    ("*stream-group-map-ctors*" :memo "A group body's map-constructor IR → its consuming entries as operands, made once so their plans are cached (internal record of 2026-12-02 H8).")
    ("*stream-focus-bodies*"    :memo "A stylesheet function → its focus body per parameter, made once (internal record of 2026-12-02 H5).")
    ("*builtin-record-references*" :memo "Expanded name → the one NAMED-RECORD-TYPE of each built-in record type, made once; its identity is the type's (#20 call 1, PR #33).")
    ("*builtin-record-entries*" :memo "Every built-in record type as ((URI . LOCAL) . (:record-ref NAMED)), NIL until first asked (PR #33).")
    ("*fn-40-return-types*"     :memo "(PREFIX LOCAL) → the declared 4.0 return types over the derived signatures, built on first use; BUILTIN-RESULT-DOOR reads it (PR #33).")
    ("*derived-fn-records-40*"  :declared-table "F&O 4.0 Appendix C's 16 built-in named record types, derived from the tracked draft by tools/fn-records-40.xsl (PR #33).")
    ("*empty-binds-default-positions*" :memo "Built-in symbol → arity → the positions where () binds a 4.0 parameter's default; computed once from the derived F&O 4.0 signatures (C2a, PR #18).")
    ;; --- src/fn, censused from X52c (2026-10-20): the function library's
    ;; own channels. :context-field first.
    ("*xpath-runtime*"          :context-field "THE focus struct (16 slots) every fn: function reads; the half of the context that is already explicit.")
    ("*xslt-current-context*"   :context-field "The XSLT transform context an expression runs in, bound at EVAL-XPATH-IN-CONTEXT; fn:apply-templates reads it (X51a).")
    ("*current-output-uri*"     :context-field "The current output URI (XSLT 3.0 §25.3.1): rebound by xsl:result-document, absent inside a function call.")
    ("*in-static-expression*"   :context-field "True while a static expression is evaluated (XSLT 3.0 §9.7); a constant at each compiled site.")
    ("*deep-equal-collation-strength*" :context-field "The collation strength of one fn:deep-equal call, threaded through its walk.")
    ("*deep-equal-options*"     :context-field "The options of one fn:deep-equal call (F&O 4.0), threaded through its walk.")
    ("*deep-equal-pending*"     :context-field "The collector of the deep-equal walk in progress (internal record of 2026-11-28): bound once a walk by DEEP-EQUAL-WALK, the comparisons a step defers pushed onto it, NIL around the items-equal callback.")
    ("*json-duplicates*"        :context-field "parse-json's duplicates option, bound per call for the reader.")
    ("*json-escape-mode*"       :context-field "parse-json's escape option, bound per call for the reader.")
    ("*json-fallback-fn*"       :context-field "parse-json's fallback function, bound per call for the reader.")
    ("*csv-function*"           :context-field "The CSV function in force (fn:parse-csv, fn:csv-doc or fn:csv-to-xml), bound by each door per call and read by %CSV-OPTION, so an option's refusal names the function called (internal record of 2026-12-07, decision of 2026-12-06).")
    ("*json-null*"              :context-field "parse-json's null option (F&O 4.0), bound per call for the reader.")
    ("*json-number-format*"     :context-field "parse-json's number-format option (F&O 4.0), bound per call for the reader.")
    ("*csv-function*"           :context-field "The CSV function whose options are being read (fn:parse-csv, fn:csv-doc, fn:csv-to-xml), bound per call so an option's refusal names it (internal record of 2026-12-07, decision of 2026-12-06); its role added by internal record of 2026-12-07, whose labels found it unroled.")
    ("*json-to-xml-duplicates*" :context-field "fn:json-to-xml's duplicates option, bound per call.")
    ("*json-escape-solidus*"    :context-field "The escape-solidus serialization parameter in force for the JSON being written (spec:ser-40#JSON_ESCAPE-SOLIDUS “JSON Output Method: escape-solidus”).")
    ;; --- src/fn :transform-state
    ("*base-output-uri*"        :transform-state "The base output URI the transformation was invoked with; per run.")
    ("*current-datetime-pin*"   :context-field "The dynamic context's current dateTime (XPath 3.1 §2.1.2; src/xquery/context-table.lisp's carrier), pinned for one execution scope (internal record of 2026-12-11).")
    ("*decimal-formats-registry*" :context-field "The static context's statically known decimal formats (XPath 3.1 §2.1.1; src/xquery/context-table.lisp's carrier): the stylesheet's or module's, bound per transform or query (internal record of 2026-12-11).")
    ("*document-uris*"          :transform-state "Document node → the URI it was retrieved from, for fn:document-uri; a side table.")
    ("*documents-by-uri*"       :transform-state "Stable retrieval: URI → document within one execution scope.")
    ("*retrieved-documents*"    :transform-state "URI → the document fn:doc / fn:document returned, per transform.")
    ("*written-result-uris*"    :transform-state "The resources xsl:result-document has written, per transform: a read of one XTDE1500, a second write XTDE1490 (XSLT 3.0 §25.2; internal record of 2026-11-30).")
    ("*generate-id-documents*"  :transform-state "fn:generate-id's node → number registry, per execution scope.")
    ("*keys-in-flight*"         :transform-state "The key indexes being built, for cycle detection; per run.")
    ("*snapshot-origins*"       :transform-state "Copy → origin for every node fn:snapshot creates; a side table.")
    ("*source-document-preprocess*" :transform-state "The stylesheet's source-document preprocessing (strip-space and the like), bound per transform.")
    ("*source-document-scope*"  :transform-state "Names the preprocessing in force, so a document cache keys on it; per transform.")
    ;; --- src/fn :configuration
    ("*xml-character-version*"  :configuration "The run's XML version, \"1.0\" unless the run is explicitly 1.1 — an option, a host's binding, or a principal input declaring 1.1, bound at the run's door; every door reads it (internal record of 2026-11-13, internal record of 2026-12-08).")
    ("*default-output-version*" :configuration "The XML version a query's result, and a stylesheet's output definition naming no version, is written as by default, \"1.0\" unless the host binds 1.1; not the engine's version (internal record of 2026-11-14, internal record of 2026-11-14).")
    ("*available-collections*"  :configuration "Host-declared collections (URI → members); constant for a run.")
    ("*default-implicit-timezone-minutes*" :configuration "The implicit timezone when the dynamic context supplies none.")
    ("*environment-variables*"  :configuration "The dynamic context's available environment variables; the host's.")
    ("*default-language*"       :configuration "The dynamic context's default language, \"en\" unless the host binds another; fn:default-language reads it (internal record of 2026-11-09 S2).")
    ("*document-failures-ignored*" :configuration "Whether fn:document recovers from a failed retrieval by ignoring it (XSLT 3.0 §20.1); NIL signals; the host's choice (internal record of 2026-11-09 S2).")
    ;; the browser profile's switches (decision of 2026-11-29, internal record of 2026-11-29): each NIL
    ;; by default, bound by XSLT::CALL-WITH-HOST-PROFILE :browser
    ("*document-empty-base-resolves-nothing*" :configuration "Whether fn:document with an empty base node-set answers no nodes, as a 1.0 host (XSLT 1.0 §12.1); the browser profile's (internal record of 2026-11-29).")
    ("*function-available-xslt10-set*" :configuration "Whether function-available() under XSLT 1.0 behaviour answers XSLT 1.0's function set (XSLT 1.0 §15); the browser profile's (internal record of 2026-11-29).")
    ("*html-uri-escape-space*" :configuration "Whether the html methods' URI attributes %20-escape a space, as libxslt (XSLT 1.0 §16.2); the browser profile's (internal record of 2026-11-29).")
    ("*xslt10-host-forwards-compatible*" :configuration "Whether a version above 1.0 and below 2.0 is forwards compatible, as a 1.0 host (XSLT 1.0 §2.5); the browser profile's (internal record of 2026-11-29).")
    ("*extension-elements-withheld*" :configuration "Whether the host withholds every implemented extension element (exsl:document): element-available false, the element unavailable (XSLT 3.0 §24.2.3); the browser profile's (internal record of 2026-11-29).")
    ("*fixed-current-datetime*" :configuration "A host-pinned current dateTime every execution scope takes.")
    ("*fixed-current-value-p*"  :configuration "The host language's property: is the current value fixed when evaluation starts.")
    ("*host-language-id-rule*"  :configuration "Element namespace → its ID attribute, for the host language's fn:id.")
    ("*uri-resource-overrides*" :configuration "Host URI → file overrides, consulted before scheme dispatch.")
    ;; --- src/fn :extension-seam
    ("*accumulator-hook*"       :extension-seam "Layer wiring: the transform's accumulator values for fn:accumulator-before / -after.")
    ("*analyze-string-result-annotator*" :extension-seam "Layer wiring: eval's schema annotator for fn:analyze-string's result.")
    ("*attribute-id-kind-fn*"   :extension-seam "Layer wiring: the schema layer's ID / IDREF judgment for an attribute.")
    ("*document-validation-hook*" :extension-seam "Layer wiring: the transform's xsd-validation of a fetched document.")
    ("*xsd-validation-hook*"    :extension-seam "Layer wiring: XQuery's validate-after-parse for fn:doc / fn:parse-xml xsd-validation, installed at load.")
    ("*xinclude-hook*"          :extension-seam "Layer wiring: the XInclude system's processor for fn:doc / fn:parse-xml's xinclude option, installed at load (internal record of 2026-11-26).")
    ("*sourced-document-validator*" :extension-seam "Layer wiring: the transform's validation of every document it sources.")
    ("*function-invoke-hook*"   :extension-seam "Layer wiring: eval's dispatcher for a function item, installed at load.")
    ("*function-item-scope*"    :extension-seam "Layer wiring: eval's capture of the dynamic state a function item made now keeps for a later call (its query's installed record types), installed at load (internal record of 2026-11-18).")
    ("*function-lookup-hook*"   :extension-seam "Layer wiring: eval's fn:function-lookup resolution, installed at load.")
    ("*json-to-xml-validator*"  :extension-seam "Layer wiring: the XSLT layer's validation of fn:json-to-xml's result.")
    ("*serialize-hook*"         :extension-seam "Layer wiring: the XSLT serializer fn:serialize calls.")
    ("*text-fragment-interpreters*" :extension-seam "Media type → interpreter of a text fragment, registered.")
    ("*uri-scheme-handlers*"    :extension-seam "URI scheme → retrieval handler, registered.")
    ;; --- src/fn :compile-time-only
    ("*static-stylesheet-document*" :compile-time-only "The stylesheet's own document during the static pass, read by fn:document('') then.")
    ;; --- src/fn :declared-table / :memo
    ("*default-decimal-format*" :declared-table "The unnamed decimal format's defaults.")
    ("*derived-fn-options-40*"  :declared-table "F&O 4.0's option names per function, derived from the tracked draft.")
    ("*fn-signatures*"          :declared-table "The fn: library's declared signatures, derived from F&O 3.1's table since internal record of 2026-11-05 S3 (EVAL::INSTALL-DERIVED-FN-SIGNATURES).")
    ("*fn-variadic-signatures*" :declared-table "The variadic fn: signatures, derived with *fn-signatures*.")
    ("*xslt-fn-signatures*"     :declared-table "XSLT 3.0's fn-namespace functions no F&O table declares (fn:snapshot, fn:copy-of): the hand rows of *fn-signatures* (internal record of 2026-11-05 S3).")
    ("*iri-to-uri-safe-punctuation*" :declared-table "The ASCII punctuation fn:iri-to-uri leaves alone.")
    ("*number-symbols*"         :memo "CLDR: locale → grouping separator and digits, built on first use from the locale data (%NUMBER-SYMBOLS; internal record of 2026-12-11).")
    ("*plural-rules*"           :declared-table "CLDR's plural rules, loaded once.")
    ("*rbnf-locales*"           :declared-table "CLDR's rule-based number formats per locale, loaded once.")
    ("*rbnf-rule-set-order*"    :declared-table "CLDR's rule-set order per locale.")
    ("*xslt-element-names*"     :declared-table "The xsl: elements this processor implements, set by the compiler at load.")
    ("*xslt-instruction-names*" :declared-table "The xsl: instructions, set by the compiler at load.")
    ("*document-variants*"      :memo "A document fn:doc returned → the option variants made of it once; weak on the document.")
    ("*dtd-valid-documents*"    :memo "Documents a validating fetch judged valid, so a second fetch reads none; weak on the document.")
    ("*key-index-representatives*" :memo "Key index → one atomic item per index key, for fn:map-for-key; weak on the index.")
    ;; --- *named-specials*, censused from day4 item 03 (2026-10-21): the
    ;; channels the evaluator reads from other directories.
    ;; *no-namespace-package* is among them but classes :compile-time
    ;; (compiler, static-exclusion), so it takes no role.
    ("*sink*"                   :context-field "THE event sink a producer writes into (src/dom/sink.lisp); bound by every constructing door, the compiled tier's output parameter.")
    ("*unicode-version*"        :context-field "The Unicode version the run answers from (src/text, U1 2026-10-22): a processor setting bound at a host's entry, a constant at each compiled site; part of the regex memo's key.")
    ("*language-version*"       :context-field "The language version in force, :3.1 or :4.0 (src/coercion-kernel); bound at each host's entry, a constant at each compiled site.")
    ("*static-namespace-bindings*" :context-field "The static context's in-scope namespaces (src/dom/navigator.lisp); a constant at each compiled site.")
    ("*default-element-namespace*" :context-field "The static context's default element/type namespace (src/dom/navigator.lisp); a constant at each compiled site.")
    ("*default-collation*"      :context-field "The static context's default collation (XPath 3.1 §2.1.1; src/collation); a constant at each compiled site.")
    ("*copy-landing*" :context-field "Where the copy being made lands, for the descendants XQuery 3.1 §3.9.1.3 and XQUF 3.0 §8.2.7 have inherit from it (src/dom/piece.lisp); bound at XQuery's and the Update Facility's copying sites, never by XSLT (internal record of 2026-12-05).")
    ("*stylesheet-namespace-nodes*" :context-field "Namespace nodes given by XSLT 3.0 §5.7.1's rule, not XQuery 3.1 §3.9.1.3's (src/dom/piece.lisp); a constant at the copying site.")
    ("*copy-strips-annotations*" :context-field "A copy under validation=\"strip\" (XSLT 3.0 §25.1; src/dom/piece.lisp); a constant at the copying site.")
    ("*construction-strips-annotations*" :context-field "A constructing instruction whose validation is strip (XSLT 3.0 §25.1; src/dom/piece.lisp); a constant at the site.")
    ("*copy-element-default-text*" :context-field "The schema defaults one validation found, which the deep copy after it gives as text (src/dom/piece.lisp); bound per validated copy.")
    ("*element-value-constraint-hook*" :context-field "The collector of one validation's element defaults (src/xsd/instance-validator.lisp); bound per validated copy, with the copy above.")
    ("*dtd-validation-sink*"    :context-field "The collector of one validating fetch's DTD findings (src/dom/dtd-model.lisp); bound per call for the parse, as parse-json's options are.")
    ("*vocabulary-scope*"       :transform-state "The stylesheet's schema vocabularies layered over the registry (src/xsd/symbol-walker.lisp); bound per compilation and per transform.")
    ("*annotate-not-known-elements*" :transform-state "Whether lax descent annotates an element no declaration governs xs:anyType, its validity notKnown (XSLT 3.0 §25.4.1 Validating Constructed Elements and Attributes; src/xsd/instance-validator.lisp): bound T per transform, NIL for fn:doc's own lax pass (internal record of 2026-12-06); T around XQuery's validate and fn:xsd-validator's assessment (XQuery 3.1 §3.21, spec:fn-40#xsd-validation “XSD validation”; internal record of 2026-12-07).")
    ("*annotating-vocabularies*" :transform-state "Every vocabulary that has annotated a document, which a type annotation is resolved in (src/xsd/instance-validator.lisp); a registry the run grows.")
    ("*change-recorder*"        :extension-seam "Who is told of each edit of a tree before it is made (src/dom/change.lisp, internal record of 2026-12-04): the change log's, bound for one set of edits; NIL for no one.")
    ("*document-order-index*"   :memo "Document-order numbering cached for a read-only extent (src/dom/navigator.lisp); bound fresh per transform and per evaluation.")
    ("*element-only-paths*"     :configuration "Element-only steps walk ELEMENT-CHILDREN; NIL is the reference engine, for a test to hold the two against each other (src/dom/navigator.lisp).")
    ("*builtin-registry*"       :declared-table "The XSD built-in types, populated once at load (src/xsd/registry.lisp).")
    ("*map-key-test*"           :extension-seam "Layer wiring: op:same-key, installed by the map package when it loads (src/xdm-map/hamt.lisp).")
    ("*map-key-canonical*"      :extension-seam "Layer wiring: op:same-key's canonical form, installed by the map package when it loads; XSLT 4.0 fn:key keys by it (src/xdm-map/hamt.lisp).")
    ("*relative-collation-base*" :extension-seam "Layer wiring: the static base URI a relative collation URI resolves against, installed by src/fn (src/collation).")
    ("*ebv-node-predicate*"     :extension-seam "Layer wiring: \"is this item a node?\" for the EBV, installed beneath it (src/types/registry.lisp).")
    ("*ebv-sequence-view*"      :extension-seam "Layer wiring: the EBV's view of a sequence carrier that is not a list (src/types/registry.lisp).")
    ("*schema-type-labeller*"   :extension-seam "Layer wiring: the XSD layer's printable name for a schema type (src/types/registry.lisp).")
    ("*annotation-content-variety-hook*" :extension-seam "Layer wiring: the schema layer's content variety of an annotation's type (src/dom/navigator.lisp).")
    ("*annotation-id-kind-hook*" :extension-seam "Layer wiring: the schema layer's ID / IDREF judgment for an annotation's type (src/dom/navigator.lisp).")
    ("*annotation-value-parser*" :extension-seam "Layer wiring: the schema layer's typed value of an annotated node (src/dom/navigator.lisp).")
    ("*default-attribute-materializer*" :extension-seam "Layer wiring: the schema layer's default / fixed attributes of an element (src/dom/navigator.lisp).")
    ("*kind-test-annotation-derives-from-p*" :extension-seam "Layer wiring: the schema layer's derivation test for element(N,T) / attribute(N,T) (src/dom/navigator.lisp).")
    ("*schema-declaration-type-fn*" :extension-seam "Layer wiring: the schema layer's declared type of a global element or attribute (src/dom/navigator.lisp).")
    ("*substitution-group-heads-fn*" :extension-seam "Layer wiring: the schema layer's substitution-group heads, for schema-element(N) (src/dom/navigator.lisp).")
    ("*type-alternative-test-fn*" :extension-seam "Layer wiring: eval's XPath for an xs:alternative test (XSD 1.1 §3.3.4.2; src/xsd/instance-validator.lisp).")
    ("*assertion-test-fn*" :extension-seam "Layer wiring: eval's XPath for XSD 1.1 assertions, xs:assert and the assertions facet (XSD 1.1 Part 1 §3.13.4.1, XSD 1.1 Part 2 §4.3.13.3; src/xsd/instance-validator.lisp; internal record of 2026-11-24).")
    ("*loaded-extensions*" :extension-seam "The optional extensions loaded and on (+OPTIONAL-EXTENSIONS+): an extension's system pushes its key on the global value at load; a test binds it to NIL to measure the off path (docs/backlog/xquery-update.xhtml).")
    ("*abbreviated-document-node-axis*" :compile-time-only "The axis an abbreviated document-node() step takes, bound by the pattern compiler around its parse (src/parser/grammar.lisp); patterns.lisp hosts both.")
    ;; internal record of 2026-12-15: a union node test's step, for a pattern's default priority
    ("*union-node-test-steps*" :compile-time-only "The steps with a union node test the parser writes, entered while the pattern compiler binds it around its parse (src/parser/grammar.lisp); read back by COMPILE-PATTERN for the step's default priority.")
    ("*union-node-test-members*" :compile-time-only "The member steps of a pattern's union-node-test alternatives, bound by COMPILE-PATTERN around PATTERN-FROM-IR, which compiles each at −0.5 (src/xslt/patterns.lisp).")
    ;; --- internal record of 2026-11-18 (decision of 2026-11-18): src/dom, src/xquery, src/xquery-update
    ;; and src/parser walked whole; one judgment each, from the docstring
    ;; and the files that mention it ------------------------------------
    ;; :context-field — one parse's or one evaluation's state
    ("*boundary-space-preserve*" :context-field "The module's boundary-space policy while the XQuery reader transforms it; bound per module.")
    ("*cl-qualified-names*"     :context-field "True only inside CODE-QUERY's door (internal record of 2026-11-18); bound there, read by the lexer.")
    ("*construction-mode*"      :context-field "The static context's construction mode (XQuery 3.1 §4.6), bound per module; a constant at each compiled site.")
    ("*copy-namespaces-mode*"   :context-field "The static context's copy-namespaces mode (XQuery 3.1 §4.9), bound per module.")
    ("*default-function-namespace*" :context-field "The module's default function namespace (XQuery 3.1 §4.13), bound per module transform.")
    ("*default-order-empty*"    :context-field "The static context's default order for empty sequences (XQuery 3.1 §4.7), bound per module.")
    ("*df-internal-frame*"      :context-field "The DOCTYPE flattener's frame for the internal subset; bound per DOCTYPE read.")
    ("*df-standalone*"          :context-field "Whether the document being flattened is standalone; bound per DOCTYPE read.")
    ("*displaced-current-value*" :context-field "The current value a parameter default's evaluation displaced; bound per default.")
    ("*dtd-model*"              :context-field "The DTD-MODEL the parse in progress records declarations into; bound per parse.")
    ("*element-namespace-fixed*" :context-field "Whether the module's default element namespace is fixed (XQuery 4.0); bound per module.")
    ("*enclosing-namespace-declarations*" :context-field "The namespace declarations of the enclosing direct constructors; bound per constructor.")
    ("*furthest*"               :context-field "The PEG reader's furthest position, for its error message; bound per parse.")
    ("*furthest-expecting*"     :context-field "What the PEG reader expected at *FURTHEST*; bound per parse.")
    ("*grammar*"                :context-field "The named grammar a PEG parse reads (XQuery, XPath, 3.1 or 4.0); bound per parse.")
    ("*length*"                 :context-field "The length of the text the PEG reader is reading; bound per parse.")
    ("*lexical*"                :context-field "True while a ws:explicit production matches (XQuery 3.1 A.2.4.1); bound per match.")
    ("*source*"                 :context-field "The text the PEG reader is reading; bound per parse.")
    ("*module-namespaces*"      :context-field "The prefix bindings of the XQueryX module being translated; bound per translation.")
    ("*output-xml-version*"     :context-field "The XML version being serialized; bound per serialization.")
    ("*pattern-productions*"    :context-field "The pattern grammar's productions a pattern parse reads; bound per parse.")
    ("*pending-update-list*"    :context-field "The XQuery Update pending update list in force (XQUF 3.0 §3.2); bound per snapshot.")
    ("*revalidation-mode*"      :context-field "The XQuery Update revalidation mode in the static context (XQUF 3.0 §3.1); bound by a module's revalidation declaration.")
    ("*reader-namespaces*"      :context-field "The prefixes the module being transformed binds; bound per module transform.")
    ("*reading-library-file*"   :context-field "The library module file whose text is being read; bound per module read.")
    ("*record-type-origin*"     :context-field "The module instance labeled record types are being declared for; bound per module.")
    ("*scan-standalone*"        :context-field "Whether the document SCAFFOLD-SCAN reads is standalone; bound per scan.")
    ("*scan-xml-version*"       :context-field "The XML version of the document being read; bound per scan.")
    ("*scan-decoded-limit*"     :context-field "The bytes the decoded side buffer of the tree being built may hold, NIL when no tree is built; bound per scan (internal record of 2026-12-07).")
    ("*html5-whatwg-corrections*" :context-field "True while the HTML5 backend parses for fn:parse-html; bound per parse.")
    ("*stream-tap-event*"       :context-field "The event the stream source's taps are being fired for; bound per event.")
    ("*stream-tap-pending*"     :context-field "The taps not yet run for the event being fired; bound per event.")
    ("*supplied-value-type-error*" :context-field "The error code a supplied value's conversion owes at this door; bound per door.")
    ("*undeclared-entities-resolved*" :context-field "The undeclared entities a parse noted; bound per parse by CALL-NOTING-UNDECLARED-ENTITIES.")
    ("*user-functions*"         :context-field "The active user-function registry; bound around module processing.")
    ("*streamed-trust*"         :context-field "The trust a streamed validator's restarts are offered under; bound per validation.")
    ("*implicit-namespace-bindings*" :context-field "The prefixes a name test resolves when neither the static context nor the element binds them; bound by its hosts.")
    ;; :transform-state — per-run registries and side tables
    ("*module-context-decls*"   :transform-state "Per query's module processing: each library module's context declarations.")
    ("*module-force-queue*"     :transform-state "Per query's module processing: the module scopes still to force.")
    ("*module-instances*"       :transform-state "Per query's module processing: module instances by namespace and location.")
    ("*query-schema-registry*"  :transform-state "Per query's module processing: the environment's schemas and every module's imports by namespace (internal record of 2026-12-05).")
    ("*read-borrows*"           :transform-state "The live read borrows of mutable trees, innermost first; a run's.")
    ("*revalidation-marks*"     :transform-state "The nodes upd:removeType marked for revalidation (XQUF 3.0 §8.2.5); bound per upd:applyUpdates.")
    ("*non-inheriting-elements*" :transform-state "Result-tree elements built with inherit-namespaces=\"no\"; a side table of the run's trees.")
    ("*constructed-document-p*" :transform-state "Document -> T for a temporary tree an instruction built; a side table of the run's trees.")
    ("*document-base-uris*"     :transform-state "Document -> base URI for backends that carry none; a side table of the run's trees.")
    ("*document-unparsed-entities*" :transform-state "Document -> its unparsed entities (XDM 3.1 §5.5); a side table of the run's trees.")
    ("*fxml-tree-creation-orders*" :transform-state "FXML document -> its creation order; a side table of the run's trees.")
    ("*admitted-documents*"     :memo "Foreign tree root -> its piece copy, made once by ADMIT-NODE at an engine door; weak on the foreign root (internal record of 2026-11-19).")
    ("*foreign-origins*"        :memo "Piece copy root -> the foreign root ADMIT-NODE copied, FOREIGN-ORIGIN's way back; weak on the copy (internal record of 2026-11-19).")
    ("*slice-entity-bases*"     :transform-state "Scaffold document -> each entity's base URI; a side table of the run's trees.")
    ("*stream-snapshots*"       :transform-state "Stream node -> the tree copy a degrade took (XSLT 3.0 §19); a side table of the run's streams.")
    ("*stream-has-children*"    :transform-state "Stream node -> whether it has a child, kept once peeked (F&O 3.1 §13.2; internal record of 2026-12-02 H6); a side table of the run's streams.")
    ("*suppress-indentation-case-warned*" :transform-state "The suppress-indentation values already warned about; a run's record.")
    ;; :configuration — a host switch, constant for a run
    ("*dtd-expansion-limit*"    :configuration "Characters of parameter-entity replacement one DOCTYPE may expand to.")
    ("*in-memory-tree-record-limit*" :configuration "The most records one in-memory tree holds, 2^31−1 (its 32-bit record indexes); past it the builder refuses, XPDY0130 (internal record of 2026-12-07). Lowered only by cells.")
    ("*in-memory-tree-byte-limit*" :configuration "The most bytes a parsed tree's source, and its decoded side buffer, hold, 2^31−1 (32-bit offsets); past it the builder refuses, XPDY0130 (internal record of 2026-12-07). Lowered only by cells.")
    ("*document-depth-limit*"   :configuration "The deepest a parsed document's elements may nest, and the HTML, Turtle and SPARQL readers' nesting, 2,000 by default; past it the parse refuses, XPDY0130 (internal record of 2026-12-15). A host may raise it.")
    ("*regex-pattern-length-limit*" :configuration "The longest regular expression the regex library is handed, 10,000 characters by default; past it XPDY0130, before it is compiled (internal record of 2026-12-17).")
    ("*regex-capture-group-limit*" :configuration "The most capturing groups a regular expression the regex library is handed may hold, 1,000 by default; past it XPDY0130 (internal record of 2026-12-17).")
    ("*document-new-namespace-limit*" :configuration "The most namespace names new to the image one parse may meet, none by default, 1,000 under the transform-untrusted profile; past it XPDY0130 (internal record of 2026-12-17).")
    ("*document-new-name-limit*" :configuration "The most names new to the image one parse may meet, none by default, 10,000 under the transform-untrusted profile; past it XPDY0130 (internal record of 2026-12-17).")
    ("*picture-width-limit*"    :configuration "The widest a date/time picture's width modifier may ask, 10,000 characters by default; past it the picture is refused, XPDY0130, before anything is padded (internal record of 2026-12-15). A host may raise it.")
    ("*numeric-digit-limit*"    :configuration "The most decimal digits an xs:integer or xs:decimal may have in its integer part and in its fraction, 100,000 by default; past it a numeral is refused before it is read and a result as it is made, each door with its own code (internal record of 2026-12-15). A host may raise it, or bind NIL for none.")
    ("*conformance-causes*"     :declared-table "The causes of a wrong answer a run can meet, each its name, section and what is done (internal record of 2026-12-03); read when one is first noted.")
    ("*conformance-collector*"  :transform-state "The notices a caller is collecting, or NIL, and then a site does nothing (internal record of 2026-12-03); bound by CALL-COLLECTING-CONFORMANCE-NOTICES.")
    ("*readings-decided*"       :transform-state "The API door's record of the readings that decided part of its run, or NIL (no door bound a profile); bound by CALL-AT-READING-DOOR, kept by READING-DECIDES, read when an error leaves the run so it can name them (internal record of 2026-12-09, decision of 2026-12-09).")
    ("*conformance-location*"   :configuration "The module a conformance notice names, the caller's :location.")
    ("*internal-size-contract-policy*" :configuration "The failure dial at the engine's internal size-contract boundaries.")
    ("*stream-producer-timeout*" :configuration "Seconds a stream consumer waits for the producer.")
    ("*stream-queue-capacity*"  :configuration "Batches a stream producer may run ahead.")
    ("*stream-window-octets*"   :configuration "Octets a bounded reader reads per refill.")
    ("*trust-expath-file*"      :configuration "Whether the optional EXPath File module may touch the file system; granted at the trust boundary.")
    ("*undeclared-entities*"    :configuration "What the XML reader does with an undeclared general entity reference.")
    ("*module-locations*"       :configuration "Where library modules live, as a host supplies them.")
    ;; :extension-seam — a host- or extension-supplied hook
    ("*declaration-annotation-readers*" :extension-seam "An optional extension's annotation-like declaration readers, by production.")
    ("*prolog-declaration-readers*" :extension-seam "An optional extension's prolog declaration readers, by production.")
    ;; internal record of 2026-11-25: a library module's own static context
    ("*module-default-settings*" :extension-seam "An optional extension's settings for a module, main or library, that does not declare them, by extension.")
    ;; internal record of 2026-11-26: an inline function item's own static context
    ("*inline-function-static-context*" :extension-seam "An optional extension's settings an inline function item closes over where it is made, by stamp head.")
    ;; internal record of 2026-11-24: an extension's prolog setter in XQueryX, both ways
    ("*setter-emitters*"        :extension-seam "An optional extension's prolog setter writers, by the inner stamp each writes.")
    ("*setter-readers*"         :extension-seam "An optional extension's prolog setter readers, by XQueryX element name.")
    ("*grammar-extensions*"     :extension-seam "The grammar extensions of the optional extensions loaded.")
    ("*query-extensions*"       :extension-seam "The wrappers optional extensions put around a whole query's evaluation.")
    ("*html-parser*"            :extension-seam "The HTML parser PARSE-HTML-DOCUMENT dispatches on.")
    ("*dtd-mark-hook*"          :extension-seam "A function the DTD model's marks are also handed to.")
    ("*external-variable-value*" :extension-seam "A host's answer for an external variable's value.")
    ;; :debug-hook — observability
    ("*document-order-index-builds*" :debug-hook "How many document-order indexes were built rather than reused; a counter for tests.")
    ;; :declared-table — constant data built at load
    ("*actions*"                :declared-table "The XQuery reader's production actions, built at load.")
    ("*adopted-40-productions*" :declared-table "The XQuery 4.0 productions the reader reads under 4.0.")
    ("*adopted-xpath-40-productions*" :declared-table "The XPath 4.0 productions the reader's XPath mode reads.")
    ("*anchor-graph*"           :declared-table "The grammar's anchor graph, built at load.")
    ("*binary-operator-levels*" :declared-table "The binary operators by binding power.")
    ("*charclasses*"            :declared-table "The PEG grammar's character classes.")
    ("*clauses*"                :declared-table "XQueryX element name -> its translator.")
    ("*constructor-emitters*"   :declared-table "The XQueryX emitters an axis shares with a computed constructor.")
    ("*emitters*"               :declared-table "IR head -> its XQueryX emitter.")
    ;; internal record of 2026-11-23: the XQuery Update Facility's XQueryX (src/xquery-update/xqueryx.lisp)
    ("*core-flwor-emitter*"     :declared-table "The core's :FLWOR emitter, which a FLWOR that is no copy modify falls back to; taken once at load.")
    ("*xqxuf-declared*"         :context-field "Whether an enclosing element of the XQueryX being written declares the xqxuf prefix; bound per element.")
    ("*findings*"               :declared-table "The reader's findings, recorded at load by DEFINE-FINDING.")
    ("*grammar-notes*"          :declared-table "The XQuery REC's note catalogue.")
    ("*grammar-prose*"          :declared-table "Anchor -> the specification's own words.")
    ("*grammar-xpath-31*"       :declared-table "The XPath 3.1 REC's grammar registrations.")
    ("*grammar-xpath-40*"       :declared-table "The XPath 4.0 draft's grammar registrations.")
    ("*html-boolean-attributes*" :declared-table "HTML boolean attributes by element, for the html output method.")
    ("*html-boolean-global-attributes*" :declared-table "HTML boolean attributes minimised on any element.")
    ("*html-empty-content-model-names*" :declared-table "The HTML elements with an empty content model.")
    ("*html-formatted-element-names*" :declared-table "The HTML elements inside which no indentation is added.")
    ("*html-inline-element-names*" :declared-table "The HTML inline elements, not indented beside.")
    ("*html-raw-text-element-names*" :declared-table "The HTML elements whose content is not escaped.")
    ("*html-uri-attribute-names*" :declared-table "The HTML attributes whose values are URIs.")
    ("*html-void-element-names*" :declared-table "The HTML5 void elements.")
    ("*note-implementations*"   :declared-table "Grammar note anchor -> its implementations, recorded at load.")
    ("*operator-preceding-tokens*" :declared-table "The tokens after which the lexer reads an operator.")
    ("*overrides*"              :declared-table "Production -> the override a grammar note installs at load.")
    ("*printers*"               :declared-table "IR head -> its XQuery printer.")
    ("*production-order*"       :declared-table "The productions in specification order.")
    ("*productions*"            :declared-table "The XQuery 3.1 productions.")
    ("*productions-40*"         :declared-table "The XQuery 4.0 draft's productions.")
    ("*productions-xpath-31*"   :declared-table "The XPath 3.1 productions.")
    ("*productions-xpath-40*"   :declared-table "The XPath 4.0 draft's productions.")
    ("*prose-order*"            :declared-table "The grammar prose's anchors in artefact order.")
    ("*reserved-function-names*" :declared-table "XQuery 3.1 A.3's reserved function names.")
    ("*reserved-function-names-40*" :declared-table "XQuery 4.0 A.4's reserved function names.")
    ("*terminal-classes*"       :declared-table "XQuery 3.1 A.2.2's delimiting and non-delimiting terminals.")
    ("*terminal-classes-40*"    :declared-table "XQuery 4.0 A.3.2's delimiting and non-delimiting terminals.")
    ("*unreserved-name-keywords-40*" :declared-table "XQuery 4.0 A.1.2's unreserved-name keywords.")
    ("*pd-empty-eq-table*"      :declared-table "A shared empty EQ table, made once.")
    ("*pd-empty-eql-table*"     :declared-table "A shared empty EQL table, made once.")
    ("*pd-empty-equal-table*"   :declared-table "A shared empty EQUAL table, made once.")
    ("*pd-empty-cards*"         :declared-table "A shared empty CARDS column, made once (internal record of 2026-11-25).")
    ("*pd-empty-type-names*"    :declared-table "A shared unwritten TYPE-NAMES column, made once (internal record of 2026-11-25).")
    ("*xmlns-package*"          :declared-table "The reserved xmlns prefix package, made once.")
    ("*no-namespace-package*"   :declared-table "The home of names in no namespace, made once (src/vocab/eqname.lisp).")
    ("*engine-scope-specials*"  :declared-table "The specials WITH-ENGINE-SCOPE binds fresh, the census's :FRESH rows (internal record of 2026-11-19).")
    ("*in-engine-scope*"        :context-field "Inside the outermost engine scope of this thread: an inner entry binds nothing (internal record of 2026-11-19).")
    ("*evaluation-quota*"       :configuration "The host's limits on each evaluation (steps, deadline, the ledger's memory, stack, the fold's budget); NIL, none, by default. Bound by WITH-EVALUATION-QUOTA (internal record of 2026-11-22).")
    ("*host-refuse-line*"       :configuration "The host's REFUSE line, the image's level past which a new arming is refused quota-host; NIL for (dynamic space - nursery)/2 (internal record of 2026-11-24, decisions of 2026-11-24, 2026-11-24).")
    ("*host-hard-line*"         :configuration "The host's HARD line, past which the armed evaluation with the largest ledger is refused; NIL for the REFUSE line and a quarter nursery (internal record of 2026-11-24, decision of 2026-11-24).")
    ("*host-guard*"             :transform-state "The image's host guard — its level after the last collection (the after-GC hook writes it), the armed ceilings' sum, the meters armed now; made once, never bound: the image's state, not a request's (internal record of 2026-11-24).")
    ("*materialize-limit*"      :configuration "The most items a range is materialised into (XPDY0130 past it; NIL, no limit); read by the ledger's `to' so a range past it, never made, is not asked for (internal record of 2026-11-22).")
    ("*meter*"                  :context-field "The meter of the evaluation running on this thread: bound at the outermost engine scope when a quota is set, and to the fold's for a compilation; every dispatch ticks it (internal record of 2026-11-22).")
    ("*ledger*"                 :context-field "The meter whose ledger this thread's asks are made to — *METER* when it keeps one, else NIL — bound beside *METER*: an unarmed ask is one test of it (internal record of 2026-11-23).")
    ;; :memo — caches not named so
    ("*namespace-nodes*"        :memo "Element -> the namespace nodes the axis made for it, so one node per binding is one object (XDM 3.1 §6.4.1).")
    ("*xdm-empty-scope*"        :memo "The derived scope of a node with no raw bindings, computed once.")
    ("*xsd-validated-documents*" :memo "A parsed document -> its validated copies.")
    ;; internal record of 2026-12-05 (decisions of 2026-12-05, 2026-12-05): the undo journal, src/dom/edit-journal.lisp and edit-set.lisp
    ("*edit-set*"               :context-field "The innermost open edit set (XQUF 3.0 §8.2.3 upd:applyUpdates' atomicity): bound per set by CALL-WITH-EDIT-SET, read at each JOURNALED-SETF site; NIL, no set open.")
    ("*edit-history-window*"    :configuration "How many committed sets each document's edit history keeps (decision of 2026-12-05); read at a commit and a history read.")
    ("*edit-histories*"         :transform-state "Piece document -> its edit history, the change records of its committed sets (decision of 2026-12-05); weak on the document, synchronized."))
  "One judgment per eval-time `*special*`: (NAME ROLE REASON), NAME
   the lowercase symbol name. `+name+` constants take :declared-constant
   by convention and are not here. CHECK holds this list CLOSED against
   the census in both directions.")

(defparameter *engine-scope*
  '(;; :fresh — run state a request writes for itself and nothing reads
    ;; after it: WITH-ENGINE-SCOPE binds each fresh (src/dom/engine-scope.lisp)
    ("*current-instruction*" :fresh)
    ;; (*scan-standalone* retired, internal record of 2026-12-01: SCAFFOLD-SCAN binds it per
    ;; scan, and its one writer runs inside that binding — the census sees
    ;; the binding since the scan's source reads without `#.')
    ("*pending-atomic*" :fresh)
    ("*suppress-indentation-case-warned*" :fresh) ("*top-level-item-seen*" :fresh)
    ("*variable-evaluation-errors*" :fresh)
    ;; :registration — written at load by a definition macro or a REGISTER-
    ;; function, read by every request; a request never writes one
    ("*actions*" :registration) ("*adopted-40-productions*" :registration)
    ("*adopted-xpath-40-productions*" :registration) ("*anchor-graph*" :registration)
    ("*clauses*" :registration) ("*declaration-annotation-readers*" :registration)
    ("*declared-function-providers*" :registration) ("*emitters*" :registration)
    ("*extension-function-providers*" :registration) ("*findings*" :registration)
    ("*reading-switches*" :registration)
    ("*fn-signatures*" :registration) ("*fn-variadic-signatures*" :registration)
    ("*function-libraries*" :registration) ("*grammar-extensions*" :registration)
    ("*extension-elements*" :registration)
    ("*grammar-notes*" :registration) ("*grammar-prose*" :registration)
    ("*grammar-xpath-40*" :registration) ("*ir-extension-forms*" :registration)
    ("*note-implementations*" :registration) ("*overrides*" :registration)
    ("*printers*" :registration) ("*production-order*" :registration)
    ("*productions*" :registration) ("*productions-40*" :registration)
    ("*productions-xpath-31*" :registration) ("*productions-xpath-40*" :registration)
    ("*prolog-declaration-readers*" :registration) ("*prose-order*" :registration)
    ("*module-default-settings*" :registration)
    ("*inline-function-static-context*" :registration)
    ("*setter-emitters*" :registration) ("*setter-readers*" :registration)
    ("*query-extensions*" :registration) ("*reserved-function-names*" :registration)
    ("*reserved-function-names-40*" :registration) ("*result-delivery-schemes*" :registration)
    ("*spec-rules*" :registration) ("*terminal-classes*" :registration)
    ("*terminal-classes-40*" :registration) ("*text-fragment-interpreters*" :registration)
    ("*unreserved-name-keywords-40*" :registration) ("*uri-scheme-handlers*" :registration)
    ;; :memo — built once, or per key, from what was loaded: the contents a
    ;; function of the key, so a request that reads another's entry reads
    ;; what it would have built
    ("*builtin-item-signatures*" :memo) ("*builtin-record-entries*" :memo)
    ("*charclasses*" :memo) ("*derived-table-prefixes*" :memo)
    ("*empty-binds-default-positions*" :memo) ("*fn-40-only-symbols*" :memo)
    ("*fn-40-only-table*" :memo) ("*fn-40-return-types*" :memo)
    ("*fn-signature-index*" :memo) ("*fn-signature-index-40*" :memo)
    ("*number-symbols*" :memo) ("*plural-rules*" :memo) ("*rbnf-locales*" :memo)
    ("*rbnf-rule-set-order*" :memo) ("*sequence-vector-last*" :memo)
    ("*interned-variables-last*" :memo)
    ("*as-plan-recent-next*" :memo) ("*cast-target-family-table*" :memo)
    ("*stream-group-plans*" :memo)
    ("*stream-kernel-plans*" :memo) ("*xdm-empty-scope*" :memo)
    ("*stream-snapshot-irs*" :memo) ("*stream-group-map-ctors*" :memo)
    ("*stream-focus-bodies*" :memo)
    ;; :object-keyed — a property filed against an object (a document, an
    ;; element, a result, a node) that outlives the call that filed it and is
    ;; read through another: only a holder of the key can read the entry
    ("*constructed-document-p*" :object-keyed) ("*document-base-uris*" :object-keyed)
    ("*document-unparsed-entities*" :object-keyed) ("*document-uris*" :object-keyed)
    ("*dtd-valid-documents*" :object-keyed) ("*fxml-tree-creation-orders*" :object-keyed)
    ("*key-index-representatives*" :object-keyed) ("*namespace-nodes*" :object-keyed)
    ("*non-inheriting-elements*" :object-keyed) ("*result-output-specs*" :object-keyed)
    ("*slice-entity-bases*" :object-keyed) ("*stream-snapshots*" :object-keyed)
    ("*stream-has-children*" :object-keyed)
    ("*xsd-validated-documents*" :object-keyed)
    ;; the foreign door's memo and its way back, keyed weakly by the caller's
    ;; root and by the copy's root: one copy per document across requests is
    ;; what internal record of 2026-11-19 measured and pins (foreign-doors' D1 "one copy")
    ("*admitted-documents*" :object-keyed) ("*foreign-origins*" :object-keyed)
    ;; the count of documents' mounts (internal record of 2026-11-26): a mount is filed against a
    ;; lazy assembly's part, which outlives the request that reached it, and
    ;; a later request's document order reads it through the count
    ("*mounted-documents*" :object-keyed)
    ;; a document's edit history (internal record of 2026-12-05, decision of 2026-12-05): filed against
    ;; the piece document a committed set changed, read by a later request
    ;; that holds it
    ("*edit-histories*" :object-keyed)
    ;; :compile-to-run — filed against a compiled stylesheet by the compile,
    ;; read by a later transform of it
    ("*function-optional-defaults*" :compile-to-run) ("*globals-in-own-scope*" :compile-to-run)
    ("*static-global-sources*" :compile-to-run)
    ("*xslt-40-declared-versions*" :compile-to-run) ("*xslt-40-functions-reported*" :compile-to-run)
    ;; :caller-owned — a channel the caller binds before the call and reads
    ;; after it (a sink, a counter a guard reads)
    ("*document-order-index-builds*" :caller-owned)
    ("*stream-degrades*" :caller-owned) ("*stream-door-counts*" :caller-owned)
    ("*xsl-message-sink*" :caller-owned) ("*xsl-warning-sink*" :caller-owned)
    ;; :identity-allocator — every tree's creation order comes from it:
    ;; bound fresh, two requests' trees would take the same order (XDM 3.1
    ;; §2.4 asks a stable order between trees)
    ("*document-creation-counter*" :identity-allocator))
  "(NAME JUDGMENT), NAME the lowercase symbol name: WITH-ENGINE-SCOPE's
   judgment of every eval-time special a run writes to its GLOBAL value
   (GLOBALLY-WRITTEN; internal record of 2026-11-19, decision of 2026-11-19). :FRESH ones the scope binds
   to a fresh value at the outermost engine entry
   (src/dom/engine-scope.lisp's *ENGINE-SCOPE-SPECIALS*, which
   ENGINE-SCOPE-TABLE renders); every other judgment names why it stays
   SHARED, each shown by a measurement or a pin in internal record of 2026-11-19
   (tools/engine-host-isolation.lisp). CHECK holds it CLOSED both ways
   against GLOBALLY-WRITTEN, and the :FRESH rows equal to the macro's table:
   a new special written at eval time and neither bound nor judged is red.")

(defparameter +role-order+
  '(:context-field :transform-state :configuration :extension-seam
    :debug-hook :analysis-state :compile-time-only :registration :declared-table :memo))

(defun role-entry (name)
  (assoc (string-downcase (symbol-name name)) *roles* :test #'string=))

;;; ===================================================================
;;; Reading
;;; ===================================================================

(defun repo-file (rel)
  (merge-pathnames rel (asdf:system-source-directory :cl-xml-vocabularies)))

(defun project-relative (path)
  (let* ((root (namestring (asdf:system-source-directory :cl-xml-vocabularies)))
         (full (namestring path)))
    (if (and (> (length full) (length root)) (string= root (subseq full 0 (length root))))
        (subseq full (length root))
        full)))

(defun source-files ()
  "Every .lisp under *DIRECTORIES*, and each of *FILES*, project-relative,
   sorted."
  (sort (append (loop for dir in *directories*
                      nconc (mapcar #'project-relative
                                    (directory (repo-file (concatenate 'string dir "*.lisp")))))
                (copy-list *files*))
        #'string<))

(define-condition missing-package (error)
  ((file :initarg :file :reader missing-package-file)
   (name :initarg :name :reader missing-package-name))
  (:report (lambda (c s)
             (format s "specials-census: REFUSING — ~a names package ~a, which is not in this image, so the census would read that file wrong (its symbols interned elsewhere, or its forms dropped). Load cl-xml-vocabularies/impl and cl-xml-vocabularies/xquery first (this file's usage header)."
                     (missing-package-file c) (missing-package-name c))))
  (:documentation "Signalled by READ-FORMS when a file the census reads names
   a package — by in-package, or a pkg: prefix — that the image does not
   have (review R-F8, internal record of 2026-11-09). EMIT and CHECK refuse on it."))

(defun read-forms (rel &key (missing :refuse))
  "The top-level forms of REL, each with the package it was read in,
   following `in-package` as the file does. A form the reader cannot
   read is skipped, as tools/ir-manifest-conformance.lisp skips them —
   but not for a MISSING PACKAGE, an in-package or a pkg: prefix naming a
   package this image does not have. With MISSING :REFUSE (every file
   the census classifies or reads for mentions) that signals
   MISSING-PACKAGE, naming the file and the package: reading on would
   intern the file's symbols in the wrong package or drop its forms, and
   the census would answer for the image, not the source (review R-F8,
   internal record of 2026-11-09 S1: with /impl alone stp-sink's stp: forms were dropped and
   CHECK blamed the source, STALE). With :SKIP (NAMED-CLOSURE's walk of
   the rest of src/, 52 files of systems no census image loads) such a
   file reads as no forms and such a form is skipped: nothing a file the
   census reads can mention lives in a package that is not loaded."
  (let ((*package* (find-package "CL-USER"))
        (*read-eval* nil)
        (out '()))
    (with-open-file (s (repo-file rel) :external-format :utf-8)
      (loop for form = (handler-case (read s nil :eof)
                         (package-error (c)
                           (let ((name (package-error-package c)))
                             (if (and (eq missing :refuse) name (not (find-package name)))
                                 (error 'missing-package :file rel :name name)
                                 :skip)))
                         (error () :skip))
            until (eq form :eof)
            do (when (and (consp form) (eq (car form) 'in-package))
                 (let ((p (find-package (string (second form)))))
                   (cond (p (setf *package* p))
                         ((eq missing :refuse)
                          (error 'missing-package :file rel :name (string (second form))))
                         (t (return-from read-forms '())))))
               (unless (eq form :skip) (push form out))))
    (nreverse out)))

(defun form-label (form)
  "TYPE NAME for a top-level form, or just TYPE."
  (if (and (consp form) (symbolp (car form)))
      (let ((name (and (consp (cdr form)) (second form))))
        (if (and name (symbolp name))
            (format nil "~(~a ~a~)" (car form) name)
            (format nil "~(~a~)" (car form))))
      "?"))

(defun special-definition-p (form)
  (and (consp form) (member (car form) '(defvar defparameter))
       (consp (cdr form)) (symbolp (second form))))

(defun docstring-line (form)
  "The first line of a defvar/defparameter docstring, or NIL."
  (let ((doc (and (consp form) (fourth form))))
    (when (stringp doc)
      (let* ((nl (position #\Newline doc))
             (line (string-trim " " (subseq doc 0 (or nl (length doc))))))
        (if (> (length line) 96) (concatenate 'string (subseq line 0 95) "…") line)))))

(defun mentions (form symbols)
  "The subset of SYMBOLS mentioned anywhere in FORM (EQ), walking dotted
   structure safely."
  (let ((found '()))
    (labels ((walk (x)
               (loop while (consp x)
                     do (let ((y (car x)))
                          (cond ((consp y) (walk y))
                                ((and (symbolp y) (member y symbols :test #'eq))
                                 (pushnew y found))))
                        (setf x (cdr x)))
               (when (and x (symbolp x) (member x symbols :test #'eq))
                 (pushnew x found))))
      (walk (list form)))
    found))

(defun basename (rel) (pathname-name rel))

;;; ===================================================================
;;; Classifying
;;; ===================================================================

(defun declared-constant-name-p (name)
  "Is NAME spelled `+name+`, the declared-constant convention?"
  (let ((n (symbol-name name)))
    (and (> (length n) 1) (char= (char n 0) #\+) (char= (char n (1- (length n))) #\+))))

(defun classify (name sites)
  "SITES is a list of (rel . label). See the file header for the classes."
  (let ((n (symbol-name name)))
    (cond
      ((declared-constant-name-p name) :declared-constant)
      ;; MEMO, not MEMORY: *IN-MEMORY-TREE-RECORD-LIMIT* (internal record of 2026-12-07) is no memo
      ((or (and (search "MEMO" n) (not (search "MEMORY" n))) (search "CACHE" n)) :memo)
      ((null sites) :unmentioned)
      ((every (lambda (s) (member (basename (car s)) *analysis-files* :test #'string=)) sites)
       :analysis)
      ((every (lambda (s) (or (member (basename (car s)) *analysis-files* :test #'string=)
                              (member (basename (car s)) *compile-time-files* :test #'string=)))
              sites)
       :compile-time)
      (t :eval-time))))

(defun census ()
  "A list of plists: :name :file :doc :class :role :sites, sorted by
   class then name. Sites exclude the defining form itself. :role is
   the role keyword for an eval-time special with an entry in *ROLES*,
   else NIL."
  (let* ((files (source-files))
         (forms (loop for rel in files
                      nconc (mapcar (lambda (f) (cons rel f)) (read-forms rel))))
         (defs (append
                (loop for (rel . form) in forms
                      when (special-definition-p form)
                        collect (list :name (second form) :file rel :form form
                                      :doc (docstring-line form)))
                ;; *NAMED-SPECIALS*: the named definitions only; the rest of
                ;; each file is neither censused nor read for mentions. A
                ;; file gone is NAMED-CLOSURE's to report, not a crash here.
                (loop for (rel . names) in *named-specials*
                      nconc (loop for form in (and (probe-file (repo-file rel)) (read-forms rel))
                                  when (and (special-definition-p form)
                                            (member (string-downcase (symbol-name (second form)))
                                                    names :test #'string=))
                                    collect (list :name (second form) :file rel :form form
                                                  :doc (docstring-line form))))))
         (symbols (remove-duplicates (mapcar (lambda (d) (getf d :name)) defs))))
    (let ((sites (make-hash-table :test #'eq))
          ;; the readers of a *FILES* special, read for MENTIONS only (their
          ;; own specials are not censused)
          (forms (append forms
                         (loop for rel in *mention-files*
                               nconc (mapcar (lambda (f) (cons rel f)) (read-forms rel))))))
      (loop for (rel . form) in forms
            do (dolist (sym (mentions form symbols))
                 (unless (and (special-definition-p form) (eq (second form) sym))
                   (push (cons rel (form-label form)) (gethash sym sites)))))
      (sort
       (loop for d in defs
             for name = (getf d :name)
             for s = (reverse (gethash name sites))
             for class = (classify name s)
             collect (list :name name :file (getf d :file) :doc (getf d :doc)
                           :class class
                           :role (and (eq class :eval-time) (second (role-entry name)))
                           :sites s))
       (lambda (a b)
         (let ((ca (symbol-name (getf a :class))) (cb (symbol-name (getf b :class))))
           (if (string= ca cb)
               (string< (symbol-name (getf a :name)) (symbol-name (getf b :name)))
               (string< ca cb))))))))

(defun roles-closure (&optional (rows (census)))
  "Both directions. Returns (values UNROLED ORPHANED): eval-time
   specials with no entry in *ROLES*, and *ROLES* names that match no
   eval-time special (renamed, reclassified or gone)."
  (let* ((eval-time (remove :eval-time rows :key (lambda (r) (getf r :class)) :test-not #'eq))
         (names (mapcar (lambda (r) (string-downcase (symbol-name (getf r :name)))) eval-time))
         (unroled (loop for r in eval-time unless (getf r :role) collect (getf r :name)))
         (orphaned (loop for (n) in *roles* unless (member n names :test #'string=) collect n)))
    (values unroled orphaned)))

(defun in-directories-p (rel)
  (some (lambda (d) (eql 0 (search d rel))) *directories*))

(defun named-closure ()
  "Both directions, re-enumerated from the source. Returns (values
   MISSING STALE), each a list of \"FILE NAME\" strings: MISSING the
   specials under src/ outside *DIRECTORIES* and *FILES* — not spelled
   `+name+`, the declared-constant convention — that a form in
   *DIRECTORIES* mentions, with no *NAMED-SPECIALS* entry; STALE the
   entries that no longer name such a special (moved, renamed, removed,
   or no longer mentioned)."
  (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
         (outside (remove-if (lambda (rel) (or (in-directories-p rel)
                                               (member rel *files* :test #'string=)))
                             (mapcar #'project-relative
                                     (directory (merge-pathnames "src/**/*.lisp" root)))))
         (defs (loop for rel in outside
                     ;; :SKIP — the rest of src/ includes systems no census
                     ;; image loads (READ-FORMS says why that is sound)
                     nconc (loop for form in (read-forms rel :missing :skip)
                                 when (and (special-definition-p form)
                                           (not (declared-constant-name-p (second form))))
                                   collect (cons (second form) rel))))
         (mentioned (make-hash-table :test #'eq))
         (symbols (mapcar #'car defs)))
    (dolist (rel (source-files))
      (unless (member rel *files* :test #'string=)
        (dolist (form (read-forms rel))
          (dolist (sym (mentions form symbols))
            (setf (gethash sym mentioned) t)))))
    (let ((qualifying
            (remove-duplicates
             (loop for (sym . rel) in defs
                   when (gethash sym mentioned)
                     collect (format nil "~a ~(~a~)" rel (symbol-name sym)))
             :test #'string=))
          (listed (loop for (rel . names) in *named-specials*
                        nconc (mapcar (lambda (n) (format nil "~a ~a" rel n)) names))))
      (values (sort (set-difference qualifying listed :test #'string=) #'string<)
              (sort (set-difference listed qualifying :test #'string=) #'string<)))))

(defun named-count ()
  (loop for (nil . names) in *named-specials* sum (length names)))

;;; ===================================================================
;;; Rendering
;;; ===================================================================

(defparameter +class-order+
  '(:eval-time :compile-time :analysis :memo :declared-constant :unmentioned))

(defun sites-by-file (sites)
  "SITES grouped as (basename . count), sorted by basename."
  (let ((counts '()))
    (dolist (s sites)
      (let ((cell (assoc (basename (car s)) counts :test #'string=)))
        (if cell (incf (cdr cell)) (push (cons (basename (car s)) 1) counts))))
    (sort counts #'string< :key #'car)))

(defun md-escape (s)
  (with-output-to-string (o)
    (loop for c across s do (when (char= c #\|) (write-char #\\ o)) (write-char c o))))

(defun render-engine-scope (stream rows)
  "The census document's engine-scope section: each eval-time special of
   ROWS written to its global value at run time, how, and *ENGINE-SCOPE*'s
   judgment of it — :fresh, bound by WITH-ENGINE-SCOPE, or why it stays
   shared."
  (let ((written (globally-written rows)))
    (format stream "## The engine scope (`with-engine-scope`)~%~%")
    (format stream "The ~d eval-time specials a run writes to their GLOBAL value — nothing binds them anywhere, and a definition sets them (`setf-global`) or writes into their value (`mutated-global`) — and the judgment `*engine-scope*` in `tools/specials-census.lisp` makes of each (internal record of 2026-11-19): `fresh`, bound to a fresh value at the outermost engine entry by `with-engine-scope` (`src/dom/engine-scope.lisp`), or SHARED for the reason named — `registration` (written at load, read by every request), `memo` (contents a function of the key), `object-keyed` (a property of an object that outlives the call), `compile-to-run` (filed by a compile, read by a later transform), `caller-owned` (bound by the caller, read after the call), `identity-allocator` (the creation counter tree order comes from). The suite holds the list closed and the `fresh` rows equal to the macro's table.~%~%"
            (length written))
    (format stream "| judgment | count |~%|---|---|~%")
    (dolist (j '(:fresh :registration :memo :object-keyed :compile-to-run :caller-owned :identity-allocator))
      (let ((n (count-if (lambda (e) (eq (second (assoc (string-downcase (symbol-name (first e))) *engine-scope* :test #'string=)) j))
                         written)))
        (when (plusp n) (format stream "| ~(~a~) | ~d |~%" j n))))
    (format stream "~%| special | written | judgment |~%|---|---|---|~%")
    (dolist (e written)
      (format stream "| `~(~a~)` | ~(~a~) | ~:[**unjudged**~;~:*~(~a~)~] |~%"
              (first e) (second e)
              (second (assoc (string-downcase (symbol-name (first e))) *engine-scope* :test #'string=))))
    (terpri stream)))

(defun render (stream)
  (let* ((rows (census))
         (eval-rows (remove :eval-time rows :key (lambda (r) (getf r :class)) :test-not #'eq)))
    (format stream "<!-- made: generated -->~%# Specials census — ~{~a~^, ~}~@[, with ~{~a~^, ~}~]~%~%"
            (mapcar (lambda (d) (string-right-trim "/" d)) *directories*) *files*)
    (format stream "GENERATED FILE — do not hand-edit. Regenerate with, from the project root:~%~%")
    (format stream "    sbcl --non-interactive --load ~~/quicklisp/setup.lisp \\~%")
    (format stream "         --eval '(asdf:load-system \"cl-xml-vocabularies/impl\")' \\~%")
    (format stream "         --eval '(asdf:load-system \"cl-xml-vocabularies/xquery\")' \\~%")
    (format stream "         --eval '(load \"tools/specials-census.lisp\")' \\~%")
    (format stream "         --eval '(specials-census:emit)'~%~%")
    (format stream "Every `defvar` / `defparameter` in ~{`~a`~^ and ~}~@[ (and ~{`~a`~^, ~}, configuration that loads before the evaluator)~], with every top-level form that mentions it and a class; every eval-time `*special*` also carries a ROLE, the compiler's judgment, declared in `tools/specials-census.lisp` (`*roles*`) and held closed by the gate's `specials-census` suite. See that file's header for what the classes and roles mean and what a mention is.~%~%"
            *directories* *files*)
    (format stream "With them, the ~d specials defined in other directories that those directories mention (`*named-specials*`, held closed by the same suite): ~{~a~^; ~}.~%~%"
            (named-count)
            (mapcar (lambda (entry)
                      (format nil "`~a` ~{`~a`~^, ~}" (first entry) (rest entry)))
                    *named-specials*))
    (format stream "## Summary~%~%| class | count |~%|---|---|~%")
    (dolist (c +class-order+)
      (let ((n (count c rows :key (lambda (r) (getf r :class)))))
        (when (plusp n) (format stream "| ~(~a~) | ~d |~%" c n))))
    (format stream "| **total** | **~d** |~%~%" (length rows))
    (format stream "Classification lists: analysis files ~{`~a`~^, ~}; compile-time files ~{`~a`~^, ~}.~%~%"
            *analysis-files* *compile-time-files*)
    (format stream "## Roles of the eval-time specials~%~%| role | count | specials |~%|---|---|---|~%")
    (dolist (role +role-order+)
      (let ((rs (remove role eval-rows :key (lambda (r) (getf r :role)) :test-not #'eq)))
        (when rs
          (format stream "| ~(~a~) | ~d | ~{`~(~a~)`~^, ~} |~%" role (length rs)
                  (mapcar (lambda (r) (getf r :name)) rs)))))
    (let ((unroled (remove nil eval-rows :key (lambda (r) (getf r :role)) :test-not #'eq)))
      (format stream "| **unroled** | **~d** | ~{`~(~a~)`~^, ~} |~%~%" (length unroled)
              (mapcar (lambda (r) (getf r :name)) unroled)))
    (format stream "The `context-field` row is the implicit context a compiled stylesheet must pass explicitly, beside the 16 slots of `xpath-runtime`.~%~%")
    (render-engine-scope stream rows)
    (render-reach stream rows)
    (dolist (c +class-order+)
      (let ((class-rows (remove c rows :key (lambda (r) (getf r :class)) :test-not #'eq)))
        (when class-rows
          (format stream "## ~(~a~) (~d)~%~%" c (length class-rows))
          (if (eq c :eval-time)
              (format stream "| special | role | defined in | mentioned from (file: forms) | doc |~%|---|---|---|---|---|~%")
              (format stream "| special | defined in | mentioned from (file: forms) | doc |~%|---|---|---|---|~%"))
          (dolist (r class-rows)
            (if (eq c :eval-time)
                (format stream "| `~(~a~)` | ~:[**unroled**~;~:*~(~a~)~] | ~a | ~:[—~;~:*~{~a~^, ~}~] | ~a |~%"
                        (getf r :name)
                        (getf r :role)
                        (basename (getf r :file))
                        (mapcar (lambda (fc) (format nil "~a: ~d" (car fc) (cdr fc)))
                                (sites-by-file (getf r :sites)))
                        (if (getf r :doc) (md-escape (getf r :doc)) ""))
                (format stream "| `~(~a~)` | ~a | ~:[—~;~:*~{~a~^, ~}~] | ~a |~%"
                        (getf r :name)
                        (basename (getf r :file))
                        (mapcar (lambda (fc) (format nil "~a: ~d" (car fc) (cdr fc)))
                                (sites-by-file (getf r :sites)))
                        (if (getf r :doc) (md-escape (getf r :doc)) ""))))
          (terpri stream))))))

(defun render-to-string ()
  (with-output-to-string (s) (render s)))

(defun emit (&optional (rel *output*))
  "Write the census to REL (default docs/specials-census.md). Rendered to
   a string FIRST, so a refusal (MISSING-PACKAGE: the image lacks a
   package a censused file names) writes nothing rather than half a file."
  (let ((path (repo-file rel))
        (text (render-to-string)))
    (with-open-file (s path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text s))
    path))

;;; ===================================================================
;;; How each special is written — and the engine scope (internal record of 2026-11-19)
;;; ===================================================================
;;;
;;; internal record of 2026-11-18's writes walk (its instruments/writes.lisp), made part of the
;;; census so CHECK can hold WITH-ENGINE-SCOPE to it. Every censused file's
;;; forms are walked for BINDINGS of a censused special (LET / LET* / PROGV
;;; of a quoted list / a lambda list), WRITES of the variable (SETF SETQ
;;; PSETF PSETQ INCF DECF PUSH PUSHNEW POP) and MUTATIONS of its value (a
;;; SETF of GETHASH AREF SVREF GETF CAR CDR FIRST REST SLOT-VALUE ELT NTH
;;; on it; REMHASH CLRHASH VECTOR-PUSH VECTOR-PUSH-EXTEND of it). A write
;;; counts at RUN TIME when its top-level form is a definition (DEFUN,
;;; DEFMETHOD, DEFMACRO, DEFGENERIC, DEFINE-COMPILER-MACRO, a DEFINE-…), and
;;; OUTSIDE when no binding of it encloses it lexically. A special is
;;; GLOBALLY WRITTEN when nothing binds it anywhere and a run-time form
;;; writes or mutates it: internal record of 2026-11-18's SETF-GLOBAL and MUTATED-GLOBAL, the
;;; strict reading — a caller's dynamic binding is not seen.

(defparameter +var-writers+ '(setf setq psetf psetq incf decf push pushnew pop)
  "The operators that write a variable.")

(defparameter +place-heads+ '(gethash aref svref getf car cdr first rest slot-value elt nth)
  "The places whose SETF writes the OBJECT a special holds, not the variable.")

(defparameter +object-writers+ '(remhash clrhash vector-push-extend vector-push)
  "The functions that write the object they are given.")

(defun definition-form-p (form)
  "Is FORM a definition, whose body runs when called (a write in it is a
   RUN-TIME write), rather than a form run once at load?"
  (and (consp form) (symbolp (car form))
       (let ((n (symbol-name (car form))))
         (or (member n '("DEFUN" "DEFMETHOD" "DEFMACRO" "DEFGENERIC" "DEFINE-COMPILER-MACRO") :test #'string=)
             (and (> (length n) 7) (string= "DEFINE-" n :end2 7))))))

(defun bound-names (form)
  "The symbols FORM binds for its body, when it is a binding form: LET,
   LET*, PROGV of a quoted list, a LAMBDA's lambda list."
  (when (consp form)
    (case (car form)
      ((let let*) (loop for b in (and (listp (second form)) (second form))
                        collect (if (consp b) (car b) b)))
      (progv (let ((names (second form)))
               (and (consp names) (eq (car names) 'quote) (listp (second names)) (second names))))
      ((lambda) (and (listp (second form)) (remove-if-not #'symbolp (second form))))
      (t nil))))

(defun walk-writes (form specials on-bind on-write bound)
  "Call ON-BIND (SYMBOL) for every binding in FORM of a key of the hash
   table SPECIALS, and ON-WRITE (SYMBOL KIND INSIDE-P) for every write —
   KIND :WRITE (the variable) or :MUTATE (its value) — BOUND the specials a
   lexically enclosing form binds."
  (when (consp form)
    (let ((binds (remove-if-not (lambda (s) (gethash s specials)) (bound-names form))))
      (dolist (b binds) (funcall on-bind b))
      (when (and (symbolp (car form)) (not (eq (car form) 'quote)))
        (let ((head (car form)))
          (cond ((member head +var-writers+)
                 (dolist (p (case head
                              ((setf setq psetf psetq) (loop for (place) on (rest form) by #'cddr collect place))
                              ((push pushnew) (list (third form)))
                              (t (list (second form)))))
                   (cond ((and (symbolp p) (gethash p specials))
                          (funcall on-write p :write (member p bound)))
                         ((and (consp p) (member (car p) +place-heads+))
                          (dolist (x (rest p))
                            (when (and (symbolp x) (gethash x specials))
                              (funcall on-write x :mutate (member x bound))))))))
                ((member head +object-writers+)
                 (dolist (x (rest form))
                   (when (and (symbolp x) (gethash x specials))
                     (funcall on-write x :mutate (member x bound))))))))
      (unless (eq (car form) 'quote)
        (let ((inner (append binds bound)))
          (loop for tail on form
                while (consp tail)
                do (walk-writes (car tail) specials on-bind on-write inner)))))))

(defun globally-written (&optional (rows (census)))
  "The eval-time specials of ROWS written to their GLOBAL value at run
   time: nothing binds them anywhere, and a definition writes them
   (:SETF-GLOBAL) or mutates their value (:MUTATED-GLOBAL). A list of
   (SYMBOL HOW), sorted by name — internal record of 2026-11-18's 86 at its base."
  (let ((specials (make-hash-table :test #'eq))
        (binds (make-hash-table :test #'eq))
        (writes (make-hash-table :test #'eq))
        (mutations (make-hash-table :test #'eq)))
    (dolist (r rows) (setf (gethash (getf r :name) specials) r))
    (dolist (rel (remove-duplicates (append (source-files) (mapcar #'car *named-specials*)) :test #'string=))
      (dolist (form (and (probe-file (repo-file rel)) (read-forms rel)))
        (unless (special-definition-p form)
          (let ((run-time (definition-form-p form)))
            (walk-writes form specials
                         (lambda (s) (incf (gethash s binds 0)))
                         (lambda (s kind inside)
                           (when (and run-time (not inside))
                             (incf (gethash s (if (eq kind :write) writes mutations) 0))))
                         '())))))
    (sort (loop for r in rows
                for s = (getf r :name)
                when (and (eq (getf r :class) :eval-time)
                          (zerop (gethash s binds 0))
                          (or (plusp (gethash s writes 0)) (plusp (gethash s mutations 0))))
                  collect (list s (if (plusp (gethash s writes 0)) :setf-global :mutated-global)))
          #'string< :key (lambda (e) (symbol-name (first e))))))

(defun engine-scope-table (&optional (written (globally-written)))
  "The :FRESH rows of *ENGINE-SCOPE* that are globally written, as
   src/dom/engine-scope.lisp's *ENGINE-SCOPE-SPECIALS* holds them: a list
   of (PACKAGE-NAME SYMBOL-NAME), sorted by package then name. The macro's
   table is this function's answer, pasted."
  (sort (loop for (s) in written
              when (eq (second (assoc (string-downcase (symbol-name s)) *engine-scope* :test #'string=)) :fresh)
                collect (list (package-name (symbol-package s)) (symbol-name s)))
        (lambda (a b) (or (string< (first a) (first b))
                          (and (string= (first a) (first b)) (string< (second a) (second b)))))))

(defun engine-scope-closure (&optional (written (globally-written)))
  "Both directions, and the macro. Returns (values UNJUDGED ORPHANED
   DRIFT): the globally written eval-time specials with no *ENGINE-SCOPE*
   row; the rows naming no such special; and DRIFT, true when the :FRESH
   rows, as ENGINE-SCOPE-TABLE renders them, are not src/dom/engine-
   scope.lisp's *ENGINE-SCOPE-SPECIALS* as that file reads."
  (let* ((names (mapcar (lambda (e) (string-downcase (symbol-name (first e)))) written))
         (unjudged (loop for e in written
                         unless (assoc (string-downcase (symbol-name (first e))) *engine-scope* :test #'string=)
                           collect (first e)))
         (orphaned (loop for (n) in *engine-scope* unless (member n names :test #'string=) collect n))
         (in-file (loop for form in (read-forms "src/dom/engine-scope.lisp")
                        when (and (consp form) (eq (car form) 'defparameter)
                                  (string= (symbol-name (second form)) "*ENGINE-SCOPE-SPECIALS*"))
                          return (second (third form)))))
    (values unjudged orphaned (not (equal in-file (engine-scope-table written))))))

;;; ===================================================================
;;; Reach (decision of 2026-12-11, internal record of 2026-12-11)
;;; ===================================================================
;;;
;;; internal record of 2026-12-11's round 2 (instruments/scope.lisp) found the roles predict
;;; how far a special reaches — context fields cross directories, transform
;;; state mostly does not — and asked that the census carry the figure.
;;; Per special:
;;;
;;;   readers / binders / setters  the functions the COMPILER records as
;;;       referencing, binding (LET, a lambda list) or setting it — its
;;;       packed cross-reference data, the data SB-INTROSPECT:WHO-REFERENCES
;;;       and code-graph read — a local function or lambda counted as the
;;;       definition it lives in;
;;;   directories  the src/ directories of the forms that mention it (the
;;;       census's own sites, read from the source);
;;;   depth  over the compiler's :CALLS edges, the longest of the shortest
;;;       distances from a binder to a reader it reaches (within
;;;       *REACH-DEPTH-LIMIT*), and how many readers a binder reaches.
;;;
;;; THE DOMAIN IS THE CENSUS'S OWN FILES. Only functions whose compiler
;;; record puts their definition in a file the census reads
;;; (SOURCE-FILES, *MENTION-FILES*) count, and the call edges are taken
;;; between those functions alone. An image that loads more (the gate's)
;;; adds readers in other directories, and the tracked page would then
;;; describe the image, not the source — the trap READ-FORMS refuses for
;;; packages. A reader outside the walked directories is therefore not
;;; seen, as the census's mentions do not see it. ONE pass over the
;;; image's code objects (as code-graph's EXTERNAL-CALLEES): asking
;;; WHO-REFERENCES of each special scans every code object once per
;;; special.

(defparameter *reach-depth-limit* 8
  "How many calls from a binder the depth search follows (scope.lisp's).")

(defparameter *reach-systems*
  '("cl-xml-vocabularies/impl" "cl-xml-vocabularies/xquery"
    "cl-xml-vocabularies/dom-stp" "cl-xml-vocabularies/dom-fxml"
    "cl-xml-vocabularies/dom-cxml" "cl-xml-vocabularies/dom-html5")
  "The systems whose files the reach counts: the two the census's usage
   header loads and the four it loads itself. A file the census reads that
   none of them holds — src/xquery-update's, an optional extension the gate
   keeps out of its image (decision of 2026-11-12) but a label image may have loaded —
   is outside the reach, so the page is the same in every image that can
   run the census. Found by the first label run (internal record of 2026-12-11): the gate's
   image saw a second binder of *CONSTRUCTION-MODE* in src/xquery-update
   that the census's image did not, and the page went STALE.")

(defun reach-domain ()
  "An EQUAL table of the project-relative files the reach counts: the
   census's own (SOURCE-FILES, *MENTION-FILES*) that a *REACH-SYSTEMS*
   system holds, or a cl-xml-vocabularies system one depends on,
   transitively — read from the systems' definitions, so the same in any
   image that defines them. Refuses when one of *REACH-SYSTEMS* is not
   defined. (ASDF:REQUIRED-COMPONENTS
   with a :COMPONENT-TYPE answered no component here; the tree is walked.)"
  (let ((mine (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal))
        (domain (make-hash-table :test 'equal)))
    (labels ((walk (c)
               (if (typep c 'asdf:parent-component)
                   (mapc #'walk (asdf:component-children c))
                   (let ((p (asdf:component-pathname c)))
                     (when (and p (typep c 'asdf:source-file))
                       (setf (gethash (project-relative p) mine) t)))))
             (dep-name (d)
               (cond ((stringp d) d)
                     ((symbolp d) (string-downcase (symbol-name d)))
                     ((and (consp d) (member (car d) '(:version :require)))
                      (dep-name (second d)))
                     ((and (consp d) (eq (car d) :feature))
                      (dep-name (third d)))
                     (t nil)))
             (system (name)
               (unless (gethash name seen)
                 (setf (gethash name seen) t)
                 (let ((s (asdf:find-system name nil)))
                   (when s
                     (walk s)
                     (dolist (d (asdf:system-depends-on s))
                       (let ((n (dep-name d)))
                         (when (and n (eql 0 (search "cl-xml-vocabularies" n)))
                           (system n)))))))))
      (dolist (name *reach-systems*)
        ;; Not ASDF:COMPONENT-LOADED-P: in the gate's full label run it
        ;; answered NIL for a loaded impl, and generated-pages went red. The
        ;; cause: dependency-pins' GPL-BOUNDARY LOAD-ASD'd the tree's .asd
        ;; files, and ASDF 3.3 forgets a redefined system was loaded (that
        ;; check no longer re-loads a defined system's .asd).
        ;; The domain is the systems' DEFINITION; a system whose code is not
        ;; in the image shows as a STALE page, which is red already.
        (unless (asdf:find-system name nil)
          (error "specials-census: REFUSING the reach — no system ~a is defined in this image" name))
        (system name)))
    (dolist (rel (append (source-files) *mention-files*) domain)
      (when (gethash rel mine) (setf (gethash rel domain) t)))))

(defun fun-owner (name)
  "The definition a compiled function NAME belongs to, as a symbol: NAME
   itself; (SETF F) -> F; a local function or lambda (... :IN OUTER) ->
   OUTER's owner; a method (SB-PCL::FAST-METHOD F ...) -> F; else the first
   symbol in it that is not a keyword. NIL when none."
  (cond ((and name (symbolp name)) name)
        ((not (consp name)) nil)
        ((member :in name) (fun-owner (second (member :in name))))
        ((and (symbolp (car name)) (string= (symbol-name (car name)) "SETF")) (fun-owner (second name)))
        ((and (symbolp (car name))
              (member (symbol-name (car name)) '("FAST-METHOD" "SLOW-METHOD" "METHOD") :test #'string=))
         (fun-owner (second name)))
        (t (find-if (lambda (x) (and x (symbolp x) (not (keywordp x)))) (cdr name)))))

(defun xref-harvest (specials domain)
  "ONE pass over the image's code objects. SPECIALS: the censused symbols;
   DOMAIN: an EQUAL table of project-relative files. For each compiled
   function defined in a DOMAIN file (its code object's definition source),
   its owner's packed xref data. Returns (values USES CALLS): USES an EQ
   table special -> (:REFERENCES owners :BINDS owners :SETS owners); CALLS
   an EQ table owner -> the symbols it calls, for every domain owner."
  (let ((wanted (make-hash-table :test 'eq))
        (uses (make-hash-table :test 'eq))
        (calls (make-hash-table :test 'eq))
        (file-of-code (make-hash-table :test 'eq)))
    (dolist (s specials) (setf (gethash s wanted) t))
    (flet ((code-file (code fun)
             (multiple-value-bind (file seen) (gethash code file-of-code)
               (if seen
                   file
                   (setf (gethash code file-of-code)
                         (let* ((src (ignore-errors (sb-introspect:find-definition-source fun)))
                                (path (and src (sb-introspect:definition-source-pathname src)))
                                (rel (and path (project-relative path))))
                           (and rel (gethash rel domain) rel)))))))
      (dolist (code (sb-vm:list-allocated-objects :all :type sb-vm:code-header-widetag))
        (dotimes (i (sb-kernel:code-n-entries code))
          (let* ((fun (sb-kernel:%code-entry-point code i))
                 (xrefs (sb-kernel:%simple-fun-xrefs fun))
                 (owner (and xrefs (fun-owner (sb-kernel:%simple-fun-name fun)))))
            (when (and owner (code-file code fun))
              (unless (gethash owner calls) (setf (gethash owner calls) '()))
              (sb-c:map-packed-xref-data
               (lambda (kind name form-number)
                 (declare (ignore form-number))
                 (cond ((and (eq kind :calls) (symbolp name) name)
                        (pushnew name (gethash owner calls)))
                       ((and (member kind '(:references :binds :sets)) (symbolp name)
                             (gethash name wanted))
                        (pushnew owner (getf (gethash name uses) kind)))))
               xrefs))))))
    (values uses calls)))

(defun binder-reader-depth (binders readers calls &key (limit *reach-depth-limit*))
  "Over CALLS (XREF-HARVEST's, domain owners only): (values MAX-DEPTH
   REACHED) — the largest shortest distance from any of BINDERS to a reader
   in READERS, and how many readers a binder reaches within LIMIT calls. A
   binder that reads is not counted as reaching itself (scope.lisp's
   rule)."
  (let ((dist (make-hash-table :test 'eq)) (want (make-hash-table :test 'eq))
        (frontier '()) (max 0) (reached 0))
    (dolist (r readers) (setf (gethash r want) t))
    (dolist (b binders) (setf (gethash b dist) 0) (push b frontier))
    (loop for depth from 1 to limit
          while frontier
          do (let ((next '()))
               (dolist (f frontier)
                 (dolist (c (gethash f calls))
                   (multiple-value-bind (v domain-p) (gethash c calls)
                     (declare (ignore v))
                     (when (and domain-p (not (gethash c dist)))
                       (setf (gethash c dist) depth)
                       (push c next)
                       (when (gethash c want) (incf reached) (setf max depth))))))
               (setf frontier next)))
    (values max reached)))

(defun site-directories (sites)
  "The src/ directories (src/X) of SITES' files, sorted."
  (sort (remove-duplicates
         (loop for (rel) in sites
               for parts = (uiop:split-string rel :separator '(#\/))
               when (and (cddr parts) (string= (first parts) "src"))
                 collect (format nil "src/~a" (second parts)))
         :test #'string=)
        #'string<))

(defun reach (&optional (rows (census)))
  "Each row of ROWS with its reach (decision of 2026-12-11): the row's plist plus
   :READERS :BINDERS :SETTERS (counts of domain functions, by the
   compiler's xref), :DIRECTORIES (src/ directories of its mentions), :DEPTH
   and :REACHED (BINDER-READER-DEPTH; :DEPTH NIL when nothing binds it or no
   binder reaches a reader). See the section header for the domain."
  (let ((domain (reach-domain)))
    (multiple-value-bind (uses calls)
        (xref-harvest (mapcar (lambda (r) (getf r :name)) rows) domain)
      (loop for r in rows
            for u = (gethash (getf r :name) uses)
            for readers = (getf u :references)
            for binders = (getf u :binds)
            collect (multiple-value-bind (depth reached)
                        (if (and binders readers) (binder-reader-depth binders readers calls) (values 0 0))
                      (append r (list :readers (length readers) :binders (length binders)
                                      :setters (length (getf u :sets))
                                      :directories (site-directories (getf r :sites))
                                      :depth (and (plusp reached) depth) :reached reached)))))))

(defun render-reach (stream rows)
  "The census document's reach section (decision of 2026-12-11): every eval-time
   special of ROWS by role, with REACH's figures."
  (let ((reached (reach (remove :eval-time rows :key (lambda (r) (getf r :class)) :test-not #'eq))))
    (format stream "## Reach of the eval-time specials~%~%")
    (format stream "How far each eval-time special reaches: `readers`, `binders` and `setters` are the functions the compiler's cross-reference data records as referencing, binding or setting it (a local function or lambda counted as the definition it lives in); `directories` are the src/ directories of the forms that mention it; `depth` is the longest of the shortest call distances from a binder to a reader it reaches over the compiler's call edges (up to ~d calls), with how many readers a binder reaches. Only functions defined in the files this census reads, and that its systems (`*reach-systems*`) hold, count, so the page is the same in every image that can run it: a reader in another directory, or in an optional extension such as src/xquery-update, is not seen. By role, as `*roles*` gives it.~%~%"
            *reach-depth-limit*)
    (format stream "| special | role | readers | binders | setters | directories | depth (readers reached) |~%|---|---|---:|---:|---:|---|---|~%")
    ;; every role present, +ROLE-ORDER+'s first: a role outside it (:REGISTRATION,
    ;; 2026-12-11) is still a row here
    (dolist (role (remove-duplicates (append +role-order+ (mapcar (lambda (r) (getf r :role)) reached))
                                     :from-end t))
      (dolist (r (remove role reached :key (lambda (r) (getf r :role)) :test-not #'eq))
        (format stream "| `~(~a~)` | ~(~a~) | ~d | ~d | ~d | ~d: ~{~a~^, ~} | ~:[—~;~:*~d (~d)~] |~%"
                (getf r :name) role (getf r :readers) (getf r :binders) (getf r :setters)
                (length (getf r :directories)) (getf r :directories)
                (getf r :depth) (getf r :reached))))
    (terpri stream)))

;;; ===================================================================
;;; Role against reach (decision of 2026-12-11, internal record of 2026-12-11)
;;; ===================================================================
;;;
;;; Each role says what a special is for; some roles also bound how far
;;; it may reach. The four rules were written in internal record of 2026-12-11's hypothesis R1
;;; BEFORE any reach was measured, and are not tuned to the tree. The
;;; specials that misfit TODAY are listed in *ROLE-MISFITS-OBSERVED*. They
;;; are observations, each with a recommendation in
;;; internal record of 2026-12-11, not booked failures. So the
;;; check is red only when a special that fits today, or a new special,
;;; misfits. An observed entry that now fits is reported, not red: retire it.

(defun role-misfit (r)
  "The rule a REACH row R breaks, as (values RULE WHY), or NIL when it fits.
   The rules (internal record of 2026-12-11 R1, registered before the measure):
   1. a :transform-state special mentioned from 3 or more src/ directories
      (per-run state that many subsystems reach is context, not state);
   2. an :analysis-state special mentioned from 2 or more src/ directories
      (it belongs to the analysis that re-runs it);
   3. a :declared-table special that a function binds or sets (a table that
      is rebound is configuration or state);
   4. a :debug-hook special that a function sets (observability is bound
      around a run, not assigned).
   The other roles bound no reach."
  (let ((dirs (length (getf r :directories)))
        (binders (getf r :binders))
        (setters (getf r :setters)))
    (case (getf r :role)
      (:transform-state
       (when (>= dirs 3) (values 1 (format nil "transform-state mentioned from ~d directories" dirs))))
      (:analysis-state
       (when (>= dirs 2) (values 2 (format nil "analysis-state mentioned from ~d directories" dirs))))
      (:declared-table
       (when (plusp (+ binders setters))
         (values 3 (format nil "declared-table with ~d binders and ~d setters" binders setters))))
      (:debug-hook
       (when (plusp setters) (values 4 (format nil "debug-hook with ~d setters" setters)))))))

(defparameter *role-misfits-observed*
  '(;; rule 1 — transform-state reaching 3+ directories: per-execution
    ;; stability tables the XPath, F&O, XQuery and XSLT layers all reach
    ;; (fn:doc's and fn:generate-id's). No context component carries them
    ;; (src/xquery/context-table.lisp), so they are kept (internal record of 2026-12-11). The
    ;; three internal record of 2026-12-11 found that ARE context components were re-roled
    ;; :context-field by internal record of 2026-12-11 and their entries retired.
    ("*documents-by-uri*" 1) ("*generate-id-documents*" 1)
    ;; rule 2 — analysis-state across src/eval and src/xslt: the static and
    ;; streamability analyses span both (REPORT: the rule, or the role)
    ("*static-argument-check-suppressed*" 2) ("*static-default-function-prefix*" 2)
    ("*stream-current-group*" 2) ("*stream-type-declines*" 2)
    ("*stream-under-higher-order*" 2) ("*stream-user-function-rule*" 2)
    ;; rule 3 — declared-table installed once at load (rule 3 cannot tell
    ;; a load-time install from a rebinding), or bound once. The six lazily
    ;; built caches internal record of 2026-12-11 found were re-roled :memo by internal record of 2026-12-11 and
    ;; their entries retired.
    ("*conformance-causes*" 3)
    ("*fn-signatures*" 3) ("*fn-variadic-signatures*" 3)
    ;; rule 4 — a counter a test reads, incremented. Not a memo (*engine-scope*
    ;; judges it :caller-owned, beside the :debug-hook counters
    ;; *stream-degrades* and *stream-door-counts*); kept (internal record of 2026-12-11)
    ("*document-order-index-builds*" 4))
  "The eval-time specials that misfit their role's reach rule (ROLE-MISFIT)
   on the day the rule landed (internal record of 2026-12-11, 2026-12-11), as (NAME RULE),
   less the nine internal record of 2026-12-11 re-roled and retired.
   Each is an observation with a recommendation in internal record of 2026-12-11's REPORT.md,
   not a booked failure: re-role it, move it, or keep it and say why here.
   CHECK is red for a misfit NOT listed. An entry that now fits is reported
   so it can be retired; it is not red.")

(defun role-fit-closure (reached)
  "Over REACH rows REACHED: (values NEW STALE OBSERVED). NEW is the
   misfits not in *ROLE-MISFITS-OBSERVED*, as (NAME RULE WHY). STALE is the
   entries that no longer misfit by their rule. OBSERVED is the misfits
   that are listed."
  (let ((misfits (loop for r in reached
                       for (rule why) = (multiple-value-list (role-misfit r))
                       when rule
                         collect (list (string-downcase (symbol-name (getf r :name))) rule why))))
    (flet ((listed-p (m) (member (list (first m) (second m)) *role-misfits-observed* :test #'equal)))
      (values (remove-if #'listed-p misfits)
              (remove-if (lambda (e)
                           (member e misfits :test (lambda (e m) (equal e (list (first m) (second m))))))
                         *role-misfits-observed*)
              (remove-if-not #'listed-p misfits)))))

;;; ===================================================================
;;; The check
;;; ===================================================================

(defun file-string (path)
  (with-open-file (s path :external-format :utf-8)
    (let ((buf (make-string (file-length s))))
      (subseq buf 0 (read-sequence buf s)))))

(defun first-difference (a b)
  (let ((la (uiop:split-string a :separator '(#\Newline)))
        (lb (uiop:split-string b :separator '(#\Newline))))
    (loop for i from 1 for x in la for y in lb
          unless (string= x y)
            do (return (format nil "line ~D: tracked ~S / fresh ~S" i x y))
          finally (return (format nil "identical for ~D lines; tracked has ~D lines, fresh ~D"
                                  (min (length la) (length lb)) (length la) (length lb))))))

(defun check ()
  "Four claims, all required. (1) The tracked census is what the source
   renders now — regenerate to a string and compare, nothing written.
   (2) The roles are CLOSED: every eval-time special has one and every
   role names an eval-time special. (3) The engine scope is CLOSED
   (internal record of 2026-11-19): every eval-time special written to its global value at
   run time has an *ENGINE-SCOPE* judgment and every judgment names one,
   and the :FRESH ones are src/dom/engine-scope.lisp's
   *ENGINE-SCOPE-SPECIALS* — so a new special written at eval time that
   WITH-ENGINE-SCOPE neither binds nor is told to share is red. (4) Each
   eval-time special's role FITS its reach (decision of 2026-12-11, ROLE-MISFIT),
   except the misfits observed on the day the rule landed
   (*ROLE-MISFITS-OBSERVED*): a misfit not listed is red, and a listed one
   that now fits is reported, not red. Returns (values PASS REPORT). An
   image missing a package a censused file names is a refusal, not a
   verdict on the census: (values NIL \"specials-census: REFUSING …\")."
  (let ((path (repo-file *output*))
        (rows (handler-case (census)
                (missing-package (c) (return-from check (values nil (princ-to-string c)))))))
    (if (not (probe-file path))
        (values nil (format nil "specials-census: ~a is missing; regenerate with (specials-census:emit)" *output*))
        (let* ((rows rows)
               (tracked (file-string path))
               (fresh (render-to-string)))
          (multiple-value-bind (unroled orphaned) (roles-closure rows)
           (multiple-value-bind (missing stale) (named-closure)
            (multiple-value-bind (unjudged unwritten drift) (engine-scope-closure (globally-written rows))
             (multiple-value-bind (misfit retired observed)
                 (role-fit-closure (reach (remove :eval-time rows :key (lambda (r) (getf r :class)) :test-not #'eq)))
              (cond
                ((or missing stale)
                 (values nil
                         (format nil "specials-census: *named-specials* is not closed.~@
                                      specials defined outside *directories* and mentioned from them, NOT listed (add FILE NAME to *named-specials* in tools/specials-census.lisp, and a role): ~:[none~;~:*~{~a~^; ~}~]~@
                                      *named-specials* entries that no longer qualify (moved, renamed, removed or no longer mentioned — retire the entry): ~:[none~;~:*~{~a~^; ~}~]"
                                 missing stale)))
                ((or unroled orphaned)
                 (values nil
                         (format nil "specials-census: the roles are not closed.~@
                                      eval-time specials with NO role (add a (NAME ROLE REASON) entry to *roles* in tools/specials-census.lisp): ~:[none~;~:*~{~(~a~)~^ ~}~]~@
                                      *roles* entries naming NO eval-time special (renamed, reclassified or removed — retire the entry): ~:[none~;~:*~{~a~^ ~}~]"
                                 unroled orphaned)))
                ((or unjudged unwritten drift)
                 (values nil
                         (format nil "specials-census: the engine scope is not closed (internal record of 2026-11-19).~@
                                      eval-time specials written to their GLOBAL value at run time with NO *engine-scope* judgment (bind it fresh — :fresh, and WITH-ENGINE-SCOPE's table — or say why it stays shared): ~:[none~;~:*~{~(~a~)~^ ~}~]~@
                                      *engine-scope* rows naming no globally written eval-time special (retire the row): ~:[none~;~:*~{~a~^ ~}~]~@
                                      src/dom/engine-scope.lisp's *engine-scope-specials* ~:[equals~;DIFFERS FROM~] the :fresh rows (specials-census:engine-scope-table)"
                                 unjudged unwritten drift)))
                (misfit
                 (values nil
                         (format nil "specials-census: a special's role does not fit its reach (decision of 2026-12-11, ROLE-MISFIT's rules).~@
                                      ~{~{~a breaks rule ~d (~a)~}~^; ~}.~@
                                      Re-role it in *roles*, keep it in its subsystem, or, if it is right as it is, add (NAME RULE) to *role-misfits-observed* with the reason."
                                 misfit)))
                ((string/= tracked fresh)
                 (values nil (format nil "specials-census: ~a is STALE — the source moved and the census did not. ~a. Regenerate with (specials-census:emit)."
                                     *output* (first-difference tracked fresh))))
                (t
                 (values t (format nil "specials-census: ~a is current (~d specials, ~d of them named; ~d eval-time, ~d context fields), roles and named specials closed, the engine scope closed (~d written globally, ~d bound fresh), roles fit their reach but for ~d observed misfits~:[~;~:*; *role-misfits-observed* entries that now FIT (retire them): ~{~{~a rule ~d~}~^, ~}~]"
                                   *output* (length rows) (named-count)
                                   (count :eval-time rows :key (lambda (r) (getf r :class)))
                                   (count :context-field rows :key (lambda (r) (getf r :role)))
                                   (length *engine-scope*)
                                   (count :fresh *engine-scope* :key #'second)
                                   (length observed) retired))))))))))))

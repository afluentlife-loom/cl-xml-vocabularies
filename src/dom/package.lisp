;;;; package.lisp — the navigator protocol's home package.
;;;;
;;;; This package holds the PROTOCOL (navigator.lisp), our own tree
;;;; representations (scaffold, piece, mutation, sink) and their exits
;;;; (piece-xml, canonical). It depends on NO XML library. The backends
;;;; over cxml-stp, fxml and cxml live in their own packages and systems
;;;; (dom-stp, dom-fxml, dom-cxml) so that a caller who never reads a
;;;; tree it did not build never loads the library that built it.

(defpackage #:xmlns
  (:use)
  (:documentation
   "The reserved PREFIX package (namespace-reflection-2026-08).

    XML namespace prefixes intern here as symbols — XMLNS:|my|,
    XMLNS:|xml|, and XMLNS:|| for the default prefix, the empty
    string being a perfectly good symbol name. The name mirrors the
    XML-NS spec's own reservation of the `xmlns` prefix: illegal to
    bind from any document or stylesheet (XTDE0920 checks it at
    xsl:namespace; the parser never produces it as a binding), which
    is exactly what frees it to name the package OF prefixes.

    Two roles, disambiguated by POSITION in a scope entry: as a KEY a
    symbol here is a prefix; as a VALUE it is the construction-time
    PENDING marker (a prefix read but not yet assigned, bound to its
    own symbol — see XDM-NAMESPACE-BINDINGS). The pending test is
    self-binding (EQ of key and value), NOT package membership:
    membership is forgeable from document input — xmlns:p=\"xmlns\"
    is a lexically valid URI under XSD 1.1 — where symbol identity
    is not. No URI-derived value may ever intern here; the URI side
    keeps its range disjoint by construction.

    (:use) — empty: prefix symbols are names, never variables or
    functions, and nothing should read as code in this package."))

(defpackage #:cl-xml-vocabularies/dom
  (:use #:cl)
  ;; The identity layer lives one package down (eqname, in the base
  ;; umbrella) so the XPath lexer can reach it; NAV: keeps the names.
  (:import-from #:cl-xml-vocabularies/eqname
                #:*no-namespace-package* #:scaffold-namespace-package)
  ;; NO local nicknames onto any XML library. A package-local nickname
  ;; is a READ-TIME dependency on the package it names — with
  ;; `(#:dom #:fxml.dom)` here, this defpackage could not be read
  ;; without fxml already loaded, so every consumer of the core paid
  ;; for fxml whether or not it ever saw an fxml tree. The nicknames
  ;; moved with the methods that used them, to the dom-fxml package
  ;; (src/dom/fxml-navigator.lisp), on 2026-08-19. The one nickname is
  ;; the SBCL facade, in the trunk every consumer already loads.
  (:local-nicknames (#:host #:cl-xml-vocabularies/host))
  (:export
   ;; Parsing that keeps provenance
   #:parse-file-with-base-uri
   #:base-uri #:*document-base-uris*  ; a document's origin, per backend (2026-08-19)
   ;; a document's unparsed entities, and their carrying on copy (2026-09-24)
   #:unparsed-entities #:carry-unparsed-entities #:sink-carry-unparsed-entities
   #:entity-base-uri
   #:constructed-document-p  ; RTF vs parsed, for fn:document-uri (2026-08-19)
   #:parse-file-to-stp                 ; the STP-producing parse; defined by dom-stp only
   ;; The refusal a navigator generic makes when the optional backend
   ;; for a host-tree node (dom-stp / dom-fxml / dom-cxml) is absent.
   ;; A TYPE-ERROR subtype, so the two eval.lisp sites that map
   ;; type-error to XPTY0004 keep behaving as they did.
   #:navigator-backend-missing
   #:navigator-backend-missing-operation
   #:navigator-backend-missing-system
   #:missing-navigator-backend-for
   ;; Node protocol — generic functions on DOM nodes
   #:node-p
   #:item-node-p        ; NODE-P with an atomic item answered before the dispatch (internal record of 2026-11-26)
   #:node-type          ; :document :element :attribute :text :comment :pi :namespace
   #:local-name
   #:namespace-uri
   #:namespace-uri-for-prefix
   #:name              ; expanded name as a SYMBOL (names-as-symbols-2026-08 rung 2)
   ;; The XDM-facing namespace scope (namespace-reflection-2026-08):
   ;; prefix symbols in package XMLNS, xmlns:|| always bound,
   ;; +no-namespace+ a VALUE rather than an absence.
   #:xdm-namespace-bindings #:xmlns-prefix-symbol
   #:+no-namespace+ #:xmlns-pending-p
   ;; The principal node type of an axis — exported for the name tests
   ;; resolved once a step (eval's apply-step, the XSLT pattern
   ;; compiler), which hand it to NAMED-NODE-P (internal record of 2026-11-19).
   #:axis-principal-node-type
   ;; The slice scaffold — zero-copy source documents (scaffold.lisp).
   #:scaffold-parse
   ;; A document given as a string, as the octets every reader reads
   ;; (internal record of 2026-11-15): UTF-8, its declared encoding rewritten to match.
   #:string-document-octets
   ;; An entity's declared encoding judged as the scaffold judges it, for a
   ;; reader that is not the scaffold (internal record of 2026-11-16): the XSD reader's.
   #:require-declared-encoding
   ;; ... and read by it, a declared ISO-8859-1 transcoded as the scaffold
   ;; transcodes it (internal record of 2026-11-16, decision of 2026-11-16).
   #:transcode-declared-encoding
   ;; The scanner as an EVENT PRODUCER — the third producer of the
   ;; xml-* protocol below, and the first that does not walk a tree.
   #:scaffold-emit-events
   ;; The in-memory tree builder's record limit and its refusal (internal record of 2026-12-07):
   ;; 2^31−1 records a document, past it XPDY0130 by name; stream instead.
   #:*in-memory-tree-record-limit* #:in-memory-tree-limit-exceeded
   #:in-memory-tree-limit-exceeded-tree #:in-memory-tree-limit-exceeded-limit
   #:in-memory-tree-limit-exceeded-code
   ;; … and its byte limit, the second quantity (internal record of 2026-12-07): a parsed
   ;; document's source and decoded side buffer, 2^31−1 bytes each.
   #:*in-memory-tree-byte-limit* #:in-memory-tree-limit-exceeded-quantity
   ;; PULL over the scanner, in a thread, and the stream-node backend
   ;; (stream-source.lisp): the streamed XSLT executor's substrate.
   #:open-stream-document #:close-stream-document #:with-stream-document
   #:*stream-queue-capacity*
   #:stream-node #:stream-node-p #:stream-attribute #:stream-attribute-p
   #:stn-kind #:stn-state #:stn-source #:stn-parent #:stn-depth #:stn-ordinal
   #:stn-symbol #:stn-local #:stn-uri #:stn-prefix #:stn-namespaces
   #:stn-child-count #:sta-value #:sta-local #:sta-uri #:sta-prefix
   #:ss-octets #:ss-name #:ss-strip-decision #:ss-location
   #:stream-source-document-octets #:*stream-window-octets*
   #:ss-snapshot-validator #:stream-set-snapshot-validator
   #:ss-empty-decision #:stream-set-empty-decision
   #:stream-node-open-p #:stream-has-children-p #:stream-snapshot-of #:stream-add-tap #:stream-run-pending-tap
   ;; fold taps (docs/backlog/streamed-validation.xhtml, Layer T)
   #:fold-tap #:tap-open #:tap-close #:tap-end-document #:tap-marks #:tap-stripped
   ;; the DTD validator on fold taps, and a validated streamed copy (afl-sw)
   #:dtd-validate-stream #:dtd-validate-tree #:dtd-validated-stream-copy #:stream-copy-document
   ;; the consumer's unit (internal record of 2026-10-29 S6)
   #:stream-unit-matcher #:make-stream-unit #:stream-unit-start #:stream-unit-end
   #:stream-unit-open-p
   #:streamed-validation-error #:streamed-validation-error-code
   #:streamed-validation-error-violations #:streamed-validation-error-policy
   #:streamed-validation-error-accepted #:streamed-validation-error-failure-mode
   ;; the copy's *safety* 3 dual run against dtd-validate (afl-w W0)
   #:dtd-stream-cross-check-failure #:dtd-stream-cross-check-at
   #:dtd-stream-cross-check-reference #:dtd-stream-cross-check-streamed
   #:dtd-cross-check-difference #:dtd-node-path
   ;; a streamed violation as a published condition, with restarts (afl-w
   ;; W1; the streamed-validation note's W1 block is the API)
   #:streamed-validity-violation #:streamed-violation-record #:streamed-violation-offered
   #:streamed-violation-stand-in #:streamed-violation-code #:streamed-violation-err-qname
   #:streamed-violation-class #:+streamed-violation-classes+
   #:streamed-violation-fodc0007 #:streamed-violation-fodc0016 #:streamed-violation-fodc0002
   #:streamed-violation-xtte1510 #:streamed-violation-xtte1512
   #:streamed-violation-xtte1515 #:streamed-violation-xtte1555
   #:stop-flow #:skip-node #:defer-to-repair
   #:streamed-restart-not-offered #:streamed-restart-not-offered-chosen
   #:streamed-restart-not-offered-offered
   ;; the size contract: declared exact counts checked at a boundary
   ;; (step W; docs/backlog/size-contracts.xhtml's As built is the API)
   #:+size-quantities+ #:+size-conventions+ #:size-convention-name
   #:size-convention-unknown #:size-convention-unknown-convention
   #:size-contract #:make-size-contract #:size-contract-convention
   #:size-contract-claims #:size-contract-failure-mode #:size-contract-trusted
   #:size-contract-rereadable #:size-contract-handler #:size-contract-boundary
   #:size-contract-mismatch #:size-mismatch-convention #:size-mismatch-quantity
   #:size-mismatch-declared #:size-mismatch-actual #:size-mismatch-boundary
   #:size-mismatch-direction #:size-mismatch-offered
   #:conformance-notice #:conformance-notice-cause #:conformance-notice-spec
   #:conformance-notice-location #:conformance-notice-what
   #:nonconforming-result #:nonconforming-result-notice
   #:note-conformance #:call-collecting-conformance-notices
   #:size-contract-warning #:size-contract-warning-mismatch
   #:size-contract-aborted #:size-contract-aborted-mismatch
   #:continue-with-actual #:re-read-without-claim
   #:offered-size-contract-restarts #:signal-size-contract-mismatch
   #:make-size-tally #:size-tally-add #:size-tally-close #:size-tally-count
   #:size-tally-walk #:call-with-size-contract
   #:scaffold-size-declaration #:scaffold-size-convention #:piece-size-declaration
   #:*internal-size-contract-policy* #:size-contracts-checked-p
   #:offered-streamed-restarts #:signal-streamed-violation
   #:sink-violation-handler #:sink-repair-router #:*streamed-trust*
   ;; partial validation's records and its DTD half (dtd-partial.lisp;
   ;; docs/backlog/form-partial-validation.xhtml, afl-fp 2026-10-21)
   #:finding #:finding-p #:make-finding #:finding-code #:finding-message #:finding-path
   #:finding-node #:finding-unit #:finding-disposition #:finding-subject
   #:unit-state #:unit-state-p #:unit-node #:unit-path #:unit-parent #:unit-findings
   #:unit-recoveries #:unit-completion #:unit-value #:unit-typed-value
   #:judgement #:judgement-p #:make-judgement #:judgement-kind #:judgement-schema #:judgement-node
   #:judgement-mode #:judgement-type #:judgement-recovery #:judgement-units #:judgement-findings
   #:judgement-data #:judgement-verdict #:judgement-unit #:judgement-attach
   #:findings-verdict #:unit-verdict #:subtree-verdict
   #:recovery #:recovery-p #:recovery-reading #:recovery-child #:recovery-assumed #:recovery-finding
   #:recovery-choice #:recovery-choice-p #:recovery-choice-child #:recovery-choice-unit
   #:recovery-choice-readings #:recovery-keeping-most-siblings #:choose-recovery #:note-recovery
   #:ca-paths #:ca-completion #:ca-insertion #:dtd-partial-validate #:dtd-rejudge #:dtd-model #:dtd-model-p
   #:stream-add-fold-tap #:tree-drive-fold-tap
   #:tap-before #:tap-after #:tap-readable-p #:tap-pin #:tap-unpin
   #:fold-tap-frame-count #:fold-tap-retain #:fold-tap-ended-p #:fold-tap-depth
   #:fold-tap-unreadable #:fold-tap-unreadable-node #:fold-tap-unreadable-reason
   #:fold-tap-unreadable-phase
   ;; obligations over fold taps (the streamed-validation note, Layer V)
   #:obligation-validator #:open-obligation #:discharge-obligation
   #:obligation-check #:obligation-pin #:report-violation #:pristine-p
   #:validator-violations #:validator-open-obligations #:validator-node-path
   #:obligation #:obligation-p #:ob-kind #:ob-scope #:ob-data #:ob-state #:ob-path
   #:ob-pins #:ob-outcome
   #:violation #:violation-p #:violation-code #:violation-message #:violation-path
   #:violation-node #:violation-unit
           #:stream-map-children #:stream-skip
   #:stream-set-default-text
   ;; …and the text it holds back, given there instead (internal record of 2026-12-05)
   #:stream-set-text-held
   #:stream-string-value #:stream-map-events #:stream-node-order-key
   #:stream-navigation-error #:stream-navigation-error-node
   #:stream-navigation-error-operation
   #:node-source-octets #:node-source-content-range #:node-content-octets
   #:node-has-element-child-p #:node-whitespace-only-p
   ;; Name IDENTITY. SN-NAME-SYMBOL is a node's (URI, local) pair as a
   ;; symbol homed in the namespace's package — EQ across documents and
   ;; EQ to the same name resolved anywhere else, which is what a name
   ;; test needs. SCAFFOLD-NAMESPACE-PACKAGE is the door the other side
   ;; of such a test must come through to get the SAME symbol.
   #:sn-name-symbol
   #:scaffold-namespace-package
   #:*no-namespace-package*
   ;; HORIZONTAL patterns — regular expressions over a sibling
   ;; sequence (sibling-match.lisp; memory design_tree_pattern_algebra).
   ;; Expresses what XPath cannot express as a pattern: unbounded
   ;; sibling runs.
   ;; The element chain — a second sibling chain that skips records
   ;; which still exist. Built on first use, not at parse.
   #:ensure-element-chain
   #:compile-sibling-pattern
   #:sibling-nfa
   #:sibling-nfa-p
   #:match-sibling-runs
   #:match-sibling-runs-deep
   #:slice-node
   #:slice-node-p
   #:sn-document #:sn-index
   #:sd-local-offs #:sd-offset-line-column
   #:scaffold-error
   #:scaffold-window-indexed   ; a window with indexing, refused (internal record of 2026-11-15)
   ;; the defect and its byte, without the source path — what a reply
   ;; to a remote caller may say (web's fragment endpoint, 2026-10-02)
   #:scaffold-error-message #:scaffold-error-position
   #:slice-name-test-symbol
   #:slice-matching-children #:slice-nth-matching-child #:slice-same-name-position
   #:slice-following-siblings #:slice-preceding-siblings
   #:slice-same-name-count-before   ; internal record of 2026-12-08: xsl:number's default count, fn:path's [n]
   #:slice-matching-attributes
   #:slice-matching-descendants
   #:slice-document-named-nodes
   #:slice-document-child-value-bits   ; internal record of 2026-12-05 R3
   ;; a step counted, or selected, from the record columns (internal record of 2026-12-07)
   #:slice-column-test #:slice-column-origins #:slice-axis-tally
   ;; The piece table — the result-side twin (piece.lisp).
   #:piece-node
   #:piece-node-p
   #:piece-builder
   #:piece-builder-p #:piece-builder-record-count #:piece-builder-content-mark
   #:make-piece-builder
   #:pb-start-element #:pb-last-appended-node
   #:pb-end-element
   #:pb-declare-namespace #:pb-declare-namespaces
   #:pb-add-attribute
   #:pb-append-text
   #:pb-append-raw-text #:raw-text-node-p
   #:pb-append-cdata-text
   #:pb-append-text-node
   #:pb-append-comment
   #:pb-append-processing-instruction
   #:pb-append-copy
   #:node-buffer-slice     ; PLAY play/cdom-lossless: a text/comment node that is a buffer slice
   #:piece-source-octets
   #:pb-mark-non-inheriting
   #:pb-mark-local-namespaces
   #:pb-mark-copy-not-inheriting
   #:*copy-landing*
   #:pb-landing
   #:pb-mark-copy-boundary
   #:pb-document
   #:piece-builder-root
   #:pn-name-symbol
   ;; THE ONE NAME MATCHER (internal record of 2026-11-19): EQ on the stored NAME
   #:node-name-symbol #:named-node-p
   #:piece-materialize-stp
   ;; The event-sink protocol (sink.lisp): what a tree BUILDER receives.
   ;; Nine generics over any sink; piece-builder, text-sink and item-sink
   ;; are the sinks defined in src/dom. A producer emits through these
   ;; and never learns which sink it has.
   ;; *SINK* is THE decision point — bind it and everything below emits
   ;; into it. The sink-* emitters read it; the %sink-* generics are what
   ;; a new sink defines. Both exported: producers call the first, sink
   ;; authors specialise the second.
   #:*sink*
   #:sink-start-element #:sink-end-element #:sink-text #:sink-raw-text
   #:sink-attribute #:sink-namespace #:sink-namespaces
   #:sink-comment #:sink-processing-instruction
   #:sink-copy #:sink-item #:sink-annotation
   #:sink-checkpoint #:sink-rollback #:sink-output-position
   ;; what has left an octet sink, monotone (internal record of 2026-12-03)
   #:octet-sink-octets-released
   ;; loom L2's third generic: a hold committed (streamed-validation
   ;; step S, 2026-10-19)
   #:sink-release
   ;; …and whether a sink's output can be discarded whole (step S2)
   #:sink-reversible-p
   ;; the hold policy, keyed by the failure mode (S3, re-keyed 2026-10-20),
   ;; and the one read of *SAFETY*
   #:validation-hold-policy #:current-safety
   #:sink-content-started-p #:%sink-content-started-p
   #:sink-open-element-namespace #:%sink-open-element-namespace
   #:sink-open-element #:%sink-open-element
   #:%sink-start-element #:%sink-end-element #:%sink-text #:%sink-raw-text
   #:%sink-attribute #:%sink-namespace #:%sink-namespaces #:sink-prefers-copy-p
   #:%sink-comment #:%sink-processing-instruction
   #:%sink-copy #:%sink-item
   #:sink-refused #:sink-refused-sink #:sink-refused-event
   #:text-sink #:make-text-sink #:text-sink-value
   #:item-sink #:make-item-sink #:item-sink-value #:item-sink-items
   #:sequence-sink #:make-sequence-sink
   #:sink-collecting-items-p
   #:sink-top-level-p
   #:open-piece-builder
   ;; The serialiser as a sink, and the tee (octet-sink.lisp).
   #:octet-sink #:make-octet-sink #:octet-sink-octets #:octet-sink-string #:octet-sink-finish
   #:tee-sink #:make-tee-sink
   ;; the order of one start tag's namespace declarations, for all three
   ;; writers — pieces, tree (xslt-stp, retired by internal record of 2026-12-06) and octet
   ;; (internal record of 2026-11-20)
   #:sort-declarations-by-prefix
   ;; The mutation substrate — the edit layer over the record/buffer
   ;; documents (mutation.lisp; docs/scaffold-mutation-spec.md §5).
   ;; The dependency-free exit: a piece document as XML octets, with
   ;; no cxml / cxml-stp / fxml involved (piece-xml.lisp).
   #:piece-to-xml-octets
   ;; Serialization 4.0's canonical, the tree door (X40a-5, 2026-10-16)
   #:piece-to-canonical-xml-octets
   #:piece-to-xml-string
   #:xml-attribute-value-text
   ;; Canonical XML 1.0 — the right differential between two builders
   ;; that may place equivalent declarations and attributes differently.
   #:piece-to-c14n-octets
   #:piece-to-c14n-string
   ;; Canonical XML over OUR OWN event protocol (canonical.lisp) — a
   ;; second, event-driven implementation so the two fail differently,
   ;; plus the cxml-stp adapter that is the only dependency-carrying
   ;; part of it.
   #:xml-start-document #:xml-end-document
   #:xml-start-element #:xml-end-element
   #:xml-text #:xml-comment #:xml-processing-instruction
   ;; The borrowed-range half of the text protocol. A consumer that
   ;; wants the bytes without a fresh string specialises XML-TEXT-RUN
   ;; and reads the run through one of the three views, so all of this
   ;; is consumer-facing and belongs in the export list.
   #:xml-text-run #:text-run #:make-text-run #:text-run-p
   #:run-buffer #:run-start #:run-end #:run-length
   #:run-bytes #:run-string #:run-stream
   #:c14n-handler #:make-c14n-handler #:c14n-result
   #:c14n-census #:node-census #:census-parity
   #:piece-emit-events #:piece-to-c14n-via-events
   #:stp-emit-events
   #:stp-to-c14n-octets #:stp-to-c14n-string
   #:pd-from-scaffold
   #:pd-replace-children
   #:pd-delete-node
   #:pd-insert-before
   #:pd-insert-after
   #:pd-append-child
   #:pd-set-attribute
   #:pd-remove-attribute
   #:pd-set-content
   ;; One edit applied now, and the record of what it changed: the layer
   ;; the XQuery Update Facility and the form actions share (change.lisp).
   #:apply-change #:merge-changed-text
   ;; and who is told of each before it is made (internal record of 2026-12-04)
   #:*change-recorder* #:change-recorder #:recorder-told #:told-changes
   #:merge-text-under #:declare-namespace #:bind-namespace #:isolate-namespaces
   #:change #:change-kind #:change-target #:change-parent
   #:change-inserted #:change-removed
   #:change-old-value #:change-new-value
   #:pd-run-dirty-p
   #:pd-edited-p
   #:pd-rebuild
   #:with-read-extent
   #:pd-borrow-granularity
   #:pb-filtered-blit
   #:emptied-whitespace-node-p
   #:emptied-whitespace-present-p
   #:make-namespace-node
   ;; …and the conditions it signals.
   #:borrow-conflict
   #:edit-inside-read-extent
   #:stale-node
   ;; Type annotations (schema-aware slice 1).
   #:type-annotation
   #:annotate-slice-node
   #:annotate-piece-node
   ;; …and the schema normalized value of an attribute (internal record of 2026-12-04)
   #:attribute-white-space-collapsed-p
   #:uncollapsed-attribute-p
   ;; …and of an element's text (internal record of 2026-12-05)
   #:uncollapsed-leaf-text-p
   #:write-piece-attribute-value
   #:scaffold-with-attribute-values
   #:annotate-current-attribute
   #:annotate-current-element
   #:pb-default-element-type   ; one type for a tree's elements (2026-10-08)
   #:*copy-strips-annotations*
   #:*stylesheet-namespace-nodes* #:undeclaration-no-node-p
   #:*copy-element-default-text*
   #:*construction-strips-annotations*
   #:default-type-annotation
   #:+xs-uri+
   #:untyped-annotation-p
   #:*annotation-value-parser*
   #:annotation-typed-value
   #:*kind-test-annotation-derives-from-p*
   #:*substitution-group-heads-fn*
   #:*schema-declaration-type-fn*
   #:schema-declared-type-ok-p
   #:pd-detached-top-p
   ;; a lazy assembly's part mounted at its include, and its account
   ;; (internal record of 2026-11-26, decisions of 2026-11-25 and 2026-11-25)
   #:mount-piece-document
   #:piece-document-mount
   #:piece-document-bytes
   #:piece-document-edits
   #:pd-make-light
   #:*default-attribute-materializer*
   #:make-default-attribute-node
   #:node-xsi-nil-p
   #:validated-annotation-p
   #:element-content-variety #:*annotation-content-variety-hook*
   #:+insignificant-whitespace-type-id+
   #:mark-slice-node-insignificant
   #:mark-piece-node-insignificant
   #:node-id-kind #:annotation-id-kind #:*annotation-id-kind-hook*
   #:mark-piece-node-id-kind #:mark-slice-node-id-kind
   #:strip-input-annotations
   #:mark-current-attribute-id-kind
   #:+is-id-type-id+ #:+is-idrefs-type-id+
   #:in-scope-namespace-bindings
   #:*non-inheriting-elements*
   #:mark-non-inheriting
   #:mark-local-namespaces
   #:resolve-node-test
   #:resolve-name-test-prefix
   #:resolve-lexical-qname-prefix
   #:*stylesheet-namespace-scope*
   #:kind-test-name-40-matches-p
   ;; the kind-test name rule, once: eval's `instance of' door asks it
   ;; with its own prefix refusal (internal record of 2026-11-19)
   #:%kind-test-name-matches-p #:%kind-test-target-name
   #:resolve-lexical-qname
   #:unresolvable-namespace-prefix
   #:unresolvable-prefix
   #:*static-namespace-bindings*
   #:*implicit-namespace-bindings*   ; the host's predeclared prefixes (internal record of 2026-10-31 S2)
   #:standard-namespaces             ; the one table's lists, by role (internal record of 2026-11-05 S6)
   #:*message-namespace-role*        ; whose predeclared prefixes a message writes (internal record of 2026-11-05 S4)
   #:*default-element-namespace*
   #:qualified-name
   #:parent-node
   #:root               ; derived: provenance/owning-document (fn:root)
   #:child-nodes        ; returns list
   #:parent-if-child    ; the parent a node is a child of, or NIL (internal record of 2026-11-15)
   #:attributes         ; returns alist of (name . value) or list of attr nodes
   #:string-value       ; XPath string-value
   #:typed-value-of     ; XPath dm:typed-value() accessor
   ;; Axes — return lists of nodes
   #:axis-child
   #:axis-descendant
   #:axis-descendant-or-self
   #:element-children           ; element-only walking (code-dom // laziness, 2026-10-06)
   #:axis-element-descendants
   #:element-only-test-p
   #:*element-only-paths*
   #:node-order-key
   #:axis-parent
   #:axis-ancestor
   #:axis-ancestor-or-self
   #:ancestor-or-self-p
   #:dtd-invalidity
   #:dtd-findings-invalidity
   ;; step U: each element declaration's streamed-validation obligations
   #:declaration-unit #:make-declaration-unit #:declaration-unit-p
   #:du-name #:du-unit #:du-content #:du-scope #:du-document #:du-start
   #:dtd-declaration-unit #:dtd-declaration-units
   #:*dtd-validation-sink*
   #:axis-following-sibling
   #:axis-preceding-sibling
   #:axis-following
   #:axis-preceding
   ;; the backward walks, nearest first, no whole child list (internal record of 2026-12-08)
   #:map-preceding-siblings
   #:map-preceding
   #:axis-self
   #:axis-attribute
   #:axis-namespace
   ;; Document order
   #:node-document-path
   #:document-order-lessp
   ;; a backend whose trees carry no creation order supplies one
   ;; (TREE-CREATION-ORDER) from the shared counter
   #:tree-creation-order
   #:*document-creation-counter*
   ;; a constructed tree made after a given creation order, and its size
   ;; (fn:generate's byte estimate, internal record of 2026-11-06 S1)
   #:constructed-tree-since
   #:sort-into-document-order
   #:merge-slice-node-sequences
   ;; Bound by callers whose extent is read-only; see the docstring.
   #:*document-order-index*
   #:*document-order-index-builds*
   ;; the engine's run-state scope at its entry points (internal record of 2026-11-19,
   ;; src/dom/engine-scope.lisp)
   #:with-engine-scope
   #:enter-engine-scope
   #:call-with-engine-scope
   #:*engine-scope-specials*
   #:*in-engine-scope*
   ;; Node tests
   #:node-test-matches-p
   ;; the code DOM's CL-qualified name test, answered by the node's model
   ;; (internal record of 2026-11-18)
   #:cl-qualified-name-matches-p
   ;; Document construction
   #:parse-xml
   #:document-element
   ;; s-xml-form backend (sxml-navigator.lisp)
   #:sxml-node
   #:sxml-node-p
   #:sxml-node-form
   #:sxml-node-parent
   #:wrap-sxml-tree
   #:sxml-form-of
   #:sxml-element-form-p
   #:sxml-name-refused
   ;; a foreign tree copied where it enters (foreign-door.lisp, internal record of 2026-11-19)
   #:foreign-node-p #:admit-node #:admit-value #:admit-bindings #:foreign-origin
   #:origin-value
   ;; html5-navigator.lisp (the dom-html5 system) — over cl-html5-parser
   #:parse-html
   ;; the HTML-parser seam (html-parser.lisp, 2026-10-14): the one door
   ;; fn:parse-html calls, the protocol a parser backend implements, the
   ;; backend in use, and the name rule every backend shares
   #:parse-html-document #:html-parser-parse #:*html-parser* #:html-xdm-ncname
   ;; HTML's named character references (generated; fn:char reads them
   ;; too) and the owner of an undeclared reference under an unread
   ;; external subset (undeclared-entities.lisp, 2026-10-15)
   #:+html5-character-references+ #:+whatwg-entity-public-ids+
   ;; the readings a user may choose (reading-profiles.lisp; internal record of 2026-12-09)
   #:+readings-namespace+ #:+reading-bundles+ #:reading-refused #:reading-refused-code
   #:reading-refused-what #:reading-switch #:reading-switch-name #:reading-switch-languages
   #:reading-switch-values #:reading-switch-bundles #:reading-switch-departs
   #:reading-switch-sections #:reading-switch-read-at #:reading-switch-sites
   #:reading-switch-governs #:reading-switch-doc #:*reading-switches* #:find-reading-switch
   #:define-reading-switch #:reading-profile #:reading-profile-bundle
   #:reading-profile-settings #:reading-profile-processor-level #:reading-profile-description
   #:make-reading-profile #:*reading-profile* #:reading #:resolve-readings #:same-readings-p
   #:call-with-readings #:with-readings #:readings-for-door #:enter-readings
   #:note-reading-applied #:reading-decides
   ;; internal record of 2026-12-09 (decision of 2026-12-09): an error a reading chose, named at the API door
   #:call-at-reading-door #:with-reading-door #:reading-named-error #:reading-named-error-original
   #:reading-named-error-readings
   #:*strict-readings* #:reading-beyond-the-rec #:suppress-indentation-case-reading
   #:corpus-option-key-reading #:dropped-option-key-reading
   ;; the other kind: a REC feature skipped while answering, its table and
   ;; its one door (decision #3, 2026-10-19)
   #:beyond-the-rec #:skipped-rec-feature #:skipped-rec-feature-key
   #:+skipped-rec-features+ #:skipped-rec-feature-row
   #:skipped-rec-feature-refused #:skipped-rec-feature-refused-condition
   #:skipped-rec-feature-refused-code #:signal-skipped-rec-feature
   ;; the one reader of an XML / text declaration (X46, scaffold.lisp)
   #:read-xml-declaration #:xml-declaration-value #:check-text-declaration
   ;; the one fetch point's trust, and its refusal (FODC0016 at the doors;
   ;; David, 2026-10-20, issue #30)
   #:*trust-external* #:external-resource-untrusted
   ;; the same trust for another library's parse (cxml's entity resolver),
   ;; and the host's door: the refusal as err:FODC0016 (internal record of 2026-11-22)
   #:trusted-entity-resolver #:call-with-refusal-as-error #:*engine-refusal-door*
   ;; a relative system identifier with no base, refused by name (internal record of 2026-11-22)
   #:system-identifier-unbased #:refuse-unbased-system-id #:external-resource-refusal-code
   ;; a local path as a URI and back, ONE rule (internal record of 2026-12-16; RFC 8089 App. E.2):
   ;; a Windows drive letter, a native absolute path, the two directions
   #:drive-letter-path-p #:native-absolute-path-string-p
   #:file-uri-path-string #:file-uri-local-path-string #:file-uri-native-path-string
   ;; the EXPath File module's trust: NIL, T, or a sandbox directory (E3)
   #:*trust-expath-file*
   ;; local file reads and result delivery: T, NIL or a root (internal record of 2026-11-09)
   #:*trust-local-files*
   ;; the environment variables: T, or NIL in untrusted code (internal record of 2026-11-15)
   #:*trust-environment*
   ;; the path door every NIL / T / directory cell shares (internal record of 2026-11-09)
   #:refuse-untrusted-path #:trust-admits-path-p #:canonical-path-string
   ;; ...and the condition it signals, an ERROR whose report carries the
   ;; code, so a caller that catches every error can let it through (internal record of 2026-11-09)
   #:path-untrusted
   ;; nested code's trust, F&O 4.0's `trusted' option (internal record of 2026-11-09)
   #:call-with-nested-code-trust
   ;; ...and the caller's trust, carried across that door (internal record of 2026-11-15)
   #:current-code-trust #:call-with-code-trust
   #:external-resource-untrusted-what #:external-resource-untrusted-path
   #:*undeclared-entities* #:undeclared-entities-resolved
   #:undeclared-entities-public-id #:undeclared-entities-names
   #:undeclared-entities-source
   #:html5-attribute
   #:html5-attribute-p
   ;; JNodes (jnode.lisp, 2026-10-14): THE SEAM GNODE-P, the one root
   ;; constructor, and the properties spec:fn-40#functions-on-jnodes “Functions on JNodes” and J2's type rows
   ;; read (docs/backlog/jnodes.xhtml, section 5)
   #:gnode-p
   #:jnode #:jnode-p #:make-jtree #:jnode-root-p #:j-item-axis
   #:jnode-value #:jnode-key #:jnode-parent
   ;; what a path wraps implicitly (2026-10-15, J3a: spec:fn-40#func-jtree “fn:jtree”)
   #:jtree-container-p
   ;; the host's quotas on an evaluation, and their refusal, XPDY0130 by
   ;; name (internal record of 2026-11-22, decision of 2026-11-22)
   #:*evaluation-quota* #:with-evaluation-quota #:make-evaluation-quota
   #:evaluation-quota #:quota-exceeded #:quota-exceeded-quota
   #:quota-exceeded-detail #:quota-exceeded-code
   ;; the evaluator's dispatches tick the meter; a compilation arms its own
   #:*meter* #:meter-tick #:compile-time-meter
   ;; a builtin asks the evaluation's ledger before it allocates; the XQUF
   ;; receiver's limit (internal record of 2026-11-22, decision of 2026-11-22)
   #:meter-ask #:when-ledger #:refuse-update-list-past-quota #:quota-update-list
   ;; the declared release (internal record of 2026-11-26, decision of 2026-11-25)
   #:ledger-meter #:meter-room #:meter-release
   ;; the meter that keeps a ledger, bound beside *METER*: an unarmed ask is
   ;; one test of it (internal record of 2026-11-23)
   #:*ledger* #:meter-ledger-of
   ;; the host guard: its refusal, quota-host, no XPDY0130 (decision of 2026-11-24);
   ;; its lines, the host's to set (decisions of 2026-11-24, 2026-11-24); the reservation
   ;; pool (decision of 2026-11-24) — internal record of 2026-11-24
   #:host-refused #:host-refused-detail #:host-refused-quota #:host-refused-retryable-p
   #:*host-refuse-line* #:*host-hard-line* #:host-refuse-line #:host-hard-line
   #:host-pool #:make-host-pool #:reserve-evaluation #:release-evaluation
   ;; the control stack's headroom and the reserve every recursion bounded
   ;; by the stack keeps free (internal record of 2026-11-27, decision of 2026-11-27)
   #:control-stack-headroom #:control-stack-exhausted-p #:*recursion-stack-reserve*
   ;; the engine's own implementation limits met by the text, XPDY0130 as an
   ;; ERROR: a parsed document's depth, and a control stack run out (internal record of 2026-12-15)
   #:implementation-limit-exceeded #:implementation-limit-exceeded-limit
   #:implementation-limit-exceeded-detail #:*document-depth-limit*
   #:refuse-past-document-depth #:call-converting-stack-exhaustion
   #:*document-new-namespace-limit* #:*document-new-name-limit*))

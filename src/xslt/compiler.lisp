;;;; compiler.lisp — Stylesheet DOM → XSLT IR, for XSLT 3.0 §3 stylesheets
;;;; (an undeclared § here is XSLT 3.0's).
;;;;
;;;; Input: a parsed stylesheet DOM — the scaffold reader's
;;;; (PARSE-STYLESHEET-FILE / PARSE-STYLESHEET-TEXT, and every included or
;;;; imported module), or a caller's FXML, CXML or STP tree; we use the
;;;; navigator protocol to walk it, so the caller can parse however they
;;;; like. Output: an XSLT-STYLESHEET struct ready for transform, which
;;;; keeps no reference to the tree (internal record of 2026-12-06 S2: base URIs and namespace
;;;; contexts are copied out as data).
;;;;
;;;; Only the M1 subset is compiled:
;;;;   xsl:stylesheet / xsl:transform  (root)
;;;;   xsl:template (match, priority, mode, name)
;;;;   Inside templates: xsl:apply-templates, xsl:value-of, xsl:text,
;;;;     xsl:copy, xsl:copy-of, xsl:sequence, and literal result
;;;;     elements (any non-xsl: element becomes a
;;;;     :literal-result-element).
;;;;
;;;; Attribute value templates (`{expr}`) in attribute strings are
;;;; deferred to M2.

(in-package #:cl-xml-vocabularies/xslt)

;;; ===================================================================
;;; Top-level stylesheet compilation
;;; ===================================================================

;;; ===================================================================
;;; Compilation state — threaded through nested xsl:include / xsl:import
;;; ===================================================================
;;;
;;; A stylesheet may pull in other modules via xsl:include (same
;;; import-precedence, flat merge) or xsl:import (lower precedence,
;;; imported templates lose priority ties to importing templates).
;;; We collect all declarations into one mutable COMPILE-STATE instance
;;; during the walk; at the end we freeze it into an xslt-stylesheet.

(defclass compile-state ()
  ((templates :initarg :templates :initform nil :accessor compile-state-templates :type list)
   (named :initarg :named :initform (make-hash-table :test 'equal) :accessor compile-state-named)
   ;; IR cons → T for every instruction compiled with XSLT 1.0 behavior
   ;; (an effective version below 2.0 in scope). XSLT 3.0 §3.9:
   ;; "notwithstanding anything stated in 19 Streamability, an
   ;; instruction that is processed with XSLT 1.0 behavior is roaming and
   ;; free-ranging" — read by src/xslt/streamability.lisp (XSLT30TS
   ;; streamable-141). Filled by COMPILE-BODY-ELEMENT, 2026-09-07.
   (bc-instructions :initarg :bc-instructions :initform (make-hash-table :test 'eq) :accessor compile-state-bc-instructions)
   ;; the stylesheet's group-clearing invocations, or NIL — see the
   ;; XSLT-STYLESHEET slot of the same name
   (group-clearing-invocations :initarg :group-clearing-invocations :initform nil :accessor compile-state-group-clearing-invocations)
   (globals :initarg :globals :initform nil :accessor compile-state-globals :type list)
   (strip-rules :initarg :strip-rules :initform nil :accessor compile-state-strip-rules :type list)
   ;; XSLT 3.0 §4.4.1: every module's declared input-type-annotations
   ;; (:strip / :preserve; "unspecified" declares nothing), combined by
   ;; EFFECTIVE-INPUT-TYPE-ANNOTATIONS once the walk is done.
   (input-type-annotations :initarg :input-type-annotations :initform nil :accessor compile-state-input-type-annotations :type list)
   (key-decls :initarg :key-decls :initform nil :accessor compile-state-key-decls :type list)
   (user-functions :initarg :user-functions :initform (make-hash-table :test 'equal) :accessor compile-state-user-functions)
   (attribute-sets :initarg :attribute-sets :initform (make-hash-table :test 'equal) :accessor compile-state-attribute-sets)
   (character-maps :initarg :character-maps :initform (make-hash-table :test 'equal) :accessor compile-state-character-maps)
   (output-spec :initarg :output-spec :initform nil :accessor compile-state-output-spec)
   ;; XSLT 3.0 §26 named output definitions: name-symbol → xslt-output-spec.
   (named-output-specs :initarg :named-output-specs :initform (make-hash-table :test 'eq) :accessor compile-state-named-output-specs)
   ;; xsl:namespace-alias entries — stylesheet-URI → (result-URI . prefix).
   ;; Populated by process-top-level-decl on every "namespace-alias" element.
   (namespace-aliases :initarg :namespace-aliases :initform (make-hash-table :test 'equal) :accessor compile-state-namespace-aliases)
   ;; xsl:decimal-format declarations — name-string-or-NIL → xslt-decimal-format.
   (decimal-formats :initarg :decimal-formats :initform (make-hash-table :test 'equal) :accessor compile-state-decimal-formats)
   ;; xsl:mode declarations — mode-keyword → xslt-mode-policy.
   (modes :initarg :modes :initform (make-hash-table :test 'eq) :accessor compile-state-modes)
   ;; The include/import ANCESTRY of the module currently being walked
   ;; — a stack (LIST), not a permanent memo. See PROCESS-INCLUDE-IMPORT:
   ;; XSLT 3.0 §3.11.2 says re-visiting the same module via two
   ;; unrelated paths (e.g. both xsl:include AND xsl:import, at two
   ;; different precedences) is explicitly LEGAL and expected — only a
   ;; module reachable from ITSELF via its own current ancestry chain
   ;; (true circularity, XTSE0180) is an error.
   (include-ancestry :initarg :include-ancestry :initform nil :accessor compile-state-include-ancestry :type list)
   ;; Every module each STYLESHEET LEVEL holds, as (PRECEDENCE . CANONICAL):
   ;; the principal at 1000, an imported module at its own precedence, an
   ;; included one at its includer's — a level is one import precedence
   ;; (spec:xslt-40#include “Stylesheet Inclusion”: `two declarations within
   ;; a package are in the same stylesheet level if and only if they have the
   ;; same import precedence'). XSLT 4.0 ignores an xsl:include of a module
   ;; its level already holds (PROCESS-INCLUDE-IMPORT).
   (level-modules :initarg :level-modules :initform nil :accessor compile-state-level-modules :type list)
   ;; xsl:import-schema declarations, as xsd-vocabulary structs —
   ;; deduplicated by target-namespace URI.
   (imported-schemas :initarg :imported-schemas :initform nil :accessor compile-state-imported-schemas :type list)
   ;; spec:xslt-40#multiple-schemas “Multiple Schemas” (internal record of 2026-10-29): the NAMED schema roles,
   ;; (ROLE . VOCABULARIES) in declaration order, each role's list kept as
   ;; IMPORTED-SCHEMAS is (pushed, deduplicated by namespace). The UNNAMED
   ;; role is IMPORTED-SCHEMAS itself, so a package with no role attribute
   ;; leaves this NIL and compiles as before. SCHEMA-ROLE-VOCABULARIES owns
   ;; both. ROLE-SCOPES: (ROLE-or-NIL . SCHEMA-ROLE-SCOPE), one per role a
   ;; region or component was given, filled at the end of the compile.
   ;; SCHEMA-ROLE-USES: (VALUE . ELEMENT) for every [xsl:]schema-role
   ;; written in the package's modules, for XTSE4045.
   (role-schemas :initarg :role-schemas :initform nil :accessor compile-state-role-schemas :type list)
   (role-scopes :initarg :role-scopes :initform nil :accessor compile-state-role-scopes :type list)
   (schema-role-uses :initarg :schema-role-uses :initform nil :accessor compile-state-schema-role-uses :type list)
   ;; (ROLE . XSD:*VOCABULARY-SCOPE*) — each named role's schema documents
   ;; are walked into a vocabulary scope of their own, as each role has a
   ;; synthetic schema of its own: one scope merged two roles' declarations
   ;; of one name (import-schema-208). VOCABULARY-DOCUMENTS: vocabulary →
   ;; the schema documents walked into it, which tell the same document
   ;; imported under two roles from two documents (CHECK-SCHEMA-ROLES).
   (role-vocabulary-scopes :initarg :role-vocabulary-scopes :initform nil :accessor compile-state-role-vocabulary-scopes :type list)
   (vocabulary-documents :initarg :vocabulary-documents :initform (make-hash-table :test 'eq) :accessor compile-state-vocabulary-documents)
   ;; (VOCABULARY . DOCUMENTS) taken from the packages this one uses — their
   ;; XSLT-STYLESHEET-SCHEMA-REGISTRY entries, merged by PROCESS-USE-PACKAGE
   ;; (internal record of 2026-12-05 C2): what an xsl:import-schema of the same document takes
   ;; instead of walking it, and what CHECK-PACKAGE-SCHEMA-CONSISTENCY
   ;; judges this package's own components against.
   (schema-registry :initarg :schema-registry :initform nil :accessor compile-state-schema-registry :type list)
   ;; The used-package clones APPLY-OVERRIDES made that carry an overriding
   ;; xsl:variable or xsl:param of THIS package (internal record of 2026-12-05 C3): such a
   ;; global is evaluated in its clone's globals pass, so the clone's
   ;; in-scope schema components take this package's too once the walk is
   ;; over (SCOPE-OVERRIDE-CLONES).
   (override-clones :initarg :override-clones :initform nil :accessor compile-state-override-clones :type list)
   ;; xsl:accumulator declarations: "uri|local" → xslt-accumulator.
   (accumulators :initarg :accumulators :initform (make-hash-table :test 'equal) :accessor compile-state-accumulators)
   ;; §3.5 packages: this unit's identity and its components'
   ;; visibilities ("kind|name" → keyword).
   (package-name :initarg :package-name :initform nil :accessor compile-state-package-name)
   (package-version :initarg :package-version :initform nil :accessor compile-state-package-version)
   ;; T only for a genuine `<xsl:package>` root — never set for
   ;; xsl:include/xsl:import's recursive module walks, which can only
   ;; ever reach xsl:stylesheet/xsl:transform (a package element "must
   ;; not have any other XSLT element as an ancestor", so it is only
   ;; ever the OUTERMOST call). RECORD-VISIBILITY's default reads it —
   ;; see that function's docstring for why the default itself differs.
   (explicit-package-p :initarg :explicit-package-p :initform nil :accessor compile-state-explicit-package-p)
   (visibility :initarg :visibility :initform (make-hash-table :test 'equal) :accessor compile-state-visibility)
   ;; §3.5.3 @tier-three-declared tier 3 — the DECLARED visibility, i.e. only components that
   ;; carried an actual @visibility attribute. Separate from VISIBILITY
   ;; (which holds the RESOLVED answer and defaults absent to :private)
   ;; because xsl:expose's precedence rule turns on the difference:
   ;; a declared visibility outranks a wildcard xsl:expose but yields to
   ;; an explicit-name one, and "absent" has to lose to both.
   (declared-visibility :initarg :declared-visibility :initform (make-hash-table :test 'equal) :accessor compile-state-declared-visibility)
   ;; Every component RECORD-VISIBILITY has seen, as (kind name arity),
   ;; arity being non-NIL for functions only (§10.3: name AND arity
   ;; identify a function). RESOLVE-EXPOSED-VISIBILITY walks this rather
   ;; than the visibility table's keys, which cannot represent two
   ;; arities of one name.
   (components :initarg :components :initform nil :accessor compile-state-components :type list)
   ;; The COMPONENT-KEYs of the components above that are xsl:params — a
   ;; package's own (RECORD-STYLESHEET-PARAM-COMPONENT) and an overriding one
   ;; (RECORD-VISIBILITY) — which RESOLVE-EXPOSED-VISIBILITY never matches:
   ;; XSLT 3.0 §3.5.3.1 Visibility of Components, `No xsl:expose element ever
   ;; matches an xsl:param component' (internal record of 2026-12-07, decision of 2026-12-07).
   (param-components :initarg :param-components :initform (make-hash-table :test 'equal) :accessor compile-state-param-components)
   ;; xsl:expose declarations in DOCUMENT ORDER (§3.5.3 @expose-in-document-order): each is
   ;; (component names-tokens visibility). Order is load-bearing — the
   ;; rule is "the LAST such element in document order" within a tier.
   (expose-rules :initarg :expose-rules :initform nil :accessor compile-state-expose-rules :type list)
   ;; §3.5.3 @xtse3050-distinct-sources / XTSE3050 — "kind|name" → the set of distinct SOURCES that
   ;; contribute a component under that symbolic identity. A source is
   ;; :LOCAL (any top-level declaration in this package, however many),
   ;; :OVERRIDE (declared inside an xsl:override), or the compiled
   ;; used-package object it was accepted from. Two or more sources for
   ;; one identity is the error; see CHECK-COMPONENT-CONFLICTS for
   ;; which pairings actually count.
   (component-sources :initarg :component-sources :initform (make-hash-table :test 'equal) :accessor compile-state-component-sources)
   (doc-order-counter :initarg :doc-order-counter :initform 0 :accessor compile-state-doc-order-counter :type integer)
   ;; xsl:global-context-item declarations seen so far, one entry per
   ;; xsl:global-context-item ELEMENT encountered across every module
   ;; this package pulls in (via xsl:include/xsl:import, direct or
   ;; transitive) — (type-string use-string module-marker), MODULE-
   ;; MARKER being INCLUDE-ANCESTRY's current top (EQ-comparable, one
   ;; per module) so XTSE3087's two distinct rules can tell "two
   ;; declarations in the SAME module" (always an error, even if
   ;; identical — glob-cxt-item-004) from "declarations in DIFFERENT
   ;; modules" (an error only when they DISAGREE — 005/007). Finalized
   ;; into XSLT-STYLESHEET's GLOBAL-CONTEXT-ITEM-TYPE/-USE once the
   ;; whole package is walked.
   (global-context-item-decls :initarg :global-context-item-decls :initform nil :accessor compile-state-global-context-item-decls :type list)
   ;; IR cons → (module-uri line . column) — source-location-2026-08.
   ;; EQ, populated by REGISTER-INSTRUCTION-LOCATION wherever COMPILE-
   ;; SEQUENCE-CONSTRUCTOR has an (elem, ir) pair in hand; consulted at
   ;; xsl:catch time via XSLT-STYLESHEET-INSTRUCTION-LOCATIONS (the
   ;; SAME table, carried over — not copied — once compilation
   ;; finishes) for $err:module/$err:line-number/$err:column-number.
   ;; A miss (an instruction never registered — an xsl:override clone,
   ;; a non-scaffold source) is the DESIGNED degradation to the empty
   ;; sequence, never a wrong value.
   (instruction-locations :initarg :instruction-locations :initform (make-hash-table :test 'eq) :accessor compile-state-instruction-locations)
   ;; XTSE3070's union identities judged once the walk is over (internal record of 2026-12-06
   ;; item 2): (A B USED ELEMENT) for an overriding type A that names no
   ;; union of the imported schemas YET where the overridden B is one —
   ;; an xsl:import-schema after the xsl:use-package may still declare it.
   ;; JUDGE-PENDING-OVERRIDE-TYPES reads them.
   (pending-override-types :initarg :pending-override-types :initform nil :accessor compile-state-pending-override-types :type list))
  (:documentation "The compilation state of one package, threaded through its
   xsl:include / xsl:import walk and frozen into an XSLT-STYLESHEET at
   the end (see the comment above). A class, not a defstruct, while its
   slot list churns (internal record of 2026-11-21, decision of 2026-11-20): a slot added reloads into a
   warm image."))

(defun make-compile-state (&rest initargs)
  "The defstruct's keyword constructor: a slot's keyword is its initarg,
   an absent one the slot's initform — the class's own slot list, so a
   slot added needs no edit here (internal record of 2026-11-21's R2)."
  (apply #'make-instance 'compile-state initargs))

(defun copy-compile-state (state)
  "The defstruct's copier: a fresh instance sharing every slot value."
  (check-type state compile-state)
  (%copy-ir-instance state))

(defun compile-state-p (object)
  "The defstruct's predicate."
  (typep object 'compile-state))

;; Ahead of REGISTER-INSTRUCTION-LOCATION, its first reader in this file:
;; a DEFVAR after its reader is an undefined-variable warning on a cold
;; compile, which the gate's cold-compile guard fails on (2026-08-22).
(defvar *compile-state* nil
  "The compile-state of the module currently being compiled. Bound
   once, to the SAME struct object, at the top of COMPILE-STYLESHEET
   and never rebound — deep instruction compilers (COMPILE-XSL-
   INSTRUCTION and friends) read it live off the struct rather than
   having STATE threaded as an explicit parameter through every call
   in the tree, the same trade *COMPILE-ELEMENT* already makes.

   Safe to read IMPORTED-SCHEMAS from at any instruction-compile site:
   xsl:import-schema is a top-level declaration, and PROCESS-TOP-LEVEL-
   DECL walks a module's top-level children (import-schema included)
   in DOCUMENT ORDER, compiling template bodies as it reaches them —
   so by the time an xsl:element/@type inside some template compiles,
   every xsl:import-schema appearing EARLIER in the same module (the
   only placement any real stylesheet or this suite's fixtures use)
   has already pushed its vocabulary onto this same struct. First
   consumer: the xsl:*/@type static resolution (arc 2, 2026-08-20).")

(defun register-instruction-location (ir elem)
  "Record IR's source position from ELEM (a scaffold slice-node) into
   *COMPILE-STATE*'s table. Silently a no-op when ELEM carries no
   scaffold offset (non-scaffold input — an API caller who parsed
   with a different backend) or *COMPILE-STATE* is unbound (this
   function is only ever called during COMPILE-STYLESHEET). The
   reading itself is ELEMENT-SOURCE-LOCATION's — one place turns a
   node into (uri line column), for this table and for the static
   error set alike."
  (when *compile-state*
    (multiple-value-bind (uri line column) (element-source-location elem)
      (when line
        (setf (gethash ir (compile-state-instruction-locations *compile-state*))
              (list* uri line column)))))
  ir)

(defun element-source-location (elem)
  "(values uri line column) for ELEM, a scaffold slice-node, or NIL
   values for any other backend's node — the same reading
   REGISTER-INSTRUCTION-LOCATION makes for the instruction table."
  (if (nav:slice-node-p elem)
      (let* ((doc (nav:sn-document elem))
             (offset (aref (nav:sd-local-offs doc) (nav:sn-index elem))))
        (multiple-value-bind (line column) (nav:sd-offset-line-column doc offset)
          (values (or (ignore-errors (nav:base-uri elem)) "") line column)))
      (values nil nil nil)))

(defun record-static-error (condition elem)
  "Push CONDITION onto *COLLECTED-STATIC-ERRORS* as (condition code uri
   line column), the code read through the engine's own channel
   (ERROR-CODE-QNAME — typed slot, :error-code, or message scrape) and
   the location from ELEM. What WITH-STATIC-ERROR-BOUNDARY records
   under *STATIC-ERROR-POLICY* :ALL."
  (multiple-value-bind (uri line column) (element-source-location elem)
    (push (list condition (error-code-qname condition) uri line column)
          *collected-static-errors*)
    condition))

;;; ===================================================================
;;; Backwards-compatible processing (XSLT 2.0 §3.8 / XPath 1.0 compat)
;;; ===================================================================
;;;
;;; Effective version is a PER-ELEMENT lexical property: each module
;;; keeps its own xsl:stylesheet/@version across include/import, and
;;; xsl:version on a literal result element overrides for its
;;; subtree. It is therefore a COMPILE-TIME binding, stamped into
;;; the IR — never a runtime mode. Every XPath expression compiled
;;; while the effective version is < 2.0 is wrapped as
;;; (:xpath-1.0-compat ir); evaluation binds eval:*xpath-1.0-compat*
;;; around exactly that subtree, so a 3.0 principal including a 1.0
;;; module runs both semantics template-by-template in one compiled
;;; stylesheet. XSLT-side instructions (xsl:value-of first-item)
;;; read the same stamp off their compiled expression.

(defvar *compile-effective-version* "3.0"
  "The effective version in scope at the current compilation point.")

(defun parse-version-decimal (string)
  "STRING as an xs:decimal value (a CL rational), or NIL when it is
   not one. The ONE parser for every `version` / `xsl:version`
   attribute the engine reads (here, BC-COMPILE-P and validate.lisp's
   ELEMENT-DECLARED-VERSION).

   NOT READ-FROM-STRING (review of typing-rung item 17, 2026-08-24).
   The three sites this replaces parsed the attribute with the Lisp
   reader under *READ-EVAL* NIL and IGNORE-ERRORS, and item 17
   classified them as benign decline-on-failure. The classification
   missed the reader's side effect: `version=\"ITEM17PROBESYM\"`
   INTERNED that token into *PACKAGE* (COMMON-LISP-USER, as it
   happened) before the compile went on to refuse it with XTSE0020 --
   unbounded symbol creation from untrusted stylesheet text, in
   whichever package the caller left current. The engine's own
   decimal parser, XN:PARSE-DECIMAL-STRING, is what xs:decimal means
   anyway: it rejects exponents (those are xs:double), never touches
   the reader, and interns nothing."
  (and (stringp string)
       (multiple-value-bind (dec ok)
           (cl-xml-vocabularies/xnum:parse-decimal-string (xsl-trim string))
         (and ok (cl-xml-vocabularies/xnum:xpath-decimal-value dec)))))

(defun processor-xslt-version ()
  "The XSLT version this processor is running as, as a decimal: 4 when
   the stylesheet asks for XSLT 4.0 (its version selects the 4.0
   generation, CK:*LANGUAGE-VERSION* :4.0 — David, 2026-10-14) or the host
   switched the processor to 4.0 (XEVAL::*XSLT-PROCESSOR-VERSION* :4.0 —
   David, 2026-10-17); else 3. The threshold of forwards compatible
   processing (VERSION-FORWARDS-COMPATIBLE-P). X43a, 2026-10-17. Since
   decision of 2026-11-29 (internal record of 2026-12-01) a stylesheet's version selects 4.0 only at the
   4.0 level (XSLT-40-COMPILE-P), so at the 3.0 level this is 3 for a
   version=\"4.0\" stylesheet too, and that stylesheet is forwards
   compatible, as XSLT 3.0 §3.10 (Forwards Compatible Processing) has it."
  (if (or (eq ck:*language-version* :4.0)
          (eq xeval::*xslt-processor-version* :4.0))
      4
      3))

(defvar *xslt10-host-forwards-compatible* nil
  "Whether a stylesheet region whose effective version is above 1.0 and
   below 2.0 (version=\"1.1\", say) is processed with forwards compatible
   behaviour, as a 1.0 host processes it — XSLT 1.0 §2.5: `An element
   enables forwards-compatible mode for itself, its attributes, its
   descendants and their attributes if either it is an xsl:stylesheet
   element whose version attribute is not equal to 1.0' — where XSLT 3.0
   §3.10 makes only a version above this processor's forwards compatible,
   and such a region is processed with XSLT 1.0 behaviour (XSLT 3.0 §3.9).
   NIL, the default, is XSLT 3.0's reading; the browser profile
   (+HOST-PROFILES+' :browser, decision of 2026-11-29) binds it true. Read by
   VERSION-FORWARDS-COMPATIBLE-P only, so the compiler, the validator and
   the use-when discharge agree.")

(defun version-forwards-compatible-p (version)
  "Is an element of effective VERSION (a decimal, or NIL) processed with
   forwards compatible behaviour — is it above the version this processor
   runs as (PROCESSOR-XSLT-VERSION)? spec:xslt-40#forwards “Forwards Compatible Processing”: `An element is
   processed with forwards compatible behavior if its effective version is
   greater than 4.0'; XSLT 3.0 §3.10 gave 3.0 for a 3.0 processor. THE ONE
   OWNER of the threshold: the compiler (FORWARDS-COMPATIBLE-COMPILE-P),
   the validator's islands and XTSE0010 rule, and the use-when discharge
   ask here. Until X43a every one of them compared with 3, so under a 4.0
   compile an undefined xsl: element in a version=\"4.0\" region took its
   xsl:fallback (XSLT 4.0 xsl-record-009) where spec:xslt-40#forwards “Forwards Compatible Processing” makes it XTSE0010."
  (and version
       (or (> version (processor-xslt-version))
           ;; a 1.0 host's reading, for a version XSLT 3.0 runs with 1.0
           ;; behaviour (*XSLT10-HOST-FORWARDS-COMPATIBLE*, decision of 2026-11-29)
           (and *xslt10-host-forwards-compatible* (< 1 version 2)))))

(defun forwards-compatible-compile-p ()
  "True when the effective version in scope is GREATER than the version
   this processor runs as (VERSION-FORWARDS-COMPATIBLE-P) — the stylesheet
   declares itself for a later XSLT and §3.9 asks the processor to
   tolerate what it does not recognise. Unparseable version strings are
   not forwards-compatible (they get modern, strict behaviour)."
  (version-forwards-compatible-p (parse-version-decimal *compile-effective-version*)))

(define-condition xslt-40-function-portability-warning (warning)
  ((function :initarg :function :reader portability-warning-function)
   (declared-version :initarg :declared-version :reader portability-warning-declared-version)
   (module :initarg :module :reader portability-warning-module))
  (:report (lambda (c s)
             (format s "XSLT portability: F&O 4.0 function ~a is used by a stylesheet ~
                        declaring version=~s~@[ (~a)~]; this processor admits it because it ~
                        is switched to XSLT 4.0 (XEVAL::*XSLT-PROCESSOR-VERSION* :4.0), ~
                        and the stylesheet will not run on an XSLT 3.0 processor"
                     (portability-warning-function c)
                     (portability-warning-declared-version c)
                     (portability-warning-module c))))
  (:documentation
   "The one warning XEVAL::*XSLT-PROCESSOR-VERSION* :4.0 gives: a
    stylesheet of a lower version called an F&O 4.0 function. Signalled once
    per function per compiled stylesheet (%REPORT-XSLT-40-FUNCTION-USE),
    naming the function, the stylesheet's declared version and its module.
    David, 2026-10-17: `the user should receive logging / messages that 4.0
    function were used in spite of the set version' (X42 item 0)."))

(define-condition xslt-40-catch-variable-portability-warning (xslt-40-function-portability-warning)
  ()
  (:report (lambda (c s)
             (format s "XSLT portability: XSLT 4.0 catch variable $~a is used by a stylesheet ~
                        declaring version=~s~@[ (~a)~]; this processor declares it because it ~
                        is switched to XSLT 4.0 (XEVAL::*XSLT-PROCESSOR-VERSION* :4.0), ~
                        and the stylesheet will not run on an XSLT 3.0 processor"
                     (portability-warning-function c)
                     (portability-warning-declared-version c)
                     (portability-warning-module c))))
  (:documentation
   "The same warning for one of XSLT 4.0's three xsl:catch variables
    (err:stack-trace, err:additional, err:map) used by a stylesheet of a lower
    version, which *XSLT-PROCESSOR-VERSION* :4.0 declares there as it admits an
    F&O 4.0 function (%XSLT-PROCESSOR-ADMITS-40-CATCH-VARIABLES-P; decision
    1643(a), internal record of 2026-12-07). A subclass, so whatever handles the functions' warning
    handles this one; its FUNCTION slot names the variable, `Q{uri}local'.
    Signalled once per variable per compiled stylesheet
    (%REPORT-XSLT-40-FUNCTION-USE)."))

(defvar *xslt-40-functions-reported* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Compiled stylesheet -> EQ table of the F&O 4.0 function symbols already
   reported for it (XSLT-40-FUNCTION-PORTABILITY-WARNING), T, or found by the
   compile in a version 4.0 region only, :QUIET (internal record of 2026-12-11): the dedupe, per
   function per compilation, shared by the compile-time report (static calls
   and named references) and the run-time one (fn:function-lookup). During a
   compile, before the stylesheet object exists, the key is the compile's
   own token (%COMPILE-STYLESHEET), carried over to the stylesheet when it
   is built.")

(defvar *xslt-40-declared-versions* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "Compiled stylesheet -> the version its principal module declares, as
   written — what XSLT-40-FUNCTION-PORTABILITY-WARNING names when a run-time
   resolution reports (%REPORT-RUN-TIME-XSLT-40-FUNCTION-USE). Filed by
   COMPILE-STYLESHEET, the one reader of it (X42 item 0).")

(defun %xslt-40-functions-seen (key)
  "KEY's EQ table in *XSLT-40-FUNCTIONS-REPORTED*, made when it has none:
   symbol -> T (reported) or :QUIET (resolved in a version 4.0 region only;
   internal record of 2026-12-11)."
  (or (gethash key *xslt-40-functions-reported*)
      (setf (gethash key *xslt-40-functions-reported*)
            (make-hash-table :test 'eq))))

(defun %report-xslt-40-function-use (sym key declared-version module)
  "Signal XSLT-40-FUNCTION-PORTABILITY-WARNING for the F&O 4.0 function SYM
   unless it was reported already under KEY (a compiled stylesheet, or a
   compile's token; *XSLT-40-FUNCTIONS-REPORTED*). DECLARED-VERSION and
   MODULE are what the warning names (X42 item 0). SYM may instead name one of
   XSLT 4.0's three xsl:catch variables (CATCH-VARIABLE-NAMES), which the same
   level declares in a lower-version catch: then the warning is
   XSLT-40-CATCH-VARIABLE-PORTABILITY-WARNING (decision of 2026-12-07(a), internal record of 2026-12-07).
   A use the compile found only in a version 4.0 region is marked :QUIET
   there (%NOTE-QUIET-XSLT-40-FUNCTION-USE), which this does not count as
   reported (internal record of 2026-12-11)."
  (let ((seen (%xslt-40-functions-seen key)))
    (unless (eq (gethash sym seen) t)
      (setf (gethash sym seen) t)
      (warn (if (member sym (catch-variable-names t))
                'xslt-40-catch-variable-portability-warning
                'xslt-40-function-portability-warning)
            :function (format nil "Q{~a}~a" (or (cl-xml-vocabularies/eqname:name-uri sym) "")
                              (symbol-name sym))
            :declared-version declared-version
            :module module))))

(defun %note-quiet-xslt-40-function-use (sym key)
  "Mark SYM :QUIET under KEY unless it is marked already: the compile resolved
   it where the effective version is 4.0, so it is no portability matter
   there, and a run that resolves the same static call again — knowing no
   region's version but the principal's (%REPORT-RUN-TIME-XSLT-40-FUNCTION-
   USE) — stays quiet. A use in a lower-version region still reports
   (%REPORT-XSLT-40-FUNCTION-USE counts only T). internal record of 2026-12-11."
  (let ((seen (%xslt-40-functions-seen key)))
    (unless (gethash sym seen)
      (setf (gethash sym seen) :quiet))))

(defun %xslt-40-function-use-reported-p (version)
  "Is a use of an F&O 4.0 function that the 4.0 processor level admits
   (XEVAL::%XSLT-PROCESSOR-ADMITS-40-FUNCTION-P) reported, where the region's
   declared version is VERSION (a string as written, or a decimal)? Wherever
   VERSION is below 4.0, or not a version — under every reading of switch 1.
   Until internal record of 2026-12-11 the report was keyed on the XPath language, not 4.0: under
   reading D (:PROCESSOR-LEVEL-EXCEPT-VERSION-KEYED, the default since
   decision of 2026-12-11) and processor-level the door is open for a version 3.0
   region and its language is 4.0, and the warning went silent, though such a
   stylesheet still does not run on an XSLT 3.0 processor — the move internal record of 2026-12-11
   round 2 made for the catch variables (%XSLT-PROCESSOR-ADMITS-40-CATCH-
   VARIABLES-P). A warning only: what resolves does not change."
  (let ((v (if (realp version) version (parse-version-decimal version))))
    (not (and v (>= v 4)))))

(defun %report-compile-time-xslt-40-function-use (sym key declared-version)
  "The compile's *XSLT-40-FUNCTION-USE-HOOK* (%COMPILE-STYLESHEET-PASS): SYM
   reported under KEY, naming DECLARED-VERSION and the module of the element
   being compiled, where the effective version of the element the call is
   written on makes it a portability matter (%XSLT-40-FUNCTION-USE-REPORTED-P;
   internal record of 2026-12-11). That version is read from the tree at *COMPILE-ELEMENT*
   (TREE-EFFECTIVE-VERSION), not taken from *COMPILE-EFFECTIVE-VERSION*:
   CHECK-FUNCTION-REFERENCES resolves every call once the walk is over, with
   the call's element bound and the principal's version in force, so a
   version 4.0 template in a version 3.0 stylesheet was reported there. A use
   not reported is marked quiet (%NOTE-QUIET-XSLT-40-FUNCTION-USE)."
  (let ((elem *compile-element*))
    (if (%xslt-40-function-use-reported-p
         (or (and elem (not (stringp elem)) (eq (nav:node-type elem) :element)
                  (tree-effective-version elem))
             *compile-effective-version*))
        (%report-xslt-40-function-use sym key declared-version
                                      (and elem (nav:base-uri elem)))
        (%note-quiet-xslt-40-function-use sym key))))

(nav:define-reading-switch :lower-version-stylesheets
  :languages (:xslt)
  :values (:processor-level-except-version-keyed :honour-stylesheet-version :processor-level)
  ;; decision of 2026-12-11 (internal record of 2026-12-11, David: `move the default to reading D'): the default is reading D,
  ;; honour-stylesheet-version until then (2026-10-14)
  :bundles (:default :processor-level-except-version-keyed
            ;; decision of 2026-12-11 (internal record of 2026-12-11 round 2, David: `yes, strict-text becomes D'):
            ;; processor-level until then, which departs from the draft's version-keyed rules
            :strict-text :processor-level-except-version-keyed
            ;; decision of 2026-12-09 (internal record of 2026-12-09): the value under which the W3C XSLT 4.0 suite passes
            ;; most — honour-stylesheet-version until internal record of 2026-12-11 re-derived it on the D build:
            ;; D 12331, processor-level 12324, honour-stylesheet-version 12269
            :suite-compatible :processor-level-except-version-keyed)
  ;; :processor-level departs too (decision of 2026-12-11): it gives a lower-version region the rules
  ;; the draft keys on the version (XSLT-40-VERSION-KEYED-P)
  :departs (:honour-stylesheet-version :processor-level)
  :sections ((:xslt-40 "backwards-3.0") (:xslt-40 "backwards-2.0") (:xslt-40 "apply-imports")
             (:xslt-40 "id-choosing-serialization-method") (:xslt-30 "backwards"))
  :read-at :compile
  :sites ("CL-XML-VOCABULARIES/XSLT::XSLT-40-COMPILE-P"
          "CL-XML-VOCABULARIES/XSLT::XSLT-40-VERSION-KEYED-P")
  :governs "the XSLT 4.0 corpus's rows booked processor-version-decision (test/cause-classes.lisp), and every element below version 4.0 at the 4.0 level"
  :doc "At the 4.0 processor level, an element whose effective version is below 4.0:
   :HONOUR-STYLESHEET-VERSION (David, 2026-10-14: `we'll honour the version number in the
   stylesheet'; the default until decision of 2026-12-11) keeps its 3.0 answer or error; :PROCESSOR-LEVEL gives it every 4.0 behaviour,
   the version-keyed ones too, as XSLT 4.0's XSLT 3.0 Compatibility Mode (spec:xslt-40#backwards-3.0) has a 4.0
   processor do (`an XSLT 4.0 processor will process the xsl:switch instruction regardless of
   whether the effective version is 2.0, 3.0, or 4.0');
   :PROCESSOR-LEVEL-EXCEPT-VERSION-KEYED, every bundle's value — the default's since decision
   2395 (internal record of 2026-12-11), strict-text's since decision of 2026-12-11, suite-compatible's by decision of 2026-12-09's
   rule re-derived on the D build — is
   reading D, as decision of 2026-12-06 defines it (internal record of 2026-12-10):
   `4.0 rules for a lower-version region except the rules the draft keys on the version' —
   the parameter passing by xsl:next-match and xsl:apply-imports of spec:xslt-40#apply-imports
   “Overriding Template Rules” (`If the effective version of the xsl:next-match or
   xsl:apply-imports instruction is 4.0 or greater'; XSLT-40-VERSION-KEYED-P) and the xml
   default for an html result of a 1.0 principal module of
   spec:xslt-40#id-choosing-serialization-method “Choosing a Serialization Method” (%PRINCIPAL-VERSION-1.0-P, which reads the version and never the door).
   Under every value but the first the validator judges such a region by XSLT 4.0's static
   rules (VALIDATING-UNDER-XSLT-40-RULES-P). Read at XSLT-40-COMPILE-P and
   XSLT-40-VERSION-KEYED-P; inert at the 3.0 level.")

(defun xslt-40-compile-p (&optional (version *compile-effective-version*))
  "True when the effective version in scope is 4.0 or later: THE GATE for
   an XSLT 4.0 behaviour this processor implements — a new attribute or
   value is honoured only where the stylesheet asks for 4.0, and a
   version=\"3.0\" module keeps its 3.0 answer or error (2026-10-12). The
   draft itself has an XSLT 4.0 processor give its features to a 3.0
   stylesheet too (spec:xslt-40#backwards-3.0 “XSLT 3.0 Compatibility Mode”: `an XSLT 4.0 processor
   will process the xsl:switch instruction regardless of whether the
   effective version is 2.0, 3.0, or 4.0'); this engine answers as the
   3.0 processor it is, with 4.0 by request.
   VERSION is the compiler's *COMPILE-EFFECTIVE-VERSION* (a string) by
   default; the validator passes its *VALIDATING-VERSION* (a number), so
   that a validation rule a 4.0 attribute relaxes asks the same gate
   (2026-10-13, P1: required=\"no\" on a function parameter).

   THE SEAM FOR DAVID'S DECISION (2026-10-14): \"we'll honour the version
   number in the stylesheet\" — not a processor-level 4.0 (Saxon's
   -xsltversion:4.0, which the XSLT 4.0 corpus is written for). This is
   the ONE door every XSLT 4.0 behaviour asks, so the other reading is one
   edit here: answer T whatever VERSION is. Its version-reading neighbours
   either bind the version this reads (the module walk, templates, literal
   result elements, xsl:fallback), or judge XSLT 3.0's own forwards- and
   backwards-compatible processing (above 3.0, below 2.0), or ask this;
   the validator asks it which rules judge a region at 3.0 or below — XSLT
   4.0's where it is open, never none (VALIDATING-UNDER-XSLT-40-RULES-P;
   internal record of 2026-12-10 decoupled VALIDATING-AS-XSLT-30-P, which once suspended the
   region's schema here). test/discipline-guards.lisp's
   TEST-GUARD-XSLT-40-DOOR names every version reader in src/ and goes red
   on a new one; TEST-XQUERY-READER-X1-VERSION-DOOR forces this function
   open and shut and asks each 4.0 behaviour to follow it.

   …AND ONLY AT A 4.0 PROCESSOR LEVEL (decision of 2026-11-29, internal record of 2026-12-01; David,
   2026-11-29): at the 3.0 level (XEVAL::*XSLT-PROCESSOR-VERSION* :3.0,
   the default) this engine is an XSLT 3.0 processor, and a version=\"4.0\"
   stylesheet is processed forwards compatibly, as spec:xslt-30#forwards
   “Forwards Compatible Processing” requires of one: `An element is
   processed with forwards compatible behavior if its effective version is
   greater than 3.0'. The door shut, nothing of 4.0 is selected
   (STYLESHEET-LANGUAGE-VERSION NIL, PROCESSOR-XSLT-VERSION 3), and
   VERSION-FORWARDS-COMPATIBLE-P — above the processor's version — does the
   rest: one mechanism, the processor's level its threshold, beside
   internal record of 2026-11-29's 1.0-host reading (*XSLT10-HOST-FORWARDS-COMPATIBLE*). At the
   4.0 level the stylesheet's own version still selects its rules
   (2026-10-14).

   …UNLESS THE USER CHOSE THE OTHER READING (internal record of 2026-12-09, decision of 2026-12-06): the
   switch :LOWER-VERSION-STYLESHEETS, at :PROCESSOR-LEVEL (the strict-text
   bundle's until decision of 2026-12-11; suite-compatible's too until decision of 2026-12-09 chose
   honour-stylesheet-version, which its rule, re-derived by internal record of 2026-12-11, moved to reading D),
   answers T at the 4.0 level whatever
   VERSION is — the draft's own reading, the one edit this door was kept
   for — and so does reading D, :PROCESSOR-LEVEL-EXCEPT-VERSION-KEYED
   (decision of 2026-12-06, internal record of 2026-12-10), which keeps the rules the draft keys on the
   version itself keyed on it: those ask XSLT-40-VERSION-KEYED-P, not this.
   Inert at the 3.0 level: the switch is asked only there."
  (and (eq xeval::*xslt-processor-version* :4.0)
       (let ((v (if (realp version) version (parse-version-decimal version))))
         (or (and v (>= v 4))
             ;; decided — and said — only where the declared version is below 4.0
             ;; (internal record of 2026-12-09, decision of 2026-12-09). Open under processor-level and under
             ;; reading D alike (internal record of 2026-12-10): they part only at the version-keyed
             ;; rules, XSLT-40-VERSION-KEYED-P
             (not (nav:reading-decides :lower-version-stylesheets :honour-stylesheet-version
                                       (lambda () (and v (< v 4)))))))))

(defun xslt-40-version-keyed-p (&optional (version *compile-effective-version*))
  "True where a rule XSLT 4.0 KEYS ON THE EFFECTIVE VERSION ITSELF takes its 4.0 form: the
   door open (XSLT-40-COMPILE-P), and the version 4.0 or later — or, below 4.0, switch 1 at
   :PROCESSOR-LEVEL, which gives a lower-version region every 4.0 rule. Under reading D
   (:PROCESSOR-LEVEL-EXCEPT-VERSION-KEYED; decision of 2026-12-06, internal record of 2026-12-10) a lower-version region
   keeps such a rule's 3.0 form, as the draft states it, and under the default the door is
   shut below 4.0 anyway.

   The rule behind the door is spec:xslt-40#apply-imports “Overriding Template Rules”: `If the effective version of the xsl:next-match or xsl:apply-imports
   instruction is 4.0 or greater, then all non-tunnel parameters that were supplied in the
   invocation of the current template rule … are passed', and `The 3.0 behavior can be
   therefore be retained by setting version=\"3.0\" on the xsl:next-match or
   xsl:apply-imports instruction' (COMPILE-TEMPLATE-STEP). The draft's other version-keyed
   rule, the xml default for an html result of a principal module at version 1.0
   (spec:xslt-40#id-choosing-serialization-method “Choosing a Serialization Method”), never asks the door (%PRINCIPAL-VERSION-1.0-P), nor does XSLT 1.0 behaviour
   (BC-COMPILE-P)."
  (and (xslt-40-compile-p version)
       (let ((v (if (realp version) version (parse-version-decimal version))))
         (or (and v (>= v 4))
             ;; decided — and said — only where the version is below 4.0 (decision of 2026-12-09)
             (nav:reading-decides :lower-version-stylesheets :processor-level
                                  (lambda () (and v (< v 4))))))
       t))

(defun stylesheet-language-version (stylesheet)
  "The XPath language version STYLESHEET asks for — :4.0 when the
   outermost element of its principal module declares a version
   XSLT-40-COMPILE-P admits, else NIL (the host's choice stands).
   STYLESHEET is the stylesheet's node (its document or outermost element)
   or a compiled XSLT-STYLESHEET. THE ONE OWNER of that reading; it goes
   to CK:LANGUAGE-VERSION-FOR as DECLARED from COMPILE-STYLESHEET (the
   XPath the compiler parses), TRANSFORM and TRANSFORM-PREPARED (what the
   transform evaluates).

   David, 2026-10-14: `we'll honour the version number in the
   stylesheet'. An XSLT 4.0 stylesheet is written in XPath 4.0 —
   spec:xslt-40#expressions “Expressions”: `XSLT uses the expression language defined by XPath
   4.0' — so a version=\"4.0\" stylesheet is compiled and run under :4.0, and a
   version=\"3.0\" one keeps :3.1's rules. Through the door, so the other
   reading (every stylesheet 4.0) carries XPath with it — and so does
   decision of 2026-11-29 (internal record of 2026-12-01): at the 3.0 processor level the door is shut
   for a version=\"4.0\" stylesheet, which is processed forwards
   compatibly in XPath 3.1, not 4.0.

   THE PRINCIPAL'S LANGUAGE, the one a compilation and a run bind
   throughout. A region of another version — a module, a declaration, an
   instruction, a literal result element's xsl:version — has its own
   (ELEMENT-LANGUAGE-VERSION), bound where the compiler enters it and
   stamped on its expressions (*LANGUAGE-STAMPS*; decision of 2026-12-04, internal record of 2026-12-04).
   Until internal record of 2026-12-04 this reading was per transform: a 3.0 module included in
   a 4.0 stylesheet ran under :4.0, and a 4.0 module in a 3.0 one under the
   host's version."
  (let* ((node (if (xslt-stylesheet-p stylesheet)
                   (xslt-stylesheet-source-document stylesheet)
                   stylesheet))
         (root (and node (nav:node-p node)
                    (if (eq (nav:node-type node) :document)
                        (nav:document-element node)
                        node))))
    ;; a simplified module's version may be the processor's default
    ;; (spec:xslt-40#simplified-stylesheet “Simplified Stylesheet Modules”, SIMPLIFIED-MODULE-VERSION)
    (and root (eq (nav:node-type root) :element)
         (xslt-40-compile-p (or (element-declared-version root)
                                (simplified-module-version root)))
         :4.0)))

(defvar *xslt-host-language-version* nil
  "The XPath language version the HOST asked for, before any stylesheet's
   version is read: CK:LANGUAGE-VERSION-FOR's REQUESTED, else the version in
   force. What an expression runs under when its element's effective version
   does not select 4.0 (ELEMENT-LANGUAGE-VERSION). Bound by TRANSFORM, from
   its LANGUAGE-VERSION, and by COMPILE-STYLESHEET when unbound; NIL outside
   both. internal record of 2026-12-04, decision of 2026-12-04.")

(defvar *principal-language-version* nil
  "The language COMPILE-STYLESHEET binds CK:*LANGUAGE-VERSION* to for the
   whole compilation, from the principal module (STYLESHEET-LANGUAGE-VERSION
   through CK:LANGUAGE-VERSION-FOR) — the language TRANSFORM binds for the
   run. NIL outside a compilation. internal record of 2026-12-04.")

(defvar *language-stamps* nil
  "Whether the compilation stamps each expression with its language.

   NIL, a stylesheet's first compilation: nothing is stamped, and the first
   element whose language (ELEMENT-LANGUAGE-VERSION) is not the principal's
   ends the compilation (REGION-LANGUAGE-VERSION throws), so a stylesheet of
   one language compiles to exactly the IR it did before internal record of 2026-12-04.

   :ALL, its second: every expression COMPILE-XPATH compiles is stamped
   (:xpath-language-version L IR) with its own element's language, which
   EVAL-XPATH-IR binds around it. Every one, not only those whose language
   differs from the principal's: a run binds the principal's language
   (TRANSFORM), and an expression of another language that calls a
   stylesheet function, reads a global variable or builds a key runs that
   code inside its own binding — so the code it reaches must carry its own
   stamp too, or it runs under its caller's language. A package is compiled
   so at the 4.0 processor level from the start (COMPILE-STYLESHEET): it is
   used by stylesheets whose language it cannot know.")

(defun element-language-version (&optional (version *compile-effective-version*))
  "The XPath language version an expression written on an element whose
   effective version is VERSION is compiled and evaluated under — THE ONE
   OWNER of that judgment (decision of 2026-12-04, internal record of 2026-12-04): :4.0 when
   XSLT-40-COMPILE-P admits VERSION, else the host's language
   (*XSLT-HOST-LANGUAGE-VERSION*: :3.1 unless a host asked for 4.0, which
   it then is everywhere — CK:LANGUAGE-VERSION-FOR's `either selects 4.0
   and neither deselects it').

   spec:xslt-40#backwards “Backwards Compatible Processing”: `The effective
   version of an element in a stylesheet module or package manifest is the
   decimal value of the [xsl:]version attribute ... on that element or on
   the innermost ancestor element that has such an attribute'. So the
   language is a property of the element an expression is written on, not
   of the stylesheet: a version=\"4.0\" region of a 3.0 stylesheet is 4.0,
   a version=\"3.0\" region or module of a 4.0 one is 3.1. Through
   XSLT-40-COMPILE-P, the one door every XSLT 4.0 behaviour asks: 4.0 or
   above at the 4.0 processor level — above 4.0 is
   spec:xslt-40#forwards “Forwards Compatible Processing”, which a 4.0
   processor does as 4.0 — and never at the 3.0 level (decision of 2026-11-29), where
   a version=\"4.0\" element is processed forwards compatibly as an XSLT
   3.0 processor does. Below 4.0 the host's language, by David's 2026-10-14
   decision (`a stylesheet declaring 3.0 keeps 3.1's rules'), where
   spec:xslt-40#backwards-3.0 “XSLT 3.0 Compatibility Mode” has a 4.0
   processor `produce the same results whether the effective version of an
   element is set to 3.0 or 4.0'; 2.0 alike; 1.0 is XPath 1.0 compatible
   under it as before (BC-COMPILE-P).

   VERSION is a string or a decimal; NIL (no version in scope) is the
   host's."
  (let ((host (or *xslt-host-language-version* ck:*language-version*)))
    (if (or (eq host :4.0) (and version (xslt-40-compile-p version)))
        :4.0
        host)))

(defun region-language-version (&optional (version *compile-effective-version*))
  "ELEMENT-LANGUAGE-VERSION for an element the compiler is entering, the
   language every binding of *COMPILE-EFFECTIVE-VERSION* binds
   CK:*LANGUAGE-VERSION* to — so what the compiler parses, folds and checks
   inside the element is read in its own language. In a first compilation
   (*LANGUAGE-STAMPS* NIL) a language other than the principal's throws
   to COMPILE-STYLESHEET, which compiles the stylesheet again with every
   expression stamped."
  (let ((language (element-language-version version)))
    (when (and (null *language-stamps*)
               *principal-language-version*
               (not (eq language *principal-language-version*)))
      (throw 'language-regions-differ :restamp))
    language))

(defun element-own-version-attribute (elem)
  "The [xsl:]version ELEM itself carries, as written, or NIL: `version' on an XSLT element,
   `xsl:version' on any other (spec:xslt-30#backwards (cites): “The effective version of an element …
   is the decimal value of the [xsl:]version attribute … on that element or on the innermost
   ancestor element that has such an attribute”). NIL for xsl:output and xsl:result-document,
   whose `version' is a serialization parameter (SERIALIZATION-VERSION-ELEMENT-P), and for a
   literal result element's own no-namespace `version', which is a result attribute."
  (cond ((serialization-version-element-p elem) nil)
        ((xsl-element-p elem) (attr-value elem nil "version"))
        (t (attr-value elem +xsl-namespace+ "version"))))

(defun call-with-element-static-context (elem thunk)
  "WITH-ELEMENT-STATIC-CONTEXT's function: THUNK called with ELEM's whole static context
   bound, when ELEM is an element (otherwise with what is in force)."
  (if (and elem (not (stringp elem)) (eq (nav:node-type elem) :element))
      (let* ((own (element-own-version-attribute elem))
             (*compile-effective-version* (or own *compile-effective-version*))
             ;; the XPath language the effective version selects (decision of 2026-12-04)
             (ck:*language-version* (if (serialization-version-element-p elem)
                                        ck:*language-version*
                                        (region-language-version)))
             (*compile-element* elem))
        (funcall thunk))
      (funcall thunk)))

(defmacro with-element-static-context ((elem) &body body)
  "BODY compiled in ELEM's own static context: *COMPILE-ELEMENT* (its in-scope namespaces,
   xpath-default-namespace and default-collation are read from it), *COMPILE-EFFECTIVE-VERSION*
   (its own [xsl:]version, else the one inherited: backwards-compatible behaviour and the
   forwards-compatible switch) and CK:*LANGUAGE-VERSION* (REGION-LANGUAGE-VERSION of that
   version). The ONE binding of an element's static context (decision of 2026-12-07): every element
   that owns an expression, a pattern, an AVT or a TVT — an instruction, a literal result
   element, and the non-instruction carriers xsl:when, xsl:otherwise, xsl:sort, xsl:merge-key,
   xsl:with-param, xsl:param, xsl:on-completion, xsl:catch, xsl:accumulator-rule,
   xsl:merge-source and xsl:merge-action — enters it here.
   spec:xslt-30#standard-attributes (cites): “The effective value of the attribute for a particular
   stylesheet element is determined by the innermost ancestor-or-self element on which the
   attribute appears.” Until internal record of 2026-12-07 the carriers bound *COMPILE-ELEMENT* alone, so a
   [xsl:]version on xsl:when, xsl:sort, xsl:with-param, xsl:catch … had no effect (internal record of 2026-12-07
   F2: backwards-compatible mode neither on nor off, and no XPath 4.0 region there)."
  `(call-with-element-static-context ,elem (lambda () ,@body)))

(defmacro element-let* ((elem) bindings &body body)
  "LET* of BINDINGS and BODY inside WITH-ELEMENT-STATIC-CONTEXT of ELEM: the form a carrier's
   own LET* takes, so its init forms see the element's static context."
  `(with-element-static-context (,elem) (let* ,bindings ,@body)))

(defun serialization-version-element-p (elem)
  "Is ELEM an xsl:output or xsl:result-document, whose `version' attribute
   is the serialization's output version, not a standard attribute?
   spec:xslt-40#backwards “Backwards Compatible Processing”: `These rules do
   not apply to the xsl:output element, whose version attribute has an
   entirely different purpose ... The effective version of an xsl:output
   element is the effective version of its parent element' — and
   xsl:result-document's version is the same serialization parameter. Such
   an element's XPath language is its parent's (internal record of 2026-12-04)."
  (or (xsl-element-p elem "output") (xsl-element-p elem "result-document")))

(defun static-element-language-version (element)
  "ELEMENT-LANGUAGE-VERSION of ELEMENT read from the tree — the innermost
   [xsl:]version on ELEMENT or an ancestor (TREE-EFFECTIVE-VERSION;
   spec:xslt-40#backwards “Backwards Compatible Processing”) —
   for a static expression, which the static pass evaluates before the
   compiler binds anything for its element: a use-when, a static variable's
   select, a shadow attribute (spec:xslt-40#static-expression “Static
   Expressions”). The language in force when ELEMENT is NIL."
  (if (null element)
      ck:*language-version*
      (element-language-version (tree-effective-version element))))

(defun tree-effective-version (element)
  "The effective version of ELEMENT read from the tree, a decimal, or NIL: the
   innermost [xsl:]version on ELEMENT or an ancestor (ELEMENT-DECLARED-VERSION's
   reading), xsl:output and xsl:result-document passed over, whose `version' is
   a serialization parameter. spec:xslt-40#backwards “Backwards Compatible
   Processing”: `The effective version of an element in a stylesheet module or
   package manifest is the decimal value of the [xsl:]version attribute ... on
   that element or on the innermost ancestor element that has such an
   attribute'. For a reader with no compiler binding for ELEMENT in force:
   STATIC-ELEMENT-LANGUAGE-VERSION, and the portability report of a call
   CHECK-FUNCTION-REFERENCES resolves after the walk
   (%REPORT-COMPILE-TIME-XSLT-40-FUNCTION-USE; internal record of 2026-12-11)."
  (loop for n in (nav:axis-ancestor-or-self element)
        while (eq (nav:node-type n) :element)
        thereis (and (not (serialization-version-element-p n))
                     (element-declared-version n))))

(defun xsl-element-in-force-p (local)
  "Does the XSLT version in force define the xsl: element LOCAL? Asked of
   the declared table for that version (XSLT-ELEMENTS-OF-VERSION: XSLT 4.0
   where XSLT-40-COMPILE-P, else XSLT 3.0), so a 4.0 element — xsl:note
   (spec:xslt-40#xsl-note-elements “The xsl:note element”, removed before compilation by DISCARDED-XSL-NOTE-P),
   xsl:select (spec:xslt-40#select-instruction “The xsl:select Instruction”), xsl:switch (spec:xslt-40#xsl-switch “Conditional Processing with xsl:switch”), xsl:array —
   is one only at 4.0; below it, it is what it always was, an element XSLT
   3.0 does not define, for COMPILE-UNKNOWN-XSL-ELEMENT to answer
   (XTSE0010, or forwards-compatible processing above 3.0). Until
   2026-10-16 this was a list of the three 4.0 names the vocabulary held,
   behind XSL-ELEMENT-SYMBOL's package test (afl-el EL2). A name with a
   symbol in the vocabulary package is CONFIRMED from the tables' answer
   for that symbol, read once (XSLT-ELEMENT-TABLES-MASK; internal record of 2026-11-30 R9);
   only a name without one searches the table."
  (let ((sym (and *xsl-vocabulary-package* (stringp local)
                  (find-symbol local *xsl-vocabulary-package*)))
        (version-bit (if (xslt-40-compile-p) 1 0)))
    (if sym
        (logbitp version-bit (xslt-element-tables-mask sym))
        (and (member local (xslt-elements-of-version (if (= version-bit 1) :4.0 :3.0))
                     :test #'string=)
             t))))

(defun xsl-element-dispatchable-p (local)
  "May the xsl: element LOCAL be dispatched by name — an element of the
   version in force (XSL-ELEMENT-IN-FORCE-P)? Else COMPILE-UNKNOWN-XSL-
   ELEMENT answers. The one test of both dispatch doors, COMPILE-XSL-
   INSTRUCTION and PROCESS-TOP-LEVEL-DECL (2026-10-12). A dispatched element
   with no compiler clause is REFUSE-UNHANDLED-XSL-ELEMENT's (an instruction
   not implemented, or XTSE0010 out of place). Until 2026-10-16 it also
   required XSL-ELEMENT-SYMBOL, whose answer was the image's reading
   history (afl-el EL2); now the answer is the declared tables' alone."
  (xsl-element-in-force-p local))

(defun element-forwards-compatible-p (elem)
  "Is ELEM itself processed with forwards compatible behavior: its own
   `version' attribute when it carries one, else the effective version
   in scope, greater than 3.0.
   spec:xslt-30#forwards (implements) “An element is processed with forwards compatible behavior if its effective version is greater than 3.0”

   The dynamic FORWARDS-COMPATIBLE-COMPILE-P answers for the SCOPE (a
   module, a template, a literal result element rebind it); the
   version attribute on the unknown element ITSELF is what every
   XSLT30TS forwards case puts there (xsl:future version=8.0 inside a
   3.0 template), and the scope alone reads it as 3.0."
  (let ((*compile-effective-version*
          (or (attr-value elem nil "version") *compile-effective-version*)))
    (forwards-compatible-compile-p)))

(defun fallback-effective-version (fallback scope)
  "The effective version of the xsl:fallback element FALLBACK, SCOPE being
   the effective version (a decimal) in force around it: FALLBACK's own
   version attribute when it has one; else, when SCOPE is 4.0 or later,
   the version this processor implements, 3.0 — so the fallback is NOT
   processed with forwards compatible behavior; else SCOPE.

   spec:xslt-40#forwards “Forwards Compatible Processing”: `For an XSLT 4.0
   processor, the effective version of an xsl:fallback element that has
   no explicit version attribute is 4.0: more generally, it is the version
   of XSLT supported by the processor.' and `This rule was not present in
   earlier versions of this specification. On a strict reading of the XSLT
   3.0 specification, for example, an xsl:fallback instruction with no
   version attribute is evaluated with forwards compatible behavior.' — and
   `developers of such processors are encouraged to adopt this rule'. It
   is a 4.0 rule, so it is taken only where the stylesheet asks for 4.0
   or later; a module declaring 3.1 keeps the 3.0 reading. Before
   2026-10-12 `<xsl:fallback select=\"833\"/>' inside an unknown element of
   a version=\"57.0\" stylesheet had its select ignored (XSLT 4.0 corpus
   version-037, XTSE0090). Whether SCOPE asks for 4.0 is XSLT-40-COMPILE-P's
   answer, not a comparison made here (2026-10-14: this read `(>= scope 4)'
   itself, a second door to a 4.0 rule)."
  (let ((own (parse-version-decimal (attr-value fallback nil "version"))))
    (cond (own own)
          ((and scope (xslt-40-compile-p scope)) 3)
          (t scope))))

(defun fallback-compile-version (fallback)
  "*COMPILE-EFFECTIVE-VERSION* for compiling the body of the xsl:fallback
   element FALLBACK — FALLBACK-EFFECTIVE-VERSION spelled as the string the
   variable holds: FALLBACK's own version attribute, \"3.0\" when that is
   the processor's version standing in for a 4.0-or-later scope, else the
   scope unchanged."
  (let ((own (attr-value fallback nil "version")))
    (cond (own own)
          ((eql (fallback-effective-version
                 fallback (parse-version-decimal *compile-effective-version*))
                3)
           "3.0")
          (t *compile-effective-version*))))

(defun compile-unknown-xsl-element (elem local &key top-level)
  "The ONE door for an xsl: element the vocabulary does not list,
   shared by both dispatch sites (PROCESS-TOP-LEVEL-DECL with
   TOP-LEVEL true, COMPILE-XSL-INSTRUCTION without). Three answers:

   - XSLT 3.0 defines the element and this processor does not
     implement it: XSLT-NOT-IMPLEMENTED — a limit of ours, never a
     rule of the stylesheet's, so never a W3C code.
   - the element is processed with forwards compatible behavior: a
     top-level one is ignored (NIL), an instruction compiles to its
     xsl:fallback children, siblings ignored; an instruction with no
     xsl:fallback child falls through to the static error.
     spec:xslt-30#forwards (implements) “then the element and its content must be ignored”
     spec:xslt-30#forwards (implements) “the result of evaluating the instruction is the concatenation of the sequences formed by evaluating the sequence constructors within its xsl:fallback children”
     spec:xslt-30#forwards (implements) “If the element has no xsl:fallback children, then a static error is reported in the same way as if forwards compatible behavior were not enabled”
   - otherwise the element is not XSLT's: XTSE0010, the code every
     XSLT30TS case for an unknown xsl: element expects (error-0010as,
     error-0010at, error-0010bb).
     spec:xslt-30#err-XTSE0010 (implements) “It is a static error if an XSLT-defined element is used in a context where it is not permitted”

   Returns IR for the instruction door and NIL for the top-level one.
   Until 2026-09-04 both doors answered every case with one
   `not a recognized XSLT element' skip.

   TWO DOORS BY LEVEL, one judgment. COMPILE-STYLESHEET validates
   before it compiles, and the validator (src/xslt/validate.lisp)
   already refuses an undefined or misplaced element at the TOP LEVEL
   and a closed content model anywhere — so at top level only the
   `ignored' branch here is live under validation; the XTSE0010 branch
   is the guard for a bypassed validation, not a second opinion. The
   instruction-level XTSE0010 IS this door's: a sequence constructor
   has no closed model, so the validator does not judge it. What the
   two share, so they cannot disagree, is XSLT-DEFINED-ELEMENT-P."
  (let ((tolerated (and (element-forwards-compatible-p elem)
                        (if top-level :ignored (compiled-fallback-body elem)))))
    (cond
      ((xslt-defined-element-p local)
       (xslt-not-implemented "xsl:~A is an XSLT 3.0 element this processor does not implement" local))
      ;; the fallback bodies are ONE sequence constructor; this door
      ;; answers with ONE instruction, as COMPILE-EXTENSION-INSTRUCTION
      ;; does for the same body.
      (tolerated (if (eq tolerated :ignored) nil (list* :sequence tolerated)))
      (t (xslt-compile-error "XTSE0010 — xsl:~A is not an XSLT element" local)))))

(defun bc-compile-p ()
  "True when the effective version in scope calls for backwards-
   compatible behavior (< 2.0). Unparseable version strings get
   modern behavior (forwards-compatible processing is the separate,
   existing path)."
  (let ((v (parse-version-decimal *compile-effective-version*)))
    (and v (< v 2))))

(defparameter +fixed-namespaces-conventional-prefixes+
  (cl-xml-vocabularies/dom:standard-namespaces :xslt-standard)
  "The :xslt-standard rows of DOM's one table of standard namespaces
   (internal record of 2026-11-05 S6), in its order. spec:xslt-40#fixed-namespaces “The fixed-namespaces Attribute”: the prefixes a
   fixed-namespaces token may name to bind \"the reserved namespace with
   which it is conventionally associated\", in the order `#standard'
   expands to — \"The string #standard, which is equivalent to specifying
   xsl xml xs xsi fn math map array err.\" Defined above its readers
   (2026-10-13, P3).")

(defvar *module-fixed-namespaces* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "A stylesheet module's outermost element → its fixed namespace bindings
   (MODULE-FIXED-NAMESPACE-BINDINGS), or :NONE when it declares none: the
   attribute is parsed once per module, not once per prefix lookup — the
   owner (ELEMENT-STATIC-NAMESPACE-BINDINGS) is asked by every expression,
   pattern and QName attribute the compiler reads. Weak on the element, so
   a compiled-and-dropped stylesheet takes its entry with it
   (2026-10-13, P3).")

(defun %fixed-namespaces-token-bindings (root token)
  "The bindings one TOKEN of ROOT's fixed-namespaces attribute contributes,
   ((PREFIX . URI) …). spec:xslt-40#fixed-namespaces “The fixed-namespaces Attribute”,
   `Each token must be one of the following. If a token falls into more
   than one of these categories, then the first one that applies takes
   precedence': `The string #standard'; `An NCName corresponding to one of
   the namespace prefixes present in the in-scope namespaces of the
   containing element node'; `Any one of the strings xsl, xml, xs, xsi, fn,
   math, map, array, err'; `A string in the form prefix=uri, where prefix
   is an NCName and uri is a (non-empty) namespace URI'; `A URI Reference
   identifying the location of an XML document whose namespace bindings are
   to be used … located … in the same way as described for xsl:include and
   xsl:import … The in-scope namespace bindings of the outermost element of
   this document are added'. `[ERR XTSE0122] It is a static error if … it is
   interpreted as a URI but cannot be dereferenced to locate a namespace
   well-formed XML document.'"
  (let ((native (nav:in-scope-namespace-bindings root))
        (eq-pos (position #\= token)))
    (flet ((ncname-p (s) (and (plusp (length s)) (cl-xml-vocabularies/xml-names::ncname-p s))))
      (cond
        ((string= token "#standard") (copy-list +fixed-namespaces-conventional-prefixes+))
        ((and (ncname-p token) (assoc token native :test #'equal))
         (list (assoc token native :test #'equal)))
        ((assoc token +fixed-namespaces-conventional-prefixes+ :test #'equal)
         (list (assoc token +fixed-namespaces-conventional-prefixes+ :test #'equal)))
        ((and eq-pos (ncname-p (subseq token 0 eq-pos)) (< (1+ eq-pos) (length token)))
         (list (cons (subseq token 0 eq-pos) (subseq token (1+ eq-pos)))))
        (t
         ;; Not a catch-all around the parse (Guard 5): a token that names
         ;; no file is XTSE0122 here; a file that is no well-formed XML
         ;; raises its parser's own error — the draft's XTSE0122 for that
         ;; case is not given (a gap, 2026-10-13).
         (let* ((directory (%effective-base-directory root))
                ;; no base URI (a stylesheet built in memory): a relative
                ;; reference names nothing
                (path (and directory
                           (probe-file (%module-reference-pathname token directory)))))
           (unless path
             (xslt-compile-error
              "XTSE0122 — fixed-namespaces token ~s is no permitted form, and as a URI ~
               it locates no namespace well-formed XML document (spec:xslt-40#fixed-namespaces “The fixed-namespaces Attribute”)" token))
           (remove-if (lambda (b) (member (car b) '(nil "") :test #'equal))
                      (nav:in-scope-namespace-bindings
                       (nav:document-element (%parse-module (namestring path)))))))))))

(defun %fixed-namespaces-module-root (elem)
  "The outermost element of ELEM's stylesheet module: the document element
   when that is a stylesheet element — the common case, found without
   consing — else the end of MODULE-ELEMENT-CHAIN (an embedded module,
   XSLT 3.0 §3.12). The chain walk on EVERY lookup cost the 3.0 gate's sets
   0.3% consing (2026-10-13, P3)."
  (let ((top (let ((r (nav:root elem)))
               (if (eq (nav:node-type r) :document) (nav:document-element r) r))))
    (if (and top (or (xsl-element-p top "stylesheet")
                     (xsl-element-p top "transform")
                     (xsl-element-p top "package")))
        top
        (car (last (module-element-chain elem))))))

(defun %parse-fixed-namespaces (root value)
  "ROOT's fixed-namespaces attribute VALUE as bindings ((PREFIX . URI) …).
   spec:xslt-40#fixed-namespaces “The fixed-namespaces Attribute”: each token's bindings in
   order (%FIXED-NAMESPACES-TOKEN-BINDINGS), and `If different tokens in the
   fixed-namespaces attribute result in multiple bindings for the same
   namespace prefix, the last one wins.' `[ERR XTSE0122] … It is not
   permitted to bind the prefix xmlns. It is not permitted to bind the
   prefix xml or the XML namespace URI http://www.w3.org/XML/1998/namespace,
   other than to each other.' `xml' itself is left out of the result, as
   NAV:IN-SCOPE-NAMESPACE-BINDINGS leaves it out (%NAMESPACE-FOR-PREFIX
   binds it everywhere). 2026-10-13 (P3)."
  (let ((bindings '())
        (xml "http://www.w3.org/XML/1998/namespace"))
    (dolist (token (split-whitespace value))
      (loop for (prefix . uri) in (%fixed-namespaces-token-bindings root token)
            do (when (or (string= prefix "xmlns")
                         (and (string= prefix "xml") (string/= uri xml))
                         (and (string/= prefix "xml") (string= uri xml)))
                 (xslt-compile-error
                  "XTSE0122 — fixed-namespaces may not bind ~a to ~a (spec:xslt-40#fixed-namespaces “The fixed-namespaces Attribute”)"
                  prefix uri))
               (setf bindings (acons prefix uri (remove prefix bindings :key #'car :test #'string=)))))
    (remove "xml" (nreverse bindings) :key #'car :test #'string=)))

(defun module-fixed-namespace-bindings (elem)
  "The fixed namespace bindings of ELEM's stylesheet module:
   (values BINDINGS PRESENT-P), PRESENT-P true when the module's outermost
   element (%FIXED-NAMESPACES-MODULE-ROOT) — an xsl:stylesheet,
   xsl:transform or xsl:package; `It is not available with simplified
   stylesheet modules' — carries a fixed-namespaces attribute and its
   version is 4.0 or later (XSLT-40-COMPILE-P; below 4.0 the attribute is
   not XSLT's, and the bindings stay native). The attribute is parsed once
   per module (%PARSE-FIXED-NAMESPACES, cached in *MODULE-FIXED-
   NAMESPACES*). 2026-10-13 (P3)."
  (let* ((root (%fixed-namespaces-module-root elem))
         (cached (gethash root *module-fixed-namespaces*)))
    (when (null cached)
      (setf cached
            (let ((value (and (or (xsl-element-p root "stylesheet")
                                  (xsl-element-p root "transform")
                                  (xsl-element-p root "package"))
                              (xslt-40-compile-p (or (element-declared-version root) 3))
                              (attr-value root nil "fixed-namespaces"))))
              (if value (list (%parse-fixed-namespaces root value)) :none)))
      (setf (gethash root *module-fixed-namespaces*) cached))
    (if (eq cached :none)
        (values nil nil)
        (values (first cached) t))))

(defun element-static-namespace-bindings (elem)
  "THE namespace bindings a prefix written in a stylesheet construct on
   ELEM resolves against — XPath expressions, patterns, and the QName,
   EQName, item-type and sequence-type attributes and their kin — as
   NAV:IN-SCOPE-NAMESPACE-BINDINGS spells them ((PREFIX . URI) …, the
   default namespace under \"\", `xml' implicit); NIL for a non-element.
   spec:xslt-40#stylesheet-element “Stylesheet Element” Namespaces: \"[Definition: The applicable static
   namespaces for an element in a stylesheet module are the fixed
   namespace bindings for the module if the root element of the module
   has a fixed-namespaces attribute, or the native namespace bindings of
   the element otherwise.]\" The one owner every such lookup asks
   (2026-10-13, P3). With fixed bindings (MODULE-FIXED-NAMESPACE-
   BINDINGS) the bindings are exactly those — spec:xslt-40#fixed-namespaces “The fixed-namespaces Attribute”: `It is not
   an error for an element within a stylesheet module to rebind a prefix
   listed in the fixed-namespaces attribute to a different URI; however
   this rebinding has no effect on the static context'. No reader of this
   owner looks up the default namespace (an unprefixed name's is
   LOOKUP-DEFAULT-NAMESPACE's, native: `The fixed-namespaces attribute has
   no effect on the interpretation of unprefixed names'), so none is
   added. The
   constructs that keep the NATIVE bindings whatever the module declares
   — literal result element and attribute names, [xsl:]exclude-result-
   prefixes and [xsl:]extension-element-prefixes, xsl:namespace-alias,
   an unprefixed name's default namespace — read
   NAV:IN-SCOPE-NAMESPACE-BINDINGS (or LOOKUP-NAMESPACE-FOR-PREFIX)
   themselves."
  (when (and elem (eq (nav:node-type elem) :element))
    (multiple-value-bind (fixed present-p) (module-fixed-namespace-bindings elem)
      (if present-p fixed (nav:in-scope-namespace-bindings elem)))))

(defun element-in-scope-namespaces (elem)
  "Prefix→URI bindings in scope at ELEM, nearest declaration winning.

   Through the NAVIGATOR generic, not an STP walk: the compiler is
   navigator-polymorphic — a stylesheet parsed by parse-xml is FXML
   DOM — and the STP-typed first draft silently returned NIL for it,
   which unstamped every expression and emptied the fallback union.
   The wml-structure pipeline's globals were the first thing to
   notice (2026-08-14): resolution then leant on the SOURCE
   document's bindings, which is exactly the wrong scope."
  ;; the applicable static namespaces (ELEMENT-STATIC-NAMESPACE-BINDINGS)
  (loop for (prefix . uri) in (element-static-namespace-bindings elem)
        when (and prefix (plusp (length prefix)))
          collect (cons prefix uri)))

(defun element-expression-namespaces (elem)
  "The namespace bindings an expression written on ELEM is stamped with:
   ELEMENT-IN-SCOPE-NAMESPACES' prefixed bindings and, when ELEM has a
   default namespace in scope, that too, as the binding (\"\" . URI).

   The default is a prefix table entry nothing looks up by prefix — an
   unprefixed NAME arrives with a NIL prefix — so it changes no name
   test; it is there for the one rule that wants it. XSLT 3.0 §24.2.2,
   fn:element-available: `If there is a default namespace in scope, then
   it is used to expand an unprefixed lexical QName.' Until 2026-10-06
   the stamp had only the prefixed bindings, so element-available('value-of')
   under xmlns=XSLT answered false in a compiled expression (XSLT30TS
   function-0302b), while a use-when — whose static pass binds the
   element's RAW bindings, default included (WITH-STATIC-NAMESPACES) —
   was handed the default and ignored it."
  (let ((prefixed (element-in-scope-namespaces elem))
        (default (lookup-default-namespace elem)))
    (if default
        (cons (cons "" default) prefixed)
        prefixed)))

(defun element-default-element-namespace (elem)
  "The default element namespace of an expression written on ELEM: its
   in-scope xpath-default-namespace, or \"\" — NO namespace — when none
   is declared. Never NIL: XSLT's static context always has an answer."
  (or (element-in-scope-default-namespace elem) ""))

(defun module-element-chain (elem)
  "ELEM and its ancestor ELEMENTS, nearest first, up to and including
   the outermost element of ELEM's stylesheet module — the nearest
   ancestor-or-self xsl:stylesheet, xsl:transform or xsl:package; the
   whole element chain when there is none (a simplified module, whose
   outermost element is the document's).

   The chain every standard-attribute lookup walks. XSLT 3.0 §3.4
   (standard-attributes): \"In an embedded stylesheet module, standard
   attributes appearing on ancestors of the outermost element of the
   stylesheet module have no effect.\" For a module that IS its
   document this is the full chain, as before; for an EMBEDDED one
   (§3.12) the walk used to run on into the host document, and an
   xsl:xpath-default-namespace on the host's root changed every path
   in the stylesheet (XSLT30TS embedded-stylesheet-001, 2026-10-05)."
  (let ((chain (remove-if-not (lambda (e) (eq (nav:node-type e) :element))
                              (nav:axis-ancestor-or-self elem))))
    (let ((module (position-if (lambda (e)
                                 (or (xsl-element-p e "stylesheet")
                                     (xsl-element-p e "transform")
                                     (xsl-element-p e "package")))
                               chain)))
      (if module (subseq chain 0 (1+ module)) chain))))

(defun element-in-scope-default-namespace (elem)
  "The xpath-default-namespace value in scope at ELEM, walking
   ancestors, nearest wins — or NIL if no element from ELEM up to the
   stylesheet root carries the attribute at all.

   Unlike ELEMENT-IN-SCOPE-NAMESPACES (a whole SET of prefix bindings,
   since many can be active at once and an inner one shadows without
   erasing the rest), this is a single scalar: XSLT's default
   namespace is one declaration, inherited and OVERRIDDEN by a nearer
   one, never merged — so nearest-wins is the whole algorithm, not an
   accumulation."
  ;; NAV:AXIS-ANCESTOR-OR-SELF, not a hand-rolled PARENT-NODE loop —
  ;; the M1 membrane guard (derivation-clones) flagged an earlier
  ;; draft of this function as reconstructing ROOT's shape (a
  ;; PARENT-NODE fixpoint) at a new call site. This walk is not ROOT
  ;; regardless — it searches nearest-first for an attribute and stops
  ;; early, where ROOT always walks to the top — but the canonical
  ;; axis primitive is the correct tool for "the ancestor chain,
  ;; nearest first" either way, not a coincidence dodge.
  ;; [xsl:]xpath-default-namespace (§3.5 standard attributes): unprefixed
  ;; on an XSLT element, in the XSLT namespace on a literal result
  ;; element — %STANDARD-ATTRIBUTE. Found by local name in ANY namespace
  ;; until 2026-10-05, so an LRE's literal `xpath-default-namespace='
  ;; attribute moved its content's paths into that namespace
  ;; (XSLT30TS xpath-default-namespace-0104).
  (some (lambda (e)
          (and (eq (nav:node-type e) :element)
               (%standard-attribute e "xpath-default-namespace")))
        (module-element-chain elem)))

(defun element-in-scope-default-collation (elem)
  "The [xsl:]default-collation in scope at ELEM as a COLLATION URI
   string, or NIL when no element from ELEM up to the stylesheet root
   carries the attribute. XSLT 3.0 §3.4 @attribute-carrier (specs/xslt-rec30.xml,
   standard-attributes), verbatim:

     'The attribute, when it appears on an element E, is used to
      specify the default collation used by all XPath expressions
      appearing in attributes or text value templates that have E as
      an ancestor, unless overridden by another default-collation
      attribute on an inner element.'

     'If the implementation recognizes one or more of the resulting
      absolute collation URIs, then it uses the first one that it
      recognizes as the default collation. [ERR XTSE0125] It is a
      static error if the value of an [xsl:]default-collation
      attribute, after resolving against the base URI, contains no
      URI that the implementation recognizes as a collation URI.'

   Nearest wins, exactly as ELEMENT-IN-SCOPE-DEFAULT-NAMESPACE — one
   scalar, inherited and overridden, never merged. The attribute is
   `default-collation` on an XSLT element and `xsl:default-collation`
   on a literal result element; both are looked for. The list is
   resolved by the collation module (first recognised URI), against
   ELEM's static base URI for a relative reference, and an
   unrecognised list is XTSE0125 raised HERE, at compile time, which
   is when XSLT 3.0 §3.4 @static-error-case calls it a static error.

   MEASURED 2026-09-02 (docs/census-targets/collation-selection.md):
   the attribute was declared on 77 element models and read by
   nothing, so `default-collation=' on xsl:stylesheet changed no
   comparison anywhere — XSLT30TS collations-0104/0106-0109/0111-0116/
   0121-0128 were all that one absence."
  (some (lambda (e)
          (and (eq (nav:node-type e) :element)
               (let ((a (element-default-collation-attribute e)))
                 (and a
                      (let ((c (cl-xml-vocabularies/collation:resolve-default-collation-list
                                (nav:string-value a)
                                :base-uri (element-static-base-uri e))))
                        (unless c
                          (xslt-compile-error
                           "XTSE0125 — default-collation ~s names no ~
                            collation this processor recognizes"
                           (nav:string-value a)))
                        (cl-xml-vocabularies/collation:collation-uri c))))))
        (module-element-chain elem)))

(defun element-default-collation-attribute (e)
  "The [xsl:]default-collation attribute node on element E, or NIL:
   `default-collation' (no namespace) on an element in the XSLT
   namespace, `xsl:default-collation' on anything else (a literal
   result element). An unprefixed attribute's namespace is \"\" on
   every navigator backend — measured, not NIL, which is why both are
   accepted."
  ;; The FIND-by-:KEY shape of ELEMENT-IN-SCOPE-DEFAULT-NAMESPACE, not
  ;; `(string= (nav:local-name att) "…")': two guards harvest the
  ;; latter idiom — xslt-vocab-conformance as an ELEMENT the compiler
  ;; dispatches on, discipline guard 26 as a name-as-text comparison —
  ;; and both went red on the first cut of this function (gate
  ;; 2026-09-02). An attribute lookup is neither.
  (let ((a (find "default-collation" (nav:axis-attribute e)
                 :key #'nav:local-name :test #'string=)))
    (and a
         (let ((ns (nav:namespace-uri a)))
           (if (xsl-element-p e)
               (or (null ns) (zerop (length ns)))
               ;; The ONE name-as-text comparison this function keeps
               ;; (discipline guard 26 allowlist row): an attribute has
               ;; no XSL-ELEMENT-P, and `xsl:default-collation' on a
               ;; literal result element is recognised by its namespace.
               (equal ns +xsl-namespace+)))
         a)))


(defun element-static-base-uri (elem)
  "The base URI ELEM would resolve to per XDM §5.2 if it were queried
   directly: ELEM's own xml:base (if any), resolved against its
   STYLESHEET ancestors' xml:base up to the stylesheet document's own
   NAV:BASE-URI. Computed at COMPILE TIME over the SOURCE tree and
   baked into the IR as a literal string — see EVALUATE-RTF, which
   stamps it onto a newly-constructed temporary tree's document node.

   Delegates to FN's runtime XDM base-uri walk (%EFFECTIVE-BASE-URI)
   rather than re-deriving the xml:base merge algorithm here: that
   walk only needs NAV:AXIS-ANCESTOR-OR-SELF and NAV:ATTRIBUTES, which
   any node supports, source or output tree alike. Reusing it is what
   keeps the merge logic (relative vs absolute xml:base, PURI:MERGE-
   URIS) in exactly one place instead of two copies drifting apart —
   the failure mode the M1 guard already caught twice this same day
   for a plainer ancestor walk (ELEMENT-IN-SCOPE-DEFAULT-NAMESPACE).

   Without this, a temporary tree built by xsl:variable/xsl:param has
   no ancestor link back into the stylesheet that constructed it, so
   base-uri() on it (or anything copied from it) came back empty or
   with a bare unresolved path — the RTF/constructed-tree gap named
   but deliberately not fixed in narrative/base-uri-2026-08.md."
  (cl-xml-vocabularies/fn::%effective-base-uri elem))

(defvar *principal-module-document* nil
  "The document node of the PRINCIPAL stylesheet module while its walk
   (WALK-STYLESHEET-MODULE) runs — the module whose base the runtime
   carries. An element in any other module, an included or imported one,
   has that module's own static base (XSLT 3.0 §5.8), which
   ELEMENT-DECLARED-STATIC-BASE-URI then stamps.")

(defun element-declared-static-base-uri (elem)
  "ELEM's static base URI when it differs from the one the runtime
   already carries, else NIL: when an xml:base attribute on ELEM or one
   of its stylesheet ancestors shapes it, or when ELEM lies in a module
   other than the principal (an included module's document('') is THAT
   module — XSLT30TS document-1003/1004 — and its relative references
   resolve beside it, document-1901). The value COMPILE-XPATH stamps as
   `(:static-base-uri URI ir)'."
  (when (or (and *principal-module-document*
                 (not (eq (nav:root elem) *principal-module-document*)))
            (some (lambda (n)
                    (and (eq (nav:node-type n) :element)
                         (attr-value n "http://www.w3.org/XML/1998/namespace" "base")))
                  (nav:axis-ancestor-or-self elem)))
    (let ((base (element-static-base-uri elem)))
      (if (pathnamep base) (namestring base) base))))

(defun source-document-element-base (elem)
  "The base an xsl:source-document ELEM's relative href resolves against
   when it is not the runtime's module base, else NIL. XSLT 3.0 §18.1: a
   relative href \"is made absolute by resolving it against the base URI
   of the xsl:source-document element\" — an inherited xml:base included,
   which the module base is not (XSLT30TS stream-004 / non-stream-004:
   xml:base=\"../../..\" on the template, 2026-10-06). Still relative when
   the stylesheet tree carried no document base; EXEC-SOURCE-DOCUMENT
   makes it absolute against the module then."
  (and (element-declared-static-base-uri elem)
       (element-static-base-uri elem)))

(defparameter +compile-stamp-operand-positions+
  '((:xpath-1.0-compat . 2) (:in-scope-namespaces . 3)
    (:default-element-namespace . 3) (:default-collation . 3) (:static-base-uri . 3)
    (:xpath-language-version . 3))
  "Compile-time stamp head -> the 1-based position of its wrapped IR
   operand within the stamped form. Every stamp COMPILE-XPATH can
   produce must be listed here, or STRIP-COMPILE-STAMPS silently stops
   seeing through it.")

(defun %ir-static-base-uri (ir)
  "The URI of IR's `(:static-base-uri URI …)' compile stamp, among its
   stamps, or NIL. Here, after +COMPILE-STAMP-OPERAND-POSITIONS+, rather
   than beside its reader in instructions.lisp, which compiles first: a
   cold compile read the table as an undefined variable
   (cold-compile-guard, 2026-09-29)."
  (loop
    (let ((pos (and (consp ir) (cdr (assoc (car ir) +compile-stamp-operand-positions+)))))
      (unless pos (return nil))
      (when (eq (car ir) :static-base-uri) (return (second ir)))
      (setf ir (nth (1- pos) ir)))))

(defun strip-compile-stamps (ir)
  "IR with every compile-time static-context stamp peeled off, down to
   the underlying expression a structural shape check actually wants
   to compare against.

   Exists because IDENTITY-SELECT-P used to hand-peel ONE stamp
   (:in-scope-namespaces) directly, assuming it was the only kind and
   the outermost. Adding :DEFAULT-ELEMENT-NAMESPACE broke that
   silently — COMPILE-XPATH now wraps it OUTSIDE :in-scope-namespaces,
   so `(eq (first select) :in-scope-namespaces)` stopped matching the
   common case, and the identity-copy fast path (source-blit) stopped
   triggering with no error, only a slower correct answer, which is
   exactly the failure shape a structural check is supposed to avoid.
   A shared peeler that walks +COMPILE-STAMP-OPERAND-POSITIONS+ makes
   the next new stamp safe by construction instead of by remembering
   to update every hand-rolled peel site."
  (loop
    (let ((pos (and (consp ir) (cdr (assoc (car ir) +compile-stamp-operand-positions+)))))
      (unless pos (return ir))
      (setf ir (nth (1- pos) ir)))))

(defvar *named-item-types* nil
  "spec:xslt-40#named-item-types “Named Item Types” during one stylesheet compile: an
   EQUAL hash table (URI . LOCAL) → entry plist (:AS RAW-AS :ELEM
   DECLARATION :PRECEDENCE P :STATE NIL|:EXPANDING|:DONE :EXPANDED STRING
   :IR ITEM-TYPE-IR), filled per module as the walk enters it
   (REGISTER-MODULE-ITEM-TYPES), read by CANONICAL-AS-TYPE (as=) and
   COMPILE-XPATH (expressions). `The xsl:item-type declaration adds an
   entry to the in-scope named item types component of the static
   context for XPath expressions, and also becomes available for use
   wherever XSLT allows an ItemType to appear.' NIL outside a compile
   (X41b, 2026-10-17).")

(defun %expand-xpath-named-item-types (ir)
  "IR, an XPath expression compiled on *COMPILE-ELEMENT*, with every
   reference to a named item type of the package expanded —
   spec:xslt-40#named-item-types “Named Item Types”, `The xsl:item-type declaration adds an entry to the in-scope
   named item types component of the static context for XPath
   expressions'. The walk is PARSER:EXPAND-NAMED-TYPES, the one owner XQuery
   4.0's `declare type' shares; XSLT's are the reading of a name (a prefix
   against the element's in-scope namespaces, a bare name in the default
   namespace for elements and types) and XTSE4035. Each definition is the
   expanded CANONICAL-AS-TYPE string's parse (its :IR, its plan's), so it
   holds no prefix the element using it might bind otherwise. X41b,
   2026-10-17."
  (flet ((resolve (qualifier local)
           (cond ((and (consp qualifier) (eq (first qualifier) :uri))
                  (cons (cl-xml-vocabularies/eqname:normalize-braced-uri (second qualifier)) local))
                 ((and (stringp qualifier) (plusp (length qualifier)))
                  (cons (and *compile-element*
                             (cdr (assoc qualifier (element-static-namespace-bindings *compile-element*)
                                         :test #'equal)))
                        local))
                 (t (cons (or (and *compile-element*
                                   (element-in-scope-default-namespace *compile-element*))
                              "")
                          local)))))
    ;; the built-in record types F&O 4.0 puts in every static context
    ;; (XEVAL::EXPAND-BUILTIN-RECORD-TYPES, 4.0 only; issue #20 call 1)
    (xeval::expand-builtin-record-types
     (if (or (null *named-item-types*) (zerop (hash-table-count *named-item-types*)))
         ir
         (let ((types '()))
           (maphash (lambda (name entry)
                      (declare (ignore entry))
                      (let ((definition (%named-item-type-definition name))
                            (entry (gethash name *named-item-types*)))
                        ;; the definition's own parse, its plan's (internal record of 2026-12-16):
                        ;; until then parsed again here
                        (unless (getf entry :ir)
                          (setf (getf entry :ir)
                                (second (as-plan-sequence-type (as-plan-for definition)))))
                        (push (cons name (getf entry :ir)) types)))
                    *named-item-types*)
           (xparse:expand-named-types
            ir types #'resolve
            :on-cycle (lambda (name)
                        (xslt-compile-error "XTSE4035 — the item type ~a refers to itself, directly ~
                                             or indirectly (spec:xslt-40#named-item-types “Named Item Types”)" (cdr name))))))
     #'resolve)))

(defun compile-xpath (expr-string)
  "Parse EXPR-STRING, stamping the IR with the effective version's
   compat wrapper when in BC scope, with the in-scope namespaces of
   the element it was written on, and with its resolved default
   element/type namespace. All expression compilation in this file
   routes through here.

   The namespace stamp is what makes a name test's prefix resolve
   against the STYLESHEET rather than against whatever source node the
   walk reaches — and against the right PART of the stylesheet. The
   transform-wide binding it supersedes was a document-wide union: it
   could not tell two elements' bindings for the same prefix apart,
   and still cannot be removed, because match patterns do not compile
   through this function.

   The default-namespace stamp is ALWAYS present when *COMPILE-ELEMENT*
   is — never conditional on whether xpath-default-namespace was
   actually declared, unlike the prefix stamp above. XSLT's static
   context has a definite answer to what an unprefixed element step
   matches, whether or not the stylesheet ever uses the attribute:
   declared → that namespace; undeclared → no namespace. Leaving it
   unstamped when undeclared would silently fall back to this engine's
   bare-XPath leniency (match any namespace) INSIDE a stylesheet, which
   is exactly the defect xpath-default-namespace-0102 and its three
   siblings exposed — see narrative/element-default-namespace-2026-08.md."
  ;; named item types expanded BEFORE the references are noted: a declared
  ;; name noted first is judged an unknown schema type (XPST0051) by
  ;; CHECK-TYPE-REFERENCES (XSLT 4.0 type-alias-006, X41b)
  ;; a raw non-Char in the stylesheet's own XPath is XPST0003 before it is
  ;; parsed, under the generation COMPILE-STYLESHEET binds and the host's
  ;; XML binding, as at EVALUATE-XPATH (internal record of 2026-11-17, decision of 2026-11-16)
  (let* ((ir (note-function-references
              (%expand-xpath-named-item-types
               (xparse:parse-xpath (cl-xml-vocabularies/fn::refuse-raw-xpath-non-char expr-string)))))
         (namespaces (when *compile-element*
                       (element-expression-namespaces *compile-element*)))
         (ir (if namespaces (list :in-scope-namespaces namespaces ir) ir))
         (default-ns (when *compile-element*
                       (element-default-element-namespace *compile-element*)))
         (ir (if default-ns (list :default-element-namespace default-ns ir) ir))
         ;; The default-collation stamp is CONDITIONAL, unlike the
         ;; default-namespace one: absent means codepoint, which is
         ;; exactly what an unstamped expression compares under, so
         ;; there is no leniency to fall into — and the common case
         ;; (no stylesheet declares one) allocates nothing.
         (default-collation (when *compile-element*
                              (element-in-scope-default-collation
                               *compile-element*)))
         (ir (if default-collation
                 (list :default-collation default-collation ir)
                 ir))
         ;; The static-base-uri stamp is CONDITIONAL too: only an
         ;; xml:base on the element or a stylesheet ancestor makes the
         ;; expression's static base differ from the module base the
         ;; runtime already carries (XSLT30TS base-uri-002/009/010,
         ;; resolve-uri-012..014, where `xml:base' was read by
         ;; base-uri() on the stylesheet's nodes and nowhere else).
         (static-base (when *compile-element*
                        (element-declared-static-base-uri *compile-element*)))
         (ir (if static-base
                 (list :static-base-uri static-base ir)
                 ir))
         ;; The LANGUAGE stamp, in a stylesheet whose regions differ in
         ;; language (*LANGUAGE-STAMPS* :ALL): the language the element's
         ;; effective version selects, bound by COMPILE-BODY-ELEMENT and its
         ;; siblings as REGION-LANGUAGE-VERSION, which EVAL-XPATH-IR binds
         ;; around the expression at run time (decision of 2026-12-04, internal record of 2026-12-04).
         ;; Inside the compat wrapper, so a reader of that wrapper still
         ;; finds it outermost.
         (ir (if *language-stamps*
                 (list :xpath-language-version ck:*language-version* ir)
                 ir)))
    (if (bc-compile-p)
        (list :xpath-1.0-compat ir)
        ;; the static check of built-in arguments (internal record of 2026-11-05 S4): a
        ;; certain type error is raised here: an implementation `may signal
        ;; a type error during the analysis phase in the same way as a
        ;; static error, even if it occurs in part of the stylesheet that
        ;; is never evaluated' (spec:xslt-30#errors); a backwards-compatible
        ;; scope converts by XPath 1.0's rules and is not asked
        (progn (xeval:static-check-builtin-arguments ir xeval:*environment*)
               ir))))

(defvar *inherited-static-bindings* '()
  "The static variables in scope where the module being walked was
   imported or included, as (NAME . VALUE) in stylesheet tree order.
   XSLT 3.0 §9.6: \"The static context for evaluation of a static
   expression only contains those static variables visible within the
   containing package whose declarations occur prior to the element
   containing the static expression in stylesheet tree order.
   Stylesheet tree order is the order that results when all xsl:import
   and xsl:include declarations are replaced by the declarations in the
   imported or included stylesheet module.\" Bound by
   PROCESS-INCLUDE-IMPORT around a sub-module's walk, and by
   STATIC-PARAMETER-BINDINGS around its own descent into one. Until
   2026-10-05 every module started empty: an importing module never
   saw its imports' statics, nor they its own (static-021).

   DECLARED HERE, not in static-exclusion.lisp beside its readers:
   PROCESS-INCLUDE-IMPORT binds it, and this file compiles first — a
   LET of a name not yet special is a LEXICAL binding, and the first cut
   bound it lexically, so no sub-module ever saw it (use-when-0133).")

(defvar *static-module-cache* nil
  "Within one COMPILE-STYLESHEET, KEY (truename, with any #fragment) →
   the module root the static walk parsed (%STATIC-MODULE-ROOT), or NIL
   outside a compilation. The tree-order walk reaches an imported module
   once per reference AND once per later import point of its importer
   (%STATIC-BINDINGS-AT); unshared, every reach re-parsed the file — the
   gate's consing ceilings for the import, include and resolve-uri sets
   went over on exactly that (2026-10-05). Declared here, beside its
   sibling, for the same load-order reason.")

(defvar *static-bindings-record* nil
  "Within one COMPILE-STYLESHEET, a module ROOT → (xsl:include/xsl:import
   element → the static bindings in scope at it), filled by ONE walk of
   ROOT (STATIC-PARAMETER-BINDINGS :RECORD) the first time any of its
   references is compiled (%STATIC-BINDINGS-AT). Asked per reference, the
   walk ran again from the top for each — measured on XSLT30TS `import':
   246 walks and 205 parses where main made 34 and 131.")

(defvar *static-parameter-overrides* nil
  "Alist of (name-string . value) supplied by the CALLER for static
   parameters, overriding the stylesheet's own `select` default.

   A static parameter is still a PARAMETER: XSLT 3.0 §3.5 has the
   caller supply it before compilation, and that is the only way to
   vary a stylesheet whose structure depends on it. Without this the
   `select` default was the only value a static parameter could ever
   have, so use-when and shadow attributes were decorative — every
   compilation of a given stylesheet produced the same tree.

   A special rather than an argument because static parameters are
   scoped to the whole PACKAGE: xsl:include and xsl:import compile
   further modules from inside the walk, and each must see the same
   bindings. Declared HERE, though static-exclusion.lisp is where it
   is read, because that file loads after this one — declaring it
   there would have made the binding below a lexical variable and the
   override silently inert.")

(defvar *component-conflicts* nil
  "Per-compilation ledger of equal-precedence duplicate declarations:
   `kind|identity` → the highest import precedence at which TWO
   declarations with that identity were seen. Bound to a fresh table
   by COMPILE-STYLESHEET; NIL outside one, in which case registration
   records nothing. Kinds: `template|name` (XTSE0660),
   `function|name/arity` (XTSE0770).

   A ledger rather than an error at the registration site because
   both rules have an `unless`. XTSE0660 (§6.2): \"It is a static
   error if a package contains more than one template with the same
   name and the same import precedence, unless it also contains a
   template with the same name and higher import precedence.\"
   XTSE0770 (§10.3): \"It is a static error for a package to contain
   two or more xsl:function declarations with the same expanded
   QName, the same arity, and the same import precedence, unless
   there is another xsl:function declaration with the same expanded
   QName and arity, and a higher import precedence.\" The
   legitimising higher-precedence declaration can arrive AFTER the
   clash in the walk — xsl:import is processed where it appears, at
   (1- precedence), and the principal's own declarations may follow
   it — so the question can only be answered once the walk is
   complete (CHECK-DUPLICATE-COMPONENTS).

   A special, not a COMPILE-STATE slot: it has no life outside one
   COMPILE-STYLESHEET call, and a defstruct slot change forces a
   restart of every warm image (CLAUDE.md, warm-image hazards).")

(defvar *mode-attribute-ledger* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): (mode-key . attribute)
   → (value precedence conflict-p), the explicit values every xsl:mode
   declaration gave each attribute, with the import precedence of the
   declaration that gave it. XSLT 3.0 §6.6.1 / XTSE0545, verbatim: \"It
   is a static error if for any named or unnamed mode, a package
   explicitly specifies two conflicting values for the same attribute
   in different xsl:mode declarations having the same import
   precedence, unless there is another definition of the same
   attribute with higher import precedence.\" %DECLARE-MODE-POLICY
   writes it; CHECK-MODE-CONFLICTS reads it once the whole package is
   walked, because the resolving higher-precedence declaration may
   come later in the walk.")

(defvar *enclosing-mode-ledger* nil
  "Per compilation (%COMPILE-STYLESHEET binds it): the facts
   spec:xslt-40#enclosing-modes “Enclosing Modes” judges across the whole package, as a list
   (DECLARED ENCLOSING REFERENCES) — every xsl:mode declaration as
   (MODE-KEY . PRECEDENCE), the enclosing ones likewise, and every
   explicit mode token of an xsl:template outside an enclosing mode as
   (MODE-KEY . ELEMENT). Read by CHECK-ENCLOSING-MODES (XTSE4020, XTSE4025)
   and by the template table, which keeps `#all' rules out of enclosing
   modes. NIL outside a compilation. 2026-10-13 (P4).")

(defvar *function-precedences* nil
  "Per-compilation `name/arity` → import precedence of the
   XSLT-FUNCTION currently filed under that key in the user-function
   table. XSLT-FUNCTION has no precedence slot (templates have one),
   and adding one is a defstruct change; a table beside the table is
   the same information without the restart. NIL outside
   COMPILE-STYLESHEET, in which case function registration falls back
   to plain replacement.")

(defvar *accumulator-precedences* nil
  "Per-package ledger, the shape of *FUNCTION-PRECEDENCES*: accumulator
   identity symbol → the import precedence of the declaration currently
   filed in COMPILE-STATE-ACCUMULATORS (XSLT-ACCUMULATOR has no slot for
   it). NIL outside %COMPILE-STYLESHEET, where a walk is last-wins.")

(defvar *hidden-accepted-functions* nil
  "Per-package ledger (bound by %COMPILE-STYLESHEET): `name/arity' (EQNAME:FUNCTION-KEY) of
   every function of a used package that does NOT cross into this one — accepted as hidden, or
   private, hidden or abstract there (COMPONENT-CROSSES-INTO-USER-P) — to the import precedence
   of the principal module whose xsl:use-package brought it (XTSE3008: only there). Such a
   function is neither merged nor a source for XTSE3050, so this is where it is still seen:
   CHECK-HIDDEN-FUNCTION-HOMONYMS raises XTSE0770 for a local declaration that wins its key at
   that precedence (decision of 2026-12-07, internal record of 2026-12-07). NIL outside a compilation.")

(defvar *mode-references* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): every mode key the
   package REFERS to — a template's mode tokens, an xsl:apply-templates
   mode, and each [xsl:]default-mode that resolves one — as a list, for
   §3.5.3's declared-modes rule (XTSE3085). NOTE-MODE-REFERENCE adds
   to it; :ALL and :CURRENT are not references to any one mode.")

(defvar *function-references* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): every PREFIXED
   function call or named function reference the package's expressions
   and patterns make, as (NAME-IR ARITY ELEMENT), for the package-level
   static check CHECK-FUNCTION-REFERENCES (XPST0017 on an extension
   function that is not available). NOTE-FUNCTION-REFERENCES adds to it
   from COMPILE-XPATH and COMPILE-PATTERN; a call compiled under XSLT
   1.0 behavior is not recorded — there the error is XTDE1425 at
   evaluation time, if ever.")

(defvar *prefix-references* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): every namespace PREFIX
   the package's expressions use in a name — a name test (`p:x', `@p:x',
   `p:*'), a kind test's name, an atomic type (`cast as p:t') — as
   (PREFIX . ELEMENT), noted by NOTE-PREFIX-REFERENCES, for
   CHECK-PREFIX-REFERENCES: XPST0081 for one ELEMENT does not bind (only
   `xml' is predeclared; %PREDECLARED-PREFIX-URI), raised whether or not
   the expression is evaluated (error-XPST0081b/c/d). Function-call
   prefixes are CHECK-FUNCTION-REFERENCES' own.")

(defvar *type-references* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): every prefixed ATOMIC
   TYPE name the package's expressions use — `cast as p:t', `castable
   as', `instance of', `treat as' — as (PREFIX LOCAL ELEMENT), noted by
   NOTE-PREFIX-REFERENCES, for CHECK-TYPE-REFERENCES: XPST0051 for an
   xs: name that is no atomic type (`3 cast as xs:anyType', type-0164),
   which until 2026-10-04 surfaced only when the cast ran.")

(defvar *template-references* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): every xsl:call-template
   the package compiles, as (NAME WITH-PARAMS ELEMENT BC-P), for
   CHECK-TEMPLATE-REFERENCES — XTSE0650, XTSE0690 and XTSE0680, which
   until 2026-10-04 were raised only when the call EXECUTED (EXEC-CALL-
   TEMPLATE), so a call nothing reached was never reported. XSLT 3.0
   §2.11: a static error is raised whether or not the construct is ever
   evaluated (narrative/static-analysis-layer-2026-10, slice 2).")

(defvar *attribute-set-references* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): every attribute-set
   name an instruction's use-attribute-sets names (xsl:copy, xsl:element,
   a literal result element), as (NAME . ELEMENT), noted at the one
   shared parse point PARSE-USE-ATTRIBUTE-SETS, for CHECK-ATTRIBUTE-SET-
   REFERENCES — XTSE0710, which for these sites was raised only when the
   instruction executed (APPLY-ATTRIBUTE-SETS). An xsl:attribute-set's
   own use-attribute-sets were already judged statically, in
   FINALIZE-ATTRIBUTE-SETS.")

(defvar *character-map-references* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): every character-map name
   an xsl:result-document's use-character-maps names, as (NAME . ELEMENT),
   noted where the instruction is compiled, for CHECK-CHARACTER-MAP-
   REFERENCES — XTSE1590, which for this attribute was raised only when the
   result was serialized (RESOLVE-CHARACTER-MAPS), so a result-document
   never executed, or never serialized, ran (internal record of 2026-12-06, decision of 2026-12-06). The
   attribute is the one serialization attribute there that is not an
   attribute value template, and works as an xsl:output's does (XSLT 3.0
   §25.1 Creating Secondary Results).")

(defvar *deferred-bodies* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): the declaration bodies
   the walk has queued — templates, functions, globals — most recent
   first, each a closure that compiles one body in the dynamic context it
   was declared in (SCHEDULE-DEFERRED-BODY). DRAIN-DEFERRED-BODIES runs them once the
   walk is done, so every body compiles against the COMPLETE declaration
   set rather than the declarations that happened to precede it.
   narrative/static-analysis-layer-2026-10, slice 3 stage A.")

(defvar *defer-bodies* t
  "When true, the declaration walk compiles a declaration's header at once
   and queues its body (*DEFERRED-BODIES*) — templates, functions, global
   variables and parameters; when NIL, each body compiles in place as it
   did before slice 3 — the A/B switch for measuring what the order
   change moves (the order in which static errors surface).")

(defvar *declarations-complete* nil
  "True while %COMPILE-STYLESHEET drains the deferred bodies: every
   declaration of every module — every xsl:import-schema among them — is
   in, so a question a body asks of the declaration set has its final
   answer now. RESOLVE-SCHEMA-TYPE-ATTRIBUTE reads it: a type= naming
   nothing in the in-scope schema types is the static XTSE1520 at once,
   rather than a marker deferred to first execution (which a body never
   executed never reported). Slice 3 stage D.")

(defvar *declaration-patterns* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): the patterns and
   expressions written on DECLARATIONS — xsl:template/@match, xsl:key's
   match and its use or content, xsl:accumulator's initial-value and its
   rules' match and select or content — as (FORM WHAT SHADOW), for
   CHECK-VARIABLE-REFERENCES. No local binding is in scope on a
   declaration (XSLT 3.0 §9.9), so each is judged against the globals
   alone and the names SHADOW binds around it (an accumulator rule's
   $value). NOTE-DECLARATION-SCOPE adds to it; until internal record of 2026-12-05 only the
   patterns were filed, and an undeclared name in a key's use or an
   accumulator's select compiled.")

(defvar *module-namespace-bindings* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): the prefix→URI
   bindings declared on the root element of every module the walk
   reaches — imported and included modules too — for the compiled
   stylesheet's STATIC-NAMESPACES. COLLECT-STATIC-NAMESPACES walks the
   principal document only, and a computed name's prefix is resolved
   at run time against that union; a prefix an IMPORTED module
   declared for its own `xsl:attribute name=\"sch002:type\"' was
   therefore `not bound in the stylesheet' (XTDE0860, XSLT30TS
   import-schema-168/169/170, 2026-09-06). WALK-STYLESHEET-MODULE
   adds to it; the principal module's bindings still come first, so a
   prefix redeclared elsewhere keeps the root's meaning.")

(defvar *function-new-each-time* (host:make-hash-table* :test 'eq :weakness :key)
  "XSLT-FUNCTION → the effective value of its new-each-time attribute
   (\"yes\", \"no\" or \"maybe\"; §10.3.2's default is maybe). The one
   consumer is CHECK-OVERRIDE-SIGNATURE — XTSE3070's third function
   rule, that the effective value on the overriding function equals
   the overridden one's. A table beside the struct for the same
   reason *FUNCTION-PRECEDENCES* is one: XSLT-FUNCTION has no slot,
   and a defstruct change costs an image restart. Weak on the key so
   a discarded compilation's functions are not held.")

(defun effective-new-each-time (elem)
  "§10.3.2: new-each-time's effective value — the attribute, or maybe."
  (let ((s (attr-value elem nil "new-each-time")))
    (if s (xsl-trim s) "maybe")))

(defun function-memoizable-p (elem)
  "May calls of the xsl:function ELEM be answered from a memo? XSLT 3.0
   §10.3.2: when new-each-time is no the function is deterministic and
   MUST return the same nodes for the same arguments; cache=\"yes\" asks
   for memoization, which a new-each-time of yes forbids (each call is
   to make new nodes) and maybe permits."
  (let ((net (effective-new-each-time elem))
        (cache (attr-value elem nil "cache")))
    (or (member net '("no" "false" "0") :test #'string=)
        (and cache (xsl-yes-p cache)
             (not (member net '("yes" "true" "1") :test #'string=))))))

(defvar *attribute-set-decls* nil
  "Per-compilation `name` → list of (precedence . XSLT-ATTRIBUTE-SET),
   most recent first, for every xsl:attribute-set declaration this
   package's walk has seen. FINALIZE-ATTRIBUTE-SETS turns it into the
   merge order §10.2 defines. NIL outside COMPILE-STYLESHEET.")

(defvar *character-map-precedences* nil
  "Per compilation: character-map name → (precedence . clash-p) for the
   declaration currently filed under that name, bound by
   COMPILE-STYLESHEET. XTSE1580 (§26.1) is \"two or more character maps
   with the same name and the same import precedence, unless it also
   contains another character map with the same name and higher import
   precedence\" — so a clash is RECORDED when seen and judged at the
   end (CHECK-CHARACTER-MAP-REFERENCES), when a higher-precedence
   declaration may have superseded it. NIL outside COMPILE-STYLESHEET,
   where the last declaration simply wins.")

(defvar *decimal-format-decls* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): every xsl:decimal-format
   declaration's EXPLICIT attributes, as name-key → list of (PRECEDENCE
   ELEMENT . ((attribute . value) …)), for CHECK-DECIMAL-FORMAT-CONFLICTS
   — XTSE1290, which needs every declaration of a name in hand and their
   import precedences (missing-static-checks arc, 2026-10-04).")

(defvar *import-cursor* nil
  "The module being walked's allocation cell for its imports' import
   precedences: (FLOOR), the value every precedence it hands out must
   exceed. Bound per module reached by xsl:import (and for the
   principal, by %COMPILE-STYLESHEET); an xsl:include shares its
   includer's cell, as textual inclusion means. See
   %ALLOCATE-IMPORT-PRECEDENCE. Declared here, above every binder —
   a `let' compiled before its defvar binds lexically.")

(defvar *global-declarations* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): every top-level
   xsl:variable / xsl:param in STYLESHEET TREE ORDER (the walk's order —
   an include or import is walked where it stands), as (NAME KIND STATIC-P
   PRECEDENCE ELEMENT), newest first, for CHECK-GLOBAL-DECLARATIONS:
   XTSE0630 (two non-static bindings of one name at its highest
   precedence) and XTSE3450 (a static variable inconsistent with an
   earlier one of lower precedence). Missing-static-checks arc,
   2026-10-04.")

(defvar *key-composites* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): every xsl:key
   declaration's effective composite value, as name → list of (COMPOSITE-P
   . ELEMENT), for CHECK-KEY-COMPOSITES (XTSE1222). A ledger rather than an
   XSLT-KEY slot: a defstruct slot change cannot be reloaded into a live
   image (CLAUDE.md).")

(defvar *output-decls* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): every xsl:output
   declaration, as output-definition key (its resolved name, or :UNNAMED)
   → list of (PRECEDENCE ELEMENT . ((attribute . value) …)) — its explicit
   attributes other than name and the three XTSE1560 exempts — for
   CHECK-OUTPUT-CONFLICTS.")

(defvar *alias-decls* nil
  "Per compilation (bound by %COMPILE-STYLESHEET): every xsl:namespace-alias,
   as literal (stylesheet) namespace URI → list of (PRECEDENCE ELEMENT .
   RESULT-URI), for CHECK-ALIAS-CONFLICTS (XTSE0810).")

(defun ledger-component-conflict (kind identity precedence)
  "Record that a second KIND declaration with IDENTITY was seen at
   PRECEDENCE. MAX, not last: a clash at the principal's precedence
   must survive a later clash inside a lower-precedence import, or
   CHECK-DUPLICATE-COMPONENTS would compare the winner against the
   wrong P. No-op when no ledger is bound."
  (when *component-conflicts*
    (let ((key (cl-xml-vocabularies/eqname:component-key kind identity)))
      (setf (gethash key *component-conflicts*)
            (max precedence
                 (gethash key *component-conflicts* precedence))))))

(defun check-duplicate-components (state)
  "XTSE0660 / XTSE0770 / XTSE3350, decided on the FINISHED tables: every identity
   the ledger marks as declared twice at precedence P is an error iff
   the entry that WON is still at P — a higher-precedence declaration
   having replaced it is exactly the rules' `unless` clause. Runs
   after the walk, alongside CHECK-COMPONENT-CONFLICTS."
  (when *component-conflicts*
    (maphash
     (lambda (key precedence)
       (let* ((kind (car key))            ; (KIND . NAME) — COMPONENT-KEY
              (identity (cdr key))
              (winner-precedence
                (cond ((string= kind "template")
                       (let ((w (gethash identity (compile-state-named state))))
                         (and w (xslt-template-import-precedence w))))
                      ((string= kind "function")
                       (and (gethash identity
                                     (compile-state-user-functions state))
                            *function-precedences*
                            (gethash identity *function-precedences*)))
                      ((string= kind "accumulator")
                       (and (gethash identity (compile-state-accumulators state))
                            *accumulator-precedences*
                            (gethash identity *accumulator-precedences*))))))
         (when (and winner-precedence (= winner-precedence precedence))
           (cond
             ((string= kind "template")
              (xslt-compile-error
               "XTSE0660 — more than one template named ~a at the same ~
                import precedence, and none at a higher precedence"
               identity))
             ((string= kind "accumulator")
              ;; spec:xslt-30#err-XTSE3350 (implements) “It is a static error for a package to contain two or more non-hidden accumulators with the same expanded QName and the same import precedence, unless there is another accumulator with the same expanded QName, and a higher import precedence”
              (xslt-compile-error
               "XTSE3350 — more than one xsl:accumulator named ~a at the ~
                same import precedence, and none at a higher precedence"
               identity))
             (t
              (xslt-compile-error
               "XTSE0770 — more than one xsl:function ~a (name/arity) at ~
                the same import precedence, and none at a higher precedence"
               identity))))))
     *component-conflicts*)))

(defun check-hidden-function-homonyms (state)
  "XTSE0770 for a local xsl:function homonymous with a function of a used package that is
   hidden in this one (decision of 2026-12-07, internal record of 2026-12-07). A component of the used package that is
   accepted as hidden, or private, hidden or abstract there, is still a component of this
   package: spec:xslt-30#accepting-components (implements) “Components that are private or hidden in the used package Q become hidden in the using package P”
   — and the rule for functions, unlike XTSE0630's and XTSE0660's, names no \"non-hidden\":
   spec:xslt-30#err-XTSE0770 (implements) “It is a static error for a package to contain two or more xsl:function declarations with the same expanded QName, the same arity, and the same import precedence, unless there is another xsl:function declaration with the same expanded QName and arity, and a higher import precedence”
   — XSLT 4.0 alike, over arity ranges (spec:xslt-40#err-XTSE0770), an overlap being a shared
   arity, which is what the per-arity keys come to. The hidden function stands at the precedence
   of the principal module whose xsl:use-package brought it (*HIDDEN-ACCEPTED-FUNCTIONS*); the
   error is due where a LOCAL declaration wins its name/arity key at that precedence, every
   such winner having a recorded precedence (*FUNCTION-PRECEDENCES*) and no merged function
   one. A local declaration of lower precedence (an xsl:import) is left as before: no equal
   precedence, and this plan's reading (REPORT question). The accumulator, the other member the
   decision names, keeps XSLT 3.0's \"non-hidden\" under 4.0 and needs nothing here: no
   accumulator of a used package is merged (PROCESS-USE-PACKAGE)."
  (when *hidden-accepted-functions*
    (let ((clashes '()))
      (maphash (lambda (key precedence)
                 (when (and (gethash key (compile-state-user-functions state))
                            *function-precedences*
                            (eql (gethash key *function-precedences*) precedence))
                   (push key clashes)))
               *hidden-accepted-functions*)
      (when clashes
        (xslt-compile-error
         "XTSE0770 — xsl:function ~{~a~^, ~} (name/arity) declared in this package at the ~
          import precedence of a used package's function of that name and arity, hidden here"
         (sort (mapcar (lambda (key) (format nil "~a#~a"
                                             (cl-xml-vocabularies/eqname:name-string (car key))
                                             (cdr key)))
                       clashes)
               #'string<))))))

(defun finalize-attribute-sets (state)
  "§10.2: \"The relevant attribute set declarations (that is, all
   declarations of attribute sets within a package sharing the same
   expanded QName) are considered in order: first in increasing order
   of import precedence, and within each precedence, in declaration
   order.\" The attribute-set table's value is that ordered LIST of
   declarations; APPLY-ATTRIBUTE-SETS evaluates each one's
   use-attribute-sets invocations and then its own xsl:attribute
   instructions, so a later declaration's attributes override an
   earlier one's on the same element.

   Installed AFTER the walk, replacing any same-name entry an
   xsl:use-package merge put there during it: \"Attribute sets
   defined in different packages are never merged by virtue of
   having the same name\" — this package's declarations win outright.

   Then XTSE0710 for an xsl:attribute-set's OWN use-attribute-sets:
   \"... or if it contains an EQName that does not match the name
   attribute of any xsl:attribute-set declaration in the containing
   package.\" Checked here, statically, because the runtime check in
   APPLY-ATTRIBUTE-SETS only fires when the set is USED — error-0710a
   declares a dangling reference on a set nothing invokes."
  (when *attribute-set-decls*
    (let ((table (compile-state-attribute-sets state)))
      (maphash (lambda (name decls)
                 ;; DECLS is most-recent-first; REVERSE restores
                 ;; declaration order, and the sort is stable so that
                 ;; order survives within each precedence.
                 (setf (gethash name table)
                       (mapcar #'cdr
                               (stable-sort (reverse decls) #'< :key #'car))))
               *attribute-set-decls*)
      (maphash (lambda (name decls)
                 (dolist (d decls)
                   (dolist (ref (xslt-attribute-set-use-sets (cdr d)))
                     ;; xsl:original (§3.5.3.4) is a symbolic reference
                     ;; APPLY-ATTRIBUTE-SETS answers, not a set in TABLE.
                     (unless (or (eq ref +xsl-original-name+) (gethash ref table))
                       (xslt-compile-error
                        "XTSE0710 — xsl:attribute-set ~a: use-attribute-sets ~
                         names no xsl:attribute-set ~a in this package"
                        name ref)))))
               *attribute-set-decls*))))

(defun warn-unreached-attribute-set-cycles ()
  "A WARNING, never an error, for each attribute-set cycle of THIS package
   that no instruction reaches (decision of 2026-12-11 (a), internal record of 2026-12-11). A cycle is
   an error only when a set is evaluated in the course of its own
   evaluation (XTDE0640, SIGNAL-ATTRIBUTE-SET-CYCLE); one that nothing
   uses is never evaluated, so the early notice the old static XTSE0720
   gave is kept as a warning.
   spec:xslt-30#errors (implements) “An implementation may produce a warning in such cases, but it must not treat it as an error.”
   Edges are this package's declarations (*ATTRIBUTE-SET-DECLS*); the
   roots are the names an instruction's use-attribute-sets names
   (*ATTRIBUTE-SET-REFERENCES*: xsl:copy, xsl:element, a literal result
   element), and a cycle is reached when one of its sets is reachable
   from a root. A set another package uses is not seen from here, so a
   cycle only a using package reaches is warned about too. xsl:original
   is not a name in this package."
  (when *attribute-set-decls*
    (labels ((edges (name)
               (loop for (nil . decl) in (gethash name *attribute-set-decls*)
                     append (remove-if-not
                             (lambda (ref)
                               (and (not (eq ref +xsl-original-name+))
                                    (nth-value 1 (gethash ref *attribute-set-decls*))))
                             (xslt-attribute-set-use-sets decl)))))
      (let ((reached (make-hash-table :test 'equal))
            (state (make-hash-table :test 'equal)) ; name → :open / :done
            (heads '()))
        ;; every set an instruction reaches, through the sets' own chains
        (labels ((reach (name)
                   (unless (gethash name reached)
                     (setf (gethash name reached) t)
                     (mapc #'reach (edges name)))))
          (dolist (ref (cdr *attribute-set-references*))
            (when (nth-value 1 (gethash (car ref) *attribute-set-decls*))
              (reach (car ref)))))
        ;; every set a back edge returns to: one per cycle met
        (labels ((visit (name)
                   (case (gethash name state)
                     (:done nil)
                     (:open (pushnew name heads :test #'equal))
                     (t (setf (gethash name state) :open)
                        (mapc #'visit (edges name))
                        (setf (gethash name state) :done)))))
          (loop for name being the hash-keys of *attribute-set-decls*
                do (visit name)))
        (dolist (name (reverse heads))
          (unless (gethash name reached)
            (xslt-warning
             "xsl:attribute-set ~a uses itself through use-attribute-sets; no ~
              instruction uses it, so this is no error, but evaluating it would ~
              be the circularity XTDE0640"
             (cl-xml-vocabularies/eqname:name-string name))))))))

(defun check-attribute-set-references (state)
  "XTSE0710 for every name an instruction's use-attribute-sets names
   (*ATTRIBUTE-SET-REFERENCES*) that is not in the FINAL attribute-set
   table — the one APPLY-ATTRIBUTE-SETS reads at run time, which until
   2026-10-04 was the only place this was judged, and only on use.
   xsl:original is answered by the running override.
   spec:xslt-30#err-XTSE0710 (implements) “or if it contains an EQName that does not match the name attribute of any xsl:attribute-set declaration in the containing package”"
  (let ((table (compile-state-attribute-sets state)))
    (dolist (ref (reverse (cdr *attribute-set-references*)))
      (destructuring-bind (name . elem) ref
        (when (eq name +xsl-original-name+)
          (refuse-original-of-abstract elem "use-attribute-sets"))
        (unless (or (eq name +xsl-original-name+) (gethash name table))
          (let ((*compile-element* elem))
            (xslt-compile-error
             "XTSE0710 — use-attribute-sets names no xsl:attribute-set ~a"
             (cl-xml-vocabularies/eqname:name-string name))))))))

(defun record-input-type-annotations (root-elem state)
  "XSLT 3.0 §4.4.1: note the `input-type-annotations' attribute of ONE
   stylesheet module's root on STATE — `This attribute has three
   permitted values: strip, preserve, and unspecified. The default
   value is unspecified.' Only strip and preserve are declarations;
   a module saying unspecified, or nothing, adds nothing. A
   simplified stylesheet (an LRE root) carries none: only an
   xsl:stylesheet / xsl:transform / xsl:package root is read."
  (when (or (xsl-element-p root-elem "stylesheet")
            (xsl-element-p root-elem "transform")
            (xsl-element-p root-elem "package"))
    (let ((v (attr-value root-elem nil "input-type-annotations")))
      (cond ((equal v "strip") (push :strip (compile-state-input-type-annotations state)))
            ((equal v "preserve") (push :preserve (compile-state-input-type-annotations state)))))))

(defun effective-input-type-annotations (state)
  "XSLT 3.0 §4.4.1 across the modules STATE walked: `if it is
   specified at this level then it must be consistent for all
   stylesheet modules within the same package. [ERR XTSE0265] It is a
   static error if there is a stylesheet module in a package that
   specifies input-type-annotations=\"strip\" and another stylesheet
   module that specifies input-type-annotations=\"preserve\"'. So one
   module's strip strips for the whole stylesheet (XSLT30TS
   strip-type-annotations-005/006: the principal says unspecified,
   an imported / included module says strip, and the source is
   stripped), and strip beside preserve is refused.
   spec:xslt-30#err-XTSE0265 (confirms) “It is a static error if there is a stylesheet module in a package that specifies input-type-annotations=\"strip\" and another stylesheet module that specifies input-type-annotations=\"preserve\"”"
  (let ((declared (compile-state-input-type-annotations state)))
    (cond ((and (member :strip declared) (member :preserve declared))
           (xslt-compile-error "XTSE0265 — one stylesheet module specifies input-type-annotations=\"strip\" and another \"preserve\""))
          ((member :strip declared) :strip)
          ((member :preserve declared) :preserve)
          (t :unspecified))))

(defun home-using-package-components (stylesheet)
  "STYLESHEET, with every component whose HOME is the marker
   :USING-PACKAGE-ROOT now homed in STYLESHEET itself. APPLY-OVERRIDES
   stamps the marker on an overriding function (and on an override
   template RULE) because §3.5.3.3 makes the overriding declaration a
   component of the USING package — its body resolves names in that
   package, private functions included (override-f-017's `p:action`)
   — and the using package's own struct does not exist while its
   overrides compile. It exists here. EXECUTE-TEMPLATE-BODY and
   APPLY-USER-XSL-FUNCTION still resolve a marker that survives (a
   struct built by some other route) to the principal at run time,
   which is right only when the using package IS the principal; this
   pass is what makes a package used by a third package resolve in
   itself."
  (let ((fns (xslt-stylesheet-user-functions stylesheet)))
    (when fns
      (maphash (lambda (k fn)
                 (declare (ignore k))
                 (when (eq (xslt-function-home fn) :using-package-root)
                   (setf (xslt-function-home fn) stylesheet)))
               fns)))
  (let ((named (xslt-stylesheet-named-templates stylesheet)))
    (when named
      (maphash (lambda (k tmpl)
                 (declare (ignore k))
                 (when (eq (xslt-template-home tmpl) :using-package-root)
                   (setf (xslt-template-home tmpl) stylesheet))
                 (when (eq (component-declaring-package tmpl) :using-package-root)
                   (record-declaring-package tmpl stylesheet)))
               named)))
  (dolist (tmpl (xslt-stylesheet-templates stylesheet))
    (when (eq (xslt-template-home tmpl) :using-package-root)
      (setf (xslt-template-home tmpl) stylesheet)))
  (when *compile-state*
    (scope-override-clones stylesheet *compile-state*))
  stylesheet)

(defun scope-override-clones (stylesheet state)
  "Give each clone STATE's xsl:override replaced a global in
   (COMPILE-STATE-OVERRIDE-CLONES) STYLESHEET's imported schemas after its
   own: the overriding global is STYLESHEET's component, but it is
   evaluated in the clone's globals pass (OVERRIDE-GLOBAL carries no home
   stamp, the override arc's recursion guard), and its as= names
   STYLESHEET's types (override-v-005's `u2'). Since a package's in-scope
   set no longer takes its caller's (COMPONENT-SCOPE-SCHEMAS, internal record of 2026-12-05
   C3), the clone is where the override's scope is given; a clone serves
   one using package, so no other package sees these names."
  (let ((own (xslt-stylesheet-imported-schemas stylesheet)))
    (dolist (clone (compile-state-override-clones state))
      (let ((clone-own (xslt-stylesheet-imported-schemas clone)))
        (setf (xslt-stylesheet-imported-schemas clone)
              (append clone-own (remove-if (lambda (v) (member v clone-own :test #'eq)) own)))))))

(defun check-character-map-references (state)
  "§26.1's three static errors over THIS package's character maps —
   they are not components (§3.5.1) and never cross xsl:use-package,
   so a reference to a map the library declares is a dangling one
   (use-package-106). XTSE1590: \"It is a static error if a name in
   the use-character-maps attribute of the xsl:output or
   xsl:character-map elements does not match the name attribute of
   any xsl:character-map in the containing package.\" XTSE1600: \"It
   is a static error if a character map references itself, directly
   or indirectly, via a name in the use-character-maps attribute.\"
   (character-map-021). XTSE1580: two declarations at one precedence
   with no higher one — the clash REGISTER-CHARACTER-MAP recorded,
   judged now that the walk is over (character-map-022). Until
   2026-09-05 only the first was checked, at serialisation, uncoded.
   XTSE1590 for xsl:result-document's use-character-maps too
   (*CHARACTER-MAP-REFERENCES*): the sentence names xsl:output and
   xsl:character-map, and the instruction's attribute works as an
   xsl:output's does, not an attribute value template there (XSLT 3.0
   §25.1 Creating Secondary Results); until internal record of 2026-12-06 (2026-12-06,
   decision of 2026-12-06) it was judged only when the result was serialized."
  (let ((maps (compile-state-character-maps state)))
    (labels ((check (names where)
               (dolist (n names)
                 (unless (and maps (gethash n maps))
                   (xslt-compile-error
                     "XTSE1590 — ~a: use-character-maps names no xsl:character-map ~a ~
                      in this package"
                     where (cl-xml-vocabularies/eqname:name-string n)))))
             (visit (name path)
               (when (member name path :test #'equal)
                 (xslt-compile-error
                   "XTSE1600 — xsl:character-map ~a references itself through ~
                    use-character-maps (~{~a~^ → ~})"
                   (cl-xml-vocabularies/eqname:name-string name)
                   (mapcar #'cl-xml-vocabularies/eqname:name-string (reverse (cons name path)))))
               (let ((cm (and maps (gethash name maps))))
                 (when cm
                   (dolist (sub (xslt-character-map-use-maps cm))
                     (visit sub (cons name path)))))))
      (let ((spec (compile-state-output-spec state)))
        (when spec
          (check (xslt-output-spec-use-character-maps spec) "xsl:output")))
      ;; xsl:result-document's, executed or not (*CHARACTER-MAP-REFERENCES*)
      (dolist (ref (reverse (cdr *character-map-references*)))
        (let ((*compile-element* (cdr ref)))
          (check (list (car ref)) "xsl:result-document")))
      (when maps
        (maphash (lambda (name cm)
                   (check (xslt-character-map-use-maps cm)
                          (format nil "xsl:character-map ~a"
                                  (cl-xml-vocabularies/eqname:name-string name)))
                   (visit name '()))
                 maps))
      (when *character-map-precedences*
        (maphash (lambda (name entry)
                   (when (cdr entry)
                     (xslt-compile-error
                       "XTSE1580 — two xsl:character-map declarations named ~a at the ~
                        same import precedence, and none higher"
                       (cl-xml-vocabularies/eqname:name-string name))))
                 *character-map-precedences*)))))

(defun check-mode-references (state root-elem)
  "XSLT 3.0 §3.5.3 / XTSE3085, verbatim: \"It is a static error, when the
   effective value of the declared-modes attribute of an xsl:package
   element is yes, if the package contains an explicit reference to an
   undeclared mode, or if it implicitly uses the unnamed mode and the
   unnamed mode is undeclared.\" And what declared means, from the same
   section: \"The package contains an xsl:mode declaration for that
   mode\" or \"The mode is a public or final mode accepted from a used
   package.\" The references are *MODE-REFERENCES*, gathered by
   NOTE-MODE-REFERENCE from template mode tokens, xsl:apply-templates
   modes and every default-mode that resolved a mode (mode-1703: a
   package default-mode naming no declaration; mode-1704: default-mode
   #unnamed with no <xsl:mode/>). An implicit package — an
   xsl:stylesheet root — is exempt: \"modes can be implicitly declared
   as in previous XSLT versions\"; so is declared-modes=\"no\". A
   template or xsl:apply-templates with NO mode attribute is not a
   reference here — see EFFECTIVE-DEFAULT-MODE for the measurement
   that decided it."
  (when (and (compile-state-explicit-package-p state)
             (xsl-boolean-attr (attr-value root-elem nil "declared-modes") t)
             *mode-references*)
    ;; the package's OWN default-mode attribute is an explicit reference
    ;; whether or not any template resolves through it (package-914d/e:
    ;; an empty package whose default-mode names no declared mode)
    (effective-default-mode root-elem)
    (dolist (key (cdr *mode-references*))
      (unless (or (gethash key (compile-state-modes state))
                  (some (lambda (source) (not (member source '(:local :override))))
                        (gethash (cl-xml-vocabularies/eqname:component-key "mode" key)
                                 (compile-state-component-sources state))))
        (xslt-compile-error
          "XTSE3085 — ~a is used but not declared: an xsl:package with ~
           declared-modes=\"yes\" must declare every mode it refers to ~
           with xsl:mode (or accept it from a used package)"
          (if (eq key :default) "the unnamed mode"
              (format nil "mode ~a" key)))))))

(defun register-character-map (state cm precedence)
  "File CM in STATE's character-map table under the import-precedence
   rules of §26.1: a higher precedence replaces, a lower is ignored, an
   equal one is a clash recorded in *CHARACTER-MAP-PRECEDENCES* for
   XTSE1580 (character-map-022) — the same table shape
   PROCESS-TOP-LEVEL-DECL's function branch keeps in
   *FUNCTION-PRECEDENCES*."
  (let* ((name (xslt-character-map-name cm))
         (table (compile-state-character-maps state))
         (entry (and *character-map-precedences*
                     (gethash name *character-map-precedences*))))
    (cond ((or (null entry) (> precedence (car entry)))
           (setf (gethash name table) cm)
           (when *character-map-precedences*
             (setf (gethash name *character-map-precedences*)
                   (cons precedence nil))))
          ((= precedence (car entry))
           (setf (cdr entry) t)))
    cm))

(defun note-implicit-template-modes (state)
  "For each LOCAL template rule's mode — declared implicitly when
   declared-modes=\"no\" — a :LOCAL source for XTSE3050 (a rule added
   to an accepted mode outside xsl:override is a second source,
   override-m-018), and, when an xsl:expose MATCHES that implicit mode,
   the visibility it gives it (package-001j)."
  (dolist (tmpl (compile-state-templates state))
    (let ((m (xslt-template-mode tmpl)))
      (when (and (null (xslt-template-home tmpl))
                 (xslt-template-pattern tmpl)
                 m (symbolp m) (not (keywordp m)))
        (record-component-source state "mode" m :local)
        ;; An IMPLICIT mode (no xsl:mode declares it) has no visibility
        ;; of its own, and §2.3.3's tier 5 makes it eligible as an
        ;; initial mode — unless an xsl:expose MATCHES it, which then
        ;; gives it that visibility (package-001j: expose mode `*'
        ;; private, so `start' is ineligible, XTDE0045). The best
        ;; match by §3.5.3's tiers, the last in document order within
        ;; one.
        (let ((key (cl-xml-vocabularies/eqname:component-key "mode" m)))
          (unless (nth-value 1 (gethash key (compile-state-visibility state)))
            (let ((best nil) (best-rank -1))
              (dolist (rule (reverse (compile-state-expose-rules state)))
                (destructuring-bind (component tokens vis) rule
                  (when (or (equal component "*") (equal component "mode"))
                    (dolist (tok tokens)
                      (let ((rank (case (component-name-match-tier tok (cdr key))
                                    (:explicit 2) (:partial-wildcard 1) (:full-wildcard 0))))
                        (when (and rank (>= rank best-rank))
                          (setf best vis best-rank rank)))))))
              (when best
                (setf (gethash key (compile-state-visibility state)) best)))))))))

(defun %static-params-under-base (root-elem base)
  "STATIC-PARAMETER-BINDINGS of ROOT-ELEM under the COMPILATION's BASE:
   ROOT-ELEM may be the pruned tree APPLY-STATIC-EXCLUSIONS rebuilt, whose
   nodes carry no base URI, so the static context's base
   (WITH-STATIC-NAMESPACES) would fall through to the working directory —
   transform-004's static `transform(map{'stylesheet-location':
   'transform-004a.xsl'})' looked for its module there (2026-10-05)."
  (cl-xml-vocabularies/fn:with-xpath-context (:xslt-base-uri base)
    (static-parameter-bindings root-elem :base base)))

(defvar *compilation-observer* nil
  "The compilation report's EXTENSION SEAM (internal record of 2026-12-11, decision of 2026-12-11): NIL, or a
   function of one argument that %COMPILE-STYLESHEET calls ONCE per compilation it
   finishes, with the finished COMPILE-STATE — after the last static check
   (%CHECK-STREAMABILITY-OR-FALL-BACK), before the state is frozen into the
   XSLT-STYLESHEET. Every component stands then, with its declared and resolved
   visibility (XSLT 3.0 §3.5.3.1 @visibility) and its sources, which the compiled
   stylesheet does not keep. NIL by default, and when NIL the call costs one read of
   this variable: nothing else on the compile path changes. Its value is never the
   engine's: the report's writer, outside the compiler
   (src/compilation-report/), binds it; an observer must not signal, and must not
   change STATE; and it reads what it needs DURING the call, because once it
   returns the compiler takes the template list apart to build the stylesheet.")

(declaim (inline notify-compilation-observer))

(defun notify-compilation-observer (state)
  "Hand STATE, a finished COMPILE-STATE, to *COMPILATION-OBSERVER* when one is bound.
   Declaimed inline, so the compile path holds the same one read and test it would hold
   written in place; a function of its own so that %COMPILE-STYLESHEET's complexity is
   not raised by the seam (internal record of 2026-12-11, crap-cc-ratchet)."
  (let ((observer *compilation-observer*))
    (when observer (funcall observer state))))

(defun %enter-principal-level-module (state module-base)
  "Enter the principal module in its stylesheet level's table at 1000: it
   is that level's top-level module, which an xsl:include in the level names
   only to be ignored at XSLT 4.0 (%ENTER-LEVEL-MODULE; include-0901b
   includes itself). MODULE-BASE is read before the static pass prunes the
   root of its base URI: a file: URI or a path as the module FILE, an
   archive part's URI kept whole, as %MODULE-REFERENCE-PATHNAME keeps it.
   Nothing is entered when the module has no location."
  (let ((principal (and module-base
                        (%module-reference-truename
                         (if (and (stringp module-base)
                                  (or (not (search "://" module-base))
                                      (string-equal module-base "file:" :end1 5)))
                             (uri-to-module-pathname module-base)
                             module-base)))))
    (when principal
      (push (cons 1000 principal) (compile-state-level-modules state)))))

(defun %compile-stylesheet (root-node &key base-uri
                                       (static-parameters nil static-p)
                                       imported-schemas)
  "ROOT-NODE is a stylesheet's document node (or its root element).
   BASE-URI is used to resolve relative xsl:include / xsl:import
   hrefs — defaults to the node's base URI (STYLESHEET-BASE-URI,
   through the navigator) or the current directory.
   STATIC-PARAMETERS is an alist of (name . value) supplied for
   `xsl:param static=\"yes\"` declarations, which the caller must fix
   BEFORE compilation because use-when and shadow attributes read them
   (§9.6). IMPORTED-SCHEMAS is a list of schema document pathnames the
   caller imports on the stylesheet's behalf, exactly as if each were
   named by an `xsl:import-schema schema-location=' — the processor
   API's schema pool (XSLT 3.0 §3.14 @in-scope-schema-components: the in-scope schema components
   are `those imported by xsl:import-schema declarations' AND `any
   others the implementation makes available'); the XSLT30TS
   catalogue's `role=\"stylesheet-import\"' environment schemas are
   this. Returns a compiled XSLT-STYLESHEET.

   An engine entry point (internal record of 2026-11-19): outside every engine scope it
   re-enters itself inside NAV:WITH-ENGINE-SCOPE, with STATIC-PARAMETERS
   only when the caller supplied them."
  (nav:enter-engine-scope %compile-stylesheet
                          (apply #'%compile-stylesheet root-node :base-uri base-uri
                                 :imported-schemas imported-schemas
                                 (and static-p (list :static-parameters static-parameters))))
  (let* (;; the compile-time evaluations (use-when, static parameters,
         ;; shadow attributes, ...) under the fold's own budget while a
         ;; quota is bound (internal record of 2026-11-22): refused here, not spent at run time
         (nav:*meter* (nav:compile-time-meter))
         (nav:*ledger* (nav:meter-ledger-of nav:*meter*))
         (*static-parameter-overrides*
           (if static-p static-parameters *static-parameter-overrides*))
         (state (make-compile-state))
         (*compile-state* state)
         ;; Per-package ledgers — see their defvars. Fresh per package.
         (*component-conflicts* (make-hash-table :test 'equal))
         (*function-precedences* (make-hash-table :test 'equal))
         ;; spec:xslt-40#named-item-types “Named Item Types”: the package's named item types (X41b)
         (*named-item-types* (make-hash-table :test 'equal))
         (*accumulator-precedences* (make-hash-table :test 'equal))
         (*hidden-accepted-functions* (make-hash-table :test 'equal))
         (*attribute-set-decls* (make-hash-table :test 'equal))
         (*character-map-precedences* (make-hash-table :test 'equal))
         (*decimal-format-decls* (make-hash-table :test 'equal))
         (*global-declarations* (list :declarations))
         (*key-composites* (make-hash-table :test 'equal))
         (*output-decls* (make-hash-table :test 'equal))
         (*alias-decls* (make-hash-table :test 'equal))
         (*mode-attribute-ledger* (make-hash-table :test 'equal))
         (*enclosing-mode-ledger* (list nil nil nil))
         ;; A cons so NOTE-MODE-REFERENCE's pushes land in THIS binding.
         (*mode-references* (list :references))
         (*function-references* (list :references))
         (*prefix-references* (list :references))
         (*type-references* (list :references))
         (*template-references* (list :references))
         (*attribute-set-references* (list :references))
         (*character-map-references* (list :references))
         (*deferred-bodies* (list :bodies))
         (*declarations-complete* nil)
         (*pattern-irs* (make-hash-table :test 'eq))
         (*declaration-patterns* (list :patterns))
         (*module-namespace-bindings* (list :bindings))
         ;; a DIRECTORY for MERGE-PATHNAMES, whose defaults would lend a
         ;; module FILE's name and type to an href lacking them — a file:
         ;; URI string read as one (MODULE-BASE-DIRECTORY, afl-lead E3)
         (root-base (module-base-directory (or base-uri
                                               (stylesheet-base-uri root-node)
                                               (host:default-directory))))
         ;; the static base a PREPARED run binds (MODULE-BASE), read
         ;; HERE: the static pass below rebinds ROOT-NODE to a pruned
         ;; element that carries no base URI
         (module-base (or base-uri (stylesheet-module-pathname root-node)))
         (root-elem (if (eq (nav:node-type root-node) :document)
                        (nav:document-element root-node)
                        root-node)))
    ;; The caller's schemas first: they are in scope for every
    ;; xsl:import-schema the stylesheet then makes, and deduplicated by
    ;; namespace the same way (an xsl:import-schema naming the same
    ;; namespace later is the no-op §3.14 @re-import-is-a-no-op makes it).
    ;; Each with its DOCUMENT noted, the file it resolves to, as an
    ;; xsl:import-schema's is (NOTE-SCHEMA-DOCUMENT): so two packages
    ;; compiled with one environment schema hold one set of components once
    ;; linked, and with two different ones for a namespace are XTSE0220
    ;; (CHECK-PACKAGE-SCHEMA-CONSISTENCY; internal record of 2026-12-06 item 3). Until then the
    ;; registry knew no document for them.
    (dolist (path imported-schemas)
      (let ((vocabulary (xsd:walk-xsd-pathname path)))
        (when (and vocabulary
                   (not (member (xsd:xsd-vocabulary-uri vocabulary)
                                (compile-state-imported-schemas state)
                                :key #'xsd:xsd-vocabulary-uri :test #'equal)))
          (note-schema-document state (environment-schema-document path) vocabulary)
          (push vocabulary (compile-state-imported-schemas state)))))
    ;; use-when FIRST of all: XSLT 3.0 §3.13 removes excluded elements
    ;; from the stylesheet before anything else sees them, so neither
    ;; validation nor compilation should ever meet one.
    (let ((pruned (let ((cl-xml-vocabularies/fn::*static-stylesheet-document*
                          root-node))
                    ;; doc('') and document('') inside a use-when or a
                    ;; shadow attribute must reach THIS stylesheet. The
                    ;; compiled struct that normally carries it is built
                    ;; at the bottom of this function, so during the
                    ;; static pass the ordinary route is necessarily
                    ;; empty — and an empty result is indistinguishable
                    ;; from a legitimately empty AVT (package-version-910
                    ;; needs empty to stay an error), so it cannot be
                    ;; papered over downstream.
                    (apply-static-exclusions root-elem))))
      (unless (eq pruned :excluded)
        ;; The static pass answers with a PIECE document since
        ;; 2026-08-19; the `typep stp:document` here would have taken
        ;; the document node itself as the root element.
        (setf root-elem (if (eq (nav:node-type pruned) :document)
                            (nav:document-element pruned)
                            pruned)
              root-node pruned)))
    ;; Static validity next: a stylesheet that is invalid should be
    ;; reported as invalid, not compiled into whatever the compiler
    ;; makes of an invalid tree. See src/xslt/validate.lisp.
    (validate-stylesheet root-elem)
    ;; every [xsl:]schema-role this module writes, for XTSE4045 (internal record of 2026-10-29)
    (note-schema-role-uses root-elem state)
    ;; The principal at 1000, its imports in (999, 1000) — a used
    ;; package's components, shifted to 999, stay below every one.
    ;; …and the principal is its level's top-level module
    ;; (%ENTER-PRINCIPAL-LEVEL-MODULE).
    (%enter-principal-level-module state module-base)
    (let ((*import-cursor* (list 999)))
      (walk-stylesheet-module root-node state root-base 1000))
    ;; Slice 3: every queued body, now that every declaration of every
    ;; module is in — and before anything below reads a body or a ledger
    ;; the bodies fill (mode, function, template references).
    (setf *declarations-complete* t)
    (drain-deferred-bodies)
    ;; §3.5.3: xsl:expose is resolved against the WHOLE package
    ;; manifest, so it has to run after the walk (and after
    ;; include/import have merged their declarations in) rather than
    ;; at each declaration site.
    (resolve-exposed-visibility state)
    ;; XTSE3050 last: the conflict question is about the FINISHED
    ;; manifest, and xsl:expose/xsl:accept can still change what
    ;; counts as accepted right up to the end of the walk.
    (note-implicit-template-modes state)
    (check-component-conflicts state)
    ;; XTSE0660 / XTSE0770 likewise on the finished tables: a
    ;; same-precedence clash is only an error if nothing higher
    ;; superseded it. Then attribute sets: the §10.2 merge order, and
    ;; XTSE0710 for their own dangling use-attribute-sets.
    (check-duplicate-components state)
    ;; XTSE0770 for a local function homonymous with a HIDDEN one of a
    ;; used package (decision of 2026-12-07): its key, too, is only final now.
    (check-hidden-function-homonyms state)
    ;; XTSE1290: one decimal format's declarations, all in hand
    (check-decimal-format-conflicts)
    (merge-decimal-formats state)
    ;; XTSE0630 / XTSE3450: every global declaration, in tree order
    (check-global-declarations)
    ;; XTSE1222: one key name, one composite value
    (check-key-composites)
    ;; XTSE1560: one output definition's declarations, all in hand
    (check-output-conflicts)
    ;; XTSE0810: one literal namespace, one alias target
    (check-alias-conflicts)
    (finalize-attribute-sets state)
    ;; XTSE0710 for an instruction's use-attribute-sets: on the finished
    ;; table, whether or not anything is ever invoked. A cycle among the
    ;; sets is no static error (XSLT 3.0's XTDE0640 on evaluation,
    ;; SIGNAL-ATTRIBUTE-SET-CYCLE; decision of 2026-12-11, internal record of 2026-12-11): a cycle no
    ;; instruction reaches draws a warning, never an error.
    (warn-unreached-attribute-set-cycles)
    (check-attribute-set-references state)
    ;; XTSE1590: every use-character-maps name is a map of THIS package.
    (check-character-map-references state)
    (check-mode-conflicts state)
    ;; XTSE4040: a template rule's as= against its modes' (XSLT 4.0)
    (check-mode-result-types state)
    (check-enclosing-modes)
    (check-space-conflicts state)
    (check-mode-references state root-elem)
    ;; §6.6.3's strict/lax reading of a pattern's leading element name
    ;; (and XTSE3105) needs the modes' typed= FINAL and every template in.
    (apply-typed-mode-patterns state)
    ;; XTSE4045 and cross-role XTSE0220 (spec:xslt-40#multiple-schemas “Multiple Schemas”), once every
    ;; xsl:import-schema of every module is in (internal record of 2026-10-29)
    (check-schema-roles state)
    ;; …and XTSE0220 across packages, the registry's own check (internal record of 2026-12-05 C2)
    (check-package-schema-consistency state)
    ;; XTSE3070's union identities, once every xsl:import-schema is in
    ;; (internal record of 2026-12-06 item 2)
    (judge-pending-override-types state)
    ;; XPST0017 for an unavailable extension function, once every
    ;; xsl:function (own or accepted) is in.
    (check-function-references state)
    ;; XTSE0770 for a function homonymous with a constructor function of an
    ;; imported type, once every xsl:function is in (internal record of 2026-12-05 C6)
    (check-constructor-homonyms state)
    ;; XPST0081 for a prefixed name test / type with an unbound prefix
    (check-prefix-references)
    ;; XPST0051 for an xs: type name that is no atomic type
    (check-type-references state)
    ;; XPST0008 likewise, once every global of every module is in.
    (check-variable-references state)
    ;; XTSE0650 / XTSE0690 / XTSE0680 for every xsl:call-template, once
    ;; the named-template table is final (overrides and accepted
    ;; components included) — the table EXEC-CALL-TEMPLATE reads.
    (check-template-references state)
    ;; XSLT 3.0 §19.10: every declared-streamable construct must be
    ;; guaranteed-streamable (XTSE3430; XTSE3155, XTSE0730 beside it).
    ;; Last, because it reads the modes, the functions, the attribute
    ;; sets and the named templates as they finally stand.
    ;; Marked first: the invocations whose callee sees no current group
    ;; (§14.2.2) — a static rule, so it runs on the fallback path too.
    (mark-group-clearing-invocations state)
    (%check-streamability-or-fall-back state)
    ;; the compilation report's seam (internal record of 2026-12-11, decision of 2026-12-11): the finished
    ;; state, once, before the templates list below is taken apart; NIL costs
    ;; this one read (inlined)
    (notify-compilation-observer state)
    (let* ((tmpls (nreverse (compile-state-templates state)))
           (table (build-template-table tmpls (mapcar #'car (second *enclosing-mode-ledger*))))
           (result-ns (collect-result-namespaces root-elem))
           ;; The principal module's bindings first (they win), then
           ;; every other module's — see *MODULE-NAMESPACE-BINDINGS*.
           (static-ns (let ((root-ns (collect-static-namespaces root-node)))
                        (append root-ns
                                (remove-if (lambda (b) (assoc (car b) root-ns :test #'string=))
                                           (remove-duplicates
                                            (cdr *module-namespace-bindings*)
                                            :key #'car :test #'string= :from-end t)))))
           ;; Computed here rather than inside APPLY-STATIC-EXCLUSIONS
           ;; because that pass returns early on a stylesheet with no
           ;; use-when and no shadow attributes — which is most of
           ;; them, including every stylesheet whose static parameter
           ;; is only ever read as a variable.
           ;; Under the COMPILATION'S base: ROOT-ELEM here may be the
           ;; pruned tree APPLY-STATIC-EXCLUSIONS rebuilt, whose nodes
           ;; carry no base URI, so the static context's base
           ;; (WITH-STATIC-NAMESPACES) fell through to the working
           ;; directory — transform-004's static
           ;; `transform(map{'stylesheet-location': 'transform-004a.xsl'})'
           ;; looked for the module there (2026-10-05).
           (static-params (%static-params-under-base
                           root-elem (or base-uri (stylesheet-base-uri root-node) root-base))))
      (multiple-value-bind (gci-type gci-use gci-as) (finalize-global-context-item state)
      ;; XSLT 2.0 §2.9: with the globals' context item type known only now, the
      ;; globals that read `.' get their one judgment under it.
      (%judge-globals-under-context-item state gci-type)
      ;; the run-time schema-role scopes take their roles' final lists
      ;; before the compiled struct takes the unnamed role's (internal record of 2026-10-29)
      (fill-schema-role-scopes state)
      ;; …and the imported schemas are handed over: a keyref still pending
      ;; on them is judged now (internal record of 2026-11-14)
      (judge-imported-schema-keyrefs state)
      (home-using-package-components
      (make-xslt-stylesheet :static-params static-params
                            :global-context-item-type gci-type
                            :global-context-item-use gci-use
                            :global-context-item-as gci-as
                            :templates tmpls
                            :template-table table
                            :named-templates (compile-state-named state)
                            :group-clearing-invocations
                            (compile-state-group-clearing-invocations state)
                            :globals (highest-precedence-globals
                                      (nreverse (compile-state-globals state)))
                            :strip-rules (nreverse (compile-state-strip-rules state))
                            :input-type-annotations (effective-input-type-annotations state)
                            :key-decls (propagate-key-backwards
                                        (check-key-collations
                                         (nreverse (compile-state-key-decls state))))
                            :user-functions (compile-state-user-functions state)
                            :attribute-sets (compile-state-attribute-sets state)
                            :character-maps (compile-state-character-maps state)
                            :output-spec (compile-state-output-spec state)
                            :named-output-specs (compile-state-named-output-specs state)
                            :result-namespaces result-ns
                            ;; before :IMPORTED-SCHEMAS, whose NREVERSE
                            ;; takes the list it reads (internal record of 2026-12-05 C2)
                            :schema-registry (package-schema-registry state)
                            :imported-schemas (nreverse
                                               (compile-state-imported-schemas
                                                state))
                            :accumulators (compile-state-accumulators state)
                            :package-name (compile-state-package-name state)
                            :package-version (compile-state-package-version state)
                            :visibility (compile-state-visibility state)
                            :item-types (%package-item-types)
                            :static-namespaces static-ns
                            :namespace-aliases (compile-state-namespace-aliases state)
                            :decimal-formats (compile-state-decimal-formats state)
                            :modes (compile-state-modes state)
                            ;; §2.3.3: the root's default-mode is the
                            ;; initial mode when none is supplied; a
                            ;; default-mode of #unnamed (or none) is NIL.
                            :default-mode (let ((key (and (default-mode-attr-of root-elem)
                                                          (effective-default-mode root-elem))))
                                            (and key (not (eq key :default)) key))
                            :declared-modes-p
                            (and (compile-state-explicit-package-p state)
                                 (xsl-boolean-attr
                                   (attr-value root-elem nil "declared-modes") t))
                            ;; The SAME table, carried over — not
                            ;; copied — so runtime lookups see every
                            ;; instruction registered while walking
                            ;; every module (source-location-2026-08).
                            :instruction-locations
                            (compile-state-instruction-locations state)
                            :module-base module-base
                            ;; Stash the parsed stylesheet root so
                            ;; fn:document('') (XSLT 1.0/2.0 §12.1)
                            ;; can return the stylesheet itself.
                            ;; The DOCUMENT node, not the stylesheet
                            ;; element: `document('')' is the containing
                            ;; stylesheet module as a document, so
                            ;; `document('')/*' is xsl:stylesheet (SaxonJ-HE
                            ;; 13.0). The static pass above rebinds
                            ;; ROOT-NODE to the pruned ELEMENT, which left
                            ;; `/*' answering the stylesheet's top-level
                            ;; declarations instead (2026-09-22, found by
                            ;; the Rust tier opening fn:document).
                            :source-document (if (eq (nav:node-type root-node) :document)
                                                 root-node
                                                 (or (nav:root root-node) root-node))))))))

(defvar *streaming-fallback* nil
  "The STREAMING FALLBACK configuration (XSLT 3.0 §19.10): when true, a
   construct declared streamable that is not guaranteed-streamable does
   not refuse the package with XTSE3430 — the stylesheet is compiled and
   run with every streamable construct evaluated non-streaming, as the
   REC permits (\"a processor may … fall back to non-streaming
   evaluation\"). NIL, the default, is the conformant streaming
   processor's refusal. Set by the host, never by the engine; the XSLT30
   driver sets it for a case declaring feature `streaming-fallback'
   (that set's description: \"designed for a streaming processor that is
   configured to fall back to non-streaming mode if the stylesheet is
   found to be non-streamable\").")

(defvar *streaming-fallback-taken* nil
  "Within one COMPILE-STYLESHEET: T once %CHECK-STREAMABILITY-OR-FALL-
   BACK has fallen back. The compiled stylesheet is then recorded in
   *STREAMING-FALLBACK-STYLESHEETS*.")

(defvar *streaming-fallback-stylesheets* (host:make-hash-table* :test 'eq :weakness :key)
  "Compiled stylesheets that fell back from streaming (*STREAMING-
   FALLBACK*): CALL-WITH-TRANSFORM-SCOPE runs them with *STREAM-EXECUTION*
   off. A side table, not a struct slot, so the compiled-stylesheet
   layout is unchanged.")

(defun streaming-fallen-back-p (compiled)
  "Did COMPILED fall back from streaming at compile time?"
  (and compiled (gethash compiled *streaming-fallback-stylesheets*) t))

(defun %check-streamability-or-fall-back (state)
  "CHECK-STREAMABILITY, or — under *STREAMING-FALLBACK* — its XTSE3430
   taken as the signal to fall back rather than refuse: the rest of the
   compilation proceeds and the stylesheet runs non-streaming
   (*STREAMING-FALLBACK-TAKEN*). Every other error of the check (XTSE3155,
   XTSE0730) is still an error: only guaranteed-streamability is what
   fallback relaxes."
  (if *streaming-fallback*
      (handler-case (check-streamability state)
        (xslt-compilation-error (c)
          (if (search "XTSE3430" (princ-to-string c))
              (setf *streaming-fallback-taken* t)
              (error c))))
      (check-streamability state)))

(defun note-stylesheet-homes (node)
  "The namespace homes of the names in the stylesheet tree NODE — each
   element's and each of its attributes' — noted as read by the compile in
   progress (EQNAME:NOTE-HOME-READ). The principal module's tree is parsed
   before COMPILE-STYLESHEET begins, outside its collector, and a literal
   result element in a document's vocabulary is a name the compiled
   stylesheet holds (internal record of 2026-11-20, decision of 2026-11-19); a module the compile parses
   itself (xsl:include, xsl:import) reaches the collector through the
   parse's own name door."
  (labels ((note (n)
             (let ((name (nav:name n)))
               (when (symbolp name)
                 (cl-xml-vocabularies/eqname:note-home-read (symbol-package name)))))
           (walk (n)
             (when (eq (nav:node-type n) :element)
               (note n)
               (dolist (a (nav:attributes n))
                 (unless (consp a)
                   (note a))))
             (dolist (c (nav:element-children n))
               (walk c))))
    (walk node)))

(defun %compile-stylesheet-pass (stamps root-node &key base-uri
                                                   (static-parameters nil static-p)
                                                   imported-schemas)
  "One compilation of COMPILE-STYLESHEET's, *LANGUAGE-STAMPS* bound to
   STAMPS and *PRINCIPAL-LANGUAGE-VERSION* to the language it binds (internal record of 2026-12-04):
   %COMPILE-STYLESHEET (which carries the contract) under the static
   error policy: *COLLECTED-STATIC-ERRORS* bound fresh, and, under
   *STATIC-ERROR-POLICY* :ALL, XSLT-STATIC-ERRORS signalled with every
   error the boundaries recorded once the whole walk is over — a
   compilation that collected anything must not be handed back as if
   it had succeeded (XSLT 3.0 §2.9). Under :FIRST the set is always
   empty on return, the first error having unwound. STATIC-PARAMETERS
   is passed on only when supplied, so its absence stays distinguishable
   from an empty list.

   …and under a fresh XSD:*VOCABULARY-SCOPE*, kept on the compiled
   stylesheet: every schema this compilation walks — the caller's
   IMPORTED-SCHEMAS, each xsl:import-schema, and what their xs:import /
   xs:include reach — lands in this stylesheet's own vocabularies, not
   the image's (XSLT 3.0 §3.14, in-scope schema components are the
   stylesheet's). A namespace the compile only NAMES (xsl:import-schema
   namespace= with no location, a prefix bound to an image-level
   vocabulary) is still found in the image registry through the
   scope's fall-through. Before 2026-09-06 every compile merged into the
   namespace's one image-wide vocabulary, so compiling a second
   stylesheet changed what an already-compiled first one saw at run
   time (schema-type-identity arc).

   …and under the XPath language version the stylesheet asks for
   (STYLESHEET-LANGUAGE-VERSION through CK:LANGUAGE-VERSION-FOR): the
   compiler parses its XPath, patterns and sequence types, so a
   version=\"4.0\" stylesheet's XPath 4.0 is read here (2026-10-14).

   A foreign ROOT-NODE (a cxml-stp or FXML stylesheet) is admitted first,
   copied once into a piece tree (NAV:ADMIT-NODE, internal record of 2026-11-19), so the
   compiled stylesheet and fn:document('') hold the engine's nodes.

   …and the compiled stylesheet PINS every namespace home the compile read
   names from — its own tree's (NOTE-STYLESHEET-HOMES), its patterns' and
   expressions', its modules' and the schemas' it imports
   (EQNAME:WITH-HOME-PINS): a home a document made is releasable in
   principle, never while a stylesheet holds names in it (internal record of 2026-11-20,
   decision of 2026-11-19)."
  (setf root-node (nav:admit-node root-node))
  (let* ((ck:*language-version*
           (ck:language-version-for nil (stylesheet-language-version root-node)))
         (*principal-language-version* ck:*language-version*)
         (*language-stamps* stamps)
         (*collected-static-errors* '())
         (*static-module-cache* (make-hash-table :test 'equal))
         (*static-bindings-record* (make-hash-table :test 'eq))
         (*streaming-fallback-taken* nil)
         (scope (xsd:make-vocabulary-scope)))
    ;; The whole compilation is the OUTERMOST *STATIC-ERROR-POLICY* :ALL
    ;; boundary: the assembly checks after the declaration walk
    ;; (XTSE3050's conflicts, XTSE0660/0770 on the finished tables) sit
    ;; inside no inner boundary, and an error there used to escape as
    ;; itself and take the collected set with it — package-022err's
    ;; XTSE3050 was never in its greedy set. Under :FIRST it is the body.
    (let* (;; F&O 4.0 functions a lower-version region calls under
           ;; XEVAL::*XSLT-PROCESSOR-VERSION* :4.0 are reported as the
           ;; compile resolves them — every static call and named reference
           ;; (CHECK-FUNCTION-REFERENCES) — once each (X42 item 0), on the
           ;; region's declared version under every reading (internal record of 2026-12-11)
           (report-key (list :compile))
           ;; the principal module's version attribute AS WRITTEN, which the
           ;; warning names (and the run-time report reads back,
           ;; *XSLT-40-DECLARED-VERSIONS*); text for a message, it decides
           ;; nothing, so it is no reading XSLT-40-COMPILE-P must account for
           (declared-version
             (let ((root (if (eq (nav:node-type root-node) :document)
                             (nav:document-element root-node)
                             root-node)))
               (and root (eq (nav:node-type root) :element)
                    (or (attr-value root nil "version") (attr-value root +xsl-namespace+ "version")))))
           (xeval::*xslt-40-function-use-hook*
             (lambda (sym)
               (%report-compile-time-xslt-40-function-use sym report-key declared-version)))
           ;; the compiled stylesheet PINS every namespace home the compile
           ;; read names from (internal record of 2026-11-20, decision of 2026-11-19)
           (compiled (cl-xml-vocabularies/eqname:with-home-pins
                       (note-stylesheet-homes root-node)
                       (with-static-error-boundary (root-node nil)
                         (let ((xsd:*vocabulary-scope* scope))
                           (if static-p
                               (%compile-stylesheet root-node
                                                    :base-uri base-uri
                                                    :static-parameters static-parameters
                                                    :imported-schemas imported-schemas)
                               (%compile-stylesheet root-node
                                                    :base-uri base-uri
                                                    :imported-schemas imported-schemas)))))))
      (when *collected-static-errors*
        (error 'xslt-static-errors :errors (reverse *collected-static-errors*)))
      (setf (xslt-stylesheet-schema-scope compiled) scope)
      ;; what the compile reported is the stylesheet's, so a run-time
      ;; resolution of the same function stays quiet
      (setf (gethash compiled *xslt-40-declared-versions*) declared-version)
      (let ((seen (gethash report-key *xslt-40-functions-reported*)))
        (when seen
          (setf (gethash compiled *xslt-40-functions-reported*) seen)
          (remhash report-key *xslt-40-functions-reported*)))
      ;; *STREAMING-FALLBACK*: a stylesheet whose streamability check fell
      ;; back runs non-streaming (CALL-WITH-TRANSFORM-SCOPE)
      (when *streaming-fallback-taken*
        (setf (gethash compiled *streaming-fallback-stylesheets*) t))
      compiled)))

(defun %package-root-p (root-node)
  "Is ROOT-NODE (a document or its element) an xsl:package?"
  (let ((root (if (eq (nav:node-type root-node) :document)
                  (nav:document-element root-node)
                  root-node)))
    (and root (eq (nav:node-type root) :element) (xsl-element-p root "package"))))

(defun compile-stylesheet (root-node &rest door-args &key base-uri
                                       (static-parameters nil static-p)
                                       imported-schemas
                                       readings)
  "Compile the stylesheet ROOT-NODE (%COMPILE-STYLESHEET-PASS, which carries
   the static-error contract; %COMPILE-STYLESHEET the compilation's own),
   each expression in the XPath language its element's effective version
   selects (ELEMENT-LANGUAGE-VERSION; decision of 2026-12-04, internal record of 2026-12-04).

   Compiled once, unstamped, in the principal's language — a stylesheet of
   one language compiles to the IR it always did. When an element of
   another language is reached (REGION-LANGUAGE-VERSION throws), the
   stylesheet is compiled again with every expression stamped with its own
   (*LANGUAGE-STAMPS* :ALL). A package (xsl:package) at the 4.0 processor
   level is stamped from the start: the stylesheets that use it may be of
   another language. The first compilation's warnings are not withdrawn:
   a stylesheet compiled twice may report one twice.

   READINGS (internal record of 2026-12-09, decision of 2026-12-06): the reading profile to compile under
   — a bundle keyword, a DOM:READING-PROFILE or a plist (DOM:RESOLVE-READINGS);
   NIL, the profile in force. The compiled stylesheet carries the profile it
   was compiled under (XSLT-STYLESHEET-READING-PROFILE), NIL when none was.

   *XSLT-HOST-LANGUAGE-VERSION* is bound to the version in force when no
   TRANSFORM bound it — the language below 4.0."
  (nav:enter-readings (readings compile-stylesheet)
                      (apply #'compile-stylesheet root-node door-args))
  (let* ((root-node (nav:admit-node root-node))
         (*xslt-host-language-version* (or *xslt-host-language-version* ck:*language-version*))
         (args (list* :base-uri base-uri :imported-schemas imported-schemas
                      (and static-p (list :static-parameters static-parameters))))
         ;; the passes walk the stylesheet tree recursively before their
         ;; engine scope: a stack run out is XPDY0130, an ERROR (internal record of 2026-12-15)
         (compiled
           (nav:call-converting-stack-exhaustion
            (lambda ()
              (if (and (eq xeval::*xslt-processor-version* :4.0) (%package-root-p root-node))
                  (apply #'%compile-stylesheet-pass :all root-node args)
                  (let ((compiled (catch 'language-regions-differ
                                    (apply #'%compile-stylesheet-pass nil root-node args))))
                    (if (eq compiled :restamp)
                        (apply #'%compile-stylesheet-pass :all root-node args)
                        compiled)))))))
    (when (and nav:*reading-profile* (xslt-stylesheet-p compiled))
      (setf (xslt-stylesheet-reading-profile compiled) nav:*reading-profile*))
    compiled))

(defun parse-prefix-list (string)
  "Parse a whitespace-separated list of prefix tokens (the value of
   xsl:exclude-result-prefixes or xsl:extension-element-prefixes).
   The pseudo-tokens `#all` and `#default` are passed through and
   interpreted by callers."
  (when string
    (let ((tokens nil)
          (start nil)
          (n (length string)))
      (loop for i from 0 below n
            for c = (char string i)
            do (cond
                 ((member c '(#\Space #\Tab #\Newline #\Return) :test #'char=)
                  (when start
                    (push (subseq string start i) tokens)
                    (setf start nil)))
                 (t (unless start (setf start i)))))
      (when start (push (subseq string start) tokens))
      (nreverse tokens))))

(defun collect-static-namespaces (root-node)
  "Every prefix→URI declaration in the stylesheet document.

   Root declarations first so they win: a prefix redeclared on some
   inner element is the ambiguous case, and the stylesheet element's
   own binding is the one an author means when they write `foo:bar`
   anywhere in it.

   The whole document is walked because a name test does not carry
   the element it was written on — see the STATIC-NAMESPACES slot for
   why over-approximating is the safe direction here."
  (let ((bindings nil))
    ;; Navigator-generic, same reason as ELEMENT-IN-SCOPE-NAMESPACES:
    ;; the STP-typed walk returned NIL for an FXML-parsed stylesheet,
    ;; and an empty union here is not a compile error — it is a
    ;; runtime XPST0081 an arbitrary distance away.
    (labels ((collect (elem)
               (dolist (binding (element-static-namespace-bindings elem))
                 (when (and (car binding) (plusp (length (car binding))))
                   (unless (assoc (car binding) bindings :test #'string=)
                     (setf bindings (append bindings (list binding))))))
               (dolist (child (nav:child-nodes elem))
                 (when (eq (nav:node-type child) :element)
                   (collect child)))))
      (let ((root-elem (if (eq (nav:node-type root-node) :document)
                           (nav:document-element root-node)
                           root-node)))
        (when root-elem (collect root-elem))))
    bindings))

(defun collect-result-namespaces (root-elem)
  "Walk the stylesheet's root element's extra-namespace declarations
   and return the list of (prefix . uri) bindings to propagate to
   literal result elements per spec §11.1. Excluded:

   - the xsl: namespace itself
   - anything in xsl:exclude-result-prefixes (`#all` excludes
     every binding; `#default` excludes the default namespace,
     i.e. prefix \"\")
   - anything in xsl:extension-element-prefixes
   - the prefix used by the stylesheet element itself (`xsl`),
     since map-extra-namespaces never returns it but a defensive
     check costs nothing.

   Limitations of this first cut: only the bindings declared on
   xsl:stylesheet itself are considered. A literal result element
   nested inside a deeper xsl: ancestor (xsl:template, xsl:for-each)
   may have additional in-scope prefixes from those ancestors;
   those aren't picked up here. The common case — operators
   declaring `xmlns:foo` on xsl:stylesheet for use in result-tree
   output — is covered."
  ;; Any backend, through the navigator. Until 2026-08-19 this was
  ;; guarded by `(typep root-elem 'stp:element)` and read STP's
  ;; map-extra-namespaces — so on any other backend it collected
  ;; NOTHING and every result-namespace declaration was silently
  ;; dropped. Latent while STP parsed every stylesheet; not once the
  ;; static pass started answering with a piece document.
  (when (and root-elem (eq (nav:node-type root-elem) :element))
    (let* ((exclude-attr (attr-value root-elem nil "exclude-result-prefixes"))
           (extension-attr (attr-value root-elem nil "extension-element-prefixes"))
           (excluded (parse-prefix-list exclude-attr))
           (extension (parse-prefix-list extension-attr))
           (exclude-all-p (member "#all" excluded :test #'equal))
           (collected nil))
      (loop for (prefix . uri) in (nav:in-scope-namespace-bindings root-elem) do
        (block one
          (let ((p (or prefix "")))
            (unless (or exclude-all-p
                        (equal uri +xsl-namespace+)
                        (member p excluded :test #'equal)
                        (and (zerop (length p))
                             (member "#default" excluded :test #'equal))
                        (member p extension :test #'equal))
              (push (cons p uri) collected)))))
      (nreverse collected))))

(defun stylesheet-base-uri (root-node)
  "Return a pathname for the directory of ROOT-NODE's base URI, or NIL
   if not available. Through the navigator's BASE-URI — every backend
   answers (STP from its slot, scaffold/piece from the origin recorded
   at parse). Until 2026-08-19 this read `stp:base-uri` behind a
   `typep stp:document`, so a stylesheet parsed by anything else had no
   base and xsl:include resolved against the working directory."
  (when (eq (nav:node-type root-node) :document)
    (let ((u (nav:base-uri root-node)))
      ;; "" is what cxml:parse-file leaves behind — present but useless.
      ;; Treated as a value it merges into the working directory, which
      ;; is how a wrong answer looked like a resolved one.
      ;; A file: base is read by MODULE-BASE-DIRECTORY, the one reading:
      ;; until 2026-10-08 this stripped a literal `file://', which left
      ;; file:/p, file://localhost/p and percent escapes unread (afl-lead E3).
      (when (and u (plusp (length u)))
        (module-base-directory u)))))

(defun stylesheet-module-pathname (stylesheet-node)
  "The PATHNAME of the stylesheet module STYLESHEET-NODE was read from —
   the module FILE, not its directory (URI-TO-MODULE-PATHNAME) — or NIL
   when it is not a document node or carries no base URI. The static
   base URI a run binds when its caller names none (XSLT 3.0 §5.3.1:
   \"the base URI of the containing element in the stylesheet\"): THE
   one reading TRANSFORM and %COMPILE-STYLESHEET's recorded MODULE-BASE
   share, so a prepared transform resolves relative URIs where a direct
   one does (2026-10-11)."
  (when (and stylesheet-node (eq (nav:node-type stylesheet-node) :document))
    (let ((u (nav:base-uri stylesheet-node)))
      (and u (plusp (length u)) (uri-to-module-pathname u)))))

(defun %refuse-no-namespace-top-level (child)
  "XSLT 3.0 §3.7.3, one door for both module shapes: a child ELEMENT of
   xsl:stylesheet, xsl:transform or xsl:package whose name has a null
   namespace URI is XTSE0130 — a user-defined data element must be in
   a namespace, and an `<accumulator>' written without its prefix
   (XSLT30TS accumulator-078) is exactly what the rule catches. Until
   2026-09-07 both walks skipped every non-xsl child in silence.
   spec:xslt-30#err-XTSE0130 (implements) “It is a static error if an xsl:stylesheet, xsl:transform, or xsl:package element has a child element whose name has a null namespace URI”"
  (let ((uri (nav:namespace-uri child)))
    (when (or (null uri) (zerop (length uri)))
      (xslt-compile-error
       "XTSE0130 — top-level element ~s has a null namespace URI ~
        (a user-defined data element must be in a namespace)"
       (nav:local-name child)))))

(defun %walk-top-level-children (root-elem state base-uri precedence)
  "The declaration walk both module shapes share (xsl:package, and
   xsl:stylesheet / xsl:transform): every child ELEMENT enters the
   static-error boundary — *STATIC-ERROR-POLICY* :ALL's declaration
   boundary — where a null-namespace name is XTSE0130
   (%REFUSE-NO-NAMESPACE-TOP-LEVEL) and an xsl: element is processed; a
   namespaced user-defined data element (§3.7.3) is ignored. One body
   for the two loops that used to be written twice."
  (dolist (child (nav:child-nodes root-elem))
    (when (eq (nav:node-type child) :element)
      (with-static-error-boundary (child nil)
        (%refuse-no-namespace-top-level child)
        (when (xsl-element-p child)
          ;; A declaration's own `version' sets the effective version
          ;; for its subtree (XSLT 3.0 §3.8), as COMPILE-BODY-ELEMENT
          ;; rebinds it for an instruction. Until 2026-10-06 a global
          ;; xsl:variable version="1.0" was compiled at the module's
          ;; version, and its select lost backwards-compatible behavior
          ;; (XSLT30TS xslt-compat-011: substring() over three
          ;; comments). A deferred body captures this binding.
          (let* ((*compile-effective-version*
                   (or (attr-value child nil "version") *compile-effective-version*))
                 ;; and the XPath language it selects (decision of 2026-12-04)
                 (ck:*language-version* (if (serialization-version-element-p child)
                                            ck:*language-version*
                                            (region-language-version))))
            (process-top-level-decl child state base-uri precedence)))))))

(defun %allocate-import-precedence (precedence)
  "(values CHILD-PRECEDENCE CHILD-FLOOR) for the next xsl:import of a
   module of PRECEDENCE. XSLT 3.0 §3.11.3: a module outranks everything
   it imports, and of two imports the later — with all it imports in
   turn — outranks the earlier: post-order over the import tree. Post-
   order is not known on entry, so each module owns the interval
   (FLOOR, PRECEDENCE) and each import takes the lower half of what is
   left above the previous one; its own imports then live inside its
   half. Exact rationals, so no depth runs out of room.

   Until 2026-10-05 every import was (1- PRECEDENCE): sibling imports
   TIED, and a tie decided by tree order or refused — XTSE0660 for two
   same-named templates in sibling imports (import-2201), the earlier
   import's template rule winning (import-0601/1601)."
  (let* ((cell (or *import-cursor* (list (1- precedence))))
         (floor (car cell))
         (child (+ floor (/ (- precedence floor) 2))))
    (setf (car cell) child)
    (values child floor)))

(defun %item-type-name (name elem)
  "The expanded name (URI . LOCAL) of the item type NAME written on ELEM
   — spec:xslt-40#named-item-types “Named Item Types”: `The name of the item type is the expanded name
   formed by resolving the name attribute. A lexical QName with no prefix
   is treated as being in the default namespace for elements and types',
   the stylesheet's xpath-default-namespace, else no namespace. A
   prefixed or braced name is EQNAME-URI-AND-LOCAL-FOR-TYPE's, the reading
   CANONICAL-AS-TYPE gives every type token (X41b)."
  (let ((name (xsl-trim name)))
    (if (or (find #\: name) (and (> (length name) 1) (string= "Q{" name :end2 2)))
        (multiple-value-bind (uri local) (eqname-uri-and-local-for-type name elem)
          (cons uri local))
        (cons (or (element-in-scope-default-namespace elem) "") name))))

(defun %item-type-component-name (name)
  "The item type NAME, (URI . LOCAL), as the name symbol the component
   tables key on — the visibility table, xsl:expose's tiers, xsl:accept's
   matches, XTSE3050's sources (X41b-4)."
  (cl-xml-vocabularies/eqname:name-symbol (format nil "Q{~a}~a" (car name) (cdr name))))

(defun register-module-item-types (root-elem precedence &optional state)
  "File ROOT-ELEM's top-level xsl:item-type declarations in
   *NAMED-ITEM-TYPES* at PRECEDENCE, before its other declarations are
   compiled, so a reference in the module may come before the
   declaration; an imported module, walked first and lower, is in before
   its importer. spec:xslt-40#named-item-types “Named Item Types”: `If two xsl:item-type declarations in a
   package have the same name, then the one with higher import precedence
   is used. [ERR XTSE4030] It is a static error if a package contains two
   xsl:item-type or xsl:record-type declarations having the same name and
   the same import precedence, unless there is another definition with the
   same name and higher import precedence.' Only where XSLT 4.0 is in
   force (XSL-ELEMENT-IN-FORCE-P). The definition is kept as written and
   expanded at first use (%NAMED-ITEM-TYPE-DEFINITION). X41b, 2026-10-17.

   With STATE, each declaration's visibility is filed as a component's,
   kind \"item-type\" (RECORD-VISIBILITY), so xsl:expose and xsl:accept
   reach it and a homonym accepted from a used package is XTSE3050:
   spec:xslt-40#visibility “Visibility of Components”, `For the purpose of xsl:expose and xsl:accept,
   named types (declared using xsl:item-type and xsl:record-type) are
   treated in the same way as named components', and spec:xslt-40#named-types-in-packages “Named Types in Packages”, `a static
   error occurs if there is a conflict with a type already declared in
   P' (X41b-4)."
  (when (and *named-item-types* (xsl-element-in-force-p "item-type"))
    (dolist (c (nav:child-nodes root-elem))
      (when (and (eq (nav:node-type c) :element) (xsl-element-p c "item-type"))
        (let* ((name (%item-type-name (required-attribute c "name" "xsl:item-type") c))
               (old (gethash name *named-item-types*))
               (entry (list :as (or (attr-value c nil "as") "item()*") :elem c
                            :precedence precedence :state nil :expanded nil :ir nil)))
          (when state
            (record-visibility state "item-type" (%item-type-component-name name) c)
            ;; absent, it is private in any module — spec:xslt-40#named-types-in-packages “Named Types in Packages” `The default
            ;; is private' — not RECORD-VISIBILITY's implicit-package
            ;; default, which is for entry points (and is decided after
            ;; this walk has begun)
            (unless (attr-value c nil "visibility")
              (setf (gethash (cl-xml-vocabularies/eqname:component-key
                              "item-type" (%item-type-component-name name))
                             (compile-state-visibility state))
                    :private)))
          (cond ((or (null old) (> precedence (getf old :precedence)))
                 (setf (gethash name *named-item-types*) entry))
                ((= precedence (getf old :precedence))
                 (xslt-compile-error "XTSE4030 — two xsl:item-type declarations named ~a ~
                                      with the same import precedence (spec:xslt-40#named-item-types “Named Item Types”)"
                                     (cdr name)))))))))

(defun %named-item-type-definition (name)
  "The item type the declared NAME stands for, as a CANONICAL-AS-TYPE
   string with every named type in it expanded — or NIL when NAME is no
   declared item type. Expanded once, at first use, against the
   declaration's own element (its prefixes, its default namespace).
   spec:xslt-40#named-item-types “Named Item Types”: `named item types cannot be recursive, since this
   would make the textual expansion non-terminating' and `[ERR XTSE4035]
   It is a static error for an item type named N to contain in its as
   attribute a reference to N, or to an item type that references N
   directly or indirectly' — a definition met again while it is being
   expanded (X41b)."
  (let ((entry (and *named-item-types* (gethash name *named-item-types*))))
    (when entry
      (case (getf entry :state)
        (:done (getf entry :expanded))
        (:expanding
         (xslt-compile-error "XTSE4035 — the item type ~a refers to itself, directly or ~
                              indirectly (spec:xslt-40#named-item-types “Named Item Types”)" (cdr name)))
        (t (setf (getf entry :state) :expanding)
           (let ((s (canonical-as-type (getf entry :as) (getf entry :elem))))
             (setf (getf entry :expanded) s
                   (getf entry :state) :done)
             s))))))

(defun %package-item-types ()
  "Every named item type of the package just compiled, for
   XSLT-STYLESHEET-ITEM-TYPES: ((URI . LOCAL) . EXPANDED), each expanded
   HERE against this package's declarations, so a private type a public
   one is defined by travels inside its expansion (type-alias-018's
   cx:currency, defined as the private cx:decimal) — spec:xslt-40#named-types-in-packages “Named Types in Packages”, `the
   intepretation of any type name is always defined entirely by the
   package in which the type is declared'. Which of them a using package
   sees is the boundary's question, asked once, of the VISIBILITY table
   (PROCESS-USE-PACKAGE's VISIBLE-P): `If a type is private, the type name
   can be used anywhere (as an ItemType) within the containing package,
   but it cannot be referenced from outside the package'. X41b-4,
   2026-10-17."
  (when *named-item-types*
    (mapcar (lambda (name) (cons name (%named-item-type-definition name)))
            (loop for name being the hash-keys of *named-item-types* collect name))))

(defun simplified-module-version (root)
  "The version of the simplified stylesheet module whose outermost element
   is ROOT, as a string, or NIL when ROOT is no simplified module's
   outermost element. THE ONE OWNER of that judgment: the module walk, the
   module's language version (STYLESHEET-LANGUAGE-VERSION) and its
   expand-text default (EFFECTIVE-EXPAND-TEXT-P) ask it.
   XSLT 3.0 §3.8: a literal result element with an xsl:version attribute.
   spec:xslt-40#simplified-stylesheet “Simplified Stylesheet Modules” widens it twice: `The
   outermost element of a simplified stylesheet need no longer be a
   literal result element, it can now be any instruction', and `The
   xsl:version attribute defaults to the version of the XSLT processor,
   that is, 4.0 for an XSLT 4.0 processor' — its expansion reads `(if
   (self::xsl:*) then @version else @xsl:version) otherwise '4.0''. So an
   absent version is 4.0 only where the processor is (XEVAL::*XSLT-
   PROCESSOR-VERSION* :4.0, the host's opt-in, David 2026-10-17), and an
   instruction is the outermost element only at a 4.0 version; below,
   XTSE0150 stands. xsl:stylesheet, xsl:transform and xsl:package are
   standard modules, never simplified.
   The default is the PRINCIPAL module's: an included or imported
   document with no version is no stylesheet module (XTSE0150), as the
   4.0 corpus's error-0150b, -0150c and -0150e expect of an xsl:include
   or xsl:import of a test catalogue (measured, day7 item 06)."
  (unless (or (xsl-element-p root "stylesheet") (xsl-element-p root "transform")
              (xsl-element-p root "package"))
    (let* ((xsl-p (xsl-element-p root))
           (declared (if xsl-p
                         (attr-value root nil "version")
                         (attr-value root +xsl-namespace+ "version")))
           (version (or declared
                        (and (eq xeval::*xslt-processor-version* :4.0)
                             (or (null *principal-module-document*)
                                 (eq *principal-module-document* (nav:root root)))
                             "4.0"))))
      (and version
           (or (not xsl-p) (xslt-40-compile-p version))
           version))))

(defun walk-stylesheet-module (root-node state base-uri precedence)
  "Walk one stylesheet module's top-level declarations, pushing each
   into STATE with IMPORT-PRECEDENCE. xsl:include recurses at the
   same precedence; xsl:import at (1- PRECEDENCE). Visited-paths on
   STATE breaks cycles.

   Two entry shapes per XSLT 2.0:
   - Standard: root is xsl:stylesheet (or xsl:transform).
   - Simplified (§3.7): root is any literal result element carrying
     `xsl:version` — the whole document is the body of a single
     template matching `/`. We synthesise that template here and
     otherwise skip the top-level declaration walk.

   :internal — the `stylesheet root element missing' refusal is an
   invariant of this implementation (callers hand over a document or
   an element; a document with no element never parses), not an XSLT
   rule, so it carries no W3C code on purpose."
  (let ((root-elem (if (eq (nav:node-type root-node) :document)
                       (nav:document-element root-node)
                       root-node)))
    (unless (and root-elem (eq (nav:node-type root-elem) :element))
      (xslt-compile-error "stylesheet root element missing"))
    ;; Each module's own version governs its declarations — include
    ;; and import do NOT inherit the includer's version (XSLT 2.0 §3.8). An
    ;; absent attribute inherits the enclosing binding (covers
    ;; fragments compiled outside a module context).
    (let* ((*compile-effective-version*
             (or (attr-value root-elem nil "version")
                 (attr-value root-elem +xsl-namespace+ "version")
                 (simplified-module-version root-elem)
                 *compile-effective-version*))
           ;; …and so its XPath language: an included or imported module
           ;; of another version is compiled in its own (decision of 2026-12-04)
           (ck:*language-version* (region-language-version))
           ;; The FIRST module walked is the principal; an include or
           ;; import walked inside it keeps that binding.
           (*principal-module-document* (or *principal-module-document* (nav:root root-node))))
      ;; §4.4.1 is read per MODULE (principal, imported, included).
      (record-input-type-annotations root-elem state)
      ;; spec:xslt-40#named-item-types “Named Item Types”: the module's named item types before anything
      ;; that may name one (X41b)
      (register-module-item-types root-elem precedence state)
      ;; So are the module's namespace declarations — see
      ;; *MODULE-NAMESPACE-BINDINGS*.
      (when *module-namespace-bindings*
        (dolist (binding (collect-static-namespaces root-node))
          (push binding (cdr *module-namespace-bindings*))))
      (cond
      ((xsl-element-p root-elem "package")
       ;; §3.5: a package is a stylesheet module with an IDENTITY —
       ;; the declarations walk identically, and what differs is that
       ;; other packages may name this one and take components from
       ;; it. Recorded before the walk so a component's visibility
       ;; can be filed against it.
       (let ((declared (attr-value root-elem nil "package-version")))
         ;; §3.5.1: a DECLARED version must be well-formed. An absent
         ;; one is the "1.0" default rather than user input, so it is
         ;; not put through the grammar.
         (when (and declared (not (valid-package-version-p declared)))
           (xslt-compile-error
            "XTSE0020 — ~s is not a valid package-version" declared))
         (setf (compile-state-package-name state)
               (attr-value root-elem nil "name")
               (compile-state-package-version state)
               (or declared "1.0")
               (compile-state-explicit-package-p state) t))
       (%walk-top-level-children root-elem state base-uri precedence))
      ((and (equal (nav:namespace-uri root-elem) +xsl-namespace+)
            (or (equal (nav:local-name root-elem) "stylesheet")
                (equal (nav:local-name root-elem) "transform")))
        ;; Standard form — walk declarations.
        (%walk-top-level-children root-elem state base-uri precedence))
      ((simplified-module-version root-elem)
        ;; Simplified stylesheet — synthesise `<xsl:template match="/">`
        ;; whose body is a single :literal-result-element for root-elem;
        ;; at 4.0 `match="."' and the outermost element may be an
        ;; instruction (spec:xslt-40#simplified-stylesheet “Simplified Stylesheet Modules”, SIMPLIFIED-MODULE-VERSION).
        (let* ((body-ir (list (register-instruction-location
                                 (if (xsl-element-p root-elem)
                                     (compile-body-element root-elem)
                                     (compile-literal-result-element root-elem))
                                 root-elem)))
               (pattern (compile-pattern (if (xslt-40-compile-p) "." "/")))
               (tmpl (make-xslt-template
                       :pattern pattern
                       :body body-ir
                       :priority (pattern-priority-value pattern)
                       :mode :default
                       :import-precedence precedence
                       :document-order
                         (incf (compile-state-doc-order-counter state)))))
          (push tmpl (compile-state-templates state))))
      (t
        (xslt-compile-error
          "XTSE0150 — stylesheet root must be {xsl}stylesheet or {xsl}transform ~
           (or a literal result element with xsl:version), got ~S ~S"
          (nav:namespace-uri root-elem)
          (nav:local-name root-elem)))))))

(defun file-user-function (table fn &optional arity)
  "File FN in TABLE under BOTH spellings every lookup uses: its
   name/arity key (§10.3 — name and arity together identify a
   function) and its bare name (the entry-point and legacy lookups).
   The ONE door for PROCESS-TOP-LEVEL-DECL and APPLY-OVERRIDES.

   The override branch used to file the bare name only. PROCESS-USE-
   PACKAGE's merge loop walks the used package's ARITY keys and copies
   each function the using package has no entry for — so it found the
   arity slot empty and copied the ORIGINAL in beside the override,
   and every call resolved by arity reached the overridden function:
   override-f-001 answered xxxxx where the override says *xxxxx*
   (override-f-001…018, 2026-09-05).

   ARITY names ONE arity of FN's range, as %FILE-DECLARED-FUNCTION files
   each arity it wins; absent, FN is filed under every arity of its range
   (XSLT-FUNCTION-ARITY-RANGE) — one, the parameter count, for a function
   without XSLT 4.0 optional parameters. spec:xslt-40#xsl-function-name “Function Name and Arity” Function
   Name and Arity: \"The arity range constrains the number of arguments that
   may appear in a call to this function\"; a call, a named reference and
   function-lookup all resolve through the name/arity key (2026-10-13,
   P1)."
  (multiple-value-bind (lo hi) (xslt-function-arity-range fn)
    (loop for k from (or arity lo) to (or arity hi)
          do (setf (gethash (cl-xml-vocabularies/eqname:function-key
                              (xslt-function-name fn) k)
                            table)
                   fn)))
  (setf (gethash (xslt-function-name fn) table) fn)
  fn)

(defun %file-declared-function (state fn precedence)
  "File the xsl:function FN, declared at import PRECEDENCE, in STATE's
   function table — one name/arity key at a time over its arity range
   (XSLT-FUNCTION-ARITY-RANGE). Moved out of PROCESS-TOP-LEVEL-DECL
   2026-10-13 (P1), when the one key became a range.

   §10.3: name AND ARITY identify a function, and the suite's own
   xml-to-json package declares j:xml-to-json at arities 1 and 2. Keyed
   by name alone the second declaration replaced the first, so calling
   the 1-arity form ran the 2-arity body with $options unbound. Both keys
   are filed: the bare name keeps the entry-point and legacy lookups
   working, name/arity is what a CALL resolves through. Same rule as
   named templates, now actually applied. Until 2026-08-22 this was pure
   last-wins — the `existing` read was declared ignored, so an
   xsl:import'ed function walked AFTER the principal's own declaration
   silently replaced it. Now: higher precedence wins, lower is ignored,
   EQUAL is ledgered for XTSE0770 unless something higher supersedes it
   by the end of the walk (CHECK-DUPLICATE-COMPONENTS). The filed entry's
   precedence lives in *FUNCTION-PRECEDENCES* — XSLT-FUNCTION has no slot
   for it. An entry with no recorded precedence (an xsl:use-package
   merge) is always replaced: this package wins a collision.

   Per arity, which is what the XSLT 4.0 rules over RANGES come to: XSLT
   4.0 spec:xslt-40#function-overriding-within-package “Overriding Functions within a Package”: \"[ERR XTSE0770]
   It is a static error for a package to contain an xsl:function
   declaration F and an xsl:function declaration G such that F and G have
   the same expanded QName and the same import precedence, if the arity
   ranges of F and G overlap in whole or in part, unless F and G are both
   eclipsed by another xsl:function declaration\" — an overlap is a
   shared arity, ledgered there; and a G of higher precedence wins every
   arity it covers, so an eclipsed F (\"the arity range of G includes the
   totality of the arity range of F\") is reached at none."
  (multiple-value-bind (lo hi) (xslt-function-arity-range fn)
    (let ((table (compile-state-user-functions state)))
      (loop for arity from lo to hi
            do (let* ((key (cl-xml-vocabularies/eqname:function-key
                             (xslt-function-name fn) arity))
                      (existing-precedence
                        (and (gethash key table)
                             *function-precedences*
                             (gethash key *function-precedences*))))
                 (cond ((or (null existing-precedence)
                            (> precedence existing-precedence))
                        ;; Both spellings — the bare name follows whichever
                        ;; declaration most recently WON a name/arity key.
                        (file-user-function table fn arity)
                        (when *function-precedences*
                          (setf (gethash key *function-precedences*) precedence)))
                       ((= precedence existing-precedence)
                        (ledger-component-conflict "function" key precedence))))))))

(defun %file-accumulator (accumulator state precedence)
  "File one compiled xsl:accumulator under its identity symbol at
   PRECEDENCE. §18.2.8: the highest import precedence wins; an
   EQUAL-precedence second declaration of one EXPANDED name is ledgered
   for XTSE3350 unless something higher supersedes it by the end of the
   walk (CHECK-DUPLICATE-COMPONENTS) — the function/template shape.
   Until 2026-09-07 this was silent last-wins, so `f:one` and `f2:one`
   under one URI (XSLT30TS accumulator-022) merged. A walk with no
   ledger bound (outside %COMPILE-STYLESHEET) stays last-wins."
  (let* ((key (xslt-accumulator-name accumulator))
         (table (compile-state-accumulators state))
         (existing-precedence
           (and (gethash key table)
                *accumulator-precedences*
                (gethash key *accumulator-precedences*))))
    (cond ((or (null existing-precedence)
               (> precedence existing-precedence))
           (setf (gethash key table) accumulator)
           (when *accumulator-precedences*
             (setf (gethash key *accumulator-precedences*) precedence)))
          ((= precedence existing-precedence)
           (ledger-component-conflict "accumulator" key precedence)))))

(defun record-stylesheet-param-component (state elem)
  "A non-static global xsl:param ELEM as a PUBLIC variable component
   (XSLT 3.0 §3.5.2): filed in STATE's components, as a :LOCAL source,
   and public in its visibility table whatever the package's default,
   since xsl:param takes no visibility attribute (override-v-010/015).
   No xsl:accept matches one (ACCEPTED-VISIBILITIES), and no xsl:expose
   (COMPILE-STATE-PARAM-COMPONENTS; XSLT 3.0 §3.5.3.1 Visibility of
   Components: `No xsl:expose element ever matches an xsl:param component')."
  (let ((raw (attr-value elem nil "name")))
    (when (and raw (not (xsl-yes-p (attr-value elem nil "static"))))
      (let* ((vname (resolve-variable-name raw elem))
             (key (cl-xml-vocabularies/eqname:component-key "variable" vname)))
        (pushnew (list "variable" vname nil) (compile-state-components state) :test #'equal)
        (record-component-source state "variable" vname :local)
        (setf (gethash key (compile-state-param-components state)) t)
        (setf (gethash key (compile-state-visibility state))
              :public)))))

(defun process-top-level-decl (child state base-uri precedence)
  ;; NAME is kept for the not-implemented message; the dispatch below
  ;; is on NAME-SYM, the element's identity (see XSL-ELT).
  ;;
  ;; Callers gate on the XSL namespace before reaching here, so
  ;; matching on identity rather than on the local name alone is
  ;; behaviour-identical — and stricter if a caller ever stops
  ;; gating, because a `<template>` in another namespace is a
  ;; different symbol and matches nothing.
  (let* ((name (nav:local-name child))
         (name-sym (nav:name child)))
    ;; Gate: the local-name must be a recognized XSLT element (in the
    ;; xsl vocabulary). Callers only pass xsl:-namespaced children.
    ;; Unknown xsl: top-level elements raise NOT-IMPLEMENTED (not a hard
    ;; compile error): an unrecognized top-level declaration is almost
    ;; always an XSLT 3.0 feature we don't implement yet (xsl:use-package,
    ;; xsl:accumulator, xsl:import-schema, …), which the test harness and
    ;; forwards-compatible processing both treat as "skip / unsupported"
    ;; rather than "malformed". Matching the instruction-side gate's
    ;; condition keeps both dispatch sites classifying unknowns the same
    ;; way (verified regression-free against the XSLT30 suite).
    (unless (xsl-element-dispatchable-p name)
      ;; XSLT 3.0 §3.9 forwards-compatible processing: under a declared
      ;; version GREATER than this processor's, an unknown top-level
      ;; declaration is IGNORED — the stylesheet was written for a
      ;; later XSLT and asked to be tolerated. Only when the version is
      ;; ours or older is an unknown element a genuine "not implemented".
      ;;
      ;; ▶ forwards-008 (`version="4.0"` + `xsl:new-declaration`) used to
      ;; PASS by accident: the scaffold reader had interned
      ;; `new-declaration` into the xsl vocabulary package from an
      ;; earlier stylesheet, the presence test called it recognised,
      ;; and this cond's lack of a T branch ignored it. Fixing the
      ;; presence test (XSL-ELEMENT-SYMBOL now requires an EXPORTED
      ;; symbol) took the accident away and exposed that the spec
      ;; behaviour had never been implemented on purpose. Now it is.
      (return-from process-top-level-decl
        (compile-unknown-xsl-element child name :top-level t)))
    (cond
      ((eq name-sym (xsl-elt "include"))
       (process-include-import child state base-uri precedence :include))
      ((eq name-sym (xsl-elt "import"))
       (multiple-value-bind (child-precedence floor) (%allocate-import-precedence precedence)
         (let ((*import-cursor* (list floor)))
           (process-include-import child state base-uri child-precedence :import))))
      ((eq name-sym (xsl-elt "template"))
       ;; The HEADER now; the body is scheduled below, for the template
       ;; and every union/mode copy of it (slice 3 stage A).
       (multiple-value-bind (tmpl explicit-priority-p modes finish)
           (compile-template-header child
                                    (incf (compile-state-doc-order-counter state)))
         ;; TMPL's own .NAME, not a fresh (attr-value child nil "name")
         ;; read — COMPILE-TEMPLATE already resolved it to expanded
         ;; form, and re-reading the lexical attribute here would file
         ;; visibility under a DIFFERENT key than every lookup this
         ;; table feeds (XTDE0040/XTDE3052 in exec-call-template,
         ;; check-override-target) resolves to.
         (record-visibility state "template"
                            (or (xslt-template-name tmpl) "#match") child)
         (setf (xslt-template-import-precedence tmpl) precedence)
         ;; Name-table registration below still keys off the ORIGINAL
         ;; (possibly-union) TMPL — xsl:call-template never reads
         ;; .PATTERN, so it doesn't need the split; only the dispatch
         ;; table (which matches BY pattern) does.
         (let ((rules (when (xslt-template-pattern tmpl)
                        (assign-branch-document-order
                          (expand-template-modes
                            (expand-union-template tmpl explicit-priority-p)
                            modes)
                          state))))
           (dolist (rule rules)
             (push rule (compile-state-templates state)))
           (schedule-deferred-body finish (cons tmpl rules) child))
         (let ((tname (xslt-template-name tmpl)))
           (when tname
             ;; Name table: keep the HIGHEST-precedence entry only —
             ;; importing templates override imported ones (§6.5).
             ;; An EQUAL-precedence duplicate is neither kept nor
             ;; dropped but LEDGERED: XTSE0660 unless a higher
             ;; precedence declaration supersedes both by the end of
             ;; the walk — see *COMPONENT-CONFLICTS*. Before
             ;; 2026-08-22 this was `>=`, i.e. silent last-wins: an
             ;; xsl:include'd module's `t` overwrote the principal's
             ;; own `t` with no error (gap-51 pin work found it).
             (let ((existing (gethash tname (compile-state-named state))))
               (cond ((or (null existing)
                          (> precedence
                             (xslt-template-import-precedence existing)))
                      (setf (gethash tname (compile-state-named state)) tmpl))
                     ((= precedence
                         (xslt-template-import-precedence existing))
                      (ledger-component-conflict "template" tname
                                                 precedence))))))))
      ((eq name-sym (xsl-elt "global-context-item"))
       (compile-global-context-item-decl child state))
      ((eq name-sym (xsl-elt "variable"))
       ;; RESOLVED — must agree with COMPILE-GLOBAL-DECL's own
       ;; resolution of the same attribute two lines down (safe to
       ;; resolve twice: RESOLVE-COMPONENT-NAME is idempotent). A
       ;; missing `name` here is left to COMPILE-GLOBAL-DECL's own
       ;; XTSE0010 on the next line — this call runs first only
       ;; because filing the visibility default has to precede
       ;; nothing in particular, not because it should out-race that
       ;; check with its own crash on a NIL name.
       (let ((raw (attr-value child nil "name")))
         ;; RESOLVE-VARIABLE-NAME, as COMPILE-GLOBAL-DECL does: the
         ;; RAW spelling for an unprefixed name, because the global
         ;; this records visibility for is looked up from XPath by
         ;; that spelling. Rung 3 phase 3 moved COMPILE-GLOBAL-DECL
         ;; and not this line; accept-003's `$v1` then came up
         ;; XPST0008 across a package boundary — the visibility key
         ;; said `Q{}v1`, the binding said `v1`, and the using package
         ;; copied nothing (review, 2026-08-22).
         (record-visibility state "variable"
                            (if raw (resolve-variable-name raw child) raw)
                            child))
       (note-global-declaration child :variable precedence)
       (push (note-global-precedence (declare-global child :variable) precedence)
             (compile-state-globals state)))
      ((eq name-sym (xsl-elt "param"))
       ;; A non-static stylesheet parameter is a PUBLIC variable
       ;; component (XSLT 3.0 §3.5.2): it can be overridden
       ;; (override-v-010/015) and it crosses into a using package, so
       ;; it has a visibility-table entry like xsl:variable's — filed
       ;; public whatever the package's default, since xsl:param takes
       ;; no visibility attribute. No xsl:accept ever matches one
       ;; (§3.5.3.2; ACCEPTED-VISIBILITIES skips them).
       (record-stylesheet-param-component state child)
       (note-global-declaration child :param precedence)
       (push (note-global-precedence (declare-global child :param) precedence)
             (compile-state-globals state)))
      ;; Each rule carries its module's import PRECEDENCE: §4.4.2 ignores
      ;; a match of lower precedence before priority is consulted
      ;; (SaxonJ-HE 13.0: an imported preserve-space * loses to the main
      ;; module's strip-space *, and an imported strip-space `a' to a
      ;; main preserve-space *; 2026-09-19).
      ((eq name-sym (xsl-elt "strip-space"))
       (dolist (r (parse-space-rules child :strip))
         (push (append r (list precedence)) (compile-state-strip-rules state))))
      ((eq name-sym (xsl-elt "preserve-space"))
       (dolist (r (parse-space-rules child :preserve))
         (push (append r (list precedence)) (compile-state-strip-rules state))))
      ((eq name-sym (xsl-elt "key"))
       ;; the HEADER now, the rest queued (slice 3 stage C)
       (push (multiple-value-bind (key finish) (compile-key-declaration-header child)
               (schedule-deferred-body finish (list key) child)
               key)
             (compile-state-key-decls state)))
      ((eq name-sym (xsl-elt "function"))
       ;; the HEADER now, the body queued (slice 3 stage B)
       (let ((fn (multiple-value-bind (fn finish) (compile-xsl-function-header child)
                   (schedule-deferred-body finish (list fn) child)
                   fn)))
         (record-visibility state "function" (xslt-function-name fn) child
                            (length (xslt-function-params fn)))
         (%file-declared-function state fn precedence)))
      ((eq name-sym (xsl-elt "output"))
       ;; xsl:output merges with earlier declarations (XSLT 2.0 §20); for v1
       ;; we take last-wins with a small override-only merge so
       ;; chained stylesheets don't clobber each other's methods.
       ;; XSLT 3.0 §26: "an output definition is the merger of all
       ;; xsl:output declarations with the same name" — a NAMED
       ;; declaration merges into its own definition, the unnamed
       ;; ones into the unnamed definition; the two never mix. Until
       ;; 2026-09-16 every declaration merged into the unnamed one
       ;; (XSLT30TS result-document-0238/0286: a named text format
       ;; made the principal result text).
       (let ((name-s (attr-value child nil "name")))
         (note-output-declaration child name-s precedence)
         (if name-s
             (let ((key (resolve-component-name name-s child))
                   (table (compile-state-named-output-specs state)))
               (setf (gethash key table)
                     (merge-output-spec (gethash key table)
                                        (compile-output-spec child))))
             (setf (compile-state-output-spec state)
                   (merge-output-spec (compile-state-output-spec state)
                                      (compile-output-spec child))))))
      ((eq name-sym (xsl-elt "character-map"))
       (register-character-map state (compile-character-map child) precedence))
      ((eq name-sym (xsl-elt "attribute-set"))
       ;; RESOLVED — must agree with COMPILE-ATTRIBUTE-SET's own
       ;; resolution of the same attribute two lines down, same reason
       ;; as "variable" above: a fresh unresolved read here would file
       ;; visibility under a different key than XSLT-ATTRIBUTE-SET-NAME.
       (let ((raw (attr-value child nil "name")))
         (record-visibility state "attribute-set"
                            (if raw (resolve-component-name raw child) raw)
                            child))
       ;; the HEADER now, the attributes queued (slice 3 stage C)
       (let ((aset (multiple-value-bind (aset finish) (compile-attribute-set-header child)
                     (schedule-deferred-body finish (list aset) child)
                     aset)))
         ;; Declarations sharing a name MERGE (§10.2) — collected here
         ;; with their precedence, ordered and installed by
         ;; FINALIZE-ATTRIBUTE-SETS after the walk. Until 2026-08-22
         ;; this was last-wins replacement, documented as "a
         ;; simplification ... full merging is a future refinement".
         ;; The table's value is a LIST of declarations in merge
         ;; order; the fallback (no ledger bound — a walk outside
         ;; COMPILE-STYLESHEET) keeps that shape with the old
         ;; last-wins meaning.
         (if *attribute-set-decls*
             (push (cons precedence aset)
                   (gethash (xslt-attribute-set-name aset)
                            *attribute-set-decls*))
             (setf (gethash (xslt-attribute-set-name aset)
                            (compile-state-attribute-sets state))
                   (list aset)))))
      ((eq name-sym (xsl-elt "namespace-alias"))
       (process-namespace-alias child state precedence))
      ((eq name-sym (xsl-elt "decimal-format"))
       (process-decimal-format child state precedence))
      ((eq name-sym (xsl-elt "mode"))
       (process-mode child state precedence)
       (process-enclosing-mode child state base-uri precedence))
      ((eq name-sym (xsl-elt "import-schema"))
       (process-import-schema child state base-uri))
      ((eq name-sym (xsl-elt "expose"))
       (process-expose child state))
      ((eq name-sym (xsl-elt "use-package"))
       (process-use-package child state precedence))
      ((eq name-sym (xsl-elt "accumulator"))
       ;; the HEADER now, the rules queued (slice 3 stage C)
       (%file-accumulator (multiple-value-bind (accumulator finish)
                              (compile-accumulator-header child)
                            (schedule-deferred-body finish (list accumulator) child)
                            accumulator)
                          state precedence)))))

(defun %param-static-types (params)
  "The variable types a template's or function's body is judged under:
   one (NAME . AS-TYPE) per leading xsl:param that declares an as=
   (a param without one contributes nothing — its value is anything).
   PARAMS are SPLIT-LEADING-PARAMS's (:template-param name source
   required as-type tunnel-p) entries, NAME the resolved symbol.

   Sound by §10.1.1 / §10.3: a supplied value is converted to the
   param's as= type before the body runs, and one that cannot be
   converted never reaches the body (XTTE0590), so inside the body `$p'
   has exactly its declared type — as §18.2.1 gives an accumulator
   rule's `$value'. A prefixed param (`x:q') is keyed by the symbol in
   the URI's package; the analysis resolves a `$x:q' reference against
   the expression's own namespace stamp to find it."
  (loop for p in params
        for name = (second p)
        for as-type = (fifth p)
        when (and name as-type)
          collect (cons name as-type)))

(defun %check-static-as-type (ir as-type code what &key variable-types context-item-type)
  "THE ONE COMPILE-TIME as= DOOR. XSLT 3.0 §2.9: \"It is implementation-
   defined whether type errors are signaled statically\" — bounded by the
   sentence after it, for a case that cannot be decided statically: \"an
   implementation may produce a warning in such cases, but it must not
   treat it as an error\". So a select= (or single xsl:sequence body) IR
   is refused HERE, at compile time, exactly when EVERY value it can
   produce fails conversion to AS-TYPE (XEVAL:STATIC-TYPE-NECESSARILY-
   FAILS-P — the XPath 3.1 §4.1 MAY clause, no feature claimed), and
   otherwise left to its dynamic door, which raises the same CODE later
   for the values that do fail.

   CODE is the door's own — XSLT 2.0 §2.9's note: the SE/DE/TE letters \"carry no
   normative implications about the way the error is handled. Many
   errors … can be reported either dynamically or statically\" — so the
   static refusal carries the code the dynamic one would
   (*AS-CONVERSION-CODE*'s table, instructions.lisp): XTTE0570
   xsl:variable, XTTE0590 a supplied or with-param value and any
   param's default (a template param's was XTTE0600 until decision
   2392), XTTE0780 an
   xsl:function result, XTTE0505 an xsl:template result, XPTY0004 an
   xsl:accumulator (§18.2.1 names none). The REC's own sentence for the
   param door: \"specifying <xsl:param name=\\\"p\\\" as=\\\"xs:date\\\"
   select=\\\"2\\\"/> is an error, but if the default value of the
   parameter is never used, then the processor has discretion whether
   or not to report the error\".

   The static context the door hands the analysis: VARIABLE-TYPES, the
   variables it knows the type of (an accumulator rule's $value; a
   template's or function's params, %PARAM-STATIC-TYPES);
   CONTEXT-ITEM-TYPE, the declared item type of `.' (a template's
   xsl:context-item as=, the stylesheet's xsl:global-context-item as=),
   NIL meaning item(); and fn as the default function namespace (§5.2).
   In a backwards-compatible scope (version < 2.0) nothing is decided:
   XSLT 2.0 §3.8's conversions differ from the function conversion rules this
   judgment models. First built for the accumulator door (XSLT30TS
   accumulator-038, whose expected XPTY0004 is reachable only
   statically: its initial template is private), generalised to the
   variable, param, with-param, function and template doors on
   2026-09-10."
  (when (and ir as-type (not (bc-compile-p)))
    (let ((xeval:*static-variable-types* variable-types)
          (xeval:*static-context-item-type* context-item-type)
          (xeval:*static-default-function-prefix* "fn"))
      ;; the declaration's one parse, its plan's (internal record of 2026-12-16): the door does
      ;; not parse the type again
      (multiple-value-bind (fails-p inferred)
          (xeval:static-type-necessarily-fails-p
           ir as-type (ignore-errors (as-plan-sequence-type (as-plan-for as-type))))
        (when fails-p
          (xslt-compile-error
           "~a — ~a has static type ~a, no value of which can be ~
            converted to as=\"~a\" (XSLT 3.0 §2.9: a type error ~
            signalled statically)"
           code what (xeval:describe-sequence-type inferred) as-type))))))

(defun %judge-globals-under-context-item (state gci-type)
  "Re-run the compile-time as= door over every global with a select=
   (:global kind name (:xpath ir) as-type) under the stylesheet's
   xsl:global-context-item as= type — GCI-TYPE, the item-type IR
   FINALIZE-GLOBAL-CONTEXT-ITEM resolved.

   Why a second pass: the declaration may appear AFTER the globals that
   read `.', and each global was judged as it was compiled with `.' =
   item() (nothing decided about it). The declaration is resolved only
   once every module is walked, so this is the earliest point the
   globals' context item type is known. Sound: an initial context item
   that does not match the declared type is refused at transform start
   (XTTE0590, §9.5), so a global's `.' HAS that type whenever it is
   evaluated at all. Nothing runs when no type is declared."
  (when gci-type
    (dolist (g (compile-state-globals state))
      ;; A global merged from a USED package carries a sixth element,
      ;; its HOME stylesheet (PROCESS-USE-PACKAGE) — an exact five-element
      ;; lambda list here broke every principal that both declared a
      ;; global context item and used a library (found by gap135's
      ;; principal cells, 2026-09-10; no suite case has both).
      (destructuring-bind (tag kind name source as-type &optional home abstract as-plan) g
        (declare (ignore home abstract as-plan))
        (when (and (eq tag :global) as-type
                   (consp source) (eq (first source) :xpath))
          (%check-static-as-type
           (second source) as-type
           (ecase kind (:variable "XTTE0570") (:param "XTTE0590"))
           (format nil "global xsl:~a ~a (under xsl:global-context-item)"
                   (ecase kind (:variable "variable") (:param "param"))
                   (cl-xml-vocabularies/eqname:name-string name))
           :context-item-type gci-type))))))

(defun compile-accumulator (elem)
  "xsl:accumulator (§18.2), whole: COMPILE-ACCUMULATOR-HEADER, then its
   initial value and rules at once. The name is resolved against the
   DECLARATION's in-scope namespaces to its identity symbol, which is
   also what fn:accumulator-before/after resolve their argument to —
   two spellings of one expanded name are one object. Rules compile
   to the same (pattern phase source) shape variables use: a rule IS
   a variable binding whose scope is the walk."
  (multiple-value-bind (accumulator finish) (compile-accumulator-header elem)
    (funcall finish (list accumulator))
    accumulator))

(defun compile-accumulator-header (elem)
  "The DECLARATION of an xsl:accumulator — its name (resolved to its
   identity symbol), initial-value's presence, as=, streamable — with its
   rules and initial value returned as a closure: (values ACCUMULATOR
   FINISH). (funcall FINISH TARGETS) compiles them once and installs them
   in each of TARGETS. narrative/static-analysis-layer-2026-10, slice 3
   stage C."
  (let* ((*compile-element* (if (eq (nav:node-type elem) :element)
                                elem *compile-element*))
         (compile-element *compile-element*)
         (name (required-attribute elem "name" "xsl:accumulator"))
         (initial (required-attribute elem "initial-value" "xsl:accumulator"))
         (as-type (canonical-as-type (attr-value elem nil "as") elem))
         (accumulator (make-xslt-accumulator
                       :name (resolve-accumulator-name name elem)
                       ;; the declaration's as= PLAN (internal record of 2026-12-16): its two
                       ;; readers, the stepper's door and the streamability
                       ;; check (SA-SEQ-TYPE), take a plan, and the door
                       ;; then looks nothing up
                       :as-type (declaration-as-plan as-type)
                       ;; XSLT 3.0 §18.2.9 — declared-streamable
                       :streamable (xsl-boolean-attr (attr-value elem nil "streamable") nil))))
    (values
      accumulator
      (lambda (targets)
        (let ((*compile-element* compile-element)
              (rules '()))
          (dolist (child (nav:child-nodes elem))
            (when (xsl-element-p child "accumulator-rule")
              (element-let* (child)   ; its own static context (WITH-ELEMENT-STATIC-CONTEXT)
                    ((match (required-attribute child "match" "xsl:accumulator-rule"))
                     (phase-s (attr-value child nil "phase"))
                     (phase (cond ((or (null phase-s) (equal phase-s "start")) :start)
                                  ((equal phase-s "end") :end)
                                  (t (xslt-compile-error
                                      "XTSE0020 — phase must be start or end, got ~s"
                                      phase-s))))
                     ;; spec:xslt-40#capturing-accumulators “Capturing Accumulators” capture="yes": a phase="end" rule
                     ;; evaluated with a snapshot of the matched element.
                     ;; `[ERR XTSE3355] It is a static error for a an
                     ;; xsl:accumulator-rule element to specify capture="yes"
                     ;; unless it also specifies phase="end".' (X47c)
                     (capture (and (xslt-40-compile-p)
                                   (xsl-boolean-attr (attr-value child nil "capture") nil)))
                     (select (progn
                               (when (and capture (not (eq phase :end)))
                                 (xslt-compile-error
                                  "XTSE3355 — xsl:accumulator-rule: capture=\"yes\" requires phase=\"end\""))
                               (attr-value child nil "select")))
                     (body (compile-sequence-constructor child))
                     (source (cond
                               ((and select body)
                                ;; XTSE0010, not XTSE3120 (spec-prose audit
                                ;; 2026-08-21). XTSE3120 is xsl:break /
                                ;; xsl:next-iteration outside tail position in an
                                ;; xsl:iterate body — every catalog test that
                                ;; expects it (error-3120a, iterate-007/009/010/
                                ;; 011) asserts exactly that, and none concerns
                                ;; accumulators. The REC states the constraint
                                ;; violated here — "the select attribute and the
                                ;; contained sequence constructor of the
                                ;; xsl:accumulator-rule element are mutually
                                ;; exclusive" — without assigning a code, unlike
                                ;; the per-element codes its siblings get
                                ;; (XTSE0620 variable-binding, XTSE1015 xsl:sort,
                                ;; XTSE3200 xsl:merge-key). XTSE0010's third
                                ;; clause is the catch-all that covers it: "the
                                ;; content of the element does not correspond to
                                ;; the content that is allowed for the element" —
                                ;; and it is what the catalog itself uses for the
                                ;; neighbouring accumulator content-model errors
                                ;; (accumulator-024 no rules, -025 missing
                                ;; initial-value).
                                (xslt-compile-error
                                 "XTSE0010 — xsl:accumulator-rule cannot have both ~
                                  select and content"))
                               (select
                                (let ((ir (compile-xpath select)))
                                  ;; XSLT 2.0 §2.9's permission: a select no value of
                                  ;; which can become the as= type is refused
                                  ;; now, not at the first read.
                                  (%check-static-as-type
                                   ir as-type "XPTY0004"
                                   (format nil "xsl:accumulator ~a: the rule select (match=\"~a\")" name match)
                                   ;; §18.2.1: the rule sees $value AS the as= type
                                   :variable-types
                                   (list (cons (intern "value" cl-xml-vocabularies/eqname:*no-namespace-package*)
                                               as-type)))
                                  (list :xpath ir)))
                               (t (list :rtf body)))))
                ;; the rule's select or content sees the globals and $value
                ;; alone (XSLT 3.0 §18.2.1 Declaring an Accumulator; internal record of 2026-12-05)
                (note-declaration-scope (second source)
                                        (format nil "xsl:accumulator ~a: the rule's ~
                                                     ~:[content~;select~] (match=\"~a\")"
                                                name select match)
                                        (list (xeval:name-symbol "value")))
                (push (list (compile-declaration-pattern
                             match (format nil "xsl:accumulator ~a: the rule match=\"~a\"" name match))
                            phase source capture)
                      rules))))
          (let ((initial-value
                  (list :xpath
                        (let ((ir (compile-xpath initial)))
                          (%check-static-as-type
                           ir as-type "XPTY0004"
                           (format nil "xsl:accumulator ~a: the initial-value" name))
                          (note-declaration-scope
                           ir (format nil "xsl:accumulator ~a: initial-value=\"~a\"" name initial))
                          ir)))
                (rules (nreverse rules)))
            (dolist (target targets)
              (setf (xslt-accumulator-initial-value target) initial-value
                    (xslt-accumulator-rules target) rules))))))))

(defun %eqname-spelling-p (name)
  "T iff NAME is written as a URIQualifiedName, `Q{uri}local' — the
   spelling %RESOLVE-COMPONENT-NAME already passes through, shared here
   so the accumulator resolvers (compile side and runtime side) make
   the same distinction."
  (and (> (length name) 1) (string= "Q{" name :end2 2)))

(defun resolve-accumulator-name (name elem)
  "NAME (a lexical QName) as the accumulator's IDENTITY — the symbol
   EQNAME:NAME-SYMBOL interns for its expanded name — with the prefix
   resolved against ELEM's in-scope namespaces; an unprefixed
   accumulator name is in no namespace.

   Phase B review (2026-08-23): accumulators were the one component
   kind still keyed by a private string scheme (`uri|local`, with
   `|local` for no namespace), self-consistent between this function
   and its runtime sibling RESOLVE-RUNTIME-ACCUMULATOR-NAME but a
   second identity model living beside the one every other kind now
   uses. One table, one key shape."
  ;; §18.2.1: the name is an EQName — `Q{uri}local' is a spelling of
  ;; the expanded name, not a prefixed one, so it must not be split on
  ;; the colon inside its URI (XSLT30TS accumulator-021, where a static
  ;; parameter supplies `Q{http://one.org/}one' as the name). Until
  ;; 2026-09-07 that spelling read as prefix `Q{http'.
  (let ((colon (and (not (%eqname-spelling-p name)) (position #\: name))))
    (if colon
        (let* ((prefix (subseq name 0 colon))
               (local (subseq name (1+ colon)))
               (uri (or (cdr (assoc prefix (element-static-namespace-bindings elem)
                                    :test #'equal))
                        (xslt-compile-error
                         "XTSE0020 — accumulator name prefix ~s is not bound"
                         prefix))))
          (cl-xml-vocabularies/eqname:name-symbol (format nil "Q{~a}~a" uri local)))
        (cl-xml-vocabularies/eqname:name-symbol
         (if (%eqname-spelling-p name)
             (cl-xml-vocabularies/eqname:canonical-eqname name)
             name)))))

(defun resolve-variable-name (name elem)
  "RESOLVE-COMPONENT-NAME without the canonical `Q{}` spelling for an
   unprefixed name — the form a VARIABLE binding must keep.

   Variables are the one component kind whose names cross out of the
   XSLT compiler into the shared XPath variable environment, where
   ~15 binding sites across XQuery, SPARQL and XPath bind names
   straight from their own parsers and would not move with us. Phase
   2 measured what happens when they do not agree: 1,743 gate checks.
   So the XSLT side keeps the representation the XPath side already
   uses, and the canonical spelling waits for the whole boundary to
   move at once (the symbol conversion).

   Every OTHER kind — templates, modes, keys, attribute sets,
   character maps, output definitions, functions — is XSLT-side on
   both the declaration and the reference, or crosses at exactly one
   enumerable site (RESOLVE-XSL-FUNCTION, FN:KEY), and takes the
   canonical form through RESOLVE-COMPONENT-NAME.

   ▶ A SYMBOL since phase B (2026-08-23). Phase A deliberately left
   this a string, because the name is also a COMPONENT identity — the
   visibility key, the list an xsl:override is checked against, the
   globals list APPLY-OVERRIDES removes by — and the accept path
   looks a global's BINDING up BY its visibility key, so the two
   sides cannot move separately. Phase B moves them together, which
   is why it is one commit.

   RESOLVE-COMPONENT-NAME and this function are now the same
   function, kept apart only so the call sites still say which
   question they are asking. That they CAN be the same is the whole
   result: there is no longer a per-kind spelling to get right,
   because there is no spelling — one expanded name is one object."
  (resolve-component-name name elem))

(defun resolve-component-name (name elem)
  "The component IDENTITY for NAME: the SYMBOL interned in the package
   of its namespace URI (EQNAME:NAME-SYMBOL), resolved against ELEM's
   in-scope namespaces by %RESOLVE-COMPONENT-NAME.

   Phase B of the symbol conversion. CANONICAL-COMPONENT-NAME, which
   this used to call, existed only to make an unprefixed name spell
   itself `Q{}local` so two spellings of one name would collide in a
   string table; interning does that by construction and does it for
   every form at once, so it retires. So does MODE-NAME-KEY, which was
   the same idea with an extra guard."
  ;; TRIMMED: an EQName attribute's value is whitespace-collapsed, so
  ;; `name=\" Q{}temp \"' names Q{}temp; untrimmed, the colon of
  ;; `http:' in ` Q{http://another/}temp ' read as a prefix (XTSE0280,
  ;; call-template-0109, 2026-10-05).
  (cl-xml-vocabularies/eqname:name-symbol
    (%resolve-component-name (xsl-trim name) elem)))

(defun %resolve-component-name (name elem)
  "NAME (a lexical QName, `prefix:local` or bare `local`) resolved
   against ELEM's in-scope namespaces to `Q{uri}local` — EXPANDED
   identity, per §5.1.1: two authors need not agree on a PREFIX for a
   name to be the same component, only on the namespace it resolves
   to. A bare NAME is unprefixed and stays exactly as written; there
   is no namespace to resolve.

   Generalizes RESOLVE-ACCUMULATOR-NAME's approach (that function
   predates this one; it kept a private `uri|local` format until the
   phase-B review folded it onto the same identity symbols) to every
   OTHER component kind: functions, templates,
   variables, attribute-sets, character-maps, keys, and modes. Before
   this, every one of them was keyed by the string AS WRITTEN, so
   `xmlns:a='urn:x' xmlns:b='urn:x'` with a component declared `a:f`
   and referenced `b:f()` failed to resolve — not a package-specific
   bug, a straight violation of QName identity that the package
   machinery's cross-author boundary merely made visible (the
   xsl:accept token-match check round 5 measured unbuildable and
   removed on the OLD scheme is exactly this).

   `Q{uri}local` (the spelling this string form takes before it is
   interned) because it is already this codebase's dominant convention —
   EXPANDED-FUNCTION-NAME (xslt.lisp) already parses it, and it is
   what error messages already show.

   Idempotent: an already-resolved `Q{uri}local` NAME is returned
   unchanged rather than being mistaken for `prefix:local` and
   re-split on the colon INSIDE the URI (`Q{http://x}f` has one at
   `http:`) — the same corruption XSL:CALL-TEMPLATE's own prefix-
   validity check already guards against by hand; this makes the
   guard part of the primitive instead of every caller's own
   responsibility to repeat."
  (when (and (> (length name) 1) (string= "Q{" name :end2 2))
    ;; Pass through with the braced URI NORMALISED (the same rule the
    ;; XPath lexer applies), so `name="Q{  u  }x"` and `Q{u}x` are one
    ;; key. Found by the naming truth table's :eqname-ws lexeme, which
    ;; Saxon arbitrated: accepted in single-EQName attributes, and a
    ;; token-split error in token-list ones (mode=, use-attribute-sets=).
    ;; …and, where XSLT-40-COMPILE-P, without the prefix XPath 4.0's
    ;; URIQualifiedName may carry (`Q{v}prefix:var'; XSLT 4.0 corpus
    ;; variable-0124): the identity is the URI and the local part
    ;; (EQNAME:URI-QUALIFIED-NAME-WITHOUT-PREFIX, 2026-10-22)
    (return-from %resolve-component-name
      (let ((canonical (cl-xml-vocabularies/eqname:canonical-eqname name)))
        (if (xslt-40-compile-p)
            (values (cl-xml-vocabularies/eqname:uri-qualified-name-without-prefix canonical))
            canonical))))
  (let ((colon (position #\: name)))
    (if colon
        (let* ((prefix (subseq name 0 colon))
               (local (subseq name (1+ colon)))
               (uri (or (cdr (assoc prefix (element-static-namespace-bindings elem)
                                    :test #'equal))
                        (xslt-compile-error
                         "XTSE0280 — prefix ~s is not bound" prefix))))
          (format nil "Q{~a}~a" uri local))
        ;; An unprefixed name is returned VERBATIM rather than
        ;; canonicalised to `Q{}local`. That asymmetry is the last
        ;; open half of the naming truth table's mechanism D, and it
        ;; is left open ON EVIDENCE — see the long note in this
        ;; function's runtime sibling NAV:RESOLVE-LEXICAL-QNAME for
        ;; the two measurements (42 cells when only this side moved;
        ;; 1,743 gate checks when both did, because the ~15 OTHER
        ;; variable-binding sites across XQuery, SPARQL and XPath bind
        ;; straight from their own parsers and never see either
        ;; function). A canonical STRING cannot close it without
        ;; touching all fifteen or pessimising the hot lookup path;
        ;; one interned SYMBOL closes it by construction.
        name)))

;;; ===================================================================
;;; xsl:*/@type — static resolution against the in-scope schema types
;;; ===================================================================
;;;
;;; §25.4.1.2's construction-seam types (arc 2, 2026-08-20): xsl:element,
;;; xsl:attribute, xsl:copy, xsl:copy-of, and a literal result
;;; element's xsl:type all take the SAME EQName-valued `type`
;;; attribute, resolved the SAME way, checked against the SAME two
;;; static errors. One resolver for all of them.

(defparameter +xsd-type-namespace+ "http://www.w3.org/2001/XMLSchema")

(defun as-sequence-type (as-type)
  "(values SEQUENCE-TYPE ITEM-TEXT) for the as= string AS-TYPE — THE ONE
   READER of an as= value (internal record of 2026-12-16). SEQUENCE-TYPE is the XPath parser's
   own reading, (:SEQ-TYPE ITEM-TYPE [OCCURRENCE]), the IR `instance of'
   gives the same text; ITEM-TEXT is AS-TYPE's text of ITEM-TYPE, for the
   callers that print it or hand it on as a designator.

   spec:xslt-30#variables: \"The value of the as attribute is a
   SequenceType\", so the XPath grammar decides what it says, and its
   occurrence-indicators constraint where an indicator binds
   (spec:xpath-31#extra-grammatical-constraints: it \"binds to the last
   ItemType in the SequenceType\"). Until internal record of 2026-12-16 string scanners read the
   same text beside the parser — a last-character split for the occurrence,
   a search for empty-sequence(), a test of a raw type's keyword, a
   parenthesis walk for the item type, substring tests for document-node —
   and every divergence internal record of 2026-12-15 found was one of them disagreeing with it
   (`function(xs:string) as xs:string*' read as a sequence of functions;
   `function(…) as empty-sequence()' as empty-sequence(); a comment hiding
   an indicator; `fn(…)' judged by nothing).

   Read under the 4.0 grammar whatever the stylesheet's version, as
   FN-SEQ-TYPE-IR reads a declared type: the version's own syntax judgment
   is CANONICAL-AS-TYPE's, made first, and every 3.1 SequenceType reads the
   same under 4.0, so the reading is one answer per string. ITEM-TEXT is cut
   at the parser's tokens (XPATH-TOKENS' extents): from the first token to
   the last, less the occurrence indicator when the parse has one — which is
   then the last token, the grammar's SequenceType being ItemType
   OccurrenceIndicator?; comments are tokens of their own and are never part
   of the cut's ends."
  (let* ((sequence-type
           (let ((ck:*language-version* :4.0))
             (third (cl-xml-vocabularies/parser:parse-xpath
                     (concatenate 'string ". instance of " as-type)))))
         (tokens (remove :comment (cl-xml-vocabularies/parser:xpath-tokens as-type)
                         :key #'cl-xml-vocabularies/parser:tok-name))
         (last (if (third sequence-type) (- (length tokens) 2) (1- (length tokens)))))
    (values sequence-type
            (if (minusp last)
                ""
                (subseq as-type
                        (cl-xml-vocabularies/parser:tok-start (svref tokens 0))
                        (cl-xml-vocabularies/parser:tok-end (svref tokens last)))))))

(defun sequence-type-cardinality (sequence-type)
  "The cardinality keyword of AS-SEQUENCE-TYPE's SEQUENCE-TYPE:
   :exactly-zero for empty-sequence(), which carries it in its name, else
   its occurrence indicator's — :zero-or-one, :zero-or-more, :one-or-more —
   or :exactly-one for none."
  (if (equal (second sequence-type) '(:kind-test :empty-sequence))
      :exactly-zero
      (ecase (third sequence-type)
        ((nil) :exactly-one)
        (:? :zero-or-one)
        (:* :zero-or-more)
        (:+ :one-or-more))))

(defun atomic-item-type-name (item-type)
  "The EQName an (:ATOMIC-TYPE PREFIX LOCAL) item type of the XPath parser
   names, spelt as CANONICAL-AS-TYPE spells one — `prefix:local',
   `Q{uri}local', or a bare `local' — or NIL for any other item type."
  (when (eq (first item-type) :atomic-type)
    (destructuring-bind (prefix local) (rest item-type)
      (cond ((null prefix) local)
            ((consp prefix) (format nil "Q{~a}~a" (second prefix) local))
            (t (format nil "~a:~a" prefix local))))))

(defun %xpath-parse-error-code (condition)
  "The error code CONDITION, a PARSER::XPATH-PARSE-ERROR, names at the head
   of its message (`[XPST0021] the field name …'), or XPST0003 when it
   names none — a syntax error. The parser raises more than syntax errors
   while it reads a SequenceType: spec:xpath-40#id-simple-record-types “Simple Record Types”, `The names of the
   fields in a record type must be distinct [err:XPST0021]'. Until 2026-10-08 CANONICAL-AS-TYPE reported every one
   as XPST0003, so an as= with a duplicate field name raised XPST0003 in a
   stylesheet and XPST0021 in a query (internal record of 2026-10-26 S3, XSLT 4.0
   type-alias-014)."
  (let ((m (princ-to-string condition)))
    (if (and (>= (length m) 10) (char= (char m 0) #\[) (char= (char m 9) #\]))
        (subseq m 1 9)
        "XPST0003")))

(defun %as-type-parse (as-type)
  "THE PARSE of the as= value AS-TYPE, made once, when the declaration is
   compiled: the XPath parser's (:SEQ-TYPE ITEM-TYPE [OCCURRENCE]) for
   `. instance of AS-TYPE', under the stylesheet's own version — so this
   parse IS the syntax check, an as= that is not a SequenceType being
   XPST0003 (or the code the parser names) here. Every 3.1 SequenceType
   reads the same under the 4.0 grammar (AS-SEQUENCE-TYPE), so the one parse
   serves every reader at any version. Until internal record of 2026-12-16 the text was parsed
   by the syntax check, again for the plan, again for the default-namespace
   pass and again by the static door."
  (handler-case
      ;; a raw non-Char is XPST0003 first (internal record of 2026-11-17, decision of 2026-11-16)
      (third (cl-xml-vocabularies/parser::parse-xpath
              (cl-xml-vocabularies/fn::refuse-raw-xpath-non-char
               (format nil ". instance of ~a" as-type))))
    ;; the parser's own condition, not a catch-all: anything else is a
    ;; fault of this engine and surfaces as itself
    (cl-xml-vocabularies/parser::xpath-parse-error (e)
      (xslt-compile-error
       "~a — as=~s is not a SequenceType" (%xpath-parse-error-code e) as-type))))

(defun %canonical-type-name (name elem)
  "NAME, one name of a parsed SequenceType, written canonically against
   ELEM's in-scope namespaces — the XSD namespace with the prefix `xs', any
   other namespace by its URI — or NAME itself when it carries no prefix or
   braced URI, names no namespace, or does not resolve (an unbound prefix is
   refused later, by the reader that needs the name). The parse's name
   forms: an atomic type's (:ATOMIC-TYPE PREFIX|(:URI U) LOCAL), a node
   test's (:QNAME P L) and (:QNAME-URI U L), the wildcards (:NAMESPACE P)
   and (:NAMESPACE-URI U); every other form is not a name and comes back
   unchanged. The reading EQNAME-URI-AND-LOCAL-FOR-TYPE gives a prefixed or
   braced type name, made on the parse (internal record of 2026-12-16): until then each name
   TOKEN of the text was rewritten, string literals and comments included."
  (flet ((prefix-uri (prefix)
           (and (stringp prefix) (plusp (length prefix))
                (cdr (assoc prefix (element-static-namespace-bindings elem) :test #'equal))))
         (braced-uri (uri)
           (cl-xml-vocabularies/eqname:normalize-braced-uri uri)))
    ;; CANONICAL hands WRITE the canonical prefix (the XSD namespace's
    ;; `xs') or the URI: the prefix is WRITTEN here, never compared — the
    ;; name's namespace is decided by its URI alone
    ;; a name already canonical comes back as itself, EQ, so a parse with
    ;; nothing to change keeps its text as written (CANONICAL-AS-TYPE)
    (flet ((canonical (uri write)
             (let ((new (cond ((or (null uri) (equal uri "")) name)
                              ((equal uri +xsd-type-namespace+) (funcall write "xs" nil))
                              (t (funcall write nil uri)))))
               (if (equal new name) name new))))
      (case (and (consp name) (first name))
        (:atomic-type
         (destructuring-bind (qualifier local) (rest name)
           (canonical (if (consp qualifier) (braced-uri (second qualifier)) (prefix-uri qualifier))
                      (lambda (prefix uri)
                        (list :atomic-type (or prefix (list :uri uri)) local)))))
        ((:qname :qname-uri)
         (canonical (if (eq (first name) :qname)
                        (prefix-uri (second name))
                        (braced-uri (second name)))
                    (lambda (prefix uri)
                      (if prefix
                          (list :qname prefix (third name))
                          (list :qname-uri uri (third name))))))
        ((:namespace :namespace-uri)
         (canonical (if (eq (first name) :namespace)
                        (prefix-uri (second name))
                        (braced-uri (second name)))
                    (lambda (prefix uri)
                      (if prefix (list :namespace prefix) (list :namespace-uri uri)))))
        (t name)))))

(defun %rewrite-as-ir (fn ir)
  "IR, a parsed SequenceType, with each node (a list) FN rewrites replaced
   by FN's answer, top down: FN is given every node and returns it, EQ, to
   leave it and descend into its elements, or a replacement, which is not
   descended into. Nodes not rewritten are shared, and IR comes back EQ when
   nothing is — the parse is never modified."
  (if (not (consp ir))
      ir
      (let ((new (funcall fn ir)))
        (if (not (eq new ir))
            new
            (let* ((changed nil)
                   (elements (loop for tail on ir
                                  collect (let* ((x (car tail))
                                                 (y (%rewrite-as-ir fn x)))
                                            (unless (eq x y) (setf changed t))
                                            y)
                                  while (consp (cdr tail)))))
              (if changed
                  (let ((last (last ir)))
                    (if (cdr last)
                        (append elements (cdr last))
                        elements))
                  ir))))))

(defun %as-ir-default-namespace (sequence-type elem)
  "SEQUENCE-TYPE, parsed and its prefixed names canonical, with its BARE
   names resolved against ELEM's in-scope xpath-default-namespace, or
   unchanged when none is declared. E of docs/typing-rung-scope.md section
   11 (2026-08-23): an as= never meets the XPath compiler's
   (:default-element-namespace uri ir) wrapper, so it consults the same
   declaration itself, at compile time.

   Which names, as they have been since then: a top-level item type that
   is a bare atomic name, written xs:local for the XSD namespace and
   Q{uri}local otherwise; else, at any depth, each bare element name of an
   element() or schema-element() test (Q{uri}name — the default element
   namespace applies to element names, never to an attribute test's, XPath
   3.1 §2.5.5) and each bare TYPE name of an element() or attribute() test
   (xs:T or Q{uri}T; an attribute test's type takes the default though its
   name does not — XSLT30TS xpath-default-namespace-0701/0703, 2026-10-05).
   A bare atomic name below the top level is left as it is. Read from the
   parse since internal record of 2026-12-16; until then from the text, by two regular
   expressions over it and a second parse."
  (let ((default-uri (element-in-scope-default-namespace elem)))
    (flet ((bare (name) (and (consp name) (stringp (first name)) (null (rest name)))))
      (let ((item (second sequence-type)))
        (cond ((not default-uri) sequence-type)
              ((eq (first item) :atomic-type)
               (if (second item)
                   sequence-type
                   (list* :seq-type
                          (if (equal default-uri +xsd-type-namespace+)
                              (list :atomic-type "xs" (third item))
                              (list :atomic-type (list :uri default-uri) (third item)))
                          (cddr sequence-type))))
              (t
               (%rewrite-as-ir
                (lambda (node)
                  (if (and (eq (first node) :kind-test)
                           (member (second node) '(:element :schema-element :attribute)))
                      (destructuring-bind (kind &optional name type &rest more) (rest node)
                        (let ((name* (if (and (member kind '(:element :schema-element)) (bare name))
                                         (list :qname-uri default-uri (first name))
                                         name))
                              (type* (if (and (member kind '(:element :attribute)) (bare type))
                                         (if (equal default-uri +xsd-type-namespace+)
                                             (list :qname "xs" (first type))
                                             (list :qname-uri default-uri (first type)))
                                         type)))
                          (if (and (eq name* name) (eq type* type))
                              node
                              (list* :kind-test kind name* (if (or type* more) (list* type* more) nil)))))
                      node))
                sequence-type)))))))

(defun %as-ir-named-item-types (sequence-type elem)
  "SEQUENCE-TYPE, parsed and canonical, written on ELEM, with every
   reference to a declared named item type replaced by its definition's item
   type — spec:xslt-40#named-item-types “Named Item Types”, `the semantics
   can be defined in terms of textual replacement of the name by its
   definition', the definition a parenthesized item type, so an occurrence
   indicator after the name still applies to the whole. A reference is an
   atomic type's name, the only place a type name stands in the parse:
   never a node test's name, a record's field name or a keyword, which the
   text substitution (X41b, 2026-10-17) had to recognise by its context. A
   bare name is in the default namespace for elements and types
   (%ITEM-TYPE-NAME), a braced name is itself, and a prefixed name left
   prefixed — xs:, or unresolved — names none. Made on the parse since
   internal record of 2026-12-16; the definition's own item type is read from its plan."
  (%rewrite-as-ir
   (lambda (node)
     (if (not (eq (first node) :atomic-type))
         node
         (destructuring-bind (qualifier local) (rest node)
           (let* ((name (cond ((null qualifier) (%item-type-name local elem))
                              ((consp qualifier) (cons (second qualifier) local))))
                  (definition (and name (%named-item-type-definition name))))
             (if (not definition)
                 node
                 (let ((defined (as-plan-sequence-type (as-plan-for definition))))
                   (when (third defined)
                     (xslt-compile-error
                      "XPST0003 — the item type ~a is declared as ~s, which is not an ~
                       item type, so a reference to it is not a SequenceType" local definition))
                   (second defined)))))))
   sequence-type))

(defun %write-as-name (name)
  "One name form of a parsed SequenceType as text that reads back to it: a
   prefixed name as written, a braced one Q{U}L (Q{}L for no namespace), a
   bare one alone, the wildcards P:*, Q{U}*, *:L and *."
  (cond ((null name) nil)
        ((stringp name) name)
        ((symbolp name) (if (string= (symbol-name name) "*") "*" (error "no as= name form ~s" name)))
        ((stringp (first name)) (first name))
        (t (ecase (first name)
             (:qname (format nil "~a:~a" (second name) (third name)))
             (:qname-uri (format nil "Q{~a}~a" (second name) (third name)))
             (:namespace (format nil "~a:*" (second name)))
             (:namespace-uri (format nil "Q{~a}*" (second name)))
             (:wildcard-local (format nil "*:~a" (second name)))))))

(defun %write-as-string-literal (s)
  "S as an XPath string literal, a quotation mark inside doubled (XPath
   expands no character reference in a literal, so nothing else is)."
  (with-output-to-string (o)
    (write-char #\" o)
    (loop for c across s
          do (when (char= c #\") (write-char #\" o))
             (write-char c o))
    (write-char #\" o)))

(defun %write-as-kind-test (item)
  "A (:KIND-TEST KIND …) as KindTest text (WRITE-AS-ITEM-TYPE)."
  (destructuring-bind (kind &optional name type nillable) (rest item)
    (case kind
      ((:element :attribute)
       (format nil "~(~a~)(~@[~a~]~@[, ~a~]~:[~;?~])" kind
               (%write-as-name name) (%write-as-name type) (and type nillable)))
      ((:schema-element :schema-attribute)
       (format nil "~(~a~)(~a)" kind (%write-as-name name)))
      (:document-node
       (format nil "document-node(~@[~a~])" (and name (write-as-item-type name))))
      (:processing-instruction
       (format nil "processing-instruction(~@[~a~])" (and name (%write-as-string-literal name))))
      ((:item :node :text :comment :namespace-node :empty-sequence)
       (if name
           (error "no as= kind test ~s" item)
           (format nil "~(~a~)()" kind)))
      (t (error "no as= kind test ~s" item)))))

(defun %write-as-function-test (item)
  "A function, map or array test as its text (WRITE-AS-ITEM-TYPE): the
   wildcards, and a typed test's argument and result types."
  (ecase (first item)
    (:function-test
     (cond ((member :annotations item) (error "no as= function test ~s" item))
           ((eq (second item) :wildcard) "function(*)")
           (t (format nil "function(~{~a~^, ~}) as ~a"
                      (mapcar #'write-as-sequence-type (second item))
                      (write-as-sequence-type (third item))))))
    (:map-test
     (if (rest item)
         (format nil "map(~a, ~a)" (write-as-item-type (second item))
                 (write-as-sequence-type (third item)))
         "map(*)"))
    (:array-test
     (if (rest item)
         (format nil "array(~a)" (write-as-sequence-type (second item)))
         "array(*)"))))

(defun %write-as-40-item-type (item)
  "An XPath 4.0 choice, enumeration, record or JNode type as its text
   (WRITE-AS-ITEM-TYPE): a record's field names as string literals, which
   read back to the same names whatever they are.

   A choice is written as the grammar spells it,
   spec:xpath-40#general-item-types “General item types” \"A ChoiceItemType
   lists a number of alternative item types in parentheses, separated by
   \"|\"\", so the text reads back through AS-SEQUENCE-TYPE to the same
   choice; the parser (src/parser/grammar.lisp) is what tells it from a
   ParenthesizedItemType, since internal record of 2026-12-16 retired this file's unwrapper."
  (ecase (first item)
    (:choice-type
     (format nil "(~{~a~^ | ~})" (mapcar #'write-as-item-type (rest item))))
    (:enum-type
     (format nil "enum(~{~a~^, ~})" (mapcar #'%write-as-string-literal (rest item))))
    (:record-type
     (if (eq (second item) :wildcard)
         "record(*)"
         (format nil "record(~{~a~^, ~})"
                 (loop for (name type) in (rest item)
                       collect (format nil "~a as ~a" (%write-as-string-literal name)
                                       (write-as-sequence-type type))))))
    (:jnode-type
     (destructuring-bind (key type) (rest item)
       (format nil "jnode(~a~@[, ~a~])"
               (cond ((eq key :*) "*")
                     ((eq key :root) "()")
                     ((stringp (second key)) (%write-as-string-literal (second key)))
                     ((integerp (second key)) (format nil "~d" (second key)))
                     (t (error "no as= jnode key ~s" key)))
               (and type (write-as-sequence-type type)))))))

(defun write-as-item-type (item)
  "ITEM, an item type of the XPath parser, as ItemType text that the parser
   reads back to ITEM — the canonical as= text of a declaration whose names
   CANONICAL-AS-TYPE rewrote, and the as= plan's item text. Its forms are
   XQUERY::PRINT-ITEM-TYPE's, which reads back the same way but lives above
   XSLT; the names are written as the parse holds them (%WRITE-AS-NAME),
   never by a namespace's usual prefix as a message writes one
   (FN:MESSAGE-SEQUENCE-TYPE), which would be another name in another
   static context. A form this writer does not know is an error: a
   declaration's text is never guessed."
  (ecase (first item)
    (:atomic-type
     (destructuring-bind (qualifier local) (rest item)
       (cond ((consp qualifier) (format nil "Q{~a}~a" (second qualifier) local))
             ((and qualifier (plusp (length qualifier))) (format nil "~a:~a" qualifier local))
             (t local))))
    (:kind-test (%write-as-kind-test item))
    ((:function-test :map-test :array-test) (%write-as-function-test item))
    ((:choice-type :enum-type :record-type :jnode-type) (%write-as-40-item-type item))))

(defun write-as-sequence-type (sequence-type)
  "(:SEQ-TYPE ITEM [OCCURRENCE]) as SequenceType text the parser reads back
   to it (WRITE-AS-ITEM-TYPE). A typed function test with an occurrence
   indicator is parenthesized, or the indicator would bind to its return
   type (spec:xpath-31#extra-grammatical-constraints)."
  (destructuring-bind (item &optional occurrence) (rest sequence-type)
    (if (equal item '(:kind-test :empty-sequence))
        "empty-sequence()"
        (let ((paren (and occurrence (eq (first item) :function-test)
                          (not (eq (second item) :wildcard)))))
          (format nil "~:[~;(~]~a~:[~;)~]~@[~(~a~)~]"
                  paren (write-as-item-type item) paren occurrence)))))

(defun canonical-as-type (as-type elem)
  "AS-TYPE with its item type's NAME canonicalised against ELEM's
   in-scope namespaces, or AS-TYPE unchanged when there is nothing to
   resolve.

   THE DEFECT THIS CLOSES (measured 2026-08-23, T-A of
   docs/typing-rung-scope.md). An `as=` attribute was read as a raw
   string, carried through the IR as a string, and its type identity
   decided by SPELLING — STRING-RETURN-TYPE-P compares against the
   literals \"xs:string\" / \"xs:string?\", and the item-type match in
   COERCE-PARAM-VALUE-FOR-AS is likewise literal. So one expanded name
   got three different answers. With a body default of `false`:

     as=\"xs:boolean\"                  -> false   (correct)
     as=\"xsd:boolean\"                 -> TRUE
     as=\"Q{...XMLSchema}boolean\"      -> TRUE

   `xsd` is an alias prefix THIS codebase registers for the XSD
   namespace, and Q{} is legal XSLT 3.0 — so the engine disagreed with
   ITSELF across three spellings of one name, and the wrong answers
   are exactly the truthy-non-empty-string trap COERCE-PARAM-VALUE-
   FOR-AS exists to prevent, prevented for one spelling only. This is
   mechanism D of the naming truth table (two spellings, one name)
   reappearing at the TYPE rung.

   WHAT IT DOES. The prefix is resolved ONCE here, at compile time,
   where the element and therefore the static context still exist —
   the same place and the same resolver (EQNAME-URI-AND-LOCAL-FOR-TYPE)
   that xsl:*/@type already uses. The resolved name is then written in
   ONE canonical spelling, so every downstream comparison is deciding
   identity rather than orthography:

     the XSD namespace -> \"xs:local\"    (what the literals expect)
     any other namespace -> \"Q{uri}local\"

   The second arm matters as much as the first and is the direction
   easy to miss: a stylesheet may bind `xs` to something that is NOT
   the XSD namespace, and the literal comparisons would have taken it
   for XSD. Canonicalising it to Q{} makes them correctly decline.

   CONSERVATIVE BY CONSTRUCTION. Only a name carrying a prefix or a
   Q{} is touched: a bare NCName is left alone (the resolver raises
   XTSE1520 for one, and today an unrecognised item type is silently
   passed through — turning that into a compile error is a separate
   decision, not this one), as are the parenthesised item types
   (item(), node(), element(N), map(*)). Any resolution failure
   returns AS-TYPE unchanged, so this can refuse but never break a
   stylesheet that compiled before.

   EVERY EQNAME TOKEN, AT ANY DEPTH (T-A2 item 3 review). The first
   cut touched only a top-level item type and left parenthesised item
   types alone, so `element(a, xsd:string)` against
   `element(a, xs:string)`, `element(q:a)` against `element(p:a)`
   with p and q bound alike, and `map(xsd:string, …)` against
   `map(xs:string, …)` all raised a spurious XTSE3070 — T-A's defect,
   one paren deeper. Each name carrying a prefix or Q{} is now
   canonicalised against ELEM wherever it sits (%CANONICAL-TYPE-NAME), on
   the parse since internal record of 2026-12-16 — the text's name TOKENS until then, inside
   string literals and comments as much as outside them; every failure to
   resolve leaves the name as it was.

   Returns (values TEXT PLAN). TEXT, the carrier the declaration keeps, is
   still a string: AS-TYPE itself when no name changed, else written from
   the canonical parse (WRITE-AS-SEQUENCE-TYPE). PLAN is the as= plan made
   from that parse (REGISTER-AS-PLAN), which the compiled declaration
   holds; the value is parsed once, here, and by no other reader.

   SYNTAX, STATICALLY (slice 4, 2026-10-04). An `as=' that is not a
   SequenceType is XPST0003 here, at compile time, judged by the XPath
   grammar itself (`. instance of AS-TYPE', parsed, not compiled — no
   ledger sees it; %AS-TYPE-PARSE, which is also the reading). Until then the string was first PARSED at coercion
   time, so `as=\"function(xs:integer)\"' — a function test with an
   argument type and no result type — compiled clean wherever nothing
   coerced through it (higher-order-functions-057: RUNTIME-ONLY)."
  (if (or (null as-type) (not (stringp as-type)))
      as-type
      ;; PARSED ONCE, HERE (internal record of 2026-12-16): the parse is the syntax check; the
      ;; names are canonicalised on it, prefixed and braced, then the bare
      ;; ones under a default namespace, then the named item types (when the
      ;; package declares any); the text is written from it only when a name
      ;; changed. The plan is made from that parse, and so is the static
      ;; door's reading (%CHECK-STATIC-AS-TYPE): nothing parses the value
      ;; again.
      (let* ((parsed (%as-type-parse as-type))
             (canonical (%as-ir-default-namespace
                         (%rewrite-as-ir (lambda (node) (%canonical-type-name node elem)) parsed)
                         elem))
             (canonical (if (and *named-item-types* (plusp (hash-table-count *named-item-types*)))
                            (%as-ir-named-item-types canonical elem)
                            canonical))
             (text (if (eq canonical parsed) as-type (write-as-sequence-type canonical))))
        (values text (register-as-plan text canonical)))))

(defun declaration-as-plan (as-type)
  "The as= plan a compiled declaration holds for AS-TYPE, its as= string (a
   CANONICAL-AS-TYPE string, or the item()* DISQUALIFIED-BINDING-AS
   supplies), or NIL for none — found now, at compile time, so the
   declaration's run-time door reads it from the declaration and looks
   nothing up (internal record of 2026-12-16). A canonical string's plan is the one
   CANONICAL-AS-TYPE made from its parse."
  (and as-type (as-plan-for as-type)))

(defun template-param-as-plan (p)
  "The as= plan of P, a (:template-param name source required as-type
   tunnel-p as-plan) IR: its seventh element, which COMPILE-TEMPLATE-PARAM
   writes, or — for one built without it — DECLARATION-AS-PLAN's."
  (or (seventh p) (declaration-as-plan (fifth p))))

(defun eqname-uri-and-local-for-type (name elem)
  "Split NAME — Q{uri}local, prefix:local, or a bare NCName — into
   (values uri local) for an xsl:*/@type attribute. Unlike
   RESOLVE-COMPONENT-NAME (function/template names, where an
   unprefixed name legitimately means 'no namespace'), a bare TYPE
   name resolves in the DEFAULT ELEMENT/TYPE NAMESPACE per XDM — the
   same namespace slot RESOLVE-ATOMIC-TYPE-KEYWORD's XPath twin in
   src/eval/eval.lisp already documents this engine as not setting up.
   So a bare name here raises XTSE1520 rather than guessing at a
   namespace nothing declared."
  (cond
    ((and (> (length name) 1) (string= "Q{" name :end2 2))
     (let ((close (position #\} name)))
       (unless close
         (xslt-compile-error
           "XTSE1520 — malformed Q{}name in type attribute: ~s" name))
       (values (cl-xml-vocabularies/eqname:normalize-braced-uri (subseq name 2 close))
               (subseq name (1+ close)))))
    (t (let ((colon (position #\: name)))
         (if colon
             (let* ((prefix (subseq name 0 colon))
                    (local (subseq name (1+ colon)))
                    (uri (cdr (assoc prefix (element-static-namespace-bindings elem)
                                     :test #'equal))))
               (unless uri
                 (xslt-compile-error
                   "XTSE1520 — type ~s uses prefix ~s, which is not bound ~
                    in an in-scope namespace declaration" name prefix))
               (values uri local))
             ;; Unprefixed: the [xsl:]xpath-default-namespace in scope
             ;; (which the REC gives type names too), else NO
             ;; namespace — a legitimate home, since an imported
             ;; schema with no targetNamespace registers its types
             ;; there (import-schema-176's docType-inline). The
             ;; original hard error here treated unprefixed as
             ;; always-wrong; the lookup's own XTSE1520 covers the
             ;; genuinely-unresolvable case.
             (values (or (element-in-scope-default-namespace elem) "")
                     name))))))

(defun parse-message-error-code (s bindings)
  "(values QNAME STATUS) for an xsl:message error-code value S — STATUS
   :OK with an FN:XPATH-QNAME, :INVALID when S is no EQName (`not a
   qname'), :UNBOUND when its prefix has no binding in BINDINGS."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) s))
         (ncname-p (lambda (x) (and (plusp (length x))
                                    (cl-xml-vocabularies/fn::%ncname-p x))))
         (close (and (> (length s) 2) (string= "Q{" s :end2 2) (position #\} s)))
         (colon (and (not close) (position #\: s))))
    (cond (close
           (if (funcall ncname-p (subseq s (1+ close)))
               (values (cl-xml-vocabularies/fn:make-xpath-qname (subseq s 2 close) (subseq s (1+ close))) :ok)
               (values nil :invalid)))
          (colon
           (let ((prefix (subseq s 0 colon)) (local (subseq s (1+ colon))))
             (cond ((not (and (funcall ncname-p prefix) (funcall ncname-p local))) (values nil :invalid))
                   ((cdr (assoc prefix bindings :test #'equal))
                    (values (cl-xml-vocabularies/fn:make-xpath-qname
                             (cdr (assoc prefix bindings :test #'equal)) local prefix)
                            :ok))
                   (t (values nil :unbound)))))
          ((funcall ncname-p s) (values (cl-xml-vocabularies/fn:make-xpath-qname "" s) :ok))
          (t (values nil :invalid)))))

(defun instruction-namespace-bindings (elem)
  "ELEM's in-scope namespaces as the IR carries them for a name resolved
   at RUN time — xsl:element / xsl:attribute's `name', whose prefix XSLT
   3.0 §11.2 / §11.3 resolve against `the in-scope namespaces of the
   instruction': (prefix uri) LISTS, not dotted pairs, because the IR
   walkers recurse into every cdr (xsl:result-document's format= found
   that, si-fork-003). The default namespace (a NIL or empty prefix) is
   left out: an element name's default travels in its own slot, and an
   attribute name never takes one."
  (loop for (prefix . uri) in (element-in-scope-namespaces elem)
        when (and (stringp prefix) (plusp (length prefix)))
          collect (list prefix uri)))

(defun result-document-namespace-bindings (elem)
  "ELEM's in-scope namespaces for xsl:result-document's serialization
   attributes, as (prefix uri) LISTS — the IR walkers recurse into every
   cdr — and the DEFAULT namespace too, as (\"\" uri): an unprefixed
   cdata-section-elements name takes it (XSLT 3.0 §26); no prefix lookup
   ever asks for \"\"."
  (append (mapcar (lambda (b) (list (car b) (cdr b)))
                  (element-in-scope-namespaces elem))
          (let ((d (cdr (find-if (lambda (b) (member (car b) '(nil "") :test #'equal))
                                 (nav:in-scope-namespace-bindings elem)))))
            (and d (plusp (length d)) (list (list "" d))))))

(defun message-error-code-spec (avt elem)
  "xsl:message/@error-code (XSLT 3.0 §23.1), and xsl:assert's, which has its
   rules but for the default code (XSLT 3.0 §23.2 Assertions): an AVT whose effective value
   `is expected to be an EQName. If no error code is specified, or if the
   effective value is not a valid EQName, the error code will have local
   part XTMM9000'. A CONSTANT AVT resolves here: a QName; NIL (the default)
   when it is no EQName; and XTSE0280 when its prefix is unbound — the
   general rule for a prefixed QName in a stylesheet attribute. A computed
   one is kept as (:DYNAMIC AVT BINDINGS) for EXEC-XSL-MESSAGE, where an
   unbound prefix is the default too. SaxonJ-HE 13.0 answers each so
   (2026-09-19); until then the attribute was not read at all."
  (let ((bindings (element-static-namespace-bindings elem)))
    (if (every #'stringp (rest avt))
        (multiple-value-bind (qname status)
            (parse-message-error-code (apply #'concatenate 'string (rest avt)) bindings)
          (when (eq status :unbound)
            (xslt-compile-error
              "XTSE0280 — xsl:message error-code ~s: its prefix is not bound in an in-scope namespace declaration"
              (apply #'concatenate 'string (rest avt))))
          qname)
        (list :dynamic avt bindings))))

(defun resolve-schema-type-attribute (type-s elem &key attribute-p)
  "Resolve TYPE-S (an xsl:*/@type or literal-result xsl:type EQName
   string, or NIL) to a canonical xsd-type, or NIL when TYPE-S is NIL.

   XTSE1520 — TYPE-S is not a valid QName, its prefix is unbound, or
   (once resolved) it names no type among the xs: builtins or any
   vocabulary this module has xsl:import-schema'd so far (read live
   off *COMPILE-STATE* — see that special's docstring for why this is
   always the complete set by the time an instruction compiles).

   XTSE1530 (ATTRIBUTE-P only) — the resolved type is COMPLEX. An
   xsl:attribute's constructed value is always simple content, so its
   type can never legally name a complex type definition."
  (when type-s
    (multiple-value-bind (uri local) (eqname-uri-and-local-for-type type-s elem)
      ;; xs:untyped / xs:untypedAtomic are XDM's UNVALIDATED-marker
      ;; pseudo-types, not real schema type definitions — nothing is
      ;; registered under them anywhere (they are the DEFAULT that
      ;; every unannotated element/attribute already answers; see
      ;; src/dom/navigator.lisp's TYPE-ANNOTATION default method).
      ;; `xsl:type="xs:untyped"` means "construct this WITHOUT
      ;; validation, explicitly" — the same outcome as no type= at
      ;; all — not "look this type up and fail because it isn't
      ;; there". Found via validation-0107 (Bugzilla 17480: exactly
      ;; this construct, asserting the result IS untyped).
      ;; xs:untypedAtomic is NOT in that set since 2026-09-06: §25.4.1.2
      ;; gives it a real outcome — `the effect is the same as specifying
      ;; [xsl:]type="xs:string" except that … the returned element or
      ;; attribute has a type annotation of xs:untypedAtomic. Validation
      ;; fails in the case of an element with element children' — so it
      ;; resolves to the builtin registered under that name and the
      ;; validator stamps and refuses accordingly (validation-0108/0109).
      (when (and (equal uri "http://www.w3.org/2001/XMLSchema")
                 (equal local "untyped"))
        (return-from resolve-schema-type-attribute nil))
      (let ((resolved
              (if (equal uri "http://www.w3.org/2001/XMLSchema")
                  (xsd:find-type xsd:*builtin-registry* (xsd:make-qname uri local))
                  (loop for vocab in (element-in-scope-schemas elem)
                        when (equal (xsd:xsd-vocabulary-uri vocab) uri)
                          return (xsd:find-type (xsd:xsd-vocabulary-registry vocab)
                                                (xsd:make-qname uri local))))))
        ;; Slice 3 stage D: compiled after the walk, the in-scope schema
        ;; types are FINAL — not found is not found, now.
        (when (and (not resolved) *declarations-complete*)
          (xslt-compile-error
            "XTSE1520 — type ~s does not name a type in the in-scope schema types"
            type-s))
        (unless resolved
          ;; Not resolvable YET — xsl:import-schema is a DECLARATION,
          ;; visible stylesheet-wide, but instruction compilation
          ;; happens module-by-module in walk order, so a type used in
          ;; an IMPORTED module before the importing module's
          ;; import-schema has been processed is invisible here
          ;; (import-schema-168's exact shape). The PREFIX resolved
          ;; (that is per-module lexical context, correctly checked
          ;; above); the LOOKUP defers to first execution, where the
          ;; compiled stylesheet's complete schema list exists —
          ;; RESOLVE-DEFERRED-SCHEMA-TYPE raises the XTSE1520-coded
          ;; refusal if it is still unknown then.
          (return-from resolve-schema-type-attribute
            (list :deferred-schema-type uri local attribute-p)))
        (when (and attribute-p (typep resolved 'xsd:xsd-complex-type))
          (xslt-compile-error
            "XTSE1530 — xsl:attribute's type attribute ~s refers to a ~
             complex type definition" type-s))
        resolved))))

(defun copy-of-strips-annotations-p (type-s validation-s)
  "Does an xsl:copy-of with these raw `type'/`validation' strings strip
   the copy's annotations? XSLT 3.0 §25.1: `strip', or NEITHER
   attribute (`if this is not specified, the effect is the same as
   specifying validation=\"strip\"'); preserve keeps them, strict/lax
   and type= re-stamp them. A helper because COMPILE-XSL-INSTRUCTION's
   complexity is ratcheted."
  (and (null type-s)
       (or (null validation-s) (equal validation-s "strip"))))

(defparameter +default-validation-scope+
  '("xsl:element" "xsl:attribute" "xsl:copy" "xsl:copy-of" "xsl:document"
    "xsl:result-document" :literal-result-element)
  "The instructions an in-scope `[xsl:]default-validation' reaches, as the
   REC lists them — every other validating instruction (xsl:source-document,
   xsl:merge-source) acts on its WRITTEN validation alone. xsl:attribute is
   listed and never asks: preserve and strip are one answer for an
   attribute, which has no annotation to keep (EFFECTIVE-VALIDATION-S).
   spec:xslt-30#validation (implements) “The [xsl:]default-validation attribute defines the default value of the validation attribute of all xsl:element, xsl:attribute, xsl:copy, xsl:copy-of, xsl:document, and xsl:result-document instructions, and of the xsl:validation attribute of all literal result elements , appearing within its scope”")

(defun validation-attributes (elem instruction)
  "The validation door: ELEM's `type' and `validation' attributes, read
   ONCE for every validating instruction. INSTRUCTION is the element's
   name (\"xsl:copy\") or :LITERAL-RESULT-ELEMENT, whose spellings are
   `xsl:type' / `xsl:validation' (§25.4).

   Raises XTSE1505 when both are written — on the WRITTEN strings, so
   type= beside a scoped preserve stays legal (import-schema-008) — and
   returns a VALIDATION plist the clause asks through the VALIDATION-*
   readers below. Everything past the exclusivity check is computed when
   a reader asks, at the position in the IR the clause reads it, so the
   order of the clause's other refusals is its own.

   Before 2026-10-01 each of xsl:copy, copy-of, document, element,
   attribute, result-document, source-document, merge-source and the
   literal result element read the pair and wrote this check itself:
   those clauses changed TOGETHER in six commits of COMPILE-XSL-
   INSTRUCTION's history (narrative/clause-churn-2026-10)."
  (let* ((lre-p (eq instruction :literal-result-element))
         (ns (and lre-p +xsl-namespace+))
         (type-s (attr-value elem ns "type"))
         (validation-s (attr-value elem ns "validation")))
    (when (and type-s validation-s)
      (if lre-p
          (xslt-compile-error
            "XTSE1505 — a literal result element must not have both ~
             xsl:type and xsl:validation")
          (xslt-compile-error
            "XTSE1505 — ~a must not have both `type` and `validation`" instruction)))
    (list :elem elem :instruction instruction :type-s type-s :validation-s validation-s)))

(defun validation-type (v)
  "VALIDATION V's type= resolved to a canonical xsd-type (or NIL, or a
   deferred lookup) — RESOLVE-SCHEMA-TYPE-ATTRIBUTE, with XTSE1530's
   simple-type rule when the instruction is xsl:attribute."
  (resolve-schema-type-attribute (getf v :type-s) (getf v :elem)
                                 :attribute-p (equal (getf v :instruction) "xsl:attribute")))

(defun validation-mode (v)
  "VALIDATION V's WRITTEN validation= as :STRICT, :LAX or NIL — the
   assessment it asks for (RESOLVE-VALIDATION-ATTRIBUTE). The in-scope
   default never asks for one: it admits only preserve and strip."
  (resolve-validation-attribute (getf v :validation-s)))

(defun validation-effective (v)
  "The raw validation string VALIDATION V's instruction acts under: for
   an instruction in +DEFAULT-VALIDATION-SCOPE+, EFFECTIVE-VALIDATION-S
   (the written value, nothing beside type=, else the in-scope default);
   for any other, the written value alone."
  (if (member (getf v :instruction) +default-validation-scope+ :test #'equal)
      (effective-validation-s (getf v :elem) (getf v :type-s) (getf v :validation-s))
      (getf v :validation-s)))

(defun validation-preserve-p (v)
  "Does VALIDATION V's instruction act under preserve? Distinct from strip
   and absent, which RESOLVE-VALIDATION-ATTRIBUTE folds together with it to
   NIL: what a constructed node's contained nodes keep (see
   NAV:*CONSTRUCTION-STRIPS-ANNOTATIONS*)."
  (equal (validation-effective v) "preserve"))

(defun validation-strips-p (v)
  "Does a copy under VALIDATION V strip its annotations?
   COPY-OF-STRIPS-ANNOTATIONS-P over the written type= and the effective
   validation."
  (copy-of-strips-annotations-p (getf v :type-s) (validation-effective v)))

(defun validation-keyword (v)
  "VALIDATION V's effective validation as a keyword — :STRICT, :LAX,
   :PRESERVE, :STRIP — or NIL: the spelling the document-level executors
   (EXEC-RESULT-DOCUMENT, xsl:source-document) read. The value space is
   the REC's four; the attribute models admit nothing else."
  (let ((e (validation-effective v)))
    (and e (intern (string-upcase e) :keyword))))

(defun resolve-validation-attribute (validation-s)
  "Resolve VALIDATION-S (the raw `validation`/`xsl:validation`
   attribute string, or NIL) to :STRICT, :LAX, or NIL.

   NIL covers three cases deliberately collapsed together: the
   attribute was absent; it was `strip` (the default — remove type
   annotations, no assessment); or it was `preserve` (keep whatever
   annotation the content already carries, again no assessment). Only
   `strict` and `lax` trigger schema validity assessment at all —
   §25.4.1.1 says so explicitly, and validation-1701's cluster (preserve
   validation of KNOWINGLY-invalid xsi:type content, asserting it
   still succeeds) is a direct test of exactly this: a first version
   of this resolver INTERNED whatever string arrived, so `preserve`
   became the keyword :PRESERVE, which every downstream `(eq mode
   :strict)`-style check treats as 'not strict' and therefore lax —
   wrongly running a validity assessment `preserve` explicitly says
   to skip. Found the same way validation-0107 was: a real regression
   surfacing in the FIRST post-change run, not a mystery."
  (cond
    ((null validation-s) nil)
    ((equal validation-s "strict") :strict)
    ((equal validation-s "lax") :lax)
    (t nil)))

(defun resolve-expose-accept-token (token elem)
  "One xsl:expose/xsl:accept @names TOKEN, normalized against ELEM's
   (the xsl:expose or xsl:accept element itself) in-scope namespaces
   to the same `Q{uri}local` shape COMPONENT-NAME-MATCH-TIER compares
   resolved component names in.

   Replaces EXPAND-URI-QUALIFIED-TOKEN, which ran the resolution
   backwards — rewriting a written `Q{uri}…` token to every PREFIX
   bound to that URI, so it could be compared against component names
   that were themselves still filed AS WRITTEN. Now that RECORD-
   VISIBILITY files every component under its RESOLVED name (see
   RESOLVE-COMPONENT-NAME), the token is the one that needs resolving,
   once, forward, at collection time — the same direction as every
   other reference site.

   `*`, `Q{}*` (no-namespace wildcard), `*:local` (namespace-agnostic)
   and an already-`Q{`-prefixed token (exact or `Q{uri}*`) are already
   in canonical shape and pass through unchanged. `p:*` resolves `p`
   to `Q{uri}*`. An exact `p:local` resolves via RESOLVE-COMPONENT-
   NAME. A bare `local` (no colon) passes through unchanged — it
   matches by local-name-only fallback, see COMPONENT-NAME-MATCH-
   TIER's own docstring for why that looseness is kept rather than
   tightened here."
  (let ((tlen (length token)))
    (cond
      ((equal token "*") token)
      ((equal token "Q{}*") token)
      ((and (> tlen 2) (string= token "*:" :end1 2)) token)
      ((and (> tlen 1) (string= "Q{" token :end2 2))
       (cl-xml-vocabularies/eqname:canonical-eqname token))
      ((and (> tlen 2)
            (char= (char token (1- tlen)) #\*)
            (char= (char token (- tlen 2)) #\:))
       (let* ((prefix (subseq token 0 (- tlen 2)))
              (uri (or (cdr (assoc prefix (element-static-namespace-bindings elem)
                                   :test #'equal))
                       ;; XTSE0280, as for the same NameTest in
                       ;; xsl:strip-space (strip-space-002) and as
                       ;; Saxon reports; expose-927's XTSE0020 is a
                       ;; suite inconsistency, left failing
                       (xslt-compile-error
                        "XTSE0280 — prefix ~s in a names wildcard is not bound" prefix))))
         (format nil "Q{~a}*" uri)))
      ;; %RESOLVE-COMPONENT-NAME, not RESOLVE-COMPONENT-NAME: an
      ;; @names token is a PATTERN, and stays LEXICAL. Its siblings
      ;; above are wildcards that no symbol could represent, and
      ;; COMPONENT-NAME-MATCH-TIER parses the text (`p:*`, `*:local`,
      ;; `f#2`). Resolving to the identity here made the pattern a
      ;; symbol and the tier function tried to POSITION a #\# in it
      ;; (phase B, 2026-08-23).
      ((position #\: token) (%resolve-component-name token elem))
      (t token))))

(defvar *package-library* (make-hash-table :test 'equal)
  "The engine's package library (§3.5.1): package NAME → alist of
   (version . compiled-stylesheet).

   Resolution is by name and version rather than by href, which is
   the whole reason this registry exists — a using package names
   what it wants, and the host says where that lives. The test
   harness registers the catalog's secondary packages here; an
   application registers whatever it ships.")

(defun register-package (compiled &optional name version)
  "Add COMPILED to the library under its own name/version (or the
   supplied overrides). Returns the name it was filed under.

   COMPILED may be an xsl:stylesheet (an implicit package) filed under a
   NAME given here, which the text itself never allows (XSLT 3.0 §3.5
   Packages: an unnamed package `cannot be the target of an
   xsl:use-package declaration'). A package that uses it sees only what it
   declares visibility=\"public\" or \"final\", its named templates and
   modes, and its xsl:params: an undeclared function, variable or
   attribute set stays private to it (RECORD-VISIBILITY; internal record of 2026-12-07)."
  (let ((name (or name (xslt-stylesheet-package-name compiled)))
        (version (or version (xslt-stylesheet-package-version compiled) "1.0")))
    (when name
      (let ((existing (gethash name *package-library*)))
        (setf (gethash name *package-library*)
              (cons (cons version compiled)
                    (remove version existing :key #'car :test #'equal))))
      name)))

(defparameter +refused-package-module-code+ "XTSE3000"
  "The code an xsl:use-package answers when the package it names was offered to the library as a
   file the processor could not retrieve or parse (REGISTER-PACKAGE-FILE) — decided HERE, once
   (decision of 2026-12-08; the reading is with David as 2163). Such a package is one that cannot be
   located: XSLT 3.0 §3.5.2 leaves locating a package, down to whether source code is what is
   located, to the implementation,
   spec:xslt-30#package-dependencies (cites) “This specification does not define how the implementation locates a package given its name and version”
   and gives
   spec:xslt-30#err-XTSE3000 (implements) “It is a static error if no package matching the package name and version specified in an xsl:use-package declaration can be located”.
   XTSE0165 is §3.11.1's, for the resource an xsl:include or xsl:import's URI reference
   identifies; an xsl:use-package has no URI reference.")

(defclass package-file-refusal ()
  ((path :initarg :path :reader package-file-refusal-path
         :documentation "The file REGISTER-PACKAGE-FILE was given.")
   (version :initarg :version :initform nil :reader package-file-refusal-version
            :documentation "The version it was offered as, or NIL: any.")
   (reason :initarg :reason :reader package-file-refusal-reason
           :documentation "Why it was refused, as text: not retrieved, or not well-formed."))
  (:documentation "A library package file REGISTER-PACKAGE-FILE could not retrieve or parse,
   recorded in *PACKAGE-LIBRARY* under the name it was offered as, so the XTSE3000 of an
   xsl:use-package of that name can say which file and why (FIND-PACKAGE-FILE-REFUSAL)."))

(define-condition package-file-compile-error (error)
  ((path :initarg :path :reader package-file-compile-error-path)
   (declared-name :initarg :declared-name :initform nil
                  :reader package-file-compile-error-declared-name)
   (condition :initarg :condition :reader package-file-compile-error-condition))
  (:report (lambda (c stream)
             ;; the compiler's own text, so its code reads as it did
             (princ (package-file-compile-error-condition c) stream)))
  (:documentation "A library package file REGISTER-PACKAGE-FILE parsed but could not compile:
   nothing is registered, and the compiler's CONDITION is the package's own error, with the file
   and the name the package declares (the name a host files that error under)."))

(defun find-package-file-refusal (name &optional version)
  "The PACKAGE-FILE-REFUSAL recorded in *PACKAGE-LIBRARY* for a file offered as package NAME at
   a version VERSION (a range, as xsl:use-package's) admits, or NIL. It is kept beside the
   library's entries under the key (:REFUSED NAME), so a host that rebinds the library rebinds
   its refusals with it."
  (let ((refusal (gethash (list :refused name) *package-library*)))
    (when (and refusal
               (or (null (package-file-refusal-version refusal))
                   (package-version-matches-p version (package-file-refusal-version refusal))))
      refusal)))

(defun %record-package-file-refusal (name version path reason)
  "Record that the file PATH, offered as package NAME at VERSION, was refused for REASON — when
   NAME is given: a file that does not parse declares no name of its own. Answers the refusal."
  (let ((refusal (make-instance 'package-file-refusal :path path :version version :reason reason)))
    (when name
      (setf (gethash (list :refused name) *package-library*) refusal))
    refusal))

(defun register-package-file (path &key name version)
  "The engine's door for a library package's FILE at PATH (internal record of 2026-12-08, decision of 2026-12-08): parse it,
   compile it and REGISTER-PACKAGE it under its own declared name and version, and under NAME
   and VERSION too when the host gives them (a host's catalogue may file a package under other
   values than it declares). Answers (values NAME-FILED-UNDER COMPILED).

   A file the processor cannot retrieve (absent, unreadable) or parse (not well-formed XML) is
   a package that cannot be located: it is left UNREGISTERED and the refusal is recorded under
   NAME (%RECORD-PACKAGE-FILE-REFUSAL), so a later xsl:use-package of NAME answers
   +REFUSED-PACKAGE-MODULE-CODE+ naming the file and the reason (PROCESS-USE-PACKAGE); the door
   answers (values NIL REFUSAL). No XTSE0165 note: that code is §3.11.1's, for an include or
   import's URI reference, and this is not the principal module's door (PARSE-STYLESHEET-FILE).
   A file that parses but does not compile registers nothing and signals
   PACKAGE-FILE-COMPILE-ERROR, the compiler's condition kept as the package's own error.
   A good registration clears a refusal recorded for its names; registering a name and version
   again replaces the earlier package (REGISTER-PACKAGE)."
  (flet ((refuse (reason c)
           (return-from register-package-file
             (values nil (%record-package-file-refusal
                          name version path (format nil "~a: ~a" reason c))))))
    (let* ((doc (handler-case (nav:parse-file-with-base-uri path)
                  (file-error (c) (refuse "it cannot be retrieved" c))
                  (nav:scaffold-error (c) (refuse "it is not well-formed XML" c))))
           (root (nav:document-element doc))
           ;; not a discharge: the compiler's error is signalled on, kept as the cause
           (compiled (handler-bind ((error (lambda (c)
                                             (error 'package-file-compile-error
                                                    :path path :condition c
                                                    :declared-name (and root (attr-value root nil "name"))))))
                       (compile-stylesheet doc)))
           (own (register-package compiled))
           (filed (if name (register-package compiled name version) own)))
      (dolist (n (list own name))
        (when n (remhash (list :refused n) *package-library*)))
      (values filed compiled))))

(defun private-use-char-p (c)
  "Is C in a Unicode Private Use Area? (BMP, plane 15, plane 16.)"
  (let ((n (char-code c)))
    (or (<= #xE000 n #xF8FF)
        (<= #xF0000 n #xFFFFD)
        (<= #x100000 n #x10FFFD))))

(defun valid-package-version-p (version)
  "Is VERSION a well-formed package-version (§3.5.1)? A malformed one
   is XTSE0020 — an invalid ATTRIBUTE VALUE.

   This validates a package's OWN declared version. The RANGE grammar
   used by xsl:use-package/@package-version is a different (larger)
   language — `*`, `+`, `to`, comma alternatives — and lives in
   VALID-PACKAGE-VERSION-RANGE-P.

   The grammar was derived from the suite rather than recalled, and
   two of its rules are only visible in the corpus:

     - A part beginning with a DIGIT must be all digits. Without that
       rule `34E9` (case 906, XTSE0020) parses as a perfectly good
       name-part, while `invalid` (case 007) must stay VALID — so
       \"has no digits\" cannot be the discriminator; \"starts numeric
       then isn't\" is.

     - A name-part admits almost anything. Case 005 declares a 1012-
       character name-part spanning Lo/Lm/Nl/No/Mn/Mc/Pd/Ps/Pe/Po/Sk/So
       — and unassigned code points — VALID. Case 902 is that same
       string plus seven PRIVATE USE characters (U+F00DC..U+F00E2) and
       is XTSE0020. Private use is the ONLY class separating the pair,
       so it is the only class excluded here. Anything stricter fails
       005; anything looser fails 902.

   Parts are separated by `.` or `-` and none may be empty, which is
   what rejects `1.`, `34..99`, `-5`, `1.-0-invalid` and \"\"."
  (and (stringp version)
       (let ((v (string-trim '(#\Space #\Tab #\Newline #\Return) version)))
         (and (plusp (length v))
              (not (find (char v 0) ".-"))
              (not (find (char v (1- (length v))) ".-"))
              (let ((parts '()) (start 0))
                (dotimes (i (length v))
                  (when (find (char v i) ".-")
                    (push (subseq v start i) parts)
                    (setf start (1+ i))))
                (push (subseq v start) parts)
                (every (lambda (p)
                         (and (plusp (length p))
                              (if (digit-char-p (char p 0))
                                  (every #'digit-char-p p)
                                  (notany #'private-use-char-p p))))
                       parts))))))

(defun split-package-version (version)
  "A package version as its comparable parts: (integers... . suffix).
   §3.5.1 — dot-separated numeric components with an optional
   `-suffix`. \"2.0.0-alpha\" → ((2 0 0) . \"alpha\")."
  (let* ((dash (position #\- version))
         (numeric (subseq version 0 (or dash (length version))))
         (suffix (if dash (subseq version (1+ dash)) "")))
    (cons (loop for part in (split-on-dots numeric)
                collect (or (parse-integer part :junk-allowed t) 0))
          suffix)))

(defun split-on-dots (s)
  (loop with start = 0
        for dot = (position #\. s :start start)
        collect (subseq s start dot)
        while dot do (setf start (1+ dot))))

(defun package-version<= (a b)
  "Order two versions by numeric components then suffix. A version
   WITHOUT a suffix sorts AFTER one with (2.0.0-alpha precedes
   2.0.0), which is the release convention §3.5.1 follows."
  (let ((pa (split-package-version a)) (pb (split-package-version b)))
    (loop for x in (car pa) for y in (car pb)
          do (cond ((< x y) (return-from package-version<= t))
                   ((> x y) (return-from package-version<= nil))))
    (let ((la (length (car pa))) (lb (length (car pb))))
      (cond ((< la lb) (return-from package-version<= t))
            ((> la lb) (return-from package-version<= nil))))
    (let ((sa (cdr pa)) (sb (cdr pb)))
      (cond ((equal sa sb) t)
            ((string= sa "") nil)          ; no suffix is the later
            ((string= sb "") t)
            (t (string<= sa sb))))))

(defun package-version-equal-p (a b)
  "Component-wise version equality with MISSING COMPONENTS TREATED AS
   ZERO (§3.5.1): 1, 1.0 and 1.0.0 are the same version, which the
   suite asks about directly — a library registered at 1.0 must
   answer a request for 1.0.0. String equality got 11 of the 13
   package-version failures wrong on exactly this."
  (let ((pa (split-package-version a)) (pb (split-package-version b)))
    (and (equal (cdr pa) (cdr pb))
         (loop for i from 0 below (max (length (car pa)) (length (car pb)))
               always (= (or (nth i (car pa)) 0) (or (nth i (car pb)) 0))))))

(defun package-version-syntax-p (v)
  "Is V syntactically one version of a package-version range (§3.5.1)?
   VALID-PACKAGE-VERSION-RANGE-P's per-version test."
             ;; §3.5.1: a NUMERIC part of dotted components, then an
             ;; optional `-' and a NAME part — which may itself hold dots
             ;; and dashes, so the split is at the FIRST dash, not at
             ;; every dot (use-package-209's `2.0.0-arable-environment.27';
             ;; split on dots first, `0-arable-environment' read as one
             ;; component whose suffix held a dash). A name part is
             ;; NCName characters: `alpha:beta' is not one (case 291).
             (let* ((v (string-trim " " v))
                    (dash (position #\- v))
                    (numeric (subseq v 0 (or dash (length v))))
                    (name (and dash (subseq v (1+ dash)))))
               (and (plusp (length numeric))
                    (loop for part in (split-on-dots numeric)
                          always (or (equal part "*")
                                     (and (plusp (length part)) (every #'digit-char-p part))))
                    (or (null name)
                        (and (plusp (length name))
                             (every (lambda (c) (or (alphanumericp c) (find c "_.-"))) name))))))

(defun valid-package-version-range-p (range)
  "Is RANGE syntactically a version range (§3.5.1)? Malformed ranges
   are XTSE0020 — an invalid ATTRIBUTE VALUE — not \"no such
   package\", which is what the suite asks for with `TotallyInvalid`,
   `-3.6`, `-alpha` and `2.0.0-alpha:beta`. A component is digits,
   optionally followed by `-suffix`; `*` stands alone or ends a
   dotted prefix; `+` ends a version; `to` separates two."
  (flet ((version-ok (v) (package-version-syntax-p v)))
    (let ((range (string-trim " " (or range "*"))))
      (or (string= range "*")
          (every (lambda (alternative)
                   (let ((alt (string-trim " " alternative)))
                     (cond
                       ((string= alt "*") t)
                       ((and (>= (length alt) 3) (string= (subseq alt 0 3) "to "))
                        (version-ok (subseq alt 3)))
                       ((search " to " alt)
                        (let ((at (search " to " alt)))
                          (and (version-ok (subseq alt 0 at))
                               (version-ok (subseq alt (+ at 4))))))
                       ((and (> (length alt) 1)
                             (char= (char alt (1- (length alt))) #\+))
                        (version-ok (subseq alt 0 (1- (length alt)))))
                       (t (version-ok alt)))))
                 (split-on-commas range))))))

(defun package-version-matches-p (range version)
  "Does VERSION satisfy RANGE (§3.5.1)? RANGE is a comma-separated
   list of alternatives, each one of:

     *              any version
     1.0.*          any version whose components start 1.0
     1.5+           1.5 or later
     1.5 to 2.5     inclusive interval
     to 1.5         up to and including
     1.0.0          exactly

   Written from the forms the suite actually uses, counted first —
   `-3.6` and `-alpha` appear too and are exact matches on a
   suffix-only version, which the exact branch already handles."
  (let ((range (string-trim " " (or range "*"))))
    (when (string= range "") (return-from package-version-matches-p nil))
    (some
     (lambda (alternative)
       (let ((alt (string-trim " " alternative)))
         (cond
           ((string= alt "*") t)
           ((and (> (length alt) 2) (string= (subseq alt (- (length alt) 2)) ".*"))
            (let ((prefix (subseq alt 0 (- (length alt) 1))))   ; keep the dot
              (or (string= version (subseq prefix 0 (1- (length prefix))))
                  (and (>= (length version) (length prefix))
                       (string= (subseq version 0 (length prefix)) prefix)))))
           ((and (> (length alt) 1) (char= (char alt (1- (length alt))) #\+))
            (package-version<= (subseq alt 0 (1- (length alt))) version))
           ((and (>= (length alt) 3) (string= (subseq alt 0 3) "to "))
            (package-version<= version (string-trim " " (subseq alt 3))))
           ((search " to " alt)
            (let* ((at (search " to " alt))
                   (low (string-trim " " (subseq alt 0 at)))
                   (high (string-trim " " (subseq alt (+ at 4)))))
              (and (package-version<= low version)
                   (package-version<= version high))))
           (t (package-version-equal-p alt version)))))
     (split-on-commas range))))

(defun split-on-commas (s)
  (loop with start = 0
        for comma = (position #\, s :start start)
        collect (subseq s start comma)
        while comma do (setf start (1+ comma))))

(defun find-package-in-library (name version)
  "The compiled package NAME at a version satisfying VERSION
   (§3.5.1 ranges), or NIL. Several registered versions may match;
   the HIGHEST wins, which is what `1.0.*` means to ask for."
  (let ((candidates
          (remove-if-not (lambda (entry)
                           (package-version-matches-p version (car entry)))
                         (gethash name *package-library*))))
    (when candidates
      (cdr (first (sort (copy-list candidates)
                        (lambda (a b) (package-version<= (car b) (car a)))))))))

(defun component-visible-across-boundary-p (visibility)
  "May a component with VISIBILITY be used by another package?
   §3.5.2: public, final and abstract cross; private and hidden do
   not. NIL (undeclared) is PRIVATE — the spec\'s default, and the
   reason this is a lookup rather than an assumption."
  (member visibility '(:public :final :abstract)))

(defun component-crosses-into-user-p (used-visibility accepted)
  "Does a component of a used package, USED-VISIBILITY there and ACCEPTED
   by the governing xsl:accept (NIL when no rule matched), become a
   component the using package can reference? Public and final ones do
   unless accepted as hidden; private and hidden ones never do; an
   ABSTRACT one only when accepted as abstract.
   spec:xslt-30#accepting-components (implements) “Components that are abstract in the used package Q become hidden in the using package P”
   — the hidden option being \"the default if P does not explicitly accept
   or override the component\" (XSLT 3.0 §3.5.3.2 Accepting Components).
   An override is the using package's own declaration, not a crossing.
   Until internal record of 2026-12-06 an abstract component crossed whatever the accept and
   was filed private, so the using package could call it (XTDE3052 where
   XPST0017 is due) and it collided with a homonym of its own (XTSE3050;
   s1-cells.txt F12, H-*)."
  (case used-visibility
    ((:public :final) (not (eq accepted :hidden)))
    (:abstract (eq accepted :abstract))
    (t nil)))

(defun parse-visibility-value (text where)
  "The visibility keyword TEXT names, or NIL for an absent attribute, read
   where WHERE says: :DECLARATION (xsl:function, xsl:template, xsl:variable,
   xsl:attribute-set — RECORD-VISIBILITY), :EXPOSE (xsl:expose) or :ACCEPT
   (xsl:accept). TEXT that is present but not one the element's syntax
   admits is XTSE0020 (XSLT 3.0 §2.2 Notation: `a value that is not one of
   the permitted values for that attribute').
   spec:xslt-30#visibility (implements) “The value is one of private, public, abstract, or final (never hidden)”
   for a declaration, and xsl:expose's syntax there is `visibility =
   \"public\" | \"private\" | \"final\" | \"abstract\"'; only xsl:accept's
   (XSLT 3.0 §3.5.3.2 Accepting Components) adds \"hidden\". xsl:mode's
   narrower set (no abstract) is PROCESS-MODE's. Until internal record of 2026-12-06
   (2026-12-06, decision of 2026-12-06; internal record of 2026-12-06's F3) hidden was taken wherever
   it was read, so a declaration or an xsl:expose naming it compiled."
  (check-type where (member :declaration :expose :accept))
  (cond ((null text) nil)
        ((equal text "public") :public)
        ((equal text "private") :private)
        ((equal text "final") :final)
        ((equal text "abstract") :abstract)
        ((and (equal text "hidden") (eq where :accept)) :hidden)
        (t (xslt-compile-error
            "XTSE0020 — ~:[visibility must be public, private, final or abstract ~
             on ~:[a declaration~;xsl:expose~] (never hidden: XSLT 3.0 §3.5.3.1)~;~
             xsl:accept/@visibility must be public, private, final, abstract or hidden~*~]; ~
             got ~s"
            (eq where :accept) (eq where :expose) text))))

(defparameter +conflict-exempt-component-names+ '("#match" "#default" "#unnamed")
  "Synthetic bucket names RECORD-VISIBILITY files that are NOT
   symbolic identities and must never take part in XTSE3050's
   homonym test. `#match` is the placeholder every match-only
   template rule is filed under (they have no name at all, so every
   one of them collapses to this single key); `#default`/`#unnamed`
   name the unnamed mode, which §3.5.3 places outside the
   visibility machinery entirely and which every package has one of.
   Counting either as a homonym would make almost any two packages
   conflict.")

(defun render-component-key (key)
  "A component-table KEY as the `kind|name` text every message that
   names a component has always shown. The key is a cons since
   EQNAME:COMPONENT-KEY; the NAME half may be a string today and a
   symbol after the resolvers move, so it goes through NAME-STRING."
  (if (consp key)
      (format nil "~a|~a" (car key)
              (cl-xml-vocabularies/eqname:name-string
                (if (consp (cdr key)) (second key) (cdr key))))
      (princ-to-string key)))

(defun component-key-name (key)
  "The NAME of a component-table KEY: COMPONENT-KEY makes (KIND . NAME)
   for a kind named alone and (KIND NAME ARITY) for a function, so a
   reader walking a table (MAPHASH) takes the name apart here rather than
   with CDR, which answers (NAME ARITY) for a function key."
  (if (consp (cdr key)) (second key) (cdr key)))

(defun component-key-arity (key)
  "The ARITY of a component-table KEY, or NIL for a kind named alone —
   see COMPONENT-KEY-NAME."
  (and (consp (cdr key)) (third key)))

(defun record-component-source (state kind name source &optional arity)
  "Note that SOURCE contributes a component named KIND|NAME (and ARITY,
   for a function) to the package being compiled. See COMPILE-STATE's
   COMPONENT-SOURCES. Keyed by the symbolic identifier, the arity
   included (XSLT 3.0 §3.5.3 Named Components in Packages: \"Two
   components are said to be homonymous if they have the same symbolic
   identifier\"); by name alone (until internal record of 2026-12-05) a local f#1 beside an
   accepted f#2 was XTSE3050 (s1-cells.txt F7)."
  (unless (member name +conflict-exempt-component-names+ :test #'equal)
    (pushnew source (gethash (cl-xml-vocabularies/eqname:component-key kind name arity)
                             (compile-state-component-sources state)))))

(defun check-component-conflicts (state)
  "XTSE3050 — 'it is a static error if the xsl:use-package elements in
   a package manifest cause two or more homonymous components to be
   accepted with a visibility other than hidden'.

   The REC resolves the three pairings differently, and the source
   markers are what tell them apart:

   - two components BOTH DECLARED IN THIS PACKAGE — 'resolved by the
     rules relating to import precedence', NOT an error. Every local
     declaration files the single marker :LOCAL, so an xsl:include /
     xsl:import pair redeclaring one name collapses to one source and
     never trips this.
   - a local declaration AND an accepted component — error. Two
     markers (:LOCAL plus the used package).
   - two components accepted from DIFFERENT used packages — error.
     Two distinct used-package markers (accept-020: accept-A and
     accept-B each declare a bare `v1` and each expose it public).

   :OVERRIDE is excluded from the count entirely. An xsl:override
   child is the SANCTIONED way to replace an accepted component, so
   it necessarily coexists with the very component it overrides; the
   REC says as much ('there is no conflict, however, if a component
   declared within xsl:override also matches a wildcard in an
   xsl:accept element'). It is still recorded rather than dropped
   because override-f-020 needs the distinction visible: that package
   overrides `p:f` AND separately declares a top-level `p:f`, so it
   holds :OVERRIDE, :LOCAL and the used package. The :OVERRIDE/:LOCAL
   pair is XTSE3055 — 'a component declaration appearing as a child of
   xsl:override is homonymous with any other declaration in the using
   package, regardless of import precedence' — raised before XTSE3050,
   whose condition (two components ACCEPTED) that case does not meet
   (decision of 2026-12-10; for functions it was XTSE3050 until then)."
  (let ((conflicts '())
        (override-homonyms '()))
    (maphash (lambda (key sources)
               (let ((real (remove :override sources)))
                 (when (> (length real) 1)
                   (push key conflicts))
                 ;; XTSE3055, the SPECIFIC statement of one pairing: an
                 ;; xsl:override child homonymous with a declaration of
                 ;; the using package (error-3055a; SaxonJ-HE 13.0),
                 ;; functions too since decision of 2026-12-10 (internal record of 2026-12-10):
                 ;; override-f-020 is this shape word for word, and the
                 ;; suite, which accepts only XTSE0770 or XTSE3050 there
                 ;; (Saxon: XTSE0770), is booked :spec-correct.
                 (when (and (member :override sources)
                            (member :local sources))
                   (push key override-homonyms))))
             (compile-state-component-sources state))
    (when override-homonyms
      (xslt-compile-error
        "XTSE3055 — ~{~a~^, ~} declared both in xsl:override and ~
         elsewhere in the using package"
        (sort (mapcar #'render-component-key override-homonyms) #'string<)))
    (when conflicts
      (xslt-compile-error
        "XTSE3050 — ~{~a~^, ~} declared or accepted from more than one ~
         source; a component's symbolic identity must be unambiguous ~
         within a package"
        ;; Render each (KIND . NAME) key as the `kind|name` the message
        ;; has always shown, THEN sort — the keys are conses now and
        ;; STRING< cannot order them.
        (sort (mapcar #'render-component-key conflicts) #'string<)))))

(defun record-visibility (state kind name elem &optional arity source)
  "File ELEM\'s @visibility for the component KIND|NAME.

   Absent defaults to :PRIVATE inside a genuine `<xsl:package>`
   (§3.5.2 as written — 'otherwise, private'), but :PUBLIC when the
   compile's root is an ordinary xsl:stylesheet/xsl:transform. An
   ordinary stylesheet is an IMPLICIT single-component package by
   §3.7, and confirmed empirically against the XSLT30TS corpus rather
   than found stated in one place in the flattened REC text: compare
   package-001b.xsl (an explicit xsl:package, an unmarked
   xsl:initial-template, XTDE0040 expected — private) against use-
   package-174c.xsl (a plain xsl:stylesheet, the identical unmarked
   xsl:initial-template, expected to RUN — public); the same split
   repeats for xsl:mode across package-001c/xsl:package (private,
   XTDE0045) and package-001h/xsl:stylesheet (public, usable as the
   initial mode) — two independently-authored WG cases, two component
   kinds, one consistent rule. Without this split, adding the
   entry-point visibility check this exists for (XTDE0040/XTDE0045)
   broke every implicit-package stylesheet's default entry-point
   convention — caught by package-001h flipping to a hard ERR on the
   very first post-change measurement.

   That public default is for the ENTRY POINTS — templates and modes, the
   two kinds the implicit package's expansion exposes (XSLT 3.0 §3.5
   Packages: `all the named templates and modes declared in the package are
   made public') — and for item types. An undeclared FUNCTION, VARIABLE or
   ATTRIBUTE SET of an implicit package is :PRIVATE, as the expansion
   leaves it (XSLT 3.0 §3.5.3.1 Visibility of Components: `Otherwise,
   private'); an xsl:param, even an overriding one, stays public. No
   reader of the top-level package's own table asks those three kinds
   public-or-private, so the only reader is a USING package's
   (PROCESS-USE-PACKAGE and the override checks), reached when an API
   caller registers a compiled xsl:stylesheet as a library
   (REGISTER-PACKAGE) — which the text cannot do (XSLT 3.0 §3.5 Packages:
   an unnamed package `cannot be the target of an xsl:use-package
   declaration'). Until internal record of 2026-12-07 such a library exposed every undeclared
   function, variable and attribute set (internal record of 2026-12-07 s1-cells.txt
   V-use-registered-stylesheet-undeclared, R-variable-undeclared,
   R-attribute-set-undeclared).

   Recorded EXPLICITLY (the resolved default, not just the absence)
   rather than left to a caller-side default so that xsl:expose,
   which rewrites these entries, has something to rewrite.

   The DECLARED value (nil when the attribute is absent) is filed
   separately as well. RESOLVE-EXPOSED-VISIBILITY needs to tell
   \"declared private\" from \"defaulted to private\": the former is
   §3.5.3 @tier-three-outranks-wildcard tier 3 and outranks a wildcard xsl:expose, the latter is
   tier 6 and loses to every tier above it. Collapsing both to
   :private here — which this function used to do, being the only
   consumer at the time — makes that distinction unrecoverable.

   ARITY (functions only) is part of a function's symbolic identifier
   (XSLT 3.0 §3.5.3 Named Components in Packages: \"and in the case of
   stylesheet functions, the arity\"; spec:xslt-40#named-components
   “Named Components in Packages”: \"the upper bound of the arity range\", which is the
   parameter count every caller passes). It is filed on the COMPONENT
   LIST, the declared-visibility table AND the resolved VISIBILITY
   table: every key is COMPONENT-KEY's (KIND NAME ARITY) for a function
   and (KIND . NAME) for the kinds named alone, and every reader asks
   with the same key (COMPONENT-KEY-NAME / COMPONENT-KEY-ARITY take one
   apart). override-f-026a declares g:transitive-closure at arity 1
   (public) and arity 2 (private). Until internal record of 2026-12-05 the resolved table
   was keyed by name alone, so two arities shared one entry and the
   last declared answered for both: a public f#1 beside a later private
   f#2 did not cross a package boundary, an override of f#1 beside a
   final f#2 was XTSE3060 (internal record of 2026-12-05 s1-cells.txt F1-F21)."
  (let* ((text (attr-value elem nil "visibility"))
         (declared (parse-visibility-value text :declaration))
         (key (cl-xml-vocabularies/eqname:component-key kind name arity))
         (declared-key key))
    (pushnew (list kind name arity) (compile-state-components state)
             :test #'equal)
    ;; an overriding xsl:param, which no xsl:expose matches
    ;; (RESOLVE-EXPOSED-VISIBILITY; internal record of 2026-12-07, decision of 2026-12-07)
    (when (xsl-element-p elem "param")
      (setf (gethash key (compile-state-param-components state)) t))
    (record-component-source state kind name (or source :local) arity)
    (when declared
      (setf (gethash declared-key (compile-state-declared-visibility state))
            declared))
    (setf (gethash key (compile-state-visibility state))
          (or declared
              (cond
                ;; an xsl:param — here, an overriding one (OVERRIDE-GLOBAL) —
                ;; is public in ANY package, as a package's own xsl:param is
                ;; (RECORD-STYLESHEET-PARAM-COMPONENT): XSLT 3.0 §3.5.3.1
                ;; Visibility of Components, `The visibility of a variable
                ;; declared using an xsl:param element is always public';
                ;; XSLT 3.0 §3.5.3.3 Overriding Components from a Used
                ;; Package, `or private if this is absent, except in the case
                ;; of xsl:param, which is implicitly public'. Until internal record of 2026-12-07
                ;; (decision of 2026-12-07) only an implicit package's was, and an
                ;; explicit package's override was private: a third package
                ;; could neither read nor override it (internal record of 2026-12-07
                ;; s1-cells.txt P2, P3, P9, P10)
                ((xsl-element-p elem "param") :public)
                ((or (compile-state-explicit-package-p state)
                     (member kind '("function" "variable" "attribute-set") :test #'equal))
                 :private)
                (t :public))))))

(defun accepted-visibility-permitted-p (accepted used)
  "§3.5.3.2's @relationship-of-accepted-visibility \"Relationship of Accepted Visibility to Visibility in
   the Used Package\" table, transcribed from the REC's own table
   markup — rows the visibility an xsl:accept ASSIGNS, columns the
   component's visibility in the USED package, N/P entries NIL:

                | public  private  final    abstract   (in used package)
       public   | public  N/P      N/P      N/P
       private  | private N/P      private  N/P
       final    | final   N/P      final    N/P
       abstract | N/P     N/P      N/P      abstract
       hidden   | hidden  N/P      hidden   hidden
      (accepted)

   The `private` COLUMN is entirely N/P — a private component of the
   used package is not accessible to accept at all. `hidden` is the
   one row that can take an abstract component, which is how a using
   package declines to supply an implementation (§3.5.3.2's @three-cases three
   options for an abstract component).

   The MIRROR of EXPOSED-VISIBILITY-PERMITTED-P, and deliberately a
   separate table rather than a shared one: the two differ in real
   entries (accept permits public→private and public→final, expose
   does not permit private→final), so folding them together would
   have to encode the difference anyway."
  (case accepted
    (:public   (eq used :public))
    (:private  (and (member used '(:public :final)) t))
    (:final    (and (member used '(:public :final)) t))
    (:abstract (eq used :abstract))
    (:hidden   (and (member used '(:public :final :abstract)) t))
    (t t)))

(defun parse-accept-rules (use-package-elem)
  "The xsl:accept children as (component TOKENS visibility) triples.
   §3.5.4 — each says what THIS package re-exports of what it took.

   TOKENS is the already-split, already-RESOLVED list (RESOLVE-
   EXPOSE-ACCEPT-TOKEN, against each xsl:accept CHILD's own in-scope
   bindings — the USING package's, which is what an accept token's
   prefixes are written in), matching PROCESS-EXPOSE's rule shape so
   both sides of the mirror carry the same structure. It used to be
   the raw `names` string with MATCHING-ACCEPT-RULE splitting on
   demand; XTSE3030 has to ask about each token individually (which
   ones claimed nothing), so the split moved here.

   Each xsl:accept is a *STATIC-ERROR-POLICY* :ALL boundary: a broken
   one is recorded and DROPPED, and the use-package goes on without it
   — as SaxonJ-HE 13.0 does, which is how it reaches the conflict
   package-022err is about (XTSE0020, then XTSE3050). Under :FIRST the
   boundary is its body."
  (loop for child in (nav:child-nodes use-package-elem)
        for rule = (and (xsl-element-p child "accept")
                        (with-static-error-boundary (child nil)
                          (check-expose-accept-syntax child "accept")
                          (when (equal (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                    (or (attr-value child nil "component") "")) "*")
                            ;; §3.5.3.2 [XTSE3032]: component="*" with a names token
                            ;; that is not a wildcard (accept-023's `*' / `v1')
                            (dolist (tok (split-whitespace (or (attr-value child nil "names") "*")))
                              (unless (find #\* tok)
                                (xslt-compile-error
                                  "XTSE3032 — xsl:accept component=\"*\" names ~s, which is not a wildcard"
                                  tok))))
                          (list (string-trim '(#\Space #\Tab #\Newline #\Return)
                                             (or (attr-value child nil "component") "*"))
                                (mapcar (lambda (tok) (resolve-expose-accept-token tok child))
                                        (split-whitespace
                                          (or (attr-value child nil "names") "*")))
                                ;; xsl:accept's syntax admits hidden
                                ;; (PARSE-VISIBILITY-VALUE's :ACCEPT); absent,
                                ;; private as before
                                (or (parse-visibility-value
                                     (attr-value child nil "visibility") :accept)
                                    :private))))
        when rule collect rule))

(defun component-name-match-tier (pattern name &optional arity)
  "Does one @names token PATTERN match component NAME, and if so at
   which §3.5.3 PRECEDENCE TIER — :EXPLICIT (an exact EQName or
   NamedFunctionRef), :PARTIAL-WILDCARD (`p:*`, `*:local`, `Q{}*` —
   one half of the name wild), :FULL-WILDCARD (`*`), or NIL for no
   match.

   The tier is the whole point for xsl:expose, whose rule is not
   \"last declaration wins\" but a strict ordering in which an
   explicit-name match outranks the component's own @visibility,
   which in turn outranks any wildcard match. xsl:accept uses the SAME
   ordering (§3.5.3.2: \"the same as the rules for the xsl:expose
   element\"), through MATCHING-ACCEPT-RULE; this said until 2026-09-26
   that accept asked only yes/no, and accept-009/010 were passing by an
   accident that stopped once a hidden acceptance took effect.
   ACCEPT-NAME-MATCHES-P is this function with the tier discarded, for
   the yes/no questions, so the surfaces cannot drift in what they
   consider a match.

   An arity suffix (`f#2`) is honoured when ARITY is supplied and
   ignored otherwise. §10.3 makes name AND arity the identity of a
   function component, and override-f-026a declares
   g:transitive-closure at both arity 1 (public) and arity 2
   (private) precisely so that `names=\"g:transitive-closure#1\"`
   picks out one of them. xsl:accept offers the arity too since
   internal record of 2026-12-05 (MATCHING-ACCEPT-RULE, ACCEPTED-VISIBILITIES: `p:f#3'
   claimed p:f#1 and so was no XTSE3030, s1-cells.txt F18); a caller
   with no arity to offer gets the name-only match.

   ▶ Both PATTERN and NAME are RESOLVED here, not written — PATTERN by
   RESOLVE-EXPOSE-ACCEPT-TOKEN at collection time (PROCESS-EXPOSE /
   PARSE-ACCEPT-RULES), NAME by RECORD-VISIBILITY's own callers (see
   RESOLVE-COMPONENT-NAME). `p:*` and `q:*` bound to the same
   namespace now compare equal by that namespace, not by prefix
   spelling — this function used to compare written prefixes, which
   is what made a package boundary (each side free to choose its own
   prefix for the same namespace) the exact case this broke on."
  ;; NAME is a component identity — a SYMBOL since phase B, except
  ;; for the synthetic bucket names (`#match`, `#default`) which are
  ;; strings by construction and match nothing here. PATTERN is a
  ;; lexical @names token, pre-resolved to `Q{uri}local` form by the
  ;; caller, so it stays text.
  (let* ((hash (position #\# pattern))
         (want-arity (when hash
                       (ignore-errors
                         (parse-integer pattern :start (1+ hash)))))
         (pattern (if hash (subseq pattern 0 hash) pattern))
         (name-uri (if (symbolp name)
                       (and name (cl-xml-vocabularies/eqname:name-uri name))
                       (let ((c (and (> (length name) 2)
                                     (string= "Q{" name :end2 2)
                                     (position #\} name))))
                         (and c (subseq name 2 c)))))
         (name-local (cond ((null name) "")
                           ((symbolp name) (symbol-name name))
                           (t (let ((c (and (> (length name) 2)
                                            (string= "Q{" name :end2 2)
                                            (position #\} name))))
                                (if c (subseq name (1+ c)) name)))))
         (name (if (symbolp name)
                   (and name (cl-xml-vocabularies/eqname:name-string name))
                   name))
         (plen (length pattern)))
    ;; An arity-qualified token cannot claim a component of another
    ;; arity — the whole point of writing the suffix.
    (when (and want-arity arity (/= want-arity arity))
      (return-from component-name-match-tier nil))
    (cond
      ((equal pattern "*") :full-wildcard)
      ;; `Q{}*` — no namespace. A canonical component name spells
      ;; that `Q{}local` (rung 3 phase 3), so NAME-URI is "" rather
      ;; than NIL; before phase 3 a bare name had no Q{ at all and
      ;; NAME-URI was NIL. Both must match, and only an empty URI
      ;; may: `(null name-uri)` alone silently stopped every Q{}*
      ;; expose/accept from matching — use-package fell 39 -> 21 and
      ;; accept 30 -> 21 in sets the gate does not ratchet (review,
      ;; 2026-08-22).
      ((equal pattern "Q{}*")
       (and (or (null name-uri) (equal name-uri "")) :partial-wildcard))
      ;; `*:local` — any namespace, this local name.
      ((and (> plen 2) (string= pattern "*:" :end1 2))
       (and (equal (subseq pattern 2) name-local) :partial-wildcard))
      ;; `Q{uri}*` — this namespace (resolved from a written `p:*` at
      ;; collection time, or written directly), any local name.
      ((and (> plen 1) (string= "Q{" pattern :end2 2)
            (char= (char pattern (1- plen)) #\*)
            (let ((close (position #\} pattern))) (and close (= close (- plen 2)))))
       (and (equal (subseq pattern 2 (- plen 2)) name-uri) :partial-wildcard))
      ;; Exact. The bare-local fallback is the pre-existing accept
      ;; behaviour, kept deliberately: tightening it to a true
      ;; no-namespace comparison is a separate, measurable change.
      ((or (equal pattern name) (equal pattern name-local)) :explicit)
      (t nil))))

(defun accept-name-matches-p (pattern name)
  "One token of xsl:accept/@names against a component name — the
   yes/no question, which is COMPONENT-NAME-MATCH-TIER with the tier
   discarded."
  (and (component-name-match-tier pattern name) t))

(defun names-wildcard-token-p (base)
  "Is BASE a names wildcard: `*', `*:local', `prefix:*' or `Q{uri}*'?"
  (let ((tlen (length base)))
    (or (equal base "*")
        (and (> tlen 2) (string= "*:" base :end2 2)
             (cl-xml-vocabularies/xml-names:ncname-p (subseq base 2)))
        (and (> tlen 2) (string= ":*" base :start2 (- tlen 2))
             (cl-xml-vocabularies/xml-names:ncname-p (subseq base 0 (- tlen 2))))
        (and (> tlen 3) (string= "Q{" base :end2 2) (string= "}*" base :start2 (- tlen 2))))))

(defun names-eqname-token-p (base)
  "Is BASE an EQName: `local', `prefix:local' or `Q{uri}local'?"
  (let ((close (and (> (length base) 2) (string= "Q{" base :end2 2) (position #\} base)))
        (colon (position #\: base)))
    (cond (close (cl-xml-vocabularies/xml-names:ncname-p (subseq base (1+ close))))
          (colon (and (cl-xml-vocabularies/xml-names:ncname-p (subseq base 0 colon))
                      (cl-xml-vocabularies/xml-names:ncname-p (subseq base (1+ colon)))))
          (t (cl-xml-vocabularies/xml-names:ncname-p base)))))

(defun names-token-valid-p (tok)
  "Is TOK in the value space of xsl:expose/xsl:accept @names — a
   wildcard (NAMES-WILDCARD-TOKEN-P) or an EQName (NAMES-EQNAME-TOKEN-P),
   optionally followed by `#arity'? `#unnamed' is none of them
   (expose-904/915, accept-915)."
  (let* ((hash (position #\# tok :from-end t))
         (base (if hash (subseq tok 0 hash) tok))
         (arity (and hash (subseq tok (1+ hash)))))
    (and (or (null arity)
             (and (plusp (length arity)) (every #'digit-char-p arity)))
         (or (names-wildcard-token-p base)
             (names-eqname-token-p base)))))

(defun check-expose-accept-syntax (elem what)
  "XTSE0020 for an xsl:expose or xsl:accept (WHAT) whose attributes are
   not in their declared value spaces (§3.5.3, §3.5.3.2):
   - component is one of template, function, attribute-set, variable,
     mode or `*' — not accumulator, not param (expose-906/907);
   - every names token is `*', a `prefix:*' / `*:local' / `Q{uri}*'
     wildcard, or an EQName optionally followed by `#arity' — `#unnamed'
     is not one (expose-904/915, accept-915: the unnamed mode is
     always private to its package and no token can name it).
   Checked before any rule is applied, so these are reported ahead of
   the checks that assume well-formed rules (XTSE3032, XTSE3020)."
  (let ((component (let ((c (attr-value elem nil "component")))
                     ;; a token-typed attribute: white space is collapsed
                     ;; before the value is judged (accept-008's " * ")
                     (and c (string-trim '(#\Space #\Tab #\Newline #\Return) c))))
        (names (attr-value elem nil "names")))
    (when (and component
               (not (member component '("template" "function" "attribute-set" "variable" "mode" "*")
                            :test #'equal))
               ;; spec:xslt-40#visibility “Visibility of Components” adds "item-type" (X41b-4)
               (not (and (equal component "item-type") (xsl-element-in-force-p "item-type"))))
      (xslt-compile-error "XTSE0020 — xsl:~a component=~s is not a component kind" what component))
    (dolist (tok (split-whitespace (or names "")))
      (unless (names-token-valid-p tok)
        (xslt-compile-error "XTSE0020 — xsl:~a names token ~s is not a name, a wildcard or a name#arity"
                            what tok)))))

(defun process-expose (elem state)
  "xsl:expose (§3.5.3) — the used package's own declaration of what it
   exposes, and the mirror of xsl:accept on the using side. Collected
   here in DOCUMENT ORDER; resolved once the whole package manifest is
   known, by RESOLVE-EXPOSED-VISIBILITY.

   Collected rather than applied on sight because the rule needs the
   whole manifest: within a tier the LAST matching declaration wins,
   and a declaration appearing before the component it names is
   perfectly ordinary (accept-A.xsl opens with eleven of them)."
  (check-expose-accept-syntax elem "expose")
  (let ((component (string-trim '(#\Space #\Tab #\Newline #\Return)
                               (or (attr-value elem nil "component") "*")))
        (names (or (attr-value elem nil "names") ""))
        (visibility (or (parse-visibility-value
                          (attr-value elem nil "visibility") :expose)
                        :private)))
    ;; XTSE3022: component="*" means "every component KIND", which only
    ;; makes sense against a wildcard name — naming one component and
    ;; leaving its kind open is the contradiction the code exists for.
    (let ((tokens (split-whitespace names)))
      (when (and (equal component "*")
                 (notevery (lambda (tok)
                             (or (equal tok "*")
                                 (find #\* tok)))
                           tokens))
        (xslt-compile-error
          "XTSE3022 — xsl:expose with component=\"*\" requires a wildcard ~
           `names`; got ~s" names))
      (push (list component
                  (mapcar (lambda (tok) (resolve-expose-accept-token tok elem))
                          tokens)
                  visibility)
            (compile-state-expose-rules state)))))

(defun exposed-visibility-permitted-p (exposed declared)
  "§3.5.3's \"Relationship of Exposed Visibility to Potential
   Visibility\" table, transcribed from the REC rather than reasoned
   out — rows are the EXPLICIT EXPOSED visibility, columns the
   DECLARED one, N/P entries are this function's NIL:

                | public  private  final   abstract
       public   | public  N/P      N/P     N/P
       private  | private private  private N/P
       final    | final   N/P      final   N/P
       abstract | N/P     N/P      N/P     abstract

   Read across: an expose may always narrow toward private, may keep
   or narrow public to final, and may never widen — nor confer or
   remove abstractness, which is the declaration's alone to state.

   :HIDDEN is outside the table (it is not a value xsl:expose accepts,
   and arises only from xsl:override), so any pair involving it is
   permitted here rather than being forced into a row it has none of."
  (case exposed
    (:public   (eq declared :public))
    (:private  (and (member declared '(:public :private :final)) t))
    (:final    (and (member declared '(:public :final)) t))
    (:abstract (eq declared :abstract))
    (t t)))

(defun expose-token-tier (token kind name arity)
  "COMPONENT-NAME-MATCH-TIER for an xsl:expose token against a component
   of KIND, with the two arity rules of §3.5.3 as amended by erratum E36:
   an `#arity' suffix names a FUNCTION only, so `t1#0' matches no
   template (expose-925); and a function is named by name AND arity, so a
   non-wildcard token without `#arity' matches no function (expose-926).
   An unmatched explicit token is then XTSE3020."
  (let ((has-arity (find #\# token))
        (wild (find #\* token)))
    (cond ((and has-arity (not (equal kind "function"))) nil)
          ((and (equal kind "function") (not wild) (not has-arity)) nil)
          (t (component-name-match-tier token name arity)))))

(defun overridden-component-p (state component-spec)
  "Is COMPONENT-SPEC, (KIND NAME ARITY) on STATE's component list, one this package declares in
   an xsl:override (RECORD-VISIBILITY's source :OVERRIDE; COMPILE-STATE-COMPONENT-SOURCES)?"
  (member :override (gethash (apply #'cl-xml-vocabularies/eqname:component-key component-spec)
                             (compile-state-component-sources state))))

(defun exposable-components (state)
  "STATE's component list, (KIND NAME ARITY) each, in the order the
   package declared them, less its xsl:params: the components an
   xsl:expose may match. XSLT 3.0 §3.5.3.1 Visibility of Components puts
   xsl:param first in its list, `The visibility of a variable declared
   using an xsl:param element is always public. No xsl:expose element ever
   matches an xsl:param component. Note: Attempting to match an xsl:param
   with an explicit EQName will therefore always give an error, while
   using a wildcard has no effect'. So a wildcard leaves a param as it was
   filed (:PUBLIC), and an explicit token naming only a param claims
   nothing, which RESOLVE-EXPOSED-VISIBILITY's final loop makes XTSE3020.
   Until internal record of 2026-12-07 (decision of 2026-12-07) every xsl:expose reached every param,
   a package's own and an overriding one: a wildcard made one private, and
   naming one was no error (internal record of 2026-12-07 s1-cells.txt P10, P13, P14, X1-X7).

   Less, too, every component the package declares in an xsl:override
   (OVERRIDDEN-COMPONENT-P): spec:xslt-30#visibility (implements) “For a
   component accepted into a package P from another package Q, the visibility
   of the component in P (which primarily affects how it can be used in a
   package R that uses P) depends on the visibility declared in the relevant
   xsl:accept or xsl:override element in P” and “In this case the visibility
   is unaffected by any xsl:expose declaration in P”. Unlike a param's, the
   text does not say no xsl:expose matches one, so an explicit token naming it
   still matches, with no effect (%CLAIM-OVERRIDDEN-EXPOSE-TOKENS; decision
   1589(a)). Until internal record of 2026-12-07 (decision of 2026-12-07) every xsl:expose reached an
   overridden component: a wildcard made an undeclared override public, an
   explicit token made a public one private (internal record of 2026-12-07 s1-cells.txt A1, A2;
   internal record of 2026-12-07 s1-census.txt A1-A11)."
  (let ((params (compile-state-param-components state)))
    (remove-if (lambda (component-spec)
                 (or (gethash (apply #'cl-xml-vocabularies/eqname:component-key component-spec)
                              params)
                     (overridden-component-p state component-spec)))
               (reverse (compile-state-components state)))))

(defun %claim-overridden-expose-tokens (state rules claimed)
  "Mark in CLAIMED (\"component|token\" → T, RESOLVE-EXPOSED-VISIBILITY's) every explicit
   token of RULES that names a component STATE declares in an xsl:override — not an xsl:param
   — so that XTSE3020 is not raised for it, while the override's visibility is left as its
   xsl:override declared it (EXPOSABLE-COMPONENTS leaves it out of the walk). XSLT 3.0's
   XTSE3020 refuses a token that `matches no component in the containing package'; an
   overriding component is one, and spec:xslt-30#visibility says only that its visibility is
   `unaffected by any xsl:expose declaration in P', where it says of an xsl:param that `No
   xsl:expose element ever matches' it. So the token matches, with no effect (decision of 2026-12-07(a),
   internal record of 2026-12-07; s1-census.txt A2, A3, A6, A7, A10). An overriding xsl:param's token stays
   unclaimed, XTSE3020 (internal record of 2026-12-07's X7)."
  (let ((params (compile-state-param-components state)))
    (dolist (component-spec (compile-state-components state))
      (destructuring-bind (kind name arity) component-spec
        (when (and (overridden-component-p state component-spec)
                   (not (gethash (cl-xml-vocabularies/eqname:component-key kind name arity) params)))
          (dolist (rule rules)
            (destructuring-bind (component tokens visibility) rule
              (declare (ignore visibility))
              (when (or (equal component "*") (equal component kind))
                (dolist (token tokens)
                  (when (eq (expose-token-tier token kind name arity) :explicit)
                    (setf (gethash (format nil "~a|~a" component token) claimed) t)))))))))))

(defun accepted-component-key-p (state key)
  "Is KEY (COMPONENT-KEY's) a component STATE's package ACCEPTED from a used package with a
   visibility other than hidden? PROCESS-USE-PACKAGE records such a component's source as the
   xsl:use-package element (RECORD-COMPONENT-SOURCE), and records nothing for one accepted as
   hidden, which is no component of the package (ACCEPTED-VISIBILITIES;
   spec:xslt-30#accepting-components “Components that are private or hidden in the used package Q
   become hidden in the using package P”). A component no xsl:accept matches is accepted all the
   same, with its default (“this in turn has a default that depends on the visibility of the
   corresponding component in Q”, spec:xslt-30#visibility): private for a public or final one."
  (some (lambda (source) (not (keywordp source)))
        (gethash key (compile-state-component-sources state))))

(defun %claim-accepted-expose-tokens (state rules claimed)
  "Mark in CLAIMED (\"component|token\" → T, RESOLVE-EXPOSED-VISIBILITY's) every explicit token
   of RULES that names a component STATE's package accepted from a used package with a
   visibility other than hidden (ACCEPTED-COMPONENT-KEY-P) — not an xsl:param — so XTSE3020 is
   not raised for it, while its visibility stays its xsl:accept's (EXPOSABLE-COMPONENTS never
   walks it: it is not on COMPILE-STATE-COMPONENTS). spec:xslt-30#visibility (implements) “For a
   component accepted into a package P from another package Q, the visibility of the component in
   P (which primarily affects how it can be used in a package R that uses P) depends on the
   visibility declared in the relevant xsl:accept or xsl:override element in P” and “In this case
   the visibility is unaffected by any xsl:expose declaration in P” — the sentence
   %CLAIM-OVERRIDDEN-EXPOSE-TOKENS reads for an overriding component, and XTSE3020 refuses only a
   token that `matches no component in the containing package'. So the token matches, with no
   effect (decision of 2026-12-07, carrying 1589(a) to accepted components; internal record of 2026-12-07 s2-cells.txt X1-X11,
   internal record of 2026-12-07's A16). A component accepted as hidden is no component of the package, and a used
   package's xsl:param is one `No xsl:expose element ever matches': both stay XTSE3020 (X2, X7,
   X12, X13)."
  (let ((params (loop for g in (compile-state-globals state)
                      when (eq (second g) :param)
                        collect (cl-xml-vocabularies/eqname:component-key "variable" (third g)))))
    (maphash
     (lambda (key sources)
       (declare (ignore sources))
       (when (and (accepted-component-key-p state key)
                  (not (gethash key (compile-state-param-components state)))
                  (not (member key params :test #'equal)))
         (let ((kind (car key))
               (name (component-key-name key))
               (arity (component-key-arity key)))
           (dolist (rule rules)
             (destructuring-bind (component tokens visibility) rule
               (declare (ignore visibility))
               (when (or (equal component "*") (equal component kind))
                 (dolist (token tokens)
                   (when (eq (expose-token-tier token kind name arity) :explicit)
                     (setf (gethash (format nil "~a|~a" component token) claimed) t)))))))))
     (compile-state-component-sources state))))

(defun resolve-exposed-visibility (state)
  "Apply the collected xsl:expose rules to every recorded component,
   per the precedence of §3.5.3 @visibility-precedence — the first of these that applies:

     1. an xsl:expose matching by EXPLICIT EQName — last in doc order
     2. the component's own @visibility attribute
     3. an xsl:expose matching by PARTIAL wildcard (`p:*`, `*:local`,
        `Q{}*`) — last in doc order
     4. an xsl:expose matching by FULL wildcard (`*`) — last in doc order
     5. otherwise private

   (the list in §3.5.3 @xsl-param-always-public has xsl:param first — always public, never
   matched by xsl:expose. Every non-static xsl:param IS on the component
   list, a package's own (RECORD-STYLESHEET-PARAM-COMPONENT) and an
   overriding one (RECORD-VISIBILITY), so the walk takes
   EXPOSABLE-COMPONENTS, which leaves them out: a wildcard has no effect
   on one, and an explicit token naming only a param is XTSE3020 below.
   A component the package declares in an xsl:override is left out too —
   its visibility is its xsl:override's, `unaffected by any xsl:expose
   declaration' (XSLT 3.0 §3.5.3.1 Visibility of Components) — but an explicit token naming it is claimed,
   matching with no effect (%CLAIM-OVERRIDDEN-EXPOSE-TOKENS; internal record of 2026-12-07,
   decisions of 2026-12-07 and 2026-12-07(a)).)

   Two things this ordering gets right that a `last-declaration-wins`
   loop does not, both exercised by accept-A.xsl: a component's OWN
   `visibility=\"private\"` survives a `names=\"*\"` expose (tier 2
   beats tier 4) while yielding to one that names it explicitly; and
   the `component` attribute plays NO part in choosing between two
   matching declarations, only in whether each matches at all — the
   REC says so in as many words.

   The UNNAMED mode is skipped outright: §3.5.3 @unnamed-mode-excluded says an xsl:expose
   declaration has no effect on it, it is always private to its
   package."
  (let ((rules (reverse (compile-state-expose-rules state))))  ; doc order
    (when rules
      (let* ((vis (compile-state-visibility state))
             (declared (compile-state-declared-visibility state))
             ;; The COMPONENT LIST, (KIND NAME ARITY) for each component
             ;; RECORD-VISIBILITY filed; the answer is written back under
             ;; the same arity-bearing key (internal record of 2026-12-05: under the name
             ;; alone, the last arity's answer stood for every arity —
             ;; s1-cells.txt F15, F15b). Its xsl:params are left out
             ;; (EXPOSABLE-COMPONENTS; internal record of 2026-12-07).
             (components (exposable-components state))
             ;; "component|token" → T for every non-wildcard token that
             ;; claimed at least one component. XTSE3020 is the
             ;; complement of this set. Keyed by the rule's COMPONENT
             ;; too, not the token alone: `component="variable"
             ;; names="foo"` matching nothing is still an error when a
             ;; TEMPLATE foo exists, and a token-only key would let the
             ;; template's match vouch for the variable rule.
             (claimed (make-hash-table :test 'equal)))
        (dolist (component-spec components)
          (destructuring-bind (kind name arity) component-spec
            (let ((key (cl-xml-vocabularies/eqname:component-key kind name arity)))
              (unless (and (equal kind "mode") (equal name "#default"))
                (let ((best (make-hash-table :test 'eq)))
                  ;; Doc order, so a later rule simply overwrites an
                  ;; earlier one WITHIN its tier — which is the rule.
                  (dolist (rule rules)
                    (destructuring-bind (component tokens visibility) rule
                      (when (or (equal component "*") (equal component kind))
                        (dolist (token tokens)
                          (let ((tier (expose-token-tier token kind name arity)))
                            (when tier
                              (setf (gethash tier best) visibility)
                              (setf (gethash (format nil "~a|~a"
                                                     component token)
                                             claimed)
                                    t)))))))
                  (let* ((exposed (gethash :explicit best))
                         (own (gethash key declared))
                         (answer (or exposed
                                     own
                                     (gethash :partial-wildcard best)
                                     (gethash :full-wildcard best)
                                     :private)))
                  ;; XTSE3010 — only when BOTH exist, which the REC
                  ;; states explicitly as the condition for this error.
                  (when (and exposed own
                             (not (exposed-visibility-permitted-p exposed own)))
                    (xslt-compile-error
                      "XTSE3010 — xsl:expose gives ~a ~s visibility ~(~a~), ~
                       which is not permitted for a component declared ~(~a~)"
                      kind name exposed own))
                  ;; XTSE3025 — xsl:expose may not MAKE a component
                  ;; abstract. Distinct from XTSE3010's abstract row:
                  ;; that covers an explicit-name expose, this catches
                  ;; abstract arriving via a WILDCARD, where there is
                  ;; by definition no declared visibility to compare
                  ;; against (tier 2 would otherwise have won).
                  (when (and (eq answer :abstract) (not (eq own :abstract)))
                    (xslt-compile-error
                      "XTSE3025 — xsl:expose would make ~a ~s abstract, but ~
                       it is not declared abstract" kind name))
                  (setf (gethash key vis) answer)))))))
        ;; an explicit token naming an overridden component matches it, with
        ;; no effect (decision of 2026-12-07(a), internal record of 2026-12-07)
        (%claim-overridden-expose-tokens state rules claimed)
        ;; …and one naming a component accepted from a used package, not
        ;; hidden, the same (decision of 2026-12-07, internal record of 2026-12-07)
        (%claim-accepted-expose-tokens state rules claimed)
        ;; XTSE3020 — every non-wildcard token must claim something.
        ;; `#unnamed`/`#default` are exempt: they name the unnamed mode,
        ;; which exists but which §3.5.3 @outside-expose-reach places outside xsl:expose's
        ;; reach, so it is never in the loop above to be claimed.
        (dolist (rule rules)
          (destructuring-bind (component tokens visibility) rule
            (declare (ignore visibility))
            (dolist (token tokens)
              (unless (or (find #\* token)
                          (and (plusp (length token))
                               (char= (char token 0) #\#))
                          (gethash (format nil "~a|~a" component token)
                                   claimed))
                (xslt-compile-error
                  "XTSE3020 — xsl:expose names ~s, which matches no ~a ~
                   component in this package" token component)))))))))

(defun matching-accept-rule (accepts kind name &optional used-visibility arity)
  "The xsl:accept rule governing KIND|NAME, or NIL. TOKENS arrive
   pre-split — see PARSE-ACCEPT-RULES.

   §3.5.3.2: \"the rules for determining whether an xsl:accept element
   matches a particular component, and for which element to use if there
   are several matches, are the same as the rules for the xsl:expose
   element\" — the §3.5.3 tiers: an EXPLICIT name outranks a PARTIAL
   wildcard (`p:*', `*:local'), which outranks `*', and within a tier the
   LAST in document order wins. A WILDCARD match whose visibility the
   used component's USED-VISIBILITY does not permit is \"treated as not
   matching\" (XTSE3040's own proviso), so it cannot win. Until
   2026-09-26 the first rule in document order won regardless — harmless
   while a hidden acceptance changed nothing; once it did, accept-009/010
   (`p:*' hidden, then `*:v2' private) lost `$p:v2'. ARITY, for a
   function, holds an `#arity' token to its own arity
   (COMPONENT-NAME-MATCH-TIER): without it (until internal record of 2026-12-05) `p:f#1'
   accepted as hidden hid p:f#2 as well (s1-cells.txt F8)."
  (let ((best nil) (best-rank -1))
    (loop for rule in accepts
          do (destructuring-bind (component tokens visibility) rule
               (when (or (equal component "*") (equal component kind))
                 (dolist (token tokens)
                   (let* ((tier (component-name-match-tier token name arity))
                          (rank (case tier (:explicit 2) (:partial-wildcard 1) (:full-wildcard 0))))
                     (when (and rank
                                (or (eq tier :explicit)
                                    (null used-visibility)
                                    (accepted-visibility-permitted-p visibility used-visibility))
                                (>= rank best-rank))
                       (setf best rule best-rank rank)))))))
    best))

(defconstant +override-rule-precedence+ most-positive-fixnum
  "Import precedence for an xsl:override TEMPLATE RULE — a sentinel
   above every real precedence rather than a number in either
   participating stylesheet's own counter. See APPLY-OVERRIDES, where
   the reasoning (two separate, unreconcilable precedence spaces) is
   spelled out at the assignment site.")

(defun override-component-kind (local-name)
  "The component KIND an xsl:override child of LOCAL-NAME declares, or
   NIL for a child that declares no component at all (a match-only
   xsl:template — §3.5.4 governs template RULES separately and they
   have no symbolic identity to be homonymous with)."
  (cond ((equal local-name "function") "function")
        ((equal local-name "template") "template")
        ((member local-name '("variable" "param") :test #'equal) "variable")
        ((equal local-name "attribute-set") "attribute-set")
        ((equal local-name "mode") "mode")
        (t nil)))

(defun normalize-sequence-type (s)
  "A declared `as=` type reduced to a form two spellings of the SAME
   type compare EQUAL under. Whitespace-collapsed only.

   ▶ Deliberately shallow. `identical` in §3.5.3.3 means the same
   SequenceType, and this cannot see that `element()` and
   `element(*)` are the same type, or that two prefixes bound to one
   namespace agree. It is the same LEXICAL limitation the component
   matcher has (see COMPONENT-NAME-MATCH-TIER), and it is sound in
   the same direction: it can only miss a genuine mismatch, never
   invent one, because two textually-equal types ARE identical. A
   real SequenceType comparison needs the type parser, and belongs
   with the resolved-name work that is already this arc's standing
   blocker."
  (when s
    (string-trim '(#\Space #\Tab #\Newline #\Return)
                 (with-output-to-string (out)
                   (let ((prev-space nil))
                     (loop for c across s
                           do (if (member c '(#\Space #\Tab #\Newline #\Return))
                                  (unless prev-space
                                    (write-char #\Space out)
                                    (setf prev-space t))
                                  (progn (write-char c out)
                                         (setf prev-space nil)))))))))

(defun %comparable-sequence-type (ir)
  "AS-SEQUENCE-TYPE's IR with the one difference of spelling the XPath
   parser keeps and the type does not: element(*) and attribute(*), whose
   wildcard constrains nothing, read as element() and attribute() — at any
   depth (document-node(element(*)) too). Whitespace, parentheses around an
   item type and comments the parse already drops."
  (cond ((atom ir) ir)
        ((and (eq (first ir) :kind-test)
              (member (second ir) '(:element :attribute))
              (equal (cddr ir) '(*)))
         (list :kind-test (second ir)))
        (t (mapcar #'%comparable-sequence-type ir))))

(defun same-sequence-type-p (a b)
  "A and B are the SAME SequenceType, an absent one (NIL) read as
   `item()*`. spec:xslt-30#package-overriding-components says so for a
   function: “The declared types of the arguments (defaulting to item()*)
   are pairwise identical”, “The declared return types (defaulting to
   item()*) are identical”; decision of 2026-12-07 (internal record of 2026-12-07 F4 and its question 1)
   applies the one rule to templates' return and parameter types and to
   global variables (“Their declared types are identical”), whose text
   names no default. Until internal record of 2026-12-07 an absent type agreed only with
   another absent one, so `as=\"item()*\"` against no `as` was XTSE3070 —
   the docstring's own first half contradicted its second.

   Compares the PARSED types (T-A2 item 3). It used to compare
   whitespace-collapsed strings, which raised XTSE3070 for
   `element()` against `element(*)` and for `item()*` against
   `item() *` — one type, two legal spellings. Since internal record of 2026-12-16 the parse
   is the XPath parser's (%COMPARABLE-SEQUENCE-TYPE), not a structure
   scanned from the text, and since internal record of 2026-12-16 it is the declaration's own,
   its plan's, not a parse made again here. A and B are as= STRINGS; the
   context-item rule, whose types are compiled IR, asks
   SAME-CONTEXT-ITEM-TYPE-P (internal record of 2026-11-05 S2)."
  (or (and (null a) (null b))
      (equal (%comparable-sequence-type (as-plan-sequence-type (as-plan-for (or a "item()*"))))
             (%comparable-sequence-type (as-plan-sequence-type (as-plan-for (or b "item()*")))))))

(defun union-member-qnames (name vocabs)
  "The member types' QNames of the union type NAME (`Q{uri}local' or
   `local'), looked up in VOCABS, or NIL when NAME is not a union type
   there. IDENTICAL-OVERRIDE-TYPES-P's comparison."
  (let* ((close (and (> (length name) 2) (string= "Q{" name :end2 2)
                     (position #\} name)))
         (uri (if close (subseq name 2 close) ""))
         (local (if close (subseq name (1+ close)) name))
         (type (loop for vocab in vocabs
                     for registry = (xsd:xsd-vocabulary-registry vocab)
                     for found = (and registry
                                      (equal uri (xsd:xsd-vocabulary-uri vocab))
                                      (xsd:find-type registry (xsd:make-qname uri local)))
                     when found return found)))
    (and type
         (typep type 'xsd:xsd-union-type)
         (mapcar #'xsd:xsd-type-qname (xsd:xsd-union-type-member-types type)))))

(defun identical-override-types-p (a b used)
  "§3.5.3.3's type identity for XTSE3070: SAME-SEQUENCE-TYPE-P, or —
   the REC's own consequence, verbatim — \"two plain union types are
   considered identical if they have the same set of member types, even
   if the union types have different names or the ordering of the member
   types is different\" (override-v-005's u2 = union(time, dateTime,
   date) overriding u1 = union(date, time, dateTime); override-f-031).
   A is resolved in the OVERRIDING package's imported schemas, B in
   USED's; the occurrence indicators must agree.

   AS THEY STAND ONCE THE WALK IS OVER (internal record of 2026-12-06 item 2, internal record of 2026-12-05's S6r):
   an xsl:override is checked when its xsl:use-package is walked, and an
   xsl:import-schema after it is not in yet. So while the declarations are
   incomplete, an A that names no union there yet beside a B that is one is
   not judged now: it is filed (COMPILE-STATE-PENDING-OVERRIDE-TYPES) with
   the element in hand and answered T, and JUDGE-PENDING-OVERRIDE-TYPES asks
   again after the walk — XTSE3070 then if the identity still fails."
  (or (same-sequence-type-p a b)
      (flet ((split (s)
               (let* ((s (string-trim " " (or s "")))
                      (last (and (plusp (length s)) (char s (1- (length s)))))
                      (occ (and last (find last "?*+"))))
                 (values (string-trim " " (if occ (subseq s 0 (1- (length s))) s)) occ))))
        (multiple-value-bind (na oa) (split a)
          (multiple-value-bind (nb ob) (split b)
            (and (eql oa ob)
                 (let* ((state (and (boundp '*compile-state*) *compile-state*))
                        (ma (union-member-qnames na (and state (compile-state-imported-schemas state))))
                        (mb (union-member-qnames nb (xslt-stylesheet-imported-schemas used))))
                   (cond ((and ma mb)
                          (null (set-exclusive-or ma mb :test #'equal)))
                         ;; not judged until the walk is over
                         ((and mb (null ma) state (not *declarations-complete*))
                          (push (list a b used *compile-element*)
                                (compile-state-pending-override-types state))
                          t)
                         (t nil)))))))))

(defun judge-pending-override-types (state)
  "XTSE3070 for each type identity IDENTICAL-OVERRIDE-TYPES-P left to the end
   of STATE's walk (COMPILE-STATE-PENDING-OVERRIDE-TYPES), now that every
   xsl:import-schema of the package is in — XSLT 3.0 §3.5.3.3 Overriding
   Components from a Used Package: two plain union types are identical when
   they have the same set of member types, whichever declaration the
   overriding package imported them by (internal record of 2026-12-06 item 2)."
  (dolist (pending (reverse (compile-state-pending-override-types state)))
    (destructuring-bind (a b used element) pending
      (let ((*compile-element* element))
        (unless (identical-override-types-p a b used)
          (xslt-compile-error
           "XTSE3070 — an overriding component declares type ~s but the overridden one declares ~s, ~
            a different type once every xsl:import-schema is in"
           a b))))))

(defun override-template-params (decl)
  "DECL's xsl:param children as (name tunnel-p as-type required-p),
   names resolved as RESOLVE-VARIABLE-NAME files them — the shape the
   XTSE3070 template rules compare against XSLT-TEMPLATE-PARAMS."
  (loop for c in (nav:child-nodes decl)
        when (xsl-element-p c "param")
          collect (let ((n (attr-value c nil "name")))
                    (list (and n (resolve-variable-name n c))
                          (xsl-yes-p (attr-value c nil "tunnel"))
                          (canonical-as-type (attr-value c nil "as") c)
                          (xsl-yes-p (attr-value c nil "required"))))))

(defun message-component-name (name)
  "NAME, a component's or a parameter's name symbol (its package the
   namespace, EQNAME:NAME-URI), as an error message writes it:
   FN:MESSAGE-EQNAME, so Q{}t for a template in no namespace and Q{urn:t}t
   for one in urn:t. Anything else as it prints. XTSE3070's template
   messages wrote the symbol with ~S, `overriding template
   |com.afluentlife.no-namespace|::|t|', until internal record of 2026-11-05 S5 (internal record of 2026-11-05 Q2)."
  (if (and name (symbolp name))
      (cl-xml-vocabularies/fn:message-eqname (cl-xml-vocabularies/eqname:name-uri name)
                                             (symbol-name name))
      (princ-to-string name)))

(defun check-override-tunnel-params (here-params name base)
  "XTSE3070, §3.5.3.3 template rule 3: \"For every tunnel parameter P
   on the overridden template, if there is a parameter Q on the
   overriding template that has the same name as P then Q is also a
   tunnel parameter, and P and Q have identical required types.\"
   (override-t-012)"
  (dolist (p (xslt-template-params base))
    (destructuring-bind (tag pname default required &optional p-as tunnel-p p-plan) p
      (declare (ignore tag default required p-plan))
      (when tunnel-p
        (let ((q (find pname here-params :key #'first :test #'equal)))
          (when q
            (unless (second q)
              (xslt-compile-error
                "XTSE3070 — overriding template ~a: parameter ~a is a tunnel ~
                 parameter of the overridden template but not here"
                (message-component-name name) (message-component-name pname)))
            (unless (same-sequence-type-p (third q) p-as)
              (xslt-compile-error
                "XTSE3070 — overriding template ~a: tunnel parameter ~a is ~
                 declared ~s but the overridden one declares ~s"
                (message-component-name name) (message-component-name pname) (third q) p-as))))))))

(defun check-override-added-params (here-params name base)
  "XTSE3070, §3.5.3.3 template rule 4: \"Any parameter on the overriding
   template for which there is no corresponding parameter on the
   overridden template specifies required=\\\"no\\\".\" (override-t-012)"
  (dolist (q here-params)
    (when (and (fourth q)
               (not (find (first q) (xslt-template-params base)
                          :key #'second :test #'equal)))
      (xslt-compile-error
        "XTSE3070 — overriding template ~a adds required parameter ~a, ~
         which the overridden template does not declare"
        (message-component-name name) (message-component-name (first q))))))

(defun same-context-item-type-p (a b)
  "XTSE3070's identity of two xsl:context-item required types, A and B
   each the item-type IR COMPILE-CONTEXT-ITEM-DECL builds (names already
   canonical, CANONICAL-AS-TYPE) or NIL for none. spec:xslt-30#package-overriding-components
   template rule 5: `The two templates have equivalent xsl:context-item
   children, where equivalence means that the use attributes are the same
   and the required types are identical; an absent xsl:context-item is
   equivalent to one that specifies use=\"optional\" and as=\"item()\".'
   So no type is item(), and element() is element(*) (one type, two
   spellings, as SAME-SEQUENCE-TYPE-P has it for as= strings). Until
   internal record of 2026-11-05 S2 the check asked SAME-SEQUENCE-TYPE-P, which parses as=
   STRINGS, so two typed context items raised an internal TYPE-ERROR, and
   no type against as=\"item()\" was XTSE3070."
  (flet ((key (type)
           (cond ((null type) '(:kind-test :item))
                 ((and (consp type) (eq (first type) :kind-test)
                       (member (second type) '(:element :attribute))
                       (equal (cddr type) '(*)))
                  (list :kind-test (second type)))
                 (t type))))
    (equal (key a) (key b))))

(defun check-override-context-item (decl name base)
  "XTSE3070, §3.5.3.3 template rule 5: \"The two templates have
   equivalent xsl:context-item children, where equivalence means that
   the use attributes are the same and the required types are
   identical; an absent xsl:context-item is equivalent to one that
   specifies use=\\\"optional\\\" and as=\\\"item()\\\"\". Both sides through
   the compiler's own normalisation: an explicit element via
   COMPILE-CONTEXT-ITEM-DECL, an absent one as COMPILE-TEMPLATE
   defaults a NAMED template's — :OPTIONAL, no type (the REC's item()
   and the engine's \"no declared type\" are the same absence of a
   constraint). Defaulting the absent side to :REQUIRED instead raised
   XTSE3070 on every override that simply wrote no xsl:context-item
   (override-t-003/008/009). (override-t-005/006)"
  (let* ((ci (find-if (lambda (c) (xsl-element-p c "context-item"))
                      (nav:child-nodes decl)))
         (here-ci (if ci (cdr (compile-context-item-decl ci)) (list nil :optional)))
         (here-type (first here-ci))
         ;; use= omitted is optional, as for the overridden template
         ;; (internal record of 2026-12-05 C1)
         (here-use (or (second here-ci) :optional))
         (there-type (xslt-template-context-item-type base))
         (there-use (xslt-template-context-item-use base)))
    (unless (eq here-use there-use)
      (xslt-compile-error
        "XTSE3070 — overriding template ~a declares xsl:context-item ~
         use=~(~a~) but the overridden one has ~(~a~)"
        (message-component-name name) here-use there-use))
    ;; the IR's identity, no type being item() (SAME-CONTEXT-ITEM-TYPE-P,
    ;; internal record of 2026-11-05 S2)
    (unless (same-context-item-type-p here-type there-type)
      ;; each type through the message door (internal record of 2026-11-04 S2), no type
      ;; being the REC's as="item()"
      (xslt-compile-error
        "XTSE3070 — overriding template ~a declares an xsl:context-item ~
         type (~a) the overridden one does not share (~a)"
        (message-component-name name)
        (cl-xml-vocabularies/fn:message-sequence-type (or here-type '(:kind-test :item)))
        (cl-xml-vocabularies/fn:message-sequence-type (or there-type '(:kind-test :item)))))))

(defun check-override-template-extras (decl name base)
  "XTSE3070 for a named template, the three §3.5.3.3 rules beyond the
   non-tunnel parameter rule CHECK-OVERRIDE-SIGNATURE keeps inline:
   the tunnel rule, the added-parameter rule, and xsl:context-item
   equivalence — one function each, the split the complexity ratchet
   asked for. DECL is the overriding xsl:template, BASE the overridden
   XSLT-TEMPLATE, NAME for the message."
  (let ((here-params (override-template-params decl)))
    (check-override-tunnel-params here-params name base)
    (check-override-added-params here-params name base)
    (check-override-context-item decl name base)))

(defun check-override-new-each-time (decl name base)
  "XTSE3070, §3.5.3.3's third function rule: \"The effective value of
   the new-each-time attribute on the overriding function is the same
   as its value on the overridden function.\" (override-f-021)"
  (let ((here (effective-new-each-time decl))
        (there (gethash base *function-new-each-time* "maybe")))
    (unless (equal here there)
      (xslt-compile-error
        "XTSE3070 — overriding function ~a has new-each-time=~s but ~
         the overridden one has ~s"
        (cl-xml-vocabularies/eqname:name-string name) here there))))

(defun override-nontunnel-param (decl pname)
  "DECL's NON-TUNNEL xsl:param child named PNAME, or NIL — what
   §3.5.3.3's template rule 2 asks for: a tunnel parameter of the same
   name is not it (override-t-013). Params are VARIABLES and are filed
   RAW (RESOLVE-VARIABLE-NAME, compile-template-param), so the child's
   name is resolved the same way before comparing; comparing a
   canonical `Q{}in` against the overridden template's raw `in` raised
   XTSE3070 for every override that declared its parameters correctly
   (override-t-003.., rung 3 phase 3 review)."
  (find-if (lambda (c)
             (and (xsl-element-p c "param")
                  (not (xsl-yes-p (attr-value c nil "tunnel")))
                  (let ((n (attr-value c nil "name")))
                    (equal (and n (resolve-variable-name n c)) pname))))
           (nav:child-nodes decl)))

(defun check-override-attribute-set-streamable (decl name used)
  "XTSE3070's attribute-set rule for the xsl:override child DECL, overriding attribute set
   NAME of USED: spec:xslt-30#package-overriding-components “If the overridden attribute set
   specifies streamable=\"yes\" then the overriding attribute set also specifies
   streamable=\"yes\"”. The overridden set specifies it when any of its declarations does
   (XSLT-ATTRIBUTE-SET-STREAMABLE). internal record of 2026-12-07 (decision of 2026-12-07; internal record of 2026-12-07 F6)."
  (let ((base (gethash name (or (xslt-stylesheet-attribute-sets used)
                                (make-hash-table :test 'equal)))))
    (when (and (some #'xslt-attribute-set-streamable base)
               (not (xsl-yes-p (attr-value decl nil "streamable"))))
      (xslt-compile-error
        "XTSE3070 — overriding attribute set ~a does not specify streamable=\"yes\", ~
         which the overridden one does"
        (message-component-name name)))))

(defun check-override-function-signature (decl name used as)
  "XTSE3070's function rules for the xsl:override child DECL, overriding function NAME of USED,
   AS its canonical return type (CHECK-OVERRIDE-SIGNATURE cites the rule): the return type identical, the
   effective new-each-time the same (CHECK-OVERRIDE-NEW-EACH-TIME; override-f-021), the same
   number of arguments and each argument's type identical (IDENTICAL-OVERRIDE-TYPES-P; an absent
   `as' is item()*, decision of 2026-12-07). NIL, checking nothing, when USED has no function of NAME and
   DECL's arity. CHECK-OVERRIDE-SIGNATURE's function clause, extracted whole by internal record of 2026-12-08 (the
   complexity ratchet)."
  (let* ((params (loop for c in (nav:child-nodes decl)
                       when (xsl-element-p c "param")
                         collect (canonical-as-type (attr-value c nil "as") c)))
         ;; The overridden function is the one of the same name AND
         ;; arity (XSLT 3.0 §10.3.4 Visibility and Overriding of
         ;; Functions), its FUNCTION-KEY entry. The bare name, which
         ;; this read until internal record of 2026-12-05, holds the last-filed arity,
         ;; so overriding f#1 beside f#2 compared against f#2 and
         ;; was XTSE3070 (internal record of 2026-12-05's X10; s1-cells.txt F5).
         (base (or (gethash (cl-xml-vocabularies/eqname:function-key name (length params))
                            (xslt-stylesheet-user-functions used))
                   (return-from check-override-function-signature nil))))
    (unless (identical-override-types-p as (xslt-function-return-type base) used)
      (xslt-compile-error
        "XTSE3070 — overriding function ~a declares return type ~s but ~
         the overridden one declares ~s"
        (cl-xml-vocabularies/eqname:name-string name) as (xslt-function-return-type base)))
    (check-override-new-each-time decl name base)
    (let ((base-types (mapcar #'cdr (xslt-function-params base))))
      (unless (= (length params) (length base-types))
        (xslt-compile-error
          "XTSE3070 — overriding function ~a takes ~d argument~:p, the ~
           overridden one takes ~d"
          (cl-xml-vocabularies/eqname:name-string name) (length params) (length base-types)))
      (loop for got in params
            for want in base-types
            for i from 1
            unless (identical-override-types-p got want used)
              do (xslt-compile-error
                   "XTSE3070 — overriding function ~a: argument ~d is ~
                    declared ~s but the overridden one declares ~s"
                   (cl-xml-vocabularies/eqname:name-string name) i got want)))))

(defun check-override-signature (decl kind name used)
  "XTSE3070 — the overriding component's signature must be compatible
   with the overridden one's (§3.5.3.3 @same-interface: 'present the same interface to
   the user of the component').

   Implements the rules whose inputs the IR actually holds:

   - FUNCTION: argument types pairwise identical, return type
     identical, and the effective new-each-time the same
     (*FUNCTION-NEW-EACH-TIME*; override-f-021). Streamability is
     not modelled. CHECK-OVERRIDE-FUNCTION-SIGNATURE.
   - VARIABLE: declared types identical.
   For every kind an absent `as` is `item()*` (SAME-SEQUENCE-TYPE-P;
   decision of 2026-12-07, one rule for functions, templates and variables).
   - TEMPLATE, §3.5.3.3's @five-rules-less-one five rules less one: every non-tunnel
     parameter of the overridden template has a same-named NON-TUNNEL
     parameter here with an identical required type and the same
     `required` value (override-t-013: a tunnel one does not count);
     then CHECK-OVERRIDE-TEMPLATE-EXTRAS for the tunnel rule, the
     added-parameter rule and xsl:context-item equivalence. Return
     types compared too, identical as for functions: XSLT-TEMPLATE
     gained its AS-TYPE slot on 2026-09-06 and this check followed on
     2026-10-06 (XSLT30TS error-3070a: as=\"xs:integer\" over an
     overridden template with no `as').
   - ATTRIBUTE-SET: its one rule, spec:xslt-30#package-overriding-components
     “If the overridden attribute set specifies streamable=\"yes\" then
     the overriding attribute set also specifies streamable=\"yes\"”
     (internal record of 2026-12-07, decision of 2026-12-07; until then not checked, internal record of 2026-12-07 F6).
     The overridden set specifies it when any of its declarations does
     (XSLT-ATTRIBUTE-SET-STREAMABLE).

   A KNOWN DEPARTURE, booked (decision of 2026-12-07, decision of 2026-12-06(b)): the
   function rule's streamability half is not built —
   spec:xslt-30#package-overriding-components “If the overridden function
   specifies streamable=\"yes\" then the overriding function also
   specifies streamable=\"yes\", and in addition, it has the same posture
   and sweep as the function that it overrides”. An override that drops a
   function's streamable=\"yes\", or changes its posture or sweep,
   compiles. (XSLT 3.0's xsl:function has no streamable attribute: its
   declared category is streamability=, so the rule is read as that
   attribute and the posture and sweep it implies.) It waits for the
   streamability analysis to expose a function's declared posture and
   sweep to this check (internal record of 2026-12-07 REPORT.md)."
  (let ((as (canonical-as-type (attr-value decl nil "as") decl)))
    (cond
      ((equal kind "function")
       (check-override-function-signature decl name used as))
      ((equal kind "variable")
       (let ((base (find name (xslt-stylesheet-globals used)
                         :key #'third :test #'equal)))
         (when (and base (not (identical-override-types-p as (fifth base) used)))
           (xslt-compile-error
             "XTSE3070 — overriding variable ~a declares type ~s but the ~
              overridden one declares ~s"
             (cl-xml-vocabularies/eqname:name-string name) as (fifth base)))))
      ((equal kind "attribute-set")
       (check-override-attribute-set-streamable decl name used))
      ((equal kind "template")
       (let ((base (gethash name (xslt-stylesheet-named-templates used))))
         (when base
           (unless (identical-override-types-p as (xslt-template-as-type base) used)
             (xslt-compile-error
               "XTSE3070 — overriding template ~a declares return type ~s but ~
                the overridden one declares ~s"
               (message-component-name name) as (xslt-template-as-type base)))
           (check-override-template-extras decl name base)
           (dolist (p (xslt-template-params base))
             (destructuring-bind (tag pname default required
                                  &optional p-as tunnel-p p-plan) p
               (declare (ignore tag default p-plan))
               (unless tunnel-p
                 (let ((here (override-nontunnel-param decl pname)))
                   (unless here
                     (xslt-compile-error
                       "XTSE3070 — overriding template ~a omits non-tunnel ~
                        parameter ~a declared by the overridden template"
                       (message-component-name name) (message-component-name pname)))
                   (unless (same-sequence-type-p (canonical-as-type (attr-value here nil "as") here) p-as)
                     (xslt-compile-error
                       "XTSE3070 — overriding template ~a: parameter ~a is ~
                        declared ~s but the overridden one declares ~s"
                       (message-component-name name) (message-component-name pname) (canonical-as-type (attr-value here nil "as") here) p-as))
                   (unless (eq (and required t)
                               (xsl-yes-p (attr-value here nil "required")))
                     (xslt-compile-error
                       "XTSE3070 — overriding template ~a: parameter ~a ~
                        disagrees with the overridden one on required="
                       (message-component-name name) (message-component-name pname)))))))))))))

(defun override-target-key (decl)
  "The key, in the used package's visibility table, of the component the
   xsl:override child DECL overrides — COMPONENT-KEY's, with a function's
   ARITY its xsl:param count (XSLT 3.0 §10.3.4 Visibility and Overriding of
   Functions: \"a stylesheet function with the same expanded QName and arity
   in the package referenced\") — or NIL for a child that names no component.
   Its name is resolved as the used package filed it: a variable under its
   RAW spelling (RESOLVE-VARIABLE-NAME), every other kind canonical, each
   against DECL's own in-scope bindings. CHECK-OVERRIDE-TARGET's and
   OVERRIDDEN-COMPONENT-VISIBILITY's one key."
  (let* ((kind (override-component-kind (nav:local-name decl)))
         (raw-name (and kind (attr-value decl nil "name"))))
    (when raw-name
      (cl-xml-vocabularies/eqname:component-key
       kind
       (if (equal kind "variable")
           (resolve-variable-name raw-name decl)
           (resolve-component-name raw-name decl))
       (and (equal kind "function")
            (count-if (lambda (c) (xsl-element-p c "param"))
                      (nav:child-nodes decl)))))))

(defun check-override-target (decl used)
  "XTSE3058 and XTSE3060 for one xsl:override child, plus XTSE3070 via
   CHECK-OVERRIDE-SIGNATURE.

   §3.5.3.3: an override child must be HOMONYMOUS with some component
   of the used package (else XTSE3058), and that component must be
   public or abstract (else XTSE3060) — private and final are, in
   their different ways, exactly the visibilities that say \"not
   yours to replace\".

   Both questions are answered from the used package's own visibility
   table, which RECORD-VISIBILITY files every component kind into, so
   one lookup serves all five kinds rather than five per-kind table
   searches."
  ;; ▶ Resolved, not lexical — this used to be the exact gap this
  ;; comment described (matching by written prefix, false-negative
  ;; whenever an override named its target through a different prefix
  ;; than the used package declared it with). USED's visibility table
  ;; is now filed under resolved names throughout (RECORD-VISIBILITY's
  ;; every caller), so DECL's own target name has to be resolved
  ;; against DECL's in-scope bindings — not the used package's — to
  ;; meet it: an xsl:override child's prefixes are the USING package's
  ;; own, per its own xmlns declarations.
  (let* ((local (nav:local-name decl))
         (kind (override-component-kind local))
         (raw-name (and kind (attr-value decl nil "name")))
         ;; Per KIND, the way the used package filed it: variables
         ;; are recorded under their RAW spelling (see
         ;; RESOLVE-VARIABLE-NAME), every other kind canonical. A
         ;; canonical `Q{}var` looked up against a `variable|var` entry
         ;; raised XTSE3058 "not homonymous" for an override that was
         ;; (override-v-006/007, accept-041b.., rung 3 phase 3 review).
         (name (and raw-name
                    (if (equal kind "variable")
                        (resolve-variable-name raw-name decl)
                        (resolve-component-name raw-name decl)))))
    ;; A template RULE in xsl:override adds rules to a MODE of the used
    ;; package, and only a public mode admits them: a final or private
    ;; mode is XTSE3060 like any other component (override-m-002: `m2'
    ;; final; override-m-003: `m1' private). Each named mode token is
    ;; asked of USED's table; #default / #all / #current name no mode
    ;; of the used package here and are left alone.
    (when (and (xsl-element-p decl "template") (attr-value decl nil "match"))
      (dolist (tok (split-whitespace (or (attr-value decl nil "mode") "")))
        (unless (char= (char tok 0) #\#)
          (let ((vis (gethash (cl-xml-vocabularies/eqname:component-key
                               "mode" (resolve-component-name tok decl))
                              (or (xslt-stylesheet-visibility used)
                                  (make-hash-table :test 'equal)))))
            (when (member vis '(:final :private))
              (xslt-compile-error
                "XTSE3060 — xsl:override adds a template rule to mode ~a, which is ~(~a~) ~
                 in the used package"
                tok vis))))))
    ;; No name = a match-only template rule, which §3.5.4 handles
    ;; separately and which has no symbolic identity to check.
    (when (and kind name)
      ;; A function is named with its ARITY, its xsl:param count (XSLT 3.0
      ;; §10.3.4 Visibility and Overriding of Functions: \"a stylesheet
      ;; function with the same expanded QName and arity in the package
      ;; referenced\"), the key RECORD-VISIBILITY filed it under.
      (let ((visibility (gethash (override-target-key decl)
                                 (or (xslt-stylesheet-visibility used)
                                     (make-hash-table :test 'equal)))))
        (unless visibility
          (xslt-compile-error
            "XTSE3058 — xsl:override declares ~a ~a, which is not homonymous ~
             with any component of the used package"
            kind (cl-xml-vocabularies/eqname:name-string name)))
        (unless (member visibility '(:public :abstract))
          (xslt-compile-error
            "XTSE3060 — xsl:override declares ~a ~a, whose visibility in the ~
             used package is ~(~a~); only a public or abstract component may ~
             be overridden" kind (cl-xml-vocabularies/eqname:name-string name) visibility))
        (check-override-signature decl kind name used)))))

(defun overridden-component-visibility (elem)
  "The visibility, in the used package, of the component overridden by the
   xsl:override child that contains (or is) the stylesheet element ELEM, or
   NIL when ELEM is in no such child. Read from the DOM and the package
   library, so a static check that meets a reference to xsl:original with its
   element can ask what that reference names without carrying the override
   to it."
  (let ((decl (loop for n = elem then (nav:parent-node n)
                    while (and n (eq (nav:node-type n) :element))
                    when (let ((p (nav:parent-node n)))
                           (and p (eq (nav:node-type p) :element)
                                (xsl-element-p p "override")))
                      return n)))
    (when decl
      (let* ((use (nav:parent-node (nav:parent-node decl)))
             (used (and use (eq (nav:node-type use) :element)
                        (xsl-element-p use "use-package")
                        (find-package-in-library (attr-value use nil "name")
                                                 (attr-value use nil "package-version"))))
             (key (override-target-key decl)))
        (and used key
             (gethash key (or (xslt-stylesheet-visibility used)
                              (make-hash-table :test 'equal))))))))

(defun refuse-original-of-abstract (elem what)
  "XTSE3075 when the reference to xsl:original at the stylesheet element ELEM
   (WHAT names its form, for the message) stands in an overriding declaration
   whose overridden component is abstract.
   spec:xslt-30#err-XTSE3075 (implements) “It is a static error to use the component reference xsl:original when the overridden component has visibility=\"abstract\".”
   Called where each kind's reference is met at compile time: a function's
   static call or named reference (CHECK-FUNCTION-REFERENCES, through
   CHECK-XSL-ORIGINAL-FUNCTION-REFERENCE), a template's
   xsl:call-template (CHECK-TEMPLATE-REFERENCES), an attribute set's
   use-attribute-sets (CHECK-ATTRIBUTE-SET-REFERENCES, OVERRIDE-ATTRIBUTE-SET)
   and a variable's $xsl:original (OVERRIDE-GLOBAL). Until internal record of 2026-12-06 none
   was: the reference reached the abstract original at run time (XTDE3052),
   or nothing when it was not evaluated (s1-cells.txt F11b, F11s, O-*)."
  (when (eq (overridden-component-visibility elem) :abstract)
    (let ((*compile-element* elem))
      (xslt-compile-error
       "XTSE3075 — ~a refers to xsl:original, and the component it overrides is ~
        abstract in the used package (XSLT 3.0 §3.5.3.4)"
       what))))

(defun substitute-original-variable (ir hidden)
  "IR with every reference to the variable xsl:original renamed to
   HIDDEN, the lexical name INSTALL-ORIGINAL-GLOBAL filed the
   overridden variable under. Variables are the one component kind
   resolved by NAME against an alist rather than through a component
   object, so a global variable override's `$xsl:original' is rewritten
   at compile time instead of answered at run time (§3.5.3.4: \"the
   in-scope variables includes a mapping from the name xsl:original to
   the declared type of the overridden variable\"). A full tree copy —
   the IR is small, and a shared cons would rewrite the used package's
   own copy."
  (cond ((atom ir) ir)
        ((and (eq (car ir) :variable)
              (or (equal (second ir) "xsl:original")
                  (eq (second ir) +xsl-original-name+)))
         (list* :variable hidden (cddr ir)))
        (t (cons (substitute-original-variable (car ir) hidden)
                 (substitute-original-variable (cdr ir) hidden)))))

(defun install-original-global (global original vname clone state)
  "The hidden component for an overridden global variable or
   parameter: ORIGINAL's declaration re-filed under a hidden name in
   CLONE's globals (evaluated there, in the used package's own scope)
   and in STATE's (delegating to CLONE through its HOME slot), and
   GLOBAL's initializer rewritten so its `$xsl:original' names it.
   The hidden name is in the XSLT namespace with a `|' in its local
   part, which no NCName can spell, so it collides with nothing.
   Global entries are (tag kind name source &optional as-type home),
   NAME the interned name symbol every other entry carries — so the
   hidden name is the same symbol in the entry, in the rewritten
   reference, and in ORDER-GLOBALS-BY-DEPENDENCY's scan."
  (let ((hidden (xeval:name-symbol
                  (format nil "Q{~a}original|~a" +xsl-namespace+ vname))))
    (let ((rewritten (substitute-original-variable (fourth global) hidden)))
      ;; Only an initializer that READS `$xsl:original' needs the hidden
      ;; component. Installed regardless, it was evaluated regardless — and
      ;; the hidden copy of an overridden REQUIRED parameter, supplied by no
      ;; one, raised XTDE0700 (override-v-010).
      (when (equal rewritten (fourth global))
        (record-original global original)
        (return-from install-original-global nil))
      (setf (fourth global) rewritten))
    (record-original global original)
    ;; the original's as= plan, eighth, travels with it (internal record of 2026-12-16)
    (push (list* (first original) (second original) hidden (fourth original) (fifth original)
                 (and (eighth original) (list nil nil (eighth original))))
          (xslt-stylesheet-globals clone))
    (push (list* (first original) (second original) hidden (fourth original) (fifth original) clone
                 (and (eighth original) (list nil (eighth original))))
          (compile-state-globals state))
    hidden))

(defun override-function (decl clone state functions)
  "APPLY-OVERRIDES' xsl:function branch: DECL compiled, homed in the using package (marker), filed under name and arity in the clone's FUNCTIONS and this package's own table, its original recorded for xsl:original. Split out by the complexity ratchet (2026-09-05)."
  (declare (ignorable CLONE STATE FUNCTIONS))
  (let ((fn (compile-xsl-function decl)))
    ;; §3.5.3.3: the overriding function is a component
    ;; of the USING package, so its body resolves names
    ;; there — including that package's own private
    ;; functions (override-f-017's `p:action`). Homed in
    ;; the CLONE it saw only the library. The marker is
    ;; resolved by HOME-USING-PACKAGE-COMPONENTS once the
    ;; using package's struct exists.
    (setf (xslt-function-home fn) :using-package-root)
    ;; §3.5.3.4: xsl:original inside FN is the function
    ;; this replaces — see *COMPONENT-ORIGINALS*.
    ;; The hidden component runs in the LIBRARY's scope
    ;; (its body may call the library's private
    ;; functions — override-f-016's p:f-private), so the
    ;; original is re-homed in the clone; a copy, because
    ;; the library's own table keeps the un-homed one.
    (let ((orig (gethash (cl-xml-vocabularies/eqname:function-key
                           (xslt-function-name fn)
                           (length (xslt-function-params fn)))
                         functions)))
      (when orig
        (let ((hidden (copy-xslt-function orig)))
          (setf (xslt-function-home hidden)
                (or (xslt-function-home orig) clone))
          (record-original fn hidden))))
    ;; Under name/arity AND bare name, in the clone's
    ;; table and this package's own — see
    ;; FILE-USER-FUNCTION for the defect one spelling bought.
    (file-user-function functions fn)
    (file-user-function (compile-state-user-functions state) fn)
    ;; :OVERRIDE, not the default :LOCAL — an override
    ;; legitimately coexists with the component it
    ;; replaces, so it must not count as a second
    ;; source for XTSE3050. See
    ;; CHECK-COMPONENT-CONFLICTS.
    (record-visibility state "function"
                       (xslt-function-name fn) decl
                       (length (xslt-function-params fn))
                       :override)))

(defun %refuse-apply-imports-in-override (decl tmpl)
  "XTSE3460, verbatim: \"It is a static error if an xsl:apply-imports
   element appears in a template rule declared within an xsl:override
   element. (To invoke the template rule that is being overridden,
   xsl:next-match should therefore be used.)\" TMPL is DECL compiled; a
   template RULE is one with a pattern. Never raised until 2026-10-06:
   the run went on to the entry-point check and answered XTDE0040
   (XSLT30TS error-3460a)."
  (when (and (xslt-template-pattern tmpl)
             (some (lambda (n) (xsl-element-p n "apply-imports"))
                   (nav:axis-descendant decl)))
    (xslt-compile-error
      "XTSE3460 — xsl:apply-imports in a template rule declared within ~
       xsl:override; use xsl:next-match to invoke the overridden rule")))

(defun override-template (decl clone state precedence named)
  "APPLY-OVERRIDES' xsl:template branch: a NAMED override replaces the component inside the clone (NAMED) and this package; a template RULE is registered in both tables at the override precedence (§3.5.4 @rule-registered-in-both). Split out by the complexity ratchet (2026-09-05)."
  (declare (ignorable CLONE STATE PRECEDENCE NAMED))
  (multiple-value-bind (tmpl explicit-priority-p modes)
      (compile-template
        decl (incf (compile-state-doc-order-counter state)))
    ;; XTSE3440, verbatim: "In the case of a template
    ;; rule ... appearing as a child of xsl:override, it
    ;; is a static error if the list of modes in the
    ;; mode attribute contains #all or #unnamed, or if
    ;; it contains #default and the default mode is the
    ;; unnamed mode, or if the mode attribute is omitted
    ;; when the default mode is the unnamed mode." Every
    ;; clause is one of two keys once resolved: :ALL, or
    ;; :DEFAULT (which is what #unnamed, a #default that
    ;; resolves to the unnamed mode, and an omitted
    ;; attribute under an unnamed default all become).
    (when (and (xslt-template-pattern tmpl)
               (or (member :all modes) (member :default modes)))
      (xslt-compile-error
        "XTSE3440 — a template rule in xsl:override must name ~
         only modes of the used package, not #all or the ~
         unnamed mode (mode=~s)"
        (or (attr-value decl nil "mode") "<absent>")))
    (%refuse-apply-imports-in-override decl tmpl)
    (when (xslt-template-name tmpl)
      ;; The overriding template is a component of THIS package, with its
      ;; declared visibility — filed like the function, variable and
      ;; attribute-set branches do (:OVERRIDE, excluded from XTSE3050).
      ;; It was the one branch that never did, so a package re-exporting
      ;; a template it overrides public (override-103's `t') exported
      ;; nothing, and a package using IT found no `t' (override-t-003a).
      (record-visibility state "template" (xslt-template-name tmpl) decl nil :override)
      ;; §3.5.3.3: a NAMED override genuinely "replaces
      ;; a component inside the used package" — HOME
      ;; stays CLONE so that internal calls resolve in
      ;; the library's own scope, matching what a
      ;; caller reaching it BY NAME (already redirected
      ;; to this override via NAMED's hash-table swap
      ;; below) expects. NOT set for the match-pattern
      ;; case below — §3.5.4 @governs-template-rules governs template RULES
      ;; differently, and next-match-037 confirms it:
      ;; the override's OWN un-prefixed
      ;; xsl:call-template must resolve against the
      ;; USING package (where "ttt" is actually
      ;; declared), not the library HOME would have
      ;; redirected it to.
      (setf (xslt-template-home tmpl) clone)
      ;; …but its CODE is this package's: a doc() in it is preprocessed
      ;; by this package's rules (*COMPONENT-DECLARING-PACKAGES*).
      (record-declaring-package tmpl :using-package-root)
      ;; §3.5.3.4: <xsl:call-template name="xsl:original"/>
      ;; inside TMPL reaches the template this replaces.
      (let ((orig (gethash (xslt-template-name tmpl) named)))
        (when orig
          (let ((hidden (copy-xslt-template orig)))
            (setf (xslt-template-home hidden)
                  (or (xslt-template-home orig) clone))
            (record-original tmpl hidden))))
      (setf (gethash (xslt-template-name tmpl) named) tmpl)
      (setf (gethash (xslt-template-name tmpl)
                     (compile-state-named state))
            tmpl))
    (when (xslt-template-pattern tmpl)
      ;; See EXPAND-UNION-TEMPLATE: a union pattern is
      ;; several coexisting rules, not one averaged one.
      ;; .HOME is the marker :USING-PACKAGE-ROOT — NOT
      ;; CLONE (the named-component case above, a true
      ;; by-identity replacement inside the library) and
      ;; NOT NIL. NIL means "inherit the caller's
      ;; scope", which is wrong whenever the override is
      ;; reached by dispatch from INSIDE a library-homed
      ;; template (the library's own "doc" rule calling
      ;; apply-templates): the override would then
      ;; resolve ITS OWN names against the library
      ;; rather than the using package that declared it
      ;; — next-match-037's `xsl:call-template
      ;; name="ttt"`, where "ttt" is a top-level named
      ;; template of the USING stylesheet, is exactly
      ;; that. The using package's own struct does not
      ;; exist yet at this point in compilation, so the
      ;; marker stands in and EXECUTE-TEMPLATE-BODY
      ;; resolves it against the context's
      ;; PRINCIPAL-STYLESHEET at runtime.
      ;;
      ;; Registered in TWO tables — this using
      ;; package's own (STATE) and the used package's
      ;; CLONE — because dispatch can reach the rule
      ;; through either: ordinary dispatch from the
      ;; using package's code reads the former, while a
      ;; library-homed template's OWN internal
      ;; apply-templates reads the latter (EXECUTE-
      ;; TEMPLATE-BODY rebinds the running context's
      ;; stylesheet to a template's .HOME for its body).
      ;; Per §3.5.4 @override-wins-in-both the override must win in both.
      ;;
      ;; ONE OBJECT, ONE PRECEDENCE, in both — not two
      ;; copies at two values. SELECT-NEXT-MATCH
      ;; excludes the current rule by `eq` OR by
      ;; better-or-equal rank, so two distinct copies
      ;; at DIFFERENT precedences defeat both tests at
      ;; once: dispatched via CLONE's copy, the STATE
      ;; copy is neither `eq` to it nor better than it,
      ;; making the override its own best next-match
      ;; candidate and re-entering itself forever. That
      ;; is exactly what a first attempt here did
      ;; (measured: next-match-036/040 emitted a doubled
      ;; `<tag2><tag2>`). Sharing the object makes `eq`
      ;; catch it from whichever table it was reached
      ;; through.
      ;;
      ;; The shared value is a SENTINEL above every real
      ;; precedence, because the two tables are separate
      ;; precedence spaces that cannot be reconciled by
      ;; picking a number in either: COMPILE-STYLESHEET
      ;; starts each stylesheet object's counter fresh
      ;; at 1000, so the library's own rules sit at 1000
      ;; in CLONE while merged library content sits at
      ;; 999 in STATE — the same rules, two numbers. A
      ;; sentinel outranks both without needing them to
      ;; agree. It cannot wrongly outrank a using-package
      ;; rule of its own, either: §3.5.4 @confined-to-overriding-package confines the
      ;; using package's rules for an accepted mode to
      ;; xsl:override children (they ARE these rules),
      ;; and the unnamed mode is package-local, so no
      ;; competing top-level rule in that mode exists.
      ;;
      ;; PROCESS-USE-PACKAGE's own outer merge reads the
      ;; ORIGINAL, PRE-CLONE template list it captured
      ;; itself, so this is not registered a third time
      ;; there. Found via next-match-036/037/040.
      (dolist (rule (assign-branch-document-order
                      ;; Per mode too — this path was
                      ;; missed when the list support
                      ;; landed, and bound only two of
                      ;; COMPILE-TEMPLATE's three values,
                      ;; so an override in `m1 m2` was a
                      ;; rule in m1 alone (review,
                      ;; 2026-08-22).
                      (expand-template-modes
                        (expand-union-template tmpl explicit-priority-p)
                        modes)
                      state))
        (setf (xslt-template-import-precedence rule)
              +override-rule-precedence+
              (xslt-template-home rule) :using-package-root)
        (push rule (compile-state-templates state))
        (push rule (xslt-stylesheet-templates clone))))))

(defun override-global (decl local clone state used)
  "APPLY-OVERRIDES' xsl:variable / xsl:param branch: the override replaces the global in the clone and joins this package, with the hidden original installed for $xsl:original (INSTALL-ORIGINAL-GLOBAL) unless the original is abstract. Split out by the complexity ratchet (2026-09-05)."
  (declare (ignorable LOCAL CLONE STATE USED))
  (let* ((global (compile-global-decl
                   decl (if (equal local "param") :param :variable)))
         ;; NO home stamp here, unlike the function/
         ;; template override cases just above: this
         ;; global is pushed into BOTH clone's own list
         ;; AND this package's (state's) — stamping
         ;; home=clone made evaluating clone's globals
         ;; (via PACKAGE-GLOBALS, e.g. from some OTHER
         ;; package using this same library) delegate
         ;; back to package-globals(clone) for this
         ;; very entry, before clone's own computation
         ;; had finished and cached — unbounded
         ;; recursion, caught by a stack-exhaustion
         ;; crash on the first survey run. The override
         ;; is evaluated directly, as part of whichever
         ;; stylesheet's own dependency-ordered pass
         ;; reaches it (see EVALUATE-GLOBALS's HOME
         ;; branch, which is guarded against exactly
         ;; this self-reference as defense in depth).
         ;; RESOLVED — must agree with the .NAME
         ;; COMPILE-GLOBAL-DECL just baked into GLOBAL
         ;; (third global) two lines below, both for the
         ;; REMOVE (which matches by :KEY #'THIRD, i.e.
         ;; against the resolved name) and for
         ;; RECORD-VISIBILITY, same reason as the
         ;; non-override "variable" branch above.
         (raw (attr-value decl nil "name"))
         ;; RESOLVE-VARIABLE-NAME — the same spelling
         ;; COMPILE-GLOBAL-DECL baked into GLOBAL's
         ;; third slot, which the REMOVE below matches
         ;; by. See the non-override branch.
         (vname (if raw (resolve-variable-name raw decl) raw)))
    ;; §3.5.3.4: `$xsl:original' in GLOBAL's initializer is
    ;; the variable this replaces — INSTALL-ORIGINAL-GLOBAL
    ;; files it under a hidden name and rewrites the
    ;; reference, BEFORE the replacement below drops it.
    ;; XTSE3075 when the initializer reads `$xsl:original' (the reference
    ;; SUBSTITUTE-ORIGINAL-VARIABLE rewrites) and the original is abstract
    (let ((probe (make-symbol "PROBE")))
      (when (%tree-contains-p (substitute-original-variable (fourth global) probe) probe)
        (refuse-original-of-abstract decl "$xsl:original")))
    (let ((original (find vname (xslt-stylesheet-globals clone)
                          :key #'third :test #'equal)))
      ;; Not for an ABSTRACT original: it has no body to
      ;; be the hidden component (XTSE3075 forbids the
      ;; reference), and evaluating its empty declaration
      ;; under its as= is XTTE0570 (override-v-001).
      (when (and original
                 (not (eq (gethash (cl-xml-vocabularies/eqname:component-key "variable" vname)
                                   (or (xslt-stylesheet-visibility used)
                                       (make-hash-table :test 'equal)))
                          :abstract)))
        (install-original-global global original vname clone state)))
    (setf (xslt-stylesheet-globals clone)
          (cons global
                (remove vname (xslt-stylesheet-globals clone)
                        :key #'third :test #'equal)))
    (push global (compile-state-globals state))
    ;; evaluated in CLONE's globals pass, its as= naming THIS package's
    ;; types (override-v-005's `u2'): SCOPE-OVERRIDE-CLONES (internal record of 2026-12-05 C3)
    (pushnew clone (compile-state-override-clones state) :test #'eq)
    ;; :OVERRIDE — see the function branch above.
    (record-visibility state "variable" vname decl nil
                       :override)))

(defun override-attribute-set (decl clone state precedence asets)
  "APPLY-OVERRIDES' xsl:attribute-set branch. Split out by the complexity ratchet (2026-09-05)."
  (declare (ignorable CLONE STATE PRECEDENCE ASETS))
  ;; §3.5.3.3: the overriding set replaces the used
  ;; package's declaration list for that name outright
  ;; ("Attribute sets defined in different packages are
  ;; never merged by virtue of having the same name") —
  ;; in the clone, so the library's own use-attribute-
  ;; sets reach it, and in this package, through the
  ;; same precedence-ordered registration
  ;; PROCESS-TOP-LEVEL-DECL uses. §3.5.3.4: xsl:original
  ;; in its use-attribute-sets is the replaced set.
  (let* ((aset (compile-attribute-set decl))
         (aname (xslt-attribute-set-name aset)))
    (when (member +xsl-original-name+ (xslt-attribute-set-use-sets aset))
      (refuse-original-of-abstract decl "xsl:attribute-set use-attribute-sets"))
    ;; (set . clone): APPLY-ATTRIBUTE-SETS resolves the
    ;; original's own use-attribute-sets chain in the
    ;; library's table (override-as-002 reaches as-private
    ;; through it), and an attribute set has no home slot.
    (let ((orig (first (gethash aname asets))))
      (when orig (record-original aset (cons orig clone))))
    (setf (gethash aname asets) (list aset))
    (if *attribute-set-decls*
        (push (cons precedence aset)
              (gethash aname *attribute-set-decls*))
        (setf (gethash aname (compile-state-attribute-sets state))
              (list aset)))
    (record-visibility state "attribute-set" aname decl nil
                       :override)))

(defun check-duplicate-overrides (overrides)
  "The children of one xsl:override are declarations of the using package
   at ONE import precedence, so two of them with one identity are the
   ordinary duplicate-declaration errors: XTSE0770 for functions (same
   name and arity — override-f-019), XTSE0630 for global variables and
   parameters, XTSE0660 for named templates."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (decl overrides)
      (let* ((local (nav:local-name decl))
             (kind (override-component-kind local))
             (raw (and kind (attr-value decl nil "name"))))
        (when (and raw (member kind '("function" "variable" "template") :test #'equal))
          (let* ((name (if (equal kind "variable")
                           (resolve-variable-name raw decl)
                           (resolve-component-name raw decl)))
                 (arity (and (equal kind "function")
                             (count-if (lambda (c) (xsl-element-p c "param"))
                                       (nav:child-nodes decl))))
                 (key (list kind (cdr (cl-xml-vocabularies/eqname:component-key kind name)) arity)))
            (when (gethash key seen)
              (xslt-compile-error
                "~a — xsl:override declares ~a ~a~@[#~d~] twice"
                (cond ((equal kind "function") "XTSE0770")
                      ((equal kind "variable") "XTSE0630")
                      (t "XTSE0660"))
                kind raw arity))
            (setf (gethash key seen) t)))))))

(defstruct (rehome-pass (:copier nil) (:predicate nil))
  "What the steps of one REHOME-THROUGH-NESTED-CLONES share: CLONE, the used package's clone the
   overrides were installed in; REPLACEMENTS, its entries that are not the used package's, each
   (TABLE KEY NEW OLD VIS-KEY) (REHOME-OVERRIDE-REPLACEMENTS); MEMO, each home already visited to
   the home its components now run in (REHOME-REMAP). Until internal record of 2026-12-08 these were the closure of
   that function's local functions; hoisted, each step named, for the complexity ratchet."
  clone
  replacements
  (memo (make-hash-table :test 'eq)))

(defun rehome-table-diffs (table clone-table used-table vis-key-of)
  "The entries of CLONE-TABLE that are not USED-TABLE's under the same key, each
   (TABLE KEY NEW OLD VIS-KEY), VIS-KEY by (VIS-KEY-OF KEY NEW); NIL when CLONE-TABLE is."
  (when clone-table
    (loop for k being the hash-keys of clone-table using (hash-value v)
          for old = (and used-table (gethash k used-table))
          unless (eq v old)
            collect (list table k v old (funcall vis-key-of k v)))))

(defun rehome-override-replacements (clone used)
  "What APPLY-OVERRIDES installed in CLONE in place of USED's components: every entry of CLONE's
   function, named-template and attribute-set tables and of its globals that is not USED's, each
   (TABLE KEY NEW OLD VIS-KEY), TABLE one of :FUNCTIONS :NAMED :ASETS :GLOBALS and VIS-KEY its
   key in a visibility table."
  (append
   (rehome-table-diffs :functions (xslt-stylesheet-user-functions clone)
                       (xslt-stylesheet-user-functions used)
                       (lambda (k v) (declare (ignore k))
                         (cl-xml-vocabularies/eqname:component-key
                          "function" (xslt-function-name v) (length (xslt-function-params v)))))
   (rehome-table-diffs :named (xslt-stylesheet-named-templates clone)
                       (xslt-stylesheet-named-templates used)
                       (lambda (k v) (declare (ignore v))
                         (cl-xml-vocabularies/eqname:component-key "template" k)))
   (rehome-table-diffs :asets (xslt-stylesheet-attribute-sets clone)
                       (xslt-stylesheet-attribute-sets used)
                       (lambda (k v) (declare (ignore v))
                         (cl-xml-vocabularies/eqname:component-key "attribute-set" k)))
   (loop for g in (xslt-stylesheet-globals clone)
         for old = (find (third g) (xslt-stylesheet-globals used) :key #'third :test #'equal)
         unless (eq g old)
           collect (list :globals (third g) g old
                         (cl-xml-vocabularies/eqname:component-key "variable" (third g))))))

(defun rehome-home-of (table x)
  "The home of X, an entry of TABLE (:FUNCTIONS :NAMED :RULES :ASETS :GLOBALS): the compiled
   stylesheet its references bind in, or NIL. An attribute set's entry is its list of
   declarations, homed by the first."
  (case table
    (:functions (xslt-function-home x))
    ((:named :rules) (xslt-template-home x))
    (:asets (and (consp x) (xslt-attribute-set-home (first x))))
    (:globals (sixth x))))

(defun rehome-rehomed (table x h2)
  "A copy of X, an entry of TABLE, homed in H2, its side tables carried
   (CARRY-COMPONENT-RECORDS)."
  (ecase table
    (:functions (let ((c (carry-component-records x (copy-xslt-function x))))
                  (setf (xslt-function-home c) h2) c))
    ((:named :rules) (let ((c (carry-component-records x (copy-xslt-template x))))
                       (setf (xslt-template-home c) h2) c))
    (:asets (mapcar (lambda (d) (let ((c (copy-xslt-attribute-set d)))
                                  (setf (xslt-attribute-set-home c) h2) c))
                    x))
    (:globals (append (subseq x 0 5) (list h2) (nthcdr 6 x)))))

(defun rehome-same-lineage-p (table x old h)
  "True when X, H's entry in TABLE, is the component OLD (the used package's entry) came from:
   the same object, a copy homed where OLD is, or H's own original (homed nowhere) of a copy
   homed in H."
  (or (eq x old)
      (let ((old-home (and old (rehome-home-of table old)))
            (x-home (rehome-home-of table x)))
        (and (xslt-stylesheet-p old-home)
             (or (eq x-home old-home)
                 (and (null x-home) (eq old-home h)))))))

(defun rehome-remap (pass h)
  "The home H's components now run in, for the REHOME-PASS PASS: H itself when it is not a
   compiled stylesheet or is the clone, else H's copy with the replacements installed
   (REHOME-COPY), made once (the memo). A cycle answers H itself."
  (let ((memo (rehome-pass-memo pass)))
    (cond ((not (xslt-stylesheet-p h)) h)
          ((eq h (rehome-pass-clone pass)) h)
          ((nth-value 1 (gethash h memo)) (gethash h memo))
          (t (setf (gethash h memo) h) ; a cycle answers H itself
             (setf (gethash h memo) (rehome-copy pass h))))))

(defun rehome-entries (h)
  "Every (TABLE . X) H holds: its function, named-template and attribute-set table entries, its
   globals and its template rules."
  (let ((out '()))
    (loop for (table . get) in (list (cons :functions #'xslt-stylesheet-user-functions)
                                     (cons :named #'xslt-stylesheet-named-templates)
                                     (cons :asets #'xslt-stylesheet-attribute-sets))
          for tbl = (funcall get h)
          when tbl do (maphash (lambda (k v) (declare (ignore k)) (push (cons table v) out)) tbl))
    (dolist (g (xslt-stylesheet-globals h)) (push (cons :globals g) out))
    (dolist (r (xslt-stylesheet-templates h)) (push (cons :rules r) out))
    out))

(defun rehome-lineage-matches (pass h)
  "The replacements of PASS whose entry in H is of the same lineage (REHOME-SAME-LINEAGE-P),
   each (X TABLE KEY NEW OLD VIS-KEY), X being H's entry."
  (loop for rep in (rehome-pass-replacements pass)
        for (table key nil old) = rep
        for x = (if (eq table :globals)
                    (find key (xslt-stylesheet-globals h) :key #'third :test #'equal)
                    (let ((tbl (ecase table
                                 (:functions (xslt-stylesheet-user-functions h))
                                 (:named (xslt-stylesheet-named-templates h))
                                 (:asets (xslt-stylesheet-attribute-sets h)))))
                      (and tbl (gethash key tbl))))
        when (and x (rehome-same-lineage-p table x old h))
          collect (cons x rep)))

(defun rehome-target (pass vh h h2)
  "Where an entry of H homed in VH now runs, H being copied to H2: H2 for H's own, the remap of
   any other stylesheet home (REHOME-REMAP), VH itself otherwise."
  (cond ((eq vh h) h2)
        ((xslt-stylesheet-p vh) (rehome-remap pass vh))
        (t vh)))

(defun rehome-moves-p (pass h)
  "True when a component H holds is homed further down, in a home that moves (REHOME-REMAP
   answers another)."
  (some (lambda (e)
          (let ((vh (rehome-home-of (car e) (cdr e))))
            (and (xslt-stylesheet-p vh) (not (eq vh h))
                 (not (eq vh (rehome-remap pass vh))))))
        (rehome-entries h)))

(defun rehome-copy-table (tbl)
  "A fresh hash table with TBL's test and entries, or NIL when TBL is."
  (and tbl (let ((new (make-hash-table :test (hash-table-test tbl))))
             (maphash (lambda (k v) (setf (gethash k new) v)) tbl)
             new)))

(defun rehome-install (table key new vis-key fns named asets vis)
  "Install NEW under KEY in the copied table TABLE names (FNS, NAMED or ASETS), and make it
   public in the copied visibility table VIS where it was abstract (override-t-003a's
   `t-abstract')."
  (setf (gethash key (ecase table (:functions fns) (:named named) (:asets asets)))
        new)
  (when (and vis (eq (gethash vis-key vis) :abstract))
    (setf (gethash vis-key vis) :public)))

(defun rehome-table-unless-installed (pass table tbl installed h h2)
  "Re-home, in place, every entry of TBL (H's TABLE, copied for H2) that is not one of INSTALLED
   (the replacements, CLONE's, homed where they are) and whose home moves (REHOME-TARGET)."
  (when tbl
    (loop for k being the hash-keys of tbl using (hash-value v)
          unless (member v installed :test #'eq)
            do (let* ((vh (rehome-home-of table v)) (vh2 (rehome-target pass vh h h2)))
                 (unless (eq vh vh2)
                   (setf (gethash k tbl) (rehome-rehomed table v vh2)))))))

(defun rehome-build-copy (pass h matches)
  "H's copy H2, recorded in PASS's memo first: MATCHES (REHOME-LINEAGE-MATCHES) installed in
   copies of H's tables, then every other component re-homed where its home moves — the tables,
   then the template rules, then the globals, in that order (each REHOME-TARGET may copy a home
   further down)."
  (let* ((h2 (copy-xslt-stylesheet h))
         (fns (rehome-copy-table (xslt-stylesheet-user-functions h)))
         (named (rehome-copy-table (xslt-stylesheet-named-templates h)))
         (asets (rehome-copy-table (xslt-stylesheet-attribute-sets h)))
         (vis (rehome-copy-table (xslt-stylesheet-visibility h)))
         (globals (copy-list (xslt-stylesheet-globals h)))
         (installed '()))
    (setf (gethash h (rehome-pass-memo pass)) h2)
    (loop for (x table key new nil vis-key) in matches
          do (push new installed)
             (if (eq table :globals)
                 (setf globals (substitute new x globals :test #'eq))
                 (rehome-install table key new vis-key fns named asets vis)))
    ;; the installed replacements are CLONE's, homed where they are
    (rehome-table-unless-installed pass :functions fns installed h h2)
    (rehome-table-unless-installed pass :named named installed h h2)
    (rehome-table-unless-installed pass :asets asets installed h h2)
    (let ((rules (mapcar (lambda (r) (let ((rh2 (rehome-target pass (xslt-template-home r) h h2)))
                                       (if (eq rh2 (xslt-template-home r)) r (rehome-rehomed :rules r rh2))))
                         (xslt-stylesheet-templates h))))
      (setf (xslt-stylesheet-user-functions h2) fns
            (xslt-stylesheet-named-templates h2) named
            (xslt-stylesheet-attribute-sets h2) asets
            (xslt-stylesheet-visibility h2) vis
            (xslt-stylesheet-globals h2)
            (mapcar (lambda (g) (if (member g installed :test #'eq) g
                                    (let ((gh2 (rehome-target pass (sixth g) h h2)))
                                      (if (eq gh2 (sixth g)) g (rehome-rehomed :globals g gh2)))))
                    globals))
      (unless (every #'eq rules (xslt-stylesheet-templates h))
        (setf (xslt-stylesheet-templates h2) rules
              (xslt-stylesheet-template-table h2) (build-template-table rules))))
    h2))

(defun rehome-copy (pass h)
  "H itself when nothing in it changes — no replacement of its lineage (REHOME-LINEAGE-MATCHES)
   and no component homed further down that moves (REHOME-MOVES-P) — else its copy with the
   replacements installed and everything re-homed (REHOME-BUILD-COPY)."
  (let ((matches (rehome-lineage-matches pass h)))
    (if (and (null matches) (not (rehome-moves-p pass h)))
        h
        (rehome-build-copy pass h matches))))

(defun rehome-clone-own (pass)
  "Re-home, in place, PASS's clone's own entries homed elsewhere whose home moves (REHOME-REMAP):
   its function, named-template and attribute-set tables, then its globals, then its template
   rules."
  (let ((clone (rehome-pass-clone pass)))
    (dolist (spec (list (cons :functions #'xslt-stylesheet-user-functions)
                        (cons :named #'xslt-stylesheet-named-templates)
                        (cons :asets #'xslt-stylesheet-attribute-sets)))
      (let ((tbl (funcall (cdr spec) clone)))
        (when tbl
          (loop for k being the hash-keys of tbl using (hash-value v)
                for vh = (rehome-home-of (car spec) v)
                for vh2 = (rehome-remap pass vh)
                unless (eq vh vh2)
                  do (setf (gethash k tbl) (rehome-rehomed (car spec) v vh2))))))
    (setf (xslt-stylesheet-globals clone)
          (mapcar (lambda (g) (let ((gh2 (rehome-remap pass (sixth g))))
                                (if (eq gh2 (sixth g)) g (rehome-rehomed :globals g gh2))))
                  (xslt-stylesheet-globals clone))
          (xslt-stylesheet-templates clone)
          (mapcar (lambda (r) (let ((rh2 (rehome-remap pass (xslt-template-home r))))
                                (if (eq rh2 (xslt-template-home r)) r (rehome-rehomed :rules r rh2))))
                  (xslt-stylesheet-templates clone)))))

(defun rehome-through-nested-clones (clone used)
  "Make CLONE's replacements (what APPLY-OVERRIDES installed in it in place of USED's
   components) reach every component CLONE holds, however far it came, and return the REMAP:
   a function from a home (a compiled stylesheet) to the one its components now run in.

   spec:xslt-30#component-references (cites): “If the containing package of a component CP is P, then
   all symbolic references in CP are bound to components whose containing package is P”; and
   spec:xslt-30#accepting-components (cites): a hidden component's references “are bound to the
   overriding components in P”. A component P carries from a used package keeps, as its HOME,
   the package that declared it — or the clone of it an intermediate xsl:override made — and
   binds its references in that home's tables (FUNCTION-HOME-STYLESHEET, EXECUTE-TEMPLATE-BODY,
   PACKAGE-GLOBALS). So for each such home H whose tables hold a component of the same lineage
   as one CLONE replaced (the same object, a copy homed in H, or H's own original of a copy),
   H is copied with the replacement installed, and every component homed in H is re-homed, as
   a copy, in the copy. Recursively: H's own components homed further down are re-homed the
   same way, so a chain of any depth (S uses R uses P uses Q) binds to the outermost override.
   Every kind: functions, named templates, attribute sets, global variables, and template rules
   (their homes, for the template rules PROCESS-USE-PACKAGE merges from its pre-override list,
   through the REMAP returned). A replaced component that was abstract in H is public in the
   copy (override-t-003a's `t-abstract').

   Until internal record of 2026-12-07 only named templates were re-homed, one level (override-t-003a), and a
   function, variable or attribute set R overrode through P still bound to Q's own inside Q's
   components (internal record of 2026-12-07 F1: R overrides f, P re-exports Q's g, g() answered Q's f).

   The steps, one function each since internal record of 2026-12-08 (they were this function's local functions,
   sharing a REHOME-PASS): REHOME-OVERRIDE-REPLACEMENTS what CLONE replaced; REHOME-REMAP a
   home's new home, made once; REHOME-COPY whether a home changes (REHOME-LINEAGE-MATCHES,
   REHOME-MOVES-P) and REHOME-BUILD-COPY its copy; REHOME-CLONE-OWN CLONE's own entries."
  (let ((pass (make-rehome-pass :clone clone
                                :replacements (rehome-override-replacements clone used))))
    (when (rehome-pass-replacements pass)
      ;; CLONE's own entries homed elsewhere
      (rehome-clone-own pass))
    (lambda (h) (rehome-remap pass h))))

(defun apply-overrides (used use-package-elem state precedence)
  "USED with its xsl:override replacements installed (§3.5.5), or
   USED itself when there are none; and, second, the REMAP from a home to
   the home its components now run in (REHOME-THROUGH-NESTED-CLONES;
   IDENTITY when there are none).

   The clone is the point: an override replaces a NAMED component
   (function, named template, variable) INSIDE the used package, so
   that package\'s own components — which are homed there — call the
   replacement rather than the original. The overriding declarations
   are ALSO this package\'s components, compiled into STATE by the
   caller\'s ordinary walk.

   Match-based TEMPLATE RULES are the one exception §3.5.4 carves
   out from that model, and PRECEDENCE is here for them specifically:
   'if two template rules... match the same node, the rule in the
   USING package wins over any rule in the used package — this
   decision is made BEFORE... import precedence and priority', and
   'template rules declared within an xsl:use-package element have
   HIGHER PRECEDENCE than any template rule declared in the used
   package.' There is no by-identity replacement to make — dispatch
   already scans every visible rule regardless of which package
   declared it — so an override template rule is registered ONLY in
   STATE (this using package's own table) at PRECEDENCE, the CURRENT
   compile level, and deliberately NOT pushed onto the clone's own
   template list: the used package's original, un-overridden rule
   for the same pattern must stay reachable there too, at its own
   (lower, shifted) precedence, so xsl:next-match can still fall
   through to it. Pushing the override into both would have doubly
   registered it — once correctly at PRECEDENCE, once again via
   PROCESS-USE-PACKAGE's own merge loop (which unconditionally
   re-precedences everything in the clone's list to the shifted,
   library-level value) — a duplicate the override's own real
   precedence would still beat for ordinary dispatch, but which could
   still surface as a spurious extra next-match candidate. Found via
   next-match-036/037/040."
  (let ((overrides
          (loop for child in (nav:child-nodes use-package-elem)
                when (xsl-element-p child "override")
                  append (remove-if-not
                          (lambda (c) (xsl-element-p c))
                          (nav:child-nodes child)))))
    (if (null overrides)
        (values used #'identity)
        (let ((clone (copy-xslt-stylesheet used))
              (functions (make-hash-table :test 'equal))
              (named (make-hash-table :test 'equal))
              (asets (make-hash-table :test 'equal)))
          ;; Copy the tables before mutating: the library holds the
          ;; original and another package may use it unoverridden.
          (maphash (lambda (k v) (setf (gethash k functions) v))
                   (or (xslt-stylesheet-user-functions used)
                       (make-hash-table :test 'equal)))
          (maphash (lambda (k v) (setf (gethash k named) v))
                   (or (xslt-stylesheet-named-templates used)
                       (make-hash-table :test 'equal)))
          (maphash (lambda (k v) (setf (gethash k asets) v))
                   (or (xslt-stylesheet-attribute-sets used)
                       (make-hash-table :test 'equal)))
          (setf (xslt-stylesheet-user-functions clone) functions
                (xslt-stylesheet-named-templates clone) named
                (xslt-stylesheet-attribute-sets clone) asets
                (xslt-stylesheet-globals clone)
                (copy-list (xslt-stylesheet-globals used))
                (xslt-stylesheet-templates clone)
                (copy-list (xslt-stylesheet-templates used)))
          (dolist (decl overrides)
            (check-override-target decl used))
          (check-duplicate-overrides overrides)
          (dolist (decl overrides)
            (let ((local (nav:local-name decl)))
              (cond
                ((equal local "function")
                 (override-function decl clone state functions))
                ((equal local "template")
                 (override-template decl clone state precedence named))
                ((member local '("variable" "param") :test #'equal)
                 (override-global decl local clone state used))
                ((equal local "attribute-set")
                 (override-attribute-set decl clone state precedence asets))
                (t nil))))
          ;; CLONE's own .TEMPLATE-TABLE was copied from USED — built
          ;; ONCE, when USED was originally compiled standalone, long
          ;; before any override existed. A library-homed template
          ;; (EXECUTE-TEMPLATE-BODY rebinds the context's stylesheet to
          ;; .HOME for the duration of its own body — see that
          ;; function) dispatches its OWN internal apply-templates
          ;; calls through THAT table, so leaving it stale meant the
          ;; library's "doc" template's `<xsl:apply-templates/>`, when
          ;; it reached "tag", found the library's own ORIGINAL rule —
          ;; never the override, which exists only in CLONE's patched
          ;; .TEMPLATES list, not in the STALE table built from the
          ;; pre-override one. Found via next-match-036/037/040 by
          ;; direct comparison: the compiled STRUCTURE was already
          ;; correct (verified by inspecting .TEMPLATES), only
          ;; DISPATCH used the wrong table.
          (let ((remap (rehome-through-nested-clones clone used)))
            (setf (xslt-stylesheet-template-table clone)
                  (build-template-table (xslt-stylesheet-templates clone)))
            (values clone remap))))))

(defun %refuse-library-global-context-item (used name)
  "XSLT 3.0 §declaring-global-context-item: \"The global context item is
   available only within the top-level package. If a valid
   xsl:global-context-item declaration appears within a library package,
   then it is ignored, unless it specifies use=\\\"required\\\", in which
   case an error is signaled: [see ERR XTTE0590].\"

   The rule's signature, as the ontology will record it: (package role
   library) × (declared use = required) → XTTE0590; (library, any other
   declaration) → ignored — and ignored it already is, since the
   transform scope reads the PRINCIPAL's declaration alone
   (MAKE-TRANSFORM-SCOPE-FOR). Raised here, where the library is USED,
   because a package is a library only by being used: the same package
   compiled as a principal keeps its declaration. Signalled at compile
   time (XSLT 2.0 §2.9: a type error may be reported statically; the code is
   what XSLT30TS glob-cxt-item-009 asserts). USED's use slot is
   :REQUIRED only for an EXPLICIT use=\"required\" — the omitted
   attribute and the omitted element are :OPTIONAL (\"there may or may
   not be a global context item\"), see COMPILE-GLOBAL-CONTEXT-ITEM-DECL
   and FINALIZE-GLOBAL-CONTEXT-ITEM."
  (when (eq (xslt-stylesheet-global-context-item-use used) :required)
    (xslt-compile-error
     "XTTE0590 — the library package ~s declares xsl:global-context-item ~
      use=\"required\", but a library package has no global context item ~
      (XSLT 3.0: the global context item is available only within the ~
      top-level package)"
     name)))

(defvar *module-below-principal-level* nil
  "True while a stylesheet module reached through xsl:import — or
   through an xsl:include inside such a module — is walked: a module NOT
   in the same stylesheet LEVEL as the package's principal module
   (§3.11.3: xsl:import starts a new level, xsl:include stays in its
   includer's). An xsl:use-package there is XTSE3008 (package-913,
   override-f-030).")

(defun override-declaration-keys (use-package-elem)
  "The components the xsl:override children of USE-PACKAGE-ELEM declare, each as
   (KEY KIND NAME ARITY): KEY the COMPONENT-KEY the visibility tables use, NAME its
   canonical name, ARITY a function's xsl:param count (NIL otherwise). Names are resolved the
   way CHECK-OVERRIDE-TARGET resolves them. A match-only template rule declares no
   component (OVERRIDE-COMPONENT-KIND) and is not listed."
  (loop for ov in (nav:child-nodes use-package-elem)
        when (xsl-element-p ov "override")
          nconc (loop for decl in (nav:child-nodes ov)
                      for kind = (and (xsl-element-p decl)
                                      (override-component-kind (nav:local-name decl)))
                      for raw = (and kind (attr-value decl nil "name"))
                      when raw
                        collect (let* ((resolved (if (equal kind "variable")
                                                     (resolve-variable-name raw decl)
                                                     (resolve-component-name raw decl)))
                                       (arity (and (equal kind "function")
                                                   (count-if (lambda (c) (xsl-element-p c "param"))
                                                             (nav:child-nodes decl)))))
                                  (list (cl-xml-vocabularies/eqname:component-key kind resolved arity)
                                        kind
                                        (cdr (cl-xml-vocabularies/eqname:component-key kind resolved))
                                        arity)))))

(defun check-accept-override-conflicts (accepts use-package-elem)
  "§3.5.3.2 [XTSE3051]: a token in an xsl:accept's names, OTHER THAN a
   wildcard, that matches the symbolic name of a component declared in
   an xsl:override child of the same xsl:use-package (accept-916:
   `local:foo#0' accepted AND overridden). The components are
   OVERRIDE-DECLARATION-KEYS' (resolved the way CHECK-OVERRIDE-TARGET
   resolves them, canonicalised through COMPONENT-KEY as the visibility
   tables are); a function's arity is its xsl:param count, which an
   arity-suffixed token is held to."
  (loop for (nil kind name arity) in (override-declaration-keys use-package-elem)
        do (dolist (r accepts)
             (destructuring-bind (component tokens vis) r
               (declare (ignore vis))
               (when (or (equal component "*") (equal component kind))
                 (dolist (tok tokens)
                   (when (eq (component-name-match-tier tok name arity) :explicit)
                     (xslt-compile-error
                       "XTSE3051 — xsl:accept names ~s, which xsl:override in the same ~
                        xsl:use-package also declares"
                       tok))))))))

(defun accepted-visibilities (accepts visibility &optional params overridden)
  "The visibility each component of a used package is ACCEPTED with
   (§3.5.3.2), as (values ACCEPTED CLAIMED): ACCEPTED maps a
   key of the used package's VISIBILITY table (COMPONENT-KEY's, the
   arity included for a function) to the
   governing xsl:accept rule's visibility (MATCHING-ACCEPT-RULE's: an
   explicit name outranks a partial wildcard, which outranks `*', and the
   last in document order wins within a tier), no entry when no rule
   matches; CLAIMED records every `component|token' that matched some
   component other than one of PARAMS, for XTSE3030.

   OVERRIDDEN, the keys an xsl:override of the same xsl:use-package
   replaces, are matched by no rule either: such a component's visibility
   is its overriding declaration's (spec:xslt-30#package-overriding-components
   “whose visibility is equal to the value of the visibility attribute of D,
   or private if this is absent”), and spec:xslt-30#accepting-components
   reads “There is no conflict, however, if a component declared within
   xsl:override also matches a wildcard in an xsl:accept element” (an
   explicit token naming one is XTSE3051, refused before this runs). Until
   internal record of 2026-12-07 a wildcard's visibility was written over the override's
   (internal record of 2026-12-07 F3: a wildcard accept abstract left an overridden abstract
   component abstract, XTSE3080).

   Computed BEFORE the merge and the XTSE3050 bookkeeping, because both
   depend on it: a component accepted as HIDDEN is not a component of
   the using package at all — it is neither merged nor a second source
   for its name. Until 2026-09-26 this ran AFTER the merge and only
   rewrote the using package's visibility table, so a hidden component
   still resolved (accept-003: XTSE0710 due; accept-006: XPST0008 due)
   and still collided with the package's own homonym (accept-021/022:
   B's `main', accepted hidden, beside the principal's `main').

   XTSE3040 walks EVERY rule and token, not just the governing one: a
   token that names an incompatible component is an error whether or
   not an earlier rule also matched."
  (let ((accepted (make-hash-table :test 'equal))
        (claimed (make-hash-table :test 'equal)))
    (when (and accepts visibility)
      (maphash
       (lambda (key used-visibility)
         (let* ((kind (car key))        ; (KIND . NAME) or (KIND NAME ARITY)
                (cname (component-key-name key))
                (rule (and (not (member key params :test #'equal))
                           (not (member key overridden :test #'equal))
                           (matching-accept-rule accepts kind cname used-visibility
                                                 (component-key-arity key)))))
           (dolist (r accepts)
             (destructuring-bind (component tokens vis) r
               (when (or (equal component "*") (equal component kind))
                 (dolist (token tokens)
                   (let ((tier (component-name-match-tier token cname
                                                          (component-key-arity key))))
                     ;; A used package's xsl:param is matched by no xsl:accept
                     ;; (spec:xslt-30#accepting-components “No xsl:accept element
                     ;; ever matches a variable declared using xsl:param”), so a
                     ;; token naming only one claims nothing and the sweep in
                     ;; PROCESS-USE-PACKAGE raises XTSE3030 for it, as
                     ;; RESOLVE-EXPOSED-VISIBILITY raises XTSE3020 for xsl:expose.
                     ;; Until internal record of 2026-12-07 the token was claimed and the accept
                     ;; compiled silently (internal record of 2026-12-07 F5).
                     (when (and tier (not (member key params :test #'equal)))
                       (setf (gethash (format nil "~a|~a" component token) claimed) t)
                       ;; Only an EXPLICIT name is held to the table. The
                       ;; REC exempts wildcards — "unless the token that
                       ;; matches the component name is a wildcard, in
                       ;; which case the xsl:accept element is treated as
                       ;; not matching" — which is what lets accept-004
                       ;; blanket-accept `names="*"' as private over a
                       ;; package holding public AND final components.
                       (when (and (eq tier :explicit)
                                  (not (accepted-visibility-permitted-p vis used-visibility)))
                         (xslt-compile-error
                           "XTSE3040 — xsl:accept gives ~a ~s visibility ~
                            ~(~a~), which is not permitted for a ~
                            component that is ~(~a~) in the used package"
                           kind cname vis used-visibility))))))))
           (when rule
             (setf (gethash key accepted) (third rule)))))
       visibility))
    (values accepted claimed)))

(defun merge-accepted-mode-policies (used state visible-p)
  "Copy into STATE each MODE declaration (policy) of USED that crosses
   (VISIBLE-P) and that STATE does not declare itself — a mode is a
   component (§3.5.1), not only a bucket its rules cross in
   (override-m-021: the library's public `m1', on-no-match
   shallow-copy)."
  (maphash (lambda (mkey policy)
             (when (and (symbolp mkey) (not (keywordp mkey))
                        (funcall visible-p "mode" mkey)
                        (not (gethash mkey (compile-state-modes state))))
               (setf (gethash mkey (compile-state-modes state)) policy)))
           (or (xslt-stylesheet-modes used) (make-hash-table :test 'eq))))

(defun file-unaccepted-as-private (visibility accepted state visible-p)
  "File :PRIVATE in STATE for every component of the used package's
   VISIBILITY table that crossed (VISIBLE-P) and that NO xsl:accept
   matched (absent from ACCEPTED) — absent read as \"no restriction\",
   so a library's xsl:initial-template ran as the entry point where
   XTDE0040 is due (accept-913). STATE's own declarations keep theirs."
  (when visibility
    (maphash (lambda (key used-vis)
               (declare (ignore used-vis))
               (when (and (funcall visible-p (car key) (component-key-name key)
                                   (component-key-arity key))
                          (not (nth-value 1 (gethash key accepted)))
                          (not (nth-value 1 (gethash key (compile-state-visibility state)))))
                 (setf (gethash key (compile-state-visibility state)) :private)))
             visibility)))

(defun %accept-used-item-types (used precedence visible-p)
  "File in *NAMED-ITEM-TYPES* each named item type USED offers
   (XSLT-STYLESHEET-ITEM-TYPES) that VISIBLE-P lets cross — not accepted
   as hidden — already expanded, at PRECEDENCE. spec:xslt-40#named-types-in-packages “Named Types in Packages”: `When a
   package P uses a package Q, the public types declared in Q become
   available for use within P; a static error occurs if there is a
   conflict with a type already declared in P', and `the using package P
   can change the visibility of selected types to hidden'. No precedence
   between a type P declares and a visible used one of the same name: both
   are sources of one component, and CHECK-COMPONENT-CONFLICTS raises
   XTSE3050 whichever this table holds. X41b-4, 2026-10-17."
  (when *named-item-types*
    (dolist (offered (xslt-stylesheet-item-types used))
      (let ((name (car offered)))
        (when (funcall visible-p "item-type" (%item-type-component-name name))
          (setf (gethash name *named-item-types*)
                (list :as nil :elem nil :precedence precedence
                      :state :done :expanded (cdr offered) :ir nil)))))))

(defun %note-hidden-accepted-function (fname precedence)
  "File the used package's function key FNAME — one that does not cross into this package — in
   *HIDDEN-ACCEPTED-FUNCTIONS* at PRECEDENCE, the principal's, for CHECK-HIDDEN-FUNCTION-HOMONYMS
   (decision of 2026-12-07, internal record of 2026-12-07). Only a `name/arity' key (a cons): the bare-name entry of the same
   function adds nothing. Out of PROCESS-USE-PACKAGE for its complexity ceiling."
  (when (and *hidden-accepted-functions* (consp fname))
    (setf (gethash fname *hidden-accepted-functions*) precedence)))

(defun %refuse-unlocated-package (name version range-ok)
  "xsl:use-package's refusal when no package NAME at VERSION is in the library: XTSE3000,
   spec:xslt-30#err-XTSE3000 (implements) “It is a static error if no package matching the package name and version specified in an xsl:use-package declaration can be located”.
   When a file offered as that package was refused (REGISTER-PACKAGE-FILE), the answer is
   +REFUSED-PACKAGE-MODULE-CODE+ and names the file and why (internal record of 2026-12-08, decision of 2026-12-08). RANGE-OK
   is NIL when VERSION is not a valid range (its XTSE0020 recorded): no refusal matches it then."
  (let ((refusal (and range-ok (find-package-file-refusal name version))))
    (when refusal
      (xslt-compile-error
       "~a — no package named ~s~@[ at version ~s~] is available: its file ~a was refused, ~a"
       +refused-package-module-code+ name version
       (package-file-refusal-path refusal) (package-file-refusal-reason refusal))))
  (xslt-compile-error "XTSE3000 — no package named ~s~@[ at version ~s~] is available" name version))

(defun process-use-package (elem state precedence)
  "xsl:use-package (§3.5.3): resolve the named package in the
   library and merge its VISIBLE components into this one.

   The merge is import-shaped — components arrive at lower
   precedence, so anything this package declares wins — with the
   visibility filter as the one real difference. That shape is why
   the feature is small here: the tables and the precedence
   arithmetic already exist for xsl:import."
  ;; XTSE3008: only the principal module's stylesheet level may use a
  ;; package (see *MODULE-BELOW-PRINCIPAL-LEVEL*)
  (when *module-below-principal-level*
    (xslt-compile-error
      "XTSE3008 — xsl:use-package appears in an imported stylesheet module, ~
       not at the stylesheet level of the package's principal module"))
  (let* ((name (required-attribute elem "name" "xsl:use-package"))
         (version (attr-value elem nil "package-version")))
    (let* ((range-ok
             ;; A *STATIC-ERROR-POLICY* :ALL boundary: an invalid range
             ;; is recorded and then matches NOTHING, so the lookup
             ;; below goes on to XTSE3000 — SaxonJ-HE 13.0's order for
             ;; package-200 (XTSE0020, then XTSE3000). Under :FIRST the
             ;; XTSE0020 unwinds as before.
             (with-static-error-boundary (elem nil)
               (unless (valid-package-version-range-p version)
                 (xslt-compile-error
                  "XTSE0020 — ~s is not a valid package-version range" version))
               t))
           (used (and range-ok (find-package-in-library name version)))
           (accepts (parse-accept-rules elem)))
      (unless used
        (%refuse-unlocated-package name version range-ok))
      (check-accept-override-conflicts accepts elem)
      ;; A library's xsl:global-context-item is ignored — unless it
      ;; says use="required", which is XTTE0590 (glob-cxt-item-009).
      (%refuse-library-global-context-item used name)
      ;; The used package's schema components join this transformation's
      ;; registry (internal record of 2026-12-05 C2): what this package's own xsl:import-schema
      ;; of the same document takes, and what a conflict is judged against
      ;; once the walk is over (CHECK-PACKAGE-SCHEMA-CONSISTENCY). Its
      ;; schema NAMES stay its own: nothing here enters this package's
      ;; in-scope schema components.
      (merge-used-schema-registry used state)
      ;; Captured BEFORE apply-overrides touches USED — the template
      ;; rules the LIBRARY itself declared, none of them override
      ;; entries. The outer merge below (pulling library content into
      ;; THIS using package's own table) reads this list rather than
      ;; USED's post-override one, so it never re-registers an
      ;; override template a second time at the wrong (shifted)
      ;; precedence — see APPLY-OVERRIDES's docstring.
      (let ((original-templates (xslt-stylesheet-templates used))
            (remap #'identity))
      ;; §3.5.5 @override-replaces-inside: an xsl:override replaces a component INSIDE the used
      ;; package — the package's own other components must see the
      ;; replacement — so the merge works against a MODIFIED CLONE and
      ;; the components it carries are homed there; REMAP carries a
      ;; rule homed deeper (a package USED itself used) to its re-homed copy.
      (multiple-value-setq (used remap) (apply-overrides used elem state precedence))
      (let ((visibility (xslt-stylesheet-visibility used))
            (shift (1- precedence)))
      (multiple-value-bind (accepted claimed)
          (accepted-visibilities
           accepts visibility
           ;; the used package's stylesheet PARAMETERS, which no
           ;; xsl:accept matches (§3.5.3.2)
           (loop for g in (xslt-stylesheet-globals used)
                 when (eq (second g) :param)
                   collect (cl-xml-vocabularies/eqname:component-key "variable" (third g)))
           ;; the components this xsl:use-package's xsl:override replaces: their
           ;; visibility is the overriding declaration's (RECORD-VISIBILITY's
           ;; :OVERRIDE entry), and a wildcard xsl:accept that also matches them is
           ;; "no conflict" (spec:xslt-30#accepting-components) — it must not
           ;; overwrite that entry below (internal record of 2026-12-07 F3)
           (mapcar #'first (override-declaration-keys elem)))
      (flet ((visible-p (kind component-name &optional arity)
               ;; crosses the boundary in USED (§3.5.2) AND is not
               ;; accepted as hidden (§3.5.3.2) — a hidden component is
               ;; not a component of this package: neither merged nor a
               ;; source for XTSE3050 (ACCEPTED-VISIBILITIES). ARITY for
               ;; a function, which both tables are keyed with
               ;; (RECORD-VISIBILITY). An abstract component crosses only
               ;; accepted as abstract (COMPONENT-CROSSES-INTO-USER-P).
               (let ((key (cl-xml-vocabularies/eqname:component-key kind component-name arity)))
                 (component-crosses-into-user-p
                  (and visibility (gethash key visibility))
                  (gethash key accepted)))))
        ;; XTSE3050 bookkeeping, BEFORE the per-kind merges below and
        ;; deliberately independent of them. Every component this
        ;; package ACCEPTS is recorded as contributed by USED —
        ;; whether or not the merge below actually installs it, since
        ;; each of those loops skips a name this package already
        ;; declares (that decides which one WINS, a different question
        ;; from whether two sources claim the identity, which is the
        ;; error). Driven off the used package's own visibility table
        ;; rather than instrumenting each merge loop: one loop covers
        ;; every component kind uniformly, including MODES, which have
        ;; no merge loop at all (only their template rules cross, via
        ;; the mode's visibility) and would otherwise be invisible
        ;; here — override-m-017 is exactly that case.
        (maphash (lambda (key component-visibility)
                   (declare (ignore component-visibility))
                   (let* ((kind (car key))   ; (KIND . NAME) or (KIND NAME ARITY)
                          (cname (component-key-name key)))
                     (when (visible-p kind cname (component-key-arity key))
                       ;; the SOURCE is this xsl:use-package ELEMENT, not
                       ;; the package: two xsl:use-package elements naming
                       ;; one package are two acceptances, and accepting
                       ;; the same component visibly through both is
                       ;; XTSE3050 (package-021err: includeB and includeC
                       ;; each accept pkg:function1#0 public). Keyed by the
                       ;; package object, the two collapsed into one.
                       (record-component-source state kind cname elem
                                                (component-key-arity key)))))
                 (or visibility (make-hash-table :test 'equal)))
        ;; spec:xslt-40#named-types-in-packages “Named Types in Packages”: the used package's public named item types,
        ;; less those accepted as hidden
        (%accept-used-item-types used shift #'visible-p)
        ;; Templates: match-bearing ones by pattern, named ones by
        ;; name; both carry the used package\'s lower precedence.
        ;; ORIGINAL-TEMPLATES, not (xslt-stylesheet-templates used) —
        ;; see its binding above.
        (dolist (tmpl original-templates)
          (when (if (xslt-template-name tmpl)
                    (visible-p "template" (xslt-template-name tmpl))
                    ;; A rule with no name is reached only through its
                    ;; mode, so the mode is the component whose
                    ;; visibility governs. Keyed by the mode's LEXICAL
                    ;; name; the unnamed mode is "#default", which is
                    ;; private unless xsl:mode says otherwise — and
                    ;; that is why 170a sees urn:170c's `normal` rules
                    ;; and not its default ones.
                    (visible-p "mode"
                               (let ((m (xslt-template-mode tmpl)))
                                 (if (eq m :default)
                                     "#default"
                                     ;; SYMBOL-NAME: the key and
                                     ;; RECORD-VISIBILITY's `mode|NAME`
                                     ;; entry are BOTH canonical since
                                     ;; rung 3 phase 3 (PROCESS-MODE
                                     ;; resolves the name before
                                     ;; recording it), so the guarded
                                     ;; form is what matches. The
                                     ;; review that introduced this
                                     ;; call site stripped the guard,
                                     ;; which was right against the
                                     ;; then-raw table and wrong an
                                     ;; hour later — caught by an
                                     ;; xsl:override pin losing the
                                     ;; library's other mode.
                                     ;; Downcasing would lose a mode
                                     ;; called `Normal`.
                                     ;;
                                     ;; PHASE B: the mode key IS the
                                     ;; component's name symbol, so it
                                     ;; is what the visibility table is
                                     ;; keyed by. It used to be a
                                     ;; KEYWORD whose SYMBOL-NAME was
                                     ;; the `Q{}local` string the table
                                     ;; held; that indirection is gone,
                                     ;; and taking SYMBOL-NAME now
                                     ;; yields the bare local name,
                                     ;; which matches nothing — every
                                     ;; rule of an accepted mode
                                     ;; stopped being copied.
                                     m))))
            (let ((copy (carry-component-records tmpl (copy-xslt-template tmpl))))
              (setf (xslt-template-import-precedence copy) shift
                    (xslt-template-home copy)
                    (funcall remap (or (xslt-template-home tmpl) used)))
              (push copy (compile-state-templates state)))))
        ;; A MODE is a component too (§3.5.1), not just a bucket its
        ;; rules cross in: an accepted mode brings its declaration —
        ;; on-no-match and the rest of its policy — unless this package
        ;; declares that mode itself. override-m-021 applies the library's
        ;; public `m1' (on-no-match="shallow-copy") from the principal;
        ;; without the policy the root element was not copied.
        (merge-accepted-mode-policies used state #'visible-p)
        (maphash (lambda (tname tmpl)
                   (when (visible-p "template" tname)
                     (unless (gethash tname (compile-state-named state))
                       (let ((copy (carry-component-records tmpl (copy-xslt-template tmpl))))
                         (setf (xslt-template-import-precedence copy) shift
                               (xslt-template-home copy)
                               (or (xslt-template-home tmpl) used))
                         (setf (gethash tname (compile-state-named state)) copy)))))
                 (or (xslt-stylesheet-named-templates used)
                     (make-hash-table :test 'equal)))
        ;; Functions, attribute-sets, keys, accumulators: same rule,
        ;; this package winning a name collision.
        (maphash (lambda (fname fn)
                   ;; Functions are filed under both (NAME . ARITY)
                   ;; (EQNAME:FUNCTION-KEY) and the bare name; the
                   ;; visibility table is keyed with the DECLARATION's
                   ;; arity, its parameter count (RECORD-VISIBILITY), so
                   ;; each entry asks about the function it holds — an
                   ;; arity key of an XSLT 4.0 arity range and the bare
                   ;; name alike. Until internal record of 2026-12-05 it asked with the name
                   ;; alone, and the last-declared arity's visibility
                   ;; decided for all of them (s1-cells.txt F1-F3).
                   (if (visible-p "function"
                                  (if (consp fname) (car fname) fname)
                                  (length (xslt-function-params fn)))
                       (unless (gethash fname (compile-state-user-functions state))
                         ;; HOME, not a plain copy: the body resolves
                         ;; its own calls against the package that
                         ;; declared it.
                         (let ((copy (copy-xslt-function fn)))
                           (setf (xslt-function-home copy)
                                 (or (xslt-function-home fn) used))
                           (setf (gethash fname (compile-state-user-functions state))
                                 copy)))
                       ;; hidden here: not merged, but still a function
                       ;; of this package for XTSE0770 (decision of 2026-12-07)
                       (%note-hidden-accepted-function fname precedence)))
                 (or (xslt-stylesheet-user-functions used)
                     (make-hash-table :test 'equal)))
        (maphash (lambda (aname aset)
                   (when (visible-p "attribute-set" aname)
                     (unless (gethash aname (compile-state-attribute-sets state))
                       ;; COPIES homed in the declaring package, as
                       ;; templates and functions are (XSLT-ATTRIBUTE-SET-HOME)
                       (setf (gethash aname (compile-state-attribute-sets state))
                             (mapcar (lambda (decl)
                                       (let ((copy (copy-xslt-attribute-set decl)))
                                         (setf (xslt-attribute-set-home copy)
                                               (or (xslt-attribute-set-home decl) used))
                                         copy))
                                     aset)))))
                 (or (xslt-stylesheet-attribute-sets used)
                     (make-hash-table :test 'equal)))
        ;; xsl:key declarations do NOT cross: a key is not a component
        ;; (§3.5.1 lists what is), it is local to the package that
        ;; declares it, and a library component reaches its own through
        ;; the runtime's stylesheet (BUILD-KEY-INDEX). Merging them
        ;; here made key('k') in a using package that declares no `k'
        ;; succeed where XTDE1260 is due (use-package-105), and gave a
        ;; using package's own `k' a second, foreign definition
        ;; (use-package-102).
        ;; Nor do accumulators: always private, so hidden here
        ;; (spec:xslt-40#named-components), and a homonym of this
        ;; package's own is no error, in 4.0 as in 3.0 — decision of 2026-12-07,
        ;; internal record of 2026-12-07, a spec-correct departure from the 4.0 letter
        ;; (decision of 2026-12-06(b)): XSLT 3.0's rule names the non-hidden ones,
        ;; spec:xslt-30#err-XTSE3350 (implements) “It is a static error for a package to contain two or more non-hidden accumulators with the same expanded QName and the same import precedence”
        ;; and 4.0 drops the word with no change note:
        ;; spec:xslt-40#err-XTSE3350 (cites) “for a package to contain two or more accumulators with the same expanded QName and the same import precedence”
        ;; Global variables and params: appended so the using
        ;; package\'s own declarations are evaluated after (and can
        ;; shadow) what it took.
        (dolist (global (xslt-stylesheet-globals used))
          (when (and (visible-p "variable" (third global))
                     ;; A name this package already declares WINS —
                     ;; including a name it declared by overriding,
                     ;; which is also a component of this package
                     ;; (§3.5.5 @override-must-match). Without the check the override and
                     ;; the merged original both landed and `$v`
                     ;; resolved to whichever the evaluation order
                     ;; happened to reach (use-package-175).
                     (not (find (third global) (compile-state-globals state)
                                :key #'third :test #'equal)))
            ;; HOME, not a plain copy — §3.5.2: a component keeps its
            ;; declaring package's own bindings. Without it,
            ;; p:f-private-ref's `select="p:f-private#2"` (a public
            ;; global naming a PRIVATE sibling) resolved the reference
            ;; against the USING package's function table, which
            ;; never has p:f-private — correctly invisible to
            ;; OUTSIDE reference, but the global's own initializer is
            ;; INSIDE the library and needs the library's scope. Same
            ;; class of gap XSLT-FUNCTION-HOME / XSLT-TEMPLATE-HOME
            ;; already close for functions and templates — globals
            ;; were the one component kind still missing it.
            (setf (compile-state-globals state)
                  (append (compile-state-globals state)
                          (list (append (subseq global 0 5)
                                        ;; the seventh element, ABSTRACT,
                                        ;; travels with the declaration,
                                        ;; and the eighth, its as= plan
                                        ;; (internal record of 2026-12-16)
                                        (list* (or (sixth global) used) (seventh global)
                                               (nthcdr 7 global))))))))
        ;; §3.5.4: xsl:accept rewrites what THIS package re-exports —
        ;; the visibilities ACCEPTED-VISIBILITIES computed before the
        ;; merge. Without a rule an accepted component is private here,
        ;; the default that makes a two-hop chain (170a → 170b → 170c)
        ;; work only when the middle package says it should.
        ;; A component that crossed and that NO xsl:accept matched is
        ;; PRIVATE here — filed, not left absent: an absent entry read as
        ;; "no restriction", so a library's xsl:initial-template taken with
        ;; no accept ran as the entry point where XTDE0040 is due
        ;; (accept-913: "not specifically accepting xsl:initial-template
        ;; makes it private"). This package's own declarations keep theirs.
        (file-unaccepted-as-private visibility accepted state #'visible-p)
        (when accepts
          (maphash (lambda (key vis)
                     (setf (gethash key (compile-state-visibility state)) vis))
                   accepted)
          ;; XTSE3030 — "a non-wildcard token that matches no
          ;; component in the used package" — the exact mirror of
          ;; XTSE3020's own final loop in RESOLVE-EXPOSED-VISIBILITY.
          ;; Round 5 measured this unbuildable and round 7 left it
          ;; removed: matching was LEXICAL then, so package-017's
          ;; `pkg:function1#0` accepting a package's own
          ;; `me:function1` — same namespace `urn:use-me`, different
          ;; prefix each side — genuinely matched but looked absent,
          ;; turning lexical UNDER-matching into false positives
          ;; (broke package-017/018/019/020/021/022 and package-913*
          ;; to gain one case). ACCEPTS's tokens are now RESOLVED
          ;; (PARSE-ACCEPT-RULES, via RESOLVE-EXPOSE-ACCEPT-TOKEN)
          ;; before this loop ever runs, so CLAIMED already reflects
          ;; the same resolved-namespace matching that made
          ;; package-017 match correctly upstream.
          (dolist (r accepts)
            (destructuring-bind (component tokens visibility) r
              (declare (ignore visibility))
              (dolist (token tokens)
                (unless (or (find #\* token)
                            (and (plusp (length token))
                                 (char= (char token 0) #\#))
                            (gethash (format nil "~a|~a" component token)
                                     claimed))
                  (xslt-compile-error
                    "XTSE3030 — xsl:accept names ~s, which matches no ~a ~
                     component in the used package" token component)))))
          claimed))))))))

;;; ------------------------------------------------------------------
;;; Schema roles (spec:xslt-40#multiple-schemas “Multiple Schemas”; internal record of 2026-10-29)
;;;
;;; ONE OWNER: SCHEMA-ROLE-VOCABULARIES. A package's schema components are
;;; kept by role: the unnamed role is COMPILE-STATE-IMPORTED-SCHEMAS (the
;;; single set every stylesheet had before roles), each named role a list
;;; in COMPILE-STATE-ROLE-SCHEMAS. A stylesheet with no role attribute
;;; never fills the second, and ELEMENT-IN-SCOPE-SCHEMAS then answers the
;;; first without looking at an attribute: compiled as before.
;;; ------------------------------------------------------------------

(defun schema-role-vocabularies (state role)
  "The schema components of ROLE in STATE's package — the vocabularies of
   that role's synthetic schema document — ROLE an NCName string, or NIL
   for the unnamed role (COMPILE-STATE-IMPORTED-SCHEMAS). The one owner of
   the components by role (internal record of 2026-10-29 S2).
   spec:xslt-40#import-schema (implements) “the effect of the remaining xsl:import-schema declarations for each distinct schema role is defined in terms of a hypothetical document called the synthetic schema document”"
  (if role
      (cdr (assoc role (compile-state-role-schemas state) :test #'string=))
      (compile-state-imported-schemas state)))

(defun (setf schema-role-vocabularies) (vocabularies state role)
  "Replace ROLE's components in STATE (NIL: the unnamed role's), declaring a
   named role on first use, so a role whose declaration found no
   vocabulary is still a role (XTSE4045 asks whether it was declared)."
  (if role
      (let ((entry (assoc role (compile-state-role-schemas state) :test #'string=)))
        (if entry
            (setf (cdr entry) vocabularies)
            (setf (compile-state-role-schemas state)
                  (append (compile-state-role-schemas state) (list (cons role vocabularies)))))
        vocabularies)
      (setf (compile-state-imported-schemas state) vocabularies)))

(defun call-walking-for-role (state role thunk)
  "Call THUNK, which walks schema documents, with XSD:*VOCABULARY-SCOPE*
   bound to ROLE's own scope (made on first use) when ROLE names a role,
   else as it is: the unnamed role's documents go where they always have."
  (if role
      (let ((xsd:*vocabulary-scope*
              (or (cdr (assoc role (compile-state-role-vocabulary-scopes state) :test #'string=))
                  (let ((scope (xsd:make-vocabulary-scope)))
                    (push (cons role scope) (compile-state-role-vocabulary-scopes state))
                    scope))))
        (funcall thunk))
      (funcall thunk)))

(defun note-schema-document (state document vocabulary)
  "Record that DOCUMENT — an inline xs:schema element, or (LOCATION BASE)
   for a schema-location — was walked into VOCABULARY, and return
   VOCABULARY: the identity CHECK-SCHEMA-ROLES compares, so one document
   imported under two roles is one set of components."
  (when vocabulary
    (pushnew document (gethash vocabulary (compile-state-vocabulary-documents state)) :test #'equal))
  vocabulary)

(defun schema-role-attribute (elem)
  "ELEM's own [xsl:]schema-role, trimmed, or NIL: unqualified on an XSLT
   element, in the XSLT namespace on any other.
   spec:xslt-40#standard-attributes (implements) “the XSLT namespace is used for the attribute if and only if its parent element is not in the XSLT namespace”"
  (let ((value (if (xsl-element-p elem)
                   (attr-value elem nil "schema-role")
                   (attr-value elem +xsl-namespace+ "schema-role"))))
    (and value (xsl-trim value))))

(defun element-schema-role (elem)
  "The effective schema role at ELEM: the [xsl:]schema-role of the innermost
   ancestor-or-self element of its module that carries one, or NIL for the
   unnamed role.
   spec:xslt-40#import-schema (implements) “which is determined by the value of the [xsl:]schema-role attribute of the innermost ancestor element having such an attribute; in the absence of such an attribute, the unnamed schema role applies”"
  (some #'schema-role-attribute (module-element-chain elem)))

(defun element-effective-schema-role (elem &optional (state *compile-state*))
  "ELEMENT-SCHEMA-ROLE at ELEM in a package with a named role, else NIL
   without reading an attribute: in a package with none, every construct
   is in the unnamed role (a schema-role there is XTSE4045)."
  (and elem (compile-state-role-schemas state) (element-schema-role elem)))

(defun element-in-scope-schemas (elem &optional (state *compile-state*))
  "The in-scope schema components of the construct ELEM: its effective
   role's (SCHEMA-ROLE-VOCABULARIES, ELEMENT-EFFECTIVE-SCHEMA-ROLE).
   spec:xslt-40#multiple-schemas (implements) “within the subtree rooted at an element having an [xsl:]schema-role attribute, the static context uses in-scope schema definitions taken from the named schema role”"
  (schema-role-vocabularies state (element-effective-schema-role elem state)))

(defun schema-role-scope-for (state role)
  "The SCHEMA-ROLE-SCOPE of ROLE (NIL: the unnamed role) in STATE's package,
   made on first use and linked to the package's unnamed-role scope; its
   vocabularies are filled by FILL-SCHEMA-ROLE-SCOPES once every
   xsl:import-schema is in."
  (let ((entry (assoc role (compile-state-role-scopes state) :test #'equal)))
    (if entry
        (cdr entry)
        (let ((scope (make-schema-role-scope :name role)))
          (push (cons role scope) (compile-state-role-scopes state))
          (setf (schema-role-scope-unnamed scope)
                (if role (schema-role-scope-for state nil) scope))
          scope))))

(defun element-schema-role-scope (elem &optional (state *compile-state*))
  "The run-time scope of a component declared at ELEM, or of a region
   rooted there: its effective NAMED role's SCHEMA-ROLE-SCOPE, else NIL (a
   component of the unnamed role takes the unnamed scope back only when
   entered from inside a named region, CALL-IN-COMPONENT-SCHEMA-ROLE).
   Asked of the element itself, not of the package's roles, which a
   later xsl:import-schema may still be adding to."
  (let ((role (and state (element-schema-role elem))))
    (and role (schema-role-scope-for state role))))

(defun fill-schema-role-scopes (state)
  "Give every scope STATE made its role's vocabularies, in declaration order
   (the order the compiled stylesheet's IMPORTED-SCHEMAS takes), as fresh
   lists: called once the walk is over, before the compiled stylesheet takes
   the unnamed role's list."
  (loop for (role . scope) in (compile-state-role-scopes state)
        do (setf (schema-role-scope-vocabularies scope)
                 (reverse (schema-role-vocabularies state role))
                 (schema-role-scope-vocabulary-scope scope)
                 (cdr (assoc role (compile-state-role-vocabulary-scopes state) :test #'equal)))))

(defun judge-imported-schema-keyrefs (state)
  "Every role's imported schemas in STATE, handed over once the last
   xsl:import-schema is in: a keyref still pending on them — its refer in a
   namespace its document imports that none of them supplies — is judged
   now (XSD:JUDGE-HANDED-OVER-KEYREFS; internal record of 2026-11-14, decision of 2026-11-09), warned and
   left out, and under DOM:*STRICT-READINGS* refused as a schema that will
   not load is: XTSE0220."
  (handler-case
      (xsd:judge-handed-over-keyrefs
       (append (compile-state-imported-schemas state)
               (loop for (nil . vocabularies) in (compile-state-role-schemas state)
                     append vocabularies)))
    (nav:skipped-rec-feature-refused (c)
      (xslt-compile-error "XTSE0220 — an imported schema is not valid: ~a" c))))

(defun note-schema-role-uses (root state)
  "Record in STATE every [xsl:]schema-role written at or below ROOT, one
   module's outermost element (or its document), as (VALUE . ELEMENT) for
   CHECK-SCHEMA-ROLES."
  (labels ((walk (node)
             (when (eq (nav:node-type node) :element)
               (let ((value (schema-role-attribute node)))
                 (when value
                   (push (cons value node) (compile-state-schema-role-uses state)))))
             (dolist (c (nav:child-nodes node))
               (when (eq (nav:node-type c) :element) (walk c)))))
    (walk root)))

(defun %incompatible-role-components (vocabularies-a vocabularies-b documents)
  "The first (SPACE NAMESPACE LOCAL) that two roles' components both declare
   from DIFFERENT schema documents, or NIL: the union of two such roles is
   not a valid schema. DOCUMENTS maps a vocabulary to the documents walked
   into it (NOTE-SCHEMA-DOCUMENT): one document imported under two roles
   is walked twice, into two vocabularies, and is still one set of
   components; and one vocabulary under two roles (a namespace-only
   import of a schema the processor holds) is one too. The comparison is
   the schema system's (XSD:INCOMPATIBLE-VOCABULARY-COMPONENTS), which
   XQuery's modules share since internal record of 2026-12-05; this host supplies only its
   identity of a document."
  (xsd:incompatible-vocabulary-components
   vocabularies-a vocabularies-b
   (lambda (a b)
     ;; one document by location, or by bytes (SAME-SCHEMA-DOCUMENT-P;
     ;; internal record of 2026-12-06 item 4)
     (not (set-exclusive-or (gethash a documents) (gethash b documents)
                            :test #'same-schema-document-p)))))

(defun check-schema-roles (state)
  "The static rules of XSLT 4.0's schema roles, once the package is walked:
   XTSE4045 for an [xsl:]schema-role naming no role an xsl:import-schema
   of the package declares —
   spec:xslt-40#err-XTSE4045 (implements) “It is a static error if the value of any [xsl:]schema-role in a stylesheet package does not match the value of the role attribute on some xsl:import-schema element in the same package.”
   — and XTSE0220 for two roles whose components are not compatible (one
   name, one symbol space, two schema documents): the requirement §3.13.1's
   Note keeps — `does not relax the requirement that all schemas used in a
   transformation must be compatible' — as XDM 4.0's schema-consistency
   defines it, `the union of X and Y is a valid schema', a definition from
   another document taken as incompatible without further analysis, which
   XDM permits (internal record of 2026-10-29 QUESTIONS Q1). A package with no named role and
   no schema-role checks nothing."
  (dolist (use (reverse (compile-state-schema-role-uses state)))
    (unless (assoc (car use) (compile-state-role-schemas state) :test #'string=)
      (let ((*compile-element* (cdr use)))
        (xslt-compile-error
         "XTSE4045 — schema-role=~s names no schema role: no xsl:import-schema of this package has role=~s"
         (car use) (car use)))))
  (let ((roles (and (compile-state-role-schemas state)
                    (cons (cons nil (compile-state-imported-schemas state))
                          (compile-state-role-schemas state)))))
    (loop for (role-a . rest) on roles
          do (dolist (role-b rest)
               (let ((conflict (%incompatible-role-components
                                (cdr role-a) (cdr role-b) (compile-state-vocabulary-documents state))))
                 (when conflict
                   (destructuring-bind (space uri local) conflict
                     (xslt-compile-error
                      "XTSE0220 — the schema roles ~:[(unnamed)~;~:*~s~] and ~:[(unnamed)~;~:*~s~] are not compatible: both declare the ~(~a~) Q{~a}~a, from different schema documents"
                      (car role-a) (car role-b) space uri local))))))))

;;; ------------------------------------------------------------------
;;; The transformation's schema registry (internal record of 2026-12-05 C2)
;;;
;;; spec:xslt-30#import-schema (implements) “it is not permitted to use the same name in the same XSD symbol space to refer to different schema components within different packages”
;;;
;;; Each package compile walks its imports into a vocabulary scope of its
;;; own (%COMPILE-STYLESHEET-PASS), so two packages importing one document
;;; held two components under one name, and two packages importing
;;; different documents for one name raised nothing (internal record of 2026-12-05's X1, X2b,
;;; X2c). A compiled package now carries its REGISTRY, the schema
;;; components of every package below it, each with the documents it was
;;; walked from (XSLT-STYLESHEET-SCHEMA-REGISTRY); a using package merges
;;; it at link time (PROCESS-USE-PACKAGE), takes a used package's
;;; vocabulary for a document both import (one document, one object), and
;;; refuses the same name from a different document once its walk is over
;;; (CHECK-PACKAGE-SCHEMA-CONSISTENCY). The SCOPE stays per package: the
;;; registry decides what a name IS, never what a package may name.
;;; ------------------------------------------------------------------

(defun schema-document-identity (document)
  "The identity of DOCUMENT, as NOTE-SCHEMA-DOCUMENT records it, across
   packages: a schema-location's resolved file (its truename) when it
   resolves to one — two packages naming one file from different base URIs
   import one document — else DOCUMENT itself (an inline xs:schema
   element, or a location that names no file). A KEY, compared by EQUAL;
   two documents are compared by SAME-SCHEMA-DOCUMENT-P, which after the
   identities compares two files' bytes (decision of 2026-12-06, internal record of 2026-12-06 item 4)."
  (if (consp document)
      (destructuring-bind (location base) document
        (let ((path (uiop:probe-file* (%module-reference-pathname location base) :truename t)))
          (if path (namestring path) document)))
      document))

(defun environment-schema-document (path)
  "The document a caller's :IMPORTED-SCHEMAS entry PATH (COMPILE-STYLESHEET,
   as the XSLT 3.0 driver passes a test environment's schemas to every
   package) is noted as: its truename's namestring when it names a file — the
   identity SCHEMA-DOCUMENT-IDENTITY gives an xsl:import-schema's
   schema-location, so the two meet — else PATH's namestring (internal record of 2026-12-06 item
   3)."
  (let ((file (uiop:probe-file* path :truename t)))
    (namestring (or file path))))

(defun schema-document-octets (path)
  "The bytes of the schema document file PATH, as SAME-SCHEMA-DOCUMENT-P
   compares them."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun same-schema-document-p (a b)
  "Are the schema documents A and B (as NOTE-SCHEMA-DOCUMENT records them, or
   their SCHEMA-DOCUMENT-IDENTITY) one document, so one set of components?
   Their identities first — one location, or one inline element — and, after
   the locations, their BYTES: two files of identical bytes at two locations
   are one document (decision of 2026-12-06, internal record of 2026-12-05's K5; until internal record of 2026-12-06 they were
   XTSE0220). Not when the bytes name another document by a schemaLocation
   (xs:include, xs:import, xs:redefine, xs:override): a relative one resolves
   against each copy's own location, so identical bytes need not be identical
   components, and the two stay apart. Shared by the registry's lookup
   (REGISTRY-ENTRY-FOR-DOCUMENT) and the roles' and packages' conflict check
   (%INCOMPATIBLE-ROLE-COMPONENTS)."
  (let ((ia (schema-document-identity a))
        (ib (schema-document-identity b)))
    (or (equal ia ib)
        (and (stringp ia) (stringp ib)
             (let ((fa (uiop:probe-file* ia)) (fb (uiop:probe-file* ib)))
               (and fa fb
                    (let ((octets-a (schema-document-octets fa)))
                      (and (equalp octets-a (schema-document-octets fb))
                           (not (search (map '(vector (unsigned-byte 8)) #'char-code "schemaLocation")
                                        octets-a))))))))))

(defun merge-used-schema-registry (used state)
  "Take USED's registry into STATE's (PROCESS-USE-PACKAGE, link time): each
   (VOCABULARY DOCUMENTS SCOPE) entry STATE does not hold yet, in USED's
   order. A package compiled before registries existed (no registry)
   contributes its imported schemas, their documents unknown."
  (dolist (entry (or (xslt-stylesheet-schema-registry used)
                     (mapcar (lambda (v) (list v nil (xslt-stylesheet-schema-scope used)))
                             (xslt-stylesheet-imported-schemas used))))
    (unless (assoc (first entry) (compile-state-schema-registry state) :test #'eq)
      (setf (compile-state-schema-registry state)
            (append (compile-state-schema-registry state) (list entry))))))

(defun registry-entry-for-document (state namespace document)
  "The entry of STATE's registry (the used packages') whose vocabulary is
   NAMESPACE's and was walked from DOCUMENT, or NIL."
  (let ((identity (schema-document-identity document)))
    (find-if (lambda (entry)
               (and (equal (xsd:xsd-vocabulary-uri (first entry)) (or namespace ""))
                    ;; one document by location, or by bytes (internal record of 2026-12-06 item 4)
                    (member identity (second entry) :test #'same-schema-document-p)))
             (compile-state-schema-registry state))))

(defun adopt-registry-vocabulary (entry)
  "ENTRY's vocabulary, now also this compile's: it and the vocabularies it
   imports (resolved in the scope it was walked in) are filed in the bound
   XSD:*VOCABULARY-SCOPE* under each namespace the scope does not hold, so
   a run-time lookup by namespace finds the one component set."
  (destructuring-bind (vocabulary documents scope) entry
    (declare (ignore documents))
    (when xsd:*vocabulary-scope*
      (let ((seen '()))
        (labels ((visit (v)
                   (unless (member v seen :test #'eq)
                     (push v seen)
                     (let ((key (xsd:xsd-vocabulary-uri v)))
                       (unless (gethash key xsd:*vocabulary-scope*)
                         (setf (gethash key xsd:*vocabulary-scope*) v)))
                     (when scope
                       (dolist (uri (xsd::xsd-vocabulary-imports v))
                         (let ((imported (gethash (or uri "") scope)))
                           (when imported (visit imported))))))))
          (visit vocabulary))))
    vocabulary))

(defun package-schema-registry (state)
  "The registry STATE's compiled package carries: its own schema components
   (every role's), each with the identities of its documents and this
   compile's scope, then the used packages' entries it holds
   (COMPILE-STATE-SCHEMA-REGISTRY). A vocabulary taken from a used package
   keeps that package's entry."
  (let* ((registry (compile-state-schema-registry state))
         (own (loop for v in (remove-duplicates
                              (append (compile-state-imported-schemas state)
                                      (loop for (nil . vocabularies) in (compile-state-role-schemas state)
                                            append vocabularies))
                              :test #'eq)
                    unless (assoc v registry :test #'eq)
                      collect (list v
                                    (mapcar #'schema-document-identity
                                            (gethash v (compile-state-vocabulary-documents state)))
                                    xsd:*vocabulary-scope*))))
    (append own registry)))

(defun check-package-schema-consistency (state)
  "Once STATE's walk is over: an own vocabulary walked from a document a
   used package walked too becomes that package's (the xsl:import-schema
   came before the xsl:use-package), and XTSE0220 for a name in one XSD
   symbol space that two packages of the transformation take from
   different documents —
   spec:xslt-30#import-schema (implements) “the union of the schema components imported into the packages of a stylesheet must constitute a valid schema”
   — judged as CHECK-SCHEMA-ROLES judges two roles
   (%INCOMPATIBLE-ROLE-COMPONENTS: a different document is a different
   component), between this package and its used ones and between two used
   ones. A package that uses none checks nothing."
  (let ((registry (compile-state-schema-registry state)))
    (when registry
      (setf (compile-state-imported-schemas state)
            (mapcar (lambda (v)
                      (let* ((documents (gethash v (compile-state-vocabulary-documents state)))
                             (entry (and documents
                                         (registry-entry-for-document
                                          state (xsd:xsd-vocabulary-uri v) (first documents)))))
                        (if (and entry (not (eq (first entry) v)))
                            (adopt-registry-vocabulary entry)
                            v)))
                    (compile-state-imported-schemas state)))
      (let* ((entries (package-schema-registry state))
             (documents (make-hash-table :test 'eq)))
        (dolist (entry entries)
          (setf (gethash (first entry) documents) (second entry)))
        (loop for (a . rest) on entries
              do (dolist (b rest)
                   (let ((conflict (%incompatible-role-components
                                    (list (first a)) (list (first b)) documents)))
                     (when conflict
                       (destructuring-bind (space uri local) conflict
                         (xslt-compile-error
                          "XTSE0220 — the ~(~a~) Q{~a}~a names different schema components in two packages of this stylesheet (imported from different schema documents): the union of the packages' schema components is not a valid schema"
                          space uri local))))))))))

(defun check-import-schema-shape (location namespace inline-schema schema-children)
  "The static shape of one xsl:import-schema — out of
   PROCESS-IMPORT-SCHEMA for the complexity ratchet (2026-09-06):
   spec:xslt-30#import-schema (implements) “It is a static error if an xsl:import-schema element that contains an xs:schema element has a schema-location attribute, or if it has a namespace attribute that conflicts with the target namespace of the contained schema.”
   — XTSE0215, where `conflicts' is the section's own list: both
   absent, or both present and equal, or namespace absent
   (import-schema-154). A second xs:schema child is the content
   model's XTSE0010 (157)."
  (when (cdr schema-children)
    (xslt-compile-error
      "XTSE0010 — xsl:import-schema may contain at most one xs:schema element; ~d found"
      (length schema-children)))
  (when inline-schema
    (when location
      (xslt-compile-error
        "XTSE0215 — xsl:import-schema contains an xs:schema element and also has a schema-location attribute"))
    (let ((tns (attr-value inline-schema nil "targetNamespace")))
      (when (and namespace (not (equal namespace tns)))
        (xslt-compile-error
          "XTSE0215 — xsl:import-schema namespace=~s conflicts with the contained schema's targetNamespace ~s"
          namespace (or tns "(absent)"))))))

(defun held-vocabulary (namespace)
  "The vocabulary the PROCESSOR holds for NAMESPACE, or NIL — what an
   xsl:import-schema finds when it names a namespace and locates no
   document itself: one of the schemas the host configured it with
   (*CONFIGURED-SCHEMAS*), else one in the image
   (XSD:FIND-VOCABULARY: DEFINE-SCHEMA-VOCABULARY's, or an earlier walk
   made with no scope bound). The configured ones first, and by name:
   the registry answers with whatever was walked last for the namespace,
   in the whole image. Added 2026-10-11, when the XSLT30 driver stopped
   leaving its environments' schemas there."
  (or (find namespace *configured-schemas* :key #'xsd:xsd-vocabulary-uri :test #'equal)
      (xsd:find-vocabulary namespace)))

(defun walk-import-schema-location (location namespace base-uri)
  "Resolve and walk the schema document at LOCATION, out of
   PROCESS-IMPORT-SCHEMA for the complexity ratchet (2026-09-06).
   The location is resolved against the declaration's static base URI
   (XSLT 3.0's xsl:import-schema section: the schema-location is a URI
   reference, resolved like any other). A document that will not load
   is XTSE0220 — unless a vocabulary for NAMESPACE is already known, in
   which case the hint was only a hint (the same section: the
   processor may ignore schema-location when it already has the
   namespace's components). A document REFUSED while it is walked — a
   DOM:SKIPPED-REC-FEATURE-REFUSED, which only *STRICT-READINGS* makes, or
   a circular component (XSD:CIRCULAR-SCHEMA-COMPONENT; internal record of 2026-11-25) — is
   XTSE0220 whatever is held: the schema is not valid, and the fallback
   would find the half-walked vocabulary the refused walk left in the
   compile scope (internal record of 2026-11-14, decision of 2026-11-14; until then it did, and
   validated against it). A document that loads but whose target
   namespace is not the one the declaration names is XTSE0220 too, by
   XML Schema Part 1's src-import (import-schema-137's sibling cells;
   an absent namespace attribute means the no-namespace schema, so a
   namespaced document is a mismatch there as well)."
  ;; A URI reference, read by the owner that reads a module's href
  ;; (%MODULE-REFERENCE-PATHNAME): a `file:' URI names its path and an
  ;; escaped octet is the octet. Until 2026-10-12 the location merged as
  ;; a native namestring, so `file:///abs/s.xsd' became a relative path
  ;; under the stylesheet's directory, the load failed — and passed all
  ;; the same whenever the image registry held some vocabulary for the
  ;; namespace, which is how it went unseen until a query's own imports
  ;; stopped landing there (XQ::QUERY-VOCABULARY-SCOPE).
  (let* ((path (%module-reference-pathname location base-uri))
         (vocab (handler-case (xsd:walk-xsd-pathname path)
                  ;; …and an xs:override the reader cannot read, refused
                  ;; by name (internal record of 2026-11-24, decision of 2026-11-24; narrowed by
                  ;; internal record of 2026-11-25, decision of 2026-11-25), and a circular component
                  ;; (internal record of 2026-11-25, decision of 2026-11-25), whatever is held
                  ((or nav:skipped-rec-feature-refused xsd:override-not-read
                       xsd:circular-schema-component)
                   (c)
                    (xslt-compile-error
                      "XTSE0220 — schema ~s (resolved to ~a) is refused: ~a"
                      location (namestring path) c))
                  (error (c)
                    (or (and namespace (held-vocabulary namespace))
                        (xslt-compile-error
                          "XTSE0220 — cannot load schema ~s (resolved to ~a): ~a"
                          location (namestring path) c))))))
    (when (and vocab
               (not (equal (xsd:xsd-vocabulary-uri vocab) (or namespace ""))))
      (xslt-compile-error
        "XTSE0220 — schema document ~s has target namespace ~s, not the ~a the xsl:import-schema declaration names (XML Schema Part 1, src-import)"
        location (xsd:xsd-vocabulary-uri vocab)
        (if namespace (format nil "~s" namespace) "no namespace")))
    vocab))

(defun import-specified-schema (namespace state &optional role)
  "Import the schema the SPECIFICATION names for NAMESPACE into STATE and
   answer true, or answer NIL for a namespace it names none for
   (XSD:SPECIFIED-SCHEMA-VOCABULARIES, where the sentence is quoted: the
   F&O namespace, both Appendix C documents). Whatever else the
   xsl:import-schema declaration carries is not read — `the
   schemaLocation attribute has no effect' — and a schema the caller
   supplied for the namespace does not stand in for it, so the
   declarations are added beside any already held, not deduplicated by
   namespace as an ordinary import is. Until 2026-10-11 a
   schema-location replaced the schema and a bare declaration imported
   C.2 alone (PROCESS-IMPORT-SCHEMA). Into ROLE's components (NIL: the
   unnamed role's; internal record of 2026-10-29)."
  (let ((specified (and namespace (xsd:specified-schema-vocabularies namespace ck:*language-version*))))
    (dolist (vocabulary specified specified)
      (pushnew vocabulary (schema-role-vocabularies state role)))))

(defun process-import-schema (elem state base-uri)
  "xsl:import-schema (schema-aware slice 2): load the schema into an
   xsd-vocabulary and record it on the compile state. Three forms,
   per §3.14 @three-forms: an INLINE xs:schema child; a schema-location resolved
   against the module's base URI; or namespace-only, which is
   implementation-defined schema discovery — we answer with a
   vocabulary already loaded in the image for that URI, else treat
   the declaration as satisfied vacuously (validation against it
   will fail loudly in slice 3, which is the honest place).

   The static shape first — CHECK-IMPORT-SCHEMA-SHAPE (XTSE0010,
   XTSE0215; import-schema-residue, 2026-09-06). Then the HINT rule:
   spec:xslt-30#import-schema (implements) “The schema-location attribute is a URI Reference that gives a hint indicating where a schema document or other resource containing the required definitions may be found.”
   — so when the package already holds a vocabulary for the named
   namespace (the processor's schema pool, an earlier declaration) the
   hint is not followed at all; until 2026-09-06 a hint naming a file
   that did not exist raised XTSE0220 for a namespace the environment
   had already supplied (185a/b/c, 202). A retrieved document is
   WALK-IMPORT-SCHEMA-LOCATION's (XTSE0220 on a namespace mismatch).

   An inline schema's xs:include / xs:import locations resolve against
   the declaration's base URI, xml:base on the element included —
   spec:xslt-30#import-schema (implements) “The base URI of the xs:import element is the same as the base URI of the xsl:import-schema declaration.”
   — where until 2026-09-06 the tree was walked with no base at all and
   the first relative schemaLocation died in MERGE-PATHNAMES (071, 081,
   188).

   XSLT 4.0's role attribute (spec:xslt-40#multiple-schemas “Multiple Schemas”; internal record of 2026-10-29) puts the declaration's
   components into that role, NIL the unnamed role: every rule above is
   per role — the hint, the dedup by namespace — because each role has
   its own synthetic schema document. The role is the declaration's own
   attribute, never an inherited schema-role (QUESTIONS Q2), and it is
   declared even when the declaration finds no vocabulary."
  (let* ((location (attr-value elem nil "schema-location"))
         (namespace (attr-value elem nil "namespace"))
         (role (let ((r (attr-value elem nil "role"))) (and r (xsl-trim r))))
         (schema-children
           (remove-if-not (lambda (c)
                            (and (eq (nav:node-type c) :element)
                                 (equal (nav:local-name c) "schema")
                                 (equal (nav:namespace-uri c)
                                        "http://www.w3.org/2001/XMLSchema")))
                          (nav:child-nodes elem)))
         (inline-schema (first schema-children))
         (known (lambda (uri)
                  (member uri (schema-role-vocabularies state role)
                          :key #'xsd:xsd-vocabulary-uri :test #'equal))))
    (check-import-schema-shape location namespace inline-schema schema-children)
    (when role
      (setf (schema-role-vocabularies state role) (schema-role-vocabularies state role)))
    ;; A namespace whose schema the specification names is that schema
    ;; and nothing the declaration says changes it. Otherwise the hint is
    ;; not followed for a namespace the package already holds; an inline
    ;; schema is its own document and is always read.
    (when (or (import-specified-schema namespace state role)
              (and namespace (not inline-schema) (funcall known namespace)))
      (return-from process-import-schema nil))
    (let ((vocabulary
            (cond
              (inline-schema
               ;; The FULL pipeline, not just the walk: a vocabulary
               ;; without canonical types and registry declarations is
               ;; unconsumable by the validator (slice 3 found slice
               ;; 2's loader half-loading). Includes and imports inside
               ;; it resolve against the declaration's base URI.
               (let ((base (let ((xml-base (attr-value elem "http://www.w3.org/XML/1998/namespace" "base")))
                             (if xml-base (merge-pathnames xml-base base-uri) base-uri))))
                 (note-schema-document
                  state inline-schema
                  (call-walking-for-role
                   state role
                   (lambda ()
                     (handler-case (xsd:finalise-vocabulary
                                    (xsd:walk-xsd-tree inline-schema :base-path base))
                       (error (c)
                         (xslt-compile-error
                          "XTSE0220 — inline schema is not valid: ~a" c))))))))
              ;; A document a used package already walked is that package's
              ;; vocabulary, not a second walk of it: one document, one set
              ;; of components in the transformation (internal record of 2026-12-05 C2).
              (location (let ((entry (registry-entry-for-document state namespace (list location base-uri))))
                          (note-schema-document
                           state (list location base-uri)
                           (if entry
                               (adopt-registry-vocabulary entry)
                               (call-walking-for-role
                                state role
                                (lambda () (walk-import-schema-location location namespace base-uri)))))))
              ;; Namespace-only discovery. FIND-VOCABULARY alone made
              ;; this ORDER-DEPENDENT — it answers with whatever an
              ;; earlier transformation left in the image registry — and
              ;; the XML namespace is the case where that is plainly
              ;; wrong, because it is BUILT IN and shipped as
              ;; src/xsd/xml.xsd. ENSURE-XML-NAMESPACE-VOCABULARY loads
              ;; it on demand, the same fallback PROCESS-IMPORT has had
              ;; for `<xs:import>` since 2026-09-03; the asymmetry
              ;; between the schema-level and stylesheet-level doors is
              ;; what made XSLT30TS `attribute` read 14 alone and 10
              ;; after the `validation` set (2026-09-08).
              ((equal namespace "http://www.w3.org/XML/1998/namespace")
               (xsd:ensure-xml-namespace-vocabulary))
              ;; (The fn namespace never reaches here: its schema is the
              ;; specification's, IMPORT-SPECIFIED-SCHEMA above. It was
              ;; this branch's until 2026-10-11, first by registry-only
              ;; discovery — whichever case ran first decided, and
              ;; `element(*, j:mapType)' was refused under a bare import,
              ;; XSLT30TS json-to-xml-typed-001..007 — then by the
              ;; shipped C.2 file before the registry.)
              (namespace (held-vocabulary namespace))
              (t nil))))
      (when vocabulary
        ;; Dedup by target namespace — importing the same namespace
        ;; twice is legal and idempotent (§3.14 @importing-twice-is-idempotent).
        (unless (funcall known (xsd:xsd-vocabulary-uri vocabulary))
          (push vocabulary (schema-role-vocabularies state role)))))))

(defun embedded-module-or-document (doc fragment href)
  "DOC itself when FRAGMENT is NIL; otherwise the element of DOC that
   FRAGMENT identifies — an EMBEDDED stylesheet module (XSLT 3.0
   §3.12: \"The xsl:stylesheet element may have an id attribute to
   facilitate reference to the stylesheet module within the containing
   document\"), matched on an `id' attribute or `xml:id'. A fragment
   that identifies nothing is XTSE0165: the resource retrieved \"does
   not contain a stylesheet module\"."
  (if (null fragment)
      doc
      (labels ((find-id (n)
                 (when (eq (nav:node-type n) :element)
                   (if (or (equal (attr-value n nil "id") fragment)
                           (equal (attr-value n "http://www.w3.org/XML/1998/namespace" "id")
                                  fragment))
                       n
                       (some #'find-id (nav:child-nodes n))))))
        (or (find-id (if (eq (nav:node-type doc) :document) (nav:document-element doc) doc))
            (xslt-compile-error
             "XTSE0165 — ~s identifies no element of the retrieved document, ~
              so it does not contain a stylesheet module"
             href)))))

(defun %effective-base-directory (elem &optional fallback)
  "The DIRECTORY (a pathname) ELEM's static base URI names, when that is
   a local file, else NIL: XDM 3.1 §5.2's fold — the document's base,
   an external entity's base where one begins, each xml:base on the way
   down replacing or resolving against it — done in PATH space.

   Why not ELEMENT-STATIC-BASE-URI, the same fold in URI space? Because
   the document base it starts from is a raw native path (NAV:BASE-URI
   of `…/sp ace/m.xsl' holds the space), so merging a relative xml:base
   onto it yields a string that is neither: `…/sp ace/' + `x%20y/'. No
   decoding of that is right for both halves, and a directory literally
   named `pct%41dir' must stay that name. Here each xml:base is read as
   the URI reference it is (a `file:' URI through FN::PARSE-FILE-URI,
   RFC 8089; a relative one percent-decoded, RFC 3986 §2.1) and merged
   onto a pathname, so the raw base stays raw. Until 2026-10-07 an
   xml:base of `file:///…/x%20y/', `file://localhost/…' or `file:/…', or a
   relative `x%20y/', sent an xsl:import or xsl:include's href to the
   wrong directory, XTSE0165. An xml:base in another scheme (http:) is
   not local: NIL, as before.

   FALLBACK (a pathname or URI string), when ELEM's document records no
   base: the caller's — the module's directory. A PRUNED tree's nodes
   carry none (the compiler reads one when use-when has excluded
   something), and without it a relative xml:base there had nothing to
   resolve against. The static walk reads the unpruned module and needs
   no fallback (measured: passing one there changed no cell)."
  (let ((dir (let ((b (cl-xml-vocabularies/dom:base-uri elem)))
               (cond ((and b (plusp (length b))) (uri-to-pathname b))
                     ((pathnamep fallback)
                      (make-pathname :name nil :type nil :version nil :defaults fallback))
                     ((and (stringp fallback) (plusp (length fallback)))
                      (uri-to-pathname fallback))))))
    (dolist (n (reverse (nav:axis-ancestor-or-self elem)) dir)
      (when (eq (nav:node-type n) :element)
        (let ((entity (nav:entity-base-uri n)))
          (when entity (setf dir (uri-to-pathname entity))))
        (let ((v (attr-value n "http://www.w3.org/XML/1998/namespace" "base")))
          (when (and v (plusp (length v)))
            (let ((colon (position #\: v)) (slash (position #\/ v)))
              (setf dir
                    (cond ((and (>= (length v) 5) (string-equal "file:" v :end2 5))
                           (uri-to-pathname v))
                          ;; a scheme, and not file: — not a local base
                          ((and colon (plusp colon) (or (null slash) (< colon slash))
                                (every (lambda (c) (or (alphanumericp c) (find c "+-."))) (subseq v 0 colon)))
                           (return nil))
                          (t (make-pathname :name nil :type nil :version nil
                                            :defaults (merge-pathnames
                                                       (cl-xml-vocabularies/fn::%percent-decode v)
                                                       (or dir (host:default-directory))))))))))))))

(defun %element-local-base (elem &optional fallback)
  "ELEM's own static base URI as the directory pathname a relative href
   merges against, when it names a LOCAL file (a path, or a file: URI) —
   an xml:base, or the external parsed entity ELEM arrived through — else
   NIL. One answer for the two readers of an include's href: the compiler
   (PROCESS-INCLUDE-IMPORT) and the static walk (%STATIC-MODULE-ROOT).

   NIL at once when no ancestor-or-self carries an xml:base or an entity
   base: the element's base is then its module's, which the caller
   already holds — and ELEMENT-STATIC-BASE-URI's URI merge cost ~34 KB a
   call, the larger part of what the include set's consing ceiling
   measured (2026-10-05)."
  (when (some (lambda (a)
                (and (eq (nav:node-type a) :element)
                     (or (attr-value a "http://www.w3.org/XML/1998/namespace" "base")
                         (nav:entity-base-uri a))))
              (nav:axis-ancestor-or-self elem))
    (%effective-base-directory elem fallback)))

(defun %no-statics-in-scope-p (root)
  "Nothing inherited, and no static declaration anywhere in ROOT's module
   closure: the bindings at every reference in ROOT are empty, and no
   walk is needed to say so — the usual case, and where the tree-order
   walk's cost on XSLT30TS import/include/resolve-uri went (2026-10-05)."
  (and (null *inherited-static-bindings*)
       (not (%closure-declares-statics-p root nil))))

(defun %static-bindings-at (elem base-uri)
  "The static variables in scope at the xsl:include / xsl:import ELEM
   (§9.6, stylesheet tree order): its module's, declared before it, on
   top of what that module inherited (*INHERITED-STATIC-BINDINGS*) — the
   sub-module's static context starts there (static-021, use-when-0137).
   BASE-URI is the module's directory, for a pruned tree's nodes, which
   carry no base of their own.

   NONE, without a walk, when nothing is inherited and the module's
   closure declares no static (%NO-STATICS-IN-SCOPE-P) — the usual case.
   Otherwise one walk of the module records the answer at EVERY reference
   (*STATIC-BINDINGS-RECORD*), and later references read it. Outside a
   compilation, or for a reference the walk did not record (one its own
   use-when excludes), the walk runs up to ELEM."
  (let ((root (let ((r (nav:root elem)))
                (if (eq (nav:node-type r) :document) (nav:document-element r) r))))
    (if (%no-statics-in-scope-p root)
        '()
        (let ((record (and *static-bindings-record*
                           (or (gethash root *static-bindings-record*)
                               (let ((table (make-hash-table :test 'eq)))
                                 (static-parameter-bindings root :base base-uri :record table)
                                 (setf (gethash root *static-bindings-record*) table))))))
          (multiple-value-bind (bindings found) (and record (gethash elem record))
            (if found
                bindings
                (static-parameter-bindings root :until elem :base base-uri)))))))

(defun archive-module-reference-p (reference)
  "Whether REFERENCE is a URI string naming a PART of a zip archive in a
   spelling of FN::+ARCHIVE-PART-SCHEMES+ — `archive:///a.zip!x.xsl',
   `zip:file:/a.zip!/x.xsl', `jar:…' — which the handler registered for its
   scheme reads (FN::DISPATCH-URI-DOC), not a path to merge. A stylesheet
   module named by one (fn:transform's stylesheet-location, an xsl:include
   or xsl:import href), or referenced under one's base, is retrieved
   through that handler (internal record of 2026-11-19, decision of 2026-11-19). Until then both doors
   merged the URI onto a directory as a path: fn:transform answered
   FOXT0002 `no stylesheet at …/archive:/…' even for a well-formed member,
   and an include of one was XTSE0165."
  (and (stringp reference)
       (cl-xml-vocabularies/fn::archive-part-scheme-p
        (cl-xml-vocabularies/fn::parse-uri-scheme reference))
       (nth-value 1 (cl-xml-vocabularies/fn::parse-archive-part-uri reference))
       t))

(defun %module-reference-pathname (reference directory)
  "The file a module reference names — the href of an xsl:include or
   xsl:import, less any fragment — resolved against DIRECTORY, the base of
   the referencing element. XSLT 3.0 §3.11.1: the href is a URI reference
   \"resolved relative to the base URI of the xsl:include element\", so a
   `file:' URI is read as a URI (RFC 8089 via FN::PARSE-FILE-URI:
   file:///p, file://localhost/p and file:/p all name /p, and a
   percent-encoded octet is the octet), and anything else merges as a
   path once its escapes are decoded — a relative reference is a URI
   reference too, so `sub%20dir/lib.xsl' names `sub dir/lib.xsl' (RFC 3986
   §2.1). Until 2026-10-07 every reference merged as a native namestring,
   so `file:///abs/lib.xsl' became a relative path under DIRECTORY and the
   import was XTSE0165, and so did any escaped relative reference. Both
   doors that resolve a module reference call this:
   PROCESS-INCLUDE-IMPORT and the static walk's %STATIC-MODULE-ROOT.

   An ARCHIVE PART (ARCHIVE-MODULE-REFERENCE-P) is answered as its URI, a
   string, for the handler registered for its scheme to read: a reference
   that names one, or a relative reference under a base that is one,
   merged inside the archive (FN::RESOLVE-AGAINST-ARCHIVE-PART, RFC 3986
   §5.2's merge on the part's path). Until internal record of 2026-11-19 both merged as paths
   (`…/archive:/…/a.zip!x.xsl'), and every such module was XTSE0165."
  (flet ((admitted (path)
           ;; once the read cell admits it (DOM:*TRUST-LOCAL-FILES*, FODC0016
           ;; otherwise; internal record of 2026-11-09): a module, like any file, is a local read
           (cl-xml-vocabularies/fn::refuse-untrusted-file
            path "xsl:include / xsl:import / xsl:import-schema")))
    (cond ((archive-module-reference-p reference)
           (admitted (cl-xml-vocabularies/fn::parse-archive-part-uri reference))
           reference)
          ((and (archive-module-reference-p directory)
                (null (cl-xml-vocabularies/fn::parse-uri-scheme reference)))
           (admitted (cl-xml-vocabularies/fn::parse-archive-part-uri directory))
           (cl-xml-vocabularies/fn::resolve-against-archive-part reference directory))
          (t
           ;; a file: URI, or a network-path reference (//host/p, which keeps
           ;; its authority when resolved), is read only when its authority
           ;; names this machine — XTSE0165 otherwise, the module door's
           ;; cannot-retrieve code (FN::LOCAL-FILE-URI-PATH); until then
           ;; file://host/p and //host/p named the local /p
           (admitted
            (cl-xml-vocabularies/fn::refuse-network-path
             (merge-pathnames (if (or (and (>= (length reference) 5)
                                           (string-equal reference "file:" :end1 5))
                                      (cl-xml-vocabularies/fn::network-path-reference-p reference))
                                  (cl-xml-vocabularies/fn::local-file-uri-path
                                   reference "XTSE0165" "xsl:include / xsl:import")
                                  (cl-xml-vocabularies/fn::%percent-decode reference))
                              directory)
             "XTSE0165" "xsl:include / xsl:import"))))))

(defun %module-reference-truename (path)
  "The identity, as a string, of the module PATH names — PATH being
   %MODULE-REFERENCE-PATHNAME's answer: a file's truename, or an archive
   part's URI itself when the handler registered for its scheme has the
   part (ARCHIVE-MODULE-REFERENCE-P) — or NIL when nothing is there to
   read. The one reading PROCESS-INCLUDE-IMPORT (which reports NIL as
   XTSE0165) and the static walk (%STATIC-MODULE-ROOT) share."
  (if (stringp path)
      (and (eq t (cl-xml-vocabularies/fn::dispatch-uri-doc-available path)) path)
      ;; as PROCESS-INCLUDE-IMPORT read it before: any refusal of
      ;; TRUENAME is a module that cannot be retrieved
      (handler-case (namestring (truename path))
        (error () nil))))

(defun %parse-module (truename &key consume)
  "The document at TRUENAME (a namestring, or an archive part's URI read
   through its scheme's handler: %MODULE-REFERENCE-TRUENAME), parsed at most once per
   reach: the static walk (%STATIC-MODULE-ROOT) and the compiler
   (PROCESS-INCLUDE-IMPORT) both read every included and imported module,
   and share a parse through *STATIC-MODULE-CACHE*. The static walk only
   READS the tree; the compiler CONSUMEs its copy — takes it out of the
   cache — so a module referenced twice (two imports, or an include and
   an import: next-match-017) is still compiled from two distinct trees,
   as it was when every reference parsed its own. Outside a compilation,
   a fresh parse.

   A module that does not parse — not well-formed, not namespace-well-
   formed, an ill-formed XML declaration — is XTSE0165, the scaffold
   reader's error text in the message (internal record of 2026-11-19); until then it reached
   the caller as a bare SCAFFOLD-ERROR, which the code channel reads as
   XTDE0000. XSLT 3.0 §3.11.1 (Locating Stylesheet Modules), whose Note
   under the error adds that the code fits a retrieved resource that is
   not well-formed XML:
   spec:xslt-30#err-XTSE0165 (implements) “does not contain a stylesheet module”

   The read is an ENGINE door of its own (DOM:*ENGINE-REFUSAL-DOOR*): an
   external entity the parse trust refuses (DOM:EXTERNAL-RESOURCE-UNTRUSTED)
   is a module the processor is not able to retrieve — XTSE0165 under 3.1,
   spec:xslt-30#err-XTSE0165 (implements) “not able to retrieve the resource identified by the URI reference”,
   F&O 4.0's FODC0016 under 4.0 (FN::EXTERNAL-REFUSAL-CODE), the refusal's
   report kept. Until internal record of 2026-12-01 it went on to DOM:PARSE-XML's host door,
   `err:FODC0016 — dom:parse-xml: …', at every level."
  (flet ((parse ()
           (handler-case
               (let ((cl-xml-vocabularies/dom:*engine-refusal-door* t))
                 (if (archive-module-reference-p truename)
                     ;; an archive part's URI, through the handler
                     ;; registered for its scheme (internal record of 2026-11-19)
                     (or (cl-xml-vocabularies/fn::dispatch-uri-doc truename)
                         (xslt-compile-error
                          "XTSE0165 — cannot retrieve the stylesheet module ~a" truename))
                     (nav:parse-file-with-base-uri truename)))
             (nav:scaffold-error (c)
               (xslt-compile-error
                "XTSE0165 — the stylesheet module ~a is not well-formed XML: ~a"
                truename c))
             (cl-xml-vocabularies/dom:external-resource-untrusted (c)
               ;; the module by its file name only, as the refusal names
               ;; its entity: the report can reach a remote caller
               (xslt-compile-error
                "~a — the stylesheet module ~a cannot be retrieved: ~a"
                (cl-xml-vocabularies/fn::external-refusal-code c "XTSE0165")
                (if (archive-module-reference-p truename) truename (file-namestring truename))
                c)))))
    (let ((hit (and *static-module-cache* (gethash truename *static-module-cache*))))
      (cond ((and hit consume) (remhash truename *static-module-cache*) hit)
            (hit hit)
            (consume (parse))
            (*static-module-cache*
             (setf (gethash truename *static-module-cache*) (parse)))
            (t (parse))))))

(define-condition principal-module-error (xslt-compilation-error) ()
  (:documentation "The principal stylesheet module's text does not parse:
    XTSE0165 by analogy (%PRINCIPAL-MODULE, internal record of 2026-11-19). A class of its own
    so that fn:transform can tell it apart; from internal record of 2026-11-19 to internal record of 2026-12-08 it
    answered FOXT0003 with this as its cause, and since decision of 2026-12-07 it
    passes the XTSE0165 on (%FN-TRANSFORM-PRINCIPAL)."))

(defun %principal-module (parse where)
  "The document PARSE (a function of no arguments) answers for the
   PRINCIPAL stylesheet module, WHERE naming it in a message. Text that
   does not parse — not well-formed, not namespace-well-formed, an
   ill-formed XML declaration — is XTSE0165 BY ANALOGY, the scaffold
   reader's text kept in the message (decision of 2026-11-19, internal record of 2026-11-19). Until then
   the reader's SCAFFOLD-ERROR reached the caller bare, which the code
   channel reads as XTDE0000.

   No W3C code is defined for it. XSLT 3.0 §3.6 (Stylesheet Modules) puts
   the making of a module outside the specification, in its Note:
   spec:xslt-30#stylesheet-modules (cites) “the way in which stylesheet modules are constructed, from textual XML or otherwise, is outside the scope of this specification”.
   XTSE0165 (XSLT 3.0 §3.11.1, Locating Stylesheet Modules) is defined for
   the resource an xsl:include or xsl:import retrieves — %PARSE-MODULE's
   site (internal record of 2026-11-19) — and its Note reads
   spec:xslt-30#locating-modules (cites) “It is appropriate to use this error code when the resource cannot be retrieved, or when the retrieved resource is not well formed XML”.
   A principal module fails in the same way, so it answers the same code.
   The doors through here: TRANSFORM-STRING, PARSE-STYLESHEET-FILE and
   PARSE-STYLESHEET-TEXT (a caller's parse before COMPILE-STYLESHEET, the
   engine host's), and fn:transform's stylesheet-location and
   stylesheet-text, which pass this XTSE0165 on (%FN-TRANSFORM-PRINCIPAL;
   decision of 2026-12-07, internal record of 2026-12-08: until then FOXT0003 with this as the cause)."
  (handler-case (funcall parse)
    (nav:scaffold-error (c)
      ;; BY ANALOGY to XSLT 3.0 §3.11.1's XTSE0165, whose Note fits a
      ;; retrieved resource that is not well-formed XML: XSLT 3.0 §3.6
      ;; leaves the construction of a module outside the specification,
      ;; so no code is defined for the principal module (decision of 2026-11-19)
      (error 'principal-module-error
             :format-control "XTSE0165 — the principal stylesheet module ~a is not well-formed XML ~
                              (by analogy to XSLT 3.0 §3.11.1: no code is defined for a principal module): ~a"
             :format-arguments (list where c)))))

(defun parse-stylesheet-file (path)
  "The principal stylesheet module at PATH, parsed with its base URI — the
   parse a caller makes before COMPILE-STYLESHEET, and fn:transform's for
   a stylesheet-location. A module that does not parse is XTSE0165 by
   analogy (%PRINCIPAL-MODULE)."
  (%principal-module (lambda () (nav:parse-file-with-base-uri path)) path))

(defun parse-stylesheet-text (text)
  "The principal stylesheet module TEXT (a string) as a document, through
   the scaffold reader — the parse TRANSFORM-STRING, fn:transform's
   stylesheet-text and the engine host make. A module that does not parse
   is XTSE0165 by analogy (%PRINCIPAL-MODULE)."
  (%principal-module (lambda () (nav:parse-xml (coerce text '(simple-array character (*)))))
                     "given as text"))

(defun %enter-level-module (state precedence canonical kind)
  "Enter the module CANONICAL in the table of its stylesheet level (one
   import PRECEDENCE; COMPILE-STATE-LEVEL-MODULES) and answer T — or, at an
   XSLT 4.0 processor, answer NIL for an xsl:include (KIND :include) of a
   module the level already holds, which is ignored: spec:xslt-40#include
   “Stylesheet Inclusion”, `If two or more xsl:include declarations within
   the same stylesheet level reference the same absolute URI … then the
   duplicate xsl:include declarations, other than the first in declaration
   order, are ignored. Similarly, an xsl:include declaration that references
   the top-level stylesheet module within its stylesheet level is ignored.'
   The walk is in declaration order, so the first met is the first; a level
   is one PRECEDENCE, and the rule `does not apply when multiple xsl:include
   declarations for the same module appear in different stylesheet levels'.
   PROCESS-INCLUDE-IMPORT asks BEFORE its cycle check: an include cycle
   always returns to a module its level holds, so at 4.0 none reaches
   XTSE0180, which XSLT 4.0 no longer defines. A 3.0 processor
   (XSLT-40-COMPILE-P shut) loads the module again, as before."
  (let ((entry (cons precedence canonical)))
    (if (and (eq kind :include)
             (xslt-40-compile-p)
             (member entry (compile-state-level-modules state) :test #'equal))
        nil
        (progn (push entry (compile-state-level-modules state)) t))))

(defun %refuse-include-cycle (state canonical kind)
  "Refuse a reference (KIND :include or :import) to CANONICAL, a module on
   the CURRENT include ancestry chain (COMPILE-STATE-INCLUDE-ANCESTRY): a
   module may not directly or indirectly include OR import itself, and the
   two mechanisms have two codes, XTSE0180 and XTSE0210. KIND is the
   reference followed RIGHT NOW — the one that closes the cycle — so it
   picks the code (PROCESS-INCLUDE-IMPORT's comment at the call says why)."
  (when (member canonical (compile-state-include-ancestry state) :test #'equal)
    (xslt-compile-error
      "~A — stylesheet module ~s directly or indirectly ~A itself"
      (if (eq kind :import) "XTSE0210" "XTSE0180")
      canonical
      (if (eq kind :import) "imports" "includes"))))

(defun process-include-import (elem state base-uri precedence kind)
  "Load the stylesheet referenced by ELEM's `href` and recursively
   walk it. KIND is :include or :import — it picks the caller's
   PRECEDENCE, and also which of the two circularity codes applies
   (see below)."
  (let* ((href (required-attribute elem "href" "xsl:include / xsl:import"))
         ;; A FRAGMENT identifier names an EMBEDDED module (§3.12) inside
         ;; the retrieved document — `include-0102a.xml#embedded'. The
         ;; resource is the part before `#'; until 2026-10-05 the whole
         ;; href went to the filesystem and every such reference was
         ;; XTSE0165 (XSLT30TS include-0102/0103).
         (hash (position #\# href))
         (fragment (and hash (subseq href (1+ hash))))
         ;; Against the BASE URI OF THE ELEMENT (§3.11.1: \"resolved
         ;; relative to the base URI of the xsl:include element\") — which
         ;; is not always its module's: an xml:base on it or an ancestor,
         ;; or an EXTERNAL PARSED ENTITY it arrived through (XDM §5.2,
         ;; NAV:ENTITY-BASE-URI; include-0101's xsl:import comes from
         ;; x/xinc01c.xsl and names x/xinc01d.xsl). BASE-URI, the module's
         ;; directory, when the element carries no local base of its own
         ;; (a pruned tree's nodes carry none).
         (own-base (%element-local-base elem base-uri))
         (path (%module-reference-pathname (if hash (subseq href 0 hash) href)
                                           (or own-base base-uri)))
         ;; XTSE0165: the spec makes "cannot retrieve the referenced
         ;; module" a stylesheet error with a code, not whatever the
         ;; host filesystem says. TRUENAME on a missing file signalled a
         ;; raw `Failed to find the TRUENAME of …`, which the
         ;; conformance drivers — which SELECT on the code — could only
         ;; record as the wrong error.
         ;;
         ;; This is NOT a base-URI bug, though it looks like one: the
         ;; path in the message is correctly resolved against the
         ;; including module's directory, and the file genuinely is not
         ;; there (`no-existent.xsl`, `magic:/file.xsl`). I diagnosed it
         ;; as base-URI resolution from a repro that omitted :base-uri
         ;; and so produced the symptom itself.
         ;; An archive part's identity is its URI, the part read through
         ;; its scheme's handler (%MODULE-REFERENCE-TRUENAME; internal record of 2026-11-19).
         (resolved (or (%module-reference-truename path)
                       (xslt-compile-error
                        "XTSE0165 — cannot retrieve the stylesheet module ~s (resolved to ~a)"
                        href (if (stringp path) path (namestring path)))))
         ;; the module's identity for the cycle check: two embedded
         ;; modules of one document are two modules
         (canonical (if fragment (concatenate 'string resolved "#" fragment) resolved)))
    ;; A module may not directly or indirectly include OR import
    ;; itself — §3.11.2 @two-distinct-codes/§3.11.3 give this TWO DISTINCT codes depending
    ;; on which mechanism closes the cycle: XTSE0180 says "includes
    ;; itself" (nothing about import), and XTSE0210, in the IMPORT
    ;; section, separately says "imports itself" — confirmed against
    ;; the real W3C error-0180a-f (chains of xsl:include only) and
    ;; error-0210a-f (chains of xsl:import only), both expecting their
    ;; OWN code specifically, not the other. KIND is which reference
    ;; is being followed RIGHT NOW — the one that closes the cycle, if
    ;; it does — so it is exactly what picks the code.
    ;;
    ;; This is about the CURRENT ancestry chain, not "have we ever
    ;; loaded this path before" — §3.11.2's @own-note own note is explicit that
    ;; revisiting the same module via two UNRELATED paths is legal
    ;; ('not intrinsically an error... doing so can cause errors
    ;; because of duplicate definitions', about a different, narrower
    ;; failure mode than mere repetition). A module reached via
    ;; xsl:include AND ALSO via xsl:import from the same stylesheet —
    ;; next-match-017's whole premise — is exactly this legal case:
    ;; two SEPARATE, unrelated inclusions at two different import
    ;; precedences, each contributing its own copy of the module's
    ;; declarations. A permanent 'ever visited' memo (the previous
    ;; behaviour here) silently dropped the second one, collapsing two
    ;; precedence levels' worth of template rules into one and
    ;; breaking xsl:next-match's ranking between them.
    ;; XSLT 4.0, BEFORE the cycle check: an xsl:include of a module its
    ;; stylesheet level already holds is ignored (%ENTER-LEVEL-MODULE).
    (unless (%enter-level-module state precedence canonical kind)
      (return-from process-include-import nil))
    (%refuse-include-cycle state canonical kind)
    ;; Through the scaffold reader with provenance — the same parse
    ;; fn:doc uses — rather than cxml into an STP builder. An included
    ;; module needs its base URI as much as the top one does: its own
    ;; xsl:includes resolve against it.
    ;; The static variables in scope at ELEM (§9.6, stylesheet tree
    ;; order): the including module's, declared before this reference,
    ;; on top of what IT inherited — the sub-module's static context
    ;; starts there (static-021, use-when-0137).
    (let ((*inherited-static-bindings* (%static-bindings-at elem base-uri)))
    (let ((sub-doc (embedded-module-or-document
                    (%parse-module resolved :consume t)
                    fragment href))
          ;; an archive part's base is its URI: a reference in it merges
          ;; inside the archive (%MODULE-REFERENCE-PATHNAME)
          (sub-base (if (stringp path)
                        path
                        (make-pathname :defaults path :name nil :type nil))))
      ;; An embedded module's base is its OWN static base URI — the
      ;; module element's xml:base (and its ancestors') applies, not just
      ;; the document's location (include-0103: xml:base="x/")
      (when fragment
        (let ((u (element-static-base-uri sub-doc)))
          (when (and u (plusp (length u)))
            (setf sub-base (module-base-directory u)))))
      (push canonical (compile-state-include-ancestry state))
      (unwind-protect
          ;; APPLY-STATIC-EXCLUSIONS on the INCLUDED/IMPORTED module
          ;; too — COMPILE-STYLESHEET only ever ran it on the
          ;; principal root, so use-when and shadow attributes
          ;; (`_inherit-namespaces="{$INHERIT}"` etc.) were inert in
          ;; any module reached via xsl:import/xsl:include: read as
          ;; ordinary unrecognised attributes, silently keeping the
          ;; real attribute's spec default. Every copy-06xx case using
          ;; the shared-behaviour-via-import pattern showed this;
          ;; every case NOT using import was already correct. This
          ;; function's own docstring already named the :EXCLUDED
          ;; contract ("an xsl:include of such a module contributes
          ;; nothing") — the wiring here was the missing half.
          ;;
          ;; SUB-ELEM (not SUB-DOC, the raw :document node) — passing
          ;; the document itself made the fix silently no-op:
          ;; STYLESHEET-USES-STATIC-FEATURES-P's scan only descends
          ;; through :element nodes, so handed a :document it never
          ;; even looks at the root xsl:stylesheet element.
          ;; COMPILE-STYLESHEET avoids this by unwrapping to ROOT-ELEM
          ;; before its own call (line ~373); mirrored here.
          (let* ((sub-elem (if (eq (nav:node-type sub-doc) :document)
                               (nav:document-element sub-doc)
                               sub-doc))
                 (pruned (apply-static-exclusions sub-elem)))
            ;; XTSE0165: "the resource that is retrieved does not contain
            ;; a stylesheet module" — an xsl:package is a package
            ;; manifest, not a module (package-910)
            (when (xsl-element-p sub-elem "package")
              (xslt-compile-error
                "XTSE0165 — ~s is an xsl:package, not a stylesheet module, and cannot be ~a"
                href (if (eq kind :import) "imported" "included")))
            (unless (eq pruned :excluded)
              ;; Static validity for THIS module too, as %COMPILE-
              ;; STYLESHEET checks the principal's: an included module's
              ;; `<xsl:element name="dummy" att="error"/>' compiled
              ;; unremarked until 2026-10-05 (import-2402/2404, XTSE0090).
              (let ((module-root (if (eq (nav:node-type pruned) :document)
                                     (nav:document-element pruned)
                                     pruned)))
                (validate-stylesheet module-root)
                ;; …and its [xsl:]schema-role values, for XTSE4045 (internal record of 2026-10-29)
                (note-schema-role-uses module-root state))
              (let ((*module-below-principal-level*
                      (or *module-below-principal-level* (eq kind :import))))
                (walk-stylesheet-module pruned state sub-base precedence))))
        (pop (compile-state-include-ancestry state)))))))

(defun schedule-deferred-body (finish targets elem)
  "Queue FINISH — a declaration header's body closure (COMPILE-TEMPLATE-
   HEADER, COMPILE-XSL-FUNCTION-HEADER, COMPILE-GLOBAL-DECL-HEADER) — for
   TARGETS, the structures it fills, with the dynamic context the walk
   established for ELEM: the module's effective version, the principal
   module document, whether the module sits below the principal, and the
   element being compiled — so the body compiles later exactly as it
   would have here. Compiles at once instead when no compilation is
   queueing (*DEFERRED-BODIES* unbound) or the switch is off
   (*DEFER-BODIES*). Defined after *MODULE-BELOW-PRINCIPAL-LEVEL*'s
   defvar, which it reads."
  (if (and *deferred-bodies* *defer-bodies*)
      (let ((version *compile-effective-version*)
            (principal *principal-module-document*)
            (below *module-below-principal-level*)
            (element *compile-element*))
        (push (lambda ()
                (let ((*compile-effective-version* version)
                      ;; and its language (decision of 2026-12-04)
                      (ck:*language-version* (region-language-version version))
                      (*principal-module-document* principal)
                      (*module-below-principal-level* below)
                      (*compile-element* element))
                  ;; the static-error boundary the walk gave ELEM
                  ;; (%WALK-TOP-LEVEL-CHILDREN), so *STATIC-ERROR-POLICY*
                  ;; :ALL records a body's error against its declaration
                  (with-static-error-boundary (elem nil)
                    (funcall finish targets))))
              (cdr *deferred-bodies*)))
      (funcall finish targets)))

(defun drain-deferred-bodies ()
  "Compile every body SCHEDULE-DEFERRED-BODY queued, in declaration order,
   and empty the queue."
  (when *deferred-bodies*
    (let ((queued (reverse (cdr *deferred-bodies*))))
      (setf (cdr *deferred-bodies*) nil)
      (mapc #'funcall queued))))

(defvar *global-precedences* (host:make-hash-table* :test 'eq :weakness :key)
  "A global's list (DECLARE-GLOBAL's) → the import precedence of the
   module declaring it, for HIGHEST-PRECEDENCE-GLOBALS. A table beside
   the list, as *FUNCTION-NEW-EACH-TIME* is beside the function.")

(defun note-global-precedence (global precedence)
  "Record GLOBAL's PRECEDENCE; answer GLOBAL."
  (setf (gethash global *global-precedences*) precedence)
  global)

(defun highest-precedence-globals (globals)
  "GLOBALS without the bindings a binding of the same name and HIGHER
   import precedence hides — XSLT 3.0 §9.5: of several global variables
   with one name, the one of highest import precedence is used. The
   runtime's choice used to be tree order, which equals precedence only
   while every xsl:import comes first; a module that INCLUDES a module
   that IMPORTS, after its own declarations, put the lower-precedence
   binding last and it won (XSLT30TS import-0001/0002). Bindings with no
   recorded precedence (merged from a used package) are kept."
  (let ((top (make-hash-table :test 'equal)))
    (dolist (g globals)
      (let ((p (gethash g *global-precedences*)))
        (when p
          (setf (gethash (third g) top) (max p (gethash (third g) top p))))))
    (remove-if (lambda (g)
                 (let ((p (gethash g *global-precedences*)))
                   (and p (< p (gethash (third g) top p)))))
               globals)))

(defun declare-global (elem kind)
  "The top-level walk's door for a global xsl:variable / xsl:param: its
   header now (COMPILE-GLOBAL-DECL-HEADER), its value queued
   (SCHEDULE-DEFERRED-BODY); returns the global's list, whose source is
   filled when the queue drains."
  (multiple-value-bind (global finish) (compile-global-decl-header elem kind)
    (schedule-deferred-body finish (list global) elem)
    global))

(defun resolve-name-with-default-namespace (name elem)
  "NAME's identity symbol as a cdata-section-elements entry reads it:
   RESOLVE-COMPONENT-NAME's, except that an UNPREFIXED name takes ELEM's
   default namespace (the xmlns=\"uri\" in scope) — XSLT 3.0 §26."
  (let ((default (and (not (find #\: name))
                      (cdr (find-if (lambda (b) (member (car b) '(nil "") :test #'equal))
                                    (nav:in-scope-namespace-bindings elem))))))
    (if (and default (plusp (length default)))
        (cl-xml-vocabularies/eqname:name-symbol (format nil "Q{~a}~a" default (xsl-trim name)))
        (resolve-component-name name elem))))

(defun check-output-method (method elem)
  "XTSE1570 for an xsl:output METHOD that is no valid EQName, or an
   unprefixed one naming no method of Serialization 3.1 (xml, html,
   xhtml, text, json, adaptive). A prefixed QName names an
   implementation-defined method: its prefix must be in scope
   (RESOLVE-COMPONENT-NAME's XTSE0280) and OUTPUT-METHOD-KEYWORD reads
   it as xml. Not checked until 2026-10-05: `method=\"your::xml\"' was
   read as xml (XSLT30TS error-1570a)."
  (when method
    (let* ((m (xsl-trim method))
           (colon (position #\: m)))
      (cond
        ((and (> (length m) 2) (string= "Q{" m :end2 2)))
        ((null colon)
         (unless (member m '("xml" "html" "xhtml" "text" "json" "adaptive") :test #'string=)
           (xslt-compile-error "XTSE1570 — xsl:output method=~S names no output method" m)))
        ((not (and (cl-xml-vocabularies/xml-names:ncname-p (subseq m 0 colon))
                   (cl-xml-vocabularies/xml-names:ncname-p (subseq m (1+ colon)))))
         (xslt-compile-error "XTSE1570 — xsl:output method=~S is not a valid EQName" m))
        (t (resolve-component-name m elem))))))

(defun check-output-attribute-domains (elem)
  "Each serialization attribute of the xsl:output ELEM against its
   parameter's domain, before any is read: the code
   SERIALIZATION-ATTRIBUTE-DOMAIN-CODE owes a static value (XTSE0020, or
   SEPM0016 for doctype-system and encoding) — internal record of 2026-12-05's predicate, the
   one the parameter document asks. Method is CHECK-OUTPUT-METHOD's
   (XTSE1570), asked first. A prefixed json-node-output-method names an
   implementation-defined method, its prefix resolved like method's
   (RESOLVE-COMPONENT-NAME's XTSE0280, XSLT 3.0 §5.1.1 Qualified Names):
   it was interned as a keyword, never resolved. internal record of 2026-12-06, 2026-12-06:
   until then a doctype-system holding both quotation marks was written as
   a broken DOCTYPE, and a static standalone or doctype-public outside its
   type was SEPM0016 where XSLT 3.0 §2.2 Notation owes XTSE0020."
  (dolist (name +xslt-30-serialization-attributes+)
    (let* ((value (attr-value elem nil name))
           (code (and value (serialization-attribute-domain-code name value nil))))
      (when code
        (xslt-compile-error "~A — xsl:output ~A=~S is outside the serialization parameter's domain"
                            code name value))))
  (let ((jm (attr-value elem nil "json-node-output-method")))
    (when (and jm (find #\: jm) (not (search "Q{" jm)))
      (resolve-component-name (xsl-trim jm) elem))))

(defun compile-output-spec (elem)
  "Parse an `xsl:output` element into an xslt-output-spec — the
   compile-time door of OUTPUT-SPEC-FROM-READER (builder.lisp), which
   an xsl:result-document's evaluated attribute value templates enter
   at run time. Options not supplied stay at their defaults — callers
   (MERGE-OUTPUT-SPEC, the serializer) rely on that so a later partial
   override only touches the named attributes. Its attributes are judged
   first (CHECK-OUTPUT-METHOD, then CHECK-OUTPUT-ATTRIBUTE-DOMAINS), so the
   reader's own later refusals never answer for a static value (internal record of 2026-12-06)."
  (check-output-method (attr-value elem nil "method") elem)
  (check-output-attribute-domains elem)
  (let ((resolver (lambda (n) (resolve-component-name n elem)))
        (spec (output-spec-from-reader (lambda (name) (attr-value elem nil name))
                                       (lambda (n) (resolve-component-name n elem))
                                       (lambda (n) (resolve-name-with-default-namespace
                                                    n elem))))
        (pd (attr-value elem nil "parameter-document")))
    ;; XSLT 3.0 §26: parameter-document, `dereferenced, after resolution
    ;; against the base URI of the xsl:output element', its parameters
    ;; over the declaration's own (APPLY-PARAMETER-DOCUMENT).
    (if pd
        (apply-parameter-document spec pd (nav:base-uri elem) resolver)
        spec)))

(defun compile-character-map (elem)
  "Compile `<xsl:character-map name=QNAME use-character-maps=QNAMES?>`
   whose children must all be xsl:output-character (§26.1).

   Mappings are collected in source order; the resolver flattens
   use-character-maps chains depth-first at serialize-time."
  (let* ((name (resolve-component-name
                 (required-attribute elem "name" "xsl:character-map")
                 elem))
         (use-s (attr-value elem nil "use-character-maps"))
         (use-maps (when use-s
                    (mapcar (lambda (n) (resolve-component-name n elem))
                            (split-whitespace use-s))))
         (mappings '()))
    (dolist (child (nav:child-nodes elem))
      (when (xsl-element-p child "output-character")
        (let* ((char-s (required-attribute child "character" "xsl:output-character"))
               (str (required-attribute child "string" "xsl:output-character")))
          (unless (= 1 (length char-s))
            (xslt-compile-error
              "xsl:output-character/@character must be one codepoint, ~
               got ~S" char-s))
          (push (cons (char char-s 0) str) mappings))))
    (make-xslt-character-map :name name
                             :mappings (nreverse mappings)
                             :use-maps use-maps)))

(defun xsl-boolean-attr (s default)
  "An XSLT boolean attribute, DEFAULT when absent or unrecognised.

   For the ones that default ON, where `(equal s \"no\")` is the
   tempting spelling and the wrong one: the type admits
   `no`/`false`/`0` equally, so a stylesheet computing the value —
   `_copy-namespaces=\"{$COPY}\"` with a boolean static parameter,
   which is how the conformance suite drives the matrix — writes
   `false` and was read as YES."
  (let ((s (xsl-trim s)))
    (cond ((null s) default)
          ((member s '("yes" "true" "1") :test #'equal) t)
          ((member s '("no" "false" "0") :test #'equal) nil)
          (t default))))

(defun compile-attribute-set (elem)
  "Compile `<xsl:attribute-set name=QNAME use-attribute-sets=QNAMES?>`
   whose children must all be xsl:attribute (§10.2), whole:
   COMPILE-ATTRIBUTE-SET-HEADER, then its attributes at once.

   Each child is compiled as a normal xsl:attribute IR; at use-time
   we just replay those IRs against the live builder."
  (multiple-value-bind (aset finish) (compile-attribute-set-header elem)
    (funcall finish (list aset))
    aset))

(defun compile-attribute-set-header (elem)
  "The DECLARATION of an xsl:attribute-set — name, use-attribute-sets,
   streamable, abstract — with its xsl:attribute children returned as a
   closure: (values ATTRIBUTE-SET FINISH). (funcall FINISH TARGETS)
   compiles the children once and installs them in each of TARGETS.
   narrative/static-analysis-layer-2026-10, slice 3 stage C."
  (let* ((name (let ((n (resolve-component-name
                         (required-attribute elem "name" "xsl:attribute-set")
                         elem)))
                 (%refuse-reserved-component-name n "xsl:attribute-set")
                 n))
         (use-s (attr-value elem nil "use-attribute-sets"))
         (use-sets (when use-s
                    (mapcar (lambda (n) (resolve-component-name n elem))
                            (split-whitespace use-s))))
         (aset (make-xslt-attribute-set
                :name name
                :use-sets use-sets
                ;; XSLT 3.0 §10.2.3 — declared-streamable
                :streamable (xsl-boolean-attr (attr-value elem nil "streamable") nil)
                :abstract (equal (attr-value elem nil "visibility") "abstract")
                :attrs nil)))
    (values
      aset
      (lambda (targets)
        (let ((attrs '()))
          (dolist (child (nav:child-nodes elem))
            (when (xsl-element-p child)
              (unless (equal (nav:local-name child) "attribute")
                (xslt-compile-error
                  "xsl:attribute-set `~A' may contain only xsl:attribute ~
                   children, got ~S"
                  name (nav:local-name child)))
              (push (register-instruction-location
                      (compile-xsl-instruction child) child)
                    attrs)))
          (let ((attrs (nreverse attrs)))
            (dolist (target targets)
              (setf (xslt-attribute-set-attrs target) attrs))))))))

;;; ===================================================================
;;; xsl:namespace-alias (§11.1.4) + xsl:decimal-format (§5.4)
;;; ===================================================================

(defun %namespace-for-prefix (bindings prefix)
  "PREFIX resolved in BINDINGS (as NAV:IN-SCOPE-NAMESPACE-BINDINGS spells
   them): the URI, or NIL. PREFIX = NIL (or empty string) looks up the
   default namespace. The lookup LOOKUP-NAMESPACE-FOR-PREFIX (native
   bindings) and LOOKUP-STATIC-NAMESPACE-FOR-PREFIX (applicable static
   namespaces) share; moved out of the former 2026-10-13 (P3)."
  (let* ((effective-prefix (or prefix ""))
         (u (cdr (assoc effective-prefix bindings :test #'equal))))
    (cond
      ;; "xml" is bound on every element by Namespaces in XML 1.0 §3
      ;; WITHOUT a declaration — nav:in-scope-namespace-bindings
      ;; deliberately excludes it (its own docstring says so; callers
      ;; that want it, like the namespace axis, cons it back on). This
      ;; function never did, so `<xsl:namespace-alias
      ;; result-prefix="xml"/>` reported "no in-scope declaration" for
      ;; a prefix that is never wrong to use — found via error-0810b,
      ;; where it masked the REAL fault (a genuine XTSE0810 duplicate-
      ;; declaration conflict) behind a spurious XTSE0812. Checked
      ;; first because a document COULD in principle carry an
      ;; (invalid, but let's not choke on it) xmlns:xml redeclaring
      ;; something else — the universal binding wins regardless.
      ((equal effective-prefix "xml") "http://www.w3.org/XML/1998/namespace")
      ;; Default-namespace declaration with empty URI is the
      ;; 'undeclare the default' shape; treat as NIL.
      ((and (equal effective-prefix "") (or (null u) (equal u ""))) nil)
      (t u))))

(defun lookup-namespace-for-prefix (elem prefix)
  "Resolve PREFIX to a URI in ELEM's in-scope (NATIVE) namespace map.
   PREFIX = NIL (or empty string) looks up the default namespace.
   Returns the URI or NIL when no declaration is in scope. For the
   constructs that read native bindings whatever the module declares —
   xsl:namespace-alias, [xsl:]exclude-result-prefixes,
   [xsl:]extension-element-prefixes; a prefix in an XPath expression,
   pattern or QName-valued attribute asks LOOKUP-STATIC-NAMESPACE-FOR-
   PREFIX.

   Namespace declarations are not attributes (nav:attributes never
   sees `xmlns:foo`), so the prefix is looked up in ELEM's in-scope
   namespace bindings through the navigator, which every backend
   answers with the ancestors' declarations included. NIL when PREFIX
   is not in scope (the caller treats this as 'no in-scope
   declaration')."
  ;; Through the navigator (any backend). Until 2026-08-19 this was
  ;; `stp:find-namespace` behind a `typep cxml-stp:element`, answering
  ;; NIL for every other backend — a prefix in a scaffold- or piece-
  ;; parsed stylesheet resolved to nothing.
  (%namespace-for-prefix (nav:in-scope-namespace-bindings elem) prefix))

(defun lookup-static-namespace-for-prefix (elem prefix)
  "PREFIX resolved in ELEM's applicable static namespaces
   (ELEMENT-STATIC-NAMESPACE-BINDINGS): the URI, or NIL — for a prefix in
   an XPath expression, a pattern, or a QName-valued attribute such as
   xsl:call-template/@name. 2026-10-13 (P3)."
  (%namespace-for-prefix (element-static-namespace-bindings elem) prefix))

(defun resolve-namespace-alias-prefix (elem prefix-token)
  "Map a stylesheet-prefix or result-prefix token (as written in the
   xsl:namespace-alias element) to a URI. The pseudo-token \"#default\"
   resolves to the default in-scope namespace (or empty URI if none).
   Returns (values uri actual-prefix-string-or-nil)."
  (cond
    ((or (null prefix-token) (equal prefix-token ""))
     (xslt-compile-error
       "xsl:namespace-alias prefix attribute must not be empty"))
    ((equal prefix-token "#default")
     (values (or (lookup-namespace-for-prefix elem nil) "")
             nil))
    (t
     (let ((uri (lookup-namespace-for-prefix elem prefix-token)))
       (unless uri
         (xslt-compile-error
           "XTSE0812 — xsl:namespace-alias prefix `~A' has no in-scope ~
            declaration"
           prefix-token))
       (values uri prefix-token)))))

(defun process-namespace-alias (elem state &optional precedence)
  "Compile a top-level xsl:namespace-alias declaration. Records the
   mapping stylesheet-URI → (result-URI . result-prefix) on STATE's
   namespace-aliases registry. Last declaration with the same
   stylesheet-URI wins (matches §11.1.4 last-wins semantics for
   competing aliases)."
  (let ((stylesheet-pref (required-attribute elem "stylesheet-prefix" "xsl:namespace-alias"))
        (result-pref (required-attribute elem "result-prefix" "xsl:namespace-alias")))
    (multiple-value-bind (ss-uri _) (resolve-namespace-alias-prefix elem stylesheet-pref)
      (declare (ignore _))
      (multiple-value-bind (res-uri res-prefix)
          (resolve-namespace-alias-prefix elem result-pref)
        ;; Last-wins only AMONG EQUALS: a declaration of lower import
        ;; precedence than one already seen for this URI does not
        ;; replace it (§11.1.4 uses the highest precedence). Tree order
        ;; stood in for precedence until 2026-10-05, and an import
        ;; reached through an include placed after the alias won
        ;; (XSLT30TS import-0001/0002).
        (let ((prior (and *alias-decls* precedence
                          (gethash (or ss-uri "") *alias-decls*))))
          ;; every declaration of the literal URI, for XTSE0810 after the walk
          (when *alias-decls*
            (push (list* precedence elem (or res-uri ""))
                  (gethash (or ss-uri "") *alias-decls*)))
          (unless (some (lambda (d) (and (first d) (> (first d) precedence))) prior)
            (setf (gethash (or ss-uri "")
                           (compile-state-namespace-aliases state))
                  (cons (or res-uri "") res-prefix))))))))

(defun check-alias-conflicts ()
  "XTSE0810: aliases of one literal namespace URI at its highest
   precedence, within ONE document (sibling imports share a precedence
   number here — CHECK-GLOBAL-DECLARATIONS), must name one target URI.
   spec:xslt-30#err-XTSE0810 (implements) “more than one such declaration with the same literal namespace URI and the same import precedence and different values for the target namespace URI”"
  (when *alias-decls*
    (maphash
     (lambda (uri decls)
       (let* ((top (reduce #'max decls :key (lambda (d) (or (first d) 0))))
              (at-top (remove-if-not (lambda (d) (eql (or (first d) 0) top)) decls)))
         (dolist (d at-top)
           (let* ((root (nav:root (second d)))
                  (targets (remove-duplicates
                            (mapcar #'cddr (remove-if-not (lambda (e) (eq (nav:root (second e)) root))
                                                          at-top))
                            :test #'string=)))
             (when (cdr targets)
               (let ((*compile-element* (second d)))
                 (xslt-compile-error
                  "XTSE0810 — xsl:namespace-alias declarations at one import precedence map ~
                   ~s to different namespaces ~{~s~^, ~}" uri targets))
               (return))))))
     *alias-decls*)))

(defun process-decimal-format (elem state &optional precedence)
  "Compile a top-level xsl:decimal-format declaration into a
   fn:decimal-format instance, registered on STATE under its @name
   (NIL = default decimal-format). Reuses the fn package's struct
   directly so fn:format-number can consult it without a converter.

   Spec §5.4 @default-declaration-is-fallback makes the default declaration's values the fallback
   for unset attributes on named formats; we don't apply that merge
   here (each named format takes its own defaults from the struct's
   slot-defaults, matching F&O §4.7.3 directly). Re-declarations of
   the same name are merged attribute by attribute after the walk
   (MERGE-DECIMAL-FORMATS); the format registered here stands only until
   then."
  (let ((name (attr-value elem nil "name"))
        (df (cl-xml-vocabularies/fn::make-decimal-format)))
    ;; An attribute absent keeps the struct's default; a character-valued
    ;; one must not be empty. The property → slot map is fn's
    ;; (SET-DECIMAL-FORMAT-PROPERTY), shared with XQuery's declaration
    ;; since 2026-10-08. exponent-separator (XSLT 3.0 §4.7, the XPath 3.1
    ;; property) was never read until 2026-09-20 — masked while
    ;; fn:format-number matched its default `e' case-insensitively
    ;; (format-number-069a declares "E").
    (dolist (attr '("decimal-separator" "grouping-separator" "infinity" "minus-sign"
                    "NaN" "percent" "per-mille" "zero-digit" "digit"
                    "pattern-separator" "exponent-separator"))
      (let ((v (attr-value elem nil attr)))
        (when v
          (when (and (zerop (length v)) (not (member attr '("infinity" "NaN") :test #'string=)))
            (xslt-compile-error "xsl:decimal-format @~A must be a single character" attr))
          (cl-xml-vocabularies/fn::set-decimal-format-property df attr v))))
    (progn
      ;; Keyed by EXPANDED name (FN::DECIMAL-FORMAT-KEY), the prefix
      ;; resolved in this declaration's own namespaces — as
      ;; fn:format-number's third argument is resolved in the calling
      ;; expression's, so the two meet on the name and not its spelling.
      ;; An unbound prefix is XTSE0280, a name that is no EQName XTSE0020.
      (let ((key (and name
                      (multiple-value-bind (key reason)
                          (cl-xml-vocabularies/fn::decimal-format-name-key
                           name
                           (lambda (prefix)
                             (cdr (assoc prefix (element-static-namespace-bindings elem)
                                         :test #'equal))))
                        (when reason
                          (xslt-compile-error "~:[XTSE0020~;XTSE0280~] — xsl:decimal-format name: ~A"
                                              (search "not bound" reason) reason))
                        key))))
        ;; inside a compilation the MERGED format is judged after the walk
        (unless *decimal-format-decls*
          (%check-decimal-format-characters df))
        ;; every declaration of the name, for XTSE1290 and the merge after the walk
        (when *decimal-format-decls*
          (push (list* precedence elem
                       (loop for attr in '("decimal-separator" "grouping-separator"
                                           "infinity" "minus-sign" "NaN" "percent"
                                           "per-mille" "zero-digit" "digit"
                                           "pattern-separator" "exponent-separator")
                             for v = (attr-value elem nil attr)
                             when v collect (cons attr v)))
                (gethash key *decimal-format-decls*)))
        (setf (gethash key (compile-state-decimal-formats state)) df)))))

(defun %check-decimal-format-characters (df)
  "XTSE1295 and XTSE1300 on one decimal format DF's values.
   spec:xslt-30#err-XTSE1295 (implements) “if the character specified in the zero-digit attribute is not a digit or is a digit that does not have the numeric value zero”
   spec:xslt-30#err-XTSE1300 (implements) “the variables representing characters used in a picture string do not each have distinct values”"
  (let ((zero (cl-xml-vocabularies/fn::decimal-format-zero-digit df)))
    (unless (eql (cl-xml-vocabularies/text:decimal-digit-value (char-code zero)) 0)
      (xslt-compile-error
       "XTSE1295 — xsl:decimal-format zero-digit ~s is not a digit whose value is zero" zero)))
  (let ((roles (list (cons "decimal-separator" (cl-xml-vocabularies/fn::decimal-format-decimal-separator df))
                     (cons "grouping-separator" (cl-xml-vocabularies/fn::decimal-format-grouping-separator df))
                     (cons "percent" (cl-xml-vocabularies/fn::decimal-format-percent df))
                     (cons "per-mille" (cl-xml-vocabularies/fn::decimal-format-per-mille df))
                     (cons "zero-digit" (cl-xml-vocabularies/fn::decimal-format-zero-digit df))
                     (cons "digit" (cl-xml-vocabularies/fn::decimal-format-digit df))
                     (cons "pattern-separator" (cl-xml-vocabularies/fn::decimal-format-pattern-separator df)))))
    (loop for (role . char) in roles
          for clash = (find char (cdr (member role roles :key #'car :test #'string=))
                            :key #'cdr :test #'eql)
          when clash
            do (xslt-compile-error
                "XTSE1300 — xsl:decimal-format uses ~s for both ~a and ~a" char role (car clash))
               (return))))

(defun check-decimal-format-conflicts ()
  "XTSE1290 across every declaration of one decimal format, once the walk
   has them all: for each attribute, the declarations defining it at the
   HIGHEST precedence that defines it must agree.
   spec:xslt-30#err-XTSE1290 (implements) “contains two conflicting values for the same attribute in different xsl:decimal-format declarations having the same import precedence, unless there is another definition of the same attribute with higher import precedence”"
  (when *decimal-format-decls*
    (maphash
     (lambda (key decls)
       (declare (ignore key))
       (let ((attrs (remove-duplicates (loop for d in decls append (mapcar #'car (cddr d)))
                                       :test #'string=)))
         (dolist (attr attrs)
           (let* ((defining (remove-if-not (lambda (d) (assoc attr (cddr d) :test #'string=)) decls))
                  (top (reduce #'max defining :key (lambda (d) (or (first d) 0))))
                  (at-top (remove-if-not (lambda (d) (eql (or (first d) 0) top)) defining))
                  ;; within ONE document: sibling imports share a precedence
                  ;; NUMBER here, not a precedence (CHECK-GLOBAL-DECLARATIONS)
                  (at-top (or (find-if #'cdr
                                       (loop for d in at-top
                                             for root = (nav:root (second d))
                                             collect (remove-if-not
                                                      (lambda (e) (eq (nav:root (second e)) root))
                                                      at-top)))
                              (list (first at-top))))
                  (values (remove-duplicates
                           (mapcar (lambda (d) (cdr (assoc attr (cddr d) :test #'string=))) at-top)
                           :test #'string=)))
             (when (cdr values)
               (let ((*compile-element* (second (first at-top))))
                 (xslt-compile-error
                  "XTSE1290 — xsl:decimal-format declarations at one import precedence give ~a the conflicting values ~{~s~^, ~}"
                  attr values)))))))
     *decimal-format-decls*)))

(defun merge-decimal-formats (state)
  "Replace each decimal format on STATE by the merge of every declaration
   of its name, once the walk has them all, then judge the merged values
   (XTSE1295, XTSE1300): a lone declaration may collide with a default
   another declaration of the same name overrides (format-number-053).
   spec:xslt-30#defining-decimal-format (implements) “the effective value of each attribute is taken from an xsl:decimal-format declaration that has that name, and that specifies an explicit value for the required attribute”"
  (when *decimal-format-decls*
    (maphash
     (lambda (key decls)
       (let ((df (cl-xml-vocabularies/fn::make-decimal-format))
             (attrs (remove-duplicates (loop for d in decls append (mapcar #'car (cddr d)))
                                       :test #'string=)))
         (dolist (attr attrs)
           (let* ((defining (remove-if-not (lambda (d) (assoc attr (cddr d) :test #'string=)) decls))
                  (best (reduce (lambda (a b) (if (> (or (first b) 0) (or (first a) 0)) b a))
                                defining))
                  (v (cdr (assoc attr (cddr best) :test #'string=))))
             ;; the property → slot map is fn's, shared with XQuery's
             ;; declaration since 2026-10-08
             (cl-xml-vocabularies/fn::set-decimal-format-property df attr v)))
         (let ((*compile-element* (second (first decls))))
           (%check-decimal-format-characters df))
         (setf (gethash key (compile-state-decimal-formats state)) df)))
     *decimal-format-decls*)))

(defun note-global-declaration (elem kind precedence)
  "Record the top-level xsl:variable / xsl:param ELEM (KIND :VARIABLE or
   :PARAM) at PRECEDENCE in *GLOBAL-DECLARATIONS*, in tree order."
  (let ((raw (attr-value elem nil "name")))
    (when (and raw *global-declarations*)
      (push (list (resolve-variable-name raw elem) kind
                  (and (member (attr-value elem nil "static") '("yes" "true" "1") :test #'equal) t)
                  precedence elem)
            (cdr *global-declarations*)))))

(defun %static-declarations-consistent-p (earlier later)
  "XSLT 3.0 §9.6's consistency of two static declarations (entries of
   *GLOBAL-DECLARATIONS*): both xsl:variable or both xsl:param, and, if
   initialised — a variable, or a param no value is supplied for — values
   identical. Identical select TEXT is identical; otherwise the two are
   compared by deep-equal, and a comparison the static context cannot
   evaluate (a reference to another static variable, a function item)
   is NOT taken as an inconsistency: the check stands back rather than
   refuse on a guess.
   spec:xslt-30#static-params (implements) “two declarations are consistent if (a) they are either both xsl:variable elements, or both xsl:param elements”"
  (destructuring-bind (name kind static precedence elem) later
    (declare (ignore static precedence))
    (and (eq kind (second earlier))
         (or (and (eq kind :param)
                  (assoc (if (symbolp name) (symbol-name name) name)
                         *static-parameter-overrides* :test #'equal))
             (let ((a (attr-value (fifth earlier) nil "select"))
                   (b (attr-value elem nil "select")))
               (or (equal a b)
                   (null a) (null b)
                   (handler-case
                       (not (eq (cl-xml-vocabularies/eval:evaluate-xpath
                                 (format nil "deep-equal((~a), (~a))" a b))
                                :false))
                     ;; not statically evaluable here: no verdict
                     (cl-xml-vocabularies/eval:xpath-evaluation-error () t))))))))

(defun check-global-declarations ()
  "XTSE0630 and XTSE3450 over *GLOBAL-DECLARATIONS*, once the walk has
   every module's.
   spec:xslt-30#err-XTSE0630 (implements) “if a package contains more than one non-hidden binding of a global variable with the same name and same import precedence, unless it also contains another binding with the same name and higher import precedence”
   spec:xslt-30#err-XTSE3450 (implements) “if a variable declared with static=\"yes\" is inconsistent with another static variable of the same name that is declared earlier in stylesheet tree order and that has lower import precedence”"
  (when *global-declarations*
    (let ((in-order (reverse (cdr *global-declarations*))))
      ;; XTSE0630: non-static bindings, at each name's HIGHEST precedence
      (let ((by-name (make-hash-table :test 'equal)))
        (dolist (d in-order)
          (unless (third d) (push d (gethash (first d) by-name))))
        (maphash (lambda (name decls)
                   (let* ((top (reduce #'max decls :key (lambda (d) (or (fourth d) 0))))
                          ;; ACROSS documents: a tie in the precedence NUMBER is
                          ;; a tie in import precedence, since sibling
                          ;; xsl:imports each take their own
                          ;; (%ALLOCATE-IMPORT-PRECEDENCE). The check was held
                          ;; to one document while siblings shared a number
                          ;; (variable-1904, include-0501 were refused on the
                          ;; first cut), and so never saw the two bindings a
                          ;; module included twice by two paths — a diamond
                          ;; — makes at one precedence (XSLT 4.0 corpus
                          ;; include-0904a, -0905a at a 3.0 processor; at 4.0
                          ;; the second xsl:include is ignored).
                          (at-top (remove-if-not (lambda (d) (eql (or (fourth d) 0) top)) decls)))
                     (when (cdr at-top)
                       (let ((*compile-element* (fifth (first at-top))))
                         (xslt-compile-error
                          "XTSE0630 — more than one binding of the global variable $~a at ~
                           the same import precedence, and none at a higher precedence"
                          name)))))
                 by-name))
      ;; XTSE3450: a static declaration against every EARLIER static one of
      ;; the same name and lower precedence
      (loop for (later . rest) on (reverse in-order)
            when (third later)
              do (dolist (earlier rest)
                   (when (and (third earlier)
                              (equal (first earlier) (first later))
                              (< (or (fourth earlier) 0) (or (fourth later) 0))
                              (not (%static-declarations-consistent-p earlier later)))
                     (let ((*compile-element* (fifth later)))
                       (xslt-compile-error
                        "XTSE3450 — the static variable $~a is inconsistent with an earlier ~
                         declaration of lower import precedence (XSLT 3.0 §9.6)"
                        (first later)))
                     (return)))))))

(defvar *iterate-param-names* :outside
  "While the body of an xsl:iterate compiles: the resolved names of its
   xsl:param children, which XTSE3130 checks an xsl:next-iteration's
   with-params against. :OUTSIDE when no xsl:iterate lexically encloses
   the instruction being compiled — which is XTSE0010 for xsl:break and
   xsl:next-iteration (§7.2: \"allowed only as descendants of an
   xsl:iterate instruction\"; a named template called from the body does
   not count, iterate-006). Bound by COMPILE-XSL-ITERATE around the
   body only, not around xsl:on-completion.")

(defun iterate-instruction-p (c)
  "Whether C counts as an instruction for §7.2's tail-position rule:
   an element other than xsl:fallback, or non-whitespace text. Strings
   are what STYLESHEET-BODY-CHILDREN hands over for text."
  (cond ((stringp c) (not (whitespace-only-p c)))
        ((eq (nav:node-type c) :text) (not (whitespace-only-p (nav:string-value c))))
        ((eq (nav:node-type c) :element) (not (xsl-element-p c "fallback")))
        (t nil)))

(defun iterate-tail-bodies (elem)
  "The sequence constructors inside ELEM through which §7.2's tail
   position passes, as (children . inherits-p) pairs: xsl:if's body,
   each xsl:when / xsl:otherwise of an xsl:choose, an xsl:try's body and
   each of its xsl:catch bodies — all inheriting ELEM's own tail
   position; any other construct's children with INHERITS-P NIL, since
   a literal result element (iterate-010) or xsl:for-each (iterate-011)
   puts everything inside it out of tail position. A nested xsl:iterate
   is its own body: nothing."
  (flet ((element-p (b) (and (not (stringp b)) (eq (nav:node-type b) :element)))
         (branches (elem names)
           (loop for b in (nav:child-nodes elem)
                 when (and (not (stringp b)) (eq (nav:node-type b) :element)
                           (some (lambda (n) (xsl-element-p b n)) names))
                   collect (cons (nav:child-nodes b) t))))
    (cond
      ((xsl-element-p elem "iterate") '())
      ((xsl-element-p elem "if") (list (cons (nav:child-nodes elem) t)))
      ((xsl-element-p elem "choose") (branches elem '("when" "otherwise")))
      ;; spec:xslt-40#iterate “The xsl:iterate Instruction”'s tail position passes through "an xsl:when or
      ;; xsl:otherwise branch of an xsl:choose or xsl:switch instruction"
      ((and (xsl-element-p elem "switch") (xslt-40-compile-p))
       (branches elem '("when" "otherwise")))
      ((xsl-element-p elem "try")
       (cons (cons (remove-if (lambda (b) (and (element-p b) (xsl-element-p b "catch")))
                              (nav:child-nodes elem))
                   t)
             (branches elem '("catch"))))
      (t (list (cons (nav:child-nodes elem) nil))))))

(defun check-iterate-tail-positions (children tail-p)
  "XTSE3120 over CHILDREN, a sequence constructor that is (TAIL-P) or
   is not in a tail position of the enclosing xsl:iterate body. §7.2:
   \"It is a static error if an xsl:break or xsl:next-iteration element
   appears other than in a tail position within the sequence
   constructor forming the body of an xsl:iterate instruction\", where
   \"An instruction J is in a tail position within a sequence
   constructor SC if\": J is the last instruction in SC (ignoring
   xsl:fallback); or J is in a tail position of the body of an xsl:if,
   an xsl:when / xsl:otherwise of an xsl:choose, an xsl:try, or an
   xsl:catch, that is itself in a tail position within SC —
   ITERATE-TAIL-BODIES says which bodies those are. iterate-009/010/011."
  (loop for (c . rest) on (remove-if-not #'iterate-instruction-p children)
        for last-p = (null rest)
        when (and (not (stringp c)) (eq (nav:node-type c) :element))
          do (if (or (xsl-element-p c "break") (xsl-element-p c "next-iteration"))
                 (unless (and tail-p last-p)
                   (xslt-compile-error
                     "XTSE3120 — xsl:~a is not in a tail position of the xsl:iterate body"
                     (nav:local-name c)))
                 (loop for (body . inherits-p) in (iterate-tail-bodies c)
                       do (check-iterate-tail-positions body (and inherits-p tail-p last-p))))))

(defun check-iterate-params (param-elems)
  "xsl:iterate's xsl:param rules, on the source elements. XTSE0580 —
   \"It is a static error if the values of the name attribute of two
   sibling xsl:param elements represent the same expanded QName\"
   (iterate-012). XTSE3520 — \"It is a static error if a parameter to
   xsl:iterate is implicitly mandatory\": no select, no content, and an
   as= whose occurrence indicator does not admit the empty sequence the
   absent default would supply (iterate-902). Returns the resolved
   names, in order."
  (let ((names '()))
    (dolist (p param-elems (nreverse names))
      (let ((name (resolve-variable-name (required-attribute p "name" "xsl:param") p))
            (as (attr-value p nil "as")))
        (when (member name names :test #'equal)
          (xslt-compile-error
            "XTSE0580 — xsl:iterate declares xsl:param ~a twice"
            (cl-xml-vocabularies/eqname:name-string name)))
        (when (and as
                   (null (attr-value p nil "select"))
                   (notany (lambda (c) (and (eq (nav:node-type c) :element)))
                           (nav:child-nodes p))
                   (whitespace-only-p (nav:string-value p))
                   ;; The occurrence-indicator test is AS-ADMITS-EMPTY-
                   ;; SEQUENCE-P (ir.lisp), shared with the XTDE0700 door
                   ;; in BIND-TEMPLATE-PARAMS! so the two readings of
                   ;; "implicitly mandatory" cannot drift apart.
                   (not (as-admits-empty-sequence-p as)))
          (xslt-compile-error
            "XTSE3520 — xsl:iterate parameter ~a is implicitly mandatory: no default, ~
             and as=~s does not admit the empty sequence"
            (cl-xml-vocabularies/eqname:name-string name) as))
        (push name names)))))

(defun compile-xsl-iterate (elem)
  "Compile <xsl:iterate select='...'> into
     (:iterate select-ir params on-completion body).

   PARAMS is the list of compiled xsl:param decls (same shape as a
   template's params). ON-COMPLETION is the sequence-constructor IR
   inside the (optional) <xsl:on-completion> child, or NIL.
   BODY is the sequence constructor of the per-iteration body.

   §7.2's content model — xsl:param*, xsl:on-completion?, then the
   body — is honoured by walking the children once and bucketing; its
   static errors are checked here, each on the source elements:
   XTSE0010 for a misplaced xsl:param or xsl:on-completion (iterate-
   901, -023), XTSE3125 for an xsl:on-completion with both select and
   content (iterate-031), CHECK-ITERATE-PARAMS for XTSE0580 / XTSE3520,
   CHECK-ITERATE-TAIL-POSITIONS for XTSE3120, and *ITERATE-PARAM-NAMES*
   bound around the body for what xsl:break / xsl:next-iteration check
   themselves (XTSE0010 outside any iterate, XTSE3130)."
  (let* ((select-s (required-attribute elem "select" "xsl:iterate"))
         (children (stylesheet-body-children elem))
         (param-elems (remove-if-not (lambda (c) (and (not (stringp c)) (xsl-element-p c "param"))) children))
         (param-names (check-iterate-params param-elems))
         (params nil)
         (on-completion nil)
         (body nil)
         (phase :params))
    (let ((*iterate-param-names* param-names))
      (dolist (child children)
        (case (if (stringp child) :text (nav:node-type child))
          (:element
           (cond
             ((xsl-element-p child "param")
              (unless (eq phase :params)
                ;; spec:xslt-30#err-XTSE0010 (implements) “if the content of the element does not correspond to the content that is allowed for the element”
                (xslt-compile-error
                  "XTSE0010 — xsl:iterate: xsl:param must precede xsl:on-completion and the body"))
              (push (compile-template-param child) params))
             ((xsl-element-p child "on-completion")
              (unless (or (eq phase :params) (eq phase :after-params))
                (xslt-compile-error
                  "XTSE0010 — xsl:iterate: xsl:on-completion must follow the xsl:params and precede the body, once"))
              (element-let* (child)   ; its own static context (WITH-ELEMENT-STATIC-CONTEXT)
                    ((select-oc (attr-value child nil "select")))
                (when (and select-oc
                           (or (some (lambda (c) (eq (nav:node-type c) :element)) (nav:child-nodes child))
                               (not (whitespace-only-p (nav:string-value child)))))
                  (xslt-compile-error
                    "XTSE3125 — xsl:on-completion has both a select attribute and content"))
                ;; Compiled OUTSIDE the *ITERATE-PARAM-NAMES* binding's
                ;; meaning for the body: xsl:on-completion is not the
                ;; body, so a break inside it has no tail position.
                (setf on-completion
                      (let ((*iterate-param-names* :outside))
                        (cond
                          (select-oc (list (list :xsl-sequence
                                                 (compile-xpath select-oc))))
                          (t (compile-sequence-constructor child))))))
              (setf phase :body))
             (t
              (setf phase :body)
              (push (compile-body-element child) body))))
          (:text
           ;; §4.3 stripping already applied by STYLESHEET-BODY-CHILDREN;
           ;; the TVT judgment is COMPILE-TEXT-OP's (si-iterate-005:
           ;; `{position()}' under expand-text="yes", 2026-10-05)
           (setf phase :body)
           (push (compile-text-op (if (stringp child) child (nav:string-value child))
                                  (effective-expand-text-p elem))
                 body)))))
    ;; After the walk, so a misplaced xsl:on-completion is reported as
    ;; the content-model error it is (XTSE0010, iterate-023) rather than
    ;; as the tail-position error it also causes for the instruction
    ;; before it.
    (check-iterate-tail-positions
      (remove-if (lambda (c) (and (not (stringp c)) (eq (nav:node-type c) :element)
                                  (or (xsl-element-p c "param") (xsl-element-p c "on-completion"))))
                 children)
      t)
    (list :iterate
          (compile-xpath select-s)
          (nreverse params)
          on-completion
          (nreverse body))))

(defun compile-xsl-break (elem)
  "Compile <xsl:break select='...?'>body</xsl:break> into
     (:break source)
   where SOURCE is (:xpath ir) for the @select form or (:body
   sequence-constructor) for the body form. The runtime raises a
   non-local condition that the enclosing exec-iterate catches.
   XTSE0010 outside any xsl:iterate (*ITERATE-PARAM-NAMES*); XTSE3125
   — \"It is a static error if the select attribute of xsl:break or
   xsl:on-completion is present and the instruction has children\"
   (iterate-029): CONTENT, not just a compiled body, since whitespace
   stripping can leave a body empty where the source had children."
  (when (eq *iterate-param-names* :outside)
    (xslt-compile-error
      "XTSE0010 — xsl:break is allowed only as a descendant of an xsl:iterate instruction"))
  (let ((select-s (attr-value elem nil "select"))
        (body (compile-sequence-constructor elem)))
    (cond
      ((and select-s
            (or body
                (some (lambda (c) (eq (nav:node-type c) :element)) (nav:child-nodes elem))
                (not (whitespace-only-p (nav:string-value elem)))))
       (xslt-compile-error
         "XTSE3125 — xsl:break cannot have both select and content"))
      (select-s (list :break (list :xpath (compile-xpath select-s))))
      (t (list :break (cons :body body))))))

(defun compile-xsl-next-iteration (elem)
  "Compile <xsl:next-iteration> with xsl:with-param children into
     (:next-iteration with-params).
   The runtime raises a condition carrying these param values; the
   enclosing exec-iterate catches and starts the next loop iteration.
   XTSE0010 outside any xsl:iterate; XTSE3130 — \"It is a static error
   if the name attribute of an xsl:with-param child of an
   xsl:next-iteration element does not match the name attribute of an
   xsl:param child of the innermost containing xsl:iterate instruction\"
   (iterate-022) — against *ITERATE-PARAM-NAMES*."
  (when (eq *iterate-param-names* :outside)
    (xslt-compile-error
      "XTSE0010 — xsl:next-iteration is allowed only as a descendant of an xsl:iterate instruction"))
  (let ((with-params (compile-with-params elem)))
    (dolist (wp with-params)
      (unless (member (first wp) *iterate-param-names* :test #'equal)
        (xslt-compile-error
          "XTSE3130 — xsl:next-iteration supplies ~a, which is not an xsl:param of the innermost xsl:iterate"
          (cl-xml-vocabularies/eqname:name-string (first wp)))))
    (list :next-iteration with-params)))

(defun %catch-body-40-variable-symbols (body)
  "The names (CATCH-VARIABLE-NAMES' symbols) of XSLT 4.0's three xsl:catch
   variables the compiled catch BODY refers to: a `$p:local' reference whose
   stamp binds P to the standard error namespace (%PREFIXED-VARIABLE-REFERENCES),
   or a `$Q{uri}local' reference by its symbol."
  (let* ((new (set-difference (catch-variable-locals t) (catch-variable-locals nil)
                              :test #'string=))
         (prefixed (loop for (nil prefix local bindings) in (%prefixed-variable-references body)
                         when (and (member local new :test #'string=)
                                   (equal (cdr (assoc prefix bindings :test #'string=))
                                          cl-xml-vocabularies/fn:+xqt-errors-uri+))
                           collect local)))
    (loop for local in new
          for sym = (xeval:name-symbol
                     (format nil "Q{~a}~a" cl-xml-vocabularies/fn:+xqt-errors-uri+ local))
          when (or (member local prefixed :test #'string=) (%tree-contains-p body sym))
            collect sym)))

(defun %xslt-processor-admits-40-catch-variables-p (body)
  "Does the XSLT processor's level declare XSLT 4.0's three xsl:catch variables
   in a clause whose own effective version does not (XSLT-40-COMPILE-P false)?
   It does at *XSLT-PROCESSOR-VERSION* :4.0, whatever the stylesheet's version,
   as %XSLT-PROCESSOR-ADMITS-40-FUNCTION-P admits the F&O 4.0 functions:
   spec:xslt-40#backwards-3.0 “XSLT 3.0 Compatibility Mode” “In this specification, no differences are defined for XSLT 3.0 behavior. An XSLT 4.0 processor will therefore produce the same results whether the effective version of an element is set to 3.0 or 4.0.”
   (decision of 2026-12-07(a), internal record of 2026-12-07; until then the stylesheet's version decided,
   and a version=\"3.0\" catch at the 4.0 level answered XPST0008). Each of
   the three BODY uses is reported through the same hook as a function
   (XEVAL::*XSLT-40-FUNCTION-USE-HOOK*): XSLT-40-CATCH-VARIABLE-PORTABILITY-
   WARNING, once per variable per compiled stylesheet. Under :3.0 they stay
   undeclared (XPST0008).

   The report is keyed on the clause's EFFECTIVE VERSION, below 4.0, and not
   on the door: under reading D (switch 1 :PROCESSOR-LEVEL-EXCEPT-VERSION-KEYED,
   the default since decision of 2026-12-11) the door is open for a version 3.0 clause,
   and the warning went with it, though such a stylesheet still does not run on
   an XSLT 3.0 processor. Decision of 2026-12-07(a) holds under D as under T (internal record of 2026-12-11
   round 2): COMPILE-XSL-TRY asks this first, the door second. A warning only;
   what is declared does not change."
  (and (eq xeval::*xslt-processor-version* :4.0)
       (progn (when (and xeval::*xslt-40-function-use-hook*
                         (let ((v (parse-version-decimal *compile-effective-version*)))
                           (not (and v (>= v 4)))))
                (dolist (sym (%catch-body-40-variable-symbols body))
                  (funcall xeval::*xslt-40-function-use-hook* sym)))
              t)))

(defun compile-xsl-try (elem)
  "Compile an `<xsl:try>` (XSLT 3.0 §8.3 @xsl-try, Try/Catch) into
     (:try body catches rollback-output-p)
   where BODY is the list of IR instructions appearing BEFORE the
   first xsl:catch child, and CATCHES is a list of compiled clauses
   `(:catch error-patterns body-ir)`, with a fourth operand :xslt-40
   where XSLT 4.0's three catch variables are declared there
   (CATCH-VARIABLE-LOCALS; internal record of 2026-12-07, decision of 2026-12-07): where XSLT-40-COMPILE-P
   holds, or else at the 4.0 processor level whatever the stylesheet's
   version (%XSLT-PROCESSOR-ADMITS-40-CATCH-VARIABLES-P; internal record of 2026-12-07, decision
   1643(a)).

   Both xsl:try and xsl:catch support either an inline @select
   (body-as-expression) form or a body-of-children form (XSLT 3.0 §8.3 @two-body-forms, Try/Catch; the
   two are mutually exclusive per element). @select compiles to a
   single :xsl-sequence body op — same IR as <xsl:sequence
   select=...>. (Until 2026-08-06 both @selects were silently
   DROPPED — try emitted nothing on success, catch emitted nothing
   on catch; found by the gap-24 law probes.)"
  (let* ((select-s (attr-value elem nil "select"))
         ;; the try's own select and sequence constructor are compiled
         ;; with the static argument check silent: their dynamic errors
         ;; are the catch clauses' to answer (internal record of 2026-11-05 S4) — the text
         ;; leaves the choice to the processor (spec:xslt-30#try-catch
         ;; “Try/Catch”: `The existence of an xsl:try instruction does not affect the
         ;; obligation of the processor to signal certain errors as
         ;; static errors, or its right to choose whether to signal some
         ;; errors (such as type errors) statically or dynamically'), and
         ;; this reading refuses nothing the program handles
         (body (when select-s
                 (let ((xeval:*static-argument-check-suppressed* t))
                   (list (list :xsl-sequence (compile-xpath select-s))))))
         (catches nil)
         ;; REC default is YES (rollback ON) when the attribute is
         ;; ABSENT — try-catch-rollback-2026-08's latent fact 2: this
         ;; used to be `(equal ... "yes")`, which meant rollback for
         ;; every explicit @rollback-output="yes" but NOT for the
         ;; default case (nearly every stylesheet), inverting the
         ;; REC's actual default the moment rollback existed to honour.
         (rollback-p (not (equal (attr-value elem nil "rollback-output") "no")))
         (in-body (null select-s)))
    (dolist (child (stylesheet-body-children elem))
      (cond
        ((stringp child)
         ;; text, already §4.3-stripped by STYLESHEET-BODY-CHILDREN; the
         ;; TVT judgment is COMPILE-TEXT-OP's, as every body compiler's
         (when in-body
           (let ((xeval:*static-argument-check-suppressed* t))
             (push (compile-text-op child (effective-expand-text-p elem)) body))))
        ((not (eq (nav:node-type child) :element))
         nil)
        ((xsl-element-p child "catch")
         (setf in-body nil)
         (element-let* (child)   ; its own static context (WITH-ELEMENT-STATIC-CONTEXT)
               ((errors-s (attr-value child nil "errors"))
                (catch-select (attr-value child nil "select"))
                (catch-body
                  (if catch-select
                      (list (list :xsl-sequence
                                  (compile-xpath catch-select)))
                      (compile-sequence-constructor child))))
           ;; :xslt-40 when XSLT 4.0's catch variables are declared here
           ;; (CATCH-VARIABLE-LOCALS): where the clause's version passes the
           ;; door, XSLT-40-COMPILE-P, or else the processor's 4.0 level admits
           ;; them, a lower-version use warned (decision of 2026-12-07(a), internal record of 2026-12-07) —
           ;; asked once for the static check and the binding both (internal record of 2026-12-07).
           ;; The level first, so a lower-version clause is warned under reading D
           ;; too, where the door is open for it (internal record of 2026-12-11 round 2)
           (push (list* :catch
                        (parse-xsl-try-error-patterns errors-s child)
                        catch-body
                        (and (or (%xslt-processor-admits-40-catch-variables-p catch-body)
                                 (xslt-40-compile-p))
                             (list :xslt-40)))
                 catches)))
        (t
         (when in-body
           (let ((xeval:*static-argument-check-suppressed* t))
             (cond
               ((equal (nav:namespace-uri child) +xsl-namespace+)
                (push (compile-body-element child) body))
               (t (push (compile-body-element child) body))))))))
    (list :try (nreverse body) (nreverse catches) rollback-p)))

(defun parse-xsl-try-error-patterns (s &optional elem)
  "Parse the @errors attribute on xsl:catch ELEM. Default (NIL or absent)
   matches anything (the spec specifies '*' as the default token).
   Returns a list of patterns, each :wildcard or a
   `(:qname-pattern NS LOCAL)` form — NS is `(:uri U)` or :ANY, LOCAL a
   string or :ANY, the shape the XQuery catch clause already uses.
   Prefixes are RESOLVED here, against ELEM's in-scope namespaces (XSLT
   3.0 §8.3 Try/Catch: errors= is a list of NameTests, matched by expanded name).
   The list is split on XML white space only (SPLIT-WHITESPACE), so a
   no-break space is part of a token, and a token that is not a NameTest is
   XTSE0020 (PARSE-ERROR-PATTERN-TOKEN)."
  (cond
    ((or (null s) (zerop (length s)))
     (list :wildcard))
    (t (let ((bindings (and elem (element-in-scope-namespaces elem))))
         (loop for tok in (split-whitespace s)
               collect (parse-error-pattern-token tok bindings))))))

(defun parse-error-pattern-token (tok bindings)
  "Parse one space-separated token from xsl:catch/@errors into a
   RESOLVED pattern: '*' (any); 'Q{U}L' and 'Q{U}*'; '*:L' (any
   namespace); 'P:*' and 'P:L', P resolved against BINDINGS (XTSE0280
   when unbound); 'L' in NO namespace (an error code gets no default
   namespace — try-036). Until 2026-09-25 the prefix was kept and
   compared as TEXT against the raised code's prefix, a recorded
   approximation: `errors=\"e:FOAR0001\"' with e bound to the errors
   namespace caught nothing, and the Rust tier (step 40), which has
   only the expanded name, could not have printed it at all.

   A token that is not a NameTest is XTSE0020 (internal record of 2026-12-12). XSLT 3.0 §8.3:
   `The value is a whitespace-separated list of NameTests'; §3.4: `[ERR
   XTSE0020] It is a static error if an attribute ... contains a value that
   is not one of the permitted values for that attribute'. XPath 3.1's
   NameTest ::= EQName | Wildcard, judged by the predicates xsl:accept and
   xsl:expose already use for theirs (NAMES-EQNAME-TOKEN-P,
   NAMES-WILDCARD-TOKEN-P). Until then any token was accepted: one with no
   colon (a no-break space, `1abc') as a no-namespace name that matched no
   code, `*:*' as a wildcard, and `a:b:c' and `:x' were XTSE0280."
  (unless (or (names-wildcard-token-p tok) (names-eqname-token-p tok))
    (xslt-compile-error "XTSE0020 — xsl:catch errors= token ~s is not a NameTest" tok))
  (flet ((local-or-any (l) (if (equal l "*") :any l)))
    (cond
      ((equal tok "*") :wildcard)
      ((and (> (length tok) 2) (string= "Q{" tok :end2 2) (position #\} tok))
       (let ((close (position #\} tok)))
         (list :qname-pattern (list :uri (subseq tok 2 close))
               (local-or-any (subseq tok (1+ close))))))
      (t (let ((colon (position #\: tok)))
           (cond
             ((null colon) (list :qname-pattern (list :uri "") tok))
             (t (let ((prefix (subseq tok 0 colon))
                      (local (local-or-any (subseq tok (1+ colon)))))
                  (if (equal prefix "*")
                      (list :qname-pattern :any local)
                      (list :qname-pattern
                            (list :uri (or (cdr (assoc prefix bindings :test #'string=))
                                           (xslt-compile-error
                                            "XTSE0280 — xsl:catch errors= prefix ~s is not bound"
                                            prefix)))
                            local))))))))))

(defun %mode-declared-attributes (elem)
  "The attributes the xsl:mode ELEM gives EXPLICITLY, each parsed, as the
   plist %DECLARE-MODE-POLICY folds (visibility aside: PROCESS-MODE judges
   it). copy-namespaces is XSLT 4.0's (spec:xslt-40#declaring-modes “Declaring Modes”),
   read only under XSLT-40-COMPILE-P. Split out of PROCESS-MODE when that
   attribute took it into the complexity ratchet's band (2026-10-12)."
  (flet ((given (local) (attr-value elem nil local)))
    (let ((on-no-match-s (given "on-no-match"))
          (on-multi-s    (given "on-multiple-match"))
          (warn-no-s     (given "warning-on-no-match"))
          (warn-multi-s  (given "warning-on-multiple-match"))
          (typed-s       (given "typed"))
          (accumulators-s (given "use-accumulators"))
          (streamable-s  (given "streamable"))
          (copy-ns-s     (and (xslt-40-compile-p) (given "copy-namespaces")))
          ;; spec:xslt-40#mode-result-type “Declaring the Result Type of a Mode”
          (as-s          (and (xslt-40-compile-p) (given "as"))))
      (append
        (and on-no-match-s (list :on-no-match (%parse-on-no-match on-no-match-s)))
        (and on-multi-s (list :on-multiple-match (%parse-on-multiple-match on-multi-s)))
        (and warn-no-s (list :warning-on-no-match (%xsl-mode-yes-p warn-no-s)))
        (and warn-multi-s (list :warning-on-multiple-match (%xsl-mode-yes-p warn-multi-s)))
        (and typed-s (list :typed (%parse-mode-typed typed-s)))
        (and accumulators-s
             (list :use-accumulators (%mode-use-accumulators accumulators-s elem)))
        (and streamable-s (list :streamable (xsl-boolean-attr streamable-s nil)))
        (and copy-ns-s (list :copy-namespaces (xsl-boolean-attr copy-ns-s t)))
        (and as-s (list :as (canonical-as-type as-s elem)))))))

(defun %mode-declaration-key (elem)
  "The xsl:mode ELEM's name and dispatch key: (values NAME MODE-KEY), NAME
   the resolved name (NIL for the unnamed mode) and MODE-KEY :DEFAULT or
   MODE-NAME-KEY's. Moved out of PROCESS-MODE (2026-10-13, P4) for
   PROCESS-ENCLOSING-MODE, which needs the same identity."
  (let* ((name-s (attr-value elem nil "name"))
         ;; TRIMMED before interning. xsl:mode/@name is an EQName (or
         ;; #all/#default/#unnamed), and every EQName-typed attribute
         ;; in the XSLT schema is whitespace-normalised the way
         ;; PARSE-ON-NO-MATCH's own comment already documents for
         ;; on-no-match — this function just never applied the same
         ;; rule to the one attribute dispatch actually matches on.
         ;; mode-1429/1441/1443 declare `xsl:mode name=" s "` and are
         ;; entered via `<initial-mode name="s"/>` — untrimmed, " s "
         ;; interned as a DIFFERENT keyword than "s", so the
         ;; invocation found no such mode, matched no template rule
         ;; at all, and the message asserting "no such warning fired"
         ;; never ran because nothing ran.
         (name-s (and name-s (string-trim '(#\Space #\Tab #\Newline #\Return) name-s)))
         ;; RESOLVED, like COMPILE-TEMPLATE's own @mode/@name handling
         ;; — see that function's comment. A mode name is an EQName
         ;; and can carry a prefix; both sites have to agree on the
         ;; same expanded identity or a prefixed mode's declaration
         ;; and its uses silently never meet.
         (name-s (and name-s (plusp (length name-s))
                      (resolve-component-name name-s elem))))
    (values name-s
            (cond ((or (null name-s) (equal name-s "")) :default)
                  (t (mode-name-key name-s))))))

(defun process-mode (elem state precedence)
  "Compile a top-level xsl:mode (XSLT 3.0 §6.6.1 @top-level-xsl-mode) into MODE-KEY's
   xslt-mode-policy on STATE (:default for an unnamed xsl:mode).
   Several declarations of one mode are ONE definition —
   %DECLARE-MODE-POLICY carries the §6.6.1 @the-sentence sentence and folds this
   declaration's explicit attributes in at PRECEDENCE, the declaring
   module's import precedence. The name and key are
   %MODE-DECLARATION-KEY's.

   Two XTSE0020 refusals live here because they need the mode's NAME:
   §6.6.1's @syntax-box syntax box types `visibility? = \"public\" | \"private\" |
   \"final\"` (no abstract, no hidden — mode-1509), and §3.5.3 says
   \"Because the unnamed mode always has private visibility, it cannot
   be overridden in another package\", so public or final on an unnamed
   xsl:mode is a value outside what the attribute admits (mode-1507/
   1508)."
  (multiple-value-bind (name-s mode-key) (%mode-declaration-key elem)
    (let ((visibility-s (xsl-trim (attr-value elem nil "visibility"))))
      (when (and visibility-s
                 (not (member visibility-s '("public" "private" "final")
                              :test #'equal)))
        (xslt-compile-error
          "XTSE0020 — xsl:mode/@visibility must be public, private or ~
           final; got ~s" visibility-s))
      (when (and (eq mode-key :default)
                 (member visibility-s '("public" "final") :test #'equal))
        (xslt-compile-error
          "XTSE0020 — the unnamed mode always has private visibility; ~
           visibility=~s is not permitted on an unnamed xsl:mode"
          visibility-s))
      ;; §3.5.2: a template RULE is a component of its MODE, and the
      ;; mode's visibility is what decides whether the rule crosses a
      ;; package boundary. Filing it under the mode is what lets the
      ;; template merge ask the right question.
      (record-visibility state "mode" (or name-s "#default") elem)
      (%declare-mode-policy
        state mode-key precedence
        (append (%mode-declared-attributes elem)
                (and visibility-s (list :visibility visibility-s)))))))

(defun enclosing-mode-templates (elem)
  "The xsl:template children of ELEM when it is an xsl:mode whose
   effective version is 4.0 or later (XSLT-40-COMPILE-P, asked with the
   innermost [xsl:]version in its module), else NIL. spec:xslt-40#enclosing-modes “Enclosing Modes”
   Enclosing Modes: \"[Definition: A mode declared by an xsl:mode
   declaration that has one or more contained xsl:template declarations
   is referred to as an enclosing mode.]\" 2026-10-13 (P4)."
  (and (xsl-element-p elem "mode")
       (xslt-40-compile-p (or (loop for e in (module-element-chain elem)
                                    thereis (element-declared-version e))
                              3))
       (remove-if-not (lambda (c) (and (eq (nav:node-type c) :element)
                                       (xsl-element-p c "template")))
                      (nav:child-nodes elem))))

(defun process-enclosing-mode (elem state base-uri precedence)
  "The xsl:mode ELEM's part in spec:xslt-40#enclosing-modes “Enclosing Modes”, after
   PROCESS-MODE: the declaration is ledgered (*ENCLOSING-MODE-LEDGER*), and
   when ELEM encloses template rules (ENCLOSING-MODE-TEMPLATES) its static
   rules are checked and each child xsl:template is filed as a top-level
   one (PROCESS-TOP-LEVEL-DECL). Its mode is the enclosing mode because
   EFFECTIVE-DEFAULT-MODE reads an enclosing xsl:mode as declaring its own
   name as the default mode — the draft: \"This means that
   xsl:apply-templates instructions within the template rules of the
   enclosing mode default to using the enclosing mode.\" The rules, verbatim:
   \"[ERR XTSE4005] It is a static error if an xsl:mode declaration with one
   or more xsl:template children has no name attribute.\" \"[ERR XTSE4010]
   It is a static error if an xsl:mode declaration has a child xsl:template
   element with a name attribute, with a mode attribute, or with no match
   attribute.\" \"[ERR XTSE4015] It is a static error if an xsl:mode
   declaration having one or more child xsl:template elements has a
   default-mode attribute whose value differs from its name attribute, or
   if any of those child xsl:template elements has a default-mode attribute
   that differs from the name attribute of the xsl:mode declaration.\"
   (XTSE4020 and XTSE4025 need the whole package: CHECK-ENCLOSING-MODES.)
   2026-10-13 (P4)."
  (multiple-value-bind (name key) (%mode-declaration-key elem)
    (when *enclosing-mode-ledger*
      (push (cons key precedence) (first *enclosing-mode-ledger*)))
    (let ((templates (enclosing-mode-templates elem)))
      (when templates
        (unless name
          (xslt-compile-error "XTSE4005 — an xsl:mode with xsl:template children must have a name"))
        (flet ((differs-p (e)
                 (let ((dm (xsl-trim (attr-value e nil "default-mode"))))
                   (and dm (not (eq (mode-token-key dm e) key))))))
          (when (differs-p elem)
            (xslt-compile-error "XTSE4015 — an enclosing xsl:mode's default-mode differs from its name"))
          (dolist (tm templates)
            (when (or (attr-value tm nil "name") (attr-value tm nil "mode")
                      (null (attr-value tm nil "match")))
              (xslt-compile-error
               "XTSE4010 — an xsl:template inside xsl:mode must have a match and neither a name nor a mode"))
            (when (differs-p tm)
              (xslt-compile-error
               "XTSE4015 — an xsl:template inside xsl:mode has a default-mode other than the mode's name"))))
        (when *enclosing-mode-ledger*
          (push (cons key precedence) (second *enclosing-mode-ledger*)))
        (dolist (tm templates)
          (process-top-level-decl tm state base-uri precedence))))))

(defun check-enclosing-modes ()
  "spec:xslt-40#enclosing-modes “Enclosing Modes”, the two rules over the whole package,
   from *ENCLOSING-MODE-LEDGER*: \"[ERR XTSE4020] It is a static error if a
   package contains both (a) an xsl:mode declaration having one or more
   child xsl:template elements, and (b) an xsl:template declaration that
   is not one of those children but that references that xsl:mode
   declaration in its mode attribute.\" and \"[ERR XTSE4025] It is a static
   error if a package contains (a) an xsl:mode declaration having one or
   more child xsl:template elements, and (b) a second xsl:mode declaration
   having the same name and the same import precedence.\" 2026-10-13 (P4)."
  (when *enclosing-mode-ledger*
    (destructuring-bind (declared enclosing references) *enclosing-mode-ledger*
      (loop for (key . precedence) in enclosing
            when (> (count-if (lambda (d) (and (eq (car d) key) (eql (cdr d) precedence)))
                              declared)
                    1)
              do (xslt-compile-error
                  "XTSE4025 — an enclosing mode is declared twice at one import precedence"))
      (loop for (key . elem) in references
            when (assoc key enclosing)
              do (let ((*compile-element* elem))
                   (xslt-compile-error
                    "XTSE4020 — an xsl:template outside an enclosing xsl:mode names it in its mode attribute"))))))

(defun %parse-on-no-match (s)
  "xsl:mode/@on-no-match as a keyword; :DEFAULT when absent (§6.7: the
   2.0 built-in rule, \"the default being text-only-copy\"). NORMALISE
   first: XML attribute values of a token type are whitespace-
   normalised, and the suite writes on-no-match=\" text-only-copy \"
   with the spaces on purpose.

   shallow-copy-all is XSLT 4.0's (spec:xslt-40@2026-09-15#built-in-templates-shallow-copy-all “Built-in Templates: Shallow Copy All” Built-in Templates:
   Shallow Copy All, `introduced in XSLT 4.0 as a variant of
   shallow-copy'), so it is a value only where XSLT-40-COMPILE-P. Any
   other value is XTSE0020, XSLT 3.0 §2.2 Notation: `It is a static error
   if an attribute (other than an attribute written using curly brackets
   in a position where an attribute value template is permitted) contains
   a value that is not one of the permitted values for that attribute.'
   — until 2026-10-12 the refusal named no code at all (XSLT 4.0 corpus
   mode-4003/4004, on-no-match=\"shallow-skip-all\", a value no draft
   defines)."
  (setf s (and s (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
  (cond ((null s) :default)
        ((equal s "shallow-copy")    :shallow-copy)
        ((equal s "deep-copy")       :deep-copy)
        ((equal s "text-only-copy")  :text-only-copy)
        ((equal s "deep-skip")       :deep-skip)
        ((equal s "shallow-skip")    :shallow-skip)
        ((equal s "fail")            :fail)
        ((and (equal s "shallow-copy-all") (xslt-40-compile-p)) :shallow-copy-all)
        (t (xslt-compile-error "XTSE0020 — xsl:mode/@on-no-match: ~S is not one of the permitted values" s))))

(defun %parse-on-multiple-match (s)
  "xsl:mode/@on-multiple-match as a keyword; :USE-LAST when absent.
   Same normalisation as %PARSE-ON-NO-MATCH, for the same reason."
  (setf s (and s (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
  (cond ((null s) :use-last)
        ((equal s "use-last") :use-last)
        ((equal s "fail")     :fail)
        (t (xslt-compile-error "xsl:mode @on-multiple-match: unknown value ~S" s))))

(defun %xsl-mode-yes-p (s)
  "The two warning-* booleans, as every XSLT boolean attribute is read
   (XSL-BOOLEAN-ATTR: yes/true/1, whitespace trimmed). Until 2026-10-06
   this accepted the literal \"yes\" alone, on the grounds that no failing
   case asked for more; the warning cases mode-0804/1440/1442 write
   `true' and `1', and could not ask while nothing emitted a warning."
  (xsl-boolean-attr s nil))

(defun %parse-mode-typed (s)
  "xsl:mode/@typed as a keyword: :UNSPECIFIED when absent. XSLT 3.0
   §6.6.1 types it `boolean | \"strict\" | \"lax\" | \"unspecified\"`, and
   §6.6.3 names the boolean's synonyms: \"If the value yes is specified
   (synonyms true or 1)\", \"If the value no is specified (synonyms false
   or 0)\". Anything else — `No`, with its capital — is outside the
   attribute's lexical space, XTSE0020 (mode-1447)."
  (setf s (and s (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
  (cond ((null s) :unspecified)
        ((member s '("yes" "true" "1") :test #'equal) :yes)
        ((member s '("no" "false" "0") :test #'equal) :no)
        ((equal s "strict") :strict)
        ((equal s "lax") :lax)
        ((equal s "unspecified") :unspecified)
        (t (xslt-compile-error
             "XTSE0020 — xsl:mode/@typed must be yes|no|true|false|1|0, ~
              strict, lax or unspecified; got ~s" s))))

(defun %mode-use-accumulators (s elem)
  "xsl:mode/@use-accumulators as the policy's set: :ALL for `#all`, NIL
   for an empty list (an EXPLICIT empty attribute — mode-1106's
   `use-accumulators=\"\"` — names no accumulator, which is not the same
   as saying nothing), otherwise the accumulator name symbols, each
   resolved through RESOLVE-ACCUMULATOR-NAME exactly as the
   declarations resolve theirs, and sorted so that two declarations
   naming the same set in a different order or with different prefixes
   compare EQUAL for the XTSE0545 conflict rule (mode-1515 is the
   converse: same prefixes, different URIs — a conflict)."
  (let ((tokens (split-whitespace (xsl-trim s))))
    (cond ((member "#all" tokens :test #'equal) :all)
          (t (sort (mapcar (lambda (tok) (resolve-accumulator-name tok elem)) tokens)
                   #'string< :key #'prin1-to-string)))))

(defun %set-mode-policy-attribute (policy attribute value)
  "Set the xsl:mode ATTRIBUTE (a keyword of %DECLARE-MODE-POLICY's plist)
   of POLICY to VALUE; :VISIBILITY lives in the compile state, not here.
   Split out of %DECLARE-MODE-POLICY when XSLT 4.0's copy-namespaces took
   it into the complexity ratchet's band (2026-10-12)."
  (ecase attribute
    (:on-no-match (setf (xslt-mode-policy-on-no-match policy) value))
    (:on-multiple-match (setf (xslt-mode-policy-on-multiple-match policy) value))
    (:warning-on-no-match (setf (xslt-mode-policy-warning-on-no-match policy) value))
    (:warning-on-multiple-match (setf (xslt-mode-policy-warning-on-multiple-match policy) value))
    (:typed (setf (xslt-mode-policy-typed policy) value))
    (:use-accumulators (setf (xslt-mode-policy-use-accumulators policy) value))
    (:streamable (setf (xslt-mode-policy-streamable policy) value))
    (:copy-namespaces (setf (xslt-mode-policy-copy-namespaces policy) value))
    (:as (setf (xslt-mode-policy-as-type policy) value
                 (xslt-mode-policy-as-plan policy) (declaration-as-plan value)))
    (:visibility nil)))

(defun %declare-mode-policy (state mode-key precedence attributes)
  "Fold one xsl:mode declaration into MODE-KEY's definition. ATTRIBUTES
   is a plist of the attributes the declaration gave EXPLICITLY, each
   already parsed (:on-no-match :on-multiple-match :warning-on-no-match
   :warning-on-multiple-match :typed :use-accumulators :streamable
   :visibility); PRECEDENCE is the declaring module's import
   precedence. XSLT 3.0 §6.6.1, verbatim: \"the effective value of each
   attribute is taken from an xsl:mode declaration ... that specifies
   an explicit value for the required attribute. If there is no such
   declaration, the default value of the attribute is used. If there
   is more than one such declaration, the one with highest import
   precedence is used.\"

   Modules are processed in precedence order (imports first), so a
   value at HIGHER precedence replaces what an earlier declaration
   said, one at LOWER precedence is ignored, and one at the SAME
   precedence must AGREE — a disagreement is noted in
   *MODE-ATTRIBUTE-LEDGER* and becomes XTSE0545 in CHECK-MODE-CONFLICTS
   unless a later, higher-precedence declaration settles the attribute
   (mode-1504 resolves, mode-1502/1506/1510/1515/1904 do not). Until
   2026-09-05 every explicit value simply overwrote the last, so two
   conflicting declarations at one precedence were a quiet last-wins.

   The policy is created with defaults for what no declaration says;
   :VISIBILITY is ledgered for the conflict rule but lives in the
   compile state's visibility table, not on the policy."
  (let ((policy (or (gethash mode-key (compile-state-modes state))
                    (setf (gethash mode-key (compile-state-modes state))
                          (make-xslt-mode-policy :name mode-key)))))
    (loop for (attribute value) on attributes by #'cddr
          do (let* ((cell (and *mode-attribute-ledger*
                               (gethash (cons mode-key attribute)
                                        *mode-attribute-ledger*)))
                    (adopt (cond ((null cell) t)
                                 ((> precedence (second cell)) t)
                                 ((< precedence (second cell)) nil)
                                 ((equal value (first cell)) nil)
                                 (t (setf (third cell) t) nil))))
               (when *mode-attribute-ledger*
                 (cond ((or (null cell) (> precedence (second cell)))
                        (setf (gethash (cons mode-key attribute)
                                       *mode-attribute-ledger*)
                              (list value precedence nil)))))
               (when adopt
                 (%set-mode-policy-attribute policy attribute value))))
    policy))

(defun %global-element-declared-p (uri local vocabularies)
  "Is Q{URI}LOCAL a GLOBAL element declaration in VOCABULARIES — the
   stylesheet's in-scope schema components? The lookup the validator's
   own FIND-DECL makes, without its second value."
  (loop for vocab in vocabularies
        thereis (and (equal (xsd:xsd-vocabulary-uri vocab) (or uri ""))
                     (xsd:find-element (xsd:xsd-vocabulary-registry vocab)
                                       (xsd:make-qname (or uri "") local))
                     t)))

(defun %typed-mode-branch (branch policy vocabs)
  "BRANCH as APPLY-TYPED-MODE-PATTERNS reads it under POLICY: itself
   when its first step names no element EQName, or (lax) names one no
   schema declares; XTSE3105 when strict and undeclared; otherwise a
   COPY whose first step's test also demands schema-element(E) — the
   same node-test the pattern compiler would have built for
   `schema-element(E)' written out, so the two spellings cannot drift.
   A pattern matched FORWARD (PATTERN-FORWARD-IR) keeps its step tests
   for priority only; the reinterpretation does not reach it, a
   recorded residue."
  (let* ((steps (and (typep branch 'pattern) (pattern-steps branch)))
         (step (find-if-not (lambda (s) (getf s :connector)) steps)))
    (if (not (and step
                  (not (member (getf step :axis)
                               '(:attribute :namespace :lookup-membership)))
                  (eq (getf step :test-kind) :qname)
                  (getf step :resolved-name)))
        branch
        (destructuring-bind (uri . local) (getf step :resolved-name)
          (let ((declared (%global-element-declared-p uri local vocabs)))
            (cond
              ((and (not declared) (eq (xslt-mode-policy-typed policy) :strict))
               (xslt-compile-error
                "XTSE3105 — mode ~a is declared typed=\"strict\" but the ~
                 pattern ~s begins with the element name ~a, which is not ~
                 a global element declaration in the in-scope schema ~
                 components"
                (xslt-mode-policy-name policy)
                (pattern-source branch)
                (if (equal uri "") local (format nil "Q{~a}~a" uri local))))
              ((not declared) branch)
              (t
               (let* ((old (getf step :test))
                      (test (list :kind-test :schema-element
                                  (list :qname-uri uri local)))
                      (new-step (copy-list step))
                      (copy (copy-structure branch)))
                 (setf (getf new-step :test)
                       (lambda (n)
                         (and (funcall old n)
                              (nav:node-test-matches-p n test :child))))
                 (setf (pattern-steps copy)
                       (substitute new-step step steps :test #'eq)
                       (pattern-reversed-steps copy) nil)
                 copy))))))))

(defun apply-typed-mode-patterns (state)
  "XSLT 3.0 §6.6.3 for the modes declared typed=\"strict\" or \"lax\".
   Verbatim, for strict: \"in the match pattern of any template rule
   that is applicable to this mode, any NameTest used in the
   ForwardStepP of the first StepExprP of a RelativePathExprP is
   interpreted as follows: If the NameTest is an EQName E, and the
   principal node kind of the axis of this step is Element, then: It is
   a static error if the in-scope schema declarations do not include a
   global element declaration for element name E [ERR XTSE3105]. When
   matching templates in this mode, the element name E appearing in
   this step is interpreted as schema-element(E).\" Lax reads the same
   with the error clause replaced by \"and the in-scope schema
   declarations include a global element declaration for element name
   E\" — no declaration, no reinterpretation.

   The first StepExprP of a compiled branch is its first step that is
   not a `//' connector; the axes whose principal node kind is not
   Element are attribute and namespace (XPath 3.1 §3.3.2.1), and a
   key()/id() root is no axis step at all. The EQName is the step's
   :RESOLVED-NAME — an unprefixed name expanded in the pattern's
   default element/type namespace at compile time (COMPILE-NODE-TEST),
   a prefixed one through the statically known namespaces — so a
   pattern with no expanded name (a kind test, a wildcard) is left
   alone, as the sentence's \"Otherwise\" says. Applied once the modes
   are final, because xsl:mode may follow the templates it governs;
   each affected template gets its OWN pattern copy, since
   EXPAND-TEMPLATE-MODES shares one pattern object across a template's
   modes and only this mode reads the name as schema-element(E).
   (XSLT30TS match-244: `//de8321-decimal-whiteSpace-match' names no
   declaration; match-220: a `de1-…' typed xs:string is not the
   declared element, and `*:de1-…' takes it. 2026-09-06.)"
  (let ((vocabs (compile-state-imported-schemas state)))
    (dolist (tmpl (compile-state-templates state))
      (let ((policy (gethash (xslt-template-mode tmpl) (compile-state-modes state)))
            (pattern (xslt-template-pattern tmpl)))
        (when (and pattern policy
                   (member (xslt-mode-policy-typed policy) '(:strict :lax)))
          (flet ((branch (b) (%typed-mode-branch b policy vocabs)))
            (setf (xslt-template-pattern tmpl)
                  (if (pattern-union-p pattern)
                      (let ((u (copy-structure pattern)))
                        (setf (pattern-union-branches u)
                              (mapcar #'branch (pattern-union-branches pattern)))
                        u)
                      (branch pattern)))))))))

(defun check-mode-conflicts (state)
  "XSLT 3.0 §6.6.1 / XTSE0545 — read *MODE-ATTRIBUTE-LEDGER* once the
   whole package is walked and refuse any attribute two same-precedence
   xsl:mode declarations gave conflicting explicit values that no
   higher-precedence declaration settled. STATE is consulted only for
   the report."
  (declare (ignore state))
  (when *mode-attribute-ledger*
    (maphash (lambda (key cell)
               (when (third cell)
                 (xslt-compile-error
                   "XTSE0545 — two xsl:mode declarations of ~a at the same ~
                    import precedence give conflicting values for ~(~a~)"
                   (if (eq (car key) :default) "the unnamed mode"
                       (format nil "mode ~a" (car key)))
                   (cdr key))))
             *mode-attribute-ledger*)))

(defun check-mode-result-types (state)
  "spec:xslt-40#mode-result-type “Declaring the Result Type of a Mode”, the static half:
   `[ERR XTSE4040] It is a static error if a template rule R has an as
   attribute S, and the template rule is applicable to a mode M that is
   declared with an as attribute T, and the sequence type S is not a
   subtype of the sequence type T as defined by the relationship
   subtype(S, T)' — XEVAL::SEQUENCE-TYPE-SUBTYPE-P over both types as the
   engine's own sequence-type IR. A rule with mode=\"#all\" is applicable
   to every declared mode. Run once the modes and template rules are
   final; the dynamic half, a rule without as= and the built-in rule
   coerced to T, is CALL-WITH-MODE-RESULT-TYPE's. A type either side the
   parser cannot read decides nothing. Day5 item 01 (4.0 corpus
   mode-4010)."
  (let ((modes (compile-state-modes state)))
    (flet ((judge (tmpl policy)
             (let* ((s (xslt-template-as-type tmpl))
                    (tt (xslt-mode-policy-as-type policy))
                    ;; NIL for a type it cannot parse (its own declared discharge)
                    (s-ir (xeval::fn-seq-type-ir s))
                    (t-ir (xeval::fn-seq-type-ir tt)))
               (when (and s-ir t-ir (not (xeval::sequence-type-subtype-p s-ir t-ir)))
                 (xslt-compile-error
                  "XTSE4040 — a template rule has as=\"~a\", which is not a subtype of as=\"~a\" declared by ~a (spec:xslt-40#mode-result-type “Declaring the Result Type of a Mode”)"
                  s tt
                  (if (eq (xslt-mode-policy-name policy) :default) "the unnamed mode"
                      (format nil "mode ~a" (xslt-mode-policy-name policy))))))))
      (dolist (tmpl (compile-state-templates state))
        (when (and (xslt-template-pattern tmpl) (xslt-template-as-type tmpl))
          (if (eq (xslt-template-mode tmpl) :all)
              (maphash (lambda (key policy)
                         (declare (ignore key))
                         (when (xslt-mode-policy-as-type policy) (judge tmpl policy)))
                       modes)
              (let ((policy (gethash (xslt-template-mode tmpl) modes)))
                (when (and policy (xslt-mode-policy-as-type policy))
                  (judge tmpl policy)))))))))

(defun space-test-identity (test)
  "An xsl:strip-space / preserve-space NameTest as the set of names it
   matches, spelled one way: an unprefixed name is `Q{}name', exactly
   as the (:qname \"\" name) a `Q{}name' token parses to."
  (cond ((eq test :any) "*")
        ((stringp test) (format nil "Q{}~a" test))
        ((eq (car test) :qname) (format nil "Q{~a}~a" (second test) (third test)))
        ((eq (car test) :ns-wildcard) (format nil "Q{~a}*" (second test)))
        ((eq (car test) :wildcard-local) (format nil "*:~a" (second test)))
        (t (prin1-to-string test))))

(defun check-space-conflicts (state)
  "XSLT 3.0 §4.4.2 / XTSE0270 — refuse the same NameTest in an
   xsl:strip-space and an xsl:preserve-space declaration of one import
   precedence. `Two NameTests are considered the same if they match the
   same set of names': an unprefixed `b' and `Q{}b' are one test, so the
   comparison is over SPACE-TEST-IDENTITY (strip-space-028). Tests that
   merely overlap (`*:a' and `p:*') are not the same; §4.4.2 resolves
   those by declaration order, and SaxonJ-HE 13.0's XTSE0270 for them
   is not followed (2026-09-19)."
  (let ((rules (compile-state-strip-rules state)))
    (loop for (r . rest) on rules
          do (destructuring-bind (kind test spec precedence) r
               (declare (ignore spec))
               (dolist (o rest)
                 (destructuring-bind (okind otest ospec oprecedence) o
                   (declare (ignore ospec))
                   (when (and (not (eq kind okind))
                              (eql precedence oprecedence)
                              (equal (space-test-identity test) (space-test-identity otest)))
                     (xslt-compile-error
                       "XTSE0270 — the element name test ~a appears in both an ~
                        xsl:strip-space and an xsl:preserve-space declaration at ~
                        the same import precedence"
                       (space-test-identity test)))))))))

(defun parse-use-attribute-sets (elem)
  "Return the list of attribute-set EXPANDED names referenced by
   ELEM's `use-attribute-sets` attribute (or NIL), resolved against
   ELEM's own in-scope namespaces — the single shared parse point for
   every reference site (xsl:copy, xsl:element, literal result
   elements), so a name declared under one prefix and referenced
   under another still finds its xsl:attribute-set. Literal result
   elements carry the attribute in the xsl: namespace; xsl:element /
   xsl:copy carry it unqualified."
  (let ((v (or (attr-value elem nil "use-attribute-sets")
               (attr-value elem +xsl-namespace+ "use-attribute-sets"))))
    (when v
      (let ((names (mapcar (lambda (n) (resolve-component-name n elem))
                           (split-whitespace v))))
        ;; judged once the table is final (CHECK-ATTRIBUTE-SET-REFERENCES)
        (when *attribute-set-references*
          (dolist (n names)
            (push (cons n elem) (cdr *attribute-set-references*))))
        names))))

(defparameter +reserved-namespaces+
  '("http://www.w3.org/1999/XSL/Transform"
    "http://www.w3.org/2005/xpath-functions"
    "http://www.w3.org/2005/xpath-functions/math"
    "http://www.w3.org/2005/xpath-functions/map"
    "http://www.w3.org/2005/xpath-functions/array"
    "http://www.w3.org/XML/1998/namespace"
    "http://www.w3.org/2001/XMLSchema"
    "http://www.w3.org/2001/XMLSchema-instance"
    "http://www.w3.org/2005/xqt-errors")
  "XSLT 3.0 §5.1.3 Reserved Namespaces, in the order the section lists
   them: the XSLT namespace, the standard function namespace, math, map,
   array, the XML namespace, the schema namespace, the schema instance
   namespace, and the standard error namespace. A component NAME in any
   of them is XTSE0080 (COMPILE-XSL-FUNCTION, below, carries the
   sentence). Defined BEFORE its reader — a defparameter placed after the
   function that reads it compiles as an undefined variable, which the
   cold-compile guard refuses (2026-09-16).")

(defun %refuse-reserved-component-name (name what)
  "XTSE0080 when the component NAME (a resolved name) is in a reserved
   namespace; WHAT names the component in the message. xsl:initial-
   template is the one permitted exception.
   spec:xslt-30#err-XTSE0080 (implements) “It is a static error to use a reserved namespace in the name of a named template, a mode, an attribute set, a key, a decimal-format, a variable or parameter, a stylesheet function, a named output definition, an accumulator, or a character map”"
  (let ((uri (and name (cl-xml-vocabularies/eqname:name-uri name))))
    (when (and uri (member uri +reserved-namespaces+ :test #'string=)
               (not (and (string= uri +xsl-namespace+)
                         (symbolp name)
                         (equal (symbol-name name) "initial-template"))))
      (xslt-compile-error
       "XTSE0080 — ~a ~a: the namespace ~a is reserved (XSLT 3.0 §5.1.3 Reserved Namespaces)"
       what (cl-xml-vocabularies/eqname:name-string name) uri))))

(defun compile-xsl-function (elem)
  "Compile `<xsl:function name=...>` whole: COMPILE-XSL-FUNCTION-HEADER,
   then its body at once. The top-level walk calls the header itself and
   queues the body (SCHEDULE-DEFERRED-BODY)."
  (multiple-value-bind (fn finish) (compile-xsl-function-header elem)
    (funcall finish (list fn))
    fn))

(defun %function-optional-defaults (elem params)
  "The defaults of the xsl:function ELEM's optional parameters, in order
   — what *FUNCTION-OPTIONAL-DEFAULTS* files — for PARAMS, the compiled
   (:template-param name source required as-type tunnel-p) of its leading
   xsl:param children. spec:xslt-40#xsl-function-name “Function Name and Arity”: \"The
   list of parameters must contain zero or more required parameters,
   followed by zero or more optional parameters. A parameter is optional
   if it has the attribute required=\\\"no\\\"; otherwise, it is
   required.\" and spec:xslt-40#function-arguments “Parameters”: \"[ERR XTSE0761] It is a static error if an xsl:param child of an
   xsl:function element specifies required=\\\"no\\\", unless all
   following-sibling xsl:param elements also specify required=\\\"no\\\".\"
   A default is the param's compiled select (:xpath IR), IR stamped with
   the xsl:param's static context by the function header, its in-scope
   namespaces among it (internal record of 2026-12-07, decision of 2026-12-07, stamped them here;
   internal record of 2026-12-07, decision of 2026-12-07, the header: spec:xslt-40#static-context “Initializing the Static Context”, the statically known
   namespaces “are the applicable static namespaces for the containing element”), or content
   (:rtf BODY), else :EMPTY — the empty sequence, never COMPILE-TEMPLATE-
   PARAM's zero-length string, which is a template parameter's rule
   (\"If an optional parameter has no select attribute and the contained
   sequence constructor is empty, then the default value will be the
   empty sequence\"). The validator has already refused a required value
   that is no XSLT boolean (XTSE0020), so present and not yes is no.
   Asked only where XSLT-40-COMPILE-P. 2026-10-13 (P1)."
  (let* ((param-elems (remove-if-not (lambda (c)
                                       (and (not (stringp c))
                                            (eq (nav:node-type c) :element)
                                            (xsl-element-p c "param")))
                                     (stylesheet-body-children elem)))
         (optional (mapcar (lambda (pe)
                             (let ((raw (attr-value pe nil "required")))
                               (and raw (not (xsl-yes-p raw)))))
                           param-elems)))
    (loop for (opt . following) on optional
          for pe in param-elems
          when (and opt (member nil following))
            do (xslt-compile-error
                "XTSE0761 — xsl:param ~a is optional (required=\"no\") but a ~
                 following parameter of the function is required (spec:xslt-40#function-arguments “Parameters”)"
                (attr-value pe nil "name")))
    (loop for p in params
          for pe in param-elems
          for opt in optional
          when opt
            collect (cond
                      ;; a select arrives stamped with its xsl:param's static
                      ;; context: the function header compiles each param with
                      ;; *COMPILE-ELEMENT* bound to it (%COMPILE-FUNCTION-HEADER-OP;
                      ;; internal record of 2026-12-07, decision of 2026-12-07), so COMPILE-XPATH stamps the
                      ;; same ELEMENT-EXPRESSION-NAMESPACES of the same element
                      ;; this function stamped here from internal record of 2026-12-07 (decision
                      ;; 1658) until then — and the rest of the static context
                      ;; with them. Filed as compiled.
                      ((attr-value pe nil "select")
                       (third p))
                      ((and (consp (third p)) (eq (car (third p)) :rtf))
                       (third p))
                      (t :empty)))))

(defun compile-xsl-function-header (elem)
  "The DECLARATION of `<xsl:function name=...>` — its name, its leading
   xsl:param declarations as the parameter list, its as= — compiled now,
   with its body (the sequence constructor whose value is the function's
   result) returned as a closure: (values FUNCTION FINISH). FUNCTION's
   body slot is NIL until (funcall FINISH TARGETS) compiles the body once
   and installs it in each of TARGETS.
   narrative/static-analysis-layer-2026-10, slice 3 stage B."
  (let* ((name (resolve-component-name
                 (required-attribute elem "name" "xsl:function")
                 elem))
         (expand-text-p (effective-expand-text-p elem)))
    ;; XSLT 3.0 §5.1.3 Reserved Namespaces, verbatim: "[ERR XTSE0080] It is a static error to
    ;; use a reserved namespace in the name of a named template, a mode,
    ;; an attribute set, a key, a decimal-format, a variable or
    ;; parameter, a stylesheet function, a named output definition, an
    ;; accumulator, or a character map; except that the name
    ;; xsl:initial-template is permitted as a template name." Checked
    ;; here for the stylesheet function only — the one component whose
    ;; name in a reserved namespace the suite exercises (XSLT30TS
    ;; maps-015, `xsl:function name="map:show"'); the other components
    ;; are the same sentence at their own doors.
    (let ((uri (cl-xml-vocabularies/eqname:name-uri name)))
      (when (and uri (member uri +reserved-namespaces+ :test #'string=))
        (xslt-compile-error
          "XTSE0080 — xsl:function ~a: the namespace ~a is reserved and may ~
           not be used in the name of a stylesheet function (XSLT 3.0 §5.1.3 ~
           Reserved Namespaces)"
          (cl-xml-vocabularies/eqname:name-string name) uri)))
    (multiple-value-bind (header-ops rest-children)
        ;; each xsl:param in its own static context (%COMPILE-FUNCTION-HEADER-OP;
        ;; internal record of 2026-12-07, decision of 2026-12-07)
        (%split-leading-declarations (stylesheet-body-children elem) expand-text-p
                                     #'%compile-function-header-op)
      ;; EXTRA: anything of the header that is not a leading param (an
      ;; xsl:context-item, which XTSE0010 refuses here anyway) goes with
      ;; the body, as it did when header and body were one list.
      (multiple-value-bind (params extra) (split-leading-params header-ops)
        ;; XTSE0020 — tunnel is a permitted ATTRIBUTE of xsl:param per the
        ;; schema, so nothing in the schema-derived value check can see
        ;; this: the restriction is CONTEXTUAL. A tunnel parameter is a
        ;; parameter passed to a TEMPLATE (§10.1.3); a stylesheet function
        ;; is not invoked through the template mechanism and has no tunnel
        ;; channel to receive from, so tunnel="yes" here is not a permitted
        ;; value. XSLT30TS error-0020j; the global-param sibling
        ;; (error-0020i) is in COMPILE-GLOBAL-DECL.
        (dolist (p params)
          (when (sixth p)
            (xslt-compile-error
              "XTSE0020 — xsl:param tunnel=\"yes\" is not permitted on a ~
               stylesheet function's parameter ~a"
              (cl-xml-vocabularies/eqname:name-string (second p)))))
        (let* ((return-type (canonical-as-type (attr-value elem nil "as") elem))
               (fn (make-xslt-function
                    :name name
                    ;; spec:xslt-40#multiple-schemas “Multiple Schemas” (internal record of 2026-10-29)
                    :schema-role-scope (element-schema-role-scope elem)
                    :prefix (let* ((raw (string-trim '(#\Space #\Tab #\Newline)
                                                     (attr-value elem nil "name")))
                                   (colon (position #\: raw)))
                              (and colon (not (string= "Q{" raw :end2 (min 2 (length raw))))
                                   (subseq raw 0 colon)))
                    ;; (:template-param name source required as-type tunnel-p)
                    ;; → (name . as-type); the as= type drives argument
                    ;; coercion at call time (engine-gap #6: dropping it
                    ;; bound doubles to xs:integer params silently).
                    :params (mapcar (lambda (p) (cons (second p) (fifth p))) params)
                    ;; …and each param's as= plan, which the call reads
                    ;; (internal record of 2026-12-16): the template-param IR's own
                    :param-plans (mapcar #'template-param-as-plan params)
                    ;; The function's own as= — applied to the result via
                    ;; the function conversion rules (item coercion +
                    ;; cardinality) — and its plan
                    :return-type return-type
                    :return-plan (declaration-as-plan return-type)
                    :visibility (attr-value elem nil "visibility")
                    ;; XSLT 3.0 §10.3.5: the streamability category, as
                    ;; written; streamability.lisp reads it.
                    :streamability (xsl-trim (attr-value elem nil "streamability"))
                    :body nil)))
          ;; See *FUNCTION-NEW-EACH-TIME*: recorded for XTSE3070.
          (setf (gethash fn *function-new-each-time*) (effective-new-each-time elem))
          ;; XSLT 4.0's optional parameters, and so the arity range
          ;; (XSLT-FUNCTION-ARITY-RANGE) the declaration is filed under
          (when (xslt-40-compile-p)
            (let ((defaults (%function-optional-defaults elem params)))
              (when defaults
                (setf (gethash fn *function-optional-defaults*) defaults))))
          ;; …and whether its calls may be memoized (§10.3.2).
          (when (function-memoizable-p elem)
            (setf (gethash fn *function-memoizable*) t))
          (values
            fn
            (lambda (targets)
              (let ((body-ops (append extra
                                      (%compile-template-child-ops rest-children
                                                                   expand-text-p))))
                ;; a late xsl:param, refused as over the whole list before
                ;; the split (see COMPILE-TEMPLATE-HEADER)
                (split-leading-params body-ops)
                (let ((body (wrap-conditional-content body-ops)))
                  ;; XSLT 2.0 §2.9: a result no value of which can become the as= type is
                  ;; refused now with XTTE0780 (APPLY-USER-XSL-FUNCTION's code),
                  ;; whether or not the function is ever called — judgeable only
                  ;; when the body is ONE xsl:sequence select=; a longer body is a
                  ;; sequence constructor the static surface has no rule for.
                  (when (and return-type
                             (= (length body) 1)
                             (consp (car body))
                             (eq (caar body) :xsl-sequence))
                    (%check-static-as-type
                     (second (car body)) return-type "XTTE0780"
                     (format nil "xsl:function ~a's result"
                             (cl-xml-vocabularies/eqname:name-string name))
                     ;; §10.3: inside the body each param HAS its as= type.
                     :variable-types (%param-static-types params)))
                  (dolist (target targets)
                    (setf (xslt-function-body target) body
                          (xslt-function-tail-sites target) (function-tail-sites body))))))))))))

(defun function-tail-sites (body)
  "The calls a stylesheet function's compiled BODY makes in TAIL POSITION,
   each by its argument list (the IR the eval door's declared-function
   applier is handed, the same cons at every evaluation): an xsl:sequence
   whose select is one static call with arguments, reached from the body
   through nothing but xsl:choose branches and xsl:if bodies, each the LAST
   instruction of its sequence constructor and every instruction before it
   an xsl:variable — so that the call's value is the body's whole value,
   and the function's value is the callee's.

   XSLT 3.0 §7.2 names a tail position for xsl:iterate alone and requires
   no evaluation strategy; §4.7 leaves the depth a recursion may reach to
   the implementation. A call in such a position is run in its caller's
   place (APPLY-USER-XSL-FUNCTION), so a function that recurses once an
   item — the XT-Speedo xquery-lexer-test's lexer, once a character of
   61,516 — takes one level of the control stack, not one a call; Saxon-HE
   13.0, a black box, does the same (internal record of 2026-12-03 H1, s1-saxon-tail.txt).
   NIL for a body with no such call."
  (let ((last (car (last body))))
    (when (and (consp last)
               (every (lambda (i) (and (consp i) (eq (car i) :variable))) (butlast body)))
      (case (car last)
        (:xsl-sequence
         (let ((ir (second last)))
           ;; the select's static-context wrappers, as the compiler writes them
           ;; — not an :XPATH-LANGUAGE-VERSION stamp (internal record of 2026-12-04): the tail call
           ;; evaluates its arguments outside the select's own evaluation,
           ;; so outside the binding the stamp makes; such a call is an
           ;; ordinary one
           (loop with wrappers = '(:static-base-uri :default-element-namespace :in-scope-namespaces)
                 while (and (consp ir) (member (car ir) wrappers))
                 do (setf ir (third ir)))
           (and (consp ir) (eq (car ir) :call) (cddr ir) (list (cddr ir)))))
        (:if (function-tail-sites (third last)))
        (:choose (loop for branch in (cdr last)
                       append (function-tail-sites (if (eq (car branch) :when) (third branch) (second branch)))))))))

(defun compile-key-declaration (elem)
  "Compile an `<xsl:key name=... match=... use=.../>` declaration whole:
   COMPILE-KEY-DECLARATION-HEADER, then its match, use and collation at
   once."
  (multiple-value-bind (key finish) (compile-key-declaration-header elem)
    (funcall finish (list key))
    key))

(defun compile-key-declaration-header (elem)
  "The DECLARATION of an xsl:key — its name, and the match attribute's
   presence — with the rest (match pattern, use= or content, collation)
   returned as a closure: (values KEY FINISH). (funcall FINISH TARGETS)
   compiles them once and installs them in each of TARGETS.
   narrative/static-analysis-layer-2026-10, slice 3 stage C."
  (let* ((*compile-element* (if (eq (nav:node-type elem) :element) elem *compile-element*))
         (compile-element *compile-element*)
         (name (let ((n (resolve-component-name
                         (required-attribute elem "name" "xsl:key")
                         elem)))
                 (%refuse-reserved-component-name n "xsl:key")
                 n))
         (match-s (required-attribute elem "match" "xsl:key"))
         (key (progn
                (when *key-composites*
                  (push (cons (xsl-yes-p (attr-value elem nil "composite")) elem)
                        (gethash name *key-composites*)))
                (make-xslt-key :name name
                               :composite (xsl-yes-p (attr-value elem nil "composite"))))))
    (values
      key
      (lambda (targets)
        (let* ((*compile-element* compile-element)
               (use-s (attr-value elem nil "use"))
               ;; §20.2.1: the key specifier is the use attribute OR the
               ;; sequence constructor — exactly one, which the :XTSE1205
               ;; validation rule (validate.lisp) has already enforced. Until
               ;; 2026-09-18 use= was REQUIRED here and a body was XTSE0010
               ;; (SaxonJ-HE 13.0 accepts it).
               (body (remove-if (lambda (x)
                                  (and (stringp x)
                                       (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) x)))
                                (compile-sequence-constructor elem)))
               (match (compile-declaration-pattern
                       match-s (format nil "xsl:key ~a: match=\"~a\"" name match-s)))
               (use-ir (and use-s (compile-xpath use-s)))
               ;; XSLT 3.0 §20.2: 'The collation attribute ... is
               ;; used ... when comparing key values'; absent, the
               ;; default collation (§3.4). The slot existed since
               ;; the struct did and was never written (Arc 2 of
               ;; the collation census, 2026-09-02).
               (collation (let ((coll (attr-value elem nil "collation")))
                            (when coll
                              (require-recognised-collation
                               coll "XTSE1210" "xsl:key"
                               :base-uri (element-static-base-uri elem)))
                            (or coll (element-in-scope-default-collation elem)))))
          ;; the key specifier sees the globals alone, as its match does
          ;; (XSLT 3.0 §9.9; internal record of 2026-12-05)
          (note-declaration-scope use-ir (format nil "xsl:key ~a: use=\"~a\"" name use-s))
          (note-declaration-scope body (format nil "the content of xsl:key ~a" name))
          (dolist (target targets)
            (setf (xslt-key-match target) match
                  (xslt-key-use-ir target) use-ir
                  (xslt-key-body target) body
                  (xslt-key-collation target) collation
                  ;; the effective version COMPILE-XPATH just stamped
                  ;; use-ir with (BC-COMPILE-P), and composite=no
                  (xslt-key-backwards target)
                  (and (bc-compile-p) (not (xslt-key-composite target))))))))))

(defun check-key-collations (key-decls)
  "XSLT 3.0 §20.2 @xtse1220-verbatim, verbatim: '[ERR XTSE1220] It is a static error if
   there are several xsl:key declarations in the same package with the
   same key name and different effective collations. Two collations are
   the same if their URIs are equal under the rules for comparing
   xs:anyURI values'. Compared as resolved COLLATION objects — the
   module interns one per URI — so two spellings of codepoint (absent
   and explicit) are the same collation, as §20.2's @one-collation rule intends."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (k key-decls key-decls)
      (let* ((name (xslt-key-name k))
             ;; An absent collation IS the codepoint collation (§3.4),
             ;; so it resolves to the same interned object as the
             ;; explicit URI — the first cut compared NIL with that
             ;; object and refused `absent + explicit codepoint'.
             (c (cl-xml-vocabularies/collation:resolve-collation
                 (or (xslt-key-collation k)
                     cl-xml-vocabularies/collation:+codepoint-collation-uri+)))
             (prev (gethash name seen :none)))
        (cond ((eq prev :none) (setf (gethash name seen) c))
              ((not (eq prev c))
               (xslt-compile-error
                "XTSE1220 — xsl:key declarations named ~a have different ~
                 effective collations (~a vs ~a)"
                name
                (if prev (cl-xml-vocabularies/collation:collation-uri prev) "codepoint")
                (if c (cl-xml-vocabularies/collation:collation-uri c) "codepoint"))))))))

(defun propagate-key-backwards (key-decls)
  "KEY-DECLS with each name's backwards-compatible mode made the NAME's:
   XSLT 3.0 §20.2.2, \"A key (that is, a set of xsl:key declarations
   sharing the same key name) is processed in backwards compatible mode
   if (a) at least one of the xsl:key elements in the definition of the
   key enables backwards compatible behavior, and (b) the effective value
   of the composite attribute is no.\" Each declaration records its own
   mode at compile time (XSLT-KEY-BACKWARDS); this pass, once all are
   compiled, gives every declaration of a name the name's mode
   (backwards-039/043: one declaration at version 1.0, one at 2.0)."
  (let ((bc-names (make-hash-table :test 'equal)))
    (dolist (k key-decls)
      (when (xslt-key-backwards k)
        (setf (gethash (xslt-key-name k) bc-names) t)))
    (dolist (k key-decls key-decls)
      (when (and (gethash (xslt-key-name k) bc-names)
                 (not (xslt-key-composite k)))
        (setf (xslt-key-backwards k) t)))))

(defun check-key-composites ()
  "XTSE1222 for an xsl:key name whose declarations disagree on composite.
   spec:xslt-30#err-XTSE1222 (implements) “if there are several xsl:key declarations in a package with the same key name and different effective values for the composite attribute”"
  (when *key-composites*
    (maphash (lambda (name decls)
               (when (and (some #'car decls) (notevery #'car decls))
                 (let ((*compile-element* (cdr (first decls))))
                   (xslt-compile-error
                    "XTSE1222 — xsl:key declarations named ~a have different effective ~
                     values for composite" name))))
             *key-composites*)))

(defun note-output-declaration (elem name-s precedence)
  "Record the xsl:output ELEM (named NAME-S, or unnamed) at PRECEDENCE in
   *OUTPUT-DECLS*: its explicit unqualified attributes, minus name and the
   three XTSE1560 exempts, each value trimmed and — for the XSLT boolean
   spellings — normalised, so `yes' and `true' agree."
  (when *output-decls*
    (let ((key (if name-s (resolve-component-name name-s elem) :unnamed))
          (attrs (loop for a in (nav:attributes elem)
                       for ns = (nav:namespace-uri a)
                       for local = (nav:local-name a)
                       when (and (or (null ns) (equal ns ""))
                                 (not (member local '("name" "cdata-section-elements"
                                                      "suppress-indentation" "use-character-maps")
                                              :test #'string=)))
                         collect (cons local
                                       (let ((v (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                             (nav:string-value a))))
                                         (cond ((member v '("yes" "true" "1") :test #'string=) "yes")
                                               ((member v '("no" "false" "0") :test #'string=) "no")
                                               (t v)))))))
      (push (list* precedence elem attrs) (gethash key *output-decls*)))))

(defun check-output-conflicts ()
  "XTSE1560 within each output definition: for every attribute, the
   declarations defining it at the highest precedence that does, within
   ONE document (sibling imports share a precedence number here, not a
   precedence — see CHECK-GLOBAL-DECLARATIONS), must agree.
   spec:xslt-30#err-XTSE1560 (implements) “if two xsl:output declarations within an output definition specify explicit values for the same attribute (other than cdata-section-elements, suppress-indentation, and use-character-maps), with the values of the attributes being not equal”"
  (when *output-decls*
    (maphash
     (lambda (key decls)
       (declare (ignore key))
       (let ((attrs (remove-duplicates (loop for d in decls append (mapcar #'car (cddr d)))
                                       :test #'string=)))
         (dolist (attr attrs)
           (let* ((defining (remove-if-not (lambda (d) (assoc attr (cddr d) :test #'string=)) decls))
                  (top (reduce #'max defining :key (lambda (d) (or (first d) 0))))
                  (at-top (remove-if-not (lambda (d) (eql (or (first d) 0) top)) defining)))
             (dolist (d at-top)
               (let* ((root (nav:root (second d)))
                      (same-doc (remove-if-not (lambda (e) (eq (nav:root (second e)) root)) at-top))
                      (vals (remove-duplicates
                             (mapcar (lambda (e) (cdr (assoc attr (cddr e) :test #'string=))) same-doc)
                             :test #'string=)))
                 (when (cdr vals)
                   (let ((*compile-element* (second d)))
                     (xslt-compile-error
                      "XTSE1560 — xsl:output declarations of one output definition give ~a ~
                       the conflicting values ~{~s~^, ~}" attr vals))
                   (return))))))))
     *output-decls*)))

(defun parse-space-rules (elem kind)
  "Parse `xsl:strip-space elements=\"a b ns:*\"` (or preserve-space)
   into a list of (KIND NAME-TEST SPECIFICITY) entries.

   NAME-TEST is a string for bare local-names, `(:qname uri local)`
   for a prefixed name OR `Q{uri}local` — RESOLVED to a URI here, at
   compile time, against ELEM's own in-scope namespaces (ELEM is the
   xsl:strip-space/preserve-space element itself, so no
   *COMPILE-ELEMENT* dance is needed the way expression compilation
   needs it) — `(:ns-wildcard uri)` for `ns:*`, likewise resolved, or
   the keyword `:any` for `*`.

   Until 2026-08-19 the prefix was carried RAW, unresolved, all the
   way to match time — where RULE-MATCHES-ELEMENT-P's own comment
   said as much: `ns:*` was a documented placeholder treated as
   `:any` outright (matching every element regardless of namespace,
   not just the target one), and `prefix:local` compared local name
   ONLY, silently ignoring which namespace the prefix named. Both are
   the same defect QName resolution elsewhere in this file already
   has a fix for; strip-space's own `elements=` attribute had simply
   never been given it. Found via the Swift/Saxon/CL differential,
   2026-08-19 (strip-space-005/006/015/016/029 all use a namespace-
   qualified elements= token; strip-space-025 uses Q{}test1, the
   URI-qualified spelling this parser did not recognise as a name at
   all — no colon, so it fell through to \"bare local name\", matching
   the literal four characters `Q{}t`... as local-name text).

   SPECIFICITY drives conflict resolution (§4.4.2 @specificity-drives-conflicts): QName=2,
   ns:*=1, *=0 (and within equal specificity preserve wins, which
   we enforce at match time)."
  (let ((s (attr-value elem nil "elements"))
        (bindings (element-in-scope-namespaces elem)))
    (unless s
      (xslt-compile-error "XTSE0010 — xsl:~A-space requires `elements`"
                          (if (eq kind :strip) "strip" "preserve")))
    ;; An unprefixed name is in the xpath-default-namespace in scope:
    ;; §4.4.2 @matches-a-nametest `an element matches a NameTest if and only if the NameTest
    ;; would be true for the element as an XPath node test', and an XPath
    ;; name test's default element namespace is xpath-default-namespace
    ;; (§5.1.2) — NOT the xmlns= default (strip-space-018). SaxonJ-HE
    ;; 13.0 and XSLT30TS xpath-default-namespace-0201/0202 agree; the
    ;; XTSE0270 check (2026-09-19) is what exposed that it was ignored.
    (let ((default-ns (element-in-scope-default-namespace elem)))
      (loop for tok in (split-whitespace s)
            collect (let ((rule (parse-space-token kind tok bindings)))
                      (if (and (stringp (second rule)) (plusp (length (or default-ns ""))))
                          (list (first rule) (list :qname default-ns (second rule)) (third rule))
                          rule))))))

(defun %resolve-space-prefix (prefix bindings)
  "PREFIX (a string) resolved to a namespace URI against BINDINGS —
   ELEM's own in-scope namespaces, from ELEMENT-IN-SCOPE-NAMESPACES.
   XTSE0280 on failure — confirmed against strip-space-002's own
   assertion, In xsl:strip-space, prefix of nametest must be
   declared, not guessed by analogy: an XTSE0020 first guess (this
   file's code for an unbound accumulator-name prefix, the nearest
   sibling case) was WRONG, caught by that test expecting a specific
   code rather than merely an error."
  (or (cdr (assoc prefix bindings :test #'string=))
      (xslt-compile-error
        "XTSE0280 — xsl:strip-space/preserve-space `elements=` prefix ~s ~
         is not bound" prefix)))

(defun parse-space-token (kind tok bindings)
  ;; Q{uri}local (XPath 3.0 URI-qualified name) checked BEFORE any
  ;; colon logic: the URI inside the braces routinely contains its
  ;; own colon ("Q{http://...}local"), which would otherwise be
  ;; mistaken for the prefix separator.
  (if (and (>= (length tok) 2) (char= (char tok 0) #\Q) (char= (char tok 1) #\{))
      (let ((close (position #\} tok)))
        (unless close
          (xslt-compile-error
            "XTSE0010 — xsl:strip-space/preserve-space `elements=` token ~s ~
             has an unterminated Q{uri}local name" tok))
        ;; Q{uri}* is the namespace wildcard's EQName spelling (XPath 3.0
        ;; Wildcard: BracedURILiteral "*"), not a name whose local part
        ;; is `*' — which no element has, so it stripped nothing
        ;; (SaxonJ-HE 13.0: Q{urn:p}* strips the urn:p elements, Q{}*
        ;; the no-namespace ones; 2026-09-19).
        (if (string= (subseq tok (1+ close)) "*")
            (list kind (list :ns-wildcard (subseq tok 2 close)) 1)
            (list kind (list :qname (subseq tok 2 close) (subseq tok (1+ close))) 2)))
      (let ((colon (position #\: tok)))
        (cond
          ((equal tok "*") (list kind :any 0))
          ((null colon) (list kind tok 2))
          ;; ns:* — namespace wildcard
          ((and (= colon (- (length tok) 2))
                (char= (char tok (1- (length tok))) #\*))
           (list kind
                 (list :ns-wildcard
                       (%resolve-space-prefix (subseq tok 0 colon) bindings))
                 1))
          ;; *:local — any namespace, specific local name. The dual of
          ;; ns:* above, not a QName: "*" is never a real prefix to
          ;; resolve, so this must be checked before the generic
          ;; prefix:local fallthrough would try and fail to resolve
          ;; it. Reuses :WILDCARD-LOCAL, the tag NODE-TEST-MATCHES-P
          ;; already uses for the identical `*:name` shape in
          ;; ordinary node tests.
          ;;
          ;; Specificity 1, matching ns:* — NOT 2 (a full QName's
          ;; tier). XSLT's own pattern-priority rule for match=
          ;; treats one-wildcard-component names (prefix:* and
          ;; *:local alike) as one tier below an exact QName; this
          ;; file's 2/1/0 elements= scale is that same rule, rescaled,
          ;; so *:local belongs beside ns:* at 1, not beside an exact
          ;; name at 2.
          ((and colon (= colon 1) (char= (char tok 0) #\*))
           (list kind (list :wildcard-local (subseq tok 2)) 1))
          ;; prefix:local
          (t (list kind
                   (list :qname
                         (%resolve-space-prefix (subseq tok 0 colon) bindings)
                         (subseq tok (1+ colon)))
                   2))))))

(defun compile-global-decl (elem kind)
  "Compile a stylesheet-level xsl:variable or xsl:param whole:
   COMPILE-GLOBAL-DECL-HEADER, then its value at once.
   Returns `(:global KIND name source as-type)` — or, for a variable
   declared visibility=\"abstract\", `(:global KIND name source as-type
   NIL T)`: the seventh element says ABSTRACT (§3.5.3.2), a property of
   the declaration that travels with it into every package that merges
   it, so EVALUATE-GLOBALS never evaluates it and a reference raises
   XTDE3052. It lived nowhere but the declaring package's visibility
   table until 2026-09-26, and an override's clone shares that table, so
   the table could not tell the override from the abstract original
   (accept-040). Source is
   `(:xpath ir)` for select-form or `(:rtf body base-uri)` for body-form.
   AS-TYPE is the as= attribute (or NIL) — evaluate-globals applies
   sequence-constructor-as-sequence + coercion when present. The top-level
   walk calls the header itself and queues the value
   (SCHEDULE-DEFERRED-BODY)."
  (multiple-value-bind (global finish) (compile-global-decl-header elem kind)
    (funcall finish (list global))
    global))

(defun %runtime-required-param-p (elem kind)
  "Is ELEM a non-static xsl:param with required=\"yes\" — one whose
   absence EVALUATE-GLOBALS reports as XTDE0050 (XSLT 3.0 §9.5)?"
  (and (eq kind :param)
       (xsl-yes-p (attr-value elem nil "required"))
       (not (xsl-yes-p (attr-value elem nil "static")))))

(defun %compile-global-source (elem kind name select as-type)
  "The SOURCE of the global xsl:variable / xsl:param ELEM — what
   EVALUATE-GLOBALS evaluates: (:REQUIRED), (:XPATH IR), the zero-length
   string's form, or (:RTF BODY BASE-URI). COMPILE-GLOBAL-DECL-HEADER's
   deferred half, its own function since 2026-10-05 (the CC band)."
  (let ((body (compile-sequence-constructor elem)))
    (cond
      ;; A non-static required parameter has no default:
      ;; EVALUATE-GLOBALS raises XTDE0050 unless the caller
      ;; supplied it (a static one is decided earlier, in
      ;; STATIC-PARAMETER-BINDINGS).
      ((%runtime-required-param-p elem kind)
       (list :required (cl-xml-vocabularies/eqname:name-string name)))
      ((and select body)
       (xslt-compile-error
        "XTSE0620 — xsl:~A cannot have both select and a body (~A)"
        (ecase kind (:variable "variable") (:param "param"))
        (cl-xml-vocabularies/eqname:name-string name)))
      (select
       (let ((ir (compile-xpath select)))
         ;; XSLT 2.0 §2.9's discretion, in the REC's own words for the param
         ;; door: `<xsl:param name="p" as="xs:date" select="2"/> is an
         ;; error, but if the default value of the parameter is never
         ;; used, then the processor has discretion whether or not to
         ;; report the error'. The codes are the dynamic doors' own —
         ;; a global param's default is XTTE0590 in EVALUATE-GLOBALS.
         (%check-static-as-type
          ir as-type (ecase kind (:variable "XTTE0570") (:param "XTTE0590"))
          (format nil "global xsl:~a ~a"
                  (ecase kind (:variable "variable") (:param "param"))
                  (cl-xml-vocabularies/eqname:name-string name)))
         (list :xpath ir)))
      ;; §9.5: empty content with neither select nor as is the
      ;; zero-length string (%EMPTY-BINDING-ZERO-LENGTH-STRING).
      ((%empty-binding-zero-length-string select as-type body)
       (%empty-binding-zero-length-string select as-type body))
      ;; A temporary tree's document node has the base URI of its
      ;; variable-binding element (XSLT 3.0 §9.10) — the third element
      ;; EVALUATE-BINDING-SOURCE-RAW hands to EVALUATE-RTF, as a local
      ;; xsl:variable's already carried. Without it a GLOBAL's tree had no
      ;; base URI at all (SaxonJ-HE 13.0 answers the stylesheet's; probe
      ;; p37 b11/b12, 2026-09-24).
      (t (list :rtf body (element-static-base-uri elem))))))

(defun disqualified-binding-as (elem)
  "\"item()*\" when the variable-binding element ELEM — xsl:variable,
   xsl:param or xsl:with-param — builds NO implicit document node because
   its content includes a disqualifying element, else NIL; where
   XSLT-40-COMPILE-P only. spec:xslt-40#temporary-trees “Creating Implicit Document Nodes”:
   \"[Definition: The disqualifying elements are xsl:map, xsl:map-entry,
   xsl:array, xsl:array-member, and xsl:select. If a sequence constructor
   includes one of these elements, then construction of the implicit
   document node does not take place.]\" and spec:xslt-40#variable-values “Values of Variables and Parameters” Values of
   Variables and Parameters, the row `select absent, as absent, content
   includes a disqualifying element: Value is obtained by evaluating the
   sequence constructor' — the value an as=\"item()*\" binding has, so
   each binding's compiler takes this as its as= type when the element
   declares none (COMPILE-VARIABLE, COMPILE-TEMPLATE-PARAM,
   COMPILE-GLOBAL-DECL-HEADER, COMPILE-WITH-PARAMS). \"There is no
   disqualifying element among the element's children\" — children,
   not descendants. 2026-10-13 (P4)."
  (and (xslt-40-compile-p)
       (null (attr-value elem nil "as"))
       (null (attr-value elem nil "select"))
       (some (lambda (c)
               (and (eq (nav:node-type c) :element)
                    (some (lambda (local) (xsl-element-p c local))
                          '("map" "map-entry" "array" "array-member" "select"))))
             (nav:child-nodes elem))
       "item()*"))

(defun compile-global-decl-header (elem kind)
  "The DECLARATION of a stylesheet-level xsl:variable or xsl:param — its
   name, as= and abstractness — as the `(:global KIND name source as-type
   [NIL T])' list COMPILE-GLOBAL-DECL returns, with SOURCE NIL and the
   value returned as a closure: (values GLOBAL FINISH). (funcall FINISH
   TARGETS) compiles the select= or the content once and installs the
   source as the fourth element of each list in TARGETS.
   narrative/static-analysis-layer-2026-10, slice 3 stage B."
  (let* ((*compile-element* (if (eq (nav:node-type elem) :element)
                                elem *compile-element*))
         (compile-element *compile-element*)
         (name (resolve-variable-name
                 (or (attr-value elem nil "name")
                     (xslt-compile-error
                       "XTSE0010 — xsl:~A requires `name` at top level"
                       (ecase kind (:variable "variable") (:param "param"))))
                 elem))
         (select (attr-value elem nil "select"))
         (as-type (or (canonical-as-type (attr-value elem nil "as") elem)
                      (disqualified-binding-as elem))))
    ;; XTSE0020 — the sibling of the check in COMPILE-XSL-FUNCTION, and
    ;; contextual for the same reason: the schema permits `tunnel` on
    ;; any xsl:param, but a tunnel parameter is one passed to a TEMPLATE
    ;; (§10.1.3). A stylesheet parameter is supplied by the caller of the
    ;; transformation, not through a template's tunnel channel, so
    ;; tunnel="yes" is not a permitted value here. XSLT30TS error-0020i.
    (when (and (eq kind :param) (xsl-yes-p (attr-value elem nil "tunnel")))
      (xslt-compile-error
        "XTSE0020 — xsl:param tunnel=\"yes\" is not permitted on a ~
         stylesheet parameter ~a"
        (cl-xml-vocabularies/eqname:name-string name)))
    ;; (:global kind name source as-type [home abstract [as-plan]]): with an
    ;; as=, its plan eighth (internal record of 2026-12-16), which EVALUATE-GLOBALS' door reads
    ;; with no lookup by AS-TYPE; HOME is filled when a package merge
    ;; carries the global
    (let ((global (cond ((and (eq kind :variable)
                              (equal (attr-value elem nil "visibility") "abstract"))
                         (list :global kind name nil as-type nil t (declaration-as-plan as-type)))
                        (as-type
                         (list :global kind name nil as-type nil nil (declaration-as-plan as-type)))
                        (t (list :global kind name nil as-type))))
          ;; in scope within itself at 4.0, unless static
          ;; (GLOBAL-IN-OWN-SCOPE-P); asked here, where the declaration's
          ;; own version is in scope, not when FINISH runs
          (in-own-scope (and (xslt-40-compile-p)
                             (not (xsl-yes-p (attr-value elem nil "static")))))
          ;; a static declaration takes its static value at run time
          ;; (STATIC-GLOBAL-SOURCE-P; internal record of 2026-12-10, decision of 2026-12-10)
          (static (xsl-yes-p (attr-value elem nil "static"))))
      (values
        global
        (lambda (targets)
          (let* ((*compile-element* compile-element)
                 (source (%compile-global-source elem kind name select as-type)))
            (when in-own-scope (note-global-in-own-scope source))
            (when static (note-static-global source))
            (dolist (target targets)
              (setf (fourth target) source))))))))

(defun compile-global-context-item-decl (elem state)
  "xsl:global-context-item: record this declaration on STATE
   (COMPILE-STATE-GLOBAL-CONTEXT-ITEM-DECLS), one entry per element
   encountered — (as-string use-keyword module-marker elem). MODULE-
   MARKER is the current module's identity (COMPILE-STATE-INCLUDE-
   ANCESTRY's top, NIL for the root module), so FINALIZE-GLOBAL-
   CONTEXT-ITEM (called once, after every module has been walked) can
   tell 'two declarations in the SAME module' (always XTSE3087, even
   if identical — glob-cxt-item-004, measured) from 'declarations in
   DIFFERENT modules' (XTSE3087 only if they DISAGREE — 005/007).

   XTSE3089 (measured, -011) fires here, immediately: `as` and
   `use=\"absent\"` together are a static contradiction independent
   of any other declaration, so there is no reason to defer it to
   finalization."
  ;; trimmed BEFORE it is canonicalised (internal record of 2026-12-16), so the string kept is
  ;; the one CANONICAL-AS-TYPE made the plan for — the same text as
  ;; trimming after, since a written text has no blanks at its ends
  (let* ((as-s (canonical-as-type (let ((s (attr-value elem nil "as"))) (and s (xsl-trim s))) elem))
         (use-s (let ((s (attr-value elem nil "use"))) (and s (xsl-trim s))))
         ;; The OMITTED attribute is optional, not required: "If the
         ;; value optional is specified, or if the attribute is omitted,
         ;; or if the xsl:global-context-item element is omitted, then
         ;; there may or may not be a global context item." (Until
         ;; 2026-09-10 omitted read as :required — invisible while nothing
         ;; enforced presence, and wrong the moment a LIBRARY's
         ;; use="required" became the error it is, glob-cxt-item-009.)
         ;; Unlike xsl:context-item, whose omitted use= IS required.
         (use (cond ((null use-s) :optional)
                    ((equal use-s "required") :required)
                    ((equal use-s "optional") :optional)
                    ((equal use-s "absent") :absent)
                    (t (xslt-compile-error
                         "XTSE0020 — xsl:global-context-item/@use must ~
                          be required, optional, or absent, not ~s" use-s)))))
    (when (and as-s (eq use :absent))
      (xslt-compile-error
        "XTSE3089 — xsl:global-context-item must not have `as` when ~
         use=\"absent\""))
    (push (list as-s use (car (compile-state-include-ancestry state)) elem)
          (compile-state-global-context-item-decls state))))

(defun finalize-global-context-item (state)
  "Resolve STATE's accumulated xsl:global-context-item declarations
   (COMPILE-GLOBAL-CONTEXT-ITEM-DECL) into (values item-type use) for
   the compiled XSLT-STYLESHEET — (values nil :required) when the
   stylesheet never declares one, matching the spec's default.

   XTSE3087 (measured): more than one declaration sharing a MODULE-
   MARKER is always an error, even when textually identical
   (glob-cxt-item-004's own wording: 'more than one ... within a
   stylesheet module'); across DIFFERENT modules, only a genuine
   disagreement (different `as` or `use`) errors (005/007) — the
   'consistent' case that rule permits."
  (let ((decls (compile-state-global-context-item-decls state)))
    (if (null decls)
        ;; "if the xsl:global-context-item element is omitted, then there
        ;; may or may not be a global context item" — OPTIONAL. (It
        ;; answered :required until 2026-09-10; see the struct's initform
        ;; and %REFUSE-LIBRARY-GLOBAL-CONTEXT-ITEM for why that mattered.)
        (values nil :optional)
        (progn
          ;; Same-module duplicate check first: group by module-marker,
          ;; any group with >1 entry is an immediate XTSE3087.
          (let ((by-module (make-hash-table :test 'equal)))
            (dolist (d decls)
              (push d (gethash (third d) by-module)))
            (maphash (lambda (module group)
                       (declare (ignore module))
                       (when (> (length group) 1)
                         (xslt-compile-error
                           "XTSE3087 — more than one xsl:global-context-item ~
                            declaration within one stylesheet module")))
                     by-module))
          ;; Cross-module consistency: distinct (as . use) pairs (by
          ;; VALUE, so two modules writing the identical declaration are
          ;; consistent) — more than one distinct pair is XTSE3087.
          ;; "Consistent" (glob-cxt-item-008's description: "consistent
          ;; xsl:global-context-item declarations" across modules) is the
          ;; same TYPE, not the same spelling: 008's principal writes
          ;; `document-node(element(doc))` and its included module
          ;; ` document-node( element( doc ))`. Compared as strings with
          ;; EQUAL (until 2026-09-10) that was XTSE3087 — read for three
          ;; arcs as an order-sensitive case because the driver prints an
          ;; unexpected raise as ERR, which a FAIL-only filter drops.
          ;; SAME-SEQUENCE-TYPE-P compares the PARSED types, as the
          ;; override signature checks already do.
          (let ((distinct (remove-duplicates
                            (mapcar (lambda (d) (cons (first d) (second d))) decls)
                            ;; an omitted as= is its default, item() (XSLT
                            ;; 3.0 §3.5.6 Declaring the Global Context
                            ;; Item: `omitting an attribute is equivalent to
                            ;; specifying its default value explicitly');
                            ;; an omitted use= is already :OPTIONAL
                            ;; (internal record of 2026-12-05 C3)
                            :test (lambda (x y)
                                    (and (same-sequence-type-p (or (car x) "item()")
                                                               (or (car y) "item()"))
                                         (eq (cdr x) (cdr y)))))))
            (when (> (length distinct) 1)
              (xslt-compile-error
                "XTSE3087 — inconsistent xsl:global-context-item declarations ~
                 across stylesheet modules"))
            ;; the third value, the as= string, is what the global context
            ;; item is converted to (internal record of 2026-12-05 C4)
            (destructuring-bind (as-s . use) (first distinct)
              (values (and as-s (compile-item-type as-s (fourth (first decls))))
                      use
                      as-s)))))))

;;; ===================================================================
;;; Template compilation
;;; ===================================================================

(defun mode-name-key (resolved-name)
  "The dispatch key for a NAMED mode, from its resolved name.

   A keyword whose name always begins `Q{` — `Q{uri}local` as
   RESOLVE-COMPONENT-NAME spells a prefixed name, and `Q{}local` for
   an unprefixed one, which that function still returns verbatim (the
   naming truth table's open D residue). The point of the prefix is
   that no user mode can collide with the engine's own markers:
   before this, a mode literally named `DEFAULT` interned to :DEFAULT
   — the unnamed mode's marker — and its rules fired in the unnamed
   mode; the #all marker :ALL, added 2026-08-22, opened the same hole
   for a mode named `ALL`. Both leaked against Saxon in the review.
   `Q{` cannot spell a marker."
  ;; The interned name IS the key, so this is a pass-through kept for
  ;; the five call sites that read better naming what they build.
  ;;
  ;; What it used to do: INTERN the `Q{}local` string into KEYWORD, so
  ;; that a user mode could not collide with the :DEFAULT and :ALL
  ;; markers (a mode actually named `all` did, before 2026-08-22). A
  ;; mode name is now interned in its namespace's package, or the
  ;; no-namespace one — never in KEYWORD — so the collision is
  ;; impossible by construction rather than by a guard.
  (cl-xml-vocabularies/eqname:name-symbol resolved-name))

(defun note-mode-reference (key)
  "Record KEY in *MODE-REFERENCES* (when bound) and return it — the
   pass-through every site that turns a mode token into a dispatch key
   wraps its answer in, so the declared-modes check can enumerate what
   the package refers to. :ALL (\"a rule in every mode\") and :CURRENT
   (\"the mode already in force\") name no mode of their own."
  (when (and *mode-references* (not (member key '(:all :current))))
    (pushnew key (cdr *mode-references*)))
  key)

(defun note-template-reference (name with-params elem)
  "Record an xsl:call-template of NAME (with WITH-PARAMS, at ELEM) in
   *TEMPLATE-REFERENCES* (when bound), for CHECK-TEMPLATE-REFERENCES to
   judge once the named-template table is final; return NAME — the
   pass-through shape of NOTE-MODE-REFERENCE."
  (when *template-references*
    (push (list name with-params elem (bc-compile-p))
          (cdr *template-references*)))
  name)

(defvar *prolog-namespace-bindings* '()
  "The namespace declarations of the XPath 4.0 namespace prologs enclosing
   the IR being walked by NOTE-FUNCTION-REFERENCES and
   NOTE-PREFIX-REFERENCES, innermost first: the parser stamps a prolog as
   (:in-scope-namespaces BINDINGS IR) (CL-XML-VOCABULARIES/PARSER::%XPATH-
   NAMESPACE-PROLOG), and a prefix it binds is the expression's own, which
   the checks against *COMPILE-ELEMENT* cannot see (2026-10-18, XSLT 4.0
   seqtor-140).")

(defun %prolog-prefix-uri (prefix)
  "The URI an enclosing XPath 4.0 namespace prolog binds PREFIX to, or NIL
   when none binds it or one undeclares it (a zero-length URI)."
  (let ((u (and (stringp prefix)
                (cdr (assoc prefix *prolog-namespace-bindings* :test #'string=)))))
    (and u (plusp (length u)) u)))


(defun %ir-prolog-bindings (ir)
  "The bindings of the XPath 4.0 namespace prolog stamped on IR, a parse's
   result: (:in-scope-namespaces BINDINGS …) outermost, or NIL."
  (and (consp ir) (eq (car ir) :in-scope-namespaces) (second ir)))

(defun %prolog-resolved-function-name (name)
  "NAME, a (:qfunc PREFIX LOCAL …) function name, with a PREFIX an enclosing
   namespace prolog binds resolved to (:uri U) — the check against
   *COMPILE-ELEMENT* cannot see it (XSLT 4.0 seqtor-140)."
  (let ((u (%prolog-prefix-uri (second name))))
    (if u (list* :qfunc (list :uri u) (cddr name)) name)))
(defun note-function-references (ir)
  "Record in *FUNCTION-REFERENCES* (when bound, an element is being
   compiled, and not under XSLT 1.0 behavior) every call whose name is
   a `(:qfunc prefix local)' — a prefixed or Q{}-qualified name — and
   every `(:named-fn-ref (:qfunc …) arity)' in IR, with the arity the
   call supplies (placeholders count: `f:g(?, 1)' is f:g#2). Returns
   IR, so a parse can be wrapped in it. An UNPREFIXED name is in the
   default function namespace — in XSLT always the standard one — and
   is recorded as `(:qfunc (:uri fn-namespace) local)' since slice 4
   (narrative/static-analysis-layer-2026-10): until then it was not this
   check's subject, and `map:for-each-entry' or `deep-equal2()' compiled
   clean wherever nothing evaluated it. The prefixes of NAMES (not calls)
   are NOTE-PREFIX-REFERENCES', walked from here."
  (when (and *function-references* *compile-element* (not (bc-compile-p)))
    (labels ((note (name arity)
               (push (list (%prolog-resolved-function-name name) arity *compile-element*)
                     (cdr *function-references*)))
             ;; …marked :UNPREFIXED, for CHECK-FUNCTION-REFERENCES to ask
             ;; for a no-namespace stylesheet function first (XSLT 4.0)
             (default-ns (local)
               (list :qfunc (list :uri "http://www.w3.org/2005/xpath-functions") local
                     :unprefixed))
             (walk (x)
               (when (consp x)
                 (cond
                   ((eq (car x) :qfunc) nil)
                   ;; The (:call NAME . ARGS) head (2026-09-17): a
                   ;; prefixed NAME is a reference; the arguments are
                   ;; walked. So, since slice 4, is an unprefixed one.
                   ((eq (car x) :call)
                    (cond ((and (consp (second x)) (eq (car (second x)) :qfunc))
                           (note (second x) (length (cddr x))))
                          ((stringp (second x))
                           (note (default-ns (second x)) (length (cddr x)))))
                    (walk-list (cddr x)))
                   ((and (eq (car x) :named-fn-ref) (stringp (second x)))
                    (note (default-ns (second x)) (third x)))
                   ((and (consp (car x)) (eq (caar x) :qfunc))
                    (note (car x) (length (cdr x)))
                    (walk-list (cdr x)))
                   ((and (eq (car x) :named-fn-ref)
                         (consp (second x)) (eq (car (second x)) :qfunc))
                    (note (second x) (third x)))
                   (t (walk-list x)))))
             (walk-list (x)
               (loop for cell on x
                     while (consp cell)
                     do (walk (car cell)))))
      ;; an XPath 4.0 namespace prolog stamps the WHOLE parse, outermost
      (let ((*prolog-namespace-bindings* (%ir-prolog-bindings ir)))
        (walk ir)
        (note-prefix-references ir))))
  ir)

(defun note-kind-test-type (x)
  "When X is an element or attribute test naming a TypeName —
   `element(*, my:percentage)', IR (:KIND-TEST :ELEMENT NAME TYPE) with
   TYPE (:QNAME P L) or, already resolved by the compile, (:QNAME-URI U L)
   — record the type in *TYPE-REFERENCES* for CHECK-TYPE-REFERENCES,
   marked :KIND-TEST. XPath 3.1 §2.5.5.3: the TypeName \"must be the name
   of a type defined in the in-scope schema types\", else XPST0008. Until
   2026-10-06 only atomic type names were recorded, so an unknown one here
   surfaced at run time as a type mismatch (XSLT30TS context-item-903,
   XTTE0590)."
  (let ((type (and (consp x) (eq (car x) :kind-test)
                   (member (second x) '(:element :attribute))
                   (fourth x))))
    (when (and *type-references* (consp type) (stringp (third type)))
      (case (car type)
        (:qname (push (list (second type) (third type) *compile-element* :kind-test)
                      (cdr *type-references*)))
        (:qname-uri (push (list (list :uri (second type)) (third type) *compile-element* :kind-test)
                          (cdr *type-references*)))))))

(defun note-prefix-reference (prefix)
  "Record PREFIX, used at *COMPILE-ELEMENT*, in *PREFIX-REFERENCES* (when
   bound) for CHECK-PREFIX-REFERENCES. NOTE-PREFIX-REFERENCES' recorder."
  (when (and *prefix-references* (stringp prefix) (plusp (length prefix))
             (not (%prolog-prefix-uri prefix)))
    (push (cons prefix *compile-element*) (cdr *prefix-references*))))

(defun note-atomic-type-reference (x kind)
  "When X is an (:ATOMIC-TYPE PREFIX LOCAL) — PREFIX a string or (:URI U)
   — record its prefix and, in *TYPE-REFERENCES* (when bound), the type as
   (PREFIX LOCAL ELEMENT [KIND]) for CHECK-TYPE-REFERENCES. KIND is NIL for
   a SequenceType name, :CAST for a cast or castable target (2026-10-08:
   the cast door answers its own code). Split out of
   NOTE-PREFIX-REFERENCES."
  (when (and (consp x) (eq (car x) :atomic-type))
    (note-prefix-reference (second x))
    (when (and *type-references* (stringp (third x))
               (or (stringp (second x))
                   (and (consp (second x)) (eq (car (second x)) :uri))))
      (push (list* (let ((u (%prolog-prefix-uri (second x)))) (if u (list :uri u) (second x)))
                   (third x) *compile-element* (and kind (list kind)))
            (cdr *type-references*)))))

(defun note-prefix-references (ir)
  "Record in *PREFIX-REFERENCES* (when bound) the prefix of every ATOMIC
   TYPE name in IR — `cast as p:t', `instance of p:t' — and in
   *TYPE-REFERENCES* the type itself, prefixed or already Q{uri}local (an
   as= reaches COMPILE-ITEM-TYPE canonicalised; context-item-902) — a cast
   or castable target marked :CAST, since 2026-10-08: it is judged by the
   cast door, whose code is not SequenceType's (CHECK-TYPE-REFERENCES).

   And the prefix of every NAME TEST — a name or kind test's name
   (:qname p _) and an axis's `p:*' node test (AXIS (:namespace \"p\")).
   (:namespace \"gml\") standing ALONE is the namespace AXIS step
   `namespace::gml', whose name is a namespace node's prefix, not a
   prefixed name: noting it rejected accessor-050..064 and
   snapshot-0101a..f (survey, f063697f).

   Name tests were left out from bc5377e6 to 2026-10-05 because
   evaluation resolves a name test's prefix at the step's context node
   (the SOURCE), and engine-gap gap101 read `/a/@xl:type' with xl declared
   only there. XPath's static context is the stylesheet's alone, and David
   Hart chose the strict reading (error-XPST0081b/c/d are static errors);
   gap101's cell now names the attribute `Q{urn:xl}type'."
  (labels ((note (prefix) (note-prefix-reference prefix))
           (axis-wildcard-prefix (x)
             (and (member (car x) '(:child :descendant :descendant-or-self
                                    :self :parent :ancestor :ancestor-or-self
                                    :following :following-sibling
                                    :preceding :preceding-sibling :attribute
                                    :item))
                  (consp (second x))
                  (eq (car (second x)) :namespace)
                  (second (second x))))
           (walk (x)
             (when (consp x)
               (cond
                 ;; a function name: CHECK-FUNCTION-REFERENCES' own
                 ((eq (car x) :qfunc) nil)
                 ((eq (car x) :qname) (note (second x)))
                 ;; a variable reference `$p:l' the parser left lexical: its prefix
                 ;; too, so `$err:code' with err bound to nothing is XPST0081 here,
                 ;; inside xsl:catch or not, executed or not — until internal record of 2026-12-07
                 ;; (decision of 2026-12-06) the evaluator resolved it through XPath's
                 ;; predeclared err, which a stylesheet's static context does not
                 ;; have; a URIQualifiedName `$Q{uri}l' has no prefix
                 ((and (eq (car x) :variable) (stringp (second x)) (null (cddr x)))
                  (let ((colon (position #\: (second x))))
                    (when (and colon (plusp colon) (not (%eqname-spelling-p (second x))))
                      (note (subseq (second x) 0 colon)))))
                 ((eq (car x) :atomic-type) (note-atomic-type-reference x nil))
                 ;; a cast/castable target, (:single-type (:atomic-type ..) [:optional])
                 ((eq (car x) :single-type) (note-atomic-type-reference (second x) :cast))
                 (t (note-kind-test-type x)
                    (let ((p (axis-wildcard-prefix x)))
                      (when p (note p)))
                    (loop for cell on x
                          while (consp cell)
                          do (walk (car cell))))))))
    (walk ir)))

(defun imported-schema-type-p (state uri local &optional elem)
  "Does an imported schema of STATE declare a type named (URI, LOCAL)?
   Every such type has a constructor function of the same name and
   arity 1 in the static context —
   spec:xpath-31#id-constructor-functions (implements) “For every simple type in the in-scope schema types (except xs:NOTATION and xs:anyAtomicType, and xs:anySimpleType, which are not instantiable), a constructor function is implicitly defined.”
   — which the static function check must therefore count as
   available (gap100's `s:media('s:mp3')' was refused on the check's
   first cold run). The vocabularies are the package's
   imported-schemas at the end of the walk — since XSLT 4.0's schema roles
   (internal record of 2026-10-29), those of the effective role at ELEM, the referencing
   element (ELEMENT-IN-SCOPE-SCHEMAS): β:type outside role β names nothing
   (import-schema-216)."
  (loop for vocab in (element-in-scope-schemas elem state)
        thereis (and (equal (xsd:xsd-vocabulary-uri vocab) uri)
                     (xsd:find-type (xsd:xsd-vocabulary-registry vocab)
                                    (xsd:make-qname uri local)))))

(defun %predeclared-prefix-uri (prefix)
  "The URI PREFIX denotes in a stylesheet when the element binds nothing:
   only `xml', which Namespaces in XML binds everywhere. XSLT predeclares
   nothing else.
   spec:xslt-30#static-context (implements) “are the namespace declarations that are in scope for the containing element”

   Until 2026-10-05 this was the engine's RUN-TIME fallback (the
   navigator's xs/fn/map/math/array/err table and the xs/xsd designator),
   so `xs:integer' with no xmlns:xs compiled, as XQuery's predeclared
   prefixes would allow and XSLT does not. David Hart chose the strict
   reading: behave as a conforming implementation does. Plain XPath and
   XQuery evaluation keep that fallback; this answers for stylesheets."
  (and (equal prefix "xml") "http://www.w3.org/XML/1998/namespace"))

(defun xsl-original-function-in-scope-p (elem)
  "Is a static call to xsl:original, made at the stylesheet element ELEM,
   inside a stylesheet function that is a child of xsl:override — the one
   place its signature is statically known? XSLT 3.0 §3.5.3.4 Referring
   to Overridden Components: `Within a stylesheet function appearing as a
   child of xsl:override, the static context for contained XPath
   expressions (other than static expressions) is augmented as follows:
   the statically known function signatures includes a mapping from the
   name xsl:original to the signature of the overridden function'.
   Elsewhere the name is no function at all, so the call is XPST0017 like
   any unknown one; until 2026-10-12 it was exempt wherever it stood
   (XSLT 4.0 corpus override-f-916, a version=\"3.0\" package, where it
   appears in an uncalled function outside xsl:override). An ELEM of NIL
   (a reference the walk could not place) is not judged."
  (or (null elem)
      (let ((fn (loop for n = elem then (nav:parent-node n)
                      while (and n (eq (nav:node-type n) :element))
                      when (xsl-element-p n "function") return n)))
        (and fn
             (let ((parent (nav:parent-node fn)))
               (and parent (eq (nav:node-type parent) :element)
                    (xsl-element-p parent "override")))))))

(defun check-xsl-original-function-reference (elem arity)
  "A static call or named reference to xsl:original at ARITY, made at the
   stylesheet element ELEM: XPST0017 outside a stylesheet function that is a
   child of xsl:override (XSL-ORIGINAL-FUNCTION-IN-SCOPE-P), and inside one
   XTSE3075 when the function it overrides is abstract
   (REFUSE-ORIGINAL-OF-ABSTRACT; internal record of 2026-12-06). CHECK-FUNCTION-REFERENCES' one
   clause for the name."
  (if (xsl-original-function-in-scope-p elem)
      (refuse-original-of-abstract elem (format nil "xsl:original#~d" arity))
      (xslt-compile-error
       "XPST0017 — xsl:original#~d is called outside a stylesheet function ~
        that is a child of xsl:override (XSLT 3.0 §3.5.3.4)"
       arity)))

(defun check-function-references (state)
  "XPST0017 for a call to a function that is not available, and XPST0081
   for one whose prefix is bound to nothing, judged once the whole
   package is walked (an xsl:function may be declared after its first
   call, and a used package's functions arrive through xsl:use-package).
   spec:xslt-30#calling-extension-functions (implements) “When XSLT 1.0 behavior is not enabled, this is a static error [ERR XPST0017] XP30.”
   — `this' being XTDE1425's subject, `to evaluate an extension
   function call if no implementation of the extension function is
   available'. Until 2026-09-06 this engine had no static pass at all,
   so `match=\"*[f:special(.)]\"' with f:special undeclared compiled and
   ran (XSLT30TS match-040, which expects XPST0017 or XTSE0340).

   Available means: an xsl:function of that name and arity in the
   package (its own or accepted), or a function the engine resolves
   through the named-function-reference door — the same door
   fn:function-lookup uses. Since slice 4 (2026-10-04) that door is also
   the oracle for the STANDARD namespaces (F&O, math, map, array, xs:):
   it resolves 325 of the 326 F&O 3.1 signatures the spec extraction
   lists (the 326th, fn:median#1, is a worked example in the spec text)
   and every XSLT-defined function, which the 2026-09-06 exemption was
   waiting for. Only xsl: (xsl:original) and err: stay outside it
   (+STATIC-CONTEXT-FUNCTION-NAMESPACES+'s remaining reason). A prefix
   bound to nothing is XPST0081, raised here: the expression did not
   raise it itself, as this docstring once assumed."
  (let ((available (make-hash-table :test 'equal)))
    (flet ((engine-resolves-p (uri local arity)
             (let ((key (list uri local arity)))
               (multiple-value-bind (answer found) (gethash key available)
                 (if found
                     answer
                     (setf (gethash key available)
                           (handler-case
                               (and (cl-xml-vocabularies/eval::eval-named-fn-ref
                                     (list :named-fn-ref
                                           (list :qfunc (list :uri uri) local)
                                           arity)
                                     (cl-xml-vocabularies/eval:make-environment))
                                    t)
                             (error () nil))))))))
      (dolist (ref (cdr *function-references*))
        (destructuring-bind (name arity elem) ref
          (let* ((prefix (second name))
                 (local (third name))
                 (uri (if (consp prefix)
                          (second prefix)
                          (or (lookup-static-namespace-for-prefix elem prefix)
                              (%predeclared-prefix-uri prefix))))
                 (*compile-element* elem))
            (cond
              ((null uri)
               (xslt-compile-error
                "XPST0081 — ~a:~a: the prefix ~a is not bound to a namespace"
                prefix local prefix))
              ((and (string= uri "http://www.w3.org/1999/XSL/Transform")
                    (string= local "original"))
               (check-xsl-original-function-reference elem arity))
              ((and (not (member uri '("http://www.w3.org/1999/XSL/Transform"
                                       "http://www.w3.org/2005/xqt-errors")
                                 :test #'string=))
                    ;; A constructor function for an imported schema's
                    ;; atomic type — `s:media('s:mp3')' (gap100, red on
                    ;; the first cold run of this check).
                    (not (and (= arity 1)
                              (imported-schema-type-p state uri local elem)))
                    (not (gethash (cl-xml-vocabularies/eqname:function-key
                                   (resolve-component-name
                                    (format nil "Q{~a}~a" uri local) elem)
                                   arity)
                                  (compile-state-user-functions state)))
                    ;; An UNPREFIXED name is a no-namespace stylesheet
                    ;; function's before it is the standard namespace's:
                    ;; spec:xslt-40#xsl-function-name “Function Name and Arity”, `A function call using an
                    ;; unprefixed function name is resolved to a
                    ;; no-namespace function name in preference to a
                    ;; function in the default function namespace'
                    ;; (array-001, function-40-014..021; X41c)
                    (not (and (eq (fourth name) :unprefixed)
                              (gethash (cl-xml-vocabularies/eqname:function-key
                                        (cl-xml-vocabularies/eqname:name-symbol local)
                                        arity)
                                       (compile-state-user-functions state))))
                    (not (engine-resolves-p uri local arity)))
               (xslt-compile-error
                "XPST0017 — ~a#~d (Q{~a}~a): no function with this name and arity ~
                 is available; a call to an unavailable function is a ~
                 static error unless XSLT 1.0 behavior is enabled (XSLT 3.0 §24.1.2)"
                (if (consp prefix) local (format nil "~a:~a" prefix local))
                arity uri local)))))))))

(defun check-constructor-homonyms (state)
  "XTSE0770 for a stylesheet function of STATE's package — its own
   declaration, an overriding one, or one accepted from a used package —
   whose name is a user-defined atomic or plain union type's in the
   package's imported schema components and whose arity range takes in 1,
   the constructor function's arity —
   spec:xslt-40#function-overriding-within-package (implements) “for a package to contain an xsl:function declaration F that is not eclipsed by another xsl:function declaration, if its name and arity range conflict with a constructor function in the static context.”
   — a static error the sentence refers to the function-conflict error
   for, which the error list gives as XTSE0770 (the sentence's own
   reference spells it with a DE, a code the list does not have). Judged
   on the finished table, so an
   eclipsed declaration is not there and a function accepted as hidden
   never arrived. XSLT 3.0 says nothing of the meeting; decision of 2026-12-05
   (internal record of 2026-12-05 C6) makes it the error under XSLT 3.0 too, and for an
   accepted function, a component of this package as a declaration is.
   Until then the stylesheet function silently took the call
   (internal record of 2026-12-05's X7, X8, X9)."
  (let ((schemas (compile-state-imported-schemas state))
        (seen '()))
    (when schemas
      (maphash (lambda (key fn)
                 (when (and (consp key) (eql (cdr key) 1) (not (member fn seen :test #'eq)))
                   (push fn seen)
                   (let* ((name (xslt-function-name fn))
                          (uri (cl-xml-vocabularies/eqname:name-uri name))
                          (local (symbol-name name)))
                     (when (some (lambda (vocabulary)
                                   (and (equal (xsd:xsd-vocabulary-uri vocabulary) uri)
                                        (let ((type (gethash local (xsd::xsd-vocabulary-simple-types vocabulary))))
                                          (and type
                                               (member (xsd::xsd-vocab-type-variety type)
                                                       '(:simple-atomic :simple-union))))))
                                 schemas)
                       (xslt-compile-error
                        "XTSE0770 — the stylesheet function ~a#1 has the name and arity of the constructor function of the schema type ~a imported into this package"
                        (message-component-name name) (message-component-name name))))))
               (compile-state-user-functions state)))))

(defun check-prefix-references ()
  "XPST0081 for every prefix in *PREFIX-REFERENCES* that its element does
   not bind — XPath 3.1 §2.2.1's \"namespace prefix ... not defined in the
   static context\", raised whether or not the expression is evaluated."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (ref (reverse (cdr *prefix-references*)))
      (destructuring-bind (prefix . elem) ref
        (let ((key (cons prefix elem)))
          (unless (gethash key seen)
            (setf (gethash key seen) t)
            (unless (or (lookup-static-namespace-for-prefix elem prefix)
                        (%predeclared-prefix-uri prefix))
              (let ((*compile-element* elem))
                (xslt-compile-error
                 "XPST0081 — the prefix ~a is not bound to a namespace" prefix)))))))))

(defun type-reference-error-code (kind)
  "The code CHECK-TYPE-REFERENCES refuses an unknown type name under, by
   the KIND of reference that named it: a cast or castable target
   (:CAST) is XQST0052, XPath 3.1 §3.14.2 Cast — \"The SimpleTypeName must
   be the name of a type defined in the in-scope schema types, and it must
   be a simple type\"; an element or attribute test's TypeName (:KIND-TEST)
   is XPST0008, XPath 3.1 §2.5.5.3; any other SequenceType name is XPST0051,
   XPath 3.1 §2.5.5.2.

   UNDER 4.0 a cast target that names nothing is XPST0051 (internal record of 2026-11-25,
   decision of 2026-11-25; internal record of 2026-11-23's split, RESOLVE-CAST-TARGET-TYPE):
   spec:xpath-40#id-matching-item “Item Types” `If the name cannot be
   resolved to a type, a static error is raised [err:XPST0051]', where
   spec:xpath-40#id-cast “Cast” keeps XQST0052 for a type that is not
   simple. The names refused here are in no XSD namespace and no imported
   schema declares them, so they name nothing; xs:untyped and xs:anyType
   go to the cast door (JUDGE-XSD-TYPE-REFERENCE), XQST0052 there. XSLT 4.0
   defines no code of its own for a cast target."
  (case kind
    (:cast (if (eq ck:*language-version* :4.0) "XPST0051" "XQST0052"))
    (:kind-test "XPST0008")
    (t "XPST0051")))

(defun judge-xsd-type-reference (prefix local kind)
  "Refuse at compile time an xs: type name evaluation would refuse, BY THE
   DOOR evaluation refuses it at, so the static answer is the run-time one:
   a cast or castable target (:CAST) through EVAL::EXTRACT-SINGLE-TYPE —
   XQST0052 for a name that is no simple type (XPath 3.1 §3.14.2 Cast),
   XPST0080 for xs:NOTATION, xs:anySimpleType, xs:anyAtomicType — and any
   other name through EVAL::RESOLVE-ATOMIC-TYPE-KEYWORD, XPST0051. The
   door's own static error, translated with the element's location under
   its own code — not a catch-all. Expects the prefix bound to XSD in
   NAV:*STATIC-NAMESPACE-BINDINGS*."
  (handler-case
      (if (eq kind :cast)
          (cl-xml-vocabularies/eval::extract-single-type
           (list :single-type (list :atomic-type prefix local)))
          (cl-xml-vocabularies/eval::resolve-atomic-type-keyword prefix local))
    (cl-xml-vocabularies/eval:xpath-static-error (c)
      (xslt-compile-error "~a — ~a"
                          (if (eq kind :cast)
                              (symbol-name (cl-xml-vocabularies/eval:xpath-error-code c))
                              (type-reference-error-code kind))
                          c))))

(defun check-type-references (state)
  "XPST0051 for every xs: atomic type name in *TYPE-REFERENCES* that names
   no atomic type, judged by the run-time resolver itself
   (XEVAL::RESOLVE-ATOMIC-TYPE-KEYWORD, under a static context binding the
   prefix as the element does) so the static answer is the one evaluation
   gives: xs:anyType, xs:untyped, xs:anySimpleType and unknown xs: names
   refuse; xs:integer, xs:numeric, xs:error, list types resolve. A name in
   any OTHER namespace is a type only if an imported schema declares it
   (IMPORTED-SCHEMA-TYPE-P: the package's imported schemas at the end of
   the walk, the set evaluation reads) — `my:percentage' with no schema
   for its namespace is XPST0051 (context-item-902).

   A reference marked :KIND-TEST (NOTE-KIND-TEST-TYPE: the TypeName of an
   element or attribute test) is XPST0008 instead, XPath 3.1 §2.5.5.3's
   code (context-item-903), and an xs: name there is left alone: any
   built-in type may stand in an element test, xs:anyType and xs:untyped
   included, which the atomic resolver refuses.

   A reference marked :CAST (a cast or castable target) is judged by the
   cast door itself, EVAL::EXTRACT-SINGLE-TYPE, and answers its codes:
   XQST0052 for a name that is no simple type, XPST0080 for xs:NOTATION,
   xs:anySimpleType, xs:anyAtomicType (JUDGE-XSD-TYPE-REFERENCE). Until
   2026-10-08 it was judged as a SequenceType and refused XPST0051 —
   `3 cast as xs:anyType' (type-0164, which accepts either)."
  (let ((seen (make-hash-table :test 'equal))
        (xsd "http://www.w3.org/2001/XMLSchema"))
    (dolist (ref (reverse (cdr *type-references*)))
      (destructuring-bind (prefix local elem &optional kind) ref
        (let ((uri (if (consp prefix)
                       (second prefix)        ; (:uri U): Q{U}local
                       (or (lookup-static-namespace-for-prefix elem prefix)
                           (%predeclared-prefix-uri prefix))))
              (prefix (if (consp prefix) "xs" prefix))
              ;; …and the effective schema role, which decides what an
              ;; imported name means (internal record of 2026-10-29): NIL outside every role
              (role (element-effective-schema-role elem state)))
          (unless (or (null uri) (gethash (list uri local kind role) seen)
                      (and (eq kind :kind-test) (equal uri xsd)))
            (setf (gethash (list uri local kind role) seen) t)
            (let ((*compile-element* elem))
              (if (equal uri xsd)
                  (let ((nav:*static-namespace-bindings* (list (cons prefix xsd))))
                    (judge-xsd-type-reference prefix local kind))
                  (unless (imported-schema-type-p state uri local elem)
                    (xslt-compile-error
                     "~a — Q{~a}~a is no type in the in-scope schema types"
                     (type-reference-error-code kind) uri local))))))))))

(defun check-template-references (state)
  "Every xsl:call-template in *TEMPLATE-REFERENCES*, judged against the
   FINAL named-template table — the one EXEC-CALL-TEMPLATE reads at run
   time, so the two cannot disagree about what exists.

   XTSE0650: no named template of that name. Then, for a template that
   exists, XTSE0690 (a required non-tunnel parameter no xsl:with-param
   supplies) and XTSE0680 (a non-tunnel xsl:with-param naming no
   non-tunnel parameter of the template, unless XSLT 1.0 behavior is
   enabled at the call). xsl:original is resolved by the running
   override, not by name, and is left to EXEC-CALL-TEMPLATE.
   spec:xslt-30#err-XTSE0650 (implements) “whose name attribute does not match the name attribute of any named template visible in the containing package”
   spec:xslt-30#err-XTSE0690 (implements) “that has no non-tunnel xsl:with-param child element whose name attribute equals P”
   spec:xslt-30#err-XTSE0680 (implements) “to pass a non-tunnel parameter named x to a template that does not have a non-tunnel template parameter named x”"
  (let ((named (compile-state-named state)))
    (dolist (ref (reverse (cdr *template-references*)))
      (destructuring-bind (name with-params elem bc-p) ref
        (when (eq name +xsl-original-name+)
          (refuse-original-of-abstract elem "xsl:call-template"))
        (unless (eq name +xsl-original-name+)
          (let ((*compile-element* elem)
                (tmpl (gethash name named))
                (label (cl-xml-vocabularies/eqname:name-string name)))
            (unless tmpl
              (xslt-compile-error
               "XTSE0650 — xsl:call-template: no template named ~A" label))
            ;; WHEN, not a fall-through: under *STATIC-ERROR-POLICY* :ALL
            ;; the XTSE0650 above is recorded and the walk continues
            (when tmpl
              (let ((supplied (loop for (wp-name nil tunnel-p) in with-params
                                    unless tunnel-p
                                      collect (xeval:name-symbol wp-name)))
                    (declared (loop for (nil p-name nil required nil tunnel-p)
                                      in (xslt-template-params tmpl)
                                    unless tunnel-p
                                      collect (cons (xeval:name-symbol p-name) required))))
                (loop for (p-name . required) in declared
                      when (and required (not (member p-name supplied)))
                        do (xslt-compile-error
                            "XTSE0690 — xsl:call-template ~A: required parameter ~A ~
                             is not supplied" label p-name))
                (unless bc-p
                  (dolist (s supplied)
                    (unless (assoc s declared)
                      (xslt-compile-error
                       "XTSE0680 — xsl:call-template ~A: xsl:with-param ~A names no ~
                        non-tunnel parameter of the template" label s))))))))))))

(defun ir-variable-reference-names (form)
  "Every name FORM references as `(:variable NAME)' with NAME a symbol —
   every cons walked, cars AND cdrs, so a reference spliced into a dotted
   map entry is still seen, and a compiled pattern through the IR it was
   compiled from (PATTERN-STATIC-IR). A candidate too many is only asked
   (by CHECK-VARIABLE-REFERENCES' shadow-aware judge), never reported."
  (let ((names '()))
    (labels ((walk (x)
               (if (consp x)
                   (progn
                     (when (and (eq (car x) :variable)
                                (second x)
                                (symbolp (second x))
                                (consp (cdr x))
                                (null (cddr x)))
                       (pushnew (second x) names :test #'eq))
                     (walk (car x))
                     (walk (cdr x)))
                   (let ((ir (pattern-static-ir x)))
                     (when ir (walk ir))))))
      (walk form))
    names))

(defun note-declaration-scope (form what &optional shadow)
  "File FORM — a compiled pattern, or the IR of an expression or a
   sequence constructor — written on a DECLARATION in
   *DECLARATION-PATTERNS* under WHAT (how the XPST0008 names it), with
   SHADOW the names the declaration binds around it, for
   CHECK-VARIABLE-REFERENCES to judge against the globals alone."
  (when (and form *declaration-patterns*)
    (push (list form what shadow) (cdr *declaration-patterns*))))

(defun compile-declaration-pattern (string what)
  "COMPILE-PATTERN for a pattern written on a declaration, filed in
   *DECLARATION-PATTERNS* (NOTE-DECLARATION-SCOPE) under WHAT for
   CHECK-VARIABLE-REFERENCES."
  (let ((pattern (compile-pattern string)))
    (note-declaration-scope pattern (format nil "the pattern of ~a" what))
    pattern))

(defun compile-state-all-templates (state)
  "Every template STATE holds, once: the rules, and the named table's
   entries (a value there may be one template or a list of them)."
  (let ((templates (copy-list (compile-state-templates state))))
    (loop for v being the hash-values of (compile-state-named state)
          do (dolist (tm (if (listp v) v (list v)))
               (when (xslt-template-p tm) (pushnew tm templates :test #'eq))))
    templates))

(defun compile-state-all-functions (state)
  "Every xsl:function STATE holds, once — the table files each under
   more than one key."
  (let ((fns '()))
    (loop for fn being the hash-values of (compile-state-user-functions state)
          when (xslt-function-p fn) do (pushnew fn fns :test #'eq))
    fns))

(defun %prefixed-variable-references (form)
  "Every PREFIXED variable reference FORM leaves as a string —
   `(:variable \"p:local\")' — as (STRING PREFIX LOCAL BINDINGS RESERVED
   IN-CATCH), BINDINGS the innermost `(:in-scope-namespaces BINDINGS …)' stamp
   around it, the static context the compiler wrapped the expression in.
   RESERVED is true for the err: and xsl: names (`$err:code', `$xsl:original'),
   which xsl:catch and xsl:override bind, not a declaration: only their
   prefix is judged (internal record of 2026-12-06, decision of 2026-12-06; until then they were left
   out, so `$err:code' with err bound to nothing compiled in a
   declaration's pattern). IN-CATCH is true for a reference inside an
   xsl:catch clause's body — `(:catch patterns body)' of a `(:try body
   catches rollback-p)' — where xsl:catch's variables are in scope
   (CATCH-VARIABLE-LOCALS; internal record of 2026-12-07, decision of 2026-12-07): :XSLT-40 where the clause
   declares XSLT 4.0's three too, `(:catch patterns body :xslt-40)' (internal record of 2026-12-07,
   decision of 2026-12-07), T otherwise."
  (let ((refs '()))
    (labels ((walk (x bindings in-catch)
               (when (consp x)
                 (cond
                   ((and (eq (car x) :in-scope-namespaces) (listp (second x)))
                    (walk (cddr x) (second x) in-catch))
                   ((and (eq (car x) :variable)
                         (stringp (second x))
                         (consp (cdr x))
                         (null (cddr x)))
                    (let* ((s (second x)) (colon (position #\: s)))
                      (when (and colon (plusp colon))
                        (let ((prefix (subseq s 0 colon)))
                          (push (list s prefix (subseq s (1+ colon)) bindings
                                      (and (member prefix '("err" "xsl") :test #'string=) t)
                                      in-catch)
                                refs)))))
                   ((and (eq (car x) :try) (consp (cdr x)) (listp (third x))
                         (every (lambda (c) (and (consp c) (eq (car c) :catch))) (third x)))
                    (walk (second x) bindings in-catch)
                    (dolist (c (third x))
                      (walk (third c) bindings (if (eq (fourth c) :xslt-40) :xslt-40 t)))
                    (walk (cdddr x) bindings in-catch))
                   (t (walk (car x) bindings in-catch)
                      (walk (cdr x) bindings in-catch))))))
      (walk form '() nil))
    refs))

(defun %tree-count (tree item)
  "How many times ITEM (EQUAL) occurs as a leaf or subtree of TREE."
  (cond ((equal tree item) 1)
        ((consp tree) (+ (%tree-count (car tree) item) (%tree-count (cdr tree) item)))
        (t 0)))

(defun %tree-contains-p (tree item)
  "Does ITEM (EQ) occur anywhere in TREE?"
  (cond ((eq tree item) t)
        ((consp tree) (or (%tree-contains-p (car tree) item)
                          (%tree-contains-p (cdr tree) item)))
        (t nil)))

(defun %prefix-visible-globals (state)
  "The global names a PREFIXED reference in this package may name: its own
   globals, and a used package's only where its HOME let it cross (§3.5.2:
   public, final, abstract — COMPONENT-VISIBLE-ACROSS-BOUNDARY-P). A used
   package's private global is copied in for that package's own components
   to read (expose-006's $p:v2) and is not in this package's static
   context."
  (loop for g in (compile-state-globals state)
        for home = (sixth g)
        when (or (null home) (eq home :using-package-root)
                 (component-visible-across-boundary-p
                  (gethash (cl-xml-vocabularies/eqname:component-key "variable" (third g))
                           (xslt-stylesheet-visibility home))))
          collect (third g)))

(defun %judge-err-variable-reference (spelling local symbol in-catch form refs what)
  "XPST0008 for SPELLING, a reference `$p:LOCAL' whose prefix is bound to the
   standard error namespace, where no variable of that name is in scope.
   xsl:catch's variables (CATCH-VARIABLE-LOCALS; IN-CATCH is NIL outside every
   clause, :XSLT-40 in a clause declaring XSLT 4.0's three, T in one declaring
   XSLT 3.0's six) are declared within an xsl:catch clause and nowhere else, so
   outside one such a name is XPST0008 here, static, executed or not
   (internal record of 2026-12-07, decision of 2026-12-07; until then `$err:code' with err bound was refused
   only when it ran). Any OTHER local name in that namespace is declared by
   that clause — or, outside one, by no clause — either: XSLT 4.0's
   err:stack-trace, err:additional and err:map at the 3.0 processor level,
   say. It is XPST0008 too,
   judged CONSERVATIVELY as %JUDGE-PREFIXED-VARIABLE-REFERENCES judges a
   global's name: left alone when FORM binds it (its SYMBOL, or its spelling in
   any shape but such a reference). Until internal record of 2026-12-07 (decision of 2026-12-07) such a
   reference was refused only when it ran, and in an xsl:try's own body that
   dynamic XPST0008 was CAUGHT by its xsl:catch.
   spec:xpath-31#id-errors (implements) “It is a static error if an expression refers to an element name, attribute name, schema type name, namespace prefix, or variable name that is not defined in the static context”"
  ;; inside a clause, the variables IT declares (IN-CATCH :xslt-40 or T);
  ;; outside every clause, any name some clause may declare
  (let ((declared (member local (catch-variable-locals (or (not in-catch) (eq in-catch :xslt-40)))
                          :test #'string=)))
    (cond
      ((and declared (not in-catch))
       (xslt-compile-error
        "XPST0008 — $~a is declared only within xsl:catch, not in ~a ~
         (XSLT 3.0 §8.3; XPath 3.1 §2.2.1)"
        spelling what))
      ((and (not declared)
            (not (and symbol (%tree-contains-p form symbol)))
            (= (%tree-count form spelling)
               (count spelling refs :key #'first :test #'equal)))
       (xslt-compile-error
        "XPST0008 — $~a is not declared in ~a: no xsl:catch there declares a ~
         variable of that name (XSLT 4.0's three need the 4.0 processor level; ~
         XSLT 4.0 Try/Catch; XPath 3.1 §2.2.1)"
        spelling what)))))

(defun %judge-prefixed-variable-references (form what visible &key unbound-prefix)
  "XPST0008 for each PREFIXED reference in FORM the compiler left as a
   string, resolved against the namespace stamp around it, that names no
   global in VISIBLE (%PREFIX-VISIBLE-GLOBALS). Until slice 4 (2026-10-04)
   none was judged at all (accept-006, expose-006: RUNTIME-ONLY). Judged
   CONSERVATIVELY: a name whose resolved symbol appears anywhere in FORM,
   or whose spelling appears there in any shape but such a reference (a
   local binding of it), is taken as possibly bound and left alone.

   With UNBOUND-PREFIX (CHECK-VARIABLE-REFERENCES' pass over a declaration's
   pattern or expression, and that pass alone), a reference inside a stamp
   whose prefix the stamp does not bind, and which is not `xml', is
   XPST0081:
   spec:xpath-31#id-errors (implements) “It is a static error if a QName used in an expression contains a namespace prefix that cannot be expanded into a namespace URI by using the statically known namespaces”
   A template body's reference never reaches here unbound (the XPath
   compiler refuses it first); a declaration's pattern or expression was
   compiled without that refusal, so `match=\"*[name()=$z:v]\"' with z bound
   to nothing compiled and ran until internal record of 2026-12-06 (2026-12-06, decision of 2026-12-06;
   internal record of 2026-12-06's F2). A reference in no stamp (BINDINGS NIL) is left alone:
   nothing says what its element bound. An err: or xsl: name (RESERVED:
   xsl:catch's and xsl:override's) is judged by this arm alone — its
   prefix bound to nothing is XPST0081 as any other's (internal record of 2026-12-06,
   decision of 2026-12-06); bound, it is XPST0008 here only when it names one of
   xsl:catch's variables outside an xsl:catch clause (IN-CATCH; internal record of 2026-12-07,
   decision of 2026-12-07), judged by expanded name as `$Q{…}code' is."
  (let ((refs (%prefixed-variable-references form)))
    (dolist (ref refs)
      (destructuring-bind (spelling prefix local bindings reserved in-catch) ref
        (let* ((uri (or (cdr (assoc prefix bindings :test #'equal))
                        (%predeclared-prefix-uri prefix)))
               ;; the namespace's home by its registration, never a
               ;; package of that name (internal record of 2026-11-06)
               (package (and uri (cl-xml-xmlns:find-namespace-package uri)))
               (symbol (and package (find-symbol local package))))
          ;; a URIQualifiedName, `$Q{uri}local', has no prefix to bind: the
          ;; colon this walk splits at is the URI's (XPath 4.0's mapping
          ;; arrow binds `$Q{urn:cl-xml-vocabularies:implicit}value',
          ;; xslt40-test map-for-key-007 and -008)
          (when (and unbound-prefix (null uri) bindings
                     (not (%eqname-spelling-p spelling)))
            (xslt-compile-error
             "XPST0081 — the prefix ~a of $~a is bound to no namespace in ~a"
             prefix spelling what))
          ;; a name in the standard error namespace BY ITS EXPANDED NAME, as
          ;; the `$Q{…}code' spelling is judged (CATCH-VARIABLE-NAMES in
          ;; %SELFREF-IN-FORM-P): one of xsl:catch's variables outside a
          ;; catch clause, or a name no xsl:catch declares, is XPST0008
          ;; (internal record of 2026-12-07, decision of 2026-12-07; internal record of 2026-12-07, decision of 2026-12-07)
          (when (and reserved (equal uri cl-xml-vocabularies/fn:+xqt-errors-uri+))
            (%judge-err-variable-reference spelling local symbol in-catch form refs what))
          (when (and uri
                     (not reserved)
                     (not (and symbol (member symbol visible :test #'eq)))
                     (not (and symbol (%tree-contains-p form symbol)))
                     (= (%tree-count form spelling)
                        (count spelling refs :key #'first :test #'equal)))
            (xslt-compile-error
             "XPST0008 — $~a is not declared, or its declaration is not ~
              visible, in ~a (XPath 3.1 §2.2.1; XSLT 3.0 §3.5.2)"
             spelling what)))))))

(defun %declaration-static-form (form)
  "FORM, a *DECLARATION-PATTERNS* entry, as %JUDGE-PREFIXED-VARIABLE-REFERENCES
   reads it: an expression's or a sequence constructor's IR as it is (the
   compiler stamped it with its namespaces); a compiled PATTERN as the IR it
   was compiled from (PATTERN-STATIC-IR) inside the `(:in-scope-namespaces
   BINDINGS …)' stamp an expression on the same element would carry — the
   bindings %CAPTURE-PATTERN-STATIC-CONTEXT recorded on its branches, which
   a pattern keeps beside its IR, never in it. A pattern none of whose
   branches recorded them (no predicate, no variable or function root: no
   variable to judge) is its bare IR. internal record of 2026-12-06."
  (if (consp form)
      form
      (let ((ir (pattern-static-ir form))
            (context (and (typep form '(or pattern pattern-union))
                          (some #'pattern-static-context (union-branches form)))))
        (cond ((null ir) form)
              (context (list :in-scope-namespaces (car context) ir))
              (t ir)))))

(defun check-variable-references (state)
  "XPST0008 for a variable reference that no binding in scope declares,
   judged once the whole package is walked (a global may be declared
   after its first reference, and in any module).
   spec:xpath-31#id-errors (implements) “It is a static error if an expression refers to an element name, attribute name, schema type name, namespace prefix, or variable name that is not defined in the static context”
   and XSLT 3.0 §9.9: the in-scope variables are the variable binding
   elements in scope for the containing element — every global of the
   package, the component's own parameters, and the local bindings
   (xsl:variable over its following siblings and their descendants,
   xsl:iterate's params, XPath's for / let / some / every and an inline
   function's params). Static, so it fires whether or not the
   reference is ever evaluated: until 2026-09-20 this engine raised it
   only at run time and only on a path it took, so a reference in a
   template that never matched, or after the xsl:if that declared it,
   compiled and ran (SaxonJ-HE 13.0 refuses both at compile time).

   The components walked are the template rules and named templates,
   the xsl:functions and the globals' bodies — a pattern on an
   instruction among them (xsl:number/@count and @from, xsl:for-each-
   group's group-starting-with and group-ending-with) in the local
   scope where it stands, through PATTERN-STATIC-IR — and the patterns
   on declarations (*DECLARATION-PATTERNS*: template, key and
   accumulator-rule match), where only the globals are in scope; a
   template's own params are not (until 2026-09-30 no pattern was
   judged, and `match=\"*[local-name() = $localname]\"' with $localname
   undeclared compiled — Schematron let-reference-undefined-01). A
   pattern compiled here is this package's own: a used package's
   arrive compiled. A reference whose name
   is still a STRING is one the compiler left unresolved — a prefixed
   name, xsl:catch's $err:code and its siblings, $xsl:original — and is
   judged by %JUDGE-PREFIXED-VARIABLE-REFERENCES, in every component this
   walks: until internal record of 2026-12-07 (decision of 2026-12-07; internal record of 2026-12-07's F3) only in template
   bodies and declarations, so in an xsl:function body or a global's a
   prefixed name declared nowhere, or $err:code outside a catch, was
   refused only when it ran, and inside the function's own xsl:try that
   refusal was caught (s4-cells.txt J1-J7, J9, J10).
   Each candidate name is asked of %SELFREF-IN-FORM-P, the shadow-aware
   walk the globals' own §9.9 self-reference check uses: `a reference to
   NAME that no binding in scope hides' is exactly an unbound one."
  (let ((globals (mapcar #'third (compile-state-globals state)))
        (visible (%prefix-visible-globals state)))
    (flet ((judge (form shadow what)
             (dolist (name (ir-variable-reference-names form))
               (when (and (not (member name globals :test #'eq))
                          (%selfref-in-form-p form name shadow))
                 (xslt-compile-error
                  "XPST0008 — $~a is not declared, or its declaration is not in ~
                   scope, in ~a (XPath 3.1 §2.2.1; XSLT 3.0 §9.9)"
                  name what)))))
      ;; Only THIS package's own components: one accepted from a used
      ;; package carries that package as its HOME and reads that
      ;; package's globals, private ones included, which are not in this
      ;; package's static context (override-v-001: the base's public
      ;; $v-public reads its private $v-private). It was judged when its
      ;; own package compiled. An override is this package's (§3.5.3.3):
      ;; no home, or the :USING-PACKAGE-ROOT marker.
      (flet ((own-p (home) (or (null home) (eq home :using-package-root))))
        ;; A template's params precede its body as declarations.
        (dolist (tm (compile-state-all-templates state))
          (when (own-p (xslt-template-home tm))
            (judge (append (xslt-template-params tm) (xslt-template-body tm)) '()
                   (format nil "the template ~a" (or (xslt-template-name tm) "rule")))
            (%judge-prefixed-variable-references
             (append (xslt-template-params tm) (xslt-template-body tm))
             (format nil "the template ~a" (or (xslt-template-name tm) "rule"))
             visible)))
        (dolist (fn (compile-state-all-functions state))
          (when (own-p (xslt-function-home fn))
            (judge (xslt-function-body fn)
                   (mapcar (lambda (p) (%ir-bound-name (if (consp p) (first p) p)))
                           (xslt-function-params fn))
                   (format nil "the function ~a" (xslt-function-name fn)))
            ;; its PREFIXED names as a template's are, the params first so a
            ;; prefixed param's name is bound (internal record of 2026-12-07, decision of 2026-12-07)
            (%judge-prefixed-variable-references
             (append (xslt-function-params fn) (xslt-function-body fn))
             (format nil "the function ~a" (xslt-function-name fn))
             visible)
            ;; An optional parameter's default sees the globals only —
            ;; evaluated "in the same way as the initial value of a
            ;; global variable declaration" (spec:xslt-40#function-arguments “Parameters”), so no
            ;; parameter of the function, earlier ones included, is in
            ;; scope (function-40-910/911; 2026-10-13, P1).
            (judge (remove :empty (gethash fn *function-optional-defaults*)) '()
                   (format nil "a parameter default of the function ~a"
                           (xslt-function-name fn)))
            ;; a default is filed stamped with its xsl:param's namespaces
            ;; (%FUNCTION-OPTIONAL-DEFAULTS; internal record of 2026-12-07, decision of 2026-12-07), so a
            ;; prefixed name in it is judged as a body's is (internal record of 2026-12-07's J8)
            (%judge-prefixed-variable-references
             (remove :empty (gethash fn *function-optional-defaults*))
             (format nil "a parameter default of the function ~a" (xslt-function-name fn))
             visible)))
        ;; A global entry is (tag kind name source as-type home).
        (dolist (g (compile-state-globals state))
          (when (own-p (sixth g))
            (judge (fourth g) '() (format nil "the global $~a" (third g)))
            (%judge-prefixed-variable-references
             (fourth g) (format nil "the global $~a" (third g)) visible)
            ;; §9.9: a global is in scope everywhere EXCEPT within its own
            ;; declaration — the one place JUDGE's globals list is wrong.
            ;; The predicate is ORDER-GLOBALS-BY-DEPENDENCY's, which runs
            ;; only when a transform evaluates its globals; asked here, the
            ;; refusal is static as §9.9 makes it (variable-0118, -0120,
            ;; higher-order-functions-070: RUNTIME-ONLY until slice 4).
            (when (and (not (global-in-own-scope-p (fourth g)))
                       (%global-self-reference-p (third g) (fourth g)))
              (xslt-compile-error
               "XPST0008 — $~a is not in scope within its own declaration ~
                (XSLT 3.0 §9.9)"
               (third g)))))
        ;; A declaration's pattern or expression: its unprefixed names by
        ;; JUDGE, its PREFIXED ones (left as strings) as a template body's
        ;; are, a compiled pattern through the IR it was compiled from
        ;; under its namespaces (%DECLARATION-STATIC-FORM).
        ;; Until internal record of 2026-12-06 (2026-12-06, decision of 2026-12-06; internal record of 2026-12-06's F3) only
        ;; the first were asked, so `match="*[name()=$q:v]"' with $q:v
        ;; undeclared compiled where `$v' was XPST0008. A prefix bound to
        ;; nothing is XPST0081 here alone (:UNBOUND-PREFIX): a body's is
        ;; refused by the XPath compiler, a declaration's was not (internal record of 2026-12-06,
        ;; decision of 2026-12-06) — an err: or xsl: one too (internal record of 2026-12-06, decision of 2026-12-06).
        (dolist (entry (reverse (cdr *declaration-patterns*)))
          (destructuring-bind (form what shadow) entry
            (judge form shadow what)
            (%judge-prefixed-variable-references
             (%declaration-static-form form) what visible :unbound-prefix t)))))))

(defun mode-token-key (token elem)
  "One token of an xsl:template `mode` attribute as a dispatch key.

   `#default` is the mode in force here per xsl:default-mode (XSLT 3.0 §3.7.2 The default-mode Attribute),
   `#unnamed` is the engine's :DEFAULT, `#all` is the :ALL marker
   BUILD-TEMPLATE-TABLE expands, and anything else is a mode NAME —
   resolved to its expanded form first so that a mode written with
   different prefixes at declaration and use still dispatches (the
   same rule every other component name follows)."
  (cond ((equal token "#default") (effective-default-mode elem))
        ;; an EXPLICIT reference to the unnamed mode (declared-modes-013)
        ((equal token "#unnamed") (note-mode-reference :default))
        ((equal token "#all")     :all)
        ;; "if the list contains an INVALID TOKEN" — a token is one of
        ;; the three above or an EQName; `#bogus` and a malformed name
        ;; are neither, and interning them would file a rule under a
        ;; mode nothing can ever name.
        ((or (and (plusp (length token)) (char= (char token 0) #\#))
             (not (%eqname-lexical-p token)))
         (xslt-compile-error
           "XTSE0550 — xsl:template/@mode: ~s is not a mode name ~
            (expected an EQName, #default, #unnamed or #all)" token))
        (t (note-mode-reference
             (mode-name-key (resolve-component-name token elem))))))

(defun compile-template-modes (elem)
  "The list of dispatch keys an xsl:template belongs to.

   XSLT 3.0 §6.6.1 types this attribute `mode = tokens`: a
   WHITESPACE-SEPARATED LIST, and a template naming several modes is
   a rule in every one of them. This engine read the whole attribute
   value as ONE mode name until 2026-08-22, so `mode=\"m1 m2\"` filed
   a rule under the mode literally named `m1 m2` and it fired for
   neither (Saxon: fires for both). Every other token-list attribute
   here — use-attribute-sets, use-character-maps,
   exclude-result-prefixes, strip-space/@elements — already split;
   this was the last holdout.

   An ABSENT attribute means the default mode; a PRESENT but empty or
   all-whitespace one is the empty list, which XTSE0550 forbids. Two
   different states, and only the first is a rule.

   XTSE0550 reads, verbatim: \"It is a static error if the list of
   modes is empty, if the same token is included more than once in
   the list, if the list contains an invalid token, or if the token
   #all appears together with any other value.\" All FOUR are checked.
   The first draft of this function checked only #all-with-others and
   silently collapsed duplicates — Saxon rejects `mode=\"m1 m1\"`
   (measured 2026-08-22), and reading the error's own text is what
   said why."
  (let* ((raw (attr-value elem nil "mode"))
         (tokens (and raw (split-whitespace raw))))
    (cond
      ;; No attribute at all: the default mode, one rule. A template RULE
      ;; (it has a match) implicitly uses that mode — §3.5.3's declared-
      ;; modes rule counts it (declared-modes-003/007) — so it is noted;
      ;; a NAMED-ONLY template uses no mode and is not (the 2026-09-05
      ;; measurement in EFFECTIVE-DEFAULT-MODE: the suite's library
      ;; packages compile with mode-less named templates and no xsl:mode).
      ((null raw)
       (let ((key (effective-default-mode elem)))
         (when (attr-value elem nil "match")
           (note-mode-reference key))
         (list key)))
      ;; Present but empty — "if the list of modes is empty".
      ((null tokens)
       (xslt-compile-error
         "XTSE0550 — xsl:template/@mode is empty; a mode list must name ~
          at least one mode"))
      (t
       ;; Duplicates are checked on the WRITTEN TOKENS, before
       ;; resolution, because that is what the error says ("the same
       ;; TOKEN ... more than once") and because two DIFFERENT tokens
       ;; may legitimately denote one mode — `m` and `#default` under
       ;; xsl:default-mode="m", which Saxon accepts.
       (let ((dup (loop for (tok . rest) on tokens
                        when (member tok rest :test #'equal) return tok)))
         (when dup
           (xslt-compile-error
             "XTSE0550 — xsl:template/@mode lists ~s more than once" dup)))
       (let ((keys (mapcar (lambda (tok) (mode-token-key tok elem)) tokens)))
         (when (and (member :all keys) (rest keys))
           (xslt-compile-error
             "XTSE0550 — xsl:template/@mode: `#all` must appear alone, ~
              got ~s" raw))
         ;; an explicit mode reference, for XTSE4020 (CHECK-ENCLOSING-MODES)
         (when *enclosing-mode-ledger*
           (dolist (k keys) (push (cons k elem) (third *enclosing-mode-ledger*))))
         ;; Distinct tokens can still denote one mode (`m` and
         ;; `#default`): one rule per mode, in written order.
         (remove-duplicates keys :from-end t))))))

(defun expand-template-modes (rules modes)
  "RULES (already split per union branch) once per mode in MODES.

   Copies rather than one shared object registered N times, following
   EXPAND-UNION-TEMPLATE's precedent and for its reason: the dispatch
   table groups by mode, so the copies never meet as candidates for
   one dispatch, and next-match's `eq` exclusion of the current rule
   stays exact within each mode. Modes OUTER, branches inner, so the
   branches of one union stay adjacent in declaration order inside
   each mode (§6.5's requirement, which ASSIGN-BRANCH-DOCUMENT-ORDER
   then stamps).

   A single-mode template — every template written before this
   existed — returns RULES untouched, allocating nothing."
  (if (null (rest modes))
      rules
      (loop for mode in modes
            append (loop for rule in rules
                         collect (let ((copy (copy-xslt-template rule)))
                                   (setf (xslt-template-mode copy) mode)
                                   copy)))))

(defun compile-template (elem doc-order)
  "ELEM compiled whole: COMPILE-TEMPLATE-HEADER, then its body at once.
   (values TEMPLATE EXPLICIT-PRIORITY-P MODES). The top-level walk calls
   the header itself and queues the body (SCHEDULE-DEFERRED-BODY); every
   other caller gets the template finished, as before the split."
  (multiple-value-bind (tmpl explicit-priority-p modes finish)
      (compile-template-header elem doc-order)
    (funcall finish (list tmpl))
    (values tmpl explicit-priority-p modes)))

(defun %compile-function-header-op (child expand-text-p)
  "One leading child of an xsl:function — an xsl:param, as COMPILE-XSL-FUNCTION-HEADER's
   %SPLIT-LEADING-DECLARATIONS meets it — compiled with *COMPILE-ELEMENT* bound to the child, so
   every expression on it (an optional parameter's select or content) is stamped by COMPILE-XPATH
   with the child's static context: its in-scope namespaces, default element namespace, default
   collation and static base URI: the static context of the element the expression is written on,
   spec:xslt-30#static-context (5.3.1 Initializing the Static Context). Until internal record of 2026-12-07 (decision
   1674) the function header compiled its params with no *COMPILE-ELEMENT* at all — NIL for each of
   the 4,048 function params the XSLT bands compile (internal record of 2026-12-07 s6-cells.txt) — so a default's
   expression carried no stamp: internal record of 2026-12-07 stamped its namespaces alone where
   %FUNCTION-OPTIONAL-DEFAULTS filed it (decision of 2026-12-07), and an xpath-default-namespace or a
   default-collation on the xsl:param or the xsl:function was not seen (s6-cells.txt E2-E4). Since internal record of 2026-12-07 (decision of 2026-12-07) COMPILE-TEMPLATE-PARAM binds the param
   itself (%PARAM-STATIC-CONTEXT-ELEMENT), for a template's header and xsl:iterate too; this
   binding stays for the header's other child, xsl:context-item."
  (with-element-static-context (child)
    (%compile-template-child-op child expand-text-p)))

(defun %split-leading-declarations (children expand-text-p
                                    &optional (compile-op #'%compile-template-child-op))
  "CHILDREN (as STYLESHEET-BODY-CHILDREN returns them) split at the first
   child that is neither an xsl:context-item, an xsl:param, nor a text run
   that compiles to nothing: (values HEADER-OPS REST-CHILDREN). The
   header is the template's SIGNATURE — what a caller binds against —
   and is compiled now, each child by COMPILE-OP (an xsl:function's:
   %COMPILE-FUNCTION-HEADER-OP); the rest is its body."
  (let ((ops '()))
    (loop while children
          do (let ((c (first children)))
               (cond ((and (not (stringp c))
                           (eq (nav:node-type c) :element)
                           (or (xsl-element-p c "context-item")
                               (xsl-element-p c "param")))
                      (push (funcall compile-op c expand-text-p) ops)
                      (pop children))
                     ((and (stringp c) (null (compile-text-op c expand-text-p)))
                      (pop children))
                     (t (return)))))
    (values (nreverse ops) children)))

(defun %check-template-result-type (elem body name-s match-str params context-item-type)
  "The xsl:template ELEM's as= against its compiled BODY, statically.
   Extracted from COMPILE-TEMPLATE-HEADER's body closure (its complexity
   band, 2026-10-04)."
  ;; XSLT 2.0 §2.9: a result no value of which can become the as= type is
  ;; refused now with XTTE0505 (EXECUTE-TEMPLATE-BODY's code),
  ;; whether or not the template is ever invoked — judgeable only
  ;; when the body is ONE xsl:sequence select=, as for xsl:function;
  ;; a longer body is a sequence constructor the static surface has
  ;; no rule for. Each param carries its as= type into the analysis
  ;; (%PARAM-STATIC-TYPES, 2026-09-10); the context item is not
  ;; typed to it: `.' stays :UNKNOWN.
  (let ((as-type (canonical-as-type (attr-value elem nil "as") elem)))
    (when (and as-type
               (= (length body) 1)
               (consp (car body))
               (eq (caar body) :xsl-sequence))
      (%check-static-as-type
       (second (car body)) as-type "XTTE0505"
       (format nil "xsl:template ~a's result"
               (cond (name-s (cl-xml-vocabularies/eqname:name-string name-s))
                     (match-str (format nil "match=\"~a\"" match-str))
                     (t "")))
       ;; §10.1.1: inside the body each param HAS its as= type, and
       ;; `.' has the xsl:context-item as= type (NIL: item()).
       :variable-types (%param-static-types params)
       :context-item-type context-item-type))))

(defun compile-template-header (elem doc-order)
  "The DECLARATION of the xsl:template ELEM — its name, modes, pattern,
   priority, context item and parameters, i.e. everything a caller or the
   dispatch table binds against — compiled now, with its BODY returned
   as a closure. (values TEMPLATE EXPLICIT-PRIORITY-P MODES FINISH):
   TEMPLATE's body slot is NIL until (funcall FINISH TARGETS) compiles
   the body once and installs it in every struct of TARGETS (the template
   and the union/mode copies made from it before the body exists).
   narrative/static-analysis-layer-2026-10, slice 3 stage A."
  ;; XSLT 2.0 §3.8: `version` may appear on ANY XSLT element and governs its
  ;; subtree. It was read at the module root and on literal result
  ;; elements only, so `<xsl:template match="/" version="1.0">` — a
  ;; 1.0 island inside a 2.0 stylesheet, which is how the compat sets
  ;; are written — compiled its expressions under 3.0 rules. Invisible
  ;; while the engine was permissive enough that 1.0 and 3.0 answered
  ;; the same; the moment `'35' > 17` became a type error, the island
  ;; stopped being an island.
  (let* ((*compile-effective-version*
           (or (attr-value elem nil "version") *compile-effective-version*))
         ;; and the XPath language it selects, for the pattern too
         ;; (decision of 2026-12-04)
         (ck:*language-version* (region-language-version))
         ;; The match PATTERN was written on this element, so this is
         ;; the static context its prefixes resolve against — the same
         ;; stamp compile-xpath applies, which patterns bypass. Without
         ;; it, compile-node-test's compile-time resolution has nothing
         ;; to resolve with and every candidate node pays for the
         ;; fallback: an assoc per test, measured at 40%% of a real
         ;; transform's profile.
         (*compile-element* (if (eq (nav:node-type elem) :element) elem *compile-element*))
         (version *compile-effective-version*)
         (compile-element *compile-element*)
         (match-str  (attr-value elem nil "match"))
         (priority-s (attr-value elem nil "priority"))
         ;; TRIMMED here, once, so every branch below (#default,
         ;; #unnamed, and the named-mode INTERN) sees the same
         ;; normalised token PROCESS-MODE now uses for xsl:mode/@name
         ;; — the two attributes name the SAME thing and have to
         ;; agree on what "s" means, or a template compiled under one
         ;; reading never dispatches under the other's mode key.
         ;; mode-1441/1443's own stylesheets write BOTH
         ;; `<xsl:mode name=" s ">` and `<xsl:template mode=" s ">`;
         ;; fixing only the declaration left the template unreachable
         ;; from it.
         ;; TRIM then RESOLVE — trimmed first because #default/#unnamed
         ;; are compared as exact strings below, and resolved second
         ;; (RESOLVE-COMPONENT-NAME leaves an unprefixed token alone,
         ;; so #default/#unnamed pass through it unchanged) so that a
         ;; NAMED mode's expanded identity agrees with every other site
         ;; that names the same mode — PROCESS-MODE's declaration and
         ;; xsl:apply-templates/@mode both resolve the same way, or a
         ;; prefixed mode name compiled under a different prefix at
         ;; each site would silently never dispatch, the namespace
         ;; analogue of mode-1441/1443's whitespace bug above.
         (modes      (compile-template-modes elem))
         (name-s     (let ((s (attr-value elem nil "name")))
                       (and s (let ((n (resolve-component-name s elem)))
                                (%refuse-reserved-component-name n "xsl:template")
                                n))))
         (pattern    (when match-str
                       (compile-declaration-pattern
                        match-str (format nil "the template match=\"~a\"" match-str))))
         (priority   (cond ((and priority-s (parse-number priority-s)))
                           (pattern (pattern-priority-value pattern))
                           (t 0.5)))
         ;; The struct carries ONE mode; a multi-mode template becomes
         ;; one copy per mode at registration (EXPAND-TEMPLATE-MODES).
         ;; #default/#unnamed resolution, including xsl:default-mode's
         ;; scoped value, lives in MODE-TOKEN-KEY — it used to be this
         ;; cond, and next-match-036 is why it consults
         ;; EFFECTIVE-DEFAULT-MODE rather than hardcoding :default (a
         ;; library package with default-mode="m" filed every
         ;; unnamed-mode template under the wrong key, and nothing
         ;; crossed its use-package boundary).
         (mode       (first modes))
         (expand-text-p (effective-expand-text-p elem)))
    (multiple-value-bind (header-ops rest-children)
        (%split-leading-declarations (stylesheet-body-children elem) expand-text-p)
      (multiple-value-bind (context-item-type context-item-use header-rest)
          ;; See SPLIT-LEADING-CONTEXT-ITEM's docstring: a named template
          ;; is reachable with no context item at all (call-template),
          ;; so an undeclared default there is :OPTIONAL; a pattern-only
          ;; template is reachable only via match dispatch, which always
          ;; supplies one, so :REQUIRED (Saxon-confirmed both ways).
          (split-leading-context-item header-ops (if name-s :optional :required))
        ;; EXTRA: what SPLIT-LEADING-PARAMS leaves of the header — a second
        ;; xsl:context-item after the params, which belongs to the body as
        ;; it did when header and body were one list.
        (multiple-value-bind (params extra) (split-leading-params header-rest)
          ;; XTSE0020 (context-item-016, measured — and its own commit
          ;; history is the actual rule: 'If the containing xsl:template
          ;; element has no name attribute then the only permitted value
          ;; is required'): a template with a PATTERN and NO NAME is
          ;; reachable ONLY via xsl:apply-templates match dispatch, which
          ;; ALWAYS supplies a context item — so any USE other than the
          ;; default :required is a static contradiction with the only
          ;; path that can ever reach it. Giving the SAME template a
          ;; name= makes call-template/next-match/apply-imports also
          ;; reachable paths, whose own context is a per-call DYNAMIC
          ;; question — context-item-017 gives its "unused" template a
          ;; name for exactly this reason ('add a template name so
          ;; use=\"absent\" becomes legal'), checked at invocation time
          ;; instead (ENFORCE-CONTEXT-ITEM! in instructions.lisp).
          (when (and pattern (null name-s) (not (eq context-item-use :required)))
            (xslt-compile-error
              "XTSE0020 — an unnamed template's xsl:context-item/@use must ~
               be \"required\" (match dispatch always supplies a context item)"))
          (let* ((as-type (canonical-as-type (attr-value elem nil "as") elem))
                 (tmpl (make-xslt-template :pattern pattern
                                          ;; §10.1: the result's required type, applied
                                          ;; by EXECUTE-TEMPLATE-BODY (XTTE0505) — by
                                          ;; its plan, held here (internal record of 2026-12-16).
                                          :as-type as-type
                                          :as-plan (declaration-as-plan as-type)
                                          :body nil
                                          :params params
                                          :priority priority
                                          :mode mode
                                          :name name-s
                                          :context-item-type context-item-type
                                          :context-item-use context-item-use
                                          :document-order doc-order
                                          ;; spec:xslt-40#multiple-schemas “Multiple Schemas” (internal record of 2026-10-29)
                                          :schema-role-scope (element-schema-role-scope elem))))
            (values
              tmpl
              ;; Second value: was PRIORITY explicit (a priority= attribute)
              ;; rather than derived from the pattern? EXPAND-UNION-TEMPLATE
              ;; needs to know — an explicit priority applies uniformly to
              ;; every alternative of a union pattern; a derived one must be
              ;; recomputed per alternative.
              (and priority-s (parse-number priority-s) t)
              ;; Third: every mode this template is a rule in. The struct
              ;; holds only the first; the caller expands.
              modes
              ;; Fourth: the body, compiled once when called.
              (lambda (targets)
                (let* ((*compile-effective-version* version)
                       (ck:*language-version* (region-language-version))
                       (*compile-element* compile-element)
                       (body-ops (append extra
                                         (%compile-template-child-ops rest-children
                                                                      expand-text-p))))
                  ;; An xsl:param after the first instruction: the header
                  ;; took every LEADING param, so any left here follows a
                  ;; non-param — SPLIT-LEADING-PARAMS refuses it, as it did
                  ;; over the whole list before the split.
                  (split-leading-params body-ops)
                  (let ((body (wrap-conditional-content body-ops)))
                    (%check-template-result-type elem body name-s match-str
                                                 params context-item-type)
                    (dolist (target targets)
                      (setf (xslt-template-body target) body))))))))))))

(defun expand-union-template (tmpl explicit-priority-p)
  "TMPL as a list of one or more XSLT-TEMPLATEs, ready to enter the
   dispatch table. A union pattern (`a|b`) is several rules, each with
   its OWN priority, not one rule with a single priority. XSLT 3.0 §6.5
   Default Priority for Template Rules: `If the top-level pattern is a
   UnionExprP consisting of multiple alternatives separated by | or
   union, then the template rule is treated equivalently to a set of
   template rules, one for each alternative.' PATTERN-PRIORITY-VALUE
   used to paper over this by averaging the branches' priorities, with
   an honest comment that said so ('tests exercising the split case are rare and will force
   us to implement properly') — this is that.

   Only a TOP-LEVEL union is split, one rule per alternative
   (PATTERN-RULE-ALTERNATIVES; XSLT 3.0 §6.5): a filter or a path that
   compiled to a union by distribution — `(a|*)[@id]', `*/(a|b)' — is one
   alternative and one rule, its priority XSLT 3.0 §6.5's `In all other
   cases, the priority is +0.5' (each of its branches is 0.5, so
   PATTERN-PRIORITY-VALUE's average). Splitting it let xsl:next-match from
   a node two of its branches match re-enter the same rule (internal record of 2026-12-01).

   Splitting HERE, at the template-table boundary, means ordinary
   dispatch conflict-resolution and xsl:next-match/xsl:apply-imports
   (which step past ONE matched rule by OBJECT IDENTITY —
   SELECT-NEXT-MATCH/SELECT-APPLY-IMPORTS in templates.lisp) both get
   the right candidate set for free: when the branch that won is
   excluded, a SIBLING branch of the very same source `<xsl:template>`
   is a genuinely different object and remains eligible, exactly as if
   the stylesheet had been written with two separate xsl:template
   elements. Found via next-match-021/023/025/026/039: `xsl:next-match`
   inside a template matched via one union branch must be able to
   reach the template's OTHER branch, which an averaged single
   priority could never distinguish from \"the same rule, excluded\".

   EXPLICIT-PRIORITY-P suppresses the split entirely — spec's OWN
   note, easy to miss on a first read: 'The splitting of a template
   rule into multiple rules occurs only if there is no explicit
   priority attribute.' An explicit priority= makes the union ONE
   rule with one priority, full stop; next-match excludes it as a
   whole. Found via next-match-024 (`match=\"*:x|element(x)\"
   priority=\"1\"`, its own comment literally says 'Template has
   assigned priority of 1'): splitting it anyway let next-match reach
   the SIBLING branch — a rule the explicit priority says does not
   separately exist — producing the union's shared body TWICE."
  (let* ((pattern (xslt-template-pattern tmpl))
         (alternatives (and (pattern-union-p pattern) (not explicit-priority-p)
                            (pattern-rule-alternatives pattern))))
    (cond
      ;; XSLT 4.0 reverses the split:
      ;; spec:xslt-40@2026-09-15#default-priority-for-xnode-patterns (implements) “If the pattern is a UnionExprP then the default priority is the maximum of the default priorities of the alternatives.”
      ;; and
      ;; spec:xslt-40@2026-09-15#default-priority-for-xnode-patterns (implements) “Secondly, in cases where the same item matches both branches, a call on xsl:next-match will never cause the same template rule to be evaluated repeatedly.”
      ;; (next-match-021a, -023a, -025a, -039a). ONE rule, at the greatest of
      ;; the priorities the 3.0 split would have given its alternatives; a 3.0
      ;; processor (XSLT-40-COMPILE-P shut) splits as before. The maximum is the
      ;; rule the Community Group agreed with the change that brought it, and
      ;; the one the 4.0 corpus's cases were written to; the tracked text's
      ;; later revisions say the minimum instead,
      ;; spec:xslt-40#default-priority-for-xnode-patterns (cites) “If the pattern is a UnionExprP then the default priority is the minimum of the default priorities of the alternatives.”
      ;; — a change no change-log entry names. Followed by David's decision of
      ;; 2026-12-15; the cases the minimum would fail are booked as text and
      ;; corpus in dispute (+UNION-PRIORITY-IN-DISPUTE-BOOKINGS+). A step with a
      ;; union node test is no union pattern (%UNION-NODE-TEST-MEMBERS): each
      ;; such alternative is −0.5.
      ((and (cdr alternatives) (xslt-40-compile-p))
       (setf (xslt-template-priority tmpl)
             (reduce #'max alternatives :key #'pattern-priority-value))
       (list tmpl))
      ((cdr alternatives)
       (loop for alternative in alternatives
             collect (let ((copy (copy-xslt-template tmpl)))
                       (setf (xslt-template-pattern copy) alternative
                             (xslt-template-priority copy)
                             (pattern-priority-value alternative))
                       copy)))
      (t (list tmpl)))))

(defun assign-branch-document-order (rules state)
  "Stamp each of RULES (from EXPAND-UNION-TEMPLATE) with a fresh,
   strictly increasing document-order from STATE's counter — one slot
   per union alternative, in declaration order. XSLT 3.0 §6.5: the
   split rules 'are adjacent to each other in declaration order, and
   the declaration order within this set of template rules (which
   affects the result of xsl:next-match if the alternatives have the
   same default priority) is the order of alternatives'. Before this,
   every branch of one union kept the SAME document-order (copied
   from the shared source template), so TEMPLATE-BETTER-P's doc-order
   tiebreak could never distinguish them on a genuine priority tie.
   For the common case (RULES a singleton — no union), this is just
   the one increment TMPL always got."
  (dolist (rule rules rules)
    (setf (xslt-template-document-order rule)
          (incf (compile-state-doc-order-counter state)))))

(defun compile-template-children (elem)
  "Compile the children of ELEM, preserving leading :template-param
   entries distinct from the rest of the sequence constructor.
   xsl:param inside a template is NOT a runtime instruction — it's a
   declaration for xsl:call-template to consult."
  (wrap-conditional-content
   (%compile-template-child-ops (stylesheet-body-children elem)
                                (effective-expand-text-p elem))))

(defun %compile-template-child-op (child expand-text-p)
  "One child of a template-like element — a STRING text run or a node,
   as STYLESHEET-BODY-CHILDREN returns them — as its op, or NIL for a
   child that compiles to nothing."
  (case (if (stringp child) :text (nav:node-type child))
    (:text
     (compile-text-op (if (stringp child) child (nav:string-value child))
                      expand-text-p))
    (:element
     (cond
       ;; xsl:context-item — emit a declaration marker (must be
       ;; first; VALIDATE-STYLESHEET's XTSE0010 rule enforces that
       ;; before this ever runs). SPLIT-LEADING-CONTEXT-ITEM pulls
       ;; it back out in COMPILE-TEMPLATE.
       ((xsl-element-p child "context-item")
        (compile-context-item-decl child))
       ;; xsl:param at template level — emit a declaration marker.
       ((xsl-element-p child "param")
        (compile-template-param child))
       (t (compile-body-element child))))
    ((:comment :processing-instruction) nil)))

(defun %compile-template-child-ops (children expand-text-p)
  "The ops of CHILDREN in order. The one loop COMPILE-TEMPLATE-CHILDREN
   and COMPILE-TEMPLATE-HEADER's split header and body share, so the two
   cannot compile a child differently. As the loop it replaced: a text
   run that compiles to nothing is dropped, an ELEMENT's op is kept even
   when NIL, a comment or PI never appears."
  (loop for child in children
        for op = (%compile-template-child-op child expand-text-p)
        when (or op (and (not (stringp child))
                         (eq (nav:node-type child) :element)))
          collect op))

(defun compile-item-type (as-string elem)
  "Parse AS-STRING — an xsl:context-item or xsl:global-context-item
   `as=` attribute — into the item-type IR CHECK-ITEM-TYPE expects
   (src/eval/eval.lisp), by routing it through the real XPath grammar:
   compile a synthetic `. instance of AS-STRING` expression the
   ordinary way (so `xs:`-prefixed names resolve against ELEM's own
   in-scope namespaces exactly like any other expression written
   there, via COMPILE-XPATH's namespace stamp) rather than writing a
   second, hand-rolled sequence-type parser.

   XTSE0020 if AS-STRING fails to parse, or parses with an occurrence
   indicator: a context item is always AT MOST ONE item, so `as=`
   names an ItemType, never a SequenceType with its own cardinality
   — `?`/`*`/`+` is legal on xsl:variable/param's `as=` but not here
   (context-item-901 in the W3C catalog, measured)."
  (let* ((*compile-element* (if (eq (nav:node-type elem) :element) elem *compile-element*))
         (ir (handler-case
                 (strip-compile-stamps
                   (compile-xpath (format nil ". instance of ~a" as-string)))
               (error () nil))))
    (unless (and (consp ir) (eq (car ir) :instance-of)
                 (consp (third ir)) (eq (car (third ir)) :seq-type))
      (xslt-compile-error "XTSE0020 — invalid item type in `as`: ~s" as-string))
    (when (cddr (third ir))
      (xslt-compile-error
        "XTSE0020 — occurrence indicator not allowed in `as`: ~s" as-string))
    (second (third ir))))

(defun compile-context-item-decl (elem)
  "xsl:context-item, as a (:template-context-item item-type use)
   marker COMPILE-TEMPLATE-CHILDREN pushes and SPLIT-LEADING-CONTEXT-
   ITEM later pulls back out. Measured against the W3C catalog:
   @select is not allowed (XTSE0090, -910); @use is one of required /
   optional / absent, else XTSE0020 (-904), and NIL when omitted (the
   template's default, SPLIT-LEADING-CONTEXT-ITEM's); @as, when
   given, goes through COMPILE-ITEM-TYPE. Misplacement/duplication are
   VALIDATE-STYLESHEET's job (src/xslt/validate.lisp's XTSE0010 rule)
   and are assumed already caught by the time this runs."
  (when (attr-value elem nil "select")
    (xslt-compile-error "XTSE0090 — xsl:context-item/@select is not allowed"))
  (let* ((as-s (canonical-as-type (attr-value elem nil "as") elem))
         (use-s (let ((s (attr-value elem nil "use"))) (and s (xsl-trim s))))
         ;; An OMITTED use= is NIL here: the template's default, which
         ;; SPLIT-LEADING-CONTEXT-ITEM supplies as it does for an omitted
         ;; element. XSLT 3.0 §10.1.1 Declaring the Context Item for a
         ;; Template: `The default is optional' (internal record of 2026-12-05 C1; read as
         ;; required until then, XTTE3090 where no error is due).
         (use (cond ((null use-s) nil)
                    ((equal use-s "required") :required)
                    ((equal use-s "optional") :optional)
                    ((equal use-s "absent") :absent)
                    (t (xslt-compile-error
                         "XTSE0020 — xsl:context-item/@use must be ~
                          required, optional, or absent, not ~s" use-s)))))
    ;; XTSE3088 (context-item-010, context-item-enforcement-2026-08
    ;; stage 3): use="absent" already forces the context item to
    ;; nothing (COMPILE-TEMPLATE-CHILDREN wires that in via ENFORCE-
    ;; CONTEXT-ITEM!'s :ABSENT case) — declaring a required TYPE for a
    ;; value the template will never have is a static contradiction,
    ;; not something to defer to a dynamic check that can never fire.
    (when (and as-s (eq use :absent))
      (xslt-compile-error
        "XTSE3088 — xsl:context-item/@as must not be given when ~
         @use=\"absent\" (there is no context item to be typed)"))
    (list :template-context-item
          (and as-s (compile-item-type (xsl-trim as-s) elem))
          use)))

(defun split-leading-context-item (body default-use)
  "Return (values item-type use rest) — the leading
   :template-context-item marker's type/use, and BODY with the marker
   removed. VALIDATE-STYLESHEET's XTSE0010 rule already guarantees at
   most one such marker, and that it is the very first entry, before
   this ever runs.

   When no marker is present, the effective default is DEFAULT-USE,
   not unconditionally :REQUIRED (Saxon-confirmed, context-item-
   enforcement-2026-08 stage 1): a template reachable ONLY via match
   dispatch (no name=) always gets a context item, so :REQUIRED is
   the right — and harmless — default there; a NAMED template (with
   or without a match pattern) is also reachable via call-template/
   next-match/apply-imports with no context item at all, and the REC
   §10.1.1 default for that shape is the lenient one (no error on an
   absent item). Conflating the two under one hardcoded :REQUIRED was
   invisible until SOURCE-NODE became optional — the item was never
   actually NIL before, so the wrong default never fired."
  (if (and body (consp (car body)) (eq (caar body) :template-context-item))
      ;; a marker whose use= was omitted (NIL) takes DEFAULT-USE too
      ;; (internal record of 2026-12-05 C1)
      (values (second (car body)) (or (third (car body)) default-use) (cdr body))
      (values nil default-use body)))

(defun %param-static-context-element (elem)
  "The element whose static context an xsl:param ELEM's expressions are compiled in: ELEM itself,
   the element they are written on — its in-scope namespaces, xpath-default-namespace and
   default-collation (spec:xslt-30#static-context, 5.3.1 Initializing the Static Context). Until
   internal record of 2026-12-07 (decision of 2026-12-07) a template's header and xsl:iterate compiled their params under the
   xsl:template or xsl:iterate, so a prefix, an xpath-default-namespace or a default-collation
   written on the xsl:param itself did not reach its select (s2-cells.txt T2, T4, T6, T9, I1);
   an xsl:function's header bound the param since internal record of 2026-12-07 (%COMPILE-FUNCTION-HEADER-OP)."
  elem)

(defun compile-template-param (elem)
  "xsl:param inside a template:
     (:template-param name source required as-type tunnel-p as-plan).

   SOURCE is the default value used when the caller doesn't supply
   one. AS-TYPE is the `as=` attribute value as a bare string
   (e.g. \"xs:boolean\"), or NIL if not declared — consulted at bind
   time to coerce the bound value per XPath sequence-type promotion
   rules. TUNNEL-P (T iff `tunnel='yes'`) makes the param a tunnel
   receiver: it binds from the caller's tunnel propagation channel
   rather than from explicit xsl:with-param (XSLT 2.0 §10.1.2). AS-PLAN is
   AS-TYPE's as= plan (DECLARATION-AS-PLAN), NIL with it: the binding door
   reads it here, with no lookup by AS-TYPE's string (internal record of 2026-12-16)."
  ;; the param's own static context, for every expression on or in it (decision of 2026-12-07,
  ;; internal record of 2026-12-07; its [xsl:]version too since internal record of 2026-12-07, decision of 2026-12-07): bound first, so
  ;; each init form below is compiled under it
  (element-let* ((%param-static-context-element elem))
        ((name (resolve-variable-name
                 (required-attribute elem "name" "xsl:param")
                 elem))
         (select (attr-value elem nil "select"))
         (body (compile-sequence-constructor elem))
         ;; XSL-YES-P, not `(equal … "yes")': both attributes are of the
         ;; XSLT boolean type, which admits true/1 as well. Written as
         ;; `yes' only until 2026-09-07, `tunnel="true"' compiled to an
         ;; ORDINARY param — and XSLT30TS override-m-015/019 still
         ;; passed, because the tunnel value reached the callee through
         ;; the caller-bindings leak BIND-TEMPLATE-PARAMS! has since
         ;; closed. Closing the leak is what exposed this.
         (required (xsl-yes-p (attr-value elem nil "required")))
         (as-type (or (canonical-as-type (attr-value elem nil "as") elem)
                      (disqualified-binding-as elem)))
         (tunnel-p (xsl-yes-p (attr-value elem nil "tunnel"))))
    (cond
      ((and select body)
       (xslt-compile-error
         "XTSE0620 — xsl:param cannot have both select and a body (~A)"
         (cl-xml-vocabularies/eqname:name-string name)))
      (select
       (let ((ir (compile-xpath select)))
         ;; A template param's DEFAULT that no value can convert: refused
         ;; now with XTTE0590, the code COERCE-DEFAULT-PARAM-FOR-AS raises
         ;; dynamically (§2.9's discretion; the default may never be used;
         ;; XTTE0600, XSLT 2.0's, until decision of 2026-12-10).
         (%check-static-as-type
          ir as-type "XTTE0590"
          (format nil "xsl:param ~a (its default)" (cl-xml-vocabularies/eqname:name-string name)))
         (list :template-param name (list :xpath ir) required as-type tunnel-p
               (declaration-as-plan as-type))))
      ;; §9.5 / §10.1: a param that is not REQUIRED and declares no
      ;; default has an implicit one — the empty sequence with an as=,
      ;; a zero-length string without. A required param has no default
      ;; at all, so the rule does not reach it (the source stays NIL and
      ;; XTDE0700 fires if the caller supplies nothing).
      ((and (not required) (%empty-binding-zero-length-string select as-type body))
       (list :template-param name (%empty-binding-zero-length-string select as-type body)
             required as-type tunnel-p (declaration-as-plan as-type)))
      ((null body) (list :template-param name nil required as-type tunnel-p
                         (declaration-as-plan as-type)))
      (t (list :template-param name (list :rtf body) required as-type tunnel-p
               (declaration-as-plan as-type))))))

(defun split-leading-params (body)
  "Return two values: leading :template-param markers, and the rest
   of the body (the actual sequence constructor). Any :template-param
   appearing after a non-param instruction is a compile error per
   XSLT 2.0 §9.6 (xsl:param must precede other instructions).

   ALSO XTSE0580 — \"It is a static error if the values of the name
   attribute of two sibling xsl:param elements represent the same
   expanded QName\". This is the ONE door for it on the template and
   function side: COMPILE-TEMPLATE and COMPILE-XSL-FUNCTION are this
   function's only two callers and both are places where a duplicate
   sibling param is that error, so the check belongs here rather than
   copied into each. Before 2026-09-08 the rule was enforced only for
   xsl:iterate (CHECK-ITERATE-PARAMS, which also carries XTSE3520 and
   works on source elements rather than IR), and XSLT30TS error-0580a
   (a template) and error-0580b (a function) both compiled clean."
  (let ((params '()) (rest body) (seen-non-param nil))
    (loop while rest do
      (let ((first (car rest)))
        (cond
          ((and (consp first) (eq (car first) :template-param))
           (when seen-non-param
             (xslt-compile-error
               "xsl:param must precede other instructions in a template"))
           (push first params)
           (pop rest))
          (t (setf seen-non-param t) (return)))))
    (let ((params (nreverse params))
          (seen '()))
      ;; (:template-param name source required as-type tunnel-p) — the
      ;; name is already the RESOLVED expanded QName, which is what
      ;; XTSE0580 compares ("represent the same expanded QName"), so
      ;; two params spelled with different prefixes for one namespace
      ;; are caught and two spelled alike in different namespaces are
      ;; not.
      (dolist (p params)
        (let ((name (second p)))
          (when (and name (member name seen :test #'equal))
            (xslt-compile-error
              "XTSE0580 — two sibling xsl:param elements declare ~a"
              (cl-xml-vocabularies/eqname:name-string name)))
          (push name seen)))
      (values params rest))))

(defun pattern-priority-value (p)
  (etypecase p
    (pattern (pattern-priority p))
    ;; A union read whole: an alternative of a template rule that compiled
    ;; to a union by distribution (`(a|*)[@id]', EXPAND-UNION-TEMPLATE),
    ;; whose branches are each 0.5 — so the average is XSLT 3.0 §6.5's
    ;; `In all other cases, the priority is +0.5' (internal record of 2026-12-01) — or a
    ;; top-level union's unsplit original, whose priority no rule reads.
    (pattern-union
      (/ (reduce #'+ (pattern-union-branches p)
                 :key #'pattern-priority)
         (length (pattern-union-branches p))))))

;;; ===================================================================
;;; Sequence constructor — element body → list of IR instructions
;;; ===================================================================

(defun compile-text-op (text expand-text-p)
  "The op a text node contributes to a sequence constructor, or NIL.

   ONE place, because there are TWO body compilers —
   COMPILE-SEQUENCE-CONSTRUCTOR and the template-body compiler that
   splits out xsl:param declarations — and text value templates were
   implemented in the first and not the second. So `{$p}` expanded
   inside a literal result element and came through as literal text
   directly inside xsl:template, which is where the XSLT30TS `static`
   set puts it: 1 pass / 47 fail, and none of the failures looked like
   a TVT bug."
  (cond
    ;; No whitespace-only arm: §4.3 stripping is done, in order, by
    ;; STYLESHEET-BODY-CHILDREN before text reaches a body compiler,
    ;; and whitespace that arrives here is xml:space-preserved.
    ((and expand-text-p (tvt-needs-expansion-p text))
     (let* ((avt (compile-avt text))
            (segs (cdr avt)))
       (if (every #'stringp segs)
           (apply #'concatenate 'string segs)
           (cons :tvt segs))))
    (t text)))

(defun conditional-content-op-p (op)
  (and (consp op) (member (car op) '(:on-empty :on-non-empty))))

(defun wrap-conditional-content (ops)
  "XSLT 3.0 §8.4: a sequence constructor holding an xsl:on-empty or
   xsl:on-non-empty is evaluated by §8.4.4's algorithm over ALL its
   instructions — the ordinary ones' results decide whether the
   conditional ones run — so such a body becomes one op,
   (:conditional-content ops...), executed by EXEC-CONDITIONAL-CONTENT
   and collected by COLLECT-CONSTRUCTOR-ITEMS. A body without them is
   returned as it was."
  (if (some #'conditional-content-op-p ops)
      (list (cons :conditional-content ops))
      ops))

(defun compile-sequence-constructor (elem)
  "Compile the children of ELEM into a list of IR instructions.
   Per XSLT 2.0 §4.2, whitespace-only text between stylesheet elements
   is stripped unless the enclosing element is xsl:text (handled
   separately: xsl:text preserves its content verbatim).
   Non-xsl: elements become :literal-result-element forms.

   XSLT 3.0 §5.8 — text value templates: when ELEM has
   `expand-text='yes'` in its effective scope (inherited from any
   ancestor including xsl:stylesheet), text children carrying
   `{expr}` segments are compiled as TVTs. xsl:text bypasses this
   path entirely (its content is always literal)."
  (let ((expand-text-p (effective-expand-text-p elem))
        (ops nil))
    (dolist (child (stylesheet-body-children elem))
      (case (if (stringp child) :text (nav:node-type child))
        (:text
         ;; Whitespace-only text reaching here is PRESERVED (xml:space) —
         ;; §4.3's stripping already happened in STYLESHEET-BODY-CHILDREN.
         ;; The TVT judgment is COMPILE-TEXT-OP's, the one every body
         ;; compiler asks (this one carried a copy of it until 2026-10-05,
         ;; while COMPILE-SEQUENCE-CONSTRUCTOR-SKIPPING-SORTS had none).
         (push (compile-text-op (if (stringp child) child (nav:string-value child))
                                expand-text-p)
               ops))
        (:element
         (cond
           ((equal (nav:namespace-uri child) +xsl-namespace+)
            (push (compile-body-element child) ops))
           (t (push (compile-body-element child) ops))))
        (:comment nil)  ; XSLT strips source comments from body
        (:processing-instruction nil)))
    (wrap-conditional-content (nreverse ops))))

(defparameter +xsl-elements-stripped-regardless-of-xml-space+
  '("accumulator" "analyze-string" "apply-imports" "apply-templates"
    "attribute-set" "call-template" "character-map" "choose" "evaluate"
    "fork" "merge" "merge-source" "mode" "next-iteration" "next-match"
    "override" "package" "stylesheet" "transform" "use-package")
  "XSLT 3.0 §4.3: \"Any whitespace text node whose parent is one of the
   following elements is removed from the tree, regardless of any
   xml:space attributes\" — the list as the REC gives it.")

(defparameter +xsl-elements-stripped-before+
  '("param" "sort" "context-item" "on-completion")
  "XSLT 3.0 §4.3: \"Any whitespace text node whose immediate
   following-sibling node is an xsl:param or xsl:sort or
   xsl:context-item or xsl:on-completion element is removed from the
   tree, regardless of any xml:space attributes.\"")

(defun stylesheet-xml-space-preserved-p (elem)
  "§4.3's second condition for KEEPING a whitespace text node under
   ELEM: it \"has an ancestor element that has an xml:space attribute
   with a value of preserve, unless there is a closer ancestor element
   having an xml:space attribute with a value of default\". Walks from
   ELEM (the parent of the text) upward; the nearest xml:space decides."
  (loop for n = elem then (nav:parent-node n)
        while (and n (eq (nav:node-type n) :element))
        for value = (attr-value n "http://www.w3.org/XML/1998/namespace" "space")
        when value
          return (equal value "preserve")
        finally (return nil)))

(defun stylesheet-body-children (elem)
  "ELEM's children after XSLT 3.0 §4.3, \"Stripping Whitespace from the
   Stylesheet\", applied IN THE REC'S ORDER: \"All comments and
   processing instructions are removed. Any text nodes that are now
   adjacent to each other are merged. Any whitespace text node that
   satisfies both the following conditions is removed\" — parent not
   xsl:text (xsl:text never comes through here) and not xml:space-
   preserved — plus the two regardless-of-xml:space removals (parent in
   +XSL-ELEMENTS-STRIPPED-REGARDLESS-OF-XML-SPACE+, or the next sibling
   in +XSL-ELEMENTS-STRIPPED-BEFORE+). Text runs come back as STRINGS,
   every other node as itself.

   THE ORDER IS THE POINT. Until 2026-09-03 each body compiler judged
   each raw text node on its own, so `<out>\\n  <!-- c -->\\nDS</out>`
   dropped the `\\n  ` as whitespace-only BEFORE the comment was removed
   and the two texts merged into `\\n  \\nDS`, which is not whitespace-
   only and must survive whole (XSLT30TS axes-090, exposed once the
   assert-xml comparison stopped hiding it). The xml:space condition was
   not implemented anywhere. Five body compilers had five copies of the
   raw judgement; they now share this one."
  (let* ((kept (remove-if (lambda (n) (member (nav:node-type n) '(:comment :processing-instruction)))
                          (nav:child-nodes elem)))
         (merged (coalesce-text-children kept))
         ;; through XSL-ELEMENT-P, the vocabulary door, not a text
         ;; compare of the name (discipline guard 26)
         (regardless (some (lambda (local) (xsl-element-p elem local))
                           +xsl-elements-stripped-regardless-of-xml-space+))
         ;; an xsl:text parent keeps its whitespace children —
         ;; spec:xslt-40#xsl-text “The xsl:text and xsl:value-of instructions”, `whitespace text nodes that are children of xsl:text
         ;; are preserved'; an XSLT 4.0 xsl:text holding instructions is
         ;; the one that comes through here (X42a, 2026-10-17)
         (preserved (and (not regardless)
                         (or (xsl-element-p elem "text")
                             (stylesheet-xml-space-preserved-p elem)))))
    (loop for (child . rest) on merged
          for next = (first rest)
          unless (and (stringp child)
                      (whitespace-only-p child)
                      (or (not preserved)
                          (and next (not (stringp next))
                               (eq (nav:node-type next) :element)
                               (some (lambda (local) (xsl-element-p next local))
                                     +xsl-elements-stripped-before+))))
            collect child)))

(defun coalesce-text-children (children)
  "CHILDREN with runs of adjacent text nodes merged into single strings.

   A character reference SPLITS a text node in the parse tree:
   `<t>abc&#10;def</t>` arrives as THREE text nodes — \"abc\", the
   newline, \"def\". Scanning each separately cuts a text value
   template in half, so `{concat('a &#10; b','c')}` was reported as an
   unterminated AVT expression. Every TVT with a character reference
   between its braces hit this; the XSLT30TS castable-007/8/9 cases are
   three of them, and they only surfaced once the suite stopped
   skipping XSLT 3.0 specs.

   A merged run is returned as a plain STRING; every other node is
   passed through untouched."
  (let ((out '()) (buf nil))
    (flet ((flush ()
             (when buf
               (push (apply #'concatenate 'string (nreverse buf)) out)
               (setf buf nil))))
      (dolist (child children)
        (if (eq (nav:node-type child) :text)
            (push (nav:string-value child) buf)
            (progn (flush) (push child out))))
      (flush))
    (nreverse out)))

(defun tvt-needs-expansion-p (text)
  "Cheap pre-check: does TEXT contain any `{` or `}`? If neither
   appears, the text can't be a TVT regardless of expand-text. Lets
   the common 'plain text' case skip compile-avt's lexer."
  (and (stringp text)
       (loop for c across text
             thereis (or (char= c #\{) (char= c #\})))))

;;; ===================================================================
;;; XSLT 3.0 expand-text inheritance (§5.8)
;;; ===================================================================
;;;
;;; expand-text is an inherited compile-time attribute. The walk
;;; starts at ELEM and climbs through ancestor elements. The lookup
;;; rule is namespace-sensitive:
;;;   - on an XSLT element (xsl:*), the attribute is UNQUALIFIED
;;;     (`<xsl:template expand-text="yes">`)
;;;   - on a non-XSLT element, the attribute is in the xsl: namespace
;;;     (`<html xsl:expand-text="yes">`)
;;; The closest ancestor with a value wins; absence at every level
;;; defaults to OFF (XSLT 3.0 backwards-compatibility choice).

(defun default-mode-attr-of (elem)
  "ELEM's default-mode, under the namespace rule: unqualified on an
   XSLT element, `xsl:default-mode` on a literal result element."
  (if (equal (nav:namespace-uri elem) +xsl-namespace+)
      (attr-value elem nil "default-mode")
      (attr-value elem +xsl-namespace+ "default-mode")))

(defun effective-default-mode (elem)
  "The mode an xsl:apply-templates with NO mode= uses here.

   XSLT 3.0 §3.7.2 The default-mode Attribute: `default-mode` is scoped like expand-text — the
   nearest declaration on an ancestor-or-self wins, and it applies to
   apply-templates that name no mode of their own. Unimplemented until
   2026-08-13, so `<out xsl:default-mode=\"a\">` ran the unnamed mode
   and the no-mode template answered where a mode-a one should have.

   TRIMMED: the attribute is an EQName (`default-mode? = eqname |
   \"#unnamed\"`), whitespace-normalised like every other; mode-1435
   writes `default-mode=\" a:mode \"` and the untrimmed value resolved
   the prefix ` a`. A default-mode attribute that IS found passes
   through NOTE-MODE-REFERENCE — `default-mode=\"a\"` and
   `default-mode=\"#unnamed\"` are references for §3.5.3's @default-mode-references
   declared-modes rule (mode-1703/1704). The ABSENT case is not
   noted, although §3.5.3 @lists-defaulted-mode lists \"a defaulted mode attribute\" among
   the offending references: measured 2026-09-05, every XSLT30TS
   library package (use-package-*, accept-*, override-*) has mode-less
   templates and no <xsl:mode/>, and the suite expects them to
   compile — so the operative rule, Saxon's, is that only an EXPLICIT
   reference must be declared."
  ;; …and an ENCLOSING xsl:mode declares its own name as the default mode
  ;; of what it contains: spec:xslt-40#enclosing-modes “Enclosing Modes”, "xsl:apply-templates
  ;; instructions within the template rules of the enclosing mode default
  ;; to using the enclosing mode" — and so does a contained template's own
  ;; mode, which COMPILE-TEMPLATE-MODES takes from here (2026-10-13, P4).
  (loop for n in (module-element-chain elem)
        for value = (or (xsl-trim (default-mode-attr-of n))
                        (and (enclosing-mode-templates n)
                             (xsl-trim (attr-value n nil "name"))))
        when value
          return (note-mode-reference
                   (cond ((equal value "#unnamed") :default)
                         ((equal value "#default") :default)
                         ;; RESOLVED against N, the element that DECLARED
                         ;; the attribute — not ELEM, the apply-templates
                         ;; using it, whose own in-scope prefixes may
                         ;; differ.
                         (t (mode-name-key (resolve-component-name value n)))))
        finally (return :default)))

(defun effective-validation-s (elem type-s validation-s)
  "The raw validation string a validating instruction at ELEM acts
   under, given its own `type' and `validation' attribute strings
   (either may be NIL). XSLT 3.0 §25.4: the written `validation' when
   there is one; NOTHING when `type' is written (the two are exclusive
   and type= governs the assessment); otherwise the in-scope
   `[xsl:]default-validation', which is what makes the ABSENT
   attribute mean strip by default and preserve under a preserve scope.
   spec:xslt-30#validation (implements) “If both attributes are omitted, the effect is the same as specifying the validation attribute with the value specified in the [xsl:]default-validation attribute of the innermost containing element having such an attribute”
   The REC names the instructions the default reaches —
   spec:xslt-30#validation (implements) “The [xsl:]default-validation attribute defines the default value of the validation attribute of all xsl:element, xsl:attribute, xsl:copy, xsl:copy-of, xsl:document, and xsl:result-document instructions, and of the xsl:validation attribute of all literal result elements , appearing within its scope”
   and every one of them feeds its strings through here except
   xsl:attribute, for which preserve and strip are the same answer: a
   constructed attribute has no annotation to keep, and its own type=
   or validation= does not consult the default. The XTSE1505
   exclusivity check stays on the WRITTEN strings — type= beside a
   scoped preserve is legal and common (import-schema-008)."
  (cond (validation-s validation-s)
        (type-s nil)
        (t (effective-default-validation elem))))

(defun default-validation-attr-of (elem)
  "ELEM's default-validation, under the namespace rule: unqualified on
   an XSLT element, `xsl:default-validation` on a literal result
   element (§3.4)."
  (if (equal (nav:namespace-uri elem) +xsl-namespace+)
      (attr-value elem nil "default-validation")
      (attr-value elem +xsl-namespace+ "default-validation")))

(defun effective-default-validation (elem)
  "The `[xsl:]default-validation' in scope at ELEM — the nearest
   declaration on ELEM or an ancestor, as a string (\"preserve\" /
   \"strip\"), or NIL when none is declared. Scoped like expand-text
   and default-mode: XSLT 3.0 §25.4 takes the value from `the innermost
   containing element having such an attribute'. The walk stays inside
   ELEM's own document, which is the module boundary the same section
   draws — an included or imported module is parsed as its own tree, so
   an including module's default is never an ancestor here.
   spec:xslt-30#validation (implements) “This default applies within the containing stylesheet module or package: it does not extend to included or imported stylesheet modules or used packages”

   The value is checked where it is found — the REC admits two —
   spec:xslt-30#validation (implements) “The permitted values are preserve and strip”
   so `default-validation=\"lax\"' is XTSE0020 at the element that
   wrote it, not a silent strip. Unread until 2026-09-06: every
   `default-validation=\"preserve\"' resolved to strip, and a typed
   xsl:attribute inside a literal result element under it lost its
   annotation (XSLT30TS import-schema-002/003/008/197/199)."
  (loop for n in (module-element-chain elem)
        for value = (xsl-trim (default-validation-attr-of n))
        when value
          return (if (member value '("preserve" "strip") :test #'equal)
                     value
                     (xslt-compile-error
                       "XTSE0020 — [xsl:]default-validation must be ~
                        preserve or strip, got ~s" value))
        finally (return nil)))

(defun extension-prefixes-attr-of (elem)
  "The extension-element-prefixes value declared ON ELEM, or NIL.

   Two spellings, and both are load-bearing: an XSLT element carries
   `extension-element-prefixes`, a LITERAL result element carries
   `xsl:extension-element-prefixes`. Measured 2026-08-28 — a stylesheet
   declaring it either way had the declaration ignored entirely, so
   checking only one spelling would have closed half the door."
  (cond
    ;; xsl:* element -> unqualified attribute name.
    ((xsl-element-p elem)
     (attr-value elem nil "extension-element-prefixes"))
    ;; Literal result element -> xsl-namespaced attribute name.
    (t (attr-value elem +xsl-namespace+ "extension-element-prefixes"))))

(defun effective-extension-namespaces (elem)
  "The set of namespace URIs declared as EXTENSION namespaces in scope
   at ELEM, as a list of strings.

   Walks ancestors from ELEM upward, ACCUMULATING rather than stopping
   at the first — unlike EXPAND-TEXT-P next door, whose rule is
   `the first explicit value decides`. XSLT 3.0 §3.7 @first-explicit-value-decides makes each
   declaration additive over its own subtree, so an inner element does
   not shadow an outer one; taking the first would silently drop an
   extension namespace declared on xsl:stylesheet whenever a nested
   element declared another.

   `#default` names the default namespace, which for an extension
   prefix is meaningless (an extension instruction must be in a
   namespace), so it is skipped rather than resolved."
  (let ((uris '()))
    (loop for n in (module-element-chain elem)
          do (let ((value (extension-prefixes-attr-of n)))
               (when value
                 (dolist (prefix (split-whitespace value))
                   ;; `#default` names the DEFAULT namespace, not a
                   ;; prefix — XSLT 3.0 §3.7 @hash-default-alongside-ncnames lists it alongside NCNames.
                   ;; Resolving it (rather than skipping it, as the
                   ;; first draft did) is what makes an extension
                   ;; instruction in the default namespace recognised.
                   (let ((uri (nav:namespace-uri-for-prefix
                               n (if (string= prefix "#default") "" prefix))))
                     (when (and uri (plusp (length uri)))
                       (pushnew uri uris :test #'string=)))))))
    uris))

(defun extension-instruction-p (elem)
  "Is ELEM an extension instruction — an element whose namespace is
   declared as an extension namespace in scope?

   XSLT 3.0 §24.2: such an element is NOT a literal result element. It
   is evaluated by an implementation-supplied extension, and when none
   is available its xsl:fallback children run instead; with no
   fallback, err:XTDE1450 (XSLT 3.0 §24.2.3).

   Before 2026-08-28 nothing asked this question: the compiler's body
   dispatch was a two-way branch — XSLT namespace or literal result
   element — so an extension instruction was SERIALISED INTO THE
   OUTPUT. Found by measuring appendix F entry 4 while sweeping the
   XSLT implementation-defined checklist."
  (and (not (xsl-element-p elem))
       (let ((uri (nav:namespace-uri elem)))
         (and uri (plusp (length uri))
              (member uri (effective-extension-namespaces elem) :test #'string=)
              t))))

(defun non-fallback-content-p (elem)
  "Does ELEM have a sequence constructor in XTSE3185's sense — any
   child that is not an xsl:fallback element? Whitespace-only text is
   not content either (§4.2 strips it before this question is asked).
   `xsl:sequence, xsl:on-empty or xsl:on-non-empty has both a select
   attribute and a sequence constructor' — and §24.2.3's permission
   for xsl:fallback children means the constructor a select= excludes
   is what remains once those are set aside. Measured 2026-09-03: the
   first cut asked whether the COMPILED body was non-empty, and
   `<xsl:sequence select=\"1\"><xsl:fallback/></xsl:sequence>' raised."
  (some (lambda (c)
          (case (nav:node-type c)
            (:element (not (xsl-element-p c "fallback")))
            (:text (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return)
                                               (nav:string-value c)))))
            (t nil)))
        (nav:child-nodes elem)))

(defun compile-evaluate-trusted (elem)
  "xsl:evaluate's trusted attribute, compiled: spec:xslt-40#dynamic-xpath
   “Dynamic XPath Evaluation” gives it as `trusted? = { boolean }〔'no'〕' — an
   AVT boolean whose default is no — and spec:xslt-40#evaluate-static-context
   “Static context for the target expression”: `If the value is yes, the target expression has the same level of
   trust ... as the calling stylesheet. If the value is no, the target
   expression has no access to external resources'. NIL when absent (a 3.0
   stylesheet's model has no such attribute and refuses it, XTSE0090); a
   LITERAL value outside yes/no/true/false/1/0 is XTSE0020 here, as
   schema-aware's is, and one in braces is judged at run time
   (%EVALUATE-TRUSTED-P; decision of 2026-11-10, internal record of 2026-11-09)."
  (let ((s (attr-value elem nil "trusted")))
    (when (and s
               (not (find #\{ s))
               (not (member (xsl-trim s) '("yes" "no" "true" "false" "1" "0") :test #'string=)))
      (xslt-compile-error
        "XTSE0020 — xsl:evaluate trusted=~S is not one of yes/no/true/false/1/0" s))
    (and s (compile-avt s))))

(defun compiled-fallback-body (elem)
  "ELEM's xsl:fallback children compiled as ONE sequence constructor,
   or NIL when ELEM has no xsl:fallback child.

   THE DISTINCTION THE CALLERS NEED IS `has an xsl:fallback child',
   NOT `has fallback content'. XSLT 3.0 §24.2.3 and §10.4.4 @both-branch-on-fallback both branch on the
   CHILD's presence, so an EMPTY <xsl:fallback/> must take the fallback
   route and produce nothing — it must not raise the error for having
   none. A bare `(loop … append …)' cannot express that: an empty
   fallback and an absent one both compile to NIL, and the caller then
   reports the error for a stylesheet that plainly wrote the child.
   Hence the explicit no-op body. Found 2026-08-30 by the cc-ratchet,
   which objected to the inline loop and sent this back to be named.

   Two callers, one rule: extension instructions (§24.2) and
   xsl:evaluate while dynamic evaluation is disabled (§10.4.4 @dynamic-evaluation-disabled). They
   differ in WHEN they ask — the first knows at compile time that no
   extension is available, the second cannot know until run time — but
   not in what fallback processing IS."
  (let ((fallbacks (remove-if-not
                    (lambda (c) (and (eq (nav:node-type c) :element)
                                     (xsl-element-p c "fallback")))
                    (nav:child-nodes elem))))
    (when fallbacks
      (or (loop for fb in fallbacks
                append (let* ((*compile-effective-version* (fallback-compile-version fb))
                              (ck:*language-version* (region-language-version)))
                         (compile-sequence-constructor fb)))
          (list (list :sequence))))))

(defun template-extension-argument-xpath (value as-type)
  "The XPath text a template-calling extension instruction's attribute
   VALUE becomes, given the called parameter's declared AS-TYPE (NIL when
   undeclared). spec:xslt-40#invoking-templates-with-extension-instructions “Invoking Named Templates using Extension Instructions” Invoking Named Templates using Extension
   Instructions, its three cases: `If the declared type is xs:boolean,
   with no occurrence indicator, then the attribute is treated as an
   attribute value template whose effective value (after whitespace
   trimming) must be one of yes, true, or 1, or no, false, or 0' (else
   XTDE0030, the code for an AVT's value outside the permitted ones); `If
   the declared type is any other atomic or union type, with no
   occurrence indicator, then the attribute is treated as an attribute
   value template, and its effective value is treated as an
   xs:untypedAtomic item'; `In all other cases … the attribute is treated
   as an XPath expression' (AVT-AS-XPATH for the templates).

   Which type AS-TYPE (a canonical as= string) declares is asked of the
   as= side's one source of identity, %AS-ITEM-TYPE-IDENTITY, on the item
   type the XPath parser read (the declaration's plan), with no occurrence
   indicator — never decided by its spelling (discipline guard 28)."
  (let* ((sequence-type (and as-type (as-plan-sequence-type (as-plan-for as-type))))
         (name (and (null (third sequence-type))
                    (atomic-item-type-name (second sequence-type))))
         (identity (and name (%as-item-type-identity name))))
    (cond
      ((eq identity :boolean)
       (format nil "let $Q{~a}b := normalize-space(~a) return ~
                    if ($Q{~a}b = ('yes', 'true', '1')) then true() ~
                    else if ($Q{~a}b = ('no', 'false', '0')) then false() ~
                    else error(QName('http://www.w3.org/2005/xqt-errors', 'err:XTDE0030'), ~
                    'the value of a boolean template parameter must be yes, true, 1, no, false or 0')"
               +xsl-namespace+ (avt-as-xpath value) +xsl-namespace+ +xsl-namespace+))
      (identity
       (format nil "Q{http://www.w3.org/2001/XMLSchema}untypedAtomic(~a)" (avt-as-xpath value)))
      (t value))))

(defun compile-template-extension-call (elem)
  "The (:call-template NAME WITH-PARAMS) an extension instruction ELEM
   stands for when, at effective version 4.0 or later, a named template
   has ELEM's expanded name — else NIL. spec:xslt-40#invoking-templates-with-extension-instructions “Invoking Named Templates using Extension Instructions” Invoking Named
   Templates using Extension Instructions: `The name of the instruction
   must match the name of the called template, and the names of its
   attributes (other than standard attributes) are matched against the
   names of the template's parameters.' and `If an instruction is
   recognized as an implicit call on a named template, then the static
   and dynamic rules that apply are the same as if it were expanded into
   an xsl:call-template instruction' — so the call is noted with its
   with-params for CHECK-TEMPLATE-REFERENCES (XTSE0650 cannot arise;
   XTSE0690 for a required parameter no attribute supplies, XTSE0680 for
   an attribute naming no parameter), and each value is read by its
   parameter's declared type (TEMPLATE-EXTENSION-ARGUMENT-XPATH). Bodies
   compile after every header is filed (SCHEDULE-DEFERRED-BODY), so the
   named table is complete here. Standard attributes are those in the
   XSLT namespace. 2026-10-12.

   Names are IDENTITIES, not text (discipline guard 26, invariant I2):
   NAV:NAME of ELEM and of each attribute is already the symbol
   RESOLVE-COMPONENT-NAME / RESOLVE-VARIABLE-NAME intern for that
   expanded name, and the XSLT namespace is a PACKAGE test against
   *XSL-VOCABULARY-PACKAGE*, as XSL-ELEMENT-SYMBOL-OF asks it."
  (when (and (xslt-40-compile-p) *compile-state*)
    (let* ((name (nav:name elem))
           (tmpl (gethash name (compile-state-named *compile-state*))))
      (when tmpl
        (let ((with-params
                (loop for a in (nav:attributes elem)
                      for pname = (nav:name a)
                      unless (eq (symbol-package pname) *xsl-vocabulary-package*)
                        collect (let* ((param (find (xeval:name-symbol pname) (xslt-template-params tmpl)
                                                    :key (lambda (p) (xeval:name-symbol (second p)))))
                                       (text (template-extension-argument-xpath
                                              (nav:string-value a) (and param (fifth param)))))
                                  ;; compiled on ELEM, the attribute's containing
                                  ;; element, whose namespaces are its static
                                  ;; context (spec:xslt-30#static-context): until
                                  ;; internal record of 2026-12-07 on the enclosing element, so
                                  ;; `S:p=\"$S:p\"' with xmlns:S on ELEM resolved
                                  ;; only through the transform-wide union at run
                                  ;; time (xslt40 call-template-ext-0703)
                                  (list pname (list :xpath (let ((*compile-element* elem))
                                                             (compile-xpath text)))
                                        nil nil)))))
          (list :call-template (note-template-reference name with-params elem) with-params))))))

(defun compile-implemented-extension-instruction (elem)
  "The IR ELEM's implementation compiles it to, when ELEM is an extension
   element this processor implements and the host does not withhold
   (FN::EXTENSION-ELEMENT-IMPLEMENTATION, the registry fn:element-available
   asks: exsl:document, decision of 2026-11-29) — else NIL."
  (let ((implementation (cl-xml-vocabularies/fn::extension-element-implementation
                         (nav:namespace-uri elem) (nav:local-name elem))))
    (and implementation (funcall implementation elem))))

(defun compile-extension-instruction (elem)
  "IR for an extension instruction.

   This engine supplies NO extension mechanism for stylesheets (appendix
   F entries 4, 49-51 record that as the declared choice). It implements
   ONE extension element of its own, EXSLT common's exsl:document (decision
   1084, internal record of 2026-11-29), registered in FN::*EXTENSION-ELEMENTS*: an element
   with an implementation (FN::EXTENSION-ELEMENT-IMPLEMENTATION, the one
   fn:element-available asks) is compiled by it, before a named template of
   the same name — spec:xslt-40#invoking-templates-with-extension-instructions
   “Invoking Named Templates using Extension Instructions”: `if an external
   implementation of an extension instruction is available to the
   implementation, then that takes precedence over the existence of a named
   template with a matching name'. Every other extension instruction is
   `not available` and the XSLT 3.0 §24.2.3 (Fallback) rule reduces to:
   evaluate the xsl:fallback children if there are any, otherwise raise
   err:XTDE1450.

   The fallback children are compiled as an ordinary sequence
   constructor, which is exactly what they are — the point of
   xsl:fallback is that its content is normal XSLT.

   Since 2026-10-12, at effective version 4.0 or later, an extension
   instruction named like a named template is a call on it first
   (COMPILE-TEMPLATE-EXTENSION-CALL, spec:xslt-40#invoking-templates-with-extension-instructions “Invoking Named Templates using Extension Instructions”) — this engine has
   no external implementations to take precedence over it."
  (or (compile-implemented-extension-instruction elem)
      (compile-template-extension-call elem)
      (let ((body (compiled-fallback-body elem)))
        (if body
            (list* :sequence body)
            (list :extension-instruction-unavailable
                  (or (nav:qualified-name elem) (nav:local-name elem)))))))

(defun %schema-role-region (child ir)
  "IR, compiled from the body element CHILD, wrapped (:schema-role SCOPE IR)
   when CHILD carries an [xsl:]schema-role of its own: at run time it and
   its subtree validate against that role's schemas, and see its types —
   spec:xslt-40#validation (implements) “The relevant schema may be selected using the [xsl:]schema-role attribute of the instruction itself, or of a containing element.”
   A variable's IR is left unwrapped (its binding is scoped across its
   siblings, EXECUTE-BODY's); its expressions were compiled in the role
   all the same. Every other IR is returned as it is (internal record of 2026-10-29 S4)."
  (let ((scope (and *compile-state* (schema-role-attribute child)
                    (element-schema-role-scope child))))
    (if (and scope (consp ir) (not (eq (car ir) :variable)))
        (list :schema-role scope ir)
        ir)))

(defun %strict-validation-target (child)
  "(URI . LOCAL) of the element CHILD constructs under validation=\"strict\"
   when both are known at compile time — a literal result element with
   xsl:validation=\"strict\", or an xsl:element with validation=\"strict\", a
   name with no value template and no namespace attribute — else NIL."
  (flet ((strict-p (value) (and value (string= (xsl-trim value) "strict"))))
    (cond ((xsl-element-p child "element")
           (let ((name (attr-value child nil "name")))
             (when (and (strict-p (attr-value child nil "validation")) name
                        (not (find #\{ name)) (not (attr-value child nil "namespace")))
               (let* ((colon (position #\: name))
                      (uri (if colon
                               (lookup-namespace-for-prefix child (subseq name 0 colon))
                               (lookup-default-namespace child))))
                 (cons (or uri "") (if colon (subseq name (1+ colon)) name))))))
          ((and (not (xsl-element-p child)) (strict-p (attr-value child +xsl-namespace+ "validation")))
           (cons (or (nav:namespace-uri child) "") (nav:local-name child))))))

(defun %check-static-strict-declaration (child)
  "XTTE1512 at compile time for an element CHILD constructs under strict
   validation (%STRICT-VALIDATION-TARGET) in a NAMED schema role whose
   schemas declare no such top-level element —
   spec:xslt-40#err-XTTE1512 (implements) “As with other type errors, the error may be raised statically if it can be detected statically.”
   (import-schema-207: <a xsl:schema-role=\"beta\" xsl:validation=\"strict\">,
   role beta declaring only beta:b). Only in a named role: in the unnamed
   role the error stays the run-time one it has always been, so no
   stylesheet without roles changes (internal record of 2026-10-29 S3). A role no declaration
   names is XTSE4045's, which CHECK-SCHEMA-ROLES raises (import-schema-210)."
  (let ((role (and *compile-state* (element-effective-schema-role child))))
    (when (and role (assoc role (compile-state-role-schemas *compile-state*) :test #'string=))
      (let ((target (%strict-validation-target child)))
        (when (and target
                   (not (%global-element-declared-p (car target) (cdr target)
                                                    (element-in-scope-schemas child))))
          (let ((*compile-element* child))
            (xslt-compile-error
             "XTTE1512 — validation=\"strict\" for Q{~a}~a, which schema role ~s declares no top-level element for"
             (car target) (cdr target) role)))))))

(defun compile-body-element (child)
  "The ONE body dispatch: XSLT instruction, extension instruction, or
   literal result element.

   Extracted 2026-08-28 because the same two-way branch was written out
   at FIVE call sites, and the extension arm had to be added to every
   one of them or to none — the per-door split this codebase keeps
   repairing. One function, five callers, and a door that cannot be
   half-open.

   Also the INSTRUCTION boundary for *STATIC-ERROR-POLICY* :ALL
   (2026-09-05): a broken instruction is recorded and becomes a no-op,
   and its siblings are still compiled and checked.

   And the boundary at which an instruction's own `version' attribute
   takes effect (XSLT 3.0 §3.8: on any XSLT element, governing its
   subtree) — read here since 2026-09-07 so that an instruction
   processed with XSLT 1.0 behavior is recorded in the compile state's
   BC-INSTRUCTIONS for the streamability analysis (§3.9: roaming and
   free-ranging, whatever §19 says; XSLT30TS streamable-141)."
  ;; its whole static context, the [xsl:]version included (WITH-ELEMENT-STATIC-CONTEXT,
  ;; decision of 2026-12-07): until internal record of 2026-12-07 a literal result element's own no-namespace `version'
  ;; (a result attribute) was read here as its effective version
  (with-element-static-context (child)
    (with-static-error-boundary (child (list :sequence))
      ;; XSLT 4.0 schema roles (internal record of 2026-10-29): a strict validation the role
      ;; cannot satisfy is refused here, and an element carrying a
      ;; schema-role is a run-time region (%SCHEMA-ROLE-REGION, below)
      (%check-static-strict-declaration child)
      (let ((ir (register-instruction-location
                 (cond
                   ;; xsl:fallback reaching the BODY means its parent instruction is
                   ;; available — an unavailable extension instruction never gets
                   ;; here, COMPILE-EXTENSION-INSTRUCTION having compiled its
                   ;; fallback children directly. XSLT 3.0 §23.2: it then `has no
                   ;; effect`, so it compiles to nothing.
                   ;;
                   ;; Handled HERE rather than in COMPILE-XSL-INSTRUCTION because
                   ;; that function sits on a cyclomatic ratchet at its ceiling, and
                   ;; a body-level no-op is a body-level concern.
                   ((xsl-element-p child "fallback") (list :sequence))
                   ;; xsl:fork (XSLT 3.0 §16.1): "the result of the xsl:fork
                   ;; instruction is the sequence concatenation of the results of
                   ;; evaluating each of its children, in order" — for a processor
                   ;; that does not stream, exactly a sequence constructor. Kept as
                   ;; its own head because XSLT 3.0 §19.8.4.20 classifies it by its
                   ;; own rule, and xsl:for-each-group reads whether it is a fork's
                   ;; child (streamability.lisp). Implemented 2026-09-07; until
                   ;; then the element fell through to XSLT-NOT-IMPLEMENTED. Here
                   ;; and not in COMPILE-XSL-INSTRUCTION for the reason xsl:fallback
                   ;; is: that function sits at its complexity ceiling.
                   ((xsl-element-p child "fork") (cons :fork (compile-sequence-constructor child)))
                   ((xsl-element-p child) (compile-xsl-instruction child))
                   ((extension-instruction-p child) (compile-extension-instruction child))
                   (t (compile-literal-result-element child)))
                 child)))
        (when (and *compile-state* (consp ir) (bc-compile-p))
          (setf (gethash ir (compile-state-bc-instructions *compile-state*)) t))
        (%schema-role-region child ir)))))

(defun effective-expand-text-p (elem)
  "T iff `expand-text` is in effect for ELEM under the §5.8
   inheritance rule. Walks ancestors from ELEM upward (inclusive);
   the first explicit value decides; default off.

   expand-text is typed `boolean` in the grammar (accepting
   yes/true/1, not just the literal string \"yes\" this used to
   require) — `(equal value \"yes\")` silently treated
   `expand-text=\"1\"` (next-match-035's own spelling) as absent,
   falling through the whole ancestor walk to the default-off case.

   The default is on in a 4.0 simplified module: spec:xslt-40#simplified-stylesheet “Simplified Stylesheet Modules”, `If the
   xsl:version attribute is omitted, or is set to 4.0 or a larger value,
   then the expand-text attribute defaults to true' — the outermost
   element of the chain, asked of SIMPLIFIED-MODULE-VERSION."
  (let ((chain (module-element-chain elem)))
    (loop for n in chain
          for value = (expand-text-attr-of n)
          when value
            return (xsl-yes-p value)
          finally (return (let ((v (simplified-module-version (car (last chain)))))
                            (and v (xslt-40-compile-p v) t))))))

(defun expand-text-attr-of (elem)
  "Read the expand-text attribute off ELEM under the namespace rule.
   Returns the string value, or NIL if not declared on ELEM."
  (cond
    ;; xsl:* element → unqualified attribute name.
    ((equal (nav:namespace-uri elem) +xsl-namespace+)
     (attr-value elem nil "expand-text"))
    ;; Otherwise → xsl-namespaced attribute name.
    (t (attr-value elem +xsl-namespace+ "expand-text"))))

(defun whitespace-only-p (s)
  (and (stringp s)
       (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
              s)))

(defparameter +xslt-instruction-names+
  '("analyze-string" "apply-imports" "apply-templates" "assert" "attribute"
    "break" "call-template" "catch" "choose" "comment" "copy" "copy-of"
    "document" "element" "evaluate" "fallback" "for-each" "for-each-group" "if"
    "iterate" "message" "namespace" "next-iteration" "next-match"
    "number"
    "map" "map-entry"
    "on-completion" "perform-sort" "processing-instruction"
    "result-document" "sequence" "text" "try" "value-of" "variable"
    "where-populated"
    ;; §8.4.2 / §8.4.3 (2026-09-03): conditional content
    "on-empty" "on-non-empty")
  "The xsl: elements usable as INSTRUCTIONS — what fn:element-available
   answers about.

   Not the xsl vocabulary package, which is the whole implemented
   element set: xsl:template, xsl:output and xsl:param are in it and
   are not instructions. Not COMPILE-XSL-INSTRUCTION's dispatch either,
   whose clauses are code rather than data. So it is a list, and the
   drift it can suffer is one direction only — a new instruction that
   nobody adds here reports UNAVAILABLE, which understates the engine
   rather than lying about it.

   `evaluate` was missing until 2026-08-29, ten days after the
   instruction landed — the drift this docstring predicted, in the
   direction it predicted. It cost more than an understatement,
   because §10.4.4 makes element-available('xsl:evaluate') a
   FOUR-answer question and a missing name answers all four `false`:
   three wrong, and the fourth right for the wrong reason. Membership
   here says the compiler implements the instruction; whether it is
   currently AVAILABLE is FN:ELEMENT-AVAILABLE's question and is asked
   of DYNAMIC-EVALUATION-AVAILABLE-P.")

(setf cl-xml-vocabularies/fn::*xslt-instruction-names*
      +xslt-instruction-names+)

;; …and every xsl: element implemented at all, declarations included, which
;; XSLT 3.0's fn:element-available also answers true for (see
;; FN::*XSLT-ELEMENT-NAMES*). The DEFINED set filtered by the vocabulary:
;; an element XSLT defines that this processor lacks stays false.
(setf cl-xml-vocabularies/fn::*xslt-element-names*
      (remove-if-not #'xsl-element-symbol *xslt-defined-elements*))

(defun compile-for-each-instruction (elem)
  "xsl:for-each → (:for-each select-ir sorts body). `select` is
   required (XTSE0010); xsl:sort children are compiled apart from the
   body."
  (let* ((select-s (attr-value elem nil "select"))
         (select-ir (when select-s (compile-xpath select-s))))
    (unless select-ir
      (xslt-compile-error "XTSE0010 — xsl:for-each requires `select`"))
    (list :for-each select-ir
          (compile-xsl-sorts elem)
          (compile-sequence-constructor-skipping-sorts elem))))

(defun compile-conditional-instruction (elem local-sym)
  "xsl:on-empty / xsl:on-non-empty (XSLT 3.0 §8.4.2, §8.4.3): `the same
   content model as xsl:sequence ... the select attribute and the
   contained sequence constructor are mutually exclusive [see ERR
   XTSE3185]'. Compiled to (:on-empty select-ir body) /
   (:on-non-empty select-ir body); WRAP-CONDITIONAL-CONTENT turns any
   body holding one into a :conditional-content op, where §8.4.4 runs."
  (let* ((select-s (attr-value elem nil "select"))
      (body (compile-sequence-constructor elem)))
    (when (and select-s (non-fallback-content-p elem))
      (xslt-compile-error
        "XTSE3185 — xsl:~a: the select attribute and the contained sequence constructor are mutually exclusive"
        (nav:local-name elem)))
    (list (if (eq local-sym (xsl-elt "on-empty")) :on-empty :on-non-empty)
      (and select-s (compile-xpath select-s))
      body)))

(defun compile-xsl-if (elem)
  "xsl:if, as (:if test-ir body) — or, where XSLT-40-COMPILE-P and the
   element has a then or an else attribute, as the
   (:choose (:when test-ir then-body) (:otherwise else-body)) the draft
   calls it equivalent to. spec:xslt-40#xsl-if “Conditional Processing with xsl:if” Conditional Processing with
   xsl:if: `If the xsl:if element has a then attribute, then it must have
   no children' (XTSE0010, the content rule; 4.0 corpus choose-4004); on
   a true test `If there is a then attribute, the expression in the then
   attribute is evaluated … If there is a non-empty sequence constructor,
   it is evaluated'; on a false one `If there is an else attribute, the
   expression in the else attribute is evaluated … Otherwise, the result
   of the xsl:if instruction is the empty sequence.' — and `<xsl:if
   test=\"C\" then=\"X\" else=\"Y\"/> can equivalently be written …
   <xsl:choose><xsl:when test=\"C\" select=\"X\"/><xsl:otherwise
   select=\"Y\"/></xsl:choose>'. Below 4.0 the two attributes are not
   xsl:if's (the validator's XTSE0090). Split out of
   COMPILE-XSL-INSTRUCTION 2026-10-12."
  (let* ((test-s (attr-value elem nil "test"))
         (test-ir (when test-s (compile-xpath test-s)))
         (then-s (and (xslt-40-compile-p) (attr-value elem nil "then")))
         (else-s (and (xslt-40-compile-p) (attr-value elem nil "else"))))
    (unless test-ir (xslt-compile-error "XTSE0010 — xsl:if requires `test`"))
    (when (and then-s (%non-empty-content-p elem))
      (xslt-compile-error "XTSE0010 — xsl:if with a then attribute must have no children"))
    (flet ((select-body (s) (list (list :xsl-sequence (compile-xpath s)))))
      (if (or then-s else-s)
          (list :choose
                (list :when test-ir (if then-s
                                        (select-body then-s)
                                        (compile-sequence-constructor elem)))
                (list :otherwise (and else-s (select-body else-s))))
          (list :if test-ir (compile-sequence-constructor elem))))))

(defun compile-xsl-sequence-instruction (elem)
  "xsl:sequence select=\"EXPR\" evaluates EXPR and copies its items into
   the result — preserving node identity and types (unlike xsl:value-of
   which stringifies). Body-form is also legal but only contains
   xsl:fallback (per §24.2.3). (:xsl-sequence ir) for the select case,
   (:sequence body) for the body case.

   XSLT 4.0's as attribute wraps either in (:xsl-sequence-as AS BODY),
   4.0 only (XSLT-40-COMPILE-P; below it the validator's XTSE0090).
   spec:xslt-40#constructing-sequences “The xsl:sequence Instruction”: `Evaluate the expression
   in the select attribute if present, or the contained sequence
   constructor otherwise. Call the result T. Use the coercion rules to
   convert T to the sequence type appearing in the as attribute,
   defaulting to item()*.' The draft names no code of its own, so a
   failure is the coercion rules' XPTY0004 (EXEC-XSL-SEQUENCE-AS), and a
   select no value of which can convert is refused here with the same
   code (%CHECK-STATIC-AS-TYPE; 4.0 corpus sequence-2501..2503)."
  (let* ((select-s (attr-value elem nil "select"))
         (as-s (and (xslt-40-compile-p) (attr-value elem nil "as")))
         (as-type (and as-s (canonical-as-type as-s elem)))
         (body (compile-sequence-constructor elem)))
    (when (and select-s (non-fallback-content-p elem))
      (xslt-compile-error
        "XTSE3185 — xsl:sequence has both a select attribute and a sequence constructor"))
    (let ((instr (if select-s
                     (list :xsl-sequence (compile-xpath select-s))
                     (cons :sequence body))))
      (cond ((null as-type) instr)
            (t (when select-s
                 (%check-static-as-type (second instr) as-type "XPTY0004" "xsl:sequence"))
               ;; AS is the declaration's plan, not its string: the
               ;; instruction's door, its one reader, converts by it with no
               ;; lookup (internal record of 2026-12-16)
               (list :xsl-sequence-as (declaration-as-plan as-type) (list instr)))))))

(defun compile-xsl-select (elem)
  "xsl:select, spec:xslt-40#select-instruction “The xsl:select Instruction”, as the
   (:xsl-sequence ir) of xsl:sequence — no IR of its own. The draft, rule
   by rule: `Let E be the string value of the last text node child of the
   instruction, if any. If E is absent, zero-length, or consists entirely
   of whitespace, then let V be the empty sequence. Otherwise, let V be the
   result of evaluating E as an XPath expression in the current static and
   dynamic context. The result of the xsl:select instruction is the result
   of using the coercion rules to convert V to the type appearing in the as
   attribute, defaulting to item()*.' The coercion rules are those of a
   function's argument, so an as= is compiled as the argument of an inline
   function whose parameter has that type — `function($v as T) { $v }(E)'
   — and a failure is that call's XPTY0004. `An xsl:fallback instruction
   may be preceded by a text node consisting entirely of whitespace, but
   must not be preceded by a text node containing non-whitespace
   characters' — XTSE0010, the content rule (4.0 corpus seqtor-134).
   2026-10-12."
  (let* ((children (nav:child-nodes elem))
         (texts (remove-if-not (lambda (c) (eq (nav:node-type c) :text)) children))
         (last-text (car (last texts)))
         (fallback (position-if (lambda (c) (and (eq (nav:node-type c) :element)
                                                 (xsl-element-p c "fallback")))
                                children))
         (as-s (attr-value elem nil "as"))
         (e (and last-text (nav:string-value last-text))))
    ;; `<!-- Content: (xsl:fallback*#PCDATA) -->': no other element (seqtor-128)
    (when (some (lambda (c) (and (eq (nav:node-type c) :element)
                                 (not (xsl-element-p c "fallback"))))
                children)
      (xslt-compile-error
       "XTSE0010 — xsl:select may contain only text and xsl:fallback elements"))
    (when (and fallback
               (some (lambda (c) (and (eq (nav:node-type c) :text)
                                      (not (whitespace-only-p (nav:string-value c)))))
                     (subseq children 0 fallback)))
      (xslt-compile-error
       "XTSE0010 — xsl:select: an xsl:fallback child is preceded by a non-whitespace text node"))
    (let ((expr (if (or (null e) (whitespace-only-p e)) "()" e)))
      (list :xsl-sequence
            (compile-xpath
             (if as-s
                 (format nil "function($Q{~a}select as ~a) { $Q{~a}select }((~a~%))"
                         +xsl-namespace+ as-s +xsl-namespace+ expr)
                 expr))))))

(defun compile-xsl-switch (elem)
  "xsl:switch, spec:xslt-40#xsl-switch “Conditional Processing with xsl:switch”, as
   its own IR, (:switch SELECT-IR COLLATION BRANCH …): the BRANCHes are
   xsl:choose's — (:when TEST-IR BODY) and (:otherwise BODY) from
   COMPILE-CHOOSE-BRANCHES, whose bodies already read the 4.0 select
   attribute (COMPILE-SELECT-OR-CONTENT) — and COLLATION is the default
   collation URI in scope at ELEM, or NIL, for the comparison the draft
   makes `using the rules of the XPath = operator, using the default
   collation that is in scope for the xsl:switch instruction'
   (SWITCH-SELECTED-BODY runs it). Its own head rather than a desugaring
   to xsl:choose over a hidden variable: `The select expression of the
   xsl:switch element is evaluated' once, and a hidden binding would be a
   variable every IR walker sees.
   The content model, `(xsl:when+, xsl:otherwise?, xsl:fallback*)', is
   XTSE0010's (4.0 corpus switch-901: an xsl:fallback before an
   xsl:when); `Any xsl:fallback children are ignored by an XSLT 4.0
   processor'. 2026-10-13 (P2)."
  (let ((stage :when) (whens 0))
    (dolist (c (nav:child-nodes elem))
      (case (nav:node-type c)
        (:text (unless (whitespace-only-p (nav:string-value c))
                 (xslt-compile-error "XTSE0010 — xsl:switch may not contain text")))
        (:element
         (let ((next (cond ((xsl-element-p c "when") (and (eq stage :when) :when))
                           ((xsl-element-p c "otherwise") (and (eq stage :when) :otherwise))
                           ((xsl-element-p c "fallback") (and (plusp whens) :fallback)))))
           (unless next
             (xslt-compile-error
              "XTSE0010 — xsl:switch: its content is (xsl:when+, xsl:otherwise?, ~
               xsl:fallback*), and xsl:~a may not appear here (spec:xslt-40#xsl-switch “Conditional Processing with xsl:switch”)"
              (nav:local-name c)))
           (when (eq next :when) (incf whens))
           (setf stage next)))))
    (when (zerop whens)
      (xslt-compile-error "XTSE0010 — xsl:switch requires at least one xsl:when (spec:xslt-40#xsl-switch “Conditional Processing with xsl:switch”)"))
    (list* :switch
           (compile-xpath (required-attribute elem "select" "xsl:switch"))
           (element-in-scope-default-collation elem)
           (compile-choose-branches elem))))

(defun compile-xsl-array (elem)
  "xsl:array, spec:xslt-40#array-construction “Array Construction”: `<xsl:array for-each? =
   expression select? = expression>', compiled to (:array FOR-EACH-IR
   SELECT-IR BODY) for EXEC-ARRAY. `If the xsl:array instruction has a
   select attribute then the sequence constructor must be empty, except
   for any xsl:fallback instructions (which an XSLT 4.0 processor ignores)
   [see ERR XTSE3185]' — NON-FALLBACK-CONTENT-P, xsl:sequence's own
   reading of that rule. X40b, 2026-10-17."
  (let ((for-each-s (attr-value elem nil "for-each"))
        (select-s (attr-value elem nil "select")))
    (when (and select-s (non-fallback-content-p elem))
      (xslt-compile-error
       "XTSE3185 — xsl:array has both a select attribute and a sequence constructor"))
    (list :array
          (and for-each-s (compile-xpath for-each-s))
          (and select-s (compile-xpath select-s))
          (compile-sequence-constructor elem))))

(defun compile-xsl-array-member (elem)
  "xsl:array-member, spec:xslt-40#array-construction “Array Construction”: `<xsl:array-member select? =
   expression>', compiled to (:array-member SELECT-IR BODY) for
   EXEC-ARRAY-MEMBER. `If the xsl:array-member instruction has a select
   attribute then the sequence constructor must be empty, except for any
   xsl:fallback instructions (which an XSLT 4.0 processor ignores) [see
   ERR XTSE3185]'. X40b, 2026-10-17."
  (let ((select-s (attr-value elem nil "select")))
    (when (and select-s (non-fallback-content-p elem))
      (xslt-compile-error
       "XTSE3185 — xsl:array-member has both a select attribute and a sequence constructor"))
    (list :array-member
          (and select-s (compile-xpath select-s))
          (compile-sequence-constructor elem))))

(defun compile-xslt-40-instruction (elem)
  "The IR of ELEM when it is an XSLT 4.0 instruction with a compiler of
   its own — xsl:switch (spec:xslt-40#xsl-switch “Conditional Processing with xsl:switch”, COMPILE-XSL-SWITCH), xsl:array and
   xsl:array-member (spec:xslt-40#array-construction “Array Construction”) — else NIL. One clause in
   COMPILE-XSL-INSTRUCTION for all three, whose CC the ratchet holds; it
   is reached only for an element the version in force defines
   (XSL-ELEMENT-IN-FORCE-P). X40b, 2026-10-17."
  (cond ((xsl-element-p elem "switch") (compile-xsl-switch elem))
        ((xsl-element-p elem "array") (compile-xsl-array elem))
        ((xsl-element-p elem "array-member") (compile-xsl-array-member elem))))

(defparameter +result-document-serialization-attributes+
  (mapcar #'car +output-spec-attribute-accessors+)
  "The serialization attributes of xsl:result-document this engine's
   output definition holds a parameter for — the names of
   +OUTPUT-SPEC-ATTRIBUTE-ACCESSORS+ (builder.lisp). XSLT 3.0 §25.1 @serialization-attribute-list
   declares each of them `{ … }', an attribute value template, so they
   are captured as AVTs and read at run time through the same parser
   as an xsl:output declaration (OUTPUT-SPEC-FROM-READER), then laid
   over the definition format= names by OVERRIDE-OUTPUT-SPEC.
   use-character-maps is not among them: it is an eqnames attribute,
   resolved statically. The others §25.1 @others-resolved-dynamically lists (byte-order-mark,
   escape-uri-attributes, html-version, normalization-form,
   suppress-indentation, undeclare-prefixes, parameter-document) have
   no parameter in the output definition yet and are recorded open
   (backlog_serialization_revealed).")

(defun %result-document-attribute-name (parameter)
  "The xsl:result-document attribute that carries serialization PARAMETER:
   its own name, except `version', which on an XSLT element is the
   standard attribute — XSLT 3.0 §25.1 names the serialization parameter's
   attribute `output-version' there."
  (if (string= parameter "version") "output-version" parameter))

(defun %result-document-serialization-avts (elem)
  "The serialization attributes present on an xsl:result-document ELEM
   as an alist (local-name . AVT), in the order of
   +RESULT-DOCUMENT-SERIALIZATION-ATTRIBUTES+; empty when the
   instruction names none, which is what lets EXEC-RESULT-DOCUMENT
   leave a plain `<xsl:result-document href=…>' on the stylesheet's
   unnamed output definition without a merge.

   A FIXED value (no `{') is judged now against its lexical space, by
   the run-time door's own function (%CHECK-RESULT-DOCUMENT-ATTRIBUTE-
   VALUES, called — its table lives in instructions.lisp, after this
   file): `html-version=\"five\"' is XTSE0020 whether or not the
   instruction runs (result-document-0243: RUNTIME-ONLY until slice 4).
   Since internal record of 2026-12-06 every serialization attribute is judged so, by
   internal record of 2026-12-05's one domain predicate (XTSE0020; SEPM0016 for doctype-system
   and encoding), and an unbound prefix in a static QName is XTSE0280."
  (%check-result-document-attribute-values
   (loop for name in +result-document-serialization-attributes+
         for raw = (attr-value elem nil (%result-document-attribute-name name))
         when (and raw (not (find #\{ raw)))
           collect (cons name raw))
   nil
   (result-document-namespace-bindings elem))
  (append
   (loop for name in +result-document-serialization-attributes+
         for avt = (attr-avt elem nil (%result-document-attribute-name name))
         when avt collect (cons name avt))
   ;; parameter-document (XSLT 3.0 §25.1, `{ uri }'): no slot of its
   ;; own — %RESULT-DOCUMENT-SPEC dereferences it at run time.
   (let ((pd (attr-avt elem nil "parameter-document")))
     (and pd (list (cons "parameter-document" pd))))))

(defparameter +xslt-instruction-elements+
  '("analyze-string" "apply-imports" "apply-templates" "assert" "attribute"
    "break" "call-template" "choose" "comment" "copy" "copy-of" "document"
    "element" "evaluate" "fallback" "for-each" "for-each-group" "fork" "if"
    "iterate" "map" "map-entry" "merge" "message" "namespace"
    "next-iteration" "next-match" "number" "on-empty" "on-non-empty"
    "perform-sort" "processing-instruction" "result-document" "sequence"
    "source-document" "text" "try" "value-of" "variable" "where-populated")
  "The XSLT 3.0 elements whose element syntax says `Category:
   instruction' — spec-queries' :instruction-elements answer, and its
   CHECK holds the two equal both ways. COMPILE-XSL-INSTRUCTION's last
   clause reads it: an XSLT element that reaches the instruction compiler
   and is NOT one of these is XTSE0010 (a declaration in a sequence
   constructor: package-903's xsl:expose, package-904's xsl:use-package),
   while one that IS here and has no clause is genuinely not implemented
   (xsl:merge).")

(defparameter +xslt-40-instruction-elements+
  '("analyze-string" "apply-imports" "apply-templates" "array" "array-member"
    "assert" "attribute" "break" "call-template" "choose" "comment" "copy"
    "copy-of" "document" "element" "evaluate" "fallback" "for-each"
    "for-each-group" "fork" "if" "iterate" "map" "map-entry" "merge" "message"
    "namespace" "next-iteration" "next-match" "number" "on-empty"
    "on-non-empty" "perform-sort" "processing-instruction" "result-document"
    "select" "sequence" "source-document" "switch" "text" "try" "value-of"
    "variable" "where-populated")
  "The XSLT 4.0 elements whose element syntax says `Category: instruction'
   in the tracked draft — spec-queries' :instruction-elements answer for
   :xslt-40, held equal both ways by its CHECK as +XSLT-INSTRUCTION-
   ELEMENTS+ is for 3.0. Read only through XSLT-INSTRUCTIONS-OF-VERSION.
   Added 2026-10-16 (afl-el EL2), when an XSLT 4.0 element first reached
   REFUSE-UNHANDLED-XSL-ELEMENT by the declared tables.")

(defun xslt-instructions-of-version (version)
  "The declared table of XSLT VERSION's instructions: +XSLT-40-INSTRUCTION-
   ELEMENTS+ for :4.0, +XSLT-INSTRUCTION-ELEMENTS+ (XSLT 3.0) otherwise —
   the instruction-side twin of XSLT-ELEMENTS-OF-VERSION (2026-10-16)."
  (if (eq version :4.0) +xslt-40-instruction-elements+ +xslt-instruction-elements+))

(defun %non-empty-content-p (elem)
  "Does ELEM have content other than whitespace text (an element child,
   or non-whitespace text)?"
  (some (lambda (c) (or (eq (nav:node-type c) :element)
                        (and (eq (nav:node-type c) :text)
                             (string/= "" (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                       (nav:string-value c))))))
        (nav:child-nodes elem)))

(defun check-merge-source (src fei fes sel str)
  "The static rules of one xsl:merge-source SRC (XSLT 3.0 §15.3), given
   its for-each-item FEI, for-each-source FES, select SEL and streamable
   STR attribute values: XTSE3195, XTSE0020, XTSE0010, XTSE1505, XTSE3200."
  (let ((a (lambda (n) (attr-value src nil n))))
    ;; §15.3 [XTSE3195], as SaxonJ-HE 13.0 enforces it: for-each-item
    ;; with for-each-source (merge-042), or with streamable="yes".
    ;; streamable="no" is the default written out, and Saxon accepts it —
    ;; and use-accumulators — beside for-each-item (merge-073/081/082).
    (when (and fei (or fes (xsl-boolean-attr str nil)))
      (xslt-compile-error "XTSE3195 — xsl:merge-source with for-each-item must not have for-each-source or streamable=\"yes\""))
    ;; §15.3: "If the for-each-source attribute is absent, then the
    ;; validation and type attributes must both be absent" (merge-054)
    (when (and (not fes) (or (funcall a "validation") (funcall a "type")))
      (xslt-compile-error "XTSE0020 — xsl:merge-source without for-each-source must not have validation or type"))
    (unless sel
      (xslt-compile-error "XTSE0010 — xsl:merge-source must have a select attribute"))
    (let ((name (funcall a "name")))
      (when (and name (not (%ncname-lexical-p (string-trim " " name))))
        (xslt-compile-error "XTSE0020 — xsl:merge-source name ~s is not an NCName" name)))
    (validation-attributes src "xsl:merge-source")
    (dolist (k (nav:child-nodes src))
      (when (and (xsl-element-p k "merge-key") (attr-value k nil "select")
                 (%non-empty-content-p k))
        (xslt-compile-error "XTSE3200 — an xsl:merge-key with a select attribute must have no content")))))

(defun compile-merge-source (src)
  "One xsl:merge-source (XSLT 3.0 §15.3) as a plist for EXEC-MERGE:
   :name (NIL when absent; COMPILE-MERGE invents one), :for-each-item,
   :for-each-source and :select IRs, :streamable, :sort-before-merge,
   :use-accumulators, :validation, :type, :base-uri, :keys — the
   xsl:merge-key children compiled by the xsl:sort compiler (§15.5
   defines them by the xsl:sort rules) with no default collation — and
   :presence, per key the attributes WRITTEN (XTDE2210 compares
   presence as well as value: `either both attributes must be absent, or
   both must be present')."
  (element-let* (src)   ; its own static context (WITH-ELEMENT-STATIC-CONTEXT)
        ((a (lambda (n) (attr-value src nil n)))
         (fei (funcall a "for-each-item"))
         (fes (funcall a "for-each-source"))
         (sel (funcall a "select"))
         (str (funcall a "streamable"))
         (acc (funcall a "use-accumulators")))
    (check-merge-source src fei fes sel str)
    (list :name (funcall a "name")
          :for-each-item (and fei (compile-xpath fei))
          :for-each-source (and fes (compile-xpath fes))
          :select (compile-xpath sel)
          :streamable (xsl-boolean-attr str nil)
          :sort-before-merge (xsl-boolean-attr (funcall a "sort-before-merge") nil)
          :use-accumulators (and acc
                                 (not (equal (string-trim " " acc) "#all"))
                                 (mapcar (lambda (tok) (resolve-accumulator-name tok src))
                                         (split-whitespace acc)))
          :all-accumulators (and acc (equal (string-trim " " acc) "#all"))
          ;; through the validation door every validating instruction
          ;; shares (XTSE1505 included): the keyword and the RESOLVED
          ;; type %VALIDATED-SOURCE-DOCUMENT acts on — until 2026-10-05
          ;; the raw strings, read by nothing (merge-050/052)
          :validation (validation-keyword (validation-attributes src "xsl:merge-source"))
          :type (validation-type (validation-attributes src "xsl:merge-source"))
          ;; the STATIC base: xml:base on the element and its ancestors
          ;; counts (merge-041/055: <xsl:merge xml:base="../../">)
          :base-uri (element-static-base-uri src)
          :keys (compile-xsl-sorts src :child "merge-key" :default-collation nil)
          :presence (loop for k in (nav:child-nodes src)
                          when (xsl-element-p k "merge-key")
                            collect (loop for at in '("order" "lang" "collation" "case-order" "data-type")
                                          collect (and (attr-value k nil at) t))))))

(defun compile-merge (elem)
  "xsl:merge (XSLT 3.0 §15.2) as (:merge SOURCES ACTION-BODY
   ANY-STREAMABLE): the xsl:merge-source children compiled by
   COMPILE-MERGE-SOURCE, each carrying a NAME (an invented one, which no
   NCName can equal, when the attribute is absent), and the
   xsl:merge-action's sequence constructor. The content model is the
   validator's (XTSE0010); here the rules that relate the sources:
   XTSE3190 (duplicate names) and XTSE2200 (different numbers of
   xsl:merge-key)."
  (let* ((children (nav:child-nodes elem))
         (sources (loop for c in children
                        when (xsl-element-p c "merge-source") collect (compile-merge-source c)))
         (action (find-if (lambda (c) (xsl-element-p c "merge-action")) children))
         (names (remove nil (mapcar (lambda (s) (getf s :name)) sources))))
    (unless (= (length names) (length (remove-duplicates names :test #'string=)))
      (xslt-compile-error "XTSE3190 — two xsl:merge-source elements have the same name"))
    (let ((counts (mapcar (lambda (s) (length (getf s :keys))) sources)))
      (unless (every (lambda (n) (= n (first counts))) counts)
        (xslt-compile-error "XTSE2200 — the xsl:merge-source elements have different numbers of xsl:merge-key children")))
    (loop for s in sources for i from 1
          unless (getf s :name) do (setf (getf s :name) (format nil "#merge-source-~d" i)))
    (list :merge sources
          (and action (with-element-static-context (action) (compile-sequence-constructor action)))
          (and (some (lambda (s) (getf s :streamable)) sources) t))))

(defun refuse-unhandled-xsl-element (local)
  "COMPILE-XSL-INSTRUCTION's last word on xsl:LOCAL, which no clause
   compiled. An element the version in force defines that is NOT one of
   its instructions (XSLT-INSTRUCTIONS-OF-VERSION) has no place in a
   sequence constructor: XTSE0010 — package-903's xsl:expose, package-904's
   xsl:use-package, a 4.0 xsl:field — except the two the REC gives their
   own code, `must be a top-level element': xsl:include XTSE0170, xsl:import
   XTSE0190 (error-0170b, error-0190b; the only two such rules in the REC).
   Anything else is an instruction this processor does not implement: a
   skip, not an error — xsl:array and xsl:array-member at 4.0 (2026-10-16,
   afl-el EL2: the version's tables, where the 3.0 ones were asked
   whatever the version)."
  (let ((version (if (xslt-40-compile-p) :4.0 :3.0)))
    (cond ((string= local "include")
           (xslt-compile-error "XTSE0170 — an xsl:include element must be a top-level element"))
          ((string= local "import")
           (xslt-compile-error "XTSE0190 — an xsl:import element must be a top-level element"))
          ((and (member local (xslt-elements-of-version version) :test #'string=)
                (not (member local (xslt-instructions-of-version version) :test #'string=)))
           (xslt-compile-error
             "XTSE0010 — xsl:~A is not an instruction and cannot appear in a sequence constructor"
             local))
          (t (xslt-not-implemented "xsl:~A is not implemented yet" local)))))

(defun %apply-templates-mode (elem mode-s)
  "The mode an xsl:apply-templates ELEM names by its (trimmed) @mode
   MODE-S: the scoped default for none or #default, :current,
   :default for #unnamed, else the resolved and noted mode name."
  (cond ((or (null mode-s) (equal mode-s "")
              (equal mode-s "#default"))
         ;; No mode=, or explicitly "#default":
         ;; spec treats both identically — the
         ;; scoped default-mode decides, not
         ;; necessarily :default. (Was handling
         ;; the literal "#default" token as the
         ;; engine's internal :default keyword
         ;; directly, skipping the scoped lookup
         ;; the omitted-attribute case already
         ;; got right.)
         ;; An apply-templates IMPLICITLY uses the mode in force — §3.5.3's
         ;; declared-modes rule counts it (declared-modes-004/008); noted.
         (note-mode-reference (effective-default-mode elem)))
        ((equal mode-s "#current") :current)
        ;; an EXPLICIT reference to the unnamed mode (declared-modes-014)
        ((equal mode-s "#unnamed") (note-mode-reference :default))
        ;; RESOLVED, matching COMPILE-TEMPLATE's
        ;; and PROCESS-MODE's own handling of the
        ;; SAME attribute — a prefixed mode name
        ;; has to expand the same way at every
        ;; site or a template declared under it
        ;; never dispatches.
        (t (note-mode-reference
             (mode-name-key
               (resolve-component-name mode-s elem))))))

(defun %with-disable-escaping (elem ir)
  "IR, wrapped as (:DISABLE-ESCAPING IR) when ELEM — an xsl:text or
   xsl:value-of — says disable-output-escaping=\"yes\" (any XSLT boolean
   true). XSLT 3.0 §26.2: `if the value is yes, then every character in
   the text node generated by evaluating the xsl:value-of or xsl:text
   element should have the disable-escaping property set.' Recognised
   and ignored until 2026-10-06 (the :xslt30-disable-output-escaping
   spec rule said :not-supported, which the REC permits); EXEC-DISABLE-
   ESCAPING is the runtime half."
  (if (xsl-boolean-attr (attr-value elem nil "disable-output-escaping") nil)
      (list :disable-escaping ir)
      ir))

(defun %with-text-serialization (elem ir)
  "IR, an xsl:text's or xsl:value-of's, wrapped for how its text node is to
   be serialized. Under XSLT 4.0, a cdata attribute makes it (:CDATA AVT IR)
   — AVT NIL for a literal yes, the compiled template when the value is
   computed — and a literal no leaves IR alone; spec:xslt-40#generating-cdata “Generating CDATA Sections”: `If the
   cdata attribute is present, regardless of its effective value, then the
   disable-output-escaping attribute is ignored.' A literal that is no
   boolean is XTSE0020 (XSLT 3.0 §2.2 Notation: `contains a value that is
   not one of the permitted values for that attribute'). Without the attribute, or
   below 4.0 (where the validator refuses it, XTSE0090),
   %WITH-DISABLE-ESCAPING's. EXEC-CDATA is the runtime half."
  (let ((cdata-s (and (xslt-40-compile-p) (attr-value elem nil "cdata"))))
    (cond ((null cdata-s) (%with-disable-escaping elem ir))
          ((avt-p cdata-s) (list :cdata (compile-avt cdata-s) ir))
          (t (case (xsl-boolean-attr cdata-s :neither)
               ((t) (list :cdata nil ir))
               ((nil) ir)
               (t (xslt-compile-error
                   "XTSE0020 — cdata=~s is not one of yes/no/true/false/1/0" cdata-s)))))))

(defun compile-xsl-map (elem)
  "xsl:map ELEM as (:map BODY [DUPLICATES-IR]). DUPLICATES-IR, its
   duplicates attribute compiled, is written only where XSLT-40-COMPILE-P:
   spec:xslt-40#duplicate-keys “Handling of duplicate keys”, `A new attribute
   xsl:map/@duplicates is available' — `The result of evaluating the
   [xsl:]duplicates attribute, if present, must be either one of the
   strings \"use-first\", \"use-last\", \"use-any\", \"combine\", or
   \"reject\", or a function with arity 2' and `the result of the
   instruction is the result of the function call map:merge($maps, {
   \"duplicates\": $duplicates })'. A 3.0 xsl:map's IR is unchanged (the
   validator refuses the attribute there, XTSE0090). EXEC-MAP reads it.
   X2d, 2026-10-14."
  (let ((duplicates-s (and (xslt-40-compile-p) (attr-value elem nil "duplicates"))))
    (list* :map (compile-sequence-constructor elem)
           (and duplicates-s (list (compile-xpath duplicates-s))))))

(defun compile-template-step (head elem)
  "xsl:apply-imports or xsl:next-match ELEM as (HEAD WITH-PARAMS
   [:PASS-PARAMS]). The third operand is written only where
   XSLT-40-VERSION-KEYED-P — the instruction's own effective version, which
   is the draft's condition (so reading D keeps a version=\"3.0\"
   instruction's 3.0 passing; internal record of 2026-12-10): spec:xslt-40#apply-imports “Overriding Template Rules”, `If the
   effective version of the xsl:next-match or xsl:apply-imports instruction
   is 4.0 or greater, then all non-tunnel parameters that were supplied in
   the invocation of the current template rule, excluding any whose names
   match the names of parameters appearing in child xsl:with-param
   elements' are passed, and `The 3.0 behavior can be therefore be
   retained by setting version=\"3.0\" on the xsl:next-match or
   xsl:apply-imports instruction.' A 3.0 instruction's IR is unchanged
   (X2b, 2026-10-14). STEP-PAST-CURRENT-TEMPLATE reads the operand."
  (list* head (compile-with-params elem)
         (and (xslt-40-version-keyed-p) (list :pass-params))))

(defun %compile-value-of (elem)
  "The IR of ELEM as xsl:value-of — and, in XSLT 4.0, of an xsl:text with
   a select attribute or an instruction among its children (
   spec:xslt-40#xsl-text “The xsl:text and xsl:value-of instructions”: `The xsl:text and xsl:value-ofelement have identical content
   models'). With select, (:value-of SELECT SEPARATOR); without, the
   sequence constructor's §5.7.2 simple content joined with the separator
   (zero-length by default) — EXEC-VALUE-OF-BODY. Split out of
   COMPILE-XSL-INSTRUCTION so the two elements share it (X42a, 2026-10-17)."
  (let* ((select-s (attr-value elem nil "select"))
         (sep-avt  (attr-avt elem nil "separator"))
         (sel-ir   (when select-s (compile-xpath select-s))))
    (if sel-ir
        (list :value-of sel-ir sep-avt)
        (list :value-of-body (compile-sequence-constructor elem) sep-avt))))

(defun %compile-xsl-text (elem)
  "The IR of the xsl:text ELEM.

   spec:xslt-40#xsl-text “The xsl:text and xsl:value-of instructions”: `The xsl:text and xsl:value-ofelement have identical
   content models' — under 4.0 an xsl:text with a select attribute or an
   instruction among its children is compiled as xsl:value-of is
   (%COMPILE-VALUE-OF; X42a, 2026-10-17). One holding text only keeps the
   path it always had, below. Split out of COMPILE-XSL-INSTRUCTION by the
   complexity ratchet.

   XSLT 3.0 §5.8: xsl:text content IS subject to text value templates when
   expand-text is in effect on it. The 2.0 rule — \"xsl:text content is
   always literal\", still written in COMPILE-SEQUENCE-CONSTRUCTOR's
   docstring — stopped being true and stayed load-bearing, so `<xsl:text
   expand-text=\"yes\">{''}</xsl:text>` emitted the braces. NOT via
   COMPILE-TEXT-OP: that drops whitespace-only text, which is right for a
   sequence constructor and exactly wrong here — preserving whitespace is
   what xsl:text is FOR. `<xsl:text>\\n</xsl:text>` emitted nothing when
   this shared the general path, which the gate caught immediately."
  (if (and (xslt-40-compile-p)
           (or (attr-value elem nil "select")
               (some (lambda (c) (eq (nav:node-type c) :element)) (nav:child-nodes elem))))
      (%compile-value-of elem)
      (let ((text (or (text-content elem) "")))
        (if (and (effective-expand-text-p elem)
                 (tvt-needs-expansion-p text))
            (let* ((avt (compile-avt text))
                   (segs (cdr avt)))
              (if (every #'stringp segs)
                  (list :text (apply #'concatenate 'string segs))
                  (cons :tvt segs)))
            (list :text text)))))

(defun %evaluate-base-uri-avt (elem)
  "The base-uri AVT of the xsl:evaluate ELEM: its base-uri attribute's,
   and with none, the instruction's own declared static base (an xml:base
   on it or an ancestor, or a module other than the principal) as a
   literal AVT, NIL when it has none: XSLT 3.0 §10.4.1 Static context for
   the target expression, `Base URI: if the base-uri attribute is present,
   then its effective value; otherwise, the base URI of the xsl:evaluate
   instruction' (internal record of 2026-12-06 (c); out of COMPILE-XSL-INSTRUCTION, whose
   cyclomatic ceiling it would raise)."
  (or (attr-avt elem nil "base-uri")
      (let ((declared (element-declared-static-base-uri elem)))
        (and declared (list :avt declared)))))

(defun %note-character-map-reference (name elem)
  "NAME, a character-map name ELEM (an xsl:result-document) names in its
   use-character-maps, filed in *CHARACTER-MAP-REFERENCES* for
   CHECK-CHARACTER-MAP-REFERENCES (XTSE1590, internal record of 2026-12-06); returns NAME."
  (when *character-map-references*
    (push (cons name elem) (cdr *character-map-references*)))
  name)

(defun compile-xsl-instruction (elem)
  (let ((local (nav:local-name elem))
        (local-sym (nav:name elem))
        ;; Every expression compiled below this point was written on
        ;; ELEM, so this is the static context it resolves against.
        (*compile-element* (if (eq (nav:node-type elem) :element) elem *compile-element*)))
    ;; Gate: dispatch through the xsl vocabulary. Callers only pass
    ;; xsl:-namespaced elements; an xsl: element the vocabulary doesn't
    ;; list is rejected here (was: fell through to the not-implemented
    ;; default). This makes the vocabulary the authoritative recognized-
    ;; element set and forces new instruction branches to carry a
    ;; vocabulary entry to be reachable.
    (unless (xsl-element-dispatchable-p local)
      (return-from compile-xsl-instruction (compile-unknown-xsl-element elem local)))
    (cond
      ((eq local-sym (xsl-elt "apply-templates"))
       (let* ((select-s (attr-value elem nil "select"))
              ;; TRIMMED, as PROCESS-MODE and COMPILE-TEMPLATE trim theirs:
              ;; mode-1430 writes `mode=" #current "', which untrimmed is
              ;; neither #current nor a mode name (2026-09-07 — the
              ;; streamability analysis was the first reader to mind).
              (mode-s   (xsl-trim (attr-value elem nil "mode")))
              (sel-ir   (when select-s (compile-xpath select-s)))
              (mode     (%apply-templates-mode elem mode-s))
              (sorts    (compile-xsl-sorts elem))
              (with-params (compile-with-params elem)))
         (list :apply-templates sel-ir mode sorts with-params)))
      ((eq local-sym (xsl-elt "value-of"))
       (%with-text-serialization elem (%compile-value-of elem)))
      ((eq local-sym (xsl-elt "text"))
       (%with-text-serialization elem (%compile-xsl-text elem)))
      ((eq local-sym (xsl-elt "copy"))
       ;; copy-namespaces (default yes, §11.9.2 @copy-namespaces-default-yes): whether the copied
       ;; element carries the source's in-scope namespace nodes. It
       ;; was in the schema-derived attribute models and read by
       ;; nothing — the recognised-and-ignored shape the attribute
       ;; audit now ratchets.
       ;;
       ;; inherit-namespaces (default yes, §11.7): whether the
       ;; copy's namespace nodes reach the elements constructed
       ;; INSIDE it. The two travel together and both default on, so
       ;; the IR carries them as one cons in the third position.
       ;;
       ;; select (XSLT 3.0 §11.9.1): WHICH item is copied — the
       ;; context item is only the DEFAULT. This was the same
       ;; recognised-and-ignored shape as the two above and a worse
       ;; one: `<xsl:copy select=".."/>` silently copied the context
       ;; node instead of its parent, so the stylesheet ran and
       ;; produced a wrong answer rather than refusing. Found via
       ;; next-match-030 (see EXEC-COPY for the three rules @select
       ;; brings with it, and for why it clears the current template
       ;; rule).
       ;; type / validation (§25.4, arc 2 2026-08-20): AT MOST ONE of
       ;; the two may be given (XTSE1505, the same exclusivity xsl:
       ;; source-document already enforces) — `type` names an EXACT
       ;; type to validate the copy against directly, `validation`
       ;; asks for a top-level-declaration lookup by the copy's own
       ;; name. Resolved to a canonical xsd-type here (type=) or kept
       ;; as the bare :strict/:lax keyword (validation=) — EXEC-COPY
       ;; decides which seam applies from which of the two is non-nil.
       (let ((v (validation-attributes elem "xsl:copy")))
         (list :copy
               (parse-use-attribute-sets elem)
               (cons (xsl-boolean-attr (attr-value elem nil "copy-namespaces") t)
                     (xsl-boolean-attr (attr-value elem nil "inherit-namespaces") t))
               (let ((select-s (attr-value elem nil "select")))
                 (and select-s (compile-xpath select-s)))
               (validation-type v)
               (validation-mode v)
               (compile-sequence-constructor elem)
               ;; §25.1 @copy-element-preserve, for xsl:copy of an ELEMENT: `the copied
               ;; element will have a type annotation of xs:anyType
               ;; (because this instruction does not copy the content
               ;; of the element …)'. The resolver collapses preserve
               ;; to NIL (no assessment), so the fact travels on its own
               ;; (XSLT30TS import-schema-076's fifth answer, 2026-09-04).
               (validation-preserve-p v))))
      ((eq local-sym (xsl-elt "copy-of"))
       (let* ((sel-ir (compile-xpath (required-attribute elem "select" "xsl:copy-of")))
              (v (validation-attributes elem "xsl:copy-of")))
         (list :copy-of sel-ir
               (xsl-boolean-attr (attr-value elem nil "copy-namespaces") t)
               (validation-type v)
               (validation-mode v)
               ;; §11.9.2 @copy-accumulators-default-no / §18.2.5: copy-accumulators (default no) —
               ;; read at both runtime routes since 2026-09-03; before
               ;; that the attribute model admitted it and nothing
               ;; consumed it (XSLT30TS accumulator-063/071/072).
               (xsl-boolean-attr (attr-value elem nil "copy-accumulators") nil)
               ;; §25.1 @validation-strip: `validation="strip"', and the ABSENT attribute —
               ;; `if this is not specified, the effect is the same as
               ;; specifying validation="strip"' — replace every
               ;; annotation on the copy with the untyped defaults;
               ;; preserve keeps them, strict/lax/type= re-stamp them.
               ;; Until 2026-09-04 every copy preserved (XSLT30TS
               ;; import-schema-012/015/076).
               (validation-strips-p v))))
      ((eq local-sym (xsl-elt "evaluate"))
       ;; xsl:evaluate (§10.4 @xsl-evaluate) — the dynamic-evaluation feature. The
       ;; DECLARATION's in-scope namespaces are captured here and
       ;; stamped onto the dynamically parsed expression at run time,
       ;; the same stamp the compiler puts on static expressions: the
       ;; static context of the target expression is the element's
       ;; (§10.4.2 @static-context-stamping), and the per-expression stamping arc built the
       ;; exact seam this needs.
       ;;
       ;; THE xsl:fallback CHILDREN are compiled here and carried in
       ;; the IR unevaluated. §10.4.4: while the feature is disabled,
       ;; `If an xsl:evaluate instruction has an xsl:fallback child,
       ;; fallback processing takes place'. This engine is disabled
       ;; DYNAMICALLY — *DYNAMIC-EVALUATION-ENABLED* is a run-time
       ;; binding a caller may set per transform — so unlike
       ;; COMPILE-EXTENSION-INSTRUCTION, which knows at compile time
       ;; that no extension is available and compiles the fallback IN
       ;; PLACE of the instruction, this branch cannot choose. Both
       ;; arms are compiled and EXEC-EVALUATE picks.
       ;;
       ;; COMPILED-FALLBACK-BODY is shared with the extension
       ;; branch: all the fallback children as one sequence
       ;; constructor, NIL when there is no such CHILD — which is the
       ;; REC's test, and not the same as `no fallback content'.
       (let ((xpath-s (required-attribute elem "xpath" "xsl:evaluate"))
             (schema-aware-s (attr-value elem nil "schema-aware")))
         ;; XSLT 3.0 §10.4 @schema-aware-is-an-avt: schema-aware is an AVT boolean. A LITERAL
         ;; value outside yes/no/true/false/1/0 is XTSE0020 here, at
         ;; compile time (evaluate-038: "TRUE"); a value that arrives
         ;; through braces is judged at run time, XTDE0030 (-014).
         (when (and schema-aware-s
                    (not (find #\{ schema-aware-s))
                    (not (member (xsl-trim schema-aware-s)
                                 '("yes" "no" "true" "false" "1" "0")
                                 :test #'string=)))
           (xslt-compile-error
             "XTSE0020 — xsl:evaluate schema-aware=~S is not one of yes/no/true/false/1/0"
             schema-aware-s))
         (list :evaluate
               (compile-xpath xpath-s)
               (let ((s (attr-value elem nil "context-item")))
                 (and s (compile-xpath s)))
               (compile-with-params elem)
               (let ((s (attr-value elem nil "with-params")))
                 (and s (compile-xpath s)))
               ;; the as= PLAN, not its string: EVALUATE-RESULT-ITEMS, its
               ;; one reader, converts by it with no lookup (internal record of 2026-12-16)
               (declaration-as-plan (canonical-as-type (attr-value elem nil "as") elem))
               (element-in-scope-namespaces elem)
               (compiled-fallback-body elem)
               ;; XSLT 3.0 §10.4.2 @target-static-context: the target expression's static context is
               ;; the xsl:evaluate element's — its default collation
               ;; included (collations-0128). Carried as the URI so
               ;; EXEC-EVALUATE can stamp the dynamic expression the
               ;; way COMPILE-XPATH stamps a static one.
               (element-in-scope-default-collation elem)
               ;; §10.4.1's three remaining attributes, read since
               ;; 2026-09-07 (the evaluate arc): base-uri is an AVT (the
               ;; target's static base URI), schema-aware an AVT boolean,
               ;; namespace-context an expression yielding one node whose
               ;; in-scope namespaces replace the instruction's.
               ;; …and with no base-uri attribute, the instruction's own
               ;; declared base (internal record of 2026-12-06 (c); until then the run's base,
               ;; whatever the instruction's): %EVALUATE-BASE-URI-AVT
               (%evaluate-base-uri-avt elem)
               (and schema-aware-s (compile-avt schema-aware-s))
               (let ((s (attr-value elem nil "namespace-context")))
                 (and s (compile-xpath s)))
               ;; §10.4.1: with no namespace-context, "the value of the
               ;; innermost xpath-default-namespace attribute, if
               ;; present, is used as the default namespace for elements
               ;; and types" — "" (no namespace) when none is
               ;; (evaluate-021: the target never received it)
               (element-default-element-namespace elem)
               ;; the trusted attribute of spec:xslt-40#dynamic-xpath
               ;; “Dynamic XPath Evaluation”, an AVT boolean (default no),
               ;; or NIL when absent (decision of 2026-11-10, internal record of 2026-11-09)
               (compile-evaluate-trusted elem)
               ;; the XPath language the target expression is parsed and
               ;; evaluated in: the instruction's own (REGION-LANGUAGE-
               ;; VERSION bound it), whatever is in force where it runs —
               ;; spec:xslt-40#expressions “Expressions” counts the target
               ;; among its XPath expressions (decision of 2026-12-04, internal record of 2026-12-04)
               ck:*language-version*)))
      ;; xsl:on-empty / xsl:on-non-empty (XSLT 3.0 §8.4.2, §8.4.3):
      ;; "the same content model as xsl:sequence ... the select
      ;; attribute and the contained sequence constructor are
      ;; mutually exclusive [see ERR XTSE3185]". Compiled to
      ;; (:on-empty select-ir body) / (:on-non-empty select-ir body);
      ;; WRAP-CONDITIONAL-CONTENT turns any body holding one into a
      ;; :conditional-content op, which is where §8.4.4 runs.
      ((or (eq local-sym (xsl-elt "on-empty"))
           (eq local-sym (xsl-elt "on-non-empty")))
       (compile-conditional-instruction elem local-sym))
      ((eq local-sym (xsl-elt "sequence"))
       (compile-xsl-sequence-instruction elem))
      ((eq local-sym (xsl-elt "select"))
       (compile-xsl-select elem))
      ;; --- M2 control flow ---
      ((eq local-sym (xsl-elt "if"))
       (compile-xsl-if elem))
      ;; XSLT 4.0's instructions with a compiler of their own: xsl:switch
      ;; (§8.3), xsl:array and xsl:array-member (§22.1; X40b, 2026-10-17)
      ((compile-xslt-40-instruction elem))
      ((eq local-sym (xsl-elt "choose"))
       (cons :choose (compile-choose-branches elem)))
      ((eq local-sym (xsl-elt "for-each"))
       (compile-for-each-instruction elem))
      ((eq local-sym (xsl-elt "for-each-group"))
       (compile-for-each-group elem))
      ((eq local-sym (xsl-elt "merge"))
       ;; XSLT 3.0 §15 — COMPILE-MERGE / EXEC-MERGE
       (compile-merge elem))
      ((eq local-sym (xsl-elt "perform-sort"))
       ;; §13.1: sort SELECT's value (or, without select=, the
       ;; sequence the body constructs) and return the sorted
       ;; sequence — unlike xsl:for-each there is no per-item body,
       ;; so the sort keys apply to the WHOLE candidate sequence at
       ;; once. select and a body are mutually exclusive — XTSE1040,
       ;; perform-sort's own code; XTSE0620 is the variable-binding
       ;; rule and perform-sort is not one (error-1040a; Saxon).
       (let* ((select-s (attr-value elem nil "select"))
              (select-ir (when select-s (compile-xpath select-s)))
              (sorts (compile-xsl-sorts elem))
              (body (compile-sequence-constructor-skipping-sorts elem)))
         (when (and select-ir body)
           (xslt-compile-error
             "XTSE1040 — xsl:perform-sort with select has content other than xsl:sort and xsl:fallback"))
         (list :perform-sort select-ir sorts body)))
      ((eq local-sym (xsl-elt "where-populated"))
       ;; §11.9: filter the body's constructed items, keeping only
       ;; the ones that are POPULATED (XDM-ITEM-POPULATED-P) — no
       ;; select attribute exists for this element (attribute-models
       ;; confirms it), content-only.
       (list :where-populated (compile-sequence-constructor elem)))
      ((eq local-sym (xsl-elt "document"))
       ;; §11.2 @new-document-node: construct a NEW document node from the body. type= /
       ;; validation= go to EXEC-DOCUMENT, which applies §25.4.2 @applied-in-exec-document to
       ;; the document node (XTTE1550 on the child-list shape, then
       ;; the single element child through the §25.4.1 seam); the two
       ;; attributes are exclusive (XTSE1505) as on every other
       ;; validating instruction. Until 2026-09-04 both were read by
       ;; the attribute model and consumed by nothing — six XSLT30TS
       ;; import-schema cases (128-131, 159, 160) expected XTTE1550.
       (let ((v (validation-attributes elem "xsl:document")))
         (list :document (compile-sequence-constructor elem)
               (element-static-base-uri elem)
               (validation-type v)
               (validation-mode v)
               (validation-preserve-p v))))
      ((eq local-sym (xsl-elt "analyze-string"))
       (compile-analyze-string elem))
      ((eq local-sym (xsl-elt "number"))
       (compile-xsl-number elem))
      ((eq local-sym (xsl-elt "variable"))
       (compile-variable elem))
      ;; --- M4 dynamic constructors ---
      ((eq local-sym (xsl-elt "element"))
       (let* ((name-avt (or (attr-avt elem nil "name")
                             (xslt-compile-error "XTSE1660 — xsl:element requires `name`")))
              (ns-avt (attr-avt elem nil "namespace"))
              ;; XSLT 3.0 §11.2 @unprefixed-name-resolution: "if name resolves to an unprefixed
              ;; NCName and no namespace attribute is present, use the
              ;; default namespace in scope at the xsl:element
              ;; instruction". The IF is load-bearing and cannot be
              ;; decided here: `name` is an AVT, so whether its
              ;; effective value carries a prefix is a RUNTIME fact.
              ;;
              ;; This used to be passed AS the instruction's ns-avt,
              ;; which made the default unconditional and swallowed the
              ;; prefixed case whole: `<xsl:element name="a:e"/>` under
              ;; an in-scope xmlns= built Q{default}e rather than
              ;; Q{urn-of-a}e, and an UNBOUND prefix silently took the
              ;; default instead of raising XTDE0830. Measured against
              ;; Saxon by the naming truth table (mechanism B); the
              ;; identical LRE path was correct throughout, which is
              ;; what localised it here.
              ;;
              ;; So the default travels as its own IR slot and the
              ;; executor applies it only when the effective name turns
              ;; out to be unprefixed.
              (default-ns (unless ns-avt (lookup-default-namespace elem)))
              (use-sets (parse-use-attribute-sets elem))
              (v (validation-attributes elem "xsl:element")))
         (list :xsl-element name-avt ns-avt
               (compile-sequence-constructor elem)
               use-sets
               (validation-type v)
               (validation-mode v)
               ;; Trailing slot: the in-scope default namespace, a
               ;; FALLBACK for an unprefixed effective name, never a
               ;; substitute for resolving a prefix. See above.
               (and default-ns (plusp (length default-ns)) default-ns)
               ;; preserve (see NAV:*CONSTRUCTION-STRIPS-ANNOTATIONS*) —
               ;; §25.4: both omitted → the in-scope [xsl:]default-validation.
               (validation-preserve-p v)
               ;; §11.2: the name's prefix resolves against THIS
               ;; element's in-scope namespaces (COMPUTED-NAME-NAMESPACE).
               (instruction-namespace-bindings elem)
               ;; the instruction's declared static base, for a
               ;; parentless result (%CONSTRUCT-WITH-BASE)
               (element-declared-static-base-uri elem)
               ;; inherit-namespaces (default yes, §11.7), as xsl:copy
               ;; reads it: read by nothing here until 2026-10-05, so
               ;; a child of `inherit-namespaces="no"' still saw its
               ;; parent's default namespace (namespace-0913/0914)
               (xsl-boolean-attr (attr-value elem nil "inherit-namespaces") t))))
      ((eq local-sym (xsl-elt "attribute"))
       (let ((name-avt (required-attribute-avt elem "name" "xsl:attribute"))
             (ns-avt (attr-avt elem nil "namespace"))
             (sep-avt (attr-avt elem nil "separator"))
             (select-s (attr-value elem nil "select"))
             (v (validation-attributes elem "xsl:attribute")))
         (list :xsl-attribute
               name-avt ns-avt sep-avt
               (cond (select-s
                       (list :xpath (compile-xpath select-s)))
                     (t (cons :body (compile-sequence-constructor elem))))
               ;; XTSE1530 forbids a complex type here (VALIDATION-TYPE).
               (validation-type v)
               (validation-mode v)
               ;; §11.3: as xsl:element's (COMPUTED-NAME-NAMESPACE).
               (instruction-namespace-bindings elem))))
      ((eq local-sym (xsl-elt "comment"))
       (let ((sep-avt (attr-avt elem nil "separator"))
             (select-s (attr-value elem nil "select")))
         (list :xsl-comment
               sep-avt
               (cond (select-s
                       (list :xpath (compile-xpath select-s)))
                     (t (cons :body (compile-sequence-constructor elem)))))))
      ((eq local-sym (xsl-elt "namespace"))
       (let ((name-avt (required-attribute-avt elem "name" "xsl:namespace"))
             (sep-avt (attr-avt elem nil "separator"))
             (select-s (attr-value elem nil "select"))
             ;; Content that COUNTS for XTSE0910: any non-whitespace
             ;; text, or any child element that is not xsl:fallback.
             ;; Whitespace-only text matches the stylesheet's own
             ;; stripping rules; fallback is the REC's one exemption.
             (contentp
               (loop for child in (nav:child-nodes elem)
                     thereis (case (nav:node-type child)
                               (:text (notevery
                                        (lambda (c)
                                          (member c '(#\Space #\Tab
                                                      #\Newline #\Return)))
                                        (nav:string-value child)))
                               (:element (not (xsl-element-p child "fallback")))
                               (t nil)))))
         ;; XTSE0910 (fable review of d944a59, 2026-08-21 — the
         ;; STATIC sibling of the 0920/0925/0930 trio): "It is a
         ;; static error if the select attribute of the xsl:namespace
         ;; element is present when the element has content other
         ;; than one or more xsl:fallback instructions, or if the
         ;; select attribute is absent when the element has empty
         ;; content." Before this check the select branch silently
         ;; DROPPED the content (error-0910a: both a select and a
         ;; different literal URI in the body — which one the author
         ;; meant is exactly what the static error exists to ask).
         (when (and select-s contentp)
           (xslt-compile-error
             "XTSE0910 — xsl:namespace: `select` is present but the ~
              element also has content"))
         (when (and (not select-s) (not contentp))
           (xslt-compile-error
             "XTSE0910 — xsl:namespace: no `select` and no content"))
         (list :xsl-namespace
               name-avt sep-avt
               (cond (select-s
                       (list :xpath (compile-xpath select-s)))
                     (t (cons :body (compile-sequence-constructor elem)))))))
      ((eq local-sym (xsl-elt "message"))
       (let* ((select-s    (attr-value elem nil "select"))
              (select-ir   (when select-s (compile-xpath select-s)))
              (terminate-avt (attr-avt elem nil "terminate"))
              (body        (compile-sequence-constructor elem))
              (error-code-avt (attr-avt elem nil "error-code")))
         (list :xsl-message select-ir terminate-avt body
               (and error-code-avt (message-error-code-spec error-code-avt elem)))))
      ;; --- xsl:assert, XSLT 3.0 §23.2 Assertions ---
      ;; A diagnostic instruction whose whole job IS developer
      ;; tooling — context-item-enforcement-2026-08 stage 4's other
      ;; half, alongside the invocation trail: TEST holds (assertion
      ;; passes) means the instruction contributes NOTHING to its
      ;; parent's content, exactly like an empty sequence; TEST fails
      ;; means a dynamic error, identified by ERROR-CODE (default
      ;; err:XTMM9001), whose message is SELECT's value if given, else
      ;; the instruction's own sequence-constructor content — the
      ;; identical select-or-body shape xsl:message already has, so
      ;; both route through the SAME helpers (%RECOVERED-MESSAGE-CONTENT
      ;; and %MESSAGE-ERROR-CODE, instructions.lisp). `use-when` needs no
      ;; handling here: XSLT 3.0 §3.13's generic static-inclusion pass
      ;; already strips a false-use-when element before ANY per-
      ;; instruction compile clause ever sees it.
      ((eq local-sym (xsl-elt "assert"))
       (let* ((test-s (required-attribute elem "test" "xsl:assert"))
              (test-ir (compile-xpath test-s))
              (select-s (attr-value elem nil "select"))
              (select-ir (when select-s (compile-xpath select-s)))
              (error-code-avt (attr-avt elem nil "error-code"))
              (error-code
                (and error-code-avt (message-error-code-spec error-code-avt elem)))
              (body (compile-sequence-constructor elem)))
         (list :xsl-assert test-ir select-ir error-code body)))
      ((eq local-sym (xsl-elt "processing-instruction"))
       (let ((name-avt (required-attribute-avt elem "name" "xsl:processing-instruction"))
             (sep-avt (attr-avt elem nil "separator"))
             (select-s (attr-value elem nil "select")))
         (list :xsl-pi
               name-avt sep-avt
               (cond (select-s
                       (list :xpath (compile-xpath select-s)))
                     (t (cons :body (compile-sequence-constructor elem)))))))
      ;; --- M3 named templates ---
      ((eq local-sym (xsl-elt "call-template"))
       (let ((name (required-attribute elem "name" "xsl:call-template"))
             (with-params (compile-with-params elem)))
         ;; XTSE0280 (§5.1.1): a prefixed lexical QName used as an
         ;; attribute value is a static error if the defining element
         ;; has no namespace node for that prefix. Checked HERE,
         ;; before ever attempting to resolve NAME against the named-
         ;; template table — without it, `name="bad:y"` with "bad"
         ;; undeclared fell through to the table lookup, found nothing
         ;; (templates are matched by their literal spelling, not an
         ;; expanded QName, so an undeclared prefix could never match
         ;; anyway), and reported XTSE0650 "no template named" instead
         ;; of naming the REAL fault. Skips Q{uri}local names — fully
         ;; resolved already, no prefix to check. Found via
         ;; error-0280e.
         (let ((colon (and (not (and (> (length name) 1)
                                     (string= "Q{" name :end2 2)))
                           (position #\: name))))
           (when colon
             (let ((prefix (subseq name 0 colon)))
               (unless (lookup-static-namespace-for-prefix elem prefix)
                 (xslt-compile-error
                   "XTSE0280 — xsl:call-template name ~S: prefix `~A' ~
                    has no in-scope namespace declaration"
                   name prefix)))))
         ;; RESOLVED after the prefix-bound check above, which needs
         ;; the LEXICAL form to name the bad prefix in its own error —
         ;; so that EXEC-CALL-TEMPLATE's table lookup agrees with
         ;; COMPILE-TEMPLATE's declaration on what identifies the
         ;; template, the same split every other kind gets.
         (list :call-template
               (note-template-reference (resolve-component-name name elem)
                                        with-params elem)
               with-params)))
      ;; --- XSLT 2.0 template-resolution step-past instructions ---
      ;; Both accept xsl:with-param children only (xsl:fallback also
      ;; allowed per spec but we'll error on stray non-with-param
      ;; children via compile-with-params dropping them silently —
      ;; tolerant for now).
      ((eq local-sym (xsl-elt "apply-imports"))
       (compile-template-step :apply-imports elem))
      ((eq local-sym (xsl-elt "next-match"))
       (compile-template-step :next-match elem))
      ;; --- XSLT 3.0 §14.1 iteration with break / next-iteration ---
      ;;
      ;; xsl:iterate has the spec-defined child shape:
      ;;   xsl:param*  xsl:on-completion?  body...
      ;; The body is the sequence constructor run per input item; the
      ;; params are mutable state visible to xsl:next-iteration calls;
      ;; on-completion runs when the sequence is exhausted without a
      ;; break. xsl:break and xsl:next-iteration only appear in tail
      ;; positions of the body, but for now we don't enforce that
      ;; statically (the runtime conditions are non-local and signal
      ;; if used outside an enclosing iterate).
      ((eq local-sym (xsl-elt "iterate"))
       (compile-xsl-iterate elem))
      ;; XSLT 3.0 §21.1 — maps as instructions. Added 2026-08-18 when
      ;; XT-Speedo's sixteen map cases refused with "xsl:map is not a
      ;; recognized XSLT element"; the map VALUES had existed in the
      ;; XPath layer since 3.1 landed, only the instructions were
      ;; missing.
      ((eq local-sym (xsl-elt "map"))
       (compile-xsl-map elem))
      ((eq local-sym (xsl-elt "map-entry"))
       (let ((key-s (attr-value elem nil "key"))
             (select-s (attr-value elem nil "select")))
         (unless key-s
           (xslt-compile-error "XTSE0010: xsl:map-entry requires a key attribute"))
         (when (and select-s (some (lambda (c) (eq (nav:node-type c) :element))
                                   (nav:child-nodes elem)))
           (xslt-compile-error
            "XTSE3280: xsl:map-entry has both a select attribute and content"))
         (list :map-entry
               (compile-xpath key-s)
               (and select-s (compile-xpath select-s))
               (compile-sequence-constructor elem))))
      ((eq local-sym (xsl-elt "break"))
       (compile-xsl-break elem))
      ((eq local-sym (xsl-elt "next-iteration"))
       (compile-xsl-next-iteration elem))
      ((eq local-sym (xsl-elt "on-completion"))
       ;; spec:xslt-30#err-XTSE0010 (implements) “an XSLT-defined element is used in a context where it is not permitted”
       (xslt-compile-error
         "XTSE0010 — xsl:on-completion must appear as a child of xsl:iterate"))
      ;; --- XSLT 3.0 §8.3 Try/Catch: structured error handling ---
      ;; xsl:try wraps a sequence constructor (its children up to the
      ;; first xsl:catch); each xsl:catch is a handler with an optional
      ;; whitespace-separated @errors list of QName patterns
      ;; (defaulting to '*' = match any). At runtime, if the body
      ;; raises, the first matching catch's body runs in lieu of the
      ;; body's result. @rollback-output is accepted but not yet
      ;; honoured (requires a builder checkpoint mechanism — small
      ;; follow-on).
      ((eq local-sym (xsl-elt "try"))
       (compile-xsl-try elem))
      ((eq local-sym (xsl-elt "catch"))
       ;; spec:xslt-30#err-XTSE0010 (implements) “an XSLT-defined element is used in a context where it is not permitted”
       (xslt-compile-error
         "XTSE0010 — xsl:catch must appear as a child of xsl:try"))
      ;; --- XSLT 2.0 §17 secondary result trees ---
      ;; xsl:result-document writes its body into a new result tree
      ;; registered under @href on the transform context. Format /
      ;; method / etc. override the stylesheet's xsl:output spec for
      ;; this tree (per §17.1); we capture them here but the wiring
      ;; in v1 honours only @href + the body. Per-document output
      ;; overrides are deferred to a follow-on arc.
      ((eq local-sym (xsl-elt "result-document"))
       (let* ((href-avt (attr-avt elem nil "href"))
              (format-s (attr-value elem nil "format"))
              (method-s (attr-value elem nil "method"))
              ;; XSLT 4.0's select= in place of the body (COMPILE-SELECT-OR-CONTENT)
              (body     (compile-select-or-content elem))
              (v        (validation-attributes elem "xsl:result-document")))
         (list :result-document href-avt format-s method-s body
               ;; §25.4: both omitted → the in-scope [xsl:]default-validation
               ;; (:PRESERVE / :STRIP, the no-ops the runtime already reads).
               (validation-keyword v)
               ;; type= (§25.4.2 @type-attribute): the required type of the document's
               ;; single element child, applied by EXEC-RESULT-DOCUMENT
               ;; through VALIDATE-DOCUMENT-NODE-OR-FAIL (2026-09-04).
               (validation-type v)
               ;; The serialization attributes (XSLT 3.0 §25.1 @serialization-attributes: every
               ;; one `{ … }', an attribute value template), captured
               ;; as an alist of AVTs that EXEC-RESULT-DOCUMENT
               ;; evaluates and reads through OUTPUT-SPEC-FROM-READER
               ;; over the definition format= names (2026-09-16; the
               ;; JSON five were the first, the json-serialization arc).
               (%result-document-serialization-avts elem)
               ;; format= — §25.1 @format-attribute: `{ eqname }', an AVT naming an output
               ;; definition — with the instruction's in-scope
               ;; namespaces, against which the run-time value's prefix
               ;; resolves (XTDE1460 when it cannot).
               (attr-avt elem nil "format")
               ;; As (prefix uri) LISTS, not dotted pairs: the IR
               ;; walkers (the streamability analysis among them) take
               ;; every cons for a form and recurse into its cdr — a
               ;; dotted pair's cdr is a string and the walk broke
               ;; (si-fork-003, si-group-032 on the first gate).
               (result-document-namespace-bindings elem)
               ;; use-character-maps is `eqnames', not an AVT: resolved
               ;; here, as an xsl:output's is, and each name noted for
               ;; CHECK-CHARACTER-MAP-REFERENCES (XTSE1590, internal record of 2026-12-06).
               (let ((ucm (attr-value elem nil "use-character-maps")))
                 (and ucm (mapcar (lambda (n)
                                    (%note-character-map-reference
                                     (resolve-component-name n elem) elem))
                                  (split-whitespace ucm))))
               ;; The instruction's base URI, against which a relative
               ;; parameter-document resolves (§25.1 @parameter-document-base).
               (nav:base-uri elem))))
      ;; --- XSLT 3.0 §18.1 xsl:source-document ---
      ;; The REC's own defined result is a NON-STREAMING process: read
      ;; HREF exactly as fn:doc() would ("the process of obtaining a
      ;; document node given a URI is the same as for the doc
      ;; function"), then evaluate the body with that document's node
      ;; as context item, position/size 1. A processor without the
      ;; streaming feature "must still implement the instruction
      ;; (without being required to use streamed evaluation or to
      ;; check its streamability)". This engine answers
      ;; supports-streaming 'yes' (2026-10-06): STREAMABLE is judged by
      ;; §19 analysis (streamability.lisp) and selects streamed
      ;; evaluation at run time (exec-source-document), not here.
      ((eq local-sym (xsl-elt "source-document"))
       (let ((href-avt (required-attribute-avt elem "href" "xsl:source-document"))
             (streamable-p (xsl-boolean-attr (attr-value elem nil "streamable") nil))
             (accumulators-s (attr-value elem nil "use-accumulators"))
             (body (compile-sequence-constructor elem))
             ;; XTSE1505 — the exclusivity every validating instruction
             ;; shares, stated explicitly for this element by §18.1.1.
             (v (validation-attributes elem "xsl:source-document")))
         (list :source-document href-avt streamable-p
               ;; outside +DEFAULT-VALIDATION-SCOPE+: the written value
               (validation-keyword v)
               ;; RESOLVED (or a deferred lookup the validation seam
               ;; resolves) — the name as written reached the executor
               ;; and nothing resolved it (stream-104, 2026-10-05)
               (validation-type v)
               ;; use-accumulators: EQName* or #all — resolved by
               ;; RESOLVE-ACCUMULATOR-NAME (accumulators.lisp) the
               ;; same way accumulator declarations resolve their own
               ;; names, not by written prefix. Captured but not yet
               ;; enforced (accumulator applicability is declared v1
               ;; leniency — accumulators.lisp's own scope note).
               (and accumulators-s
                    (not (equal accumulators-s "#all"))
                    (mapcar (lambda (tok) (resolve-accumulator-name tok elem))
                            (split-whitespace accumulators-s)))
               (equal accumulators-s "#all")
               body
               (source-document-element-base elem))))
      ((eq local-sym (xsl-elt "with-param"))
       ;; Stray xsl:with-param outside xsl:call-template / xsl:apply-templates:
       ;; XSLT compile error per spec.
       (xslt-compile-error
         "XTSE0010 — xsl:with-param must be inside xsl:call-template or xsl:apply-templates"))
      ((eq local-sym (xsl-elt "param"))
       ;; Top-level xsl:param is handled by compile-stylesheet; inside
       ;; a template it's handled by compile-template-children.
       ;; Reaching here means it's mid-body — compile error.
       (xslt-compile-error
         "XTSE0010 — xsl:param may only appear at the top of a template or stylesheet"))
      (t (refuse-unhandled-xsl-element local)))))

(defun compile-xsl-number (elem)
  "Compile `<xsl:number value=? select=? count=? from=? level=? format=?/>`
   (§12).

   SELECT (new in XSLT 2.0) picks a different node whose position is
   counted — defaults to the context node when absent. VALUE supersedes
   the counting form entirely: if present, that expression yields the
   number to format, and SELECT / COUNT / FROM / LEVEL are ignored.

   IR: `(:xsl-number value-ir select-ir count-pat from-pat level
   format-avt options)`.

   OPTIONS is a plist of the §12.1 @number-attributes / §12.4 @options-plist attributes present —
   grouping-separator, grouping-size, lang, letter-value, ordinal,
   start-at — each a compiled ATTRIBUTE VALUE TEMPLATE (§12.4 @each-is-an-avt: \"each of
   these attributes is interpreted as an attribute value template\").
   Until 2026-09-18 they were not read at all; EXEC-XSL-NUMBER applies
   them (XSL-NUMBER-OPTIONS)."
  (let ((value-s  (attr-value elem nil "value"))
        (select-s (attr-value elem nil "select"))
        (count-s  (attr-value elem nil "count"))
        (from-s   (attr-value elem nil "from"))
        (level-s  (or (attr-value elem nil "level") "single"))
        (format-s (or (attr-value elem nil "format") "1")))
    (list :xsl-number
          (when value-s (compile-xpath value-s))
          (when select-s (compile-xpath select-s))
          (when count-s (compile-pattern count-s))
          (when from-s  (compile-pattern from-s))
          (intern (string-upcase level-s) :keyword)
          ;; format is an ATTRIBUTE VALUE TEMPLATE (§12.4 @format-is-an-avt) — gap 16:
          ;; stored literal, the picture tokenizer chewed on
          ;; "{$format-string}" itself (~100 XSLT30TS number tests).
          (compile-avt format-s)
          (loop for a in '("grouping-separator" "grouping-size" "lang"
                           "letter-value" "ordinal" "start-at")
                for v = (attr-value elem nil a)
                ;; A CONSTANT start-at that is not §12.1's @integer-list integer list is
                ;; static: XTSE0020, SaxonJ-HE 13.0's answer and XSLT30TS
                ;; number-0109's (a computed one is XTDE0030 at run time).
                when (and v (string= a "start-at") (not (find #\{ v))
                          (not (cl-ppcre:scan "^-?[0-9]+(\\s+-?[0-9]+)*$" v)))
                  do (xslt-compile-error "XTSE0020 — xsl:number start-at=~s is not a ~
                                          whitespace-separated list of integers" v)
                when v append (list (intern (string-upcase a) :keyword) (compile-avt v))))))

(defun split-when-attribute (elem)
  "The split-when attribute of the xsl:for-each-group ELEM, where
   XSLT-40-COMPILE-P; else NIL. spec:xslt-40#xsl-for-each-group “The xsl:for-each-group Element” The xsl:for-each-group
   Element: `If the split-when attribute is present, then its value must
   be an expression. This expression is evaluated once for every item in
   the population except the first. … If the effective boolean value of
   the expression is true, then this item forms the start of a new
   group'; it is a fifth grouping attribute, so the six `are mutually
   exclusive: it is a static error if none of these attributes is present
   or if more than one of them is present' (XTSE1080). Compiled as
   (:SPLIT-WHEN xpath-ir) by COMPILE-FOR-EACH-GROUP, its variables $group
   and $next bound by GROUP-SPLIT-WHEN and in scope for the static check
   through %SELFREF-IN-FORM-P. Until 2026-10-22 (afl-q4c Q1a) the
   attribute was not read, and a for-each-group with only split-when was
   XTSE1080 (XSLT 4.0 corpus for-each-group-401, -402). merge-when, the
   sixth, is not built."
  (and (xslt-40-compile-p) (attr-value elem nil "split-when")))

(defun %for-each-group-mode-spec (by adj start end split)
  "xsl:for-each-group's (MODE SPEC) from its grouping attributes' values BY,
   ADJ, START, END and SPLIT (each NIL when absent): MODE one of :group-by
   :group-adjacent :group-starting-with :group-ending-with :split-when, SPEC
   the compiled XPath IR (by / adjacent / split-when) or compiled PATTERN
   (starting-with / ending-with). Split out of COMPILE-FOR-EACH-GROUP
   2026-10-23, when split-when took it into the complexity band.

   XSLT 3.0 §14 @exactly-one-grouping-attribute requires EXACTLY ONE of the
   four grouping attributes. Until 2026-09-08 this cond enforced only the
   lower half — it picked the first one present and raised XTSE1080 when
   none was — so a stylesheet supplying TWO compiled clean with the later
   one silently ignored (XSLT30TS error-1080b: group-by + group-adjacent;
   error-1080c: group-starting-with + group-ending-with). Counting first,
   then dispatching, makes the two halves of one sentence one check."
  (let ((present (remove nil (list (and by "group-by")
                                   (and adj "group-adjacent")
                                   (and start "group-starting-with")
                                   (and end "group-ending-with")
                                   (and split "split-when")))))
    (cond
      ((null present)
       (xslt-compile-error
         "XTSE1080 — xsl:for-each-group needs one of group-by, ~
          group-adjacent, group-starting-with, group-ending-with~
          ~:[~;, split-when~]" (xslt-40-compile-p)))
      ((rest present)
       (xslt-compile-error
         "XTSE1080 — xsl:for-each-group has ~d grouping attributes ~
          (~{~a~^, ~}); exactly one is permitted"
         (length present) present))
      (by (list :group-by (compile-xpath by)))
      (adj (list :group-adjacent (compile-xpath adj)))
      (start (list :group-starting-with (compile-pattern start)))
      (end (list :group-ending-with (compile-pattern end)))
      (split (list :split-when (compile-xpath split))))))

(defun %for-each-group-collation (elem keyed-p)
  "xsl:for-each-group's grouping collation: ELEM's collation attribute, or
   the default collation when it has none. KEYED-P: group-by or
   group-adjacent is present. Split out of COMPILE-FOR-EACH-GROUP 2026-10-23.

   XSLT 3.0 §14.1 @grouping-collation: 'the collation attribute ... is used
   when comparing grouping keys'; absent, the default collation. Resolved
   here for the reason COMPILE-XSL-SORTS gives: the comparison happens in
   FORM-GROUPS, outside any stamp. XSLT 3.0 §14.1 @collation-is-an-avt
   writes the attribute as `collation? = { uri }' — an AVT (collations-0103,
   for-each-group-086 both pass a variable), so a braced value is compiled
   and resolved by EXEC-FOR-EACH-GROUP; a literal is refused now (XTDE1035
   through the sort door, the same condition).

   XSLT 3.0 §14.1 @xtse1090-static-error: '[ERR XTSE1090] It is a static
   error to specify the collation attribute ... if neither the group-by
   attribute nor group-adjacent attribute is specified.'"
  (let ((coll (attr-value elem nil "collation")))
    (when (and coll (not keyed-p))
      (xslt-compile-error
       "XTSE1090 — xsl:for-each-group has a collation attribute but ~
        neither group-by nor group-adjacent"))
    (cond ((null coll) (element-in-scope-default-collation elem))
          ((avt-p coll) (cons :avt (compile-avt coll)))
          (t (require-recognised-collation
              coll "XTDE1110" "xsl:for-each-group"
              :base-uri (element-static-base-uri elem))
             coll))))

(defun %for-each-group-composite-p (elem keyed-p)
  "True when ELEM's composite attribute is yes. KEYED-P: group-by or
   group-adjacent is present. Split out of COMPILE-FOR-EACH-GROUP 2026-10-23.

   composite=\"yes\" (XSLT 3.0 §14.1 @composite-one-key): ONE grouping key
   per item, the whole atomized sequence. Not read until 2026-09-19 (the
   group-by split the sequence into keys; SaxonJ-HE 13.0 does not).
   XTSE1090 without group-by / group-adjacent."
  (let ((composite (attr-value elem nil "composite")))
    (when (and composite (not keyed-p))
      (xslt-compile-error
       "XTSE1090 — xsl:for-each-group has a composite attribute but ~
        neither group-by nor group-adjacent"))
    (and composite (xsl-yes-p composite))))

(defun compile-for-each-group (elem)
  "Compile `<xsl:for-each-group select=... (group-by=... |
   group-adjacent=... | group-starting-with=... |
   group-ending-with=...)>` (§14 @for-each-group-syntax).

   IR: `(:for-each-group select-ir mode spec sorts body collation composite)`
   where MODE and SPEC are %FOR-EACH-GROUP-MODE-SPEC's — MODE one of
   :group-by :group-adjacent :group-starting-with :group-ending-with, or
   XSLT 4.0's :split-when (SPLIT-WHEN-ATTRIBUTE) — COLLATION is
   %FOR-EACH-GROUP-COLLATION's and COMPOSITE %FOR-EACH-GROUP-COMPOSITE-P's."
  (let* ((select-s (required-attribute elem "select" "xsl:for-each-group"))
         (select-ir (compile-xpath select-s))
         (by   (attr-value elem nil "group-by"))
         (adj  (attr-value elem nil "group-adjacent"))
         (mode-spec
           (%for-each-group-mode-spec
            by adj
            (attr-value elem nil "group-starting-with")
            (attr-value elem nil "group-ending-with")
            ;; split-when is XSLT 4.0's (SPLIT-WHEN-ATTRIBUTE): below 4.0 it
            ;; is not read here, and the validator's attribute rule answers
            (split-when-attribute elem)))
         (sorts (compile-xsl-sorts elem))
         (body (compile-sequence-constructor-skipping-sorts elem)))
    (list :for-each-group select-ir
          (first mode-spec) (second mode-spec)
          sorts body
          (%for-each-group-collation elem (or by adj))
          (%for-each-group-composite-p elem (or by adj)))))

(defun compile-analyze-string (elem)
  "Compile `<xsl:analyze-string select=XPATH regex=AVT flags=AVT?>`
   (§15). Children: xsl:matching-substring, xsl:non-matching-substring
   (both optional), xsl:fallback (ignored — we don't emit dynamic
   regex errors through fallback yet).

   IR: `(:analyze-string select-ir regex-avt flags-avt
                          matching-body non-matching-body [:4.0])`
   Each body is a sequence-constructor list (possibly nil).

   The trailing :4.0 is the regex's language version, written only where
   XSLT-40-COMPILE-P: a version=\"4.0\" instruction reads F&O 4.0's regex
   syntax, and every other one keeps 3.0's IR and 3.1's regex syntax,
   whatever the host asked for (EXEC-ANALYZE-STRING; RX1, 2026-10-13)."
  (let* ((select-s (required-attribute elem "select" "xsl:analyze-string"))
         (select-ir (compile-xpath select-s))
         (regex-avt (required-attribute-avt elem "regex" "xsl:analyze-string"))
         (flags-avt (attr-avt elem nil "flags"))
         (matching-body nil)
         (non-matching-body nil))
    (dolist (child (nav:child-nodes elem))
      (when (xsl-element-p child)
        (let ((n (nav:local-name child)))
          (cond
            ;; each in its own static context (WITH-ELEMENT-STATIC-CONTEXT, decision of 2026-12-07)
            ((equal n "matching-substring")
             (setf matching-body (with-element-static-context (child) (compile-select-or-content child))))
            ((equal n "non-matching-substring")
             (setf non-matching-body (with-element-static-context (child) (compile-select-or-content child))))
            ((equal n "fallback") nil)))))
    (list* :analyze-string select-ir regex-avt flags-avt
           matching-body non-matching-body
           (and (xslt-40-compile-p) (list :4.0)))))

(defun %sort-key-collation (c coll-s default-collation)
  "The collation slot of one xsl:sort / xsl:merge-key C: an explicit
   literal @collation COLL-S as written; NIL for an AVT (resolved later,
   into the same slot); else, when DEFAULT-COLLATION, the in-scope
   [xsl:]default-collation (§3.4) — xsl:merge-key takes NO default: an
   absent @collation is the codepoint one (merge-074, W3C bug 29117)."
  (cond ((and coll-s (not (avt-p coll-s))) coll-s)
        ((avt-p coll-s) nil)
        ((not default-collation) nil)
        (t (element-in-scope-default-collation c))))

(defun composite-sort-keys-p (child)
  "May an xsl:sort key value be a sequence of more than one item here —
   CHILD \"sort\" where XSLT-40-COMPILE-P? spec:xslt-40#comparing-sort-keys “Comparing Sort Key Values” Comparing Sort
   Key Values: `Composite sort keys are allowed in xsl:sort' (PR 1674), and
   `In general the sort key values (after any conversion) are sequences of
   atomic items', compared item by item (SORT-KEY-COMPARE-VALUES). Below 4.0
   a key of two items stays XSLT 3.0's type error XTTE1020, and an
   xsl:merge-key (CHILD \"merge-key\") keeps its own rules. Until 2026-10-22
   (afl-q4c Q1b) every version refused it (XSLT 4.0 corpus sort-081b,
   sort-082)."
  (and (string= child "sort") (xslt-40-compile-p) t))

(defun compile-xsl-sorts (elem &key (child "sort") (default-collation t))
  "Collect `xsl:sort` children of ELEM (in source order) into a list of
   `(:sort key-ir order data-type deferred collation case-order lang
   composite)` descriptors, COMPOSITE true where a key value may be a
   sequence (COMPOSITE-SORT-KEYS-P). ELEM is an
   xsl:for-each or xsl:apply-templates element; xsl:sort children
   must appear before the sequence constructor per spec §13.3. (CHILD
   \"merge-key\" with DEFAULT-COLLATION NIL compiles an xsl:merge-source's
   xsl:merge-key children the same way — §15.5 defines them by the
   xsl:sort rules — for COMPILE-MERGE.)

   ORDER and DATA-TYPE are the values written LITERALLY, already
   refused by the §13.1 @refused-in-validate rule in validate.lisp if they were outside
   their value space, so the interning here cannot produce a keyword
   SORT-KEY-ATOMIZE has no arm for. DEFERRED carries the attributes
   §13.1 @written-as-an-avt writes as `{...}` and this stylesheet actually wrote as an
   AVT; it is NIL for almost every stylesheet, which is what keeps the
   sort loop free of per-item attribute work.

   DATA-TYPE IS NIL WHEN THE ATTRIBUTE IS ABSENT, and that is a THIRD
   state, not a synonym for `text`. It defaulted to :TEXT here until
   2026-08-29, which is XSLT 1.0's rule surviving into 3.0: every sort
   key was stringified before comparison, so `<xsl:sort
   select=\"number(@n)\" order=\"descending\"/>` returned 7 5 30 2 14 1
   where the same sort with data-type=\"number\" returned 30 14 7 5 2 1.

   §13.1.2 (src/xslt/sort-13.xml, and quoted at :sort-default-is-typed
   in sort-notes.lisp): \"In the absence of such a cast, the sort key
   values are compared using the rules appropriate to their datatype\",
   and `data-type` \"remains available\" only \"For backwards
   compatibility with XSLT 1.0\". So absent means COMPARE BY TYPE, and
   the two 1.0 keywords keep meaning exactly what they meant.

   The AVT case defaults to NIL too, and must: whatever the AVT
   evaluates to is written over this by %RESOLVE-ONE-SORT-ATTRIBUTES
   before any comparison happens, so a :TEXT placeholder here would be
   a lie that is never read — and would become the answer if that
   resolution were ever skipped."
  (let (sorts)
    (dolist (c (nav:child-nodes elem))
      (when (xsl-element-p c child)
        (element-let* (c)   ; its own static context (WITH-ELEMENT-STATIC-CONTEXT)
              ((select-s (attr-value c nil "select"))
               (order-s  (attr-value c nil "order"))
               (dtype-s  (attr-value c nil "data-type"))
               (coll-s   (attr-value c nil "collation"))
               ;; §13.1.1: "The Nth sort key value is computed by
               ;; evaluating either the select attribute or the
               ;; contained sequence constructor of the Nth xsl:sort
               ;; element, or the expression . (dot) if neither is
               ;; present." Until 2026-09-02 the middle arm did not
               ;; exist — a select-less xsl:sort was `.` whatever it
               ;; contained, and XSLT30TS sort-004 / sort-051 sorted
               ;; by the item's own string. (:SORT-BODY ir...) is read
               ;; by EVAL-SORT-KEY; the select+content clash is
               ;; XTSE1015, refused in validate.lisp before this runs.
               (body     (unless select-s (compile-sequence-constructor c)))
               (key-ir   (cond (select-s (compile-xpath select-s))
                               (body (cons :sort-body body))
                               ;; §15.5: an xsl:merge-key's value is its
                               ;; select, else its content — EMPTY content
                               ;; is the empty sequence, not `.'
                               ((string= child "merge-key") (list :sort-body))
                               (t '(:context-item)))))
          ;; A literal @collation is knowable now, so ask now rather
          ;; than once per sort. This reports XTDE1035 for a stylesheet
          ;; whose xsl:sort never runs, which the spec does not require;
          ;; it is the same early-detection latitude §13.1 @early-detection-latitude grants
          ;; explicitly for XTDE0030, taken deliberately for the cost.
          (when (and coll-s (not (avt-p coll-s)))
            (require-recognised-sort-collation coll-s))
          (push (list :sort key-ir
                      (if (or (null order-s) (avt-p order-s))
                          :ascending
                          (intern (string-upcase order-s) :keyword))
                      (if (or (null dtype-s) (avt-p dtype-s))
                          nil
                          (intern (string-upcase dtype-s) :keyword))
                      (compile-deferred-sort-attributes c)
                      ;; §13.1.3 @which-collation — WHICH collation this sort compares
                      ;; under, decided here because the comparison
                      ;; happens in APPLY-XSL-SORTS, after every
                      ;; expression's stamp has unwound (Arc 2 of the
                      ;; collation census; Arc 1 measured that a
                      ;; lexical binding cannot reach a sort key):
                      ;;   an explicit @collation, as written (an AVT
                      ;;   is resolved later, into this same slot);
                      ;;   else the in-scope [xsl:]default-collation
                      ;;   (§3.4), which is also what §13.1.3 @names-the-same-default names
                      ;;   'in the absence of a collation attribute'
                      ;;   when lang and case-order are absent too.
                      (%sort-key-collation c coll-s default-collation)
                      ;; case-order and lang, literal (an AVT resolves
                      ;; later). Read for the first time on 2026-09-02:
                      ;; both were validated and never consulted.
                      (let ((s (attr-value c nil "case-order")))
                        (and s (not (avt-p s)) (intern (string-upcase s) :keyword)))
                      (let ((s (attr-value c nil "lang")))
                        (and s (not (avt-p s)) s))
                      ;; a composite sort key admitted (COMPOSITE-SORT-KEYS-P)
                      (composite-sort-keys-p child))
                sorts))))
    (nreverse sorts)))

(defun compile-deferred-sort-attributes (elem)
  "Compile the xsl:sort attributes of ELEM whose values are AVTs.

   Returns an alist of (role-keyword . compiled-avt), or NIL when
   every attribute was written literally. Keyed by ROLE, not by name:
   the name is matched as text once, here, and the runtime resolver
   then compares keywords. Only the six §13.1 declares are collected —
   `select` is an expression, not an AVT, and a foreign-namespace
   attribute is not ours to evaluate."
  (let (out)
    (dolist (a (nav:attributes elem) (nreverse out))
      (let ((role (and (unqualified-attribute-p a)
                       (xsl-sort-attribute-role (nav:local-name a)))))
        (when role
          (let ((v (nav:string-value a)))
            (when (avt-p v)
              (push (cons role (compile-avt v)) out))))))))

(defun compile-sequence-constructor-skipping-sorts (elem)
  "Like compile-sequence-constructor, but skip xsl:sort (already
   collected by compile-xsl-sorts) and xsl:with-param at the top of
   ELEM's children. These are declarations, not instructions.

   AT THE TOP is now enforced, not merely described. This docstring
   said \"at the top\" from the beginning and the loop skipped a sort
   ANYWHERE among the children, so `<xsl:for-each><xsl:value-of/>
   <xsl:sort/></xsl:for-each>` compiled clean with the sort silently
   discarded — the sort key was not applied and nothing said so
   (XSLT30TS error-0010al, fixed 2026-09-08). A misplaced declaration
   that is quietly dropped is worse than one that is refused, because
   the stylesheet then runs and produces plausibly-ordered output."
  (let (ops (seen-instruction nil) (expand-text-p (effective-expand-text-p elem)))
    (dolist (child (stylesheet-body-children elem))
      (case (if (stringp child) :text (nav:node-type child))
        ;; COMPILE-TEXT-OP, as every body compiler: this one pushed the
        ;; text through untouched, so `{position()}' inside xsl:for-each
        ;; under expand-text="yes" came out literally — the FOURTH body
        ;; compiler to miss text value templates (XSLT30TS
        ;; si-for-each-005, si-iterate-005, si-group-A05..C05; 2026-10-05)
        (:text (push (compile-text-op (if (stringp child) child (nav:string-value child))
                                      expand-text-p)
                     ops))
        (:element
         (cond
           ((and (equal (nav:namespace-uri child) +xsl-namespace+)
                 (member (nav:local-name child) '("sort" "with-param")
                         :test #'equal))
            (when seen-instruction
              (xslt-compile-error
                "XTSE0010 — xsl:~a must precede the other content of ~
                 xsl:~a" (nav:local-name child) (nav:local-name elem)))
            ;; skip — collected elsewhere
            nil)
           ((equal (nav:namespace-uri child) +xsl-namespace+)
            (setf seen-instruction t)
            (push (compile-body-element child) ops))
           (t (setf seen-instruction t)
              (push (compile-body-element child) ops))))
        ((:comment :processing-instruction) nil)))
    (wrap-conditional-content (nreverse ops))))

(defun with-param-ir (name source tunnel-p as)
  "(NAME SOURCE TUNNEL-P AS [AS-PLAN]): one xsl:with-param's IR, with AS's
   plan (DECLARATION-AS-PLAN) after it when it declares one, which the
   with-param's door (RESOLVE-WITH-PARAMS and its siblings) converts by
   (internal record of 2026-12-16); an undeclared one's IR is as it was."
  (if as
      (list name source tunnel-p as (declaration-as-plan as))
      (list name source tunnel-p as)))

(defun compile-with-params (elem)
  "Collect xsl:with-param children of ELEM into a list of
   `(name source tunnel-p as-type)` tuples. TUNNEL-P is T when the
   with-param carries `tunnel=\"yes\"` (XSLT 2.0 §10.1.2 @tunnel-yes).

   AS-TYPE was DROPPED here until 2026-08-30 — the attribute was never
   read, so `<xsl:with-param as=\"xs:integer\" select=\"\'abc\'\"/>` bound
   silently where Saxon raises XTTE0590 (3 cells, all failure modes).
   §10.1.2 @a-real-conversion makes it a real conversion in its own right, and the REC is
   explicit that there are TWO in sequence: \"the supplied value of the
   parameter will first be processed according to the rules of the as
   attribute on the xsl:with-param element, and the resulting value will
   then be further processed according to the rules of the as attribute
   on the xsl:param element\". RESOLVE-WITH-PARAMS applies this one; the
   callee\'s own as= still applies afterwards, which is the ordering that
   sentence requires."
  (let (params)
    (dolist (child (nav:child-nodes elem))
      (when (xsl-element-p child "with-param")
        (element-let* (child)   ; its own static context (WITH-ELEMENT-STATIC-CONTEXT)
              ((name (resolve-variable-name
                       (required-attribute child "name" "xsl:with-param")
                       child))
               (select (attr-value child nil "select"))
               (body (compile-sequence-constructor child))
               ;; the boolean type: yes/true/1 (see COMPILE-TEMPLATE-PARAM)
               (tunnel-p (xsl-yes-p (attr-value child nil "tunnel")))
               ;; canonicalised once (internal record of 2026-12-16): until then up to three
               ;; times here, and the text as written kept, so its plan was
               ;; made at its first run-time use
               (as (or (canonical-as-type (attr-value child nil "as") child)
                       (disqualified-binding-as child))))
          ;; XTSE0670 — "It is a static error if two or more sibling
          ;; xsl:with-param elements have name attributes that represent
          ;; the same expanded QName." (iterate-013)
          (when (find name params :key #'first :test #'equal)
            (xslt-compile-error
              "XTSE0670 — xsl:with-param ~A is supplied twice"
              (cl-xml-vocabularies/eqname:name-string name)))
          (cond
            ((and select body)
             (xslt-compile-error
               "XTSE0620 — xsl:with-param cannot have both select and body (~A)"
               (cl-xml-vocabularies/eqname:name-string name)))
            (select
             (let ((ir (compile-xpath select)))
               ;; §2.9: the with-param's OWN as= (the first of §10.1.2's @with-param-as
               ;; two conversions), refused now with XTTE0590 — the code
               ;; RESOLVE-WITH-PARAMS raises — when no value can convert.
               (%check-static-as-type
                ir as "XTTE0590"
                (format nil "xsl:with-param ~a" (cl-xml-vocabularies/eqname:name-string name)))
               (push (with-param-ir name (list :xpath ir) tunnel-p as) params)))
            ;; §9.5: empty content with neither select nor as is the
            ;; zero-length string, not an empty temporary tree.
            ((%empty-binding-zero-length-string select as body)
             (push (with-param-ir name (%empty-binding-zero-length-string select as body)
                                  tunnel-p as)
                   params))
            (t (push (with-param-ir name (cons :body body) tunnel-p as) params))))))
    (nreverse params)))

(defun attr-avt (elem namespace-uri local-name)
  "Like ATTR-VALUE but compiles the string to an AVT. Returns NIL if
   the attribute is absent (so callers can distinguish missing vs
   empty)."
  (let ((s (attr-value elem namespace-uri local-name)))
    (when s (compile-avt s))))

(defun compile-select-or-content (elem)
  "The content of ELEM, an element XSLT 4.0 lets take a select attribute
   in place of its sequence constructor: the select attribute as one
   xsl:sequence where XSLT-40-COMPILE-P, else its sequence constructor.
   The one owner of that shape (day5 item 01, 2026-10-21; it was
   COMPILE-BRANCH-BODY, xsl:when and xsl:otherwise only, since
   2026-10-12). Its elements:

     xsl:when, xsl:otherwise — spec:xslt-40#xsl-choose “Conditional Processing with xsl:choose” Conditional Processing with
       xsl:choose returns `the result of evaluating its select attribute
       or contained sequence constructor as appropriate';
     xsl:matching-substring, xsl:non-matching-substring — spec:xslt-40#analyze-string “The xsl:analyze-string Instruction”
       The xsl:analyze-string Instruction: `The xsl:matching-substring
       and xsl:non-matching-substring elements within xsl:analyze-string
       may now take a select attribute in place of a contained sequence
       constructor' (4.0 corpus analyze-string-401/402);
     xsl:result-document — spec:xslt-40#creating-result-trees “Creating Secondary Results”:
       `The input to the serializer can be defined using the select
       attribute of xsl:result-document as an alternative to using a
       sequence constructor' (result-document-1601/1602).

   The two are exclusive, by the draft's constructing-sequences rule:
   `[ERR XTSE3185] For the elements xsl:sequence, xsl:on-empty,
   xsl:on-non-empty, xsl:when, xsl:otherwise, xsl:matching-substring,
   xsl:non-matching-substring, xsl:map, xsl:map-entry, xsl:array,
   xsl:array-member, and xsl:result-document, it is a static error if the
   select attribute is present and the instruction has children other
   than xsl:fallback.' (The 4.0 corpus's choose-4502/4503 expect XTSE0010
   for that case; the draft names XTSE3185, and the draft is followed —
   2026-10-12.) The select attribute is in ELEM's own static context."
  (let ((select-s (and (xslt-40-compile-p) (attr-value elem nil "select"))))
    (cond ((null select-s) (compile-sequence-constructor elem))
          ((non-fallback-content-p elem)
           (xslt-compile-error
            "XTSE3185 — xsl:~a: the select attribute and the contained sequence constructor are mutually exclusive"
            (nav:local-name elem)))
          (t (let ((*compile-element* elem))
               (list (list :xsl-sequence (compile-xpath select-s))))))))

(defun compile-choose-branches (elem)
  "Return a list of (:when test-ir body) / (:otherwise body) branches,
   in source order. At least one branch must be xsl:when (spec requires
   ≥1 when), and xsl:otherwise — if present — must be last (enforced
   here just by structure; the spec's ordering is informative).

   Each branch compiles with ITSELF as *COMPILE-ELEMENT*: an xsl:when's
   test is in that element's static context, so a namespace it declares
   is in scope for its test (XSLT 3.0 §5.1.1). Compiled under the
   xsl:choose instead, choose-0106's three `$u = $q' tests — one per
   xmlns:my — could not tell their prefixes apart (found by the Rust
   tier's step 40)."
  (let (branches)
    (dolist (child (nav:child-nodes elem))
      (when (xsl-element-p child)
        (element-let* (child) ((name (nav:local-name child)))
          (cond
            ((equal name "when")
             (let* ((test-s (attr-value child nil "test"))
                    (test-ir (when test-s (compile-xpath test-s))))
               (unless test-ir
                 (xslt-compile-error "XTSE0010 — xsl:when requires `test`"))
               (push (list :when test-ir (compile-select-or-content child))
                     branches)))
            ((equal name "otherwise")
             (push (list :otherwise (compile-select-or-content child))
                   branches))))))
    (nreverse branches)))

(defun %empty-binding-zero-length-string (select as-type body)
  "XSLT 3.0 §9.5 @variable-values, verbatim: `If the variable-binding
   element has empty content and has neither a select attribute nor an
   as attribute, then the supplied value of the variable is a
   zero-length string.' It is not the empty sequence, and — this is the
   one that bites — it is not a temporary tree either: an EMPTY
   sequence constructor under the general rule would build a document
   node with no children, and the rule exists to say that it does not.

   Returns the binding's source IR for that case, NIL when the rule
   does not apply (a select, an as, or a non-empty body).

   Until 2026-09-22 all four binding elements missed it. `<xsl:variable
   name=\"empty\"/>` bound an empty temporary tree, so
   `<xsl:apply-templates select=\"$empty\"/>` dispatched on a DOCUMENT
   node — which a `match=\"/\"` rule matches, so the rule that built the
   variable ran again, for ever (XSLT30TS type-0159; the engine's
   template-depth limit turned it into a message, and the compiled Rust
   tier, which has no such limit, aborted on a stack overflow — which is
   how it was found). SaxonJ-HE 13.0 answers `instance of xs:string` for
   all four (scratchpad/ck, 2026-09-22)."
  (when (and (null select) (null as-type) (null body))
    ;; the IR COMPILE-XPATH gives for `''`, written out
    (list :xpath '(:literal ""))))

(defun variable-ir (name source as-type)
  "(:variable NAME SOURCE AS-TYPE [AS-PLAN]): a local xsl:variable's IR,
   with AS-TYPE's plan (DECLARATION-AS-PLAN) after it when it declares one,
   which EXEC-VARIABLE hands its door (internal record of 2026-12-16); an undeclared one's IR is
   as it was."
  (if as-type
      (list :variable name source as-type (declaration-as-plan as-type))
      (list :variable name source as-type)))

(defun compile-variable (elem)
  "xsl:variable name=NAME (select=EXPR | BODY) [as=TYPE].

   IR: (:variable name source as-type) where source is (:xpath ir)
   for select-form (or, under as=, a single-xsl:sequence body, the common
   `<xsl:variable as=...><xsl:sequence select=EXPR/></xsl:variable>`
   pattern, which binds the raw value), else (:rtf body base-uri) —
   without as= a single xsl:sequence too, whose nodes the temporary
   tree copies (§5.7.1).
   BASE-URI is ELEM's own static base URI (ELEMENT-STATIC-BASE-URI),
   baked in at compile time so EVALUATE-RTF can stamp the temporary
   tree it builds with the base URI the CONSTRUCTING INSTRUCTION had
   in the stylesheet, per XDM §5.2.

   AS-TYPE threads to exec-variable: with as= a sequence-friendly
   body evaluates as a real XDM sequence and the value is coerced
   per the sequence type; without as= a body denotes a temporary
   tree (§9.4) — unchanged RTF semantics."
  (let* ((name   (resolve-variable-name
                   (required-attribute elem "name" "xsl:variable")
                   elem))
         (select (attr-value elem nil "select"))
         (as-type (or (canonical-as-type (attr-value elem nil "as") elem)
                      (disqualified-binding-as elem)))
         (body   (compile-sequence-constructor elem)))
    (cond
      ((and select (not (null body)))
       (xslt-compile-error
         "XTSE0620 — xsl:variable cannot have both select and a body (~A)"
         (cl-xml-vocabularies/eqname:name-string name)))
      (select
       (let ((ir (compile-xpath select)))
         ;; §2.9: a select no value of which can become the as= type
         ;; is refused now (XTTE0570, the variable's own code), not at
         ;; the first read — and a variable never read is refused too.
         (%check-static-as-type
          ir as-type "XTTE0570"
          (format nil "xsl:variable ~a" (cl-xml-vocabularies/eqname:name-string name)))
         (variable-ir name (list :xpath ir) as-type)))
      ;; Body = single xsl:sequence select=... under as= → bind the raw
      ;; value, which is §9.3's `obtained by evaluating the sequence
      ;; constructor'. Without as= the body is a temporary tree like any
      ;; other (§9.4 @temporary-tree-without-as): until internal record of 2026-11-15 this
      ;; branch ignored as=, so `<xsl:variable name="d"><xsl:sequence
      ;; select="$cs"/></xsl:variable>' was $cs itself, not a document of
      ;; copies, and key()'s third argument over it XTDE1270.
      ((and as-type
            (= (length body) 1)
            (consp (car body))
            (eq (caar body) :xsl-sequence))
       (let ((ir (second (car body))))
         (%check-static-as-type
          ir as-type "XTTE0570"
          (format nil "xsl:variable ~a (its xsl:sequence)" (cl-xml-vocabularies/eqname:name-string name)))
         (variable-ir name (list :xpath ir) as-type)))
      ;; §9.5: empty content, no select, no as — a zero-length string,
      ;; not the empty temporary tree the general rule would build.
      ((%empty-binding-zero-length-string select as-type body)
       (variable-ir name (%empty-binding-zero-length-string select as-type body) as-type))
      (t
       (variable-ir name
                    (list :rtf body (element-static-base-uri elem))
                    as-type)))))

(defun %lre-inherit-namespaces-p (elem)
  "An LRE's xsl:inherit-namespaces (XSLT 3.0 §11.1.2, default yes) as a
   boolean, refusing a value outside the boolean's lexical space: XTSE0020
   (XSLT30TS namespace-2633, `xsl:inherit-namespaces=\" \"')."
  (let ((raw (attr-value elem +xsl-namespace+ "inherit-namespaces")))
    (when (and raw (not (member (xsl-trim raw) '("yes" "true" "1" "no" "false" "0")
                                :test #'equal)))
      (xslt-error "XTSE0020 — xsl:inherit-namespaces=~s is not yes or no" raw))
    (xsl-boolean-attr raw t)))

(defun compile-literal-result-element (elem)
  "Compile ELEM as a literal result element. Per XSLT 2.0 §11.1, ALL
   attributes in the xsl: namespace are excluded from the output —
   `xsl:version`, `xsl:use-attribute-sets`, `xsl:type`,
   `xsl:validation`, `xsl:default-xpath-namespace`,
   `xsl:exclude-result-prefixes`, `xsl:extension-element-prefixes`
   are compile-time directives, not result-tree attributes.

   xsl:version here rebinds the effective version for this
   element's subtree (§3.8 lexical scoping) — a version=\"1.0\"
   island inside a 3.0 template compiles its expressions with the
   BC stamp, and vice versa."
  (element-let* (elem)   ; its whole static context (WITH-ELEMENT-STATIC-CONTEXT)
        ((ns (nav:namespace-uri elem))
         (local (nav:local-name elem))
         (raw-attrs (nav:attributes elem))
         (use-sets (parse-use-attribute-sets elem))
         (attrs (mapcar #'compile-literal-attr
                        (remove-if (lambda (a)
                                     (equal (or (nav:namespace-uri a) "")
                                            +xsl-namespace+))
                                   raw-attrs)))
         (children (compile-sequence-constructor elem))
         ;; xsl:type / xsl:validation (§25.4, arc 2 2026-08-20): the
         ;; LRE-attached spelling of the same seam xsl:element/
         ;; attribute/copy/copy-of take as plain `type`/`validation`.
         (v (validation-attributes elem :literal-result-element)))
    (list :literal-result-element ns local attrs children use-sets
          ;; The element's OWN prefix. Without it `<b:b xmlns:b="uri:b"/>`
          ;; came out as `<b xmlns="uri:b"/>`: same expanded name,
          ;; different namespace nodes, so in-scope-prefixes on the
          ;; result disagreed with every other processor.
          (extract-prefix (nav:qualified-name elem))
          ;; And its own in-scope namespaces, not the stylesheet
          ;; element's — see LITERAL-ELEMENT-RESULT-NAMESPACES.
          (literal-element-result-namespaces elem)
          (validation-type v)
          (validation-mode v)
          ;; preserve, distinct from strip/absent: what the element's
          ;; contained nodes keep. §25.4: both omitted → the in-scope
          ;; [xsl:]default-validation, which is what an LRE inside
          ;; `default-validation="preserve"' keeps for its typed
          ;; xsl:attribute children (import-schema-002).
          (validation-preserve-p v)
          ;; for a parentless result (%CONSTRUCT-WITH-BASE)
          (lre-context-static-base elem)
          ;; xsl:inherit-namespaces (XSLT 3.0 §11.1.2, default yes): read
          ;; by the validator only until 2026-10-06, so the LRE's children
          ;; inherited its namespace nodes regardless (xml-version-026)
          (%lre-inherit-namespaces-p elem))))

(defun lre-context-static-base (elem)
  "The declared static base of the context literal result element ELEM
   is written in — its parent element's (ELEMENT-DECLARED-STATIC-BASE-
   URI), NIL where the module's stands. The parent's, not ELEM's own: an
   xml:base ON the LRE is copied to the result and resolves against this
   once; folding it in here too resolved it twice (`x/x/'). One parent
   read, in a function of its own: inside COMPILE-LITERAL-RESULT-ELEMENT
   it joined that function's iteration and the M1 audit read the pair as
   a re-derivation of ROOT."
  (let ((parent (nav:parent-node elem)))
    (and parent (eq (nav:node-type parent) :element)
         (element-declared-static-base-uri parent))))

(defun %designated-namespace-uris (elem names)
  "The namespace URIs NAMES — a parsed exclude-result-prefixes or
   extension-element-prefixes value — designate AT ELEM, the element
   carrying the attribute. XSLT 3.0 §11.1.3: \"The designation of a
   namespace as an excluded namespace is effective within the subtree of
   the stylesheet module rooted at the element bearing the
   [xsl:]exclude-result-prefixes attribute\", and what is designated is
   the namespace a prefix is BOUND TO there, not the prefix: #all is
   every namespace in scope at ELEM, #default its default namespace.
   Compared by prefix until 2026-10-05, so `a' excluded on an ancestor
   also dropped a descendant's `xmlns:a' bound to another URI, and `c'
   bound deeper to e.uri was lost (XSLT30TS namespace-0911)."
  (let ((bindings (nav:in-scope-namespace-bindings elem)))
    (loop for name in names
          append (cond ((equal name "#all") (mapcar #'cdr bindings))
                       (t (let* ((p (if (equal name "#default") "" name))
                                 (b (find p bindings :key (lambda (b) (or (car b) ""))
                                                     :test #'equal)))
                            (and b (list (cdr b)))))))))

(defun literal-element-result-namespaces (elem)
  "The namespace nodes ELEM contributes to the result tree (§11.1).

   Every namespace in scope AT THE ELEMENT, minus the xsl: namespace
   and minus the prefixes excluded by exclude-result-prefixes /
   extension-element-prefixes anywhere on its ancestor chain.

   This replaces COLLECT-RESULT-NAMESPACES, which read only the
   declarations on xsl:stylesheet itself and said so in its own
   docstring — `limitations of this first cut'. The limitation was
   load-bearing: a prefix declared on an inner element (the ordinary
   way to write `<c xmlns:d=\"uri:d\">` inside a variable) reached the
   result tree from no path at all, and the declaration that it was
   the common case had never been re-checked against a test that
   asks. In-scope bindings are inherited, so the root declarations
   this used to collect are a SUBSET of what each element now
   reports."
  (let ((excluded '())
        (extension '()))
    ;; Walk outwards: the exclusions are cumulative over the chain.
    ;; ANCESTOR-OR-SELF, innermost first — the navigator's axis, not a
    ;; hand-rolled parent walk. (The hand-rolled walk read to the M1
    ;; derivation-clone guard as a second implementation of ROOT, and
    ;; the guard was right that it had the SHAPE of one; using the axis
    ;; says what is meant.) Elements only: a document node has no
    ;; exclusion attributes.
    (loop for e in (module-element-chain elem)
          ;; [xsl:]-standard attributes (%STANDARD-ATTRIBUTE): an
          ;; unprefixed exclude-result-prefixes on a literal result
          ;; element is a literal attribute, not a designation
          do (let ((ex (%standard-attribute e "exclude-result-prefixes"))
                   (xt (%standard-attribute e "extension-element-prefixes")))
               ;; URIs, designated where the attribute stands
               ;; (%DESIGNATED-NAMESPACE-URIS), not prefixes
               (when ex
                 (setf excluded (append (%designated-namespace-uris e (parse-prefix-list ex))
                                        excluded)))
               (when xt
                 (setf extension (append (%designated-namespace-uris e (parse-prefix-list xt))
                                         extension)))))
    ;; §11.1.4: "A namespace node whose string value is a TARGET
    ;; namespace URI is copied to the result tree, whether or not the URI
    ;; identifies an excluded namespace" — even under #all. The targets
    ;; are this module's xsl:namespace-alias result namespaces
    ;; (MODULE-ALIAS-TARGET-URIS; use-package-108, whose library excludes
    ;; `p' and aliases xs → p, answers <out xmlns:p=…> — SaxonJ-HE 13.0).
    (let ((targets (module-alias-target-uris elem)))
      (loop for binding in (nav:in-scope-namespace-bindings elem)
            for uri = (cdr binding)
            when (or (member uri targets :test #'equal)
                     (not (or (zerop (length uri)) ; xmlns="", no namespace node
                              (equal uri +xsl-namespace+)
                              (member uri excluded :test #'equal)
                              (member uri extension :test #'equal))))
              collect binding))))

(defun module-alias-target-uris (elem)
  "The TARGET namespace URIs of the xsl:namespace-alias declarations at
   the top level of ELEM's stylesheet module (§11.1.4): each
   result-prefix resolved at its declaration, `#default' being that
   element's default namespace. Declarations in OTHER modules
   (xsl:include / xsl:import) are not seen here."
  (let ((root (car (last (module-element-chain elem)))))
    (and root
         (loop for c in (nav:child-nodes root)
               when (xsl-element-p c "namespace-alias")
                 append (let* ((rp (xsl-trim (attr-value c nil "result-prefix")))
                               (uri (and rp
                                         (cdr (assoc (if (equal rp "#default") "" rp)
                                                     (nav:in-scope-namespace-bindings c)
                                                     :test #'equal)))))
                          (and uri (plusp (length uri)) (list uri)))))))

(defun compile-literal-attr (attr)
  "Compile an attribute on a literal result element. Always emits an
   AVT — constant attributes are just an AVT with a single literal
   segment, so the runtime path is uniform.

   The source prefix is captured so namespaced attributes (`xml:lang`,
   `xlink:href`, …) round-trip with the prefix STP needs when adding
   them to a namespaced QName."
  (let* ((qname (nav:qualified-name attr))
         (colon (and qname (position #\: qname)))
         (prefix (and colon (subseq qname 0 colon))))
    (list :attribute-avt
          (or (nav:namespace-uri attr) "")
          (nav:local-name attr)
          (compile-avt (nav:string-value attr))
          prefix)))

;;; ===================================================================
;;; Attribute Value Templates (XSLT 3.0 §5.6.1)
;;;
;;; An AVT is a string containing literal text plus embedded
;;; `{expression}` segments. `{{` and `}}` are literal `{` and `}`.
;;; Compiled form: (:avt segment...) where each segment is either a
;;; string (literal) or (:expr xpath-ir).
;;; ===================================================================

(defun %empty-enclosed-expression-p (string start end)
  "Is STRING between START and END only whitespace and XPath comments
   `(: … :)' — which nest — i.e. an empty enclosed expression?"
  (let ((i start) (comment 0))
    (flet ((at (j c) (and (< j end) (char= (char string j) c))))
      (loop while (< i end)
            do (let ((ch (char string i)))
                 (cond ((and (char= ch #\() (at (1+ i) #\:)) (incf comment) (incf i 2))
                       ((and (plusp comment) (char= ch #\:) (at (1+ i) #\))) (decf comment) (incf i 2))
                       ((plusp comment) (incf i))
                       ((member ch '(#\Space #\Tab #\Newline #\Return)) (incf i))
                       (t (return-from %empty-enclosed-expression-p nil)))))
      (zerop comment))))

(defun avt-expression-end (string start)
  "The index of the `}' that closes the value-template expression opening
   at START in STRING, or NIL when none does (XTSE0350 for the caller).

   A `}' INSIDE A STRING LITERAL is part of the literal, not a terminator
   (§5.6 @avt-braces). Between the braces the XPath grammar is in charge, and
   `{concat('}', $x)}` is a legal template. Without the quote state the
   scan stopped at the first brace and handed the XPath lexer `concat('`,
   which failed with \"lexer failed at position 7\" — an error naming a
   position in a string the stylesheet author never wrote. Found by the
   Swift port's AVT parser, which had to answer the same question and got
   it right first.

   §5.6 @enclosed-expression-is-expr again: the enclosed expression is XPath's Expr?, and one that ENDS
   with a closing curly bracket needs no space before the delimiter —
   `{map{1:2}}' is the map, then the delimiter. So braces the expression
   opens are counted, and only a `}' at depth 0 ends it; a brace inside an
   XPath comment `(: … :)' (which nest) is, like one in a string literal,
   not counted. Until 2026-09-20 the first `}' ended the expression and
   `map{1:2' was a parse error (SaxonJ-HE 13.0 reads it; FOTY0013 when a
   TVT atomizes the map)."
  (let ((n (length string))
        (quote-char nil)
        (depth 0)
        (comment 0))
    (flet ((at (i c) (and (< i n) (char= (char string i) c))))
      (loop with i = start
            while (< i n)
            do (let ((ch (char string i)))
                 (cond
                   (quote-char
                    (when (char= ch quote-char) (setf quote-char nil))
                    (incf i))
                   ((and (char= ch #\() (at (1+ i) #\:)) (incf comment) (incf i 2))
                   ((and (plusp comment) (char= ch #\:) (at (1+ i) #\))) (decf comment) (incf i 2))
                   ((plusp comment) (incf i))
                   ((member ch '(#\' #\")) (setf quote-char ch) (incf i))
                   ((char= ch #\{) (incf depth) (incf i))
                   ((char= ch #\}) (if (zerop depth) (return i) (progn (decf depth) (incf i))))
                   (t (incf i))))
            finally (return nil)))))

(defun map-avt-segments (string literal-fn expr-fn)
  "Scan STRING as an attribute value template, calling LITERAL-FN on each
   run of literal text (`{{' and `}}' already undoubled) and EXPR-FN on
   the text of each enclosed expression, in order. THE ONE SCANNER of the
   AVT syntax: COMPILE-AVT (segments for run time) and AVT-AS-XPATH (one
   XPath expression) are its two consumers; where an expression ends is
   AVT-EXPRESSION-END's question. XSLT 3.0 §5.6.1 Attribute Value Templates:
   an empty enclosed expression — whitespace and comments only —
   contributes nothing (avt-2102/2103, cvt-033: `{}', `{ (:c:) }'), an
   unterminated one is XTSE0350, a lone `}' XTSE0370. Split out of
   COMPILE-AVT 2026-10-12."
  (let ((buf (make-string-output-stream))
        (i 0)
        (n (length string)))
    (labels ((flush-literal ()
               (let ((s (get-output-stream-string buf)))
                 (when (> (length s) 0)
                   (funcall literal-fn s))))
             (peek (offset)
               (and (< (+ i offset) n) (char string (+ i offset)))))
      (loop while (< i n) do
        (let ((c (char string i)))
          (cond
            ;; `{{` → literal `{`
            ((and (char= c #\{) (eql (peek 1) #\{))
             (write-char #\{ buf)
             (incf i 2))
            ;; `}}` → literal `}`
            ((and (char= c #\}) (eql (peek 1) #\}))
             (write-char #\} buf)
             (incf i 2))
            ;; `{` starts an expression
            ((char= c #\{)
             (flush-literal)
             (let ((end (avt-expression-end string (1+ i))))
               (unless end
                 (xslt-compile-error
                   "XTSE0350 — unterminated AVT expression in ~S" string))
               (unless (%empty-enclosed-expression-p string (1+ i) end)
                 (funcall expr-fn (subseq string (1+ i) end)))
               (setf i (1+ end))))  ; past the `}`
            ;; lone `}` is an error per spec
            ((char= c #\})
             (xslt-compile-error
               "XTSE0370 — unescaped `}` in AVT ~S — use `}}`" string))
            (t (write-char c buf)
               (incf i)))))
      (flush-literal))))

(defun compile-avt (string)
  "Parse STRING as an attribute value template. Returns a list of
   segments suitable for runtime concatenation. The scan is
   MAP-AVT-SEGMENTS'; where an expression ends is AVT-EXPRESSION-END's
   question."
  (let ((segments '()))
    (map-avt-segments string
                      (lambda (s) (push s segments))
                      (lambda (e) (push (list :expr (compile-xpath e)) segments)))
    (cons :avt (nreverse segments))))

(defun avt-as-xpath (string)
  "XPath text whose value is the effective value of the attribute value
   template STRING, as an xs:string — each literal run a string literal,
   each enclosed expression `atomized, converted to strings, and joined
   with a single space' (XSLT 3.0 §5.6.1 Attribute Value Templates' rule
   for one expression), the parts concatenated. The scan is
   MAP-AVT-SEGMENTS', so this and COMPILE-AVT cannot read one template
   two ways. For an attribute whose value must be one expression in a
   larger one (COMPILE-TEMPLATE-EXTENSION-CALL; 2026-10-12)."
  (let ((parts '()))
    (map-avt-segments
     string
     (lambda (s)
       (push (format nil "'~a'" (cl-ppcre:regex-replace-all "'" s "''")) parts))
     (lambda (e)
       (push (format nil "string-join(data((~a~%)) ! string(.), ' ')" e) parts)))
    (format nil "string-join((~{~a~^, ~}), '')" (nreverse parts))))

;;; ===================================================================
;;; Small helpers
;;; ===================================================================

(defun attr-value (elem namespace-uri local-name)
  "Find an attribute on ELEM by (namespace-uri, local-name).
   NAMESPACE-URI = nil (or \"\") means unqualified (`xsl:template
   match=\"...\"` has unqualified attributes) — and ONLY unqualified: a
   foreign or xsl:-namespaced attribute of the same local name is not the
   element's own. It matched any namespace until 2026-10-04, which
   inverted four use-when verdicts (use-when-0412/0413/0414/0416) and let
   `f:select` stand in for `select` when it came first. (No error code is
   named here on purpose: code-document's line scan would read one in
   this docstring as a code ATTR-VALUE raises.) An unqualified
   attribute's namespace is NIL on some navigator backends and \"\" on
   others; UNQUALIFIED-ATTRIBUTE-P accepts both."
  (let ((unqualified (zerop (length namespace-uri))))
    (loop for a in (nav:attributes elem)
          when (and (equal (nav:local-name a) local-name)
                    (if unqualified
                        (unqualified-attribute-p a)
                        (equal (nav:namespace-uri a) namespace-uri)))
            return (nav:string-value a))))

(defun required-attribute (elem local-name element-name)
  "The value of ELEM's LOCAL-NAME attribute (no namespace), or the
   static error XTSE0010 naming ELEMENT-NAME and the attribute — the ONE
   door for a required attribute. Until 2026-09-04 this two-line shape,
   `(or (attr-value elem nil A) (xslt-compile-error \"XTSE0010 — E
   requires `A`\"))', was written at twenty-seven sites in this file;
   the code-document projection grouped the functions by the codes
   their leading refusals raise and found them, and the spec-driven
   rule is to repair at the MEET. The message is the one every site
   printed, so a test that matched it still does.
   spec:xslt-30#err-XTSE0010 (implements) “if a required attribute is omitted”"
  (or (attr-value elem nil local-name)
      (xslt-compile-error "XTSE0010 — ~A requires `~A`" element-name local-name)))

(defun required-attribute-avt (elem local-name element-name)
  "REQUIRED-ATTRIBUTE for an attribute value template: the compiled AVT
   of ELEM's LOCAL-NAME attribute, or XTSE0010."
  (or (attr-avt elem nil local-name)
      (xslt-compile-error "XTSE0010 — ~A requires `~A`" element-name local-name)))

(defun lookup-default-namespace (elem)
  "Return the in-scope default-namespace URI at ELEM (the xmlns=\"...\"
   declaration), or NIL if none. Used by xsl:element when a computed
   name resolves to a bare NCName with no `namespace` attribute — XSLT
   2.0 §11.2 says the instruction inherits the default namespace in
   scope.

   The default namespace is a NAMESPACE DECLARATION, not a regular
   attribute, so an attribute scan never finds it. The first fix (2026-
   06-15) resolved it through STP's namespace model, on the ground that
   \"the compiler input is always cxml-stp\".

   ▶ That ground gave way on 2026-08-18, when TRANSFORM-STRING started
   parsing stylesheets through the scaffold reader: on a scaffold
   stylesheet the STP-typed branch never fired and computed-name
   elements silently fell back into NO namespace — gap 9 reopened, and
   the gate said so within the hour. Resolved through the navigator's
   IN-SCOPE-NAMESPACE-BINDINGS instead, which every backend answers
   (the accessor did not exist when the first fix was written; the RDF/
   XML reader's move off STP the same day is what confirmed it as the
   right door). The default namespace is the binding whose prefix is
   the empty string."
  (let ((uri (cdr (assoc "" (nav:in-scope-namespace-bindings elem) :test #'equal))))
    (and uri (plusp (length uri)) uri)))

(defun text-content (elem)
  (with-output-to-string (s)
    (dolist (child (nav:child-nodes elem))
      (when (member (nav:node-type child) '(:text))
        (write-string (nav:string-value child) s)))))

(defun parse-number (s)
  "Parse S as an xs:double-compatible number for xsl:template/@priority.
   Routes through xnum:parse-xnum — NaN on failure — rather than CL's
   reader, which would accept ratio syntax (`1/2`) and respect
   `*read-eval*`. See design_typed_reader_convergence.md for the full
   story; this site is one of two footguns flagged by that design."
  (when (stringp s)
    (let ((n (cl-xml-vocabularies/xnum:parse-xnum s)))
      (when (and n (numberp n) (not (cl-xml-vocabularies/xnum:nan-p n)))
        n))))

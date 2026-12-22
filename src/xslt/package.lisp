;;;; package.lisp — XSLT 2.0 engine.
;;;;
;;;; Navigator-polymorphic: patterns and template dispatch go through the
;;;; `nav:` protocol, so the same engine works over FXML, CXML, STP, and
;;;; the code-dom backends. Stylesheets are read from the scaffold; result
;;;; trees are built on the piece table (nav:make-piece-builder) — on
;;;; cxml-stp only when a caller loads the optional xslt-stp system and asks
;;;; for `:result-sink :tree'.

(defpackage #:cl-xml-vocabularies/xslt
  (:use #:cl)
  ;; the coded raise (src/vocab/error-kind.lisp, internal record of 2026-12-01)
  (:import-from #:cl-xml-vocabularies/error-kind #:coded-error)
  ;; No nickname onto cxml-stp — a package-local nickname is a READ-TIME
  ;; dependency, and /xslt has none on any XML library since 2026-08-19.
  ;; stp-sink.lisp (the optional xslt-stp system, retired by internal record of 2026-12-06)
  ;; wrote `stp:` through CXML-STP's own global nickname.
  (:local-nicknames
    ;; the standard function namespaces' homes, for the names this code
    ;; writes in them: NECESSARY by name here, a defpackage's only
    ;; designator (internal record of 2026-11-19)
    (#:fn-ns    #:|com.afluentlife.fn|)
    (#:map-ns   #:|com.afluentlife.map|)
    (#:array-ns #:|com.afluentlife.array|)
    (#:xm    #:cl-xml-vocabularies/xdm-map)
    (#:nav   #:cl-xml-vocabularies/dom)
    (#:xeval #:cl-xml-vocabularies/eval)
    (#:xparse #:cl-xml-vocabularies/parser)
    (#:tm    #:cl-xml-vocabularies/typed-math)
    (#:xt    #:cl-xml-vocabularies/types)
    (#:seq   #:cl-xml-vocabularies/sequences)
    (#:xsd   #:cl-xml-vocabularies/xsd)
    (#:ck    #:cl-xml-vocabularies/coercion-kernel)
    ;; the SBCL facade: the one place src/ names SBCL's internals (internal record of 2026-12-06)
    (#:host  #:cl-xml-vocabularies/host))
  ;; NOTE: shadowing-import-from typed-math attempted; tracked as
  ;; future migration when fn/eval shadowing-import is complete
  ;; (XSLT depends transitively on both). For now `tm:` prefix
  ;; available where typed semantics wanted.
  (:export
   ;; Top-level API — the spec-separated pair.
   ;;   TRANSFORM              returns (values result-doc compiled-ss); no serialisation.
   ;;   SERIALIZE-RESULT       applies xsl:output to a result-doc; returns string.
   ;; Convenience wrappers:
   ;;   TRANSFORM-TO-STRING    already-parsed nodes → serialised string.
   ;;   TRANSFORM-STRING       inputs as source text → serialised string.
   #:transform
   #:*dynamic-evaluation-enabled*
   ;; §3.5 packages
   #:*package-library*
   #:register-package
   #:find-package-in-library
   ;; a library package's file (internal record of 2026-12-08, decision of 2026-12-08)
   #:register-package-file
   #:package-file-refusal
   #:find-package-file-refusal
   #:package-file-refusal-path
   #:package-file-refusal-reason
   #:package-file-compile-error
   #:package-file-compile-error-condition
   #:package-file-compile-error-declared-name
   #:transform-to-string
   #:transform-string
   #:serialize-result
   #:effective-output-spec
   ;; Delivering secondary results (result-delivery.lisp)
   #:deliver-result-documents
   #:result-delivery-handler
   #:open-delivery
   #:deliver-result-document
   #:commit-delivery
   #:register-result-delivery-scheme
   #:parse-archive-part-uri
   #:absolutize-result-uri
   #:file-result-delivery
   #:zip-result-delivery
   #:serialize-piece-result
   ;; Result events (result-delivery.lisp; internal record of 2026-12-03): a result document's
   ;; completion, and a result tree as the structured events it is
   #:result-document-completed
   #:result-completed-href #:result-completed-output #:result-completed-method
   #:result-completed-events #:result-completed-octets #:result-completed-result
   #:walk-result-events
   #:piece-serialisable-p
   ;; Prepared-stylesheet path (for callers compiling once, running many).
   #:transform-prepared
   #:compile-stylesheet
   ;; The principal module's parse a caller makes before COMPILE-STYLESHEET
   ;; (internal record of 2026-11-19): XTSE0165 by analogy for text that does not parse.
   #:parse-stylesheet-file
   #:parse-stylesheet-text
   ;; Output-spec accessor (needed when callers hold a compiled
   ;; stylesheet and want to drive serialisation themselves).
   #:xslt-stylesheet-output-spec
   ;; Conditions
   #:xslt-error
   #:xslt-compilation-error
   #:xslt-not-implemented
   ;; Greedy static errors (2026-09-05): the policy, the set, its reader,
   ;; and the entry point that answers "which errors does the engine see?".
   #:*static-error-policy*
   #:xslt-static-errors
   #:xslt-static-errors-list
   #:greedy-static-errors
   ;; The compilation report's seam (internal record of 2026-12-11, decision of 2026-12-11): called
   ;; with the finished compile state; the writer is outside the compiler.
   #:*compilation-observer*
   ;; Other useful internals for tests.
   #:pattern-matches-p
   #:compile-pattern
   ;; Collects xsl:message content as documents; see its docstring.
   #:*xsl-message-sink*
   #:*xsl-warning-sink*
   ;; The error-code reader is shared with XQuery's try/catch: both
   ;; catch the same conditions raised by the same evaluator, so the
   ;; four extraction channels live here once rather than being
   ;; relearned (and drifted from) per surface language.
   #:error-code-qname
   ;; …and its code as a QT3 `code' writes it, which the QT3 driver and
   ;; tools/pul-wire.lisp both read (internal record of 2026-11-25)
   #:error-code-name
   #:xslt-stylesheet))

(in-package #:cl-xml-vocabularies/xslt)

(defparameter +xsl-namespace+ "http://www.w3.org/1999/XSL/Transform")

;;; Specials read by more than one file of this system.
;;;
;;; A DEFVAR must precede its first READER in load order. SBCL compiles
;;; a free reference to a not-yet-proclaimed special as an "undefined
;;; variable" WARNING — harmless at runtime only because a free
;;; reference is assumed special; a LET of the same name compiled ahead
;;; of the proclamation would be LEXICAL, silently — and the gate's
;;; cold-compile guard (tools/cold-compile-guard.lisp) fails on any such
;;; warning. Each variable below was defined beside its writer and read
;;; by an earlier file; this file loads first, so this is where they are
;;; proclaimed (2026-08-22).

(defvar *compile-element* nil
  "The stylesheet element whose expressions are being compiled.

   The static context an XPath expression resolves against is the
   element it was WRITTEN ON — its in-scope namespaces, which STP
   reconstructs by walking ancestors. Held dynamically for the same
   reason *COMPILE-EFFECTIVE-VERSION* is: every compile-xpath call
   site would otherwise have to thread it, and there are 31 of them.

   Proclaimed here rather than in compiler.lisp because COMPILE-NODE-TEST
   (patterns.lisp, loaded first) reads it too.")

(defvar *xslt-global-vars* nil
  "The stylesheet's global xsl:variable / xsl:param bindings (the alist
   evaluate-globals returns), bound around the transform body. An
   xsl:function body runs in a fresh context with no caller ctx to
   inherit from (§10.3 — a function has no context item), so it cannot
   pick up globals the way a template does. Per XSLT, global variables
   ARE in scope inside stylesheet functions; this dynamic var carries
   them in. Mirrors the *decimal-formats-registry* pattern (bound around
   the transform rather than growing the xpath-runtime struct).

   Proclaimed here rather than in instructions.lisp because
   KEY-PATTERN-ENVIRONMENT (patterns.lisp, loaded first) reads it too.")

(defvar *dynamic-evaluation-enabled* nil
  "Whether xsl:evaluate may run. DEFAULT NIL — dynamic evaluation is
   an injection surface (a stylesheet that interpolates untrusted
   data into @xpath hands the attacker an XPath interpreter, and
   through it doc()/document()/unparsed-text()), so the capability is
   granted at the trust boundary rather than assumed: bind this, or
   pass :enable-dynamic-evaluation to TRANSFORM. Disabled use raises
   XTDE3175, the code §10.4 defines for exactly this configuration —
   but ONLY where the instruction has no xsl:fallback child, which is
   the route the REC recommends for portable stylesheets.

   BEING A RUN-TIME BINDING IS WHAT PUTS THIS ENGINE IN §10.4.4's @run-time-binding
   SECOND REGIME. The REC distinguishes a processor that is
   `statically disabled' — it can settle availability during static
   analysis — from one that is `dynamically disabled', and says `it is
   implementation-defined whether the mechanism is static or dynamic'.
   TRANSFORM takes :enable-dynamic-evaluation per call and
   TRANSFORM-PREPARED can run one already-compiled stylesheet under
   either setting, so static analysis genuinely cannot know: this
   engine is dynamically disabled, and the six rules of that list are
   the ones it must satisfy. See tools/dynamic-evaluation-guard.lisp
   and src/xslt/dynamic-evaluation-30.xml.

   WHAT system-property ANSWERS, corrected 2026-08-29. This docstring
   used to say the property `still answers yes' because the processor
   SUPPORTS the instruction. That is right in a static expression and
   wrong everywhere else: §10.4.4 @requires-no-at-runtime requires `no' from a run-time call
   while the feature is disabled, and the engine answered `yes' to
   both for a year. The capability claim survives as the table entry
   in +XSL-SYSTEM-PROPERTIES+; what a given call gets is
   FN::DYNAMIC-EVALUATION-AVAILABLE-P's answer.

   Proclaimed here rather than in xslt.lisp (where TRANSFORM binds it)
   because EXEC-EVALUATE (instructions.lisp, loaded first) reads it.")

(defun dynamic-evaluation-enabled-p ()
  "Whether xsl:evaluate is enabled where this is called: the value of
   *DYNAMIC-EVALUATION-ENABLED* in force. The function library, which loads
   before this layer, reads it through FN::*DYNAMIC-EVALUATION-READER*, filled
   below (internal record of 2026-12-04, decision of 2026-12-04; until then it looked the variable up by
   name)."
  *dynamic-evaluation-enabled*)

(setf cl-xml-vocabularies/fn::*dynamic-evaluation-reader* 'dynamic-evaluation-enabled-p)

;; the transform-untrusted profile binds it NIL (internal record of 2026-12-17)
(pushnew '*dynamic-evaluation-enabled* cl-xml-vocabularies/fn::*profile-closed-cells*)

(defvar *configured-schemas* nil
  "Schema vocabularies (XSD:WALK-XSD-PATHNAME's) the processor holds
   beside the stylesheet's own imports — those its host validated the
   input with. XSLT 3.0 §3.14: \"An implementation may define mechanisms
   that allow additional schema components to be added to the in-scope
   schema components for the stylesheet.\" Read by every validation of a
   DOCUMENT NODE (VALIDATE-DOCUMENT-NODE-OR-FAIL's default: xsl:copy-of,
   xsl:document, xsl:result-document, and the input reads of
   %VALIDATED-SOURCE-DOCUMENT); static type references still see the
   imports alone. Until 2026-10-06 only the input reads did, so a
   stylesheet copying documents with validation=\"strict\" against a
   schema the processor held, not one it imported, failed every copy
   with XTTE1512 (XSLT30TS catalog-005b: 6179 stylesheets checked
   against the configured schema for XSLT 3.0). The XSLT30 driver binds
   it to the environment's input schemas (streamable-021/042/043: a
   validation=\"strict\" read whose schema the catalogue supplies and the
   stylesheet does not import).

   They are also where an xsl:import-schema that names a namespace and
   locates no document finds its schema (HELD-VOCABULARY, compiler.lisp),
   before the image registry: the stylesheet imports what the processor
   was configured with. Until 2026-10-11 that worked only because the
   driver had left the same schemas in the image registry (XSLT30TS
   catalog-001, -005, import-schema-202). Here, not in instructions.lisp,
   since that day: the compiler reads it.")

;;; Conditions
(define-condition xslt-error (simple-error) ())
(define-condition xslt-compilation-error (xslt-error) ())
(define-condition xslt-not-implemented (xslt-compilation-error) ()
  (:documentation "Signaled when a stylesheet exercises an XSLT
    feature we haven't implemented yet. Test runners use this to
    classify as SKIP rather than FAIL."))

(defun xslt-error (fmt &rest args)
  (error 'xslt-error :format-control fmt :format-arguments args))

(defun xslt-compile-error (fmt &rest args)
  (error 'xslt-compilation-error :format-control fmt :format-arguments args))

(defun xslt-not-implemented (fmt &rest args)
  (error 'xslt-not-implemented :format-control fmt :format-arguments args))

(defvar *static-error-policy* :first
  "How static errors are reported. :FIRST — the first one detected
   unwinds compilation, as XSLT 3.0 §2.9 permits: \"an implementation
   is not required to signal any errors other than the first one that
   it detects\". :ALL — every static error is COLLECTED: at each
   boundary WITH-STATIC-ERROR-BOUNDARY establishes, a recorded error
   stops unwinding and a placeholder stands in for the construct, so
   the rest of the module is still checked; COMPILE-STYLESHEET then
   signals XSLT-STATIC-ERRORS carrying the whole set, since \"if any
   errors have been signaled, it must not finish as if the
   transformation were successful\". A diagnostic: the set says which
   errors the engine DETECTS, in detection order, so a disagreement
   with another processor over which error to report first can be
   told apart from a missing check (GREEDY-STATIC-ERRORS, xslt.lisp).
   Set by the user, never by the engine.")

(defvar *collected-static-errors* nil
  "Under *STATIC-ERROR-POLICY* :ALL, the errors recorded so far —
   (condition code uri line column), newest first — bound to '() by
   COMPILE-STYLESHEET for each compilation.")

(define-condition xslt-static-errors (xslt-compilation-error)
  ((errors :initarg :errors :reader xslt-static-errors-list))
  (:documentation "The whole set of static errors a compilation under
   *STATIC-ERROR-POLICY* :ALL collected, in detection order — each
   (condition code uri line column). Signalled by COMPILE-STYLESHEET
   once the walk is over; its FIRST entry is what :FIRST would have
   signalled alone.")
  (:report (lambda (c s)
             (let ((errors (xslt-static-errors-list c)))
               (format s "~D static error~:P collected:~{~%  ~A~}"
                       (length errors)
                       (mapcar (lambda (e) (format nil "~A (line ~A): ~A" (second e) (fourth e) (first e)))
                               errors))))))

(defmacro with-static-error-boundary ((elem placeholder) &body body)
  "A recovery boundary for *STATIC-ERROR-POLICY* :ALL. Under :FIRST
   this is BODY. Under :ALL an error signalled inside BODY — any error
   but XSLT-NOT-IMPLEMENTED, which the drivers classify as a skip — is
   RECORDED with ELEM's source location (RECORD-STATIC-ERROR) and BODY's
   value becomes PLACEHOLDER, so compilation goes on past the broken
   construct without compiling any more of it: a no-op instruction at
   the instruction boundary (COMPILE-BODY-ELEMENT), nothing at the
   declaration boundary (WALK-STYLESHEET-MODULE) and the validator's
   per-element check. The door every static error goes through,
   XSLT-COMPILE-ERROR, stays a plain function: the policy lives in the
   boundary, which is where the shape of the recovery is."
  (let ((c (gensym "CONDITION")))
    `(restart-case
         (handler-bind ((error (lambda (,c)
                                 (when (and (eq *static-error-policy* :all)
                                            (not (typep ,c 'xslt-not-implemented)))
                                   (record-static-error ,c ,elem)
                                   (invoke-restart 'skip-construct)))))
           ,@body)
       (skip-construct () ,placeholder))))

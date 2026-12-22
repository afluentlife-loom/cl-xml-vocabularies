;;;; xforms/src/form-model.lisp — an in-process Lisp FormModel over xml-text
;;;; instances (XF1, 2026-10-17): the design note's section 2.1 contract —
;;;; read, write, perform, validate, the change feed — run by the XForms 1.1
;;;; processing model, by its text (docs/backlog/xforms-compiler.xhtml).
;;;;
;;;; WHAT IT IS BUILT FROM. The compiled-form IR (compile-form) and the source
;;;; form. From the IR: the models, instances, binds with their model item
;;;; property expressions and the paths each READS, the static dependency
;;;; graph's EDGES and cycle WARNINGS (xforms/xsl/depend.xsl, graph.xsl), the
;;;; UI and the actions as data (actions.xsl). From the source form: only the
;;;; initial instance CONTENT, which the IR does not carry (the XE4 report's
;;;; open call), through ONE door, INITIAL-INSTANCE-DOCUMENT — an in-process
;;;; processor's input, not an emitter's reading of the IR contract, so the
;;;; call stays open; and the form's namespace prefixes (FORM-NAMESPACES),
;;;; which the IR leaves in the form.
;;;;
;;;; THE GRAPH IS THE COMPILER'S. Recalculation (XForms 1.1 §4.3.2, Appendix C)
;;;; never re-derives dependencies: PERTINENT-COMPUTES seeds the pertinent
;;;; subgraph from the compiled READ paths a changed node matches, closes it
;;;; over the compiled EDGES, and orders the calculates by them. Where that
;;;; bind-level order has a cycle, the calculates left over are ordered over
;;;; (calculate, node) vertices (ORDER-CALCULATE-VERTICES), and a cycle left
;;;; there, through a bind the compiler warned of, is the run-time
;;;; xforms-compute-exception Appendix C.3 requires (internal record of 2026-12-15).
;;;;
;;;; WHAT A CHANGE CHANGES (internal record of 2026-12-15; the reading switch
;;;; :XFORMS-CHANGE-MARKING). By default a change inside an element is a
;;;; change to the element, whose string value is made from its descendants:
;;;; the changed nodes' element ancestors seed every compute that ATOMIZES one
;;;; of them (its value reads, depend.xsl), and the compiled edges via
;;;; "ancestor" are followed. Under :LITERAL, XForms 1.1 as written: only the
;;;; written node changes, and incremental recalculation may differ from full.
;;;;
;;;; WHAT IT IS NOT (decisions of 2026-11-06 and 2026-11-14 stay open; Q6): no code-dom, no remote
;;;; model, no shared undo. A bind whose lens is not xml-text is REFUSED by
;;;; LENS-REFUSED at the one door, CHECK-BIND-LENS.
;;;;
;;;; The events, the actions and the deferred update are form-events.lisp.
;;;;
;;;; ENGINE INTERNALS REACHED HERE (`pkg::name'):
;;;;   dom::pb-* through nav: exports only; none internal.

(in-package #:cl-xml-vocabularies-xforms)

(defparameter +xforms-namespace-uri+ "http://www.w3.org/2002/xforms")
(defparameter +xsd-namespace-uri+ "http://www.w3.org/2001/XMLSchema")

;;; ── Conditions ───────────────────────────────────────────────────────

(define-condition form-model-condition (error) ()
  (:documentation "Every condition the FormModel signals."))

(define-condition xforms-fatal (form-model-condition)
  ((event :initarg :event :reader xforms-fatal-event)
   (target :initarg :target :initform nil :reader xforms-fatal-target)
   (message :initarg :message :initform "" :reader xforms-fatal-message)
   (form-model :initarg :form-model :initform nil :accessor xforms-fatal-form-model))
  (:report (lambda (c s)
             (format s "[~a] ~a" (xforms-fatal-event c) (xforms-fatal-message c))))
  (:documentation
   "An XForms exception event's default action, XForms 1.1 §4.5: \"Some of
    these are \"fatal\" errors, which halt processing, and bear the suffix
    \"exception\"\". Signalled AFTER the event was dispatched (its handlers
    ran); FORM-MODEL is the halted model."))

(define-condition form-model-halted (form-model-condition)
  ((event :initarg :event :reader form-model-halted-event))
  (:report (lambda (c s)
             (format s "the form halted on ~a: no operation is performed" (form-model-halted-event c))))
  (:documentation
   "An operation (a set-value, an activation, a dispatch, a set-index, a
    perform) asked of a model that a fatal error halted, XForms 1.1 §4.5's
    \"Fatal error (halts processing)\": refused before anything runs, so
    nothing is dispatched or published (decision of 2026-11-15). EVENT is the
    exception the model halted on. A probe still reads it."))

(define-condition lens-refused (form-model-condition)
  ((bind :initarg :bind :reader lens-refused-bind)
   (lens :initarg :lens :reader lens-refused-lens))
  (:report (lambda (c s)
             (format s "bind ~a: the ~a lens is not this FormModel's (xml-text only; ~
                        the other lenses are the remote model's, Q6)"
                     (lens-refused-bind c) (lens-refused-lens c))))
  (:documentation
   "The design note's section 5.3 lens seam, refused: this FormModel reads and
    writes a bound node as XML text and nothing else; the design note's error
    transport names it lensRefused (section 2.2)."))

(define-condition form-model-unsupported (form-model-condition)
  ((what :initarg :what :reader form-model-unsupported-what)
   (detail :initarg :detail :initform "" :reader form-model-unsupported-detail))
  (:report (lambda (c s)
             (format s "not supported: ~a~@[ — ~a~]" (form-model-unsupported-what c)
                     (form-model-unsupported-detail c))))
  (:documentation
   "Something the form needs that this FormModel does not do — an expression
    the engine's XPath 1.0 compatibility mode cannot read (XPST0003, XPST0017),
    a submission. Not an XForms event: the form is not wrong, the processor
    is short."))

;;; ── The expression-language profile (internal record of 2026-10-27, 2026-10-27) ──
;;; How a form model evaluates its expressions is a NAMED PROFILE, chosen
;;; per form model when it is made (MAKE-FORM-MODEL :EXPRESSION-PROFILE) and
;;; never at a call site. What a profile does is PROFILE-IR's (the IR
;;; wrapper) and FM-STRING's (how a number is written); which one a form
;;; model gets when none is named is +DEFAULT-EXPRESSION-PROFILE+, the one
;;; place the decision is written.
(defparameter +expression-profiles+ '(:xpath-3.1 :xpath-1.0-compat :xpath-4.0)
  "The expression-language profiles a form model can be made with:
   :XPATH-3.1 — XPath 3.1, XPath 1.0 compatibility mode false; the IR as
   parse-xpath reads it. The device engines' language (the Swift port on
   Android, plan-0011; the Rust port next), which have no compatibility mode
   and will not get one (David, 2026-10-27).
   :XPATH-1.0-COMPAT — XPath 3.1 syntax with XPath 1.0 compatibility mode
   true: what XForms 1.1 specifies (XForms 1.1 §7: `XPath expressions in
   XForms are based on [XPath 1.0]'), so the W3C XForms 1.1 suite is
   measured under it (xforms/tools/xforms11-runner.lisp selects it). What the
   mode changes is PROFILE-IR's docstring.
   :XPATH-4.0 — XPath 4.0, compatibility mode false: every expression read
   and evaluated under the generation EVALUATE-XPATH's :LANGUAGE-VERSION :4.0
   selects (PROFILE-LANGUAGE-VERSION), the IR as read. The Rust port's
   HostOptions::language_version Xpath40 (decision of 2026-11-16, internal record of 2026-11-17; its
   internal record of 2026-11-16), so the trace replay witnesses a form read under 4.0. Asked
   for by the host, never the default.")

(defparameter +default-expression-profile+ :xpath-3.1
  "The profile a form model gets when MAKE-FORM-MODEL names none — THE place
   the decision is written. David, 2026-10-27 (internal record of 2026-10-27): `Move the
   FormModel to 3.1.' plan-0011 found the server's FormModel (then always
   :XPATH-1.0-COMPAT) and the device engine (XPath 3.1) disagreeing on 4 of 6
   arithmetic probes, `1 + 2' xs:double against xs:integer. To change the
   decision back, change this value; nothing else names a default.")

(defun profile-ir (profile ir)
  "IR, an expression as parse-xpath read it, made ready to evaluate under
   PROFILE, one of +EXPRESSION-PROFILES+ (anything else is an error: a
   profile is named, never guessed).
   :XPATH-3.1 — IR itself.
   :XPATH-1.0-COMPAT — (:XPATH-1.0-COMPAT IR), the engine's door to XPath 1.0
   compatibility mode (its evaluation binds EVAL:*XPATH-1.0-COMPAT*; XF Q2,
   2026-10-15, the IR profile expressions=`xpath-1.0-compat'). What the mode
   changes: XPath 3.1 §3.1.5.2, the function conversion rules — an argument
   whose expected type is a single item takes V[1], one expecting xs:string
   takes fn:string(V), one expecting xs:double fn:number(V); §3.5, arithmetic
   — each operand to xs:double, a non-number NaN where 3.1 raises XPTY0004
   (`1 + 2' xs:double 3, not xs:integer 3); §3.7.2, general comparisons — a
   boolean operand makes the comparison boolean, a number numeric. Appendix
   H.3.1 lists where even that mode still differs from XPath 1.0. XForms 1.1
   §7 is why the profile exists: `XPath expressions in XForms are based on
   [XPath 1.0]'.
   :XPATH-4.0 — IR itself: what 4.0 changes is the generation it is read and
   evaluated under (PROFILE-LANGUAGE-VERSION), not the IR."
  (ecase profile
    ((:xpath-3.1 :xpath-4.0) ir)
    (:xpath-1.0-compat (list :xpath-1.0-compat ir))))

(defun profile-language-version (profile)
  "The language generation PROFILE's expressions are read and evaluated
   under — the value COMPILED-EXPRESSION and FM-EVAL bind CK:*LANGUAGE-VERSION*
   to, as EVALUATE-XPATH's :LANGUAGE-VERSION does: :4.0 for :XPATH-4.0, :3.1
   for :XPATH-3.1 and :XPATH-1.0-COMPAT (XPath 3.1's syntax, the mode the
   other's). Named by the profile, never inherited from the host's binding: a
   3.1 form reads 3.1 whatever surrounds it. A profile not named is an error."
  (ecase profile
    ((:xpath-3.1 :xpath-1.0-compat) :3.1)
    (:xpath-4.0 :4.0)))

;;; ── The failure policy (internal record of 2026-10-28, 2026-10-28) ──
;;; What a bind's computed expression gives when its evaluation FAILS — a
;;; dynamic error, never a static one (FAILED-EVALUATION-P) — is a NAMED
;;; POLICY, and which policy a form model has is its expression profile's
;;; (+PROFILE-FAILURE-POLICIES+), never a call site's. COMPUTED-VALUE is the
;;; one place a policy is applied.
(defparameter +profile-failure-policies+
  '((:xpath-3.1 . :xforms-2.0-stand-in)
    (:xpath-1.0-compat . :xforms-1.1-exception)
    ;; the port's one policy, whichever generation its host asks for (internal record of 2026-11-17)
    (:xpath-4.0 . :xforms-2.0-stand-in))
  "Each expression profile's failure policy — THE place the decision is
   written (David, 2026-10-28: `the :xpath-1.0-compat profile keeps NaN, and
   the :xpath-3.1 FormModel adopts XForms 2.0's rule'). To change the
   decision, change this table; nothing else names a policy for a profile.
   :XFORMS-2.0-STAND-IN — the property takes XForms 2.0's stand-in
   (+XFORMS-2.0-STAND-INS+), COMPUTED-EXPRESSION-FAILED is signalled, and
   the recalculation goes on.
   :XFORMS-1.1-EXCEPTION — xforms-compute-exception, which halts (XForms 1.1
   §7.5, §4.5): XPath 1.0 has no failing arithmetic (an empty field is NaN),
   so under the compatibility profile the exception is the rare case it was.")

(defparameter +xforms-2.0-stand-ins+
  '(("calculate" . "") ("initial" . "")
    ;; the boolean properties: the opposite of each one's default
    ("relevant" . nil) ("readonly" . t) ("required" . t) ("constraint" . nil))
  "Aspect → the value it takes when its evaluation fails, under
   :XFORMS-2.0-STAND-IN; an aspect with no entry fails as XForms 1.1 has
   it, xforms-compute-exception (FAILURE-STAND-IN). XForms 2.0 (specs/xforms-20.xml#Expressions): `If
   the evaluation of an expression fails, for whatever reason, including
   type errors: for a calculate and initial expression, the result is the
   empty sequence; for other bind computed expressions (which are all
   boolean valued), the result is the opposite of the default for that
   property'. Each property section says its own: calculate
   (#model-prop-calculate) and initial (#model-prop-initial) `If the
   evaluation fails, the value content is set to the empty string';
   relevant (#model-prop-relevant) `the property is set to false'; readonly
   (#model-prop-readOnly) and required (#model-prop-required) `the property
   is set to true'; constraint (#model-prop-constraint) `If the expression
   fails to evaluate or evaluates to false, the associated data node is not
   valid'. type is a datatype name, not an expression (#model-prop-type).
   Extracted with tools/spec-queries.lisp (internal record of 2026-10-28 H4). The compiler
   emits no initial aspect yet (compiled-form.rnc); its entry waits for it.")

(defun profile-failure-policy (profile)
  "PROFILE's failure policy (+PROFILE-FAILURE-POLICIES+); a profile with
   none is an error, never a guess."
  (or (cdr (assoc profile +profile-failure-policies+))
      (error "no failure policy for the expression profile ~s" profile)))

(defun failure-stand-in (policy aspect)
  "(values STAND-IN T) when ASPECT, its evaluation failed, takes STAND-IN
   under POLICY; (values NIL NIL) when the failure is the exception — always
   under :XFORMS-1.1-EXCEPTION, and under :XFORMS-2.0-STAND-IN for an aspect
   +XFORMS-2.0-STAND-INS+ does not name. A policy not named is an error."
  (ecase policy
    (:xforms-1.1-exception (values nil nil))
    (:xforms-2.0-stand-in
     (let ((entry (assoc aspect +xforms-2.0-stand-ins+ :test #'string=)))
       (values (cdr entry) (and entry t))))))

(define-condition computed-expression-failed (warning)
  ((form-model :initarg :form-model :reader computed-expression-failed-form-model)
   (bind :initarg :bind :reader computed-expression-failed-bind)
   (aspect :initarg :aspect :reader computed-expression-failed-aspect)
   (expression :initarg :expression :reader computed-expression-failed-expression)
   (code :initarg :code :initform nil :reader computed-expression-failed-code)
   (message :initarg :message :initform "" :reader computed-expression-failed-message)
   (node :initarg :node :initform nil :reader computed-expression-failed-node)
   (stand-in :initarg :stand-in :reader computed-expression-failed-stand-in))
  (:report (lambda (c s)
             (format s "bind ~a, ~a=\"~a\": the evaluation failed~@[ (~a)~] — ~s stands in (XForms 2.0)"
                     (computed-expression-failed-bind c) (computed-expression-failed-aspect c)
                     (computed-expression-failed-expression c) (computed-expression-failed-code c)
                     (computed-expression-failed-stand-in c))))
  (:documentation
   "A bind's computed expression whose evaluation failed, under the
    :XFORMS-2.0-STAND-IN policy: not an XForms event (XForms 2.0 dispatches
    none for a bind's computed expression, specs/xforms-20.xml#Expressions)
    and not fatal. SIGNALled, so it is silent when nothing handles it; the
    recalculation goes on with STAND-IN. A handler may take a restart:
    USE-VALUE, another value to stand in; HALT-WITH-COMPUTE-EXCEPTION, the
    XForms 1.1 behaviour (xforms-compute-exception, which halts). CODE is
    the engine's error code (:FORG0001), NIL for an XForms function's error;
    MESSAGE its first line; NODE the node the bind applied it to."))

;;; ── State ────────────────────────────────────────────────────────────

(defstruct (form-model (:constructor %make-form-model))
  "One running form: the IR, the source, its models, the event machinery's
   state (form-events.lisp) and the change feed. EXPRESSION-PROFILE is how
   its expressions are evaluated, one of +EXPRESSION-PROFILES+, fixed when it
   is made (MAKE-FORM-MODEL). TIMEZONE is the host's local time zone in
   minutes east of UTC and RANDOM-STATE random()'s generator, seeded by the
   host (decisions of 2026-11-14, 2026-11-14): the form's, not the image's. HALTED-ON is the
   XForms exception event a fatal error halted it on, or NIL (decision of 2026-11-15):
   a halted model refuses every operation (RUN-OPERATION). HELD is the feed's
   batches closed inside an open edit set, not yet published (HOLD-BATCH,
   internal record of 2026-12-06). CHANGE-MARKING is the reading switch :XFORMS-CHANGE-MARKING's
   value when it was made: :ANCESTORS (a change inside an element is a change
   to it) or :LITERAL (XForms 1.1's: only the written node changes)."
  source ir models namespaces
  (expression-profile +default-expression-profile+ :read-only t)
  (change-marking :ancestors :read-only t)
  (timezone 0 :read-only t) (random-state nil)
  (revision 0) (halted-on nil)
  (edges '()) (cycle-binds '())
  (compiled (make-hash-table :test 'equal))
  (messages '()) (trace '())
  (outermost nil) (delayed '())
  (listeners nil)
  (repeat-indexes (make-hash-table :test 'equal))
  (selected-cases (make-hash-table :test 'equal))
  (control-states (make-hash-table :test 'equal))
  (ui-ready nil)
  (batch nil) (batches '()) (subscribers '())
  (state-baseline '()) (failed-links '()) (raising nil)
  (base nil) (focused nil)
  (publishing nil) (unpublished '()) (held '())
  (unsupported '())
  ;; the scene target's stable item ids (form-scene.lisp, internal record of 2026-11-14): an
  ;; instance node → its id, minted once in ui-objects document order from
  ;; one counter per form, never reused
  (item-ids (make-hash-table :test 'eq)) (next-item-id 0))

(defun form-model-halted-p (fm)
  "The host's reader of FM's halted state (decision of 2026-11-15): the XForms
   exception event a fatal error halted FM on, or NIL while it runs. A
   halted model still answers its probes and its scene frames; every
   operation is refused, FORM-MODEL-HALTED (decision of 2026-11-15). Read only: the
   slot is RUN-OPERATION's to set."
  (form-model-halted-on fm))

(defstruct fm-model
  "One model: its instances, its binds, the deferred update flags (XForms 1.1
   §10's \"set of deferred update Boolean flags\"), and the processing model's
   tables — which bind applies which property to which node, the property
   values, validity — and the change list L of XForms 1.1 §4.3.2."
  key id ir source instances binds
  (flags '())
  (bind-nodes (make-hash-table :test 'equal))
  (assigned (make-hash-table :test 'eq))
  (local (make-hash-table :test 'eq))
  (valid (make-hash-table :test 'eq))
  (unknown-types (make-hash-table :test 'eq))
  (changed '()) (changed-indexes '()) (full-recalc t)
  (initial '())
  ;; the model's XML Schemas, partially validated (afl-fp P5, 2026-10-21):
  ;; SCHEMA, its vocabularies once read (:UNREAD before, NIL when it has
  ;; none); JUDGEMENTS, instance document → its XSD:PARTIAL-VALIDATE
  ;; judgement; SCHEMA-EDITS, the value edits since, for XSD:REJUDGE;
  ;; SCHEMA-STALE, an insertion or deletion since, judged afresh; VALIDITY,
  ;; node → :VALID, :PENDING or :INVALID at the last revalidation
  (schema :unread) (judgements '()) (schema-edits '()) (schema-stale nil)
  (validity (make-hash-table :test 'eq)))

(defstruct fm-instance
  "An instance: its IR key and id, and its data as a mutable document;
   HOST-DOCUMENT-P when that is one the host gave (MAKE-FORM-MODEL's
   INSTANCE-DOCUMENTS), which is edited and never replaced."
  key id ir document model host-document-p)

(defstruct fm-bind
  "A bind of the IR: its key, nodeset, the enclosing bind's key, its type
   (an EQName), its model item properties and nested binds."
  key id nodeset type ir mips children)

(defstruct fm-mip
  "A computed model item property: its aspect, expression, the compiled
   paths it reads (self reads excluded, Appendix C.1), and whether it reads
   something unresolved (depends on everything) or a repeat index.
   VALUE-READS are those of READS it atomizes (depend.xsl's value reads): a
   change inside one of their nodes is a change to it (CHANGED-ANCESTORS)."
  bind aspect expr reads dynamic indexes value-reads)

;;; ── Small DOM helpers ────────────────────────────────────────────────

(defun element-children (node)
  (remove-if-not (lambda (n) (eq (nav:node-type n) :element)) (nav:child-nodes node)))

(defun named-children (node local)
  (remove-if-not (lambda (e) (string= (nav:local-name e) local)) (element-children node)))

(defun attr (element name &optional (ns ""))
  (let ((a (find-if (lambda (a) (and (string= (nav:local-name a) name)
                                     (string= (or (nav:namespace-uri a) "") ns)))
                    (nav:attributes element))))
    (and a (nav:string-value a))))

(defun ir-descendants (node)
  (loop for e in (element-children node) append (cons e (ir-descendants e))))

(defun node-document-root (node)
  (loop for n = node then p for p = (nav:parent-node n) while p finally (return n)))

(defun subtree-elements (root)
  (let ((top (if (eq (nav:node-type root) :document) (nav:document-element root) root)))
    (and top (cons top (ir-descendants top)))))

(defun node-ancestors (node)
  "NODE's ancestor ELEMENTS, nearest first (the document node excluded)."
  (loop for p = (nav:parent-node node) then (nav:parent-node p)
        while (and p (eq (nav:node-type p) :element))
        collect p))

(defun xforms-element-p (e local)
  (and (eq (nav:node-type e) :element) (string= (nav:local-name e) local)
       (equal (nav:namespace-uri e) +xforms-namespace-uri+)))

;;; ── Construction ─────────────────────────────────────────────────────

(defun form-namespaces (doc)
  "Every prefix FORM declares, outermost first wins — the bindings every
   expression is evaluated with. The IR keeps an expression's text and not
   its prefixes (compiled-form.rnc: \"the form's prefixes stay in the
   form\"), so the source form is asked; the XForms 1.1 test suite declares
   them on the html element, a model or an instance."
  (let ((acc '()))
    (dolist (e (subtree-elements doc))
      (dolist (b (nav:in-scope-namespace-bindings e))
        (unless (or (null (car b)) (string= (car b) "") (assoc (car b) acc :test #'string=))
          (push b acc))))
    (nreverse acc)))

(defun source-models (source)
  (remove-if-not (lambda (e) (xforms-element-p e "model")) (subtree-elements source)))

(defun copy-into-document (element)
  "ELEMENT as the document element of a fresh, mutable document: XForms 1.1
   §3.3.2's \"detached copy of the inline content (including namespaces
   inherited from the enveloping ancestors)\"."
  (let ((b (nav:make-piece-builder)))
    (nav:pb-append-copy b element)
    (nav:piece-builder-root b)))

(defun read-xml-file (path)
  (let ((text (with-open-file (s path :external-format :latin-1)
                (let ((str (make-string (file-length s))))
                  (subseq str 0 (read-sequence str s))))))
    (unless (search "ISO-8859-1" text :end2 (min 200 (length text)) :test #'char-equal)
      (setf text (with-open-file (s path :external-format :utf-8)
                   (let ((str (make-string (file-length s))))
                     (subseq str 0 (read-sequence str s))))))
    (nav:parse-xml (coerce text '(simple-array character (*))))))

(defun initial-instance-document (source-instance base)
  "The ONE door for an instance's initial data (XForms 1.1 §3.3.2): the
   document src names, else the inline child, else resource's; BASE is the
   form's location. Read from the SOURCE form because the compiled-form IR
   carries no instance content (the XE4 report's open call): should the IR
   gain it, this function alone changes. Returns (values DOCUMENT LINK),
   LINK the URI whose traversal failed when there is no document."
  (let ((src (attr source-instance "src"))
        (child (first (element-children source-instance)))
        (resource (attr source-instance "resource")))
    (flet ((linked (uri)
             (let ((path (and base (not (search "://" uri)) (merge-pathnames uri base))))
               (or (and path (probe-file path)
                        (ignore-errors (copy-into-document (nav:document-element (read-xml-file path)))))
                   (values nil uri)))))
      (cond (src (linked src))
            (child (copy-into-document child))
            (resource (linked resource))
            (t (values nil nil))))))

(defun check-bind-lens (bind-ir)
  "THE door for a bind's ValueLens (the design note's section 5.3): this
   FormModel reads and writes through xml-text only; any other lens the IR
   names (lens.xsl, from the author's xfc:lens) is refused with LENS-REFUSED,
   the remote model's to serve (Q6)."
  (let ((lens (or (attr bind-ir "lens") "xml-text")))
    (unless (string= lens "xml-text")
      (error 'lens-refused :bind (attr bind-ir "key") :lens lens))))

(defun parse-path (p)
  "A compiled path INSTANCE-KEY#/STEP/… (compiled-form.rnc) as (values
   INSTANCE-KEY STEPS); a step's braced URI may hold slashes."
  (let* ((hash (position #\# p))
         (key (subseq p 0 hash))
         (steps '()) (depth 0) (start (+ hash 2)))
    (loop for i from start below (length p)
          for c = (char p i)
          do (case c
               (#\{ (incf depth))
               (#\} (decf depth))
               (#\/ (when (zerop depth) (push (subseq p start i) steps) (setf start (1+ i))))))
    (when (< start (length p)) (push (subseq p start) steps))
    (values key (nreverse steps))))

(defun read-mip (bind-key mip-ir)
  (make-fm-mip :bind bind-key :aspect (attr mip-ir "aspect") :expr (attr mip-ir "expr")
               :dynamic (or (equal (attr mip-ir "dynamic") "true") (named-children mip-ir "dynamic"))
               :reads (loop for r in (named-children mip-ir "read")
                            unless (equal (attr r "self") "true")
                              collect (multiple-value-list (parse-path (attr r "p"))))
               :value-reads (loop for r in (named-children mip-ir "read")
                                  when (and (equal (attr r "value") "true")
                                            (not (equal (attr r "self") "true")))
                                    collect (multiple-value-list (parse-path (attr r "p"))))
               :indexes (mapcar (lambda (i) (attr i "repeat")) (named-children mip-ir "index"))))

(defun read-bind (bind-ir)
  (check-bind-lens bind-ir)
  (let ((key (attr bind-ir "key")))
    (make-fm-bind :key key :id (attr bind-ir "id") :nodeset (attr bind-ir "nodeset")
                  :type (attr bind-ir "type") :ir bind-ir
                  :mips (mapcar (lambda (m) (read-mip key m)) (named-children bind-ir "mip"))
                  :children (mapcar #'read-bind (named-children bind-ir "bind")))))

(defun read-model (fm model-ir source-model base instance-documents)
  "The FM-MODEL of MODEL-IR, its instances those of INSTANCE-DOCUMENTS, the
   host's, by id, the others read through INITIAL-INSTANCE-DOCUMENT from
   SOURCE-MODEL (the source model at the same
   position: the compiler keeps models and instances in document order). A
   failed link is the xforms-link-exception of XForms 1.1 §4.2.1, dispatched
   by the caller."
  (let ((model (make-fm-model :key (attr model-ir "key") :id (attr model-ir "id") :ir model-ir
                              :source source-model)))
    (setf (fm-model-binds model) (mapcar #'read-bind (named-children model-ir "bind")))
    (setf (fm-model-instances model)
          (loop for instance-ir in (named-children model-ir "instance")
                for source-instance in (remove-if-not (lambda (e) (xforms-element-p e "instance"))
                                                      (element-children source-model))
                for given = (cdr (assoc (attr instance-ir "id") instance-documents :test #'equal))
                collect (multiple-value-bind (doc link) (or given (initial-instance-document source-instance base))
                          (when (and (null doc) link)
                            (push (list model link) (form-model-failed-links fm)))
                          (make-fm-instance :key (attr instance-ir "key") :id (attr instance-ir "id")
                                            :ir instance-ir :document doc :model model
                                            :host-document-p (and given t)))))
    model))

(defun compiler-exception (condition)
  "The XForms exception event a compile refusal names, or NIL: the compiler
   halts on `[xforms-binding-exception] …' / `[xforms-version-exception] …'
   (binding.xsl, profile.xsl)."
  (let ((text (princ-to-string condition)))
    (multiple-value-bind (m g) (cl-ppcre:scan-to-strings "\\[(xforms-[a-z-]+-exception)\\]" text)
      (and m (values (aref g 0) text)))))

(defun compile-for-model (source &optional language-version)
  "SOURCE compiled, its expressions read under LANGUAGE-VERSION (the form
   model's profile's, PROFILE-LANGUAGE-VERSION; internal record of 2026-11-17), or the XForms
   fatal error the compiler's refusal names (it found the form's binding or
   version wrong before any model ran)."
  (handler-case (compile-form source :language-version language-version)
    (error (e)
      (multiple-value-bind (event text) (compiler-exception e)
        (if event
            (error 'xforms-fatal :event event :message text)
            (error e))))))

;; David, 2026-12-15: "doesn't a child change also constitute a node change?"
;; — yes, by default; XForms 1.1's literal change marking is the opt-in reading.
(nav:define-reading-switch :xforms-change-marking
  :languages (:xforms)
  :values (:ancestors :literal)
  :bundles (:default :ancestors :strict-text :literal :suite-compatible :ancestors)
  :departs (:ancestors)
  :sections ((:xforms-11 "expr-dependencies") (:xforms-11 "rpm-processing-recalc-mddg")
             (:xforms-11 "rpm-processing-recalc-pds"))
  :read-at :compile
  :sites ("CL-XML-VOCABULARIES-XFORMS::MAKE-FORM-MODEL")
  :governs "no catalogue case: the W3C XForms 1.1 suite has none that writes below an element an expression atomizes; the regression cells of xforms/test/xf17-recalculation-repairs.lisp and the recalculation differential (formal/lean/xforms/)"
  :doc "What a value change CHANGES, for recalculation (XForms 1.1 §4.3.2's change list L and
   Appendix C.2's pertinent subgraph). :ANCESTORS (the default): a change inside an element is a
   change to the element — its string value is made from its descendants — so an expression that
   ATOMIZES an ancestor of the written node (a value read, depend.xsl) is recomputed, and a
   calculate whose nodes lie below such a read is an edge to it (graph.xsl's via=\"ancestor\").
   Incremental recalculation then equals full recalculation (the Lean model's incr_eq_full, its
   reference sets sufficient). :LITERAL: XForms 1.1 as written — §7.3 references a node when it
   is `selected during the evaluation of the expression', and Appendix C.1's depList holds `the
   vertices other than v whose computational expressions reference v', so a write below an
   atomized element reaches no expression that reads the element, which stays stale until
   something else recomputes it (string-length(/r/p) after a write to /r/p/c: 2, where full
   recalculation gives 5). Read once, when the form model is made (MAKE-FORM-MODEL).")

(defun make-form-model (source &key ir base (expression-profile +default-expression-profile+)
                                    (timezone 0) random-seed instance-documents
                                    (change-marking (nav:reading :xforms-change-marking)))
  "A FormModel for SOURCE, an XForms document, initialized through
   xforms-ready (XForms 1.1 §4.2): its IR compiled unless IR is given; BASE
   the location an instance's src or resource resolves against;
   EXPRESSION-PROFILE how every expression of this model is evaluated, one of
   +EXPRESSION-PROFILES+ — by default +DEFAULT-EXPRESSION-PROFILE+, XPath
   3.1; :XPATH-1.0-COMPAT for XForms 1.1's own XPath 1.0 (XForms 1.1 §7), as
   the W3C XForms 1.1 suite's runner asks; :XPATH-4.0 for XPath 4.0, as the
   port's HostOptions::language_version asks (internal record of 2026-11-17). TIMEZONE is the host's local time
   zone, minutes east of UTC within xsd's ±14:00 — what local-date(),
   local-dateTime() and adjust-dateTime-to-timezone() call local — by
   default 0, UTC, never the image's (decision of 2026-11-14). RANDOM-SEED, a
   non-negative integer, seeds random() (decision of 2026-11-14): the host supplies
   it, a fixed one only in tests; without one this image, as the host,
   seeds it from its own entropy. INSTANCE-DOCUMENTS, ((ID . DOCUMENT) …), are
   the host's own documents for the instances of those ids (NIL: one with no
   id), in edit mode (DOM:PD-FROM-SCAFFOLD), in place of what the form names:
   the form edits them, from its making on, and a reset puts their content
   back in them, so whoever is told of the edits of such a document
   (DOM:*CHANGE-RECORDER*) is told of the form's (internal record of 2026-12-04). Signals XFORMS-FATAL (the halted
   model in its FORM-MODEL slot) when the form halts, LENS-REFUSED for a lens
   this FormModel does not serve, and FORM-MODEL-UNSUPPORTED for what it
   cannot do. CHANGE-MARKING is what a value change changes, for
   recalculation: :ANCESTORS (a change inside an element is a change to it)
   or :LITERAL (XForms 1.1's), by default the reading switch
   :XFORMS-CHANGE-MARKING's value under the profile in force (internal record of 2026-12-15);
   under :LITERAL the compiled edges via=\"ancestor\" are left out."
  (unless (member change-marking '(:ancestors :literal))
    (error "make-form-model: ~s is not a change marking (:ancestors, :literal)" change-marking))
  (unless (member expression-profile +expression-profiles+)
    (error "make-form-model: ~s is not an expression profile (~{~s~^, ~})"
           expression-profile +expression-profiles+))
  (unless (typep timezone '(integer -840 840))
    (error "make-form-model: ~s is not a time zone (minutes east of UTC, -840 to 840)" timezone))
  (unless (typep random-seed '(or null (integer 0)))
    (error "make-form-model: ~s is not a random seed (a non-negative integer)" random-seed))
  (loop for (nil . document) in instance-documents
        unless (and (nav:piece-node-p document) (eq (nav:node-type document) :document))
          do (error "make-form-model: ~s is not a document a form can edit" document))
  ;; compiled under the profile's generation, so a 4.0 form's binds have
  ;; the dependencies their texts name (internal record of 2026-11-17, decision of 2026-11-17)
  (let* ((ir (or ir (compile-for-model source (profile-language-version expression-profile))))
         (root (nav:document-element ir))
         (fm (%make-form-model :source source :ir ir :namespaces (form-namespaces source) :base base
                               :expression-profile expression-profile :timezone timezone
                               :change-marking change-marking
                               :random-state (if random-seed
                                                 (sb-ext:seed-random-state random-seed)
                                                 (make-random-state t)))))
    (setf (form-model-models fm)
          (loop for model-ir in (named-children root "model")
                for source-model in (source-models source)
                collect (read-model fm model-ir source-model base instance-documents)))
    (setf (form-model-edges fm)
          (loop for e in (named-children root "edge")
                unless (and (eq change-marking :literal) (equal (attr e "via") "ancestor"))
                  collect (list (attr e "from") (attr e "to") (attr e "aspect")))
          (form-model-cycle-binds fm)
          (mapcar (lambda (w) (attr w "bind")) (named-children root "warning")))
    (handler-bind ((xforms-fatal (lambda (c) (setf (xforms-fatal-form-model c) fm))))
      (initialize-form fm))
    fm))

(defun describe-form-model (fm)
  "The design note's section 2.1 handshake: describe() → {profile,
   compilerHash, revision, binds}."
  (let ((root (nav:document-element (form-model-ir fm))))
    (list :profile (attr root "profile")
          :compiler-hash (attr root "compiler-hash")
          :revision (form-model-revision fm)
          :binds (loop for m in (form-model-models fm)
                       append (loop for b in (all-binds m) collect (fm-bind-key b))))))

(defun all-binds (model)
  (labels ((walk (bs) (loop for b in bs append (cons b (walk (fm-bind-children b))))))
    (walk (fm-model-binds model))))

(defun find-bind (fm key)
  (loop for m in (form-model-models fm)
        for b = (find key (all-binds m) :key #'fm-bind-key :test #'equal)
        when b return (values b m)))

;;; ── Instances and their nodes ────────────────────────────────────────

(defun default-root (model)
  "The root element of MODEL's default instance (XForms 1.1 §7.2), or NIL."
  (let ((i (first (fm-model-instances model))))
    (and i (fm-instance-document i) (nav:document-element (fm-instance-document i)))))

(defun node-instance (fm node)
  "The FM-INSTANCE whose document holds NODE, or NIL."
  (let ((root (node-document-root node)))
    (loop for m in (form-model-models fm)
          thereis (find root (fm-model-instances m) :key #'fm-instance-document))))

(defun node-model (fm node)
  (let ((i (and node (nav:node-p node) (node-instance fm node))))
    (and i (fm-instance-model i))))

(defun find-model (fm key)
  (find key (form-model-models fm) :key #'fm-model-key :test #'equal))

(defun node-step (node)
  (let ((name (format nil "Q{~a}~a" (or (nav:namespace-uri node) "") (nav:local-name node))))
    (if (eq (nav:node-type node) :attribute) (concatenate 'string "@" name) name)))

(defun node-path (fm node)
  "NODE's path in the compiled paths' terms: (values INSTANCE-KEY STEPS)."
  (let ((instance (node-instance fm node)))
    (values (and instance (fm-instance-key instance))
            (reverse (loop for n = node then (nav:parent-node n)
                           while (and n (member (nav:node-type n) '(:element :attribute)))
                           collect (node-step n))))))

(defun step-match (x y)
  "graph.xsl's xfc:step-match: one step of a compiled pattern against one
   of a node's — `*' any non-attribute step, `@*' any attribute step."
  (or (string= x y)
      (and (string= x "*") (not (char= (char y 0) #\@)))
      (and (string= x "@*") (char= (char y 0) #\@))))

(defun steps-match (pattern steps)
  "Does the compiled PATTERN (steps, `**' any number) match a node's STEPS?"
  (cond ((null pattern) (null steps))
        ((string= (first pattern) "**")
         (or (steps-match (rest pattern) steps)
             (and steps (steps-match pattern (rest steps)))))
        ((null steps) nil)
        ((step-match (first pattern) (first steps)) (steps-match (rest pattern) (rest steps)))
        (t nil)))

(defun read-matches-node-p (read instance-key steps)
  (destructuring-bind (key pattern) read
    (and (equal key instance-key) (steps-match pattern steps))))

;;; ── Evaluation ───────────────────────────────────────────────────────

(define-condition expression-unreadable (error)
  ((expr :initarg :expr :reader expression-unreadable-expr)
   (detail :initarg :detail :reader expression-unreadable-detail))
  (:report (lambda (c s) (format s "~a: ~a" (expression-unreadable-expr c) (expression-unreadable-detail c))))
  (:documentation "An expression parse-xpath cannot read (XPST0003)."))

(defun xpath-compat-gap-p (fm expr)
  "Is EXPR unreadable because of the engine, not the form — the ONE known
   case, and only under FM's :XPATH-1.0-COMPAT profile: XForms 1.1 §7.8.1's
   if(), deprecated but an XForms 1.1 function, which XPath 2.0's grammar
   reads as its conditional and refuses (XF Q2's :SYNTAX row). Every other
   unreadable expression is the form's error, the exception its position
   makes it (the suite's 4.5.1.a5 `%', 4.5.2.a `es@#invalidXpath').
   Under :XPATH-3.1 if() is the FORM's error too (re-judged by internal record of 2026-10-27):
   XPath 3.1 Appendix A.3 reserves `if' as a function name (`not allowed as
   function names in an unprefixed form because expression syntax takes
   precedence'), so a 3.1 form that writes if(c, a, b) is not syntactically
   correct XPath, and XForms 1.1 §7 makes that an exception
   (xforms-compute-exception, or xforms-binding-exception for a binding) —
   as a device engine, which is XPath 3.1, would refuse it too. The form
   writes `if (c) then a else b'."
  (and (eq (form-model-expression-profile fm) :xpath-1.0-compat)
       (cl-ppcre:scan "(?<![-\\w:.])if\\s*\\(" expr)
       t))

(defun compiled-expression (fm expr)
  "EXPR read by parse-xpath and made ready for FM's expression profile
   (PROFILE-IR: under :XPATH-1.0-COMPAT the engine's compatibility door,
   (:XPATH-1.0-COMPAT IR); under :XPATH-3.1 and :XPATH-4.0 the IR as read),
   read under the profile's generation (PROFILE-LANGUAGE-VERSION) — once per text.
   THE ONE SEAM between an expression and its profile: every evaluation of
   the form model's goes through here. A text it cannot read signals
   EXPRESSION-UNREADABLE, which FM-EVAL turns into the form's exception or,
   for the engine's one known gap, FORM-MODEL-UNSUPPORTED. The memo keeps
   that condition for a text it cannot read and signals it again, so the
   same text is refused the same way every time, its code kept (internal record of 2026-11-17,
   decision of 2026-11-17: it kept NIL and answered `unreadable', without XPST0003)."
  (multiple-value-bind (ir found) (gethash expr (form-model-compiled fm))
    (cond ((not found)
           (handler-case (setf (gethash expr (form-model-compiled fm))
                               (let ((profile (form-model-expression-profile fm)))
                                 (profile-ir profile
                                             (let ((ck:*language-version* (profile-language-version profile)))
                                               (parse:parse-xpath expr)))))
             (error (e)
               (error (setf (gethash expr (form-model-compiled fm))
                            (make-condition 'expression-unreadable :expr expr :detail (first-line e)))))))
          ((typep ir 'expression-unreadable) (error ir))
          (t ir))))

(defun first-line (condition)
  (let ((s (princ-to-string condition))) (subseq s 0 (or (position #\Newline s) (length s)))))

(defun static-function-error-p (condition)
  (search "XPST0017" (princ-to-string condition)))

(defun failed-evaluation-p (condition)
  "Is CONDITION, signalled while an expression was EVALUATED, the
   expression's evaluation failing — what XForms 2.0 means by `If the
   evaluation of an expression fails, for whatever reason, including type
   errors' (specs/xforms-20.xml#Expressions)? A DYNAMIC error of the
   engine's (EVAL:XPATH-EVALUATION-ERROR that is not EVAL:XPATH-STATIC-ERROR
   and carries no XPST/XQST code: FORG0001 for an empty field's arithmetic,
   a run-time XPTY0004) or an XForms function's error (XFORMS-FUNCTION-ERROR).
   NOT a static error — the same section's `must be syntactically correct,
   the namespaces it uses must be in scope, and the functions and variables
   it uses must be defined; otherwise … for a bind element,
   xforms-binding-error', and David's standing rule (2026-10-19) that static
   errors are caught at parse — and not any other Lisp error, which is the
   processor's fault and not the form's."
  (and (or (typep condition 'xforms-function-error)
           (and (typep condition 'eval:xpath-evaluation-error)
                (not (typep condition 'eval:xpath-static-error))))
       (not (cl-ppcre:scan "\\b(XPST|XQST)\\d{4}\\b" (princ-to-string condition)))))

(define-condition expression-evaluation-failed (error)
  ((expr :initarg :expr :reader expression-evaluation-failed-expr)
   (code :initarg :code :initform nil :reader expression-evaluation-failed-code)
   (message :initarg :message :initform "" :reader expression-evaluation-failed-message))
  (:report (lambda (c s) (format s "~a: ~a" (expression-evaluation-failed-expr c)
                                 (expression-evaluation-failed-message c))))
  (:documentation
   "FM-EVAL's answer, under ON-ERROR :SIGNAL, to an evaluation that failed
    (FAILED-EVALUATION-P): the caller's failure policy decides what it
    becomes (COMPUTED-VALUE). CODE the engine's error code keyword, or NIL."))

(define-condition probe-failed (form-model-condition)
  ((expr :initarg :expr :reader probe-failed-expr)
   (message :initarg :message :initform "" :reader probe-failed-message))
  (:report (lambda (c s) (format s "probe ~a: ~a" (probe-failed-expr c) (probe-failed-message c))))
  (:documentation
   "A host's probe (FORM-MODEL-EVAL, FORM-MODEL-STRING) whose expression, or
    whose CONTEXT expression, failed: the error returned to the host, and
    nothing else (decision of 2026-11-14) — no XForms exception is dispatched into the
    form, which keeps running. The probe is the host's question, not one of
    the form's expressions, so the form's failure policy does not apply."))

(defun fm-eval (fm expr context &key (position 1) (size 1) in-scope event model (on-error :compute) target)
  "EXPR evaluated with CONTEXT as context node (XForms 1.1 §7.2) — POSITION
   and SIZE its context position and size; IN-SCOPE the in-scope evaluation
   context node for context(); EVENT the handler's event context for
   event(); MODEL the model instance() defaults to (CONTEXT's, else the
   first) — with the XForms function library (form-functions.lisp) in scope
   for this evaluation only. An error — evaluating, or reading the text — is
   the exception ON-ERROR names (:COMPUTE xforms-compute-exception, :BINDING
   xforms-binding-exception; XForms 1.1 §7.5), dispatched to TARGET
   (form-events.lisp), or, for :VALUE, the empty string (XForms 1.1 §10.2:
   \"An empty string is used if the XPath evaluation fails\"), or, for
   :SIGNAL (a bind's computed expression, COMPUTED-VALUE), an evaluation
   that FAILED (FAILED-EVALUATION-P: a dynamic error) signals
   EXPRESSION-EVALUATION-FAILED for the caller's failure policy, while any
   other error is :COMPUTE's exception (internal record of 2026-10-28), or, for :PROBE (a
   host's probe), PROBE-FAILED and nothing dispatched (decision of 2026-11-14). What is the
   engine's and not the form's — a function it does not have (XPST0017),
   XPATH-COMPAT-GAP-P's if() — is FORM-MODEL-UNSUPPORTED."
  (let* ((model (or model (node-model fm context) (first (form-model-models fm))))
         (site (make-xpath-site fm :current context :context (or in-scope context) :event event :model model))
         (eval:*declared-function-providers*
           (cons (xforms-function-provider site) eval:*declared-function-providers*)))
    (flet ((fail (text)
             (case on-error
               (:value "")
               (:probe (error 'probe-failed :expr expr :message text))
               (t (raise-exception fm (if (eq on-error :binding) "xforms-binding-exception" "xforms-compute-exception")
                                   (or target (and model (fm-model-ir model)))
                                   (format nil "~a: ~a" expr text))))))
      (handler-case
          (let ((ir (compiled-expression fm expr))
                ;; evaluated under the generation it was read under (internal record of 2026-11-17)
                (ck:*language-version* (profile-language-version (form-model-expression-profile fm))))
            (cl-xml-vocabularies/fn:with-xpath-context (:context-position position :context-size size)
              (eval:eval-ir-with-environment
               ir (eval:make-environment :context-item context :namespace-bindings (form-model-namespaces fm)))))
        (form-model-condition (c) (error c))
        (expression-unreadable (c)
          (if (xpath-compat-gap-p fm expr)
              (error 'form-model-unsupported :what "an expression the XPath 1.0 compatibility mode cannot read"
                                             :detail (princ-to-string c))
              (fail (expression-unreadable-detail c))))
        (error (e)
          (cond ((static-function-error-p e)
                 (error 'form-model-unsupported :what "a function the engine does not have"
                                                :detail (format nil "~a: ~a" expr (first-line e))))
                ((and (eq on-error :signal) (failed-evaluation-p e))
                 (error 'expression-evaluation-failed
                        :expr expr :message (first-line e)
                        :code (and (typep e 'eval:xpath-evaluation-error) (eval:xpath-error-code e))))
                (t (fail (first-line e)))))))))

(defun as-list (v) (if (listp v) v (list v)))

(defun fm-nodes (fm expr context &rest keys)
  "EXPR's nodes, in document order as the engine returns them."
  (remove-if-not #'nav:node-p (as-list (apply #'fm-eval fm expr context keys))))

(defun xpath-1.0-number-string (n)
  "N as XPath 1.0's string() writes a number — the design note's 1.1 profile
   item for Q2's \"string() of a number outside 1e-6..1e6 uses exponent
   form\", which the compatibility mode keeps (XPath 3.1 H.3.1
   Incompatibilities when Compatibility Mode is true: \"For numbers whose
   absolute value is in the range 1E-6 to 1E+6, the result should be the
   same, but outside this range, scientific format is used\"). NaN is NaN,
   zero 0, an infinity Infinity or -Infinity, an integer its digits, any other
   number a decimal with no exponent (the suite's 7.9.6.a: 31536000, where
   the mode wrote 3.1536E7; 2026-10-18)."
  (cond ((eq n :nan) "NaN")
        ((and (floatp n) (sb-ext:float-nan-p n)) "NaN")
        ((and (floatp n) (sb-ext:float-infinity-p n)) (if (plusp n) "Infinity" "-Infinity"))
        ((zerop n) "0")
        ((= n (round n)) (format nil "~d" (round n)))
        ;; the shortest digits that read back as N when they need no
        ;; exponent; otherwise the fixed form, trailing zeros dropped
        (t (let* ((d (coerce n 'double-float))
                  (short (let ((*read-default-float-format* 'double-float)) (princ-to-string d))))
             (if (find-if (lambda (c) (member c '(#\e #\d #\E #\D))) short)
                 (string-right-trim "." (string-right-trim "0" (format nil "~,20f" d)))
                 short)))))

(defun fm-string (fm expr context &rest keys)
  "EXPR's value as a string, as FM's expression profile writes one: under
   :XPATH-1.0-COMPAT XPath 1.0's string() — a number through
   XPATH-1.0-NUMBER-STRING (XPath 3.1 H.3.1: outside 1E-6 to 1E+6 the
   compatibility mode writes the exponent form XPath 1.0 does not), anything
   else through the engine's string(); under :XPATH-3.1 the engine's
   fn:string for every value (1.0E7, and an xs:decimal's own digits), as a
   device engine writes it."
  (let ((v (apply #'fm-eval fm expr context keys)))
    (let ((item (if (and (consp v) (null (cdr v))) (car v) v)))
      (if (and (eq (form-model-expression-profile fm) :xpath-1.0-compat)
               (or (realp item) (eq item :nan)))
          (xpath-1.0-number-string item)
          (let ((s (apply #'fm-eval fm (format nil "string(~a)" expr) context keys)))
            (if (consp s) (car s) s))))))

(defun fm-boolean (fm expr context &rest keys)
  "EXPR's value as by XPath boolean(). The engine's xs:boolean is :TRUE /
   :FALSE, and :FALSE is a true Lisp value (the Q5 runner's 2026-10-15
   lesson)."
  (let ((v (apply #'fm-eval fm (format nil "boolean(~a)" expr) context keys)))
    (eq (if (consp v) (car v) v) :true)))

(defun fm-number (fm expr context &rest keys)
  (let ((v (apply #'fm-eval fm (format nil "number(~a)" expr) context keys)))
    (if (consp v) (car v) v)))

;;; ── Rebuild (XForms 1.1 §4.3.1) ──────────────────────────────────────

(defparameter +bind-properties+ '("type" "calculate" "relevant" "readonly" "required" "constraint")
  "The model item properties a bind applies (XForms 1.1 §6.1; p3ptype is out
   of the first slice, the design note's section 1.5).")

(defun bind-properties (bind)
  (append (and (fm-bind-type bind) (list "type"))
          (mapcar #'fm-mip-aspect (fm-bind-mips bind))))

(defun apply-bind (fm model bind node context)
  "Record that BIND applies its properties to NODE: XForms 1.1 §4.3.1, \"If
   a node already contains a model item property of the same name due to
   the processing of prior bind elements, then XForms processing for the
   containing document halts with an exception\"."
  (dolist (aspect (bind-properties bind))
    (when (assoc aspect (gethash node (fm-model-assigned model)) :test #'string=)
      (raise-exception fm "xforms-binding-exception" (fm-bind-ir bind)
                       (format nil "bind ~a sets ~a on a node a prior bind set it on"
                               (fm-bind-key bind) aspect)))
    (push (cons aspect bind) (gethash node (fm-model-assigned model))))
  (push (cons node context) (gethash (fm-bind-key bind) (fm-model-bind-nodes model))))

(defun rebuild-binds (fm model binds context)
  (dolist (bind binds)
    (let* ((nodes (if (fm-bind-nodeset bind)
                      (fm-nodes fm (fm-bind-nodeset bind) context :on-error :binding :target (fm-bind-ir bind))
                      (list context))))
      (dolist (node nodes)
        (apply-bind fm model bind node context)
        (rebuild-binds fm model (fm-bind-children bind) node)))))

(defun rebuild (fm model)
  "XForms 1.1 §4.3.1: every bind processed in document order, nested binds
   for each node of their parent; then \"the change list L is set to contain
   references to all instance nodes that have an associated computational
   expression so that a full recalculation is performed\"."
  (clrhash (fm-model-bind-nodes model))
  (clrhash (fm-model-assigned model))
  (let ((root (default-root model)))
    (when root
      (rebuild-binds fm model (fm-model-binds model) root)))
  (dolist (b (all-binds model))
    (setf (gethash (fm-bind-key b) (fm-model-bind-nodes model))
          (nreverse (gethash (fm-bind-key b) (fm-model-bind-nodes model)))))
  (setf (fm-model-full-recalc model) t))

(defun bind-node-list (model bind-key)
  "The nodes BIND-KEY applies to at the last rebuild, document order."
  (mapcar #'car (gethash bind-key (fm-model-bind-nodes model))))

;;; ── Recalculate (XForms 1.1 §4.3.2, Appendix C) over the compiled graph ─

(defun model-mips (model)
  (loop for b in (all-binds model) append (fm-bind-mips b)))

(defun changed-paths (fm nodes)
  "Each changed node's path, as (INSTANCE-KEY . STEPS) — the node itself,
   as graph.xsl's xfc:dirties seeds a VALUE write (a read overlapping the
   written path; ancestors only for a structural write, which rebuilds here
   anyway). Until 2026-10-17 (XF1's falsification) the ancestors were
   matched too, and since every read list holds its path's leading steps
   (`/d:r' for `/d:r/d:b') that seeded every compute, so the compiled edges
   decided nothing."
  (remove-duplicates
   (loop for n in nodes collect (multiple-value-bind (k s) (node-path fm n) (cons k s)))
   :test #'equal))

(defun changed-ancestors (fm nodes)
  "The element ancestors of the changed NODES whose VALUES a change to them
   changes, under FM's change marking (internal record of 2026-12-15, the reading switch
   :XFORMS-CHANGE-MARKING): :ANCESTORS — a change inside an element is a
   change to the element, whose string value is made from its descendants,
   so every element above a changed element or text node; not above an
   attribute, which is no part of its element's string value. :LITERAL —
   none (XForms 1.1 §7.3: only the written node changes). Matched against
   VALUE reads only (SEEDED-P): every read list also holds its paths'
   leading steps, which an expression navigates through without atomizing."
  (when (eq (form-model-change-marking fm) :ancestors)
    (let ((out '()))
      (dolist (n nodes (nreverse out))
        (when (member (nav:node-type n) '(:element :text))
          (loop for a = (nav:parent-node n) then (nav:parent-node a)
                while (and a (eq (nav:node-type a) :element))
                do (pushnew a out)))))))

(defun seeded-p (mip model paths changed-nodes &optional ancestor-paths ancestors)
  "Is MIP a vertex of the pertinent subgraph's seed (Appendix C.2): it
   depends on everything, a compiled READ path matches a changed node, it
   reads the index of a repeat whose index changed, or its own bind's node
   changed (the compiled graph's `value' dirt: a node's own calculate,
   constraint and type are recomputed when it is written). Under the
   default change marking (CHANGED-ANCESTORS, internal record of 2026-12-15) a change inside an
   element is a change to it: a VALUE read matching one of ANCESTOR-PATHS
   (the changed nodes' ancestors) seeds MIP too, and so does one of
   ANCESTORS being its own bind's node."
  (or (fm-mip-dynamic mip)
      (some (lambda (p) (some (lambda (r) (read-matches-node-p r (car p) (cdr p))) (fm-mip-reads mip))) paths)
      (some (lambda (p) (some (lambda (r) (read-matches-node-p r (car p) (cdr p))) (fm-mip-value-reads mip)))
            ancestor-paths)
      (intersection (fm-mip-indexes mip) (fm-model-changed-indexes model) :test #'equal)
      (intersection (bind-node-list model (fm-mip-bind mip)) changed-nodes)
      (and ancestors (intersection (bind-node-list model (fm-mip-bind mip)) ancestors))))

(defun close-over-edges (fm pertinent all-mips)
  "PERTINENT closed over the compiled EDGES (graph.xsl): a pertinent
   calculate of bind F makes every (TO, ASPECT) an edge from F names
   pertinent; an edge from `*' is pertinent whenever anything is."
  (let ((work (copy-list pertinent)) (set (copy-list pertinent)))
    (flet ((add (mip) (unless (member mip set) (push mip set) (push mip work))))
      (when set
        (dolist (e (form-model-edges fm))
          (when (string= (first e) "*")
            (let ((m (find-if (lambda (m) (and (string= (fm-mip-bind m) (second e))
                                               (string= (fm-mip-aspect m) (third e))))
                              all-mips)))
              (when m (add m))))))
      (loop while work
            do (let ((mip (pop work)))
                 (when (string= (fm-mip-aspect mip) "calculate")
                   (dolist (e (form-model-edges fm))
                     (when (string= (first e) (fm-mip-bind mip))
                       (let ((m (find-if (lambda (m) (and (string= (fm-mip-bind m) (second e))
                                                          (string= (fm-mip-aspect m) (third e))))
                                         all-mips)))
                         (when m (add m)))))))))
    set))

;;; ── Per-node order where the bind-level graph has a cycle (internal record of 2026-12-15) ──
;;;
;;; The compiled graph's vertices are binds and its paths drop predicates, so
;;; a bind whose nodes read a sibling under the same bind has an edge to
;;; itself: x[position() > 1] calculating ../x[1] + 1. Appendix C's vertices
;;; are nodes, and C.3 throws only when the pertinent subgraph has vertices
;;; "but none have an inDegree of 0". So where the bind-level order leaves
;;; calculates over, they are ordered again over (calculate, node) vertices,
;;; each vertex's references found from its own node (VERTEX-REFERENCES).

(defparameter +node-steps+
  '(:path :filter :union :intersect :except :context-item :root
    :child :descendant :descendant-or-self :parent :ancestor :ancestor-or-self
    :following :following-sibling :preceding :preceding-sibling :self :attribute :namespace)
  "The heads of the IR forms (parse-xpath's) that select nodes: a path, a
   filter, a set operation, the context item, and an axis step.")

(defun pure-predicate-p (form)
  "Does FORM, a predicate, read no node — literals, numbers, position(),
   last() and the operators over them? Such a predicate selects by position
   alone, which no value change moves (a rebuild recomputes the order)."
  (cond ((atom form) t)
        ((member (first form) '(:number :literal)) t)
        ((eq (first form) :call)
         (and (member (second form) '("position" "last") :test #'equal) (null (cddr form))))
        ((or (member (first form) +node-steps+) (eq (first form) :variable)) nil)
        (t (every #'pure-predicate-p (rest form)))))

(defun pure-node-form-p (form)
  "Does the node-selecting FORM select its nodes by structure and position
   alone (PURE-PREDICATE-P predicates), so evaluating it from a vertex's
   node gives exactly the nodes it selects there whatever the values are?"
  (and (consp form)
       (case (first form)
         (:path (every #'pure-node-form-p (rest form)))
         (:filter (and (pure-node-form-p (second form)) (every #'pure-predicate-p (cddr form))))
         ((:union :intersect :except) (every #'pure-node-form-p (rest form)))
         ((:context-item :root) t)
         (:call (or (member (second form) '("current" "context") :test #'equal)
                    (and (equal (second form) "instance") (every #'pure-predicate-p (cddr form)))))
         (t (and (member (first form) +node-steps+)
                 (every #'pure-predicate-p (cddr form)))))))

(defun node-form-p (form)
  "Does FORM select nodes: a +NODE-STEPS+ form, or current(), context() or
   instance()?"
  (and (consp form)
       (or (member (first form) +node-steps+)
           (and (eq (first form) :call)
                (member (second form) '("current" "context" "instance") :test #'equal)))))

(defparameter +node-returning-functions+
  '("id" "idref" "element-with-id" "root" "doc" "collection" "uri-collection"
    "outermost" "innermost" "parse-xml" "parse-xml-fragment")
  "Functions whose result may be nodes no path of the expression names: an
   expression that calls one is ordered by the bind-level edges.")

(defun maximal-node-forms (ir)
  "The maximal node-selecting subforms of IR — those whose nodes the
   expression consumes, not the steps inside a path — or :UNKNOWN when one
   of them selects by a predicate that reads a node, IR reads a variable, or
   calls a function that returns nodes no path names."
  (let ((out '()))
    (labels ((walk (f)
               (cond ((atom f))
                     ((node-form-p f)
                      (if (pure-node-form-p f) (push f out) (return-from maximal-node-forms :unknown)))
                     ((eq (first f) :variable) (return-from maximal-node-forms :unknown))
                     ((eq (first f) :call)
                      (when (member (second f) +node-returning-functions+ :test #'equal)
                        (return-from maximal-node-forms :unknown))
                      (mapc #'walk (cddr f)))
                     (t (mapc #'walk (rest f))))))
      (walk ir))
    (nreverse out)))

(defun vertex-references (fm model mip node position size)
  "The nodes the calculate MIP's value at NODE (its context POSITION of
   SIZE) is made from: the nodes each of its MAXIMAL-NODE-FORMS selects from
   NODE. These are its references with predicates applied — the model's
   sufficient reference set (sibling_topo), not XForms 1.1 §7.3's filter
   sentence (\"Once selected, a node is considered to be referenced even if a
   filter expression subsequently excludes the node\"), under which x2 and x3
   of x[position() > 1] calculating ../x[1] + 1 reference each other.
   :UNKNOWN when MIP depends on everything, its forms are not all pure, or
   an evaluation fails: the bind-level edges then decide."
  (when (fm-mip-dynamic mip) (return-from vertex-references :unknown))
  (handler-case
      (let* ((profile (form-model-expression-profile fm))
             (ir (let ((c (compiled-expression fm (fm-mip-expr mip))))
                   (if (eq profile :xpath-1.0-compat) (second c) c)))
             (forms (maximal-node-forms ir)))
        (if (eq forms :unknown)
            :unknown
            (let* ((site (make-xpath-site fm :current node :context node :model model))
                   (eval:*declared-function-providers*
                     (cons (xforms-function-provider site) eval:*declared-function-providers*))
                   (ck:*language-version* (profile-language-version profile)))
              (remove-duplicates
               (loop for f in forms
                     append (remove-if-not
                             #'nav:node-p
                             (as-list
                              (cl-xml-vocabularies/fn:with-xpath-context (:context-position position :context-size size)
                                (eval:eval-ir-with-environment
                                 (profile-ir profile f)
                                 (eval:make-environment :context-item node
                                                        :namespace-bindings (form-model-namespaces fm)))))))))))
    (form-model-condition (c) (error c))
    (error () :unknown)))

(defun same-line-p (a b)
  "Are nodes A and B one node, or one an ancestor of the other? A write to
   either changes what the other's string value or content is made from."
  (or (eq a b) (member a (node-ancestors b)) (member b (node-ancestors a))))

(defun order-calculate-vertices (fm model calculates)
  "CALCULATES (left over by the bind-level order: on a bind-level cycle, or
   downstream of one) ordered over (MIP . NODE) vertices, Appendix C.3 on
   C.1's per-node graph: a vertex depends on another vertex (never itself:
   \"Vertex v is excluded from its own depList\") whose node is on one line
   (SAME-LINE-P) with a node it references (VERTEX-REFERENCES), or, where
   those are :UNKNOWN, on every other vertex of a bind with a compiled
   calculate edge to its own. A ready vertex is taken in bind order, then
   document order. Vertices left over are a cycle: xforms-compute-exception
   when the compiler warned of a cycle through their binds, as the
   bind-level order did; otherwise appended."
  (let* ((vertices
           (loop for mip in calculates
                 append (let* ((entries (gethash (fm-mip-bind mip) (fm-model-bind-nodes model)))
                               (size (length entries)))
                          (loop for (n . nil) in entries
                                for position from 1
                                collect (list mip n (vertex-references fm model mip n position size))))))
         (deps (loop for v in vertices
                     collect (destructuring-bind (mip node refs) v
                               (declare (ignore node))
                               (cons v (remove-if-not
                                        (lambda (w)
                                          (and (not (eq w v))
                                               (if (eq refs :unknown)
                                                   (find-if (lambda (e) (and (string= (first e) (fm-mip-bind (first w)))
                                                                             (string= (second e) (fm-mip-bind mip))
                                                                             (string= (third e) "calculate")))
                                                            (form-model-edges fm))
                                                   (some (lambda (r) (same-line-p r (second w))) refs))))
                                        vertices)))))
         (done '()))
    (loop
      (let ((ready (find-if (lambda (d) (and (not (member (car d) done))
                                             (every (lambda (w) (member w done)) (cdr d))))
                            deps)))
        (unless ready (return))
        (push (car ready) done)))
    (let* ((left (remove-if (lambda (v) (member v done)) vertices))
           (left-binds (remove-duplicates (mapcar (lambda (v) (fm-mip-bind (first v))) left) :test #'string=)))
      (when (intersection left-binds (form-model-cycle-binds fm) :test #'string=)
        (raise-exception fm "xforms-compute-exception" (fm-model-ir model)
                         (format nil "a cycle of calculates through ~{~a~^, ~}" left-binds)))
      (mapcar (lambda (v) (cons (first v) (second v))) (append (reverse done) left)))))

(defun order-calculates (fm model calculates)
  "CALCULATES in an order the compiled calculate EDGES allow (Kahn, Appendix
   C.3): \"A vertex with inDegree of 0 is selected for evaluation\"; the
   order among several is document order. Binds left over are on a
   bind-level cycle or downstream of one: they are ordered again over nodes
   (ORDER-CALCULATE-VERTICES, internal record of 2026-12-15), as (MIP . NODE) steps, and a cycle
   that is one per node too is the exception: \"an exception (4.5.2 The
   xforms-compute-exception Event) must be thrown\"."
  (let* ((keys (mapcar #'fm-mip-bind calculates))
         (deps (loop for c in calculates
                     collect (cons c (remove-duplicates
                                      (loop for e in (form-model-edges fm)
                                            when (and (string= (second e) (fm-mip-bind c))
                                                      (string= (third e) "calculate")
                                                      (member (first e) keys :test #'string=))
                                              collect (first e))
                                      :test #'string=))))
         (done '()) (order '()))
    (loop
      (let ((ready (find-if (lambda (d) (and (not (member (car d) order))
                                             ;; a compiled edge from a bind to itself is
                                             ;; graph.xsl's circular case, never a self
                                             ;; read (those it leaves out), so it blocks
                                             (every (lambda (k) (member k done :test #'string=))
                                                    (cdr d))))
                            deps)))
        (unless ready (return))
        (push (car ready) order)
        (push (fm-mip-bind (car ready)) done)))
    (let ((left (remove-if (lambda (c) (member c order)) calculates)))
      (append (nreverse order)
              (and left (order-calculate-vertices fm model left))))))

(defun pertinent-computes (fm model)
  "The computes this recalculation evaluates, in order (Appendix C): every
   one after a rebuild; else the seed (SEEDED-P) closed over the compiled
   edges. Calculates first, in the compiled graph's order; then the other
   properties, which no expression can reference (Appendix C.1: \"model item
   properties such as readOnly and required cannot be referenced in an
   expression\"), in document order."
  (let* ((all (model-mips model))
         (changed (fm-model-changed model))
         (set (if (fm-model-full-recalc model)
                  all
                  (let* ((paths (changed-paths fm changed))
                         (ancestors (changed-ancestors fm changed))
                         (ancestor-paths (changed-paths fm ancestors)))
                    (close-over-edges fm (remove-if-not (lambda (m) (seeded-p m model paths changed
                                                                              ancestor-paths ancestors))
                                                        all)
                                      all)))))
    (let ((ordered (remove-if-not (lambda (m) (member m set)) all)))
      (append (order-calculates fm model (remove-if-not (lambda (m) (string= (fm-mip-aspect m) "calculate")) ordered))
              (remove-if (lambda (m) (string= (fm-mip-aspect m) "calculate")) ordered)))))

(defun computed-value (fm model mip node position size)
  "MIP's value for NODE — a calculate's string (FM-STRING), any other
   aspect's boolean (FM-BOOLEAN) — under FM's failure policy (its expression
   profile's, PROFILE-FAILURE-POLICY): THE ONE PLACE a policy is applied.
   When the evaluation fails (FAILED-EVALUATION-P) and the policy gives the
   aspect a stand-in (FAILURE-STAND-IN), COMPUTED-EXPRESSION-FAILED is
   signalled and the stand-in returned — or the value of a handler's
   USE-VALUE; HALT-WITH-COMPUTE-EXCEPTION, or a policy with no stand-in,
   is xforms-compute-exception (XForms 1.1 §7.5), as before internal record of 2026-10-28. A
   static error is the exception under every policy."
  (let* ((aspect (fm-mip-aspect mip))
         (expr (fm-mip-expr mip))
         (policy (profile-failure-policy (form-model-expression-profile fm))))
    (multiple-value-bind (stand-in stands) (failure-stand-in policy aspect)
      (flet ((evaluate (on-error)
               (if (string= aspect "calculate")
                   (fm-string fm expr node :position position :size size :model model :on-error on-error)
                   (fm-boolean fm expr node :position position :size size :model model :on-error on-error))))
        (if (not stands)
            (evaluate :compute)
            (handler-case (evaluate :signal)
              (expression-evaluation-failed (c)
                (let ((message (expression-evaluation-failed-message c)))
                  (restart-case
                      (progn (signal 'computed-expression-failed
                                     :form-model fm :bind (fm-mip-bind mip) :aspect aspect :expression expr
                                     :code (expression-evaluation-failed-code c) :message message
                                     :node node :stand-in stand-in)
                             stand-in)
                    (use-value (value)
                      :report "Use another value in place of XForms 2.0's stand-in."
                      value)
                    (halt-with-compute-exception ()
                      :report "Halt as XForms 1.1 does: xforms-compute-exception (XForms 1.1 §7.5)."
                      (raise-exception fm "xforms-compute-exception" (fm-model-ir model)
                                       (format nil "~a: ~a" expr message))))))))))))

(defun compute (fm model mip &optional (only nil only-p))
  "Evaluate MIP for each node its bind applies it to (XForms 1.1 §4.3.2:
   \"The evaluation context is determined from the model binding expression
   that applied the model item property\"): a calculate's value \"converted
   to a string with the XPath string() function, and stored\" (XForms 1.1
   §6.1.5), the others as booleans — each through COMPUTED-VALUE, which
   applies the profile's failure policy (internal record of 2026-10-28). With ONLY, for that one
   node of them: one per-node vertex (ORDER-CALCULATE-VERTICES)."
  (let* ((entries (gethash (fm-mip-bind mip) (fm-model-bind-nodes model)))
         (size (length entries)))
    (loop for (node . nil) in entries
          for position from 1
          when (or (not only-p) (eq node only))
            do (let ((value (computed-value fm model mip node position size)))
                 (if (string= (fm-mip-aspect mip) "calculate")
                     (write-node-value fm node value)
                     (setf (getf (gethash node (fm-model-local model)) (intern (string-upcase (fm-mip-aspect mip)) :keyword))
                           value))))))

(defun recalculate (fm model)
  "XForms 1.1 §4.3.2: the pertinent computes (PERTINENT-COMPUTES) evaluated
   once each, in order; L emptied. A node a calculate CHANGES is, for the
   other properties of the binds applying to it, what the compiled graph's
   `value' dirt says of a written node — \"their calculate, type and
   constraint are recomputed\" (graph.xsl's xfc:dirties) — so those not yet
   pertinent are added after the calculates: Appendix C.4's w, the constraint
   of c, after v, c's calculate. (graph.xsl leaves a property's read of its
   own node out of the edges for every aspect, where Appendix C.1 excludes
   only \"vertex v … from its own depList\"; measured 2026-10-17 on a
   constraint `. < 50' over a calculated node.) The values the calculates
   store are not changes for the NEXT recalculation — they were this one's."
  (let* ((full (fm-model-full-recalc model))
         (computes (pertinent-computes fm model))
         ;; a calculate is a MIP, or a (MIP . NODE) vertex where the
         ;; bind-level order had a cycle (ORDER-CALCULATES, internal record of 2026-12-15)
         (calculates (remove-if-not (lambda (m) (string= (fm-mip-aspect (if (consp m) (car m) m)) "calculate"))
                                    computes))
         (others (set-difference computes calculates)))
    (when full (clrhash (fm-model-local model)))
    (setf (fm-model-changed model) '() (fm-model-changed-indexes model) '()
          (fm-model-full-recalc model) nil)
    (dolist (step calculates)
      (if (consp step) (compute fm model (car step) (cdr step)) (compute fm model step)))
    (let* ((calculated (fm-model-changed model))
           ;; and, under the default change marking, the elements a
           ;; calculated value lies inside (CHANGED-ANCESTORS, internal record of 2026-12-15)
           (touched (append calculated (changed-ancestors fm calculated))))
      (dolist (mip (model-mips model))
        (when (and (not (string= (fm-mip-aspect mip) "calculate"))
                   (or (member mip others)
                       (intersection (bind-node-list model (fm-mip-bind mip)) touched)))
          (compute fm model mip))))
    (setf (fm-model-changed model) '())))

;;; ── Values ───────────────────────────────────────────────────────────

(defun text-node (string)
  "A text node holding STRING, from a scratch document (its copy is what an
   edit inserts)."
  (let ((b (nav:make-piece-builder)))
    (nav:pb-start-element b nil "x" nil)
    (nav:pb-append-text b string)
    (nav:pb-end-element b)
    (first (nav:child-nodes (nav:document-element (nav:piece-builder-root b))))))

(defun edit-node-value (fm node value)
  "The edit that makes VALUE the content of NODE, as XForms 1.1 §10.2 says —
   an element's content becomes the string (\"the element will have either a
   single non-empty text node child, or no children\"), an attribute's value
   is replaced, a text node replaced or eliminated: its CHANGE. An element
   with element children, or the root node, is an
   xforms-binding-exception."
  (ecase (nav:node-type node)
    (:element
     (when (element-children node)
       (raise-exception fm "xforms-binding-exception" nil "setvalue on an element with element children"))
     (let ((texts (nav:child-nodes node)))
       (if (and (= 1 (length texts)) (eq (nav:node-type (first texts)) :text) (plusp (length value)))
           (dom:apply-change :replace-value (first texts) :value value)
           (dom:apply-change :replace-element-content node
                             :content (and (plusp (length value)) (list (text-node value)))))))
    ((:attribute :text) (dom:apply-change :replace-value node :value value))
    (:document (raise-exception fm "xforms-binding-exception" nil "setvalue on the root node"))))

(defun write-node-value (fm node value)
  "VALUE stored in NODE (EDIT-NODE-VALUE), and NODE added to L when its value
   changed, its edit's change record to the open batch. Readonly is the
   caller's question."
  (unless (string= (nav:string-value node) value)
    (note-value-change fm node (edit-node-value fm node value)))
  node)

(defun note-value-change (fm node change)
  "NODE's value was written by the edit CHANGE records: NODE is in L, its
   schema is told, and the open batch holds the value with its record. A text
   node the edit eliminated (XForms 1.1 §10.2) is in no instance now, so what
   was written is the parent it left (internal record of 2026-12-03). A text node's value is its
   element's too, and it is the element that expressions, binds and controls
   read: the element is in L, told to the schema and in the batch beside it
   (internal record of 2026-12-04)."
  (let* ((written (if (member node (dom:change-removed change)) (dom:change-parent change) node))
         (element (and (eq (nav:node-type written) :text) (nav:parent-node written)))
         (model (node-model fm written)))
    (when model
      (pushnew written (fm-model-changed model))
      (when element (pushnew element (fm-model-changed model)))
      ;; a schema's judgement is told, at the next revalidation (P5)
      (when (fm-model-schema model)
        (push (list :value (or element written)) (fm-model-schema-edits model))))
    (record-change fm :value written change)
    (when element (record-change fm :value element))))

;;; ── Model item properties (XForms 1.1 §6.1) ──────────────────────────

(defun assigning-bind (model node aspect)
  (cdr (assoc aspect (gethash node (fm-model-assigned model)) :test #'string=)))

(defun local-property (model node aspect default)
  (let ((plist (gethash node (fm-model-local model))))
    (if (and (assigning-bind model node aspect)
             (not (eq :none (getf plist (intern (string-upcase aspect) :keyword) :none))))
        (getf plist (intern (string-upcase aspect) :keyword))
        default)))

(defun local-readonly (model node)
  "XForms 1.1 §6.1.2's default: false, \"unless a calculate is specified for
   the value property, then true()\"."
  (local-property model node "readonly" (and (assigning-bind model node "calculate") t)))

(defun relevant-p (fm node)
  "XForms 1.1 §6.1.4: \"If any ancestor node evaluates to XPath false, this
   value is treated as false\"."
  (let ((model (node-model fm node)))
    (or (null model)
        (every (lambda (n) (local-property model n "relevant" t)) (cons node (node-ancestors node))))))

(defun readonly-p (fm node)
  "XForms 1.1 §6.1.2: \"If any ancestor node evaluates to true, this value
   is treated as true\"."
  (let ((model (node-model fm node)))
    (and model (some (lambda (n) (local-readonly model n)) (cons node (node-ancestors node))) t)))

(defun required-p (fm node)
  "XForms 1.1 §6.1.3: no inheritance."
  (let ((model (node-model fm node)))
    (and model (local-property model node "required" nil) t)))

;;; ── Revalidate (XForms 1.1 §4.3.3) ───────────────────────────────────

(defun split-eqname (eqname)
  "Q{uri}local as (values uri local)."
  (let ((close (position #\} eqname)))
    (values (subseq eqname 2 close) (subseq eqname (1+ close)))))

(defparameter +xforms-only-types+
  '(("listItem" . "^\\S+$") ("listItems" . "^(\\S+(\\s+\\S+)*)?$")
    ("email" . "^[A-Za-z0-9!#-'*+\\-/=?^_`{-~]+(\\.[A-Za-z0-9!#-'*+\\-/=?^_`{-~]+)*@[A-Za-z0-9]([A-Za-z0-9-]*[A-Za-z0-9])?(\\.[A-Za-z0-9]([A-Za-z0-9-]*[A-Za-z0-9])?)+$")
    ("card-number" . "^[0-9]{12,19}$"))
  "XForms 1.1 §5.2's datatypes with no XML Schema namesake, by their
   patterns; each also admits the empty string (XForms 1.1 §5.2).")

(defun type-valid-p (fm node eqname)
  "NODE's string-value against the type EQNAME (XForms 1.1 §6.1.1): an XML
   Schema built-in by `castable as'; an XForms 1.1 §5 datatype, which also
   admits the empty string; :UNKNOWN for any other (an author schema's —
   external schemas are out of the first slice)."
  (declare (ignore fm))
  (multiple-value-bind (uri local) (split-eqname eqname)
    (let ((value (nav:string-value node))
          (xforms-only (assoc local +xforms-only-types+ :test #'string=)))
      (cond ((and (string= uri +xforms-namespace-uri+) (string= value "")) t)
            ((and (string= uri +xforms-namespace-uri+) xforms-only)
             (and (cl-ppcre:scan (cdr xforms-only) value) t))
            ((or (string= uri +xsd-namespace-uri+) (string= uri +xforms-namespace-uri+))
             (or (string= local "anyType") (string= local "anySimpleType") (string= local "string")
                 (handler-case
                     (eq :true (let ((v (cl-xml-vocabularies/eval:evaluate-xpath
                                         (format nil "$v castable as Q{~a}~a" +xsd-namespace-uri+
                                                 (cond ((string= local "dayTimeDuration") "dayTimeDuration")
                                                       ((string= local "yearMonthDuration") "yearMonthDuration")
                                                       (t local)))
                                         :environment (eval:make-environment :variables (list (cons "v" value))))))
                                 (if (consp v) (car v) v)))
                   (error () :unknown))))
            (t :unknown)))))

(defun xsi-type (fm node)
  "NODE's xsi:type as an EQName, or NIL (XForms 1.1 §4.3.3: \"xsi:type
   attributes on instance data elements are processed even in the absence of
   external or inline schema\")."
  (declare (ignore fm))
  (when (eq (nav:node-type node) :element)
    (let ((a (find-if (lambda (a) (and (string= (nav:local-name a) "type")
                                       (search "XMLSchema-instance" (or (nav:namespace-uri a) ""))))
                      (nav:attributes node))))
      (when a
        (let* ((q (nav:string-value a)) (colon (position #\: q))
               (uri (if colon (nav:namespace-uri-for-prefix node (subseq q 0 colon)) "")))
          (format nil "Q{~a}~a" (or uri "") (if colon (subseq q (1+ colon)) q)))))))

(defun node-types (fm model node)
  "The types that apply to NODE: the type property's and xsi:type's; none to
   an element with element children (XForms 1.1 §6.1.1: \"is not applied to
   instance nodes that contain child elements\")."
  (unless (and (eq (nav:node-type node) :element) (element-children node))
    (remove nil (list (let ((b (assigning-bind model node "type"))) (and b (fm-bind-type b)))
                      (xsi-type fm node)))))

(defun model-schema-elements (fm model)
  "MODEL's XML Schema documents' xs:schema elements (XForms 1.1 §3.3.1):
   each link of its schema attribute — a `#id' to an element of the form,
   else a document beside it — and its inline xs:schema children. A link
   that cannot be read is CHECK-SCHEMA-LINKS's xforms-link-exception, so it
   is passed over here."
  (let* ((source (fm-model-source model))
         (links (and source (attr source "schema"))))
    (append
     (loop for uri in (and links (cl-ppcre:split "\\s+" (string-trim " " links)))
           for element = (if (and (plusp (length uri)) (char= (char uri 0) #\#))
                             (find (subseq uri 1) (subtree-elements (form-model-source fm))
                                   :key (lambda (e) (attr e "id")) :test #'equal)
                             (let ((path (and (form-model-base fm) (not (search "://" uri))
                                              (merge-pathnames uri (form-model-base fm)))))
                               (let ((doc (and path (probe-file path) (ignore-errors (read-xml-file path)))))
                                 (and doc (nav:document-element doc)))))
           when element collect element)
     (and source
          (remove-if-not (lambda (e) (and (equal (nav:local-name e) "schema")
                                          (equal (nav:namespace-uri e) +xsd-namespace-uri+)))
                         (element-children source))))))

(defun schema-vocabulary (element)
  "The xs:schema ELEMENT read as a finalised vocabulary (XSD:WALK-XSD-TREE):
   the one owner, for a model's schemas and for a backend checking a
   fragment \"valid so far\" against the same schema (intel-fe E3,
   2026-10-22)."
  (let ((v (xsd:walk-xsd-tree element)))
    (xsd:finalise-vocabulary v)
    v))

(defun model-schema (fm model)
  "MODEL's schemas as vocabularies, read once (XSD:WALK-XSD-TREE), or NIL
   when it has none. A schema the engine cannot compile is noted in the
   form's UNSUPPORTED list and left out: validity then reads what it can,
   as before P5 (afl-fp, 2026-10-21)."
  (when (eq (fm-model-schema model) :unread)
    (setf (fm-model-schema model)
          (loop for element in (model-schema-elements fm model)
                for vocab = (handler-case (schema-vocabulary element)
                              (error (e)
                                (push (list :schema (princ-to-string e)) (form-model-unsupported fm))
                                nil))
                when vocab collect vocab)))
  (fm-model-schema model))

(defun refresh-schema-judgements (fm model)
  "Each of MODEL's instance documents partially validated against its
   schemas, laxly (an element no declaration names is not judged: XForms
   1.1 §4.3.3 holds a node to \"all applicable XML schema definitions\").
   A document judged before and edited only in values since is told each
   edit (XSD:REJUDGE: only the edited units are judged again); a new
   document, or one with an insertion or deletion since, is judged
   afresh."
  (let ((schema (model-schema fm model)) (edits (reverse (fm-model-schema-edits model))))
    (setf (fm-model-schema-edits model) '())
    (when schema
      (setf (fm-model-judgements model)
            (loop for i in (fm-model-instances model)
                  for doc = (fm-instance-document i)
                  when doc
                    collect (let ((j (cdr (assoc doc (fm-model-judgements model)))))
                              (cond ((or (null j) (fm-model-schema-stale model))
                                     (cons doc (xsd:partial-validate doc schema :mode :lax)))
                                    (t (dolist (e edits)
                                         (when (eq (node-document-root (second e)) doc) (xsd:rejudge j e)))
                                       (cons doc j))))))
      (setf (fm-model-schema-stale model) nil))))

(defun schema-verdict (model node)
  "NODE's own verdict in its instance's schema judgement — :VALID, :PENDING
   or :VIOLATED — or NIL when no schema judges it (none, or the node is
   not one its judgement reached)."
  (let ((j (cdr (assoc (node-document-root node) (fm-model-judgements model)))))
    (and j (xsd:unit-verdict j node))))

(defun compute-validity (fm model node)
  "XForms 1.1 §4.3.3: \"the constraint model item property is true, the
   value is non-empty if the required model item property is true, the node
   satisfies all applicable XML schema definitions\". A type no built-in
   names is an author schema's, out of the first slice (the design note's
   section 1.5): FORM-MODEL-UNSUPPORTED rather than a guess — until
   2026-10-17 it counted as satisfied, and the suite's 6.2.1.a showed
   xforms-valid for a value its schema type refuses."
  (and (local-property model node "constraint" t)
       (or (not (local-property model node "required" nil)) (plusp (length (nav:string-value node))))
       (every (lambda (ty)
                (let ((v (type-valid-p fm node ty)))
                  (when (eq v :unknown)
                    (setf (gethash node (fm-model-unknown-types model)) ty)
                    (error 'form-model-unsupported :what "a type no built-in names (an author schema's)"
                                                   :detail ty))
                  v))
              (node-types fm model node))))

(defun compute-validity-state (fm model node)
  "NODE's validity as one of three (afl-fp P5, 2026-10-21; the engine's
   partial validation, docs/backlog/form-partial-validation.xhtml): :VALID,
   :PENDING (only filling in what is missing would make it valid) or
   :INVALID. With no schema it is COMPUTE-VALIDITY's XForms 1.1 §4.3.3
   validity, :VALID or :INVALID, unchanged. When MODEL has a schema, the
   schema's verdict on the node is read too: violated is :INVALID, pending
   is :PENDING; and an empty value that fails only the required property or
   its type, its constraint holding, is the required field left empty,
   :PENDING. Returns (values STATE XFORMS-VALID-P)."
  (let ((xforms (compute-validity fm model node)))
    (if (null (model-schema fm model))
        (values (if xforms :valid :invalid) xforms)
        (let ((schema (schema-verdict model node)))
          (values (cond ((eq schema :violated) :invalid)
                        ((and xforms (member schema '(nil :valid))) :valid)
                        (xforms :pending)
                        ((and (local-property model node "constraint" t)
                              (zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                          (nav:string-value node)))))
                         :pending)
                        (t :invalid))
                  xforms)))))

(defun instance-nodes (model)
  "Every element and attribute of MODEL's instances."
  (loop for i in (fm-model-instances model)
        for doc = (fm-instance-document i)
        when doc
          append (loop for e in (subtree-elements doc)
                       collect e append (nav:attributes e))))

(defun revalidate (fm model)
  "XForms 1.1 §4.3.3: \"All instance data nodes in all instance elements in
   the model are checked for validity\". With a schema its judgements are
   brought up to date first (REFRESH-SCHEMA-JUDGEMENTS), and a node is valid
   when it is :VALID of three (COMPUTE-VALIDITY-STATE): pending is not
   valid, so the submission check, which reads validity, counts it invalid."
  (clrhash (fm-model-valid model))
  (clrhash (fm-model-validity model))
  (clrhash (fm-model-unknown-types model))
  (refresh-schema-judgements fm model)
  (dolist (node (instance-nodes model))
    (let ((state (compute-validity-state fm model node)))
      (setf (gethash node (fm-model-validity model)) state
            (gethash node (fm-model-valid model)) (eq state :valid)))))

(defun valid-p (fm node)
  "NODE's validity at the last revalidation (computed now for a node created
   since)."
  (eq (validity fm node) :valid))

(defun validity (fm node)
  "NODE's validity of three, :VALID, :PENDING or :INVALID, at the last
   revalidation (computed now for a node created since): :VALID for a node
   no model holds."
  (let ((model (node-model fm node)))
    (if (null model)
        :valid
        (multiple-value-bind (v found) (gethash node (fm-model-validity model))
          (if found v (values (compute-validity-state fm model node)))))))

(defun node-type-known-p (fm node)
  "Was NODE's validity judged on types this FormModel knows — none an author
   schema's (TYPE-VALID-P's :UNKNOWN)?"
  (let ((model (node-model fm node)))
    (valid-p fm node)
    (or (null model) (not (nth-value 1 (gethash node (fm-model-unknown-types model)))))))

(defun node-state (fm node)
  "NODE's model item property state, the design note's MIPState: each the
   INHERITED value where XForms 1.1 §6.1 defines inheritance — (:RELEVANT
   :READONLY :REQUIRED :VALID :TYPE :VALIDITY). :VALID is XForms 1.1
   §4.3.3's boolean; :VALIDITY is :VALID, :PENDING or :INVALID (VALIDITY:
   pending as distinct from invalid; afl-fp P5, 2026-10-21)."
  (let ((model (node-model fm node)))
    (list :relevant (relevant-p fm node) :readonly (readonly-p fm node)
          :required (required-p fm node) :valid (valid-p fm node) :validity (validity fm node)
          :type (and model (first (node-types fm model node))))))

;;; ── The section 2.1 read surface ─────────────────────────────────────

(defun bind-nodes-in (fm bind-key in)
  "The nodes BIND-KEY applies to; IN, an item node, narrows them to those
   whose evaluation context was IN or lies below it."
  (multiple-value-bind (bind model) (find-bind fm bind-key)
    (unless bind (error 'form-model-unsupported :what "no bind" :detail bind-key))
    (loop for (node . context) in (gethash bind-key (fm-model-bind-nodes model))
          when (or (null in) (eq context in) (member in (node-ancestors node)) (eq node in))
            collect node)))

(defun form-model-items (fm bind-key &optional in)
  "items(BindKey, in: ItemRef?) → [ItemRef]."
  (bind-nodes-in fm bind-key in))

(defun form-model-value (fm bind-key &optional in)
  "value(BindKey, in: ItemRef?) → String: the first node's string-value, or
   NIL when the bind selects nothing."
  (let ((node (first (bind-nodes-in fm bind-key in))))
    (and node (nav:string-value node))))

(defun form-model-state (fm bind-key &optional in)
  "state(BindKey, in: ItemRef?) → MIPState (NODE-STATE)."
  (let ((node (first (bind-nodes-in fm bind-key in))))
    (and node (node-state fm node))))

(defun probe-context (fm &key model instance context)
  "The context a host's probe is evaluated in, as a UI expression's would be
   (XForms 1.1 §7.2): the root element of INSTANCE (an id), else of MODEL's
   default instance (a key or id), else of the first model's, then CONTEXT,
   an expression, narrowing it. (values NODE MODEL)."
  (let* ((m (or (and model (or (find-model fm model) (find model (form-model-models fm) :key #'fm-model-id :test #'equal)))
                (and instance (loop for mm in (form-model-models fm)
                                    when (find instance (fm-model-instances mm) :key #'fm-instance-id :test #'equal)
                                      return mm))
                (first (form-model-models fm))))
         (root (if instance
                   (let ((i (find instance (fm-model-instances m) :key #'fm-instance-id :test #'equal)))
                     (and i (fm-instance-document i) (nav:document-element (fm-instance-document i))))
                   (default-root m))))
    (values (if context (first (fm-nodes fm context root :model m :on-error :probe)) root) m)))

(defun form-model-eval (fm expr &rest keys &key model instance context)
  "EXPR evaluated in PROBE-CONTEXT's context, for a host's probes and the Q5
   runner. A failure is PROBE-FAILED, the host's alone (decision of 2026-11-14)."
  (declare (ignore model instance context))
  (multiple-value-bind (ctx m) (apply #'probe-context fm keys)
    (fm-eval fm expr ctx :model m :on-error :probe)))

(defun form-model-string (fm expr &rest keys &key model instance context)
  "EXPR's string as a control shows it — FM-STRING's, as FM's expression
   profile writes it — in PROBE-CONTEXT's context. A failure is
   PROBE-FAILED, the host's alone (decision of 2026-11-14)."
  (declare (ignore model instance context))
  (multiple-value-bind (ctx m) (apply #'probe-context fm keys)
    (fm-string fm expr ctx :model m :on-error :probe)))

(defun validate (fm)
  "validate() → [Diagnostic]: each invalid node of every model, as (:NODE
   :BIND :KIND :MESSAGE), KIND :REQUIRED, :CONSTRAINT or :TYPE — the state
   the 1.1 submission check reads. Invalidity is a state, never an error.
   A pending node is not valid, so it is here too: at submission pending
   counts as invalid. With a schema (afl-fp P5, 2026-10-21) a node the
   XForms properties pass but its schema does not is KIND :SCHEMA, and
   each diagnostic of such a model also says :VALIDITY, :PENDING or
   :INVALID."
  (loop for model in (form-model-models fm)
        append (loop for node in (instance-nodes model)
                     unless (valid-p fm node)
                       collect (let ((kind (cond ((not (local-property model node "constraint" t)) :constraint)
                                                 ((and (local-property model node "required" nil)
                                                       (zerop (length (nav:string-value node))))
                                                  :required)
                                                 ((and (model-schema fm model) (compute-validity fm model node))
                                                  :schema)
                                                 (t :type))))
                                 (append
                                  (list :node node
                                        :bind (let ((b (or (assigning-bind model node (if (member kind '(:type :schema)) "type" (string-downcase kind)))
                                                           (cdar (gethash node (fm-model-assigned model))))))
                                                (and b (fm-bind-key b)))
                                        :kind kind
                                        :message (format nil "~(~a~) not satisfied" kind))
                                  (and (model-schema fm model) (list :validity (validity fm node))))))))

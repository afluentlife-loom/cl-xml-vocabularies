;;;; xslt.lisp — Top-level transform API: XSLT 3.0 §2.3, initiating a
;;;; transformation (an undeclared § here is XSLT 3.0's).

(in-package #:cl-xml-vocabularies/xslt)

(defun check-package-executable (compiled)
  "XTSE3080 — 'it is a static error if a TOP-LEVEL package (as
   distinct from a library package) contains components whose
   visibility is abstract'. §3.5.3.2 puts it plainly: a package is
   executable if and only if no component of it is abstract, and a
   package that is not executable is not a stylesheet and cannot be
   nominated as one.

   Checked HERE rather than in COMPILE-STYLESHEET because the
   compiler has no way to know which role it is compiling for — the
   very same package source is legal as a library and illegal as the
   principal, so the distinction is not a property of the text. Being
   handed to TRANSFORM *is* what makes a package top-level, which
   makes this the one place that can tell. A library package reaches
   the compiler through REGISTER-PACKAGE and never comes through
   here, so it is correctly never held to the rule.

   Raised before any entry point is resolved so that a static error
   precedes the dynamic ones: accept-914 accepts every component as
   abstract AND has a non-public entry point, and the suite wants
   XTSE3080, not round 4's XTDE0040."
  (let ((abstract '()))
    (maphash (lambda (key visibility)
               (when (eq visibility :abstract)
                 (push key abstract)))
             (or (xslt-stylesheet-visibility compiled)
                 (make-hash-table :test 'equal)))
    (when abstract
      (xslt-error
        "XTSE3080 — this package is not executable: ~{~a~^, ~} ~
         ~:[is~;are~] abstract, so no implementation exists to run"
        ;; The keys are COMPONENT-KEY's, (kind . name) or (kind name
        ;; arity) for a function; render each as the `kind|name` the
        ;; message has always shown.
        (sort (mapcar #'render-component-key abstract)
              #'string<)
        (cdr abstract)))))

(defun check-initial-mode-eligible (start-mode initial-mode compiled)
  "§2.3.3 @xtde0045-eligibility / XTDE0045: a NAMED initial mode the caller asked for must be
   eligible, or the invocation is a dynamic error. START-MODE is the
   resolved dispatch key (RESOLVE-INITIAL-MODE); INITIAL-MODE the raw
   string the caller passed — nil, empty, `#default` and `#unnamed`
   mean no named mode was requested, and the unnamed mode is always
   eligible (tier 2 below).

   The tiers, XSLT 3.0 §2.3.3 @tiers-verbatim verbatim — \"A (named or unnamed) mode M
   is eligible as an initial mode if one of the following conditions
   applies, where P is the top-level package of the stylesheet\":
     1. \"M is explicitly declared in an xsl:mode declaration within P,
        and has public or final visibility (either by virtue of its
        visibility attribute, or by virtue of an xsl:expose
        declaration).\"
     2. \"M is the unnamed mode.\"
     3. \"M is named in the default-mode attribute of the (explicit or
        implicit) xsl:package element of P.\" — mode-1705a: a private
        mode the package's default-mode names is eligible.
     4. \"M is declared in a package used by P, and is given public or
        final visibility in P by means of an xsl:accept declaration.\"
        — filed in the same visibility table as tier 1.
     5. \"The effective value of the declared-modes attribute of the
        explicit or implicit xsl:package element of P is no, and M
        appears as a mode-name in the mode attribute of a template rule
        declared within P.\" — an implicit package (xsl:stylesheet root)
        is one where \"modes can be implicitly declared\", so its
        undeclared template modes are eligible, and a mode that only
        xsl:apply-templates names is not (mode-1702a).
   A mode with an EXPLICIT visibility that is not public or final is
   refused by tier 1 (mode-1705b/1714err/1902) unless tier 3 saves it;
   tier 5 is for a mode no declaration filed a visibility for."
  (when (and (stringp initial-mode) (plusp (length initial-mode))
             (not (member initial-mode '("#default" "#unnamed") :test #'equal))
             (not (eq start-mode :default)))
    (let ((visibility (gethash (cl-xml-vocabularies/eqname:component-key
                                 "mode" start-mode)
                               (xslt-stylesheet-visibility compiled))))
      (unless (or (member visibility '(:public :final))
                  (eq start-mode (xslt-stylesheet-default-mode compiled))
                  (and (null visibility)
                       (not (xslt-stylesheet-declared-modes-p compiled))
                       ;; a mode-NAME in a template's mode attribute:
                       ;; #all is a token naming no mode, so a template
                       ;; in #all makes no mode eligible (initial-mode-002,
                       ;; XTDE0045; it did until 2026-10-05)
                       (some (lambda (tmpl)
                               (eq (xslt-template-mode tmpl) start-mode))
                             (xslt-stylesheet-templates compiled))))
        (xslt-error
          "XTDE0045 — initial mode ~S is not eligible: ~a"
          initial-mode
          (if visibility
              (format nil "visibility is ~(~a~), not public or final" visibility)
              (concatenate 'string
                           "it is neither declared public or final, named by the "
                           "package's default-mode, nor (declared-modes=\"no\") the "
                           "mode of any template rule")))))))

(defun normalize-initial-mode (mode)
  "MODE as the compiler represents it: :default, or a keyword.

   The compiler builds every named-mode key through MODE-NAME-KEY, so
   the invocation API must too — case included, and the `Q{` guard
   included — or a named initial mode silently selects nothing and the
   transform runs the default mode instead. A caller passing a
   keyword is trusted to have built it the same way."
  (cond ((null mode) :default)
        ((keywordp mode) mode)
        ((and (stringp mode) (string= mode "")) :default)
        ((stringp mode) (mode-name-key mode))
        (t :default)))

(defun resolve-initial-mode (initial-mode compiled)
  "The dispatch key the transformation STARTS in, from the caller's
   INITIAL-MODE and COMPILED's own declarations. XSLT 3.0 §2.3.3,
   verbatim: \"If no initial mode is supplied explicitly, then the
   initial mode is that named in the default-mode attribute of the
   (explicit or implicit) xsl:package element of the top-level package
   or in the absence of such an attribute, the unnamed mode.\" So NIL,
   the empty string and `#default` all mean the package's default-mode
   when it has one (mode-1701/1702/1705a), `#unnamed` is the unnamed
   mode by name (mode-1706), a keyword is trusted as already built, and
   a lexical QName has its prefix resolved against the stylesheet's
   static namespaces the way an initial template's is — until
   2026-09-05 `test:a` was interned VERBATIM and selected nothing
   (mode-1606, mode-1435). A prefix the stylesheet does not bind is left
   as written, for the eligibility check to refuse by name."
  (cond ((keywordp initial-mode) initial-mode)
        ((or (null initial-mode)
             (and (stringp initial-mode)
                  (member initial-mode '("" "#default") :test #'equal)))
         (or (xslt-stylesheet-default-mode compiled) :default))
        ((equal initial-mode "#unnamed") :default)
        ((stringp initial-mode)
         (let ((colon (position #\: initial-mode)))
           (if (and colon (not (and (> (length initial-mode) 2)
                                    (string= "Q{" initial-mode :end2 2))))
               (multiple-value-bind (uri local)
                   (expanded-function-name
                     initial-mode (xslt-stylesheet-static-namespaces compiled))
                 (mode-name-key (if (and uri (plusp (length uri)))
                                    (format nil "Q{~a}~a" uri local)
                                    initial-mode)))
               (mode-name-key initial-mode))))
        (t :default)))

(defun initial-selection-accumulators (items start-mode compiled)
  "The value TRANSFORM binds *INITIAL-SELECTION-ACCUMULATORS* to: one
   entry per distinct tree the initial match selection ITEMS come
   from, each paired with the set the initial mode's xsl:mode
   declaration names — XSLT 3.0 §18.2.2 @accumulators-that-are, \"the accumulators that are
   applicable are those determined by the xsl:mode declaration of the
   initial mode. This means that in the absence of an xsl:mode
   declaration, no accumulators are applicable.\" Atomic items have no
   tree and contribute nothing.

   THREE-WAY, the suite's reading (2026-09-07): no xsl:mode declaration
   for the initial mode → none (the sentence above; copy-3002, which
   the WG changed in 2022 to EXPECT XTDE3362); a declaration WITH
   use-accumulators → that list, an explicit empty one being none
   (mode-1106b/e, non-stream-201); a declaration WITHOUT the attribute
   → every accumulator (accumulator-073: `<xsl:mode
   on-no-match=\"shallow-copy\"/>' beside a streamable=\"false\"
   accumulator whose values the expected output carries). §18.2.2's @initial-selection-accumulators
   \"the default value is an empty list\" read literally makes 073
   impossible — a non-streamable accumulator can never be named in
   use-accumulators (XTSE3300) — so the attribute's ABSENCE is the
   unrestricted case, as it is for an unstreamed document read by doc()."
  (let* ((policy (gethash start-mode (xslt-stylesheet-modes compiled)))
         (declared (and policy (xslt-mode-policy-use-accumulators policy)))
         (applicable (if (eq declared :unspecified) :all declared))
         (roots '()))
    (dolist (item items)
      (when (cl-xml-vocabularies/dom:node-p item)
        (pushnew (nav:root item) roots :test #'eq)))
    (mapcar (lambda (root) (cons root applicable)) roots)))

(defun lookup-function-by-expanded-name (name compiled &optional arity)
  "The stylesheet function NAME (of ARITY, when given) denotes, or NIL.

   ARITY is part of a function's identity (XSLT 3.0 §3.5.3 Named
   Components in Packages); an entry point names one (XTDE0041: \"a
   function name and arity that does not match the expanded QName and
   arity of a named stylesheet function\"). Without it (until internal record of 2026-12-05)
   the first entry of the name answered, and an initial function of the
   other arity was XTDE0041 (s1-cells.txt I2).

   NAME may be `prefix:local` or `Q{uri}local`. The user-function
   table is keyed by the name as WRITTEN in the stylesheet, and a
   prefix is a document-level binding rather than an anchor: the
   caller naming `f:square` and the stylesheet declaring
   `xmlns:f='urn:x'` need not have used the same letter. So the
   comparison is on EXPANDED names, with each side's prefix resolved
   against its own declarations — which is the whole point of the test
   named someweirdprefixtest:myfunction."
  (let ((fns (xslt-stylesheet-user-functions compiled)))
    (when fns
      (or (let ((fn (gethash name fns)))  ; the common case, verbatim
            (and fn (or (null arity) (= arity (length (xslt-function-params fn))))
                 fn))
          (multiple-value-bind (want-uri want-local)
              (expanded-function-name name (xslt-stylesheet-static-namespaces compiled))
            (when want-local
              (let ((found nil))
                (maphash (lambda (key fn)
                           (unless (or found
                                       ;; with an ARITY, only its
                                       ;; (NAME . ARITY) key answers
                                       (and arity (not (and (consp key)
                                                            (eql (cdr key) arity)))))
                             (multiple-value-bind (uri local)
                                 ;; A key is the name as written (a string)
                                 ;; OR `(name-symbol . arity)', whose symbol
                                 ;; is homed in the package named by its
                                 ;; namespace URI — LENGTH of a cons was
                                 ;; the crash behind current-output-uri-006
                                 ;; /007 (an initial function with no
                                 ;; parameters; 2026-09-07).
                                 ;; …and a BARE symbol key as well (found
                                 ;; by evaluate-022/045 once the caller
                                 ;; stopped swallowing errors, 2026-09-07):
                                 ;; The URI is the registration's
                                 ;; (EQNAME:NAME-URI), never the
                                 ;; package's name: xmlns:f="f.uri"
                                 ;; is homed in `Q{f.uri}' (internal record of 2026-11-06,
                                 ;; evaluate-045).
                                 (let ((sym (cond ((consp key) (car key))
                                                  ((symbolp key) key)
                                                  (t nil))))
                                   (if sym
                                       (values (cl-xml-vocabularies/eqname:name-uri sym)
                                               (symbol-name sym))
                                       (expanded-function-name
                                        key (xslt-stylesheet-static-namespaces compiled))))
                               (when (and (equal local want-local)
                                          (equal uri want-uri))
                                 (setf found fn)))))
                         fns)
                found)))))))

(defun expanded-function-name (name bindings)
  "(values uri local) for NAME — `prefix:local` or `Q{uri}local` —
   with any prefix resolved through BINDINGS."
  (cond
    ((null name) (values nil nil))
    ((and (> (length name) 2) (string= "Q{" name :end2 2))
     (let ((close (position #\} name)))
       (if close
           (values (cl-xml-vocabularies/eqname:normalize-braced-uri (subseq name 2 close))
                   (subseq name (1+ close)))
           (values nil nil))))
    (t (let ((colon (position #\: name)))
         (if colon
             (values (or (cdr (assoc (subseq name 0 colon) bindings :test #'equal)) "")
                     (subseq name (1+ colon)))
             (values "" name))))))

;;; ===================================================================
;;; The transform scope — the dynamic context of one transformation,
;;; as a constructed value (context-constructor arc, stage A, 2026-08)
;;; ===================================================================
;;;
;;; Everything one transformation establishes dynamically — the
;;; specials WITH-TRANSFORM-SCOPE used to bind, the two LET layers
;;; TRANSFORM and TRANSFORM-PREPARED each carried a copy of, and the
;;; xpath-runtime overrides — built by ONE constructor and delivered
;;; by ONE binder. The specials remain the delivery mechanism (their
;;; dynamic extent is exactly the scope over which this state is in
;;; force, and SBCL makes a bound special thread-local), but their
;;; VALUES come from the scope object, so the scope is a value that
;;; can be constructed, inspected, and interrogated without a
;;; transform in flight.
;;;
;;; The precedent is this construct's own ancestry: TRANSFORM and
;;; TRANSFORM-PREPARED each carried a copy of the binding LET, and the
;;; copies drifted the moment one gained something — the
;;; fn:current-dateTime pin was added to TRANSFORM only, so
;;; `transform-string` (which routes through TRANSFORM-PREPARED) went
;;; on restarting the clock, and the gate's own stability guard failed
;;; one run in three. The WITH-TRANSFORM-SCOPE macro extraction fixed
;;; those four bindings; the OTHER two layers (the schema/evaluation
;;; specials and the per-transform caches) stayed duplicated, and
;;; drifted again: NAV:*DOCUMENT-ORDER-INDEX* was added to
;;; TRANSFORM-PREPARED only (its own docstring says it is bound by
;;; \"XSLT's transform driver\", singular), so the main TRANSFORM
;;; entry point ran every step without the O(document) memo the fix
;;; existed to install. Measured 2026-08-21, found by reading for this
;;; refactor — the same failure mode, one layer down. A second entry
;;; point that forgets a binding is not a bug you find by reading; it
;;; is one you find when something intermittent finally gets measured.

(defstruct (transform-scope (:constructor %make-transform-scope))
  "The per-transformation dynamic state, as one value.

   Holds what has PER-TRANSFORM IDENTITY: fresh caches, the result
   sink, the invocation options, the source focus, and (after
   CALL-WITH-TRANSFORM-SCOPE's globals phase) the evaluated global
   variable bindings. State DERIVED from the compiled stylesheet
   (decimal formats, static namespaces, imported schemas) is read off
   the COMPILED slot at binding time rather than copied here — the
   stylesheet stays the single source for what it owns.

   GLOBALS is NIL until the globals phase has run: construction is
   two-phase (scaffold -> evaluate globals -> complete) because global
   xsl:variable initialisers themselves need the scope's outer
   bindings (a global with content constructs nodes, so it needs the
   sink) while their VALUES then become part of the completed scope."
  (compiled nil)
  (builder nil)
  (source-root nil)
  ;; the global context item when it is not SOURCE-ROOT itself: SOURCE-ROOT
  ;; converted to xsl:global-context-item's as= by the function conversion
  ;; rules (an atomic type atomizes it), else NIL (internal record of 2026-12-05 C4)
  (global-context-item nil)
  (base-uri nil)
  (document-resolver nil)
  (enable-dynamic-evaluation nil)
  ;; ONE execution scope per transformation: fn:current-dateTime must
  ;; answer the same for every call in it (F&O §15.3).
  (datetime-pin (list nil))
  ;; xsl:key results, per transform — keyed (key-name . root).
  (key-cache (make-hash-table :test 'equal))
  ;; Document-order numbering memo (see NAV:*DOCUMENT-ORDER-INDEX*):
  ;; the walk it saves is O(document) and ran once per step, which
  ;; made the identity template quadratic. Safe at transform extent
  ;; because a transform reads its source and never rearranges it.
  (document-order-index (make-hash-table :test 'eq))
  ;; Schema-aware sourcing (arc 3): built by the constructor when the
  ;; stylesheet imported schemas, else NIL (and costs nothing).
  (sourced-document-validator nil)
  ;; The globals phase fills these:
  (globals nil)
  (package-globals-cache (make-hash-table :test 'eq))
  (accumulator-caches (make-hash-table :test 'equal))
  ;; xsl:copy identity fast path — verdicts are per document, so the
  ;; memo lives exactly as long as the transform does. EQUAL because
  ;; the key is (node . mode).
  (identity-copy-memo (make-hash-table :test 'equal))
  ;; xsl:number's counting memo (*XSL-NUMBER-COUNT-MEMO*, internal record of 2026-12-08):
  ;; per transform for the same reason — counts are of its trees.
  (xsl-number-count-memo (make-hash-table :test 'equal))
  ;; the caller's function of each RESULT-DOCUMENT-COMPLETED, NIL none
  ;; (TRANSFORM's :ON-RESULT-COMPLETE; internal record of 2026-12-03)
  (on-result-complete nil))

(defun %converted-global-context-item (compiled source-root)
  "The global context item COMPILED's run has when SOURCE-ROOT is
   supplied: SOURCE-ROOT converted to xsl:global-context-item's as= by the
   function conversion rules, as an xsl:param's supplied value is
   (COERCE-SUPPLIED-PARAM-FOR-AS), and then matched against the type;
   XTTE0590 when it cannot be. SOURCE-ROOT itself when nothing is declared
   or nothing is supplied, or when the conversion leaves it as it is (a
   node type). XSLT 3.0 §3.5.6 Declaring the Global Context Item: `If a
   global context item is supplied then it must conform to the required
   type, after conversion (if necessary) using the function conversion
   rules' — where a template's xsl:context-item converts nothing (XSLT 3.0
   §10.1.1 Declaring the Context Item for a Template). So against
   as=\"xs:integer\" the document <doc>7</doc> is the integer 7. Until
   internal record of 2026-12-05 (C4) the document was matched against the type and refused."
  (let ((type (xslt-stylesheet-global-context-item-type compiled))
        (as (xslt-stylesheet-global-context-item-as compiled)))
    (if (and type source-root)
        ;; a stylesheet record made without its as= string (none is,
        ;; by %COMPILE-STYLESHEET) is matched as before
        (let* ((converted (if as (coerce-supplied-param-for-as source-root as) source-root))
               (item (if (consp converted) (car converted) converted)))
          (unless (and item (cl-xml-vocabularies/eval::check-item-type item type))
            (xslt-error "XTTE0590: the supplied global context item does not ~
                         match xsl:global-context-item's declared type, after ~
                         conversion by the function conversion rules"))
          item)
        source-root)))

(defun make-transform-scope-for (compiled builder
                                 &key source-root base-uri
                                      document-resolver
                                      enable-dynamic-evaluation
                                      on-result-complete)
  "Construct the transform scope for running COMPILED with BUILDER as
   the result sink — phase 1 of 2 (the scaffold): everything is in
   place except the evaluated globals, which CALL-WITH-TRANSFORM-SCOPE
   fills in because evaluating them already needs this scaffold's
   bindings in force."
  ;; xsl:global-context-item: the supplied source CONVERTED to the
  ;; declared type, XTTE0590 when it cannot be (glob-cxt-item-002;
  ;; %CONVERTED-GLOBAL-CONTEXT-ITEM, the scope's GLOBAL-CONTEXT-ITEM
  ;; below; checked without conversion until internal record of 2026-12-05 C4), skipped for a
  ;; source-less invocation. HERE — the one scaffold both entry points
  ;; build — rather than in TRANSFORM alone, where it sat until 2026-09-10
  ;; while TRANSFORM-PREPARED (and so TRANSFORM-STRING) ran a mismatched
  ;; document straight through: the very drift this function's docstring
  ;; exists to prevent, found by the static as= judgment's falsifier (its
  ;; global cells fell through to a CLEAN run where the REC says the
  ;; initial context item is refused).
  ;; And its PRESENCE: "If the value required is specified, then there
  ;; must be a global context item" (XSLT 3.0 §3.5.6 Declaring the Global
  ;; Context Item) — XTDE3086, a code of the W3C XSLT 3.0 test suite (its
  ;; glob-cxt-item-012's, from W3C bug 30173), not of the Recommendation,
  ;; whose text names no code for it (decision of 2026-12-05). Meaningful only since the
  ;; use slot is :REQUIRED for an EXPLICIT use="required" alone
  ;; (2026-09-10): under the old default every source-less invocation of
  ;; every stylesheet would have been refused here. The same scaffold
  ;; both entry points build, for the same reason as the type check.
  (when (and (eq (xslt-stylesheet-global-context-item-use compiled) :required)
             (null source-root))
    (xslt-error "XTDE3086: xsl:global-context-item declares use=\"required\" ~
                 but no global context item was supplied"))
  (%make-transform-scope
    :compiled compiled
    :builder builder
    :source-root source-root
    :global-context-item (let ((gci (%converted-global-context-item compiled source-root)))
                           (and (not (eq gci source-root)) gci))
    :base-uri base-uri
    :document-resolver document-resolver
    :enable-dynamic-evaluation enable-dynamic-evaluation
    :on-result-complete on-result-complete
    ;; A stylesheet that imported schemas gets its doc()/document()
    ;; results LAX-validated and annotated, once per document — which
    ;; is what typed matching and fn:nilled on INPUT need. Violations
    ;; are swallowed (lax types what validates); no imported schemas
    ;; means NIL and no cost.
    ;;
    ;; An element that takes its schema default or fixed value (cvc-elt
    ;; 5.1) gets its text node — XDM 3.1 §3.3.1.1, `a text node will be
    ;; created to contain the value' — in a COPY the validator answers
    ;; (VALIDATED-SOURCED-DOCUMENT), which FN::RECORD-DOCUMENT-URI
    ;; and the document caches hold instead of the original (L1b,
    ;; 2026-10-09; S1 left this undone). Not a materializer like
    ;; ATTRIBUTES' :around one: measured, it needed a hook on 12+
    ;; child/text/string-value fast paths of the scaffold and an identity
    ;; for a text node no scaffold record holds, for no corpus case
    ;; (report-l1). Nothing defaulted, nothing copied.
    :sourced-document-validator
    (when (xslt-stylesheet-imported-schemas compiled)
      (let ((seen (make-hash-table :test 'eq)))
        (lambda (doc)
          (or (gethash doc seen)
              (setf (gethash doc seen)
                    (or (ignore-errors
                         (validated-sourced-document
                          doc (xslt-stylesheet-imported-schemas compiled)))
                        doc))))))))

(defun preprocessing-package (compiled)
  "The package whose source-tree preprocessing a document retrieved NOW
   gets. XSLT 3.0 §4.4 @per-package-mappings: \"each package therefore
   has a different set of mappings\" (XSLT30TS document-2401/2402).

   The package the running component's CODE belongs to: its declaring
   package where that differs from its home (a named xsl:override —
   *COMPONENT-DECLARING-PACKAGES*; the marker there, unresolved, means
   the principal, as EXECUTE-TEMPLATE-BODY reads it), else the
   runtime's stylesheet, which entry to a library component rebinds;
   COMPILED where none is bound."
  (let ((declared (component-declaring-package *current-component*))
        (running (and cl-xml-vocabularies/fn:*xpath-runtime*
                      (cl-xml-vocabularies/fn:xpath-runtime-xslt-stylesheet
                       cl-xml-vocabularies/fn:*xpath-runtime*))))
    (cond ((xslt-stylesheet-p declared) declared)
          ((eq declared :using-package-root) compiled)
          ((xslt-stylesheet-p running) running)
          (t compiled))))

(defun %global-evaluation-context (compiled ctx)
  "The context COMPILED's global variables and parameters are evaluated
   in: CTX, or a copy with no context item when the principal declares
   xsl:global-context-item use=\"absent\". XSLT 3.0 §declaring-global-
   context-item: with absent, the global context item is absent even when
   the invocation supplies a source for the initial match selection.
   Until 2026-10-06 `$g := /doc' read the supplied document (XSLT30TS
   glob-cxt-item-003 accepts XPDY0002 here, or XTSE3088 up front). A used
   package's globals already see none (PACKAGE-GLOBALS, package-912)."
  (if (eq (xslt-stylesheet-global-context-item-use compiled) :absent)
      (let ((copy (copy-transform-context ctx)))
        (setf (transform-context-context-node copy) nil)
        copy)
      ctx))

(defun %document-validated (doc xsd ctx)
  "DOC as fn:document's xsd-validation option XSD asks — \"strict\", \"lax\"
   or \"type Q{uri}local\" — through the validated copy xsl:source-document
   makes (%VALIDATED-SOURCE-DOCUMENT). spec:xslt-40#func-document “fn:document”: `The effect of
   requesting validation is the same as invoking the document function
   without validation, and then applying the instruction xsl:copy-of to the
   result, with corresponding validation and type options'. The type is
   looked up at run time against the stylesheet's schemas, as a type= the
   compiler could not yet resolve is (:DEFERRED-SCHEMA-TYPE). X42b,
   2026-10-17."
  (let ((type-s (and (> (length xsd) 5) (string= "type " xsd :end2 5)
                     (string-trim " " (subseq xsd 5)))))
    (when (and type-s (not (and (> (length type-s) 1) (string= "Q{" type-s :end2 2))))
      (error "err:FODC0008 — fn:document: the xsd-validation type ~s is not a Q{uri}local name"
             type-s))
    (if type-s
        (multiple-value-bind (uri local) (eqname-uri-and-local-for-type type-s nil)
          (%validated-source-document doc nil (list :deferred-schema-type (or uri "") local nil)
                                      ctx "fn:document"))
        (%validated-source-document doc (if (string= xsd "lax") :lax :strict) nil
                                    ctx "fn:document"))))

(defun %report-run-time-xslt-40-function-use (sym compiled)
  "Report the F&O 4.0 function SYM, resolved while COMPILED runs, as
   %REPORT-XSLT-40-FUNCTION-USE does at compile time: keyed on COMPILED, so
   a function its compile reported stays quiet, naming the version its
   compile recorded (*XSLT-40-DECLARED-VERSIONS*) and its principal
   module's base (X42 item 0). A function the compile judged — reported, or
   marked quiet because it was used in a version 4.0 region only — is left
   alone; any other is reported where the language the expression runs under
   is not 4.0 (reading T's path, a region below 4.0), or the principal's
   version is below 4.0 (%XSLT-40-FUNCTION-USE-REPORTED-P), so under reading
   D too (internal record of 2026-12-11): a run knows no region's version but the principal's,
   and the language stamped on the expression."
  (let ((seen (gethash compiled *xslt-40-functions-reported*))
        (declared (gethash compiled *xslt-40-declared-versions*)))
    (when (and (not (and seen (gethash sym seen)))
               (or (not (eq ck:*language-version* :4.0))
                   (%xslt-40-function-use-reported-p declared)))
      (%report-xslt-40-function-use
       sym compiled declared
       (xslt-stylesheet-module-base compiled)))))

(defun call-with-transform-scope (scope ctx parameters thunk)
  "Run THUNK with SCOPE's state delivered through the specials, in the
   required two-phase order: bind the scaffold, evaluate the global
   variable bindings (which need the scaffold — a global xsl:variable
   with content constructs nodes, so EVALUATE-GLOBALS must already see
   the sink and the xpath runtime), complete SCOPE with the evaluated
   GLOBALS, then bind the globals-dependent specials and call THUNK.

   Centralised so an entry point CANNOT re-create the phase ordering
   wrongly or partially — TRANSFORM, TRANSFORM-PREPARED, and any
   future entry point differ only in how they build the scaffold and
   what THUNK does; every binding both phases establish comes from
   this one function reading SCOPE. CTX is the entry point's root
   transform-context: the globals land in its VARS, and the
   accumulator hook closes over it.

   An engine entry point (internal record of 2026-11-19): outside every engine scope it
   re-enters itself inside NAV:WITH-ENGINE-SCOPE, so a transform's run
   state is its own."
  (nav:enter-engine-scope call-with-transform-scope
                          (call-with-transform-scope scope ctx parameters thunk))
  ;; The global context item, converted (MAKE-TRANSFORM-SCOPE-FOR), is
  ;; the root focus: the globals' and the initial named template's
  ;; (XSLT 3.0 §2.3.4 Call-Template Invocation: `defaulting to the global
  ;; context item'), where the entry point made it the source; the initial
  ;; match selection is still the source (internal record of 2026-12-05 C4).
  (let ((gci (transform-scope-global-context-item scope)))
    (when (and gci (eq (transform-context-context-node ctx)
                       (transform-scope-source-root scope)))
      (setf (transform-context-context-node ctx) gci)))
  (let ((compiled (transform-scope-compiled scope)))
    (let ((*dynamic-evaluation-enabled*
            (transform-scope-enable-dynamic-evaluation scope))
          ;; memoized stylesheet-function results live for one transform
          ;; (APPLY-USER-XSL-FUNCTION, §10.3.2) — a cell whose table is
          ;; made on the first memoizable call, not per transform
          (*function-memo* (list nil))
          ;; the template dispatch's frames by depth, this transform's own
          ;; on this thread (DISPATCH-FRAME, internal record of 2026-12-02 R1)
          (*dispatch-frames* (make-array 8 :initial-element nil))
          ;; a stylesheet that fell back from streaming at compile time
          ;; (*STREAMING-FALLBACK*) runs every streamable construct on the
          ;; tree path — the REC's own non-streaming definition of each
          (*stream-execution* (and *stream-execution*
                                   (not (streaming-fallen-back-p compiled))))
          ;; The stylesheet's xsl:import-schema vocabularies ARE the
          ;; XPath static context's in-scope schema types, and this
          ;; binding is the whole of how they reach the evaluator.
          (cl-xml-vocabularies/eval:*in-scope-schema-vocabularies*
            (xslt-stylesheet-imported-schemas compiled))
          ;; …and the union over the transformation's packages, which
          ;; validation reads wherever it runs (internal record of 2026-12-05 C4)
          (*transformation-schemas* (transformation-schema-union compiled))
          ;; …and the vocabulary scope the compile walked them into, so
          ;; a run-time lookup by namespace (a schema's xs:import
          ;; reached under this compile, not necessarily an
          ;; xsl:import-schema) answers this stylesheet's vocabulary,
          ;; never one a later compile walked (XSLT 3.0 §3.14). A struct
          ;; built without a compile leaves it NIL: the image registry.
          (xsd:*vocabulary-scope*
            (or (xslt-stylesheet-schema-scope compiled)
                xsd:*vocabulary-scope*))
          ;; …and lax validation as XSLT 3.0 §25.4.1 Validating Constructed
          ;; Elements and Attributes gives it: an element no declaration
          ;; governs, its validity notKnown, is xs:anyType, streamed and
          ;; tree (internal record of 2026-12-06; fn:doc's own lax pass opts out,
          ;; VALIDATED-SOURCED-DOCUMENT)
          (xsd:*annotate-not-known-elements* t)
          (cl-xml-vocabularies/fn:*sourced-document-validator*
            (transform-scope-sourced-document-validator scope))
          (cl-xml-vocabularies/fn::*decimal-formats-registry*
            (xslt-stylesheet-decimal-formats compiled))
          ;; the stylesheet's own functions, so the stream door types a
          ;; call on one by its XSLT 3.0 §19.8.5 category wherever it asks
          ;; (streamed.lisp; G25, the x86-64 Linux machine day15, 2026-10-25 — STREAM-CLASSIFY
          ;; binds the same table from its context)
          (*stream-user-functions* (xslt-stylesheet-user-functions compiled))
          ;; Name-test prefixes resolve against the STYLESHEET, not
          ;; the source document.
          (nav:*static-namespace-bindings*
            (append (xslt-stylesheet-static-namespaces compiled)
                    nav:*static-namespace-bindings*))
          (cl-xml-vocabularies/fn::*current-datetime-pin*
            (transform-scope-datetime-pin scope))
          ;; THE result sink, read by every emitter (src/dom/sink.lisp).
          ;; Bound in the SCAFFOLD phase because EVALUATE-GLOBALS runs
          ;; next and a global xsl:variable with content constructs
          ;; nodes — it needs a sink too. Nested sinks (temporary
          ;; trees, text-only bodies, secondary results) are one LET
          ;; each at their own sites.
          (nav:*sink* (transform-scope-builder scope))
          ;; Sequence normalization's item-separator for the PRINCIPAL
          ;; result (XSLT 3.0 §26.1): the unnamed output definition's,
          ;; applied to items arriving at this builder's top level and
          ;; nowhere else — see SEPARATE-TOP-LEVEL-ITEM. A secondary or
          ;; validated xsl:result-document rebinds the sink to its own.
          (*item-separator*
            (let ((spec (xslt-stylesheet-output-spec compiled)))
              (and spec (xslt-output-spec-item-separator spec))))
          (*item-separator-sink* (transform-scope-builder scope))
          ;; …and the same object as THE final result tree: this is
          ;; the principal result, so XSLT 3.0 §25.2's "final output state"
          ;; (Restrictions on the use of xsl:result-document)
          ;; holds for as long as NAV:*SINK* is still this sink (see
          ;; *FINAL-OUTPUT-SINK*).
          (*final-output-sink* (transform-scope-builder scope))
          (nav:*document-order-index*
            (transform-scope-document-order-index scope))
          ;; Fresh per transform so the same transform of the same
          ;; input yields the same bytes however many transforms ran
          ;; before it, and concurrent transforms do not share it.
          (*synthesised-ns-counter* 0)
          ;; F&O §14.6.1: fn:doc is stable within one execution scope
          ;; — this transform. See FN::*DOCUMENTS-BY-URI*.
          (cl-xml-vocabularies/fn::*documents-by-uri*
            (make-hash-table :test 'equal))
          ;; fn:generate-id numbers documents within THIS transform, so
          ;; the same transform of the same input yields the same ids
          ;; however many transforms ran before it — the reason
          ;; *SYNTHESISED-NS-COUNTER* above is bound here too.
          (cl-xml-vocabularies/fn::*generate-id-documents*
            (make-hash-table :test 'eq))
          ;; XSLT 3.0 §4.4: a document read by doc(), document(),
          ;; collection() or xsl:source-document is a SOURCE TREE and
          ;; gets the same preprocessing the principal input gets —
          ;; type annotations stripped first, then whitespace. The two
          ;; calls below are the same pair, in the same order, that the
          ;; principal input takes at this file's other four entry
          ;; points; the rule lives there and this hands it to FN,
          ;; which must not know what a stylesheet is.
          ;; One document pool per transformation: the same URI answers
          ;; with the same node throughout it (F&O 3.1 §9.1.1).
          (cl-xml-vocabularies/fn::*retrieved-documents* (make-hash-table :test 'equal))
          ;; …and one for the parses xsl:source-document and xsl:merge-source
          ;; read past fn:doc's validation (%INSTRUCTION-READ-DOCUMENT, internal record of 2026-12-06)
          (*instruction-read-documents* (make-hash-table :test 'equal))
          ;; …and one set of the resources its xsl:result-document
          ;; instructions write, which a read and a second write are
          ;; refused against (XSLT 3.0 §25.2: XTDE1500, XTDE1490; internal record of 2026-11-30)
          (cl-xml-vocabularies/fn::*written-result-uris* (make-hash-table :test 'equal))
          ;; Both read the RUNNING package's declarations, not
          ;; COMPILED's: a library's doc() is stripped by the library's
          ;; xsl:strip-space (§4.4), and the pool files it under that
          ;; package's rules.
          (cl-xml-vocabularies/fn::*source-document-preprocess*
            (lambda (doc)
              (let ((package (preprocessing-package compiled)))
                (strip-source-tree
                 (strip-input-annotations-per-stylesheet doc package)
                 package))))
          (cl-xml-vocabularies/fn::*source-document-scope*
            (lambda ()
              (let ((package (preprocessing-package compiled)))
                (list (xslt-stylesheet-strip-rules package)
                      (xslt-stylesheet-input-type-annotations package))))))
      (cl-xml-vocabularies/fn:with-xpath-context
          (:xslt-stylesheet compiled
           :xslt-source-document (transform-scope-source-root scope)
           :xslt-base-uri (transform-scope-base-uri scope)
           :document-resolver (transform-scope-document-resolver scope)
           :xslt-key-cache (transform-scope-key-cache scope))
        ;; The source document is AVAILABLE by its own URI: F&O 3.1
        ;; §14.6.1's stability makes doc(document-uri(/)) that same node
        ;; (XSLT30TS accessor-008), not a second parse of the file.
        (cl-xml-vocabularies/fn:note-available-document (transform-scope-source-root scope))
        ;; Phase 2: evaluate top-level xsl:variable / xsl:param
        ;; bindings in source order (each sees the ones before it —
        ;; the XSLT spec requires topological ordering), complete the
        ;; scope, and bind the globals-dependent state.
        ;; The accumulator door is open BEFORE phase 2: §18.2.2 makes
        ;; every accumulator applicable to a doc() document and to the
        ;; initial document per the initial mode, and a global
        ;; variable's body may read one (XSLT30TS accumulator-032/090).
        ;; Until 2026-09-03 the hook was bound after the globals, so
        ;; accumulator-after in a global answered "no accumulator
        ;; context (not in an XSLT transformation)" from inside one.
        ;; The hook needs nothing the globals produce — it closes over
        ;; CTX and the scope's caches — and a rule that reads a global
        ;; still being computed is the globals' own circularity,
        ;; XTDE0640.
        (let ((*accumulator-caches*
                (transform-scope-accumulator-caches scope))
              ;; the transform-wide union just bound, by identity: a run-time
              ;; lexical QName resolves in the stamps IN FRONT of it, never in
              ;; it (NAV:RESOLVE-LEXICAL-QNAME-PREFIX; internal record of 2026-12-13). Bound here,
              ;; inside the scaffold's binding, so the globals see it too.
              (nav:*stylesheet-namespace-scope* nav:*static-namespace-bindings*)
              (cl-xml-vocabularies/fn::*accumulator-hook*
                (lambda (name phase node)
                  (accumulator-value name phase node ctx)))
              ;; fn:document's xsd-validation (spec:xslt-40#func-document “fn:document”; X42b)
              (cl-xml-vocabularies/fn::*document-validation-hook*
                (lambda (doc xsd) (%document-validated doc xsd ctx)))
              ;; an F&O 4.0 function first resolved at run time — through
              ;; fn:function-lookup — under XEVAL::*XSLT-PROCESSOR-VERSION*
              ;; :4.0, reported against what the compile already reported
              ;; (X42 item 0)
              (xeval::*xslt-40-function-use-hook*
                (lambda (sym) (%report-run-time-xslt-40-function-use sym compiled))))
          (let ((globals (evaluate-globals compiled (%global-evaluation-context compiled ctx)
                                           parameters)))
            (setf (transform-scope-globals scope) globals
                  (transform-context-vars ctx) globals)
            ;; *XSLT-GLOBAL-VARS* carries the globals to xsl:function
            ;; bodies, which have no caller ctx to inherit them from.
            (let ((*xslt-global-vars* globals)
                  (*package-globals-cache*
                    (transform-scope-package-globals-cache scope))
                  (*identity-copy-memo*
                    (transform-scope-identity-copy-memo scope))
                  (*xsl-number-count-memo*
                    (transform-scope-xsl-number-count-memo scope)))
              ;; The principal's OWN globals, as PACKAGE-GLOBALS would
              ;; compute them: a component homed in the principal (an
              ;; override, via :USING-PACKAGE-ROOT) enters its scope
              ;; through the same door as one homed in a library, and
              ;; must find these rather than evaluate them a second
              ;; time (2026-09-26).
              (when (hash-table-p *package-globals-cache*)
                (setf (gethash compiled *package-globals-cache*) globals))
              ;; the caller told of each result document as it is
              ;; completed (RESULT-DOCUMENT-COMPLETED; internal record of 2026-12-03)
              (call-with-result-completion (transform-scope-on-result-complete scope) thunk))))))))

(defun %implicit-initial-template (compiled resolved-name initial-mode
                                   source-node initial-match-selection-p)
  "The entry point when the caller names none: XSLT 3.0 §2.3.4,
   Call-Template Invocation — \"If no template name is supplied, the
   default template name is xsl:initial-template\" — applies to a
   transformation invoked WITHOUT a value to process. §2.3.3,
   Apply-Templates Invocation, is \"supplying a value to be processed,
   together with an initial mode\": a source document, or an explicit
   initial match selection, IS that invocation, and the templates are
   matched against it. So the well-known name is the entry point only
   when there is no source and no selection (and no initial mode).

   Until 2026-09-03 the name won whenever the stylesheet declared it,
   source or no source, so a template written `match=\"/\"
   name=\"xsl:initial-template\"` with xsl:next-match inside was CALLED
   rather than matched and raised XTDE0560 (XSLT30TS
   accumulator-083..086, the suite's apply-templates convention). The
   `static` set — no sources, 48 magic-named entries — is what the
   default was added for, and it keeps it."
  (and (null initial-mode)
       (null source-node)
       (not initial-match-selection-p)
       (let ((named (xslt-stylesheet-named-templates compiled)))
         (and named (gethash resolved-name named)))
       resolved-name))

(defun %initial-accumulator-decls (compiled start-mode)
  "(values DECLS HOLD-BACK) for the initial mode's use-accumulators —
   the three-way reading INITIAL-SELECTION-ACCUMULATORS documents: no
   declaration or an explicit empty list → none; a list → those; absent
   or #all → every declaration. HOLD-BACK names a non-streamable one
   among them (STREAM-APPLICABLE-ACCUMULATORS)."
  (let* ((policy (gethash start-mode (xslt-stylesheet-modes compiled)))
         (declared (and policy (xslt-mode-policy-use-accumulators policy))))
    (cond ((null declared) (values nil nil))
          ((member declared '(:all :unspecified))
           (stream-applicable-accumulators compiled nil t))
          (t (stream-applicable-accumulators compiled declared nil)))))

(defun %open-initial-stream (compiled start-mode streamed-source)
  "The principal source opened as a STREAM for the initial match
   selection, or NIL where the tree path must read it: the switch off, a
   START-MODE that is not streamable, or one whose use-accumulators
   makes a NON-streamable accumulator applicable (§18.2.9: its rules may
   read the subtree) — that case takes the tree path, COUNTED. The
   streamable accumulators the mode names ride the stream as a tap,
   installed by %RUN-INITIAL-MATCH-SELECTION once the document is open."
  (and *stream-execution*
       ;; opened before CALL-WITH-TRANSFORM-SCOPE binds the fallback
       (not (streaming-fallen-back-p compiled))
       (let ((policy (gethash start-mode (xslt-stylesheet-modes compiled))))
         (and policy (xslt-mode-policy-streamable policy)
              (let ((reason (nth-value 1 (%initial-accumulator-decls compiled start-mode))))
                (or (null reason)
                    (progn (note-stream-degrade reason) nil)))))
       (nav:open-stream-document
        streamed-source
        :base-uri (and (pathnamep streamed-source)
                       (namestring (merge-pathnames streamed-source)))
        :strip-decision (stream-strip-decision compiled)
        :name (and (pathnamep streamed-source)
                   (namestring streamed-source)))))

(defun %open-principal-stream (compiled ctx start-mode streamed-source validation type &optional unit)
  "(values STREAM-DOC FINISH): the principal source opened as a stream
   (%OPEN-INITIAL-STREAM), VALIDATED when VALIDATION is :strict / :lax or a
   TYPE is given — or NIL where the tree path must read it. The validator
   is STREAMED-SOURCE-VALIDATOR's, the one xsl:source-document installs
   (W3d): step X's tap with step K's identity constraints, ahead of every
   other tap, against the imported schemas and *CONFIGURED-SCHEMAS*, with
   the snapshot validator for a whole-document degrade. FINISH, called once
   the templates return, judges what they did not read. XSLT 3.0 §2.12
   Streamed Validation: `the validator should stop the flow of data to the
   transformer, so that the transformer never sees invalid data' — of the
   principal source as of a source document. Until 2026-10-21 (GV) a
   validated principal source had no stream door: the XSLT 3.0 harness
   validated it as a tree and handed the engine that. A validator the hold
   policy refuses (NIL) closes the stream again: the tree path, COUNTED.
   UNIT is the caller's consumer unit (TRANSFORM's STREAMED-SOURCE-UNIT;
   internal record of 2026-10-29 Q-A, internal record of 2026-10-29 S6), handed to the validator."
  (let ((doc (%open-initial-stream compiled start-mode streamed-source)))
    (cond ((null doc) (values nil nil))
          ((not (or (member validation '(:strict :lax)) type)) (values doc nil))
          (t (let ((validator (streamed-source-validator validation type ctx "the principal source" :unit unit)))
               (if validator
                   (progn (note-stream-door :principal-validation)
                          (values doc (funcall validator doc)))
                   (progn (nav:close-stream-document doc)
                          (note-stream-degrade "validated principal source held: an irreversible sink under :all-or-nothing")
                          (values nil nil))))))))

(defun %principal-source-tree (streamed-source compiled ctx validation type)
  "STREAMED-SOURCE (a pathname or XML text) as the tree the templates read
   when it is not streamed: parsed, validated when VALIDATION or TYPE asks
   (%VALIDATED-SOURCE-DOCUMENT, xsl:source-document's tree route: XSLT 3.0
   §25.4.2's document-node validation, the PSVI's emptied whitespace
   discarded, input-type-annotations applied), then stripped. The tree
   route of %OPEN-PRINCIPAL-STREAM, so the engine validates the principal
   source on both routes (GV, 2026-10-21)."
  (strip-source-tree
   (%validated-source-document (if (pathnamep streamed-source)
                                   (nav:parse-file-with-base-uri streamed-source)
                                   (nav:parse-xml streamed-source))
                               validation type ctx "the principal source")
   compiled))

(defun %name-symbol-alist (alist)
  "ALIST of (name-string . value), as the (name-symbol . value) alist a
   template's parameter binding reads — TRANSFORM's template-params /
   tunnel-params for an initial-mode invocation. Its own function to
   keep TRANSFORM under the CC ratchet."
  (loop for (n . v) in alist collect (cons (xeval:name-symbol n) v)))

(defun %close-principal-stream (stream-doc finish)
  "The principal stream's close, whatever happened: its validator's FINISH
   told :CLOSE first (a consumer unit's pending rollback, or the release of
   what it still holds; internal record of 2026-10-29 S6), then STREAM-DOC closed."
  (when finish (funcall finish :close))
  (when stream-doc (nav:close-stream-document stream-doc)))

(defun %run-initial-match-selection (compiled ctx start-mode source-root
                                     initial-match-selection initial-match-selection-p
                                     streamed-source
                                     &optional with-params tunnel-params
                                       source-validation source-type source-unit
                                       source-progress)
  "XSLT 3.0 §2.3.3 @apply-templates-invocation, apply-templates invocation: the value supplied to
   be processed is the INITIAL MATCH SELECTION, and it \"can be any
   sequence of items\" — \"the processing then corresponds to the effect
   of the xsl:apply-templates instruction\", with a focus based on that
   sequence.

   The source document is only the COMMON case of it. §2.3.3 @selection-need-not-be-a-document says an
   API keeping compatibility with earlier versions \"should allow a
   method of invocation in which a singleton node is provided\" — which
   is what TRANSFORM did unconditionally, leaving nowhere to put a
   selection that is not the source root. The XSLT30TS catalog asks for
   one 22 times (<initial-mode name=\"m\" select=\"1 to 5\"/>).

   Tested with INITIAL-MATCH-SELECTION-P rather than for a non-NIL
   value: the empty sequence is a LEGITIMATE selection with a defined
   answer — \"if the initial match selection is an empty sequence, the
   result of the transformation will be empty, since no template rules
   are evaluated\" — and is not the same request as \"no selection
   supplied, use the source document\".

   A STREAMED SOURCE is the selection: a stream-node document when the
   initial mode is streamable (its templates are certified; the doors
   read the children once), a parsed tree otherwise. Closed whatever
   happens, so an error in a template does not leave the producer
   thread blocked. Split out of TRANSFORM 2026-09-09 when the streamed
   arm pushed it over its complexity ceiling.

   SOURCE-VALIDATION (:strict, :lax or NIL) and SOURCE-TYPE are the
   streamed source's validation: on the stream through %OPEN-PRINCIPAL-STREAM's validating
   tap, on the tree through %PRINCIPAL-SOURCE-TREE (GV, 2026-10-21).
   SOURCE-UNIT is the caller's consumer unit on that stream (internal record of 2026-10-29 S6).
   SOURCE-PROGRESS is TRANSFORM's :PROGRESS, a tap on that stream when
   given (INSTALL-PROGRESS-TAP; internal record of 2026-12-03), none otherwise."
  (multiple-value-bind (stream-doc finish)
      (if (and streamed-source (not initial-match-selection-p))
          (%open-principal-stream compiled ctx start-mode streamed-source
                                  source-validation source-type source-unit)
          (values nil nil))
    (unwind-protect
         (let* ((told (and stream-doc source-progress
                           (install-progress-tap stream-doc source-progress nav:*sink*)))
                (items (cond
                         ((and stream-doc (not initial-match-selection-p))
                          (note-stream-door :initial-match-selection)
                          ;; the mode's streamable accumulators ride the
                          ;; stream as a tap (step 4)
                          (let ((decls (%initial-accumulator-decls compiled start-mode)))
                            (when decls
                              (note-stream-door :accumulator-tap)
                              (install-streamed-accumulators stream-doc decls ctx)))
                          (list stream-doc))
                         ((and streamed-source (not initial-match-selection-p))
                          (list (%principal-source-tree streamed-source compiled ctx
                                                        source-validation source-type)))
                         ((not initial-match-selection-p)
                          (list source-root))
                         ;; a supplied selection's documents are
                         ;; preprocessed too (XSLT 3.0 §4.4, mode-1802)
                         ((listp initial-match-selection)
                          (preprocessed-selection initial-match-selection compiled))
                         ((seq:xpath-range-p initial-match-selection)
                          (seq:materialize initial-match-selection))
                         (t (preprocessed-selection (list initial-match-selection) compiled))))
                (size (length items))
                ;; §18.2.2 — see INITIAL-SELECTION-ACCUMULATORS.
                (*initial-selection-accumulators*
                  (initial-selection-accumulators items start-mode compiled)))
           (loop for item in items
                 for pos from 1
                 ;; WITH-PARAMS / TUNNEL-PARAMS, (name-symbol . value)
                 ;; alists: XSLT 3.0 §2.3.3, apply-templates invocation
                 ;; supplies the initial template's parameters too
                 ;; (initial-mode-004, 2026-10-05)
                 do (apply-template-to-node item ctx
                                            :mode start-mode
                                            :position pos :size size
                                            :with-params with-params
                                            :tunnel-params tunnel-params))
           ;; what the templates did not read is still judged
           (when finish (funcall finish))
           ;; the last progress: the run over the source is done
           (when told (funcall told)))
      (%close-principal-stream stream-doc finish))))

;;; ===================================================================
;;; :validation over a caller's sink — a whole-document hold (internal record of 2026-12-03)
;;; ===================================================================
;;;
;;; TRANSFORM's :validation strict / lax judges the principal result. On
;;; the engine's own trees that is a tree it holds; on a CALLER's sink (an
;;; octet sink writing to a stream — the streaming case — a tee, a sink of
;;; the caller's own) there is no tree, and until internal record of 2026-12-03 the validator
;;; was handed the sink itself, after every octet had left: a navigator
;;; condition, never a verdict (internal record of 2026-12-03 S1 C4). No unit smaller than the
;;; document can be validated — a document's validity is known at its end
;;; (XSLT 3.0 §25.4.2 Validating Document Nodes) — so the route is the one
;;; the streamed validation takes under :all-or-nothing, over the whole
;;; result: the caller's sink HELD from before the first event, a shadow
;;; piece tree built beside it, the hold released on a valid verdict and
;;; rolled back on an invalid one (XSLT 3.0 §8.3.1 Recovery of Result
;;; Trees: `the updates are not committed … until' the outcome is known).
;;; Nothing a consumer received is ever retracted, because nothing reaches
;;; it before the verdict. A sink that can be neither held nor discarded
;;; whole is refused before the transformation runs.

(defparameter +transform-error-namespace+ "urn:cl-xml-vocabularies:transform"
  "The namespace of the error codes this engine defines for TRANSFORM's own
   options, outside the standard error namespace — XSLT 3.0 §8.3 Try/Catch:
   `Errors defined by implementers … may use error codes in other
   namespaces'. docs/usage.md names each code.")

(define-condition result-validation-refused (xslt-error cl-xml-vocabularies/fn:xpath-user-error) ()
  (:report (lambda (c s)
             (apply #'format s (simple-condition-format-control c)
                    (simple-condition-format-arguments c))))
  (:documentation "TRANSFORM's :validation strict or lax refused before the
   transformation ran: the principal result's sink can neither hold its
   output until the verdict nor discard it whole. Its code,
   Q{urn:cl-xml-vocabularies:transform}VALIDATION-UNHELD, is carried as an
   XPATH-USER-ERROR's QName, the one channel ERROR-CODE-QNAME and
   ERROR-CODE-NAME read a code outside the standard error namespace by; an
   XSLT-ERROR, so a caller catching those catches it."))

(defun refuse-unheld-validation (sink validation)
  "Signal RESULT-VALIDATION-REFUSED for SINK under VALIDATION."
  (error 'result-validation-refused
         :code (cl-xml-vocabularies/fn:make-xpath-qname
                +transform-error-namespace+ "VALIDATION-UNHELD" "cxv")
         :format-control "Q{~a}VALIDATION-UNHELD — :validation ~(~s~) asks for the principal result to be validated, but its sink, a ~(~a~), can neither hold its output until the verdict (SINK-CHECKPOINT answered NIL) nor discard it whole (SINK-REVERSIBLE-P): refused before the transformation ran, nothing written"
         :format-arguments (list +transform-error-namespace+ validation (type-of sink))))

(defclass principal-validation-tee (nav:tee-sink) ()
  (:documentation "The sink a transformation writes while its principal result,
   bound for a CALLER's sink, is held for :VALIDATION (internal record of 2026-12-03): a tee of
   that sink and a shadow piece builder, the tree the validator judges.
   The events reach both legs, as any tee's do. A question about the
   output's STATE — is content started, which element is open, the top
   level, collecting items, the streamed validator's handlers — is
   answered by the caller's sink, the leg an unvalidated run asks, so the
   run decides with :validation as it decides without it; and the events a
   plain tee leaves to the protocol's defaults (raw and CDATA text, an
   annotation, a document's unparsed entities, an inherit-namespaces=\"no\"
   mark) reach both legs."))

(defun %validation-tee-caller (sink)
  "The caller's leg of a PRINCIPAL-VALIDATION-TEE, the first."
  (first (nav::tee-sinks sink)))

(defmethod nav:%sink-raw-text ((sink principal-validation-tee) string)
  (dolist (s (nav::tee-sinks sink)) (nav:%sink-raw-text s string)))

(defmethod sink-cdata-text ((sink principal-validation-tee) string)
  (dolist (s (nav::tee-sinks sink)) (sink-cdata-text s string)))

(defmethod sink-mark-non-inheriting ((sink principal-validation-tee))
  (dolist (s (nav::tee-sinks sink)) (sink-mark-non-inheriting s)))

(defmethod nav::%sink-annotation ((sink principal-validation-tee) annotation attribute)
  (dolist (s (nav::tee-sinks sink)) (nav::%sink-annotation s annotation attribute)))

(defmethod nav::%sink-carry-unparsed-entities ((sink principal-validation-tee) node)
  (dolist (s (nav::tee-sinks sink)) (nav::%sink-carry-unparsed-entities s node)))

(defmethod nav:%sink-content-started-p ((sink principal-validation-tee))
  (nav:%sink-content-started-p (%validation-tee-caller sink)))

(defmethod nav:%sink-open-element-namespace ((sink principal-validation-tee))
  (nav:%sink-open-element-namespace (%validation-tee-caller sink)))

(defmethod nav:%sink-open-element ((sink principal-validation-tee))
  (nav:%sink-open-element (%validation-tee-caller sink)))

(defmethod nav:sink-top-level-p ((sink principal-validation-tee))
  (nav:sink-top-level-p (%validation-tee-caller sink)))

(defmethod nav:sink-collecting-items-p ((sink principal-validation-tee))
  (nav:sink-collecting-items-p (%validation-tee-caller sink)))

(defmethod nav:sink-violation-handler ((sink principal-validation-tee))
  (nav:sink-violation-handler (%validation-tee-caller sink)))

(defmethod nav:sink-repair-router ((sink principal-validation-tee))
  (nav:sink-repair-router (%validation-tee-caller sink)))

(defclass principal-validation-hold ()
  ((sink :initarg :sink :reader validation-hold-sink
         :documentation "The caller's sink, the principal result's destination.")
   (token :initarg :token :reader validation-hold-token
          :documentation "Its SINK-CHECKPOINT token, or NIL for a reversible sink that cannot checkpoint.")
   (shadow :initarg :shadow :reader validation-hold-shadow
           :documentation "The piece builder the validator judges.")
   (tee :initarg :tee :reader validation-hold-tee
        :documentation "The PRINCIPAL-VALIDATION-TEE the transformation writes."))
  (:documentation "A principal result held for :VALIDATION over a caller's
   sink (internal record of 2026-12-03): opened by OPEN-PRINCIPAL-VALIDATION-HOLD, closed by
   FINISH-PRINCIPAL-VALIDATION-HOLD."))

(defun open-principal-validation-hold (result-sink sink validation)
  "Under VALIDATION strict or lax with RESULT-SINK a CALLER's sink (neither
   :pieces), open a whole-document hold on SINK and answer the
   PRINCIPAL-VALIDATION-HOLD whose tee the transformation is to write; NIL
   otherwise. SINK's SINK-CHECKPOINT opens the hold (an octet sink's holds
   the octets back from its stream; a tee's, when every leg can). A sink
   that cannot checkpoint but keeps everything in the process
   (SINK-REVERSIBLE-P) is judged after the run, its result discarded whole
   on an invalid verdict; one that can do neither is refused HERE, before
   anything runs: RESULT-VALIDATION-REFUSED,
   Q{urn:cl-xml-vocabularies:transform}VALIDATION-UNHELD."
  (when (and (member validation '(:strict :lax))
             (not (eq result-sink :pieces)))
    (let ((token (nav:sink-checkpoint sink)))
      (unless (or token (nav:sink-reversible-p sink))
        (refuse-unheld-validation sink validation))
      (let ((shadow (nav:make-piece-builder)))
        (make-instance 'principal-validation-hold
                       :sink sink :token token :shadow shadow
                       :tee (make-instance 'principal-validation-tee :sinks (list sink shadow)))))))

(defun held-principal-sink (hold sink)
  "The sink the transformation writes: HOLD's tee when its principal is
   held for validation, else SINK."
  (if hold (validation-hold-tee hold) sink))

(defun principal-validation-applies-p (sink secondary-results)
  "Does TRANSFORM's :validation apply to the principal result SINK makes?
   Only to a final result TREE: XSLT 3.0 §25.1 Creating Secondary Results,
   `Any such validation is applied to the document node produced as the
   result of sequence normalization. If sequence normalization does not
   take place (typically because the raw result is delivered to the
   application directly, or because the selected serialization method does
   not involve sequence normalization) then the validation and type
   attributes are ignored.' So not to a RAW principal: a sequence sink's
   items (the json method with build-tree no; :finish :sequence), or the
   JSON text an href-less xsl:result-document registered under \"\"
   (PRINCIPAL-RESULT-OF's first two shapes). Until internal record of 2026-12-03 these were
   handed to the validator, a navigator condition."
  (not (or (typep sink 'nav:sequence-sink)
           (raw-serialized-result-p (gethash "" secondary-results)))))

(defun %replace-held-principal (sink token tree)
  "What SINK holds under TOKEN, the principal result as the run made it, rolled
   back, and TREE, the result as validation gave it, written in its place under
   a new hold, whose token is answered: released by the caller, or rolled back
   if the writing raises, so nothing of either reaches the consumer but the
   whole of TREE. internal record of 2026-12-05 (decision of 2026-12-04)."
  (nav:sink-rollback sink token)
  (let ((again (nav:sink-checkpoint sink)))
    (let ((nav:*sink* sink))
      (nav:sink-copy tree))
    again))

(defun finish-principal-validation-hold (hold finish secondary-results compiled validation)
  "The run has ended: judge HOLD's shadow tree under VALIDATION, as
   TRANSFORM judges a tree principal (VALIDATE-RESULT-OR-FAIL: XTTE1510,
   XTTE1512, XTTE1515, and XTTE1555 for document-level faults alone).
   Valid: the hold is released — everything held goes to the consumer, in
   order — and the caller's sink is the principal result, as
   PRINCIPAL-RESULT-OF answers it. Where validation gave the result values
   (an attribute's or an element's schema normalized value, a default), what
   the sink holds is the result as it was made, and the tree judged is put in
   its place first (%REPLACE-HELD-PRINCIPAL), so the consumer receives what an
   xsl:result-document validation= gives on any sink: XSLT 3.0 §25.4.1.3 The
   Validation Process, `If default values for elements or attributes are
   defined in the schema, the validation process will where necessary create
   new nodes containing these default values.' (internal record of 2026-12-05, decision of 2026-12-04). A
   reversible sink that holds no checkpoint keeps the result as made.
   Invalid, or any other non-local exit: the hold is rolled back, so no octet
   of the result ever left, and the error goes on."
  (let ((sink (validation-hold-sink hold))
        (token (validation-hold-token hold))
        (released nil))
    (unwind-protect
         (progn
           (when (principal-validation-applies-p sink secondary-results)
             (multiple-value-bind (judged given)
                 (validate-result-or-fail (nav:piece-builder-root (validation-hold-shadow hold))
                                          compiled validation "principal result"
                                          :document-level-code "XTTE1555")
               (when (and given token)
                 (setf token (%replace-held-principal sink token judged)))))
           (when token (nav:sink-release sink token))
           (setf released t))
      (unless (or released (null token))
        (nav:sink-rollback sink token)))
    (principal-result-of sink finish secondary-results compiled)))

(defun finish-principal-result (hold sink finish secondary-results compiled validation)
  "The principal result once the body has run: a held one judged, then
   released or rolled back (FINISH-PRINCIPAL-VALIDATION-HOLD), else
   PRINCIPAL-RESULT-OF SINK."
  (if hold
      (finish-principal-validation-hold hold finish secondary-results compiled validation)
      (principal-result-of sink finish secondary-results compiled)))

(defun validate-unheld-principal (hold sink secondary-results result compiled validation)
  "TRANSFORM's :validation, strict or lax, of a principal RESULT no hold judged:
   the engine's own tree (pieces), when it is a tree at all
   (PRINCIPAL-VALIDATION-APPLIES-P). A document node: XTTE1555 for
   document-level faults alone, as at VALIDATE-DOCUMENT-NODE-OR-FAIL. Returns
   the principal result: RESULT with the values validation gives its nodes
   (VALIDATE-RESULT-OR-FAIL; internal record of 2026-12-04), RESULT itself when it is not judged.
   Until internal record of 2026-12-06 an STP tree (xslt-stp's sink, retired) was judged as a piece
   copy and made again of it (%STP-TREE-OF); every unheld tree principal is a
   piece result now."
  (if (not (and (member validation '(:strict :lax))
                (null hold) (principal-validation-applies-p sink secondary-results)))
      result
      (validate-result-or-fail result compiled validation "principal result"
                               :document-level-code "XTTE1555")))

(defun principal-result-of (builder finish secondary-results compiled)
  "The PRINCIPAL result a transform returns, once its body has run.

   Four shapes, first match wins:
   - an `xsl:result-document' with no href under the JSON output method
     registered its raw text under \"\" (EXEC-RESULT-DOCUMENT; XSLT 3.0
     §25.1 — no href names the principal result) — that text IS the
     principal result;
   - the builder is a SEQUENCE SINK (the stylesheet's own output method
     is json with build-tree no): its items serialized by the JSON
     output method under the stylesheet's xsl:output;
   - `:finish :raw' on a piece builder: the piece root itself, records
     unmaterialised — the pipeline exit, consumed as a navigator source
     with no serialise and no reparse;
   - otherwise FINISH-RESULT.
   Split out of TRANSFORM and TRANSFORM-PREPARED on 2026-09-16
   (json-serialization arc) so the two entry points cannot disagree."
  (let ((registered (gethash "" secondary-results)))
    (cond
      ;; `:finish :sequence' on a sequence sink: the RAW items, neither
      ;; serialized nor wrapped — fn:transform's delivery-format `raw'
      ;; (F&O 3.1 §16.3.2), where the result may be a function item.
      ((and (eq finish :sequence) (typep builder 'nav:sequence-sink))
       (nav:item-sink-value builder))
      ((raw-serialized-result-p registered) registered)
      ((typep builder 'nav:sequence-sink)
       (json-raw-result-from-sink builder (xslt-stylesheet-output-spec compiled) compiled))
      ((and (eq finish :raw) (nav:piece-builder-p builder))
       (nav:piece-builder-root builder))
      (t (finish-result builder)))))

(defun %note-principal-output-spec (result)
  "RESULT, noted against *PRINCIPAL-OUTPUT-SPEC-OVERRIDE* when an
   href-less xsl:result-document chose an output definition for the
   principal result during the transform (XSLT 3.0 §25.1) — the choice
   could not be recorded against a tree that did not yet exist. A raw
   serialized result is already its own text; noting it is harmless."
  (when *principal-output-spec-override*
    (note-result-output-spec result *principal-output-spec-override*))
  result)

(defun check-something-to-process (initial-mode source-root initial-match-selection-p
                                   streamed-source)
  "The apply-templates invocation needs an initial match selection:
   - XSLT 3.0 [XTDE0044], \"the invocation of the stylesheet specifies
     an initial mode when no initial match selection is supplied (either
     explicitly, or defaulted to the global context item)\" —
     package-914b/c name a mode and supply no source;
   - §2.3.4: with no source, no selection, no named mode and no template
     name, the invocation is call-template of xsl:initial-template —
     which, reaching the apply-templates branch, does not exist
     (%IMPLICIT-INITIAL-TEMPLATE would have taken it): XTDE0040
     (package-914a, an empty package invoked with nothing)."
  (when (and (null source-root) (not initial-match-selection-p) (null streamed-source))
    (if initial-mode
        (xslt-error "XTDE0044 — an initial mode ~s is named but no initial ~
                     match selection is supplied" initial-mode)
        (xslt-error "XTDE0040 — nothing to process: no source, no initial match ~
                     selection or mode, and no xsl:initial-template"))))

(defun run-xml-version-warned (xml-version source-node)
  "FN::RUN-XML-VERSION at an XSLT door, its XML-VERSION-OVERRULED warning
   (a 1.1 source's declaration winning over an explicit 1.0, decision of 2026-12-08)
   delivered through the processor's warning channel, XSLT-WARNING: into
   *XSL-WARNING-SINK* when one is bound, else a `Warning:' line on
   *ERROR-OUTPUT* — cl-xslt's stderr."
  (handler-bind ((cl-xml-vocabularies/fn::xml-version-overruled
                   (lambda (w)
                     (xslt-warning "~A" w)
                     (muffle-warning w))))
    (cl-xml-vocabularies/fn::run-xml-version xml-version source-node)))

(defun compiled-reading-profile (compiled)
  "The reading profile the compiled stylesheet COMPILED carries (NIL: compiled under none),
   or NIL when there is no COMPILED: what a prepared run keeps (internal record of 2026-12-09)."
  (and compiled (xslt-stylesheet-reading-profile compiled)))

(defun transform (stylesheet-node &optional source-node &rest door-args
                  &key readings parameters base-uri
                  static-parameters template-params tunnel-params
                  initial-template initial-mode
                  (initial-match-selection nil initial-match-selection-p)
                  initial-function function-arguments
                  (result-sink :pieces)
                  (finish :raw)
                  (validation :strip)
                  (enable-dynamic-evaluation *dynamic-evaluation-enabled*)
                  (document-resolver
                    (cl-xml-vocabularies/fn::xpath-runtime-document-resolver
                      cl-xml-vocabularies/fn:*xpath-runtime*))
                  imported-schemas
                  base-output-uri
                  streamed-source
                  streamed-source-validation
                  streamed-source-type
                  streamed-source-unit
                  (build-tree nil)
                  (deliver-results nil)
                  language-version
                  xml-version
                  compiled-stylesheet
                  static-only
                  on-result-complete
                  progress)
  "Transform SOURCE-NODE using the stylesheet rooted at STYLESHEET-NODE.

   COMPILED-STYLESHEET, when supplied, is used as it stands and
   STYLESHEET-NODE may be NIL: the entry fn:transform's package-name
   option needs, since the package library holds compiled packages and
   no source (F&O 3.1 §16.3.2).

   BUILD-TREE :YES asks for a result TREE even when the stylesheet's
   output method would keep the raw sequence (json, build-tree no —
   XSLT 3.0 §25.1 @build-tree-override): the caller's own override of the xsl:output
   declaration, as the test harness needs when a case's assertions are
   XPath over the result and its output method is json (XSLT30TS
   maps-017). NIL leaves the decision to the stylesheet.

   VALIDATION :strict or :lax validates the principal result (the codes of
   XSLT 3.0 §25.4.2 Validating Document Nodes); :preserve and :strip, the
   default, validate nothing. On a CALLER's sink the result is held whole
   until its verdict (OPEN-PRINCIPAL-VALIDATION-HOLD; internal record of 2026-12-03): nothing of an
   invalid result reaches the consumer, a valid one leaves as it would
   unvalidated, and a sink that can be neither held nor discarded whole is
   refused before the run, Q{urn:cl-xml-vocabularies:transform}VALIDATION-UNHELD.

   STREAMED-SOURCE (XSLT 3.0 §2.3.3 @streamed-source with a streamed input; 2026-09-09,
   narrative/streamed-execution): a pathname or XML string that is the
   initial match selection AND nothing else (§2.3.4: the global context
   item cannot be a streamed node — pass SOURCE-NODE NIL). When the
   initial mode is declared streamable and *STREAM-EXECUTION* is on, it
   is READ AS A STREAM — a stream-node document (src/dom/stream-source)
   whose children the templates read once through the doors in
   streamed.lisp; otherwise it is parsed into a tree, the fallback the
   REC requires of every streaming processor. Ignored when an explicit
   INITIAL-MATCH-SELECTION, INITIAL-TEMPLATE or INITIAL-FUNCTION names
   the entry point.
   STREAMED-SOURCE-VALIDATION (:strict, :lax or NIL) and STREAMED-SOURCE-TYPE
   (a schema type, or a (:deferred-schema-type URI LOCAL NIL) marker resolved
   against the imported schemas; or NIL) are its validation, as the caller supplies it: on
   the stream by the validating tap xsl:source-document's streamed read
   installs, on the tree by its tree route (%OPEN-PRINCIPAL-STREAM; GV,
   2026-10-21 — until then a caller had to validate a tree itself and
   could not stream it). STREAMED-SOURCE-UNIT, beside them, is the
   consumer's unit on that stream (internal record of 2026-10-29 Q-A: the caller declares it;
   internal record of 2026-10-29 S6): an element name or predicate, each unit's output held
   from its start to its end and rolled back on a violation inside it
   (STREAMED-SOURCE-VALIDATOR). NIL, today's behaviour.
   IMPORTED-SCHEMAS: schema document pathnames imported on the
   stylesheet's behalf (see COMPILE-STYLESHEET).

   XML-VERSION, \"1.0\" or \"1.1\", is the processor option that makes the
   run's XML version explicit (internal record of 2026-12-08, decision of 2026-12-07): whose Char decides
   fn:codepoints-to-string's FOCH0001 and every XPath text's characters,
   from the static phase on. The run is 1.1 when SOURCE-NODE's document
   declared version=\"1.1\" — even over an explicit \"1.0\", which is then a
   processor warning (XSLT-WARNING; decision of 2026-12-08) — and otherwise
   XML-VERSION, else the binding in force, \"1.0\" (FN::RUN-XML-VERSION). Output is another matter: a 1.1 character
   is written only under an output version of 1.1 (SERE0006 otherwise).

   BASE-OUTPUT-URI (XSLT 3.0 §2.3.1): the absolute URI string the
   principal result is destined for, or NIL when the caller has none —
   what fn:current-output-uri answers on initial invocation and what an
   xsl:result-document href resolves against (§25.3.1 @base-output-uri). The transform
   itself writes nothing there; the caller serialises where it likes.

   INITIAL-MATCH-SELECTION (XSLT 3.0 §2.3.3 @initial-match-selection) is the sequence of items
   templates are applied to, in INITIAL-MODE. Omit it and SOURCE-NODE's
   stripped root is used, which is the traditional invocation and what
   every existing caller gets. Supply it — including as the EMPTY
   sequence, which is why the parameter is detected by its presence
   rather than by being non-NIL — to process any other sequence, atomic
   items included. Ignored when INITIAL-TEMPLATE or INITIAL-FUNCTION
   names a different entry point, since those are the other two of
   the three invocation forms of §2.3 @three-invocation-forms.

   Returns (values result-doc compiled-stylesheet secondary-results).
   SECONDARY-RESULTS is a hash table of href-string → result document
   produced by xsl:result-document calls (empty when the stylesheet
   doesn't use that instruction). Callers using only 2-value
   destructuring continue to work — the third value is ignored.

   PROTOCOL. The XSLT spec separates transformation from serialisation
   (XSLT 2.0 §5 vs §20 / Serialisation 2.0 spec). The transformer
   produces an XDM result tree; `xsl:output` is a set of serialisation
   parameters advisory to the serialiser. This function returns the
   tree; it does not apply `xsl:output`. To produce a string honouring
   `xsl:output`, do one of:

     (serialize-result result-doc
                       (xslt-stylesheet-output-spec compiled)
                       compiled)

   or call TRANSFORM-TO-STRING, which chains the two calls.

   Callers who want the DOM to continue processing (feed it into
   another transform, run XPath against it, embed in a larger tree)
   should use TRANSFORM directly and serialise at the I/O boundary.
   Callers who want a string result should use TRANSFORM-TO-STRING
   (nodes already parsed) or TRANSFORM-STRING (inputs still as
   source text).

   ARGUMENTS. STYLESHEET-NODE and SOURCE-NODE are navigator-polymorphic
   (FXML, CXML-STP, or any archive-xml-package that delegates to a
   main-part). SOURCE-NODE may be OMITTED or NIL — XSLT 3.0 §2.3.2's @source-node-may-be-omitted
   invocation with no context item at all (context-item-enforcement-
   2026-08 stage 1): the transform then runs with an ABSENT context
   item throughout, INITIAL-TEMPLATE is the only sound entry point
   (built-in template matching and INITIAL-MATCH-SELECTION both need
   something to match against), and a template whose declared or
   defaulted xsl:context-item/@use is `required` raises XTTE3090 the
   moment it is entered. PARAMETERS is an alist of (name-string .
   value) for stylesheet xsl:param overrides. BASE-URI is a pathname
   used to resolve relative URIs in fn:document / fn:doc; defaults to
   the source document's base URI, when there is one, or the current
   directory.

   DOCUMENT-RESOLVER is a (URI → document node or NIL) function consulted
   first by fn:doc / fn:document — the hook cl-archive-xpath uses to make
   document() resolve docx parts (styles.xml, numbering.xml) without
   writing to disk. It DEFAULTS to whatever resolver is already bound on
   *xpath-runtime*, so wrapping this call in WITH-ARCHIVE-CONTEXT still
   works (the outer binding is inherited, not clobbered).

   LANGUAGE-VERSION selects the language generation — :3.1 (the
   default) or :4.0. A stylesheet that declares version=\"4.0\" selects
   :4.0 itself, whatever LANGUAGE-VERSION says (David, 2026-10-14: `we'll
   honour the version number in the stylesheet'); one declaring 3.0
   runs under LANGUAGE-VERSION. STYLESHEET-LANGUAGE-VERSION reads the
   stylesheet through XSLT-40-COMPILE-P; CK:LANGUAGE-VERSION-FOR
   combines the two.

   ON-RESULT-COMPLETE, a function of one RESULT-DOCUMENT-COMPLETED (or
   NIL), is called for each result document the moment it is complete:
   each secondary result as its xsl:result-document closes it, the
   principal last, once finished — after an octet sink's last chunk
   (internal record of 2026-12-03, decision of 2026-12-03). PROGRESS, (EVERY FUNCTION) or NIL, calls
   FUNCTION with :NODES, :OCTETS and :FINAL as a STREAMED-SOURCE is read,
   every EVERY nodes and once at the end (INSTALL-PROGRESS-TAP); NIL, the
   default, installs nothing. What either reports is never withdrawn: a
   result is append-only, and a run that fails after output left says so
   only by its error.

   READINGS (internal record of 2026-12-09, decision of 2026-12-06): the reading profile of the run — a
   bundle keyword, a DOM:READING-PROFILE or a plist (DOM:RESOLVE-READINGS);
   NIL, the profile in force. A COMPILED-STYLESHEET runs under the profile it
   was compiled under, and another asked for is refused (READINGS-DIFFER)."
  (nav:enter-readings (readings transform
                                :prepared compiled-stylesheet
                                :carried (compiled-reading-profile compiled-stylesheet))
                      (apply #'transform stylesheet-node source-node door-args))
  (let* (;; THE DOOR (internal record of 2026-11-19): a foreign node the caller hands in — the
         ;; stylesheet, the source, a parameter's or an initial selection's
         ;; value — admitted, copied once into a piece tree, so the
         ;; evaluator holds only the engine's nodes (NAV:ADMIT-NODE)
         (stylesheet-node (nav:admit-node stylesheet-node))
         (source-node (nav:admit-node source-node))
         ;; THE RUN'S XML VERSION (internal record of 2026-12-08, decision of 2026-12-07): 1.1 when the
         ;; source declares it, over an explicit 1.0 with a warning (decision
         ;; 1930), else XML-VERSION when the caller gives one, else the
         ;; binding in force ("1.0") — for the whole run, the static phase
         ;; included; never the xsl:output version (FN::RUN-XML-VERSION)
         (cl-xml-vocabularies/fn::*xml-character-version*
           (run-xml-version-warned xml-version source-node))
         (parameters (nav:admit-bindings parameters))
         (template-params (nav:admit-bindings template-params))
         (tunnel-params (nav:admit-bindings tunnel-params))
         (initial-match-selection (nav:admit-value initial-match-selection))
         (function-arguments (mapcar #'nav:admit-value function-arguments))
         ;; the host's language, before the stylesheet's is read: what a
         ;; region below 4.0 compiles in (ELEMENT-LANGUAGE-VERSION, internal record of 2026-12-04)
         (*xslt-host-language-version* (ck:language-version-for language-version))
         (ck:*language-version*
           (ck:language-version-for language-version
                                    (stylesheet-language-version
                                     (or compiled-stylesheet stylesheet-node))))
         (resolved-base
           (or base-uri
               (stylesheet-module-pathname stylesheet-node)
               (make-pathname :defaults (host:default-directory)
                              :name nil :type nil)))
         ;; Pass base-uri into compile so xsl:include / xsl:import
         ;; resolve relative hrefs against the stylesheet's directory.
         (compiled (or compiled-stylesheet
                       (compile-stylesheet stylesheet-node :imported-schemas imported-schemas
                                           :base-uri resolved-base
                                           :static-parameters static-parameters)))
         ;; STATIC-ONLY: the static phase and nothing after it — no
         ;; source is read, no mode resolved, nothing evaluated. XSLT
         ;; 3.0 §2.11 requires a static error to be raised whether or
         ;; not the construct is ever evaluated, so a case that expects
         ;; only static errors is decided HERE (the harness's check-only
         ;; mode; narrative/static-analysis-layer-2026-10). The checks
         ;; are those a full run makes before evaluating: compilation,
         ;; then CHECK-PACKAGE-EXECUTABLE, below at its usual place.
         ;; Returns (values NIL COMPILED NIL NIL).
         (static-only-exit
           (when static-only
             (check-package-executable compiled)
             (return-from transform (values nil compiled nil nil))))
         (source-root (strip-source-tree (strip-input-annotations-per-stylesheet source-node compiled) compiled))
         (builder (etypecase result-sink
                    ;; :pieces is the default and the engine's own tree.
                    ;; ANY OTHER OBJECT the sink protocol has methods for
                    ;; is a sink the caller built — an octet sink writing
                    ;; to an HTTP stream, a tee of that and a piece
                    ;; builder, an experiment — and is bound as nav:*sink*
                    ;; for the transform. This is the door the sink
                    ;; protocol exists for. Anything else, :tree among it
                    ;; (the cxml-stp result builder, retired by internal record of 2026-12-06),
                    ;; is refused by name (CALLER-RESULT-SINK).
                    ;; The JSON output method with build-tree no (XSLT
                    ;; 3.0 §25.1 @json-build-tree-default) keeps the RAW
                    ;; sequence: a sequence sink instead of a tree
                    ;; (json-serialization arc, 2026-09-16).
                    ((eql :pieces) (if (and (not (eq build-tree :yes))
                                            (json-raw-output-p (xslt-stylesheet-output-spec compiled)))
                                       (nav:make-sequence-sink)
                                       (nav:make-piece-builder)))
                    (t (caller-result-sink result-sink))))
         ;; :VALIDATION strict / lax over a CALLER's sink: the result held
         ;; whole until its verdict, the run writing a tee of the sink and
         ;; a shadow tree — or refused here, before anything runs
         ;; (OPEN-PRINCIPAL-VALIDATION-HOLD; internal record of 2026-12-03)
         (validation-hold (open-principal-validation-hold result-sink builder validation))
         (builder (held-principal-sink validation-hold builder))
         (secondary-results (make-hash-table :test 'equal))
         ;; An href-less xsl:result-document's choice of output
         ;; definition for the principal result (XSLT 3.0 §25.1 @principal-output-definition),
         ;; noted against the tree once it exists — see
         ;; %NOTE-PRINCIPAL-OUTPUT-SPEC.
         (*principal-output-spec-override* nil)
         ;; XTDE1490's principal-URI bookkeeping (%CLAIM-PRINCIPAL-URI)
         (*principal-uri-claim* (make-principal-uri-claim builder))
         (start-mode (resolve-initial-mode initial-mode compiled))
         ;; Set only by the initial-function path; see below.
         (raw-result nil)
         (ctx (make-transform-context
                :stylesheet compiled
                ;; Never rebound; resolves an xsl:override rule's
                ;; :USING-PACKAGE-ROOT home marker at runtime.
                :principal-stylesheet compiled
                :context-node source-root
                :position 1
                :size 1
                :mode start-mode
                ;; Pre-allocate so xsl:result-document writes into
                ;; the same hash table the caller will receive,
                ;; regardless of how many nested copy-transform-
                ;; context calls intervene.
                :result-documents secondary-results)))
    (check-package-executable compiled)
    ;; xsl:global-context-item: TYPE check against whatever source
    ;; document IS supplied (XTTE0590, glob-cxt-item-002); guarded on
    ;; SOURCE-ROOT so a genuinely source-less invocation (SOURCE-NODE
    ;; now optional — context-item-enforcement-2026-08 stage 1, was
    ;; the residual named here until then) skips it correctly, XTDE3086
    ;; (the W3C test suite's code, glob-cxt-item-012's; the Recommendation
    ;; names none) is not a check ANY caller of this function
    ;; needs to make, and the use="absent"-but-a-document-was-supplied
    ;; case (-003) is unaffected — this check runs whenever a document
    ;; WAS given, exactly as before.
    ;; The TYPE check itself moved into MAKE-TRANSFORM-SCOPE-FOR on
    ;; 2026-09-10, so TRANSFORM-PREPARED gets it too (it did not).
    ;; The transform scope — everything this transformation
    ;; establishes dynamically — as a constructed value, with the
    ;; two-phase binding (scaffold -> globals -> complete) centralised
    ;; in CALL-WITH-TRANSFORM-SCOPE so this entry point cannot drift
    ;; from TRANSFORM-PREPARED again (see the transform-scope section
    ;; comment for the two measured driftings that motivated this).
    (let ((scope (make-transform-scope-for compiled builder
                   :source-root source-root
                   :base-uri resolved-base
                   :document-resolver document-resolver
                   :enable-dynamic-evaluation enable-dynamic-evaluation
                   :on-result-complete on-result-complete))
          ;; §25.3.1 @current-output-uri-initially: the current output URI is the base output URI on
          ;; initial invocation of a stylesheet component; the globals
          ;; (evaluated inside the scope) and every function / dynamic
          ;; call / pattern clear it at their own doors.
          (cl-xml-vocabularies/fn::*base-output-uri* base-output-uri)
          (cl-xml-vocabularies/fn::*current-output-uri* base-output-uri))
      (call-with-transform-scope scope ctx parameters
        (lambda ()
          ;; XSLT 3.0 §2.3.2 @initial-template-entry: an INITIAL-TEMPLATE name starts the
          ;; transform at that named template (same focus: context
          ;; item = the source root) instead of the root match.
          ;; Synthesizing a :call-template reuses the whole named-
          ;; template machinery — param defaults, depth gate.
          ;; (2026-08-06: the XSLT30TS catalog's <initial-template
          ;; name='main'/> invocation — the higher-order-functions
          ;; set is written entirely in that style.)
          ;; XSLT 3.0 §2.3 @default-entry-point: when the caller names no entry point and
          ;; the stylesheet declares a template called
          ;; `xsl:initial-template`, THAT is the default entry point.
          ;; Without it such a stylesheet ran the built-in rules over
          ;; the source and produced nothing — 30 of the 33 stylesheets
          ;; in the XSLT30TS `static` set are written this way, which is
          ;; why that set sat at 1 pass / 47 fail while every piece it
          ;; exercises worked in isolation.
          ;; The well-known name is always IN THE XSL NAMESPACE — not a
          ;; user prefix to resolve, a fixed identifier the REC spells
          ;; with the `xsl:` prefix by convention. Compared against the
          ;; RESOLVED form because COMPILE-TEMPLATE resolves every
          ;; @name (including this one) to `Q{uri}local` before filing
          ;; it in NAMED — a literal `"xsl:initial-template"` lookup
          ;; stopped matching the day that started, silently falling
          ;; through to the built-in-rules default entry point instead
          ;; (package-001b/002/100/101: caught only because 001b's own
          ;; template is PRIVATE and expects XTDE0040 for being run at
          ;; all — running the WRONG entry point produced empty output
          ;; and no error, so the assertion "expected error" is what
          ;; caught this, not a content mismatch).
          (let* ((resolved-initial-template-name
                   ;; INTERNED (phase B): this is looked up in the
                   ;; named-template table, which is keyed by identity,
                   ;; and returned as the initial-template value that
                   ;; the entry-point visibility check keys with. As a
                   ;; raw string it matched nothing, so the implicit
                   ;; `xsl:initial-template` entry point silently
                   ;; stopped being found.
                   (cl-xml-vocabularies/eqname:name-symbol
                     (format nil "Q{~a}initial-template" +xsl-namespace+)))
                 ;; A CALLER-SUPPLIED name is resolved too, the same
                 ;; direction as LOOKUP-FUNCTION-BY-EXPANDED-NAME
                 ;; resolves INITIAL-FUNCTION: the caller's prefix is
                 ;; only meaningful against the STYLESHEET's own
                 ;; bindings (a caller outside the document has no
                 ;; bindings of its own to mean anything by), so NAMED
                 ;; — keyed by RESOLVE-COMPONENT-NAME's `Q{uri}local`
                 ;; — has to be met on that ground. `xsl:initial-
                 ;; template` is the one exception: the XSLT30TS
                 ;; catalog's own `<initial-template
                 ;; name="xsl:initial-template"/>` convention (override-
                 ;; f-017 and others) spells the WELL-KNOWN name with
                 ;; the REC's own `xsl:` prefix regardless of what
                 ;; prefix the target stylesheet actually bound the
                 ;; XSLT namespace to — a fixed identifier, not a real
                 ;; document-scoped lookup, exactly like `xml:` needs
                 ;; no xmlns declaration to mean what it means.
                 (initial-template
                   (or (and initial-template
                            ;; CANONICAL-COMPONENT-NAME, the same
                            ;; normalisation NORMALIZE-INITIAL-MODE
                            ;; does for a caller-supplied mode: the
                            ;; named-template table is keyed by
                            ;; RESOLVE-COMPONENT-NAME, which spells an
                            ;; unprefixed name `Q{}local`, so a caller
                            ;; passing "main" must be asking for
                            ;; `Q{}main`. The Q{}-shaped arms below are
                            ;; already canonical and pass through
                            ;; unchanged.
                            (cl-xml-vocabularies/eqname:name-symbol
                             (cond
                              ((equal initial-template "xsl:initial-template")
                               resolved-initial-template-name)
                              ((position #\: initial-template)
                               (multiple-value-bind (uri local)
                                   (expanded-function-name
                                     initial-template
                                     (xslt-stylesheet-static-namespaces compiled))
                                 (if (and uri (plusp (length uri)))
                                     (format nil "Q{~a}~a" uri local)
                                     initial-template)))
                              (t initial-template))))
                       (%implicit-initial-template
                        compiled resolved-initial-template-name
                        initial-mode source-node
                        ;; a STREAMED-SOURCE is an initial match selection
                        ;; too: templates are applied to it, the well-known
                        ;; named entry point is not taken
                        (or initial-match-selection-p (and streamed-source t))))))
          (cond
            ;; XSLT 3.0 §2.3 @invocation-by-template-or-function: the transformation may be invoked by
            ;; CALLING A FUNCTION, with the arguments supplied by the
            ;; caller and the function's result as the whole result.
            ;; The function must be PUBLIC — a private one is not a
            ;; component the outside world can name (XTDE0041).
            (initial-function
             (let* ((fns (xslt-stylesheet-user-functions compiled))
                    (fn (lookup-function-by-expanded-name
                         initial-function compiled (length function-arguments))))
               (declare (ignorable fns))
               (unless (and fn
                            (= (length (xslt-function-params fn))
                               (length function-arguments))
                            ;; public OR final: `final` is visible
                            ;; outside the package and merely not
                            ;; overridable (§3.5.1), so it is just as
                            ;; nameable from outside as public is.
                            ;; The function's visibility IN ITS PACKAGE
                            ;; (%TARGET-FUNCTION-VISIBILITY): an explicit
                            ;; package's resolved table, xsl:expose
                            ;; applied (XSLT 3.0 §3.5.3.1 Visibility of
                            ;; Components); an implicit package's declared
                            ;; attribute, else private (XSLT 3.0 §3.5
                            ;; Packages exposes its modes and templates
                            ;; only). Until internal record of 2026-12-06 the declared
                            ;; attribute alone, so a function xsl:expose
                            ;; made public was XTDE0041 and one it made
                            ;; private ran (decision of 2026-12-06).
                            (member (%target-function-visibility fn compiled)
                                    '(:public :final)))
                 (xslt-error
                  "XTDE0041 — no public function ~A with ~D argument~:P"
                  initial-function (length function-arguments)))
               ;; The result of the transformation IS the function's
               ;; result (§2.3 @raw-result-may-be-atomic), which may be a sequence of ATOMIC
               ;; items — `raw', in the spec's word. It is also emitted
               ;; into the tree so a caller that wants a document gets
               ;; one, but the raw sequence is returned alongside:
               ;; flattened into a tree, `2` and `"2"` are the same
               ;; text node, and the conformance suite asks which it
               ;; was (assert-type xs:integer).
               (let ((value (apply #'apply-user-xsl-function fn
                                   function-arguments)))
                 (setf raw-result value)
                 (emit-result-sequence
                  builder
                  (cl-xml-vocabularies/eval::flatten-xpath-sequence value)))))
            (initial-template
             ;; entry-point-p T: see exec-call-template's docstring —
             ;; this ONE call site is the reason that fourth IR slot
             ;; exists, distinguishing the stylesheet INVOCATION's
             ;; XTDE0040/XTDE0700 from an ordinary xsl:call-template's
             ;; XTSE0650/XTSE0690 for the identical two failures.
             (exec-call-template
              ;; TEMPLATE-PARAMS / TUNNEL-PARAMS (alists of name . value,
              ;; fn:transform's options of those names, F&O 3.1 §16.3.2)
              ;; become the call's with-params, already evaluated
              (list :call-template initial-template
                    (append (loop for (n . v) in template-params collect (list n (list :value v) nil))
                            (loop for (n . v) in tunnel-params collect (list n (list :value v) t)))
                    t)
              ctx))
              ;; XSLT 3.0 §2.3.2 @initial-function-entry: the invocation may also name the
              ;; INITIAL MODE, which is how a stylesheet with several
              ;; modes and no unnamed one is entered at all. Without
              ;; it the transform always started in :default, matched
              ;; nothing, and produced an empty result that looked
              ;; like a template-matching bug.
            (t
             (check-initial-mode-eligible start-mode initial-mode compiled)
             (check-something-to-process initial-mode source-root
                                         initial-match-selection-p streamed-source)
             ;; XSLT 3.0 §2.3.3 @apply-templates-entry, apply-templates invocation: the value
             ;; supplied to be processed is the INITIAL MATCH
             ;; SELECTION, and it "can be any sequence of items" —
             ;; "the processing then corresponds to the effect of the
             ;; xsl:apply-templates instruction", with a focus based
             ;; on that sequence.
             ;;
             ;; The source document is only the COMMON case of it.
             ;; §2.3.3 @api-compatibility says an API keeping compatibility with earlier
             ;; versions "should allow a method of invocation in which
             ;; a singleton node is provided" — which is what this
             ;; function did unconditionally, leaving nowhere to put a
             ;; selection that is not the source root. The XSLT30TS
             ;; catalog asks for one 22 times
             ;; (<initial-mode name="m" select="1 to 5"/>).
             ;;
             ;; Tested with INITIAL-MATCH-SELECTION-P rather than for
             ;; a non-NIL value: the empty sequence is a LEGITIMATE
             ;; selection with a defined answer — "if the initial
             ;; match selection is an empty sequence, the result of
             ;; the transformation will be empty, since no template
             ;; rules are evaluated" — and is not the same request as
             ;; "no selection supplied, use the source document".
             ;; the selection and its processing — the source root, an
             ;; explicit selection, or a STREAMED source — live in
             ;; %RUN-INITIAL-MATCH-SELECTION (its docstring has §2.3.3 @delegated-here).
             ;; The principal source is the HOST's door: a refused external
             ;; identifier in it (pulled from the stream by the templates, or
             ;; met by the tree route's parse) is err:FODC0016, an ERROR,
             ;; unless an engine door handles it first — it escaped as the
             ;; bare SERIOUS-CONDITION (internal record of 2026-11-22, decision of 2026-11-21)
             (nav:call-with-refusal-as-error
              "the principal source"
              (lambda ()
                (%run-initial-match-selection compiled ctx start-mode source-root
                                              initial-match-selection
                                              initial-match-selection-p
                                              streamed-source
                                              (%name-symbol-alist template-params)
                                              (%name-symbol-alist tunnel-params)
                                              streamed-source-validation
                                              streamed-source-type
                                              streamed-source-unit
                                              progress))))))
          ;; Secondary value: the compiled stylesheet, so callers (the
          ;; test harness, mainly) can consult the xsl:output spec when
          ;; serialising. Tertiary value: the result-documents registry
          ;; for any xsl:result-document calls (empty hash table when
          ;; the stylesheet didn't use the instruction).
          (let ((result (%note-principal-output-spec
                         (progn (principal-uri-check-after)
                                ;; a held one judged, then released or
                                ;; rolled back (internal record of 2026-12-03); any other
                                ;; judged here, :validation (schema-aware
                                ;; slice 3), before its output definition
                                ;; is noted against the tree it becomes
                                ;; (internal record of 2026-12-04). On the raw-piece exit the
                                ;; annotations persist in the type column
                                ;; — the PSVI rides the pipeline.
                                (validate-unheld-principal
                                 validation-hold builder secondary-results
                                 (finish-principal-result validation-hold builder finish
                                                          secondary-results compiled validation)
                                 compiled validation)))))
            ;; DELIVER-RESULTS: the secondary results written to their
            ;; absolutized hrefs (XSLT 3.0 §25.1 @absolutized-hrefs; result-delivery.lisp)
            ;; — after the principal is validated, so nothing is
            ;; written by a transform that then fails. The registry is
            ;; still returned.
            (when deliver-results
              (deliver-result-documents secondary-results compiled
                                        :base-output-uri base-output-uri))
            ;; the principal result finished — an octet sink's last chunk
            ;; written (FINISH-RESULT): its completion (internal record of 2026-12-03)
            (signal-result-completed "" result compiled)
            ;; AND BACK (internal record of 2026-11-19): the caller receives its own nodes —
            ;; a raw principal result's or an initial function's node of
            ;; an admitted source as its FOREIGN-ORIGIN (NAV:ORIGIN-VALUE);
            ;; a tree the transform made passes as itself
            (values (nav:origin-value result)
                    compiled
                    secondary-results
                    (nav:origin-value raw-result))))))))

(defun uri-to-module-pathname (uri)
  "A stylesheet module's `file:...` URI or plain path as the PATHNAME
   of the module itself — the static base URI is the module's URI, not
   its directory (XSLT30TS accessor-030: static-base-uri() ends with
   `accessor-030.xsl'). Relative references merge against it exactly as
   against its directory. A `file:' URI is read as one (RFC 8089 through
   FN::PARSE-FILE-URI: file:///p, file://localhost/p and file:/p, with
   its escapes decoded); a plain path is taken as it is — a document's
   own base is held raw (`…/sp ace/m.xsl'), and decoding it would rename
   a directory literally called `pct%41dir'."
  (if (and (>= (length uri) 5) (string-equal uri "file:" :end1 5))
      (cl-xml-vocabularies/fn::parse-file-uri uri)
      (pathname uri)))

(defun uri-to-pathname (uri)
  "Convert a `file:...` URI or plain path string to a pathname
   pointing at its directory (for fn:document relative resolution)."
  (make-pathname :defaults (uri-to-module-pathname uri) :name nil :type nil))

(defun module-base-directory (base)
  "The DIRECTORY a module reference's href merges against, from BASE — a
   pathname (its directory), or a URI string read by URI-TO-PATHNAME (a
   `file:' URI as RFC 8089 through FN::PARSE-FILE-URI, a plain path as it
   is). THE ONE READING the compiler's principal base
   (%COMPILE-STYLESHEET) and the static walk's (%STATIC-MODULE-ROOT) share:
   XSLT 3.0 §3.11.1, the href is \"resolved relative to the base URI of the
   xsl:include element\", so a base given as a file: URI names the same
   directory as its path. Until 2026-10-08 the compiler kept a string base
   raw, so `file:/…/main.xsl' merged as a path whose first directory was
   `file:' and every xsl:include and xsl:import under it was XTSE0165
   (afl-lead E3), while the static walk, which read it here, found the
   module.

   An ARCHIVE PART's URI (ARCHIVE-MODULE-REFERENCE-P) is kept as it is: a
   reference under it merges inside the archive, through the handler
   registered for its scheme (%MODULE-REFERENCE-PATHNAME; internal record of 2026-11-19). Read
   as a path, `archive:///a.zip!x.xsl' named a directory `archive:/…'."
  (cond ((pathnamep base)
         (make-pathname :defaults base :name nil :type nil :version nil))
        ((archive-module-reference-p base) base)
        (t (uri-to-pathname base))))

(defvar *globals-in-progress* '()
  "Global variables whose initialisers are currently being evaluated.

   The STATIC dependency order (ORDER-GLOBALS-BY-DEPENDENCY) reads
   initialiser IR, and a cycle does not have to go through one:

     <xsl:param name=\"p\"><xsl:apply-templates …/></xsl:param>
     <xsl:template match=\"param[@id=$p]\">…</xsl:template>

   evaluating $p dispatches templates, and a template's MATCH pattern
   reads $p. No scan of the initialiser can see that; the evaluation
   itself can. A global not yet bound is unbound, so a read of one
   that is IN PROGRESS arrives as `unbound variable: $p` — the same
   message a genuine typo produces, which is why nine conformance
   cases asking for XTDE0640 were answered with XPST0008.

   Recursion through an inline function bound to a global —
   `function($x){ $gcd(…) }` — never trips this either, but not
   because it is legal: §9.9 puts the global out of scope within its
   own declaration, and %GLOBAL-SELF-REFERENCE-P refuses it statically
   (XPST0008) before any evaluation (2026-09-03; XSLT30TS
   higher-order-functions-070 says so in as many words).")

(defvar *cycle-exempt-globals* '()
  "Bound per transform; see CYCLE-EXEMPT-GLOBAL-NAMES.")

(defun translate-global-cycle (condition name)
  "Re-raise an unbound-variable error as XTDE0640 when the variable it
   names is a global whose own evaluation is underway."
  (let ((text (princ-to-string condition)))
    (dolist (in-progress *globals-in-progress*)
      (when (and (search "unbound variable" text)
                 ;; IN-PROGRESS is an interned name (phase B); the
                 ;; unbound-variable message prints the reference with
                 ;; ~A, i.e. the symbol's NAME, so match on that. This
                 ;; is text-matching either way — it reads the
                 ;; evaluator's own message — and matching the local
                 ;; name is exactly as loose as the string form was.
                 (search (concatenate 'string "$"
                                      (if (symbolp in-progress)
                                          (symbol-name in-progress)
                                          in-progress))
                         text)
                 (not (member in-progress *cycle-exempt-globals*
                              :test #'equal)))
        (xslt-error "XTDE0640 — circular definition: $~A is read while ~
                     it is still being evaluated~@[ (from $~A)~]"
                    in-progress (unless (equal in-progress name) name))))))

(defun %assoc-name (name alist)
  "ASSOC over an alist whose keys are STRINGS written outside the
   compiler, against NAME, which is the interned symbol the IR carries
   (phase B).

   Two such alists reach the globals evaluator: the caller's
   `:parameters` and a stylesheet's static parameters. Neither can be
   interned at its source — one is the public API's, one is parsed
   before the resolvers run — so the key side is interned per lookup.
   The lists are a handful of entries, and this makes `x`, `Q{}x` and
   the symbol one lookup, which STRING= could not do."
  (find name alist
        :key (lambda (cell) (cl-xml-vocabularies/eqname:name-symbol (car cell)))
        :test #'eq))

(defun %ir-bound-name (n)
  "A binding form's name as the interned variable name: `(:fn-param
   \"$x\" …)` carries the lexer's `$`, a let/for binding does not."
  (let ((s (if (and (stringp n) (plusp (length n)) (char= (char n 0) #\$))
               (subseq n 1)
               n)))
    (if (stringp s) (xeval:name-symbol s) s)))

(defun catch-variable-locals (&optional xslt-40-p)
  "The local names of the variables an xsl:catch clause declares, each in the
   standard error namespace (CL-XML-VOCABULARIES/FN:+XQT-ERRORS-URI+): XSLT 3.0's
   six, and with XSLT-40-P XSLT 4.0's three more. spec:xslt-30#try-catch
   “Try/Catch”: `Within the select expression, or within the sequence constructor
   contained by the xsl:catch element, a number of variables are implicitly
   declared, giving information about the error that occurred. These are
   lexically scoped to the xsl:catch element. These variables are all in the
   standard error namespace', its table naming six: err:code, err:description,
   err:value, err:module, err:line-number, err:column-number. spec:xslt-40#try-catch
   “Try/Catch”: `New variables err:stack-trace, err:additional, and err:map are
   available within an xsl:catch clause.'

   XSLT-40-P is COMPILE-XSL-TRY's answer at the xsl:catch, asked once and
   carried in the clause, `(:catch patterns body :xslt-40)', to the static
   check (CATCH-VARIABLE-NAMES, %JUDGE-ERR-VARIABLE-REFERENCE) and to
   RUN-MATCHING-CATCH (CATCH-VARIABLE-VALUES): ONE answer, so what is declared is
   what is bound (internal record of 2026-12-07, decision of 2026-12-07). That answer is the processor's
   level, as for the F&O 4.0 functions: at the 4.0 level a catch of any version
   declares the nine, spec:xslt-40#backwards-3.0 “XSLT 3.0 Compatibility Mode”,
   a lower version's use warned (%XSLT-PROCESSOR-ADMITS-40-CATCH-VARIABLES-P;
   decision of 2026-12-07(a), internal record of 2026-12-07, which unbooked try-044, -045 and -046); at the
   3.0 level, the six.
   `$err:code' and `$Q{http://www.w3.org/2005/xqt-errors}code' are one variable
   (internal record of 2026-12-07, decision of 2026-12-07)."
  (if xslt-40-p
      '("code" "description" "value" "module" "line-number" "column-number"
        "stack-trace" "additional" "map")
      '("code" "description" "value" "module" "line-number" "column-number")))

(defun catch-variable-names (&optional xslt-40-p)
  "The variables an xsl:catch clause declares (CATCH-VARIABLE-LOCALS, with
   XSLT-40-P as the clause carries it) as the interned names a `$Q{uri}local'
   reference carries in the IR — the symbol that IS the expanded name
   (XEVAL:NAME-SYMBOL), the one RUN-MATCHING-CATCH binds."
  (mapcar (lambda (local)
            (xeval:name-symbol (format nil "Q{~a}~a" cl-xml-vocabularies/fn:+xqt-errors-uri+ local)))
          (catch-variable-locals xslt-40-p)))

(defun %selfref-p (x name shadow)
  "Is X a reference `(:variable name)` to NAME that no binding in
   SHADOW hides? (A declaration `(:variable name source as)` has more
   elements and is not a reference — the same discrimination
   IR-GLOBAL-REFERENCES writes down.)"
  (and (consp x) (eq (car x) :variable)
       (or (stringp (second x)) (symbolp (second x)))
       (null (cddr x))
       (let ((ref (xeval:name-symbol (second x))))
         (and (eq ref name) (not (member ref shadow :test #'eq))))))

(defun %selfref-in-try-p (x name shadow)
  "%SELFREF-IN-FORM-P for X, a form whose head is :TRY. XSLT's xsl:try is
   `(:try body catches rollback-p)', each catch `(:catch patterns body [:xslt-40])':
   xsl:catch's variables are declared over its body alone, by expanded name
   (CATCH-VARIABLE-NAMES; internal record of 2026-12-07, decision of 2026-12-07), XSLT 4.0's three too
   where the clause carries :xslt-40 (internal record of 2026-12-07, decision of 2026-12-07), and the try's own body is
   outside their scope — spec:xslt-30#try-catch “Try/Catch”: `These are lexically
   scoped to the xsl:catch element.' Any other :TRY shape is walked as a body,
   as it was."
  (if (and (consp (cdr x)) (listp (third x))
           (every (lambda (c) (and (consp c) (eq (car c) :catch))) (third x)))
      (or (%selfref-in-form-p (second x) name shadow)
          (some (lambda (c)
                  (%selfref-in-form-p (third c) name
                                      (append (catch-variable-names (eq (fourth c) :xslt-40))
                                              shadow)))
                (third x)))
      (%selfref-in-body-p x name shadow)))

(defun %selfref-in-form-p (x name shadow)
  "One IR form: a reference, a binding form that shadows, or a list
   walked as a body. A compiled pattern embedded in the IR is walked
   through the IR it was compiled from (PATTERN-STATIC-IR), in the
   shadows where it stands."
  (cond
    ((not (consp x))
     (let ((ir (pattern-static-ir x)))
       (and ir (%selfref-in-form-p ir name shadow))))
    ((%selfref-p x name shadow) t)
    ;; (:inline-fn params return-type body): params shadow the body
    ((eq (car x) :inline-fn)
     (%selfref-in-form-p (fourth x) name
                         (append (mapcar (lambda (p) (%ir-bound-name (second p))) (second x))
                                 shadow)))
    ;; (:let|:for|:some|:every bindings body): each binding's expression
    ;; sees the shadows so far; its name shadows what follows, and the body
    ((member (car x) '(:let :for :some :every))
     (let ((sh shadow))
       (or (dolist (b (second x) nil)
             (when (%selfref-in-form-p (third b) name sh) (return t))
             (push (%ir-bound-name (second b)) sh))
           (%selfref-in-form-p (third x) name sh))))
    ;; (:map-ctor (KEY . VALUE) …): each entry is a DOTTED pair, so a
    ;; value `(:inline-fn …)' reads as the entry list's own tail — walked
    ;; as a body it would lose its binder (higher-order-functions-075)
    ((eq (car x) :map-ctor)
     (loop for e in (cdr x)
             thereis (and (consp e)
                          (or (%selfref-in-form-p (car e) name shadow)
                              (%selfref-in-form-p (cdr e) name shadow)))))
    ;; (:for-each-group select :split-when test …): $group and $next are
    ;; implicitly declared for the test alone (SPLIT-WHEN-ATTRIBUTE)
    ((and (eq (car x) :for-each-group) (eq (third x) :split-when))
     (or (%selfref-in-form-p (fourth x) name
                             (list* (xeval:name-symbol "group") (xeval:name-symbol "next") shadow))
         (%selfref-in-body-p (list* (second x) (nthcdr 4 x)) name shadow)))
    ;; (:try body catches rollback-p): xsl:catch's variables over each catch
    ;; clause's body alone (%SELFREF-IN-TRY-P; internal record of 2026-12-07, decision of 2026-12-07)
    ((eq (car x) :try) (%selfref-in-try-p x name shadow))
    ;; (:iterate select params on-completion body): the select is outside
    ;; the params' scope; the params, in order, cover what follows them
    ((eq (car x) :iterate)
     (or (%selfref-in-form-p (second x) name shadow)
         (%selfref-in-body-p (append (third x) (cdddr x)) name shadow)))
    (t (%selfref-in-body-p x name shadow))))

(defun %selfref-in-body-p (forms name shadow)
  "A list of forms in order: a local declaration `(:variable name
   source as)` — or a parameter `(:template-param name default …)`,
   which a template's params and an xsl:iterate's are, each default
   seeing the params before it (§9.2) — sees the shadows so far in its
   source and shadows its successors; a dotted tail ends the list."
  (let ((sh shadow))
    (loop for tail on forms
          for f = (car tail)
          do (cond
               ((and (consp f) (member (car f) '(:variable :template-param)) (cddr f)
                     (or (stringp (second f)) (symbolp (second f))))
                (when (%selfref-in-form-p (third f) name sh) (return t))
                (push (%ir-bound-name (second f)) sh))
               ((%selfref-in-form-p f name sh) (return t)))
             (unless (listp (cdr tail)) (return nil))
          finally (return nil))))

(defvar *globals-in-own-scope* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "A global declaration's compiled SOURCE (the fourth element of its
   `(:global kind name source …)' entry) → T when the declaration is in
   scope within itself (GLOBAL-IN-OWN-SCOPE-P). Filed by the compiler
   (COMPILE-GLOBAL-DECL-HEADER, through NOTE-GLOBAL-IN-OWN-SCOPE) for a
   declaration XSLT-40-COMPILE-P admits. A table beside the entry, keyed on
   the source every copy of the entry shares (an override's clone included),
   as *FUNCTION-OPTIONAL-DEFAULTS* is beside its struct. afl-q4c Q1c,
   2026-10-22.")

(defun note-global-in-own-scope (source)
  "File SOURCE, a global declaration's compiled source, in
   *GLOBALS-IN-OWN-SCOPE*."
  (when source
    (setf (gethash source *globals-in-own-scope*) t)))

(defun global-in-own-scope-p (source)
  "Is the global whose compiled SOURCE this is in scope within its own
   declaration? spec:xslt-40#global-variables “Global Variables and Parameters”: `[Definition:
   A top-level variable-binding element declares a global variable that is
   visible everywhere except within any region where it is shadowed by
   another variable binding.]', and in its changes `It is no longer an
   intrinsic error for a global variable to refer to itself; this is now
   permitted, for example in cases where the value of the global variable is
   a recursive inline function. Cases where self-reference would not make
   sense are covered by the existing rules on circularities' [PR 1544]; its
   note: `In XSLT 4.0, a global variable is in scope within its own
   definition. Trivial self-references such as <xsl:variable name=\"x\"
   select=\"$x+1\"/> are prevented by the general rules on circularities'.
   spec:xslt-40#scope-of-variables “Scope of Variables” still reads `except within the
   xsl:variable or xsl:param element itself' — the 3.0 sentence the change
   superseded; the definition and the note are the 4.0 text, and win. So
   where this answers T, %GLOBAL-SELF-REFERENCE-P's XPST0008 is not asked
   (CHECK-VARIABLE-REFERENCES, ORDER-GLOBALS-BY-DEPENDENCY), and a
   self-reference that evaluation needs is the dependency walk's XTDE0640
   (spec:xslt-40#circularity “Circular Definitions”). A static variable stays out of
   its own scope — spec:xslt-40#static-params “Static Variables and Parameters”: `A static
   variable is not in scope within its own declaration' — so the compiler
   never files one. Until 2026-10-22 (afl-q4c Q1c) every version refused a
   self-reference (XSLT 4.0 corpus variable-4901, -4902)."
  (and source (gethash source *globals-in-own-scope*) t))

(defvar *static-global-sources* (host:make-hash-table* :test 'eq :weakness :key :synchronized t)
  "A global declaration's compiled SOURCE (the fourth element of its
   `(:global kind name source …)' entry) → T when the declaration is a
   STATIC variable or parameter (static=\"yes\"). Filed by the compiler
   (COMPILE-GLOBAL-DECL-HEADER, through NOTE-STATIC-GLOBAL), keyed on the
   source every copy of the entry shares, as *GLOBALS-IN-OWN-SCOPE* is.
   EVALUATE-GLOBALS gives such a global its STATIC value — the one
   STATIC-PARAMETER-BINDINGS computed in the static context — instead of
   evaluating its select again among the run-time globals. internal record of 2026-12-10,
   decision of 2026-12-10 (static-027).")

(defun note-static-global (source)
  "File SOURCE, a static global declaration's compiled source, in
   *STATIC-GLOBAL-SOURCES*."
  (when source
    (setf (gethash source *static-global-sources*) t)))

(defun static-global-source-p (source)
  "Is the global whose compiled SOURCE this is a static variable or
   parameter? Its select is a static expression, and
   spec:xslt-30#static-params “Static Variables and Parameters”: `The static
   context for evaluation of a static expression only contains those static
   variables visible within the containing package whose declarations occur
   prior to the element containing the static expression in stylesheet tree
   order.' Evaluated again at run time, among the run-time globals, a
   reference in it bound to a NON-static global of higher import precedence
   that masks the static one (static-027: q = $p+10 gave 10 from the
   non-static p = 0, where the static p = 1 gives the case's 11). Its value
   is therefore the static walk's (STATIC-PARAMETER-BINDINGS), which binds
   only among the static declarations before it. internal record of 2026-12-10, decision of 2026-12-10."
  (and source (gethash source *static-global-sources*) t))

(defun %global-self-reference-p (name form)
  "XSLT 3.0 §9.9, verbatim: \"A global variable binding element is
   visible everywhere in the containing package (including other
   stylesheet modules) except within the xsl:variable or xsl:param
   element itself and any region where it is shadowed by another
   variable binding.\" So a reference to NAME inside its own
   declaration's FORM — select or sequence constructor, inline
   function bodies INCLUDED — is a reference to a name not in the
   static context: XPST0008, static, whether or not the variable is
   ever evaluated. Shadowing is honoured: an inline function's
   parameter, a let/for/some/every binding, or a local xsl:variable of
   the same name hides the global for the region it covers
   (%SELFREF-IN-FORM-P / %SELFREF-IN-BODY-P carry the walk).

   This is a different question from IR-GLOBAL-REFERENCES, which
   collects the globals a declaration DEPENDS on for evaluation order
   and rightly skips inline function bodies (they run when called,
   not when bound). Until 2026-09-03 only that walk existed, so a
   self-reference was XTDE0640 if the variable was evaluated and
   nothing at all if it was not (XSLT30TS higher-order-functions-070,
   an inline function calling the variable it is bound to)."
  (%selfref-in-form-p form name '()))

(defun %stylesheet-function-named (qfunc arity bindings functions)
  "The stylesheet function a call's (:QFUNC prefix local) names at
   ARITY — the prefix resolved through BINDINGS (the enclosing
   (:in-scope-namespaces …) alist), or (:URI u) already resolved — in
   FUNCTIONS, the user-function table keyed (name-symbol . arity); NIL
   for anything else (a built-in, an unprefixed name)."
  (when (and functions (consp qfunc) (eq (first qfunc) :qfunc))
    (let* ((prefix (second qfunc))
           (uri (if (consp prefix)
                    (second prefix)
                    (cdr (assoc prefix bindings :test #'equal)))))
      (when uri
        (gethash (cons (cl-xml-vocabularies/eqname:name-symbol
                        (format nil "Q{~a}~a" uri (third qfunc)))
                       arity)
                 functions)))))

(defun ir-global-references (form globals &optional functions)
  "The names in GLOBALS that FORM references — directly, or through the
   body of a stylesheet function FORM calls (FUNCTIONS, the stylesheet's
   user-function table, keyed (name-symbol . arity)).

   An XPath variable REFERENCE is `(:variable \"name\")` — exactly two
   elements. An XSLT variable DECLARATION is
   `(:variable name source as-type)`, and counting its own name as a
   reference would invent a self-dependency for every local. The
   discrimination is the length, which is why it is written down here
   rather than left to the reader of a walk.

   THROUGH FUNCTIONS (2026-10-05): XSLT 3.0 §9.9 has a global depend on
   what the stylesheet functions it calls (or names by a function
   reference) depend on — `<xsl:param name=\"y\"><xsl:value-of
   select=\"foo:a()\"/></xsl:param>' with foo:a reading $z declared later
   must see $z first. The walk read only FORM, so $y was evaluated before
   $z and foo:a found it unbound (XPST0008, param-0101/0120). A call's
   name is a lexical QName resolved against the (:in-scope-namespaces …)
   wrapper the compiler puts round every expression; each function body
   is walked once."
  ;; GLOBALS and the references are both interned names since phase B,
  ;; so this is identity throughout — no spelling to reconcile.
  (let ((found '()) (indirect '()) (in-function nil) (visited '()) (bindings nil))
    (labels ((function-named (qfunc arity)
               (%stylesheet-function-named qfunc arity bindings functions))
             (walk-function (fn)
               (when (and fn (not (member fn visited)))
                 (push fn visited)
                 ;; the body carries its own namespace wrappers
                 (let ((outer in-function))
                   (setf in-function t)
                   (unwind-protect (walk-with nil (xslt-function-body fn))
                     (setf in-function outer)))))
             (walk (x)
               (cond
                 ;; An INLINE FUNCTION's body is not evaluated when the
                 ;; variable is bound — it is evaluated when the
                 ;; function is CALLED. So a reference inside it is not
                 ;; an initialisation dependency, and a reference to
                 ;; the variable being bound is not a cycle: it is
                 ;; recursion, which is how you write gcd.
                 ;;
                 ;;   <xsl:variable name="gcd" select="
                 ;;      function($x,$y) { … $gcd($y, $x mod $y) }"/>
                 ;;
                 ;; higher-order-functions-070, and the only case in
                 ;; the corpus that told the difference between a cycle
                 ;; and a recursion.
                 ((and (consp x) (eq (car x) :inline-fn)) nil)
                 ((and (consp x) (eq (car x) :variable)
                       (or (stringp (second x)) (symbolp (second x)))
                       (null (cddr x)))
                  (let ((ref (xeval:name-symbol (second x))))
                    (when (member ref globals :test #'eq)
                      (if in-function
                          (pushnew ref indirect :test #'eq)
                          (pushnew ref found :test #'eq)))))
                 ((and (consp x) (eq (car x) :in-scope-namespaces))
                  (walk-with (second x) (cddr x)))
                 ((and (consp x) (eq (car x) :call))
                  (walk-function (function-named (second x) (length (cddr x))))
                  (walk (cdr x)))
                 ((and (consp x) (eq (car x) :named-fn-ref))
                  (walk-function (function-named (second x) (third x))))
                 ((consp x) (walk (car x)) (walk (cdr x)))))
             (walk-with (new form)
               (let ((old bindings))
                 ;; nested stamps APPEND, as the evaluator's do: an XPath
                 ;; 4.0 namespace prolog's stamp sits inside the host's
                 (setf bindings (append new old))
                 (unwind-protect (walk form) (setf bindings old)))))
      (walk form))
    ;; Second value: the references reached only through a function body.
    ;; Such a body may never read them (a local variable nobody uses, a
    ;; branch not taken), and circularity is an error only when actually
    ;; evaluated (param-0301) — so they ORDER the globals but are never
    ;; reported as a cycle (ORDER-GLOBALS-BY-DEPENDENCY).
    (values found (set-difference indirect found))))

(defun static-global-names (stylesheet)
  "Globals whose value comes from the STATIC context, not from
   evaluating their select at run time.

   They therefore have no dependencies in the runtime global graph at
   all — not merely no self-edge. A circular pair of static params
   (error-0640o) is an unbound reference at COMPILE time, XPST0008,
   which is the answer the suite wants and the answer this engine gave
   before the cycle detector started reading their selects as if they
   were going to be evaluated."
  (mapcar (lambda (sp) (cl-xml-vocabularies/eqname:name-symbol (car sp)))
          (xslt-stylesheet-static-params stylesheet)))

(defun cycle-exempt-global-names (globals stylesheet)
  "Names whose self-reference is NOT reported as circular.

   Two kinds, both from the corpus rather than from reasoning:

   OVERRIDDEN — a name declared more than once, i.e. an importing
   module redefining an imported global. `<xsl:variable name=\"v\"
   select=\"$v+1\"/>` over an imported `$v` reads as circular, and
   XSLT30TS variable-0120 says the answer is XPST0008: the overriding
   declaration hides the overridden one, so the reference is to a name
   that is not yet in scope. Reporting a cycle there is a defensible
   reading of the spec and the wrong answer to the test suite, which
   is the WG's reading.

   STATIC — `xsl:param static=\"yes\"` is resolved in the STATIC
   context before any of this runs, so a circular pair of them is an
   unbound reference at compile time, not a dynamic circularity
   (error-0640o, whose own comment cites WG bug 28368)."
  (let ((seen (make-hash-table :test 'equal))
        (exempt '()))
    (dolist (g globals)
      (let ((n (third g)))
        (when (gethash n seen) (pushnew n exempt :test #'equal))
        (setf (gethash n seen) t)))
    (dolist (sp (xslt-stylesheet-static-params stylesheet))
      ;; A static parameter's name is a STRING (parsed before the
      ;; resolvers run); GLOBALS carry symbols since phase B.
      (pushnew (cl-xml-vocabularies/eqname:name-symbol (car sp))
               exempt :test #'eq))
    exempt))

(defun order-globals-by-dependency (globals &optional exempt static-names functions)
  "GLOBALS in an order where each is evaluated after what it reads.

   XSLT 3.0 §9.6: global variables and parameters may be declared in
   ANY order and are evaluated in dependency order — a stylesheet is
   not required to put `$y` before the `$x` that reads it, and this
   engine required exactly that, with a comment in place of the
   implementation (`authors write safe order for now`). A forward
   reference failed as `unbound variable`.

   Which made a genuine CYCLE indistinguishable from a legal forward
   reference: both arrived as the same unbound-variable message, so
   the nine conformance cases asking for XTDE0640 were being answered
   with XPST0008. The cycle is the error; the ordering is the
   capability; neither could be had without the other.

   Depth-first with three colours, the standard shape: grey means the
   walk is inside this global's own evaluation, and meeting grey again
   IS the cycle."
  (let* ((names (mapcar #'third globals))
         (by-name (make-hash-table :test 'equal))
         (colour (make-hash-table :test 'equal))
         (ordered '()))
    (dolist (g globals) (setf (gethash (third g) by-name) g))
    (labels ((visit (name path)
               (case (gethash name colour)
                 (:black nil)
                 (:grey
                  (xslt-error
                   "XTDE0640 — circular definition: ~{$~A~^ depends on ~} ~
                    depends on $~A"
                   (reverse path) name))
                 (t
                  (setf (gethash name colour) :grey)
                  (let ((g (gethash name by-name)))
                    ;; §9.9 first: a global is not in scope of itself.
                    ;; Static, so it fires whether or not the variable
                    ;; is ever evaluated. Exempt names (an overriding
                    ;; declaration, a static param) already resolve
                    ;; their self-reference as unbound — XPST0008 by
                    ;; the other road; see CYCLE-EXEMPT-GLOBAL-NAMES.
                    (when (and (not (member name exempt :test #'equal))
                               (not (global-in-own-scope-p (fourth g)))
                               (%global-self-reference-p name (fourth g)))
                      (xslt-error "XPST0008 — $~A is not in scope within its own ~
                                   declaration (XSLT 3.0 §9.9)"
                                  name))
                    (multiple-value-bind (deps through-functions)
                        (unless (member name static-names :test #'equal)
                          (ir-global-references (fourth g) names functions))
                      (dolist (dep deps)
                        ;; A self-edge on an exempt name is not a cycle
                        ;; this engine reports — see
                        ;; CYCLE-EXEMPT-GLOBAL-NAMES.
                        (unless (and (equal dep name)
                                     (member name exempt :test #'equal))
                          (visit dep (cons name path))))
                      ;; reached through a function body: ordered first,
                      ;; but never reported as a cycle — that body may not
                      ;; read it at all (see IR-GLOBAL-REFERENCES)
                      (dolist (dep through-functions)
                        (unless (eq (gethash dep colour) :grey)
                          (visit dep (cons name path))))))
                  (setf (gethash name colour) :black)
                  (push (gethash name by-name) ordered)))))
      ;; Source order among independents: stable, and the order an
      ;; author reading the stylesheet would expect.
      (dolist (g globals) (visit (third g) '())))
    (nreverse ordered)))

(defun greedy-static-errors (stylesheet-node &rest compile-args)
  "Every static error COMPILE-STYLESHEET detects in STYLESHEET-NODE,
   as a list of (code message uri line column) in detection order —
   NIL when it compiles clean. The user's instrument for the question
   \"which errors does this engine see, and in what order?\": under
   *STATIC-ERROR-POLICY* :FIRST only the first is ever signalled, and
   whether a DIFFERENT first error is a missing check or a different
   ordering cannot be told from one code. COMPILE-ARGS pass through.
   The compilation is not kept — a stylesheet with static errors must
   not be run (XSLT 2.0 §2.9)."
  (handler-case
      (progn (let ((*static-error-policy* :all))
               (apply #'compile-stylesheet stylesheet-node compile-args))
             '())
    (xslt-static-errors (c)
      (mapcar (lambda (e)
                (destructuring-bind (condition code uri line column) e
                  (list code (princ-to-string condition) uri line column)))
              (xslt-static-errors-list c)))))

(defun defer-or-resignal-global-error (c)
  "A global's evaluation raised C. Under *DEFER-GLOBAL-ERRORS*, a
   DYNAMIC error becomes the variable's value — a
   XEVAL::DEFERRED-VARIABLE-ERROR a reference re-signals; anything else
   (a static error by class or by code, or no deferral in force) is
   re-signalled now."
  (let ((code (let ((text (princ-to-string c)))
                (cl-ppcre:scan-to-strings "\\b[A-Z]{4}[0-9]{4}\\b" text))))
    (if (and *defer-global-errors*
             (not (typep c 'xslt-compilation-error))
             (not (typep c 'xeval::xpath-static-error))
             (not (and code (xeval::static-error-code-p code))))
        (xeval::make-deferred-variable-error c)
        (error c))))

(defun %note-global-evaluation-error (condition)
  "Record CONDITION as escaping a global's evaluation, and decline (the
   condition goes on to whatever handler is outside). XSLT 3.0 §8.3 Try/Catch:
   an error evaluating a global variable is not caught by xsl:try, even when
   the reference is inside it (XSLT30TS try-028) — a rule eager evaluation kept
   by accident and a variable forced on first reference must keep on purpose. A
   global is declared in no try/catch context, (): no try may take it
   (%TRY-MAY-CATCH-P)."
  (%note-variable-error condition '()))

(defun %force-global-cells (ordered vars eager)
  "VARS — EVALUATE-GLOBALS' lazy cells, one per declaration of ORDERED —
   with the PARAMETERS forced in dependency order (every cell when
   EAGER), and returned. See EVALUATE-GLOBALS for which and why. Its own
   function so EVALUATE-GLOBALS stays out of the complexity band."
  (loop for g in ordered
        for cell in vars
        when (or eager (eq (second g) :param))
          do (setf (cdr cell) (xeval::force-lazy-variable (cdr cell) (car cell))))
  vars)

(defun %global-override-cell (kind name source static parameters)
  "The (NAME . VALUE) cell that overrides a global declaration's own
   evaluation in EVALUATE-GLOBALS, or NIL: its STATIC binding, else, for
   a :PARAM, the PARAMETERS entry supplied from outside. The CELL is the
   answer, not its value: a parameter supplied as the empty sequence or
   false is still supplied."
  (let ((static-binding (and ;; the DECLARATION is static, whatever
                             ;; its kind: one predicate for both. A
                             ;; static VARIABLE's select is a static
                             ;; expression, not evaluated again among
                             ;; the run-time globals, where a non-static
                             ;; homonym of higher import precedence
                             ;; masked a static one (static-027;
                             ;; internal record of 2026-12-10, decision of 2026-12-10). A PARAMETER
                             ;; was found by NAME alone, so a non-static
                             ;; xsl:param masking an imported static one
                             ;; took the static value, not its supplied
                             ;; one or its default (internal record of 2026-12-11, decision
                             ;; 2398).
                             (static-global-source-p source)
                             (%assoc-name name static))))
    ;; A static parameter's runtime value IS its static
    ;; value (§9.6 @static-value) — settled before the transform began,
    ;; and not open to a dynamic override. Without this the
    ;; declaration's own `select` default was used, so a
    ;; stylesheet that BOTH switches on a static parameter
    ;; and prints it printed the wrong one.
    (or static-binding
        (and (eq kind :param)
             (%assoc-name name parameters)))))

(defun %global-param-implicitly-mandatory-p (kind source as-type)
  "Is a global declaration of KIND with SOURCE and AS-TYPE, when nothing
   overrides it, a PARAMETER with no default whose declared type forbids
   the empty sequence? EVALUATE-GLOBALS refuses it then
   (%REFUSE-IMPLICITLY-MANDATORY)."
  (and (eq kind :param)
       (not (as-admits-empty-sequence-p as-type))
       ;; No default AT ALL. COMPILE-GLOBAL-DECL
       ;; always wraps a select-less declaration
       ;; as `(:rtf body)' — even when body is
       ;; NIL — so an empty sequence constructor
       ;; arrives here as (:rtf NIL), not as a
       ;; null source. Testing only for the
       ;; latter is why the first cut of this
       ;; still answered XTTE0590: the default
       ;; path ran, evaluated the empty RTF and
       ;; complained about its TYPE.
       (or (null source)
           (and (consp source)
                (eq (first source) :rtf)
                (null (second source))))))

(defun evaluate-globals (stylesheet ctx parameters &key eager)
  "Evaluate top-level xsl:variable / xsl:param declarations.
   External PARAMETERS override xsl:param defaults; xsl:variable
   values are always computed from the declaration. A declared as=
   gives body forms sequence semantics and coerces the value
   (evaluate-binding-source — audit residue #9); external overrides
   for typed params are coerced the same way."
  (let* (;; see *PACKAGES-EVALUATING-GLOBALS*: a function homed here,
         ;; called from one of these initializers, keeps the running
         ;; globals rather than re-entering this evaluation
         (*packages-evaluating-globals* (cons stylesheet *packages-evaluating-globals*))
         ;; §25.3.1: the current output URI is absent while global
         ;; variables and stylesheet parameters are evaluated
         ;; (current-output-uri-001: a global's body sees it empty).
         (cl-xml-vocabularies/fn::*current-output-uri* nil)
         (static (xslt-stylesheet-static-params stylesheet))
         (*cycle-exempt-globals*
           (cycle-exempt-global-names
            (xslt-stylesheet-globals stylesheet) stylesheet))
         (ordered (order-globals-by-dependency
                   (xslt-stylesheet-globals stylesheet)
                   *cycle-exempt-globals*
                   (static-global-names stylesheet)
                   (xslt-stylesheet-user-functions stylesheet)))
         ;; XSLT 3.0 §9.11: a global is evaluated when it is first
         ;; NEEDED. The dependency order above sees a reference made
         ;; directly or through a stylesheet function, but not one made
         ;; through a TEMPLATE — docbook's $l10n.gentext.language,
         ;; read by the named template l10n.language that another
         ;; global's initializer calls (docbook-001/002, 2026-10-05) —
         ;; and apply-templates cannot be resolved statically at all.
         ;; So every global is bound up front to a LAZY-VARIABLE cell;
         ;; the loop below forces them in that order, and a reference
         ;; the order did not predict forces its cell on demand. A
         ;; cell met again while it is being forced is the cycle,
         ;; XTDE0640 (FORCE-LAZY-VARIABLE).
         (vars (mapcar (lambda (g) (cons (xeval:name-symbol (third g)) nil))
                       ordered))
         ;; A VARIABLE's cell may now be forced anywhere in the
         ;; transform (see the loop at the end), so the dynamic context
         ;; this evaluation established is captured here and rebound by
         ;; each thunk.
         (packages-evaluating *packages-evaluating-globals*)
         (cycle-exempt *cycle-exempt-globals*)
         (defer-errors *defer-global-errors*)
         ;; …and the XPath runtime it ran in: forced later from inside a
         ;; merge source, `doc('log-file-1.xml')' resolved against THAT
         ;; instruction's static base (merge-041/055/100, 2026-10-06)
         (runtime cl-xml-vocabularies/fn:*xpath-runtime*))
    (mapc
     (lambda (g cell)
      (setf (cdr cell)
       (xeval::make-lazy-variable
        (lambda ()
      (let ((*packages-evaluating-globals* packages-evaluating)
            (cl-xml-vocabularies/fn::*current-output-uri* nil)
            (*cycle-exempt-globals* cycle-exempt)
            (*defer-global-errors* defer-errors)
            ;; declared in no try/catch context, whoever forces it
            (*try-scope* '())
            (cl-xml-vocabularies/fn:*xpath-runtime*
              (and runtime (cl-xml-vocabularies/fn::copy-xpath-runtime runtime))))
      ;; An error ESCAPING a global's evaluation is not xsl:try's to
      ;; catch (%NOTE-GLOBAL-EVALUATION-ERROR); a try inside the
      ;; initializer catches first, being the inner handler.
      (handler-bind ((error #'%note-global-evaluation-error))
      ;; AS-PLAN, the global's as= plan (internal record of 2026-12-16), is what its doors
      ;; convert by; AS-TYPE still decides whether there is a type at all
      (destructuring-bind (tag kind name source &optional as-type home abstract as-plan
                           &aux (as (or as-plan as-type))) g
        (declare (ignore tag))
        (let* ((override-cell (%global-override-cell kind name source static parameters))
               (override (cdr override-cell))
               (value (handler-case
                          (cond
                        ;; §3.5.3.2: an ABSTRACT variable is never
                        ;; evaluated — its body is legitimately empty,
                        ;; and evaluating it tripped its own as= with
                        ;; XTTE0570 even when nothing referenced it
                        ;; (accept-042/043a). Bound to a placeholder a
                        ;; reference turns into XTDE3052 (043b/c).
                        (abstract
                         (xeval::make-abstract-variable name))
                        ;; Test the CELL, not the value: a parameter
                        ;; supplied as the empty sequence or false is
                        ;; still supplied.
                        ;; A global stylesheet parameter SUPPLIED from
                        ;; outside: XTTE0590's door, not the variable's
                        ;; (census 2026-08-30 — Saxon XTTE0590 here,
                        ;; this engine reported XTTE0570 for all nine
                        ;; cells).
                        (override-cell
                         (if as-type
                             (coerce-supplied-param-for-as override as)
                             override))
                        ;; No source and nothing supplied. For a
                        ;; PARAMETER that is XTDE0700 when the declared
                        ;; type forbids the empty sequence — §9.4's own
                        ;; words for this case are that "the parameter
                        ;; is treated as a required parameter, which
                        ;; means that it is a non-recoverable dynamic
                        ;; error if caller supplies no value". Same
                        ;; rule, same predicate and same door as the
                        ;; template path (BIND-TEMPLATE-PARAMS!, 092b9af)
                        ;; and as xsl:iterate's static XTSE3520;
                        ;; XSLT30TS error-0610d is the global sibling of
                        ;; error-0610b.
                        ;;
                        ;; :PARAM ONLY. A global VARIABLE with an empty
                        ;; body and a restrictive as= is a different
                        ;; question — nobody can supply it, so it is a
                        ;; type error about its own value rather than a
                        ;; missing argument, and it keeps whatever code
                        ;; the coercion path already gives it.
                        ((%global-param-implicitly-mandatory-p kind source as-type)
                         (%refuse-implicitly-mandatory name as-type))
                        ((null source) nil)
                        ;; §3.5.2: a component crossing a package
                        ;; boundary keeps its DECLARING package's own
                        ;; bindings — not this one, being merely where
                        ;; it is now visible. PACKAGE-GLOBALS evaluates
                        ;; HOME's complete global set (public AND
                        ;; private: HOME's own compile never filtered
                        ;; by visibility, only the MERGE into an
                        ;; importer does) in HOME's own scope, so a
                        ;; public global whose select reads a private
                        ;; sibling — override-base-f-001's
                        ;; `p:f-private-ref` naming `p:f-private#2` —
                        ;; resolves correctly instead of failing
                        ;; against a table that (rightly) never
                        ;; received the private component. Reuses the
                        ;; exact mechanism EXECUTE-TEMPLATE-BODY
                        ;; already relies on for templates crossing
                        ;; the same boundary; not re-derived here.
                        ;; Guard against self-reference: a global
                        ;; whose HOME is the stylesheet already being
                        ;; evaluated (an xsl:override's own variable,
                        ;; pushed into both its host clone's list and
                        ;; this package's) must NOT delegate to
                        ;; PACKAGE-GLOBALS — that would call back into
                        ;; evaluating the very list this iteration is
                        ;; already inside of, before it can finish and
                        ;; get cached. Evaluated directly instead,
                        ;; same as an ordinary local declaration.
                        ((and home (not (eq home stylesheet)))
                         ;; PACKAGE-GLOBALS returns EVALUATE-GLOBALS'
                         ;; own bindings, whose names are interned;
                         ;; NAME here is still the declaration's
                         ;; string, so intern it to ask.
                         (let ((cell (assoc (xeval:name-symbol name)
                                            (package-globals home ctx)
                                            :test #'eq)))
                           (and cell (cdr cell))))
                        (t
                         ;; Evaluate with the current vars-so-far for
                         ;; forward reference between globals — for the
                         ;; binding's own select AND for any xsl:function
                         ;; it calls. The latter binding mirrors the
                         ;; template-phase *xslt-global-vars* (gap-7): a
                         ;; global whose initializer calls a function that
                         ;; reads an already-evaluated global must resolve
                         ;; it (XSLT §9.6 dependency-ordered evaluation;
                         ;; globals are in a function's static scope).
                         ;; Without it, direct global refs work but
                         ;; function-reached ones raise "unbound variable".
                         (let ((sub-ctx (copy-transform-context ctx))
                               (*xslt-global-vars* vars)
                               (*globals-in-progress*
                                 (cons name *globals-in-progress*)))
                           (setf (transform-context-vars sub-ctx) vars)
                           ;; XSLT 3.0 §6.6.2: "While evaluating global
                           ;; variables and parameters ... the current
                           ;; mode is set to the unnamed mode." A
                           ;; global's apply-templates mode="#current"
                           ;; ran in the INITIAL mode (mode-1404).
                           (setf (transform-context-mode sub-ctx) :default)
                           (handler-bind
                               ((error
                                  (lambda (c) (translate-global-cycle c name))))
                             ;; A global xsl:param's DEFAULT is still a
                             ;; PARAMETER's conversion (XTTE0590), not a
                             ;; variable's (XTTE0570) — the same door
                             ;; serves both KINDs here, which is exactly
                             ;; the one-door-two-constructs row the
                             ;; census target predicted. A TEMPLATE
                             ;; param's default is XTTE0590 too since
                             ;; decision of 2026-12-10 (Saxon's XTTE0600 is 2.0's).
                             (let ((*as-conversion-code*
                                     (if (eq kind :param)
                                         "XTTE0590"
                                         "XTTE0570")))
                               (evaluate-binding-source source sub-ctx
                                                        as))))))
                        ;; §2.14: a USED package's global evaluated on another
                        ;; package's behalf reports a DYNAMIC error only when
                        ;; it is referenced (*DEFER-GLOBAL-ERRORS*)
                        (error (c) (defer-or-resignal-global-error c)))))
          value))))))))
     ordered vars)
    ;; PARAMETERS are forced now, in dependency order: a required one
    ;; not supplied is XTDE0050 at the start of the transform whether
    ;; or not anything reads it, and a supplied value's conversion
    ;; error is the invocation's. VARIABLES stay lazy cells, forced on
    ;; first reference (REFERENCED-VALUE): XSLT 3.0 leaves an unread
    ;; global's evaluation to the implementation, and evaluating it at
    ;; its first use is what makes a tree it builds LATER in creation
    ;; order than a source document read before that use — the
    ;; inter-tree order XSLT30TS sx-union-012/017/022/035 expect and
    ;; Saxon gives (2026-10-06). VARS is the transform context's
    ;; variable alist and *XSLT-GLOBAL-VARS*; its names are
    ;; XEVAL:NAME-SYMBOLs.
    ;; EAGER (a USED package's globals, PACKAGE-GLOBALS): everything now,
    ;; inside the package scope PACKAGE-GLOBALS has bound — forced later
    ;; from the principal's code, a variable resolved its names there
    ;; instead (override-f-014's p:f-private#2).
    (%force-global-cells ordered vars eager)))

(defun transform-string (stylesheet-string source-string)
  "Convenience wrapper: parse both inputs with nav:parse-xml (the
   scaffold reader, which reads a string as its UTF-8 octets, so XML 1.0 /
   1.1 §2.11 holds on it — internal record of 2026-11-14), transform, and serialize the result
   tree per the stylesheet's `xsl:output` declaration. Absent xsl:output,
   defaults to the XML output method (Serialization 3.1 §5).

   Inputs are coerced to (simple-array character (*)) first, the
   convention evaluate-xpath's callers keep: it dates from the cxml-stp
   reader this entry point used, whose rod dispatch sent a
   SIMPLE-BASE-STRING to its octet path (TYPE-ERROR); the docstring said
   cxml-stp until internal record of 2026-11-14 (decision of 2026-11-13)."
  ;; Both inputs through the scaffold reader — OURS — rather than
  ;; cxml:parse into an STP builder. Two reasons, and the second is
  ;; the one that forced it: cxml-stp is a boundary format that does
  ;; not belong on the transform's input path (backlog_dependency_free
  ;; _core); and the xsl:copy identity fast path can only BLIT a
  ;; scaffold-parsed source. Fed an STP source, that path decided
  ;; "yes, this subtree copies verbatim" and then walked it node by
  ;; node anyway, because there was nothing to blit FROM. Every
  ;; transform through this entry point was quietly excluded from the
  ;; optimisation by its own parser.
  ;; The stylesheet through PARSE-STYLESHEET-TEXT: text that does not
  ;; parse is XTSE0165 by analogy (internal record of 2026-11-19), not a bare SCAFFOLD-ERROR;
  ;; the source document's own parse keeps the reader's condition.
  (let* ((ss       (parse-stylesheet-text stylesheet-string))
         (src      (nav:parse-xml (coerce source-string
                                          '(simple-array character (*)))))
         ;; the run's XML version over the compile too: a source declaring
         ;; 1.1 makes the whole run 1.1 (FN::RUN-XML-VERSION, internal record of 2026-12-08)
         (cl-xml-vocabularies/fn::*xml-character-version*
           (cl-xml-vocabularies/fn::run-xml-version nil src))
         (compiled (compile-stylesheet ss))
         ;; `:finish :raw` for the same reason as TRANSFORM-TO-STRING:
         ;; SERIALIZE-RESULT materialises for itself when the output
         ;; spec needs the proxy chain, so finishing raw moves the
         ;; conversion to the point it is known to be needed instead
         ;; of paying it on every transform.
         (result   (transform-prepared compiled src :finish :raw)))
    (serialize-result result
                      (xslt-stylesheet-output-spec compiled)
                      compiled)))

(defun transform-prepared (compiled source-node &rest door-args
                           &key readings parameters base-uri
                           (result-sink :pieces)
                           (finish :raw)
                           (enable-dynamic-evaluation *dynamic-evaluation-enabled*)
                           (document-resolver
                             (cl-xml-vocabularies/fn::xpath-runtime-document-resolver
                               cl-xml-vocabularies/fn:*xpath-runtime*))
                           base-output-uri
                           (deliver-results nil)
                           language-version
                           xml-version
                           on-result-complete)
  "Run an already-compiled stylesheet against SOURCE-NODE. Same body
   as TRANSFORM but skips the compile step — the caller already has a
   compiled stylesheet. DOCUMENT-RESOLVER as in TRANSFORM.

   LANGUAGE-VERSION as in TRANSFORM, and it belongs here for the same
   reason the base output URI did: this is a SECOND door into the same
   engine, not a wrapper around the first, so anything TRANSFORM binds
   and this does not is silently unavailable to every caller who
   compiled their stylesheet ahead of time.

   ON-RESULT-COMPLETE as in TRANSFORM (internal record of 2026-12-03). XML-VERSION as in
   TRANSFORM too (internal record of 2026-12-08, decision of 2026-12-07): the run's XML version, 1.1 for a
   SOURCE-NODE declaring 1.1 (over an explicit 1.0, warned: decision of 2026-12-08),
   else the option, else the binding in force.
   The stylesheet was compiled before this run began, under the binding in
   force then; a caller who compiles a 1.1 stylesheet binds it there.

   Returns (values result-doc compiled) so the caller can pass the
   same two values to SERIALIZE-RESULT without re-threading the
   compiled stylesheet manually. Symmetric with TRANSFORM's return
   convention.

   READINGS (internal record of 2026-12-09, decision of 2026-12-06): the run keeps the reading profile
   COMPILED was compiled under; another asked for — by READINGS or by the
   profile in force — is refused, Q{urn:cl-xml-vocabularies:readings}
   READINGS-DIFFER: the readings are decided when the stylesheet is compiled."
  (nav:enter-readings (readings transform-prepared
                                :prepared t
                                :carried (xslt-stylesheet-reading-profile compiled))
                      (apply #'transform-prepared compiled source-node door-args))
  (let* (;; THE DOOR, as TRANSFORM's (internal record of 2026-11-19)
         (source-node (nav:admit-node source-node))
         ;; THE RUN'S XML VERSION, as TRANSFORM's (FN::RUN-XML-VERSION)
         (cl-xml-vocabularies/fn::*xml-character-version*
           (run-xml-version-warned xml-version source-node))
         (parameters (nav:admit-bindings parameters))
         (ck:*language-version*
           (ck:language-version-for language-version (stylesheet-language-version compiled)))
         (resolved-base
           ;; The stylesheet's own base before the source's: XSLT 3.0
           ;; §5.3.1, the static base URI is the stylesheet's, and
           ;; TRANSFORM has always bound it so (MODULE-BASE, 2026-10-11).
           ;; The source's base remains the fallback for a stylesheet
           ;; compiled from a string, which has none.
           (or base-uri
               (xslt-stylesheet-module-base compiled)
               (when (eq (nav:node-type source-node) :document)
                 (let ((u (ignore-errors (nav:base-uri source-node))))
                   (and u (uri-to-pathname u))))
               (host:default-directory)))
         (source-root (strip-source-tree (strip-input-annotations-per-stylesheet source-node compiled) compiled))
         (builder (etypecase result-sink
                    ;; :pieces is the default and the engine's own tree.
                    ;; ANY OTHER OBJECT the sink protocol has methods for
                    ;; is a sink the caller built — an octet sink writing
                    ;; to an HTTP stream, a tee of that and a piece
                    ;; builder, an experiment — and is bound as nav:*sink*
                    ;; for the transform. This is the door the sink
                    ;; protocol exists for. Anything else, :tree among it
                    ;; (the cxml-stp result builder, retired by internal record of 2026-12-06),
                    ;; is refused by name (CALLER-RESULT-SINK).
                    ;; The JSON output method with build-tree no (XSLT
                    ;; 3.0 §25.1's default for it) keeps the RAW
                    ;; sequence: a sequence sink instead of a tree
                    ;; (json-serialization arc, 2026-09-16).
                    ((eql :pieces) (if (json-raw-output-p (xslt-stylesheet-output-spec compiled))
                                       (nav:make-sequence-sink)
                                       (nav:make-piece-builder)))
                    (t (caller-result-sink result-sink))))
         (secondary-results (make-hash-table :test 'equal))
         (*principal-output-spec-override* nil)
         ;; XTDE1490's principal-URI bookkeeping (%CLAIM-PRINCIPAL-URI)
         (*principal-uri-claim* (make-principal-uri-claim builder))
         (ctx (make-transform-context
                :stylesheet compiled
                ;; Never rebound; resolves an xsl:override rule's
                ;; :USING-PACKAGE-ROOT home marker at runtime.
                :principal-stylesheet compiled
                :context-node source-root
                :position 1
                :size 1
                :mode :default
                :result-documents secondary-results)))
    (let ((scope (make-transform-scope-for compiled builder
                   :source-root source-root
                   :base-uri resolved-base
                   :document-resolver document-resolver
                   :enable-dynamic-evaluation enable-dynamic-evaluation
                   :on-result-complete on-result-complete))
          ;; As in TRANSFORM (XSLT 3.0 §25.3.1): the base output URI, against
          ;; which an xsl:result-document href resolves. Absent here
          ;; until 2026-09-16, so a prepared transform's hrefs never
          ;; resolved and its current-output-uri was always empty.
          (cl-xml-vocabularies/fn::*base-output-uri* base-output-uri)
          (cl-xml-vocabularies/fn::*current-output-uri* base-output-uri))
      (call-with-transform-scope scope ctx parameters
        (lambda ()
          (apply-template-to-node source-root ctx
                                  :mode :default
                                  :position 1 :size 1)
          (let ((result (%note-principal-output-spec
                         (progn (principal-uri-check-after)
                                (principal-result-of builder finish secondary-results compiled)))))
            (when deliver-results
              (deliver-result-documents secondary-results compiled
                                        :base-output-uri base-output-uri))
            ;; the principal's completion, as TRANSFORM's (internal record of 2026-12-03)
            (signal-result-completed "" result compiled)
            ;; the caller's own nodes back, as TRANSFORM's (internal record of 2026-11-19)
            (values (nav:origin-value result)
                    compiled
                    secondary-results
                    nil ; TRANSFORM-PREPARED has no initial-function entry point
                    )))))))

(defun transform-to-string (stylesheet-node &optional source-node
                            &key parameters base-uri
                            initial-template initial-mode
                            (result-sink :pieces)
                            (document-resolver
                              (cl-xml-vocabularies/fn::xpath-runtime-document-resolver
                                cl-xml-vocabularies/fn:*xpath-runtime*))
                            language-version
                            xml-version
                            readings)
  "Run TRANSFORM against already-parsed nodes, then serialise the
   result tree per the stylesheet's xsl:output declaration. Returns a
   string.

   This is the recommended entry point for callers who want a string
   result and have their source document already in memory — for
   example, when operating on a part of a docx-document, a SAX-parsed
   stream, or any other pre-parsed DOM.

   LANGUAGE-VERSION is passed through to TRANSFORM unchanged; see its
   docstring for why it is a parameter rather than a reading of the
   stylesheet's version attribute. XML-VERSION too: the run's XML version
   (internal record of 2026-12-08), \"1.0\" or \"1.1\", or omitted to let the source decide.
   READINGS too: the reading profile of the run (internal record of 2026-12-09).

   For callers who only have XML source as strings, TRANSFORM-STRING
   is the even-smaller convenience that parses both inputs first.

   For callers who need the result DOM to continue processing (e.g.
   feed it into another transform, run XPath against it, embed it in
   a larger document), use TRANSFORM directly and handle serialisation
   themselves when the time comes to write to a stream or file."
  ;; `:finish :raw` — hand SERIALIZE-RESULT the piece records rather
  ;; than a materialised stp:document. It is safe unconditionally:
  ;; SERIALIZE-RESULT already materialises for itself when the output
  ;; spec needs the proxy chain, so this MOVES the conversion to the
  ;; point where it is known to be necessary instead of doing it on
  ;; every transform.
  ;;
  ;; ▶ Measured before this line existed: the XSLT 3.0 gate ran 856
  ;; materialisations and took the dependency-free serialiser ZERO
  ;; times. The fast path had been built, was correct, and was
  ;; unreachable — BUILDER-FINISH converted to STP before
  ;; SERIALIZE-RESULT could ever see a piece node. A fast path nothing
  ;; reaches costs exactly as much as not having one, and nothing in
  ;; the suite could say so, because the results were right either way.
  ;;
  ;; READINGS is bound here, around the serialisation too, not only
  ;; passed to TRANSFORM (internal record of 2026-12-09) — as an API door binds it, an error a
  ;; reading chose named by it (internal record of 2026-12-09, decision of 2026-12-09).
  (nav:with-reading-door (readings)
    (multiple-value-bind (result compiled)
        (transform stylesheet-node source-node
                   :parameters parameters :base-uri base-uri
                   :initial-template initial-template
                   :initial-mode initial-mode
                   :result-sink result-sink
                   :finish :raw
                   :document-resolver document-resolver
                   :language-version language-version
                   :xml-version xml-version)
      (serialize-result result
                        (xslt-stylesheet-output-spec compiled)
                        compiled))))

(defparameter +host-profiles+
  '((:browser
     ;; XSLT 1.0 §2.5: a version above 1.0 and below 2.0 forwards compatible
     (*xslt10-host-forwards-compatible* . t)
     ;; the html method %20-escapes a space in a URI attribute, as libxslt
     (cl-xml-vocabularies/dom::*html-uri-escape-space* . t)
     ;; fn:document recovers by ignoring a failed retrieval (XSLT 3.0 §20.1)
     (cl-xml-vocabularies/fn::*document-failures-ignored* . t)
     ;; XSLT 1.0 §12.1: an empty base node-set resolves no URI
     (cl-xml-vocabularies/fn::*document-empty-base-resolves-nothing* . t)
     ;; XSLT 1.0 §15: function-available() answers XSLT 1.0's set at 1.0
     (cl-xml-vocabularies/fn::*function-available-xslt10-set* . t)
     ;; browsers ship exsl:node-set alone of EXSLT: exsl:document, the
     ;; engine's one extension element, withheld (decision of 2026-11-29, internal record of 2026-11-29)
     (cl-xml-vocabularies/fn::*extension-elements-withheld* . t)))
  "THE NAMED HOST PROFILES (decision of 2026-11-29, internal record of 2026-11-29): each an alist of
   (SPECIAL . VALUE), the switches CALL-WITH-HOST-PROFILE binds. :browser is
   a 1.0 host's — the behaviours of internal record of 2026-11-28's drop-in profile (libxslt's
   in Blink and WebKit, TransforMiiX's in Firefox) that internal record of 2026-11-29 measured
   CL without, and since internal record of 2026-11-29 (decision of 2026-11-29) the withholding of the
   extension element no browser ships. Every switch is NIL by default, so the gate's answers are
   XSLT 3.0's; a host chooses the profile, the gate never does.")

(defun call-with-host-profile (profile thunk)
  "Call THUNK with the switches of PROFILE, a key of +HOST-PROFILES+
   (:browser), bound to its values — around a TRANSFORM, TRANSFORM-TO-STRING
   or a whole host session. An unknown PROFILE is an error, not the
   defaults."
  (let ((bindings (or (cdr (assoc profile +host-profiles+))
                      (error "call-with-host-profile: no host profile ~s (one of ~{~s~^, ~})"
                             profile (mapcar #'car +host-profiles+)))))
    (progv (mapcar #'car bindings) (mapcar #'cdr bindings)
      (funcall thunk))))

;;; ===================================================================
;;; Context interrogation (context-constructor arc, stage C, 2026-08)
;;; ===================================================================
;;;
;;; "Given a node and a template, what do the static and dynamic
;;; contexts hold?" — answerable WITHOUT a transform in flight, as a
;;; direct consequence of stages A and B: INSPECT-CONTEXTS runs stage
;;; A's transform-scope constructor and stage B's template-invocation-
;;; context constructor, then returns what they produced instead of
;;; running the template body. It is a PREFIX of production evaluation
;;; (construct-context, stop), not a parallel model of it — the same
;;; CALL-WITH-TRANSFORM-SCOPE and TEMPLATE-INVOCATION-CONTEXT a real
;;; transform calls, so there is nothing here that can drift from what
;;; production actually does. This is also, incidentally, the
;;; invocation primitive an XSpec-style harness needs: a scenario is
;;; this function's contexts plus a call to EXECUTE-TEMPLATE-BODY.
;;;
;;; NEVER discharges a pending context-item check (XPDY0002/XTTE0590):
;;; those exist to fire at the first genuine READ of `.` inside a
;;; running body, and inspection never runs one. DESCRIBE-CONTEXT-ITEM
;;; reports the pending check as data instead — the membrane's own
;;; distinction (a wrapper is evaluator bookkeeping, not a value)
;;; applies here too: an inspector that unwrapped it would be lying
;;; about what the body will actually see.

(defstruct inspected-static-context
  "What the STYLESHEET and (if given) TEMPLATE declare — read straight
   off the compiled IR, no evaluation. Answers 'what would apply here'
   independent of any particular source document or invocation."
  namespaces
  decimal-format-names
  imported-schema-uris
  global-context-item-type
  global-context-item-use
  template-name
  template-pattern
  template-mode
  template-context-item-type
  template-context-item-use
  template-params)

(defstruct inspected-dynamic-context
  "What ONE invocation's context actually holds, after stage A's
   transform-scope and (if a template was given) stage B's
   template-invocation-context have both run. CONTEXT-ITEM is a
   DESCRIBE-CONTEXT-ITEM plist, never the raw possibly-wrapped value —
   see the section comment on why this function does not discharge
   pending checks."
  context-item
  vars
  tunnel-vars
  position
  size
  mode
  globals)

(defun capture-dynamic-context (ctx &key globals)
  "An INSPECTED-DYNAMIC-CONTEXT snapshot of CTX — the one place this
   capture happens, so INSPECT-CONTEXTS's preview and a breakpoint's
   capture (MAKE-BREAKPOINT-OBSERVER) are STRUCTURALLY the same
   reading of a context rather than two hand-maintained copies that
   could drift apart the way this arc's own precedent (WITH-
   TRANSFORM-SCOPE's docstring) warns two copies always eventually do.

   GLOBALS is passed in rather than read from CTX because the two
   callers have it from different sources at the call site — INSPECT-
   CONTEXTS has a TRANSFORM-SCOPE object in hand (TRANSFORM-SCOPE-
   GLOBALS); MAKE-BREAKPOINT-OBSERVER's closure only ever sees CTX and
   reads *XSLT-GLOBAL-VARS* (bound by CALL-WITH-TRANSFORM-SCOPE around
   everything either can run inside) — not a difference in what the
   snapshot MEANS, only in what each caller already has."
  (make-inspected-dynamic-context
    :context-item (describe-context-item (transform-context-context-node ctx))
    :vars (transform-context-vars ctx)
    :tunnel-vars (transform-context-tunnel-vars ctx)
    :position (transform-context-position ctx)
    :size (transform-context-size ctx)
    :mode (transform-context-mode ctx)
    :globals globals))

(defun describe-context-item (raw)
  "RAW — a TRANSFORM-CONTEXT-CONTEXT-NODE value, possibly one of the
   context-constructor arc's own control artifacts — described as
   data rather than resolved. Never signals: resolving would trigger
   exactly the XPDY0002/XTTE0590 checks inspection exists to preview
   without running.

   (:absent ...)        — xsl:context-item/xsl:global-context-item
                           use=\"absent\" is in force; a genuine READ
                           of `.` here would raise XPDY0002.
   (:deferred-typed ...) — a real item is present but its declared
                           `as=` type has not been checked yet; a
                           genuine read discharges DEFERRED-TYPED-
                           CONTEXT-ITEM-TYPE against DEFERRED-TYPED-
                           CONTEXT-ITEM-ITEM and raises XTTE0590 on
                           mismatch (RESOLVE-CONTEXT-ITEM-CHECKS,
                           src/eval/eval.lisp).
   (:none)               — no context item at all (NIL) and no
                           :required declaration forced an error at
                           construction time — only reachable for
                           :optional or when no template was given.
   (:present :item ...)  — an ordinary, unwrapped context item."
  (cond
    ((eq raw :absent)
     (list :kind :absent
           :reason "xsl:context-item or xsl:global-context-item use=\"absent\""))
    ((cl-xml-vocabularies/eval::deferred-typed-context-item-p raw)
     (list :kind :deferred-typed
           :item (cl-xml-vocabularies/eval::deferred-typed-context-item-item raw)
           :pending-check :XTTE0590
           :declared-type (cl-xml-vocabularies/eval::deferred-typed-context-item-type raw)))
    ((null raw) (list :kind :none))
    (t (list :kind :present :item raw))))

;;; ===================================================================
;;; Invocation trail — the dual-use consumer of *FOCUS-OBSERVER*
;;; (context-item-enforcement-2026-08 stage 4)
;;; ===================================================================
;;;
;;; The context-item checks and this trail are the SAME boundary data
;;; viewed twice: TEMPLATE-INVOCATION-CONTEXT already notifies *FOCUS-
;;; OBSERVER* with the context AFTER its own enforcement has run
;;; (:ABSENT / a DEFERRED-TYPED-CONTEXT-ITEM / a real item all
;;; already distinguishable via
;;; DESCRIBE-CONTEXT-ITEM), so nothing about *FOCUS-OBSERVER*'s own
;;; 3-argument (ctx kind template) signature needed to change — a
;;; consumer that wants "what did this invocation boundary decide"
;;; already has everything it needs from the existing call. What was
;;; missing was a CONSUMER: something that collects these events into
;;; a trail and something that renders one for a human.
;;;
;;; Two consumers: xslt30-driver.lisp appends a trail to a FAILING
;;; test's payload (the same "compute nothing extra unless something
;;; already went wrong" discipline CHECK-ASSERT-XPATH's failure-only
;;; result preview uses — inspection-enhancements-2026-08 item 1); a
;;; stylesheet author gets FORMAT-INVOCATION-EVENT directly from the
;;; REPL or a debugging session (engine-debug skill).

(defstruct invocation-trail-event
  "One *FOCUS-OBSERVER* notification, captured as data: KIND is the
   establishing instruction's identity (see *FOCUS-OBSERVER*'s own
   docstring); TEMPLATE-NAME/TEMPLATE-HAS-PATTERN-P describe TMPL,
   both NIL for the ~19 interior focus-change sites, which have no
   template of their own; CONTEXT is DESCRIBE-CONTEXT-ITEM's plist —
   already membrane-safe, never a raw control artifact."
  kind template-name template-has-pattern-p context)

(defun capture-invocation-event (ctx kind tmpl)
  (make-invocation-trail-event
    :kind kind
    :template-name (and tmpl (xslt-template-name tmpl))
    :template-has-pattern-p (and tmpl (and (xslt-template-pattern tmpl) t))
    :context (describe-context-item (transform-context-context-node ctx))))

(defun make-invocation-trail-collector ()
  "Returns (values OBSERVER TRAIL-FN). OBSERVER is a *FOCUS-OBSERVER*
   closure — bind it there to start collecting. TRAIL-FN, called with
   no arguments, returns everything collected SO FAR, oldest first —
   callable from inside a HANDLER-CASE clause around the transform, so
   a trail leading up to a signalled error is still available after
   the signal unwinds past the focus site that would have appended the
   next event."
  (let ((events '()))
    (values
      (lambda (ctx kind tmpl)
        (push (capture-invocation-event ctx kind tmpl) events))
      (lambda () (reverse events)))))

(defun format-invocation-event (event)
  "One human-readable line for EVENT. The developer-facing half of the
   dual-use thesis: the same boundary data an enforcement check
   consults, rendered for a stylesheet author reading a trace instead
   of fed back into a pass/fail decision."
  (let ((ctx (invocation-trail-event-context event)))
    (format nil "~(~A~)~@[ ~A~]: ~A"
            (invocation-trail-event-kind event)
            (invocation-trail-event-template-name event)
            (case (getf ctx :kind)
              (:absent "context item absent (declared use=\"absent\")")
              (:deferred-typed
               (format nil "context item ~A (type check pending: ~A)"
                       (let ((it (getf ctx :item)))
                         (if (cl-xml-vocabularies/dom:node-p it) (brief-node it)
                             (princ-to-string it)))
                       (getf ctx :pending-check)))
              (:none "no context item")
              (:present
               (format nil "context item ~A"
                       (let ((it (getf ctx :item)))
                         (if (cl-xml-vocabularies/dom:node-p it) (brief-node it)
                             (princ-to-string it)))))
              (t "context item: unrecognized shape")))))

(defun format-invocation-trail (events &key (limit 20))
  "EVENTS through FORMAT-INVOCATION-EVENT, one per line, oldest first.
   LIMIT caps how many trailing events are shown (the ones nearest a
   failure are the useful ones) — a note names how many were dropped,
   never a silent truncation."
  (let* ((n (length events))
         (shown (if (> n limit) (last events limit) events)))
    (format nil "~{  ~A~%~}~@[  … ~D earlier event~:P not shown~]"
            (mapcar #'format-invocation-event shown)
            (and (> n limit) (- n limit)))))

;;; ===================================================================
;;; Source-node breakpoints (xpath-breakpoint-2026-08, reading 1)
;;; ===================================================================
;;;
;;; "Given a failing test, what does the context ACTUALLY hold at the
;;; point things go wrong" — INSPECT-CONTEXTS answers that at a
;;; template's ENTRY; a breakpoint answers it at whichever entry the
;;; focus happens to reach a node matching a supplied XPath, without
;;; the caller having to already know which template that is.
;;;
;;; A breakpoint is one CONSUMER of the general focus-observer seam
;;; (*FOCUS-OBSERVER*, src/xslt/instructions.lisp): ESTABLISH-FOCUS
;;; notifies it at every interior focus change, and TEMPLATE-
;;; INVOCATION-CONTEXT at every template entry — the one place where
;;; the context item becomes FINAL, after the :ABSENT/deferred-typed
;;; decision, which is why the template path observes there rather
;;; than where its focus is first copied.
;;;
;;; MAKE-BREAKPOINT-OBSERVER closes over an EQ node set (the
;;; breakpoint XPath is evaluated ONCE, up front — never re-evaluated
;;; per focus change), so an armed run costs a hash lookup and an
;;; unarmed one costs a variable read and a NIL test.

(define-condition breakpoint-hit (error)
  ((node :initarg :node :reader breakpoint-hit-node)
   (static :initarg :static :reader breakpoint-hit-static)
   (dynamic :initarg :dynamic :reader breakpoint-hit-dynamic)
   (establishing-instruction :initarg :establishing-instruction :initform nil
                             :reader breakpoint-hit-establishing-instruction))
  (:report (lambda (c stream)
             (format stream "breakpoint hit at ~a (~a)"
                     (breakpoint-hit-node c)
                     (or (breakpoint-hit-establishing-instruction c) :unknown))))
  (:documentation
   "Signalled by MAKE-BREAKPOINT-OBSERVER's closure on the first focus
    whose (unwrapped, undischarged) context item is in its node set.
    An ERROR, not a plain CONDITION: halt-at-first-hit means unwinding
    out of the transform, and INVOKE-TEMPLATE-SCENARIO's HANDLER-CASE
    is the one place that unwind is expected to land. STATIC/DYNAMIC
    are INSPECTED-STATIC-CONTEXT / INSPECTED-DYNAMIC-CONTEXT — the
    same structs INSPECT-CONTEXTS returns, and DYNAMIC is built by the
    same CAPTURE-DYNAMIC-CONTEXT INSPECT-CONTEXTS calls — so a
    breakpoint capture and an INSPECT-CONTEXTS preview read
    identically BY CONSTRUCTION, not by two call sites happening to
    agree. ESTABLISHING-INSTRUCTION is *FOCUS-OBSERVER*'s KIND — which
    construct put the focus here (:FOR-EACH-GROUP, :TEMPLATE-ENTRY,
    …), the distinction a node alone cannot make when several
    constructs visit it."))

(defun breakpoint-underlying-item (ctx)
  "The real node CTX's context item denotes, UNWRAPPING but never
   DISCHARGING (see DESCRIBE-CONTEXT-ITEM's own note) — a breakpoint
   matcher is an observer; forcing XTTE0590 here would perturb the
   very evaluation it is reporting on. :ABSENT has no node to be at
   and never matches; NIL likewise."
  (let ((raw (transform-context-context-node ctx)))
    (cond
      ((eq raw :absent) nil)
      ((cl-xml-vocabularies/eval::deferred-typed-context-item-p raw)
       (cl-xml-vocabularies/eval::deferred-typed-context-item-item raw))
      (t raw))))

(defun make-breakpoint-observer (nodes &key kinds)
  "A *FOCUS-OBSERVER* closure halting at the first focus whose
   underlying item is in NODES (an EQ hash-table). KINDS, when
   non-NIL, restricts which establishing constructs count — the
   answer to \"break when for-each-group visits this node, not when
   the sort key does\"; NIL means any.

   Captures via the same INSPECT-STATIC-CONTEXT / DESCRIBE-CONTEXT-
   ITEM the file's other interrogation surface uses. GLOBALS reads
   *XSLT-GLOBAL-VARS* (bound by CALL-WITH-TRANSFORM-SCOPE around
   everything an observer can run inside) rather than a TRANSFORM-
   SCOPE object, which an observer never sees — it is handed a
   context, not a scope."
  (lambda (ctx kind tmpl)
    (when (or (null kinds) (member kind kinds))
      (let ((item (breakpoint-underlying-item ctx)))
        (when (and item (gethash item nodes))
          (error 'breakpoint-hit
                 :node item
                 :establishing-instruction kind
                 :static (inspect-static-context
                           (transform-context-stylesheet ctx) tmpl)
                 :dynamic (capture-dynamic-context ctx :globals *xslt-global-vars*)))))))

(defun compile-break-nodes (break-at source-root ctx)
  "BREAK-AT — an XPath string, or a list of them — evaluated ONCE
   against SOURCE-ROOT: a breakpoint names a place in the SOURCE
   document the focus may visit, independent of what item this
   particular invocation runs against (which is why SOURCE-ROOT, not
   CTX's own context item, is the evaluation root). CTX supplies VARS
   (global variables are in scope for a breakpoint expression) and
   STYLESHEET (namespace/name resolution) via a throwaway focus copy.
   Every resulting node, across all supplied expressions, folds into
   ONE EQ set. Returns NIL when BREAK-AT is NIL."
  (when break-at
    (let ((set (make-hash-table :test 'eq))
          (probe-ctx (copy-transform-context ctx)))
      (setf (transform-context-context-node probe-ctx) source-root
            (transform-context-position probe-ctx) 1
            (transform-context-size probe-ctx) 1)
      (dolist (xpath (if (listp break-at) break-at (list break-at)))
        (let* ((ir (compile-xpath xpath))
               (val (eval-xpath-in-context ir probe-ctx))
               (items (cond ((null val) nil)
                            ((seq:xpath-range-p val) (seq:materialize val))
                            ((listp val) val)
                            (t (list val)))))
          (dolist (item items)
            (when (nav:node-p item) (setf (gethash item set) t)))))
      set)))

(defun resolve-inspect-template (template compiled)
  "TEMPLATE for INSPECT-CONTEXTS: an XSLT-TEMPLATE struct (used as
   given), NIL (no template — dynamic context reports the bare
   invocation focus), or a name string looked up in COMPILED's named
   templates — first verbatim (already-resolved `Q{uri}local`, or a
   caller-side literal), then resolved as `prefix:local` against the
   stylesheet's own static namespaces (the same direction TRANSFORM
   resolves a caller-supplied :initial-template)."
  (etypecase template
    (null nil)
    (xslt-template template)
    (string
     (or (gethash (cl-xml-vocabularies/eqname:name-symbol template)
                  (xslt-stylesheet-named-templates compiled))
         (multiple-value-bind (uri local)
             (expanded-function-name template (xslt-stylesheet-static-namespaces compiled))
           (and uri (plusp (length uri))
                (gethash (format nil "Q{~a}~a" uri local)
                         (xslt-stylesheet-named-templates compiled))))
         (xslt-error "inspect-contexts: no named template ~s" template)))))

(defun inspect-static-context (compiled tmpl)
  (make-inspected-static-context
    :namespaces (xslt-stylesheet-static-namespaces compiled)
    :decimal-format-names
      (let ((names nil))
        (maphash (lambda (k v) (declare (ignore v)) (push k names))
                 (or (xslt-stylesheet-decimal-formats compiled)
                     (load-time-value (make-hash-table :test 'equal))))
        names)
    :imported-schema-uris
      (mapcar #'xsd:xsd-vocabulary-uri (xslt-stylesheet-imported-schemas compiled))
    :global-context-item-type (xslt-stylesheet-global-context-item-type compiled)
    :global-context-item-use (xslt-stylesheet-global-context-item-use compiled)
    :template-name (and tmpl (xslt-template-name tmpl))
    :template-pattern (and tmpl (xslt-template-pattern tmpl))
    :template-mode (and tmpl (xslt-template-mode tmpl))
    :template-context-item-type (and tmpl (xslt-template-context-item-type tmpl))
    :template-context-item-use (and tmpl (xslt-template-context-item-use tmpl))
    :template-params (and tmpl (xslt-template-params tmpl))))

(defun inspect-contexts (stylesheet-node source-node
                         &key template item parameters base-uri
                         static-parameters)
  "The static and dynamic contexts that WOULD hold at TEMPLATE's entry
   against SOURCE-NODE, without running TEMPLATE's body — or, with no
   TEMPLATE, the bare invocation focus a transform would establish.

   STYLESHEET-NODE, SOURCE-NODE, PARAMETERS, BASE-URI, STATIC-
   PARAMETERS as in TRANSFORM. TEMPLATE selects the template whose
   declared xsl:context-item requirement to interrogate — see
   RESOLVE-INSPECT-TEMPLATE for the accepted shapes. ITEM is the node
   (or atomic value) to interrogate as the context item; defaults to
   SOURCE-NODE's stripped root, exactly what an ordinary invocation
   would supply — pass a node obtained from a PRIOR XPath evaluation
   to ask \"what would the contexts look like if THIS were the
   context item here\".

   Runs stage A's transform-scope constructor (so global variables ARE
   evaluated — the completed context is the honest answer to what a
   template actually sees, not an unevaluated scaffold) and, when
   TEMPLATE is given, stage B's template-invocation-context. Neither
   TEMPLATE's body nor any other instruction ever executes; the result
   sink is a disposable, discarded builder (global variable
   initialisers that construct nodes still need one — see WITH-
   TRANSFORM-SCOPE's/TRANSFORM-SCOPE's own note on why the sink binds
   before globals evaluate).

   Returns (values inspected-static-context inspected-dynamic-context)."
  (let* ((compiled (compile-stylesheet stylesheet-node :base-uri base-uri
                                                       :static-parameters
                                                       static-parameters))
         (resolved-base
           (or base-uri
               (when (eq (nav:node-type stylesheet-node) :document)
                 (let ((u (nav:base-uri stylesheet-node)))
                   (and u (uri-to-module-pathname u))))
               (make-pathname :defaults (host:default-directory)
                              :name nil :type nil)))
         (source-root (strip-source-tree (strip-input-annotations-per-stylesheet source-node compiled) compiled))
         (tmpl (resolve-inspect-template template compiled))
         ;; Disposable: an inspection has no result the caller wants
         ;; back through the sink — only via the returned contexts.
         (builder (nav:make-piece-builder))
         (ctx (make-transform-context
                :stylesheet compiled
                :principal-stylesheet compiled
                :context-node (or item source-root)
                :position 1
                :size 1
                :mode :default
                :result-documents (make-hash-table :test 'equal)))
         (scope (make-transform-scope-for compiled builder
                  :source-root source-root
                  :base-uri resolved-base
                  :enable-dynamic-evaluation nil)))
    (call-with-transform-scope scope ctx parameters
      (lambda ()
        (let ((invocation-ctx
                (if tmpl
                    (note-template-entry (template-invocation-context tmpl ctx) tmpl)
                    ctx)))
          (values
            (inspect-static-context compiled tmpl)
            (capture-dynamic-context invocation-ctx
              :globals (transform-scope-globals scope))))))))

(defun invoke-template-scenario (stylesheet-node source-node template
                                 &key item with-params global-parameters
                                      base-uri static-parameters
                                      break-at break-kinds)
  "Run TEMPLATE's body against ITEM as the context item, DISCHARGING
   (rather than previewing — contrast INSPECT-CONTEXTS) whatever
   xsl:context-item check the invocation carries, and returning the
   XDM sequence the body constructed.

   The production sibling stage C's own docstring named: same stage-A
   transform-scope constructor, same stage-B TEMPLATE-INVOCATION-
   CONTEXT, but this time running the body all the way through instead
   of stopping after the contexts are built — a scenario genuinely IS
   \"C's contexts + EXECUTE-TEMPLATE-BODY\" (or, here, its value-
   collecting cousin — see the ITEMS note below), and this function is
   that composition, named for its actual first consumer.

   That consumer: docs/xspec-harness-spec.md §4.2's \"template with
   x:context supplying the context item\" scenario shape — an XSpec
   `x:call template=` alongside `x:context` invokes exactly this,
   nothing more. Built now as the seam; the harness ITSELF (the
   `.xspec` parser, the report comparator, the checked-in goldens, and
   `test/xspec-driver.lisp` that will call this) is the separate,
   larger, staged build the spec's sessions B/C/D cover and this
   function does not attempt.

   ITEM defaults to NIL — NO context item — matching xspec-harness-spec.md §7's own
   TransformInvocation design: \"template and function have NO context
   item unless one is supplied explicitly ... x:context alongside
   x:call template= supplies it; absent means absent\". This is NOT
   TRANSFORM's convention (which always seeds from the source
   document); a scenario without x:context genuinely has nothing, and
   a body that reads `.` there gets XPDY0002/XTTE3090 for real,
   exactly as a real XSpec run under Saxon would report it.

   WITH-PARAMS: (name-string . value) conses bound as the template's
   xsl:param values — non-tunnel only, matching `x:param`'s v1 subset
   (xspec-harness-spec.md §4.1: XSpec's own format has no tunnel-param construct). Bound via
   BIND-TEMPLATE-PARAMS! (factored out of RUN-TEMPLATE-WITH-PARAMS for
   this call site), so the existing default-evaluation and
   XTDE0700-on-missing-required behaviour applies exactly as it does
   to any other invocation.
   GLOBAL-PARAMETERS: as TRANSFORM's :parameters — `x:description`'s
   global x:param/x:variable overrides.

   Returns the sequence TEMPLATE's body constructs, via COLLECT-
   CONSTRUCTOR-ITEMS — the same 'run a body, get its XDM items' solver
   xsl:where-populated and xsl:perform-sort already share, chosen over
   an RTF because an RTF space-joins adjacent atomics into one text
   node before the caller ever sees them as individual items, which
   would silently defeat exactly the atomic/sequence result shapes
   xspec-harness-spec.md §4.3 and its §8's law 8 (\"function returning an atomic, a sequence of
   atomics, a map, a node\") need distinguishable. NAMED RESIDUAL: this
   does not thread EXECUTE-TEMPLATE-BODY's cross-package scoping
   (xsl:use-package's home-package globals/component-binding switch —
   see that function's own docstring) — v1's fixture subset (xspec-harness-spec.md §4) has
   no package construct, so this is out of scope for THIS build, not
   silently wrong for the cases the harness actually exercises.

   BREAK-AT (xpath-breakpoint-2026-08): an XPath string, or list of
   them, evaluated once against SOURCE-NODE's stripped root before the
   body runs (COMPILE-BREAK-NODES). If the focus ever reaches one of
   the matched nodes — at a template entry (this scenario's own, or
   any nested call-template/apply-templates/next-match/apply-imports)
   or at any interior focus change (xsl:for-each, for-each-group and
   its grouping keys, iterate, analyze-string, copy/@select,
   source-document, an accumulator rule) — evaluation halts there and
   this function returns (values NIL breakpoint-hit-condition) instead
   of (values result NIL). The condition carries STATIC/DYNAMIC
   contexts captured the same way INSPECT-CONTEXTS reports them
   (BREAKPOINT-HIT-STATIC/-DYNAMIC/-NODE), plus BREAKPOINT-HIT-
   ESTABLISHING-INSTRUCTION — WHICH construct put the focus there —
   to compare against what the scenario's expectation implies should
   hold. BREAK-KINDS, a list of those instruction keywords, narrows
   the breakpoint to particular constructs (\"break when for-each-group
   visits this node, not when the grouping key does\"); NIL means any.
   Omit BREAK-AT (the default) for zero cost: no set is built, no
   observer is installed, and each focus change costs one variable
   read and a NIL test."
  (let* ((compiled (compile-stylesheet stylesheet-node :base-uri base-uri
                                                       :static-parameters
                                                       static-parameters))
         (resolved-base
           (or base-uri
               (when (eq (nav:node-type stylesheet-node) :document)
                 (let ((u (nav:base-uri stylesheet-node)))
                   (and u (uri-to-module-pathname u))))
               (make-pathname :defaults (host:default-directory)
                              :name nil :type nil)))
         (source-root (strip-source-tree (strip-input-annotations-per-stylesheet source-node compiled) compiled))
         (tmpl (or (resolve-inspect-template template compiled)
                   (xslt-error "invoke-template-scenario: no template ~
                                given (TEMPLATE resolved to none)")))
         ;; The scenario's own result sink — global-variable
         ;; initialisers that construct nodes still need one to run
         ;; against, even though the scenario's OWN result never goes
         ;; through it (COLLECT-CONSTRUCTOR-ITEMS runs its own
         ;; per-instruction fragments independently). Disposable: an
         ;; XSpec scenario's result is a VALUE to compare, never a
         ;; document to serialize.
         (builder (nav:make-piece-builder))
         (ctx (make-transform-context
                :stylesheet compiled
                :principal-stylesheet compiled
                :context-node item
                :position 1
                :size 1
                :mode :default
                :result-documents (make-hash-table :test 'equal)))
         (scope (make-transform-scope-for compiled builder
                  :source-root source-root
                  :base-uri resolved-base
                  :enable-dynamic-evaluation nil)))
    (handler-case
        (values
          (call-with-transform-scope scope ctx global-parameters
            (lambda ()
              ;; Globals are bound in CTX.VARS by this point (§the
              ;; scope's own two-phase order — CALL-WITH-TRANSFORM-
              ;; SCOPE completed phase 2 before invoking this thunk),
              ;; so a breakpoint expression referencing a global
              ;; variable resolves correctly.
              (let* ((nodes (compile-break-nodes break-at source-root ctx))
                     (*focus-observer*
                       (when nodes
                         (make-breakpoint-observer nodes :kinds break-kinds))))
                ;; the invocation context before the parameters, as
                ;; EXEC-CALL-TEMPLATE makes it (internal record of 2026-12-05 C2)
                (let ((invocation-ctx (template-invocation-context tmpl ctx)))
                  (bind-template-params! tmpl invocation-ctx with-params)
                  (collect-constructor-items
                    (xslt-template-body tmpl)
                    (note-template-entry invocation-ctx tmpl))))))
          nil)
      (breakpoint-hit (c) (values nil c)))))


;;; --- fn:serialize door (gap-41) -------------------------------------
;;; One serializer, two callers: transform output and fn:serialize.

(defun %refuse-unserializable-item (item)
  "Serialization 3.1 §2's sequence normalization, for the output methods
that perform it: an attribute or namespace node, a function item or a map
in the normalized sequence is err:SENR0001 (QT3 serialize-xml-002, -010,
-011, -012). Until 2026-10-03 an attribute serialized as nothing at all."
  (when (or (and (cl-xml-vocabularies/dom:node-p item)
                 (member (cl-xml-vocabularies/dom:node-type item) '(:attribute :namespace)))
            (cl-xml-vocabularies/fn:xpath-function-item-p item)
            (functionp item)
            (xm:xdm-map-p item))
    (error "err:SENR0001 — fn:serialize: ~:[a function item or map~;an attribute or namespace node~] cannot be serialized by this method"
           (cl-xml-vocabularies/dom:node-p item))))

(defun %serialized-items (value)
  "VALUE, the sequence fn:serialize is handed, as the list of its items: a
   lazy range or lazy sequence is its materialized items (SEQ:MATERIALIZE),
   an array stays ONE item. Serialization 3.1 §2 normalizes the ITEMS of the
   input sequence, so `1 to 10' is ten of them; until 2026-10-09 a range
   reached the writer as one object and was written `(1 to 10)' (QT3
   Serialization-text-13, K2-Serialization-13, Serialization-adaptive-29).
   Only a WHOLE value can be lazy: sequence construction materializes the
   ranges it concatenates — `(0, 1 to 2)' evaluates to (0 1 2) — so a
   branch for a range inside the list measured unreachable (falsified
   inert) and is not here."
  (cond ((null value) nil)
        ((consp value) value)
        ((or (cl-xml-vocabularies/sequences:xpath-range-p value)
             (cl-xml-vocabularies/sequences:xpath-lazy-seq-p value))
         (copy-list (cl-xml-vocabularies/sequences:materialize value)))
        (t (list value))))

(defun serialize-items-for-fn (nodes params &aux element-spec)
  "Serialize an item()* sequence to a string for fn:serialize.
   Atomic items serialize as their string value; nodes go through
   the result serializer. A document node serializes its children
   (the fragment case), so fn:serialize of a constructed element
   yields just that element."
  ;; Serialization 3.1 §9: "Sequence normalization is not performed for
  ;; this output method" — the JSON output method takes the raw
  ;; sequence, so it is dispatched BEFORE the per-item loop below, which
  ;; is that normalization (2026-09-16; until then `serialize($map,
  ;; map{'method':'json'})' reached TO-XPATH-STRING and raised FOTY0013).
  ;; an element's parameters, every one (PARAMETER-ELEMENT-OUTPUT-SPEC);
  ;; the plist keeps what the json / adaptive branch reads
  (let ((element (getf params :parameter-element)))
    (when element
      (setf params (parameter-element-params element)
            element-spec (parameter-element-output-spec element))
      ;; its character map, as the map form's below (L2, 2026-10-09)
      (when (getf params :character-map-entries)
        (setf (xslt-output-spec-character-map-entries element-spec)
              (getf params :character-map-entries)))))
  ;; …and a map's, through the same parser (PARAMETER-MAP-OUTPUT-SPEC), its
  ;; character map from the plist
  (let ((map (getf params :parameter-map)))
    (when map
      (setf element-spec (parameter-map-output-spec map))
      (when (getf params :character-map-entries)
        (setf (xslt-output-spec-character-map-entries element-spec)
              (getf params :character-map-entries)))))
  ;; the JSON and adaptive methods read their keys from the output spec as
  ;; an xsl:output's are read (JSON-PARAMS-FROM-SPEC): the character map as
  ;; the table they apply, which an element's or map's
  ;; :CHARACTER-MAP-ENTRIES alone never became (L2, 2026-10-09; QT3
  ;; Serialization-json-34..39)
  (when (and element-spec (member (getf params :method) '(:json :adaptive)))
    (setf params (append (json-params-from-spec element-spec) params)))
  (setf nodes (%serialized-items nodes))
  ;; spec:ser-40#csv-output “CSV Output Method”: `Sequence normalization is not
  ;; performed for this output method' either — the raw value, through the
  ;; raw doors' one dispatch (afl-q5 Q5C, 2026-10-18)
  (when (csv-output-method-p (getf params :method))
    (return-from serialize-items-for-fn
      (serialize-raw-items nodes (or element-spec (make-xslt-output-spec :method :csv)))))
  (when (member (getf params :method) '(:json :adaptive))
    (return-from serialize-items-for-fn
      (let ((items nodes))
        (if (eq (getf params :method) :adaptive)
            (serialize-adaptive-items items params)
            (serialize-json-items items params)))))
  (let* ((items ;; Serialization 3.1 §2 Sequence Normalization: `Each
                ;; item in the sequence that is an array is flattened by
                ;; calling the function array:flatten() before being
                ;; copied.' — that function, the owner of the walk. Until
                ;; 2026-10-09 an array met the per-item loop whole and was
                ;; atomized: FOTY0013 (QT3 Serialization-xhtml-41); until
                ;; 2026-10-08 a walk of this function's own took a member
                ;; range for one item, so `serialize([1 to 3])' was
                ;; "(1 to 3)".
                (array-ns::|flatten| nodes))
         (spec (if element-spec
                   ;; fn:serialize's own default stands unless declared
                   (progn
                     (unless (member "omit-xml-declaration" (xslt-output-spec-declared element-spec)
                                     :test #'equal)
                       (setf (xslt-output-spec-omit-xml-declaration element-spec) t))
                     element-spec)
                   (apply #'make-xslt-output-spec
                          (append params
                                  (unless (getf params :omit-xml-declaration)
                                    (list :omit-xml-declaration t)))))))
    (mapc #'%refuse-unserializable-item items)
    ;; ONE result tree for the whole sequence, serialized once, so the
    ;; method's rules judge the sequence (2026-10-09, S2) — until then each
    ;; item was its own document, and SEPM0004 (`if the instance of the data
    ;; model contains text nodes or multiple element nodes as children of
    ;; the root node', %CHECK-XML-PARAMETERS) could never see two elements
    ;; (QT3 Serialization-026, -028).
    ;; the result as written: until 2026-10-09 a right-trim of newlines,
    ;; left from the STP serializer that ended its output with one (gap 41),
    ;; cut the value's OWN trailing newline. Serialization 3.1's
    ;; serialization phases keep it: for the text method `The string value of the new text
    ;; node is the string value of the document node that was produced by
    ;; sequence normalization' (QT3 Serialization-text-11, K2-Serialization-11)
    (serialize-result (%normalized-sequence-document
                       items (xslt-output-spec-item-separator spec))
                      spec nil)))

(defun %normalized-sequence-document (items separator)
  "ITEMS — arrays already flattened (S1) — as the document node Serialization
   3.1 §2 Sequence Normalization ends in: `construct a new sequence, S7,
   that consists of a single document node and copy all the items in the
   sequence, which are all nodes, as children of that document node.'
   On the way: an atomic item cast to xs:string (S2); `If the item-separator
   serialization parameter is absent, then for each subsequence of adjacent
   strings in S2, copy a single string … each separated by a single space',
   else SEPARATOR between each pair of items (S3); a string a text node
   (S4); a document node its children (S5: SINK-COPY of a document node
   copies its children); adjacent text merged and empty text dropped (S6:
   the piece builder merges a text run and writes no empty one). Through a
   PIECE builder and SINK-COPY, which take any navigator backend (gap41)."
  (let ((builder (nav:make-piece-builder))
        (previous-atomic nil))
    (let ((nav:*sink* builder))
      (loop for item in items
            for first = t then nil
            do (let ((atomic (not (cl-xml-vocabularies/dom:node-p item))))
                 ;; S3: the separator between every pair, or a space
                 ;; between two adjacent strings
                 (cond (separator (unless first (nav:sink-text separator)))
                       ((and atomic previous-atomic) (nav:sink-text " ")))
                 ;; a copied document node gives its children (PB-APPEND-COPY)
                 (if atomic
                     (nav:sink-text (cl-xml-vocabularies/fn::to-xpath-string item))
                     (nav:sink-copy item))
                 (setf previous-atomic atomic))))
    (nav:piece-builder-root builder)))

(eval-when (:load-toplevel :execute)
  (setf cl-xml-vocabularies/fn::*serialize-hook* 'serialize-items-for-fn))

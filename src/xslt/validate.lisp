;;;; validate.lisp — the stylesheet STATIC VALIDATION pass.
;;;;
;;;; WHY THIS EXISTS
;;;;
;;;; The XSLT30TS `error` set is 579 cases: 422 failing, 40 passing —
;;;; the largest cluster in the suite. Bucketed, 65% of the failures
;;;; are "expected error XTSE…, transform succeeded". The suite's own
;;;; stylesheets print the diagnosis: `Error not detected!`
;;;;
;;;; It does NOT collapse to one rule the way the FORX0002 cluster did
;;;; (190 failures, one missing grammar). 220 XTSE failures spread
;;;; across 77 DISTINCT codes. But it has ONE CAUSE: the compiler
;;;; compiles what it recognises and ignores the rest, so every static
;;;; validity rule in the spec is a check with no home. One
;;;; architectural absence, expressed as 77 codes.
;;;;
;;;; This is the home.
;;;;
;;;; THE BINDING CONSTRAINT. A validation pass can only lose. The gate
;;;; is 34,382 passing cases and the survey 5,327; a rule that falsely
;;;; rejects a valid stylesheet is far worse than a missing check. So
;;;; every rule here ships under two conditions:
;;;;
;;;;   1. it is grounded in a corpus case, not in recollection of the
;;;;      spec — 77 codes is well past what can be stated accurately
;;;;      from memory, and this session already produced four
;;;;      over-generalisations from single samples;
;;;;   2. it cannot fire on a stylesheet the engine currently accepts,
;;;;      which is checked by running the gate and the survey, not
;;;;      argued.
;;;;
;;;; WHY NOT VALIDATE ATTRIBUTES YET. The obvious first rule is "this
;;;; attribute is not allowed on this element" (XTSE0090), and the
;;;; obvious source is the compiler's own `attr-value` calls, which
;;;; state exactly which attributes each handler reads. That set is a
;;;; SUBSET of what the spec allows — an attribute the spec permits and
;;;; this engine ignores is valid, and validating against the compiler
;;;; would reject it. The vocabulary in src/vocab/xslt-elements.lisp
;;;; carries element names only. Declaring per-element attribute models
;;;; there is the next increment, and it is data, not conditions.

(in-package #:cl-xml-vocabularies/xslt)

;;; ===================================================================
;;; The rule table
;;; ===================================================================

(defstruct validation-rule
  "One static-validity rule, DECLARED rather than inlined.

   77 hand-written conditions scattered through the compiler is the
   maintained-list failure this project keeps finding: nothing can
   enumerate them, count them, or check them against the corpus. A
   table can be asked what it covers."
  (code nil :type (or null keyword))     ; the XTSE code it raises
  ;; Higher runs FIRST. The first complaint wins, so order IS
  ;; precedence — and a schema-derived rule is general by
  ;; construction, which makes it an obstacle to every specific rule
  ;; covering the same ground. Measured: `want XTSE0740 got XTSE0020`,
  ;; `want XTSE0260 got XTSE0010`, `want XTSE1650 got XTSE0010` — all
  ;; three the corpus asking for the precise error and getting the
  ;; general one that happened to be declared first. Presence was the
  ;; easy half of a validation pass; this is the other half, and it
  ;; gets worse with every rule added, so it belongs in the structure
  ;; rather than in the ordering of a file.
  (precedence 0 :type integer)
  (applies-to nil)                       ; element local-name, or NIL for any
  (description "" :type string)
  (evidence "" :type string)             ; the corpus case that grounds it
  (check nil))                           ; (element) -> message or NIL

(defparameter *validation-rules* '()
  "Every declared rule. Populated by DEFINE-VALIDATION-RULE below.")

(defparameter *validation-rule-index* (make-hash-table :test 'equal)
  "(CODE APPLIES-TO NAME) → the rule DEFINE-VALIDATION-RULE filed under
   it, so a redefinition replaces rather than duplicates. Reset with
   *VALIDATION-RULES* whenever this file loads.")

(defmacro define-validation-rule (code applies-to description evidence
                                  (element-var &key (precedence 0) name)
                                  &body body)
  "Declare a rule. BODY returns a message string to reject, NIL to pass.

   PRECEDENCE orders the rules — higher first, and the first complaint
   wins. A rule that names a SPECIFIC condition must outrank the
   schema-derived general ones, which would otherwise answer first and
   answer less precisely.

   A rule's IDENTITY is (CODE APPLIES-TO NAME). Redefining one — a
   single form evaluated again in a warm image, a mutant loaded over
   it — REPLACES it in place rather than adding a second copy beside
   the first: the list used to be pushed onto, so a mutant of the
   XTSE0260 rule stayed green while the original went on answering
   (specific-error-codes, 2026-09-27). NAME is needed only where CODE
   and APPLIES-TO do not already tell two rules apart (the five
   XTSE0010 rules); the gate's cell holds the rule count equal to the
   number of forms, so two forms sharing an identity cannot hide."
  (let ((rule (gensym "RULE")) (old (gensym "OLD")) (id (gensym "ID")))
    `(let* ((,rule (make-validation-rule
                    :code ,code
                    :applies-to ,applies-to
                    :description ,description
                    :evidence ,evidence
                    :precedence ,precedence
                    :check (lambda (,element-var)
                             (declare (ignorable ,element-var))
                             ,@body)))
            (,id (list ,code ,applies-to ,name))
            (,old (gethash ,id *validation-rule-index*)))
       (setf *validation-rules*
             (if (and ,old (member ,old *validation-rules* :test #'eq))
                 (substitute ,rule ,old *validation-rules* :test #'eq)
                 (cons ,rule *validation-rules*)))
       (setf (gethash ,id *validation-rule-index*) ,rule)
       ;; Re-sorted on every definition rather than at every element:
       ;; there are a handful of rules and thousands of elements.
       (setf *validation-rules*
             (stable-sort *validation-rules* #'>
                          :key #'validation-rule-precedence))
       ,rule)))

(defun xslt-static-error (code fmt &rest args)
  "Raise a static stylesheet error carrying its W3C code.

   The code goes in the MESSAGE prefix the same way the rest of the
   engine spells spec codes, so xsl:try/catch and the conformance
   drivers — both of which SELECT on the code — can see it."
  (error 'xslt-compilation-error
         :format-control "~a — ~?"
         :format-arguments (list (string code) fmt args)))

;;; ===================================================================
;;; Rules
;;; ===================================================================

(defvar *validating-version* 3.0
  "Effective XSLT version in scope during the walk.

   FORWARDS-COMPATIBLE PROCESSING: when a stylesheet declares a version
   HIGHER than this processor implements, unknown attributes and
   elements must be IGNORED, not rejected — that is the whole point of
   the version attribute. The XSLT30TS `forwards` set tests it with
   deliberate nonsense (`banana` on xsl:template, `enable-output-
   escaping` on xsl:text), and enforcing attribute models against it
   turned 10 passing cases into errors on the first run.

   The compiler has *COMPILE-EFFECTIVE-VERSION* for the same idea, but
   it is bound during compilation and this pass runs BEFORE that, so
   the walk carries its own.")

(defun element-declared-version (element)
  "The version ELEMENT declares, or NIL. `version` on an XSLT element,
   `xsl:version` on a literal result element."
  (let ((raw (or (attr-value element nil "version")
                 (attr-value element +xsl-namespace+ "version"))))
    ;; PARSE-VERSION-DECIMAL, never the Lisp reader: see its docstring
    ;; for the symbol it interned from stylesheet text (review of
    ;; item 17, 2026-08-24).
    (when raw (parse-version-decimal raw))))

(defun validating-as-xslt-30-p (&optional (version *validating-version*))
  "Is an element of effective VERSION judged by the static rules of the stylesheet's own
   schema — its attribute models, value spaces and content models? Only at 3.0 or below:
   above 3.0 a stylesheet is processed with forwards compatible behaviour (XSLT 3.0 §3.10
   Forwards Compatible Processing), and a region declaring 4.0 is not judged by a schema
   either (4.0 attributes are honoured by their compilers, each behind XSLT-40-COMPILE-P).

   DECOUPLED FROM THE DOOR (internal record of 2026-12-10, decision of 2026-12-06). Until then this asked
   `(not (xslt-40-compile-p version))' as well, so where the door gave a lower-version region
   XSLT 4.0's rules (switch 1 at processor-level, at the 4.0 level) the region was judged by
   no rules at all: internal record of 2026-12-06 measured 146 of xslt40-gate's 186 pass-to-fail rows under that
   reading as this suspension. Now a region at 3.0 or below is always judged; which rules
   judge it is VALIDATING-UNDER-XSLT-40-RULES-P's answer, and each rule XSLT 4.0 relaxes asks
   it. Every rule below that read `(<= *validating-version* 3.0)' asks this (2026-10-14)."
  (<= version 3.0))

(defun validating-under-xslt-40-rules-p (&optional (version *validating-version*))
  "Is an element of effective VERSION, 3.0 or below, judged by XSLT 4.0's static rules rather
   than XSLT 3.0's? Where the door gives such a region XSLT 4.0's rules (XSLT-40-COMPILE-P: the
   4.0 processor level, and switch 1 at a value that does), the validator checks it against
   them (decision of 2026-12-06's condition for reading D; internal record of 2026-12-10): every rule both versions state
   as before, the attribute models widened by XSLT 4.0's schema
   (+XSLT-40-ATTRIBUTE-ADDITIONS+), and each rule XSLT 4.0 relaxes in its 4.0 form
   (+XSLT-40-RELAXED-ATTRIBUTE-VALUES+, +XSLT-40-RELAXED-CONTENT-MODELS+,
   +XSLT-40-EMPTY-ELEMENTS+, +XSLT-40-DECLARATION-ADDITIONS+,
   +XSLT-40-LRE-ATTRIBUTE-ADDITIONS+, XTSE0740's visibility). NIL wherever the door is shut —
   the default reading at every level, any reading at the 3.0 level — so there the validator
   is XSLT 3.0's, as before."
  (and (<= version 3.0) (xslt-40-compile-p version) t))

(defun xslt-region-rule-names (names-30 table key)
  "NAMES-30, the names an XSLT 3.0 rule admits (KEY's attribute model, empty elements,
   declarations …) — and, in a region judged by XSLT 4.0's rules
   (VALIDATING-UNDER-XSLT-40-RULES-P), the names XSLT 4.0 adds: TABLE's row for KEY when KEY
   is a string ((KEY NAME …) rows), or TABLE itself when KEY is NIL (a flat list)."
  (if (validating-under-xslt-40-rules-p)
      (append names-30 (if key (cdr (assoc key table :test #'equal)) table))
      names-30))

(defun xslt-40-content-model (element)
  "In a region judged by XSLT 4.0's rules (VALIDATING-UNDER-XSLT-40-RULES-P), the content
   model +XSLT-40-RELAXED-CONTENT-MODELS+ gives xsl:ELEMENT, and T as the second value (the
   model NIL for an open one); NIL, NIL otherwise, and the 3.0 model stands."
  (let ((entry (and (validating-under-xslt-40-rules-p)
                    (assoc element +xslt-40-relaxed-content-models+ :test #'equal))))
    (values (cdr entry) (and entry t))))

(defun xslt-40-attribute-value-entry (element attribute)
  "In a region judged by XSLT 4.0's rules (VALIDATING-UNDER-XSLT-40-RULES-P), the (ATTRIBUTE .
   TYPE) entry +XSLT-40-RELAXED-ATTRIBUTE-VALUES+ gives xsl:ELEMENT's ATTRIBUTE — the 4.0 type
   XTSE0020 asks in place of the 3.0 one; NIL otherwise, and the 3.0 type stands."
  (and (validating-under-xslt-40-rules-p)
       (assoc attribute (cdr (assoc element +xslt-40-relaxed-attribute-values+ :test #'equal))
              :test #'equal)))

;;; XSL-ELEMENT-P moved to compiler.lisp (which loads first) when it
;;; became identity-based: it now asks the PACKAGE of the symbol
;;; NAV:NAME carries rather than comparing a namespace URI string, and
;;; it shares XSL-ELT's load-time vocabulary check with the two
;;; element-dispatch sites. Its ten callers below are unchanged.

(defun significant-children (element)
  "Element children plus non-whitespace text — what a content model sees."
  (remove-if (lambda (child)
               (case (nav:node-type child)
                 (:element nil)
                 (:text (whitespace-only-p (nav:string-value child)))
                 (t t)))
             (nav:child-nodes element)))

;; XTSE0010, grounded in error-0010a.xsl:
;;
;;   <xsl:template match="doc">
;;     <out/>
;;     <xsl:param name="p"/>      <- params must come FIRST
;;
;; This cannot fire on a stylesheet the engine currently accepts: a
;; conformant stylesheet never puts xsl:param after content, and the
;; check looks only at the direct children of the two elements whose
;; content model begins with a param list.
(define-validation-rule :XTSE0010 nil
  "xsl:context-item must be first, xsl:param must precede any other
   content, in a template or function"
  "XSLT30TS error/error-0010a.xsl"
  (element :name :context-item-and-params-first)
  ;; A context-item element whose PARENT is neither template nor
  ;; function is misplaced regardless of depth (context-item-906,
  ;; context-item-enforcement-2026-08 stage 3: nested inside
  ;; xsl:variable). The DIRECT-CHILDREN walk below only ever inspects
  ;; xsl:template/xsl:function's own children, so anything buried one
  ;; level deeper — inside xsl:variable, xsl:if, any instruction — was
  ;; invisible to it entirely; this is caught here instead, once, at
  ;; the context-item element's own visit, rather than teaching every
  ;; container element to recurse looking for one. Restricted to
  ;; "parent is neither" so the existing template-ordering and
  ;; function-direct-child checks below keep their own more specific
  ;; messages for the shapes they already cover correctly.
  (or
   (when (and (xsl-element-p element "context-item")
              (let ((parent (nav:parent-node element)))
                (not (and parent (or (xsl-element-p parent "template")
                                      (xsl-element-p parent "function"))))))
     "xsl:context-item is not permitted here (misplaced)")
   (when (or (xsl-element-p element "template")
             (xsl-element-p element "function"))
    ;; xsl:context-item (S1 remainder, 2026-08-21): a TEMPLATE-only
    ;; declaration (xsl:function's content model has no room for it),
    ;; ordered even before xsl:param — measured against the W3C
    ;; catalog's context-item-905..909, all XTSE0010: misplaced (after
    ;; a param or other content) or duplicated.
    (let ((seen-context-item nil) (seen-param nil) (seen-content nil)
          (template-p (xsl-element-p element "template")))
      (dolist (child (significant-children element) nil)
        (cond
          ;; xsl:function's content model has NO room for xsl:context-
          ;; item at all — ANY appearance is misplaced, not just an
          ;; ordering violation (context-item-907, measured: `f:t`'s
          ;; body opens with it, which the template-only ordering
          ;; check below would have waved through as "first child").
          ((and (not template-p) (xsl-element-p child "context-item"))
           (return "xsl:context-item is not permitted inside xsl:function"))
          ((and template-p (xsl-element-p child "context-item"))
           (cond
             (seen-context-item
              (return "xsl:context-item is duplicated"))
             ((or seen-param seen-content)
              (return "xsl:context-item must be the first child of xsl:template"))
             (t (setf seen-context-item t))))
          ((xsl-element-p child "param")
           (when seen-content
             (return (format nil "xsl:param appears after content in xsl:~a"
                             (nav:local-name element))))
           (setf seen-param t))
          (t (setf seen-content t))))))))

;;; ===================================================================
;;; The pass
;;; ===================================================================

(defun validate-element (element)
  "Apply every rule whose APPLIES-TO admits ELEMENT."
  (dolist (rule *validation-rules*)
    (let ((applies (validation-rule-applies-to rule)))
      (when (or (null applies) (xsl-element-p element applies))
        (let ((complaint (funcall (validation-rule-check rule) element)))
          (when complaint
            (xslt-static-error (validation-rule-code rule) "~a" complaint)))))))

(defun island-fallback-children (island version)
  "The children of the forwards-compatible ISLAND (an xsl: element XSLT
   3.0 does not define, under VERSION) that the walk still validates: its
   xsl:fallback children when VERSION is 4.0 or later — their effective
   version is then this processor's own (FALLBACK-EFFECTIVE-VERSION), so
   they are judged like any XSLT element — and none below 4.0, the 3.0
   reading, where the whole island is processed with forwards compatible
   behavior (2026-10-12). Whether VERSION is 4.0 is XSLT-40-COMPILE-P's
   answer (2026-10-14: this compared `(>= version 4)' itself)."
  (when (xslt-40-compile-p version)
    (remove-if-not (lambda (c) (and (eq (nav:node-type c) :element)
                                    (xsl-element-p c "fallback")))
                   (nav:child-nodes island))))

(defun validate-stylesheet (root)
  "Walk ROOT applying the declared static-validity rules.

   Runs BEFORE compilation so a static error is reported as one, rather
   than surfacing later as whatever the compiler happened to do with an
   invalid tree — several of the suite's `raised the WRONG error` cases
   are exactly that, including a raw `no applicable method` escaping
   where a type error was expected.

   (The code is deliberately not spelled here. The drift guard scans
   src/ for code-shaped tokens, and a code named in prose would either
   be counted as a raise site or have to be declared to silence it —
   declaring codes nothing raises, to satisfy a scanner, is exactly the
   drift the manifest exists to prevent.)"
  (labels ((forwards-compatible-island-p (node version)
             ;; An xsl: element XSLT 3.0 does not DEFINE, in a subtree
             ;; declaring a later version, is not an error and its
             ;; CONTENT is not processed at all — only its xsl:fallback
             ;; children are. Judging inside it rejects stylesheets that
             ;; are doing exactly what the spec says: forwards-204 wraps
             ;; <xsl:accumulator version="3.0"/> in <xsl:future
             ;; version="4.0">, and the accumulator is never a real
             ;; accumulator, so its empty content model is nobody's
             ;; business.
             ;; spec:xslt-30#forwards (implements) “XSLT 3.0 does not allow such elements to appear as part of a sequence constructor”
             ;;
             ;; DEFINED, not IMPLEMENTED (until 2026-09-04 this asked
             ;; XSL-ELEMENT-SYMBOL, the implemented set): an element XSLT
             ;; 3.0 defines and this processor lacks — xsl:merge; xsl:fork
             ;; was one until 2026-09-07 — is not a forwards-compatible
             ;; island whatever version it
             ;; declares; its content is validated like any other, and
             ;; the compiler then reports the limit. The one judgment
             ;; the validator and the compiler's COMPILE-UNKNOWN-XSL-
             ;; ELEMENT share is XSLT-DEFINED-ELEMENT-P, so they cannot
             ;; disagree about what XSLT is.
             (and (version-forwards-compatible-p version) ; above the processor's (X43a)
                  (equal (nav:namespace-uri node) +xsl-namespace+)
                  (not (xslt-defined-element-p (nav:local-name node)))))
           (walk (node)
             (when (eq (nav:node-type node) :element)
               (let ((*validating-version*
                       (or (element-declared-version node) *validating-version*)))
                 ;; The validator's boundary for *STATIC-ERROR-POLICY* :ALL:
                 ;; an invalid element is recorded and its children are
                 ;; still walked.
                 (with-static-error-boundary (node nil)
                   (validate-element node))
                 (if (forwards-compatible-island-p node *validating-version*)
                     (dolist (fb (island-fallback-children node *validating-version*))
                       (let ((*validating-version*
                               (fallback-effective-version fb *validating-version*)))
                         (walk fb)))
                     (dolist (child (nav:child-nodes node))
                       (walk child)))))))
    (walk (if (eq (nav:node-type root) :document)
              (nav:document-element root)
              root)))
  root)

(defun validation-coverage ()
  "What the pass currently checks, as data.

   Deliberately introspectable: the honest number here is small against
   77 codes, and a pass that cannot report its own coverage would let
   that look larger than it is."
  (mapcar (lambda (rule)
            (list (validation-rule-code rule)
                  (validation-rule-description rule)
                  (validation-rule-evidence rule)))
          *validation-rules*))

;;; ===================================================================
;;; Attribute models
;;; ===================================================================

;; XTSE0090, grounded in error-0090a.xsl (`extra-attribute="2"` on
;; xsl:stylesheet) and the many junk attributes the corpus carries
;; deliberately — xsl:key/@undefined, xsl:copy-of/@match,
;; xsl:for-each-group/@new-8.5-trick.
;;
;; Enforced ONLY where two independent sources agree completely: the
;; W3C schema's model for the element, and every attribute the corpus
;; uses on it across 8,745 stylesheets. Where they disagree the element
;; is listed in +XSLT-ATTRIBUTE-MODEL-GAPS+ and left alone — the schema
;; in the repo is a draft, and rejecting `xsl:mode/@use-accumulators`
;; (74 uses) to catch a typo would be a bad trade.
;;
;; Only UNQUALIFIED attributes are checked. The schema permits foreign
;; ones outright with <xs:anyAttribute namespace="##other"/>, and xml:*
;; carries its own namespace, so neither can be judged here.
(define-validation-rule :XTSE0090 nil
  "an unqualified attribute the element's schema model does not permit"
  "XSLT30TS error/error-0090a.xsl + 8,745-stylesheet cross-check"
  (element)
  (when (xsl-element-p element)
    (let* ((local (nav:local-name element))
           (model (assoc local +xslt-element-attributes+ :test #'equal)))
      (when (and model
                 ;; Forwards-compatible processing: a stylesheet
                 ;; declaring a later version may carry attributes this
                 ;; processor has never heard of, and must not be
                 ;; rejected for it.
                 (validating-as-xslt-30-p)
                 (not (member local +xslt-attribute-model-gaps+ :test #'equal)))
        (dolist (a (nav:attributes element) nil)
          (let ((ns (nav:namespace-uri a))
                (an (nav:local-name a)))
            (cond
              ((and (or (null ns) (equal ns ""))
                    ;; XSLT 4.0's model where the region is judged by its rules
                    ;; (internal record of 2026-12-10): the 3.0 row and the 4.0 schema's additions
                    (not (member an (xslt-region-rule-names
                                     (cdr model) +xslt-40-attribute-additions+ local)
                                 :test #'equal)))
               (return (format nil "attribute ~s is not permitted on xsl:~a"
                               an local)))
              ;; An attribute in the XSLT NAMESPACE on an XSLT element.
              ;; The schema's <xs:anyAttribute namespace="##other"/>
              ;; permits foreign attributes — and `##other` means other
              ;; than the target namespace, which is precisely xsl:.
              ;; Reading it as "anything qualified is fine" let
              ;; `<xsl:template name="main" xsl:name="banana"/>` through
              ;; (error-0090n, param-0115, function-0119).
              ((equal ns +xsl-namespace+)
               (return (format nil "attribute xsl:~a is not permitted on ~
                                    xsl:~a — the XSLT namespace is not a ~
                                    foreign one here" an local))))))))))

;;; ===================================================================
;;; Attribute VALUES
;;; ===================================================================

(defun %name-start-char-p (c)
  "XML 1.0 (5th ed.) §2.3 NameStartChar, minus the colon — the ranges
   transcribed from the production rather than approximated by
   ALPHA-CHAR-P, which this predicate used to be. Being on the
   computed-name path (rung 3 phase 1) made the approximation a
   correctness defect rather than a lexer nicety: a valid NCName that
   CL does not call alphabetic was rejected as XTDE0820."
  (let ((code (char-code c)))
    (or (char<= #\a c #\z) (char<= #\A c #\Z) (char= c #\_)
        (<= #xC0 code #xD6) (<= #xD8 code #xF6) (<= #xF8 code #x2FF)
        (<= #x370 code #x37D) (<= #x37F code #x1FFF)
        (<= #x200C code #x200D) (<= #x2070 code #x218F)
        (<= #x2C00 code #x2FEF) (<= #x3001 code #xD7FF)
        (<= #xF900 code #xFDCF) (<= #xFDF0 code #xFFFD)
        (<= #x10000 code #xEFFFF))))

(defun %name-char-p (c)
  "XML 1.0 (5th ed.) §2.3 NameChar, minus the colon: a start char, or
   `-` `.` a digit, the MIDDLE DOT #xB7 (the case Saxon accepted and
   the old predicate refused — `a·b` is an NCName), the combining
   range #x300–#x36F, or the two #x203F–#x2040 connectors."
  (let ((code (char-code c)))
    (or (%name-start-char-p c)
        (char= c #\-) (char= c #\.) (char<= #\0 c #\9)
        (= code #xB7) (<= #x300 code #x36F) (<= #x203F code #x2040))))

(defun %ncname-lexical-p (s)
  "A lexical NCName (XML Names §4): a Name with no colon, per the XML
   1.0 5th-edition character classes above."
  (and (stringp s) (plusp (length s))
       (%name-start-char-p (char s 0))
       (loop for i from 1 below (length s)
             always (%name-char-p (char s i)))))

(defun %lexical-qname-p (s)
  "A lexical QName (XML Names §4): NCName, or prefix:NCName.

   Strictly NARROWER than %EQNAME-LEXICAL-P — no `Q{uri}local` form —
   and the difference is load-bearing rather than pedantic. Most
   places a name is written in a stylesheet take an EQName, but the
   `name` attribute of xsl:element and xsl:attribute does not: those
   are attribute value templates, and XSLT 3.0 §11.2 says of them
   `whose effective value must be a lexical QName`. Reading `Q{...}`
   there is not a lenient extension, it is a different name — the
   braces are AVT syntax, so `Q{uri}local` written literally has
   already been rewritten by AVT expansion before this predicate ever
   sees it."
  (and (stringp s) (plusp (length s))
       (let ((colon (position #\: s)))
         (if colon
             (and (%ncname-lexical-p (subseq s 0 colon))
                  (%ncname-lexical-p (subseq s (1+ colon))))
             (%ncname-lexical-p s)))))

(defun %eqname-lexical-p (s)
  "An EQName: NCName, prefix:NCName, or Q{uri}NCName (XSLT 3.0 §5.1)."
  (and (stringp s) (plusp (length s))
       (cond
         ((and (> (length s) 2) (string= "Q{" s :end2 2))
          (let ((close (position #\} s)))
            (and close (%ncname-lexical-p (subseq s (1+ close))))))
         ((position #\: s)
          (let ((colon (position #\: s)))
            (and (%ncname-lexical-p (subseq s 0 colon))
                 (%ncname-lexical-p (subseq s (1+ colon))))))
         (t (%ncname-lexical-p s)))))

(defun %decimal-lexical-p (s)
  "Is S an xs:decimal lexical form? The check behind XTSE0530 and the
   :DECIMAL arm of ATTRIBUTE-VALUE-VALID-P.

   XN:PARSE-DECIMAL-STRING, not a character-set approximation. This
   used to ask only \"every character is a digit, dot or sign, and at
   least one is a digit\", which is a NEAR-COPY of the judgment rather
   than the judgment, and it drifted in both of the ways a near-copy
   drifts: it accepted `\"+-1\"` and `\"1.2.3\"`, which no
   decimalLexicalRep matches, and — through CL:DIGIT-CHAR-P — it
   accepted every Unicode Nd family, which XSD's `digit ::= [0-9]`
   does not.

   Found 2026-08-27 by the numeric/binary judgment census, which
   reached it by enumerating DIGIT-CHAR-P across src/ rather than by
   reading the edge table it had been handed — this door was not on
   it."
  (and (stringp s)
       (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
         (and (plusp (length trimmed))
              (nth-value 1 (cl-xml-vocabularies/xnum:parse-decimal-string trimmed))))))

(defun %eqname-in-namespace-lexical-p (s)
  "Is S an EQName that names a namespace — the schema's
   `xsl:EQName-in-namespace`?

   An unprefixed NCName is an EQName but names NO namespace, and that
   is the whole distinction this predicate exists to draw. `{uri}local`
   is the XSLT 1.0 spelling and is NOT an EQName at all: 3.0 writes
   `Q{uri}local`, and the suite tests the difference. `Q{}local` has a
   syntactically present but EMPTY namespace, which does not count.

   Extracted from ATTRIBUTE-VALUE-VALID-P 2026-09-08, where it was
   written inline. Two callers now — xsl:function/@name, which must be
   in a namespace (XSLT 3.0 §10.3), and the QName arm of
   %STREAMABILITY-LEXICAL-P — and the dispatch table it came from is a
   table, whose clauses should each be one call."
  (and (%eqname-lexical-p s)
       (if (and (> (length s) 2) (string= "Q{" s :end2 2))
           (> (or (position #\} s) 0) 2)   ; Q{}local is no namespace
           (and (position #\: s) t))))

(defun %streamability-lexical-p (s)
  "Is S a permitted value of xsl:function/@streamability?

   The schema types the attribute as a UNION, and both arms are
   permitted values, so neither is XTSE0020:

     <xs:simpleType name=\"streamability-type\">
       <xs:union memberTypes=\"xsl:EQName-in-namespace\"> … the seven … </xs:union>

   What is NOT permitted is an unprefixed token outside the seven —
   neither a category nor an EQName-in-namespace. Until 2026-09-08
   nothing decided that: SA-FUNCTION-CATEGORY read every unrecognised
   value as unclassified, which XSLT 3.0 §19.8.5 REQUIRES for the QName
   arm (`a processor that does not recognize a category defined in this
   way must analyze the function as if streamability=\"unclassified\"
   were specified') and which quietly swallowed the invalid case along
   with it. Measured before the split: `ex:mine` and `nonsense` behaved
   identically, and only the first of those was right.

   The seven come from +XSLT-STREAMABILITY-CATEGORIES+ (ir.lisp), the
   same list SA-FUNCTION-CATEGORY maps, so the validator and the
   analysis cannot drift apart about what a category is."
  (or (and (assoc s +xslt-streamability-categories+ :test #'string=) t)
      (%eqname-in-namespace-lexical-p s)))

(defun %nmtoken-lexical-p (s)
  "A lexical xs:NMTOKEN (XML 1.0 §2.3 [7] Nmtoken): one or more NameChars,
   the colon among them. XSLT 3.0 §2.2 Notation's nmtoken, `A string
   conforming to the XML schema rules for the type xs:NMTOKEN' — xsl:output's
   version and xsl:result-document's output-version (internal record of 2026-12-06)."
  (and (stringp s) (plusp (length s))
       (every (lambda (c) (or (char= c #\:) (%name-char-p c))) s)))

(defun %token-attribute-value-valid-p (type v)
  "ATTRIBUTE-VALUE-VALID-P for the token types: the two EQName unions
   and the schema's enumerations (+XSLT-ENUMERATED-VALUE-TYPES+). V is
   already trimmed. An unrecognised TYPE answers T, as there."
  (case type
    ;; xsl:apply-templates/@mode — the schema's union of EQName and three tokens
    (:mode (or (and (member v '("#default" "#unnamed" "#current") :test #'equal) t)
               (%eqname-lexical-p v)))
    ;; xsl:output/@version, xsl:result-document/@output-version (internal record of 2026-12-06)
    (:nmtoken (%nmtoken-lexical-p v))
    (t (let ((enum (assoc type +xslt-enumerated-value-types+)))
         (if enum
             (and (member v (cdr enum) :test #'equal) t)
             t)))))

(defun %lexical-attribute-value-valid-p (type v)
  "ATTRIBUTE-VALUE-VALID-P for a TYPE whose lexical space a predicate
   decides, V already trimmed; any other TYPE goes to
   %TOKEN-ATTRIBUTE-VALUE-VALID-P."
  (case type
    (:eqname (%eqname-lexical-p v))
    (:eqname-in-namespace (%eqname-in-namespace-lexical-p v))
    (:streamability-type (%streamability-lexical-p v))
    (:default-mode-type (or (equal v "#unnamed") (%eqname-lexical-p v)))
    (:decimal (%decimal-lexical-p v))
    (:id (%ncname-lexical-p v))
    (t (%token-attribute-value-valid-p type v))))

(defun %trimmed-attribute-value-valid-p (type v)
  "ATTRIBUTE-VALUE-VALID-P for every TYPE whose value is judged trimmed,
   V being the trimmed value: the enumerated ones here, the rest by
   %LEXICAL-ATTRIBUTE-VALUE-VALID-P."
  (case type
    (:yes-or-no (and (member v '("yes" "no" "true" "false" "1" "0")
                             :test #'equal)
                     t))
    ;; XSLT 4.0's on-no-match-type: 3.0's tokens and shallow-copy-all (internal record of 2026-12-10)
    (:on-no-match-type-40
     (or (equal v "shallow-copy-all")
         (%token-attribute-value-valid-p :on-no-match-type v)))
    (:validation-type
     (and (member v '("strict" "lax" "preserve" "strip") :test #'equal) t))
    (:validation-strip-or-preserve
     (and (member v '("preserve" "strip") :test #'equal) t))
    (:visibility-type
     (and (member v '("public" "private" "final" "abstract" "hidden")
                  :test #'equal) t))
    (t (%lexical-attribute-value-valid-p type v))))

(defun attribute-value-valid-p (type value)
  "Does VALUE lie in TYPE's lexical space? See +XSLT-ATTRIBUTE-VALUE-TYPES+.

   An unrecognised TYPE answers T — a validator that guesses is worse
   than one that abstains, and the table is generated, so a type may
   appear here before its predicate does."
  (let ((v (string-trim '(#\Space #\Tab #\Newline #\Return) (or value ""))))
    (case type
      (:char (= 1 (length value)))          ; NOT trimmed: " " is a char
      ;; XSLT 4.0's xsl:char-optionally-expanded, `.(:.*)?' — a character, or
      ;; one followed by `:' and its expansion (internal record of 2026-12-10); NOT trimmed
      (:char-optionally-expanded
       (and (plusp (length value))
            (or (= 1 (length value)) (char= (char value 1) #\:))
            t))
      (:string t)
      (t (%trimmed-attribute-value-valid-p type v)))))

;; XTSE0020, grounded in error-0020a.xsl (decimal-separator=
;; "must-be-a-char"), error-0020c.xsl (attribute-set name="12foo") and
;; error-1001a.xsl (xsl:number start-at="alpha" — caught as a decimal).
;;
;; The NAME model (XTSE0090 above) answers which attributes may appear;
;; this answers what they may say. Same schema, same walk, same
;; discipline: only the types whose lexical space can be decided
;; outright, and an attribute whose value is an AVT is skipped
;; entirely — `{...}` is evaluated at run time and its result, not its
;; source, is what the type constrains.
(define-validation-rule :XTSE0020 nil
  "an attribute value outside its schema-declared lexical space"
  "XSLT30TS error/error-0020a,c + error-1001a"
  (element)
  (when (and (eq (nav:node-type element) :element)
             (equal (nav:namespace-uri element) +xsl-namespace+)
             (validating-as-xslt-30-p))
    (let* ((local (nav:local-name element))
           (model (cdr (assoc local +xslt-attribute-value-types+ :test #'equal))))
      (when model
        (dolist (a (nav:attributes element) nil)
          (let* ((ns (nav:namespace-uri a))
                 (an (nav:local-name a))
                 (entry (when (or (null ns) (equal ns ""))
                          ;; a value space XSLT 4.0 widens, in a region judged
                          ;; by its rules, is asked its 4.0 type (internal record of 2026-12-10)
                          (or (xslt-40-attribute-value-entry local an)
                              (assoc an model :test #'equal))))
                 (value (and entry (nav:string-value a))))
            (when (and entry
                       (not (attribute-value-valid-p (cdr entry) value)))
              (return (format nil "~s is not a valid ~(~a~) value for ~
                                   xsl:~a/@~a"
                              value (cdr entry) local an)))))))))

;; The SECOND XTSE0020 rule, and not a duplicate of the one above.
;; That one is schema-derived, and the schema types all six of
;; xsl:sort's own attributes `xsl:avt` — it cannot say what an AVT's
;; value may MEAN, only that curly brackets are allowed. XSLT 3.0 §13.1 says
;; what it may mean. Outranks the general rule (precedence 20) so the
;; complaint names the permitted values rather than the lexical space.
;;
;; Only values with no curly brackets are decided here: those are the
;; ones knowable before evaluation. XSLT 3.0 §13.1's `{...}` cases are refused
;; at the point of evaluation with XTDE0030 — see EVAL-SORT-ATTRIBUTE.
;; XSLT30TS sort-078 (stable="YES") requires this door; sort-028
;; (lang="'de'") accepts either it or the dynamic one.
(define-validation-rule :XTSE0020 "sort"
  "an xsl:sort attribute value outside the value space XSLT 3.0 §13.1 declares"
  "XSLT30TS insn/sort/sort-078 + sort-028"
  (element :precedence 20)
  (when (validating-as-xslt-30-p)
    (dolist (a (nav:attributes element) nil)
      (let ((role (and (unqualified-attribute-p a)
                       (xsl-sort-attribute-role (nav:local-name a)))))
        (when role
          (let ((value (nav:string-value a)))
            (when (and (not (avt-p value))
                       (not (xsl-sort-attribute-valid-p role value)))
              (return (format nil "~s is not a permitted value for ~
                                   xsl:sort/@~a — XSLT 3.0 §13.1 admits ~a"
                              value (nav:local-name a)
                              (xsl-sort-attribute-expectation role))))))))))

;;; ===================================================================
;;; Content models
;;; ===================================================================

(defun content-model-violation (element model)
  "Check ELEMENT's children against MODEL, returning a message or NIL.

   MODEL is (kind [:mixed] particles) from +XSLT-CONTENT-MODELS+.
   Three questions, in the order a reader would ask them: is every
   child permitted at all, is text permitted, and do the children
   appear in the declared order and number."
  (block content-model-violation
   (let* ((kind (first model))
         (mixed (eq (second model) :mixed))
         (particles (if mixed (third model) (second model)))
         (children (nav:child-nodes element))
         (local (nav:local-name element)))
    (or
     ;; 1. Text where the model is element-only.
     (unless mixed
       (dolist (c children nil)
         (when (and (eq (nav:node-type c) :text)
                    (not (whitespace-only-p (nav:string-value c))))
           (return (format nil "text is not allowed in xsl:~a" local)))))
     ;; 2. A child element the model does not name at all. Foreign
     ;;    elements included: a closed model has no xs:any, so an
     ;;    extension element has nowhere to sit either. ONE particle
     ;;    in the whole table is itself foreign — xsl:import-schema's
     ;;    inline xs:schema — so a particle named "schema" admits the
     ;;    XS-namespaced child (schema-aware slice 2).
     (dolist (c children nil)
       (when (eq (nav:node-type c) :element)
         (let ((cn (nav:local-name c)))
           (unless (or (and (equal (nav:namespace-uri c) +xsl-namespace+)
                            (assoc cn particles :test #'equal))
                       (and (equal cn "schema")
                            (equal (nav:namespace-uri c)
                                   "http://www.w3.org/2001/XMLSchema")
                            (assoc "schema" particles :test #'equal)))
             (return (format nil "~a is not allowed in xsl:~a"
                             (if (equal (nav:namespace-uri c) +xsl-namespace+)
                                 (format nil "xsl:~a" cn)
                                 (format nil "element ~a" (nav:local-name c)))
                             local))))))
     ;; 3. Order and occurrence — for the kinds that know them. A
     ;;    :names model knows only which children are permitted (see
     ;;    +XSLT-CONTENT-MODELS+ on xsl:fork), and asking it about
     ;;    number would be asking it to invent one.
     (when (eq kind :names) (return-from content-model-violation nil))
     (let ((element-children
             (loop for c in children
                   when (xsl-element-p c)
                     collect (nav:local-name c))))
       (or
        ;; Occurrence, both kinds.
        (dolist (p particles nil)
          (destructuring-bind (name min max) p
            (let ((n (count name element-children :test #'equal)))
              (cond
                ((< n min)
                 (return (format nil "xsl:~a requires ~:[~;at least ~]~D xsl:~a~:*~:*~P"
                                 local (null max) min name)))
                ((and max (> n max))
                 (return (format nil "xsl:~a allows at most ~D xsl:~a~:*~:*~P, got ~D"
                                 local max name n)))))))
        ;; Order, :sequence only.
        (when (eq kind :sequence)
          (let ((order (mapcar #'car particles))
                (seen -1))
            (dolist (c element-children nil)
              (let ((pos (position c order :test #'equal)))
                (when pos
                  (if (< pos seen)
                      (return (format nil "xsl:~a must appear before xsl:~a in xsl:~a"
                                      (nth seen order) c local))
                      (setf seen pos)))))))))))))

;; XTSE0010, grounded in error-0010d/f/k/l/m/n/o — xsl:sort inside
;; xsl:apply-imports, text inside xsl:apply-templates, xsl:otherwise
;; before xsl:when, two of them, none, and xsl:fallback in a choose.
;;
;; Only the 33 CLOSED models are checked, and that restriction is the
;; whole safety argument: an element whose content is a sequence
;; constructor admits every instruction, so there is nothing to decide
;; and no way to reject a valid stylesheet.
(define-validation-rule :XTSE0010 nil
  "a child, or text, that the element's schema content model forbids"
  "XSLT30TS error/error-0010d,f,k,l,m,n,o"
  (element :name :content-model)
  (when (and (eq (nav:node-type element) :element)
             (equal (nav:namespace-uri element) +xsl-namespace+)
             (validating-as-xslt-30-p))
    ;; a content model XSLT 4.0 widens is judged by its 4.0 model in a region
    ;; judged by XSLT 4.0's rules (internal record of 2026-12-10)
    (multiple-value-bind (model-40 widened) (xslt-40-content-model (nav:local-name element))
      (let ((model (if widened
                       model-40
                       (cdr (assoc (nav:local-name element) +xslt-content-models+
                                   :test #'equal)))))
        (when model
          (content-model-violation element model))))))

;;; ===================================================================
;;; Specific rules — declared ABOVE the schema-derived general ones
;;; ===================================================================
;;;
;;; Each of these covers ground a general rule also covers, and says
;;; something more precise about it. They carry a higher precedence so
;;; they answer first; without that the corpus sees XTSE0020 where it
;;; asked for XTSE0740, which is the engine being right about the
;;; condition and wrong about its name.

;; XTSE1650, grounded in error-1650a.xsl: "A non-schema-aware
;; processor must signal a static error if the stylesheet includes an
;; xsl:import-schema declaration."
;;
;; Conditioned on a CAPABILITY, and the capability has one statement:
;; system-property('xsl:is-schema-aware') answers "no". Both read the
;; same claim, so the day this engine becomes schema-aware the rule
;; stops firing because the answer changed, not because someone
;; remembered this file.
(define-validation-rule :XTSE1650 "import-schema"
  "xsl:import-schema in a processor that is not schema-aware"
  "XSLT30TS error/error-1650a.xsl"
  (element :precedence 20)
  (declare (ignore element))
  (unless (equal (cl-xml-vocabularies/fn::fn-schema-aware-p) "yes")
    "xsl:import-schema requires a schema-aware processor"))

;; XTSE0740, grounded in error-0740a/b and function-0122: a stylesheet
;; function's name must be in a NAMESPACE. The general value rule
;; (XTSE0020) already rejects the same values, via the schema type
;; `EQName-in-namespace` — it just calls the result by the wrong name.
(define-validation-rule :XTSE0740 "function"
  "xsl:function name is not in a namespace"
  "XSLT30TS error/error-0740a,b + function-0122"
  (element :precedence 20)
  (let ((name (attr-value element nil "name")))
    ;; DISJOINT from XTSE0020, not merely ahead of it. The two rules
    ;; look at the same attribute and the corpus wants different codes
    ;; for different faults:
    ;;
    ;;   "foo:test?"  not a lexical EQName at all      XTSE0020
    ;;   "f"          a fine EQName, but no namespace  XTSE0740
    ;;
    ;; Ordering alone got this backwards for the first case — XTSE0740
    ;; answered where XTSE0020 belonged. Precedence settles which rule
    ;; speaks first; only disjoint conditions settle which one is
    ;; RIGHT, and where they can be made disjoint they should be.
    ;; XSLT 4.0 relaxes it to visibility: `[ERR XTSE0740] It is a static
    ;; error if a stylesheet function has a name that is in no namespace,
    ;; unless the visibility of the function is private' (function-40-913;
    ;; X41c, 2026-10-17). An absent attribute is private.
    (when (and name
               (%eqname-lexical-p name)
               (not (attribute-value-valid-p :eqname-in-namespace name))
               ;; XSLT 3.0's form only where the region is judged by 3.0's
               ;; rules: a region judged by XSLT 4.0's takes the 4.0 form
               ;; (internal record of 2026-12-10)
               (or (and (validating-as-xslt-30-p)
                        (not (validating-under-xslt-40-rules-p)))
                   (let ((visibility (attr-value element nil "visibility")))
                     (and visibility
                          (not (string= (string-trim '(#\Space #\Tab #\Newline #\Return) visibility)
                                        "private"))))))
      (format nil "xsl:function name ~s is not in a namespace — a ~
                   stylesheet function's name must be prefixed~:[~;, or the function private~]"
              name (not (and (validating-as-xslt-30-p)
                             (not (validating-under-xslt-40-rules-p))))))))

;; XTSE0260, grounded in error-0260a/b/c and copy-0104: an XSLT element
;; that is REQUIRED TO BE EMPTY may not have content. The general
;; content-model rule catches it and reports XTSE0010; the spec has a
;; code for this exact case.
;;
;; "Required to be empty" is the REC's element-syntax box, not the W3C
;; schema: the schema says mixed="true" on xsl:copy-of, xsl:number and
;; xsl:output, which the content models keep (loose is the safe
;; direction for XTSE0010), so reading emptiness off the models missed
;; those three — copy-0104 got XTSE0010. The list below is the answer
;; of spec-queries' :empty-elements query (every element-syntax box
;; with no Content comment that closes with `/>'), and spec-queries'
;; CHECK holds the two equal in both directions.

(defparameter +xslt-empty-elements+
  '("accept" "context-item" "copy-of" "decimal-format" "expose"
    "global-context-item" "import" "include" "mode" "namespace-alias"
    "number" "output" "output-character" "preserve-space" "strip-space")
  "The XSLT 3.0 elements whose element syntax declares no content.")

(define-validation-rule :XTSE0260 nil
  "content in an XSLT element that is required to be empty"
  "XSLT30TS error/error-0260a,b,c; copy/copy-0104"
  (element :precedence 20)
  (when (and (eq (nav:node-type element) :element)
             (equal (nav:namespace-uri element) +xsl-namespace+)
             (validating-as-xslt-30-p)
             ;; XSLT 4.0's set in a region judged by its rules (internal record of 2026-12-10):
             ;; xsl:mode may enclose template rules there
             (member (nav:local-name element)
                     (if (validating-under-xslt-40-rules-p)
                         +xslt-40-empty-elements+
                         +xslt-empty-elements+)
                     :test #'string=)
             (or (significant-children element)
                 ;; "... including any whitespace text node preserved using
                 ;; the xml:space=\"preserve\" attribute" (XSLT 3.0 §4.3's keep rule,
                 ;; STYLESHEET-XML-SPACE-PRESERVED-P; error-0260d). Only here:
                 ;; the content models see whitespace as SIGNIFICANT-CHILDREN
                 ;; always has.
                 (and (stylesheet-xml-space-preserved-p element)
                      (some (lambda (c) (eq (nav:node-type c) :text))
                            (nav:child-nodes element)))))
    (format nil "xsl:~a must be empty" (nav:local-name element))))

;; XTSE0010 at the TOP LEVEL, grounded in error-0010c (`xsl:apply-imports`
;; as a child of xsl:stylesheet) — an instruction where a declaration
;; belongs.
;;
;; The stylesheet element's content model is OPEN above, and rightly:
;; its particle names a substitution-group head, and expanding a head
;; wrongly refuses valid stylesheets. But membership of that head is a
;; closed list the schema states, so this is a lookup rather than an
;; expansion — and foreign-namespace top-level elements stay allowed,
;; which is what the open model was protecting.
(define-validation-rule :XTSE0010 nil
  "an xsl: element at the top level that is not a declaration"
  "XSLT30TS error/error-0010c.xsl"
  (element :precedence 10 :name :top-level-declaration)
  (when (and (eq (nav:node-type element) :element)
             (equal (nav:namespace-uri element) +xsl-namespace+)
             (or (member (nav:local-name element) '("stylesheet" "transform")
                         :test #'equal)
                 ;; and an xsl:package's manifest (package-902/905: an
                 ;; instruction, or an xsl:stylesheet, as its child)
                 (xsl-element-p element "package"))
             (validating-as-xslt-30-p))
    (dolist (child (nav:child-nodes element) nil)
      (when (and (eq (nav:node-type child) :element)
                 (equal (nav:namespace-uri child) +xsl-namespace+)
                 ;; XSLT 3.0 §3.8 again: the child may declare its OWN version,
                 ;; and `<xsl:new-declaration version="4.0"/>` in a 3.0
                 ;; stylesheet is a forwards-compatible island — an
                 ;; element from a later XSLT, to be ignored rather than
                 ;; refused. The enclosing element's version is not the
                 ;; child's, and a rule that reads children has to ask
                 ;; each one.
                 ;; not a forwards compatible island: not above the
                 ;; processor's version (X43a)
                 (not (version-forwards-compatible-p (element-declared-version child)))
                 (not (member (nav:local-name child)
                              ;; with XSLT 4.0's declarations in a region judged
                              ;; by its rules (internal record of 2026-12-10)
                              (xslt-region-rule-names +xslt-declaration-elements+
                                                      +xslt-40-declaration-additions+ nil)
                              :test #'equal))
                 ;; xsl:expose is a declaration of the package manifest only
                 (not (and (xsl-element-p element "package")
                           (xsl-element-p child "expose"))))
        ;; Same code either way; the message says WHICH rule: an
        ;; element XSLT does not define at all, or one it defines
        ;; whose place is not the top level (error-0010c is the
        ;; latter, as/at/bb the former). The judgment is the
        ;; compiler's XSLT-DEFINED-ELEMENT-P — one owner.
        (return (if (xslt-defined-element-p (nav:local-name child))
                    (format nil "xsl:~a is not a declaration and may not appear ~
                                 at the top level of a stylesheet"
                            (nav:local-name child))
                    (format nil "xsl:~a is not an XSLT element"
                            (nav:local-name child))))))))

;; XTSE0010 for the one required attribute the schema cannot state as
;; such here: xsl:stylesheet/@version (error-0010b). The attribute
;; MODEL says version is permitted; that it is required is a separate
;; fact, and the corpus asks for it.
(define-validation-rule :XTSE0010 nil
  "xsl:stylesheet without a version attribute"
  "XSLT30TS error/error-0010b.xsl"
  (element :precedence 10 :name :stylesheet-version)
  (when (and (xsl-element-p element "stylesheet")
             (null (attr-value element nil "version")))
    "xsl:stylesheet requires a version attribute"))

;; DISJOINT from XTSE0020, same idiom as XTSE0740/XTSE0260 above: the
;; schema-derived :decimal check on xsl:template/@priority is correct
;; but the corpus wants the ATTRIBUTE-SPECIFIC code, not the general
;; one. Precedence settles which rule speaks; error-0530a is the only
;; XTSE0020-vs-specific-code gap this pass found where the general
;; rule's OWN table entry couldn't just be removed (priority genuinely
;; needs :decimal validity checked; XTSE0020's table just isn't allowed
;; to be the one reporting it).
(define-validation-rule :XTSE0530 "template"
  "xsl:template/@priority is not a valid xs:decimal"
  "XSLT30TS error/error-0530a.xsl"
  (element :precedence 20)
  (let ((v (attr-value element nil "priority")))
    (when (and v (validating-as-xslt-30-p) (not (%decimal-lexical-p v)))
      (format nil "~s is not a valid decimal value for xsl:template/@priority" v))))

;; The same idiom for @version on a stylesheet module's root: the
;; general rule's :decimal check is right, but XSLT 3.0 names the code —
;; XTSE0110, "the value of the version attribute is not a valid instance
;; of the type xs:decimal" (package-907's version="three").
(define-validation-rule :XTSE0110 nil
  "the version attribute of xsl:stylesheet, xsl:transform or xsl:package is not an xs:decimal"
  "XSLT30TS package/package-907.xsl"
  (element :precedence 20)
  (when (or (xsl-element-p element "stylesheet")
            (xsl-element-p element "transform")
            (xsl-element-p element "package"))
    (let ((v (attr-value element nil "version")))
      (when (and v (not (%decimal-lexical-p v)))
        (format nil "~s is not a valid xs:decimal for xsl:~a/@version" v (nav:local-name element))))))

;; XTSE0500's three arms, from the REC verbatim: "An xsl:template element
;; must have either a match attribute or a name attribute, or both. An
;; xsl:template element that has no match attribute must have no mode
;; attribute and no priority attribute. An xsl:template element that has
;; no name attribute must have no visibility attribute." None was checked
;; (error-0500a–d, package-001t) until 2026-09-26.
(define-validation-rule :XTSE0500 "template"
  "xsl:template attributes out of XTSE0500's three arms"
  "XSLT30TS error/error-0500a-d, package/package-001t"
  (element :precedence 20)
  (when (validating-as-xslt-30-p)
    (let ((match (attr-value element nil "match"))
          (name (attr-value element nil "name")))
      (cond ((and (null match) (null name))
             "xsl:template has neither a match nor a name attribute")
            ((and (null match) (attr-value element nil "mode"))
             "xsl:template with no match attribute has a mode attribute")
            ((and (null match) (attr-value element nil "priority"))
             "xsl:template with no match attribute has a priority attribute")
            ((and (null name) (attr-value element nil "visibility"))
             "xsl:template with no name attribute has a visibility attribute")))))

;; XTSE1205's two arms, from the REC verbatim: "an xsl:key declaration
;; has a use attribute and has non-empty content, OR has empty content
;; and no use attribute." COMPILE-KEY-DECLARATION already refuses a
;; missing `use` — but as generic XTSE0010, the same "specific code
;; buried behind the general one" shape as XTSE0530 above. This rule
;; intercepts first (validate-stylesheet runs before compilation) and
;; covers BOTH arms, including the one nothing checked at all: use
;; PLUS a body.
(define-validation-rule :XTSE1205 "key"
  "xsl:key requires exactly one of `use` or non-empty content, not both, not neither"
  "XSLT30TS error/error-1205a.xsl"
  (element :precedence 20)
  (when (validating-as-xslt-30-p)
    (let ((has-use (and (attr-value element nil "use") t))
          (has-content (and (significant-children element) t)))
      (cond
        ((and has-use has-content)
         "xsl:key must not have both a `use` attribute and non-empty content")
        ((and (not has-use) (not has-content))
         "xsl:key requires either a `use` attribute or non-empty content")))))

;; XTSE1660: a non-schema-aware processor must reject a `type`
;; attribute outright — ANY value implies a schema-defined type is
;; being requested — and reject `validation` / `default-validation`
;; specifically when the value is "strict", the one value of that
;; enum that requires real schema validity assessment. "lax" and the
;; rest stay permitted (REC: "...other than strip, preserve, or
;; lax") — error-1660e's own catalog comment states this precisely,
;; quoted from the REC.
;;
;; ▶ WRITTEN, BUT CURRENTLY INERT — same reason XTSE1650 above is:
;; `+xsl-system-properties+` (src/fn/context.lisp) answers
;; `is-schema-aware` = "yes" as of 2026-08-14, when xsl:import-schema
;; started loading schemas into the XSD registry (schema-aware slice
;; 2). That file's own comment already named this consequence: the
;; claim runs ahead of the capability by two slices (validation= and
;; typed matching aren't built), and "the XTSE1650 rule retires
;; through this line exactly as its own comment said it would." This
;; rule retires the same way, for the same line, and error-1660e
;; cannot pass until either the claim is walked back (regressing
;; whatever now depends on "yes") or real strict validation ships —
;; neither of which is this session's call to make. Kept rather than
;; deleted: correct for what it checks, and the precedent (XTSE1650)
;; is to keep the rule and be honest in the comment about why it does
;; not fire, not to remove code that documents real spec behaviour.
;;
;; DISJOINT from XTSE0020 by precedence, same idiom as XTSE0530/
;; XTSE1205 above, IF it ever fires: `default-validation`'s schema-
;; derived lexical type (:validation-strip-or-preserve,
;; +xslt-attribute-value-types+) is narrower than the full strict/
;; lax/preserve/strip enum — a separate, unverified question from
;; this rule, which only needs to intercept "strict" before XTSE0020
;; gets a chance to reject it as merely lexically invalid.
(define-validation-rule :XTSE1660 nil
  "a `type`, `validation`, or `default-validation` attribute this ~
   non-schema-aware processor cannot honour"
  "XSLT30TS error/error-1660e.xsl"
  (element :precedence 20)
  (when (and (eq (nav:node-type element) :element)
             (equal (nav:namespace-uri element) +xsl-namespace+)
             (validating-as-xslt-30-p)
             (not (equal (cl-xml-vocabularies/fn::fn-schema-aware-p) "yes")))
    (cond
      ((attr-value element nil "type")
       (format nil "xsl:~a/@type requires a schema-aware processor"
               (nav:local-name element)))
      ((let ((v (or (attr-value element nil "validation")
                    (attr-value element nil "default-validation"))))
         (equal v "strict"))
       (format nil "xsl:~a: validation=\"strict\" requires a ~
                    schema-aware processor" (nav:local-name element))))))

;;; ------------------------------------------------------------------
;;; [xsl:]default-collation (XSLT 3.0 §3.4) — lives HERE and not beside
;;; ELEMENT-IN-SCOPE-DEFAULT-COLLATION in compiler.lisp, because this
;;; file loads AFTER the compiler and *VALIDATION-RULES* is its own.
;;; ------------------------------------------------------------------

(defun xsl-sort-content-p (element)
  "Does this xsl:sort have content in §13.1's @content-sense sense — a child element,
   or text that is not whitespace-only? Whitespace between stylesheet
   elements is stripped (XSLT 3.0 §4.2) before it could count, so a
   pretty-printed `<xsl:sort select='.'>\n</xsl:sort>` is EMPTY and
   must not trip XTSE1015. The same predicate decides, in
   COMPILE-XSL-SORTS, whether the body is the key."
  (some (lambda (n)
          (case (nav:node-type n)
            (:element t)
            (:text (not (whitespace-only-p (nav:string-value n))))
            (t nil)))
        (nav:child-nodes element)))

(define-validation-rule :XTSE1015 "sort"
  "xsl:sort has both a select attribute and non-empty content"
  "XSLT 3.0 §13.1; engine-gaps gap69"
  (element)
  ;; §13.1: "It is a static error if an xsl:sort element with a select
  ;; attribute has non-empty content." Measured 2026-09-02 — before
  ;; this rule the select won silently and the body was never
  ;; compiled, so the clash could not even be noticed by its effect.
  (when (and (attr-value element nil "select")
             (xsl-sort-content-p element))
    "xsl:sort has a select attribute and non-empty content; §13.1 says one or the other"))

(define-validation-rule :XTSE0010 nil
  "xsl:on-empty misplaced: more than one in a sequence constructor, or followed by an instruction, text or literal result element"
  "XSLT30TS insn/on-empty (three XTSE0010 cases)"
  (element :precedence 5 :name :on-empty-placement)
  ;; §8.4.2: "It must be the only xsl:on-empty instruction in the
  ;; sequence constructor, and It must not be followed in the sequence
  ;; constructor by any other instruction, other than xsl:fallback, or
  ;; by a significant text node ... or by a literal result element."
  ;; Checked on EVERY element's children: any element's content can
  ;; be a sequence constructor. Children that are neither elements nor
  ;; significant text (comments, whitespace) are not siblings in this
  ;; sense — SIGNIFICANT-CHILDREN is that filter.
  (let* ((kids (significant-children element))
         (on-empties (remove-if-not (lambda (k) (xsl-element-p k "on-empty")) kids)))
    (cond
      ((> (length on-empties) 1)
       "more than one xsl:on-empty in one sequence constructor (§8.4.2)")
      ((and on-empties
            (let ((after (cdr (member (first on-empties) kids))))
              (some (lambda (k) (not (xsl-element-p k "fallback"))) after)))
       "xsl:on-empty must not be followed by another instruction, text or a literal result element, only xsl:fallback (§8.4.2)"))))

(define-validation-rule :XTSE0125 nil
  "[xsl:]default-collation names no collation the processor recognizes"
  "XSLT30TS misc/collations (collations-1003/1005 pin the list rule)"
  (element)
  ;; A STATIC error (XSLT 3.0 §3.4), so it belongs in the validation
  ;; walk and not only in ELEMENT-IN-SCOPE-DEFAULT-COLLATION: a
  ;; stylesheet that declares an unrecognised default and evaluates no
  ;; expression at all must still be refused. Measured 2026-09-02 —
  ;; with the check only on the expression path, `<xsl:stylesheet
  ;; default-collation='http://www.none1.org'>` around a template of
  ;; one literal element ran to completion.
  (let ((a (element-default-collation-attribute element)))
    (when (and a
               (null (cl-xml-vocabularies/collation:resolve-default-collation-list
                      (nav:string-value a)
                      :base-uri (element-static-base-uri element))))
      (format nil "default-collation ~s names no collation this processor ~
                   recognizes" (nav:string-value a)))))

(define-validation-rule :XTSE0840 "attribute"
  "xsl:attribute has both a select attribute and non-empty content"
  "XSLT30TS error/error-0840a"
  (element)
  ;; spec:xslt-30#err-XTSE0840 (implements) “if the select attribute of the xsl:attribute element is present unless the element has empty content”
  (when (and (attr-value element nil "select") (significant-children element))
    "xsl:attribute has a select attribute and non-empty content"))

(define-validation-rule :XTSE0870 "value-of"
  "xsl:value-of has both a select attribute and non-empty content"
  "XSLT30TS error/error-0870a"
  (element)
  ;; spec:xslt-30#err-XTSE0870 (implements) “if the select attribute of the xsl:value-of element is present when the content of the element is non-empty”
  (when (and (attr-value element nil "select") (significant-children element))
    "xsl:value-of has a select attribute and non-empty content"))

(define-validation-rule :XTSE0880 "processing-instruction"
  "xsl:processing-instruction has both a select attribute and non-empty content"
  "XSLT30TS error/error-0880a"
  (element)
  ;; spec:xslt-30#err-XTSE0880 (implements) “if the select attribute of the xsl:processing-instruction element is present unless the element has empty content”
  (when (and (attr-value element nil "select") (significant-children element))
    "xsl:processing-instruction has a select attribute and non-empty content"))

(define-validation-rule :XTSE0940 "comment"
  "xsl:comment has both a select attribute and non-empty content"
  "XSLT30TS error/error-0940a"
  (element)
  ;; spec:xslt-30#err-XTSE0940 (implements) “if the select attribute of the xsl:comment element is present unless the element has empty content”
  (when (and (attr-value element nil "select") (significant-children element))
    "xsl:comment has a select attribute and non-empty content"))

(define-validation-rule :XTSE3140 "try"
  "xsl:try has a select attribute and children other than xsl:catch and xsl:fallback"
  "XSLT30TS error/error-3140a"
  (element)
  ;; spec:xslt-30#err-XTSE3140 (implements) “if the select attribute of the xsl:try element is present and the element has children other than xsl:catch and xsl:fallback elements”
  (when (and (attr-value element nil "select")
             (some (lambda (child)
                     (not (and (eq (nav:node-type child) :element)
                               (or (xsl-element-p child "catch")
                                   (xsl-element-p child "fallback")))))
                   (significant-children element)))
    "xsl:try has a select attribute and children other than xsl:catch and xsl:fallback"))

(define-validation-rule :XTSE3150 "catch"
  "xsl:catch has both a select attribute and non-empty content"
  "XSLT30TS error/error-3150a"
  (element)
  ;; spec:xslt-30#err-XTSE3150 (implements) “if the select attribute of the xsl:catch element is present unless the element has empty content”
  (when (and (attr-value element nil "select") (significant-children element))
    "xsl:catch has a select attribute and non-empty content"))

(define-validation-rule :XTSE0975 "number"
  "xsl:number has a value attribute together with select, level, count or from"
  "XSLT30TS error/error-0975a,b,c,d"
  (element)
  ;; spec:xslt-30#err-XTSE0975 (implements) “if the value attribute of xsl:number is present unless the select, level, count, and from attributes are all absent”
  (when (and (attr-value element nil "value")
             (some (lambda (a) (attr-value element nil a)) '("select" "level" "count" "from")))
    "xsl:number has a value attribute together with select, level, count or from"))

(define-validation-rule :XTSE1130 "analyze-string"
  "xsl:analyze-string has neither xsl:matching-substring nor xsl:non-matching-substring"
  "XSLT30TS error/error-1130a; analyze-string/analyze-string-042"
  (element)
  ;; spec:xslt-30#err-XTSE1130 (implements) “if the xsl:analyze-string instruction contains neither an xsl:matching-substring nor an xsl:non-matching-substring element”
  (unless (some (lambda (child)
                  (and (eq (nav:node-type child) :element)
                       (or (xsl-element-p child "matching-substring")
                           (xsl-element-p child "non-matching-substring"))))
                (nav:child-nodes element))
    "xsl:analyze-string contains neither xsl:matching-substring nor xsl:non-matching-substring"))

(define-validation-rule :XTSE1017 "sort"
  "an xsl:sort other than the first of its siblings has a stable attribute"
  "XSLT30TS error/error-1017a; for-each-group/for-each-group-053"
  (element)
  ;; spec:xslt-30#err-XTSE1017 (implements) “if an xsl:sort element other than the first in a sequence of sibling xsl:sort elements has a stable attribute”
  (when (and (attr-value element nil "stable")
             (let ((parent (nav:parent-node element)))
               (and parent
                    (let ((first (find-if (lambda (c) (and (eq (nav:node-type c) :element)
                                                           (xsl-element-p c "sort")))
                                          (nav:child-nodes parent))))
                      (and first (not (eq first element)))))))
    "only the first of a sequence of sibling xsl:sort elements may have a stable attribute"))

(define-validation-rule :XTSE0120 nil
  "an xsl:stylesheet, xsl:transform or xsl:package element has a text node child"
  "XSLT30TS error/error-0120a,b; embedded-stylesheet/embedded-stylesheet-018"
  (element)
  ;; spec:xslt-30#err-XTSE0120 (implements) “An xsl:stylesheet, xsl:transform, or xsl:package element must not have any text node children.”
  ;; — after §4.3's stripping, which removes whitespace-only text here.
  ;; Only the MODULE's element — its parent is the document. An
  ;; xsl:stylesheet nested inside a template is XTSE0010 (not permitted
  ;; there), and answering XTSE0120 for its text first turned error-0010aw
  ;; from pass to fail (caught by the per-case ledger, not the per-set one).
  (when (and (or (xsl-element-p element "stylesheet")
                 (xsl-element-p element "transform")
                 (xsl-element-p element "package"))
             (let ((parent (nav:parent-node element)))
               (not (and parent (eq (nav:node-type parent) :element))))
             (some (lambda (child)
                     (and (eq (nav:node-type child) :text)
                          (not (whitespace-only-p (nav:string-value child)))))
                   (nav:child-nodes element)))
    (format nil "xsl:~a must not have text node children" (nav:local-name element))))

(defun %function-parameter-under-40-p (element)
  "Is the xsl:param ELEMENT a parameter of an xsl:function whose
   effective version is 4.0 or later (XSLT-40-COMPILE-P, asked with the
   walk's *VALIDATING-VERSION*)? 2026-10-13 (P1)."
  (let ((parent (nav:parent-node element)))
    (and parent (eq (nav:node-type parent) :element)
         (xsl-element-p parent "function")
         (xslt-40-compile-p *validating-version*))))

(defun %optional-function-parameter-p (element)
  "Is the xsl:param ELEMENT an XSLT 4.0 OPTIONAL function parameter?
   spec:xslt-40#xsl-function-name “Function Name and Arity”: \"A parameter is optional if it
   has the attribute required=\\\"no\\\"; otherwise, it is required.\" Only
   where %FUNCTION-PARAMETER-UNDER-40-P: under 3.0 the only value
   permitted is yes (XTSE0020). The validator's half of what the
   compiler's %FUNCTION-OPTIONAL-DEFAULTS reads. 2026-10-13 (P1)."
  (let ((required (attr-value element nil "required")))
    (and required
         (eq (%xsl-boolean-value required) :no)
         (%function-parameter-under-40-p element))))

(define-validation-rule :XTSE0760 "param"
  "an xsl:param of an xsl:function has a select attribute or non-empty content"
  "XSLT30TS error/error-0760a,b"
  (element)
  ;; spec:xslt-30#err-XTSE0760 (implements) “if an xsl:param child of an xsl:function element has either a select attribute or non-empty content”
  (let ((parent (nav:parent-node element)))
    (when (and parent (eq (nav:node-type parent) :element)
               (xsl-element-p parent "function")
               (or (attr-value element nil "select") (significant-children element))
               ;; spec:xslt-40#function-arguments “Parameters”: "[ERR XTSE0760] It
               ;; is a static error if an xsl:param child of an xsl:function
               ;; element has either a select attribute or non-empty
               ;; content, unless it specifies required=\"no\"" — the 4.0
               ;; sentence adds the exception (2026-10-13, P1)
               (not (%optional-function-parameter-p element)))
      "an xsl:param of an xsl:function may have neither a select attribute nor content")))

(define-validation-rule :XTSE0010 "param"
  "a required or static xsl:param has a default (select or content)"
  "XSLT30TS static/static-005,005a,006,006a,007,007a; param/param-0111,0113"
  (element :name :param-default-excluded)
  ;; XSLT 3.0 §9.3: a parameter with required="yes" has no default, so
  ;; neither a select attribute nor a sequence constructor may supply one;
  ;; and §9.6: a static parameter's value comes from its select attribute,
  ;; never from content. The content model makes both XTSE0010 — the code
  ;; every corpus case named above expects.
  (let ((required (member (attr-value element nil "required") '("yes" "true" "1") :test #'equal))
        (static (member (attr-value element nil "static") '("yes" "true" "1") :test #'equal))
        (content (significant-children element)))
    (cond ((and required (or (attr-value element nil "select") content)
                ;; a 4.0 function parameter's default is XTSE0760's own
                ;; sentence (2026-10-13, P1: function-40-906/908)
                (not (%function-parameter-under-40-p element)))
           "an xsl:param with required=\"yes\" may have neither a select attribute nor content")
          ((and static content)
           "a static xsl:param may not have content"))))

(define-validation-rule :XTSE0020 nil
  "static=\"yes\" on an xsl:param or xsl:variable that is not top-level, or with a visibility other than private"
  "XSLT30TS static/static-025,026"
  ;; NAMED: rules are keyed (code element name), and an unnamed
  ;; (:XTSE0020 nil) is the generic attribute-value rule above — the
  ;; first cut of this one replaced it and 11 cases went red.
  (element :name :static-declaration-placement)
  ;; spec:xslt-30#static-params (implements) “The static attribute must not take the value yes on an xsl:variable or xsl:param element unless it is a top-level element.”
  ;; spec:xslt-30#static-params (implements) “When the static attribute is present with the value yes, the visibility attribute must not have a value other than private.”
  ;; No code of its own: an attribute value the element does not permit
  ;; there is XTSE0020, the code the corpus accepts (beside XTSE0090).
  (when (and (or (xsl-element-p element "param") (xsl-element-p element "variable"))
             (member (attr-value element nil "static") '("yes" "true" "1") :test #'equal))
    (let ((parent (nav:parent-node element))
          (visibility (xsl-trim (attr-value element nil "visibility"))))
      (cond ((not (and parent (eq (nav:node-type parent) :element)
                       (or (xsl-element-p parent "stylesheet")
                           (xsl-element-p parent "transform")
                           (xsl-element-p parent "package"))))
             "static=\"yes\" is permitted only on a top-level xsl:param or xsl:variable")
            ;; xsl:variable only: visibility is no attribute of xsl:param,
            ;; and there it is XTSE0090's (static-017)
            ((and visibility (xsl-element-p element "variable")
                  (not (equal visibility "private")))
             (format nil "static=\"yes\" with visibility=~s — a static variable must be private"
                     visibility))))))

(defparameter +lre-xsl-attributes+
  '("version" "exclude-result-prefixes" "extension-element-prefixes"
    "xpath-default-namespace" "default-collation" "default-mode"
    "default-validation" "expand-text" "use-when" "use-attribute-sets"
    "type" "validation" "inherit-namespaces")
  "The attributes in the XSLT namespace XSLT 3.0 defines for a literal
   result element (the standard attributes, §3.5, and the LRE-specific
   ones) — XTSE0805's list. A named table rather than a literal beside a
   local-name: tools/xslt-vocab-conformance.lisp reads such a literal as
   ELEMENT names, and twelve attribute names went into its compiler set
   when the rule was last edited (2026-10-05).")

(define-validation-rule :XTSE0805 nil
  "an attribute in the XSLT namespace on a literal result element is not one the specification defines"
  "XSLT30TS error/error-0805a; lre/lre-020,021; shadow/shadow-008"
  (element)
  ;; spec:xslt-30#err-XTSE0805 (implements) “if an attribute on a literal result element is in the XSLT namespace, unless it is one of the attributes explicitly defined in this specification”
  ;; The defined ones are the standard attributes (§3.5) plus the
  ;; LRE-specific type, validation, use-attribute-sets, inherit-namespaces.
  ;; `xsl:_name' is NOT one: XSLT 3.0 §3.13.2's shadowing "does not apply
  ;; to attributes of literal result elements, nor to attributes in a
  ;; namespace such as the XML or XSLT namespace" (shadow-008; until
  ;; 2026-10-05 this rule read it as `xsl:name'). Not judged in
  ;; forwards-compatible mode, nor on a top-level data element (a child
  ;; of xsl:stylesheet in another namespace is not a literal result
  ;; element).
  (when (and (eq (nav:node-type element) :element)
             (not (xsl-element-p element))
             (validating-as-xslt-30-p)
             (let ((parent (nav:parent-node element)))
               (not (and parent (eq (nav:node-type parent) :element)
                         (or (xsl-element-p parent "stylesheet")
                             (xsl-element-p parent "transform")
                             (xsl-element-p parent "package"))))))
    (let ((bad (find-if (lambda (a)
                          (and (equal (nav:namespace-uri a) +xsl-namespace+)
                               ;; with XSLT 4.0's [xsl:]schema-role in a region
                               ;; judged by its rules (internal record of 2026-12-10)
                               (not (find (nav:local-name a)
                                          (xslt-region-rule-names
                                           +lre-xsl-attributes+
                                           +xslt-40-lre-attribute-additions+ nil)
                                          :test #'string=))))
                        (nav:attributes element))))
      (when bad
        (format nil "xsl:~a is not an attribute XSLT defines for a literal result element"
                (nav:local-name bad))))))

(defun %standard-attribute (element local)
  "The [xsl:]LOCAL standard attribute of ELEMENT: unqualified on an XSLT
   element, in the XSLT namespace on a literal result element."
  (if (xsl-element-p element)
      (attr-value element nil local)
      (attr-value element +xsl-namespace+ local)))

(define-validation-rule :XTSE0808 nil
  "a prefix in [xsl:]exclude-result-prefixes has no namespace binding in scope"
  "XSLT30TS error/error-0808a,b,c"
  (element)
  ;; spec:xslt-30#err-XTSE0808 (implements) “if a namespace prefix is used within the [xsl:]exclude-result-prefixes attribute and there is no namespace binding in scope for that prefix”
  (let ((v (and (eq (nav:node-type element) :element)
                (%standard-attribute element "exclude-result-prefixes"))))
    (when v
      (let ((bad (find-if (lambda (tok)
                            (and (not (member tok '("#all" "#default") :test #'string=))
                                 (not (lookup-namespace-for-prefix element tok))))
                          (split-whitespace v))))
        (when bad
          (format nil "exclude-result-prefixes names ~s, which has no namespace binding in scope" bad))))))

(define-validation-rule :XTSE0809 nil
  "#default in [xsl:]exclude-result-prefixes where the element has no default namespace"
  "XSLT30TS error/error-0809a"
  (element)
  ;; spec:xslt-30#err-XTSE0809 (implements) “if the value #default is used within the [xsl:]exclude-result-prefixes attribute and the parent element of the [xsl:]exclude-result-prefixes attribute has no default namespace”
  (let ((v (and (eq (nav:node-type element) :element)
                (%standard-attribute element "exclude-result-prefixes"))))
    (when (and v (member "#default" (split-whitespace v) :test #'string=)
               (not (lookup-namespace-for-prefix element nil)))
      "exclude-result-prefixes names #default, but the element has no default namespace")))

(define-validation-rule :XTSE1430 nil
  "a prefix (or #default) in [xsl:]extension-element-prefixes has no namespace"
  "XSLT30TS error/error-1430a"
  (element)
  ;; spec:xslt-30#err-XTSE1430 (implements) “if there is no namespace bound to the prefix on the element bearing the [xsl:]extension-element-prefixes attribute or, when #default is specified, if there is no default namespace”
  (let ((v (and (eq (nav:node-type element) :element)
                (%standard-attribute element "extension-element-prefixes"))))
    (when v
      (let ((bad (find-if (lambda (tok)
                            (not (lookup-namespace-for-prefix
                                  element (if (string= tok "#default") nil tok))))
                          (split-whitespace v))))
        (when bad
          (format nil "extension-element-prefixes names ~s, which has no namespace" bad))))))

(define-validation-rule :XTSE0085 nil
  "a prefix in [xsl:]extension-element-prefixes is bound to a reserved namespace"
  "XSLT30TS math/math-3702"
  (element)
  ;; spec:xslt-30#err-XTSE0085 (implements) “It is a static error to use a prefix bound to a reserved namespace in the [xsl:]extension-element-prefixes attribute.”
  (let ((v (and (eq (nav:node-type element) :element)
                (%standard-attribute element "extension-element-prefixes"))))
    (when v
      (let ((bad (find-if (lambda (tok)
                            (let ((uri (lookup-namespace-for-prefix
                                        element (if (string= tok "#default") nil tok))))
                              (and uri (member uri +reserved-namespaces+ :test #'string=))))
                          (split-whitespace v))))
        (when bad
          (format nil "extension-element-prefixes names ~s, bound to a reserved namespace" bad))))))

;; Three XTSE0020 doors the schema-derived rule cannot see: each is a
;; constraint between an attribute and its CONTEXT, or on an AVT written
;; without curly brackets, rather than on a lexical space alone.
(defun %xsl-boolean-value (s)
  "S as XSLT's boolean (:yes / :no), or NIL when it is no boolean at all."
  (let ((v (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
    (cond ((member v '("yes" "true" "1") :test #'equal) :yes)
          ((member v '("no" "false" "0") :test #'equal) :no))))

(define-validation-rule :XTSE0020 "function"
  "xsl:function's override and override-extension-function disagree"
  "XSLT30TS decl/function/function-0117 (function-0116, yes with true, accepted)"
  (element :name :function-override-synonyms)
  ;; spec:xslt-30#function-visibility-and-overriding (implements) “If both attributes are present then they must have the same value.”
  (let* ((a (attr-value element nil "override"))
         (b (attr-value element nil "override-extension-function"))
         (va (and a (%xsl-boolean-value a)))
         (vb (and b (%xsl-boolean-value b))))
    (when (and va vb (not (eq va vb)))
      (format nil "override=~s and override-extension-function=~s must have the same value"
              a b))))

(define-validation-rule :XTSE0020 nil
  "xsl:import-schema's role, or an [xsl:]schema-role, that is not an NCName"
  "XSLT40TS decl/import-schema/import-schema-209 (role=\"1alpha\")"
  (element :name :schema-role-ncname)
  ;; spec:xslt-40#import-schema “Importing Schema Components” / spec:xslt-40#multiple-schemas “Multiple Schemas” (internal record of 2026-10-29): both are `ncname' in the syntax
  ;; summaries, and no code of their own is defined, so a value outside
  ;; that lexical space is the general one —
  ;; spec:xslt-40#err-XTSE0020 (implements) “It is a static error if an attribute (other than an attribute written using curly brackets in a position where an attribute value template is permitted) contains a value that is not one of the permitted values for that attribute.”
  (let ((role (and (xsl-element-p element "import-schema") (attr-value element nil "role")))
        (schema-role (%standard-attribute element "schema-role")))
    (cond ((and role (not (%ncname-lexical-p (xsl-trim role))))
           (format nil "xsl:import-schema role=~s is not an NCName" role))
          ((and schema-role (not (%ncname-lexical-p (xsl-trim schema-role))))
           (format nil "schema-role=~s is not an NCName" schema-role)))))

(define-validation-rule :XTSE0020 "message"
  "xsl:message terminate, written without curly brackets, is not a boolean"
  "XSLT30TS insn/message/message-0316"
  (element :name :message-terminate-fixed)
  ;; spec:xslt-30#err-XTSE0020 (implements) “attribute (other than an attribute written using curly brackets in a position where an attribute value template is permitted) contains a value that is not one of the permitted values for that attribute”
  ;; With curly brackets the value is known only at run time, where
  ;; EXEC-XSL-MESSAGE refuses it with XTDE0030.
  (let ((v (attr-value element nil "terminate")))
    (when (and v (not (avt-p v)) (null (%xsl-boolean-value v)))
      (format nil "terminate=~s is not one of yes/no/true/false/1/0" v))))

(define-validation-rule :XTSE0020 "param"
  "a function parameter's required attribute is other than yes"
  "XSLT30TS decl/function/function-0120b"
  (element :name :function-param-required)
  ;; spec:xslt-30#default-values-of-parameters (implements) “The only value permitted for a function parameter is yes”
  (let ((parent (nav:parent-node element))
        (required (attr-value element nil "required")))
    (when (and required parent (eq (nav:node-type parent) :element)
               (xsl-element-p parent "function")
               (not (eq (%xsl-boolean-value required) :yes))
               ;; spec:xslt-40#xsl-function-name “Function Name and Arity”: "A parameter is
               ;; optional if it has the attribute required=\"no\"" — a
               ;; value XSLT 3.0 refused here (2026-10-13, P1)
               (not (%optional-function-parameter-p element)))
      (format nil "required=~s on a function parameter — the only value permitted is yes"
              required))))

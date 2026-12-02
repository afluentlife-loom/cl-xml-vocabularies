;;;; xspec-driver.lisp — CL driver for the XSpec harness (session B,
;;;; parser slice).
;;;;
;;;; Parses `.xspec` fixtures into an internal scenario tree, per
;;;; docs/xspec-harness-spec.md §4.1's v1 subset and §4.4's refusal-
;;;; discipline: any construct outside the subset produces a PENDING
;;;; scenario carrying a reason, never aborts the file, never a
;;;; verdict. Sibling of qt3-driver.lisp / xslt30-driver.lisp — same
;;;; idiom (read through the navigator, package cl-xml-vocabularies/
;;;; test, the ELT-P/ATTRIBUTE-VALUE/ELEMENT-CHILDREN shims from
;;;; harness.lisp).
;;;;
;;;; THIS FILE IS THE PARSER ONLY. Running a parsed scenario against
;;;; an engine (via INVOKE-TEMPLATE-SCENARIO / TRANSFORM's function
;;;; and apply-templates entries — src/xslt/xslt.lisp), producing an
;;;; x:report, comparing to a golden — none of that is here. Those are
;;;; the spec's own separately-scoped sessions (RUN-XSPEC-SUITE /
;;;; RUN-XSPEC-CASES in §9's CL API table).

(in-package #:cl-xml-vocabularies/test)

(defparameter *xspec-namespace* "http://www.jenitennison.com/xslt/xspec")

(define-condition xspec-parse-error (error)
  ((reason :initarg :reason :reader xspec-parse-error-reason))
  (:report (lambda (c stream) (write-string (xspec-parse-error-reason c) stream)))
  (:documentation
   "Signalled for a construct outside the §4.1 v1 subset. Caught PER
    SCENARIO by PARSE-XSPEC-SCENARIO — never propagates past one
    scenario's parse, per §4.4's \"parse is total\" discipline. A
    malformed x:call+x:context clash (XSpec's own error) also signals
    this, since the spec treats it identically to an unsupported
    construct: the affected scenario becomes pending, not a verdict."))

(defun xspec-refuse (format &rest args)
  (error 'xspec-parse-error :reason (apply #'format nil format args)))

(defun xspec-elt-p (n local-name)
  (and (elt-p n)
       (string= (nav:local-name n) local-name)
       (string= (or (nav:namespace-uri n) "") *xspec-namespace*)))

(defun xspec-children (elem local-name)
  (remove-if-not (lambda (n) (xspec-elt-p n local-name)) (nav:child-nodes elem)))

(defun xspec-child (elem local-name)
  (car (xspec-children elem local-name)))

(defun xspec-trim (s)
  (and s (string-trim '(#\Space #\Tab #\Newline #\Return) s)))

(defun xspec-non-whitespace-children (elem)
  "ELEM's significant children for literal-content capture: element
   and non-whitespace-only text nodes, in document order. Whitespace-
   only text between elements is noise here — §5.1's node-comparison
   rule ignores it too, so capturing it would only be discarded work
   downstream, not a semantic loss."
  (remove-if (lambda (n)
               (and (text-p n) (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                      (nav:string-value n))))
             (nav:child-nodes elem)))

;;; ===================================================================
;;; Leaf structures
;;; ===================================================================

(defstruct xspec-param
  "One `x:param` (also reused for global `x:description/x:param` and
   `x:description/x:variable`, which share this shape). NAME is NIL
   for a purely positional argument. SELECT is an XPath string; when
   absent, CONTENT (literal child nodes) supplies the value instead —
   never both (an `x:param` with both is refused, matching every
   other value-or-content XSLT construct this engine already enforces
   the same way for xsl:variable/xsl:param/xsl:with-param)."
  name select content position)

(defstruct xspec-call
  "One resolved `x:call` — FUNCTION xor TEMPLATE, both possibly NIL if
   this is an EFFECTIVE call whose defining ancestor set neither (a
   malformed fixture; the runner will refuse it). PARAMS is this
   call's OWN param list — see RESOLVE-SCENARIO-INVOCATION for how an
   ancestor's call is inherited or overridden as a whole."
  function template (params nil :type list))

(defstruct xspec-context
  "One resolved `x:context`. CONTENT is literal child nodes (§4.1: XSpec
   wraps them in a document node — deferred to the RUNNER, since
   wrapping needs a builder this parser has no reason to touch)."
  href select mode content)

(defstruct xspec-expect
  "One `x:expect`. TEST is present XOR absent per §4.1's ladder; when
   present, SELECT/CONTENT/HREF are the comparison target for a non-
   boolean TEST result — when absent, they are compared against the
   scenario result directly. At most one of SELECT/CONTENT/HREF is
   set in a well-formed fixture (the parser does not itself enforce
   mutual exclusion beyond capturing whichever is present; a fixture
   with more than one is a fixture bug the runner will surface)."
  label test select href content)

;;; ===================================================================
;;; x:call / x:context — parse + merge
;;; ===================================================================

(defun parse-xspec-param (elem &optional position)
  (let ((select (attribute-value elem "select")))
    (make-xspec-param
      :name (attribute-value elem "name")
      :select select
      :content (unless select (xspec-non-whitespace-children elem))
      :position (or (let ((p (attribute-value elem "position")))
                      (and p (parse-integer p :junk-allowed t)))
                    position))))

(defun parse-xspec-call (elem)
  (make-xspec-call
    :function (attribute-value elem "function")
    :template (attribute-value elem "template")
    :params (loop for p in (xspec-children elem "param")
                  for i from 1
                  collect (parse-xspec-param p i))))

(defun parse-xspec-context (elem)
  (let ((select (attribute-value elem "select"))
        (href (attribute-value elem "href")))
    (make-xspec-context
      :href href
      :select select
      :mode (attribute-value elem "mode")
      :content (unless (or select href) (xspec-non-whitespace-children elem)))))

(defun resolve-scenario-invocation (elem ancestor-call ancestor-context)
  "This SCENARIO ELEMENT's effective (values call context), merging
   over ANCESTOR-CALL/ANCESTOR-CONTEXT per §4.1's \"a child scenario's
   x:call/x:context merges over its ancestors'\".

   INTERPRETATION (unverified against a real XSpec/Saxon differential
   — the spec names the RULE, not the algorithm; this is this
   parser's reading of it, to be checked against goldens once §6's
   oracle pipeline exists): an element with ITS OWN x:call/x:context
   child is authoritative for that WHOLE construct — its own params
   (or literal content), even if empty, REPLACE the ancestor's rather
   than merging per-name (the tutorial's own fixture requires this:
   the outer scenario declares @function with no params, the inner
   scenario declares its OWN x:call with a param and no @function,
   and the inner one's SINGLE param is what runs, not zero-plus-one).
   Only a MISSING attribute (@function/@template on x:call; @href/
   @select/@mode on x:context, each independently) falls back to the
   nearest ancestor's value for that construct.

   x:call and x:context are mutually exclusive PER KIND at the
   nearest-defining level: an element with both a own x:call and its
   own x:context child is XSpec's own clash error (refused). Across
   ancestors, the NEAREST kind found (own, else walking up) wins
   outright — a scenario does not inherit x:call from one ancestor and
   x:context from a nearer one; whichever kind the nearest defining
   ancestor chose is the only kind in force for this whole subtree
   unless a descendant re-declares (either kind)."
  (let ((own-call (xspec-child elem "call"))
        (own-context (xspec-child elem "context")))
    (when (and own-call own-context)
      (xspec-refuse "x:call and x:context in the same scenario"))
    (cond
      (own-call
       (let ((c (parse-xspec-call own-call)))
         (values (make-xspec-call
                   :function (or (xspec-call-function c)
                                 (and ancestor-call (xspec-call-function ancestor-call)))
                   :template (or (xspec-call-template c)
                                 (and ancestor-call (xspec-call-template ancestor-call)))
                   :params (xspec-call-params c))
                 nil)))
      (own-context
       (let ((c (parse-xspec-context own-context)))
         (values nil
                 (make-xspec-context
                   :href (or (xspec-context-href c)
                             (and ancestor-context (xspec-context-href ancestor-context)))
                   :select (or (xspec-context-select c)
                               (and ancestor-context (xspec-context-select ancestor-context)))
                   :mode (or (xspec-context-mode c)
                             (and ancestor-context (xspec-context-mode ancestor-context)))
                   :content (xspec-context-content c)))))
      (t (values ancestor-call ancestor-context)))))

;;; ===================================================================
;;; x:expect
;;; ===================================================================

(defun parse-xspec-expect (elem)
  (make-xspec-expect
    :label (attribute-value elem "label")
    :test (attribute-value elem "test")
    :select (attribute-value elem "select")
    :href (attribute-value elem "href")
    :content (unless (or (attribute-value elem "select") (attribute-value elem "href"))
               (xspec-non-whitespace-children elem))))

;;; ===================================================================
;;; x:scenario — recursive descent, refusal-into-pending
;;; ===================================================================

(defstruct xspec-scenario
  "One `x:scenario`, after merge resolution. PATH is this scenario's
   position for report identity (§6: \"identity of the (scenario-path,
   expect-label) tree\") — a list of 0-based sibling indices from the
   x:description root, e.g. (1 0) for the second top-level scenario's
   first child. PENDING-REASON is a string when this scenario (or an
   ancestor, propagated) is pending — from `@pending`/`<x:pending>` OR
   from a caught XSPEC-PARSE-ERROR; NIL means runnable. CALL/CONTEXT
   are already fully resolved (RESOLVE-SCENARIO-INVOCATION) — never
   both non-NIL. A PENDING scenario's CALL/CONTEXT/EXPECTS may be
   incomplete or NIL; nothing downstream should read them."
  label path pending-reason focus (call nil) (context nil)
  (expects nil :type list) (children nil :type list))

(defun xspec-own-pending-reason (elem)
  "This SCENARIO ELEMENT's own `@pending` or `<x:pending>` reason, or
   NIL if neither is present. `@pending=\"true\"` with no text and no
   `<x:pending>` child gets a generic reason — XSpec allows a bare
   boolean flag with no explanation, and \"marked @pending\" is enough
   for the report; a written reason (attribute value or element
   content) is preferred verbatim when present."
  (let ((attr (attribute-value elem "pending"))
        (elt (xspec-child elem "pending")))
    (cond
      (elt (let ((text (xspec-trim (nav:string-value elt))))
             (if (plusp (length text)) text "marked @pending")))
      ((and attr (not (member attr '("false" "no" "0") :test #'string-equal)))
       (if (member attr '("true" "yes" "1") :test #'string-equal)
           "marked @pending"
           attr)) ; XSpec also allows @pending's value to BE the reason text
      (t nil))))

(defun xspec-focus-p (elem)
  (let ((v (attribute-value elem "focus")))
    (and v (not (member v '("false" "no" "0") :test #'string-equal)))))

(defun parse-xspec-scenario (elem path ancestor-call ancestor-context
                             inherited-pending-reason)
  "ELEM (an x:scenario), at PATH, with the invocation ANCESTOR-CALL/
   ANCESTOR-CONTEXT already resolved down to ELEM's parent and
   INHERITED-PENDING-REASON non-NIL iff an ancestor is pending
   (§4.1: `@pending` \"propagates to descendants\").

   Refusal discipline (§4.4): any XSPEC-PARSE-ERROR signalled while
   resolving THIS scenario's own invocation/expects is caught HERE —
   the scenario becomes pending with that reason, its CHILDREN are
   NOT parsed (a scenario whose own shape refused parsing has nothing
   trustworthy to inherit from), and parsing of this scenario's
   SIBLINGS is unaffected (the caller's loop is untouched by this
   handler-case)."
  (let* ((own-pending (xspec-own-pending-reason elem))
         ;; OWN wins over inherited: a scenario's own explicit reason
         ;; is more specific than "an ancestor is pending" and should
         ;; be what the report shows.
         (pending-reason (or own-pending inherited-pending-reason)))
    (handler-case
        (multiple-value-bind (call context)
            (resolve-scenario-invocation elem ancestor-call ancestor-context)
          (let ((expects (mapcar #'parse-xspec-expect (xspec-children elem "expect"))))
            (make-xspec-scenario
              :label (attribute-value elem "label")
              :path path
              :pending-reason pending-reason
              :focus (xspec-focus-p elem)
              :call call
              :context context
              :expects expects
              :children
                (loop for child in (xspec-children elem "scenario")
                      for i from 0
                      collect (parse-xspec-scenario child (append path (list i))
                                                    call context pending-reason)))))
      (xspec-parse-error (c)
        (make-xspec-scenario
          :label (attribute-value elem "label")
          :path path
          :pending-reason (or pending-reason (xspec-parse-error-reason c))
          :focus (xspec-focus-p elem))))))

;;; ===================================================================
;;; x:description — the file root
;;; ===================================================================

(defstruct xspec-description
  stylesheet-uri xslt-version (global-params nil :type list)
  (scenarios nil :type list) focused-p)

(defun parse-xspec-global-param (elem)
  "A global `x:description/x:param` or `x:description/x:variable` —
   the same shape as a scenario-level x:param (name + select-or-
   content); §4.1 groups them together (\"Global x:param and
   x:variable with @select or literal content\")."
  (make-xspec-param
    :name (attribute-value elem "name")
    :select (attribute-value elem "select")
    :content (unless (attribute-value elem "select")
               (xspec-non-whitespace-children elem))))

(defun parse-xspec-description (root)
  "ROOT is the parsed document's `x:description` element (or the
   document node above it — either is accepted, matching the
   navigator's own DOCUMENT-ELEMENT convention elsewhere in this
   codebase)."
  (let ((elem (if (eq (nav:node-type root) :document)
                  (nav:document-element root)
                  root)))
    (unless (xspec-elt-p elem "description")
      (xspec-refuse "root element is not x:description"))
    (let* ((version (or (attribute-value elem "xslt-version") "3.0"))
           (version-pending (unless (string= version "3.0")
                              (format nil "xslt-version ~s not supported (v1 accepts only \"3.0\")"
                                      version)))
           (global-params
             (append (mapcar #'parse-xspec-global-param (xspec-children elem "param"))
                     (mapcar #'parse-xspec-global-param (xspec-children elem "variable"))))
           (scenarios
             (loop for child in (xspec-children elem "scenario")
                   for i from 0
                   collect (parse-xspec-scenario child (list i) nil nil version-pending))))
      (make-xspec-description
        :stylesheet-uri (attribute-value elem "stylesheet")
        :xslt-version version
        :global-params global-params
        :scenarios scenarios
        :focused-p (xspec-any-focused-p scenarios)))))

(defun xspec-any-focused-p (scenarios)
  "True if any scenario in SCENARIOS (recursively) carries `@focus` —
   §4.1: \"presence of any focus marks the whole REPORT as focused\"."
  (some (lambda (s)
          (or (xspec-scenario-focus s)
              (xspec-any-focused-p (xspec-scenario-children s))))
        scenarios))

(defun parse-xspec-file (pathname)
  "Parse PATHNAME (an `.xspec` file) into an XSPEC-DESCRIPTION. Total:
   an unsupported construct anywhere below the root becomes a pending
   scenario, never a signalled error out of this function — only a
   malformed ROOT (not x:description at all) propagates, since there
   is no scenario to attribute that refusal to."
  (parse-xspec-description (nav:parse-xml (pathname pathname))))

;;;; static-exclusion.lisp — use-when and static parameters (XSLT 3.0 §3.13).
;;;;
;;;; `use-when` is evaluated at COMPILE TIME, and an element whose
;;;; use-when is false is removed from the stylesheet before anything
;;;; else sees it — before validation, before compilation, before
;;;; xsl:include is resolved. It is conditional compilation, not a
;;;; runtime test, and nothing here implemented it.
;;;;
;;;; That absence is why the XSLT30TS `static` set was 1 pass / 47 fail
;;;; and `use-when` 34/61. The failures do not look like a missing
;;;; feature at first — they look like scattered output mismatches:
;;;;
;;;;   expected 3 childs, got 4 (nothing vs <print_b>)   element not removed
;;;;   XTSE0165 cannot retrieve "false_include.xsl"      include not skipped
;;;;   "{$static-param}" came through as literal text    param never bound
;;;;
;;;; — three symptoms of one thing.
;;;;
;;;; WHY A COPY. Pruning rewrites the stylesheet tree, and that tree
;;;; belongs to the caller: `(transform doc src)` must not leave DOC
;;;; altered. The copy is taken only when a use-when actually appears,
;;;; so stylesheets that do not use the feature pay nothing.

(in-package #:cl-xml-vocabularies/xslt)

;;; *STATIC-PARAMETER-OVERRIDES* — the caller's values for
;;; `xsl:param static="yes"` — is declared in compiler.lisp, which
;;; BINDS it and loads first. Read here.

(defmacro with-static-expression (&body body)
  "Run BODY as the evaluation of a STATIC EXPRESSION (XSLT 3.0 §9.7 @static-expression-evaluation).

   §9.7 @rec-definition: `A static expression is an XPath expression whose value must
   be computed during static analysis of the stylesheet.'

   It names three contexts and this file is where all three are
   evaluated: `[xsl:]use-when` attributes, the select of a static
   xsl:variable/xsl:param, and shadow attributes. Wrapping each of
   them is what makes the flag mean what it says, so the macro is used
   at all three sites and nowhere else.

   What it buys: the availability functions answer for the processor
   performing STATIC ANALYSIS here, and for the processor performing
   dynamic evaluation elsewhere (§5.3.2). Concretely,
   `use-when=\"element-available('xsl:evaluate')\"` is true and
   `system-property('xsl:supports-dynamic-evaluation')` is `yes` in a
   use-when even though a run-time call answers false/`no` while the
   feature is disabled — §10.4.4's rules 1 and 3. Without the flag
   both answers followed the run-time configuration, which is the
   correct answer to a question nobody asked here.

   Not folded into WITH-STATIC-NAMESPACES, which looks like the same
   seam and is not: that macro takes an ELEMENT and two of these three
   sites can run without one.

   Reached as an INTERNAL symbol (`fn::`), the same way this system
   reaches *STATIC-STYLESHEET-DOCUMENT* and *XSLT-INSTRUCTION-NAMES*:
   these are the XSLT layer telling the function library about the
   phase it is in, not part of the library's public surface."
  `(let ((cl-xml-vocabularies/fn::*in-static-expression* t))
     ,@body))

(defmacro with-static-namespaces ((element) &body body)
  "Run BODY with ELEMENT's in-scope namespaces as the static context.

   A use-when expression is written on an element and resolves its
   prefixes there, like any other expression in the stylesheet — but
   the static pass runs BEFORE compilation stamps expressions with
   their context, so nothing was bound and every prefix in a static
   expression was unresolvable. Invisible until the availability
   functions started REPORTING an unresolvable prefix (XTDE1400)
   instead of quietly answering false: four use-when cases turned from
   pass to fail, which is the discharge-shaped hazard again — the
   engine had been wrong all along and the error had nowhere to
   surface.

   The element's [xsl:]xpath-default-namespace is part of the same
   static context, and was missing the same way until 2026-10-04: an
   unprefixed type name under xpath-default-namespace=XSD (use-when-0118,
   `'abc' instance of string') resolved in NO namespace. Bound only where
   one is declared, so an expression without one keeps the default it had.

   So is its STATIC BASE URI, missing the same way until 2026-10-05: an
   xml:base on the element or an ancestor (use-when-0135/0136,
   `static-base-uri()' in a static variable with xml:base=\"../sub\")
   left the module's file as the base. Bound only where an xml:base
   is in scope, for the same reason.

   The bindings are the element's applicable static namespaces
   (ELEMENT-STATIC-NAMESPACE-BINDINGS, the compiler's one owner), as for
   every other expression (2026-10-13, P3).

   …and NOTHING ELSE is implicit but `xml' (%PREDECLARED-PREFIX-URI, the
   compiled expressions' owner of the same rule): the navigator's fallback
   to XPath's seven predeclared prefixes is rebound to that one, so
   `fn:new-function()' with no xmlns:fn is XPST0081 here as it is in a
   compiled expression, not a call to a function in a namespace the
   stylesheet never declared (the XSLT 3.0 corpus's forwards-008, which CL
   answered XPST0017 and Rust XPST0081; internal record of 2026-10-31 S2).
   spec:xslt-30#static-context (implements) “are the namespace declarations that are in scope for the containing element”
   spec:xslt-40#static-context (implements) “are the applicable static namespaces for the containing element”"
  (let ((e (gensym "ELEMENT")) (default (gensym "DEFAULT")) (run (gensym "RUN")))
    `(let* ((,e ,element)
            (,default (element-in-scope-default-namespace ,e))
            (cl-xml-vocabularies/dom:*static-namespace-bindings*
              (append (element-static-namespace-bindings ,e)
                      cl-xml-vocabularies/dom:*static-namespace-bindings*))
            (cl-xml-vocabularies/dom:*implicit-namespace-bindings*
              (list (cons "xml" (%predeclared-prefix-uri "xml"))))
            (cl-xml-vocabularies/dom:*default-element-namespace*
              (or ,default cl-xml-vocabularies/dom:*default-element-namespace*)))
       (flet ((,run () ,@body))
         (let ((base (element-static-base-uri ,e)))
           (if (and base (plusp (length base)))
               (cl-xml-vocabularies/fn:with-xpath-context (:xslt-base-uri base)
                 (,run))
               (,run)))))))

(defun static-expression-environment (bindings)
  "THE environment a static expression is evaluated in, inside
   WITH-STATIC-NAMESPACES: BINDINGS, the static variables in scope ((NAME
   . VALUE) …), bound in a fresh environment whose function-namespace
   table keeps only the DEFAULT function namespace (the unprefixed entry
   of EVAL::+DEFAULT-NAMESPACE-PACKAGES+). A prefixed call then resolves
   only through a prefix the element binds (ENV-RESOLVE-FUNCTION's
   static-binding arm) — `fn:true()' with no xmlns:fn is XPST0081, as in a
   compiled expression (CHECK-FUNCTION-REFERENCES), where the default
   table's `fn', `math', `map' and `array' answered it for a stylesheet that
   never declared them (internal record of 2026-10-31 S2). The three static sites —
   STATIC-PARAMETER-BINDINGS, USE-WHEN-FALSE-P, SHADOW-ATTRIBUTE-VALUE —
   each built this environment by hand until then."
  (let ((env (cl-xml-vocabularies/eval:make-environment
              :namespace-packages (remove-if #'stringp
                                             cl-xml-vocabularies/eval::+default-namespace-packages+
                                             :key #'car))))
    (dolist (b bindings env)
      (setf env (cl-xml-vocabularies/eval:env-bind-variable env (car b) (cdr b))))))

(defun %module-static-names (root)
  "The names of ROOT's own top-level static xsl:param / xsl:variable
   declarations, in any position — the module's static names, for
   %REFUSE-FORWARD-STATIC-REFERENCE."
  (loop for child in (nav:child-nodes root)
        when (and (or (xsl-element-p child "param") (xsl-element-p child "variable"))
                  (member (attr-value child nil "static") '("yes" "true" "1") :test #'equal)
                  (attr-value child nil "name"))
          collect (attr-value child nil "name")))

(defun %refuse-forward-static-reference (select name bindings module-static-names)
  "XPST0008 when the static variable NAME's SELECT references a
   no-namespace variable that no binding inside SELECT hides, that is not
   among BINDINGS (the static variables declared before it), and that IS
   declared as a static variable later in this same module
   (MODULE-STATIC-NAMES) — a FORWARD reference: XSLT 3.0 §3.13 keeps
   static variables in scope for one another in declaration order only
   (error-0640p).

   A name this module does not declare is LEFT ALONE: it may be a static
   variable of an imported module, which is in scope here (use-when-0137
   reads an imported $flip-flop). The first cut (adbfb6bd) refused every
   name outside BINDINGS — and BINDINGS hold this module's statics only —
   so a static variable reading an imported one was a false XPST0008.
   A select that does not parse is left to the evaluation's own handling."
  (let ((ir (handler-case (cl-xml-vocabularies/parser::parse-xpath select)
              (cl-xml-vocabularies/parser::xpath-parse-error () nil))))
    (when ir
      (dolist (ref (ir-variable-reference-names ir))
        (when (and (eq (symbol-package ref) cl-xml-vocabularies/eqname:*no-namespace-package*)
                   (not (assoc (symbol-name ref) bindings :test #'equal))
                   (member (symbol-name ref) module-static-names :test #'equal)
                   (%selfref-in-form-p ir ref '()))
          (xslt-compile-error
           "XPST0008 — the static variable $~a references $~a, which is not a ~
            static variable declared before it (XSLT 3.0 §3.13)"
           name (symbol-name ref)))))))

(defvar *static-declarations* nil
  "Every static declaration the current tree-order walk has met, newest
   first, as (NAME KIND INITIALIZED-P VALUE GROUP) — the record
   %NOTE-STATIC-DECLARATION judges XTSE3450 against — held in a one-cell
   BOX, so a nested walk adds to the same record. NIL outside a walk; the
   outermost STATIC-PARAMETER-BINDINGS binds it.")

(defvar *static-precedence-group* nil
  "The import precedence of the module being walked, as (PATH . (N)):
   PATH the import indices from the principal module down to it, N the
   count of imports this group has made so far (shared by an included
   module, which has its includer's precedence — and whose imports are
   its includer's). See %HIGHER-PRECEDENCE-P.")

(defvar *static-walk-ancestry* '()
  "Truenames (with any #fragment) of the modules the static walk is
   inside — a module that includes or imports itself is not descended
   into twice here; the compiler's walk reports XTSE0180/XTSE0210.")

(defun %higher-precedence-p (a b)
  "Does precedence group A have higher import precedence than B? XSLT
   3.0 §3.11.3: a module's declarations outrank everything it imports,
   and of two imports by one module the later outranks the earlier — so
   with groups as import-index PATHS from the principal, an ancestor (a
   path that is a prefix of the other) is higher, and otherwise the
   larger index where the paths first differ."
  (let ((pa (car a)) (pb (car b)))
    (loop
      (cond ((and (null pa) (null pb)) (return nil))  ; the same group
            ((null pa) (return t))                    ; A imports B
            ((null pb) (return nil))                  ; B imports A
            ((/= (car pa) (car pb)) (return (> (car pa) (car pb)))))
      (setf pa (cdr pa) pb (cdr pb)))))

(defun %note-static-declaration (element name value initialized-p)
  "Record the static declaration ELEMENT of NAME with VALUE, and answer
   the binding (NAME . VALUE). XTSE3450 when an EARLIER declaration of
   NAME (in stylesheet tree order) has a different import precedence
   and the two are inconsistent — XSLT 3.0 §9.6: \"two declarations are
   consistent if (a) they are either both xsl:variable elements, or both
   xsl:param elements, and (b) if the variables are initialized (that
   is, if the elements are xsl:variable elements, or if they are
   xsl:param elements and no value for the parameter is externally
   supplied) then the values of both variables must be identical, and
   must not contain function items.\" Only when the later declaration
   has the HIGHER precedence: an xsl:import may follow declarations in
   XSLT 3.0, and a lower-precedence redeclaration later in tree order is
   allowed to differ (static-022/024 — the first cut assumed later meant
   higher and refused both). A comparison deep-equal cannot make (a
   function item) is inconsistent."
  (let ((kind (if (xsl-element-p element "param") :param :variable))
        (earlier (find name (car *static-declarations*) :key #'first :test #'equal)))
    (when (and earlier
               (%higher-precedence-p *static-precedence-group* (fifth earlier)))
      (unless (and (eq kind (second earlier))
                   (or (not initialized-p) (not (third earlier))
                       (handler-case
                           (eq (fn-ns:|deep-equal|
                                (fourth earlier) value)
                               :true)
                         (error () nil))))
        (xslt-compile-error
         "XTSE3450 — the static ~(~a~) $~a is inconsistent with an earlier static ~
          declaration of the same name that has lower import precedence"
         kind name)))
    (push (list name kind initialized-p value *static-precedence-group*)
          (car *static-declarations*))
    ;; \"If two static variables declared within the same package have
    ;; the same name, the one that has higher import precedence is
    ;; used\" — so a LOWER-precedence redeclaration later in tree order
    ;; binds the higher one's value, never its own (static-022: v4 is 3,
    ;; not the import's 1; use-when-0134: $inc stays true)
    (let ((best (reduce (lambda (x y)
                          (if (%higher-precedence-p (fifth y) (fifth x)) y x))
                        (remove name (car *static-declarations*)
                                :key #'first :test-not #'equal))))
      (cons name (fourth best)))))

(defun %static-module-root (element base)
  "(values ROOT KEY) for the module the xsl:include / xsl:import ELEMENT
   names — the stylesheet element (or embedded module) and its identity
   (truename, with the #fragment) — or NIL when it cannot be read here.
   The href resolves against ELEMENT's static base URI, else BASE (a
   pruned tree's nodes carry none). Reading it is the compiler's job
   (PROCESS-INCLUDE-IMPORT), which reports a missing module as XTSE0165;
   this walk only looks for static declarations, so a module it cannot
   read contributes none."
  (let* ((href (attr-value element nil "href"))
         (hash (and href (position #\# href)))
         (fragment (and hash (subseq href (1+ hash))))
         (dir (cond ((%element-local-base element))
                    (base (module-base-directory base))
                    ;; the element's own document — a parsed module knows
                    ;; where it came from (a pruned tree does not: BASE)
                    ((let ((b (nav:base-uri (nav:root element))))
                       (and b (plusp (length (princ-to-string b)))
                            (module-base-directory (princ-to-string b)))))
                    (t (host:default-directory)))))
    (when href
      (handler-case
          ;; the module's identity as the compiler reads it — a file's
          ;; truename, or an archive part's URI (internal record of 2026-11-19)
          (let* ((path (%module-reference-truename
                        (%module-reference-pathname (if hash (subseq href 0 hash) href) dir)))
                 (key (and path (if fragment
                                    (concatenate 'string path "#" fragment)
                                    path))))
            (when (and path (not (member key *static-walk-ancestry* :test #'equal))
                       ;; a module already known to declare no statics in
                       ;; its closure (%CLOSURE-DECLARES-STATICS-P) is not
                       ;; parsed again: the walk has nothing to read there
                       (not (and *static-module-cache*
                                 (eq :no (gethash (prin1-to-string (cons :statics key))
                                                  *static-module-cache*)))))
              ;; one parse per compilation, shared with the compiler
              ;; (%PARSE-MODULE)
              (let ((node (embedded-module-or-document
                           (%parse-module path)
                           fragment href)))
                (values (if (eq (nav:node-type node) :document)
                            (nav:document-element node)
                            node)
                        key))))
        (error () nil)))))

(defun %closure-declares-statics-p (root key)
  "Does the module ROOT (identity KEY, or NIL for a root asked about
   directly — a principal, a pruned tree), or any module it includes or
   imports, declare a static variable? A walk into a module that
   declares none — the usual case — adds nothing to the bindings, and was
   most of the tree-order walk's cost (XSLT30TS `import': 204 nested
   walks where main made none). Answered once per KEY per compilation
   (*STATIC-MODULE-CACHE*, under (:statics . KEY)); a module this walk is
   already inside counts as declaring none, so a cycle terminates."
  (let ((cache-key (and key *static-module-cache* (prin1-to-string (cons :statics key)))))
    (multiple-value-bind (known found) (and cache-key (gethash cache-key *static-module-cache*))
      (if found
          (eq known :yes)
          (let ((answer
                  (let ((*static-walk-ancestry* (if key (cons key *static-walk-ancestry*)
                                                    *static-walk-ancestry*)))
                    (some (lambda (c)
                            (cond ((or (xsl-element-p c "param") (xsl-element-p c "variable"))
                                   (member (attr-value c nil "static") '("yes" "true" "1")
                                           :test #'equal))
                                  ((or (xsl-element-p c "include") (xsl-element-p c "import"))
                                   (multiple-value-bind (sub sub-key) (%static-module-root c nil)
                                     (and sub (%closure-declares-statics-p sub sub-key))))))
                          (nav:child-nodes root)))))
            (when cache-key
              (setf (gethash cache-key *static-module-cache*) (if answer :yes :no)))
            (and answer t))))))

(defun %static-walk-reference (child bindings base)
  "BINDINGS (newest first) after CHILD, when CHILD is an xsl:include or
   xsl:import whose use-when holds: its module's declarations walked in
   place, under BINDINGS — stylesheet tree order (§9.6). An import opens
   the next precedence group of the current one; an include shares it.
   Any other CHILD, or a module this walk cannot read, leaves BINDINGS
   as they are. Extracted from STATIC-PARAMETER-BINDINGS (the CC band)."
  (if (and (or (xsl-element-p child "include") (xsl-element-p child "import"))
           (not (let ((expr (use-when-expression child (reverse bindings))))
                  (and expr (use-when-false-p expr (reverse bindings) child)))))
      (multiple-value-bind (sub key) (%static-module-root child base)
        (if (and sub (%closure-declares-statics-p sub key))
            (reverse
             (let ((*inherited-static-bindings* (reverse bindings))
                   (*static-walk-ancestry* (cons key *static-walk-ancestry*))
                   (*static-precedence-group*
                     (if (xsl-element-p child "import")
                         ;; the Nth import of this precedence group
                         (cons (append (car *static-precedence-group*)
                                       (list (incf (car (cdr *static-precedence-group*)))))
                               (list 0))
                         *static-precedence-group*)))
               (static-parameter-bindings sub :base key)))
            bindings))
      bindings))

(defun static-parameter-bindings (root &key until base record)
  "Bind top-level `xsl:param static=\"yes\"` for the static context.

   These are the only variables a use-when expression may reference.
   Their `select` is evaluated with NO context item — there is no source
   document at compile time, which is the whole point of `static`.
   A caller-supplied value (*STATIC-PARAMETER-OVERRIDES*) wins over
   the declared default.

   A static parameter MAY reference the static parameters declared
   before it (§3.5: they are in scope for one another in declaration
   order), so each select is evaluated with the bindings collected so
   far. Evaluated with an empty environment instead,
   `select=\"upper-case($static-param)\"` raised an unbound-variable
   error, the handler below turned it into NIL, and the parameter that
   derived from another silently became the empty sequence.

   THE SAME OMISSION, ONE LEVEL OVER, FOUND 2026-08-30. This is one of
   §9.7's three static-expression contexts and it was the only one of
   the three not evaluated inside WITH-STATIC-NAMESPACES — so a prefix
   declared on the stylesheet element, or on the xsl:param itself, was
   unresolvable HERE while resolving perfectly in a use-when and in a
   shadow attribute a few lines below. The failure took the identical
   route the paragraph above describes: the error reached the
   HANDLER-CASE, became NIL, and the parameter became the empty
   sequence with nothing said.

   That is the shape to watch for in this file. Both defects are the
   same sentence — a static expression evaluated without part of its
   static context, discharged into silence — and the reason the second
   survived the first is that nothing asked whether the three contexts
   agree. tools/static-expression-guard.lisp now asks."
  (let ((bindings (reverse *inherited-static-bindings*))
        ;; the outermost walk owns the declaration record and the
        ;; principal's precedence group; a nested one shares them
        (*static-declarations* (if *static-precedence-group*
                                   *static-declarations*
                                   (list '())))
        (*static-precedence-group* (or *static-precedence-group* (cons '() (list 0)))))
    (dolist (child (nav:child-nodes root)
                   (remove-duplicates (nreverse bindings) :key #'car :test #'equal))
      ;; UNTIL: the bindings in scope AT an element — the point an
      ;; xsl:include / xsl:import hands its module (PROCESS-INCLUDE-IMPORT)
      (when (eq child until)
        (return (remove-duplicates (nreverse bindings) :key #'car :test #'equal)))
      ;; Stylesheet tree order (§9.6): an xsl:include / xsl:import is
      ;; replaced by its module's declarations, so they are walked HERE,
      ;; in place, under the bindings collected so far — unless its own
      ;; use-when excludes it. Duplicates keep the LAST (most recent)
      ;; declaration, the one a reference sees.
      ;; RECORD: the bindings in scope at each reference, for
      ;; %STATIC-BINDINGS-AT — the same value UNTIL would return there
      (when (and record (or (xsl-element-p child "include") (xsl-element-p child "import")))
        (setf (gethash child record)
              (remove-duplicates (reverse bindings) :key #'car :test #'equal)))
      (setf bindings (%static-walk-reference child bindings base))
      ;; xsl:param AND xsl:variable: XSLT 3.0 §3.13's static variables are
      ;; both, and a use-when may reference either. Until 2026-09-07 only
      ;; the parameter was bound, so `use-when="false() and $RUN"' over a
      ;; static xsl:variable failed to evaluate and the discharge below
      ;; KEPT the element — the XSLT30TS strm sets write exactly that
      ;; (si-for-each-group-C feg-006, su-filter-A), and the kept bodies
      ;; were the ones the streamability analysis then refused.
      (when (and (eq (nav:node-type child) :element)
                 (equal (nav:namespace-uri child) +xsl-namespace+)
                 (member (nav:local-name child) '("param" "variable") :test #'equal)
                 (member (%static-pass-attribute child "static" (reverse bindings))
                         '("yes" "true" "1") :test #'equal))
        (let* ((name (attr-value child nil "name"))
               (select (attr-value child nil "select"))
               (override (assoc name *static-parameter-overrides*
                                :test #'equal)))
          (cond
            (override (push (%note-static-declaration child name (cdr override) nil)
                            bindings))
            ;; A REQUIRED static parameter nobody supplied: XTDE0050,
            ;; \"if a stylesheet parameter is required and no value is
            ;; supplied\" — raised HERE, in the static phase, because a
            ;; static parameter's value is settled before the transform
            ;; (§9.6); the run-time door never sees it (static-004a).
            ((and (xsl-element-p child "param")
                  (member (xsl-trim (attr-value child nil "required"))
                          '("yes" "true" "1") :test #'equal))
             (xslt-compile-error
              "XTDE0050 — the required static parameter $~a was not supplied"
              name))
            ((and name select)
             ;; A reference to a static variable not declared BEFORE this
             ;; one is XPST0008 — judged before evaluating, because the
             ;; evaluation below discharges its errors to NIL (see the
             ;; docstring) and the forward reference then surfaced only
             ;; when a transform evaluated the global (error-0640p:
             ;; RUNTIME-ONLY until slice 4, 2026-10-04).
             (%refuse-forward-static-reference select name bindings
                                               (%module-static-names root))
             (push (%note-static-declaration
                    child name
                         (handler-case
                             (with-static-expression
                               ;; CHILD, not ROOT: a prefix may be
                               ;; declared on the xsl:param element
                               ;; itself, and IN-SCOPE-NAMESPACE-BINDINGS
                               ;; there already carries everything the
                               ;; stylesheet element declares. Measured
                               ;; 2026-08-30 — binding against the root
                               ;; instead leaves the param-local
                               ;; declaration unresolvable, which is the
                               ;; same silent failure one level in.
                               (with-static-namespaces (child)
                                 (cl-xml-vocabularies/eval:evaluate-xpath
                                  select :environment (static-expression-environment bindings)
                                  :xslt-host t
                                  ;; in the declaration's own XPath
                                  ;; language (decision of 2026-12-04)
                                  :language-version (static-element-language-version child))))
                           ;; §9.7: \"If a dynamic error occurs during
                           ;; evaluation of a static expression, it is
                           ;; treated as a static error\" — the same
                           ;; rule, and the same limits, as use-when
                           ;; (USE-WHEN-FALSE-P). Discharged to NIL until
                           ;; 2026-10-05: transform-004's $decider became
                           ;; the empty sequence with nothing said.
                           (error (c)
                             (if (%use-when-error-discharged-p c child) nil (error c))))
                    t)
                   bindings))))))))

(defun use-when-attribute (element)
  "ELEMENT's use-when, wherever it is spelled.

   Unqualified on an XSLT element; `xsl:use-when` on a literal result
   element, because an unqualified attribute there belongs to the
   result vocabulary rather than to XSLT.

   On an XSLT element it must be the UNQUALIFIED attribute, never a stray
   `xsl:use-when` (use-when-0412/0413/0414/0416, XTSE0090). ATTR-VALUE
   with a NIL namespace means exactly that since 2026-10-04; until then it
   matched any namespace and this function selected by hand."
  (if (xsl-element-p element)
      (attr-value element nil "use-when")
      (attr-value element +xsl-namespace+ "use-when")))

(defun use-when-expression (element bindings)
  "The use-when expression the static pass evaluates for ELEMENT: on an
   XSLT element, a shadow `_use-when' evaluated as a static AVT under
   BINDINGS when present (%STATIC-PASS-ATTRIBUTE), else USE-WHEN-ATTRIBUTE."
  (if (xsl-element-p element)
      (%static-pass-attribute element "use-when" bindings)
      (use-when-attribute element)))

(defun %forwards-compatible-ignored-p (element)
  "Does forwards compatible processing IGNORE ELEMENT — is ELEMENT, or an
   ancestor A of it, an xsl: element processed with forwards compatible
   behaviour (its effective version above the processor's,
   VERSION-FORWARDS-COMPATIBLE-P) that is either

   (a) a child of xsl:stylesheet, xsl:transform or xsl:package that may
       not appear there (not in +XSLT-DECLARATION-ELEMENTS+; xsl:expose
       under xsl:package) — `the element and its content':
       spec:xslt-30#forwards (implements) “If the element is in the XSLT namespace and appears as a child of the xsl:stylesheet element, and XSLT 3.0 does not allow the element to appear as a child of the xsl:stylesheet element, then the element and its content must be ignored”
       spec:xslt-40#forwards (implements) “If the element is in the XSLT namespace and appears as a child of the xsl:stylesheet element, and XSLT 4.0 does not allow the element to appear as a child of the xsl:stylesheet element, then the element and its content must be ignored”
   (b) an element XSLT does not define (XSLT-DEFINED-ELEMENT-P) with an
       xsl:fallback child, ELEMENT being A itself or below a child of A
       other than an xsl:fallback — what is inside the fallback is
       evaluated, and analysed:
       spec:xslt-30#forwards (implements) “If the element has one or more xsl:fallback children, then no error is reported either statically or dynamically”
       spec:xslt-40#forwards (implements) “If the element has one or more xsl:fallback children, then no error is raised either statically or dynamically”
       spec:xslt-30#forwards (implements) “Siblings of the xsl:fallback elements are ignored, even if they are valid XSLT 3.0 instructions”
       spec:xslt-40#forwards (implements) “Siblings of the xsl:fallback elements are ignored, even if they are valid XSLT 4.0 instructions”

   Both are titled `3.10 Forwards Compatible Processing' in XSLT 3.0 and
   `3.9 Forwards Compatible Processing' in XSLT 4.0. The judgments are the
   validator's top-level rule and island (VALIDATE-STYLESHEET) and
   COMPILE-UNKNOWN-XSL-ELEMENT's, asked of the same tables. An unknown
   instruction with NO xsl:fallback is not ignored (`a static error is
   reported in the same way as if forwards compatible behavior were not
   enabled'); neither is a top-level element in another namespace, which
   is a user-defined data element, not a forwards-compatible one.
   internal record of 2026-10-31, reading B (%USE-WHEN-ERROR-DISCHARGED-P)."
  (flet ((effective-version (e)
           (let ((v (some (lambda (x)
                            (and (eq (nav:node-type x) :element)
                                 (if (xsl-element-p x)
                                     (attr-value x nil "version")
                                     (attr-value x +xsl-namespace+ "version"))))
                          (nav:axis-ancestor-or-self e))))
             (and v (parse-version-decimal v)))))
    (loop for (a parent) on (nav:axis-ancestor-or-self element)
          for below = nil then previous
          for previous = a
          thereis (and (eq (nav:node-type a) :element)
                       (xsl-element-p a)
                       (version-forwards-compatible-p (effective-version a))
                       (let ((local (nav:local-name a)))
                         (or (and parent
                                  (eq (nav:node-type parent) :element)
                                  (or (xsl-element-p parent "stylesheet")
                                      (xsl-element-p parent "transform")
                                      (xsl-element-p parent "package"))
                                  (not (member local +xslt-declaration-elements+
                                               :test #'equal))
                                  (not (and (xsl-element-p parent "package")
                                            (xsl-element-p a "expose"))))
                             (and (not (xslt-defined-element-p local))
                                  (some (lambda (c)
                                          (and (eq (nav:node-type c) :element)
                                               (xsl-element-p c "fallback")))
                                        (nav:child-nodes a))
                                  (not (and below (xsl-element-p below "fallback"))))))))))

(defun %use-when-error-discharged-p (condition element)
  "Is CONDITION, a static error from ELEMENT's static expression (its
   use-when, or a static variable's select), still to be discharged
   rather than reported? Only when forwards compatible processing IGNORES
   ELEMENT (%FORWARDS-COMPATIBLE-IGNORED-P), and then whatever CONDITION
   is: an ignored element raises nothing (forwards-008, a 4.0 declaration
   whose use-when calls a 4.0 function).

   READING B — David, 2026-10-31, on internal record of 2026-10-31 QUESTIONS 1 (internal record of 2026-10-31).
   A RECOGNISED element in a forwards-compatible region whose use-when
   cannot be evaluated (an unknown function, an unbound prefix) is a static
   error. XSLT 3.0 `3.13.1 Conditional Element Inclusion' and XSLT 4.0
   `3.11.3 Conditional Element Inclusion':
   spec:xslt-30#conditional-inclusion (implements) “The XPath expression used as the value of the xsl:use-when attribute follows the rules for static expressions, including the rules for handling errors”
   spec:xslt-40#conditional-inclusion (implements) “The XPath expression used as the value of the xsl:use-when attribute follows the rules for static expressions, including the rules for handling errors”
   and XSLT 3.0 `9.7 Static Expressions' and XSLT 4.0 `9.7 Static
   Expressions':
   spec:xslt-30#static-expression (implements) “If a dynamic error occurs during evaluation of a static expression, it is treated as a static error in the analysis of the stylesheet, while retaining its original error code”
   spec:xslt-40#static-expression (implements) “If a dynamic error occurs during evaluation of a static expression, it is treated as a static error in the analysis of the stylesheet, while retaining its original error code”

   READING A, REJECTED. From 2026-10-04 to internal record of 2026-10-31 every element at an
   effective version above the processor's was discharged, recognised or
   not, on §5.2's exception — XSLT 3.0 `5.2 Expressions' and XSLT 4.0
   `5.2 Expressions':
   spec:xslt-30#expressions (cites) “Except where forwards compatible behavior is enabled (see 3.10 Forwards Compatible Processing), it is a static error if the value of such an attribute”
   spec:xslt-40#expressions (cites) “Static errors may be suppressed where forwards compatible behavior is enabled (see 3.9 Forwards Compatible Processing)”
   That exception is general and permissive (4.0: `may be suppressed'),
   and the use-when has its own, specific rule above: it is a static
   expression, with a static expression's error handling. Reading A also
   KEPT the element, so a use-when written to exclude it failed into
   inclusion with nothing said — the silent failure USE-WHEN-FALSE-P's
   docstring refuses. What §3.10 / §3.9 ignore is an ELEMENT, not an
   error; an element they do not ignore is analysed, its use-when
   included.

   A second case was RETIRED 2026-10-05: an unbound variable (XPST0008)
   in a module that includes or imports another, or is itself included
   or imported, was discharged because STATIC-PARAMETER-BINDINGS bound
   one module's statics only (use-when-0133/0133a). It walks stylesheet
   tree order now, and PROCESS-INCLUDE-IMPORT hands each module the
   bindings in scope at its reference."
  (declare (ignore condition))
  (and element (%forwards-compatible-ignored-p element)))

(defun use-when-false-p (expression bindings &optional element)
  "True when EXPRESSION is statically false.

   An expression that cannot be evaluated is NOT treated as false —
   deleting a subtree because a static expression failed would turn a
   diagnosable error into silently missing output.

   PROPAGATION WAS TRIED AND MEASURED, 2026-08-13. §3.13 makes a
   failing use-when a static error, and this discharge hides seven of
   them in the `use-when` set alone, behind three codes. Letting them
   propagate scored **-26 on the survey**: the `outermost` set went
   23 -> 0, every case in it failing on a use-when this engine cannot
   yet evaluate for its own reasons — an unprefixed type name it
   resolves wrongly, a variable it does not have in the static
   context.
   
   So the discharge is currently load-bearing for defects that are not
   use-when's. It stays until those are fixed, and this note is the
   record of what it costs: the seven, and the fact that nothing else
   will surface them while it stands."
  (handler-case
      (with-static-expression
        (let ((env (static-expression-environment bindings)))
          (flet ((run ()
                   (not (cl-xml-vocabularies/fn:effective-boolean-value
                         (cl-xml-vocabularies/eval:evaluate-xpath
                          expression :environment env :xslt-host t
                          ;; in its element's XPath language (decision of 2026-12-04)
                          :language-version (static-element-language-version element))))))
            (if element
                (with-static-namespaces (element) (run))
                (run)))))
    ;; A STATIC error is the expression's own fault, never a value this
    ;; engine failed to compute: §3.13 makes it the stylesheet's static
    ;; error (use-when-0124/0126/0131/0132, 0423/0428, static-019).
    (cl-xml-vocabularies/eval::xpath-static-error (c)
      (if (%use-when-error-discharged-p c element) nil (error c)))
    (cl-xml-vocabularies/parser:xpath-parse-error (c)
      (if (%use-when-error-discharged-p c element) nil (error c)))
    ;; …and a DYNAMIC error too: §9.7 (static-expression), \"If a
    ;; dynamic error occurs during evaluation of a static expression, it
    ;; is treated as a static error in the analysis of the stylesheet,
    ;; while retaining its original error code\" (use-when-0123/0419/0429
    ;; XPDY0002, 0128 FODC0002). Re-measured 2026-10-05 against the -26
    ;; of 2026-08-13 recorded above.
    (error (c)
      (if (%use-when-error-discharged-p c element) nil (error c)))))

(defun shadow-attribute-p (attr element)
  "T when ATTR, on ELEMENT, is a shadow attribute — an unqualified name
   beginning with `_` on an element in the XSLT namespace.

   XSLT 3.0 §3.9: `_x=\"{expr}\"` is evaluated STATICALLY and supplies
   the value of `x`. It is how an attribute that may not contain an AVT
   — inherit-namespaces, copy-namespaces, streamable — is nonetheless
   made to depend on a static parameter. XSLT 3.0 §3.13.2: \"It does not
   apply to attributes of literal result elements\" — `<out _one=\"1.0\"/>'
   is an attribute named _one, and replaced `one' until 2026-10-05
   (shadow-007)."
  (let ((ns (nav:namespace-uri attr))
        (name (nav:local-name attr)))
    (and (or (null ns) (equal ns ""))
         (> (length name) 1)
         (char= #\_ (char name 0))
         (xsl-element-p element))))

(defun discarded-xsl-note-p (node)
  "Is NODE an xsl:note element whose effective version is 4.0 or later —
   one the processor discards before it reads the stylesheet?
   spec:xslt-40#xsl-note-elements “The xsl:note element”: `An xsl:note element may appear anywhere
   in the stylesheet, except as the outermost element.' and `The XSLT
   processor discards xsl:note elements at an early stage of processing,
   without performing any validation'; the preprocessing list says `Any
   xsl:note elements are removed' beside use-when — so it is this pass's,
   pruned like a use-when=\"false()\" element (APPLY-STATIC-EXCLUSIONS).
   The effective version is the innermost [xsl:]version on NODE or an
   ancestor (ELEMENT-DECLARED-VERSION's reading); below 4.0 the element is
   not XSLT's and keeps the 3.0 answer, XTSE0010 (2026-10-12).

   The ancestors come from NAV:AXIS-ANCESTOR-OR-SELF, the navigator's own
   walk: a private parent-node loop here was a second root-shaped walk,
   which the M1 derivation-clone audit (tools/derivation-clones.lisp)
   exists to keep singular.

   Whether that version is 4.0 is XSLT-40-COMPILE-P's answer (2026-10-14:
   this compared `(>= v 4)' itself, a second door to a 4.0 behaviour)."
  (and (eq (nav:node-type node) :element)
       (xsl-element-p node "note")
       (xslt-40-compile-p
        (loop for n in (nav:axis-ancestor-or-self node)
              while (eq (nav:node-type n) :element)
              thereis (element-declared-version n)))))

(defun stylesheet-uses-static-features-p (root)
  "Cheap pre-check: any use-when, any shadow attribute, or any xsl:note the
   pass discards (DISCARDED-XSL-NOTE-P)?"
  (labels ((scan (n)
             (when (eq (nav:node-type n) :element)
               (when (or (use-when-attribute n) (discarded-xsl-note-p n))
                 (return-from scan t))
               (dolist (a (nav:attributes n))
                 (when (shadow-attribute-p a n) (return-from scan t)))
               (dolist (c (nav:child-nodes n))
                 (when (scan c) (return-from scan t))))
             nil))
    (scan root)))

(defun shadow-attribute-value (element a bindings)
  "The statically-evaluated value of shadow attribute A on ELEMENT, or
   NIL when it cannot be evaluated.

   The value is an attribute value template, so `_streamable=\"{$S}\"`
   and `_name=\"pre{$N}post\"` both work. A value that does not compile
   as an AVT answers NIL — the caller leaves the shadow attribute in
   place rather than inventing a value. An error while EVALUATING it is
   the stylesheet's static error (§9.7), raised with its own code.

   Factored out of the tree-rewriting loop on 2026-08-19 so the same
   evaluation serves as PB-FILTERED-BLIT's ATTRIBUTE-FN: the decision
   about a value is the same wherever the rewrite happens."
  (let* (;; parsed and evaluated in ELEMENT's XPath language (decision of 2026-12-04)
         (ck:*language-version* (static-element-language-version element))
         (avt (handler-case (compile-avt (nav:string-value a))
                (error () nil)))
         (value (when avt
                      (handler-case
                          (with-static-expression
                           (with-static-namespaces (element)
                           (let ((env (static-expression-environment bindings)))
                            (with-output-to-string (s)
                              (dolist (seg (cdr avt))
                                (write-string
                                 (cond
                                   ((stringp seg) seg)
                                   ;; compile-avt wraps each expression
                                   ;; as (:expr ir); handing the WRAPPER
                                   ;; to the evaluator raised `unknown
                                   ;; function: :EXPR`, which the
                                   ;; handler below turned into "leave
                                   ;; the shadow attribute alone". So
                                   ;; every shadow attribute with an
                                   ;; expression in it — which is all of
                                   ;; them — silently did nothing.
                                   ;;
                                   ;; XPATH-ITEM-TO-STRING-AVT rather
                                   ;; than to-xpath-string: an expression
                                   ;; may return a SEQUENCE, and the AVT
                                   ;; rule (§5.6.1) is string-join(v,' ').
                                   ;; to-xpath-string has a single-node
                                   ;; case but NO list case, so it fell
                                   ;; through to ~A and
                                   ;; `{doc('')/xsl:package/@version}`
                                   ;; became the printed Lisp object
                                   ;; "(#.(ATTRIBUTE … VALUE 3.0 …))".
                                   ;; The runtime AVT path already had
                                   ;; the correct function — this makes
                                   ;; it one derivation, not two.
                                   ((and (consp seg) (eq (car seg) :expr))
                                    (xpath-item-to-string-avt
                                     (cl-xml-vocabularies/eval:eval-xpath-ir
                                      (second seg) env)))
                                   (t (xpath-item-to-string-avt
                                       (cl-xml-vocabularies/eval:eval-xpath-ir
                                        seg env))))
                                 s))))))
                        ;; A STATIC error in the static expression — an
                        ;; XPST code, such as a call to a function §9.7's @static-function-call
                        ;; table does not have (current-output-uri-901:
                        ;; `_href="{current-output-uri()}"') — is a static
                        ;; error of the stylesheet (§9.7 @error-propagates) and propagates.
                        ;; So does a DYNAMIC error, since 2026-10-06: XSLT 3.0
                        ;; §9.7, "If a dynamic error occurs during evaluation
                        ;; of a static expression, it is treated as a static
                        ;; error in the analysis of the stylesheet, while
                        ;; retaining its original error code" — until then it
                        ;; answered NIL and the shadow attribute was ignored
                        ;; (XSLT30TS package-version-909:
                        ;; _package-version="{1 div 0}" ran, FOAR0001 expected).
                        (error (c) (error c))))))
    value))

(defun %static-pass-attribute (element name bindings)
  "ELEMENT's NAME attribute as the static pass reads it, before the blit
   rewrites shadow attributes: the shadow `_NAME', evaluated as a static
   AVT under BINDINGS (oldest first), when ELEMENT has one — XSLT 3.0
   §3.13.2: if an element has both `x' and `_x', the shadow is used —
   else NAME itself. Until 2026-10-06 the pass read NAME alone, so
   `_static=\"{…}\"' did not make a variable static (XSLT30TS shadow-002)
   and `_use-when' was ignored (shadow-005)."
  (let* ((shadow-name (cl-xml-vocabularies/eqname:name-symbol
                       (concatenate 'string "Q{}_" name)))
         (shadow (find-if (lambda (a) (and (shadow-attribute-p a element)
                                           (eq (nav:name a) shadow-name)))
                          (nav:attributes element))))
    (if shadow
        (shadow-attribute-value element shadow bindings)
        (attr-value element nil name))))

(defun %static-bindings-before (node top bindings)
  "The static BINDINGS a use-when on NODE may read. For a top-level
   static xsl:param / xsl:variable of TOP, only those declared BEFORE it
   — BINDINGS are in declaration order — so its own name is not in
   scope in its own use-when (XSLT30TS static-019: XPST0008), the same
   declaration-order scope %REFUSE-FORWARD-STATIC-REFERENCE applies to
   a select. Every other element sees them all."
  (let ((name (and (eq (nav:parent-node node) top)
                   (or (xsl-element-p node "param") (xsl-element-p node "variable"))
                   (member (attr-value node nil "static") '("yes" "true" "1") :test #'equal)
                   (attr-value node nil "name"))))
    (if name
        (subseq bindings 0 (or (position name bindings :key #'car :test #'equal)
                               (length bindings)))
        bindings)))

(defun apply-static-exclusions (root)
  "Return ROOT with every use-when=false element removed and every
   shadow attribute `_x` replaced by `x` — as a PIECE document, built by
   one filtered blit over the source.

   Returns :EXCLUDED when the root element itself is excluded — an
   xsl:include of such a module contributes nothing, which is different
   from failing to retrieve it.

   ▶ Until 2026-08-19 this pass re-parsed the stylesheet's octets INTO
   cxml-stp, took `stp:copy`, and rewrote the copy with `stp:detach` /
   `stp:remove-attribute` / `(setf stp:attribute-value)`. It had to:
   the scaffold is read-only by design and the mutation layer did not
   yet exist, so the file's own comment called the re-parse `exact by
   construction rather than by a tree translation that would have to
   be kept correct`. That was true and it was also the ONE thing that
   kept the whole XSLT compile path — and through it /xquery — on
   cxml-stp after every other reader had moved.

   PB-FILTERED-BLIT is what the mutation arc (scaffold-mutation-impl-
   2026-08) built for exactly this: a blit with a per-element KEEP-P
   and an ATTRIBUTE-FN. Its docstring names this pass as its consumer
   and it had ZERO callers until now. Elements the KEEP-P rejects are
   omitted with their whole run; kept runs are blitted from the source
   octets; shadow attributes are rewritten as they are copied. One
   walk, no STP, and the answer is a piece document — navigator
   backend #5 — that the rest of the compiler reads unchanged."
  (unless (stylesheet-uses-static-features-p root)
    (return-from apply-static-exclusions root))
  ;; The early return above is what keeps this cheap: measured over
  ;; XSLT30TS, only 418 of 8764 stylesheets (4.8%) use a static
  ;; feature at all, and the other 95% never reach this line.
  (let* ((top (if (eq (nav:node-type root) :document)
                  (nav:document-element root)
                  root))
         (bindings (static-parameter-bindings top)))
    ;; The root itself may be excluded — that is :EXCLUDED, not an
    ;; empty document.
    (let ((expr (use-when-expression top bindings)))
      (when (and expr (use-when-false-p expr bindings top))
        (return-from apply-static-exclusions :excluded)))
    (let ((builder (nav:make-piece-builder)))
      (nav:pb-filtered-blit
       builder top
       :keep-p (lambda (node)
                 ;; The root was checked above; every other element
                 ;; is kept unless its use-when is statically false.
                 ;; Text is always kept — this pass prunes ELEMENTS.
                 (or (not (eq (nav:node-type node) :element))
                     (eq node top)
                     (and (not (discarded-xsl-note-p node))
                          (let* ((in-scope (%static-bindings-before node top bindings))
                                 (expr (use-when-expression node in-scope)))
                            (not (and expr (use-when-false-p expr in-scope node)))))))
       :attribute-fn (lambda (element a)
                       (if (shadow-attribute-p a element)
                           ;; `_x=\"{avt}\"` becomes `x=\"value\"` when the
                           ;; AVT evaluates; an unevaluable shadow is
                           ;; kept as itself, per SHADOW-ATTRIBUTE-VALUE.
                           (let ((value (shadow-attribute-value element a bindings)))
                             (if value
                                 (list "" (subseq (nav:local-name a) 1) "" value)
                                 (list (attribute-prefix a) (nav:local-name a)
                                       (or (nav:namespace-uri a) "") (nav:string-value a))))
                           (list (attribute-prefix a) (nav:local-name a)
                                 (or (nav:namespace-uri a) "") (nav:string-value a)))))
      ;; The caller may have handed us a document or its element; give
      ;; back the same shape.
      (let ((doc (nav:piece-builder-root builder)))
        (if (eq (nav:node-type root) :document)
            doc
            (nav:document-element doc))))))

(defun attribute-prefix (a)
  "A's prefix as written, or \"\" — from QUALIFIED-NAME, the navigator's
   spelling of it."
  (let* ((qn (nav:qualified-name a))
         (colon (and qn (position #\: qn))))
    (if colon (subseq qn 0 colon) "")))

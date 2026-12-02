;;;; tools/dynamism-census.lisp — every place the engine core reaches
;;;; for a name at run time: the DYNAMIC doors, each classified.
;;;;
;;;; WHY THIS EXISTS
;;;;
;;;; A compiler can only emit what it can resolve at compile time. Every
;;;; `intern`, `find-symbol`, `symbol-function`, `fdefinition`, `eval`,
;;;; `compile` or `read-from-string` in the evaluator is a place where
;;;; the interpreter decides something by NAME while it runs — a door
;;;; the compiled tier must either resolve statically, import from the
;;;; host, or refuse. backlog_compiler_lessons_to_cl item 4 named the
;;;; list ("the classifier's refusals are a map of where CL is too
;;;; dynamic") and observed it is also the observability and
;;;; concurrency audit list. Measured 2026-09-17: 57 such sites in
;;;; src/eval + src/xslt + src/fn (the engine core; the other ~200 in
;;;; src/ are transforms, xsd and code-dom, which build CLOS vocabularies
;;;; by design). This tool is the classification, kept current by the
;;;; gate — the same shape as tools/specials-census.lisp, which it
;;;; borrows its reader from.
;;;;
;;;; WHAT IT PRODUCES. docs/dynamism-census.md: one row per (top-level
;;;; form, door operator) in the three directories, with the innermost
;;;; call rendered, and a CLASS from `*classes*` — one judgment per
;;;; form, made by reading it, held as data and CLOSED by CHECK (a form
;;;; with a door and no class, or a class naming a form that no longer
;;;; has one, is red). The classes are the compiler's view:
;;;;
;;;;   :enum-from-string   a spec-enumerated attribute or parameter
;;;;                       value ("ascending", "xs:integer", "yes")
;;;;                       interned to a keyword — a CLOSED value
;;;;                       space; static when the string is a literal,
;;;;                       a run-time match when it is an AVT. The
;;;;                       compiled tier matches, never interns.
;;;;   :name-to-function   a function NAME resolved to a symbol in a
;;;;                       namespace package and called — the
;;;;                       function-call door itself (`(:call …)` is
;;;;                       still the manifest's open head). Static in
;;;;                       the compiled tier for every literal call;
;;;;                       the dynamic remainder is fn:function-lookup
;;;;                       and xsl:evaluate, which it refuses or serves
;;;;                       from the interpreter.
;;;;   :name-to-symbol     an XML name (element, type, QName part)
;;;;                       resolved to its symbol in a namespace
;;;;                       package — the engine's names-are-symbols
;;;;                       identity (feedback_namespace_identity_by_
;;;;                       symbol). A table lookup in the compiled tier.
;;;;   :layer-hook         `find-symbol` of a definition in a package
;;;;                       that loads LATER (eval → xslt, fn → xslt):
;;;;                       a load-order artefact, not a semantic door.
;;;;                       Static linkage in any compiled tier; in CL a
;;;;                       candidate for the declared-hook pattern
;;;;                       (*xsl-original-resolver*).
;;;;   :accessor-by-name   `(fdefinition (list 'setf accessor))` — a
;;;;                       struct slot chosen by name from a declared
;;;;                       table; a closed dispatch in the compiled tier.
;;;;   :host-interop       an OPTIONAL host facility looked up so its
;;;;                       absence degrades (SB-UNICODE:DECIMAL-VALUE);
;;;;                       a kernel import with a fallback.
;;;;   :reader-as-parser   READ-FROM-STRING standing in for a parser
;;;;                       (a JSON float's text) — bounded input and
;;;;                       *READ-EVAL* NIL make it safe; the compiled
;;;;                       tier's kernel parses numbers itself.
;;;;   :macro-time         `intern` inside a macro or a load-time
;;;;                       constructor — runs at compile/load time,
;;;;                       never at evaluation.
;;;;
;;;; The rows that matter for the compiler are :name-to-function (the
;;;; door to close with `(:call …)`) and the run-time half of
;;;; :enum-from-string (which AVTs reach). The rest vanish under static
;;;; linkage.
;;;;
;;;; WHAT IS A DOOR. A MENTION of one of `+door-operators+` anywhere in a
;;;; top-level form, found by walking the read form and comparing
;;;; symbols EQ — so `'intern` in a comment or a string is not one, and
;;;; a door inside a macrolet is. It does not distinguish a call from a
;;;; `#'` reference; both are the operator reaching the code.
;;;;
;;;; Usage (cold image):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/impl")' \
;;;;        --eval '(load "tools/dynamism-census.lisp")' \
;;;;        --eval '(dynamism-census:emit)'
;;;; The gate calls `check`: regenerate-and-compare, nothing written,
;;;; then the classes' closure.

(defpackage #:dynamism-census
  (:use #:cl)
  (:export #:emit #:render-to-string #:check #:census #:classes-closure
           #:*directories* #:+door-operators+ #:*classes*))

(in-package #:dynamism-census)

(defparameter *directories* '("src/eval/" "src/xslt/" "src/fn/")
  "The engine core: the evaluator, the XSLT engine, the function
   library. transforms/, xsd/ and code-dom/ are out of scope on
   purpose — they generate CLOS vocabularies and intern by design.")

(defparameter +door-operators+
  '(eval compile intern find-symbol symbol-function fdefinition read-from-string)
  "The operators that reach for a name at run time. `funcall` and
   `apply` are not here: they are how a resolved function is called,
   not how it is found.")

(defparameter *output* "docs/dynamism-census.md")

;;; ===================================================================
;;; The classes — one judgment per (file . form)
;;; ===================================================================

(defparameter *classes*
  '(;; --- :name-to-function — the function-call door ------------------
    ("environment" "env-resolve-function"        :name-to-function "The call door: a function name resolved in its namespace package.")
    ("streamed" "%stream-cardinality-consumer"   :name-to-function "fn:exactly-one / one-or-more / zero-or-one over a walked operand: FINISH raises through the fn: function itself, the one owner of FORG0003-5, named by the call's local name (intel-fs F2).")
    ("streamed" "%stream-trace-consumer"         :name-to-function "fn:trace over a walked operand: FINISH traces through fn:trace itself, named in its namespace package (intel-fs F2).")
    ("eval" "build-fn-signature-index"           :name-to-function "The 4.0 half of the signature index: each 4.0 row's (prefix, local) resolved to the symbol it would name, so only the rows this engine has BOUND are indexed. Rows come from a derived table, never from a caller.")
    ("environment" "fn-40-only-symbols"          :name-to-function "The same door's VERSION half: each 4.0-only row's (prefix, local) resolved to the symbol it would name, so the gate compares symbols rather than spellings. Memoised; the rows come from a derived table, never from a caller.")
    ("eval" "generate-call-ir-p"                 :name-to-function "Is this (:call …) fn:generate? Its local name looked up as the fn: symbol, a cheap filter before ENV-RESOLVE-FUNCTION decides, for EVAL-FILTER's and fn:head's bounded prefix (internal record plan-0080 S3). Static in a compiled tier: the call's name is a literal.")
    ("eval" "try-generate-shortcut"              :name-to-function "fn:head or fn:subsequence over an fn:generate call: the consumer's local name looked up as its fn: symbol, as TRY-FOR-EXPRESSION-SHORTCUT names its consumers by text (internal record plan-0080 S3).")
    ("eval" "eval-builtin-call"                  :name-to-function "symbol-function of the resolved name, then apply (EVAL-FUNCTION-CALL's built-in arm, moved out 2026-09-28).")
    ("eval" "static-function-resolvable-p"       :name-to-function "The call door asked without calling: the arity oracle's symbol-function of the resolved name, as EVAL-BUILTIN-CALL asks it — the static analysis of a function body nothing calls (2026-10-09, U1).")
    ("eval" "call-site-resolution"               :name-to-function "The call door, memoised per call site: ENV-RESOLVE-FUNCTION's answer (and the arity oracle's symbol-function) reused while the namespace tables and language version are the same objects.")
    ("eval" "eval-named-fn-ref"                  :name-to-function "A named function reference (`f#2`) resolved to its symbol; also reaches into the XSLT layer for stylesheet functions.")
    ("sequences" "%coercible-function-arity"     :name-to-function "A symbol standing for a function item, read through symbol-function.")
    ("sequences" "coerce-to-xpath-function"      :name-to-function "As above, at the coercion door.")
    ("eval" "%xslt-user-functions-reader"        :name-to-function "A stylesheet function by name, through the XSLT layer's table (a layer hook in service of the call door); the reader found once, not per call (resolve-xsl-function's lookup until internal record plan-0676 R3).")
    ("compiler" "xsl-element-in-force-p"         :name-to-symbol "An xsl: element's local name to its symbol in the vocabulary package, whose element-tables mask answers which XSLT versions define it (internal record plan-0676 R9); a name without a symbol searches the version's table.")
    ("eval" "apply-xsl-function"                 :name-to-function "The stylesheet-function applier, looked up in the XSLT layer.")
    ("eval" "%static-partial-target-signature"   :name-to-function "A static partial application's stylesheet-function target: its parameter and return types read through the XSLT layer's accessors, looked up by name as EVAL-NAMED-FN-REF reads them (internal record plan-0088 S7).")
    ("eval" "xslt"                               :name-to-function "XSLT's declared-function registration: its parameter lister, looked up in the XSLT layer (the keyword-argument names of a stylesheet function; P1, 2026-10-13).")
    ;; --- :name-to-symbol — names are symbols ---------------------------
    ("vocabulary" "xsl-element-symbol"           :name-to-symbol "An xsl: element's local name to its symbol in the XSL vocabulary package.")
    ("exslt-common" "compile-exsl-document"      :name-to-symbol "exsl:document's validation value (strict, lax, preserve, strip) interned as the keyword xsl:result-document's IR carries, as result-document's own compiler does (internal record plan-0643, decision 1084).")
    ("exslt-common" "register-exslt-common"      :name-to-symbol "exsl:node-set's local name interned in the EXSLT common namespace's registered home and given its function (internal record plan-0632, decision 1064).")
    ("compiler" "compile-accumulator-header"     :name-to-symbol "The `value` QName interned in the no-namespace package, as every resolved name is spelled (moved from COMPILE-ACCUMULATOR with the rules, slice 3, 2026-10-04).")
    ("compiler" "%judge-prefixed-variable-references" :name-to-symbol "A prefixed variable reference's (namespace URI, local name) looked up as the symbol a global of that name IS — the namespace's registered home (CL-XML-XMLNS:FIND-NAMESPACE-PACKAGE since internal record plan-0095, never a package of that name) and find-symbol, never intern: no package or no symbol means no such global (slice 4, 2026-10-04).")
    ("eval" "schema-type-instance-of-p"          :name-to-symbol "A schema type's QName to its key in the type registry.")
    ;; --- :enum-from-string — closed value spaces ----------------------
    ("eval" "apply-xs-constructor"               :enum-from-string "A constructor's type name to the atomic-type keyword.")
    ("eval" "convert-fn-item"                    :enum-from-string "A SequenceType's atomic name to its keyword.")
    ("context" "xsl-system-property-value"       :layer-hook "*xslt-processor-version*, owned by the evaluator layer (internal record plan-0003 S10, S12).")
    ("eval" "%relabel-to-schema-type"            :enum-from-string "A schema type's built-in ancestor's local name to its keyword, for XPath 4.0 relabeling (internal record plan-0003 S8).")
    ("eval" "atomic-item-type-subtype-p"         :enum-from-string "Two atomic names to keywords for the subtype test — the fallback when a name does not resolve in the static context (moved out of ITEM-TYPE-SUBTYPE-P with the derives-from judgment, W4, 2026-10-10).")
    ("eval" "%resolve-atomic-type-keyword-1"     :enum-from-string "An atomic type's local name to its keyword.")
    ("eval" "xpath-error-code"                   :enum-from-string "An error code string to its keyword (the raise-set's spelling).")
    ("static-type" "static-check-builtin-arguments" :enum-from-string "The code the signature judgment names, XPTY0004 or FOTY0013 or the like, to its keyword, so the static raise answers xpath-error-code as the run-time door does.")
    ("builder" "%read-json-output-attributes"    :enum-from-string "json-node-output-method's value to a keyword.")
    ("compiler" "validation-keyword"             :enum-from-string "validation= (strict|lax|preserve|strip), spec-enumerated, at compile time — the validation door's reader for xsl:result-document and xsl:source-document (moved out of COMPILE-XSL-INSTRUCTION 2026-10-01).")
    ("compiler" "compile-xsl-number"             :enum-from-string "level= (single|multiple|any) at compile time.")
    ("compiler" "compile-xsl-sorts"              :enum-from-string "order=, data-type=, case-order= when not AVTs, at compile time.")
    ("instructions" "%resolve-one-sort-attributes" :enum-from-string "The same three sort attributes when they ARE AVTs — the run-time half.")
    ("instructions" "as-item-type-plan"          :enum-from-string "An as= item type's atomic name to its keyword.")
    ("result-delivery" "output-encoding-keyword" :enum-from-string "An encoding name to its keyword.")
    ("builder" "%encoding-supported-p" :enum-from-string "An encoding name to its keyword, asked of babel and of SBCL's external formats (SESU0007).")
    ("json" "%serialization-params"              :enum-from-string "Serialization parameter values to keywords.")
    ("uri-schemes" "babel-encoding-for-name" :enum-from-string "An encoding name to its babel keyword (moved from fn:unparsed-text, 2026-09-27; split out of %unparsed-text-babel-encoding for EXPath Binary and File, intel-ex 2026-10-23).")
    ;; --- :layer-hook — load-order artefacts ---------------------------
    ("builder" "make-stp-builder-or-refuse"      :layer-hook "The optional STP sink, present only when xslt-stp is loaded.")
    ("context" "fn:|key|"                        :layer-hook "fn:key reaches the XSLT layer's key declarations.")
    ("context" "stringify-key-value"             :layer-hook "ATOMIZE from the eval layer.")
    ;; fn40-hash's %SAFETY (B3) had a by-name door here; since the step S
;; integration (2026-10-19) it calls NAV:CURRENT-SAFETY, the one reader,
;; in src/dom/ — outside *DIRECTORIES*, so no row.
    ("context" "call-with-key-collation"         :layer-hook "A key's collation from the XSLT layer.")
    ("context" "%key-hash-keys"                  :layer-hook "Reads an xsl:key's composite flag from the XSLT layer, for the index and the lookup alike.")
    ("context" "build-key-index"                 :layer-hook "Seven lookups into the XSLT and eval layers to build one key index — the densest hook site; a declared-hook refactor candidate.")
    ("context" "%index-key-values"               :layer-hook "An xsl:key's composite and backwards flags from the XSLT layer and ATOMIZE from the eval layer, for one key value's index entry and its representative (X47b, out of build-key-index).")
    ("context" "fn:|map-for-key|"                :layer-hook "The XSLT layer's key declarations, a key's composite flag and its collation (X47b, spec:xslt-40#func-map-for-key “fn:map-for-key”).")
    ("context" "fn:|apply-templates|"            :layer-hook "The XSLT layer's template dispatch, run in the current transform context (X51a, spec:xslt-40#func-apply-templates “fn:apply-templates”).")
    ("context" "stylesheet-source-document"      :layer-hook "The stylesheet's source document accessor.")
    ("context" "dynamic-evaluation-available-p"  :layer-hook "*dynamic-evaluation-enabled*, owned by the XSLT layer.")
    ("context" "fn:|function-available|"         :layer-hook "The XSLT layer's named-function lookup.")
    ("context" "%outside-xslt10-set-p"           :layer-hook "EVAL::*XPATH-1.0-COMPAT* read by name, the eval layer loading after this one (internal record plan-0632, the browser profile's function-available 1.0 set).")
    ("context" "fn:|type-available|"             :layer-hook "FIND-IN-SCOPE-SCHEMA-TYPE from the eval layer, for a type an xsl:import-schema put in scope (2026-10-05).")
    ("context" "%excluded-from-static-context-p" :layer-hook "+XSLT-ONLY-FUNCTIONS+, the eval layer's appendix-G.2 table (moved from the XSLT layer 2026-10-07), for §9.7's static-context function set (2026-10-05).")
    ("runtime" "%uninstalled-hook-error"         :layer-hook "Whether the evaluator is loaded, for the error message.")
    ("runtime" "record-field-arguments"          :layer-hook "CONVERT-RECORD-FIELD-ARGUMENTS from the eval layer: a built-in record's field item converts its arguments to the field's declared types (internal record plan-0112); absent, they pass unconverted.")
    ("number" "%number-of-string"                :layer-hook "fn:number's cast reads through the xs:double lexer (READ-TYPED), which /reader defines after /fn loads; falls back to XN:PARSE-XNUM when /reader is absent.")
    ("regex" "%refuse-regex-step-limit"          :layer-hook "heddle's REGEX-BACKTRACK-LIMIT-EXCEEDED by name, present only in a heddle with the backtracking step limit (5a3ee35 on); absent, the handler (XPDY0130 since RY2, FOER0000 before) declines every condition (2026-10-09).")
    ("regex" "regex-reads-octets-p"              :layer-hook "heddle's XPATH-REGEX-READS-OCTETS-P by name, present only in a heddle that reads octets in place (3965e95 on); absent, no regex is known to read octets and every match is the string's (2026-10-10).")
    ("regex" "regex-dialect-tiers"               :layer-hook "heddle's +REGEX-DIALECT-ORDER+ by name, unexported; absent or renamed, REGEX-DIALECT leaves heddle's own default tier in force rather than ask for one heddle does not name (RX1, 2026-10-13).")
    ("regex" "heddle-accepts-key-p"              :layer-hook "a heddle function and its keyword argument by name and lambda list — COMPILE-XPATH-REGEX's :COMMENTS, REGEX-GROUP-NAMES — present only in heddle's regex40 branch; absent, the flag c reads a pattern with no comment and refuses one with (FOER0000), and no group has a name (RX2, 2026-10-13).")
    ("regex" "regex-group-names"                 :layer-hook "heddle's REGEX-GROUP-NAMES by name (regex40); absent, NIL — exact there, where `(?<' is FORX0002 (RX2, 2026-10-13).")
    ("regex" "regex-lookahead-groups"            :layer-hook "heddle's PARSE-REGEX, %AST-SOME-NODE-P and the RX-LOOKAROUND / RX-GROUP accessors by name, unexported (regex40): which groups lie in a lookahead, a question heddle's public surface does not answer yet; absent, NIL — exact there, where `(?=' is FORX0002 (RY2, 2026-10-13).")
    ;; --- :accessor-by-name -------------------------------------------
    ("builder" "override-output-spec"            :accessor-by-name "A serialization parameter's setf accessor from the declared attribute table.")
    ;; --- :host-interop -----------------------------------------------
    ;; (format-number's +ND-DECIMAL-VALUE-FN+ retired 2026-09-20: the digit
    ;; family is the decimal format's own, so no Unicode Nd lookup is left.)
    ;; --- :reader-as-parser -------------------------------------------
    ;; (none: json-read-number's READ-FROM-STRING retired 2026-10-08 — a
    ;; JSON number is read by the xs:double cast's owner, XN:PARSE-XNUM-DOUBLE)
    ;; --- :macro-time -------------------------------------------------
    ("environment" "(macrolet)"                  :macro-time "Accessor names built once at load for the environment/static-context readers.")
    ("runtime" "with-xpath-context"              :macro-time "Slot setter names built at macroexpansion."))
  "One judgment per (FILE-BASENAME FORM-LABEL CLASS REASON). FORM-LABEL
   is the top-level form's name as FORM-LABEL prints it (lowercase; the
   `fn:|name|` spelling for function-library definitions; `(TYPE)` for
   a nameless form such as a top-level macrolet). CHECK holds this
   closed against the census both ways. A door word in a docstring or
   comment is NOT a mention (strings are not walked), which is why
   `%eqname-spelling-p`, whose prose says `intern`, has no row.")

(defparameter +class-order+
  '(:name-to-function :enum-from-string :name-to-symbol :layer-hook
    :accessor-by-name :host-interop :reader-as-parser :macro-time))

;;; ===================================================================
;;; Reading (the specials census's reader, verbatim in shape)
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
  (sort (loop for dir in *directories*
              nconc (mapcar #'project-relative
                            (directory (repo-file (concatenate 'string dir "*.lisp")))))
        #'string<))

(defun read-forms (rel)
  "The top-level forms of REL, each read in the package its file's
   `in-package` names, cold from disk. Forms the reader cannot read
   are skipped, as tools/specials-census.lisp skips them."
  (let ((*package* (find-package "CL-USER"))
        (*read-eval* nil)
        (out '()))
    (with-open-file (s (repo-file rel) :external-format :utf-8)
      (loop for form = (handler-case (read s nil :eof) (error () :skip))
            until (eq form :eof)
            do (when (and (consp form) (eq (car form) 'in-package))
                 (let ((p (find-package (string (second form)))))
                   (when p (setf *package* p))))
               (unless (eq form :skip) (push form out))))
    (nreverse out)))

(defun form-label (form)
  "The top-level form's name, lowercase: a function-library definition
   whose name lives in a namespace package keeps the `fn:|name|`
   spelling (the source's own), any other symbol its bare name, and a
   nameless form `(TYPE)`."
  (let ((name (and (consp form) (consp (cdr form)) (second form))))
    (cond
      ((and name (symbolp name))
       (let ((pkg (symbol-package name)))
         (if (and pkg (string= (package-name pkg) "com.afluentlife.fn"))
             (format nil "fn:|~a|" (symbol-name name))
             (string-downcase (symbol-name name)))))
      (t (format nil "(~(~a~))" (if (consp form) (car form) "?"))))))

(defun door-sites (form)
  "The door operators FORM mentions, each with the innermost form that
   mentions it, rendered short. Returns a list of (OPERATOR . TEXT).

   Descends into SBCL's backquote representation: a `,expr` inside a
   backquoted template reads as an SB-IMPL::COMMA struct, not a cons,
   so a walker over conses alone cannot see a door in a macro body —
   the first run of this census missed both macro-time interns for
   exactly that reason (the code-query lesson: one concept, several
   node shapes)."
  (let ((found '()))
    (labels ((render (x)
               (let ((*print-length* 6) (*print-level* 3) (*print-case* :downcase)
                     (*package* (find-package "CL-XML-VOCABULARIES/EVAL")))
                 (let ((s (prin1-to-string x)))
                   (if (> (length s) 110) (concatenate 'string (subseq s 0 109) "…") s))))
             (comma-p (y) (typep y 'sb-impl::comma))
             (walk (x)
               (loop while (consp x)
                     do (let ((y (car x)))
                          (cond ((and (symbolp y) (member y +door-operators+))
                                 (pushnew (cons y (render x)) found :test #'equal))
                                ((consp y) (walk y))
                                ((comma-p y) (walk (list (sb-impl::comma-expr y))))))
                        (setf x (cdr x)))
               (when (comma-p x) (walk (list (sb-impl::comma-expr x))))))
      (walk (list form)))
    (nreverse found)))

(defun census ()
  "A list of plists (:file :label :doors :class :reason), one per
   top-level form that mentions a door operator, sorted by file then
   label."
  (let ((rows '()))
    (dolist (rel (source-files))
      (dolist (form (read-forms rel))
        (let ((doors (door-sites form)))
          (when doors
            (let* ((base (pathname-name rel))
                   (label (form-label form))
                   (entry (find-if (lambda (c) (and (string= (first c) base) (string= (second c) label)))
                                   *classes*)))
              (push (list :file base :label label :doors doors
                          :class (third entry) :reason (fourth entry))
                    rows))))))
    (sort rows (lambda (a b)
                 (if (string= (getf a :file) (getf b :file))
                     (string< (getf a :label) (getf b :label))
                     (string< (getf a :file) (getf b :file)))))))

(defun classes-closure (&optional (rows (census)))
  "(values UNCLASSIFIED ORPHANED): rows without a class, and *CLASSES*
   entries matching no row."
  (let ((unclassified (loop for r in rows unless (getf r :class) collect (list (getf r :file) (getf r :label))))
        (orphaned (loop for c in *classes*
                        unless (find-if (lambda (r) (and (string= (getf r :file) (first c))
                                                         (string= (getf r :label) (second c))))
                                        rows)
                          collect (list (first c) (second c)))))
    (values unclassified orphaned)))

;;; ===================================================================
;;; Rendering
;;; ===================================================================

(defun md-escape (s)
  (with-output-to-string (o)
    (loop for c across s do (when (char= c #\|) (write-char #\\ o)) (write-char c o))))

(defun render (stream)
  (let ((rows (census)))
    (format stream "# Dynamism census — src/eval, src/xslt, src/fn~%~%")
    (format stream "GENERATED FILE — do not hand-edit. Regenerate with, from the project root:~%~%")
    (format stream "    sbcl --non-interactive --load ~~/quicklisp/setup.lisp \\~%")
    (format stream "         --eval '(asdf:load-system \"cl-xml-vocabularies/impl\")' \\~%")
    (format stream "         --eval '(load \"tools/dynamism-census.lisp\")' \\~%")
    (format stream "         --eval '(dynamism-census:emit)'~%~%")
    (format stream "Every top-level form in ~{`~a`~^, ~} that mentions one of ~{`~(~a~)`~^, ~}, with the innermost mentioning form and a CLASS — the compiler's judgment, declared in `tools/dynamism-census.lisp` (`*classes*`) and held closed by the gate's `dynamism-census` suite. See that file's header for what the classes mean.~%~%"
            *directories* +door-operators+)
    (format stream "## Summary~%~%| class | forms | door mentions |~%|---|---|---|~%")
    (dolist (c +class-order+)
      (let ((rs (remove c rows :key (lambda (r) (getf r :class)) :test-not #'eq)))
        (when rs
          (format stream "| ~(~a~) | ~d | ~d |~%" c (length rs) (reduce #'+ rs :key (lambda (r) (length (getf r :doors))))))))
    (let ((un (remove nil rows :key (lambda (r) (getf r :class)) :test-not #'eq)))
      (format stream "| **unclassified** | **~d** | ~d |~%" (length un) (reduce #'+ un :key (lambda (r) (length (getf r :doors))))))
    (format stream "| **total** | **~d** | **~d** |~%~%" (length rows) (reduce #'+ rows :key (lambda (r) (length (getf r :doors)))))
    (format stream "The `name-to-function` rows are the function-call door a compiled tier closes with a `(:call …)` head; the run-time half of `enum-from-string` is what AVTs reach; `layer-hook` rows are load-order artefacts that static linkage removes.~%~%")
    (dolist (c (append +class-order+ '(nil)))
      (let ((class-rows (remove c rows :key (lambda (r) (getf r :class)) :test-not #'eq)))
        (when class-rows
          (format stream "## ~:[unclassified~;~:*~(~a~)~] (~d)~%~%" c (length class-rows))
          (format stream "| file | form | doors | reason |~%|---|---|---|---|~%")
          (dolist (r class-rows)
            (format stream "| ~a | `~a` | ~{`~a`~^<br>~} | ~a |~%"
                    (getf r :file) (md-escape (getf r :label))
                    (mapcar (lambda (d) (md-escape (cdr d))) (getf r :doors))
                    (if (getf r :reason) (md-escape (getf r :reason)) "**no class**")))
          (terpri stream))))))

(defun render-to-string ()
  (with-output-to-string (s) (render s)))

(defun emit (&optional (rel *output*))
  (let ((path (repo-file rel)))
    (with-open-file (s path :direction :output :if-exists :supersede :external-format :utf-8)
      (render s))
    path))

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
  "(values PASS REPORT): the classes closed both ways, and the tracked
   document equal to a fresh rendering. Nothing is written."
  (let ((path (repo-file *output*))
        (rows (census)))
    (multiple-value-bind (unclassified orphaned) (classes-closure rows)
      (cond
        ((or unclassified orphaned)
         (values nil (format nil "dynamism-census: the classes are not closed.~@
                              forms with a door and NO class (add a (FILE FORM CLASS REASON) entry to *classes* in tools/dynamism-census.lisp): ~:[none~;~:*~{~{~a ~a~}~^; ~}~]~@
                              *classes* entries matching NO form (renamed, moved, or the door removed — retire the entry): ~:[none~;~:*~{~{~a ~a~}~^; ~}~]"
                         unclassified orphaned)))
        ((not (probe-file path))
         (values nil (format nil "dynamism-census: ~a is missing; regenerate with (dynamism-census:emit)" *output*)))
        (t
         (let ((tracked (file-string path)) (fresh (render-to-string)))
           (if (string= tracked fresh)
               (values t (format nil "dynamism-census: ~a is current (~d forms, ~d door mentions, ~d name-to-function), classes closed"
                                 *output* (length rows)
                                 (reduce #'+ rows :key (lambda (r) (length (getf r :doors))))
                                 (count :name-to-function rows :key (lambda (r) (getf r :class)))))
               (values nil (format nil "dynamism-census: ~a is STALE — the source moved and the census did not. ~a. Regenerate with (dynamism-census:emit)."
                                   *output* (first-difference tracked fresh))))))))))

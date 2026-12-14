;;;; tools/code-document.lisp — a TYPED projection of one source file,
;;;; as an XML document, queried by named XPath — the code-side twin of
;;;; tools/spec-queries.lisp.
;;;;
;;;; WHY. David, 2026-09-04: "is code itself regular enough to be typed
;;;; even to the point of having an API that could be specified, and be
;;;; useful (is this a GraphQL kind shape?) — guard structure, error types
;;;; returned, branching type"; "Macros expand to what we want and should
;;;; have their own documentation shape. Chances are typing functions
;;;; might expose where a macro might be apt." This is the cheapest first
;;;; step: ONE file at a time, projected from the instruments that
;;;; already exist, into a document a reader queries with a selector
;;;; instead of reading source — the same move as the spec side, where
;;;; the markup is the value and stripping it is the smell.
;;;;
;;;; THE SHAPE (one <function> per definition, one <macro> per defmacro):
;;;;
;;;;   <code-document file= package= functions= macros=>
;;;;     <function name= line= cc= kind= params=>
;;;;       <guard form="unless|when|binding" raises="XTSE0010" test="…"/>
;;;;            the LEADING refusals — the door: what the function refuses
;;;;            before it does anything (code-dom; the region descends
;;;;            through let/let*/mvb bindings and bodies, and through a
;;;;            call of a macro the file defines as its template states —
;;;;            internal record of 2026-12-08 — and stops at the first form that is not a
;;;;            refusal)
;;;;       <raises code="XTSE0265" line=/>   every W3C code in its source
;;;;       <discharges on="ERROR"/>          handler-case clause types
;;;;       <dispatch kind="cond" count=/>   its branching, per kind
;;;;       <calls name= where="file|other"/> static, from the DOM
;;;;       <called-by name=/>                from the call graph (cg), when built
;;;;       <cites href= role= title=/>      spec-cohesion's edges: §-citations
;;;;                                         and the XLink-shaped ones
;;;;       <doc>…</doc>                       the docstring, verbatim
;;;;     <macro name= line= cc= params= sites-in-file=>
;;;;            sites-in-file: its calls anywhere in the file outside its
;;;;            own definition (internal record of 2026-12-08; the top-level ones alone before)
;;;;       <expands-to head=/>*             the heads its template builds
;;;;
;;;; INSTRUMENTS, each looked up by name at call time so the file loads
;;;; cold: code-dom (file-to-dom, code-query, serialize-form), crap
;;;; (file-defs — cc and line per definition), spec-cohesion (build-index
;;;; — the citations), cg (callers — cross-file), and the engine's own
;;;; parser + XPath to query the result.
;;;;
;;;; THE PARITY GUARD (CHECK): the document's function count equals
;;;; crap's; every function's cc equals crap's; the set of codes the
;;;; document says a function raises equals the codes a line scan of the
;;;; same span finds; a sampled function's called-by equals cg:callers;
;;;; every registered query has a docstring, cells and a known-bad.
;;;;
;;;; Usage, from lisp-eval (engine loaded):
;;;;   (load "tools/code-document.lisp")
;;;;   (code-document:registry)
;;;;   (code-document:query :raises "src/xslt/compiler.lisp" :name "PROCESS-INCLUDE-IMPORT")
;;;;   (code-document:query :guard-signatures "src/xslt/compiler.lisp")   ; where a macro may be apt
;;;;   (code-document:check :verbose t)

(defpackage #:code-document
  (:use #:cl)
  (:export #:emit #:document #:query #:registry #:check
           #:define-code-query #:*checked-files*))

(in-package #:code-document)

(defparameter *checked-files*
  '("src/xslt/compiler.lisp" "src/eval/spec-rules.lisp"
    ;; WIDENED 2026-09-17 (backlog_compiler_lessons_to_cl item 4,
    ;; narrative dynamism-census-2026-09): the files an emitter reads
    ;; — the evaluator, the XSLT executor and its neighbours, the
    ;; function library's context door — so the :raises projection
    ;; (the raise-set per construct) is guarded where the emitter's
    ;; error ABI will read it. Each measured cold at 0.4–1.6 s once
    ;; the instruments are loaded (eval.lisp's 15 s is the load).
    "src/eval/eval.lisp" "src/eval/environment.lisp"
    "src/xslt/instructions.lisp" "src/xslt/patterns.lisp"
    "src/xslt/templates.lisp" "src/xslt/builder.lisp"
    "src/xslt/streamability.lisp" "src/xslt/ir.lisp"
    "src/xslt/xslt.lisp" "src/fn/context.lisp")
  "The files CHECK projects and verifies, ENUMERATED so a change here
   is a deliberate edit and the suite moves by a known amount. Two
   since 2026-09-04 (the compiler, 167 functions; the spec-rule
   registry, one macro, 67 sites at internal record of 2026-12-08); ten more since 2026-09-17.

   NOT here, and why: src/xslt/streamed.lisp and
   src/xslt/accumulators.lisp each fail the `raises ≡ line scan'
   parity on ONE code, XTSE3430 — the line scan counts a mention of
   the code in prose (a docstring or comment) that the projection,
   reading structure, correctly does not book as a raise. That is a
   finding about the SCAN side of the parity, not the projection;
   the two files join when the scan learns to skip strings and
   comments. Named here so the omission is a claim, not a silence.
   Measured 2026-10-05: in both the mention is in the `;;;;' FILE-HEADER
   comment above the first form (streamed.lisp:3, accumulators.lisp:26),
   which no element's span covers — not a docstring, so docstring
   <mentions> (SPAN-CODES) do not admit them.")

(defun sym (name package)
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defun project-root ()
  (asdf:system-source-directory :cl-xml-vocabularies))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun owning-system (rel-file)
  "The name of the ASDF system whose component tree holds REL-FILE as a
   source file, or NIL when no system registered in this image does — read
   off the .asd's own components, so a system or a file added there is
   found without an edit here (internal record of 2026-12-08, decision of 2026-12-08)."
  (let ((path (namestring (merge-pathnames rel-file (project-root)))))
    (labels ((holds (c)
               (typecase c
                 (asdf:source-file (string= (namestring (asdf:component-pathname c)) path))
                 (asdf:parent-component (some #'holds (asdf:component-children c))))))
      (find-if (lambda (name)
                 (let ((s (asdf:registered-system name))) (and s (holds s))))
               (sort (asdf:registered-systems) #'string<)))))

(defun ensure-instruments (&optional rel-file)
  "Load what the projection reads when it is absent — code-dom (a
   separate system), crap and code-graph (tools), spec-cohesion, the
   engine's XPath, and the system that OWNS REL-FILE (OWNING-SYSTEM), whose
   packages the file is read in — and return T when the engine's parser
   and XPath are there too. The first
   gate run of this suite (2026-09-04) reported `pass 0, fail 0, skip
   1': it ran before the cc-ratchet suite had loaded crap, and abstained.
   A suite that abstains is not wired, so the loading is its own job."
  (flet ((quietly (thunk)
           (let ((*standard-output* (make-broadcast-stream))
                 (*error-output* (make-broadcast-stream)))
             (ignore-errors (funcall thunk)))))
    (unless (find-package "CL-XML-VOCABULARIES/CODE-DOM")
      (quietly (lambda () (asdf:load-system "cl-xml-vocabularies/code-dom"))))
    ;; the XPath the document is queried with
    (unless (find-package "CL-XML-VOCABULARIES/EVAL")
      (quietly (lambda () (load-without-reload:load-without-reload "cl-xml-vocabularies/xpath-eval"))))
    ;; the packages the file is read in: without its owner crap's reader
    ;; stops at the first prefix of a package not yet made — compiler.lisp's
    ;; `nav:' at its 7th form (internal record of 2026-12-08, when XSLT was the only system named
    ;; here), src/xquery/print.lisp's at its 17th — and EMIT refuses (internal record of 2026-12-08)
    (let ((owner (and rel-file (owning-system rel-file))))
      (when owner
        (quietly (lambda () (load-without-reload:load-without-reload owner)))))
    (unless (find-package "CRAP")
      (quietly (lambda () (load (merge-pathnames "tools/crap.lisp" (project-root))))))
    (unless (find-package "CL-XML-VOCABULARIES/SPEC-COHESION")
      (quietly (lambda () (asdf:load-system "cl-xml-vocabularies/spec-cohesion"))))
    ;; code-graph.lisp reads the graph package at load time; in a bare
    ;; engine image that system is not loaded (the cold gate: `CG LOAD
    ;; ERROR: CL-XML-VOCABULARIES/GRAPH does not designate any package').
    (unless (find-package "CL-XML-VOCABULARIES/GRAPH")
      (dolist (name '("cl-xml-vocabularies/graph" "cl-xml-vocabularies/rdf"))
        (when (asdf:find-system name nil)
          (quietly (lambda () (load-without-reload:load-without-reload name))))))
    (unless (find-package "CG")
      (quietly (lambda () (load (merge-pathnames "tools/code-graph.lisp" (project-root)))))))
  (and (sym "FILE-TO-DOM" "CL-XML-VOCABULARIES/CODE-DOM")
       (sym "FILE-DEFS" "CRAP")
       (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM")
       (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
       t))

;;; ------------------------------------------------------------------
;;; Reading the instruments
;;; ------------------------------------------------------------------

(defun file-lines (path)
  (with-open-file (in path :external-format :utf-8)
    (loop for line = (read-line in nil nil) while line collect line)))

(defun code-occurrences (string)
  "Every W3C error code in STRING — four capitals and four digits, the
   shape every code in +spec-error-codes+ has — in order, WITH repeats:
   the count matters when a docstring and its body name the same code."
  (let ((out nil) (n (length string)))
    (loop for i from 0 to (- n 8)
          do (when (and (loop for k from i below (+ i 4) always (upper-case-p (char string k)))
                        (loop for k from (+ i 4) below (+ i 8) always (digit-char-p (char string k)))
                        (or (zerop i) (not (alphanumericp (char string (1- i)))))
                        (or (= (+ i 8) n) (not (alphanumericp (char string (+ i 8))))))
               (push (subseq string i (+ i 8)) out)))
    (nreverse out)))

(defun codes-in (string)
  "The W3C error codes in STRING, in order, deduplicated."
  (remove-duplicates (code-occurrences string) :test #'string= :from-end t))

(defun dom-tag (node) (funcall (sym "NODE-TAG" "CL-XML-VOCABULARIES/CODE-DOM") node))
(defun dom-children (node) (funcall (sym "NODE-CHILDREN" "CL-XML-VOCABULARIES/CODE-DOM") node))
(defun dom-attr (node name)
  (cdr (assoc name (funcall (sym "NODE-ATTRIBUTES-ALIST" "CL-XML-VOCABULARIES/CODE-DOM") node)
              :test #'string=)))
(defun dom-source (node)
  (let ((*print-pretty* nil) (*print-length* 40) (*print-level* 6))
    (prin1-to-string (funcall (sym "SERIALIZE-FORM" "CL-XML-VOCABULARIES/CODE-DOM") node))))

(defvar *raisers* nil
  "Bound by EMIT: an alist (function-name . codes) of the file's own
   functions with a non-empty lexical raise-set, so a call to one of
   them counts as a refusal — ONE hop of propagation. Without it a door
   delegated to a shared helper (required-attribute, 2026-09-04) would
   vanish from the projection the moment it was factored, which is the
   opposite of what the projection is for. A code the function's
   docstring only NAMES is not in its raise-set (2026-10-05, SPAN-CODES).")

(defvar *macro-shapes* nil
  "Bound by EMIT: an alist (macro-name . shape) of the macros the file
   itself defines whose template states where their &body goes (MACRO-SHAPE),
   so the door reads THROUGH a call of one (GUARDS-OF) — internal record of 2026-12-08, decision
   1563. Without it a door wrapped in the file's own macro vanished from the
   projection: internal record of 2026-12-07 S5 put COMPILE-LITERAL-RESULT-ELEMENT's body in
   ELEMENT-LET*, and its XTSE1505 door left :guard-signatures (internal record of 2026-12-08
   question 1).")

(defun error-call-p (node)
  "A call that RAISES: ERROR / CERROR / SIGNAL, a name ending in -ERROR
   (xslt-compile-error, xpath-error, …), XSLT-NOT-IMPLEMENTED, a name
   starting with REFUSE- or SIGNAL-, or a call to a function of this
   file that itself raises (*RAISERS*). Names that merely CONTAIN
   `error' are not refusals — IGNORE-ERRORS and HANDLER-CASE discharge
   one — and the first cut counted them (2026-09-04: two of eight
   `uncoded doors' the projection reported were ignore-errors around a
   parse-integer and an offset lookup)."
  (and (string= (dom-tag node) "call")
       (let ((name (dom-attr node "name")))
         (and name
              (or (member name '("ERROR" "CERROR" "SIGNAL" "XSLT-NOT-IMPLEMENTED") :test #'string=)
                  (and (> (length name) 6) (string= "-ERROR" name :start2 (- (length name) 6)))
                  (and (> (length name) 7) (string= "REFUSE-" name :end2 7))
                  (and (> (length name) 7) (string= "SIGNAL-" name :end2 7))
                  (and (assoc name *raisers* :test #'string=) t))))))

(defun contains-error-call-p (node)
  (or (error-call-p node)
      (some #'contains-error-call-p (dom-children node))))

(defun tag-in (node &rest tags)
  (member (dom-tag node) tags :test #'string=))

(defun guards-of (defun-node)
  "The door: the leading refusals of DEFUN-NODE's body, as plists
   (:form :raises :test). Descends through let / let* / multiple-value-bind /
   destructuring-bind bindings and bodies; a binding whose init form
   refuses is a guard too (`(or (attr-value …) (xslt-compile-error …))`).
   Descends through a call of a macro the file itself defines as its
   template states (*MACRO-SHAPES*: a let*-shaped one's bindings and body,
   a wrapper's body; internal record of 2026-12-08). Stops at the first leading form that is
   not a refusal."
  (let ((guards nil)
        ;; a docstring that says `:internal' declares its refusals to be
        ;; invariants of this implementation, not rules of the specification
        (internal-p (let ((doc (docstring-of defun-node)))
                      (and doc (search ":internal" doc) t))))
    (labels ((called-raisers (node)
               ;; the codes of this file's raising functions the guard calls
               (let ((codes nil))
                 (labels ((walk (n)
                            (when (string= (dom-tag n) "call")
                              (dolist (c (cdr (assoc (dom-attr n "name") *raisers* :test #'equal)))
                                (pushnew c codes :test #'string=)))
                            (mapc #'walk (dom-children n))))
                   (walk node))
                 (nreverse codes)))
             (literal-codes (node)
               ;; the codes in the guard's string literals, read from the
               ;; DOM's string atoms — not from a printed rendering, whose
               ;; depth cutoff hid XTSE0660 / 0710 / 3020 behind `#' and
               ;; reported three coded doors as uncoded (2026-09-04)
               (let ((codes nil))
                 (labels ((walk (n)
                            (when (string= (dom-tag n) "string")
                              (dolist (c (codes-in (or (dom-attr n "value") "")))
                                (pushnew c codes :test #'string=)))
                            (mapc #'walk (dom-children n))))
                   (walk node))
                 (nreverse codes)))
             (limit-only-p (node)
               ;; every refusal in NODE is XSLT-NOT-IMPLEMENTED: an
               ;; implementation LIMIT, not a rule the spec assigns a code to
               (let ((raisers nil))
                 (labels ((walk (n)
                            (when (error-call-p n) (pushnew (dom-attr n "name") raisers :test #'equal))
                            (mapc #'walk (dom-children n))))
                   (walk node))
                 (and raisers (every (lambda (r) (string= r "XSLT-NOT-IMPLEMENTED")) raisers))))
             (guard (form-kind node)
               (push (list :form form-kind
                           :kind (cond ((limit-only-p node) :limit)
                                       (internal-p :internal)
                                       (t :rule))
                           :raises (union (literal-codes node) (called-raisers node) :test #'string=)
                           :test (let ((s (dom-source node)))
                                   (subseq s 0 (min 160 (length s)))))
                     guards))
             (region (nodes)
               (dolist (node nodes)
                 (cond
                   ((and (tag-in node "unless" "when") (contains-error-call-p node))
                    (guard (dom-tag node) node))
                   ((tag-in node "let" "let-star" "multiple-value-bind" "destructuring-bind")
                    (let ((bindings (find "bindings" (dom-children node) :key #'dom-tag :test #'string=))
                          (body (find "body" (dom-children node) :key #'dom-tag :test #'string=)))
                      (when bindings
                        (dolist (b (dom-children bindings))
                          (when (contains-error-call-p b) (guard "binding" b))))
                      (when body (region (dom-children body)))
                      (return)))
                   ;; a call of a macro this file defines: read through it
                   ;; as its template says (MACRO-SHAPE, internal record of 2026-12-08)
                   ((and (string= (dom-tag node) "call")
                         (assoc (dom-attr node "name") *macro-shapes* :test #'equal))
                    (let* ((shape (cdr (assoc (dom-attr node "name") *macro-shapes* :test #'equal)))
                           (args (dom-children node))
                           (k (getf shape :required))
                           (b (getf shape :bindings)))
                      (when (>= (length args) k)
                        (when b
                          (dolist (x (dom-children (nth b args)))
                            (when (contains-error-call-p x) (guard "binding" x))))
                        (region (nthcdr k args)))
                      (return)))
                   (t (return))))))
      (let ((body (find "body" (dom-children defun-node) :key #'dom-tag :test #'string=)))
        (when body (region (dom-children body)))))
    (nreverse guards)))

(defun descendants-with-tag (node tag)
  (let ((out nil))
    (labels ((walk (n) (when (string= (dom-tag n) tag) (push n out))
               (mapc #'walk (dom-children n))))
      (walk node))
    (nreverse out)))

(defun macro-shape (macro-node)
  "How a call of the defmacro MACRO-NODE reads for the door, from its own
   lambda list and backquote template as code-dom holds them — nothing is
   expanded or evaluated. NIL unless the lambda list is N required
   parameters then &body (or &rest) BODY, and the template splices BODY
   (,@BODY). Then (:required N :bindings I): the call's forms after its
   first N arguments are a region of the door, and when the splice is the
   body of a let / let* whose bindings are the I-th required parameter
   unquoted (ELEMENT-LET*'s `(let* ,bindings ,@body)'), that argument's
   forms are bindings, read as a let's are; otherwise :bindings is NIL and
   the macro is a wrapper of its body (WITH-ELEMENT-STATIC-CONTEXT's
   `(call-with-element-static-context ,elem (lambda () ,@body))')."
  (labels ((child (node tag) (find tag (dom-children node) :key #'dom-tag :test #'string=))
           (symbol-name-of (node) (and node (string= (dom-tag node) "symbol") (dom-attr node "name")))
           (unquoted (node tag)
             ;; the name of the parameter NODE unquotes, when it is a TAG of one symbol
             (and (string= (dom-tag node) tag)
                  (symbol-name-of (first (dom-children node))))))
    (let* ((params (dom-children (or (child macro-node "params") (return-from macro-shape nil))))
           (k (position-if (lambda (p) (let ((n (symbol-name-of p)))
                                         (and n (plusp (length n)) (char= (char n 0) #\&))))
                           params))
           (body-param (and k (member (symbol-name-of (nth k params)) '("&BODY" "&REST") :test #'equal)
                            (symbol-name-of (nth (1+ k) params))))
           (template (child macro-node "body")))
      (when (and body-param template)
        (let ((splice-parents
                (let ((out nil))
                  (labels ((walk (n)
                             (when (some (lambda (c) (equal (unquoted c "unquote-splicing") body-param))
                                         (dom-children n))
                               (push n out))
                             (mapc #'walk (dom-children n))))
                    (walk template))
                  out)))
          (when splice-parents
            (list :required k
                  :bindings
                  (let ((required (mapcar #'symbol-name-of (subseq params 0 k))))
                    (dolist (l (append (descendants-with-tag template "let")
                                       (descendants-with-tag template "let-star")))
                      (let ((bindings (child l "bindings")) (body (child l "body")))
                        (when (and bindings body (member body splice-parents)
                                   (= 1 (length (dom-children bindings))))
                          (let ((p (unquoted (first (dom-children bindings)) "unquote")))
                            (when (and p (position p required :test #'equal))
                              (return (position p required :test #'equal)))))))))))))))

(defun dispatch-of (defun-node)
  "((kind . count) …) over the branching forms inside DEFUN-NODE."
  (let ((counts nil))
    (labels ((walk (n)
               (let ((tag (dom-tag n)))
                 (when (member tag '("cond" "case" "ecase" "typecase" "etypecase" "if"
                                     "handler-case" "loop" "when" "unless")
                               :test #'string=)
                   (let ((cell (assoc tag counts :test #'string=)))
                     (if cell (incf (cdr cell)) (push (cons tag 1) counts)))))
               (mapc #'walk (dom-children n))))
      (walk defun-node))
    (sort counts #'> :key #'cdr)))

(defun discharges-of (defun-node)
  "The condition types DEFUN-NODE's handler-case forms discharge. In the
   code DOM a clause `(error () …)' is a call node named by its type,
   so the type is the clause's own name."
  (let ((out nil))
    (dolist (hc (descendants-with-tag defun-node "handler-case"))
      (dolist (clause (cdr (dom-children hc)))
        (when (and (string= (dom-tag clause) "call") (dom-attr clause "name"))
          (pushnew (dom-attr clause "name") out :test #'string=))))
    (nreverse out)))

(defun calls-of (defun-node)
  (let ((out nil))
    (dolist (c (descendants-with-tag defun-node "call"))
      (let ((name (dom-attr c "name")))
        (when name (pushnew name out :test #'string=))))
    (sort out #'string<)))

(defun cg-callers (name)
  "cg:callers of NAME as short names, or NIL when the call graph is not
   built — never builds it here (11 s), so a cold emit stays cheap."
  (let ((callers (sym "CALLERS" "CG")) (graph (sym "*GRAPH*" "CG")))
    (when (and callers graph (boundp graph) (symbol-value graph))
      (mapcar (lambda (s) (subseq s (1+ (or (position #\: s :from-end t) -1))))
              (ignore-errors (funcall callers name))))))

(defun citations-for (rel-file)
  "spec-cohesion's edges for REL-FILE, as (function . (:href :role :title :kind)) pairs."
  (let ((build (sym "BUILD-INDEX" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (e-file (sym "EDGE-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (e-fn (sym "EDGE-FUNCTION" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (e-kind (sym "EDGE-KIND" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (e-id (sym "EDGE-SPEC-ID" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (e-key (sym "EDGE-SPEC-KEY" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (e-role (sym "EDGE-ROLE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (e-title (sym "EDGE-TITLE" "CL-XML-VOCABULARIES/SPEC-COHESION")))
    (when build
      (loop for e in (funcall build)
            when (string= (funcall e-file e) rel-file)
              collect (cons (funcall e-fn e)
                            (list :href (format nil "~@[~(~A~)~]~A"
                                                (funcall e-key e)
                                                (let ((id (funcall e-id e)))
                                                  (if (eql (char id 0) #\#) id (format nil " ~A" id))))
                                  :role (or (and e-role (funcall e-role e)) "cites")
                                  :title (and e-title (funcall e-title e))
                                  :kind (string-downcase (symbol-name (funcall e-kind e)))))))))

;;; ------------------------------------------------------------------
;;; Emitting the document
;;; ------------------------------------------------------------------

(defun xml-attr (s)
  (with-output-to-string (out)
    (loop for c across (princ-to-string s) do
      (case c
        (#\& (write-string "&amp;" out)) (#\< (write-string "&lt;" out))
        (#\> (write-string "&gt;" out)) (#\" (write-string "&quot;" out))
        (t (if (or (char= c #\Newline) (char= c #\Tab) (>= (char-code c) 32))
               (write-char c out)
               (write-char #\Space out)))))))

(defun xml-text (s)
  ;; `>' too: a docstring may hold `]]>', which XML 1.0 §2.4 forbids in
  ;; content (builder.lisp's %OCTET-SINK-CDATA-TEXT, 2026-10-22).
  (with-output-to-string (out)
    (loop for c across s do
      (case c
        (#\& (write-string "&amp;" out)) (#\< (write-string "&lt;" out))
        (#\> (write-string "&gt;" out))
        (t (if (or (char= c #\Newline) (char= c #\Tab) (>= (char-code c) 32))
               (write-char c out)
               (write-char #\Space out)))))))

(defun params-string (def-node)
  (let ((params (find "params" (dom-children def-node) :key #'dom-tag :test #'string=)))
    (if params
        (let ((*print-pretty* nil))
          (format nil "~{~A~^ ~}"
                  (mapcar (lambda (p) (or (dom-attr p "name") (dom-source p)))
                          (dom-children params))))
        "")))

(defun docstring-of (def-node)
  "DEF-NODE's docstring. code-dom puts the text on the <docstring> node's
   own `value' (no child): this read a CHILD string and so returned NIL
   for every definition — no <doc> element was ever emitted and the
   `:internal' door kind never fired — until 2026-10-05, when the
   prose-is-not-a-raise split needed the text and its fixture cells
   failed identically on the old and new builds."
  (let ((doc (find "docstring" (dom-children def-node) :key #'dom-tag :test #'string=)))
    (and doc (or (dom-attr doc "value")
                 (let ((s (first (dom-children doc))))
                   (and s (dom-attr s "value")))))))

(defparameter *rule-definers*
  '(("DEFINE-SA-RULE" . "SA-RULE"))
  "Macros whose top-level call `(MACRO HEADS (op) &body body)' registers a
   function under HEADS (a lambda in a table, no name of its own): EMIT
   reads each site as a <function kind=\"KIND\"> named `PREFIX HEADS', its
   raises and its one-hop propagates read from the body, so :RAISERS names
   the rule. Before internal record of 2026-12-09 (decision of 2026-12-09) the XSLT 3.0 §19.8.4 rules,
   where every streamability refusal is decided, were <site>s that no
   query over //function could see (internal record of 2026-12-09 question 3).")

(defun emit (rel-file &optional (stream *standard-output*))
  "Write the code document for REL-FILE (project-relative) to STREAM.
   EVERY top-level form is projected — a defun as <function>, a defmacro
   as <macro>, a top-level call as <site> (a macro's instantiation: the
   define-spec-rule sites of spec-rules.lisp are its 67 sites), anything
   else as <form> — so that the raise codes found by a line scan of the
   file all belong to some element's span, which is what the parity
   guard asserts. Lines come from crap's reader, which never resyncs;
   the DOM's forms are paired to them in order. A first pass collects
   the file's own raising functions (*RAISERS*), so a call to one of
   them reads as a refusal in a door and is emitted as <propagates> —
   one hop of the raise-set through the file's own helpers."
  (let* ((path (merge-pathnames rel-file (project-root)))
         (dom (funcall (sym "FILE-TO-DOM" "CL-XML-VOCABULARIES/CODE-DOM") path))
         (defs (funcall (sym "FILE-DEFS" "CRAP") path))
         (lines (coerce (file-lines path) 'vector))
         (cites (citations-for rel-file))
         (top (dom-children dom))
         ;; a partial read is refused: its prefix bounds the projection, and
         ;; crap's FILE-DEFS stops at the same form, so the parity cannot
         ;; see it (internal record of 2026-12-08: compiler.lisp as 4 functions, CHECK green)
         (tlf-lines (multiple-value-bind (tlfs status text) (funcall (sym "READ-TLFS" "CRAP") path)
                      ;; …and named for what would mend it: the owner ENSURE-INSTRUMENTS
                      ;; loaded, or that no system owns the file (internal record of 2026-12-08)
                      (unless (eq status :ok)
                        (error "code-document: ~A reads only to form ~D in this image, ~
                                ~:[and no ASDF system owns it, so none was loaded for it~;~:*though its owner ~A was asked to load~]: ~A"
                               rel-file (getf (rest status) :at) (owning-system rel-file)
                               (getf (rest status) :why)))
                      (mapcar (lambda (tlf) (funcall (sym "LINE-OF" "CRAP") text (third tlf))) tlfs)))
         (package (let ((ip (find "in-package" top :key #'dom-tag :test #'string=)))
                    (and ip (let ((a (first (dom-children ip)))) (and a (dom-attr a "name"))))))
         (defuns (remove "defun" top :key #'dom-tag :test-not #'string=))
         (macros (remove "defmacro" top :key #'dom-tag :test-not #'string=))
         (macro-names (mapcar (lambda (n) (dom-attr n "name")) macros))
         (file-names (mapcar (lambda (n) (dom-attr n "name")) (append defuns macros))))
    (flet ((def-for (name)
             (find name defs :key (lambda (d) (getf d :name)) :test #'string-equal))
           (span-codes (from to &optional doc)
             ;; (values RAISES MENTIONS), each ((code . line) ...). A code
             ;; the definition's DOCSTRING names is prose, not a raise: the
             ;; docstring precedes the body, so the first K occurrences of a
             ;; code in the span, K = how often the docstring names it, are
             ;; the docstring's and only a further one is booked as a raise
             ;; (2026-10-05: "XTSE0090" in ATTR-VALUE's docstring made it an
             ;; XTSE0090 raiser, every door calling it gained the code, and
             ;; the guard-signatures cell went red). Comments are still
             ;; scanned — the DOM drops them, so a comment-only code stays a
             ;; raise; scoped, not claimed.
             (let ((found nil) (mentioned nil)
                   (pending (let ((counts nil))
                              (dolist (c (and doc (code-occurrences doc)) counts)
                                (let ((p (assoc c counts :test #'string=)))
                                  (if p (incf (cdr p)) (push (cons c 1) counts)))))))
               (when from
                 (loop for l from from below (min to (1+ (length lines)))
                       do (dolist (code (code-occurrences (aref lines (1- l))))
                            (let ((p (assoc code pending :test #'string=)))
                              (cond ((and p (plusp (cdr p)))
                                     (decf (cdr p))
                                     (unless (assoc code mentioned :test #'string=)
                                       (push (cons code l) mentioned)))
                                    ((not (assoc code found :test #'string=))
                                     (push (cons code l) found)))))))
               (values (nreverse found)
                       (remove-if (lambda (m) (assoc (car m) found :test #'string=))
                                  (nreverse mentioned)))))
           (node-name (node)
             (or (dom-attr node "name")
                 (let ((second (second (dom-children node))))
                   (and second (or (dom-attr second "name") (dom-attr second "value"))))
                 "")))
      (let ((*raisers* (loop for node in top
                             for rest on tlf-lines
                             for line = (first rest)
                             for next = (or (second rest) (1+ (length lines)))
                             when (string= (dom-tag node) "defun")
                               append (let ((codes (mapcar #'car (span-codes line next (docstring-of node)))))
                                        (and codes (list (cons (dom-attr node "name") codes))))))
            (*macro-shapes* (loop for m in macros
                                  for shape = (macro-shape m)
                                  when shape collect (cons (dom-attr m "name") shape))))
        (format stream "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
        (format stream "<code-document file=\"~A\" package=\"~A\" functions=\"~D\" macros=\"~D\" forms=\"~D\">~%"
                (xml-attr rel-file) (xml-attr (or package "")) (length defuns) (length macros) (length top))
        (loop for node in top
              for rest on tlf-lines
              for line = (first rest)
              for next = (or (second rest) (1+ (length lines)))
              for tag = (dom-tag node)
              do (flet ((raises ()
                          ;; a defun's or defmacro's docstring codes are
                          ;; <mentions>, so the parity (raises ∪ mentions ≡
                          ;; the line scan) still accounts for every code
                          (multiple-value-bind (found mentioned)
                              (span-codes line next (and (member tag '("defun" "defmacro") :test #'string=)
                                                         (docstring-of node)))
                            (dolist (c found)
                              (format stream "    <raises code=\"~A\" line=\"~D\"/>~%" (car c) (cdr c)))
                            (dolist (c mentioned)
                              (format stream "    <mentions code=\"~A\" line=\"~D\"/>~%" (car c) (cdr c))))))
                   (cond
                     ((string= tag "defun")
                      (let* ((name (dom-attr node "name")) (d (def-for name)))
                        (format stream "  <function name=\"~A\" line=\"~A\" cc=\"~A\" kind=\"defun\" params=\"~A\">~%"
                                (xml-attr name) line (or (and d (getf d :cc)) "") (xml-attr (params-string node)))
                        (dolist (g (guards-of node))
                          (format stream "    <guard form=\"~A\" kind=\"~(~A~)\" raises=\"~{~A~^ ~}\" test=\"~A\"/>~%"
                                  (getf g :form) (getf g :kind) (getf g :raises) (xml-attr (getf g :test))))
                        (raises)
                        ;; one hop: the codes of this file's raising functions it calls
                        (dolist (c (calls-of node))
                          (unless (string= c name)
                            (dolist (code (cdr (assoc c *raisers* :test #'string=)))
                              (format stream "    <propagates code=\"~A\" via=\"~A\"/>~%" code (xml-attr c)))))
                        (dolist (on (discharges-of node))
                          (format stream "    <discharges on=\"~A\"/>~%" (xml-attr on)))
                        (dolist (k (dispatch-of node))
                          (format stream "    <dispatch kind=\"~A\" count=\"~D\"/>~%" (car k) (cdr k)))
                        (dolist (c (calls-of node))
                          (format stream "    <calls name=\"~A\" where=\"~A\"/>~%" (xml-attr c)
                                  (if (member c file-names :test #'string=) "file" "other")))
                        (dolist (c (cg-callers name))
                          (format stream "    <called-by name=\"~A\"/>~%" (xml-attr c)))
                        (dolist (c cites)
                          (when (string-equal (car c) name)
                            (format stream "    <cites href=\"~A\" role=\"~A\" kind=\"~A\"~@[ title=\"~A\"~]/>~%"
                                    (xml-attr (getf (cdr c) :href)) (getf (cdr c) :role) (getf (cdr c) :kind)
                                    (and (getf (cdr c) :title) (xml-attr (getf (cdr c) :title))))))
                        (let ((doc (docstring-of node)))
                          (when doc (format stream "    <doc>~A</doc>~%" (xml-text doc))))
                        (format stream "  </function>~%")))
                     ((string= tag "defmacro")
                      (let* ((name (dom-attr node "name")) (d (def-for name))
                             ;; every call of it in the file outside its own
                             ;; definition — a top-level site, one inside a
                             ;; function, one in another macro's template —
                             ;; not the top-level ones alone, which read
                             ;; sites=0 for compiler.lisp's two macros and
                             ;; their 15 calls (internal record of 2026-12-08 question 1; internal record of 2026-12-08)
                             (sites (loop for n in top
                                          unless (eq n node)
                                            sum (count name (descendants-with-tag n "call")
                                                       :key (lambda (c) (dom-attr c "name"))
                                                       :test #'equal))))
                        (format stream "  <macro name=\"~A\" line=\"~A\" cc=\"~A\" params=\"~A\" sites-in-file=\"~D\">~%"
                                (xml-attr name) line (or (and d (getf d :cc)) "") (xml-attr (params-string node)) sites)
                        ;; the heads its TEMPLATE builds: the calls in its body,
                        ;; not its lambda list, whose destructuring `(elem)'
                        ;; code-dom holds as a call (internal record of 2026-12-08 question 3, internal record of 2026-12-08)
                        (dolist (head (let ((body (find "body" (dom-children node)
                                                        :key #'dom-tag :test #'string=)))
                                        (and body (calls-of body))))
                          (format stream "    <expands-to head=\"~A\"/>~%" (xml-attr head)))
                        (raises)
                        (let ((doc (docstring-of node)))
                          (when doc (format stream "    <doc>~A</doc>~%" (xml-text doc))))
                        (format stream "  </macro>~%")))
                     ;; a rule registered by HEADS (*RULE-DEFINERS*, internal record of 2026-12-09):
                     ;; a function named after its heads, its body's calls
                     ;; read — not the heads list or the lambda list, which
                     ;; code-dom holds as calls
                     ((and (string= tag "call")
                           (assoc (dom-attr node "name") *rule-definers* :test #'equal)
                           (>= (length (dom-children node)) 2))
                      (let* ((heads (dom-source (first (dom-children node))))
                             (name (format nil "~A ~A"
                                           (cdr (assoc (dom-attr node "name") *rule-definers* :test #'equal))
                                           (string-trim "()" heads)))
                             (body-calls (sort (remove-duplicates
                                                (loop for b in (cddr (dom-children node)) append (calls-of b))
                                                :test #'string=)
                                               #'string<)))
                        (format stream "  <function name=\"~A\" line=\"~A\" cc=\"\" kind=\"~(~A~)\" params=\"~A\">~%"
                                (xml-attr name) line
                                (cdr (assoc (dom-attr node "name") *rule-definers* :test #'equal))
                                (xml-attr (dom-source (second (dom-children node)))))
                        (raises)
                        (dolist (c body-calls)
                          (dolist (code (cdr (assoc c *raisers* :test #'string=)))
                            (format stream "    <propagates code=\"~A\" via=\"~A\"/>~%" code (xml-attr c))))
                        (dolist (c body-calls)
                          (format stream "    <calls name=\"~A\" where=\"~A\"/>~%" (xml-attr c)
                                  (if (member c file-names :test #'string=) "file" "other")))
                        (format stream "  </function>~%")))
                     ((string= tag "call")
                      (format stream "  <site macro=\"~A\" name=\"~A\" line=\"~A\" defined-here=\"~:[no~;yes~]\">~%"
                              (xml-attr (or (dom-attr node "name") "")) (xml-attr (node-name node)) line
                              (member (dom-attr node "name") macro-names :test #'equal))
                      (raises)
                      (format stream "  </site>~%"))
                     (t
                      (format stream "  <form kind=\"~A\" name=\"~A\" line=\"~A\">~%" (xml-attr tag) (xml-attr (node-name node)) line)
                      (raises)
                      (format stream "  </form>~%")))))
        (format stream "</code-document>~%")))))

;;; ------------------------------------------------------------------
;;; The document as a queryable tree, and the query registry
;;; ------------------------------------------------------------------

(defvar *documents* (make-hash-table :test 'equal))

(defun document (rel-file &key refresh)
  "The parsed code document for REL-FILE, memoised per image. Refused
   when the instruments cannot be loaded — before internal record of 2026-12-08 nothing on
   this path asked, and a bare engine image answered every query with
   `The function COMMON-LISP:NIL is undefined' (internal record of 2026-12-08, the x86-64 Intel Mac)."
  (unless (ensure-instruments rel-file)
    (error "code-document: the instruments (code-dom, crap, the engine's parser and XPath) are not loaded and could not be"))
  (when refresh (remhash rel-file *documents*))
  (or (gethash rel-file *documents*)
      (setf (gethash rel-file *documents*)
            (funcall (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM")
                     (with-output-to-string (s) (emit rel-file s))))))

(defun evaluate (xpath doc)
  (let ((v (funcall (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL") xpath
                    :environment (funcall (sym "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL")
                                          :context-item doc))))
    (cond ((stringp v) v) ((null v) "") (t (princ-to-string v)))))

(defstruct (code-query (:constructor %make-code-query)) name params doc xpath cells)
(defvar *registry* '())

(defmacro define-code-query (name (&rest params) doc xpath &key cells)
  "Register a query over a code document. PARAMS appear in XPATH as
   $name and are bound as string literals. CELLS: (file (:param value …)
   expected) — EXPECTED a substring the answer must contain, or :EMPTY."
  `(let ((q (%make-code-query :name ,name :params ',params :doc ,doc :xpath ,xpath :cells ',cells)))
     (setf *registry* (append (remove ,name *registry* :key #'code-query-name) (list q)))
     ,name))

(defun xpath-literal (value)
  (with-output-to-string (s)
    (write-char #\' s)
    (loop for c across (princ-to-string value) do (when (char= c #\') (write-char c s)) (write-char c s))
    (write-char #\' s)))

(defun bind-params (xpath params args)
  (let ((result xpath))
    (dolist (p (sort (copy-list params) #'> :key (lambda (p) (length (symbol-name p)))))
      (let ((var (format nil "$~(~A~)" p)) (value (getf args p)))
        (unless value (error "code-document: parameter ~S not supplied" p))
        (loop for at = (search var result) while at
              do (setf result (concatenate 'string (subseq result 0 at) (xpath-literal value)
                                           (subseq result (+ at (length var))))))))
    result))

(defun query (name rel-file &rest args &key &allow-other-keys)
  "Run query NAME over REL-FILE's document; the answer as a string, one
   record per line where the query lists things.

   Unit: one LINE per record, and what a record is belongs to the query —
   a raised code with its line (:raises), a function or `name via HELPER'
   (:raisers) … — as each registered query's own doc says
   ((code-document:registry))."
  (let ((q (or (find name *registry* :key #'code-query-name)
               (error "code-document: no query ~S (see (code-document:registry))" name))))
    (evaluate (bind-params (code-query-xpath q) (code-query-params q) args) (document rel-file))))

(defun registry (&optional (stream *standard-output*))
  (dolist (q *registry*)
    (format stream "~&~(~A~) (~{~(~A~)~^ ~}) — ~A~%" (code-query-name q) (code-query-params q) (code-query-doc q)))
  (format stream "~&files: ~{~A~^ ~}~%" *checked-files*)
  (length *registry*))

(define-code-query :raises (:name)
  "The W3C error codes function NAME raises, one per line with the line number — its error type, derived."
  "string-join(//function[@name = $name]/raises/concat(@code, ' @', @line), codepoints-to-string(10))"
  :cells (("src/xslt/compiler.lisp" (:name "EFFECTIVE-INPUT-TYPE-ANNOTATIONS") "XTSE0265")
          ("src/xslt/compiler.lisp" (:name "PROCESS-INCLUDE-IMPORT") "XTSE0210")
          ("src/xslt/compiler.lisp" (:name "NO-SUCH-FUNCTION") :empty)))

(define-code-query :raisers (:code)
  "Every function in the file that raises CODE, itself or through a function of this file it calls (one hop) — the meet finder: two doors raising one code are candidates for one door. Each line is `name' or `name via HELPER'."
  "string-join(for $f in //function[raises/@code = $code or propagates/@code = $code]
                 return concat($f/@name, string-join($f/propagates[@code = $code]/concat(' via ', @via), '')), codepoints-to-string(10))"
  :cells (("src/xslt/compiler.lisp" (:code "XTSE0010") "PROCESS-INCLUDE-IMPORT via REQUIRED-ATTRIBUTE")
          ("src/xslt/compiler.lisp" (:code "XTSE0010") "REQUIRED-ATTRIBUTE")
          ;; a (define-sa-rule HEADS (op) …) site reads as a function named
          ;; after its heads (internal record of 2026-12-09, decision of 2026-12-09): the XSLT 3.0 §19.8.4
          ;; rules decide every streamability refusal; the for-each-group
          ;; rule's hop is %SA-ROAMING (internal record of 2026-12-09 question 3)
          ("src/xslt/streamability.lisp" (:code "XTSE3430") "SA-RULE :FOR-EACH-GROUP via %SA-ROAMING")
          ("src/xslt/streamability.lisp" (:code "XTSE3430") "SA-RULE :SOURCE-DOCUMENT via ")
          ("src/xslt/compiler.lisp" (:code "XTSE9999") :empty)))

(define-code-query :guards (:name)
  "The door of function NAME: its leading refusals as `form raises test' lines, in order."
  "string-join(//function[@name = $name]/guard/concat(@form, ' ', @raises, ' ', @test), codepoints-to-string(10))"
  :cells (("src/xslt/compiler.lisp" (:name "PROCESS-INCLUDE-IMPORT") "XTSE0010")
          ("src/xslt/compiler.lisp" (:name "NO-SUCH-FUNCTION") :empty)))

(define-code-query :dispatch (:name)
  "How function NAME branches: `kind count' lines, most frequent first."
  "string-join(//function[@name = $name]/dispatch/concat(@kind, ' ', @count), codepoints-to-string(10))"
  :cells (("src/xslt/compiler.lisp" (:name "WALK-STYLESHEET-MODULE") "cond")
          ("src/xslt/compiler.lisp" (:name "NO-SUCH-FUNCTION") :empty)))

(define-code-query :calls (:name)
  "What function NAME calls, statically, that is defined in the same file."
  "string-join(//function[@name = $name]/calls[@where = 'file']/@name, codepoints-to-string(10))"
  :cells (("src/xslt/compiler.lisp" (:name "%COMPILE-STYLESHEET") "WALK-STYLESHEET-MODULE")
          ;; The entry over the contract (greedy static errors,
          ;; 2026-09-05): it binds the policy's set and calls the walker's
          ;; owner. COMPILE-STYLESHEET until internal record of 2026-12-04, which made it one or
          ;; two passes of this, reached by APPLY.
          ("src/xslt/compiler.lisp" (:name "%COMPILE-STYLESHEET-PASS") "%COMPILE-STYLESHEET")
          ("src/xslt/compiler.lisp" (:name "NO-SUCH-FUNCTION") :empty)))

(define-code-query :callers-of (:name)
  "Who calls function NAME within this file, statically — the inbound set."
  "string-join(//function[calls/@name = $name]/@name, codepoints-to-string(10))"
  ;; "%COMPILE-STYLESHEET", not "COMPILE-STYLESHEET": the cell is a
  ;; substring match, and the shorter spelling stayed green through the
  ;; 2026-09-05 rename for the wrong reason.
  :cells (("src/xslt/compiler.lisp" (:name "WALK-STYLESHEET-MODULE") "%COMPILE-STYLESHEET")
          ("src/xslt/compiler.lisp" (:name "NO-SUCH-FUNCTION") :empty)))

(define-code-query :cites (:name)
  "The specification citations of function NAME: `href role kind' lines, section citations and XLink-shaped ones alike."
  "string-join(//function[@name = $name]/cites/concat(@href, ' ', @role, ' ', @kind), codepoints-to-string(10))"
  :cells (("src/xslt/compiler.lisp" (:name "EFFECTIVE-INPUT-TYPE-ANNOTATIONS") "err-XTSE0265 confirms")
          ("src/xslt/compiler.lisp" (:name "NO-SUCH-FUNCTION") :empty)))

(define-code-query :complexity-over (:cc)
  "Functions whose cyclomatic complexity exceeds CC: `name cc' lines, highest first."
  "string-join(for $f in sort(//function[number(@cc) > number($cc)], (), function($g) { -number($g/@cc) })
                 return concat($f/@name, ' ', $f/@cc), codepoints-to-string(10))"
  :cells (("src/xslt/compiler.lisp" (:cc "20") "COMPILE-XSL-INSTRUCTION")
          ("src/xslt/compiler.lisp" (:cc "1000") :empty)))

(define-code-query :guard-signatures ()
  "Functions grouped by the SEQUENCE of codes their doors raise, groups of two or more — the same door written more than once is where a macro (or one shared door) may be apt. A door with no code is labelled by its kind: `(uncoded)' — a refusal that names no rule, the anchoring gap; `(limit)' — every refusal is XSLT-NOT-IMPLEMENTED, an implementation limit; `(internal)' — the docstring says :internal, an invariant of this implementation."
  "string-join(for $sig in distinct-values(//function[guard]/string-join(guard/(if (@raises = '') then concat('(', @kind, ')') else string(@raises)), ','))
                 return (let $fs := //function[guard][string-join(guard/(if (@raises = '') then concat('(', @kind, ')') else string(@raises)), ',') = $sig]
                         return if (count($fs) ge 2)
                                then concat(replace($sig, '\\(rule\\)', '(uncoded)'), ' : ', string-join($fs/@name, ' '))
                                else ()), codepoints-to-string(10))"
  ;; XTSE1505 left the groups with internal record of 2026-12-07 S5, which put the literal
  ;; result element's door inside ELEMENT-LET* (internal record of 2026-12-08 S2c, XTSE3075 in
  ;; its place); since internal record of 2026-12-08 the door reads through the file's own
  ;; macros, and the group is back whole
  :cells (("src/xslt/compiler.lisp" () "XTSE0010")
          ("src/xslt/compiler.lisp" () "XTSE3075")
          ("src/xslt/compiler.lisp" () "XTSE1505 : VALIDATION-ATTRIBUTES COMPILE-LITERAL-RESULT-ELEMENT")))

(define-code-query :macros ()
  "Every macro in the file with its site count and the heads its template expands to — a macro's own shape."
  "string-join(//macro/concat(@name, ' sites=', @sites-in-file, ' expands-to ', string-join(expands-to/@head, ' ')), codepoints-to-string(10))"
  ;; compiler.lisp defines macros since internal record of 2026-12-07 S5 (WITH-ELEMENT-STATIC-CONTEXT,
  ;; ELEMENT-LET*), so the empty control is a file that defines none (internal record of 2026-12-08 S2c).
  ;; Their sites are every call in the file (internal record of 2026-12-08): 5 in functions and 1 in
  ;; ELEMENT-LET*'s template, and 9 — sites=0 when only top-level calls counted
  :cells (("src/eval/spec-rules.lisp" () "DEFINE-SPEC-RULE")
          ("src/xslt/compiler.lisp" () "WITH-ELEMENT-STATIC-CONTEXT sites=6 ")
          ("src/xslt/compiler.lisp" () "ELEMENT-LET* sites=9 ")
          ;; the template's heads alone, its lambda list's (elem) not among them
          ;; (internal record of 2026-12-08; ELEM WITH-ELEMENT-STATIC-CONTEXT before it)
          ("src/xslt/compiler.lisp" () "ELEMENT-LET* sites=9 expands-to WITH-ELEMENT-STATIC-CONTEXT")
          ("src/xslt/templates.lisp" () :empty)))

(define-code-query :discharges (:name)
  "The condition types function NAME's handler-case forms discharge — what it swallows."
  "string-join(//function[@name = $name]/discharges/@on, codepoints-to-string(10))"
  ;; PROCESS-INCLUDE-IMPORT's TRUENAME catch moved into
  ;; %MODULE-REFERENCE-TRUENAME (internal record of 2026-11-19)
  :cells (("src/xslt/compiler.lisp" (:name "%MODULE-REFERENCE-TRUENAME") "ERROR")
          ("src/xslt/compiler.lisp" (:name "NO-SUCH-FUNCTION") :empty)))

(defparameter *macro-fixture*
  "(in-package :cl-user)
(defmacro with-thing ((x) &body body)
  `(call-with-thing ,x (lambda () ,@body)))
(defmacro thing-let* ((x) bindings &body body)
  `(with-thing (,x) (let* ,bindings ,@body)))
(defun wrapped-door (x)
  (with-thing (x)
    (unless x (error \"XTSE0010: wrapped\"))
    x))
(defun let-door (x)
  (thing-let* (x) ((y (or x (error \"XTSE0020: let\"))))
    y))
(defun foreign-door (x)
  (with-open-file (s x)
    (unless s (error \"XTSE0030: foreign\"))
    s))
"
  "A file whose doors sit inside its own macros (internal record of 2026-12-08): WITH-THING wraps
   its body, THING-LET* is let*-shaped, and FOREIGN-DOOR's wrapper is not the
   file's. Each of *MACRO-FIXTURE-CELLS* fails on the projection before
   internal record of 2026-12-08 (its instruments/arm.lisp loads that projection under these cells).")

(defparameter *macro-fixture-cells*
  '(("fixture: a door inside the file's own wrapper macro is read; one inside another file's macro is not"
     "//function[@name='WRAPPED-DOOR']/guard[@form='unless']/@raises = 'XTSE0010' and empty(//function[@name='FOREIGN-DOOR']/guard)"
     "string-join(//function[@name=('WRAPPED-DOOR','FOREIGN-DOOR')]/concat(@name, ' ', string-join(guard/concat(@form, ' ', @raises), ',')), '; ')")
    ("fixture: a let*-shaped macro of the file has its bindings read as a let*'s"
     "//function[@name='LET-DOOR']/guard[@form='binding']/@raises = 'XTSE0020'"
     "string-join(//function[@name='LET-DOOR']/guard/concat(@form, ' ', @raises), ',')")
    ("fixture: a macro's sites are its calls anywhere in the file, its own template's excluded"
     "//macro[@name='WITH-THING']/@sites-in-file = '2' and //macro[@name='THING-LET*']/@sites-in-file = '1'"
     "string-join(//macro/concat(@name, ' sites=', @sites-in-file), '; ')")
    ("fixture: a macro expands to the heads its template builds, not its lambda list's destructuring"
     "string-join(//macro[@name='WITH-THING']/expands-to/@head, ' ') = 'CALL-WITH-THING' and string-join(//macro[@name='THING-LET*']/expands-to/@head, ' ') = 'WITH-THING'"
     "string-join(//macro/concat(@name, ' expands-to ', string-join(expands-to/@head, ' ')), '; ')"))
  "*MACRO-FIXTURE*'s cells, CHECK's 4c: (label xpath-that-must-be-true detail-xpath).")

;;; ------------------------------------------------------------------
;;; The parity guard
;;; ------------------------------------------------------------------

(defun check (&key verbose)
  "Returns (values PASS FAIL SKIP); skips everything when the engine is
   not loaded."
  (unless (ensure-instruments)
    (format t "~&  [code-document: engine not loaded — skipped]~%")
    (return-from check (values 0 0 1)))
  ;; The call graph is the cross-file instrument; build it here when the
  ;; caller has not (11 s), so the called-by parity is judged in the
  ;; gate and not skipped.
  (let ((graph (sym "*GRAPH*" "CG")) (build (sym "BUILD" "CG")))
    (when (and graph build (or (not (boundp graph)) (null (symbol-value graph))))
      (let ((*standard-output* (make-broadcast-stream))) (ignore-errors (funcall build)))))
  (let ((pass 0) (fail 0) (skip 0))
    (flet ((note (ok name detail)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok))
               (format t "~&  ~:[FAIL~;pass~]  code-document ~A — ~A~%" ok name detail))))
      (note (plusp (length *registry*)) "registry-non-empty" (format nil "~D quer~:@P" (length *registry*)))
      (dolist (q *registry*)
        (note (plusp (length (code-query-doc q))) (format nil "~(~A~) documented" (code-query-name q)) "has an intent sentence")
        (note (plusp (length (code-query-cells q))) (format nil "~(~A~) has cells" (code-query-name q))
              (format nil "~D cell~:P" (length (code-query-cells q)))))
      (dolist (file *checked-files*)
        (let* ((doc (document file :refresh t))
               (defs (funcall (sym "FILE-DEFS" "CRAP") (merge-pathnames file (project-root))))
               (defuns (remove "defun" defs :key (lambda (d) (getf d :operator)) :test-not #'string=)))
          ;; 1. function count ≡ crap
          ;; (the defuns: a rule site's <function kind="sa-rule"> is no defun, internal record of 2026-12-09)
          (let ((n (parse-integer (evaluate "count(//function[@kind = 'defun'])" doc))))
            (note (= n (length defuns)) (format nil "~A functions ≡ crap" file)
                  (format nil "document ~D, crap ~D" n (length defuns))))
          ;; 2. cc ≡ crap, every function
          (let ((bad nil))
            (dolist (d defuns)
              (let ((cc (evaluate (format nil "string((//function[@name = ~A])[1]/@cc)" (xpath-literal (getf d :name))) doc)))
                (unless (string= cc (princ-to-string (getf d :cc)))
                  (push (list (getf d :name) cc (getf d :cc)) bad))))
            (note (null bad) (format nil "~A cc ≡ crap" file)
                  (if bad (format nil "~D differ — first ~A: document ~A, crap ~A" (length bad) (first (first bad)) (second (first bad)) (third (first bad)))
                      (format nil "~D functions agree" (length defuns)))))
          ;; 3. raises ∪ mentions ≡ a line scan of the file: the same code
          ;; set — a code a docstring only NAMES is booked as a mention,
          ;; never dropped (2026-10-05)
          (let* ((scan (remove-duplicates (loop for l in (file-lines (merge-pathnames file (project-root))) append (codes-in l)) :test #'string=))
                 (in-doc (remove "" (uiop:split-string (evaluate "string-join(distinct-values((//raises | //mentions)/@code), ' ')" doc)) :test #'string=))
                 (missing (set-difference scan in-doc :test #'string=))
                 (extra (set-difference in-doc scan :test #'string=)))
            (note (and (null missing) (null extra)) (format nil "~A raises ≡ line scan" file)
                  (if (or missing extra)
                      (format nil "in scan not document: ~{~A~^ ~}; in document not scan: ~{~A~^ ~}" missing extra)
                      (format nil "~D distinct code~:P agree" (length in-doc))))))
        ;; 4. called-by ≡ cg for one function, when the graph is built
        (let ((graph (sym "*GRAPH*" "CG")))
          (if (and graph (boundp graph) (symbol-value graph))
              (let ((doc-callers (remove "" (uiop:split-string (evaluate "string-join(//function[@name = 'WALK-STYLESHEET-MODULE']/called-by/@name, ' ')" (document "src/xslt/compiler.lisp"))) :test #'string=))
                    (cg (cg-callers "WALK-STYLESHEET-MODULE")))
                (note (and cg (null (set-exclusive-or doc-callers cg :test #'string=)))
                      "called-by ≡ cg:callers (WALK-STYLESHEET-MODULE)"
                      (format nil "document ~{~A~^ ~}; cg ~{~A~^ ~}" doc-callers cg)))
              (progn (incf skip)
                     (format t "~&  [code-document: called-by ≡ cg unjudged — call graph not built]~%")))))
      ;; 4b. prose is not a raise: a fixture whose docstrings NAME codes.
      ;; Known-bad by construction — before 2026-10-05 the projection booked
      ;; a docstring's code as a raise, so MENTION-ONLY was an XTSE0090
      ;; raiser, DOOR's guard read "XTSE0020 XTSE0090", and DOOR propagated
      ;; XTSE0090; each of these four cells fails on that build.
      (uiop:with-temporary-file (:pathname fixture :type "lisp" :stream out :direction :output)
        (write-string "(in-package :cl-user)
(defun mention-only (x)
  \"Names XTSE0090 in prose and raises nothing.\"
  x)
(defun really-raises (x)
  \"Names XTSE0090, and raises XTSE0010 when X.\"
  (when x (error \"XTSE0010: really\"))
  x)
(defun door (x)
  (unless (mention-only x) (error \"XTSE0020: door\"))
  (really-raises x))
" out)
        :close-stream
        (let* ((key (namestring fixture))
               (doc (document key :refresh t)))
          (flet ((yes (xpath) (string= (evaluate (format nil "string(~A)" xpath) doc) "true")))
            (note (yes "empty(//function[@name='MENTION-ONLY']/raises) and //function[@name='MENTION-ONLY']/mentions/@code = 'XTSE0090'")
                  "fixture: a code only a docstring names is a mention, not a raise"
                  (evaluate "string-join(//function[@name='MENTION-ONLY']/(raises|mentions)/concat(local-name(), ' ', @code), '; ')" doc))
            (note (yes "//function[@name='REALLY-RAISES']/raises[@code='XTSE0010']/@line = '7' and empty(//function[@name='REALLY-RAISES']/mentions[@code='XTSE0010']) and //function[@name='REALLY-RAISES']/mentions/@code = 'XTSE0090'")
                  "fixture: a code the docstring AND the body name is a raise, at the body's line"
                  (evaluate "string-join(//function[@name='REALLY-RAISES']/(raises|mentions)/concat(local-name(), ' ', @code, ' @', @line), '; ')" doc))
            (note (yes "//function[@name='DOOR']/guard/@raises = 'XTSE0020'")
                  "fixture: a door calling a mention-only helper raises only its own code"
                  (evaluate "string(//function[@name='DOOR']/guard/@raises)" doc))
            (note (yes "not(//function[@name='DOOR']/propagates/@code = 'XTSE0090') and //function[@name='DOOR']/propagates[@code='XTSE0010']/@via = 'REALLY-RAISES'")
                  "fixture: one hop propagates the helper's raise, never its prose"
                  (evaluate "string-join(//function[@name='DOOR']/propagates/concat(@code, ' via ', @via), '; ')" doc)))
          (remhash key *documents*)))
      ;; 4c. the file's own macros are read through (internal record of 2026-12-08): known-bad by
      ;; construction — the projection before it read no door inside a macro
      ;; call and counted top-level sites only, and each cell fails there
      (uiop:with-temporary-file (:pathname fixture :type "lisp" :stream out :direction :output)
        (write-string *macro-fixture* out)
        :close-stream
        (let* ((key (namestring fixture))
               (doc (document key :refresh t)))
          (dolist (cell *macro-fixture-cells*)
            (destructuring-bind (label xpath detail) cell
              (note (string= (evaluate (format nil "string(~A)" xpath) doc) "true")
                    label (evaluate detail doc))))
          (remhash key *documents*)))
      ;; 4d. a document is built whole or refused (internal record of 2026-12-08): known-bad by
      ;; construction — before it DOCUMENT asked no instrument (a bare
      ;; engine image: `The function COMMON-LISP:NIL is undefined') and EMIT
      ;; projected the prefix crap's reader stopped at (an image without
      ;; the XSLT system: compiler.lisp read to its 7th form, every query
      ;; over it answering ""); each cell fails on that build
      (let ((held (fdefinition 'ensure-instruments)))
        (let ((answer (unwind-protect
                           (progn (setf (fdefinition 'ensure-instruments) (constantly nil))
                                  (handler-case (progn (document "src/fn/context.lisp" :refresh t) "built")
                                    (error (c) (princ-to-string c))))
                        (setf (fdefinition 'ensure-instruments) held)
                        (remhash "src/fn/context.lisp" *documents*))))
          (note (search "code-document: the instruments" answer)
                "refusal: no document is built without its instruments" answer)))
      (uiop:with-temporary-file (:pathname fixture :type "lisp" :stream out :direction :output)
        (write-string "(in-package :cl-user)
(defun before-it () 1)
(defun at-it () (plan-0938-no-such-package:f))
(defun after-it () 2)
" out)
        :close-stream
        (let* ((key (namestring fixture))
               (answer (handler-case (progn (document key :refresh t) "built")
                         (error (c) (princ-to-string c)))))
          (note (search "PLAN-0938-NO-SUCH-PACKAGE" answer)
                "refusal: a file the image cannot read to its end is refused, not projected from its prefix"
                answer)
          ;; internal record of 2026-12-08: known-bad before it — the refusal named no owner
          (note (search "no ASDF system owns it" answer)
                "refusal: a file no system owns is refused as owned by none" answer)
          (remhash key *documents*)
          ;; internal record of 2026-12-08: the owner is read off the .asd's component tree;
          ;; known-bad before it — ENSURE-INSTRUMENTS named XSLT alone, and a
          ;; bare image refused src/xquery and src/sparql files
          (let ((owners (mapcar #'owning-system (list "src/xquery/print.lisp" "src/sparql/builtins.lisp"
                                                      "src/xslt/compiler.lisp" key))))
            (note (equal owners '("cl-xml-vocabularies/xquery" "cl-xml-vocabularies/sparql"
                                  "cl-xml-vocabularies/xslt" nil))
                  "owners: each file's ASDF system, and none for a file no system holds"
                  (format nil "~{~A~^ ~}" owners)))))
      ;; 5. the cells
      (dolist (q *registry*)
        (dolist (cell (code-query-cells q))
          (destructuring-bind (file args expected) cell
            (let* ((answer (handler-case (apply #'query (code-query-name q) file args)
                             (error (c) (format nil "ERROR: ~A" c))))
                   (label (format nil "~(~A~) ~A ~{~(~A~)=~A~^ ~}" (code-query-name q) (file-namestring file) args)))
              (if (eq expected :empty)
                  (note (string= answer "") label (if (string= answer "") "empty, as a known-bad must be" (format nil "expected nothing, got ~A" (subseq answer 0 (min 80 (length answer))))))
                  (note (search expected answer) label
                        (if (search expected answer) (format nil "contains ~S" expected)
                            (format nil "expected ~S in ~A" expected (subseq answer 0 (min 160 (length answer)))))))))))
      (values pass fail skip))))

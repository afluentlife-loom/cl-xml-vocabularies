;;;; code-graph.lisp — RDF code-graph over the live SBCL image.
;;;;
;;;; A dogfooding tool: harvest the project's call graph from SBCL's
;;;; own compiler cross-reference data (sb-introspect:who-calls) into
;;;; an RDF graph, then answer impact / callers / reachability / dead-
;;;; code questions with SPARQL — instead of grep-and-read loops.
;;;;
;;;; This is the battle-tested instance of the "structured facts → RDF
;;;; → SPARQL" pattern (validated 2026-05 against this very codebase;
;;;; see memory/design_code_graph_dogfooding.md). The data source is
;;;; ground-truth (compiler xref), not heuristic source-walking. Beside it,
;;;; the REGISTRY edges (internal record of 2026-11-20): a call made by FUNCALL / APPLY of a
;;;; function looked up by name — the XPath function library, the tables
;;;; and hooks *REGISTRIES* declares — read from the registries as the
;;;; loaded image holds them, each edge marked :registry; the hooks bound
;;;; only while a transform or query runs, read from the SOURCE that binds
;;;; them (internal record of 2026-11-21) — through a slot's initializers and a local function's
;;;; callees, and a maker's closure edged from its binder, not the hook's
;;;; dispatchers (*HOOK-BINDING-READS*, internal record of 2026-11-22). The XPath function library's home packages count as
;;;; project packages (*LIBRARY-HOMES-PROJECT-P*, internal record of 2026-11-21).
;;;;
;;;; USAGE
;;;;
;;;;   (load "tools/code-graph.lisp")
;;;;   ;; Make sure the systems you want to analyse are loaded first —
;;;;   ;; who-calls only sees compiled code in the image.
;;;;   (asdf:load-system :cl-xml-vocabularies-contrib/transforms)
;;;;   (cg:build)                              ; harvest → *graph*
;;;;   (cg:impact "REPLACE-PARAGRAPH-TEXT-VIA-RUNS")  ; blast radius
;;;;   (cg:callers "SET-TEXT")                 ; direct callers
;;;;   (cg:callers "CL-PPCRE:SCAN")            ; a dependency's fn: who here calls it
;;;;   (cg:callers "FILTER")                   ; a bare name two packages define is
;;;;                                           ;   REFUSED (cg:ambiguous-name), never
;;;;                                           ;   guessed; the error lists PKG::NAME
;;;;                                           ;   for each candidate — ask one:
;;;;   (cg:callers "com.afluentlife.array::filter")  ; PKG:NAME is the same
;;;;                                           ; a PKG no package is, or a NAME not
;;;;                                           ;   in it, is REFUSED (cg:unresolved-
;;;;                                           ;   designator), never answered 0
;;;;   (cg:reaches "EVALUATE-XPATH")           ; transitive callees; 2nd value:
;;;;                                           ;   those only a registry edge reaches
;;;;   (let ((cg:*edge-kinds* '(:xref)))       ; the compiler's edges alone
;;;;     (cg:reaches "EVALUATE-XPATH"))
;;;;   (cg:registry-edges :function-library)   ; what a registry added
;;;;   (cg:undeclared-dispatch-sites)          ; FUNCALL-of-lookup sites no row declares
;;;;   (cg:hook-bindings)                      ; run-time hooks: what src/ binds them to
;;;;   (cg:hook-local-copies)                  ; hooks called through a local copy of their value
;;;;   (cg:most-called 10)                     ; in-degree ranking
;;;;   (cg:dead-code)                          ; zero-caller candidates
;;;;   (cg:query "SELECT ...")                 ; arbitrary SPARQL
;;;;
;;;; DISCIPLINE: run (cg:impact "FN") before any risky refactor of FN.
;;;; The session that introduced replace-paragraph-text-via-runs' rPr-
;;;; loss bug would have seen set-text + replace-text (and, with the
;;;; downstream fix systems loaded, their whole fix surface) light up.

(defpackage #:code-graph
  (:use #:cl)
  (:nicknames #:cg)
  (:local-nicknames
   (#:rdf    #:cl-xml-vocabularies/rdf)
   (#:sparql #:cl-xml-vocabularies/sparql)
   (#:g      #:cl-xml-vocabularies/graph))
  (:export #:build #:*graph* #:*pgraph* #:query
           #:callers #:callees #:impact #:reaches
           #:most-called #:dead-code
           #:*package-prefix* #:*query-backend* #:fn-iri
           #:*provenance-layer* #:*external-layer* #:*system-layer*
           #:*registries* #:*edge-kinds* #:*registry-layer* #:*registry-problems*
           #:registry-edges #:undeclared-dispatch-sites
           #:hook-bindings #:*library-homes-project-p* #:*hook-binding-reads* #:hook-local-copies
           #:ambiguous-name #:ambiguous-name-candidates #:unresolved-designator
           #:*evaluation-entries* #:evaluation-entries #:evaluation-reach
           #:*function-home-tables* #:*extra-project-packages*))

(in-package #:code-graph)

;; sb-introspect symbols are read in this file's bodies, so the package
;; must exist at compile time; and the compiled fasl references them, so
;; it must be loaded at load time too. eval-when covers compile/load/
;; interpret — keeps both ASDF compilation and standalone (load …) working.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

(defparameter *package-prefix* "CL-XML-VOCABULARIES"
  "Only symbols whose home package name starts with this prefix are
   treated as project functions. Rebind to analyse a different system.")

(defparameter *library-homes-project-p* t
  "Whether the XPath function library's home packages (%FUNCTION-LIBRARY-HOMES:
   fn, math, map, array and each library REGISTER-FUNCTION-LIBRARY added)
   count as PROJECT packages beside those *PACKAGE-PREFIX* names — decision
   697 (internal record of 2026-11-21): the namespace registry names the homes outside the
   prefix, yet they are the engine's own code, so their functions get full
   nodes and are dead-code candidates like any project function. NIL gives
   the graph as it was before internal record of 2026-11-21 (a home function a bare node, or an
   external leaf); rebind it to NIL with *PACKAGE-PREFIX* to analyse another
   system.")

(defparameter *extra-project-packages* '()
  "Packages, by name (a string or a symbol, as FIND-PACKAGE takes it), whose
   functions are PROJECT functions beside those *PACKAGE-PREFIX* names —
   decision of 2026-12-08 (internal record of 2026-12-09): a tools/ file's package (\"CRAP\",
   \"LAND-FIX\", \"CORPUS-CACHE\", \"GATE-RESULTS\"), so CALLERS, IMPACT and
   REACHES answer for its functions after (BUILD), and a constant-name
   FIND-SYMBOL call into it is a :LATE-BOUND dispatch edge. A name no
   package has is skipped. NAMED, not counted from the loaded tools/ files:
   which tools an image loaded is an accident of the session (the gate loads
   dozens, a cold image none), and DEAD-CODE, the guards reading it and the
   ratchets would move with it; a list bound around (BUILD) is the same
   graph in every image that loaded the same code.")

(defvar *graph* nil
  "The most recently built RDF code graph. Populated by BUILD; the
substrate for CG:QUERY (arbitrary SPARQL) and the :rdf query backend.")

(defvar *pgraph* nil
  "The property-graph projection of the code graph (ADR-0001 canonical
substrate). Populated by BUILD alongside *GRAPH*; the substrate for the
default :pgraph query backend and the Neo4j differential oracle.")

(defparameter *query-backend* :pgraph
  "Which substrate answers callers/callees/reaches/impact/most-called/
dead-code: :pgraph (native traversal over *PGRAPH*, the ADR-canonical
default) or :rdf (SPARQL over *GRAPH*). CG:QUERY is always SPARQL. The
:rdf backend is retained as an independent witness for differential
testing (see tools/code-pgraph.lisp).")

;;; ── IRI scheme ─────────────────────────────────────────────────────
;;; Function: urn:clfn:<PACKAGE>:<NAME>
;;; Predicates: urn:clcg:calls, urn:clcg:in-package

(defparameter *calls-pred* "urn:clcg:calls")
(defparameter *in-package-pred* "urn:clcg:in-package")

;; The pgraph edge type + the node property layer carrying a function's
;; home package (its presence marks a node as a PROJECT function — used
;; by pgraph DEAD-CODE the way the in-package triple is used by SPARQL).
(defparameter *calls-edge* "calls")
(defparameter *package-layer* (g:property-layer :package))

;; Every pgraph edge carries its extraction method as a provenance
;; property layer: :xref here (compiler cross-reference — ground truth),
;; :mop when tgraph edges reach the pgraph, :source-scan for sm's,
;; :inferred reserved for edges deduced rather than observed. An edge
;; whose provenance you can't see is an edge you can't argue with; the
;; layer also survives the fact-log round-trip, so a deserialized graph
;; still knows where each edge came from.
(defparameter *provenance-layer* (g:property-layer :provenance))

;; An EXTERNAL callee — a dependency's function a project function calls
;; (CL-XML-XMLNS:REGISTER-NAMESPACE, CL-PPCRE:SCAN) — is a LEAF node: its
;; home package in the :external layer (urn:clcg:external-package in RDF),
;; its ASDF system in :system when its source lies under one, edges in
;; from project callers only and none out, so callers/impact answer it and
;; no traversal walks on into what the dependency itself calls (internal record of 2026-11-07).
(defparameter *external-layer* (g:property-layer :external))

(defparameter *system-layer* (g:property-layer :system))

(defparameter *external-pred* "urn:clcg:external-package")

(defparameter *system-pred* "urn:clcg:system")

(defun fn-iri (sym)
  (format nil "urn:clfn:~A:~A"
          (package-name (symbol-package sym))
          (symbol-name sym)))

(defun iri->short (iri)
  "Strip the urn:clfn: prefix for readable output."
  (let ((s (if (stringp iri) iri (princ-to-string iri))))
    (if (and (>= (length s) 9) (string= "urn:clfn:" s :end2 9))
        (subseq s 9) s)))

(defun starts-with (prefix s)
  (and (>= (length s) (length prefix))
       (string= prefix s :end2 (length prefix))))

(defun caller-node-name (cname)
  "Normalize an sb-introspect caller name to the symbol we node-ify.
   Ordinary function callers are symbols and pass through unchanged.

   Calls made inside a method body are attributed by the compiler to
   the method-function name — a cons like
   (SB-PCL::FAST-METHOD gf-name . qualifiers+specializers) — so we
   credit the call to the generic function GF-NAME rather than drop it.
   That drop was the pre-2026-07 blind spot: inline defgeneric :method
   bodies were invisible to callees/callers (e.g. fn:|abs|'s methods
   call xn:nan-p / xt:tv-value, but cg:callees said ∅). A (SETF accessor)
   name collapses to the accessor symbol; gf-name may itself be a
   (SETF x) name, so we recurse. Returns a symbol, or NIL when none can
   be extracted (anonymous lambdas etc.) — NIL callers drop as before."
  (cond
    ((symbolp cname) cname)
    ((and (consp cname) (eq (car cname) 'cl:setf) (symbolp (cadr cname)))
     (cadr cname))
    ((and (consp cname) (symbolp (car cname)) (consp (cdr cname))
          (search "METHOD" (symbol-name (car cname)) :test #'char-equal))
     (caller-node-name (cadr cname)))
    (t nil)))

(defun %extra-project-packages ()
  "The packages *EXTRA-PROJECT-PACKAGES* names that exist, without repeats."
  (remove-duplicates (remove nil (mapcar #'find-package *extra-project-packages*))))

;;; ── Harvest ────────────────────────────────────────────────────────

(defun project-packages ()
  "The packages whose functions are PROJECT functions: each whose name
   begins with *PACKAGE-PREFIX*, then, with *LIBRARY-HOMES-PROJECT-P*, the
   function library's homes the prefix does not name (decision of 2026-11-15), then
   each package *EXTRA-PROJECT-PACKAGES* names (decision of 2026-12-08)."
  (let* ((prefixed (remove-if-not (lambda (p) (starts-with *package-prefix* (package-name p)))
                                  (list-all-packages)))
         (homes (and *library-homes-project-p*
                     (remove-if (lambda (p) (member p prefixed)) (%function-library-homes)))))
    (append prefixed homes
            (remove-if (lambda (p) (or (member p prefixed) (member p homes)))
                       (%extra-project-packages)))))

(defun project-functions ()
  (let ((acc nil))
    (dolist (p (project-packages))
      (do-symbols (s p)
        (when (and (eq (symbol-package s) p)
                   (fboundp s)
                   (not (macro-function s))
                   (not (special-operator-p s)))
          (push s acc))))
    (remove-duplicates acc)))

(defun external-callees ()
  "Every non-project function some project function calls, by the
   compiler's xref: ONE pass over the image's code objects, reading each
   project caller's packed xref data — the data who-calls itself scans.
   Asking who-calls of every non-project function finds the same set but
   costs ~25 s, the harvest again (internal record of 2026-11-07 S0: 225 = 225). A callee in
   CL or an SB-* package never appears: SBCL records no xref for it."
  (let ((projects (project-packages)))
    (flet ((project-p (s)
             (and s (symbolp s) (symbol-package s) (member (symbol-package s) projects))))
      (let ((acc nil))
        (dolist (code (sb-vm:list-allocated-objects :all :type sb-vm:code-header-widetag))
          (dotimes (i (sb-kernel:code-n-entries code))
            (let* ((fun (sb-kernel:%code-entry-point code i))
                   (xrefs (sb-kernel:%simple-fun-xrefs fun)))
              (when (and xrefs (project-p (caller-node-name (sb-kernel:%simple-fun-name fun))))
                (sb-c:map-packed-xref-data
                 (lambda (kind name form-number)
                   (declare (ignore form-number))
                   (when (and (eq kind :calls) (symbolp name) (symbol-package name)
                              (not (project-p name)))
                     (pushnew name acc)))
                 xrefs)))))
        acc))))

(defun %system-dirs ()
  "Each loaded ASDF system's source directory as (DIR . NAME), deepest
   first, a shorter name first among systems sharing one (the primary
   system before its secondaries). Computed once per BUILD."
  (let ((acc nil))
    (dolist (name (asdf:already-loaded-systems))
      (let* ((dir (ignore-errors (asdf:system-source-directory name)))
             (d (and dir (ignore-errors (namestring (truename dir))))))
        (when d (push (cons d name) acc))))
    (sort acc (lambda (x y)
                (or (> (length (car x)) (length (car y)))
                    (and (= (length (car x)) (length (car y)))
                         (< (length (cdr x)) (length (cdr y)))))))))

(defun %system-of (sym dirs)
  "The ASDF system (of DIRS, from %SYSTEM-DIRS) holding SYM's function
   definition; failing that, its home package's: the first other function
   of that package whose own definition lies under a system. A generic
   function made implicitly by defmethod has no source of its own, and its
   methods' sources name whoever wrote them (cxml.asd defines a method on
   ASDF's COMPONENT-NAME), so the package is the better witness. NIL when
   neither is known (ASDF's own functions)."
  (flet ((own (s)
           (let* ((src (ignore-errors (sb-introspect:find-definition-source (fdefinition s))))
                  (path (and src (sb-introspect:definition-source-pathname src)))
                  (file (and path (ignore-errors (namestring (truename path))))))
             (and file (cdr (find-if (lambda (d) (starts-with (car d) file)) dirs))))))
    (or (own sym)
        (let ((p (symbol-package sym)))
          (do-symbols (s p)
            (when (and (eq (symbol-package s) p) (fboundp s) (not (macro-function s))
                       (not (special-operator-p s)))
              (let ((sys (own s)))
                (when sys (return sys)))))))))

;;; ── Registry edges ─────────────────────────────────────────────────
;;; who-calls sees a call the compiler compiled; it cannot see a FUNCALL or
;;; APPLY of a function looked up at run time by a NAME — the XPath function
;;; library (a namespace's home package is the table, the local name the
;;; key), the XQuery front end's action / printer / emitter tables, the
;;; hooks one system sets for another, a constant-name FIND-SYMBOL across
;;; systems. internal record of 2026-11-20 measured the cost (SUB-PIC, format-number's
;;; picture, in no static reach of EVALUATE-XPATH); internal record of 2026-11-20 enumerated
;;; the registries. After the who-calls harvest BUILD reads each registry
;;; declared in *REGISTRIES* IN THE IMAGE, as loading populated it, and adds
;;; an edge from each DISPATCHING function to each registered function:
;;; type "calls", provenance :registry and the registry's name in
;;; *REGISTRY-LAYER* (RDF: urn:clcg:registry-calls), so a registry edge is
;;; told apart from a compiler edge, and *EDGE-KINDS* asks for compiler
;;; edges alone. A registered ANONYMOUS function (most of the tables'
;;; entries are lambdas, whose own calls who-calls credits to nothing) is
;;; replaced by what it calls: the edges run from the dispatcher to its
;;; callees. A pair the compiler already joins gets no second edge.

(defparameter *registry-calls-pred* "urn:clcg:registry-calls")

(defparameter *registry-layer* (g:property-layer :registry)
  "The pgraph edge property naming the registry a :registry edge came
   from (its *REGISTRIES* row's name); NIL on a compiler edge.")

(defparameter *edge-kinds* :all
  "Which edges CALLERS, CALLEES, IMPACT, REACHES, MOST-CALLED and DEAD-CODE
   follow: :ALL (the default: the compiler's edges and the registry edges),
   or a list of provenances holding :XREF and not :REGISTRY — '(:XREF), the
   compiler's edges alone, the graph as it was before internal record of 2026-11-20. With :ALL,
   CALLERS / CALLEES / IMPACT / REACHES return as a SECOND value the entries
   of their answer that only a registry edge puts there.")

(defvar *registry-problems* '()
  "What the last BUILD could not resolve of *REGISTRIES*: a declared
   variable or dispatcher absent from the image (its system not loaded, or
   renamed), as strings. Not an error: a registry whose system is not
   loaded has no edges to give.")

(defparameter *registries*
  (flet ((table (kind variable &rest dispatchers)
           (list :kind kind :name variable :variable variable :dispatchers dispatchers)))
    (list*
     ;; THE FUNCTION LIBRARY: the fbound symbols of each function namespace's
     ;; home (FUNCTION-NAMESPACE-PACKAGE: fn, math, map, array, and each
     ;; library REGISTER-FUNCTION-LIBRARY added), applied by a static call,
     ;; a call site's memo, a named function reference and a function item
     (list :kind :function-library :name "function-library"
           :dispatchers '("CL-XML-VOCABULARIES/EVAL:EVAL-BUILTIN-CALL"
                          "CL-XML-VOCABULARIES/EVAL:EVAL-RESOLVED-CALL"
                          "CL-XML-VOCABULARIES/EVAL:APPLY-NAMED-FUNCTION"
                          "CL-XML-VOCABULARIES/EVAL:EVAL-NAMED-FN-REF"
                          "CL-XML-VOCABULARIES/EVAL:INVOKE-INLINE-FUNCTION"
                          "CL-XML-VOCABULARIES/FN:INVOKE-FUNCTION-ITEM"
                          "CL-XML-VOCABULARIES/FN:COERCE-TO-XPATH-FUNCTION"))
     ;; A CONSTANT-NAME LATE-BOUND CALL, (funcall (find-symbol "NAME"
     ;; "PACKAGE") ...): one key per site, read from each function's own
     ;; code constants, so it needs no dispatcher declared
     (list :kind :late-bound :name "late-bound")
     ;; THE DOORS (internal record of 2026-11-25): a dependency's call into the project — a
     ;; function it holds encapsulated (SB-INT:ENCAPSULATE), a hook of its
     ;; own holding a project function, a method on its generic function —
     ;; and the dependency's own calls from what the project calls down to
     ;; it, read from the image; no dispatcher declared (%DOOR-PAIRS)
     (list :kind :door :name "doors")
     (mapcar
      (lambda (row)
        (if (eq (first row) :hook-binding)
            (list :kind :hook-binding :name "hook-bindings")
            (apply #'table row)))
      '(;; TABLES: a hash table or list whose entries are functions
        (:table "CL-XML-VOCABULARIES/XQUERY:*ACTIONS*" "CL-XML-VOCABULARIES/XQUERY:TRANSFORM")
        (:table "CL-XML-VOCABULARIES/XQUERYX:*CLAUSES*" "CL-XML-VOCABULARIES/XQUERYX:XL")
        (:table "CL-XML-VOCABULARIES/XQUERYX:*EMITTERS*" "CL-XML-VOCABULARIES/XQUERYX:EMIT-EXPR")
        (:table "CL-XML-VOCABULARIES/XQUERY:*PRINTERS*" "CL-XML-VOCABULARIES/XQUERY:PRINT-EXPR")
        (:table "CL-XML-VOCABULARIES/XSLT:*SA-RULES*" "CL-XML-VOCABULARIES/XSLT:SA-INSTRUCTION")
        ;; PRODUCTION-ENTRY packs the override into the entry MATCH-PRODUCTION calls
        (:table "CL-XML-VOCABULARIES/XQUERY:*OVERRIDES*" "CL-XML-VOCABULARIES/XQUERY:MATCH-PRODUCTION")
        (:table "CL-XML-VOCABULARIES/XSLT:+OUTPUT-SPEC-ATTRIBUTE-ACCESSORS+"
         "CL-XML-VOCABULARIES/XSLT:OVERRIDE-OUTPUT-SPEC")
        (:table "CL-XML-VOCABULARIES/EVAL:*IR-EXTENSION-FORMS*"
         "CL-XML-VOCABULARIES/EVAL:EVAL-XPATH-IR" "CL-XML-VOCABULARIES/EVAL:EVAL-AXIS-HEAD-FORM")
        (:table "CL-XML-VOCABULARIES/EVAL:+SPECIAL-USAGE-HANDLERS+" "CL-XML-VOCABULARIES/EVAL:%APPLY-USAGE-ROW")
        (:table "CL-XML-VOCABULARIES/RELAXNG:*PATTERN-PARSERS*" "CL-XML-VOCABULARIES/RELAXNG:PARSE-PATTERN")
        (:table "CL-XML-VOCABULARIES/RDF:*OWL-RL-RULES*" "CL-XML-VOCABULARIES/RDF:OWL-RL-SATURATION-PASS")
        (:table "CL-XML-VOCABULARIES/EVAL:+CAST-LEXICAL-TESTS+" "CL-XML-VOCABULARIES/EVAL:CAST-LEXICAL-VALID-P")
        (:table "CL-XML-VOCABULARIES/XQUERYX:+XQX-NAME-SHAPES+" "CL-XML-VOCABULARIES/XQUERYX:%BINDER-NAMES")
        (:table "CL-XML-VOCABULARIES/EVAL:*DECLARED-FUNCTION-PROVIDERS*"
         "CL-XML-VOCABULARIES/EVAL:RESOLVE-DECLARED-FUNCTION-ITEM"
         "CL-XML-VOCABULARIES/EVAL:DECLARED-FUNCTION-PARAMETERS"
         "CL-XML-VOCABULARIES/EVAL:RESOLVE-DECLARED-FUNCTION")
        (:table "CL-XML-VOCABULARIES/EVAL:*EXTENSION-FUNCTION-PROVIDERS*"
         "CL-XML-VOCABULARIES/EVAL:RESOLVE-DECLARED-FUNCTION-ITEM"
         "CL-XML-VOCABULARIES/EVAL:DECLARED-FUNCTION-PARAMETERS"
         "CL-XML-VOCABULARIES/EVAL:RESOLVE-EXTENSION-FUNCTION")
        (:table "CL-XML-VOCABULARIES/XQUERY:+XML-PRODUCTION-MATCHERS+" "CL-XML-VOCABULARIES/XQUERY:MATCH-XML-PRODUCTION")
        (:table "CL-XML-VOCABULARIES/EVAL:*LITERAL-PREDICATES*"
         "CL-XML-VOCABULARIES/EVAL:LITERAL-LEX" "CL-XML-VOCABULARIES/EVAL:LITERAL-SHAPED-P")
        (:table "CL-XML-VOCABULARIES/FN:*TEXT-FRAGMENT-INTERPRETERS*" "CL-XML-VOCABULARIES/FN:TEXT-FRAGMENT")
        (:table "CL-XML-VOCABULARIES/XQUERY:*QUERY-EXTENSIONS*" "CL-XML-VOCABULARIES/XQUERY:EVAL-S-XQUERY")
        (:table "CL-XML-VOCABULARIES/XQUERY:*DECLARATION-ANNOTATION-READERS*"
         "CL-XML-VOCABULARIES/XQUERY:DECLARATION-ANNOTATION-IRS")
        (:table "CL-XML-VOCABULARIES/XQUERY:*PROLOG-DECLARATION-READERS*" "CL-XML-VOCABULARIES/XQUERY:WALK-PROLOG-OTHER")
        (:table "CL-XML-VOCABULARIES/TEXT:+HEDDLE-UNICODE-ENCAPSULATIONS+" "CL-XML-VOCABULARIES/TEXT:INSTALL-HEDDLE-UNICODE")
        (:table "CL-XML-VOCABULARIES/EVAL:*OCTET-INPUT-FUNCTIONS*" "CL-XML-VOCABULARIES/EVAL:EVAL-RESOLVED-CALL")
        (:table "CL-XML-VOCABULARIES/EVAL:+IR-BINDERS+" "CL-XML-VOCABULARIES/EVAL:IR-FIRST-UNRESOLVED-NAME")
        ;; rule tables applied through an accessor that returns the entry
        (:table "CL-XML-VOCABULARIES/XQUERY:+XQUF-CATEGORY-RULES+" "CL-XML-VOCABULARIES/XQUERY:XQUF-CATEGORY")
        (:table "CL-XML-VOCABULARIES/EVAL:+STATIC-TYPE-HEAD-RULES+" "CL-XML-VOCABULARIES/EVAL:STATIC-TYPE-OF")
        (:table "CL-XML-VOCABULARIES/EVAL:+STATIC-TYPE-CATEGORY-RULES+" "CL-XML-VOCABULARIES/EVAL:STATIC-TYPE-OF")
        (:table "CL-XML-VOCABULARIES/EVAL:+STREAM-TYPE-HEAD-RULES+" "CL-XML-VOCABULARIES/EVAL:STREAM-TYPE-OF")
        (:table "CL-XML-VOCABULARIES/EVAL:+STREAM-TYPE-CATEGORY-RULES+" "CL-XML-VOCABULARIES/EVAL:STREAM-TYPE-OF")
        (:table "CL-XML-VOCABULARIES/TYPING-KERNEL:+OCCURRENCE-LAWS+" "CL-XML-VOCABULARIES/TYPING-KERNEL:OCC-LAW-VIOLATIONS")
        (:table "CL-XML-VOCABULARIES/TYPING-KERNEL:+SEQUENCE-TYPE-LAWS+" "CL-XML-VOCABULARIES/TYPING-KERNEL:SEQ-LAW-VIOLATIONS")
        (:table "CL-XML-VOCABULARIES/TYPING-KERNEL:+LATTICE-LAWS+" "CL-XML-VOCABULARIES/TYPING-KERNEL:LATTICE-LAW-VIOLATIONS")
        ;; HOOKS: a variable one system sets so another can call it
        (:hook "CL-XML-VOCABULARIES/FN:*XSD-VALIDATION-HOOK*"
         "CL-XML-VOCABULARIES/FN:%DOCUMENT-WITH-OPTIONS" "CL-XML-VOCABULARIES/FN:%XSD-VALIDATED")
        (:hook "CL-XML-VOCABULARIES/FN:*XINCLUDE-HOOK*" "CL-XML-VOCABULARIES/FN:%EXPAND-XINCLUDE")
        (:hook "CL-XML-VOCABULARIES/FN:*FUNCTION-INVOKE-HOOK*" "CL-XML-VOCABULARIES/FN:INVOKE-FUNCTION-ITEM")
        (:hook "CL-XML-VOCABULARIES/FN:*ATTRIBUTE-ID-KIND-FN*"
         "CL-XML-VOCABULARIES/FN:%ELEMENT-IS-IDREFS-P" "CL-XML-VOCABULARIES/FN:%NODE-ID-KIND"
         "CL-XML-VOCABULARIES/FN:%SCHEMA-ID-ATTRIBUTE-VALUES" "fn:idref")
        (:hook "CL-XML-VOCABULARIES/FN:*FUNCTION-LOOKUP-HOOK*" "fn:function-lookup")
        ;; the same lookup, through fn:function-available (its funcall is of a
        ;; lexical copy of the hook, which no hook-binding census reads)
        (:hook "CL-XML-VOCABULARIES/FN:*NAMED-FUNCTION-LOOKUP*" "fn:function-available")
        (:hook "CL-XML-VOCABULARIES/FN:*SERIALIZE-HOOK*" "fn:serialize")
        (:hook "CL-XML-VOCABULARIES/FN:*ANALYZE-STRING-RESULT-ANNOTATOR*" "fn:analyze-string")
        (:hook "CL-XML-VOCABULARIES/FN:*JSON-TO-XML-VALIDATOR*" "fn:json-to-xml")
        (:hook "CL-XML-VOCABULARIES/FN:*FUNCTION-ITEM-SCOPE*" "CL-XML-VOCABULARIES/FN:XPATH-FUNCTION-ITEM")
        (:hook "CL-XML-VOCABULARIES/EVAL:*CIVIL-TIMEZONE-RESOLVER*" "fn:civil-timezone")
        (:hook "CL-XML-VOCABULARIES/XDM-MAP:*MAP-KEY-HASH*" "CL-XML-VOCABULARIES/XDM-MAP:KEY-HASH")
        (:hook "CL-XML-VOCABULARIES/XDM-MAP:*MAP-KEY-TEST*"
         "CL-XML-VOCABULARIES/EVAL:REFUSE-ABSENT-RECORD-FIELD" "CL-XML-VOCABULARIES/EVAL:JNODE-TYPE-SUBTYPE-P"
         "CL-XML-VOCABULARIES/EVAL:JNODE-TYPE-MATCHES-P" "CL-XML-VOCABULARIES/EVAL:%CAST-RECORD-PRODUCT"
         "CL-XML-VOCABULARIES/EVAL:%COERCE-MAP-TO-SIMPLE-RECORD" "CL-XML-VOCABULARIES/XDM-MAP:SAME-KEY")
        (:hook "CL-XML-VOCABULARIES/DOM:*KIND-TEST-ANNOTATION-DERIVES-FROM-P*"
         "CL-XML-VOCABULARIES/DOM:%KIND-TEST-TYPE-OK-P" "CL-XML-VOCABULARIES/DOM:SCHEMA-DECLARED-TYPE-OK-P")
        (:hook "CL-XML-VOCABULARIES/DOM:*ANNOTATION-CONTENT-VARIETY-HOOK*" "CL-XML-VOCABULARIES/DOM:ELEMENT-CONTENT-VARIETY")
        (:hook "CL-XML-VOCABULARIES/DOM:*SCHEMA-DECLARATION-TYPE-FN*" "CL-XML-VOCABULARIES/DOM:SCHEMA-DECLARED-TYPE-OK-P")
        (:hook "CL-XML-VOCABULARIES/DOM:*ANNOTATION-VALUE-PARSER*"
         "CL-XML-VOCABULARIES/EVAL:%LIST-OR-UNION-TYPED-ATOMS" "CL-XML-VOCABULARIES/DOM:ANNOTATION-TYPED-VALUE")
        (:hook "CL-XML-VOCABULARIES/DOM:*ANNOTATION-ID-KIND-HOOK*" "CL-XML-VOCABULARIES/DOM:ANNOTATION-ID-KIND")
        (:hook "CL-XML-VOCABULARIES/DOM:*DEFAULT-ATTRIBUTE-MATERIALIZER*"
         "CL-XML-VOCABULARIES/DOM:SLICE-MATCHING-ATTRIBUTES" "CL-XML-VOCABULARIES/DOM:ATTRIBUTES")
        (:hook "CL-XML-VOCABULARIES/DOM:*SUBSTITUTION-GROUP-HEADS-FN*" "CL-XML-VOCABULARIES/DOM:%SCHEMA-KIND-TEST-NAME-MATCHES-P")
        (:hook "CL-XML-VOCABULARIES/XSD:*TYPE-ALTERNATIVE-TEST-FN*" "CL-XML-VOCABULARIES/XSD:SELECTED-ALTERNATIVE-TYPE")
        ;; decision of 2026-12-06: the two by-name hooks no row read (the source census
        ;; misses a top-level SETF install and a |lower-case| dispatcher), so
        ;; their dispatch sites stood among UNDECLARED-DISPATCH-SITES, no edge
        (:hook "CL-XML-VOCABULARIES/XSD:*ASSERTION-TEST-FN*"
         "CL-XML-VOCABULARIES/XSD:SIMPLE-ASSERTION-VIOLATED" "CL-XML-VOCABULARIES/XSD:NOTE-TYPE-ASSERTIONS")
        (:hook "CL-XML-VOCABULARIES/FN:*PARTIAL-ARGUMENT-HOOK*" "fn:partial-apply")
        (:hook "CL-XML-VOCABULARIES/TYPES:*EBV-EXTENSION*"
         "CL-XML-VOCABULARIES/TYPES:XPATH-EFFECTIVE-BOOLEAN-VALUE" "CL-XML-VOCABULARIES/TYPES:%EBV-UNKNOWN-SHAPE")
        (:hook "CL-XML-VOCABULARIES/TYPES:*EBV-NODE-PREDICATE*" "CL-XML-VOCABULARIES/TYPES:EBV-NODE-P")
        (:hook "CL-XML-VOCABULARIES/TYPES:*SCHEMA-TYPE-LABELLER*" "CL-XML-VOCABULARIES/TYPES:SCHEMA-TYPE-PRINT-LABEL")
        (:hook "CL-XML-VOCABULARIES/TYPES:*EBV-SEQUENCE-VIEW*" "CL-XML-VOCABULARIES/TYPES:%EBV-CARRIER")
        (:hook "CL-XML-VOCABULARIES/XNUM:*TYPED-VALUE-UNWRAPPER*" "CL-XML-VOCABULARIES/XNUM:XNUM-UNWRAP")
        (:hook "CL-XML-VOCABULARIES/XNUM:*PARSE-XNUM-IMPLEMENTATION*" "CL-XML-VOCABULARIES/XNUM:PARSE-XNUM")
        (:hook "CL-XML-VOCABULARIES/COLLATION:*RELATIVE-COLLATION-BASE*" "CL-XML-VOCABULARIES/COLLATION:RESOLVE-COLLATION")
        (:hook "CL-XML-VOCABULARIES/EVAL:*STREAM-USER-FUNCTION-PARAM-TYPES*" "CL-XML-VOCABULARIES/EVAL:%NAMED-FN-REF-PARAM-TYPES")
        (:hook "CL-XML-VOCABULARIES/EVAL:*XSL-ORIGINAL-RESOLVER*" "CL-XML-VOCABULARIES/EVAL:RESOLVE-XSL-FUNCTION")
        (:hook "CL-XML-VOCABULARIES/EVAL:*XSL-DYNAMIC-FUNCTION-FILTER*"
         "CL-XML-VOCABULARIES/EVAL:%RESOLVE-XSL-FUNCTION-DYNAMICALLY")
        (:hook "CL-XML-VOCABULARIES/XSLT:*STREAM-USER-FUNCTION-RULE-HOOK*"
         "CL-XML-VOCABULARIES/XSLT:%STREAM-MAP-OPERAND-TYPE" "CL-XML-VOCABULARIES/XSLT:%STREAM-CLASSIFY-1")
        (:hook "CL-XML-VOCABULARIES/EVAL:*XSD-TYPE-PREDICATES*"
         "CL-XML-VOCABULARIES/EVAL:%TYPED-ATOMIC-CARRIER" "CL-XML-VOCABULARIES/EVAL:COERCE-TYPED-ATOMIC-ARG")
        ;; HOOK BINDINGS (decision of 2026-11-15): the hooks whose global value is NIL,
        ;; bound only while a transform or query runs — their targets read
        ;; from SOURCE (%HOOK-BINDING-TABLE). LAST: reading it loads the Code
        ;; DOM, after every other row has read the image
        (:hook-binding)))))
  "THE REGISTRIES, declared here and nowhere else (internal record of 2026-11-20): each a plist
   (:KIND K :NAME N :VARIABLE V :DISPATCHERS (D ...)). KIND is
   :FUNCTION-LIBRARY (the function namespace homes' fbound symbols),
   :LATE-BOUND (constant-name FIND-SYMBOL calls, read from code constants),
   :DOOR (a dependency's calls into the project and its own calls down to
   them, read from the image: %DOOR-PAIRS; internal record of 2026-11-25),
   :TABLE or :HOOK (the function entries V's value holds, to three levels:
   a hash table's keys and values, a list's elements), :HOOK-BINDING (no
   V or D: each hook a dispatch site FUNCALLs that no other row covers,
   its dispatchers those sites' forms, its targets what src/ binds it to —
   read by code-query, %HOOK-BINDING-TABLE; internal record of 2026-11-21). Each D is the
   function that FUNCALLs or APPLYs the looked-up entry, written PKG:NAME
   (`fn:NAME' for a function of the fn home). Declared HERE rather than
   beside each registry in src/ because the declaration is about the graph,
   not the engine: src/ does not load code-tools, a declaration there
   would be a form the engine carries for a dev tool, and one table is one
   place to read what the graph adds. The rows were found by internal record of 2026-11-20's
   census (internal record of 2026-11-20/s1-registries.txt); a FUNCALL-of-lookup site whose
   form no row names is reported by UNDECLARED-DISPATCH-SITES, not
   skipped.")

(defun %function-namespace-home (prefix)
  "The home package of the standard function namespace PREFIX (fn, math,
   map, array) by the engine's own doors, or NIL without the engine."
  (let ((dom (find-package "CL-XML-VOCABULARIES/DOM"))
        (engine (find-package "CL-XML-VOCABULARIES/EVAL")))
    (when (and dom engine)
      (let ((rows (find-symbol "STANDARD-NAMESPACES" dom))
            (home (find-symbol "FUNCTION-NAMESPACE-PACKAGE" engine)))
        (when (and rows home (fboundp rows) (fboundp home))
          (let ((uri (cdr (assoc prefix (funcall rows :functions) :test #'string=))))
            (and uri (ignore-errors (funcall home uri)))))))))

(defun %designated (designator)
  "The symbol PKG:NAME designates (PKG a package name or nickname, NAME
   read as written), or NIL when either is absent from the image. A PKG
   that is a standard function namespace's prefix (fn, math, map, array)
   names that namespace's home, as the namespace registry has it — the
   homes' package names are the registry's to choose (internal record of 2026-11-20)."
  (let* ((colon (position #\: designator))
         (prefix (and colon (subseq designator 0 colon)))
         (pkg (and prefix (or (find-package prefix) (%function-namespace-home prefix)))))
    (and pkg (find-symbol (subseq designator (1+ colon)) pkg))))

(defun %engine-function (designator)
  "The engine function DESIGNATOR names when it is loaded, else NIL —
   code-graph reads the engine's own doors at run time, never at compile
   time, so it loads (and answers) in an image without the engine."
  (let ((s (%designated designator)))
    (and s (fboundp s) (fdefinition s))))

(defparameter *function-home-tables* '("CL-XML-VOCABULARIES/SPARQL:+SPARQL-NAMESPACE-PACKAGES+")
  "Prefix tables, (PREFIX . PACKAGE) rows, whose packages hold functions the
   function library's dispatchers apply beside the namespace registry's
   homes: SPARQL's FILTER and BIND are XPath, and call the SPARQL builtins
   (com.afluentlife.sparql-fn, no namespace's home: it has no URI) through
   the engine's own call, by BUILD-SPARQL-XPATH-ENV's table. Without it
   BNODE, *BNODE-NAMED-CACHE*'s writer, was in no entry's reach, SPARQL's
   included (internal record of 2026-11-25).")

(defun %function-library-homes ()
  "The packages the XPath function library is keyed by: the home of each
   standard function namespace (DOM:STANDARD-NAMESPACES :functions) and of
   each library REGISTER-FUNCTION-LIBRARY added, as the engine's own door
   FUNCTION-NAMESPACE-PACKAGE finds them — and each package a prefix table
   of *FUNCTION-HOME-TABLES* holds (internal record of 2026-11-25)."
  (let ((rows (%engine-function "CL-XML-VOCABULARIES/DOM:STANDARD-NAMESPACES"))
        (home (%engine-function "CL-XML-VOCABULARIES/EVAL:FUNCTION-NAMESPACE-PACKAGE"))
        (libs (%designated "CL-XML-VOCABULARIES/EVAL:*FUNCTION-LIBRARIES*")))
    (when (and rows home)
      (remove-duplicates
       (append
        (remove nil (mapcar (lambda (uri) (ignore-errors (funcall home uri)))
                            (append (mapcar #'cdr (funcall rows :functions))
                                    (and libs (boundp libs)
                                         (mapcar (lambda (lib) (getf lib :uri)) (symbol-value libs))))))
        (loop for designator in *function-home-tables*
              for table = (%designated designator)
              when (and table (boundp table) (listp (symbol-value table)))
                append (loop for row in (symbol-value table)
                             for p = (if (consp row) (cdr row) row)
                             when (packagep p) collect p)))))))

(defun %callable-symbol-p (s)
  "S names a function a registry could hold: fbound, not a macro or a
   special operator, not a keyword, and homed outside COMMON-LISP."
  (and (symbolp s) s (not (keywordp s)) (symbol-package s)
       (not (eq (symbol-package s) (find-package "COMMON-LISP")))
       (fboundp s) (not (macro-function s)) (not (special-operator-p s))))

(defun %value-entries (value)
  "The function entries VALUE holds, to three levels: VALUE itself (a
   hook), a hash table's keys and values, a list's or vector's elements, a
   dotted pair's cdr — each a function object or a %CALLABLE-SYMBOL-P."
  (let ((acc '()) (seen (make-hash-table :test 'eq)))
    (labels ((walk (x depth)
               (cond ((or (functionp x) (%callable-symbol-p x)) (pushnew x acc))
                     ((or (>= depth 3) (gethash x seen)))
                     ((hash-table-p x)
                      (setf (gethash x seen) t)
                      (maphash (lambda (k v) (walk k (1+ depth)) (walk v (1+ depth))) x))
                     ((consp x)
                      (setf (gethash x seen) t)
                      (loop for tail on x
                            do (walk (car tail) (1+ depth))
                               (unless (listp (cdr tail)) (walk (cdr tail) (1+ depth)))))
                     ((and (vectorp x) (not (stringp x)))
                      (setf (gethash x seen) t)
                      (loop for e across x do (walk e (1+ depth)))))))
      (walk value 0))
    acc))

(defun %xref-callees (fun)
  "The symbols a compiled function FUN calls, by its own packed xref data
   (the data who-calls scans)."
  (let ((acc '()) (xrefs (ignore-errors (sb-kernel:%simple-fun-xrefs fun))))
    (when xrefs
      (sb-c:map-packed-xref-data
       (lambda (kind name form-number)
         (declare (ignore form-number))
         (when (and (eq kind :calls) (symbolp name) (symbol-package name))
           (pushnew name acc)))
       xrefs))
    acc))

(defun %entry-targets (entry)
  "The symbols a registered ENTRY stands for in the graph: a symbol
   itself; a function object's own name when it names a function (a
   method's to its generic function, as CALLER-NODE-NAME credits it); else
   — an anonymous lambda, or a closure over one — the functions its code
   calls, so the dispatcher's edges reach what the lambda would have."
  (cond
    ((symbolp entry) (list entry))
    ((typep entry 'generic-function)
     (let ((name (ignore-errors (sb-mop:generic-function-name entry))))
       (and (symbolp name) name (list name))))
    (t
     (let* ((fun (typecase entry
                   (sb-kernel:closure (sb-kernel:%closure-fun entry))
                   (sb-kernel:simple-fun entry)))
            (sym (and fun (caller-node-name (sb-kernel:%simple-fun-name fun)))))
       (cond ((null fun) nil)
             ((and sym (symbol-package sym) (fboundp sym)) (list sym))
             (t (%xref-callees fun)))))))

(defun %late-bound-pairs (graph-symbol-p)
  "(CALLER . TARGET) for each constant-name late-bound call: a function
   whose code holds a string constant S and a package P — SBCL's
   (NAME . cache) cell for a package that did not exist when the code
   compiled (eval.lisp and fn/ naming XSLT's), a string naming one, or a
   package constant (SBCL folds the literal package name of (find-symbol \"S\" \"P\") into the
   package) with (FIND-SYMBOL S P) a function — or, when the function
   calls EQNAME:FN-HOME, S naming a function of the fn home. CALLER is each
   entry point of the code object that GRAPH-SYMBOL-P accepts; one pass
   over the image's code objects, as EXTERNAL-CALLEES."
  (let ((acc '())
        (fn-home (%designated "CL-XML-VOCABULARIES/EQNAME:FN-HOME")))
    (dolist (code (sb-vm:list-allocated-objects :all :type sb-vm:code-header-widetag))
      (let ((strings '()) (packages '()))
        (loop for i from sb-vm:code-constants-offset below (sb-kernel:code-header-words code)
              for c = (sb-kernel:code-header-ref code i)
              do (cond ((stringp c)
                        (push c strings)
                        (let ((p (find-package c))) (when p (pushnew p packages))))
                       ;; a package the compiling image did not yet have is
                       ;; kept as SBCL's lookup cache, (NAME . #(...)) —
                       ;; eval.lisp and fn/ naming XSLT's
                       ((and (consp c) (stringp (car c)))
                        (let ((p (find-package (car c)))) (when p (pushnew p packages))))
                       ((packagep c) (pushnew c packages))))
        (when strings
          (dotimes (i (sb-kernel:code-n-entries code))
            (let* ((fun (sb-kernel:%code-entry-point code i))
                   (caller (caller-node-name (sb-kernel:%simple-fun-name fun))))
              (when (and caller (funcall graph-symbol-p caller))
                (let ((homes (if (and fn-home (fboundp fn-home)
                                      (member fn-home (%xref-callees fun)))
                                 (cons (funcall fn-home) packages)
                                 packages)))
                  (dolist (p homes)
                    (dolist (s strings)
                      (let ((target (find-symbol s p)))
                        (when (and (%callable-symbol-p target) (not (eq target caller)))
                          (pushnew (cons caller target) acc :test #'equal))))))))))))
    acc))

(defvar *dependency-callers* '()
  "The dependency functions the last BUILD found calling project code by the
   compiler's edges — a method the project defines on a dependency's
   generic function is credited to it (CALLER-NODE-NAME): door starts for
   %DOOR-PAIRS.")

(defparameter *door-excluded-packages*
  '("CODE-GRAPH" "TYPE-GRAPH" "SOURCE-MAP" "FILE-GRAPH" "ABSTRACTION-LEDGER" "ERROR-AUDIT")
  "The packages of the cl-xml-vocabularies/code-tools system's own files
   (cl-xml-vocabularies-tools.asd): no door path starts at a function homed
   in one (decision of 2026-11-25). The code graph's queries call engine functions,
   so they are dependency callers by the compiler's edges, and the walk up
   their callers made 30 :DOOR edges between the tool's own functions
   (internal record of 2026-11-25 F3, internal record of 2026-11-25 S1) — a tool in the image, which no evaluation
   enters, not a dependency the engine calls into.")

(defvar *door-starts* '()
  "The dependency functions the last BUILD's :DOOR row walked from
   (%DOOR-PAIRS): read by the code-graph-roots label, which pins that none
   is homed in *DOOR-EXCLUDED-PACKAGES*.")

(defun %implementation-package-p (package)
  "PACKAGE is Common Lisp's, the keyword package or SBCL's own: no door is
   followed through it (PRINT-OBJECT's methods are called by the printer,
   not by a dependency the project enters)."
  (let ((name (package-name package)))
    (or (string= name "COMMON-LISP") (string= name "KEYWORD") (starts-with "SB-" name))))

(defun %encapsulation-targets (fun graph-symbol-p)
  "The graph's functions an encapsulation FUN (a definition SB-INT:ENCAPSULATE
   made) hands its call to: each named function among its closure values,
   three closures deep — the wrapper W a (LAMBDA (ORIGINAL &REST ARGS)
   (APPLY W ORIGINAL ARGS)) closes over — but the definition encapsulated.
   NIL for a function no encapsulation made."
  (let ((info (ignore-errors (sb-impl::encapsulation-info fun))) (acc '()))
    (when info
      (let ((original (sb-impl::encapsulation-info-definition info)))
        (labels ((walk (x depth)
                   (cond ((or (eq x original) (> depth 3)))
                         ((typep x 'sb-kernel:closure)
                          (let ((name (caller-node-name (sb-kernel:%simple-fun-name (sb-kernel:%closure-fun x)))))
                            (when (and name (symbol-package name) (funcall graph-symbol-p name))
                              (pushnew name acc)))
                          (sb-kernel:do-closure-values (v x) (walk v (1+ depth))))
                         ((functionp x)
                          (dolist (s (%entry-targets x))
                            (when (funcall graph-symbol-p s) (pushnew s acc)))))))
          (walk fun 0))))
    acc))

(defun %encapsulation-pairs (graph-symbol-p)
  "(ENCAPSULATED TARGET . \"door: encapsulation\") for each function of the
   image an encapsulation wraps whose wrapper is a graph function: the
   encapsulated function's every call runs the wrapper (the heddle seam's
   CHAR-PROPERTY-TEST and CONTEXT-CHARSETS). SYMBOL-FUNCTION, not
   FDEFINITION: it is the outermost wrapper on every SBCL of the window,
   while FDEFINITION gave the unwrapped function before 2.6.6 (internal record of 2026-12-08,
   internal record of 2026-12-08; decision of 2026-12-08). Only symbols are iterated, so the two name
   the same thing."
  (let ((acc '()))
    (do-all-symbols (s acc)
      (when (and (fboundp s) (not (macro-function s)) (not (special-operator-p s)))
        (dolist (target (%encapsulation-targets (symbol-function s) graph-symbol-p))
          (unless (eq target s)
            (pushnew (list* s target "door: encapsulation") acc :test #'equal)))))))

(defun %dependency-hook-pairs (graph-symbol-p)
  "(READER TARGET . \"door: hook\") for each special of a dependency (homed in
   no graph package and no implementation package) whose global value is a
   graph function, or names one: each function whose code reads the special
   (SB-INTROSPECT:WHO-REFERENCES) calls what it holds — heddle's
   *XPATH-WORD-TEST* and *CASE-FOLD-PROVIDER*, set by the seam. A project
   hook is *REGISTRIES*' :HOOK row's, not this."
  (let ((acc '()))
    (dolist (p (list-all-packages) acc)
      (unless (%implementation-package-p p)
        (do-symbols (s p)
          (when (and (eq (symbol-package s) p) (boundp s) (not (constantp s))
                     (not (funcall graph-symbol-p s)))
            (let* ((v (symbol-value s))
                   (targets (and (or (functionp v) (%callable-symbol-p v))
                                 (remove-if-not graph-symbol-p (%entry-targets v)))))
              (when targets
                (dolist (r (ignore-errors (sb-introspect:who-references s)))
                  (let ((reader (caller-node-name (car r))))
                    (when (and reader (symbol-package reader))
                      (dolist (target targets)
                        (pushnew (list* reader target "door: hook") acc :test #'equal)))))))))))))

(defun %door-path-pairs (starts graph-symbol-p)
  "(CALLER CALLEE . \"door: dependency path\") for each call on the way into a
   door: the callers of each dependency function of STARTS (by
   SB-INTROSPECT:WHO-CALLS) in its own package, transitively, and each graph
   function that calls one of them — by the compiler (BUILD has that edge
   already) or by a constant-name FIND-SYMBOL (%LATE-BOUND-PAIRS, whose
   dependency targets BUILD otherwise drops: fn/regex.lisp reaches heddle
   so). Edges out of a dependency's function are added only here, on a path
   to a door; elsewhere it stays a leaf."
  (let ((acc '()) (on-path (make-hash-table :test 'eq)) (queue (remove-duplicates starts)))
    (dolist (s queue) (setf (gethash s on-path) t))
    (loop while queue
          do (let* ((callee (pop queue)) (home (symbol-package callee)))
               (dolist (c (ignore-errors (sb-introspect:who-calls callee)))
                 (let ((caller (caller-node-name (car c))))
                   (when (and caller (symbol-package caller) (not (eq caller callee)))
                     (cond ((funcall graph-symbol-p caller)
                            (pushnew (list* caller callee "door: dependency path") acc :test #'equal))
                           ((eq (symbol-package caller) home)
                            (pushnew (list* caller callee "door: dependency path") acc :test #'equal)
                            (unless (gethash caller on-path)
                              (setf (gethash caller on-path) t)
                              (push caller queue)))))))))
    (dolist (pair (%late-bound-pairs graph-symbol-p) acc)
      (when (gethash (cdr pair) on-path)
        (pushnew (list* (car pair) (cdr pair) "door: dependency path") acc :test #'equal)))))

(defun %door-pairs (graph-symbol-p)
  "The :DOOR row's edges (internal record of 2026-11-25, decision of 2026-11-24): the encapsulations and
   the dependency hooks, each an edge from the dependency's function to the
   graph's; then the paths into every door a dependency function is the
   start of — those two kinds' and *DEPENDENCY-CALLERS*' — so a writer
   reached only through a door is reached from the entries that call the
   dependency. No start is homed in *DOOR-EXCLUDED-PACKAGES* (decision
   880); the starts are left in *DOOR-STARTS*."
  (let* ((encapsulations (%encapsulation-pairs graph-symbol-p))
         (hooks (%dependency-hook-pairs graph-symbol-p))
         (starts (remove-if (lambda (s)
                              (or (funcall graph-symbol-p s)
                                  (member (package-name (symbol-package s)) *door-excluded-packages*
                                          :test #'string=)))
                            (append (mapcar #'car encapsulations) (mapcar #'car hooks)
                                    *dependency-callers*))))
    (setf *door-starts* (remove-duplicates starts))
    (append encapsulations hooks (%door-path-pairs starts graph-symbol-p))))

(defun %registry-pairs (row graph-symbol-p)
  "(DISPATCHER . TARGET) for each edge ROW (a *REGISTRIES* row) adds, read
   from the image now — or (DISPATCHER TARGET . REGISTRY) when the edge
   names a registry of its own (a :HOOK-BINDING edge its variable). A
   designator the image does not hold is pushed onto *REGISTRY-PROBLEMS*
   and contributes nothing."
  (flet ((resolve (designator)
           (let ((s (%designated designator)))
             (or s (progn (push (format nil "~a: ~a is not in the image" (getf row :name) designator)
                                *registry-problems*)
                          nil)))))
    (ecase (getf row :kind)
      (:late-bound (%late-bound-pairs graph-symbol-p))
      (:door (%door-pairs graph-symbol-p))
      (:hook-binding (%hook-binding-pairs row))
      ((:function-library :table :hook)
       (let* ((dispatchers (remove-if-not (lambda (s) (and s (fboundp s)))
                                          (mapcar #'resolve (getf row :dispatchers))))
              (entries (if (eq (getf row :kind) :function-library)
                           (let ((acc '()))
                             (dolist (p (%function-library-homes) acc)
                               (do-symbols (s p)
                                 (when (and (eq (symbol-package s) p) (%callable-symbol-p s))
                                   (push s acc)))))
                           (let ((v (resolve (getf row :variable))))
                             (and v (boundp v) (%value-entries (symbol-value v))))))
              (targets (remove-duplicates (mapcan #'%entry-targets entries))))
         (loop for d in dispatchers
               nconc (loop for target in targets
                           unless (eq target d) collect (cons d target))))))))

(defvar *compiler-pgraph* nil
  "The property graph of the compiler's edges alone: *PGRAPH* without its
   :registry edges, built beside it by BUILD. The substrate the :pgraph
   backend answers from when *EDGE-KINDS* asks for compiler edges only.")

(defvar *registry-edges* '()
  "The registry edges the last BUILD added, each (DISPATCHER TARGET
   REGISTRY KIND) — short names, the row's name and its kind. Read by
   REGISTRY-EDGES.")

(defvar *hook-binding-covered* '()
  "The hook dispatch sites the last BUILD covered by BINDER edges
   (*HOOK-BINDING-READS* :BINDER-REACH), each (DISPATCHER-NAME .
   VARIABLE-NAME), symbol names: such a site has no edge of its own, the
   binder's edges standing for it, and UNDECLARED-DISPATCH-SITES counts it
   covered.")

(defun build ()
  "Harvest the project call graph from sb-introspect:who-calls (the
compiler's own cross-reference data) into BOTH substrates in one pass:
the RDF *GRAPH* (for SPARQL) and the property *PGRAPH* (ADR-canonical).
Returns (values *graph* *pgraph*). A project function's node carries its
package as a property layer, marking it project-ish for dead-code; a
non-project caller gets a bare node so no edge is dropped. A non-project
CALLEE of project code (EXTERNAL-CALLEES) gets a leaf node marked by
*EXTERNAL-LAYER* (and *SYSTEM-LAYER*), with edges in from project callers
only: (callers \"CL-PPCRE:SCAN\") answers, nothing walks out of it.
Then the REGISTRY EDGES (*REGISTRIES*): from each dispatching function to
each function a declared registry holds in the image, provenance
:registry; *COMPILER-PGRAPH* keeps the compiler's edges alone. The :DOOR
row's edges (internal record of 2026-11-25) are the one place an external function gets edges
out: a dependency's own calls on the way into a door, and the door's edge
into the project (%DOOR-PAIRS)."
  (let ((g (rdf:make-graph))
        (pg (g:make-pgraph))
        (cpg (g:make-pgraph))
        (compiler-pairs (make-hash-table :test 'equal))
        (projects (project-packages))
        (dependency-callers (make-hash-table :test 'eq)))
    (flet ((node (id &rest props)
             (apply #'g:add-node pg id "FN" props)
             (apply #'g:add-node cpg id "FN" props))
           (compiler-edge (ci fi)
             (rdf:graph-add-triple g ci *calls-pred* fi)
             (setf (gethash (cons ci fi) compiler-pairs) t)
             (g:add-edge pg ci fi *calls-edge* *provenance-layer* :xref)
             (g:add-edge cpg ci fi *calls-edge* *provenance-layer* :xref)))
      (dolist (fn (project-functions))
        (let ((fi (fn-iri fn))
              (pkg (package-name (symbol-package fn))))
          (rdf:graph-add-triple g fi *in-package-pred* (rdf:plain-literal pkg))
          (node fi *package-layer* pkg)
          (dolist (caller (sb-introspect:who-calls fn))
            (let ((cname (caller-node-name (car caller))))
              (when (and cname (symbol-package cname))
                (let ((ci (fn-iri cname)))
                  (unless (or (member (symbol-package cname) projects)
                              (%implementation-package-p (symbol-package cname)))
                    (setf (gethash cname dependency-callers) t))
                  (unless (g:get-node pg ci) (node ci))
                  (compiler-edge ci fi)))))))
      ;; External callees, as leaves. One already a node here is a CALLER of
      ;; project code (a dependency's generic function carrying project
      ;; methods, a project function outside the prefix); an edge into it
      ;; would walk on into the project, so it is left as it is (internal record of 2026-11-07 S0:
      ;; 44 such, 1,774 impact answers moved when they were included).
      (let ((dirs (%system-dirs)))
        (dolist (fn (external-callees))
          (let ((fi (fn-iri fn))
                (pkg (package-name (symbol-package fn))))
            (unless (g:get-node pg fi)
              (let ((sys (%system-of fn dirs)))
                (rdf:graph-add-triple g fi *external-pred* (rdf:plain-literal pkg))
                (when sys
                  (rdf:graph-add-triple g fi *system-pred* (rdf:plain-literal sys)))
                (node fi *external-layer* pkg *system-layer* sys))
              (dolist (caller (sb-introspect:who-calls fn))
                (let ((cname (caller-node-name (car caller))))
                  (when (and cname (symbol-package cname)
                             (member (symbol-package cname) projects))
                    (compiler-edge (fn-iri cname) fi))))))))
      ;; Registry edges, into *PGRAPH* and the RDF graph only. A target is a
      ;; project function or one of the function library's (a home package
      ;; is not under *PACKAGE-PREFIX*, and is a project package only with
      ;; *LIBRARY-HOMES-PROJECT-P*); one the compiler already reaches
      ;; from the same dispatcher, or one already added, is skipped.
      (setf *registry-problems* '() *registry-edges* '() *hook-binding-covered* '()
            *dependency-callers* (loop for s being the hash-keys of dependency-callers collect s))
      ;; A package *EXTRA-PROJECT-PACKAGES* names is a graph package too
      ;; (decision of 2026-12-08): a constant-name FIND-SYMBOL call into a tool, or
      ;; from one, is a :LATE-BOUND dispatch edge, as into the engine.
      (let* ((homes (append (%function-library-homes) (%extra-project-packages)))
             (graph-symbol-p (lambda (s)
                               (let ((p (and (symbolp s) (symbol-package s))))
                                 (and p (or (starts-with *package-prefix* (package-name p))
                                            (member p homes))))))
             (added (make-hash-table :test 'equal)))
        (dolist (row *registries*)
          (dolist (pair (%registry-pairs row graph-symbol-p))
            (let* ((d (car pair))
                   (target (if (consp (cdr pair)) (cadr pair) (cdr pair)))
                   (registry (if (consp (cdr pair)) (cddr pair) (getf row :name))))
              ;; a door's edge may join two of a dependency's functions, on
              ;; its path into the project (%DOOR-PAIRS)
              (when (or (eq (getf row :kind) :door)
                        (and (funcall graph-symbol-p d) (funcall graph-symbol-p target)))
                (let ((di (fn-iri d)) (ti (fn-iri target)))
                  (unless (or (gethash (cons di ti) compiler-pairs) (gethash (cons di ti) added))
                    (setf (gethash (cons di ti) added) t)
                    (unless (g:get-node pg di) (g:add-node pg di "FN"))
                    (unless (g:get-node pg ti) (g:add-node pg ti "FN"))
                    (rdf:graph-add-triple g di *registry-calls-pred* ti)
                    (g:add-edge pg di ti *calls-edge* *provenance-layer* :registry
                                *registry-layer* registry)
                    (push (list (iri->short di) (iri->short ti) registry (getf row :kind))
                          *registry-edges*))))))))
      (setf *registry-edges* (nreverse *registry-edges*)))
    (setf *graph* g *pgraph* pg *compiler-pgraph* cpg)
    (values g pg)))

;;; ── Query helpers ──────────────────────────────────────────────────

(defun query (sparql-string)
  "Run SPARQL-STRING against *GRAPH*; return raw solutions."
  (unless *graph* (build))
  (sparql:eval-s-sparql (sparql:parse-sparql sparql-string) :graph *graph*))

(defun %iris-of (solutions var)
  (loop for sol in solutions
        for term = (cdr (assoc var sol :test #'string=))
        when term collect (iri->short term)))

(define-condition ambiguous-name (error)
  ((name :initarg :name :reader ambiguous-name-name)
   (candidates :initarg :candidates :reader ambiguous-name-candidates))
  (:report (lambda (c s)
             (format s "~S is ambiguous across ~D packages — qualify it as one of:~%~{  ~A~%~}"
                     (ambiguous-name-name c) (length (ambiguous-name-candidates c))
                     (ambiguous-name-candidates c))))
  (:documentation
   "A bare NAME more than one project function is named by, refused by
    %RESOLVE (decision of 2026-11-21): CANDIDATES lists each as PKG::NAME, a name
    every query takes back as it is (PKG:NAME is the same function). Since
    internal record of 2026-11-21 the function library's homes are project packages, so a home
    function sharing a name with an engine function (fn:abs and
    TYPED-MATH:ABS, array:filter ...) is one; neither is preferred."))

(define-condition unresolved-designator (error)
  ((designator :initarg :designator :reader unresolved-designator-designator)
   (package :initarg :package :reader unresolved-designator-package)
   (symbol :initarg :symbol :initform nil :reader unresolved-designator-symbol))
  (:report (lambda (c s)
             (if (unresolved-designator-symbol c)
                 (format s "~S names no function: no symbol ~S in package ~A"
                         (unresolved-designator-designator c) (unresolved-designator-symbol c)
                         (unresolved-designator-package c))
                 (format s "~S names no package ~S (no package has that name or nickname; ~
                            names are case-sensitive)"
                         (unresolved-designator-designator c) (unresolved-designator-package c)))))
  (:documentation
   "A qualified DESIGNATOR, PKG:NAME or PKG::NAME, refused by %RESOLVE
    (decision of 2026-12-08, internal record of 2026-12-08): PACKAGE is no package's name or nickname, or
    SYMBOL (the NAME, as written) is not present in it. Until then such a
    designator was turned into an IRI as written and answered 0 callers, as
    for a function nothing calls — internal record of 2026-12-08 asked
    \"cl-xml-vocabularies/dom::SD-PARENTS\" (the package is
    CL-XML-VOCABULARIES/DOM) and read its 0s as SBCL keeping no xref for
    inlined calls (internal record of 2026-12-08 §1)."))

(defun %resolve (name)
  "Turn a bare NAME (string or symbol) into a function IRI. A string
   with no `:` is matched against project functions by symbol-name;
   a qualified `PKG:NAME` or `PKG::NAME` (the same function: the graph
   does not tell an internal symbol from an external one) names the symbol
   NAME, as written, present in the package FIND-PACKAGE gives for PKG (a
   name or a nickname; com.afluentlife.array is lower-case, and its
   symbols too) or, when no package has that name, the home of the standard
   function namespace PKG is the prefix of (fn, math, map, array:
   %FUNCTION-NAMESPACE-HOME, as %DESIGNATED does; decision of 2026-12-08), so fn:abs
   names com.afluentlife.fn's abs; a symbol is used directly. A qualified
   designator whose package does not exist (nor a function namespace has
   the prefix), or whose symbol is not in it, is REFUSED with an
   UNRESOLVED-DESIGNATOR naming what is missing (decision of 2026-12-08): it named
   no node and answered 0, which reads as a function nothing calls
   (internal record of 2026-12-08 §1).

   Bare-name ambiguity is REFUSED, not a silent pick: if two packages
   define the same symbol-name (e.g. TRANSFORMS:SET-TEXT and
   CLOS-NAVIGATOR:SET-TEXT; since internal record of 2026-11-21 a function library home's and
   an engine package's, fn:abs and TYPED-MATH:ABS), an AMBIGUOUS-NAME
   error lists each candidate as PKG::NAME and the caller must ask one
   (decision of 2026-11-21). Silent resolution would undermine the whole point of
   the tool — answering the wrong question confidently."
  (cond
    ((symbolp name) (fn-iri name))
    ((find #\: name)
     (let* ((colon (position #\: name))
            (prefix (subseq name 0 colon))
            (local (string-left-trim ":" (subseq name colon)))
            (package (or (find-package prefix) (%function-namespace-home prefix))))
       (fn-iri (or (and package (find-symbol local package))
                   (error 'unresolved-designator :designator name :package prefix
                                                 :symbol (and package local))))))
    (t (let ((hits (remove-if-not
                     (lambda (s) (string-equal name (symbol-name s)))
                     (project-functions))))
         (cond
           ((null hits)
            (error "no project function named ~S (try PKG:NAME)" name))
           ((= 1 (length hits)) (fn-iri (first hits)))
           (t (error 'ambiguous-name
                     :name name
                     :candidates (mapcar (lambda (s) (format nil "~A::~A"
                                                             (package-name (symbol-package s))
                                                             (symbol-name s)))
                                         hits))))))))

(defun %compiler-only-p ()
  "True when *EDGE-KINDS* asks for the compiler's edges alone."
  (cond ((eq *edge-kinds* :all) nil)
        ((and (listp *edge-kinds*) (member :xref *edge-kinds*))
         (not (member :registry *edge-kinds*)))
        (t (error "*EDGE-KINDS* is ~S: :ALL, or a list of provenances holding :XREF"
                  *edge-kinds*))))

(defun %calls-path ()
  "The SPARQL path one call edge is, per *EDGE-KINDS*: the compiler's
   predicate, or it and the registry edges' as alternatives."
  (if (%compiler-only-p)
      (format nil "<~A>" *calls-pred*)
      (format nil "(<~A>|<~A>)" *calls-pred* *registry-calls-pred*)))

;;; ── RDF/SPARQL backend (also the differential-test witness) ────────

(defun rdf-callers (name)
  (sort (%iris-of
          (query (format nil "SELECT DISTINCT ?c WHERE { ?c ~A <~A> . }"
                         (%calls-path) (%resolve name)))
          "c")
        #'string<))

(defun rdf-callees (name)
  (sort (%iris-of
          (query (format nil "SELECT DISTINCT ?c WHERE { <~A> ~A ?c . }"
                         (%resolve name) (%calls-path)))
          "c")
        #'string<))

(defun rdf-impact (name)
  ;; ANCHORED AT NAME: `<x> (^calls)+ ?c', the inverse path from the bound
  ;; end. `?c calls+ <x>' binds only the object, and the SPARQL engine's
  ;; PATH-PLUS-PAIRS then closes the WHOLE relation before filtering —
  ;; every pair of the graph; with the registry edges in, that closure
  ;; exhausted a 3 GB heap (internal record of 2026-11-20 S3). Same answer, a walk from NAME.
  ;; Since internal record of 2026-11-22 PATH-PLUS-PAIRS walks backward from a bound object
  ;; itself, so either form is that walk; this one stays as written.
  (sort (%iris-of
          (query (format nil "SELECT DISTINCT ?c WHERE { <~A> ~A+ ?c . }"
                         (%resolve name)
                         (if (%compiler-only-p)
                             (format nil "(^<~A>)" *calls-pred*)
                             (format nil "(^<~A>|^<~A>)" *calls-pred* *registry-calls-pred*))))
          "c")
        #'string<))

(defun rdf-reaches (name)
  (sort (%iris-of
          (query (format nil "SELECT DISTINCT ?c WHERE { <~A> ~A+ ?c . }"
                         (%resolve name) (%calls-path)))
          "c")
        #'string<))

(defun rdf-most-called (&optional (n 15))
  (let ((sols (query (format nil
                "SELECT ?callee (COUNT(?caller) AS ?n) WHERE {
                   ?caller ~A ?callee . }
                 GROUP BY ?callee ORDER BY DESC(?n) LIMIT ~D" (%calls-path) n))))
    (loop for sol in sols
          collect (cons (iri->short (cdr (assoc "callee" sol :test #'string=)))
                        (parse-integer
                          (rdf:literal-lexical-form
                            (cdr (assoc "n" sol :test #'string=))))))))

(defun rdf-dead-code ()
  (sort (%iris-of
          (query (format nil
                "SELECT DISTINCT ?f WHERE {
                   ?f <~A> ?pkg .
                   FILTER NOT EXISTS { ?anyone ~A ?f . } }"
                *in-package-pred* (%calls-path)))
          "f")
        #'string<))

;;; ── Property-graph backend (native query core over *PGRAPH*) ───────

(defun %ensure-pgraph ()
  "The pgraph a query answers from: *PGRAPH*, or *COMPILER-PGRAPH* when
   *EDGE-KINDS* asks for the compiler's edges alone; built first if need be."
  (unless *pgraph* (build))
  (if (%compiler-only-p) *compiler-pgraph* *pgraph*))

(defun %short-sorted (iris)
  "IRIs -> the tool's public shape: short names, sorted."
  (sort (mapcar #'iri->short iris) #'string<))

(defun pg-callers (name)
  (%short-sorted (g:eval-native (%ensure-pgraph) (g:callers (%resolve name) *calls-edge*))))
(defun pg-callees (name)
  (%short-sorted (g:eval-native (%ensure-pgraph) (g:callees (%resolve name) *calls-edge*))))
(defun pg-reaches (name)
  (%short-sorted (g:eval-native (%ensure-pgraph) (g:reaches (%resolve name) *calls-edge*))))
(defun pg-impact (name)   ; impact = transitive callers = ancestors
  (%short-sorted (g:eval-native (%ensure-pgraph) (g:ancestors (%resolve name) *calls-edge*))))

(defun pg-most-called (&optional (n 15))
  (mapcar (lambda (pair) (cons (iri->short (car pair)) (cdr pair)))
          (g:in-degree-ranking (%ensure-pgraph) *calls-edge* n)))

(defun pg-dead-code ()
  ;; roots (no caller) restricted to project functions — those whose node
  ;; carries a package property (present iff harvested as a project fn).
  (%short-sorted (g:roots (%ensure-pgraph) *calls-edge*
                          :among (lambda (node) (g:node-property node *package-layer*)))))

(defun %with-registry-only (thunk)
  "THUNK's answer and, unless *EDGE-KINDS* asks for compiler edges alone,
   as a second value the entries of it that no compiler edge gives — those
   only a registry edge puts there (THUNK asked again over compiler edges)."
  (let ((answer (funcall thunk)))
    (if (%compiler-only-p)
        answer
        (let ((compiler (make-hash-table :test 'equal)))
          (dolist (x (let ((*edge-kinds* '(:xref))) (funcall thunk)))
            (setf (gethash x compiler) t))
          (values answer (remove-if (lambda (x) (gethash x compiler)) answer))))))

;;; ── Public API: dispatch on *QUERY-BACKEND* ────────────────────────

(defun callers (name)
  "Direct callers of NAME (codegraph `callers`).

   Unit: one entry per calling FUNCTION, by name, never per call site — a
   function that calls NAME three times is one entry. A call inside a method
   body is credited to its generic function, a (SETF X) caller to X, and a
   function whose code calls NAME through a macro's expansion is a caller
   (the compiler's own cross-reference); an anonymous lambda is no entry.
   A function that FUNCALLs or APPLYs what a declared REGISTRY holds, NAME
   among it, is an entry too (*REGISTRIES*: the XPath function library, the
   tables, the hooks, constant-name FIND-SYMBOL calls, and the run-time
   hooks' bindings in src/; a registered or bound lambda stands for the
   functions it calls): such entries come back again as the
   SECOND value, and with *EDGE-KINDS* '(:XREF) only the compiler's entries
   come back. IMPACT and REACHES count the same unit, transitively. A
   tools/ file's functions answer when *EXTRA-PROJECT-PACKAGES* names its
   package around (BUILD) (decision of 2026-12-08): a call made by a constant-name
   FIND-SYMBOL into it is then a :LATE-BOUND dispatch edge, in the second
   value, and (REGISTRY-EDGES :LATE-BOUND) lists it."
  (%with-registry-only
   (lambda () (ecase *query-backend* (:pgraph (pg-callers name)) (:rdf (rdf-callers name))))))

(defun callees (name)
  "Functions NAME directly calls (codegraph `callees`).

   Unit: one entry per called FUNCTION, as CALLERS counts it from the other
   end — a registered function NAME dispatches to included, and returned
   again as the second value (*EDGE-KINDS* '(:XREF): the compiler's only)."
  (%with-registry-only
   (lambda () (ecase *query-backend* (:pgraph (pg-callees name)) (:rdf (rdf-callees name))))))

(defun impact (name)
  "Transitive callers — everything that eventually reaches NAME
   (codegraph `impact`).

   Unit: CALLERS' entry, transitively, over compiler and registry edges;
   the second value is the entries only a path through a registry edge
   reaches (*EDGE-KINDS* '(:XREF): the compiler's paths only)."
  (%with-registry-only
   (lambda () (ecase *query-backend* (:pgraph (pg-impact name)) (:rdf (rdf-impact name))))))

(defun reaches (name)
  "Transitive callees — everything NAME eventually calls (codegraph `trace`).

   Unit: CALLEES' entry, transitively, over compiler and registry edges —
   every branch, taken or not by any run (a static reach over-reaches); the
   second value is the entries only a path through a registry edge reaches
   (*EDGE-KINDS* '(:XREF): the compiler's paths only)."
  (%with-registry-only
   (lambda () (ecase *query-backend* (:pgraph (pg-reaches name)) (:rdf (rdf-reaches name))))))

(defparameter *evaluation-entries*
  '(("XPath" "CL-XML-VOCABULARIES/EVAL:EVALUATE-XPATH")
    ("XQuery" "CL-XML-VOCABULARIES/XQUERY:EVALUATE-XQUERY")
    ("XSLT" "CL-XML-VOCABULARIES/XSLT:TRANSFORM" "CL-XML-VOCABULARIES/XSLT:TRANSFORM-PREPARED"
     "CL-XML-VOCABULARIES/XSLT:COMPILE-STYLESHEET")
    ("Schematron" "CL-XML-VOCABULARIES/SCHEMATRON:COMPILE-SCHEMATRON" "CL-XML-VOCABULARIES/SCHEMATRON:VALIDATE")
    ("SPARQL" "CL-XML-VOCABULARIES/SPARQL:EVAL-S-SPARQL" "CL-XML-VOCABULARIES/SPARQL:EVALUATE-SPARQL")
    ("XPointer" "CL-XML-VOCABULARIES/XPOINTER:RESOLVE-POINTER" "CL-XML-VOCABULARIES/XPOINTER:RESOLVE-POINTER-STRING")
    ("XInclude" "CL-XML-VOCABULARIES/XINCLUDE:RESOLVE" "CL-XML-VOCABULARIES/XINCLUDE:RESOLVE-FILE"))
  "Every evaluation entry the systems define, by language: (LANGUAGE
   DESIGNATOR ...), each PKG:NAME — the roots a census's reach is taken from
   (decision of 2026-11-24, internal record of 2026-11-25). internal record of 2026-11-24's census rooted at XPath's, XQuery's
   and XSLT's first entries alone, and judged SCHEMATRON::*STAGES*, whose
   writer only Schematron's entries reach, read-only (internal record of 2026-11-24 F4).
   Schematron's system is not in the engine's umbrella: load it before
   BUILD, or its row's entries are absent (EVALUATION-ENTRIES).")

(defun evaluation-entries (&optional (languages :all))
  "The rows of *EVALUATION-ENTRIES* for LANGUAGES (:ALL, or a list of their
   names), each (LANGUAGE SYMBOL ...) with the entries the image holds as
   functions; the second value, the designators it does not (a system not
   loaded, or renamed)."
  (let ((absent '()))
    (values
     (loop for (language . designators) in *evaluation-entries*
           when (or (eq languages :all) (member language languages :test #'string-equal))
             collect (cons language
                           (loop for d in designators
                                 for s = (%designated d)
                                 if (and s (fboundp s)) collect s
                                   else do (push d absent))))
     (nreverse absent))))

(defun evaluation-reach (&optional (languages :all))
  "The union of REACHES from every entry of LANGUAGES (EVALUATION-ENTRIES),
   the entries themselves among it: what an evaluation in those languages
   may run (decision of 2026-11-24). Unit: REACHES' entry, short names, sorted; the
   second value the entries only a path through a registry edge (a door's
   among them) reaches; the third the designators absent from the image."
  (multiple-value-bind (rows absent) (evaluation-entries languages)
    (let ((all (make-hash-table :test 'equal)) (compiler (make-hash-table :test 'equal)))
      (dolist (row rows)
        (dolist (entry (rest row))
          (multiple-value-bind (reach registry-only) (reaches entry)
            (let ((self (iri->short (fn-iri entry))))
              (setf (gethash self all) t (gethash self compiler) t))
            (dolist (f reach) (setf (gethash f all) t))
            (dolist (f (set-difference reach registry-only :test #'string=))
              (setf (gethash f compiler) t)))))
      (let ((answer (sort (loop for k being the hash-keys of all collect k) #'string<)))
        (values answer (remove-if (lambda (f) (gethash f compiler)) answer) absent)))))

(defun most-called (&optional (n 15))
  "Top-N functions by in-degree (call-graph centrality). Returns a list
of (short-name . count), a count being distinct callers over the edges
*EDGE-KINDS* names (registry edges included by default)."
  (ecase *query-backend* (:pgraph (pg-most-called n)) (:rdf (rdf-most-called n))))

(defun dead-code ()
  "Project functions with zero in-project callers — candidates, not a
   verdict (exported API, macro-only callers, and generic-function
   dispatch inflate this set; refine before acting). A function a declared
   registry holds has its dispatchers as callers, so it is not here unless
   *EDGE-KINDS* asks for the compiler's edges alone. The function library's
   homes are project packages (*LIBRARY-HOMES-PROJECT-P*), so a library
   function is a candidate like any other."
  (ecase *query-backend* (:pgraph (pg-dead-code)) (:rdf (rdf-dead-code))))

;;; ── Registry edges: inspection and the undeclared sites ────────────

(defun registry-edges (&optional registry)
  "The registry edges of the graph, each (DISPATCHER TARGET REGISTRY KIND):
   all of them, or those of REGISTRY — a *REGISTRIES* row's name (a
   string; a :HOOK-BINDING edge's is its hook's PKG:NAME) or a kind
   (:FUNCTION-LIBRARY :LATE-BOUND :DOOR :TABLE :HOOK :HOOK-BINDING). A :DOOR
   edge's REGISTRY says which: `door: encapsulation', `door: hook', `door:
   dependency path' (internal record of 2026-11-25)."
  (unless *pgraph* (build))
  (if registry
      (remove-if-not (lambda (e) (if (keywordp registry)
                                     (eq registry (fourth e))
                                     (string= registry (third e))))
                     *registry-edges*)
      *registry-edges*))

(defparameter +keyed-lookups+
  '("GETHASH" "GETF" "ASSOC" "CDR" "CAR" "FIRST" "SECOND" "SVREF" "AREF" "FIND"
    "GET" "SYMBOL-FUNCTION" "FDEFINITION" "FIND-SYMBOL" "INTERN")
  "The operators whose result, FUNCALLed or APPLYed, is a function looked up
   by a key: what makes a FUNCALL site a DISPATCH site for
   UNDECLARED-DISPATCH-SITES.")

(defvar *source-census* nil
  "The last %SOURCE-CENSUS taken, (ROOT . CENSUS): BUILD takes one when its
   :HOOK-BINDING row is read, and UNDECLARED-DISPATCH-SITES and
   HOOK-BINDINGS reuse it for the same ROOT.")

(defparameter *hook-binding-reads* '(:slot-initializer :local-function :binder-reach :local-copy)
  "How the :HOOK-BINDING row reads a binding beyond internal record of 2026-11-21's shapes
   (decision of 2026-11-21, internal record of 2026-11-22), each removable alone:
   :SLOT-INITIALIZER — a binding to a slot's value (a structure or class
     reader, no defun of src/ to look into) stands for what the slot's
     initializers are bound to: each constructor call's (or MAKE-INSTANCE's)
     value for the slot's initarg, read as a binding is (a LET's value by
     its last body form);
   :LOCAL-FUNCTION — a call inside a bound lambda (or a maker's) of a local
     function its FLET / LABELS defines stands for that function's callees;
   :BINDER-REACH — a binding made by a MAKER's call (a src/ defun whose
     lambdas make the closure) is in force only within its binder, so its
     edges run from the BINDER (the form that binds the hook) rather than
     from the hook's dispatchers: what the closure calls is in the reach
     of what calls the binder, not of everything that reaches a dispatcher;
   :LOCAL-COPY — a FUNCALL / APPLY of a local bound to a hook's value
     ((let ((lookup *hook*)) ... (funcall lookup ...)), or FDEFINITION,
     SYMBOL-FUNCTION or COERCE of it: a copy made a function object) is a
     dispatch site of that hook, as a FUNCALL of the hook itself is: without
     it such a site is no dispatch site at all, neither edged nor listed by
     UNDECLARED-DISPATCH-SITES (decision of 2026-12-06; HOOK-LOCAL-COPIES lists them).
   Bound to a list without one of them (before BUILD), the graph is read
   as it was without that refinement.")

(defun %source-root ()
  "The source tree the census reads: the cl-xml-vocabularies system's."
  (asdf:system-source-directory "cl-xml-vocabularies"))

(defun %code-dom ()
  "The Code DOM's package, its system loaded first when absent. BUILD
   reaches it only through the :HOOK-BINDING row, read after the compiler's
   harvest and every other row, so loading it adds nothing to the graph that
   BUILD is making; a later BUILD in the same image sees its functions like
   any other loaded code."
  (or (find-package "CL-XML-VOCABULARIES/CODE-DOM")
      (progn (asdf:load-system "cl-xml-vocabularies/code-dom")
             (find-package "CL-XML-VOCABULARIES/CODE-DOM"))))

(defun %cd (name &rest args)
  "Call the Code DOM's function NAME on ARGS — read at run time, as the
   engine's doors are (%ENGINE-FUNCTION), so code-graph loads without it."
  (apply (find-symbol name (%code-dom)) args))

(defun %dom-tag (n) (ignore-errors (%cd "NODE-TAG" n)))

(defun %dom-attr (n k)
  (cdr (assoc k (ignore-errors (%cd "NODE-ATTRIBUTES-ALIST" n)) :test #'string=)))

(defun %dom-kids (n) (remove-if-not #'%dom-tag (ignore-errors (%cd "NODE-CHILDREN" n))))

(defun %dom-query (n path)
  (let ((r (ignore-errors (%cd "CODE-QUERY" n path)))) (if (listp r) r (list r))))

(defun %dom-head-text (n)
  "N's head token as written — the XDM view's head element, its first
   whitespace-free run — or NIL. A binding's @name drops the package a
   qualified variable is written with (`(fn::*accumulator-hook* ...)'); its
   head keeps it."
  (let ((r (ignore-errors (%cd "CODE-QUERY" n "string(head)"))))
    (when (consp r) (setf r (first r)))
    (when (and (stringp r) (plusp (length r)))
      (let* ((s (string-left-trim '(#\Space #\Tab #\Newline #\Return #\() r))
             (end (position-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return #\( #\) #\;))) s)))
        (let ((token (subseq s 0 end)))
          (and (plusp (length token)) token))))))

(defun %short-designator (designator)
  "DESIGNATOR's name without its package (PKG:NAME, PKG::NAME or NAME)."
  (subseq designator (1+ (or (position #\: designator :from-end t) -1))))

(defun %special-name-p (v)
  "V (a name) is spelled as a special: *X* or +X+."
  (and (> (length v) 2) (member (char v 0) '(#\* #\+))
       (char= (char v 0) (char v (1- (length v))))))

(defun %source-symbol (node package)
  "The symbol a Code DOM node's name (a symbol, a call's operator, a
   binding's variable: its @name, and @package or a PKG: prefix as written)
   names when its file is read in PACKAGE — a written package through
   PACKAGE's local nicknames — or NIL when the image has no such symbol."
  (let* ((written (or (and (equal (%dom-tag node) "binding") (null (%dom-attr node "package"))
                           (let ((h (%dom-head-text node)))
                             (and h (find #\: h) h)))
                      (%dom-attr node "name")))
         (colon (and written (position #\: written :from-end t)))
         (pkg (or (%dom-attr node "package")
                  (and colon (plusp colon) (string-right-trim ":" (subseq written 0 (1+ colon))))))
         (name (and written (if colon (subseq written (1+ colon)) written)))
         (name (and name (if (find #\| name) (remove #\| name) (string-upcase name))))
         (home (if pkg
                   (let ((*package* (or package *package*)))
                     (find-package (string-upcase (string-left-trim "#:" pkg))))
                   package)))
    (and home name (plusp (length name)) (find-symbol name home))))

(defun %file-package (dom)
  "The package DOM's file is read in (its first IN-PACKAGE), or NIL."
  (let* ((form (first (%dom-query dom "call[@name = 'IN-PACKAGE']")))
         (arg (and form (first (%dom-kids form))))
         (name (and arg (or (%dom-attr arg "name") (%dom-attr arg "value")))))
    (and name (find-package (string-upcase (string-left-trim "#:" name))))))

(defun %local-function-scopes (form)
  "An EQ hash table over the top-level FORM: each lambda node inside an
   FLET or LABELS -> the local functions in scope there, ((NAME .
   DEFINITION) ...), NAME upper-cased as written — the Code DOM's `flet' /
   `labels' node holds its definitions in its first child (internal record of 2026-11-22 S1's
   door)."
  (let ((scopes (make-hash-table :test 'eq)))
    (labels ((walk (n locals)
               (let ((tg (%dom-tag n)))
                 (when (and locals (equal tg "lambda")) (setf (gethash n scopes) locals))
                 (when (member tg '("flet" "labels") :test #'equal)
                   (setf locals
                         (append (loop for def in (%dom-kids (first (%dom-kids n)))
                                       for name = (or (%dom-attr def "name")
                                                      (let ((k (first (%dom-kids def))))
                                                        (and k (%dom-attr k "name"))))
                                       when name collect (cons (string-upcase name) def))
                                 locals)))
                 (dolist (k (%dom-kids n)) (walk k locals)))))
      (walk form '()))
    scopes))

(defun %lambda-callees (node package &optional locals)
  "The functions NODE's calls name, read in PACKAGE (%CALLABLE-SYMBOL-P):
   what a bound lambda stands for, as a registered anonymous function
   stands for the functions its code calls (%ENTRY-TARGETS). A call of a
   local function LOCALS names ((NAME . DEFINITION) ..., from
   %LOCAL-FUNCTION-SCOPES) stands for that function's own callees, with
   *HOOK-BINDING-READS* :LOCAL-FUNCTION (decision of 2026-11-21: a lambda calling only
   its binder's FLET KEY otherwise stands for nothing)."
  (let ((acc '()) (seen '()))
    (labels ((collect (n)
               (dolist (c (%dom-query n ".//call"))
                 (let ((local (and locals (member :local-function *hook-binding-reads*)
                                   (assoc (string-upcase (or (%dom-attr c "name") "")) locals
                                          :test #'string=))))
                   (cond (local
                          (unless (member (cdr local) seen :test #'eq)
                            (push (cdr local) seen)
                            (collect (cdr local))))
                         (t (let ((s (%source-symbol c package)))
                              (when (%callable-symbol-p s) (pushnew s acc)))))))))
      (collect node))
    (nreverse acc)))

(defun %value-shapes (node package &key scopes initializer)
  "What the value form NODE binds a special to, as a list of (SHAPE DATA):
   (:FUNCTION S) for #'S or 'S; (:LAMBDA CALLEES) for a lambda (or #'(lambda
   ...)); (:MAKER S) for a call of S, whose lambdas may make the closure;
   (:VARIABLE S) for another variable; (:NIL) for NIL or no value; (:OTHER
   TAG) for anything else. AND, WHEN, UNLESS and PROGN are read by their
   last form, OR and IF by each branch. SCOPES (%LOCAL-FUNCTION-SCOPES of
   the form NODE is in) gives a lambda's local functions. An INITIALIZER (a
   slot's value in a constructor call, *HOOK-BINDING-READS*
   :SLOT-INITIALIZER) reads a LET / LET* by its last body form too: the
   closure a constructor stores is often made under one."
  (let ((tg (%dom-tag node))
        (kids (%dom-kids node)))
    (flet ((again (k) (%value-shapes k package :scopes scopes :initializer initializer)))
      (cond
        ((null node) (list (list :nil)))
        ((member tg '("function-ref" "quote") :test #'equal)
         (let ((k (first kids)))
           (if (equal (%dom-tag k) "lambda")
               (again k)
               (list (list :function (%source-symbol k package))))))
        ((equal tg "lambda")
         (list (list :lambda (%lambda-callees node package (and scopes (gethash node scopes))))))
        ((member tg '("and" "when" "unless" "progn") :test #'equal)
         (again (car (last kids))))
        ((and initializer (member tg '("let" "let*") :test #'equal))
         (again (car (last (%dom-kids (find "body" kids :key #'%dom-tag :test #'equal))))))
        ((equal tg "or") (mapcan #'again kids))
        ((equal tg "if")
         (mapcan (lambda (k)
                   (and (member (%dom-tag k) '("then" "else") :test #'equal) (%dom-kids k)
                        (again (first (%dom-kids k)))))
                 kids))
        ((equal tg "symbol")
         (let ((s (%source-symbol node package)))
           (cond ((string-equal (%dom-attr node "name") "NIL") (list (list :nil)))
                 (s (list (list :variable s)))
                 (t (list (list :other tg))))))
        ((equal tg "call") (list (list :maker (%source-symbol node package))))
        (t (list (list :other tg)))))))

(defun %hook-copy (arg form)
  "When ARG, the function argument of a FUNCALL / APPLY site in the top-level
   FORM, is a local FORM binds (a LET or LET* binding) to a HOOK's
   value — a special-spelled variable, or FDEFINITION, SYMBOL-FUNCTION or
   COERCE of one — (values HOOK-NODE COERCED-P): the special's node, and
   whether the copy is made a function object (which calls the function the
   hook names WITHOUT its name: what an install by name was for). NIL for
   any other ARG. *HOOK-BINDING-READS* :LOCAL-COPY (decision of 2026-12-06)."
  (when (equal (%dom-tag arg) "symbol")
    (let* ((v (%dom-attr arg "name"))
           (binding (first (%dom-query form (format nil ".//binding[@name='~a']" v))))
           (init (and binding (first (%dom-kids binding)))))
      (flet ((special-node-p (n)
               (and n (equal (%dom-tag n) "symbol") (%special-name-p (or (%dom-attr n "name") "")))))
        (cond ((special-node-p init) (values init nil))
              ((and init (equal (%dom-tag init) "call")
                    (member (%dom-attr init "name") '("FDEFINITION" "SYMBOL-FUNCTION" "COERCE")
                            :test #'equal)
                    (special-node-p (first (%dom-kids init))))
               (values (first (%dom-kids init)) t)))))))

(defun %classify-dispatch (arg form)
  "(CLASS . DETAIL) of a FUNCALL / APPLY site whose function argument is
   ARG in the top-level FORM, or NIL when it is no dispatch site: a
   constant-name FIND-SYMBOL / INTERN (:LATE-BOUND), a keyed lookup
   (+KEYED-LOOKUPS+: :LOOKUP, or :BOUND-LOOKUP through a variable FORM
   binds to one), a special variable (:HOOK), or — with *HOOK-BINDING-READS*
   :LOCAL-COPY — a local FORM binds to a special's value (%HOOK-COPY: :HOOK,
   the special's name). A parameter of FORM, or a variable bound to anything
   else, is none."
  (labels ((names-under (n)
             (let ((names '()))
               (labels ((walk (x) (when (equal (%dom-tag x) "symbol") (push (%dom-attr x "name") names))
                          (mapc #'walk (%dom-kids x))))
                 (walk n))
               names))
           (literal-name-p (n)
             (and (equal (%dom-tag n) "call")
                  (member (%dom-attr n "name") '("FIND-SYMBOL" "INTERN") :test #'equal)
                  (%dom-kids n) (every (lambda (k) (equal (%dom-tag k) "string")) (%dom-kids n))))
           (keyed (n) (member n +keyed-lookups+ :test #'equal)))
    (let ((tg (%dom-tag arg)))
      (cond
        ((literal-name-p arg)
         (cons :late-bound (format nil "~{~a~^ ~}" (mapcar (lambda (k) (%dom-attr k "value")) (%dom-kids arg)))))
        ((equal tg "call") (and (keyed (%dom-attr arg "name")) (cons :lookup (%dom-attr arg "name"))))
        ((equal tg "symbol")
         (let* ((v (%dom-attr arg "name"))
                (params (find "params" (%dom-kids form) :key #'%dom-tag :test #'equal))
                (init (first (%dom-kids (first (%dom-query form (format nil ".//binding[@name='~a']" v)))))))
           (cond ((and params (member v (names-under params) :test #'equal)) nil)
                 ((and init (literal-name-p init)) (cons :late-bound v))
                 ((and init (member :local-copy *hook-binding-reads*) (%hook-copy arg form))
                  (cons :hook (%dom-attr (%hook-copy arg form) "name")))
                 ((and init (equal (%dom-tag init) "call"))
                  (and (keyed (%dom-attr init "name")) (cons :bound-lookup (%dom-attr init "name"))))
                 (init nil)
                 ((%special-name-p v) (cons :hook v)))))))))

(defun %source-census (&key (root (%source-root)) refresh)
  "One code-query pass over ROOT's src/, kept in *SOURCE-CENSUS* (taken
   again when REFRESH or ROOT differs), as a plist:
   :SITES    ((FILE FORM OPERATOR CLASS DETAIL DISPATCHER VARIABLE) ...),
             each FUNCALL / APPLY / MULTIPLE-VALUE-CALL dispatch site
             (%CLASSIFY-DISPATCH), DISPATCHER its form's symbol and VARIABLE
             a :HOOK site's variable, as the file reads them;
   :BINDINGS ((VARIABLE FILE FORM SHAPES BINDER) ...), each LET / LET*
             binding and SETF / SETQ of a special-spelled variable, SHAPES
             its value form's (%VALUE-SHAPES), BINDER its form's symbol;
   :MAKERS   a hash table: a defun's symbol -> the functions its lambdas call;
   :INITIALIZERS ((INITARG OPERATOR FILE FORM SHAPES) ...), with
             *HOOK-BINDING-READS* :SLOT-INITIALIZER: each keyword argument of
             a call whose operator's name holds MAKE- (a constructor,
             MAKE-INSTANCE), INITARG the keyword's name, SHAPES its value's
             read as an initializer;
   :LOCAL-COPIES ((FILE FORM LOCAL VARIABLE COERCED-P DISPATCHER) ...), with
             *HOOK-BINDING-READS* :LOCAL-COPY: each dispatch site whose
             function is LOCAL, a local bound to the hook VARIABLE's value
             (%HOOK-COPY; the site is VARIABLE's :HOOK site in :SITES), and
             COERCED-P when the copy is made a function object."
  (if (and (not refresh) *source-census* (equal (car *source-census*) root))
      (cdr *source-census*)
      (let ((sites '()) (bindings '()) (makers (make-hash-table :test 'eq)) (initializers '())
            (local-copies '()))
        (dolist (p (directory (merge-pathnames "src/**/*.lisp" root)))
          (let* ((dom (handler-bind ((warning #'muffle-warning)) (ignore-errors (%cd "FILE-TO-DOM" p))))
                 (file (enough-namestring p root))
                 (package (and dom (%file-package dom))))
            (dolist (form (and dom (%dom-kids dom)))
              (let ((name (or (%dom-attr form "name") (%dom-tag form)))
                    (self (and package (%dom-attr form "name") (%source-symbol form package)))
                    (scopes (%local-function-scopes form)))
                (dolist (call (%dom-query form ".//call[@name = ('FUNCALL', 'APPLY', 'MULTIPLE-VALUE-CALL')]"))
                  (let* ((arg (first (%dom-kids call)))
                         (class (and arg (%classify-dispatch arg form))))
                    (when class
                      (multiple-value-bind (copied coerced)
                          (and (eq (car class) :hook) (member :local-copy *hook-binding-reads*)
                               (%hook-copy arg form))
                        (let ((variable (and (eq (car class) :hook) package
                                             (%source-symbol (or copied arg) package))))
                          (push (list file name (%dom-attr call "name") (car class) (cdr class) self variable)
                                sites)
                          (when copied
                            (push (list file name (%dom-attr arg "name") variable coerced self) local-copies)))))))
                (when package
                  (dolist (b (%dom-query form ".//binding"))
                    (let ((v (%source-symbol b package)))
                      (when (and v (%special-name-p (symbol-name v)))
                        (push (list v file name (%value-shapes (first (%dom-kids b)) package :scopes scopes) self)
                              bindings))))
                  (dolist (s (%dom-query form ".//call[@name = ('SETF', 'SETQ')]"))
                    (loop for (place value) on (%dom-kids s) by #'cddr
                          for v = (and (equal (%dom-tag place) "symbol") (%source-symbol place package))
                          when (and v (%special-name-p (symbol-name v)))
                            do (push (list v file name (%value-shapes value package :scopes scopes) self) bindings)))
                  (when (member :slot-initializer *hook-binding-reads*)
                    (dolist (call (%dom-query form ".//call[contains(@name, 'MAKE-')]"))
                      (let ((operator (%source-symbol call package)))
                        (loop for (k v) on (%dom-kids call)
                              when (and v (equal (%dom-tag k) "keyword") (%dom-attr k "name"))
                                do (push (list (string-upcase (string-left-trim ":" (%dom-attr k "name"))) operator
                                               file name (%value-shapes v package :scopes scopes :initializer t))
                                         initializers)))))
                  (when (and self (equal (%dom-tag form) "defun"))
                    (let ((callees (remove-duplicates
                                    (mapcan (lambda (l) (%lambda-callees l package (gethash l scopes)))
                                            (%dom-query form ".//lambda"))
                                    :from-end t)))
                      (when callees (setf (gethash self makers) callees)))))))))
        (let ((census (list :sites (nreverse sites) :bindings (nreverse bindings) :makers makers
                            :initializers (nreverse initializers)
                            :local-copies (nreverse local-copies))))
          (setf *source-census* (cons root census))
          census))))

(defun %accessor-initargs (accessor)
  "(values INITARGS CONSTRUCTORS) of the slot ACCESSOR reads, from the
   image: a structure slot's keyword and its structure's constructors; a
   class slot's initargs, MAKE-INSTANCE and the class's MAKE-NAME function
   when there is one (a demoted structure keeps it). NIL when ACCESSOR reads
   no slot."
  (let ((info (and (symbolp accessor) (ignore-errors (sb-kernel:structure-instance-accessor-p accessor)))))
    (cond
      ((and (consp info) (typep (cdr info) 'sb-kernel:defstruct-slot-description))
       (values (list (intern (symbol-name (sb-kernel:dsd-name (cdr info))) :keyword))
               (remove nil (mapcar #'car (sb-kernel:dd-constructors (car info))))))
      ((and (symbolp accessor) (fboundp accessor) (typep (fdefinition accessor) 'generic-function))
       (let ((initargs '()) (constructors (list 'make-instance)))
         (dolist (m (sb-mop:generic-function-methods (fdefinition accessor)))
           (when (typep m 'sb-mop:standard-reader-method)
             (let ((class (first (sb-mop:method-specializers m))))
               (setf initargs (union initargs (sb-mop:slot-definition-initargs
                                               (sb-mop:accessor-method-slot-definition m))))
               (when (typep class 'class)
                 (let ((maker (find-symbol (format nil "MAKE-~a" (class-name class))
                                           (symbol-package (class-name class)))))
                   (when (and maker (fboundp maker)) (pushnew maker constructors)))))))
         (values initargs constructors))))))

(defun %initializer-targets (accessor initializers makers)
  "What a binding to ACCESSOR's value stands for (decision of 2026-11-21,
   *SOURCED-DOCUMENT-VALIDATOR*): the targets of each of INITIALIZERS (the
   census's) that passes ACCESSOR's slot initarg to one of its constructors
   (%ACCESSOR-INITARGS), read with MAKERS and no further initializer."
  (multiple-value-bind (initargs constructors) (%accessor-initargs accessor)
    (when initargs
      (remove-duplicates
       (loop for (key operator nil nil shapes) in initializers
             when (and operator (member operator constructors)
                       (member key initargs :key #'symbol-name :test #'string=))
               append (%shape-targets shapes nil makers))
       :from-end t))))

(defun %shape-targets (shapes variable makers &optional initializers)
  "The functions a binding's SHAPES (%VALUE-SHAPES) stand for: a #'S's S; a
   lambda's callees; a maker's lambdas' callees (MAKERS, from the census;
   none when the call is no defun of src/ with a lambda) — or, for a slot
   reader with *HOOK-BINDING-READS* :SLOT-INITIALIZER, what its slot's
   INITIALIZERS (the census's) stand for (%INITIALIZER-TARGETS); another
   variable's function entries as the image holds them now (not VARIABLE
   itself); nothing for NIL or another form."
  (remove-duplicates
   (loop for (shape data) in shapes
         append (case shape
                  (:function (and (%callable-symbol-p data) (list data)))
                  (:lambda data)
                  (:maker (and data (or (gethash data makers)
                                        (and (member :slot-initializer *hook-binding-reads*)
                                             (%initializer-targets data initializers makers)))))
                  (:variable (and (not (eq data variable)) (boundp data)
                                  (mapcan #'%entry-targets (%value-entries (symbol-value data)))))))
   :from-end t))

(defun %hook-binding-table (census)
  "For each hook a :HOOK dispatch site of CENSUS FUNCALLs whose form no
   other *REGISTRIES* row names as a dispatcher — the hooks
   UNDECLARED-DISPATCH-SITES would list — (VARIABLE :DISPATCHERS (D ...)
   :BINDINGS ((FILE FORM SHAPES TARGETS BINDER BINDER-TARGETS) ...)): each
   binding of VARIABLE in src/ and the functions it resolves to
   (%SHAPE-TARGETS), TARGETS those the hook's dispatchers get edges to and
   BINDER-TARGETS those its BINDER (the binding's form) gets instead — a
   maker's, with *HOOK-BINDING-READS* :BINDER-REACH (decision of 2026-11-21)."
  (let ((covered (make-hash-table :test 'equalp)) (table '())
        (makers (getf census :makers)) (initializers (getf census :initializers)))
    (dolist (row *registries*)
      (dolist (d (getf row :dispatchers)) (setf (gethash (%short-designator d) covered) t)))
    (dolist (site (getf census :sites))
      (destructuring-bind (file form operator class detail dispatcher variable) site
        (declare (ignore file operator detail))
        (when (and (eq class :hook) variable dispatcher (not (gethash form covered)))
          (let ((entry (assoc variable table)))
            (unless entry
              (setf entry (list variable :dispatchers '() :bindings '()))
              (push entry table))
            (pushnew dispatcher (getf (cdr entry) :dispatchers))))))
    (flet ((binder-shape-p (shape binder)
             (and binder (member :binder-reach *hook-binding-reads*)
                  (eq (first shape) :maker) (second shape) (gethash (second shape) makers))))
      (dolist (entry table)
        (setf (getf (cdr entry) :dispatchers) (reverse (getf (cdr entry) :dispatchers))
              (getf (cdr entry) :bindings)
              (loop for (v file form shapes binder) in (getf census :bindings)
                    when (eq v (car entry))
                      collect (let ((own (remove-if (lambda (sh) (binder-shape-p sh binder)) shapes))
                                    (binder-shapes (remove-if-not (lambda (sh) (binder-shape-p sh binder)) shapes)))
                                (list file form shapes
                                      (%shape-targets own v makers initializers)
                                      binder
                                      (%shape-targets binder-shapes v makers initializers)))))))
    (nreverse table)))

(defun %hook-binding-pairs (row)
  "(DISPATCHER TARGET . VARIABLE) for the :HOOK-BINDING ROW: from each form
   that FUNCALLs a hook no other row covers to each function src/ binds
   that hook to, VARIABLE the hook's PKG:NAME (the edge's registry) — or,
   for a maker's binding (*HOOK-BINDING-READS* :BINDER-REACH), from the
   BINDER to what the made closure calls, each dispatcher of that hook
   then pushed onto *HOOK-BINDING-COVERED*. A fresh census of ROW's :ROOT
   (the system's source by default)."
  (let ((census (%source-census :root (or (getf row :root) (%source-root)) :refresh t)))
    (setf *hook-binding-covered* '())
    (loop for (variable . plist) in (%hook-binding-table census)
          for designator = (iri->short (fn-iri variable))
          for bindings = (getf plist :bindings)
          for targets = (remove-duplicates (loop for b in bindings append (fourth b)) :from-end t)
          for from-binders = (loop for (nil nil nil nil binder binder-targets) in bindings
                                   nconc (loop for target in binder-targets
                                               unless (eq target binder) collect (list* binder target designator)))
          do (when from-binders
               (dolist (d (getf plist :dispatchers))
                 (pushnew (cons (symbol-name d) (symbol-name variable)) *hook-binding-covered* :test #'equal)))
          nconc (nconc (loop for d in (getf plist :dispatchers)
                             nconc (loop for target in targets
                                         unless (eq target d) collect (list* d target designator)))
                       from-binders))))

(defun hook-bindings (&key (root (%source-root)))
  "The run-time hooks the :HOOK-BINDING row reads (decision of 2026-11-15): each hook
   a dispatch site FUNCALLs that no other *REGISTRIES* row covers, as
   (VARIABLE DISPATCHERS BINDINGS) — BINDINGS ((FILE FORM SHAPES TARGETS
   BINDER-TARGETS) ...), every LET / LET* binding and SETF / SETQ of it in
   ROOT's src/, what its value form is (:FUNCTION, :LAMBDA, :MAKER,
   :VARIABLE, :NIL, :OTHER) and the functions it resolves to: TARGETS
   edged from the hook's DISPATCHERS, BINDER-TARGETS from FORM itself (a
   maker's closure, *HOOK-BINDING-READS* :BINDER-REACH, decision of 2026-11-21). A
   :MAKER of a slot reader resolves through the slot's initializers, a
   local function a lambda calls through its own callees (internal record of 2026-11-22). A
   hook none of whose bindings resolves to a function gets no edge and
   stays among UNDECLARED-DISPATCH-SITES; its BINDINGS say why (none in
   src/: a host binds it). Names are PKG:NAME, as the graph's."
  (flet ((short (s) (iri->short (fn-iri s))))
    (loop for (variable . plist) in (%hook-binding-table (%source-census :root root))
          collect (list (short variable)
                        (mapcar #'short (getf plist :dispatchers))
                        (loop for (file form shapes targets nil binder-targets) in (getf plist :bindings)
                              collect (list file form
                                            (mapcar (lambda (sh)
                                                      (list (first sh)
                                                            (let ((d (second sh)))
                                                              (cond ((symbolp d) (and d (short d)))
                                                                    ((listp d) (length d))
                                                                    (t d)))))
                                                    shapes)
                                            (mapcar #'short targets)
                                            (mapcar #'short binder-targets)))))))

(defun undeclared-dispatch-sites (&key (root (%source-root)))
  "Every DISPATCH site in ROOT's src/ that no *REGISTRIES* row covers — a
   finding to read, never one the graph skips silently (internal record of 2026-11-20). A
   dispatch site is a FUNCALL / APPLY / MULTIPLE-VALUE-CALL whose function
   argument is a KEYED lookup (+KEYED-LOOKUPS+, directly or through a
   variable the form binds to one), a constant-name FIND-SYMBOL, or a
   special variable (a hook); a #'F, a lambda, a quoted symbol or a
   parameter is not one (the compiler sees the first three; a parameter is
   its caller's choice). It is covered when its top-level form is a
   declared dispatcher; for a FIND-SYMBOL (constant name, constant or
   computed package), when the last BUILD gave its form a :LATE-BOUND
   edge; for a hook, when the last BUILD gave its form a :HOOK-BINDING edge
   from that hook, or a maker's binding of that hook gave its binder one
   (*HOOK-BINDING-COVERED*; internal record of 2026-11-21, internal record of 2026-11-22: HOOK-BINDINGS says why a
   hook has none). Each
   answer is (FILE FORM OPERATOR CLASS DETAIL); the source is read by
   code-query (%SOURCE-CENSUS, the last BUILD's when it took one), so this
   is not part of BUILD."
  (unless *pgraph* (build))
  (let ((covered (make-hash-table :test 'equalp))
        (late (make-hash-table :test 'equalp))
        (hooked (make-hash-table :test 'equalp))
        (acc '()))
    (dolist (row *registries*)
      (dolist (d (getf row :dispatchers)) (setf (gethash (%short-designator d) covered) t)))
    (dolist (e (registry-edges :late-bound)) (setf (gethash (%short-designator (first e)) late) t))
    (dolist (e (registry-edges :hook-binding))
      (setf (gethash (cons (%short-designator (first e)) (%short-designator (third e))) hooked) t))
    (dolist (c *hook-binding-covered*) (setf (gethash c hooked) t))
    (dolist (site (getf (%source-census :root root) :sites))
      (destructuring-bind (file name operator class detail &rest more) site
        (declare (ignore more))
        (unless (or (gethash name covered)
                    (and (gethash name late)
                         (or (eq class :late-bound)
                             (member detail '("FIND-SYMBOL" "INTERN") :test #'equal)))
                    (and (eq class :hook) (gethash (cons name (%short-designator detail)) hooked)))
          (push (list file name operator class detail) acc))))
    (sort acc (lambda (a b) (or (string< (first a) (first b))
                                (and (string= (first a) (first b)) (string< (second a) (second b))))))))

(defun hook-local-copies (&key (root (%source-root)) refresh)
  "Every dispatch site in ROOT's src/ that calls a HOOK through a LOCAL COPY
   of its value — (let ((lookup *hook*)) ... (funcall lookup ...)) — as
   (FILE FORM LOCAL HOOK COPY COVERED): HOOK the hook's PKG:NAME; COPY :VALUE
   for a copy of the value (a hook installed by name is still called through
   its name), or :FUNCTION-OBJECT for FDEFINITION, SYMBOL-FUNCTION or COERCE
   of it (the name bypassed, the call hidden from an encapsulation as a
   function-object install hides it); COVERED T when a *REGISTRIES* row names
   FORM a dispatcher, else NIL (UNDECLARED-DISPATCH-SITES then lists it).
   Read by code-query with *HOOK-BINDING-READS* :LOCAL-COPY (decision of 2026-12-06);
   without it, none. REFRESH takes the census again (after rebinding
   *HOOK-BINDING-READS*)."
  (let ((covered (make-hash-table :test 'equalp)))
    (dolist (row *registries*)
      (dolist (d (getf row :dispatchers)) (setf (gethash (%short-designator d) covered) t)))
    (loop for (file form local variable coerced) in (getf (%source-census :root root :refresh refresh) :local-copies)
          collect (list file form local (and variable (iri->short (fn-iri variable)))
                        (if coerced :function-object :value)
                        (and (gethash form covered) t)))))

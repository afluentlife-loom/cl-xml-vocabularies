;;;; test/code-graph-roots-tests.lisp — the code graph's evaluation roots
;;;; and its door edges (tools/code-graph.lisp; internal record of 2026-11-25, decision of 2026-11-24).
;;;;
;;;;   ROOTS   every row of CG:*EVALUATION-ENTRIES* is in the image — XPath,
;;;;           XQuery, XSLT, Schematron, SPARQL, XPointer, XInclude — and a
;;;;           writer only one entry's reach holds is reached:
;;;;           SCHEMATRON::STAGE from Schematron's and not from the three
;;;;           internal record of 2026-11-24 rooted at; SPARQL's BNODE (a builtin of
;;;;           com.afluentlife.sparql-fn, a function library home by
;;;;           CG:*FUNCTION-HOME-TABLES*) from SPARQL's; the grammar
;;;;           extension's DERIVED-EXTENSION-PRODUCTION from XQuery's.
;;;;   DOORS   heddle's two encapsulations are edges from the function
;;;;           encapsulated to the wrapper, its two hooks edges from the
;;;;           functions reading them to the seam's function, and the five
;;;;           door targets are in XPath's reach (fn:matches, through
;;;;           heddle's own calls). Known-bad: at 3f97fce0, the graph
;;;;           before internal record of 2026-11-25 declared no entries, reached BNODE and the
;;;;           five door targets from no entry, and STAGE from Schematron's
;;;;           alone (internal record of 2026-11-25/s1-census.txt); each repair removed alone
;;;;           reddens its cells here (internal record of 2026-11-25/s3-falsify.txt).
;;;;   DESIGNATORS  a qualified designator naming no package
;;;;           ("cl-xml-vocabularies/dom::SD-PARENTS", internal record of 2026-12-08's), or a
;;;;           package without its symbol, is REFUSED naming what is
;;;;           missing; the package's real name answers its callers; a
;;;;           lower-case com.afluentlife.* name answers as its symbol; a bare
;;;;           ambiguous name is still AMBIGUOUS-NAME (decision of 2026-12-08). Known-bad:
;;;;           at caa6c61a0 both refusals answered 0 callers (internal record of 2026-12-08 §1,
;;;;           internal record of 2026-12-08 s1-pins-base.txt).
;;;;   FUNCTION-PREFIXES  a function namespace's prefix names its home in cg
;;;;           (fn:abs, math:sqrt, map:get, array:size answer their callers
;;;;           as their symbols) and in tgraph:methods-of (fn:ceiling); a
;;;;           prefix that is neither a package nor a namespace (nosuch:) is
;;;;           refused naming the package; fn: with an absent name, naming
;;;;           the symbol (decision of 2026-12-08). Known-bad: at 3cf2c92b6 each
;;;;           namespace prefix was refused as no package (internal record of 2026-12-08 s1).
;;;;   TGRAPH-DESIGNATORS  the same of tgraph (tools/type-graph.lisp, which
;;;;           has no label of its own): a qualified class or generic-function
;;;;           designator naming no package ("cl-xml-vocabularies/dom::OCTET-SINK"),
;;;;           no symbol, a symbol that is no class (SUBTYPES), or no generic
;;;;           function (METHODS-OF), is REFUSED naming what is missing; the
;;;;           correct designator answers as its bare name or its symbol in
;;;;           DISPATCHERS-ON, METHODS-ON, SUBTYPES, SUPERTYPES, SLOTS and
;;;;           METHODS-OF; com.afluentlife.fn::ceiling resolves (decision of 2026-12-08).
;;;;           Known-bad: at 1fa70796c the five refusals answered NIL
;;;;           (internal record of 2026-12-08 s0-probe-base.txt, s1-pins-base.txt).
;;;;   TGRAPH-BARE-AND-PACKAGE  tgraph:methods-of a bare name resolves it
;;;;           across the project's generic functions (%sink-attribute answers
;;;;           as its qualified name), an absent one and an ambiguous one (two
;;;;           scratch packages' SAME-NAME-PLAN-0966: no project name is
;;;;           ambiguous today) refused; tgraph:classes-in a name FIND-PACKAGE
;;;;           does not find (an absent one, cl-xml-vocabularies/dom) refused,
;;;;           CL-XML-VOCABULARIES/DOM answering as before, com.afluentlife.fn
;;;;           (outside *PACKAGE-PREFIX*) none (decisions of 2026-12-08, 2026-12-08).
;;;;           Known-bad: at ee5e0da3c each answered silently — 0, or 124
;;;;           for the lower-case name (internal record of 2026-12-08 s2).
;;;;   LOCAL-COPIES  a hook FUNCALLed through a local copy of its value
;;;;           (cg:*hook-binding-reads* :local-copy, decision of 2026-12-06):
;;;;           cg:hook-local-copies names fn:function-available's copy of
;;;;           *NAMED-FUNCTION-LOOKUP*; over a scratch source tree a copy by
;;;;           value and a copy made a function object (FDEFINITION) are
;;;;           listed, as such, and are hook dispatch sites of
;;;;           UNDECLARED-DISPATCH-SITES, a parameter is neither. Known-bad:
;;;;           with :local-copy taken out of the reads (the census before
;;;;           it), neither copy is a dispatch site at all.
;;;;   TOOLS   no door path starts, and no door edge's caller is, in a
;;;;           package of the code-tools system's own files (read from its
;;;;           definition), and each of them is in
;;;;           CG:*DOOR-EXCLUDED-PACKAGES* (decision of 2026-11-25). Known-bad: at
;;;;           d0d35514 nine CODE-GRAPH functions were starts and 30 door
;;;;           edges ran between the tool's own functions
;;;;           (internal record of 2026-11-25/s1-doors.txt).
;;;;   TOOL-CALLERS  with CG:*EXTRA-PROJECT-PACKAGES* naming crap, land-fix,
;;;;           corpus-cache and gate-results (decision of 2026-12-08, internal record of 2026-12-09), cg
;;;;           answers callers and impact for their functions: tool-packages,
;;;;           the compiler's edges among a tool's functions (COLLECT-DEFS ->
;;;;           FILE-DEFS -> READ-TLFS, CC-RATCHET in READ-TLFS' impact,
;;;;           FILL-CORPUS -> MARKER-DIGEST), each in CALLERS' first value only;
;;;;           name-dispatch, a call by a constant-name FIND-SYMBOL (the gate's
;;;;           RUN-ALL -> CC-RATCHET, land-fix -> EMIT-CC-CEILINGS and
;;;;           FUNCTIONS-OVER, the gate -> MARKER-DIGEST and TIMESTAMP), a
;;;;           :LATE-BOUND registry edge in CALLERS' second value. HELD: the
;;;;           graph built by default still has no caller of CRAP:FILE-DEFS.
;;;;           Known-bad: at e50e5e8f6 every one of these answered 0
;;;;           (internal record of 2026-12-09 evidence/probe-before.log); each repair removed alone
;;;;           reddens exactly its cells (evidence/falsify-*.log).

(defpackage #:code-graph-roots-tests
  (:use #:cl)
  (:export #:check))

(in-package #:code-graph-roots-tests)

(defun cg (name &rest args)
  "CODE-GRAPH's NAME applied to ARGS, or its value when NAME names a
   variable: the graph is loaded by ENSURE-GRAPH, after this file is read."
  (let ((s (find-symbol name "CODE-GRAPH")))
    (if (fboundp s) (apply s args) (symbol-value s))))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../tools/load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun ensure-graph ()
  "The systems every root's entries live in (Schematron's is not in the
   engine's umbrella), the code graph, and a graph built over them — built
   again here, since a graph another suite built before Schematron loaded
   has no node for it. NIL when a piece will not load."
  (flet ((quietly (thunk)
           (let ((*standard-output* (make-broadcast-stream)))
             (handler-case (progn (funcall thunk) t) (error () nil)))))
    (and (quietly (lambda () (load-without-reload:load-without-reload "cl-xml-vocabularies/schematron")))
         (quietly (lambda () (load-without-reload:load-without-reload "cl-xml-vocabularies/graph")))
         (or (find-package "CODE-GRAPH")
             (quietly (lambda () (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/code-graph.lisp")))))
         (find-symbol "*EVALUATION-ENTRIES*" "CODE-GRAPH")
         (quietly (lambda () (cg "BUILD"))))))

(defun tg (name &rest args)
  "TYPE-GRAPH's NAME applied to ARGS: tgraph is loaded by ENSURE-TYPE-GRAPH,
   after this file is read (decision of 2026-12-08: tgraph has no label of its own, so
   its designator cells live here, beside cg's)."
  (apply (find-symbol name "TYPE-GRAPH") args))

(defun ensure-type-graph ()
  "tgraph (tools/type-graph.lisp, unless the code-tools system loaded it)
   and a type graph built over the image ENSURE-GRAPH loaded. NIL when it
   will not load or build."
  (let ((*standard-output* (make-broadcast-stream)))
    (handler-case
        (progn (unless (find-package "TYPE-GRAPH")
                 (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/type-graph.lisp")))
               (tg "BUILD")
               t)
      (error () nil))))

(defun door-edge-p (from to)
  "The graph holds a door edge FROM -> TO (short names)."
  (find-if (lambda (e) (and (string= (first e) from) (string= (second e) to)))
           (cg "REGISTRY-EDGES" :door)))

(defun code-tools-packages ()
  "The package each file of the cl-xml-vocabularies/code-tools system
   defines — the name after its first column-0 (defpackage #:, read as text,
   since a file's earlier forms may name packages not yet made — upcased;
   NIL when the system is not found."
  (let ((system (asdf:find-system "cl-xml-vocabularies/code-tools" nil)))
    (and system
         (loop for c in (asdf:component-children system)
               for text = (uiop:read-file-string (asdf:component-pathname c))
               for at = (search (format nil "~%(defpackage #:") text)
               when at
                 collect (let ((start (+ at (length (format nil "~%(defpackage #:")))))
                           (string-upcase
                            (subseq text start (position-if (lambda (ch) (member ch '(#\Space #\Newline #\))))
                                                            text :start start))))))))

(defparameter +tool-files+
  '(("CRAP" . "tools/crap.lisp") ("LAND-FIX" . "tools/land-fix.lisp")
    ("CORPUS-CACHE" . "tools/corpus-cache.lisp") ("GATE-RESULTS" . "tools/gate-results.lisp"))
  "TOOL-CALLERS' tools (decision of 2026-12-08, internal record of 2026-12-09): each package and the
   tools/ file defining it, loaded unless its package exists.")

(defun ensure-tools ()
  "Each of +TOOL-FILES+ and the gate's own code (tools/verify-everything.lisp,
   the caller by looked-up name of crap, corpus-cache and gate-results) in
   the image; NIL when one will not load."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies))
        (*standard-output* (make-broadcast-stream)))
    (handler-case
        (progn
          (unless (find-package "CL-XML-VOCABULARIES/VERIFY")
            (load (merge-pathnames "tools/verify-everything.lisp" root)))
          (loop for (package . file) in +tool-files+
                unless (find-package package)
                  do (load (merge-pathnames file root)))
          t)
      (error () nil))))

(defun tool-callers (note)
  "The TOOL-CALLERS cells of the file header, each reported through NOTE
   (OK FORMAT &rest ARGS). The graph is built again with
   CG:*EXTRA-PROJECT-PACKAGES* naming +TOOL-FILES+' packages, asked, and
   built once more as it was. HELD first: the graph as built by default has
   no node for crap's FILE-DEFS."
  (flet ((note (&rest args) (apply note args))
         (callers (name)
           (handler-case (multiple-value-list (cg "CALLERS" name))
             (error () (list nil nil)))))
    (note (null (first (callers "CRAP:FILE-DEFS")))
          "HELD: the graph built by default answers no caller of CRAP:FILE-DEFS (no tool package named)")
    (let ((extra (find-symbol "*EXTRA-PROJECT-PACKAGES*" "CODE-GRAPH")))
      (if (null extra)
          (note nil "CG:*EXTRA-PROJECT-PACKAGES* exists (decision of 2026-12-08)")
          (unwind-protect
               (progv (list extra) (list (mapcar #'car +tool-files+))
                 (let ((*standard-output* (make-broadcast-stream))) (cg "BUILD"))
                 ;; tool-packages: the compiler's edges among a tool's functions
                 (dolist (cell '(("CRAP:FILE-DEFS" "CRAP:COLLECT-DEFS")
                                 ("CRAP:READ-TLFS" "CRAP:FILE-DEFS")
                                 ("CORPUS-CACHE:MARKER-DIGEST" "CORPUS-CACHE:FILL-CORPUS")))
                   (destructuring-bind (callee caller) cell
                     (destructuring-bind (all dispatch) (callers callee)
                       (note (and (member caller all :test #'string=)
                                  (not (member caller dispatch :test #'string=)))
                             "tool-packages: ~a calls ~a by a compiler edge (callers: ~{~a~^ ~})"
                             caller callee all))))
                 (let ((impact (handler-case (cg "IMPACT" "CRAP:READ-TLFS") (error () nil))))
                   (note (member "CRAP:CC-RATCHET" impact :test #'string=)
                         "tool-packages: CRAP:CC-RATCHET is in the impact of CRAP:READ-TLFS (~d)" (length impact)))
                 ;; name-dispatch: a constant-name FIND-SYMBOL call is a :LATE-BOUND
                 ;; dispatch edge, in CALLERS' second value
                 (let ((late (cg "REGISTRY-EDGES" :late-bound)))
                   (dolist (cell '(("CRAP:CC-RATCHET" "CL-XML-VOCABULARIES/VERIFY:RUN-ALL")
                                   ("CRAP:EMIT-CC-CEILINGS" "LAND-FIX:TIGHTEN")
                                   ("CRAP:FUNCTIONS-OVER" "LAND-FIX:CRAP-MEASUREMENT")
                                   ("CORPUS-CACHE:MARKER-DIGEST" "CL-XML-VOCABULARIES/VERIFY:CORPUS-IDENTITY")
                                   ("GATE-RESULTS:TIMESTAMP" "CL-XML-VOCABULARIES/VERIFY:CALL-WITH-GATE-RESULTS")))
                     (destructuring-bind (callee caller) cell
                       (destructuring-bind (all dispatch) (callers callee)
                         (note (and (member caller dispatch :test #'string=)
                                    (find-if (lambda (e) (and (string= (first e) caller)
                                                              (string= (second e) callee)))
                                             late))
                               "name-dispatch: ~a calls ~a by looked-up name, a :LATE-BOUND edge in the ~
                                second value (callers: ~{~a~^ ~}; dispatch: ~{~a~^ ~})"
                               caller callee all dispatch))))))
            (let ((*standard-output* (make-broadcast-stream)))
              (handler-case (cg "BUILD") (error () nil))))))))

(defun local-copy-cells (note)
  "The LOCAL-COPIES cells of the file header, each through NOTE (OK FMT &rest
   ARGS): cg:hook-local-copies over src/ names fn:function-available's copy of
   *NAMED-FUNCTION-LOOKUP*; over a scratch source tree, a copy by value and a
   copy made a function object are listed and are hook sites of
   UNDECLARED-DISPATCH-SITES, a parameter is neither; with :LOCAL-COPY taken
   out of cg:*hook-binding-reads*, none is (the falsifier)."
  (let ((real (cg "HOOK-LOCAL-COPIES")))
    (funcall note (find-if (lambda (c) (and (equal (second c) "function-available")
                                            (search "*NAMED-FUNCTION-LOOKUP*" (fourth c))
                                            (eq (fifth c) :value) (sixth c)))
                           real)
             "cg:hook-local-copies names fn:function-available's copy of *NAMED-FUNCTION-LOOKUP* ~
              (by value, a declared dispatcher): ~d copies in src/~@[: ~s~]"
             (length real) (and (< (length real) 6) real)))
  (let* ((hook (intern "*SCRATCH-HOOK*" "CODE-GRAPH-ROOTS-TESTS"))
         (root (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "cg-local-copies-~36r/" (random (expt 36 8)))
                                 (uiop:temporary-directory))))
         (file (merge-pathnames "src/scratch.lisp" root)))
    (declare (ignorable hook))
    (unwind-protect
         (progn
           (ensure-directories-exist file)
           (with-open-file (out file :direction :output :if-exists :supersede)
             (write-string "(in-package #:code-graph-roots-tests)
(defun copy-by-value () (let ((h *scratch-hook*)) (funcall h 1)))
(defun copy-coerced () (let ((h (fdefinition *scratch-hook*))) (funcall h 1)))
(defun by-parameter (h) (funcall h 1))
" out))
           (flet ((read-scratch ()
                    (let ((copies (cg "HOOK-LOCAL-COPIES" :root root :refresh t))
                          (sites (cg "UNDECLARED-DISPATCH-SITES" :root root)))
                      (list (sort (mapcar (lambda (c) (list (second c) (fifth c))) copies)
                                  #'string< :key #'first)
                            (sort (mapcar #'second (remove :hook sites :key #'fourth :test-not #'eq))
                                  #'string<)))))
             (let ((with (read-scratch))
                   (without (let ((s (find-symbol "*HOOK-BINDING-READS*" "CODE-GRAPH")))
                              (progv (list s) (list (remove :local-copy (symbol-value s)))
                                (read-scratch)))))
               (funcall note (equal with '((("COPY-BY-VALUE" :value) ("COPY-COERCED" :function-object))
                                           ("COPY-BY-VALUE" "COPY-COERCED")))
                        "a scratch tree: a copy by value and a copy made a function object are listed ~
                         and are hook dispatch sites, a parameter neither; got ~s" with)
               (funcall note (equal without '(() ()))
                        "the same tree with :LOCAL-COPY out of cg:*hook-binding-reads*: none of them; got ~s"
                        without))))
      ;; (the next reader of src/ takes its census again: the cached one is the scratch root's)
      (uiop:delete-directory-tree root :validate (lambda (p) (search "cg-local-copies-" (namestring p)))
                                       :if-does-not-exist :ignore))))

(defun check (&key verbose)
  "(values PASS FAIL): the ROOTS and DOORS cells of the file header."
  (let ((pass 0) (fail 0))
    (flet ((note (ok fmt &rest args)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok fmt args))))
      (if (not (ensure-graph))
          (note nil "the code graph, its evaluation roots and Schematron load, and the graph builds")
          (flet ((in-reach (name languages)
                   (member name (cg "EVALUATION-REACH" languages) :test #'string=)))
            ;; ROOTS
            (multiple-value-bind (rows absent) (cg "EVALUATION-ENTRIES")
              (note (and (null absent)
                         (equal (mapcar #'first rows)
                                '("XPath" "XQuery" "XSLT" "Schematron" "SPARQL" "XPointer" "XInclude")))
                    "every evaluation entry of the seven languages is in the image~@[; absent ~{~a~^, ~}~]" absent))
            (note (and (in-reach "CL-XML-VOCABULARIES/SCHEMATRON:STAGE" '("Schematron"))
                       (not (in-reach "CL-XML-VOCABULARIES/SCHEMATRON:STAGE" '("XPath" "XQuery" "XSLT"))))
                  "SCHEMATRON::STAGE (*STAGES*' writer): Schematron's reach, not XPath's, XQuery's or XSLT's")
            (note (in-reach "com.afluentlife.sparql-fn:bnode" '("SPARQL"))
                  "SPARQL's BNODE (*BNODE-NAMED-CACHE*'s writer): SPARQL's reach, its builtins a library home")
            (note (in-reach "CL-XML-VOCABULARIES/XQUERY:DERIVED-EXTENSION-PRODUCTION" '("XQuery"))
                  "XQUERY::DERIVED-EXTENSION-PRODUCTION (the grammar extension's writer): XQuery's reach")
            ;; DESIGNATORS (decision of 2026-12-08, internal record of 2026-12-08)
            (flet ((asked (designator)
                     ;; (values CALLERS NIL), or (values NIL REPORT) when cg: signals
                     (handler-case (values (cg "CALLERS" designator) nil)
                       (error (c) (values nil (princ-to-string c)))))
                   (names (report &rest parts)
                     (and report (every (lambda (p) (search p report)) parts))))
              (multiple-value-bind (callers report) (asked "cl-xml-vocabularies/dom::SD-PARENTS")
                (note (names report "\"cl-xml-vocabularies/dom::SD-PARENTS\"" "no package" "\"cl-xml-vocabularies/dom\"")
                      "a designator naming no package, \"cl-xml-vocabularies/dom::SD-PARENTS\" (internal record of 2026-12-08's), ~
                       is refused naming the package; got ~:[~d callers~;~*~a~]" report (length callers) report))
              (multiple-value-bind (callers report) (asked "CL-XML-VOCABULARIES/DOM::NO-SUCH-FUNCTION-PLAN-0957")
                (note (names report "\"CL-XML-VOCABULARIES/DOM::NO-SUCH-FUNCTION-PLAN-0957\"" "no symbol"
                             "\"NO-SUCH-FUNCTION-PLAN-0957\"")
                      "a designator naming a package without its symbol is refused naming the symbol; ~
                       got ~:[~d callers~;~*~a~]" report (length callers) report))
              (multiple-value-bind (callers report) (asked "CL-XML-VOCABULARIES/DOM::SD-PARENTS")
                (note (and (null report) (>= (length callers) 12))
                      "CL-XML-VOCABULARIES/DOM::SD-PARENTS answers its callers (12+, internal record of 2026-12-08): ~
                       ~d~@[, refused: ~a~]" (length callers) report))
              (multiple-value-bind (callers report) (asked "com.afluentlife.sparql-fn::bnode")
                (note (and (null report) callers
                           (equal callers (cg "CALLERS" (find-symbol "bnode" "com.afluentlife.sparql-fn"))))
                      "a lower-case package name, com.afluentlife.sparql-fn::bnode, answers as its symbol: ~
                       ~d~@[, refused: ~a~]" (length callers) report))
              (let ((refusal (handler-case (progn (cg "CALLERS" "FILTER") nil) (error (c) c))))
                (note (and refusal (typep refusal (find-symbol "AMBIGUOUS-NAME" "CODE-GRAPH"))
                           (>= (length (funcall (find-symbol "AMBIGUOUS-NAME-CANDIDATES" "CODE-GRAPH") refusal)) 2))
                      "a bare ambiguous name, FILTER, is still refused as AMBIGUOUS-NAME; got ~a" refusal))
              ;; FUNCTION-PREFIXES (decision of 2026-12-08, internal record of 2026-12-08): a function namespace's prefix names its home
              (dolist (designator '("fn:abs" "math:sqrt" "map:get" "array:size"))
                (let* ((colon (position #\: designator))
                       (home (cg "%FUNCTION-NAMESPACE-HOME" (subseq designator 0 colon)))
                       (symbol (and home (find-symbol (subseq designator (1+ colon)) home))))
                  (multiple-value-bind (callers report) (asked designator)
                    (note (and (null report) symbol callers (equal callers (cg "CALLERS" symbol)))
                          "~a answers its callers from its home (~a), as its symbol: ~d~@[, refused: ~a~]"
                          designator home (length callers) report))))
              (multiple-value-bind (callers report) (asked "nosuch:foo")
                (note (names report "\"nosuch:foo\"" "no package" "\"nosuch\"")
                      "a prefix that is neither a package nor a function namespace, nosuch:foo, is refused ~
                       naming the package; got ~:[~d callers~;~*~a~]" report (length callers) report))
              (multiple-value-bind (callers report) (asked "fn:no-such-function-plan-0966")
                (note (names report "\"fn:no-such-function-plan-0966\"" "no symbol" "\"no-such-function-plan-0966\"")
                      "fn:no-such-function-plan-0966 is refused naming the symbol absent from fn's home; ~
                       got ~:[~d callers~;~*~a~]" report (length callers) report)))
            ;; TGRAPH-DESIGNATORS (decision of 2026-12-08, internal record of 2026-12-08)
            (if (not (ensure-type-graph))
                (note nil "tgraph loads and its type graph builds")
                (flet ((asked (query designator)
                         ;; (values ANSWER NIL), or (values NIL REPORT) when tgraph: signals
                         (handler-case (values (tg query designator) nil)
                           (error (c) (values nil (princ-to-string c)))))
                       (names (report &rest parts)
                         (and report (every (lambda (p) (search p report)) parts))))
                  (dolist (cell '(("DISPATCHERS-ON" "cl-xml-vocabularies/dom::OCTET-SINK" "no package"
                                   "\"cl-xml-vocabularies/dom\"")
                                  ("DISPATCHERS-ON" "CL-XML-VOCABULARIES/DOM::NO-SUCH-CLASS-PLAN-0964" "no symbol"
                                   "\"NO-SUCH-CLASS-PLAN-0964\"")
                                  ("SUBTYPES" "CL-XML-VOCABULARIES/DOM::SD-PARENTS" "no class")
                                  ("METHODS-OF" "CL-XML-VOCABULARIES/DOM::NO-SUCH-GF-PLAN-0964" "no symbol"
                                   "\"NO-SUCH-GF-PLAN-0964\"")
                                  ("METHODS-OF" "CL-XML-VOCABULARIES/DOM::SD-PARENTS" "no generic function")))
                    (destructuring-bind (query designator &rest parts) cell
                      (multiple-value-bind (answer report) (asked query designator)
                        (note (apply #'names report (format nil "~s" designator) parts)
                              "tgraph:~(~a~) ~s is refused naming what is missing (~{~a~^ ~}); ~
                               got ~:[~d answers~;~*~a~]" query designator parts report (length answer) report))))
                  (multiple-value-bind (answer report) (asked "DISPATCHERS-ON" "CL-XML-VOCABULARIES/DOM:OCTET-SINK")
                    (note (and (null report) answer (equal answer (tg "DISPATCHERS-ON" "OCTET-SINK")))
                          "tgraph:dispatchers-on CL-XML-VOCABULARIES/DOM:OCTET-SINK answers as before (56 at ~
                           1fa70796c, as its bare name): ~d~@[, refused: ~a~]" (length answer) report))
                  (note (every (lambda (query)
                                 (multiple-value-bind (answer report) (asked query "CL-XML-VOCABULARIES/DOM:OCTET-SINK")
                                   (and (null report) answer (equal answer (tg query "OCTET-SINK")))))
                               '("METHODS-ON" "SUBTYPES" "SUPERTYPES" "SLOTS"))
                        "tgraph:methods-on, subtypes, supertypes and slots over CL-XML-VOCABULARIES/DOM:OCTET-SINK ~
                         answer as its bare name (56, 1, 1, 34 at 1fa70796c)")
                  (multiple-value-bind (answer report) (asked "METHODS-OF" "CL-XML-VOCABULARIES/DOM:%SINK-ATTRIBUTE")
                    (note (and (null report) answer
                               (equal answer (tg "METHODS-OF" (find-symbol "%SINK-ATTRIBUTE" "CL-XML-VOCABULARIES/DOM"))))
                          "tgraph:methods-of CL-XML-VOCABULARIES/DOM:%SINK-ATTRIBUTE answers its methods (6 at ~
                           1fa70796c), as its symbol: ~d~@[, refused: ~a~]" (length answer) report))
                  (multiple-value-bind (answer report) (asked "METHODS-OF" "com.afluentlife.fn::ceiling")
                    (note (and (null report)
                               (equal answer (tg "METHODS-OF" (find-symbol "ceiling" "com.afluentlife.fn"))))
                          "a lower-case package name, tgraph:methods-of com.afluentlife.fn::ceiling, resolves ~
                           as its symbol~@[; refused: ~a~]" report))
                  ;; FUNCTION-PREFIXES of tgraph (decision of 2026-12-08): METHODS-OF's fn: names fn's home
                  (multiple-value-bind (answer report) (asked "METHODS-OF" "fn:ceiling")
                    (note (and (null report)
                               (equal answer (tg "METHODS-OF" (find-symbol "ceiling" "com.afluentlife.fn"))))
                          "tgraph:methods-of fn:ceiling resolves in fn's home, as its symbol~@[; refused: ~a~]" report))
                  (multiple-value-bind (answer report) (asked "METHODS-OF" "nosuch:ceiling")
                    (note (names report "\"nosuch:ceiling\"" "no package" "\"nosuch\"")
                          "tgraph:methods-of nosuch:ceiling is refused naming the package; ~
                           got ~:[~d answers~;~*~a~]" report (length answer) report))
                  ;; TGRAPH-BARE-AND-PACKAGE (decisions of 2026-12-08, 2026-12-08, internal record of 2026-12-08)
                  (multiple-value-bind (answer report) (asked "METHODS-OF" "%sink-attribute")
                    (note (and (null report) answer
                               (equal answer (tg "METHODS-OF" "CL-XML-VOCABULARIES/DOM:%SINK-ATTRIBUTE")))
                          "tgraph:methods-of a unique bare name, %sink-attribute, answers as its qualified ~
                           name (6 methods): ~d~@[, refused: ~a~]" (length answer) report))
                  (multiple-value-bind (answer report) (asked "METHODS-OF" "NO-SUCH-GF-PLAN-0966")
                    (note (names report "\"NO-SUCH-GF-PLAN-0966\"" "no project generic function")
                          "tgraph:methods-of an absent bare name is refused; got ~:[~d answers~;~*~a~]"
                          report (length answer) report))
                  ;; no project generic function's name is ambiguous today (783 unique, internal record of 2026-12-08 s0):
                  ;; two scratch packages under *PACKAGE-PREFIX* each hold one, removed after
                  (let ((made (mapcar (lambda (suffix)
                                        (let ((name (format nil "CL-XML-VOCABULARIES/PLAN-0966-SCRATCH-~a" suffix)))
                                          (or (find-package name) (make-package name :use '()))))
                                      '("A" "B"))))
                    (unwind-protect
                         (progn
                           (dolist (p made)
                             (ensure-generic-function (intern "SAME-NAME-PLAN-0966" p) :lambda-list '(x)))
                           (multiple-value-bind (answer report) (asked "METHODS-OF" "SAME-NAME-PLAN-0966")
                             (note (names report "\"SAME-NAME-PLAN-0966\"" "ambiguous"
                                          "CL-XML-VOCABULARIES/PLAN-0966-SCRATCH-A"
                                          "CL-XML-VOCABULARIES/PLAN-0966-SCRATCH-B")
                                   "tgraph:methods-of a bare name two project generic functions have is refused ~
                                    naming both; got ~:[~d answers~;~*~a~]" report (length answer) report)))
                      (dolist (p made)
                        (let ((s (find-symbol "SAME-NAME-PLAN-0966" p))) (when s (fmakunbound s)))
                        (delete-package p))))
                  (multiple-value-bind (answer report) (asked "CLASSES-IN" "NO-SUCH-PACKAGE-PLAN-0966")
                    (note (names report "\"NO-SUCH-PACKAGE-PLAN-0966\"" "no package")
                          "tgraph:classes-in a name that is no package is refused; got ~:[~d answers~;~*~a~]"
                          report (length answer) report))
                  (multiple-value-bind (answer report) (asked "CLASSES-IN" "cl-xml-vocabularies/dom")
                    (note (names report "\"cl-xml-vocabularies/dom\"" "no package")
                          "tgraph:classes-in cl-xml-vocabularies/dom (no package: names are case-sensitive) ~
                           is refused; got ~:[~d answers~;~*~a~]" report (length answer) report))
                  (multiple-value-bind (answer report) (asked "CLASSES-IN" "CL-XML-VOCABULARIES/DOM")
                    (note (and (null report) (>= (length answer) 100)
                               (every (lambda (c) (eql 0 (search "CL-XML-VOCABULARIES/DOM:" c))) answer))
                          "tgraph:classes-in CL-XML-VOCABULARIES/DOM answers its classes (124 at 3cf2c92b6): ~
                           ~d~@[, refused: ~a~]" (length answer) report))
                  (multiple-value-bind (answer report) (asked "CLASSES-IN" "com.afluentlife.fn")
                    (note (and (null report) (null answer))
                          "tgraph:classes-in com.afluentlife.fn, a package outside *PACKAGE-PREFIX*, answers ~
                           none: ~d~@[, refused: ~a~]" (length answer) report))))
            ;; LOCAL-COPIES (decision of 2026-12-06)
            (local-copy-cells #'note)
            ;; DOORS
            (note (door-edge-p "HEDDLE:CHAR-PROPERTY-TEST" "CL-XML-VOCABULARIES/TEXT:HEDDLE-PROPERTY-TEST")
                  "an encapsulation edge: HEDDLE::CHAR-PROPERTY-TEST -> TEXT::HEDDLE-PROPERTY-TEST")
            (note (door-edge-p "HEDDLE:CONTEXT-CHARSETS" "CL-XML-VOCABULARIES/TEXT:HEDDLE-CONTEXT-CHARSETS")
                  "an encapsulation edge: HEDDLE::CONTEXT-CHARSETS -> TEXT::HEDDLE-CONTEXT-CHARSETS")
            (dolist (target '("CL-XML-VOCABULARIES/TEXT:SEAM-WORD-TEST" "CL-XML-VOCABULARIES/TEXT:SEAM-CASE-FOLDS"))
              (note (find target (cg "REGISTRY-EDGES" :door) :key #'second :test #'string=)
                    "a hook edge from a heddle function reading its special to ~a" target))
            (dolist (target '("CL-XML-VOCABULARIES/TEXT:HEDDLE-PROPERTY-TEST"
                              "CL-XML-VOCABULARIES/TEXT:HEDDLE-CONTEXT-CHARSETS"
                              "CL-XML-VOCABULARIES/TEXT:SEAM-WORD-TEST" "CL-XML-VOCABULARIES/TEXT:SEAM-CASE-FOLDS"
                              "CL-XML-VOCABULARIES/TEXT:SEAM-CHARSET"))
              (note (in-reach target '("XPath")) "the door's ~a: XPath's reach" target))
            ;; decision of 2026-11-25: no door starts in code-tools' own packages
            (let* ((tools (code-tools-packages))
                   (in-tools (lambda (name) (member name tools :test #'string=)))
                   (uncovered (remove-if (lambda (p) (member p (cg "*DOOR-EXCLUDED-PACKAGES*") :test #'string=))
                                         tools))
                   (starts (remove-if-not (lambda (s) (funcall in-tools (package-name (symbol-package s))))
                                          (cg "*DOOR-STARTS*")))
                   (edges (remove-if-not (lambda (e) (funcall in-tools (subseq (first e) 0 (or (position #\: (first e)) 0))))
                                         (cg "REGISTRY-EDGES" :door))))
              (note (and (member "CODE-GRAPH" tools :test #'string=) (cg "*DOOR-STARTS*")
                         (null uncovered) (null starts) (null edges))
                    "no door start, and no door edge's caller, in code-tools' own packages~
                     ~@[; not excluded:~{ ~a~}~]~@[; starts:~{ ~a~}~]~@[; ~d edges~]"
                    uncovered (mapcar #'symbol-name starts) (and edges (length edges))))
            ;; TOOL-CALLERS (decision of 2026-12-08, internal record of 2026-12-09)
            (if (ensure-tools)
                (tool-callers #'note)
                (note nil "the gate's code and the tools crap, land-fix, corpus-cache and gate-results load")))))
    (values pass fail)))

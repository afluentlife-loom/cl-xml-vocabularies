;;;; test/code-graph-roots-tests.lisp — the code graph's evaluation roots
;;;; and its door edges (tools/code-graph.lisp; internal record plan-0524, decision 856).
;;;;
;;;;   ROOTS   every row of CG:*EVALUATION-ENTRIES* is in the image — XPath,
;;;;           XQuery, XSLT, Schematron, SPARQL, XPointer, XInclude — and a
;;;;           writer only one entry's reach holds is reached:
;;;;           SCHEMATRON::STAGE from Schematron's and not from the three
;;;;           internal record plan-0507 rooted at; SPARQL's BNODE (a builtin of
;;;;           com.afluentlife.sparql-fn, a function library home by
;;;;           CG:*FUNCTION-HOME-TABLES*) from SPARQL's; the grammar
;;;;           extension's DERIVED-EXTENSION-PRODUCTION from XQuery's.
;;;;   DOORS   heddle's two encapsulations are edges from the function
;;;;           encapsulated to the wrapper, its two hooks edges from the
;;;;           functions reading them to the seam's function, and the five
;;;;           door targets are in XPath's reach (fn:matches, through
;;;;           heddle's own calls). Known-bad: at 3f97fce0, the graph
;;;;           before internal record plan-0524 declared no entries, reached BNODE and the
;;;;           five door targets from no entry, and STAGE from Schematron's
;;;;           alone (internal record plan-0524/s1-census.txt); each repair removed alone
;;;;           reddens its cells here (internal record plan-0524/s3-falsify.txt).
;;;;   TOOLS   no door path starts, and no door edge's caller is, in a
;;;;           package of the code-tools system's own files (read from its
;;;;           definition), and each of them is in
;;;;           CG:*DOOR-EXCLUDED-PACKAGES* (decision 880). Known-bad: at
;;;;           d0d35514 nine CODE-GRAPH functions were starts and 30 door
;;;;           edges ran between the tool's own functions
;;;;           (internal record plan-0530/s1-doors.txt).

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
;; loaded, no loaded one reloaded (internal record plan-0606, decision 1023)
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
            ;; decision 880: no door starts in code-tools' own packages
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
                    uncovered (mapcar #'symbol-name starts) (and edges (length edges)))))))
    (values pass fail)))

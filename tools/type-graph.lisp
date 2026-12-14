;;;; type-graph.lisp — RDF type/method graph over the live SBCL image.
;;;;
;;;; The CLOS-MOP sibling of code-graph. Where code-graph harvests the
;;;; CALL graph (function -> function, via sb-introspect:who-calls), this
;;;; harvests the TYPE/DISPATCH graph (class -> superclass, generic-
;;;; function -> method -> specializer-class) from the CLOS MOP, into the
;;;; SAME RDF model, queryable with the SAME SPARQL engine.
;;;;
;;;; It deliberately shares code-graph's function IRI scheme
;;;; (urn:clfn:PKG:NAME) so a generic function is the SAME node in both
;;;; graphs — load both and call-graph + type-graph join on it.
;;;;
;;;; Built to answer the structural questions the XML-is-Lisp / functions-
;;;; as-methods-on-XDM-types design raises, e.g.:
;;;;   - the subtype tree under an XDM atomic base type
;;;;   - which generic functions dispatch on xs:integer
;;;;   - what methods specialise on a given type
;;;; — questions neither the call graph (functions) nor source-map
;;;; (packages/files/defs) could express.
;;;;
;;;; USAGE
;;;;   (load "tools/code-graph.lisp")   ; optional — for the join
;;;;   (load "tools/type-graph.lisp")
;;;;   (asdf:load-system :cl-xml-vocabularies)   ; classes must be loaded
;;;;   (tgraph:build)                          ; tgraph:, not tg: (trivial-garbage)
;;;;   (tgraph:subtypes "XPATH-ATOMIC")        ; transitive subclasses
;;;;   (tgraph:supertypes "XPATH-INTEGER")     ; transitive superclasses
;;;;   (tgraph:methods-on "XPATH-INTEGER")     ; methods specialising on it
;;;;   (tgraph:dispatchers-on "XPATH-INTEGER") ; gfs that dispatch on it
;;;;   (tgraph:dispatchers-on "CL-XML-VOCABULARIES/DOM:OCTET-SINK") ; PKG:NAME
;;;;                                           ; a PKG no package is, a NAME not in
;;;;                                           ;   it, or no class / generic function
;;;;                                           ;   (METHODS-OF) is REFUSED (tgraph:
;;;;                                           ;   unresolved-designator), never NIL
;;;;   (tgraph:slots "XPATH-DECIMAL")
;;;;   (tgraph:report)
;;;;   (tgraph:query "SELECT ...")

(defpackage #:type-graph
  (:use #:cl)
  (:nicknames #:tgraph)   ; #:tg is taken by trivial-garbage
  (:local-nicknames
   (#:rdf    #:cl-xml-vocabularies/rdf)
   (#:sparql #:cl-xml-vocabularies/sparql))
  (:export #:build #:*graph* #:query #:*package-prefix*
           #:subtypes #:supertypes #:slots
           #:methods-on #:dispatchers-on #:methods-of
           #:classes-in #:report
           #:class-iri #:gf-iri #:unresolved-designator))

(in-package #:type-graph)

;; Present at compile time (read here) and load time (fasl references it).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

(defparameter *package-prefix* "CL-XML-VOCABULARIES"
  "Only classes / generic functions whose home package name starts with
   this prefix are treated as project definitions. Rebind to analyse a
   different system.")

(defvar *graph* nil "Most recently built type graph. Populated by BUILD.")

;;; ── IRI scheme ─────────────────────────────────────────────────────
;;; Class:            urn:clclass:<PKG>:<NAME>
;;; Generic function: urn:clfn:<PKG>:<NAME>     (SHARED with code-graph)
;;; Method:           urn:clmethod:<PKG>:<NAME>:<spec,spec,…>
;;; Predicates:       urn:cltg:subclass-of | in-package | has-slot
;;;                 | has-method | specializes-on | dispatches-on

(defparameter *subclass-pred*    "urn:cltg:subclass-of")
(defparameter *in-package-pred*  "urn:cltg:in-package")
(defparameter *has-slot-pred*    "urn:cltg:has-slot")
(defparameter *has-method-pred*  "urn:cltg:has-method")
(defparameter *specializes-pred* "urn:cltg:specializes-on")
(defparameter *dispatches-pred*  "urn:cltg:dispatches-on")

(defun starts-with (prefix s)
  (and (>= (length s) (length prefix)) (string= prefix s :end2 (length prefix))))

(defun qsym (sym) (values (package-name (symbol-package sym)) (symbol-name sym)))

(defun class-iri (class)
  "IRI for a CLASS object (NIL for anonymous classes)."
  (let ((n (class-name class)))
    (when (and n (symbol-package n))
      (multiple-value-bind (pkg name) (qsym n)
        (format nil "urn:clclass:~A:~A" pkg name)))))

(defun gf-iri-from-name (name)
  "Function IRI for a generic-function name (a symbol, or (setf sym))."
  (cond
    ((symbolp name)
     (when (symbol-package name)
       (multiple-value-bind (pkg n) (qsym name)
         (format nil "urn:clfn:~A:~A" pkg n))))
    ((and (consp name) (eq (car name) 'setf) (symbolp (cadr name)))
     (multiple-value-bind (pkg n) (qsym (cadr name))
       (format nil "urn:clfn:~A:(SETF ~A)" pkg n)))))

(defun gf-iri (gf) (gf-iri-from-name (sb-mop:generic-function-name gf)))

(defun specializer->string (spec)
  "Readable token for a method specializer (class name or EQL object)."
  (cond
    ((typep spec 'sb-mop:eql-specializer)
     (format nil "EQL(~A)" (sb-mop:eql-specializer-object spec)))
    ((class-name spec) (symbol-name (class-name spec)))
    (t "?")))

(defun specializer-class-iri (spec)
  "Class IRI for a class specializer, or NIL for EQL / the catch-all T."
  (when (and (typep spec 'class)
             (not (eq spec (find-class t))))
    (class-iri spec)))

(defun iri->short (iri)
  "Strip a known urn: prefix for readable output."
  (let ((s (if (stringp iri) iri (princ-to-string iri))))
    (dolist (p '("urn:clclass:" "urn:clmethod:" "urn:clfn:") s)
      (when (starts-with p s) (return (subseq s (length p)))))))

;;; ── Harvest ────────────────────────────────────────────────────────

(defun project-packages ()
  (remove-if-not (lambda (p) (starts-with *package-prefix* (package-name p)))
                 (list-all-packages)))

(defun project-classes ()
  (let ((acc '()))
    (dolist (p (project-packages))
      (do-symbols (s p)
        (when (eq (symbol-package s) p)
          (let ((c (find-class s nil)))
            (when c (pushnew c acc))))))
    acc))

(defun project-generic-functions ()
  (let ((acc '()))
    (dolist (p (project-packages))
      (do-symbols (s p)
        (when (and (eq (symbol-package s) p)
                   (fboundp s)
                   (typep (fdefinition s) 'generic-function))
          (pushnew (fdefinition s) acc))))
    acc))

(defun build ()
  "Harvest the project type/dispatch graph into *GRAPH* from the CLOS MOP."
  (let ((g (rdf:make-graph)))
    (labels ((add (s p o) (when (and s o) (rdf:graph-add-triple g s p o))))
      ;; Classes: package membership, direct superclass edges, direct slots.
      (dolist (c (project-classes))
        (let ((ci (class-iri c)))
          (when ci
            (add ci *in-package-pred*
                 (rdf:plain-literal (package-name (symbol-package (class-name c)))))
            (dolist (super (sb-mop:class-direct-superclasses c))
              (add ci *subclass-pred* (class-iri super)))
            (dolist (slot (ignore-errors (sb-mop:class-direct-slots c)))
              (add ci *has-slot-pred*
                   (rdf:plain-literal (symbol-name (sb-mop:slot-definition-name slot))))))))
      ;; Generic functions: methods, and their (non-T) class specializers.
      (dolist (gf (project-generic-functions))
        (let ((gi (gf-iri gf)))
          (when gi
            (multiple-value-bind (pkg name) (qsym (let ((n (sb-mop:generic-function-name gf)))
                                                    (if (consp n) (cadr n) n)))
              (dolist (m (sb-mop:generic-function-methods gf))
                (let* ((specs (sb-mop:method-specializers m))
                       (mi (format nil "urn:clmethod:~A:~A:~{~A~^,~}"
                                   pkg name (mapcar #'specializer->string specs))))
                  (add gi *has-method-pred* mi)
                  (dolist (spec specs)
                    (let ((sci (specializer-class-iri spec)))
                      (when sci
                        (add mi *specializes-pred* sci)
                        (add gi *dispatches-pred* sci)))))))))))
    (setf *graph* g)))

;;; ── Query helpers ──────────────────────────────────────────────────

(defun query (sparql-string)
  "Run SPARQL-STRING against *GRAPH*; return raw solutions."
  (unless *graph* (build))
  (sparql:eval-s-sparql (sparql:parse-sparql sparql-string) :graph *graph*))

(defun %iris-of (solutions var)
  (loop for sol in solutions
        for term = (cdr (assoc var sol :test #'string=))
        when term collect (iri->short term)))

(define-condition unresolved-designator (error)
  ((designator :initarg :designator :reader unresolved-designator-designator)
   (package :initarg :package :reader unresolved-designator-package)
   (symbol :initarg :symbol :initform nil :reader unresolved-designator-symbol)
   (kind :initarg :kind :initform nil :reader unresolved-designator-kind))
  (:report (lambda (c s)
             (let ((d (unresolved-designator-designator c)) (p (unresolved-designator-package c))
                   (sym (unresolved-designator-symbol c)) (kind (unresolved-designator-kind c)))
               (cond ((null kind)
                      (format s "~S names no package ~S (no package has that name or nickname; ~
                                 names are case-sensitive)" d p))
                     ((stringp sym) (format s "~S names no ~A: no symbol ~S in package ~A" d kind sym p))
                     (t (format s "~S names no ~A: ~S is not one" d kind sym))))))
  (:documentation
   "A class or generic-function DESIGNATOR refused by %DESIGNATED (decision
    2089, internal record of 2026-12-08): PACKAGE is no package's name or nickname; or SYMBOL (a
    string: the NAME as written) is not present in it; or SYMBOL (a symbol, or
    (SETF symbol)) names no KIND (\"class\", \"generic function\"). Until then
    such a designator was turned into an IRI as written and answered NIL, as
    for a class nothing dispatches on. code-graph's CG:UNRESOLVED-DESIGNATOR
    (decision of 2026-12-08) is its sibling, not its parent: tgraph loads without cg,
    and cg's report names a missing function, not a missing class."))

(defun %function-namespace-home (prefix)
  "The home package of the standard function namespace PREFIX (fn, math,
   map, array) by the engine's own doors, read at run time, or NIL without
   the engine — code-graph's %FUNCTION-NAMESPACE-HOME, held here since
   tgraph loads without cg (decision of 2026-12-08)."
  (let ((dom (find-package "CL-XML-VOCABULARIES/DOM"))
        (engine (find-package "CL-XML-VOCABULARIES/EVAL")))
    (when (and dom engine)
      (let ((rows (find-symbol "STANDARD-NAMESPACES" dom))
            (home (find-symbol "FUNCTION-NAMESPACE-PACKAGE" engine)))
        (when (and rows home (fboundp rows) (fboundp home))
          (let ((uri (cdr (assoc prefix (funcall rows :functions) :test #'string=))))
            (and uri (ignore-errors (funcall home uri)))))))))

(defun %designated (designator kind test &optional homes)
  "The symbol, or (SETF symbol), a qualified DESIGNATOR PKG:NAME or PKG::NAME
   names — NAME as written, present in the package FIND-PACKAGE gives for PKG
   (a name or a nickname, as written: com.afluentlife.fn is lower-case) or,
   with HOMES (a function designator's: METHODS-OF) and no package of that
   name, in the home of the function namespace PKG is the prefix of (fn,
   math, map, array; decision of 2026-12-08) — when TEST holds of it. Otherwise an
   UNRESOLVED-DESIGNATOR naming what is missing: the package, the symbol,
   or the KIND (decision of 2026-12-08)."
  (let* ((colon (position #\: designator))
         (prefix (subseq designator 0 colon))
         (local (string-left-trim ":" (subseq designator colon)))
         (setf-p (and (starts-with "(SETF " local) (char= #\) (char local (1- (length local))))))
         (package (or (find-package prefix)
                      (and homes (%function-namespace-home prefix))
                      (error 'unresolved-designator :designator designator :package prefix)))
         (sym-name (if setf-p (string-trim " " (subseq local 6 (1- (length local)))) local))
         (sym (multiple-value-bind (s status) (find-symbol sym-name package)
                (if status s (error 'unresolved-designator :designator designator :package prefix
                                                           :symbol sym-name :kind kind))))
         (name (if setf-p (list 'setf sym) sym)))
    (if (funcall test name)
        name
        (error 'unresolved-designator :designator designator :package prefix :symbol name :kind kind))))

(defun %resolve-class (name)
  "Bare NAME -> class IRI. A symbol is used directly; PKG:NAME or PKG::NAME
   names the class of the symbol %DESIGNATED finds, and is REFUSED
   (UNRESOLVED-DESIGNATOR) when the package, the symbol or the class is
   absent (decision of 2026-12-08) — it answered NIL; a bare string is matched by
   class-name across project classes, ambiguity is an ERROR (qualify it),
   mirroring code-graph's discipline."
  (cond
    ((symbolp name) (class-iri (find-class name)))
    ((find #\: name)
     (class-iri (find-class (%designated name "class" (lambda (s) (and (symbolp s) (find-class s nil)))))))
    (t (let ((hits (remove-if-not
                     (lambda (c) (and (class-name c)
                                      (string-equal name (symbol-name (class-name c)))))
                     (project-classes))))
         (cond
           ((null hits) (error "no project class named ~S (try PKG:NAME)" name))
           ((= 1 (length hits)) (class-iri (first hits)))
           (t (error "~S is ambiguous across ~D classes — qualify it:~%~{  ~A~%~}"
                     name (length hits)
                     (mapcar (lambda (c) (iri->short (class-iri c))) hits))))))))

(defun subtypes (name)
  "Transitive subclasses of NAME (everything below it in the hierarchy)."
  (sort (%iris-of
          (query (format nil "SELECT DISTINCT ?c WHERE { ?c <~A>+ <~A> . }"
                         *subclass-pred* (%resolve-class name)))
          "c")
        #'string<))

(defun supertypes (name)
  "Transitive superclasses of NAME (its ancestry)."
  (sort (%iris-of
          (query (format nil "SELECT DISTINCT ?c WHERE { <~A> <~A>+ ?c . }"
                         (%resolve-class name) *subclass-pred*))
          "c")
        #'string<))

(defun slots (name)
  "Direct slot names declared on class NAME."
  (sort (loop for sol in (query (format nil "SELECT ?s WHERE { <~A> <~A> ?s . }"
                                        (%resolve-class name) *has-slot-pred*))
              for term = (cdr (assoc "s" sol :test #'string=))
              when term collect (rdf:literal-lexical-form term))
        #'string<))

(defun methods-on (name)
  "Methods that specialise (any argument position) on class NAME."
  (sort (%iris-of
          (query (format nil "SELECT DISTINCT ?m WHERE { ?m <~A> <~A> . }"
                         *specializes-pred* (%resolve-class name)))
          "m")
        #'string<))

(defun dispatchers-on (name)
  "Generic functions with at least one method dispatching on class NAME.

   Unit: one entry per GENERIC FUNCTION, however many of its methods
   dispatch on NAME; METHODS-ON counts methods, one entry each."
  (sort (%iris-of
          (query (format nil "SELECT DISTINCT ?gf WHERE { ?gf <~A> <~A> . }"
                         *dispatches-pred* (%resolve-class name)))
          "gf")
        #'string<))

(defun %resolve-gf (name)
  "Bare NAME (a string, no colon) -> the IRI of the one project generic
   function whose symbol-name it is, matched as %RESOLVE-CLASS matches a bare
   class name (decision of 2026-12-08): none is an ERROR, and so is more than one
   (qualify it) — it built \"urn:clfn:\" + NAME, which names no node, and
   answered NIL whatever NAME was (internal record of 2026-12-08 Q2)."
  (let ((hits (remove-if-not (lambda (gf)
                               (let ((n (sb-mop:generic-function-name gf)))
                                 (and (symbolp n) (string-equal name (symbol-name n)))))
                             (project-generic-functions))))
    (cond
      ((null hits) (error "no project generic function named ~S (try PKG:NAME)" name))
      ((= 1 (length hits)) (gf-iri (first hits)))
      (t (error "~S is ambiguous across ~D generic functions — qualify it:~%~{  ~A~%~}"
                name (length hits) (mapcar (lambda (gf) (iri->short (gf-iri gf))) hits))))))

(defun methods-of (gf-name)
  "Methods of generic function GF-NAME (a string PKG:NAME, PKG::NAME or
   PKG:(SETF NAME), PKG a package or a function namespace's prefix, fn:
   naming fn's home (decision of 2026-12-08); a bare name, matched across the
   project's generic functions by %RESOLVE-GF (decision of 2026-12-08); or a symbol).
   One naming no package, no symbol or no generic function is REFUSED
   (UNRESOLVED-DESIGNATOR, decision of 2026-12-08), and a bare name none or more than
   one project generic function has is an error: each answered NIL."
  (let* ((gf-p (lambda (n) (and (fboundp n) (typep (fdefinition n) 'generic-function))))
         (gi (cond ((and (stringp gf-name) (not (find #\: gf-name)))
                    (%resolve-gf gf-name))
                   ((stringp gf-name) (gf-iri-from-name (%designated gf-name "generic function" gf-p t)))
                   ((funcall gf-p gf-name) (gf-iri-from-name gf-name))
                   (t (error 'unresolved-designator
                             :designator gf-name :symbol gf-name :kind "generic function"
                             :package (and (symbol-package gf-name)
                                           (package-name (symbol-package gf-name))))))))
    (sort (%iris-of
            (query (format nil "SELECT ?m WHERE { <~A> <~A> ?m . }"
                           gi *has-method-pred*))
            "m")
          #'string<)))

(defun classes-in (package-name)
  "All project classes whose home package is the one FIND-PACKAGE gives for
   PACKAGE-NAME (a name or a nickname, as written), compared by its real
   name; a name no package has is REFUSED (UNRESOLVED-DESIGNATOR, decision
   2117) — it was upcased and answered NIL, as for a package with no class.
   A package outside *PACKAGE-PREFIX* (com.afluentlife.fn) answers none: its
   classes are no nodes."
  (let ((package (or (find-package package-name)
                     (error 'unresolved-designator :designator package-name :package package-name))))
    (sort (%iris-of
            (query (format nil "SELECT ?c WHERE { ?c <~A> ?p . FILTER(STR(?p) = ~S) }"
                           *in-package-pred* (package-name package)))
            "c")
          #'string<)))

(defun report ()
  "Counts: classes, subclass edges, generic functions, methods, dispatch edges."
  (flet ((n (sparql var) (length (query sparql)) ))
    (declare (ignorable #'n))
    (let ((classes (length (query (format nil "SELECT DISTINCT ?c WHERE { ?c <~A> ?p }" *in-package-pred*))))
          (edges   (length (query (format nil "SELECT * WHERE { ?a <~A> ?b }" *subclass-pred*))))
          (gfs     (length (query (format nil "SELECT DISTINCT ?gf WHERE { ?gf <~A> ?m }" *has-method-pred*))))
          (methods (length (query (format nil "SELECT * WHERE { ?gf <~A> ?m }" *has-method-pred*))))
          (disp    (length (query (format nil "SELECT * WHERE { ?gf <~A> ?c }" *dispatches-pred*)))))
      (format t "~&type-graph: ~D classes, ~D subclass edges, ~D generic functions, ~
                 ~D methods, ~D dispatch edges~%" classes edges gfs methods disp)
      (list :classes classes :subclass-edges edges
            :generic-functions gfs :methods methods :dispatch-edges disp))))

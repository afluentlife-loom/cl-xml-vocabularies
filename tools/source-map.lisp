;;;; source-map.lisp — load-time-independent code map from SOURCE.
;;;;
;;;; The companion to tools/code-graph.lisp. code-graph harvests the
;;;; CALL graph from sb-introspect:who-calls — which needs the system
;;;; *compiled and loaded*. That is useless exactly when loading FAILS.
;;;; This tool maps the PACKAGE / DEFINITION graph straight from source
;;;; text, so "why won't it load" is answerable when nothing is loaded.
;;;;
;;;; TREE-SITTER ANALOGY. tree-sitter produces a partial parse tree from
;;;; broken source without resolving anything. We do the equivalent:
;;;; a character state machine delimits top-level forms by balanced
;;;; parens (correctly skipping strings, ; line comments, #| |# block
;;;; comments, #\char literals, and |pipe| symbols), and a light
;;;; tokenizer extracts only the form HEADER (operator + names + the
;;;; defpackage clauses). We never `read` the risky parts — crucially,
;;;; this codebase's namespace-as-package design uses package-qualified
;;;; symbols and reader macros (xsl:foo, #X, #.) resolved at READ time,
;;;; so `read` on an unloadable file fails with the very "package does
;;;; not exist" error we want to diagnose. Syntactic scanning sidesteps
;;;; that entirely.
;;;;
;;;; WHAT IT EXTRACTS
;;;;   - (defpackage P …)              package P + its :use / :import-from
;;;;                                   / :local-nicknames dependencies
;;;;   - (… define-xml-vocabulary S …) the vocab package S creates
;;;;                                   (:full-name + the short nickname)
;;;;   - (in-package P)                file → package
;;;;   - (defun|defmacro|defgeneric|defmethod|defvar|defparameter|
;;;;      defclass|defstruct|define-condition NAME …)  definitions
;;;;
;;;; Emitted as RDF (same graph model as code-graph) so SPARQL answers:
;;;;   - missing package      (depended-on, defined nowhere)
;;;;   - dependency cycle     (P -dep-> … -dep-> P : load-order impossible)
;;;;   - duplicate definition (NAME defined in >1 file : last-wins shadow)
;;;;
;;;; DEFERRED (v1): cross-check the package DAG against the .asd declared
;;;; file load order, and best-effort call edges from body token scans.
;;;;
;;;; USAGE
;;;;   (load "tools/source-map.lisp")
;;;;   (sm:map-tree "/path/to/project")     ; => sm:*graph*
;;;;   (sm:missing-packages)
;;;;   (sm:dependency-cycles)
;;;;   (sm:duplicate-definitions)
;;;;   (sm:report)                          ; all three, formatted

(defpackage #:source-map
  (:use #:cl)
  (:nicknames #:sm)
  (:local-nicknames
   (#:rdf    #:cl-xml-vocabularies/rdf)
   (#:sparql #:cl-xml-vocabularies/sparql))
  (:export #:map-tree #:map-file #:*graph* #:query
           #:missing-packages #:dependency-cycles #:duplicate-definitions
           #:function-definitions #:duplicate-function-definitions
           #:report
           ;; v1 — .asd cross-check / intelligent editing
           #:*systems* #:missing-files #:orphan-files
           #:asd-order-violations #:suggested-file-order #:asd-report))

(in-package #:source-map)

(defvar *graph* nil "Most recently harvested source map.")

(defvar *systems* nil
  "Alist system-name -> plist (:deps (sys...) :files (abs-path...)
   :missing (abs-path...)). The ordered :files list is the declared
   component load order — the order-sensitive checks consult it (RDF
   triples are sets and lose order, so the .asd load order lives here).")

;;; ── IRI scheme ─────────────────────────────────────────────────────
(defparameter *pkg-pred-defines*    "urn:clsm:defines-package")  ; file -> pkg
(defparameter *pkg-pred-depends*    "urn:clsm:package-depends")  ; pkg  -> pkg
(defparameter *pred-in-package*     "urn:clsm:in-package")        ; file -> pkg
(defparameter *pred-defines-sym*    "urn:clsm:defines")           ; file -> defiri
(defparameter *pred-def-kind*       "urn:clsm:def-kind")          ; defiri -> kind
(defparameter *pred-def-name*       "urn:clsm:def-name")          ; defiri -> name
(defparameter *pred-def-package*    "urn:clsm:def-package")       ; defiri -> pkg-name
(defparameter *sys-pred-loads*      "urn:clsm:loads-file")        ; system -> file
(defparameter *sys-pred-depends*    "urn:clsm:depends-on-system") ; system -> system

(defun sys-iri (name) (format nil "urn:clsys:~A" name))

(defun pkg-iri (name)  (format nil "urn:clpkg:~A" name))
(defun file-iri (path) (format nil "urn:clfile:~A" path))
(defun def-iri (file name) (format nil "urn:cldef:~A#~A" file name))
(defun short (iri prefix)
  (if (and (stringp iri) (>= (length iri) (length prefix))
           (string= prefix iri :end2 (length prefix)))
      (subseq iri (length prefix)) iri))

;;; ── Lexer: delimit top-level forms (tree-sitter-style, no read) ────
;;;
;;; Returns a list of form source-strings (each the text from an outer
;;; "(" to its matching ")"). Correctly skips: strings, ; comments,
;;; #| |# block comments (nesting), #\ char literals, |pipe| symbols.

(defun top-level-forms (text)
  (let ((forms nil) (len (length text)) (i 0)
        (depth 0) (start nil))
    (labels ((c (k) (and (< k len) (char text k))))
      (loop while (< i len) do
        (let ((ch (char text i)))
          (cond
            ;; line comment
            ((char= ch #\;)
             (loop while (and (< i len) (char/= (char text i) #\Newline)) do (incf i)))
            ;; block comment #| ... |# (nesting)
            ((and (char= ch #\#) (eql (c (1+ i)) #\|))
             (incf i 2)
             (let ((nest 1))
               (loop while (and (< i len) (plusp nest)) do
                 (cond
                   ((and (char= (char text i) #\#) (eql (c (1+ i)) #\|))
                    (incf nest) (incf i 2))
                   ((and (char= (char text i) #\|) (eql (c (1+ i)) #\#))
                    (decf nest) (incf i 2))
                   (t (incf i))))))
            ;; char literal #\X  (consume the backslash + one char, even '(')
            ((and (char= ch #\#) (eql (c (1+ i)) #\\))
             (incf i 3))             ; #, \, and the char
            ;; string
            ((char= ch #\")
             (incf i)
             (loop while (and (< i len) (char/= (char text i) #\"))
                   do (when (char= (char text i) #\\) (incf i)) (incf i))
             (incf i))               ; closing quote
            ;; |pipe| symbol
            ((char= ch #\|)
             (incf i)
             (loop while (and (< i len) (char/= (char text i) #\|))
                   do (when (char= (char text i) #\\) (incf i)) (incf i))
             (incf i))
            ;; parens (only place depth changes)
            ((char= ch #\()
             (when (zerop depth) (setf start i))
             (incf depth) (incf i))
            ((char= ch #\))
             (decf depth) (incf i)
             (when (and (zerop depth) start)
               (push (subseq text start i) forms)
               (setf start nil)))
            (t (incf i))))))
    (nreverse forms)))

;;; ── Designator normalization (replicate reader case folding) ───────
;;;
;;; "#:foo" -> "FOO"   "#:|Bar|" -> "Bar"   "foo" -> "FOO"
;;; "\"baz\"" -> "baz" (string designator, case preserved)

(defun normalize-designator (tok)
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) tok)))
    (cond
      ((zerop (length s)) nil)
      ;; string literal designator
      ((char= (char s 0) #\")
       (string-trim "\"" s))
      (t
       ;; strip a leading #: or : package-marker
       (when (and (>= (length s) 2) (char= (char s 0) #\#) (char= (char s 1) #\:))
         (setf s (subseq s 2)))
       (when (and (plusp (length s)) (char= (char s 0) #\:))
         (setf s (subseq s 1)))
       (cond
         ;; pipe-escaped: preserve case, strip the pipes
         ((and (plusp (length s)) (char= (char s 0) #\|))
          (string-trim "|" s))
         ;; bare: upcase (standard reader)
         (t (string-upcase s)))))))

;;; ── Form tokenizer (for header extraction) ─────────────────────────
;;;
;;; Split a form's source into atom/paren tokens, respecting the same
;;; lexical syntax as the delimiter. Returns a flat list where "(" and
;;; ")" are their own tokens and atoms are strings (including #: and |…|
;;; forms intact, for normalize-designator to handle).

(defun tokenize-form (text)
  (let ((toks nil) (len (length text)) (i 0) (atom-start nil))
    (labels ((c (k) (and (< k len) (char text k)))
             (flush () (when atom-start
                         (push (subseq text atom-start i) toks)
                         (setf atom-start nil))))
      (loop while (< i len) do
        (let ((ch (char text i)))
          (cond
            ((char= ch #\;) (flush)
             (loop while (and (< i len) (char/= (char text i) #\Newline)) do (incf i)))
            ((and (char= ch #\#) (eql (c (1+ i)) #\|)) (flush)
             (incf i 2)
             (let ((nest 1))
               (loop while (and (< i len) (plusp nest)) do
                 (cond ((and (char= (char text i) #\#) (eql (c (1+ i)) #\|)) (incf nest) (incf i 2))
                       ((and (char= (char text i) #\|) (eql (c (1+ i)) #\#)) (decf nest) (incf i 2))
                       (t (incf i))))))
            ((and (char= ch #\#) (eql (c (1+ i)) #\\))
             (unless atom-start (setf atom-start i)) (incf i 3))
            ((char= ch #\") (unless atom-start (setf atom-start i)) (incf i)
             (loop while (and (< i len) (char/= (char text i) #\"))
                   do (when (char= (char text i) #\\) (incf i)) (incf i))
             (incf i))
            ((char= ch #\|) (unless atom-start (setf atom-start i)) (incf i)
             (loop while (and (< i len) (char/= (char text i) #\|))
                   do (when (char= (char text i) #\\) (incf i)) (incf i))
             (incf i))
            ((member ch '(#\( #\)))
             (flush) (push (string ch) toks) (incf i))
            ((member ch '(#\Space #\Tab #\Newline #\Return))
             (flush) (incf i))
            (t (unless atom-start (setf atom-start i)) (incf i)))))
      (flush))
    (nreverse toks)))

;;; ── Per-form extraction ────────────────────────────────────────────

(defun form-operator (toks)
  "First atom token after the opening paren, upcased (operator name)."
  (let ((after-paren (member "(" toks :test #'string=)))
    (when (and after-paren (cdr after-paren))
      (let ((op (second after-paren)))
        (unless (member op '("(" ")") :test #'string=)
          (string-upcase op))))))

(defparameter *def-operators*
  '("DEFUN" "DEFMACRO" "DEFGENERIC" "DEFMETHOD" "DEFVAR" "DEFPARAMETER"
    "DEFCONSTANT" "DEFCLASS" "DEFSTRUCT" "DEFINE-CONDITION" "DEFINE-FIX"
    "DEFINE-PIPELINE")
  "Top-level definition operators whose 2nd token is the defined name.")

(defun second-atom (toks)
  "The atom token after the operator (skips an extra '(' for defmethod
   qualifiers or setf names — returns the first non-paren atom)."
  (let ((rest (cddr (member "(" toks :test #'string=))))  ; skip ( and op
    (loop for tk in rest
          unless (member tk '("(" ")") :test #'string=)
            return tk)))

(defun clause-tokens (toks clause-keyword)
  "Return the flat token slice inside the (CLAUSE-KEYWORD …) sub-list of
   a defpackage form, or NIL. CLAUSE-KEYWORD like \":use\"."
  (let ((pos (position-if (lambda (tk) (string-equal tk clause-keyword)) toks)))
    (when pos
      ;; the clause keyword is preceded by a "(" — collect until matching ")"
      (let ((depth 0) (out nil) (started nil))
        (loop for k from (1- pos) below (length toks)
              for tk = (nth k toks)
              do (cond
                   ((string= tk "(") (incf depth) (setf started t))
                   ((string= tk ")") (decf depth)
                    (when (and started (zerop depth)) (return)))
                   (t (when started (push tk out)))))
        (nreverse out)))))

(defun parse-defpackage (toks)
  "Return (values package-name dep-package-names)."
  (let* ((name (normalize-designator (second-atom toks)))
         (deps nil))
    ;; :use deps
    (dolist (tk (clause-tokens toks ":use"))
      (unless (string-equal tk ":use")
        (let ((d (normalize-designator tk)))
          (when (and d (not (string-equal d "USE"))) (pushnew d deps :test #'equal)))))
    ;; :import-from — first designator after the keyword is the package
    (let ((imp (clause-tokens toks ":import-from")))
      (when imp
        (let ((pkg (normalize-designator
                     (find-if (lambda (tk) (not (string-equal tk ":import-from"))) imp))))
          (when pkg (pushnew pkg deps :test #'equal)))))
    ;; :local-nicknames — pairs (nick realpkg); realpkg is the dep.
    ;; Tokens look like: :local-nicknames ( #:fn #:|com...fn| ) ( … ) …
    (let ((ln (clause-tokens toks ":local-nicknames")))
      (when ln
        ;; drop the keyword, then take every 2nd designator (the target)
        (let ((desigs (remove-if (lambda (tk)
                                    (or (string-equal tk ":local-nicknames")
                                        (member tk '("(" ")") :test #'string=)))
                                  ln)))
          (loop for (nick target) on desigs by #'cddr
                do (let ((d (normalize-designator target)))
                     (when d (pushnew d deps :test #'equal)))))))
    (values name (nreverse deps))))

(defun parse-define-xml-vocabulary (toks)
  "define-xml-vocabulary SHORT :full-name \"NAME\" :uri … — return the
   package name it creates (the :full-name, falling back to SHORT)."
  (let ((full (let ((p (position-if (lambda (tk) (string-equal tk ":full-name")) toks)))
                (and p (< (1+ p) (length toks))
                     (normalize-designator (nth (1+ p) toks))))))
    (or full (normalize-designator (second-atom toks)))))

;;; ── Harvest ────────────────────────────────────────────────────────

(defun map-file (path graph)
  "Parse one .lisp file into GRAPH. Tracks the current in-package so
   definitions are attributed to a package."
  (let* ((text (uiop:read-file-string path))
         (file (namestring path))
         (firi (file-iri file))
         (current-pkg nil))
    (dolist (form (top-level-forms text))
      (let* ((toks (tokenize-form form))
             (op (form-operator toks)))
        (cond
          ((null op))
          ((string= op "DEFPACKAGE")
           (multiple-value-bind (name deps) (parse-defpackage toks)
             (when name
               (rdf:graph-add-triple graph firi *pkg-pred-defines* (pkg-iri name))
               (dolist (d deps)
                 (rdf:graph-add-triple graph (pkg-iri name) *pkg-pred-depends* (pkg-iri d))))))
          ((string= op "DEFINE-XML-VOCABULARY")
           (let ((name (parse-define-xml-vocabulary toks)))
             (when name
               (rdf:graph-add-triple graph firi *pkg-pred-defines* (pkg-iri name)))))
          ((string= op "IN-PACKAGE")
           (let ((p (normalize-designator (second-atom toks))))
             (when p
               (setf current-pkg p)
               (rdf:graph-add-triple graph firi *pred-in-package* (pkg-iri p)))))
          ((member op *def-operators* :test #'string=)
           (let ((nm (second-atom toks)))
             (when nm
               (let* ((dname (normalize-designator nm))
                      (diri (def-iri file dname)))
                 (rdf:graph-add-triple graph firi *pred-defines-sym* diri)
                 (rdf:graph-add-triple graph diri *pred-def-name*
                                       (rdf:plain-literal dname))
                 (rdf:graph-add-triple graph diri *pred-def-kind*
                                       (rdf:plain-literal op))
                 ;; Attribute to the file's current in-package so
                 ;; duplicate detection can be scoped to same-package
                 ;; (the same symbol-name in different packages is NOT
                 ;; a conflict).
                 (rdf:graph-add-triple graph diri *pred-def-package*
                                       (rdf:plain-literal (or current-pkg "?"))))))))))
    graph))

;;; ── .asd parsing (v1) ──────────────────────────────────────────────
;;;
;;; .asd files read cleanly (system names are strings / #:designators,
;;; not the namespace-package-qualified symbols that defeat `read` on
;;; source). So here we DO use `read` — with *read-eval* nil and
;;; per-form recovery — because structured parsing of nested
;;; :module/:file :components is far cleaner via the reader than via
;;; the syntactic tokenizer. Right tool per file type.

(defun norm-system-name (designator)
  "Normalize a system designator (#:foo, :foo, \"foo\", foo) to a
   lowercase string (ASDF system-name convention); a (:require foo)
   dependency is foo, as ASDF reads it (most in-project edges are written
   so: the trunk rule, cl-xml-vocabularies.asd)."
  (cond
    ((and (consp designator) (eq (first designator) :require) (second designator))
     (norm-system-name (second designator)))
    ((stringp designator) (string-downcase designator))
    ((symbolp designator) (string-downcase (symbol-name designator)))
    (t (string-downcase (princ-to-string designator)))))

(defun read-asd-forms (path)
  "Read all top-level forms from a .asd file, skipping any that won't
   read. *read-eval* nil neutralizes #. ; #+/#- feature tests are
   handled by the reader normally."
  (let ((forms nil)
        (*read-eval* nil)
        (*package* (find-package :cl-user)))
    (with-open-file (s path :direction :input)
      (loop
        (let ((form (handler-case (read s nil :eof)
                      (error () :skip))))
          (cond
            ((eq form :eof) (return))
            ((eq form :skip)
             ;; Couldn't read this form; bail on the rest (stream
             ;; position is now unreliable). asd files rarely hit this.
             (return))
            (t (push form forms))))))
    (nreverse forms)))

(defun defsystem-form-p (form)
  (and (consp form) (symbolp (car form))
       (string-equal (symbol-name (car form)) "defsystem")))

(defun sys-plist-get (form key)
  "Get KEY's value from a defsystem form's (cddr) plist."
  (getf (cddr form) key))

(defun flatten-components (components base-dir)
  "Return the ordered list of relative .lisp pathnames (strings) under
   COMPONENTS. BASE-DIR is a relative dir string ending in '/'.
   Recurses into :module; collects :file / :cl-source-file leaves."
  (let ((out nil))
    (dolist (comp components)
      (when (consp comp)
        (let ((kind (and (keywordp (car comp)) (car comp)))
              (name (and (cdr comp) (second comp))))
          (case kind
            ((:file :cl-source-file)
             (push (concatenate 'string base-dir (norm-comp-name name) ".lisp") out))
            (:module
             (let* ((pn (getf (cddr comp) :pathname))
                    (sub (concatenate 'string base-dir
                                      (norm-comp-name (or pn name)) "/"))
                    (kids (getf (cddr comp) :components)))
               (dolist (p (flatten-components kids sub)) (push p out))))
            (t nil)))))            ; ignore :static-file etc.
    (nreverse out)))

(defun norm-comp-name (designator)
  "Component name → string (preserve case; component names are
   filesystem-cased, written as strings)."
  (cond ((stringp designator) designator)
        ((symbolp designator) (string-downcase (symbol-name designator)))
        (t (princ-to-string designator))))

(defun parse-asd-file (path graph)
  "Parse one .asd; for each defsystem, record name/:depends-on and the
   ordered resolved component file paths into *SYSTEMS* and GRAPH."
  (let ((asd-dir (uiop:pathname-directory-pathname path)))
    (dolist (form (read-asd-forms path))
      (when (defsystem-form-p form)
        (let* ((name (norm-system-name (second form)))
               (deps (mapcar #'norm-system-name (sys-plist-get form :depends-on)))
               (pn   (sys-plist-get form :pathname))
               (base (if pn (concatenate 'string (norm-comp-name pn) "/") ""))
               (rels (flatten-components (sys-plist-get form :components) base))
               (files nil) (missing nil))
          (dolist (rel rels)
            (let* ((abs (merge-pathnames rel asd-dir))
                   (true (ignore-errors (truename abs))))
              (cond
                (true (push (namestring true) files))
                (t    (push (namestring abs) missing)))))
          (setf files (nreverse files) missing (nreverse missing))
          (let ((sysi (sys-iri name)))
            (dolist (d deps)
              (rdf:graph-add-triple graph sysi *sys-pred-depends* (sys-iri d)))
            (dolist (f files)
              (rdf:graph-add-triple graph sysi *sys-pred-loads* (file-iri f))))
          (push (list name :deps deps :files files :missing missing) *systems*))))))

(defun map-tree (root)
  "Walk ROOT for *.lisp (package/definition graph) and *.asd (system
   load order). Sets and returns *GRAPH*; also populates *SYSTEMS*.

   Unit: one definition per (FILE, NAME) — DEF-IRI — not per defining
   form: a name defined twice in ONE file is one definition, a name defined
   in TWO files is two (DUPLICATE-DEFINITIONS lists those). A count of its
   definitions is therefore neither a count of forms nor of distinct names."
  (let ((graph (rdf:make-graph))
        (dir (uiop:ensure-directory-pathname root)))
    (setf *systems* nil)
    (dolist (path (directory (merge-pathnames "**/*.lisp" dir)))
      (handler-case (map-file path graph)
        (error (c) (warn "source-map: skipped ~A — ~A" path c))))
    (dolist (path (directory (merge-pathnames "**/*.asd" dir)))
      (handler-case (parse-asd-file path graph)
        (error (c) (warn "source-map: skipped asd ~A — ~A" path c))))
    (setf *graph* graph)))

;;; ── Diagnosis queries ──────────────────────────────────────────────

(defun query (s) (sparql:eval-s-sparql (sparql:parse-sparql s) :graph *graph*))

(defun missing-packages (&key include-external)
  "Packages that something depends on but no scanned source defines.

   By default returns only the GENUINELY-UNRESOLVABLE ones: a package
   neither defined in the scanned tree NOR loadable via FIND-PACKAGE.
   That filters external/cross-system deps (alexandria, cxml-stp, the
   com.afluentlife.* vocab packages from cl-xml-xmlns, …) which load
   fine — the realistic failure scenario is 'deps load, the system
   under test doesn't', so the smoking gun is a dependency that is
   neither in source nor loadable. Pass :INCLUDE-EXTERNAL t to also
   list the resolvable-but-not-in-scanned-tree deps."
  (let* ((sols (query (format nil
               "SELECT DISTINCT ?dep WHERE {
                  ?p <~A> ?dep .
                  FILTER NOT EXISTS { ?f <~A> ?dep . } }"
               *pkg-pred-depends* *pkg-pred-defines*)))
         (names (loop for sol in sols
                      for d = (cdr (assoc "dep" sol :test #'string=))
                      when d collect (short d "urn:clpkg:"))))
    (sort (if include-external
              names
              (remove-if (lambda (n) (find-package n)) names))
          #'string<)))

(defun duplicate-definitions ()
  "Definitions that genuinely shadow: same (PACKAGE, NAME) in >1 file,
   excluding method/generic-only groups (multiple defmethods of one GF
   across files is normal, not shadowing). Returns a list of
   ((package . name) file...) — these are real last-wins hazards.

   Keying on (package, name) — not bare name — is essential: the same
   symbol-name in two different packages (e.g. *fragment-endpoint-path*
   in /web and /xinclude) is two distinct symbols, not a conflict."
  (let ((by-key (make-hash-table :test 'equal)))      ; (pkg . name) -> defiris
    ;; Index every definition's file/package/kind by its defiri.
    (let ((file-of (make-hash-table :test 'equal))
          (pkg-of  (make-hash-table :test 'equal))
          (name-of (make-hash-table :test 'equal))
          (kind-of (make-hash-table :test 'equal)))
      (rdf:do-triples (tr *graph*)
        (let ((p (rdf:triple-predicate tr)) (s (rdf:triple-subject tr)))
          (cond
            ((string= p *pred-defines-sym*)
             (setf (gethash (rdf:triple-object tr) file-of)
                   (short s "urn:clfile:")))
            ((string= p *pred-def-package*)
             (setf (gethash s pkg-of) (rdf:literal-lexical-form (rdf:triple-object tr))))
            ((string= p *pred-def-name*)
             (setf (gethash s name-of) (rdf:literal-lexical-form (rdf:triple-object tr))))
            ((string= p *pred-def-kind*)
             (setf (gethash s kind-of) (rdf:literal-lexical-form (rdf:triple-object tr)))))))
      ;; Group defiris by (package, name).
      (maphash (lambda (diri name)
                 (let ((key (cons (gethash diri pkg-of "?") name)))
                   (push diri (gethash key by-key))))
               name-of)
      (let (dups)
        (maphash
         (lambda (key diris)
           (let ((files (remove-duplicates
                          (mapcar (lambda (d) (gethash d file-of)) diris)
                          :test #'equal))
                 (kinds (remove-duplicates
                          (mapcar (lambda (d) (gethash d kind-of)) diris)
                          :test #'equal)))
             ;; Real shadow: >1 file AND not exclusively method/generic.
             (when (and (> (length files) 1)
                        (notevery (lambda (k) (member k '("DEFMETHOD" "DEFGENERIC")
                                                      :test #'string=))
                                  kinds))
               (push (cons key (sort files #'string<)) dups))))
         by-key)
        ;; sort by name (cdr of the (pkg . name) key)
        (sort dups #'string< :key (lambda (d) (cdr (car d))))))))

(defparameter *function-definition-operators* '("DEFUN" "DEFMACRO" "DEFGENERIC")
  "The top-level operators that define a FUNCTION NAME — the definitions
   two of which in one package make the later silently replace the earlier
   (last-wins). DEFMETHOD is not among them: methods of one generic
   function across files are normal (DUPLICATE-DEFINITIONS' own exception).")

(defun split-qualified-token (tok)
  "TOK, a symbol token as written, split at its package marker — (values
   PACKAGE-TOKEN NAME-TOKEN), PACKAGE-TOKEN NIL when it has none. The
   marker is the first `:' outside |…|, `::' read as one; a leading `:' is
   a keyword's and splits nothing."
  (let ((in-pipe nil))
    (loop for i from 0 below (length tok)
          for c = (char tok i)
          do (cond ((char= c #\|) (setf in-pipe (not in-pipe)))
                   ((and (char= c #\:) (not in-pipe) (plusp i))
                    (let ((j (if (and (< (1+ i) (length tok)) (char= (char tok (1+ i)) #\:))
                                 (+ i 2) (1+ i))))
                      (return-from split-qualified-token
                        (values (subseq tok 0 i) (subseq tok j)))))))
    (values nil tok)))

(defun definition-key (toks current-pkg)
  "The function a definition form's tokens TOKS define, read in the package
   CURRENT-PKG (a name, or NIL): (values PACKAGE NAME). NAME is the
   designator as the reader would make it (NORMALIZE-DESIGNATOR), or for a
   list name `(SETF X)' — not the bare SETF that SECOND-ATOM answers for
   one, which made every (setf …) function in a package one duplicate. A
   qualified name is in its own package: the qualifier resolved by
   FIND-PACKAGE with CURRENT-PKG as *PACKAGE*, so a package-local nickname
   resolves as the file's reader resolves it, else kept as written."
  (let ((after-op (cddr (member "(" toks :test #'string=))))
    (cond
      ((null after-op) (values nil nil))
      ((string= (first after-op) "(")
       (values (or current-pkg "?")
               (format nil "(~{~a~^ ~})"
                       (loop for tk in (rest after-op)
                             until (string= tk ")")
                             collect (normalize-designator tk)))))
      (t
       (multiple-value-bind (qualifier name) (split-qualified-token (first after-op))
         (if qualifier
             (let* ((q (normalize-designator qualifier))
                    (pkg (let ((*package* (or (and current-pkg (find-package current-pkg)) *package*)))
                           (find-package q))))
               (values (if pkg (package-name pkg) q) (normalize-designator name)))
             (values (or current-pkg "?") (normalize-designator name))))))))

(defun function-definitions (root &key (operators *function-definition-operators*))
  "Every top-level function definition in the .lisp files under ROOT, as
   (PACKAGE NAME OPERATOR FILE ORDINAL) — one entry per FORM, so two
   definitions in one file are two entries (the RDF graph keys a definition
   by file and name, and folds them into one), ORDINAL the form's position
   in its file. Read syntactically (TOP-LEVEL-FORMS, TOKENIZE-FORM): it
   works on source that will not load. Second value: the files read."
  (let ((entries '()) (files 0))
    (dolist (path (sort (directory (merge-pathnames "**/*.lisp" (uiop:ensure-directory-pathname root)))
                        #'string< :key #'namestring))
      (incf files)
      (let ((current-pkg nil) (ordinal 0))
        (dolist (form (top-level-forms (uiop:read-file-string path)))
          (incf ordinal)
          (let* ((toks (tokenize-form form))
                 (op (form-operator toks)))
            (cond ((null op))
                  ((string= op "IN-PACKAGE")
                   (let ((p (normalize-designator (second-atom toks))))
                     (when p
                       ;; the package's own name, as a qualifier resolves to
                       (setf current-pkg (let ((pkg (find-package p)))
                                           (if pkg (package-name pkg) p))))))
                  ((member op operators :test #'string=)
                   (multiple-value-bind (pkg name) (definition-key toks current-pkg)
                     (when name
                       (push (list pkg name op (namestring path) ordinal) entries)))))))))
    (values (nreverse entries) files)))

(defun duplicate-function-definitions (root &key (operators *function-definition-operators*))
  "The function names defined more than once in one package under ROOT —
   DEFUN, DEFMACRO or DEFGENERIC, in one file or across files — as
   ((PACKAGE . NAME) (OPERATOR FILE ORDINAL) …), sorted by package then
   name. Each is a last-wins hazard: the definition loaded later replaces
   the earlier one without a word (the H2 queue's draft, 2026-10-14: a
   second %EMIT-PI broke parse-xml and only fn40 caught it). Second value:
   the files read. afl-lz L8, 2026-10-15."
  (multiple-value-bind (entries files) (function-definitions root :operators operators)
    (let ((by-key (make-hash-table :test 'equal)) (dups '()))
      (dolist (e entries)
        (destructuring-bind (pkg name op file ordinal) e
          (push (list op file ordinal) (gethash (cons pkg name) by-key))))
      (maphash (lambda (key sites)
                 (when (cdr sites)
                   (push (cons key (reverse sites)) dups)))
               by-key)
      (values (sort dups (lambda (a b)
                           (or (string< (caar a) (caar b))
                               (and (string= (caar a) (caar b))
                                    (string< (cdar a) (cdar b)))))) 
              files))))

(defun dependency-cycles ()
  "Packages on a dependency cycle (P depends-on+ P)."
  (let ((sols (query (format nil
              "SELECT DISTINCT ?p WHERE { ?p <~A>+ ?p . }"
              *pkg-pred-depends*))))
    (sort (loop for sol in sols
                for p = (cdr (assoc "p" sol :test #'string=))
                when p collect (short p "urn:clpkg:"))
          #'string<)))

;;; ── File-dependency DAG + .asd-editing queries (v1) ────────────────
;;;
;;; The package DAG (v0) induces a FILE load-order constraint: the file
;;; whose defpackage references P, and any file with (in-package P),
;;; must load AFTER the file defining P. Composing those gives a
;;; file→file "must-load-after" graph — the ground truth the .asd's
;;; declared component order has to respect.

(defun pkg-defining-file-map ()
  "package-name -> the file that defines it (defpackage/vocab)."
  (let ((m (make-hash-table :test 'equal)))
    (rdf:do-triples (tr *graph*)
      (when (string= (rdf:triple-predicate tr) *pkg-pred-defines*)
        (setf (gethash (short (rdf:triple-object tr) "urn:clpkg:") m)
              (short (rdf:triple-subject tr) "urn:clfile:"))))
    m))

(defun file-load-after-edges ()
  "hash: file -> list of files it must load AFTER (namestrings)."
  (let ((pkgfile (pkg-defining-file-map))
        (edges (make-hash-table :test 'equal)))
    (flet ((add (g f) (when (and g f (not (equal g f)))
                        (pushnew f (gethash g edges) :test #'equal))))
      (rdf:do-triples (tr *graph*)
        (let ((p (rdf:triple-predicate tr)))
          (cond
            ;; (pkgQ :package-depends pkgP): file defining Q after file defining P
            ((string= p *pkg-pred-depends*)
             (add (gethash (short (rdf:triple-subject tr) "urn:clpkg:") pkgfile)
                  (gethash (short (rdf:triple-object tr) "urn:clpkg:") pkgfile)))
            ;; (file :in-package P): file after file defining P
            ((string= p *pred-in-package*)
             (add (short (rdf:triple-subject tr) "urn:clfile:")
                  (gethash (short (rdf:triple-object tr) "urn:clpkg:") pkgfile)))))))
    edges))

(defun missing-files ()
  "Declared .asd component files that don't exist on disk.
   Returns (system . (missing-path...))."
  (loop for sys in *systems*
        for m = (getf (cdr sys) :missing)
        when m collect (cons (car sys) m)))

(defun orphan-files ()
  "Harvested .lisp files not declared in any system's components — they
   won't be loaded by ASDF. (Includes intentionally-standalone files
   like tools/ and scripts/, which is informational, not a defect.)"
  (let ((declared (make-hash-table :test 'equal)))
    (dolist (sys *systems*)
      (dolist (f (getf (cdr sys) :files)) (setf (gethash f declared) t)))
    (let ((harvested (make-hash-table :test 'equal)))
      (rdf:do-triples (tr *graph*)
        (when (member (rdf:triple-predicate tr)
                      (list *pred-in-package* *pkg-pred-defines* *pred-defines-sym*)
                      :test #'string=)
          (setf (gethash (short (rdf:triple-subject tr) "urn:clfile:") harvested) t)))
      (sort (loop for f being the hash-keys of harvested
                  unless (gethash f declared) collect f)
            #'string<))))

(defun asd-order-violations (&optional system)
  "Files whose declared .asd order contradicts the must-load-after DAG:
   F must load before G, but the .asd declares F after G. Each result:
   (:system S :file G :must-load-after F :g-index N :f-index M)."
  (let ((edges (file-load-after-edges)) (out nil))
    (dolist (sys *systems*)
      (when (or (null system) (string-equal (car sys) system))
        (let* ((files (getf (cdr sys) :files))
               (idx (make-hash-table :test 'equal)))
          (loop for f in files for i from 0 do (setf (gethash f idx) i))
          (dolist (g files)
            (dolist (f (gethash g edges))
              (let ((ig (gethash g idx)) (fi (gethash f idx)))
                (when (and fi (> fi ig))
                  (push (list :system (car sys)
                              :file (file-name g) :must-load-after (file-name f)
                              :g-index ig :f-index fi)
                        out))))))))
    (nreverse out)))

(defun file-name (path)
  "Trailing file name for readable output."
  (file-namestring path))

(defun suggested-file-order (system)
  "Topologically sort SYSTEM's files by the must-load-after DAG, using
   the declared order as a stable tiebreak (so the suggestion diverges
   from the .asd as little as the constraints allow). Returns a list of
   file namestrings, or (values NIL :cycle remaining) if the files form
   a load cycle."
  (let* ((sys (assoc system *systems* :test #'string-equal))
         (files (getf (cdr sys) :files))
         (edges (file-load-after-edges))
         (declared-idx (make-hash-table :test 'equal))
         (preds (make-hash-table :test 'equal)))
    (loop for f in files for i from 0 do (setf (gethash f declared-idx) i))
    ;; predecessors restricted to files in this system
    (dolist (g files)
      (setf (gethash g preds)
            (remove-if-not (lambda (f) (nth-value 1 (gethash f declared-idx)))
                           (gethash g edges))))
    (let ((result nil) (placed (make-hash-table :test 'equal))
          (remaining (copy-list files)))
      (loop while remaining do
        (let ((ready (remove-if-not
                       (lambda (g) (every (lambda (f) (gethash f placed))
                                          (gethash g preds)))
                       remaining)))
          (unless ready
            (return-from suggested-file-order (values nil :cycle remaining)))
          (let ((next (first (sort (copy-list ready) #'<
                                   :key (lambda (f) (gethash f declared-idx))))))
            (push next result) (setf (gethash next placed) t)
            (setf remaining (remove next remaining :test #'equal)))))
      (nreverse result))))

(defun asd-report (&optional system)
  "Print the .asd-editing diagnostics: order violations, missing files,
   and (per system) the suggested order when it differs from declared."
  (let ((viol (asd-order-violations system))
        (miss (missing-files)))
    (format t "~&== .asd diagnosis ==~%")
    (format t "~%Order violations (declared order contradicts dependency DAG): ~D~%"
            (length viol))
    (dolist (v viol)
      (format t "  [~A] ~A must load AFTER ~A, but is declared before it~%"
              (getf v :system) (getf v :file) (getf v :must-load-after)))
    (format t "~%Missing declared files: ~D~%" (length miss))
    (dolist (m miss) (format t "  [~A] ~{~A~^ ~}~%" (car m) (cdr m)))
    (when system
      (multiple-value-bind (order flag rem) (suggested-file-order system)
        (declare (ignore rem))
        (cond
          ((eq flag :cycle) (format t "~%Suggested order: UNAVAILABLE — file cycle~%"))
          (order
           (let* ((sys (assoc system *systems* :test #'string-equal))
                  (declared (getf (cdr sys) :files)))
             (if (equal order declared)
                 (format t "~%Suggested order for ~A: matches declared (OK).~%" system)
                 (progn
                   (format t "~%Suggested order for ~A (differs from declared):~%" system)
                   (dolist (f order) (format t "  ~A~%" (file-name f))))))))))
    (values viol miss)))

(defun report ()
  "Print all three diagnostics."
  (let ((miss (missing-packages))
        (cyc (dependency-cycles))
        (dup (duplicate-definitions)))
    (format t "~&== source-map diagnosis ==~%")
    (format t "~%Missing packages (depended-on, defined nowhere): ~D~%" (length miss))
    (dolist (m miss) (format t "  ~A~%" m))
    (format t "~%Dependency cycles: ~D~%" (length cyc))
    (dolist (c cyc) (format t "  ~A~%" c))
    (format t "~%Duplicate definitions (same package+name, >1 file): ~D~%" (length dup))
    (dolist (d dup)
      (format t "  ~A::~A  in: ~{~A~^ ~}~%" (car (car d)) (cdr (car d)) (cdr d)))
    (values miss cyc dup)))

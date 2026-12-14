;;;; tools/reltable.lisp — every source file's related links, built from the
;;;; .asd and the sources it names (narrative reltable-2026-10;
;;;; docs/design-reltable.md).
;;;;
;;;; data/reltable.xml is an XLink 1.1 linkbase laid out as a DITA
;;;; relationship table: each ROW is an extended link, its locators the
;;;; CELLS, its arcs typed by xlink:arcrole. DITA's model — links held
;;;; outside both endpoints, and a topic's related links DERIVED from the
;;;; table rather than written into the topic — is the one wanted here; its
;;;; carrier is not: a reltable's columns are typed by TOPIC type, not by
;;;; relationship, and it has no fragment semantics for a pointer into a
;;;; definition. XLink has both, and this engine checks it
;;;; (cl-xml-vocabularies/xlink). A DITA map is a projection
;;;; (tools/reltable-to-dita.xsl).
;;;;
;;;; Three kinds of row:
;;;;   system      a defsystem: its components and static files (in load
;;;;               order), the systems and externals it depends on;
;;;;   load-order  the same system's files, each labelled, and an arc
;;;;               `loads-after' per edge ASDF's :serial / :depends-on make;
;;;;   package     a defpackage: the file defining it, and every file read
;;;;               in it (in-package) — what scopes a revision URI's prefixes.
;;;;
;;;; NOTHING IS READ. The .asd and the sources are scanned lexically
;;;; (rev-uri's scanner), from the git INDEX for the pre-commit hook — what
;;;; the commit will hold, not the working tree — or from the working tree
;;;; for the gate. A file a system names that the source lacks is a
;;;; locator with state="missing": at commit time, a file not staged.

(defpackage #:reltable
  (:use #:cl)
  (:export #:build #:write-reltable #:check-current #:index-reader #:worktree-reader
           #:*output-path* #:+namespace+ #:findings))

(in-package #:reltable)

(defparameter *output-path* "data/reltable.xml"
  "Where the linkbase lives, relative to the repository root.")

(defparameter *asd-files*
  '("cl-xml-vocabularies.asd" "cl-xml-vocabularies-tools.asd" "cl-xml-vocabularies-contrib.asd")
  "The engine's .asd files, read as TEXT in this order: the user surface and
   the two tier files it loads (branch play/afl-tiers, 2026-10-22). One list,
   so a tier added here is a tier read; BUILD's :ASD takes it, or one file.")

(defparameter +namespace+ "urn:cl-xml-vocabularies:reltable")
(defparameter +xlink+ "http://www.w3.org/1999/xlink")

(defparameter +terms+
  '("system" "source-file" "static-file" "external-system" "require-module"
    "package-definition" "specification" "conformance-evidence" "backlog-item"
    "has-component" "has-static-file" "depends-on" "loads-after" "read-in"
    "implementation-of" "evidences" "plans" "considers" "declines" "assesses")
  "Every role and arcrole the table writes (under +NAMESPACE+), and the only
   ones %TERM writes: each is defined in docs/ontology/specs.ttl (spec-cohesion's
   *LINK-VOCABULARY*), which tools/ontology-terms.lisp holds (internal record of 2026-12-02). A
   new kind of link is a row here and a definition there.")

(defun %term (s)
  (unless (member s +terms+ :test #'string=)
    (error "reltable: ~s is not one of +TERMS+, so docs/ontology/ does not define it" s))
  (format nil "~a:~a" +namespace+ s))

;;; ---------------------------------------------------------------------------
;;; Reading sources: a READER takes paths and returns (TEXT-or-NIL …)

(defun %git-lines (root &rest args)
  (remove "" (uiop:split-string (apply #'rev-uri::git root args) :separator (string #\Newline))
          :test #'string=))

(defun index-reader (root)
  "A reader over the git INDEX of ROOT — the content the next commit holds.
   One `ls-files' for what is staged, one `cat-file --batch' per call."
  (let ((staged (make-hash-table :test 'equal)))
    (dolist (p (%git-lines root "ls-files" "--cached")) (setf (gethash p staged) t))
    (lambda (paths)
      (let ((present (remove-if-not (lambda (p) (gethash p staged)) paths)))
        (let ((texts (make-hash-table :test 'equal)))
          (loop for p in present for text in (and present (rev-uri::%blob-texts root "" present))
                do (setf (gethash p texts) text))
          (mapcar (lambda (p) (gethash p texts)) paths))))))

(defun worktree-reader (root)
  "A reader over the working tree of ROOT — what the gate checks."
  (lambda (paths)
    (mapcar (lambda (p)
              (let ((f (merge-pathnames p (uiop:ensure-directory-pathname root))))
                (and (probe-file f) (not (uiop:directory-pathname-p f))
                     (uiop:read-file-string f :external-format :utf-8))))
            paths)))

;;; ---------------------------------------------------------------------------
;;; The .asd, lexically

(defun %items (text)
  "((ITEM . START) …): the top-level items of TEXT, in order."
  (let ((pos 0) (n (length text)) (out '()))
    (loop
      (setf pos (rev-uri::skip-blank text pos))
      (when (>= pos n) (return (nreverse out)))
      (multiple-value-bind (item end) (rev-uri::read-item text pos)
        (unless (eq item :stray-close) (push (cons item pos) out))
        (when (<= end pos) (return (nreverse out)))
        (setf pos end)))))

(defun %getf (plist key)
  (loop for (k v) on plist by #'cddr
        when (and (stringp k) (string-equal k key)) return v))

(defun %string (item)
  "A string literal's text as written, or a designator's name."
  (let ((x (rev-uri::%unprefix item)))
    (cond ((and (consp x) (eq (first x) :string)) (second x))
          ((stringp x) (rev-uri::%designator x)))))

(defun %head (form)
  (and (consp form) (stringp (first form)) (rev-uri::%local (first form))))

(defun %join (dir part)
  "DIR (\"\" or ending in /) and PART; an empty PART is DIR itself."
  (if (or (null part) (string= part "")) dir (concatenate 'string dir part)))

(defun %components (items dir)
  "((KIND PATH) …) for the component list ITEMS under DIR, in order. KIND is
   :file (a Lisp source; ASDF adds .lisp to its name) or :static-file."
  (loop for c in (if (listp items) items '())
        for x = (rev-uri::%unprefix c)
        for kind = (and (consp x) (stringp (first x)) (string-downcase (first x)))
        for name = (and kind (%string (second x)))
        for pathname = (and kind (let ((p (%getf (cddr x) ":pathname"))) (and p (%string p))))
        append (cond
                 ((null name) '())
                 ((string= kind ":module")
                  (%components (rev-uri::%unprefix (%getf (cddr x) ":components"))
                               (let ((d (or pathname name)))
                                 (if (string= d "") dir (concatenate 'string dir d "/")))))
                 ((member kind '(":file" ":cl-source-file") :test #'string=)
                  (list (list :file (%join dir (concatenate 'string (or pathname name) ".lisp")))))
                 ((string= kind ":static-file")
                  (list (list :static-file (%join dir (or pathname name)))))
                 (t '()))))

(defun %component-nodes (items dir)
  "The component list ITEMS under DIR as a TREE, in order: plists :kind
   (:file :static-file :module), :name (as ASDF names it: a string as
   written, a symbol downcased), :path (a leaf's), :depends-on (sibling
   names), and for a module :serial and :children. %COMPONENTS is its
   leaves; this keeps what load order needs."
  (loop for c in (if (listp items) items '())
        for x = (rev-uri::%unprefix c)
        for kind = (and (consp x) (stringp (first x)) (string-downcase (first x)))
        for name = (and kind (%string (second x)))
        for opts = (and kind (cddr x))
        for pathname = (and kind (let ((p (%getf opts ":pathname"))) (and p (%string p))))
        for deps = (and kind (let ((d (rev-uri::%unprefix (%getf opts ":depends-on"))))
                               (remove nil (mapcar #'%string (if (listp d) d '())))))
        when name
          append (cond
                   ((string= kind ":module")
                    (let ((d (or pathname name)))
                      (list (list :kind :module :name name :depends-on deps
                                  :serial (let ((s (%getf opts ":serial"))) (and s (not (equalp (rev-uri::%unprefix s) "nil"))))
                                  :children (%component-nodes (rev-uri::%unprefix (%getf opts ":components"))
                                                              (if (string= d "") dir (concatenate 'string dir d "/")))))))
                   ((member kind '(":file" ":cl-source-file") :test #'string=)
                    (list (list :kind :file :name name :depends-on deps
                                :path (%join dir (concatenate 'string (or pathname name) ".lisp")))))
                   ((string= kind ":static-file")
                    (list (list :kind :static-file :name name :depends-on deps :path (%join dir (or pathname name)))))
                   (t '()))))

(defun load-order-edges (nodes serial &optional inherited)
  "((PATH . PREREQUISITE-PATH) …): every direct load-order edge among the
   leaves of NODES (%COMPONENT-NODES), siblings under a parent whose :serial
   is SERIAL, each leaf also loading after INHERITED (its ancestors'
   prerequisites). ASDF's rules: under :serial a component follows its
   previous sibling; :depends-on names siblings; a module stands for all
   its leaves, and its prerequisites are every leaf's inside it. In order,
   without duplicates."
  (labels ((leaves (n) (if (eq (getf n :kind) :module)
                           (mapcan #'leaves (copy-list (getf n :children)))
                           (list (getf n :path)))))
    (let ((by-name (make-hash-table :test 'equal)) (edges '()))
      (dolist (n nodes) (setf (gethash (getf n :name) by-name) n))
      (loop for previous = nil then n
            for n in nodes
            for prerequisites = (remove-duplicates
                                 (append (loop for d in (getf n :depends-on)
                                               for dn = (gethash d by-name)
                                               when dn append (leaves dn))
                                         (and serial previous (leaves previous))
                                         inherited)
                                 :test #'string= :from-end t)
            do (if (eq (getf n :kind) :module)
                   (setf edges (revappend (load-order-edges (getf n :children) (getf n :serial) prerequisites) edges))
                   (dolist (p prerequisites) (push (cons (getf n :path) p) edges))))
      (remove-duplicates (nreverse edges) :test #'equal :from-end t))))

(defun %dependency (item)
  "(KIND NAME) of one :depends-on entry: :system for a name, :require for
   a (:require …) entry — a system of the table when its name is one
   (INTERNAL-DEPENDENCY), else a module; (:version n …) and (:feature f n)
   name N."
  (let ((x (rev-uri::%unprefix item)))
    (cond ((and (consp x) (stringp (first x)) (string-equal (first x) ":require"))
           (list :require (%string (second x))))
          ((and (consp x) (stringp (first x)) (string-equal (first x) ":version"))
           (list :system (%string (second x))))
          ((and (consp x) (stringp (first x)) (string-equal (first x) ":feature"))
           (list :system (%string (third x))))
          (t (let ((s (%string x))) (and s (list :system s)))))))

(defun internal-dependency (dependency by-name)
  "The system of BY-NAME (a table, name to system) that DEPENDENCY, a (KIND
   NAME) of %DEPENDENCY, is an edge to, or NIL: a plain name, or (:require
   NAME), which ASDF resolves to the system NAME when there is one (most
   in-project edges are written so: the trunk rule, cl-xml-vocabularies.asd)."
  (and (member (first dependency) '(:system :require))
       (values (gethash (second dependency) by-name))))

(defun asd-systems (asd-path text)
  "Every defsystem of TEXT, in order: plists :name :pointer (its revision-URI
   pointer in ASD-PATH) :depends-on ((KIND NAME) …) :components ((KIND PATH) …)
   :load-order ((PATH . PREREQUISITE-PATH) …) (LOAD-ORDER-EDGES)."
  (let ((pointers (rev-uri:form-pointers text)))
    (loop for (item . nil) in (%items text)
          for pointer in pointers
          for form = (rev-uri::%unprefix item)
          when (equal (%head form) "defsystem")
            collect (let* ((opts (cddr form))
                           (base (let ((p (%getf opts ":pathname")))
                                   (if p (let ((s (%string p))) (if (string= s "") "" (concatenate 'string s "/"))) ""))))
                      (list :name (%string (second form))
                            :pointer (format nil "~a#~a" asd-path pointer)
                            :depends-on (remove nil (mapcar #'%dependency
                                                            (let ((d (rev-uri::%unprefix (%getf opts ":depends-on"))))
                                                              (if (listp d) d '()))))
                            :components (%components (rev-uri::%unprefix (%getf opts ":components")) base)
                            :load-order (load-order-edges
                                         (%component-nodes (rev-uri::%unprefix (%getf opts ":components")) base)
                                         (let ((s (%getf opts ":serial")))
                                           (and s (not (equalp (rev-uri::%unprefix s) "nil"))))))))))

;;; ---------------------------------------------------------------------------
;;; Packages, lexically: who defines one, who is read in it

(defun file-packages (path text)
  "(values DEFINED READ-IN) for the source TEXT at PATH: DEFINED ((NAME
   POINTER) …) from defpackage / define-package, READ-IN (NAME …) from
   in-package, each in file order."
  (let ((defined '()) (read-in '()) (pointers (rev-uri:form-pointers text)))
    (loop for (item . nil) in (%items text)
          for pointer in pointers
          for form = (rev-uri::%unprefix item)
          for head = (%head form)
          do (cond ((member head '("defpackage" "define-package") :test #'equal)
                    (let ((n (rev-uri::%designator (second form))))
                      (when n (push (list n (format nil "~a#~a" path pointer)) defined))))
                   ((equal head "in-package")
                    (let ((n (rev-uri::%designator (second form))))
                      (when n (pushnew n read-in :test #'string=))))))
    (values (nreverse defined) (nreverse read-in))))

;;; ---------------------------------------------------------------------------
;;; The table

(defparameter *capabilities-path* "data/capabilities.xml"
  "The DECLARED capability source (tools/reltable/capabilities.rnc), relative
   to the repository root: which external specifications the project
   implements, partly implements, plans, has considered or has declined.
   Hand-written, unlike everything else the table holds; read through the
   same READER, so the hook sees what is STAGED (narrative capabilities-2026-10).")

(defun capabilities (text)
  "((:SPEC :STATUS :ASSESSED :SYSTEMS :EVIDENCE :REASONING) …) declared by TEXT, the
   capability source, in document order — NIL for no text. Parsed, not
   validated: the grammar is the gate's to check."
  (when text
    (let* ((doc (cl-xml-vocabularies/dom:parse-xml (coerce text '(simple-array character (*)))))
           (root (find :element (cl-xml-vocabularies/dom:child-nodes doc) :key #'cl-xml-vocabularies/dom:node-type)))
      (flet ((elements (node name)
               (remove-if-not (lambda (c) (and (eq (cl-xml-vocabularies/dom:node-type c) :element)
                                               (string= (cl-xml-vocabularies/dom:local-name c) name)))
                              (cl-xml-vocabularies/dom:child-nodes node)))
             (attr (node name) (rev-uri::%xml-attribute node nil name)))
        (loop for c in (elements root "capability")
              collect (list :spec (attr c "spec") :status (attr c "status") :assessed (attr c "assessed")
                            :systems (mapcar (lambda (s) (attr s "name")) (elements c "system"))
                            :evidence (mapcar (lambda (e) (list (attr e "kind") (attr e "href") (attr e "scope"))) (elements c "evidence"))
                            :reasoning (mapcar (lambda (r) (attr r "href")) (elements c "reasoning"))))))))

(defstruct table systems packages capabilities findings)

(defun build (root reader &key (asd *asd-files*))
  "The TABLE for ROOT, its sources read through READER (INDEX-READER or
   WORKTREE-READER). ASD: one .asd, or a list read in order (*ASD-FILES*)."
  (let* ((asds (if (listp asd) asd (list asd)))
         (systems (loop for a in asds
                        for text in (funcall reader asds)
                        append (asd-systems a (or text (rev-uri::fail "no ~a to read" a)))))
         (lisp (remove-duplicates
                (append asds (loop for s in systems
                                append (loop for (kind path) in (getf s :components)
                                             when (eq kind :file) collect path)))
                :test #'string= :from-end t))
         (static (loop for s in systems
                       append (loop for (kind path) in (getf s :components)
                                    when (eq kind :static-file) collect path)))
         (texts (make-hash-table :test 'equal))
         (findings '())
         (defs (make-hash-table :test 'equal))
         (readers (make-hash-table :test 'equal))
         (caps (capabilities (first (funcall reader (list *capabilities-path*))))))
    (declare (ignorable root))
    ;; capabilities: a reasoning document the commit will not hold, a system
    ;; the .asd does not define, a spec declared twice — found, not refused
    (let* ((reasoning (remove-duplicates (append (loop for c in caps append (getf c :reasoning))
                                                 ;; an evidence pointer's FILE: its definition is
                                                 ;; the complete table's to resolve
                                                 (loop for c in caps
                                                       append (loop for (nil href) in (getf c :evidence)
                                                                    collect (subseq href 0 (or (position #\# href) (length href))))))
                                         :test #'string= :from-end t))
           (absent (loop for p in reasoning for text in (funcall reader reasoning)
                         unless text collect p))
           (seen (make-hash-table :test 'equal)))
      (dolist (p absent)
        (push (format nil "capability reasoning or evidence ~a, which the source does not hold" p) findings))
      (setf caps
            (loop for c in caps
                  for spec = (getf c :spec)
                  do (when (gethash spec seen) (push (format nil "capability ~a is declared twice" spec) findings))
                     (setf (gethash spec seen) t)
                     (dolist (n (getf c :systems))
                       (unless (find n systems :key (lambda (s) (getf s :name)) :test #'string=)
                         (push (format nil "capability ~a names system ~a, which the .asd does not define" spec n)
                               findings)))
                  collect (append c (list :missing (intersection
                                                    (append (getf c :reasoning)
                                                            (loop for (nil href) in (getf c :evidence)
                                                                  collect (subseq href 0 (or (position #\# href) (length href)))))
                                                    absent :test #'string=))))))
    (loop for p in lisp for text in (funcall reader lisp) do (setf (gethash p texts) text))
    ;; a static file's presence only: its text is not needed
    (loop for p in static for text in (funcall reader static) do (setf (gethash p texts) (and text t)))
    (dolist (p lisp)
      (let ((text (gethash p texts)))
        (when (stringp text)
          (multiple-value-bind (defined read-in) (file-packages p text)
            (loop for (n ptr) in defined do (push ptr (gethash n defs)))
            (dolist (n read-in) (push p (gethash n readers)))))))
    (dolist (s systems)
      (loop for (nil path) in (getf s :components)
            unless (gethash path texts)
              do (push (format nil "~a names ~a, which the source does not hold" (getf s :name) path) findings)))
    (let ((names (sort (remove-duplicates (append (loop for k being the hash-keys of defs collect k)
                                                  (loop for k being the hash-keys of readers collect k))
                                          :test #'string=)
                       #'string<)))
      (make-table
       :systems (mapcar (lambda (s)
                          (append s (list :missing (loop for (nil path) in (getf s :components)
                                                         unless (gethash path texts) collect path))))
                        systems)
       :packages (loop for n in names
                       for d = (reverse (gethash n defs))
                       do (when (cdr d) (push (format nil "package ~a is defined ~d times: ~{~a~^, ~}" n (length d) d) findings))
                       collect (list :name n :definitions d
                                     :readers (sort (remove-duplicates (gethash n readers) :test #'string=) #'string<)))
       :capabilities caps
       :findings (reverse findings)))))

(defun findings (table) (table-findings table))

;;; ---------------------------------------------------------------------------
;;; Rendering: deterministic bytes, so the hook can tell "unchanged"

(defun %attr (s)
  (with-output-to-string (o)
    (loop for c across s
          do (case c (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o))
                   (#\" (write-string "&quot;" o)) (t (write-char c o))))))

(defun %iri (s)
  "S as an IRI reference — CL-XML-VOCABULARIES/IRI:ENCODE, the project's one
   minting rule (the literate session's module, 4b56265e). Until 2026-10-04
   this was a copy of that rule, less DEL; test/iri's parity suite holds
   every href the table writes to be a fixpoint of it."
  (cl-xml-vocabularies/iri:encode s))

(defun %locator (o element href label role &optional state)
  (format o "    <~a xlink:type=\"locator\" xlink:href=\"~a\" xlink:label=\"~a\" xlink:role=\"~a\"~@[ state=\"~a\"~]/>~%"
          element (%attr (%iri href)) label (%term role) state))

(defun %arc (o from to arcrole)
  (format o "    <arc xlink:type=\"arc\" xlink:from=\"~a\" xlink:to=\"~a\" xlink:arcrole=\"~a\"/>~%" from to (%term arcrole)))

(defun render (table)
  "TABLE as the linkbase's text."
  (let ((by-name (make-hash-table :test 'equal)))
    (dolist (s (table-systems table)) (setf (gethash (getf s :name) by-name) s))
    (with-output-to-string (o)
      (format o "<?xml version=\"1.0\" encoding=\"utf-8\"?>~%")
      (format o "<!-- GENERATED by tools/reltable.lisp from the .asd files (*ASD-FILES*), the~%     sources it names and data/capabilities.xml; the pre-commit hook rebuilds it from the staged content.~%     Do not edit. docs/design-reltable.md -->~%")
      (format o "<reltable xmlns=\"~a\" xmlns:xlink=\"~a\" xml:base=\"../\">~%" +namespace+ +xlink+)
      (dolist (s (table-systems table))
        (let ((missing (getf s :missing)) (comps (getf s :components)) (deps (getf s :depends-on)))
          (format o "  <system xlink:type=\"extended\" name=\"~a\">~%" (%attr (getf s :name)))
          (%locator o "definition" (getf s :pointer) "system" "system")
          (loop for (kind path) in comps
                do (%locator o (if (eq kind :file) "component" "static-file") path
                             (if (eq kind :file) "component" "static") (if (eq kind :file) "source-file" "static-file")
                             (and (member path missing :test #'string=) "missing")))
          (loop for (kind name) in deps
                do (let ((internal (internal-dependency (list kind name) by-name)))
                     (if internal
                         (%locator o "dependency" (getf internal :pointer) "dependency" "system")
                         (format o "    <external xlink:type=\"resource\" xlink:label=\"external\" xlink:role=\"~a\" name=\"~a\"/>~%"
                                 (%term (if (eq kind :require) "require-module" "external-system")) (%attr name)))))
          (when (find :file comps :key #'first) (%arc o "system" "component" "has-component"))
          (when (find :static-file comps :key #'first) (%arc o "system" "static" "has-static-file"))
          (when (some (lambda (d) (internal-dependency d by-name)) deps)
            (%arc o "system" "dependency" "depends-on"))
          (when (notevery (lambda (d) (internal-dependency d by-name)) deps)
            (%arc o "system" "external" "depends-on"))
          (format o "  </system>~%")))
      ;; load order: per-FILE edges need per-file labels (a locator has one
      ;; label, an arc joins labels), so a row of its own per system — n<i>
      ;; is the file's place in the system's component list
      (dolist (s (table-systems table))
        (let ((edges (getf s :load-order)))
          (when edges
            (let ((labels (make-hash-table :test 'equal)))
              (loop for (kind path) in (getf s :components) for i from 1
                    do (setf (gethash path labels) (format nil "n~d" i)))
              (format o "  <load-order xlink:type=\"extended\" system=\"~a\">~%" (%attr (getf s :name)))
              (loop for (kind path) in (getf s :components)
                    when (find-if (lambda (e) (or (string= (car e) path) (string= (cdr e) path))) edges)
                      do (%locator o (if (eq kind :file) "component" "static-file") path (gethash path labels)
                                   (if (eq kind :file) "source-file" "static-file")))
              (loop for (from . to) in edges
                    do (%arc o (gethash from labels) (gethash to labels) "loads-after"))
              (format o "  </load-order>~%")))))
      (dolist (p (table-packages table))
        (format o "  <package xlink:type=\"extended\" name=\"~a\">~%" (%attr (getf p :name)))
        (dolist (d (getf p :definitions)) (%locator o "definition" d "definition" "package-definition"))
        (dolist (r (getf p :readers)) (%locator o "reader" r "reader" "source-file"))
        (when (and (getf p :definitions) (getf p :readers)) (%arc o "reader" "definition" "read-in"))
        (format o "  </package>~%"))
      ;; capabilities: one row per DECLARED spec version — the spec (spec:<key>,
      ;; the citations' own identity for it), the systems implementing it, the
      ;; backlog item holding the reasoning; the status is the arcrole
      (dolist (c (table-capabilities table))
        (let* ((status (getf c :status))
               (impl (remove-if-not (lambda (n) (gethash n by-name)) (getf c :systems)))
               (reasoning (getf c :reasoning)))
          ;; an IMPLEMENTATION entry declares no status: the complete table
          ;; derives it from the evidence (David Hart, 2026-10-04)
          (format o "  <capability xlink:type=\"extended\" spec=\"~a\"~@[ status=\"~a\"~] assessed=\"~a\">~%"
                  (%attr (getf c :spec)) (and status (%attr status)) (%attr (getf c :assessed)))
          (%locator o "specification" (format nil "spec:~a" (getf c :spec)) "spec" "specification")
          (dolist (n impl)
            (%locator o "implementation" (getf (gethash n by-name) :pointer) "implementation" "system"))
          (loop for (kind href scope) in (getf c :evidence)
                for file = (subseq href 0 (or (position #\# href) (length href)))
                do (format o "    <evidence xlink:type=\"locator\" xlink:href=\"~a\" xlink:label=\"evidence\" xlink:role=\"~a\" kind=\"~a\"~@[ scope=\"~a\"~]~@[ state=\"~a\"~]/>~%"
                           (%attr (%iri href)) (%term "conformance-evidence") (%attr kind) (and scope (%attr scope))
                           (and (member file (getf c :missing) :test #'string=) "missing")))
          (dolist (r reasoning)
            (%locator o "reasoning" r "reasoning" "backlog-item"
                      (and (member r (getf c :missing) :test #'string=) "missing")))
          (when impl (%arc o "implementation" "spec" "implementation-of"))
          (when (getf c :evidence) (%arc o "evidence" "spec" "evidences"))
          (when reasoning
            (%arc o "reasoning" "spec" (cond ((string= status "planned") "plans")
                                             ((string= status "considered") "considers")
                                             ((string= status "declined") "declines")
                                             (t "assesses"))))
          (format o "  </capability>~%")))
      (format o "</reltable>~%"))))

;;; ---------------------------------------------------------------------------
;;; Entry points: the hook writes, the gate checks

(defun write-reltable (root &key (reader (index-reader root)) (asd *asd-files*))
  "Rebuild ROOT's linkbase through READER (the INDEX by default) and write it
   when its bytes differ. (values CHANGED-P FINDINGS PATH)."
  (let* ((table (build root reader :asd asd))
         (text (render table))
         (path (merge-pathnames *output-path* (uiop:ensure-directory-pathname root)))
         (old (and (probe-file path) (uiop:read-file-string path :external-format :utf-8)))
         (changed (not (equal old text))))
    (when changed
      (ensure-directories-exist path)
      (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
        (write-string text o)))
    (values changed (table-findings table) path)))

(defun check-current (root)
  "Does ROOT's tracked linkbase equal one rebuilt from its working tree?
   (values T-or-NIL FINDINGS)."
  (let* ((path (merge-pathnames *output-path* (uiop:ensure-directory-pathname root)))
         (table (build root (worktree-reader root))))
    (values (and (probe-file path)
                 (equal (uiop:read-file-string path :external-format :utf-8) (render table)))
            (table-findings table))))

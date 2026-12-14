;;;; tools/spec-test-edges.lisp — the knowledge graph's spec section -> test
;;;; case edge, and the queries that read it (internal record of 2026-12-05, decision of 2026-12-05).
;;;;
;;;; WHY THIS FILE EXISTS. The graph links a specification's sections to the
;;;; code that cites them (spec-cohesion's citation index, checked by
;;;; citation-targets; data/spec-links.sexp) and the code to the conformance
;;;; sets that execute it (tools/coverage-index.lisp). It had no edge from a
;;;; section to a test case: the W3C catalogues tag a case with a
;;;; specification VERSION (xslt30-test's spec value="XSLT30+", qt3's
;;;; dependency type="spec" value="FO31") and never a section.
;;;;
;;;; THE EDGE: (SOURCE SUITE SET CASE KEY SECTION ROLE VIA) — a test case of
;;;; SUITE's test set SET, a section SECTION (the id of a section[@id] of
;;;; spec-queries' semantic form) of the document spec-queries keys KEY, and
;;;; the SOURCE that says so. Three sources, never merged — an error-code edge
;;;; is not a test-set edge, and every query keeps them apart:
;;;;
;;;;   :error-code  AUTOMATIC. A case whose expected result names error code C
;;;;                is linked to the section holding C's defining anchor — the
;;;;                two shapes spec-queries' ERROR-DEFINITION reads, err-C in
;;;;                the XSLT family's prose, ERRC in the XPath family's
;;;;                appendix (ROLE :defines) — and to every section that links
;;;;                to that anchor (ROLE :cites; the F&O function sections that
;;;;                raise a code, for the appendix-shaped family). The code is
;;;;                looked up in the specifications of its suite's family only
;;;;                (*SUITES*). A code no family document defines is UNPLACED
;;;;                and counted by class (UNPLACED-CLASS), never dropped.
;;;;   :catalogue   The public conformance catalogue's own anchors (decisions
;;;;                1383-1385, internal record of 2026-12-06, not built on 2026-12-06). A case
;;;;                element carrying the field spec-anchor — one or more
;;;;                spec:KEY#ID fragment citations, space-separated, the form
;;;;                the tree's citations already take — becomes one edge per
;;;;                anchor, placed by the same anchor map. CATALOGUE-EDGES
;;;;                reads any XML file so shaped; *PUBLIC-CATALOGUE* names
;;;;                where internal record of 2026-12-06 will write it.
;;;;   :test-set    BY HAND. data/spec-test-edges/test-sets.sexp, a row per
;;;;                test set naming its section(s) with their titles; every
;;;;                case of the set gets the set's sections.
;;;;
;;;; A FOURTH SOURCE, KEPT APART (internal record of 2026-12-06, decision of 2026-12-06): :decision, a
;;;; decision of the decisions register (docs/decisions/register.xml,
;;;; private) -> each section it reads, placed by spec-queries when the
;;;; register was written: (:decision :register NIL decision-N KEY SECTION
;;;; :reads CITED), read by tools/decisions-register.lisp's DECISION-EDGES.
;;;; A decision reads a section; it does not test it. So it is not in
;;;; *SOURCES*: EDGES gives it only when asked by name, the census and the
;;;; code-only list never count it, and the query :decisions reads it. A
;;;; tree without the register (the public snapshot) has none.
;;;;
;;;; TRACKED TABLES (data/spec-test-edges/): error-codes.sexp, the error-code
;;;; source's placements and counts, written by WRITE-ERROR-TABLE; and
;;;; test-sets.sexp, written by hand. The gate label spec-test-edges
;;;; (test/spec-test-edges-tests.lisp) re-derives the first and re-checks the
;;;; second against the tracked documents, so a section renamed or a code
;;;; moved is red.
;;;;
;;;; Usage, from lisp-eval (the engine loaded; the corpora linked for the
;;;; case-level answers):
;;;;   (load "tools/spec-test-edges.lisp")
;;;;   (spec-test-edges:registry)
;;;;   (spec-test-edges:query :cases :key :xslt-30 :section "try-catch")
;;;;   (spec-test-edges:query :cases :key :xslt-30 :section "try-catch" :source :test-set)
;;;;   (spec-test-edges:query :code-only :key :xslt-30)
;;;;   (spec-test-edges:query :unreached :key :xslt-30)
;;;;   (spec-test-edges:query :census)
;;;;   (spec-test-edges:write-error-table)   ; after a corpus or a copy moves

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-QUERIES")
    (load (merge-pathnames "tools/spec-queries.lisp"
                           (asdf:system-source-directory :cl-xml-vocabularies)))))

;; The harness's loader (tools/load-without-reload.lisp, internal record of 2026-11-28), found
;; beside this file: %CODE-SECTIONS loads spec-cohesion through it, never by
;; a direct ASDF call (discipline-guards' direct-load guard).
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defpackage #:spec-test-edges
  (:use #:cl)
  (:export #:query #:registry #:edges #:*suites* #:*sources* #:*public-catalogue*
           #:suite-cases #:place-code #:unplaced-class #:anchor-map #:section-titles
           #:error-table #:write-error-table #:read-error-table
           #:test-set-table #:catalogue-edges #:code-sections #:census
           #:+catalogue-field+ #:catalogue-sets #:section-problem #:code-row-problem
           #:error-code-edges #:test-set-edges #:*error-table* #:*test-set-table*
           #:corpus-present-p #:decision-edges
           #:suite-dir #:suite-corpus-absent #:suite-corpus-absent-suite
           #:suite-corpus-absent-dir #:require-corpora))

(in-package #:spec-test-edges)

(defparameter *suites*
  '((:xslt30 :corpus :xslt30-test :dir "test/xslt30-test/" :family (:xslt-30 :xpath-31 :fn-31 :ser-31))
    (:qt3    :corpus :qt3tests    :dir "test/qt3tests/"    :family (:xpath-31 :xquery-31 :fn-31 :ser-31 :xquf-30))
    (:qt4    :corpus :qt4tests    :dir "test/qt4tests/"    :family (:xpath-40 :xquery-40 :fn-40 :ser-40 :xquf-30))
    (:xslt40 :corpus :xslt40-test :dir "test/xslt40-test/" :family (:xslt-40 :xpath-40 :fn-40 :ser-40)))
  "Suite -> its CORPUS (data/corpora.sexp's name, resolved by
   CORPUS-CACHE:CORPUS-ROOT: SUITE-DIR), the project-relative DIR read only
   when corpus-cache is not loaded (the links tools/verify-everything.lisp's
   CHECK-CORPORA makes), and its FAMILY: the spec-queries keys a code the
   suite expects is looked up in, in order. The XSLT 3.0 suite is judged by
   the 3.1 generation the engine implements beside XSLT 3.0; the 4.0
   corpora by the 4.0 drafts; the Update Facility 3.0 Note is the update
   specification both XQuery suites read (qt4's upd/ sets).")

(defparameter *sources* '(:error-code :catalogue :test-set)
  "The three sources of the edge, in the order decision of 2026-12-05 gives them.")

(defun repo-path (rel)
  "REL, a project-root-relative path, as a pathname."
  (merge-pathnames rel (asdf:system-source-directory :cl-xml-vocabularies)))

(defun sym (name package)
  "The engine symbol NAME in PACKAGE, or NIL — every engine call goes
   through this, so the file loads without the engine (spec-queries' SYM)."
  (let ((p (find-package package)))
    (and p (find-symbol name p))))

(defun suite-plist (suite)
  "SUITE's row of *SUITES*; an unknown suite is an error naming the known."
  (or (cdr (assoc suite *suites*))
      (error "spec-test-edges: no suite ~S (suites: ~{~(~A~)~^ ~})" suite (mapcar #'car *suites*))))

(defun suite-family (suite)
  "The spec-queries keys SUITE's expected codes are placed in (*SUITES*)."
  (getf (suite-plist suite) :family))

(defun suite-dir (suite)
  "SUITE's corpus directory, as the gate reads it: CORPUS-CACHE:CORPUS-ROOT of
   its :CORPUS (the digest-checked cache when filled, else the manifest's
   path under the project), loading cl-xml-vocabularies/corpora (no
   dependencies) when it is not loaded. A worktree whose corpora are served
   through the cache, with no test/ link, so reads the same cases (internal record of 2026-12-07;
   internal record of 2026-12-07's question 2). A suite with no :CORPUS reads its
   project-relative :DIR."
  (let ((plist (suite-plist suite)))
    (cond ((getf plist :corpus)
           (unless (sym "CORPUS-ROOT" "CORPUS-CACHE")
             (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))
           (funcall (symbol-function (sym "CORPUS-ROOT" "CORPUS-CACHE")) (getf plist :corpus)))
          (t (repo-path (getf plist :dir))))))

(defun corpus-present-p (suite)
  "SUITE's catalogue is on this machine (a public snapshot has no corpora)."
  (and (probe-file (merge-pathnames "catalog.xml" (suite-dir suite))) t))

(define-condition suite-corpus-absent (error)
  ((suite :initarg :suite :reader suite-corpus-absent-suite)
   (dir :initarg :dir :reader suite-corpus-absent-dir))
  (:report (lambda (c stream)
             (format stream "spec-test-edges: suite ~(~A~)'s corpus is absent (no catalog.xml in ~A); its cases would be missing from every edge, so nothing that publishes the edges is written (link or fill the corpora: tools/corpus.sh)"
                     (suite-corpus-absent-suite c) (suite-corpus-absent-dir c))))
  (:documentation "A suite spec-test-edges reads has no corpus here (internal record of 2026-12-07)."))

(defun require-corpora (&optional (suites (mapcar #'car *suites*)))
  "Signal SUITE-CORPUS-ABSENT for the first of SUITES whose corpus is not on
   this machine; else NIL. For a writer of a PUBLISHED artefact built from the
   edges (CONFORMANCE-CATALOGUE-DOC:WRITE-PAGE), where a missing suite would
   silently credit its sections to the other sources."
  (dolist (s suites)
    (unless (corpus-present-p s)
      (error 'suite-corpus-absent :suite s :dir (namestring (suite-dir s))))))

(defun split (string &optional (separators (list #\Newline)))
  "STRING's non-empty pieces between SEPARATORS (lines, by default)."
  (remove "" (uiop:split-string string :separator separators) :test #'string=))

(defun xpath-string (xpath doc)
  "XPath 3.1 over DOC (a parsed catalogue) through the engine, as a string;
   names are matched with *: — a catalogue is in the FOTS namespace."
  (let ((v (progv (list (sym "*DEFAULT-ELEMENT-NAMESPACE*" "CL-XML-VOCABULARIES/DOM")) (list "")
             (funcall (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL") xpath
                      :environment (funcall (sym "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL")
                                            :context-item doc)))))
    (cond ((stringp v) v) ((null v) "") (t (princ-to-string v)))))

(defun parse-file (path)
  (funcall (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM") path))

(defvar *suite-cases* (make-hash-table)
  "Suite -> SUITE-CASES' answer, memoised per image.")

(defun suite-cases (suite)
  "Every test case of SUITE's catalogue, as (SET FILE CASE CODES) lists in
   catalogue order: SET the test set's name, FILE its file relative to the
   corpus, CASE the case's name, CODES the distinct error codes its expected
   result names anywhere (an error inside any-of or all-of too), as the
   catalogue spells them. NIL when the corpus is not on this machine."
  (or (gethash suite *suite-cases*)
      (setf (gethash suite *suite-cases*)
            (when (corpus-present-p suite)
              (let* ((dir (suite-dir suite))
                     (catalogue (parse-file (merge-pathnames "catalog.xml" dir))))
                (loop for set-line in (split (xpath-string "string-join(//*:test-set ! concat(@name, ' ', @file), codepoints-to-string(10))" catalogue))
                      for (set file) = (split set-line '(#\Space))
                      nconc (loop for case-line in (split (xpath-string "string-join(//*:test-case ! string-join((@name, distinct-values(.//*:result//*:error/@code)), ' '), codepoints-to-string(10))"
                                                                          (parse-file (merge-pathnames file dir))))
                                  for (case . codes) = (split case-line '(#\Space))
                                  collect (list set file case codes))))))))

(defun catalogue-sets (suite)
  "The name of every test set SUITE's catalogue lists, in catalogue order — a
   set with no case among them, which SUITE-CASES cannot show. NIL without
   the corpus."
  (when (corpus-present-p suite)
    (split (xpath-string "string-join(//*:test-set/@name, codepoints-to-string(10))"
                         (parse-file (merge-pathnames "catalog.xml" (suite-dir suite)))))))

(defvar *maps* (make-hash-table :test 'equal)
  "(KIND . KEY) -> the hash table ANCHOR-MAP, LINK-MAP or SECTION-TITLES built
   for KEY, memoised per image: one spec-queries evaluation each.")

(defun anchor-map (key)
  "KEY's document's ids -> the id of the innermost section holding each (a
   section maps to itself), read by spec-queries' :ANCHOR-SECTIONS. An id
   outside every section maps to NIL."
  (or (gethash (cons :anchors key) *maps*)
      (setf (gethash (cons :anchors key) *maps*)
            (let ((h (make-hash-table :test 'equal)))
              (dolist (l (split (spec-queries:query :anchor-sections key)) h)
                (destructuring-bind (&optional id section) (split l '(#\Space))
                  (unless (or (null id) (nth-value 1 (gethash id h))) ; the first carrier of a repeated id
                    (setf (gethash id h) section))))))))

(defun link-map (key)
  "KEY's document's link targets -> the sections holding a link to each, in
   document order, read by spec-queries' :LINK-SECTIONS."
  (or (gethash (cons :links key) *maps*)
      (setf (gethash (cons :links key) *maps*)
            (let ((h (make-hash-table :test 'equal)))
              (dolist (l (split (spec-queries:query :link-sections key)) h)
                (destructuring-bind (&optional target section) (split l '(#\Space))
                  (when section ; an empty href (#) or a link outside every section names none
                    (setf (gethash target h) (append (gethash target h) (list section))))))))))

(defun section-titles (key)
  "KEY's document's section ids -> each section's title (its heading without
   its number), read by spec-queries' :SECTION-TITLES over every section: the
   name a pinned edge holds, so a section renamed under it is seen."
  (or (gethash (cons :titles key) *maps*)
      (setf (gethash (cons :titles key) *maps*)
            (let ((h (make-hash-table :test 'equal)))
              (dolist (l (split (spec-queries:query :section-titles key :prefix "")) h)
                (let ((bar (search " | " l)))
                  (when bar
                    (setf (gethash (subseq l 0 bar) h) (subseq l (+ bar 3))))))))))

(defun code-name (raw)
  "The error code RAW names, as (values NAME CLASS): NAME the local name of a
   code in the W3C error namespace (err:XPTY0004, Q{http://www.w3.org/2005/xqt-errors}XPTY0004
   and XPTY0004 are one code), or NIL with CLASS :wildcard (the catalogue's
   `*', any error) or :foreign-namespace (a code in another namespace — the
   EXPath modules' and the like, which no tracked specification defines)."
  (let ((err-ns "http://www.w3.org/2005/xqt-errors"))
    (cond ((string= raw "*") (values nil :wildcard))
          ((and (> (length raw) 2) (string= "Q{" raw :end2 2))
           (let ((close (position #\} raw)))
             (if (and close (string= err-ns (subseq raw 2 close)))
                 (values (subseq raw (1+ close)) nil)
                 (values nil :foreign-namespace))))
          ((find #\: raw)
           (if (string= "err:" raw :end2 (min 4 (length raw)))
               (values (subseq raw 4) nil)
               (values nil :foreign-namespace)))
          (t (values raw nil)))))

(defun place-code (code keys)
  "Where error CODE (a local name, CODE-NAME's) lives in the documents KEYS,
   as (KEY SECTION ROLE) lists: ROLE :defines for the section holding its
   defining anchor — err-CODE, the XSLT family's prose shape, or ERRCODE, the
   XPath family's appendix shape: the two ERROR-DEFINITION reads — and :cites
   for each other section linking to that anchor, in document order. NIL when
   no document of KEYS defines it."
  (loop for key in keys
        nconc (let* ((anchors (anchor-map key))
                     (anchor (find-if (lambda (a) (nth-value 1 (gethash a anchors)))
                                      (list (concatenate 'string "err-" code)
                                            (concatenate 'string "ERR" code)))))
                (when anchor
                  (let ((home (gethash anchor anchors)))
                    (cons (list key home :defines)
                          (loop for s in (remove-duplicates (gethash anchor (link-map key))
                                                            :test #'equal :from-end t)
                                unless (equal s home)
                                  collect (list key s :cites))))))))

(defun other-keys ()
  "Where an unplaced code is looked for to say why: every family's documents,
   and the older generations no suite is judged by (XSLT 2.0, XPath 2.0, F&O
   3.0 and 2.0) — a code a suite still expects that only an older edition
   defines is :other-family, not :undefined."
  (remove-duplicates (append (loop for (s) in *suites* append (suite-family s))
                             '(:xslt-20 :xpath-20 :fn-30 :fn-20))
                     :from-end t))

(defun unplaced-class (raw suite)
  "NIL when RAW, a code SUITE expects, is placed in SUITE's family; else why
   not: :wildcard, :foreign-namespace (CODE-NAME), :other-family (a document
   of another suite's family, or of an older generation, defines it — OTHER-KEYS
   — its own family's none), :no-document
   (a Full Text FT code: XQuery and XPath Full Text has no tracked copy) or
   :undefined (no tracked document of any family defines it — withdrawn,
   renamed, or the suite's own)."
  (multiple-value-bind (code class) (code-name raw)
    (cond (class class)
          ((place-code code (suite-family suite)) nil)
          ((place-code code (other-keys)) :other-family)
          ((string= "FT" code :end2 (min 2 (length code))) :no-document)
          (t :undefined))))

(defun error-code-edges (suite &optional (rows (read-error-table)))
  "Source :error-code over SUITE: an edge (:error-code SUITE SET CASE KEY
   SECTION ROLE CODE) per place the tracked table ROWS (*ERROR-TABLE*) gives a
   code a case expects, the places in SUITE's family only; CODE as the
   catalogue spells it. The table, not a fresh derivation, so that the edges
   are what the gate holds (the label's FRESH cell compares the two). NIL
   without the corpus or the table."
  (let ((places (make-hash-table :test 'equal))
        (family (suite-family suite)))
    (dolist (row rows)
      (when (eq (first row) :code)
        (setf (gethash (getf row :code) places)
              (remove-if-not (lambda (p) (member (first p) family)) (getf row :places)))))
    (loop for (set nil case codes) in (suite-cases suite)
          nconc (loop for raw in codes
                      nconc (loop for (key section role) in (gethash raw places)
                                  collect (list :error-code suite set case key section role raw))))))

(defparameter *test-set-table* "data/spec-test-edges/test-sets.sexp"
  "Source :test-set's table, written by hand: one row per test set,
   (:suite S :set NAME :basis B :sections ((KEY SECTION-ID TITLE) …)), B
   :element (the section holding the set's instruction's or declaration's
   element-NAME syntax box), :function (the section func-NAME heads) or :read
   (placed by reading the set's description and its cases).")

(defun read-forms (rel)
  "Every form of the project file REL, read with the standard syntax in this
   package; NIL when the file is absent."
  (let ((path (repo-path rel)))
    (when (probe-file path)
      (with-open-file (in path :external-format :utf-8)
        (with-standard-io-syntax
          (let ((*package* (find-package '#:spec-test-edges))
                (*read-eval* nil))
            (loop for form = (read in nil in)
                  until (eq form in)
                  collect form)))))))

(defun test-set-table (&optional (rel *test-set-table*))
  "The rows of the hand table REL (*TEST-SET-TABLE*), in file order."
  (read-forms rel))

(defun test-set-edges (suite &optional (rows (test-set-table)))
  "Source :test-set over SUITE: an edge (:test-set SUITE SET CASE KEY SECTION
   :set NIL) for every case of a set a row of ROWS names, per section the row
   gives."
  (let ((by-set (make-hash-table :test 'equal)))
    (dolist (row rows)
      (when (eq (getf row :suite) suite)
        (setf (gethash (getf row :set) by-set) (getf row :sections))))
    (loop for (set nil case) in (suite-cases suite)
          nconc (loop for (key section) in (gethash set by-set)
                      collect (list :test-set suite set case key section :set nil)))))

(defparameter +catalogue-field+ "spec-anchor"
  "THE FIELD the public conformance catalogue (decisions 1383-1385; internal record of 2026-12-06
   writes it) carries on a case element for source :catalogue: an attribute
   whose value is one or more fragment citations spec:KEY#ID, space-separated
   — the form citation-targets already judges in the tree's own citations, KEY
   a spec-queries key, ID an anchor of its document (a section's own id, or an
   anchor inside one: err-CODE, element-NAME, func-NAME). Each becomes one edge,
   to the section holding the anchor, with no further work.")

(defparameter *public-catalogue* "data/conformance-catalogue/"
  "Where source :catalogue reads the public conformance catalogue: internal record of 2026-12-06's
   directory (decisions 1383-1385), its two catalogues (xslt/catalog.xml in
   xslt30-test's format, qt/catalog.xml in qt4tests') and their test-set
   files. The label's cells read the planted catalogue
   test/spec-test-edges/catalogue.xml beside it.")

(defun parse-citation (citation)
  "spec:KEY#ID as (values KEY ID), KEY a keyword; NIL for anything else."
  (let ((hash (position #\# citation)))
    (when (and hash (> hash 5) (string= "spec:" citation :end2 5))
      (values (intern (string-upcase (subseq citation 5 hash)) :keyword)
              (subseq citation (1+ hash))))))

(defun catalogue-edges (&optional (rel *public-catalogue*))
  "Source :catalogue: an edge (:catalogue :public SET CASE KEY SECTION :anchor
   CITATION) per citation of every element carrying +CATALOGUE-FIELD+ (in any
   namespace: internal record of 2026-12-06's catalogue writes it as ccx:spec-anchor, since
   neither W3C schema has a place for it) — CASE the element's name (or id),
   SET the name of the nearest named ancestor, SECTION the section holding the
   cited anchor (ANCHOR-MAP). REL is one catalogue file, or a directory whose
   xslt/catalog.xml and qt/catalog.xml name the test-set files read (each
   test-set's @file, relative to its catalog). A citation that is not
   spec:KEY#ID, or whose anchor its document lacks, makes an edge with
   SECTION NIL, which the label reds. NIL when REL is absent."
  (let ((path (repo-path rel)))
    (flet ((file-edges (file)
             (loop for line in (split (xpath-string (format nil "string-join(//*[@*:~a] ! concat((@name, @id, '?')[1], '|', string((ancestor::*[@name][1]/@name, '')[1]), '|', normalize-space(@*:~:*~a)), codepoints-to-string(10))"
                                                            +catalogue-field+)
                                                    (parse-file file)))
                   nconc (destructuring-bind (case set anchors) (uiop:split-string line :separator "|")
                           (loop for citation in (split anchors '(#\Space))
                                 collect (multiple-value-bind (key id) (parse-citation citation)
                                           (list :catalogue :public set case key
                                                 (and key (ignore-errors (gethash id (anchor-map key))))
                                                 :anchor citation)))))))
      (cond ((uiop:directory-pathname-p path)
             (loop for kind in '("xslt/" "qt/")
                   for catalog = (merge-pathnames (concatenate 'string kind "catalog.xml") path)
                   when (probe-file catalog)
                     nconc (loop for file in (split (xpath-string "string-join(//*:test-set/@file, codepoints-to-string(10))"
                                                                  (parse-file catalog)))
                                 when (plusp (length file))
                                   nconc (file-edges (merge-pathnames file catalog)))))
            ((probe-file path) (file-edges path))))))

(defun decision-edges ()
  "The fourth source, :decision, kept apart (the file header): an edge
   (:decision :register NIL decision-N KEY SECTION :reads CITED) per section
   a row of the decisions register reads, through
   tools/decisions-register.lisp. NIL when the tree has no register.

   Unit: one edge per (decision, section) pair."
  (unless (find-package "DECISIONS-REGISTER")
    (load (repo-path "tools/decisions-register.lisp")))
  (funcall (find-symbol "DECISION-EDGES" "DECISIONS-REGISTER")))

(defun edges (&key (sources *sources*) (suites (mapcar #'car *suites*)))
  "Every edge of SOURCES over SUITES, each (SOURCE SUITE SET CASE KEY SECTION
   ROLE VIA): ROLE :defines or :cites with VIA the code (:error-code), :anchor
   with VIA the citation (:catalogue, whose cases are the public catalogue's
   own, suite :public, read whatever SUITES says), :set (:test-set);
   :reads with VIA the section as the sources cite it (:decision, the
   fourth source, given only when SOURCES names it: the default
   *SOURCES* holds the three test sources).

   Unit: one edge is one (case, section) pair a source asserts — a case
   expecting two codes defined in one section is two edges."
  (append (when (member :error-code sources)
            (loop for s in suites nconc (error-code-edges s)))
          (when (member :catalogue sources)
            (catalogue-edges))
          (when (member :test-set sources)
            (let ((rows (test-set-table)))
              (loop for s in suites nconc (test-set-edges s rows))))
          ;; internal record of 2026-12-06: the fourth source only when named, never by default
          (when (member :decision sources)
            (decision-edges))))

(defun %code-sections ()
  "The code side: (KEY . SECTION) -> how many citation sites in src/ name
   that section, from spec-cohesion's citation index (BUILD-INDEX, the index
   citation-targets judges): a section citation through the derived section
   table's anchor for its number, a fragment citation (spec:KEY#ID) through
   ANCHOR-MAP to the section holding the anchor. A citation of a document
   spec-queries has no key for, or one the table or the document cannot
   place, is left out (citation-targets reports those). Loads
   cl-xml-vocabularies/spec-cohesion when it is not loaded."
  (unless (sym "BUILD-INDEX" "CL-XML-VOCABULARIES/SPEC-COHESION")
    (load-without-reload:load-without-reload "cl-xml-vocabularies/spec-cohesion"))
  (flet ((f (name) (symbol-function (sym name "CL-XML-VOCABULARIES/SPEC-COHESION"))))
    (let ((kind (f "EDGE-KIND")) (skey (f "EDGE-SPEC-KEY")) (sid (f "EDGE-SPEC-ID"))
          (entry (f "SECTION-ENTRY"))
          (keys (mapcar #'car spec-queries:*spec-files*))
          (h (make-hash-table :test 'equal)))
      (dolist (e (funcall (f "BUILD-INDEX")) h)
        (let* ((key (let ((k (funcall skey e)))
                      (and k (spec-queries::canonical-key k))))
               (id (and key (member key keys)
                        (case (funcall kind e)
                          (:spec-section (getf (funcall entry (funcall sid e) (funcall skey e)) :anchor))
                          (:spec-fragment (string-left-trim "#" (funcall sid e))))))
               (section (and id (ignore-errors (gethash id (anchor-map key))))))
          (when section
            (incf (gethash (cons key section) h 0))))))))

(defvar *code-sections* nil
  "%CODE-SECTIONS' answer, memoised per image by CODE-SECTIONS.")

(defun code-sections ()
  "(KEY . SECTION) -> citation sites in src/ (%CODE-SECTIONS), memoised.

   Unit: one entry per section cited; its value counts sites."
  (or *code-sections* (setf *code-sections* (%code-sections))))

(defparameter *queries*
  '((:cases (:key :section &optional :source)
     "The cases that test section SECTION of KEY's document, as `source suite set case role via' lines, by source (all, or SOURCE alone) — an error-code edge and a test-set edge are never one line.")
    (:code-only (&optional :key)
     "The sections code in src/ cites that no test edge of any source reaches, as `key | section | title | sites' lines, most-cited first: the input of decision of 2026-12-05's documentation of conformance the W3C suites do not cover.")
    (:unreached (:key)
     "The sections of KEY's document that neither a test edge nor a citation in src/ reaches, as `key | section | title' lines in document order.")
    (:decisions (&optional :key :section)
     "The decisions of the register that read a section (the fourth source, kept apart), as `decision | key | section | title | cited' lines, of KEY's document only, or of its section SECTION only, when given.")
    (:census ()
     "Per tracked document: its sections, those code cites, and per source its edges and the sections they reach; then the sections code cites with no test, and those nothing reaches — `key | sections N | code N | error-code E/S | catalogue E/S | test-set E/S | code-only N | unreached N' lines."))
  "The registered queries: (NAME LAMBDA-LIST DOC). QUERY dispatches on NAME.")

(defun registry (&optional (stream *standard-output*))
  "The whole surface, one line per query: NAME (params) — intent; then the
   sources and the suites."
  (loop for (name params doc) in *queries*
        do (format stream "~&~(~A~) ~(~A~) — ~A~%" name params doc))
  (format stream "~&sources: ~{~(~A~)~^ ~}; kept apart: decision~%suites: ~{~(~A~)~^ ~}~%" *sources* (mapcar #'car *suites*))
  (length *queries*))

(defvar *edges* nil
  "EDGES with every source over every suite, memoised per image by QUERY
   (the corpora and the copies do not move under a running image).")

(defun all-edges ()
  (or *edges* (setf *edges* (edges))))

(defun reached-sections (edges)
  "(KEY . SECTION) -> how many EDGES reach it."
  (let ((h (make-hash-table :test 'equal)))
    (loop for (nil nil nil nil key section) in edges
          when section do (incf (gethash (cons key section) h 0)))
    h))

(defun census (&key (edges (all-edges)) (code (code-sections)) (keys (spec-queries:spec-keys)))
  "Per tracked document of KEYS, a plist: :key, :sections (its sections),
   :code (sections src/ cites), :by-source ((SOURCE EDGES SECTIONS) …), :tested
   (sections any edge reaches), :code-only (cited, no edge), :unreached
   (neither). A document whose copy will not open is left out.

   Unit: one plist per document; its numbers count sections, except EDGES."
  (loop for key in keys
        for titles = (ignore-errors (section-titles key))
        when titles
          collect (let* ((mine (remove key edges :key #'fifth :test-not #'eq))
                         (reached (reached-sections mine))
                         (cited (loop for (k . s) being the hash-keys of code
                                      when (and (eq k key) (gethash s titles)) collect s))
                         (tested (loop for (nil . s) being the hash-keys of reached
                                       when (gethash s titles) collect s)))
                    (list :key key
                          :sections (hash-table-count titles)
                          :code (length cited)
                          :by-source (loop for source in *sources*
                                           for those = (remove source mine :key #'first :test-not #'eq)
                                           collect (list source (length those)
                                                         (hash-table-count (reached-sections those))))
                          :tested (length tested)
                          :code-only (length (set-difference cited tested :test #'string=))
                          :unreached (loop for s being the hash-keys of titles
                                           count (not (or (member s cited :test #'string=)
                                                          (member s tested :test #'string=))))))))

(defun query (name &key key section source)
  "Run the registered query NAME (*QUERIES*, (REGISTRY)). Returns the answer
   as a string, one record per line, empty when there is none.

   Unit: one LINE per record — an edge for :cases, a section for :code-only
   and :unreached, a document for :census."
  (flet ((title (k s) (or (ignore-errors (gethash s (section-titles k))) "?"))
         (out (lines) (format nil "~{~A~^~%~}" lines)))
    (ecase name
      (:cases
       (out (loop for (src suite set case k s role via) in (all-edges)
                  when (and (eq k key) (equal s section) (or (null source) (eq src source)))
                    collect (format nil "~(~A ~A~) ~A ~A ~(~A~) ~A" src suite set case role (or via "")))))
      (:code-only
       (let ((reached (reached-sections (all-edges))))
         (out (mapcar (lambda (row) (format nil "~(~A~) | ~A | ~A | ~D" (first row) (second row) (title (first row) (second row)) (third row)))
                      (sort (loop for k being the hash-keys of (code-sections) using (hash-value n)
                                  when (and (or (null key) (eq (car k) key))
                                            (not (gethash k reached)))
                                    collect (list (car k) (cdr k) n))
                            #'> :key #'third)))))
      (:unreached
       (let ((reached (reached-sections (all-edges)))
             (code (code-sections)))
         (out (loop for l in (split (spec-queries:query :section-titles key :prefix ""))
                    for id = (subseq l 0 (or (search " | " l) 0))
                    unless (or (gethash (cons key id) reached) (gethash (cons key id) code))
                      collect (format nil "~(~A~) | ~A" key l)))))
      (:decisions
       (out (loop for (nil nil nil decision k s nil cited) in (decision-edges)
                  when (and (or (null key) (eq k key)) (or (null section) (equal s section)))
                    collect (format nil "~A | ~(~A~) | ~A | ~A | ~A" decision k s (title k s) cited))))
      (:census
       (out (loop for row in (census)
                  collect (format nil "~(~A~) | sections ~D | code ~D | ~{~{~(~A~) ~D/~D~}~^ | ~} | tested ~D | code-only ~D | unreached ~D"
                                  (getf row :key) (getf row :sections) (getf row :code) (getf row :by-source)
                                  (getf row :tested) (getf row :code-only) (getf row :unreached))))))))

(defparameter *error-table* "data/spec-test-edges/error-codes.sexp"
  "Source :error-code's tracked table, written by WRITE-ERROR-TABLE from the
   corpora and the tracked documents; the label re-derives it (ERROR-TABLE)
   and reds on any difference.")

(defun error-table (&key (suites (remove-if-not #'corpus-present-p (mapcar #'car *suites*))))
  "Source :error-code as data, derived now: for each of SUITES a row (:suite S
   :cases N :error-cases N :placed-cases N :unplaced ((CLASS CASES CODES) …)),
   an error case PLACED when every code it expects is (UNPLACED-CLASS); then a
   row (:code C :cases ((SUITE . N) …) :places ((KEY SECTION ROLE) …)) per code
   some suite places, its places over the families of the suites expecting
   it; then (:unplaced C :suites ((SUITE . CLASS) …)) per code some suite
   cannot place; then (:section KEY SECTION TITLE) for every section a place
   names — the title a renamed section would no longer match.

   Unit: one row per suite, per code, per unplaced code, per section."
  (let ((codes (make-hash-table :test 'equal))  ; raw -> ((suite . n) …)
        (suite-rows '()))
    (dolist (suite suites)
      (let ((cases 0) (error-cases 0) (placed 0) (unplaced (make-hash-table)))
        (loop for (nil nil nil raws) in (suite-cases suite)
              do (incf cases)
                 (when raws
                   (incf error-cases)
                   (let ((classes (remove nil (mapcar (lambda (r) (unplaced-class r suite)) raws))))
                     (if classes
                         (dolist (c (remove-duplicates classes)) (incf (car (or (gethash c unplaced) (setf (gethash c unplaced) (list 0))))))
                         (incf placed)))
                   (dolist (r raws)
                     (let ((cell (assoc suite (gethash r codes))))
                       (if cell (incf (cdr cell)) (push (cons suite 1) (gethash r codes)))))))
        (push (list :suite suite :cases cases :error-cases error-cases :placed-cases placed
                    :unplaced (sort (loop for c being the hash-keys of unplaced using (hash-value v)
                                          collect (list c (car v)
                                                        (let ((n 0))
                                                          (maphash (lambda (raw by) (when (and (assoc suite by) (eq c (unplaced-class raw suite))) (incf n))) codes)
                                                          n)))
                                    #'string< :key (lambda (x) (string (first x)))))
              suite-rows)))
    (let ((code-rows '()) (unplaced-rows '()) (sections (make-hash-table :test 'equal)))
      (dolist (raw (sort (loop for k being the hash-keys of codes collect k) #'string<))
        (let* ((by (sort (copy-list (gethash raw codes)) #'string< :key (lambda (x) (string (car x)))))
               (code (code-name raw))
               (keys (remove-duplicates (loop for (s) in by append (suite-family s)) :from-end t))
               (places (and code (place-code code keys)))
               (misses (loop for (s) in by for c = (unplaced-class raw s) when c collect (cons s c))))
          (when places
            (push (list :code raw :cases by :places places) code-rows)
            (loop for (k s) in places do (setf (gethash (cons k s) sections) t)))
          (when misses
            (push (list :unplaced raw :suites misses
                        :defined-in (and code (remove-duplicates (mapcar #'first (place-code code (other-keys)))
                                                                 :from-end t)))
                  unplaced-rows))))
      (append (nreverse suite-rows) (nreverse code-rows) (nreverse unplaced-rows)
              (loop for (k . s) in (sort (loop for k being the hash-keys of sections collect k)
                                         (lambda (a b) (or (string< (string (car a)) (string (car b)))
                                                           (and (string= (string (car a)) (string (car b)))
                                                                (string< (or (cdr a) "") (or (cdr b) ""))))))
                    collect (list :section k s (gethash s (section-titles k))))))))

(defun write-error-table (&key (rows (error-table)) (rel *error-table*))
  "Write ROWS (ERROR-TABLE) to REL, a row per line under a header saying what
   the table is and what holds it. Returns the number of rows."
  (let ((path (repo-path rel)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (format out ";;;; ~A — source :error-code of the spec -> test case edge~%" rel)
      (format out ";;;; (internal record of 2026-12-05, decision of 2026-12-05; tools/spec-test-edges.lisp): every error code~%")
      (format out ";;;; the W3C suites expect, placed in the section holding its defining anchor~%")
      (format out ";;;; (:defines) and the sections linking to it (:cites), by spec-queries over the~%")
      (format out ";;;; tracked documents of the suite's family; the codes no family document~%")
      (format out ";;;; defines, by class; and the title of every section placed. Written by~%")
      (format out ";;;; SPEC-TEST-EDGES:WRITE-ERROR-TABLE; the label spec-test-edges re-derives it~%")
      (format out ";;;; and is red on any difference — re-run the writer when a corpus or a copy moves.~%")
      (with-standard-io-syntax
        (let ((*package* (find-package '#:spec-test-edges))
              (*print-pretty* nil))
          (dolist (row rows)
            (prin1 row out)
            (terpri out)))))
    (length rows)))

(defun read-error-table (&optional (rel *error-table*))
  "The tracked rows of REL (*ERROR-TABLE*), in file order."
  (read-forms rel))

(defun section-problem (key id title)
  "NIL when KEY's document has a section ID titled TITLE (SECTION-TITLES);
   else what is wrong, as a string — the stale-edge judgement every tracked
   row is held to."
  (let ((now (gethash id (section-titles key))))
    (cond ((null now) (format nil "~(~A~)#~A: no such section" key id))
          ((string/= now title) (format nil "~(~A~)#~A: titled ~S, the row says ~S" key id now title)))))

(defun code-row-problem (row)
  "NIL when ROW, a (:code C :cases … :places …) row of the error table, is
   where the documents put C now (PLACE-CODE over the families of the suites
   ROW counts); else what moved, as a string."
  (let* ((raw (getf row :code))
         (keys (remove-duplicates (loop for (s) in (getf row :cases) append (suite-family s)) :from-end t))
         (now (place-code (code-name raw) keys)))
    (unless (equal now (getf row :places))
      (format nil "~A: placed ~{~{~(~A~)#~A ~(~A~)~}~^, ~}; the row says ~{~{~(~A~)#~A ~(~A~)~}~^, ~}"
              raw (subseq now 0 (min 4 (length now))) (subseq (getf row :places) 0 (min 4 (length (getf row :places))))))))

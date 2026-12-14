;;;; test/citation-document-tests.lisp — the citation documents, their two
;;;; schemas, and the ratchet (narrative citation-graph-on-edit-2026-10).
;;;;
;;;;   PARITY    every spec-cohesion edge of every file lands in exactly
;;;;             one cite of that file's document — the document adds
;;;;             position, it neither drops nor invents a citation.
;;;;   GRAMMAR   every document valid against tools/citation/citations.rnc;
;;;;             fixtures it must refuse, one per thing it forbids.
;;;;   RULES     a positive control that fails no assertion, and a fixture
;;;;             per assertion of citations.sch failing EXACTLY it.
;;;;   RATCHET   over the tree, each assertion's failure count at most its
;;;;             tools/citation/ledger.sexp entry.

(defpackage #:citation-document-tests
  (:use #:cl)
  (:local-nicknames (#:cd #:citation-document)
                    (#:sc #:cl-xml-vocabularies/spec-cohesion)
                    (#:dom #:cl-xml-vocabularies/dom)
                    (#:rng #:cl-xml-vocabularies/relaxng)
                    (#:sch #:cl-xml-vocabularies/schematron)
                    (#:ev #:cl-xml-vocabularies/eval))
  (:export #:check))

(in-package #:citation-document-tests)

(defun root-dir () (asdf:system-source-directory :cl-xml-vocabularies))

(defparameter +skipped-real-citations+
  '(("src/spec-cohesion/ontology.lisp" "RFC 3986 §3.5"))
  "The DECLARED LOSS of SC::+SKIP-DIRECTORIES+: genuine citations inside a
   skipped directory, which no extractor reads. Measured 2026-10-04 over the
   145 §-references in the citation machinery (narrative
   citation-extraction-2026-10): no lexical rule separates its examples and
   reported speech from citations — the tight-quote rule catches 33, a
   phrase rule would drop 207 real citations elsewhere — so the directory
   stays skipped, by every consumer, and what it costs is listed here.
   CHECK checks each entry both ways: its file still holds the text, and is
   still skipped. Moved here from src/spec-cohesion/extract.lisp, CHECK its
   only reader (decision of 2026-11-25, internal record of 2026-11-25).")

(defparameter +site+
  "<site pointer=\"function(p::f)\" head=\"defun\" line=\"1\" end-line=\"3\">~A</site>")

(defparameter +cite+
  "<cite kind=\"spec-section\" ref=\"§1\" spec=\"xpath-31\" attribution=\"declared\" declared-spec=\"xpath-31\" carrier=\"docstring\" line=\"2\" column=\"4\"~@[ slug=\"~A\"~]/>")

(defun doc (&rest parts)
  (format nil "<citations xmlns=\"urn:cl-xml-vocabularies:citations\" file=\"src/x.lisp\">~{~A~}</citations>"
          parts))

(defun cite (&optional slug) (format nil +cite+ slug))
(defun site (&rest cites) (format nil +site+ (apply #'concatenate 'string cites)))

(defun edit (text old new)
  (let ((p (search old text)))
    (assert p () "fixture anchor ~S" old)
    (concatenate 'string (subseq text 0 p) new (subseq text (+ p (length old))))))

(defparameter *base* (doc (site (cite))))

(defparameter *scoped*
  (doc (format nil "<file-scope>~A</file-scope>"
               (edit (cite) "carrier=\"docstring\"" "carrier=\"comment\""))
       (format nil "<section first=\"function(p::f)\" line=\"5\" end-line=\"9\"><member pointer=\"function(p::f)\"/><member pointer=\"function(p::g)\"/>~A</section>"
               (edit (cite) "carrier=\"docstring\"" "carrier=\"comment\""))
       (site (cite)))
  "A file-scope citation, a section of two definitions, and a definition:
the positive control for scope.")

(defparameter +placement-source+
  ";;;; f.lisp — the whole file (XQuery 3.1 §3.1)

(in-package #:cl-user)

;;; A section of two (XQuery 3.1 §3.2)

(defun f () 1)

(defun g () 2)

;;; Another section (XQuery 3.1 §3.3)

;;; headings run together (XQuery 3.1 §3.4)

(defun h () 3)
;;; runs straight into its definition (XQuery 3.1 §3.5)
(defun k () 4)

;; a stray note (XQuery 3.1 §3.6)

(defun m () 5)

;;; a heading over nothing (XQuery 3.1 §3.7)
"
  "One citation in each placement: the ;;;; file, a ;;; section of two, two
;;; headings run together over one section, a ;;; comment running into its
definition, a stray ;; comment, and a ;;; heading with no form after it.")

(defparameter *grammar-refuses*
  `(("a citation in a symbol" ,(edit *base* "carrier=\"docstring\"" "carrier=\"token\""))
    ("a file-level citation in a docstring"
     ,(doc (format nil "<file-level>~A</file-level>"
                   (edit (cite) "carrier=\"docstring\"" "carrier=\"docstring\" placement=\"header\""))))
    ("a site named by a line" ,(edit *base* "function(p::f)" "lines(1-3)"))
    ("an unknown kind" ,(edit *base* "spec-section" "footnote"))
    ("a slug outside the charset" ,(doc (site (cite "Not_A_Slug"))))))

(defparameter *rule-fixtures*
  `(("unique-site" ,(doc (site (cite)) (site (cite))))
    ("named-site" ,(edit *base* "function(p::f)" "form(3)"))
    ("attached"
     ,(doc (format nil "<file-level>~A</file-level>~A"
                   (edit (cite) "carrier=\"docstring\"" "carrier=\"comment\" placement=\"detached\"")
                   (site (cite)))))
    ("declared" ,(edit *base* "attribution=\"declared\"" "attribution=\"path\""))
    ("attributed" ,(edit *base* "attribution=\"declared\"" "attribution=\"none\"")))
  "Assertion id → a document that fails exactly it.")

(defun root-element (doc) (find :element (dom:child-nodes doc) :key #'dom:node-type))

(defun failed-ids (svrl)
  (let ((v (ev:evaluate-xpath
            "//Q{http://purl.oclc.org/dsdl/svrl}failed-assert/@id ! string(.)"
            :environment (ev:make-environment :context-item svrl))))
    (if (listp v) v (list v))))

(defun read-ledger ()
  (with-open-file (s (merge-pathnames "tools/citation/ledger.sexp" (root-dir)))
    (let ((*read-eval* nil)) (read s))))

(defun check (&key verbose)
  "(values PASS FAIL)."
  (let* ((root (root-dir))
         (grammar (rng::compile-compact
                   (uiop:read-file-string (merge-pathnames "tools/citation/citations.rnc" root))))
         (rules (sch:compile-schematron (merge-pathnames "tools/citation/citations.sch" root)))
         (pass 0) (fail 0))
    (labels ((note (ok fmt &rest args)
               (if ok (incf pass) (incf fail))
               (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok fmt args)))
             (grammar-ok (doc) (rng:validate grammar (root-element doc)))
             (rule-failures (doc) (failed-ids (sch:validate rules doc))))
      ;; fixtures
      (let ((base (dom:parse-xml *base*)))
        (note (and (grammar-ok base) (null (rule-failures base))) "base fixture: valid, no rule fails"))
      (let ((slugged (dom:parse-xml (doc (site (cite "first-use") (cite "second-use"))))))
        (note (and (grammar-ok slugged) (null (rule-failures slugged)))
              "one section cited twice, told apart by slugs: no rule fails"))
      ;; repetition is not a defect: one edge, its mentions counted
      (let ((twice (dom:parse-xml (doc (site (cite) (cite))))))
        (note (and (grammar-ok twice) (null (rule-failures twice)))
              "one section cited twice making the same claim, no slugs: no rule fails"))
      (let ((scoped (dom:parse-xml *scoped*)))
        (note (and (grammar-ok scoped) (null (rule-failures scoped)))
              "a file-scope citation and a section of two: valid, no rule fails"))
      ;; PLACEMENT: each comment style lands where the convention says
      (uiop:with-temporary-file (:pathname tmp :type "lisp" :stream s :direction :output
                                 :external-format :utf-8)
        (write-string +placement-source+ s)
        (finish-output s)
        (multiple-value-bind (sites file-level) (cd:file-citations tmp "src/f.lisp")
          (flet ((refs (cites) (mapcar (lambda (c) (getf c :spec-id)) cites))
                 (scoped (scope) (remove scope sites :key #'cd::site-scope :test-not #'eq)))
            (let ((file (first (scoped :file)))
                  (sections (scoped :section))
                  (definitions (scoped :definition)))
              (note (equal (refs (and file (cd::site-cites file))) '("§3.1"))
                    ";;;; header: file scope (~S)" (and file (refs (cd::site-cites file))))
              (note (equal (mapcar (lambda (x) (list (refs (cd::site-cites x)) (cd::site-members x)))
                                   sections)
                           '((("§3.2") ("function(cl-user::f)" "function(cl-user::g)"))
                             (("§3.3" "§3.4") ("function(cl-user::h)" "function(cl-user::k)"
                                               "function(cl-user::m)"))))
                    ";;; headings: two sections, the run-together pair one (~S)"
                    (mapcar (lambda (x) (list (refs (cd::site-cites x)) (cd::site-members x))) sections))
              (note (equal (mapcar (lambda (x) (list (cd::site-pointer x) (refs (cd::site-cites x))))
                                   definitions)
                           '(("function(cl-user::k)" ("§3.5"))))
                    ";;; running into a definition: that definition's (~S)"
                    (mapcar (lambda (x) (list (cd::site-pointer x) (refs (cd::site-cites x)))) definitions))
              (note (equal (mapcar (lambda (c) (list (getf c :spec-id) (getf c :placement))) file-level)
                           '(("§3.6" :detached) ("§3.7" :detached)))
                    "a stray ;; note and a heading over nothing: unattached (~S)"
                    (mapcar (lambda (c) (list (getf c :spec-id) (getf c :placement))) file-level))))))
      ;; ATTRIBUTION: each ground, in a file at src/xslt/ (directory spec XSLT 3.0)
      (flet ((attributions (text)
               (uiop:with-temporary-file (:pathname tmp :type "lisp" :stream s :direction :output
                                          :external-format :utf-8)
                 (write-string text s)
                 (finish-output s)
                 (multiple-value-bind (sites file-level) (cd:file-citations tmp "src/xslt/f.lisp")
                   (mapcar (lambda (c) (list (getf c :spec-id) (getf c :attribution)
                                             (sc:edge-spec-key c)))
                           (append file-level (loop for x in sites append (cd::site-cites x))))))))
        (let ((got (attributions ";;;; f.lisp — after XSLT 3.0 §1

(defun a () \"See §5.6.1.\" 1)

(defun b () \"See §99.9.\" 2)

;;; Casting, F&O 3.1 §19.1

(defun c () \"As §19.1 says.\" 3)

;;; Old rules, XSLT 2.0 §13

(defun d () \"See §26.\" 4)
")))
          (note (equal got '(("§1" "declared" :xslt-30)
                             ("§5.6.1" "file" :xslt-30)
                             ("§99.9" "path" :xslt-30)
                             ("§19.1" "declared" :fn-31)
                             ("§19.1" "section" :fn-31)
                             ("§13" "declared" :xslt-20)
                             ("§26" "file" :xslt-30)))
                "attribution: declared, file, a header the table contradicts (path), section, a ~
                 section's spec its table contradicts falling through to the file's (~S)" got))
        (let ((got (attributions "(defun a () \"See §5.6.1.\" 1)
")))
          (note (equal got '(("§5.6.1" "verified" :xslt-30)))
                "attribution: no scope declares, only the directory's spec holds it: verified (~S)" got)))
      (loop for (label text) in *grammar-refuses*
            do (note (not (grammar-ok (dom:parse-xml text))) "grammar refuses ~A" label))
      (loop for (id text) in *rule-fixtures*
            for d = (dom:parse-xml text)
            for got = (remove-duplicates (rule-failures d) :test #'string=)
            do (note (and (grammar-ok d) (equal got (list id)))
                     "fixture ~A fails exactly ~A~@[ (got ~{~A~^ ~})~]" id id
                     (unless (equal got (list id)) (or got '("nothing")))))
      ;; EXTRACTION RULES (2026-10-04, narrative citation-extraction-2026-10),
      ;; each on a fixture; DOCS are what a :doc-section edge names
      (flet ((edges-of (text &optional (rel "src/xslt/f.lisp"))
               (uiop:with-temporary-file (:pathname tmp :type "lisp" :stream s :direction :output
                                          :external-format :utf-8)
                 (write-string text s)
                 (finish-output s)
                 (mapcar (lambda (e) (list (sc:edge-kind e) (sc:edge-spec-id e) (sc:edge-document e)))
                         (sc::extract-from-file tmp rel)))))
        (note (equal (edges-of ";; the form `§17.3' and \"§3.1\" are examples
(defun a () \"See §5.6.1.\" 1)
") '((:spec-section "§5.6.1" nil)))
              "a §-reference its quotes hug is a MENTION; a docstring's is a citation (~S)"
              (edges-of ";; the form `§17.3' and \"§3.1\" are examples
(defun a () \"See §5.6.1.\" 1)
"))
        (note (equal (mapcar #'second (edges-of ";; W3C rdfms-difference-between-ID-and-
;; about-error1 is the case
")) '("W3C rdfms-difference-between-ID-and-about-error1"))
              "a test id wrapped at the line's end is completed from the next line")
        (note (equal (mapcar #'third (edges-of ";;;; see design_schema_aware_sax_
;;;; builder.md §4.
")) '("design_schema_aware_sax_builder.md"))
              "a document name wrapped at `_' is glued back, not read as its tail")
        (note (equal (mapcar #'third (edges-of ";; xspec-harness-spec.md §4.1 says
")) '("docs/xspec-harness-spec.md"))
              "a bare document name that is a docs/ file resolves to it")
        (note (equal (mapcar #'third (edges-of ";; per a-very-long-document-name-well-past-forty-chars.md §2
")) '("a-very-long-document-name-well-past-forty-chars.md"))
              "a document name longer than the scan window is read WHOLE, not cut at its edge")
        (note (equal (edges-of ";; see narrative notes-2026-05.md. §3.4 is XPath's.
") '((:spec-section "§3.4" nil)))
              "a sentence ending between a document name and § is not a declaration")
        (note (null (edges-of ";; §17.3 is an example" "src/spec-cohesion/f.lisp"))
              "a file under +skip-directories+ yields no edges, for every consumer"))
      (let* ((skipped (merge-pathnames "src/spec-cohesion/ontology.lisp" root))
             (d (dom:parse-xml (cd:citation-document skipped "src/spec-cohesion/ontology.lisp")))
             (attr (lambda (name)
                     (princ-to-string
                      (cl-xml-vocabularies/eval:evaluate-xpath
                       (format nil "string(/*/@~a)" name)
                       :environment (cl-xml-vocabularies/eval:make-environment :context-item d))))))
        (note (and (grammar-ok d) (equal (funcall attr "skipped") "meta-tooling")
                   (plusp (length (funcall attr "reason"))))
              "a skipped file's citation document SAYS skipped=meta-tooling with its reason, and is valid"))
      (dolist (entry +skipped-real-citations+)
        (destructuring-bind (rel text) entry
          (note (and (sc::skip-directory-p rel)
                     (search text (uiop:read-file-string (merge-pathnames rel root))))
                "declared loss ~A ~S: still in a skipped file (a stale entry must be removed)" rel text)))
      ;; the tree: parity, grammar, ratchet
      (let ((counts (make-hash-table :test 'equal))
            (files 0) (edges 0) (refused '()) (parity-bad '()))
        (dolist (pair (sc::walk-source-files))
          (destructuring-bind (abs . rel) pair
            (handler-case
                (multiple-value-bind (sites file-level) (cd:file-citations abs rel)
                  (let ((expected (length (sc::extract-from-file abs rel)))
                        (got (+ (length file-level)
                                (reduce #'+ sites :key (lambda (s) (length (cd::site-cites s))))))
                        (d (dom:parse-xml (cd:citation-document abs rel))))
                    (incf files) (incf edges got)
                    (unless (= expected got) (push (list rel expected got) parity-bad))
                    (unless (grammar-ok d) (push rel refused))
                    (dolist (id (rule-failures d)) (incf (gethash id counts 0)))))
              (error (e) (push (list rel (princ-to-string e)) parity-bad)))))
        (note (plusp files) "~D source files, ~D citations" files edges)
        (note (null parity-bad) "parity: every edge in exactly one cite~@[; ~S~]" parity-bad)
        (note (null refused) "grammar: every document valid~@[; REFUSED ~{~A~^ ~}~]" refused)
        (let ((ledger (read-ledger)))
          (loop for (id . allowed) in ledger
                for now = (gethash id counts 0)
                do (note (<= now allowed) "ratchet ~A: ~D (ledger ~D)" id now allowed)
                   ;; a fall passes, and is said every run until the ledger follows
                   (when (< now allowed)
                     (format t "~&  ratchet ~A FELL to ~D: lower its ledger entry~%" id now)))
          (let ((unlisted (loop for id being the hash-keys of counts
                                unless (assoc id ledger :test #'string=) collect id)))
            (note (null unlisted) "every failing assertion is in the ledger~@[; UNLISTED ~{~A~^ ~}~]"
                  unlisted)))))
    (format t "~&  citation documents: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))

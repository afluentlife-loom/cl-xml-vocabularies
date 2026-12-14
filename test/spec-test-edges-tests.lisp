;;;; test/spec-test-edges-tests.lisp — the spec section -> test case edge held
;;;; against the tracked documents and the corpora (internal record of 2026-12-05, decision of 2026-12-05;
;;;; label spec-test-edges; tools/spec-test-edges.lisp). Each source its own
;;;; cells, so removing one reddens its own and moves no other:
;;;;
;;;;   ERROR-CODE  data/spec-test-edges/error-codes.sexp reads; every section
;;;;               it names is there with the title it names; every code is
;;;;               where the documents put it now (a code moved is red); the
;;;;               table is the one the corpora and documents give today
;;;;               (FRESH); its edge count is the pinned one; a planted
;;;;               rename and a planted move are each caught.
;;;;   CATALOGUE   the field is spec-anchor; the planted catalogue
;;;;               test/spec-test-edges/catalogue.xml gives exactly its five
;;;;               edges, one a ghost; the public catalogue (internal record of 2026-12-06's, not
;;;;               built on 2026-12-06) skips by name until it exists, then
;;;;               every one of its edges must land in a section.
;;;;   TEST-SET    data/spec-test-edges/test-sets.sexp reads; every row's
;;;;               sections are there with their titles; every xslt30-test
;;;;               test set has a row and every row a test set (CLOSED); its
;;;;               edge count is the pinned one; a planted rename is caught.
;;;;   DECISION    the fourth source, kept apart (internal record of 2026-12-06): not among the
;;;;               test sources; every edge from the decisions register
;;;;               lands in a section its document has; skipped by name
;;;;               where the register is not (the public snapshot).
;;;;
;;;; A suite whose corpus this tree lacks skips its cells by name.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-TEST-EDGES")
    (load (merge-pathnames "tools/spec-test-edges.lisp" (asdf:system-source-directory :cl-xml-vocabularies)))))

(defpackage #:spec-test-edges-tests
  (:use #:cl)
  (:local-nicknames (#:ste #:spec-test-edges))
  (:export #:check #:*edge-counts*))

(in-package #:spec-test-edges-tests)

(defparameter *edge-counts*
  '((:error-code (:xslt30 . 9519) (:qt3 . 106852) (:qt4 . 221865) (:xslt40 . 13215))
    (:test-set (:xslt30 . 22057)))
  "Source -> suite -> the number of edges it gives over that suite's corpus,
   pinned on 2026-12-06 at the corpora's pinned revisions (internal record of 2026-12-05): a
   source emptied, or a corpus moved, moves its own count and no other.")

(defun count-cells (note skip source edges-of)
  "SOURCE's pinned count per suite (*EDGE-COUNTS*) against EDGES-OF's answer
   (a function of the suite); a suite without its corpus SKIPs by name."
  (loop for (suite . pinned) in (cdr (assoc source *edge-counts*))
        do (if (ste:corpus-present-p suite)
               (let ((n (length (funcall edges-of suite))))
                 (funcall note (eql n pinned) "~(~A~) COUNT ~(~A~): ~D edges (pinned ~A)" source suite n pinned))
               (funcall skip "~(~A~) COUNT ~(~A~): the corpus is not in this tree" source suite))))

(defun check-error-code (note skip)
  "Source :error-code's cells (the file header's ERROR-CODE)."
  (let ((rows (ignore-errors (ste:read-error-table))))
    (funcall note (and rows t) "error-code TABLE: ~A is there and reads (~D rows)" ste:*error-table* (length rows))
    (when rows
      (dolist (row rows)
        (case (first row)
          (:section (destructuring-bind (key id title) (rest row)
                      (let ((problem (ste:section-problem key id title)))
                        (funcall note (null problem) "error-code SECTION ~(~A~)#~A~@[ — ~A~]" key id problem))))
          (:code (let ((problem (ste:code-row-problem row)))
                   (funcall note (null problem) "error-code PLACE ~A~@[ — ~A~]" (getf row :code) problem)))))
      ;; FRESH: the table the corpora and the documents give today
      (if (every #'ste:corpus-present-p (mapcar #'car ste:*suites*))
          (let ((now (ste:error-table)))
            (funcall note (equal now rows) "error-code FRESH: the table is ERROR-TABLE's today (~D rows~@[; first difference: ~S~])"
                     (length now)
                     (let ((d (mismatch now rows :test #'equal))) (and d (or (nth d now) (nth d rows))))))
          (funcall skip "error-code FRESH: a corpus is not in this tree"))
      ;; PINS: a section renamed, a code moved — each caught by the judge above
      (let ((section (find :section rows :key #'first))
            (code (find :code rows :key #'first)))
        (funcall note (and section (ste:section-problem (second section) (third section) "A RENAMED SECTION"))
                 "error-code PIN: a section row whose title the document no longer carries is red")
        (funcall note (and code (ste:code-row-problem (list :code (getf code :code) :cases (getf code :cases)
                                                               :places (list (list :xslt-30 "moved-elsewhere" :defines)))))
                 "error-code PIN: a code row whose section the document no longer gives is red")))
    ;; outside WHEN: a table gone is a count of 0, red, not a count unasked
    (count-cells note skip :error-code (lambda (suite) (ste:error-code-edges suite rows)))))

(defparameter *planted-catalogue-edges*
  '(("planted" "planted-section" :xslt-30 "try-catch")
    ("planted" "planted-error-anchor" :xslt-30 "stripping-annotations")
    ("planted" "planted-two" :fn-31 "func-parse-json")
    ("planted" "planted-two" :xpath-31 "id-arrays")
    ("planted" "planted-ghost" :xslt-30 nil))
  "What source :catalogue must make of test/spec-test-edges/catalogue.xml:
   (SET CASE KEY SECTION) per edge, the last a ghost (an anchor no document
   has), in catalogue order.")

(defun check-catalogue (note skip)
  "Source :catalogue's cells (the file header's CATALOGUE)."
  (funcall note (string= ste:+catalogue-field+ "spec-anchor")
           "catalogue FIELD: a case carries its anchors in spec-anchor (~A)" ste:+catalogue-field+)
  (let ((planted (mapcar (lambda (e) (list (third e) (fourth e) (fifth e) (sixth e)))
                         (ste:catalogue-edges "test/spec-test-edges/catalogue.xml"))))
    (funcall note (equal planted *planted-catalogue-edges*)
             "catalogue PLANTED: test/spec-test-edges/catalogue.xml gives its ~D edges, one a ghost~@[ — got ~S~]"
             (length *planted-catalogue-edges*) (and (not (equal planted *planted-catalogue-edges*)) planted)))
  (let ((public (ste:catalogue-edges)))
    (if (not (probe-file (merge-pathnames ste:*public-catalogue* (asdf:system-source-directory :cl-xml-vocabularies))))
        (funcall skip "catalogue PUBLIC: ~A is not in this tree" ste:*public-catalogue*)
        ;; internal record of 2026-12-06: one cell that the catalogue gives edges, one per ghost
        ;; (8,000-odd edges, each its own passing cell, would swamp the label)
        (let ((ghosts (remove-if #'sixth public)))
          (funcall note (plusp (length public))
                   "catalogue PUBLIC: ~A gives ~:D edge~:P to ~:D section~:P"
                   ste:*public-catalogue* (length public)
                   (length (remove-duplicates (remove nil (mapcar (lambda (e) (cons (fifth e) (sixth e))) public))
                                              :test #'equal)))
          (dolist (e ghosts)
            (funcall note nil "catalogue PUBLIC ~A ~A: ~A names no section a document has"
                     (third e) (fourth e) (eighth e)))))))

(defun check-test-set (note skip)
  "Source :test-set's cells (the file header's TEST-SET)."
  (let ((rows (ignore-errors (ste:test-set-table))))
    (funcall note (and rows t) "test-set TABLE: ~A is there and reads (~D rows)" ste:*test-set-table* (length rows))
    (when rows
      (dolist (row rows)
        (let ((problems (loop for (key id title) in (getf row :sections)
                              for p = (ste:section-problem key id title)
                              when p collect p)))
          (funcall note (and (getf row :sections) (null problems))
                   "test-set ROW ~(~A~) ~A~:[ names no section~;~]~@[ — ~{~A~^; ~}~]"
                   (getf row :suite) (getf row :set) (getf row :sections) problems)))
      ;; CLOSED, per suite the table covers
      (dolist (suite (remove-duplicates (mapcar (lambda (r) (getf r :suite)) rows)))
        (if (ste:corpus-present-p suite)
            (let* ((sets (ste:catalogue-sets suite))
                   (named (loop for r in rows when (eq (getf r :suite) suite) collect (getf r :set)))
                   (missing (set-difference sets named :test #'string=))
                   (extra (set-difference named sets :test #'string=)))
              (funcall note (and (null missing) (null extra))
                       "test-set CLOSED ~(~A~): ~D test sets, ~D rows~@[ — no row: ~{~A~^ ~}~]~@[ — no such set: ~{~A~^ ~}~]"
                       suite (length sets) (length named) missing extra))
            (funcall skip "test-set CLOSED ~(~A~): the corpus is not in this tree" suite)))
      ;; PIN: a row whose section was renamed under it
      (let ((first (first (getf (first rows) :sections))))
        (funcall note (and first (ste:section-problem (first first) (second first) "A RENAMED SECTION"))
                 "test-set PIN: a row naming a title the document no longer carries is red")))
    ;; outside WHEN: a table gone is a count of 0, red, not a count unasked
    (count-cells note skip :test-set (lambda (suite) (ste:test-set-edges suite rows)))))

(defun check-decision (note skip)
  "The fourth source's cells, kept apart (internal record of 2026-12-06): the source is not in
   *SOURCES*, so no census or code-only count takes it; the register's
   edges each land in a section their document has. A tree without the
   register (the public snapshot) skips by name."
  (funcall note (not (member :decision ste:*sources*))
           "decision APART: the fourth source is not among the test sources ~(~S~)" ste:*sources*)
  (if (not (probe-file (merge-pathnames "docs/decisions/register.xml" (asdf:system-source-directory :cl-xml-vocabularies))))
      (funcall skip "decision EDGES: the decisions register is not in this tree")
      (let* ((edges (ste:decision-edges))
             (ghosts (remove-if (lambda (e) (ignore-errors (gethash (sixth e) (ste:section-titles (fifth e))))) edges)))
        (funcall note (and edges (null ghosts))
                 "decision EDGES: ~:D edge~:P from ~:D decision~:P to ~:D section~:P~@[ — no such section: ~{~{~A ~(~A~)#~A~}~^; ~}~]"
                 (length edges) (length (remove-duplicates (mapcar #'fourth edges) :test #'string=))
                 (length (remove-duplicates (mapcar (lambda (e) (cons (fifth e) (sixth e))) edges) :test #'equal))
                 (mapcar (lambda (e) (list (fourth e) (fifth e) (sixth e))) ghosts)))))

(defun check (&key verbose)
  "(values PASS FAIL SKIP) over the three sources' cells, each source's apart
   (the file header). Skips everything, naming why, when the engine is not
   loaded — the documents are read through it."
  (let ((pass 0) (fail 0) (skip 0))
    (flet ((note (ok control &rest args)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok control args)))
           (skip (control &rest args)
             (incf skip)
             (format t "~&  skip ~?~%" control args)))
      (if (not (funcall (find-symbol "ENGINE-AVAILABLE-P" "SPEC-QUERIES")))
          (skip "spec-test-edges: the engine is not loaded")
          (progn (check-error-code #'note #'skip)
                 (check-catalogue #'note #'skip)
                 (check-test-set #'note #'skip)
                 (check-decision #'note #'skip))))
    (format t "~&spec-test-edges: ~D pass, ~D fail, ~D skip~%" pass fail skip)
    (values pass fail skip)))

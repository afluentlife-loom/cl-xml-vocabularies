;;;; test/sbcl-architecture-tests.lisp — the SBCL architecture guide's pages
;;;; and its anchor table held to each other (internal record of 2026-12-06, decision of 2026-12-06; label
;;;; sbcl-architecture; tools/sbcl-anchors.lisp). The gate holds no SBCL source,
;;;; so no cell here reads one: the quotes are held against a source tree by
;;;; hand (SBCL-ANCHORS:CHECK-TREE), and here only the tool's verdicts are
;;;; pinned, on a planted tree it writes.
;;;;
;;;;   PAGES       docs/sbcl-architecture/ holds exactly *PAGES*.
;;;;   TABLE       data/sbcl-architecture-anchors.sexp reads; every row is well
;;;;               formed (ids unique, a part, lines, a short quote); each part
;;;;               has at least its pinned number of anchors (*PART-MINIMUMS*).
;;;;   REFERENCES  every page reference names a row, with its file and lines,
;;;;               from its part's page; every row is cited; the index links
;;;;               every part.
;;;;   ENGINE-MAP  part 6 maps exactly the census's internal names, each to a
;;;;               part or an outside class, and shows the rendered map.
;;;;   PLANTED     each disagreement the label exists for, planted, is named:
;;;;               a reference the table lacks, a row no page cites, a page
;;;;               citing other lines, an internal name unmapped; and the tree
;;;;               check's verdicts on a planted tree: ok, a quote altered
;;;;               (gone), its text moved (moved, with the new lines), a file
;;;;               renamed (no file).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SBCL-ANCHORS")
    (load (merge-pathnames "tools/sbcl-anchors.lisp" (asdf:system-source-directory :cl-xml-vocabularies)))))

(defpackage #:sbcl-architecture-tests
  (:use #:cl)
  (:local-nicknames (#:sa #:sbcl-anchors))
  (:export #:check #:*pages* #:*part-minimums*))

(in-package #:sbcl-architecture-tests)

(defparameter *pages*
  '("01-object-representation.md" "02-allocation.md" "03-garbage-collection.md"
    "04-compiler-allocation.md" "05-backends.md" "06-engine-use.md"
    "index.md")
  "The guide's pages, pinned: a part's page is added here in the commit that
   writes it (internal record of 2026-12-06 S2), and a page lost is red.")

(defparameter *part-minimums* '((0 . 5) (1 . 27) (2 . 40) (3 . 31) (4 . 25) (5 . 36))
  "Part -> the fewest anchors its rows may number, pinned at the count each
   part was written with: a part's anchors dropped from the table is red.")

(defun check-guide (note skip table pages)
  "The cells PAGES, TABLE, REFERENCES and ENGINE-MAP (the file header) on the
   tracked guide."
  (let ((names (mapcar #'first pages)))
    (funcall note (null (set-exclusive-or names *pages* :test #'string=))
             "PAGES: docs/sbcl-architecture/ holds ~{~A~^ ~}~@[ — pinned ~{~A~^ ~}~]"
             names (and (set-exclusive-or names *pages* :test #'string=) *pages*)))
  (let ((rows (sa:anchors table)))
    (funcall note (and rows t) "TABLE: ~A reads, ~D anchors" sa:*table* (length rows))
    (let ((problems (sa:row-problems rows)))
      (funcall note (null problems) "TABLE ROWS: every row well formed~@[ — ~{~A~^; ~}~]" problems))
    (loop for (part . minimum) in *part-minimums*
          for n = (count part rows :key (lambda (r) (getf r :part)))
          do (funcall note (>= n minimum) "TABLE PART ~D: ~D anchors (at least ~D)" part n minimum))
    (let ((problems (sa:reference-problems rows pages)))
      (funcall note (null problems)
               "REFERENCES: every page reference is its row's, every row cited~@[ — ~{~A~^; ~}~]"
               problems)))
  (let ((index (find 0 pages :key #'second)))
    (funcall note (and index
                       (every (lambda (p) (or (member (second p) '(0 nil))
                                              (search (first p) (third index))))
                              pages))
             "REFERENCES INDEX: index.md links every part's page"))
  (if (member 6 pages :key #'second)
      (let ((problems (sa:engine-map-problems (sa:engine-names table) (sa:census-internal-names) pages)))
        (funcall note (null problems)
                 "ENGINE-MAP: part 6 maps the census's ~D internal names~@[ — ~{~A~^; ~}~]"
                 (length (sa:census-internal-names)) problems))
      (funcall skip "ENGINE-MAP: part 6 is not written yet (it is not in *PAGES*)")))

(defparameter *planted-quote* "The quick brown fox jumps over the lazy dog."
  "The quote of the planted anchor, the text of line 3 of the planted file.")

(defun planted-anchor (&rest changes)
  "The planted anchor, its fields replaced by CHANGES (a plist)."
  (append changes
          (list :id "planted-one" :part 1 :file "src/a.lisp" :lines '(2 3) :quote *planted-quote*)))

(defun check-planted-agreement (note)
  "PLANTED (the file header): each page/table disagreement, planted on a
   one-anchor table and a two-page guide, is named; the clean plant is not."
  (let ((rows (list (planted-anchor))))
    (flet ((guide (text) (list (list "index.md" 0 "[part 1](01-x.md)") (list "01-x.md" 1 text)))
           (names (problems id) (some (lambda (p) (search id p)) problems)))
      (funcall note (null (sa:reference-problems rows (guide "see [planted-one: src/a.lisp:2-3]")))
               "PLANTED CLEAN: a page citing its row as the table has it agrees")
      (funcall note (names (sa:reference-problems rows (guide "[planted-one: src/a.lisp:2-3] [planted-two: src/a.lisp:2-3]"))
                           "planted-two")
               "PLANTED LACKS: a reference to an id the table lacks is named")
      (funcall note (names (sa:reference-problems rows (guide "no reference")) "planted-one is cited by no page")
               "PLANTED UNCITED: a row no page cites is named")
      (funcall note (names (sa:reference-problems rows (guide "[planted-one: src/a.lisp:2-4]")) "planted-one")
               "PLANTED LINES: a page citing other lines than its row is named")
      (funcall note (names (sa:engine-map-problems '() '(("PLANTED-PACKAGE:PLANTED-NAME" :external)) (guide ""))
                           "PLANTED-PACKAGE:PLANTED-NAME")
               "PLANTED UNMAPPED: an internal census name part 6 does not map is named"))))

(defun check-planted-tree (note)
  "PLANTED (the file header): CHECK-TREE's verdicts on a planted tree — a
   file src/a.lisp of three lines, the third *PLANTED-QUOTE* — written to a
   fresh temporary directory and removed after."
  (let* ((root (merge-pathnames (format nil "plan-0810-planted-~D-~D/" (get-universal-time) (random 1000000))
                                (uiop:temporary-directory)))
         (file (merge-pathnames "src/a.lisp" root)))
    (unwind-protect
         (progn
           (ensure-directories-exist file)
           (with-open-file (out file :direction :output :external-format :utf-8)
             (format out ";;; a planted file~%(defun alpha ()~%  \"~A\")~%" *planted-quote*))
           (flet ((verdict (&rest changes)
                    (multiple-value-list (sa:check-anchor (apply #'planted-anchor changes) root))))
             (funcall note (equal (verdict) '(:ok nil)) "PLANTED TREE OK: the anchor as written passes")
             (funcall note (eq (first (verdict :quote "The quick brown cat jumps over the lazy dog.")) :gone)
                      "PLANTED TREE ALTERED: a quote altered is gone")
             (funcall note (equal (verdict :lines '(1 1)) '(:moved (3 3)))
                      "PLANTED TREE MOVED: a quote whose lines moved is reported at its new lines, 3-3")
             (funcall note (eq (first (verdict :file "src/b.lisp")) :no-file)
                      "PLANTED TREE RENAMED: an anchor whose file is gone is no-file")
             (let ((out (make-string-output-stream)))
               (multiple-value-bind (ok verdicts)
                   (sa:check-tree root :anchors (list (planted-anchor) (planted-anchor :id "planted-two" :lines '(1 1)))
                                       :stream out)
                 (funcall note (and (not ok) (equal (mapcar #'second verdicts) '(:ok :moved))
                                    (search "planted-two MOVED" (get-output-stream-string out)))
                          "PLANTED TREE REPORT: CHECK-TREE fails and names exactly the anchor that moved")))))
      (when (probe-file file) (delete-file file))
      (uiop:delete-empty-directory (merge-pathnames "src/" root))
      (uiop:delete-empty-directory root))))

(defun check (&key verbose)
  "(values PASS FAIL SKIP) over the cells of the file header. Needs nothing of
   the engine and no SBCL source."
  (let ((pass 0) (fail 0) (skip 0))
    (flet ((note (ok control &rest args)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok control args)))
           (skip (control &rest args)
             (incf skip)
             (format t "~&  skip ~?~%" control args)))
      (let ((table (ignore-errors (sa:read-table))))
        (if (null table)
            (note nil "TABLE: ~A does not read" sa:*table*)
            (check-guide #'note #'skip table (sa:pages))))
      (check-planted-agreement #'note)
      (check-planted-tree #'note))
    (format t "~&sbcl-architecture: ~D pass, ~D fail, ~D skip~%" pass fail skip)
    (values pass fail skip)))

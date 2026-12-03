;;;; test/spec-links-tests.lisp — the layered spec link held in agreement
;;;; (internal record plan-0708, decision 1207; label spec-links). data/spec-links.sexp holds,
;;;; per verified quote, a DURABLE KEY (copy digest, XPath, quote hash) and a
;;;; PUBLIC LINK (canonical URL, #id, text directive) — tools/spec-links.lisp.
;;;;
;;;;   TABLE     the table is there and reads.
;;;;   ROWS      every keyed row: the copy's digest is the key's; the XPath,
;;;;             evaluated on the tracked copy, selects one node whose text
;;;;             holds the quote; the hash is the quote's; the link is the
;;;;             canonical URL and an id the copy carries, and its directive
;;;;             denotes the quote — so the link and the key cannot disagree.
;;;;             A row whose copy this tree lacks skips by copy name
;;;;             (SPEC-COPIES, internal record plan-0683); a row with :CLASS (no key could be
;;;;             made) is reported, never passed.
;;;;   FRESH     the table is the population's: every quote has its row,
;;;;             every row a quote still cited, with the same sites, and a
;;;;             classed row the citation's own verdict (the population is
;;;;             src/'s and, since internal record plan-0714, the living text of tools/,
;;;;             test/ and docs/).
;;;;   RENDER    each docs/techniques/ page's XML form (data/doc-copies/,
;;;;             the copy its doc-PAGE rows are keyed against) is the page's
;;;;             rendering (tools/doc-copies.lisp; internal record plan-0714).
;;;;   PINS      a planted drift (a quoted sentence edited in a scratch copy)
;;;;             fails its row naming the citing files; a withheld copy skips
;;;;             its row by name.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-LINKS")
    (load (merge-pathnames "tools/spec-links.lisp" (asdf:system-source-directory :cl-xml-vocabularies)))))

(defpackage #:spec-links-tests
  (:use #:cl)
  (:local-nicknames (#:sl #:spec-links))
  (:export #:check #:row-verdict))

(in-package #:spec-links-tests)

(defun row-verdict (row)
  "ROW judged, as (values VERDICT MESSAGE): :PASS; :FAIL, MESSAGE naming
   what disagrees and the files citing the quote; :SKIP, MESSAGE naming the
   absent copy and REASON, a third value, SPEC-COPIES' own words for it (a
   held revision's names its specs/drafts/ path); :CLASSED, a row no key
   could be made for."
  (let ((name (format nil "~A~@[#~A~] ~S" (getf row :key) (getf row :fragment)
                      (let ((q (or (getf row :quote) (getf row :title))))
                        (if (> (length q) 60) (concatenate 'string (subseq q 0 57) "...") q)))))
    (if (getf row :class)
        (values :classed (format nil "~A: ~(~A~)" name (getf row :class)))
        (spec-copies:call-skipping-absent
         (lambda ()
           (let ((problems (sl:row-problems row)))
             (if problems
                 (values :fail (format nil "~A: ~{~A~^; ~} — cited by ~{~A~^, ~}"
                                       name problems (getf row :sites)))
                 (values :pass name))))
         (lambda (copy)
           (let ((reason (spec-copies:absent-reason copy)))
             (values :skip (format nil "~A: ~A" name reason) reason)))))))

(defun copy-present-p (key)
  "Is KEY's copy in this tree (SPEC-COPIES' answer, through the reader)?"
  (spec-copies:call-skipping-absent (lambda () (sl:copy-path key) t) (lambda (copy) (declare (ignore copy)) nil)))

(defun fresh-problems (rows population)
  "How ROWS and POPULATION (SPEC-LINKS:POPULATION) differ, over the copies
   this tree holds: a quote with no row, a row whose quote is no longer
   cited, a row whose sites are not the citing files, a row whose class is
   not the citation's verdict (a classed row for a quote that now resolves,
   a keyed row for one that no longer does; internal record plan-0714) — each a string
   naming the quote and its files."
  (let ((cited (make-hash-table :test 'equal)) (problems '()))
    (flet ((ident (key fragment text) (list key fragment (sl:squeeze text))))
      (dolist (p population)
        (destructuring-bind (key fragment title sites &optional class) p
          (when (copy-present-p key)
            (setf (gethash (ident key fragment title) cited) (cons sites class)))))
      (dolist (r rows)
        (when (copy-present-p (getf r :key))
          (let* ((id (ident (getf r :key) (getf r :fragment) (or (getf r :quote) (getf r :title))))
                 (entry (gethash id cited :none)))
            (cond ((eq entry :none)
                   (push (format nil "~A~@[#~A~] ~S is cited nowhere now (the table names ~{~A~^, ~})"
                                 (getf r :key) (getf r :fragment) (or (getf r :quote) (getf r :title))
                                 (getf r :sites))
                         problems))
                  ((not (equal (car entry) (getf r :sites)))
                   (push (format nil "~A~@[#~A~]: cited by ~{~A~^, ~}, the table says ~{~A~^, ~}"
                                 (getf r :key) (getf r :fragment) (car entry) (getf r :sites))
                         problems))
                  ((if (cdr entry)
                       (not (eq (cdr entry) (getf r :class)))
                       (not (member (getf r :class) '(nil :no-fragment :not-in-raw))))
                   (push (format nil "~A~@[#~A~] ~S: the citation is ~(~A~), the table's row ~(~A~)"
                                 (getf r :key) (getf r :fragment) (or (getf r :quote) (getf r :title))
                                 (or (cdr entry) "verified") (or (getf r :class) "keyed"))
                         problems)))
            (remhash id cited))))
      (maphash (lambda (id entry)
                 (push (format nil "~A~@[#~A~] (squeezed ~S) has no row — cited by ~{~A~^, ~}"
                               (first id) (second id) (third id) (car entry))
                       problems))
               cited))
    (nreverse problems)))

(defun drift-row (rows)
  "A keyed row to plant drift under, with its copy's text: the first, over
   the present copies smallest first, whose quote is in its copy's file
   verbatim (so one replacement edits it). (values ROW TEXT) or NIL."
  (let ((keyed (remove-if-not (lambda (r) (and (getf r :xpath) (copy-present-p (getf r :key)))) rows)))
    (dolist (key (sort (remove-duplicates (mapcar (lambda (r) (getf r :key)) keyed) :test #'string=)
                       #'< :key (lambda (k) (with-open-file (s (sl:copy-path k)) (file-length s)))))
      (let ((text (uiop:read-file-string (sl:copy-path key) :external-format :utf-8)))
        (dolist (r keyed)
          (when (and (string= (getf r :key) key) (search (getf r :quote) text))
            (return-from drift-row (values r text))))))))

(defun check (&key verbose)
  "(values PASS FAIL SKIP): TABLE, ROWS (a pass a keyed row), FRESH and the
   two PINS; a skip a row whose copy this tree lacks, its copy named once on
   the summary."
  (sl:ensure-tools)
  (let ((pass 0) (fail 0) (skip 0) (classed 0) (last-key nil)
        (absent (make-hash-table :test 'equal)))
    (labels ((note (ok control &rest args)
               (if ok (incf pass) (incf fail))
               (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok control args))))
      (let ((rows (ignore-errors (sl:read-table))))
        (note rows "TABLE: data/spec-links.sexp is there and reads (~D rows)" (length rows))
        (when rows
          ;; ROWS
          (dolist (row rows)
            ;; one copy's tree held at a time (rows are in key order)
            (unless (equal (getf row :key) (shiftf last-key (getf row :key))) (sl::forget))
            (multiple-value-bind (verdict message reason) (row-verdict row)
              (ecase verdict
                (:pass (note t "~A" message))
                (:fail (note nil "ROW ~A" message))
                (:skip (incf skip) (incf (gethash reason absent 0)))
                (:classed (incf classed) (format t "~&  ·    CLASSED ~A~%" message)))))
          ;; FRESH
          (let* ((population (sl:population))
                 (problems (fresh-problems rows population)))
            (note (null problems) "FRESH: the table is the population's (~D verified quotes)~@[ — ~{~A~^; ~}~]"
                  (length population) (and problems (subseq problems 0 (min 20 (length problems))))))
          ;; RENDER (internal record plan-0714): each docs/techniques/ page's XML form, the
          ;; copy its doc-PAGE rows are keyed against, is the page's rendering
          (let ((stale (funcall (find-symbol "STALE-COPIES" "DOC-COPIES"))))
            (note (null stale) "RENDER: data/doc-copies/ holds each docs/techniques/ page's rendering (~D pages)~@[ — ~{~{~A: ~A~}~^; ~}~]"
                  (length (funcall (find-symbol "PAGES" "DOC-COPIES"))) stale))
          ;; PINS
          (multiple-value-bind (row text) (drift-row rows)
            (if (null row)
                (progn (incf skip) (format t "~&  skip PIN drift: no present copy holds a quote verbatim~%"))
                (let* ((quote (getf row :quote))
                       (drifted (let ((ws (sl::words quote)))
                                  (sl::join (append (butlast ws) (list "DRIFTED"))))))
                  (uiop:with-temporary-file (:pathname scratch :type "xml" :stream s :direction :output
                                             :external-format :utf-8)
                    ;; every occurrence edited: the one the XPath selects is among them
                    (loop with from = 0
                          for at = (search quote text :start2 from)
                          do (write-string text s :start from :end (or at (length text)))
                          while at
                          do (write-string drifted s) (setf from (+ at (length quote))))
                    (finish-output s)
                    (multiple-value-bind (verdict message)
                        (let ((sl:*copy-overrides* (list (cons (getf row :key) scratch))))
                          (row-verdict row))
                      (note (and (eq verdict :fail)
                                 (search "selects text without the quote" message)
                                 (every (lambda (site) (search site message)) (getf row :sites)))
                            "PIN drift: ~A's quote edited in a scratch copy fails its row naming its sites (~S: ~A)"
                            (getf row :key) verdict message))))))
          ;; a specification's row: a docs/techniques/ page's copy is ours,
          ;; always present, never a withheld spec copy (internal record plan-0714)
          (let ((row (find-if (lambda (r) (and (getf r :xpath) (copy-present-p (getf r :key))
                                               (not (funcall (find-symbol "DOC-KEY-P" "DOC-COPIES")
                                                             (getf r :key)))))
                              rows)))
            (when row
              (let ((file (file-namestring (sl:copy-path (getf row :key)))))
                (multiple-value-bind (verdict message)
                    (let ((spec-copies:*withheld* (list file))) (row-verdict row))
                  (note (and (eq verdict :skip) (search file message))
                        "PIN withheld: ~A withheld skips its row by name (~S: ~A)" file verdict message))))))))
    (format t "~&  spec-links: ~D keyed row(s) agree, ~D failed, ~D classed~%" pass fail classed)
    (maphash (lambda (reason n) (format t "~&  skip ~D row(s): ~A~%" n reason)) absent)
    (values pass fail skip)))

;;;; test/spec-links-tests.lisp — the layered spec link held in agreement
;;;; (internal record of 2026-12-02, decision of 2026-12-02; label spec-links). data/spec-links.sexp holds,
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
;;;;             (SPEC-COPIES, internal record of 2026-12-01); a row with :CLASS (no key could be
;;;;             made) is reported, never passed.
;;;;   FRESH     the table is the population's: every quote has its row,
;;;;             every row a quote still cited, with the same sites, and a
;;;;             classed row the citation's own verdict (the population is
;;;;             src/'s and, since internal record of 2026-12-02, the living text of tools/,
;;;;             test/ and docs/).
;;;;   GENERATED every keyed row's XPath, id and link are those a fresh
;;;;             SPEC-LINKS:GENERATE makes over the tracked copies, the
;;;;             population FRESH read (internal record of 2026-12-09; internal record of 2026-12-09's F4: ROWS and
;;;;             FRESH stayed green on a row a locator change made stale).
;;;;   RENDER    each docs/techniques/ page's XML form (data/doc-copies/,
;;;;             the copy its doc-PAGE rows are keyed against) is the page's
;;;;             rendering (tools/doc-copies.lisp; internal record of 2026-12-02).
;;;;   RESTRICTED a source whose tracked terms forbid publishing its text
;;;;             (decision of 2026-12-10, internal record of 2026-12-10) has no row in the published
;;;;             table — its rows are docs/restricted-quotations/spec-links.sexp's,
;;;;             held by ROWS, FRESH and GENERATED like the rest — and each
;;;;             quotation kept there is keyed to the published code site
;;;;             that cites it, and back (SPEC-LINKS:RESTRICTED-SITE-PROBLEMS);
;;;;             pinned by a row sited in published code and a quotation
;;;;             keyed to a file that does not cite it, each refused.
;;;;   PINS      a planted drift (a quoted sentence edited in a scratch copy)
;;;;             fails its row naming the citing files; a withheld copy skips
;;;;             its row by name; a keyed row's link edited fails its
;;;;             GENERATED cell (internal record of 2026-12-09).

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
   a keyed row for one that no longer does; internal record of 2026-12-02) — each a string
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

(defun row-ident (row)
  "ROW's quote: its key, fragment and squeezed quote (or title) — how a
   committed row finds the row a fresh GENERATE makes for it."
  (list (getf row :key) (getf row :fragment) (sl:squeeze (or (getf row :quote) (getf row :title)))))

(defun generated-problems (row fresh)
  "How keyed ROW's :XPATH, :ID and :LINK differ from FRESH's, the row a
   fresh SPEC-LINKS:GENERATE makes for the same quote over the tracked
   copies (internal record of 2026-12-09; internal record of 2026-12-09's F4: a locator change left a row stale and
   every other cell green) — each a string; FRESH NIL is one too."
  (if (null fresh)
      (list "a fresh GENERATE makes no keyed row for it")
      (loop for k in '(:xpath :id :link)
            unless (equal (getf row k) (getf fresh k))
              collect (format nil "its ~(~A~) is ~S, a fresh GENERATE's ~S" k (getf row k) (getf fresh k)))))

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

(defun check (&key verbose (path (sl:table-path)) (restricted-path (sl:restricted-table-path)))
  "(values PASS FAIL SKIP): TABLE (PATH, data/spec-links.sexp unless a
   scratch table is named, with RESTRICTED-PATH's rows, a restricted
   source's: internal record of 2026-12-10), ROWS (a pass a keyed row), FRESH, GENERATED (a
   pass a keyed row), RESTRICTED and the PINS; a skip a row whose copy this
   tree lacks, its copy named once on the summary."
  (sl:ensure-tools)
  (let ((pass 0) (fail 0) (skip 0) (classed 0) (last-key nil)
        (absent (make-hash-table :test 'equal)))
    (labels ((note (ok control &rest args)
               (if ok (incf pass) (incf fail))
               (when (or verbose (not ok)) (format t "~&  ~:[FAIL~;ok  ~] ~?~%" ok control args))))
      (let ((rows (ignore-errors (sl:read-all-tables :path path :restricted-path restricted-path))))
        (note rows "TABLE: ~A~@[ and ~A~] are there and read (~D rows)" (file-namestring path)
              (and restricted-path (enough-namestring restricted-path (asdf:system-source-directory :cl-xml-vocabularies)))
              (length rows))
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
                  (length population) (and problems (subseq problems 0 (min 20 (length problems)))))
            ;; GENERATED (internal record of 2026-12-09; internal record of 2026-12-09's F4): each keyed row's XPath,
            ;; id and link are those a fresh GENERATE makes now, over the
            ;; tracked copies and the population FRESH read — so a locator or
            ;; directive change cannot land with the table stale
            (let ((fresh (make-hash-table :test 'equal)))
              (dolist (r (sl:generate :population (remove-if-not (lambda (p) (copy-present-p (first p)))
                                                                 population)))
                (setf (gethash (row-ident r) fresh) r))
              (dolist (row rows)
                (when (and (getf row :xpath) (copy-present-p (getf row :key)))
                  (let ((problems (generated-problems row (gethash (row-ident row) fresh))))
                    (note (null problems) "GENERATED ~A~@[#~A~] ~S: ~:[its XPath, id and link are a fresh GENERATE's~;~:*~{~A~^; ~} — cited by ~{~A~^, ~}~]"
                          (getf row :key) (getf row :fragment) (getf row :quote) problems (getf row :sites)))))
              ;; PIN stale: a keyed row's link edited fails its GENERATED cell
              (let ((row (find-if (lambda (r) (and (getf r :xpath) (copy-present-p (getf r :key)))) rows)))
                (when row
                  (let ((problems (generated-problems (list* :link (concatenate 'string (getf row :link) "STALE") row)
                                                      (gethash (row-ident row) fresh))))
                    (note (and problems (every (lambda (p) (search "its link is" p)) problems))
                          "PIN stale: ~A's link edited fails its GENERATED cell (~{~A~^; ~})"
                          (getf row :key) problems))))))
          ;; RESTRICTED (decision of 2026-12-10, internal record of 2026-12-10): no published table holds a
          ;; restricted source's row; each quotation kept in
          ;; docs/restricted-quotations/ is keyed to the published code site
          ;; that cites, describes and cautions in its place, and back
          (when restricted-path
            (let* ((public (ignore-errors (sl:read-table path)))
                   (leaked (remove-if-not (lambda (r) (sl:restricted-key-p (getf r :key))) public))
                   (restricted (ignore-errors (sl:read-table restricted-path)))
                   (entries (sl:restricted-entries)))
              (note (and (null leaked) restricted)
                    "RESTRICTED public: ~A holds no row of a restricted source; the private table holds ~D~@[ — leaked: ~{~A~^, ~}~]"
                    (file-namestring path) (length restricted)
                    (mapcar (lambda (r) (format nil "~A#~A" (getf r :key) (getf r :fragment))) leaked))
              (let ((problems (sl:restricted-site-problems restricted :entries entries)))
                (note (null problems)
                      "RESTRICTED sites: ~D kept quotation(s), each keyed to a published code site citing its fragment, and each such citation to a kept quotation~@[ — ~{~A~^; ~}~]"
                      (length entries) problems))
              ;; PIN restricted-site: the same row sited in a published file is refused
              (let ((row (first restricted)))
                (when row
                  (let ((problems (sl:restricted-site-problems
                                   (list (list* :sites '("src/text/octets.lisp") row)) :entries entries)))
                    (note (some (lambda (p) (search "which the snapshot publishes" p)) problems)
                          "PIN restricted-site: ~A#~A's quotation sited in src/text/octets.lisp is refused (~{~A~^; ~})"
                          (getf row :key) (getf row :fragment) problems))))
              ;; PIN restricted-anchor: a kept quotation whose code site does not cite it is refused
              (let ((e (first entries)))
                (when e
                  (let ((problems (sl:restricted-site-problems
                                   '() :entries (list (list* :site "README.md" e)))))
                    (note (some (lambda (p) (search "does not cite" p)) problems)
                          "PIN restricted-anchor: a kept quotation keyed to README.md, which does not cite ~A#~A, is refused"
                          (getf e :key) (getf e :fragment)))))))
          ;; RENDER (internal record of 2026-12-02): each docs/techniques/ page's XML form, the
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
          ;; always present, never a withheld spec copy (internal record of 2026-12-02)
          (let ((row (find-if (lambda (r) (and (getf r :xpath) (copy-present-p (getf r :key))
                                               (not (funcall (find-symbol "DOC-KEY-P" "DOC-COPIES")
                                                             (getf r :key)))))
                              rows)))
            (when row
              (let ((file (file-namestring (sl:copy-path (getf row :key)))))
                (multiple-value-bind (verdict message)
                    (let ((spec-copies:*withheld* (list file))) (row-verdict row))
                  (note (and (eq verdict :skip) (search file message))
                        "PIN withheld: ~A withheld skips its row by name (~S: ~A)" file verdict message)))))
          ;; PIN child-anchor (internal record of 2026-12-08, decision of 2026-12-08; internal record of 2026-12-08's F9): a
          ;; heading whose id sits on a child <a> is linked by THAT id, not by
          ;; the nearest one before it. Each quote re-keyed from its copy now.
          (loop for (key fragment title) in '(("sparql-results-json" "json-result-object" "JSON Results Object")
                                              ("sparql-results-json" "select-bindings" "\"bindings\"")
                                              ("sparql-entailment" "RDFEntRegime" "RDF Entailment Regime"))
                do (if (not (copy-present-p key))
                       (progn (incf skip) (format t "~&  skip PIN child-anchor: ~A's copy is absent~%" key))
                       (let ((row (progn (sl::forget) (sl::make-row key fragment title '("pin")))))
                         (note (and (equal (getf row :id) fragment)
                                    (search (format nil "#~A:~~:" fragment) (or (getf row :link) "")))
                               "PIN child-anchor: ~A#~A's heading is linked by its own id (~S)"
                               key fragment (getf row :id))))))))
    (format t "~&  spec-links: ~D keyed row(s) agree, ~D failed, ~D classed~%" pass fail classed)
    (maphash (lambda (reason n) (format t "~&  skip ~D row(s): ~A~%" n reason)) absent)
    (values pass fail skip)))

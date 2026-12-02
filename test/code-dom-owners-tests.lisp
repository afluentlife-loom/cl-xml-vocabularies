;;;; code-dom-owners-tests.lisp — the code DOM's owners against the two
;;;; instruments that already answered "which definition holds this":
;;;; tools/rev-uri.lisp's form scanner (top-level forms, by text span) and
;;;; the citation documents (tools/citation-document.lisp: each citation's
;;;; site, section or file scope). Narrative code-dom-heads-2026-10.
;;;;
;;;; CELLS
;;;;   O1 rev-uri    every top-level form: the same [start, end) and head
;;;;   O2 citations  every citation: a SITE's cite has an ancestor element
;;;;                 starting on the site's line with the site's head; a
;;;;                 section, file-scope or file-level cite has no top-level
;;;;                 owner
;;;; Each has a known-bad that turns it red (RUN).

(defpackage #:code-dom-owners-tests
  (:use #:cl)
  (:local-nicknames (#:cd #:cl-xml-vocabularies/code-dom)
                    (#:nav #:cl-xml-vocabularies/dom)
                    (#:sp #:cl-xml-vocabularies/source-parse)
                    (#:ev #:cl-xml-vocabularies/eval)))

(in-package #:code-dom-owners-tests)

(defvar *root* (asdf:system-source-directory :cl-xml-vocabularies))

(defun src-files ()
  (sort (directory (merge-pathnames "src/**/*.lisp" *root*)) #'string< :key #'namestring))

(defun line-starts (text)
  (coerce (cons 0 (loop for i below (length text) when (char= (char text i) #\Newline) collect (1+ i)))
          'vector))

(defun line-of (starts pos)
  (let ((lo 0) (hi (1- (length starts))))
    (loop while (< lo hi)
          do (let ((mid (ceiling (+ lo hi) 2)))
               (if (<= (aref starts mid) pos) (setf lo mid) (setf hi (1- mid)))))
    (1+ lo)))

(defun xp (x node)
  (let ((r (ev:evaluate-xpath x :environment (ev:make-environment :context-item node))))
    (if (listp r) r (list r))))

(defun head-text (el)
  (let ((h (cd::node-head el)))
    (and h (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) (nav:string-value h))))))

(defun local (s) (subseq s (1+ (or (position #\: s :from-end t) -1))))

(defun holder (doc offset)
  "The innermost element of DOC whose XDM span holds OFFSET."
  (let ((best nil))
    (labels ((walk (n)
               (dolist (c (cd:node-children n))
                 (when (and (cd::node-span-start c) (<= (cd::node-span-start c) offset)
                            (< offset (cd::node-span-end c)))
                   (setf best c) (walk c)))))
      (walk doc))
    best))

(defstruct cell (pass 0) (fail 0) (examples '()))

(defun note (cells key ok &optional example)
  (let ((c (or (gethash key cells) (setf (gethash key cells) (make-cell)))))
    (if ok (incf (cell-pass c))
        (progn (incf (cell-fail c))
               (when (and example (< (length (cell-examples c)) 4)) (push example (cell-examples c)))))))

(defparameter +cite-row+
  "for $c in //*:cite return string-join((local-name($c/..), string($c/../@line),
     string($c/../@head), string($c/@carrier), string($c/@line), string($c/@column),
     string($c/@ref)), codepoints-to-string(57344))")

(defun check-file (abs cells &key drop-rev-uri)
  (let* ((rel (enough-namestring abs *root*))
         (text (sp:source-text (sp:parse-file abs))) (starts (line-starts text))
         (doc (handler-bind ((warning #'muffle-warning)) (cd:file-document abs)))
         (file (nav:document-element doc))
         (tops (cd:node-children file)))
    ;; O1
    (let ((recs (rev-uri::scan-forms text)))
      (when drop-rev-uri (setf recs (rest recs)))
      (if (/= (length recs) (length tops))
          (note cells :o1-rev-uri nil (list rel :forms (length recs) :dom (length tops)))
          (loop for r in recs for el in tops
                do (let* ((o (car (cd::node-origin el))) (h (head-text el)))
                     (note cells :o1-rev-uri
                           (and o (eql (sp:node-start o) (getf r :start)) (eql (sp:node-end o) (getf r :end))
                                (or (null (getf r :head)) (null h)
                                    (string= (getf r :head) h) (string= (getf r :head) (local h))))
                           (list rel (getf r :start) (getf r :head) :dom (and o (sp:node-start o)) h))))))
    ;; O2
    (let ((cdoc (nav:parse-xml (citation-document:citation-document abs rel))))
      (dolist (row (xp +cite-row+ cdoc))
        (destructuring-bind (scope site-line head carrier line col ref)
            (uiop:split-string row :separator (string (code-char #xE000)))
          (declare (ignore carrier))
          (let* ((offset (+ (aref starts (1- (parse-integer line))) (parse-integer col)))
                 (at (holder doc offset))
                 (ancestors (loop for x = at then (cd:node-parent x) while (and x (not (eq x file))) collect x)))
            (note cells :o2-citations
                  (if (string= scope "site")
                      (some (lambda (a) (let ((o (car (cd::node-origin a))))
                                          (and o (= (line-of starts (sp:node-start o)) (parse-integer site-line))
                                               (let ((h (head-text a))) (and h (or (string= h head) (string= (local h) head)))))))
                            ancestors)
                      (null ancestors))
                  (list rel :line line ref :scope scope :site (list head site-line)
                        :dom (and ancestors (let ((top (car (last ancestors))))
                                              (list (cd:node-tag top) (head-text top)
                                                    (line-of starts (sp:node-start (car (cd::node-origin top)))))))))))))))

(defun run-oracle (&key (files (src-files)) mutant drop-rev-uri)
  (let ((cells (make-hash-table)) (cd::*projection-mutant* mutant))
    (dolist (f files)
      (handler-case (check-file f cells :drop-rev-uri drop-rev-uri)
        (error (e) (note cells :check-errors nil (list (enough-namestring f *root*) (princ-to-string e))))))
    cells))

(defun red-cells (cells)
  (sort (loop for k being the hash-keys of cells using (hash-value c) when (plusp (cell-fail c)) collect k)
        #'string<))

(defparameter +floors+ '((:o1-rev-uri . 8000) (:o2-citations . 4000))
  "Every cell LISTED, with the passes a whole-tree run must reach.")

(defun run ()
  (let ((pass 0) (failures '()))
    (flet ((check (name ok detail) (if ok (incf pass) (push (list name detail) failures))))
      (let ((cells (run-oracle)))
        (dolist (f +floors+)
          (let ((c (gethash (car f) cells)))
            (check (format nil "~(~a~) over src/" (car f))
                   (and c (>= (cell-pass c) (cdr f)) (zerop (cell-fail c)))
                   (if c (list :pass (cell-pass c) :fail (cell-fail c) :e.g. (cell-examples c)) :absent))))
        (let ((errs (gethash :check-errors cells)))
          (check "no file errored" (null errs) (and errs (cell-examples errs)))))
      (let ((few (list (merge-pathnames "src/coercion-kernel/convert.lisp" *root*)
                       (merge-pathnames "src/dom/piece.lisp" *root*))))
        ;; the ownership known-bads run on the WHOLE tree (3.8 s): on two
        ;; files, :no-ownership moved no citation and stayed green
        (dolist (m `(("no ownership" :o2-citations ,(lambda () (run-oracle :mutant :no-ownership)))
                     (";;;; comments lead" :o2-citations ,(lambda () (run-oracle :mutant :file-comments-lead)))
                     ("a rev-uri record dropped" :o1-rev-uri ,(lambda () (run-oracle :files few :drop-rev-uri t)))))
          (destructuring-bind (name cell thunk) m
            (let ((red (red-cells (funcall thunk))))
              (check (format nil "known-bad ~a turns ~(~a~) red" name cell) (member cell red) (list :red red)))))))
    (list :pass pass :fail (length failures) :failures (nreverse failures))))

;;;; code-dom-transform-tests.lisp — PLAY ORACLE (play/cdom-lossless,
;;;; 2026-10-05): the OUTPUT side of the code-DOM projection. An XSLT
;;;; transform over a projected source file, into a piece document; the
;;;; result's text and comment records, written from their slices
;;;; (dom:piece-source-octets), are the new file.
;;;;
;;;; CELLS (each has a known-bad that turns it red — RUN-FALSIFICATION)
;;;;   T0 floor     >= *FLOOR* files transformed
;;;;   T1 identity  the identity transform's bytes are the file's
;;;;   T2 no-copy   ...and none of them came from the fresh buffer
;;;;   T3 convert   defstruct -> define-record: the bytes are what an
;;;;                INDEPENDENT edit predicts — source-parse alone: every
;;;;                list headed by a DEFSTRUCT token has that token replaced
;;;;   T4 comments  the converted file's comments, re-lexed, are the
;;;;                original's, in order (the citations survive)

(defpackage #:code-dom-transform-tests
  (:use #:cl)
  (:local-nicknames (#:cd #:cl-xml-vocabularies/code-dom)
                    (#:sp #:cl-xml-vocabularies/source-parse)
                    (#:nav #:cl-xml-vocabularies/dom)
                    (#:xslt #:cl-xml-vocabularies/xslt)))

(in-package #:code-dom-transform-tests)

(defparameter *floor* 300)
(defvar *root* (asdf:system-source-directory :cl-xml-vocabularies)
  "The checkout under test — what ASDF resolved, not the process's working directory.")

(defparameter +record+ "cl-xml-vocabularies/records:define-record")

(defparameter *identity*
  "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>
     <xsl:mode on-no-match='shallow-copy'/>
   </xsl:stylesheet>")

(defparameter *to-record*
  (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>
     <xsl:mode on-no-match='shallow-copy'/>
     <!-- the head token is its own element (2026-10-06); until then it
          was the defstruct's first NON-BLANK text node, after an owned
          leading comment and the indentation before it -->
     <xsl:template match='defstruct/head/text()[1]'>
       <xsl:value-of select=\"replace(., '^(?:[a-z-]+::?)?defstruct', '~a', 'i')\"/>
     </xsl:template>
   </xsl:stylesheet>" +record+))

(defparameter *drops-comments*
  "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'>
     <xsl:mode on-no-match='shallow-copy'/>
     <xsl:template match='comment()'/>
   </xsl:stylesheet>")

(defun src-files () (directory (merge-pathnames "src/**/*.lisp" *root*)))

(defun file-octets (p)
  (with-open-file (s p :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s) v)))

(defun stylesheet (string) (nav:parse-xml string))

(defun run-transform (sheet path)
  "(values OCTETS FRESH SLICED) of SHEET over PATH's projected code DOM."
  (let* ((doc (handler-bind ((warning #'muffle-warning)) (cd:file-document path)))
         (result (xslt:transform sheet doc)))
    (nav:piece-source-octets result)))

;;; ---- the independent expectation for T3

(defun defstruct-heads (text)
  "The [start, end) of every DEFSTRUCT token heading a list, by source-parse
   alone — no code DOM."
  (let ((out '()))
    (labels ((walk (pn)
               (when (eq (sp:node-kind pn) :list)
                 (let ((head (find-if-not (lambda (c) (member (sp:node-kind c) '(:comment :block-comment)))
                                          (sp:node-children pn))))
                   (when (and head (eq (sp:node-kind head) :token)
                              (equal (sp:node-name head) "DEFSTRUCT")
                              (member (sp:node-package head) '(nil "CL" "COMMON-LISP") :test #'equal))
                     (push (cons (sp:node-start head) (sp:node-end head)) out))))
               (mapc #'walk (sp:node-children pn))))
      (mapc #'walk (sp:source-forms (sp:parse-source text))))
    (sort out #'< :key #'car)))

(defun expected-conversion (text)
  (with-output-to-string (s)
    (let ((cursor 0))
      (dolist (h (defstruct-heads text))
        (write-string text s :start cursor :end (car h))
        (write-string +record+ s)
        (setf cursor (cdr h)))
      (write-string text s :start cursor))))

(defun comments-of (text)
  (let ((out '()))
    (labels ((walk (pn)
               (if (member (sp:node-kind pn) '(:comment :block-comment))
                   (push (subseq text (sp:node-start pn) (min (length text) (sp:node-end pn))) out)
                   (mapc #'walk (sp:node-children pn)))))
      (mapc #'walk (sp:source-forms (sp:parse-source text))))
    (nreverse out)))

;;; ---- cells

(defstruct cell (pass 0) (fail 0) (examples '()))

(defun note (cells key ok &optional example)
  (let ((c (or (gethash key cells) (setf (gethash key cells) (make-cell)))))
    (if ok (incf (cell-pass c))
        (progn (incf (cell-fail c))
               (when (and example (< (length (cell-examples c)) 3)) (push example (cell-examples c)))))))

(defun utf8 (octets) (sb-ext:octets-to-string octets :external-format :utf-8))

(defun run-oracle (&key (files (src-files)) (floor *floor*)
                        (identity *identity*) (to-record *to-record*) mutant)
  (let ((cells (make-hash-table)) (totals (list :fresh 0 :sliced 0 :converted-files 0
                                                 :defstructs 0 :section-comments 0))
        (id-sheet (stylesheet identity)) (rec-sheet (stylesheet to-record))
        (cd::*projection-mutant* mutant))
    (note cells :t0-floor (>= (length files) floor) (list (length files) :floor floor))
    (dolist (f files)
      (let ((name (enough-namestring f *root*)) (bytes (file-octets f)))
        (handler-case
            (progn
              (multiple-value-bind (out fresh sliced) (run-transform id-sheet f)
                (note cells :t1-identity-bytes (equalp out bytes) (list name (length out) (length bytes)))
                (note cells :t2-identity-copies-nothing (zerop fresh) (list name :fresh fresh :sliced sliced))
                (incf (getf totals :fresh) fresh) (incf (getf totals :sliced) sliced))
              (let* ((text (utf8 bytes)) (heads (defstruct-heads text)))
                (when heads
                  (multiple-value-bind (out fresh sliced) (run-transform rec-sheet f)
                    (let ((got (utf8 out)) (want (expected-conversion text)))
                      (incf (getf totals :converted-files))
                      (incf (getf totals :defstructs) (length heads))
                      (incf (getf totals :section-comments) (count-if (lambda (c) (find #\§ c)) (comments-of got)))
                      (note cells :t3-conversion-bytes (string= got want)
                            (list name :at (mismatch got want)
                                  :got (let ((m (or (mismatch got want) 0))) (subseq got (max 0 (- m 20)) (min (length got) (+ m 40))))))
                      (note cells :t4-comments-kept (equal (comments-of got) (comments-of text))
                            (list name (length (comments-of got)) (length (comments-of text))))
                      (setf (getf totals :conv-fresh) (+ fresh (or (getf totals :conv-fresh) 0))
                            (getf totals :conv-sliced) (+ sliced (or (getf totals :conv-sliced) 0))))))))
          (error (e) (note cells :check-errors nil (list name (princ-to-string e)))))))
    (values cells totals)))

(defun report (cells totals &optional (stream t) label)
  (format stream "~&=== ~a~%" (or label ""))
  (dolist (k (sort (loop for k being the hash-keys of cells collect k) #'string< :key #'symbol-name))
    (let ((c (gethash k cells)))
      (format stream "  ~30a pass ~5d  fail ~5d~%" k (cell-pass c) (cell-fail c))
      (dolist (x (reverse (cell-examples c))) (format stream "      e.g. ~s~%" x))))
  (format stream "  totals ~s~%" totals))

(defun red-cells (cells)
  (sort (loop for k being the hash-keys of cells using (hash-value c) when (plusp (cell-fail c)) collect k)
        #'string<))

;;; ---- the gate's suite (tools/verify-everything.lisp)

(defparameter +cells+
  '(:t0-floor :t1-identity-bytes :t2-identity-copies-nothing :t3-conversion-bytes :t4-comments-kept)
  "Every cell, LISTED: one that goes missing fails rather than vanishing.")

(defun run ()
  "One check per cell over all of src/ (passes > 0, no failure), then one
   per known-bad: each must turn its cell red. Returns (:pass :fail :failures)."
  (let ((pass 0) (failures '())
        (few (list (merge-pathnames "src/code-dom/builder.lisp" *root*))))
    (flet ((check (name ok detail) (if ok (incf pass) (push (list name detail) failures))))
      (multiple-value-bind (cells totals) (run-oracle)
        (dolist (k +cells+)
          (let ((c (gethash k cells)))
            (check (format nil "~(~a~) over src/" k)
                   (and c (plusp (cell-pass c)) (zerop (cell-fail c)))
                   (if c (list :pass (cell-pass c) :fail (cell-fail c) :e.g. (cell-examples c)) :absent))))
        (let ((errs (gethash :check-errors cells)))
          (check "no file errored" (null errs) (and errs (cell-examples errs))))
        (format t "~&  [code-dom-transform] ~s~%" totals))
      (dolist (m `(("no-slice" :t2-identity-copies-nothing ,(lambda () (run-oracle :files few :floor 1 :mutant :no-slice)))
                   ("convert-nothing" :t3-conversion-bytes ,(lambda () (run-oracle :files few :floor 1 :to-record *identity*)))
                   ("drop-comments" :t4-comments-kept ,(lambda () (run-oracle :files few :floor 1 :to-record *drops-comments*)))
                   ("empty-scan" :t0-floor ,(lambda () (run-oracle :files '())))))
        (destructuring-bind (name cell thunk) m
          (let ((red (red-cells (funcall thunk))))
            (check (format nil "mutant ~a turns ~(~a~) red" name cell) (member cell red) (list :red red))))))
    (list :pass pass :fail (length failures) :failures (nreverse failures))))

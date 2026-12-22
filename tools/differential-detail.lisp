;;;; differential-detail.lisp — run the XQueryX↔parser differential and
;;;; DUMP every disagreement, so the residue can be classified rather
;;;; than counted.
;;;;
;;;; The suite's own runner returns five integers, which is the right
;;;; thing for a ratchet and the wrong thing for a fix: you cannot
;;;; lower a ceiling you cannot attribute. This prints one record per
;;;; disagreement (source text, both IRs) plus the gate's class
;;;; tally, and writes the whole lot to a file for diffing across a
;;;; change.
;;;;
;;;; Usage:  sbcl --non-interactive --load tools/differential-detail.lisp
;;;;         (writes /tmp/…/differential-<tag>.txt; tag from $DIFF_TAG)

(require :asdf)
(push (uiop:getcwd) asdf:*central-registry*)

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(handler-bind ((warning #'muffle-warning))
  (load-without-reload:load-without-reload :cl-xml-vocabularies/test))

(in-package :cl-xml-vocabularies/test)

;;; The class of each disagreement is PARSER-DISAGREEMENT-CLASS's
;;; (test/xqueryx-tests.lisp), the one the gate's ratchet counts. Until
;;; 2026-10-09 this script kept its own heuristic copy,
;;; CLASSIFY-DISAGREEMENT, keyed on the text (`declare variable', a
;;; newline, `&#'), whose buckets the gate never checked.

(defun run-detailed-differential (&key (stream *standard-output*))
  (handler-bind ((warning #'muffle-warning))
    (let ((sets (qt3-set-catalog))
          (cases (make-hash-table :test #'equal))
          (agree 0) (disagree 0) (translator-only 0) (parser-only 0) (both-fail 0)
          (classes (make-hash-table :test #'eq))
          (records '()))
      (flet ((cases-for (set-name)
               (or (gethash set-name cases)
                   (setf (gethash set-name cases)
                         (let ((file (gethash set-name sets)))
                           (if file (qt3-set-cases file) (make-hash-table :test #'equal)))))))
        (dolist (f (directory (merge-pathnames "**/*.xml" *xqueryx-corpus*)))
          (let* ((set-name (car (last (pathname-directory f))))
                 (text (gethash (pathname-name f) (cases-for set-name))))
            (when (and text (plusp (length text)))
              (let ((from-xml (handler-case (xqx:translate-file f) (error () :fail)))
                    (from-text (handler-case (or (parse:parse-xpath text) :fail)
                                 (error () :fail))))
                (cond ((and (eq from-xml :fail) (eq from-text :fail)) (incf both-fail))
                      ((eq from-xml :fail) (incf parser-only)
                       (push (list :parser-only (pathname-name f) text) records))
                      ((eq from-text :fail) (incf translator-only))
                      ((ir-equal from-xml from-text) (incf agree))
                      (t (incf disagree)
                         (let ((class (parser-disagreement-class
                                       from-xml from-text
                                       (enough-namestring f *xqueryx-corpus*))))
                           (incf (gethash class classes 0))
                           (push (list class (pathname-name f) text from-text from-xml)
                                 records))))))))
        (format stream "~&counts: agree ~d disagree ~d translator-only ~d ~
                        parser-only ~d both-fail ~d~%"
                agree disagree translator-only parser-only both-fail)
        (format stream "~&classes:~%")
        (let (rows)
          (maphash (lambda (k v) (push (cons k v) rows)) classes)
          (dolist (r (sort rows #'> :key #'cdr))
            (format stream "   ~28a ~d~%" (car r) (cdr r))))
        (format stream "~&~%--- records ---~%")
        (dolist (r (sort (nreverse records) #'string<
                         :key (lambda (x) (format nil "~a/~a" (first x) (second x)))))
          (format stream "~&[~a] ~a~%   text: ~s~%" (first r) (second r) (third r))
          (when (fourth r)
            (format stream "   text-ir: ~s~%   xml-ir:  ~s~%" (fourth r) (fifth r))))
        (list :agree agree :disagree disagree :translator-only translator-only
              :parser-only parser-only :both-fail both-fail)))))

(let* ((tag (or (uiop:getenv "DIFF_TAG") "run"))
       (out (format nil "~a/differential-~a.txt"
                    (or (uiop:getenv "SCRATCH") (string-right-trim "/" (namestring (uiop:temporary-directory)))) tag)))
  (with-open-file (s out :direction :output :if-exists :supersede)
    (let ((r (run-detailed-differential :stream s)))
      (format t "~&~a~%~s~%" out r))))

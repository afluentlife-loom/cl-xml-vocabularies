;;;; tools/canonical-piece-matrix.lisp — the CL x Swift x Rust parity
;;;; matrix over the canonical piece document
;;;; (docs/canonical-piece-document.xhtml; the size-contracts item's parity
;;;; section, afl-pm 2026-10-22).
;;;;
;;;; THE CELLS. For each document D and each producer P, P parses D and
;;;; writes canonical bytes B. For each consumer C, C reads B and
;;;; serialises it as XML, and P parses that XML and writes canonical bytes
;;;; again. The cell (P, C) is EQUAL for D when those bytes are B: C's
;;;; reader and serialiser lost nothing P's tree held. Otherwise it is
;;;; DIFFERS (with the first difference by node path), REFUSED (C's reader
;;;; refused B, with the reason word), or ERROR (C or P failed outright).
;;;; A document P cannot parse is N/A for P's row and is reported in
;;;; PRODUCERS. Alongside: PRODUCERS, each producer's bytes against the CL
;;;; engine's for the same document (same input, same bytes).
;;;;
;;;; THE ENGINES. :cl runs in this image. :swift and :rust run their `xpd'
;;;; executables (`xpd batch JOBS', one process per engine per phase), named
;;;; by the environment variables XPD_SWIFT and XPD_RUST or by the
;;;; :commands argument. An engine whose executable is absent is not run:
;;;; ENGINE-AVAILABLE says why, and the caller reports the skip.
;;;;
;;;;   (load "tools/canonical-piece-matrix.lisp")
;;;;   (canonical-piece-matrix:run (canonical-piece-matrix:corpus :sample 1)
;;;;                               :engines '(:cl :swift :rust))

(defpackage #:canonical-piece-matrix
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom)
                    (#:cp #:cl-xml-vocabularies/canonical-piece))
  (:export #:run #:corpus #:engine-available #:print-report #:cell-counts))

(in-package #:canonical-piece-matrix)

(defparameter *environment*
  '((:swift . "XPD_SWIFT") (:rust . "XPD_RUST"))
  "The environment variable naming each external engine's xpd executable.")

(defun engine-available (engine &optional commands)
  "ENGINE's xpd command, or NIL and the reason it cannot run."
  (if (eq engine :cl)
      :in-image
      (let ((path (or (getf commands engine)
                      (uiop:getenv (cdr (assoc engine *environment*))))))
        (cond ((or (null path) (zerop (length path)))
               (values nil (format nil "~a is unset" (cdr (assoc engine *environment*)))))
              ((not (probe-file path))
               (values nil (format nil "~a does not exist" path)))
              (t path)))))

(defun corpus (&key (workload (uiop:getenv "CL_XML_VOCABULARIES_WORKLOAD"))
                    (xslt30 t) (sample 1) (volumes "*.xml"))
  "The agreement check's documents, sorted: the real-workload volumes (the
   files directly under WORKLOAD matching the wildcard VOLUMES, when WORKLOAD
   names a directory; the workload is not in this repository, so neither is
   its file naming) and every *.xml under the XSLT 3.0 corpus. SAMPLE n keeps
   every nth of the XSLT 3.0 documents, a deterministic sample; the volumes
   are always kept."
  (let ((volumes (and workload (plusp (length workload))
                      (sort (directory (merge-pathnames
                                        volumes (uiop:ensure-directory-pathname workload)))
                            #'string< :key #'namestring)))
        (xslt (and xslt30
                   (let ((root (uiop:symbol-call "CORPUS-CACHE" "CORPUS-ROOT" :xslt30-test)))
                     (sort (mapcar #'namestring
                                   (directory (merge-pathnames "**/*.xml" root)))
                           #'string<)))))
    (append volumes
            (loop for p in xslt for i from 0
                  when (zerop (mod i sample)) collect (pathname p)))))

;;; ── Running one phase in one engine

(defun %flat (string)
  (substitute-if #\Space (lambda (c) (member c '(#\Tab #\Newline #\Return))) string))

(defun %octets-of (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s)
      v)))

(defun %write-octets (path octets)
  (with-open-file (s path :direction :output :element-type '(unsigned-byte 8)
                          :if-exists :supersede)
    (write-sequence octets s)))

(defun %cl-job (op in out)
  "The CL engine's answer to one job, in the xpd protocol's words."
  (handler-case
      (progn
        (ecase op
          (:write (%write-octets out (cp:write-canonical-piece (nav:parse-xml (pathname in)))))
          (:read (%write-octets out (sb-ext:string-to-octets
                                     (cp:canonical-piece-xml (%octets-of in))
                                     :external-format :utf-8))))
        ;; A 50 MB document's stores are gigabytes consed; collect before
        ;; the next one rather than let three generations pile up.
        (when (> (with-open-file (s in) (file-length s)) 5000000)
          (sb-ext:gc :full t))
        "ok")
    (cp:canonical-piece-refused (c)
      (format nil "refused~c~a~c~a" #\Tab (cp:canonical-piece-refused-reason c)
              #\Tab (%flat (cp:canonical-piece-refused-detail c))))
    (error (e) (format nil "error~c~a" #\Tab (%flat (princ-to-string e))))))

(defun %run-jobs (engine command jobs work)
  "Each (op in out) of JOBS run by ENGINE; the list of answer lines."
  (if (eq engine :cl)
      (loop for (op in out) in jobs collect (%cl-job op in out))
      (let ((file (merge-pathnames (format nil "jobs-~(~a~)-~d.txt" engine (random 1000000)) work)))
        (with-open-file (s file :direction :output :if-exists :supersede :external-format :utf-8)
          (loop for (op in out) in jobs
                do (format s "~(~a~)~c~a~c~a~%" op #\Tab in #\Tab out)))
        (let ((lines (uiop:split-string
                      (string-right-trim '(#\Newline)
                                         (uiop:run-program (list command "batch" (namestring file))
                                                           :output :string :ignore-error-status t))
                      :separator '(#\Newline))))
          (if (= (length lines) (length jobs))
              lines
              (make-list (length jobs) :initial-element
                         (format nil "error~c~a answered ~d lines for ~d jobs"
                                 #\Tab engine (length lines) (length jobs))))))))

(defun %status (line)
  (let ((tab (position #\Tab line)))
    (values (if tab (subseq line 0 tab) line)
            (if tab (subseq line (1+ tab)) ""))))

;;; ── The matrix

(defun run (documents &key (engines '(:cl :swift :rust)) commands work)
  "The parity matrix over DOCUMENTS (pathnames) for ENGINES. Returns a plist:
   :ENGINES those run, :SKIPPED ((engine reason) ...), :PRODUCERS
   ((engine doc outcome detail) ...), :CELLS ((producer consumer doc outcome
   detail) ...), outcomes being :equal :differs :refused :error :n/a."
  (let* ((work (uiop:ensure-directory-pathname
                (or work (format nil "~acanonical-piece-matrix-~d/"
                                 (uiop:temporary-directory) (get-universal-time)))))
         (skipped '()) (run '()) (cmd (make-hash-table)))
    (ensure-directories-exist work)
    (dolist (e engines)
      (multiple-value-bind (c why) (engine-available e commands)
        (if c (progn (push e run) (setf (gethash e cmd) c)) (push (list e why) skipped))))
    (setf run (nreverse run))
    (let* ((docs (coerce documents 'vector))
           (n (length docs))
           (canon (make-hash-table :test 'equal))   ; (P i) -> path or nil
           (producers '()) (cells '()))
      (flet ((file (&rest parts) (namestring (merge-pathnames (format nil "~{~(~a~)~^-~}" parts) work))))
        ;; Phase A: every producer writes every document.
        (dolist (p run)
          (let ((answers (%run-jobs p (gethash p cmd)
                                    (loop for i below n
                                          collect (list :write (namestring (aref docs i)) (file p i "xpd")))
                                    work)))
            (loop for i from 0 for a in answers
                  do (if (string= a "ok")
                         (setf (gethash (list p i) canon) (file p i "xpd"))
                         (push (list p (aref docs i) :n/a a) producers)))))
        ;; Same input, same bytes: each producer against CL.
        (when (member :cl run)
          (dolist (p (remove :cl run))
            (dotimes (i n)
              (let ((mine (gethash (list p i) canon)) (cl (gethash (list :cl i) canon)))
                (when (and mine cl)
                  (let ((d (cp:canonical-piece-first-difference (%octets-of cl) (%octets-of mine))))
                    (push (list p (aref docs i) (if d :differs :equal) d) producers)))))))
        ;; Phase B: every consumer reads every producer's bytes.
        (let ((read (make-hash-table :test 'equal)))
          (dolist (c run)
            (let* ((jobs (loop for p in run
                               append (loop for i below n
                                            for b = (gethash (list p i) canon)
                                            when b collect (list :read b (file p c i "xml")))))
                   (answers (%run-jobs c (gethash c cmd) jobs work)))
              (loop for (nil in out) in jobs for a in answers
                    do (setf (gethash (list c in) read) (cons a out)))))
          ;; Phase C: each producer parses what each consumer wrote.
          (dolist (p run)
            (let* ((pending (loop for c in run
                                  append (loop for i below n
                                               for b = (gethash (list p i) canon)
                                               for r = (and b (gethash (list c b) read))
                                               when (and r (string= (car r) "ok"))
                                                 collect (list :write (cdr r) (file p c i "re" "xpd")))))
                   (answers (%run-jobs p (gethash p cmd) pending work))
                   (again (make-hash-table :test 'equal)))
              (loop for (nil in out) in pending for a in answers
                    do (setf (gethash in again) (cons a out)))
              ;; Phase D: compare.
              (dolist (c run)
                (dotimes (i n)
                  (let* ((b (gethash (list p i) canon))
                         (r (and b (gethash (list c b) read))))
                    (cond
                      ((null b) (push (list p c (aref docs i) :n/a "producer did not parse") cells))
                      ((not (string= (car r) "ok"))
                       (multiple-value-bind (status detail) (%status (car r))
                         (push (list p c (aref docs i)
                                     (if (string= status "refused") :refused :error) detail)
                               cells)))
                      (t
                       (let ((re (gethash (cdr r) again)))
                         (if (string= (car re) "ok")
                             (let ((d (cp:canonical-piece-first-difference
                                       (%octets-of b) (%octets-of (cdr re)))))
                               (push (list p c (aref docs i) (if d :differs :equal) d) cells))
                             (push (list p c (aref docs i) :error
                                         (format nil "~a re-reading ~a's XML: ~a" p c (car re)))
                                   cells))))))))))))
      (list :engines run :skipped (nreverse skipped) :documents n
            :producers (nreverse producers) :cells (nreverse cells)))))

(defun cell-counts (result)
  "((producer consumer (:equal n) (:differs n) ...) ...) for RESULT."
  (let ((engines (getf result :engines)))
    (loop for p in engines
          append (loop for c in engines
                       collect (list* p c
                                      (loop for o in '(:equal :differs :refused :error :n/a)
                                            for k = (count-if (lambda (cell)
                                                                (and (eq (first cell) p) (eq (second cell) c)
                                                                     (eq (fourth cell) o)))
                                                              (getf result :cells))
                                            when (plusp k) collect (list o k)))))))

(defun %clip (string &optional (limit 400))
  (let ((s (%flat (or string ""))))
    (if (> (length s) limit) (concatenate 'string (subseq s 0 limit) " …") s)))

(defun print-report (result &key (stream *standard-output*) (examples 3))
  "The matrix as text: skips, producer agreement, then each cell's counts
   and its first EXAMPLES non-equal documents."
  (loop for (e why) in (getf result :skipped)
        do (format stream "~&SKIP ~(~a~): ~a~%" e why))
  (format stream "~&~d documents; engines ~(~{~a~^ ~}~)~%" (getf result :documents) (getf result :engines))
  (dolist (p (getf result :engines))
    (let ((mine (remove p (getf result :producers) :key #'first :test-not #'eq)))
      (format stream "~&producer ~(~a~): ~{~(~a~) ~d~^, ~}~%" p
              (loop for o in '(:equal :differs :n/a)
                    for k = (count o mine :key #'third)
                    when (plusp k) append (list o k)))
      (loop for (nil doc o detail) in (remove :equal mine :key #'third)
            repeat examples
            do (format stream "~&    ~(~a~) ~a: ~a~%" o (enough-namestring doc) (%clip detail)))))
  (loop for (p c . counts) in (cell-counts result)
        do (format stream "~&cell ~(~a~) x ~(~a~): ~{~{~(~a~) ~d~}~^, ~}~%" p c counts)
           (loop for (nil nil doc o detail) in (remove-if-not (lambda (cell)
                                                               (and (eq (first cell) p) (eq (second cell) c)
                                                                    (member (fourth cell) '(:differs :refused :error))))
                                                             (getf result :cells))
                 repeat examples
                 do (format stream "~&    ~(~a~) ~a: ~a~%" o (enough-namestring doc) (%clip detail)))))

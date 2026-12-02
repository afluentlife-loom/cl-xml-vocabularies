;;;; saxon-ee-probes.lisp — runner for the Part-B probe files of
;;;; docs/saxon-ee-capture-list.md.
;;;;
;;;; The probes themselves are STATIC files under tools/saxon-ee-probes/
;;;; (reviewable, diffable — the capture list's rows are their spec).
;;;; This runner sends each through the real Saxon-EE via
;;;; tools/saxon-ee-oracle.lisp and freezes the answers under
;;;; docs/saxon-ee-answers/, one .answer.txt per probe file:
;;;;
;;;;   PROBE: <filename>
;;;;   BANNER: <Saxon's licence banner line>
;;;;   STATUS: ok | error
;;;;   --- 8< ---
;;;;   <result document, or Saxon's full stderr diagnostic>
;;;;
;;;; THE BANNER RULE IS LOAD-BEARING: an expired licence degrades
;;;; SILENTLY to HE, so a run whose stderr lacks the banner is a
;;;; harness artifact, not an answer — it is recorded with STATUS:
;;;; unlicensed and counted as a FAILURE of the run, never as a
;;;; capturable answer. (feedback_uniform_probe_answer_is_harness:
;;;; read the printed line, not the exit status.)

(defpackage #:saxon-ee-probes
  (:use #:cl)
  (:export #:run-all #:*probe-dir* #:*answers-dir*))

(in-package #:saxon-ee-probes)

(defparameter *probe-dir*
  (asdf:system-relative-pathname :cl-xml-vocabularies "tools/saxon-ee-probes/"))

(defparameter *answers-dir*
  (asdf:system-relative-pathname :cl-xml-vocabularies "docs/saxon-ee-answers/"))

(defun %record (name banner status content)
  (ensure-directories-exist *answers-dir*)
  (with-open-file (s (merge-pathnames (format nil "~a.answer.txt" name) *answers-dir*)
                     :direction :output :if-exists :supersede)
    (format s "PROBE: ~a~%BANNER: ~a~%STATUS: ~a~%--- 8< ---~%~a~%"
            name (or banner "NONE — UNLICENSED RUN, NOT AN ANSWER") status
            (or content ""))))

(defun %run-one (path)
  "Returns (values STATUS NAME) — :ok, :error (a licensed run that
   raised: still a captured ANSWER) or :unlicensed (not an answer)."
  (let* ((name (file-namestring path))
         (xslt-p (string-equal (pathname-type path) "xsl")))
    (multiple-value-bind (result diagnostic banner)
        (if xslt-p
            (saxon-ee-oracle:transform-file path nil
                                            :initial-template "main"
                                            :validation nil)
            (saxon-ee-oracle:query-file path))
      (cond ((null banner)
             (%record name nil "unlicensed" diagnostic)
             (values :unlicensed name))
            (result
             (%record name banner "ok" result)
             (values :ok name))
            (t
             (%record name banner "error" diagnostic)
             (values :error name))))))

(defun run-all (&key (probe-dir *probe-dir*))
  "Run every .xsl and .xq probe under PROBE-DIR through Saxon-EE and
   freeze the answers. Returns (values OK ERROR UNLICENSED NAMES-ALIST).
   Refuses outright when EE-AVAILABLE-P is NIL — a dead oracle must be
   a message, not 17 identical unlicensed files."
  (unless (saxon-ee-oracle:ee-available-p)
    (error "saxon-ee-probes: oracle unavailable (~a) — not running; ~
            nothing recorded." (saxon-ee-oracle:ee-unavailable-reason)))
  (let ((ok 0) (err 0) (unlic 0) (outcomes '()))
    (dolist (path (sort (append (directory (merge-pathnames "*.xsl" probe-dir))
                                (directory (merge-pathnames "*.xq" probe-dir)))
                        #'string< :key #'namestring))
      (multiple-value-bind (status name) (%run-one path)
        (push (cons name status) outcomes)
        (ecase status (:ok (incf ok)) (:error (incf err)) (:unlicensed (incf unlic)))))
    (values ok err unlic (nreverse outcomes))))

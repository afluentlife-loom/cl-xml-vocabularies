;;;; tools/land-fix.lisp — the land-time shard's fixer for the CC ledger
;;;; (internal record plan-0376, decision 625). tools/land-shard.sh loads it into a pinned
;;;; image of the commit being landed, when the shard's only reds are
;;;; formatting:
;;;;
;;;;   (load "tools/land-fix.lisp")
;;;;   (land-fix:tighten)        ; prints one LAND-FIX line; T when it wrote
;;;;
;;;; WHAT IS FORMATTING HERE. tools/crap-cc-ledger.lisp is generated
;;;; (CRAP:EMIT-CC-CEILINGS :write t), and CC-RATCHET is exact: a function
;;;; that IMPROVED, or left the band, reds the gate until the ledger is
;;;; re-emitted. That re-emission is a tightening and is applied here. A
;;;; function NEW to the band, or one ABOVE its ceiling, is a judgement —
;;;; accepted by a person, with a reason, in the ledger's annotations — and
;;;; is REFUSED, named, never written.
;;;;
;;;; WHERE IT MEASURES. The ledger is only right measured where the gate's
;;;; systems are loaded (CC-RATCHET's REFUSING), so TIGHTEN first runs the
;;;; land shard itself through RUN-ALL in this image, then measures.

(defpackage #:land-fix
  (:use #:cl)
  (:export #:tighten #:tighten-verdict))

(in-package #:land-fix)

(defun tighten-verdict (over ceilings)
  "OVER: the functions above the threshold now, as ((KEY . CC) …); CEILINGS:
   the committed ledger, ((KEY . CC) …). (values VERDICT REASONS): :REFUSE
   with a reason per function new to the band or above its ceiling;
   :TIGHTEN when nothing grew and something improved or left; :NOTHING when
   the two agree."
  (let ((reasons '()) (changed nil))
    (dolist (o over)
      (let ((c (assoc (car o) ceilings :test #'string=)))
        (cond ((null c) (push (format nil "new to the band: ~a cc ~d" (car o) (cdr o)) reasons))
              ((> (cdr o) (cdr c)) (push (format nil "grew: ~a cc ~d > ~d" (car o) (cdr o) (cdr c)) reasons))
              ((< (cdr o) (cdr c)) (setf changed t)))))
    (when (set-difference (mapcar #'car ceilings) (mapcar #'car over) :test #'string=)
      (setf changed t))
    (values (cond (reasons :refuse) (changed :tighten) (t :nothing))
            (nreverse reasons))))

(defun tighten (&key (run t) (stream *standard-output*))
  "Run the land shard in this image (RUN NIL: the caller already has), then
   re-emit the CC ledger when TIGHTEN-VERDICT says :TIGHTEN. Prints one line —
   LAND-FIX WROTE, LAND-FIX NOTHING or LAND-FIX REFUSED with the reasons —
   and answers T only when it wrote."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (when run
      (load (merge-pathnames "tools/verify-everything.lisp" root))
      (funcall (find-symbol "RUN-ALL" "CL-XML-VOCABULARIES/VERIFY") :shard :land.process))
    (unless (find-package "CRAP")
      (load (merge-pathnames "tools/crap.lisp" root)))
    (let* ((crap (find-package "CRAP"))
           (over (mapcar (lambda (d) (cons (funcall (find-symbol "LEDGER-KEY" crap) d) (getf d :cc)))
                         (funcall (find-symbol "FUNCTIONS-OVER" crap)
                                  (symbol-value (find-symbol "*CC-THRESHOLD*" crap)))))
           (ceilings (symbol-value (find-symbol "*CC-CEILINGS*" crap))))
      (multiple-value-bind (verdict reasons) (tighten-verdict over ceilings)
        (ecase verdict
          (:refuse (format stream "~&LAND-FIX REFUSED~{ — ~a~}~%" reasons) nil)
          (:nothing (format stream "~&LAND-FIX NOTHING — the ledger already agrees~%") nil)
          (:tighten
           (funcall (find-symbol "EMIT-CC-CEILINGS" crap) :write t :stream (make-broadcast-stream))
           (format stream "~&LAND-FIX WROTE tools/crap-cc-ledger.lisp — every change a tightening~%")
           t))))))

;;;; tools/host-gaps.lisp — the engine host's gap log as PLAN SEEDS (internal record of 2026-11-18,
;;;; decision of 2026-11-18: real use becomes a source of work).
;;;;
;;;;   sbcl --script tools/host-gaps.lisp [REQUESTS.JSONL]
;;;;
;;;; Reads the host's log (default ROOT/.state/NAME/engine-host/requests.jsonl
;;;; beside this worktree, as tools/engine-host.lisp writes it) and prints one
;;;; seed per KIND of gap: the rows whose status is host-error (a condition
;;;; with no W3C code) or timeout, and every marked-wrong row, grouped by
;;;; what failed — the status, the codes or the condition's type, the
;;;; language and the door (file, archive member, code DOM). Each seed names
;;;; its count, its first and last occurrence, and one reproducer to run
;;;; (tools/engine-host.sh query ...). No dependency beyond CL and
;;;; tools/engine-host-json.lisp.

(load (merge-pathnames "engine-host-json.lisp" *load-truename*))

(defpackage #:host-gaps
  (:use #:cl #:engine-host-json))

(in-package #:host-gaps)

(defun default-log ()
  "ROOT/.state/NAME/engine-host/requests.jsonl for the worktree ROOT/NAME
   this file is in."
  (let* ((dir (pathname-directory *load-truename*))
         (name (car (last dir 2))))
    (make-pathname :directory (append (butlast dir 2) (list ".state" name "engine-host"))
                   :name "requests" :type "jsonl")))

(defun door (request)
  "Which door REQUEST went through: code-dom, archive-member or file."
  (cond ((member (getk request "code_dom") '(:true t)) "code-dom")
        ((find #\! (getk request "target" "")) "archive-member")
        (t "file")))

(defun signature (row)
  "What a gap ROW's failure was, as the string its seed is grouped by."
  (let* ((request (getk row "reproducer"))
         (codes (coerce (getk row "codes" #()) 'list))
         (message (let ((m (getk row "message"))) (if (stringp m) m "")))
         (what (cond (codes (format nil "~{~a~^ ~}" codes))
                     ((position #\: message) (subseq message 0 (position #\: message)))
                     (t message))))
    (format nil "~a ~a: ~a over ~a~@[ — ~a~]"
            (if (equal (getk row "kind") "marked-wrong") "WRONG" (string-upcase (getk row "status")))
            what (getk request "language") (door request)
            (let ((note (getk row "note"))) (and (stringp note) note)))))

(defun gap-rows (file)
  "Every row of FILE that is a gap: a host-error or timeout request, or a
   marked-wrong verdict."
  (with-open-file (in file :external-format :utf-8)
    (loop for line = (read-line in nil)
          while line
          for row = (ignore-errors (read-json line))
          when (and row (member (getk row "gap") '(:true t)))
            collect row)))

(defun shell-quote (s)
  "S as one POSIX shell word."
  (with-output-to-string (o)
    (write-char #\' o)
    (loop for c across s do (if (char= c #\') (write-string "'\\''" o) (write-char c o)))
    (write-char #\' o)))

(defun seeds (file &optional (stream *standard-output*))
  "FILE's gaps printed to STREAM as plan seeds, the most frequent first.
   Answers the number of seeds."
  (let ((groups (make-hash-table :test 'equal)) (order '()))
    (dolist (row (gap-rows file))
      (let ((key (signature row)))
        (unless (gethash key groups) (push key order))
        (push row (gethash key groups))))
    (let ((keys (stable-sort (nreverse order) #'> :key (lambda (k) (length (gethash k groups))))))
      (format stream "~&~d gap row~:p, ~d seed~:p, from ~a~%" (reduce #'+ keys :key (lambda (k) (length (gethash k groups))))
              (length keys) (namestring file))
      (loop for key in keys for n from 1
            for rows = (reverse (gethash key groups))
            for request = (getk (first rows) "reproducer")
            do (format stream "~%SEED ~d (~d occurrence~:p, ~a .. ~a): ~a~%" n (length rows)
                       (getk (first rows) "at") (getk (car (last rows)) "at") key)
               (let ((m (getk (first rows) "message")))
                 (when (stringp m) (format stream "  message: ~a~%" (subseq m 0 (min 240 (length m))))))
               (format stream "  reproduce: tools/engine-host.sh query NAME ~a ~a ~a~@[ ~a~]~@[ ~a~]~%"
                       (shell-quote (getk request "target" "")) (getk request "language")
                       (shell-quote (getk request "text" ""))
                       (and (member (getk request "code_dom") '(:true t)) "code-dom")
                       (let ((v (getk request "version"))) (and (stringp v) v)))
               (format stream "  as run: archive door ~a, document namespaces ~a; first id ~a~%"
                       (getk request "archive_door") (if (member (getk request "bind_namespaces") '(:true t)) "bound" "unbound")
                       (or (getk (first rows) "of") (getk (first rows) "id"))))
      (length keys))))

(let ((log (if (rest sb-ext:*posix-argv*) (pathname (second sb-ext:*posix-argv*)) (default-log))))
  ;; run as a script: `sbcl --script' leaves the runtime's path and the arguments
  (if (probe-file log)
      (seeds log)
      (format t "no log at ~a~%" (namestring log))))

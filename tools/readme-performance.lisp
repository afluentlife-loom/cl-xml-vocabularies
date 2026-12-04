;;;; tools/readme-performance.lisp — README.md's Performance numbers, written
;;;; from ONE RECORDED RUN alone (internal record plan-0729 item 4, decision 1252): the
;;;; four-engine XT-Speedo comparison's table, data/xt-speedo-run.tsv (internal record plan-0729's
;;;; record.py over internal record plan-0644's harness: each case's verdict, end-to-end time and
;;;; stages on this engine, SaxonC-HE, Saxon-HE and the Rust port; its first
;;;; line the run's provenance as KEY=VALUE pairs). The port's
;;;; tools/readme-numbers.py writes its README from the same table.
;;;;
;;;;   sbcl --script tools/readme-performance.lisp        ; rewrite README.md's part
;;;;   sbcl --script tools/readme-performance.lisp check  ; exit 1 when it is not the run's
;;;;
;;;; Loaded into an image that has ASDF, it writes nothing: WRITE-NUMBERS is
;;;; there to call (`--script' loads no init file, so a script's image has none).
;;;;
;;;; The part is the lines between `<!-- performance -->' and
;;;; `<!-- /performance -->'. A ratio is a time over Saxon-HE 13.0's for the
;;;; same case, each floored at 0.1 ms as the harness floors it; a mean is the
;;;; geometric mean over the cases all four engines ran correctly.

(defpackage #:readme-performance
  (:use #:cl)
  (:export #:recorded-run #:paragraph #:write-numbers))

(in-package #:readme-performance)

(defparameter *root*
  (merge-pathnames "../" (make-pathname :name nil :type nil
                                        :defaults (or *load-truename* *compile-file-truename*)))
  "The tree this file is in: README.md and data/xt-speedo-run.tsv are read there.")

(defun %split (line separator)
  "LINE's fields between SEPARATOR characters."
  (loop for start = 0 then (1+ end)
        for end = (position separator line :start start)
        collect (subseq line start end)
        while end))

(defun %file-string (path)
  "PATH's text, UTF-8."
  (with-open-file (in path :external-format :utf-8)
    (let ((s (make-string (file-length in))))
      (subseq s 0 (read-sequence s in)))))

(defun recorded-run (&optional (path (merge-pathnames "data/xt-speedo-run.tsv" *root*)))
  "PATH's provenance, an alist of its first line's KEY=VALUE pairs (strings),
   and its rows, each an alist from the header's column names to the fields."
  (let* ((lines (remove "" (%split (%file-string path) #\Newline) :test #'string=))
         (prov (mapcar (lambda (kv)
                         (let ((=at (position #\= kv)))
                           (cons (subseq kv 0 =at) (subseq kv (1+ =at)))))
                       (%split (string-left-trim "# " (first lines)) #\;)))
         (head (%split (second lines) #\Tab)))
    (values (mapcar (lambda (p) (cons (string-trim " " (car p)) (cdr p))) prov)
            (mapcar (lambda (l) (mapcar #'cons head (%split l #\Tab))) (cddr lines)))))

(defun paragraph (&optional (path (merge-pathnames "data/xt-speedo-run.tsv" *root*)))
  "README.md's Performance paragraph, from the recorded run at PATH alone."
  (multiple-value-bind (prov rows) (recorded-run path)
    (flet ((field (row key) (cdr (assoc key row :test #'string=)))
           (p (key) (cdr (assoc key prov :test #'string=))))
      (flet ((ms (row key)
               (max 0.1d0 (let ((*read-default-float-format* 'double-float))
                            (float (read-from-string (field row key)) 1d0)))))
        (let* ((agreed (remove-if-not (lambda (r)
                                        (every (lambda (e) (string= (field r e) "success"))
                                               '("cl" "saxonc" "saxonj" "port")))
                                      rows))
               (gm (lambda (key)
                     (exp (/ (loop for r in agreed sum (log (/ (ms r key) (ms r "saxonj_ms"))))
                             (length agreed)))))
               (cl (funcall gm "cl_ms"))
               (count-of (lambda (key value) (count value rows :key (lambda (r) (field r key)) :test #'string=))))
          (format nil "Measured on one machine, ~a, over the~%~d cases of Saxonica's XT-Speedo benchmark (pinned in~%[`data/corpora.sexp`](data/corpora.sexp)) that this engine, its Rust port,~%Saxon-HE 13.0 on OpenJDK ~a and SaxonC-HE ~a all ran correctly. At~%commit `~a` (~a) this engine's time end to end — compile, parse,~%transform, serialise — was ~,3f times Saxon-HE 13.0's (this engine~%~a), as the geometric mean of the per-case ratios, best of ~a runs each~%(~a); in the same run SaxonC-HE ~a took ~,3f times Saxon-HE 13.0's~%time. Of the ~d cases this engine fails ~d and answers ~d wrongly; ~d~%use the XSLT 3.0 drafts' map syntax, which it declines~%([`docs/declined-features.md`](docs/declined-features.md)) and Saxon-HE 13.0~%refuses too. The numbers are written from the run's table,~%[`data/xt-speedo-run.tsv`](data/xt-speedo-run.tsv), by~%[`tools/readme-performance.lisp`](tools/readme-performance.lisp). The~%harness that runs every engine is not in this tree (plan-0705);~%[`tools/xt-speedo.lisp`](tools/xt-speedo.lisp) runs this engine's side."
                  (p "host") (length agreed) (p "jdk") (p "saxonc") (p "cl") (p "date")
                  cl (if (> cl 1) "slower" "faster") (p "runs") (p "record") (p "saxonc")
                  (funcall gm "saxonc_ms")
                  (length rows) (funcall count-of "cl" "failure") (funcall count-of "cl" "wrong-answer")
                  (count "-" rows :key (lambda (r) (field r "declined")) :test-not #'string=)))))))

(defun write-numbers (&key check (readme (merge-pathnames "README.md" *root*)))
  "README's performance part rewritten from the recorded run (PARAGRAPH);
   with CHECK, nothing written and NIL answered when the part is not the
   run's. T when the part is (or now is) the run's."
  (let* ((text (%file-string readme))
         (begin "<!-- performance -->") (end "<!-- /performance -->")
         (b (+ (search begin text) (length begin)))
         (e (search end text))
         (fresh (concatenate 'string (subseq text 0 b) (string #\Newline) (paragraph)
                             (string #\Newline) (subseq text e))))
    (cond ((string= fresh text) t)
          (check nil)
          (t (with-open-file (out readme :direction :output :if-exists :supersede :external-format :utf-8)
               (write-string fresh out))
             t))))

(when (not (find-package "ASDF"))
  (let ((check (member "check" sb-ext:*posix-argv* :test #'string=)))
    (cond ((write-numbers :check check)
           (format t "readme-performance: README.md's Performance numbers are data/xt-speedo-run.tsv's~%"))
          (t (format t "readme-performance: README.md's Performance numbers are not data/xt-speedo-run.tsv's (sbcl --script tools/readme-performance.lisp)~%")
             (sb-ext:exit :code 1)))))

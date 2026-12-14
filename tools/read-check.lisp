;;;; tools/read-check.lisp — the commit-time read check: a commit may not hold
;;;; a .lisp file that does not read to its end (internal record of 2026-12-03, decision of 2026-12-03).
;;;;
;;;; WHY. A run's debug tail, trimmed by hand from a committed instrument
;;;; script, took two closing parentheses with it, and nothing read the file
;;;; again before the integration's gate did.
;;;;
;;;; WHAT. Every .lisp and .asd file staged as added or changed, wherever it
;;;; is, read FROM THE INDEX (what the commit will hold, not what the working
;;;; tree does) by src/source-parse, which interns nothing and consults no
;;;; package or feature; judged by its CHECK-READING, which the gate's
;;;; source-parse suite also asks. Each violation is printed as FILE:LINE.
;;;;
;;;; FAST. tools/githooks/pre-commit loads this file in a bare SBCL: the
;;;; parser's two files as source, no ASDF, no Quicklisp, no FASL; two git
;;;; processes whatever the number of files.
;;;;
;;;; EXIT. MAIN exits 10 to refuse. Any other status but 0 means the check
;;;; itself did not run (a broken parser may be what the commit holds): the
;;;; hook then runs HEAD's copy.

(in-package #:cl-user)

(unless (find-package "CL-XML-VOCABULARIES/SOURCE-PARSE")
  (dolist (file '("package" "parse"))
    (load (merge-pathnames (format nil "../src/source-parse/~A.lisp" file) *load-truename*))))

(defpackage #:read-check
  (:use #:cl)
  (:local-nicknames (#:sp #:cl-xml-vocabularies/source-parse))
  (:export #:main))

(in-package #:read-check)

(defconstant +refused+ 10)

(defun call-with-git-output (function args &optional input)
  "FUNCTION on the stream of what git ARGS prints, given the string INPUT;
its value, once git has exited 0."
  (let ((process (sb-ext:run-program "git" args :search t :wait nil :output :stream
                                                :input (and input (make-string-input-stream input))
                                                :external-format :latin-1)))
    (unwind-protect
         (multiple-value-prog1 (funcall function (sb-ext:process-output process))
           (sb-ext:process-wait process)
           (unless (eql 0 (sb-ext:process-exit-code process))
             (error "git ~{~A~^ ~} exited ~D" args (sb-ext:process-exit-code process))))
      (sb-ext:process-close process))))

(defun read-until (stream octet)
  "The octets of STREAM before the next OCTET, as a Latin-1 string; NIL at
the end."
  (loop for b = (read-byte stream nil nil)
        while (and b (/= b octet))
        collect (code-char b) into chars
        finally (return (and (or b chars) (coerce chars 'string)))))

(defun utf-8-text (octets)
  (sb-ext:octets-to-string octets :external-format :utf-8))

(defun field (entry n)
  "The Nth field, from 0, of ENTRY, a line of fields one space apart."
  (let ((start 0))
    (loop repeat n do (setf start (1+ (position #\Space entry :start start))))
    (subseq entry start (position #\Space entry :start start))))

(defun staged-files ()
  "((BLOB . PATH) …): the .lisp and .asd files the index adds or changes."
  (call-with-git-output
   (lambda (stream)
     ;; :OLD-MODE NEW-MODE OLD-BLOB NEW-BLOB STATUS, NUL, PATH, NUL
     (loop for entry = (read-until stream 0)
           while entry
           for path = (read-until stream 0)
           ;; a regular file: not a symbolic link, not a submodule
           when (string= (subseq (field entry 1) 0 3) "100")
             collect (cons (field entry 3)
                           (utf-8-text (sb-ext:string-to-octets path :external-format :latin-1)))))
   '("diff" "--cached" "--raw" "-z" "--no-abbrev" "--no-renames" "--diff-filter=AMT"
     "--" "*.lisp" "*.asd")))

(defun map-blobs (function files)
  "FUNCTION on the path and the octets of each of FILES (STAGED-FILES), one
file in memory at a time."
  (call-with-git-output
   (lambda (stream)
     (loop for (nil . path) in files
           for size = (parse-integer (field (read-until stream 10) 2)) ; BLOB TYPE SIZE
           for octets = (make-array size :element-type '(unsigned-byte 8))
           do (read-sequence octets stream)
              (read-byte stream)        ; the newline after each
              (funcall function path octets)))
   '("cat-file" "--batch")
   (format nil "~{~A~%~}" (mapcar #'car files))))

(defun violations (octets)
  "((LINE DESCRIPTION) …): why a file of OCTETS does not read to its end, or
NIL. The gate reads every file as UTF-8, so a line that is not is one too."
  (handler-case (let ((source (sp:parse-source (utf-8-text octets))))
                  (loop for (description position) in (sp:check-reading source)
                        collect (list (sp:position-line source position) description)))
    (sb-int:character-decoding-error ()
      (loop for line from 1
            for start = 0 then (1+ end)
            for end = (position 10 octets :start start)
            while (handler-case (progn (utf-8-text (subseq octets start end)) end)
                    (sb-int:character-decoding-error () nil))
            finally (return (list (list line "not UTF-8 text")))))))

(defun main ()
  "The git hook's entry, at the top of the worktree: exit 0 or +REFUSED+."
  (let ((files (staged-files)) (refused '()))
    (when files
      (map-blobs (lambda (path octets)
                   (loop for (line description) in (violations octets)
                         do (push (format nil "~A:~D: ~A" path line description) refused)))
                 files))
    (cond (refused
           (format t "~&read-check: refused — a staged file does not read to its end~%~{  ~A~%~}~
                      Repair it and stage the repair (lisp-patch-form repairs a file that does not read).~%"
                   (reverse refused))
           (finish-output)
           (sb-ext:exit :code +refused+ :abort t))
          (files
           (format t "~&read-check: ~D staged Lisp file~:P, each read to its end~%" (length files))))
    (finish-output)
    (sb-ext:exit :code 0 :abort t)))

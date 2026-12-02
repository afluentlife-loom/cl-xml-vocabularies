;;;; depth-lint.lisp
;;;; ================
;;;; Trailing-close-cluster linter for Common Lisp source.
;;;;
;;;; Premise: the number of binding forms (let, flet, mvb, destructuring-bind,
;;;; etc.) a reader is exiting at once is a proxy for "how many layered
;;;; environments this function is constructing." Lines that close many
;;;; binding forms at once tend to mark the end of a function whose
;;;; environment construction is doing too much work.
;;;;
;;;; Companion to (unbuilt) `probe` macro: the linter says "look here";
;;;; probe would say "here's what that environment actually looks like".
;;;;
;;;; Usage:
;;;;   (depth-lint:lint-file #P"/path/to/file.lisp")
;;;;   (depth-lint:lint-system "cl-xml-vocabularies")
;;;;   (depth-lint:lint-directory #P"/path/to/project/src/")
;;;;
;;;; Counts only CLOSES of genuine binding forms. Closes of `when`, `cond`,
;;;; `progn`, `if`, `case`, `block`, literal lists, etc. don't contribute —
;;;; they're control flow, not environment construction.

(defpackage #:depth-lint
  (:use #:cl)
  (:export #:lint-file #:lint-directory #:lint-system
           #:file-hotspots
           #:*threshold* #:*binding-forms*))

(in-package #:depth-lint)

(defparameter *binding-forms*
  '("LET" "LET*" "FLET" "LABELS" "MACROLET" "SYMBOL-MACROLET"
    "MULTIPLE-VALUE-BIND" "DESTRUCTURING-BIND"
    "WITH-SLOTS" "WITH-ACCESSORS"
    "WITH-OPEN-FILE" "WITH-INPUT-FROM-STRING" "WITH-OUTPUT-TO-STRING"
    "WITH-STANDARD-IO-SYNTAX" "WITH-HASH-TABLE-ITERATOR"
    "WITH-PACKAGE-ITERATOR" "WITH-COMPILATION-UNIT"
    "DO" "DO*" "DOLIST" "DOTIMES" "DO-SYMBOLS" "DO-EXTERNAL-SYMBOLS"
    "DO-ALL-SYMBOLS"
    "DEFUN" "DEFMETHOD" "DEFGENERIC" "DEFMACRO" "LAMBDA"
    "HANDLER-CASE" "RESTART-CASE"))

(defparameter *threshold* 4
  "Flag lines whose trailing binding-close count is at or above this.
   3 is normal. 4 is eyeball. 5+ is almost always refactorable.")

(defstruct frame open-line head)

(defstruct state
  (line 1 :type fixnum)
  (stack nil :type list)
  (pending-head-p nil)
  (line-binds (make-hash-table :test 'eql)))

(defun bind-form-p (head)
  (and head (find head *binding-forms* :test #'string-equal)))

(defun incf-count (table key)
  (setf (gethash key table 0) (1+ (gethash key table 0))))

(defun handle-string (stream state)
  (loop for ch = (read-char stream nil nil)
        while ch
        do (case ch
             (#\\ (read-char stream nil nil))
             (#\Newline (incf (state-line state)))
             (#\" (return)))))

(defun handle-line-comment (stream state)
  (loop for ch = (read-char stream nil nil)
        while (and ch (char/= ch #\Newline)))
  (incf (state-line state)))

(defun handle-block-comment (stream state)
  (let ((depth 1))
    (loop while (plusp depth)
          for ch = (read-char stream nil nil)
          while ch
          do (cond ((and (char= ch #\|)
                         (eql (peek-char nil stream nil nil) #\#))
                    (read-char stream) (decf depth))
                   ((and (char= ch #\#)
                         (eql (peek-char nil stream nil nil) #\|))
                    (read-char stream) (incf depth))
                   ((char= ch #\Newline) (incf (state-line state)))))))

(defun read-head-starting-with (first-char stream)
  "Build a head-symbol string starting at FIRST-CHAR, continuing until
   whitespace / paren / `;` / EOF."
  (let ((buf (make-string-output-stream)))
    (write-char first-char buf)
    (loop for nch = (peek-char nil stream nil nil)
          while (and nch
                     (not (member nch '(#\Space #\Tab #\Newline
                                        #\Return #\( #\) #\;))))
          do (write-char (read-char stream) buf))
    (get-output-stream-string buf)))

(defun scan-stream (stream)
  (let ((state (make-state)))
    (loop for ch = (read-char stream nil nil)
          while ch
          do (cond
               ((char= ch #\Newline)
                (incf (state-line state)))
               ((char= ch #\;)
                (handle-line-comment stream state))
               ((char= ch #\")
                (handle-string stream state))
               ((char= ch #\#)
                (let ((n (peek-char nil stream nil nil)))
                  (cond ((eql n #\|) (read-char stream)
                                     (handle-block-comment stream state))
                        ((eql n #\\) (read-char stream)
                                     (read-char stream nil nil))
                        ((eql n #\') (read-char stream)))))
               ((char= ch #\()
                (push (make-frame :open-line (state-line state))
                      (state-stack state))
                (setf (state-pending-head-p state) t))
               ((char= ch #\))
                (let ((f (pop (state-stack state))))
                  (when (and f (bind-form-p (frame-head f)))
                    (incf-count (state-line-binds state)
                                (state-line state)))))
               ((state-pending-head-p state)
                (unless (member ch '(#\Space #\Tab))
                  (let ((head (read-head-starting-with ch stream)))
                    (when (state-stack state)
                      (setf (frame-head (first (state-stack state))) head)))
                  (setf (state-pending-head-p state) nil)))))
    state))

(defun scan-file (path)
  (with-open-file (stream path :external-format :utf-8)
    (scan-stream stream)))

(defun file-hotspots (path &key (threshold *threshold*))
  (let* ((state (scan-file path))
         (hits nil))
    (maphash (lambda (line n)
               (when (>= n threshold)
                 (push (cons line n) hits)))
             (state-line-binds state))
    (sort hits #'< :key #'car)))

(defun read-line-at (path line-number)
  (with-open-file (s path)
    (loop for i from 1
          for l = (read-line s nil nil)
          while l
          when (= i line-number) return l)))

(defun lint-file (path &key (threshold *threshold*))
  "Report lines in PATH whose trailing binding-close count >= THRESHOLD."
  (let ((hits (file-hotspots path :threshold threshold)))
    (when hits
      (format t "~&~A~%" path)
      (dolist (h hits)
        (format t "  L~4D  ~Dx close : ~A~%"
                (car h) (cdr h)
                (string-trim '(#\Space #\Tab)
                             (or (read-line-at path (car h)) "")))))
    hits))

(defun list-lisp-files (dir)
  (directory (merge-pathnames "**/*.lisp" dir)))

(defun lint-directory (dir &key (threshold *threshold*))
  (let ((total 0))
    (dolist (f (list-lisp-files dir))
      (incf total (length (lint-file f :threshold threshold))))
    (format t "~&~%Flagged ~D line(s) at threshold ~D.~%" total threshold)
    total))

(defun lint-system (system-name &key (threshold *threshold*))
  (let* ((sys (asdf:find-system system-name))
         (dir (asdf:system-source-directory sys)))
    (lint-directory (merge-pathnames "src/" dir) :threshold threshold)))

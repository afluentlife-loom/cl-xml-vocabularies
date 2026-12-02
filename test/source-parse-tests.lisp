;;;; test/source-parse-tests.lisp — the non-interning source parser.
;;;;
;;;; Three oracles (narrative/citation-graph-on-edit-2026-10, "Build 1"):
;;;;   CELLS     hand-written inputs, the hard ones written first: what the
;;;;             reader would refuse, or what a scanner miscounts.
;;;;   COVERAGE  over every tracked .lisp, the spans account for every
;;;;             character: siblings ordered inside their parent, nothing
;;;;             between them but whitespace.
;;;;   PARITY    where the CL reader CAN read a file (it interns, so only
;;;;             where every package is present), the top-level forms it
;;;;             reads end where ours end.

(defpackage #:cl-xml-vocabularies/source-parse-tests
  (:use #:cl)
  (:local-nicknames (#:sp #:cl-xml-vocabularies/source-parse))
  (:export #:run-cells #:run-coverage #:run-parity #:run-all))

(in-package #:cl-xml-vocabularies/source-parse-tests)

(defun shape (node)
  "A node as a small s-expression: (KIND [name] [package] [:int] [:inc] children…)."
  (append (list (sp:node-kind node))
          (when (sp:node-name node) (list (sp:node-name node)))
          (when (sp:node-package node) (list (sp:node-package node)))
          (when (sp:node-internal-p node) (list :int))
          (when (sp:node-incomplete-p node) (list :inc))
          (when (member (sp:node-kind node) '(:string :comment))
            (list (sp:node-text node)))
          (mapcar #'shape (sp:node-children node))))

(defun shapes (text)
  (mapcar #'shape (sp:source-forms (sp:parse-source text))))

(defparameter *cells*
  ;; (label text expected-shapes [recovered-p])
  `(;; what the reader REFUSES: an unknown package, a symbol not external
    ("unknown package" "(no-such-package:foo)"
     ((:list (:token "FOO" "NO-SUCH-PACKAGE"))))
    ("internal reference" "(cl::car x)"
     ((:list (:token "CAR" "CL" :int) (:token "X"))))
    ("keyword" ":key" ((:token "KEY" :keyword)))
    ("uninterned" "#:gensym" ((:token "GENSYM" :uninterned)))
    ;; what a paren-counting scanner miscounts
    ("character paren" "(f #\\( #\\))"
     ((:list (:token "F") (:char "(") (:char ")"))))
    ("character semicolon" "(f #\\; x)"
     ((:list (:token "F") (:char ";") (:token "X"))))
    ("named character" "#\\Space" ((:char "Space")))
    ("bar escape with ; and (" "(|a;b(| c)"
     ((:list (:token "a;b(") (:token "C"))))
    ("bar-quoted package" "|com.afluentlife.fn|:|load-xquery-module|"
     ((:token "load-xquery-module" "com.afluentlife.fn")))
    ("single escape" "a\\;b" ((:token "A;B")))
    ;; a ; ends a token: no file in the tree glues one, so only this
    ;; cell sees it (the mutation dropping ; from the terminators
    ;; survived every other oracle, 2026-10-02)
    ("semicolon ends a token" "(x;c
)" ((:list (:token "X") (:comment ";c"))))
    ("string with quote and paren" "\"a\\\"(\"" ((:string "a\"(")))
    ;; comments are nodes, at every depth
    ("top comment" ";; §1.2 see
(f)" ((:comment ";; §1.2 see") (:list (:token "F"))))
    ("interior comment" "(f ; §2
 x)" ((:list (:token "F") (:comment "; §2") (:token "X"))))
    ("block comment nests" "#| a #| b |# c |# x"
     ((:block-comment) (:token "X")))
    ("comment between quote and form" "' ; c
x" ((:quote (:comment "; c") (:token "X"))))
    ;; dispatch macros
    ("feature keeps the governed form" "#+nil (x) y"
     ((:feature "+" (:token "NIL") (:list (:token "X"))) (:token "Y")))
    ("feature expression" "#+(and sbcl (not x)) (f)"
     ((:feature "+" (:list (:token "AND") (:token "SBCL")
                           (:list (:token "NOT") (:token "X")))
                (:list (:token "F")))))
    ("read-eval is data" "#.(error \"no\")"
     ((:read-eval (:list (:token "ERROR") (:string "no")))))
    ("function" "#'car" ((:function (:token "CAR"))))
    ("vector" "#(1 2)" ((:vector (:token "1") (:token "2"))))
    ("pathname" "#p\"x\"" ((:dispatch "P" (:string "x"))))
    ("array" "#2A((1))" ((:dispatch "2A" (:list (:list (:token "1"))))))
    ("radix" "#x1F" ((:dispatch "X")))
    ("label" "#1=(a . #1#)"
     ((:label "1" (:list (:token "A") (:token ".") (:label-ref "1")))))
    ("backquote" "`(a ,b ,@c)"
     ((:backquote (:list (:token "A") (:unquote (:token "B"))
                         (:unquote-splicing (:token "C"))))))
    ;; broken text: degrade at the broken node, not the file
    ("stray close" "a ) b" ((:token "A") (:error) (:token "B")))
    ("unterminated string" "(f \"abc" ((:list :inc (:token "F") (:string :inc "abc"))) t)
    ("unclosed list costs one form" "(defun a (x)
  (car x)
(defun b () 2)"
     ((:list :inc (:token "DEFUN") (:token "A") (:list (:token "X"))
             (:list (:token "CAR") (:token "X")))
      (:list (:token "DEFUN") (:token "B") (:list) (:token "2")))
     t)
    ("unterminated block comment" "x #| y" ((:token "X") (:block-comment :inc)))))

(defun run-cells ()
  "Each cell's shapes, and coverage of its spans. Returns (values pass fail
failures)."
  (let ((pass 0) (fail 0) (failures '()))
    (dolist (cell *cells*)
      (destructuring-bind (label text expected &optional recovered) cell
        (let* ((source (sp:parse-source text))
               (got (mapcar #'shape (sp:source-forms source)))
               (ok (and (or (null expected) (equal got expected))
                        (eq (and (sp:source-recovered-p source) t) (and recovered t))
                        (null (sp:check-spans source)))))
          (if ok
              (incf pass)
              (progn (incf fail)
                     (push (list label :expected expected :got got
                                 :recovered (sp:source-recovered-p source)
                                 :spans (sp:check-spans source))
                           failures))))))
    (values pass fail (nreverse failures))))

(defun tracked-lisp-files (root)
  (let ((out (uiop:run-program (list "git" "-C" (namestring root) "ls-files" "*.lisp" "*.asd")
                               :output :lines)))
    (mapcar (lambda (rel) (merge-pathnames rel root)) out)))

(defun run-coverage (root)
  "Every tracked .lisp under ROOT: no span violation, no recovery, no
incomplete node. Returns (values files-ok files-bad bad)."
  (let ((ok 0) (bad '()))
    (dolist (file (tracked-lisp-files root))
      (let* ((source (sp:parse-file file))
             (violations (sp:check-spans source))
             (incomplete 0))
        (sp:map-nodes (lambda (n) (when (sp:node-incomplete-p n) (incf incomplete)))
                      source)
        (if (or violations (sp:source-recovered-p source) (plusp incomplete))
            (push (list (enough-namestring file root) :violations (length violations)
                        :first (first violations) :recovered (sp:source-recovered-p source)
                        :incomplete incomplete)
                  bad)
            (incf ok))))
    (values ok (length bad) (nreverse bad))))

(defun reader-form-ends (file)
  "The end position of each top-level form the CL reader reads from FILE,
tracking IN-PACKAGE. NIL with the condition when the reader refuses."
  (let ((*package* (find-package "CL-USER"))
        (*read-eval* nil)
        (ends '()))
    (handler-case
        (with-open-file (s file :external-format :utf-8)
          ;; FILE-POSITION on a UTF-8 stream counts octets; read the text
          ;; and read from a string so positions are characters, as ours are.
          (let ((text (make-string (file-length s))))
            (setf text (subseq text 0 (read-sequence text s)))
            (with-input-from-string (in text)
              (loop for form = (read in nil in)
                    until (eq form in)
                    do (push (file-position in) ends)
                       ;; a file's own package: define it so its
                       ;; IN-PACKAGE can take effect (cold image only)
                       (when (and (consp form) (eq (first form) 'defpackage))
                         (ignore-errors (eval form)))
                       (when (and (consp form) (eq (first form) 'in-package))
                         (let ((p (find-package (second form))))
                           (when p (setf *package* p))))))
            (values (nreverse ends) nil)))
      (error (c) (values nil c)))))

(defun run-parity (root)
  "For every tracked file the CL reader reads: each form it reads ends where
one of our top-level nodes ends, and each of our forms the reader did not
read is a feature expression. Returns (values agreed refused-by-reader
disagreements)."
  (let ((agreed 0) (refused '()) (bad '()))
    (dolist (file (tracked-lisp-files root))
      (multiple-value-bind (ends condition) (reader-form-ends file)
        (if condition
            (push (list (enough-namestring file root) (type-of condition)) refused)
            (let* ((source (sp:parse-file file))
                   (ours (remove-if (lambda (n) (member (sp:node-kind n)
                                                        '(:comment :block-comment)))
                                    (sp:source-forms source)))
                   (our-ends (mapcar #'sp:node-end ours))
                   ;; the reader's position after a form can sit past
                   ;; whitespace it consumed as the form's terminator
                   (text (sp:source-text source))
                   (reader-ends (mapcar (lambda (e)
                                          (if (and (plusp e) (<= e (length text))
                                                   (member (char text (1- e))
                                                           '(#\Space #\Newline #\Tab #\Return)))
                                              (1- e) e))
                                        ends))
                   (missing (set-difference reader-ends our-ends))
                   (unread (remove-if (lambda (n) (or (member (sp:node-end n) reader-ends)
                                                      (eq (sp:node-kind n) :feature)))
                                      ours)))
              (if (or missing unread)
                  (push (list (enough-namestring file root)
                              :reader-not-ours (mapcar (lambda (e) (sp:position-line source e))
                                                       (subseq missing 0 (min 3 (length missing))))
                              :ours-not-read (mapcar (lambda (n) (list (sp:node-kind n)
                                                                       (sp:node-line source n)))
                                                     (subseq unread 0 (min 3 (length unread)))))
                        bad)
                  (incf agreed))))))
    (values agreed (nreverse refused) (nreverse bad))))

(defun run-all (&optional (root (asdf:system-source-directory :cl-xml-vocabularies)))
  "The gate's suite: every cell, and coverage of every tracked file (one
check per file). PARITY is not here — it READS, interning into the gate's
image and evaluating each file's DEFPACKAGE; it runs cold, from
tools/source-parse-parity.lisp. Returns (values pass fail)."
  (multiple-value-bind (cp cf failures) (run-cells)
    (multiple-value-bind (fp ff bad) (run-coverage root)
      (dolist (f failures) (format t "~&  FAIL cell ~S~%" f))
      (dolist (b bad) (format t "~&  FAIL coverage ~S~%" b))
      (when (zerop fp) (format t "~&  FAIL coverage: no tracked files found~%"))
      (values (+ cp fp) (+ cf ff (if (zerop fp) 1 0))))))

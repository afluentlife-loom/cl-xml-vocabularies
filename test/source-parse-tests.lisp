;;;; test/source-parse-tests.lisp — the non-interning source parser.
;;;;
;;;; Three oracles (narrative/citation-graph-on-edit-2026-10, "Build 1"):
;;;;   CELLS     hand-written inputs, the hard ones written first: what the
;;;;             reader would refuse, or what a scanner miscounts.
;;;;   COVERAGE  over every tracked .lisp, the spans account for every
;;;;             character: siblings ordered inside their parent, nothing
;;;;             between them but whitespace; and each reads to its end
;;;;             (CHECK-READING), the judgment the pre-commit hook asks.
;;;;   HOOK      that hook (tools/read-check.lisp) run by git on planted
;;;;             files, the ones that do not read first (internal record of 2026-12-03).
;;;;   PARITY    where the CL reader CAN read a file (it interns, so only
;;;;             where every package is present), the top-level forms it
;;;;             reads end where ours end.

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../tools/load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:cl-xml-vocabularies/source-parse-tests
  (:use #:cl)
  (:local-nicknames (#:sp #:cl-xml-vocabularies/source-parse))
  (:export #:run-cells #:run-hook-cells #:run-coverage #:run-parity #:run-all))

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
  "Every tracked .lisp under ROOT reads to its end, by the judgment the
pre-commit hook asks (CHECK-READING): no span violation, no incomplete node,
no :ERROR node. Returns (values files-ok files-bad bad)."
  (let ((ok 0) (bad '()))
    (dolist (file (tracked-lisp-files root))
      (let* ((source (sp:parse-file file))
             (violations (sp:check-reading source)))
        (if violations
            (push (list (enough-namestring file root) :violations (length violations)
                        :first (first violations)
                        :line (sp:position-line source (second (first violations)))
                        :recovered (sp:source-recovered-p source))
                  bad)
            (incf ok))))
    (values ok (length bad) (nreverse bad))))

(defparameter *hook-cells*
  ;; (label refused-lines staged [working-tree-text])
  (flet ((lines (&rest lines) (format nil "~{~A~%~}" lines)))
    `(("an unclosed last form" (4)
       ,(lines "(defun a (x)" "  (car x))" "" "(defun b (y)" "  (cdr y)"))
      ("an unclosed last form with no name" (3)
       ,(lines "(load \"a\")" "" "(let* ((x 1))" "  (dolist (y x)" "    (print y)"))
      ("an unclosed middle form" (1)
       ,(lines "(defun a (x)" "  (car x)" "" "(defun b (y)" "  (cdr y))"))
      ("a stray closer" (2)
       ,(lines "(defun a (x)" "  (car x)))" "" "(defun b (y)" "  (cdr y))"))
      ("an unterminated string" (2)
       ,(lines ";; x" "(defun a (x)" "  (list x \"abc))" "" "(defun b (y)" "  (cdr y))"))
      ("an unterminated block comment" (2)
       ,(lines "(defun a (x) x)" "#| b" "(defun b (y) y)"))
      ("an unknown package prefix" ()
       ,(lines "(in-package #:no-such-package)" "(defun a (x)" "  (no-such:f (no-such::g x) 'b::|c d|))"))
      ("a reader conditional" ()
       ,(lines "#+(and sbcl (not nil))" "(defun a (x) x)" "#-sbcl (defun a (x) (no-such:x))"))
      ("bad in the working tree, good in the index" ()
       ,(lines "(defun a (x) x)") ,(lines "(defun a (x) x"))
      ("good in the working tree, bad in the index" (1)
       ,(lines "(defun a (x) x") ,(lines "(defun a (x) x)"))))
  "Files staged in a planted repository, and the lines the pre-commit hook
names when it refuses the commit; none, and the commit is made.")

(defun call-with-planted-repository (root function)
  "FUNCTION on a new git repository holding ROOT's pre-commit hook and the
read check it runs, committed, the hook enabled — and on the (values OUTPUT
COMMITTED-P) function of a list of git arguments. The hook's other jobs load
the engine and are not under test: SBCL names a script that runs the read
check and answers 0 for anything else. The scratch, the script's mode, the
copies and git's environment are made in Lisp (HARNESS-OS, internal record of 2026-12-15): git is
the one program started here, and the hook it runs the script under test."
  (let* ((dir (harness-os:make-temporary-directory))
         (sbcl (merge-pathnames "sbcl.sh" dir))
         (repository (merge-pathnames "repository/" dir))
         (environment (harness-os:environment-with (list (format nil "SBCL=~A" (namestring sbcl))))))
    (flet ((git (&rest args)
             (multiple-value-bind (out err code)
                 (uiop:run-program
                  (list* "git" "-C" (namestring repository)
                         "-c" "user.name=source-parse-tests" "-c" "user.email=test@example.invalid"
                         "-c" "commit.gpgsign=false" "-c" "core.hooksPath=tools/githooks" args)
                  :environment environment
                  :output :string :error-output :output :ignore-error-status t)
               (declare (ignore err))
               (values out (eql code 0)))))
      (unwind-protect
           (progn
             (with-open-file (o sbcl :direction :output)
               (format o "#!/bin/sh~%case \"$*\" in~%  *read-check*) exec '~A' \"$@\" ;;~%esac~%exit 0~%"
                       sb-ext:*runtime-pathname*))
             (harness-os:set-executable sbcl)
             (dolist (rel '("tools/githooks/pre-commit" "tools/read-check.lisp"
                            "src/source-parse/package.lisp" "src/source-parse/parse.lisp"))
               (let ((to (merge-pathnames rel repository)))
                 (ensure-directories-exist to)
                 (when (probe-file (merge-pathnames rel root)) ; a base without the check
                   (harness-os:copy-file (merge-pathnames rel root) to))))
             (git "init" "-q" "-b" "main")
             (git "add" "-A")
             (git "commit" "-q" "--no-verify" "-m" "planted")
             (funcall function repository #'git))
        (harness-os:delete-tree dir)))))

(defun run-hook-cells (root)
  "Each of *HOOK-CELLS* staged alone in a planted repository and committed
through ROOT's pre-commit hook (internal record of 2026-12-03): refused, naming the file and
exactly the lines expected, or committed. Then the parser's own source,
staged broken: the copy HEAD holds judges it. Returns (values pass fail
failures)."
  (let ((pass 0) (fail 0) (failures '()))
    (call-with-planted-repository
     root
     (lambda (repository git)
       (labels ((put (rel text)
                  (let ((file (merge-pathnames rel repository)))
                    (ensure-directories-exist file)
                    (with-open-file (o file :direction :output :if-exists :supersede
                                            :external-format :utf-8)
                      (write-string text o))))
                (named-lines (rel out)
                  (loop with prefix = (format nil "  ~A:" rel)
                        for line in (uiop:split-string out :separator '(#\Newline))
                        when (eql 0 (search prefix line))
                          collect (parse-integer line :start (length prefix) :junk-allowed t)))
                (cell (label rel lines staged &optional (working staged))
                  (put rel staged)
                  (funcall git "add" rel)
                  (put rel working)
                  (multiple-value-bind (out committed) (funcall git "commit" "-m" label)
                    (if (and (eq committed (null lines))
                             (equal (named-lines rel out) lines)
                             (or lines (search "each read to its end" out)))
                        (incf pass)
                        (progn (incf fail)
                               (push (list label :expected lines :committed committed :output out)
                                     failures))))
                  (funcall git "reset" "-q" "--hard")))
         (loop for (label lines staged working) in *hook-cells*
               for n from 0
               for rel = (format nil "docs/investigations/x/~D.lisp" n)
               do (if working
                      (cell label rel lines staged working)
                      (cell label rel lines staged)))
         (cell "the parser's own source, its last form unclosed" "src/source-parse/parse.lisp" '(3)
               (format nil "(in-package #:cl-xml-vocabularies/source-parse)~2%(defun parse-source (text)~%")))))
    (values pass fail (nreverse failures))))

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
  "The gate's suite: every cell, the pre-commit hook on each planted file, and
coverage of every tracked file (one check per file). PARITY is not here — it
READS, interning into the gate's image and evaluating each file's DEFPACKAGE;
it runs cold, from tools/source-parse-parity.lisp. Returns (values pass fail)."
  (multiple-value-bind (cp cf failures) (run-cells)
    (multiple-value-bind (hp hf hook-failures) (run-hook-cells root)
      (multiple-value-bind (fp ff bad) (run-coverage root)
        (dolist (f failures) (format t "~&  FAIL cell ~S~%" f))
        (dolist (f hook-failures) (format t "~&  FAIL hook cell ~S~%" f))
        (dolist (b bad) (format t "~&  FAIL coverage ~S~%" b))
        (when (zerop fp) (format t "~&  FAIL coverage: no tracked files found~%"))
        (values (+ cp hp fp) (+ cf hf ff (if (zerop fp) 1 0)))))))

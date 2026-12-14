;;;; tools/dependents-smoke.lisp — the gate's label dependents-smoke: every
;;;; project in ~/quicklisp/local-projects that depends on the engine, one
;;;; cold smoke task each (internal record of 2026-11-19, decision of 2026-11-18).
;;;;
;;;; WHY. A review found projects that depend on the engine and none of them
;;;; in the gate: an engine change that breaks a dependent was seen by
;;;; nobody until someone loaded it. Here each dependent of the table
;;;; (*TABLE-FILE*: data/local/dependents-smoke.sexp, a local untracked file
;;;; since decision of 2026-11-21 — it names the client's repositories, so it does not
;;;; ship) is loaded in a CHILD SBCL of its own (a cold
;;;; image, this checkout pinned at the head of its source registry, its
;;;; FASLs in the scratch CALL-WITH-CHILD-FASL-SCRATCH owns), then its smoke
;;;; task — its own smallest test or one documented example — is run.
;;;;
;;;; TWO-SIDED BOOKINGS. A red dependent is not repaired here; it is BOOKED
;;;; by project and cause, at the step it fails (:load or :smoke) and by a
;;;; text its failure prints. A booked red still red the same way counts
;;;; booked; a booked dependent that turns green fails (strike the booking),
;;;; and a red anywhere else fails. So the label stays green with the
;;;; bookings and goes red on any new failure.
;;;;
;;;; THE CENSUS. The table is held equal to what the .asd files say: one
;;;; cell finds every directory of local-projects whose .asd names a
;;;; cl-xml-vocabularies system outside a comment and compares it, both
;;;; ways, with the table's dependents and declined ones. Client
;;;; directories (:CLIENT) are passed over by name, never read. On a host
;;;; whose local-projects lacks a dependent the table holds, the census is a
;;;; named skip (that host's set is not this one), as is each cell whose
;;;; dependent its child cannot find.

(defpackage #:cl-xml-vocabularies/dependents-smoke
  (:use #:cl)
  (:export #:read-table #:child-form #:run-dependent #:judge #:census #:run
           #:*table-file* #:*timeout*))

(in-package #:cl-xml-vocabularies/dependents-smoke)

(defparameter *table-file* "data/local/dependents-smoke.sexp"
  "The dependents' table, relative to the project root: a LOCAL, UNTRACKED
   file (.gitignore: data/local/) since decision of 2026-11-21 (internal record of 2026-11-22), because it
   names the client's repositories and the snapshot ships the tracked tree.
   Until then it was the tracked data/dependents-smoke.sexp, whose last
   tracked text 82a83f1c holds. RUN says so when it is absent.")

(defparameter *timeout* 900
  "Seconds a dependent's child may run before it is killed and the cell is
   red. Measured 2026-11-19 (internal record of 2026-11-19 S1): every dependent well under a
   minute with the engine's FASLs seeded; a dependent compiled cold adds its
   own compile.")

(defun read-table (root &optional (file *table-file*))
  "The table under ROOT, read with *READ-EVAL* off: a plist (:CLIENT NAMES
   :DECLINED ((DIR WHY) …) :DEPENDENTS (ENTRY …))."
  (with-open-file (in (merge-pathnames file root) :external-format :utf-8)
    (let ((*read-eval* nil) (*package* (find-package "KEYWORD")))
      (read in))))

(defun child-form (entry root)
  "The form a dependent's child SBCL evaluates, as a string: ROOT (this
   checkout's truename) heads its source registry and is asserted to be
   where cl-xml-vocabularies resolves; ENTRY's :PRESENT system (default its
   first of :SYSTEMS) must be findable; :SYSTEMS are loaded quietly with
   ASDF:LOAD-SYSTEM; :SMOKE is read in CL-USER and evaluated. It prints one
   `DEPENDENT-RESULT (STATUS TEXT)' — STATUS :OK, :PIN, :ABSENT, :LOAD or
   :SMOKE, TEXT what the condition said — and exits. A :LOAD text also
   carries, after ` <- ', the 600 characters of the load's own output from
   its last `caught ERROR': SBCL's compiler handles an error raised while
   compiling (a macroexpansion's) and prints it, then ASDF signals
   COMPILE-FILE-ERROR, whose text drops the cause a booking or a :SKIP-IF
   matches (cl-ooxml's `OOXML schema not found' raised while
   compiling wml, on a host without its absolute schema path)."
  (let ((*package* (find-package "KEYWORD"))
        (*print-pretty* nil)
        (systems (getf entry :systems))
        (present (or (getf entry :present) (first (getf entry :systems)))))
    (format nil "(progn (asdf:initialize-source-registry '(:source-registry (:directory ~s) :inherit-configuration)) (flet ((done (&rest r) (let ((*print-pretty* nil) (*print-readably* nil)) (format t \"~~&DEPENDENT-RESULT ~~s~~%\" r)) (finish-output) (uiop:quit 0)) (said (e) (or (ignore-errors (princ-to-string e)) (princ-to-string (type-of e))))) (let ((pin (namestring (truename (asdf:system-source-directory \"cl-xml-vocabularies\"))))) (unless (string= pin ~s) (done :pin pin))) (unless (asdf:find-system ~s nil) (done :absent ~s)) (let ((out (make-string-output-stream))) (handler-case (let ((*standard-output* out) (*error-output* out)) (dolist (s '~s) (asdf:load-system s))) (error (e) (done :load (let* ((log (get-output-stream-string out)) (at (search \"caught ERROR\" log :from-end t))) (if at (format nil \"~~a <- ~~a\" (said e) (substitute #\\Space #\\Newline (subseq log at (min (length log) (+ at 600))))) (said e))))))) (handler-case (if (eval (let ((*package* (find-package \"CL-USER\"))) (read-from-string ~s))) (done :ok \"\") (done :smoke \"the smoke task answered NIL\")) (error (e) (done :smoke (said e))))))"
            root root present present systems (getf entry :smoke))))

(defun run-dependent (entry root &key (timeout *timeout*))
  "(values STATUS TEXT) of ENTRY's smoke in a child SBCL of its own
   (CHILD-FORM), started inside the gate's one owner of a child's FASL
   translation, CALL-WITH-CHILD-FASL-SCRATCH (decision of 2026-11-09, internal record of 2026-11-14):
   tools/verify-everything.lisp must be loaded. A child killed at TIMEOUT
   seconds is (:TIMEOUT …); one that exits without its result line is
   (:DIED <its last lines>)."
  (let* ((owner (or (find-symbol "CALL-WITH-CHILD-FASL-SCRATCH" "CL-XML-VOCABULARIES/VERIFY")
                    (error "dependents-smoke: load tools/verify-everything.lisp first — its CALL-WITH-CHILD-FASL-SCRATCH starts every child")))
         (ql (or (probe-file (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
                 (and (find-package "QUICKLISP") (find-symbol "*QUICKLISP-HOME*" "QUICKLISP")
                      (probe-file (merge-pathnames "setup.lisp"
                                                   (symbol-value (find-symbol "*QUICKLISP-HOME*" "QUICKLISP")))))))
         (log (merge-pathnames (format nil "dependent-~a-~d.log" (getf entry :project)
                                       (random 1000000000 (make-random-state t)))
                               (uiop:temporary-directory)))
         (argv (list* "--noinform" "--dynamic-space-size" "2048" "--non-interactive"
                      (append (and ql (list "--load" (namestring ql)))
                              (list "--eval" (child-form entry root))))))
    (unwind-protect
         (funcall owner
                  (lambda (environment scratch)
                    (declare (ignore scratch))
                    (let ((process (sb-ext:run-program sb-ext:*runtime-pathname* argv
                                                       :search nil :wait nil :input nil
                                                       :output log :if-output-exists :supersede
                                                       :error :output :environment environment))
                          (deadline (+ (get-universal-time) timeout)))
                      (loop while (and (sb-ext:process-alive-p process)
                                       (< (get-universal-time) deadline))
                            do (sleep 0.5))
                      (let ((killed (sb-ext:process-alive-p process)))
                        (when killed
                          (sb-ext:process-kill process 9)
                          (sb-ext:process-wait process))
                        (sb-ext:process-close process)
                        (let* ((text (format nil "~%~a" (uiop:read-file-string log)))
                               (at (search (format nil "~%DEPENDENT-RESULT ") text :from-end t))
                               (result (and at (ignore-errors
                                                (let ((*read-eval* nil) (*package* (find-package "CL-USER")))
                                                  (read-from-string text t nil
                                                                    :start (+ at (length "DEPENDENT-RESULT ") 1)))))))
                          (cond (killed (values :timeout (format nil "killed after ~d s" timeout)))
                                ((and (consp result) (keywordp (first result)))
                                 (values (first result) (or (second result) "")))
                                (t (values :died
                                           (let ((lines (remove "" (uiop:split-string text :separator (string #\Newline))
                                                                :test #'string=)))
                                             (format nil "~{~a~^ / ~}" (last lines 5)))))))))))
      (ignore-errors (delete-file log)))))

(defun judge (entry status text)
  "(values VERDICT WHY) — VERDICT :PASS, :BOOKED, :SKIP or :FAIL — of ENTRY's
   child answering STATUS and TEXT (RUN-DEPENDENT). Two-sided: a booking
   (:BOOKED (:AT STEP :MATCH STRING …)) holds only while the child is red at
   STEP with STRING in TEXT; green under a booking is stale, and a red
   elsewhere is new. :SKIP-IF, the same shape, makes a matching red a named
   skip. :ABSENT (this host has no such dependent) skips; :PIN (the child
   resolved another engine) always fails."
  (let ((booking (getf entry :booked))
        (skip-if (getf entry :skip-if)))
    (flet ((at-p (spec)
             (and spec (eq status (getf spec :at)) (search (getf spec :match) text))))
      (cond ((eq status :absent)
             (values :skip (format nil "not on this host (~a)" text)))
            ((eq status :pin)
             (values :fail (format nil "the child resolved cl-xml-vocabularies at ~a, not this checkout" text)))
            ((at-p skip-if)
             (values :skip (format nil "~a: ~a" (getf skip-if :why) text)))
            ((eq status :ok)
             (if booking
                 (values :fail (format nil "GREEN under its booking (~(~a~) at ~(~a~)) — strike the booking"
                                       (getf booking :cause) (getf booking :at)))
                 (values :pass "loads, and its smoke task answers")))
            ((null booking)
             (values :fail (format nil "red at ~(~a~), unbooked: ~a" status text)))
            ((at-p booking)
             (values :booked (format nil "red at ~(~a~) as booked (~(~a~)): ~a"
                                     status (getf booking :cause) text)))
            (t
             (values :fail (format nil "red at ~(~a~), but its booking says ~(~a~) with ~s: ~a"
                                   status (getf booking :at) (getf booking :match) text)))))))

(defun judge-cells ()
  "JUDGE's own rule, as (NAME EXPECTED VERDICT) on synthetic answers: each
   side of a booking, a skip, a pin."
  (let ((booked '(:booked (:at :load :cause :own-rot :match "no package")))
        (skip '(:skip-if (:at :load :match "schema not found" :why "host"))))
    (loop for (name entry status text expected)
            in `(("green, unbooked" () :ok "" :pass)
                 ("green under a booking" ,booked :ok "" :fail)
                 ("red as booked" ,booked :load "there is no package FOO" :booked)
                 ("red at the booked step, another text" ,booked :load "heap exhausted" :fail)
                 ("red at another step, the booked text" ,booked :smoke "no package" :fail)
                 ("red, unbooked" () :smoke "XPTY0019" :fail)
                 ("a child that died" ,booked :died "no package" :fail)
                 ("absent from this host" () :absent "x" :skip)
                 ("the engine resolved elsewhere" ,booked :pin "/elsewhere/" :fail)
                 ("a host skip that matches" ,skip :load "OOXML schema not found" :skip)
                 ("a host skip that does not" ,skip :load "something else" :fail))
          collect (list name expected (judge entry status text)))))

(defun %asd-files (directory &optional (depth 6))
  "Every .asd file under DIRECTORY, DEPTH levels down at most, never inside
   a directory whose name begins with a dot (.git, .qlot, .claude's
   worktrees) and never through a symbolic link."
  (append (directory (merge-pathnames "*.asd" directory) :resolve-symlinks nil)
          (and (plusp depth)
               (loop for sub in (ignore-errors
                                 (directory (merge-pathnames "*/" directory) :resolve-symlinks nil))
                     for name = (car (last (pathname-directory sub)))
                     unless (or (not (stringp name)) (eql 0 (position #\. name))
                                ;; the link itself, not what it names
                                (eq :symlink (sb-impl::native-file-kind
                                              (string-right-trim "/" (namestring sub)))))
                       append (%asd-files sub (1- depth))))))

(defun %names-engine-p (asd)
  "True when the text of the .asd file ASD names a cl-xml-vocabularies
   system outside its comments (`;' to the end of a line, #| … |#)."
  (let ((text (uiop:read-file-string asd :external-format :utf-8))
        (out (make-string-output-stream)))
    (loop with i = 0 and n = (length text)
          while (< i n)
          do (cond ((char= (char text i) #\;)
                    (setf i (or (position #\Newline text :start i) n)))
                   ((and (< (1+ i) n) (char= (char text i) #\#) (char= (char text (1+ i)) #\|))
                    (setf i (let ((e (search "|#" text :start2 (+ i 2)))) (if e (+ e 2) n))))
                   (t (write-char (char text i) out) (incf i))))
    (and (search "cl-xml-vocabularies" (get-output-stream-string out) :test #'char-equal) t)))

(defun census (table &key (local-projects (merge-pathnames "quicklisp/local-projects/"
                                                          (user-homedir-pathname))))
  "(values FOUND SKIP-WHY). FOUND: the sorted names of the directories of
   LOCAL-PROJECTS one of whose .asd files names a cl-xml-vocabularies system
   (%NAMES-ENGINE-P) — the engine's own copies (a directory named
   cl-xml-vocabularies…) and TABLE's :CLIENT directories passed over by
   name, never read. SKIP-WHY, instead, when a dependent the table holds
   has no directory there: that host's set is not the one booked."
  (let* ((client (getf table :client))
         (dirs (directory (merge-pathnames "*/" local-projects) :resolve-symlinks nil))
         (names (mapcar (lambda (d) (car (last (pathname-directory d)))) dirs))
         (missing (remove-if (lambda (n) (member n names :test #'string=))
                             (mapcar (lambda (e) (getf e :dir)) (getf table :dependents)))))
    (if missing
        (values nil (format nil "~a has no ~{~a~^, ~}" (namestring local-projects) missing))
        (values (sort (loop for d in dirs
                            for n in names
                            unless (or (eql 0 (search "cl-xml-vocabularies" n))
                                       (eql 0 (position #\. n))
                                       (member n client :test #'string=))
                              when (some #'%names-engine-p (%asd-files d))
                                collect n)
                      #'string<)
                nil))))

(defun run (&key (root (namestring (truename (asdf:system-source-directory :cl-xml-vocabularies))))
                 (file *table-file*) only (stream *standard-output*))
  "The label: (values PASS FAIL SKIP BOOKED), each cell a line on STREAM —
   JUDGE's own rule (JUDGE-CELLS), the census both ways (CENSUS), then each
   dependent of the table under ROOT (FILE) in a child of its own,
   sequentially (RUN-DEPENDENT, JUDGE). ONLY, a list of project names, runs
   just those dependents (the falsifications' seam). A host without the
   table (a local, untracked file: *TABLE-FILE*) runs the rule's cells and
   one named census skip saying so; no dependent is smoked."
  (let ((table (and (probe-file (merge-pathnames file root)) (read-table root file)))
        (pass 0) (fail 0) (skip 0) (booked 0))
    (flet ((cell (verdict fmt &rest args)
             (ecase verdict
               (:pass (incf pass)) (:fail (incf fail)) (:skip (incf skip)) (:booked (incf booked)))
             (format stream "~&  dependents-smoke: ~a ~?~%" verdict fmt args)
             (finish-output stream)))
      (loop for (name expected verdict) in (judge-cells)
            do (if (eq expected verdict)
                   (cell :pass "the rule: ~a is ~(~a~)" name expected)
                   (cell :fail "the rule: ~a is ~(~a~), not ~(~a~)" name verdict expected)))
      (multiple-value-bind (found skip-why)
          (if table
              (census table)
              (values nil (format nil "~a is absent: the table is a local, untracked file (decision of 2026-11-21, internal record of 2026-11-22) — no census taken, no dependent smoked"
                                  file)))
        (if skip-why
            (cell :skip "the census: ~a" skip-why)
            (let* ((booked-dirs (append (mapcar (lambda (e) (getf e :dir)) (getf table :dependents))
                                        (mapcar #'first (getf table :declined))))
                   (new (set-difference found booked-dirs :test #'string=))
                   (gone (set-difference booked-dirs found :test #'string=)))
              (dolist (n new)
                (cell :fail "the census: ~a names a cl-xml-vocabularies system in an .asd and is not in ~a — smoke it or decline it there"
                      n file))
              (dolist (n gone)
                (cell :fail "the census: ~a is in ~a and no .asd of it names a cl-xml-vocabularies system — strike it"
                      n file))
              (unless (or new gone)
                (cell :pass "the census: ~d dependents (~d smoked, ~d declined), ~d client directories passed over by name"
                      (length found) (length (getf table :dependents)) (length (getf table :declined))
                      (length (getf table :client)))))))
      (dolist (entry (getf table :dependents))
        (when (or (null only) (member (getf entry :project) only :test #'string=))
          (multiple-value-bind (status text) (run-dependent entry root)
            (multiple-value-bind (verdict why) (judge entry status text)
              (cell verdict "~a — ~a" (getf entry :project) why))))))
    (values pass fail skip booked)))

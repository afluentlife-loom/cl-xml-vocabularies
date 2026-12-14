;;;; tools/falsify.lisp — the falsification helper: a repair removed in the
;;;; image, and HELD there past every later load (internal record of 2026-11-17, decision of 2026-11-16;
;;;; internal record of 2026-11-16 R2).
;;;;
;;;; Usage, in the cold image a falsification runs in, once the systems it measures are loaded:
;;;;   (load "tools/falsify.lisp")
;;;;   (falsify:define-removal "where" (cl-xml-vocabularies/eval::label-record)
;;;;       "LABEL-RECORD asks no constraint"
;;;;     (falsify:replace-function 'cl-xml-vocabularies/eval::label-record
;;;;                               (lambda (map type what) (declare (ignore what))
;;;;                                 (cl-xml-vocabularies/xdm-map:map-as-record map type))))
;;;;   (falsify:apply-from-environment)     ; the removals REMOVE names ("none": the control)
;;;;   (falsify:measure "pins" #'run-pins)  ; held before, asked after, measured again if a load undid it
;;;;   (falsify:report)                     ; each removal: applied, re-applied N times; each measurement
;;;;   (falsify:check)                      ; the gate's self-test: (values PASS FAIL SKIP)
;;;;
;;;; THE TRAP. Every plan's last step removes each repair alone and watches
;;;; its pins go red. Removing it in the image — replacing a function after
;;;; the systems are loaded — is cheap and exact, and it is undone by any
;;;; later load that redefines the function: ASDF rebuilding the stack into
;;;; the image's FASL cache during a corpus warm-up, or a plain LOAD of a
;;;; source file. internal record of 2026-11-16 measured three of its five removals on rebuilt
;;;; code before it saw this (its finding: `AN IN-IMAGE REMOVAL CAN BE UNDONE
;;;; BY THE HARNESS'); its harness re-applied the removal before each set by
;;;; hand. This file is that harness made one, for every plan.
;;;;
;;;; HOW A REMOVAL IS HELD. A removal names the functions it replaces; when
;;;; it is applied the helper records the function object each now holds.
;;;; A removal is UNDONE when one of those names holds another object — a
;;;; load put a definition back. ENSURE re-applies every undone removal and
;;;; counts it; a method after ASDF's load of each source file calls it, so
;;;; a rebuild mid-warm-up is mended before the next file or case runs; and
;;;; MEASURE asks again after its measurement, measuring once more when a
;;;; load ASDF does not see (a plain LOAD) undid the removal during it, and
;;;; refusing when it is undone again. A measurement is never read on
;;;; undone code without the report saying so. Inside MEASURE every LOAD is
;;;; followed by ENSURE and each undoing is LOGGED as it happens
;;;; (*UNDOINGS*): a plain LOAD that undid a removal which a later ASDF
;;;; load then mended before MEASURE asked read "held" twice in internal record of 2026-12-08;
;;;; now any undoing during a measurement means measured again, or VOID
;;;; (internal record of 2026-12-08, decision of 2026-12-08).
;;;;
;;;; WHAT IT IS NOT. Not a mutation tester: what to remove, and which pins
;;;; must go red, is the plan's. Not a fresh copy of the tree: a removal
;;;; that changes a MACRO, a DEFSTRUCT or a constant needs its own build
;;;; (the judgment-census skill's `fresh copy per variant'); the helper
;;;; holds function definitions only.
;;;;
;;;; THE INSTRUMENT PROVES ITSELF FIRST (CHECK, the gate's `falsify'
;;;; suite), in a scratch ASDF system in a temporary directory: a removal
;;;; holds; a plain LOAD undoes it and the helper names it; ENSURE mends it
;;;; and counts one; a measurement whose warm-up reloads the function reads
;;;; the removal, measured again; an ASDF rebuild (:force) leaves the
;;;; removal in place with no call of the caller's; RESTORE-FORMS evaluates
;;;; a form from a file's text; an unknown removal and a removal of an
;;;; unbound function are refused.

(defpackage #:falsify
  (:use #:cl)
  (:export #:define-removal #:register-removal #:replace-function #:restore-forms
           #:apply-removal #:apply-from-environment #:undone #:ensure #:measure
           #:reapplied #:report #:check #:self-test))

(in-package #:falsify)

(defvar *removals* (make-hash-table :test 'equal)
  "The removals defined in this image, by name: a plist each, :NAME :DOC
   :FUNCTIONS (the symbols whose definitions it replaces) and :APPLY (a
   function of no arguments that replaces them).")

(defvar *active* '()
  "The removals applied in this image, latest first: a plist each, the
   definition's keys and :INSTALLED ((SYMBOL . FUNCTION) …), the object
   each name held when the removal was last applied, and :REAPPLIED, how
   many times a later load undid it and ENSURE re-applied it.")

(defvar *measurements* '()
  "(LABEL STATUS) for each MEASURE, latest first: STATUS :held, or
   :measured-again when a load undid a removal during it.")

(defvar *undoings* '()
  "Every undoing ENSURE mended, latest first, logged as it happened: (NAME
   SYMBOLS VIA), SYMBOLS the functions a load had put back, VIA where it was
   seen — (:LOAD FILE) right after a LOAD inside MEASURE, (:ASDF FILE) after
   an ASDF load, :MEASURED at a measurement's end, :ENSURE a caller's own.")

(defvar *loaded-from*
  (let ((file (or *load-truename* *compile-file-truename*)))
    (and file (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname file))))
  "The tree this file was loaded from (its tools/ directory's parent): the
   repository RESTORE-FORMS asks git in.")

(defun register-removal (name &key functions doc apply)
  "Define the removal NAME: APPLY, a function of no arguments, replaces the
   definitions of FUNCTIONS (symbols, each fbound when it is applied). DOC
   says what the removal is, in the plan's words. Redefining a name
   replaces it. Answers NAME."
  (unless (and functions (every #'symbolp functions))
    (error "falsify: the removal ~s names no functions: ~s" name functions))
  (setf (gethash name *removals*)
        (list :name name :doc doc :functions functions :apply apply))
  name)

(defmacro define-removal (name (&rest functions) doc &body body)
  "Define the removal NAME (a string) replacing FUNCTIONS (unevaluated
   symbols) by BODY, run each time it is applied or re-applied; DOC its
   description. REGISTER-REMOVAL's macro."
  `(register-removal ,name :functions ',functions :doc ,doc
                           :apply (lambda () ,@body)))

(defun replace-function (symbol function)
  "Make FUNCTION the global definition of SYMBOL; answers FUNCTION. The
   usual body of a removal."
  (setf (fdefinition symbol) function))

(defun file-text (file &key base root)
  "FILE's text in the tree ROOT, or as it was at the commit BASE there."
  (let ((root (or root *loaded-from* *default-pathname-defaults*)))
    (if base
        (uiop:run-program (list "git" "-C" (namestring root) "show" (format nil "~a:~a" base file))
                          :output :string)
        (uiop:read-file-string (merge-pathnames file root)))))

(defun restore-forms (file pairs &key base root (edit #'identity))
  "Evaluate each top-level form of FILE whose head and name are one of
   PAIRS ((\"DEFUN\" \"NAME\") …, as their symbol names) — from FILE as it
   was at the commit BASE, or as it is — its text passed through EDIT
   first: a removal that puts back a function as an earlier commit had it.
   The forms are read in the packages FILE's IN-PACKAGE forms name. An
   error when a pair is not found. Answers the names evaluated."
  (let ((text (file-text file :base base :root root)) (done '()))
    (with-input-from-string (in text)
      (let ((*package* (find-package :cl-user)))
        (loop for start = (file-position in)
              for form = (read in nil in)
              until (eq form in)
              when (and (consp form) (symbolp (first form)))
                do (when (string= (symbol-name (first form)) "IN-PACKAGE")
                     (setf *package* (find-package (second form))))
                   (when (and (consp (rest form)) (symbolp (second form))
                              (member (list (symbol-name (first form)) (symbol-name (second form)))
                                      pairs :test #'equal))
                     (eval (read-from-string (funcall edit (subseq text start (file-position in)))))
                     (push (symbol-name (second form)) done)))))
    (unless (= (length done) (length pairs))
      (error "falsify: ~a~@[@~a~] holds ~a of the forms ~s" file base (reverse done) pairs))
    (nreverse done)))

(defun install (active)
  "Run ACTIVE's removal and record the object each of its functions now
   holds."
  (funcall (getf active :apply))
  (setf (getf active :installed)
        (loop for symbol in (getf active :functions)
              collect (cons symbol (and (fboundp symbol) (fdefinition symbol))))))

(defun apply-removal (name)
  "Apply the removal NAME (REGISTER-REMOVAL) in this image and hold it
   from now on (ENSURE). An error when NAME is not defined or one of its
   functions is not fbound before or after. Answers NAME."
  (let ((removal (or (gethash name *removals*)
                     (error "falsify: no removal ~s is defined (~{~s~^ ~})" name
                            (loop for k being the hash-keys of *removals* collect k)))))
    (dolist (symbol (getf removal :functions))
      (unless (fboundp symbol)
        (error "falsify: the removal ~s replaces ~s, which is not defined" name symbol)))
    (let ((active (append (list :reapplied 0 :installed nil) removal)))
      (install active)
      (dolist (pair (getf active :installed))
        (unless (cdr pair)
          (error "falsify: the removal ~s left ~s undefined" name (car pair))))
      (push active *active*)
      (format t "~&REMOVE ~a~@[ — ~a~]~%" name (getf removal :doc))
      name)))

(defun apply-from-environment (&optional (variable "REMOVE"))
  "Apply each removal the environment VARIABLE names (space-separated);
   none for an empty or absent value or `none' (the control). Answers the
   names applied."
  (let ((names (remove-if (lambda (s) (or (string= s "") (string-equal s "none")))
                          (uiop:split-string (or (uiop:getenv variable) "") :separator " "))))
    (unless names (format t "~&REMOVE none (the control)~%"))
    (mapc #'apply-removal names)))

(defun undone ()
  "The applied removals a later load undid: ((NAME SYMBOL …) …), each with
   the functions that no longer hold the object it installed."
  (loop for active in *active*
        for symbols = (loop for (symbol . installed) in (getf active :installed)
                            unless (and (fboundp symbol) (eq (fdefinition symbol) installed))
                              collect symbol)
        when symbols collect (cons (getf active :name) symbols)))

(defun ensure (&optional (via :ensure))
  "Re-apply every applied removal a later load undid (UNDONE), saying so,
   counting it and logging it in *UNDOINGS* with VIA, where it was seen.
   Answers how many were re-applied."
  (let ((n 0))
    (dolist (gone (undone) n)
      (let ((active (find (car gone) *active* :key (lambda (a) (getf a :name)) :test #'equal)))
        (install active)
        (incf (getf active :reapplied))
        (incf n)
        (push (list (car gone) (cdr gone) via) *undoings*)
        (format t "~&REAPPLIED ~a: ~{~s~^ ~} undone by a later load, seen ~s~%"
                (car gone) (cdr gone) via)))))

(defun reapplied (name)
  "How many times the applied removal NAME was re-applied, or NIL."
  (let ((active (find name *active* :key (lambda (a) (getf a :name)) :test #'equal)))
    (and active (getf active :reapplied))))

(defun %ensure-after-load (load &rest args)
  "LOAD's encapsulation inside MEASURE: the file loaded, then ENSURE, any
   undoing it made logged as (:LOAD FILE)."
  (multiple-value-prog1 (apply load args)
    (when *active* (ensure (list :load (first args))))))

(defun %measured-once (thunk)
  "THUNK's values as a list, run with LOAD encapsulated so ENSURE follows
   every LOAD it makes (internal record of 2026-12-08's instrument did this by hand), then ENSURE
   once more; second value the undoings logged during it, latest first."
  (let ((mark *undoings*) (mine (not (sb-int:encapsulated-p 'load 'falsify-measure))))
    (when mine
      (sb-ext:without-package-locks
        (sb-int:encapsulate 'load 'falsify-measure #'%ensure-after-load)))
    (let ((values (unwind-protect (multiple-value-list (funcall thunk))
                    (when mine
                      (sb-ext:without-package-locks (sb-int:unencapsulate 'load 'falsify-measure))))))
      (ensure :measured)
      (values values (ldiff *undoings* mark)))))

(defun measure (label thunk)
  "THUNK's values, measured with every applied removal held: ENSURE before,
   and inside it every LOAD followed by ENSURE, each undoing logged as it
   happens (*UNDOINGS*). A measurement during which nothing was undone is
   :HELD. One during which a removal was undone is never held, even when a
   later load mended it before the end (internal record of 2026-12-08's two void runs: a plain
   LOAD undid it, an ASDF load's :AFTER method re-applied it, and it read
   held): it is measured ONCE MORE, its warm-up then behind it —
   :MEASURED-AGAIN when nothing is undone that time, else :VOID, printed
   and refused. LABEL names the measurement in REPORT."
  (ensure)
  (multiple-value-bind (values undoings) (%measured-once thunk)
    (let ((status :held))
      (when undoings
        (format t "~&MEASURE ~a: ~d undoing(s) during it; measured again~%" label (length undoings))
        (setf status :measured-again)
        (multiple-value-setq (values undoings) (%measured-once thunk))
        (when undoings
          (push (list label :void) *measurements*)
          (format t "~&MEASURED ~a: VOID~%" label)
          (error "falsify: ~a undid ~s again: the measurement is void" label
                 (mapcar #'first undoings))))
      (push (list label status) *measurements*)
      (values-list values))))

(defun report (&optional (stream *standard-output*))
  "Print each applied removal (its functions, whether it holds now, how
   many times it was re-applied) and each measurement's status."
  (dolist (active (reverse *active*))
    (format stream "~&REMOVAL ~a: ~{~s~^ ~}; ~:[holds~;UNDONE~], re-applied ~d~%"
            (getf active :name) (getf active :functions)
            (assoc (getf active :name) (undone) :test #'equal)
            (getf active :reapplied)))
  (dolist (u (reverse *undoings*))
    (format stream "~&UNDOING ~a: ~{~s~^ ~}, seen ~s~%" (first u) (second u) (third u)))
  (dolist (m (reverse *measurements*))
    (format stream "~&MEASURED ~a: ~(~a~)~%" (first m) (second m))))

;;; ASDF: a removal undone by a rebuild is mended as soon as the file that
;;; undid it is loaded (the warm-up's rebuild, internal record of 2026-11-16)
(defmethod asdf:perform :after ((o asdf:load-op) (c asdf:cl-source-file))
  (when *active* (ensure (list :asdf (asdf:component-pathname c)))))

;;; ------------------------------------------------------------ self-test

(defun scratch-system (dir name value)
  "Write in DIR an ASDF system NAME whose one file defines
   FALSIFY::SELF-TEST-PROBE answering VALUE; answers the file's pathname."
  (let ((asd (merge-pathnames (format nil "~a.asd" name) dir))
        (src (merge-pathnames "probe.lisp" dir)))
    (with-open-file (s asd :direction :output :if-exists :supersede)
      (format s "(asdf:defsystem ~s :components ((:file \"probe\")))~%" name))
    (with-open-file (s src :direction :output :if-exists :supersede)
      (format s "(in-package #:falsify)~%(defun self-test-probe () ~s)~%" value))
    (asdf:load-asd asd)
    src))

(defun self-test (&key verbose)
  "The helper's own pins, in a scratch system: (values PASS FAIL). Each
   pin's form runs under its own handler, so one that raises is red and the
   pins after it still run (internal record of 2026-11-17 S3: with ENSURE removed, MEASURE's
   refusal ended the self-test at its fifth pin)."
  (let ((pass 0) (fail 0)
        (dir (uiop:ensure-directory-pathname
              (format nil "~afalsify-self-test-~d-~d/" (uiop:temporary-directory)
                      (get-universal-time) (random 1000000))))
        (name (format nil "falsify-self-test-~d" (random 1000000)))
        (*removals* (make-hash-table :test 'equal))
        (*active* '())
        (*measurements* '())
        (*undoings* '())
        (*standard-output* (if verbose *standard-output* (make-broadcast-stream))))
    (flet ((record-pin (label ok)
             (if ok (incf pass) (incf fail))
             (format *error-output* "~&  ~:[x~;.~]  falsify: ~a~%" ok label)))
      (macrolet ((pin (label form)
                   `(record-pin ,label (handler-case ,form
                                         (error (e) (format *error-output* "~&     raised: ~a~%" e) nil)))))
        (ensure-directories-exist dir)
        (unwind-protect
             (let ((src (scratch-system dir name :repaired))
                   (probe (intern "SELF-TEST-PROBE" '#:falsify)))
               (asdf:load-system name)
               (pin "the scratch system's function answers :repaired" (eq (funcall probe) :repaired))
               (register-removal "probe" :functions (list probe) :doc "the probe answers :removed"
                                         :apply (lambda () (replace-function probe (lambda () :removed))))
               (apply-removal "probe")
               (pin "a removal applied holds" (and (eq (funcall probe) :removed) (null (undone))))
               (load src)
               (pin "a plain LOAD of the source undoes it, and UNDONE names it"
                    (and (eq (funcall probe) :repaired)
                         (equal (undone) (list (list "probe" probe)))))
               (pin "ENSURE re-applies it and counts one"
                    (and (= (ensure) 1) (eq (funcall probe) :removed)
                         (null (undone)) (eql (reapplied "probe") 1)))
               (pin "a measurement whose warm-up reloads the function reads the removal, measured again"
                    (let ((cold t))
                      (and (eq (measure "warm-up" (lambda ()
                                                    (when cold (setf cold nil) (load src))
                                                    (funcall probe)))
                               :removed)
                           (equal (first *measurements*) '("warm-up" :measured-again))
                           (eql (reapplied "probe") 2))))
               (pin "a measurement that loads nothing is held, measured once"
                    (let ((calls 0))
                      (and (eq (measure "quiet" (lambda () (incf calls) (funcall probe))) :removed)
                           (= calls 1)
                           (equal (first *measurements*) '("quiet" :held)))))
               (asdf:load-system name :force t)
               (pin "an ASDF rebuild (:force) leaves the removal in place, with no call of the caller's"
                    (and (eq (funcall probe) :removed) (null (undone)) (eql (reapplied "probe") 3)))
               (pin "a plain LOAD then an ASDF load inside one MEASURE is logged and VOID, never held"
                    ;; internal record of 2026-12-08: the plain LOAD undid it, the ASDF load's :AFTER method
                    ;; mended it before MEASURE asked, and it read held
                    (let ((mark *undoings*))
                      (and (handler-case
                               (progn (measure "load-then-asdf"
                                               (lambda () (load src) (asdf:load-system name :force t)
                                                 (funcall probe)))
                                      nil)
                             (error () t))
                           (equal (first *measurements*) '("load-then-asdf" :void))
                           (find (list :load src) (ldiff *undoings* mark) :key #'third :test #'equal)
                           (eq (funcall probe) :removed))))
               (pin "an undefined removal is refused"
                    (handler-case (progn (apply-removal "no-such-removal") nil) (error () t)))
               (register-removal "unbound" :functions (list (intern "SELF-TEST-UNBOUND" '#:falsify))
                                           :apply (lambda () nil))
               (pin "a removal of a function not defined is refused"
                    (handler-case (progn (apply-removal "unbound") nil) (error () t)))
               (pin "RESTORE-FORMS evaluates a named form from a file's text, edited"
                    (progn (restore-forms (namestring src) '(("DEFUN" "SELF-TEST-PROBE"))
                                          :root dir
                                          :edit (lambda (s) (let ((at (search ":REPAIRED" s)))
                                                              (concatenate 'string (subseq s 0 at) ":EDITED"
                                                                           (subseq s (+ at 9))))))
                           (eq (funcall probe) :edited))))
          (fmakunbound (intern "SELF-TEST-PROBE" '#:falsify))
          (asdf:clear-system name)
          (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))
    (values pass fail)))

(defun check (&key verbose)
  "The gate's `falsify' suite: SELF-TEST. (values PASS FAIL SKIP)."
  (multiple-value-bind (pass fail) (self-test :verbose verbose)
    (values pass fail 0)))

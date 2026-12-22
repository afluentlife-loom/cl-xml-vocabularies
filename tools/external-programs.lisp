;;;; tools/external-programs.lisp — every place the project's Lisp starts an
;;;; external program, found STRUCTURALLY (the code projection, code-query),
;;;; and the gate's guard over them.
;;;;
;;;; A SITE is one call of a program-starting function — RUN-PROGRAM (SB-EXT's,
;;;; UIOP's, the host interface's), UIOP:LAUNCH-PROGRAM, UIOP:RUN-SHELL-COMMAND —
;;;; in a tracked .lisp file. Its PROGRAM is read off the call's first argument:
;;;; "sbcl" when it names SB-EXT:*RUNTIME-PATHNAME*, else the first string literal
;;;; in it (a path's last component: "/bin/sh" is "sh"), else :COMPUTED.
;;;;
;;;; data/harness-platform.sexp declares every site that may stay, each with its
;;;; class — :ESSENTIAL (git; sbcl children; an external oracle that is the
;;;; suite's subject), :ABOUT-THE-SCRIPT (the suite's subject is a shell script),
;;;; :OUTSIDE-THE-GATE (a tool or test the gate never runs) — and the suites that
;;;; are POSIX-only, with why. The guard (CHECK) fails when a site appears that
;;;; is not declared, or a declared site is gone: a new program call outside the
;;;; declared list is a red gate, never a silent dependency on a Unix program.
;;;;
;;;;   (load "tools/external-programs.lisp")
;;;;   (external-programs:census)            ; every site, as plists
;;;;   (external-programs:check)             ; the guard: (values ok problems)
;;;;   (external-programs:write-census-tsv PATH)

(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  ;; the code projection, through the harness's LOAD-WITHOUT-RELOAD (a system
  ;; loaded, none reloaded; internal record of 2026-11-28, decision of 2026-11-28)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/code-dom"))

(defpackage #:external-programs
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/code-dom))
  (:export #:census #:check #:problems #:self-test #:write-census-tsv #:declared-sites #:posix-only-suites
           #:*roots* #:*excluded-prefixes* #:+program-starters+))

(in-package #:external-programs)

(defvar *root*
  (asdf:system-source-directory "cl-xml-vocabularies")
  "The repository whose tracked files are read.")

(defparameter *excluded-prefixes*
  '("docs/investigations/" "experiments/")
  "Tracked .lisp files under these are a record's one-shot instruments or
   experiments, kept as written: not the project's code, never in the census.")

(defparameter +program-starters+
  '("RUN-PROGRAM" "LAUNCH-PROGRAM" "RUN-SHELL-COMMAND")
  "The call names that start a program (any package: SB-EXT, UIOP, the host
   interface's re-export). A DEFUN of one of these names is not a call.")

(defun tracked-lisp-files (&optional (root *root*))
  "Every tracked .lisp file under ROOT, relative, less *EXCLUDED-PREFIXES*.
   git is the census's one program: the tracked set is git's answer."
  (remove-if (lambda (rel) (some (lambda (p) (eql 0 (search p rel))) *excluded-prefixes*))
             (uiop:run-program (list "git" "-C" (uiop:native-namestring root) "ls-files" "--" "*.lisp")
                               :output :lines)))

(defun %line-of (octets byte)
  "1-based line of BYTE in OCTETS."
  (1+ (count 10 octets :end (min byte (length octets)))))

(defun %top-level-form (node)
  "The top-level form holding NODE (the ancestor whose parent is the file)."
  (loop for n = node then parent
        for parent = (dom:node-parent n)
        while parent
        when (equal (dom:node-tag parent) "file") return n))

(defun %form-label (form)
  "FORM's head and name, \"defun FOO\", or its head alone."
  (let ((name (cdr (assoc "name" (dom:node-attributes-alist form) :test #'string=)))
        (head (dom:node-tag form)))
    (if name (format nil "~a ~(~a~)" head name) head)))

(defun %program-of (argument-text)
  "The program a call's first argument names (see the file header): the first
   element of an argv built by LIST, LIST*, CONS, APPEND of a LIST or of a
   quoted list, or a quoted list — or the argument itself — when that element
   is a string literal (\"/bin/sh\" is \"sh\"; a command line in one string,
   \"command -v perl\", its first word) or names SB-EXT:*RUNTIME-PATHNAME*
   (\"sbcl\"); else :COMPUTED."
  (when (null argument-text) (return-from %program-of :computed))
  (let ((text (string-left-trim '(#\Space #\Tab #\Newline) argument-text)))
    ;; peel the argv builders off the front, innermost last
    (loop for prefix = (find-if (lambda (p) (eql 0 (search p (string-downcase text))))
                                '("(append (list* " "(append (list " "(append '(" "(list* " "(list " "(cons " "'("))
          while prefix
          do (setf text (string-left-trim '(#\Space #\Tab #\Newline) (subseq text (length prefix)))))
    (cond ((and (plusp (length text)) (char= (char text 0) #\"))
           (let* ((literal (subseq text 1 (position #\" text :start 1)))
                  (slash (position #\/ literal :from-end t))
                  (word (subseq literal (if slash (1+ slash) 0))))
             (subseq word 0 (or (position #\Space word) (length word)))))
          ((let ((head (subseq text 0 (or (position-if (lambda (c) (member c '(#\Space #\) #\Newline))) text)
                                          (length text)))))
             (search "runtime-pathname" (string-downcase head)))
           "sbcl")
          ((search "(namestring sb-ext:*runtime-pathname*)" (string-downcase text)) "sbcl")
          (t :computed))))

(defun %first-parameter (defun-node)
  "The first parameter's name (lower case) of the DEFUN at DEFUN-NODE, a
   &REST one's when the lambda list begins with &REST; NIL when it has none."
  (let* ((text (dom:source-text defun-node))
         (open (position #\( text :start 1))
         (close (and open (position #\) text :start open)))
         (tokens (and open close
                      (remove "" (uiop:split-string (substitute #\Space #\( (subseq text (1+ open) close))
                                                    :separator '(#\Space #\Newline #\Tab))
                              :test #'string=))))
    (let ((first (find-if-not (lambda (tok) (member tok '("&rest" "&optional" "&key") :test #'string-equal))
                              tokens)))
      (and first (string-downcase first)))))

(defun %argv-head-p (argument-text parameter)
  "True when the argv ARGUMENT-TEXT builds begins with PARAMETER: the argument
   is PARAMETER itself (an argv passed whole), or its first element is."
  (let ((text (string-downcase (string-left-trim '(#\Space #\Tab #\Newline) (or argument-text "")))))
    (loop for prefix = (find-if (lambda (p) (eql 0 (search p text)))
                                '("(append (list* " "(append (list " "(list* " "(list " "(cons "))
          while prefix
          do (setf text (string-left-trim '(#\Space #\Tab #\Newline) (subseq text (length prefix)))))
    (let ((head (subseq text 0 (or (position-if (lambda (c) (member c '(#\Space #\) #\Newline))) text)
                                   (length text)))))
      (string= head parameter))))

(defun file-sites (rel &optional (root *root*))
  "The sites of one tracked file REL: each call of a program starter, and
   each call of a WRAPPER of one with a string literal first — a top-level
   DEFUN of this file whose own starter call's program is :COMPUTED from one of
   its parameters (TYPING-KERNEL-CHECK's %RUN \"/usr/bin/which\", say), or is
   sh given -c and a parameter (CORPUS-CACHE's %SH \"rm -rf …\", whose program
   is the command's first word). A wrapper site's :VIA names the wrapper."
  (let* ((path (merge-pathnames rel root))
         (octets (with-open-file (in path :element-type '(unsigned-byte 8))
                   (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                     (read-sequence v in) v)))
         (doc (handler-case (dom:file-to-dom (namestring path))
                (error (e) (return-from file-sites
                             (list (list :file rel :form "(file does not read)" :line 0
                                         :program :unreadable :text (princ-to-string e)))))))
         (wrappers '())
         (sites
           (loop for call in (dom:code-query doc (format nil "//call[~{@name='~a'~^ or ~}]" +program-starters+))
                 for arguments = (dom:node-children call)
                 for first-text = (and arguments (ignore-errors (dom:source-text (first arguments))))
                 for program = (%program-of first-text)
                 for top = (%top-level-form call)
                 for span = (dom:node-byte-span call)
                 for text = (substitute #\Space #\Newline (dom:source-text call))
                 do (when (and (equal (dom:node-tag top) "defun")
                               (let ((parameter (%first-parameter top)))
                                 (and parameter
                                      (or (and (eq program :computed)
                                               (%argv-head-p first-text parameter))
                                          (and (equal program "sh") (search "\"-c\"" text)
                                               (search parameter (string-downcase text)))))))
                      (let ((name (cdr (assoc "name" (dom:node-attributes-alist top) :test #'string=))))
                        (when name (pushnew (cons name program) wrappers :test #'equal :key #'car))))
                 collect (list :file rel
                               :form (%form-label top)
                               :line (%line-of octets (car span))
                               :program program
                               :text (subseq text 0 (min 160 (length text)))))))
    (append
     sites
     (loop for (name . kind) in wrappers
           nconc (loop for call in (dom:code-query doc (format nil "//call[@name='~a']" name))
                       for arguments = (dom:node-children call)
                       for first = (first arguments)
                       for first-text = (and first (ignore-errors (dom:source-text first)))
                       for literal = (and first-text (plusp (length first-text))
                                          (or (char= (char first-text 0) #\")
                                              ;; (format nil "rm -f ~a" …): the control string
                                              (eql 0 (search "(format nil \"" first-text))))
                       for span = (dom:node-byte-span call)
                       when (and literal (not (eq (%top-level-form call) nil)))
                         collect (let* ((start (position #\" first-text))
                                        (string (subseq first-text (1+ start) (position #\" first-text :start (1+ start))))
                                        (word (string-left-trim "/" (subseq string 0 (or (position #\Space string) (length string)))))
                                        (slash (position #\/ word :from-end t)))
                                   (list :file rel
                                         :form (%form-label (%top-level-form call))
                                         :line (%line-of octets (car span))
                                         :program (subseq word (if slash (1+ slash) 0))
                                         :via (format nil "~(~a~)~@[ (sh -c)~]" name (equal kind "sh"))
                                         :text (let ((s (substitute #\Space #\Newline (dom:source-text call))))
                                                 (subseq s 0 (min 160 (length s)))))))))))

(defun census (&key (root *root*))
  "Every site in the tracked .lisp files of ROOT, in file order."
  (loop for rel in (tracked-lisp-files root) nconc (file-sites rel root)))

(defun %data (&optional (root *root*))
  (with-open-file (in (merge-pathnames "data/harness-platform.sexp" root))
    (let ((*read-eval* nil)) (read in))))

(defun declared-sites (&optional (root *root*))
  "data/harness-platform.sexp's :SITES: (FILE FORM PROGRAM CLASS REASON) each."
  (getf (%data root) :sites))

(defun posix-only-suites (&optional (root *root*))
  "data/harness-platform.sexp's :POSIX-ONLY suites: (LABEL REASON [:cells WHICH]) each."
  (getf (%data root) :posix-only))

(defun %key (file form program)
  (format nil "~a|~a|~a" file form program))

(defun problems (sites declarations posix-only labels)
  "The guard's judgement, pure: SITES (CENSUS's plists) against DECLARATIONS
   (DECLARED-SITES'), and POSIX-ONLY (POSIX-ONLY-SUITES') against the gate's
   LABELS. Every site must be declared, by file, top-level form and program,
   with as many sites as declared; every declared site must still be there;
   :INCIDENTAL, or any class not listed, is not one a declaration may take;
   every POSIX-only entry names a gate label and gives its reason. Answers the
   problems, strings, sorted."
  (let ((found (make-hash-table :test #'equal))
        (declared (make-hash-table :test #'equal))
        (problems '()))
    (dolist (s sites)
      (incf (gethash (%key (getf s :file) (getf s :form) (getf s :program)) found 0)))
    (dolist (d declarations)
      (destructuring-bind (file form program class reason &key (count 1)) d
        (declare (ignore reason))
        (unless (member class '(:essential :about-the-script :outside-the-gate :engine :exception))
          (push (format nil "~a ~a: class ~s is not one a site may keep" file form class) problems))
        (incf (gethash (%key file form program) declared 0) count)))
    (maphash (lambda (k n)
               (let ((d (gethash k declared 0)))
                 (when (> n d)
                   (push (format nil "UNDECLARED: ~d site(s) ~a (declared ~d) — run it from Lisp, or declare it in data/harness-platform.sexp with its class and why"
                                 n k d)
                         problems))))
             found)
    (maphash (lambda (k d)
               (let ((n (gethash k found 0)))
                 (when (< n d)
                   (push (format nil "STALE: ~a declared ~d, found ~d — remove the declaration" k d n)
                         problems))))
             declared)
    (dolist (entry posix-only)
      (destructuring-bind (label reason &key cells) entry
        (declare (ignore cells))
        (unless (member label labels :test #'string=)
          (push (format nil "POSIX-ONLY ~s is no gate label (data/gate-shards.sexp)" label) problems))
        (unless (and (stringp reason) (plusp (length reason)))
          (push (format nil "POSIX-ONLY ~s gives no reason" label) problems))))
    (sort problems #'string<)))

(defun self-test ()
  "PROBLEMS proving itself on planted inputs, as (LABEL OK) cells: a planted
   site of a Unix program no declaration names is refused, naming it; a
   declaration whose site is gone is refused as stale; a declaration of class
   :INCIDENTAL is refused; a second site where one is declared is refused; a
   POSIX-only entry that is no gate label, or gives no reason, is refused; the
   planted site declared, nothing is refused."
  (let* ((site (list :file "tools/planted.lisp" :form "defun planted" :program "rm"))
         (declaration (list "tools/planted.lisp" "defun planted" "rm" :essential "planted"))
         (labels '("planted-suite")))
    (flet ((refused (needle problems) (and (some (lambda (p) (search needle p)) problems) t)))
      (list
       (list "a site no declaration names is refused, named"
             (refused "UNDECLARED: 1 site(s) tools/planted.lisp|defun planted|rm" (problems (list site) '() '() labels)))
       (list "a declaration whose site is gone is refused as stale"
             (refused "STALE: tools/planted.lisp|defun planted|rm" (problems '() (list declaration) '() labels)))
       (list "a declaration of class :INCIDENTAL is refused"
             (refused "class :INCIDENTAL" (problems (list site) (list (list "tools/planted.lisp" "defun planted" "rm" :incidental "x")) '() labels)))
       (list "two sites where one is declared: the second is refused"
             (refused "UNDECLARED: 2 site(s)" (problems (list site site) (list declaration) '() labels)))
       (list "a POSIX-only entry that is no gate label is refused"
             (refused "is no gate label" (problems '() '() '(("no-such-suite" "why")) labels)))
       (list "a POSIX-only entry with no reason is refused"
             (refused "gives no reason" (problems '() '() '(("planted-suite" "")) labels)))
       (list "the planted site declared: nothing refused"
             (null (problems (list site) (list declaration) '(("planted-suite" "why")) labels)))))))

(defun check (&key (root *root*) (stream *standard-output*))
  "The guard, as the gate runs it (suite external-programs): SELF-TEST's cells,
   then PROBLEMS over ROOT's census, declarations and POSIX-only list against
   data/gate-shards.sexp's labels (and the land-time shard's, \"land\").
   Each problem and each failing self-test cell printed to STREAM. Answers
   (values OK PROBLEMS PASSED-CELLS)."
  (let* ((cells (self-test))
         (failed-cells (remove-if #'second cells))
         (labels (with-open-file (in (merge-pathnames "data/gate-shards.sexp" root))
                   (let ((*read-eval* nil))
                     (cons "land" (loop for (nil . ls) in (getf (read in) :blocks) append ls)))))
         (problems (append (mapcar (lambda (c) (format nil "SELF-TEST: ~a — not so" (first c))) failed-cells)
                           (problems (census :root root) (declared-sites root) (posix-only-suites root) labels))))
    (dolist (p problems) (format stream "~&  ~a~%" p))
    (values (null problems) problems (- (length cells) (length failed-cells)))))

(defun write-census-tsv (path &key (root *root*))
  "The census as a TSV at PATH: file, line, form, program, class (from the
   declarations; `incidental' when undeclared), text."
  (let ((classes (make-hash-table :test #'equal)))
    (dolist (d (declared-sites root))
      (setf (gethash (%key (first d) (second d) (third d)) classes) (fourth d)))
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "file~cline~cform~cprogram~cclass~ctext~%" #\Tab #\Tab #\Tab #\Tab #\Tab)
      (dolist (s (census :root root))
        (format out "~a~c~d~c~a~c~(~a~)~c~(~a~)~c~a~%"
                (getf s :file) #\Tab (getf s :line) #\Tab (getf s :form) #\Tab (getf s :program) #\Tab
                (or (gethash (%key (getf s :file) (getf s :form) (getf s :program)) classes) "incidental")
                #\Tab (substitute #\Space #\Tab (getf s :text)))))
    path))

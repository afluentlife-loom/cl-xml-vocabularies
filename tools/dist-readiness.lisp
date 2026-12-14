;;;; tools/dist-readiness.lisp — what a Quicklisp-format dist built from this
;;;; repository indexes, held by the dependency-pins label (internal record of 2026-12-02,
;;;; decision of 2026-12-02).
;;;;
;;;; WHY. Ultralisp builds its dist from the repository itself (Quicklisp
;;;; proper, later, from a request). Its check does not compile a system: it
;;;; reads every .asd at any depth, sorted by file name, in ONE image, each
;;;; with ASDF's registry rebound to asdf and uiop alone, and indexes as the
;;;; file's the systems that load registered whose primary name is the file's
;;;; name (quickdist's FIND-SYSTEM-FILES and GET-SYSTEMS, at the commit
;;;; ultralisp pins, 25e59421; a root .distignore's regexes, searched in each
;;;; .asd's path relative to the root, keep files out). An error anywhere
;;;; fails the whole check. Until internal record of 2026-12-02 cl-xml-vocabularies.asd read the
;;;; two tier files as it was read, so the index offered the 35 tier systems
;;;; — the test suites, the gate's instruments, the lwcells contrib — beside
;;;; the user surface; the tier files are now read on demand (the .asd's
;;;; search function) and the index sees each file's own systems only.
;;;;
;;;; INDEX reproduces the check over a tree; CELLS are the label's: planted
;;;; trees first (an eager tier is attributed to its primary, a tier nothing
;;;; reads is not, .distignore keeps a file out, a system without :AUTHOR is
;;;; named), then this tree — the check passes, every .asd is attributed
;;;; exactly the systems its own text defines, every attributed system has
;;;; :AUTHOR, :DESCRIPTION and :LICENSE (Quicklisp asks all three), and a tier
;;;; system is found by name from an empty registry, the way the gate and a
;;;; user ask for one. docs/dist-readiness.md is the checklist built on it.
;;;;
;;;; THE WALK (internal record of 2026-12-02, decision of 2026-12-02). Quicklisp's client (2021-02-13,
;;;; COMPUTE-LOAD-STRATEGY in its setup.lisp) follows the index's dependencies
;;;; with no visited set, stopping only at systems ASDF finds: with nothing of
;;;; ours installed it makes one call per PATH, and /impl was 20.3 million.
;;;; The trunk rule (cl-xml-vocabularies.asd) keeps the paths few: the index
;;;; drops a (:require NAME) dependency, which ASDF reads as the edge it is.
;;;; WALK-COUNT is that recursion over an index; the third-party part of the
;;;; index is data/dist-walk.sexp (MAKE-WALK-DATA, from the dists' systems.txt
;;;; files). Three cells hold each indexed system: its walk is under
;;;; *WALK-BOUND* (dist-walk), meets only names some dist has
;;;; (dist-walk-known), and meets every third-party system its load needs, so
;;;; the client installs them (dist-walk-externals).
;;;;
;;;; THE CONTRIB (internal record of 2026-12-03, decision of 2026-12-03). The four systems of
;;;; cl-xml-vocabularies-contrib.asd are named cl-xml-vocabularies-contrib/X,
;;;; so the index attributes them to their file (until then, named
;;;; cl-xml-vocabularies/X, they were dropped). Every file's systems are now
;;;; held indexed, the tools tier alone excepted (*UNINDEXED-FILES*); every
;;;; file that contributes a system has one named as the file, since
;;;; Quicklisp's client installs a release by that name for each .asd it
;;;; lists (FILES-WITHOUT-PRIMARY; the contrib file's primary system); and
;;;; CONTRIB-CELLS hold what each contrib :description says of lwcells
;;;; (GPLv3+), README's naming of them, and that each is found by name
;;;; through its own file.
;;;;
;;;;   (load "tools/dist-readiness.lisp")
;;;;   (cl-xml-vocabularies/dist-readiness:index)   ; this tree, as Ultralisp sees it

(defpackage #:cl-xml-vocabularies/dist-readiness
  (:use #:cl)
  (:export #:index #:system-files #:get-systems #:defsystem-names
           #:walk-count #:walk-problems #:walk-cells #:make-walk-data
           #:planted-cells #:tree-cells #:cells
           #:asd-systems #:lwcells-reach #:contrib-cells #:planted-contrib-cells
           #:files-without-primary))

(in-package #:cl-xml-vocabularies/dist-readiness)

(defun root ()
  "The tree being gated: the directory of the cl-xml-vocabularies system ASDF knows."
  (asdf:system-source-directory "cl-xml-vocabularies"))

(defun distignore-predicate (root)
  "quickdist's MAKE-DISTIGNORE-PREDICATE: ROOT/.distignore's non-blank lines,
   each a regex SEARCHED (unanchored) in an .asd's path relative to ROOT. No
   file: nothing is ignored."
  (let ((file (probe-file (merge-pathnames ".distignore" root))))
    (if (null file)
        (constantly nil)
        (let ((regexes (loop for line in (uiop:read-file-lines file)
                             for trimmed = (string-trim '(#\Tab #\Space #\Newline #\Return) line)
                             unless (string= trimmed "")
                               collect trimmed)))
          (lambda (relative)
            (loop for r in regexes
                    thereis (uiop:symbol-call :cl-ppcre :scan r relative)))))))

(defun %asd-paths (root)
  "Every .asd under ROOT, relative to it: git's tracked files in a checkout
   (what a clone carries), else a walk of the plain tree that skips .git."
  (if (probe-file (merge-pathnames ".git" root))
      (remove "" (uiop:split-string
                  (uiop:run-program (list "git" "-C" (uiop:native-namestring root)
                                          "ls-files" "-z" "--" "*.asd")
                                    :output :string)
                  :separator (string (code-char 0)))
              :test #'string=)
      (let ((out '()))
        (labels ((walk (dir)
                   (dolist (f (uiop:directory-files dir "*.asd"))
                     (push (enough-namestring f root) out))
                   (dolist (d (uiop:subdirectories dir))
                     (unless (equal (car (last (pathname-directory d))) ".git")
                       (walk d)))))
          (walk root))
        out)))

(defun system-files (root)
  "quickdist's FIND-SYSTEM-FILES over ROOT: (values KEPT IGNORED), relative
   paths; KEPT sorted as quickdist sorts them, by file name alone."
  (let ((ignored-p (distignore-predicate root))
        (kept '()) (ignored '()))
    (dolist (p (%asd-paths root))
      (if (funcall ignored-p p) (push p ignored) (push p kept)))
    (values (sort kept #'string< :key #'pathname-name)
            (sort ignored #'string<))))

(defun %metadata-missing (system)
  "Which of :AUTHOR, :DESCRIPTION and :LICENSE SYSTEM lacks."
  (loop for (key reader) in '((:author asdf:system-author)
                              (:description asdf:system-description)
                              (:license asdf:system-license))
        unless (funcall reader system)
          collect key))

(defun edges (system)
  "SYSTEM's own :depends-on as (NAME KIND) each, in order: KIND :PLAIN, which
   a dist's index keeps, or :REQUIRE, a (:require NAME), which it drops and
   ASDF reads as the system NAME when there is one. A :version or :feature
   entry is the entry inside it."
  (labels ((edge (d)
             (cond ((and (consp d) (eq (first d) :version)) (edge (second d)))
                   ((and (consp d) (eq (first d) :feature)) (edge (third d)))
                   ((and (consp d) (eq (first d) :require))
                    (list (asdf:coerce-name (second d)) :require))
                   (t (list (asdf:coerce-name d) :plain)))))
    (mapcar #'edge (asdf:system-depends-on system))))

(defun get-systems (asd)
  "quickdist's GET-SYSTEMS: ASD loaded with ASDF's registry rebound to asdf
   and uiop alone. (values ATTRIBUTED OTHERS EDGES): ATTRIBUTED the systems
   that load registered whose primary name is ASD's file name, each (NAME
   MISSING-METADATA); OTHERS the names it registered and did not attribute;
   EDGES every one of them, (NAME . EDGES)."
  (let* ((outer asdf/system-registry:*registered-systems*)
         (asdf/system-registry:*registered-systems* (make-hash-table :test 'equal))
         (file-name (pathname-name asd)))
    (dolist (k '("asdf" "uiop"))
      (setf (gethash k asdf/system-registry:*registered-systems*) (gethash k outer)))
    (handler-bind ((asdf:system-out-of-date
                     (lambda (c) (declare (ignore c)) (invoke-restart 'continue)))
                   ;; the .asd's own functions redefined: noise, not a finding
                   (style-warning #'muffle-warning))
      (asdf:load-asd asd))
    (loop for name in (asdf:registered-systems)
          unless (member name '("asdf" "uiop") :test #'string-equal)
            if (string-equal (asdf:primary-system-name name) file-name)
              collect (list name (%metadata-missing (asdf:registered-system name))) into attributed
            else collect name into others
          collect (cons name (edges (asdf:registered-system name))) into all
          finally (return (values (sort attributed #'string< :key #'first)
                                  (sort others #'string<)
                                  (sort all #'string< :key #'first))))))

(defun index (&optional (root (root)))
  "Ultralisp's check of ROOT: (values FILES IGNORED ERROR), FILES a list of
   (PATH ATTRIBUTED OTHERS EDGES) in the order quickdist reads them; an error
   anywhere is the whole check failing (FILES NIL, ERROR the condition)."
  (multiple-value-bind (files ignored) (system-files root)
    (handler-case
        (values (loop for f in files
                      collect (multiple-value-bind (attributed others edges)
                                  (get-systems (merge-pathnames f root))
                                (list f attributed others edges)))
                ignored nil)
      (error (c) (values nil ignored c)))))

(defun defsystem-names (asd)
  "The systems ASD's own text defines: its DEFSYSTEM forms READ, not
   evaluated, in ASDF-USER (*LOAD-TRUENAME* bound for its #. forms)."
  (with-open-file (in asd :external-format :utf-8)
    (let ((*package* (find-package :asdf-user))
          (*load-truename* (truename asd))
          (*read-eval* t))
      (loop for form = (read in nil in) until (eq form in)
            when (and (consp form) (symbolp (first form))
                      (string= (symbol-name (first form)) "DEFSYSTEM"))
              collect (asdf:coerce-name (second form))))))

;;; The client's walk (internal record of 2026-12-02).

(defparameter *walk-bound* 100000
  "The calls a walk must stay under: about eleven seconds of the client
   (8,800 calls a second, measured on a 24-core x86-64 Linux host).")

(defun walk-data-file (&optional (root (root)))
  "The third-party part of the index: data/dist-walk.sexp under ROOT."
  (merge-pathnames "data/dist-walk.sexp" root))

(defun read-walk-data (file)
  "FILE's plist: :DISTS, (NAME VERSION) each, in preference order; :FOUND, the
   names ASDF finds in a bare image; :SYSTEMS, (NAME DEPENDENCY...) each, as
   the first of :DISTS that has NAME indexes it."
  (with-open-file (in file :external-format :utf-8)
    (let ((*read-eval* nil)) (read in))))

(defun walk-count (name dependencies)
  "The calls COMPUTE-LOAD-STRATEGY's recursion makes for NAME with nothing
   installed: one, and those of each name DEPENDENCIES (a function of a name)
   gives, every path counted. NIL if the dependencies go round: the client
   would not return."
  (let ((memo (make-hash-table :test 'equal)))
    (labels ((calls (n)
               (let ((v (gethash n memo)))
                 (cond ((eq v :open) (return-from walk-count nil))
                       (v v)
                       (t (setf (gethash n memo) :open)
                          (setf (gethash n memo)
                                (1+ (loop for d in (funcall dependencies n) sum (calls d)))))))))
      (calls name))))

(defun %reach (name dependencies)
  "The names reached from NAME, NAME included, as a hash table."
  (let ((seen (make-hash-table :test 'equal)))
    (labels ((walk (n)
               (unless (gethash n seen)
                 (setf (gethash n seen) t)
                 (mapc #'walk (funcall dependencies n)))))
      (walk name))
    seen))

(defun walk-problems (files data &key (bound *walk-bound*))
  "The walk of every system FILES (INDEX's) attributes, over FILES and DATA
   (READ-WALK-DATA's): (values COUNTS OVER UNKNOWN UNSEEN). COUNTS (NAME
   CALLS), the greatest first; OVER those not under BOUND; UNKNOWN (NAME
   DEPENDENCY), a name the walk meets that no dist has and ASDF does not find
   (the client signals SYSTEM-NOT-FOUND); UNSEEN (NAME EXTERNAL), a
   third-party system NAME's load needs, through whatever edges ASDF follows,
   that the walk never meets (the client would not install it)."
  (let ((own (make-hash-table :test 'equal)) (indexed (make-hash-table :test 'equal))
        (third (make-hash-table :test 'equal)) (found (getf data :found)))
    (loop for (nil attributed nil edges) in files
          do (loop for (name) in attributed do (setf (gethash name indexed) t))
             (loop for (name . es) in edges do (setf (gethash name own) es)))
    (loop for (name . deps) in (getf data :systems) do (setf (gethash name third) deps))
    (flet ((ours-p (n) (nth-value 1 (gethash n own)))
           (found-p (n) (member n found :test #'string=)))
      (flet ((index-dependencies (n)
               (cond ((found-p n) '())
                     ((gethash n indexed)
                      (loop for (d kind) in (gethash n own) when (eq kind :plain) collect d))
                     (t (gethash n third))))
             (load-dependencies (n)
               (if (ours-p n) (remove-if-not #'ours-p (mapcar #'first (gethash n own))) '())))
        (let ((counts '()) (unknown '()) (unseen '()))
          (loop for name being the hash-keys of indexed
                for met = (%reach name #'index-dependencies)
                do (push (list name (walk-count name #'index-dependencies)) counts)
                   (loop for n being the hash-keys of met
                         unless (or (found-p n) (gethash n indexed) (nth-value 1 (gethash n third)))
                           do (push (list name n) unknown))
                   (loop for n being the hash-keys of (%reach name #'load-dependencies)
                         do (loop for (d kind) in (gethash n own)
                                  unless (or (eq kind :require) (ours-p d) (found-p d) (gethash d met))
                                    do (pushnew (list name d) unseen :test #'equal))))
          (flet ((by-name (l) (sort l #'string< :key (lambda (e) (format nil "~{~a~^ ~}" e)))))
            (setf counts (sort (by-name counts) #'> :key (lambda (e) (or (second e) most-positive-fixnum))))
            (values counts
                    (remove-if (lambda (e) (and (second e) (< (second e) bound))) counts)
                    (by-name unknown) (by-name unseen))))))))

(defun walk-cells (files data &key (bound *walk-bound*))
  "WALK-PROBLEMS as cells, (KEY VERDICT MESSAGE) each."
  (multiple-value-bind (counts over unknown unseen) (walk-problems files data :bound bound)
    (list (list "dist-walk" (if over :fail :pass)
                (if over
                    (format nil "the client's walk is not under ~:d calls for ~d of ~d indexed systems: ~{~{~a ~:[(the dependencies go round)~;~:*~:d~]~}~^, ~} — write their in-project dependencies but one (:require ...), the trunk rule in cl-xml-vocabularies.asd"
                            bound (length over) (length counts) over)
                    (format nil "the client's walk: ~d indexed systems under ~:d calls, the greatest ~{~a ~:d~} (~{~{~a ~a~}~^, ~})"
                            (length counts) bound (first counts) (getf data :dists))))
          (list "dist-walk-known" (if unknown :fail :pass)
                (format nil "every name the walk meets is indexed~@[ — not so (a tier system must be (:require ...); a new library needs data/dist-walk.sexp made again, MAKE-WALK-DATA): ~{~{~a meets ~a~}~^, ~}~]"
                        unknown))
          (list "dist-walk-externals" (if unseen :fail :pass)
                (format nil "every third-party system a load needs is met by its walk~@[ — not so, the client would not install it: ~{~{~a needs ~a~}~^, ~}~]"
                        unseen)))))

(defun make-walk-data (dists &key (root (root)) (file (walk-data-file root)))
  "Write FILE from DISTS, (NAME VERSION SYSTEMS.TXT) each in preference
   order: the index lines of every third-party system this tree's indexed
   systems and the tiers reach, each from the first dist that has it. A name
   no dist has and ASDF does not find is an error."
  (let ((lines (make-hash-table :test 'equal)) (names '()) (reached '())
        (found '("asdf" "uiop")))
    (loop for (nil nil text) in dists
          do (with-open-file (in text :external-format :utf-8)
               (loop for line = (read-line in nil) while line
                     for (nil nil name . deps) = (remove "" (uiop:split-string line) :test #'string=)
                     unless (or (eql 0 (position #\# line)) (null name) (nth-value 1 (gethash name lines)))
                       do (setf (gethash name lines) deps))))
    (let ((files (index root)) (own (make-hash-table :test 'equal)) (entered '()))
      (loop for (nil nil nil edges) in files
            do (loop for (name . es) in edges do (setf (gethash name own) es)))
      (labels ((third-party (n)
                 (unless (or (member n found :test #'string=) (member n reached :test #'string=))
                   (push n reached)
                   (multiple-value-bind (deps known) (gethash n lines)
                     (unless known (error "no dist of ~s indexes ~a" (mapcar #'first dists) n))
                     (push (cons n deps) names)
                     (mapc #'third-party deps))))
               (enter (n)
                 (unless (member n entered :test #'string=)
                   (push n entered)
                   (loop for (d kind) in (gethash n own)
                         do (cond ((nth-value 1 (gethash d own)) (enter d))
                                  ((eq kind :plain) (third-party d)))))))
        (loop for (nil attributed) in files
              do (loop for (name) in attributed do (enter name)))))
    (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
      (format out ";;;; data/dist-walk.sexp — the third-party part of the index Quicklisp's client~%~
                   ;;;; walks (internal record of 2026-12-02): what tools/dist-readiness.lisp's walk cells read.~%~
                   ;;;; Written by MAKE-WALK-DATA there, from the systems.txt of the dists named.~%~
                   (:dists (~{(~{~s ~s~})~^ ~})~% :found ~s~% :systems~% (~{~s~^~%  ~}))~%"
              (mapcar (lambda (d) (list (first d) (second d))) dists) found
              (sort names #'string< :key #'first)))
    (length names)))

(defun %plant (dir files)
  "Write FILES, (RELATIVE-PATH . TEXT) each, under DIR."
  (loop for (path . text) in files
        for file = (merge-pathnames path dir)
        do (ensure-directories-exist file)
           (with-open-file (out file :direction :output :if-exists :supersede)
             (write-string text out))))

(defun planted-walk-cells ()
  "The walk on planted .asd files, (KEY VERDICT MESSAGE) each: a deep chain of
   plain edges (each system on the two before it) goes over the bound and is
   named; the same chain with one of each two (:require ...) does not, and
   ASDF reads the two spellings as one system; an external only a (:require
   ...) edge leads to is named; so is a plain edge to a name nobody indexes."
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "dist-walk-~d-~d" (get-universal-time) (random 1000000))
                               (uiop:temporary-directory))))
        (meta ":author \"a\" :description \"d\" :license \"MIT\"")
        (data '(:dists (("planted" "1")) :found ("asdf" "uiop")
                :systems (("ext" "leaf") ("leaf") ("other")))))
    (flet ((chain (name require)
             ;; NAME/I on NAME/I-1 and NAME/I-2, NAME/0 being NAME itself
             (flet ((system (i) (if (zerop i) name (format nil "~a/~d" name i))))
               (cons (format nil "~a.asd" name)
                     (with-output-to-string (out)
                       (format out "(asdf:defsystem ~s ~a :depends-on (\"ext\"))~%" name meta)
                       (format out "(asdf:defsystem ~s ~a :depends-on (~s))~%" (system 1) meta name)
                       (loop for i from 2 to 30
                             do (format out "(asdf:defsystem ~s ~a :depends-on (~s ~:[~s~;(:require ~s)~]))~%"
                                        (system i) meta (system (- i 1)) require (system (- i 2))))))))
           (cell (key ok what got) (list key (if ok :pass :fail) (format nil "~a~:[ — got ~s~;~]" what ok got))))
      (unwind-protect
           (progn
             (%plant dir (list (chain "dist-walk-c" nil) (chain "dist-walk-t" t)
                               (cons "dist-walk-u.asd"
                                     (format nil "(asdf:defsystem \"dist-walk-u\" ~a :depends-on (\"other\"))~%~
                                                  (asdf:defsystem \"dist-walk-u/x\" ~a :depends-on ((:require \"dist-walk-u\")))~%~
                                                  (asdf:defsystem \"dist-walk-u/y\" ~a :depends-on (\"nobody\"))~%" meta meta meta))))
             (multiple-value-bind (files ignored error) (index dir)
               (declare (ignore ignored))
               (multiple-value-bind (counts over unknown unseen) (walk-problems files data :bound 100000)
                 (flet ((calls (n) (second (assoc n counts :test #'string=))))
                   (list (cell "dist-walk-planted-deep"
                               (and (null error) over
                                    (equal (first (first over)) "dist-walk-c/30")
                                    (every (lambda (e) (eql 0 (search "dist-walk-c/" (first e)))) over))
                               "a deep chain of plain edges goes over the bound, and is named" (list error over))
                         (cell "dist-walk-planted-trunk"
                               (eql (calls "dist-walk-t/30") 33)
                               "the same chain, one edge of two (:require ...), is walked once" (calls "dist-walk-t/30"))
                         (cell "dist-walk-planted-externals"
                               (equal unseen '(("dist-walk-u/x" "other")))
                               "a third-party system only a (:require ...) edge leads to is named" unseen)
                         (cell "dist-walk-planted-unknown"
                               (equal unknown '(("dist-walk-u/y" "nobody")))
                               "a plain edge to a name nobody indexes is named" unknown)
                         (let* ((outer asdf/system-registry:*registered-systems*)
                                (asdf/system-registry:*registered-systems* (make-hash-table :test 'equal)))
                           (dolist (k '("asdf" "uiop"))
                             (setf (gethash k asdf/system-registry:*registered-systems*) (gethash k outer)))
                           (asdf:load-asd (merge-pathnames "dist-walk-t.asd" dir))
                           (let* ((s (asdf:registered-system "dist-walk-t/3"))
                                  (got (mapcar (lambda (d) (asdf/find-component:resolve-dependency-spec s d))
                                               (asdf:system-depends-on s))))
                             (cell "dist-walk-planted-asdf"
                                   (equal got (list (asdf:registered-system "dist-walk-t/2") (asdf:registered-system "dist-walk-t/1")))
                                   "ASDF reads (:require NAME) as the system NAME" got))))))))
        (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))

(defun files-without-primary (files)
  "The paths of FILES (INDEX's) that contribute a system but none named as
   the file. A dist lists each such .asd in the release, and Quicklisp's
   client installs a release by finding, for each listed .asd, the system
   named as the file (INSTALL of a RELEASE, its dist.lisp, 2021-02-13): one
   without fails the install of the whole release (internal record of 2026-12-03 S2)."
  (loop for (path attributed) in files
        when (and attributed
                  (not (assoc (pathname-name path) attributed :test #'string-equal)))
          collect path))

(defun planted-cells ()
  "The reproduction on a planted tree, (KEY VERDICT MESSAGE) each: a tier
   file its primary .asd reads as it is read is attributed to the primary
   (the base's shape); a tier file nothing reads attributes nothing (the
   repair's); .distignore keeps a file out; a system without :AUTHOR is named."
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "dist-readiness-~d-~d" (get-universal-time) (random 1000000))
                               (uiop:temporary-directory))))
        (meta ":author \"a\" :description \"d\" :license \"MIT\""))
    (unwind-protect
         (progn
           (%plant dir
                   `(("dist-readiness-p.asd"
                      . ,(format nil "(asdf:defsystem \"dist-readiness-p\" ~a)~%~
                                      (asdf:load-asd (merge-pathnames \"dist-readiness-p-tier.asd\" *load-truename*))~%" meta))
                     ("dist-readiness-p-tier.asd"
                      . ,(format nil "(asdf:defsystem \"dist-readiness-p/x\" :description \"d\" :license \"MIT\"~%  ~
                                      :source-file #.(merge-pathnames \"dist-readiness-p.asd\" *load-truename*))~%"))
                     ("dist-readiness-q.asd"
                      . ,(format nil "(asdf:defsystem \"dist-readiness-q\" ~a)~%" meta))
                     ("dist-readiness-q-tier.asd"
                      . ,(format nil "(asdf:defsystem \"dist-readiness-q/x\" ~a~%  ~
                                      :source-file #.(merge-pathnames \"dist-readiness-q.asd\" *load-truename*))~%" meta))
                     ("dist-readiness-r.asd"
                      . ,(format nil "(asdf:defsystem \"dist-readiness-r/x\" ~a)~%" meta))
                     ("sub/dist-readiness-s.asd"
                      . ,(format nil "(asdf:defsystem \"dist-readiness-s\" ~a)~%" meta))
                     (".distignore" . ,(format nil "~%^sub/~%"))))
           (multiple-value-bind (files ignored error) (index dir)
             (flet ((names (path) (mapcar #'first (second (assoc path files :test #'string=))))
                    (cell (key ok what) (list key (if ok :pass :fail)
                                              (if ok what (format nil "~a — the index read ~s ~s ~a" what files ignored error)))))
               (list (cell "dist-planted-eager"
                           (equal (names "dist-readiness-p.asd") '("dist-readiness-p" "dist-readiness-p/x"))
                           "a tier file read as its primary .asd is read is indexed as the primary's")
                     (cell "dist-planted-on-demand"
                           (and (equal (names "dist-readiness-q.asd") '("dist-readiness-q"))
                                (null (names "dist-readiness-q-tier.asd"))
                                (equal (third (assoc "dist-readiness-q-tier.asd" files :test #'string=))
                                       '("dist-readiness-q/x")))
                           "a tier file nothing reads is indexed as nobody's: its systems' primary name is not its file name")
                     (cell "dist-planted-distignore"
                           (and (equal ignored '("sub/dist-readiness-s.asd"))
                                (null (assoc "sub/dist-readiness-s.asd" files :test #'string=)))
                           ".distignore's regex keeps a file out of the index")
                     (cell "dist-planted-primary"
                           (equal (files-without-primary files) '("dist-readiness-r.asd"))
                           "a file contributing systems but none named as the file is named")
                     (cell "dist-planted-metadata"
                           (equal (second (assoc "dist-readiness-p.asd" files :test #'string=))
                                  '(("dist-readiness-p" nil) ("dist-readiness-p/x" (:author))))
                           "a system without :author is named")))))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defun by-name-cell (&optional (name "cl-xml-vocabularies/test") (key "dist-by-name") file)
  "NAME asked for by name from an empty registry (asdf and uiop alone), as a
   fresh image or a dist's client asks: (KEY VERDICT MESSAGE). A tier system
   is found only if cl-xml-vocabularies.asd reads the tier files when the
   name is asked for. FILE, when given, is the .asd's file name NAME must be
   defined for: a contrib system (internal record of 2026-12-03) is found through its own file,
   cl-xml-vocabularies-contrib.asd, and names no other as its source file."
  (let* ((outer asdf/system-registry:*registered-systems*)
         (asdf/system-registry:*registered-systems* (make-hash-table :test 'equal)))
    (dolist (k '("asdf" "uiop"))
      (setf (gethash k asdf/system-registry:*registered-systems*) (gethash k outer)))
    (let* ((found (handler-bind ((style-warning #'muffle-warning))
                    (handler-case (asdf:find-system name nil)
                      (error (c) (format nil "~a" c)))))
           (source (and (typep found 'asdf:system) (file-namestring (asdf:system-source-file found))))
           (ok (and source (or (null file) (string= source file)))))
      (list key
            (if ok :pass :fail)
            (cond ((null source)
                   (format nil "~a is NOT found by name from an empty registry: ~a" name found))
                  (ok (format nil "~a is found by name from an empty registry (defined for ~a)" name source))
                  (t (format nil "~a is found by name from an empty registry but defined for ~a, not ~a"
                             name source file)))))))

;;; The contrib file (internal record of 2026-12-03, decision of 2026-12-03). Its systems are indexed: they
;;; are named cl-xml-vocabularies-contrib/X, the primary name the index
;;; attributes to cl-xml-vocabularies-contrib.asd. The tools tier alone is
;;; meant to stay out of the index (internal record of 2026-12-02); a system any other .asd
;;; defines and the index drops is a finding.

(defparameter *unindexed-files* '("cl-xml-vocabularies-tools.asd")
  "The .asd files whose systems the index is meant not to offer: the tools
   tier, read on demand under the primary name cl-xml-vocabularies
   (internal record of 2026-12-02). Every other file's systems must all be attributed to it.")

(defparameter *contrib-file* "cl-xml-vocabularies-contrib.asd"
  "The file of the contrib systems, the only systems that may need lwcells
   (GPLv3+; the GPL boundary, test/dependency-pins.lisp).")

(defun asd-systems (asd)
  "The systems ASD's own text defines, as reading ASD alone registers them
   (the registry rebound to asdf and uiop, as GET-SYSTEMS reads it): (NAME
   DESCRIPTION LICENSE DEPENDENCIES) each, DEPENDENCIES the names of its
   :depends-on, either kind (EDGES)."
  (let* ((names (defsystem-names asd))
         (outer asdf/system-registry:*registered-systems*)
         (asdf/system-registry:*registered-systems* (make-hash-table :test 'equal)))
    (dolist (k '("asdf" "uiop"))
      (setf (gethash k asdf/system-registry:*registered-systems*) (gethash k outer)))
    (handler-bind ((asdf:system-out-of-date
                     (lambda (c) (declare (ignore c)) (invoke-restart 'continue)))
                   (style-warning #'muffle-warning))
      (asdf:load-asd asd))
    (loop for n in names
          for s = (asdf:registered-system n)
          collect (list n (and s (asdf:system-description s)) (and s (asdf:system-license s))
                        (and s (mapcar #'first (edges s)))))))

(defun lwcells-reach (systems &optional (target "lwcells"))
  "The names of SYSTEMS (ASD-SYSTEMS') whose dependencies, followed within
   SYSTEMS, reach TARGET. An edge out of the file is not followed: the GPL
   boundary holds that no system outside the contrib file reaches lwcells."
  (let ((memo (make-hash-table :test 'equal)))
    (labels ((reaches (n stack)
               (multiple-value-bind (v found) (gethash n memo)
                 (when found (return-from reaches v)))
               (unless (member n stack :test #'string=)
                 (setf (gethash n memo)
                       (loop for d in (fourth (assoc n systems :test #'string=))
                               thereis (or (string= d target) (reaches d (cons n stack))))))))
      (loop for (n) in systems when (reaches n '()) collect n))))

(defun contrib-description-problems (name description license reaches repo-license)
  "What contrib system NAME's DESCRIPTION and LICENSE fail to say (decision
   1238): one that REACHES lwcells says it depends on lwcells, its licence
   GPLv3+, that this repository's MIT licence does not cover it and that what
   is distributed with it is under GPLv3+; one that does not says it does not
   depend on lwcells; LICENSE is REPO-LICENSE, the repository's. A list of
   strings, one per missing item."
  (let ((d (or description "")) (problems '()))
    (flet ((needs (text what)
             (unless (search text d)
               (push (format nil "~a's :description does not say ~a (~s)" name what text) problems))))
      (cond (reaches
             (needs "depends on lwcells" "that it depends on lwcells")
             (needs "GPLv3+" "lwcells's licence")
             (needs "MIT licence does not cover" "that this repository's MIT licence does not cover lwcells")
             (needs "under GPLv3+" "that what is distributed with lwcells is under GPLv3+"))
            (t (needs "does not depend on lwcells" "that it does not depend on lwcells"))))
    (unless (equal license repo-license)
      (push (format nil "~a's :license is ~s, not the repository's ~s" name license repo-license) problems))
    (nreverse problems)))

(defun readme-contrib-problems (text names)
  "What README TEXT fails to say of the contrib systems NAMES (decision
   1238): each named in backquotes, and the paragraph that first names
   `lwcells` saying it is in Ultralisp and in no Quicklisp dist. A list of
   strings, one per missing item."
  (let* ((at (search "`lwcells`" text))
         (start (and at (let ((p (search (format nil "~%~%") text :end2 at :from-end t))) (if p (+ p 2) 0))))
         (end (and at (or (search (format nil "~%~%") text :start2 at) (length text))))
         (paragraph (if at (subseq text start end) ""))
         (problems '()))
    (dolist (n names)
      (unless (search (format nil "`~a`" n) text)
        (push (format nil "README does not name `~a`" n) problems)))
    (cond ((null at) (push "README does not name `lwcells`" problems))
          (t (unless (search "Ultralisp" paragraph)
               (push "README's lwcells paragraph does not say lwcells is in Ultralisp" problems))
             (unless (search "no Quicklisp dist" paragraph)
               (push "README's lwcells paragraph does not say lwcells is in no Quicklisp dist" problems))))
    (nreverse problems)))

(defun contrib-cells (&optional (root (root)))
  "The contrib file under ROOT (internal record of 2026-12-03), (KEY VERDICT MESSAGE) each: every
   system it defines says in its :description whether it depends on lwcells
   (and, if so, its licence and that this repository's MIT licence does not
   cover it), :license the repository's; README names each and says where
   lwcells is; each is found by name from an empty registry, defined for the
   contrib file itself."
  (let* ((systems (asd-systems (merge-pathnames *contrib-file* root)))
         (reach (lwcells-reach systems))
         (repo-license (asdf:system-license (asdf:find-system "cl-xml-vocabularies")))
         (unsaid (loop for (n d l) in systems
                       append (contrib-description-problems n d l (member n reach :test #'string=) repo-license)))
         (readme (merge-pathnames "README.md" root))
         (untold (if (probe-file readme)
                     ;; the systems a user loads, cl-xml-vocabularies-contrib/X;
                     ;; the file's primary loads nothing (FILES-WITHOUT-PRIMARY)
                     (readme-contrib-problems (uiop:read-file-string readme)
                                              (remove-if-not (lambda (n) (find #\/ n)) (mapcar #'first systems)))
                     (list "no README.md"))))
    (append
     (list (list "dist-contrib-description" (if unsaid :fail :pass)
                 (format nil "each of ~a's ~d systems says whether it depends on lwcells (~{~a~^, ~} do), :license ~s~@[ — not so: ~{~a~^; ~}~]"
                         *contrib-file* (length systems) reach repo-license unsaid))
           (list "dist-readme-contrib" (if untold :fail :pass)
                 (format nil "README names the contrib systems and says lwcells is in Ultralisp and in no Quicklisp dist~@[ — not so: ~{~a~^; ~}~]"
                         untold)))
     (loop for (n) in systems
           collect (by-name-cell n (format nil "dist-by-name ~a" n) *contrib-file*)))))

(defun planted-contrib-cells ()
  "The contrib cells' judges on planted data, (KEY VERDICT MESSAGE) each:
   lwcells reached through another system of the file is found and an edge
   out of it is not followed; a description saying all four things passes,
   one without the licence or with another :license is named, and so is a
   system that does not say it does not depend on lwcells; a README naming
   the systems and lwcells' dists passes, one naming an old name is caught."
  (let ((good "X. It depends on lwcells (A's, GPLv3+), which this repository's MIT licence does not cover: what you distribute with it is under GPLv3+.")
        (readme (format nil "Intro.~%~%- Contrib (`c/a`, `c/b`): `lwcells`, GPLv3+, in Ultralisp, in no Quicklisp dist.~%~%Next.")))
    (flet ((cell (key ok what got) (list key (if ok :pass :fail) (format nil "~a~:[ — got ~s~;~]" what ok got))))
      (list (let ((got (lwcells-reach '(("c/a" nil nil ("lwcells" "x")) ("c/b" nil nil ("c/a")) ("c/c" nil nil ("main/y"))))))
              (cell "dist-contrib-planted-reach" (equal got '("c/a" "c/b"))
                    "lwcells reached through another system of the file is found; an edge out of it is not followed" got))
            (let ((p (contrib-description-problems "c/a" good "MIT" t "MIT")))
              (cell "dist-contrib-planted-good" (null p) "a description saying all four things passes" p))
            (let ((p (contrib-description-problems "c/a" (remove #\+ good) "GPL" t "MIT")))
              (cell "dist-contrib-planted-licence" (= 3 (length p))
                    "a description without GPLv3+ and another :license are named" p))
            (let ((p (contrib-description-problems "c/w" "A web endpoint." "MIT" nil "MIT")))
              (cell "dist-contrib-planted-silent" (= 1 (length p))
                    "a system not saying it does not depend on lwcells is named" p))
            (let ((p (readme-contrib-problems readme '("c/a" "c/b"))))
              (cell "dist-contrib-planted-readme" (null p) "a README naming the systems and lwcells' dists passes" p))
            (let ((p (readme-contrib-problems readme '("c/a" "old/b"))))
              (cell "dist-contrib-planted-readme-old" (equal p '("README does not name `old/b`"))
                    "a README not naming a contrib system is caught" p))))))

(defun tree-cells (&optional (root (root)))
  "ROOT as Ultralisp's check reads it, (KEY VERDICT MESSAGE) each: the check
   passes; each .asd is attributed exactly the systems its own text defines
   (none read from another file, none dropped but the tools tier's, which
   *UNINDEXED-FILES* names: internal record of 2026-12-03); every attributed system has
   :AUTHOR, :DESCRIPTION and :LICENSE; the client's walk of each is under
   the bound and meets what its load needs; a tier system is found by name;
   the contrib cells (CONTRIB-CELLS)."
  (multiple-value-bind (files ignored error) (index root)
    (if error
        (list (list "dist-index" :fail
                    (format nil "the index of ~a FAILS, as Ultralisp's check would: ~a" root error)))
        (append
         (list (list "dist-index" :pass
                     (format nil "the index: ~d .asd files read~@[, ~d kept out by .distignore~], ~d systems attributed"
                             (length files) (and ignored (length ignored))
                             (reduce #'+ files :key (lambda (f) (length (second f)))))))
         (loop for (path attributed nil) in files
               ;; a file's own systems are all it defines, the tools tier's
               ;; excepted: those under another primary name are meant out
               for defined = (defsystem-names (merge-pathnames path root))
               for own = (if (member (file-namestring path) *unindexed-files* :test #'string=)
                             (remove-if-not (lambda (n) (string-equal (asdf:primary-system-name n) (pathname-name path)))
                                            defined)
                             defined)
               for got = (mapcar #'first attributed)
               for extra = (sort (set-difference got own :test #'string-equal) #'string<)
               for missing = (sort (set-difference own got :test #'string-equal) #'string<)
               collect (list (format nil "dist-index ~a" path)
                             (if (or extra missing) :fail :pass)
                             (format nil "~a: ~d attributed~@[; defined in another file: ~{~a~^, ~}~]~@[; its own, not attributed: ~{~a~^, ~}~]"
                                     path (length got) extra missing)))
         (let ((lacking (loop for (nil attributed nil) in files
                              append (loop for (name missing) in attributed
                                           when missing
                                             collect (format nil "~a ~{~(~s~)~^ ~}" name missing)))))
           (list (list "dist-metadata" (if lacking :fail :pass)
                       (format nil "every indexed system has :author, :description and :license~@[ — lacking: ~{~a~^; ~}~]"
                               lacking))))
         (let ((lacking (files-without-primary files)))
           (list (list "dist-file-primary" (if lacking :fail :pass)
                       (format nil "every .asd that contributes a system has one named as the file, as Quicklisp's client installs a release~@[ — not so: ~{~a~^, ~}~]"
                               lacking))))
         (walk-cells files (read-walk-data (walk-data-file root)))
         (list (by-name-cell))
         (contrib-cells root)))))

(defun cells (&optional (root (root)))
  "The dependency-pins label's dist cells, (KEY VERDICT MESSAGE) each,
   VERDICT :PASS or :FAIL: the planted cells, then ROOT's."
  (append (planted-cells) (planted-walk-cells) (planted-contrib-cells) (tree-cells root)))

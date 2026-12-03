;;;; tools/dependency-map.lisp — the dependency map of every system in the
;;;; engine and its six sibling repositories, from ASDF's own data.
;;;;
;;;; WHY. David, 2026-10-22: "should everything live under the same system or
;;;; should they be separated into components?" -> "yes, produce the
;;;; dependency map and tier proposal". A split is argued from what each
;;;; system pulls in and what it costs to load, so the map is generated, not
;;;; drawn: ASDF-SYSTEM-DEPENDS-ON (and the defsystem- and weakly- variants)
;;;; over every system of every .asd, each system's transitive closure,
;;;; every dependency classified as a system of the same repository, of one
;;;; of the other repositories, an EXTERNAL Quicklisp project (named, with
;;;; the release and dist version Quicklisp installed it from), the
;;;; implementation's own modules, or anything else (named by where it was
;;;; found).
;;;;
;;;; COST. INSTRUMENT puts an :AROUND method on PERFORM for compile-op and
;;;; load-op of every CL-SOURCE-FILE, so ONE cold build of everything (an
;;;; empty FASL cache) times every file once. A system's cold cost is then
;;;; the sum over its closure — what a cold load of that system alone
;;;; compiles and loads, less ASDF's planning and .asd reading. The FASL
;;;; size is read from each file's compile-op output after the build.
;;;; tools/dependency-map.sh makes the clean environment (env -i, a fresh
;;;; cache, a source registry of exactly the trees given) and calls RUN.
;;;;
;;;; ENTRY POINT. (dependency-map:run :repos '(("name" . #p"/root/") …)
;;;;                :sexp #p"data/dependency-map.sexp" :md #p"docs/dependency-map.md")
;;;; loads everything, collects, writes both. (dependency-map:render SEXP MD)
;;;; re-renders the table from a written map without loading anything.
;;;; Needs nothing but ASDF; Quicklisp, when present, installs and names the
;;;; externals.

(defpackage #:dependency-map
  (:use #:cl)
  (:export #:run #:instrument #:discover #:load-all #:collect #:render
           #:write-map #:*timings*))

(in-package #:dependency-map)

(defvar *timings* (make-hash-table :test 'equal)
  "System name -> (COMPILE-SECONDS . LOAD-SECONDS), summed over the system's
   CL-SOURCE-FILEs as INSTRUMENT's methods saw them performed.")

(defun %seconds-since (start)
  (/ (float (- (get-internal-run-time) start) 1d0) internal-time-units-per-second))

(defun %charge (c slot seconds)
  "Add SECONDS to C's system's compile (SLOT :COMPILE) or load time."
  (let* ((name (asdf:component-name (asdf:component-system c)))
         (cell (or (gethash name *timings*)
                   (setf (gethash name *timings*) (cons 0d0 0d0)))))
    (if (eq slot :compile) (incf (car cell) seconds) (incf (cdr cell) seconds))))

(defun instrument ()
  "Time every compile-op and load-op of a CL-SOURCE-FILE from now on, into
   *TIMINGS*, in CPU seconds (GET-INTERNAL-RUN-TIME). Call before the first
   system loads: a file already compiled is never timed, and its system's
   cold cost would read low.

   CPU, not wall clock: measured 2026-10-22, the same cold build took 72 s
   wall in one run and 29 min 44 s in another with 53 s of CPU in both (3%
   CPU over the slow run). Several standalone cold loads stalled 200-623 s
   inside one file each while others matched the sums to 0.1 s. The wall
   clock measured the machine, not the build."
  (defmethod asdf:perform :around ((o asdf:compile-op) (c asdf:cl-source-file))
    (let ((start (get-internal-run-time)))
      (multiple-value-prog1 (call-next-method)
        (%charge c :compile (%seconds-since start)))))
  (defmethod asdf:perform :around ((o asdf:load-op) (c asdf:cl-source-file))
    (let ((start (get-internal-run-time)))
      (multiple-value-prog1 (call-next-method)
        (%charge c :load (%seconds-since start)))))
  t)

(defun %asd-files (root)
  "Every .asd under ROOT, sorted, ignoring nested checkouts (.claude/, build/)."
  (sort (remove-if (lambda (p) (let ((s (namestring p)))
                                 (or (search "/.claude/" s) (search "/build/" s)
                                     (search "/.git/" s))))
                   (directory (merge-pathnames "**/*.asd" root)))
        #'string< :key #'namestring))

(defun %truename-string (p) (namestring (truename p)))

(defun %systems-defined-in (asdname)
  "The systems ASDNAME defines, in the order of its DEFSYSTEM forms, read from
   the FILE. Not from ASDF's registry: a tier file's systems name the primary
   .asd as their :SOURCE-FILE (so ASDF finds them through the primary name
   without re-reading either file; measured 2026-10-22: without it, every
   lookup re-read both files and reloaded the code), so the registry cannot
   say which file holds a definition. A file that does not READ is an
   error, never a shorter list."
  (let ((names '()))
    (with-open-file (in asdname :external-format :utf-8)
      (let ((*package* (find-package :asdf-user))
            (*load-truename* (truename asdname)))
        (loop for form = (read in nil in) until (eq form in)
              when (and (consp form) (symbolp (first form))
                        (string= (symbol-name (first form)) "DEFSYSTEM"))
                do (push (asdf:coerce-name (second form)) names))))
    (let ((names (nreverse names)))
      (dolist (n names names)
        (unless (asdf:registered-system n)
          (error "~a defines ~a, which ASDF has not registered" asdname n))))))

(defun discover (repos)
  "REPOS: ((NAME . ROOT) …). Load every .asd under each root; return a list of
   (REPO ASD-RELATIVE SYSTEM-NAME …) in .asd order, each system defined in
   that file, in definition order."
  (loop for (repo . root) in repos
        for rootname = (%truename-string root)
        append (loop for asd in (%asd-files root)
                     for asdname = (%truename-string asd)
                     do (asdf:load-asd asd)
                     collect (list* repo (subseq asdname (length rootname))
                                    (%systems-defined-in asdname)))))

(defun load-all (discovered)
  "Load every discovered system, in order, through Quicklisp when it is
   present (so missing externals are installed) else ASDF. Returns ((SYSTEM .
   ERROR-STRING) …) for those that failed; the rest of the map still builds."
  (let ((ql (find-symbol "QUICKLOAD" "QL")) (failed '()))
    (dolist (entry discovered (nreverse failed))
      (dolist (sys (cddr entry))
        (handler-case (if ql (funcall ql sys :silent t) (asdf:load-system sys))
          (error (e)
            (push (cons sys (substitute #\Space #\Newline (princ-to-string e))) failed)))))))

(defun %dep-name (spec)
  "A dependency spec as a system name, or (:REQUIRE MODULE), or NIL for a
   :FEATURE spec whose feature is absent. (:REQUIRE NAME) is the system NAME
   when it is one of ours: most in-project edges are written so (the trunk
   rule, cl-xml-vocabularies.asd)."
  (cond ((or (stringp spec) (symbolp spec)) (asdf:coerce-name spec))
        ((and (consp spec) (eq (first spec) :version)) (%dep-name (second spec)))
        ((and (consp spec) (eq (first spec) :feature))
         (when (uiop:featurep (second spec)) (%dep-name (third spec))))
        ((and (consp spec) (eq (first spec) :require))
         (let ((name (asdf:coerce-name (second spec))))
           (if (eql 0 (search "cl-xml-vocabularies" name)) name (list :require name))))
        (t (princ-to-string spec))))

(defun direct-deps (name)
  "NAME's direct dependencies: depends-on, defsystem-depends-on and
   weakly-depends-on, normalised by %DEP-NAME, duplicates removed."
  (let ((sys (asdf:find-system name nil)))
    (when sys
      (remove-duplicates
       (remove nil (mapcar #'%dep-name
                           (append (asdf:system-defsystem-depends-on sys)
                                   (asdf:system-depends-on sys)
                                   (asdf:system-weakly-depends-on sys))))
       :test #'equal :from-end t))))

(defun closure (name)
  "Every system NAME depends on, transitively, NAME excluded, in first-reached order."
  (let ((seen (make-hash-table :test 'equal)) (out '()))
    (labels ((walk (n)
               (dolist (d (direct-deps n))
                 (unless (gethash d seen)
                   (setf (gethash d seen) t)
                   (push d out)
                   (when (stringp d) (walk d))))))
      (setf (gethash name seen) t)
      (walk name))
    (nreverse out)))

(defun %ql (name &rest args)
  (let ((f (find-symbol name "QL-DIST")))
    (and f (apply f args))))

(defun classify (dep repos)
  "(:PROJECT REPO) for a system whose .asd lies under a root of REPOS;
   (:IMPLEMENTATION) for a :REQUIRE, an sb- module, asdf or uiop;
   (:QUICKLISP PROJECT RELEASE DIST-VERSION) for a system Quicklisp's dist
   names; else (:OTHER DESCRIPTION), the description naming the source
   directory by its own name only."
  (if (consp dep)
      (list :implementation)
      (let* ((sys (asdf:find-system dep nil))
             (file (and sys (asdf:system-source-file sys)))
             (path (and file (%truename-string file)))
             (repo (and path (car (find-if (lambda (r) (let ((root (%truename-string (cdr r))))
                                                         (eql 0 (search root path))))
                                           repos)))))
        (cond (repo (list :project repo))
              ((or (member dep '("asdf" "uiop") :test #'string=)
                   (and (>= (length dep) 3) (string= "sb-" dep :end2 3))
                   (and sys (null file)))
               (list :implementation))
              ;; Quicklisp's index names primary systems; serapeum/iter is
              ;; found through serapeum (measured: without this, three
              ;; serapeum/* systems were listed as externals of their own).
              (t (let* ((qsys (and (find-package "QL-DIST")
                                   (or (%ql "FIND-SYSTEM" dep)
                                       (%ql "FIND-SYSTEM" (asdf:primary-system-name dep)))))
                        (release (and qsys (%ql "RELEASE" qsys))))
                   (if release
                       (list :quicklisp (%ql "PROJECT-NAME" release) (%ql "PREFIX" release)
                             (%ql "VERSION" (%ql "DIST" release)))
                       ;; the checkout's directory NAME only: a tracked map
                       ;; names no machine's home directory
                       (list :other (and file (format nil "~a/ (a local checkout, not in the dist)"
                                                      (car (last (pathname-directory path)))))))))))))

(defun %source-files (sys)
  (let ((out '()))
    (labels ((walk (c) (typecase c
                         (asdf:cl-source-file (push c out))
                         (asdf:parent-component (mapc #'walk (asdf:component-children c))))))
      (walk sys))
    (nreverse out)))

(defun fasl-bytes (name)
  "The bytes of NAME's own compiled files, as compile-op's outputs stand now;
   NIL for a system that is not an ASDF system with source files."
  (let ((sys (asdf:find-system name nil)))
    (when sys
      (loop for c in (%source-files sys)
            for fasl = (first (asdf:output-files 'asdf:compile-op c))
            for p = (and fasl (probe-file fasl))
            sum (if p (with-open-file (s p :element-type '(unsigned-byte 8)) (file-length s)) 0)))))

(defun %own-seconds (name)
  (let ((cell (gethash name *timings*)))
    (if cell (+ (car cell) (cdr cell)) 0d0)))

(defun %round (x &optional (places 2))
  (let ((f (expt 10 places))) (/ (round (* x f)) (float f 1d0))))

(defun collect (repos discovered &key failed)
  "The map, as a plist: :SYSTEMS (one plist per discovered system) and
   :EXTERNALS (one per Quicklisp project or other external any closure
   reaches), :FAILED, and the environment it was measured in."
  (let ((class (make-hash-table :test 'equal)) (externals (make-hash-table :test 'equal)))
    (flet ((cls (d) (or (gethash d class) (setf (gethash d class) (classify d repos)))))
      (let ((systems
              (loop for (repo asd . names) in discovered
                    append
                    (loop for name in names
                          for sys = (asdf:find-system name)
                          for direct = (direct-deps name)
                          for clo = (closure name)
                          collect
                          (flet ((ext (deps)
                                   (remove-duplicates
                                    (loop for d in deps for c = (cls d)
                                          when (eq (first c) :quicklisp) collect (second c)
                                          when (eq (first c) :other) collect d)
                                    :test #'string= :from-end t)))
                            (let ((own (fasl-bytes name)))
                              (list :system name :repo repo :asd asd
                                    :license (asdf:system-license sys)
                                    :description (asdf:system-description sys)
                                    :direct-project (loop for d in direct for c = (cls d)
                                                          when (and (eq (first c) :project) (string= (second c) repo))
                                                            collect d)
                                    :direct-repos (loop for d in direct for c = (cls d)
                                                        when (and (eq (first c) :project) (string/= (second c) repo))
                                                          collect d)
                                    :direct-external (ext direct)
                                    :closure-project (loop for d in clo for c = (cls d)
                                                           when (and (eq (first c) :project) (string= (second c) repo))
                                                             collect d)
                                    :closure-repos (loop for d in clo for c = (cls d)
                                                         when (and (eq (first c) :project) (string/= (second c) repo))
                                                           collect d)
                                    :closure-external (ext clo)
                                    :closure-implementation
                                    (loop for d in clo when (eq (first (cls d)) :implementation)
                                          collect (if (consp d) (second d) d))
                                    :own-seconds (%round (%own-seconds name))
                                    :closure-seconds (%round (+ (%own-seconds name)
                                                                (loop for d in clo when (stringp d)
                                                                      sum (%own-seconds d))))
                                    :own-fasl-bytes own
                                    :closure-fasl-bytes (+ (or own 0)
                                                           (loop for d in clo when (stringp d)
                                                                 sum (or (fasl-bytes d) 0))))))))))
        ;; every external any closure reaches, with its systems and their licences
        (dolist (s systems)
          (dolist (d (cons (getf s :system) (closure (getf s :system))))
            (let ((c (cls d)))
              (when (member (first c) '(:quicklisp :other))
                (let* ((key (if (eq (first c) :quicklisp) (second c) d))
                       (e (or (gethash key externals)
                              (setf (gethash key externals)
                                    (list :project key :kind (first c)
                                          :release (if (eq (first c) :quicklisp) (third c) (second c))
                                          :dist-version (and (eq (first c) :quicklisp) (fourth c))
                                          :systems '() :licenses '())))))
                  (pushnew d (getf e :systems) :test #'string=)
                  (let ((lic (asdf:system-license (asdf:find-system d))))
                    (when lic (pushnew lic (getf e :licenses) :test #'string=)))
                  (setf (gethash key externals) e))))))
        (list :generated-by "tools/dependency-map.lisp, DEPENDENCY-MAP:RUN"
              :lisp (format nil "~a ~a" (lisp-implementation-type) (lisp-implementation-version))
              :asdf (asdf:asdf-version)
              :quicklisp-dist (and (find-package "QL-DIST")
                                   (let ((d (%ql "FIND-DIST" "quicklisp"))) (and d (%ql "VERSION" d))))
              :repos (mapcar #'car repos)
              :failed failed
              :systems systems
              :externals (sort (loop for e being the hash-values of externals
                                     collect (let ((names (sort (getf e :systems) #'string<)))
                                               (setf (getf e :systems) names)
                                               (append e (list :seconds (%round (loop for n in names sum (%own-seconds n)))
                                                               :fasl-bytes (loop for n in names sum (or (fasl-bytes n) 0))))))
                               #'string< :key (lambda (e) (getf e :project))))))))

(defun write-map (map path)
  "MAP as one readable plist at PATH, a header comment first."
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (format out ";;;; ~a — generated by tools/dependency-map.lisp (DEPENDENCY-MAP:RUN);~%~
                 ;;;; do not edit: regenerate with tools/dependency-map.sh. Seconds are a~%~
                 ;;;; cold build's compile + load CPU time, summed over the closure.~%"
            (file-namestring path))
    (let ((*print-pretty* t) (*print-right-margin* 100) (*print-case* :downcase)
          (*package* (find-package :dependency-map)))
      (prin1 map out) (terpri out))))

(defun %kb (bytes) (if bytes (format nil "~:d" (round bytes 1024)) "—"))

(defun %names (list &optional (limit 12))
  (cond ((null list) "—")
        ((<= (length list) limit) (format nil "~{~a~^, ~}" list))
        (t (format nil "~{~a~^, ~} … (+~d)" (subseq list 0 limit) (- (length list) limit)))))

(defun render (map md)
  "The map (a plist, or the pathname WRITE-MAP wrote it to) as Markdown at
   MD: one row per system, one per external project, and the systems no other
   system of the seven repositories depends on."
  (let* ((map (if (listp map)
                  map
                  (with-open-file (in map :external-format :utf-8)
                    (let ((*read-eval* nil) (*package* (find-package :dependency-map)))
                      (read in)))))
         (systems (getf map :systems))
         (dependents (make-hash-table :test 'equal)))
    (dolist (s systems)
      (dolist (d (append (getf s :closure-project) (getf s :closure-repos)))
        (push (getf s :system) (gethash d dependents))))
    (with-open-file (out md :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "# Dependency map~%~%Generated by `tools/dependency-map.lisp` (entry point ~
                   `DEPENDENCY-MAP:RUN`, run by `tools/dependency-map.sh`) from ASDF's own data; ~
                   the data is `data/dependency-map.sexp`. Do not edit by hand.~%~%~
                   Measured in: ~a, ASDF ~a, Quicklisp dist ~a; repositories: ~{~a~^, ~}.~%~%"
              (getf map :lisp) (getf map :asdf) (or (getf map :quicklisp-dist) "none")
              (getf map :repos))
      (format out "**Cold s** is one cold build's compile + load CPU time summed over the system's ~
                   closure (externals included): what loading that system alone, with an empty ~
                   FASL cache, compiles and loads. CPU, not wall clock: the wall clock of the ~
                   same build varied from 72 s to 30 min with the machine (see INSTRUMENT). **Own** columns are the system's own files. ~
                   **Closure (project)** counts systems of the same repository; **other repos** ~
                   and **external** are named.~%~%")
      (when (getf map :failed)
        (format out "Failed to load while measuring: ~{`~a`~^, ~}.~%~%" (mapcar #'car (getf map :failed))))
      (format out "## Systems~%~%| system | .asd | direct (project) | closure (project) | other repos | external projects | implementation | own s | cold s | own FASL KB | closure FASL KB | depended on by |~%~
                   |---|---|---|---|---|---|---|---|---|---|---|---|~%")
      (dolist (s systems)
        (format out "| `~a` | ~a | ~d | ~d | ~a | ~a | ~a | ~,2f | ~,1f | ~a | ~a | ~d |~%"
                (getf s :system) (getf s :asd)
                (length (getf s :direct-project)) (length (getf s :closure-project))
                (%names (remove-duplicates (mapcar (lambda (n) (subseq n 0 (or (position #\/ n) (length n))))
                                                   (getf s :closure-repos))
                                           :test #'string= :from-end t))
                (let ((ext (getf s :closure-external)))
                  (if ext (format nil "**~d**: ~a" (length ext) (%names ext 12)) "—"))
                (%names (remove-duplicates (getf s :closure-implementation) :test #'string=))
                (getf s :own-seconds) (getf s :closure-seconds)
                (%kb (getf s :own-fasl-bytes)) (%kb (getf s :closure-fasl-bytes))
                (length (gethash (getf s :system) dependents))))
      (format out "~%## External projects~%~%| project | kind | release | dist | systems | licence | own s | FASL KB | reached by (systems of the seven) |~%|---|---|---|---|---|---|---|---|---|~%")
      (dolist (e (getf map :externals))
        (format out "| ~a | ~(~a~) | ~a | ~a | ~a | ~a | ~,2f | ~a | ~d |~%"
                (getf e :project) (getf e :kind) (or (getf e :release) "—")
                (or (getf e :dist-version) "—") (%names (getf e :systems) 8)
                (%names (getf e :licenses) 4) (or (getf e :seconds) 0) (%kb (getf e :fasl-bytes))
                (count (getf e :project) systems
                       :test (lambda (p s) (member p (getf s :closure-external) :test #'string=)))))
      (format out "~%## Systems no other system of the seven repositories depends on~%~%~{- `~a`~%~}"
              (loop for s in systems unless (gethash (getf s :system) dependents)
                    collect (getf s :system))))
    md))

(defun run (&key repos sexp md)
  "Load every system of REPOS ((NAME . ROOT) …), collect the map, write it to
   SEXP and render it to MD. INSTRUMENT first, in a process whose FASL cache is
   empty (tools/dependency-map.sh): the seconds are only cold if nothing was
   compiled before. Returns the map."
  (instrument)
  (let* ((discovered (discover repos))
         (failed (load-all discovered))
         (map (collect repos discovered :failed failed)))
    (when sexp (write-map map sexp))
    (when md (render map md))
    map))

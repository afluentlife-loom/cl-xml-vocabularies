;;;; test/dependency-pins.lisp — the gate suite dependency-pins: the loaded
;;;; unpublished dependencies are at the commits data/dependency-pins.sexp
;;;; names (internal record of 2026-11-22, decision of 2026-11-21; internal record of 2026-11-21 R5).
;;;;
;;;; WHY. cl-xml-xmlns and heddle are private sibling repositories; nothing
;;;; in this tree said which of their commits it is green against, so a gate
;;;; on another commit said so only by what broke downstream (internal record of 2026-11-21 F5:
;;;; qt4-gate's fn-matches-71 and matches-40-010 red on a host whose heddle
;;;; predates 97c6e217, with no name of heddle beside them).
;;;;
;;;; WHAT IS READ. Each pinned system's source directory, where ASDF
;;;; resolves it, and its commit with git ONLY when that directory is a
;;;; checkout's top level: a copy inside another repository is not read as
;;;; that repository's commit. Where git reads no commit (the remote gates'
;;;; mirror: tools/remote-gate.sh syncs without .git), the commit `sync'
;;;; recorded beside the directory, .dependency-head, one 40-hex line
;;;; (internal record of 2026-11-22, decision of 2026-11-22; internal record of 2026-11-22 R2), is judged instead, the
;;;; message naming the file; such a file that is not one 40-hex line is
;;;; refused by name. A directory with neither (a mirror synced before
;;;; heads were written; a tarball) is one named SKIP per system, never a
;;;; pass.
;;;;
;;;; THE JUDGE PROVES ITSELF FIRST: planted verdicts, and a scratch git
;;;; repository of one commit read through the same reader, its own commit
;;;; pinned (pass) and a wrong one planted (refused, both named); and a
;;;; scratch directory with no git holding a planted .dependency-head: the
;;;; pin (pass), a stale commit (refused, both named), none (a skip naming
;;;; the file), a malformed one (refused by name).
;;;;
;;;; THE QUICKLISP PIN (internal record of 2026-11-30, decision of 2026-11-29): data/quicklisp-pin.sexp,
;;;; the Quicklisp dist and release of every third-party project the gate
;;;; needs, read and held against the tree's direct dependencies; the loaded
;;;; third-party systems judged by where they came from — a pass when every
;;;; one is from its pinned release, a fail for each that is not where the
;;;; pin is in force (the gate mirror carries the pin beside it, or
;;;; CXV_QUICKLISP_PIN is set), else one named skip; and the judge and
;;;; tools/quicklisp-pin.pl remap proving themselves on planted cells.
;;;;
;;;; THE SIBLINGS AND THE GPL BOUNDARY (internal record of 2026-11-30, decision of 2026-11-30): the pin
;;;; file names the commit of every unpublished dependency the gate loads —
;;;; cl-xmlns-xlink, cl-xmlns-xhtml5, cl-xmlns-mathml, cl-xmlns-svg (renamed
;;;; from cl-xlink, cl-xhtml5, cl-mathml, cl-svg: decision of 2026-11-30) and the third-party lwcells
;;;; beside the engine's two — and each is judged where ASDF finds it (a
;;;; named skip where it does not); and no system outside
;;;; cl-xml-vocabularies-contrib.asd reaches lwcells (GPLv3+, its author's),
;;;; by a walk of the .asd definitions proved first on a planted graph.
;;;;
;;;; SBCL ITSELF (internal record of 2026-12-02, decision of 2026-12-02): the census of every SBCL name
;;;; the trees use (data/sbcl-dependence.sexp, tools/sbcl-dependence.lisp,
;;;; docs/sbcl-dependence.md) — the running SBCL's version against its pin,
;;;; reported, never failed; every census name resolving in this image, a
;;;; missing one failed with the files that read it; the census against
;;;; the trees and the document against its rendering
;;;; (SBCL-DEPENDENCE-CELLS).
;;;;
;;;; THE BOOTSTRAP (internal record of 2026-12-02, decision of 2026-12-02): tools/bootstrap.sh run over
;;;; planted repositories, and its table, data/published-siblings.txt, held
;;;; to the siblings pinned here (BOOTSTRAP-CELLS).
;;;;
;;;;   (load "test/dependency-pins.lisp")
;;;;   (cl-xml-vocabularies/dependency-pins:run)   ; => (values PASS FAIL SKIP)

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../tools/load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:cl-xml-vocabularies/dependency-pins
  (:use #:cl)
  (:export #:run #:read-pins #:checkout-commit #:pin-verdict
           #:recorded-head #:loaded-commit #:judge-directory))

(in-package #:cl-xml-vocabularies/dependency-pins)

(defun required-systems ()
  "The unpublished dependencies the pin file must name: every one the
   engine's closure reaches (internal record of 2026-11-21 F4, F5)."
  '("cl-xml-xmlns" "heddle"))

(defun sibling-systems ()
  "The other unpublished dependencies the gate loads, each pinned too
   (internal record of 2026-11-30 S2): cl-xmlns-xlink, cl-xmlns-xhtml5, cl-xmlns-mathml and
   cl-xmlns-svg (the vocabulary family, renamed together from cl-xlink,
   cl-xhtml5, cl-mathml and cl-svg: decision of 2026-11-30, internal record of 2026-12-01) for
   cl-xml-vocabularies/all, and the third-party lwcells for the contrib
   systems cl-xml-vocabularies-contrib/clos-navigator and /transforms.
   LIVE-VERDICTS judges each as it
   judges REQUIRED-SYSTEMS, but one ASDF cannot find is a named SKIP, not a
   failure: a tree may be used without /all or the contrib systems."
  '("cl-xmlns-xlink" "cl-xmlns-xhtml5" "cl-xmlns-mathml" "cl-xmlns-svg" "lwcells"))

(defun pins-file ()
  "The tracked pin file, in the tree the engine was loaded from."
  (merge-pathnames "data/dependency-pins.sexp"
                   (asdf:system-source-directory :cl-xml-vocabularies)))

(defun pin-well-formed-p (commit)
  "COMMIT is a commit as a pin may give it: 7 to 40 hex digits."
  (and (stringp commit)
       (<= 7 (length commit) 40)
       (every (lambda (c) (digit-char-p c 16)) commit)))

(defun read-pins (file)
  "The pins FILE holds, as an alist (SYSTEM . COMMIT), and the problems
   found reading it, each a string naming what is wrong: the file absent
   or unreadable, an entry malformed or repeated, a system of
   REQUIRED-SYSTEMS with no pin. Returns (values PINS PROBLEMS)."
  (let ((pins '()) (problems '()))
    (handler-case
        (let ((entries (with-open-file (in file :if-does-not-exist nil)
                         (if in
                             (let ((*read-eval* nil)) (read in))
                             (return-from read-pins
                               (values '() (list (format nil "no pin file at ~a" (namestring file)))))))))
          (dolist (e (if (listp entries) entries (list entries)))
            (let ((system (and (listp e) (getf e :system)))
                  (commit (and (listp e) (getf e :commit))))
              (cond ((not (stringp system))
                     (push (format nil "an entry with no :system string: ~s" e) problems))
                    ((assoc system pins :test #'string-equal)
                     (push (format nil "~a pinned twice" system) problems))
                    ((not (pin-well-formed-p commit))
                     (push (format nil "~a: pin ~s is not 7 to 40 hex digits" system commit) problems))
                    (t (push (cons (string-downcase system) (string-downcase commit)) pins))))))
      (error (c)
        (return-from read-pins
          (values '() (list (format nil "pin file ~a unreadable: ~a" (namestring file) c))))))
    (dolist (s (required-systems))
      (unless (assoc s pins :test #'string-equal)
        (push (format nil "~a has no pin in ~a" s (namestring file)) problems)))
    (values (nreverse pins) (nreverse problems))))

(defun checkout-commit (dir)
  "The commit checked out at DIR, 40 lowercase hex, when DIR is the top
   level of a git checkout; otherwise NIL and why, a string. A DIR inside
   another repository is NOT read as that repository's commit."
  (flet ((git (&rest args)
           (multiple-value-bind (out err code)
               (uiop:run-program (list* "git" "-C" (namestring dir) args)
                                 :output :string :error-output :string
                                 :ignore-error-status t)
             (declare (ignore err))
             (and (eql code 0) (string-trim '(#\Newline #\Return #\Space) out)))))
    (let ((top (handler-case (git "rev-parse" "--show-toplevel") (error () nil))))
      (cond ((null top)
             (values nil (format nil "no git checkout at ~a: commit not read" (namestring dir))))
            ((not (equal (namestring (truename (uiop:ensure-directory-pathname top)))
                         (namestring (truename dir))))
             (values nil (format nil "~a is inside the checkout at ~a, not its top level: commit not read"
                                 (namestring dir) top)))
            (t (let ((head (git "rev-parse" "--verify" "HEAD^{commit}")))
                 (if (and head (= (length head) 40))
                     (values (string-downcase head) nil)
                     (values nil (format nil "the checkout at ~a has no commit" (namestring dir))))))))))

(defun pin-verdict (system pinned loaded why-unread)
  "Judge SYSTEM's LOADED commit (NIL when not read, WHY-UNREAD saying why)
   against its PINNED commit (NIL when none). Returns (values VERDICT
   MESSAGE), VERDICT :PASS, :FAIL or :SKIP. A pin given as an abbreviation
   matches the commit it begins; a commit not read is a SKIP, never a pass."
  (cond ((null pinned)
         (values :fail (format nil "DEPENDENCY-PIN ~a: no pin" system)))
        ((null loaded)
         (values :skip (format nil "DEPENDENCY-PIN ~a: ~a" system why-unread)))
        ((and (<= (length pinned) (length loaded))
              (string-equal pinned loaded :end2 (length pinned)))
         (values :pass (format nil "DEPENDENCY-PIN ~a: loaded ~a, pinned ~a" system loaded pinned)))
        (t
         (values :fail (format nil "DEPENDENCY-PIN ~a: loaded ~a, pinned ~a" system loaded pinned)))))

(defun head-file (dir)
  "Where tools/remote-gate.sh `sync' records, beside the mirror of DIR, the
   commit of the checkout it was shipped from (internal record of 2026-11-22, decision of 2026-11-22)."
  (merge-pathnames ".dependency-head" (uiop:ensure-directory-pathname dir)))

(defun recorded-head (dir)
  "The commit `sync' recorded beside DIR (HEAD-FILE): (values COMMIT NIL),
   40 lowercase hex, when the file holds one line of 40 hex digits;
   (values NIL PROBLEM), a string naming the file, when it is present but
   does not; (values NIL NIL) when there is none."
  (let ((file (head-file dir)))
    (handler-case
        (with-open-file (in file :if-does-not-exist nil)
          (if (null in)
              (values nil nil)
              (let ((lines (loop for line = (read-line in nil)
                                 while line
                                 for text = (string-trim '(#\Return #\Space #\Tab) line)
                                 unless (string= text "") collect text)))
                (if (and (= (length lines) 1)
                         (= (length (first lines)) 40)
                         (every (lambda (c) (digit-char-p c 16)) (first lines)))
                    (values (string-downcase (first lines)) nil)
                    (values nil (format nil "~a is not one line of 40 hex digits: ~s"
                                        (namestring file) lines))))))
      (error (c)
        (values nil (format nil "~a unreadable: ~a" (namestring file) c))))))

(defun loaded-commit (dir)
  "The commit of DIR as the suite judges it: (values COMMIT WHY SOURCE
   PROBLEM). Git at a checkout's top level first (SOURCE :GIT); where git
   reads none, the head `sync' recorded beside it (SOURCE :HEAD). A head
   file present but malformed is PROBLEM, a string; with neither, COMMIT
   is NIL and WHY says why, naming the head file that is not there."
  (multiple-value-bind (commit why) (checkout-commit dir)
    (if commit
        (values commit nil :git nil)
        (multiple-value-bind (head problem) (recorded-head dir)
          (cond (head (values head nil :head nil))
                (problem (values nil why nil problem))
                (t (values nil (format nil "~a; no ~a" why (namestring (head-file dir)))
                           nil nil)))))))

(defun judge-directory (system pinned dir)
  "SYSTEM, from its source directory DIR, judged against PINNED (NIL when
   none): its commit as LOADED-COMMIT reads it, by PIN-VERDICT. Returns
   (values VERDICT MESSAGE); a commit read from the head file names the
   file, and a malformed head file is refused by name."
  (multiple-value-bind (commit why source problem) (loaded-commit dir)
    (if problem
        (values :fail (format nil "DEPENDENCY-PIN ~a: ~a" system problem))
        (multiple-value-bind (verdict message) (pin-verdict system pinned commit why)
          (values verdict
                  (if (eq source :head)
                      (format nil "~a (recorded by sync in ~a)" message (namestring (head-file dir)))
                      message))))))

(defun planted-verdict-cells ()
  "The judge on planted data: (LABEL OK DETAIL) per cell. A commit equal
   to its pin or begun by it passes; another is refused naming the system
   and both commits; no pin is refused; a commit not read is a skip."
  (let ((a "97c6e217d6a6d0db0083328d8db89faf89b35f43")
        (b "4110c1d3f407d9dbbc042fa18132739591c78db8"))
    (flet ((cell (label want-verdict want-parts system pinned loaded &optional why)
             (multiple-value-bind (v msg) (pin-verdict system pinned loaded why)
               (list label
                     (and (eq v want-verdict)
                          (every (lambda (p) (search p msg)) want-parts))
                     (list v msg)))))
      (list (cell "the loaded commit equal to its pin passes" :pass '() "heddle" a a)
            (cell "a pin abbreviating the loaded commit passes" :pass '() "heddle" (subseq a 0 8) a)
            (cell "another commit is refused, the system and both commits named"
                  :fail (list "heddle" a b) "heddle" b a)
            (cell "an abbreviation of another commit is refused" :fail (list "heddle" "4110c1d") "heddle" "4110c1d" a)
            (cell "no pin is refused by name" :fail '("cl-xml-xmlns" "no pin") "cl-xml-xmlns" nil a)
            (cell "a commit not read is a skip, never a pass, the reason named"
                  :skip '("heddle" "no git checkout") "heddle" a nil "no git checkout at /x/: commit not read")))))

(defun planted-file-cells (scratch)
  "READ-PINS on pin files planted in the directory SCRATCH: (LABEL OK
   DETAIL) per cell. A complete file reads with no problem; an absent file,
   a malformed pin and a required system left out are each named."
  (flet ((plant (name text)
           (let ((p (merge-pathnames name scratch)))
             (with-open-file (out p :direction :output :if-exists :supersede)
               (write-string text out))
             p))
         (named-p (problems &rest parts)
           (some (lambda (msg) (every (lambda (p) (search p msg)) parts)) problems)))
    (let ((good (plant "good.sexp" "((:system \"cl-xml-xmlns\" :commit \"6a5a908\") (:system \"heddle\" :commit \"97c6e217d6a6d0db0083328d8db89faf89b35f43\"))"))
          (short (plant "short.sexp" "((:system \"cl-xml-xmlns\" :commit \"6a5a9\") (:system \"heddle\" :commit \"97c6e217\"))"))
          (left-out (plant "left-out.sexp" "((:system \"heddle\" :commit \"97c6e217\"))")))
      (list (multiple-value-bind (pins problems) (read-pins good)
              (list "a complete pin file reads, every system pinned, no problem"
                    (and (null problems) (equal (mapcar #'car pins) (required-systems)))
                    (list pins problems)))
            (multiple-value-bind (pins problems) (read-pins (merge-pathnames "absent.sexp" scratch))
              (list "an absent pin file is named" (and (null pins) (named-p problems "no pin file" "absent.sexp"))
                    problems))
            (multiple-value-bind (pins problems) (read-pins short)
              (declare (ignore pins))
              (list "a pin of fewer than 7 hex digits is named" (named-p problems "cl-xml-xmlns" "6a5a9" "not 7 to 40")
                    problems))
            (multiple-value-bind (pins problems) (read-pins left-out)
              (declare (ignore pins))
              (list "a required system left out is named" (named-p problems "cl-xml-xmlns" "has no pin")
                    problems))))))

(defun scratch-repository-cells (scratch)
  "The reader through git, in the directory SCRATCH: a repository of one
   commit made there, read by CHECKOUT-COMMIT and judged; (LABEL OK DETAIL)
   per cell. Its own commit pinned passes, a planted wrong pin is refused
   naming both commits, and neither a directory inside it nor one outside
   every repository is read as a commit."
  (let* ((repo (merge-pathnames "repo/" scratch))
         (inner (merge-pathnames "src/" repo))
         (bare (merge-pathnames "bare/" scratch)))
    (ensure-directories-exist inner)
    (ensure-directories-exist bare)
    (with-open-file (out (merge-pathnames "a.lisp" inner) :direction :output :if-exists :supersede)
      (write-line "(in-package #:cl-user)" out))
    (flet ((git (&rest args)
             (string-trim '(#\Newline)
                          (uiop:run-program (list* "git" "-C" (namestring repo)
                                                   "-c" "core.hooksPath=/dev/null" "-c" "commit.gpgsign=false"
                                                   "-c" "user.name=dependency-pins" "-c" "user.email=dependency-pins@invalid"
                                                   args)
                                            :output :string :error-output :string))))
      (git "init" "-q")
      (git "add" "-A")
      (git "commit" "-q" "--no-verify" "-m" "the scratch dependency")
      (let* ((made (git "log" "-1" "--format=%H"))
             (wrong (concatenate 'string (subseq made 0 39)
                                 (if (char= (char made 39) #\0) "1" "0"))))
        (multiple-value-bind (read why) (checkout-commit repo)
          (list (list "the scratch repository's commit is read as git logs it" (equal read made) (list read made why))
                (multiple-value-bind (v msg) (pin-verdict "heddle" made read why)
                  (list "its own commit pinned passes" (eq v :pass) msg))
                (multiple-value-bind (v msg) (pin-verdict "heddle" wrong read why)
                  (list "a planted wrong pin is refused, both commits named"
                        (and (eq v :fail) (search made msg) (search wrong msg) (search "heddle" msg) t)
                        msg))
                (multiple-value-bind (in-read in-why) (checkout-commit inner)
                  (list "a directory inside the repository is not read as its commit"
                        (and (null in-read) (search "not its top level" in-why) t) in-why))
                (multiple-value-bind (out-read out-why) (checkout-commit bare)
                  (list "a directory in no repository is not read"
                        (and (null out-read) (search "no git checkout" out-why) t) out-why))))))))

(defun head-file-cells (scratch)
  "The head `sync' records, in a directory made in SCRATCH with no git
   (as a mirror is): a .dependency-head planted there and judged by
   JUDGE-DIRECTORY, the path LIVE-VERDICTS takes; (LABEL OK DETAIL) per
   cell. The pin recorded passes, naming the file; a stale commit recorded
   is refused naming heddle and both commits; none is a skip naming the
   file; a malformed one is refused by name (internal record of 2026-11-22, decision of 2026-11-22)."
  (let ((dir (merge-pathnames "mirror/heddle/" scratch))
        (pin "97c6e217d6a6d0db0083328d8db89faf89b35f43")
        (stale "4110c1d3f407d9dbbc042fa18132739591c78db8"))
    (ensure-directories-exist dir)
    (flet ((plant (text)
             (with-open-file (out (head-file dir) :direction :output :if-exists :supersede)
               (write-string text out)))
           (judged (want-verdict &rest want-parts)
             (multiple-value-bind (v msg) (judge-directory "heddle" pin dir)
               (list (and (eq v want-verdict)
                          (every (lambda (p) (search p msg)) want-parts)
                          t)
                     (list v msg)))))
      (list (cons "with no head recorded, a skip naming .dependency-head, never a pass"
                  (judged :skip "heddle" ".dependency-head"))
            (progn (plant (format nil "~a~%" (string-upcase pin)))
                   (list "the head recorded is read where git reads none"
                         (equal (multiple-value-list (loaded-commit dir)) (list pin nil :head nil))
                         (multiple-value-list (loaded-commit dir))))
            (cons "the pin recorded passes, the head file named"
                  (judged :pass "heddle" pin ".dependency-head"))
            (progn (plant (format nil "~a~%" stale))
                   (cons "a stale head recorded is refused, heddle and both commits named"
                         (judged :fail "heddle" stale pin)))
            (progn (plant (format nil "~a~%~a~%" pin stale))
                   (cons "a head file that is not one 40-hex line is refused by name"
                         (judged :fail "heddle" ".dependency-head" "not one line of 40 hex")))))))

(defun live-verdicts (pins)
  "Each system of REQUIRED-SYSTEMS and SIBLING-SYSTEMS as ASDF resolves it
   in this image, judged against PINS: (SYSTEM VERDICT MESSAGE) per system.
   A required system ASDF cannot find is refused by name; a sibling ASDF
   cannot find is a SKIP by name (internal record of 2026-11-30 S2)."
  (loop for system in (append (required-systems) (sibling-systems))
        collect (let* ((found (asdf:find-system system nil))
                       (dir (and found (asdf:system-source-directory found)))
                       (pinned (cdr (assoc system pins :test #'string-equal))))
                  (cond ((and (null dir) (member system (required-systems) :test #'string=))
                         (list system :fail (format nil "DEPENDENCY-PIN ~a: ASDF finds no such system" system)))
                        ((null dir)
                         (list system :skip (format nil "DEPENDENCY-PIN ~a: ASDF finds no such system here (not needed without the systems that use it)" system)))
                        (t (multiple-value-bind (v msg) (judge-directory system pinned dir)
                             (list system v msg)))))))

;;; THE QUICKLISP PIN (internal record of 2026-11-30, decision of 2026-11-29). README says the
;;; third-party libraries come from Quicklisp; data/quicklisp-pin.sexp names
;;; the dist, its version and the release of every third-party project the
;;; gate needs (tools/quicklisp-pin.pl make), and tools/remote-gate.sh's
;;; mirror is made of those releases (tools/quicklisp-pin.pl remap). Here:
;;; the pin file read and every in-tree system's direct third-party
;;; dependency found in it; the load verdict proved on planted systems; the
;;; remap's refusals over a synthetic dist; then the loaded systems judged.

(defun quicklisp-pin-file ()
  "The tracked Quicklisp pin, in the tree the engine was loaded from."
  (merge-pathnames "data/quicklisp-pin.sexp"
                   (asdf:system-source-directory :cl-xml-vocabularies)))

(defun read-quicklisp-pin (file)
  "The pin FILE holds, a plist (:DIST :VERSION :SOURCES :RELEASES), and the
   problems found reading it, each a string: the file absent or not one
   form, no dist or version, a release without its prefix, md5 or systems,
   a project or a system pinned twice. Returns (values PIN PROBLEMS)."
  (let ((problems '()))
    (flet ((problem (fmt &rest args) (push (apply #'format nil fmt args) problems)))
      (let ((pin (handler-case (with-open-file (in file :external-format :utf-8)
                                 (let ((*read-eval* nil)) (read in)))
                   (error (e) (problem "the Quicklisp pin ~a cannot be read: ~a" (namestring file) e) nil))))
        (when pin
          (unless (and (stringp (getf pin :dist)) (stringp (getf pin :version)))
            (problem "the Quicklisp pin names no :dist and :version"))
          (let ((projects (make-hash-table :test 'equal)) (systems (make-hash-table :test 'equal)))
            (dolist (r (getf pin :releases))
              (let ((project (getf r :project)))
                (unless (and (stringp project) (stringp (getf r :prefix)) (stringp (getf r :md5))
                             (consp (getf r :systems)))
                  (problem "a pinned release lacks its project, prefix, md5 or systems: ~s" r))
                (when (gethash project projects) (problem "the project ~a is pinned twice" project))
                (setf (gethash project projects) t)
                (dolist (s (getf r :systems))
                  (when (gethash s systems) (problem "the system ~a is pinned in two releases" s))
                  (setf (gethash s systems) project))))
            (unless (getf pin :releases) (problem "the Quicklisp pin names no release"))))
        (values pin (nreverse problems))))))

(defun pinned-release (pin system)
  "The release of PIN whose :SYSTEMS holds SYSTEM, or NIL."
  (find-if (lambda (r) (member system (getf r :systems) :test #'string=)) (getf pin :releases)))

(defun pin-load-verdicts (pin loaded &key in-force)
  "The load verdict over LOADED, an alist (SYSTEM . SOURCE-DIRECTORY-NAMESTRING):
   each system PIN pins is judged by where it was loaded from — under
   /dists/DIST/software/PREFIX/ of its pinned release (Quicklisp's install,
   or the gate mirror made of one), or elsewhere. All from their release,
   one :PASS. Otherwise, when IN-FORCE (the image's dependencies were
   resolved under the pin: PIN-IN-FORCE-P), one :FAIL per system from
   elsewhere; when not (a mirror synced before the pin, a machine's own
   Quicklisp setup — the old mirror holds a few dist releases by accident,
   so their being in their place says nothing), one :SKIP with the counts,
   never a pass. Returns a list of (SYSTEM VERDICT MESSAGE)."
  (let ((in '()) (out '()))
    (loop for (system . dir) in loaded
          for r = (pinned-release pin system)
          when r
            do (if (search (format nil "/dists/~a/software/~a/" (getf pin :dist) (getf r :prefix)) dir)
                   (push system in)
                   (push (list system dir (getf r :prefix)) out)))
    (cond ((and (null in) (null out))
           (list (list nil :skip "no system the Quicklisp pin names is loaded")))
          ((null out)
           (list (list nil :pass (format nil "~d third-party system~:p from the pinned releases of ~a ~a"
                                         (length in) (getf pin :dist) (getf pin :version)))))
          (in-force
           (loop for (system dir prefix) in out
                 collect (list system :fail (format nil "~a loaded from ~a, not from its pinned release ~a, though this image's dependencies were resolved under the Quicklisp pin (~d pinned system~:p from their release)"
                                                    system dir prefix (length in)))))
          (t
           (list (list nil :skip (format nil "this image's third-party systems were not resolved under the Quicklisp pin (~a ~a): ~d of ~d from elsewhere, ~a among them (~a)"
                                         (getf pin :dist) (getf pin :version) (length out) (+ (length in) (length out))
                                         (first (first out)) (second (first out)))))))))

(defun pin-coverage-problems (pin)
  "Every direct dependency of a cl-xml-vocabularies system ASDF knows that
   is third-party — not one of this tree's systems, not a project of PIN's
   :SOURCES (the libraries README says come from elsewhere), not an SBCL
   contrib, UIOP or ASDF — must be a system of a pinned release: a
   dependency added without the pin made again is a problem, by name."
  (let ((problems '()) (sources (getf pin :sources)))
    (progn
      (asdf:map-systems
       (lambda (s)
         (let ((name (asdf:component-name s)))
           (when (eql 0 (search "cl-xml-vocabularies" name))
             (dolist (d (append (asdf:system-defsystem-depends-on s) (asdf:system-depends-on s)))
               (let ((dep (dependency-spec-name d)))
                 (when (and dep
                            (not (eql 0 (search "cl-xml-vocabularies" dep)))
                            (not (eql 0 (search "sb-" dep)))
                            (not (member dep '("uiop" "asdf") :test #'string=))
                            (not (member (subseq dep 0 (or (position #\/ dep) (length dep))) sources :test #'string=))
                            (not (pinned-release pin dep)))
                   (pushnew (format nil "~a depends on ~a, which the Quicklisp pin does not name (tools/quicklisp-pin.pl make)" name dep)
                            problems :test #'string=)))))))))
    (nreverse problems)))

(defun loaded-third-party (pin)
  "The loaded systems PIN pins, as (SYSTEM . SOURCE-DIRECTORY-NAMESTRING)."
  (loop for name in (asdf:already-loaded-systems)
        for s = (and (pinned-release pin name) (asdf:find-system name nil))
        for dir = (and s (ignore-errors (asdf:system-source-directory s)))
        when dir collect (cons name (namestring (or (probe-file dir) dir)))))

(defun pin-in-force-p (loaded &key (environment (uiop:getenv "CXV_QUICKLISP_PIN")))
  "Whether this image's dependencies were resolved under the Quicklisp pin:
   ENVIRONMENT (CXV_QUICKLISP_PIN) non-empty, or a gate mirror holding one of
   LOADED's directories (…/deps/home/… or …/deps/abs/…) with the pin it was
   remapped by beside it, …/deps/quicklisp-pin.sexp (tools/remote-gate.sh
   sync writes it, internal record of 2026-11-30)."
  (or (and environment (plusp (length environment)))
      (loop for (nil . dir) in loaded
            for at = (or (search "/deps/home/" dir) (search "/deps/abs/" dir))
            thereis (and at (probe-file (concatenate 'string (subseq dir 0 at) "/deps/quicklisp-pin.sexp"))
                         t))))

(defparameter +quicklisp-remap-cells+
  '("quicklisp pin remap: a pinned project's directory becomes its release's, an unneeded one is dropped, a :sources one kept, a release's bundled copy of another not added"
    "quicklisp pin remap: a release not installed is refused, its URL and size named"
    "quicklisp pin remap: an archive whose md5 is not the dist's is refused"
    "quicklisp pin remap: another dist version is refused")
  "The labels of QUICKLISP-PIN-CELLS' cells that run tools/quicklisp-pin.pl by
   perl: made where perl is on PATH, named skips elsewhere (internal record of 2026-12-19 S3: on
   the Windows parity stage's PATH they were absent, not skipped).")

(defun quicklisp-pin-cells (scratch &key (perl (harness-os:find-program "perl")))
  "The Quicklisp pin's judge proving itself, as (LABEL OK DETAIL) cells: the
   load verdict over planted systems (all from their release a pass; none a
   skip; some a fail naming the escape; another release of the same project
   an escape); the reader refusing a project pinned twice and a release
   without its md5; and tools/quicklisp-pin.pl remap over a synthetic dist
   in SCRATCH — the complete dist remapped (a pinned project's directory
   replaced by its release's, an unneeded Quicklisp project's dropped, a
   :SOURCES project of a Quicklisp name kept), a missing archive, a changed
   archive and another dist version each refused, the first naming the
   release's URL and size. The remap cells (+QUICKLISP-REMAP-CELLS+) need
   perl (PERL, found on PATH); without it each is (LABEL :SKIP WHY), named
   (internal record of 2026-12-19 S3: they had been absent, not skipped)."
  (let* ((pin '(:dist "quicklisp" :version "v"
                :releases ((:project "foo" :prefix "foo-1" :md5 "x" :systems ("foo" "foo/sub"))
                           (:project "bar" :prefix "bar-2" :md5 "y" :systems ("bar")))))
         (ql "/q/dists/quicklisp/software/")
         (cells '()))
    (flet ((cell (label ok detail) (push (list label ok detail) cells))
           (verdicts (loaded) (mapcar #'second (pin-load-verdicts pin loaded))))
      (let ((v (verdicts `(("foo" . ,(format nil "~afoo-1/" ql)) ("bar" . "/m/deps/abs/q/dists/quicklisp/software/bar-2/")))))
        (cell "quicklisp pin: every pinned system from its release passes" (equal v '(:pass)) v))
      (let ((v (verdicts '(("foo" . "/u/dists/ultralisp/software/someone-foo-20260101/")))))
        (cell "quicklisp pin: none from its release is one skip, never a pass" (equal v '(:skip)) v))
      (let* ((mixed `(("foo" . ,(format nil "~afoo-1/" ql)) ("bar" . "/c/.cache/qlot/bar-2/")))
             (v (pin-load-verdicts pin mixed :in-force t)))
        (cell "quicklisp pin: in force, one from elsewhere fails, by name"
              (and (equal (mapcar #'second v) '(:fail)) (equal (first (first v)) "bar")) v)
        (let ((v (mapcar #'second (pin-load-verdicts pin mixed))))
          (cell "quicklisp pin: not in force, the same load is one skip (a few releases in place by accident say nothing)"
                (equal v '(:skip)) v)))
      (let ((v (mapcar #'second (pin-load-verdicts pin `(("foo" . ,(format nil "~afoo-0/" ql)) ("bar" . ,(format nil "~abar-2/" ql)))
                                                   :in-force t))))
        (cell "quicklisp pin: another release of the pinned project is an escape" (equal v '(:fail)) v))
      (let* ((deps (merge-pathnames "mirror/deps/" scratch))
             (dir (namestring (merge-pathnames "home/x/foo-1/" deps)))
             (loaded (list (cons "foo" dir))))
        (cell "quicklisp pin: CXV_QUICKLISP_PIN puts it in force" (pin-in-force-p loaded :environment "1") nil)
        (cell "quicklisp pin: a mirror without the pin beside it is not in force"
              (not (pin-in-force-p loaded :environment nil)) nil)
        (with-open-file (s (merge-pathnames "quicklisp-pin.sexp" (ensure-directories-exist deps))
                           :direction :output :if-exists :supersede)
          (write-string "()" s))
        (cell "quicklisp pin: a mirror with the pin beside it is in force" (pin-in-force-p loaded :environment nil) nil))
      (let ((twice (merge-pathnames "pin-twice.sexp" scratch))
            (no-md5 (merge-pathnames "pin-no-md5.sexp" scratch)))
        (with-open-file (s twice :direction :output :if-exists :supersede)
          (prin1 '(:dist "quicklisp" :version "v" :releases ((:project "foo" :prefix "foo-1" :md5 "x" :systems ("foo"))
                                                             (:project "foo" :prefix "foo-2" :md5 "y" :systems ("foo2"))))
                 s))
        (with-open-file (s no-md5 :direction :output :if-exists :supersede)
          (prin1 '(:dist "quicklisp" :version "v" :releases ((:project "foo" :prefix "foo-1" :systems ("foo")))) s))
        (let ((p (nth-value 1 (read-quicklisp-pin twice))))
          (cell "quicklisp pin: a project pinned twice is refused" (some (lambda (x) (search "pinned twice" x)) p) p))
        (let ((p (nth-value 1 (read-quicklisp-pin no-md5))))
          (cell "quicklisp pin: a release without its md5 is refused" (some (lambda (x) (search "lacks" x)) p) p)))
      ;; perl on PATH, found in Lisp (internal record of 2026-12-15: it was sh -c `command -v')
      (when perl
        (require :sb-md5)
        (let* ((tool (namestring (merge-pathnames "tools/quicklisp-pin.pl"
                                                  (asdf:system-source-directory :cl-xml-vocabularies))))
               (root (uiop:ensure-directory-pathname (merge-pathnames "remap/" scratch)))
               (dist (merge-pathnames "dist/" root))
               (pinf (merge-pathnames "pin.sexp" root))
               (dirs (merge-pathnames "dirs.txt" root)))
          (labels ((put (rel text)
                     (let ((p (merge-pathnames rel root)))
                       (ensure-directories-exist p)
                       (with-open-file (s p :direction :output :if-exists :supersede) (write-string text s))
                       p))
                   (md5 (p) (format nil "~(~{~2,'0x~}~)"
                                    (coerce (funcall (find-symbol "MD5SUM-FILE" "SB-MD5") p) 'list)))
                   (truename-of (rel) (namestring (truename (merge-pathnames rel root))))
                   (remap ()
                     (multiple-value-bind (out err code)
                         (uiop:run-program (list "perl" tool "remap" (namestring pinf) (string-right-trim "/" (namestring (truename dist))))
                                           :input dirs :output :string :error-output :string :ignore-error-status t)
                       (values code out err))))
            (put "dist/distinfo.txt" (format nil "name: quicklisp~%version: 2099-01-01~%"))
            (put "dist/software/foo-1/foo.asd" "(defsystem \"foo\")")
            (put "dist/software/bar-1/sub/bar.asd" "(defsystem \"bar\")")
            ;; a copy of another project that bar bundles and the dist does not
            ;; index, as iterate's ext/trivial-backtrace/ (internal record of 2026-12-04 S4)
            (put "dist/software/bar-1/ext/foo/foo.asd" "(defsystem \"foo\")")
            (let* ((fa (put "dist/archives/foo-1.tgz" "foo archive"))
                   (ba (put "dist/archives/bar-1.tgz" "bar archive"))
                   (fm (md5 fa)) (bm (md5 ba)) (z (make-string 40 :initial-element #\0)))
              (put "dist/releases.txt"
                   (format nil "# project url size file-md5 content-sha1 prefix [system-file1..system-fileN]~%foo http://example.invalid/foo-1.tgz 11 ~a ~a foo-1 foo.asd~%bar http://example.invalid/bar-1.tgz 11 ~a ~a bar-1 sub/bar.asd~%baz http://example.invalid/baz-1.tgz 7 ~a ~a baz-1 baz.asd~%qux http://example.invalid/qux-1.tgz 7 ~a ~a qux-1 qux.asd~%"
                           fm z bm z fm z fm z))
              (put "dist/systems.txt" (format nil "# project system-file system-name [dependency1..dependencyN]~%foo foo foo bar~%bar bar bar~%baz baz baz~%qux qux qux~%"))
              (put "pin.sexp"
                   (format nil "(:dist \"quicklisp\" :version \"2099-01-01\"~% :sources (\"qux\")~% :releases~% ((:project \"bar\" :prefix \"bar-1\" :url \"http://example.invalid/bar-1.tgz\" :size 11 :md5 \"~a\" :content-sha1 \"~a\" :system-files (\"sub/bar.asd\") :systems (\"bar\"))~%  (:project \"foo\" :prefix \"foo-1\" :url \"http://example.invalid/foo-1.tgz\" :size 11 :md5 \"~a\" :content-sha1 \"~a\" :system-files (\"foo.asd\") :systems (\"foo\"))))~%"
                           bm z fm z))
              (dolist (d '("tree/other/other.asd" "tree/old-foo/foo.asd" "tree/unneeded/baz.asd" "tree/qux/qux.asd"))
                (put d "(defsystem \"x\")"))
              (put "dirs.txt" (format nil "~{~a~%~}" (mapcar #'truename-of '("tree/other/" "tree/old-foo/" "tree/unneeded/" "tree/qux/"))))
              (multiple-value-bind (code out err) (remap)
                (let ((want (mapcar #'truename-of '("tree/other/" "tree/qux/" "dist/software/bar-1/sub/" "dist/software/foo-1/")))
                      (got (uiop:split-string (string-right-trim '(#\Newline) out) :separator '(#\Newline))))
                  (cell (first +quicklisp-remap-cells+) ; the directories remapped
                        (and (eql code 0) (null (set-exclusive-or want got :test #'string=)))
                        (list code got err))))
              (delete-file ba)
              (multiple-value-bind (code out err) (remap)
                (declare (ignore out))
                (cell (second +quicklisp-remap-cells+) ; a release not installed
                      (and (eql code 1) (search "REFUSING" err) (search "http://example.invalid/bar-1.tgz" err) (search "11" err))
                      (list code err)))
              (put "dist/archives/bar-1.tgz" "bar archive")
              (put "dist/archives/foo-1.tgz" "foo archive, changed")
              (multiple-value-bind (code out err) (remap)
                (declare (ignore out))
                (cell (third +quicklisp-remap-cells+) ; an archive changed
                      (and (eql code 1) (search "foo" err)) (list code err)))
              (put "dist/archives/foo-1.tgz" "foo archive")
              (put "dist/distinfo.txt" (format nil "name: quicklisp~%version: 2098-01-01~%"))
              (multiple-value-bind (code out err) (remap)
                (declare (ignore out))
                (cell (fourth +quicklisp-remap-cells+) ; another dist version
                      (and (eql code 1) (search "REFUSING" err) (search "2098-01-01" err)) (list code err))))))))
    (unless perl
      (dolist (label +quicklisp-remap-cells+)
        (push (list label :skip "tools/quicklisp-pin.pl is run by perl, which is not on PATH (data/harness-platform.sexp :POSIX-ONLY dependency-pins)")
              cells)))
    (nreverse cells)))

;;; THE GPL BOUNDARY (internal record of 2026-11-30, decision of 2026-11-30). lwcells is GPLv3+ and its
;;; author's, not this project's; only the contrib systems of
;;; cl-xml-vocabularies-contrib.asd may need it, so that the engine and every
;;; other system stay free of it. The walk reads the .asd definitions only
;;; (FIND-SYSTEM, nothing loaded); the contrib systems are the ones whose
;;; DEFSYSTEM is in that file's text (until internal record of 2026-12-03 ASDF named
;;; cl-xml-vocabularies.asd, which loaded it, as their source file; named
;;; cl-xml-vocabularies-contrib/X now, they are that file's own).

(defun systems-reaching (target roots depends-on)
  "Each of ROOTS whose closure under DEPENDS-ON (a function of a system
   name to the names it depends on) reaches TARGET, as (ROOT . CHAIN), CHAIN
   the names from ROOT to TARGET. A cycle is not followed round."
  (let ((memo (make-hash-table :test 'equal)))
    (labels ((chain (n stack)
               (multiple-value-bind (v found) (gethash n memo)
                 (when found (return-from chain v)))
               (when (member n stack :test #'string=) (return-from chain nil))
               (setf (gethash n memo)
                     (if (string= n target)
                         (list n)
                         (loop for d in (funcall depends-on n)
                               for c = (chain d (cons n stack))
                               when c return (cons n c))))))
      (loop for r in roots
            for c = (chain r nil)
            when c collect (cons r c)))))

(defun dependency-spec-name (d)
  "The lowercase system name of D, one :depends-on entry: a feature, a
   version and a (:require NAME) unwrapped — most in-project edges are
   written (:require ...) (the trunk rule, cl-xml-vocabularies.asd), and a
   walk that dropped them would find no GPL boundary to cross. NIL for a
   spec that names nothing."
  (cond ((and (consp d) (eq (car d) :feature)) (dependency-spec-name (third d)))
        ((and (consp d) (member (car d) '(:version :require))) (dependency-spec-name (second d)))
        ((and d (or (stringp d) (symbolp d))) (string-downcase (string d)))))

(defun asdf-dependency-names (name)
  "The names of the systems NAME's definition depends on (defsystem-depends-on
   and depends-on, each read by DEPENDENCY-SPEC-NAME), or NIL for a system
   ASDF does not find."
  (let ((s (ignore-errors (asdf:find-system name nil))))
    (when s
      (remove nil (mapcar #'dependency-spec-name
                          (append (asdf:system-defsystem-depends-on s) (asdf:system-depends-on s)))))))

(defun defsystem-names-in (stream)
  "The names of the systems DEFSYSTEM forms read from STREAM define, in
   lower case. Read as LOAD-ASD reads the file (#. included: it is this
   tree's own file, already loaded). *LOAD-TRUENAME* and *LOAD-PATHNAME*
   are the file's own, as LOAD-ASD binds them, so a
   #.(merge-pathnames ... *load-truename*) in it reads as it does there: the
   gate calls this after LOAD of its file has returned, when both are NIL
   (i378: the contrib .asd's #. form then failed on NIL)."
  (let* ((file (ignore-errors (truename stream)))
         (*load-truename* file) (*load-pathname* file)
         (*package* (or (find-package "ASDF-USER") *package*)) (*read-eval* t) (names '()))
    (loop for form = (read stream nil stream)
          until (eq form stream)
          when (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "DEFSYSTEM"))
            do (push (string-downcase (string (second form))) names))
    (nreverse names)))

(defun gpl-boundary (&key (target "lwcells")
                          (contrib (merge-pathnames "cl-xml-vocabularies-contrib.asd"
                                                    (asdf:system-source-directory :cl-xml-vocabularies))))
  "The tree's systems reaching TARGET, split: (values CORE CONTRIB), each a
   list of (ROOT . CHAIN). The roots are every system ASDF knows whose name
   begins cl-xml-vocabularies, after the .asd files at the tree's top and
   one directory down are loaded; CONTRIB are the roots defined in the text
   of the file CONTRIB, CORE all the others. The boundary holds when CORE
   is empty. An .asd whose every system is already defined in this image is
   NOT loaded again: LOAD-ASD redefines a defined system, and ASDF 3.3 then
   forgets that it was loaded (COMPONENT-LOADED-P answers NIL for the gate's
   own cl-xml-vocabularies/impl), which misled the suites after this one."
  (let ((top (asdf:system-source-directory :cl-xml-vocabularies)) (roots '()))
    (dolist (a (append (directory (merge-pathnames "*.asd" top)) (directory (merge-pathnames "*/*.asd" top))))
      (let ((names (ignore-errors (with-open-file (in a) (defsystem-names-in in)))))
        (unless (and names (every #'asdf:registered-system names))
          (ignore-errors (asdf:load-asd a)))))
    (asdf:map-systems (lambda (s) (let ((n (asdf:component-name s)))
                                    (when (eql 0 (search "cl-xml-vocabularies" n)) (push n roots)))))
    (let ((contrib-names (with-open-file (in contrib) (defsystem-names-in in)))
          (core '()) (outside '()))
      (dolist (hit (systems-reaching target (sort roots #'string<) #'asdf-dependency-names))
        (if (member (car hit) contrib-names :test #'string=) (push hit outside) (push hit core)))
      (values (nreverse core) (nreverse outside)))))

(defun gpl-boundary-cells ()
  "The walk and the file reader on planted data, then the boundary on this
   tree: (LABEL OK DETAIL) per cell."
  (let ((graph '(("core" "mid") ("mid" "lwcells") ("clean" "leaf") ("loop" "loop2") ("loop2" "loop"))))
    (flet ((deps (n) (cdr (assoc n graph :test #'string=))))
      (list (let ((hits (systems-reaching "lwcells" '("core") #'deps)))
              (list "a system two steps from lwcells is caught, its chain named"
                    (equal hits '(("core" "core" "mid" "lwcells"))) hits))
            (let ((hits (systems-reaching "lwcells" '("clean" "loop") #'deps)))
              (list "a system whose closure has no lwcells (or only a cycle) is not"
                    (null hits) hits))
            (let ((names (mapcar #'dependency-spec-name
                                 '("a" #:b (:require #:c) (:version "d" "1") (:feature :sbcl (:require "e"))))))
              (list "a dependency written (:require ...) is an edge the walk follows"
                    (equal names '("a" "b" "c" "d" "e")) names))
            (let ((names (with-input-from-string (in "(asdf:defsystem #:cl-xml-vocabularies/x :depends-on (#:lwcells)) (defsystem \"cl-xml-vocabularies/y\") (defpackage #:z)")
                           (defsystem-names-in in))))
              (list "the contrib file's systems are read from its text, either spelling"
                    (equal names '("cl-xml-vocabularies/x" "cl-xml-vocabularies/y")) names))
            (multiple-value-bind (core contrib) (gpl-boundary)
              (list (format nil "GPL BOUNDARY: no system outside cl-xml-vocabularies-contrib.asd reaches lwcells (contrib systems that do: ~{~a~^, ~})"
                            (mapcar #'car contrib))
                    (and (null core) contrib t)
                    (list :core core :contrib contrib)))))))

(defun readme-lwcells-problems (text commit)
  "What README TEXT fails to tell a reader of contrib's lwcells (decision
   1155, internal record of 2026-12-01): its licence (GPLv3+), where it comes from (its
   author's repository, an https URL ending /lwcells in backquotes) and
   the commit the gate runs against, COMMIT in full. A list of strings, one
   per missing item; NIL when README says all of them."
  (let ((problems '()))
    (unless (search "lwcells" text)
      (push "README does not name lwcells" problems))
    (unless (search "GPLv3+" text)
      (push "README does not give lwcells's licence, GPLv3+" problems))
    (unless (search "/lwcells`" text)
      (push "README does not give lwcells's repository (an https URL ending /lwcells, in backquotes)" problems))
    (unless (and commit (search commit text))
      (push (format nil "README does not give the commit of lwcells the gate runs against, ~a" commit) problems))
    (nreverse problems)))

(defun readme-contrib-cells (pins)
  "The contrib statement (decision of 2026-11-30): README.md tells a reader what
   the contrib systems need — lwcells, GPLv3+, from its author's
   repository, at the commit PINS gives it — proved first on planted
   texts. (LABEL OK DETAIL) per cell."
  (let* ((planted "0123456789abcdef0123456789abcdef01234567")
         (good (format nil "`lwcells` (GPLv3+), from `https://example.invalid/author/lwcells` at `~a`" planted))
         (commit (cdr (assoc "lwcells" pins :test #'string-equal)))
         (readme (merge-pathnames "README.md" (asdf:system-source-directory :cl-xml-vocabularies)))
         (text (and (probe-file readme) (uiop:read-file-string readme))))
    (list (let ((p (readme-lwcells-problems good planted)))
            (list "a README giving lwcells's licence, repository and commit passes" (null p) p))
          (let ((p (readme-lwcells-problems good "fedcba9876543210fedcba9876543210fedcba98")))
            (list "a README naming another commit than the pin is caught" (= 1 (length p)) p))
          (let ((p (readme-lwcells-problems (remove #\` good) planted)))
            (list "a README with no repository for lwcells is caught" (= 1 (length p)) p))
          (let ((p (if text (readme-lwcells-problems text commit) (list "no README.md"))))
            (list (format nil "CONTRIB STATEMENT: README gives lwcells's licence, repository and pinned commit ~a" commit)
                  (and commit (null p)) p)))))

(defun readme-first-run-problems (text dist version)
  "What README TEXT fails to tell a stranger's first run about Quicklisp
   (internal record of 2026-12-01 S1, s1-readme.txt D1-D3): the installer's URL; the install
   naming the pinned dist's distinfo.txt — DIST at VERSION, as
   data/quicklisp-pin.sexp gives them — by :dist-url (a plain install takes
   the newest dist, and the installer's :dist-version forms another URL);
   (ql:add-to-init-file); and that (ql:update-all-dists) leaves the pin. A
   list of strings, one per missing item; NIL when README says all of them."
  (let ((problems '())
        (dist-url (format nil ":dist-url \"http://beta.quicklisp.org/dist/~a/~a/distinfo.txt\"" dist version)))
    (unless (search "https://beta.quicklisp.org/quicklisp.lisp" text)
      (push "README does not give Quicklisp's installer, https://beta.quicklisp.org/quicklisp.lisp" problems))
    (unless (search "(quicklisp-quickstart:install " text)
      (push "README does not say how to install Quicklisp, (quicklisp-quickstart:install ...)" problems))
    (unless (search dist-url text)
      (push (format nil "README does not install the pinned dist: ~a" dist-url) problems))
    (unless (search "(ql:add-to-init-file)" text)
      (push "README does not say (ql:add-to-init-file)" problems))
    (unless (search "(ql:update-all-dists)" text)
      (push "README does not warn that (ql:update-all-dists) leaves the pin" problems))
    (nreverse problems)))

(defun third-party-systems ()
  "The pinned systems that are another author's, cloned from their own
   repository and not from this repository's home: lwcells (README's
   contrib statement, decision of 2026-11-30). Every other pinned system is a
   sibling README's first run clones from the home (internal record of 2026-12-01)."
  '("lwcells"))

(defun readme-clone-names (text)
  "The system names README TEXT's first run clones (internal record of 2026-12-01, decision
   1183): the words of the `for s in ...; do' line after the line that
   reads the home from cl-xml-vocabularies.asd's :homepage. NIL when TEXT
   has no such loop."
  (let* ((home (search "home=$(sed -n 's|^ *:homepage" text))
         (for (and home (search "for s in " text :start2 home)))
         (end (and for (search "; do" text :start2 for))))
    (when end
      (remove "" (uiop:split-string (subseq text (+ for (length "for s in ")) end) :separator " ")
              :test #'string=))))

(defun readme-sibling-problems (text expected)
  "What README TEXT's first run fails to say of the unpublished siblings
   EXPECTED (system names) — decision of 2026-12-01: each is cloned from the home,
   by its system's name. The block must read the home from
   cl-xml-vocabularies.asd's :homepage (written there only:
   tools/home-url-scan.sh), clone \"$home/$s\", and its loop name each of
   EXPECTED and nothing else. A list of strings, one per missing or wrong
   item; NIL when it says all of them."
  (let ((names (readme-clone-names text))
        (problems '()))
    (if (null names)
        (push "README's first run has no clone loop after a line reading the home from cl-xml-vocabularies.asd's :homepage" problems)
        (progn
          (unless (search "/cl-xml-vocabularies\"$|\\1|p' cl-xml-vocabularies/cl-xml-vocabularies.asd)" text)
            (push "README's home line does not read cl-xml-vocabularies.asd's :homepage less /cl-xml-vocabularies" problems))
          (unless (search "git clone \"$home/$s\" \"$s\"" text)
            (push "README's loop does not clone \"$home/$s\" into \"$s\"" problems))
          (dolist (s expected)
            (unless (member s names :test #'string=)
              (push (format nil "README's clone loop does not name ~a, which data/dependency-pins.sexp pins" s) problems)))
          (dolist (s names)
            (unless (member s expected :test #'string=)
              (push (format nil "README's clone loop names ~a, which data/dependency-pins.sexp does not pin as a sibling" s)
                    problems)))))
    (nreverse problems)))

(defun asd-home-problems ()
  "Whether cl-xml-vocabularies.asd says the home README's first run reads:
   its :homepage HOME/cl-xml-vocabularies and its :source-control (:git
   HOME/cl-xml-vocabularies.git), so HOME/NAME is each sibling's repository
   by decision of 2026-12-01's naming (internal record of 2026-12-01). A list of strings; NIL when it
   does."
  (let* ((system (asdf:find-system :cl-xml-vocabularies))
         (homepage (asdf:system-homepage system))
         (suffix "/cl-xml-vocabularies")
         (problems '()))
    (unless (and (stringp homepage) (> (length homepage) (length suffix))
                 (string= suffix homepage :start2 (- (length homepage) (length suffix))))
      (push (format nil "cl-xml-vocabularies.asd's :homepage ~s does not end ~a" homepage suffix) problems))
    (unless (equal (asdf:system-source-control system) (list :git (format nil "~a.git" homepage)))
      (push (format nil "cl-xml-vocabularies.asd's :source-control ~s is not its :homepage's .git"
                    (asdf:system-source-control system))
            problems))
    (nreverse problems)))

(defun readme-sibling-cells (pins text)
  "README's first run clones each sibling (internal record of 2026-12-01, decision of 2026-12-01): the
   names README TEXT's clone loop gives are the systems PINS
   (data/dependency-pins.sexp) pins less THIRD-PARTY-SYSTEMS, and the .asd
   says the home the loop reads — proved first on planted texts (a wrong
   name, a missing one, an extra one, a loop cloning from elsewhere).
   (LABEL OK DETAIL) per cell."
  (let ((expected (remove-if (lambda (s) (member s (third-party-systems) :test #'string-equal))
                             (mapcar #'car pins))))
    (flet ((planted (names &optional (from "$home/$s"))
             (format nil "home=$(sed -n 's|^ *:homepage \"\\(.*\\)/cl-xml-vocabularies\"$|\\1|p' cl-xml-vocabularies/cl-xml-vocabularies.asd)~%for s in ~{~a~^ ~}; do~%  git clone \"~a\" \"$s\"~%done~%"
                     names from)))
      (list (let ((p (readme-sibling-problems (planted '("heddle" "cl-xmlns-svg")) '("heddle" "cl-xmlns-svg"))))
              (list "a README cloning each pinned sibling from the .asd's home passes" (null p) p))
            (let ((p (readme-sibling-problems (planted '("heddle" "cl-svg")) '("heddle" "cl-xmlns-svg"))))
              (list "a README cloning a wrong name (cl-svg for cl-xmlns-svg) is caught" (= 2 (length p)) p))
            (let ((p (readme-sibling-problems (planted '("heddle")) '("heddle" "cl-xmlns-svg"))))
              (list "a README leaving a pinned sibling out is caught" (= 1 (length p)) p))
            (let ((p (readme-sibling-problems (planted '("heddle" "cl-xmlns-svg" "lwcells")) '("heddle" "cl-xmlns-svg"))))
              (list "a README cloning a system not pinned as a sibling is caught" (= 1 (length p)) p))
            (let ((p (readme-sibling-problems (planted '("heddle" "cl-xmlns-svg") "https://example.invalid/x/$s")
                                              '("heddle" "cl-xmlns-svg"))))
              (list "a README cloning from elsewhere than the .asd's home is caught" (= 1 (length p)) p))
            (let ((p (cond ((null text) (list "no README.md"))
                           ((null expected) (list "data/dependency-pins.sexp pins no sibling"))
                           (t (readme-sibling-problems text expected)))))
              (list (format nil "FIRST RUN: README clones each pinned sibling from the .asd's home: ~{~a~^ ~}" expected)
                    (null p) p))
            (let ((p (asd-home-problems)))
              (list "FIRST RUN: cl-xml-vocabularies.asd's :homepage is HOME/cl-xml-vocabularies, its :source-control the same .git"
                    (null p) p))))))

(defun published-sibling-problems (text expected)
  "What TEXT, data/published-siblings.txt, fails of the form
   tools/bootstrap.sh reads (internal record of 2026-12-02): a line NAME COMMIT for each of
   EXPECTED (system names) and for nothing else, COMMIT 40 hex digits, every
   other line a comment from column 0. A list of strings; NIL when it
   holds. Whether the commit is published is read by cloning it: the gate
   does not."
  (let ((problems '()) (names '()))
    (dolist (line (uiop:split-string (string-right-trim '(#\Newline) text) :separator '(#\Newline)))
      (unless (eql 0 (position #\# line))
        (destructuring-bind (name &optional commit &rest more) (uiop:split-string line :separator " ")
          (push name names)
          (unless (and commit (null more) (= 40 (length commit)) (every (lambda (c) (digit-char-p c 16)) commit))
            (push (format nil "not a name and a 40-hex commit: ~s" line) problems)))))
    (dolist (s expected)
      (unless (= 1 (count s names :test #'string=))
        (push (format nil "~a is named ~d times" s (count s names :test #'string=)) problems)))
    (dolist (n names (nreverse problems))
      (unless (member n expected :test #'string=)
        (push (format nil "~s is not a sibling data/dependency-pins.sexp pins" n) problems)))))

(defparameter +bootstrap-script-cells+
  '("bootstrap.sh clones each library at its table's commit, not its newest"
    "bootstrap.sh run again refuses, naming what is there"
    "bootstrap.sh refuses where one library is there, and leaves it alone"
    "bootstrap.sh refuses a directory that does not exist"
    "bootstrap.sh keeps nothing when one library's commit cannot be checked out")
  "The labels of BOOTSTRAP-CELLS' cells that run tools/bootstrap.sh by sh:
   made on a POSIX host, named skips elsewhere (internal record of 2026-12-19 S3, internal record of 2026-12-19 F5:
   they were absent off POSIX, not skipped). One list, so a skip and its cell
   cannot name two things.")

(defun bootstrap-cells (scratch pins &key (posix (harness-os:posix-host-p)))
  "tools/bootstrap.sh (internal record of 2026-12-02, decision of 2026-12-02): its table
   (PUBLISHED-SIBLING-PROBLEMS) proved on planted texts and then read
   against PINS' siblings, README running it, and the script itself run, a
   copy of it in the directory SCRATCH beside a planted table and .asd whose
   home is two repositories made there, each pinned one commit behind its
   newest: it clones each at its commit; it refuses, changing nothing, where
   one library is there, and where all are; a commit that does not exist
   leaves the directory empty; a directory that does not exist is refused.
   No network. (LABEL OK DETAIL) per cell. The cells that run the script
   (+BOOTSTRAP-SCRIPT-CELLS+) need a POSIX host, sh being their subject:
   without one (POSIX false) each is (LABEL :SKIP WHY), named, and the table's
   and README's cells, Lisp alone, are made as anywhere (internal record of 2026-12-19 S3: off
   POSIX all nine had been absent, so a Windows run read nine fewer cells
   and no skip)."
  (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
         (base (merge-pathnames "bootstrap/" scratch))
         (expected (remove-if (lambda (s) (member s (third-party-systems) :test #'string-equal)) (mapcar #'car pins)))
         (commit "0123456789abcdef0123456789abcdef01234567"))
    (labels ((in (relative) (merge-pathnames relative base))
             (put (relative control &rest args)
               (ensure-directories-exist (in relative))
               (with-open-file (out (in relative) :direction :output :if-exists :supersede)
                 (apply #'format out control args)))
             (git (repo &rest args)
               (string-trim '(#\Newline)
                            (uiop:run-program (list* "git" "-C" (namestring repo)
                                                     "-c" "core.hooksPath=/dev/null" "-c" "commit.gpgsign=false"
                                                     "-c" "user.name=dependency-pins" "-c" "user.email=dependency-pins@invalid"
                                                     args)
                                              :output :string :error-output :string)))
             (library (name)
               ;; its first commit, one behind its newest
               (let ((repo (in (format nil "home/~a/" name))))
                 (put (format nil "home/~a/a.lisp" name) "1")
                 (git repo "init" "-q")
                 (git repo "add" "-A")
                 (git repo "commit" "-q" "--no-verify" "-m" "first")
                 (prog1 (git repo "rev-parse" "HEAD")
                   (put (format nil "home/~a/a.lisp" name) "2")
                   (git repo "commit" "-q" "--no-verify" "-a" "-m" "second"))))
             (entries (dir)
               ;; ls -A's names, in Lisp (internal record of 2026-12-15)
               (harness-os:directory-entry-names (in dir)))
             (bootstrap (dir)
               ;; its exit code and all it printed
               (multiple-value-bind (out err code)
                   (uiop:run-program (list "sh" (namestring (in "engine/tools/bootstrap.sh")) (namestring (in dir)))
                                     :output :string :error-output :output :ignore-error-status t)
                 (declare (ignore err))
                 (values code out)))
             (script-cells ()
               ;; the script run, in +BOOTSTRAP-SCRIPT-CELLS+' order
               (destructuring-bind (l-fresh l-again l-one-there l-no-directory l-bad-commit) +bootstrap-script-cells+
                 (put "engine/cl-xml-vocabularies.asd" "  :homepage \"~ahome/cl-xml-vocabularies\"~%" (namestring base))
                 (ensure-directories-exist (in "engine/tools/"))
                 (uiop:copy-file (merge-pathnames "tools/bootstrap.sh" root) (in "engine/tools/bootstrap.sh"))
                 (dolist (dir '("fresh/" "one-there/" "bad-commit/")) (ensure-directories-exist (in dir)))
                 (put "one-there/two/mine" "mine")
                 (let ((one (library "one")) (two (library "two")))
                   (put "engine/data/published-siblings.txt" "# planted~%one ~a~%two ~a~%" one two)
                   (list
                    (multiple-value-bind (code out) (bootstrap "fresh/")
                      (list l-fresh
                            (and (eql code 0) (equal '("one" "two") (entries "fresh/"))
                                 (equal one (git (in "fresh/one/") "rev-parse" "HEAD"))
                                 (equal two (git (in "fresh/two/") "rev-parse" "HEAD")))
                            (list code out)))
                    (multiple-value-bind (code out) (bootstrap "fresh/")
                      (list l-again
                            (and (eql code 2) (search "nothing cloned: one two" out) (equal '("one" "two") (entries "fresh/")) t)
                            (list code out)))
                    (multiple-value-bind (code out) (bootstrap "one-there/")
                      (list l-one-there
                            (and (eql code 2) (search "nothing cloned: two" out)
                                 (equal '("two") (entries "one-there/")) (equal '("mine") (entries "one-there/two/")))
                            (list code out)))
                    (multiple-value-bind (code out) (bootstrap "no-such-directory/")
                      (list l-no-directory (eql code 2) (list code out)))
                    (progn
                      (put "engine/data/published-siblings.txt" "one ~a~%two ~a~%" one commit)
                      (multiple-value-bind (code out) (bootstrap "bad-commit/")
                        (list l-bad-commit
                              (and (eql code 1) (null (entries "bad-commit/")))
                              (list code out)))))))))
      (append
       (list
        (let ((p (published-sibling-problems (format nil "# c~%a ~a~%b ~a~%" commit commit) '("a" "b"))))
          (list "a table naming each sibling and its commit passes" (null p) p))
        (let ((p (list (published-sibling-problems (format nil "a ~a~%" commit) '("a" "b"))
                       (published-sibling-problems (format nil "a ~a~%c ~a~%" commit commit) '("a"))
                       (published-sibling-problems (format nil "a ~a~%" (subseq commit 1)) '("a")))))
          (list "a table leaving a sibling out, naming another, or with a short commit is caught"
                (every (lambda (x) (= 1 (length x))) p) p)))
       (if posix
           (script-cells)
           (mapcar (lambda (label)
                     (list label :skip "tools/bootstrap.sh is run by sh, which needs a POSIX host (data/harness-platform.sexp :POSIX-ONLY dependency-pins)"))
                   +bootstrap-script-cells+))
       (list
        (let ((p (published-sibling-problems (uiop:read-file-string (merge-pathnames "data/published-siblings.txt" root))
                                             expected)))
          (list (format nil "BOOTSTRAP: data/published-siblings.txt gives a commit for each of ~{~a~^ ~}" expected) (null p) p))
        (list "BOOTSTRAP: README's install runs tools/bootstrap.sh"
              (and (search "sh cl-xml-vocabularies/tools/bootstrap.sh" (uiop:read-file-string (merge-pathnames "README.md" root)))
                   t)
              nil))))))

(defun readme-first-run-cells (pin pins)
  "README's first run (internal record of 2026-12-01): the install it gives names the dist and
   version PIN (data/quicklisp-pin.sexp) holds, so a pin moved without
   README is red — proved first on planted texts; then its clone loop names
   the siblings PINS (data/dependency-pins.sexp) pins
   (README-SIBLING-CELLS, internal record of 2026-12-01). (LABEL OK DETAIL) per cell."
  (let* ((good (concatenate 'string
                            "curl -O https://beta.quicklisp.org/quicklisp.lisp "
                            "(quicklisp-quickstart:install :dist-url \"http://beta.quicklisp.org/dist/q/1999-01-01/distinfo.txt\") "
                            "(ql:add-to-init-file) (ql:update-all-dists)"))
         (readme (merge-pathnames "README.md" (asdf:system-source-directory :cl-xml-vocabularies)))
         (text (and (probe-file readme) (uiop:read-file-string readme)))
         (dist (getf pin :dist))
         (version (getf pin :version)))
    (list* (let ((p (readme-first-run-problems good "q" "1999-01-01")))
            (list "a README giving the installer, the pinned dist's URL, add-to-init-file and the update warning passes" (null p) p))
          (let ((p (readme-first-run-problems good "q" "2000-02-02")))
            (list "a README installing another dist version than the pin is caught" (= 1 (length p)) p))
          (let* ((at (search ":dist-url" good))
                 (p (readme-first-run-problems
                     (concatenate 'string (subseq good 0 at) ":dist-version" (subseq good (+ at (length ":dist-url"))))
                     "q" "1999-01-01")))
            (list "a README installing by :dist-version (another URL than the dist's) is caught" (= 1 (length p)) p))
          (let ((p (if text (readme-first-run-problems text dist version) (list "no README.md"))))
            (list (format nil "FIRST RUN: README installs Quicklisp at the pinned dist ~a ~a" dist version)
                  (and dist version (null p)) p))
          (readme-sibling-cells pins text))))

(defun sbcl-dependence-cells ()
  "SBCL itself, pinned (internal record of 2026-12-02, decision of 2026-12-02): the cells of
   tools/sbcl-dependence.lisp, loaded from the tree being gated — the
   running SBCL's version against data/sbcl-dependence.sexp's pin (another
   version a NOTE, never a failure), every census name against this image
   (a missing one FAILS, naming the files that read it), the census
   against the trees and docs/sbcl-dependence.md against its rendering.
   (KEY VERDICT MESSAGE) each; a tool that does not run is one failure."
  (let ((tool (merge-pathnames "tools/sbcl-dependence.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
    (handler-case
        (progn (load tool)
               (funcall (find-symbol "CELLS" "CL-XML-VOCABULARIES/SBCL-DEPENDENCE")))
      (error (c)
        (list (list "sbcl-dependence" :fail
                    (format nil "~a did not run: ~a" (namestring tool) c)))))))

(defun dist-readiness-cells ()
  "What a dist built from this repository indexes (internal record of 2026-12-02, decision
   1213): the cells of tools/dist-readiness.lisp, loaded from the tree being
   gated — the index reproduction on planted trees, then this tree read as
   Ultralisp's check reads it (each .asd attributed its own systems only,
   every one with :author, :description and :license) and a tier system
   found by name from an empty registry. (KEY VERDICT MESSAGE) each; a tool
   that does not run is one failure."
  (let ((tool (merge-pathnames "tools/dist-readiness.lisp"
                               (asdf:system-source-directory :cl-xml-vocabularies))))
    (handler-case
        (progn (load tool)
               (funcall (find-symbol "CELLS" "CL-XML-VOCABULARIES/DIST-READINESS")))
      (error (c)
        (list (list "dist-readiness" :fail
                    (format nil "~a did not run: ~a" (namestring tool) c)))))))

(defun host-rule-report (&optional (stream *standard-output*))
  "Decision of 2026-12-09's rule, REPORT-ONLY (internal record of 2026-12-09): \"src/ names no SB- package
   outside the SBCL backend\" (docs/design/ccl-compatibility-layer.md). The
   ledger the moves work from — per concern, the src/ sites outside
   src/host/facade.lisp that name an SB- package, and the census names each
   reaches (SBCL-DEPENDENCE:RULE-LEDGER) — written to STREAM. It never fails:
   the result is one (KEY :NOTE MESSAGE), its message the totals, counted a
   pass by RUN, or a :NOTE saying why no ledger was read. When the moves are
   done the rule becomes a failing cell (a later plan's)."
  (handler-case
      (let ((ledger (funcall (find-symbol "RULE-LEDGER" "CL-XML-VOCABULARIES/SBCL-DEPENDENCE")))
            (sites '()) (files '()) (names '()))
        (format stream "~&  dependency-pins RULE (report-only, decision of 2026-12-09): src/ sites naming an SB- package outside the SBCL backend, by concern~%")
        (loop for (nil title concern-sites concern-names concern-files) in ledger
              do (setf sites (union sites (mapcar #'car concern-sites) :test #'equal)
                       files (union files concern-files :test #'equal)
                       names (union names concern-names :test #'equal))
                 (format stream "~&    ~a: ~d site~:p, ~d name~:p, ~d file~:p~%"
                         title (length concern-sites) (length concern-names) (length concern-files))
                 (loop for (site . site-names) in concern-sites
                       do (format stream "~&      ~a  ~{~a~^ ~}~%" site site-names)))
        (let ((message (format nil "RULE (report-only, decision of 2026-12-09): ~d src/ site~:p in ~d file~:p name ~d SB- name~:p outside the SBCL backend, in ~d concern~:p"
                               (length sites) (length files) (length names) (length ledger))))
          (format stream "~&  dependency-pins ~a~%" message)
          (list (list "host-rule" :note message))))
    (error (c)
      (list (list "host-rule" :note (format nil "RULE (report-only, decision of 2026-12-09): no ledger read: ~a" c))))))

(defun host-alias-cells (scratch)
  "The implementation layer's one-release alias (internal record of 2026-12-09, decision of 2026-12-09),
   shipped in 0.1.0 and REMOVED IN 0.2.0 (internal record of 2026-12-14): these cells hold that it
   is gone. No package is named CL-XML-VOCABULARIES/SBCL (the layer's package
   no longer answers to it); no package that reaches the layer by the local
   nickname HOST reaches it by SBCL as well; a file written sbcl:NAME (in an
   engine package) does not read; ASDF finds no system
   cl-xml-vocabularies/sbcl. (LABEL OK DETAIL) each."
  (let* ((host (find-package "CL-XML-VOCABULARIES/HOST"))
         (usage (and host (find-symbol "DYNAMIC-USAGE" host)))
         (engine (remove-if-not
                  (lambda (p)
                    (let ((*package* p))
                      (eq usage (ignore-errors (read-from-string "host:dynamic-usage")))))
                  (list-all-packages)))
         (stale (remove-if-not
                 (lambda (p)
                   (let ((*package* p))
                     (eq usage (ignore-errors (read-from-string "sbcl:dynamic-usage")))))
                 engine))
         (file (merge-pathnames "alias.lisp" scratch))
         (alias (asdf:find-system "cl-xml-vocabularies/sbcl" nil)))
    (list
     (list "host alias removed: no package is named CL-XML-VOCABULARIES/SBCL"
           (and host (null (find-package "CL-XML-VOCABULARIES/SBCL")))
           (list host (find-package "CL-XML-VOCABULARIES/SBCL")))
     (list "host alias removed: no package with the local nickname HOST has SBCL too"
           (and engine (null stale))
           (list (length engine) (mapcar #'package-name stale)))
     (list "host alias removed: a file written sbcl:NAME does not read"
           (and engine
                (progn
                  (with-open-file (s file :direction :output :if-exists :supersede)
                    (format s "(sbcl:dynamic-usage)~%"))
                  (with-open-file (s file)
                    (let ((*package* (first engine)))
                      (null (ignore-errors (read s) t))))))
           (list (and engine (package-name (first engine))) (namestring file)))
     (list "host alias removed: ASDF finds no system cl-xml-vocabularies/sbcl"
           (null alias)
           alias))))

(defun run (&key (file (pins-file)) (quicklisp-file (quicklisp-pin-file)) (stream *standard-output*))
  "The gate suite dependency-pins: the judge's own cells (planted verdicts,
   planted pin files, a scratch git repository, planted head files, the
   Quicklisp pin's planted cells, the GPL boundary's planted cells and its
   walk over this tree: internal record of 2026-11-30), then the pin file FILE read and each
   pinned system's loaded commit judged; then the Quicklisp pin
   QUICKLISP-FILE read (one cell), every in-tree system's direct
   third-party dependency found in it, and the loaded third-party systems
   judged by PIN-LOAD-VERDICTS (internal record of 2026-11-30). Every problem reading either
   file fails by name. Returns (values PASS FAIL SKIP)."
  (let ((pass 0) (fail 0) (skip 0)
        (scratch (uiop:ensure-directory-pathname
                  (merge-pathnames (format nil "dependency-pins-~d-~d" (get-universal-time) (random 1000000))
                                   (uiop:temporary-directory)))))
    (ensure-directories-exist scratch)
    (unwind-protect
         (dolist (c (append (planted-verdict-cells) (planted-file-cells scratch)
                            (scratch-repository-cells scratch) (head-file-cells scratch)
                            (quicklisp-pin-cells scratch) (gpl-boundary-cells)
                            ;; ABOUT THE SCRIPT: bootstrap.sh, run by sh
                            ;; (internal record of 2026-12-15); off POSIX its script cells are
                            ;; named skips (internal record of 2026-12-19 S3)
                            (bootstrap-cells scratch (read-pins file))
                            (host-alias-cells scratch)))
           (destructuring-bind (label ok detail) c
             (cond ((eq ok :skip)
                    (incf skip)
                    (format stream "~&  dependency-pins SKIP ~a: ~a~%" label detail))
                   (ok (incf pass))
                   (t (incf fail)
                      (format stream "~&  dependency-pins FAIL ~a~%    ~s~%" label detail)))))
      (harness-os:delete-tree scratch))
    (multiple-value-bind (pins problems) (read-pins file)
      (dolist (p problems)
        (incf fail)
        (format stream "~&  dependency-pins FAIL ~a~%" p))
      (loop for (nil verdict message) in (live-verdicts pins)
            do (ecase verdict
                 (:pass (incf pass) (format stream "~&  ~a~%" message))
                 (:skip (incf skip) (format stream "~&  dependency-pins SKIP ~a~%" message))
                 (:fail (incf fail) (format stream "~&  dependency-pins FAIL ~a~%" message))))
      ;; the contrib statement: README says what lwcells is, where it
      ;; comes from and at which pinned commit (decision of 2026-11-30, internal record of 2026-12-01)
      (loop for (label ok detail) in (readme-contrib-cells pins)
            do (if ok
                   (incf pass)
                   (progn (incf fail)
                          (format stream "~&  dependency-pins FAIL ~a~%    ~s~%" label detail))))
      ;; a pin nothing judges is a pin in name only (internal record of 2026-11-30 S2)
      (loop for (system . nil) in pins
            unless (member system (append (required-systems) (sibling-systems)) :test #'string-equal)
              do (incf fail)
                 (format stream "~&  dependency-pins FAIL ~a is pinned in ~a but judged by no cell (REQUIRED-SYSTEMS, SIBLING-SYSTEMS)~%"
                         system (namestring file))))
    (multiple-value-bind (pin problems) (read-quicklisp-pin quicklisp-file)
      (dolist (p (append problems (and pin (pin-coverage-problems pin))))
        (incf fail)
        (format stream "~&  dependency-pins FAIL ~a~%" p))
      (when pin
        (incf pass)
        ;; README's first run installs Quicklisp at this pin's dist (internal record of 2026-12-01)
        (loop for (label ok detail) in (readme-first-run-cells pin (read-pins file))
              do (if ok
                     (incf pass)
                     (progn (incf fail)
                            (format stream "~&  dependency-pins FAIL ~a~%    ~s~%" label detail))))
        (loop with loaded = (loaded-third-party pin)
              for (nil verdict message) in (pin-load-verdicts pin loaded :in-force (pin-in-force-p loaded))
              do (ecase verdict
                   (:pass (incf pass) (format stream "~&  ~a~%" message))
                   (:skip (incf skip) (format stream "~&  dependency-pins SKIP ~a~%" message))
                   (:fail (incf fail) (format stream "~&  dependency-pins FAIL ~a~%" message))))))
    ;; SBCL itself (internal record of 2026-12-02): the version line always printed, a NOTE
    ;; counted a pass, a failure naming the files that read the name
    (loop for (key verdict message) in (sbcl-dependence-cells)
          do (ecase verdict
               (:pass (incf pass)
                (when (equal key "sbcl-version") (format stream "~&  ~a~%" message)))
               (:note (incf pass) (format stream "~&  dependency-pins NOTE ~a~%" message))
               (:skip (incf skip) (format stream "~&  dependency-pins SKIP ~a~%" message))
               (:fail (incf fail) (format stream "~&  dependency-pins FAIL ~a~%" message))))
    ;; decision of 2026-12-09's rule, report-only (internal record of 2026-12-09): the ledger printed,
    ;; one NOTE counted a pass, never a failure
    (incf pass (length (host-rule-report stream)))
    ;; what a dist indexes (internal record of 2026-12-02): the index line always printed
    (loop for (key verdict message) in (dist-readiness-cells)
          do (ecase verdict
               (:pass (incf pass)
                (when (equal key "dist-index") (format stream "~&  ~a~%" message)))
               (:fail (incf fail) (format stream "~&  dependency-pins FAIL ~a~%" message))))
    (format stream "~&  dependency-pins: ~d pass, ~d fail, ~d skip~%" pass fail skip)
    (values pass fail skip)))

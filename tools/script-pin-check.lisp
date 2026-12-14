;;;; tools/script-pin-check.lisp — does every sbcl script pin the source
;;;; registry to its own checkout?
;;;;
;;;; WHAT IT GUARDS. A tools/*.sh that runs sbcl `cd`s to the project
;;;; root, and that is not the same as choosing a TREE: paths inside the
;;;; Lisp are resolved by asdf:system-source-directory, so ASDF decides
;;;; which checkout is read and written. From a git worktree it finds the
;;;; system in the PRIMARY one.
;;;;
;;;; WHY A GUARD AND NOT JUST THE FIX. Measured 2026-09-02: eleven of the
;;;; twelve scripts were unpinned, and the one that was pinned —
;;;; clone-gate.sh — is the single script explicitly ABOUT running
;;;; outside the primary tree. The idiom was known and applied exactly
;;;; where the need was obvious, which is how the other eleven stayed
;;;; wrong for as long as nobody ran them from a worktree. Fixing them
;;;; without this leaves script number thirteen to arrive unpinned.
;;;;
;;;; AND THE FAILURE IS SILENT, WHICH IS WHY IT IS WORTH A SUITE. The
;;;; loud form crashes with FILE-DOES-NOT-EXIST naming a primary-tree
;;;; path. The quiet form is worse: once a file exists in both trees,
;;;; `spec-convert.sh --check` READS THE PRIMARY COPY AND REPORTS PASS.
;;;; Perturbing only the worktree's specs/xpath-datamodel-rec31.xml,
;;;; unpinned printed `body byte-identical` where pinned printed
;;;; `differs at byte 639438`. Four of these scripts WRITE tracked
;;;; artefacts, so unpinned they regenerate the primary tree's copies —
;;;; which is how a session gates green on a tree it never wrote.
;;;;
;;;; THE EXEMPTION IS CHECKED, NOT TRUSTED. *EXEMPT* names scripts that
;;;; genuinely resolve nothing through ASDF, with the reason. Each entry
;;;; costs TWO checks rather than buying silence: the file still exists,
;;;; and neither it nor any .lisp it loads mentions ASDF at all. So an
;;;; exemption cannot outlive the fact that justified it — add
;;;; `asdf:load-system` to an exempt script's Lisp and this goes red.
;;;;
;;;; NO ENGINE DEPENDENCY. It reads files and nothing else, so it still
;;;; answers on a tree where the engine does not load — which is exactly
;;;; the tree someone is most likely to be running a generator against.

(defpackage #:script-pins
  (:use #:cl)
  (:export #:check #:*exempt*))

(in-package #:script-pins)

(defparameter *exempt*
  '(("check-context-citations.sh"
     . "loads its Lisp by ABSOLUTE path under --no-sysinit --no-userinit,
        and that file has no ASDF reference, so nothing in it resolves
        through a source registry. Pinning it would assert a dependency
        it does not have."))
  "Scripts that run sbcl and need no pin, with the reason each does not.
   Enumerated, so adding a script is a decision somebody makes on purpose
   and this suite's total moves by a known amount when they do.")

(defparameter *asdf-markers*
  '("asdf:" "load-system" "system-source-directory")
  "Text that means a file resolves paths through ASDF. Deliberately
   coarse: this decides whether an EXEMPTION is still honest, and the
   safe error is to over-report a dependency, not to miss one.")

(defun root ()
  (asdf:system-source-directory :cl-xml-vocabularies))

(defun slurp (path)
  (with-open-file (s path :external-format :utf-8 :if-does-not-exist nil)
    (when s
      (let ((out (make-string (file-length s))))
        (subseq out 0 (read-sequence out s))))))

(defun contains (haystack needle)
  (and haystack (search needle haystack) t))

(defun runs-sbcl-p (text)
  (or (contains text "sbcl ") (contains text "$SBCL") (contains text "sbcl\\")))

(defun derived-registry-p (text)
  "Does TEXT define a shell function whose body lists the checkout's TRACKED
   .asd files (git ls-files over '*.asd') and call it in a command
   substitution? That is the DERIVED registry (tools/play-worktree.sh's
   asd_registry, internal record of 2026-11-22, decision of 2026-11-20): the directories that hold the
   checkout's tracked .asd files and the inherited configuration — the
   tree form's own checkout without its scan, and without an untracked
   nested checkout's or a symlinked directory's .asd. As coarse as the
   closed-registry clause: it does not follow the value from the
   substitution to the assignment."
  (loop for at = (search "() {" text) then (search "() {" text :start2 (1+ at))
        while at
        thereis (let* ((bol (1+ (or (position #\Newline text :end at :from-end t) -1)))
                       (fn (subseq text bol at))
                       (end (or (search (format nil "~%}") text :start2 at) (length text)))
                       (body (subseq text at end)))
                  (and (plusp (length fn))
                       (every (lambda (c) (or (alphanumericp c) (char= c #\_))) fn)
                       (contains body "ls-files")
                       (contains body "'*.asd'")
                       (contains text (format nil "$(~a " fn))))))

(defun pins-p (text)
  "A pin is an ASSIGNMENT carrying the recursive-plus-inherit form. The
   bare name is not enough: it appears in prose in these files, and a
   guard that accepts a mention would pass a script that only explains
   the idea.

   A CLOSED registry pins too: one the script builds as a source-registry
   form ending :IGNORE-INHERITED-CONFIGURATION and assigns, so nothing
   but the trees it names can resolve — stricter than the recursive-plus-
   inherit form, which adds the inherited configuration back
   (tools/dependency-map.sh, afl-tiers D5; m16i, 2026-10-24).

   A DERIVED registry pins too: one assigned from a function of the
   script's own that registers the directories of the checkout's tracked
   .asd files (DERIVED-REGISTRY-P; tools/play-worktree.sh, internal record of 2026-11-22)."
  (let ((at (search "CL_SOURCE_REGISTRY=" text)))
    (and at (or (contains (subseq text at (min (length text) (+ at 200))) "//:")
                (and (contains text "(:source-registry")
                     (contains text ":ignore-inherited-configuration"))
                (derived-registry-p text)))))

(defun loaded-lisp-files (text dir)
  "The .lisp files a script names, resolved in DIR. Enough to follow one
   level, which is where an exempt script's ASDF use would hide."
  (let ((out nil) (i 0))
    (loop while (setf i (search ".lisp" text :start2 i))
          do (let* ((start (or (position-if (lambda (c) (member c '(#\Space #\" #\' #\/ #\$))) text
                                            :end i :from-end t)
                               0))
                    (name (subseq text (1+ start) (+ i 5))))
               ;; Only files that EXIST. The scan is a substring sweep for
               ;; `.lisp' and will propose names that are fragments of
               ;; prose; keeping those would make the detail line claim a
               ;; larger reading than actually happened.
               (let ((path (and (plusp (length name)) (merge-pathnames name dir))))
                 (when (and path (probe-file path))
                   (pushnew path out :test #'equal)))
               (incf i 5)))
    out))

(defun check (&key verbose)
  "Assert every sbcl-running tools/*.sh pins the source registry, or is
   exempt for a reason that still holds. Returns (values PASS FAIL SKIP)."
  (let ((pass 0) (fail 0) (skip 0)
        (dir (merge-pathnames "tools/" (root))))
    (flet ((note (ok name detail)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok))
               (format t "~&  ~:[FAIL~;pass~]  script-pins ~A — ~A~%" ok name detail))))
      (let ((scripts (sort (remove-if-not
                            (lambda (p) (equal (pathname-type p) "sh"))
                            (directory (merge-pathnames "*.sh" dir)))
                           #'string< :key #'file-namestring))
            (sbcl-count 0))
        (dolist (p scripts)
          (let* ((name (file-namestring p))
                 (text (slurp p)))
            (when (runs-sbcl-p text)
              (incf sbcl-count)
              (let ((exempt (assoc name *exempt* :test #'string=)))
                (cond
                  (exempt
                   (note t name "exempt — see *EXEMPT*"))
                  (t
                   (note (pins-p text) name
                         (if (pins-p text)
                             "pins CL_SOURCE_REGISTRY"
                             "runs sbcl and does NOT pin CL_SOURCE_REGISTRY — from a worktree ASDF will resolve paths in the PRIMARY tree"))))))))
        ;; a suite whose subject silently emptied reports pass 0 and looks green
        (note (plusp sbcl-count) "scripts-found"
              (format nil "~D of ~D script~:P run sbcl" sbcl-count (length scripts))))
      ;; the derived form, both ways (internal record of 2026-11-22): from the tracked .asd
      ;; files it pins; from a find(1) over the tree, which sees untracked
      ;; nested checkouts and symlinked directories, it does not
      (let ((good (format nil "reg_of() {~%  git -C \"$1\" ls-files -- '*.asd' | sed -e 's|[^/]*$||'~%}~%reg=$(reg_of \"$WT\")~%CL_SOURCE_REGISTRY=\"$reg\" sbcl~%"))
            (bad (format nil "reg_of() {~%  find -L \"$1\" -name '*.asd' | sed -e 's|[^/]*$||'~%}~%reg=$(reg_of \"$WT\")~%CL_SOURCE_REGISTRY=\"$reg\" sbcl~%")))
        (note (pins-p good) "derived-form tracked"
              "a registry of the tracked .asd files' directories pins")
        (note (not (pins-p bad)) "derived-form find"
              "a registry from find(1) over the tree is no pin"))
      ;; every exemption still names a file, and still tells the truth
      (dolist (entry *exempt*)
        (let* ((name (car entry))
               (path (merge-pathnames name dir))
               (text (slurp path)))
          (note (and text t) (format nil "~A exists" name)
                (if text "the exempted script is still here"
                    "EXEMPTED SCRIPT IS GONE — delete the *EXEMPT* entry"))
          (when text
            (let* ((files (cons path (loaded-lisp-files text dir)))
                   (guilty (remove-if-not
                            (lambda (f)
                              (let ((tx (slurp f)))
                                (some (lambda (m) (contains tx m)) *asdf-markers*)))
                            files)))
              (note (null guilty) (format nil "~A resolves no ASDF" name)
                    (if guilty
                        (format nil "EXEMPTION IS STALE: ~A references ASDF, so it DOES resolve through a source registry and must pin"
                                (file-namestring (first guilty)))
                        (format nil "neither it nor the ~D file~:P it loads mention ASDF"
                                (1- (length files))))))))))
    (values pass fail skip)))

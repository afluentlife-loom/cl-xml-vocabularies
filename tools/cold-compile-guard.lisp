;;;; tools/cold-compile-guard.lisp — a cold compile emits no "undefined
;;;; variable" warning.
;;;;
;;;; THE CLASS. A docstring containing an unescaped `"` terminates the
;;;; string early, and the words after it are read as free-variable
;;;; FORMS in the function body. SBCL never signals at runtime — the
;;;; unused SYMBOL-VALUE reads are flushed as dead code — so the damage
;;;; is silent: (documentation fn 'function) is truncated, and a
;;;; stricter compiler would refuse the file. Its sibling is the special
;;;; variable DEFVAR'd after its first reader in load order: harmless
;;;; for a free reference (assumed special), and a silent LEXICAL
;;;; binding for a LET of the same name. Both compile as one warning —
;;;; `undefined variable: X` — and only on a COLD compile: a working
;;;; checkout's FASL cache hides every instance, which is how three
;;;; docstrings and thirteen forward references had accumulated when
;;;; the names-as-symbols rung-2 review (31bd40e) verified a staged
;;;; state in a local clone and met the first one (2026-08-22).
;;;;
;;;; THE LEXICAL BINDING (internal record of 2026-11-09, 2026-11-09). "Both compile as one
;;;; warning" holds only when the special is also read free before its
;;;; DEFVAR. A LET of it alone warns only in STYLE —
;;;; SB-KERNEL:ASTERISKS-AROUND-LEXICAL-VARIABLE-NAME, "using the lexical
;;;; binding of the symbol *X*, not the dynamic binding" — and the guard
;;;; was green on it (internal record of 2026-11-09's parent compile-stylesheet-rust had three).
;;;; Checks 1 and 3 now count that warning red too, never allowlisted:
;;;; check 1's handler sits outside COMPILE-FILE and sees it in every system
;;;; and standalone compile; check 3's cells record it beside the full
;;;; WARNINGs. Check 2 records no warning of any kind.
;;;;
;;;; THE CHECK. A child SBCL — the runtime this image runs on — compiles
;;;; the gate's systems from the SAME source tree this image loaded
;;;; into a scratch FASL directory (every FASL the child compiles goes
;;;; there, by the gate's one owner of a child's translation, decision of 2026-11-09,
;;;; internal record of 2026-11-14; the project tree's cold, the dependencies' seeded from this
;;;; image's cache and never written back to it), under a handler
;;;; that reports every WARNING naming an undefined variable. Expected
;;;; count: zero. A child process rather than (asdf:compile-system
;;;; :force t) here because the point is a cold cache, and because
;;;; recompiling the engine underneath a running gate is not a thing
;;;; to do to it. Measured 2026-08-22: the engine compiles cold in
;;;; 5.4 s, the test systems in 2.5 s; the whole check was ~12 s then,
;;;; nine systems in one child (what it costs now: COST, below).
;;;;
;;;; THE SECOND CHECK — ISOLATION (added 2026-08-30). Loading every
;;;; system in ONE child answers "does the tree compile", which is not
;;;; the same question as "does each system compile from the
;;;; dependencies it declares". A system whose .asd under-declares is
;;;; invisible in a shared image, because whatever it forgot to name was
;;;; already loaded by a sibling. So each system also gets its OWN child,
;;;; loaded with `:force` on itself alone — dependencies come warm from
;;;; the scratch cache the first check just filled, the system under test
;;;; recompiles from source, and nothing but its declared closure is
;;;; present to satisfy it.
;;;;
;;;; This is not hypothetical. It is why /xinclude could sit unloadable
;;;; for twelve days through a green gate: standalone it died with
;;;; `Package STP does not exist`, but inside /impl it compiled fine,
;;;; because /impl reaches cxml-stp through /xquery — which declares it
;;;; deliberately and temporarily. The gate DID compile that file every
;;;; run. It just never compiled it alone. And on its first run this
;;;; check found a SECOND instance nobody was looking for: /xpath-fn
;;;; calls cl-xml-vocabularies/parser:parse-xpath without declaring
;;;; /xpath-syntax.
;;;;
;;;; Measured 2026-08-30: 53 systems, ~61 s for the whole isolation pass
;;;; with a warm scratch cache.
;;;;
;;;; THE THIRD CHECK — THE TOOLS/ FILES THE GATE LOADS (internal record of 2026-11-09,
;;;; 2026-11-09). The first check compiles systems and seven named
;;;; standalone files; the gate also LOADs a hundred tools/ files that
;;;; belong to no system, and a full WARNING in one of them
;;;; (emit-swift's +FO-PREFIX-NAMESPACES+, read before its DEFPARAMETER;
;;;; internal record of 2026-11-09) went through a green gate. The set is DERIVED, never
;;;; listed (GATE-LOADED-TOOLS): every "tools/….lisp" literal in the gate's
;;;; sources whose value reaches a load call, followed to a fixed point —
;;;; 107 files on 2026-11-09. Each is LOADed (source, form by form: the
;;;; per-form oracle of internal record of 2026-11-09) in a fresh SBCL started from a core of
;;;; every system, saved from the FASLs the cold child compiled, so each
;;;; meets a fresh image holding every system, and every WARNING is
;;;; recorded with the file being loaded when it was signalled. A full
;;;; WARNING is red, and so is a file whose LOAD errors or whose child
;;;; reports nothing: a bare cold COMPILE-FILE of most of these files
;;;; aborts at the first package its own LOAD makes, with no warning to
;;;; count (internal record of 2026-11-09), and that must never read as clean.
;;;;
;;;; NOT FORKS (internal record of 2026-12-17, 2026-12-17). Until then each cell was a FORK of
;;;; the cold child. On the Apple M5 Max machine (macOS 27, SBCL 2.6.9) fork() did not always
;;;; give the child its parent's address space: 7.1% of 1,547 forks were
;;;; born missing VM entries of the dynamic space, and one that touched a
;;;; missing range died of "misuse of mprotect() on dynamic space" — SBCL's
;;;; soft-card-marks runtime says that of every memory fault there. 0.73%
;;;; of 7,760 forks died; it reddened eight M5 gates. A fresh child does
;;;; not inherit the heap. Nor is it started by a fork: RUN-PROGRAM's own
;;;; spawn() forks this image and execs in the fork, and on the Apple M5 Max machine that exec
;;;; failed on its own arguments ("Couldn't execute …: Bad address") in a
;;;; gate-sized image, so every child of the guard is made by posix_spawn
;;;; (%START-CHILD), which copies no map.
;;;;
;;;; COST. The 2026-08-22 and 08-30 figures above were the guard's first
;;;; two checks when it was new. Measured in the gate since: 238 s of a
;;;; 3,938 s gate (the review of 2026-11-09), the cold compile of every
;;;; system and the 53 isolation children being nearly all of it. The
;;;; third check adds what internal record of 2026-11-09 S2 records (derivation ~25 s, the
;;;; forks ~15 s at *TOOLS-PARALLELISM* 2); its fresh children (internal record of 2026-12-17)
;;;; add the core, 20-28 s on the Apple M5 Max machine, and a pass over 156 files in about
;;;; what the forks took (43 s against 39-52 s, load 200-300). The lexical binding
;;;; (internal record of 2026-11-09) adds nothing measurable: a TYPEP per warning already
;;;; handled; 750.8 s against 750.8 s for the guard before it, the two run
;;;; side by side on the x86-64 Intel Mac.
;;;;
;;;; Usage (any image with ASDF + quicklisp):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/cold-compile-guard.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/cold-compile-guard:run)'

(defpackage #:cl-xml-vocabularies/cold-compile-guard
  (:nicknames #:cold-compile-guard)
  (:use #:cl)
  (:export #:run #:*systems* #:*allowlist* #:project-systems
           #:gate-loaded-tools #:*tools-parallelism*))

(in-package #:cl-xml-vocabularies/cold-compile-guard)

(defparameter *systems* :auto
  "Systems to check, or :AUTO to enumerate every system defined in the
   project's .asd (PROJECT-SYSTEMS below).

   :AUTO since 2026-08-30. This was a hand-written list of nine — the
   base, /impl, and the test systems RUN-ALL loads — chosen as \"what
   the gate loads\". The trouble with a guard whose coverage is a list
   is that the list is the thing nobody updates: /xinclude was not on
   it, had no suite anywhere, and stopped compiling standalone for
   twelve days without a single check going red. Nine of fifty-three
   systems were covered and the number nine appeared nowhere, so the
   gap could not be read off the output either.

   Enumerating removes the judgement call. A system exists in the .asd
   or it does not; there is nothing left to remember to add.")

(defun project-systems ()
  "Every system defined in the project's own root .asd files, sorted.

   Read from ASDF's registry rather than by parsing the files: loading a
   .asd evaluates all of its DEFSYSTEM forms, so every system in it is
   registered, and SYSTEM-SOURCE-FILE is what says which ones came from
   ours rather than from a dependency. The tools tier (-tools.asd) is read
   only when one of its systems is first asked for (internal record of 2026-12-02), and names
   cl-xml-vocabularies.asd as its source file; the contrib systems are
   cl-xml-vocabularies-contrib/X since internal record of 2026-12-03, found through their own
   file, cl-xml-vocabularies-contrib.asd, which is their source file. So one
   system of each is asked for here before the registry is read."
  (asdf:find-system "cl-xml-vocabularies/test" nil)
  (asdf:find-system "cl-xml-vocabularies-contrib" nil)
  (let* ((root (asdf:system-source-directory "cl-xml-vocabularies"))
         (asds (remove nil (mapcar (lambda (f) (ignore-errors (truename (merge-pathnames f root))))
                                   '("cl-xml-vocabularies.asd" "cl-xml-vocabularies-contrib.asd")))))
    (and asds
         (sort (loop for name in (asdf:registered-systems)
                     for sys = (ignore-errors (asdf:find-system name nil))
                     when (and sys
                               (member (ignore-errors (asdf:system-source-file sys))
                                       asds :test #'equal))
                       collect name)
               #'string<))))

(defun resolved-systems (&optional (systems *systems*))
  (if (eq systems :auto) (project-systems) systems))

(defparameter *standalone-files*
  '("test/compare-matrix.lisp"
    "test/naming/truth-table.lisp"
    "test/cast-matrix.lisp"
    "test/rdf-compare-matrix.lisp"
    ;; Added 2026-08-29. The CLI is standalone BY DESIGN — it reaches the
    ;; engine through FIND-SYMBOL so it compiles without it — which is
    ;; exactly what puts it outside *SYSTEMS* and into the gap this list
    ;; exists to close. Its +USAGE+ is a 25-line string literal holding
    ;; escaped quotes, the same shape as the compare-matrix defect below.
    "tools/xslt-cli.lisp"
    ;; Added 2026-08-30 with the suite itself. It is loaded by
    ;; verify-everything and belongs to no system, which is this list's
    ;; whole subject — and it is the suite for the system that just
    ;; spent twelve days broken, so leaving it uncompiled here would
    ;; repeat the shape of the defect inside its own fix.
    "tools/xinclude-conformance.lisp"
    "tools/xpointer-conformance.lisp")
  "Instrument sources that belong to NO ASDF system — each is LOADed
   at runtime by the discipline guard that owns it (guard 29 and
   guard 23). *SYSTEMS* above therefore never compiles them, so
   nothing here saw their warnings.

   That gap shipped a defect: a docstring in compare-matrix.lisp
   containing an unescaped \" terminated the string early, turning
   the five following words into code and producing five
   undefined-variable warnings — through a GREEN gate, because the
   file is outside every system. Found reviewing the composition
   algebra build (2026-08-24) by reading a load's warnings by hand,
   which is precisely the work this guard exists to make unnecessary.

   The irony is the reason to fix it: these two files ARE the
   project's truth-table instruments. A warning guard that skips the
   instruments is checking everything except the thing that checks
   everything else. COMPILE-FILE, not LOAD — a bare LOAD of source
   evaluates without the compiler's undefined-variable analysis.")

(defparameter *allowlist* '()
  "Undefined-variable names (exactly as SBCL prints them after
   `undefined variable: `, e.g. \"CL-XML-VOCABULARIES/XSLT::BARE\") that
   are accepted. EMPTY, deliberately: no instance found so far was
   legitimate — every one was a truncated docstring or a DEFVAR placed
   after its first reader, and both have a one-line fix. An entry here
   needs a comment saying why the reference cannot be declared ahead.")

(defparameter *marker* "COLD-COMPILE-GUARD:"
  "Prefix of the child's machine-readable lines; everything else it
   prints is SBCL's own compiler output, kept for context on failure.")

(defun source-directory ()
  (namestring (asdf:system-source-directory "cl-xml-vocabularies")))

(defun scratch-directory ()
  "A fresh FASL directory under the temporary directory, for every child of
   this guard, made by the gate's one owner of a child's FASL translation
   (CL-XML-VOCABULARIES/VERIFY:CHILD-FASL-SCRATCH; decision of 2026-11-09, internal record of 2026-11-14),
   COLD for this tree: every FASL compiled from it is compiled into the
   scratch from nothing. Fresh is the whole point: an existing cache is
   exactly what hides the class. The dependencies' FASLs come seeded from
   this image's, and a child writes none of them back."
  (unless (find-package "CL-XML-VOCABULARIES/VERIFY")
    (let ((*standard-output* (make-broadcast-stream)))
      (load (merge-pathnames "tools/verify-everything.lisp" (source-directory)))))
  (namestring
   (uiop:symbol-call "CL-XML-VOCABULARIES/VERIFY" "CHILD-FASL-SCRATCH"
                     :cold (list (source-directory)))))

(defun quicklisp-setup ()
  "The setup.lisp of the quicklisp this image loaded, or NIL. The child
   needs it to find the engine's dependencies (dists are not on the
   ASDF source registry); it is loaded only if userinit did not."
  (let* ((pkg (find-package "QUICKLISP"))
         (sym (and pkg (find-symbol "*QUICKLISP-HOME*" pkg)))
         (home (and sym (boundp sym) (symbol-value sym))))
    (and home (namestring (merge-pathnames "setup.lisp" home)))))

;;; ── The third check: the tools/ files the gate LOADs (internal record of 2026-11-09)
;;;
;;; The set is DERIVED, never listed: GATE-LOADED-TOOLS reads the gate's
;;; own sources through the code DOM and follows each "tools/….lisp"
;;; literal to the load call it reaches. It runs in the cold child, where
;;; every system (code-dom among them) is loaded; the guard's own image
;;; never needs code-dom, so every helper below reaches it by name.

(defparameter *base-loaders* '("LOAD" "RUN-SUITE-IN-CHILD" "RUN-SUITE-IN-CHILD-RETRYING")
  "The calls that LOAD a file named by their argument: CL's, and RUN-ALL's
   two that load a suite into a child SBCL. A function one of whose
   parameters reaches one of these is a loader too (%DERIVE-LOADERS), one
   level deep: a fixed point over derived loaders cascades through every
   function that passes anything to anything (internal record of 2026-11-09 S1: CHECK became
   a loader, then three hundred callers of it).")

(defparameter *tools-parallelism* 2
  "How many of check 3's children LOAD tools/ files at once. Two:
   measured 2026-11-09 on the x86-64 Intel Mac, the 107 files take 14.9 s at two (as
   forks), and two is what a host running a sibling's images can spare. As
   fresh children of a saved core (internal record of 2026-12-17), 156 files took 43 s a pass
   on the Apple M5 Max machine under load 200-300, the forks 39-52 s.")

(defvar *loaders* *base-loaders*
  "The loader names in force while GATE-LOADED-TOOLS walks: the base
   loaders and those %DERIVE-LOADERS has found so far.")

(defun %cd (name &rest args)
  "Call code-dom's NAME on ARGS, found at call time."
  (apply (find-symbol name "CL-XML-VOCABULARIES/CODE-DOM") args))

(defun %kids (node) (%cd "NODE-CHILDREN" node))

(defun %tag (node) (%cd "NODE-TAG" node))

(defun %attr (node name)
  (cdr (assoc name (%cd "NODE-ATTRIBUTES-ALIST" node) :test #'string=)))

(defun %walk (node fn)
  "FN on NODE and every node under it, in document order."
  (funcall fn node)
  (dolist (c (%kids node)) (%walk c fn)))

(defun %within-p (outer inner)
  "True when INNER is OUTER or under it."
  (loop for p = inner then (%cd "NODE-PARENT" p) while p thereis (eq p outer)))

(defun %var-names (spec)
  "The variable names a lambda-list-shaped node binds (the code DOM
   projects (A B) as a call named A with B under it), &-keywords left out."
  (let ((out '()))
    (%walk spec (lambda (x)
                  (when (member (%tag x) '("symbol" "call") :test #'string=)
                    (let ((name (%attr x "name")))
                      (when (and name (plusp (length name)) (char/= (char name 0) #\&))
                        (push name out))))))
    out))

(defun %binders (top)
  "(VARS INITS SCOPE) for every binding construct under TOP: a let / let*
   binding (its scope the let), a DOLIST's variable, and the variables of
   DESTRUCTURING-BIND and MULTIPLE-VALUE-BIND."
  (let ((out '()))
    (%walk top
           (lambda (x)
             (let ((tag (%tag x)))
               (cond ((string= tag "binding")
                      (when (%attr x "name")
                        (push (list (list (%attr x "name")) (%kids x)
                                    (%cd "NODE-PARENT" (%cd "NODE-PARENT" x)))
                              out)))
                     ((string= tag "dolist")
                      (let ((spec (first (%kids x))))
                        (when (and spec (%attr spec "name"))
                          (push (list (list (%attr spec "name")) (%kids spec) x) out))))
                     ((member tag '("destructuring-bind" "multiple-value-bind") :test #'string=)
                      (when (>= (length (%kids x)) 2)
                        (push (list (%var-names (first (%kids x))) (list (second (%kids x))) x)
                              out)))))))
    out))

(defun %flows-to-loader-p (seeds top binders)
  "True when a value reaches a loader call (a name in *LOADERS*) under TOP.
   SEEDS are nodes (a string literal) or (NAME . SCOPE) taints (a
   parameter). A call receives the value when its subtree holds a seed
   node, or a symbol naming a tainted variable inside that variable's
   scope; a binding in BINDERS (%BINDERS) whose init does so taints its
   variables, to a fixed point."
  (let ((nodes (remove-if #'consp seeds))
        (taints (remove-if-not #'consp seeds)))
    (labels ((hit (n)
               (or (some (lambda (s) (%within-p n s)) nodes)
                   (block found
                     (%walk n (lambda (x)
                                (when (and (string= (%tag x) "symbol")
                                           (some (lambda (tn)
                                                   (and (string= (car tn) (%attr x "name"))
                                                        (%within-p (cdr tn) x)))
                                                 taints))
                                  (return-from found t))))
                     nil))))
      (loop with changed = t while changed
            do (setf changed nil)
               (dolist (b binders)
                 (destructuring-bind (vars inits scope) b
                   (when (and (notevery (lambda (v) (member (cons v scope) taints :test #'equal))
                                        vars)
                              (some #'hit inits))
                     (dolist (v vars) (pushnew (cons v scope) taints :test #'equal))
                     (setf changed t)))))
      (block any
        (%walk top (lambda (x)
                     (when (and (string= (%tag x) "call")
                                (member (%attr x "name") *loaders* :test #'equal)
                                (hit x))
                       (return-from any t))))
        nil))))

(defun %derive-loaders (dom)
  "Add to *LOADERS* every defun, defmacro, flet or labels function in DOM
   one of whose parameters reaches a BASE loader: %LOAD-TOOLS
   (validation-differentials), complement-pass's LOAD-TOOL."
  (let ((fns '()))
    (%walk dom
           (lambda (x)
             (cond ((member (%tag x) '("defun" "defmacro") :test #'string=)
                    (let ((params (find "params" (%kids x) :key #'%tag :test #'string=)))
                      (when (and params (%attr x "name"))
                        (push (list (%attr x "name") params x) fns))))
                   ((member (%tag x) '("flet" "labels") :test #'string=)
                    (dolist (d (and (%kids x) (%kids (first (%kids x)))))
                      (when (and (string= (%tag d) "call") (%kids d))
                        (push (list (%attr d "name") (first (%kids d)) d) fns)))))))
    (let ((derived '()))
      (dolist (f fns)
        (destructuring-bind (name params body) f
          (when (and name (not (member name *loaders* :test #'equal))
                     (let ((*loaders* *base-loaders*))
                       (%flows-to-loader-p (mapcar (lambda (v) (cons v body)) (%var-names params))
                                           body (%binders body))))
            (push name derived))))
      (dolist (name derived)
        (pushnew name *loaders* :test #'equal)))))

(defun %loaded-names (path)
  "The \"tools/….lisp\" and \"test/….lisp\" literals in the file PATH whose
   value reaches a loader call in its top-level form, in order. A file
   with no such literal in its text is not parsed. Docstrings and comments
   are not string nodes, so a path a docstring mentions is no load."
  (let ((text (and (probe-file path) (uiop:read-file-string path))))
    (when (and text (or (search "\"tools/" text) (search "\"test/" text)))
      (let ((dom (handler-bind ((warning #'muffle-warning)) (%cd "FILE-TO-DOM" path)))
            (out '()))
        (%derive-loaders dom)
        (dolist (top (%kids dom))
          (let ((binders nil))
            (%walk top
                   (lambda (x)
                     (when (and (string= (%tag x) "string")
                                (let ((v (%attr x "value")))
                                  (and (stringp v)
                                       (or (uiop:string-prefix-p "tools/" v)
                                           (uiop:string-prefix-p "test/" v))
                                       (uiop:string-suffix-p v ".lisp")
                                       (notany (lambda (c) (find c " /\"" :test #'char=))
                                               (subseq v (1+ (position #\/ v)))))))
                       (unless binders (setf binders (%binders top)))
                       (when (%flows-to-loader-p (list x) top binders)
                         (pushnew (%attr x "value") out :test #'string=)))))))
        (nreverse out)))))

(defun gate-loaded-tools (&optional (src (source-directory)))
  "Every tools/*.lisp file of SRC the gate LOADs, relative and sorted,
   derived from the gate's own load calls (internal record of 2026-11-09): the literals
   %LOADED-NAMES finds in tools/verify-everything.lisp and in every
   component file of PROJECT-SYSTEMS, then in each tools/ or test/ file so
   found, to a fixed point. A literal naming a file not in SRC (the Swift
   checkout's swift-dom-oracle) is no member. Needs code-dom loaded; the
   cold child has every system. Measured 2026-11-09: 107 files, 596
   sources scanned, ~25 s, nearly all of it building DOMs."
  (let* ((*loaders* (copy-list *base-loaders*))
         (seeds (cons "tools/verify-everything.lisp"
                      (let ((out '()))
                        (dolist (name (project-systems))
                          (let ((s (asdf:find-system name nil)))
                            (labels ((walk (c)
                                       (if (typep c 'asdf:parent-component)
                                           (mapc #'walk (asdf:component-children c))
                                           (let ((p (asdf:component-pathname c)))
                                             (when (and p (equal (pathname-type p) "lisp"))
                                               (pushnew (enough-namestring p src) out
                                                        :test #'string=))))))
                              (when s (walk s)))))
                        (sort out #'string<))))
         (seen (make-hash-table :test 'equal))
         (frontier (copy-list seeds))
         (tools '()))
    (dolist (s seeds) (setf (gethash s seen) t))
    (loop while frontier
          do (dolist (name (%loaded-names (merge-pathnames (pop frontier) src)))
               (when (and (uiop:string-prefix-p "tools/" name)
                          (probe-file (merge-pathnames name src)))
                 (pushnew name tools :test #'string=))
               (unless (gethash name seen)
                 (setf (gethash name seen) t)
                 (push name frontier))))
    (sort tools #'string<)))

(defun child-form (src scratch systems &optional (standalone-files *standalone-files*))
  "The form the child evaluates. Pins the source registry to SRC (the
   tree THIS image loaded, so a gate run in a clone tests the clone) and
   loads SYSTEMS — its FASLs going to SCRATCH by the environment RUN-CHILD
   starts it in (CHILD-FASL-ENVIRONMENT, decision of 2026-11-09) — under a handler
   that prints each distinct undefined-variable warning, and each
   distinct lexical binding of an earmuffed name (internal record of 2026-11-09), on a marker
   line. Printed with *PACKAGE* = this package, so the form's own local
   symbols print bare (the child interns them in CL-USER) while ASDF's
   print home-qualified; printing in CL-USER would qualify the locals
   with a package the child does not have."
  (let ((*package* (symbol-package 'child-form))
        (*print-case* :downcase)
        (*print-pretty* nil))
    (prin1-to-string
     `(progn
        (asdf:initialize-source-registry
         '(:source-registry (:tree ,src) :inherit-configuration))
        (format t "~&~A pin ~A~%" ,*marker*
                (namestring (asdf:system-source-directory "cl-xml-vocabularies")))
        (finish-output)
        (let ((seen (make-hash-table :test 'equal)))
          (handler-bind
              ((warning
                 (lambda (c)
                   (let* ((text (princ-to-string c))
                          (at (search "undefined variable" text)))
                     (cond ((gethash text seen))
                           (at
                            (setf (gethash text seen) t)
                            (format t "~&~A warning ~A~%" ,*marker*
                                    (string-trim
                                     ": "
                                     (subseq text (+ at (length "undefined variable")))))
                            (finish-output))
                           ;; The forward reference's sibling (internal record of 2026-11-09): a
                           ;; LET of a special before its DEFVAR binds it
                           ;; lexically, and SBCL says so only in style
                           ((typep c 'sb-kernel:asterisks-around-lexical-variable-name)
                            (setf (gethash text seen) t)
                            (format t "~&~A lexical ~A~%" ,*marker*
                                    (let ((*package* (find-package "KEYWORD")))
                                      (prin1-to-string
                                       (first (simple-condition-format-arguments c)))))
                            (finish-output)))))))
            (dolist (s ',systems)
              (format t "~&~A system ~A~%" ,*marker* s)
              (finish-output)
              ;; Per system, not around the DOLIST. With nine systems a
              ;; load error could be left to kill the child and be read
              ;; off the tail; with fifty-three, one broken system would
              ;; hide the state of every system after it. A break is
              ;; reported as its own marker line and the sweep continues.
              (handler-case (asdf:load-system s)
                (error (e)
                  (format t "~&~A broken ~A | ~A~%" ,*marker* s
                          (substitute #\Space #\Newline (princ-to-string e)))
                  (finish-output))))
            ;; The tools/ files the gate LOADs (internal record of 2026-11-09) are no longer
            ;; LOADed here, in forks of this image: on the Apple M5 Max machine a fork was
            ;; born without parts of this heap's address space and died
            ;; touching them (internal record of 2026-12-17). RUN-TOOLS LOADs each in a fresh
            ;; SBCL started from a core of the FASLs this child compiles.
            ;; System-less instrument sources, compiled (not merely
            ;; loaded) so the undefined-variable analysis actually runs.
            (dolist (f ',standalone-files)
              (let ((path (merge-pathnames f ,src)))
                (when (probe-file path)
                  (format t "~&~A system ~A~%" ,*marker* f)
                  (finish-output)
                  (handler-case
                      (load (compile-file path
                                          :output-file (merge-pathnames
                                                        (concatenate 'string
                                                                     (pathname-name path)
                                                                     "-ccg.fasl")
                                                        ,scratch)
                                          :verbose nil :print nil))
                    (error (e)
                      (format t "~&~A warning ~A~%" ,*marker*
                              (format nil "COMPILE FAILED ~A: ~A" f e))
                      (finish-output)))))))
          (format t "~&~A done ~D~%" ,*marker* (hash-table-count seen))
          (finish-output))))))

(defun run-child (src scratch systems)
  "Run the child SBCL; return its combined stdout+stderr and exit code."
  (let* ((ql (quicklisp-setup))
         (args (append
                (list "--dynamic-space-size"
                      (princ-to-string
                       (round (sb-ext:dynamic-space-size) (* 1024 1024)))
                      "--non-interactive")
                (when ql
                  (list "--eval"
                        (format nil "(unless (find-package \"QUICKLISP\") (load ~S))" ql)))
                (list "--eval" (child-form src scratch systems *standalone-files*)))))
    ;; by posix_spawn, not a fork of this image (%START-CHILD, internal record of 2026-12-17)
    (%run-to-string args
                    ;; every FASL into SCRATCH (decision of 2026-11-09, internal record of 2026-11-14)
                    (uiop:symbol-call "CL-XML-VOCABULARIES/VERIFY" "CHILD-FASL-ENVIRONMENT" scratch)
                    (format nil "~Acold-child.log" scratch))))

;;; ── check 3's children (internal record of 2026-12-17)
;;;
;;; Check 3 LOADed each tools/ file in a FORK of the cold child (internal record of 2026-11-09): a copy of an image
;;; holding every system in a millisecond. On the Apple M5 Max machine (macOS 27, SBCL 2.6.9) fork() did not
;;; always give the child its parent's address space: 7.1% of 1,547 forks were born without
;;; one or more of the ~1,400 VM entries of the parent's dynamic space (read by mach_vm_region
;;; on both sides of the fork), and those that touched a missing range died of SBCL's
;;; "misuse of mprotect() on dynamic space" — the message its soft-card-marks runtime gives
;;; every memory fault there (internal record of 2026-12-17 records the evidence). So no cell runs in a forked
;;; heap: one fresh SBCL loads every system from the FASLs the cold child compiled and saves
;;; a core, and each cell is a fresh SBCL started from that core, by posix_spawn: RUN-PROGRAM's
;;; default spawn() is a fork of this image too, and its exec failed with "Bad address" in a
;;; gate-sized image on the Apple M5 Max machine (%START-CHILD).

(defun tools-core-form (src systems core)
  "The form a fresh SBCL evaluates to save CORE: SYSTEMS loaded from SRC's FASLs in the
   scratch its environment names (the cold child compiled them; a system that would not
   load is the cold child's report, not this one's), collected, saved."
  (let ((*package* (symbol-package 'child-form))
        (*print-case* :downcase)
        (*print-pretty* nil))
    (prin1-to-string
     `(progn
        (asdf:initialize-source-registry
         '(:source-registry (:tree ,src) :inherit-configuration))
        (let ((*standard-output* (make-broadcast-stream)))
          (handler-bind ((warning #'muffle-warning))
            (dolist (s ',systems)
              (handler-case (asdf:load-system s) (error () nil)))))
        (sb-ext:gc :full t)
        (sb-ext:save-lisp-and-die ,core)))))

(defun tools-cell-form (src file result &key derive)
  "The form a child of the core evaluates: FILE LOADed from SRC (source, form by form) and
   its cell written to RESULT, (ERROR WARNINGS), a warning (RED-P FROM TEXT), FROM the file
   being loaded when it was signalled; red, a full WARNING or the lexical binding of a
   special (internal record of 2026-11-09). DERIVE: the guard's own file, whose cell then also derives the set
   (GATE-LOADED-TOOLS, in the image that has just LOADed it) and writes (CELL SET). The
   guard's image never LOADs the guard file a second time: a second LOAD hides its own
   forward references."
  (let ((*package* (symbol-package 'child-form))
        (*print-case* :downcase)
        (*print-pretty* nil))
    (prin1-to-string
     `(let* ((ws '()) (err nil)
             (cell (progn
                     (handler-case
                         (handler-bind
                             ((warning
                                (lambda (w)
                                  (push (list (or (not (typep w 'style-warning))
                                                  (typep w 'sb-kernel:asterisks-around-lexical-variable-name))
                                              (if *load-truename*
                                                  (enough-namestring *load-truename* ,src)
                                                  ,file)
                                              (substitute #\Space #\Newline (princ-to-string w)))
                                        ws)
                                  (muffle-warning w))))
                           (let ((*standard-output* (make-broadcast-stream))
                                 (*error-output* (make-broadcast-stream)))
                             (load (merge-pathnames ,file ,src))))
                       (error (e)
                         (setf err (substitute #\Space #\Newline (princ-to-string e)))))
                     (list err (nreverse ws)))))
        (with-open-file (o ,result :direction :output :if-exists :supersede)
          (with-standard-io-syntax
            (prin1 ,(if derive
                        `(list cell
                               (let ((*standard-output* (make-broadcast-stream))
                                     (*error-output* (make-broadcast-stream)))
                                 (handler-bind ((warning #'muffle-warning))
                                   (ignore-errors
                                    (uiop:symbol-call "COLD-COMPILE-GUARD" "GATE-LOADED-TOOLS" ,src)))))
                        'cell)
                   o)))))))

(defun %start-child (args environment log)
  "A fresh SBCL (this image's runtime) on ARGS in ENVIRONMENT, its output and errors to LOG;
   not waited for. → the process, or (values NIL WHY) when it could not be started.
   ENVIRONMENT is always the owner's, CHILD-FASL-ENVIRONMENT of the guard's scratch (decision
   355, internal record of 2026-11-14): every caller passes it, so each child's FASLs go to the scratch.
   By posix_spawn where the runtime has it (RUN-PROGRAM's :USE-POSIX-SPAWN), not by the
   runtime's spawn(), which forks this image and execs in the fork: on the Apple M5 Max machine a fork can lack
   ranges of its parent's map, and exec then fails on its own arguments (\"Couldn't execute
   …: Bad address\", internal record of 2026-12-17 S5). posix_spawn makes the child without copying this image."
  (handler-case
      (sb-ext:run-program (namestring sb-ext:*runtime-pathname*) args
                          :search nil :wait nil :input nil
                          :output log :if-output-exists :supersede :error :output
                          :environment environment
                          ;; a runtime without :OS-PROVIDES-POSIX-SPAWN has no such key
                          ;; and, allowed, ignores it: spawn() there, as before
                          :use-posix-spawn t :allow-other-keys t)
    (error (e) (values nil (princ-to-string e)))))

(defun %child-end (process)
  "NIL while PROCESS runs; once it has ended, how: \"exit N\" or \"signal N\". Polled (the
   portable wait, internal record of 2026-12-15): no SIGCHLD handler needed."
  (case (sb-ext:process-status process)
    ((:running :stopped) nil)
    (:signaled (format nil "signal ~D" (sb-ext:process-exit-code process)))
    (t (format nil "exit ~D" (sb-ext:process-exit-code process)))))

(defun %fatal-line (log)
  "SBCL's own fatal line in LOG (a dead child's output) with the line after it, or NIL."
  (with-open-file (in log :if-does-not-exist nil)
    (and in
         (loop for line = (read-line in nil) while line
               when (search "fatal error encountered in SBCL" line)
                 return (format nil "~A ~A" (string-trim " " line)
                                (string-trim " " (or (read-line in nil) "")))))))

(defun %run-to-string (args environment log)
  "%START-CHILD on ARGS in ENVIRONMENT, waited for: → (values OUTPUT CODE), OUTPUT its
   stdout and stderr together (kept in LOG), CODE its exit code or, if a signal ended it, the
   signal's number. A child that could not be started: (values \"could not start: WHY\" -1)."
  (ensure-directories-exist log)
  (multiple-value-bind (process why) (%start-child args environment log)
    (if (null process)
        (values (format nil "could not start: ~A" why) -1)
        (progn
          (loop until (%child-end process) do (sleep 0.05))
          (let ((code (sb-ext:process-exit-code process)))
            (sb-ext:process-close process)
            (values (or (ignore-errors (uiop:read-file-string log)) "") code))))))

(defun run-tools (src scratch systems)
  "Check 3 (internal record of 2026-11-09), its cells in fresh children (internal record of 2026-12-17): a core of SYSTEMS saved by a
   fresh SBCL from the FASLs the cold child compiled into SCRATCH, then each tools/ file the
   gate LOADs LOADed in a child of that core, *TOOLS-PARALLELISM* at a time — cell 0 the
   guard's own file, which also derives the set. → a plist: :COUNT (the derived set's size,
   absent if it was not derived), :FILES (those reported), :WARNINGS ((FILE FROM TEXT) per red
   warning), :BROKEN ((FILE . MESSAGE)), :FAILED (why the set was not derived, or the core not
   saved), :SECONDS, :CORE (true when the core was saved) and :DEATHS (SBCL's fatal line in the
   output of each child that reported nothing)."
  (let* ((t0 (get-internal-real-time))
         (ql (quicklisp-setup))
         (heap (princ-to-string (round (sb-ext:dynamic-space-size) (* 1024 1024))))
         ;; every FASL into SCRATCH (decision of 2026-11-09, internal record of 2026-11-14)
         (environment (uiop:symbol-call "CL-XML-VOCABULARIES/VERIFY" "CHILD-FASL-ENVIRONMENT" scratch))
         (core (format nil "~Atools.core" scratch))
         (core-log (format nil "~Atools-core.log" scratch))
         (guard-file "tools/cold-compile-guard.lisp")
         (ends (make-hash-table))
         (deaths '()))
    (labels ((log-path (id) (format nil "~Atool-~D.log" scratch id))
             (result-path (id) (format nil "~Atool-~D.sexp" scratch id))
             (fetch (id)
               (let ((p (result-path id)))
                 (and (probe-file p)
                      (ignore-errors
                       (with-open-file (in p)
                         (with-standard-io-syntax
                           (let ((*read-eval* nil)) (read in nil))))))))
             (run-cells (jobs)
               ;; JOBS (ID FILE DERIVE), each in a child of CORE
               (let ((pending jobs) (running '()))
                 (loop while (or pending running)
                       do (loop while (and pending (< (length running) *tools-parallelism*))
                                do (destructuring-bind (id file derive) (pop pending)
                                     (multiple-value-bind (process why)
                                         (%start-child
                                          (list "--core" core "--dynamic-space-size" heap
                                                "--noinform" "--non-interactive"
                                                "--no-sysinit" "--no-userinit"
                                                "--eval" (tools-cell-form src file (result-path id)
                                                                          :derive derive))
                                          environment (log-path id))
                                       ;; not started: its cell reports nothing, and says why
                                       (if process
                                           (push (list process (get-internal-real-time) id) running)
                                           (setf (gethash id ends) (format nil "not started: ~A" why))))))
                          (sleep 0.05)
                          (dolist (r running)
                            (let ((end (%child-end (first r))))
                              (cond (end
                                     (setf (gethash (third r) ends) end)
                                     (unless (fetch (third r))
                                       (let ((fatal (%fatal-line (log-path (third r)))))
                                         (when fatal (push fatal deaths))))
                                     (sb-ext:process-close (first r))
                                     (setf running (remove r running)))
                                    ((> (- (get-internal-real-time) (second r))
                                        (* 600 internal-time-units-per-second))
                                     (sb-ext:process-kill (first r) 9)))))))))
      (multiple-value-bind (out code)
          (%run-to-string (append (list "--dynamic-space-size" heap "--non-interactive")
                                  (when ql
                                    (list "--eval"
                                          (format nil "(unless (find-package \"QUICKLISP\") (load ~S))" ql)))
                                  (list "--eval" (tools-core-form src systems core)))
                          environment core-log)
        (let ((end (if (minusp code) out (format nil "exit ~D" code))))
          (unless (probe-file core)
            (return-from run-tools
              (list :failed (format nil "the core the cells start from was not saved (~A~@[; ~A~])"
                                    end (%fatal-line core-log))
                    :core nil :deaths deaths)))))
      (run-cells (list (list 0 guard-file t)))
      (let* ((head (fetch 0))
             (files (second head))
             (jobs (loop for f in (remove guard-file files :test #'string=)
                         for i from 1 collect (list i f nil))))
        (if (null files)
            (list :failed (format nil "the set of tools/ files the gate LOADs was not derived (cell 0: ~A)"
                                  (if head
                                      (or (first (first head)) "no set")
                                      (format nil "reported nothing, ~A" (gethash 0 ends))))
                  :core t :deaths (reverse deaths))
            (progn
              (run-cells jobs)
              (let ((reported '()) (warnings '()) (broken '()))
                (dolist (job (if (member guard-file files :test #'string=)
                                 (cons (list 0 guard-file t) jobs)
                                 jobs))
                  (destructuring-bind (id file derive) job
                    (let ((c (if derive (first head) (fetch id))))
                      (push file reported)
                      (cond ((null c)
                             (push (cons file (format nil "its child reported nothing (~A; signal 9 is this guard's, at 600 s)"
                                                      (gethash id ends)))
                                   broken))
                            ((first c) (push (cons file (first c)) broken)))
                      (dolist (w (and c (second c)))
                        (when (first w) (push (list file (second w) (third w)) warnings))))))
                (list :count (length files) :files (nreverse reported)
                      :warnings (nreverse warnings) :broken (nreverse broken)
                      :seconds (/ (float (- (get-internal-real-time) t0)) internal-time-units-per-second)
                      :core t :deaths (reverse deaths)))))))))

(defun parse-child-output (out)
  "→ (values PIN WARNINGS DONE-COUNT BROKEN LEXICALS), WARNINGS a list of (SYSTEM . NAME) in
   order of appearance, SYSTEM being the system whose load was in progress; BROKEN the
   systems whose load signalled. LEXICALS, (SYSTEM . NAME) the same way, a special LET-bound
   lexically before its DEFVAR (internal record of 2026-11-09). Check 3 is RUN-TOOLS's (internal record of 2026-12-17), not the
   cold child's."
  (let ((pin nil) (warnings '()) (lexicals '()) (broken '()) (done nil) (current nil))
    (with-input-from-string (in out)
      (loop for line = (read-line in nil) while line
            do (let ((p (search *marker* line)))
                 (when p
                   (let* ((rest (string-trim " " (subseq line (+ p (length *marker*)))))
                          (space (position #\Space rest))
                          (kind (subseq rest 0 space))
                          (arg (if space (string-trim " " (subseq rest space)) "")))
                     (cond ((string= kind "pin") (setf pin arg))
                           ((string= kind "system") (setf current arg))
                           ((string= kind "warning") (push (cons current arg) warnings))
                           ((string= kind "lexical") (push (cons current arg) lexicals))
                           ((string= kind "broken") (push arg broken))
                           ((string= kind "done")
                            (setf done (parse-integer arg :junk-allowed t)))))))))
    (values pin (nreverse warnings) done (nreverse broken) (nreverse lexicals))))

(defun warning-contexts (out)
  "NAME → list of (FILE . DEFINITION) strings, from SBCL's own
   `; file:` / `; in:` context lines preceding each `undefined
   variable: NAME` report. The marker lines carry the name; these
   carry where, which is what the reader needs to fix it. (:LEXICAL .
   NAME) → the same, from the `using the lexical binding of the symbol
   (NAME)` report (internal record of 2026-11-09)."
  (let ((table (make-hash-table :test 'equal)) (file nil) (in nil))
    (with-input-from-string (s out)
      (loop for line = (read-line s nil) while line
            do (cond ((uiop:string-prefix-p "; file: " line)
                      (setf file (subseq line 8)))
                     ((uiop:string-prefix-p "; in: " line)
                      (setf in (subseq line 6)))
                     (t (let ((at (search "undefined variable: " line))
                              (lex (search "lexical binding of the symbol (" line)))
                          (cond ((search *marker* line))
                                (at
                                 (let ((name (string-trim " " (subseq line (+ at 20)))))
                                   (pushnew (cons (or file "?") (or in "?"))
                                            (gethash name table)
                                            :test #'equal)))
                                ((and lex (position #\) line :start lex))
                                 (let ((name (subseq line (+ lex 31) (position #\) line :start lex))))
                                   (pushnew (cons (or file "?") (or in "?"))
                                            (gethash (cons :lexical name) table)
                                            :test #'equal)))))))))
    table))

(defun lexical-binding-text-p (text)
  "True when TEXT, a warning as the third check records it, is SBCL's
   report of a special LET-bound lexically before its DEFVAR (internal record of 2026-11-09)."
  (and (search "using the lexical binding of the symbol" text) t))

;;; ── The isolation pass
;;;
;;; One child per system. The scratch cache is the one the cold pass
;;; just filled, so dependencies load warm and the pass costs seconds
;;; rather than a full rebuild each time; `:force` on the system itself
;;; is what makes its OWN files compile from source, which is the only
;;; way a READ error like `Package STP does not exist` can surface. A
;;; warm FASL for the system under test would hide exactly the defect
;;; this pass exists to find.

(defun isolation-child-form (src system)
  "The form a single isolation child evaluates. Its FASLs go to the scratch
   by the environment RUN-ISOLATION starts it in (decision of 2026-11-09)."
  (let ((*package* (symbol-package 'child-form))
        (*print-case* :downcase)
        (*print-pretty* nil))
    (prin1-to-string
     `(progn
        (asdf:initialize-source-registry
         '(:source-registry (:tree ,src) :inherit-configuration))
        (handler-case (progn (asdf:load-system ,system :force (list ,system))
                             (format t "~&~A isolated-ok ~A~%" ,*marker* ,system))
          (error (e)
            (format t "~&~A isolated-fail ~A | ~A~%" ,*marker* ,system
                    (substitute #\Space #\Newline (princ-to-string e)))))
        (finish-output)))))

(defun run-isolation (src scratch systems)
  "→ (values OK FAILURES), FAILURES a list of (SYSTEM . MESSAGE)."
  (let ((ok 0) (failures '())
        (ql (quicklisp-setup)))
    (dolist (system systems)
      (let* ((args (append
                    (list "--dynamic-space-size"
                          (princ-to-string
                           (round (sb-ext:dynamic-space-size) (* 1024 1024)))
                          "--non-interactive")
                    (when ql
                      (list "--eval"
                            (format nil "(unless (find-package \"QUICKLISP\") (load ~S))" ql)))
                    (list "--eval" (isolation-child-form src system))))
             ;; by posix_spawn, not a fork of this image (%START-CHILD, internal record of 2026-12-17)
             (out (nth-value 0 (%run-to-string
                                args
                                ;; every FASL into SCRATCH (decision of 2026-11-09, internal record of 2026-11-14)
                                (uiop:symbol-call "CL-XML-VOCABULARIES/VERIFY"
                                                  "CHILD-FASL-ENVIRONMENT" scratch)
                                (format nil "~Aisolation.log" scratch))))
             (hit nil))
        (with-input-from-string (in out)
          (loop for line = (read-line in nil) while line
                do (let ((p (search *marker* line)))
                     (when p
                       (let ((rest (string-trim " " (subseq line (+ p (length *marker*))))))
                         (cond ((uiop:string-prefix-p "isolated-ok" rest)
                                (setf hit :ok))
                               ((uiop:string-prefix-p "isolated-fail" rest)
                                (setf hit (or (ignore-errors
                                               (subseq rest (+ 2 (search " | " rest))))
                                              rest)))))))))
        (cond ((eq hit :ok) (incf ok))
              (t (push (cons system (or hit "child produced no marker line"))
                       failures)))))
    (values ok (nreverse failures))))

(defun run (&key (systems *systems*) (verbose t))
  "Returns (values PASS FAIL) over three checks.

   Check 1 (cold): PASS counts systems that compiled cold with no
   undefined-variable warning or lexical binding; FAIL counts distinct
   undefined-variable warnings not in *ALLOWLIST*, each distinct special
   LET-bound lexically before its DEFVAR (SBCL's
   ASTERISKS-AROUND-LEXICAL-VARIABLE-NAME style warning, internal record of 2026-11-09; never
   allowlisted), systems whose load signalled, plus one if the child did
   not finish or compiled a different tree than this image loaded.

   Check 2 (isolation): PASS counts systems that compile from their OWN
   declared dependencies in a child of their own; FAIL counts those
   that do not.

   Check 3 (tools, internal record of 2026-11-09): PASS counts the tools/ files the gate
   LOADs (GATE-LOADED-TOOLS) that LOADed cold, each in a fresh child of a
   core saved from the cold child's FASLs (RUN-TOOLS; forks of the cold
   child until internal record of 2026-12-17), with no full WARNING and no lexical binding of a
   special; FAIL counts each distinct full WARNING or lexical-binding style
   warning, by the file it came from and its text, however many cells met
   it (an undefined variable in *ALLOWLIST* excepted), each file whose LOAD
   signalled or whose child reported nothing, plus one if the set was not
   derived or not every file of it was reported. One cell more: the core the
   cells start from was saved (internal record of 2026-12-17; before it, internal record of 2026-12-04 S4's cell, the
   heap the forks inherited collected first)."
  (let* ((systems (resolved-systems systems))
         (src (source-directory))
         (scratch (scratch-directory))
         (start (get-internal-real-time)))
    (unwind-protect
         (multiple-value-bind (out code) (run-child src scratch systems)
           (multiple-value-bind (pin warnings done broken lexicals) (parse-child-output out)
             (let* ((tools (run-tools src scratch systems))
                    (pin-ok (and pin
                                 (string= (namestring (uiop:ensure-directory-pathname pin))
                                          src)))
                    (finished (and done pin-ok (zerop code)))
                    (unexpected (remove-if (lambda (w) (member (cdr w) *allowlist*
                                                               :test #'string=))
                                           warnings))
                    ;; Never allowlisted: *ALLOWLIST* names undefined
                    ;; variables, and a LET that binds a special lexically
                    ;; has a one-line fix, the DEFVAR moved above it
                    (lexical (remove-duplicates lexicals :test #'equal))
                    (dirty (remove-duplicates (mapcar #'car (append unexpected lexical))
                                              :test #'equal))
                    ;; UNION, not a sum: a system can both emit a warning
                    ;; and fail to load, and subtracting each count would
                    ;; charge it twice against a pass total that only has
                    ;; one slot for it.
                    (unhealthy (union dirty broken :test #'equal))
                    (cold-pass (if finished
                                   (- (+ (length systems) (length *standalone-files*))
                                      (length unhealthy))
                                   0))
                    (cold-fail (+ (length (remove-duplicates unexpected :test #'equal))
                                  (length lexical)
                                  (length broken)
                                  (if finished 0 1)))
                    ;; Check 3. An undefined variable is allowlisted by the
                    ;; name SBCL prints, as in check 1; no other WARNING is.
                    (tool-unexpected
                      (remove-duplicates
                       (remove-if (lambda (w)
                                    (let ((at (search "undefined variable: " (third w))))
                                      (and at (member (string-trim " " (subseq (third w) (+ at 20)))
                                                      *allowlist* :test #'string=))))
                                  (getf tools :warnings))
                       :test #'equal))
                    (tool-broken (getf tools :broken))
                    (tool-count (getf tools :count))
                    (tool-files (getf tools :files))
                    (tool-complete (and tool-count (plusp tool-count)
                                        (= tool-count (length tool-files))))
                    (tool-pass (length (set-difference
                                        tool-files
                                        (union (mapcar #'first tool-unexpected)
                                               (mapcar #'car tool-broken) :test #'equal)
                                        :test #'equal)))
                    ;; One failure per WARNING, not per cell that met it: a
                    ;; file several tools LOAD at load time warns in each
                    ;; of their cells (internal record of 2026-11-09 S3: emit-swift's in four).
                    (tool-defects (remove-duplicates (mapcar #'rest tool-unexpected)
                                                     :test #'equal :from-end t))
                    (tool-lexical (count-if (lambda (d) (lexical-binding-text-p (second d)))
                                            tool-defects))
                    ;; the core the cells start from was saved (internal record of 2026-12-17)
                    (core-ok (getf tools :core))
                    (tool-fail (+ (length tool-defects) (length tool-broken)
                                  (if tool-complete 0 1)
                                  (if core-ok 0 1)))
                    ;; After the cold child, which is what leaves the
                    ;; scratch cache warm enough for this to cost seconds.
                    (isolation (multiple-value-list
                                (run-isolation src scratch systems)))
                    (iso-ok (first isolation))
                    (iso-failures (second isolation))
                    (pass (+ cold-pass iso-ok tool-pass (if core-ok 1 0)))
                    (fail (+ cold-fail (length iso-failures) tool-fail))
                    (seconds (/ (float (- (get-internal-real-time) start))
                                internal-time-units-per-second)))
               (when verbose
                 (format t "~&cold-compile-guard: ~D system~:P + ~D standalone file~:P, ~
                            ~D undefined-variable warning~:P, ~D lexical binding~:P, ~
                            ~D isolated failure~:P, ~
                            ~D tools/ file~:P LOADed cold (~D full WARNING~:P, ~
                            ~D lexical binding~:P, ~@[~,1F s~]~:[~;?~]), ~,1F s~%"
                         (length systems) (length *standalone-files*)
                         (length warnings) (length lexical) (length iso-failures)
                         (length tool-files) (- (length tool-defects) tool-lexical) tool-lexical
                         (getf tools :seconds) (null (getf tools :seconds)) seconds))
               (unless pin-ok
                 (format t "~&  child compiled ~A~%  this image loaded ~A~%"
                         (or pin "(no pin line — child died before ASDF?)") src))
               (unless (and done (zerop code))
                 (format t "~&  child exit ~D, finished: ~A — last lines:~%" code
                         (if done "yes" "no"))
                 (let ((lines (uiop:split-string out :separator '(#\Newline))))
                   (dolist (l (last lines 25)) (format t "    ~A~%" l))))
               (when unexpected
                 (let ((contexts (warning-contexts out)))
                   (dolist (w (remove-duplicates unexpected :test #'equal))
                     (format t "~&  undefined variable ~A (loading ~A)~%" (cdr w) (car w))
                     (dolist (ctx (gethash (cdr w) contexts))
                       (format t "      in ~A~%      file ~A~%" (cdr ctx) (car ctx))))))
               (when lexical
                 (let ((contexts (warning-contexts out)))
                   (dolist (w lexical)
                     (format t "~&  lexical binding of the special ~A, not the dynamic one: a LET before its DEFVAR (loading ~A)~%"
                             (cdr w) (car w))
                     (dolist (ctx (gethash (cons :lexical (cdr w)) contexts))
                       (format t "      in ~A~%      file ~A~%" (cdr ctx) (car ctx))))))
               (dolist (b broken)
                 (format t "~&  did not load: ~A~%" b))
               (dolist (f iso-failures)
                 (format t "~&  does not compile from its own declared dependencies: ~A~%    ~A~%"
                         (car f) (cdr f)))
               (unless core-ok
                 (format t "~&  check 3's cells had no core to start from: ~A~%"
                         (or (getf tools :failed) "not reported")))
               ;; a cell child the runtime killed: what the runtime said, from
               ;; that child's own output
               (dolist (d (getf tools :deaths))
                 (format t "~&  ~A~%" d))
               (unless tool-complete
                 (format t "~&  tools/ files the gate LOADs: ~:[~D derived, ~D reported~;not derived~2*~]~@[ — ~A~]~%"
                         (null tool-count) tool-count (length tool-files) (getf tools :failed)))
               (dolist (d tool-defects)
                 (format t "~&  ~:[WARNING~;LEXICAL BINDING~] in ~A (loading ~{~A~^, ~}): ~A~%"
                         (lexical-binding-text-p (second d)) (first d)
                         (loop for w in tool-unexpected
                               when (equal (rest w) d) collect (first w))
                         (second d)))
               (dolist (b tool-broken)
                 (format t "~&  tools/ file did not LOAD cold: ~A~%    ~A~%" (car b) (cdr b)))
               (values pass fail))))
      (uiop:delete-directory-tree (pathname scratch)
                                  :validate t :if-does-not-exist :ignore))))

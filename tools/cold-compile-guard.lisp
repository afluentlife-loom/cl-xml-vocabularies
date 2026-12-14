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
;;;; per-form oracle of internal record of 2026-11-09) in a FORK of the cold child, so each
;;;; meets a fresh copy of an image holding every system, and every
;;;; WARNING is recorded with the file being loaded when it was signalled.
;;;; A full WARNING is red, and so is a file whose LOAD errors or whose
;;;; fork reports nothing: a bare cold COMPILE-FILE of most of these files
;;;; aborts at the first package its own LOAD makes, with no warning to
;;;; count (internal record of 2026-11-09), and that must never read as clean.
;;;;
;;;; COST. The 2026-08-22 and 08-30 figures above were the guard's first
;;;; two checks when it was new. Measured in the gate since: 238 s of a
;;;; 3,938 s gate (the review of 2026-11-09), the cold compile of every
;;;; system and the 53 isolation children being nearly all of it. The
;;;; third check adds what internal record of 2026-11-09 S2 records (derivation ~25 s, the
;;;; forks ~15 s at *TOOLS-PARALLELISM* 2). The lexical binding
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
  "How many forks of the cold child LOAD tools/ files at once. Two:
   measured 2026-11-09 on the x86-64 Intel Mac, the 107 files take 14.9 s at two, and
   two is what a host running a sibling's images can spare.")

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
            ;; The tools/ files the gate LOADs (internal record of 2026-11-09), each LOADed in
            ;; a FORK of this image: a fresh copy of it in a millisecond,
            ;; where a new SBCL is a 30 s load of the systems. This image
            ;; never loads the guard file (it is in the set, and a second
            ;; LOAD of a file hides its own forward references): fork 0
            ;; LOADs it as its cell, then derives the set.
            (require :sb-posix)
            ;; Every fork is a copy of this heap. Having compiled every system
            ;; this image holds up to 1.8 GB, 187 MB of it alive, and a fork
            ;; whose own collection had to copy that died of it (`Heap
            ;; exhausted', or `misuse of mprotect()'; internal record of 2026-12-04 S4): collected
            ;; here, once, for all of them.
            (sb-ext:gc :full t)
            (let ((t0 (get-internal-real-time))
                  (heap (sb-kernel:dynamic-usage))
                  (ends '())
                  (guard-file "tools/cold-compile-guard.lisp"))
              (labels ((result-path (id) (format nil "~Atool-~D.sexp" ,scratch id))
                       (cell (file)
                         ;; (ERROR WARNINGS), a warning (RED-P FROM TEXT),
                         ;; FROM the file being loaded when it was signalled;
                         ;; red, a full WARNING or the lexical binding of a
                         ;; special (internal record of 2026-11-09)
                         (let ((ws '()) (err nil))
                           (handler-case
                               (handler-bind
                                   ((warning
                                      (lambda (w)
                                        (push (list (or (not (typep w 'style-warning))
                                                        (typep w 'sb-kernel:asterisks-around-lexical-variable-name))
                                                    (if *load-truename*
                                                        (enough-namestring *load-truename* ,src)
                                                        file)
                                                    (substitute #\Space #\Newline (princ-to-string w)))
                                              ws)
                                        (muffle-warning w))))
                                 (let ((*standard-output* (make-broadcast-stream))
                                       (*error-output* (make-broadcast-stream)))
                                   (load (merge-pathnames file ,src))))
                             (error (e)
                               (setf err (substitute #\Space #\Newline (princ-to-string e)))))
                           (list err (nreverse ws))))
                       (fetch (id)
                         (let ((p (result-path id)))
                           (and (probe-file p)
                                (with-open-file (in p)
                                  (with-standard-io-syntax
                                    (let ((*read-eval* nil)) (read in nil)))))))
                       (run-forks (jobs work)
                         ;; JOBS (ID . ARG): WORK's value on ARG, in a fork,
                         ;; written for FETCH; ,*tools-parallelism* at a time
                         (let ((pending jobs) (running '())
                               (wnohang (symbol-value (find-symbol "WNOHANG" "SB-POSIX"))))
                           (loop while (or pending running)
                                 do (loop while (and pending (< (length running) ,*tools-parallelism*))
                                          do (let ((job (pop pending)))
                                               (finish-output) (finish-output *error-output*)
                                               (let ((pid (uiop:symbol-call :sb-posix :fork)))
                                                 (when (zerop pid)
                                                   (ignore-errors
                                                    (let ((value (funcall work (cdr job))))
                                                      (with-open-file (o (result-path (car job))
                                                                         :direction :output
                                                                         :if-exists :supersede)
                                                        (with-standard-io-syntax (prin1 value o)))))
                                                   (sb-ext:exit :code 0 :abort t))
                                                 (push (list pid (get-internal-real-time) (car job)) running))))
                                    (sleep 0.05)
                                    (dolist (r running)
                                      (cond ((multiple-value-bind (pid status)
                                                 (uiop:symbol-call :sb-posix :waitpid (first r) wnohang)
                                               (when (plusp pid)
                                                 ;; waitpid's word: a signal's number, or 256 times the exit code
                                                 (push (cons (third r) (if (zerop (logand status 127))
                                                                           (format nil "exit ~D" (ash status -8))
                                                                           (format nil "signal ~D" (logand status 127))))
                                                       ends)))
                                             (setf running (remove r running)))
                                            ((> (- (get-internal-real-time) (second r))
                                                (* 600 internal-time-units-per-second))
                                             (uiop:symbol-call :sb-posix :kill (first r) 9))))))))
                (run-forks (list (cons 0 guard-file))
                           (lambda (f)
                             (list (cell f)
                                   (let ((*standard-output* (make-broadcast-stream))
                                         (*error-output* (make-broadcast-stream)))
                                     (handler-bind ((warning #'muffle-warning))
                                       (ignore-errors
                                        (uiop:symbol-call "COLD-COMPILE-GUARD" "GATE-LOADED-TOOLS" ,src)))))))
                (let* ((head (fetch 0))
                       (files (second head))
                       (jobs (loop for f in (remove guard-file files :test #'string=)
                                   for i from 1 collect (cons i f))))
                  (if (null files)
                      (format t "~&~A tools-failed the set of tools/ files the gate LOADs was not derived (fork 0: ~A)~%"
                              ,*marker* (if head
                                            (or (first (first head)) "no set")
                                            (format nil "reported nothing, ~A" (cdr (assoc 0 ends)))))
                      (progn
                        (format t "~&~A tools ~D~%" ,*marker* (length files))
                        (finish-output)
                        (run-forks jobs #'cell)
                        (dolist (job (if (member guard-file files :test #'string=)
                                         (cons (cons 0 guard-file) jobs)
                                         jobs))
                          (let ((c (if (zerop (car job)) (first head) (fetch (car job)))))
                            (format t "~&~A tool ~A~%" ,*marker* (cdr job))
                            (cond ((null c)
                                   (format t "~&~A tool-broken ~A | its fork reported nothing (~A; signal 9 is this guard's, at 600 s)~%"
                                           ,*marker* (cdr job) (cdr (assoc (car job) ends))))
                                  ((first c)
                                   (format t "~&~A tool-broken ~A | ~A~%" ,*marker* (cdr job) (first c))))
                            (dolist (w (and c (second c)))
                              (when (first w)
                                (format t "~&~A tool-warning ~A | ~A | ~A~%"
                                        ,*marker* (cdr job) (second w) (third w))))))))
                  (format t "~&~A tools-done ~,1F~%" ,*marker*
                          (/ (float (- (get-internal-real-time) t0)) internal-time-units-per-second))
                  ;; what the forks were given, and what a collection leaves
                  (sb-ext:gc :full t)
                  (format t "~&~A fork-heap ~D | ~D~%" ,*marker*
                          (round heap 1048576) (round (sb-kernel:dynamic-usage) 1048576))
                  (finish-output))))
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
    (multiple-value-bind (out err code)
        (uiop:run-program (cons (namestring sb-ext:*runtime-pathname*) args)
                          :output :string :error-output :output
                          :ignore-error-status t
                          ;; every FASL into SCRATCH (decision of 2026-11-09, internal record of 2026-11-14)
                          :environment (uiop:symbol-call "CL-XML-VOCABULARIES/VERIFY"
                                                         "CHILD-FASL-ENVIRONMENT" scratch))
      (declare (ignore err))
      (values out code))))

(defun parse-child-output (out)
  "→ (values PIN WARNINGS DONE-COUNT BROKEN TOOLS LEXICALS), WARNINGS a
   list of (SYSTEM . NAME) in order of appearance, SYSTEM being the system
   whose load was in progress; BROKEN the systems whose load signalled.
   LEXICALS, (SYSTEM . NAME) the same way, a special LET-bound lexically
   before its DEFVAR (internal record of 2026-11-09).
   TOOLS, the third check's report: a plist of :COUNT (the derived set's
   size, NIL if it was not derived), :FILES (those reported), :WARNINGS
   ((FILE FROM TEXT) per full WARNING), :BROKEN ((FILE . MESSAGE)),
   :FAILED (why the set was not derived), :SECONDS and :HEAP, (GIVEN LEFT) in
   MB: what the forks inherited and what a full collection then left."
  (let ((pin nil) (warnings '()) (lexicals '()) (broken '()) (done nil) (current nil)
        (tool-count nil) (tool-files '()) (tool-warnings '()) (tool-broken '())
        (tool-failed nil) (tool-seconds nil) (fork-heap nil))
    (with-input-from-string (in out)
      (loop for line = (read-line in nil) while line
            do (let ((p (search *marker* line)))
                 (when p
                   (let* ((rest (string-trim " " (subseq line (+ p (length *marker*)))))
                          (space (position #\Space rest))
                          (kind (subseq rest 0 space))
                          (arg (if space (string-trim " " (subseq rest space)) ""))
                          (fields (mapcar (lambda (s) (string-trim " " s))
                                          (uiop:split-string arg :separator "|"))))
                     (cond ((string= kind "pin") (setf pin arg))
                           ((string= kind "system") (setf current arg))
                           ((string= kind "warning") (push (cons current arg) warnings))
                           ((string= kind "lexical") (push (cons current arg) lexicals))
                           ((string= kind "broken") (push arg broken))
                           ((string= kind "tools") (setf tool-count (parse-integer arg :junk-allowed t)))
                           ((string= kind "tools-failed") (setf tool-failed arg))
                           ((string= kind "tools-done")
                            (setf tool-seconds (ignore-errors
                                                (let ((*read-eval* nil)) (read-from-string arg)))))
                           ((string= kind "fork-heap")
                            (setf fork-heap (mapcar (lambda (f) (parse-integer f :junk-allowed t)) fields)))
                           ((string= kind "tool") (push arg tool-files))
                           ((string= kind "tool-broken")
                            (push (cons (first fields) (format nil "~{~A~^ | ~}" (rest fields)))
                                  tool-broken))
                           ((string= kind "tool-warning")
                            ;; FILE | FROM | TEXT, the text possibly holding a | of its own
                            (push (list (first fields) (second fields)
                                        (format nil "~{~A~^ | ~}" (cddr fields)))
                                  tool-warnings))
                           ((string= kind "done")
                            (setf done (parse-integer arg :junk-allowed t)))))))))
    (values pin (nreverse warnings) done (nreverse broken)
            (list :count tool-count :files (nreverse tool-files)
                  :warnings (nreverse tool-warnings) :broken (nreverse tool-broken)
                  :failed tool-failed :seconds tool-seconds :heap fork-heap)
            (nreverse lexicals))))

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
             (out (nth-value 0 (uiop:run-program
                                (cons (namestring sb-ext:*runtime-pathname*) args)
                                :output :string :error-output :output
                                :ignore-error-status t
                                ;; every FASL into SCRATCH (decision of 2026-11-09, internal record of 2026-11-14)
                                :environment (uiop:symbol-call "CL-XML-VOCABULARIES/VERIFY"
                                                               "CHILD-FASL-ENVIRONMENT" scratch))))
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
   LOADs (GATE-LOADED-TOOLS) that LOADed cold, each in a fork of the cold
   child, with no full WARNING and no lexical binding of a special; FAIL
   counts each distinct full WARNING or lexical-binding style warning, by
   the file it came from and its text, however many cells met it (an
   undefined variable in *ALLOWLIST* excepted), each file whose LOAD
   signalled or whose fork reported nothing, plus one if the set was not
   derived or not every file of it was reported. One cell more: the heap the
   forks inherit was collected first (internal record of 2026-12-04 S4)."
  (let* ((systems (resolved-systems systems))
         (src (source-directory))
         (scratch (scratch-directory))
         (start (get-internal-real-time)))
    (unwind-protect
         (multiple-value-bind (out code) (run-child src scratch systems)
           (multiple-value-bind (pin warnings done broken tools lexicals) (parse-child-output out)
             (let* ((pin-ok (and pin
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
                    ;; a quarter over what a collection leaves; uncollected it
                    ;; was 1.6 to 9.7 times that (internal record of 2026-12-04 S4)
                    (heap-ok (destructuring-bind (&optional given left) (getf tools :heap)
                               (and given left (<= given (* 5/4 left)))))
                    (tool-fail (+ (length tool-defects) (length tool-broken)
                                  (if tool-complete 0 1)
                                  (if heap-ok 0 1)))
                    ;; After the cold child, which is what leaves the
                    ;; scratch cache warm enough for this to cost seconds.
                    (isolation (multiple-value-list
                                (run-isolation src scratch systems)))
                    (iso-ok (first isolation))
                    (iso-failures (second isolation))
                    (pass (+ cold-pass iso-ok tool-pass (if heap-ok 1 0)))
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
               (unless heap-ok
                 (format t "~&  the forks were given a heap not collected first: ~{~A MB, and a full collection leaves ~A MB~}~%"
                         (or (getf tools :heap) '("not reported" "?"))))
               ;; a fork the runtime killed: what the runtime said, wherever in
               ;; the child's output it fell
               (when (or tool-broken (getf tools :failed))
                 (loop for (line next) on (uiop:split-string out :separator '(#\Newline))
                       when (search "fatal error encountered in SBCL" line)
                         do (format t "~&  ~A ~A~%" line next)))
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

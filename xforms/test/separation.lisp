;;;; xforms/test/separation.lisp — THE SEPARATION RULE, as a guard.
;;;;
;;;; XForms lives in xforms/ so that it can leave (David, 2026-10-15). That is
;;;; only true while three things hold, and each is checked here against the
;;;; tree's SOURCE, with the structural instruments, never grep:
;;;;
;;;;   1. THE ENGINE NAMES NO XFORMS. No component file of an engine system
;;;;      (the systems of cl-xml-vocabularies.asd) carries an xfc symbol, the
;;;;      xfc namespace URI, a path into xforms/, the XForms systems' or
;;;;      packages' names, or a symbol named for XForms — read through the code
;;;;      DOM (symbol, keyword, call and definer names; string and docstring
;;;;      values; comments), so a word inside another word is not a hit and a
;;;;      symbol is told from a string. A spec CITATION of "XForms 1.1" in a
;;;;      comment, docstring or the spec registry's titles is allowed — specs/
;;;;      is the shared registry — and so are the registry's two spec keys,
;;;;      :XFORMS-11 and :XFORMS-20, which name a document, not this code.
;;;;      No engine system depends on an XForms system (sm:'s system graph).
;;;;   2. XFORMS LIVES UNDER xforms/. Every component of an XForms system is a
;;;;      file under xforms/, and none is missing (sm:'s component lists).
;;;;   3. ONE ENTRY. tools/verify-everything.lisp names XForms in code only
;;;;      inside the one form that loads the XForms test system and runs one
;;;;      suite, "xforms"; data/gate-roster.sexp lists that one suite.
;;;;
;;;; Each rule is a function of its INPUTS (files, systems, the gate file, the
;;;; roster), so the guard is falsified by handing it a violating input.

(in-package #:cl-xml-vocabularies-xforms/test)

(defparameter +coupling-text-pattern+
  "(^|[^a-z0-9])xfc([^a-z0-9]|$)|xforms/|cl-xml-vocabularies-xforms|urn:cl-xml-vocabularies:xforms-compiler"
  "Rule 1 over TEXT — strings, docstrings, comments: the xfc prefix or package
   as a word, a path into xforms/, the XForms systems' and packages' name, the
   xfc namespace URI. `XForms' alone, a spec's name, is not here.")

(defparameter +coupling-name-pattern+
  "(^|[^a-z0-9])(xfc|xforms)([^a-z0-9]|$)|cl-xml-vocabularies-xforms"
  "Rule 1 over NAMES — a symbol's, keyword's, call's or definer's name, or its
   package: xfc or xforms as a word of the name, or the XForms package.")

(defparameter +spec-identity-names+ '("XFORMS-11" "XFORMS-20")
  "The spec registry's keys for XForms 1.1 and XForms 2.0
   (src/spec-cohesion/corpus.lisp *SPEC-META*, extract.lisp
   *DECLARED-DOCUMENTS*): a document's identity in the shared registry, as
   specs/xforms-rec11.xml is, so allowed under rule 1.")

(defparameter +engine-coupling-booked+
  '()
  "Rule 1's booking: (RELATIVE-PATH . HITS) for each engine file that still
   names XForms, HITS the measured count. Empty when the engine is separate;
   a file whose count differs either way — or a booked file now clean — fails,
   so a booking cannot go stale. XL1 (2026-10-16) booked four files — Q3's
   xfc provider and its exports in src/xquery, the channel's docstring naming
   its :XFC row, the XF2 / XF3 suites in test/xqueryx-tests.lisp — and XL2
   moved all of it here, retiring the booking.")

(defun coupling-query ()
  "The code-DOM XPath rule 1 asks of one file: each coupling node as a
   one-line description."
  (format nil "(//*[@name[matches(., '~a', 'i')][not(. = (~{'~a'~^, ~}))] or @package[matches(., '~a', 'i')]]
                 ! concat('name ', local-name(), ' ', @package, ':', @name)),
               (//(string|docstring)[matches(@value, '~a', 'i')]
                 ! concat(local-name(), ' ', substring(normalize-space(@value), 1, 120))),
               (//comment()[matches(., '~a', 'i')]
                 ! concat('comment ', substring(normalize-space(.), 1, 120)))"
          +coupling-name-pattern+ +spec-identity-names+ +coupling-name-pattern+
          +coupling-text-pattern+ +coupling-text-pattern+))

(defun file-coupling (path)
  "Rule 1 over the file at PATH: the list of its coupling nodes' descriptions,
   or (:unreadable MESSAGE) when the code DOM cannot read it — a file the guard
   cannot read is not a file it has cleared."
  (handler-case
      (let* ((doc (handler-bind ((warning #'muffle-warning)) (cd:file-document path)))
             (r (cd:code-query doc (coupling-query))))
        (if (listp r) r (list r)))
    (error (e) (list (list :unreadable (princ-to-string e))))))

(defun project-root ()
  "The checkout being guarded: the engine system's own directory."
  (asdf:system-source-directory "cl-xml-vocabularies"))

(defun relative (path &optional (root (project-root)))
  (enough-namestring path root))

(defun nested-checkout (path &optional (root (project-root)))
  "The directory strictly below ROOT, at or above PATH's own, that is a
   checkout of its own — it holds a .git: a FILE pointing elsewhere for a git
   worktree (.claude/worktrees/*), a directory for a clone — or NIL when PATH
   is ROOT's. Asked of the file system, not of git: the .git entry is what
   makes a directory another checkout, and asking it needs no subprocess.
   Issue #13 (2026-10-19): sm: walks every .asd under ROOT, so a nested
   worktree's xforms/ copy was counted among this checkout's components and
   read :OUTSIDE-XFORMS — red on any machine with such a worktree."
  (let* ((top (pathname-directory (truename root)))
         (dir (pathname-directory (pathname path)))
         (n (length top)))
    (when (and (> (length dir) n) (equal (subseq dir 0 n) top))
      (loop for k from (1+ n) to (length dir)
            for d = (make-pathname :directory (subseq dir 0 k)
                                   :name nil :type nil :version nil
                                   :defaults (pathname path))
            when (probe-file (merge-pathnames ".git" d))
              return d))))

(defun own-systems (systems &optional (root (project-root)))
  "SYSTEMS (sm:'s table) less every system a nested checkout under ROOT
   defines: one whose component paths, found and missing, all lie inside a
   NESTED-CHECKOUT. The table does not carry a system's .asd, and an .asd's
   components sit under its own directory, so where they lie says whose it
   is. A component of ROOT's own systems that strays outside xforms/ is still
   ROOT's, and rule 2 still sees it (issue #13)."
  (remove-if (lambda (entry)
               (let ((paths (append (getf (cdr entry) :files)
                                    (getf (cdr entry) :missing))))
                 (and paths
                      (every (lambda (p) (nested-checkout p root)) paths))))
             systems))

(defun map-systems (&optional (root (project-root)))
  "sm:'s system table for ROOT: (NAME :deps … :files … :missing …) for every
   defsystem in every .asd under it that is ROOT's own, not a nested
   checkout's (OWN-SYSTEMS). tools/source-map.lisp — this checkout's, whatever
   ROOT is — is loaded on first use; it reads source, so it answers whether or
   not a system loads."
  (unless (find-package "SOURCE-MAP")
    (load (merge-pathnames "tools/source-map.lisp" (project-root))))
  (funcall (find-symbol "MAP-TREE" "SOURCE-MAP") (namestring root))
  (own-systems (symbol-value (find-symbol "*SYSTEMS*" "SOURCE-MAP")) root))

(defun engine-system-p (name)
  (or (string= name "cl-xml-vocabularies")
      (eql 0 (search "cl-xml-vocabularies/" name))))

(defun xforms-system-p (name)
  (or (string= name "cl-xml-vocabularies-xforms")
      (eql 0 (search "cl-xml-vocabularies-xforms/" name))))

(defun engine-component-files (systems)
  "Every .lisp component file of the engine systems in SYSTEMS, once."
  (remove-duplicates
   (loop for (name . plist) in systems
         when (engine-system-p name)
           append (remove-if-not (lambda (f) (search ".lisp" f)) (getf plist :files)))
   :test #'string=))

(defun rule-1-violations (files &key (root (project-root)) (booked +engine-coupling-booked+))
  "Rule 1 over FILES: ((RELATIVE-PATH HITS EXPECTED) …) for each file whose
   coupling count is not its booked count (0 when unbooked), and each booked
   file that is not among FILES. HITS is the descriptions."
  (let ((out '()))
    (dolist (f files)
      (let* ((rel (relative f root))
             (hits (file-coupling f))
             (expected (or (cdr (assoc rel booked :test #'string=)) 0)))
        (unless (= (length hits) expected)
          (push (list rel hits expected) out))))
    (dolist (b booked)
      (unless (find (car b) files :key (lambda (f) (relative f root)) :test #'string=)
        (push (list (car b) :not-a-component (cdr b)) out)))
    (nreverse out)))

(defun engine-dependency-violations (systems)
  "Rule 1 over the system graph: (ENGINE-SYSTEM XFORMS-SYSTEM) for each engine
   system that depends on an XForms system."
  (loop for (name . plist) in systems
        when (engine-system-p name)
          append (loop for d in (getf plist :deps)
                       when (xforms-system-p d) collect (list name d))))

(defun rule-2-violations (systems &key (root (project-root)))
  "Rule 2: (SYSTEM FILE WHY) for each XForms-system component outside
   xforms/ or missing; (:no-xforms-system) when SYSTEMS defines none."
  (let ((home (namestring (merge-pathnames "xforms/" root)))
        (out '()) (seen nil))
    (loop for (name . plist) in systems
          when (xforms-system-p name)
            do (setf seen t)
               (dolist (f (getf plist :files))
                 (unless (eql 0 (search home f))
                   (push (list name (relative f root) :outside-xforms) out)))
               (dolist (f (getf plist :missing))
                 (push (list name (relative f root) :missing) out)))
    (if seen (nreverse out) (list (list :no-xforms-system)))))

(defun gate-entry-query ()
  "The code-DOM XPath rule 3 asks of the gate file: the code nodes that name
   XForms OUTSIDE the one entry, the entry being the smallest form around the
   \"xforms\" suite that also holds its LOAD-SUITE; then the counts of entries
   and of the entry's loads, each as a line."
  (format nil "let $entries := //call[@name = 'RUN-SUITE-FN'][string[1][matches(@value, '~a|xforms', 'i')]],
                   $block := $entries[1]/ancestor::*[.//call[@name = 'LOAD-SUITE']][1],
                   $named := (//*[@name[matches(., '~a', 'i')] or @package[matches(., '~a', 'i')]]
                              | //string[matches(@value, '~a|~a', 'i')])
               return (concat('entries ', count($entries)),
                       concat('labels ', string-join($entries/string[1]/@value, ',')),
                       concat('loads ', count($block//call[@name = 'LOAD-SUITE'])),
                       $named[not(ancestor::* intersect $block)]
                         ! concat('outside ', local-name(), ' ', (@value, @name)[1]))"
          +coupling-text-pattern+ +coupling-name-pattern+ +coupling-name-pattern+
          +coupling-text-pattern+ +coupling-name-pattern+))

(defun rule-3-violations (gate-file roster-file)
  "Rule 3 over GATE-FILE (tools/verify-everything.lisp) and ROSTER-FILE
   (data/gate-roster.sexp): a list of reasons, empty when the gate reaches
   XForms through exactly one entry."
  (let* ((lines (handler-case
                    (let ((r (cd:code-query
                              (handler-bind ((warning #'muffle-warning)) (cd:file-document gate-file))
                              (gate-entry-query))))
                      (if (listp r) r (list r)))
                  (error (e) (list (format nil "unreadable ~a" e)))))
         (roster (with-open-file (s roster-file) (let ((*read-eval* nil)) (read s))))
         (roster-xforms (remove-if-not (lambda (e)
                                         (let ((n (if (consp e) (car e) e)))
                                           (or (search "xforms" n :test #'char-equal)
                                               (search "xfc" n :test #'char-equal))))
                                       roster))
         (out '()))
    (unless (equal (first lines) "entries 1") (push (first lines) out))
    (unless (equal (second lines) "labels xforms") (push (second lines) out))
    (unless (equal (third lines) "loads 1") (push (third lines) out))
    (dolist (l (nthcdr 3 lines)) (push l out))
    (unless (equal roster-xforms '("xforms"))
      (push (format nil "roster ~s" roster-xforms) out))
    (nreverse out)))

(defun rule-3-if-arg-violations (gate-file roster-file)
  "Rule 3 over a copy of GATE-FILE whose SCXML entry's IF is given a fourth
   argument loading the XForms test system: the planting internal record of 2026-11-26 F6 made
   against the SCXML guard, which a guard built this way read GREEN while
   the code DOM did not project an IF's arguments past its third
   (internal record of 2026-11-26 F9; internal record of 2026-11-27 projects them). NIL when the planting cannot
   be made (the entry's text not found once)."
  (let* ((text (uiop:read-file-string gate-file))
         (end "(push (list \"scxml\" 0 1 nil) results))")
         (at (search end text)))
    (when (and at (null (search end text :start2 (1+ at))))
      ;; the copy's name is one the guard's patterns do not match: its file
      ;; element is among the nodes the guard reads
      (let ((planted (merge-pathnames (format nil "gate-if-arg-~36r.lisp" (random (expt 36 8) (make-random-state t)))
                                      (uiop:temporary-directory))))
        (unwind-protect
             (progn
               (with-open-file (s planted :direction :output :if-exists :supersede)
                 (write-string (subseq text 0 (+ at (length end) -1)) s)
                 (format s "~%        (load-suite :cl-xml-vocabularies-xforms/test))")
                 (write-string (subseq text (+ at (length end))) s))
               (rule-3-violations planted roster-file))
          (when (probe-file planted) (delete-file planted)))))))

(defun test-xquery-reader-xl1-separation ()
  "XL1 (2026-10-16): the separation rule, each rule over this checkout."
  (format t "~%--- XL1: the separation rule (xforms/README.md) ---~%")
  (let* ((root (project-root))
         (systems (map-systems root))
         (files (engine-component-files systems))
         (rule-1 (rule-1-violations files :root root)))
    (check "xl1 sm: maps the engine's systems and their components" t
           (and (> (length files) 300) t))
    (dolist (v rule-1)
      (check (format nil "xl1 rule 1, engine file names XForms: ~a (~a hits, booked ~a)"
                     (first v) (if (listp (second v)) (length (second v)) (second v)) (third v))
             nil (second v)))
    (check "xl1 rule 1, every engine file's XForms coupling at its booking" nil
           (mapcar #'first rule-1) :test #'equal)
    (check "xl1 rule 1, no engine system depends on an XForms system" nil
           (engine-dependency-violations systems) :test #'equal)
    (check "xl1 rule 2, every XForms component lives under xforms/" nil
           (rule-2-violations systems :root root) :test #'equal)
    (check "xl1 rule 3, the gate reaches XForms through one entry" nil
           (rule-3-violations (merge-pathnames "tools/verify-everything.lisp" root)
                              (merge-pathnames "data/gate-roster.sexp" root))
           :test #'equal)
    ;; not blind past an IF's third argument (internal record of 2026-11-27; internal record of 2026-11-26 F9)
    (check "xl1 rule 3 sees XForms loaded as the SCXML entry's IF's fourth argument"
           '("outside keyword CL-XML-VOCABULARIES-XFORMS/TEST")
           (rule-3-if-arg-violations (merge-pathnames "tools/verify-everything.lisp" root)
                                     (merge-pathnames "data/gate-roster.sexp" root))
           :test #'equal)))

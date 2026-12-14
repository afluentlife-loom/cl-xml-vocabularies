;;;; scxml/test/separation.lisp — the separation rule, as a guard
;;;; (internal record of 2026-11-25's design: "a system of its own … as xforms/ is").
;;;;
;;;; SCXML lives in scxml/ so that it can leave, as XForms can. Three rules,
;;;; each checked against the tree's source with the structural instruments
;;;; xforms/test/separation.lisp uses (the code DOM for names, strings and
;;;; comments; tools/source-map.lisp for systems and their components):
;;;;
;;;;   1. THE ENGINE NAMES NO SCXML. No component file of an engine system
;;;;      (cl-xml-vocabularies.asd's) carries the scxml prefix or package as
;;;;      a word, a path into scxml/, the SCXML systems' or packages' names,
;;;;      the SCXML namespace URI or the trace's; no engine system depends on
;;;;      an SCXML system.
;;;;   2. SCXML LIVES UNDER scxml/. Every component of an SCXML system is a
;;;;      file under scxml/, and none is missing.
;;;;   3. ONE ENTRY. tools/verify-everything.lisp names SCXML only inside the
;;;;      one form that loads the SCXML test system and runs the suite
;;;;      "scxml"; data/gate-roster.sexp lists that one suite.
;;;;
;;;; Each rule is a function of its inputs, so the guard is falsified by
;;;; handing it a violating input (internal record of 2026-11-26 H3 F6).

(in-package #:cl-xml-vocabularies-scxml/test)

(defparameter +scxml-text-pattern+
  "(^|[^a-z0-9])scxml([^a-z0-9]|$)|scxml/|cl-xml-vocabularies-scxml|2005/07/scxml|urn:cl-xml-vocabularies:scxml-trace"
  "Rule 1 over TEXT — strings, docstrings, comments.")

(defparameter +scxml-name-pattern+
  "(^|[^a-z0-9])scxml([^a-z0-9]|$)|cl-xml-vocabularies-scxml"
  "Rule 1 over NAMES — a symbol's, keyword's, call's or definer's name, or its package.")

(defun scxml-coupling-query ()
  (format nil "(//*[@name[matches(., '~a', 'i')] or @package[matches(., '~a', 'i')]]
                 ! concat('name ', local-name(), ' ', @package, ':', @name)),
               (//(string|docstring)[matches(@value, '~a', 'i')]
                 ! concat(local-name(), ' ', substring(normalize-space(@value), 1, 120))),
               (//comment()[matches(., '~a', 'i')]
                 ! concat('comment ', substring(normalize-space(.), 1, 120)))"
          +scxml-name-pattern+ +scxml-name-pattern+ +scxml-text-pattern+ +scxml-text-pattern+))

(defun scxml-file-coupling (path)
  "Rule 1 over the file at PATH: its coupling nodes' descriptions, or
   ((:unreadable MESSAGE)) — a file the guard cannot read is not cleared."
  (handler-case
      (let* ((doc (handler-bind ((warning #'muffle-warning)) (cd:file-document path)))
             (r (cd:code-query doc (scxml-coupling-query))))
        (if (listp r) r (list r)))
    (error (e) (list (list :unreadable (princ-to-string e))))))

(defun project-root ()
  (asdf:system-source-directory "cl-xml-vocabularies"))

(defun systems-of-tree (&optional (root (project-root)))
  "tools/source-map.lisp's system table for ROOT: (NAME :deps … :files …
   :missing …), each .asd under ROOT that is ROOT's own (a nested checkout's
   systems, whose files all lie under a directory holding a .git, left out)."
  (unless (find-package "SOURCE-MAP")
    (load (merge-pathnames "tools/source-map.lisp" (project-root))))
  (funcall (find-symbol "MAP-TREE" "SOURCE-MAP") (namestring root))
  (let ((top (namestring (truename root))))
    (remove-if (lambda (entry)
                 (let ((paths (append (getf (cdr entry) :files) (getf (cdr entry) :missing))))
                   (and paths
                        (every (lambda (p)
                                 (let ((rel (and (eql 0 (search top p)) (subseq p (length top)))))
                                   (and rel (loop for i = (position #\/ rel) then (position #\/ rel :start (1+ i))
                                                  while i
                                                    thereis (probe-file (concatenate 'string top (subseq rel 0 i) "/.git"))))))
                               paths))))
               (symbol-value (find-symbol "*SYSTEMS*" "SOURCE-MAP")))))

(defun engine-system-name-p (name)
  (or (string= name "cl-xml-vocabularies") (eql 0 (search "cl-xml-vocabularies/" name))))

(defun scxml-system-name-p (name)
  (or (string= name "cl-xml-vocabularies-scxml") (eql 0 (search "cl-xml-vocabularies-scxml/" name))))

(defun engine-files (systems)
  (remove-duplicates
   (loop for (name . plist) in systems
         when (engine-system-name-p name)
           append (remove-if-not (lambda (f) (search ".lisp" f)) (getf plist :files)))
   :test #'string=))

(defun scxml-rule-1-violations (files)
  "Rule 1 over FILES: (FILE HITS) for each that names SCXML."
  (loop for f in files
        for hits = (scxml-file-coupling f)
        when hits collect (list f hits)))

(defun scxml-dependency-violations (systems)
  (loop for (name . plist) in systems
        when (engine-system-name-p name)
          append (loop for d in (getf plist :deps)
                       when (scxml-system-name-p d) collect (list name d))))

(defun scxml-rule-2-violations (systems &optional (root (project-root)))
  (let ((home (namestring (merge-pathnames "scxml/" (truename root))))
        (out '()) (seen nil))
    (loop for (name . plist) in systems
          when (scxml-system-name-p name)
            do (setf seen t)
               (dolist (f (getf plist :files))
                 (unless (eql 0 (search home f)) (push (list name f :outside-scxml) out)))
               (dolist (f (getf plist :missing))
                 (push (list name f :missing) out)))
    (if seen (nreverse out) (list (list :no-scxml-system)))))

(defun scxml-gate-entry-query ()
  "The gate file's code nodes naming SCXML OUTSIDE the one entry — the
   smallest form around the \"scxml\" suite that holds its LOAD-SUITE — then
   the counts of entries and loads, each as a line."
  (format nil "let $entries := //call[@name = 'RUN-SUITE-FN'][string[1][@value = 'scxml']],
                   $block := $entries[1]/ancestor::*[.//call[@name = 'LOAD-SUITE']][1],
                   $named := (//*[@name[matches(., '~a', 'i')] or @package[matches(., '~a', 'i')]]
                              | //string[matches(@value, '~a', 'i')])
               return (concat('entries ', count($entries)),
                       concat('loads ', count($block//call[@name = 'LOAD-SUITE'])),
                       $named[not(ancestor::* intersect $block)]
                         ! concat('outside ', local-name(), ' ', (@value, @name)[1]))"
          +scxml-name-pattern+ +scxml-name-pattern+ +scxml-text-pattern+))

(defun scxml-rule-3-violations (gate-file roster-file)
  "Rule 3: reasons, empty when the gate reaches SCXML through one entry and
   the roster lists the one suite."
  (let* ((lines (handler-case
                    (let ((r (cd:code-query
                              (handler-bind ((warning #'muffle-warning)) (cd:file-document gate-file))
                              (scxml-gate-entry-query))))
                      (if (listp r) r (list r)))
                  (error (e) (list (format nil "unreadable ~a" e)))))
         (roster (with-open-file (s roster-file) (let ((*read-eval* nil)) (read s))))
         (named (remove-if-not (lambda (e) (search "scxml" (if (consp e) (car e) e) :test #'char-equal)) roster))
         (out '()))
    (unless (equal (first lines) "entries 1") (push (first lines) out))
    (unless (equal (second lines) "loads 1") (push (second lines) out))
    (dolist (l (nthcdr 2 lines)) (push l out))
    (unless (equal named '("scxml")) (push (format nil "roster ~s" named) out))
    (nreverse out)))

(defun scxml-rule-3-if-arg-violations (gate-file roster-file)
  "Rule 3 over a copy of GATE-FILE whose XForms entry's IF is given a fourth
   argument loading the SCXML system: internal record of 2026-11-26 F6's planted-if-arg, which
   the guard read GREEN while the code DOM did not project an IF's
   arguments past its third (internal record of 2026-11-26 F9; internal record of 2026-11-27 projects them). NIL
   when the planting cannot be made (the entry's text not found once)."
  (let* ((text (uiop:read-file-string gate-file))
         (end "(push (list \"xforms\" 0 1 nil) results))")
         (at (search end text)))
    (when (and at (null (search end text :start2 (1+ at))))
      ;; the copy's name is one the guard's patterns do not match: its file
      ;; element is among the nodes the guard reads
      (let ((planted (merge-pathnames (format nil "gate-if-arg-~d.lisp" (sb-posix:getpid))
                                      (uiop:temporary-directory))))
        (unwind-protect
             (progn
               (with-open-file (s planted :direction :output :if-exists :supersede)
                 (write-string (subseq text 0 (+ at (length end) -1)) s)
                 (format s "~%        (load-suite :cl-xml-vocabularies-scxml))")
                 (write-string (subseq text (+ at (length end))) s))
               (scxml-rule-3-violations planted roster-file))
          (when (probe-file planted) (delete-file planted)))))))

(defun test-separation ()
  (format t "~&  -- the separation rule --~%")
  (let* ((root (project-root))
         (systems (systems-of-tree root))
         (files (engine-files systems)))
    (check "separation: the engine's component files are mapped" t (> (length files) 300))
    (check "separation rule 1: no engine file names SCXML" nil
           (mapcar (lambda (v) (enough-namestring (first v) root)) (scxml-rule-1-violations files)))
    (check "separation rule 1: no engine system depends on an SCXML system" nil
           (scxml-dependency-violations systems))
    (check "separation rule 2: every SCXML component is under scxml/" nil
           (scxml-rule-2-violations systems root))
    (check "separation rule 3: the gate reaches SCXML through one entry" nil
           (scxml-rule-3-violations (merge-pathnames "tools/verify-everything.lisp" root)
                                    (merge-pathnames "data/gate-roster.sexp" root)))
    ;; nor blind past an IF's third argument (internal record of 2026-11-27; internal record of 2026-11-26 F6, F9)
    (check "separation rule 3 sees SCXML loaded as the XForms entry's IF's fourth argument"
           '("outside keyword CL-XML-VOCABULARIES-SCXML")
           (scxml-rule-3-if-arg-violations (merge-pathnames "tools/verify-everything.lisp" root)
                                           (merge-pathnames "data/gate-roster.sexp" root)))
    ;; the guard is not blind: a file that names SCXML is found
    (let ((planted (merge-pathnames (format nil "scxml-separation-~d.lisp" (sb-posix:getpid))
                                    (uiop:temporary-directory))))
      (unwind-protect
           (progn
             (with-open-file (s planted :direction :output :if-exists :supersede)
               (write-string "(in-package #:cl-user)
(defun scxml-thing () \"In cl-xml-vocabularies-scxml.\" 1)
" s))
             (check "separation rule 1 sees a planted file naming SCXML" 1
                    (length (scxml-rule-1-violations (list (namestring planted))))))
        (when (probe-file planted) (delete-file planted))))))

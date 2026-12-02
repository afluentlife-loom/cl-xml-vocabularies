;;;; test/reltable/capability-conformance-tests.lisp — the capability rows'
;;;; conformance EVIDENCE (data/capabilities.xml) against the drivers that
;;;; declare it, LOADED: the complete table reads each ledger's TEXT at a
;;;; commit (REltable-complete::EVIDENCE-VALUE), and here that reading is
;;;; held to the value the gate itself runs with.
;;;;
;;;; Its own child, apart from complete-tests: loading cl-xml-vocabularies/test
;;;; into the complete child made that suite 447.6 s against ~21 s light
;;;; (measured 2026-10-04 by the rev-uri session). Narrative capabilities-2026-10.
;;;;
;;;;   PARITY   every evidence's rows, read from text, EQUAL the loaded
;;;;            variable's value — so a booked count the table derives is the
;;;;            count the gate's ledgers hold;
;;;;   SCOPE    every scope prefix names a set in the SUITE's population (the
;;;;            drivers' own set lists), not in the ledger being counted: a
;;;;            ledger cannot tell a typo from a clean scope — both match no
;;;;            row (the rev-uri session's point, 2026-10-04).

(defpackage #:capability-conformance-tests
  (:use #:cl)
  (:local-nicknames (#:dom #:cl-xml-vocabularies/dom))
  (:export #:run))

(in-package #:capability-conformance-tests)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (label ok &optional detail)
  (if ok (incf *pass*) (incf *fail*))
  (format t "~&  ~:[x~;+~]  ~a~@[ — ~a~]~%" ok label (unless ok detail)))

(defun root () (namestring (asdf:system-source-directory :cl-xml-vocabularies)))

(defun xpath (expr node)
  (handler-case
      (cl-xml-vocabularies/eval:evaluate-xpath
       expr :environment (cl-xml-vocabularies/eval:make-environment :context-item node))
    (error (e) (list :error (princ-to-string e)))))

(defun strings (v) (mapcar #'princ-to-string (if (listp v) v (list v))))

(defun pointer-symbol (href)
  "The variable HREF's pointer names — path#variable(pkg::*name*) — in the
   loaded image, or NIL."
  (let* ((open (search "#variable(" href))
         (inner (and open (subseq href (+ open 10) (1- (length href)))))
         (colons (and inner (search "::" inner))))
    (and colons (find-package (string-upcase (subseq inner 0 colons)))
         (find-symbol (string-upcase (subseq inner (+ colons 2))) (string-upcase (subseq inner 0 colons))))))

(defparameter *populations*
  '(("test/qt3-driver.lisp" "CL-XML-VOCABULARIES/TEST" "*QT3-IMPLEMENTED-SETS*" "*QT3-XQUERY-BAND-SETS*")
    ("test/sparql-dawg/manifest.lisp" "CL-XML-VOCABULARIES/SPARQL-DAWG" "*MANIFEST-CEILINGS*"))
  "Per evidence FILE, the variables listing the sets its suite RUNS — the
   population a scope prefix must name something in. Keys as
   CONFORMANCE-COUNTS reads them: the CAR of a cons, else the entry.")

(defun population (file)
  (let ((entry (assoc file *populations* :test #'string=)))
    (and entry
         (loop for name in (cddr entry)
               for s = (find-symbol name (second entry))
               append (and s (boundp s)
                           (mapcar (lambda (r) (let ((k (if (consp r) (car r) r))) (if (stringp k) k (princ-to-string k))))
                                   (symbol-value s)))))))

(defun scope-typos (file scope)
  "SCOPE's prefixes that name no set in FILE's population."
  (let ((sets (population file)))
    (remove-if (lambda (p) (some (lambda (k) (uiop:string-prefix-p p k)) sets)) scope)))

(defun run ()
  "(values PASS FAIL)."
  (setf *pass* 0 *fail* 0)
  (format t "~&--- capability evidence against the loaded drivers ---~%")
  (let* ((root (root))
         (declared (dom:parse-xml (uiop:read-file-string (merge-pathnames "data/capabilities.xml" root))))
         (evidence (let ((v (xpath "//*:evidence[@kind != 'clean-suite']" declared))) (if (listp v) v (list v))))
         (hrefs (remove-duplicates (mapcar (lambda (e) (princ-to-string (xpath "string(@href)" e))) evidence) :test #'string=)))
    (let ((bad '()))
      (dolist (href hrefs)
        (let ((sym (pointer-symbol href)))
          (multiple-value-bind (rows state)
              (reltable-complete::evidence-value (format nil "rev:cl-xml-vocabularies@WORKTREE/~a" href))
            (unless (and sym (boundp sym) (null state) (equal rows (symbol-value sym)))
              (push (list href (and sym (boundp sym)) state) bad)))))
      (check "every evidence read from TEXT equals the loaded variable the gate runs with"
             (and hrefs (null bad)) (format nil "~d pointers; differ ~s" (length hrefs) bad)))
    (let ((typos '()) (scoped 0))
      (dolist (e evidence)
        (let* ((href (princ-to-string (xpath "string(@href)" e)))
               (file (subseq href 0 (position #\# href)))
               (scope (remove "" (uiop:split-string (princ-to-string (xpath "string(@scope)" e)) :separator " ") :test #'string=)))
          (when scope
            (incf scoped)
            (unless (assoc file *populations* :test #'string=)
              (push (list file :no-population) typos))
            (let ((miss (scope-typos file scope)))
              (when miss (push (list href miss) typos))))))
      (check "every scope prefix names a set the suite runs (its population, not the ledger)"
             (and (plusp scoped) (null typos)) (format nil "~d scoped evidence; typos ~s" scoped typos)))
    ;; the check's own known-bad cell: a typo IS caught, a real prefix is not
    (check "… a typo'd prefix is caught (prodd/), a real one passes (prod/)"
           (and (equal (scope-typos "test/qt3-driver.lisp" '("prodd/")) '("prodd/"))
                (null (scope-typos "test/qt3-driver.lisp" '("prod/")))
                (null (scope-typos "test/sparql-dawg/manifest.lisp" '("sparql/sparql11/update-silent/"))))))
  (format t "~&  capability-conformance: ~d pass, ~d fail~%" *pass* *fail*)
  (values *pass* *fail*))

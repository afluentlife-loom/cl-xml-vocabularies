;;;; test/ccl-qt3.lisp — the gate label ccl-qt3 (internal record of 2026-12-12; decision of 2026-12-12's second CCL label):
;;;; the W3C QT3 subset of test/ccl-qt3-sets.lisp runs in a COLD Clozure CL and every case ends
;;;; as it does in the gate's own SBCL.
;;;;
;;;;   load       a cold CCL child (test/ccl-qt3-child.lisp) with a 16 MB thread stack (-Z 16M),
;;;;              its source registry the directories this image's cl-xml-vocabularies/test was
;;;;              loaded from, its FASLs a fresh cache in this process's temporary directory:
;;;;              the test system loads (LOADED), cl-xml-vocabularies resolves to this image's
;;;;              tree (PIN), and no system loads from outside the registry (LEAKS 0);
;;;;   sets       each set run in the child AND in this image through the driver
;;;;              (RUN-QT3-TEST-SET), one check a set: its totals, and every case's outcome and
;;;;              error code, equal. The oracle is this run's SBCL, never a stored file.
;;;;
;;;; THE ABSENCE RULE is ccl-smoke's, from its locator (CCL-SMOKE-TESTS::LOCATE-CCL): $CCL when
;;;; set — a host that names one is a CCL gate host, and a CCL it names that is not there FAILS
;;;; both labels — else the project's place for it, ~/play/ccl/1.14/ccl/, which, found, is run
;;;; and required. A host with neither skips the label BY NAME.
;;;;
;;;; THE SECOND LABEL, ccl-qt3-full (internal record of 2026-12-12), is the same comparison of the rest of the gate's
;;;; implemented QT3 list (test/ccl-qt3-sets.lisp's REST-SETS: every set ccl-qt3 does not run),
;;;; under the same absence rule: a label of its own because its child runs for minutes where
;;;; ccl-qt3's runs for seconds.
;;;;
;;;; RUN (ccl-qt3) and RUN-FULL (ccl-qt3-full) return (values PASS FAIL SKIP).
;;;;
;;;; THE MACHINERY IS SHARED (decision of 2026-12-12): RUN-LABEL takes the sets file both Lisps run
;;;; (*SUITE*: QT3's here, test/ccl-xslt30-sets.lisp for the ccl-xslt30 labels), a command line
;;;; for a cold SBCL child to run SBCL's side in place of this image (a suite whose heap is not
;;;; the gate's), and a bounded list of booked differences (*BOOKINGS*, each with its cause).
;;;; QT3's labels use none of the three.

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../tools/load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:ccl-qt3-tests
  (:use #:cl)
  (:export #:run #:run-full #:compare-sets #:run-label #:*suite* #:*bookings*))

(in-package #:ccl-qt3-tests)

(defparameter *child-seconds* 3600
  "The longest the CCL child may take: its cold build of the test system and the sets. Past
   it the child is killed and the label fails.")

(defparameter *thread-stack* "16M"
  "The CCL child's thread stack (its -Z): fn/format-number's deepest cases need more than
   CCL's 2 MB, whose frames are deeper than SBCL's (internal record of 2026-12-12).")

(defvar *suite* '(:file "test/ccl-qt3-sets.lisp" :package "CCL-QT3-SETS")
  "The sets file the comparison runs on both Lisps and its package, which exports RUN-SETS,
   PRINT-CASES and CASE-LINE: QT3's, unless a label binds another (the ccl-xslt30 labels,
   test/ccl-xslt30.lisp: test/ccl-xslt30-sets.lisp).")

(defvar *bookings* '()
  "The booked differences of the label running: ((SET CASE CAUSE) ...). A booked case may end
   otherwise on CCL than on SBCL and its set's check still passes, the difference printed with
   its CAUSE; any other difference fails the set. QT3's labels book none; the ccl-xslt30 labels'
   (test/ccl-xslt30.lisp) each name a cause in data/host-differences.sexp or the record.")

(defun smoke (name)
  "ccl-smoke's function NAME: its locator and registry walk are this label's too."
  (unless (find-package "CCL-SMOKE-TESTS")
    (load (merge-pathnames "test/ccl-smoke.lisp"
                           (asdf:system-source-directory "cl-xml-vocabularies"))))
  (fdefinition (find-symbol name "CCL-SMOKE-TESTS")))

(defun sets-package ()
  "Load *SUITE*'s sets file here when it is not; its package."
  (or (find-package (getf *suite* :package))
      (progn (load (merge-pathnames (getf *suite* :file) (funcall (smoke "ROOT"))))
             (find-package (getf *suite* :package)))))

(defun xslt30-root ()
  "The XSLT 3.0 corpus this image's driver reads (its *XSLT30-ROOT*), so a child reads the
   same; the empty string when the driver is not loaded here."
  (let ((s (find-symbol "*XSLT30-ROOT*" "CL-XML-VOCABULARIES/TEST")))
    (if (and s (boundp s) (symbol-value s)) (namestring (symbol-value s)) "")))

(defun run-child (ccl directory sets &optional launch)
  "Run the cold CCL child under CCL with SETS, its FASL cache and its log in DIRECTORY:
   (values LINES EXIT-CODE SECONDS), EXIT-CODE :TIMEOUT when it outlived *CHILD-SECONDS*.
   *SUITE* names the sets file it runs. LAUNCH, when given, is the command line before the
   child's file, in place of CCL's (the ccl-xslt30-full label's cold SBCL)."
  (let* ((root (funcall (smoke "ROOT")))
         (dirs (funcall (smoke "REGISTRY-DIRECTORIES") "cl-xml-vocabularies/test"))
         (log (merge-pathnames "child.log" directory))
         (registry (format nil "(:source-registry ~{(:directory ~s) ~}:ignore-inherited-configuration)" dirs))
         (translations (format nil "(:output-translations (t (~s :implementation :**/ :*.*.*)) :ignore-inherited-configuration)"
                               (namestring (merge-pathnames "fasl/" directory))))
         (base (namestring (symbol-value (find-symbol "*QT3-BASE-PATH*" "CL-XML-VOCABULARIES/TEST"))))
         (started (get-internal-real-time))
         (process (uiop:launch-program
                   (append (or launch (list ccl "-Z" *thread-stack* "-n" "-b" "-l"))
                           (list (namestring (merge-pathnames "test/ccl-qt3-child.lisp" root))))
                   ;; the child's variables put in its environment here, not
                   ;; by env(1) (internal record of 2026-12-15)
                   :environment (harness-os:environment-with
                                 (list (format nil "CL_SOURCE_REGISTRY=~a" registry)
                                       (format nil "ASDF_OUTPUT_TRANSLATIONS=~a" translations)
                                       (format nil "CCL_QT3_ROOT=~a" root)
                                       (format nil "CCL_QT3_DIRECTORIES=~{~a~^~%~}" dirs)
                                       (format nil "CCL_QT3_BASE=~a" base)
                                       (format nil "CCL_QT3_SETS=~{~a~^~%~}" sets)
                                       (format nil "CCL_QT3_SETS_FILE=~a" (getf *suite* :file))
                                       (format nil "CCL_QT3_SETS_PACKAGE=~a" (getf *suite* :package))
                                       (format nil "CCL_XSLT30_ROOT=~a" (xslt30-root))))
                   :input nil :output log :error-output :output :if-output-exists :supersede)))
    (loop while (and (uiop:process-alive-p process)
                     (< (- (get-internal-real-time) started) (* *child-seconds* internal-time-units-per-second)))
          do (sleep 1))
    (let ((code (if (uiop:process-alive-p process)
                    (progn (uiop:terminate-process process :urgent t) (uiop:wait-process process) :timeout)
                    (uiop:wait-process process))))
      (values (with-open-file (in log :external-format :utf-8)
                (loop for line = (read-line in nil) while line collect line))
              code
              (/ (- (get-internal-real-time) started) internal-time-units-per-second)))))

(defun child-sets (lines)
  "The child's sets as a table SET -> (TOTALS-TEXT . CASE-LINES), from its SET and CASE lines."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (l lines table)
      (cond ((eql 0 (search "SET " l))
             ;; SET name TAB totals TAB seconds
             (let* ((tab (position #\Tab l))
                    (tab2 (position #\Tab l :start (1+ tab))))
               (setf (gethash (subseq l 4 tab) table) (list (subseq l (1+ tab) tab2)))))
            ((eql 0 (search "CASE " l))
             (let* ((text (subseq l 5)) (set (subseq text 0 (position #\Tab text))))
               (push text (cdr (gethash set table)))))))))

(defun line-after (lines prefix)
  "The text after PREFIX of the first of LINES beginning with it, or NIL."
  (let ((line (find-if (lambda (l) (eql 0 (search prefix l))) lines)))
    (and line (subseq line (length prefix)))))

(defun image-sets (results)
  "This image's RUN-SETS RESULTS ((SET TOTALS CASES) ...) as CHILD-SETS gives a child's: a
   table SET -> (TOTALS-TEXT . CASE-LINES, newest first), each line *SUITE*'s CASE-LINE."
  (let ((table (make-hash-table :test 'equal))
        (case-line (find-symbol "CASE-LINE" (sets-package))))
    (dolist (r results table)
      (destructuring-bind (set totals cases) r
        (setf (gethash set table)
              (cons (format nil "~{~(~a~)~^ ~}" totals)
                    (reverse (mapcar (lambda (c) (funcall case-line set c)) cases))))))))

(defun booking (line)
  "The *BOOKINGS* entry for a CASE-LINE (SET TAB CASE TAB ...), or NIL."
  (let* ((tab (position #\Tab line))
         (tab2 (and tab (position #\Tab line :start (1+ tab)))))
    (and tab2
         (find-if (lambda (b) (and (string= (first b) (subseq line 0 tab))
                                   (string= (second b) (subseq line (1+ tab) tab2))))
                  *bookings*))))

(defun set-check (set sbcl ccl)
  "(LABEL OK DETAIL) for SET: SBCL's (TOTALS-TEXT . CASE-LINES, newest first) against the
   CCL child's, the same shape (IMAGE-SETS, CHILD-SETS). A difference in a case *BOOKINGS*
   names passes, its cause in DETAIL; the totals may then differ too."
  (let* ((ours (reverse (cdr sbcl)))
         (ours-totals (car sbcl))
         (theirs (reverse (cdr ccl)))
         (theirs-totals (car ccl))
         (differ (append
                  (loop for o in ours
                        unless (member o theirs :test #'string=)
                          collect (cons o (format nil "SBCL ~a" (substitute #\Space #\Tab o))))
                  (loop for c in theirs
                        unless (member c ours :test #'string=)
                          collect (cons c (format nil "CCL ~a" (substitute #\Space #\Tab c))))))
         (unbooked (remove-if #'booking differ :key #'car))
         (booked (remove-if-not #'booking differ :key #'car)))
    (list (format nil "~a: ~d cases, each case's outcome and code as SBCL's" set (length ours))
          (and sbcl ccl (null unbooked) (= (length ours) (length theirs))
               (or booked (equal ours-totals theirs-totals)))
          (format nil "totals SBCL ~a, CCL ~a~@[; ~{~a~^; ~}~]~@[; booked: ~{~a~^; ~}~]"
                  (or ours-totals "(no answer)") (or theirs-totals "(no answer)")
                  (mapcar #'cdr (subseq unbooked 0 (min 20 (length unbooked))))
                  (mapcar (lambda (d) (format nil "~a (~a)" (cdr d) (third (booking (car d)))))
                          booked)))))

(defun child-checks (host program code seconds lines root)
  "The checks every child's run answers: it exits 0, cl-xml-vocabularies is this image's tree,
   the test system loads cold, no system from outside the registry. HOST names it in each."
  (let ((pin (line-after lines "PIN "))
        (loaded (line-after lines "LOADED "))
        (failed (line-after lines "LOAD-FAILED "))
        (leaks (line-after lines "LEAKS ")))
    (list (list (format nil "~a: the child exits 0" host)
                (eql code 0)
                (format nil "~a exited ~a after ~,1f s~@[; ~a~]" program code seconds
                        (unless (eql code 0)
                          (format nil "last lines: ~{~a~^ | ~}" (last lines 6)))))
          (list (format nil "~a: cl-xml-vocabularies resolves to this image's tree" host)
                (equal pin root) (format nil "PIN ~a, this image ~a" pin root))
          (list (format nil "~a: cl-xml-vocabularies/test loads cold" host) (and loaded (not failed))
                (or failed (format nil "in ~a" loaded)))
          (list (format nil "~a: no system from outside the registry" host) (equal leaks "0")
                (format nil "LEAKS ~a~{; ~a~}" leaks
                        (remove-if-not (lambda (l) (eql 0 (search "LEAK " l))) lines))))))

(defun compare-sets (ccl sets &optional sbcl-launch)
  "Run SETS in this image and in a cold CCL child under CCL: (values CHECKS SECONDS LINES),
   CHECKS (LABEL OK DETAIL) each, SECONDS the child's wall time, LINES its output. With
   SBCL-LAUNCH (a command line, RUN-CHILD's LAUNCH), SBCL's side is a cold SBCL child too,
   run first, its checks among CHECKS: a suite whose heap is not the gate's."
  (let* ((root (funcall (smoke "ROOT")))
         (directory (uiop:ensure-directory-pathname
                     (merge-pathnames (format nil "ccl-qt3-~36r" (random (expt 36 8) (make-random-state t)))
                                      (uiop:temporary-directory))))
         (sbcl-directory (merge-pathnames "sbcl/" directory))
         (sbcl-checks '()))
    (ensure-directories-exist sbcl-directory)
    (unwind-protect
         (let* ((sbcl-started (get-internal-real-time))
                (sbcl (if sbcl-launch
                          (multiple-value-bind (lines code seconds) (run-child nil sbcl-directory sets sbcl-launch)
                            (setf sbcl-checks (child-checks "sbcl" (first sbcl-launch) code seconds lines root))
                            (child-sets lines))
                          (image-sets (funcall (find-symbol "RUN-SETS" (sets-package)) sets))))
                (sbcl-seconds (/ (- (get-internal-real-time) sbcl-started) internal-time-units-per-second)))
           (multiple-value-bind (lines code seconds) (run-child ccl directory sets)
             (let ((loaded (line-after lines "LOADED "))
                   (ran (line-after lines "RAN "))
                   (theirs (child-sets lines)))
               (format t "~&  ~d ~a sets: SBCL ran them in ~,1f s~:[~; (a cold child)~]; the CCL child ~,1f s (loaded in ~a, ran in ~a)~%"
                       (length sets) (getf *suite* :package) sbcl-seconds sbcl-launch seconds
                       (or loaded "-") (or ran "-"))
               (values
                (append
                 sbcl-checks
                 (child-checks "ccl" ccl code seconds lines root)
                 ;; CCL's compiler left alone by the load (decision of 2026-12-14; internal record of 2026-12-14): ccl-smoke's check
                 (list (funcall (smoke "STORE-PATCH-CHECK") lines))
                 (loop for set in sets
                       collect (set-check set (gethash set sbcl) (gethash set theirs))))
                seconds
                lines))))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun run-label (label sets &key (suite *suite*) sbcl-launch (bookings *bookings*))
  "The label LABEL: the cold CCL child and SETS (a function of no arguments, called only
   where a CCL is) compared with this image's run of them, under the absence rule (above).
   SUITE is the sets file (*SUITE*); SBCL-LAUNCH, a function of no arguments called only where
   a CCL is, gives the command line of a cold SBCL child to run SBCL's side in place of this
   image (COMPARE-SETS); BOOKINGS the differences it books (*BOOKINGS*). (values PASS FAIL
   SKIP)."
  (multiple-value-bind (ccl named name) (funcall (smoke "LOCATE-CCL"))
    (let* ((*suite* suite)
           (*bookings* bookings)
           (skip 0)
           (cells (cond (ccl (values (compare-sets ccl (funcall sets)
                                                   (and sbcl-launch (funcall sbcl-launch)))))
                        (named
                         (list (list "ccl: the CCL $CCL names is there" nil
                                     (format nil "$CCL is ~a, which is not a file: this host names a CCL, so the label is required here" name))))
                        (t
                         (format t "~&  [~a: NOT RUN — no Clozure CL on this host ($CCL unset, none at ~~/play/ccl/1.14/ccl/).~
                                    ~%   It examined NOTHING here; a CCL gate host runs it.]~%" label)
                         (setf skip 1)
                         '())))
           (pass 0) (fail 0))
      (dolist (c cells)
        (destructuring-bind (check ok detail) c
          (if ok
              (incf pass)
              (progn (incf fail)
                     (format t "~&  ~a FAIL ~a~%    ~a~%" label check detail)))))
      (when ccl
        (format t "~&  ~a: ~a; ~d of ~d checks~%" label ccl pass (+ pass fail))
        ;; the compiler patch's state and the ephemeral collector's, shown green or red
        (dolist (c cells)
          (when (search "compiler patch" (first c))
            (format t "~&  ~a: ~a~%" label (third c)))))
      (values pass fail skip))))

(defun run ()
  "The ccl-qt3 label: test/ccl-qt3-sets.lisp's *SETS*. (values PASS FAIL SKIP)."
  (run-label "ccl-qt3" (lambda () (symbol-value (find-symbol "*SETS*" (sets-package))))))

(defun run-full ()
  "The ccl-qt3-full label: the rest of the gate's implemented QT3 list, every set of it
   ccl-qt3 does not run (test/ccl-qt3-sets.lisp's REST-SETS). (values PASS FAIL SKIP)."
  (run-label "ccl-qt3-full" (lambda () (funcall (find-symbol "REST-SETS" (sets-package))))))

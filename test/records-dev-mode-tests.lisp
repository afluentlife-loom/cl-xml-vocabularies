;;;; test/records-dev-mode-tests.lisp — dev-records mode chooses its own
;;;; FASL cache by itself, and an image or FASL that mixes the modes is
;;;; refused rather than half-loaded.
;;;;
;;;;   (records-dev-mode-tests:run)  =>  (:pass N :fail M :failures (...))
;;;;
;;;; Every cell is a FRESH child SBCL: the property is what happens at image
;;;; start, which no warm image can show. Children are pinned to this
;;;; checkout's tree (CL_SOURCE_REGISTRY), as tools/play-worktree.sh pins.
;;;; The first dev child compiles dom into the dev cache (~40 s); later
;;;; ones load from it.

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "../tools/load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

(defpackage #:records-dev-mode-tests
  (:use #:cl)
  (:export #:run))

(in-package #:records-dev-mode-tests)

(defun root () (namestring (asdf:system-source-directory :cl-xml-vocabularies)))

(defun child (forms &key dev)
  "Run FORMS (strings) in a fresh pinned SBCL — this image's own runtime and
   core, whatever PATH holds; (values exit-code output).
   DEV sets CL_XML_VOCABULARIES_DEV_RECORDS=1 and nothing else."
  (let ((env (append (list (format nil "CL_SOURCE_REGISTRY=~a/~a" (string-right-trim "/" (root))
                                     ;; the host's search-path separator: ASDF reads `;' on Windows
                                     (uiop:inter-directory-separator)))
                     (when dev (list "CL_XML_VOCABULARIES_DEV_RECORDS=1")))))
    (unless (find-package "CL-XML-VOCABULARIES/VERIFY")
      (let ((*standard-output* (make-broadcast-stream)))
        (load (asdf:system-relative-pathname :cl-xml-vocabularies "tools/verify-everything.lisp"))))
    ;; a RELEASE child's FASLs in a scratch of its own (decision of 2026-11-09,
    ;; internal record of 2026-11-14); a DEV child's go to the dev-records root by the .asd's own
    ;; rule — the property the dev cells test
    (uiop:symbol-call
     "CL-XML-VOCABULARIES/VERIFY" "CALL-WITH-CHILD-FASL-SCRATCH"
     (lambda (environment scratch)
       (declare (ignore scratch))
       (multiple-value-bind (out err code)
           (uiop:run-program
            (append
             ;; the RUNNING runtime and core, never a PATH sbcl (internal record of 2026-12-08, decision of 2026-12-08)
             (list (namestring sb-ext:*runtime-pathname*) "--core" (namestring sb-ext:*core-pathname*)
                   "--dynamic-space-size" "2048" "--non-interactive"
                   "--load" (namestring (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
             (loop for f in forms append (list "--eval" f)))
            :output :string :error-output :string :ignore-error-status t
            ;; ENV put in the scratch's environment here, not by env(1) (internal record of 2026-12-15)
            :environment (harness-os:environment-with env environment))
         (values code (concatenate 'string out err)))))))

(defun squash (s)
  "S with every run of whitespace one space: the debugger's report may
   wrap a long message anywhere."
  (with-output-to-string (o)
    (let ((space nil))
      (loop for c across s
            do (if (member c '(#\Space #\Newline #\Tab #\Return))
                   (setf space t)
                   (progn (when space (write-char #\Space o) (setf space nil))
                          (write-char c o)))))))

(defun found-p (needle output)
  "T when NEEDLE is in OUTPUT, whitespace-normalised. A BOOLEAN: RUN counts
   only T as a pass, and SEARCH's position read as a failure (2026-10-05)."
  (and (search needle (squash output)) t))

(defun answer (output tag)
  "The text after `TAG ' on its line in OUTPUT, or NIL."
  (let ((p (search (format nil "~a " tag) output)))
    (and p (subseq output (+ p (length tag) 1) (or (position #\Newline output :start p) (length output))))))

(defparameter +probe+
  "(progn
     (handler-bind ((warning #'muffle-warning)) (asdf:load-system \"cl-xml-vocabularies/dom\"))
     (format t \"~&RUNTIME ~a|~a|~a~%\" sb-ext:*runtime-pathname* sb-ext:*core-pathname* (lisp-implementation-version))
     (format t \"~&MODE ~a~%\" (symbol-value (find-symbol \"*RECORD-MODE*\" \"CL-XML-VOCABULARIES/RECORDS\")))
     (format t \"~&SLOTS ~a~%\" (length (sb-mop:class-slots (find-class (find-symbol \"PIECE-DOCUMENT\" \"CL-XML-VOCABULARIES/DOM\")))))
     (format t \"~&FASL ~a~%\" (namestring (first (asdf:output-files 'asdf:compile-op
       (asdf:find-component \"cl-xml-vocabularies/dom\" '(\"src/dom\" \"piece\")))))))")

(defun dev-root () (namestring (uiop:xdg-cache-home "common-lisp" "dev-records/")))

(defun stamp-file ()
  "A one-record file compiled in RELEASE by the parent, to be loaded by a
   DEV child."
  (let ((src (merge-pathnames "records-stamp.lisp" (uiop:temporary-directory))))
    (with-open-file (o src :direction :output :if-exists :supersede)
      (write-string "(in-package #:cl-user)
(cl-xml-vocabularies/records:define-record (stamp-probe) (a 1))" o))
    src))

(defun this-runtime ()
  "RUNTIME|CORE|VERSION of this image, as +PROBE+'s RUNTIME line prints a
   child's: a child spawned from it must print the same (decision of 2026-12-08)."
  (format nil "~a|~a|~a" sb-ext:*runtime-pathname* sb-ext:*core-pathname* (lisp-implementation-version)))

(defun cells ()
  (multiple-value-bind (dcode dout) (child (list +probe+) :dev t)
    (multiple-value-bind (rcode rout) (child (list +probe+))
      (list
       (cons "dev child loads" (lambda () (or (eql 0 dcode) (list :exit dcode (subseq dout (max 0 (- (length dout) 600)))))))
       (cons "dev: *record-mode* is :DEV from the env var alone"
             (lambda () (equal "DEV" (answer dout "MODE"))))
       (cons "dev: piece-document's layout is the one table slot"
             (lambda () (equal "1" (answer dout "SLOTS"))))
       (cons "dev: FASLs go under the dev-records cache root"
             (lambda () (let ((f (answer dout "FASL"))) (and f (eql 0 (search (dev-root) f))))))
       (cons "dev child runs this image's runtime, core and version (decision of 2026-12-08)"
             (lambda () (or (equal (this-runtime) (answer dout "RUNTIME"))
                            (list :child (answer dout "RUNTIME") :parent (this-runtime)))))
       (cons "release child loads" (lambda () (or (eql 0 rcode) (list :exit rcode))))
       (cons "release child runs this image's runtime, core and version (decision of 2026-12-08)"
             (lambda () (or (equal (this-runtime) (answer rout "RUNTIME"))
                            (list :child (answer rout "RUNTIME") :parent (this-runtime)))))
       (cons "release: *record-mode* is :RELEASE"
             (lambda () (equal "RELEASE" (answer rout "MODE"))))
       (cons "release: piece-document has its real slots"
             (lambda () (let ((n (answer rout "SLOTS"))) (and n (> (parse-integer n) 20)))))
       (cons "release: FASLs are NOT under the dev-records root"
             (lambda () (let ((f (answer rout "FASL"))) (and f (not (search (dev-root) f))))))
       (cons "refused: dev requested after records loaded in release"
             (lambda ()
               (multiple-value-bind (code out)
                   (child (list "(asdf:load-system \"cl-xml-vocabularies/records\")"
                                "(push :cl-xml-vocabularies-dev-records *features*)"
                                "(asdf:load-asd (asdf:system-source-file \"cl-xml-vocabularies\"))"))
                 (and (not (eql 0 code)) (found-p "already loaded cl-xml-vocabularies/records in RELEASE" out)))))
       (cons "refused: a RELEASE-compiled record FASL loaded into a dev image"
             (lambda ()
               (let* ((src (stamp-file))
                      (fasl (compile-file src :output-file (merge-pathnames "records-stamp.fasl" src))))
                 (multiple-value-bind (code out)
                     (child (list "(asdf:load-system \"cl-xml-vocabularies/records\")"
                                  (format nil "(load ~s)" (namestring fasl)))
                            :dev t)
                   (and (not (eql 0 code)) (found-p "compiled in :RELEASE mode" out))))))))))

(defun run ()
  (let ((pass 0) (failures '()))
    (loop for (name . thunk) in (cells)
          for ok = (handler-case (funcall thunk) (error (e) (list :error (princ-to-string e))))
          do (if (eq ok t) (incf pass) (push (list name ok) failures)))
    (list :pass pass :fail (length failures) :failures (nreverse failures))))

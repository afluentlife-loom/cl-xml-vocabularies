;;;; tools/rust-stylesheet-census.lisp — every W3C XSLT 3.0 suite
;;;; stylesheet through the Rust printer; the refusals, by name.
;;;;
;;;; Usage (cold image, FROM THE PROJECT ROOT; ~minutes):
;;;;   sbcl --dynamic-space-size 3072 --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/rust-stylesheet-census.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/rust-census:run)'
;;;;
;;;; WHAT IT MEASURES. tools/compile-stylesheet-rust.lisp refuses every
;;;; head, axis, function and stylesheet feature it does not yet print,
;;;; BY NAME (its `unsupported' condition). This census binds that
;;;; condition to the printer's PLACEHOLDER restart, so one stylesheet
;;;; reports ALL its doors, and histograms the names over the suite:
;;;; the door whose opening compiles the most stylesheets is the first
;;;; to open (step 4 of the Rust arc). Stylesheets the ENGINE refuses
;;;; (static errors the suite tests for, modules meant for inclusion,
;;;; packages) are a separate column, not doors; printer ERRORS other
;;;; than a refusal are a third column — those are bugs.
;;;;
;;;; Output: rust-xml-vocabularies/docs/door-census.md (the histogram
;;;; and the tallies) and door-census.tsv (one row per stylesheet:
;;;; status, then its doors), which the ratchet reads to pick the
;;;; zero-door set.

(unless (find-package "CL-XML-VOCABULARIES/RUST-STYLESHEET")
  (load (merge-pathnames "tools/compile-stylesheet-rust.lisp"
                         (asdf:system-source-directory "cl-xml-vocabularies"))))

(defpackage #:cl-xml-vocabularies/rust-census
  (:nicknames #:rust-census)
  (:use #:cl)
  (:export #:run #:census-stylesheet #:*suite-root* #:*output-dir*))

(in-package #:cl-xml-vocabularies/rust-census)

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; CORPUS-CACHE:CORPUS-ROOT below must be readable: this file is LOADed,
;; not a component of a system that could declare the dependency.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))

(defparameter *suite-root*
  (corpus-cache:corpus-root :xslt30-test "tests/"))

(defparameter *corpus-root*
  (corpus-cache:corpus-root :xslt30-test)
  "The suite's root, bound as the printer's *CORPUS-ROOT* while a
   stylesheet is printed: the root the ratchet binds (its XSLT30-ROOT, the
   xslt30 driver's *XSLT30-ROOT*), so a path a module names prints under
   it and is no door. Until internal record of 2026-11-14 the census bound neither this nor
   *STYLESHEET-BASE*, and 587 stylesheets booked `a file outside the
   corpus root' naming the engine's own directory (internal record of 2026-11-12 R5).")

(defparameter *output-dir*
  (merge-pathnames "rust-xml-vocabularies/docs/" (asdf:system-source-directory "cl-xml-vocabularies")))

(defparameter *per-stylesheet-seconds* 20
  "A stylesheet that takes longer than this to compile or print is
   booked :timeout rather than allowed to stall the census — unless
   +SLOW-STYLESHEETS+ names it with a limit of its own.")

(defparameter +slow-stylesheets+
  '(("misc/docbook/docbook-xsl-1.79.1/html/maketoc.xsl" 60)
    ("misc/docbook/docbook-xsl-1.79.1/xhtml/maketoc.xsl" 60)
    ("misc/docbook/docbook-xsl-1.79.1/xhtml-1_1/maketoc.xsl" 60))
  "(STYLESHEET SECONDS) for each stylesheet given a limit of its own, STYLESHEET
   its path below *SUITE-ROOT*; every other one has *PER-STYLESHEET-SECONDS*.
   THE DOCBOOK MAKETOC TRIO, 60 s (David's decision of 2026-11-09, internal record of 2026-11-14): each
   imports the whole DocBook XHTML or HTML module set, and compiling and
   printing it takes longer than 20 s even alone on a quiet host — internal record of 2026-11-13
   S3 measured all three TIMEOUT at 20 s, 152-153 doors in, on a quiet M5;
   b7c6d682's census booked them doors, internal record of 2026-11-12's one of them timeout,
   internal record of 2026-11-13's all three: booked by the luck of the run. At 60 s they are
   measured.")

(defun stylesheet-seconds (path)
  "The limit PATH is censused within: its +SLOW-STYLESHEETS+ row's, else
   *PER-STYLESHEET-SECONDS*."
  (or (second (assoc (enough-namestring path *suite-root*) +slow-stylesheets+
                     :test #'string=))
      *per-stylesheet-seconds*))

(defun suite-stylesheets ()
  (sort (directory (merge-pathnames "**/*.xsl" *suite-root*)) #'string< :key #'namestring))

(defun census-stylesheet (path)
  "(values STATUS DOORS DETAIL): STATUS one of :compiles (zero doors),
   :doors, :engine-refused, :printer-error, :timeout; DOORS the list of
   refusal names (with repeats); DETAIL a message for the two error
   statuses."
  (let ((doors '()))
    (handler-case
        (sb-ext:with-timeout (stylesheet-seconds path)
          (let ((compiled
                  (handler-case
                      (cl-xml-vocabularies/xslt::compile-stylesheet
                       (cl-xml-vocabularies/dom::parse-xml path)
                       ;; The directory as a PATHNAME, as the xslt30
                       ;; driver passes it: a "file://…" string merged
                       ;; into every xsl:include / xsl:import href as
                       ;; `file:/…', which TRUENAME cannot find, so each
                       ;; multi-module stylesheet read XTSE0165 here
                       ;; (found 2026-09-20).
                       :base-uri (make-pathname :defaults path :name nil :type nil))
                    (error (e)
                      (return-from census-stylesheet
                        (values :engine-refused nil (princ-to-string e)))))))
            (handler-bind ((cl-xml-vocabularies/rust-stylesheet:unsupported
                             (lambda (c)
                               (push (cl-xml-vocabularies/rust-stylesheet::unsupported-what c) doors)
                               (invoke-restart 'cl-xml-vocabularies/rust-stylesheet::placeholder))))
              (let ((cl-xml-vocabularies/rust-stylesheet::*out* (make-broadcast-stream))
                    (cl-xml-vocabularies/rust-stylesheet::*indent* 0)
                    (cl-xml-vocabularies/rust-stylesheet::*stylesheet-path* path)
                    ;; the printer's two specials, as its own doors bind
                    ;; them (COMPILE-STYLESHEET-RUST, the ratchet's
                    ;; RENDER-MODULE; internal record of 2026-11-14, decision of 2026-11-09)
                    (cl-xml-vocabularies/rust-stylesheet::*corpus-root* *corpus-root*)
                    (cl-xml-vocabularies/rust-stylesheet::*stylesheet-base*
                      (make-pathname :defaults path :name nil :type nil)))
                (cl-xml-vocabularies/rust-stylesheet::emit-lib compiled (pathname-name path))))
            (values (if doors :doors :compiles) (nreverse doors) nil)))
      (sb-ext:timeout () (values :timeout (nreverse doors) "timeout"))
      (error (e) (values :printer-error (nreverse doors)
                         (format nil "~a: ~a" (type-of e)
                                 (substitute #\Space #\Newline (princ-to-string e))))))))

(defun relative (path)
  (enough-namestring path *suite-root*))

(defun run (&key (limit nil) (verbose t))
  "The census. Writes door-census.md and door-census.tsv; returns the
   status tally as an alist."
  (let* ((files (let ((all (suite-stylesheets))) (if limit (subseq all 0 (min limit (length all))) all)))
         (tally (list (cons :compiles 0) (cons :doors 0) (cons :engine-refused 0)
                      (cons :printer-error 0) (cons :timeout 0)))
         (door-stylesheets (make-hash-table :test 'equal))   ; door -> count of stylesheets
         (door-mentions (make-hash-table :test 'equal))      ; door -> occurrences
         (printer-errors (make-hash-table :test 'equal))
         (rows '())
         (start (get-internal-real-time)))
    (ensure-directories-exist *output-dir*)
    (loop for path in files for i from 1
          do (multiple-value-bind (status doors detail) (census-stylesheet path)
               (incf (cdr (assoc status tally)))
               (dolist (d (remove-duplicates doors :test #'equal))
                 (incf (gethash d door-stylesheets 0)))
               (dolist (d doors) (incf (gethash d door-mentions 0)))
               (when (eq status :printer-error)
                 (incf (gethash (subseq detail 0 (min 160 (length detail))) printer-errors 0)))
               (push (list (relative path) status doors detail) rows)
               (when (and verbose (zerop (mod i 500)))
                 (format t "~&  ~d/~d … ~a~%" i (length files) tally) (finish-output))))
    (setf rows (nreverse rows))
    (let ((seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second))
          (histogram (sort (loop for d being the hash-keys of door-stylesheets using (hash-value n)
                                 collect (list d n (gethash d door-mentions 0)))
                           #'> :key #'second)))
      ;; The TSV: one row per stylesheet.
      (with-open-file (o (merge-pathnames "door-census.tsv" *output-dir*)
                         :direction :output :if-exists :supersede :external-format :utf-8)
        (format o "stylesheet~astatus~adoors~%" #\Tab #\Tab)
        (dolist (r rows)
          (destructuring-bind (name status doors detail) r
            (format o "~a~a~(~a~)~a~{~a~^ | ~}~@[ ~a~]~%" name #\Tab status #\Tab
                    (remove-duplicates doors :test #'equal)
                    (and (member status '(:engine-refused :printer-error)) detail
                         ;; one line per stylesheet: fold the message's newlines
                         (substitute #\Space #\Newline
                                     (subseq detail 0 (min 200 (length detail)))))))))
      ;; The markdown.
      (with-open-file (o (merge-pathnames "door-census.md" *output-dir*)
                         :direction :output :if-exists :supersede :external-format :utf-8)
        (format o "# Door census — the W3C XSLT 3.0 suite through the Rust printer~%~%")
        (format o "GENERATED by the parent's `tools/rust-stylesheet-census.lisp` (engine ~a); do not edit.~%~%"
                (swift-emit::engine-revision))
        (format o "Every `*.xsl` under `test/xslt30-test/tests` (~d files, ~,0f s) compiled by the engine and printed by ~
                   `tools/compile-stylesheet-rust.lisp` with its refusals caught and counted. A **door** is the printer's ~
                   own name for what it refused; a stylesheet with zero doors compiles to Rust today.~%~%"
                (length files) seconds)
        (format o "| status | stylesheets |~%|---|---:|~%")
        (dolist (cell tally) (format o "| ~(~a~) | ~d |~%" (car cell) (cdr cell)))
        (format o "~%## Doors by reach~%~%The stylesheets a door blocks (a stylesheet counts once per door), and its mentions.~%~%")
        (format o "| door | stylesheets | mentions |~%|---|---:|---:|~%")
        (dolist (h histogram) (format o "| ~a | ~d | ~d |~%" (first h) (second h) (third h)))
        (when (plusp (hash-table-count printer-errors))
          (format o "~%## Printer errors (bugs, not doors)~%~%| error | stylesheets |~%|---|---:|~%")
          (loop for e being the hash-keys of printer-errors using (hash-value n)
                do (format o "| `~a` | ~d |~%" (substitute #\' #\| e) n))))
      (when verbose
        (format t "~&rust-census: ~d stylesheets in ~,0f s — ~{~(~a~) ~d~^, ~}~%"
                (length files) seconds (loop for c in tally append (list (car c) (cdr c))))
        (format t "~&  top doors: ~{~a~^; ~}~%"
                (loop for h in (subseq histogram 0 (min 12 (length histogram)))
                      collect (format nil "~a ~d" (first h) (second h)))))
      tally)))

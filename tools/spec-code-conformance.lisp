;;;; tools/spec-code-conformance.lisp — the spec-code drift guard.
;;;;
;;;; THE GUARD. Three questions the engine could not previously answer
;;;; about its own error channel:
;;;;
;;;;   1. Is every W3C code we raise DECLARED in +spec-error-codes+?
;;;;      A code that appears only at a raise site cannot be emitted
;;;;      to another implementation, cannot be documented, and cannot
;;;;      be checked against the spec.
;;;;
;;;;   2. Does any raise site smuggle the code inside the MESSAGE
;;;;      instead of passing it as a value? `eval-error`'s docstring
;;;;      described an untyped-to-typed migration and noted that both
;;;;      shapes coexist "until that migration is complete". Nothing
;;;;      made it complete; five sites were still doing it. A code
;;;;      inside a format string is invisible to xsl:try/catch, which
;;;;      SELECTS on the code, and to the conformance drivers, which
;;;;      ASSERT on it.
;;;;
;;;;   3. Are there declared codes nothing raises? Reported, not
;;;;      failed — the manifest legitimately runs slightly ahead of
;;;;      the implementation. (Same posture as the fn-error manifest's
;;;;      liveness check, which DOES fail; that one guards a family
;;;;      small enough for dead variety to be a real signal.)
;;;;
;;;; Usage (cold image):
;;;;   sbcl --non-interactive --load ~/quicklisp/setup.lisp \
;;;;        --eval '(load "tools/spec-code-conformance.lisp")' \
;;;;        --eval '(cl-xml-vocabularies/spec-code-conformance:run)'

(unless (find-package "CL-XML-VOCABULARIES/EVAL")
  (asdf:load-system "cl-xml-vocabularies/impl"))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

;; CORPUS-CACHE:CORPUS-ROOT below must be readable: this file is LOADed,
;; not a component of a system that could declare the dependency.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-without-reload:load-without-reload "cl-xml-vocabularies/corpora"))

(defpackage #:cl-xml-vocabularies/spec-code-conformance
  (:nicknames #:spec-code-conformance)
  (:use #:cl)
  (:export #:run #:scan-sources))

(in-package #:cl-xml-vocabularies/spec-code-conformance)

(defun source-root ()
  (merge-pathnames "src/" (asdf:system-source-directory "cl-xml-vocabularies")))

(defun source-files ()
  "src/'s Lisp files but src/net/'s (internal record of 2026-12-17): the network stack raises no
   W3C error code — its four-letters-four-digits names are a cipher's
   (\"POLY1305\", q1.lisp, read here as a raise site) and its errors QUIC's,
   TLS's and HTTP's, which +spec-error-codes+ does not hold."
  (remove-if (lambda (path) (search "/src/net/" (namestring path)))
             (directory (merge-pathnames "**/*.lisp" (source-root)))))

(defun code-shaped-at-p (line i)
  "T when LINE has a W3C code (4 letters then 4 digits) at index I."
  (and (<= (+ i 8) (length line))
       (loop for k from 0 below 4
             always (upper-case-p (char line (+ i k))))
       (loop for k from 4 below 8
             always (digit-char-p (char line (+ i k))))
       ;; not part of a longer token
       (or (zerop i)
           (not (or (alphanumericp (char line (1- i)))
                    (char= #\- (char line (1- i))))))
       (or (= (+ i 8) (length line))
           (not (alphanumericp (char line (+ i 8)))))))

(defun strip-lisp-comment (line)
  "LINE with any trailing `;` comment removed, respecting strings.

   A code NAMED IN PROSE is not a raise site. This did not matter while
   no comment mentioned a code; src/xslt/validate.lisp documents which
   codes it does and does not yet check, and every one of those was
   being counted as raised — the guard reporting three undeclared codes
   that exist only in English."
  (let ((in-string nil))
    (loop for i from 0 below (length line)
          for ch = (char line i)
          do (cond ((and (char= ch #\") (or (zerop i) (char/= (char line (1- i)) #\\)))
                    (setf in-string (not in-string)))
                   ((and (char= ch #\;) (not in-string))
                    (return-from strip-lisp-comment (subseq line 0 i)))))
    line))

(defun codes-in-line (line)
  (let ((line (strip-lisp-comment line)))
    (loop for i from 0 below (length line)
          when (code-shaped-at-p line i)
            collect (subseq line i (+ i 8)))))

(defun embedded-code-site-p (line)
  "T when LINE contains `eval-error \"CODE...` — a code smuggled into
   the message instead of passed as a value."
  (let ((pos (search "eval-error \"" line)))
    (and pos (code-shaped-at-p line (+ pos (length "eval-error \""))))))

(defun scan-sources ()
  "Returns (values used-codes embedded-sites), where USED-CODES is an
   alist of code -> list of \"file:line\"."
  (let ((used (make-hash-table :test 'equal))
        (embedded nil)
        ;; DECLARATION FILES, not raise sites. spec-codes.lisp declares
        ;; the codes; spec-rules.lisp quotes normative sentences
        ;; VERBATIM, and F&O's own text carries bracketed codes
        ;; ("a dynamic error is raised [ err:FOCA0001 ]"). Scanned as
        ;; ordinary source, a faithful quote would register as a raise
        ;; site for a code the engine never raises — which is not
        ;; hypothetical: a single prose mention of FOCA0001 in an
        ;; eval.lisp docstring turned this suite RED on 2026-08-28
        ;; (99bf486), and the fix then was to stop naming the code.
        ;; A file whose job is to hold the spec's words cannot be asked
        ;; to avoid them.
        ;;
        ;; error-raise-sites-derived.lisp is that rule's limiting case.
        ;; It is GENERATED from the tracked RECs and names, by
        ;; construction, every error code the four `err:CODE` documents
        ;; define — 228 of them, in a table that says WHERE THE SPEC
        ;; raises each. Scanned as ordinary source it reads as src/
        ;; raising all of them: added 2026-08-30, it took this suite to
        ;; **0 pass / 129 fail** and spec-rule-conformance to 4 fail,
        ;; every failure naming a line of the new table. The gate caught
        ;; it on the first full run. Two suites reading one scanner is
        ;; why one entry here fixes both.
        (declaration-files
          (mapcar (lambda (n) (namestring (merge-pathnames n (source-root))))
                  '("eval/spec-codes.lisp" "eval/spec-rules.lisp"
                    "spec-cohesion/error-raise-sites-derived.lisp"))))
    (dolist (file (source-files))
      (let ((declaring (member (namestring file) declaration-files :test #'equal))
            (line-no 0))
        (with-open-file (in file :external-format :utf-8)
          (loop for line = (read-line in nil nil)
                while line
                do (incf line-no)
                   (unless declaring
                     (dolist (code (codes-in-line line))
                       (push (format nil "~a:~a"
                                     (enough-namestring file (source-root)) line-no)
                             (gethash code used)))
                     (when (embedded-code-site-p line)
                       (push (format nil "~a:~a  ~a"
                                     (enough-namestring file (source-root)) line-no
                                     (string-trim " " line))
                             embedded)))))))
    (values used embedded)))

(defun corpus-expected-codes ()
  "Every error code the W3C conformance suites ASSERT, read off disk.

   Derived, never maintained: the corpus already states which codes a
   conformant processor must produce, so a second list here could only
   drift from it. Returns NIL when the suites are not checked out,
   which makes this reporting-only — the gate must not depend on
   corpora that may be absent."
  (let ((codes (make-hash-table :test 'equal))
        (roots (remove-if-not #'probe-file
                              (list (corpus-cache:corpus-root :xslt30-test "tests/")
                                    (corpus-cache:corpus-root :qt3tests)))))
    (dolist (root roots)
      (dolist (file (directory (merge-pathnames "**/*.xml" root)))
        (handler-case
            (with-open-file (in file :external-format :utf-8)
              (loop for line = (read-line in nil) while line
                    do (let ((start 0))
                         (loop for hit = (search "code=\"" line :start2 start)
                               while hit
                               do (let* ((from (+ hit 6))
                                         (to (position #\" line :start from)))
                                    (when (and to (<= 8 (- to from) 8))
                                      (setf (gethash (subseq line from to) codes) t))
                                    (setf start (or to (length line))))))))
          (error () nil))))
    (loop for code being the hash-keys of codes
          when (and (= 8 (length code))
                    (every #'upper-case-p (subseq code 0 4))
                    (every #'digit-char-p (subseq code 4)))
            collect code)))

(defun run (&key (verbose t))
  "Returns (values pass-count fail-count)."
  (multiple-value-bind (used embedded) (scan-sources)
    (let* ((declared (mapcar #'first
                             (symbol-value
                              (find-symbol "+SPEC-ERROR-CODES+" "CL-XML-VOCABULARIES/EVAL"))))
           (undeclared nil)
           (unused nil)
           (fails 0))
      (maphash (lambda (code sites)
                 (unless (member code declared :test #'string=)
                   (push (cons code sites) undeclared)))
               used)
      (dolist (code declared)
        (unless (gethash code used)
          (push code unused)))

      ;; 1. undeclared codes — a hard failure
      (when undeclared
        (incf fails (length undeclared))
        (when verbose
          (format t "~&  FAIL: ~D code~:P raised but not declared in +spec-error-codes+:~%"
                  (length undeclared))
          (dolist (entry (sort undeclared #'string< :key #'car))
            (format t "~&    ~a  (~{~a~^, ~})~%"
                    (car entry) (subseq (cdr entry) 0 (min 3 (length (cdr entry))))))))

      ;; 2. codes smuggled into message strings — a hard failure
      (when embedded
        (incf fails (length embedded))
        (when verbose
          (format t "~&  FAIL: ~D raise site~:P put the code in the MESSAGE, not the code slot:~%"
                  (length embedded))
          (dolist (site (sort (copy-list embedded) #'string<))
            (format t "~&    ~a~%" site))))

      ;; 3. declared-but-unraised — advisory only
      (when (and verbose unused)
        (format t "~&  note: ~D declared code~:P not raised anywhere in src/ ~
                     (manifest ahead of implementation, not an error)~%"
                (length unused)))

      ;; 4. The surface this guard CANNOT see.
      ;;
      ;; Everything above compares the manifest against src/ — two
      ;; things we wrote. It therefore reports health over whatever we
      ;; happened to declare, and says nothing about the codes the SPEC
      ;; has that we never wrote down. On 2026-08-13 that read "55 of
      ;; 64 raised", sounding close to complete, while the XSLT30TS
      ;; `error` set expected 77 distinct XTSE codes against the two in
      ;; the manifest. A guard measuring itself is the same shape as
      ;; the stale comments this project keeps finding load-bearing.
      ;;
      ;; So: derive the expected surface from the CORPUS rather than
      ;; maintaining a second list. Advisory — the engine is allowed to
      ;; be incomplete, it is not allowed for the incompleteness to be
      ;; invisible.
      (when verbose
        (let ((expected (corpus-expected-codes)))
          (when expected
            (let* ((missing (sort (remove-if (lambda (c)
                                               (or (member c declared :test #'string=)
                                                   (gethash c used)))
                                             expected)
                                  #'string<))
                   (by-family (make-hash-table :test 'equal)))
              (dolist (code missing)
                (incf (gethash (subseq code 0 (min 4 (length code))) by-family 0)))
              (format t "~&  SPEC SURFACE: the conformance corpus expects ~D distinct code~:P; ~
                           ~D are neither declared nor raised~%"
                      (length expected) (length missing))
              (let (rows)
                (maphash (lambda (k v) (push (cons v k) rows)) by-family)
                (dolist (row (sort rows #'> :key #'car))
                  (format t "~&      ~4D  ~a~%" (car row) (cdr row))))))))

      (when verbose
        (format t "~&  ~D code~:P declared, ~D raised, ~D undeclared, ~D embedded~%"
                (length declared) (hash-table-count used)
                (length undeclared) (length embedded)))

      (values (if (zerop fails) 1 0) fails))))

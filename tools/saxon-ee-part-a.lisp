;;;; saxon-ee-part-a.lisp — Part A of docs/saxon-ee-capture-list.md:
;;;; batch-capture Saxon-EE's answers over whole XSLT30TS sets, one
;;;; answer file per test-case, ZERO judgment during capture.
;;;;
;;;; Runs the CASE'S OWN FILES through the real Saxon-EE CLI — the
;;;; engine is not involved; the xslt30 driver is reused only for its
;;;; catalog/set/environment PARSING (feedback_graph_tools_over_grep:
;;;; the corpus reader already exists, do not re-derive it).
;;;;
;;;; Conventions, from the capture list:
;;;;  - `-val:lax` iff the case (or its set) declares the
;;;;    schema_aware feature; NIL otherwise — the transform-file
;;;;    docstring's measured rationale (validation-2001).
;;;;  - A bannerless run is recorded STATUS: unlicensed and counted a
;;;;    run failure, never an answer.
;;;;  - A case this CLI wrapper cannot express is recorded STATUS:
;;;;    skip with the reason — no silent caps. Measured before
;;;;    writing this: the six target sets carry NO initial-mode, NO
;;;;    initial-function, NO <package>; params appear 11 times (8
;;;;    static) and are passed as `?name=<select>` (XPath form).

(defpackage #:saxon-ee-part-a
  (:use #:cl)
  (:export #:capture-set #:capture-all #:*answers-dir* #:+target-sets+))

(in-package #:saxon-ee-part-a)

(defparameter +target-sets+
  '("as" "match" "id" "validation" "import-schema" "castable")
  "A1 (as) + A2 (match) + A3 (id) + A4 (validation, import-schema)
   + A5 (castable) — full sets, a superset of the capture list's
   named-case rows.")

(defparameter *answers-dir*
  (asdf:system-relative-pathname :cl-xml-vocabularies "docs/saxon-ee-answers/part-a/"))

(defun %t (name &rest args)
  (apply (or (find-symbol (string-upcase name) "CL-XML-VOCABULARIES/TEST")
             (error "saxon-ee-part-a: driver function ~a not found — ~
                     load cl-xml-vocabularies/test first" name))
         args))

(defun %attr (elem name) (%t "attr" elem name))
(defun %children (elem name) (%t "find-children" elem name))
(defun %child (elem name) (%t "find-first-child" elem name))

(defun %schema-aware-p (elem)
  "Does ELEM (test-set root or test-case) declare the schema_aware
   feature under a <dependencies>?"
  ;; The catalog spells it <feature value="schema_aware"/> — value=,
  ;; not name= (measured on the as set: name= appears zero times).
  (some (lambda (deps)
          (some (lambda (f) (equal (or (%attr f "value") (%attr f "name"))
                                   "schema_aware"))
                (%children deps "feature")))
        (%children elem "dependencies")))

(defun %env-of (ts-root tc)
  "The <environment> element governing TC: inline, or the set-level
   one its ref names. NIL when neither."
  (let* ((inline (%child tc "environment"))
         (ref (and inline (%attr inline "ref"))))
    (if ref (%t "find-env-by-name" ts-root ref) inline)))

(defun %principal-source (env)
  "The role=\".\" source of ENV as (:file NAME) or (:content STRING),
   or NIL. INLINE sources exist — import-schema-e01's is
   <content><![CDATA[<doc/>]]></content> with no file=, and reading
   only file= silently downgraded 178 cases to \"no source\" (bare
   -it), which Saxon answered with a uniform XTDE0040 — the
   uniform-answer-is-harness tell, caught on the first audit."
  (when env
    (some (lambda (s)
            (when (equal (%attr s "role") ".")
              (let ((file (%attr s "file"))
                    (content (%child s "content")))
                (cond (file (list :file file))
                      (content
                       (list :content
                             (funcall (find-symbol "STRING-VALUE" "CL-XML-VOCABULARIES/DOM")
                                      content)))))))
          (%children env "source"))))

(defun %env-schemas (env)
  "file= of every <schema role=\"stylesheet-import\"> in ENV — the
   schemas a namespace-only xsl:import-schema resolves against,
   passed to Saxon as -xsd."
  (when env
    (loop for sc in (%children env "schema")
          when (and (equal (%attr sc "role") "stylesheet-import")
                    (%attr sc "file"))
            collect (%attr sc "file"))))

(defun %stylesheet-file (ts-root tc)
  (let* ((test (%child tc "test"))
         (own (and test (let ((e (%child test "stylesheet")))
                          (and e (%attr e "file")))))
         (env (and (not own) (%env-of ts-root tc)))
         (env-ss (and env (let ((e (%child env "stylesheet")))
                            (and e (%attr e "file"))))))
    (or own env-ss)))

(defun %params (tc)
  "((\"?name\" . select) …) — the ?name= CLI form passes the value as
   an XPath expression, which is what the catalog's select= holds."
  (let ((test (%child tc "test")))
    (when test
      (loop for p in (%children test "param")
            for name = (%attr p "name")
            for select = (%attr p "select")
            when (and name select)
              collect (cons (format nil "?~a" name) select)))))

(defun %redact-checkout (text)
  "TEXT with every occurrence of this checkout's directory replaced by
   `<checkout>'. Saxon's -t trace names each schema and source it loads by
   its absolute file: URI, so an answer captured here carried the
   capturing machine's home directory into a tracked file (100 files,
   475 lines until 2026-10-22, when they were rewritten the same way).
   The answers are judged by their result, never by those trace lines."
  (if (null text)
      text
      (let* ((root (string-right-trim
                    "/" (uiop:native-namestring
                         (asdf:system-source-directory :cl-xml-vocabularies))))
             (n (length root)))
        (with-output-to-string (out)
          (loop with start = 0
                for hit = (search root text :start2 start)
                do (write-string text out :start start :end (or hit (length text)))
                   (if hit
                       (progn (write-string "<checkout>" out)
                              (setf start (+ hit n)))
                       (loop-finish)))))))

(defun %record (set-name case-name banner status content &key stylesheet source validation)
  (let ((dir (merge-pathnames (format nil "~a/" set-name) *answers-dir*)))
    (ensure-directories-exist dir)
    (with-open-file (s (merge-pathnames (format nil "~a.answer.txt" case-name) dir)
                       :direction :output :if-exists :supersede)
      (format s "CASE: ~a/~a~%STYLESHEET: ~a~%SOURCE: ~a~%VALIDATION: ~a~%BANNER: ~a~%STATUS: ~a~%--- 8< ---~%~a~%"
              set-name case-name (or stylesheet "-") (or source "-")
              (or validation "-")
              (or banner "NONE — UNLICENSED RUN, NOT AN ANSWER")
              status (%redact-checkout (or content ""))))))

(defun capture-set (set-name &key resume)
  "Capture every test-case of SET-NAME. Returns
   (values OK ERROR SKIP UNLICENSED). RESUME skips cases whose answer
   file already exists — idempotent continuation after an interrupted
   batch (existing files count toward nothing in the return values)."
  (let* ((entry (or (assoc set-name (%t "parse-catalog") :test #'equal)
                    (error "no test-set ~s in the catalog" set-name)))
         (ts-path (cdr entry))
         (ts-dir (make-pathname :defaults ts-path :name nil :type nil))
         ;; parse-xml-file returns the DOCUMENT; the driver's own set
         ;; runner unwraps to the root element before find-children.
         ;; (nav: is a PLN of the driver's package, not of this one —
         ;; resolve the symbol from its home, per CLAUDE.md's naming
         ;; rules.)
         (ts-root (funcall (find-symbol "DOCUMENT-ELEMENT" "CL-XML-VOCABULARIES/DOM")
                           (%t "parse-xml-file" ts-path)))
         (set-sa (%schema-aware-p ts-root))
         (ok 0) (err 0) (skip 0) (unlic 0))
    (dolist (tc (%children ts-root "test-case")
                (values ok err skip unlic))
      (unless (and resume
                   (probe-file (merge-pathnames
                                (format nil "~a/~a.answer.txt" set-name (%attr tc "name"))
                                *answers-dir*)))
       (let* ((name (%attr tc "name"))
             (ss-file (%stylesheet-file ts-root tc))
             (test (%child tc "test"))
             (env (%env-of ts-root tc))
             (src (%principal-source env))
             ;; No declared entry point and no source = the XSLT 3.0
             ;; default initial template (bare -it; see transform-file).
             (it (or (and test (let ((e (%child test "initial-template")))
                                 (and e (%attr e "name"))))
                     (and (null src) t)))
             (sa (or set-sa (%schema-aware-p tc)))
             (validation (and sa "lax")))
        (cond
          ((null ss-file)
           (%record set-name name "-" "skip" "no <stylesheet file=> reachable from test or environment")
           (incf skip))
          (t
           (flet ((invoke (source-path src-label)
                    (multiple-value-bind (result diagnostic banner)
                        (saxon-ee-oracle:transform-file
                         (merge-pathnames ss-file ts-dir)
                         source-path
                         :initial-template it
                         :validation validation
                         :xsd (mapcar (lambda (f) (merge-pathnames f ts-dir))
                                      (%env-schemas env))
                         :params (%params tc))
                      (cond ((null banner)
                             (%record set-name name nil "unlicensed" diagnostic
                                      :stylesheet ss-file :source src-label :validation validation)
                             (incf unlic))
                            (result
                             (%record set-name name banner "ok" result
                                      :stylesheet ss-file :source src-label :validation validation)
                             (incf ok))
                            (t
                             (%record set-name name banner "error" diagnostic
                                      :stylesheet ss-file :source src-label :validation validation)
                             (incf err))))))
             (ecase (first (or src '(nil)))
               ((nil) (invoke nil nil))
               (:file (invoke (merge-pathnames (second src) ts-dir) (second src)))
               (:content
                ;; Inline source: materialize beside nothing the case
                ;; can reference relatively — inline content has no
                ;; base to lose.
                (uiop:with-temporary-file (:pathname tmp :type "xml")
                  (with-open-file (s tmp :direction :output :if-exists :supersede)
                    (write-string (second src) s))
                  (invoke tmp "(inline content)"))))))))))))

(defun capture-all (&key (sets +target-sets+))
  "Refuses on a dead oracle (a message, not 822 unlicensed files)."
  (unless (saxon-ee-oracle:ee-available-p)
    (error "saxon-ee-part-a: oracle unavailable (~a) — not running."
           (saxon-ee-oracle:ee-unavailable-reason)))
  (let ((summary '()))
    (dolist (s sets (nreverse summary))
      (multiple-value-bind (ok err skip unlic) (capture-set s)
        (push (list s :ok ok :error err :skip skip :unlicensed unlic)
              summary)))))

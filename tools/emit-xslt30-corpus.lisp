;;;; emit-xslt30-corpus.lisp — the W3C XSLT 3.0 suite as a Swift corpus.
;;;;
;;;; The hand-written corpus (tools/emit-xslt-cases.lisp) found four
;;;; defects in 53 cases, which is a good return and is not evidence
;;;; of conformance. This points the same instrument at the real
;;;; suite: 234 test-sets, 15,813 cases, already on disk.
;;;;
;;;; WHAT IS EXPORTED, AND WHAT IS NOT. Not the suite's assertions.
;;;; The W3C cases assert things like assert-xml / assert-string-value
;;;; against expected values, and interpreting those is a second
;;;; harness — one this repo already has, in CL, and one Swift would
;;;; then have to agree with about assertion semantics rather than
;;;; about XSLT.
;;;;
;;;; So the suite supplies the INPUTS and the CL engine supplies the
;;;; EXPECTED: stylesheet + source -> whatever CL produced. That keeps
;;;; the comparison about the transform, which is the thing being
;;;; ported. A case where the two engines agree but both differ from
;;;; the W3C expectation is invisible here — and it is visible in the
;;;; CL gate, which does read the assertions. The two harnesses answer
;;;; different questions and neither substitutes for the other.
;;;;
;;;; DEDUPLICATION IS STRUCTURAL, NOT AN OPTIMISATION. A test-set
;;;; routinely shares one stylesheet across hundreds of cases —
;;;; regex-syntax is 990 cases over a single `re.xsl`. Emitting the
;;;; text per case would multiply the file by two orders of magnitude
;;;; and say something false about the corpus: those cases differ in
;;;; their PARAMETERS, not their stylesheet.
;;;;
;;;; CASES THAT ERROR IN CL ARE STILL EXPORTED, with the error text.
;;;; Many of them SHOULD error — the suite is full of cases asserting
;;;; a specific error code. Dropping them would quietly select for the
;;;; happy path, which is the harness failure mode this project has
;;;; now met four times.

(defpackage #:xslt30-corpus-emit
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom))
  (:export #:emit))

(in-package #:xslt30-corpus-emit)

(defun driver (name)
  "A symbol from the XSLT30 driver, which owns catalog parsing.

   Looked up rather than imported because this tool is loaded after
   the driver into whatever package the caller has; and reusing the
   driver at all is the point — a second catalog reader would be a
   second thing to keep correct.

   Tree-walking below goes through NAV (CL-XML-VOCABULARIES/DOM)
   instead, not through this lookup — NAV's generics dispatch by
   BACKEND, so they work whichever document representation
   PARSE-XML-FILE hands back. This tool used to call CXML-STP:
   directly, which was correct only while PARSE-FILE-WITH-BASE-URI
   returned STP documents; once that moved to the scaffold parser
   (d8ef3b3, 2026-08-18) every walk here failed with #'CXML-STP::
   %CHILDREN having no method for a SLICE-NODE. See
   narrative/emit-xslt30-corpus-off-stp-2026-08.md."
  (or (find-symbol (string-upcase name) :cl-xml-vocabularies/test)
      (error "XSLT30 driver symbol ~a not found — load test/xslt30-driver.lisp"
             name)))

;;; ===================================================================
;;; JSON
;;; ===================================================================

(defun json-escape (s)
  (with-output-to-string (out)
    (loop for ch across s
          do (case ch
               (#\" (write-string "\\\"" out))
               (#\\ (write-string "\\\\" out))
               (#\Newline (write-string "\\n" out))
               (#\Return (write-string "\\r" out))
               (#\Tab (write-string "\\t" out))
               (t (if (< (char-code ch) 32)
                      (format out "\\u~4,'0x" (char-code ch))
                      (write-char ch out)))))))

(defun json-string (s) (format nil "\"~a\"" (json-escape (princ-to-string s))))

;;; ===================================================================
;;; Reading files as text
;;; ===================================================================

(defvar *text-encodings* nil
  "NIL, or an EQUAL table: the namestring of each file FILE-TEXT read ->
   the external format it was decoded in. Bound by EMIT; written into the
   export as \"encodings\", so the other side can encode a text back to
   the file's own octets.")

(defvar *encoding-refusals* nil
  "Namestrings of the files FILE-TEXT could not read as text in their own
   encoding during this emit — reported, and written into the export as
   \"encodingRefusals\", rather than exported with `?' in them.")

(defun file-octets (path)
  "The bytes of the file PATH, as written."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (subseq octets 0 (read-sequence octets in)))))

(defun file-encoding (octets)
  "The external format OCTETS, an XML entity as written, are in — decided
   by the ENGINE's reader (DOM::%DOCUMENT-ENCODING: the XML declaration,
   a byte-order mark, XML 1.0 Appendix F's autodetection), so the export
   reads a file as the gate does and there is no second encoding sniffer
   to drift from the first. :LATIN-1, :UTF-16LE or :UTF-16BE, else :UTF-8
   — which US-ASCII is a subset of, and which an encoding the engine does
   not support (:UNCHECKED) is tried as, FILE-TEXT refusing it when it is
   not."
  (let ((encoding (cl-xml-vocabularies/dom::%document-encoding octets)))
    (if (member encoding '(:latin-1 :utf-16le :utf-16be)) encoding :utf-8)))

(defun file-text (path)
  "PATH as a string, or NIL when it cannot be read as text — decoded in
   the encoding the file itself declares (FILE-ENCODING), recorded in
   *TEXT-ENCODINGS*, and kept only when encoding the text back gives the
   file's octets exactly.

   Until 2026-10-23 every file was read as UTF-8 with `?' for what did not
   decode, so the 27 ISO-8859-1 files in the suite and its one UTF-16 file
   reached the export with each non-ASCII character a `?' — unicode001.xml
   arrived as `<de ?ss=\"??\">' (the Swift port's swift-l8 / swift-l10). A
   file that does not decode in its own encoding is now NIL and named in
   *ENCODING-REFUSALS*: a `?' in place of a character is a different input,
   not the suite's. A file that cannot be opened (the suite names several
   on purpose) is NIL and nothing more."
  (let ((octets (ignore-errors (file-octets path))))
    (when octets
      (let* ((encoding (file-encoding octets))
             (text (ignore-errors (sb-ext:octets-to-string octets :external-format encoding))))
        (cond ((and text
                    (equalp (sb-ext:string-to-octets text :external-format encoding) octets))
               (when *text-encodings*
                 (setf (gethash (namestring path) *text-encodings*) encoding))
               text)
              (t (pushnew (namestring path) *encoding-refusals* :test #'string=)
                 nil))))))

;;; ===================================================================
;;; The export
;;; ===================================================================

(defstruct corpus
  (stylesheets (make-hash-table :test 'equal))
  (sources (make-hash-table :test 'equal))
  ;; stylesheet-key → alist of (href-as-written . module-text), the
  ;; TRANSITIVE closure of xsl:include/xsl:import from that
  ;; stylesheet. Keyed by href because that is what a resolver is
  ;; handed; within one stylesheet's closure the hrefs are unique in
  ;; practice (a collision would mean one href naming two files at
  ;; different depths — none in the suite).
  (modules (make-hash-table :test 'equal))
  (cases nil)
  (skipped 0)
  (errored 0))

(defun intern-text (table key text)
  "Record TEXT under KEY, returning KEY. Text already present is not
   re-read; a set's shared stylesheet is stored once."
  (unless (gethash key table)
    (setf (gethash key table) text))
  key)

(defun export-test-case (corpus ts-root tc ts-dir set-name)
  "Add one test-case to CORPUS, or count it as skipped."
  (let* ((name (funcall (driver "ATTR") tc "name"))
         (test (funcall (driver "FIND-FIRST-CHILD") tc "test"))
         (env-ref (let ((env (funcall (driver "FIND-FIRST-CHILD") tc "environment")))
                    (and env (funcall (driver "ATTR") env "ref")))))
    (unless test
      (incf (corpus-skipped corpus)) (return-from export-test-case))
    ;; Dependencies the CL engine does not meet are not this corpus's
    ;; business: a case CL cannot run has no measured answer to compare
    ;; against, so exporting it would ask Swift to match a blank.
    (multiple-value-bind (ok) (funcall (driver "TEST-DEPENDENCIES-OK-P") tc)
      (unless ok (incf (corpus-skipped corpus)) (return-from export-test-case)))
    ;; The catalogue's principal module by the DRIVER's rule,
    ;; CASE-PRINCIPAL-STYLESHEET (afl-fa FA2, 2026-10-17): this tool chose
    ;; for itself until then, without the embedded-module rule, and so ran
    ;; embedded-stylesheet-005 … -015 against their role="secondary"
    ;; stylesheet. An embedded module's key is its document's path and
    ;; `#ID', so it never shares a key with that document as a whole.
    (multiple-value-bind (stylesheet-file embedded-id)
        (funcall (driver "CASE-PRINCIPAL-STYLESHEET") ts-root tc ts-dir test env-ref)
      (unless stylesheet-file
        (incf (corpus-skipped corpus)) (return-from export-test-case))
      (let* ((stylesheet-path (merge-pathnames stylesheet-file ts-dir))
             (stylesheet-key (if embedded-id
                                 (format nil "~a#~a" (namestring stylesheet-path) embedded-id)
                                 (namestring stylesheet-path)))
             (stylesheet-text (or (gethash stylesheet-key (corpus-stylesheets corpus))
                                  (file-text stylesheet-path))))
        (unless stylesheet-text
          (incf (corpus-skipped corpus)) (return-from export-test-case))
        (intern-text (corpus-stylesheets corpus) stylesheet-key stylesheet-text)

        ;; The source document, which may be a file or inline content,
        ;; and may be absent — in which case the suite's convention is
        ;; that the stylesheet is its own source.
        (multiple-value-bind (source-key source-text)
            (resolve-source ts-root tc env-ref ts-dir)
          (when source-key
            (intern-text (corpus-sources corpus) source-key source-text))

          (collect-modules corpus stylesheet-key stylesheet-path)

          (multiple-value-bind (output error)
              ;; the driver compiles the element with this id, not the
              ;; document (its STYLESHEET-ROOT)
              (progv (list (driver "*EMBEDDED-STYLESHEET-ID*")) (list embedded-id)
                (run-case stylesheet-path ts-root tc env-ref ts-dir test))
            (when error (incf (corpus-errored corpus)))
            (push (list :name name :set set-name
                        :stylesheet stylesheet-key :source source-key
                        :embedded-id embedded-id
                        :params (case-parameter-specs test)
                        ;; The catalog's entry point, as the driver passes
                        ;; it to TRANSFORM: the other side must invoke the
                        ;; case the same way for the comparison to mean
                        ;; anything.
                        :initial-template
                        (let ((it (funcall (driver "FIND-FIRST-CHILD") test "initial-template")))
                          (and it (funcall (driver "ATTR") it "name")))
                        :initial-mode
                        (let ((im (funcall (driver "FIND-FIRST-CHILD") test "initial-mode")))
                          (and im (funcall (driver "ATTR") im "name")))
                        :initial-function (case-initial-function test)
                        :output output :error error)
                  (corpus-cases corpus))))))))

(defun case-parameter-specs (test)
  "The catalog's <param> declarations as (NAME SELECT STATIC-P)
   triples — the SELECT EXPRESSION, not a value: the harness on the
   other side evaluates it with its own engine, so sequences and
   types survive the wire. The 2026-08-06 driver-gap note on
   TEST-CASE-PARAMETERS tells this exact story for the CL side; this
   is the same fix for the export."
  (loop for p in (funcall (driver "FIND-CHILDREN") test "param")
        for name = (funcall (driver "ATTR") p "name")
        for select = (funcall (driver "ATTR") p "select")
        when (and name select)
          collect (list name select
                        (and (member (funcall (driver "ATTR") p "static")
                                     '("yes" "true" "1") :test #'equal)
                             t))))

(defun case-initial-function (test)
  "The catalog's <initial-function> as (EXPANDED-NAME SELECTS), or NIL:
   the name as `Q{uri}local' by the DRIVER's EXPAND-CATALOG-QNAME (the
   catalog's own prefixes, not the stylesheet's), and each <param>'s
   select expression in order — the arguments, positional, as
   XSLT30-CASE-TRANSFORM evaluates and passes them.

   XSLT 3.0 §2.3.5 Function Call Invocation: `A stylesheet may be
   evaluated by calling a named stylesheet function, referred to as the
   initial function', with `A list of values to act as parameters to the
   initial function'. Until 2026-10-23 the export
   did not carry it (swift-l8 N5): CL ran these cases by calling the
   function, the other side by the default entry point, and the survey
   compared two different invocations — or none, for the ones expecting
   XTDE0041."
  (let ((it (funcall (driver "FIND-FIRST-CHILD") test "initial-function")))
    (when it
      (list (funcall (driver "EXPAND-CATALOG-QNAME") (funcall (driver "ATTR") it "name") it)
            (loop for p in (funcall (driver "FIND-CHILDREN") it "param")
                  for select = (funcall (driver "ATTR") p "select")
                  when select collect select)))))

(defun collect-modules (corpus stylesheet-key stylesheet-path)
  "Record the transitive xsl:include/xsl:import closure of the
   stylesheet under STYLESHEET-KEY, keyed by href as written. The
   65+34 'needs a module resolver' refusals exist because the corpus
   carried none of these files."
  (unless (nth-value 1 (gethash stylesheet-key (corpus-modules corpus)))
    (let ((closure '()))
      (labels ((collapse (base href)
                 ;; The SAME lexical segment-collapse the Swift
                 ;; compiler performs (resolveModuleHref) — the two
                 ;; sides must compute identical keys, and import-1501
                 ;; ("Filename deliberately repeated!") is the case
                 ;; that catches any drift: ../main_import.xsl at two
                 ;; depths must name two entries.
                 (let ((segments (nreverse
                                  (cdr (nreverse
                                        (split-slash base))))))
                   (dolist (part (split-slash href))
                     (cond ((equal part ".") nil)
                           ((equal part "..") (setf segments
                                                    (butlast segments)))
                           (t (setf segments
                                    (append segments (list part))))))
                   (format nil "/~{~a~^/~}" segments)))
               (scan (module-key)
                 (unless (assoc module-key closure :test #'equal)
                   (handler-case
                       (let* ((path (pathname module-key))
                              (text (file-text path))
                              (doc (and text
                                        (funcall (driver "PARSE-XML-FILE")
                                                 path)))
                              (root (and doc (nav:document-element doc))))
                         (when text
                           (push (cons module-key text) closure)
                           (when root
                             (dolist (n (nav:axis-descendant root))
                               (when (and (eq :element (nav:node-type n))
                                          (equal (nav:namespace-uri n)
                                                 "http://www.w3.org/1999/XSL/Transform")
                                          (member (nav:local-name n)
                                                  '("include" "import")
                                                  :test #'equal))
                                 (let ((href (funcall (driver "ATTRIBUTE-VALUE")
                                                       n "href")))
                                   (when href
                                     (scan (collapse module-key
                                                     href)))))))))
                     (error () nil)))))
        ;; Seed from the ROOT stylesheet's own hrefs (the root's text
        ;; is in the stylesheets table, not the module table).
        (handler-case
            (let* ((doc (funcall (driver "PARSE-XML-FILE") stylesheet-path))
                   (root (nav:document-element doc)))
              (dolist (n (nav:axis-descendant root))
                (when (and (eq :element (nav:node-type n))
                           (equal (nav:namespace-uri n)
                                  "http://www.w3.org/1999/XSL/Transform")
                           (member (nav:local-name n)
                                   '("include" "import") :test #'equal))
                  (let ((href (funcall (driver "ATTRIBUTE-VALUE") n "href")))
                    (when href
                      (scan (collapse stylesheet-key href)))))))
          (error () nil)))
      (setf (gethash stylesheet-key (corpus-modules corpus))
            (nreverse closure)))))

(defun split-slash (path)
  (loop for start = 0 then (1+ slash)
        for slash = (position #\/ path :start start)
        for part = (subseq path start slash)
        unless (zerop (length part)) collect part
        while slash))

(defun resolve-source (ts-root tc env-ref ts-dir)
  "(values KEY TEXT) for the case's source document, or NIL."
  (let ((env-elem (or (and env-ref (funcall (driver "FIND-ENV-BY-NAME") ts-root env-ref))
                      (funcall (driver "FIND-FIRST-CHILD") tc "environment"))))
    (when env-elem
      (let ((source (funcall (driver "FIND-FIRST-CHILD") env-elem "source")))
        (when source
          (let ((content (funcall (driver "FIND-FIRST-CHILD") source "content"))
                (file (funcall (driver "ATTR") source "file")))
            (cond
              (content
               ;; Inline content is keyed by the environment it came
               ;; from: it has no path, but it is still shared by every
               ;; case referring to that environment.
               (let ((text (nav:string-value content)))
                 (values (format nil "inline:~a:~a" (namestring ts-dir)
                                 (or env-ref "anonymous"))
                         text)))
              (file
               (let* ((path (merge-pathnames file ts-dir))
                      (text (file-text path)))
                 (when text (values (namestring path) text)))))))))))

(defun run-case (stylesheet-path ts-root tc env-ref ts-dir test)
  "Transform, returning (values SERIALIZED-OUTPUT ERROR-STRING).

   The invocation is the DRIVER'S, XSLT30-CASE-TRANSFORM, the same
   function the gate runs, so the export's expected column is what the
   gate sees. Until 2026-09-12 this was a copy that passed no initial
   template, mode or function and used the stylesheet as the source
   when the catalog gave none. For every <initial-template> case (nearly
   all the streaming sets, which is where xsl:source-document lives) the
   'expected' output was the built-in templates copying the stylesheet's
   own text. The Swift survey agreed with that, which proved nothing.

   Until 2026-10-23 the RAW result of a case (XSLT 3.0 §2.3.5's initial
   function; any <output tree=\"no\">) went to SERIALIZE-FOR-ASSERT as a
   list of items, and the export's `expected' for 19 of the 35
   initial-function cases and current-output-uri-006 was this harness's
   own `no applicable method for SERIALIZE-NATIVELY', not CL's answer.

   Timed out at 60 seconds, the driver's own limit: a handful of suite
   cases are deliberate runaways, and an export that hangs on one
   produces nothing at all. Messages go to a sink, as in the driver, so
   14,000 cases do not interleave their xsl:message output."
  (handler-case
      (sb-ext:with-timeout 60
        (let ((cl-xml-vocabularies/xslt:*xsl-message-sink*
                (make-array 0 :adjustable t :fill-pointer t)))
          (multiple-value-bind (result compiled secondary raw-result)
              (funcall (driver "XSLT30-CASE-TRANSFORM")
                       ts-root tc ts-dir test env-ref stylesheet-path)
            (declare (ignore secondary))
            ;; A RAW result (an initial function's, or <output tree='no'>)
            ;; comes back as items — RAW-RESULT (one item, or a list), else
            ;; RESULT as a list. The driver's %RAW-RESULT-VIEW builds the
            ;; tree of those items the gate's tree assertions read
            ;; (EMIT-RESULT-SEQUENCE), and that is what is serialized.
            (let ((items (cond (raw-result (if (listp raw-result) raw-result (list raw-result)))
                               ((listp result) result))))
              (values (funcall (driver "SERIALIZE-FOR-ASSERT")
                               (if (or raw-result (listp result))
                                   (funcall (driver "%RAW-RESULT-VIEW") items nil)
                                   result)
                               compiled)
                      nil)))))
    (error (c) (values nil (princ-to-string c)))
    ;; Not an ERROR, so the clause above does not see it. One control-
    ;; stack exhaustion (si-attribute-021, 2026-09-12) ended a full
    ;; export at set 177 of 234 and wrote nothing. The driver records it
    ;; as a failure, and so does this.
    (storage-condition (c) (values nil (format nil "storage-condition: ~a" (type-of c))))
    (sb-ext:timeout () (values nil "TIMEOUT"))))

(defun emit (&key path sets (max-cases-per-set 30) (verbose t))
  "Export the suite as a Swift-readable corpus.

   MAX-CASES-PER-SET bounds the export. It is a REAL LIMIT and is
   recorded in the output: `regex-syntax` alone is 990 cases, and a
   corpus that silently kept 30 of them while reporting a pass rate
   would be describing a sample as a suite.

   A FULL emit (no SETS) refuses below 24 GB of dynamic space, the
   heap tools/xslt30-survey.sh runs at and for the same reason (the
   streaming sets materialise whole sources). Measured 2026-09-12: at
   3 GB it exhausted the heap at set 133 of 234 (unicode-90) after six
   minutes and wrote nothing; at 24 GB it completed in 378 s. Run it as
     CL_SOURCE_REGISTRY=\"$(pwd -P)//:\" sbcl --dynamic-space-size 24576 ..."
  (when (and (null sets)
             (< (sb-ext:dynamic-space-size) (* 24576 1024 1024)))
    (error "A full emit needs --dynamic-space-size 24576 (this image has ~D MB); ~
            at 3 GB it exhausts the heap at set 133 of 234 and writes nothing. ~
            Pass :SETS for a partial emit."
           (floor (sb-ext:dynamic-space-size) (* 1024 1024))))
  (let* ((path (or path
                   (merge-pathnames
                    "swift-xml-vocabularies/Tests/XSLTTests/Resources/xslt30-cases.json"
                    (asdf:system-source-directory :cl-xml-vocabularies))))
         (corpus (make-corpus))
         ;; each file's encoding, and the files with none (FILE-TEXT)
         (*text-encodings* (make-hash-table :test 'equal))
         (*encoding-refusals* nil)
         (catalog (funcall (driver "PARSE-CATALOG")))
         ;; The suite root is a SPECIAL VARIABLE, not a function —
         ;; read with symbol-value below, where the test-set paths are
         ;; resolved.
         (suite-root (symbol-value (driver "*XSLT30-ROOT*"))))
    (loop for (set-name . file) in catalog
          for index from 1
          when (or (null sets) (member set-name sets :test #'equal))
            do (let* ((ts-path (merge-pathnames file suite-root))
                      (ts-dir (make-pathname :name nil :type nil :defaults ts-path)))
                 (handler-case
                     (let* ((ts-doc (funcall (driver "PARSE-XML-FILE") ts-path))
                            (ts-root (nav:document-element ts-doc))
                            (cases (funcall (driver "FIND-CHILDREN") ts-root "test-case")))
                       (when verbose
                         (format t "~&[~3d] ~40a ~4d cases~%" index set-name (length cases))
                         (finish-output))
                       (loop for tc in cases
                             for taken from 0
                             while (< taken max-cases-per-set)
                             do (export-test-case corpus ts-root tc ts-dir set-name)))
                   (error (c)
                     (when verbose
                       (format t "~&      set ~a unreadable: ~a~%" set-name c))))))
    (write-corpus corpus path max-cases-per-set)
    corpus))

(defun engine-provenance ()
  "(values SHA DIRTY-P) of the checkout ASDF loaded the engine from.

   The export is the Swift survey's ORACLE, and an oracle that does not
   say which engine it is was read as current for three weeks while it
   was 790 commits behind (backlog_swift_generated_sync item 5). The
   SHA is of the SOURCE DIRECTORY, not the caller's cwd: a worktree run
   with CL_SOURCE_REGISTRY pinned reports the worktree, and an unpinned
   one reports the primary it silently loaded. DIRTY-P is uncommitted
   changes under src/ — an emit from a tree with any is not the engine
   the SHA names. NIL, NIL when git cannot answer."
  (let ((dir (namestring (asdf:system-source-directory :cl-xml-vocabularies))))
    (handler-case
        (values (string-trim '(#\Newline #\Space)
                             (uiop:run-program (list "git" "-C" dir "rev-parse" "HEAD")
                                               :output :string))
                (plusp (length (string-trim '(#\Newline #\Space)
                                            (uiop:run-program
                                             (list "git" "-C" dir "status" "--porcelain"
                                                   "--" "src/")
                                             :output :string)))))
      (error () (values nil nil)))))

(defun cl-verdicts ()
  "The engine's own verdict on every suite case against the W3C expectation
   — OK, FAIL, ERR, SKIP, N/A or OPT — from docs/xslt30-verdicts.tsv
   (tools/xslt30-verdicts.sh, the file tools/rust-destination.lisp reads),
   as a function of SET and NAME: a set's `*' row stands for each of its
   cases; NIL when the file has no row. WRITE-CORPUS writes it on each case
   as \"clVerdict\" (internal record of 2026-11-18, decision of 2026-11-18): the export's `expected' is
   CL's answer, and a port's survey that counts byte agreement with it as a
   pass counts agreement with a CL that FAILS the suite apart, by this."
  (let ((table (make-hash-table :test 'equal))
        (file (asdf:system-relative-pathname :cl-xml-vocabularies "docs/xslt30-verdicts.tsv")))
    (when (probe-file file)
      (with-open-file (in file :external-format :utf-8)
        (loop for line = (read-line in nil)
              while line
              do (let ((f (uiop:split-string line :separator '(#\Tab))))
                   (when (>= (length f) 3)
                     (setf (gethash (format nil "~a/~a" (first f) (second f)) table)
                           (third f)))))))
    (lambda (set name)
      (or (gethash (format nil "~a/~a" set name) table)
          (gethash (format nil "~a/*" set) table)))))

(defun write-corpus (corpus path cap)
  (ensure-directories-exist path)
  (let ((cases (nreverse (corpus-cases corpus)))
        (cl-verdict (cl-verdicts)))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (format out "{~%\"maxCasesPerSet\":~D,~%" cap)
      (multiple-value-bind (sha dirty-p) (engine-provenance)
        (format out "\"engine\":~a,\"engineDirty\":~a,~%"
                (if sha (json-string sha) "null") (if dirty-p "true" "false")))
      ;; THE EXPORT'S ENCODING, stated: this file is UTF-8 and every text
      ;; in it is the file's CHARACTERS. A file not in UTF-8 is listed in
      ;; "encodings" (its path -> what it was decoded from), so encoding
      ;; its text in that encoding gives the file's octets back exactly —
      ;; its XML declaration still names that encoding. A stylesheet key
      ;; `PATH#ID' (an embedded module) is listed under PATH.
      (format out "\"encoding\":\"UTF-8\",~%\"encodings\":{")
      (let ((firstp t))
        (loop for (file . encoding)
                in (sort (and *text-encodings*
                              (loop for k being the hash-keys of *text-encodings*
                                      using (hash-value v)
                                    unless (eq v :utf-8) collect (cons k v)))
                         #'string< :key #'car)
              do (unless firstp (format out ",")) (setf firstp nil)
                 (format out "~%~a:~a" (json-string file)
                         (json-string (ecase encoding
                                        (:latin-1 "ISO-8859-1")
                                        (:utf-16le "UTF-16LE")
                                        (:utf-16be "UTF-16BE"))))))
      (format out "~%},~%\"encodingRefusals\":[~{~a~^,~}],~%"
              (mapcar #'json-string (sort (copy-list *encoding-refusals*) #'string<)))
      (format out "\"stylesheets\":{~%")
      (let ((firstp t))
        (maphash (lambda (k v)
                   (unless firstp (format out ",~%")) (setf firstp nil)
                   (format out "~a:~a" (json-string k) (json-string v)))
                 (corpus-stylesheets corpus)))
      (format out "~%},~%\"sources\":{~%")
      (let ((firstp t))
        (maphash (lambda (k v)
                   (unless firstp (format out ",~%")) (setf firstp nil)
                   (format out "~a:~a" (json-string k) (json-string v)))
                 (corpus-sources corpus)))
      (format out "~%},~%\"modules\":{~%")
      (let ((firstp t))
        (maphash (lambda (k entries)
                   (when entries
                     (unless firstp (format out ",~%")) (setf firstp nil)
                     (format out "~a:{" (json-string k))
                     (loop for (href . text) in entries
                           for inner-first = t then nil
                           do (unless inner-first (format out ","))
                              (format out "~a:~a" (json-string href)
                                      (json-string text)))
                     (format out "}")))
                 (corpus-modules corpus)))
      (format out "~%},~%\"cases\":[~%")
      (loop for c in cases
            for firstp = t then nil
            do (unless firstp (format out ",~%"))
               (format out "{\"name\":~a,\"set\":~a,\"stylesheet\":~a,\"source\":~a,"
                       (json-string (getf c :name))
                       (json-string (getf c :set))
                       (json-string (getf c :stylesheet))
                       (if (getf c :source) (json-string (getf c :source)) "null"))
               ;; an embedded principal module (XSLT 3.0 §3.13): the element
               ;; of the stylesheet document with this id is what to compile
               (when (getf c :embedded-id)
                 (format out "\"embeddedStylesheetId\":~a," (json-string (getf c :embedded-id))))
               ;; CL's own verdict against the suite (internal record of 2026-11-18, decision of 2026-11-18)
               (let ((verdict (funcall cl-verdict (getf c :set) (getf c :name))))
                 (when verdict
                   (format out "\"clVerdict\":~a," (json-string verdict))))
               (when (getf c :initial-template)
                 (format out "\"initialTemplate\":~a," (json-string (getf c :initial-template))))
               (when (getf c :initial-mode)
                 (format out "\"initialMode\":~a," (json-string (getf c :initial-mode))))
               ;; XSLT 3.0 §2.3.5's initial function: its expanded name and
               ;; the select expression of each argument, in order
               (when (getf c :initial-function)
                 (destructuring-bind (name selects) (getf c :initial-function)
                   (format out "\"initialFunction\":{\"name\":~a,\"params\":[~{~a~^,~}]},"
                           (json-string name) (mapcar #'json-string selects))))
               (when (getf c :params)
                 (format out "\"params\":[~{~a~^,~}],"
                         (loop for (name select static-p) in (getf c :params)
                               collect (format nil
                                        "{\"name\":~a,\"select\":~a,\"static\":~a}"
                                        (json-string name) (json-string select)
                                        (if static-p "true" "false")))))
               (if (getf c :error)
                   (format out "\"error\":~a}" (json-string (getf c :error)))
                   (format out "\"expected\":~a}" (json-string (or (getf c :output) "")))))
      (format out "~%]~%}~%"))
    (format t "~&~%emitted ~a~%  ~D cases (~D errored in CL), ~D skipped~%~
                 ~D stylesheets, ~D source documents, cap ~D/set~%  ~
                 ~D files not in UTF-8, ~D refused as text in their own encoding~%  ~
                 engine ~a~:[~; (DIRTY src/)~]~%"
            (file-namestring path) (length cases) (corpus-errored corpus)
            (corpus-skipped corpus)
            (hash-table-count (corpus-stylesheets corpus))
            (hash-table-count (corpus-sources corpus))
            cap
            (if *text-encodings*
                (loop for v being the hash-values of *text-encodings* count (not (eq v :utf-8)))
                0)
            (length *encoding-refusals*)
            (nth-value 0 (engine-provenance)) (nth-value 1 (engine-provenance)))))

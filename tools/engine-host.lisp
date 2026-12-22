;;;; tools/engine-host.lisp — THE ENGINE HOST (internal record of 2026-11-18, decisions of 2026-11-18 and
;;;; 618): one operation, XML-QUERY, run in a PINNED play image, never the
;;;; shared development image. tools/engine-host.sh starts the image
;;;; (tools/play-worktree.sh serve, with cl-xml-vocabularies/impl and
;;;; cl-archive-xpath) and loads this file into it; tools/engine-host-mcp.lisp
;;;; is the MCP stdio server that forwards to it over the image's socket.
;;;; Nothing here edits the engine: every door is one src/ already has.
;;;;
;;;; THE OPERATION. XML-QUERY TARGET LANGUAGE TEXT [:CODE-DOM] [:VERSION]:
;;;; - TARGET a file, or ARCHIVE!MEMBER for a part of a zip archive (a .docx);
;;;;   with :CODE-DOM, a Lisp source file read as the code DOM;
;;;; - LANGUAGE :XPATH, :XQUERY or :XSLT (the code DOM: :XPATH, through
;;;;   CODE-DOM:CODE-QUERY, the one door that reads `pkg::sym');
;;;; - TEXT the expression, the query, or the stylesheet (inline when it
;;;;   begins with `<', else a file);
;;;; - VERSION "3.1" (the default) or "4.0", the language generation.
;;;; The document is fn:doc's (F&O 3.1 §14.6.1 fn:doc): a file through the
;;;; file: scheme, a member through the engine's zip: handler (R-ZIP below).
;;;; It answers the result serialized (the adaptive method, Serialization
;;;; 3.1 §10 Adaptive Output Method; XSLT's own xsl:output for a stylesheet),
;;;; the item count, the time, and the W3C error codes.
;;;;
;;;; THE TWO REPAIRS over the base's doors (internal record of 2026-11-18 S1), each a switch so
;;;; S3 can remove it alone: R-ZIP (*ARCHIVE-DOOR* :ZIP) — cl-archive-xpath's
;;;; archive: handler, which displaces the engine's own archive: spelling when
;;;; loaded, answers cxml-stp documents the engine refuses XPTY0019; R-NS
;;;; (*BIND-DOCUMENT-NAMESPACES*) — XPath and XQuery see the document
;;;; element's in-scope namespaces as statically known namespaces (XPath 3.1
;;;; §2.1.1 Static Context), so `//w:p' over a .docx part reads as written.
;;;;
;;;; THE TELEMETRY. Before and after every request: the package count, the
;;;; namespace homes (EQNAME:NAMESPACE-HOME-P), the symbols present in their
;;;; home package, CK:*LANGUAGE-VERSION*, and each extension-seam hook — the
;;;; specials tools/specials-census.lisp's *ROLES* classes :EXTENSION-SEAM,
;;;; read from that file — by identity (a serial number from a weak EQ
;;;; table, stable across GC) and size. One JSONL row per request, in
;;;; requests.jsonl under the host's state directory.
;;;;
;;;; THE GAP LOG is the same file: a row whose status is host-error (a
;;;; condition with no W3C code) or timeout, and every MARK-WRONG row, carries
;;;; a reproducer; tools/host-gaps.lisp lists them as plan seeds.

(load (merge-pathnames "engine-host-json.lisp" (or *load-truename* *compile-file-truename*)))

(require :sb-md5)

(defpackage #:engine-host
  (:use #:cl #:engine-host-json)
  (:export #:xml-query #:mark-wrong #:snapshot #:request-json #:mark-wrong-json
           #:*archive-door* #:*bind-document-namespaces* #:*state-directory*
           #:run-concurrently))

(in-package #:engine-host)

(defparameter *state-directory*
  (let ((env (sb-posix:getenv "ENGINE_HOST_STATE")))
    (if (and env (plusp (length env)))
        (uiop:ensure-directory-pathname env)
        ;; the play worktree's state directory, beside it: ROOT/.state/NAME/
        (let* ((wt (asdf:system-source-directory "cl-xml-vocabularies"))
               (name (car (last (pathname-directory wt)))))
          (merge-pathnames (format nil "../.state/~a/engine-host/" name) wt))))
  "Where requests.jsonl is written: ENGINE_HOST_STATE, else the play
   worktree's state directory (ROOT/.state/NAME/engine-host/), outside the
   worktree so its git status stays clean.")

(defvar *archive-door* :zip
  "R-ZIP. :ZIP reads an archive member through the engine's zip: handler
   (zip:file:ARCHIVE!/MEMBER); :ARCHIVE-XPATH through the archive: spelling,
   which cl-archive-xpath's handler answers with a cxml-stp document the
   engine refuses XPTY0019 (internal record of 2026-11-18 S1, A1).")

(defvar *bind-document-namespaces* t
  "R-NS. True: XPath and XQuery requests see the document element's
   in-scope namespaces as statically known namespaces; NIL: only the
   engine's predeclared prefixes, so `//w:p' over a .docx part is
   XPST0081 (internal record of 2026-11-18 S1, A6c).")

(defvar *timeout-seconds* 120
  "A request still running after this many seconds is stopped and logged
   as a timeout, a gap.")

(defvar *log-result-limit* 2000
  "Characters of a serialized result kept in its log row; the row also
   carries the whole result's length and MD5, which the pins compare.")

(defvar *lock* (sb-thread:make-mutex :name "engine-host log")
  "Held while a request takes its id or writes its row: two requests may
   run at once (RUN-CONCURRENTLY), their rows may not interleave.")

(defvar *counter* 0
  "Requests this image has answered; a request's id is the image's pid and
   this count.")

(defvar *identities* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "Object -> serial number: a hook value's identity that survives GC moving
   it, and dies with it.")

(defvar *identity-serial* 0
  "The last serial *IDENTITIES* gave: never reused, though the table's
   entries die with their objects.")

(defun seam-hook-names ()
  "The names tools/specials-census.lisp's *ROLES* gives the role
   :EXTENSION-SEAM, read from that file without loading it: the census is
   the one place the engine's extension seams are enumerated."
  (let ((file (merge-pathnames "tools/specials-census.lisp"
                               (asdf:system-source-directory "cl-xml-vocabularies")))
        (*package* (or (find-package "ENGINE-HOST-READ") (make-package "ENGINE-HOST-READ" :use '())))
        (*read-eval* nil))
    (with-open-file (in file)
      (loop for form = (read in nil in)
            until (eq form in)
            when (and (consp form) (symbolp (first form)) (string= (first form) "DEFPARAMETER")
                      (symbolp (second form)) (string= (second form) "*ROLES*"))
              return (loop for row in (second (third form))
                           when (and (consp row) (string= (second row) "EXTENSION-SEAM"))
                             collect (first row))))))

(defvar *seam-hooks* nil
  "(NAME . SYMBOLS) for each of SEAM-HOOK-NAMES: the bound specials of that
   name homed in an engine package. Computed once, by SEAM-HOOKS.")

(defun seam-hooks ()
  "*SEAM-HOOKS*, computed on first use: each census name resolved in every
   CL-XML-VOCABULARIES package to the bound special homed there."
  (or *seam-hooks*
      (setf *seam-hooks*
            (loop for name in (seam-hook-names)
                  collect (cons name
                                (remove-duplicates
                                 (loop for p in (list-all-packages)
                                       for s = (and (eql 0 (search "CL-XML-VOCABULARIES" (package-name p)))
                                                    (find-symbol (string-upcase name) p))
                                       when (and s (eq (symbol-package s) p) (boundp s))
                                         collect s)))))))

(defun identity-of (value)
  "VALUE's identity and size as one string: `#N TYPE SIZE' for a heap
   object (N its serial in *IDENTITIES*; SIZE a hash table's count, a
   list's or vector's length), the printed value for a symbol or number."
  (typecase value
    ((or symbol number character) (prin1-to-string value))
    (t (let ((n (or (gethash value *identities*)
                    (sb-thread:with-mutex (*lock*)
                      (or (gethash value *identities*)
                          (setf (gethash value *identities*) (incf *identity-serial*)))))))
         (format nil "#~d ~a~@[ ~d~]" n
                 (if (functionp value) "FUNCTION" (type-of value))
                 (typecase value
                   (hash-table (hash-table-count value))
                   (list (length value))
                   (vector (length value))))))))

(defun snapshot ()
  "The core's global state now, as a JSON object: packages, namespace
   homes, symbols present in their home package, the language version in
   force, and every extension-seam hook's identity and size."
  (let ((packages (list-all-packages)) (symbols 0))
    (dolist (p packages)
      (with-package-iterator (next p :internal :external)
        (loop (multiple-value-bind (more s) (next)
                (unless more (return))
                (when (eq (symbol-package s) p) (incf symbols))))))
    (list :obj
          (cons "packages" (length packages))
          (cons "namespace_homes" (count-if #'cl-xml-vocabularies/eqname:namespace-home-p packages))
          (cons "symbols" symbols)
          (cons "language_version" (princ-to-string cl-xml-vocabularies/coercion-kernel:*language-version*))
          (cons "hooks" (cons :obj
                              (loop for (name . syms) in (seam-hooks)
                                    collect (cons name
                                                  (if syms
                                                      (format nil "~{~a~^ | ~}"
                                                              (mapcar (lambda (s) (identity-of (symbol-value s))) syms))
                                                      "unbound"))))))))

(defun report-string (condition)
  "CONDITION's report, printed with the printer bounded: a report that
   prints the item it refused with ~S printed a whole cxml-stp document
   under F-ZIP and exhausted a 3 GB heap (internal record of 2026-11-18 S3). NIL when the
   report itself fails."
  (ignore-errors
   (let ((*print-length* 8) (*print-level* 3) (*print-circle* t)
         (*print-lines* 4) (*print-readably* nil) (*print-pretty* nil))
     (princ-to-string condition))))

(defun w3c-codes (condition)
  "CONDITION's W3C error codes: its XPATH-ERROR-CODE when it has one, then
   every `AAAA9999'-shaped token of its report (the XSLT 3.0 driver's rule,
   test/xslt30-driver.lisp), without repeats."
  (let ((codes '())
        (s (report-string condition)))
    (when (typep condition 'cl-xml-vocabularies/eval:xpath-evaluation-error)
      (let ((code (ignore-errors (cl-xml-vocabularies/eval:xpath-error-code condition))))
        (when code (push (string code) codes))))
    (when s
      (loop for i from 0 to (- (length s) 8)
            when (and (every #'upper-case-p (subseq s i (+ i 4)))
                      (every #'digit-char-p (subseq s (+ i 4) (+ i 8)))
                      (or (= i 0) (not (alphanumericp (char s (1- i)))))
                      (or (= (+ i 8) (length s)) (not (alphanumericp (char s (+ i 8))))))
              do (pushnew (subseq s i (+ i 8)) codes :test #'string=)))
    (remove-duplicates (nreverse codes) :test #'string= :from-end t)))

(defun document-uri (target)
  "The fn:doc URI for TARGET: a file's file: URI, or for ARCHIVE!MEMBER the
   member's URI in the spelling *ARCHIVE-DOOR* names. A relative path is
   the worktree's."
  (let* ((bang (position #\! target))
         (path (subseq target 0 bang))
         (absolute (namestring (merge-pathnames path (asdf:system-source-directory "cl-xml-vocabularies")))))
    ;; a file's URI as the engine writes it (internal record of 2026-12-16): `file://' + the
    ;; namestring put a Windows drive in the authority, refused, and every
    ;; engine-host-isolation cell then waited out its 20 s for a write that
    ;; never came (both passes on Windows, read as a hang)
    (cond ((null bang) (funcall (find-symbol "PATH-TO-FILE-URI" "CL-XML-VOCABULARIES/FN") absolute))
          ((eq *archive-door* :zip) (format nil "zip:file:~a!/~a" absolute (subseq target (1+ bang))))
          (t (format nil "archive://~a!~a" absolute (subseq target (1+ bang)))))))

(defun xpath (text &key context environment language-version)
  "TEXT through EVAL:EVALUATE-XPATH, the context item CONTEXT or the
   environment ENVIRONMENT."
  (cl-xml-vocabularies/eval:evaluate-xpath
   text
   :environment (or environment (cl-xml-vocabularies/eval:make-environment :context-item context))
   :language-version language-version))

(defun query-environment (document)
  "The environment XPath and XQuery requests run in: DOCUMENT the context
   item and, under R-NS, the prefixed in-scope namespaces of its document
   element (bar xml, which every static context has) statically known."
  (let ((env (cl-xml-vocabularies/eval:make-environment :context-item document)))
    (if (not *bind-document-namespaces*)
        env
        (let ((flat (xpath "for $p in in-scope-prefixes(*[1])[. != ('', 'xml')] return ($p, string(namespace-uri-for-prefix($p, *[1])))"
                           :context document)))
          (cl-xml-vocabularies/eval::env-with-namespace-declarations
           env (loop for (prefix uri) on (if (listp flat) flat (list flat)) by #'cddr
                     collect (cons prefix uri)))))))

(defun stylesheet-text (text)
  "TEXT itself when it is a stylesheet (it begins with `<'), else the
   contents of the file it names (a relative path is the worktree's)."
  (let ((trimmed (string-left-trim '(#\Space #\Tab #\Newline #\Return) text)))
    (if (and (plusp (length trimmed)) (char= (char trimmed 0) #\<))
        text
        (uiop:read-file-string (merge-pathnames text (asdf:system-source-directory "cl-xml-vocabularies"))))))

(defun evaluate (target language text code-dom version)
  "The request's answer: (values SERIALIZED COUNT). Signals what the engine
   signals."
  (let ((lv (and version (intern version :keyword))))
    (if code-dom
        (let ((items (progn
                       (unless (eq language :xpath)
                         (error "the code DOM is queried by XPath (CODE-QUERY) only, not ~(~a~)" language))
                       (cl-xml-vocabularies/code-dom:code-query
                        (cl-xml-vocabularies/code-dom::file-to-dom
                         (namestring (merge-pathnames target (asdf:system-source-directory "cl-xml-vocabularies"))))
                        text))))
          (setf items (if (listp items) items (list items)))
          (values (cl-xml-vocabularies/xslt::serialize-adaptive-items items '(:omit-xml-declaration t))
                  (length items)))
        (let ((document (xpath (format nil "doc('~a')"
                                       (with-output-to-string (s)
                                         ;; a ' in the URI doubled, as an XPath string literal needs
                                         (loop for c across (document-uri target)
                                               do (write-char c s) (when (char= c #\') (write-char c s))))))))
          (ecase language
            ((:xpath :xquery)
             (let* ((env (query-environment document))
                    (result (if (eq language :xpath)
                                (xpath text :environment env :language-version lv)
                                (cl-xml-vocabularies/xquery::evaluate-xquery text :environment env :language-version lv)))
                    (items (if (listp result) result (list result))))
               (values (cl-xml-vocabularies/xslt::serialize-adaptive-items items '(:omit-xml-declaration t))
                       (length items))))
            (:xslt
             ;; the stylesheet through the engine's own principal-module
             ;; parse: text that does not parse is XTSE0165 by analogy, an
             ;; error row with its code, not a host-error (internal record of 2026-11-19; the
             ;; seed was internal record of 2026-11-18's R5)
             (values (cl-xml-vocabularies/xslt:transform-to-string
                      (cl-xml-vocabularies/xslt:parse-stylesheet-text (stylesheet-text text))
                      document
                      :language-version lv)
                     1)))))))

(defun log-row (row)
  "ROW, a JSON object, appended to requests.jsonl as one line."
  (let ((file (merge-pathnames "requests.jsonl" *state-directory*)))
    (ensure-directories-exist file)
    (sb-thread:with-mutex (*lock*)
      (with-open-file (o file :direction :output :if-exists :append :if-does-not-exist :create
                              :external-format :utf-8)
        (write-json row o)
        (terpri o)))
    row))

(defun now ()
  "The time now, ISO 8601 in UTC."
  (multiple-value-bind (s m h d mo y) (decode-universal-time (get-universal-time) 0)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ" y mo d h m s)))

(defun state-change (before after)
  "What changed between two SNAPSHOTs: (values GROWTH HOOKS-CHANGED), the
   counts' differences as a JSON object and the hooks whose identity or
   size moved, each `NAME: BEFORE -> AFTER'."
  (values (cons :obj (loop for key in '("packages" "namespace_homes" "symbols")
                           collect (cons key (- (getk after key) (getk before key)))))
          (loop for (name . value) in (rest (getk before "hooks"))
                for now = (getk (getk after "hooks") name)
                unless (equal value now)
                  collect (format nil "~a: ~a -> ~a" name value now))))

(defun xml-query (target language text &key code-dom version tag (telemetry t))
  "THE OPERATION: TEXT in LANGUAGE (:xpath, :xquery, :xslt, or their
   names) over TARGET (a file, ARCHIVE!MEMBER, or with CODE-DOM a Lisp
   file), at VERSION (\"3.1\" or \"4.0\"; absent, the engine's default).
   Answers the logged row, a JSON object: id, status (ok; error, an answer
   with W3C codes; host-error, a condition without one; timeout), codes,
   message, count, result, ms, and with TELEMETRY the state before and
   after, its growth, the hooks that changed and the packages it made. TAG names the run the row
   belongs to. A host-error or timeout row carries `gap' and its reproducer."
  (let* ((language (if (stringp language) (intern (string-upcase language) :keyword) language))
         (id (sb-thread:with-mutex (*lock*) (format nil "~d-~d" (sb-posix:getpid) (incf *counter*))))
         (packages-before (and telemetry (list-all-packages)))
         (before (and telemetry (snapshot)))
         (start (get-internal-real-time))
         (status "ok") (result "") (count 0) (codes '()) (message nil))
    (handler-case
        (sb-ext:with-timeout *timeout-seconds*
          ;; one request, one engine scope (internal record of 2026-11-19): its fn:doc, its
          ;; namespace query and its own evaluation share their run state,
          ;; and a request on another thread shares none of it
          (cl-xml-vocabularies/dom:with-engine-scope
            (multiple-value-setq (result count) (evaluate target language text code-dom version))))
      (sb-ext:timeout ()
        (setf status "timeout" message (format nil "no answer in ~ds" *timeout-seconds*)))
      (serious-condition (c)
        (setf codes (w3c-codes c)
              status (if codes "error" "host-error")
              message (format nil "~a: ~a" (type-of c)
                              (let ((s (or (report-string c) "")))
                                (subseq s 0 (min 600 (length s))))))))
    (let* ((ms (round (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second))
           (after (and telemetry (snapshot)))
           (gap (member status '("host-error" "timeout") :test #'string=))
           (reproducer (list :obj (cons "target" target) (cons "language" (string-downcase language))
                             (cons "text" text) (cons "code_dom" (if code-dom :true :false))
                             (cons "version" (or version :null))
                             (cons "archive_door" (string-downcase *archive-door*))
                             (cons "bind_namespaces" (if *bind-document-namespaces* :true :false)))))
      (multiple-value-bind (growth hooks-changed) (if telemetry (state-change before after) (values nil nil))
        (log-row
         (list* :obj
                (cons "id" id) (cons "kind" "request") (cons "tag" (or tag :null)) (cons "at" (now))
                (cons "request" reproducer)
                (cons "status" status) (cons "codes" (coerce codes 'vector)) (cons "message" (or message :null))
                (cons "count" count) (cons "ms" ms)
                (cons "result_length" (length result))
                (cons "result_md5" (format nil "~(~{~2,'0x~}~)"
                                           (coerce (sb-md5:md5sum-string result :external-format :utf-8) 'list)))
                (cons "result" (if (> (length result) *log-result-limit*) (subseq result 0 *log-result-limit*) result))
                (append (and telemetry
                             (list (cons "before" before) (cons "after" after) (cons "growth" growth)
                                   (cons "hooks_changed" (coerce hooks-changed 'vector))
                                   (cons "new_packages"
                                         (map 'vector #'package-name
                                              (set-difference (list-all-packages) packages-before)))
                                   (cons "language_version_leak"
                                         (if (equal (getk before "language_version") (getk after "language_version"))
                                             :false :true))))
                        (and gap (list (cons "gap" :true) (cons "reproducer" reproducer))))))
        (list :obj (cons "id" id) (cons "status" status) (cons "codes" (coerce codes 'vector))
              (cons "message" (or message :null)) (cons "count" count) (cons "ms" ms)
              (cons "result" result))))))

(defun find-row (id)
  "The request row of requests.jsonl whose id is ID, or NIL."
  (let ((file (merge-pathnames "requests.jsonl" *state-directory*)))
    (when (probe-file file)
      (with-open-file (in file :external-format :utf-8)
        (loop for line = (read-line in nil)
              while line
              for row = (ignore-errors (read-json line))
              when (and row (equal (getk row "id") id) (equal (getk row "kind") "request"))
                return row)))))

(defun mark-wrong (id note &key expected)
  "The caller's verdict that request ID answered wrongly, logged as a gap
   row with NOTE, EXPECTED (what the right answer is, when known) and the
   request's reproducer and answer. Answers the row, or an error object
   when no request has that id."
  (let ((row (find-row id)))
    (if (null row)
        (list :obj (cons "error" (format nil "no request ~a in ~a" id (merge-pathnames "requests.jsonl" *state-directory*))))
        (log-row (list :obj (cons "id" (format nil "~a-wrong" id)) (cons "kind" "marked-wrong") (cons "of" id)
                       (cons "at" (now)) (cons "note" note) (cons "expected" (or expected :null))
                       (cons "status" (getk row "status")) (cons "codes" (getk row "codes"))
                       (cons "message" (getk row "message")) (cons "result" (getk row "result"))
                       (cons "gap" :true) (cons "reproducer" (getk row "request")))))))

(defun request-json (target language text &optional code-dom version)
  "XML-QUERY for the MCP forwarder: its answer printed as one line,
   `@@ENGINE-HOST ' and the JSON, which the forwarder picks out of the
   image's output."
  (format t "~&@@ENGINE-HOST ~a~%"
          (to-json (xml-query target language text :code-dom code-dom :version version :tag "mcp")))
  (values))

(defun mark-wrong-json (id note &optional expected)
  "MARK-WRONG for the MCP forwarder, printed as REQUEST-JSON prints."
  (format t "~&@@ENGINE-HOST ~a~%" (to-json (mark-wrong id note :expected expected)))
  (values))

(defun run-concurrently (requests &key tag)
  "REQUESTS, each a list (TARGET LANGUAGE TEXT &key CODE-DOM VERSION), run
   at once, one SB-THREAD thread each, released together; answers their
   XML-QUERY answers in order (a thread that dies answers its condition's
   report)."
  (let* ((gate (sb-thread:make-semaphore))
         (threads (loop for r in requests
                        collect (let ((r r))
                                  (sb-thread:make-thread
                                   (lambda ()
                                     (sb-thread:wait-on-semaphore gate)
                                     (handler-case (apply #'xml-query (append r (list :tag tag)))
                                       (serious-condition (c) (princ-to-string c))))
                                   :name "engine-host request")))))
    (sb-thread:signal-semaphore gate (length threads))
    (mapcar #'sb-thread:join-thread threads)))

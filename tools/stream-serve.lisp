;;;; tools/stream-serve.lisp — the server's part of streaming in the browser,
;;;; a PROTOTYPE (internal record of 2026-12-01, decision of 2026-12-01; nothing deployed, 127.0.0.1 only).
;;;;
;;;; THE VERDICTS. XSLT 3.0 §19.10's check (CHECK-STREAMABILITY, src/xslt/
;;;; streamability.lisp) refuses a package at its FIRST failure; a server
;;;; that tells a client whether a stylesheet streams wants every construct's
;;;; verdict with its reason. REPORT compiles a stylesheet once and, from the
;;;; compile state the check is handed (an encapsulation of
;;;; CHECK-STREAMABILITY: no src/ change), checks each template rule alone
;;;; (§6.6.4, SA-CHECK-TEMPLATE) twice: under the modes as DECLARED, and AS IF
;;;; every mode were declared streamable="yes" — the survey's question, would
;;;; it stream as written — beside the compiler's own outcome.
;;;;
;;;; THE MANIFEST. MANIFEST-XML writes what a client needs before it fetches
;;;; a large source: the verdicts, the BURST record path a client may cut at
;;;; (a syntactic record-locality check), the xsl:result-document targets,
;;;; the version and the instructions beyond XSLT 1.0, and whether route A
;;;; (the port's `weft', *WEFT*) runs the stylesheet.
;;;;
;;;; THE SERVER. SERVE answers, on 127.0.0.1, for each of its stylesheets:
;;;; the manifest; the stylesheet with a Link header naming it (and a copy
;;;; carrying a processing instruction instead); the source documents with a
;;;; Link header naming both, and their length; and the FALLBACK — the source transformed by CL as a stream
;;;; (a streamable initial mode reads it through the stream source) into an
;;;; octet sink on the socket, the HTML written as it is made.
;;;;
;;;;   (asdf:load-system "cl-xml-vocabularies/xslt")
;;;;   (load "tools/stream-serve.lisp")
;;;;   (stream-serve:report #p"seat.xsl")
;;;;   (stream-serve:manifest-xml #p"seat.xsl")
;;;;   (stream-serve:serve :sheets (list #p"seat.xsl") :docs #p"docs/")
;;;;   (stream-serve:survey "list.tsv" "out.tsv" :as-version "3.0")

(defpackage #:stream-serve
  (:use #:cl)
  (:local-nicknames (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:nav #:cl-xml-vocabularies/dom)
                    (#:xeval #:cl-xml-vocabularies/eval))
  (:export #:report #:manifest-xml #:burst-records #:route-a-verdict
           #:serve #:stop #:survey #:*weft*))

(in-package #:stream-serve)

(require :sb-bsd-sockets)

(defvar *weft* nil
  "The port's `weft' binary (route A's command line), or NIL: ROUTE-A-VERDICT
   runs the stylesheet with it over an empty document; without it the
   manifest's route-A verdict is unknown.")

(defvar *capture* nil
  "A function of the compile state and the compiler's own check, or NIL:
   the encapsulation of CHECK-STREAMABILITY below calls it in the check's
   place while REPORT compiles.")

(defmacro with-sa-bindings ((state) &body body)
  "BODY in the dynamic environment CHECK-STREAMABILITY gives its checks
   (src/xslt/streamability.lisp). COPIED from it: a binding added there must
   be added here — the census cell comparing the report's declared verdict
   with the compiler's own is what notices."
  `(let ((xslt::*sa-state* ,state)
         (xeval::*stream-user-function-rule* #'xslt::sa-user-function-call)
         (xeval::*stream-type-declines* nil)
         (xeval::*stream-variable-postures* nil)
         (xeval::*stream-variable-types* nil)
         (xeval::*stream-declared-variable-types* (xslt::sa-global-declared-types ,state))
         (xeval::*stream-extensions* t)
         (xslt::*sa-in-fork* nil)
         (xslt::*sa-iterate-params* nil)
         (xslt::*sa-enclosing-group-posture* nil)
         (xslt::*sa-construct* nil))
     ,@body))

(defun %verdict (thunk)
  "(VALUES :STREAMABLE NIL) when THUNK returns, (VALUES :REFUSED REASON)
   when it signals an XSLT compilation error — REASON what an XTSE3430
   refusal says after `guaranteed-streamable: ', else the whole message."
  (handler-case (progn (funcall thunk) (values :streamable nil))
    (xslt:xslt-compilation-error (c)
      (let* ((m (princ-to-string c))
             (k (search "guaranteed-streamable: " m)))
        (values :refused (if k (subseq m (+ k (length "guaranteed-streamable: "))) m))))))

(defun %mode-name (key)
  (case key
    (:default "#unnamed")
    (:all "#all")
    (t (princ-to-string key))))

(defun %with-first-free-ranging (reason trace)
  "REASON with, for a free-ranging body, the first instruction *SA-TRACE*'s
   TRACE found free-ranging (its head and its note, the U-type and context
   dropped): `its sequence constructor is free-ranging [FOR-EACH (XSLT 1.0
   behavior)]'. The message names only the template; the trace names what
   made it so."
  (let ((line (find-if (lambda (l) (search "FREE-RANGING" l))
                       (uiop:split-string trace :separator '(#\Newline)))))
    (if (and line (search "free-ranging" reason))
        (format nil "~a [~a]" reason
                (string-trim " " (cl-ppcre:regex-replace-all
                                  "\\s*→\\s*\\S+\\s+FREE-RANGING|\\s*\\[ctx[^\\]]*\\]" line "")))
        reason)))

(defun %template-verdicts (state modes)
  "Each template rule of a mode in MODES (mode keys; #all's rules among
   them), checked ALONE as XSLT 3.0 §6.6.4 checks it: a list of
   (MODE MATCH VERDICT REASON)."
  (with-sa-bindings (state)
    (loop for tmpl in (xslt::compile-state-templates state)
          for mode = (xslt::xslt-template-mode tmpl)
          when (and (xslt::xslt-template-pattern tmpl)
                    (or (eq mode :all) (member mode modes)))
            collect (let ((trace (make-string-output-stream)))
                      (multiple-value-bind (verdict reason)
                          (let ((xslt::*sa-trace* trace))
                            (%verdict (lambda ()
                                        (xslt::sa-check-template tmpl (if (eq mode :all) (first modes) mode)))))
                        (list (%mode-name mode)
                              (xslt::sa-pattern-source (xslt::xslt-template-pattern tmpl))
                              verdict
                              (and reason (%with-first-free-ranging reason (get-output-stream-string trace)))))))))

(defun %declared-verdicts (state)
  "What STATE declares streamable, each part checked alone: the template
   rules of the modes declared streamable=\"yes\" one by one, then
   CHECK-STREAMABILITY's other checks by kind (functions, attribute sets,
   accumulators, xsl:source-document), each its first refusal. A list of
   (MODE-OR-KIND MATCH VERDICT REASON), MATCH NIL for a kind."
  (let ((modes (loop for key being the hash-keys of (xslt::compile-state-modes state)
                       using (hash-value policy)
                     when (xslt::xslt-mode-policy-streamable policy) collect key)))
    (append
     (and modes (%template-verdicts state modes))
     (with-sa-bindings (state)
       (loop for (kind check) in '(("functions" xslt::sa-check-functions)
                                   ("attribute sets" xslt::sa-check-attribute-sets)
                                   ("accumulators" xslt::sa-check-accumulators)
                                   ("source documents" xslt::sa-check-source-documents))
             collect (multiple-value-bind (verdict reason)
                         (%verdict (lambda () (funcall check state)))
                       (list kind nil verdict reason)))))))

(defun %as-if-verdicts (state)
  "Every template rule checked AS IF every mode were declared
   streamable=\"yes\" (a mode no xsl:mode declares made for the purpose),
   the modes' own declarations restored after: would the stylesheet stream
   as written?"
  (let ((table (xslt::compile-state-modes state))
        (saved '()))
    (dolist (tmpl (xslt::compile-state-templates state))
      (let ((mode (xslt::xslt-template-mode tmpl)))
        (unless (or (eq mode :all) (nth-value 1 (gethash mode table)))
          (setf (gethash mode table) (xslt::make-xslt-mode-policy :name mode))
          (push (cons mode :absent) saved))))
    (maphash (lambda (key policy)
               (unless (assoc key saved)
                 (push (cons key (xslt::xslt-mode-policy-streamable policy)) saved))
               (setf (xslt::xslt-mode-policy-streamable policy) t))
             table)
    (unwind-protect
         (%template-verdicts state (loop for key being the hash-keys of table collect key))
      (loop for (key . old) in saved
            do (if (eq old :absent)
                   (remhash key table)
                   (setf (xslt::xslt-mode-policy-streamable (gethash key table)) old))))))

;;; The compiler hands CHECK-STREAMABILITY the finished compile state; REPORT
;;; takes it there. Outside REPORT (*CAPTURE* NIL) the check runs as it is.
(sb-int:encapsulate 'xslt::check-streamability 'stream-serve
                    (lambda (check state)
                      (if *capture*
                          (funcall *capture* state check)
                          (funcall check state))))

(defun %file-text (pathname)
  ;; a byte that is not UTF-8 read as U+FFFD: the suites hold encoding cases
  (with-open-file (in pathname :external-format '(:utf-8 :replacement #\Replacement_Character))
    (let ((s (make-string (file-length in))))
      (subseq s 0 (read-sequence s in)))))

(defparameter +xslt-1.0-instructions+
  '("apply-imports" "apply-templates" "attribute" "attribute-set" "call-template"
    "choose" "comment" "copy" "copy-of" "decimal-format" "element" "fallback"
    "for-each" "if" "import" "include" "key" "message" "namespace-alias" "number"
    "otherwise" "output" "param" "preserve-space" "processing-instruction"
    "sort" "strip-space" "stylesheet" "template" "text" "transform" "value-of"
    "variable" "when" "with-param")
  "XSLT 1.0's elements in the XSLT namespace (XSLT 1.0 §D.1): the rest a
   stylesheet uses are what a 1.0 processor — libxslt, a browser's — lacks.")

(defun %text-facts (text)
  "From a stylesheet's TEXT (textually, with the `xsl' prefix — a
   prototype's reading): its version, the XSLT elements it uses beyond
   XSLT 1.0's, and its xsl:result-document hrefs. A plist."
  (list :version (let ((groups (nth-value 1 (cl-ppcre:scan-to-strings
                                             "<xsl:(?:stylesheet|transform)\\b[^>]*?\\bversion\\s*=\\s*[\"']([^\"']*)" text))))
                   (and groups (aref groups 0)))
        :beyond-1.0 (sort (remove-duplicates
                           (set-difference (cl-ppcre:all-matches-as-strings "(?<=<xsl:)[a-z-]+" text)
                                           +xslt-1.0-instructions+ :test #'string=)
                           :test #'string=)
                          #'string<)
        :result-documents (let ((hrefs '()))
                            (cl-ppcre:do-register-groups (href)
                                ("<xsl:result-document\\b[^>]*?\\bhref\\s*=\\s*[\"']([^\"']*)" text)
                              (push href hrefs))
                            (nreverse hrefs))))

(defun burst-records (text)
  "The record path a BURST client may cut a source at — the select of the
   one xsl:apply-templates of the template matching \"/\", two child
   steps (`catalog/item') — or (VALUES NIL REASON) when TEXT's stylesheet is
   not plainly RECORD-LOCAL: that template reads the source otherwise, or
   another reads across records (position(), last(), a sibling or ancestor
   axis, an accumulator, key(), document(), an absolute path). Textual, so
   what the manifest DECLARES and a client trusts (js/xslt-stream.mjs can
   see only a moving frame, not position())."
  (let ((root (nth-value 1 (cl-ppcre:scan-to-strings
                            "(?s)<xsl:template\\s+match\\s*=\\s*[\"']/[\"']\\s*>(.*?)</xsl:template>" text))))
    (unless root
      (return-from burst-records (values nil "no template rule matches \"/\"")))
    (let* ((body (aref root 0))
           (selects (cl-ppcre:all-matches-as-strings "(?<=select=[\"'])[^\"']*" body))
           (applies (cl-ppcre:all-matches-as-strings "<xsl:apply-templates\\b" body))
           (rest (cl-ppcre:regex-replace "(?s)<xsl:template\\s+match\\s*=\\s*[\"']/[\"']\\s*>.*?</xsl:template>" text ""))
           (across (cl-ppcre:scan-to-strings
                    "position\\(\\)|last\\(\\)|preceding|following|ancestor|accumulator-|key\\(|document\\(|select=[\"']/"
                    rest)))
      (cond ((or (/= (length applies) 1) (/= (length selects) 1))
             (values nil "the template matching \"/\" does not apply templates to the records alone, once"))
            ((not (cl-ppcre:scan "^[A-Za-z_][\\w.:-]*/[A-Za-z_][\\w.:-]*$" (first selects)))
             (values nil (format nil "its select \"~a\" is not two child steps" (first selects))))
            (across
             (values nil (format nil "a template reads across records (~a)" across)))
            (t (values (first selects) nil))))))

(defun route-a-verdict (pathname)
  "Does route A run PATHNAME's stylesheet? *WEFT* runs it over an empty
   document: (VALUES :REFUSES MESSAGE) for a static error (an XTSE, XPST or
   XPS code: what route A cannot compile), else (VALUES :RUNS NIL) — a
   dynamic error over the empty document says nothing of a real one;
   :UNKNOWN without *WEFT*."
  (if (null *weft*)
      (values :unknown nil)
      (let ((stub (merge-pathnames "stream-serve-stub.xml" (uiop:temporary-directory))))
        (with-open-file (o stub :direction :output :if-exists :supersede)
          (write-string "<empty/>" o))
        (multiple-value-bind (out err code)
            (uiop:run-program (list (namestring *weft*) "xslt" (namestring pathname) (namestring stub))
                              :output :string :error-output :string :ignore-error-status t)
          (declare (ignore out))
          (if (and (/= code 0) (cl-ppcre:scan "^(XTSE|XPST|XPS)" err))
              (values :refuses (string-trim '(#\Newline #\Return) err))
              (values :runs nil))))))

(defun report (pathname &key as-version)
  "PATHNAME's stylesheet compiled by CL and its streamability reported, a
   plist: :COMPILED (T, or the compile's error), :CHECK (the compiler's own
   check: :PASSED, its refusal's message, or NIL when the compile stopped
   before it), :DECLARED and :AS-IF (each a list of (MODE MATCH VERDICT
   REASON): the declared constructs, and every template rule as if every
   mode were streamable), and %TEXT-FACTS's :VERSION, :BEYOND-1.0 and
   :RESULT-DOCUMENTS. AS-VERSION, a string, compiles the principal module
   with its version attribute replaced by it — XSLT 3.0 §3.9 (backwards-compatible
   processing) makes every construct evaluated with XSLT 1.0 behaviour
   free-ranging, so a version
   \"1.0\" stylesheet streams nothing as written, and \"3.0\" asks what else
   would stop it (its modules keep their own versions)."
  (let* ((text (%file-text pathname))
         (source (if as-version
                     (nav:parse-xml (cl-ppcre:regex-replace
                                     "(<xsl:(?:stylesheet|transform)\\b[^>]*?\\bversion\\s*=\\s*[\"'])[^\"']*"
                                     text (format nil "\\{1}~a" as-version))
                                    :location (namestring pathname))
                     (pathname pathname)))
         (compiled t) check declared as-if)
    (let ((*capture* (lambda (state original)
                       (setf declared (%declared-verdicts state)
                             as-if (%as-if-verdicts state))
                       (handler-case (prog1 (funcall original state) (setf check :passed))
                         (error (c)
                           (setf check (princ-to-string c))
                           (error c))))))
      (handler-case (xslt:compile-stylesheet (if (pathnamep source) (nav:parse-xml source) source)
                                             :base-uri (namestring pathname))
        (serious-condition (c)
          (setf compiled (let ((m (princ-to-string c))) (subseq m 0 (min 300 (length m))))))))
    (list* :stylesheet (namestring pathname) :compiled compiled :check check
           :declared declared :as-if as-if
           (%text-facts text))))

(defun %attr (s)
  "S escaped for an XML attribute value in double quotes."
  (with-output-to-string (o)
    (loop for c across (princ-to-string s)
          do (case c
               (#\& (write-string "&amp;" o))
               (#\< (write-string "&lt;" o))
               (#\" (write-string "&quot;" o))
               (#\Newline (write-string "&#10;" o))
               (t (write-char c o))))))

(defun manifest-xml (pathname &key (href (file-namestring pathname)) fallback precompiled)
  "The MANIFEST of PATHNAME's stylesheet, served beside it (HREF its URL):
   REPORT's verdicts per mode and template rule with their reasons, the
   BURST record path, the xsl:result-document targets, the version and the
   elements beyond XSLT 1.0, route A's verdict; FALLBACK, a URL template
   (`{doc}' the source's name) where the server transforms for a client
   that cannot; PRECOMPILED, a plist (:href :bytes) of route A's compiled
   form. A string, the vocabulary urn:cl-xml-vocabularies:stylesheet-manifest
   (a prototype's: no schema)."
  (let* ((r (report pathname))
         (text (%file-text pathname)))
    (multiple-value-bind (records not-burst) (burst-records text)
      (multiple-value-bind (route-a refusal) (route-a-verdict pathname)
        (with-output-to-string (o)
          (format o "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<stylesheet-manifest xmlns=\"urn:cl-xml-vocabularies:stylesheet-manifest\" stylesheet=\"~a\" version=\"~a\">~%"
                  (%attr href) (%attr (or (getf r :version) "")))
          (format o "  <compiled ok=\"~:[no~;yes~]\"~@[ error=\"~a\"~]/>~%"
                  (eq (getf r :compiled) t)
                  (and (stringp (getf r :compiled)) (%attr (getf r :compiled))))
          (format o "  <streamability check=\"~a\">~%"
                  (case (getf r :check) (:passed "passed") ((nil) "not-reached") (t "refused")))
          (flet ((rows (label rows)
                   (dolist (row rows)
                     (destructuring-bind (mode match verdict reason) row
                       (format o "    <~a ~:[kind~;mode~]=\"~a\"~@[ match=\"~a\"~] verdict=\"~a\"~@[ reason=\"~a\"~]/>~%"
                               label match (%attr mode) (and match (%attr match))
                               (cond ((null match) (if (eq verdict :streamable) "passed" "refused"))
                                     ((eq verdict :streamable) "guaranteed-streamable")
                                     (t "not-streamable"))
                               (and reason (%attr reason)))))))
            (rows "declared" (getf r :declared))
            (rows "as-if" (getf r :as-if)))
          (format o "  </streamability>~%")
          (if records
              (format o "  <burst records=\"~a\"/>~%" (%attr records))
              (format o "  <burst refused=\"~a\"/>~%" (%attr not-burst)))
          (format o "  <result-documents>~%")
          (dolist (h (getf r :result-documents))
            (format o "    <target href=\"~a\"~:[~; page=\"yes\"~]/>~%" (%attr h) (eql 0 (position #\# h))))
          (format o "  </result-documents>~%")
          (format o "  <features xslt-version=\"~a\" beyond-xslt-1.0=\"~{~a~^ ~}\"/>~%"
                  (%attr (or (getf r :version) "")) (getf r :beyond-1.0))
          (format o "  <route-a runs=\"~a\"~@[ reason=\"~a\"~]/>~%"
                  (case route-a (:runs "yes") (:refuses "no") (t "unknown"))
                  (and refusal (%attr refusal)))
          (when precompiled
            (format o "  <precompiled href=\"~a\" bytes=\"~d\"/>~%"
                    (%attr (getf precompiled :href)) (getf precompiled :bytes)))
          (when fallback
            (format o "  <fallback href=\"~a\"/>~%" (%attr fallback)))
          (format o "</stylesheet-manifest>~%"))))))

(defvar *server* nil
  "(SOCKET THREAD) while SERVE answers, else NIL.")

(defun %head (stream status type &rest headers)
  "STATUS's line and the headers on STREAM, CRLF each; the body follows
   until the connection closes (no length is known for a body made as it
   is written)."
  (let ((crlf (coerce '(#\Return #\Newline) 'string)))
    (write-string (format nil "HTTP/1.1 ~a~aContent-Type: ~a~aCache-Control: no-store~aConnection: close~a~{~a~}~a"
                          status crlf type crlf crlf crlf
                          (loop for h in headers collect (concatenate 'string h crlf))
                          crlf)
                  stream)))

(defun %copy-octets (pathname stream)
  "PATHNAME's octets onto STREAM in 64 KB pieces."
  (with-open-file (in pathname :element-type '(unsigned-byte 8))
    (let ((buf (make-array 65536 :element-type '(unsigned-byte 8))))
      (loop for n = (read-sequence buf in)
            while (plusp n)
            do (write-sequence buf stream :end n)))))

(defun %handle (stream config)
  "One request on STREAM: its request line read, its headers skipped, the
   answer written. CONFIG: :SHEETS (an alist of NAME to (PATHNAME COMPILED
   MANIFEST-TEXT)), :DOCS (the sources' directory), :END (text written after
   a view, or NIL). The paths (SHEET a name of :SHEETS, the first by default):
     /server/manifest/SHEET.xml        the manifest
     /server/sheet/SHEET.xsl           the stylesheet, a Link header naming its manifest
     /server/sheet-pi/SHEET.xsl        the stylesheet, a processing instruction naming it
     /server/docs/DOC.xml?sheet=SHEET  a source, a Link header naming both
     /server/view/DOC.html?sheet=SHEET the FALLBACK: DOC.xml transformed by CL
                                       as a stream, the HTML written as it is made"
  (let* ((line (string-right-trim '(#\Return) (or (read-line stream nil) "")))
         (target (or (second (uiop:split-string line :separator " ")) ""))
         (q (position #\? target))
         (path (subseq target 0 q))
         (query-sheet (and q (cl-ppcre:register-groups-bind (n) ("[?&]sheet=([\\w-]+)" target) n)))
         (sheets (getf config :sheets)))
    (loop for h = (read-line stream nil "")
          until (string= (string-right-trim '(#\Return) h) ""))
    (flet ((named (pattern)
             (cl-ppcre:register-groups-bind (n) (pattern path) n))
           (link-manifest (name)
             (format nil "Link: </server/manifest/~a.xml>; rel=\"stylesheet-manifest\"" name)))
      (let* ((sheet-name (or (named "^/server/(?:manifest|sheet|sheet-pi)/([\\w-]+)\\.x[sm]l$")
                             query-sheet (car (first sheets))))
             (sheet (cdr (assoc sheet-name sheets :test #'string=)))
             (doc-name (or (named "^/server/docs/([\\w-]+)\\.xml$") (named "^/server/view/([\\w-]+)\\.html$")))
             (doc (and doc-name (probe-file (merge-pathnames (concatenate 'string doc-name ".xml")
                                                             (getf config :docs))))))
        (cond ((null sheet)
               (%head stream "404 Not Found" "text/plain")
               (write-string "no such stylesheet" stream))
              ((cl-ppcre:scan "^/server/manifest/" path)
               (%head stream "200 OK" "application/xml")
               (write-string (third sheet) stream))
              ((cl-ppcre:scan "^/server/sheet/" path)
               (%head stream "200 OK" "application/xml" (link-manifest sheet-name))
               (write-string (%file-text (first sheet)) stream))
              ((cl-ppcre:scan "^/server/sheet-pi/" path)
               (%head stream "200 OK" "application/xml")
               (write-string (cl-ppcre:regex-replace
                              "(<xsl:(?:stylesheet|transform)\\b)" (%file-text (first sheet))
                              (format nil "<?stylesheet-manifest href=\"/server/manifest/~a.xml\"?>\\1" sheet-name))
                             stream))
              ((and doc (cl-ppcre:scan "^/server/docs/" path))
               (%head stream "200 OK" "application/xml"
                      (format nil "Link: </server/sheet/~a.xsl>; rel=\"stylesheet\"; type=\"text/xsl\"" sheet-name)
                      (link-manifest sheet-name)
                      ;; the size a client weighs before it reads the body
                      (format nil "Content-Length: ~d"
                              (with-open-file (in doc :element-type '(unsigned-byte 8)) (file-length in))))
               (finish-output stream)
               (%copy-octets doc stream))
              ((and doc (cl-ppcre:scan "^/server/view/" path))
               (%head stream "200 OK" "text/html; charset=utf-8")
               (finish-output stream)
               (handler-case
                   (let ((sink (nav:make-octet-sink :out stream :method :html)))
                     (xslt:transform nil nil :compiled-stylesheet (second sheet)
                                             :streamed-source doc :result-sink sink)
                     (nav:octet-sink-finish sink))
                 (error (c)
                   (format stream "<p id=\"xslt-error\">~a</p>" (%attr c))))
               (when (getf config :end)
                 (write-string (getf config :end) stream)))
              (t
               (%head stream "404 Not Found" "text/plain")
               (write-string "not found" stream)))))))

(defun %serve-client (client config)
  "CLIENT's one request answered on a bivalent UTF-8 stream, then closed."
  (let ((stream (sb-bsd-sockets:socket-make-stream client :input t :output t :element-type :default
                                                          :external-format :utf-8 :buffering :full)))
    (unwind-protect
         (handler-case (%handle stream config)
           (error (c) (format *error-output* "~&stream-serve: ~a~%" c)))
      (ignore-errors (finish-output stream))
      (ignore-errors (sb-bsd-sockets:socket-close client)))))

(defun serve (&key (port 0) sheets docs end precompiled)
  "Answer on 127.0.0.1:PORT (0, any free port) until STOP, each connection
   in a thread of its own (%HANDLE's paths): each of SHEETS (pathnames,
   named by their names) compiled once and its manifest made once — its
   fallback the server's own view, PRECOMPILED an alist of name to
   MANIFEST-XML's plist — the sources in the directory DOCS, END written
   after each view. Returns the port."
  (let* ((config (list :docs docs :end end
                       :sheets (loop for p in sheets
                                     for name = (pathname-name p)
                                     collect (list* name p
                                                    (xslt:compile-stylesheet (nav:parse-xml (pathname p))
                                                                             :base-uri (namestring p))
                                                    (list (manifest-xml p :href (format nil "/server/sheet/~a.xsl" name)
                                                                          :fallback (format nil "/server/view/{doc}.html?sheet=~a" name)
                                                                          :precompiled (cdr (assoc name precompiled :test #'string=))))))))
         (socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
    (sb-bsd-sockets:socket-bind socket #(127 0 0 1) port)
    (sb-bsd-sockets:socket-listen socket 16)
    (setf *server*
          (list socket
                (sb-thread:make-thread
                 (lambda ()
                   (loop (let ((client (handler-case (sb-bsd-sockets:socket-accept socket)
                                         (error () (return)))))
                           (sb-thread:make-thread (lambda () (%serve-client client config))
                                                  :name "stream-serve client"))))
                 :name "stream-serve")))
    (nth-value 1 (sb-bsd-sockets:socket-name socket))))

(defun stop ()
  "SERVE's socket closed and its thread ended."
  (when *server*
    (destructuring-bind (socket thread) *server*
      (ignore-errors (sb-bsd-sockets:socket-close socket))
      (ignore-errors (sb-thread:join-thread thread :default nil :timeout 2)))
    (setf *server* nil)))

(defun %one-line (x &optional (limit 200))
  (let ((s (substitute #\Space #\Newline (substitute #\Space #\Tab (princ-to-string x)))))
    (subseq s 0 (min limit (length s)))))

(defun survey (list-file out-file &key as-version)
  "Each line of LIST-FILE — CORPUS TAB PATH — REPORTed, one line to
   OUT-FILE each: corpus; path; compiled (yes, or the error's start); the
   compiler's own check (passed, refused, or - when not reached); the
   report's DECLARED verdict (refused when any declared construct is, else
   passed); the AS-IF verdict (streams: every template rule; refused K/N;
   none: no template rule); the as-if refusals' distinct reasons, ` | '
   between. Written as it goes. AS-VERSION as REPORT's."
  (with-open-file (out out-file :direction :output :if-exists :supersede :external-format :utf-8)
    (with-open-file (in list-file :external-format :utf-8)
      (loop for line = (read-line in nil)
            while line
            do (destructuring-bind (&optional corpus path &rest more)
                   (uiop:split-string line :separator '(#\Tab))
                 (declare (ignore more))
                 (when (and path (probe-file path))
                   (let* ((r (handler-case (report path :as-version as-version)
                               (serious-condition (c)
                                 (list :compiled (format nil "REPORT FAILED: ~a" (%one-line c 120))))))
                          (as-if (getf r :as-if))
                          (refused (remove :streamable as-if :key #'third)))
                     (format out "~a~c~a~c~a~c~a~c~a~c~a~c~{~a~^ | ~}~%"
                             corpus #\Tab path #\Tab
                             (if (eq (getf r :compiled) t) "yes" (%one-line (getf r :compiled) 80)) #\Tab
                             (case (getf r :check) (:passed "passed") ((nil) "-") (t "refused")) #\Tab
                             (if (find :refused (getf r :declared) :key #'third) "refused" "passed") #\Tab
                             (cond ((null as-if) "none")
                                   ((null refused) "streams")
                                   (t (format nil "refused ~d/~d" (length refused) (length as-if))))
                             #\Tab
                             (remove-duplicates (mapcar (lambda (row) (%one-line (fourth row))) refused)
                                                :test #'string=))
                     (finish-output out)))))))
  out-file)

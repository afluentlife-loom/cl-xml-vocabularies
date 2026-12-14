;;;; tools/xmlconf.lisp — the W3C XML Conformance Test Suite as a measure of
;;;; this project's XML reader (the x86-64 Linux machine X11 queue, X0, 2026-10-15).
;;;;
;;;; THE SUITE. xmlts20130923 (data/corpora.sexp :XMLTS, a :URL corpus):
;;;; XML 1.0 2e-5e, XML 1.1 1e-2e, Namespaces in XML 1.0 1e-3e and 1.1 1e-2e.
;;;; Its catalog (xmlconf/xmlconf.xml, testcases.dtd) gives each TEST a TYPE,
;;;; and says what each means:
;;;;   "All parsers must accept "valid" testcases."
;;;;   "Nonvalidating parsers must also accept "invalid" testcases"
;;;;   "No parser should accept a "not-wf" testcase unless it's a
;;;;    nonvalidating parser and the test contains external entities that
;;;;    the parser doesn't read."
;;;;   "Parsers are not required to report "errors"."
;;;; and a valid test with an OUTPUT must also report its data in "Second
;;;; Canonical Form" (James Clark's Canonical XML plus NOTATION declarations;
;;;; xmltest/canonxml.html, sun/cxml.html). This reader is NON-VALIDATING and
;;;; namespace-aware, so: valid and invalid must be accepted, not-wf refused,
;;;; error either.
;;;;
;;;; APPLICABILITY, as the catalog states it: "Parsers should not run tests for
;;;; versions they do not support" (VERSION), likewise for EDITION, and
;;;; "Parsers should enable namespace processing except for tests marked with
;;;; NAMESPACE="no"" — this reader cannot disable it, so those are NOT RUN, and
;;;; counted. A test whose EDITION list lacks 5 is not run (the reader is 5th
;;;; edition). VERSION is a COLUMN, not a filter: the 1.1 tests are run and
;;;; reported apart, because claiming 1.1 is what this queue is for.
;;;;
;;;; THE ROUTES. Every case goes through the reader the engine's doors use,
;;;; SCAFFOLD-PARSE, by three inputs: a PATHNAME (fn:doc, xsl:source-document),
;;;; OCTETS with the file as location (fn:parse-xml's bytes, doc() over a
;;;; resource), and the STREAMED producer (OPEN-STREAM-DOCUMENT, streamable
;;;; xsl:source-document, in its own thread). Canonical output is taken from
;;;; the pathname route's events (the event protocol the scanner drives in the
;;;; same pass that builds the tree).
;;;;
;;;; THE CATALOG is read with cxml (cxml-stp), not with the reader under test:
;;;; the master catalog uses DTD attribute defaults on elements inside external
;;;; entities, which this reader refuses ("not modelled") — itself a row of
;;;; the measurement (CATALOG-READABLE-BY-SCAFFOLD).
;;;;
;;;; Usage, in an image with cl-xml-vocabularies/dom and cxml-stp loaded:
;;;;   (load "tools/xmlconf.lisp")
;;;;   (xmlconf:run :out #p"report.sexp")   ; one line per case + the table

(defpackage #:xmlconf
  (:use #:cl)
  (:export #:catalog #:run #:run-case #:canonical #:summary #:*root*))

(in-package #:xmlconf)

(defparameter *root* nil
  "The suite's xmlconf/ directory; NIL means the :XMLTS corpus's.")

(defun root ()
  (or *root*
      (merge-pathnames "xmlconf/"
                       (funcall (find-symbol "CORPUS-ROOT" "CORPUS-CACHE") :xmlts))))

;;; ── The catalog ────────────────────────────────────────────────────

(defparameter +xml-ns+ "http://www.w3.org/XML/1998/namespace")

(defun %attr (element name)
  (funcall (find-symbol "ATTRIBUTE-VALUE" "STP") element name))

(defun %test-base (element)
  "ELEMENT's xml:base chain, outermost first, as one relative path."
  (let ((parts '()))
    (loop for e = (funcall (find-symbol "PARENT" "STP") element)
            then (funcall (find-symbol "PARENT" "STP") e)
          while (and e (typep e (find-symbol "ELEMENT" "STP")))
          do (let ((b (funcall (find-symbol "ATTRIBUTE-VALUE" "STP") e "base" +xml-ns+)))
               (when b (push b parts))))
    (apply #'concatenate 'string parts)))

(defun puri-path (uri)
  "The local pathname of the file: URI string URI (cxml writes `file://+/…')."
  (let* ((s (string uri))
         (slash (position #\/ s :start (min (length s) (+ 2 (or (search "//" s) 0))))))
    (pathname (subseq s slash))))

(defun catalog ()
  "Every TEST of the master catalog as a plist: :ID :TYPE :VERSION :EDITION
   :ENTITIES :NAMESPACE :RECOMMENDATION :SECTIONS :PATH :OUTPUT (pathnames)."
  (let* ((master (merge-pathnames "xmlconf.xml" (root)))
         (doc (funcall (find-symbol "PARSE-FILE" "CXML") master
                       (funcall (find-symbol "MAKE-BUILDER" "STP"))))
         (tests '()))
    (funcall (find-symbol "MAP-RECURSIVELY" "STP")
             (lambda (x)
               (when (and (typep x (find-symbol "ELEMENT" "STP"))
                          (string= (funcall (find-symbol "LOCAL-NAME" "STP") x) "TEST"))
                 (let ((base (%test-base x))
                       (own (funcall (find-symbol "BASE-URI" "STP") x)))
                   ;; The catalog's xml:base, as written; where the release
                   ;; lacks that directory, the sub-catalog's own one. One
                   ;; master entry needs it: eduni-misc is given
                   ;; xml:base="eduni/namespaces/misc/", and its nine files
                   ;; ship in eduni/misc/ beside ht-bh.xml.
                   (flet ((path (rel)
                            (and rel
                                 (let ((as-written (merge-pathnames (concatenate 'string base rel) (root))))
                                   (if (or (probe-file as-written) (null own))
                                       as-written
                                       (merge-pathnames rel (puri-path own)))))))
                     (push (list :id (%attr x "ID") :type (%attr x "TYPE")
                                 :version (%attr x "VERSION") :edition (%attr x "EDITION")
                                 :entities (or (%attr x "ENTITIES") "none")
                                 :namespace (or (%attr x "NAMESPACE") "yes")
                                 :recommendation (or (%attr x "RECOMMENDATION") "XML1.0")
                                 :sections (%attr x "SECTIONS")
                                 :path (path (%attr x "URI")) :output (path (%attr x "OUTPUT")))
                           tests)))))
             doc)
    (nreverse tests)))

(defun catalog-readable-by-scaffold ()
  "NIL and the refusal, or T: can the reader under test read its own catalog?"
  (handler-case (progn (cl-xml-vocabularies/dom:parse-xml (merge-pathnames "xmlconf.xml" (root))) t)
    (error (e) (values nil (princ-to-string e)))))

;;; ── Applicability ──────────────────────────────────────────────────

(defun applicability (test)
  "NIL when TEST is run, else the reason it is not (a keyword)."
  (let ((edition (getf test :edition)))
    (cond ((string= (getf test :namespace) "no") :namespace-unaware-only)
          ((and edition (not (member "5" (uiop:split-string edition) :test #'string=)))
           :earlier-edition)
          ((not (probe-file (getf test :path))) :missing-file))))

(defun version-column (test)
  (let ((v (getf test :version)) (r (getf test :recommendation)))
    (cond ((or (and v (search "1.1" v)) (member r '("XML1.1" "NS1.1") :test #'string=)) :xml-1.1)
          (t :xml-1.0))))

;;; ── Canonical XML from the reader's events ─────────────────────────
;;; First Canonical Form (xmltest/canonxml.html):
;;;   element ::= Stag (Datachar | Pi | element)* Etag
;;;   Atts ::= (' ' Name '=' '"' Datachar* '"')*   — "in lexicographical
;;;     order (in Unicode bit order)"
;;;   Datachar ::= '&amp;' | '&lt;' | '&gt;' | '&quot;' | '&#9;'| '&#10;'|
;;;     '&#13;' | (Char - ('&' | '<' | '>' | '"' | #x9 | #xA | #xD))
;;; For XML 1.1 inputs (testcases.dtd): the output "start[s] with an XML
;;; declaration specifying the version number, and use[s] character
;;; references for all C0 and C1 controls".
;;; Namespace declarations are attributes in this form (it predates
;;; Namespaces); comments are not reported.

(defclass canon-handler ()
  ((out :initform (make-string-output-stream) :reader canon-out)
   (xml-1.1 :initarg :xml-1.1 :initform nil :reader canon-1.1)
   (depth :initform 0 :accessor canon-depth)))

(defun %escape (h string)
  (let ((s (canon-out h)))
    (loop for c across string
          for code = (char-code c)
          do (case c
               (#\& (write-string "&amp;" s)) (#\< (write-string "&lt;" s))
               (#\> (write-string "&gt;" s)) (#\" (write-string "&quot;" s))
               (t (cond ((and (canon-1.1 h) (or (<= 1 code #x1F) (<= #x7F code #x9F)))
                         (format s "&#~D;" code))
                        ((member code '(9 10 13)) (format s "&#~D;" code))
                        (t (write-char c s))))))))

(defun %qname (prefix local)
  (if (plusp (length (or prefix ""))) (concatenate 'string prefix ":" local) local))

(defmethod cl-xml-vocabularies/dom::xml-start-document ((h canon-handler)))
(defmethod cl-xml-vocabularies/dom::xml-end-document ((h canon-handler)))

(defmethod cl-xml-vocabularies/dom::xml-start-element ((h canon-handler) prefix local uri namespaces attributes
                                                       &optional symbol)
  (declare (ignore uri symbol))
  (let ((s (canon-out h))
        (atts (append (mapcar (lambda (n)
                                (cons (if (plusp (length (or (car n) "")))
                                          (concatenate 'string "xmlns:" (car n))
                                          "xmlns")
                                      (or (cdr n) "")))
                              namespaces)
                      (mapcar (lambda (a) (cons (%qname (first a) (second a)) (or (fourth a) "")))
                              attributes))))
    (incf (canon-depth h))
    (write-char #\< s) (write-string (%qname prefix local) s)
    (dolist (a (sort atts #'string< :key #'car))
      (write-char #\Space s) (write-string (car a) s) (write-string "=\"" s)
      (%escape h (cdr a)) (write-char #\" s))
    (write-char #\> s)))

(defmethod cl-xml-vocabularies/dom::xml-end-element ((h canon-handler) prefix local uri &optional symbol)
  (declare (ignore uri symbol))
  (decf (canon-depth h))
  (format (canon-out h) "</~A>" (%qname prefix local)))

(defmethod cl-xml-vocabularies/dom::xml-text ((h canon-handler) string)
  (%escape h string))

(defmethod cl-xml-vocabularies/dom::xml-comment ((h canon-handler) string)
  (declare (ignore string)))

(defmethod cl-xml-vocabularies/dom::xml-processing-instruction ((h canon-handler) target data)
  ;; Pi ::= '<?' Name ' ' (((Char - S) Char*)? ...) '?>'
  (format (canon-out h) "<?~A ~A?>" target (or data "")))

(defun canonical (path &key xml-1.1)
  "PATH read by SCAFFOLD-PARSE, its events in First Canonical Form."
  (let ((h (make-instance 'canon-handler :xml-1.1 xml-1.1)))
    (when xml-1.1 (write-string "<?xml version=\"1.1\"?>" (canon-out h)))
    (cl-xml-vocabularies/dom:scaffold-parse (pathname path) :handler h)
    (get-output-stream-string (canon-out h))))

(defun %file-string (path)
  (with-open-file (in path :external-format :utf-8 :element-type 'character)
    (let* ((s (make-string (file-length in))) (n (read-sequence s in)))
      (subseq s 0 n))))

(defun %expected (path)
  "(values FIRST-FORM NOTATIONS-P): the OUTPUT file without its Second-Form
   DOCTYPE (notation declarations), and whether it had one. The event
   protocol carries no notations; their absence is a row of its own."
  ;; DTD2 normally leads, but a document-level PI before the DOCTYPE is
  ;; reported before it (ibm28v02's expected output): search, not prefix.
  (let* ((text (%file-string path))
         (open (search "<!DOCTYPE" text))
         (close (and open (search (format nil "]>~%") text :start2 open))))
    (if close
        (values (concatenate 'string (subseq text 0 open) (subseq text (+ close 3))) t)
        (values text nil))))

;;; ── One case ───────────────────────────────────────────────────────

(defun %short (message)
  "MESSAGE without its byte position and path, for grouping by cause."
  (let* ((m (princ-to-string message))
         (at (search " at byte " m)))
    (subseq m 0 (min (length m) (or at (length m)) 200))))

(defmacro %within ((seconds) &body body)
  `(handler-case (sb-sys:with-deadline (:seconds ,seconds) ,@body)
     (sb-sys:deadline-timeout () (error "TIMEOUT after ~D s" ,seconds))))

(defun %read-route (route path)
  "Read PATH by ROUTE; T, or signal what the reader signals."
  (ecase route
    (:file (cl-xml-vocabularies/dom:scaffold-parse (pathname path)))
    (:octets (let ((octets (with-open-file (in path :element-type '(unsigned-byte 8))
                             (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
                               (read-sequence v in) v))))
               (cl-xml-vocabularies/dom:scaffold-parse octets :location (namestring path))))
    (:stream (let ((doc (cl-xml-vocabularies/dom:open-stream-document (pathname path))))
               (unwind-protect (cl-xml-vocabularies/dom:stream-string-value doc)
                 (cl-xml-vocabularies/dom:close-stream-document doc)))))
  t)

(defun run-case (test &key (routes '(:file :octets :stream)))
  "TEST judged: a plist (:id :column :type :verdict :routes ((route accepted-p detail)…)
   :output (nil | :match | :mismatch | :notations-only) …)."
  (let ((why (applicability test)))
    (when why
      (return-from run-case (list :id (getf test :id) :column (version-column test)
                                  :type (getf test :type) :verdict :not-run :why why))))
  (let* ((type (getf test :type))
         (results (mapcar (lambda (route)
                            (handler-case (progn (%within (20) (%read-route route (getf test :path)))
                                                 (list route t nil))
                              (error (e) (list route nil (%short e)))))
                          routes))
         (accepted (mapcar #'second results))
         (output (when (and (getf test :output) (first accepted) (probe-file (getf test :output)))
                   (multiple-value-bind (expected notations) (%expected (getf test :output))
                     (let ((got (handler-case (%within (20) (canonical (getf test :path)
                                                                      :xml-1.1 (and (> (length expected) 20)
                                                                                    (search "version=\"1.1\"" expected :end2 (min 25 (length expected))))))
                                  (error (e) (format nil "ERROR ~a" (%short e))))))
                       (cond ((string= got expected) (if notations :notations-only :match))
                             (t (list :mismatch got expected)))))))
         (agree (or (every #'identity accepted) (notany #'identity accepted)))
         (verdict
           (cond ((not agree) :routes-disagree)
                 ((string= type "error") :pass)
                 ((member type '("valid" "invalid") :test #'string=)
                  (cond ((not (first accepted)) :false-reject)
                        ((consp output) :output-mismatch)
                        (t :pass)))
                 ((string= type "not-wf") (if (first accepted) :false-accept :pass)))))
    (list :id (getf test :id) :column (version-column test) :type type :verdict verdict
          :sections (getf test :sections) :entities (getf test :entities)
          :routes results :output output :path (namestring (getf test :path)))))

;;; ── The whole suite ────────────────────────────────────────────────

(defun summary (results)
  "Counts by (column type verdict), sorted."
  (let ((h (make-hash-table :test 'equal)))
    (dolist (r results)
      (incf (gethash (list (getf r :column) (getf r :type) (getf r :verdict)) h 0)))
    (sort (loop for k being the hash-keys of h using (hash-value v) collect (cons k v))
          #'string< :key (lambda (x) (format nil "~{~a~^ ~}" (car x))))))

(defun validating-verdict (test)
  "TEST judged by a VALIDATING reader (DOM:DTD-INVALIDITY over the file):
   the catalog's own rule — `All parsers must accept \"valid\" testcases'
   and a validating one rejects \"invalid\" ones — where the non-validating
   column passes an invalid case by accepting it. :PASS, or what went
   wrong: :FALSE-INVALID (a valid case judged invalid), :MISSED (an invalid
   case judged valid), :REFUSED (a valid or invalid case not read at all),
   :FALSE-ACCEPT (a not-wf case read). NIL when TEST is not run
   (APPLICABILITY). DTD validation V4, 2026-10-18."
  (unless (applicability test)
    (let* ((type (getf test :type))
           (why (handler-case (list :read (cl-xml-vocabularies/dom:dtd-invalidity (pathname (getf test :path))))
                  (error (e) (list :refused (%short e))))))
      (cond ((string= type "error") :pass)
            ((string= type "not-wf") (if (eq (first why) :refused) :pass :false-accept))
            ((eq (first why) :refused) :refused)
            ((string= type "valid") (if (second why) :false-invalid :pass))
            (t (if (second why) :pass :missed))))))

(defun run (&key out (routes '(:file :octets :stream)) (stream *standard-output*) validating)
  "Every applicable test of the catalog through ROUTES. Prints one `XC'
   line per case and the summary; with OUT, writes the result plists.

   VALIDATING adds the VALIDATING column (VALIDATING-VERDICT): one `XCV'
   line per case judged, its summary as `XCVSUM' rows, and :VALIDATING in
   each result plist. Without it, the output is what it was before the
   column existed.

   The suite's documents are this harness's own, and a third of them are
   ABOUT external entities and subsets: it GRANTS the parse trust,
   DOM:*TRUST-EXTERNAL* T, for the run (the engine's default is NIL:
   decision of 2026-11-21, internal record of 2026-11-21)."
  (let* ((cl-xml-vocabularies/dom:*trust-external* t)
         (tests (catalog))
         (results (mapcar (lambda (test)
                            (let ((r (run-case test :routes routes)))
                              (if validating
                                  (append r (list :validating (validating-verdict test)))
                                  r)))
                          tests)))
    (dolist (r results)
      (format stream "~&XC ~a | ~(~a~) | ~a | ~(~a~)~@[ | ~a~]~%"
              (getf r :id) (getf r :column) (getf r :type) (getf r :verdict)
              (let ((bad (find-if-not #'second (getf r :routes))))
                (or (and bad (third bad)) (getf r :why)))))
    (format stream "~&XCCATALOG ~a~%" (multiple-value-list (catalog-readable-by-scaffold)))
    (dolist (row (summary results))
      (format stream "~&XCSUM ~{~(~a~)~^ ~} ~d~%" (car row) (cdr row)))
    (when validating
      (dolist (r results)
        (when (getf r :validating)
          (format stream "~&XCV ~a | ~(~a~) | ~a | ~(~a~)~%"
                  (getf r :id) (getf r :column) (getf r :type) (getf r :validating))))
      (dolist (row (summary (loop for r in results
                                  when (getf r :validating)
                                    collect (list :column (getf r :column) :type (getf r :type)
                                                  :verdict (getf r :validating)))))
        (format stream "~&XCVSUM ~{~(~a~)~^ ~} ~d~%" (car row) (cdr row))))
    (when out
      (with-open-file (o out :direction :output :if-exists :supersede :external-format :utf-8)
        (let ((*print-readably* nil) (*print-pretty* nil))
          (dolist (r results) (prin1 r o) (terpri o)))))
    results))

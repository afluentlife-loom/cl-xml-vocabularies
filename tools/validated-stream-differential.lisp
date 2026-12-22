;;;; tools/validated-stream-differential.lisp — streamed validation against the tree's, as a stylesheet sees it
;;;;
;;;; FV of docs/backlog/full-streaming.xhtml (intel-fs, 2026-10-21). Every
;;;; run is made twice: on the STREAM route (XSLT::*STREAM-EXECUTION* T — a
;;;; streamable xsl:source-document read as a stream, a validated one through
;;;; the validating tap ahead of the body) and on the TREE route (NIL — the
;;;; document parsed, validated as a tree, then read). What the stylesheet
;;;; observes is compared: the result, printed canonically with every node's
;;;; TYPE ANNOTATION (CANON), or, when the run raises, the error CODE and the
;;;; NODE the error names. Four legs:
;;;;
;;;;   :CENSUS  every case test/streaming-census.sexp books as attaching an
;;;;            XSD tap to a stream, run through the XSLT 3.0 driver's own
;;;;            invocation (RUN-SINGLE-TEST-CASE, XSLT:TRANSFORM captured);
;;;;   :XSD     every (schemas, source) pair an environment of the XSLT 3.0
;;;;            catalogue declares, streamed with validation="strict" by a
;;;;            generated stylesheet whose streamable mode prints each
;;;;            element's name, the built-in types it is an instance of, and
;;;;            each attribute's name, value and types — and two generated
;;;;            mutants of each source (an unexpected first child; the first
;;;;            leaf's text replaced), so invalid documents are compared too;
;;;;   :PRINCIPAL the same pairs and mutants, each source the PRINCIPAL
;;;;            source of a streamable mode (XSLT:TRANSFORM's STREAMED-SOURCE
;;;;            with STREAMED-SOURCE-VALIDATION :strict; GV, 2026-10-21);
;;;;   :DTD     every applicable xmlconf `valid' document, streamed by a
;;;;            generated stylesheet printing names, attributes (DTD defaults
;;;;            included) and text.
;;;;
;;;; THE CONTROL: one stream frame broken — the provisional annotation of one
;;;; element dropped at XSD::%NOTE-PROVISIONAL-ANNOTATION — must make the :XSD
;;;; and :PRINCIPAL legs disagree, or their zero is no evidence.
;;;;
;;;;   (asdf:load-system "cl-xml-vocabularies/xquery")
;;;;   (ql:quickload "cl-xml-vocabularies/test" :silent t)
;;;;   (load "tools/corpus-cache.lisp") (load "tools/xmlconf.lisp")
;;;;   (load "test/streaming-census.lisp")
;;;;   (load "tools/validated-stream-differential.lisp")
;;;;   (validated-stream-differential:check :verbose t)   ; (values PASS FAIL)

(defpackage #:validated-stream-differential
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom) (#:xslt #:cl-xml-vocabularies/xslt)
                    (#:test #:cl-xml-vocabularies/test))
  (:export #:run #:check #:canon))

(in-package #:validated-stream-differential)

;;; ------------------------------------------------------------------
;;; What a run answers
;;; ------------------------------------------------------------------

(defun %canon (x s)
  (cond ((null x))
        ((consp x) (dolist (i x) (%canon i s)))
        ((nav:node-p x)
         (case (nav:node-type x)
           (:document (dolist (k (nav:child-nodes x)) (%canon k s)))
           (:element
            (format s "<~a~@[ ~s~]" (nav:qualified-name x) (nav:type-annotation x))
            (dolist (a (sort (copy-list (nav:attributes x)) #'string< :key #'nav:qualified-name))
              (format s " ~a=~s~@[:~s~]" (nav:qualified-name a) (nav:string-value a) (nav:type-annotation a)))
            (format s ">")
            (dolist (k (nav:child-nodes x)) (%canon k s))
            (format s "</>"))
           (:text (write-string (nav:string-value x) s))
           (t (format s "{~(~a~) ~s}" (nav:node-type x) (nav:string-value x)))))
        (t (format s "[~a]" x))))

(defun canon (x)
  "X — a result tree, node, or sequence — printed with every node's type
   annotation, attributes sorted: what a stylesheet's output shows of what
   it observed."
  (let ((*print-pretty* nil))
    (with-output-to-string (s) (%canon x s))))

(defun %error-code (message)
  (multiple-value-bind (s e) (cl-ppcre:scan "\\b[A-Z]{4}[0-9]{4}\\b" message)
    (and s (subseq message s e))))

(defun %error-node (message)
  "The node a validation error names, with what is wrong there: the first
   line of MESSAGE that opens with a path, `/doc/n: … not a valid …'
   (the shared violation record's spelling on both routes), trimmed; or
   NIL. The whole line, because the path carries no position — `/doc/n'
   is either n — and the value it quotes tells them apart."
  (multiple-value-bind (s e) (cl-ppcre:scan "(?m)^\\s*/[^\\s:]*:.*$" message)
    (and s (string-trim " " (subseq message s e)))))

(defun outcome (thunk)
  "(:VALUE CANON) or (:ERROR CODE NODE) of THUNK."
  (handler-case (list :value (canon (funcall thunk)))
    (error (e)
      (let ((m (princ-to-string e)))
        (list :error (%error-code m) (%error-node m))))))

(defvar *taps* 0 "XSD taps attached to a stream during the current leg.")

(defun %counting-taps (thunk)
  (sb-int:encapsulate 'cl-xml-vocabularies/xsd::xsd-tap-attach 'vsd
                      (lambda (f &rest args) (incf *taps*) (apply f args)))
  (unwind-protect (funcall thunk)
    (sb-int:unencapsulate 'cl-xml-vocabularies/xsd::xsd-tap-attach 'vsd)))

(defun both-routes (thunk)
  "(values STREAM TREE TAPS) — THUNK's OUTCOME on each route, and TAPS,
   (STREAM-ROUTE TREE-ROUTE), the XSD taps each attached to a stream: the
   evidence that the stream route validated on the stream and the tree
   route did not."
  (let ((n 0))
    (sb-int:encapsulate 'cl-xml-vocabularies/xsd::xsd-tap-attach 'vsd-route
                        (lambda (f &rest args) (incf n) (apply f args)))
    (unwind-protect
         (let* ((s (let ((xslt::*stream-execution* t)) (outcome thunk)))
                (stream-taps (shiftf n 0))
                (tr (let ((xslt::*stream-execution* nil)) (outcome thunk))))
           (values s tr (list stream-taps n)))
      (sb-int:unencapsulate 'cl-xml-vocabularies/xsd::xsd-tap-attach 'vsd-route))))

;;; ------------------------------------------------------------------
;;; Leg :CENSUS — the cases that validate on the stream
;;; ------------------------------------------------------------------

(defun %census-names ()
  (loop for row in (getf (test::read-streaming-census) :cases)
        when (plusp (getf (cdr row) :xsd-stream 0)) collect (first row)))

(defun %case-run (root tc dir)
  "(VERDICT RESULT): the case run by the driver, RESULT the last full
   transform's (XSLT:TRANSFORM captured; the static-only compile skipped)."
  (let ((result nil))
    (sb-int:encapsulate 'xslt:transform 'vsd
                        (lambda (f &rest args)
                          (let ((v (multiple-value-list (apply f args))))
                            (unless (getf (cddr args) :static-only) (setf result (first v)))
                            (values-list v))))
    (unwind-protect (list (test::run-single-test-case root tc dir) result)
      (sb-int:unencapsulate 'xslt:transform 'vsd))))

(defun leg-census (report)
  (let ((names (%census-names)))
    (loop for (set path root cases) in (test::streaming-census-sets)
          do (let ((dir (make-pathname :defaults path :name nil :type nil))
                   (heddle:*regex-dialect* (test::test-set-regex-dialect root))
                   (test::*current-test-set-name* set)
                   (test::*greedy-tally* (cons 0 0)))
               (dolist (tc cases)
                 (when (member (test::attr tc "name") names :test #'string=)
                   (let ((*standard-output* (make-broadcast-stream)))
                     (multiple-value-bind (s tr)
                         (both-routes (lambda () (%case-run root tc dir)))
                       (funcall report :census (test::attr tc "name") s tr)))))))))

;;; ------------------------------------------------------------------
;;; Leg :XSD — generated stylesheets over the catalogue's schema/source pairs
;;; ------------------------------------------------------------------

(defparameter +builtin-types+
  '("untyped" "anyType" "anySimpleType" "string" "normalizedString" "token" "NMTOKEN" "Name"
    "NCName" "ID" "IDREF" "anyURI" "QName" "boolean" "decimal" "integer" "nonNegativeInteger"
    "positiveInteger" "int" "long" "short" "double" "float" "date" "dateTime" "time" "duration"
    "hexBinary" "base64Binary" "untypedAtomic")
  "The built-in types a generated stylesheet asks each node about.")

(defun %type-probe (kind)
  "An XPath expression listing the built-in types the context node of
   KIND (element or attribute) is an instance of — its annotation as a
   stylesheet sees it, motionless (XSLT 3.0 §19.8.8.12)."
  (format nil "string-join((~{~a~^, ~}~:[~;, if (nilled(.)) then 'nilled' else ()~]), ',')"
          (loop for ty in +builtin-types+
                unless (and (string= kind "attribute") (member ty '("untyped" "anyType") :test #'string=))
                  collect (format nil "if (. instance of ~a(*, xs:~a)) then '~a' else ()" kind ty ty))
          (string= kind "element")))

(defun %observer (imports validation entry)
  "The observing stylesheet: IMPORTS, the streamable mode `o' that prints
   each element's name, the built-in types it is an instance of (with
   VALIDATION), and its attributes' names, values (and types), text as it
   is; ENTRY, the templates and declarations that reach it."
  (format nil "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'
    xmlns:xs='http://www.w3.org/2001/XMLSchema' xmlns:f='urn:intel-fs-fsv' exclude-result-prefixes='f'>
  ~{~a~}
  <xsl:mode name='o' streamable='yes'/>
  ~a
  <xsl:template match='*' mode='o'>
    <e n='{name()}'~@[ t=\"{~a}\"~] a=\"{string-join(@* ! (name() || '=' || string(.)~@[ || ':' || ~a~]), ' ')}\"><xsl:apply-templates mode='o'/></e>
  </xsl:template>
  <xsl:template match='text()' mode='o'><x><xsl:value-of select='.'/></x></xsl:template>
</xsl:stylesheet>"
          imports entry
          (and validation (%type-probe "element"))
          (and validation (%type-probe "attribute"))))

(defun %observing-stylesheet (href imports validation &optional nested)
  "A stylesheet streaming HREF (VALIDATION, or none) through
   xsl:source-document into the observing mode (%OBSERVER). NESTED puts the
   xsl:source-document inside a stylesheet function the initial template
   calls."
  (let ((sd (format nil "<xsl:source-document streamable='yes'~@[ validation='~a'~] href='~a'><xsl:apply-templates mode='o'/></xsl:source-document>"
                    validation href)))
    (%observer imports validation
               (format nil "<xsl:function name='f:read'>~a</xsl:function>
  <xsl:template name='main'><r>~a</r></xsl:template>"
                       sd (if nested "<xsl:sequence select='f:read()'/>" sd)))))

(defun %principal-observing-stylesheet (imports validation)
  "The observing stylesheet whose input is the PRINCIPAL source (GV,
   2026-10-21): an unnamed streamable mode whose `/' template applies the
   observing mode — the source arrives as XSLT:TRANSFORM's STREAMED-SOURCE,
   validated by the engine on the stream (XSLT 3.0 §2.12 Streamed
   Validation) or, on the tree route, as a tree."
  (%observer imports validation
             "<xsl:mode streamable='yes'/>
  <xsl:template match='/'><r><xsl:apply-templates mode='o'/></r></xsl:template>"))

(defun %file-uri (path) (cl-xml-vocabularies/fn::path-to-file-uri (namestring path)))

(defun %target-namespace (schema)
  (ignore-errors
   (let ((v (test::attr (nav:document-element (nav:parse-file-with-base-uri schema))
                        "targetNamespace")))
     (and v (plusp (length v)) v))))

(defun %imports (schemas)
  (loop for s in schemas
        collect (format nil "<xsl:import-schema~@[ namespace='~a'~] schema-location='~a'/>"
                        (%target-namespace s) (%file-uri s))))

(defun %schema-pairs ()
  "Every distinct (SCHEMAS SOURCE) an environment of the XSLT 3.0
   catalogue declares: its <schema file=…> and each <source file=…>."
  (let ((seen (make-hash-table :test 'equal)) (pairs '()))
    (dolist (entry (test::parse-catalog))
      (let* ((path (cdr entry))
             (dir (make-pathname :defaults path :name nil :type nil))
             (root (nav:document-element (test::parse-xml-file path))))
        (dolist (env (test::find-children root "environment"))
          (let ((schemas (loop for s in (test::find-children env "schema")
                               for f = (test::attr s "file")
                               when f collect (merge-pathnames f dir))))
            (when schemas
              (dolist (src (test::find-children env "source"))
                (let ((f (test::attr src "file")))
                  (when f
                    (let* ((source (merge-pathnames f dir))
                           (key (format nil "~{~a~^|~}>~a" (mapcar #'namestring schemas) (namestring source))))
                      (when (and (probe-file source) (every #'probe-file schemas)
                                 (not (gethash key seen)))
                        (setf (gethash key seen) t)
                        (push (list schemas source) pairs)))))))))))
    (nreverse pairs)))

(defun %mutants (source dir)
  "Two generated invalid variants of SOURCE written under DIR: an
   unexpected first child of the document element; the first leaf's text
   replaced. Each (LABEL PATH), the ones the text admits."
  (let* ((text (uiop:read-file-string source))
         (out '()))
    (flet ((emit (label new)
             (let ((p (merge-pathnames (format nil "vsd-~a-~a.xml" (pathname-name source) label) dir)))
               (with-open-file (o p :direction :output :if-exists :supersede :external-format :utf-8)
                 (write-string new o))
               (push (list label p) out))))
      ;; the document element's start tag: the first `<' opening an element
      (multiple-value-bind (s e) (cl-ppcre:scan "<[A-Za-z_](?:[^>]*[^/>])?>" text)
        (declare (ignore s))
        (when e (emit "child" (concatenate 'string (subseq text 0 e) "<zz-intel-fs-unexpected/>" (subseq text e)))))
      (multiple-value-bind (s e rs re) (cl-ppcre:scan ">([^<>\\s][^<>]*)</" text)
        (declare (ignore s e))
        (when rs
          (emit "text" (concatenate 'string (subseq text 0 (aref rs 0)) "@@intel-fs@@"
                                    (subseq text (aref re 0)))))))
    (nreverse out)))

(defun %transform-thunk (stylesheet)
  (lambda ()
    (xslt:transform (nav:parse-xml stylesheet) nil :initial-template "main" :build-tree :yes)))

(defun %principal-thunk (stylesheet source validation)
  "STYLESHEET run with SOURCE (a pathname) as its streamed principal source,
   VALIDATION (:strict / :lax) its validation (XSLT:TRANSFORM's
   STREAMED-SOURCE-VALIDATION; GV, 2026-10-21)."
  (lambda ()
    (xslt:transform (nav:parse-xml stylesheet) nil :streamed-source source
                    :streamed-source-validation validation :build-tree :yes)))

(defparameter +max-source-bytes+ 1000000
  "A source above this is named and not run by the generated legs (LEG-XSD).")

(defvar *progress* nil
  "When a stream, each :XSD and :DTD run's name is written to it before
   the run — the way to find the run a heap exhaustion stopped.")

(defun %leg-pairs (report leg thunk-of &key limit)
  "LEG's runs over the catalogue's schema/source pairs (%SCHEMA-PAIRS) and
   their mutants (%MUTANTS), each run's thunk (FUNCALL THUNK-OF PATH
   IMPORTS) taken on both routes."
  (let ((dir (uiop:temporary-directory)) (n 0))
    (dolist (pair (%schema-pairs))
      (destructuring-bind (schemas source) pair
        (when (and limit (>= n limit)) (return))
        (incf n)
        (if (> (with-open-file (s source) (file-length s)) +max-source-bytes+)
            ;; the observing stylesheet prints every node, and CANON
            ;; prints that again: a 5 MB source (strm/docs/big-
            ;; transactions.xml) asked 2 GB of the heap. Named, not run:
            ;; its streaming is the census's, its memory
            ;; tools/streaming-memory.lisp's.
            (funcall report leg (format nil "~a (over ~:d bytes)"
                                        (enough-namestring source test::*xslt30-root*) +max-source-bytes+)
                     '(:skipped) '(:skipped))
            (let ((imports (%imports schemas)))
              (dolist (variant (cons (list "as-is" source) (%mutants source dir)))
                (destructuring-bind (label path) variant
                  (when *progress* (format *progress* "~&VSD-AT ~(~a~) ~a ~a~%" leg source label) (finish-output *progress*))
                  (multiple-value-bind (s tr)
                      (both-routes (funcall thunk-of path imports))
                    (funcall report leg (format nil "~a ~a" (enough-namestring source test::*xslt30-root*) label)
                             s tr))
                  (unless (eq path source) (ignore-errors (delete-file path)))))))))))

(defun leg-xsd (report &key limit)
  "Each pair streamed by xsl:source-document validation=\"strict\"."
  (%leg-pairs report :xsd
              (lambda (path imports)
                (%transform-thunk (%observing-stylesheet (%file-uri path) imports "strict")))
              :limit limit))

(defun leg-principal (report &key limit)
  "Each pair's source as the PRINCIPAL source, validated strictly (GV,
   2026-10-21): the stream route through the engine's principal door and
   its validating tap, the tree route through its tree validation."
  (%leg-pairs report :principal
              (lambda (path imports)
                (%principal-thunk (%principal-observing-stylesheet imports "strict") path :strict))
              :limit limit))

;;; ------------------------------------------------------------------
;;; Leg :DTD — xmlconf's valid documents
;;; ------------------------------------------------------------------

(defun leg-dtd (report &key limit)
  (let ((n 0))
    (dolist (tc (funcall (find-symbol "CATALOG" "XMLCONF")))
      (when (and (equal (getf tc :type) "valid")
                 (null (funcall (find-symbol "APPLICABILITY" "XMLCONF") tc))
                 (or (null limit) (< n limit)))
        (incf n)
        (multiple-value-bind (s tr)
            (both-routes (%transform-thunk (%observing-stylesheet (%file-uri (getf tc :path)) nil nil)))
          (funcall report :dtd (getf tc :id) s tr))))))

;;; ------------------------------------------------------------------
;;; The run, the control, the gate
;;; ------------------------------------------------------------------

(defun %classify (s tr)
  (cond ((eq (first s) :skipped) :skipped)
        ((equal s tr) (if (eq (first s) :error) :agree-error :agree))
        ((and (eq (first s) :error) (eq (first tr) :error) (equal (second s) (second tr)))
         :disagree-node)
        ((and (eq (first s) :error) (eq (first tr) :error)) :disagree-code)
        ((or (eq (first s) :error) (eq (first tr) :error)) :disagree-verdict)
        (t :disagree-value)))

(defun run (&key (stream *standard-output*) (legs '(:census :xsd :principal :dtd)) limit)
  "Every leg's runs on both routes, compared. Prints a VSD line per leg and
   class, and each disagreement; returns (values DISAGREEMENTS COUNTS
   TAPS), COUNTS ((leg class n) …), TAPS the XSD taps the stream routes
   attached."
  (let ((counts (make-hash-table :test 'equal)) (disagreements 0) (*taps* 0))
    (flet ((report (leg name s tr)
             (let ((class (%classify s tr)))
               (incf (gethash (list leg class) counts 0))
               (when (eq class :skipped)
                 (format stream "~&VSD-SKIPPED ~(~a~) ~a~%" leg name))
               (unless (member class '(:agree :agree-error :skipped))
                 (incf disagreements)
                 (format stream "~&VSD-DISAGREE ~(~a~) ~a ~(~a~)~%  stream ~s~%  tree   ~s~%"
                         leg name class
                         (subseq (princ-to-string s) 0 (min 400 (length (princ-to-string s))))
                         (subseq (princ-to-string tr) 0 (min 400 (length (princ-to-string tr)))))))))
      (%counting-taps
       (lambda ()
         (when (member :census legs) (leg-census #'report))
         (when (member :xsd legs) (leg-xsd #'report :limit limit))
         (when (member :principal legs) (leg-principal #'report :limit limit))
         (when (member :dtd legs) (leg-dtd #'report :limit limit)))))
    (let ((rows (sort (loop for k being the hash-keys of counts using (hash-value v) collect (list k v))
                      #'string< :key (lambda (r) (format nil "~s" (car r))))))
      (dolist (r rows) (format stream "~&VSD ~{~(~a~)~^ ~} ~d~%" (first r) (second r)))
      (format stream "~&VSD-TOTAL disagreements ~d, stream-route XSD taps ~d~%" disagreements *taps*)
      (values disagreements (mapcar (lambda (r) (append (first r) (list (second r)))) rows) *taps*))))

(defun control (&key (stream *standard-output*) (limit 12) (leg :xsd))
  "LEG (:XSD or :PRINCIPAL) over its first LIMIT pairs with one stream
   frame broken: the third provisional annotation of each run dropped.
   Returns the disagreements it shows (must be above 0)."
  (let ((n 0))
    (sb-int:encapsulate 'cl-xml-vocabularies/xsd::%note-provisional-annotation 'vsd-control
                        (lambda (f node type)
                          (if (and (cl-xml-vocabularies/dom:stream-node-p node) (= (incf n) 3))
                              nil
                              (funcall f node type))))
    (unwind-protect
         (let ((d 0))
           (funcall (ecase leg (:xsd #'leg-xsd) (:principal #'leg-principal))
                    (lambda (leg name s tr)
                      (declare (ignore leg name))
                      (setf n 0)
                      (unless (member (%classify s tr) '(:agree :agree-error)) (incf d)))
                    :limit limit)
           (format stream "~&VSD-CONTROL ~(~a~): one stream frame's annotation dropped: ~d disagreement~:p (must be above 0)~%" leg d)
           d)
      (sb-int:unencapsulate 'cl-xml-vocabularies/xsd::%note-provisional-annotation 'vsd-control))))

(defun check (&key verbose)
  "The gate suite: the CONTROL must disagree; then 0 disagreements over
   every leg, and the stream routes must have attached XSD taps (a stream
   route that never validated would agree with the tree by default).
   (values PASS FAIL). The XSLT 3.0 catalogue's schemas and sources and
   xmlconf's documents are this harness's own: it grants the parse trust
   (DOM:*TRUST-EXTERNAL* NIL by default since decision of 2026-11-21, internal record of 2026-11-21)."
  (format t "~&--- validated-stream differential (FV) ---~%")
  (let ((cl-xml-vocabularies/dom:*trust-external* t)
        (pass 0) (fail 0)
        (out (if verbose *standard-output* (make-broadcast-stream))))
    (flet ((cell (ok label)
             (if ok (incf pass) (incf fail))
             (format t "  ~:[FAIL~;ok  ~] ~a~%" ok label)))
      (dolist (leg '(:xsd :principal))
        (let ((c (control :stream out :leg leg)))
          (cell (plusp c) (format nil "CONTROL ~(~a~): one broken stream frame shows ~d disagreement~:p" leg c))))
      (multiple-value-bind (d counts taps) (run :stream *standard-output*)
        (format t "  ~s~%" counts)
        (cell (zerop d) (format nil "0 disagreements, stream route against tree route (~d)" d))
        (cell (plusp taps) (format nil "the stream routes attached ~d XSD taps" taps))))
    (format t "  validated-stream differential: ~d pass, ~d fail~%" pass fail)
    (values pass fail)))

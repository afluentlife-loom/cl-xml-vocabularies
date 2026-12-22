;;;; tools/xlink-conformance.lisp — the XLink 1.1 conformance suite's
;;;; driver: reads test/xlink-test/catalog.xml, classifies and checks
;;;; each case's document through src/xlink, evaluates the catalogue's
;;;; assertions, and keeps the REC's own examples verbatim.
;;;;
;;;; WHY THIS FILE EXISTS. Step four of the XLink ecosystem goal
;;;; (memory: project_xlink_ecosystem_goal): the suite is the artefact
;;;; that carries influence, so its catalogue is written for ANY
;;;; implementation (test/xlink-test/README.md) and this driver is only
;;;; the first consumer. The catalogue mirrors the W3C XSLT30TS/QT3
;;;; conventions; the assertion vocabulary is XLink's own — element
;;;; types, conformance, constraint violations by the REC's anchors.
;;;;
;;;; THE EXAMPLES ARE EXTRACTED, NOT TYPED (feedback_spec_prose_
;;;; extraction). tools/xlink-examples.xsl states the selection for any
;;;; XSLT processor; REGENERATE-EXAMPLES applies the same selection
;;;; through this engine to the tracked REC's semantic form and writes
;;;; test/xlink-test/examples/; CHECK-EXAMPLES compares the files with
;;;; a fresh extraction, so a re-acquired REC moves a number rather than
;;;; hiding a change. The driver's ONLY addition to an example is the
;;;; wrapper element that declares the xlink and my prefixes, when the
;;;; case says wrap="true".
;;;;
;;;; Loads cold: every engine symbol is looked up by name at call time
;;;; (the SYM idiom of tools/spec-queries.lisp), so the file loads when
;;;; the engine does not and CHECK reports a skip.
;;;;
;;;; Usage:
;;;;   (load "tools/xlink-conformance.lisp")
;;;;   (xlink-conformance:run :verbose t)       ; per-case lines + totals
;;;;   (xlink-conformance:regenerate-examples)  ; refresh examples/ from the REC
;;;;   (xlink-conformance:check)                ; the gate: (values pass fail skip)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

;; HARNESS-OS (internal record of 2026-12-15): the harness's operating-system needs, in Lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp" #.(cl:or cl:*compile-file-truename* cl:*load-truename*)))
  (cl:funcall (cl:find-symbol "LOAD-WITHOUT-RELOAD" "LOAD-WITHOUT-RELOAD") "cl-xml-vocabularies/harness-os"))

;; The form above loads SPEC-COPIES (tools/spec-copies.lisp, internal record of 2026-12-01): the
;; examples' cells skip by the REC copy's name when this tree lacks it.
(defpackage #:xlink-conformance
  (:use #:cl)
  (:export #:run #:check #:regenerate-examples #:check-examples
           #:*suite-dir* #:*example-selection*))

(in-package #:xlink-conformance)

(defun sym (name package)
  "The engine symbol NAME in PACKAGE, or NIL when the engine is not
   loaded — every engine call goes through this so the file loads cold."
  (let ((p (find-package package)))
    (and p (find-symbol name p))))

;; LOAD-WITHOUT-RELOAD, the harness's helper, for this file's loads: a system
;; loaded, no loaded one reloaded (internal record of 2026-11-28, decision of 2026-11-28)
(cl:eval-when (:compile-toplevel :load-toplevel :execute)
  (cl:load (cl:merge-pathnames "load-without-reload.lisp"
                               #.(cl:or cl:*compile-file-truename* cl:*load-truename*))))

(defun engine-available-p ()
  "The parser, XPath and the XLink classifier are all in the image. The
   classifier is its own ASDF system (cl-xml-vocabularies/xlink), not
   part of the engine's core load, so when the engine IS present and
   the classifier is not, load it here rather than report a skip — a
   suite that skips in the gate because one small system was not
   loaded is the degraded-stub shape the discipline guards name."
  (when (and (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
             (not (sym "XLINK-VIOLATIONS-IN-TREE" "CL-XML-VOCABULARIES/XLINK")))
    (ignore-errors (load-without-reload:load-without-reload "cl-xml-vocabularies/xlink")))
  (and (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM")
       (sym "PARSE-XML" "CL-XML-VOCABULARIES/DOM")
       (sym "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL")
       (sym "XLINK-VIOLATIONS-IN-TREE" "CL-XML-VOCABULARIES/XLINK")
       t))

(defun suite-dir ()
  (merge-pathnames "test/xlink-test/" (asdf:system-source-directory :cl-xml-vocabularies)))

(defvar *suite-dir* nil
  "Override for the suite's directory; NIL means test/xlink-test/ under
   the system's source directory.")

(defun dir () (or *suite-dir* (suite-dir)))

;;; ------------------------------------------------------------------
;;; The navigator, by name
;;; ------------------------------------------------------------------

(defun call (name package &rest args)
  (apply (sym name package) args))

(defun parse-file (path)
  (call "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM" path))

(defun parse-string (string)
  (call "PARSE-XML" "CL-XML-VOCABULARIES/DOM"
        (coerce string '(simple-array character (*)))))

(defun element-p (node)
  (eq (call "NODE-TYPE" "CL-XML-VOCABULARIES/DOM" node) :element))

(defun local-name (node) (call "LOCAL-NAME" "CL-XML-VOCABULARIES/DOM" node))
(defun children (node) (call "CHILD-NODES" "CL-XML-VOCABULARIES/DOM" node))
(defun string-value (node) (call "STRING-VALUE" "CL-XML-VOCABULARIES/DOM" node))
(defun document-element (doc) (call "DOCUMENT-ELEMENT" "CL-XML-VOCABULARIES/DOM" doc))

(defun element-children (node &optional name)
  (remove-if-not (lambda (c) (and (element-p c)
                                  (or (null name) (string= (local-name c) name))))
                 (children node)))

(defun child (node name) (first (element-children node name)))

(defun attribute (node name)
  "The value of NODE's attribute NAME (any namespace, by local name), or NIL."
  (let ((a (find name (call "ATTRIBUTES" "CL-XML-VOCABULARIES/DOM" node)
                 :key #'local-name :test #'string=)))
    (and a (string-value a))))

(defun evaluate (xpath doc)
  "XPath over DOC through the engine; a node, a list of nodes, or an atomic."
  (call "EVALUATE-XPATH" "CL-XML-VOCABULARIES/EVAL" xpath
        :environment (call "MAKE-ENVIRONMENT" "CL-XML-VOCABULARIES/EVAL"
                           :context-item doc)))

(defun select-one (xpath doc)
  "The single element XPATH selects in DOC, or NIL."
  (let ((v (evaluate xpath doc)))
    (cond ((null v) nil)
          ((consp v) (and (null (cdr v)) (car v)))
          (t v))))

;;; ------------------------------------------------------------------
;;; The REC's examples: extracted, checked, never typed
;;; ------------------------------------------------------------------

(defparameter *example-selection*
  "//*:pre[contains(., 'xlink:')][starts-with(normalize-space(), '<')][not(starts-with(normalize-space(), '<!'))][not(contains(., 'xs:schema'))][not(contains(., '<grammar'))][not(contains(., 'namespace a ='))]"
  "The <pre> blocks of the XLink 1.1 REC that are INSTANCE examples: they
   mention the xlink prefix, begin with a start-tag, and are neither DTD
   declarations nor schemas. The same selection tools/xlink-examples.xsl
   states for other processors.")

(defparameter *dtd-selection*
  "//*:pre[contains(., 'xlink:')][starts-with(normalize-space(), '<!')]"
  "The <pre> blocks of the XLink 1.1 REC that are DTD declarations for
   its examples — the ATTLISTs whose #FIXED defaults give courseload and
   basesloaded their xlink:type values. Named <section-id>-dtd-<n>, and
   named by a case's dtd=\"...\" attribute (README). The appendix DTD
   is among them and is used by no case: it is written with parameter
   entities, which this parser refuses by name.")

(defun spec-examples ()
  "((name . text) ...) fresh from the tracked REC's semantic form: the
   instance examples, named <section-id>-<n> in document order within
   each section, then the DTD blocks, named <section-id>-dtd-<n>."
  (unless (find-package "SPEC-QUERIES")
    (load (merge-pathnames "tools/spec-queries.lisp"
                           (asdf:system-source-directory :cl-xml-vocabularies))))
  (let ((doc (funcall (sym "SPEC-DOCUMENT" "SPEC-QUERIES") :xlink-11)))
    (flet ((named (selection suffix)
             (let ((sections (evaluate (format nil "~A/string(ancestor::*:section[1]/@id)" selection) doc))
                   (texts (evaluate (format nil "~A/string(.)" selection) doc))
                   (counts (make-hash-table :test 'equal)))
               (loop for section in (if (listp sections) sections (list sections))
                     for text in (if (listp texts) texts (list texts))
                     collect (cons (format nil "~A~A-~D" section suffix (incf (gethash section counts 0)))
                                   text)))))
      (append (named *example-selection* "")
              (named *dtd-selection* "-dtd")))))

(defun example-path (name)
  (merge-pathnames (format nil "examples/~A.txt" name) (dir)))

(defun regenerate-examples ()
  "Write every REC example to test/xlink-test/examples/<name>.txt and the
   MANIFEST (name and length, one per line). Returns a summary string."
  (let ((examples (spec-examples)))
    (ensure-directories-exist (example-path "x"))
    (dolist (e examples)
      (with-open-file (o (example-path (car e)) :direction :output
                         :if-exists :supersede :external-format :utf-8)
        (write-string (cdr e) o)))
    (with-open-file (o (merge-pathnames "examples/MANIFEST" (dir)) :direction :output
                       :if-exists :supersede :external-format :utf-8)
      (dolist (e examples)
        (format o "~A ~D~%" (car e) (length (cdr e)))))
    (format nil "~D example(s) written to ~A" (length examples) (merge-pathnames "examples/" (dir)))))

(defun read-file (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (let ((s (make-string (file-length in))))
      (let ((n (read-sequence s in))) (subseq s 0 n)))))

(defun check-examples (&key verbose)
  "Every file in examples/ equals the REC's text, and every REC example
   has a file. Returns (values pass fail skip) — one check per example, plus
   one for the count. Without the REC's copy (SPEC-COPIES, internal record of 2026-12-01) each
   example file and the count are skips naming it."
  (let ((pass 0) (fail 0) (skip 0))
    (flet ((note (ok name detail)
             (if ok (incf pass) (incf fail))
             (when (or verbose (not ok))
               (format t "~&  ~:[FAIL~;pass~]  xlink example ~A — ~A~%" ok name detail))))
      (spec-copies:call-skipping-absent
       (lambda ()
         (let ((examples (spec-examples)))
           (dolist (e examples)
             (let ((path (example-path (car e))))
               (if (probe-file path)
                   (let ((on-disk (read-file path)))
                     (note (string= on-disk (cdr e)) (car e)
                           (if (string= on-disk (cdr e))
                               (format nil "verbatim, ~D characters" (length on-disk))
                               "differs from the tracked REC — run tools/xlink-examples.sh")))
                   (note nil (car e) "no file — run tools/xlink-examples.sh"))))
           (let ((on-disk (length (directory (merge-pathnames "examples/*.txt" (dir))))))
             (note (= on-disk (length examples)) "count"
                   (format nil "~D file(s) for ~D REC example(s)" on-disk (length examples))))))
       (lambda (copy)
         (setf skip (1+ (length (directory (merge-pathnames "examples/*.txt" (dir))))))
         (format t "~&  skip  xlink examples — ~A: ~D example file(s) and the count unjudged~%"
                 (spec-copies:absent-reason copy) (1- skip)))))
    (values pass fail skip)))

;;; ------------------------------------------------------------------
;;; The catalogue
;;; ------------------------------------------------------------------

(defparameter +wrapper+
  "<wrap xmlns:xlink=\"http://www.w3.org/1999/xlink\" xmlns:my=\"http://example.com/\"~A>~A</wrap>"
  "The only thing added to a REC example: a root element declaring the
   two prefixes the REC's fragments rely on their DTDs for — and, for
   wrap=\"extended\", the xlink:type the fragment's parent had in the
   REC (a locator, resource or arc the REC shows inside an extended
   link). A case naming a DTD gets `<!DOCTYPE wrap [ ... ]>` ahead of
   this, so the ATTLIST defaults reach the document through the parser
   (XML 1.0 §3.3.2) rather than through anything the driver adds.")

(defun type-name (keyword)
  "The catalogue's spelling of XLINK-ELEMENT-TYPE's answer."
  (case keyword
    ((nil) "not-xlink")
    (:invalid "invalid")
    (t (string-downcase (symbol-name keyword)))))

(defparameter +insertion-point+ "<!-- arc-type elements would go here -->"
  "The REC's own marker in §5.1.3's extendedlink example (xlink-arcs-2),
   where the arcs it goes on to show belong. A case composes the two the
   way the prose does with insert=\"xlink-arcs-3\" (README).")

(defun with-inserted-example (text insert)
  "TEXT with the REC example named INSERT put at +INSERTION-POINT+ — the
   marker stays, so the example text is still verbatim around it — or
   TEXT itself when INSERT is NIL. An INSERT into a text with no marker is
   an error, never a silent no-op."
  (if (null insert)
      text
      (let ((at (or (search +insertion-point+ text)
                    (error "insert=~S: the example has no ~A" insert +insertion-point+))))
        (concatenate 'string (subseq text 0 at)
                     (read-file (example-path insert))
                     (subseq text at)))))

(defun case-document (test-case set-path)
  "The parsed document a test case names — inline CDATA, or a REC
   example (wrapped when the case says so, with its DTD as an internal
   subset when the case names one) — with its BASE URI: the document's
   base attribute when it has one, else the test-set file SET-PATH, as a
   QT3 source is relative to its catalogue file (README, Documents). The
   base is what XLink §5.4 resolves a relative href against, after any
   xml:base, and so where a remote-resources case's fixtures are found."
  (let* ((test (child test-case "test"))
         (document (and test (child test "document"))))
    (unless document (error "test case ~A has no document" (attribute test-case "name")))
    (let* ((example (attribute document "example"))
           (doc (if example
                    (let* ((text (with-inserted-example (read-file (example-path example))
                                                        (attribute document "insert")))
                           (dtd (attribute document "dtd"))
                           (wrap (attribute document "wrap"))
                           (wrapped (cond ((equal wrap "true") (format nil +wrapper+ "" text))
                                          ((equal wrap "extended")
                                           (format nil +wrapper+ " xlink:type=\"extended\"" text))
                                          (t text))))
                      (parse-string (if dtd
                                        (format nil "<!DOCTYPE wrap [~A]>~A" (read-file (example-path dtd)) wrapped)
                                        wrapped)))
                    (parse-string (string-value document)))))
      (funcall (fdefinition (list 'setf (sym "BASE-URI" "CL-XML-VOCABULARIES/DOM")))
               (or (attribute document "base") (namestring set-path))
               doc)
      doc)))

(defun dependency-unmet (test-case)
  "The first feature among TEST-CASE's dependencies this driver cannot
   supply, or NIL. It supplies both the catalogue names:
   dtd-attribute-defaults, since the parser reads the internal subset
   (XML 1.0 §5.1), and — since internal record of 2026-10-30 S4 — remote-resources, from local
   fixtures under the suite's own directory, retrieved by the engine's
   LOAD-LINKBASES with that directory as its sandbox (LINKBASE-RUN): no
   case reaches the network. A feature it does not know is unmet, and the
   case a skip."
  (loop for dep in (element-children test-case "dependency")
        for feature = (attribute dep "feature")
        unless (member feature '("dtd-attribute-defaults" "remote-resources") :test #'string=)
          return feature))

(defun href-absolute (node)
  "(values IRI WARNING-TEXT): NODE's href made absolute by the engine
   (XLINK-HREF-ABSOLUTE), and the text of any warning it signalled —
   muffled here, recorded, so a case can assert it was raised."
  (let ((warned nil))
    (handler-bind ((warning (lambda (w)
                              (setf warned (princ-to-string w))
                              (muffle-warning w))))
      (let ((iri (call "XLINK-HREF-ABSOLUTE" "CL-XML-VOCABULARIES/XLINK" node)))
        (values iri warned)))))

(defun traversal-matches-p (want traversal doc)
  "Does TRAVERSAL (an engine XLINK-TRAVERSAL) satisfy WANT, one
   <traversal> of an assert-traversals? start and end select the
   participating elements; arc selects the arc element — ABSENT, the
   implicit arc of a link with no arc-type element; direction, arcrole,
   title, show and actuate, each checked only when written, an empty
   value meaning absent (README)."
  (flet ((slot (name) (call (format nil "XLINK-TRAVERSAL-~A" name) "CL-XML-VOCABULARIES/XLINK" traversal))
         (want (name) (attribute want name)))
    (and (eq (select-one (want "start") doc) (slot "START"))
         (eq (select-one (want "end") doc) (slot "END"))
         (if (want "arc")
             (eq (select-one (want "arc") doc) (slot "ARC"))
             (null (slot "ARC")))
         (or (null (want "direction"))
             (string= (want "direction") (string-downcase (symbol-name (slot "DIRECTION")))))
         (every (lambda (name)
                  (let ((w (want (string-downcase name))))
                    (or (null w)
                        (equal (if (string= w "") nil w) (slot name)))))
                '("ARCROLE" "TITLE" "SHOW" "ACTUATE"))
         ;; the behavior an application is to apply (§5.6, §5.1.5: a
         ;; linkbase arc is show="none" actuate="onLoad", whatever it says)
         (every (lambda (name)
                  (let ((w (want (format nil "effective-~(~A~)" name))))
                    (or (null w)
                        (equal w (call (format nil "TRAVERSAL-EFFECTIVE-~A" name)
                                       "CL-XML-VOCABULARIES/XLINK" traversal)))))
                '("SHOW" "ACTUATE")))))

(defun traversal-failures (assertion doc)
  "Every failure of one assert-traversals ASSERTION against DOC, as
   strings: the linking element its xpath selects defines exactly count
   traversals (when count is written), and one satisfying each
   <traversal> child (TRAVERSAL-MATCHES-P)."
  (let* ((xpath (attribute assertion "xpath"))
         (link (select-one xpath doc)))
    (if (null link)
        (list (format nil "assert-traversals ~A selects no element" xpath))
        (let ((got (call "LINK-TRAVERSALS" "CL-XML-VOCABULARIES/XLINK" link))
              (count (attribute assertion "count"))
              (failures '()))
          (when (and count (/= (parse-integer count) (length got)))
            (push (format nil "assert-traversals ~A: expected ~A traversal(s), got ~D"
                          xpath count (length got))
                  failures))
          (dolist (want (element-children assertion "traversal"))
            (unless (find-if (lambda (traversal) (traversal-matches-p want traversal doc)) got)
              (push (format nil "assert-traversals ~A: none from ~A to ~A by ~A"
                            xpath (attribute want "start") (attribute want "end")
                            (or (attribute want "arc") "the implicit arc"))
                    failures)))
          (nreverse failures)))))

(defun linkbase-run (doc &key (trust "sandbox") suspend max-depth)
  "(values LOADS VIOLATIONS): the engine's LOAD-LINKBASES over DOC. TRUST
   \"sandbox\" (the default) admits file: URIs inside the suite's own
   directory and nothing else, so a case can never reach the network;
   \"none\" admits nothing — the engine's own default."
  (call "LOAD-LINKBASES" "CL-XML-VOCABULARIES/XLINK" doc
        :trust (cond ((equal trust "none") nil)
                     ((equal trust "sandbox") (namestring (dir)))
                     (t (error "assert-linkbases trust=~S: only sandbox or none" trust)))
        :suspend (equal suspend "true")
        :max-depth (and max-depth (parse-integer max-depth))))

(defun linkbase-failures (assertion doc)
  "Every failure of one assert-linkbases ASSERTION against DOC: the
   linkbase arcs met (DOC's, then each loaded linkbase's) number exactly
   count (when written), and for each <linkbase> child one was met whose
   absolute URI ends with uri-ends, with that status, and — when written —
   that many extended links extracted and that chain depth (README)."
  (let ((loads (linkbase-run doc :trust (or (attribute assertion "trust") "sandbox")
                                 :suspend (attribute assertion "suspend")
                                 :max-depth (attribute assertion "max-depth")))
        (count (attribute assertion "count"))
        (failures '()))
    (flet ((slot (name load) (call (format nil "LINKBASE-LOAD-~A" name) "CL-XML-VOCABULARIES/XLINK" load)))
      (when (and count (/= (parse-integer count) (length loads)))
        (push (format nil "assert-linkbases: expected ~A linkbase arc(s) met, got ~D" count (length loads)) failures))
      (dolist (want (element-children assertion "linkbase"))
        (let ((ends (attribute want "uri-ends")) (status (attribute want "status"))
              (links (attribute want "links")) (depth (attribute want "depth")))
          (unless (find-if (lambda (load)
                             (let ((uri (or (slot "URI" load) "")))
                               (and (>= (length uri) (length ends))
                                    (string= ends uri :start2 (- (length uri) (length ends)))
                                    (string= status (string-downcase (symbol-name (slot "STATUS" load))))
                                    (or (null links) (= (parse-integer links) (length (slot "LINKS" load))))
                                    (or (null depth) (= (parse-integer depth) (slot "DEPTH" load))))))
                           loads)
            (push (format nil "assert-linkbases: none ~A ~A~@[ links ~A~]~@[ depth ~A~] (got ~{~A~^, ~})"
                          ends status links depth
                          (mapcar (lambda (load) (format nil "~A ~(~A~)" (slot "URI" load) (slot "STATUS" load))) loads))
                  failures)))))
    (nreverse failures)))

(defun run-assertions (test-case doc)
  "Every failed assertion of TEST-CASE against DOC, as strings; NIL when
   the case passes."
  (let* ((root (document-element doc))
         ;; a remote-resources case adds what only retrieval can find:
         ;; require-xls-xml on each linkbase arc whose resource is not XML
         (violations (append (call "XLINK-VIOLATIONS-IN-TREE" "CL-XML-VOCABULARIES/XLINK" root)
                             (and (find "remote-resources" (element-children test-case "dependency")
                                        :key (lambda (dep) (attribute dep "feature")) :test #'equal)
                                  (nth-value 1 (linkbase-run doc)))))
         (result (child test-case "result"))
         (failures '()))
    (flet ((violation-constraint (v) (call "XLINK-VIOLATION-CONSTRAINT" "CL-XML-VOCABULARIES/XLINK" v))
           (violation-node (v) (call "XLINK-VIOLATION-NODE" "CL-XML-VOCABULARIES/XLINK" v)))
      (dolist (a (element-children result))
        (let ((kind (local-name a)))
          (cond
            ((string= kind "assert-type")
             (let* ((xpath (attribute a "xpath"))
                    (node (select-one xpath doc))
                    (expected (string-trim '(#\Space #\Newline #\Tab) (string-value a)))
                    (actual (and node (type-name (call "XLINK-ELEMENT-TYPE" "CL-XML-VOCABULARIES/XLINK" node)))))
               (cond ((null node) (push (format nil "assert-type ~A selects no element" xpath) failures))
                     ((string/= expected actual)
                      (push (format nil "assert-type ~A: expected ~A, got ~A" xpath expected actual) failures)))))
            ((string= kind "assert-conformant")
             (when violations
               (push (format nil "assert-conformant: ~D violation(s), first ~A on ~A"
                             (length violations)
                             (violation-constraint (first violations))
                             (local-name (violation-node (first violations))))
                     failures)))
            ((string= kind "assert-violation")
             (let* ((constraint (attribute a "constraint"))
                    (xpath (attribute a "xpath"))
                    (node (select-one xpath doc)))
               (cond ((null node) (push (format nil "assert-violation ~A selects no element" xpath) failures))
                     ((not (find-if (lambda (v) (and (string= (violation-constraint v) constraint)
                                                     (eq (violation-node v) node)))
                                    violations))
                      (push (format nil "assert-violation ~A on ~A: not reported (got ~{~A~^, ~})"
                                    constraint xpath
                                    (mapcar (lambda (v) (format nil "~A on ~A" (violation-constraint v) (local-name (violation-node v)))) violations))
                            failures)))))
            ((string= kind "assert-violation-count")
             (let ((expected (parse-integer (string-trim '(#\Space #\Newline #\Tab) (string-value a)))))
               (unless (= expected (length violations))
                 (push (format nil "assert-violation-count: expected ~D, got ~D" expected (length violations)) failures))))
            ((string= kind "assert-href")
             ;; §5.4: the element's href, absolute (XML Base over the
             ;; document's base); a warning here is a failure of its own
             (let* ((xpath (attribute a "xpath"))
                    (node (select-one xpath doc))
                    (expected (string-trim '(#\Space #\Newline #\Tab) (string-value a))))
               (if (null node)
                   (push (format nil "assert-href ~A selects no element" xpath) failures)
                   (multiple-value-bind (iri warned) (href-absolute node)
                     (unless (and (equal iri expected) (null warned))
                       (push (format nil "assert-href ~A: expected ~A, got ~A~@[ (warning: ~A)~]"
                                     xpath expected iri warned)
                             failures))))))
            ((string= kind "assert-href-warning")
             ;; §5.4's "should not recover silently": resolving the href
             ;; signals a warning (or a violation), never a silent answer
             (let* ((xpath (attribute a "xpath"))
                    (node (select-one xpath doc)))
               (if (null node)
                   (push (format nil "assert-href-warning ~A selects no element" xpath) failures)
                   (multiple-value-bind (iri warned) (href-absolute node)
                     (unless warned
                       (push (format nil "assert-href-warning ~A: no warning, resolved silently to ~A"
                                     xpath iri)
                             failures))))))
            ((string= kind "assert-traversals")
             ;; §5.1.3 / §5.2 / §2.3: the traversal model
             (dolist (f (traversal-failures a doc)) (push f failures)))
            ((string= kind "assert-linkbases")
             ;; §5.1.5: what loading the linkbase arcs met and did
             (dolist (f (linkbase-failures a doc)) (push f failures)))
            (t (push (format nil "unknown assertion ~A" kind) failures))))))
    (nreverse failures)))

(defun run (&key verbose (stream *standard-output*))
  "Run the whole catalogue. Prints one line per case when VERBOSE (always
   for failures), one line per set, and the totals. Returns (values pass
   fail skip)."
  (unless (engine-available-p)
    (format stream "~&  [xlink-conformance: engine not loaded — skipped]~%")
    (return-from run (values 0 0 1)))
  (let ((catalog (parse-file (merge-pathnames "catalog.xml" (dir))))
        (total-pass 0) (total-fail 0) (total-skip 0))
    (dolist (set-ref (element-children (document-element catalog) "test-set"))
      (let* ((set-path (merge-pathnames (attribute set-ref "file") (dir)))
             (set-doc (parse-file set-path))
             (set-name (attribute (document-element set-doc) "name"))
             (pass 0) (fail 0) (skip 0))
        (dolist (test-case (element-children (document-element set-doc) "test-case"))
          (let ((name (attribute test-case "name"))
                (unmet (dependency-unmet test-case)))
            (cond
              (unmet (incf skip)
                     (when verbose (format stream "~&  SKIP ~A  (needs ~A)~%" name unmet)))
              (t
               (let ((failures (handler-case (run-assertions test-case (case-document test-case set-path))
                                 (error (c) (list (format nil "error: ~A" c))))))
                 (cond ((null failures) (incf pass)
                        (when verbose (format stream "~&  OK   ~A~%" name)))
                       (t (incf fail)
                          (format stream "~&  FAIL ~A  (~{~A~^; ~})~%" name failures))))))))
        (format stream "~&  xlink set ~A: run ~D pass ~D fail ~D skip ~D~%"
                set-name (+ pass fail skip) pass fail skip)
        (incf total-pass pass) (incf total-fail fail) (incf total-skip skip)))
    (format stream "~&xlink-conformance: run ~D pass ~D fail ~D skip ~D~%"
            (+ total-pass total-fail total-skip) total-pass total-fail total-skip)
    (values total-pass total-fail total-skip)))

(defun spec-copy-pins (examples-skip)
  "internal record of 2026-12-01's pins, as ((OK NAME DETAIL) ...), OK :SKIP for a pin this tree
   cannot plant. EXAMPLES-SKIP is CHECK-EXAMPLES' skip count in this run.
   (1) THE WRONG SKIP: with XLink 1.1's copy present, the examples are
   judged — a skip there is red. (2) THE PLANTED TREE: SPEC-COPIES:
   *SPECS-ROOT* bound to a tree of links to every entry of specs/ but
   xlink-rec11.xml, the examples are skips naming that copy, one a file and
   the count, none passed or failed; (3) and in the same tree a cell of
   another copy still runs: Namespaces in XML 1.1's #scoping through spec-queries' POINTER,
   parsed into a memo of its own. The links are made, and the tree removed,
   in Lisp (HARNESS-OS, internal record of 2026-12-15); a host that makes no links (SBCL for
   Windows) judges (1) and skips (2) and (3), saying why."
  (let ((wrong-skip (list (zerop examples-skip)
                          "spec-copies: the examples are judged when the copy is present"
                          (format nil "~D skipped in this run (want 0)" examples-skip))))
    (cond
      ;; ON DISK, not the predicate's answer: the wrong skip this pin catches
      ;; is the predicate's own
      ((not (probe-file (merge-pathnames "xlink-rec11.xml" (spec-copies:specs-root))))
       (let ((why (spec-copies:absent-reason :xlink-11)))
         (list (list :skip "spec-copies: the examples are judged when the copy is present" why)
               (list :skip "spec-copies: planted without xlink-11, its examples skip by name" why)
               (list :skip "spec-copies: planted without xlink-11, another copy's cell runs" why))))
      ((not (harness-os:symbolic-links-supported-p))
       (let ((why "this host makes no symbolic links, and the planted tree is links into specs/"))
         (list wrong-skip
               (list :skip "spec-copies: planted without xlink-11, its examples skip by name" why)
               (list :skip "spec-copies: planted without xlink-11, another copy's cell runs" why))))
      (t
       (let ((dir (uiop:ensure-directory-pathname
                   (merge-pathnames (format nil "spec-copies-planted-~36r/" (random (expt 36 8) (make-random-state t)))
                                    (uiop:temporary-directory))))
             (files (length (directory (merge-pathnames "examples/*.txt" (dir))))))
         (unwind-protect
              (progn
                (ensure-directories-exist dir)
                ;; each entry linked ONCE (files and subdirectories listed
                ;; apart: DIRECTORY's *.* also answers the subdirectories),
                ;; and as `ln -sn' — never following a link already there: a
                ;; second `ln -s' onto drafts/ wrote INTO specs/drafts (measured)
                (let ((names '()))
                  (dolist (entry (append (uiop:directory-files (spec-copies:specs-root))
                                         (uiop:subdirectories (spec-copies:specs-root))))
                    (let ((name (if (pathname-name entry)
                                    (file-namestring entry)
                                    (car (last (pathname-directory entry))))))
                      (unless (or (string= name "xlink-rec11.xml") (member name names :test #'string=))
                        (push name names)
                        (harness-os:make-symbolic-link (string-right-trim "/" (namestring entry))
                                                       (merge-pathnames name dir))))))
                (let ((spec-copies:*specs-root* dir)
                      (*standard-output* (make-broadcast-stream)))
                  (multiple-value-bind (p f s) (check-examples)
                    (let ((other (progv (list (sym "*DOCUMENTS*" "SPEC-QUERIES"))
                                     ;; its own memo: nothing parsed here stays in the image
                                     (list (make-hash-table :test 'equal))
                                   (spec-copies:call-skipping-absent
                                    (lambda () (funcall (sym "POINTER" "SPEC-QUERIES") :xml-names-11 "scoping"))
                                    (lambda (copy) (list :skipped copy))))))
                      (list wrong-skip
                            (list (and (zerop p) (zerop f) (= s (1+ files)))
                                  "spec-copies: planted without xlink-11, its examples skip by name"
                                  (format nil "pass ~D fail ~D skip ~D (want 0 0 ~D)" p f s (1+ files)))
                            (list (and (stringp other) (search "MAY be empty" other) t)
                                  "spec-copies: planted without xlink-11, another copy's cell runs"
                                  (format nil "xml-names-11 scoping -> ~S"
                                          (if (stringp other) (subseq other 0 (min 60 (length other))) other))))))))
           ;; rm -rf's walk, never following a link: the tree is LINKS into
           ;; specs/, and a walk that followed drafts/ or retrieved/ would
           ;; delete there (HARNESS-OS:DELETE-TREE removes a link as a link)
           (ignore-errors (harness-os:delete-tree dir))))))))

(defun check (&key verbose)
  "The gate suite: every catalogue case plus the examples' verbatim
   check. Returns (values pass fail skip)."
  (unless (engine-available-p)
    (format t "~&  [xlink-conformance: engine not loaded — skipped]~%")
    (return-from check (values 0 0 1)))
  (multiple-value-bind (p f s) (run :verbose verbose)
    (multiple-value-bind (ep ef es) (check-examples :verbose verbose)
      ;; internal record of 2026-12-01's pins (SPEC-COPY-PINS): the wrong skip, the planted tree
      (let ((pp 0) (pf 0) (ps 0))
        (dolist (pin (spec-copy-pins es))
          (destructuring-bind (ok name detail) pin
            (case ok
              (:skip (incf ps) (format t "~&  skip  xlink ~A — ~A~%" name detail))
              ((nil) (incf pf) (format t "~&  FAIL  xlink ~A — ~A~%" name detail))
              (t (incf pp) (when verbose (format t "~&  pass  xlink ~A — ~A~%" name detail))))))
        (values (+ p ep pp) (+ f ef pf)
                (if (plusp (+ es ps)) (+ (or s 0) es ps) s))))))

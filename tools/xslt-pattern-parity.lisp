;;;; tools/xslt-pattern-parity.lisp — the engine's pattern parser against the
;;;; pattern grammar generated from the spec, on the W3C XSLT 3.0 corpus
;;;; (internal record of 2026-10-29 S1, 2026-10-29).
;;;;
;;;; WHAT IS COMPARED. Every pattern-valued attribute of every stylesheet
;;;; module the catalog names (a <stylesheet file> or <package file>, in a
;;;; test case or an environment, and the modules those include or import):
;;;; xsl:template/@match, xsl:key/@match, xsl:number/@count and @from,
;;;; xsl:for-each-group/@group-starting-with and @group-ending-with,
;;;; xsl:accumulator-rule/@match. Each is read twice:
;;;;   - by the ENGINE: XSLT::COMPILE-PATTERN (through PARSE-XPATH), with the
;;;;     owning element as *COMPILE-ELEMENT* and its effective version, so
;;;;     prefixes and 4.0 gating resolve as in a compile — accepted, or
;;;;     refused with the code its message names;
;;;;   - by the GENERATED GRAMMAR: XQ::RECOGNISE-XSLT-PATTERN-30, XSLT 3.0
;;;;     XSLT 3.0 §5.5.2's Pattern30 laid over the XPath 3.1 REC's grammar — read, or
;;;;     refused (XTSE0340).
;;;; Recognition only on both sides that can be compared: the generated
;;;; grammar builds no IR. A shadow attribute (_match) is a static AVT, not
;;;; a pattern, and is counted apart.
;;;;
;;;; THE CATALOG'S CLASS. A case whose <dependencies> name XSLT versions none
;;;; of which admits 3.0 (XSLT40+, say) is a 4.0 case; a module only 4.0
;;;; cases reach is class 40, any other 30. Pattern30 refuses 4.0 syntax by
;;;; design, so a class-40 disagreement is expected, and counted apart.
;;;;
;;;; Usage (a cold pinned sbcl, from the project root):
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --load tools/xslt-pattern-parity.lisp \
;;;;        --eval '(pattern-parity:run "/tmp/parity/")'
;;;; writes rows.tsv (one row per occurrence) and summary.txt into the
;;;; directory, and answers the summary as a plist.

(unless (find-package "CL-XML-VOCABULARIES/TEST")
  (asdf:load-system "cl-xml-vocabularies/test"))

(unless (find-package "CL-XML-VOCABULARIES/XQUERY")
  (asdf:load-system "cl-xml-vocabularies/xquery"))

(defpackage #:cl-xml-vocabularies/xslt-pattern-parity
  (:nicknames #:pattern-parity)
  (:use #:cl)
  (:local-nicknames (#:nav #:cl-xml-vocabularies/dom))
  (:export #:run #:corpus-patterns #:engine-verdict #:grammar-verdict))

(in-package #:cl-xml-vocabularies/xslt-pattern-parity)

(defparameter +xsl+ "http://www.w3.org/1999/XSL/Transform")

(defparameter +pattern-attributes+
  '(("template" "match") ("key" "match") ("number" "count" "from")
    ("for-each-group" "group-starting-with" "group-ending-with")
    ("accumulator-rule" "match"))
  "XSL element -> its attributes whose value is a pattern (XSLT 3.0's
   `Where an attribute is defined to contain a pattern').")

(defun t-sym (name) (find-symbol name "CL-XML-VOCABULARIES/TEST"))

(defun element-children (node) (funcall (t-sym "ELEMENT-CHILDREN") node))

(defun attr (elem local-name &optional (uri ""))
  (funcall (t-sym "ATTRIBUTE-VALUE") elem local-name uri))

(defun admits-30-p (spec-values)
  "Do the <spec value> strings SPEC-VALUES admit an XSLT 3.0 processor? T
   when they name no XSLT version, or one token does: XSLTnn+ with nn <= 30,
   or XSLT30 exactly (the catalog schema's rule, as the xslt30 driver's
   SPEC-VALUE-APPLIES-P reads it)."
  (let ((saw nil))
    (dolist (value spec-values (not saw))
      (dolist (tok (uiop:split-string value :separator '(#\Space #\Tab #\Newline)))
        (when (and (>= (length tok) 6) (string= "XSLT" tok :end2 4)
                   (digit-char-p (char tok 4)) (digit-char-p (char tok 5)))
          (setf saw t)
          (let ((v (parse-integer tok :start 4 :end 6))
                (plus (and (> (length tok) 6) (char= (char tok 6) #\+))))
            (when (if plus (<= v 30) (= v 30))
              (return-from admits-30-p t))))))))

(defun spec-values (elem)
  "The <spec value>s of ELEM's own <dependencies>."
  (loop for d in (element-children elem)
        when (equal (nav:local-name d) "dependencies")
          append (loop for s in (element-children d)
                       when (equal (nav:local-name s) "spec")
                         collect (attr s "value"))))

(defun catalog-modules ()
  "Absolute path -> :30 or :40 for every <stylesheet file> and <package
   file> the catalog names. A module is :40 only when every case (or test
   set) that names it admits no XSLT 3.0 processor; one named in a test
   set's environment takes the set's class."
  (let ((modules (make-hash-table :test #'equal)))
    (flet ((note (path class)
             (setf (gethash path modules)
                   (if (or (eq class :30) (eq (gethash path modules) :30)) :30 class))))
      (dolist (entry (funcall (t-sym "PARSE-CATALOG")) modules)
        (let* ((ts-path (cdr entry))
               (root (nav:document-element (funcall (t-sym "PARSE-XML-FILE") ts-path)))
               (dir (make-pathname :defaults ts-path :name nil :type nil))
               (set-class (if (admits-30-p (spec-values root)) :30 :40)))
          (labels ((walk (elem class)
                     (let ((class (if (equal (nav:local-name elem) "test-case")
                                      (if (and (eq set-class :30) (admits-30-p (spec-values elem))) :30 :40)
                                      class)))
                       (dolist (c (element-children elem))
                         (if (and (member (nav:local-name c) '("stylesheet" "package") :test #'equal)
                                  (attr c "file"))
                             (note (namestring (merge-pathnames (attr c "file") dir)) class)
                             (walk c class))))))
            (walk root set-class)))))))

(defun corpus-patterns ()
  "Every pattern occurrence in the catalog's modules and the modules they
   include or import, as (PATH CLASS VERSION ELEMENT ATTRIBUTE TEXT NODE):
   VERSION the effective version in force at NODE (the nearest version on
   an XSL element, xsl:version on a literal result element). Second value
   the shadow pattern attributes skipped; third the modules that did not
   parse. :30 modules are walked first, so a module reached from both
   classes is :30."
  (let ((modules (catalog-modules))
        (seen (make-hash-table :test #'equal))
        (rows '()) (shadows 0) (unreadable '()))
    (labels ((module (path class)
               (unless (gethash path seen)
                 (setf (gethash path seen) class)
                 (let ((doc (handler-case (funcall (t-sym "PARSE-XML-FILE") path)
                              (error () (push path unreadable) nil))))
                   (when doc (walk (nav:document-element doc) class "1.0" path)))))
             (walk (elem class version path)
               (let* ((xsl (equal (nav:namespace-uri elem) +xsl+))
                      (local (nav:local-name elem))
                      (version (or (if xsl (attr elem "version") (attr elem "version" +xsl+))
                                   version)))
                 (when xsl
                   (dolist (a (rest (assoc local +pattern-attributes+ :test #'string=)))
                     (let ((text (attr elem a)))
                       (when text (push (list path class version local a text elem) rows)))
                     (when (attr elem (concatenate 'string "_" a)) (incf shadows)))
                   (when (and (member local '("include" "import") :test #'string=) (attr elem "href"))
                     (let ((p (ignore-errors (probe-file (merge-pathnames (attr elem "href") path)))))
                       (when p (module (namestring p) class)))))
                 (dolist (c (element-children elem)) (walk c class version path)))))
      (dolist (class '(:30 :40))
        (loop for path being the hash-keys of modules using (hash-value c)
              when (eq c class) do (module path class)))
      (values (nreverse rows) shadows unreadable))))

(defun error-code (text)
  "The first error code in TEXT — four capitals and four digits — or \"?\"."
  (loop for i from 0 to (- (length text) 8)
        when (and (every #'upper-case-p (subseq text i (+ i 4)))
                  (every #'digit-char-p (subseq text (+ i 4) (+ i 8)))
                  (or (= i 0) (not (alphanumericp (char text (1- i))))))
          do (return (subseq text i (+ i 8)))
        finally (return "?")))

(defun engine-verdict (text element version)
  "(values :ACCEPT \"\") or (values :REFUSE code) from COMPILE-PATTERN on
   TEXT, compiled as written on ELEMENT under effective VERSION."
  (let ((cl-xml-vocabularies/xslt::*compile-element* element)
        (cl-xml-vocabularies/xslt::*compile-effective-version* version))
    (handler-case (progn (cl-xml-vocabularies/xslt::compile-pattern text) (values :accept ""))
      (error (e) (values :refuse (error-code (princ-to-string e)))))))

(defun grammar-verdict (text)
  ":READ when the generated Pattern30 reads TEXT, :REFUSED when it does not
   (an XQUERY-SYNTAX-ERROR), :ERROR for anything else the reader signals."
  (handler-case (progn (cl-xml-vocabularies/xquery::recognise-xslt-pattern-30 text) :read)
    (cl-xml-vocabularies/xquery::xquery-syntax-error () :refused)
    (error () :error)))

(defun run (out-dir)
  "Compare the engine and the generated grammar on every corpus pattern;
   write OUT-DIR/rows.tsv (class, version, element, attribute, engine
   verdict and code, grammar verdict, module, pattern) and summary.txt.
   Answers the summary: per class, occurrences and DISTINCT pattern texts
   in four cells — both accept, engine only, grammar only, both refuse —
   and SHARE, the distinct texts the engine accepts that the grammar reads,
   over the distinct texts the engine accepts."
  (let ((dir (uiop:ensure-directory-pathname out-dir))
        (cells (make-hash-table :test #'equal))   ; (class cell) -> occurrences
        (texts (make-hash-table :test #'equal)))  ; (class text) -> (engine-ever grammar)
    (ensure-directories-exist dir)
    (multiple-value-bind (rows shadows unreadable) (corpus-patterns)
      (with-open-file (o (merge-pathnames "rows.tsv" dir) :direction :output :if-exists :supersede
                                                          :external-format :utf-8)
        (format o "class	version	element	attribute	engine	code	grammar	module	pattern~%")
        (dolist (row rows)
          (destructuring-bind (path class version element attribute text node) row
            (multiple-value-bind (engine code) (engine-verdict text node version)
              (let* ((grammar (grammar-verdict text))
                     (cell (cond ((and (eq engine :accept) (eq grammar :read)) :both-accept)
                                 ((eq engine :accept) :engine-only)
                                 ((eq grammar :read) :grammar-only)
                                 (t :both-refuse)))
                     (key (list class text))
                     (prior (gethash key texts)))
                (incf (gethash (list class cell) cells 0))
                (setf (gethash key texts)
                      (list (or (first prior) (eq engine :accept)) grammar))
                (format o "~(~a~)	~a	~a	~a	~(~a~)	~a	~(~a~)	~a	~a~%"
                        class version element attribute engine code grammar
                        (enough-namestring path (corpus-cache:corpus-root :xslt30-test))
                        (substitute #\Space #\Tab (substitute #\Space #\Newline text))))))))
      (let ((summary
              (loop for class in '(:30 :40)
                    append (let ((accepted 0) (read 0) (distinct 0))
                             (loop for (c text) being the hash-keys of texts using (hash-value v)
                                   when (eq c class)
                                     do (incf distinct)
                                        (when (first v)
                                          (incf accepted)
                                          (when (eq (second v) :read) (incf read))))
                             (list class
                                   (list :occurrences (loop for cell in '(:both-accept :engine-only :grammar-only :both-refuse)
                                                            sum (gethash (list class cell) cells 0))
                                         :cells (loop for cell in '(:both-accept :engine-only :grammar-only :both-refuse)
                                                      append (list cell (gethash (list class cell) cells 0)))
                                         :distinct distinct :engine-accepts accepted :grammar-reads-of-those read
                                         :share (if (plusp accepted) (float (/ read accepted)) 0.0)))))))
        (setf summary (append summary (list :shadow-attributes shadows :unreadable-modules (length unreadable))))
        (with-open-file (o (merge-pathnames "summary.txt" dir) :direction :output :if-exists :supersede)
          (let ((*print-right-margin* 100)) (pprint summary o)))
        summary))))

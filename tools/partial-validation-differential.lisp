;;;; partial-validation-differential.lisp — partial validation against the tree validators
;;;;
;;;; Form partial validation P3 (docs/backlog/form-partial-validation.xhtml;
;;;; afl-fp, 2026-10-21). On a COMPLETE instance, partial validation must
;;;; say what the whole-document validator says: valid iff valid, and the
;;;; first violation's code and node (its message, which names the path)
;;;; the same. Recovery only acts after the first violation, so this holds
;;;; with the default seam (RECOVERY-KEEPING-MOST-SIBLINGS) on.
;;;;
;;;;   :XSD  every XSD:VALIDATE-INSTANCE call the XSD frames differential's
;;;;         suites make (tools/xsd-frames-differential.lisp: its inline
;;;;         cells, run-xsd-tests, the XSLT sets validation, import-schema,
;;;;         attribute and error, the QT3 sets prod/ValidateExpr.xml,
;;;;         prod/SchemaImport.xml and fn/idref.xml), judged a second time by
;;;;         XSD:PARTIAL-VALIDATE on the same node, MODE and TYPE, BEFORE the
;;;;         caller's call (which may annotate the tree). A call asking for
;;;;         VALIDATE-INSTANCE's own :PARTIAL (children that may stop short)
;;;;         is counted apart: it is not a complete instance.
;;;;   :DTD  every applicable case of the W3C XML conformance suite, as the
;;;;         DTD differential reads it (tools/dtd-stream-differential.lisp):
;;;;         DOM:DTD-VALIDATE against XSD:PARTIAL-VALIDATE of the same
;;;;         document and model.
;;;;
;;;; THE CONTROL. Each suite's comparison is run once more with the partial
;;;; judgement's findings reversed (PARTIAL-VALIDATE's result turned back
;;;; to front), on the :XSD inline cells and on the :DTD invalid cases: it
;;;; must disagree, or the comparison is not reading the first finding.
;;;;
;;;;   sbcl --dynamic-space-size 3072 --non-interactive \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/xquery")' \
;;;;        --eval '(ql:quickload "cl-xml-vocabularies/test")' \
;;;;        --eval '(asdf:load-system "cl-xml-vocabularies/xsd-test")' \
;;;;        --eval '(asdf:load-system :cl-xml-vocabularies/dom-stp)' \
;;;;        --load tools/corpus-cache.lisp \
;;;;        --load tools/xsd-frames-differential.lisp \
;;;;        --load tools/dtd-stream-differential.lisp \
;;;;        --load tools/partial-validation-differential.lisp \
;;;;        --eval '(partial-validation-differential:run)'
;;;;
;;;; RUN prints a `PVD' line per suite and class and every disagreement, and
;;;; returns (values DISAGREEMENTS CONTROL-DISAGREEMENTS).

;; The tools/ files this one reads (xfd:, xmlconf::), LOADed here when
;; their package is absent, in VALIDATION-DIFFERENTIALS:PARTIAL's order: the
;; file must LOAD cold by itself, as cold-compile-guard's third check LOADs
;; every tools/ file the gate LOADs (internal record of 2026-11-09), alone in a fork holding only
;; the systems — since internal record of 2026-11-09 S4 that set holds this file (integration i75).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (row '(("CORPUS-CACHE" . "tools/corpus-cache.lisp")
                 ("XMLCONF" . "tools/xmlconf.lisp")
                 ("XSD-FRAMES-DIFFERENTIAL" . "tools/xsd-frames-differential.lisp")
                 ("DTD-STREAM-DIFFERENTIAL" . "tools/dtd-stream-differential.lisp")))
    (unless (find-package (car row))
      (load (merge-pathnames (cdr row) (asdf:system-source-directory :cl-xml-vocabularies))))))

(defpackage #:partial-validation-differential
  (:use #:cl)
  (:local-nicknames (#:xsd #:cl-xml-vocabularies/xsd) (#:dom #:cl-xml-vocabularies/dom)
                    (#:xfd #:xsd-frames-differential))
  (:export #:run #:run-xsd #:run-dtd))

(in-package #:partial-validation-differential)

(defvar *rows* '() "(SUITE CASE CLASS TREE PARTIAL), newest first.")

(defun %first-finding (j)
  (let ((f (first (xsd:judgement-findings j))))
    (and f (list (xsd:finding-code f) (xsd:finding-message f)))))

(defun %partial (thunk)
  (handler-case (funcall thunk) (error (e) (list :refused (princ-to-string e)))))

(defun %class (tree-valid tree-first partial)
  "The first way PARTIAL (a JUDGEMENT, or (:REFUSED WHY)) differs from the
   tree's verdict and first violation (CODE MESSAGE), or :AGREE."
  (cond ((and (consp partial) (eq (first partial) :refused)) :partial-refused)
        ((not (eq tree-valid (null (xsd:judgement-findings partial))))
         (list :verdict (if tree-valid :valid :invalid)))
        (tree-valid :agree)
        ((not (equal (first tree-first) (first (%first-finding partial)))) :code)
        ((not (equal (second tree-first) (second (%first-finding partial)))) :first-violation)
        (t :agree)))

(defun %note (suite case class tree partial)
  (push (list suite case class tree (if (xsd:judgement-p partial) (%first-finding partial) partial)) *rows*))

;;; ── :XSD ─────────────────────────────────────────────────────────────

(defun %xsd-tree-first (result mode type)
  "VALIDATE-INSTANCE's four values RESULT, for a call in MODE with TYPE, as
   (values VALID-P (CODE MESSAGE)). Valid is what every caller reads it as:
   no violation and no document violation (lax with no declaration is no
   violation: XSLT 3.0 §25.4.1.2, SCHEMA-VALIDITY-ERROR-CODE's docstring).
   The code is a partial finding's: XTTE1555 for a document violation,
   XTTE1512 for a strict declaration lookup that found no root
   declaration, else XTTE1510. The first violation is the first violation,
   else the first document violation."
  (destructuring-bind (violations found xsi document) result
    (declare (ignore xsi))
    (let ((valid (and (null violations) (null document))))
      (values valid
              (and (not valid)
                   (list (cond ((null violations) "XTTE1555")
                               ((and (not found) (eq mode :strict) (null type)) "XTTE1512")
                               (t "XTTE1510"))
                         (or (first violations) (first document))))))))

(defun %judge-xsd (real node vocabularies keys)
  (if (getf keys :partial)
      (progn (%note xfd::*suite* (or xfd::*case* "?") :partial-mode nil nil)
             (apply real node vocabularies keys))
      (let* ((partial (%partial (lambda ()
                                  (xsd:partial-validate node vocabularies
                                                        :mode (or (getf keys :mode) :strict)
                                                        :type (getf keys :type)))))
             (result (multiple-value-list (apply real node vocabularies keys))))
        (multiple-value-bind (valid first)
            (%xsd-tree-first result (or (getf keys :mode) :strict) (getf keys :type))
          (%note xfd::*suite* (format nil "~a [~(~a~)~@[ type~]]" (or xfd::*case* "?")
                                      (or (getf keys :mode) :strict) (and (getf keys :type) t))
                 (%class valid first partial) first partial))
        (values-list result))))

(defun %judging-xsd (thunk)
  (xfd::%with-wrapped (xsd:validate-instance
                       (lambda (real)
                         (lambda (node vocabularies &rest keys) (%judge-xsd real node vocabularies keys))))
    (funcall thunk)))

(defun %reversed-findings (thunk)
  "THUNK with every judgement's findings back to front: the control. It
   wraps PARTIAL-VALIDATE itself, the one entry of both halves (P4's XSD
   half no longer reaches JUDGEMENT-ATTACH, which a control wrapping that
   would not see: measured 2026-10-21, the control fell from 38 to 28)."
  (xfd::%with-wrapped (xsd:partial-validate
                       (lambda (real)
                         (lambda (&rest args)
                           (let ((j (apply real args)))
                             (setf (xsd:judgement-findings j) (reverse (xsd:judgement-findings j)))
                             j))))
    (funcall thunk)))

(defun run-xsd (&key (xslt-sets '("validation" "import-schema" "attribute" "error"))
                     (qt3-files '("prod/ValidateExpr.xml" "prod/SchemaImport.xml" "fn/idref.xml")))
  "The :XSD suites judged; returns the rows."
  (let ((*rows* '()))
    (%judging-xsd (lambda ()
                    (xfd::%run-inline)
                    (xfd::%run-xsd)
                    (xfd::%run-xslt xslt-sets)
                    (xfd::%with-wrapped (xsd:validate-instance
                                         (lambda (real)
                                           (lambda (node vocabularies &rest keys)
                                             (let ((xfd::*case* (symbol-value (xfd::%test-symbol "*QT3-CURRENT-CASE-NAME*"))))
                                               (apply real node vocabularies keys)))))
                      (xfd::%run-qt3 qt3-files))))
    (reverse *rows*)))

(defun %xsd-control ()
  (let ((*rows* '()))
    (%reversed-findings (lambda () (%judging-xsd #'xfd::%run-inline)))
    (count-if-not (lambda (r) (member (third r) '(:agree :partial-mode))) *rows*)))

;;; ── :DTD ─────────────────────────────────────────────────────────────

(defun %dtd-case (path)
  "(values TREE-VALID TREE-FIRST PARTIAL) for the document at PATH, or NIL
   when it does not parse (not-wf: nothing to compare)."
  (multiple-value-bind (doc model)
      (handler-case (dom::parse-with-dtd-model path) (error () (return-from %dtd-case nil)))
    (let* ((oracle (handler-case (dom::dtd-validate doc model) (error (e) (list :refused e))))
           (partial (%partial (lambda () (xsd:partial-validate doc model)))))
      (if (and (consp oracle) (eq (first oracle) :refused))
          (values :refused nil partial)
          (values (null oracle)
                  (and oracle (list (dom::dv-constraint (first oracle)) (dom::dv-message (first oracle))))
                  partial)))))

(defun run-dtd (&key (types '("valid" "invalid" "error" "not-wf")))
  "The :DTD suite judged; returns the rows."
  (let ((*rows* '()))
    (dolist (test (xmlconf::catalog))
      (when (and (not (xmlconf::applicability test)) (member (getf test :type) types :test #'equal))
        (multiple-value-bind (valid first partial) (%dtd-case (pathname (getf test :path)))
          (cond ((null partial) (%note :dtd (getf test :id) :not-parsed nil nil))
                ((eq valid :refused) (%note :dtd (getf test :id) :oracle-refused nil nil))
                (t (%note :dtd (getf test :id) (%class valid first partial) first partial))))))
    (reverse *rows*)))

(defun %dtd-control ()
  (let ((rows (%reversed-findings (lambda () (run-dtd :types '("invalid"))))))
    (count-if-not (lambda (r) (member (third r) '(:agree :not-parsed :oracle-refused))) rows)))

;;; ── The report ───────────────────────────────────────────────────────

(defun %report (rows stream)
  (let ((counts (make-hash-table :test 'equal)) (disagreements 0))
    (dolist (row rows)
      (destructuring-bind (suite case class tree partial) row
        (incf (gethash (list suite (if (consp class) (format nil "~{~a~^-~}" class) class)) counts 0))
        (unless (member class '(:agree :partial-mode :not-parsed :oracle-refused))
          (incf disagreements)
          (format stream "~&PVD-DISAGREE ~(~a~) ~a ~s~%  tree    ~s~%  partial ~s~%" suite case class tree partial))))
    (let ((lines '()))
      (maphash (lambda (k v) (push (cons k v) lines)) counts)
      (dolist (line (sort lines #'string< :key (lambda (l) (format nil "~s" (car l)))))
        (format stream "~&PVD ~{~(~a~)~^ ~} ~d~%" (car line) (cdr line))))
    disagreements))

(defun run (&key (stream *standard-output*) (suites '(:xsd :dtd)))
  "The controls, then SUITES judged: (values DISAGREEMENTS CONTROL), every
   disagreement printed. A control of 0 is no evidence, and is said so."
  (let ((control (+ (if (member :xsd suites) (%xsd-control) 0)
                    (if (member :dtd suites) (%dtd-control) 0))))
    (format stream "~&PVD-CONTROL findings reversed: ~d disagreements (must be above 0)~%" control)
    (let ((disagreements 0))
      (when (member :xsd suites) (incf disagreements (%report (run-xsd) stream)))
      (when (member :dtd suites) (incf disagreements (%report (run-dtd) stream)))
      (format stream "~&PVD-TOTAL ~d disagreements~%" disagreements)
      (values disagreements control))))

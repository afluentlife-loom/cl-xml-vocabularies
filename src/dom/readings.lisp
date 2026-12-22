;;;; readings.lisp — the one switch for readings beyond the REC
;;;;
;;;; Some documents and test cases expect behaviour a Recommendation does
;;;; not give. David's rule for them (2026-10-16, on QT3
;;;; Serialization-html-57): "if its in the tests someone will expect that
;;;; behaviour but we should warn. have a strict flag that rejects it
;;;; perhaps". So each such reading is ON by default, signals a
;;;; READING-BEYOND-THE-REC warning naming the sentence it goes past, and is
;;;; refused — the REC's answer, or its error — under ONE engine-wide flag,
;;;; *STRICT-READINGS*.
;;;;
;;;; ONE flag rather than one per reading: a caller asking for strictness
;;;; asks for the REC everywhere, and two switches would let a strict
;;;; configuration miss the reading it did not know about. A reading keeps
;;;; its own door (where it is decided) and may keep a narrower override,
;;;; but the default of every override is this flag. The readings today:
;;;;
;;;;   - HTML's named character references for an undeclared entity under a
;;;;     listed public DOCTYPE (undeclared-entities.lisp; override
;;;;     *UNDECLARED-ENTITIES*);
;;;;   - case-insensitive suppress-indentation names in a namespace other
;;;;     than XHTML under the html/xhtml methods at html-version 5.0
;;;;     (%SUPPRESS-INDENTATION-MATCH-P, piece-xml.lisp);
;;;;   - $options keys the test suites use for draft ones, recognized under
;;;;     spec:fn-40#options “Options” (a): `trusted' for trust-external, `strip-space-2684'
;;;;     for strip-space (FN::%OPTIONS-MAP, fn40-options.lisp; X44a);
;;;;   - an $options key the draft dropped, recognized with no effect under
;;;;     the same clause (a): fn:build-uri's `unc-path'
;;;;     (FN::+RECOGNIZED-DROPPED-OPTIONS+; internal record of 2026-11-16, decision of 2026-11-16);
;;;;   - fn:civil-timezone's default place read as UTC on a machine with
;;;;     neither $TZ nor /etc/localtime, as glibc reads it
;;;;     (EVAL::DEFAULT-PLACE-UTC-READING, src/eval/tz.lisp; TZ-F6);
;;;;   - XQuery's %constructor on a record declaration, the draft of 13
;;;;     October 2026's annotation, read past now that every labeled record
;;;;     declares its constructor (XQ::CONSTRUCTOR-ANNOTATION-READING,
;;;;     src/xquery/ast.lisp; internal record of 2026-11-05 S1) — since internal record of 2026-12-15 ONLY when the
;;;;     reading switch constructor-annotation=read-past is named (opt-in,
;;;;     and not conforming); by default, and in every bundle, XQST0045.
;;;;
;;;; THE OTHER KIND (decision #3, 2026-10-19: "under *strict-readings* every
;;;; answer is one the REC endorses, or a refusal"): a REC feature the engine
;;;; SKIPS while still answering — it reads past the construct and answers as
;;;; if it were absent. Each is a row of +SKIPPED-REC-FEATURES+ and signals a
;;;; SKIPPED-REC-FEATURE through SIGNAL-SKIPPED-REC-FEATURE, which warns under
;;;; NIL and, under T, refuses with the row's engine-defined code. Both kinds
;;;; are a BEYOND-THE-REC, so one handler can muffle or catch either.

(in-package #:cl-xml-vocabularies/dom)

(defvar *strict-readings* nil
  "NIL (the default): a reading beyond the REC that a test suite or real
   documents expect is applied, with a READING-BEYOND-THE-REC warning, and a
   REC feature the engine skips is read past with a SKIPPED-REC-FEATURE
   warning. T: every such reading is refused — the Recommendation's answer,
   or its error where it defines one — and so is every skipped feature, with
   its row's code (+SKIPPED-REC-FEATURES+). See readings.lisp's header.")

(define-condition beyond-the-rec (warning)
  ()
  (:documentation
   "The superclass of both kinds of answer the REC does not endorse:
    READING-BEYOND-THE-REC (a reading past a REC sentence) and
    SKIPPED-REC-FEATURE (a REC feature read past as if absent). Muffle this
    class to silence both; bind *STRICT-READINGS* to T to refuse both."))

(define-condition reading-beyond-the-rec (beyond-the-rec)
  ()
  (:documentation
   "The superclass of every warning that a reading beyond the REC was
    applied (*STRICT-READINGS* NIL). Muffle this class to silence them all;
    bind *STRICT-READINGS* to T to refuse them all."))

;;; ------------------------------------------------------------------
;;; Skipped REC features
;;; ------------------------------------------------------------------

(defparameter +skipped-rec-features+
  ;; The first row, :xsd-assertions (XSD 1.1 assertions read past, code
  ;; CXSR0001; 2026-10-18), is retired: internal record of 2026-11-24 evaluates them.
  '((:xsd-identity-constraint-paths
     :feature "XSD identity constraints whose selector or field is outside the restricted XPath, or whose prefix or refer does not resolve, or whose refer names no key or unique"
     ;; (SPEC-KEY ANCHOR-ID): tools/spec-queries.lisp's keys and the ids of
     ;; the sections in specs/, XSD 1.1 Part 1 §3.11.6.2 Selector Value OK
     ;; and XSD 1.1 Part 1 §3.11.6.3 Fields Value OK
     :sections ((:xsd-11-1 "sec-c-selector-xpath") (:xsd-11-1 "sec-c-fields-xpaths"))
     :condition "CL-XML-VOCABULARIES/XSD:UNREAD-IDENTITY-CONSTRAINT"
     :code "CXSR0002")
    (:xsd-identity-constraint-xmlns-steps
     :feature "XSD identity constraints whose selector or field has a step in the xmlns namespace, which selects nothing (checked as written)"
     ;; 3.11.6.2 Selector Value OK, 3.11.6.3 Fields Value OK
     :sections ((:xsd-11-1 "sec-c-selector-xpath") (:xsd-11-1 "sec-c-fields-xpaths"))
     :condition "CL-XML-VOCABULARIES/XSD:XMLNS-IDENTITY-CONSTRAINT-STEP"
     :code "CXSR0003"))
  "THE TABLE of REC features the engine skips while still answering: one row
   per feature, (KEY :feature TEXT :sections ((SPEC ANCHOR) …) :condition
   QUALIFIED-CLASS-NAME :code CODE). KEY is what the row's condition carries
   (SKIPPED-REC-FEATURE-KEY); :CONDITION names the SKIPPED-REC-FEATURE
   subclass signalled where the feature is read past (a string: the class
   lives in a system loaded after this one); :CODE is the engine-defined code
   *STRICT-READINGS* refuses it with, declared in eval/spec-codes.lisp's :CX
   family — the W3C defines no code for `this processor does not implement
   that'. The drift guard in test/xqueryx-tests.lisp
   (TEST-SKIPPED-REC-FEATURE-TABLE) holds the table and the condition class
   tree to one set, and every row to a pin.")

(defun skipped-rec-feature-row (key)
  "The row of +SKIPPED-REC-FEATURES+ for KEY, as its plist, or NIL."
  (rest (assoc key +skipped-rec-features+)))

(define-condition skipped-rec-feature (beyond-the-rec)
  ((key :initarg :key :reader skipped-rec-feature-key))
  (:documentation
   "The superclass of every warning that a REC feature was read past as if
    absent (*STRICT-READINGS* NIL). Each subclass is the condition of one
    row of +SKIPPED-REC-FEATURES+, and supplies that row's KEY as a default
    initarg. Signal it through SIGNAL-SKIPPED-REC-FEATURE, never WARN."))

(define-condition skipped-rec-feature-refused (error)
  ((condition :initarg :condition :reader skipped-rec-feature-refused-condition)
   (code :initarg :code :reader skipped-rec-feature-refused-code))
  (:report
   (lambda (c stream)
     (let* ((warning (skipped-rec-feature-refused-condition c))
            (row (skipped-rec-feature-row (skipped-rec-feature-key warning))))
       (format stream "[~a] ~a (~{~a~^, ~}) is not implemented, and *STRICT-READINGS* refuses ~
                       what would be answered without it: ~a"
               (skipped-rec-feature-refused-code c)
               (getf row :feature)
               (mapcar (lambda (s) (format nil "~(~a~) #~a" (first s) (second s)))
                       (getf row :sections))
               warning))))
  (:documentation
   "The refusal of a skipped REC feature under *STRICT-READINGS*: carries the
    SKIPPED-REC-FEATURE it would have warned with and its row's code."))

(defun signal-skipped-rec-feature (type &rest initargs)
  "THE DOOR of every skipped REC feature: make the SKIPPED-REC-FEATURE of
   TYPE from INITARGS; under *STRICT-READINGS* refuse with its row's code
   (SKIPPED-REC-FEATURE-REFUSED), otherwise WARN with it — the warning it
   always was."
  (let ((c (apply #'make-condition type initargs)))
    (if *strict-readings*
        (error 'skipped-rec-feature-refused
               :condition c
               :code (getf (skipped-rec-feature-row (skipped-rec-feature-key c)) :code))
        (warn c))))

(define-condition suppress-indentation-case-reading (reading-beyond-the-rec)
  ((name :initarg :name :reader suppress-indentation-case-reading-name)
   (element :initarg :element :reader suppress-indentation-case-reading-element))
  (:report
   (lambda (c stream)
     (destructuring-bind (uri . local) (suppress-indentation-case-reading-element c)
       (format stream "suppress-indentation: ~A matched Q{~A}~A without regard to case — beyond ~
                       Serialization 3.1 §7.4.3 / 4.0, which matches local parts without regard to ~
                       case only between no-namespace names, or (html-version 5.0) a no-namespace and ~
                       an XHTML name; *STRICT-READINGS* refuses it"
               (let ((n (suppress-indentation-case-reading-name c))) (format nil "Q{~A}~A" (car n) (cdr n)))
               uri local))))
  (:documentation
   "Signalled once per suppress-indentation list and member when that
    member matched an element of its own (non-XHTML) namespace only by
    ignoring case: QT3/QT4 Serialization-html-57's `math:MROW' for MathML's
    mrow."))

(define-condition corpus-option-key-reading (reading-beyond-the-rec)
  ((function :initarg :function :reader corpus-option-key-function)
   (key :initarg :key :reader corpus-option-key-key)
   (draft-key :initarg :draft-key :reader corpus-option-key-draft-key))
  (:report
   (lambda (c stream)
     (format stream "~A: the option ~S, which spec:fn-40#options “Options” does not describe, was read as the draft's ~S ~
                     — a key this implementation recognizes (its clause (a)) because the QT4 and XSLT 4.0 ~
                     test suites use it; *STRICT-READINGS* refuses it (err:XPTY0004)"
             (corpus-option-key-function c) (corpus-option-key-key c) (corpus-option-key-draft-key c))))
  (:documentation
   "Signalled once per call and key when an $options map used a corpus key
    for a draft one (FN::+CORPUS-OPTION-ALIASES+: `trusted' for
    trust-external, `strip-space-2684' for strip-space; X44a)."))

(define-condition dropped-option-key-reading (reading-beyond-the-rec)
  ((function :initarg :function :reader dropped-option-key-function)
   (key :initarg :key :reader dropped-option-key-key))
  (:report
   (lambda (c stream)
     (format stream "~A: the option ~S, which the draft dropped and spec:fn-40#options “Options” therefore does not ~
                     describe, is a key this implementation recognizes (its clause (a)) and has no effect — the ~
                     QT4 test suite still passes it; *STRICT-READINGS* refuses it (err:XPTY0004)"
             (dropped-option-key-function c) (dropped-option-key-key c))))
  (:documentation
   "Signalled once per call and key when an $options map gave a key the
    draft once described for the function and has dropped
    (FN::+RECOGNIZED-DROPPED-OPTIONS+: fn:build-uri's `unc-path', dropped by
    the draft of 11 November 2026; internal record of 2026-11-16, decision of 2026-11-16)."))

;;;; builtins-tests.lisp — Smoke tests for *builtin-registry* content.
;;;;
;;;; Verifies three classes of invariant:
;;;;   1. Every expected built-in type is registered and findable.
;;;;   2. Base-type chains walk correctly to xs:anyType.
;;;;   3. Facets are readable — both directly declared and inherited
;;;;      through XSD-FACET-EFFECTIVE.
;;;;
;;;; Minimal harness inline — no test framework dependency. One
;;;; assertion helper, a case runner, a counter.

(in-package #:cl-xml-vocabularies/xsd-test)

(defvar *pass* 0)
(defvar *fail* 0)
(defvar *failures* nil)

;; Per-case records for the gate (internal record of 2026-11-11, decision of 2026-11-11): the protocol of
;; test/harness.lisp's *CASE-OBSERVER*, which this system cannot load — it
;; depends on cl-xml-vocabularies/xsd alone, and runs in a gate before the
;; test system is loaded — so RUN-XSD-TESTS takes the observer as an argument.
(defvar *case-records* :off
  "The run's records, newest first, while RUN-XSD-TESTS collects for an
   observer: a passing case's id, or (ID :FAIL NIL NIL). :OFF otherwise,
   when NOTE-CASE does nothing.")

(defvar *case-label-uses* nil
  "LABEL -> how many CHECKs have used it this run, while records are
   collected: a label checked again is the case `LABEL #N'.")

(defun note-case (label passed)
  "Record one CHECK's outcome under its id: LABEL, or `LABEL #N' for its
   N-th use in the run (seven labels were checked twice at internal record of 2026-11-11's
   base), so an id is unique within the suite and the same in every run."
  (when (listp *case-records*)
    (let* ((name (princ-to-string label))
           (n (incf (gethash name *case-label-uses* 0)))
           (id (if (= n 1) name (format nil "~a #~d" name n))))
      (push (if passed id (list id :fail nil nil)) *case-records*))))

(defun check (label actual expected)
  (if (equal actual expected)
      (progn (incf *pass*) (note-case label t) (format t "  ok   ~A~%" label))
      (progn
        (incf *fail*)
        (note-case label nil)
        (push (list label actual expected) *failures*)
        (format t "  FAIL ~A~%    want: ~S~%    got:  ~S~%"
                label expected actual))))

(defun xt (local)
  "Shortcut: look up xs:LOCAL in the built-in registry."
  (xsd:find-type xsd:*builtin-registry* (xsd:xs-qname local)))

;;; ===================================================================
;;; Cases
;;; ===================================================================

(defun test-registration ()
  (format t "~%=== registration: every expected primitive / derived is present ===~%")
  ;; The 3 root types
  (check "xs:anyType registered"        (not (null (xt "anyType"))) t)
  (check "xs:anySimpleType registered"  (not (null (xt "anySimpleType"))) t)
  (check "xs:anyAtomicType registered"  (not (null (xt "anyAtomicType"))) t)
  ;; 19 primitives
  (dolist (name '("string" "boolean" "decimal" "float" "double"
                  "duration" "dateTime" "time" "date"
                  "gYearMonth" "gYear" "gMonthDay" "gDay" "gMonth"
                  "hexBinary" "base64Binary" "anyURI"
                  "QName" "NOTATION"))
    (check (format nil "primitive xs:~A registered" name)
           (not (null (xt name))) t))
  ;; string-family derived
  (dolist (name '("normalizedString" "token" "language"
                  "NMTOKEN" "Name" "NCName" "ID" "IDREF" "ENTITY"))
    (check (format nil "derived xs:~A registered" name)
           (not (null (xt name))) t))
  ;; numeric derived
  (dolist (name '("integer"
                  "nonPositiveInteger" "negativeInteger"
                  "long" "int" "short" "byte"
                  "nonNegativeInteger"
                  "unsignedLong" "unsignedInt" "unsignedShort" "unsignedByte"
                  "positiveInteger"))
    (check (format nil "derived xs:~A registered" name)
           (not (null (xt name))) t))
  ;; duration/dateTime derived + 1.1
  (dolist (name '("yearMonthDuration" "dayTimeDuration" "dateTimeStamp"))
    (check (format nil "derived xs:~A registered" name)
           (not (null (xt name))) t))
  ;; list-variety
  (dolist (name '("IDREFS" "ENTITIES" "NMTOKENS"))
    (check (format nil "list-type xs:~A registered" name)
           (not (null (xt name))) t)))

(defun test-base-chains ()
  (format t "~%=== base-chain: derivation walks up to xs:anyType ===~%")
  ;; xs:positiveInteger → xs:nonNegativeInteger → xs:integer → xs:decimal → xs:anyAtomicType → xs:anySimpleType → xs:anyType
  (check "positiveInteger chain length is 7"
         (length (xsd:xsd-base-chain (xt "positiveInteger")))
         7)
  ;; xs:NCName → xs:Name → xs:token → xs:normalizedString → xs:string → ... → xs:anyType
  (check "NCName chain length is 8"
         (length (xsd:xsd-base-chain (xt "NCName")))
         8)
  ;; xs:anyType is the root
  (check "anyType base is NIL" (xsd:xsd-type-base (xt "anyType")) nil))

(defun test-subtype-queries ()
  (format t "~%=== subtype-p queries ===~%")
  (check "positiveInteger IS subtype of integer"
         (xsd:xsd-subtype-p (xt "positiveInteger") (xt "integer")) t)
  (check "positiveInteger IS subtype of decimal"
         (xsd:xsd-subtype-p (xt "positiveInteger") (xt "decimal")) t)
  (check "positiveInteger IS subtype of anyAtomicType"
         (xsd:xsd-subtype-p (xt "positiveInteger") (xt "anyAtomicType")) t)
  (check "positiveInteger IS subtype of anyType"
         (xsd:xsd-subtype-p (xt "positiveInteger") (xt "anyType")) t)
  (check "integer IS NOT subtype of positiveInteger"
         (xsd:xsd-subtype-p (xt "integer") (xt "positiveInteger")) nil)
  (check "string IS NOT subtype of integer"
         (xsd:xsd-subtype-p (xt "string") (xt "integer")) nil)
  (check "identity: integer IS subtype of itself"
         (xsd:xsd-subtype-p (xt "integer") (xt "integer")) t))

(defun test-facets ()
  (format t "~%=== facets: direct and inherited ===~%")
  ;; Directly-declared facets
  (check "xs:int max-inclusive = 2147483647"
         (cdr (assoc :max-inclusive
                     (xsd:xsd-atomic-type-facets (xt "int"))))
         2147483647)
  (check "xs:positiveInteger min-inclusive = 1"
         (cdr (assoc :min-inclusive
                     (xsd:xsd-atomic-type-facets (xt "positiveInteger"))))
         1)
  (check "xs:string white-space = preserve"
         (cdr (assoc :white-space
                     (xsd:xsd-atomic-type-facets (xt "string"))))
         "preserve")
  ;; Effective (walks up the chain)
  (check "effective: xs:positiveInteger fraction-digits (inherited from xs:integer) = 0"
         (xsd:xsd-facet-effective (xt "positiveInteger") :fraction-digits)
         0)
  (check "effective: xs:int pattern (inherited from xs:integer)"
         (xsd:xsd-facet-effective (xt "int") :pattern)
         "[\\-+]?[0-9]+")
  (check "effective: xs:NCName white-space (inherited from xs:token)"
         (xsd:xsd-facet-effective (xt "NCName") :white-space)
         "collapse"))

(defun test-list-types ()
  (format t "~%=== list-variety: item-type wiring ===~%")
  (let ((idrefs (xt "IDREFS")))
    (check "xs:IDREFS variety = :list"
           (xsd:xsd-simple-type-variety idrefs) :list)
    (check "xs:IDREFS item-type = xs:IDREF (by identity)"
           (xsd:xsd-list-type-item-type idrefs) (xt "IDREF"))))

(defun test-identity ()
  (format t "~%=== identity: repeated lookup returns the same object ===~%")
  (check "find-type idempotent — same EQ object"
         (eq (xt "integer") (xt "integer")) t)
  (check "registry uses EQUAL on qname — different cons cells still match"
         (eq (xsd:find-type xsd:*builtin-registry*
                            (xsd:make-qname xsd::+xs-uri+ "integer"))
             (xsd:find-type xsd:*builtin-registry*
                            (xsd:make-qname xsd::+xs-uri+ "integer")))
         t))

(defun test-rewalk-identity ()
  "A schema FILE walked twice keeps ONE canonical type object per name
   (XSD:REGISTER-TOP-LEVEL-TYPE, 2026-10-08): every walk merges into the
   namespace's vocabulary, and a value stamped under the first walk is
   compared by EQ with what a name resolves to after the second (QT3
   cbcl-module-001 counted 4 of 5 once an earlier case had imported its
   schema). An atomic restriction, a restriction of an inline base, and a
   union."
  (format t "~%=== identity: a re-walk of one schema file keeps one type per name ===~%")
  (let* ((path (asdf:system-relative-pathname :cl-xml-vocabularies "test/xsd/inline-restriction-base.xsd"))
         (v1 (xsd:walk-xsd-pathname path))
         (first-walk (mapcar (lambda (name)
                               (cons name (xsd::ensure-vocab-canonical-type
                                           (gethash name (xsd:xsd-vocabulary-simple-types v1)) v1)))
                             '("keyword" "bounded" "modes")))
         (v2 (xsd:walk-xsd-pathname path)))
    (loop for (name . c1) in first-walk
          for c2 = (xsd::ensure-vocab-canonical-type
                    (gethash name (xsd:xsd-vocabulary-simple-types v2)) v2)
          do (check (format nil "re-walk keeps the canonical type of ~a (EQ)" name)
                    (and c1 (eq c1 c2) t) t))))

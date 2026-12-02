;;;; atomic-types.lisp — the lean shared XDM atomic-type spine.
;;;;
;;;; The single source of truth for XDM atomic *type identity*: the
;;;; xs:anyAtomicType derivation tree, each type's primitive, and a
;;;; canonical keyword alias. It has NO dependency on the runtime type
;;;; module (/types) or the schema module (/xsd) — both build on IT
;;;; (option B2): /types' xpath-type-of consults it for identity + subtype
;;;; tests; /xsd layers facets/validators/parsers onto the same spine.
;;;;
;;;; It deliberately holds only IDENTITY (name, base, primitive, keyword).
;;;; The value->type mapping stays in /types (it alone knows the CL
;;;; carriers — integers, the xpath-decimal struct, the dt: classes);
;;;; the spine just answers "what is xs:int's primitive / is it a subtype
;;;; of xs:decimal / what keyword names it".
;;;;
;;;; The built-in table is ported verbatim from /xsd's already-populated
;;;; *builtin-registry* (populate-builtin-types) so the two cannot drift,
;;;; plus XDM's xs:untypedAtomic (an XDM addition, not an XSD built-in).

(defpackage #:cl-xml-vocabularies/atomic-types
  (:use #:cl)
  (:export #:atype #:atype-p #:atype-name #:atype-base #:atype-primitive
           #:find-atype #:atomic-type-name-p
           #:atype-keyword #:keyword->atype
           #:subtype-of-p #:primitive-of #:supertypes #:all-atype-names
           #:+any-atomic-type+))

(in-package #:cl-xml-vocabularies/atomic-types)

(defstruct (atype (:constructor %make-atype (name)))
  (name "" :type string :read-only t)  ; XSD local name, case-preserved
  (base nil)                           ; parent atype, or NIL at the root
  (primitive nil))                     ; the primitive atype this reduces to

(defparameter *builtin-spine*
  ;; (name base primitive) — verbatim from /xsd *builtin-registry*,
  ;; plus untypedAtomic. Base/primitive are names; resolved to structs below.
  '(("anyAtomicType"      nil                  nil)
    ("untypedAtomic"      "anyAtomicType"      "untypedAtomic")
    ;; string family
    ("string"             "anyAtomicType"      "string")
    ("normalizedString"   "string"             "string")
    ("token"              "normalizedString"   "string")
    ("language"           "token"              "string")
    ("NMTOKEN"            "token"              "string")
    ("Name"               "token"              "string")
    ("NCName"             "Name"               "string")
    ("ID"                 "NCName"             "string")
    ("IDREF"              "NCName"             "string")
    ("ENTITY"             "NCName"             "string")
    ;; boolean
    ("boolean"            "anyAtomicType"      "boolean")
    ;; numeric tower
    ("decimal"            "anyAtomicType"      "decimal")
    ("integer"            "decimal"            "decimal")
    ("long"               "integer"            "decimal")
    ("int"                "long"               "decimal")
    ("short"              "int"                "decimal")
    ("byte"               "short"              "decimal")
    ("nonNegativeInteger" "integer"            "decimal")
    ("unsignedLong"       "nonNegativeInteger" "decimal")
    ("unsignedInt"        "unsignedLong"       "decimal")
    ("unsignedShort"      "unsignedInt"        "decimal")
    ("unsignedByte"       "unsignedShort"      "decimal")
    ("positiveInteger"    "nonNegativeInteger" "decimal")
    ("nonPositiveInteger" "integer"            "decimal")
    ("negativeInteger"    "nonPositiveInteger" "decimal")
    ("double"             "anyAtomicType"      "double")
    ("float"              "anyAtomicType"      "float")
    ;; date/time family
    ("dateTime"           "anyAtomicType"      "dateTime")
    ("dateTimeStamp"      "dateTime"           "dateTime")
    ("date"               "anyAtomicType"      "date")
    ("time"               "anyAtomicType"      "time")
    ("duration"           "anyAtomicType"      "duration")
    ("dayTimeDuration"    "duration"           "duration")
    ("yearMonthDuration"  "duration"           "duration")
    ("gDay"               "anyAtomicType"      "gDay")
    ("gMonth"             "anyAtomicType"      "gMonth")
    ("gMonthDay"          "anyAtomicType"      "gMonthDay")
    ("gYear"              "anyAtomicType"      "gYear")
    ("gYearMonth"         "anyAtomicType"      "gYearMonth")
    ;; binary / uri / qname / notation
    ("hexBinary"          "anyAtomicType"      "hexBinary")
    ("base64Binary"       "anyAtomicType"      "base64Binary")
    ("anyURI"             "anyAtomicType"      "anyURI")
    ("QName"              "anyAtomicType"      "QName")
    ("NOTATION"           "anyAtomicType"      "NOTATION"))
  "Authoritative XDM atomic type spine: (name base primitive).")

(defvar *by-name* (make-hash-table :test 'equal)
  "Local-name string -> ATYPE.")

(defvar *by-keyword* (make-hash-table :test 'eq)
  "Runtime keyword alias -> ATYPE (reverse of ATYPE-KEYWORD). A real table
   because the alias is the UPCASED name (:GYEARMONTH) and cannot be
   downcased back to the mixed-case local name (\"gYearMonth\").")

(defun find-atype (name)
  "ATYPE for local NAME (a string), or NIL."
  (values (gethash name *by-name*)))

(defun atype-keyword (a)
  "Canonical runtime keyword alias for ATYPE — the UPCASED local name in
   the keyword package (e.g. :INTEGER, :DATETIME, :ANYATOMICTYPE). This is
   exactly what xpath-type-of returns today, so the spine is a drop-in
   identity for it. Built from the stored name string, readtable-independent."
  (intern (string-upcase (atype-name (if (atype-p a) a (find-atype a)))) :keyword))

(defun %build-spine ()
  (clrhash *by-name*)
  (clrhash *by-keyword*)
  (dolist (row *builtin-spine*)                 ; pass 1: intern structs
    (setf (gethash (first row) *by-name*) (%make-atype (first row))))
  (dolist (row *builtin-spine*)                 ; pass 2: resolve pointers + keyword map
    (destructuring-bind (name base prim) row
      (let ((a (gethash name *by-name*)))
        (when (and base (null (gethash base *by-name*)))
          (error "atomic-types: dangling base ~S for ~S" base name))
        (when (and prim (null (gethash prim *by-name*)))
          (error "atomic-types: dangling primitive ~S for ~S" prim name))
        (setf (atype-base a)      (and base (gethash base *by-name*))
              (atype-primitive a) (and prim (gethash prim *by-name*))
              (gethash (atype-keyword a) *by-keyword*) a))))
  *by-name*)

(%build-spine)

(defparameter +any-atomic-type+ (find-atype "anyAtomicType")
  "The root of the XDM atomic type hierarchy.")

(defun keyword->atype (kw)
  "Inverse of ATYPE-KEYWORD via the reverse table."
  (values (gethash kw *by-keyword*)))

(defun supertypes (a)
  "Ancestors of A, immediate base first, up to (and including) anyAtomicType."
  (let ((a (if (atype-p a) a (find-atype a))))
    (loop for x = (and a (atype-base a)) then (atype-base x)
          while x collect x)))

(defun subtype-of-p (sub super)
  "True if SUB is SUPER, or derived from it (reflexive). Each argument is
   an ATYPE or a local-name string."
  (let ((sub   (if (atype-p sub) sub (find-atype sub)))
        (super (if (atype-p super) super (find-atype super))))
    (and sub super
         (loop for x = sub then (atype-base x)
               while x thereis (eq x super)))))

(defun primitive-of (a)
  "The primitive ATYPE that A reduces to (e.g. xs:int -> xs:decimal)."
  (let ((a (if (atype-p a) a (find-atype a))))
    (and a (atype-primitive a))))

(defun all-atype-names ()
  (sort (loop for k being the hash-keys of *by-name* collect k) #'string<))

(defun atomic-type-name-p (name)
  "True if NAME is a known XDM atomic type local name."
  (and (find-atype name) t))

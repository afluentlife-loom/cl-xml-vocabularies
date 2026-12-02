;;;; builtins.lisp — Seed *BUILTIN-REGISTRY* with XSD 1.1 built-in types.
;;;;
;;;; Structure:
;;;;
;;;;   xs:anyType (abstract root — every type derives from this)
;;;;     └── xs:anySimpleType (root of simple types)
;;;;           └── xs:anyAtomicType (root of atomic simple types)
;;;;                 ├── xs:string, xs:boolean, xs:decimal, xs:float,
;;;;                 │   xs:double, xs:duration, xs:dateTime, xs:time,
;;;;                 │   xs:date, xs:gYear[Month], xs:gMonth[Day],
;;;;                 │   xs:gDay, xs:hexBinary, xs:base64Binary,
;;;;                 │   xs:anyURI, xs:QName, xs:NOTATION
;;;;                 └── derived types (xs:integer, xs:NCName, etc.)
;;;;
;;;; Facets are declared where they're materially different from the
;;;; parent. An effective-facet query (XSD-FACET-EFFECTIVE) walks the
;;;; base chain — we don't duplicate inherited facets on every
;;;; descendant.
;;;;
;;;; Pattern / enumeration / white-space values are stored as their
;;;; lexical form (strings) — the walker will receive them the same
;;;; way, and the facet-validator layer will compile them once. This
;;;; module doesn't compile anything; it's declarative data only.

(in-package #:cl-xml-vocabularies/xsd)

;;; ===================================================================
;;; Construction helpers
;;; ===================================================================

(defun def-primitive (local &key base (facets nil))
  "Register a primitive xsd-atomic-type with LOCAL name. BASE defaults
   to xs:anyAtomicType if not given and LOCAL is not one of the root
   special cases. Returns the type object."
  (let* ((base-type (cond ((null base) nil)
                          ((stringp base) (find-type *builtin-registry*
                                                     (xs-qname base)))
                          (t base)))
         (type (make-instance 'xsd-atomic-type
                              :qname (xs-qname local)
                              :base base-type
                              :primitive nil          ; set below — primitives are their own primitive
                              :facets facets
                              :validators (compile-facets-for-type facets))))
    ;; A primitive IS its own primitive. The slot is reader-only in
    ;; the class, so use slot-value for the self-reference.
    (setf (slot-value type 'primitive) type)
    (register-type *builtin-registry* type)
    type))

(defun def-derived (local &key base (facets nil))
  "Register a derived-by-restriction xsd-atomic-type. BASE is the
   parent's local name (resolved against built-in registry). FACETS
   is an alist of (kind . value). Primitive is inherited from BASE."
  (let* ((base-type (if (stringp base)
                        (find-type *builtin-registry* (xs-qname base))
                        base)))
    (unless base-type
      (error "Can't create ~S — base type xs:~A not registered yet"
             local base))
    (let ((type (make-instance 'xsd-atomic-type
                               :qname (xs-qname local)
                               :base base-type
                               :primitive (if (typep base-type 'xsd-atomic-type)
                                              (xsd-atomic-type-primitive base-type)
                                              nil)
                               :facets facets
                               :validators (compile-facets-for-type facets))))
      (register-type *builtin-registry* type)
      type)))

(defun def-list-type (local &key item-type-local)
  "Register a list-variety built-in (e.g. xs:IDREFS). ITEM-TYPE-LOCAL
   is the local name of the atomic type each list entry must satisfy."
  (let* ((item (find-type *builtin-registry* (xs-qname item-type-local)))
         (any-simple (find-type *builtin-registry* (xs-qname "anySimpleType")))
         (type (make-instance 'xsd-list-type
                              :qname (xs-qname local)
                              :base any-simple
                              :item-type item)))
    (register-type *builtin-registry* type)
    type))

;;; ===================================================================
;;; The roots and primitives
;;; ===================================================================

(defun populate-builtin-types ()
  "(Re-)populate *BUILTIN-REGISTRY* with every XSD 1.1 built-in type.
   Safe to call more than once — each REGISTER-TYPE call replaces
   the prior binding for that QName, so reloading this file during
   development refreshes everything without dangling stale objects."

  ;; --- Roots (no base, or base = NIL) -----------------------------
  (let ((any-type
          (register-type *builtin-registry*
            (make-instance 'xsd-type
                           :qname (xs-qname "anyType")
                           :base nil
                           :annotation "Ur-type of all XSD types."))))
    ;; anySimpleType extends anyType
    (let ((any-simple
            (register-type *builtin-registry*
              (make-instance 'xsd-simple-type
                             :qname (xs-qname "anySimpleType")
                             :base any-type
                             :variety :atomic ; conventionally
                             :annotation
                             "Ur-type of all simple types."))))
      ;; anyAtomicType extends anySimpleType
      (register-type *builtin-registry*
        (make-instance 'xsd-atomic-type
                       :qname (xs-qname "anyAtomicType")
                       :base any-simple
                       :primitive nil
                       :annotation
                       "Ur-type of all atomic simple types."))))

  ;; Point anyAtomicType's primitive slot at itself (self-primitive
  ;; for the root). Mirrors what def-primitive does automatically.
  (let ((aat (find-type *builtin-registry* (xs-qname "anyAtomicType"))))
    (setf (slot-value aat 'primitive) aat)
    ;; xs:untypedAtomic — XDM's type for an unvalidated atomic value
    ;; (XPath 3.1 §2.5.4; XDM 3.1 §2.7.3), derived from anyAtomicType
    ;; with no lexical constraint of its own. Registered 2026-09-06 so
    ;; that [xsl:]type="xs:untypedAtomic" resolves to a type the
    ;; validator can stamp: XSLT 3.0 §25.4.1.2 — `validated against
    ;; the type xs:untypedAtomic, the effect is the same as specifying
    ;; [xsl:]type="xs:string" except that … the returned element or
    ;; attribute has a type annotation of xs:untypedAtomic. Validation
    ;; fails in the case of an element with element children'
    ;; (XSLT30TS validation-0108/0109). Not a cast target and not in
    ;; the derivation chain of any other builtin.
    (register-type *builtin-registry*
      (make-instance 'xsd-atomic-type
                     :qname (xs-qname "untypedAtomic")
                     :base aat
                     :primitive nil
                     :annotation "XDM's untyped atomic value type.")))

  ;; --- 19 primitives deriving from xs:anyAtomicType ---------------
  ;;
  ;; Each is its own primitive (def-primitive self-sets the slot).
  ;; Facets at this level capture the spec's pre-lexical-space
  ;; defaults: white-space for string subtypes, explicit-timezone
  ;; defaulting to :optional for dateTime family.

  (def-primitive "string"       :base "anyAtomicType"
                                :facets '((:white-space . "preserve")))
  (def-primitive "boolean"      :base "anyAtomicType"
                                :facets '((:white-space . "collapse")))
  (def-primitive "decimal"      :base "anyAtomicType"
                                :facets '((:white-space . "collapse")))
  (def-primitive "float"        :base "anyAtomicType"
                                :facets '((:white-space . "collapse")))
  (def-primitive "double"       :base "anyAtomicType"
                                :facets '((:white-space . "collapse")))
  (def-primitive "duration"     :base "anyAtomicType"
                                :facets '((:white-space . "collapse")))
  (def-primitive "dateTime"     :base "anyAtomicType"
                                :facets '((:white-space . "collapse")
                                          (:explicit-timezone . "optional")))
  (def-primitive "time"         :base "anyAtomicType"
                                :facets '((:white-space . "collapse")
                                          (:explicit-timezone . "optional")))
  (def-primitive "date"         :base "anyAtomicType"
                                :facets '((:white-space . "collapse")
                                          (:explicit-timezone . "optional")))
  (def-primitive "gYearMonth"   :base "anyAtomicType"
                                :facets '((:white-space . "collapse")
                                          (:explicit-timezone . "optional")))
  (def-primitive "gYear"        :base "anyAtomicType"
                                :facets '((:white-space . "collapse")
                                          (:explicit-timezone . "optional")))
  (def-primitive "gMonthDay"    :base "anyAtomicType"
                                :facets '((:white-space . "collapse")
                                          (:explicit-timezone . "optional")))
  (def-primitive "gDay"         :base "anyAtomicType"
                                :facets '((:white-space . "collapse")
                                          (:explicit-timezone . "optional")))
  (def-primitive "gMonth"       :base "anyAtomicType"
                                :facets '((:white-space . "collapse")
                                          (:explicit-timezone . "optional")))
  (def-primitive "hexBinary"    :base "anyAtomicType"
                                :facets '((:white-space . "collapse")))
  (def-primitive "base64Binary" :base "anyAtomicType"
                                :facets '((:white-space . "collapse")))
  (def-primitive "anyURI"       :base "anyAtomicType"
                                :facets '((:white-space . "collapse")))
  (def-primitive "QName"        :base "anyAtomicType"
                                :facets '((:white-space . "collapse")))
  (def-primitive "NOTATION"     :base "anyAtomicType"
                                :facets '((:white-space . "collapse")))

  ;; --- String-family derived types --------------------------------
  ;;
  ;; normalizedString narrows xs:string by replacing #x9/#xA/#xD
  ;; with spaces (whiteSpace=replace). token narrows further by
  ;; collapsing runs of whitespace (whiteSpace=collapse). The rest
  ;; are pattern-restricted subtypes of token.

  (def-derived "normalizedString" :base "string"
                                  :facets '((:white-space . "replace")))
  (def-derived "token"            :base "normalizedString"
                                  :facets '((:white-space . "collapse")))
  (def-derived "language"         :base "token"
                                  :facets '((:pattern . "[a-zA-Z]{1,8}(-[a-zA-Z0-9]{1,8})*")))
  (def-derived "NMTOKEN"          :base "token"
                                  :facets '((:pattern . "\\c+")))
  (def-derived "Name"             :base "token"
                                  :facets '((:pattern . "\\i\\c*")))
  (def-derived "NCName"           :base "Name"
                                  :facets '((:pattern . "[\\i-[:]][\\c-[:]]*")))
  (def-derived "ID"               :base "NCName")
  (def-derived "IDREF"            :base "NCName")
  (def-derived "ENTITY"           :base "NCName")

  ;; --- Numeric-family derived types -------------------------------
  ;;
  ;; integer fraction-digits=0 plus a pattern; from there the signed
  ;; and unsigned branches diverge with min/max-inclusive bounds.

  (def-derived "integer"             :base "decimal"
                                     :facets '((:fraction-digits . 0)
                                               (:pattern . "[\\-+]?[0-9]+")))

  (def-derived "nonPositiveInteger"  :base "integer"
                                     :facets '((:max-inclusive . 0)))
  (def-derived "negativeInteger"     :base "nonPositiveInteger"
                                     :facets '((:max-inclusive . -1)))

  (def-derived "long"                :base "integer"
                                     :facets '((:min-inclusive . -9223372036854775808)
                                               (:max-inclusive .  9223372036854775807)))
  (def-derived "int"                 :base "long"
                                     :facets '((:min-inclusive . -2147483648)
                                               (:max-inclusive .  2147483647)))
  (def-derived "short"               :base "int"
                                     :facets '((:min-inclusive . -32768)
                                               (:max-inclusive .  32767)))
  (def-derived "byte"                :base "short"
                                     :facets '((:min-inclusive . -128)
                                               (:max-inclusive .  127)))

  (def-derived "nonNegativeInteger"  :base "integer"
                                     :facets '((:min-inclusive . 0)))
  (def-derived "unsignedLong"        :base "nonNegativeInteger"
                                     :facets '((:max-inclusive . 18446744073709551615)))
  (def-derived "unsignedInt"         :base "unsignedLong"
                                     :facets '((:max-inclusive . 4294967295)))
  (def-derived "unsignedShort"       :base "unsignedInt"
                                     :facets '((:max-inclusive . 65535)))
  (def-derived "unsignedByte"        :base "unsignedShort"
                                     :facets '((:max-inclusive . 255)))
  (def-derived "positiveInteger"     :base "nonNegativeInteger"
                                     :facets '((:min-inclusive . 1)))

  ;; --- Duration / dateTime derived types --------------------------

  (def-derived "yearMonthDuration" :base "duration"
                                   :facets '((:pattern . "[^DT]*")))
  (def-derived "dayTimeDuration"   :base "duration"
                                   :facets '((:pattern . "[^YM]*(T.*)?")))
  ;; XSD 1.1:
  (def-derived "dateTimeStamp"     :base "dateTime"
                                   :facets '((:explicit-timezone . "required")))

  ;; --- List-variety built-ins -------------------------------------
  ;;
  ;; IDREFS, ENTITIES, NMTOKENS are space-separated lists of their
  ;; respective atomic types, each with minLength=1.

  (def-list-type "IDREFS"   :item-type-local "IDREF")
  (def-list-type "ENTITIES" :item-type-local "ENTITY")
  (def-list-type "NMTOKENS" :item-type-local "NMTOKEN")

  ;; --- Three xs: types every reader of this registry must find ----
  ;;
  ;; Registered 2026-10-14 (the H queue) so that fn:schema-type, an
  ;; annotation's lookup and a validate type find them as the others
  ;; (fn40-schema-types.lisp stood in for two until then):
  ;; - xs:untyped, spec:xdm-40#types-predefined “Types predefined outside of XML Schema”: `The type xs:untyped is used as the
  ;;   type annotation of an element node that has not been validated, or
  ;;   that has been validated in skip mode. It is classified as a complex
  ;;   type. The properties of xs:untyped are the same as the properties of
  ;;   xs:anyType except for the base type and name. The base type of
  ;;   xs:untyped is xs:anyType.' Nothing is VALIDATED against it: the
  ;;   XSLT compiler and the validate expression strip by its name.
  ;; - xs:numeric, the same section: `The type xs:numeric is defined as a
  ;;   union type whose members are xs:double, xs:float, and xs:decimal.'
  ;; - xs:error, XSD 1.1 Part 1 §3.16.7.3: `A Simple Type Definition for
  ;;   xs:error is present in every schema by definition', {variety}
  ;;   union, {member type definitions} `The empty sequence'.
  (let ((any-type (find-type *builtin-registry* (xs-qname "anyType")))
        (any-simple (find-type *builtin-registry* (xs-qname "anySimpleType"))))
    (register-type *builtin-registry*
      (make-instance 'xsd-complex-type
                     :qname (xs-qname "untyped")
                     :base any-type
                     :content-type :mixed
                     :annotation "XDM's type of an element no schema validated."))
    (register-type *builtin-registry*
      (make-instance 'xsd-union-type
                     :qname (xs-qname "numeric")
                     :base any-simple
                     :member-types (mapcar (lambda (local) (find-type *builtin-registry* (xs-qname local)))
                                           '("double" "float" "decimal"))
                     :annotation "XDM's union of the three numeric primitives."))
    (register-type *builtin-registry*
      (make-instance 'xsd-union-type
                     :qname (xs-qname "error")
                     :base any-simple
                     :member-types nil
                     :annotation "XDM's type with an empty value space.")))

  *builtin-registry*)

;;; Populate at load time — do it here so anyone who loads the xsd
;;; system finds a ready-to-use registry. Reload-friendly: re-running
;;; populate-builtin-types simply re-registers over the existing
;;; entries.
(populate-builtin-types)

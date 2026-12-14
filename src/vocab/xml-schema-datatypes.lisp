;;;; xml-schema-datatypes.lisp — XML Schema types and schema elements
;;;;
;;;; URI: http://www.w3.org/2001/XMLSchema
;;;; Conventional prefixes: xs (primary) and xsd (alias — registered
;;;; after the vocabulary definition so `#X(xsd:schema ...)` reads as
;;;; the same symbol set as `#X(xs:schema ...)`).
;;;;
;;;; Exports cover three concerns under one namespace:
;;;;   - Built-in datatype names (used in XPath 2.0/3.1 type
;;;;     expressions and as `base` values in XSD restrictions)
;;;;   - XSD 1.0 + 1.1 schema element names (used in s-xsd schemas)
;;;;   - XSD 1.0 + 1.1 schema attribute names
;;;;
;;;; Coverage target: XSD 1.1 spec (W3C Rec 2012). 1.1-specific
;;;; additions are flagged in comments.

(cl-xml-xmlns:define-xml-vocabulary xs
  :full-name "com.afluentlife.xs"
  :uri "http://www.w3.org/2001/XMLSchema"
  :exports (;; --- Built-in types: special ---
            "anyType" "anySimpleType" "anyAtomicType"
            "untyped" "untypedAtomic" "error"
            ;; --- Built-in types: primitive ---
            "string" "boolean" "decimal" "float" "double"
            "duration" "dateTime" "time" "date"
            "gYearMonth" "gYear" "gMonthDay" "gDay" "gMonth"
            "hexBinary" "base64Binary" "anyURI"
            "QName" "NOTATION"
            ;; --- Built-in types: derived from string ---
            "normalizedString" "token" "language"
            "NMTOKEN" "NMTOKENS"
            "Name" "NCName"
            "ID" "IDREF" "IDREFS"
            "ENTITY" "ENTITIES"
            ;; --- Built-in types: derived from decimal ---
            "integer"
            "nonPositiveInteger" "negativeInteger"
            "long" "int" "short" "byte"
            "nonNegativeInteger"
            "unsignedLong" "unsignedInt" "unsignedShort" "unsignedByte"
            "positiveInteger"
            ;; --- Built-in types: derived from duration/dateTime ---
            "yearMonthDuration" "dayTimeDuration" "dateTimeStamp"
            ;; --- Schema elements ---
            "schema" "element" "attribute"
            "complexType" "simpleType"
            "sequence" "choice" "all"
            "group" "attributeGroup"
            "restriction" "extension"
            "complexContent" "simpleContent"
            "enumeration" "pattern"
            "minInclusive" "maxInclusive"
            "minExclusive" "maxExclusive"
            "minLength" "maxLength" "length"
            "totalDigits" "fractionDigits" "whiteSpace"
            "list" "union"
            "annotation" "documentation" "appinfo"
            "import" "include" "redefine" "override"
            "notation"
            "key" "keyref" "unique" "selector" "field"
            "any" "anyAttribute"
            ;; --- XSD 1.1 elements ---
            "assert" "assertion" "alternative"
            "openContent" "defaultOpenContent"
            "explicitTimezone"
            ;; --- Schema attributes ---
            "name" "type" "ref" "use" "default" "fixed"
            "minOccurs" "maxOccurs" "nillable" "abstract"
            "substitutionGroup" "final" "block" "form"
            "targetNamespace" "version" "id"
            "base" "value" "mixed"
            "processContents" "namespace"
            "schemaLocation" "memberTypes" "itemType"
            "attributeFormDefault" "elementFormDefault"
            "blockDefault" "finalDefault"
            "xpath"
            ;; --- XSD 1.0 attributes missing from earlier list ---
            "public" "system"               ; xs:notation
            "refer"                          ; xs:keyref → xs:key
            ;; --- XSD 1.1 attributes ---
            "test"                           ; xs:assert, xs:alternative
            "xpathDefaultNamespace"          ; xs:schema / xs:assert / xs:alternative
            "defaultAttributes"              ; xs:schema
            "inheritable"                    ; xs:attribute
            "notQName" "notNamespace"        ; xs:any, xs:anyAttribute
            "appliesToEmpty"                 ; xs:defaultOpenContent
            "mode"))                         ; xs:openContent ("interleave" | "suffix")

;;; Register `xsd` as an alias prefix for the same URI. Saxon-style
;;; schemas prefer `xsd:` while Xerces-style prefer `xs:` — both
;;; read into the same symbol set. The vocabulary package stays the
;;; one created above; we just add a second entry in the prefix→
;;; package map so reading-package local-nicknames pick it up.
(cl-xml-xmlns:register-namespace
  "http://www.w3.org/2001/XMLSchema"
  ;; NECESSARY (internal record of 2026-11-19): this file's own DEFINE-XML-VOCABULARY above names its home
  (find-package "com.afluentlife.xs")
  :prefix "xsd")

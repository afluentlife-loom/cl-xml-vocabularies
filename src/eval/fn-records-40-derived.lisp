;;;; fn-records-40-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT.
;;;;
;;;; F&O 4.0's BUILT-IN NOMINAL RECORD TYPES, read out of the
;;;; document's own markup by tools/fn-records-40.xsl: Appendix C
;;;; enumerates them, each linked section defines one, (PREFIX LOCAL
;;;; SECTION-ANCHOR ((FIELD-NAME DECLARED-TYPE) ...)), fields in the
;;;; order the section's table declares them. DECLARED-TYPE is the
;;;; `Type:' text verbatim, a SequenceType that may name another of
;;;; these records. Read by EVAL::BUILTIN-RECORD-TYPES (issue #20
;;;; call 1, 2026-10-19).
;;;;
;;;; Re-generate with: tools/fn-records-40.sh

(in-package #:cl-xml-vocabularies/eval)

(defparameter *derived-fn-records-40*
  '(
  (:fn-40
   ;; 16 built-in named record types (Appendix C).
   ("fn" "array-sort-key-record" "array-sort-key-record" (("key" "(fn($member as item()*) as xs:anyAtomicType*)?") ("collation" "xs:string?") ("order" "enum('ascending', 'descending')?")))
   ("fn" "attribute-conversion-plan-record" "attribute-conversion-plan-record" (("type" "enum('integer', 'decimal', 'double', 'boolean', 'string', 'skip')?")))
   ("fn" "captured-group-record" "captured-group-record" (("value" "xs:string") ("position" "xs:integer") ("nr" "xs:integer") ("name" "xs:string?")))
   ("fn" "compiled-regex-record" "compiled-regex-record" (("pattern" "xs:string") ("flags" "xs:string") ("matches" "fn($s as xs:string) as xs:boolean") ("tokenize" "fn($s as xs:string) as xs:string*") ("replace" "fn($s as xs:string, $r as (xs:string | fn($m as xs:untypedAtomic, $g as map((xs:integer | xs:string), xs:untypedAtomic)) as item()?)?) as xs:string") ("analyze-string" "fn($s as xs:string) as element(fn:analyze-string-result)") ("matching-segments" "fn($s as xs:string) as fn:matching-segment-record*")))
   ("fn" "dateTime-record" "dateTime-record" (("year" "xs:integer?") ("month" "xs:integer?") ("day" "xs:integer?") ("hours" "xs:integer?") ("minutes" "xs:integer?") ("seconds" "xs:decimal?") ("timezone" "xs:dayTimeDuration?")))
   ("fn" "division-record" "division-record" (("quotient" "xs:decimal") ("remainder" "xs:decimal")))
   ("fn" "element-conversion-plan-record" "element-conversion-plan-record" (("layout" "enum('empty', 'empty-plus', 'simple', 'simple-plus', 'list', 'list-plus', 'record', 'sequence', 'mixed', 'xml', 'error', 'deep-skip')") ("child" "xs:string?") ("type" "enum('integer', 'decimal', 'double', 'boolean', 'string')?")))
   ("fn" "load-xquery-module-record" "load-xquery-module-record" (("variables" "map(xs:QName, item()*)") ("functions" "map(xs:QName, map(xs:integer, fn(*)))")))
   ("fn" "location-record" "location-record" (("system-id" "xs:anyURI?") ("public-id" "xs:string?") ("line-number" "xs:integer?") ("column-number" "xs:integer?")))
   ("fn" "matching-segment-record" "matching-segment-record" (("substring" "xs:string") ("position" "xs:integer") ("groups" "map((xs:integer | xs:string), fn:captured-group-record)")))
   ("fn" "parsed-csv-structure-record" "parsed-csv-structure-record" (("columns" "xs:string*") ("column-index" "map(xs:string,xs:integer)?") ("rows" "array(xs:string)*") ("get" "fn($r as xs:integer, $c as (xs:integer | xs:string)) as xs:string")))
   ("fn" "random-number-generator-record" "random-number-generator-record" (("number" "xs:double") ("next" "fn() as fn:random-number-generator-record") ("permute" "fn($s as item()*) as item()*") ("take" "fn($count as xs:nonNegativeInteger) as xs:double*")))
   ("fn" "schema-type-record" "schema-type-record" (("name" "xs:QName?") ("is-simple" "xs:boolean") ("base-type" "fn() as fn:schema-type-record?") ("primitive-type" "(fn() as fn:schema-type-record)?") ("variety" "enum(\"atomic\", \"list\", \"union\", \"empty\", \"simple\", \"element-only\", \"mixed\")?") ("members" "(fn() as fn:schema-type-record*)?") ("simple-content-type" "(fn() as fn:schema-type-record)?") ("matches" "(fn($v as xs:anyAtomicType) as xs:boolean)?") ("constructor" "(fn($v as xs:anyAtomicType?) as xs:anyAtomicType*)?")))
   ("fn" "sort-key-record" "sort-key-record" (("key" "(fn($item as item()) as xs:anyAtomicType*)?") ("collation" "xs:string?") ("order" "enum('ascending', 'descending')?")))
   ("fn" "uri-structure-record" "uri-structure-record" (("uri" "xs:string?") ("scheme" "xs:string?") ("absolute" "xs:boolean?") ("hierarchical" "xs:boolean?") ("authority" "xs:string?") ("userinfo" "xs:string?") ("host" "xs:string?") ("port" "xs:integer?") ("path" "xs:string?") ("query" "xs:string?") ("fragment" "xs:string?") ("path-segments" "xs:string*") ("query-parameters" "map(xs:string, xs:string*)?") ("filepath" "xs:string?")))
   ("fn" "validation-result-record" "validation-result-record" (("is-valid" "xs:boolean") ("typed-node" "xnode()?") ("error-details" "map(*)*")))
   )
   )
  "Alist of spec-key -> list of (PREFIX LOCAL SECTION-ANCHOR ((FIELD
   DECLARED-TYPE) ...)), one row per built-in record type F&O 4.0's
   Appendix C lists, derived from the tracked draft by
   tools/fn-records-40.xsl.")

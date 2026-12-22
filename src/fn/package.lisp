;;;; package.lisp — Implementation package for XPath core functions (fn:).

(defpackage #:cl-xml-vocabularies/fn
  (:use #:cl)
  ;; the coded raise (src/vocab/error-kind.lisp, internal record of 2026-12-01)
  (:import-from #:cl-xml-vocabularies/error-kind #:coded-error)
  (:local-nicknames
    (#:xm   #:cl-xml-vocabularies/xdm-map)
    (#:fn   #:|com.afluentlife.fn|)
    (#:xs   #:|com.afluentlife.xs|)
    (#:xn   #:cl-xml-vocabularies/xnum)
    (#:tm   #:cl-xml-vocabularies/typed-math)
    (#:seq  #:cl-xml-vocabularies/sequences)
    (#:xt   #:cl-xml-vocabularies/types)
    (#:rx   #:heddle)
    (#:text #:cl-xml-vocabularies/text)
    (#:xname #:cl-xml-vocabularies/xml-names)
    (#:host #:cl-xml-vocabularies/host))
  ;; NOTE: shadowing-import-from typed-math was attempted but reverted.
  ;; The fn:* module has CL idiom dependencies (fn:round's internal
  ;; precision math; fn:hours-from-time's modular arithmetic;
  ;; aggregate sum/avg precision tracking) that all need explicit
  ;; `cl:` prefixes for proper migration. Future migration should
  ;; do these one cluster at a time. The `tm:` prefix is available
  ;; for typed semantics where wanted.
  (:export
   ;; Function-item application chokepoint — exported 2026-08-07 so
   ;; the map:/array: HOFs coerce function items through the SAME
   ;; path as fn:sort/fn:for-each instead of funcalling the struct
   ;; raw (the gap-28 absent-function-track fix class).
   #:coerce-to-xpath-function
   ;; its F&O 4.0 sibling (XPath 4.0 function coercion), afl-f4 2026-10-11
   #:coerce-to-xpath-callback
   ;; …and the door a 3.1 function's callback takes by version (afl-b B3,
   ;; 2026-10-12)
   #:coerce-to-versioned-callback
   ;; what a record is, for fn:type-of and the evaluator (i414)
   #:record-annotation #:record-reference-p
   ;; a key callback the call door's wrapper has converted, and its key as
   ;; a list (internal record of 2026-11-09 S2: the bodies read it, they do not re-atomize it)
   #:converted-key-p #:converted-key-list
   ;; the one sort-by-keys owner (fn:sort, array:sort, and the 4.0
   ;; sort-by / sort-with), afl-f4 2026-10-11
   #:sort-by-key-specs #:sort-key-record-specs #:sort-with-comparators
   #:sort-key-less-p
   #:ensure-key-sequence
   ;; URI resource overrides + retrieval-URI registry (gap-30):
   ;; harnesses bind the overrides to map remote URIs onto local
   ;; fixtures; record-document-uri lets a harness register a
   ;; context document's retrieval URI for fn:document-uri.
   #:*uri-resource-overrides*
   #:*available-collections*
   ;; the shared resolver (2026-09-27): octets plus what the transport
   ;; said, for fn:, XInclude and any registered scheme handler
   #:retrieve-resource #:resource #:make-resource #:resource-p
   #:resource-octets #:resource-media-type #:resource-charset #:resource-uri
   #:handle-resource #:unparsed-text-decode
   #:text-fragment #:register-text-fragment-interpreter #:rfc5147-fragment
   #:text-fragment-error #:text-fragment-syntax-error #:text-fragment-unresolved
   #:uri-scheme-handler #:register-uri-scheme-handler #:find-uri-scheme-handler
   #:record-document-uri
   #:*sourced-document-validator*
   #:*analyze-string-result-annotator*
   #:*attribute-id-kind-fn*
   ;; Runtime environment (the single source of dynamic evaluator state)
   #:xpath-runtime
   #:make-xpath-runtime
   #:copy-xpath-runtime
   #:xpath-runtime-context-item
   #:xpath-runtime-context-position
   #:xpath-runtime-context-size
   #:xpath-runtime-variables
   #:xpath-runtime-implicit-timezone
   #:*default-implicit-timezone-minutes*
   #:get-implicit-timezone-minutes
   #:datetime-to-seconds-with-implicit-tz
   #:instant-pair-p #:instant-equal-p #:instant-less-p
   #:xpath-runtime-current-datetime
   #:xpath-runtime-xslt-current-node
   #:xpath-runtime-xslt-stylesheet
   #:xpath-runtime-xslt-source-document
   #:xpath-runtime-xslt-base-uri
   #:xpath-runtime-xslt-key-cache
   #:*xpath-runtime*
   #:with-xpath-context
   #:static-base-local-path
   #:static-base-uri-string
   #:xdm-uri
   #:note-available-document
   #:path-to-file-uri
   ;; The canonical full EBV (unwraps typed-value / xpath-decimal,
   ;; then delegates to xt:xpath-effective-boolean-value). Exported
   ;; 2026-06-12 so EBV consumers outside the fn module (predicate
   ;; evaluation, xsl:if/xsl:when tests) hit ONE chokepoint instead
   ;; of re-deriving value dispatch locally.
   #:effective-boolean-value
   ;; Focus accessors + absence sentinel — macros so the representation
   ;; can evolve without churning call sites (XPath 3.1 §2.1.2).
   #:+absent+
   #:+empty-context-value+
   #:focus-item
   #:focus-present-p
   #:focus-item-required
   #:ensure-focus
   ;; XPath 3.1 function-item value + accessors + dispatch
   #:xpath-function-item
   ;; The canonical lexical mapping for an XPath atomic value —
   ;; exported 2026-09-08 because it acquired a SECOND consumer.
   ;; SPARQL's TERM-LEXICAL-FORM catch-all was PRINC-TO-STRING, which
   ;; renders a CL double as "0.0d0", a ratio as "5/2", :false as
   ;; "FALSE" and an xpath-datetime as "#S(XPATH-DATETIME :YEAR …)" —
   ;; none of them lexical forms of anything. One producer, one namer,
   ;; the same reason the keyword→camelCase table moved down to
   ;; /types on 2026-08-31 (see SPARQL's XPATH-TYPE-TO-XSD-IRI).
   #:to-xpath-string
   ;; a runtime value as an error message names it: its lexical form and
   ;; type, never a Lisp print (internal record of 2026-11-01; every site S1 found calls it)
   #:message-value
   #:message-sequence-type   ; a type as a message names it (internal record of 2026-11-04 S2)
           #:message-function-reference ; a stored function name as a message names it (internal record of 2026-11-05 S1)
           #:message-eqname   ; an expanded name as a message names it (internal record of 2026-11-04; exported internal record of 2026-11-05 S5)
   #:xpath-function-item-p
   #:make-xpath-function-item
   #:xpath-function-item-name
   #:xpath-function-item-arity
   #:xpath-function-item-param-names
   #:xpath-function-item-param-types
   #:xpath-function-item-return-type
   #:xpath-function-item-body
   #:xpath-function-item-closure-env
   #:xpath-function-item-annotations
   #:xpath-function-item-updating
   #:xpath-function-item-equivalence
   #:invoke-function-item
   ;; The QName VALUE type. Exported because a QName is a value other
   ;; surfaces have to construct, not just read — XQuery's try/catch
   ;; binds $err:code as one (XQuery 3.1 §3.16 makes it an xs:QName,
   ;; not a string), and reaching in with `fn::` for a constructor is
   ;; how two representations of the same value start to drift.
   #:xpath-qname
   #:xpath-qname-p
   #:xpath-special-eq
   #:xpath-special-order
   #:binary-octets-less-p
   #:make-xpath-qname
   #:xpath-qname-namespace
   #:xpath-qname-local-name
   #:xpath-qname-prefix
   #:qname-lexical-form
   ;; fn:error's condition. Read by xslt:error-code-qname (the shared
   ;; error-code reader) and by XQuery's try/catch, which binds
   ;; $err:code / $err:description / $err:value straight off it.
   #:xpath-user-error
   #:xpath-user-error-code
   #:xpath-user-error-description
   #:xpath-user-error-value
   #:+xqt-errors-uri+
   ;; an encoding name's babel encoding, or NIL — fn:unparsed-text's
   ;; judgment, shared with EXPath Binary (intel-ex E2, 2026-10-23)
   #:babel-encoding-for-name
   ;; EXPath Binary 4.0's bin:infer-encoding judgment, shared with EXPath
   ;; File 4.0's read-text; and XML's Char test (intel-e40 X2, 2026-10-24)
   #:infer-octets-encoding #:xml-char-code-p
   ;; the widest a date/time picture's width modifier may ask for, a host's
   ;; cell (format-datetime.lisp; past it err:XPDY0130)
   #:*picture-width-limit*
   ;; the longest regular expression and the most capturing groups the
   ;; regex library is handed, a host's cells (regex.lisp, internal record of 2026-12-17; past
   ;; either err:XPDY0130)
   #:*regex-pattern-length-limit* #:*regex-capture-group-limit*
   ;; the host's one opt-in for code and documents it does not trust
   ;; (uri-schemes.lisp, internal record of 2026-12-15): every untrusted-input cell bound
   #:call-with-transform-untrusted-profile #:with-transform-untrusted-profile))

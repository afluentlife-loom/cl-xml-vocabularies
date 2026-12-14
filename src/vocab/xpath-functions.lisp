;;;; xpath-functions.lisp — XPath/XQuery core function library
;;;;
;;;; URI: http://www.w3.org/2005/xpath-functions
;;;; Conventional prefix: fn
;;;;
;;;; Complete function list from XPath and XQuery Functions and
;;;; Operators 3.1 (W3C Recommendation).

(cl-xml-xmlns:define-xml-vocabulary fn
  :full-name "com.afluentlife.fn"
  :uri "http://www.w3.org/2005/xpath-functions"
  :exports (;; --- Accessors ---
            "node-name" "nilled" "string" "data"
            "base-uri" "document-uri"
            ;; --- Errors and diagnostics ---
            "error" "trace"
            ;; --- Numeric ---
            "abs" "ceiling" "floor" "round" "round-half-to-even"
            "number"
            ;; --- Formatting ---
            "format-integer" "format-number"
            "format-dateTime" "format-date" "format-time"
            ;; --- String ---
            "codepoints-to-string" "string-to-codepoints"
            "compare" "codepoint-equal" "collation-key"
            "contains-token"
            "concat" "string-join"
            "substring" "string-length"
            "normalize-space" "normalize-unicode"
            "upper-case" "lower-case" "translate"
            "contains" "starts-with" "ends-with"
            "substring-before" "substring-after"
            ;; --- String: pattern matching ---
            "matches" "replace" "tokenize" "analyze-string"
            ;; --- URI ---
            "encode-for-uri" "iri-to-uri" "escape-html-uri"
            "resolve-uri"
            ;; --- Boolean ---
            "true" "false" "not" "boolean"
            ;; --- Duration/DateTime component extraction ---
            "years-from-duration" "months-from-duration"
            "days-from-duration" "hours-from-duration"
            "minutes-from-duration" "seconds-from-duration"
            "year-from-dateTime" "month-from-dateTime"
            "day-from-dateTime" "hours-from-dateTime"
            "minutes-from-dateTime" "seconds-from-dateTime"
            "timezone-from-dateTime"
            "year-from-date" "month-from-date"
            "day-from-date" "timezone-from-date"
            "hours-from-time" "minutes-from-time"
            "seconds-from-time" "timezone-from-time"
            ;; --- Duration/DateTime adjustment ---
            "adjust-dateTime-to-timezone"
            "adjust-date-to-timezone"
            "adjust-time-to-timezone"
            ;; --- Duration/DateTime construction ---
            "dateTime"
            ;; --- QName ---
            "resolve-QName" "QName"
            "prefix-from-QName" "local-name-from-QName"
            "namespace-uri-from-QName"
            "namespace-uri-for-prefix" "in-scope-prefixes"
            ;; --- Node ---
            "name" "local-name" "namespace-uri"
            "lang" "root" "path" "has-children"
            "innermost" "outermost"
            ;; --- Document ---
            "doc" "doc-available"
            "collection" "uri-collection"
            "stream-available"          ; XSLT 3.0 §18.1.3
            ;; --- Unparsed text ---
            "unparsed-text" "unparsed-text-lines"
            "unparsed-text-available"
            ;; --- Environment ---
            "environment-variable" "available-environment-variables"
            ;; --- Processor capabilities (XSLT 3.0 §18) ---
            "system-property" "available-system-properties"
            "function-available" "element-available" "type-available"
            ;; --- Parsing and serialization ---
            "parse-xml" "parse-xml-fragment" "serialize"
            "parse-json" "json-doc"
            "json-to-xml" "xml-to-json"
            "parse-ietf-date"
            ;; --- Context ---
            "position" "last" "current"
            "current-group" "current-grouping-key"
            "current-merge-group" "current-merge-key"   ; XSLT 3.0 §15.6
            "current-output-uri"
            "regex-group"
            "accumulator-before" "accumulator-after"
            "snapshot" "copy-of"
            "current-dateTime" "current-date" "current-time"
            "implicit-timezone"
            "default-collation" "default-language"
            "static-base-uri"
            ;; --- Identifiers ---
            "generate-id" "id" "idref" "element-with-id"
            ;; --- External resources ---
            "document" "doc" "doc-available" "collection"
            "unparsed-entity-uri" "unparsed-entity-public-id"
            "unparsed-text" "unparsed-text-available" "unparsed-text-lines"
            "key"
            ;; --- Higher-order functions ---
            "function-lookup" "function-name" "function-arity"
            "for-each" "filter"
            "fold-left" "fold-right" "for-each-pair"
            "sort" "apply"
            ;; --- Sequences ---
            "count" "avg" "max" "min" "sum"
            "head" "tail"
            "insert-before" "remove" "reverse" "subsequence"
            "unordered"
            "zero-or-one" "one-or-more" "exactly-one"
            "deep-equal"
            "empty" "exists"
            "distinct-values" "index-of"
            ;; --- XQuery ---
            "load-xquery-module"
            "random-number-generator"
            "transform"
            ;; --- F&O 4.0 (2026-09-21) ---
            ;; The namespace is the same in 4.0; 4.0 simply declares
            ;; more names in it, so the names belong here and the
            ;; VERSION gate lives at resolution (ENV-RESOLVE-FUNCTION),
            ;; not in the vocabulary.
            "identity" "void" "foot" "trunk" "items-at"
            "replicate" "insert-separator" "slice" "is-NaN"
            ;; graphemes and characters (afl-f4 F1, 2026-10-11)
            "graphemes" "characters" "char"
            ;; the sequence family (afl-f4 F2). spec:fn-40@2026-09-15#func-subsequence-where “fn:subsequence-where”,
            ;; which the draft of 13 October 2026 retired, is no longer declared: its
            ;; definition went (internal record of 2026-11-11), and a declared name has one
            ;; (SWIFT-EMIT::DECLARED-NOT-IMPLEMENTED is empty);
            ;; EVAL::+FN-RETIRED-BY-DRAFT+ still refuses the name as XPST0017
            "index-where" "take-while" "do-until" "while-do"
            "partition" "scan" "every" "some" "all-equal" "all-different"
            "duplicate-values" "starts-with-subsequence" "ends-with-subsequence"
            "contains-subsequence" "atomic-equal" "distinct-ordered-nodes" "siblings"
            ;; sorting (afl-f4 F3)
            "sort-by" "sort-with"
            ;; functions as values (afl-f4 F5)
            "op" "partial-apply" "type-of"
            ;; spec:fn-40#func-function-annotations “fn:function-annotations” (afl-fa FA1, 2026-10-17)
            "function-annotations"
            ;; numbers and strings (afl-f4 F6)
            "parse-integer" "divide-decimals" "pad-string" "expanded-QName"
            ;; --- F&O 4.0, the structured-data families (2026-10-12),
            ;; one line per family so that two queues adding names
            ;; meet on separate lines ---
            "decode-from-uri" "parse-uri" "build-uri"
            ;; spec:fn-40@2026-09-15#func-csv-to-arrays “fn:csv-to-arrays”, retired by the draft of
            ;; 13 October 2026, is no longer declared: its definition went
            ;; (internal record of 2026-11-11); EVAL::+FN-RETIRED-BY-DRAFT+ refuses the name
            "parse-csv" "csv-to-xml"
            "element-to-map-plan" "element-to-map" "map-to-element"
            "collation" "collation-available" "hash"
            "seconds" "build-dateTime" "parts-of-dateTime" "unix-dateTime" "civil-timezone"
            ;; the V queue (2026-10-12), one line per family
            "highest" "lowest"
            "parse-QName" "in-scope-namespaces" "transitive-closure"
            "unparsed-binary" "csv-doc" "message"
            "matching-segments" "regex"
            ;; the S queue (2026-10-14)
            "schema-type" "atomic-type-annotation" "node-type-annotation"
            "xsd-validator"
            "system-properties"
            ;; the H queue (2026-10-14): the HTML front door (cl-xml-vocabularies/html)
            "parse-html" "html-doc"
            ;; the J1 queue (2026-10-14): spec:fn-40#functions-on-jnodes “Functions on JNodes”.
            ;; spec:fn-40@2026-09-15#func-jposition “fn:jposition”, which the draft of 13
            ;; October 2026 retired, is no longer declared: its definition went (internal record of 2026-11-11),
            ;; and a declared name has one (SWIFT-EMIT::DECLARED-NOT-IMPLEMENTED is empty);
            ;; EVAL::+FN-RETIRED-BY-DRAFT+ still refuses the name as XPST0017
            "jtree" "jkey" "jvalue"
            ;; new in the F&O 4.0 draft of 13 October 2026 (day item 01)
            "drop-while" "index-of-substring" "trim-space"
            "substring-before-last" "substring-after-last"
            "duration-to-seconds" "days-in-month"
            ;; new in the F&O 4.0 draft of 28 October 2026 (internal record of 2026-11-04 S3)
            "generate" "update"
            ;; XSLT 4.0's own (X47b, 2026-10-17): spec:xslt-40#func-map-for-key “fn:map-for-key”;
            ;; spec:xslt-40#func-apply-templates “fn:apply-templates” (X51a, 2026-10-19)
            "map-for-key" "apply-templates"))

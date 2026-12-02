;;;; fn40-options-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT.
;;;;
;;;; F&O 4.0 (Editor's Draft 11 November 2026): every function section's
;;;; options table, read out of the draft's own markup by
;;;; tools/fn-options-40.xsl — one row per function, (LOCAL-NAME KEY …),
;;;; the keys in the draft's order. fn:serialize's row is its parameter
;;;; table.
;;;;
;;;; Re-generate with: tools/fn-options-40.sh

(in-package #:cl-xml-vocabularies/fn)

(defparameter *derived-fn-options-40*
  '(
    ("deep-equal" "base-uri" "collation" "comments" "debug" "id-property" "idrefs-property" "ignore-empty-entries" "in-scope-namespaces" "items-equal" "map-order" "namespace-prefixes" "nilled-property" "normalization-form" "ordered" "processing-instructions" "timezones" "type-annotations" "type-variety" "typed-values" "unordered-elements" "whitespace")
    ("format-number" "format-name" "decimal-separator" "grouping-separator" "exponent-separator" "infinity" "minus-sign" "NaN" "percent" "per-mille" "zero-digit" "digit" "pattern-separator")
    ("collation" "fallback" "lang" "version" "strength" "maxVariable" "alternate" "backwards" "normalization" "caseLevel" "caseFirst" "numeric" "reorder")
    ("pad-string" "padding" "side")
    ("trim-space" "side")
    ("parse-uri" "allow-deprecated-features" "omit-default-ports" "unc-path")
    ("build-uri" "allow-deprecated-features" "omit-default-ports")
    ("path" "origin" "lexical" "namespaces" "indexes")
    ("map-build" "duplicates")
    ("element-to-map" "plan" "attribute-marker" "content-key" "name-format" "escape-names" "liberal")
    ("doc" "trust-external" "dtd-validation" "stable" "strip-space" "xinclude" "xsd-validation" "use-xsi-schema-location" "retain-location")
    ("collection" "stable" "form" "recursive" "ignore-errors" "match" "match-flags" "file-extensions" "xml-options" "json-options" "text-options" "html-options" "csv-options")
    ("uri-collection" "stable" "form" "recursive" "match" "match-flags")
    ("unparsed-text" "encoding" "normalize-newlines" "fallback")
    ("unparsed-text-lines" "encoding" "fallback")
    ("parse-xml" "base-uri" "dtd-validation" "strip-space" "trust-external" "xinclude" "xsd-validation" "use-xsi-schema-location" "retain-location")
    ("parse-xml-fragment" "base-uri" "strip-space" "retain-location")
    ("serialize" "allow-duplicate-names" "byte-order-mark" "canonical" "cdata-section-elements" "csv-header" "csv-quote-character" "csv-separator" "doctype-public" "doctype-system" "encoding" "escape-solidus" "escape-uri-attributes" "html-version" "include-content-type" "indent" "indent-attributes" "indent-unit" "item-separator" "json-lines" "json-node-output-method" "line-ending" "media-type" "method" "normalization-form" "omit-xml-declaration" "standalone" "suppress-indentation" "undeclare-prefixes" "use-character-maps" "version")
    ("xsd-validator" "trust-external" "use-imported-schema" "schema" "target-namespace" "schema-location" "use-xsi-schema-location" "xsd-version" "validation-mode" "type" "return-typed-node" "return-error-details")
    ("parse-html" "encoding" "fail-on-error")
    ("parse-json" "liberal" "duplicates" "escape" "fallback" "null" "number-format")
    ("json-to-xml" "liberal" "duplicates" "validate" "escape" "fallback")
    ("xml-to-json" "escape-solidus" "indent")
    ("parse-csv" "separator" "quote-character" "comment-marker" "trim-whitespace" "header" "select-columns" "trim-rows")
    ("invisible-xml" "fail-on-error")
    ("load-xquery-module" "xquery-version" "trusted" "location-hints" "content" "context-value" "context-item" "variables" "vendor-options")
    ("transform" "base-output-uri" "cache" "delivery-format" "enable-assertions" "enable-messages" "enable-trace" "function-params" "global-context-item" "initial-function" "initial-match-selection" "initial-mode" "initial-template" "package-name" "package-location" "package-node" "package-text" "package-version" "post-process" "requested-properties" "serialization-params" "source-location" "source-node" "static-params" "stylesheet-base-uri" "stylesheet-location" "stylesheet-node" "stylesheet-params" "stylesheet-text" "template-params" "tunnel-params" "trusted" "vendor-options" "xslt-version")
   )
  "F&O 4.0's described option names, per function: (LOCAL-NAME KEY …).
   FN40-OPTION-NAMES is the reader; spec:fn-40#options “Options”'s check is %OPTIONS-MAP's.")

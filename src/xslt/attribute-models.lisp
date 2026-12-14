;;;; xslt-attributes.lisp — per-element attribute models. GENERATED.
;;;;
;;;; SOURCE: the W3C's own schema for XSLT 3.0 stylesheets, which
;;;; ships with the test suites.
;;;;
;;;; ▶ DERIVE FROM test/xslt40-test/tests/misc/catalog/schema-for-xslt30.xsd,
;;;; NOT from test/qt3tests/tools/schema-for-xslt30.xsd. No generator is
;;;; checked in — 47e3146 derived these once and they have been hand-
;;;; patched since (the `function` row had the REC's new-each-time but
;;;; the draft's _identity-sensitive shadow). The two schema copies
;;;; differ on FIVE elements at the attribute level (diffed with the
;;;; engine's own XPath, 2026-08-23; an earlier name-only diff said one,
;;;; and was wrong): stream -> source-document, function's
;;;; identity-sensitive -> new-each-time, mode gained use-accumulators,
;;;; global-context-item lost its draft-only streamable and
;;;; use-accumulators, merge-source's for-each-stream -> for-each-source.
;;;; Every one had become a missing model, a rejected REC attribute, or
;;;; an entry in +XSLT-ATTRIBUTE-MODEL-GAPS+ papering over it. All five
;;;; are corrected here, and tools/xslt-vocab-conformance.lisp now
;;;; compares these rows against the current schema so the next stale
;;;; attribute fails the gate. Derived, never hand-written: 77 elements' attribute sets
;;;; is far past what can be stated accurately from recollection, and
;;;; the compiler's own attr-value calls are a SUBSET of what the spec
;;;; allows, so validating against them would reject valid stylesheets.
;;;;
;;;; Resolution follows xs:extension AND xs:restriction chains,
;;;; xs:attributeGroup refs, and substitutionGroup heads. Missing any
;;;; one of those silently truncates a model: following extension
;;;; alone stopped one link short of @select (19,364 uses), and
;;;; xsl:stylesheet is declared substitutionGroup="xsl:transform"
;;;; with no type of its own.
;;;;
;;;; Foreign-namespace attributes are always allowed — the schema
;;;; says so with <xs:anyAttribute namespace="##other"/> — so only
;;;; UNQUALIFIED attributes are checked.

(in-package #:cl-xml-vocabularies/xslt)

(defparameter +xslt-element-attributes+
  '(
    ("accept" "_component" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_names" "_use-when" "_version" "_visibility" "_xpath-default-namespace" "component" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "names" "use-when" "version" "visibility" "xpath-default-namespace")
    ("accumulator" "_as" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_initial-value" "_name" "_streamable" "_use-when" "_version" "_xpath-default-namespace" "as" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "initial-value" "name" "streamable" "use-when" "version" "xpath-default-namespace")
    ("accumulator-rule" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_match" "_phase" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "match" "phase" "select" "use-when" "version" "xpath-default-namespace")
    ("analyze-string" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_flags" "_regex" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "flags" "regex" "select" "use-when" "version" "xpath-default-namespace")
    ("apply-imports" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("apply-templates" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_mode" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "mode" "select" "use-when" "version" "xpath-default-namespace")
    ("assert" "_default-collation" "_default-mode" "_default-validation" "_error-code" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_test" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "error-code" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "test" "use-when" "version" "xpath-default-namespace")
    ("attribute" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_namespace" "_select" "_separator" "_type" "_use-when" "_validation" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "namespace" "select" "separator" "type" "use-when" "validation" "version" "xpath-default-namespace")
    ("attribute-set" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_streamable" "_use-attribute-sets" "_use-when" "_version" "_visibility" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "streamable" "use-attribute-sets" "use-when" "version" "visibility" "xpath-default-namespace")
    ("break" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("call-template" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "use-when" "version" "xpath-default-namespace")
    ("catch" "_default-collation" "_default-mode" "_default-validation" "_errors" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "errors" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("character-map" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_use-character-maps" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "use-character-maps" "use-when" "version" "xpath-default-namespace")
    ("choose" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("comment" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("context-item" "_as" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use" "_use-when" "_version" "_xpath-default-namespace" "as" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use" "use-when" "version" "xpath-default-namespace")
    ("copy" "_copy-namespaces" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_inherit-namespaces" "_select" "_type" "_use-attribute-sets" "_use-when" "_validation" "_version" "_xpath-default-namespace" "copy-namespaces" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "inherit-namespaces" "select" "type" "use-attribute-sets" "use-when" "validation" "version" "xpath-default-namespace")
    ("copy-of" "_copy-accumulators" "_copy-namespaces" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_type" "_use-when" "_validation" "_version" "_xpath-default-namespace" "copy-accumulators" "copy-namespaces" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "type" "use-when" "validation" "version" "xpath-default-namespace")
    ("decimal-format" "NaN" "_NaN" "_decimal-separator" "_default-collation" "_default-mode" "_default-validation" "_digit" "_exclude-result-prefixes" "_expand-text" "_exponent-separator" "_extension-element-prefixes" "_grouping-separator" "_infinity" "_minus-sign" "_name" "_pattern-separator" "_per-mille" "_percent" "_use-when" "_version" "_xpath-default-namespace" "_zero-digit" "decimal-separator" "default-collation" "default-mode" "default-validation" "digit" "exclude-result-prefixes" "expand-text" "exponent-separator" "extension-element-prefixes" "grouping-separator" "infinity" "minus-sign" "name" "pattern-separator" "per-mille" "percent" "use-when" "version" "xpath-default-namespace" "zero-digit")
    ("declaration" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "xpath-default-namespace")
    ("document" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_type" "_use-when" "_validation" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "type" "use-when" "validation" "version" "xpath-default-namespace")
    ("element" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_inherit-namespaces" "_name" "_namespace" "_type" "_use-attribute-sets" "_use-when" "_validation" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "inherit-namespaces" "name" "namespace" "type" "use-attribute-sets" "use-when" "validation" "version" "xpath-default-namespace")
    ("evaluate" "_as" "_base-uri" "_context-item" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_namespace-context" "_schema-aware" "_use-when" "_version" "_with-params" "_xpath" "_xpath-default-namespace" "as" "base-uri" "context-item" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "namespace-context" "schema-aware" "use-when" "version" "with-params" "xpath" "xpath-default-namespace")
    ("expose" "_component" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_names" "_use-when" "_version" "_visibility" "_xpath-default-namespace" "component" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "names" "use-when" "version" "visibility" "xpath-default-namespace")
    ("fallback" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("for-each" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("for-each-group" "_collation" "_composite" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_group-adjacent" "_group-by" "_group-ending-with" "_group-starting-with" "_select" "_use-when" "_version" "_xpath-default-namespace" "collation" "composite" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "group-adjacent" "group-by" "group-ending-with" "group-starting-with" "select" "use-when" "version" "xpath-default-namespace")
    ("fork" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("function" "_as" "_cache" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_new-each-time" "_override" "_override-extension-function" "_streamability" "_use-when" "_version" "_visibility" "_xpath-default-namespace" "as" "cache" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "new-each-time" "override" "override-extension-function" "streamability" "use-when" "version" "visibility" "xpath-default-namespace")
    ("global-context-item" "_as" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use" "_use-when" "_version" "_xpath-default-namespace" "as" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use" "use-when" "version" "xpath-default-namespace")
    ("if" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_test" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "test" "use-when" "version" "xpath-default-namespace")
    ("import" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_href" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "href" "use-when" "version" "xpath-default-namespace")
    ("import-schema" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_namespace" "_schema-location" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "namespace" "schema-location" "use-when" "version" "xpath-default-namespace")
    ("include" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_href" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "href" "use-when" "version" "xpath-default-namespace")
    ("instruction" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("iterate" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("key" "_collation" "_composite" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_match" "_name" "_use" "_use-when" "_version" "_xpath-default-namespace" "collation" "composite" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "match" "name" "use" "use-when" "version" "xpath-default-namespace")
    ("literal-result-element")
    ("map" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("map-entry" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_key" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "key" "select" "use-when" "version" "xpath-default-namespace")
    ("matching-substring" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("merge" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("merge-action" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("merge-key" "_case-order" "_collation" "_data-type" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_lang" "_order" "_select" "_use-when" "_version" "_xpath-default-namespace" "case-order" "collation" "data-type" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "lang" "order" "select" "use-when" "version" "xpath-default-namespace")
    ("merge-source" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_for-each-item" "_for-each-source" "_name" "_select" "_sort-before-merge" "_streamable" "_type" "_use-accumulators" "_use-when" "_validation" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "for-each-item" "for-each-source" "name" "select" "sort-before-merge" "streamable" "type" "use-accumulators" "use-when" "validation" "version" "xpath-default-namespace")
    ("message" "_default-collation" "_default-mode" "_default-validation" "_error-code" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_terminate" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "error-code" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "terminate" "use-when" "version" "xpath-default-namespace")
    ("mode" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_on-multiple-match" "_on-no-match" "_streamable" "_typed" "_use-accumulators" "_use-when" "_version" "_visibility" "_warning-on-multiple-match" "_warning-on-no-match" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "on-multiple-match" "on-no-match" "streamable" "typed" "use-accumulators" "use-when" "version" "visibility" "warning-on-multiple-match" "warning-on-no-match" "xpath-default-namespace")
    ("namespace" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "select" "use-when" "version" "xpath-default-namespace")
    ("namespace-alias" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_result-prefix" "_stylesheet-prefix" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "result-prefix" "stylesheet-prefix" "use-when" "version" "xpath-default-namespace")
    ("next-iteration" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("next-match" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("non-matching-substring" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("number" "_count" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_format" "_from" "_grouping-separator" "_grouping-size" "_lang" "_letter-value" "_level" "_ordinal" "_select" "_start-at" "_use-when" "_value" "_version" "_xpath-default-namespace" "count" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "format" "from" "grouping-separator" "grouping-size" "lang" "letter-value" "level" "ordinal" "select" "start-at" "use-when" "value" "version" "xpath-default-namespace")
    ("on-completion" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("on-empty" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("on-non-empty" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("otherwise" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("output" "_byte-order-mark" "_cdata-section-elements" "_default-collation" "_default-mode" "_default-validation" "_doctype-public" "_doctype-system" "_encoding" "_escape-uri-attributes" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_html-version" "_include-content-type" "_indent" "_item-separator" "_media-type" "_method" "_name" "_normalization-form" "_omit-xml-declaration" "_parameter-document" "_standalone" "_suppress-indentation" "_undeclare-prefixes" "_use-character-maps" "_use-when" "_version" "_xpath-default-namespace" "allow-duplicate-names" "build-tree" "byte-order-mark" "cdata-section-elements" "default-collation" "default-mode" "default-validation" "doctype-public" "doctype-system" "encoding" "escape-uri-attributes" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "html-version" "include-content-type" "indent" "item-separator" "json-node-output-method" "media-type" "method" "name" "normalization-form" "omit-xml-declaration" "parameter-document" "standalone" "suppress-indentation" "undeclare-prefixes" "use-character-maps" "use-when" "version" "xpath-default-namespace")
    ("output-character" "_character" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_string" "_use-when" "_version" "_xpath-default-namespace" "character" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "string" "use-when" "version" "xpath-default-namespace")
    ("override" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("package" "_declared-modes" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_id" "_input-type-annotations" "_name" "_package-version" "_use-when" "_version" "_xpath-default-namespace" "declared-modes" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "id" "input-type-annotations" "name" "package-version" "use-when" "version" "xpath-default-namespace")
    ("param" "_as" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_required" "_select" "_static" "_tunnel" "_use-when" "_version" "_xpath-default-namespace" "as" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "required" "select" "static" "tunnel" "use-when" "version" "xpath-default-namespace")
    ("perform-sort" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("preserve-space" "_default-collation" "_default-mode" "_default-validation" "_elements" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "elements" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("processing-instruction" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "select" "use-when" "version" "xpath-default-namespace")
    ("result-document" "_byte-order-mark" "_cdata-section-elements" "_default-collation" "_default-mode" "_default-validation" "_doctype-public" "_doctype-system" "_encoding" "_escape-uri-attributes" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_format" "_href" "_html-version" "_include-content-type" "_indent" "_item-separator" "_media-type" "_method" "_normalization-form" "_omit-xml-declaration" "_output-version" "_parameter-document" "_standalone" "_suppress-indentation" "_type" "_undeclare-prefixes" "_use-character-maps" "_use-when" "_validation" "_version" "_xpath-default-namespace" "allow-duplicate-names" "build-tree" "byte-order-mark" "cdata-section-elements" "default-collation" "default-mode" "default-validation" "doctype-public" "doctype-system" "encoding" "escape-uri-attributes" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "format" "href" "html-version" "include-content-type" "indent" "item-separator" "json-node-output-method" "media-type" "method" "normalization-form" "omit-xml-declaration" "output-version" "parameter-document" "standalone" "suppress-indentation" "type" "undeclare-prefixes" "use-character-maps" "use-when" "validation" "version" "xpath-default-namespace")
    ;; XSLT 4.0 elements (2026-10-12), not in the 3.0 schema these rows are
    ;; derived from, so written from the draft's element syntax and NOT
    ;; enforced (+XSLT-ATTRIBUTE-MODEL-GAPS+): xsl:note `#any#? = string'
    ;; (any attribute — the standard ones listed), xsl:select `as?'
    ("note" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ;; xsl:array `for-each? = expression select? = expression' and
    ;; xsl:array-member `select? = expression' (spec:xslt-40#array-construction “Array Construction”, X40b,
    ;; 2026-10-17); not enforced (+XSLT-ATTRIBUTE-MODEL-GAPS+)
    ("array" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_for-each" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "for-each" "select" "use-when" "version" "xpath-default-namespace")
    ("array-member" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ;; xsl:item-type `name = eqname as? = item-type visibility? =
    ;; "private" | "public"' (spec:xslt-40#named-item-types “Named Item Types”, X41b, 2026-10-17); not
    ;; enforced (+XSLT-ATTRIBUTE-MODEL-GAPS+)
    ("item-type" "_as" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_use-when" "_version" "_visibility" "_xpath-default-namespace" "as" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "use-when" "version" "visibility" "xpath-default-namespace")
    ;; xsl:switch `select = expression' (spec:xslt-40#xsl-switch “Conditional Processing with xsl:switch”, 2026-10-13)
    ("switch" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("select" "_as" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "as" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("sequence" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("on-empty" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("on-non-empty" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "use-when" "version" "xpath-default-namespace")
    ("sort" "_case-order" "_collation" "_data-type" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_lang" "_order" "_select" "_stable" "_use-when" "_version" "_xpath-default-namespace" "case-order" "collation" "data-type" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "lang" "order" "select" "stable" "use-when" "version" "xpath-default-namespace")
    ("source-document" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_href" "_streamable" "_type" "_use-accumulators" "_use-when" "_validation" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "href" "streamable" "type" "use-accumulators" "use-when" "validation" "version" "xpath-default-namespace")
    ("strip-space" "_default-collation" "_default-mode" "_default-validation" "_elements" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "elements" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("stylesheet" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_id" "_input-type-annotations" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "id" "input-type-annotations" "use-when" "version" "xpath-default-namespace")
    ("template" "_as" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_match" "_mode" "_name" "_priority" "_use-when" "_version" "_visibility" "_xpath-default-namespace" "as" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "match" "mode" "name" "priority" "use-when" "version" "visibility" "xpath-default-namespace")
    ("text" "_default-collation" "_default-mode" "_default-validation" "_disable-output-escaping" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "disable-output-escaping" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("transform" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_id" "_input-type-annotations" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "id" "input-type-annotations" "use-when" "version" "xpath-default-namespace")
    ("try" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_rollback-output" "_select" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "rollback-output" "select" "use-when" "version" "xpath-default-namespace")
    ("use-package" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_package-version" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "package-version" "use-when" "version" "xpath-default-namespace")
    ("value-of" "_default-collation" "_default-mode" "_default-validation" "_disable-output-escaping" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_select" "_separator" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "disable-output-escaping" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "select" "separator" "use-when" "version" "xpath-default-namespace")
    ("variable" "_as" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_select" "_static" "_use-when" "_version" "_visibility" "_xpath-default-namespace" "as" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "select" "static" "use-when" "version" "visibility" "xpath-default-namespace")
    ("when" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_test" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "test" "use-when" "version" "xpath-default-namespace")
    ("where-populated" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_use-when" "_version" "_xpath-default-namespace" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "use-when" "version" "xpath-default-namespace")
    ("with-param" "_as" "_default-collation" "_default-mode" "_default-validation" "_exclude-result-prefixes" "_expand-text" "_extension-element-prefixes" "_name" "_select" "_tunnel" "_use-when" "_version" "_xpath-default-namespace" "as" "default-collation" "default-mode" "default-validation" "exclude-result-prefixes" "expand-text" "extension-element-prefixes" "name" "select" "tunnel" "use-when" "version" "xpath-default-namespace")
   )
  "Unqualified attributes each XSLT element permits, per the W3C schema.")

(defparameter +xslt-attribute-model-gaps+
  '("document"
    "for-each"
    ;; XSLT 4.0's xsl:note and xsl:select (2026-10-12): below 4.0 they are
    ;; not XSLT elements and their answer is the compiler's XTSE0010; an
    ;; enforced row would turn that into XTSE0090 for any attribute the
    ;; row lacks. At 4.0 and above the validator does not enforce rows.
    "note"
    "select"
    ;; …and xsl:switch, for the same reason (2026-10-13, P2)
    "switch"
    ;; …and xsl:array / xsl:array-member (X40b, 2026-10-17)
    "array" "array-member"
    ;; …and xsl:item-type (X41b, 2026-10-17)
    "item-type")
  "Elements NOT enforced — now two, and for a different reason than
   the list was written with.

   It was written as \"the schema draft in the repo lacks attributes
   the corpus uses heavily\", and that was true of three of its five
   entries for the wrong reason: the draft was STALE (see the SOURCE
   note at the top of this file). `mode` lacked use-accumulators (86
   corpus uses) and `merge-source` lacked for-each-source (76) because
   the draft predates the REC; with the rows corrected from the
   current schema both come off the list, and xsl:mode is validated
   again. `param` was the inverse mistake: its five corpus uses of
   @visibility are all NEGATIVE tests expecting XTSE0090 (static-016,
   static-017, param-0701, param-0703, error-3370a) — the rule
   \"three or more uses are legitimate\" cannot tell a popular
   attribute from a popular error, and this exemption was making the
   engine miss five required errors. Off the list; the errors fire.

   What remains is the 4.0-flavoured corpus: xsl:document/@indent and
   @encoding (oldchunker.xsl, a positive test), xsl:for-each/@separator
   (for-each-array-00[123], spec XSLT40+). Not in the 3.0 schema and
   not errors either; enforcing would reject them. (Reviewed 2026-08-23
   by reading each use's expected outcome from the catalog, not by
   counting uses.) Each was found by cross-checking the model against
   8,745 stylesheets; only disputes of THREE OR MORE uses count, because
   one or two uses are the deliberate junk the check exists to catch
   (xsl:key/@undefined, xsl:for-each-group/@new-8.5-trick).

   Evidence:
     document: href(6) method(6) encoding(6) indent(6) doctype-public(3) doctype-system(3)
     for-each: array(4) bind-to(1)
     merge-source: for-each-source(74)
     mode: use-accumulators(74) _use-accumulators(1)
     param: visibility(5) export(1)
")

;;;; XSLT 4.0's ATTRIBUTE ADDITIONS (internal record of 2026-12-10, decision of 2026-12-06). GENERATED from the W3C's
;;;; schema for XSLT 4.0 stylesheets as the xslt40-test corpus ships it
;;;; (tests/misc/catalog/schema-for-xslt40.xsd), by the same resolution as the rows above
;;;; (extension and restriction chains, attributeGroup refs, substitution-group heads), set
;;;; against schema-for-xslt30.xsd beside it: per element the unqualified attributes XSLT 4.0's
;;;; schema permits and XSLT 3.0's does not. 4.0 removes none (the same derivation, reversed, is
;;;; empty). Read only where a region of effective version 3.0 or below is given XSLT 4.0's
;;;; rules (VALIDATING-UNDER-XSLT-40-RULES-P): there the 3.0 row and these are the element's
;;;; model, and a region asking for 4.0 itself is still not judged.
(defparameter +xslt-40-attribute-additions+
  '(
    ("accept" "_schema-role" "schema-role")
    ("accumulator" "_schema-role" "schema-role")
    ("accumulator-rule" "_capture" "_schema-role" "capture" "schema-role")
    ("analyze-string" "_schema-role" "schema-role")
    ("apply-imports" "_schema-role" "schema-role")
    ("apply-templates" "_schema-role" "_separator" "schema-role" "separator")
    ("assert" "_schema-role" "schema-role")
    ("attribute" "_schema-role" "schema-role")
    ("attribute-set" "_schema-role" "schema-role")
    ("break" "_schema-role" "schema-role")
    ("call-template" "_schema-role" "schema-role")
    ("catch" "_schema-role" "schema-role")
    ("character-map" "_schema-role" "schema-role")
    ("choose" "_schema-role" "schema-role")
    ("comment" "_schema-role" "schema-role")
    ("context-item" "_schema-role" "schema-role")
    ("copy" "_schema-role" "schema-role")
    ("copy-of" "_schema-role" "schema-role")
    ("decimal-format" "_schema-role" "schema-role")
    ("declaration" "_schema-role" "schema-role")
    ("document" "_schema-role" "schema-role")
    ("element" "_schema-role" "schema-role")
    ("evaluate" "_schema-role" "_trusted" "schema-role" "trusted")
    ("expose" "_schema-role" "schema-role")
    ("fallback" "_schema-role" "schema-role")
    ("for-each" "_schema-role" "_separator" "schema-role" "separator")
    ("for-each-group" "_schema-role" "_split-when" "schema-role" "split-when")
    ("fork" "_schema-role" "schema-role")
    ("function" "_schema-role" "schema-role")
    ("global-context-item" "_schema-role" "schema-role")
    ("if" "_else" "_schema-role" "_then" "else" "schema-role" "then")
    ("import" "_schema-role" "schema-role")
    ("import-schema" "_role" "_schema-role" "role" "schema-role")
    ("include" "_schema-role" "schema-role")
    ("instruction" "_schema-role" "schema-role")
    ("iterate" "_schema-role" "schema-role")
    ("key" "_schema-role" "schema-role")
    ("map" "_duplicates" "_schema-role" "_select" "duplicates" "schema-role" "select")
    ("map-entry" "_schema-role" "schema-role")
    ("matching-substring" "_schema-role" "_select" "schema-role" "select")
    ("merge" "_schema-role" "schema-role")
    ("merge-action" "_schema-role" "schema-role")
    ("merge-key" "_schema-role" "schema-role")
    ("merge-source" "_schema-role" "schema-role")
    ("message" "_schema-role" "schema-role")
    ("mode" "_as" "_copy-namespaces" "_schema-role" "as" "copy-namespaces" "schema-role")
    ("namespace" "_schema-role" "schema-role")
    ("namespace-alias" "_schema-role" "schema-role")
    ("next-iteration" "_schema-role" "schema-role")
    ("next-match" "_schema-role" "schema-role")
    ("non-matching-substring" "_schema-role" "_select" "schema-role" "select")
    ("number" "_schema-role" "schema-role")
    ("on-completion" "_schema-role" "schema-role")
    ("on-empty" "_schema-role" "schema-role")
    ("on-non-empty" "_schema-role" "schema-role")
    ("otherwise" "_schema-role" "_select" "schema-role" "select")
    ("output" "_allow-duplicate-names" "_build-tree" "_canonical" "_escape-solidus" "_json-lines" "_json-node-output-method" "_schema-role" "canonical" "escape-solidus" "json-lines" "schema-role")
    ("output-character" "_schema-role" "schema-role")
    ("override" "_schema-role" "schema-role")
    ("package" "_fixed-namespaces" "_schema-role" "fixed-namespaces" "schema-role")
    ("param" "_schema-role" "schema-role")
    ("perform-sort" "_schema-role" "_select" "schema-role")
    ("preserve-space" "_schema-role" "schema-role")
    ("processing-instruction" "_schema-role" "schema-role")
    ("result-document" "_allow-duplicate-names" "_build-tree" "_canonical" "_escape-solidus" "_json-lines" "_json-node-output-method" "_schema-role" "_select" "canonical" "escape-solidus" "json-lines" "schema-role" "select")
    ("sequence" "_as" "_schema-role" "as" "schema-role")
    ("sort" "_schema-role" "schema-role")
    ("source-document" "_schema-role" "schema-role")
    ("strip-space" "_schema-role" "schema-role")
    ("stylesheet" "_fixed-namespaces" "_schema-role" "fixed-namespaces" "schema-role")
    ("template" "_schema-role" "schema-role")
    ("text" "_cdata" "_schema-role" "_select" "_separator" "cdata" "schema-role" "select" "separator")
    ("transform" "_fixed-namespaces" "_schema-role" "fixed-namespaces" "schema-role")
    ("try" "_schema-role" "schema-role")
    ("use-package" "_schema-role" "schema-role")
    ("value-of" "_cdata" "_schema-role" "cdata" "schema-role")
    ("variable" "_schema-role" "schema-role")
    ("when" "_schema-role" "_select" "schema-role" "select")
    ("where-populated" "_schema-role" "schema-role")
    ("with-param" "_schema-role" "schema-role")
   )
  "Per XSLT element, the unqualified attributes the XSLT 4.0 schema permits beyond the XSLT
   3.0 schema's (+XSLT-ELEMENT-ATTRIBUTES+): XTSE0090's model, where a region of version 3.0
   or below is judged by XSLT 4.0's static rules (internal record of 2026-12-10).")

;;;; …and the rest of XSLT 4.0's static rules where they RELAX XSLT 3.0's (internal record of 2026-12-10), each
;;;; from the same pair of schemas or the tracked draft's element-syntax boxes (specs/xslt-40.xml
;;;; against specs/xslt-rec30.xml), each read only where VALIDATING-UNDER-XSLT-40-RULES-P. A rule
;;;; XSLT 4.0 NARROWS (xsl:evaluate, xsl:next-iteration and xsl:output lose mixed content; the
;;;; visibility of a named declaration excludes hidden) is kept in its 3.0 form: loose is the
;;;; safe direction, and the narrowings are the plan's question, not its build.

(defparameter +xslt-40-relaxed-attribute-values+
  '(("decimal-format"
     ("decimal-separator" . :char-optionally-expanded)
     ("exponent-separator" . :char-optionally-expanded)
     ("grouping-separator" . :char-optionally-expanded)
     ("minus-sign" . :string)
     ("per-mille" . :char-optionally-expanded)
     ("percent" . :char-optionally-expanded))
    ("function" ("name" . :eqname))
    ("mode" ("on-no-match" . :on-no-match-type-40)))
  "(ELEMENT (ATTRIBUTE . TYPE) …): the attributes of +XSLT-ATTRIBUTE-VALUE-TYPES+ whose value
   space XSLT 4.0's schema widens, each with XSLT 4.0's type — decimal-format's characters
   xsl:char-optionally-expanded (`.(:.*)?') and minus-sign xs:string, xsl:function's name
   xsl:EQName (3.0: EQName-in-namespace; XTSE0740's 4.0 form decides the namespace), xsl:mode's
   on-no-match the 3.0 tokens and shallow-copy-all. In a region judged by XSLT 4.0's rules
   XTSE0020 asks the 4.0 type in place of the 3.0 one — WIDER, never absent: decimal-separator=
   \"must-be-a-char\" and xsl:function name=\"foo:test?\" stay XTSE0020 under XSLT 4.0 too
   (XSLT30TS error-0020a, function-2102; internal record of 2026-12-10's measure).")

(defparameter +xslt-40-relaxed-content-models+
  '(("mode" :choice (("template" 0 nil) ("fallback" 0 nil)))
    ("text")
    ("use-package" :choice (("package-location" 0 nil) ("accept" 0 nil) ("override" 0 nil))))
  "(ELEMENT . MODEL): the elements of +XSLT-CONTENT-MODELS+ whose content XSLT 4.0's schema
   widens, each with XSLT 4.0's model in +XSLT-CONTENT-MODELS+' form — xsl:mode enclosing
   template rules and xsl:fallback, xsl:use-package gaining xsl:package-location, xsl:text a
   sequence constructor or select (an open model: NIL, nothing to decide). In a region judged
   by XSLT 4.0's rules XTSE0010 judges the 4.0 model in place of the 3.0 one — WIDER, never
   absent: an xsl:apply-templates inside xsl:mode stays XTSE0010 under XSLT 4.0 too (XSLT30TS
   mode-1108; internal record of 2026-12-10's measure).")

(defparameter +xslt-40-empty-elements+
  '("accept" "context-item" "copy-of" "decimal-format" "expose" "global-context-item" "import"
    "include" "item-type" "namespace-alias" "number" "output" "output-character"
    "package-location" "preserve-space" "strip-space")
  "The XSLT 4.0 elements whose element syntax declares no content (the tracked draft's
   element-syntax boxes with no Content comment that close with `/>', as spec-queries'
   :empty-elements reads the REC): XSLT 3.0's set without xsl:mode, which may enclose template
   rules in 4.0, and with 4.0's xsl:item-type and xsl:package-location. XTSE0260's set in a
   region judged by XSLT 4.0's rules.")

(defparameter +xslt-40-declaration-additions+
  '("item-type" "record-type")
  "The declarations XSLT 4.0 adds to +XSLT-DECLARATION-ELEMENTS+: xsl:item-type (the tracked
   draft's element-syntax box, Category: declaration) and xsl:record-type (the corpus's
   schema-for-xslt40.xsd, substitutionGroup xsl:declaration). XTSE0010's top-level list, with
   the 3.0 one, in a region judged by XSLT 4.0's rules.")

(defparameter +xslt-40-lre-attribute-additions+
  '("schema-role")
  "The attributes in the XSLT namespace XSLT 4.0 adds to a literal result element's
   (+LRE-XSL-ATTRIBUTES+): the standard attribute [xsl:]schema-role (spec:xslt-40#standard-attributes “Standard Attributes”: `The
   standard attribute [xsl:]schema-role is introduced'). XTSE0805's list, with the 3.0 one, in
   a region judged by XSLT 4.0's rules.")

;;;; ATTRIBUTE VALUE TYPES. GENERATED from the same schema and the same
;;;; walk as +XSLT-ELEMENT-ATTRIBUTES+ above, and cross-checked against
;;;; it: the walk reproduces that table's element/attribute sets
;;;; exactly, which is the only evidence available that a second
;;;; derivation of the same source agrees with the first.
;;;;
;;;; Only the types whose lexical space can be DECIDED here are
;;;; carried. An expression, a pattern or a sequence type is decided by
;;;; the parser that consumes it, and re-deciding it here would create
;;;; a second opinion that can disagree.

(defparameter +xslt-attribute-value-types+
  '(
    ;; (element (attribute . type) …) — only the types whose lexical
    ;; space this validator can decide. `expression`, `pattern`,
    ;; `sequence-type`, `avt` and `string` are deliberately absent:
    ;; their validity is decided by the parsers that consume them,
    ;; and duplicating that here would create a second opinion.
    ("accept" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal) ("visibility" . :visibility-type))
    ("accumulator" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("name" . :eqname) ("streamable" . :yes-or-no) ("version" . :decimal))
    ("accumulator-rule" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("analyze-string" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("apply-imports" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("apply-templates" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("mode" . :mode) ("version" . :decimal))
    ("assert" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("attribute" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("type" . :eqname) ("validation" . :validation-type) ("version" . :decimal))
    ("attribute-set" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("name" . :eqname) ("streamable" . :yes-or-no) ("version" . :decimal) ("visibility" . :visibility-type))
    ("break" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("call-template" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("name" . :eqname) ("version" . :decimal))
    ("catch" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("character-map" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("name" . :eqname) ("version" . :decimal))
    ("choose" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("comment" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("context-item" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("copy" ("copy-namespaces" . :yes-or-no) ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("inherit-namespaces" . :yes-or-no) ("type" . :eqname) ("validation" . :validation-type) ("version" . :decimal))
    ("copy-of" ("copy-accumulators" . :yes-or-no) ("copy-namespaces" . :yes-or-no) ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("type" . :eqname) ("validation" . :validation-type) ("version" . :decimal))
    ("decimal-format" ("decimal-separator" . :char) ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("digit" . :char) ("expand-text" . :yes-or-no) ("exponent-separator" . :char) ("grouping-separator" . :char) ("minus-sign" . :char) ("name" . :eqname) ("pattern-separator" . :char) ("per-mille" . :char) ("percent" . :char) ("version" . :decimal))
    ("declaration" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no))
    ("document" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("type" . :eqname) ("validation" . :validation-type) ("version" . :decimal))
    ("element" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("inherit-namespaces" . :yes-or-no) ("type" . :eqname) ("validation" . :validation-type) ("version" . :decimal))
    ("evaluate" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("expose" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("fallback" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("for-each" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("for-each-group" ("composite" . :yes-or-no) ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("fork" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("function" ("cache" . :yes-or-no) ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("name" . :eqname-in-namespace) ("new-each-time" . :yes-or-no-or-maybe) ("override" . :yes-or-no) ("override-extension-function" . :yes-or-no) ("streamability" . :streamability-type) ("version" . :decimal) ("visibility" . :visibility-type))
    ("global-context-item" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("if" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("import" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("import-schema" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("include" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("instruction" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("iterate" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("key" ("composite" . :yes-or-no) ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("name" . :eqname) ("version" . :decimal))
    ("map" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("map-entry" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("matching-substring" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("merge" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("merge-action" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("merge-key" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("merge-source" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("sort-before-merge" . :yes-or-no) ("streamable" . :yes-or-no) ("type" . :eqname) ("validation" . :validation-type) ("version" . :decimal))
    ("message" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("mode" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("name" . :eqname) ("on-multiple-match" . :on-multiple-match-type) ("on-no-match" . :on-no-match-type) ("streamable" . :yes-or-no) ("typed" . :typed-type) ("version" . :decimal) ("warning-on-multiple-match" . :yes-or-no) ("warning-on-no-match" . :yes-or-no))
    ("namespace" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("namespace-alias" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("next-iteration" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("next-match" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("non-matching-substring" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("number" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("level" . :level) ("version" . :decimal))
    ("on-completion" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("on-empty" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("on-non-empty" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("otherwise" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("output" ("allow-duplicate-names" . :yes-or-no) ("build-tree" . :yes-or-no) ("byte-order-mark" . :yes-or-no) ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("escape-uri-attributes" . :yes-or-no) ("expand-text" . :yes-or-no) ("html-version" . :decimal) ("include-content-type" . :yes-or-no) ("indent" . :yes-or-no) ("name" . :eqname) ("omit-xml-declaration" . :yes-or-no) ("undeclare-prefixes" . :yes-or-no)
     ;; internal record of 2026-12-06 (decision of 2026-12-06), by hand: the serialization version is
     ;; `version? = nmtoken' (XSLT 3.0 §26 Serialization), not the standard
     ;; attribute's decimal; outside it, `a b' reached the serializer (SESU0013)
     ("version" . :nmtoken))
    ("output-character" ("character" . :char) ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("override" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("package" ("declared-modes" . :yes-or-no) ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("id" . :id) ("input-type-annotations" . :input-type-annotations-type) ("version" . :decimal))
    ("param" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("name" . :eqname) ("required" . :yes-or-no) ("static" . :yes-or-no) ("tunnel" . :yes-or-no) ("version" . :decimal))
    ("perform-sort" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("preserve-space" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("processing-instruction" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("result-document" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("type" . :eqname) ("validation" . :validation-type) ("version" . :decimal))
    ("sequence" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("on-empty" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("on-non-empty" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("sort" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("source-document" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("streamable" . :yes-or-no) ("type" . :eqname) ("validation" . :validation-type) ("version" . :decimal))
    ("strip-space" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("stylesheet" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("id" . :id) ("input-type-annotations" . :input-type-annotations-type) ("version" . :decimal))
    ("template" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("name" . :eqname) ("priority" . :decimal) ("version" . :decimal) ("visibility" . :visibility-type))
    ("text" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("disable-output-escaping" . :yes-or-no) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("transform" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("id" . :id) ("input-type-annotations" . :input-type-annotations-type) ("version" . :decimal))
    ("try" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("rollback-output" . :yes-or-no) ("version" . :decimal))
    ("use-package" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("value-of" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("disable-output-escaping" . :yes-or-no) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("variable" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("name" . :eqname) ("static" . :yes-or-no) ("version" . :decimal) ("visibility" . :visibility-type))
    ("when" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("where-populated" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("version" . :decimal))
    ("with-param" ("default-mode" . :default-mode-type) ("default-validation" . :validation-strip-or-preserve) ("expand-text" . :yes-or-no) ("name" . :eqname) ("tunnel" . :yes-or-no) ("version" . :decimal))
    )
  "(element (attribute . type) …) for the attributes whose VALUE this
   engine can check. See XTSE0020 in src/xslt/validate.lisp.")

;;;; The ENUMERATED types among them, each a restriction of xs:token to
;;;; the schema's own xs:enumeration values, read from
;;;; schema-for-xslt30.xsd with the engine's XPath (2026-10-04):
;;;;   //xs:simpleType[@name = $t]//xs:enumeration/@value
;;;; Until then these types had no rows at all, so new-each-time="Yes"
;;;; (function-0118) or level="every" passed unremarked.
;;;;
;;;; Deliberately NOT carried, measured by the gate the same day:
;;;; xsl:output's method / json-node-output-method / standalone (judged
;;;; by the serialization parameters' one domain instead:
;;;; CHECK-OUTPUT-METHOD's XTSE1570 for method, and since internal record of 2026-12-06
;;;; SERIALIZATION-ATTRIBUTE-DOMAIN-CODE's XTSE0020 for the rest, where
;;;; this note said SEPM0016), and xsl:accept / xsl:expose @component and
;;;; @visibility (CHECK-EXPOSE-ACCEPT-SYNTAX already judges those, and a
;;;; second door reported the one error twice).
(defparameter +xslt-enumerated-value-types+
  '((:yes-or-no-or-maybe "yes" "no" "true" "false" "1" "0" "maybe")
    (:typed-type "yes" "no" "true" "false" "1" "0" "strict" "lax" "unspecified")
    (:on-no-match-type "deep-copy" "shallow-copy" "deep-skip" "shallow-skip" "text-only-copy" "fail")
    (:on-multiple-match-type "use-last" "fail")
    (:level "single" "multiple" "any")
    (:input-type-annotations-type "preserve" "strip" "unspecified")))

;;;; CONTENT MODELS. GENERATED from the same schema, same walk.
;;;;
;;;; ONLY THE CLOSED MODELS — 33 of 81. An element whose content is a
;;;; sequence constructor (xsl:template, xsl:when, every literal result
;;;; element) admits every instruction there is, so its model
;;;; constrains nothing this pass can decide; listing it would invite a
;;;; check that rejects valid stylesheets. A model that names a
;;;; SUBSTITUTION-GROUP HEAD (xsl:declaration stands for twenty
;;;; elements) is open for the same reason — an expansion got wrong
;;;; rejects working stylesheets, and abstaining costs only the checks
;;;; it could not make.
;;;;
;;;; xsl:stylesheet is open, and the route there is worth recording: it
;;;; is declared as nothing but substitutionGroup="xsl:transform" and
;;;; takes its content model from the head. Following that only for
;;;; ATTRIBUTES, as the first walk did, made it a CLOSED model with no
;;;; permitted children — a validator that rejects every stylesheet in
;;;; existence. The generated table is checked into the repo so that
;;;; this kind of mistake is READABLE.
;;;;
;;;; Each row: (element KIND [:mixed] ((child min max) …)).
;;;;   :sequence  children must appear in this order
;;;;   :choice    any order
;;;;   :names     ONLY the permitted names are known — order and
;;;;              occurrence are not, because the schema particle is a
;;;;              compositor nested in a compositor and this shape
;;;;              cannot express it. xsl:fork is the one such element
;;;;              (`several xsl:sequence` OR `one xsl:for-each-group`),
;;;;              and flattening it produced a model demanding an
;;;;              xsl:for-each-group in every fork — 22 rejections of
;;;;              valid stylesheets in the where-populated set, which
;;;;              was already failing for other reasons and so hid it.
;;;; MAX nil is unbounded; :mixed permits text. xsl:copy-of carries
;;;; :mixed because the W3C schema says mixed="true" there, which is
;;;; looser than the prose — and loose is the safe direction.

(defparameter +xslt-content-models+
  '(
    ("accept" :sequence ())
    ("accumulator" :sequence (("accumulator-rule" 1 nil)))
    ("analyze-string" :sequence (("matching-substring" 0 1) ("non-matching-substring" 0 1) ("fallback" 0 nil)))
    ("apply-imports" :sequence (("with-param" 0 nil)))
    ("apply-templates" :choice (("sort" 0 nil) ("with-param" 0 nil)))
    ("attribute-set" :sequence (("attribute" 0 nil)))
    ("call-template" :sequence (("with-param" 0 nil)))
    ("character-map" :sequence (("output-character" 0 nil)))
    ("choose" :sequence (("when" 1 nil) ("otherwise" 0 1)))
    ("context-item" :sequence ())
    ("copy-of" :sequence :mixed ())
    ("decimal-format" :sequence ())
    ("evaluate" :choice :mixed (("with-param" 0 nil) ("fallback" 0 nil)))
    ("expose" :sequence ())
    ("fork" :names :mixed (("fallback" 0 nil) ("sequence" 0 nil) ("for-each-group" 0 nil)))
    ("global-context-item" :sequence ())
    ("import" :sequence ())
    ("import-schema" :sequence (("schema" 0 1)))
    ("include" :sequence ())
    ("merge" :sequence (("merge-source" 1 nil) ("merge-action" 1 1) ("fallback" 0 nil)))
    ("merge-source" :sequence (("merge-key" 1 nil)))
    ("mode" :sequence ())
    ("namespace-alias" :sequence ())
    ("next-iteration" :sequence :mixed (("with-param" 0 nil)))
    ("next-match" :choice (("with-param" 0 nil) ("fallback" 0 nil)))
    ("number" :sequence :mixed ())
    ("output" :sequence :mixed ())
    ("output-character" :sequence ())
    ("override" :choice (("template" 0 nil) ("function" 0 nil) ("variable" 0 nil) ("param" 0 nil) ("attribute-set" 0 nil)))
    ("preserve-space" :sequence ())
    ("strip-space" :sequence ())
    ("text" :sequence :mixed ())
    ("use-package" :choice (("accept" 0 nil) ("override" 0 nil)))
    )
  "(element kind [:mixed] particles) — see XTSE0010 in validate.lisp.")

;;;; The xsl:declaration SUBSTITUTION GROUP, transitively. GENERATED.
;;;;
;;;; What may appear as a child of xsl:stylesheet / xsl:transform. The
;;;; content models above mark that element OPEN, because its particle
;;;; names a substitution-group HEAD and expanding a head wrongly
;;;; rejects working stylesheets — but the head's MEMBERSHIP is a
;;;; closed list the schema states outright, and with it in hand the
;;;; top-level check is not an expansion, it is a lookup.

(defparameter +xslt-declaration-elements+
  '("accumulator" "attribute-set" "character-map" "decimal-format" "function" "global-context-item" "import" "import-schema" "include" "key" "mode" "namespace-alias" "output" "param" "preserve-space" "strip-space" "template" "use-package" "variable")
  "xsl: elements that may be children of xsl:stylesheet — see XTSE0010
   in validate.lisp.

   A substitutionGroup may name SEVERAL heads: xsl:variable is
   declared substitutionGroup=\"xsl:declaration xsl:instruction\",
   being legal in both positions. Read as one token it belonged to
   neither, and a top-level check built on the short list rejected
   every stylesheet with a global variable — which is most of them.")

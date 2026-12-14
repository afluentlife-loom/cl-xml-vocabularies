;;;; package.lisp — Unicode Collation Algorithm (UCA) for XPath.

(defpackage #:cl-xml-vocabularies/collation
  (:use #:cl)
  (:local-nicknames (#:host #:cl-xml-vocabularies/host))
  (:export
   ;; Generator
   #:generate-collation-tables
   ;; Runtime
   #:load-collation-block
   #:collation-compare
   #:collation-contains
   #:collation-starts-with
   #:collation-ends-with
   #:collation-substring-before
   #:collation-substring-after
   #:collation-substring-before-last
   #:collation-substring-after-last
   ;; Registry
   #:register-collation-entries
   #:*collation-table*
   ;; URI parsing
   #:parse-collation-uri
   #:unsupported-collation
   #:unsupported-collation-uri
   #:unsupported-collation-spec-code
   #:+uca-parameters-honoured+
   #:+uca-parameters-lax+
   #:+uca-parameter-values+
   #:+uca-collation-uri+
   #:+html-ascii-case-insensitive-collation-uri+
   #:+test-suite-caseblind-collation-uris+
   #:*relative-collation-base*
   #:ensure-collation-loaded
   ;; Locale tailorings (tailoring.lisp, 2026-10-05)
   #:tailoring-for-lang
   #:parse-tailoring-rules
   ;; The collation object + the default-collation carrier (2026-09-02)
   #:+codepoint-collation-uri+
   #:collation
   #:collation-p
   #:collation-uri
   #:collation-strength
   #:collation-status
   #:resolve-collation
   #:*default-collation*
   #:default-collation-uri
   #:default-collation-strength
   #:effective-collation-strength
   #:resolve-default-collation-list
   ;; The object's operations (Arc 2)
   #:collation-key-string
   #:collation-key-octets
   #:collation-equal-p
   #:collation-less-p
   #:call-with-collation
   ;; Arc 4 — the comparator
   #:collation-uca-version
   #:register-collation-version
   #:+generated-blocks+
   #:collation-sort-key
   #:string-elements
   #:collation-alternate
   #:collation-max-variable
   #:collation-case-first
   #:collation-case-level
   #:collation-numeric
   #:collation-backwards
   #:collation-normalization))

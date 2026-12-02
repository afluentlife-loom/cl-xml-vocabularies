;;;; migration-string-subtype-constructors.lisp — pinning test for
;;;; the string-subtype xs: constructors with functional pattern
;;;; facets.
;;;;
;;;; Migration target: src/eval/eval.lisp `apply-xs-constructor`
;;;; lines ~659-664, the dispatch arm covering xs:anyURI, xs:NCName,
;;;; xs:token, xs:normalizedString, xs:language, xs:Name, xs:NMTOKEN,
;;;; xs:ID — currently val-to-string + wrap, NO PATTERN CHECK.
;;;;
;;;; Reconnaissance (2026-04-27 against current registry HEAD)
;;;; revealed that of these eight types, only TWO have a pattern
;;;; facet that would actually reject anything post-migration:
;;;;
;;;;   xs:language  — pattern compiles correctly under cl-ppcre;
;;;;                  validates "[a-zA-Z]{1,8}(-[a-zA-Z0-9]{1,8})*"
;;;;
;;;;   xs:Name      — pattern is BROKEN in the builtin registry
;;;;                  (rejects valid "foo:bar"); not safe to wire
;;;;                  until the registry-side pattern is corrected.
;;;;
;;;; Three types use the XSD `\i`/`\c` shorthand that cl-ppcre can't
;;;; parse (xs:NCName / xs:ID / xs:IDREF / xs:ENTITY); their
;;;; validators are permissive fallbacks at registration time, so
;;;; wiring them through validate-against-type buys nothing until a
;;;; native XSD regex engine ships. The remaining types
;;;; (xs:anyURI, xs:token, xs:normalizedString, xs:NMTOKEN) have
;;;; only :white-space facets which the current compile-single-facet
;;;; doesn't implement (deferred — that's a transform-then-validate
;;;; concern with a different pipeline shape).
;;;;
;;;; Net migration scope this session: xs:language only. Two real
;;;; rejections (space-bearing input, empty string), plus the
;;;; preserved cases for the well-formed inputs.

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *string-subtype-constructor-contract*
  '(;; ============================================================
    ;; A. PRESERVED — well-formed values, behaviour stays the same.
    ;; ============================================================
    ;; xs:language — RFC-3066-style language tags
    (:input ("language" "en")        :values (:ok :language "en"))
    (:input ("language" "en-US")     :values (:ok :language "en-US"))
    (:input ("language" "en-GB-oed") :values (:ok :language "en-GB-oed"))
    (:input ("language" "fr")        :values (:ok :language "fr"))
    (:input ("language" "zh-Hant")   :values (:ok :language "zh-Hant"))
    ;; Other string subtypes WITHOUT functional pattern validation
    ;; (no migration target this session) — preserved cases prove
    ;; the constructor still works for these unchanged.
    (:input ("anyURI" "http://example.com")
     :values (:ok :anyuri "http://example.com"))
    (:input ("anyURI" "")            :values (:ok :anyuri ""))
    (:input ("token" "hello")        :values (:ok :token "hello"))
    (:input ("normalizedString" "hello") :values (:ok :normalizedstring "hello"))

    ;; ============================================================
    ;; B. CHANGES — invalid xs:language inputs currently silently
    ;;    pass; post-migration they raise FORG0001.
    ;; ============================================================
    (:input ("language" "en US")        ; space — pattern violation
     :values        (:error nil nil)
     :legacy-values (:ok :language "en US")
     :bug "spaces silently accepted in language tag")
    (:input ("language" "")             ; empty — pattern requires ≥1 char
     :values        (:error nil nil)
     :legacy-values (:ok :language "")
     :bug "empty string silently accepted as language tag")
    (:input ("language" "en_US")        ; underscore not allowed
     :values        (:error nil nil)
     :legacy-values (:ok :language "en_US")
     :bug "underscore silently accepted; pattern requires hyphen")
    (:input ("language" "1234")         ; digits in primary subtag
     :values        (:error nil nil)
     :legacy-values (:ok :language "1234")
     :bug "primary-subtag must start with letter")
    (:input ("language" "abcdefghi") ; primary subtag = 9 chars, exceeds 8-char max
     :values        (:error nil nil)
     :legacy-values (:ok :language "abcdefghi")
     :bug "primary-subtag exceeds 8 chars per RFC 3066 / XSD pattern")
    (:input ("language" "en-abcdefghi") ; secondary subtag = 9 chars, exceeds max
     :values        (:error nil nil)
     :legacy-values (:ok :language "en-abcdefghi")
     :bug "secondary-subtag exceeds 8 chars per RFC 3066 / XSD pattern")
    ;; Preserved case: a long-but-valid tag — both subtags ≤ 8 chars
    ;; even though the whole string is long. Migration must not
    ;; reject this; pattern says max-per-subtag, not max-overall.
    (:input ("language" "english-language") ; "english"=7 + "language"=8, both ≤8
     :values (:ok :language "english-language"))))

(defun run-string-subtype-constructor-migration (&key (mode :strict))
  "Run the string-subtype constructor pinning case set in MODE."
  (run-case-set "string-subtype-constructors"
                #'probe-xs-constructor
                *string-subtype-constructor-contract*
                :mode mode))

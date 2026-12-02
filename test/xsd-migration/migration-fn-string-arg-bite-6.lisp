;;;; migration-fn-string-arg-bite-6.lisp — sixth bite of migration #4.
;;;;
;;;; Cohort: three-arg collation forms of the bite-3 binary string
;;;; functions. Each function's optional 3rd $collation argument is
;;;; xs:string (URI of a collation); migration extends each entry's
;;;; per-position list to include the 3rd :string position.
;;;;
;;;;   fn:starts-with($arg1, $arg2, [$collation])
;;;;   fn:ends-with($arg1, $arg2, [$collation])
;;;;   fn:contains($arg1, $arg2, [$collation])
;;;;   fn:substring-before($arg1, $arg2, [$collation])
;;;;   fn:substring-after($arg1, $arg2, [$collation])
;;;;
;;;; The matches/replace/tokenize 3-arg [$flags] forms were already
;;;; covered in bite 4 (their flags arg IS at position 3 in their
;;;; convention entries). This bite covers the binary-function
;;;; family's $collation arg specifically.
;;;;
;;;; Pre-migration probes (2026-04-28 against current eval.lisp HEAD):
;;;;
;;;;   starts-with('hello', 'hel', <codepoint-collation-URI>) → :TRUE  ✓
;;;;   starts-with('hello', 'hel', 42)  → ERROR ("not of type SEQUENCE")
;;;;
;;;; Post-migration: position-3 (when supplied) raises XPTY0004 on
;;;; non-string. Bite 3 already migrated positions 1 and 2; this is
;;;; just the position-3 extension.

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *collation-codepoint-uri*
  "'http://www.w3.org/2005/xpath-functions/collation/codepoint'"
  "The XPath 3.1 default codepoint collation URI; used as the
   benign 3rd-arg value in preserved cases.")

(defun cw3 (expr)
  "Helper: append the codepoint collation URI to EXPR's argument
   list, returning the 3-arg form. Threaded through preserved
   cases below to keep them readable."
  (concatenate 'string expr ", " *collation-codepoint-uri* ")"))

(defparameter *fn-string-arg-bite-6-contract*
  '(;; ============================================================
    ;; A. PRESERVED — 3-arg form with valid collation
    ;; ============================================================
    (:input ("fn:starts-with('hello', 'hel', 'http://www.w3.org/2005/xpath-functions/collation/codepoint')")
     :values (:ok :true))
    (:input ("fn:ends-with('hello', 'lo', 'http://www.w3.org/2005/xpath-functions/collation/codepoint')")
     :values (:ok :true))
    (:input ("fn:contains('hello', 'ell', 'http://www.w3.org/2005/xpath-functions/collation/codepoint')")
     :values (:ok :true))
    (:input ("fn:substring-before('hello world', ' ', 'http://www.w3.org/2005/xpath-functions/collation/codepoint')")
     :values (:ok "hello"))
    (:input ("fn:substring-after('hello world', ' ', 'http://www.w3.org/2005/xpath-functions/collation/codepoint')")
     :values (:ok "world"))

    ;; ============================================================
    ;; B. CHANGES — non-string collation arg → clean XPTY0004
    ;;    Pre-migration: errors with "not of type SEQUENCE" (the
    ;;    impl's downstream type assertion).
    ;; ============================================================
    (:input ("fn:starts-with('hello', 'hel', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "collation arg currently errors with wrong-shape 'not of type SEQUENCE'")
    (:input ("fn:ends-with('hello', 'lo', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "collation arg currently errors with wrong-shape")
    (:input ("fn:contains('hello', 'ell', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "collation arg currently errors with wrong-shape")
    (:input ("fn:substring-before('hello world', ' ', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "collation arg currently errors with wrong-shape")
    (:input ("fn:substring-after('hello world', ' ', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "collation arg currently errors with wrong-shape")
    ;; Boolean collation arg
    (:input ("fn:starts-with('hello', 'hel', true())")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "boolean in collation position; currently wrong-shape")))

(defun run-fn-string-arg-bite-6-migration (&key (mode :strict))
  "Run the bite-6 three-arg collation cohort pinning case set."
  (run-case-set "fn-string-arg-bite-6"
                #'probe-xpath-expr
                *fn-string-arg-bite-6-contract*
                :mode mode))

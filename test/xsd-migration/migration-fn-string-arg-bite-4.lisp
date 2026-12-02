;;;; migration-fn-string-arg-bite-4.lisp — fourth bite of migration #4.
;;;;
;;;; Cohort: multi-arg xs:string functions. Three or four xs:string
;;;; positions per function. Mechanical extension of bite 3's per-
;;;; position-uniform pattern; convention table just gets longer
;;;; per-position lists.
;;;;
;;;;   fn:replace($input as xs:string?, $pattern as xs:string,
;;;;              $replacement as xs:string,
;;;;              [$flags as xs:string])
;;;;   fn:matches($input as xs:string?, $pattern as xs:string,
;;;;              [$flags as xs:string])
;;;;   fn:tokenize($input as xs:string?, $pattern as xs:string,
;;;;               [$flags as xs:string])
;;;;   fn:translate($arg as xs:string?, $mapString as xs:string,
;;;;                $transString as xs:string)
;;;;
;;;; Notably NOT in scope:
;;;;
;;;;   fn:concat($arg1 as xs:anyAtomicType?, ...) — deliberately
;;;;   takes anyAtomicType and converts to string. Adding :string
;;;;   convention would break correct behaviour. Same exclusion
;;;;   shape as fn:string in bite 2.
;;;;
;;;; Pre-migration probes (2026-04-28 against current eval.lisp HEAD):
;;;;
;;;;   replace(42, 'l', 'L')        → "42"   (silent val-to-string)
;;;;   replace('hello', 42, 'L')    → ERROR  (wrong-shape "not of type SEQUENCE")
;;;;   replace('hello', 'l', 42)    → ERROR  (same)
;;;;   replace('hello', 'L', 'l', 42) → ERROR (different wrong-shape "not of type VECTOR")
;;;;   matches(42, '^4')            → :TRUE  (silent val-to-string '42')
;;;;   matches('hello', 42)         → ERROR  (wrong-shape)
;;;;   tokenize(42, ',')            → ("42") (silent val-to-string)
;;;;   tokenize('a,b', 42)          → ERROR  (wrong-shape)
;;;;   translate(42, 'el', 'EL')    → ERROR  (wrong-shape)
;;;;   translate('hello', 42, 'EL') → ERROR  (wrong-shape)
;;;;   translate('hello', 'el', 42) → ERROR  (wrong-shape)
;;;;
;;;; Position-1 silent-val-to-string is the impactful change (3
;;;; functions); positions 2-4 are mostly wrong-message-to-clean-
;;;; message improvements (the same pattern as bite 1's upper-case
;;;; / lower-case and bite 2's encode-for-uri / iri-to-uri /
;;;; escape-html-uri).

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *fn-string-arg-bite-4-contract*
  '(;; ============================================================
    ;; A. PRESERVED — string + empty inputs preserved per function
    ;; ============================================================
    (:input ("fn:replace('hello', 'l', 'L')")        :values (:ok "heLLo"))
    (:input ("fn:replace('hello', 'l', 'L', 'i')")   :values (:ok "heLLo"))
    (:input ("fn:replace((), 'l', 'L')")             :values (:ok ""))
    (:input ("fn:matches('hello', '^h')")            :values (:ok :true))
    (:input ("fn:matches('hello', '^x')")            :values (:ok :false))
    (:input ("fn:tokenize('a,b,c', ',')")            :values (:ok ("a" "b" "c")))
    (:input ("fn:translate('hello', 'el', 'EL')")    :values (:ok "hELLo"))

    ;; ============================================================
    ;; B. CHANGES — Position-1 silent val-to-string → XPTY0004
    ;; ============================================================
    (:input ("fn:replace(42, 'l', 'L')")
     :values        (:error :XPTY0004)
     :legacy-values (:ok "42")
     :bug "first arg silent val-to-string accepts integer")
    (:input ("fn:matches(42, '^4')")
     :values        (:error :XPTY0004)
     :legacy-values (:ok :true)
     :bug "first arg silent val-to-string '42' matches '^4' silently")
    (:input ("fn:tokenize(42, ',')")
     :values        (:error :XPTY0004)
     :legacy-values (:ok ("42"))
     :bug "first arg silent val-to-string accepts integer")

    ;; ============================================================
    ;; C. CHANGES — Position-2+ wrong-message → clean XPTY0004
    ;; ============================================================
    ;; replace
    (:input ("fn:replace('hello', 42, 'L')")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "pattern arg currently errors with 'not of type SEQUENCE'")
    (:input ("fn:replace('hello', 'l', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "replacement arg currently errors with 'not of type SEQUENCE'")
    (:input ("fn:replace('hello', 'L', 'l', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "flags arg currently errors with 'not of type VECTOR'")
    ;; matches
    (:input ("fn:matches('hello', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "pattern arg currently errors with 'not of type SEQUENCE'")
    (:input ("fn:matches('hello', 'h', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "flags arg currently errors with wrong message")
    ;; tokenize
    (:input ("fn:tokenize('a,b', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "pattern arg currently errors with 'not of type SEQUENCE'")
    ;; translate
    (:input ("fn:translate(42, 'el', 'EL')")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "first arg currently errors with 'not of type VECTOR' — silent passthrough")
    (:input ("fn:translate('hello', 42, 'EL')")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "mapString arg currently errors with 'not of type SEQUENCE'")
    (:input ("fn:translate('hello', 'el', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "transString arg currently errors with 'not of type SEQUENCE'")))

(defun run-fn-string-arg-bite-4-migration (&key (mode :strict))
  "Run the bite-4 multi-arg xs:string cohort pinning case set."
  (run-case-set "fn-string-arg-bite-4"
                #'probe-xpath-expr
                *fn-string-arg-bite-4-contract*
                :mode mode))

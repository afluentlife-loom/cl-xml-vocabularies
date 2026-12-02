;;;; migration-fn-string-arg-bite-2.lisp — second bite of migration #4.
;;;;
;;;; Cohort: monadic xs:string? extensions plus fn:lang's first
;;;; argument. All use the :string convention introduced in bite 1
;;;; (commit 944681c). No new helper; just convention-table additions.
;;;;
;;;;   fn:normalize-space($arg as xs:string?) (1-arg form)
;;;;   fn:encode-for-uri($uri-part as xs:string?)
;;;;   fn:iri-to-uri($iri as xs:string?)
;;;;   fn:escape-html-uri($uri as xs:string?)
;;;;   fn:string-to-codepoints($arg as xs:string?)
;;;;   fn:lang($testlang as xs:string?, $node as node())  -- first arg
;;;;
;;;; Pre-migration probes (2026-04-28 against current eval.lisp HEAD):
;;;;
;;;;   normalize-space(42)        → "42"     (silent val-to-string)
;;;;   normalize-space(true())    → "true"   (silent val-to-string)
;;;;   encode-for-uri(42)         → ERROR    ("not of type VECTOR" — wrong msg)
;;;;   iri-to-uri(42)             → ERROR    ("not of type VECTOR" — wrong msg)
;;;;   escape-html-uri(42)        → ERROR    ("not of type VECTOR" — wrong msg)
;;;;   string-to-codepoints(42)   → (52 50)  (silent codepoints of "42")
;;;;   lang(42, /)                → :FALSE   (silent val-to-string of testlang)
;;;;
;;;; Post-migration: all six raise XPTY0004 with a clean error
;;;; message via coerce-string-arg. The "currently errors with
;;;; wrong message" cases (encode-for-uri, iri-to-uri, escape-html-
;;;; uri) preserve at the test-level (still :error) but improve at
;;;; the message-level — same pattern as bite 1's upper-case/
;;;; lower-case.

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *fn-string-arg-bite-2-contract*
  '(;; ============================================================
    ;; A. PRESERVED — string + empty inputs preserved.
    ;; ============================================================
    (:input ("fn:normalize-space('  hello  world  ')")  :values (:ok "hello world"))
    (:input ("fn:normalize-space(())")                  :values (:ok ""))
    (:input ("fn:encode-for-uri('hello world')")        :values (:ok "hello%20world"))
    (:input ("fn:encode-for-uri('')")                   :values (:ok ""))
    (:input ("fn:iri-to-uri('hello world')")            :values (:ok "hello%20world"))
    (:input ("fn:escape-html-uri('hello world')")       :values (:ok "hello world"))
    (:input ("fn:string-to-codepoints('AB')")           :values (:ok (65 66)))
    (:input ("fn:string-to-codepoints(())")             :values (:ok nil))
    (:input ("fn:string-to-codepoints('')")             :values (:ok nil))

    ;; ============================================================
    ;; B. CHANGES — non-string atomic inputs flip to XPTY0004.
    ;; ============================================================
    ;; normalize-space silent val-to-string
    (:input ("fn:normalize-space(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:ok "42")
     :bug "silent val-to-string accepts integer")
    (:input ("fn:normalize-space(true())")
     :values        (:error :XPTY0004)
     :legacy-values (:ok "true")
     :bug "silent val-to-string accepts boolean")
    ;; encode-for-uri wrong-message → clean XPTY0004
    (:input ("fn:encode-for-uri(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "currently errors with 'not of type VECTOR' — improves to XPTY0004")
    ;; iri-to-uri wrong-message → clean XPTY0004
    (:input ("fn:iri-to-uri(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "currently errors with wrong message")
    ;; escape-html-uri wrong-message → clean XPTY0004
    (:input ("fn:escape-html-uri(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "currently errors with wrong message")
    ;; string-to-codepoints silent codepoints-of-stringified
    (:input ("fn:string-to-codepoints(42)")
     :values        (:error :XPTY0004)
     :legacy-values (:ok (52 50))
     :bug "silent codepoints of val-to-string '42' = (52 50)")
    (:input ("fn:string-to-codepoints(3.14)")
     :values        (:error :XPTY0004)
     :legacy-values (:ok (51 46 49 52))
     :bug "silent codepoints of val-to-string '3.14'")
    ;; lang first-arg silent val-to-string
    (:input ("fn:lang(42, ())")
     :values        (:error :XPTY0004)
     :legacy-values (:ok :false)
     :bug "silent val-to-string of testlang; second arg was `/`, which
            with no context item is now err:XPDY0002 (2026-08-31) and
            masked the arg-1 check this cell exists for. `/` never
            delivered a node here — it evaluated to the empty sequence,
            so `()` is what the cell was ALWAYS measuring, now written
            down. See docs/census-targets/absent-context-item-xpdy0002.md.")))

(defun run-fn-string-arg-bite-2-migration (&key (mode :strict))
  "Run the bite-2 cohort pinning case set in MODE."
  (run-case-set "fn-string-arg-bite-2"
                #'probe-xpath-expr
                *fn-string-arg-bite-2-contract*
                :mode mode))

;;;; migration-fn-string-arg-bite-5.lisp — fifth bite of migration #4.
;;;;
;;;; Cohort (currently single user): xs:integer* sequence-of-integer
;;;; parameter type. First architectural step into per-item type
;;;; checking — distinct from the singleton-shape conventions of
;;;; bites 1-4 (single value validated; this validates each item
;;;; in a sequence).
;;;;
;;;;   fn:codepoints-to-string($arg as xs:integer*) as xs:string
;;;;
;;;; Per-item dispatch: each item in the input sequence must be a
;;;; CL integer (or a typed-value wrapping one — xs:int, xs:byte,
;;;; etc. are valid xs:integer subtypes per spec). Empty sequence
;;;; passes; non-integer items (doubles, strings, booleans) raise
;;;; XPTY0004.
;;;;
;;;; Pre-migration probes (2026-04-28 against current eval.lisp HEAD):
;;;;
;;;;   codepoints-to-string((65, 66, 67))         → "ABC"  (correct)
;;;;   codepoints-to-string(())                   → ""     (correct)
;;;;   codepoints-to-string(65)                   → "A"    (correct)
;;;;   codepoints-to-string((65.5, 66, 67))       → "BBC"  (silent coerce)
;;;;   codepoints-to-string((65, 'B', 67))        → ERROR  (wrong-msg
;;;;                                                       "not of type
;;;;                                                       (MOD 1114112)")
;;;;   codepoints-to-string((xs:int(65), xs:int(66)))  → ERROR (xs:int not
;;;;                                                            unwrapped —
;;;;                                                            spec bug)
;;;;   codepoints-to-string((65, true(), 67))     → ERROR (wrong-msg)
;;;;
;;;; Post-migration: the silent double case raises XPTY0004; the
;;;; wrong-message non-integer cases produce clean messages; AND
;;;; the typed-value-wrapping-integer case now passes (xs:int IS a
;;;; valid xs:integer subtype per spec). The latter is a real
;;;; correctness fix — the spec bug surfaced by bite 5's
;;;; reconnaissance.
;;;;
;;;; Architectural step recorded: new :integer-list convention.
;;;; Cohort is currently 1 (codepoints-to-string only); document
;;;; the precedent for next per-item-narrow-type case if/when it
;;;; lands. Convention table now at 6 keywords (:atomic, :node,
;;;; :item*, :numeric, :string, :integer-list); approaching the
;;;; cohort-exhaustion threshold (~5-6) where refactoring to a
;;;; more general scheme would be considered. Filed.

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *fn-string-arg-bite-5-contract*
  '(;; ============================================================
    ;; A. PRESERVED — integer + empty + singleton inputs
    ;; ============================================================
    (:input ("fn:codepoints-to-string((65, 66, 67))")     :values (:ok "ABC"))
    (:input ("fn:codepoints-to-string(())")               :values (:ok ""))
    (:input ("fn:codepoints-to-string(65)")               :values (:ok "A"))
    ;; Single-item sequence
    (:input ("fn:codepoints-to-string((72))")             :values (:ok "H"))

    ;; ============================================================
    ;; B. CHANGES — silent coercion → clean XPTY0004
    ;; ============================================================
    ;; Silent double coercion
    (:input ("fn:codepoints-to-string((65.5, 66, 67))")
     :values        (:error :XPTY0004)
     :legacy-values (:ok "BBC")
     :bug "silent coercion of double 65.5 to integer codepoint")
    ;; Wrong-message → clean XPTY0004 cases
    (:input ("fn:codepoints-to-string((65, 'B', 67))")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "non-integer item currently errors with 'not of type (MOD 1114112)'")
    (:input ("fn:codepoints-to-string(('A', 'B'))")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "all-string sequence currently errors with wrong-shape")
    (:input ("fn:codepoints-to-string((65, true(), 67))")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "boolean item currently errors with wrong-shape")

    ;; ============================================================
    ;; C. CORRECTNESS FIX — typed-value-wrapped integers now accepted
    ;; ============================================================
    ;; xs:int / xs:byte are valid xs:integer subtypes per spec; the
    ;; impl previously failed to unwrap them at the codepoint
    ;; conversion site. Bite 5's per-item validation unwraps before
    ;; delegating, fixing the spec bug.
    (:input ("fn:codepoints-to-string((xs:int(65), xs:int(66), xs:int(67)))")
     :values        (:ok "ABC")
     :legacy-values (:error nil)
     :bug "xs:int IS xs:integer per spec; impl previously failed to unwrap typed-values")
    (:input ("fn:codepoints-to-string((xs:byte(72), xs:byte(105)))")
     :values        (:ok "Hi")
     :legacy-values (:error nil)
     :bug "xs:byte values rejected pre-migration; valid post")
    (:input ("fn:codepoints-to-string((xs:short(72), xs:byte(105)))")
     :values        (:ok "Hi")
     :legacy-values (:error nil)
     :bug "mixed narrow-integer subtypes; all valid xs:integer per spec")))

(defun run-fn-string-arg-bite-5-migration (&key (mode :strict))
  "Run the bite-5 xs:integer* cohort pinning case set."
  (run-case-set "fn-string-arg-bite-5"
                #'probe-xpath-expr
                *fn-string-arg-bite-5-contract*
                :mode mode))

;;;; migration-fn-string-arg-bite-13.lisp — bite 13 of migration #4.
;;;;
;;;; Cohort: previously-missed string-arg functions surfaced via
;;;; aggregate-functions reconnaissance. Four functions; uses
;;;; existing :xs-string registry entry plus existing :numeric
;;;; keyword for fn:format-number's first-arg.
;;;;
;;;;   fn:compare($comp1 as xs:string?, $comp2 as xs:string?,
;;;;              [$collation as xs:string])
;;;;   fn:codepoint-equal($comp1 as xs:string?, $comp2 as xs:string?)
;;;;   fn:format-number($value as xs:numeric?, $picture as xs:string,
;;;;                    [$decimal-format-name as xs:string])
;;;;   fn:resolve-QName($qname as xs:string?, $element as element())
;;;;
;;;; fn:compare and fn:codepoint-equal are essentially additional
;;;; members of bite 3's cohort that weren't in the original
;;;; reconnaissance — same shape, same convention.
;;;;
;;;; fn:format-number's first-arg uses :numeric (existing keyword)
;;;; not the tuple form. Mixed-shape entry demonstrates the
;;;; convention table accepts both forms within one row.
;;;;
;;;; fn:resolve-QName's second arg is element() per spec. We use
;;;; :node convention (any node type — tightening to element-only
;;;; would be a separate architectural step beyond this bite's
;;;; scope). The first-arg migration is what catches the silent
;;;; val-to-string bug.
;;;;
;;;; Pre-migration probes (2026-04-28):
;;;;
;;;;   compare(42, 'b')                  → -1 (silent val-to-string)
;;;;   codepoint-equal(42, 'a')          → :FALSE (silent)
;;;;   format-number('abc', '0.00')      → "NaN" (silent NaN-conversion)
;;;;                                       [fixed 2026-08-23: XPTY0004]
;;;;   format-number(1234, 42)           → ERROR ("not of type SEQUENCE")
;;;;   resolve-QName(42, /)              → struct with "42" local-name (silent)

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *fn-string-arg-bite-13-contract*
  '(;; ============================================================
    ;; A. PRESERVED — valid inputs
    ;; ============================================================
    (:input ("fn:compare('a', 'b')")              :values (:ok -1))
    (:input ("fn:compare('a', 'a')")              :values (:ok 0))
    (:input ("fn:compare('b', 'a')")              :values (:ok 1))
    (:input ("fn:codepoint-equal('a', 'a')")      :values (:ok :true))
    (:input ("fn:codepoint-equal('a', 'b')")      :values (:ok :false))
    (:input ("fn:format-number(1234.5, '#,##0.00')") :values (:ok "1,234.50"))

    ;; ============================================================
    ;; B. CHANGES — non-string args silently accepted
    ;; ============================================================
    ;; compare — both positions
    (:input ("fn:compare(42, 'b')")
     :values        (:error :XPTY0004)
     :legacy-values (:ok -1)
     :bug "silent val-to-string of integer in first position")
    (:input ("fn:compare('a', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:ok -1)
     :bug "silent val-to-string in second position")
    ;; codepoint-equal
    (:input ("fn:codepoint-equal(42, 'a')")
     :values        (:error :XPTY0004)
     :legacy-values (:ok :false)
     :bug "silent val-to-string in first position")
    (:input ("fn:codepoint-equal('a', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:ok :false)
     :bug "silent val-to-string in second position")
    ;; format-number — non-numeric first arg: NOT migrated by this
    ;; TIGHTENED 2026-08-23 — this pin did exactly what it was put
    ;; here for. It was recorded as ":ok NaN" with the note "filed for
    ;; per-fn impl tightening; convention can't reject this", to track
    ;; when / if the per-function impl tightened. The CONVENTION
    ;; tightened instead: item 5 of docs/fuzz-findings-scope.md made
    ;; :numeric refuse a non-numeric at the conversion boundary
    ;; (eval::coerce-numeric-arg), so the rejection the note said the
    ;; convention could not do is now precisely where it happens — and
    ;; fn:format-number needs no guard of its own after all.
    ;;
    ;; ARBITRATED AGAINST SAXON, not asserted: SaxonC-HE refuses
    ;; `format-number('abc', '0.00')` at stylesheet compilation, and
    ;; accepts `format-number(xs:untypedAtomic('12'), '0.00')` → 12.00,
    ;; which is the same pair of answers this engine now gives. The old
    ;; "NaN" recorded what the implementation DID, not what F&O §4.7.4
    ;; says — the failure mode emit-xslt-cases.lisp's header names
    ;; ("the expected values are MEASURED, not asserted").
    (:input ("fn:format-number('abc', '0.00')")
     :values        (:error :XPTY0004)
     :legacy-values (:ok "NaN"))
    ;; format-number — non-string picture (already errored, wrong-msg)
    (:input ("fn:format-number(1234, 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:error nil)
     :bug "currently 'not of type SEQUENCE'; cleans up to XPTY0004")
    ;; resolve-QName — non-string first arg
    (:input ("fn:resolve-QName(42, ())")
     :values        (:error :XPTY0004)
     :legacy-values (:ok :silently-produces-qname)  ; placeholder
     :bug "silent val-to-string produces QName with '42' local-name.
            Second arg was `/`; see bite-2's note — with no context item
            it is now err:XPDY0002, and it only ever meant `()` here.")))

(defun run-fn-string-arg-bite-13-migration (&key (mode :strict))
  "Run the bite-13 missed-string-arg cohort."
  (run-case-set "fn-string-arg-bite-13"
                #'probe-xpath-expr
                *fn-string-arg-bite-13-contract*
                :mode mode))

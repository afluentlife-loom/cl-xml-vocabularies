;;;; migration-fn-string-arg-bite-3.lisp — third bite of migration #4.
;;;;
;;;; Cohort: binary xs:string functions. First time the convention
;;;; table fans out :string per-position uniformly across multiple
;;;; functions (bite 2 set precedent for one position via fn:lang's
;;;; :string :node).
;;;;
;;;;   fn:starts-with($arg1 as xs:string?, $arg2 as xs:string?)
;;;;   fn:ends-with($arg1 as xs:string?, $arg2 as xs:string?)
;;;;   fn:contains($arg1 as xs:string?, $arg2 as xs:string?)
;;;;   fn:substring-before($arg1 as xs:string?, $arg2 as xs:string?)
;;;;   fn:substring-after($arg1 as xs:string?, $arg2 as xs:string?)
;;;;
;;;; All five also accept an optional 3rd $collation argument; not
;;;; covered in this bite — its position would fall through to
;;;; :atomic per the existing convention table semantics, which is
;;;; tolerable for now (the collation URI is itself a string in
;;;; practice). Three-arg form covered in a follow-up bite if
;;;; conformance signals it matters.
;;;;
;;;; Pre-migration probes (2026-04-28 against current eval.lisp HEAD):
;;;;
;;;;   starts-with(42, 'h')        → :FALSE  (silent val-to-string '42')
;;;;   starts-with('hello', 42)    → :FALSE  (same; '42' is not in 'hello')
;;;;   starts-with(true(), 't')    → :TRUE   ('true' starts with 't' silently)
;;;;   ends-with(42, 'o')          → :FALSE
;;;;   ends-with('hello', 42)      → :FALSE
;;;;   contains(42, 'e')           → :FALSE
;;;;   contains('hello', 42)       → :FALSE
;;;;   substring-before(42, ' ')   → ""      (no space found in '42')
;;;;   substring-before('hello world', 42)  → ""    (no '42' found)
;;;;   substring-after(42, ' ')    → ""
;;;;   substring-after('hello world', 42)   → ""
;;;;
;;;; Post-migration: all eleven raise XPTY0004 with clean message via
;;;; coerce-string-arg per position. Empty-sequence edge cases stay
;;;; preserved (xs:string? allows ()).

(in-package #:cl-xml-vocabularies/xsd-migration-test)

(defparameter *fn-string-arg-bite-3-contract*
  '(;; ============================================================
    ;; A. PRESERVED — string + string + empty inputs
    ;; ============================================================
    (:input ("fn:starts-with('hello', 'hel')")        :values (:ok :true))
    (:input ("fn:starts-with('hello', '')")           :values (:ok :true))
    (:input ("fn:starts-with('', 'a')")               :values (:ok :false))
    (:input ("fn:starts-with((), 'h')")               :values (:ok :false))
    (:input ("fn:starts-with('hello', ())")           :values (:ok :true))
    (:input ("fn:ends-with('hello', 'lo')")           :values (:ok :true))
    (:input ("fn:ends-with('hello', '')")             :values (:ok :true))
    (:input ("fn:contains('hello', 'ell')")           :values (:ok :true))
    (:input ("fn:contains('hello', '')")              :values (:ok :true))
    (:input ("fn:substring-before('hello world', ' ')") :values (:ok "hello"))
    (:input ("fn:substring-before('hello', 'x')")     :values (:ok ""))
    (:input ("fn:substring-after('hello world', ' ')") :values (:ok "world"))
    (:input ("fn:substring-after('hello', 'x')")      :values (:ok ""))

    ;; ============================================================
    ;; B. CHANGES — non-string in either position → XPTY0004
    ;; ============================================================
    ;; starts-with — first arg
    (:input ("fn:starts-with(42, 'h')")
     :values        (:error :XPTY0004)
     :legacy-values (:ok :false)
     :bug "first arg silent val-to-string accepts integer")
    (:input ("fn:starts-with(true(), 't')")
     :values        (:error :XPTY0004)
     :legacy-values (:ok :true)
     :bug "first arg silent val-to-string of boolean produces 'true' which starts-with 't'")
    ;; starts-with — second arg
    (:input ("fn:starts-with('hello', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:ok :false)
     :bug "second arg silent val-to-string accepts integer")
    ;; ends-with
    (:input ("fn:ends-with(42, 'o')")
     :values        (:error :XPTY0004)
     :legacy-values (:ok :false)
     :bug "first arg silent val-to-string accepts integer")
    (:input ("fn:ends-with('hello', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:ok :false)
     :bug "second arg silent val-to-string accepts integer")
    ;; contains
    (:input ("fn:contains(42, 'e')")
     :values        (:error :XPTY0004)
     :legacy-values (:ok :false)
     :bug "first arg silent val-to-string accepts integer")
    (:input ("fn:contains('hello', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:ok :false)
     :bug "second arg silent val-to-string accepts integer")
    ;; substring-before
    (:input ("fn:substring-before(42, ' ')")
     :values        (:error :XPTY0004)
     :legacy-values (:ok "")
     :bug "first arg silent val-to-string of integer; no space found in '42'")
    (:input ("fn:substring-before('hello world', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:ok "")
     :bug "second arg silent val-to-string; no '42' found")
    ;; substring-after
    (:input ("fn:substring-after(42, ' ')")
     :values        (:error :XPTY0004)
     :legacy-values (:ok "")
     :bug "first arg silent val-to-string")
    (:input ("fn:substring-after('hello world', 42)")
     :values        (:error :XPTY0004)
     :legacy-values (:ok "")
     :bug "second arg silent val-to-string")))

(defun run-fn-string-arg-bite-3-migration (&key (mode :strict))
  "Run the bite-3 binary-string cohort pinning case set in MODE."
  (run-case-set "fn-string-arg-bite-3"
                #'probe-xpath-expr
                *fn-string-arg-bite-3-contract*
                :mode mode))

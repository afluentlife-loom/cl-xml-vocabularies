;;;; migration-tier2-callers.lisp — pinning tests for callers that
;;;; route through xn:parse-xnum but wrap it in their own contract.
;;;;
;;;; Each caller inherits parse-xnum's input handling but imposes its
;;;; own RETURN-shape contract on top. Those contracts are distinct
;;;; and silently-driftable — a wrapper change in parse-xnum or a
;;;; refactor in the caller could accidentally alter what the public
;;;; surface returns without anyone noticing until a downstream
;;;; spec test fails much later.
;;;;
;;;; The three contracts pinned here:
;;;;
;;;;   fn:|number|             — NaN on failure, always coerce to double,
;;;;                             infinity sentinels pass through
;;;;   xslt::parse-number      — NIL on failure/infinity/NaN, preserves
;;;;                             integer vs double shape (used for
;;;;                             xsl:template/@priority — NIL means
;;;;                             "compute default priority")
;;;;   xslt::coerce-to-number  — 0 on invalid, sentinel pass-through for
;;;;                             infinity/NaN (used for xsl:number/@value)
;;;;
;;;; These are NOT migration tests — none of these sites is being
;;;; changed. They're characterization tests guarding against silent
;;;; drift, exactly as Feathers intended: "put the vise around the
;;;; legacy code so you know what breaks when something changes."

(in-package #:cl-xml-vocabularies/reader-migration-test)

;;; ===================================================================
;;; fn:|number| — public XPath function
;;; ===================================================================

(defparameter *fn-number-contract*
  '(;; Canonical successes — always double-float, never integer.
    (:input "0"        :values (0.0d0))
    (:input "42"       :values (42.0d0))
    (:input "-7"       :values (-7.0d0))
    (:input "3.14"     :values (3.14d0))
    (:input "1.5e3"    :values (1500.0d0))
    ;; Infinity sentinels — pass through unchanged.
    (:input "INF"      :values (:+inf))
    (:input "-INF"     :values (:-inf))
    ;; "Infinity" is NOT an xs:double lexical form, and fn:number CASTS
    ;; (F&O 3.1 §4.5.1): NaN. This pin said :+inf until 2026-09-23 — the
    ;; quirk inherited from parse-xnum, marked :legacy here in advance of
    ;; the day it was decided. fn:number now reads through the xs:double
    ;; lexer (%NUMBER-OF-STRING); SaxonJ-HE 13.0 answers NaN. parse-xnum
    ;; itself still accepts it (its own pin, migration-parse-xnum.lisp).
    (:input "Infinity" :values (:nan))
    ;; A negative zero keeps its sign (the integral "-0" was the integer 0).
    (:input "-0"       :values (-0.0d0))
    ;; NaN sentinel.
    (:input "NaN"      :values (:nan))
    ;; Failures — return NaN, not nil, not raise.
    (:input ""         :values (:nan))
    (:input "abc"      :values (:nan))
    (:input "1/2"      :values (:nan)
                       :bug "pre-reader-migration the CL reader accepted this")
    ;; Whitespace tolerated.
    (:input "  42  "   :values (42.0d0))))

(defun run-fn-number-migration ()
  "Pinning test for com.afluentlife.fn::|number|."
  (let ((fn (find-symbol "number" "com.afluentlife.fn")))
    (unless fn
      (error "fn:|number| symbol not found — check vocabulary loading"))
    (run-case-set "fn:number"
                  (lambda (input) (funcall fn input))
                  *fn-number-contract*)))

;;; ===================================================================
;;; xslt::parse-number — xsl:template/@priority parser
;;; ===================================================================

(defparameter *xslt-parse-number-contract*
  '(;; Integer-shaped → integer.
    (:input "0"        :values (0))
    (:input "42"       :values (42))
    (:input "-7"       :values (-7))
    ;; Decimal/double-shaped → double.
    (:input "3.14"     :values (3.14d0))
    (:input "1.5e3"    :values (1500.0d0))
    (:input "1.5"      :values (1.5d0))
    ;; Infinity / NaN — rejected (returns NIL). parse-number specifically
    ;; requires a real number for @priority; sentinels aren't useful there.
    (:input "INF"      :values (nil))
    (:input "-INF"     :values (nil))
    (:input "NaN"      :values (nil))
    (:input "Infinity" :values (nil))
    ;; Failures — NIL. Caller uses NIL as "no explicit priority, compute
    ;; from pattern specificity" — never surfaces as a number.
    (:input ""         :values (nil))
    (:input "abc"      :values (nil))
    (:input "1/2"      :values (nil))
    ;; Whitespace tolerated via parse-xnum.
    (:input "  42  "   :values (42))))

(defun run-xslt-parse-number-migration ()
  "Pinning test for cl-xml-vocabularies/xslt::parse-number."
  (let ((fn (find-symbol "PARSE-NUMBER" :cl-xml-vocabularies/xslt)))
    (unless fn
      (error "xslt::parse-number symbol not found"))
    (run-case-set "xslt::parse-number"
                  (lambda (input) (funcall fn input))
                  *xslt-parse-number-contract*)))

;;; ===================================================================
;;; xslt::coerce-to-number — xsl:number/@value coercion
;;; ===================================================================

(defparameter *xslt-coerce-to-number-contract*
  '(;; RETARGETED 2026-09-18: xslt::coerce-to-number is gone, replaced by
    ;; XSL-NUMBER-PLACE-MARKERS, which applies XSLT 3.0 §12.2 —
    ;; xs:integer(round(number($V))) per item, XTDE0980 for anything that
    ;; is not a non-negative integer. The pinned contract below was the
    ;; old one's "failures → 0", which printed 0 where the spec (and
    ;; SaxonJ-HE 13.0) raise; the reader is still parse-xnum.
    (:input "0"        :values ((0)))
    (:input "42"       :values ((42)))
    (:input "-7"       :values (:xtde0980))
    (:input "3.14"     :values ((3)))
    (:input "1.5e3"    :values ((1500)))
    (:input "1.5"      :values ((2)))
    (:input "INF"      :values (:xtde0980))
    (:input "-INF"     :values (:xtde0980))
    (:input "NaN"      :values (:xtde0980))
    (:input ""         :values (:xtde0980))
    (:input "abc"      :values (:xtde0980))
    (:input "1/2"      :values (:xtde0980)
                       :bug "now-closed read-from-string footgun")
    (:input "  42  "   :values ((42)))))

(defun run-xslt-coerce-to-number-migration ()
  "Pinning test for xsl:number/@value's reader — since 2026-09-18
   cl-xml-vocabularies/xslt::xsl-number-place-markers (the §12.2 rule);
   a raised error reads as :XTDE0980."
  (let ((fn (find-symbol "XSL-NUMBER-PLACE-MARKERS" :cl-xml-vocabularies/xslt)))
    (unless fn
      (error "xslt::xsl-number-place-markers symbol not found"))
    (run-case-set "xslt::xsl-number-place-markers"
                  (lambda (input)
                    (handler-case (funcall fn input nil)
                      (error () :xtde0980)))
                  *xslt-coerce-to-number-contract*)))

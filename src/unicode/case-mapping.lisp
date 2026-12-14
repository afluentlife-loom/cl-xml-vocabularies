;;;; case-mapping.lisp — Unicode case mapping with expansion.
;;;;
;;;; Per F&O 3.1 §5.4.7 fn:upper-case and F&O 3.1 §5.4.8 fn:lower-case:
;;;; locale-insensitive Unicode Default Case Algorithm (no Turkic /
;;;; Lithuanian / Azeri tailoring), INCLUDING the SpecialCasing
;;;; expansions (ß→SS, ﬓ→ՄՆ, ﬃ→FFI) and the Final_Sigma positional
;;;; rule (Σ → ς at word end, σ elsewhere).
;;;;
;;;; v0.1 hand-carried the SpecialCasing expansion table and a
;;;; Final_Sigma detector over a char-upcase/char-downcase
;;;; fallthrough. That fallthrough silently missed the UnicodeData
;;;; 1:1 mappings SBCL's char functions do not perform — µ (U+00B5)
;;;; → Μ, the Greek symbol letters ϑ→Θ ϕ→Φ ϖ→Π ϰ→Κ ϱ→Ρ ϵ→Ε ϴ→θ —
;;;; found 2026-08-07 via QT3 fn-upper-case-18/19, fn-lower-case-19.
;;;;
;;;; v0.2 delegates to SB-UNICODE, whose uppercase/lowercase walk
;;;; the full UCD tables SBCL already ships (UnicodeData +
;;;; SpecialCasing + Final_Sigma context), subsuming everything the
;;;; hand tables carried. The two exported functions keep their
;;;; nil/empty contract; everything else in v0.1 was file-local and
;;;; is retired with it.
;;;;
;;;; v0.3 (internal record of 2026-12-08, decisions of 2026-12-08 and 2026-12-08) answers from the
;;;; engine's OWN tables, Unicode 18.0.0 generated from the UCD
;;;; (owned-unicode.lisp: OWNED-UPPER-CASE, OWNED-LOWER-CASE), not from
;;;; whatever Unicode the host SBCL ships.
;;;;
;;;; Moved to cl-xml-vocabularies/unicode (internal record of 2026-12-12, decision of 2026-12-11),
;;;; unchanged but for its package; /text re-exports both names.

(in-package #:cl-xml-vocabularies/unicode)

(defun to-upper-case (str)
  "Unicode Default Case Algorithm uppercase of STR (full mappings,
   with expansion). NIL and \"\" map to \"\"."
  (if (or (null str) (zerop (length str)))
      ""
      (owned-upper-case str)))

(defun to-lower-case (str)
  "Unicode Default Case Algorithm lowercase of STR (full mappings,
   with Final_Sigma context). NIL and \"\" map to \"\"."
  (if (or (null str) (zerop (length str)))
      ""
      (owned-lower-case str)))

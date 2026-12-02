;;;; package.lisp — cl-xml-vocabularies/text
;;;;
;;;; Text-layer abstraction above CL's char-array string substrate.
;;;; Motivation: case mapping, normalisation, grapheme-cluster
;;;; iteration, and locale-sensitive operations are fundamentally
;;;; STRING→STRING operations that cannot be expressed correctly at
;;;; the char-array layer. SBCL's `char-upcase` is single-char and
;;;; cannot express ß→SS or ﬓ→ՄՆ; these mappings exist at a layer
;;;; ABOVE the storage representation. Apple's NSString is the
;;;; canonical example of this design — bytes are storage, NSString
;;;; is the abstraction above where text operations are well-defined.
;;;;
;;;; v0.1 scope:
;;;;   - text:to-upper-case (string-level, with expansion)
;;;;   - text:to-lower-case (string-level, with expansion + Σ-final)
;;;;
;;;; Future scope (the layer is sized for these even though they're
;;;; not implemented yet):
;;;;   - Normalisation forms (NFC, NFD, NFKC, NFKD)
;;;;   - Grapheme-cluster iteration / boundary detection
;;;;   - Locale-sensitive collation / sort key generation
;;;;   - Title case
;;;;   - Case folding (Unicode case-insensitive comparison)
;;;;
;;;; Cleanroom contract: knows Unicode text operations; doesn't know
;;;; about XPath, RDF, function dispatch, or any downstream
;;;; consumer's semantics.

(defpackage #:cl-xml-vocabularies/text
  (:use #:cl)
  (:export
   ;; Case mapping (v0.1 scope)
   #:to-upper-case
   #:to-lower-case
   ;; The Unicode version seam (unicode-database.lisp, U1 2026-10-22)
   #:+default-unicode-version+
   #:+shipped-unicode-versions+
   #:*unicode-version*
   #:with-unicode-version
   #:canonical-unicode-version
   #:unicode-version-refused
   #:unicode-database
   #:ucd-version
   #:general-category
   #:category-predicate
   #:category-ranges
   #:block-ranges
   #:block-of
   #:combining-class
   #:decomposition-mapping
   #:composing-character-p
   #:normalize
   ;; heddle's Unicode answered by the seam (heddle-unicode.lisp)
   #:call-with-unicode-regex-cache))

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
  ;; internal record of 2026-12-12 (decision of 2026-12-11): the Unicode layer is the library
  ;; cl-xml-vocabularies/unicode; this package USES it and re-exports, below,
  ;; every name it exported before, so each is the very symbol it was
  (:use #:cl #:cl-xml-vocabularies/unicode)
  ;; internal record of 2026-12-12: the XML specifications' own Unicode notions are this
  ;; package's, a layer over the library's operations (xml-unicode.lisp):
  ;; NORMALIZE adds F&O's FULLY-NORMALIZED to the library's four forms,
  ;; BLOCK-RANGES adds XSD 1.0's names for renamed blocks; each is THIS
  ;; package's symbol now, exported under the name it always had
  (:shadow #:normalize #:block-ranges)
  ;; the SBCL facade: the one place src/ names SBCL's internals (internal record of 2026-12-06)
  (:local-nicknames (#:host #:cl-xml-vocabularies/host))
  ;; ... and every name the moved code defines and does not export, so
  ;; TEXT::NAME, FIND-SYMBOL in this package and this package's own files
  ;; (the drift oracle, heddle-unicode) reach the very symbol they reached
  ;; before (UCD-* accessors, PACK-FILE, the owned tables' readers ...)
  (:import-from #:cl-xml-vocabularies/unicode
   #:%ascii-p #:%final-sigma-p #:%make-unicode-database #:%map-string #:%mapping-table
   #:%pack-row #:%pack-split #:%property-bits #:%sha256-hex #:%source-row
   #:*owned-tables* #:*unicode-database-lock* #:*unicode-databases* #:*unicode-packs-found*
   #:+hangul-l-base+ #:+hangul-l-count+ #:+hangul-n-count+ #:+hangul-s-base+ #:+hangul-s-count+
   #:+hangul-t-base+ #:+hangul-t-count+ #:+hangul-v-base+ #:+hangul-v-count+
   #:+pack-category-names+ #:+pack-tables+
   #:canonical-compose #:canonical-order #:category-mask #:compose-pair #:copy-unicode-database
   #:decompose-into #:derive-compositions #:expand-category-runs
   #:load-owned-tables #:loose-name #:make-database-from-tables
   #:owned-case-ignorable #:owned-cased #:owned-database #:owned-final-sigma #:owned-folds
   #:owned-lower #:owned-tables #:owned-upper #:pack-file #:pack-tables #:read-pack-manifest
   #:read-unicode-pack
   #:ucd-block-index #:ucd-blocks #:ucd-case-folds #:ucd-category-ids #:ucd-category-names
   #:ucd-combining-classes #:ucd-composites #:ucd-decompositions
   #:ucd-listed-exclusions #:ucd-numeric-values #:ucd-sources #:unicode-database-p
   #:unicode-pack-refused-actual #:unicode-pack-refused-expected #:unicode-pack-refused-file
   #:unicode-pack-refused-pinned-by #:unicode-pins-row #:unicode-version-tables)
  (:export
   ;; The one meet between octets and strings (octets.lisp, internal record of 2026-12-10)
   #:decode-octets
   #:encode-string
   #:canonical-encoding
   #:octet-coding-error
   #:octet-coding-error-encoding
   #:octet-coding-error-position
   #:octet-decoding-error
   #:octet-decoding-error-octets
   #:octet-encoding-error
   #:octet-encoding-error-code
   #:unknown-encoding
   #:unknown-encoding-name
   ;; Case mapping (v0.1 scope)
   #:to-upper-case
   #:to-lower-case
   ;; The owned case mapping and normalisation (owned-unicode.lisp, internal record of 2026-12-08)
   #:+owned-unicode-version+
   #:owned-upper-case
   #:owned-lower-case
   #:owned-casefold
   #:owned-normalize
   ;; collation's general category at the owned version (internal record of 2026-12-10)
   #:owned-unicode-database
   ;; deferring to the host only when proved equal (decision of 2026-12-08)
   #:*unicode-provider*
   #:host-unicode-version
   #:owned-drift
   #:choose-unicode-provider
   ;; The Unicode version seam (unicode-database.lisp, U1 2026-10-22)
   #:+default-unicode-version+
   ;; internal record of 2026-12-08 slice 2 (decision of 2026-12-08): stock pinned by its manifest, packs by the pins
   #:+stock-unicode-version+
   #:+installable-unicode-versions+
   #:*unicode-pack-directory*
   #:unicode-pack-absent
   #:unicode-pack-refused
   #:*unicode-version*
   #:with-unicode-version
   #:canonical-unicode-version
   #:unicode-version-refused
   #:unicode-database
   #:ucd-version
   #:general-category
   ;; derived from it, the evaluator's digit questions (internal record of 2026-12-10)
   #:decimal-digit-value
   ;; UnicodeData field 8, the pack's numeric-value table: xsl:number (internal record of 2026-12-11)
   #:numeric-value
   #:category-predicate
   #:category-ranges
   #:block-ranges
   #:block-of
   #:combining-class
   #:decomposition-mapping
   ;; F&O's composing character and FULLY-NORMALIZED, XSD 1.0's block names:
   ;; this package's own over the library (xml-unicode.lisp, internal record of 2026-12-12)
   #:composing-character-p
   #:normalize
   ;; heddle's Unicode answered by the seam (heddle-unicode.lisp)
   #:call-with-unicode-regex-cache))

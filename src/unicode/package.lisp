;;;; package.lisp — cl-xml-vocabularies/unicode (internal record of 2026-12-12, decision of 2026-12-11):
;;;; the engine's own Unicode library as a system of its own, depending on
;;;; nothing in the engine (ASDF and UIOP only). WORKING NAME: the final name
;;;; and home are David's (internal record of 2026-12-11 question 2).
;;;;
;;;; THE PROTOCOL (internal record of 2026-12-11 round 2's calling convention, decision of 2026-12-11).
;;;; One function per operation; the backend is chosen at LOAD time — the
;;;; owned backend's files define these very functions, so there is no
;;;; wrapper and no dispatch, and another backend is a system loaded in its
;;;; place, never a generic function asked per character. A HANDLE is a
;;;; provider at one Unicode version; every operation takes one, last and
;;;; optional, defaulting to CURRENT-UNICODE, the run's version resolved once.
;;;; A backend asked for a version it does not hold REFUSES, naming what it
;;;; holds, and falls back only when the caller asks, with a warning (decision
;;;; 2427). The operation names are the engine's (no caller changed in step
;;;; 1); internal record of 2026-12-11's convention.md proposes renames, a question for David.

(defpackage #:cl-xml-vocabularies/unicode
  (:use #:cl)
  (:export
   ;; ── the protocol: handles, versions, providers (protocol.lisp, the backend) ──
   #:open-unicode
   #:current-unicode
   #:unicode-version
   #:with-unicode-version
   #:*unicode-version*
   #:provider-name
   #:provider-versions
   #:provider-operations
   #:+unicode-operations+
   ;; the conditions every backend signals (protocol.lisp)
   #:unicode-version-unavailable
   #:unicode-version-unavailable-requested
   #:unicode-version-unavailable-held
   #:unicode-version-unavailable-provider
   #:unicode-version-fallback
   #:unicode-version-fallback-requested
   #:unicode-version-fallback-answered
   #:unicode-version-fallback-provider
   #:unicode-provider-absent
   #:unicode-provider-absent-provider
   #:unicode-operation-unsupported
   #:unicode-operation-unsupported-operation
   #:unicode-operation-unsupported-provider
   ;; ── the operations (each takes a handle, last and optional) ──
   #:general-category
   #:category-predicate
   #:category-ranges
   #:block-of
   #:block-ranges
   #:combining-class
   #:decomposition-mapping
   ;; CompositionExclusions.txt (internal record of 2026-12-12); F&O's composing character,
   ;; FULLY-NORMALIZED and XSD 1.0's block names are cl-xml-vocabularies/text's
   #:composition-exclusion-p
   #:decimal-digit-value
   #:numeric-value
   #:case-fold
   #:normalize
   ;; the string case operations, at the owned version (decision of 2026-12-11)
   #:owned-upper-case
   #:owned-lower-case
   #:owned-casefold
   #:owned-normalize
   ;; the owned tables and their Cased / Case_Ignorable bits, which
   ;; Final_Sigma reads and the ports' case tables are emitted from
   ;; (internal record of 2026-12-12; internal record of 2026-12-12 R2)
   #:owned-tables
   #:owned-cased
   #:owned-case-ignorable
   #:to-upper-case
   #:to-lower-case
   ;; ── the owned backend's own names (unicode-database.lisp, owned-unicode.lisp) ──
   #:+stock-unicode-version+
   #:+default-unicode-version+
   #:+installable-unicode-versions+
   #:+owned-unicode-version+
   #:*unicode-pack-directory*
   #:canonical-unicode-version
   #:unicode-database
   #:ucd-version
   #:owned-unicode-database
   #:verify-unicode-pack
   #:unicode-version-refused
   #:unicode-version-refused-requested
   #:unicode-pack-absent
   #:unicode-pack-absent-directory
   #:unicode-pack-refused))

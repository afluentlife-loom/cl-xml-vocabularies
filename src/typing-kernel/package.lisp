;;;; package.lisp — cl-xml-vocabularies/typing-kernel
;;;;
;;;; An XML-free typing kernel. Nothing in this system knows what an
;;;; element, an atomic type, or an XPath expression is. It knows four
;;;; things, each of which two existing instantiations in this engine
;;;; had written separately (measured 2026-09-07, narrative
;;;; typing-kernel-2026-09):
;;;;
;;;;   lattice        — a finite partial order given as a parent-pointer
;;;;                    forest, with join (least upper bound) and meet.
;;;;                    src/types/subtype-table.lisp's item-kind table
;;;;                    and src/atomic-types' spine are both this shape;
;;;;                    src/xpath-stream's sweep and posture are chains,
;;;;                    the degenerate case.
;;;;   occurrence     — the interval algebra (MIN . MAX) with infinity
;;;;                    that src/eval/static-type.lisp carried privately,
;;;;                    plus the lossy projection onto XPath's four
;;;;                    indicators.
;;;;   sequence-type  — item × occurrence over a PLUGGABLE item order:
;;;;                    subsumption, join, concatenation, and the two
;;;;                    conventions every instantiation needs — an EMPTY
;;;;                    type below everything that admits zero, and an
;;;;                    UNKNOWN that declines rather than answering.
;;;;   inference      — rule tables keyed by node head with category
;;;;                    defaults, and the TOTALITY check that turns a
;;;;                    missing rule into a load-time error instead of
;;;;                    a silent pass.
;;;;
;;;; WHY ZERO DEPENDENCIES. The kernel's test suite has to run in
;;;; seconds, cold, with no engine loaded — David's constraint for the
;;;; arc ("we want the testing cycle to be efficient"). Every law in
;;;; tools/typing-kernel-check.lisp is checkable over the kernel alone;
;;;; the differentials against the engine's own judgments and against
;;;; the external oracles (Z3, CDuce) are separate cells that skip
;;;; when their subject is absent.

(defpackage #:cl-xml-vocabularies/typing-kernel
  (:use #:cl)
  (:export
   ;; laws — the exhaustive driver, for an instantiation's own algebra too
   #:check-laws
   #:+lattice-laws+ #:+occurrence-laws+ #:+sequence-type-laws+
   ;; lattice
   #:make-forest-lattice #:make-chain-lattice #:lattice-p
   #:lattice-elements #:lattice-top #:lattice-member-p
   #:lattice-parent #:lattice-ancestors
   #:lattice-leq #:lattice-join #:lattice-meet
   #:lattice-law-violations
   ;; occurrence
   #:occ #:occ-min #:occ-max #:occ-p
   #:+occ-zero+ #:+occ-one+ #:+occ-optional+ #:+occ-star+ #:+occ-plus+
   #:indicator->occ #:occ->indicator
   #:occ-leq #:occ-join #:occ-meet #:occ-concat #:occ-admits-zero-p
   #:occ-law-violations #:all-occurrences-bounded-by
   ;; sequence types
   #:make-type-system #:type-system-p
   #:type-system-item-leq #:type-system-item-join #:type-system-item-top
   #:seq #:seq-item #:seq-occ #:seq-p
   #:+seq-empty+ #:seq-empty-p #:+unknown+ #:unknown-p
   #:seq-leq #:seq-join #:seq-concat
   #:seq-law-violations
   ;; inference
   #:make-rule-table #:rule-table-p
   #:rule-for #:rule-coverage #:assert-rule-table-total))

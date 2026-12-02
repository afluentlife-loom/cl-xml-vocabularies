;;;; lexical-patterns.lisp — XSD lexical spaces as REGEX PATTERNS.
;;;;
;;;; The type->pattern table typed delivery classifies with (stage B of
;;;; docs/typed-delivery-stepper-scope.md). It sits beside
;;;; lexical-classifier.lisp deliberately: that file hand-codes the
;;;; same five lexical spaces as a bitmask automaton, this one states
;;;; them as patterns a machine is COMPILED from. Two statements of one
;;;; thing is exactly the arrangement this codebase distrusts, so the
;;;; differential in tools/typed-delivery-differential.lisp exists to
;;;; hold them to each other and to the slow path.
;;;;
;;;; ══ WHAT THESE PATTERNS DESCRIBE, AND WHAT THEY DO NOT ══
;;;;
;;;; They describe THE SLOW PATH'S ACCEPTANCE, not the XSD spec's
;;;; lexical space, wherever the two differ. That is not a shortcut; it
;;;; is the governing invariant of typed-delivery.lisp read literally:
;;;;
;;;;   The fast path may only ever return an answer the SLOW path
;;;;   would also return.
;;;;
;;;; A pattern wider than the slow path does not make the engine more
;;;; conformant — it makes the SAME query answer differently depending
;;;; on whether the source was byte-backed, which is the one failure
;;;; this module exists to prevent. Where the slow path looks too
;;;; narrow, that is a finding against the slow path, to be raised as
;;;; its own change with its own tests, and these patterns follow it
;;;; the day it moves.
;;;;
;;;; The live instance, measured 2026-08-20 and seeded into the
;;;; differential as its can-this-harness-fail check: XSD xs:boolean
;;;; admits `1` and `0`, and STRING->ATOMIC does not — it compares
;;;; against "true" and "false" and declines everything else. So
;;;; +LEX-PATTERN-BOOLEAN+ is `true|false`. The differential is seeded
;;;; with the spec-shaped `true|false|1|0` and MUST report it unsound;
;;;; a harness that passes that seed is not measuring anything.
;;;;
;;;; ══ MEASURED, NOT ASSUMED ══
;;;;
;;;; Every claim below was probed against the running slow path before
;;;; being written down (2026-08-20). The results that shaped it:
;;;;
;;;;   "007"  -> 7          leading zeros accepted, both paths
;;;;   "5."   -> 5.0d0      trailing dot IS a decimal here
;;;;   ".5"   -> 0.5d0      leading dot likewise
;;;;   "."    -> decline    the lone dot is NOT (the 2026-08 bug)
;;;;   "-42"  -> -42        SLOW accepts a sign; the classifier does
;;;;                        not, so the fast path declines. Sound
;;;;                        (decline is always safe), incomplete on
;;;;                        purpose: the integer constructor has no
;;;;                        sign handling, and widening the pattern
;;;;                        without widening the constructor would
;;;;                        turn "-42" into 42.
;;;;   " 42"  -> 42         slow trims, fast declines. Same reasoning.
;;;;   "1e5"  -> 100000.0d0 slow parses exponents, fast declines.
;;;;   "٤٢"   -> 42         SLOW ACCEPTS ARABIC-INDIC DIGITS. The fast
;;;;                        path rejects any byte >= 128 outright, so
;;;;                        this declines — sound, and a reminder that
;;;;                        "ASCII digits" is the FAST path's rule, not
;;;;                        the language's.
;;;;
;;;; Each of those is a place the fast path is deliberately NARROWER
;;;; than the slow one. Narrower is free; wider is a bug.

(in-package :cl-xml-vocabularies/xsd)

(defparameter +lex-pattern-integer+ "^(?:[0-9]+)$"
  "ASCII digits only. No sign, no exponent, no surrounding space —
   see the header for why each exclusion is deliberate rather than
   provisional. Any magnitude: the constructor accumulates into a CL
   bignum, which is exact, so there is no upper bound to encode here.")

(defparameter +lex-pattern-decimal+ "^(?:[0-9]+\\.[0-9]*|[0-9]*\\.[0-9]+)$"
  "Exactly one dot, at least one digit, on either side or both.

   THE ALTERNATION IS THE LONE-DOT FIX, stated structurally. The
   obvious `[0-9]*\\.[0-9]*` admits \".\" — the exact bug that shipped
   in 2026-08 in BOTH the classifier and its purpose-written oracle,
   and survived an exhaustive differential because the two shared the
   misconception. Writing it as two branches makes `at least one
   digit` a property of the grammar rather than of a side check
   someone can forget.

   Disjoint from +LEX-PATTERN-INTEGER+ by construction (a decimal
   requires the dot). Callers that want `42 is a valid xs:decimal`
   OR the two masks together, which is what DEMAND-MASK already does.")

(defparameter +lex-pattern-true+ "^(?:true)$"
  "Split from FALSE so the classification IS the value — no second
   pass to decide which literal matched. The split originally existed
   to stop a shared boolean bit accepting \"trus\"; it pays a second
   dividend here.")

(defparameter +lex-pattern-false+ "^(?:false)$"
  "See +LEX-PATTERN-TRUE+. Note NEITHER admits `1`/`0`, though XSD
   does — the slow path does not, and the slow path governs. This is
   the differential's seeded failure case.")

(defparameter +lex-pattern-date+
  "^(?:-?[0-9]{4,}-[0-9]{2}-[0-9]{2}(?:Z|[-+][0-9]{2}:[0-9]{2})?)$"
  "xs:date, INCLUDING the optional timezone.

   MOVED TO +LEX-PATTERNS+, VERIFIED, stage C (2026-08-20) — see the
   header's ▶ note and typed-delivery.lisp's STRING->ATOMIC, which
   gained the date branch this pattern's oracle depends on. Before
   that branch existed, the governing invariant made this pattern
   UNSERVABLE by construction: a fast path for a type the slow path
   refused could only ever be unsound. It is stated here rather than
   deleted because the reasoning is the reusable part — the next type
   added to this table inherits the same precondition.

   THE PATTERN MATCHES LEXICAL SHAPE ONLY (month in [1,12] digit-
   wise, day in [1,31] digit-wise) — it cannot and does not check that
   the date EXISTS (April 31st, non-leap Feb 29th — DT:PARSE-DATE
   checks that, see its own docstring, type-0127). That is a REAL gap
   between \"the pattern's raw tag\" and \"BYTES->ATOMIC's answer\", and
   it is why :DATE is NOT verified by comparing the raw pattern tag to
   the oracle the way :INTEGER/:DECIMAL/:TRUE/:FALSE are — for those
   four, lexical acceptance and successful construction are the same
   fact (an accumulate loop over digits cannot fail). For :DATE they
   are not: a lexically-matching string can still fail construction.

   So the classifier built on this pattern (typed-delivery.lisp,
   BYTES->ATOMIC) does what the existing xs:decimal branch already
   does for its own construction-can-fail case (the +EXACT-DOUBLE+
   overflow decline) — pattern acceptance triggers an attempt, and a
   failed attempt declines rather than returning a value. What is
   VERIFIED against the oracle is BYTES->ATOMIC's OWN output, end to
   end, not the raw pattern tag in isolation — see
   TYPED-DELIVERY-DIFFERENTIAL:BYTES-DIFFERENTIAL, added in stage C
   for exactly this reason.

   The pattern itself follows XSD Part 2 §3.3.9: at least four year
   digits, optional leading minus, no upper bound on year width.")

(defparameter +lex-patterns+
  `((:integer . ,+lex-pattern-integer+)
    (:decimal . ,+lex-pattern-decimal+)
    (:true    . ,+lex-pattern-true+)
    (:false   . ,+lex-pattern-false+)
    (:date    . ,+lex-pattern-date+))
  "The VERIFIABLE table — every entry has a slow-path oracle and is
   held to it by tools/typed-delivery-differential.lisp. :DATE joined
   stage C, in the same commit that gave STRING->ATOMIC a date branch
   for it to be verified against.")

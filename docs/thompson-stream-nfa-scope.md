# Thompson NFA engine for streams — scope

<!-- audience: contributor -->

**Branch `thompson-stream-nfa`, opened 2026-08-20.** Narrative:
`memory/narrative/thompson-stream-nfa-2026-08.md`. This is the brief
in the `feedback_spec_tests_review_protocol` sense: what is being
built, what is deliberately not, the design questions with
recommendations, and the benchmark that decides whether it ships.

## What this is

A fourth regex backend, `:thompson`: **state-set simulation** over the
NFA the existing compiler already builds. Hold the set of live states;
consume one input unit; compute the successor set; stop when the set
empties (definitive NO at the earliest possible point) or an accept
state is reached. Strictly forward, O(1) lookahead, no retained input,
**linear time guaranteed** regardless of pattern.

Delivered as three entry points over one core:

1. `(buffer, start, end)` — match a byte/character range with no
   string built. Subsumes `backlog_scan_performance` OPEN 4.
2. A **stepper** — `(make-matcher compiled)` then feed units, read
   `(:alive | :matched end | :dead)` back. This is the stream
   transducer David is conceiving: the state set IS the remaining
   entropy, and `:dead` at unit k is the earliest-mismatch property
   asked about on 2026-08-20 ("given a string buffer it would return
   on the earliest mismatch" — true of no current backend).
3. The ordinary protocol methods (`match-p`, `scan`, `scan-all`) so
   guards 10/11's differentials extend to a fourth column unchanged.

## Why the estimate is small

**The compiler is already Thompson's construction.** `nfa-state` with
`:match`/`:split`/`:accept`/`:assert` and `next1`/`next2` is the
Pike/Cox representation; only `execute-backtracking` chose recursion.
So this arc writes an executor (~200 lines) plus a state-numbering
post-pass, and inherits all XPath/XSD syntax support — char-class
subtraction, `\i`/`\c`, properties — for free. It also inherits the
compiler's quantifier unrolling, which means XSD's large bounded
counts (`{1000}`) produce large state graphs; the simulation stays
linear in input regardless, but compile size is worth one measurement.

## Deliberately out of scope

- **Backreferences.** Not regular; no state-set engine can do them.
  Compile-time refusal with a named reason (house rule: refusing beats
  misreading). `has-backrefs` is already computed.
- **Group captures.** Pike-VM tagged threads are a known later tier;
  `match-p`/validation/boundary-detection — the streaming use cases —
  need none of it. `scan`/`scan-all` return spans without groups in
  v1, documented, or delegate to `:native` when groups are demanded.
- **Replacing the default backend.** `:pcre2` stays default. This
  earns its keep on streams, worst-case inputs, and range entry — the
  benchmark decides which, honestly.

## Design questions, with recommendations

**D1 — bytes or characters?** The compiler's char-tests are character
closures; our streams are UTF-8 bytes. *Recommendation:* v1 simulates
over CHARACTERS with the scanner's incremental `%utf8-char` decode in
the driver loop — reuses every char-test, no new compiler. A
byte-level automaton (ASCII fast path) is the v2 optimisation, only if
the benchmark says decode dominates.

**D2 — epsilon closure.** Classic two-list (clist/nlist) with a
generation counter per state, so clearing is O(1). Needs state ids:
*post-pass numbering into a vector*, NOT a new slot on `nfa-state` —
the struct is shared with `:native` and a slot change means image
restarts (CLAUDE.md hazard) for zero benefit to the other executor.

**D3 — char-test cost.** One closure call per (state × char) is the
inner loop. Measure first; if it dominates, specialise the common
tests (literal, range) into inline dispatch. Not before.

**D4 — the tag seam.** The stepper's `:dead`-at-k is what the typed-
stream/entropy conversation wants, but the advisory-tag design
(text-run `type` field) is a SEPARATE experiment. This arc builds the
engine; it does not decide the tagging architecture.

**D5 — should :thompson delegate to :pcre2 where it loses?** Raised
by David 2026-08-20, on reading that this engine is expected to lose on
short happy-path strings. Yes in principle, and the codebase already
has the pattern — `evaluate-hybrid` in xpath-stream routes on the
compiled query's STATIC properties and reports which side answered and
why, so routing is never silent. But not on the axis it first suggests:

  - **Input length is the wrong axis, because the delegation is only
    available where the win wasn't.** Handing work to :pcre2 requires
    HAVING a string and marshalling it — precisely the 152 ns / 570 B
    the range entry point exists to delete. On the range and stream
    paths delegation is self-defeating; it is free only on plain-string
    `match-p`, which is the path where :thompson has least to offer.
  - **Length does not predict the risk this engine removes.**
    Catastrophic backtracking is a function of pattern × input, not
    size: `(a+)+$` against 30 characters is short and explosive. A
    short-string threshold would route the dangerous case to the engine
    that can blow up.
  - **Input-dependent dispatch makes divergences INTERMITTENT.** The
    duplicated-`$` defect found the same day was reproducible because
    one backend always handled it. Dispatch varying by length means the
    same pattern with the same semantics answers differently at
    different sizes, and guards 10/11 would have to assert agreement on
    both sides of every threshold.

*Recommendation:* decide by COMPILE-TIME properties if at all — nested
quantifiers (exponential risk), captures demanded (→ not v1 Thompson),
range/stream call site vs string call site. All knowable once and
cached, no per-call branch, no threshold constant to rot. That is not a
hybrid backend, it is COMPILE-XPATH-REGEX choosing which compiled type
to build, which the protocol's dispatch-on-type already supports.

*Deferred deliberately:* not decided until benchmark 2 produces
numbers. Choosing the routing policy before measuring is the error this
brief is staged to avoid, and benchmark 1 will also answer a question
assumed rather than checked here — whether :pcre2's own match limits
make it degrade or ERROR on the pathological case.

## Stage B result — benchmark 1 already changed the pitch

Run 2026-08-20, before any engine exists (`tools/regex-backend-bench.lisp`):

    N     :pcre2      :ppcre      :native
    12     2.0 us      30 us       0.14 ms
    18     4.0 us       1.74 ms    8.59 ms
    26    20.0 us     423.49 ms  2059.19 ms  (native hit the 2 s cap)

(The N=4 :pcre2 cell reads 0.94 ms — first-call warmup at reps=1, not
a datum.)

▶ **`:pcre2` IS FLAT. It neither explodes nor errors.** Both CL
backends are cleanly exponential — 4x per +2 of N, i.e. 2^N — and
:pcre2 is unmoved at 20 us. So the assumed question is answered
(D5 has no ReDoS failure mode: delegating to :pcre2 is safe), and one
of this arc's three motivations is GONE:

  - ~~"linear guarantee protects us from catastrophic backtracking"~~ —
    not against the DEFAULT backend, which already has that property.

What survives, and is now the honest pitch:

  1. **Streaming.** No other backend can do it at all. Unchanged.
  2. **Range entry without marshalling.** Measured tax, benchmark 3:
     ~120–130 ns per call across all three backends to decode octets
     into a string first. Unchanged.
  3. **The dependency-free configuration** — and this one is
     STRENGTHENED, not weakened. `backlog_dependency_free_core` wants
     cxml/pcre2 as boundary formats rather than requirements; today the
     pure-CL fallback is `:native`, which the table above shows is
     exponentially vulnerable. A Thompson executor makes the
     dependency-free build safe, which is precisely the build that
     cannot reach for :pcre2.

So the safety argument is real but CONFIGURATION-DEPENDENT: worth
~nothing where :pcre2 is available, and the whole game where it is not.
D5 inherits that shape — if :pcre2 is present it is the better default
for strings and delegation is free; if absent, :thompson is not a
choice but the only safe option.

## The benchmark (decides shipping)

All A/B by branch checkout, best-of-5, the discipline from the
input-source-stack measurement:

1. **Pathological:** `a?{n}a{n}` vs `a^n` — backtracking's exponential
   case. Expect `:native` to fall off a cliff and `:thompson` linear.
   This is the guarantee, demonstrated.
2. **Ordinary:** the guard-11 case list + XSD corpus patterns over
   corpus text runs. Expect `:thompson` to LOSE to `:pcre2` on short
   happy-path strings — say so with numbers, not apology.
3. **Range entry vs string build:** OPEN 4's 152 ns / 570 B
   marshalling figure, re-measured against the range entry point.
4. **Stream transducer:** scanner text-runs fed to the stepper vs
   materialise-then-match, on the XSD pattern-validation shape — the
   one place the engine currently builds a string purely to re-derive
   what the producer knew.
5. **Parity:** guards 10/11 extended to four columns; the spec (not
   the vote) remains the referee, per the majority-was-wrong lesson.

## Staging

- **A (spec):** this document, reviewed.
- **B (tests+bench first):** the differential and benchmark harness,
  written against the protocol so they run before the engine exists
  (three columns green, fourth absent).
- **C (build):** numbering pass + simulation + protocol methods +
  stepper.
- **D (measure + verdict):** the five benchmarks; ship, hold, or
  record-and-close with numbers.

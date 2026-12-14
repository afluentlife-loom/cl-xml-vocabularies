# Lazy DFA — scope

<!-- audience: contributor -->

**Branch `lazy-dfa`, opened 2026-08-20.** Narrative:
`memory/narrative/lazy-dfa-2026-08.md`. Third rung of the ladder from
the tagged-alternation verdict correction; the brief in the
`feedback_spec_tests_review_protocol` sense.

## What this is

Lazy subset construction over the existing Thompson program: each DFA
state IS one of the NFA state-sets the simulation already computes,
interned and cached the first time it occurs, with its outgoing
transitions filled in on demand — one per (state, character) actually
seen. Steady state, a character costs one table lookup instead of an
epsilon closure over a live set; cold state, it costs exactly what the
NFA simulation costs today plus one cache write. Input never seen
never builds a state, which is what makes XSD's `{1000}` quantifiers
safe: the eager DFA of such a pattern is enormous, but a date value
only ever visits ~11 of its states.

**The motivating mechanism, measured:** the bitmask classifier beat
every general strategy by 10–30x because it is a DFA and they are all
NFA simulations (tagged-alternation stage D + correction). This arc is
that mechanism, made general.

## NOT a fifth backend — a transparent accelerator

The single most important design decision, made here rather than
during the build: the DFA cache is a SLOT on `compiled-thompson-regex`,
consulted inside `thompson-run` and the stepper. No new API, no new
protocol methods, no fifth entry in `*candidate-backends*`.

What that buys, concretely:

  - **Guards 10–13 cover it with zero edits.** Every existing check —
    four-way parity, anchoring conservatism, range/stepper agreement,
    tagged narrowing sets — exercises the accelerated path
    automatically, because there is no unaccelerated path left to
    accidentally test instead.
  - **Benchmarks B1/B2/B4/B4b judge it with zero edits**, against
    baselines measured before it existed.
  - The failure mode "new engine ships unchecked" is structurally
    absent rather than guarded against.

The corresponding obligation: transparency means it must NEVER change
an answer, only a latency — which is exactly what the existing guards
assert.

## Design questions, with recommendations

**D1 — the alphabet, given opaque char-tests.** Char-tests are
closures (26 construction sites, checked before scoping), so alphabet
equivalence classes cannot be computed at compile time and a dense
table per code point is absurd. *Recommendation:* per-DFA-state
transition storage = a dense 128-slot array for ASCII plus an EQL hash
for the rest. XSD lexical spaces are almost entirely ASCII; the hash
fallback keeps Unicode correct without optimising for it. Introspectable
char-tests (ranges/sets as data) are the v2 that would unlock true
equivalence classes AND the byte-level automaton from the Thompson
brief's D1 in one move — noted, not taken.

**D2 — DFA state identity.** A state is identified by its sorted NFA
id set. *Recommendation:* encode as a BIT-VECTOR keyed in an EQUAL
hash table — CL's EQUAL descends bit-vectors, so identity is
structural, allocation is one bit-vector per DISTINCT state ever seen,
and the sorted-vector alternative's custom hashing is avoided.

**D3 — anchors, the correctness trap.** An `:assert` state makes the
NFA state-set NOT a pure function of consumed characters — `$` depends
on where the end is, `:line-start` on the previous character. Getting
this wrong produces answers that differ BY POSITION, the intermittent
divergence shape. *Recommendations:*
  - `:start` — only relevant at position 0; the seed state absorbs it.
  - `:end` / `$` — keep the stepper's RAW/CLOSED discipline: DFA
    states are built from RAW sets (end held open), and FINISH does
    one real closure at the actual end. The machinery already exists
    and already carries the guard-12 case that caught its absence.
  - MULTILINE (`:line-start`/`:line-end` mid-string) — DFA-INELIGIBLE
    in v1: threading previous-char-was-newline into state identity
    doubles the state space for a feature no XSD pattern uses.
    Multiline-compiled programs simply skip the cache and run the NFA
    simulation as today. A skipped optimisation, not a wrong answer.

**D4 — the cache budget, designed in like the entity budget.** Subset
construction can be exponential on adversarial patterns; a cache
without a ceiling is the billion-laughs lesson ignored. *Recommendation:*
cap distinct DFA states per compiled regex (default ~512). On
overflow, CLEAR AND CONTINUE LAZILY (RE2's move) — the working set
rebuilds; a pattern whose working set genuinely exceeds the cap
degrades toward NFA speed rather than failing or growing without
bound. The cap is a constant with a name and a comment, and benchmark
1's pathological case must be re-run to show the budget does not
reintroduce super-linear behaviour.

**D5 — tags ride the DFA state.** A DFA state's live-tag mask is the
OR of its members' REACH masks — computable ONCE when the state is
interned. `stepper-live-tags` on a cached state becomes a slot read.
The narrowing-set query, currently a wash against N steppers (B4b),
should become a clear win; pre-registered below.

**D6 — sharing with the borrowed simulation.** The compiled regex is
globally memoised, so the cache has the same concurrent-use question
the scratch simulation had.

▶ **REWRITTEN 2026-08-20, after the fixes landed.** This paragraph
has now been three things in one day, and the sequence is the point:
first an UNTESTED CLAIM of safety (review F1 showed the code did not
deliver it), then an honest DOWNGRADE to "single-thread correct and no
more", now a claim made only because a guard attests it. What follows
says exactly what guard 17 checks — no more:

  **Shared compiled regexes are safe under concurrent MATCH-P,
  MATCH-TAGGED-ALL and the range entry** (commit 70dfb59):

  - the intern table is `:synchronized`, and its CREATION is
    CAS-guarded, so first-touch races build one table, not two;
  - `%DFA-TRANSITION` returns the sim only after its last read of the
    sim's buffer;
  - the decode scratch is CAS-borrowed like the sim — the racing
    loser allocates its own (this one was the worst bug in the file:
    a torn shared buffer gave 60,757 wrong answers in 320,000
    threaded calls, and it predates the DFA);
  - the per-state transition caches and the DFA-START slot stay
    LOCK-FREE ON PURPOSE: once interning is serialized, every racing
    writer stores the identical word-atomic value, so a lock would
    buy nothing but contention. The reasoning lives as comments at
    each site so nobody "fixes" them.

  **The stepper is single-owner BY REFUSAL, not by promise** — it
  records its creating thread and errors on cross-thread use. Making
  it safe would put a lock in a per-character hot loop for a usage
  pattern nothing needs.

  **The attestation is guard 17, and the claim inherits its limits.**
  The guard hammers shared compiled objects from concurrent threads
  against precomputed truth, and its calibration is measured, not
  asserted: the scratch race fails it at ~20% of calls (caught every
  run); the transition-cache reorder race reproduced at 1-in-40,000
  and would NOT be reliably caught — that fix is correct by
  inspection and by one real reproduction that vanished, and the
  guard is a floor under gross races, not a proof about narrow ones.
  A claim that quoted the guard as proving more than that would be
  the original F1 mistake with better paperwork.

## Pre-registered predictions

1. **B1 (vs the classifier):** gap closes from 10–30x to a small
   multiple (target: within ~4x — the retirement-eligibility line D5
   of the tagged brief set). If it closes to ~1x, `classify-lexical`
   becomes a deletion candidate; that would be a finding, not a goal.
2. **B4 (12 XSD types, realistic):** flips from a 1.6x LOSS against
   sequential to a win — the DFA walks all twelve patterns in one
   lookup per character.
3. **B4b (narrowing set):** from wash to clear win via D5's
   precomputed masks.
4. **Pathological (`^(?:a+)+$`):** stays flat, INCLUDING under the D4
   budget — re-run after capping to prove the cap doesn't reintroduce
   the cliff.
5. **Cold-start:** first-match latency rises slightly (construction on
   the match path). Measured and reported, not hidden; if it matters
   anywhere it matters for compile-once-match-once callers, and the
   number decides whether a "no-DFA below N calls" heuristic is worth
   its complexity (default: it is not).

## Out of scope

- Eager determinization, minimisation, byte-level automata,
  introspectable char-tests (each noted as v2+).
- Captures (unchanged: Pike-VM tier, deferred).
- Multiline programs (D3 — NFA path, correct and unaccelerated).
- Any API addition. Transparency is the point.

## Staging

- **A:** this brief, reviewed.
- **B:** near-nothing to write — the harnesses and guards EXIST. The
  stage reduces to: capture current benchmark numbers as the committed
  baseline table, and add one guard asserting cache-on/cache-off
  answer equality on the guard-13 corpus (the only new failure surface
  is the cache itself).
- **C:** intern table + transition cache + budget + tag masks; wire
  into `thompson-run` and the stepper; multiline bypass.
- **D:** the five predictions, judged; ship, hold, or close with
  numbers.

---

# Stage D — results and verdict (2026-08-20)

All five pre-registered predictions, plus two checks the predictions
did not explicitly cover: the D4 budget under real pressure, and
cold-start cost.

## The five predictions

**1. B1 vs the classifier — target ~4x (retirement-eligibility line).
BEAT IT.** Baseline was 10-30x; now 1.7-2.7x:

    input          classifier   FUSED (baseline)  FUSED (DFA)   ratio
    2026-08-20      56.5 ns        803.1 ns         131.8 ns    2.3x
    12:34:56        57.2 ns        587.4 ns         111.2 ns    1.9x
    true            54.2 ns        320.6 ns          90.7 ns    1.7x
    42               27.9 ns        456.1 ns          74.6 ns    2.7x
    3.14             35.3 ns        466.9 ns          89.2 ns    2.5x
    not-any          35.8 ns        252.4 ns          66.2 ns    1.8x

CLASSIFY-LEXICAL is now RETIREMENT-ELIGIBLE by the tagged-alternation
brief's own D5 line. Not retired here — that is a separate, deliberate
decision (see below) — but the finding is earned, not assumed.

**2. B4 (12 realistic XSD types) — flips from loss to win. IT DID.**
Baseline: sequential 12,977 ns beat fused 22,302 ns. Now: sequential
3,895 ns (ALSO DFA-accelerated — see note below), fused 2,213 ns.
Fused wins by 1.8x.

**3. B4b (narrowing set) — clear win via precomputed masks. MOSTLY.**

    value                  N steppers   FUSED    
    2026-08-20                917.0 ns   417.5 ns
    -42                       546.2 ns   135.0 ns
    element-name              616.0 ns   491.3 ns
    not-a-value-at-all        649.2 ns   645.3 ns

Clear win on 3 of 4; the 4th (dies on the very first character either
way) is a wash, which is honest — there is nothing left to accelerate
once a stepper is already dead in one step.

**4. Pathological stays flat, including under the D4 budget. THE
TIMING HELD; THE MEMORY CLAIM WAS VERIFIED WRONG — corrected
2026-08-20 during the C1 verification pass.** `^(?:a+)+$` stays flat at
0-7 us through N=26 (:native needs 2,153 ms), and that part stands.

▶ But the accompanying memory claim — that the budget keeps a
runaway pattern from "growing without bound" — was checked by reading
`(HASH-TABLE-COUNT table)` and confirming it stayed under the cap.
That quantity is kept under the cap BY CONSTRUCTION: `CLRHASH` is what
makes it so. It cannot fail, which means it was never evidence.

The quantity that actually consumes memory is the state graph
reachable from the cached root, because every DFA-STATE holds its
successors in its own transition cache. Measured on
`^(?:[ab]*a[ab]{11})$` (~2^11 DFA states): **table 493 against a cap of
512 — passing the old check comfortably — while 62,445 states stayed
reachable and 140 MB was retained.** 122x the cap.

Cause: the F2 fix (caching the interned start state to kill a
per-call allocation) pinned the root, and a pinned root keeps
everything ever walked alive, so `CLRHASH` freed almost nothing. The
pre-F2 code re-interned the root each call, which is why the budget
worked before that fix and silently stopped afterward. Fixed by
dropping the root as part of the clear: same pattern, same drive, 100
reachable states and 63.5 MB. F2's zero-allocation win is retained
(the re-intern now happens once per CLEAR, not once per call, and
THOMPSON measures 0.0 bytes/call as before).

Now pinned by **guard 16**, which walks the graph. The lesson is
guard 15's, one level up: it is not enough for a claim to have a
check — the check has to measure the thing the claim is about.

**5. Cold-start rises slightly. TOO SMALL TO MEASURE RELIABLY** at this
clock's resolution: 6,000 ns on the very first call across three
trials, 0 ns on every subsequent one, including the "cold" call of
trials 2 and 3 (states from trial 1 are gone — a fresh COMPILE-XPATH-
REGEX makes a fresh COMPILED-THOMPSON-REGEX with an empty cache — so
this is measurement granularity, not zero construction cost). Not
worth a mitigation; the predicted effect exists but is far below
anything a caller would notice.

## An unregistered finding: SEQUENTIAL got faster too

B1 and B4's "sequential" column is a loop over `XPATH-REGEX-MATCH-P`
per pattern — which the DFA now accelerates TRANSPARENTLY, by design.
So "sequential" in the tables above is not the stage-B baseline
number; it is sequential-PLUS-DFA. This is not a flaw in the
comparison, it is the accelerator doing exactly what "transparent"
promises: every existing caller of MATCH-P benefits, including ones
inside a benchmark that was written to compare against it. Recorded so
a reader does not mistake the smaller baseline numbers for the DFA's
absence.

## A genuine, unresolved-on-purpose finding

Testing D4's budget turned up something the predictions did not
anticipate. For `^(?:[0-9]{600})$` (a long, effectively ACYCLIC
pattern — 600 positions, each visited exactly once, none ever
revisited), an artificially TINY budget (16) measured FASTER than the
default (512), clean best-of-5, isolated processes:

    budget=512 (default): 243,668 ns/match, 468 states cached
    budget=16 (forced):   149,228 ns/match,   4 states cached

Both correct. The likely mechanism: DFA state identity is an EQUAL
hash table keyed on a bit-vector the length of the WHOLE program
(600+ bits here), so every intern pays a hash/compare cost that scales
with pattern size — and for a pattern with NO state reuse, caching
buys nothing while a table allowed to grow to hundreds of entries
still pays that cost repeatedly, plus rehashing as it grows. A small
forced budget keeps the table tiny and cheap to probe, at no loss,
because there was never anything to reuse.

This does NOT generalise to the patterns that motivated the arc —
B1/B2/B4/B4b all have real cyclic/shared structure (quantified loops,
shared prefixes, multiple tagged branches) where interning clearly
pays (the numbers above). It is specific to long, non-repeating,
effectively-linear patterns, which is a real XSD shape (`xs:hexBinary`
with a large fixed length, a long `{N}` bound). Left as a finding, not
"fixed" — per the standing instruction to measure, locate, and leave
performance work for its own pass. The candidates (a cheaper state
key; a compile-time acyclic-detection to skip DFA entirely for such
patterns) are exactly the kind of premature optimisation this arc's
staging exists to defer.

## Verdict: SHIP

Every correctness guard (10-14) green, four-way parity 13/13, tagged
parity 92/92, gate 223439/0. Every pre-registered prediction held or
was beaten; the one genuine surprise (budget-vs-acyclic-pattern) is
recorded rather than chased, consistent with "performance may be
improved down the track."

`CLASSIFY-LEXICAL` is NOT retired despite crossing the retirement
line. Two reasons: it is still the correct choice on the scanner's
absolute hot path (its own domain, 5 fixed types, no compilation step,
no cache to warm), and retiring working, gate-pinned code is a
decision for its own review, not a side effect of a different arc's
stage D. Filed as a backlog item.

## What is filed for later

- Backlog: revisit CLASSIFY-LEXICAL now that the gap is 1.7-2.7x
  rather than 10-30x.
- Backlog: the acyclic-pattern budget finding above — a cheaper DFA
  state key, or a compile-time skip for provably non-repeating
  patterns.
- Unchanged from the original brief: byte-level automata,
  introspectable char-tests, eager determinization/minimisation are
  all still v2+.

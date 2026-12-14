# Auto-routing + thread safety — scope

<!-- audience: contributor -->

**Scoped 2026-08-20 on branch `lazy-dfa`** (the arc it follows from);
build happens on its own branch after the current stack merges.
Narrative: `memory/narrative/lazy-dfa-2026-08.md`. Two workstreams,
scoped together because David asked for both and because W1 makes W2
urgent: routing sends real traffic through code that is currently
single-thread-correct only.

The motivating numbers (in-the-wild, 2026-08-20, real corpus runs):
thompson+DFA beats the DEFAULT `:pcre2` backend by **8.5x** on the
anchored facet shape, and the stream stepper by **19x** — and none of
it is reachable today without an explicit backend switch, because
`:pcre2` is the default. Routing is what converts the lazy-DFA arc
from a benchmark result into engine behaviour.

---

## W1 — compile-time backend routing (the Thompson brief's D5, resolved)

`COMPILE-XPATH-REGEX` chooses the backend per pattern, from properties
knowable at compile time. The Thompson brief's D5 deferred this until
numbers existed; they now do, and they flipped the framing: routing
should PREFER `:thompson` where it is eligible, not merely tolerate it.

**D1 — how routing is switched on.** A new backend designator `:auto`,
made the DEFAULT value of `*regex-backend*`. An explicit backend name
(:pcre2, :ppcre, :native, :thompson) bypasses routing entirely.
*Why this shape:* every existing guard and differential sets an
explicit backend and must keep meaning what it says; `:auto` is a new
name, so nothing existing changes meaning. The memo cache already keys
on the backend value, so `:auto` entries cache separately — but the
routed COMPILED object is identical to what the explicit backend would
produce, so parity guards extend by adding `:auto` to the probe list
and asserting it agrees with whatever it routed to.

**D2 — the routing predicate, conservative by construction.** Route to
`:thompson` only when ALL hold, else fall through to `:pcre2`
(or the previous non-auto default):

  1. pattern parses (the parse is the analysis — cheap, and the memo
     cache means once per distinct pattern);
  2. no backreferences (`ast-has-backrefs` — thompson refuses them);
  3. **group-count = 0** — the load-bearing conservatism. :thompson's
     SCAN returns no capture groups (Pike-VM deferred), and
     COMPILE-XPATH-REGEX cannot know whether the caller will later
     need fn:replace's $1 or fn:analyze-string's group vector. A
     group-free pattern has nothing to lose on ANY method, so routing
     it is safe for every present and future call. Note: the XSD facet
     wrapper compiles `^(?:...)$` — non-capturing — so the facet path
     routes whenever the user's own pattern is group-free;
  4. start-anchored, not multiline (the DFA's own eligibility — an
     unanchored pattern on :thompson runs the NFA simulation and loses
     to :pcre2, so routing it would be a pessimisation).

**D3 — routing is reported, never silent.** The compiled object (or a
`REGEX-ROUTING-INFO` reader) answers "which backend, and why" — the
`evaluate-hybrid` discipline. A user who benchmarks a pattern and sees
:thompson numbers must be able to confirm that is what ran.

**D4 — pre-registered predictions.**
  - The facet-validation path over real corpus values speeds up ~6-8x
    end-to-end with NO caller change (today's 41.6 -> ~5 ms/pass shape).
  - fn:matches with typical UNANCHORED patterns is UNCHANGED (routed
    away from :thompson by rule 4).
  - fn:replace/analyze-string are UNCHANGED (rule 3 keeps grouped
    patterns off :thompson).
  - Guard suite: zero behavioural diffs — routing changes latency only.

---

## W2 — eliminate the single-thread limitation

The review's F1 named three gaps and D6 now honestly says
"single-thread correct and no more". This workstream deletes that
sentence by making it false in the safe direction. Inventory, worst
first — items (a) and (b) produce WRONG ANSWERS under threads; the
rest are crashes or benign races:

**(a) The range-entry scratch string — wrong answers, and outside the
DFA.** `%GROW-SCRATCH` hands the SAME string to concurrent callers,
which then `%DECODE-UTF8-INTO` it simultaneously: torn buffer, wrong
match results. Fix: the CAS borrow-or-allocate already used for SIM —
take the scratch OUT of the slot, losers allocate. (This bug shipped
with stage D of the Thompson arc, predates the DFA, and was found by
THIS scoping pass — the "eliminate the limitation" request forced an
inventory the reviews had scoped to the DFA alone.)

**(b) The stepper — shared-use must be REFUSED, not documented away.**
A stepper is inherently single-owner (mutable position state). Fix is
a contract plus a cheap owner check: record the creating thread, error
on cross-thread feed. Cheaper than making it safe, and honest.

**(c) The DFA intern table — crash-class.** Unsynchronized `setf
gethash` under concurrent writers. Fix: `:synchronized t` at
construction. Contention is confined to interning (budget-bounded,
warmup-heavy, then read-mostly); SBCL synchronized tables allow
lock-free reads... they do NOT (reads also lock) — accepted: interning
is off the steady-state path entirely once the working set is built,
and the transition caches (below) absorb the hot lookups.
*Rejected alternative:* lock-free CAS over an immutable map — more
code for contention that the budget already bounds.

**(d) `%DFA-TRANSITION`'s return-then-read.** Move `%RETURN-SIM` after
the last read of `closed`. A reorder, plus a comment stating the
invariant (the sim must not be visible to others while its buffers are
being read).

**(e) The per-state transition caches (`DFAS-ASCII` svref, `DFAS-EXTRA`
plist) and the `DFA-START` slot — benign once (c) lands, and the brief
must say WHY so nobody "fixes" them into locks:** every racing writer
computes the SAME value (interning is serialized by (c), so both
threads hold the identical state object; a pointer store is
word-atomic on SBCL x86-64; a lost plist prepend is recomputed). These
stay lock-free ON PURPOSE, with the reasoning in a comment.

**(f) Verification.** A threading guard: N threads x M iterations
hammering MATCH-P, MATCH-TAGGED-ALL and the range entry on SHARED
compiled objects (fresh, so interning races are actually exercised),
each thread asserting its own answers against precomputed truth.
Non-vacuity: temporarily revert (a) and confirm the guard catches the
torn scratch — wrong answers under load are exactly what it must see.
Timing-dependent flakiness is the risk; mitigate with enough
iterations that the (a)-fault fails reliably, and accept that a racy
PASS proves less than a racy FAIL — the guard's real value is catching
category (a) regressions, which are gross.

**Out of scope for W2:** making the NFA simulation's borrowed SIM
faster under contention (losers allocate; correct already), and any
threading of a SINGLE match across cores.

---

## Model recommendations per stage

Grounded in this arc's own track record, not tier folklore
(feedback_model_selection_and_narration: recommend and say why; David
routes himself).

- **C1 mechanical half — W2(a) scratch CAS, (c) :synchronized table,
  (d) the reorder, (b) owner check: SONNET.** Every one applies an
  existing in-file pattern (the sim borrow is the template for (a);
  (c) is one constructor argument; (d) is a move). Sonnet's precedent
  this arc: the lazy-DFA stage B (baseline + guard-14 contract) and
  the earlier PI-bridge fix, both clean, both verified-non-vacuous
  without prompting.

- **C1 verification half — W2(f), the threading guard: OPUS.** The
  hard part is not writing threads; it is designing a non-flaky
  assertion over non-deterministic execution AND proving the guard can
  fail. The cautionary precedent is fresh: guard 15 was born vacuous
  under careful single-threaded work because the measurement
  instrument had granularity nobody suspected — and a threading guard
  has strictly more ways to pass vacuously (a race that never fires in
  CI is indistinguishable from safety). Whoever writes it must budget
  for the fault-injection loop, not just the happy path.

- **C2 — W1 routing: OPUS.** Small code, high blast radius:
  COMPILE-XPATH-REGEX is every regex user in the engine, the
  group-count rule is load-bearing semantics (get it wrong and
  fn:replace silently loses $1 on routed patterns), and the parity
  extension must keep guards meaning what they said. The precedent for
  why care beats size here: the DFA's one bug (`^(?:a)$` failing) was
  a one-line position constant in exactly this kind of
  small-but-central code.

- **D — verdict, D6 rewrite, narrative: FABLE.** Judgment and prose
  over mechanism; the reviews and scoping passes this arc (including
  finding the scratch bug that both code-focused reviews missed) were
  Fable's strongest contributions. The D6 rewrite in particular is a
  contract-claims exercise: claim exactly what the guard attests, no
  more.

## Staging

- **A:** this brief.
- **B:** baselines exist (lazy-dfa-baseline.md + the in-the-wild
  numbers in the narrative). New harness needs: the `:auto` parity
  probe (routing column against its target's column) and the threading
  guard skeleton with its non-vacuity check planned.
- **C1:** W2 first — (a) before anything, it is a live wrong-answer
  bug the moment any caller threads; then (c)/(d), then (b)/(e)
  comments and the owner check.
- **C2:** W1 routing on top of the now-thread-safe substrate.
- **D:** predictions judged; D6's downgraded paragraph REWRITTEN to
  claim exactly what the threading guard attests — the
  contract-claims-are-testable rule applied in the happy direction.

---

# Stage D — verdict (2026-08-20)

Both workstreams shipped; every pre-registered prediction judged
against measurement; two things found along the way that the brief did
not predict, which is what the staging exists to surface.

## W1 predictions (D4), judged

Measured over 123,183 real corpus text runs, the caller changing
NOTHING but the default:

| prediction | predicted | measured | verdict |
|---|---|---|---|
| facet path speeds up, no caller change | ~6–8x | 18.6 → 2.0 ms/pass (**9.3x**) | BEAT |
| unanchored fn:matches unchanged | unchanged | 19.0 → 18.5 ms | HELD |
| grouped fn:replace unchanged | unchanged | 17.4 → 17.4 ms | HELD |
| guard suite: zero behavioural diffs | zero | zero — but see below | HELD, with a finding |

Identical hit counts on every row. The conservative predicate did its
job in both directions: everything eligible routed, nothing ineligible
moved.

## W2, judged

The inventory closed in full: scratch CAS (the wrong-answer bug, 60,757
mismatches per 320,000 calls when reverted), :synchronized + CAS-created
intern table, the return-then-read reorder, the stepper owner check,
and (e)'s deliberate lock-free caches with their reasoning written at
the site. Guard 17 attests it; D6 in docs/lazy-dfa-scope.md now claims
exactly what that guard checks and no more — the contract-claims rule
applied in the happy direction, which was this stage's last assigned
task.

## What the brief did not predict

1. **Guard 18 failed its first run with 14 disagreements — none of them
   routing bugs.** Three pre-existing native-engine defects (\D/\S/\W
   behaving as their positives via the :d/:D keyword collision; Unicode
   blocks resolved by script instead of range; fn:tokenize testing a
   proxy for the spec's empty-match condition) had been unreachable for
   as long as :pcre2 was the default. Routing did not create that risk;
   it revealed one already being taken. The "zero behavioural diffs"
   prediction thus held only BECAUSE the parity guard compared against
   the replaced backend and forced those fixes first — the prediction
   was made true, not found true.
2. **The D4 budget was bounding nothing** (found by the verification
   pass between C1 and C2): the stage-D check on the LAZY-DFA arc
   measured table count, which CLRHASH keeps under the cap by
   construction, while 62,445 states stayed reachable from the pinned
   root. Fixed; guard 16 now walks the graph. Recorded here because it
   is this arc's verification discipline that caught it.

## Verdict: SHIP — and the arc is closed

Gate 223,452/0 GREEN. Guards 206 → 219 across the arc (14: DFA
transparency; 15: zero-alloc; 16: budget-bounds-graph; 17: thread
safety; 18: routing parity + invariants; 19: block-table drift). The
8.5x/19x wild numbers that motivated routing are now the DEFAULT
path's numbers, not a benchmark's.

Left open, deliberately:
- the fn:tokenize zero-length-INPUT ordering (all four backends may be
  wrong together; a routing change was the wrong place to decide it);
- Pike-VM captures, which would widen the routable set to grouped
  patterns — the group-count rule marks exactly where that value lies;
- the acyclic-pattern budget finding (backlog_scan_performance OPEN 6).

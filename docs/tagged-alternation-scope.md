# Tagged alternation — scope

<!-- audience: contributor -->

**Branch `tagged-alternation`, opened 2026-08-20.** Narrative:
`memory/narrative/tagged-alternation-2026-08.md`. The brief in the
`feedback_spec_tests_review_protocol` sense, staged like the Thompson
arc it builds on.

## What this is

Compile an ordered set of NAMED patterns into ONE Thompson program
whose accept states carry their pattern's name. Matching a value
answers *which*, not *whether*:

    (match-tagged *xsd-lexical* "2026-08-20")   =>  :date
    (match-tagged *xsd-lexical* "true")          =>  :boolean
    (match-tagged *xsd-lexical* "@#$%")          =>  NIL

The name is a keyword — EQ-dispatchable, storable, CASE-able — which
is the Swift value-backed-enum shape David named: the enum case is the
tag, the associated value is the matched text (or its parse, chosen by
the consumer that dispatched on the tag).

On a STREAM, through the stepper, the answer generalises from a name
to a narrowing SET of names: feed a unit, ask which patterns are still
possible. That set is literally the remaining entropy of the typed-
stream conversation (2026-08-20) — `#{:date :decimal :integer}` after
one digit, `#{:date}` after the fifth character of `2026-`, `NIL` =
dead. The lexical classifier is this exact machine hand-rolled for
five patterns whose state fits in one bit each; this is the general
case, and it must be honest that the special case is ~12 ns/run and
will win its own domain.

## Why the estimate is small

The fusion seam already exists. Every pattern compiles to an
`nfa-fragment` with its OWN accept state; ordinary alternation merges
those accepts (`make-alternation-fragment`), and the tagged fuser
simply does not merge — it marks each fragment's accept with the
pattern's name and chains splits over the starts, in declaration
order, so the existing priority machinery gives tag priority for free.
The flattened `thompson-program` grows one parallel vector (`tags`);
the simulation's accept detection returns a tag instead of T. No
parser change, no compiler change, no new executor.

## Tiers — and tier 2 is NOT this arc

- **Tier 1 (this arc): which pattern matched.** Tagged accepts only.
  No captures, no Pike-VM threads.
- **Tier 2 (explicitly deferred): named capture groups WITHIN a
  pattern** — `(?<year>[0-9]{4})` yielding bindings. That is the
  Pike-VM tagged-threads work the Thompson brief already deferred, and
  it stays deferred: per-thread capture vectors with copy-on-write are
  a real engine change, not a fusion function. Also noted: XPath's own
  grammar has no named groups (fn:analyze-string is numbered), so tier
  2 serves the HOST-language API only — one more reason it must not
  ride along silently.

David's phrase covered both ("value backed enums OR named capture
groups"); this brief takes the first and prices the second, because
the first is a fusion function and the second is an engine change.

## Design questions, with recommendations

**D1 — what does a tie return?** Overlapping patterns both accept:
`"42"` under `(:integer "[0-9]+") (:decimal "[0-9]+(\\.[0-9]*)?")`
finishes with BOTH alive. Lexer tradition says longest-match-then-
declaration-order; Swift enums have no ties by construction.
*Recommendation:* the primitive returns ALL live tags in declaration
order — the set is the honest answer and is literally the entropy —
with `match-tagged` as the convenience that takes the first.
Declaration order = priority, matching the engine's leftmost-first
discipline; no length rule, because whole-value matching (the enum use
case) is anchored both ends and length is fixed by the value.

**D2 — API: function or macro?** *Recommendation:* function first —
`(compile-tagged-alternation '((:date . "...") (:time . "...")))` —
then a thin macro as sugar:

    (define-value-enum xsd-lexical
      (:date    "[0-9]{4}-[0-9]{2}-[0-9]{2}")
      (:time    "[0-9]{2}:[0-9]{2}:[0-9]{2}")
      (:boolean "true|false"))

The macro adds load-time compilation and a named global; it must add
NO semantics of its own, so everything is testable through the
function underneath.

**D3 — the stepper carries the tags.** `stepper-live-tags` returns the
still-possible names at the current position. This is the transformer
David conceived — character-stream in, narrowing candidate set out —
and it falls out of the same accept-scan the verdicts use. The tag set
must be a fresh-list-per-call OR a reused buffer with documented
extent; given the borrowed-run discipline elsewhere, reused with a
documented borrow is the house style.

**D4 — seeding a SUBSET is the prior seam.** Restricting the seeded
fragments to some of the names reproduces classify-lexical's MASK
argument: full set = inference, one name = validation, and a cleared
set is a type error rather than an unknown. *Recommendation:* take the
subset at CLOSURE-SEED time (each fragment start is seeded
independently before the split chain — or equivalently the split chain
is walked with a mask), not by recompiling per subset. Needs one
design check during build: seeding fragment starts directly must
preserve declaration-order priority.

**D5 — the classifier stays.** classify-lexical is not replaced: it is
the specialised, measured (12 ns) instrument for its five types, and
the FIRST benchmark below uses it as the target this general mechanism
is expected to LOSE to on that domain. If the general machine gets
within small-integer multiples, the classifier becomes retirement-
eligible — but that is a finding to earn, not an assumption.

## The benchmark (pre-registered)

1. **vs the bitmask classifier, on its own five types.** EXPECTED TO
   LOSE — the classifier is one AND per byte. The number to learn is
   the multiple; under ~4x makes the general machine the default for
   NEW type sets, with the classifier kept for the scanner's hot path.
2. **Fused vs N separate steppers, shared-prefix set.** Fifty patterns
   opening `[0-9]{4}-` walk the prefix once fused, fifty times
   separate. EXPECTED: fusion wins, growing with N and prefix length.
   This is the claim from the composition conversation, made
   falsifiable.
3. **Fused vs N separate, DISJOINT first characters.** The fusion
   advantage should collapse to ~nothing (first unit kills all but
   one branch either way). If fusion LOSES here, the per-branch
   overhead is real and D1's set-return needs a cheaper representation.
4. **The enum use case end to end:** classify a corpus of XSD lexical
   values into ~12 builtin types, fused-tagged vs trying each pattern
   in sequence (the naive loop a consumer would write today).
5. **Parity:** every tagged answer must agree with running the same
   patterns SEPARATELY through match-p — the fusion must change the
   cost, never the answer. Guard-shaped, gate-bound.

## Out of scope

- Named capture groups / Pike-VM threads (tier 2, priced above).
- XPath-visible surface — fn:analyze-string keeps numbered groups;
  nothing here changes conformance behaviour.
- Replacing classify-lexical (D5 — it is the benchmark target).
- The advisory-tag field on text-run: that decision belongs to the
  typed-streams arc; this provides the mechanism it would call.

## Staging

- **A:** this brief, reviewed.
- **B:** parity + benchmark harness first, against the (absent)
  tagged API — the Thompson arc's discipline, which retired a
  motivation before the engine existed and caught both stage-D bugs.
- **C:** the fusion function, tags vector, tagged verdicts,
  stepper-live-tags, subset seeding; then the macro as sugar.
- **D:** run the pre-registered benchmarks; ship, hold, or close with
  numbers.

---

# Stage D — results and verdict (2026-08-20)

All five pre-registered benchmarks, plus one added during stage D
because the original set could not decide the question.

## What the numbers said

**B1 — against the bitmask classifier. LOSS, as predicted, and by more
than the prediction allowed for.** 320–795 ns fused against 24–66 ns
for `classify-lexical`, and fused also loses to the naive sequential
loop on most inputs. Ten to thirty times. The specialised instrument is
not close to threatened.

**B2 — shared prefix. WIN, and growing with N, as predicted** — but
only on the rows where every pattern is actually tried:

    N=2  no match   sequential   549 ns   fused   524 ns   (+4.5%)
    N=8  no match   sequential 2,178 ns   fused 1,961 ns   (+10%)
    N=32 no match   sequential 9,298 ns   fused 7,596 ns   (+18%)

**B3 — disjoint control. Advantage vanished, as predicted.** Fusion is
level or slightly behind sequential; the per-branch overhead is real
but not disqualifying.

**B4 — the realistic enum case. LOSS, and this one was not predicted.**
Twelve XSD lexical types over fifteen values: sequential 13,102 ns,
fused 20,414 ns. Sequential's per-pattern early death is extremely
cheap when types diverge on their first character, and fusion carries
every branch through the closure until it dies naturally.

**B4b — added during stage D, because B1–B4 could not decide.** The
claim that fusion is uniquely able to answer *which types are still
possible* was WRONG: N separate steppers answer it too, since the live
list IS the candidate set. Head to head:

    "2026-08-20"          N steppers 2,715 ns   fused 2,440 ns
    "-42"                 N steppers 1,612 ns   fused 1,402 ns
    "element-name"        N steppers 1,811 ns   fused 1,946 ns
    "not-a-value-at-all"  N steppers 1,945 ns   fused 2,203 ns

A wash. Fusion wins where many candidates stay alive, loses where most
die on the first character.

**B5 — parity: 92/92**, first run, against an oracle written in stage B
that runs each pattern separately.

## Verdict: SHIP AS A FEATURE, NOT AS AN OPTIMISATION

The composition conversation's performance hypothesis does not hold.
Fusion is not faster than the naive sequential loop for classification,
and it is a wash against N steppers for the narrowing set. What ships
is an API — `match-tagged`, `match-tagged-all`, `stepper-live-tags` —
that is correct, gate-pinned, and expresses the value-backed-enum shape
in one object instead of a hand-managed live list.

▶ **The finding worth more than the mechanism: SPECIALISATION BEAT BOTH
GENERAL STRATEGIES BY AN ORDER OF MAGNITUDE.** The bitmask classifier
is 10–30x faster than the fused automaton on its own five types, and it
is fifty lines. Neither general composition strategy came close. When a
type set is small, fixed and known, the specialised instrument is not a
stepping stone to the general one — it is the answer, and the general
one is the fallback for sets that are large, varying, or unknown.

## What did NOT ship

- Fusion as the recommended path for XSD facet validation. B4 says
  sequential wins there; the honest recommendation is to keep the
  existing per-facet loop.
- `classify-lexical` retirement. D5 offered it as retirement-eligible
  if the general machine came within ~4x. It came within 10–30x.
- Tier 2 (named capture groups) — still priced and deferred.

---

## ▶ VERDICT CORRECTED (2026-08-20, same day) — trieregex

David found `github.com/ermanh/trieregex` — build a trie from a set of
patterns and emit a regex with shared prefixes FACTORED OUT, so
`car|cat` becomes `ca(?:r|t)`.

Measured immediately, 8 patterns sharing `[0-9]{4}-[0-9]{2}-[0-9]{2}T`,
the same language two ways:

    fused (alternation chain)   303 states   match 2,180 ns   miss 1,935 ns
    prefix-factored by hand      79 states   match   614 ns   miss   389 ns

3.8x fewer states; 3.5x faster matching; 5x faster rejecting. Against
B2's sequential baseline for the same 8 patterns (2,178 ns) the
factored form is **5.6x faster**, where the shipped fuser managed +10%.

**So stage D's verdict was drawn on the wrong implementation.** What
was refuted is "ALTERNATION-CHAIN fusion is faster", not "fusion is
faster". Our fuser shares nothing structurally — `car|cat` gets two `c`
states and two `a` states, and every one of them is live through the
shared prefix. That is precisely the redundancy the +18% at N=32 was
straining against.

The correction does not change what SHIPPED (the API is a feature and
correct either way) but it does change what is TRUE about the
performance question, and the earlier verdict should not be read
without this.

### The ladder this exposes

  1. alternation-chain fusion — what shipped, 303 states;
  2. PREFIX FACTORING (trieregex's move) — 79 states, 3.5-5x;
  3. DETERMINIZATION — the general form of (2). A DFA walks any shared
     prefix once BY CONSTRUCTION, whatever the source looked like, and
     costs one table lookup per character instead of a closure over a
     live set.

▶ And (3) explains stage D's headline finding rather than merely
improving on it. `classify-lexical` beat every general strategy by
10-30x, and the reason is now visible: **it is effectively a DFA, and
they are all NFA simulations.** "Specialisation beat generality" was
the observation; "a DFA beat NFA simulations" is the mechanism, and
mechanisms generalise where observations do not.

Next experiment, if taken: left-factor the fused AST (tier 1, cheap,
helps exactly where patterns share literal or simple prefixes) or lazy
subset construction over the fused program (tier 2, general, and the
RE2 answer). Benchmark 2 and 4 already exist to judge either.

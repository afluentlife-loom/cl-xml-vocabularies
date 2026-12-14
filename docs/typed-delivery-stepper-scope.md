# Typed delivery on the tagged stepper — scope

<!-- audience: contributor -->

**Stage A, 2026-08-20.** Narrative:
`memory/narrative/typed-delivery-2026-08.md`. The first production
consumer of the stream-native regex machinery the lazy-DFA arc left
fully attested and fully idle: stepper, tagged alternation, lazy DFA,
zero-alloc feed.

## What this is

`typed-delivery.lisp` is the demand-as-prior idea's first embodiment:
the consumer declares `as="xs:integer"` at compile time, and the
streaming path takes borrowed bytes straight to the value, declining
to the ordinary decode-and-parse when unsure. It works, it is
measured, and it has two structural limits the tagged stepper removes:

1. **The type set is closed at five.** `DEMAND-MASK` maps
   integer/decimal/double/boolean; any other demand returns 0 and
   every value takes the slow path forever. A demand for `xs:date` —
   the example that STARTED this whole thread — is not served at all.
2. **A miss pays for both paths.** The file's own header measures it:
   `:typed` over prose is `:string-value` PLUS a failed parse per item
   (112.8 ms / 143.7 MB vs 65.0 / 86.2 on //text where nothing
   converts). The header also names the constraint on any fix: a cheap
   pre-reject "must be built FROM the parser, not beside it", because
   the last hand-re-derived lexical space produced the lone-dot bug
   that two implementations shared.

The tagged stepper is exactly that fix, and satisfies exactly that
constraint: the machine is COMPILED from a pattern, dies at the first
impossible byte, and its acceptance can be verified equivalent to the
slow-path parser's by differential rather than by inspection. On a
miss it reads one or two bytes and answers no — no string, no failed
parse. On a hit it answers which type, and the existing converters
build the value.

## Design questions, with recommendations

**D1 — where the type→pattern table lives, and what governs it.** A
table mapping XSD type names to anchored, group-free lexical-space
patterns, in the XSD module next to the lexical spaces it describes.
THE GOVERNING INVARIANT IS UNCHANGED AND DECIDES EVERYTHING: the fast
path may only ever answer what the slow path would. So each entry's
pattern is verified equivalent to THE SLOW PATH'S ACCEPTANCE — not to
the spec's grammar where the two differ. The live example: XSD
xs:boolean admits "1" and "0", but STRING->ATOMIC accepts only
true/false, so the v1 pattern is `true|false`. Whether the slow path
itself is conformant is a real question that belongs to its own
review; widening the fast path past the slow path here would convert
a conformance question into a fast/slow divergence, which is the one
thing this module promises never to do.

**D2 — the alphabet seam: bytes in, characters through the machine.**
Runs arrive as UTF-8 bytes; the stepper feeds characters. Every
lexical space in the table is pure ASCII, so the adapter is: byte <
128 feeds `(code-char byte)`, byte >= 128 declines the whole run
immediately (no decoded character could ever match). No scratch
string, no decode — cheaper than the range entry, because a
non-ASCII byte is a verdict, not a decoding problem.

**D3 — one machine per demand, fused machine for inference.** The
demand is a single `as` per query today. Compile (and globally
memoise, keyed by the demand set) one tagged machine per distinct
demand: a single-type demand gets a one-branch machine; `as` NIL — the
infer-numeric case — gets the fused integer|decimal machine, matching
DEMAND-MASK's current narrow-inference rule exactly (booleans still
convert only when asked: the 14-violation lesson stays honoured).
Multi-type demand sets from different query sites sharing one scan are
the future case tagged alternation was built for — noted, not built.

**D4 — classification and construction stay separate.** The stepper
answers "which demanded type, if any" — value CONSTRUCTION is a second
step, exactly as it is today. For integer/decimal/boolean the existing
accumulate loops run on accept, unchanged. For NEW types (date first),
v1 constructs from the string — built only on guaranteed-accept, then
handed to the type's existing parser. That still wins where it
matters, because the expensive case was always the MISS, and misses
now cost a few stepper feeds. Bytes-direct date construction is a
later measurement, not a v1 commitment.

**D5 — the stepper's ownership fits the executor's shape.** One
stepper per running query (single-owner by refusal — guard-17 era
contract), reset per run. `RUN-STREAM-QUERY` is single-threaded per
invocation; concurrent queries each compile-or-recall their own
machine from the synchronized memo and own their own stepper. No new
concurrency surface.

**D6 — CLASSIFY-LEXICAL is not touched in this arc.** It keeps the
scanner-side duties it already has. Whether it retires (OPEN 5) is
decided AFTER stage D, on this arc's numbers, as its own decision.
The brief that builds a replacement is the wrong place to also decree
the replacement's victory.

## Equivalence verification — the load-bearing stage-B piece

Per-type differential, oracle = the slow path itself (independent
provenance, the lone-dot lesson):

- exhaustive: every ASCII string of length 0–4 (~17M short strings —
  cheap at stepper speed), stepper-accept vs slow-path-accept, per
  type;
- corpus: every text run of the standing corpora, same comparison;
- the governing invariant asserted directly: for every accepted run,
  constructed value == slow-path value (not just acceptance parity —
  the counts-matched-anyway lesson from this file's own header).

## Pre-registered predictions

1. **The miss cost collapses.** //text (0 of 4,296 convert):
   `:typed` drops from 112.8 ms / 143.7 MB to AT OR BELOW
   `:string-value`'s 65.0 ms / 86.2 MB — because a miss no longer
   builds the string at all. This is the headline number; if it does
   not move, the arc failed.
2. **The hit path is within noise of today.** //row/* (20k of 70k
   convert): within 10% of the current 57.1 ms — classification is a
   small share of a converting item's cost, and the stepper's per-run
   cost (~28 ns average, measured in the wild pass) is comparable to
   the classifier's.
3. **A date demand is served.** `as="xs:date"` — today permanently
   slow-path — classifies from bytes with misses at stepper cost.
   Prediction: on a mixed corpus slice, date-demand `:typed` beats
   today's equivalent by ≥2x allocation. (Time prediction deliberately
   not registered: no baseline exists for a path that today does not
   exist; the allocation ratio is measurable against the slow path.)
4. **Equivalence holds.** Exhaustive + corpus differentials: zero
   acceptance divergences, zero value divergences, per type. Any
   divergence is a stage-C stop, not a footnote.
5. **Zero allocation on the classification path** (stepper reset/feed
   on a warm machine), guard-pinned like guard 15 — with the rep count
   sized per guard 15's allocation-region lesson.

## Out of scope

- Multi-demand fusion across simultaneous query sites (D3's future).
- Bytes-direct construction for dates/durations (D4 — measure first).
- Retiring CLASSIFY-LEXICAL (OPEN 5 — its own decision, after D).
- Widening the slow path's own type acceptance (D1 — its own review).
- Any schema-validation integration; this is the QUERY demand path.

## Staging

- **A:** this brief.
- **B:** the type→pattern table + the equivalence differential
  harness, run against the EXISTING slow path before any wiring — the
  harness must be able to fail (seed it with the xs:boolean "1" case:
  the spec-shaped pattern must FAIL equivalence until narrowed to the
  slow path's true|false).
- **C:** the stepper classifier behind BYTES->ATOMIC's interface;
  demand-set memo; the D2 byte seam; wiring into CAPTURE-TYPED;
  xs:date as the first new type.
- **D:** the five predictions, judged; then OPEN 5 gets its numbers.

## Model recommendations

- **B — Opus.** The pattern table IS a set of grammar-equivalence
  claims, and the failure mode is exactly the lone-dot bug: both
  sides sharing a misconception. The harness design (what counts as
  the oracle, seeding the deliberate-failure case) is the part that
  must not be plausible-but-wrong.
- **C — Sonnet.** Wiring behind an existing interface with the
  patterns and harness already fixed; every piece applies an existing
  in-file pattern (memoised compile, stepper reset/feed loop,
  capture-typed's decline contract).
- **D — Fable.** Judgment: five predictions, one of which (the miss
  collapse) is the arc's verdict, and the OPEN 5 numbers handed to
  their own future decision without deciding it.

---

# Stage D — verdict (2026-08-20)

Judged on the REGISTERED benchmark — run-stream-query over scanner
source, the header's own queries — not on stage C's direct
bytes->atomic loops, which measured a different thing (see "what went
wrong in the measuring" below).

## The five predictions

| # | prediction | result |
|---|---|---|
| 1 | **HEADLINE: miss cost collapses** — //text :typed at or below :string-value | **FAILED.** 131.3 ms / 155.8 MB vs 68.1 / 87.0 — ratio 1.93, baseline was 1.74. Did not move; slightly worse. |
| 2 | hit path within 10% — //row/* | **FAILED** (narrowly). Ratio 1.42 vs baseline 1.35; ~5% real regression after environment drift, attributed below. |
| 3 | xs:date served, ≥2x allocation win | **HELD.** Was NO ITEMS ever; now works, 4.9x less allocation than slow-path-only on the mixed slice. |
| 4 | equivalence, zero divergences | **HELD.** 1.4B pattern comparisons + 258,228 end-to-end, zero; two misconception-class bugs caught BEFORE shipping. |
| 5 | zero-allocation classification | **FAILED.** %CLASSIFY-RUN builds a string per ASCII run; measured head-to-head: bitmask 2.6 ms / 0 MB, stepper path 23.8 ms / 16.0 MB over the same 123k real runs — the stepper classification step is 9x SLOWER than what it replaced. |

Two of five. The brief's own registered criterion: "if that number
does not move, the arc failed." It did not move. **The arc failed its
headline.**

## Why prediction 1 was IMPOSSIBLE as scoped — the real finding

The brief conflated two machines that answer different questions:

- **The ACCEPT machine** (built): SOUND and deliberately NARROW.
  Match => construct fast. Its decline means "cannot be sure from
  bytes" — NOT "no". The slow path accepts "-42", " 42", "1e5", and
  Arabic-Indic "٤٢", all of which the patterns decline.
- **The REJECT machine** (not built, not even scoped): would need to
  be COMPLETE — slow accepts => machine accepts — so that its
  NO-match is a definitive skip of the slow path.

The governing invariant itself therefore FORCES CAPTURE-TYPED to run
the slow path on every decline of the accept machine. The miss cost
cannot collapse from the accept side; soundness points the wrong way.
Stage B even verified exactly the property (soundness) that guarantees
the headline could not be reached, and nobody — brief, builder,
reviewer — noticed the arrow's direction until the registered
benchmark refused to move.

The reject machine is genuinely harder than the brief imagined,
because of a conformance finding surfaced by this analysis:
**PARSE-XNUM accepts Arabic-Indic digits ("٤٢" -> 42), which the XSD
xs:integer lexical space (ASCII [0-9]) does not license.** A complete
reject machine must either model Unicode digits (invalidating D2's
byte seam for the reject role) or wait for the slow path's own
conformance review to narrow it to spec. Filed, not decided here —
the slow path governs today, so today's reject machine would have to
cover what it actually accepts.

## What went wrong in the MEASURING

Stage C's "typed now BEATS :string-value" compared a direct
bytes->atomic loop against a decode loop — no query machinery, no
mandatory slow-path fallback. The registered benchmark includes the
fallback, which is where the miss cost lives. Both measurements are
real; only one is the registered one, and the optimistic conclusion
came from quietly substituting the other. The pre-registration is
what caught it — that is the system working, one stage late.

## Verdict: HOLD, with remediation recommended

NOT ship-as-is, NOT revert. What survives on its own merits:

- the slow-path xs:date branch (a capability that did not exist);
- the verified pattern table + the differential with its seeded
  failure check and end-to-end BYTES-DIFFERENTIAL;
- the equivalence evidence (P4) — nothing behavioural regressed, gate
  GREEN throughout.

Recommended remediation (small, not taken in stage D whose job is
judgment): **restore CLASSIFY-LEXICAL as the first-line classifier
for the three types it serves — it is 9x faster and zero-alloc — and
consult the stepper machine ONLY for demands the bitmask cannot serve
(:date today).** Capability without regression; OPEN 5 then inherits
an honest comparison instead of a foregone conclusion.

Filed for their own arcs:
- the COMPLETE reject machine, verified by the CONVERSE differential
  (completeness: slow accepts => machine accepts) — the only mechanism
  that can actually deliver the headline miss collapse;
- the PARSE-XNUM Unicode-digit conformance question;
- zero-alloc stepper feed direct from bytes (D2's ambition).

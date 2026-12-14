# The complete reject machine — scope

<!-- audience: contributor -->

**Stage A, 2026-08-20.** Narrative:
`memory/narrative/reject-machine-2026-08.md`. The filed follow-on from
the typed-delivery HOLD verdict, and the only mechanism that can
deliver the headline that arc pre-registered and failed.

## The arrow, stated first so it cannot be conflated again

Typed delivery now has one machine and needs two, and they are
verified in OPPOSITE directions:

- **The ACCEPT machine** (exists): SOUND — `machine accepts => slow
  accepts`. Its match constructs a value fast. Its DECLINE means
  "unsure", so the slow path must run. Narrower is free, wider is a
  bug.
- **The REJECT machine** (this arc): COMPLETE — `slow accepts =>
  machine accepts`. Its REJECTION is a definitive absence, so the slow
  path is SKIPPED: no string build, no failed parse. Wider is free,
  narrower is a bug — the exact mirror. A reject machine that is too
  narrow produces WRONG ANSWERS (an absence where a value belongs),
  which makes completeness the dangerous direction and the converse
  differential the load-bearing verification.

The previous arc verified soundness and expected a miss-cost collapse
that only completeness can deliver. Both machines bracket the slow
path: accept-match => fast value; reject-death => fast absence; the
MIDDLE ZONE (reject passes, accept declines) => slow path, correctly.

## D1 — the machine is a byte-membership test, not a stepper (v1)

The reject question at this grain is per-byte with early exit: **the
first byte outside the demand's measured alphabet is a definitive
reject.** That is a one-state DFA — a 128-entry bit table per demand
family — and it is CHEAPER than the bitmask classifier, let alone the
stepper. The tagged stepper remains the v2 upgrade IF the middle zone
measures too fat to tolerate (positional structure rejects more than
membership can), but the variety needed for definitive rejection at
this grain is set-membership, and the parsimony discipline says build
that first and measure.

Two byte-level tests compose the v1 reject, both completeness-safe:

1. **Membership**: every byte in the run is in the demand's alphabet.
2. **Required-byte**: the run contains at least one byte from the
   demand's REQUIRED set. For numerics that set is {0-9, I, N} —
   every number contains a digit, INF contains I, NaN contains N — so
   an all-whitespace run (every byte IS in the alphabet, since the
   slow path trims) is still definitively rejected. This is what
   keeps XML indentation out of the middle zone.

## D2 — the measured alphabets, and the high-byte rule

Measured 2026-08-20 (exhaustive ASCII to length 3 through
STRING->ATOMIC, structured sweep to length 5, targeted keyword forms
— the probe script is in the narrative):

    numeric (as=NIL/integer/decimal/double):
        TAB LF CR SPACE + - . 0-9 E F I N a e     (22 bytes)
        required: {0-9, I, N}
    boolean:  a e f l r s t u                     (8 bytes; NO whitespace —
        " true " measured as DECLINED, the boolean branch is string=)
    date:     + - 0-9 : Z                         (14 bytes)
        required: {0-9}

**Bytes >= 128 are UNSURE, never reject** — the slow path accepts
Arabic-Indic digits ("٤٢" -> 42, measured), so a non-ASCII run falls
through to the slow path. This is the same fact that invalidated the
accept-side byte seam for the reject role, handled correctly this
time. If the filed PARSE-XNUM conformance review narrows the slow
path to the spec's ASCII lexical space, high bytes upgrade from
"unsure" to "reject" as a one-line change re-verified by the same
differential — the reject machine tracks the slow path BY
CONSTRUCTION, which is the "built FROM the parser" constraint
honoured in the only direction that was ever going to deliver.

## D3 — where it wires

CAPTURE-TYPED's fallback, byte-backed captures only:

    accept-machine declines
      -> reject test on the SAME bytes (no allocation)
         -> REJECTED: (values nil nil) immediately — no CAPTURE-STRING,
            no STRING->ATOMIC. The absence is definitive.
         -> passed: slow path exactly as today.

Text-backed captures (mixed/entity content) are unchanged — they never
had bytes to test.

## D4 — derivation seeds, the differential GUARANTEES

▶ The alphabet probe itself demonstrated this arc's central danger on
its own first run: the boolean alphabet came back EMPTY because the
sweep could not generate "true" (length 4) and the structured
alphabet lacked t/r/u/f/l/s — the probe under-measured, silently. A
reject table built from that run would have rejected every boolean
and been "verified" by any check that shared the probe's blind spot.
So: **the measured alphabets only SEED the tables; the CONVERSE
differential is the guarantee**, and it must not share inputs with
the derivation:

- exhaustive: full ASCII to length 4 (the 1.4B-comparison
  infrastructure from typed-delivery stage B, checking the OPPOSITE
  implication: every slow-accept must be machine-accepted);
- corpus: all 43,038 distinct real runs, every demand;
- adversaries: the existing list plus whitespace-only runs, "-INF",
  mixed-script digits;
- **seeded non-vacuity, every run**: a numeric table with `e` dropped
  must be caught rejecting "1e5" (a slow-accepted value), or the
  harness announces its own vacuity. Guard-15's lesson, applied at
  construction as stage B did.

## Pre-registered predictions

1. **THE HEADLINE, RETRIED — the one the last arc failed.** //text
   (all-miss prose, registered benchmark): `:typed` drops from
   116.9 ms / 144.6 MB to AT OR BELOW `:string-value`'s ~70 ms /
   87 MB. The mechanism now exists: prose dies at its first
   out-of-alphabet byte with no string and no parse. Same criterion
   as before, honestly inherited: if this number does not move, the
   MECHANISM was wrong twice, and the arc failed.
2. **//row/* improves too**: its 50,000 non-converting items
   currently pay the double path; predict `:typed` at or below
   57 ms (from 64.7), i.e. recovering most of the miss overhead
   while hits are untouched (the reject test runs only after an
   accept-decline).
3. **Completeness differential: zero violations**, with the seeded
   drop-`e` fault caught on every run.
4. **The middle zone, measured and reported**: < 5% of corpus runs
   fall through to the slow path under numeric demands (signed,
   exponent, and whitespace-padded numerics; non-ASCII).
5. **Gate: zero behavioural diffs.** A reject-machine bug cannot show
   as a wrong value — only as a wrong ABSENCE — which is exactly what
   the end-to-end BYTES-DIFFERENTIAL now checks (absence parity), so
   it must stay in the verification set alongside the converse check.

## Out of scope

- The stepper/positional upgrade of the reject machine (v2, only if
  the middle zone measures fat).
- The PARSE-XNUM Unicode-digit conformance review (filed; its outcome
  flips one rule here, re-verified by the same differential).
- Any change to the accept machine or the slow path.

## Staging and model recommendations

- **A:** this brief.
- **B (OPUS):** the alphabet tables + the CONVERSE differential,
  seeded-fallible, run to zero violations BEFORE any wiring.
  Completeness is the dangerous direction: a missed byte is a wrong
  absence in production, the lone-dot class inverted. Same reasoning
  that put Opus on the last arc's stage B — and that stage B's work
  (the exhaustive harness, the corpus harvest, the seeding pattern)
  is the substrate this one extends.
- **C (SONNET):** the two byte tests + wiring into CAPTURE-TYPED's
  fallback, behind the existing interface; then the registered
  benchmark, judged against the baselines already in this file's
  predecessor. A gate guard pinning corpus completeness lands here.
- **D (FABLE):** the verdict — including, if prediction 1 fails
  again, saying so with the same bluntness as last time.

---

# Stage D — verdict (2026-08-20)

## The five predictions

| # | prediction | result |
|---|---|---|
| 1 | **THE HEADLINE, RETRIED** — //text :typed at or below :string-value | **HELD, beaten.** 54.4 ms / 40.1 MB vs 68.8 / 87.0 — ratio **0.79**, against the typed-delivery arc's 1.93 and the original 1.74 baseline. The number that refused to move for the accept machine moved for the reject machine, because this time the arrow pointed the right way. |
| 2 | //row/* at or below 57 ms | **HELD, beaten.** 40.4 ms / 43.7 MB — below :string-value itself (48.5 / 63.2). |
| 3 | completeness: zero violations, seed caught every run | **HELD.** 1.89B comparisons stage B; 15.1M re-run after the date table; the drop-`e` seed caught on every invocation, and now on every GATE run via guard 20. |
| 4 | middle zone < 5% | **HELD, 12x margin.** 0.4% (prose) / 0.2% (mixed) — which also retired the v2 stepper upgrade before it was built. |
| 5 | gate zero behavioural diffs; absence-parity in the verification set | **HELD.** Gate 223,456/0; the wired composition verified against the slow path over 1,415,920 corpus comparisons, zero mismatches; guard 20 pins both properties in-gate permanently. |

**Five of five.** The previous arc went 2/5 on the same headline with
the same registered benchmark; the difference is not effort or luck
but the named mechanism — completeness, verified in the converse
direction, where soundness structurally could not deliver.

## What stage D found and closed

- **Stage C's unshipped guard.** The staging text promised "a gate
  guard pinning corpus completeness lands here"; stage C shipped the
  win and not the guard. Guard 20 now runs completeness AND the wired
  composition's parity in-gate, seeded-fallible on every run.
- **The stub/stale-fasl incident** (see 4dc4063's message): proving
  guard 20 non-vacuous left a same-second stale fasl carrying the
  deliberately broken alphabet; the guard's degraded stub then
  reported green in the gate while the loaded engine rejected every
  exponent-form numeric. Caught by a 3-check count discrepancy. Two
  procedure rules came out of it: a restore is verified at the
  BEHAVIOUR level or not at all, and the gate must load what its
  guards check.

## Delivered along the way

- DT:PARSE-DATE / PARSE-DATETIME trailing-content fix (e1a1173, its
  own gate run) — a conformance defect this arc's completeness
  analysis made visible, whose fix then unblocked the :date reject
  table stage B had proven impossible.
- The measured slow-path acceptance facts now recorded in code:
  unrecognised demands fall to PARSE-XNUM; two whitespace rules in
  one function; case-exact INF/NaN.

## Still filed, not taken

- PARSE-XNUM's Arabic-Indic digit acceptance vs xs:integer's ASCII
  lexical space (its resolution flips the high-byte rule here from
  "unsure" to "reject", one line, re-verified by the same
  differential).
- Zero-alloc stepper feed direct from bytes (typed-delivery D2's
  ambition; the reject machine reduced its urgency — the classify
  string is now built only for the 0.2–0.4% middle zone plus hits).

## Verdict: SHIP — and the two-arc story is the record

The typed-delivery arc failed its headline because it built the sound
half and expected the complete half's result; this arc named the
missing half in its first paragraph, built it, verified it in the
converse direction, and the same registered number that would not
move moved to 0.79. The pair of briefs, read together, are the
codebase's clearest worked example of why the DIRECTION of a
verification arrow is a design decision, not a formality.

<!-- made: ai-drafted -->
# formal/acl2/ — the engine's rational-to-float rounding, in ACL2

**The claim, in the agreed form: proved for the model, the Lisp tested
against it.** The theorems below are proved, by ACL2, about an ACL2 model of
the engine's `XN:RATIONAL-TO-FLOAT` (`src/xnum/xnum.lisp`). That the engine
computes what the model computes is *tested*, bit for bit, on a corpus of
edge cases and seeded random rationals. Nothing here says the engine is
proved.

ACL2's logic is a subset of Common Lisp, so the model is not a translation
into another language: `model.lisp` is the engine's function, step for step,
in that subset (the one change of spelling is noted in the file). The same
certified definitions are what the differential test runs.

```
formal/acl2/
  cert.acl2          the RTL package, for every book here
  model.lisp         THE MODEL: definitions only, the engine's steps
  rounding.lisp      the rounding theorems
  keys.lisp          the grouping property (a model of the key function)
  planted/           three false theorems that must FAIL to certify
  certify.sh         certify from scratch; require the planted ones rejected
  run.sh             the one command: certify.sh, then the differential
  differential/
    gen-corpus.lisp      the corpus (edge cases + seeded random; own PRNG)
    model-vectors.lsp    ACL2 runs the certified model on it
    engine-driver.lisp   SBCL runs the engine on it and compares
    edge-probe.lisp      the overflow finding, at the XPath level
```

## One command

From the repository root, with SBCL on the path and an ACL2 whose RTL
library (`books/rtl/rel11/lib/top`) is certified:

```
ACL2_DIR=/path/to/acl2 formal/acl2/run.sh [OUT-DIR]
```

`ACL2_DIR` holds `saved_acl2` and `books/` (ACL2 8.7 on SBCL was used). The
script (1) certifies the three books from scratch with `books/build/cert.pl`;
(2) requires each planted book to fail *at its theorem*; (3) writes the
corpus; (4) has ACL2 run the certified model over it; (5) has SBCL load the
engine (`cl-xml-vocabularies/xpath-fn`) and compare. It exits 1 on a
certification failure and 2 on any disagreement, which it writes verbatim to
`OUT-DIR/disagreements.txt`. `formal/acl2/certify.sh` alone does steps 1-2.
Certificates are build products and are not committed.

## What is proved (for the model)

Both formats: binary64 (the engine's `DOUBLE-FLOAT`) and binary32.

| Theorem | Book | Says |
|---|---|---|
| `RTF-VALUE-SPEC` | rounding | For a non-zero rational *r*, the model's value is RTL's round-to-nearest-even: `(rne r 53)` at or above the least normal, `(drnd r 'rne (dp))` below it (24 / `(sp)` for a float) — unless that rounding reaches 2^1024 (2^128), when the answer is `:+INF` / `:-INF` by *r*'s sign. This is the overflow handling, the subnormal handling and the rounding in one statement. |
| `RTF-VALUE-CORRECTLY-ROUNDED` | rounding | No finite value of the format (zero, a normal, a denormal) is nearer *r* than a finite answer. |
| `RTF-CORE-TIE-EVEN` | rounding | At an exact midpoint the significand kept is even. |
| `RTF-VALUE-EXACT` | rounding | A finite value of the format rounds to itself. |
| `RTF-VALUE-MONOTONE` | rounding | *x* ≤ *y* gives value(*x*) ≤ value(*y*), with `-INF` below and `+INF` above every rational. |
| `RTF-VALUE-ODD` | rounding | value(−*r*) is value(*r*) negated; an infinity flips. |
| `GROUPING-PARTITION` | keys | Two numbers XPath deems equal share a grouping key — unless one is a decimal and the other an infinity. |
| `OVERFLOW-EDGE-FLOAT`, `-DOUBLE` | keys | That exception is real: a decimal 10^39 and `xs:float('INF')` (10^309 and `xs:double('INF')`) are equal by promotion and their keys are disjoint. |

The route to `RTF-VALUE-SPEC`: the engine's exponent estimate
(`INTEGER-LENGTH`, then one exact comparison) is RTL's `expo` (`E-RAW-EXPO`);
its floor-and-remainder step is rounding *x*·2^−*e* to an integer, ties to
even (`ROUND-E-RND-C`); and that, at *e* = expo(*x*) − *n* + 1, is RTL's
`(rne x n)` for any integer *n* (`RND-C-RNE`). Because RTL's `drnd` is `rne`
at precision `prec + expo(x) − expo(spn)`, the one lemma covers the normal
range, the denormal range and the values below half the least denormal.

### The grouping property, stated precisely

"Equal rationals round to the same double" is true of any function and says
nothing. What `xsl:for-each-group`, XQuery `group by` and `fn:distinct-values`
rely on is that `DISTINCT-VALUE-MEETING-KEYS` (`src/fn/sequences.lisp`) is a
*partition* for the equality: it may give unequal numbers a common key (the
equality is asked again), but it must never give two equal numbers disjoint
keys, or they are never compared. `keys.lisp` models:

- **the keys**: two per number, one per format. At a format a float infinity
  keys `:+INF`/`:-INF`; a magnitude at or above the format's largest finite
  value keys `:BIG`; anything else keys the exact value of its promotion to
  the format (a decimal by the model above; a float widened exactly; a
  double narrowed to a float by the host's `COERCE`, *modelled* as
  round-to-nearest-even). Both formats' keys share one tag, so a key from
  one format meets the same key from the other — which is what makes the
  edge of the float range work: the decimal just below the float overflow
  tie keys the largest float at single precision, the float itself keys
  `:BIG` there, and they meet at the double key instead.
- **the equality**: XPath 3.1's promotion (B.1) — two decimals exactly; if
  either is a double, both at double; otherwise both at float. NaN is out of
  scope (the engine keys it `:NAN`).

**Proved**: every equal pair of numbers, neither of them an infinity paired
with a decimal, shares a key. **Not proved**: anything about the engine's
own equality function (it is tested against the promotion rule, below), the
hash mixing of keys (a function of the key, so it cannot split equal keys),
or the host's double-to-float `COERCE` (tested).

## What is only tested

- That the engine's function computes the model's: bit for bit.
- That the IEEE bits the model assembles decode to the proved value, and the
  sign of a zero result: compared through the host's `INTEGER-DECODE-FLOAT`
  of the engine's float, not proved in ACL2.
- `XN:PROMOTE-TO-FLOAT`'s integer fast path (the host's exact conversion).
- The host's narrowing of a double to a float (the key model's assumption).
- The engine's distinct-values equality and keys on equal pairs.

How the model is run: ACL2 executes the certified definitions on the
corpus and writes vectors (`model-vectors.lsp`); the functions are
guard-verified, so ACL2 runs their compiled Common Lisp, and ACL2's guard
theorem is what says that computes the logical definition. The alternative,
loading the model's `defun`s into the engine's SBCL, was not taken: it
would run a copy, outside the logic that the theorems speak of.

## Results

Certification from scratch (`certify.sh`): `model.lisp` 8 definitions,
`rounding.lisp` 72 theorems, `keys.lisp` 16 theorems, 77 s on an Apple
M-series laptop; all three planted books rejected at their theorem.

The differential (`run.sh`, seed 1105): 142,359 rationals — 42,359 edge
cases (every power of two from below half the least denormal to past the
overflow threshold, its neighbours, the exact ties between them and the
ties nudged either way; the least denormal and its half and three-halves;
the least normal; the largest finite value, the overflow tie above it and
that tie less one; the decimals recorded as misrounded by SBCL before 2.6.2;
all negated; both formats) and 100,000 seeded random (p/q up to 1200-bit
terms, and n × 10^k for k in [−345, 315]). Engine on SBCL 2.6.9:

| check | agree | disagree |
|---|---|---|
| bits, double / single | 142,359 / 142,359 | 0 / 0 |
| value (host decoding of the engine's float = model value), double / single | 142,359 / 142,359 | 0 / 0 |
| `PROMOTE-TO-FLOAT` bits, double / single | 142,359 / 142,359 | 0 / 0 |
| host narrowing double → float (non-zero / zero) | 139,226 / 1,238 | 0 / 0 |
| engine equality says equal: decimal–double / decimal–float / float–double | 140,464 / 84,491 / 84,491 | 0 / 0 / 0 |
| engine keys meet: decimal–double / decimal–float / float–double | 140,464 / 84,491 / 84,491 | 0 / 0 / 0 |

One harness fault was found and corrected on the way: the first run counted
626 narrowing disagreements, every one a double −0.0 the host narrows to
−0.0f where the model (which narrows the *value*, a rational) gives +0. The
model has no −0; zeros are now compared by value, and the sign of a zero
cannot reach a key (the engine keys the rational of the rounding).

**Findings (recorded, not repaired here)** — the overflow edge, where
`OVERFLOW-EDGE-FLOAT/-DOUBLE` say the partition fails:

1. *Float.* For all 57,868 corpus rationals whose float rounding is
   infinite, the engine's distinct-values equality
   (`XPATH-VALUES-EQUAL-FOR-DISTINCT`) says the rational equals that
   `xs:float` infinity, and `DISTINCT-VALUE-MEETING-KEYS` gives them
   disjoint keys — keys finer than the equality, the one thing the key
   function must not do. At the XPath level (`edge-probe.lisp`):
   `xs:float(10^39)` is `INF`, yet `xs:float('INF') eq 10^39` is `false`
   and `count(distinct-values((xs:float('INF'), 10^39)))` is 2.
2. *Double.* For all 1,895 rationals whose double rounding is infinite, the
   engine's distinct-values equality says *unequal* to `xs:double('INF')`
   (so its keys, also disjoint, are consistent with it), while `eq` says
   `xs:double('INF') eq 10^309` is `true`;
   `count(distinct-values((xs:double('INF'), 10^309)))` is 2.

So at the overflow edge the engine's three judgments — `eq`, the
distinct-values equality, the keys — do not agree with each other or with
promotion (B.1 casts the decimal to the infinity). Just inside the range the
partition holds, as proved: `xs:float('3.4028235E38')` with the decimal just
below the float overflow tie, and the largest double with an integer just
above it, each give `count(distinct-values(...)) = 1`.

## Compared with the Lean pilot

Effort: about the same order as the Lean pilot's occurrence model —
one long session — but spent differently: almost no time on the model (the
engine's function went in nearly verbatim, and the differential needs no
second implementation or byte-format contract), most of it on steering
ACL2's arithmetic library through nonlinear steps (division by a positive
power of two, chained inequalities) with explicit hints. What fitted
better than Lean: the RTL library already defines IEEE rounding (`rne`,
`drnd`, `exactp`, `nrepp`/`drepp`) with its nearest/monotone/exactness
lemmas, so the theorems are stated against an independent, widely used
specification rather than one written for this pilot; Lean core has
nothing comparable without Mathlib. What fitted worse: proof debugging is
by reading checkpoints and naming subgoals, a broad hint can blow up
(one theorem took 270 s, then 200 s and failed under certification, until
its theory was narrowed — now 4 s), and the bit-level encoding was left
to testing rather than proved.

## What a gate hook would need

Nothing here is in the gate. A hook would need: an ACL2 build with the
RTL rel11 library certified on the gate host (ACL2 is a separate install
of roughly an hour's build, plus RTL's certification); `ACL2_DIR` in the
gate's environment; `formal/acl2/run.sh` as a label that runs only when
`src/xnum/xnum.lisp`, `src/fn/sequences.lisp` or `formal/acl2/` change
(about 80 s to certify from scratch and 10 s for the differential, with
the engine's FASLs warm); a skip-by-name when `ACL2_DIR` is unset, as the
CCL labels skip without `$CCL`; and a decision on the two overflow-edge
findings first, since `GROUPING-PARTITION`'s exclusion and the driver's
"found, not compared" counts encode today's behaviour, not a target.

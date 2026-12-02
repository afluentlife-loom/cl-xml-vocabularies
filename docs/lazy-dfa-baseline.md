# Lazy DFA — committed pre-build baseline (2026-08-20)

Captured on branch `lazy-dfa` at commit `3e3fbeb`, BEFORE any DFA code
exists — the discipline from the Thompson and tagged-alternation arcs:
a baseline taken after the fact is a baseline chosen after the fact.

Run:

```
sbcl --dynamic-space-size 3072 --non-interactive \
  --eval '(asdf:load-system :cl-xml-vocabularies/xsd)' \
  --eval '(asdf:load-system :cl-xml-vocabularies/regex)' \
  --load tools/regex-backend-bench.lisp \
  --load tools/tagged-alternation-bench.lisp \
  --eval '(progn (regex-backend-bench:bench-pathological :max-n 26)
                 (tagged-alternation-bench:run))'
```

This is the table stage D's five predictions are judged against. Any
number below that a rebuild cannot reproduce within noise is itself a
finding, before the DFA's own numbers are even read.

## 1. Pathological — `^(?:a+)+$` vs `a{N}x` (no match)

Prediction: stays flat, INCLUDING under the D4 budget.

```
                     PCRE2       PPCRE       NATIVE      THOMPSON
N=4               34000.0 ns  12000.0 ns   3000.0 ns   3000.0 ns
N=6                5000.0 ns   2000.0 ns   3000.0 ns   1000.0 ns
N=8                2000.0 ns   2000.0 ns  10000.0 ns   1000.0 ns
N=10               2000.0 ns   9000.0 ns  33000.0 ns   1000.0 ns
N=12               3000.0 ns  34000.0 ns     0.13 ms      0.0 ns
N=14               3000.0 ns     0.11 ms     0.54 ms   1000.0 ns
N=16               4000.0 ns     0.43 ms     2.03 ms   1000.0 ns
N=18               5000.0 ns     1.60 ms     8.22 ms   3000.0 ns
N=20              11000.0 ns     7.30 ms    33.09 ms   3000.0 ns
N=22              16000.0 ns    28.33 ms   134.00 ms   2000.0 ns
N=24              17000.0 ns   114.26 ms   538.76 ms   3000.0 ns
N=26              17000.0 ns   446.49 ms  2156.03 ms   3000.0 ns
```

`:thompson` flat at 0–3 µs throughout. This is the number that must
NOT regress once the budget (D4) exists — re-run after capping to
prove the cap does not reintroduce the cliff.

## B1. vs the bitmask classifier — EXPECTED TO LOSE (10–30x)

Target for the DFA: close to a small multiple (~4x = retirement-
eligible per the tagged-alternation brief's D5 line).

```
input                classifier  sequential  FUSED
2026-08-20               61.5 ns    266.8 ns    803.1 ns
12:34:56                 54.8 ns    307.0 ns    587.4 ns
true                     62.6 ns    231.0 ns    320.6 ns
42                       22.6 ns    327.5 ns    456.1 ns
3.14                     34.3 ns    492.1 ns    466.9 ns
not-any-of-them          31.3 ns    330.5 ns    252.4 ns
```

FUSED-vs-classifier ratio: 13.1x, 10.7x, 5.1x, 20.2x, 13.6x, 8.1x.

## B2. Shared prefix — fusion wins, growing with N (confirmed pre-DFA)

The DFA should widen this further — determinization walks the shared
prefix in ONE lookup per character regardless of N.

```
N patterns     sequential  N steppers  FUSED
N=2 match         577.8 ns    815.8 ns    562.3 ns
N=8 match        2374.3 ns   3378.2 ns   2203.0 ns
N=32 match       2374.0 ns  12672.3 ns   7954.5 ns
N=2 NO match      555.0 ns    759.0 ns    528.8 ns
N=8 NO match     2176.0 ns   2962.0 ns   1952.7 ns
N=32 NO match    9427.7 ns  12168.5 ns   7647.5 ns
```

## B3. Disjoint first char — CONTROL (advantage vanished, confirmed)

```
N patterns     sequential  N steppers  FUSED
N=2 match          81.3 ns     96.0 ns    104.5 ns
N=8 match         237.3 ns    517.0 ns    416.3 ns
N=20 match        236.3 ns    972.2 ns    798.0 ns
N=2 NO match       81.3 ns     93.3 ns    104.8 ns
N=8 NO match      308.5 ns    333.5 ns    291.5 ns
N=20 NO match     765.8 ns    779.8 ns    666.3 ns
```

## B4. Enum use case — 12 XSD lexical types, 15-value corpus

Prediction: flips from a loss to a win once the DFA lands (one lookup
per character across all twelve patterns simultaneously).

```
sequential  N steppers  FUSED    (per value, 15 values)
12977.3 ns  27335.3 ns  22302.3 ns
```

Sequential currently wins (12,977 vs 22,302). The number to watch.

## B4b. Narrowing set — the deciding comparison (currently a wash)

Prediction: clear win via D5's precomputed per-DFA-state tag masks —
`stepper-live-tags` on a cached state becomes a slot read instead of a
decode over the live NFA set.

```
value                    N steppers    FUSED
"2026-08-20"               2668.3 ns     2422.8 ns
"-42"                      1577.5 ns     1384.5 ns
"element-name"             1820.5 ns     1877.0 ns
"not-a-value-at-all"       1910.0 ns     2190.3 ns
```

Currently roughly even — fused ahead on 3 of 4, behind on 1.

## Reading this table later

Every row above should be reproduced (within normal run-to-run noise —
compare to the tagged-alternation stage D numbers, which show the
expected spread) before trusting a DFA-era comparison against it. If a
number here does not reproduce, the machine or the load path has
changed and the DFA's own benchmark is not comparing what it thinks it
is comparing.

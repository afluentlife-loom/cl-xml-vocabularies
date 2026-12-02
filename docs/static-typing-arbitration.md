# The Static Typing Feature, arbitrated — XmlPrime 5.0.9.1221, 2026-09-08

`docs/static-typing-scope.md` §5.1 says "no oracle exists", and
`tools/static-typing-guard.lisp`'s header says `"does not regress" is
the ONLY calibration that exists`. Both were true of Saxon, which never
implemented the feature. **They are no longer true**, and this file is
the measurement that retires them.

Reproduce with `tools/static-typing-calibration.lisp` (sweep) and
`~/src/xmlprime-trial/arbitrate` (oracle). Raw verdicts:
`docs/static-typing-arbitration.jsonl`.

## What was asked

The feature is built and INERT because claiming it would newly refuse
corpus cases that pass today. Whether those refusals are CORRECT is not
a question XPath 3.1 answers — it supplies no inference rules, the 2.0
Formal Semantics was dropped, and pessimism is implementation-defined.
XmlPrime's **Pedantic** mode implements exactly that dropped Formal
Semantics; its **Static** mode is one vendor's extrapolation to 3.x.

## The sweep

Feature forced ON over all 453 QT3 test-set files:

| | |
|---|---:|
| test cases carrying a query | 31,779 |
| unparseable by the XPath front end (genuine XQuery) | 9,270 |
| our static pass raises on | 287 |
| of which the corpus EXPECTS that code | 144 |
| **would newly refuse a case the corpus does not fail** | **143** |

**This denominator is NOT the one behind the recorded "93".** That was
measured over the gate corpus (10,342 parseable expressions); this
walks every QT3 file. The two counts are not comparable and 143 does
not "correct" 93. What transfers is the RATIO below, which is a
property of our refusals, not of how many were swept.

## The arbitration

143 cells, each the verbatim catalog query, asked in all three modes.
Seven controls travel in the same file and ran identically.

| mode | ACCEPTED | REFUSED-TYPE | UNUSABLE | arbitrable | oracle agrees with us |
|---|---:|---:|---:|---:|---:|
| **Pedantic** (Formal Semantics) | 54 | **1** | 88 | 55 | **1 of 55** |
| Static (vendor 3.x) | 47 | 12 | 84 | 59 | 12 of 59 |

UNUSABLE = refused for a reason that is not a type error (unknown
function 43, prefix/namespace 14, other 31). **Not evidence** — most
QT3 queries expect an environment this harness does not supply, and
counting those as agreement would manufacture confirmation out of
missing context.

## Two confounds, in opposite directions, both bounded

- **22 of the 54 Pedantic acceptances reference the context item.**
  With no context declared XmlPrime types `.` as `item()*`, which is
  maximally permissive, so acceptance there is WEAK evidence. The other
  **32 are self-contained** and the acceptance is strong — e.g.
  `fn:index-of((), fn:exactly-one(xs:untypedAtomic('')))`, which we
  refuse XPTY0004 and the Formal Semantics accepts.
- **11 of the 12 Static confirmations are `fn:lang(…,
  fn:exactly-one(/langs/para[N]))`.** Those are statically empty ONLY
  because no source document is supplied; with the real environment
  `/langs/para[3]` is not empty. Those agreements are artefacts of the
  same missing environment, in the other direction — so Static's 12 is
  really about 1 as well.

## The finding

**Of our would-be refusals that the oracle can judge at all,
essentially ONE is confirmed.** The Formal Semantics accepts 54 of 55;
the vendor extrapolation's extra 11 are environment artefacts.

Our pass is far more pessimistic than the only implementation of the
feature that exists. That is a conformant choice — §4.1 makes pessimism
implementation-defined — but it is now a MEASURED choice rather than an
unarbitrated number, and it settles the flag: **`*static-typing-enabled*`
stays NIL**, not because 93/143 is a big number but because the refusals
behind it are, by the FS's own standard, mostly wrong.

The single confirmed cell is `fo-test-fn-function-lookup-001`:
`fn:function-lookup(xs:QName('fn:substring'), 2)('abcd', …)` — XmlPrime
Pedantic: *"Expected type 'function(item()*, item()*) as item()*' but
found 'function(*)'"*. Our XPTY0004 there agrees with the FS.

## What this does NOT settle

88 of 143 cells are UNUSABLE for want of an environment. Supplying each
case's QT3 environment to XmlPrime (context item, variables, source
documents, schemas) would move most of those into the arbitrable
column, and is the obvious next rung. It was not attempted here: the
licence expires 2026-09-14 and a defensible answer on 55 cells was
worth more than an undefended answer on 143.

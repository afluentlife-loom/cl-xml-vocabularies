<!-- made: ai-drafted -->
# Census target: same-for-distinctness (`internal record of 2026-12-18`)

Consumed by `.claude/skills/judgment-census`. Written 2026-12-18 at the
census's step 1, BEFORE any behavioural probe of the doors below (one
sanity evaluation, `count(distinct-values((1, 1.0e0, xs:float(1), 1.0)))`
= 1 under both versions, is the only engine answer read before this file;
it decides nothing listed here). Question 823 (the maintainer, 2026-11-24: "the Rust
port's 4.0 distinct-values equality brought to 4.0's rules, CL the
reference case by case") is the open question this census settles for the
CL side: is CL in fact one reference, door by door?

## Judgment

Whether two atomic items are THE SAME for duplicate elimination and its
relatives: F&O 3.1 "considered equal if fn:deep-equal($J, $K, $coll) is
true" (atomic arm: `eq`, or both NaN; incomparable is unequal, never an
error); F&O 4.0 "contextually equal" (fn:compare returns zero under the
collation and the implicit timezone; incomparable is unequal).

## Spec quotes (verbatim, with section numbers)

All extracted 2026-12-18 with `spec-queries:query :section-blocks` (and
`:find`) against the tracked copies; the files the extraction wrote are
evidence/spec-*.txt in internal record docs/investigations/`internal record of 2026-12-18`/.

- spec:fn-31#func-distinct-values (F&O 3.1 §14.2.1 fn:distinct-values):
  "Two items $J and $K in the input sequence (after atomization, as
  required by the function signature) are considered equal if
  fn:deep-equal($J, $K, $coll) is true, where $coll is the collation
  selected according to the rules in 5.3.5 Choosing a collation."
  Notes: "Values of type xs:untypedAtomic are compared as if they were of
  type xs:string. Values that cannot be compared, because the eq operator
  is not defined for their types, are considered to be distinct. For
  xs:float and xs:double values, positive zero is equal to negative zero
  and, although NaN does not equal itself, if $arg contains multiple NaN
  values a single NaN is returned. If xs:dateTime, xs:date or xs:time
  values do not have a timezone, they are considered to have the implicit
  timezone provided by the dynamic context for the purpose of comparison."
- spec:fn-31#func-deep-equal (F&O 3.1 §14.2.3): "If $i1 and $i2 are both
  atomic values, they are deep-equal if and only if ($i1 eq $i2) is true,
  or if both values are NaN. If the eq operator is not defined for $i1 and
  $i2, the function returns false."
- spec:fn-40#comparing-sequences (F&O 4.0 §2 glossary/§14.2): "[Definition:
  Two atomic items A and B are said to be contextually equal if the
  function call fn:compare(A, B) returns zero when evaluated with a
  specified or context-determined collation and implicit timezone.] If two
  values are not contextually equal, they are considered to be
  contextually unequal, even in the case when comparing them using
  fn:compare raises an error."
- spec:fn-40#func-distinct-values: "The function returns the sequence that
  results from removing from $values all but one of a set of values that
  are contextually equal to one another, when compared using the collation
  selected according to the rules in 5.2.7 Choosing a collation and the
  implicit timezone from the dynamic context." Change note: "Changed in
  4.0 to use transitive equality comparisons for numeric values." and
  "Atomic items of types xs:hexBinary and xs:base64Binary are now mutually
  comparable." Notes: "For numeric values, the rules are the same as
  fn:atomic-equal: positive and negative zero are treated as equal, NaN is
  treated as equal to NaN, and values of different numeric types are
  converted to unlimited-precision decimals for comparison purposes."
- spec:fn-40#func-compare: "A value $f of type xs:float is in all cases
  equal to the value xs:double($f)." "Other xs:double and xs:decimal values
  (that is, values other than the infinities, NaN, and negative zero) are
  ordered according to their mathematical magnitude, the comparison being
  done without any rounding or loss of precision." "If both $value1 and
  $value2 are instances of the same primitive type T, where T is one of the
  types xs:dateTime, xs:date, xs:time, xs:gYear, xs:gYearMonth, xs:gMonth,
  gMonthDay, or gDay, then: ... If the timezone component is absent, it is
  substituted with the implicit timezone from the dynamic context." "If
  both $value1 and $value2 are instances of xs:duration, then: Let $M1 and
  $M2 be the months components ... Otherwise, return fn:compare($S1, $S2)."
  "If both $value1 and $value2 are instances of xs:QName, then: ... Let $C
  be fn:compare($N1, $N2, $CPC). If $C is non-zero, return $C. Otherwise,
  return fn:compare($L1, $L2, $CPC)."
- spec:fn-40#func-index-of: "In the interests of consistency, the index-of
  function now defines equality to mean contextually equal. This has the
  implication that NaN is now considered equal to NaN."
- spec:fn-40#func-duplicate-values: "Specifically, the function returns
  those items in $values that are contextually equal to exactly one item
  appearing earlier in the sequence."
- spec:fn-40#func-all-equal / #func-all-different: "Returns true if all
  items in a supplied sequence (after atomization) are contextually
  equal." / "Returns true if no two items in a supplied sequence are
  contextually equal."
- spec:xquery-31#id-group-by (XQuery 3.1 §3.12.7): "[Definition: Two tuples
  T1 and T2 have equivalent grouping keys if and only if, for each grouping
  variable GV, the atomized value of GV in T1 is deep-equal to the atomized
  value of GV in T2, as defined by applying the function fn:deep-equal
  using the appropriate collation."
- spec:xslt-30#xsl-for-each-group (XSLT 3.0 §14.1): "Grouping keys are
  compared using the rules for the deep-equalFO30 function. This means that
  values of type xs:untypedAtomic will be cast to xs:string before the
  comparison, and that items that are not comparable using the eq operator
  are considered to be not equal, that is, they are allocated to different
  groups. It also means that the value NaN is considered equal to itself."
- spec:xslt-40#xsl-for-each-group: "Atomic grouping keys are compared using
  the rules of the distinct-values function, using the relevant
  collation." "Given this collation, two grouping keys K1 and K2 are
  considered equal if they are contextually equalFO."
- spec:xslt-30#xsl-key (§20.2.1): "Specifically, two key values $a and $b
  are considered equal if the result of the function call deep-equal($a,
  $b, $collation) is true." — and spec:xslt-30#func-key (§20.2.2), for
  composite="no": "the atomized value of the resulting sequence includes a
  value that compares equal to at least one item in the atomized value of
  the sequence supplied as $key-value, under the rules of the eq operator
  with the collation selected as described above." (The two sentences
  differ on NaN; see Expected friction.)
- spec:xslt-40#func-key: "If both K1 and K2 are of type xs:string,
  xs:untypedAtomic, or xs:anyURI, then they are deemed equal if
  compare(K1, K2, $collation) returns zero, where $collation is the
  collation of the key definition. Otherwise, they are deemed equal if
  atomic-equal(K1, K2) returns true." — a DIFFERENT judgment from
  contextual equality on the temporal axis ("The implicit timezone is no
  longer used when comparing date/time values with a timezone to values
  without one").
- CONTRAST, map keys: spec:fn-31#func-same-key (op:same-key): strings by
  "fn:codepoint-equal($k1, $k2)"; numbers "when converted to decimal
  numbers with no rounding or loss of precision are mathematically equal"
  (NaN the same key as NaN); temporals "Both $k1 and $k2 have a timezone /
  Neither $k1 nor $k2 has a timezone" and "fn:deep-equal($k1, $k2)" — "this
  comparison has no dependency on the implicit timezone". 4.0:
  spec:fn-40#func-atomic-equal, "The function replaces the internal
  op:same-key function in 3.1", binaries "now mutually comparable".
- CONTRAST, XSD identity constraints (xs:unique, xs:key, xs:keyref):
  XSD 1.1 Part 1, change list: "Enumerations, value constraints, and
  identity constraints now accept either equal or identical values as the
  same." — value-space equality per primitive type, never across them.
- CONTRAST, SPARQL DISTINCT: RDF term equality (sparql-query, solution
  modifiers) — terms, not XDM values; "01"^^xsd:integer and
  "1"^^xsd:integer are different terms. A different judgment; recorded,
  not reddened.

## Domain + closure argument

The value domain is the closed set of XDM atomic types: the 19 primitive
types (string, boolean, decimal, float, double, duration, dateTime, time,
date, gYearMonth, gYear, gMonthDay, gDay, gMonth, hexBinary, base64Binary,
anyURI, QName, NOTATION) plus xs:untypedAtomic; every other atomic type is
a restriction of one of these and compares as its primitive (xs:integer as
xs:decimal; xs:dayTimeDuration and xs:yearMonthDuration as xs:duration).
A PAIR's verdict depends only on (primitive of A, primitive of B, the
two values, the collation, the implicit timezone, the language version).
That is a finite lattice of pair CLASSES:

- same-primitive pairs: one class per primitive (20), refined where the
  rule has a boundary inside the type (numeric: NaN, ±INF, ±0, the
  decimal/double/float precision rungs and the overflow edge; temporal:
  with/without timezone x equal instant/different instant; string:
  collation-equal but codepoint-unequal);
- cross-primitive pairs that the rule JOINS: numeric x numeric;
  string x anyURI x untypedAtomic; duration subtypes; under 4.0 only,
  hexBinary x base64Binary;
- every other cross-primitive pair, which every version declares
  unequal (incomparable) — one representative class per "near" pairing
  the code could plausibly confuse (untypedAtomic('1') x 1; boolean x
  string 'true'/'TRUE'; date x dateTime; gYear x gYearMonth;
  yearMonthDuration x dayTimeDuration of different magnitude; QName x
  string).

NOTATION has no constructor without a schema and is left UNPROBED (said
here, not passed). Closed because the type set is closed and the rule's
inputs are enumerated; collations are one axis with two points that
matter (codepoint vs a supported case-blind collation), the implicit
timezone one axis with two (the engine's, and a value's own differing).

## Edges

Enumerated from the call graph (tools/code-graph.lisp, `cg:callers`, in
the pinned warm image of the `m5-dst` worktree at b991c9f9b) from the judgment's owners
outward: CK:NUMERIC-EQUAL-P, XPATH-VALUES-EQUAL(-FOR-DISTINCT),
MAP-DISTINCT-VALUE-CLASSES, DISTINCT-VALUE-MEETING-KEYS,
XPATH-DEEP-EQUAL-DISPATCH, XPATH-SPECIAL-EQ, GROUPING-KEY-BUCKETS,
KEY-TO-HASH-KEY, KEY-VALUE-HASH-KEYS, SAME-MAP-KEY-P, MAP:SAME-KEY-P.
Surfaces, not functions: one row per way a pair arrives.

| edge | surface | regime | preprocess | refusal | observes | separator |
|---|---|---|---|---|---|---|
| E1 distinct-values (<=8 classes) | `fn:distinct-values` | 3.1 deep-equal / 4.0 contextual | atomize; collation bound | none (incomparable = distinct) | count | — |
| E2 distinct-values (>8 classes) | same, past MAP-DISTINCT-VALUE-CLASSES' alist | same, plus DISTINCT-VALUE-MEETING-KEYS as a partition | keys | none | count | 9 filler classes |
| E3 duplicate-values (4.0) | `fn:duplicate-values` | contextual | shares E1/E2's walk | none | count | — |
| E4 all-equal / all-different (4.0) | `fn:all-equal`, `fn:all-different` | contextual (defined by count(distinct-values)) | — | none | boolean | — |
| E5 index-of | `fn:index-of` | 3.1 eq (NaN ne NaN) / 4.0 contextual | collation bound | none | count | — |
| E6 array:index-of (4.0) | `array:index-of` | contextual | — | none | count | — |
| E7 deep-equal | `fn:deep-equal` | 3.1 eq-or-both-NaN / 4.0 compare=0 | — | none | boolean | — |
| E8 XQuery group by | `group by $k := ...` | deep-equal (3.1 / 4.0) | atomize | none | group count | — |
| E9 XQuery switch | `switch (A) case B` | deep-equal | atomize | none | branch | — |
| E10 xsl:for-each-group group-by | XSLT | 3.0 deep-equal / 4.0 contextual | untypedAtomic cast to string | none | group count | — |
| E11 xsl:for-each-group group-adjacent | XSLT | same as E10 | same | none | group count | adjacency |
| E12 xsl:key + fn:key | XSLT | 3.0 eq (fn:key text) / 4.0 own rule (strings by collation, else atomic-equal) | node atomized | none | nodes found | — |
| E13 4.0 subsequence functions | `fn:starts-with-subsequence` etc. | default compare = deep-equal | — | none | boolean | — |
| C1 map keys (map:contains, map:get) | `map{A:..}` lookup | op:same-key / atomic-equal | — | — | boolean | CONTRAST |
| C2 map keys inside deep-equal | `deep-equal(map{A:1}, map{B:1})` | op:same-key / atomic-equal | — | — | boolean | CONTRAST |
| C3 XSD identity constraints | validation | XSD equal-or-identical | — | invalid | report | CONTRAST |
| C4 SPARQL DISTINCT | SPARQL | RDF term equality | — | — | rows | CONTRAST |
| R eq | `A eq B` | B.2 | — | XPTY0004 | boolean | REFERENCE, not a door |

## Cell sources (mined, not invented)

1. The QT3/QT4 corpus's cases for the doors: fn/distinct-values.xml
   (cbcl-distinct-values-002b under XQ30+, -002c under XQ40+, the mixed
   type pile whose expected string IS the class partition of 38 values),
   fn/duplicate-values.xml, fn/all-equal.xml, fn/all-different.xml,
   fn/index-of.xml, fn/deep-equal.xml, prod/GroupByClause (same-key-*).
2. The spec's own examples: F&O 3.1 §14.2.1's non-transitivity triple
   (xs:float('1.0'), xs:decimal('1.0000000000100000000001'),
   xs:double('1.00000000001')); F&O 4.0 fn:compare's examples
   (compare(1.1, 1.1e0) = -1, compare(xs:time('12:00:00Z'),
   xs:time('13:00:00+01:00')) = 0, compare(xs:hexBinary(''),
   xs:base64Binary('')) = 0, the QName prefix example); fn:atomic-equal's
   examples (the CONTRAST doors).
3. The grammar/boundary forms: ±0, NaN of both types, ±INF of both types,
   2^53+1 against its double, 0.1 at the three precisions, the overflow
   edge 10^39 vs xs:float INF (`internal record of 2026-12-15`'s).
4. Author additions on top, each a near-miss on an axis the rule does not
   name: xs:boolean true x xs:string 'TRUE' and 'true'; hexBinary 'ff' x
   'FF'; untypedAtomic('1') x 1; 'a' x 'A' under the case-blind
   collation; date x dateTime of the same day.

## Oracles, per edge, with warrant

- The derived expectation (from the quotes above, computed by
  internal record docs/investigations/`internal record of 2026-12-18`/instruments/expect.py, which does NOT
  call the engine) is the column every cell is scored against.
- Saxon-HE 13 (Java, tools/saxon-java.lisp — the existing probe arm) as
  the reference implementation for 3.1 XQuery and XSLT 3.0 cells; its
  4.0 answers are recorded, not trusted as 4.0 arbitration (its 4.0 is
  partial and versioned differently).
- The QT3/QT4 expected results for the mined cases (gated corpus).
- Never blended: a cell's warrant is named in the table.

## Kill floor

`internal record of 2026-12-15`'s overflow edge: before 033874cff, `count(distinct-values(
(xs:float('INF'), 10^39)))` was 2 under 3.1 while B.1 makes them equal.
Rediscovered statically by an in-image falsification (tools/falsify.lisp):
NUMERIC-EQUAL-P answering from unwrapped operands must turn the overflow
cells red at the distinct-values, index-of, deep-equal and group-by doors,
and the shipped code must answer them green.

## Ledgers to check first

`*qt3-known-*-skips*`, `*known-divergences*` (test/), test/case-register
rows for fn/distinct-values, fn/duplicate-values, fn/all-equal,
fn/all-different, fn/index-of, fn/deep-equal and the xsl:key /
for-each-group XSLT30TS sets; docs/where-the-specifications-leave-a-choice.md;
`internal record of 2026-11-25`'s recorded CL cells (F3: "CL IS RIGHT ON EVERY CELL", 78 answers).

## Expected friction (optional but honest)

- XSLT 3.0 says two different things about fn:key and NaN (§20.2.1's
  deep-equal, §20.2.2's eq); the engine follows §20.2.2 (key-070). That is
  a spec divergence to RECORD, not a door to converge.
- XSLT 4.0 fn:key is deliberately atomic-equal off the string axis; it is
  NOT a door of contextual equality under 4.0, and must not be converged
  onto it.
- XPATH-VALUE-COMPARE sits at its complexity ceiling (40, `internal record of 2026-12-15`);
  the repair must not grow it.
- DISTINCT-VALUE-MEETING-KEYS is only reached past eight classes (`internal record of 2026-12-15`
  finding); every distinct-values cell is run at both sizes (E1 and E2).

## What this target got wrong

Filled at the census's end (`internal record of 2026-12-18` S5) from the measurements. The
assertions above are left as written; this section says where they were
wrong.

1. **The expected repair described the build as it already was.** The
   brief and H8 predicted "one shared predicate beside
   CK:NUMERIC-EQUAL-P that the equality doors call". Measured: all
   thirteen judgment doors (E1-E11, E13, under both versions; 1611 cells)
   already agree with the declaration and with each other, and the kill
   floor shows eight of them route through `internal record of 2026-12-15`'s owner. A new
   predicate would have been a fifth copy. The two reds were near-copies
   OUTSIDE the meet, each with an existing owner the spec names
   (GROUPING-KEY-BUCKETS for fn:key 3.0, MAP:SAME-KEY-P for the map keys
   inside deep-equal). The repair deleted code.
2. **"Map keys stay op:same-key" hid that map keys have TWO doors.** C1
   (map:contains, MAP:SAME-KEY-P) was right on every cell; C2 (map keys
   inside fn:deep-equal, FN::SAME-MAP-KEY-P, a hand-rolled dispatch) was
   wrong on 8. The target named C2 as a contrast door, not as a place a
   defect could live.
3. **XSLT 4.0 is chosen by the PROCESSOR level, not version="4.0".** The
   E10-E12 regimes say "4.0" as though the stylesheet's version chose it.
   At the default XSLT 3.0 level a version="4.0" stylesheet runs forwards
   compatibly under 3.1 (`decision of 2026-11-29`); the first engine run misread 36
   cells for want of binding the level.
4. **Saxon-HE is not one reference for this judgment.** The oracle section
   treats it as the 3.1 arbiter. It agrees with the declaration on 801 of
   831; the other 30 are Saxon against its own fn:deep-equal (finding F6:
   distinct-values, group by and for-each-group each draw the numeric and
   binary lines differently from its deep-equal). It refuses XQuery 4.0
   and runs a version="4.0" stylesheet as 3.0, so the 1281 4.0 cells are
   warranted by the spec text alone.
5. **C3 and C4 in the edge table were enumerated and NOT probed.** XSD
   identity constraints (equal-or-identical) and SPARQL DISTINCT (RDF term
   equality) have no cells; they are unarbitrated, not clean. The census's
   own "C3" is fn:atomic-equal (4.0), probed beside map:contains.
   fn:highest/fn:lowest and the other 4.0 subsequence functions beyond
   starts-with-subsequence were not probed either, and the domain had no
   xs:NOTATION value.
6. **The expectation script is instruments/cells.py**, not expect.py; the
   value list also grew two mined near-misses for fn:key ('FALSE' and the
   printed form of xs:hexBinary('ff')), derived from the mechanism H3
   named, not invented.
7. **fn:key under 3.0 is not reached through CK:NUMERIC-EQUAL-P.** The kill
   floor (unwrapped NUMERIC-EQUAL-P) leaves E12 green: fn:key keys numbers
   through CK:COMPARE-OPERANDS directly. Both agree on every numeric cell,
   so this is recorded, not converged.

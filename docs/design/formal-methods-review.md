<!-- made: ai-drafted -->
<!-- audience: contributor -->
# Lean and ACL2 for this engine: where they would help, and in what order

A review, written 2026-12-15 at the 0.2.0 release commit. It measures the
conformance gap that remains, judges which parts of it a machine-checked
model could help with, ranks the candidate targets, weighs the two pilots
run so far, and says what small infrastructure would make the work
repeatable. Nothing in the engine was changed.

**The claim a model can make here** is the one the Lean pilot settled on:
the theorems are proved for the model, and the Lisp is tested against the
model. Nothing below would make the engine "proved".

## The short answer

1. **Formal models are not the route to full compliance.** Of the 492
   W3C cases the engine fails today, about 186 are missing or partial
   features, 76 are disputes between a suite and the text or the tracked
   draft, and 136 are bugs the suites already point at. A prover does
   nothing for those that reading the case does not do faster.
2. **They are worth having where the suites are thin and the rule is
   arithmetic or a small type algebra.** The evidence is a probe made for
   this review: about 70 corner queries, written from the laws a model
   would state, found in a few minutes that the engine answers
   `xs:date('-0001-01-01') eq xs:date('0000-01-01')` with *true*. No W3C
   case fails for it.
3. **Top pick for the single-rule trial: where a date or time sits on the
   timeline** (the leap rule, the year numbering, day counts, differences
   and sums), modelled in ACL2 from XSD 1.1's own function definitions.
4. **Second: when two atomic values are the same key or the same group**,
   as the continuation of the ACL2 pilot. **Third: function coercion**, as
   the continuation of the Lean pilot, where the tool is an arbiter of
   readings, not a bug finder.
5. **Not worth it:** streaming, serialization, regular expressions, the
   finite tables the project already derives from the specifications, and
   any model of a feature that is simply not built yet.

## 1. The remaining gap, by mechanism

### The counts

The case register (`test/case-register.sexp`) holds every corpus outcome
that is not a plain pass. Read with:

```
sbcl --noinform --non-interactive --eval '
(let* ((reg (with-open-file (s "test/case-register.sexp") (read s)))
       (h (make-hash-table :test (quote equal))))
  (dolist (r (getf reg :rows)) (incf (gethash (fifth r) h 0)))
  (maphash (lambda (k v) (format t "~a ~a~%" k v)) h))'
```

it gives 9,305 rows: 7,835 skipped, 846 pass (pinned), 573 fail,
21 unstable, 20 error, 7 not-run, 3 excluded. Counting each failing,
unstable or erroring case once per corpus (a case in both the XSLT 3.0 and
4.0 corpora counts in each) gives **612**: 492 in the four W3C XPath-family
corpora and 120 in the other vocabularies (SPARQL 113, XForms 3, SCXML 2,
Schematron 2).

The skipped rows are not the gap. `docs/compatibility-matrix.md` accounts
for them: optional features not claimed (Full Text, the Static Typing
Feature), cases written for another version or another processor, and
harness choices.

### The mechanisms

The register records how a case fails (the code raised, or a digest of the
wrong answer), not why. The grouping below is this review's, made by rule
from the set a case is in and the code the engine raises, then checked by
reading about twenty cases. The classifier is in the appendix. It is a
grouping by signal, not a diagnosis of each case.

| mechanism | cases | QT3 | QT4 | XSLT 3.0 | XSLT 4.0 |
|---|---:|---:|---:|---:|---:|
| **Missing or partial feature** | **186** | | | | |
| XQuery Update (the `upd/` sets) | 83 | | 83 | | |
| EXPath Binary and File modules | 44 | | 44 | | |
| a 4.0 function that does not resolve (XPST0017; invisible XML, `fn:location`, and others) | 39 | | 27 | | 12 |
| 4.0 syntax the parsers refuse (XPST0003, XTSE0010) | 20 | | 10 | | 10 |
| **Dispute** | **76** | | | | |
| the engine follows the text against the suite (the 35 cases listed in `docs/conformance-beyond-the-w3c-suites.md`) | 42 | | | 7 | 35 |
| the XSLT 4.0 corpus against the tracked draft (`xsl:record`, record syntax, array members, document validation) | 34 | | | | 34 |
| **Type or coercion judgment** (XPTY0004, XTTE0780, XTTE0590, XTTE1020, FOCA0002, XPST0051, FOTY0013 raised where the case expects a value or another code) | **40** | | 20 | 1 | 19 |
| **Value of arithmetic, formatting, collation or regex** (`format-date`, `format-number`, `xsl:number`, regex classes, `order by` under a collation) | **11** | | 3 | 4 | 4 |
| **Host or resource** (FODC0002, FODC0008, FODC0014, FODC0016, FOQM0002: a resource the run does not reach) | **13** | | 10 | 1 | 2 |
| **Version band** (XSLT 1.0-behaviour cases; XQuery 1.0 module cases whose outcome is unstable) | **30** | 18 | | 12 | |
| **A wrong answer or another error, cause not classified** | **136** | 3 | 63 | 10 | 60 |
| | **492** | 21 | 260 | 35 | 176 |

Three things stand out.

- **Most of the gap is features.** XQuery Update alone is one failing case
  in six. A model of a feature that is not built tells you nothing the
  specification does not.
- **The disputes are mostly about which document is current**, not about
  logic. Thirty-four cases wait on the XSLT 4.0 corpus and the draft
  agreeing; a prover cannot hurry that. Only a handful are disputes of
  *reading*, where two quoted sentences pull apart.
- **The arithmetic bucket is tiny: 11 cases.** That is the honest measure
  of how little the W3C suites say about arithmetic corners, not of how
  correct the corners are. See the probe below.

### What the suites do not see: a probe

To test whether the thin places hide anything, about 70 queries were written
from laws a model would state (two different canonical values are not
equal; `a + (b - a) = b`; equality used for keys is transitive) and run
through the engine's XQuery entry point in a development image built from
the same commit. They are leads, not gated findings: nothing was run cold.

**Calendar: one real inconsistency.** XSD 1.1 says:

> A value of zero in the ·year· property represents the year 1 BCE; a value of −1 represents the year 2 BCE, −2 is 3 BCE, etc.
>
> — XSD 1.1 Part 2, The Seven-property Model

The engine reads years both ways at once:

| query | engine | under XSD 1.1 |
|---|---|---|
| `xs:date('-0001-01-01') eq xs:date('0000-01-01')` | true | false |
| `xs:date('-0001-12-31') lt xs:date('0000-01-01')` | false | true |
| `xs:date('0000-01-01') - xs:date('-0001-01-01')` | PT0S | P365D |
| `xs:date('0001-01-01') - xs:date('-0001-01-01')` | P366D | P731D |
| `xs:date('-0001-01-01') + (xs:date('0001-01-01') - xs:date('-0001-01-01'))` | 0000-01-02 | 0001-01-01 |
| `xs:date('-0004-02-29')` | accepted | accepted (a leap year) |
| `xs:date('-0004-03-01') - xs:date('-0004-02-28')` | P1D | P2D |
| `map { xs:date('0000-01-01'): 1, xs:date('-0001-01-01'): 2 }` | XQDY0137, duplicate key | a map of two entries |

The cause is visible in the source. The lexical space, `date + duration`
and `format-date` read the year as XSD 1.1 does (year 0000 exists, and the
five copies of the leap rule take the year as written). Placing a value on
the timeline goes through `ASTRONOMICAL-YEAR` in `src/datetime/types.lisp`,
which adds one to every negative year, the XSD 1.0 reading in which −0001
is 1 BCE. Comparison, subtraction, map keys and grouping keys all read the
timeline. So every date before year 1 is a year out for those operations,
and years 0000 and −0001 are one year. Either numbering could be chosen;
the engine holding both is the defect. The W3C suites did not find it:
QT4 has a negative-year literal in 70 of its 50,506 cases, and none of
them pairs the two paths.

**Keys: two leads that agree with what the ACL2 pilot predicted.**

- `xs:decimal` 10^309 `eq xs:double('INF')` is true, while
  `distinct-values` of the same two values returns both.
- `count(distinct-values((xs:float('0.1'), 0.1, xs:double('0.1'))))` is 2,
  and 1 when the decimal comes first. F&O 3.1 allows an
  order-dependent answer here. F&O 4.0 does not: "values of different
  numeric types are converted to unlimited-precision decimals for
  comparison purposes" (F&O 4.0, `fn:distinct-values`), which makes the
  answer 3. Which version the probe's entry point ran under was not
  established, so this is a question for the census, not a finding.

**Everything else probed was right**: double and float parsing at the
overflow and subnormal boundaries, double-to-string, `round` and
`round-half-to-even` at halves and negative zero, `idiv` and `mod` signs,
month-end clamping, `24:00:00`, duration scaling, ISO week of year.

The lesson is about method as much as tools. The calendar defect was found
by *stating laws and probing corners*, which needs no prover. What a model
adds is the answer key for every cell and the assurance that the laws
themselves are consistent.

## 2. Would a formal model help, mechanism by mechanism?

| mechanism | does a model help? | tool |
|---|---|---|
| Missing or partial feature (186) | No. Build the feature; the suites already hold the expected answers. | neither |
| Suite against text (42) | Rarely. These are decided by reading one passage; the project's "where the specifications leave a choice" page already does it. A model helps only when two readings each have quoted support *and* the suite's own consistency is in doubt. | Lean, a few cases |
| Corpus against draft (34) | No. The answer is which draft the corpus was written for. | neither |
| Type or coercion judgment (40) | Yes, as an arbiter. About ten of the forty are function-coercion cases the Lean pilot has already modelled; the rest are mostly 4.0 features in motion (array members as JNodes, `xsl:merge` and `xsl:mode` typing), where the model would chase the draft. | Lean |
| Arithmetic, formatting, collation, regex values (11) | Yes for calendar and number arithmetic; no for regex and collation tailoring, which are large tables and large engines. | ACL2 |
| Host or resource (13) | No. | neither |
| Version band (30) | No. | neither |
| Unclassified wrong answers (136) | Not until each is diagnosed. Diagnosis is cheaper than modelling. | neither |
| **What no suite case fails for** | **Yes. This is the real territory**: rules with many doors in the code and few cases in the suites. | ACL2 first, Lean second |

Roughly 50 of the 492 booked failures sit where a model could say anything,
and a model would unlock perhaps 10 to 15 of them. The return is in the
last row.

Which tool fits what:

- **ACL2** when the rule is a function you can run: number parsing and
  printing, rounding, calendar arithmetic, key normalisation. The model is
  executable Common Lisp, so it produces expected answers for census cells
  directly, and the RTL library already holds the floating-point theory.
- **Lean** when the rule is a relation over types: subtyping, coercion,
  disjointness, occurrence. Its strength in the pilot was stating several
  *readings* side by side and proving what each one entails.
- **Neither** for streaming (a claim about memory), serialization (a large
  feature with a rich suite), regular expressions and collations (engines
  and tables), and the parsers.

## 3. Candidate targets, ranked

Cost: small is under a day of one worker, medium a few days, large a week
or more, including the census cells and the differential run. Both pilots
came in far under their own predictions, so read these as upper bounds.

### 1. Where a date or time sits on the timeline (top pick)

- **Judgment.** Given a date, time, dateTime or Gregorian value, which
  instant is it, and what are the day counts, sums and differences that
  follow?
- **In the code.** `ASTRONOMICAL-YEAR`, `DAYS-FROM-CIVIL`,
  `CIVIL-FROM-DAYS`, `CIVIL-DAYS` and the `…-TOTAL-SECONDS` family in
  `src/datetime/types.lisp`; `DATETIME-TO-SECONDS-WITH-IMPLICIT-TZ` in
  `src/fn/sequences.lisp`, which comparison, map keys and grouping keys
  read; **five separate copies of the leap rule** (`%DAYS-IN-MONTH` in
  datetime, `DAYS-IN-MONTH` in eval, `DAYS-IN-MONTH*` in fn,
  `%TZ-LEAP-YEAR-P` in eval/tz, `%SC-DAYS-IN-MONTH` in xsd); and
  `%DAY-OF-WEEK`, `%ISO-WEEK`, `%ISO-WEEK-OF-MONTH` in
  `src/fn/format-datetime.lisp`. About fifteen functions in six files.
- **How thin the suites are.** Of QT4's 50,506 cases: 70 hold a
  negative-year literal, 47 a year above 9999; of the 333 `format-date`,
  `format-dateTime` and `format-time` cases, 3 use week-of-month and 2 of
  235 use week-of-year. Fifteen XSLT 3.0 cases on year values are skipped
  as another processor's implementation-defined choice.
- **Disputes.** Year zero: XSD 1.0 has none, XSD 1.1 has. The engine
  implements XSD 1.1 and already fails `format-date-en-029` on purpose for
  it. One booked failure, `format-date-011`, is the ISO week-of-month rule.
- **Tool.** ACL2.
- **Cost.** Small to medium. A scratch run made for this review (outside
  the repository) transliterated the two day-count functions into ACL2 in
  twenty lines; the 400-year periodicity of the forward function proved
  automatically in 3.4 seconds. Two further checks did not finish as
  first written: the same theorem for the inverse was still searching
  after eight minutes and will need hand-stated lemmas about `floor`, and
  a check of all 146,097 days of one cycle by execution was stopped after
  six minutes, so it needs guard-verified definitions to run at speed.
  Neither is a surprise; both are the ordinary work of an ACL2 proof.
  Durations and timezones add definitions, not hard proofs.
- **Payoff.** One defect class is already in hand (the table above), and
  it touches comparison, subtraction, map keys and grouping. Likely more
  at the same boundary. One booked case; the year-numbering question
  settled once, in one place.
- **Risk of restating the code.** Low. The specification side is not the
  engine's algorithm: XSD 1.1 Part 2 Appendix E gives its own function
  definitions (E.3.3 "Adding durations to dateTimes", E.3.4 "Time on
  timeline") written as a count of years plus a sum of month lengths,
  while the engine uses a closed-form calculation over 400-year eras. Proving the two equal is a real theorem,
  and the laws (`civil ∘ days` is the identity, the next day follows the
  month lengths, `a + (b − a) = b`, order is total on distinct values) do
  not mention the code at all.

### 2. When two atomic values are the same key or the same group

- **Judgment.** Are two atomic values one map key, one distinct value, one
  group?
- **In the code.** At least ten functions in five files answer it:
  `CANONICAL-KEY` and `SAME-KEY-P` (map), `SAME-MAP-KEY-P`,
  `GROUPING-KEY-BUCKETS`, `GROUPING-KEYS-EQUIVALENT-P` and
  `%DISTINCT-KEY-MIX` (fn), `atomic-equal` (map, 4.0),
  `GROUP-KEY-BUCKETS` and `GROUP-KEYS-MATCH-P` (xquery),
  `GROUPING-KEYS-SAME-P` and `GROUPING-KEYS-DEEP-EQUAL-P` (xslt). The
  source comments record that this has been a fourth hand-written equality
  before, and that two of the doors were once found disagreeing.
- **Two relations, not one.** Map keys owe a transitive relation ("if A is
  the same key as B, and B is the same key as C, then A is the same key as
  C", F&O 3.1 `op:same-key`). Grouping in 3.1 owes `deep-equal`, which is
  not transitive across float, double and decimal. F&O 4.0 moves
  `distinct-values` to the transitive rule. Which door owes which relation
  under which version is the first thing the census must write down.
- **How thin the suites are.** In QT4's `distinct-values`, `atomic-equal`,
  `index-of`, `deep-equal`, `group by` and map sets, 26 of 1,215 cases
  mention an infinity or a value near the double range, and 25 of 624 mix
  `xs:float` with double or decimal.
- **Tool.** ACL2; the pilot's rounding theorems are the foundation.
- **Cost.** Medium. Numbers are cheap once rounding is proved; dates
  inherit target 1; strings under a collation should be left abstract.
- **Payoff.** Two leads already (above). A single normal form that every
  door can be tested against, across the Lisp engine and the ports.
- **Risk of restating.** Low for the laws (equivalence, a hash that agrees
  with equality, every equal pair sharing a bucket); medium for the normal
  form itself, which would be the code's own idea written twice.
- **Why it is not the top pick.** The ACL2 pilot has this property on its
  list. Let it report first; this target is then its second step, not a
  separate trial.

### 3. Function coercion and "substantively disjoint"

- **Judgment.** Does a function item supplied where a function type is
  required get wrapped, or refused?
- **In the code.** `COERCE-FUNCTION-ITEM`, `FUNCTION-COERCION-APPLIES-P`,
  `REFUSE-SUBSTANTIVELY-DISJOINT-COERCION` and
  `SEQUENCE-TYPES-SUBSTANTIVELY-DISJOINT-P` in `src/eval/eval.lisp`; the
  XSLT `as=` doors in `src/xslt/instructions.lisp`.
- **Suites.** Not thin, but contradictory: the Lean pilot proved that two
  QT4 cases cannot both be satisfied by any rule that keeps the refusal
  step. Booked failures in this judgment: `every-37`, `some-37`,
  `fn-filter-405`, `hof-919a`, `DynamicFunctionCall-140`,
  `fn-replace-117`, `fn-replace-270`, `fn-regex-032`,
  `fo-test-fn-replace-011`.
- **Tool.** Lean, extending the model that exists.
- **Cost.** Small.
- **Payoff.** No bugs expected: the engine follows the letter on purpose.
  The lower-arity half has since been decided (accepted, with the literal
  refusal kept as the strict reading), which is the pilot's result put to
  use; those cases are still booked at this commit. What remains is the
  same-arity contradiction: a precise report for the specification's
  editors, and the handful of cases that follow their answer.
- **Risk of restating.** Low; the model states readings, not the code.

### 4. The item-type subtype relation of XPath 4.0

- **Judgment.** Is item type A a subtype of item type B (records, choice
  types, enumerations, function, map and array types, JNode types)?
- **In the code.** `ITEM-TYPE-SUBTYPE-P` and about seventeen helper
  predicates in `src/eval/eval.lisp`, `SEQUENCE-TYPE-SUBTYPE-P`,
  `FUNCTION-TEST-SUBTYPE-P`, and four separate atomic-type tables
  (`src/atomic-types`, `src/types/registry.lisp`,
  `src/types/subtype-table.lisp`, `src/xsd/model.lisp`).
- **Suites.** QT4 mentions record types in 130 cases, choice types in 93,
  enumerations in 89. Pairs that mix the new kinds are rare.
- **Tool.** Lean.
- **Cost.** Medium to large: the type grammar is big, and the 4.0 draft
  still moves, so the model has a maintenance cost the others do not.
- **Payoff.** Laws the code can be tested against without trusting it:
  reflexive, transitive, and sound for matching (a value that matches A
  matches every supertype of A). Rule lists written as bullets are where
  transitivity usually breaks. Expect a handful of findings, some of them
  in the draft, not the engine.
- **Risk of restating.** Medium. The rules transliterate the
  specification's list; the value is in the laws and in the differential
  over generated type pairs.

### 5. Strings to doubles and back

- **Judgment.** Which double or float does a lexical form denote, and
  which string does a double print as?
- **In the code.** `PARSE-XNUM-DOUBLE`, `PARSE-XNUM-FLOAT`,
  `DECIMAL-TO-FLOAT`, `RATIONAL-TO-FLOAT`, `%SHORTEST-FLOAT-DIGITS`,
  `%FLOAT-DECIMAL-STRING`, `XNUM-TO-STRING` in `src/xnum/xnum.lisp`.
- **Suites.** QT4's `xs/double` and `xs/float` sets hold 37 cases; the
  cast sets add more, few at the boundaries.
- **Tool.** ACL2, on the pilot's theorem.
- **Cost.** Medium for parsing and for the round trip
  (`parse(print(x)) = x`); large for "the printed form is the shortest".
  Prove the round trip and test shortness.
- **Payoff.** Low in bugs: every boundary probed for this review was
  right. The value is locking the behaviour for the Rust and Swift ports.
- **Risk of restating.** Low for the round trip, high for a
  digit-generation model.

### 6. The rounding family

- **Judgment.** `round`, `round-half-to-even`, the 4.0 rounding modes, and
  the rounding inside duration multiplication and division.
- **In the code.** `src/typed-math/arithmetic.lisp`, `XNUM-ROUND`,
  `ROUND-MONTHS-HALF-TOWARD-POSITIVE-INFINITY`,
  `DURATION-DIVIDE-BY-NUMBER`, `DURATION-MULTIPLY`.
- **Suites.** `fn/round` has 381 cases; 3 were found passing a rounding
  mode as a third argument.
- **Tool.** ACL2. **Cost.** Small. **Payoff.** Modest; the probes were
  clean. **Risk of restating.** Low: the RTL library defines the modes
  independently.

### 7. The rest of the typing kernel's lattice

- **Judgment.** Join and meet of sequence types, on top of the occurrence
  algebra the Lean pilot proved.
- **In the code.** `src/typing-kernel/lattice.lisp` and
  `sequence-type.lisp`, under 300 lines.
- **Tool.** Lean. **Cost.** Small. **Payoff.** Low while the Static
  Typing Feature is not claimed; it becomes worth doing the day the kernel
  decides anything a user can see.

### 8. Number and date pictures

- **Judgment.** What `format-number`, `format-integer` and the numbering
  part of `format-date` print for a picture.
- **Suites.** Three booked failures (`format-number-071`, `number-0807`,
  `number-4801`).
- **Tool.** ACL2, executable only. **Cost.** Large. **Risk of
  restating.** High: the rule is a long procedure and a model would be the
  procedure again. Listed last on purpose; diagnose the three cases
  instead.

### The pick for the single-rule trial

**Target 1, the timeline.** It is the one candidate that meets every term
of the trial: the suites are measurably thin; the specification supplies
an algorithm that is not the engine's, so the model cannot merely restate
the code; ACL2 can run the model to fill in every census cell; the rule
has about fifteen sites in six files; a real defect is already known, so
the trial cannot come back empty for lack of anything to find; and the
ACL2 pilot is not already doing it. Measure it as the trial asks: defects
found that no W3C case fails for, against hours spent, with the probe
table above as the baseline a model must beat.

## 4. The pilots so far

**The Lean pilot, first part: the occurrence algebra.** About 560 lines of
Lean (a 174-line model, 34 theorems, no `sorry`), a seeded generator and a
differential run of 12,740 cases with byte-identical output; a planted
fault in the Lisp made 10,679 lines differ. Seventeen minutes against a
prediction of under six hours. It found no bug reachable in the engine. It
found one law that is false for an ill-formed interval the constructor
does not refuse, one unreachable clause, and one law the Lisp's own
bounded check omits. Worth what it cost; it would not have been worth six
hours.

**The Lean pilot, second part: competing readings.** About 690 lines of
Lean stating four readings of the function-coercion rule and 27 checks;
77 cases run through both sides. Twenty-four minutes against under four
hours. It proved the QT4 suite cannot be satisfied on same-arity coercion
by any rule that keeps the refusal step, and showed that the lower-arity
cases are satisfied by a reading the project's earlier answer had not
considered. This is the stronger result of the two: a proved statement
about a suite is something neither the census method nor a test run can
produce. Its limit, in its own words: the transcription of tests and text
into the model is checked by a person, not by Lean.

**The ACL2 pilot, as committed so far.** A 91-line transliteration of the
engine's rational-to-float rounding and a 645-line book proving it equal
to the RTL library's round-to-nearest-even for both formats, exact where
exact, monotone, infinite exactly at overflow; no `skip-proofs`. About
thirty minutes to that point. The proof book is seven times the model.
The differential test, the grouping-key property and its predicted
disagreement at the top of the double range are still to come, and no
finding is recorded yet. So far it has shown that the tool and the
floating-point library work here and that a proof of this kind is cheap.
It has not yet shown a defect, and the function it proved is one the
probes for this review also found correct.

**Read together.** Three models, about seventy minutes, no reachable
engine bug. The one clear win is arbitration. That is a fair warning: a
model aimed at code that is already careful and already well tested
confirms it. The targets above are ranked by where the code has many doors
and the suites few cases, which is not where the pilots were aimed.

**Where the effort is not worth it.**

- Any feature in the 186: build it.
- Streaming, serialization, regular expressions, collation tailoring, the
  parsers.
- The finite tables the project already derives by stylesheet from the
  specification's own markup (operator result types, the cast matrix).
  They are exhaustively enumerable; a census is the proof.
- Proving more about the occurrence algebra, or proving "shortest digits".
- Modelling 4.0 rules the draft is still changing, except to arbitrate a
  specific dispute.
- A second proof of anything a differential over a few thousand generated
  cases would show as plainly. Prove the model's laws; test the link.

## 5. What would make this repeatable

Recommended, not built. The minimum is three things.

1. **One driver contract.** Each model ships a program that reads a cases
   file, one case per line, and prints one answer per line; the Lisp side
   does the same; the comparison is `cmp`. The Lean pilot already works
   this way. Keep it that plain so the Rust and Swift ports can join the
   same comparison later. One script per model, `formal/differential/NAME.sh`,
   exiting non-zero on any difference.
2. **Corpus generators tied to census cells.** A generator per target,
   seeded, emitting the boundary cells first (for the timeline: the years
   around zero, century and 400-year boundaries, month ends, the timezone
   limits) and random cells after. The cells and the model's answers are
   then exported as conformance-catalogue cases, so the expected answers
   outlive the tool.
3. **A gate hook that needs no prover.** Proving is slow and the tools are
   not on every gate host. So: the model's answers for the generated cells
   are committed as a plain file; a gate suite replays the Lisp against
   that file (seconds, no Lean or ACL2 needed); and a separate by-hand
   script re-proves and regenerates the file where the tools are
   installed, with a guard that fails when the model sources and the
   answers file disagree by digest. Add the planted-fault check both
   pilots used, so a comparison that cannot fail is caught.

Not needed yet: a shared proof library, Mathlib, or continuous
certification. Add them when a third model wants the same lemma.

## Appendix: the classifier

The mechanism table was produced by this script, run from the repository
root with `sbcl --noinform --non-interactive --load`. It reads only the
case register. The list of cases failed on purpose is the one in
`docs/conformance-beyond-the-w3c-suites.md`.

```lisp
(defvar *rows* (getf (with-open-file (s "test/case-register.sexp") (read s)) :rows))
(defvar *on-purpose*
  '("evaluate-042" "error-0600a" "function-40-903" "override-f-020"
    "error-0720a" "error-0720b" "error-0720c" "error-0720d" "sx-gc-eq-016"
    "sx-gc-eq-020" "sx-gc-eq-021" "sx-gc-eq-116" "sx-gc-eq-120" "sx-gc-eq-121"
    "sx-if-213" "error-XPTY0019a" "error-XPTY0020a" "error-XPTY0020b"
    "context-item-911" "analyze-string-085" "base-uri-051a" "base-uri-051b"
    "catalog-004" "catalog-012" "docbook-001" "docbook-002" "evaluate-015"
    "si-fork-814" "sx-MapExpr-007" "character-map-026" "result-document-0304"
    "format-date-en-029" "variable-0120" "function-1018" "match-286"))
(defun pre (p s) (and (>= (length s) (length p)) (string= p s :end2 (length p))))
(defun in (x l) (member x l :test 'equal))
(defun mechanism (r)
  (destructuring-bind (suite corpus set case outcome code &rest more) r
    (declare (ignore outcome more))
    (cond
      ((not (in corpus '("qt3" "qt4" "xslt30" "xslt40"))) :other-vocabulary)
      ((in case *on-purpose*) :text-over-suite)
      ((and (equal corpus "xslt40") (in set '("xsl-record" "record" "document")))
       :corpus-against-draft)
      ((and (equal corpus "xslt40")
            (in case '("array-013" "array-015" "array-020" "array-022")))
       :corpus-against-draft)
      ((equal suite "qt3-applicability-pins") :version-band)
      ((pre "upd/" set) :xquery-update)
      ((or (pre "bin/" set) (pre "file/" set)) :expath-module)
      ((or (search "invisible-xml" case) (search "fn-location" case)
           (equal set "fn/location.xml") (equal code "XPST0017"))
       :missing-function)
      ((in code '("XPST0003" "XTSE0010" "XPST0081" "XPST0021")) :missing-syntax)
      ((in code '("FODC0016" "FODC0002" "FODC0014" "FODC0008" "FOQM0002"))
       :host-or-resource)
      ((in code '("XPTY0004" "XTTE0780" "XTTE0590" "XTTE0505" "XTTE1020"
                  "FOCA0002" "XPST0051" "FOTY0013" "XTTE4060"))
       :type-or-coercion)
      ((in set '("fn/format-date.xml" "format-number" "number" "regex-classes"
                 "regex-syntax-xslt20" "fn/matches.xml" "prod/OrderByClause.xml"
                 "format-date-en"))
       :value)
      ((equal suite "xslt30-10-band") :version-band)
      (t :unclassified))))
(let ((seen (make-hash-table :test 'equal)) (tally (make-hash-table :test 'equal)))
  (dolist (r *rows*)
    (when (in (fifth r) '("fail" "unstable" "error"))
      (let ((k (list (second r) (third r) (fourth r))))
        (unless (gethash k seen)
          (setf (gethash k seen) t)
          (incf (gethash (list (mechanism r) (second r)) tally 0))))))
  (maphash (lambda (k v) (format t "~a ~a ~a~%" (first k) (second k) v)) tally))
```

The suite counts in section 3 come from counting `test-case` elements of
the QT4 corpus whose text matches a pattern (a negative-year literal is
`['"(]-[0-9]{4,}-[0-9]{2}-[0-9]{2}`, and so on); they are counts of
mentions, an upper bound on the cases that exercise the judgment.

# Census target: the temporal lexical spaces

The FORG0001 residue, scoped 2026-08-27 from the frontier survey:
of 96 undeclared missing-refusal FORG0001 failures, 85 are named
`K-SeqExprCast`/`K2-SeqExprCast` cases and **84 of the 85 matched are
temporal** — time 28 · date 16 · dateTime 9 · g* 29 · durations 2 —
plus 1 base64. Twelve representative leaks probed live on 91d1dea;
both doors (cast and validation) are lenient TOGETHER, so the leaks
sit in the shared /datetime cores and one fix serves both.

## Judgment
Membership of a lexical form in each temporal type's lexical space
(XSD 1.1 Part 2 §3.3.7–3.3.13), decided once per type in the
/datetime parsers, consumed by cast, validation, and the typed reader.

## Spec quotes

**Extracted 2026-08-27 and now verbatim in-file.** They were left as a
pointer ("to be extracted at phase 0") and one of the two sources the
pointer named does not exist in this tree — see *Target defects found
by the first run* below.

F&O 3.0 §19.1.1 (`functions-and-operators-rec30.xml`, via
`tools/spec-prose.lisp`) says only that it DELEGATES:

> The supplied string is mapped to a typed value of the target type as
> defined in [XML Schema Part 2: Datatypes Second Edition]. Whitespace
> normalization is applied as indicated by the whiteSpace facet for the
> datatype. The resulting whitespace-normalized string must be a valid
> lexical form for the datatype.

Note *Second Edition* — XSD **1.0**. The load-bearing sentences are
therefore XSD Part 2's, and they are not in `specs/`.

XSD 1.1 Part 2 §D.2.2, productions [56]–[63]:

- `yearFrag ::= '-'? (([1-9] digit digit digit+)) | ('0' digit digit digit))`
- `monthFrag ::= ('0' [1-9]) | ('1' [0-2])`
- `dayFrag ::= ('0' [1-9]) | ([12] digit) | ('3' [01])`
- `hourFrag ::= ([01] digit) | ('2' [0-3])`
- `minuteFrag ::= [0-5] digit`
- `secondFrag ::= ([0-5] digit) ('.' digit+)?`
- `endOfDayFrag ::= '24:00:00' ('.' '0'+)?`
- `timezoneFrag ::= 'Z' | ('+' | '-') (('0' digit | '1' [0-3]) ':' minuteFrag | '14:00')`

XSD 1.0 SE §3.2.7.1 in prose, on the year: *"a four-or-more digit
optionally negative-signed numeral ...; if more than four digits,
leading zeros are prohibited, and '0000' is prohibited ...; also note
that a plus sign is not permitted"*. §3.2.7.3 on the zone: *"the hour
magnitude limited to at most 14, and the minute magnitude limited to at
most 59, except that if the hour magnitude is 14, the minute value must
be 0"*.

Two corrections to what this target previously asserted from memory:

1. **`endOfDayFrag` allows a fraction of zeros.** The target said
   "`24:00:00` legal ONLY with zero minutes/seconds". The production is
   `'24:00:00' ('.' '0'+)?`, so `24:00:00.000` is IN the space. A cell
   written from the paraphrase would have been wrong.
2. **`PT30.S` is a contradiction inside XSD 1.1, not a simple rule.**
   1.1's `duSecondFrag` admits `unsignedDecimalPtNumeral`, whose
   `fracFrag?` is optional; 1.1's own stated equivalent regex requires
   `\.[0-9]+`. XSD 1.0 SE §3.2.6.1 resolves it — *"at least one digit
   must follow the decimal point if it appears"* — and QT3 `CastAs690`
   independently says the same and rules FORG0001, calling the 1.1
   production a believed spec error.

**Where the spec is silent, do NOT choose.** XSD 1.0 prohibits year
`0000`; 1.1 admits it. The corpus has no case for a bare `"0000"`. The
1.1 form is encoded and the divergence recorded; encoding 1.0 would
ship a strictness with no oracle.

## Domain + closure
Closed per type by the XSD grammar productions — finite alphabets,
fixed widths, bounded ranges. The regime axes beyond whitespace
(already latticed): value-range constraints (tz bounds, 24:00 rule,
day-in-month) — NOT normalisations, so they enter the cell
expectations, not the regime lattice. Phase 0 must say whether the
lattice vocabulary extends or the target only exercises cells; do
not force range rules into the lattice.

## Edges

**Enumerated is not probed.** The first run listed five edges, probed
three, and reported the other two as inheriting the fix through the
shared cores. One of them did not — see *Target defects* item 5. Both
are now doors in the suite.

The regimes above are MEASURED, and they correct the first run's
phase-1 report: with the typed reader at `:trim` and the RDF literal
door at `:raw`, **⋀ρ_e = :raw = ν, so the meet is TIGHT**, not slack,
and `sparql-literal` is the sole raw-delegating edge sitting exactly
at it. Its refusal of `"  1999-05-31  "` is CORRECT (RDF literals are
not whitespace-collapsed), which is why "disagrees with the cast door"
is not by itself a defect on this edge.

Enumerated with `cg:callers` over the eleven `parse-*` cores.
`parse-timezone` is shared by all eight temporal types (8 callers,
confirmed) — a tz fix lands once and everywhere at once, so falsify
per type. It was measured on the first run that dropping `minuteFrag`'s
`[0-5] digit` bound leaves every `hh > 14` case correctly refused while
`+10:60` still passes: **the hour bound and the minute bound are two
rules and a per-type probe is what separates them.**

| edge | surface | regime | preprocess | refusal | observes |
|---|---|---|---|---|---|
| xpath-cast | `xs:T('lex')` / `cast as` | collapse | collapse | FORG0001 | exact |
| xpath-castable | `castable as` | collapse | collapse | false | true/false |
| xsd-validation | validate-value-against-type | collapse | apply-white-space-facet | :lexical-form | exact |
| typed-reader | xt:xpath-read-value | **trim** | trim | falls back to string | **soundness only** |
| sparql-literal | rdf:literal ^^xsd:T | **raw** | **none — AT the meet** | NIL | exact |
| **xsd-facet-bound** | `<xs:minInclusive value="…"/>` | collapse | collapse | **NONE** | lossy |

**`xsd-facet-bound` was missing from this table.**
`parse-temporal-bound-like` (← `facet-order`) is wrapped in
`ignore-errors` and returns NIL, which `facet-order` reads as
*incomparable*, not *invalid*. It therefore makes no membership
judgment — it is a CONSUMER with no refusal, and the starvation risk
runs the other way: a bound that stops parsing silently stops
constraining. Harmless here only because a schema carrying an invalid
facet bound is itself invalid; recorded rather than assumed.

Also recorded: the `parse-xsd-*` wrappers have **no callers**. They are
`*XS-BUILTIN-PARSERS*` table entries, invisible to the call graph — an
empty `cg:callers` result here means "data-driven", not "unused".

▶ `+cast-lexical-tests+` has no date/time/dateTime/g\* entries. Fix in
the CORES; do not add gate entries.

## Cell sources

MINED AT RUN TIME, not transcribed. `test/temporal-lexical-census.lisp`
reads `prod/CastExpr.xml` + `prod/CastableExpr.xml` with the engine's
own XPath every time it runs, so the cells cannot drift from the
corpus, because they ARE the corpus. 233 simple `xs:T("lex")` cases.

**Do not filter by case NAME.** The first run filtered on the
`K*-SeqExprCast` families, which are where the residue was counted —
and the partition falsification then showed the whole
`%parse-fraction` rule was INERT against the suite, because
`xs:duration('PT30.S')` is `CastAs690`. The fix was live, the corpus
knew about it, and the miner was looking the other way. Filter by the
SHAPE you can interpret, never by a naming convention.

Authored cells are allowed ON TOP, and one class is REQUIRED: 208 of
the mined 210 expect an error, so the mined set alone cannot tell a
correct parser from one that refuses everything. `+MUST-ACCEPT+` is
positive-only and brackets each rule from the legal side
(`24:00:00.000` / `24:00:00.001`, `+14:00` / `+14:01`, `--02-29` /
`--02-30`, `PT1.5S` / `PT30.S`).

The existing gap66 temporal cells stay green — the prior pass's floor.

## Oracles

- **Derived**: the spec's own published equivalent regular expression
  per production, transcribed verbatim, PLUS the Day-of-month
  constraint the spec says the regexes do not carry.
- **Gated corpus**: the QT3 `<result>` for each mined case.
- **SaxonC — the reference implementation — for everything BEYOND the
  corpus.** The first two are independent warrants and they agreed
  210/210 on the mined cells. They say nothing about the 139
  beyond-corpus cells (`+MUST-ACCEPT+`, `+BOUNDARY-CELLS+`), where the
  only warrant was this project's own transcription of the spec — one
  voter, and the one most likely to encode the author's model.

Saxon agrees on 130 of those 139. The 9 it does not are one rule and
are DECLARED with their argument in `+SAXON-DECLARED-DIVERGENCES+`, on
a double ratchet. Summary: Saxon accepts a `+14:01` timezone;
`timezoneFrag` does not admit it; and the leg that settles it without
appeal to anyone's spec reading is that **Saxon constructs
`xs:date('1999-12-01+14:01')` and then refuses to adjust to the
timezone it just produced** (*Timezone out of range (-14:00 to
+14:00)*) — its own two doors disagreeing on the rule. Controls
(`+15:00`, `+20:00`, `+99:00`, `+10:60`, `!!garbage!!`) are all
correctly refused, so this is Saxon's behaviour and not a broken
probe.

## Kill floor

**MEASURED on 1a4adb0, cold, engine pinned to a clone: 96 firings over
233 cells — 84 cast leaks + 12 divergences, 0 starvations.** The twelve
representatives this target was scoped from are a subset.

Converse checked: the repaired build is 991/0, every gap66 temporal
cell green, and the T24 rollover intact
(`xs:dateTime('2004-03-31T24:00:00')` → `2004-04-01T00:00:00`).

Falsified BY PARTITION — twelve variants, one per part of the fix, each
on a fresh copy (no restore-mtime hazard) and each verified to have
recompiled. Every part is load-bearing; 88 of the 91 distinct
kill-floor cells are attributable to a named part or a named two-part
combination. The last three (`--1999-12`, `+21:01:50`, `" +11-11-11"`)
are attributable only to the substitution of `parse-int-at` by the
fixed-width unsigned readers as such, whose total effect IS the
kill-floor run.

## Ledgers to check first

*qt3-known-expected-error-skips* rows for op/dateTime-*, fn/*-from-*,
and the FODT0003 cluster (9 entries).

**MEASURED 2026-08-27: none of them moved.** See defect 4 below — the
FODT0003 entries are timezone-*adjacent* but not timezone-*lexical*,
and predicting a ledger interaction is not the same as having one.
Check, then retire; never retire on the prediction.

## Expected friction
- parse-timezone is shared by all eight types: the tz-range fix lands
  once, serves ~12 cells across 4 types — and any mistake lands
  everywhere at once; falsify per-type.
- parse-datetime/parse-time-value will grow: design the extraction
  (a %parse-clock-fields sibling of %parse-duration-fields) BEFORE
  the ratchet forces it.
- date keeps its minimal in-module parser in /xsd with its own
  xsd-date struct — two date representations. This pass touches that
  seam; decide convergence deliberately, do not let it happen as a
  side effect.
- xslt30-ceilings gained 2 cases from the LAST strictness pass;
  expect gated movement in both corpora and attribute every unit.

---

# Target defects found by the first run — 2026-08-27

This target was consumed once. What it got wrong is recorded here
rather than quietly corrected above, because the next target author
needs the failure modes, not just the fixes.

1. **A named source that does not exist.** "Spec quotes ... to be
   extracted at phase 0 from `functions-and-operators-rec30.xml` §18.2
   and the XSD datatype sections." F&O only DELEGATES, and XSD Part 2
   is not in this tree — `spec-prose` reads four documents and none of
   them is it. A target must name sources that can be REACHED, or say
   plainly that they cannot be.

2. **Paraphrased rules that were wrong.** "`24:00:00` legal ONLY with
   zero minutes/seconds" — the production allows a fraction of zeros,
   so `24:00:00.000` is legal. This is exactly why the skill says
   quote and never paraphrase: the paraphrase was close enough to feel
   right and would have produced a wrong cell.

3. **A missing edge, and a refuted framing.** `xsd-facet-bound` was
   absent from the edge table. And "both doors are lenient TOGETHER, so
   one core fix serves both" is true for the seven delegating types and
   FALSE for `xs:date`, whose own /xsd parser was lenient in the OTHER
   direction — accepting `2003-02-29` and a whole `xs:dateTime` as
   dates. The target filed the two date representations under *Expected
   friction*, as a seam to "decide about deliberately". It was not a
   seam; it was a live two-door divergence, and only the census's
   divergence leg could see it.

4. **A ledger prediction that did not materialise.** The 9 FODT0003
   entries were predicted to be converted by a tz-range fix. Measured:
   all five `adjust-*` / `timezone-from-*` / `CombinedErrorCodes` sets
   are bit-identical before and after. Those entries are about the
   *duration argument* to `adjust-*-to-timezone` falling outside
   ±PT14H — a different door from a lexical zone in a literal. Making
   the prediction was cheap and refuting it was cheap; both are fine.
   Retiring the entries on the strength of the prediction would not
   have been.

5. **Two edges listed and never probed.** The target's table carried
   `typed-reader` and a SPARQL edge; the first run enumerated both and
   probed neither, reporting that they "inherit the fix through the
   shared cores". The RDF literal door does. **The typed reader did
   not**: its duration arms took the VALUE from the parser and the
   TYPE from an independent string-shape guess and never checked that
   the two agreed, so an invalid duration came back as a NIL wearing a
   duration's name — twelve cells, live on the build the census had
   just pronounced clean. *Inherits* is the same assumption the
   shared-judgment framing makes, and this method exists because that
   assumption is wrong about half the time. An edge you enumerate, you
   probe — or you write down that it is unarbitrated.

6. **"Saxon is the strongest warrant" was in the target and the first
   run talked itself out of it.** The target ranked SaxonC top. The
   run skipped it, reasoning that the derived and corpus oracles were
   independent and had agreed 210/210 — true, and true only of the
   MINED cells. A corpus is a fixed set; one step past its edge that
   warrant stops, and every author-added cell had exactly one voter.
   Asked afterwards, Saxon disagreed on 9 of 139. Nothing in the
   engine was wrong, which is the point: the run could not have known
   that, and had been reporting those cells as arbitrated when they
   were not. *The oracle you can skip because two others agree is the
   oracle for the cells those two do not cover.*

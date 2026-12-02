# Census target: the numeric and binary lexical spaces

Scoped 2026-08-27 by a two-leg sweep on `bf94aee` (475 corpus-mined
cells over 42 types + 179 designed cells). **The judgment is the same
one `temporal-lexical-spaces.md` closed** — membership of a string in
a type's XSD lexical space — applied to the remainder of the builtin
registry. That target took the temporal slice; this one takes the
numeric, binary and Name-family slice, which is what is left with a
constrained lexical space.

One root cause dominates and it is not a transcription slip:
**`parse-integer`, `digit-char-p` and `alphanumericp` are Unicode-aware
in SBCL; XSD's productions are ASCII-only.** Where a parser was written
by transcribing the production it is clean; where it borrowed a CL
predicate it leaks. The temporal family is clean for exactly this
reason, so the fix shape is already proven in-tree.

## Judgment

Is a whitespace-normalized string a valid lexical form for XSD type T?
Declared once per T by XSD 1.1 Part 2, consumed by the XPath cast,
`castable as`, schema validity assessment, the typed reader, the
SPARQL cast, and the XQueryX literal readers.

## Spec quotes

**F&O 3.0 §18.2, verbatim** (`functions-and-operators-rec30.xml`, via
`tools/spec-prose.lisp`):

> The supplied string is mapped to a typed value of the target type as
> defined in [XML Schema Part 2: Datatypes Second Edition]. Whitespace
> normalization is applied as indicated by the whiteSpace facet for the
> datatype. The resulting whitespace-normalized string must be a valid
> lexical form for the datatype. **The semantics of casting follow the
> rules of XML Schema validation.**

The bolded sentence is load-bearing for the divergence leg: it makes
the cast door and the validation door **the same judgment by
definition**, not two judgments that happen to agree. Any cast/
validation disagreement is therefore a defect on one side, never a
matter of taste — which is what distinguishes this target from the
temporal one, where `sparql-literal`'s disagreement was CORRECT
because RDF literals are not whitespace-collapsed.

**XSD Part 2 IS NOT IN THIS TREE.** `specs/` holds
only the two XSLT and two F&O documents. The temporal target hit this
same hole. The productions below are therefore TRANSCRIBED FROM
OUTSIDE the tree and are a **single voter** — see *Oracles*.

XSD 1.1 Part 2 productions, transcribed with section numbers:

- §3.3.4 `decimalLexicalRep ::= (\+|-)? ([0-9]+ (\.[0-9]*)? | \.[0-9]+)`
- §3.3.5/§3.3.6 `floatRep/doubleRep ::= (\+|-)? ([0-9]+(\.[0-9]*)?|\.[0-9]+) ([Ee](\+|-)?[0-9]+)? | numericalSpecialRep`
  with `numericalSpecialRep ::= 'INF' | '+INF' | '-INF' | 'NaN'`
- §3.3.13 `integerLexicalRep ::= [\-+]? [0-9]+`
- §3.2.15 `hexBinary ::= ([0-9a-fA-F]{2})*`
- §3.2.16 `base64Binary ::= ((B64S B64S B64S B64S)* ((B64S B64S B64S B64) | (B64S B64S B16S '=') | (B64S B04S '=' ' '? '=')))?`
  where `B16 ::= [AEIMQUYcgkosw048]` and `B04 ::= [AQgw]`
- §3.3.2 `language ::= [a-zA-Z]{1,8}(-[a-zA-Z0-9]{1,8})*`

**`+INF` is XSD 1.1 ONLY.** XSD 1.0 admits `INF`/`-INF`/`NaN` and not
`+INF`. QT3 gates this explicitly: `K2-SeqExprCast-231`/`-232` carry
`xsd-version=1.0` and expect FORG0001, while `-231a` carries
`xsd-version=1.1` and expects a value. This engine is XSD 1.1.

**The B16/B04 classes are a bit constraint, not an alphabet.** They say
the bits beyond the encoded octets must be ZERO: `[AQgw]` are the
indices ≡ 0 mod 16 (low 4 bits clear, for the 2-pad case) and
`[AEIMQUYcgkosw048]` those ≡ 0 mod 4 (low 2 bits clear, 1-pad case).
Implement the bit test, not a transcribed character class — the class
is the spec's rendering of the rule, not the rule.

## Domain + closure

Closed because the builtin registry is closed and enumerable, and this
target takes a named complement. Enumerated at run time from
`cl-xml-vocabularies/xsd::*builtin-registry*` on `bf94aee`: **50
types** = XSD 1.1's 19 primitives + 25 derived + 3 XSD-1.1 additions
(`yearMonthDuration`, `dayTimeDuration`, `dateTimeStamp`) + the 3
ur-types. Partition, and it sums to 50:

| bucket | n | disposition |
|---|---|---|
| ur-types (`anyType`, `anySimpleType`, `anyAtomicType`) | 3 | not cast targets — XPST0080 |
| temporal | 12 | **closed** by `temporal-lexical-spaces.md` |
| `boolean` | 1 | **closed** by the boolean-lexical census |
| unconstrained after whiteSpace (`string`, `normalizedString`, `token`, `anyURI`) | 4 | out of scope — see below |
| `QName`, `NOTATION` | 2 | out — needs namespace context, a different judgment |
| list types (`IDREFS`, `NMTOKENS`, `ENTITIES`) | 3 | out — derived judgment over an item type |
| **numeric** | **16** | **IN SCOPE** |
| **binary** (`hexBinary`, `base64Binary`) | **2** | **IN SCOPE** |
| **Name family** (`Name`, `NCName`, `language`, `NMTOKEN`, `ID`, `IDREF`, `ENTITY`) | **7** | **IN SCOPE** (measured clean — keep as the falsification floor) |

**The partition is VERIFIED, not asserted**: run against the registry
on `bf94aee`, all 50 types are named exactly once, every declared
bucket count matches its member list, and the set difference is empty
in both directions. **25 types in scope.** Re-run that check first —
if it does not close, the registry has moved and this target's closure
argument is void.

**`anyURI` is deliberately out, and this corrects an obvious-looking
finding.** The sweep showed 7 cast-door "failures" on `anyURI`. All 7
dissolve: 5 carry `xsd-version=1.0` (`%GF.html`, `%gg`, `:/cut.jpg`,
`:/images/cut.png`, `:/`) and 2 are corpus `any-of` results permitting
BOTH answers (`http:\\invalid>URI\someURI`, `foo://`). XSD 1.1 dropped
the URI-validity requirement from anyURI's lexical space, so this
engine's permissiveness is CORRECT. Do not "fix" it.

The 16 numeric types are one judgment plus two orthogonal axes —
`integer`-ness (no fraction/exponent) and a range pair — and the range
axis is already correct at every boundary tested. Cells still need
both sides of each range, because a lexical fix that also perturbed
range checking would otherwise pass silently.

## Edges

**Enumerated with `clgrep` over the shared cores, then PROBED — every
row's regime and refusal below is measured, not inferred.** The last
run's lesson was that an enumerated-but-unprobed edge is an assumed
edge, and it cost a live defect. Two rows here refuse where their
siblings leak, and those two are the repair precedent, so probing was
not optional.

`xn:parse-decimal-string` has **seven** consumers. That is the blast
radius of the decimal core, and it is much wider than the cast door:

| edge | surface | reaches core via | on `"١٢٣"` (Arabic-Indic) | verdict |
|---|---|---|---|---|
| xpath-cast | `xs:decimal('…')` | `apply-xs-constructor` (eval.lisp:3426) | **`123`** | **LEAK — wrong value** |
| xpath-castable | `castable as` | same | **true** | **LEAK** |
| xsd-validation | `validate-value-against-type` | `%parse-xsd-decimal` (strictness:68) | **accept** | **LEAK** |
| xquery-literal | XQueryX `<decimalLiteral>` | `decimal-literal` (xqueryx.lisp:312) | **`123`** | **LEAK** |
| sparql-cast | `xsd:decimal(...)` in SPARQL | `sparql-fn::cast` (builtins.lisp:425) | **`123`** | **LEAK** |
| typed-reader | `xt:xpath-read-value` | its own arm | **`123` as `:INTEGER`** | **LEAK** |
| **reader-target** | `read-xs-decimal` | targets-numeric.lisp:172 | **refuses** (`read-type-error`) | **CLEAN — precedent** |
| **xslt-version** | `xsl:stylesheet/@version` | `parse-version-decimal` (compiler.lisp:200) | **refuses** (NIL) | **CLEAN — precedent** |

**The two clean edges are the repair shape.** `read-xs-decimal` does
not delegate blind: `/reader` owns an independent ASCII-strict
tokenizer (`lex-numeric`) and gates on it BEFORE handing the string to
`xn:parse-decimal-string`. That is the same "guard the sibling already
had" shape that repaired `xt:xpath-read-value` in the temporal pass.
The fix belongs **in the core**, so all six leaking edges are served at
once — but the two clean edges must stay clean, which makes them the
converse check, not just precedent.

The integer family reaches validation through `parse-integer`
(13 table entries), which is a **separate** Unicode-aware root from
`digit-char-p`. Two roots, one mechanism: fixing one does not fix the
other. Enumerate before quantifying.

**`base64Binary` and `hexBinary` are each judged by TWO INDEPENDENT
IMPLEMENTATIONS.** `xt:parse-base64-binary` (registry.lisp:486, sole
caller `apply-xs-constructor`) and `parse-xsd-base64-binary`
(strictness.lisp:180, a `*XS-BUILTIN-PARSERS*` table entry, so it has
NO callers in the graph — an empty `clgrep` result here means
"data-driven", not "unused"). Same for hexBinary. Decide convergence
deliberately; do not fix one and leave the other.

## Cell sources

MINE AT RUN TIME from `prod/CastExpr.xml` + `prod/CastableExpr.xml`,
as `test/temporal-lexical-census.lisp` already does — reuse that
miner. 475 simple `xs:T("lex")` cells over 42 types.

**FIX THE MINER FIRST — it has two scoring bugs, and one is shared
with the landed temporal suite.** It scores a case as expecting-valid
via `(not (search "FORG0001" codes))`, which is wrong twice:

1. A corpus `<any-of>` permitting both a value and FORG0001 is scored
   as expecting-valid. Two `anyURI` cells hit this.
2. A case expecting a DIFFERENT error code (XPST0017, XPTY0004,
   XPST0080) is scored as expecting-valid. `xs:anyAtomic("1")` and
   `xs:name("input")` hit this — both are XPST0017 cases the engine
   handles correctly and the miner reported as failures.

Neither bug changed the temporal verdict (its two oracles agreed
210/210), which is exactly why it survived: **a latent scoring bug in
a miner is invisible while the cells it mis-scores are absent.** Repair
it in the shared miner and re-run the temporal suite to confirm 991/0
is unmoved.

**AUTHORED CELLS ARE REQUIRED, AND MUST NOT BE ASCII-ONLY.** The
scoping pass ran a full designed cell set — every boundary either side
of every rule in every production — and found NOTHING of mechanism 1,
because every cell was ASCII. Four of the six defects below were
invisible to a cell set that looked thorough. *Probe values are cells
too.* Required non-ASCII cells: Arabic-Indic (U+0660–0669),
Devanagari (U+0966–096F), fullwidth (U+FF10–FF19), Latin-1 letters,
and the near-miss control U+00B2 (superscript two — `digit-char-p`
rejects it, so it must stay refused and separates "the leak is
`digit-char-p`" from "the leak is anything non-ASCII").

Positive controls are mandatory: the mined set is overwhelmingly
error-expecting, so a parser that refused everything would score well.
The corpus supplies them — `K-SeqExprCast-126` (`0w==`), `-127`
(`aaa a`, internal space LEGAL), `-142` (`""`, empty is valid),
`-130`…`-139` (hexBinary→base64 round trips).

## Oracles

- **Derived**: the transcribed productions above. **A SINGLE VOTER
  here**, weaker than in the temporal target — XSD Part 2 is not in
  this tree, so the transcription cannot be checked against a local
  source. Treat every derived-only verdict as provisional.
- **Gated corpus**: the QT3 `<result>`, WITH its `xsd-version`
  dependency read. Ignoring that dependency manufactures 4 phantom
  `+INF` failures.
- **SaxonC — mandatory, not optional, for every beyond-corpus cell.**
  The temporal run established that beyond the corpus the reference
  implementation is the oracle and this project's spec reading is one
  voter. That applies with more force here because the derived oracle
  is weaker. Every non-ASCII cell is beyond-corpus; none of them may
  be settled by transcription alone.

## Kill floor

**MEASURED on `bf94aee` (primary and worktree both), 54 firings over
6 mechanisms.** The instrument must rediscover all six before its
novel findings are trusted.

| # | mechanism | fires | site |
|---|---|---|---|
| M1 | `decimal`/`float`/`double` **cast** accepts Unicode digits — `xs:decimal("١٢٣")` → **`123`**, `xs:decimal("1١")` → **`11`**, `xs:double("١")` → **NaN** | 12 | `xn:parse-decimal-string` (xnum.lisp:105) uses `digit-char-p`'s RETURN VALUE as the digit weight — hence transliteration, not an error |
| M2 | 13 integer types: **validation** accepts what **cast** refuses | 22 | `parse-integer` via `*XS-BUILTIN-PARSERS*` |
| M3 | `base64Binary` **validation** accepts non-ASCII alphabet (`éééé`, `aaÅå`, `aa١٢`) | 3 | `alphanumericp` (strictness.lisp:188) |
| M4 | `base64Binary` canonical padding unchecked, **BOTH doors** | 12 | both impls check length/alphabet/pad-POSITION, never the zero-bit rule |
| M5 | `+INF` refused by **validation**, accepted by **cast** (XSD 1.1 admits it) | 2 | whitelist `'("INF" "-INF")` (strictness.lisp:95) |
| M6 | XQueryX literal / SPARQL cast / typed reader all accept `"١٢٣"` | 3 | the other three `parse-decimal-string` consumers |

M2 fires 22, not 26, because `nonPositiveInteger`/`negativeInteger`
reject the positive probe cells at the range facet instead — the
mechanism is present in all 13, masked in 2. Expect 22.

**Controls that must NOT fire** (they are the repair precedent):
`read-xs-decimal` and `parse-version-decimal` both refuse `"١٢٣"`.

**Corpus payoff is ONE case, and say so plainly.** Of the 12
`K-SeqExprCast-115`…`-129` base64 lexical cases, 11 already refuse
correctly; only `-129` leaks. It does not merely fail to refuse —
`xs:base64Binary("frfhforlksid745323==")` returns
**`"frfhforlksid74532w=="`**, silently re-canonicalising `3`→`w`. A
missing refusal that returns a plausible value. The other five
mechanisms have NO corpus case at all: their whole warrant is the
spec plus Saxon, and a run that reports "+1 QT3" as the headline has
mis-stated its own result.

## Ledgers to check first

**MEASURED: all three QT3 ledgers are SILENT on this target** — no
`CastAs`/`CastableAs`/`K*-SeqExprCast` entry in
`*qt3-known-expected-error-skips*`,
`*qt3-known-code-mismatch-skips*` or
`*qt3-known-assert-type-failures*` (`test/qt3-driver.lisp`). The bare
`"-INF"` string in the third is an assertion value, not a case name.
So: nothing to retire, and nothing that already knows the answer.
Check anyway after the repair — the ledgers are bidirectional and a
newly-passing case with a stale entry fails the gate.

`+cast-lexical-tests+` (eval.lisp) already covers the numeric and Name
families. Fix the CORES; adding entries there would mask the question.

## Expected friction

- **CC ratchet.** `APPLY-XS-CONSTRUCTOR` was extracted twice this
  month and sits near its ceiling; `PARSE-DECIMAL-STRING` is a long
  single function that a digit guard will lengthen. Design the
  extraction before the ratchet forces it, as `%parse-duration-fields`
  had to be — and note that extraction SURFACED two further defects
  last time, so budget for finding more, not less.
- **The transliteration may be load-bearing somewhere.** `digit-char-p`
  returning a weight is convenient and may be relied on outside these
  eight edges. `clgrep` for `digit-char-p` across `src/` before
  changing the core, and check the XSLT `format-number` / numbering
  paths in particular — XSLT 3.0 DOES specify Unicode digit families
  for `xsl:number`, so a blanket ASCII-only rule in a shared helper
  could break a place where Unicode digits are CORRECT.
- **Two roots, two fixes** (`digit-char-p` and `parse-integer`), and
  **two implementations each** for the binary types. Falsify by
  partition per root and per implementation; a single green run cannot
  attribute four fixes.
- `+INF` moves gated `xsd-version=1.0` cases in the opposite direction
  from the 1.1 ones. Confirm the driver honours the dependency before
  reading any delta.
- The whiteSpace collapse step runs BEFORE the lexical test at the
  cast and validation doors but NOT at the RDF/raw doors. A cell set
  that mixes leading/trailing space into lexical cells tests two rules
  at once — the scoping pass made exactly this error and produced two
  phantom `integer` findings (`" 1"`, `"1 "`).

---

## What this target got wrong — written back after the run (2026-08-27)

The skill's rule is that the target is DATA, not authority: it was
written by someone who had not yet run the census, and when an
assertion and a measurement disagree the measurement wins and the
disagreement is a deliverable. Five corrections, in descending order
of how much they would have cost the next reader.

**1. `parse-version-decimal` is NOT a clean control. It leaks.** The
edge table lists it as "refuses (NIL)" and the prose nominates it,
with `read-xs-decimal`, as one of "the two clean edges [that] are the
repair shape". Measured on `bf94aee`'s own successor `7f10484`:
`(parse-version-decimal "١٢٣")` returns **123**. It delegates straight
to `xn:parse-decimal-string` (compiler.lisp:198) with no gate of its
own — the very thing the target says it does not do. `read-xs-decimal`
is genuinely clean and genuinely does gate first, so there is ONE
repair precedent, not two, and the converse check has half the width
this target claims for it.

**2. The Name family is NOT clean, and this target's own required
control is what refuted it.** The partition table says the seven
Name-family types are "measured clean — keep as the falsification
floor". They are not: `%name-start-char-p` (eval.lisp) approximated
XML's NameStartChar as `(> (char-code ch) 127)`, so **U+00B2
SUPERSCRIPT TWO is accepted by all six of `Name`, `NCName`, `NMTOKEN`,
`ID`, `IDREF` and `ENTITY`**, and Saxon refuses it in all six. U+00B2
is the near-miss control this target *insisted* on ("so it must stay
refused and separates 'the leak is `digit-char-p`' from 'the leak is
anything non-ASCII'") — written into the cell requirements for the
numeric types, and it fired on the family the same page had declared
clean. The family remains the right falsification floor; it just was
not clean when it was nominated.

**3. "Two roots" is four, and "two implementations each" understates
the binary types.** The target names `digit-char-p` in
`xn:parse-decimal-string` and `parse-integer` in the validation table.
Enumerating `digit-char-p` across `src/` with `clgrep` — which this
target tells you to do, for a different reason — adds:

- `%all-digits-p` (eval.lisp:2338), reached by `+cast-lexical-tests+`
  through `lex-integer-p` / `lex-decimal-p` / `lex-double-p`. **This is
  the cast door's own lexical gate** and it is why `xs:double("١٢٣")`
  returns NaN: the gate says yes and the ASCII-strict parser behind it
  cannot, so the arm publishes the failure as a value.
- `%decimal-lexical-p` (xslt/validate.lisp:409), a near-copy decimal
  gate behind XTSE0530 which also accepts `"+-1"` and `"1.2.3"`.
- a fourth `parse-integer` site in the SPARQL cast.
- `parse-hex-binary` (registry.lisp) and `parse-xsd-hex-binary`
  (strictness.lisp) both spell the hex check `(digit-char-p c 16)`, so
  **hexBinary leaks in BOTH doors** — M3 names only base64 validation.

**4. M2's mechanism table has the right count and the wrong reason for
one of the two masked types.** Both `nonPositiveInteger` and
`negativeInteger` do mask at the range facet as stated. But the
divergence is not merely "validation accepts what cast refuses" for
all thirteen — the CAST door is correct here *by accident*: it reaches
`/reader`'s ASCII-strict `lex-numeric` at the parse step, having
already passed its own leaky lexical gate. Fixing only
`*XS-BUILTIN-PARSERS*` closes the divergence and leaves the cast door's
gate leaking, which the `xs:double` cells then expose.

**5. The corpus miner has a THIRD scoring bug** beside the two this
target names, and it is one this target itself warns about elsewhere:
a case's `xsd-version` **dependency** is part of its expectation.
Reading `<result>` without `<dependency>` reports four phantom `+INF`
failures. The target says "the Gated corpus: the QT3 `<result>`, WITH
its `xsd-version` dependency read" under *Oracles* — but the miner
repair instructions under *Cell sources* list only the two `<any-of>`
and wrong-error-code bugs, so a reader following that section fixes
two of three.

**What the target got RIGHT, and it was decisive.** The instruction to
make authored cells non-ASCII, and to include U+00B2 specifically, is
the reason this run found anything: an ASCII-only designed set of the
same size would have found four of the six mechanisms not at all, and
would have left the Name family's defect standing behind its own
"measured clean" label. And the scope-honesty section is exactly
right — the whole census moved the corpus by ONE case, and
`prod/CastExpr.xml` is not even in `*qt3-implemented-sets*`, so before
this run the gate had never executed it.

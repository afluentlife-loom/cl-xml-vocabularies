# Census target: which collation applies to this comparison, and what it decides

Consumed by `.claude/skills/judgment-census`. Written 2026-09-02 after
Phase 0/1/2 were executed cold on `86d7a8b`; every number below is
measured. Successor to `unsupported-collation-foch0002.md`, which
closed the REFUSAL half of the F&O door-set and declared the USE half
open ("VALIDATION IS NOT USE"). This target is that half, widened to
every door the specification gives the judgment.

## Judgment

**One decision, two parts, made once per comparison of strings:**

1. *Which collation?* — F&O 3.1 §5.3.5's three arms: the explicit
   collation if the door has one; otherwise the **default collation**
   of the static context (XPath 3.1 §2.1.1); a relative URI is resolved
   against the static base URI first.
2. *What does it decide?* — equality, order, and a key (§5.3.8), at the
   collation's strength and with its parameters (§5.3.3).

The engine currently answers part 1 with "the explicit collation, else
codepoint" because NO CARRIER for the default collation exists, and
answers part 2 with a strength keyword over a Latin-1 weight table.

## Spec quotes (verbatim, tracked artefacts)

XPath 3.1 `specs/xpath-rec31.xml` §2.1.1 (`static_context`):

> Default collation. This identifies one of the collations in
> statically known collations as the collation to be used by functions
> and operators for comparing and ordering values of type xs:string
> and xs:anyURI (and types derived from them) when no explicit
> collation is specified.

F&O 3.1 `specs/functions-and-operators-rec31.xml` §5.3.5
(`choosing-a-collation`): the three arms, already quoted in full in
`unsupported-collation-foch0002.md`.

XSLT 3.0 `specs/xslt-rec30.xml` §3.4 (`standard-attributes`):

> The attribute, when it appears on an element E, is used to specify
> the default collation used by all XPath expressions appearing in
> attributes or text value templates that have E as an ancestor,
> unless overridden by another default-collation

> it uses the first one that it recognizes as the default collation.
> [ERR XTSE0125] It is a static error if the value of an
> [xsl:]default-collation attribute, after resolving against the base
> URI, contains no URI that the implementation recognizes as a
> collation URI.

XSLT 3.0 §13.1.3 (`collating-sequences`):

> The lang and case-order attributes are ignored if a collation
> attribute is present.

XSLT 3.0 §20.2 (xsl:key):

> [ERR XTSE1220] It is a static error if there are several xsl:key
> declarations in the same package with the same key name and
> different effective collations.

XQuery 3.1 `specs/xquery-rec31.xml` §4.4
(`id-default-collation-declaration`): a duplicate or unrecognised
declaration is XQST0038; §3.12.8 / §3.12.7: an order-by or group-by
collation not in the statically known collations is XQST0076.

## Domain + closure argument

The doors are everything that compares two strings under a collation.
Enumerated from the specifications' own markup, not from a name list:

| family | doors | closure |
|---|---|---|
| F&O functions with `$collation` | 15 (the `proto` census of the predecessor) | closed by markup |
| XPath operators on xs:string / xs:anyURI | `eq ne lt le gt ge` and the general `= != < <= > >=` (§3.7.1–2), via `fn:compare` semantics | closed by B.2 (the operator table already transcribed in `src/types/compare-table.lisp`) |
| XSLT instruction attributes named `collation` | xsl:sort, xsl:for-each-group, xsl:key, xsl:merge-key | closed by the element models in `src/xslt/attribute-models.lisp` (grep the model table for `collation`: exactly these four, plus the standard attribute) |
| the XSLT standard attribute | `[xsl:]default-collation`, 77 element models | closed by the same table |
| XSLT sort attributes that SELECT a collation | `lang`, `case-order` | §13.1.3 |
| XQuery prolog and FLWOR | DefaultCollationDecl, OrderModifier `collation`, GroupingSpec `collation` | closed by the grammar (`src/xquery/grammar-31.lisp` productions 10, 63, 68) |

## Edges (measured 86d7a8b)

| # | door | current behaviour |
|---|---|---|
| A | 10 F&O doors with an explicit collation | honoured |
| B | `distinct-values` `index-of` `max` `min` with an explicit collation | validated, ignored |
| C | `fn:collation-key` | absent (QT3 0/26) |
| D | every door with NO explicit collation | codepoint, unconditionally — there is no default-collation carrier |
| E | XSLT `default-collation` attribute | declared on 77 models, read by nothing; XTSE0125 never raised |
| F | XQuery `declare default collation` | parsed, dropped; XQST0038 never raised |
| G | `xsl:sort/@collation` | validated (XTDE1035) then dropped from the descriptor |
| H | `xsl:sort/@case-order`, `@lang` | validated (value space) and never read |
| I | `xsl:for-each-group/@collation`, `xsl:key/@collation` | never read (`xslt-key` has an unused `collation` slot); XTSE1220 never raised |
| J | XQuery `order by … collation` | parsed, dropped; XQST0076 never raised |
| K | XQuery `group by … collation` | GroupByClause absent on the s-xquery route — a different gap |
| L | `xsl:merge-key/@collation` | xsl:merge unimplemented — out of scope |

## Cell sources (mined, not invented)

- XSLT30TS `collations` (43 cases; 30 fail): the set IS this census.
  Named payoff cells: 0108 (`eq` under default collation), 0121–0124
  (value/general comparison at three nesting levels), 0126–0128
  (stylesheet level, imported, inside xsl:evaluate), 0101/0102 (sort
  collation), 0601 (case-order), 0103/0104 (grouping), 0105–0107
  (keys), 0117–0120 (the four F&O doors), 0125 (XTSE1220), 1006.
- XSLT30TS `sort`: 018 (case-order + lang), 043, 067 (case-order ignored
  when collation present — a CONTROL), 079 (`alternate`).
- QT3 `fn/collation-key` 26; `misc/UCACollation` 003 and UCA-params-034;
  `prod/DefaultCollationDecl` 12 (driver-skipped; run through the image).
- Author cells: the R-rows and C-rows of the narrative entry's baseline
  table (`narrative/collations-2026-09.md`), one per edge above.

## Positive controls (the polarity check)

| control | must keep answering |
|---|---|
| `compare('a','b')`, no collation, no declaration | `-1` |
| `compare('A','a', html-ascii-case-insensitive)` | `0` |
| `compare('a','b','http://www.w3.org/2013/collation/UCA')` | `-1` — the §5.3.4 fallback must not become a refusal |
| `compare('a','b','UCA?lang=de;fallback=no')` | FOCH0002 — the probe can express a refusal |
| sort-067 `With-collation` | case-order IGNORED when a collation is present (§13.1.3) |
| collations-1003/1005 | the first RECOGNISED URI of a list wins; these pass today by accident and must pass afterwards by rule |
| collations-0401–0403, 0501–0503 | numeric keys and codepoint grouping — unchanged |
| `xsl:sort` over numbers with data-type absent | typed comparison (sort-data-type-default arc) unchanged |

## Kill floor (on 86d7a8b)

`'a' eq 'A'` under `default-collation=caseblind` answers false ·
`default-collation()` inside that stylesheet answers codepoint ·
`xsl:sort collation=caseblind` over b A a B answers ABab ·
`case-order=lower-first` answers ABab · `key('k','a')` with a
case-blind key answers 1 of 2 · `distinct-values(('A','a'),
caseblind)` answers two values · `collation-key('a')` is undefined ·
`compare('a','b','http://example.com/codepoint-foo')` answers -1
instead of refusing.

## Oracle

Saxon HE 13.0 (`/opt/homebrew/opt/saxon/libexec/saxon-he-13.0.jar`)
for every edge except the comparator's UCA tailoring, where the DUCET
file (`src/collation/allkeys.txt`) is the arbiter.

## Meet

The build order, its predicted yields, and the blast-radius census are
in the narrative entry. The shape the meet must take: a collation
OBJECT (`equal`, `compare`, `key`) resolved once, a static-context
component holding the default one, and every door reduced to "explicit
if given, else the default; compare through the object".

## Arc 1 — the carrier: BUILT 2026-09-02 (branch `claude/collation-carrier`, `6b4aac6`)

What exists now, against the edges above:

| edge | before | after `6b4aac6` |
|---|---|---|
| D — no explicit collation | codepoint, unconditionally | `collation:*default-collation*` (XPath §2.1.1), bound per expression by the `:default-collation` IR stamp; read by `xpath-value-compare`'s string arm, by `fn:default-collation`, and by the ten honouring F&O doors through `effective-collation-strength` (§5.3.5 arms 1+2 decided once) |
| E — XSLT `[xsl:]default-collation` | read by nothing | `element-in-scope-default-collation` (nearest wins, list, first recognised) stamps every compiled expression and xsl:evaluate's dynamic one; XTSE0125 as a validation rule |
| F — XQuery `declare default collation` | parsed, dropped | XQueryX: stamped at body, initializers, function bodies. PEG: prolog entry bound by `eval-module`; XQST0038 for a duplicate or unrecognised URI |
| A, B, C, G–L | unchanged | unchanged — Arc 2 |

Measured cold (XSLT30TS): `collations` 13 → 28 of 43; `evaluate` 30 →
31 (evaluate-049); `sort` 66/80 unchanged. Retired: 0108, 0109,
0111–0115, 0121–0124, 0126–0128, 1006.

**What the carrier cannot reach, measured:** 0104 (group-by buckets),
0106/0107 (key indexes) and every xsl:sort key comparison happen
OUTSIDE any expression, after the stamp's binding has unwound. A
lexical binding is the right carrier for the spec's component and the
wrong one for those comparators; they must RECORD the effective
collation at compile time. That is the seam Arc 2 adds, together with
the four validated-but-ignored F&O doors and fn:collation-key. Also
logged for Arc 2: 0116's first cell is `deep-equal` over NODES with an
explicit collation, and `deep-equal-item-with-collation` compares only
atomic strings under the collation.

Falsified: seven fdefinition-swap variants, each red on exactly its own
cells (table in `narrative/collations-2026-09.md`). Cells: 15 in
`test-gap64-default-collation-carrier`, 12 in
`test-xquery-default-collation`, 2 in `test-xqueryx-default-collation`.

## Arc 2 — validation → use: BUILT 2026-09-02 (branch `claude/collation-use`)

The object gained `equal`, `compare` and `key` (`collation-equal-p`,
`collation-less-p`, `collation-key-string` / `-octets`), and every edge
that validated a collation and compared by codepoint now compares
through one of them:

| edge | now |
|---|---|
| B — distinct-values / index-of / max / min | `call-with-collation` (§5.3.5 arm 1 as a door) + the collation-aware string arms |
| C — fn:collation-key | built (F&O §5.3.8); map keys of binary values canonicalise by octets |
| G — xsl:sort/@collation | recorded in the descriptor at compile time (literal or AVT), bound at comparison |
| H — case-order, lang | read: §13.1.3's three arms in `sort-key-compare-under-spec` (secondary strength + tertiary tie-break, lower-first natural, upper-first reversed) |
| I — for-each-group, xsl:key collation | recorded (AVT allowed on grouping), hashed through the collation key on both index and lookup; XTSE1220 at key assembly |
| J — XQuery order by … collation | carried on both routes, bound per orderspec, XQST0076 |
| D (Arc 1) reaches sort / group / key | via the compile-time in-scope default recorded on each |

Also repaired, wider than this census: fn:deep-equal had NO node arm
(F&O §14.2.3) — two distinct nodes were never deep-equal.

Measured cold: `collations` 28 → 41/43 (0601 is a pre-existing
harness whitespace diff; the rest are green); `sort` 66 → 71/80 (079
is `alternate=`, Arc 4; the others are NaN-ordering cells outside this
census); QT3 fn/collation-key 0 → 24/26 before the map-key repair.
Falsified: nine fdefinition-swap variants over 61 cells, each red on
exactly its door.

## Arc 3 — resolution hygiene: BUILT 2026-09-02 (branch `claude/collation-resolution`)

The recogniser is EXACT over a declared set — `+codepoint-collation-uri+`,
`+html-ascii-case-insensitive-collation-uri+`, the two
`+test-suite-caseblind-collation-uris+`, and the UCA family (scheme-and-path,
then `?` and a query) under `+uca-parameter-values+`, F&O §5.3.3's table
transcribed as data with the section's two rules quoted beside it (unknown
keyword or VALUE: refused under `fallback=no`, ignored otherwise; last
duplicate wins). A relative reference resolves against the static base URI
(§5.3.5 arm 3) — the caller's, or the runtime's through
`*relative-collation-base*` — and is FOCH0002 with the reason when there is
none. Each XSLT door refuses with its own code (XTDE1035 / XTDE1110 / XTSE1210
/ XTSE0125), and §14.1's XTSE1090 is raised.

| kill-floor cell (7c827bc) | now |
|---|---|
| `compare('a','b','http://example.com/codepoint-foo')` = -1 | FOCH0002 |
| `…/collation/codepoint/unknown` = -1 | FOCH0002 |
| `UCA?fallback=no;strength=unknown` = -1 (QT3 UCA-collation-003) | FOCH0002 |
| xsl:key / for-each-group unknown collation → XTDE1035 | XTSE1210 / XTDE1110 (XSLT30TS error-1210a, error-1110a) |
| collation on group-starting-with → runs | XTSE1090 (for-each-group-051) |

Harness: the QT3 driver now reads an environment's `<static-base-uri>`
(fn-substring-before-23 / -after-23 declare one and use a relative collation).

## Arc 4 — the comparator: BUILT 2026-09-02 (branch `claude/collation-comparator`)

WHAT the selected collation decides. Tables regenerated from CLDR root
(`allkeys_CLDR.txt`, UCA 16.0.0, 25 blocks, the variable flag kept, the
`@version` carried); one `collation-sort-key` (UTS #10 levels: alternate
shifted/blanked with maxVariable, caseLevel/caseFirst, numeric runs,
backwards, strength quaternary/identical, §10.1.3 implicit weights);
§5.3.6 substring matching over collation units with a char-offset map;
`version=` honoured when it names the carried table. Every expectation
was arbitrated against PostgreSQL 18 / ICU 76 through
`tools/pg-collation-oracle.lisp` (gate suite `pg-collation-oracle`,
33 cells, skips without psql) BEFORE being written into `gap68`
(engine-gaps, 26 cells). Falsified by seven fdefinition-swap variants,
each red on its named cell — the two legs inert on the first run were
the harness (no cell reached implicit weights; an inlined accessor).

Measured cold: XSLT30TS `sort` 71→72/80 (079 green; the eight left are
NaN placement, a chip); QT3 fn/compare 96/96, contains 67/67,
starts-with 64/64, ends-with 55/55, substring-before/after 54/54 +
55/55, collation-key 28/28, deep-equal 196/196, UCACollation 89/89 —
the 44 cases behind `advanced-uca-fallback` and
`non_unicode_codepoint_collation` all pass and both skips are lifted.

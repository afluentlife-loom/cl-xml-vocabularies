# Census target: the collation is not supported (err:FOCH0002)

Consumed by `.claude/skills/judgment-census`. Written 2026-08-31, after
Phase 0/1 were executed — the declarations below are measured.

## Judgment

**One decision: is this collation URI supported by the
implementation?** If an explicit collation is given and cannot be
provided, FOCH0002.

## Spec quote (verbatim, `specs/functions-and-operators-rec31.xml`)

**F&O 3.1 §5.3.5 Choosing a collation — the ONLY section that raises
this code**, which is what makes the bucket a single judgment:

> If the function specifies an explicit collation, CollationA (e.g., if
> the optional collation argument is specified in a call of the
> fn:compare function), then: If CollationA is supported by the
> implementation, then CollationA is used. Otherwise, a dynamic error
> is raised [err:FOCH0002].

The same section states two more arms, both already honoured here:

> If no collation is explicitly specified for the function and the
> default collation in the XQuery/XPath static context is CollationB,
> then: If CollationB is supported by the implementation, then
> CollationB is used. Otherwise, a dynamic error is raised
> [err:FOCH0002].

> If the value of the collation argument is a relative URI reference,
> it is resolved against the base-URI from the static context. If it is
> a relative URI reference and cannot be resolved … a dynamic error is
> raised [err:FOCH0002].

**And the escape hatch, which this engine deliberately does not take:**

> Because the set of collations that are supported is
> ·implementation-defined·, an implementation has the option to support
> all collation URIs, in which case it will never raise this error.

## Domain + closure argument

The domain is **the set of F&O functions whose signature declares a
`$collation` parameter**, and it is closed by the specification's own
markup: 493 `class="proto"` elements, of which **15** contain
`$collation`.

    array:sort   fn:collation-key  fn:compare     fn:contains
    fn:contains-token  fn:deep-equal  fn:distinct-values
    fn:ends-with  fn:index-of  fn:max  fn:min  fn:sort
    fn:starts-with  fn:substring-after  fn:substring-before

**A NAIVE MINE GOT 12 AND LOOKED FINE.** Matching
`(fn|map|array):name\s*\([^)]*\$collation` stops at the first `)`, and
`fn:sort`'s own `$key as function(item()) as xs:anyAtomicType*`
parameter contains one — so `fn:sort`, `array:sort` and `fn:deep-equal`
were silently excluded, and the count 12 was plausible. Re-mined by
walking the proto elements with their full text. *This is the
partial-mine hazard the skill names, and the floor-check would not have
caught it: 12 clears any floor you would have set.*

## Edges

| # | door | current refusal |
|---|---|---|
| A | `fn:compare` `fn:contains` `fn:starts-with` `fn:ends-with` `fn:substring-before` `fn:substring-after` `fn:contains-token` `fn:deep-equal` `fn:sort` `array:sort` | **FOCH0002 — correct** (10 doors) |
| B | `fn:distinct-values` `fn:index-of` `fn:max` `fn:min` | **none — the argument was declared ignored** |
| C | `fn:collation-key` | **the function does not exist** |

## The finding

**Starved, not missing.** `collation:parse-collation-uri` IS the
judgment — it resolves the URI, applies §5.3.4's fallback rule, and
signals FOCH0002 when the collation cannot be provided. Ten doors call
it. The other four carried `(declare (ignore collation))` in so many
words, and they are **exactly the four families the ten QT3 cases are
drawn from** (`distinct-values`, `index-of`, `max`, `min`).

Edge C is a separate, already-tracked absence: `tools/tractability.lisp`
classifies 27 cases as `absent -> fn:collation-key`. Not re-logged
here, and not papered over by this change.

## VALIDATION IS NOT USE — the adjacent defect, declared

Making the four doors *validate* the collation is what F&O §5.3.5
requires and what this bucket is. It is **not** the same as making
them *honour* a supported non-codepoint collation, and measured
against Saxon HE 12.9 they do not:

| query (with `…/collation/html-ascii-case-insensitive`) | Saxon | here |
|---|---|---|
| `fn:distinct-values(('A','a'), C)` | `A` | `A a` |
| `fn:index-of(('A','b'), 'a', C)` | `1` | `()` |
| `fn:max(('a','B'), C)` | `B` | `a` |
| `fn:min(('a','B'), C)` | `a` | `B` |

`fn:compare` and the other nine DO honour it (`fn:compare('A','a',C)`
= 0 here and in Saxon). Closing this means threading collation
strength through `xpath-values-equal` and `xpath-min-max-impl`, which
touches functions used far outside the collation path — a separate
change with a separate blast radius. **Declared here rather than
silently left**, because a validated-but-ignored argument is precisely
the "declared variety, unenforced" shape this project keeps finding.

## Cell sources (mined)

The 10 rows of `*qt3-known-expected-error-skips*`. **Named payoff
cells**: `K2-SeqDistinctValuesFunc-1`, `K-SeqIndexOfFunc-4`,
`K2-SeqMAXFunc-4`, `K2-SeqMINFunc-4`. Author additions: one probe per
door for all 15, which is what surfaced edge C and the three
functions the naive mine dropped.

## Oracle

Saxon HE 12.9 (`JAVA_HOME=/opt/homebrew/opt/openjdk`) and the corpus.

## Positive controls (the polarity check)

All 10 mined cells expect a refusal.

| control | must answer |
|---|---|
| `fn:compare('a','b', …/collation/codepoint)` | `-1` |
| `fn:compare('a','b')` (no collation) | `-1` |
| `fn:contains('abc','b')` | true |
| `fn:sort(('b','a'))` | `("a" "b")` |
| `fn:distinct-values(('a','a','b'))` | `("a" "b")` |
| `fn:max(('a','b'))` | `"b"` |
| `fn:deep-equal('a','a')` | true |
| `fn:compare('A','a', …/html-ascii-case-insensitive)` | `0` — a SUPPORTED non-default collation |
| `fn:compare('a','b','http://www.w3.org/2013/collation/UCA')` | `-1` — §5.3.4's best-effort fallback, which must NOT become a refusal |

The last two are the ones that matter: a repair that refuses too
broadly would take `html-ascii-case-insensitive` and the UCA
fallback with it, and no refusal cell could see that.

## Kill floor (on `ae5ed73`)

`fn:distinct-values(('a','b'), '<unsupported>')` answers `("a" "b")` ·
`fn:index-of(('a','b'),'a', '<unsupported>')` answers `(1)` ·
`fn:max` answers `"b"` · `fn:min` answers `"a"`. All four sources
carry `(declare (ignore collation))`.

# Census target: which error code a failing `as=` conversion owes

Consumed by `.claude/skills/judgment-census`. Scoped 2026-08-30 on
`0573cc1`, routed here from `spec-driven-repair` Phase 1, which names
"an error-code assignment" as a census case by name. Raised as chip
`task_e27fec23` from narrative `xslt-typed-variable-sequence-2026-08`.

**Sibling, not duplicate.** `cast-error-code-assignment.md` covers which
code a failing CAST owes. This covers which code a failing `as=`
CONVERSION owes. Different door, different code family (XTTE* vs
FORG0001/XPTY0004), and the two must not be blended.

## Judgment

When a value does not match the `as=` type declared for it, and the
function conversion rules therefore fail, **which error code is raised?**
The REC's answer depends on WHICH CONSTRUCT declared the type; this
engine's answer does not depend on anything.

## Spec quotes (verbatim, with section numbers)

Extracted from `specs/xslt-rec30.xml` (the REC — the tree also carried
`xslt-lcwd30.xml` until 2026-10-09) via `tools/spec-prose.lisp`, cold, no engine:

- **XTTE0505** — "It is a type error if the result of evaluating the
  sequence constructor cannot be converted to the required type"
  (§10.1, `xsl:template/@as`)
- **XTTE0570** — "It is a type error if the supplied value of a
  **variable** cannot be converted to the required type"
- **XTTE0590** — "It is a type error if the conversion of the supplied
  value of a **parameter** to its required type fails"
- **XTTE0780** — "If the as attribute [of **xsl:function**] is
  specified, then the result evaluated by the sequence constructor (see
  5.7 Sequence Constructors) is converted to the required type, using
  the function conversion rules. It is a type error if this conversion
  fails"

## Domain + closure argument

**Nine XSLT elements carry an `as` attribute**, enumerated from the
REC's own element syntax summaries (the `as? = ` notation), not from the
engine:

    xsl:accumulator · xsl:context-item · xsl:evaluate · xsl:function
    xsl:global-context-item · xsl:param · xsl:template · xsl:variable
    xsl:with-param

Closed because the REC's syntax summaries are the complete statement of
each element's attributes, and `as` is a fixed name.

**MEASUREMENT CAVEAT, load-bearing for Phase 4.** That enumeration used
a TEXT search for `as? = ` over stripped prose: 18 hits, 9 elements x 2
(each summary appears twice). The parallel search for the REQUIRED form
`as = ` returns **167** hits, overwhelmingly EXAMPLES rather than
summaries. So a text search closes this domain only because the optional
form happens to be unambiguous. **The census must re-derive the domain
by a stylesheet over the summary MARKUP before trusting it**, per
`feedback_spec_prose_extraction`'s "count over the string value, not the
markup" rule. Recorded as a known softness, not a hole.

The full cell grid is (construct x failure-mode), failure modes at
least: wrong item type · cardinality too many · cardinality zero. That
is 9 x 3 = 27 before any construct-specific splitting (`xsl:param`
alone splits into local / global / static / tunnel, and `xsl:variable`
into local / global).

## Edges

| edge | surface (how a value arrives) | site(s) | preprocess | observes |
|---|---|---|---|---|
| variable binding | `xsl:variable` select or body | `EVALUATE-BINDING-SOURCE` 4376 | `COLLECT-CONSTRUCTOR-ITEMS` when body | XTTE0570 |
| param default | `xsl:param` select or body | `EVALUATE-BINDING-SOURCE` 4376 | same | **shares the door above** |
| template param bind | `xsl:with-param` -> `xsl:param` | `BIND-TEMPLATE-PARAMS!` 1985/1989/2007/2010 | — | XTTE0590 |
| call-template param | `xsl:with-param` | `EXEC-CALL-TEMPLATE` 5042/5046/5065/5070 | — | XTTE0590 |
| iterate param | `xsl:iterate/xsl:param` | `EXEC-ITERATE` 1389 | — | XTTE0590 |
| evaluate with-param | `xsl:evaluate` | `EXEC-EVALUATE` 2809 | — | **HOLE** |
| global param override | externally supplied | `EVALUATE-GLOBALS` `xslt.lisp:924` | — | **HOLE** — check whether an EXTERNAL value takes an XTDE code |
| function argument | XPath call | `COERCE-FUNCTION-ARG-FOR-AS` 5490 | named seam already | **HOLE** — likely XPTY0004, i.e. NOT this family |
| function result | `xsl:function/@as` | `APPLY-USER-XSL-FUNCTION` 5285 | — | XTTE0780 |
| template result | `xsl:template/@as` | **NO DOOR EXISTS** | — | XTTE0505 |
| context item | `xsl:context-item` | `RESOLVE-CONTEXT-ITEM-CHECKS` `eval.lisp:7799` | LAZY by design | XTTE0590 — already correct |
| accumulator | `xsl:accumulator/@as` | unlocated | — | **HOLE** |

Eleven of these funnel through `COERCE-PARAM-VALUE-FOR-AS`
(`instructions.lisp:6077`), which **hardcodes the string `"XTTE0570:"`**
into its message, so no caller can express a different code. The two
that do NOT funnel through it (`RESOLVE-CONTEXT-ITEM-CHECKS`,
`TRANSFORM`) emit XTTE0590 correctly — so the engine is not uniformly
code-blind, and the correct behaviour is readable off a neighbour.

**Two rows carry the findings a raise-site enumeration would miss:**
`EVALUATE-BINDING-SOURCE` serves TWO constructs the REC gives DIFFERENT
codes (so the fix cannot be one-code-per-call-site), and
`xsl:template/@as` has a code assigned and **no coercion at all**.

## Cell sources (mined, not invented)

- XSLT30TS sets `as` (60 failures at ceiling), `function` (23),
  `variable`, `param`, `accumulator` (58) — case names, not authored.
- `+spec-error-codes+`'s existing XTTE entries.
- Boundary forms from the REC's own examples for each construct.
- Author additions permitted only ON TOP of the mined set.

## Oracles, per edge, with warrant

**Saxon-HE 12.9 arbitrates every edge** — strongest warrant, and it IS
available on this host: `/opt/homebrew/opt/openjdk/bin/java` (Homebrew
openjdk 26). *Do not repeat the mistake this chip's parent made and
record "no Java runtime" from `/usr/bin/java`'s stub message; that is
evidence about `PATH`.* Saxon reports the code in its message text
(`XTTE0780`, `XTTE0570`), so the probe reads the CODE, never the prose.

## Kill floor

The instrument must rediscover, unaided, the defect already measured at
`0573cc1`:

    <xsl:function name="f:g" as="xs:string">
      <xsl:value-of select="'a'"/><xsl:value-of select="'b'"/>
    </xsl:function>

    Saxon: XTTE0780     ours: XTTE0570

If the census does not surface this row, the census is wrong, not the
engine.

## Ledgers to check first

`qt3-expected-error-ledger` · `qt3-code-mismatch-ledger` ·
`*known-divergences*` · `+spec-error-codes+` (whose **XTTE0780 entry
already says "Declared, NOT yet raised"** and must be corrected in the
same change that makes it raised, on the measurement) ·
`*XSLT30-CEILING-SETS*` for `as` / `function` / `accumulator`.

## Expected friction

- Threading an intended code through `COERCE-PARAM-VALUE-FOR-AS` touches
  **eleven call sites**; a condition class carrying the code is likely
  cleaner than an extra parameter, but that is a design question the
  census should answer with the edge table in hand, not before.
- `crap-cc-ratchet` is already carrying two ON-NOTICE entries in
  `instructions.lisp` from the parent arc
  (`COLLECT-CONSTRUCTOR-ITEMS` 37, `APPLY-USER-XSL-FUNCTION` 24). Adding
  branching to the same file will press on it again.
- Cases currently PINNED to XTTE0570 that should move will look like
  regressions in the corpus until repinned — expect that, and repin on
  the measurement.


---

# RUN 1 — what the census measured, and what this target got wrong

Written back into the target per `judgment-census`'s rule that the target
is DATA, not authority. Measured 2026-08-30 on `bd3afa7`.

## Closure: PROVEN, and the target's own caveat was worth raising

The target flagged its domain proof as soft because it came from a text
search. Re-derived from the MARKUP — `tools/as-attribute-domain.xsl` ->
`docs/as-attribute-domain.xml`, regeneration verified byte-identical:

    element-syntax summaries in the REC     79
    carrying an `as` attribute               9
    residue                                 70

**Same nine.** The caveat was correct to raise and the answer survived
it. Worth recording in both directions: the softness was real (`as = `
matches 167 places, nearly all examples) and the number did not move.

**New structure the text search could not see:** the nine SPLIT by
declared type — seven `sequence-type`, and **two `item-type`**
(`xsl:context-item`, `xsl:global-context-item`). An ItemType admits no
cardinality, so the "too many items" and "zero items" failure modes do
not exist for those two. The cell grid is therefore NOT 9 x 3; it is
7 x 3 + 2 x 1 = 23, not 27. *A target that multiplies its axes without
reading their types over-counts its own domain.*

## The general rule — the four codes are INSTANCES of one sentence

The target listed four codes as if they were four rules. They are one
(§2.4, verbatim):

> "This specification also invokes the XPath 3.0 function conversion
> rules to convert the result of evaluating an XSLT sequence constructor
> to a required type (for example, the sequence constructor enclosed in
> an xsl:variable, xsl:template, or xsl:function element). Any dynamic
> error or type error that occurs when applying the function conversion
> rules to convert a value to a required type results in the
> transformation failing, in the same way as for any other dynamic
> error."

So the judgment is singular and the CODE is a labelling of the door, not
a difference in the rule. That is exactly the shape where one funnel is
the right implementation and one funnel with one hardcoded label is the
defect.

## The four holes: two closed, two ANSWERED AS "no code"

| hole | resolution |
|---|---|
| global param supplied externally | **XTTE0590.** `XTDE0590` DOES NOT EXIST in the REC; §2.3's "A supplied value is converted if necessary to the declared type of the stylesheet parameter using the function conversion rules" makes it a parameter. |
| `xsl:evaluate/@as` | **No dedicated code.** Two independent negative searches: the complete XTTE inventory (30 codes) has none for it, and every "function conversion rules" site mentioning `xsl:evaluate` is about `@xpath` being converted to a string, not `@as`. |
| `xsl:accumulator/@as` | **No dedicated code**, by the same two searches. |
| function ARGUMENT | Still open, and probably NOT this family — XPath's own function conversion rules give XPTY0004. If so this edge LEAVES the census. **CONFIRMED 2026-08-31**: it is XPTY0004 (XPath §3.1.5.2's terminal sentence, quote-checked in the `qt3-gap-anchors` gate suite). The edge leaves this census and is a row in `function-conversion-rules.md`. **CLOSED by that census's RUN 1, same day**: XPTY0004 is now raised at all three built-in call doors from F&O's own declared SequenceTypes (`src/eval/fn-signatures-derived.lisp` → `convert-fn-value`), Saxon-arbitrated 23/23 on the refusals and 13/13 on the values, with 35 QT3 skip rows and 22 code-mismatch rows retired on the measurement. *The `as`-conversion census expelled this edge on a reading of the spec and was right; what makes that more than a guess is that the receiving census then drained it.* |

## The declaration table (what the REC assigns)

| construct | declared type | code |
|---|---|---|
| `xsl:variable` | sequence-type | XTTE0570 |
| `xsl:param` | sequence-type | XTTE0590 |
| `xsl:with-param` | sequence-type | XTTE0590 |
| `xsl:template` | sequence-type | XTTE0505 |
| `xsl:function` | sequence-type | XTTE0780 |
| `xsl:context-item` | item-type | XTTE0590 — the REC says so explicitly: "The error code is the same as for xsl:param" |
| `xsl:global-context-item` | item-type | XTTE0590 |
| `xsl:evaluate` | sequence-type | **none assigned** |
| `xsl:accumulator` | sequence-type | **none assigned** |

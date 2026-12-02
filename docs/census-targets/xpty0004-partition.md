# XPTY0004 — the partition, and one target per sub-bucket

Not a census target: XPTY0004 **fails the judgment-census
precondition**. The qt3-gap-anchors join (`qt3-gap-anchors:emit`, a tracked doc until 2026-10-02) records that XPath 3.1 raises
it from **13 distinct sections on their own account**, and warns that
naming one of them THE rule "would trade a shallow right pointer for a
confident wrong one". So the partition comes first, and each part is
then its own (small) census.

Written 2026-08-31 from a cold measurement of all 37 rows on
`964967b` — classification by measured behaviour, not by set name.

## The partition

| id | raise site | n | drainable? | status |
|---|---|---:|---|---|
| **P1** | §3.5 Arithmetic — no operator row for the operand pair | 18 | dynamic | **DONE** |
| **P1u** | §3.5 Arithmetic — unary operator on a non-numeric | 2 | dynamic | **DONE** |
| **P2a** | §2.2.3.1 — static analysis only | 6 | **no** | declared |
| **P2b** | *(mis-classified — see below)* `feature="staticTyping"` | 3 | **no** | declared |
| **P2c** | F&O §14.1.2 — sort-key comparability | 6 | dynamic | **DONE** |
| **P3** | §3.11.1.1 — map constructor key cardinality | 2 | dynamic | **DONE** |

37 = 18 + 2 + 6 + 3 + 6 + 2. **28 drainable — all now drained — and 9
static-only.**

## WHAT THIS PARTITION GOT WRONG, and how the corpus said so

**P2b was mis-classified.** I called `fn-filter-{016,019,022}` a
dynamic §3.1.5.2 defect — "the callback's return value is never
converted" — from reading the queries. It is not: they are the same
static-typing class as P2a, and **the corpus carries that answer in
machine-readable form**, as `<dependency type="feature"
value="staticTyping"/>`. Their dynamic answers are CORRECT: the
offending branch (`if ($arg eq 100) then () else fn:true()` over
`1 to 10`) is never taken, so nothing to convert ever appears, and
only a static analysis of the two branch types raises.

Checked across all 20 remaining rows, the flag partitions them
exactly: the 9 static-only cells carry it and the 8 drainable ones do
not. **`fn:filter`'s own docstring already said so** — "the pair that
DOES want the static answer, fn-filter-016/019/022, carries
`feature=staticTyping`, which this engine does not claim" — and the
engine already handles the dynamic siblings (`fn-filter-017/018`)
correctly through `function-result-as-boolean`.

*The lesson is narrow and cheap: mine the DEPENDENCIES, not just the
queries. The corpus had already priced this question and I classified
by reading instead of by asking it.*

## P1 + P1u — DONE (the B.2 arithmetic table)

**The finding: `src/types/compare-table.lisp` has held appendix B.2 as
data since item 24 — but only the COMPARISON half.** B.2 is one table
declaring both halves, and the arithmetic half had no table at all, so
the arithmetic dispatch had no way to ask its question.

Verified by the MOP rather than by reading: **every** `xpath-add` /
`xpath-sub` method for a datetime operand specialises on the BASE class
`XPATH-DURATION`, which admits all three duration types. B.2 declares
rows for the two SUBTYPES and never for `xs:duration`, and declares
`time + dayTimeDuration` but no `time + yearMonthDuration`.

**These were WRONG ANSWERS, not missing refusals** —
`xs:time("08:01:23") + xs:yearMonthDuration("P1Y")` returned the time
unchanged; `xs:date("1997-01-01") + xs:duration("P1D")` returned
1997-01-02. Unary was worse: `+"a string"` returned `"a string"`,
because the GRAMMAR dropped the operator (`+E` parsed to `E`), so the
judgment had nowhere to live. Fixed with a `:pos` IR head.

Repair: `tools/b2-arith.xsl` extracts the 104 binary + 2 unary rows
from the tracked spec through the engine's own XSLT into
`src/types/b2-arith-derived.lisp`; `src/types/b2-arith.lisp` reads it;
`eval-additive` gates on it.

**Spec quotes, verbatim.** B.2's Binary Operators table gives
`op:add-dayTimeDuration-to-time(A, B)` for `xs:time` + `xs:dayTimeDuration`
and no row for `xs:time` + `xs:yearMonthDuration`; its Unary Operators
table has exactly two rows, `+ A` and `- A`, both `numeric`.

Oracle: **Saxon HE 12.9 agrees on every cell**, including
`-xs:dayTimeDuration("P1D")` → XPTY0004 and `+xs:untypedAtomic("5")`
→ 5.

## P2a — declared static-only, NOT drainable

`fn-filter-007`, `fn-for-each-pair-032`, `fn-function-arity-{010,012}`,
`fn-has-children-{012,013}`. All six use the idiom

    if (fn:current-dateTime() eq fn:dateTime(fn:current-date(),
                                             fn:current-time()))
    then <a function item> else <a non-function>

whose two branches have incompatible static types. **Their DYNAMIC
answers are correct** (`fn-filter-007` → `()`,
`fn-function-arity-010` → `2`); only a static type analysis raises.
This engine has no static typing, and §2.2.3.1 does not require one —
static typing is an optional feature. Two of the six
(`fn-has-children-012/013`) already answer XPDY0002 rather than a
value, a side effect of the absent-focus arc.

## P2c / P3 — DONE

- **P2c**, F&O §14.1.2 verbatim: *"If the set of computed sort keys
  contains values that are not comparable using the `lt` operator then
  the sort operation will fail with a type error [err:XPTY0004]."*
  `b2-comparable-p` already answers exactly that question — starved,
  not missing. The defect was a DECLARED fallback:
  `sort-key-item-less-p` ended in "Mixed types compared by string
  representation as a fallback", which silently ORDERS what the
  specification leaves unordered. The string comparison is kept for
  pairs B.2 does order, so no existing ordering moved — the arm only
  gained a refusal.
- **P3**, XPath 3.1 §3.11.1.1 verbatim: *"Each MapKeyExpr expression is
  evaluated and atomized; a type error [err:XPTY0004] occurs if the
  result is not a single atomic value."* `eval-map-ctor` never checks
  cardinality, so `map{(1 to 5)[…]:93}` stored a 5-item list as one
  key and answered `map:size` = 1 — as did the empty-key sibling,
  which is why two cases exist.

## Kill floor (on `964967b`)

`xs:time("08:01:23") + xs:yearMonthDuration("P1Y")` → the time
unchanged · `+"a string"` → `"a string"` · `fn:sort((1,"a"))` →
`(1 "a")` · `map:size(map{(1 to 5)[. lt 2026]:93})` → `1` ·
`fn:filter(1 to 10, function($arg){if ($arg eq 100) then () else
fn:true()})` → `(1 … 10)`.

## Positive controls that must not move

`date+yMD`, `date+dTD`, `time+dTD`, `dateTime+yMD`, `date-date`,
`time-time`, `yMD+yMD`, `dTD-dTD`, `1+2`, `-5`, `+5`,
`+xs:untypedAtomic('5')`, `sum`, `avg`, `fn:sort((3,1,2))`,
`array:sort([3,1,2])`, `fn:filter` with a boolean callback,
`map{1:93,2:94}`.

# The 4.0 generation: what it adds, enumerated

Companion to `memory/narrative/xpath40-corpus-2026-09.md`. Every count
below is a set difference over the two generations' **own markup**,
computed through this engine's XPath against the tracked 3.x documents
and the staged 4.0 ones — not read off the change-log prose, and not
inferred from a name. The method for each is stated so it can be re-run
and falsified.

Sources: six QT4 Community Group editor's drafts, `W3C Editor's Draft
15 September 2026`, retrieved 2026-09-20. See each tracked file's
`{xml-fix}` header for the URL, byte count and SHA-256.

---

## 1. Functions — +103 user-visible, 0 removed

**Method.** F&O 3.1: `//div[@class='proto']`, name from
`code[@class='function']`, arity from `count(code[@class='arg'])`.
F&O 4.0: `//table[@class='proto']`, name from the same class nested
one level deeper, arity from `count(tr[@class='arg'])`. Template rows
(`fn:function-name`, `eg:`) excluded on both sides. 401 protos in 3.1,
386 in 4.0.

| prefix | new in 4.0 |
|---|---|
| `fn:` | 81 |
| `array:` | 13 |
| `map:` | 5 |
| `math:` | 4 |
| `op:` | 11 |

**Nothing user-visible was removed.** 49 names are in 3.1 and not in
4.0; all 49 are `op:` (38) or example/template rows (11). The operator
inventory was reorganised. No `fn:`, `map:`, `array:`, `math:` or `xs:`
function was dropped — so 4.0 is purely additive at the function layer,
and an existing 3.1 implementation loses nothing.

**The 103, by cluster** (clusters are this ledger's reading; the names
are the measurement):

- **CSV and HTML** — `fn:csv-doc`, `fn:csv-to-arrays`,
  `fn:csv-to-xml`, `fn:parse-csv`, `fn:html-doc`, `fn:parse-html`
- **JSON nodes (XDM 4.0's new node kinds)** — `fn:jkey`,
  `fn:jposition`, `fn:jtree`, `fn:jvalue`
- **Sequence shape** — `fn:foot`, `fn:trunk`, `fn:items-at`,
  `fn:slice`, `fn:replicate`, `fn:insert-separator`,
  `fn:subsequence-where`, `fn:index-where`, `fn:take-while`,
  `fn:partition`, `fn:contains-subsequence`,
  `fn:starts-with-subsequence`, `fn:ends-with-subsequence`,
  `fn:duplicate-values`, `fn:distinct-ordered-nodes`, `fn:siblings`
- **Predicates and folds** — `fn:some`, `fn:every`, `fn:all-equal`,
  `fn:all-different`, `fn:highest`, `fn:lowest`, `fn:sort-by`,
  `fn:sort-with`, `fn:do-until`, `fn:while-do`,
  `fn:transitive-closure`, `fn:identity`, `fn:void`
- **Higher order** — `fn:op`, `fn:partial-apply`,
  `fn:function-annotations`
- **Types and reflection** — `fn:type-of`, `fn:schema-type`,
  `fn:atomic-type-annotation`, `fn:node-type-annotation`,
  `fn:xsd-validator`, `fn:atomic-equal`, `fn:is-NaN`
- **Strings and chars** — `fn:char`, `fn:characters`, `fn:graphemes`,
  `fn:pad-string`, `fn:scan`, `fn:regex`, `fn:matching-segments`,
  `fn:hash`, `fn:collation`, `fn:collation-available`
- **URIs and QNames** — `fn:build-uri`, `fn:parse-uri`,
  `fn:decode-from-uri`, `fn:parse-QName`, `fn:expanded-QName`,
  `fn:in-scope-namespaces`
- **Date/time** — `fn:build-dateTime`, `fn:parts-of-dateTime`,
  `fn:unix-dateTime`, `fn:civil-timezone`, `fn:seconds`
- **Numbers** — `fn:parse-integer`, `fn:divide-decimals`,
  `math:e`, `math:sinh`, `math:cosh`, `math:tanh`
- **Element/map bridging** — `fn:element-to-map`,
  `fn:element-to-map-plan`, `fn:map-to-element`
- **Other** — `fn:current`, `fn:message`, `fn:location`,
  `fn:system-properties`, `fn:unparsed-binary`, `fn:invisible-xml`
- **`array:`** — `build`, `empty`, `foot`, `trunk`, `index-of`,
  `index-where`, `items`, `members`, `of-members`, `slice`, `split`,
  `sort-by`, `sort-with`
- **`map:`** — `build`, `empty`, `entries`, `filter`, `items`

## 2. XSLT — +9 elements, 0 removed; +50 attributes on 22 elements

**Method.** `//p[@class='element-syntax']` in both documents (78 blocks
in 3.0, 89 in 4.0); element name from the start tag, attribute names
from the `name = value` region with `<!-- Category/Content -->`
comments stripped. The first parse of this disagreed with a plain
element-name count — it silently dropped 5 elements from the 3.0 side,
and was fixed before any number here was written down.

**New elements (9):** `xsl:array`, `xsl:array-member`, `xsl:field`,
`xsl:item-type`, `xsl:note`, `xsl:package-location`,
`xsl:record-type`, `xsl:select`, `xsl:switch`. **None removed.**

**New attributes, by element:**

| element | added |
|---|---|
| `xsl:output`, `xsl:result-document` | `canonical`, `csv-header`, `csv-quote-character`, `csv-separator`, `escape-solidus`, `indent-attributes`, `indent-unit`, `json-lines`, `line-ending` (+ `select` on `result-document`) |
| `xsl:stylesheet`, `xsl:transform` | `fixed-namespaces`, `main-module`, `schema-role` |
| `xsl:package` | `fixed-namespaces`, `schema-role` |
| `xsl:if` | `else`, `then` |
| `xsl:for-each-group` | `merge-when`, `split-when` |
| `xsl:mode` | `as`, `copy-namespaces` |
| `xsl:text` | `cdata`, `select`, `separator` |
| `xsl:map` | `duplicates`, `select` |
| `xsl:apply-templates`, `xsl:for-each` | `separator` |
| `xsl:when`, `xsl:otherwise`, `xsl:matching-substring`, `xsl:non-matching-substring` | `select` |
| `xsl:value-of` | `cdata` |
| `xsl:sequence` | `as` |
| `xsl:accumulator-rule` | `capture` |
| `xsl:analyze-string` | `compiled-regex` |
| `xsl:evaluate` | `trusted` |
| `xsl:import-schema` | `role` |

## 3. Error codes

**Method.** XSLT family: `//a[@id]` beginning `err-`. XPath/F&O family:
`//a[@id]` beginning `ERR`. (The two shapes are the ones
`tools/spec-queries.lisp` already documents.)

| document | 3.x | 4.0 | new | retired |
|---|---|---|---|---|
| XSLT | 229 | 238 | 24 | 15 |
| F&O | 67 | 92 | 28 | 3 |
| XPath | 23 | 46 | 26 | 3 |

XPath 4.0's new codes include twelve `XQ*` codes — node constructors
are now shared into XPath, so XQuery's dynamic/type errors come with
them.

## 4. Grammar

XPath 126 → 195 productions, XQuery 239 → 299. **The raw diff
overstates novelty.** A mechanical suffix rule (`XTest` → `XNodeType` /
`XType`) alone pairs 17 of the 44 retired XPath productions with new
ones; by eye the residue contains more of the same
(`PITest`→`ProcessingInstructionNodeType`, `AnyKindTest`→`AnyXNodeType`,
`SimpleForClause`→`ForClause`, `SimpleLetClause`→`LetClause`,
`ContextItemExpr`→`ContextValueRef`, `Param`→`TypedFunctionParam`,
`SingleType`→`CastTarget`, `ForwardStep`/`ReverseStep`→`FullStep`+`Axis`).
No count of "genuinely new productions" is asserted here, because the
pairing is a reading and not a measurement. What IS nameable is the new
*syntax*, each backed by its own production:

- **Record types** — `RecordType`, `AnyRecordType`, `TypedRecordType`,
  `FieldDeclaration`, `FieldName`
- **Enumeration types** — `EnumerationType` (`enum("a","b")`)
- **Choice item types** — `ChoiceItemType` (`(A | B)`)
- **JSON node kinds** — `JNodeType`, `GNodeType`, `XNodeType`,
  `AnyXNodeType`, `JRootSelector`, `DynamicNodeTest`
- **`let` in XPath, with destructuring** — `LetClause`, `LetBinding`,
  `LetValueBinding`, `LetMapBinding`, `LetArrayBinding`,
  `LetSequenceBinding`
- **`for member` / `for entry` / key / value, and `at $i`** —
  `ForMemberBinding`, `ForEntryBinding`, `ForEntryKeyBinding`,
  `ForEntryValueBinding`, `PositionalVar`
- **Keyword arguments** — `KeywordArgument`, `KeywordArguments`,
  `PositionalArguments`
- **Node constructors in XPath** — `NodeConstructor`,
  `ComputedConstructor`, `CompElemConstructor`, `CompAttrConstructor`,
  `CompDocConstructor`, `CompTextConstructor`, `CompCommentConstructor`,
  `CompPIConstructor`, `CompNamespaceConstructor`
- **String templates** — `StringTemplate`, `StringTemplateFixedPart`,
  `StringTemplateVariablePart`
- **`otherwise`** — `OtherwiseExpr`; **`but with`** — `ButWithExpr`
- **Pipelines** — `PipelineExpr`; **method call** — `MethodCall`
- **Mapping arrows** — `MappingArrowTarget`, `SequenceArrowTarget`
- **Union name tests** — `NameTestUnion`, `UnionNodeTest`
- **Inline namespace declarations** — `NamespaceDecl`,
  `DefaultElementNamespaceDecl`
- **Binary and hex integer literals** — `BinaryIntegerLiteral`,
  `HexIntegerLiteral`
- **Named constants** — `Constant`
- XQuery additionally: `WhileClause`, `TraceClause`, `ItemTypeDecl`,
  `NamedRecordTypeDecl`, `ParamWithDefault` / `ParamListWithDefaults`,
  `StringInterpolation`, `FinallyClause`, `ContextValueDecl`,
  `CurrentVar` / `NextVar` / `PreviousVar`

## 5. The incompatibility that lands on work already done

spec:xpath-40#id-incompatibilities-31 “Incompatibilities relative to XPath 3.1”,
first item: **comparisons between numeric values of different types are
now performed as decimals, not as doubles.** The
spec's own example — `3.1 = 3.1e0` now returns **false**, because the
exact value of `3.1e0` is
`3.100000000000000088817841970012523233890533447265625`. The stated
reason is transitivity, "a prerequisite for certain sorting and
grouping algorithms".

This is the exact property the `b2-operator-promotion-2026-09` arc
recorded as failing under 3.1 semantics: *"a three-item order across
precisions is not transitive — the cell pins two."* The B.1/B.2
promotion kernel (`ck:common-promoted-type`, `ck:promotable-p`) and
every door that consults it therefore have a **version-dependent**
answer in 4.0, not merely an extended one. Other items of
spec:xpath-40#id-incompatibilities-31 “Incompatibilities relative to XPath 3.1”:

- `fn:format-integer` — a circumflex grouping separator now reads as a
  radix (`format-integer(1234,"9^999")`: `"1^234"` in 3.1, `"1621"` in
  4.0).
- "Implausible" expressions (e.g. `@code/text()`) may raise a static
  error, but a processor must offer a mode that accepts them.
- Errors in partial application / named function references /
  `fn:function-lookup` are now detected when the function item is
  **created**, not when it is called.
- Function coercion now applies to global and local variable bindings.
- An unprefixed function name in an XQuery function declaration is now
  in **no namespace**, not the default function namespace.

## 6. What landing this costs

Measured, not estimated:

- `spec-convert:convert` handles all six with **0 dropped characters**.
- `specs/to-semantic-xhtml.xsl` runs on them through this engine:
  XPath 4.0's 250 headings survive, 1,330 `@id` → 1,331, 240
  `section[@id]`. The corpus transform needs no change.
- Tracked bytes: 15.9 MB across six files (vs ~30 MB for the current
  corpus). `specs/*.xhtml` stay derived and gitignored.
- `tools/fn-signatures.xsl` does **not** apply to F&O 4.0 unchanged —
  the proto markup moved from inline `div` to a per-argument `table`.
  A 4.0 arm is a rewrite of the extraction, not a patch, and it is
  easier than the 3.1 one.

## 7. Staging proposal (nothing here is decided)

The three specs together are a program, not an arc. A defensible order,
cheapest-first, each stage standing on its own:

1. **Corpus only** — track the six, register them in
   `spec-convert:*documents*` and `spec-queries:*spec-files*`, extend
   the citation guards' key set. Buys: every 4.0 citation becomes
   checkable, and `spec-queries:query` answers over 4.0 immediately.
   No engine change, no conformance claim.
2. **The F&O 4.0 signature table** — a 4.0 arm for
   `tools/fn-signatures.xsl` over the new `table[@class='proto']`.
   Buys: the 103 new functions arrive as a *derived* table, so the
   function-call door types them without hand curation.
3. **A first function slice** — the clusters with no new type system
   behind them (sequence shape, predicates/folds, strings, `array:`,
   `map:`, `math:`). Roughly 60 of the 103, and each is a function, not
   a language change.
4. **The type system** — record, enumeration and choice item types.
   This is the gate to `xsl:record-type`, `xsl:item-type`, `xsl:field`,
   keyword arguments' defaults, and much of XQuery 4.0.
5. **XPath syntax** — `let`, `for member`/`for entry`, node
   constructors in XPath, string templates, `otherwise`, `but with`.
6. **JSON nodes in XDM 4.0** — a new node kind in the data model, plus
   `fn:j*`. The deepest change of the six stages.
7. **XSLT 4.0 instructions** — the 9 new elements and 50 attributes,
   most of which depend on 2–6.
8. **The version switch** — §5's incompatibilities mean 3.1 and 4.0
   answers differ on the *same* expression (`3.1 = 3.1e0`). Whatever is
   built must be selectable, not a replacement; the promotion kernel is
   where that decision has to live.

---

## 8. The F&O 4.0 signature table (stage 2) — built and falsified

`tools/fn-signatures-40.xsl`, the sibling of `tools/fn-signatures.xsl`.
Two files, not one parameterised file, because the markup convention
changed in four ways and **three of the four are silent** under the 3.1
selects. Output: **386 signatures, 381 distinct names, 171 (44%) with
optional parameters.**

### What changed, and which changes the old file would have absorbed

| # | change | 3.1 file's behaviour on 4.0 |
|---|---|---|
| 1 | a signature is a `<table>` with one `<tr class="arg">` per argument, not a run of sibling `<code>`s | structure differs; pairing becomes positional-free |
| 2 | **there is no `class="arg"`** | **LOUD** — terminates on the first signature: *"fn-31 emitted 0 argument(s) but 2 type(s) for array:append"* |
| 3 | the declared type is not always `class="type"` — named record types are left unclassed in argument position (2 of 609 rows: `fn:build-uri`'s `$parts`, `fn:build-dateTime`'s `$value`) | silent under-count of types against args — the misalignment 3.1's assertion (3) calls the one defect a signature table must never have |
| 4 | **optional parameters** (196 `:=` markers) — arity is a *range* | silent; the 3.1 row shape cannot express it |

Change 2 is caught only because 3.1's author asserted over the
emission's own operands rather than a re-derived expression. That
discipline is what made this a one-line diagnosis instead of a wrong
table.

### The type rule, and why it is cross-checked

The type is read from the row's `<span class="rt">` minus its
`class="as"` child — total across all 609 argument rows and all 386
return rows, where `class="type"` covers only 607. But the separating
comma is **sometimes inside the span and sometimes outside**: 213 of
the 607 comparable rows differ between the two derivations before a
trailing comma is stripped, and **0 after**. A naive span rule would
have shipped `"xs:integer?,"` as a type for every non-final argument.
The stylesheet strips one trailing comma and asserts the two
derivations agree on every row carrying both.

### The context-item column is gone, replaced by a measurement

3.1's stylesheet tests for a verbatim sentence — *"If the context item
is not a node, type error [err:XPTY0004]."* — carried by 15 sections.
**That sentence occurs 0 times in F&O 4.0** (the terminology is now
"context value", 84 occurrences). Carrying the test over would have
emitted `NIL` for every function: an under-count, which in that column
means a refusal silently not made.

It is not needed. 4.0 declares the defaulting *in the signature*: 75
argument rows have default expression `.`, covering exactly the 3.1
fifteen plus `fn:number`, `fn:string`, `fn:data`, `fn:siblings`,
`fn:location`, the `fn:j*` accessors, `fn:error` and the `xs:`
constructors. And the emitted table distinguishes the five the 3.1
proxy got wrong, from the markup alone:

```
("fn" "string-length"   1 0 NIL "xs:integer" "func-string-length"
     (("xs:anyAtomicType?" T NIL "fn:string(.)")))
("fn" "normalize-space" 1 0 NIL "xs:string"  "func-normalize-space"
     (("xs:anyAtomicType?" T NIL "string(.)")))
("fn" "node-name"       1 0 NIL "xs:QName?"  "func-node-name"
     (("xnode()?"          T NIL ".")))
```

`fn:string-length()` is `fn:string-length(fn:string(.))`, not
`fn:string-length(.)` — the correction 3.1's author records making by
hand is now read off the page.

### Falsification — all five closures, each broken and watched go red

| closure | perturbation | result |
|---|---|---|
| (1) partition closes | `$nested` → `()` | RED: *772 proto-classed but 386 outermost + 0 nested* |
| (2) every row has a name | name select → a class that does not exist | RED: *emitted a signature with no function name — array:append(…)* |
| (3) tokenized class test | `fs:cls(.,'return-type')` → `@class='return-type'` | RED: *fn:available-environment-variables has 0 return-type rows* — the 16 zero-arity signatures use `class="name return-type"` |
| (4) type cross-check | drop the trailing-comma strip | RED: *213 argument rows disagree, first `[xs:numeric,]` vs `[xs:numeric]`* — exactly the measured number |
| (5) defaults contiguous | a fixture whose interior argument has the default | RED on the bad fixture, GREEN on the good one (two-sided) |

The unperturbed stylesheet is green on all 386.

### Two more version-dependent semantics, visible in the table

1. **`node()` widened.** 4.0 has `xnode()` (an XML node), `jnode()` (a
   JSON node) and `node()` as the **union** of both — all three appear
   in the emitted types. So `node()` in a 4.0 signature does not mean
   what `node()` means in a 3.1 one. `fn:node-name` takes `xnode()?`.
2. **`fn(...)` replaces `function(...)`** as function-type syntax (44
   occurrences in the table).

Together with §5's decimal comparison, that is three places where 4.0
gives a *different* answer rather than an additional one. Stage 8's
version switch is not optional.

---

## 9. Landing (2026-09-20) — what the corpus cost, measured

### The suite total moved by a known amount

`tools/spec-corpus.lisp` enumerates its documents precisely so that
acquiring one cannot silently move the total. Measured in one run, both
arms:

```
BASELINE 18 docs: pass=171 fail=0
WITH-40  24 docs: pass=225 fail=0
```

**+54, which is exactly 9 × 6.** The `*specs*` docstring said the
eighteen contributed **162**; the measured baseline is **171**, because
nine of the eighteen have a retrieval present and therefore run an
extra `route-agreement` check. The docstring's running total had gone
stale; it now carries the measured numbers. This is the enumeration
doing its job — a prediction that was *nearly* right got corrected by
the run rather than absorbed by it.

The six 4.0 documents do **not** yet get that tenth check, which is why
the delta is 9 and not 10 per document.

### Six source defects, each verified against the retrieved bytes

The suite failed on first run. Every failure was verified as a property
of the SOURCE before being recorded — by counting the literal `id="X"`
(and `name="X"`, per the XInclude/XML-1.0 defect class) in the bytes
W3C served:

| document | defect | verification |
|---|---|---|
| F&O 4.0 | 2 duplicate ids (`dt-nondeterministic-wrt-ordering`, `dt-required-encoding`) | present **twice** in the retrieval |
| XDM 4.0 | 41 duplicate ids | 5 definition anchors written twice; **36 are the inline SVG diagrams** — each generated with its own `graph0`/`node1`/`edge1…` sequence, and the document carries several, so they collide |
| XDM 4.0 | 1 dangling link (`Node`) | **0** occurrences as `id=` or `name=` |
| XSLT 4.0 | 2 duplicate ids (`element-otherwise`, `element-when`) | present **twice** |
| XSLT 4.0 | 10 dangling links | all **0** as `id=` or `name=`; six are `parse-note-*` grammar anchors, and one — `err-XTDE0770` — is a code 4.0 **retired** while the prose still links to it |
| XSLT 4.0 | 1 id-less section | the Pattern Syntax Summary appendix opens with an **unheaded, unanchored** `div2` carrying the pattern grammar's scrap table; the transform derives a section id from its heading's anchor and has nothing to name it with |

**These are drafts, and that does not lower the bar.** A REC is frozen
and its defect list with it; an editor's draft is edited, so this list
*will* move — a target that dangles today is a section someone is still
writing. Recording each by name is what turns that movement into a
failing check with a name in it on the next regeneration, rather than a
silently larger tolerance.

### One guard gained a key, and it is named rather than counted

`check-sectioning` hard-required zero id-less sections and had no
expectation mechanism. It now takes `:id-less-sections`, keyed by **the
id of the nearest enclosing section that does have one** — not by a
count. A count would let a second id-less section appear elsewhere in
the document and still read as expected, which is the under-count this
suite exists to refuse.

Both new mechanisms were falsified:

```
drop one expected duplicate id  → FAIL xslt-40 ids — unexpected dup (element-otherwise)
drop the :id-less-sections key  → FAIL xslt-40 sectioning — 1 id-less (0 expected)
                                       — unexpected in (pattern-syntax-summary)
```

### The runnable claim holds on all six

```
xpath-40                   body byte-identical (2211878 bytes)
xquery-40                  body byte-identical (3069143 bytes)
xslt-40                    body byte-identical (3850434 bytes)
functions-and-operators-40 body byte-identical (5567793 bytes)
serialization-40           body byte-identical  (478612 bytes)
xpath-datamodel-40         body byte-identical  (729031 bytes)
```

`spec-queries` parity: **113 checks, 0 failures**, over **21 keys** —
the six 4.0 keys resolve.

### What deliberately did NOT change

`tools/section-anchor-check.lisp` stays at eleven documents and 66
checks. It excludes the XSLT 3.0 Last Call Working Draft because *a
draft is not citable as normative*, and the six 4.0 editor's drafts
fall under that rule a fortiori. They are registered in
`spec-queries:*spec-files*` — **querying** a draft is how one finds out
what it says; **citing** it is a claim about where the engine's
behaviour comes from, and a draft cannot yet be that.

`src/eval/fn-signatures-40-derived.lisp` (386 rows) is tracked and
freshness-gated but is **not** an ASDF component: nothing reads it
until the function-call door does, and adding it sooner would load 386
rows into every image for nothing.

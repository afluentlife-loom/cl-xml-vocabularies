# XSLT 4.0 drafts: errata found while implementing

These are places where a tracked draft looks wrong or internally inconsistent. They were found while
implementing against the draft (X41, X42, X44 queues, 2026-10-17) and are collected here for an upstream report.

Each item is cited by document and section anchor, never by line number. The anchors are the `id`s in the
tracked files:
- specs/xslt-40.xml: XSLT 4.0, Editor's Draft 15 September 2026, https://qt4cg.org/specifications/xslt-40/
- specs/xslt-streaming-40.xml: XSLT Streaming 4.0, Editor's Draft 13 October 2026.
- specs/xpath-40.xml: XPath 4.0, Editor's Draft 15 September 2026.
- specs/functions-and-operators-40.xml: XPath and XQuery Functions and Operators 4.0, Editor's Draft 11 November
  2026 (items 25, 27 and 31).
- specs/serialization-40.xml: XSLT and XQuery Serialization 4.0, Editor's Draft 11 November 2026 (item 30).

Quotations are verbatim from the tracked files. Where the engine had to choose a reading, the item says which
one it took and where.

Items 12 to 17 quote XSL Transformations (XSLT) Version 4.0, Editor's Draft of 28 October 2026. Each has an
**Upstream** block: the QT4CG thread that decides it, as last checked, and what to change here when it resolves.
`tools/upstream-threads` re-checks every thread in one command. Item 18 quotes XPath and XQuery Functions and
Operators 4.0 and XML Path Language (XPath) 4.0, both Editor's Drafts of 28 October 2026. Item 19 quotes the XSLT
4.0 Editor's Draft of 11 November 2026 and is recorded on this page only; later Functions and Operators 4.0 items
are in docs/fo-40-draft-errata.md.

## 1. spec:xslt-streaming-40#classifying-built-in-functions “Classifying Calls to Built-In Functions” `#classifying-built-in-functions`: two entries say "See" with no target

In the list of built-in functions with their operand usages, two entries are a dash and "See" with nothing after
them:
- `array:foot – See`
- `array:trunk – See`

Every other "See" entry in the list links to its own subsection, for example `fn:accumulator-after – See 12.9.1
Streamability of the accumulator-after Function`. These two have no link and no subsection.

Engine reading: tools/stream-usages.xsl declares both entries as source defects, and their handlers derive the
usage from the functions' `last()`-based equivalents (%LAST-EQUIVALENT-USAGE in src/eval/stream-type.lisp, X41a).

## 2. spec:xslt-40#static-context “Initializing the Static Context” `#static-context`: map: and array: are missing from the statically known functions

spec:xslt-40#static-context “Initializing the Static Context” lists them as "The functions defined in [Functions and Operators 4.0] in namespaces
http://www.w3.org/2005/xpath-functions and http://www.w3.org/2005/xpath-functions/math". The map and array
namespaces are not named.

The draft's other static contexts do name them:
- spec:xslt-40#static-expression “Static Expressions” `#static-expression`: "The functions defined in [Functions and Operators 4.0] in the fn, math, map, and
  array namespaces".
- spec:xslt-40#evaluate-static-context “Static context for the target expression” `#evaluate-static-context`: "All functions defined in [Functions and Operators 4.0] in the fn, math,
  map, and array namespaces".

spec:xslt-40#static-context “Initializing the Static Context”'s second clause covers map: only for "The functions defined in this specification". Read literally,
array:size would not be callable from an ordinary XPath expression in a stylesheet.

Engine reading: the map and array functions are available, as spec:xslt-40#static-expression “Static Expressions” and spec:xslt-40#evaluate-static-context “Static context for the target expression” say.

## 3. spec:xslt-40#fallback “Fallback” `#fallback`: "not defined in XSLT 3.0"

The sentence: "There are two situations where a processor performs fallback: when an extension instruction that
is not available is evaluated, and when an instruction in the XSLT namespace, that is not defined in XSLT 3.0, is
evaluated within a region of the stylesheet for which forwards compatible behavior is enabled."

In a 4.0 specification this should presumably say XSLT 4.0. The sentence matters for instructions that 4.0
defines and 3.0 does not, such as xsl:switch, xsl:array and xsl:select.

Related engine lead (X42c), fixed in X43a: ELEMENT-FORWARDS-COMPATIBLE-P treated a version above 3.0 as forwards
compatible under a 4.0 compile, so an undefined xsl: element in a version="4.0" region took its xsl:fallback where
it should be XTSE0010 (XSLT 4.0 xsl-record-009). The threshold is now the processor's version
(VERSION-FORWARDS-COMPATIBLE-P).

## 4. spec:xslt-40#func-document “fn:document” `#func-document`: the corpus uses option keys this section does not define

Recorded so the report can say which side moves. The section's options table has `strip-space` and
`trust-external`. The XSLT 4.0 test suite (fn/document, document-4012a..4014, -4030..4033, -4043, -4044, -4051)
passes `strip-space-2684` and `trusted` instead. `trusted` is an fn:transform option.

Under the option parameter conventions that the section invokes, an undescribed key is a type error. Either the
corpus is ahead of the draft (issue 2684 is its likely reference), or behind it.

## 5. Typographical (XSLT 4.0)

- spec:xslt-40#named-types-in-packages “Named Types in Packages” `#named-types-in-packages`: "the visibility of selected types to hiddenusing an xsl:accept declaration"
  is missing a space ("hidden using").
- spec:xslt-40#named-types-in-packages “Named Types in Packages” `#named-types-in-packages`: "the intepretation of any type name" should be "interpretation".
- spec:xslt-40#xsl-text “The xsl:text and xsl:value-of instructions” `#xsl-text`: "The xsl:text and xsl:value-ofelement have identical content models" is missing a space,
  and "element" should be plural ("elements").

## 6. XPath 4.0 `#id-record-test`: a note expects a JSON object to match a record type the rule does not let it match

The normative rule: "A record R matches a record type T if and only if the type annotation of R is a subtype of T".
A record's annotation comes from coercion: "Records are generally constructed by coercing a map (which may itself
be a record) to a required record type." Even `record()` "matches … an empty map whose type annotation is record()".

The same section's closing note: "JSON has no direct equivalent of XML’s element names; matching a JSON object such
as {longitude: 130.2, latitude: 53.4} relies instead on recognizing the property names appearing in the object.
XSLT 4.0, by integrating record types into pattern matching syntax, allows such an object to be matched with a
pattern of the form match="~record(longitude, latitude)"".

A JSON object read by fn:parse-json is a plain map, with no record annotation. So under the rule it does not
match `~record(longitude, latitude)`, and the note says that it does. The XSLT 4.0 test suite follows the note.
Nine cases apply `~record(…)` patterns to map constructors, fn:parse-json or fn:json-doc results: record-010,
-011, -012, -022, type-alias-010, -013, arrays-024, next-match-420 and transform-401. A tenth, mode-4002, applies
`~record(red)` and similar patterns to the single-entry maps that on-no-match="shallow-copy-all" makes with
map:entries, which are plain maps too (found once the test driver delivered its raw result).

Engine reading: the rule. A plain map is not an instance of any record type. The ten cases were listed as
expected failures (+RECORD-ANNOTATION-BOOKINGS+).

Resolved by the draft of 28 October 2026 (as checked on 2026-11-06): "A map M matches a simple record type T if and
only if the following conditions are satisfied" (xpath-40 #id-simple-record-types), so the rule now agrees with the
note. The engine follows it; the nine cases pass and +RECORD-ANNOTATION-BOOKINGS+ is gone. mode-4002 now matches its
patterns but still fails: shallow-copy-all copies the entry `green: 13` as the string "13"
(an engine gap, listed as an expected failure in +SHALLOW-COPY-ALL-ATOMIC-VALUE-BOOKINGS+).

## 7. XSLT 4.0 `#element-record-type` (draft of 13 October 2026): a link to an error code the draft does not define

A record field's initial value is described like this: "It is a type error [see ERR XTTY0570] if the result cannot
be coerced to the field type." The link's target, `#err-XTTY0570`, is not in the document, and XTTY0570 is not in
the draft's list of error codes. The draft of 15 September 2026 does not mention the code.

Engine reading: none yet, because `xsl:record-type` is not implemented. tools/spec-corpus.lisp lists the dangling
link by name, so a later draft that defines the code or drops the link turns the check red.
## 8. XPath 4.0 `#id-itemtype-subtype-aliases`: a recursive record type is a subtype of nothing but itself

**Resolved upstream; not reported.** The draft of 13 October 2026 (adopted 2026-10-19) rewrites this section as
§3.3.2.10 `#id-item-subtype-nominative-records`. It says "If A is a reference to a nominative record type and B
is a structural record type, then A ⊆ B is true if A and B define the same fields with the same names and the same
types", and adds by transitivity that "person ⊆ record(*)". The engine now follows that text
(EVAL::RECORD-TYPE-SUBTYPE-P). The 15 September analysis below is kept as a record.

### As found in the draft of 15 September 2026

The section's two rules for recursive record types:
- "If B is a reference to a recursive record type, then A ⊆ B is true if and only if A and B are references to the same named record type."
- "If A is a reference to a recursive named item type, then A ⊆ B is true if and only if A and B are references to the same named record type."

Read literally, the second rule makes a recursive record type a subtype of no other item type: not `record(*)`,
not `map(*)`, not `item()`. Each of these conflicts with another sentence:
- `item()`: §3.3.2.1 `#id-item-subtype-general` says "A ⊆ B is true if any of the following apply: … B is item()".
- `record(*)`: §3.2.8.3 `#id-record-test` says "The syntax record(*) matches any record: that is, any map with a type
  annotation identifying it as a record". It also says "A record R matches a record type T if and only if the type
  annotation of R is a subtype of T". So a record of a recursive type would match `record(*)` only if its type were a
  subtype of `record(*)`.
- A map type: the QT4 test suite's fn-random-number-generator-35a, -36a and -37a require `fn:random-number-generator()?next`
  to be an instance of `function() as map(xs:anyAtomicType, item()*)`. Its declared type is `function() as
  fn:random-number-generator-record`, and `fn:random-number-generator-record` is recursive.

Engine reading (EVAL::RECORD-TYPE-SUBTYPE-P, issue #20 call 2): the two "if and only if" rules decide every
comparison where B is a reference or a typed record type. There, references are compared by name and never unfolded.
Where B is `item()`, `record(*)` or a map or function type, A is unfolded one level and the ordinary rules are asked
of its fields. Each unfolding meets a strictly smaller part of B, so the judgment terminates.

The draft's own wording on the same subject is also inconsistent:
- The heading of §3.3.2.9 `#id-item-subtype-records` is "Subtyping Non-recursive Record Types".
- §3.2.8.3 `#id-record-test` sends recursive record types to §3.3.2.9 ("Rules defining whether one record type is a subtype of
  another are given in 3.3.2.9").
- §3.3.2.9 sends them on to §3.3.2.10.

## 9. F&O 4.0 Appendix C `#location-record`: `xs:positive-integer?` names no XSD type

`fn:location-record` declares its `line-number` and `column-number` fields as `xs:positive-integer?`. XSD has no
type of that name: the type is `xs:positiveInteger`. The same draft writes it correctly elsewhere, for example in
`fn:parsed-csv-structure-record`'s `get` field, "fn($r as xs:positiveInteger, $c as (xs:positiveInteger |
xs:string)) as xs:string". Still present in the draft of 13 October 2026.

Engine reading: `xs:positiveInteger` (EVAL::+BUILTIN-RECORD-ERRATA+, issue #20 call 4).

## 10. F&O 4.0 Appendix C: recursive references are written without the `fn:` prefix

Two built-in record types refer to themselves without a prefix:
- `fn:random-number-generator-record`: `next` is "fn() as random-number-generator-record".
- `fn:schema-type-record`: `base-type`, `primitive-type`, `members` and `simple-content-type` are written like
  "fn() as schema-type-record?".

Unprefixed, these names would be read in the default namespace for elements and types, where no record type is.
Appendix C says "These definitions are all in the standard function namespace". Every other reference between built-in
records is prefixed, for example `fn:matching-segment-record`'s `groups`, "map((xs:integer | xs:string),
fn:captured-group-record)". Still present in the draft of 13 October 2026.

Engine reading: an unprefixed name of a built-in record type, inside Appendix C, is in the `fn` namespace
(EVAL::%BUILTIN-RECORD-FIELD-TYPE, issue #20 call 4).

## 11. F&O 4.0 `#func-build-dateTime`: a note contradicts the coercion rules it cites

spec:fn-40#func-build-dateTime “fn:build-dateTime”'s Notes say: "The standard coercion rules apply, so (for example) the integral components may be
supplied as xs:double values". The argument is an `fn:dateTime-record`, whose integral fields are `xs:integer?`.
spec:xpath-40#id-item-coercion-rules “Item Coercion Rules” `#id-item-coercion-rules` says otherwise. Its implicit-casting table has no entry from `xs:double`
to `xs:integer`, and it gives that very case as its example: "an xs:integer will be cast to type xs:double, but an
xs:double will not be cast to type xs:integer". Relabelling needs "J is an instance of P", where P is `xs:decimal`
for `xs:integer`, and an `xs:double` is not one. Still present in the draft of 13 October 2026.

Engine reading: the normative coercion rule. `build-dateTime(map{'day': 3.1e1})` is XPTY0004, as QT4
fn-build-dateTime-gDay-coercion-from-xs-double expects (issue #20 call 1, once the argument is coerced to the
record type).

## 12. spec:xslt-40#id-shallow-copy-jnode “Shallow Copy: JNodes”: a Map JNode's copy admits only maps, where the worked example keeps a string-valued entry

The rule for a Map JNode builds the new map "as if by evaluating the instruction `<xsl:map
select="S" duplicates="'use-last'"/>`", and its note says: "This means that each item in S must either be a map, or
a JNode whose ·jvalue· is a map; the entries in these maps are merged to form the new map."

The worked example `Deleting Entries from a JTree` in spec:xslt-40#built-in-templates-shallow-copy “Built-in
Templates: Shallow Copy” `#built-in-templates-shallow-copy` reads otherwise. Of the child JNode with ·jkey·
"Title" and ·jvalue· "Computer Architecture" it says that xsl:copy "returns a copy of the JNode, with unchanged
content", which "results in the new map acquiring an entry with the same key and value as the original".

Read literally, the note refuses that string-valued child (XTTE3375). It would also merge the entries of a keyed
child whose ·jvalue· is a map into its parent, so the shallow-copy built-in would flatten every nested map instead of
being the identity transform the example says it is. xsl:map's own example `Constructing a map using template
rules` (spec:xslt-40#id-xsl-map-and-entry) leans on the example's reading too: its template returns a keyed JNode
whose ·jvalue· is an array into xsl:map.

Engine reading: the example's. A keyed JNode in S (a child, or a parentless copy of one) contributes the entry
{jkey: jvalue}; a JNode with no ·jkey· (a root) contributes its ·jvalue·, whose items must be maps; any other item
is XTTE3375 (XSLT::%JNODE-MAP-CONTENT, src/xslt/instructions.lisp). This applies to xsl:copy only.
xsl:map's own content is coerced as its section says (item 17), so a keyed JNode there contributes its
·jvalue·.

**Upstream** (checked 2026-11-06):
- Thread: https://github.com/qt4cg/qtspecs/issues/2926 “XSLT Shallow copy of a JNode map”, opened by ruv on
  2026-09-23. State OPEN, labels XSLT and Enhancement. Four comments, the last on 2026-09-23. The issue's
  `updated_at` is 2026-10-12 with no timeline event (most likely an edit of the opening post, which now reads
  "single-entry" where it read "singleton"). It was on no QT4CG agenda from 2026-09-29 to 2026-11-03.
- Where the text came from: https://github.com/qt4cg/qtspecs/pull/2912 “1777 Revise XSLT shallow copy for JNodes”
  (closes https://github.com/qt4cg/qtspecs/issues/1777), merged 2026-09-22 at meeting 181,
  https://qt4cg.org/meeting/minutes/2026/09-22.html. The editor at that meeting: "we won't really know until we've
  implemented it."
- The text as it stands on master:
  https://github.com/qt4cg/qtspecs/blob/master/specifications/xslt-40/src/xslt.xml, last commit 5ad7a099
  (2026-11-03). The note and the example read there as they do in the draft of 28 October.
- Background: https://github.com/qt4cg/qtspecs/issues/2922, closed with no action at meeting 187,
  https://qt4cg.org/meeting/minutes/2026/11-03.html. The PR #2878 JNode model stands, and #2922 is where ruv first
  proposed the conversion. https://github.com/qt4cg/qtspecs/issues/2615, closed 2026-09-04: the editor declined to
  make xsl:map-entry return a JNode because of backwards compatibility, so xsl:map is not going to take keyed JNodes
  as entries by that route.
- ruv (opened it): the note fails `<xsl:copy select='{ "a":(10), "b":(20) }/.'><xsl:copy-of
  select="*"/></xsl:copy>`, whose S holds integer-valued JNodes. ruv proposes converting the JNodes in S into
  single-entry maps keyed by their ·jkey· before the merge.
- Michael Kay (editor): he is working through use cases, and "there will probably be tweaks needed". He has not
  taken a position on ruv's conversion.
- Our reading is ruv's proposal, because it is the only reading under which the section's own examples run and
  shallow-copy stays an identity transform.
- Expected direction: the thread does not show one yet. The only concrete proposal on it is ruv's, which is ours.
- When it resolves:
  - If ruv's conversion is adopted, change nothing here except to cite the new text.
  - If the note stands as printed, change %JNODE-MAP-CONTENT's keyed arm so that a keyed JNode contributes its
    ·jvalue·, which must be maps.
  - The pinned check is `TEST-PLAN-0102-JNODE-BUILT-INS` in test/xqueryx-tests.lisp. Its checks
    ``internal record of 2026-11-06 shallow-copy: … is copied as a new parentless JNode`` (and shallow-copy-all) for a root map, a root
    array of maps, a nested root, a map entry and a map member, and
    ``internal record of 2026-11-06 #built-in-templates-shallow-copy `Deleting Entries from a JTree'``, would move.
  - The check's cases that would move: root-map, root-array-of-maps, root-nested, entry-map and member-map under
    shallow-copy and shallow-copy-all, and ex-deleting-entries. Each would become XTTE3375, because each holds a
    non-map-valued entry at some depth. root-empty-map would not move.
- Our report: drafted, not sent; sending it is the project maintainer's call.

## 13. spec:xslt-40#id-shallow-copy-jnode “Shallow Copy: JNodes”: a Sequence JNode's equivalence and its example disagree

The rule says: "If J0 is a Sequence JNode (that is, if its ·jvalue· V0 is a sequence of two or more
items), then the ·jvalue· of J1 is the result of the instruction: `<xsl:for-each select="V0"> <xsl:copy> SC
</xsl:copy> </xsl:for-each>`". For an inner xsl:copy of an atomic item or an array, spec:xslt-40#shallow-copy “Shallow
Copy” `#shallow-copy` says: "In all other cases (that is, where the selected item is an atomic item, or a function
item, including a map, record, or array), xsl:copy returns the selected item unchanged." and "The contained sequence
constructor in this case is ignored."

The example `Shallow Copy of an JNode representing a Sequence` copies `$array/3` of `[10, 20, (30, [40])]` with the
body `. + 1`. It says: "The result is a parentless JNode whose ·jvalue· is the sequence (31, 41)." The paragraph
after it says that "the sequence constructor is evaluated multiple times, once for each item in its ·jvalue·". The
equivalence gives (30, [40]).

The equivalence matters for the built-in rule. The shallow-copy body is `xsl:apply-templates
select="self::element()/@*"`, which is a type error on an atomic context item, so only the equivalence keeps the
identity template total over a sequence-valued entry.

Engine reading: the equivalence. An item that is not a JNode is unchanged, and a JNode item is copied by the same
rule with its own focus (XSLT::%COPY-JNODE's Sequence arm, src/xslt/instructions.lisp).

**Upstream** (checked 2026-11-06):
- Thread: https://github.com/qt4cg/qtspecs/issues/2926, the same thread as item 12, in its second and third comments
  (2026-09-23). State, activity and agenda as item 12.
- Where the text came from: https://github.com/qt4cg/qtspecs/pull/2912. The editor's comment of 2026-09-21 there
  revises the proposal for PR #2878's data model, so that xsl:copy of a Sequence JNode applies a shallow copy to each
  of its children. https://github.com/qt4cg/qtspecs/issues/2922 (closed, meeting 187) leaves that data model
  standing.
- Michael Kay (editor): evaluating the body once per item "gives very odd results", because the focus inside
  xsl:copy then depends on the kind of JNode being copied. He proposes evaluating the body once, with the Sequence
  JNode as focus, and wrapping its result in a Sequence JNode; iterating over the children is left to the
  stylesheet.
- ruv: agrees that the body should be evaluated once with the Sequence JNode as focus. ruv points out that
  `<xsl:for-each select="*"><xsl:copy>…` would then meet item JNodes and Sequence JNodes at different logical levels,
  and suggests always or never using a Sequence JNode in the mapping, or the `item::` axis as a workaround.
- Our reading is the printed equivalence, because the built-in identity template must not fail on a
  sequence-valued entry, and the equivalence is the only printed text that keeps it total. Sequence JNodes never
  arise from JSON, so the stakes are low.
- Expected direction: the editor's once-only proposal, which is neither the printed rule (implemented) nor the
  printed example.
- When it resolves:
  - Under the once-only proposal, %COPY-JNODE's Sequence arm becomes: evaluate BODY once with J0 as focus, and make
    the result J1's ·jvalue·.
  - Its built-in use (ON-NO-MATCH-JNODE) would then apply templates to the Sequence JNode's children, which needs
    the engine's j-children of a Sequence JNode (DOM::%J-CHILDREN) to be one child per item first, as
    xdm-40@2026-10-28 has them.
  - The pinned check is `TEST-PLAN-0102-JNODE-BUILT-INS` in test/xqueryx-tests.lisp. Its check ``internal record of 2026-11-06 `Shallow Copy of an
    JNode representing a Sequence': each item's xsl:copy returns it unchanged (Q4)``, and ``internal record of 2026-11-06 shallow-copy: a
    sequence entry is copied as a new parentless JNode`` (and shallow-copy-all), would move.
  - The check's cases that would move: ex-copy-sequence; entry-seq and entry-seq-maps under shallow-copy and
    shallow-copy-all; entry-seq+leaf-template and entry-seq-maps+leaf-template under shallow-copy.
- Our report: drafted, not sent; sending it is the project maintainer's call.

## 14. spec:xslt-40#built-in-templates-shallow-copy “Built-in Templates: Shallow Copy”: `Renaming Elements in a JTree` is not well-formed, and read literally it does not do what it says

Recorded as an erratum on 2026-11-06, by the project maintainer's decision. As printed, the example's stylesheet is not
well-formed XML, for two reasons:
- `<xsl:mode on-no-match="shallow-copy" streamable="true">` is never closed. The previous example writes
  `<xsl:mode on-no-match="shallow-copy"/>`. The engine's first check of the example missed this one, because the check
  supplies its own xsl:mode.
- `</xsl:map:entry>` closes `<xsl:map-entry key="'Remark'">`.

It also declares `streamable="true"` for a mode that is applied to the result of `parse-json`.

With both tags repaired and the rules read literally, the example does not do what the text says ("The way this
works is exactly the same as the previous example, except when processing the JNode whose ·jkey· is "Note""):
- `select="parse-json('input.json') => jtree()"` applies templates to the root JNode, not to its children as the
  previous example's `parse-json('input.json')/*` does. Its copy is a whole array, so the outer xsl:array gets one
  member, the array, and the result is nested one level deeper.
- The Note JNode is a Leaf, which has no children, so its `<xsl:apply-templates/>` gives the empty sequence and
  "Remark" maps to ().

Measured result: `[[{"Title":…,"Authors":…,"Remark":(),"Price":42.6}]]`. The example probably wants
`select="parse-json('input.json')/*"` and `<xsl:sequence select="jvalue(.)"/>`.

Engine reading: the literal rules, with the two tags repaired.

**Upstream** (checked 2026-11-06):
- Thread: none. No qt4cg/qtspecs issue or PR names the example. Meeting 181,
  https://qt4cg.org/meeting/minutes/2026/09-22.html, discussed the example's `.*` pattern only. The example came
  with https://github.com/qt4cg/qtspecs/pull/2912. master's xslt.xml at 5ad7a099 (2026-11-03) still has both tags
  as printed.
- Our reading is the literal one, because an example is not normative and there is nothing to decide.
- Expected direction: none.
- When the example is corrected upstream:
  - The pinned check is `TEST-PLAN-0102-JNODE-BUILT-INS` in test/xqueryx-tests.lisp, ``internal record of 2026-11-06 `Renaming Elements in a JTree' as
    printed: the root array copied whole, Remark () (Q5)``. Re-run it with the corrected example, which should then
    give the previous example's result with "Note" renamed.
  - The check's case that would move is ex-renaming-entries.
  - This erratum is ours to report. It is drafted, not sent: nothing is posted upstream from here, and sending it is
    the project maintainer's call.

## 15. spec:xslt-40#id-shallow-copy-jnode “Shallow Copy: JNodes”: a parentless copy keeps its ·jkey·, which the data model excludes for a root

A smaller contradiction in the same section. The rule says: "The ·jparent· property of J1 is absent. The ·jkey· property
of J1 is the same as the ·jkey· property of J0." spec:xdm-40#id-JNodes “JNodes” says: "For a JNode representing the
root of a JTree, the ·jparent· and ·jkey· properties will always be absent." The section's own editorial note says
that it assumes the data model introduced by PR #2878.

Engine reading: the XSLT rule. DOM:MAKE-JTREE takes J0's ·jkey· as an optional second argument, which only
XSLT::%COPY-JNODE passes; xqueryx-tests' J1c, J3a and J6 census of the root constructor's callers names it.

**Upstream** (checked 2026-11-06):
- Thread: https://github.com/qt4cg/qtspecs/issues/2943 “Provide xsl:copy as a function”, opened by Michael Kay on
  2026-09-29. State OPEN, labels XQFO and Discussion. Six comments, the last on 2026-10-12 (ruv).
- Christian Gruen (2026-10-02): xsl:copy of a JNode makes a node with no ·jparent· but a ·jkey·, which DM40 does not
  allow, so the data model "may need to be revised".
- The other comments (Kay, ruv) are about an fn:copy function and renaming, not this point.
- Our reading is the XSLT rule, because the keyed parentless copy is what the Map JNode merge (item 12) reads its
  entries from.
- Expected direction: the data model revised to allow it, per Gruen's comment. Nobody has opposed that.
- When it resolves:
  - If the XSLT rule changes so that a copy has no ·jkey·, DOM:MAKE-JTREE's optional argument goes, and item 12's
    keyed arm needs another source for the key.
  - The pinned checks are xqueryx-tests J1c, J3a and J6 (the census of MAKE-JTREE's callers), and the keyed cases
    of `TEST-PLAN-0102-JNODE-BUILT-INS`.
  - The cases that would move: every shallow-copy and shallow-copy-all case of a keyed kind (entry-*, member-*),
    which shows `J[key]` on a copy without a parent.
- Our report: drafted, not sent; sending it is the project maintainer's call.

## 16. Not errata: the readings that follow the text as printed

These are recorded so that every thread in `tools/upstream-threads` has a block here, and so that a reader does not
take them for open questions.
- Text-only-copy of a JTree gives nothing. spec:xslt-40#built-in-templates-text-only-copy
  “Built-in Templates: Text-only Copy” says: "The built-in rule for document nodes, element nodes, and JNodes is
  equivalent to calling xsl:apply-templates with no select attribute". A Leaf JNode has no children, so no value
  becomes text. This departs from no sentence. The project maintainer decided on 2026-11-06 to keep the literal
  reading. No thread is tracked for it.
- xsl:apply-templates with no select on a map or array. spec:xslt-40#applying-templates “Applying
  Template Rules” says: "If the context item is a map or array, the default is jtree(.)/child::*."

  **Upstream** (checked 2026-11-06): https://github.com/qt4cg/qtspecs/issues/2695 “XSLT: apply-templates with maps,
  arrays, and JNodes”, closed by https://github.com/qt4cg/qtspecs/pull/2696, which was merged on 2026-07-28 at
  meeting 174, https://qt4cg.org/meeting/minutes/2026/07-28.html. The thread is settled and tracked only for a
  reopening. When it changes, look at EXEC-APPLY-TEMPLATES' no-select door (4.0 runs only; a version="3.0"
  stylesheet keeps XSLT 3.0's XTTE0510) and its pinned check, TEST-PLAN-0103-DEFAULTS.
- xsl:map's content is coerced to map(*)*, so a JNode whose ·jvalue· is a map contributes that
  map (spec:xslt-40#id-xsl-map-and-entry, and spec:xpath-40#id-item-coercion-rules “Item Coercion Rules”). No thread
  of its own. https://github.com/qt4cg/qtspecs/issues/2615 (closed 2026-09-04) is its background: xsl:map-entry
  keeps returning a map. When it changes, look at %COERCE-MAP-CONTENT and TEST-PLAN-0103-DEFAULTS. The draft's own
  xsl:map example does not run under this rule (item 17).

## 17. spec:xslt-40#id-xsl-map-and-entry: `Constructing a map using template rules` does not run as printed, and under the coercion rule it is XTTE3375

Found when xsl:map's coercion of its content was implemented. The section says: "The result of
evaluating the input sequence is coerced to the required type map(*)* (a sequence of maps): call this $maps." Its
note says the input "may contain JNodes whose ·jvalue· is a sequence of maps". spec:xpath-40#id-item-coercion-rules
“Item Coercion Rules” says: "If J is a JNodeDM and does not match R, then each item in the ·jvalue· of J is coerced to
type R by applying the coercion rules recursively."

The example wraps each top-level entry of a JSON map in an array unless its value is already an array. As printed,
it has three problems:
- Its second template rule is `match="jnode(*)"`. The pattern grammar is `JNodePattern ::= "jnode" "("
  JNodePatternSelector "," SequencePattern ")"`, so it needs a sequence pattern. The engine refuses the pattern
  (XTSE0340).
- `<xsl:apply-templates … mode="map-entries"/>` names a mode that the stylesheet declares as `<xsl:mode
  name="map:entries" …>`, so the templates are never used.
- With both repaired (`jnode(*, .*)`, one mode name) and the coercion rule applied, the first template returns the
  keyed JNode itself for an entry whose value is an array. Coerced to map(*), that JNode is its ·jvalue·, an array,
  which is not a map: XTTE3375. The example only works if a keyed JNode in xsl:map's input contributes the entry
  {jkey: jvalue}, which is item 12's reading of xsl:copy, and xsl:map's text does not say that.

Engine reading: the coercion rule (XSLT::%COERCE-MAP-CONTENT, src/xslt/instructions.lisp). A JNode in xsl:map's
input is its ·jvalue·'s items, so a root JNode, or a keyed JNode whose ·jvalue· is a map or maps, contributes
their entries. A keyed JNode whose ·jvalue· is anything else is XTTE3375. xsl:copy's reading (item 12) runs before
this and is unchanged.

**Upstream** (checked 2026-11-06):
- Thread: none names this example. The question underneath it, whether a keyed JNode contributes {jkey: jvalue}
  to a map under construction, is the one in https://github.com/qt4cg/qtspecs/issues/2926 (item 12), which raises it
  for xsl:copy only. https://github.com/qt4cg/qtspecs/issues/2615 (closed 2026-09-04) kept xsl:map-entry returning a
  map.
- Our reading is the printed coercion, because xsl:map's own note expects the JNodes in its input to be "JNodes whose
  ·jvalue· is a sequence of maps", which is what coercion delivers. Extending item 12's reading to xsl:map would
  depart from the printed text a second time, with no thread asking for it.
- Expected direction: none shown.
- When it resolves:
  - If the WG makes a keyed JNode an entry wherever a map is built, change %COERCE-MAP-CONTENT to take
    %JNODE-MAP-CONTENT's keyed arm.
  - The pinned check is `TEST-PLAN-0103-DEFAULTS` in test/xqueryx-tests.lisp, ``internal record of 2026-11-06 xsl:map content: …``. Its
    checks "a keyed JNode whose jvalue is a map is that map", "… two maps is both", "array members that are maps are
    their maps" and "jtree(map{'a': 1})/* is not a map (XTTE3375)" would move.
  - The check's cases that would move: r3-keyed-map-jnode, r3-keyed-maps-jnode, r3-member-map-jnode,
    r3-keyed-integer-jnode, r3-keyed-array-jnode and r3-ex-constructing-engine-patterns.
- Our report: drafted, not sent; sending it is the project maintainer's call.

## 18. F&O 4.0 spec:fn-40#func-replace “fn:replace”: an example the function-coercion rule refuses

Found when the engine's XSLT 4.0 function calls began to read fn:replace's `$replacement as (xs:string |
fn($match as xs:untypedAtomic, $groups as map((xs:integer | xs:string), xs:untypedAtomic)) as item()?)?`. The
section's Examples include `replace("abracadabra", "bra", upper-case#1)` with the result `"aBRAcadaBRA"` (fn-40@2026-10-28),
and its Rules say "The first argument, $match, is the string to be replaced, provided as xs:untypedAtomic".

spec:xpath-40#id-function-coercion “Function Coercion” says: "A type error is raised [err:XPTY0004] if, for any
parameter type, or for the result type, the relevant type in the signature of the supplied function and the relevant
type in the expected function type are substantively disjoint." It also says: "When function types are used as
alternatives in a choice item type, the supplied function is coerced to the first alternative for which coercion does
not raise a type error." upper-case#1's parameter is `xs:string?` and the expected one is `xs:untypedAtomic`. Neither
is a subtype of the other, and no value is an instance of both, so under spec:xpath-40#id-implausible-coercions
“Implausible Coercions”'s definition the pair is substantively disjoint. The function alternative then fails, and so
does `xs:string` (atomizing a function, FOTY0013). The call is a type error, and the example's result is never
produced. The same holds for the compiled-regex record's replace field, which declares the same type and which
spec:fn-40#compiled-regex-record says is "the same as the result of fn:replace($s, R?pattern, $r, R?flags)".

spec:fn-40#id-function-signatures-examples says "Where the proforma includes a section headed Examples, these are
non-normative." So the rule decides. The example is the kind of pair, bridged at the call by the untyped cast, that
six QT4 test cases were found to expect to pass.

Engine reading (the project maintainer, 2026-12-14): the example's, by default. upper-case#1 has LOWER arity than the
expected function type, and the same section says "If F has lower arity than T, then F is wrapped in a new function
that declares and ignores the additional argument; the following steps are then applied to this new function", with
an example that writes the new function with T's types. Read that way, the disjointness step compares the expected
signature with itself and never refuses; upper-case#1's own `xs:string?` is applied when the wrapper calls it, and
the untyped cast carries the match across. EVAL::%FN-40-CHECKABLE-TYPE reads a choice with a function type in it, so
the call coerces a supplied function to it (COERCE-ITEM-TO-CHOICE). QT4 fn-replace-117, fn-replace-270 and
fo-test-fn-replace-011 (the example, generated from F&O) pass, as do every-37, some-37 and fn-regex-032, which supply
lower-arity functions too. The literal reading, which compares upper-case#1's own parameter type and refuses, is kept
as the strict-text reading (the reading switch `lower-arity-coercion=letter`). A function of the SAME arity whose
type is disjoint from the expected one is still refused under every reading, and three QT4 cases that expect such a
pair to pass stay recorded as expected failures against the draft (+FUNCTION-COERCION-DISJOINT-BOOKINGS+).

**Upstream** (checked 2026-11-07):
- Thread: none raises it. A search of qt4cg/qtspecs issues for "substantively disjoint", "upper-case#1" and fn:replace's
  untypedAtomic callback found no thread on this conflict.
- Where the text came from: https://github.com/qt4cg/qtspecs/issues/1876 “`fn:replace`: Combine $replacement and
  $action parameters”, opened by ChristianGruen, closed 2025-04-08 by https://github.com/qt4cg/qtspecs/pull/1897 “1876
  In fn:replace(), merge the $replacement and $action parameters”, merged 2025-04-08. The $match argument has been
  xs:untypedAtomic since then.
- Adjacent: https://github.com/qt4cg/qtspecs/issues/2923 “Idempotent Coercion”, opened by michaelhkay on 2026-09-21,
  OPEN, 18 comments, `updated_at` 2026-10-19. It reopens function coercion, through record coercion. It does not
  discuss disjointness, but a change to function coercion there could reach this rule.
- Expected direction: none shown.
- When it resolves:
  - If the rule is relaxed for pairs that a call would bridge (the coercion-aware reading), change
    SEQUENCE-TYPES-SUBSTANTIVELY-DISJOINT-P, which both paths share, and remove all nine expected failures in
    +FUNCTION-COERCION-DISJOINT-BOOKINGS+. Keep %FN-40-CHECKABLE-TYPE's function-choice arm, so that fn:replace's
    parameter and the regex record's field still agree.
  - If the example is corrected (for example to `fn { upper-case(.) }`), change nothing here.
  - The pinned checks are xqueryx-tests TEST-D06A-FUNCTION-COERCION ("D06a choice": the three fn:replace refusals) and
    TEST-FUNCTION-COERCION-DISJOINT-BOOKINGS (9 rows).
  - The cases that would move: fn:replace#3/3 D, D-format-integer, D-upper-case, D-lower-case, fn:replace#4/3
    D-upper-case, and the three controls.
- Our report: drafted, not sent; sending it is the project maintainer's call.

## 19. spec:xslt-40#func-stream-available “fn:stream-available” and spec:xslt-40#func-document “fn:document”: a link to an error code the draft does not define

Found when the XSLT 4.0 Editor's Draft of 11 November 2026 was adopted, and recorded on this page only. Both sections gained a Security paragraph. fn:stream-available's reads: "If
function evaluation is sandboxed then a dynamic error is raised [see ERR XTDC0016] if the resolved value of the
supplied URI is not on the resource allow-list." fn:document's reads: "If function evaluation is sandboxed then a
dynamic error is raised [see ERR XTDC0016] if either (a) the resolved value of the $source URI is not on the resource
allow-list, or (b) the trust-external option is set to true." The link's target, `#err-XTDC0016`, is not in the document, and
XTDC0016 is not in the draft's list of error codes, which has no XTDC code at all. Like item 7, a code is cited
before it is defined.

Engine reading: none yet, because the engine does not sandbox function evaluation. tools/spec-corpus.lisp lists the
dangling link by name (`err-XTDC0016`, the xslt-40 entry's :dangling-links), so a later draft that defines the code
or drops the link turns the check red.

**Upstream**: drafted, not sent. Draft defects are recorded on this page and not posted; sending one is the
project maintainer's call.

## 20. Test-suite note: si-apply-templates-013 lacks the `schema_aware satisfied="false"` dependency (XSLT 3.0 and 4.0 suites)

A suite note, not a draft defect: notes on the W3C test suites are kept here, in a test-suite section of this
list. The engine follows the text, so the case is recorded as an expected failure. The note cites the suite's own
evidence, set out below.

- **The case.** si-apply-templates-013 (byte-identical in the 3.0 and 4.0 suites), "Non-Schema-aware built-in
  shallow-copy drops type annotation", asserts that an element copied by the shallow-copy built-in rule is
  `element(*, xs:untyped)`. It declares no `schema_aware` dependency.
- **The text.** The built-in shallow-copy rule is equivalent to `xsl:copy validation="preserve"`
  (spec:xslt-30#built-in-templates-shallow-copy). For an element, spec:xslt-30#validating-using-validation-attribute
  says "the copied element will have a type annotation of xs:anyType". Only a non-schema-aware processor "must
  treat any [xsl:]validation attribute with a value of preserve or lax … as if the value were strip"
  (spec:xslt-30#schema-aware-conformance).
- **The suite's own precedent.** built-in-templates-0301 (same author, 2021) tests the same rule on the same kind of
  input and carries `schema_aware satisfied="false"`. Its schema-aware twin, built-in-templates-0302, carries
  `schema_aware`.
- **The contradiction.** On a schema-aware processor, 013 contradicts import-schema-076 row `r`. That row copies an
  untyped element with `xsl:copy validation="preserve"` and expects `is-anyType="true"`. The only difference between
  the two cases is that 076 imports a schema, and the rule does not make that difference relevant.
- **Proposed change.** Add `<feature value="schema_aware" satisfied="false"/>` to si-apply-templates-013's
  dependencies, as 0301 has.

Engine reading: the text (xs:anyType); the case is recorded as an expected failure in
test/xslt30-driver.lisp's ceiling cases and in test/xslt40-gate.sexp.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 21. Test-suite note: evaluate-042 expects XPST0008 where its own set expects XTDE3160 (XSLT 3.0 and 4.0 suites)

A suite note, not a draft defect. Where the suite and the specification disagree, the engine follows the
specification: it raises the text's code, and the case is recorded as an expected failure. Every quotation below
was read through tools/spec-queries.lisp.

- **The case.** evaluate-042 (tests/insn/evaluate, byte-identical in both suites): on its second iteration the
  target `$p1 + $p2` refers to `$p2`, which neither `with-params` nor `xsl:with-param` supplies. It expects
  XPST0008 alone.
- **The text.** spec:xslt-30#dynamic-xpath, kept word for word in spec:xslt-40#dynamic-xpath: "[ERR XTDE3160] It is
  a dynamic error if the target expression is not a valid expression (that is, if a static error occurs when
  analyzing the string according to the rules of the XPath specification)." An undeclared variable is XPath's
  static error XPST0008, so the instruction's error is XTDE3160.
- **The suite's own precedent.** evaluate-012 and evaluate-013 were changed in 2017 "from XPST0051 to XTDE3160": the
  suite moved a target's static errors to XTDE3160 and left this case behind.
- **Proposed change.** Expect XTDE3160, or accept `XTDE3160 | XPST0008` if the suite wants to admit processors
  that report the underlying XPath code.

Engine reading: the text (XTDE3160); the case is recorded as an expected failure in
test/xslt30-driver.lisp's ceiling cases and in test/xslt40-gate.sexp, and listed under "W3C test cases this engine
fails on purpose" on docs/conformance-beyond-the-w3c-suites.md.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 22. Test-suite note: error-0600a and function-40-903 expect XSLT 2.0's XTTE0600 (XSLT 3.0 and 4.0 suites)

A suite note. The engine raises XSLT 3.0's code for an explicit parameter default that does not convert, and the
cases are recorded as expected failures. Every quotation below was read through tools/spec-queries.lisp.

- **The cases.** error-0600a (tests/misc/error, both suites, marked XSLT20+, a `version="2.0"` stylesheet): a
  template parameter `as="xs:integer"` whose default does not convert. function-40-903 (tests/decl/function,
  xslt40-test only, 2022, "Default value invalid for type"): an optional `xsl:function` parameter
  `as="xs:integer*"` with the default `1e7`. Both expect XTTE0600 alone.
- **The text.** XTTE0600 is XSLT 2.0's ("If a default value is given explicitly ... it is a type error if the
  default value cannot be converted to the required type"); spec-queries finds no definition of it in XSLT 3.0
  or the 4.0 draft. spec:xslt-30#parameter-type: "If no value was supplied by the caller, and if the parameter is
  not mandatory, then the default value is used as the supplied value as described in 9.2.2 Default Values of
  Parameters." and "[ERR XTTE0590] It is a type error if the conversion of the supplied value of a parameter to
  its required type fails." spec:xslt-40#parameter-type keeps the first sentence, and its XTTE0590 reads "the
  conversion of the supplied value of a parameter, or of the context item, does not match the required type".
  spec:xslt-40#default-values-of-parameters covers "a stylesheet parameter, template parameter, or function
  parameter".
- **Proposed change.** error-0600a: accept `XTTE0590 | XTTE0600`, or mark it XSLT20 only. function-40-903, a 4.0
  test: expect XTTE0590.

Engine reading: the text (XTTE0590); recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 23. Test-suite note: override-f-020 does not accept XTSE3055, the error written for it (XSLT 3.0 and 4.0 suites)

A suite note. The engine raises XTSE3055, the code the text writes for this case, and the case is recorded as an
expected failure. Every quotation below was read through tools/spec-queries.lisp.

- **The case.** override-f-020 (tests/decl/override, both suites), "Override conflicts with locally-declared
  function": the package overrides `p:f` inside `xsl:override` and also declares its own top-level `p:f` of the
  same arity. It accepts XTSE0770 or XTSE3050.
- **The text.** spec:xslt-30#package-overriding-components (4.0 the same): "[ERR XTSE3055] It is a static error if
  a component declaration appearing as a child of xsl:override is homonymous with any other declaration in the
  using package, regardless of import precedence, including any other overriding declaration in the package
  manifest of the using package." That is this case. XTSE3050 (spec:xslt-30#accepting-components) needs "two or
  more homonymous components to be accepted", and nothing is accepted twice here. XTSE0770 needs two functions
  with "the same import precedence", which holds only if an overriding declaration shares the package's import
  precedence; the text does not say so, and XTSE3055's "regardless of import precedence" points the other way.
- **Proposed change.** Add XTSE3055 to the case's any-of (or make it the expected code).

Engine reading: the text (XTSE3055); recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 24. Test-suite note: error-0720a to -d expect XSLT 2.0's static XTSE0720 for an attribute set that uses itself (XSLT 3.0 and 4.0 suites)

A suite note. The engine follows XSLT 3.0's treatment of an attribute set that uses itself, and the cases are
recorded as expected failures. Every quotation below was read through tools/spec-queries.lisp.

- **The cases.** error-0720a to -d (tests/misc/error, byte-identical in both suites, each marked XSLT20+ with a
  `version="2.0"` stylesheet). In 0720a a set names itself in its own use-attribute-sets; in 0720b two sets name
  each other; 0720c is a set naming itself; 0720d a cycle of three. Each set is used by an instruction the
  transformation executes (xsl:copy in the template matching `doc`, or xsl:element in the template matching `/`).
  Each expects XTSE0720 alone.
- **The text.** XTSE0720 is XSLT 2.0's ("It is a static error if an xsl:attribute-set element directly or
  indirectly references itself via the names contained in the use-attribute-sets attribute"); spec-queries
  finds no definition of it in XSLT 3.0 or the 4.0 draft. spec:xslt-30#circularity: "However, because such
  self-references have no practical utility, any requirement to evaluate an attribute set in the course of its
  own evaluation is considered an error." Its Note: "In previous versions of this specification, self-reference
  among attribute sets was defined as a static error. In XSLT 3.0 it is not always detectable statically,
  because attribute sets can bind to each other across package boundaries." The error is the general
  circularity, "[ERR XTDE0640] In general, a circularity in a stylesheet is a dynamic error." The 4.0 draft
  keeps all three (spec:xslt-40#circularity).
- **Proposed change.** Accept `XTDE0640 | XTSE0720` (each case evaluates the set, so a 3.0 processor raises
  XTDE0640), or mark the four XSLT20 only.

Engine reading: the text (XTDE0640 when the set is evaluated, whatever the stylesheet's declared version; a
cycle no instruction uses draws a warning); recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.


## 25. Test-suite note: seven streaming cases compare a double with a decimal as XPath 3.1 did (XSLT 4.0 suite)

A suite note. An XSLT 4.0 processor reads these cases' version 2.0 and 3.0 stylesheets by XSLT 4.0's rules
(spec:xslt-40#backwards-3.0: "In this specification, no differences are defined for XSLT 3.0 behavior"), and
the cases keep an expectation that XPath 4.0 changes. The engine gives the 4.0 answer and the cases are
recorded as expected failures. Every quotation below was read through tools/spec-queries.lisp.

- **The cases.** sx-gc-eq-016, -020, -021, -116, -120 and -121 (tests/strm/sx-GeneralComp-eq) and sx-if-213
  (tests/strm/sx-IfExpr). Each compares a computed xs:double with a decimal literal, for example
  `(@value*2) = 8.64` or `(PRICE ! (.+1)) = 5.95`, and expects the comparison to be true.
- **The text.** spec:fn-40#comp.numeric: "Comparison of mixed numeric types (for example xs:double and
  xs:decimal) now generally converts both values to xs:decimal." The double nearest 8.64 is not the decimal
  8.64, so the comparison is false.
- **Proposed change.** Mark the seven XSLT30 only, or write the 4.0 expectation beside the 3.0 one.

Engine reading: the text; recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 26. Test-suite note: five cases expect XPTY0019 or XPTY0020, which XPath 4.0 replaces by XPTY0004 (XSLT 4.0 suite)

A suite note, read as item 25's cases are. Every quotation below was read through tools/spec-queries.lisp.

- **The cases.** error-XPTY0019a, error-XPTY0020a and error-XPTY0020b (tests/misc/error), context-item-911
  (tests/decl/context-item) and analyze-string-085 (tests/insn/analyze-string). Each applies a path step to an
  item that is not a node, and expects XPTY0019 or XPTY0020.
- **The text.** spec:xpath-40#id-path-operator: "Error code XPTY0019 is replaced by XPTY0004."
  spec:xpath-40#id-axis-steps: "Error code XPTY0020 is replaced by XPTY0004." The engine raises XPTY0004.
- **Proposed change.** Accept XPTY0004 beside the 3.0 code.

Engine reading: the text; recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 27. Test-suite note: six cases read external entities or an external DTD without asking to (XSLT 4.0 suite)

A suite note, read as item 25's cases are. Every quotation below was read through tools/spec-queries.lisp.

- **The cases.** base-uri-051a and base-uri-051b (tests/fn/base-uri) read a document with an external entity,
  through fn:doc and fn:document. catalog-004 and catalog-012 (tests/misc/catalog) read stylesheets that use
  external entities. docbook-001 and docbook-002 (tests/misc/docbook) read a document with an external DTD.
  None sets the trust-external option. catalog-005 reads eight such stylesheets among the many it checks, and
  fails for another reason as well.
- **The text.** spec:fn-40#func-doc, the trust-external option: "Indicates whether processing the document may
  cause other external resources to be fetched (including, for example, external entities, an external DTD,
  …) Type: xs:boolean Default: fn:false()", and "A dynamic error is raised [err:FODC0016] if external
  resources are required (for example, external entities) that are not available because the trust-external
  option is not set to true." fn:document takes fn:doc's options. The engine raises FODC0016.
- **Proposed change.** Pass trust-external true where a case needs the entity or DTD, or accept FODC0016.

Engine reading: the text; recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 28. Test-suite note: evaluate-015 relies on xsl:evaluate being trusted (XSLT 4.0 suite)

A suite note, read as item 25's cases are. Every quotation below was read through tools/spec-queries.lisp.

- **The case.** evaluate-015 (tests/insn/evaluate): an xsl:evaluate with no `trusted` attribute evaluates an
  expression that calls a stylesheet function, which itself uses xsl:evaluate.
- **The text.** spec:xslt-40#dynamic-xpath gives the attribute as `trusted? = { boolean }〔'no'〕`.
  spec:xslt-40#incompatibilities: "The trusted attribute of xsl:evaluate is new in XSLT 4.0, and its default
  value is no. The target expression therefore has no access to external resources unless the stylesheet
  specifies trusted="yes"." Under spec:xslt-40#evaluate-static-context the security-sensitive functions the
  target expression refers to are then sandboxed, and the engine refuses the inner evaluation, XTDE3175.
- **Proposed change.** Add `trusted="yes"` to the case's xsl:evaluate, or mark it XSLT30 only.

Engine reading: the text; recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 29. Test-suite note: two cases expect XTDE3365 for a duplicate map key (XSLT 4.0 suite)

A suite note, read as item 25's cases are. Every quotation below was read through tools/spec-queries.lisp.

- **The cases.** si-fork-814 (tests/strm/si-fork) and sx-MapExpr-007 (tests/strm/sx-MapExpr) build a map with
  two equal keys and expect XSLT 3.0's XTDE3365.
- **The text.** spec:xpath-40#id-map-constructors: "If two or more entries have the same key value then a
  dynamic error is raised [err:XQDY0137]." The XSLT 4.0 draft gives the map constructor no rule of its own.
  The engine raises XQDY0137.
- **Proposed change.** Accept XQDY0137 beside XTDE3365.

Engine reading: the text; recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 30. Test-suite note: two cases expect the adaptive method to write `map{…}` (XSLT 4.0 suite)

A suite note, read as item 25's cases are. Every quotation below was read through tools/spec-queries.lisp.

- **The cases.** character-map-026 (tests/decl/character-map) and result-document-0304
  (tests/insn/result-document) serialize a map by the adaptive method and expect `map{"a":22}`.
- **The text.** spec:ser-40#adaptive-output: "A map item is serialized using the syntax of a [XPath 4.0]
  section MapConstructor without the optional map keyword, that is in the format {key:value, key:value,
  ...}." The engine writes `{"a":22}`.
- **Proposed change.** Expect the form without `map`, or accept both.

Engine reading: the text; recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 31. Test-suite note: format-date-en-029 reads a negative year with no year zero (XSLT 4.0 suite)

A suite note, read as item 25's cases are. Every quotation below was read through tools/spec-queries.lisp.

- **The case.** format-date-en-029 (tests/fn/format-date-en) formats the year -0055 with an era and expects it
  to be read as XSD 1.0 reads it, with no year zero.
- **The text.** spec:fn-40#date-time-duration-conformance: "In the 4.0 version of this specification, the
  value space includes values with year zero, and casting from xs:string accepts year zero in the lexical
  representation." So -0055 is the year 56 BC, as the engine formats it.
- **Proposed change.** Expect the 4.0 year, or mark the case XSLT30 only.

Engine reading: the text; recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 32. Test-suite note: variable-0120 expects a global variable not to be in scope in its own definition (XSLT 4.0 suite)

A suite note, read as item 25's cases are. Every quotation below was read through tools/spec-queries.lisp.

- **The case.** variable-0120 (tests/decl/variable): a global variable that overrides an imported one refers to
  its own name in its select, and the case expects XPST0008.
- **The text.** spec:xslt-40#global-variables: "In XSLT 4.0, a global variable is in scope within its own
  definition." The reference is then to the variable itself, a circularity, which the engine raises as
  XTDE0640.
- **Proposed change.** Accept XTDE0640 beside XPST0008, or mark the case XSLT30 only.

Engine reading: the text; recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 33. Test-suite note: function-1018 expects xsl:sequence to have no `as` attribute (XSLT 4.0 suite)

A suite note, read as item 25's cases are. Every quotation below was read through tools/spec-queries.lisp.

- **The case.** function-1018 (tests/decl/function): a function's `xsl:sequence as="xs:integer"` returns the
  string `banana`. The case accepts XTSE0090 or an empty result; its own description says the attribute is no
  longer allowed.
- **The text.** spec:xslt-40#constructing-sequences: "An as attribute is available on the xsl:sequence
  instruction." The value then fails its type, and the engine raises XPTY0004.
- **Proposed change.** Accept XPTY0004, or mark the case XSLT30 only.

Engine reading: the text; recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 34. Test-suite note: match-286 lists six patterns that XSLT 4.0 allows as invalid (XSLT 4.0 suite)

A suite note, read as item 25's cases are. Every quotation below was read through tools/spec-queries.lisp.

- **The case.** match-286 (tests/attr/match) compiles each line of match-invalid-patterns.txt as a pattern in
  a version 2.0 stylesheet, and expects every one to be refused.
- **The text.** spec:xslt-40#node-patterns gives `ArgumentP ::= VarRefXP | ConstantXP`, and XPath 4.0's
  Constant includes a negative number and `true()` (spec:xpath-40#id-constants). So `key('k', -1)`,
  `key('k', true())` and `doc(true())` are patterns. The same section: "If two functions are called, for
  example doc('a.xml')/id('abc'), it is no longer necessary to put the second call in parentheses", so
  `$v/id('aa')` and `doc('a.xml')/id('x')` are patterns. And `{}` is an empty map pattern
  (spec:xslt-40#id-map-patterns).
- **Proposed change.** Remove those six lines from the file, or move them to a 3.0-only case.

Engine reading: the text. The file's other lines, `` key('k', `a`) `` among them (a string template is no
Constant), are refused; recorded and listed as item 21's case is.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

## 35. spec:xslt-streaming-40#classifying-built-in-functions “Classifying Calls to Built-In Functions”: the list says it shows the equivalence for a defaulted argument, and does not show it

Found in the XSLT Streaming 4.0 Editor's Draft of 13 October 2026, in the same list as item 1. Every quotation
below was read through tools/spec-queries.lisp.

- **The text.** The section's introduction says: "For functions that default one of their arguments (typically
  to the context item), the relevant entry shows the equivalence, and the posture and sweep can in these cases
  be computed by filling in the default value for the relevant argument."
- **The list.** Each function appears once, at its longest form: `fn:data(A)`, `fn:name(I)`, `fn:path(N, A)`.
  No entry shows an equivalence. There is no entry for `fn:data()`, `fn:name()` or `fn:path()`, and the phrase
  "Equivalent to" does not occur in the list.
- **The 3.0 list.** XSLT 3.0's version of the same list, under the same sentence, has the rows the sentence
  describes, for example "fn:data() – Equivalent to fn:data(.)", "fn:name() – Equivalent to fn:name(.)" and
  "fn:path() – Equivalent to fn:path(.)".
- **Why it matters.** A reader who looks up `data()` finds only `fn:data(A)`, with nothing to say which value
  the missing argument takes. Read without the equivalence, a call with the argument left out uses no operand at
  all, and is grounded and motionless. With the equivalence, `data()` is `data(.)`, which absorbs the context
  item, and a streamable pattern or an absorbing function that uses it on a streamed node is not streamable.
- **Proposed change.** Either restore the equivalence rows, as XSLT 3.0 has them, or change the sentence to say
  that the default is taken from the function's signature in Functions and Operators 4.0.

Engine reading: the sentence's second half. A call that leaves out a defaulted argument is assessed as if the
default, as the function's signature declares it, were written (`%STREAM-40-DEFAULTED-ARGS` in
src/eval/stream-type.lisp). Under this reading the engine gives the same answers as under XSLT 3.0's list.

**Upstream**: drafted, not sent. Sending it is the project maintainer's call.

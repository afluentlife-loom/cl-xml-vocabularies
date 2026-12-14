# F&O 4.0 drafts: errata found while implementing

These are places where a tracked Functions and Operators 4.0 draft looks wrong or internally inconsistent. They
were found while implementing against the draft and are recorded here LOCALLY: nothing in this file has been posted
upstream (decision of 2026-11-12; decision of 2026-11-15, internal record of 2026-11-16).

Each item is cited by document and section anchor, never by line number. The anchors are the `id`s in the tracked
file:
- specs/functions-and-operators-40.xml: XPath and XQuery Functions and Operators 4.0, Editor's Draft 11 November
  2026, https://qt4cg.org/specifications/xpath-functions-40/ (fn-40@2026-11-11 through spec-queries).

Quotations are verbatim from the tracked file. Where the engine had to choose a reading, the item says which one it
took and where.

Earlier F&O 4.0 items were recorded with the XSLT 4.0 list before this file existed, and stay there:
docs/xslt-40-draft-errata.md items 9, 10, 11 and 18.

## 1. spec:fn-40#func-update “fn:update”: an error reference the draft does not resolve

Found in internal record of 2026-11-15 S2, adopting the draft of 11 November 2026. Among the section's error conditions, after the
FOUP0003 sentence, the draft prints:

"A type error is raised [ERROR errorref TY0004 NOT FOUND] if the value of rename is not a single xs:QName for an
XNode, or not a single atomic item for a JNode."

The bracket is where every other error condition of the section prints its code and link (`[err:FOUP0003]`,
`[err:FOUP0004]`); here the reference was not resolved to a defined code, and the rendered draft names none. The
sentence is new in the draft of 11 November 2026, with the `rename` action itself (internal record of 2026-11-15).

The test suite reads it as err:XPTY0004: qt4tests fn/update.xml fn-update-action-034 (`fn:update(parse-xml('<a><b/></a>'),
fn { .//b }, { 'rename': 'c' })`) expects XPTY0004, as do fn-update-action-018, -045 and -046 for a JNode's rename.

Engine reading: err:XPTY0004, as the corpus expects. FN::%UPDATE-NEW-NAME (src/fn/fn40-update.lisp) raises it for an
XNode's rename that is not a single xs:QName, and FN::%UPDATE-NEW-KEY for a JNode's that is not a single atomic item.
When a later draft prints the code, nothing here changes unless the code it prints is another.

**Upstream**: not raised, by decision (decision of 2026-11-12: draft defects are recorded here, not posted).

# XLink 1.1 conformance suite

A test catalogue for the W3C XML Linking Language (XLink) Version 1.1
(Recommendation, 6 May 2010), covering **markup conformance** (§3.2)
and **application conformance** (§3.3) as far as an application that
presents nothing can be tested: element-type classification, the seven
conformance constraints, the §4.2 element-type relationships, the closed
attribute list, role and arcrole identifiers (§5.5), href made absolute
by the method of XML Base (§5.4), the traversals a link's arcs define
with §2.3's outbound / inbound / third-party classification (§5.1.3,
§5.2), and linkbases (§5.1.5). It is meant to be run by any XLink
implementation, not only the one it was written beside — **Selvedge**,
whose engine is its first runner.

## Shape

The catalogue follows the conventions of the W3C XSLT 3.0 and QT3 test
suites, which every XSLT/XQuery implementer already parses:

    catalog.xml                      lists the test sets
    tests/<set>/_<set>-test-set.xml  the cases of one set
    examples/<section>-<n>.txt       the REC's own examples, verbatim

Each `test-case` carries a `description`, a `created` stamp, a `spec`
element naming the REC anchor the case exercises (the same id the
REC's own markup uses, so the case and the sentence are one lookup
apart), a `test` naming the document, and a `result` of assertions.

A document is given inline —

    <test><document><![CDATA[ ...an XML document... ]]></document></test>

— or as one of the REC's examples —

    <test><document example="simple-links-1" wrap="true"/></test>

With `wrap="true"` the example's text (a fragment as printed in the
REC) is placed inside `<wrap xmlns:xlink="http://www.w3.org/1999/xlink"
xmlns:my="http://example.com/">…</wrap>` before parsing; with
`wrap="extended"` the wrapper also carries `xlink:type="extended"`, for
a fragment the REC shows as the child of an extended link. That
wrapping is the only thing added to a REC example, and the driver's
check verifies every example file against a fresh extraction from the
REC. An example whose xlink:type values come only from its DTD's
#FIXED defaults names that DTD — also extracted verbatim from the REC,
as `<section-id>-dtd-<n>.txt` — with `dtd="extended-link-dtd-1"`; the
driver then parses `<!DOCTYPE wrap [ …the DTD… ]>` ahead of the wrapper,
so the defaults reach the document the way XML 1.0 §3.3.2 says they
must. Such a case also declares `<dependency
feature="dtd-attribute-defaults"/>`, for an implementation whose parser
does not supply them.

Where §5.1.3's prose composes two of its examples — the extendedlink of
`xlink-arcs-2` with "arc-type elements would go here", and the arcs it
then shows — a case writes `<document example="xlink-arcs-2"
insert="xlink-arcs-3" wrap="true"/>`: the second example's text is put
at that marker (which stays), and nothing else is added.

A document has a **base URI**, which is what XLink §5.4 resolves a
relative href against after any `xml:base`: the `base` attribute of
`document` when it has one (`<document base="http://example.org/catalogue/doc.xml">`),
else the URI of the test-set file that holds the case, as a QT3 source
is relative to its catalogue file. A case whose expected answer depends
on the base gives it explicitly, so the expected values do not depend on
where the suite is installed.

## Assertions

| assertion | meaning |
|---|---|
| `<assert-type xpath="/a/b">locator</assert-type>` | the element the XPath selects classifies as that XLink type: `simple`, `extended`, `locator`, `arc`, `resource`, `title`, `none`, `not-xlink` (no XLink type), or `invalid` (a type value XLink does not define) |
| `<assert-conformant/>` | the document contains no constraint violation |
| `<assert-violation constraint="cn-locator-atts" xpath="/a/l"/>` | at least one violation of that constraint is attributed to the element the XPath selects |
| `<assert-violation-count>2</assert-violation-count>` | exactly that many violations in the whole document |
| `<assert-href xpath="/a/l">http://example.org/x.xml</assert-href>` | the element's href, made absolute as §5.4 says (escaped from a LEIRI to an IRI, then resolved by the method of XML Base), is exactly that IRI, and no warning was raised |
| `<assert-href-warning xpath="/a/l"/>` | making the element's href absolute reports the syntax violation the implementation's URI library detected — a warning or an error, not a silent answer (§5.4: "should not recover silently") |
| `<assert-traversals xpath="/a/e" count="2">` `<traversal start="/a/e/r" end="/a/e/l" arc="/a/e/g" direction="outbound" show="new"/>` … `</assert-traversals>` | the linking element (extended or simple) the XPath selects defines exactly `count` traversals (when `count` is written), and for each `traversal` child one whose starting and ending participants are the elements `start` and `end` select (a resource-type element is local, a locator-type element stands for its remote resource, a simple link is both), whose arc is the element `arc` selects — `arc` absent meaning the implicit arc of a link with no arc-type element — and whose `direction` (`outbound`, `inbound`, `third-party`, or `unclassified` for local to local, which §2.3 does not define), `arcrole`, `title`, `show` and `actuate`, each checked only when written, match; an empty value means the attribute is absent on the arc. An element with a constraint violation defines no traversal (§3.3.1) |
| `<traversal … effective-show="none" effective-actuate="onLoad"/>` | (inside `assert-traversals`) the behavior an application is to APPLY: the arc's own show/actuate, except that a linkbase arc is treated as show="none" actuate="onLoad" whatever it says (§5.6, §5.1.5) |
| `<assert-linkbases count="3" trust="sandbox" suspend="true" max-depth="2">` `<linkbase uri-ends="tests/linkbase/cycle-b.xml" status="loaded" links="1" depth="2"/>` … `</assert-linkbases>` | traversing every linkbase arc of the document — and, chained, of every linkbase retrieved — meets exactly `count` linkbase arcs (when written), and for each `linkbase` child one whose ending resource's absolute URI ends with `uri-ends`, whose outcome is `status`, and — when written — from which `links` extended links were extracted at chain step `depth` (1 for the document's own arcs). `status` is one of `loaded`, `duplicate` (already retrieved: not again, so a cycle ends), `refused` (not trusted), `suspended` (traversal suspended at the user's option), `depth-limit` (beyond `max-depth`), `unavailable` (nothing to retrieve — not a violation), `not-xml` (retrieved, not XML: also a `require-xls-xml` violation). `trust` is `sandbox` (the default, above) or `none` (nothing retrieved); `suspend="true"` suspends traversal of linkbase arcs |

Constraint ids are the REC's anchors: `cn-type-value`, `cn-show-value`,
`cn-actuate-value`, `cn-locator-atts`, `cn-arc-duplicates`,
`cn-fromto-values`, `require-xls-xml`, plus `markup-reqs` (§3.2's
closed attribute list), `elementtyperel` (§4.2's "other combinations
are not conformant") and `link-semantics` (§5.5's "The identifier must
not be relative", for role and arcrole).

A case may declare a dependency an implementation may lack, and one
that lacks it reports the case as skipped: `remote-resources` (the case
retrieves linkbases — §5.1.5 — and `require-xls-xml` needs the ending
resource fetched) and `dtd-attribute-defaults` (xlink:type supplied by a
DTD's #FIXED defaults, as several REC examples rely on). Every remote
resource a case names is a **local fixture** in the case's own test-set
directory (`tests/linkbase/annotations.xml`, `tests/arc/not-xml.txt`,
…), reached by resolving the href against the document's base URI. An
implementation that supplies `remote-resources` is to retrieve them
under a **sandbox**: file: URIs inside the suite's directory are
retrieved, everything else is refused without being touched, so no case
reaches the network (two cases, `linkbase-013` and `linkbase-014`,
assert exactly that refusal). This driver supplies both dependencies —
its parser reads the internal subset as XML 1.0 §5.1 requires of every
processor, and the engine's linkbase loader takes the suite directory
as its sandbox root. The REC's appendix DTD
(`sample-dtd-appx-dtd-1`) is extracted with the rest but used by no
case: it is written with parameter entities, which this parser refuses
by name.

## Running

With this project's engine: `(load "tools/xlink-conformance.lisp")`
then `(xlink-conformance:run :verbose t)`; the gate runs it as the
`xlink-conformance` suite. With another implementation: parse
`catalog.xml`, classify and check each document, evaluate the
assertions above.

## Licence and provenance

The suite's own material — this catalogue (`catalog.xml`), the test sets
under `tests/`, their cases, the fixtures beside them, and this README —
is licensed under the **MIT License**, the licence of the Selvedge engine
and its Swift package (the repository's `LICENSE`). The catalogue states
the same in its `license` elements.

The REC examples under `examples/` are quoted verbatim from the W3C
document, XML Linking Language (XLink) Version 1.1, W3C Recommendation
6 May 2010, and remain under the **W3C Document License**; the driver
checks each against a fresh extraction from the REC, so none is edited.

The implementer and vendor name is **Selvedge**: each case's `created`
element names it as the author.

**Open:** the catalogue's namespace, `urn:x-xlink-conformance:catalog`,
is a vendor-free URN because no domain has been chosen for it. It stays
as it is until one is; a change of namespace will be a change to every
file of the catalogue, made at once.

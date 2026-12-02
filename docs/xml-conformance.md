# XML conformance — the W3C XML Conformance Test Suite

The measure for "this project speaks XML": every test of the W3C XML Conformance Test Suite
(xmlts20130923 — XML 1.0 2e–5e, XML 1.1 1e–2e, Namespaces in XML 1.0 1e–3e and 1.1 1e–2e) fed to this
project's XML reader. Runner: `tools/xmlconf.lisp`. Corpus: `data/corpora.sexp` `:xmlts` (a `:url` corpus:
https://www.w3.org/XML/Test/xmlts20130923.tar.gz, SHA-256 `9b61db9f…`, cached, not committed).

## How a case is judged

From the suite's own catalog (`testcases.dtd`): "All parsers must accept "valid" testcases"; "Nonvalidating
parsers must also accept "invalid" testcases"; "No parser should accept a "not-wf" testcase unless it's a
nonvalidating parser and the test contains external entities that the parser doesn't read"; "Parsers are not
required to report "errors"". A valid or invalid test with an `OUTPUT` must also report its data in the Second
Canonical Form (James Clark's Canonical XML plus notation declarations).

This reader is NON-VALIDATING and NAMESPACE-AWARE, and reads local external entities and subsets. So: valid and
invalid → accept; not-wf → refuse; error → either; OUTPUT compared in First Canonical Form (the event protocol does
not report notations). Not run, as the catalog directs: tests marked `NAMESPACE="no"` ("Parsers should enable
namespace processing except for tests marked …" — this reader cannot disable it), and tests whose `EDITION`
lacks 5 (the reader is 5th edition). XML 1.1 tests are RUN and reported as their own column.

Routes: every case is read three ways through `SCAFFOLD-PARSE` — a pathname (fn:doc, xsl:source-document), octets
with the file as location (fn:parse-xml's bytes), and the streamed producer (`OPEN-STREAM-DOCUMENT`, streamable
xsl:source-document). A case whose routes disagree is its own verdict.

## X0 — baseline, 2026-10-15, on 9d040ba8 (before any XML 1.1 work)

2585 tests in the catalog; 327 not run (313 earlier-edition only, 14 namespace-unaware only).

| column | run | pass | false accept | false reject | output mismatch | routes disagree |
|---|---|---|---|---|---|---|
| XML 1.0 (+ NS 1.0, errata) | 1992 | 1822 (91.5%) | 116 | 2 | 27 | 25 |
| XML 1.1 (+ NS 1.1) | 266 | 178 (66.9%) | 48 | 1 | 7 | 32 |

The catalog itself: this reader cannot read `xmlconf.xml` ("DTD attribute defaults on an element inside an
entity replacement — not modelled"), so the runner reads the catalog with cxml. One catalog defect worked around:
`eduni-misc` is given `xml:base="eduni/namespaces/misc/"`; its nine files ship in `eduni/misc/`.

### By cause

| # | cause | cases | spec |
|---|---|---|---|
| R1 | the STREAMED route cannot read external parsed entities: the producer thread calls SCAFFOLD-PARSE on octets with no location, so a relative SYSTEM id has nowhere to resolve (file and octet routes agree; streamed refuses "its text could not be read") | 57 (25 + 32) | XML 1.0 §4.2.2; route parity |
| A1 | DTD attribute-list declarations not checked against the grammar: AttType, EnumeratedType, DefaultDecl | 48 | §3.3, §3.3.1 [54]–[59], §3.3.2 [60] |
| A2 | entity declarations and external identifiers not checked against the grammar | 31 | §4.2 [70]–[74], §4.2.2 [75]–[76] |
| A3 | prolog / DTD structure: doctypedecl, markupdecl, SDDecl | 11 | §2.8 [28]–[30], §2.9 [32] |
| A4 | text and XML declarations in external parsed entities | 5 | §4.3.1 [77], §4.3.2 [79] |
| A5 | character and entity references in the DTD / content | 4 | §4.1 [66]–[69] |
| A6 | Name characters in DTD constructs (a PI target, a notation name … starting with #xD7 etc.) | 6 | Appendix B / §2.3 |
| A7 | notation declarations | 2 | §4.7 [82]–[83] |
| A8 | PIs, CDATA sections in the DTD or prolog | 4 | §2.6 [16]–[17], §2.7 [18] |
| A9 | encoding: a UTF-8 byte-order mark before a declared non-UTF-8 encoding (hst-lhs-007/-008) | 2 | §4.3.3, Appendix F |
| A10 | namespaces: rmt-ns10-012, rmt-ns10-044, rmt-e3e-12 | 3 | Namespaces 1.0 §3, NE08; XML 1.0 3e E12 |
| O1 | white space in element-only content (a DTD ELEMENT declaration) is not reported; Canonical XML reports it ("Ignorable white space is considered significant") — XDM drops it by design, the event stream should not | 10 | XML 1.0 §2.10 |
| O2 | attribute-value normalization of a NON-CDATA attribute (NMTOKENS, ID, IDREF, ENTITY, NOTATION …): leading/trailing spaces not discarded, runs not collapsed | 9 | §3.3.3 |
| O3 | white space arriving through an entity's replacement text inside an attribute value stays TAB/LF/CR (§3.3.3: "For a white space character … append a space character") | 2 | §3.3.3 |
| O4 | a CR from a character reference (`&#13;` via an entity) becomes LF | 1 | §2.11 (character references are not line ends) |
| O5 | two ATTLIST declarations of one attribute across a parameter entity: the later binds | 1 | §3.3 "the first declaration is binding" |
| O6 | an external entity referenced from inside another external entity resolves against the document, not the entity that declares it | 1 | §4.2.2 |
| O7 | a processing instruction inside the DTD is not reported (Canonical XML reports it before the element; XDM has no place for it, but the event stream drops it too) | 3 | §2.6, Infoset |
| F1 | DTD attribute defaults on an element inside an entity replacement — not modelled | 1 | §3.3.2 |
| F2 | an undeclared entity in a document whose internal subset has PE references (a VC, not a WFC) — XDM admits no unexpanded reference | 1 | §4.1 (E queue reading) |
| X1-a | XML 1.1 RestrictedChar written literally (C0/C1 controls) accepted | 35 | XML 1.1 §2.2 |
| X1-b | XML 1.1 version rules for external entities | 10 | XML 1.1 §4.3.4 |
| X1-c | XML 1.1 line ends: NEL / LS / CR-NEL in content and attributes | 7 | XML 1.1 §2.11 |
| X1-d | XML 1.1 other: rmt-001/-002 accepted (2); rmt-054, a C0 character reference in an entity value, refused when used (1) | 3 | XML 1.1 §2.8, §4.3.2 |
| X1-e | Namespaces 1.1 (rmt-ns11-005) | 1 | XML Names 1.1 §5 |

The A-causes are one class: the DTD scanner READS declarations for what it uses (entities, defaults, ID types,
element content) and skips the rest by quote-aware bracket matching, so a malformed declaration it does not use
is accepted. The X1 causes are the X11 queue's own work.

## X4 — at the X11 tip, 2026-10-15 (after R1, X1, X2, X3)

| column | run | pass | false accept | false reject | output mismatch | routes disagree |
|---|---|---|---|---|---|---|
| XML 1.0 (+ NS 1.0, errata) | 1992 | 1841 (92.4%) | 119 | 2 | 30 | 0 |
| XML 1.1 (+ NS 1.1) | 266 | 258 (97.0%) | 2 | 0 | 6 | 0 |

What moved, by cause (X0 numbering):
- R1 closed (85a1089d): the streamed producer resolves external entities against the document — every case gets
  one verdict from all three routes. The 57 cases it hid resolve to their own verdicts — in the 1.0 column, of 25:
  18 pass, 4 are false accepts and 3 output mismatches (already wrong on the file route, now counted under their
  cause).
- X1-a, X1-b, X1-c (CR LS), X1-d, X1-e closed (944163fc): RestrictedChar written literally, an entity's version
  against its document's (and 1.1's rules over every entity it reads), CR LINE-SEPARATOR as two line ends, a C0
  reference in an entity value kept a reference, Namespaces 1.1 Prefix Declared. One 1.0 case moved to pass with
  them: rmt-e2e-38, a 1.0 document invoking a 1.1 entity (XML 1.0 2e erratum E38).
- XML 1.1 column, what is left: ibm77n17/n18 (a NEL / LS inside an external entity's TEXT DECLARATION — the text
  declaration's grammar is not checked, the 1.0 class A4); six output mismatches, all 1.0 causes met in 1.1
  documents: O1 (rmt-047/-049/-050/-051, element-content white space) and O2 (rmt-034/-035, a CR from a reference
  in an NMTOKENS value).
- XML 1.0 column: A1–A10 (the DTD scanner accepts malformed declarations it does not use), O1–O7, F1, F2 — as X0
  states them; untouched by this queue.

Name characters needed nothing: XML 1.0 5th edition's NameStartChar / NameChar are XML 1.1's, so the reader's
existing (SIMD and octet) name paths are both versions' (no 1.1 table).

Cost (perf ratchet's xmark-shaped 3.6 MB document, `scaffold-parse`, best of 15, monotonic clock): a 1.0 document
49.2 → 49.6 ms (run-to-run 49.2–49.9 across today's base runs); the same document as 1.1, 60.7 → 51.0 ms (the
RestrictedChar check and the NEL/LS search are one typed pass where the line-end search alone used to be).

## The claim, and the QT3/QT4 measure (X3)

The engine claims XML 1.0 (5th edition) and XML 1.1 (2nd edition), and Namespaces in XML 1.0 and 1.1
(`:xslt30-referenced-spec-versions :ours :both`, src/eval/spec-rules.lisp). A DOCUMENT is read by the version its
declaration states (an unlabelled one is 1.0); the XPath/XQuery engine's own version is a host setting
(`fn::*xml-character-version*`, 1.1 under XSLT). The QT3/QT4 drivers now run an xml-version 1.1 case as 1.1
instead of skipping it: QT3 skips 65 → 32 on the affected sets (the 33), 30 of them pass; QT4 skips 377 → 68 (the
309), 302 pass — fn/graphemes alone 918 → 1189 of 1189. Booked: XQuery 1.1 end-of-line handling of the query
text (XQuery 3.1 §A.2.3.2; QT3/QT4 line-ending-Q004/-5/-6), and QT3 XML11-c0-001 through its XQueryX file (an XML
1.0 document holding `&#x7;`).

## X12 — at the X12 tip, 2026-10-15 (X12a–X12d)

| column | run | pass | false accept | false reject | output mismatch | of which the data model prescribes | failures |
|---|---|---|---|---|---|---|---|
| XML 1.0 (+ NS 1.0, errata) | 1992 | 1977 (99.2%) | 0 | 1 | 14 | 15 (14 + 1) | 0 |
| XML 1.1 (+ NS 1.1) | 266 | 262 (98.5%) | 0 | 0 | 4 | 4 | 0 |

HOW THE TABLE NOW COUNTS. `pass` and the verdict columns are the suite's judgement, as before. A case whose
outcome the XQuery and XPath Data Model 3.1 prescribes — this reader's application is an XDM instance — is shown
in the next column, with its sentence below, and is not a failure; `failures` is what is left. Every one was
checked case by case: the expected output equals ours once the item named is applied (element-content white space
dropped; DTD processing instructions dropped).

The prescribed cases, all three causes:
- O1, element-content white space (14 in 1.0: valid-sa-044/-059/-092, ext02, not-sa01, sa01, ibm32i04, ibm41i02,
  ibm01v01, ibm28v02, ibm29v01, ibm29v02, ibm43v01, ibm54v02; 4 in 1.1: rmt-047/-049/-050/-051). XML 1.0 §2.10
  asks a processor to "pass all characters in a document that are not markup through to the application"; the
  application is XDM construction (XDM 3.1 §6.7.3): "If the resulting Text Node consists entirely of whitespace
  and the [element content whitespace] property of the character information items used to construct this node
  are true, the content of the Text Node is the zero-length string. Text Nodes are only allowed to be empty if they
  have no parents; an empty Text Node will be discarded when its parent is constructed". The suite's Canonical XML
  reports it ("Ignorable white space is considered significant").
- O7, a processing instruction in the DTD (ibm28v02, ibm29v01, ibm29v02 — each also O1). XDM 3.1 §6.1.3: "If
  present among the [children], the document type declaration information item is ignored." The PIs of the
  internal subset are that item's children.
- F2, an undeclared entity under a DTD with parameter-entity references (rmt-e3e-13, invalid: WFC Entity Declared
  does not apply, so a non-validating processor would accept). XDM 3.1 §3.2: "All general and external parsed
  entities must be fully expanded. The Infoset must not contain any unexpanded entity reference information
  items." There is nothing to expand, so the reader refuses it by name rather than drop the reference.

What moved since X4, by item (each with its commit):
- X12a (b11b4ff7), the DTD scanner accepts malformed declarations it does not use — XML 1.0 §5.1: "Non-validating
  processors are REQUIRED to check only the document entity, including the entire internal DTD subset, for
  well-formedness", and "MUST report violations of this specification's well-formedness constraints in the
  content of the document entity and any other parsed entities that they read". False accepts 119 → 4 (1.0) and
  2 → 0 (1.1): ATTLIST [52]–[60]; ENTITY [71]–[76]; ExternalID/PublicID [75]/[83] (one owner for DOCTYPE, ENTITY,
  NOTATION); DOCTYPE head and tail [28]; NOTATION [82]; PIs in the DTD and the prolog [16]; CDATA after the
  document element; text declarations [77]; references in an attribute default (declared first, not external, not
  unparsed); an end tag inside an entity closing outside it (§4.3.2); a byte-order mark or UTF-16 against the
  declared encoding (§4.3.3). The A1–A10 causes of X0.
- X12b (f29fd03c), §3.3.3 white space from an entity's replacement text in an attribute value is #x20 (O3):
  valid-sa-108/-110, rmt-034/-035 (filed under O2 in X4; they were this cause).
- X12c (263506ba), DTD attribute defaults on an element inside an entity (F1): valid-ext-sa-013, and the catalog —
  `xmlconf.xml` now reads through this reader (2585 TEST, 207 TESTCASES, as cxml reads it). The runner keeps
  reading it with cxml, behind its one seam, so the catalog is not judged by the reader under test. Found on the
  way: xsl:source-document streamable='yes' re-parsed a snapshot with no location.
- X12d (46b4d26c, 340bdd12): §3.3.3 non-CDATA normalisation (O2: valid-sa-058/-096/-111, sa02, sa04, not-sa02/-03/
  -04, ibm32i03, and rmt-ns10-012 refused); §3.3 the first declaration binds for #IMPLIED too (O5, valid-sa-097);
  §4.2.2 the base of a declaration read through an internal parameter entity (O6, rmt-e2e-18); §4.3.3 one UTF-8
  byte-order mark in an external entity (invalid-bo-3, -6); WFC Entity Declared under standalone='yes'
  (not-wf-sa03, ibm32n09, ibm68n06); §2.11 a CR from a character reference stays a CR in content (O4,
  valid-sa-068).

Cost (perf ratchet's 3.6 MB scan-tags document, `scaffold-parse`, best of 15, monotonic clock): no DTD 49.6–51.3 ms
before, 49.9–50.9 ms after (run-to-run noise); a 4800-declaration internal subset alone 8.65 → 8.8 ms.

QT3 / QT4 / XSLT effect (X12e), case for case on the sets whose inputs carry a DOCTYPE, an entity or ATTLIST
declaration (in a file or inline), a byte-order mark or UTF-16 — QT3 16 sets (2348 cases), QT4 32 (6329), XSLT 3.0
132 (5941 run): the D1 base and the X12 tip give the same verdict for every case (QT3/QT4 compared per case; XSLT
per set and per failing case — the same 9). None was expected: the conformance suites' documents are well-formed,
and none declares a tokenized attribute that a query observes un-collapsed.

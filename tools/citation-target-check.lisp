;;;; tools/citation-target-check.lisp — does a §-citation name a section
;;;; the document it resolves to actually HAS?
;;;;
;;;; THE CHEAPEST ORACLE IN THIS CORPUS, and the last one to be written.
;;;; Every other check over citations needs a heuristic about prose — is
;;;; this phrase a section TITLE or ordinary English, is that document
;;;; name a DECLARATION or a passing mention. This one needs none: a
;;;; citation either names a number its document has, or it does not.
;;;; The section tables are derived from the tracked documents, so the
;;;; answer is read out of the specification rather than judged.
;;;;
;;;; WHAT IT FOUND ON THE DAY IT WAS WRITTEN: 324 of 1,454 checkable
;;;; citations — 22% — name a section that does not exist in the document
;;;; they resolve to, over 139 distinct (document, number) pairs.
;;;; `XPATH-31 §14` at 21 sites, `§18.1` at 8, and §17.2, §19, §20, §29
;;;; besides. XPath 3.1 has no sections up there at all: these are F&O and
;;;; XSLT numbers landing on XPath because src/dom/, src/eval/ and
;;;; src/types/ map to XPath 3.1 by DIRECTORY while the citations declare
;;;; no document of their own.
;;;;
;;;; SO IT IS A RATCHET, NOT AN ASSERTION. A suite that failed on all 324
;;;; would be red on the day it was written and switched off by the day
;;;; after, which is the failure mode this project has already paid for
;;;; once. *LEDGER* records the known pairs with their site counts; the
;;;; class may SHRINK freely and may not GROW. A pair not in the ledger is
;;;; a FAIL. A pair whose sites increased is a FAIL. A pair that drained
;;;; is a pass and prints TIGHTEN, because the ledger is then carrying an
;;;; entry that no longer describes anything.
;;;;
;;;; THE BAR MOVES ONLY BY FIXING. Draining a pair means deleting its
;;;; ledger line in the same commit — the count here goes DOWN by one and
;;;; that is visible in the gate total, which is the point. Adding a line
;;;; to make a red gate green is the one edit this file exists to make
;;;; conspicuous.
;;;;
;;;; WHY IT IS NOT THE SAME CHECK AS section-anchors. That one asserts the
;;;; derived table against the documents — is the TABLE right. This asserts
;;;; the CODE against the table — do the citations point into it. A table
;;;; can be perfectly derived and still be cited by numbers from another
;;;; specification entirely, which is exactly the state it found.
;;;;
;;;; ABSTENTION IS REPORTED, NEVER PASSED. A citation whose document has
;;;; no derived section table cannot be judged here. NINE spec keys are in
;;;; that position and each is named every run with its reason.
;;;;
;;;; IT WAS ELEVEN ON THE DAY THIS WAS WRITTEN, AND SAYING WHY IS THE
;;;; POINT. Two of the eleven were reported as FIXABLE rather than absent:
;;;; XML 1.0 and XML Names were TRACKED DOCUMENTS sitting in specs/ since
;;;; 2026-08-30 that were simply missing from the section-table generator's
;;;; list in tools/derived-tables.lisp. Acquiring a document and listing it
;;;; there are two steps and only the first had been taken, so 52 citations
;;;; went unchecked for one line of configuration apiece. Both were added
;;;; the same day and **all 52 resolve** — the checkable set went 1,454 ->
;;;; 1,506 and the ghost floor did not move. They were right all along and
;;;; nothing could say so.
;;;;
;;;; That is the argument for reporting a skip's REASON rather than its
;;;; count. A skip that could be a check is a different fact from one that
;;;; cannot, and the only actionable half is invisible in a total.
;;;;
;;;; A MOVING DRAFT IS CITED BY ANCHOR (internal record of 2026-11-01, David 2026-11-01). This
;;;; oracle sees a number its document LACKS, never one that resolves to
;;;; another section: the 28 October 2026 adoption moved 115 citations so,
;;;; with 0 checks red. A section number of a QT4 draft is therefore no
;;;; longer a citation form here. MOVING-SECTION-CITATIONS finds any, over
;;;; src/, tools/, test/ and *ANCHOR-CITED-DOCUMENTS*, and CHECK reds on one
;;;; that *MOVING-SECTION-LEDGER* does not name (ceiling 0 beyond it).
;;;; The anchor is the identity, with its title checked; a generated (dNeN)
;;;; anchor is refused, since every build renumbers those.

;; SPEC-COPIES (tools/spec-copies.lisp, internal record of 2026-12-01): a citation whose document
;; is a spec copy this tree lacks is unjudged, the copy named
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package "SPEC-COPIES")
    (asdf:load-system "cl-xml-vocabularies/spec-copies")))

(defpackage #:citation-targets
  (:use #:cl)
  (:export #:check #:report #:*ledger* #:*fixable-abstentions*))

(in-package #:citation-targets)

(defun sym (name package)
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defparameter *fixable-abstentions*
  '()
  "Abstentions with a KNOWN repair, distinguished from the ones that are
   unverifiable by construction — spec key -> what to do about it.

   EMPTY, and it has earned that twice. It opened with :XML-10 and
   :XML-NAMES, both reading `TRACKED but absent from the section-table
   :specs list'; both were added on 2026-09-02 and all 52 of their
   citations resolved. It then carried :SCAFFOLD-MUTATION, a PROJECT
   document with no section table because the corpus had never held a
   non-W3C one; it was derived the same day and 50 of its 55 citations
   resolved. Each entry was DELETED on being repaired rather than left to
   describe work already done.

   From internal record of 2026-11-10 to internal record of 2026-11-10 (both 2026-11-10) it carried :APPENDICES,
   not a spec key: every appendix citation of every spec, unjudged because
   no section table derived appendices. tools/spec-sections.xsl derives
   them now, and the entry is deleted with the abstention.

   Kept as an empty list, not deleted, because the DISTINCTION is the
   asset: the next document acquired-but-not-listed should land here and
   say so, instead of disappearing into a skip count beside nine
   abstentions nobody can act on.")

(defparameter *ledger*
  '(
   )
  "Known (SPEC-KEY SECTION-ID SITE-COUNT) citations naming a section the
   document does not have — the ratchet floor.

   EMPTY 2026-10-03: the last two corrected the same day — XPath 3.1
   §5.3 → §2 (EQName and URIQualifiedName are defined in Basics) in
   src/fn/context.lisp, SPARQL §4.1.5 → §4.2.3 (RDF Collections) in
   src/sparql/parser/main.lisp. Any ghost is now a NEW pair, and red.

   DRAINED TO 2 2026-10-03. The citation-repair arc (narrative
   citation-graph-on-edit-2026-10) declared, attached and corrected
   citations across src/ until eleven entries described nothing — each
   gate printed `DRAINED … Delete this ledger line' for them — and a
   twelfth (:SPARQL-QUERY \"§3.2.1\") went with its fix, e71d303b. The two
   left are the ghosts the edit hook's `unresolved-section' and this
   check both see: XPath 3.1 §5.3 (src/fn/context.lisp) and SPARQL Query
   §4.1.5 (src/sparql/parser/main.lisp).

   DRAINED 2026-09-02 from 324 sites over 139 pairs to 114 over 114, in
   three evidence-led passes and no guesses:

     - src/dom/ mapped :xpath-31 -> :xml-10. The parser layer's
       citations name XML 1.0 sections four to one over XPath's (44 vs
       10 of 113 undeclared). -34 sites.
     - src/dom/mutation.lisp mapped to :scaffold-mutation, the PROJECT
       document its own header says it implements. -39 sites.
     - 32 stale-EDITION numbers renumbered to the edition this engine
       implements, each by an EXACT TITLE MATCH in the current edition:
       F&O 3.0's §14.9.1 fn:parse-xml is 3.1's §14.7.1, XSLT 2.0's
       §16.3 Keys is XSLT 3.0's §20.2. -32 sites.

   FIFTEEN CONFIDENT WRONG DEEP-LINKS WENT WITH THEM, and this check
   could not have found any of them: they RESOLVED. `WFC: No < in
   Attribute Value (§3.1)` rendered as XPath's `Primary Expressions`,
   and a design document's §4.2 as XML 1.0's `Entity Declarations`. This
   oracle sees under-resolution only, so the direction it cannot see is
   the direction a wrong map is rewarded in.

   DRAINED TO 17 2026-09-02. docs/static-typing-scope.md derived as the
   THIRD project document, and the rest read one at a time: maps and
   arrays match a Function Test, XPath SS2.5.5.7, not the Element Test
   at SS2.5.5.3; fn:for-each-pair is F&O SS16.2.5; a QName's identity is
   XSLT SS5.1.1 Qualified Names; the html method's refusal of an XML
   declaration is Serialization SS7; SPARQL's REPLACE is SS17.4.3.15 and
   its aggregate algebra SS18.5.1; the empty-namespace-declaration
   node count is XDM SS6.4.

   TWO OF THEM LIVED IN A GENERATED FILE and could only be fixed in its
   GENERATOR: src/eval/fn-signatures-derived.lisp cites F&O SS14 and
   SS1.4 in header text that comes from tools/derived-tables.lisp. Editing
   the artefact would have been undone by the next regeneration, which is
   the whole reason that header moved into one definition.

   XPATH 2.0 ACQUIRED 2026-09-02 as document 24, and the ghost count
   ENDED WHERE IT STARTED — which is the acquisition working, not a
   wasted one. 20 citations moved from abstaining to checkable; 15
   resolved immediately and FIVE turned out to be mis-attributed, all in
   the same way: F&O numbering under an `XPath 2.0` label. fn:doc,
   fn:doc-available and fn:collection are F&O SS14.6.1-3, not XPath
   SS15.5.4-6; fn:position is F&O SS15.1; and a grouping-key comparison
   rule is XSLT SS14.1, xsl:for-each-group. Renumbered to the editions
   this engine implements, so 30 -> 35 -> 30 with twenty more citations
   under check than before.

   THE PATTERN IS NOW FIRM ENOUGH TO PREDICT. Acquiring a document
   RAISES this count before it lowers it, because abstention hides
   defects rather than preventing them: XSD 1.1 and XDM 3.1 surfaced 18,
   XPath 2.0 surfaced 5, SPARQL Update and XML 1.1 surfaced none. A
   document that abstains is not a document with no problems.

   SPARQL 1.1 UPDATE AND XML 1.1 ACQUIRED 2026-09-02 as documents 22
   and 23, both XHTML already and both taking the DOCTYPE-removal
   recipe. 44 and 56 sections, no new ghosts from either, and 16
   citations moved from ABSTAINING to resolving.

   XML 1.1 EARNED ITS PLACE ON ONE CITATION, and the reason is the
   sharpest case in this ledger for tracking a document rather than
   guessing. src/eval/spec-rules.lisp contrasts XML 1.0 and XML 1.1 on
   how a literal NEL survives, citing `XML 1.1 SS2.11'. XML 1.0 HAS a
   SS2.11 of its own — End-of-Line Handling — so before the acquisition
   that citation resolved to the WRONG DOCUMENT'S section. Not a ghost:
   a confident wrong link, in the one sentence whose whole point is that
   the two specifications DISAGREE there.

   AND ONE SITE SHOWED THE SPENT RULE WORKING AGAINST A FIX. A
   declaration written as a comment on the line ABOVE
   `(sp-error … (SS3.1.3)` is refused, because that comment carries a
   SS-citation of its own and the declaration is therefore SPENT — the
   guard doing exactly what it was built for. The repair is to name the
   document INSIDE the message, which is better anyway: the error a user
   sees now says which specification forbids the thing.

   DRAINED AGAIN 2026-09-02, 56 -> 31. The triage that made this pass
   cheap: for every remaining ghost, ask which tracked documents DO have
   that number, and read the answer next to the prose. Most resolved in
   one look — fn:current-dateTime stability is F&O SS15.3 not XSLT
   SS16.4; op:numeric-divide is F&O SS4.2.4 not SS4.5.4; a map used as a
   function is XPath SS3.11 Maps and Arrays; the type-hierarchy diagram
   is XDM SS2.7.4 Type System; character maps are XSLT SS26.1; XQuery's
   where and window clauses are SS3.12.5 and SS3.12.4, not SS3.10.x.

   THE SWEEP ALSO SAYS WHERE TO STOP. Eleven of the remaining numbers
   appear in NO tracked document at all, and that is now the ordinary
   case rather than a surprise: SS13.12 established that a citation can
   simply be wrong. Where the prose does not say which document it
   means, the honest move is to leave the ghost rather than pick the
   nearest plausible section — which is the one-candidate trap this
   ledger opened by refusing.

   DRAINED AGAIN 2026-09-02, 80 -> 53, one site at a time. A sample of
   what the last mile is made of, since it is no longer one pattern:

     - SS5.5.5 at five sites across two files is XSLT 3.0 SS5.5.3, The
       Meaning of a Pattern — the section that says what a step selects
       and what focus a predicate sees.
     - fn:round is F&O SS4.4.4, not SS4.5.3; fn:subsequence is SS14.1.8,
       not SS14.1.4; Turtle's numeric productions are SS2.5.2 Numbers,
       not SS2.5.5; RDF/XML's propAttr is the production at SS7.2.25.
     - `untypedAtomic promoted to xs:double' is not an F&O section at
       all — F&O SS3 is Errors and diagnostics. It is XPath 3.1
       SS3.1.5.2, the Function Conversion Rules.
     - Two SS17.3 citations in one file mean DIFFERENT documents: the
       array-function table is F&O SS17.3, and the one at the SPARQL
       evaluation boundary is SPARQL SS17.3 Operator Mapping. Only the
       prose distinguishes them.
     - And the bare-`XPath` trap again, in a line this arc had already
       touched: `F&O SS16.1.1 / XPath SS3.1.6' declares F&O for BOTH,
       because bare `XPath' names no edition. It reads correct and is
       not.

   ONE GHOST IS LEFT DELIBERATELY. eval.lisp:3068 says the review `had
   cited it as SS19.5, a number that appears' nowhere — the sentence is
   ABOUT a citation being wrong. Renumbering it would falsify the
   anecdote, so it stays, and this line is why.

   DRAINED FURTHER 2026-09-02, 127 -> 63. Three files turned out to be
   mis-MAPPED rather than mis-numbered, which is the pattern the src/dom/
   map correction started:

     - piece-xml.lisp is the OCTET SERIALISER and its SS7.x are the HTML
       output method, not XML 1.0. Assigned per site rather than by
       declaring one document: SS7.1 Markup for Elements for the void and
       expanded forms, SS7.2 Writing Attributes for minimisation, SS7.3
       Writing Character Data for script raw text, SS8 for the text
       method. Declaring `Serialization` alone would have resolved all
       ten to the WRONG subsection, which is the trade this module
       refuses.
     - piece.lisp cites the same design document mutation.lisp does: 12
       of its 16 undeclared citations name a section that document has
       against 8 for XML 1.0, and all EIGHT that resolve under both say
       `spec SS4.x` about the RUN-END column or the card table while
       rendering as XML 1.0 `Parsed Entities`. Mapped to the file.
     - sink.lisp cites XSLT throughout.

   AND ONE MISTAKE WORTH THE LINE IT COSTS. The first attempt wrote
   `XSLT SS5.7.2` and moved the count by two instead of thirteen. Bare
   `XSLT` is DELIBERATELY ABSENT from *DECLARED-DOCUMENTS* — it names a
   family without an edition — so those declarations declared nothing.
   The table says so in its own docstring and I walked into it anyway;
   the count is what noticed.

   DRAINED PER-SITE 2026-09-02, 160 -> 86. No structural lever left, so
   this pass was reading, with the tracked tables as the oracle:

     - F&O's casting chapter again, in spec-rules.lisp: SS18.1.2.3 /
       SS18.1.2.4 / SS18.3.2 / SS18.3.4 -> SS19.x, and SS4.2 / SS4.3 /
       SS19.1 / SS19.2 / SS19.3 needed only the DOCUMENT named, being
       already correct for F&O 3.1.
     - XDM: SS2.4.4 is not a section. `no typed value' is the
       typed-value Accessor SS5.14; the element and attribute type
       defaults are SS6.2 and SS6.3; and `arrays atomize by flattening'
       is not XDM at all but XPath 3.1 SS2.4.2 Atomization.
     - SPARQL UPDATE IS A DIFFERENT DOCUMENT and had no declared form,
       so `SPARQL Update SS3.1.3` matched the bare `SPARQL` row and was
       attributed to the Query REC, which has no such section. Added
       ahead of it, longest-first. The Update sites that named nothing
       now name it.
     - SS16.5 does not exist in F&O; all five sites are fn:function
       -lookup, which is SS16.1.1, and the banner covering reflection
       and apply is SS16.
     - registry.lisp's five SS17.2 sites are SPARQL Query SS17.2 Filter
       Evaluation — exactly what the EBV-mode code is about — and were
       resolving to XPath 3.1 by directory.

   SS13.12 WAS NOT ANOTHER DOCUMENT'S NUMBERING. IT WAS WRONG.

   `xsl:number (XSLT 2.0 SS13.12)' looked like the fourth numbering
   origin and is not one. Every XSLT document places Numbering at
   SS12 — XSLT 2.0 and 3.0, the 2002 working draft, and the 3.0 Last
   Call draft — while XSLT 1.0 puts it at SS7.7 and makes SS13
   `Messages`. Across all 21 tracked documents SS13.12 exists in
   exactly one place, F&O 3.0, as `fn:outermost`, which is not what
   any of these sites are about.

   So it was renumbered to what the engine implements: the instruction
   to XSLT 3.0 SS12 Numbering, the level rules to SS12.3 Numbering
   based on Position in a Document, and the format tokens to SS12.4
   Number to String Conversion Attributes. The SS12.5 sites went to
   SS12.3 with them — the same rules under a second wrong number, in
   the same functions.

   THE POINT IS THAT NOTHING COULD SAY SO BEFORE. This citation was
   wrong from the day it was written and survived every reading of the
   file, because reading cannot check a section number. It took a
   tracked document to contradict it.

   DRAINED AGAIN 2026-09-02, 234 -> 107, in four evidence-led passes:

     - docs/typing-rung-scope.md DERIVED and given a declared surface
       form. Cited from ten files by NAME, so a citation to it had been
       landing on whatever the citing file's directory maps to. Its 34
       sections are one sequence written TWO ways — `## 13. Title' for
       the first twenty-one and `## §29. Title' for the rest — and
       rejecting the second spelling would have made 13 of them
       invisible. -21 sites, no new ghosts.
     - F&O's casting sections renumbered to 3.1 and NAMED. eval.lisp
       quoted F&O verbatim under §18.1.2.3 / §18.1.2.4 / §18.3.3 /
       §18.3.4, which in 3.1 are §19.1.2.3 / §19.1.2.4 / §19.3.3 /
       §19.3.4 with identical titles — while a line two forms above
       already cited §19.3.4 for the SAME section. The file contradicted
       itself. §18.1 was left alone: it is correct for F&O 3.1 and only
       needed the document named.
     - XPath 2.0 comparison numbering: §3.5.1 / §3.5.2 -> §3.7.1 /
       §3.7.2, title-verified, the same class already fixed in
       ir-manifest.
     - THE XSLT 3.0 *DRAFT*. specs/xslt-lcwd30.xml was tracked (until
       2026-10-09) and had no spec key, so citations carrying its numbering resolved against the
       REC and named sections it does not have. Eight draft sections map
       to the REC by IDENTICAL TITLE — §3.6.4 Overriding Template Rules
       from a Used Package is REC §3.5.4, §5.8.2 Constructing Simple
       Content is §5.7.2, §21.1.2 is §21.2 — and 21 sites were
       renumbered to the edition this engine implements. The rest of the
       XSLT ghosts are not in the draft EITHER and have some third
       origin; they are left for reading.

   XSD 1.1 AND XDM 3.1 WERE ACQUIRED 2026-09-02, and acquiring a
   document RAISES this count before it lowers it: 54 citations moved
   from abstaining to checkable, 36 resolved and 18 did not. That is the
   acquisition working. Seven of the 18 were then repaired and are gone.

   The seven were one finding. XSD 1.1 Part 2 numbers its PRIMITIVE
   datatypes SS3.3.x — SS3.2 holds only anySimpleType and anyAtomicType —
   while XSD 1.0 numbered the primitives SS3.2.x. Citations reading
   `XSD 1.1 Part 2 SS3.2.15` were carrying 1.0 numbering under a 1.1
   name. Each was renumbered against the TITLE the tracked document
   gives, never against an assumed offset: SS3.3.4 float, SS3.3.5 double,
   SS3.3.9 date, SS3.3.15 hexBinary, SS3.3.16 base64Binary.

   OF THE ELEVEN LEFT FROM THAT ACQUISITION, several are not this
   document at all: `the design doc SS12` in src/xsd/symbol-walker.lisp
   names a project document, and SS19.2 and SS5.1.1 read as XSD 1.1
   PART 1 (Structures), which is a separate acquisition. They need
   reading, one at a time, like the rest.

   XSD 1.1 PART 1 WAS ACQUIRED 2026-09-04, and SS5.1.1 had already
   drained by then: no bare `XSD 1.1 SS5.1.1' citation exists in src/
   any more (checked by walking every current SS5.1.1 site — all four
   are XSLT 3.0's, declared or directory-resolved, unrelated to XSD).
   Superseded by an intervening edit to these files, not a Part 1
   misread that got fixed — so nothing there needed fixing here. SS19.2
   did not: read once the document existed
   to check it against, `instance-validator.lisp`'s comment (the
   xsi:type-unresolvable seam, three lines above XSI-TYPE-UNRESOLVED-P)
   named a section that has never existed in EITHER XSD 1.1 part —
   both documents' numbered sections top out at SS5 at the top level
   (deeply nested under SS3 and SS4; the rest is lettered appendices).
   The number was invented, not misattributed. The rule the comment was actually
   reaching for is QName resolution (Instance), SS3.17.6.3 — `the
   component resolved to is the entry in the table whose {name}
   matches the local name of the pair` — now an XLink-shaped citation,
   `spec:xsd-11-1#sec-cvc-resolve-instance`, and the ledger line is
   gone (0 sites). `the design doc SS12` is left as is: it is not a
   Part 1 (or Part 2) citation at all, so acquiring Part 1 could not
   have touched it — it needs `*declared-documents*` to recognise
   `the design doc' as a back-reference, a different repair.

   THE TWO SCAFFOLD-MUTATION PAIRS DRAINED 2026-09-03 BY EDITING THE
   DOCUMENT, NOT THE CITATIONS. docs/scaffold-mutation-spec.md wrote
   §6.1 through §6.8 as bold paragraph leads (`**6.4 Flatten
   semantics.**`) rather than headings, so the producer had nothing to
   derive and the four citations — all CORRECT — had no anchor to
   follow. Promoted to `### 6.N Title`; the table gained eight rows and
   the pairs drained on the next run, printing DRAINED + TIGHTEN, which
   is what this line replaced. Ghosts 19 -> 15 over 15 pairs, and the
   repair sits in the one place it belonged.

   WHAT IS LEFT NEEDS READING, NOT MATCHING. Number-matching across
   documents proposes XPATH-31 §3.5.2 -> XSLT 3.0 `Dependencies between
   Packages` for what is plainly XPath 2.0's General Comparisons, and
   FN-31 §4.5.3 -> XInclude `references Property Fixup`. A one-candidate
   match is not evidence; it is the shape of a confident wrong answer.

   THIS FILE IS REWRITTEN ONLY BY MEASUREMENT, and the commit that does
   it has to say what moved. That is the whole discipline: the rewrite
   above is legitimate because the ghost COUNT fell by 34 and every
   re-keyed pair points at a document the citations actually meant.

   SITE-COUNT IS A CEILING, not a fact to preserve. It is what the pair
   measured when the ledger was written; the check asserts the current
   count is no higher. Fixing citations lowers it, and the entry should
   be deleted when it reaches zero.

   ENUMERATED, so that adding a pair is an edit somebody has to make on
   purpose and the gate total moves by a known amount when they do.")

(defun squeeze (s)
  "S with every whitespace character removed — the form a title is
   compared to its target in, as spec-queries compares strip to parse."
  (remove-if (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page))) s))

(defparameter *draft-revisions*
  ;; the Editor's Drafts of 11 November 2026, retrieved 2026-11-15 and
  ;; adopted by internal record of 2026-11-15 S2; the review queue read through ADOPTION-REPORT
  ;; and the quotation scan (internal record of 2026-11-15/s2-adoption.txt)
  '((:xpath-40     . "e8a347c4a52aea28")
    (:xquery-40    . "d1b2a7d3167b8dab")
    (:xslt-40      . "af1cb204d83293c2")
    (:fn-40        . "888489d8f399c828")
    (:ser-40       . "4e522864966d4faa")
    (:xdm-40       . "c79e063e9f9bbafb")
    (:xslt-streaming-40 . "9371e78c8f183be4"))
  "For each MOVING document, the revision at which the code citing it
   was last read — the first 16 hex digits of the retrieval SHA-256
   recorded in that document's own {xml-fix} header.

   WHY THIS EXISTS. A citation to a frozen Recommendation is a pointer.
   A citation to a QT4 Community Group editor's draft is a pointer plus
   an implicit claim about WHEN: the draft is edited in place, so
   `spec:xpath-40#id-value-comparisons “Value Comparisons”' means `spec:xpath-40#id-value-comparisons “Value Comparisons” as it read when I wrote this'.
   That second half was unwritten until 2026-09-20, which made it
   unfalsifiable.

   HOW IT FAILS, WHICH IS THE POINT. Re-retrieving a draft
   (tools/spec-convert.sh) rewrites the tracked body and its header
   SHA. This table then disagrees with the header, CITED-DRAFT-REVISIONS
   goes red, and it NAMES EVERY FILE THAT CITES THAT DOCUMENT. The
   failure is not noise: that list IS the review queue — the code whose
   stated source just moved underneath it.

   The review is to re-read those citations against the new text and
   update this line. Updating the line without reading is possible, as
   it is for any ratchet; what is no longer possible is absorbing a
   draft update SILENTLY, which is what happened before this existed.

   WHY NOT A PER-REGION MARKER. A `;; XPATH-4.0 CONFORMING' comment
   convention was the obvious alternative and is strictly worse: it
   drifts from the code it marks, it cannot say WHICH revision it was
   true for, and it answers `is this 4.0 code' when the question one
   actually needs answered is `did my 4.0 code just change under me'.
   The citation edges already carry the region — file, line, function,
   section — for 1473 citations; this table adds the only thing they
   lacked. One row per document beats a marker per region.

   NOT A CEILING. A ratchet's number may drift up as work lands; this
   one changes only when a DOCUMENT changes, and the right response is
   always to look.")

(defun tracked-draft-revision (key)
  "The SHA-256 prefix recorded in KEY's tracked {xml-fix} header, or NIL
   when the document carries no such header (every frozen REC does not)
   or is absent from this checkout.

   Reads the HEADER rather than hashing specs/retrieved/: that cache is
   gitignored and may not exist on this machine, while the header is
   tracked and is what the conversion actually recorded. The claim being
   checked is `the tracked body came from THIS retrieval', and the
   header is where that claim lives."
  (let* ((files (let ((s (sym "*SPEC-FILES*" "SPEC-QUERIES")))
                  (and s (boundp s) (symbol-value s))))
         (file (cdr (assoc key files)))
         (path (and file (merge-pathnames
                          (concatenate 'string "specs/" file)
                          (asdf:system-source-directory :cl-xml-vocabularies)))))
    (when (and path (probe-file path))
      (with-open-file (s path :external-format :utf-8)
        (let* ((head (make-string 4000))
               (n (read-sequence head s))
               (text (subseq head 0 n))
               (at (search "sha256" text)))
          (when at
            (let* ((rest (subseq text (+ at 6)))
                   (start (position-if (lambda (c) (digit-char-p c 16)) rest)))
              (when start
                (let ((end (or (position-if-not (lambda (c) (digit-char-p c 16))
                                                rest :start start)
                               (length rest))))
                  (when (>= (- end start) 16)
                    (string-downcase (subseq rest start (+ start 16)))))))))))))

(defun cited-draft-revisions ()
  "(KEY EXPECTED ACTUAL CITING-FILES) for each entry of
   *DRAFT-REVISIONS*, where CITING-FILES are the source files whose
   citations name KEY.

   The citing files are computed even when the revision MATCHES, on
   purpose: the failure message's whole value is naming them, and a
   message that assembles its evidence only on the failing path is a
   message nobody has run."
  (let ((build (sym "BUILD-INDEX" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (skey (sym "EDGE-SPEC-KEY" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (efile (sym "EDGE-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (erev (sym "EDGE-REVISION" "CL-XML-VOCABULARIES/SPEC-COHESION")))
    (when (and build skey efile)
      (let ((edges (funcall build :root-rel "src/")))
        (loop for (key . expected) in *draft-revisions*
              collect (list key expected (tracked-draft-revision key)
                            (sort (remove-duplicates
                                   ;; a citation that NAMES its revision
                                   ;; (spec:KEY@REV#…, internal record of 2026-10-31) is not
                                   ;; in the queue: the draft moving does
                                   ;; not move what it read
                                   (loop for e in edges
                                         when (and (eq (funcall skey e) key)
                                                   (not (and erev (funcall erev e))))
                                           collect (funcall efile e))
                                   :test #'string=)
                                  #'string<)))))))

(defun date-revision-p (rev)
  "Is REV, the text after `@' in spec:KEY@REV#…, a revision's DATE, the
   draft's own (YYYY-MM-DD)? A citation names a revision by its date only
   (David, 2026-11-04, internal record of 2026-10-31 Q3): `citations use the date form only.
   The SHA16 form stays for resolving and verifying files' — KEY@SHA16 is
   spec-queries' and the register's, never a citation's identity, so one
   revision has one name in the corpus (internal record of 2026-11-04 S5)."
  (and (= (length rev) 10)
       (every (lambda (i) (if (member i '(4 7)) (char= (char rev i) #\-) (digit-char-p (char rev i))))
              '(0 1 2 3 4 5 6 7 8 9))))

(defun judge-fragment (edge)
  "One :spec-fragment EDGE judged, as (values VERDICT KEY FRAGMENT): VERDICT
   :abstain (no engine to resolve with), :unknown-revision (it names a
   revision the register does not hold), :undated-revision (it names a held
   revision by something other than its date, DATE-REVISION-P), :ghost (its anchor is not in the
   document), :mismatch (its title is not in the text the anchor marks) or
   :resolved; KEY the document judged against — the edge's key, or
   :|KEY@REV| for spec:KEY@REV#… (internal record of 2026-10-31), which spec-queries resolves
   through specs/drafts/register.xml to THAT revision's file.

   Factored out of GHOST-COUNTS (2026-10-31) so that the corpus and the
   revision pins (REVISION-PINS) are judged by one function.

   After an adoption, a :mismatch (the anchor retitled under the citation)
   or a :ghost (the anchor gone) of a moving draft routes to
   spec-continuity's CONTINUITY from the previous revision, and only its
   :changed and :no-successor reach a person (tools/spec-drafts.lisp,
   ADOPTING A NEWER DRAFT; internal record of 2026-11-04)."
  (let ((skey (sym "EDGE-SPEC-KEY" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (sid (sym "EDGE-SPEC-ID" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (etitle (sym "EDGE-TITLE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (erev (sym "EDGE-REVISION" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (pointer (sym "POINTER" "SPEC-QUERIES"))
        (docpath (sym "DOCUMENT-PATH" "SPEC-QUERIES"))
        ;; see GHOST-COUNTS: POINTER answers only with the engine underneath
        (engine (let ((f (sym "ENGINE-AVAILABLE-P" "SPEC-QUERIES"))) (and f (funcall f)))))
    (let* ((base (funcall skey edge))
           (rev (and erev (funcall erev edge)))
           (key (if rev (intern (format nil "~:@(~A@~A~)" base rev) :keyword) base))
           (fragment (string-left-trim "#" (funcall sid edge))))
      (flet ((verdict (v) (return-from judge-fragment (values v key fragment))))
        (when (or (null pointer) (not engine)) (verdict :abstain))
        ;; the document, its held revision or the register is a spec copy
        ;; this tree lacks (SPEC-COPIES, internal record of 2026-12-01): :absent, the copy
        ;; fourth — never a ghost, an unknown revision or a pass
        (let ((copy (spec-copies:call-skipping-absent
                     (lambda () (and docpath (ignore-errors (funcall docpath key))) nil)
                     #'identity)))
          (when copy
            (return-from judge-fragment (values :absent key fragment copy))))
        ;; a revision the register does not hold is REFUSED — not a ghost
        ;; (that the document lacks the anchor is not what is wrong), and
        ;; never dropped
        (when (and rev (not (and docpath (ignore-errors (funcall docpath key)))))
          (verdict :unknown-revision))
        ;; …and a HELD revision named by anything but its date — its SHA16,
        ;; which resolves — is refused as a citation (DATE-REVISION-P,
        ;; internal record of 2026-11-04 S5): the date is the citation's one name for it
        (when (and rev (not (date-revision-p rev)))
          (verdict :undated-revision))
        (let ((text (ignore-errors (funcall pointer key fragment)))
              (title (and etitle (funcall etitle edge))))
          (cond ((null text) (verdict :ghost))
                ((and title
                      (not (search (squeeze title)
                                   (squeeze (if (listp text) (format nil "~{~A ~}" text) text)))))
                 (verdict :mismatch))
                (t (verdict :resolved))))))))

(defun judge-section (edge)
  "One :spec-section EDGE judged, as (values VERDICT KEY SECTION): VERDICT
   :undeclared (neither the citation nor its place names a document),
   :untabled (its document has no derived section table, so nothing here can
   say), :ghost (the document has no such section) or :resolved; KEY is
   EDGE-SPEC-KEY's, SECTION the number as cited.

   Factored out of GHOST-COUNTS (internal record of 2026-12-03, decision of 2026-12-02) as JUDGE-FRAGMENT
   was, so that the corpus and the ports' sources (tools/port-citations.lisp)
   are judged by one function."
  (let* ((key (funcall (sym "EDGE-SPEC-KEY" "CL-XML-VOCABULARIES/SPEC-COHESION") edge))
         (section (funcall (sym "EDGE-SPEC-ID" "CL-XML-VOCABULARIES/SPEC-COHESION") edge))
         (derived (symbol-value (sym "*DERIVED-SECTION-TITLES*" "CL-XML-VOCABULARIES/SPEC-COHESION"))))
    (values (cond ((null key) :undeclared)
                  ((null (cdr (assoc key derived))) :untabled)
                  ;; an APPENDIX number (read since internal record of 2026-11-10) is judged
                  ;; like any other: the derived table has had appendix
                  ;; rows since internal record of 2026-11-10
                  ((funcall (sym "SECTION-ENTRY" "CL-XML-VOCABULARIES/SPEC-COHESION") section key) :resolved)
                  (t :ghost))
            key section)))

(defun ghost-counts ()
  "Current (SPEC-KEY . SECTION-ID) -> site count, plus the abstentions.

   Returns (values GHOSTS CHECKED RESOLVED ABSTAIN MISMATCHES UNKNOWN
   UNDATED ABSENT), ABSENT mapping a judged key to (COPY . COUNT) for the
   fragment citations whose document is a spec copy this tree lacks
   (internal record of 2026-12-01), UNDATED listing, as UNKNOWN does, each citation that names a
   held revision by its SHA16 rather than its date (internal record of 2026-11-04 S5), and where
   GHOSTS is a hash table, ABSTAIN maps a spec key to how many of its
   citations could not be judged, MISMATCHES lists the fragment
   citations whose TITLE is not in the text their fragment resolves to,
   and UNKNOWN lists (KEY REVISION FRAGMENT FILE LINE) for each fragment
   citation naming a revision (spec:KEY@REV#…, internal record of 2026-10-31) that the
   register of held revisions does not hold. A revisioned citation that
   the register DOES hold is judged, anchor and title, against that
   revision's file, and its ghost or mismatch carries the key KEY@REV.
   NIL when spec-cohesion is not loadable, so the caller can skip rather
   than report a green zero.

   TWO KINDS OF CITATION ARE JUDGED. A section citation (`XSLT 3.0
   §4.4.1`) resolves through the derived section table; a FRAGMENT
   citation (`spec:xslt-30#err-XTSE0265`, an XLink-shaped reference —
   see spec-cohesion:find-fragment-refs) resolves through
   spec-queries:pointer against the tracked document itself, and its
   title, when it carries one, must occur in the target's text. A
   fragment is the rung above a section number: it names one sentence,
   and either resolves or does not."
  (let ((build (sym "BUILD-INDEX" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (kind (sym "EDGE-KIND" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (skey (sym "EDGE-SPEC-KEY" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (sid (sym "EDGE-SPEC-ID" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (etitle (sym "EDGE-TITLE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (entry (sym "SECTION-ENTRY" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (erev (sym "EDGE-REVISION" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (efile (sym "EDGE-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (eline (sym "EDGE-LINE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        ;; Fragments are judged by JUDGE-FRAGMENT, through spec-queries'
        ;; POINTER — which exists whenever spec-queries is loaded, but
        ;; ANSWERS only with the engine (an XPath evaluator) underneath: in
        ;; a spec-cohesion-only process every fragment citation in the
        ;; corpus came back NIL and was booked as a NEW ghost — measured
        ;; 2026-09-04 by the Part 1 acquisition session, which chased five
        ;; false ghosts two layers down. No engine is an abstention, not a
        ;; finding.
        (derived-sym (sym "*DERIVED-SECTION-TITLES*" "CL-XML-VOCABULARIES/SPEC-COHESION")))
    (unless (and build kind skey sid entry derived-sym (boundp derived-sym))
      (return-from ghost-counts nil))
    (let ((ghosts (make-hash-table :test 'equal))
          (abstain (make-hash-table :test 'eq))
          (absent (make-hash-table :test 'eq))
          (mismatches '())
          (unknown '())
          (undated '())
          (checked 0) (resolved 0))
      (dolist (e (funcall build))
        (case (funcall kind e)
          (:spec-section
           (multiple-value-bind (verdict key section) (judge-section e)
             (ecase verdict
               (:undeclared)            ; no document at all
               (:untabled (incf (gethash key abstain 0)))
               (:resolved (incf checked) (incf resolved))
               (:ghost (incf checked) (incf (gethash (cons key section) ghosts 0))))))
          (:spec-fragment
           ;; JUDGE-FRAGMENT: a revisioned citation (spec:KEY@REV#…) is
           ;; judged against THAT revision's file, and its ghost and its
           ;; mismatch carry the key KEY@REV (internal record of 2026-10-31)
           (multiple-value-bind (verdict key fragment copy) (judge-fragment e)
             (ecase verdict
               (:abstain (incf (gethash (funcall skey e) abstain 0)))
               ;; its document a spec copy this tree lacks (internal record of 2026-12-01):
               ;; unjudged, counted under the key it would be judged as
               (:absent (let ((row (gethash key absent)))
                          (setf (gethash key absent) (cons copy (1+ (if row (cdr row) 0))))))
               (:unknown-revision
                (push (list (funcall skey e) (funcall erev e) fragment (funcall efile e) (funcall eline e))
                      unknown))
               ;; a held revision named by its SHA16 (internal record of 2026-11-04 S5)
               (:undated-revision
                (push (list (funcall skey e) (funcall erev e) fragment (funcall efile e) (funcall eline e))
                      undated))
               (:ghost (incf checked) (incf (gethash (cons key (funcall sid e)) ghosts 0)))
               (:mismatch (incf checked) (incf resolved)
                (push (list key fragment (funcall etitle e)) mismatches))
               (:resolved (incf checked) (incf resolved)))))))
      (values ghosts checked resolved abstain (nreverse mismatches) (nreverse unknown)
              (nreverse undated) absent))))

(defparameter *revision-pins*
  (flet ((line (key fragment &optional title)
           ;; built, not written out: a literal here would be a citation of
           ;; this file's own, and tools/ is scanned
           (format nil ";; ~A:~A#~A~@[ (cites) ~{~C~A~C~}~]" "spec" key fragment
                   (and title (list (code-char #x201C) title (code-char #x201D))))))
    (let ((fn-current "In XPath and XQuery, the current value is the context value with which evaluation")
          (xq-current "In XQuery, the current value is initialized to the context value of the query prolog"))
      (list
       (list "revision-accepted" (line "fn-40@2026-09-15" "func-current" fn-current) "2026-09-15" :resolved)
       (list "revision-unknown-refused" (line "fn-40@2001-01-01" "func-current") "2001-01-01" :unknown-revision)
       (list "revision-empty-refused" (line "fn-40@" "func-current") "" :unknown-revision)
       (list "revision-title-held" (line "xquery-40@2026-09-15" "eval_context" xq-current) "2026-09-15" :resolved)
       (list "revision-title-absent-current" (line "xquery-40" "eval_context" xq-current) nil :mismatch)
       ;; internal record of 2026-11-04 S5: the same held revision, named by its retrieval's
       ;; SHA-256 prefix — it resolves, and a citation of it is refused
       (list "revision-sha16-refused" (line "fn-40@edfe2336af163f04" "func-current" fn-current)
             "edfe2336af163f04" :undated-revision))))
  "The KEY@REV contract (internal record of 2026-10-31), as (NAME LINE REVISION VERDICT): each
   LINE, alone in a planted file, gives ONE :spec-fragment edge whose
   EDGE-REVISION is REVISION, and JUDGE-FRAGMENT gives it VERDICT. A held
   revision is ACCEPTED and judged against its own file (fn:current's rule,
   which only the 15 September 2026 drafts state); a revision the register
   does not hold, or none written after the `@', is REFUSED rather than
   dropped; and a title is checked against the revision named — the XQuery
   sentence is found at xquery-40@2026-09-15#eval_context and is not in the
   current draft's eval_context, which exists. A held revision named by its
   SHA16 (fn-40@edfe2336af163f04 is fn-40@2026-09-15) is REFUSED as a
   citation, :undated-revision (internal record of 2026-11-04 S5), while CHECK's
   revision-sha16-resolves row holds that spec-queries still resolves it.")

(defun revision-pins ()
  "*REVISION-PINS* checked, as a list of (OK NAME DETAIL); NIL when the
   engine is absent (JUDGE-FRAGMENT would only abstain)."
  (let ((extract (sym "EXTRACT-FROM-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (kind (sym "EDGE-KIND" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (erev (sym "EDGE-REVISION" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (engine (let ((f (sym "ENGINE-AVAILABLE-P" "SPEC-QUERIES"))) (and f (funcall f)))))
    (when (and extract erev engine)
      (loop for (name line revision want) in *revision-pins*
            collect (let* ((path (uiop:tmpize-pathname
                                  (merge-pathnames "revision-pin.lisp" (uiop:temporary-directory))))
                           (edges (unwind-protect
                                       (progn
                                         (with-open-file (s path :direction :output :if-exists :supersede
                                                                 :external-format :utf-8)
                                           (write-line line s))
                                         (remove :spec-fragment (funcall extract path "revision-pin.lisp")
                                                 :key kind :test-not #'eq))
                                    (ignore-errors (delete-file path))))
                           (edge (first edges))
                           (got (and edge (funcall erev edge)))
                           (judged (and edge (multiple-value-list (judge-fragment edge))))
                           (verdict (first judged)))
                      ;; a pin whose document is a spec copy this tree lacks
                      ;; is :SKIP, its copy named (internal record of 2026-12-01)
                      (list (if (eq verdict :absent)
                                :skip
                                (and (= 1 (length edges)) (equal got revision) (eq verdict want)))
                            name
                            (format nil "~A — ~D edge(s), revision ~S (want ~S), verdict ~S (want ~S)~@[ — ~A~]"
                                    (subseq line 3 (min (length line) 60)) (length edges) got revision
                                    verdict want
                                    (and (eq verdict :absent) (spec-copies:absent-reason (fourth judged))))))))))

(defparameter *anchor-cited-documents*
  '("docs/backlog/jnodes.xhtml" "docs/backlog/dtd-validation.xhtml" "docs/xslt-40-draft-errata.md"
    "docs/fo-40-draft-errata.md"
    "SECURITY.md" "docs/xpath40-delta-ledger.md" "docs/backlog/streamed-validation.xhtml")
  "The living documents outside src/, tools/ and test/ whose citations of a
   moving draft are anchors (internal record of 2026-11-01 S3), held to it by
   MOVING-SECTION-CITATIONS. Not the investigation records, whose § numbers
   are measurements of their day, nor a generated file, whose citations
   are its source's. SECURITY.md since internal record of 2026-11-10 (decision of 2026-11-10): its
   xsl:evaluate citation went by number until internal record of 2026-11-10, and nothing could
   red on it. docs/xpath40-delta-ledger.md since internal record of 2026-11-10 (decision of 2026-11-10):
   internal record of 2026-11-10 re-cited its two moving-draft citations by anchor, and
   nothing else in it reds. Each document here is also held to
   AMBIGUOUS-CITATIONS (decision of 2026-11-10): its first run found 14 F&O 4.0
   section numbers in the two backlog pages, unseen since they joined
   because XHTML writes the name `F&amp;O'. Since internal record of 2026-11-10 (decision of 2026-11-10)
   an .xhtml page is read with its XML references decoded, so that name is
   F&O 4.0's, and two more wrapped ones in jnodes.xhtml red as moving.
   docs/backlog/streamed-validation.xhtml since internal record of 2026-11-10 (decision of 2026-11-10):
   its one F&O 4.0 number, fn:doc's, re-cited by anchor first.
   docs/fo-40-draft-errata.md since internal record of 2026-11-16 (decision of 2026-11-15), from its
   first item: the F&O 4.0 draft defects' own list, cited by anchor as the
   XSLT 4.0 list is.")

(defparameter *moving-section-ledger*
  ;; empty since internal record of 2026-11-05 S4 (2026-11-05): the last pair, F&O 4.0's
  ;; sort-by and sort-with numbers, now cites #func-sort-by and
  ;; #func-sort-with (David, internal record of 2026-11-04 Q2)
  '()
  "The section-number citations of a moving draft that internal record of 2026-11-01 S3 could
   not re-cite by anchor without guessing, as (FILE KEY SECTION WHY), one
   line per site. THE RATCHET'S FLOOR: MOVING-SECTION-CITATIONS may find
   these and nothing else, and a line that no longer describes a citation
   reds until it is deleted. It only shrinks: each line is drained by
   reading the site and citing its anchor. (No section sign is written
   here outside the quoted ids: tools/ is scanned, and a sign in prose
   beside a draft's name would be a citation of this file's own.)")

(defun generated-id-p (fragment)
  "Is FRAGMENT a generated id, `d' digits `e' digits (d3e1234)? A QT4
   draft's build numbers its unnamed elements so, and renumbers them in
   every build: measured 2026-11-01 (internal record of 2026-11-01 S2), of the ids lost from 13
   to 28 October 2026, 158 of 159 in XSLT 4.0, 56 of 62 in XPath 4.0 and 5
   of 5 in F&O 4.0 were such ids. An anchor citation of one is a section
   number by another name."
  (let ((s (string-left-trim "#" fragment)))
    (and (> (length s) 3) (char= (char s 0) #\d)
         (let ((e (position #\e s :start 1)))
           (and e (> e 1) (< (1+ e) (length s))
                (every #'digit-char-p (subseq s 1 e))
                (every #'digit-char-p (subseq s (1+ e))))))))

(defun anchor-guard-edges ()
  "Every citation edge the anchor guard judges: src/, tools/ and test/ by
   BUILD-INDEX (each file once: the src/ walk's *EXTRA-CITED-FILES* are
   test/'s), and *ANCHOR-CITED-DOCUMENTS* by EXTRACT-FROM-FILE. NIL when
   spec-cohesion is not loaded."
  (let ((build (sym "BUILD-INDEX" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (extract (sym "EXTRACT-FROM-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (efile (sym "EDGE-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (root (asdf:system-source-directory :cl-xml-vocabularies)))
    (when (and build extract efile)
      (append (remove-if-not (lambda (e) (eql 0 (search "src/" (funcall efile e))))
                             (funcall build :root-rel "src/"))
              (funcall build :root-rel "tools/")
              (funcall build :root-rel "test/")
              (loop for rel in *anchor-cited-documents*
                    for path = (merge-pathnames rel root)
                    when (probe-file path) append (funcall extract path rel))))))

(defun moving-section-citations (&optional (edges (anchor-guard-edges)))
  "(FILE KEY SECTION LINE) for each SECTION-NUMBER citation of a moving
   draft (a key of *DRAFT-REVISIONS*) among EDGES. internal record of 2026-11-01 (David,
   2026-11-01): such a citation is re-cited by anchor, spec:KEY#ANCHOR
   with its title, or spec:KEY@REV#ANCHOR for a revision held. A number
   names whatever section the next draft puts there, and nothing reds when
   it does: 115 such citations moved at the 28 October 2026 adoption, and
   no check went red."
  (let ((kind (sym "EDGE-KIND" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (skey (sym "EDGE-SPEC-KEY" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (sid (sym "EDGE-SPEC-ID" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (efile (sym "EDGE-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (eline (sym "EDGE-LINE" "CL-XML-VOCABULARIES/SPEC-COHESION")))
    (loop for e in edges
          when (and (eq (funcall kind e) :spec-section)
                    (assoc (funcall skey e) *draft-revisions*))
            collect (list (funcall efile e) (funcall skey e) (funcall sid e) (funcall eline e)))))

(defun generated-anchor-citations (&optional (edges (anchor-guard-edges)))
  "(FILE KEY FRAGMENT LINE) for each fragment citation of a moving draft
   whose anchor is a generated id (GENERATED-ID-P)."
  (let ((kind (sym "EDGE-KIND" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (skey (sym "EDGE-SPEC-KEY" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (sid (sym "EDGE-SPEC-ID" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (efile (sym "EDGE-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (eline (sym "EDGE-LINE" "CL-XML-VOCABULARIES/SPEC-COHESION")))
    (loop for e in edges
          when (and (eq (funcall kind e) :spec-fragment)
                    (assoc (funcall skey e) *draft-revisions*)
                    (generated-id-p (funcall sid e)))
            collect (list (funcall efile e) (funcall skey e) (funcall sid e) (funcall eline e)))))

(defun version-4.0-before-p (line position)
  "Does `4.0', standing alone (not 14.0, not 4.01), sit in the declaration
   window before POSITION in LINE — the +DECLARED-SCAN-WINDOW+ characters
   a spec's name is looked for in, with no sentence ending between it and
   POSITION? The generation's number without the spec's name: seven drafts
   (*DRAFT-REVISIONS*) answer to it."
  (let* ((window (let ((s (sym "+DECLARED-SCAN-WINDOW+" "CL-XML-VOCABULARIES/SPEC-COHESION")))
                   (if (and s (boundp s)) (symbol-value s) 40)))
         (start (max 0 (- position window))))
    (loop for at = (search "4.0" line :start2 start :end2 position)
            then (search "4.0" line :start2 (1+ at) :end2 position)
          while at
          thereis (let ((before (and (> at 0) (char line (1- at))))
                        (after (and (< (+ at 3) (length line)) (char line (+ at 3))))
                        (after2 (and (< (+ at 4) (length line)) (char line (+ at 4)))))
                    (and (not (and before (or (digit-char-p before) (char= before #\.))))
                         (not (and after (digit-char-p after)))
                         (not (and after (char= after #\.) after2 (digit-char-p after2)))
                         (not (search ". " line :start2 (+ at 3) :end2 position)))))))

(defun ambiguous-citations-in-file (path rel)
  "(FILE SECTION LINE) for each section citation in the file at PATH (REL
   its project-relative name) that names NO spec — EXTRACT-FROM-FILE's
   :SPEC-SECTION edge with EDGE-SPEC-KEY NIL — and has a bare `4.0' in its
   declaration window (VERSION-4.0-BEFORE-P). internal record of 2026-11-10 (David, decision
   176): such a citation is NOT attributed to a draft — which of seven it
   meant is not on the line, and guessing would make a citation the text
   does not — but where anchors are required it is ambiguous. NIL when
   spec-cohesion is not loaded."
  (let ((extract (sym "EXTRACT-FROM-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (refs (sym "FIND-SECTION-REFS" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (kind (sym "EDGE-KIND" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (skey (sym "EDGE-SPEC-KEY" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (sid (sym "EDGE-SPEC-ID" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (eline (sym "EDGE-LINE" "CL-XML-VOCABULARIES/SPEC-COHESION")))
    (when (and extract refs (probe-file path))
      ;; each line as EXTRACT-FROM-FILE read it — decoded in an .xhtml (internal record of 2026-11-10)
      (let ((lines (coerce (mapcar (funcall (sym "LINE-DECODER" "CL-XML-VOCABULARIES/SPEC-COHESION") path)
                                   (uiop:read-file-lines path :external-format :utf-8))
                           'vector)))
        (loop for e in (funcall extract path rel)
              for text = (aref lines (1- (funcall eline e)))
              when (and (eq (funcall kind e) :spec-section)
                        (null (funcall skey e))
                        (find-if (lambda (m) (and (string= (third m) (funcall sid e))
                                                  (version-4.0-before-p text (first m))))
                                 (funcall refs text)))
                collect (list rel (funcall sid e) (funcall eline e)))))))

(defun ambiguous-citations ()
  "AMBIGUOUS-CITATIONS-IN-FILE over *ANCHOR-CITED-DOCUMENTS*: the living
   documents held to anchors. Not src/, tools/ or test/, where a citation
   naming no spec takes its directory's (EDGE-SPEC-KEY), never a draft's."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies)))
    (loop for rel in *anchor-cited-documents*
          append (ambiguous-citations-in-file (merge-pathnames rel root) rel))))

(defun planted-edges (extract line type)
  "EXTRACT's edges of LINE alone in a temporary file of TYPE (\"xhtml\",
   \"lisp\"): the file's type is what decides whether its XML references are
   decoded (internal record of 2026-11-10)."
  (let ((path (uiop:tmpize-pathname
               (merge-pathnames (format nil "anchor-pin.~A" type) (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (with-open-file (s path :direction :output :if-exists :supersede :external-format :utf-8)
             (write-line line s))
           (funcall extract path (format nil "anchor-pin.~A" type)))
      (ignore-errors (delete-file path)))))

(defun anchor-guard-pins ()
  "The guard on planted lines, as a list of (OK NAME DETAIL). A
   section-number citation of each moving draft, written with the name
   spec-cohesion's *DECLARED-DOCUMENTS* gives it, is FOUND. A Recommendation's
   (XPath 3.1) and an anchor citation are not. A fragment citation of a
   generated id is REFUSED. An appendix number after each draft's name is
   FOUND, one after no name unread; a number beside a bare 4.0 is
   AMBIGUOUS, beside a named draft or 14.0 not (internal record of 2026-11-10). A draft's
   name escaped as an .xhtml page writes it is FOUND, the same text in a
   .lisp file not (internal record of 2026-11-10). Each line is built here, not written out,
   since tools/ is scanned. NIL when spec-cohesion is absent."
  (let ((extract (sym "EXTRACT-FROM-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (docs (let ((s (sym "*DECLARED-DOCUMENTS*" "CL-XML-VOCABULARIES/SPEC-COHESION")))
                (and s (boundp s) (symbol-value s))))
        (sec (string (code-char #xA7))))
    (flet ((edges-of (line)
             (let ((path (uiop:tmpize-pathname
                          (merge-pathnames "anchor-pin.lisp" (uiop:temporary-directory)))))
               (unwind-protect
                    (progn
                      (with-open-file (s path :direction :output :if-exists :supersede
                                              :external-format :utf-8)
                        (write-line line s))
                      (funcall extract path "anchor-pin.lisp"))
                 (ignore-errors (delete-file path)))))
           (ambiguous-of (line)
             (let ((path (uiop:tmpize-pathname
                          (merge-pathnames "anchor-pin.md" (uiop:temporary-directory)))))
               (unwind-protect
                    (progn
                      (with-open-file (s path :direction :output :if-exists :supersede
                                              :external-format :utf-8)
                        (write-line line s))
                      (ambiguous-citations-in-file path "anchor-pin.md"))
                 (ignore-errors (delete-file path))))))
      (when (and extract docs)
        (append
         (loop for (key . nil) in *draft-revisions*
               for name = (car (rassoc key docs))
               collect (let* ((line (format nil ";; ~A ~A1.1" name sec))
                              (got (moving-section-citations (edges-of line))))
                         (list (and name (= 1 (length got)) (eq (second (first got)) key))
                               (format nil "anchor-guard-~(~A~)-section-found" key)
                               (format nil "~S — ~D found" (subseq line 3) (length got)))))
         (loop for (name line want) in
               (list (list "anchor-guard-rec-section-passes" (format nil ";; XPath 3.1 ~A3.1" sec) 0)
                     (list "anchor-guard-anchor-passes"
                           (format nil ";; ~A:xpath-40#id-atomization ~CAtomization~C" "spec"
                                   (code-char #x201C) (code-char #x201D))
                           0))
               collect (let ((got (moving-section-citations (edges-of line))))
                         (list (= want (length got)) name
                               (format nil "~S — ~D found (want ~D)" (subseq line 3) (length got) want))))
         (let* ((line (format nil ";; ~A:xslt-40#d1e2345" "spec"))
                (got (generated-anchor-citations (edges-of line))))
           (list (list (= 1 (length got)) "anchor-guard-generated-id-refused"
                       (format nil "~S — ~D refused" (subseq line 3) (length got)))))
         ;; internal record of 2026-11-10, decision of 2026-11-10: an APPENDIX number after each draft's
         ;; name is found; one after no name is not read
         (loop for (key . nil) in *draft-revisions*
               for name = (car (rassoc key docs))
               collect (let* ((line (format nil ";; ~A ~AH.1" name sec))
                              (got (moving-section-citations (edges-of line))))
                         (list (and name (= 1 (length got)) (eq (second (first got)) key)
                                    (string= (third (first got)) (format nil "~AH.1" sec)))
                               (format nil "anchor-guard-~(~A~)-appendix-found" key)
                               (format nil "~S — ~D found" (subseq line 3) (length got)))))
         (let* ((line (format nil ";; Other ~AH.1 items" sec))
                (got (edges-of line)))
           (list (list (null got) "anchor-guard-bare-appendix-unread"
                       (format nil "~S — ~D edge(s) (want 0)" (subseq line 3) (length got)))))
         ;; internal record of 2026-11-10, decision of 2026-11-10: a number beside a bare 4.0 is
         ;; ambiguous and found by no draft; named, or 14.0, it is not
         (loop for (name line want) in
               (list (list "anchor-guard-bare-4.0-ambiguous" (format nil "4.0 renumbers it ~A20.4" sec) 1)
                     (list "anchor-guard-named-4.0-not-ambiguous" (format nil "XSLT 4.0 ~A20.4" sec) 0)
                     (list "anchor-guard-14.0-not-ambiguous" (format nil "XSLT 14.0 ~A20.4" sec) 0))
               collect (let ((got (ambiguous-of line)))
                         (list (and (= want (length got))
                                    (or (zerop want)
                                        (null (moving-section-citations (edges-of line)))))
                               name
                               (format nil "~S — ~D ambiguous (want ~D)" line (length got) want))))
         ;; internal record of 2026-11-10, decision of 2026-11-10: an .xhtml page's escaped name is the
         ;; draft's, by entity or by character reference; in a .lisp file
         ;; the same text is what is written and names no draft
         (loop for (name line type want) in
               (list (list "anchor-guard-xhtml-escaped-name-found" (format nil "F&amp;O 4.0 ~A1.1" sec) "xhtml" 1)
                     (list "anchor-guard-xhtml-charref-name-found" (format nil "F&#38;O 4.0 ~A1.1" sec) "xhtml" 1)
                     (list "anchor-guard-lisp-escaped-name-unread" (format nil ";; F&amp;O 4.0 ~A1.1" sec) "lisp" 0))
               collect (let ((got (moving-section-citations (planted-edges extract line type))))
                         (list (= want (length got)) name
                               (format nil "~S in .~A — ~D found (want ~D)" line type (length got) want)))))))))

(defun fragment-end-pins ()
  "Where a fragment citation's FRAGMENT ends, on planted lines, as a list of
   (OK NAME DETAIL) (internal record of 2026-12-08, decision of 2026-12-06). FIND-FRAGMENT-REFS drops a
   trailing colon as it drops a trailing dot: `#ID:' then a quotation reads
   the fragment ID and no title (the quotation is the sentence's), and the
   citation, extracted from a file, RESOLVES to that anchor. A colon inside
   a fragment, or at its start as in RELAX NG's `:pattern' anchors (the only
   tracked anchors holding one, internal record of 2026-12-08 s0-base.txt), is kept. Each line
   is built here, not written out, since tools/ is scanned. OK is :SKIP for
   the resolving cell when the engine or the document is absent; NIL when
   spec-cohesion is absent."
  (let ((refs (sym "FIND-FRAGMENT-REFS" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (extract (sym "EXTRACT-FROM-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (kind (sym "EDGE-KIND" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (lq (code-char #x201C)) (rq (code-char #x201D)))
    (when (and refs extract kind)
      (append
       (loop for (name line fragment) in
             (list (list "fragment-end-trailing-colon-dropped"
                         (format nil ";; ~A:xslt-30#err-XTSE0010: ~Cquoted~C" "spec" lq rq)
                         "err-XTSE0010")
                   (list "fragment-end-trailing-dot-dropped"
                         (format nil ";; see ~A:xslt-30#err-XTSE0010." "spec")
                         "err-XTSE0010")
                   (list "fragment-end-inner-colon-kept"
                         (format nil ";; ~A:xslt-30#a:b here" "spec")
                         "a:b")
                   (list "fragment-end-leading-colon-kept"
                         (format nil ";; ~A:relaxng#:pattern here" "spec")
                         ":pattern"))
             collect (let* ((got (funcall refs line))
                            (ref (first got)))
                       (list (and (= 1 (length got))
                                  (equal (getf ref :fragment) fragment)
                                  (null (getf ref :title)))
                             name
                             (format nil "~S — ~D ref(s), fragment ~S title ~S (want ~S, no title)"
                                     (subseq line 3) (length got) (getf ref :fragment)
                                     (getf ref :title) fragment))))
       (let* ((line (format nil ";; ~A:xslt-30#err-XTSE0010: ~Cquoted~C" "spec" lq rq))
              (edges (remove :spec-fragment (planted-edges extract line "lisp")
                             :key kind :test-not #'eq))
              (verdict (and (= 1 (length edges)) (judge-fragment (first edges)))))
         (list (list (case verdict
                       ((:abstain :absent) :skip)
                       (t (eq verdict :resolved)))
                     "fragment-end-trailing-colon-resolves"
                     (format nil "~S — ~D fragment edge(s), verdict ~(~A~) (want resolved)"
                             (subseq line 3) (length edges) verdict))))))))

(defparameter *xml-names-11-citing-files*
  '(("src/dom/scaffold.lisp" 6)
    ("src/dom/piece.lisp" 1)
    ("test/xqueryx-tests.lisp" 7)
    ("docs/xml-conformance.md" 1))
  "Every LIVING file holding a § citation spelled `XML Names 1.1', with its
   floor: the count measured when the pin was widened from
   src/dom/scaffold.lisp to them (internal record of 2026-11-14, decision of 2026-11-13;
   internal record of 2026-11-14/s1-names.txt). Living: tracked under src/, test/, tools/ or
   docs/, and not a dated record under internal record docs/investigations/. Each reads as
   :XML-NAMES-11 only through that row of *DECLARED-DOCUMENTS*; without it
   all fifteen fall to Namespaces 1.0's sections of the same numbers and
   titles, and nothing but these pins reds (internal record of 2026-11-14 F3, which saw six).")

(defun xml-names-11-citations (rel)
  "(LINE ID KEY) for each § citation of the file REL spelled `XML Names
   1.1': the text before the § ends with that name on its line or, when
   only white space, a comment leader or a quote precedes the § there, at
   the end of the line above. KEY is the extractor's effective key. NIL
   when spec-cohesion is absent or the file is not there."
  (let ((extract (sym "EXTRACT-FROM-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (refs (sym "SECTION-CITATION-REFS" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (decoder (sym "LINE-DECODER" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (kind (sym "EDGE-KIND" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (skey (sym "EDGE-SPEC-KEY" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (sid (sym "EDGE-SPEC-ID" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (eline (sym "EDGE-LINE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (path (merge-pathnames rel (asdf:system-source-directory :cl-xml-vocabularies)))
        (name "XML Names 1.1"))
    (when (and extract refs decoder kind skey sid eline (probe-file path))
      (flet ((ends-with-name-p (s)
               (let ((s (string-right-trim '(#\Space #\Tab) s)))
                 (and (>= (length s) (length name))
                      (string= name s :start2 (- (length s) (length name)))))))
        (let ((lines (coerce (mapcar (funcall decoder path)
                                     (uiop:read-file-lines path :external-format :utf-8))
                             'vector)))
          (loop for e in (funcall extract path rel)
                for n = (funcall eline e)
                for line = (aref lines (1- n))
                for prev = (and (> n 1) (aref lines (- n 2)))
                when (and (eq (funcall kind e) :spec-section)
                          (find-if (lambda (m)
                                     (and (string= (third m) (funcall sid e))
                                          (let ((before (subseq line 0 (first m))))
                                            (or (ends-with-name-p before)
                                                (and prev
                                                     (string= "" (string-trim '(#\Space #\Tab #\; #\") before))
                                                     (ends-with-name-p prev))))))
                                   (funcall refs prev line)))
                  collect (list n (funcall sid e) (funcall skey e))))))))

(defun living-xml-names-11-files ()
  "The tracked files under src/ test/ tools/ docs/, internal record docs/investigations/
   left out, whose text holds `XML Names 1.1' and in which
   XML-NAMES-11-CITATIONS finds a citation — what *XML-NAMES-11-CITING-FILES*
   must list. :GIT-FAILED when git cannot list the tracked files."
  (let* ((root (asdf:system-source-directory :cl-xml-vocabularies))
         (listing (ignore-errors
                   (uiop:run-program (list "git" "-C" (namestring root) "ls-files"
                                           "src" "test" "tools" "docs")
                                     :output :string))))
    (if (null listing)
        :git-failed
        (loop for rel in (uiop:split-string (string-right-trim '(#\Newline) listing)
                                            :separator '(#\Newline))
              for path = (merge-pathnames rel root)
              when (and (not (eql 0 (search "docs/investigations/" rel)))
                        (probe-file path)
                        (search "XML Names 1.1"
                                (or (ignore-errors (uiop:read-file-string path :external-format :utf-8)) ""))
                        (xml-names-11-citations rel))
                collect rel))))

(defun containing-name-pins ()
  "The citation's document, pinned, as a list of (OK NAME DETAIL). Decision
   271 (internal record of 2026-11-14), widened by decision of 2026-11-13 (internal record of 2026-11-14): every citation
   spelled `XML Names 1.1' (XML-NAMES-11-CITATIONS) in each living file of
   *XML-NAMES-11-CITING-FILES* reads as :XML-NAMES-11, at least the file's
   floor of them — one pin a file — and no other living file holds one
   (LIVING-XML-NAMES-11-FILES). Only the `XML Names 1.1' row keeps them
   there: without it they read as Namespaces 1.0's sections of the same
   numbers and the same titles, and nothing else reds (internal record of 2026-11-11 F3;
   internal record of 2026-11-14 pinned scaffold.lisp's six, and nine more moved unseen).
   Decision of 2026-11-12: a declared form CONTAINING the nearest one and ending
   where it ends wins — planted lines of the document's own title,
   Canonical XML 1.1 and XPath 2.0 F&O read as their own key, and the inner
   form alone as its own. Each line is built here, not written out, since
   tools/ is scanned. NIL when spec-cohesion is absent."
  (let ((extract (sym "EXTRACT-FROM-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (kind (sym "EDGE-KIND" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (skey (sym "EDGE-SPEC-KEY" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (sec (string (code-char #xA7))))
    (when (and extract kind skey)
      (append
       ;; one pin a living file (internal record of 2026-11-14, decision of 2026-11-13)
       (loop for (rel floor) in *xml-names-11-citing-files*
             collect (let* ((sites (xml-names-11-citations rel))
                            (off (remove :xml-names-11 sites :key #'third)))
                       (list (and (>= (length sites) floor) (null off))
                             (format nil "xml-names-11-pinned ~A" rel)
                             (if off
                                 (format nil "~D of ~D citation(s) spelled XML Names 1.1 read as another key — first ~A:~D ~(~A~) ~A"
                                         (length off) (length sites) rel (first (first off))
                                         (third (first off)) (second (first off)))
                                 (format nil "~D citation(s) spelled XML Names 1.1, each :xml-names-11 (want at least ~D)"
                                         (length sites) floor)))))
       ;; …and no living file outside the list
       (list (let* ((found (living-xml-names-11-files))
                    (unlisted (if (listp found)
                                  (remove-if (lambda (rel) (assoc rel *xml-names-11-citing-files* :test #'string=))
                                             found)
                                  found)))
               (list (null unlisted) "xml-names-11-files-listed"
                     (cond ((eq unlisted :git-failed) "git could not list the tracked files")
                           (unlisted (format nil "~D living file(s) cite XML Names 1.1 outside *XML-NAMES-11-CITING-FILES* — first ~A"
                                             (length unlisted) (first unlisted)))
                           (t (format nil "~D living file(s) cite XML Names 1.1, each listed" (length found)))))))
       (loop for (name text want) in
             (list (list "containing-name-own-title" (format nil "Namespaces in XML 1.1 ~A5" sec) :xml-names-11)
                   (list "containing-name-c14n" (format nil "Canonical XML 1.1 ~A2.3" sec) :c14n-11)
                   (list "containing-name-fo-20" (format nil "XPath 2.0 F&O ~A7.6.2" sec) :fn-20)
                   (list "containing-name-inner-xml-11" (format nil "XML 1.1 ~A2.11" sec) :xml-11)
                   (list "containing-name-inner-fo" (format nil "F&O ~A5.6.2" sec) :fn-31))
             collect (let* ((got (remove :spec-section
                                         (planted-edges extract (format nil ";; ~A" text) "lisp")
                                         :key kind :test-not #'eq))
                            (keys (mapcar skey got)))
                       (list (equal keys (list want)) name
                             (format nil "~S — ~{~(~A~)~^, ~} (want ~(~A~))" text keys want))))))))

;;; ---- THE HEADING BESIDE THE NUMBER (internal record of 2026-12-06, decision of 2026-12-05) ----
;;;
;;; A section number that RESOLVES can still be the wrong section: `XSLT
;;; 3.0 §6.4' is a section, Conflict Resolution for Template Rules, and
;;; seven forms cited it for try/catch (internal record of 2026-12-05 F5). JUDGE-SECTION
;;; cannot see that; the words a citation gives beside its number can. A
;;; citation NAMES a heading when the words after its number begin with a
;;; title-case word (`§8.3 Try/Catch'); one that does must name its own
;;; number's heading, from the derived table. Measured at 43db2010a: of
;;; 6164 resolved section citations, 543 name a heading by this rule.

(defun heading-norm (s)
  "S down-cased, a typographic single quote as ASCII, backslashes (a
   docstring's escapes) dropped, runs of white space one space, trimmed."
  (let ((out (make-string-output-stream)) (space nil))
    (loop for c across s
          do (case c
               ((#\\) nil)
               ((#\RIGHT_SINGLE_QUOTATION_MARK #\LEFT_SINGLE_QUOTATION_MARK)
                (write-char #\' out) (setf space nil))
               ((#\Space #\Tab #\Newline #\Return) (setf space t))
               (t (when space (write-char #\Space out) (setf space nil))
                  (write-char (char-downcase c) out))))
    (string-trim " " (get-output-stream-string out))))

(defun heading-continuation (line)
  "LINE without its comment prefix or a docstring's opening quote: what a
   heading wrapped onto it continues with. NIL is the empty string."
  (string-left-trim '(#\; #\# #\* #\Space #\Tab #\") (or line "")))

(defun words-after-number (line id)
  "For each place LINE cites ID (\"§8.3\", never inside \"§8.3.1\"), the
   text after it, leading spaces trimmed."
  (loop with n = (length id)
        for start = (search id line) then (search id line :start2 (1+ start))
        while start
        for end = (+ start n)
        unless (and (< end (length line))
                    (or (digit-char-p (char line end))
                        (and (char= (char line end) #\.)
                             (< (1+ end) (length line))
                             (digit-char-p (char line (1+ end))))))
          collect (string-left-trim " " (subseq line end))))

(defun names-heading-p (words)
  "WORDS begin with a title-case word: an upper-case letter, then a lower-case one."
  (and (>= (length words) 2)
       (upper-case-p (char words 0))
       (lower-case-p (char words 1))))

(defun heading-matches-p (title words)
  "WORDS begin with TITLE, or with TITLE cut before its first parenthesis
   (`Simple map operator' for `Simple map operator (!)')."
  (let ((w (heading-norm words))
        (cut (position #\( title)))
    (or (eql 0 (search (heading-norm title) w))
        (and cut (plusp cut)
             (eql 0 (search (heading-norm (subseq title 0 cut)) w))))))

(defun heading-mismatches (edges line-of)
  "Each resolved section citation among EDGES whose words name a heading
   other than its number's, as (FILE LINE KEY SECTION TITLE WORDS), once a
   (file, line, document, number). LINE-OF answers a FILE and LINE's
   text, or NIL. The words are the line's after the number (the next
   line's when the line ends there), judged joined to the next line's,
   since a heading wraps."
  (let ((kind (sym "EDGE-KIND" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (efile (sym "EDGE-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (eline (sym "EDGE-LINE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (entry (sym "SECTION-ENTRY" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (seen (make-hash-table :test 'equal))
        (bad '()))
    (dolist (e edges (nreverse bad))
      (when (eq (funcall kind e) :spec-section)
        (multiple-value-bind (verdict key section) (judge-section e)
          (let* ((file (funcall efile e)) (ln (funcall eline e))
                 (at (list file ln key section)))
            (when (and (eq verdict :resolved) (not (gethash at seen)))
              (setf (gethash at seen) t)
              (let ((line (funcall line-of file ln))
                    (next (heading-continuation (funcall line-of file (1+ ln))))
                    (title (getf (funcall entry section key) :title)))
                (when (and line title)
                  (dolist (words (words-after-number line section))
                    (let ((named (if (string= words "") next words)))
                      (when (and (names-heading-p named)
                                 (not (heading-matches-p
                                       title (if (string= words "") next
                                                 (format nil "~a ~a" words next)))))
                        (push (list file ln key section title named) bad)))))))))))))

(defun corpus-line-reader ()
  "A LINE-OF for HEADING-MISMATCHES over the tree's files, each read once."
  (let ((root (asdf:system-source-directory :cl-xml-vocabularies))
        (files (make-hash-table :test 'equal)))
    (lambda (file ln)
      (let ((lines (or (gethash file files)
                       (setf (gethash file files)
                             (coerce (or (ignore-errors
                                          (uiop:read-file-lines (merge-pathnames file root)))
                                         '())
                                     'vector)))))
        (and (<= 1 ln (length lines)) (aref lines (1- ln)))))))

(defun heading-pins ()
  "The heading judgment on planted lines, as a list of (OK NAME DETAIL):
   internal record of 2026-12-05's miscitation, try/catch by XSLT 3.0's Conflict Resolution
   number with the try/catch heading beside it, is FOUND; the right
   number with that heading, the wrong number with no heading beside it
   (a slug), a heading wrapped onto the next line, and a heading cut
   before its parenthesis are not. Each line is built here, not written
   out, since tools/ is scanned. NIL when spec-cohesion is absent."
  (let ((extract (sym "EXTRACT-FROM-FILE" "CL-XML-VOCABULARIES/SPEC-COHESION"))
        (sec (string (code-char #xA7))))
    (when extract
      (loop for (name lines want) in
            (list (list "heading-miscitation-found" (list (format nil ";; XSLT 3.0 ~A6.4 Try/Catch" sec)) 1)
                  (list "heading-right-number-passes" (list (format nil ";; XSLT 3.0 ~A8.3 Try/Catch" sec)) 0)
                  (list "heading-unnamed-unjudged" (list (format nil ";; XSLT 3.0 ~A6.4 @try-catch" sec)) 0)
                  (list "heading-wrapped-passes"
                        (list (format nil ";; XSLT 3.0 ~A8.3.1 Recovery of" sec) ";; Result Trees, at item granularity")
                        0)
                  (list "heading-parenthesis-cut-passes"
                        (list (format nil ";; XPath 3.1 ~A3.15 Simple map operator applies E1" sec))
                        0))
            collect (let* ((text (format nil "~{~A~%~}" lines))
                           (got (heading-mismatches
                                 (planted-edges extract (string-right-trim '(#\Newline) text) "lisp")
                                 (lambda (file ln)
                                   (declare (ignore file))
                                   (nth (1- ln) lines)))))
                      (list (= want (length got)) name
                            (format nil "~S — ~D mismatch(es) (want ~D)"
                                    (subseq (first lines) 3) (length got) want)))))))

(defparameter *heading-ledger*
  '(("src/dom/scaffold.lisp" :xml-10 "§2.2" 1)
    ("src/dom/scaffold.lisp" :xml-10 "§2.3" 2)
    ("src/dom/scaffold.lisp" :xml-10 "§3.2.2" 1)
    ("src/dom/scaffold.lisp" :xml-10 "§3.3" 1)
    ("src/dom/scaffold.lisp" :xml-10 "§4.3.3" 1)
    ("src/dom/stream-source.lisp" :xml-10 "§2" 2)
    ("src/eval/eval.lisp" :fn-31 "§19.1" 1)
    ("src/eval/eval.lisp" :xslt-30 "§14.2.1" 1)
    ("src/parser/grammar.lisp" :xpath-31 "§3.11.3.1" 1)
    ("src/sparql/eval/eval.lisp" :sparql-query "§18.1.7" 2)
    ("src/sparql/eval/eval.lisp" :sparql-query "§18.2.2.6" 1)
    ("src/xsd/identity-constraints.lisp" :xsd-11-1 "§3.11.4" 1)
    ("src/xsd/instance-validator.lisp" :xsd-11 "§4.3.13.3" 1)
    ("src/xslt/patterns.lisp" :xslt-30 "§5.5.3" 1)
    ("src/xslt/streamed.lisp" :xslt-30 "§19.8.9.14" 1)
    ("src/xslt/streamed.lisp" :xslt-30 "§19.8.9.15" 1)
    ("src/xslt/validate.lisp" :xml-10 "§2.3" 2))
  "The section citations that name a heading other than their number's, as
   (FILE KEY SECTION CEILING), at internal record of 2026-12-06 (2026-12-06): 28 sites. THE
   RATCHET'S FLOOR, as *LEDGER*'s: a site outside it is red, a row whose
   sites grew is red, a row with no site left is red until deleted. Most
   name a production or a rule after the number (`Char ::=', `Validation
   Rule:', `ZeroLengthPath:'), which this judgment cannot tell from a
   heading; some cite a wrong section (XSLT 3.0's Media Type number for
   Reserved Namespaces in compiler.lisp; XPath 3.1's Element, Attribute
   and Schema Attribute Test numbers for FunctionTest, MapTest and
   ArrayTest in grammar.lisp), to be drained by reading each site.")

(defun report (&optional (stream *standard-output*))
  "Print the CURRENT ghost pairs in *LEDGER* form. The remediation this
   file names when it fails: read it, and paste in only the lines you
   meant to add."
  (multiple-value-bind (ghosts checked resolved) (ghost-counts)
    (unless ghosts (format stream "~&spec-cohesion unavailable~%") (return-from report nil))
    (let (rows)
      (maphash (lambda (k v) (push (list (car k) (cdr k) v) rows)) ghosts)
      (setf rows (sort rows (lambda (a b)
                              (or (string< (string (first a)) (string (first b)))
                                  (and (string= (string (first a)) (string (first b)))
                                       (string< (second a) (second b)))))))
      (format stream "~&;; checked ~D, resolved ~D, ghost ~D over ~D pairs~%"
              checked resolved (- checked resolved) (length rows))
      (dolist (r rows) (format stream "~&   (~S ~S ~D)~%" (first r) (second r) (third r)))
      (length rows))))

(defun check (&key verbose)
  "Assert that no citation points at a section its document lacks, beyond
   the pairs *LEDGER* already records.

   One check per ledger entry (the pair has not grown), plus: no pair
   outside the ledger, and the extractor found citations at all — because a suite whose subject silently became empty
   reports `pass 0, fail 0' and shows as green.

   Returns (values PASS FAIL SKIP)."
  ;; Fragment citations resolve through spec-queries; load it if the
  ;; gate has not (it runs earlier in the gate, later nowhere else).
  (unless (find-package "SPEC-QUERIES")
    (ignore-errors (load (merge-pathnames "tools/spec-queries.lisp"
                                          (asdf:system-source-directory :cl-xml-vocabularies)))))
  (let ((engine (let ((f (find-symbol "ENGINE-AVAILABLE-P" "SPEC-QUERIES"))) (and f (fboundp f) (funcall f)))))
    (unless engine
      (format t "~&  [citation-targets: the engine is not loaded — fragment citations (spec:KEY#FRAGMENT) are unjudged in this process, not ghosts; load cl-xml-vocabularies/impl to judge them]~%")))
  (multiple-value-bind (ghosts checked resolved abstain mismatches unknown undated absent) (ghost-counts)
    (unless ghosts
      (format t "~&  [citation-targets: spec-cohesion unavailable — skipped]~%")
      (return-from check (values 0 0 (1+ (length *ledger*)))))
    (let ((pass 0) (fail 0) (skip 0) (drained 0))
      (flet ((note (ok name detail)
               ;; OK :SKIP — the cell reads a spec copy this tree lacks,
               ;; named in DETAIL (internal record of 2026-12-01): neither passed nor failed
               (cond ((eq ok :skip)
                      (incf skip)
                      (format t "~&  skip  citation-targets ~A — ~A~%" name detail))
                     (t
                      (if ok (incf pass) (incf fail))
                      (when (or verbose (not ok))
                        (format t "~&  ~:[FAIL~;pass~]  citation-targets ~A — ~A~%"
                                ok name detail))))))
        ;; 1. the walk has a subject. The ledger needs none: EMPTY is the
        ;; floor this ratchet was written to reach (2026-10-03), and with no
        ;; ledger NO-NEW-PAIRS reds on any ghost at all. A `ledger-non-empty'
        ;; check stood here until then — the vacuity it guarded against is
        ;; the walk's, which CITATIONS-FOUND asserts.
        (note (plusp checked) "citations-found"
              (format nil "~D citation(s) judged, ~D resolved" checked resolved))
        ;; 1b. every fragment citation's title is in its target's text
        (note (null mismatches) "fragment-titles-match"
              (if mismatches
                  (format nil "~D fragment citation(s) quote a phrase their target does not contain — first ~A #~A: ~S"
                          (length mismatches) (first (first mismatches)) (second (first mismatches))
                          (let ((s (third (first mismatches)))) (subseq s 0 (min 60 (length s)))))
                  "every fragment citation's title occurs in the text its fragment resolves to"))
        ;; 1c. every revision a citation names is one the register holds
        ;; (internal record of 2026-10-31): spec:KEY@REV#… with a REV nobody can resolve is
        ;; REFUSED here — until 2026-10-31 the extractor dropped it unseen
        (note (null unknown) "revisions-held"
              (if unknown
                  (destructuring-bind (key rev fragment file line) (first unknown)
                    (format nil "~D fragment citation(s) name a revision specs/drafts/register.xml does not hold — first ~(~A~)@~A#~A at ~A:~D"
                            (length unknown) key rev fragment file line))
                  "every revisioned fragment citation names a revision the register holds"))
        ;; 1c'. …and names it by its DATE (internal record of 2026-11-04 S5; David, 2026-11-04,
        ;; internal record of 2026-10-31 Q3): spec:KEY@<sha16>#… resolves, and is refused here
        (note (null undated) "revisions-dated"
              (if undated
                  (destructuring-bind (key rev fragment file line) (first undated)
                    (format nil "~D fragment citation(s) name a revision by its SHA-256 prefix, not its date — first ~(~A~)@~A#~A at ~A:~D"
                            (length undated) key rev fragment file line))
                  "every revisioned fragment citation names its revision by the draft's date"))
        ;; 1d. the KEY@REV contract on planted lines (*REVISION-PINS*)
        (dolist (pin (revision-pins))
          (destructuring-bind (ok name detail) pin
            (note ok name detail)))
        ;; 1d'. the SHA16 form still RESOLVES, through spec-queries and the
        ;; register, to the file its date names (internal record of 2026-11-04 S5: `The SHA16
        ;; form stays for resolving and verifying files')
        (let* ((docpath (sym "DOCUMENT-PATH" "SPEC-QUERIES"))
               (lacking nil)
               (by-sha (spec-copies:call-skipping-absent
                        (lambda () (and docpath (ignore-errors (funcall docpath :|FN-40@EDFE2336AF163F04|))))
                        (lambda (copy) (setf lacking copy) nil)))
               (by-date (spec-copies:call-skipping-absent
                         (lambda () (and docpath (ignore-errors (funcall docpath :|FN-40@2026-09-15|))))
                         (lambda (copy) (setf lacking copy) nil))))
          (if lacking
              (note :skip "revision-sha16-resolves" (spec-copies:absent-reason lacking))
              (note (and by-sha (equal by-sha by-date)) "revision-sha16-resolves"
                    (format nil "fn-40@edfe2336af163f04 -> ~A, fn-40@2026-09-15 -> ~A" by-sha by-date))))
        ;; 1e. A MOVING DRAFT IS CITED BY ANCHOR (internal record of 2026-11-01): a
        ;; section-number citation of one reds unless *MOVING-SECTION-LEDGER*
        ;; names its site, and a ledger line naming no citation reds too;
        ;; a generated (dNeN) anchor is refused; and the planted lines
        (let* ((edges (anchor-guard-edges))
               (found (moving-section-citations edges))
               (outside (remove-if (lambda (c)
                                     (find-if (lambda (l) (and (string= (first l) (first c))
                                                               (eq (second l) (second c))
                                                               (string= (third l) (third c))))
                                              *moving-section-ledger*))
                                   found))
               (generated (generated-anchor-citations edges)))
          (note (and edges (null outside)) "moving-sections-anchored"
                (if outside
                    (destructuring-bind (file key id line) (first outside)
                      (format nil "~D section-number citation(s) of a moving draft, none ledgered — first ~(~A~) ~A at ~A:~D; cite it by anchor (spec:KEY#ANCHOR with its title)"
                              (length outside) key id file line))
                    (format nil "~D section-number citation(s) of a moving draft, each ledgered (ceiling ~D)"
                            (length found) (length *moving-section-ledger*))))
          ;; 1e'. …and a number beside a bare `4.0' names no draft at all
          ;; (internal record of 2026-11-10, decision of 2026-11-10): in an anchor-cited document, ambiguous
          (let ((ambiguous (ambiguous-citations)))
            (note (and edges (null ambiguous)) "moving-sections-unambiguous"
                  (if ambiguous
                      (destructuring-bind (file id line) (first ambiguous)
                        (format nil "~D section citation(s) beside a bare 4.0 in an anchor-cited document — first ~A at ~A:~D; ambiguous: name the spec and cite by anchor"
                                (length ambiguous) id file line))
                      (format nil "no section citation beside a bare 4.0 in the ~D anchor-cited document(s)"
                              (length *anchor-cited-documents*)))))
          (dolist (l *moving-section-ledger*)
            (destructuring-bind (file key id why) l
              (let ((n (count-if (lambda (c) (and (string= (first c) file) (eq (second c) key)
                                                  (string= (third c) id)))
                                 found)))
                (note (= n 1) (format nil "moving-section ~(~A~) ~A" key id)
                      (if (= n 1)
                          (format nil "~A: ~A" file why)
                          (format nil "~D citation(s) at ~A, ledgered as one — ~:[delete the line~;cite the others by anchor~]"
                                  n file (> n 1)))))))
          (note (and edges (null generated)) "no-generated-anchors"
                (if generated
                    (destructuring-bind (file key id line) (first generated)
                      (format nil "~D citation(s) of a generated id — first ~(~A~)~A at ~A:~D; a draft's build renumbers these"
                              (length generated) key id file line))
                    "no citation of a moving draft names a generated (dNeN) id"))
          (dolist (pin (anchor-guard-pins))
            (destructuring-bind (ok name detail) pin
              (note ok name detail))))
        ;; 1e''. where a fragment ends (internal record of 2026-12-08, decision of 2026-12-06): a trailing
        ;; colon or dot is the sentence's; an inner or leading colon is kept
        (dolist (pin (fragment-end-pins))
          (destructuring-bind (ok name detail) pin
            (note ok name detail)))
        ;; 1f. the citation's document pinned (internal record of 2026-11-14, decisions of 2026-11-12,
        ;; 271, 390): every living file's XML Names 1.1 citations read as
        ;; :xml-names-11 (internal record of 2026-11-14), and a containing declared form wins
        ;; over the one inside it
        (dolist (pin (containing-name-pins))
          (destructuring-bind (ok name detail) pin
            (note ok name detail)))
        ;; 1g. a citation that names a heading beside its number names
        ;; that number's (internal record of 2026-12-06, decision of 2026-12-05): none outside
        ;; *HEADING-LEDGER*, no row grown or drained, and the planted lines
        (let* ((bad (heading-mismatches
                     (funcall (sym "BUILD-INDEX" "CL-XML-VOCABULARIES/SPEC-COHESION"))
                     (corpus-line-reader)))
               (outside (remove-if (lambda (b)
                                     (find-if (lambda (r) (and (string= (first r) (first b))
                                                               (eq (second r) (third b))
                                                               (string= (third r) (fourth b))))
                                              *heading-ledger*))
                                   bad)))
          (note (null outside) "section-headings-match"
                (if outside
                    (destructuring-bind (file ln key section title words) (first outside)
                      (format nil "~D section citation(s) name a heading other than their number's, none ledgered — first ~(~A~) ~A at ~A:~D gives ~S, its heading is ~S"
                              (length outside) key section file ln
                              (subseq words 0 (min 60 (length words))) title))
                    (format nil "~D heading mismatch(es), each ledgered (~D row(s))"
                            (length bad) (length *heading-ledger*))))
          (dolist (r *heading-ledger*)
            (destructuring-bind (file key section ceiling) r
              (let ((n (count-if (lambda (b) (and (string= (first b) file) (eq (third b) key)
                                                  (string= (fourth b) section)))
                                 bad)))
                (note (<= 1 n ceiling) (format nil "heading ~(~A~) ~A ~A" key section file)
                      (if (zerop n)
                          (format nil "0 sites, ceiling ~D — delete the line" ceiling)
                          (format nil "~D site(s), ceiling ~D" n ceiling)))))))
        (dolist (pin (heading-pins))
          (destructuring-bind (ok name detail) pin
            (note ok name detail)))
        ;; 2. no pair may GROW; a drained pair is RED until its line is cut
        ;; (internal record of 2026-11-09, review G8: the ledger counts exactly, and a line left
        ;; behind is a ceiling a returning ghost passes under — gate-40's
        ;; :stale rule; it printed and passed until 2026-11-09)
        (dolist (row *ledger*)
          (destructuring-bind (key id ceiling) row
            (let ((now (gethash (cons key id) ghosts 0)))
              (cond
                ;; its document a spec copy this tree lacks: unjudged
                ;; (internal record of 2026-12-01), neither drained nor within its ceiling
                ((gethash key absent)
                 (note :skip (format nil "~A ~A" key id)
                       (spec-copies:absent-reason (car (gethash key absent)))))
                ((zerop now)
                 (incf fail) (incf drained)
                 (format t "~&  FAIL  citation-targets DRAINED: ~A ~A — 0 sites, ceiling ~D. ~
                            Delete this ledger line.~%" key id ceiling))
                (t
                 (note (<= now ceiling) (format nil "~A ~A" key id)
                       (format nil "~D site(s), ceiling ~D" now ceiling)))))))
        ;; 3. nothing outside the ledger
        (let ((new nil))
          (maphash (lambda (k v)
                     (unless (find-if (lambda (r) (and (eq (first r) (car k))
                                                       (string= (second r) (cdr k))))
                                      *ledger*)
                       (push (list (car k) (cdr k) v) new)))
                   ghosts)
          (note (null new) "no-new-pairs"
                (if new
                    (format nil "~D NEW (document, number) pair(s) cite a section that ~
                                 document does not have — first ~A ~A (~D site(s)). ~
                                 To see them all: (citation-targets:report)"
                            (length new) (first (first new)) (second (first new))
                            (third (first new)))
                    "no citation names a section outside the ledger")))
        ;; 3b. A CITATION TO A MOVING DOCUMENT CARRIES A REVISION.
        ;; One check per draft. See *DRAFT-REVISIONS*: when a draft is
        ;; re-retrieved its header SHA moves, this reds, and the detail
        ;; names the files to re-read. A draft nothing cites yet still
        ;; gets a check — it is the row that will matter first when
        ;; someone cites it.
        (dolist (row (cited-draft-revisions))
          (destructuring-bind (key expected actual files) row
            (note (if (spec-copies:copy-present-p key)
                      (and actual (string= expected actual))
                      :skip)
                  (format nil "draft-revision ~A" key)
                  (cond
                    ((not (spec-copies:copy-present-p key))
                     (spec-copies:absent-reason key))
                    ((null actual)
                     (format nil "no SHA-256 in the tracked {xml-fix} header — ~
                                  a moving document must record the retrieval ~
                                  its body came from"))
                    ((string= expected actual)
                     (format nil "~A, ~D citing file~:P" actual (length files)))
                    (t
                     (format nil "THE DRAFT MOVED: header ~A, last reviewed at ~A. ~
                                  Re-read the citations in ~[nothing~:;~:*~D file~:P~]~
                                  ~{~^ — ~A~} and update *DRAFT-REVISIONS*."
                             actual expected (length files)
                             (list (format nil "~{~A~^, ~}" files))))))))
        ;; 4. abstentions, named — never counted as passes
        (maphash (lambda (key n)
                   (incf skip)
                   (let ((fixable (cdr (assoc key *fixable-abstentions*))))
                     (format t "~&  [citation-targets: ~A ~D citation(s) unjudged — ~A]~%"
                             key n (or fixable "no tracked document for this spec"))))
                 abstain)
        ;; 4b. citations into a spec copy this tree lacks (internal record of 2026-12-01):
        ;;     one skip a judged key, the copy named
        (maphash (lambda (key row)
                   (incf skip)
                   (format t "~&  [citation-targets: ~A ~D fragment citation(s) unjudged — ~A]~%"
                           key (cdr row) (spec-copies:absent-reason (car row))))
                 absent)
        (when (plusp drained)
          (format t "~&  citation-targets: ~D ledger line(s) now describe nothing — TIGHTEN~%"
                  drained))
        (values pass fail skip)))))

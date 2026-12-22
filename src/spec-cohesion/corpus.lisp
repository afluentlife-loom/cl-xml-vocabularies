;;;; corpus.lisp — W3C spec catalogue + curated section-anchor manifest.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; Two layers
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; Layer 1 — Spec catalogue (`*spec-prefixes*` + `*spec-meta*`):
;;;;   File-path prefix → spec identity. So `§17.3` in
;;;;   `src/sparql/dispatch/equality.lisp` resolves to SPARQL 1.1
;;;;   Query §17.3; `§5.1` in `src/rdf/rdfxml.lisp` resolves to
;;;;   RDF 1.1 XML Syntax §5.1.
;;;;
;;;;   Each spec has a stable URL base (`https://www.w3.org/TR/.../`)
;;;;   so even when we don't have a curated section-title entry, the
;;;;   spec-id resolves to a clickable spec landing page.
;;;;
;;;; Layer 2 — Section titles (`*section-titles*`):
;;;;   Curated `(spec-id × spec-key) → (title, anchor)` entries for
;;;;   the high-traffic sections we cite frequently. When present,
;;;;   the emitted markdown gets a clickable deep-link with the
;;;;   section's actual title. Sections with no entry render as a
;;;;   link to the spec's landing page only.
;;;;
;;;; New citations don't need a corpus entry to work — they degrade
;;;; gracefully to "spec landing page" links. Curating the title +
;;;; anchor is purely an enhancement: nicer rendering, easier
;;;; navigation to the spec text.
;;;;
;;;; ───────────────────────────────────────────────────────────────────
;;;; How to add an entry
;;;; ───────────────────────────────────────────────────────────────────
;;;;
;;;; When a new section §N.N becomes a recurring citation:
;;;;
;;;;   1. Find the spec URL — typically the spec key's url-base plus
;;;;      a `#`-fragment anchor.
;;;;   2. Open the spec page; locate the section heading; copy the
;;;;      anchor id from the URL (often the heading's `id` attribute).
;;;;   3. Add an entry to *section-titles* with the section's title.
;;;;
;;;; The format is one entry per `(spec-id . spec-key)` pair so that
;;;; the same §N.N can have distinct entries in different specs
;;;; (e.g. §5.3 has entries in both Turtle and RDF/XML).

(in-package #:cl-xml-vocabularies/spec-cohesion)

;;; ===================================================================
;;; Layer 1 — Spec catalogue
;;; ===================================================================

(defparameter *spec-prefixes*
  '(;; SPARQL — order matters: longest-prefix-first so update.lisp
    ;; resolves to :sparql-update before the broader sparql/ catches it.
    ("src/sparql/eval/update"      . :sparql-update)
    ("src/sparql/"                  . :sparql-query)
    ;; RDF formats
    ("src/rdf/turtle.lisp"          . :turtle)
    ("src/rdf/ntriples.lisp"        . :ntriples)
    ("src/rdf/rdfxml.lisp"          . :rdf-xml)
    ("src/rdf/data-model.lisp"      . :rdf-concepts)
    ("src/rdf/rdfs.lisp"            . :rdf-schema)
    ("src/rdf/"                     . :rdf-concepts)
    ;; XML 1.0 — added 2026-08-30 with the document. A FILE entry, the
    ;; same shape as src/rdf/turtle.lisp above, and for the same reason
    ;; the XPointer block below gives: mapped on IDENTITY, not on the
    ;; resolution probe. src/vocab/xml-names.lisp IS the XML Name
    ;; productions — §2.3 [4]/[4a] transcribed verbatim — so "which spec
    ;; does this file cite" is not a question the probe needs to answer,
    ;; and the probe would have refused it anyway: §2.3 is a section
    ;; number most specifications have.
    ;;
    ;; The DIRECTORY src/vocab/ stays unmapped, exactly as the docstring
    ;; below records: its other files were measured weak-or-tied and
    ;; nothing here changes that. This entry claims one file.
    ;;
    ;; Safe for the two citations in it that are NOT XML 1.0: both write
    ;; "Namespaces in XML §3 [4]", and a DECLARED document beats the
    ;; directory map (see SPEC-FOR-EDGE) — so they keep resolving to
    ;; :xml-names. Measured after adding this, not assumed.
    ("src/vocab/xml-names.lisp"     . :xml-10)
    ;; XPointer / XInclude — added 2026-08-30 with the documents.
    ;;
    ;; These are mapped on IDENTITY, not on the resolution measurement
    ;; the note below describes. That probe exists for directories whose
    ;; document is a guess; here the directory implements the named
    ;; specification and now has it tracked, so "which spec does
    ;; src/xinclude/ cite" is not a question the probe needs to answer.
    ;; The measurement would in fact have REFUSED these: they cite §3,
    ;; §3.3, §4.4 — numbers every specification has.
    ;;
    ;; Scheme files first, longest-prefix-first, the same shape as the
    ;; sparql/eval/update entry above. They carry no §-citations today;
    ;; the mapping is there so that when one lands it resolves against
    ;; the scheme's OWN Recommendation rather than the Framework.
    ;; The fragment endpoint is an XPointer consumer and cites the
    ;; Framework directly; the rest of src/web/ (the editor server) is
    ;; not, so this is a FILE entry rather than a directory one — the
    ;; same shape as src/rdf/turtle.lisp above.
    ("src/web/fragment-endpoint.lisp" . :xpointer-framework)
    ("src/xpointer/scheme-element.lisp" . :xpointer-element)
    ("src/xpointer/scheme-xmlns.lisp"   . :xpointer-xmlns)
    ("src/xpointer/"                . :xpointer-framework)
    ;; RELAX NG (2026-09-30): the validator's bare §N citations are the
    ;; main specification's; the other three documents are named in the
    ;; prose where they are meant ("RELAX NG XSD Datatypes §2"). Without
    ;; this row 80 of its 91 citations stayed undeep-linked section numbers.
    ;; The compact reader cites the compact syntax's own sections (§2 grammar,
    ;; §3 lexis, §5.x annotations); a FILE row, ahead of the directory's.
    ("src/relaxng/compact.lisp"     . :relaxng-compact)
    ("src/relaxng/"                 . :relaxng)
    ("src/xinclude/"                . :xinclude-10)
    ;; XSLT
    ("src/xslt/"                    . :xslt-30)
    ;; XQuery — added 2026-08-30. src/xquery/ had NO mapping at all, so
    ;; its 52 citations resolved to nothing; the ":depends-on" of that was
    ;; simply that :xquery-31 did not exist as a key until today.
    ("src/xquery/"                  . :xquery-31)
    ;; XPath F&O (functions and operators) — broad
    ("src/array/"                   . :fn-31)
    ("src/fn/"                      . :fn-31)
    ("src/typed-math/"              . :fn-31)
    ("src/xnum/"                    . :fn-31)
    ("src/datetime/"                . :fn-31)
    ("src/text/"                    . :fn-31)
    ;; internal record of 2026-12-12 (decision of 2026-12-11): the Unicode library's files moved here
    ;; out of src/text/ with their bare §-citations, which are F&O's
    ("src/unicode/"                 . :fn-31)
    ("src/regex/"                   . :fn-31)
    ;; XPath core
    ("src/parser/"                  . :xpath-31)
    ("src/eval/"                    . :xpath-31)
    ;; A FILE ENTRY, and it must precede the src/dom/ line below —
    ;; longest prefix first. src/dom/mutation.lisp cites a PROJECT
    ;; DOCUMENT, not a W3C specification: its own header says "Implements
    ;; docs/scaffold-mutation-spec.md §4–§8", and all 55 of its
    ;; §-citations are that document's numbered headings (§4.1 through
    ;; §4.9, §5, §8, §14bis). None of them declared a document, so every
    ;; one was attributed to whatever this directory maps to.
    ;;
    ;; SIX OF THEM RESOLVED, which is the worse half. Under :xml-10 a
    ;; design document's §4.2 renders as "Entity Declarations" — a
    ;; confident wrong deep-link into the XML REC, and one that
    ;; `citation-targets` cannot report because it RESOLVES. The other 49
    ;; were ghosts. Attributing the file to the document it says it
    ;; implements fixes both halves at once.
    ("src/dom/mutation.lisp"        . :scaffold-mutation)
    ;; The READ side of the same substrate, and it cites the same design
    ;; document: 16 undeclared citations, 12 of which name a section that
    ;; document has against 8 for XML 1.0. The 8 that resolve under BOTH
    ;; settle it and were read one at a time — every one says `spec §4.x`
    ;; about the RUN-END column, the card table or the edit layer, while
    ;; rendering as XML 1.0's `Parsed Entities` or `Notation
    ;; Declarations`. Eight confident wrong deep-links that RESOLVED, so
    ;; citation-targets could not report them.
    ("src/dom/piece.lisp"           . :scaffold-mutation)
    ;; MEASURED, not assumed, 2026-09-02. This said :xpath-31 and the
    ;; citations disagreed four to one: of the 113 UNDECLARED §-citations
    ;; under src/dom/, 44 name a section XML 1.0 has and 10 name one
    ;; XPath 3.1 has. It is the parser and DOM layer — it cites
    ;; well-formedness constraints, attribute-value normalization and
    ;; entity replacement, which are XML 1.0's subject and not XPath's.
    ;;
    ;; The 9 that resolve under BOTH were the reason to look at this by
    ;; hand rather than by count, and every one reads as XML 1.0:
    ;; `WFC: No < in Attribute Value (§3.1)` was rendering as XPath's
    ;; "Primary Expressions", and `attribute-normalised (§3.3.3)` as
    ;; "Predicates within Steps". Those were CONFIDENT WRONG deep-links
    ;; that resolved, so `citation-targets` — which only sees citations
    ;; that fail to resolve — could never have reported them. A
    ;; one-sided oracle does not see the direction it rewards.
    ("src/dom/"                     . :xml-10)
    ("src/sequences/"               . :xpath-31)
    ("src/types/"                   . :xpath-31)
    ;; XSD
    ("src/xsd/"                     . :xsd-11))
  "Ordered alist mapping file-path prefixes to spec keys. The first
   entry whose prefix matches a file's relative path wins; order
   matters because some prefixes are nested (e.g. sparql/eval/update
   should resolve before the broader sparql/).

   DIRECTORIES DELIBERATELY LEFT UNMAPPED, 2026-08-30, and the reason is
   a measurement rather than an omission. Each unmapped directory's cited
   §-ids were resolved against all nine derived section tables, and a
   mapping was added only where the answer DISCRIMINATED:

     src/xquery/   :xquery-31 73% vs 33% next best   -> ADDED
     src/array/    :fn-31    100% vs 20% next best   -> ADDED

     src/archive/, src/docx/, src/clos-navigator/, src/xpath-stream/
                   100% in ALL NINE specs            -> NOT ADDED
     src/collation/  100% in three, tied, one id     -> NOT ADDED
     src/map/, src/reader/, src/vocab/  weak or tied -> NOT ADDED

   A directory whose citations resolve equally well in every candidate is
   citing section numbers so low (§3, §7.2) that every specification has
   one. That is not evidence of a mapping; it is evidence the probe cannot
   tell the candidates apart, and mapping on it would manufacture a
   confident wrong deep-link. The citations in those directories mostly
   name their document in prose instead, which is the other half of this
   work.")

(defparameter *spec-meta*
  '((:sparql-query
     :title "SPARQL 1.1 Query Language"
     :short "SPARQL Query"
     :url-base "https://www.w3.org/TR/sparql11-query/")
    (:sparql-update
     :title "SPARQL 1.1 Update"
     :short "SPARQL Update"
     :url-base "https://www.w3.org/TR/sparql11-update/")
    ;; Added 2026-10-03: src/sparql/results.lisp cites its §3.2.1
    ;; ("bindings") for the SRJ reader. Tracked since internal record of 2026-12-08
    ;; (decision of 2026-12-08); no section table.
    (:sparql-results-json
     :title "SPARQL 1.1 Query Results JSON Format"
     :short "SPARQL Results JSON"
     :url-base "https://www.w3.org/TR/sparql11-results-json/")
    ;; Added by internal record of 2026-12-08 (decisions of 2026-12-08, 2026-12-08): documents it tracks that
    ;; src/ now cites by anchor. No section table (tools/derived-tables.lisp
    ;; does not list them); their citations resolve through spec-queries.
    (:sparql-results-xml
     :title "SPARQL Query Results XML Format (Second Edition)"
     :short "SPARQL Results XML"
     :url-base "https://www.w3.org/TR/rdf-sparql-XMLres/")
    ;; Added by internal record of 2026-12-08 (decision of 2026-12-08): sectioned with Results XML, so its
    ;; sections are :SpecSection instances of a typed :Spec.
    (:sparql-results-csv-tsv
     :title "SPARQL 1.1 Query Results CSV and TSV Formats"
     :short "SPARQL Results CSV/TSV"
     :url-base "https://www.w3.org/TR/sparql11-results-csv-tsv/")
    (:sparql-entailment
     :title "SPARQL 1.1 Entailment Regimes"
     :short "SPARQL Entailment"
     :url-base "https://www.w3.org/TR/sparql11-entailment/")
    (:rdf-semantics
     :title "RDF 1.1 Semantics"
     :short "RDF Semantics"
     :url-base "https://www.w3.org/TR/rdf11-mt/")
    (:sparql12-query
     :title "SPARQL 1.2 Query Language"
     :short "SPARQL 1.2 Query"
     :url-base "https://www.w3.org/TR/sparql12-query/")
    (:rdf12-turtle
     :title "RDF 1.2 Turtle"
     :short "RDF 1.2 Turtle"
     :url-base "https://www.w3.org/TR/rdf12-turtle/")
    ;; Added by internal record of 2026-12-08 (decision of 2026-12-08): the other 1.2 drafts internal record of 2026-12-08
    ;; tracked, which now have section tables (tools/derived-tables.lisp),
    ;; so their sections are :SpecSection instances of a typed :Spec. Titles
    ;; and URLs as specs/drafts/register.xml records them.
    (:rdf12-concepts
     :title "RDF 1.2 Concepts and Abstract Data Model"
     :short "RDF 1.2 Concepts"
     :url-base "https://www.w3.org/TR/rdf12-concepts/")
    (:rdf12-n-triples
     :title "RDF 1.2 N-Triples"
     :short "RDF 1.2 N-Triples"
     :url-base "https://www.w3.org/TR/rdf12-n-triples/")
    (:rdf12-n-quads
     :title "RDF 1.2 N-Quads"
     :short "RDF 1.2 N-Quads"
     :url-base "https://www.w3.org/TR/rdf12-n-quads/")
    (:rdf12-trig
     :title "RDF 1.2 TriG"
     :short "RDF 1.2 TriG"
     :url-base "https://www.w3.org/TR/rdf12-trig/")
    (:sparql12-update
     :title "SPARQL 1.2 Update"
     :short "SPARQL 1.2 Update"
     :url-base "https://www.w3.org/TR/sparql12-update/")
    (:sparql12-results-json
     :title "SPARQL 1.2 Query Results JSON Format"
     :short "SPARQL 1.2 Results JSON"
     :url-base "https://www.w3.org/TR/sparql12-results-json/")
    (:sparql12-results-xml
     :title "SPARQL 1.2 Query Results XML Format"
     :short "SPARQL 1.2 Results XML"
     :url-base "https://www.w3.org/TR/sparql12-results-xml/")
    (:turtle
     :title "RDF 1.1 Turtle"
     :short "Turtle"
     :url-base "https://www.w3.org/TR/turtle/")
    (:ntriples
     :title "RDF 1.1 N-Triples"
     :short "N-Triples"
     :url-base "https://www.w3.org/TR/n-triples/")
    (:rdf-xml
     :title "RDF 1.1 XML Syntax"
     :short "RDF/XML"
     :url-base "https://www.w3.org/TR/rdf-syntax-grammar/")
    (:rdf-concepts
     :title "RDF 1.1 Concepts and Abstract Syntax"
     :short "RDF Concepts"
     :url-base "https://www.w3.org/TR/rdf11-concepts/")
    (:rdf-schema
     :title "RDF Schema 1.1"
     :short "RDFS"
     :url-base "https://www.w3.org/TR/rdf-schema/")
    ;; ─── Added 2026-10-02 (citation-repair, declared) ──────────
    ;; Names the hand repair of directory-guessed citations met in the
    ;; source and taught *DECLARED-DOCUMENTS*: "XSLT 1.0 §5.6", "XQuery
    ;; 1.0 §3.8.3" (erratum XQ.E17), "RFC 7303 §5", "W3C OWL 2 Profiles
    ;; §4.3", "BCP-47 §2.1". Each is here so a declaration names something
    ;; (section-anchors' declared-vocabulary guard). None had a tracked
    ;; document or section table then; OWL 2 Profiles has both since
    ;; internal record of 2026-12-08 (specs/owl2-profiles-rec2e.xml) and internal record of 2026-12-08 (its sections,
    ;; derived), and src/rdf/ cites it by anchor.
    (:xslt-10
     :title "XSL Transformations (XSLT) Version 1.0"
     :short "XSLT 1.0"
     :url-base "https://www.w3.org/TR/xslt-10/")
    (:xquery-10
     :title "XQuery 1.0: An XML Query Language (Second Edition)"
     :short "XQuery 1.0"
     :url-base "https://www.w3.org/TR/xquery/")
    (:rfc-7303
     :title "RFC 7303: XML Media Types"
     :short "RFC 7303"
     :url-base "https://www.rfc-editor.org/rfc/rfc7303")
    (:owl2-profiles
     :title "OWL 2 Web Ontology Language Profiles (Second Edition)"
     :short "OWL 2 Profiles"
     :url-base "https://www.w3.org/TR/owl2-profiles/")
    (:bcp-47
     :title "BCP 47: Tags for Identifying Languages"
     :short "BCP 47"
     :url-base "https://www.rfc-editor.org/info/bcp47")
    ;; Added 2026-10-15 (the x86-64 Linux machine E queue): src/dom/ cites its §14.2. Untracked,
    ;; no section table — a living standard, edited in place.
    (:html-living
     :title "HTML Living Standard (WHATWG)"
     :short "HTML Standard"
     :url-base "https://html.spec.whatwg.org/multipage/")
    (:uts-10
     :title "Unicode Technical Standard #10: Unicode Collation Algorithm"
     :short "UTS #10"
     :url-base "https://www.unicode.org/reports/tr10/")
    (:ecma-376
     :title "ECMA-376: Office Open XML File Formats"
     :short "ECMA-376"
     :url-base "https://ecma-international.org/publications-and-standards/standards/ecma-376/")
    ;; Added 2026-10-16 (the x86-64 Linux machine X40a-5): Serialization 4.0's canonical
    ;; parameter delegates to these three. Untracked, no section tables:
    ;; read from local retrievals (RFC 8785 .txt, sha256 63d52294…; ECMA-262
    ;; 10th edition, the edition RFC 8785 cites, 36906ca3…; Canonical XML
    ;; 1.1 REC 2008-05-02, d91a016a…), so their citations ABSTAIN.
    (:rfc-8785
     :title "RFC 8785: JSON Canonicalization Scheme (JCS)"
     :short "RFC 8785"
     :url-base "https://www.rfc-editor.org/rfc/rfc8785")
    (:ecma-262
     :title "ECMA-262 10th Edition: ECMAScript 2019 Language Specification"
     :short "ECMA-262"
     :url-base "https://262.ecma-international.org/10.0/")
    (:c14n-11
     :title "Canonical XML Version 1.1 (W3C Recommendation 2 May 2008)"
     :short "Canonical XML 1.1"
     :url-base "https://www.w3.org/TR/2008/REC-xml-c14n11-20080502/")
    (:xslt-30
     :title "XSL Transformations (XSLT) Version 3.0"
     :short "XSLT 3.0"
     :url-base "https://www.w3.org/TR/xslt-30/")
    (:fn-31
     :title "XPath and XQuery Functions and Operators 3.1"
     :short "XPath F&O 3.1"
     :url-base "https://www.w3.org/TR/xpath-functions-31/")
    (:xpath-31
     :title "XML Path Language (XPath) 3.1"
     :short "XPath 3.1"
     :url-base "https://www.w3.org/TR/xpath-31/")
    (:xsd-11
     :title "W3C XML Schema Definition Language (XSD) 1.1 Part 2: Datatypes"
     :short "XSD 1.1"
     :url-base "https://www.w3.org/TR/xmlschema11-2/")
    ;; ─── Added 2026-08-30 ────────────────────────────────────
    ;; Five of these have a TRACKED document in specs/ and had no spec
    ;; key at all, which is why their citations resolved to nothing: a
    ;; document can be in the corpus, be parsed by the gate, and still be
    ;; unnameable by a citation. Measured before adding them — 468 of
    ;; 1473 section citations name their document IN PROSE ("XSLT 2.0
    ;; §20.2.6", "XPath F&O §3.5"), and 191 of those name a document the
    ;; file-prefix map does not. A declaration needs somewhere to point.
    (:xinclude-10
     :title "XML Inclusions (XInclude) Version 1.0 (Second Edition)"
     :short "XInclude 1.0"
     :url-base "https://www.w3.org/TR/xinclude/")
    ;; XInclude 1.1 is a W3C Working Group NOTE of 21 July 2016 and
    ;; non-normative; the 2006 Recommendation is 1.0 Second Edition, and
    ;; src/xinclude/ is a 1.0 processor. src/xinclude/package.lisp claimed
    ;; "XInclude 1.1 (Rec 2006)" until this was measured, which is two
    ;; errors in five words: that version is not a Rec, and that Rec is
    ;; not that version. Since 2026-10-01 it ALSO implements two things
    ;; the Note adds — fragid, and parse as a media type — cited as
    ;; "XInclude 1.1 §…" to the key below, which is UNTRACKED (no document
    ;; in specs/), so those citations abstain rather than name sections
    ;; of 1.0 that do not exist.
    (:xinclude-11
     :title "XML Inclusions (XInclude) Version 1.1 (W3C Working Group Note)"
     :short "XInclude 1.1"
     :url-base "https://www.w3.org/TR/xinclude-11/")
    (:xpointer-framework
     :title "XPointer Framework"
     :short "XPointer Framework"
     :url-base "https://www.w3.org/TR/xptr-framework/")
    (:xpointer-element
     :title "XPointer element() Scheme"
     :short "XPointer element()"
     :url-base "https://www.w3.org/TR/xptr-element/")
    (:xpointer-xmlns
     :title "XPointer xmlns() Scheme"
     :short "XPointer xmlns()"
     :url-base "https://www.w3.org/TR/xptr-xmlns/")
    ;; XLink 1.1, tracked 2026-09-05 (xlink-11-acquisition arc) per the
    ;; project's stated XLink ecosystem goal — acquired ahead of any
    ;; implementation, so this citation has no site in src/ yet.
    (:xlink-11
     :title "XML Linking Language (XLink) Version 1.1"
     :short "XLink 1.1"
     :url-base "https://www.w3.org/TR/xlink11/")
    ;; XForms (2026-10-15, XForms Q2): *DECLARED-DOCUMENTS* routes "XForms
    ;; 1.1" / "XForms 2.0" here so the XPath 1.0 compatibility pins' citations
    ;; of the XForms 1.1 Function Library (§7.7.1 avg(), …) abstain rather
    ;; than borrow XPath's §7. Both documents are tracked
    ;; (specs/xforms-rec11.xml, specs/xforms-20.xml, provenance in each) but
    ;; are not in spec-corpus *SPECS*: no section table, as for XInclude 1.1
    ;; above. XForms 2.0 is the XForms Users Community Group's live wiki
    ;; draft, NOT a Recommendation — its url-base is the wiki page.
    (:xforms-11
     :title "XForms 1.1"
     :short "XForms 1.1"
     :url-base "https://www.w3.org/TR/xforms11/")
    (:xforms-20
     :title "XForms 2.0 (XForms Users Community Group draft)"
     :short "XForms 2.0"
     :url-base "https://www.w3.org/community/xformsusers/wiki/XForms_2.0")
    ;; The xpointer() scheme has NO key and no tracked document on
    ;; purpose: it never advanced past a Working Draft of 19 December
    ;; 2002. src/xpointer/scheme-xpointer.lisp implements it anyway —
    ;; hosted on this engine's XPath 3.1 rather than the 1.0 the draft
    ;; assumed — so a citation there would be to a draft the W3C
    ;; abandoned, and is better written as prose than as a deep link.
    (:xslt-20
     :title "XSL Transformations (XSLT) Version 2.0"
     :short "XSLT 2.0"
     :url-base "https://www.w3.org/TR/xslt20/")
    (:xpath-20
     :title "XML Path Language (XPath) 2.0"
     :short "XPath 2.0"
     :url-base "https://www.w3.org/TR/xpath20/")
    (:xquery-31
     :title "XQuery 3.1: An XML Query Language"
     :short "XQuery 3.1"
     :url-base "https://www.w3.org/TR/xquery-31/")
    (:ser-31
     :title "XSLT and XQuery Serialization 3.1"
     :short "Serialization 3.1"
     :url-base "https://www.w3.org/TR/xslt-xquery-serialization-31/")
    (:fn-30
     :title "XPath and XQuery Functions and Operators 3.0"
     :short "XPath F&O 3.0"
     :url-base "https://www.w3.org/TR/xpath-functions-30/")
    (:fn-20
     :title "XQuery 1.0 and XPath 2.0 Functions and Operators"
     :short "XPath F&O 2.0"
     :url-base "https://www.w3.org/TR/xpath-functions/")
    ;; ─── TRACKED since 2026-08-30, and the correction that put them here.
    ;; These two arrived in the block below, under a comment reading "none
    ;; of these has a tracked document and none ever will from this
    ;; engine's corpus". That sentence was FALSE within the day, and it is
    ;; worth keeping the reason visible: XML 1.0 and XML Names are not
    ;; incidental citations like RFC 3986: they are the documents this
    ;; engine's NAME rules are WRITTEN AGAINST. src/vocab/xml-names.lisp
    ;; transcribes §2.3 [4]/[4a] verbatim and quotes both productions, and
    ;; while they sat here none of that could be checked against anything
    ;; but a sibling transcription of the same text.
    ;;
    ;; Both are in specs/ now (xml-10-rec5e.xml, xml-names-rec3e.xml) and
    ;; tools/ncname-production.lisp asserts the range lists and the quoted
    ;; productions against them, in both directions. The lesson is about
    ;; the shape of the claim, not the two documents: "none ever will" was
    ;; a prediction about future work stated as a property of the corpus,
    ;; and it cost nothing to acquire what it said was out of reach.
    (:xml-10
     :title "Extensible Markup Language (XML) 1.0 (Fifth Edition)"
     :short "XML 1.0"
     :url-base "https://www.w3.org/TR/xml/")
    (:xml-11
     :title "Extensible Markup Language (XML) 1.1 (Second Edition)"
     :short "XML 1.1"
     :url-base "https://www.w3.org/TR/xml11/")
    (:xml-names
     :title "Namespaces in XML 1.0 (Third Edition)"
     :short "XML Names"
     :url-base "https://www.w3.org/TR/xml-names/")
    ;; 2026-11-11 (internal record of 2026-11-11, decision of 2026-11-11): tracked since 2026-10-15 for
    ;; the X11 queue (prefix undeclaration, §6.1; Prefix Declared, §5) and
    ;; keyless until now, so "Namespaces in XML 1.1 §5" read as XML 1.1's
    ;; §5 Conformance. Cited as "XML Names 1.1 §N", XQuery 3.1's own label.
    (:xml-names-11
     :title "Namespaces in XML 1.1 (Second Edition)"
     :short "XML Names 1.1"
     :url-base "https://www.w3.org/TR/xml-names11/")
    ;; ─── Declared-only documents, added 2026-08-30 ───────────
    ;; None of the remaining entries has a tracked document — but each is
    ;; NAMED by citations in src/, and without a key those citations fall
    ;; back to the file's spec and are MIS-ATTRIBUTED. "RFC 3986 §3" in a
    ;; file under src/eval/ resolved to XPath 3.1 §3. A landing-page link
    ;; is not much; a wrong deep-link is worse than none, and silently
    ;; wrong is worst.
    ;;
    ;; Stated as of 2026-08-30, not as a law. See the note above.
    (:xpath-10
     :title "XML Path Language (XPath) Version 1.0"
     :short "XPath 1.0"
     :url-base "https://www.w3.org/TR/xpath-10/")
    (:xquery-30
     :title "XQuery 3.0: An XML Query Language"
     :short "XQuery 3.0"
     :url-base "https://www.w3.org/TR/xquery-30/")
    (:xsd-10
     :title "XML Schema Part 2: Datatypes Second Edition"
     :short "XSD 1.0"
     :url-base "https://www.w3.org/TR/xmlschema-2/")
    ;; The DATA MODEL. Cited 20 times as "XDM §6", "XDM §5.14" — and it
    ;; was the top unknown document name in the source. Its absence had a
    ;; specific cost: src/dom/ is mapped to :xpath-31, so every XDM
    ;; citation there was attributed to XPath 3.1, which has no §5.14.
    ;;
    ;; Worth recording HOW that was nearly mis-diagnosed. src/dom/ scored
    ;; 15% under :xpath-31 — the WORST of nine candidates — while :fn-31
    ;; and :xslt-30 tied at 75%, and the section TITLES under :fn-31 read
    ;; exactly like a node layer (fn:local-name, fn:data, fn:ceiling,
    ;; fn:tokenize). Two independent tests agreed on :fn-31. Both were
    ;; wrong, because the candidate set did not contain XDM: XDM's section
    ;; numbers happen to exist in F&O, and F&O's titles at those numbers
    ;; happen to be node functions. AGREEMENT BETWEEN TWO TESTS OVER A
    ;; CANDIDATE SET THAT EXCLUDES THE TRUTH IS NOT EVIDENCE. Reading the
    ;; source is what settled it: the lines say "XDM".
    (:xdm-31
     :title "XQuery and XPath Data Model 3.1"
     :short "XDM 3.1"
     :url-base "https://www.w3.org/TR/xpath-datamodel-31/")
    ;; NOT a W3C document. It is cited 15 times and it is an IETF RFC;
    ;; the point of the entry is that a citation to it stops being
    ;; attributed to whatever spec its directory maps to.
    ;; A PROJECT document, not a specification, and the first of its kind
    ;; here. It earns an entry for the reason every other entry does: a
    ;; citation to it stops being attributed to a document that has
    ;; nothing to do with it. :url-base is a repo-relative path, which is
    ;; what a reader of docs/spec-coverage.md can actually follow.
    (:xquf
     :title "XQuery Update Facility 1.0"
     :short "XQUF"
     :url-base "https://www.w3.org/TR/xquery-update-10/")
    ;; The 3.0 Note, tracked (specs/xquery-update-30-note20170124.xml) and
    ;; cited as "XQUF 3.0" (internal record of 2026-12-01), which read as 1.0 until it had a row.
    ;; XSD 1.0 Part 1 (internal record of 2026-12-01): neither tracked nor fetched (not on
    ;; decision of 2026-11-30's list); named so its citations stop reading as Part 2.
    (:xsd-10-1
     :title "XML Schema Part 1: Structures Second Edition"
     :short "XSD 1.0 Part 1"
     :url-base "https://www.w3.org/TR/xmlschema-1/")
    (:xquf-30
     :title "XQuery Update Facility 3.0"
     :short "XQUF 3.0"
     :url-base "https://www.w3.org/TR/xquery-update-30/")
    ;; XSD 1.1 Part 1 (Structures): declared 2026-09-03 (emptiable-groups
    ;; arc) so "XSD 1.1 Part 1 §3.9.6.3" would not be read against Part
    ;; 2's row; TRACKED 2026-09-04 (specs/xmlschema11-1-rec.xml), the
    ;; separate acquisition this entry's comment used to say was pending.
    (:xsd-11-1
     :title "W3C XML Schema Definition Language (XSD) 1.1 Part 1: Structures"
     :short "XSD 1.1 Part 1"
     :url-base "https://www.w3.org/TR/xmlschema11-1/")
    ;; XSD 1.1 Part 2 by its TRACKED copy's key (internal record of 2026-12-08, decision of 2026-12-08):
    ;; specs/xmlschema11-2-rec.xml is spec-queries' :xsd-11-2, and an
    ;; XLink-shaped citation names it so (spec:xsd-11-2#QName). :xsd-11 above
    ;; is the same document under the key section citations route to; until
    ;; this row the fragment citations' :declaresSpec :Spec-Xsd112 was a :Spec
    ;; only by :declaresSpec's range (internal record of 2026-12-08 question 1).
    (:xsd-11-2
     :title "W3C XML Schema Definition Language (XSD) 1.1 Part 2: Datatypes"
     :short "XSD 1.1 Part 2"
     :url-base "https://www.w3.org/TR/xmlschema11-2/")
    (:static-typing-scope
     :title "Static Typing Scope (project document)"
     :short "Static Typing Scope"
     :url-base "../docs/static-typing-scope.md")
    (:typing-rung-scope
     :title "Typing Rung Scope (project document)"
     :short "Typing Rung Scope"
     :url-base "../docs/typing-rung-scope.md")
    (:scaffold-mutation
     :title "Scaffold Mutation Substrate — Specification (project document)"
     :short "Scaffold Mutation"
     :url-base "../docs/scaffold-mutation-spec.md")
    ;; THE 4.0 GENERATION, added 2026-09-20, and the first entries here
    ;; whose :url-base is NOT a stable landing page. These are QT4
    ;; Community Group editor's drafts published at an undated URL and
    ;; edited in place, so the link goes to the document as it is TODAY,
    ;; which is not necessarily the document the citing code was written
    ;; against. The revision that was is recorded per tracked file, in
    ;; the SHA-256 of its {xml-fix} header, and checked by
    ;; CITED-DRAFT-REVISIONS in tools/citation-target-check.lisp.
    (:xpath-40
     :title "XPath 4.0 (QT4 CG editor's draft)"
     :short "XPath 4.0"
     :url-base "https://qt4cg.org/specifications/xpath-40/")
    (:xquery-40
     :title "XQuery 4.0: An XML Query Language (QT4 CG editor's draft)"
     :short "XQuery 4.0"
     :url-base "https://qt4cg.org/specifications/xquery-40/")
    (:xslt-40
     :title "XSL Transformations (XSLT) Version 4.0 (QT4 CG editor's draft)"
     :short "XSLT 4.0"
     :url-base "https://qt4cg.org/specifications/xslt-40/")
    ;; 2026-10-17 (the x86-64 Linux machine X41a): XSLT 4.0's streamability rules
    (:xslt-streaming-40
     :title "XSLT Streaming Version 4.0 (QT4 CG editor's draft)"
     :short "XSLT Streaming 4.0"
     :url-base "https://qt4cg.org/specifications/xslt-streaming-40/")
    (:fn-40
     :title "XPath and XQuery Functions and Operators 4.0 (QT4 CG editor's draft)"
     :short "F&O 4.0"
     :url-base "https://qt4cg.org/specifications/xpath-functions-40/")
    (:ser-40
     :title "XSLT and XQuery Serialization 4.0 (QT4 CG editor's draft)"
     :short "Serialization 4.0"
     :url-base "https://qt4cg.org/specifications/xslt-xquery-serialization-40/")
    (:xdm-40
     :title "XQuery and XPath Data Model (XDM) 4.0 (QT4 CG editor's draft)"
     :short "XDM 4.0"
     :url-base "https://qt4cg.org/specifications/xpath-datamodel-40/")
    (:rfc-3986
     :title "RFC 3986: Uniform Resource Identifier (URI): Generic Syntax"
     :short "RFC 3986"
     :url-base "https://www.rfc-editor.org/rfc/rfc3986")
    ;; 2026-12-15: the file URI scheme, cited at the file: authority rule.
    (:rfc-8089
     :title "RFC 8089: The \"file\" URI Scheme"
     :short "RFC 8089"
     :url-base "https://www.rfc-editor.org/rfc/rfc8089")
    ;; THE NETWORK STACK'S RFCs (internal record of 2026-12-17 S9, David #59): the 25 the source
    ;; under src/net/ cites by section — exactly the RFCs of its four
    ;; citations.xml indexes. No section table here, deliberately: that each
    ;; cited section exists, and has text, is proved by the stack's own
    ;; CHECK-CITATIONS (src/net/quic/test/q1.lisp, in the net-* gate suites)
    ;; against its copies in src/net/quic/specs/, and is not proved twice.
    ;; So a citation of one is attributed here and ABSTAINS on its section.
    (:rfc-4055
     :title "RFC 4055: Additional Algorithms and Identifiers for RSA Cryptography for use in the Internet X.509 Public Key Infrastructure Certificate and Certificate Revocation List (CRL) Profile"
     :short "RFC 4055"
     :url-base "https://www.rfc-editor.org/rfc/rfc4055")
    (:rfc-5280
     :title "RFC 5280: Internet X.509 Public Key Infrastructure Certificate and Certificate Revocation List (CRL) Profile"
     :short "RFC 5280"
     :url-base "https://www.rfc-editor.org/rfc/rfc5280")
    (:rfc-5758
     :title "RFC 5758: Internet X.509 Public Key Infrastructure: Additional Algorithms and Identifiers for DSA and ECDSA"
     :short "RFC 5758"
     :url-base "https://www.rfc-editor.org/rfc/rfc5758")
    (:rfc-5869
     :title "RFC 5869: HMAC-based Extract-and-Expand Key Derivation Function (HKDF)"
     :short "RFC 5869"
     :url-base "https://www.rfc-editor.org/rfc/rfc5869")
    (:rfc-6066
     :title "RFC 6066: Transport Layer Security (TLS) Extensions: Extension Definitions"
     :short "RFC 6066"
     :url-base "https://www.rfc-editor.org/rfc/rfc6066")
    (:rfc-7301
     :title "RFC 7301: Transport Layer Security (TLS) Application-Layer Protocol Negotiation Extension"
     :short "RFC 7301"
     :url-base "https://www.rfc-editor.org/rfc/rfc7301")
    (:rfc-7515
     :title "RFC 7515: JSON Web Signature (JWS)"
     :short "RFC 7515"
     :url-base "https://www.rfc-editor.org/rfc/rfc7515")
    (:rfc-7518
     :title "RFC 7518: JSON Web Algorithms (JWA)"
     :short "RFC 7518"
     :url-base "https://www.rfc-editor.org/rfc/rfc7518")
    (:rfc-7519
     :title "RFC 7519: JSON Web Token (JWT)"
     :short "RFC 7519"
     :url-base "https://www.rfc-editor.org/rfc/rfc7519")
    (:rfc-7541
     :title "RFC 7541: HPACK: Header Compression for HTTP/2"
     :short "RFC 7541"
     :url-base "https://www.rfc-editor.org/rfc/rfc7541")
    (:rfc-8017
     :title "RFC 8017: PKCS #1: RSA Cryptography Specifications Version 2.2"
     :short "RFC 8017"
     :url-base "https://www.rfc-editor.org/rfc/rfc8017")
    (:rfc-8439
     :title "RFC 8439: ChaCha20 and Poly1305 for IETF Protocols"
     :short "RFC 8439"
     :url-base "https://www.rfc-editor.org/rfc/rfc8439")
    (:rfc-8446
     :title "RFC 8446: The Transport Layer Security (TLS) Protocol Version 1.3"
     :short "RFC 8446"
     :url-base "https://www.rfc-editor.org/rfc/rfc8446")
    (:rfc-8448
     :title "RFC 8448: Example Handshake Traces for TLS 1.3"
     :short "RFC 8448"
     :url-base "https://www.rfc-editor.org/rfc/rfc8448")
    (:rfc-9000
     :title "RFC 9000: QUIC: A UDP-Based Multiplexed and Secure Transport"
     :short "RFC 9000"
     :url-base "https://www.rfc-editor.org/rfc/rfc9000")
    (:rfc-9001
     :title "RFC 9001: Using TLS to Secure QUIC"
     :short "RFC 9001"
     :url-base "https://www.rfc-editor.org/rfc/rfc9001")
    (:rfc-9002
     :title "RFC 9002: QUIC Loss Detection and Congestion Control"
     :short "RFC 9002"
     :url-base "https://www.rfc-editor.org/rfc/rfc9002")
    (:rfc-9110
     :title "RFC 9110: HTTP Semantics"
     :short "RFC 9110"
     :url-base "https://www.rfc-editor.org/rfc/rfc9110")
    (:rfc-9113
     :title "RFC 9113: HTTP/2"
     :short "RFC 9113"
     :url-base "https://www.rfc-editor.org/rfc/rfc9113")
    (:rfc-9114
     :title "RFC 9114: HTTP/3"
     :short "RFC 9114"
     :url-base "https://www.rfc-editor.org/rfc/rfc9114")
    (:rfc-9204
     :title "RFC 9204: QPACK: Field Compression for HTTP/3"
     :short "RFC 9204"
     :url-base "https://www.rfc-editor.org/rfc/rfc9204")
    (:rfc-9218
     :title "RFC 9218: Extensible Prioritization Scheme for HTTP"
     :short "RFC 9218"
     :url-base "https://www.rfc-editor.org/rfc/rfc9218")
    (:rfc-9221
     :title "RFC 9221: An Unreliable Datagram Extension to QUIC"
     :short "RFC 9221"
     :url-base "https://www.rfc-editor.org/rfc/rfc9221")
    (:rfc-9525
     :title "RFC 9525: Service Identity in TLS"
     :short "RFC 9525"
     :url-base "https://www.rfc-editor.org/rfc/rfc9525")
    (:rfc-9651
     :title "RFC 9651: Structured Field Values for HTTP"
     :short "RFC 9651"
     :url-base "https://www.rfc-editor.org/rfc/rfc9651")
    ;; RELAX NG, added 2026-09-30: the four OASIS Committee Specifications.
    (:relaxng
     :title "RELAX NG Specification (OASIS Committee Specification, 3 December 2001)"
     :short "RELAX NG"
     :url-base "https://relaxng.org/spec-20011203.html")
    (:relaxng-compact
     :title "RELAX NG Compact Syntax (OASIS Committee Specification, 21 November 2002)"
     :short "RELAX NG Compact Syntax"
     :url-base "https://relaxng.org/compact-20021121.html")
    (:relaxng-dtd-compat
     :title "RELAX NG DTD Compatibility (OASIS Committee Specification, 3 December 2001)"
     :short "RELAX NG DTD Compatibility"
     :url-base "https://relaxng.org/compatibility-20011203.html")
    (:relaxng-xsd
     :title "Guidelines for using W3C XML Schema Datatypes with RELAX NG (OASIS Committee Specification, 7 September 2001)"
     :short "RELAX NG XSD Datatypes"
     :url-base "https://relaxng.org/xsd-20010907.html")
    ;; Added 2026-10-04: a spec this project has CONSIDERED, not
    ;; implemented — named by data/capabilities.xml and the backlog item
    ;; docs/backlog/okf-reader.xhtml (narrative capabilities-2026-10).
    ;; Untracked, no section table.
    (:okf-02
     :title "Open Knowledge Format, version 0.2"
     :short "OKF 0.2"
     :url-base "https://github.com/GoogleCloudPlatform/open-knowledge-format/blob/main/SPEC.md")
    ;; Tracked by internal record of 2026-12-10 (decision of 2026-12-10) and cited by anchor from
    ;; src/expath/ and src/text/octets.lisp: each a typed :Spec, as
    ;; internal record of 2026-12-08's were, so the citation graph invents no type for them
    ;; (ontology-freshness inference-lint-citation-graph). The URLs are
    ;; data/spec-cache.sexp's rows. No section table.
    (:expath-binary-10
     :title "Binary Module 1.0 (EXPath Module, 3 December 2013)"
     :short "EXPath Binary 1.0"
     :url-base "https://expath.org/spec/binary/1.0")
    (:expath-file-10
     :title "File Module 1.0 (EXPath Module, 20 February 2015)"
     :short "EXPath File 1.0"
     :url-base "https://expath.org/spec/file/1.0")
    (:expath-binary-40
     :title "EXPath Binary Module 4.0 (QT4 CG editor's draft)"
     :short "EXPath Binary 4.0"
     :url-base "https://qt4cg.org/specifications/expath-binary-40/")
    (:expath-file-40
     :title "EXPath File Module 4.0 (QT4 CG editor's draft)"
     :short "EXPath File 4.0"
     :url-base "https://qt4cg.org/specifications/expath-file-40/")
    (:unicode-18-ch03
     :title "The Unicode Standard, Version 18.0.0, Chapter 3: Conformance"
     :short "Unicode 18.0 ch. 3"
     :url-base "https://www.unicode.org/versions/Unicode18.0.0/core-spec/chapter-3/"))
  "Alist of spec-key → metadata plist. Each entry has :title (full
   spec name), :short (compact display), :url-base (clickable
   landing page).")

;;; ===================================================================
;;; Layer 2 — Curated section titles
;;; ===================================================================

(defparameter *section-titles*
  ;; CURATED ENTRIES — only for specs with NO tracked document.
  ;;
  ;; Everything for :sparql-query, :fn-31, :xpath-31 and :xslt-30 was
  ;; REMOVED 2026-08-30 and is DERIVED instead, into
  ;; *DERIVED-SECTION-TITLES*: 34 hand-written entries replaced by 1220
  ;; read out of the documents themselves.
  ;;
  ;; The reason is measured, not stylistic. Of the 29 curated entries
  ;; that a tracked document first made checkable, SIX were right, and
  ;; eight anchors were INVENTED — plausible ids that read like the
  ;; entry's own title and appear nowhere in the document. The 20 SPARQL
  ;; entries repaired by hand in c91e858, one at a time by reading their
  ;; citation sites, agree with the derivation EXACTLY: which is the
  ;; evidence that the cheap method lands where the expensive one does,
  ;; and the reason not to run the expensive one 1200 more times.
  ;;
  ;; An entry belongs here only while its spec has no tracked document.
  ;; ACQUIRING one should DELETE its entries, not correct them.
  ;;
  ;; EMPTY since 2026-11-11 (internal record of 2026-11-11). The last seven were SPARQL 1.1
  ;; Update's, kept after its document was acquired (2026-09-02) and
  ;; derived. Six were dead — SECTION-ENTRY reads the derived row first —
  ;; and wrong besides: §3.1.2 is DELETE DATA, not Graph Management, and
  ;; specs.ttl carried both labels on one section. The seventh, §3.2.6
  ;; "COPY / MOVE / ADD", named a section the REC does not have and alone
  ;; resolved src/sparql/eval/update.lisp's citation of it; that site now
  ;; cites §3.2.3-3.2.5.
  ;;
  ;; Written '() rather than a list holding only these comments: the
  ;; code DOM gives such a list no source span (gate i81a, code-dom-
  ;; lossless l2-atom).
  '()
  "Curated alist mapping (spec-id × spec-key) → (title, anchor).
   Add entries as new high-traffic citations land. Coverage is
   roughly the top-30 most-cited spec-ids — uncurated ids resolve to
   the spec's landing page instead of a deep link.")

;;; ===================================================================
;;; Resolver
;;; ===================================================================

(defun file-path-spec (file-path)
  "Return the spec key implied by FILE-PATH's prefix, or NIL if no
   prefix matches. First match in *spec-prefixes* wins, so the alist
   must be ordered longest-prefix-first for nested layouts."
  (loop for (prefix . spec) in *spec-prefixes*
        when (and (>= (length file-path) (length prefix))
                  (string= file-path prefix
                           :end1 (length prefix)))
        return spec))

(defun edge-spec-key (edge)
  "The specification an EDGE cites: what it DECLARES, else what its
   directory implies.

   Declaration first, and that order is the whole point. The directory map
   assigns one spec per directory and is a guess about a file; a citation
   that says \"XSLT 2.0 §20.2.6\" is a statement about ITSELF, written by
   whoever knew. Measured 2026-08-30: 468 of 1473 section citations
   declare, and 191 of those declare a document the directory map does
   not — src/types/ is mapped to XPath 3.1 and cites F&O throughout.

   NIL, unconditionally, for a :DOC-SECTION edge. That guard is the whole
   repair of 2026-08-30 (ported 2026-09-03) and it belongs HERE rather
   than at the call sites: the fallback to the directory is what
   manufactured the wrong answer. Measured before it, citations naming a
   project document resolved to a W3C specification anyway — and four
   got as far as a deep link with a section TITLE, so
   `docs/xspec-harness-spec.md §4.2` rendered as XSLT 3.0 \"XDM
   versions\". A citation that names its document is believed; a citation
   that names a document which is not a specification is believed too,
   and the belief is that there is no spec here."
  (unless (eq (edge-kind edge) :doc-section)
    (or (edge-declared-spec edge)
        ;; a spec the citation's SECTION or FILE declares, carried by an
        ;; edge read from a citation document (tools/citation-document.lisp,
        ;; 2026-10-02) — an author's statement one scope up, believed
        ;; before the directory. BUILD-INDEX edges never carry it.
        (getf edge :inherited-spec)
        (file-path-spec (edge-file edge)))))

(defun section-entry (spec-id spec-key)
  "(:title T :anchor A) for SPEC-ID in SPEC-KEY, or NIL.

   DERIVED FIRST. *DERIVED-SECTION-TITLES* is read out of the tracked
   document, so where it has an answer it is the better one by
   construction — that is the whole point of deriving. *SECTION-TITLES*
   is consulted only for specs it does not cover, which today means the
   specs with no tracked document.

   The order is load-bearing rather than arbitrary: if the curated table
   won, re-acquiring a document would silently keep whatever was written
   by hand before it could be checked, which is the state this replaced."
  (or (let ((row (assoc (string-left-trim "§" spec-id)
                        (cdr (assoc spec-key *derived-section-titles*))
                        :test #'string=)))
        (when row (list :title (third row) :anchor (second row))))
      (cdr (assoc (list spec-id spec-key) *section-titles* :test #'equal))))

(defun resolve-spec-id-for-key (spec-id spec-key)
  "Render SPEC-ID as (:spec SHORT :spec-full FULL :title T :url URL)
   within SPEC-KEY, or NIL when SPEC-KEY is NIL or unknown.

   THE RESOLVER TAKES THE SPEC, NOT A FILE. Until 2026-09-02 the only
   entry point was RESOLVE-SPEC-ID, which derives the spec from the
   file's DIRECTORY — so a citation that NAMES its document was rendered
   under whatever its directory maps to. Measured: all 23 RFC 3986
   citations under `src/rdf/` rendered as Turtle or N-Triples in
   `docs/spec-coverage.md`, including the seven that say `RFC 3986` on
   the line, while §5.2.2's real title sat unused in the derived table.
   `edge-spec-key` had the right order all along — declaration first,
   directory as fallback — and nothing in the rendering path could ask
   for it.

   When a section entry exists, URL is the deep link with the anchor and
   TITLE is the section's actual title; otherwise URL is the spec's
   landing page and TITLE is NIL, so the caller can downgrade rather than
   invent."
  (when spec-key
    (let* ((meta (cdr (assoc spec-key *spec-meta*)))
           (entry (section-entry spec-id spec-key)))
      (cond
        (entry
         (list :spec (getf meta :short)
               :spec-full (getf meta :title)
               :title (getf entry :title)
               :url (concatenate 'string
                                 (getf meta :url-base)
                                 "#"
                                 (getf entry :anchor))))
        (meta
         (list :spec (getf meta :short)
               :spec-full (getf meta :title)
               :title nil
               :url (getf meta :url-base)))))))

(defun resolve-spec-id (spec-id file-path)
  "RESOLVE-SPEC-ID-FOR-KEY with the spec taken from FILE-PATH's directory.

   The DIRECTORY answer, and it is a guess about a file — kept for callers
   that hold a path and nothing else. A caller holding an EDGE should pass
   `(edge-spec-key edge)` to RESOLVE-SPEC-ID-FOR-KEY instead, because the
   edge knows what its citation declared and a path cannot."
  (resolve-spec-id-for-key spec-id (file-path-spec file-path)))

(defun edges-by-spec-id-and-key (edges)
  "Group EDGES by (SPEC-ID . SPEC-KEY). Alist of ((ID . KEY) . SITES),
   sorted by ID, then by KEY with the key-less group LAST within an ID.

   REPLACES grouping by spec-id alone — and replaces
   RESOLVE-SPEC-ID-FROM-SITES, deleted with it. A bare section number is
   not a document-wide identity: `§3.1` is cited against RFC 3986, SPARQL
   Update and others, and grouping on the number alone put all of them
   under ONE heading with ONE link. That resolver picked `the first site
   that RESOLVES' to decide which — the best available answer to a
   question that should never have been asked, because the GROUP was the
   defect and not the tie-break.

   SPEC-KEY IS EDGE-SPEC-KEY — declaration first, directory as fallback —
   so two citations of one number group together when they mean the same
   document and separate when they do not.

   It lives here rather than beside EDGES-BY-SPEC-ID in query.lisp
   because it calls EDGE-SPEC-KEY, which is defined in this file: query
   .lisp loads first, and a grouping function that forward-references its
   own key function is a load-order trap for whoever moves it next."
  (let ((groups (make-hash-table :test 'equal)))
    (dolist (e edges)
      (push e (gethash (cons (edge-spec-id e) (edge-spec-key e)) groups nil)))
    (sort (loop for k being the hash-keys of groups
                collect (cons k (nreverse (gethash k groups))))
          (lambda (a b)
            (let ((ida (car (car a))) (idb (car (car b)))
                  (ka (cdr (car a))) (kb (cdr (car b))))
              (cond ((string< ida idb) t)
                    ((string> ida idb) nil)
                    ((eq ka kb) nil)
                    ((null ka) nil)          ; the key-less group sorts last
                    ((null kb) t)
                    (t (string< (symbol-name ka) (symbol-name kb)))))))))
